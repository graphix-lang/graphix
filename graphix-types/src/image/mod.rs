//! The image session: an encode or decode that preserves identity.
//! Under a session, ids relocate (written as region and offset, with the
//! spans each region used; on decode, moved into a reserved block),
//! origins and type-variable wrappers and cells are object tables,
//! expressions keep their ids and origins, and the environment's maps
//! keep their sharing ([`crate::shared_map`]).
//! Outside a session the same codecs are the syntax codec's: fresh ids,
//! fresh cells, no sharing. Objects of types the core does not know
//! ride [`Obj::Any`] and the encoder's [`SessionExt`].
//!
//! The decoder outlives any one session: an instance decoded later
//! resolves into what was decoded earlier, so the runtime owns an
//! [`ImageDecoder`] and opens a [`DecodeImage`] over it per read.

mod env;

pub use env::{lexical_decode, lexical_encode};

use crate::{
    BindId, CFlag, Gc, GcSlice, LambdaId, LambdaInstanceId, SourcePosition,
    expr::{Expr, ExprId, ModPath, Origin, Source, WrittenAt},
    ids::{IdRelocation, IdSpan, IdSpans},
    typ::{
        FnType, MapType, ResolvedRef, Settled, SettledId, TVar, Type,
        fntyp::LambdaIds,
        tvar::{
            CellLock, CellRef, TCell, TVarId, TVarImage, current_task, fresh_cell_id,
        },
    },
};
use ahash::AHashMap;
use arcstr::ArcStr;
use bytes::{Buf, BufMut, Bytes, BytesMut};
use enumflags2::BitFlags;
use netidx_core::pack::{Pack, PackError, decode_varint, encode_varint, varint_len};
use parking_lot::Mutex;
use smallvec::SmallVec;
use std::{
    any::Any,
    cell::Cell,
    marker::PhantomData,
    path::PathBuf,
    ptr::NonNull,
    sync::{self, Weak},
};
use triomphe::Arc;

#[doc(hidden)]
pub const REF: u8 = 0;
#[doc(hidden)]
pub const DEF: u8 = 1;

/// One value per relocated id domain.
#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
pub struct PerDomain<T> {
    pub bind: T,
    pub lambda: T,
    pub instance: T,
    pub expr: T,
    pub tvar: T,
}

impl<T: Copy> PerDomain<T> {
    fn each(&self) -> [T; 5] {
        let PerDomain { bind, lambda, instance, expr, tvar } = *self;
        [bind, lambda, instance, expr, tvar]
    }

    fn from_each([bind, lambda, instance, expr, tvar]: [T; 5]) -> Self {
        PerDomain { bind, lambda, instance, expr, tvar }
    }

    fn map<U: Copy>(&self, f: impl FnMut(T) -> U) -> PerDomain<U> {
        PerDomain::from_each(self.each().map(f))
    }
}

/// The spans of each relocated id domain an image holds; the decoder
/// reserves a block for each domain.
pub type IdCounts = PerDomain<IdSpans>;

impl Pack for IdCounts {
    fn encoded_len(&self) -> usize {
        self.each()
            .iter()
            .flat_map(|s| [s.reserved, s.minted])
            .map(|s| varint_len(s.floor) + varint_len(s.extent))
            .sum()
    }

    fn encode(&self, buf: &mut impl BufMut) -> Result<(), PackError> {
        for s in self.each().iter().flat_map(|s| [s.reserved, s.minted]) {
            encode_varint(s.floor, buf);
            encode_varint(s.extent, buf);
        }
        Ok(())
    }

    fn decode(buf: &mut impl Buf) -> Result<Self, PackError> {
        let mut span = || -> Result<IdSpan, PackError> {
            Ok(IdSpan { floor: decode_varint(buf)?, extent: decode_varint(buf)? })
        };
        let mut each = [IdSpans::default(); 5];
        for s in each.iter_mut() {
            *s = IdSpans { reserved: span()?, minted: span()? };
            if !s.valid() {
                return Err(PackError::InvalidFormat);
            }
        }
        Ok(IdCounts::from_each(each))
    }
}

/// Each domain's relocation on this thread.
type Relocations = PerDomain<Option<IdRelocation>>;

impl Relocations {
    /// Install these relocations and return the ones they replace. Every
    /// session installs one for each domain, so an id type with none under
    /// a session refuses to be written or read (`ids::unrelocated`).
    fn install(self) -> Self {
        crate::ids::set_in_session(self.bind.is_some());
        PerDomain {
            bind: BindId::set_relocation(self.bind),
            lambda: LambdaId::set_relocation(self.lambda),
            instance: LambdaInstanceId::set_relocation(self.instance),
            expr: ExprId::set_relocation(self.expr),
            tvar: TVarId::set_relocation(self.tvar),
        }
    }
}

/// The image under construction, and the buffer an object's definition
/// is written into before it joins the definitions area.
#[derive(Default)]
pub struct ImageBuf(BytesMut);

impl ImageBuf {
    pub fn with_capacity(n: usize) -> Self {
        ImageBuf(BytesMut::with_capacity(n))
    }

    pub fn len(&self) -> usize {
        self.0.len()
    }

    pub fn freeze(self) -> bytes::Bytes {
        self.0.freeze()
    }

    /// Overwrite eight bytes written earlier, for a header field whose
    /// value is known only at the end.
    pub fn patch_u64(&mut self, at: usize, v: u64) {
        self.0[at..at + 8].copy_from_slice(&v.to_be_bytes());
    }

    /// Write into the four bytes reserved at `at` the checksum of
    /// everything after them; [`sealed`] checks it.
    pub fn seal(&mut self, at: usize) {
        seal(&mut self.0, at)
    }
}

/// [`ImageBuf::seal`] over finished bytes.
pub fn seal(image: &mut [u8], at: usize) {
    let sum = crc32fast::hash(&image[at + 4..]);
    image[at..at + 4].copy_from_slice(&sum.to_be_bytes());
}

/// Whether `image` holds at `at` the checksum of everything after it, as
/// [`ImageBuf::seal`] wrote it: a corrupted image is never decoded.
pub fn sealed(image: &[u8], at: usize) -> bool {
    match image.get(at..at + 4) {
        Some(sum) => sum == crc32fast::hash(&image[at + 4..]).to_be_bytes(),
        None => false,
    }
}

unsafe impl BufMut for ImageBuf {
    fn remaining_mut(&self) -> usize {
        self.0.remaining_mut()
    }

    unsafe fn advance_mut(&mut self, cnt: usize) {
        unsafe { self.0.advance_mut(cnt) }
    }

    fn chunk_mut(&mut self) -> &mut bytes::buf::UninitSlice {
        self.0.chunk_mut()
    }

    fn put_slice(&mut self, src: &[u8]) {
        self.0.put_slice(src)
    }
}

/// An address-keyed object's table entry holds the object (`P`), so
/// its address names it alone for the session.
#[doc(hidden)]
pub type Table<K, P = ()> = AHashMap<K, Slot<P>>;

#[derive(Default)]
pub struct ImageEncoder {
    /// Persistent map nodes by identity.
    pub(crate) map_nodes: Table<usize, Box<dyn std::any::Any + Send + Sync>>,
    ids: IdCounts,
    /// Every definition written, each where its offset says: appended
    /// to the image after everything that references it (`finish`).
    defs: ImageBuf,
    /// Each definition's `(offset, len)` in `defs` by ordinal: an object
    /// met for the first time takes the next.
    offsets: Vec<Option<(u64, u64)>>,
    /// The definitions are appended ([`Self::finish`]): an object
    /// without a definition by then would never have one, so neither a
    /// first sight nor the first write of one measured before is taken.
    finished: bool,
    /// Buffers for definitions being written, one per nesting level.
    scratch: Vec<ImageBuf>,
    paths: Table<ArcStr>,
    refcells: Table<usize, RefCell>,
    resolveds: Table<usize, Resolved>,
    origins: Table<usize, Arc<Origin>>,
    tvars: Table<usize, TVar>,
    cells: Table<usize, CellRef>,
    frozen_cells: Table<usize, GcSlice<Type>>,
    settled: Table<usize, Arc<Settled>>,
    /// Expressions by the address of the session's clone
    /// ([`expr_key`]).
    pub(crate) exprs: Table<usize>,
    /// The distinct trees seen with each id, as the session's own
    /// clones (a clone shares its children): an expression is keyed by
    /// the address of the clone it matches, so a caller's address is
    /// never a key and a reused one names nothing.
    exprs_by_id: AHashMap<ExprId, SmallVec<[Box<Expr>; 1]>>,
    /// Types and function types by their canonical bytes, every shared
    /// leaf (a variable, a resolution cell, an origin) by identity:
    /// equal types decode to one shared value.
    pub(crate) types: ContentTable,
    /// Function types likewise, each holding its `LambdaIds`, whose
    /// address its key names.
    pub(crate) fntypes: Table<Box<[u8]>, LambdaIds>,
    /// The interned key of every shared type node met so far, by the
    /// address of its `Arc`, so a key walk stops at shared subtrees.
    type_keys: AHashMap<usize, (KeyedNode, u64)>,
    /// A shared node's own key, its shared children by their interned
    /// keys, to its interned key: equal contents intern alike, and each
    /// node's entry is the size of the node, not of its subtree.
    key_ids: AHashMap<Box<[u8]>, u64>,
    /// Key buffers free for the next key walk, one per nesting level.
    key_scratch: Vec<Vec<u8>>,
    /// What the session's user keeps beside the core's tables.
    ext: Option<Box<dyn SessionExt>>,
}

/// State an encoder's user keeps in it for the objects the core does not
/// know. An encoder holds one extension type.
pub trait SessionExt: Any {
    /// A session over the encoder ended.
    fn end_session(&mut self);
}

impl ImageEncoder {
    pub fn new() -> Self {
        Self::default()
    }

    /// The span of the ids written so far, per domain; read between
    /// sessions.
    pub fn counts(&self) -> IdCounts {
        self.ids
    }

    /// The encoder's extension, made at its first use.
    pub fn ext<T: SessionExt + Default>(&mut self) -> &mut T {
        let ext = self.ext.get_or_insert_with(|| Box::new(T::default()));
        (&mut **ext as &mut dyn Any)
            .downcast_mut()
            .expect("an encoder holds one extension type")
    }

    /// Append the definitions to `buf`, the image, and return each
    /// one's `(offset, len)` in it by ordinal, for the trailer;
    /// `(u64::MAX, 0)` for an object measured and never written.
    pub fn finish(&mut self, buf: &mut ImageBuf) -> Vec<(u64, u64)> {
        let base = buf.len() as u64;
        buf.put_slice(&self.defs.0);
        self.defs.0.clear();
        self.finished = true;
        self.offsets
            .iter()
            .map(|at| at.map_or((u64::MAX, 0), |(at, len)| (base + at, len)))
            .collect()
    }
}

#[doc(hidden)]
#[derive(Clone)]
pub struct FrozenCell {
    cell_id: usize,
    constraints: GcSlice<Type>,
}

/// A decoded object in its ordinal's slot of the store.
#[doc(hidden)]
pub enum Obj {
    Path(ModPath),
    RefCell(RefCell),
    Resolved(Resolved),
    Origin(Arc<Origin>),
    TVar(TVar),
    Cell(CellRef),
    FrozenCell(FrozenCell),
    Settled(Arc<Settled>),
    Expr(Box<Expr>),
    Type(Type),
    FnType(Box<FnType>),
    /// An object of a type the core does not know, by its own `Object`
    /// impl ([`Foreign`]).
    Any(Box<dyn Any + Send + Sync>),
}

/// A type the store holds objects of.
#[doc(hidden)]
pub trait Object: Clone {
    fn into_obj(self) -> Obj;
    fn of(obj: &Obj) -> Option<&Self>;
}

macro_rules! object {
    ($t:ty, $v:ident) => {
        impl Object for $t {
            fn into_obj(self) -> Obj {
                Obj::$v(self)
            }
            fn of(obj: &Obj) -> Option<&Self> {
                match obj {
                    Obj::$v(o) => Some(o),
                    _ => None,
                }
            }
        }
    };
    (box $t:ty, $v:ident) => {
        impl Object for $t {
            fn into_obj(self) -> Obj {
                Obj::$v(Box::new(self))
            }
            fn of(obj: &Obj) -> Option<&Self> {
                match obj {
                    Obj::$v(o) => Some(&**o),
                    _ => None,
                }
            }
        }
    };
}

object!(ModPath, Path);
object!(RefCell, RefCell);
object!(Resolved, Resolved);
object!(Arc<Origin>, Origin);
object!(TVar, TVar);
object!(CellRef, Cell);
object!(FrozenCell, FrozenCell);
object!(Arc<Settled>, Settled);
object!(box Expr, Expr);
object!(Type, Type);
object!(box FnType, FnType);

/// An object of a type outside the core, as the store holds it.
pub(crate) fn any_obj<T: Send + Sync + 'static>(object: T) -> Obj {
    Obj::Any(Box::new(object))
}

/// The object of type `T` the store holds as [`Obj::Any`].
pub(crate) fn any_of<T: 'static>(obj: &Obj) -> Option<&T> {
    match obj {
        Obj::Any(o) => o.downcast_ref(),
        _ => None,
    }
}

/// An object of a type outside the core, as a session writes and
/// reads it: the store holds it as [`Obj::Any`].
#[derive(Clone)]
pub struct Foreign<T>(pub T);

impl<T: Clone + Send + Sync + 'static> Object for Foreign<T> {
    fn into_obj(self) -> Obj {
        any_obj(self)
    }

    fn of(obj: &Obj) -> Option<&Self> {
        any_of(obj)
    }
}

/// [`object_decode`] for an object of a type outside the core.
pub fn foreign_decode<T: Clone + Send + Sync + 'static>(
    buf: &mut impl Buf,
    contents: impl FnOnce(&mut &[u8]) -> Result<T, PackError>,
    full: impl FnOnce(&mut &[u8]) -> Result<T, PackError>,
) -> Result<T, PackError> {
    object_decode(buf, |b| contents(b).map(Foreign), |b| full(b).map(Foreign))
        .map(|f| f.0)
}

/// [`object_at`] for an object of a type outside the core.
pub fn foreign_at<T: Clone + Send + Sync + 'static>(
    ord: u32,
    full: impl FnOnce(&mut &[u8]) -> Result<T, PackError>,
) -> Result<T, PackError> {
    object_at(ord, |b| full(b).map(Foreign)).map(|f| f.0)
}

/// The expression `ord` names: the session's, or decoded on demand.
pub fn expr_at(ord: u32) -> Result<Expr, PackError> {
    object_at(ord, |b| Expr::decode(b))
}

/// Hard nesting depth limit shared across all recursive decoders in an
/// image session (`decode_at`, `decode_node`, `Pat`, `StructurePattern`,
/// `StructPatternNode`, etc.).
pub const MAX_DECODE_DEPTH: u32 = 32_768;

/// The objects an image session has built, each in the slot of its
/// ordinal, and the image itself, so a reference to an object not built
/// yet decodes it from its definition.
pub struct ImageDecoder {
    image: Bytes,
    /// Every definition's `(offset, len)` by ordinal, from the trailer.
    offsets: Vec<(u64, u64)>,
    objects: Vec<Option<Obj>>,
    /// How many slots hold an object.
    built: usize,
    /// Each definition being decoded, by ordinal: [`Self::built`] at its
    /// latest entry (see [`decode_at`]).
    active: AHashMap<u32, usize>,
    /// The definitions being decoded, innermost last: an object enters
    /// the slot of the innermost.
    defining: Vec<u32>,
    /// The slots the reads in progress entered, in order: a read that
    /// fails empties those it entered, so a later read builds them whole.
    entered: Vec<u32>,
    /// Typedef definitions being built, which a cell inside one reaches
    /// weakly.
    resolving: AHashMap<u32, (crate::typ::TypeDefId, Weak<ResolvedRef>)>,
    relocations: Relocations,
    reservation: crate::ids::Reservation<5>,
    /// Active recursive decode nesting depth across `decode_at` and
    /// recursive codecs.
    depth: u32,
    /// Whether the next [`shared_decode`] may accept a [`DEF`] tag: set
    /// exclusively by [`decode_at`] for its outer frame and cleared as soon as
    /// that frame consumes `DEF`.
    allow_def: bool,
    /// What the session's user keeps beside the core's objects.
    ext: Option<Box<dyn Any + Send>>,
    /// The handle the session holds this decoder by, for a definition
    /// that decodes part of the image later.
    shared: Weak<Mutex<ImageDecoder>>,
    /// The input identity shared by restored lexical views and non-root
    /// `ScopeNames` tables from this image.
    input: crate::env::InputHold,
}

/// A session's decoder as the context and its restored definitions
/// hold it.
pub type SharedDecoder = sync::Arc<Mutex<ImageDecoder>>;

impl ImageDecoder {
    /// Enter `obj` in the slot of the definition being decoded, saying
    /// whether it took the slot: a value a cycle built twice keeps its
    /// first.
    fn enter(&mut self, obj: Obj) -> Result<bool, PackError> {
        let ord = *self.defining.last().ok_or(PackError::InvalidFormat)?;
        let slot = self.objects.get_mut(ord as usize).ok_or(PackError::InvalidFormat)?;
        let empty = slot.is_none();
        if empty {
            self.built += 1;
            self.entered.push(ord);
            *slot = Some(obj);
        }
        Ok(empty)
    }

    fn get<T: Object>(&self, ord: u32) -> Option<T> {
        self.objects.get(ord as usize)?.as_ref().and_then(T::of).cloned()
    }

    fn domains()
    -> [(&'static std::sync::atomic::AtomicU64, &'static std::sync::atomic::AtomicU64); 5]
    {
        [
            BindId::counters(),
            LambdaId::counters(),
            LambdaInstanceId::counters(),
            ExprId::counters(),
            TVarId::counters(),
        ]
    }

    /// Commit the id reservation once the full image has decoded and
    /// installed cleanly, advancing each domain's minted counter.
    pub fn commit(&mut self) {
        self.reservation.commit(Self::domains());
    }

    /// A decoder of `image`, whose definitions start at `offsets`, by
    /// ordinal: both are fixed for the session, which is what makes
    /// [`decode_at`]'s slice of the image sound. Reserves a block of
    /// each id domain for the image's ids; refuses a span no block can
    /// hold.
    pub fn new(
        counts: IdCounts,
        image: Bytes,
        offsets: Vec<(u64, u64)>,
    ) -> Result<Self, PackError> {
        let domains = [
            (BindId::counters(), counts.bind),
            (LambdaId::counters(), counts.lambda),
            (LambdaInstanceId::counters(), counts.instance),
            (ExprId::counters(), counts.expr),
            (TVarId::counters(), counts.tvar),
        ]
        .map(|((r, m), s)| (r, m, s));
        let reservation = crate::ids::reserve_all(domains, image.len())
            .ok_or(PackError::InvalidFormat)?;
        let [bind, lambda, instance, expr, tvar] = reservation.relocs;
        let relocations = PerDomain {
            bind: Some(bind),
            lambda: Some(lambda),
            instance: Some(instance),
            expr: Some(expr),
            tvar: Some(tvar),
        };
        Ok(ImageDecoder {
            image,
            objects: offsets.iter().map(|_| None).collect(),
            offsets,
            built: 0,
            active: AHashMap::new(),
            defining: Vec::new(),
            entered: Vec::new(),
            resolving: AHashMap::new(),
            relocations,
            reservation,
            depth: 0,
            allow_def: false,
            ext: None,
            shared: Weak::new(),
            input: crate::env::InputHold::default(),
        })
    }

    /// The decoder as the session holds it.
    pub fn share(self) -> SharedDecoder {
        let shared = sync::Arc::new(Mutex::new(self));
        shared.lock().shared = sync::Arc::downgrade(&shared);
        shared
    }

    #[doc(hidden)]
    pub fn shared(&self) -> Weak<Mutex<ImageDecoder>> {
        self.shared.clone()
    }

    pub(crate) fn input_hold(&self) -> crate::env::InputHold {
        self.input.clone()
    }

    /// The image every offset in the session refers into. Set before
    /// anything decodes; the session keeps it for what decodes later.
    pub fn image(&self) -> &Bytes {
        &self.image
    }

    /// The decoder's extension, made at its first use. A decoder holds
    /// one extension type.
    pub fn ext<T: Any + Send + Default>(&mut self) -> &mut T {
        let ext = self.ext.get_or_insert_with(|| Box::new(T::default()));
        ext.downcast_mut().expect("a decoder holds one extension type")
    }

    /// The decoder's extension, if it was made.
    pub fn ext_ref<T: Any>(&self) -> Option<&T> {
        self.ext.as_ref().and_then(|e| e.downcast_ref())
    }
}

impl Drop for ImageDecoder {
    fn drop(&mut self) {
        self.reservation.rollback(Self::domains());
    }
}

/// Charge one nesting level against the active [`ImageDecoder`]'s
/// [`MAX_DECODE_DEPTH`] cap while running `f`. No-op outside an image
/// decode session.
pub fn with_decode_depth<T>(
    f: impl FnOnce() -> Result<T, PackError>,
) -> Result<T, PackError> {
    struct Guard(bool);
    impl Drop for Guard {
        fn drop(&mut self) {
            if self.0 {
                decoding(|d| d.depth -= 1);
            }
        }
    }
    let entered = match decoding(|d| {
        if d.depth >= MAX_DECODE_DEPTH {
            Err(PackError::InvalidFormat)
        } else {
            d.depth += 1;
            Ok(true)
        }
    }) {
        Some(Ok(entered)) => entered,
        Some(Err(e)) => return Err(e),
        None => false,
    };
    let _guard = Guard(entered);
    f()
}

thread_local! {
    static ENCODER: Cell<Option<NonNull<ImageEncoder>>> = const { Cell::new(None) };
    static DECODER: Cell<Option<NonNull<ImageDecoder>>> = const { Cell::new(None) };
}

fn span(r: Option<IdRelocation>) -> IdSpans {
    match r {
        Some(IdRelocation::Encode(spans)) => spans,
        _ => IdSpans::default(),
    }
}

/// An encode session: `encoder` is installed on this thread for the
/// closure [`EncodeImage::with`] runs. The id spans accumulate across
/// every session over one encoder. Sessions nest, innermost wins.
pub struct EncodeImage<'a> {
    encoder: NonNull<ImageEncoder>,
    prev: Option<NonNull<ImageEncoder>>,
    prev_ids: Relocations,
    _encoder: PhantomData<&'a mut ImageEncoder>,
}

impl<'a> EncodeImage<'a> {
    /// Run `f` with `encoder` installed.
    pub fn with<T>(encoder: &'a mut ImageEncoder, f: impl FnOnce() -> T) -> T {
        let _session = Self::new(encoder);
        f()
    }

    fn new(encoder: &'a mut ImageEncoder) -> Self {
        let ids = encoder.ids.map(|s| Some(IdRelocation::Encode(s)));
        let encoder = NonNull::from(encoder);
        let prev = ENCODER.replace(Some(encoder));
        let prev_ids = ids.install();
        EncodeImage { encoder, prev, prev_ids, _encoder: PhantomData }
    }
}

impl Drop for EncodeImage<'_> {
    fn drop(&mut self) {
        let ours = self.prev_ids.install();
        ENCODER.set(self.prev);
        // The guard holds the `&mut` this pointer came from.
        let encoder = unsafe { &mut *self.encoder.as_ptr() };
        encoder.ids = ours.map(span);
        if let Some(ext) = &mut encoder.ext {
            ext.end_session();
        }
    }
}

/// A decode session: `decoder` is installed on this thread for the
/// closure [`DecodeImage::with`] runs.
pub struct DecodeImage<'a> {
    prev: Option<NonNull<ImageDecoder>>,
    prev_ids: Relocations,
    _decoder: PhantomData<&'a mut ImageDecoder>,
}

impl<'a> DecodeImage<'a> {
    /// Run `f` with `decoder` installed.
    pub fn with<T>(decoder: &'a mut ImageDecoder, f: impl FnOnce() -> T) -> T {
        let _session = Self::new(decoder);
        f()
    }

    fn new(decoder: &'a mut ImageDecoder) -> Self {
        let relocations = decoder.relocations;
        let prev = DECODER.replace(Some(NonNull::from(decoder)));
        let prev_ids = relocations.install();
        DecodeImage { prev, prev_ids, _decoder: PhantomData }
    }
}

impl Drop for DecodeImage<'_> {
    fn drop(&mut self) {
        self.prev_ids.install();
        DECODER.set(self.prev);
    }
}

/// Run `f` against the installed encoder, or `None` outside a session.
/// The encoder is out of its slot while `f` runs, so a nested call sees
/// no session and never a second `&mut`.
#[doc(hidden)]
pub fn encoding<R>(f: impl FnOnce(&mut ImageEncoder) -> R) -> Option<R> {
    let mut p = ENCODER.take()?;
    // The session guard holds the `&mut` that produced this pointer for
    // as long as it is installed.
    let r = f(unsafe { p.as_mut() });
    ENCODER.set(Some(p));
    Some(r)
}

/// [`encoding`] for the installed decoder.
#[doc(hidden)]
pub fn decoding<R>(f: impl FnOnce(&mut ImageDecoder) -> R) -> Option<R> {
    let mut p = DECODER.take()?;
    let r = f(unsafe { p.as_mut() });
    DECODER.set(Some(p));
    Some(r)
}

pub(crate) fn is_encoding() -> bool {
    ENCODER.get().is_some()
}

pub(crate) fn is_decoding() -> bool {
    DECODER.get().is_some()
}

/// A type reference's write-once resolution cell, shared by every
/// rebuild of the reference (`TypeRef::with_params`).
pub(crate) type RefCell = Arc<std::sync::OnceLock<crate::typ::Resolution>>;

/// A typedef's definition, held by its `TypeDef` and weakly by every
/// cell naming it: an object by identity, so all of them decode to one.
pub(crate) type Resolved = sync::Arc<ResolvedRef>;

fn path_key(path: &ModPath) -> &str {
    path.0.as_ref()
}

/// A module path is written once per distinct path and referenced
/// afterwards, so a scope repeated by every binding under it costs a
/// varint and decodes to one shared string.
pub(crate) fn path_len(path: &ModPath) -> usize {
    object_len(path_key(path), |k| (ArcStr::from(k), ()), |e| &mut e.paths)
}

pub(crate) fn path_encode(
    path: &ModPath,
    buf: &mut impl BufMut,
) -> Result<(), PackError> {
    object_encode(
        path_key(path),
        |k| (ArcStr::from(k), ()),
        |e| &mut e.paths,
        buf,
        |buf| path.0.encode(buf),
    )
}

pub(crate) fn path_decode(buf: &mut impl Buf) -> Result<ModPath, PackError> {
    object_decode(buf, |sub| Ok(ModPath(Pack::decode(sub)?)), |b| path_decode(b))
}

/// A resolution cell is an object: written once, referenced afterwards,
/// so references that share a cell share it again after decode. Its
/// contents are a tag, `CELL_EMPTY`, `CELL_LIVE` and the definition,
/// `CELL_DEAD` for a definition gone before the write, or `CELL_TRAIT`
/// and the trait's id.
const CELL_EMPTY: u8 = 0;
const CELL_LIVE: u8 = 1;
const CELL_DEAD: u8 = 2;
const CELL_TRAIT: u8 = 3;

/// The cell's state, cloned out: the definition can reach this cell
/// again and the lock is not reentrant.
enum CellState {
    Empty,
    Live(Resolved),
    Dead,
    Trait(crate::typ::TraitId),
}

fn cell_state(cell: &RefCell) -> CellState {
    use crate::typ::Resolution;
    match cell.get() {
        None => CellState::Empty,
        Some(Resolution::Trait(id)) => CellState::Trait(*id),
        Some(Resolution::Def(_, w)) => match w.upgrade() {
            Some(r) => CellState::Live(r),
            None => CellState::Dead,
        },
    }
}

pub(crate) fn refcell_len(cell: &RefCell) -> usize {
    let key = Arc::as_ptr(cell) as usize;
    object_len(&key, |k| (*k, cell.clone()), |e| &mut e.refcells)
}

pub(crate) fn refcell_encode<B: BufMut>(
    cell: &RefCell,
    buf: &mut B,
) -> Result<(), PackError> {
    let key = Arc::as_ptr(cell) as usize;
    object_encode(
        &key,
        |k| (*k, cell.clone()),
        |e| &mut e.refcells,
        buf,
        |buf| match cell_state(cell) {
            CellState::Empty => Ok(buf.put_u8(CELL_EMPTY)),
            CellState::Dead => Ok(buf.put_u8(CELL_DEAD)),
            CellState::Live(r) => {
                buf.put_u8(CELL_LIVE);
                resolved_encode(&r, buf)
            }
            CellState::Trait(id) => {
                buf.put_u8(CELL_TRAIT);
                id.inner().encode(buf)
            }
        },
    )
}

pub(crate) fn refcell_decode(buf: &mut impl Buf) -> Result<RefCell, PackError> {
    shared_decode(
        buf,
        built::<RefCell>,
        |sub| {
            // Entered before its contents: the definition can reach this
            // cell again.
            use crate::typ::{Resolution, TraitId};
            let cell: RefCell = Arc::new(std::sync::OnceLock::new());
            if !enter(Obj::RefCell(cell.clone()))? {
                return Err(PackError::InvalidFormat);
            }
            if !sub.has_remaining() {
                return Err(PackError::BufferShort);
            }
            match sub.get_u8() {
                CELL_EMPTY => {}
                CELL_LIVE => {
                    let (id, w) = resolved_decode_weak(sub)?;
                    let _ = cell.set(Resolution::Def(id, w));
                }
                CELL_DEAD => {
                    let _ = cell
                        .set(Resolution::Def(crate::typ::TypeDefId::new(), Weak::new()));
                }
                CELL_TRAIT => {
                    let _ = cell
                        .set(Resolution::Trait(TraitId::from_inner(u64::decode(sub)?)));
                }
                _ => return Err(PackError::UnknownTag),
            }
            Ok(cell)
        },
        |b| refcell_decode(b),
        unknown_tag,
    )
}

pub(crate) fn resolved_len(r: &Resolved) -> usize {
    let key = sync::Arc::as_ptr(r) as usize;
    object_len(&key, |k| (*k, r.clone()), |e| &mut e.resolveds)
}

#[doc(hidden)]
pub fn resolved_encode<B: BufMut>(r: &Resolved, buf: &mut B) -> Result<(), PackError> {
    let key = sync::Arc::as_ptr(r) as usize;
    object_encode(
        &key,
        |k| (*k, r.clone()),
        |e| &mut e.resolveds,
        buf,
        |buf| crate::typ::resolved_encode(r, buf),
    )
}

/// A definition decoded, or one still being decoded (only a cell
/// inside it can meet it then).
enum ResolvedRead {
    Built(Resolved),
    Building(crate::typ::TypeDefId, Weak<ResolvedRef>),
}

fn resolved_read(buf: &mut impl Buf) -> Result<ResolvedRead, PackError> {
    shared_decode(
        buf,
        |ord| {
            decoding(|d| match d.get::<Resolved>(ord) {
                Some(r) => Some(ResolvedRead::Built(r)),
                None => d
                    .resolving
                    .get(&ord)
                    .cloned()
                    .map(|(id, w)| ResolvedRead::Building(id, w)),
            })
            .flatten()
        },
        |sub| {
            let at = decoding(|d| d.defining.last().copied())
                .flatten()
                .ok_or(PackError::InvalidFormat)?;
            // Built cyclic: the cells in its body take the weak half
            // before the definition exists.
            let id = crate::typ::TypeDefId::new();
            let mut failed = None;
            let r = sync::Arc::new_cyclic(|w| {
                decoding(|d| d.resolving.insert(at, (id, w.clone())));
                crate::typ::resolved_decode(id, sub).unwrap_or_else(|e| {
                    failed = Some(e);
                    ResolvedRef::with_id(
                        id,
                        ModPath::root(),
                        Default::default(),
                        Arc::default(),
                        Arc::from_iter([]),
                        Type::Bottom,
                    )
                })
            });
            decoding(|d| d.resolving.remove(&at));
            if let Some(e) = failed {
                return Err(e);
            }
            if !enter(Obj::Resolved(r.clone()))? {
                return Err(PackError::InvalidFormat);
            }
            Ok(ResolvedRead::Built(r))
        },
        |b| resolved_read(b),
        unknown_tag,
    )
}

/// A typedef's definition; one still being decoded is a malformed image,
/// since no definition contains its own typedef.
#[doc(hidden)]
pub fn resolved_decode(buf: &mut impl Buf) -> Result<Resolved, PackError> {
    match resolved_read(buf)? {
        ResolvedRead::Built(r) => Ok(r),
        ResolvedRead::Building(..) => Err(PackError::InvalidFormat),
    }
}

/// A typedef's definition, or the weak half of one still being decoded.
#[doc(hidden)]
pub fn resolved_decode_weak(
    buf: &mut impl Buf,
) -> Result<(crate::typ::TypeDefId, Weak<ResolvedRef>), PackError> {
    Ok(match resolved_read(buf)? {
        ResolvedRead::Built(r) => (r.def_key(), sync::Arc::downgrade(&r)),
        ResolvedRead::Building(id, w) => (id, w),
    })
}

#[doc(hidden)]
pub fn flags_encode(
    flags: BitFlags<CFlag>,
    buf: &mut impl BufMut,
) -> Result<(), PackError> {
    buf.put_u64(flags.bits());
    Ok(())
}

/// Upper bound on initial container preallocation when decoding a table
/// count from an image, preventing OOM aborts on bogus counts while keeping
/// valid large tables fast.
pub const PREALLOC_CAP: usize = 4096;

/// Validate that `count` items of at least `min_elem_bytes` each can fit in
/// `remaining` bytes (rejecting bogus counts with [`PackError::InvalidFormat`])
/// and return a safe initial capacity capped at [`PREALLOC_CAP`].
#[inline]
pub fn capped_capacity(
    count: usize,
    remaining: usize,
    min_elem_bytes: usize,
) -> Result<usize, PackError> {
    let step = min_elem_bytes.max(1);
    if count > remaining / step {
        return Err(PackError::InvalidFormat);
    }
    Ok(count.min(PREALLOC_CAP))
}

/// Decode a varint item count and validate that `count` items of at least
/// `min_elem_bytes` each can fit in `buf.remaining()`, rejecting bogus length
/// bombs immediately with [`PackError::InvalidFormat`].
#[inline]
pub fn decode_count(
    buf: &mut impl Buf,
    min_elem_bytes: usize,
) -> Result<usize, PackError> {
    let count =
        usize::try_from(decode_varint(buf)?).map_err(|_| PackError::InvalidFormat)?;
    let step = min_elem_bytes.max(1);
    if count > buf.remaining() / step {
        return Err(PackError::InvalidFormat);
    }
    Ok(count)
}

/// A count an image declares for what follows it: at most the bytes
/// left in `buf` (each counted item taking at least one). Inside a
/// definition `buf` is bounded to that definition's extent; in the image
/// body it spans the remaining body, so callers sizing a preallocation
/// from the count should cap it with [`prealloc`].
#[doc(hidden)]
pub fn count_decode(buf: &mut impl Buf) -> Result<usize, PackError> {
    let n = usize::try_from(decode_varint(buf)?).map_err(|_| PackError::TooBig)?;
    if n > buf.remaining() {
        return Err(PackError::TooBig);
    }
    Ok(n)
}

/// Cap a decoded count for `with_capacity` preallocation so a corrupt
/// count inside a large buffer cannot over-allocate before item decoding
/// fails.
#[doc(hidden)]
pub const fn prealloc(n: usize) -> usize {
    const MAX: usize = 1024;
    if n < MAX { n } else { MAX }
}

#[doc(hidden)]
pub fn flags_decode(buf: &mut impl Buf) -> Result<BitFlags<CFlag>, PackError> {
    if buf.remaining() < 8 {
        return Err(PackError::BufferShort);
    }
    BitFlags::from_bits(buf.get_u64()).map_err(|_| PackError::InvalidFormat)
}

pub(crate) fn pos_len(p: &SourcePosition) -> usize {
    <i32 as Pack>::encoded_len(&p.line) + <i32 as Pack>::encoded_len(&p.column)
}

pub(crate) fn pos_encode(
    p: &SourcePosition,
    buf: &mut impl BufMut,
) -> Result<(), PackError> {
    <i32 as Pack>::encode(&p.line, buf)?;
    <i32 as Pack>::encode(&p.column, buf)
}

pub(crate) fn pos_decode(buf: &mut impl Buf) -> Result<SourcePosition, PackError> {
    let line = <i32 as Pack>::decode(buf)?;
    let column = <i32 as Pack>::decode(buf)?;
    Ok(SourcePosition { line, column })
}

/// A file path as its bytes, so a path that is not UTF-8 survives.
#[cfg(unix)]
fn path_bytes(p: &std::path::Path) -> Result<&[u8], PackError> {
    use std::os::unix::ffi::OsStrExt;
    Ok(p.as_os_str().as_bytes())
}

#[cfg(not(unix))]
fn path_bytes(p: &std::path::Path) -> Result<&[u8], PackError> {
    p.to_str().map(str::as_bytes).ok_or(PackError::InvalidFormat)
}

#[cfg(unix)]
fn path_from_bytes(b: &[u8]) -> Result<PathBuf, PackError> {
    use std::os::unix::ffi::OsStrExt;
    Ok(PathBuf::from(std::ffi::OsStr::from_bytes(b)))
}

#[cfg(not(unix))]
fn path_from_bytes(b: &[u8]) -> Result<PathBuf, PackError> {
    std::str::from_utf8(b).map(PathBuf::from).map_err(|_| PackError::InvalidFormat)
}

fn source_encode(s: &Source, buf: &mut impl BufMut) -> Result<(), PackError> {
    match s {
        Source::File(p) => {
            let b = path_bytes(p)?;
            buf.put_u8(0);
            encode_varint(b.len() as u64, buf);
            buf.put_slice(b);
            Ok(())
        }
        Source::Netidx(p) => {
            buf.put_u8(1);
            p.encode(buf)
        }
        Source::Vfs(s) => {
            buf.put_u8(2);
            s.encode(buf)
        }
        Source::Program => {
            buf.put_u8(4);
            Ok(())
        }
        Source::Unspecified => {
            buf.put_u8(3);
            Ok(())
        }
    }
}

fn source_decode(buf: &mut impl Buf) -> Result<Source, PackError> {
    if !buf.has_remaining() {
        return Err(PackError::BufferShort);
    }
    match buf.get_u8() {
        0 => {
            let n = decode_count(buf, 1).map_err(|_| PackError::BufferShort)?;
            if buf.chunk().len() < n {
                return Err(PackError::BufferShort);
            }
            let p = path_from_bytes(&buf.chunk()[..n])?;
            buf.advance(n);
            Ok(Source::File(p))
        }
        1 => Ok(Source::Netidx(Pack::decode(buf)?)),
        2 => Ok(Source::Vfs(Pack::decode(buf)?)),
        3 => Ok(Source::Unspecified),
        4 => Ok(Source::Program),
        _ => Err(PackError::UnknownTag),
    }
}

/// An origin is an image object keyed by its address, its parent a
/// reference; it has no encoding outside a session. (`Arc<Origin>` cannot
/// carry the impl itself: the orphan rule.)
pub(crate) fn origin_len(ori: &Arc<Origin>) -> usize {
    let key = Arc::as_ptr(ori) as usize;
    object_len(&key, |k| (*k, ori.clone()), |e| &mut e.origins)
}

pub(crate) fn origin_encode(
    ori: &Arc<Origin>,
    buf: &mut impl BufMut,
) -> Result<(), PackError> {
    let key = Arc::as_ptr(ori) as usize;
    object_encode(
        &key,
        |k| (*k, ori.clone()),
        |e| &mut e.origins,
        buf,
        |buf| {
            match &ori.parent {
                Some(p) => {
                    buf.put_u8(1);
                    origin_encode(p, buf)?;
                }
                None => buf.put_u8(0),
            }
            source_encode(&ori.source, buf)?;
            ori.text.encode(buf)?;
            ori.load.encode(buf)
        },
    )
}

const MAX_ORIGIN_DEPTH: usize = 1024;

pub(crate) fn origin_decode(buf: &mut impl Buf) -> Result<Arc<Origin>, PackError> {
    origin_decode_depth(buf, 0)
}

fn origin_decode_depth(
    buf: &mut impl Buf,
    depth: usize,
) -> Result<Arc<Origin>, PackError> {
    if depth > MAX_ORIGIN_DEPTH {
        return Err(PackError::InvalidFormat);
    }
    object_decode(
        buf,
        |sub| {
            if !sub.has_remaining() {
                return Err(PackError::BufferShort);
            }
            let parent = match sub.get_u8() {
                0 => None,
                1 => {
                    let next = depth + 1;
                    let p = if depth & 31 == 0 {
                        crate::stack::ensure_sufficient(|| origin_decode_depth(sub, next))
                    } else {
                        origin_decode_depth(sub, next)
                    }?;
                    Some(p)
                }
                _ => return Err(PackError::UnknownTag),
            };
            let source = source_decode(sub)?;
            let text: ArcStr = Pack::decode(sub)?;
            let load: u32 = Pack::decode(sub)?;
            Ok(Arc::new(Origin::new(parent, source, text).loaded(load)))
        },
        |b| origin_decode_depth(b, depth),
    )
}

/// A type variable under an image: the wrapper (name, id, frozen) and
/// its cell (bound type, constraints, refusal) are separate objects,
/// each written once. Both are registered before their contents, so a
/// cell that reaches its own wrapper through a constraint decodes.
pub(crate) fn tvar_len(tv: &TVar) -> usize {
    let key = tv.wrapper_addr();
    object_len(&key, |k| (*k, tv.clone()), |e| &mut e.tvars)
}

/// A boxed slice on the wire as the `Vec` it decodes to.
#[doc(hidden)]
pub fn slice_len<T: Pack>(xs: &[T]) -> usize {
    varint_len(xs.len() as u64) + xs.iter().map(|x| x.encoded_len()).sum::<usize>()
}

#[doc(hidden)]
pub fn slice_encode<T: Pack>(xs: &[T], buf: &mut impl BufMut) -> Result<(), PackError> {
    encode_varint(xs.len() as u64, buf);
    for x in xs {
        x.encode(buf)?;
    }
    Ok(())
}

/// The address of an object a session writes once and references
/// afterwards.
pub(crate) fn key<T>(object: &T) -> usize {
    (object as *const T).addr()
}

/// Run `f` over the buffer's contiguous remainder, which is a slice of
/// the image, and advance the buffer by what `f` consumed.
#[doc(hidden)]
pub fn with_slice<T>(
    buf: &mut impl Buf,
    f: impl FnOnce(&mut &[u8]) -> Result<T, PackError>,
) -> Result<T, PackError> {
    let mut sub = buf.chunk();
    let len = sub.len();
    let r = f(&mut sub);
    let consumed = len - sub.len();
    buf.advance(consumed);
    r
}

/// Decode the object defined for `ord` with `full`, its whole codec,
/// which enters it in the store as a side effect. A decode that meets
/// the object it is inside builds it again from here. Every cycle of a
/// valid image passes through a kind entered before its contents, so it
/// enters an object before it meets a definition again; an entry with
/// nothing entered since that definition's last is a cycle in the image.
/// Entries stay finite: each enters a slot, and the slots are counted.
#[doc(hidden)]
pub fn decode_at<T>(
    ord: u32,
    full: impl FnOnce(&mut &[u8]) -> Result<T, PackError>,
) -> Result<T, PackError> {
    let (ptr, len, at, end, prev, prev_allow, mark) = decoding(|d| {
        if d.depth >= MAX_DECODE_DEPTH {
            return None;
        }
        let (at, span_len) = *d.offsets.get(ord as usize)?;
        if d.objects.get(ord as usize)?.is_some() || d.resolving.contains_key(&ord) {
            return None;
        }
        let at = usize::try_from(at).ok()?;
        let span_len = usize::try_from(span_len).ok()?;
        let end = at.checked_add(span_len)?;
        if d.image.get(at..end).and_then(|s| s.first()) != Some(&DEF) {
            return None;
        }
        let built = d.built;
        if d.active.get(&ord) == Some(&built) {
            return None;
        }
        let prev = d.active.insert(ord, built);
        let prev_allow = std::mem::replace(&mut d.allow_def, true);
        d.defining.push(ord);
        d.depth += 1;
        Some((
            d.image.as_ptr(),
            d.image.len(),
            at,
            end,
            prev,
            prev_allow,
            d.entered.len(),
        ))
    })
    .flatten()
    .ok_or(PackError::InvalidFormat)?;
    // SAFETY: `DecodeImage` holds `&mut ImageDecoder` across this scope and
    // `ImageDecoder::image` is immutable after construction.
    let image = unsafe { std::slice::from_raw_parts(ptr, len) };
    let r = crate::stack::ensure_sufficient(|| {
        let mut slice = &image[at..end];
        let v = full(&mut slice)?;
        if slice.has_remaining() {
            return Err(PackError::InvalidFormat);
        }
        Ok(v)
    });
    decoding(|d| {
        d.depth -= 1;
        d.allow_def = prev_allow;
        d.defining.pop();
        match prev {
            Some(p) => d.active.insert(ord, p),
            None => d.active.remove(&ord),
        };
        if r.is_err() {
            for ord in d.entered.drain(mark..) {
                d.objects[ord as usize] = None;
                d.built -= 1;
            }
        } else if d.defining.is_empty() {
            d.entered.clear();
        }
    });
    r
}

/// An object's place in the session: the ordinal every occurrence
/// names, assigned at first sight, whether its definition has been
/// written, and what keeps the object alive for the session.
#[doc(hidden)]
pub struct Slot<P = ()> {
    ord: u32,
    defined: bool,
    _pin: P,
}

pub(crate) type ContentTable = Table<Box<[u8]>>;

fn new_ordinal(e: &mut ImageEncoder) -> Option<u32> {
    if e.finished {
        return None;
    }
    let ord = e.offsets.len() as u32;
    e.offsets.push(None);
    Some(ord)
}

/// The image length of the object at `key`: a reference, always, so a
/// length is exact whatever was measured or written before it. At the
/// first sight `owned` builds the table's key and pin and the object
/// takes its ordinal; its definition is written elsewhere. An image
/// object has no encoding outside a session.
#[doc(hidden)]
pub fn object_len<K, Q, P>(
    key: &Q,
    owned: impl FnOnce(&Q) -> (K, P),
    table: impl Fn(&mut ImageEncoder) -> &mut Table<K, P>,
) -> usize
where
    K: std::hash::Hash + Eq + std::borrow::Borrow<Q>,
    Q: std::hash::Hash + Eq + ?Sized,
{
    let ord = encoding(|e| match table(e).get(key) {
        Some(s) => Some(s.ord),
        None => {
            let ord = new_ordinal(e)?;
            let (k, _pin) = owned(key);
            table(e).insert(k, Slot { ord, defined: false, _pin });
            Some(ord)
        }
    })
    .flatten();
    ord.map_or(0, |ord| 1 + varint_len(ord as u64))
}

/// Write a reference to the object and, the first time, its definition
/// to the definitions area. The object is defined before its contents
/// are written, so an occurrence of it inside them is a reference too.
/// Outside a session, an error.
#[doc(hidden)]
pub fn object_encode<K, Q, P, B: BufMut>(
    key: &Q,
    owned: impl FnOnce(&Q) -> (K, P),
    table: impl Fn(&mut ImageEncoder) -> &mut Table<K, P>,
    buf: &mut B,
    contents: impl FnOnce(&mut ImageBuf) -> Result<(), PackError>,
) -> Result<(), PackError>
where
    K: std::hash::Hash + Eq + std::borrow::Borrow<Q>,
    Q: std::hash::Hash + Eq + ?Sized,
{
    let seen = encoding(|e| {
        let finished = e.finished;
        match table(e).get_mut(key) {
            Some(s) if s.defined => Some((s.ord, false)),
            Some(s) => (!finished).then(|| {
                s.defined = true;
                (s.ord, true)
            }),
            None => {
                let ord = new_ordinal(e)?;
                let (k, _pin) = owned(key);
                table(e).insert(k, Slot { ord, defined: true, _pin });
                Some((ord, true))
            }
        }
    })
    .flatten();
    let (ord, first) = seen.ok_or(PackError::InvalidFormat)?;
    buf.put_u8(REF);
    encode_varint(ord as u64, buf);
    if !first {
        return Ok(());
    }
    let mut def = encoding(|e| e.scratch.pop()).flatten().unwrap_or_default();
    def.put_u8(DEF);
    let written = crate::stack::ensure_sufficient(|| contents(&mut def));
    encoding(|e| {
        if written.is_ok() {
            e.offsets[ord as usize] = Some((e.defs.len() as u64, def.0.len() as u64));
            e.defs.put_slice(&def.0);
        }
        def.0.clear();
        e.scratch.push(def);
    });
    written
}

/// The ordinal the object reference at the head of `buf` names, read
/// without decoding the object, for [`object_at`] later.
#[doc(hidden)]
pub fn object_ref(buf: &mut impl Buf) -> Result<u32, PackError> {
    with_slice(buf, |sub| {
        if !sub.has_remaining() {
            return Err(PackError::BufferShort);
        }
        match sub.get_u8() {
            REF => ref_ord(sub),
            _ => Err(PackError::InvalidFormat),
        }
    })
}

/// The object `ord` names: the session's, or decoded with `full`.
pub(crate) fn object_at<T: Object>(
    ord: u32,
    full: impl FnOnce(&mut &[u8]) -> Result<T, PackError>,
) -> Result<T, PackError> {
    match built::<T>(ord) {
        Some(t) => Ok(t),
        None => decode_at(ord, full),
    }
}

/// The ordinal a reference names.
#[doc(hidden)]
pub fn ref_ord(sub: &mut &[u8]) -> Result<u32, PackError> {
    u32::try_from(decode_varint(sub)?).map_err(|_| PackError::InvalidFormat)
}

/// The object built for `ord`, if it has been.
#[doc(hidden)]
pub fn built<T: Object>(ord: u32) -> Option<T> {
    decoding(|d| d.get::<T>(ord)).flatten()
}

/// Enter `obj` in the slot of the definition being decoded, saying
/// whether it took the slot.
#[doc(hidden)]
pub fn enter(obj: Obj) -> Result<bool, PackError> {
    decoding(|d| d.enter(obj)).unwrap_or(Err(PackError::InvalidFormat))
}

/// Read an object written by [`object_encode`]: a reference clones the
/// store's object or decodes its definition with `full`; a definition
/// decodes `contents` and enters it.
pub(crate) fn object_decode<T: Object>(
    buf: &mut impl Buf,
    contents: impl FnOnce(&mut &[u8]) -> Result<T, PackError>,
    full: impl FnOnce(&mut &[u8]) -> Result<T, PackError>,
) -> Result<T, PackError> {
    shared_decode(
        buf,
        built::<T>,
        |sub| {
            let v = contents(sub)?;
            if enter(v.clone().into_obj())? {
                return Ok(v);
            }
            // a cycle through the object built it first: every occurrence
            // is that one
            let stored = decoding(|d| d.defining.last().and_then(|ord| d.get::<T>(*ord)));
            stored.flatten().ok_or(PackError::InvalidFormat)
        },
        full,
        unknown_tag,
    )
}

/// The frame every shared object decodes through: a REF is the object
/// `built` finds, else its definition decoded again from its offset by
/// `full`; a DEF is `def`'s, which enters the object; any other tag is
/// `other`'s.
#[doc(hidden)]
pub fn shared_decode<T>(
    buf: &mut impl Buf,
    built: impl FnOnce(u32) -> Option<T>,
    def: impl FnOnce(&mut &[u8]) -> Result<T, PackError>,
    full: impl FnOnce(&mut &[u8]) -> Result<T, PackError>,
    other: impl FnOnce(u8) -> Result<T, PackError>,
) -> Result<T, PackError> {
    with_slice(buf, |sub| {
        if !sub.has_remaining() {
            return Err(PackError::BufferShort);
        }
        match sub.get_u8() {
            REF => {
                let ord = ref_ord(sub)?;
                match built(ord) {
                    Some(v) => Ok(v),
                    None => decode_at(ord, full),
                }
            }
            DEF => {
                let allowed = decoding(|d| std::mem::replace(&mut d.allow_def, false))
                    .unwrap_or(false);
                if !allowed {
                    return Err(PackError::InvalidFormat);
                }
                def(sub)
            }
            tag => other(tag),
        }
    })
}

#[doc(hidden)]
pub fn unknown_tag<T>(_: u8) -> Result<T, PackError> {
    Err(PackError::UnknownTag)
}

/// A type node whose key the session holds: kept alive with it, so its
/// address names it alone for the session. Every address a key names is
/// pinned by the session for as long as the key can be met again: a
/// node dropped after its encode could have its address come back as
/// another node's key.
#[allow(dead_code)]
pub(crate) enum KeyedNode {
    Types(GcSlice<Type>),
    Type(Gc<Type>),
    Fn(Gc<FnType>),
    Fields(GcSlice<(ArcStr, Type, WrittenAt)>),
    Map(Gc<MapType>),
}

/// Append the interned key of the shared type node at `ptr`, walking
/// it once per session; `keep` is the node, held with its key.
pub(crate) fn shared_key(
    ptr: usize,
    keep: impl FnOnce() -> KeyedNode,
    out: &mut Vec<u8>,
    walk: impl FnOnce(&mut Vec<u8>),
) {
    let known = encoding(|e| e.type_keys.get(&ptr).map(|(_, id)| *id)).flatten();
    let id = match known {
        Some(id) => id,
        None => {
            let start = out.len();
            crate::stack::ensure_sufficient(|| walk(out));
            // outside a session the node's key stays written out whole
            let Some(id) = encoding(|e| {
                let next = e.key_ids.len() as u64;
                let id = match e.key_ids.get(&out[start..]) {
                    Some(id) => *id,
                    None => {
                        e.key_ids.insert(out[start..].into(), next);
                        next
                    }
                };
                e.type_keys.insert(ptr, (keep(), id));
                id
            }) else {
                return;
            };
            out.truncate(start);
            id
        }
    };
    encode_varint(id, out);
}

/// Build a key in a buffer the session keeps for reuse and run `f`
/// over it; `f` may build nested keys.
fn with_key<R>(walk: impl FnOnce(&mut Vec<u8>), f: impl FnOnce(&[u8]) -> R) -> R {
    let mut key = encoding(|e| e.key_scratch.pop()).flatten().unwrap_or_default();
    key.clear();
    walk(&mut key);
    let r = f(&key);
    encoding(|e| e.key_scratch.push(key));
    r
}

/// A content table's key is its own bytes; nothing to pin.
fn content_owned(k: &[u8]) -> (Box<[u8]>, ()) {
    (Box::from(k), ())
}

pub(crate) fn type_len(t: &Type) -> usize {
    with_key(
        |key| t.content_key(key),
        |key| object_len(key, content_owned, |e| &mut e.types),
    )
}

pub(crate) fn type_encode<B: BufMut>(
    t: &Type,
    buf: &mut B,
    contents: impl FnOnce(&mut ImageBuf) -> Result<(), PackError>,
) -> Result<(), PackError> {
    with_key(
        |key| t.content_key(key),
        |key| object_encode(key, content_owned, |e| &mut e.types, buf, contents),
    )
}

pub(crate) fn fntype_len(t: &FnType) -> usize {
    with_key(
        |key| t.content_key(key),
        |key| object_len(key, |k| fntype_owned(t, k), |e| &mut e.fntypes),
    )
}

/// A function type's key and its pin: the key names its `LambdaIds` by
/// address, which must name it alone for the session.
fn fntype_owned(t: &FnType, k: &[u8]) -> (Box<[u8]>, LambdaIds) {
    (Box::from(k), t.lambda_ids.clone())
}

pub(crate) fn fntype_encode<B: BufMut>(
    t: &FnType,
    buf: &mut B,
    contents: impl FnOnce(&mut ImageBuf) -> Result<(), PackError>,
) -> Result<(), PackError> {
    with_key(
        |key| t.content_key(key),
        |key| {
            object_encode(key, |k| fntype_owned(t, k), |e| &mut e.fntypes, buf, contents)
        },
    )
}

/// The address an expression is keyed by: that of the session's clone
/// of the first expression seen with its id and contents (a node's
/// spec is a clone of the tree it was compiled from). Outside a
/// session, its own.
pub(crate) fn expr_key(e: &Expr) -> usize {
    encoding(|enc| {
        let seen = enc.exprs_by_id.entry(e.id).or_default();
        match seen.iter().find(|kept| kept.same_tree(e)) {
            Some(kept) => key(&**kept),
            None => {
                seen.push(Box::new(e.clone()));
                key(&**seen.last().expect("just pushed"))
            }
        }
    })
    .unwrap_or_else(|| key(e))
}

pub(crate) fn tvar_encode(tv: &TVar, buf: &mut impl BufMut) -> Result<(), PackError> {
    let key = tv.wrapper_addr();
    object_encode(
        &key,
        |k| (*k, tv.clone()),
        |e| &mut e.tvars,
        buf,
        |buf| match tv.image_parts() {
            TVarImage::Cell(id, cell) => {
                0u8.encode(buf)?;
                tv.name.encode(buf)?;
                id.encode(buf)?;
                cell_encode(&cell, buf)
            }
            TVarImage::Frozen { id, cell_id, constraints } => {
                1u8.encode(buf)?;
                tv.name.encode(buf)?;
                id.encode(buf)?;
                frozen_cell_encode(cell_id, constraints, buf)
            }
        },
    )
}

fn frozen_cell_encode(
    cell_id: usize,
    constraints: &GcSlice<Type>,
    buf: &mut impl BufMut,
) -> Result<(), PackError> {
    object_encode(
        &cell_id,
        |k| (*k, constraints.clone()),
        |e| &mut e.frozen_cells,
        buf,
        |buf| slice_encode(constraints, buf),
    )
}

pub(crate) fn settled_len(s: &Arc<Settled>) -> usize {
    if is_encoding() {
        object_len(&(Arc::as_ptr(s) as usize), |k| (*k, s.clone()), |e| &mut e.settled)
    } else {
        s.name.encoded_len()
            + s.typ.encoded_len()
            + varint_len(s.above.len() as u64)
            + s.above.iter().map(Pack::encoded_len).sum::<usize>()
            + 2
    }
}

pub(crate) fn settled_encode(
    s: &Arc<Settled>,
    buf: &mut impl BufMut,
) -> Result<(), PackError> {
    let key = Arc::as_ptr(s) as usize;
    object_encode(
        &key,
        |k| (*k, s.clone()),
        |e| &mut e.settled,
        buf,
        |buf| {
            s.name.encode(buf)?;
            s.typ.encode(buf)?;
            slice_encode(&s.above, buf)?;
            s.demanded.encode(buf)?;
            s.at_input_end.encode(buf)
        },
    )
}

pub(crate) fn settled_decode(buf: &mut impl Buf) -> Result<Arc<Settled>, PackError> {
    object_decode(
        buf,
        |sub| {
            let name = Pack::decode(sub)?;
            let typ = Pack::decode(sub)?;
            let above: Vec<Type> = Pack::decode(sub)?;
            let demanded = bool::decode(sub)?;
            let at_input_end = bool::decode(sub)?;
            Ok(Arc::new(Settled {
                id: SettledId::new(),
                name,
                typ,
                above: above.into_boxed_slice(),
                demanded,
                at_input_end,
            }))
        },
        |b| settled_decode(b),
    )
}

fn cell_encode(cell: &CellRef, buf: &mut impl BufMut) -> Result<(), PackError> {
    let key = cell.addr();
    object_encode(
        &key,
        |k| (*k, cell.clone()),
        |e| &mut e.cells,
        buf,
        |buf| {
            let (typ, declared, upper, below, facts, level) = {
                let c = cell.read();
                let TCell {
                    binding,
                    above,
                    lower,
                    facts,
                    level,
                    task: _,
                    ground: _,
                    kept: _,
                    of_binding: _,
                    place: _,
                    written: _,
                    solving: _,
                } = &*c;
                (
                    binding.clone(),
                    above.declared().to_vec(),
                    above.upper().to_vec(),
                    lower.to_vec(),
                    *facts,
                    *level,
                )
            };
            typ.encode(buf)?;
            slice_encode(&declared, buf)?;
            slice_encode(&upper, buf)?;
            slice_encode(&below, buf)?;
            facts.bits().encode(buf)?;
            level.encode(buf)?;
            // what a check by bounds keeps of the cell for a scheme's
            // instances
            let c = cell.read();
            match c.solving.as_ref() {
                None => false.encode(buf),
                Some(k) => {
                    true.encode(buf)?;
                    k.image_encode(buf)
                }
            }
        },
    )
}

pub(crate) fn tvar_decode(buf: &mut impl Buf) -> Result<TVar, PackError> {
    shared_decode(
        buf,
        built::<TVar>,
        |sub| match u8::decode(sub)? {
            0 => {
                let name = Pack::decode(sub)?;
                let id = TVarId::decode(sub)?;
                // Entered over a placeholder before its cell: the cell's
                // bound type or a constraint can reach this wrapper.
                let tv = TVar::from_parts_placeholder(name, id);
                if !enter(Obj::TVar(tv.clone()))? {
                    return Err(PackError::InvalidFormat);
                }
                let cell = cell_decode(sub)?;
                tv.init_cell(cell);
                Ok(tv)
            }
            1 => {
                let name = Pack::decode(sub)?;
                let id = TVarId::decode(sub)?;
                let fc = frozen_cell_decode(sub)?;
                let tv = TVar::from_frozen(
                    name,
                    id,
                    fc.cell_id,
                    current_task(),
                    fc.constraints,
                );
                if !enter(Obj::TVar(tv.clone()))? {
                    return Err(PackError::InvalidFormat);
                }
                Ok(tv)
            }
            _ => Err(PackError::InvalidFormat),
        },
        |b| tvar_decode(b),
        unknown_tag,
    )
}

fn frozen_cell_decode(buf: &mut impl Buf) -> Result<FrozenCell, PackError> {
    object_decode(
        buf,
        |sub| {
            let constraints: Vec<Type> = Pack::decode(sub)?;
            Ok(FrozenCell {
                cell_id: fresh_cell_id(),
                constraints: GcSlice::from_iter(constraints),
            })
        },
        |b| frozen_cell_decode(b),
    )
}

fn cell_decode(buf: &mut impl Buf) -> Result<CellRef, PackError> {
    shared_decode(
        buf,
        built::<CellRef>,
        |sub| {
            // Entered before its contents: a bound type can reach the
            // cell again.
            let cell = CellRef::new(CellLock::default());
            if !enter(Obj::Cell(cell.clone()))? {
                return Err(PackError::InvalidFormat);
            }
            let typ = Pack::decode(sub)?;
            let declared: Vec<Type> = Pack::decode(sub)?;
            let upper: Vec<Type> = Pack::decode(sub)?;
            let below: Vec<_> = Pack::decode(sub)?;
            let facts = BitFlags::from_bits(u8::decode(sub)?)
                .map_err(|_| PackError::InvalidFormat)?;
            let level = Pack::decode(sub)?;
            let mut c = cell.write();
            c.level = level;
            c.binding = typ;
            c.above.set(declared, upper);
            c.lower = below.into_iter().collect();
            c.facts = facts;
            drop(c);
            if bool::decode(sub)? {
                let known = crate::typ::bounds::Known::image_decode(sub)?;
                cell.write().solving = Some(Box::new(known))
            }
            Ok(cell)
        },
        |b| cell_decode(b),
        unknown_tag,
    )
}

/// An image a test wrote: its body, then the definitions.
#[cfg(test)]
pub(crate) struct Packed {
    pub(crate) image: Bytes,
    body: usize,
    offsets: Vec<(u64, u64)>,
}

#[cfg(test)]
impl Packed {
    /// Close the image `buf` holds the body of.
    pub(crate) fn new(enc: &mut ImageEncoder, mut buf: ImageBuf) -> Self {
        let body = buf.len();
        let offsets = enc.finish(&mut buf);
        Packed { image: buf.freeze(), body, offsets }
    }

    pub(crate) fn body(&self) -> &[u8] {
        &self.image[..self.body]
    }

    /// The objects defined.
    pub(crate) fn definitions(&self) -> usize {
        self.offsets.iter().filter(|(at, _)| *at != u64::MAX).count()
    }

    pub(crate) fn decoder(&self, enc: &ImageEncoder) -> ImageDecoder {
        ImageDecoder::new(enc.counts(), self.image.clone(), self.offsets.clone())
            .expect("a reservable span")
    }
}

#[cfg(test)]
mod test;
