//! What a defined JIT function is made of, kept so a program image can
//! carry it: the machine code, its relocations by symbolic target, and
//! the recipes of the constants the code refers to by address. The
//! cold run installs a function from its record exactly as a warm run
//! does, through `define_function_bytes`.

use crate::{
    FastCall, FastFn, TypedFastFn,
    abstract_value::{self, ParamsKey},
    cost::LoopSite,
    expr::{Expr, ExprId},
    fusion::{
        kernel_abi::{self, KernelSig, SiteLeaf},
        lowering::cast_typed,
    },
    image,
    node::error::QopSite,
    typ::{ResolvedRef, Type},
};
use ahash::{AHashMap, AHashSet};
use arcstr::ArcStr;
use bytes::{Buf, BufMut};
use compact_str::CompactString;
use cranelift_codegen::{
    binemit::Reloc,
    ir::{GlobalValue, LibCall},
};
use netidx_core::pack::{Pack, PackError, decode_varint, encode_varint};
use netidx_value::Value;
use parking_lot::Mutex;
use poolshark::local::LPooled;
use std::{
    fmt,
    sync::{OnceLock, atomic::AtomicBool},
};
use triomphe::Arc;

/// The addresses the module resolves imported constant symbols to,
/// shared with its symbol lookup fn.
pub(crate) type SymbolTable = Arc<Mutex<AHashMap<CompactString, usize>>>;

/// A type a kernel reads, with the definitions its names resolve to: a
/// resolution cell holds its definition weakly, and the typedef nodes of
/// a region fusion replaces are deleted with the region. A kernel
/// outlives the instance it was built for (later instances share it), so
/// the type is a copy no compile epoch owns.
pub struct KernelType {
    pub typ: Type,
    _defs: Vec<std::sync::Arc<ResolvedRef>>,
}

impl fmt::Debug for KernelType {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "{:?}", self.typ)
    }
}

impl KernelType {
    pub fn new(typ: &Type) -> Self {
        let typ = typ.detached();
        let mut cells: LPooled<AHashSet<usize>> = LPooled::take();
        let mut defs: LPooled<AHashMap<usize, std::sync::Arc<ResolvedRef>>> =
            LPooled::take();
        typ.named_defs(&mut cells, &mut defs);
        Self { typ, _defs: defs.drain().map(|(_, r)| r).collect() }
    }
}

/// A pointee the code refers to by address, owned here when it is one,
/// with what a loader needs to recreate it. Every occurrence in a body
/// is an imported data symbol whose address is the pointer itself.
pub enum KernelConst {
    Str(Box<ArcStr>),
    Value(Box<Value>),
    Type(Box<KernelType>),
    QopSite(Box<QopSite>),
    IoSite(Box<crate::IoSite>),
    /// A builtin's plain fast fn, by the builtin's name.
    FastFn {
        name: ArcStr,
        f: FastFn,
    },
    /// A builtin's typed fast fn, by the builtin's name.
    TypedFn {
        name: ArcStr,
        f: TypedFastFn,
    },
    /// The cast pseudo-site's fn.
    Cast,
    SiteLeaf(Arc<SiteLeaf>),
    /// The owning kernel's `site_block_words` cell.
    SiteBlockWords,
    /// An outlined loop's fork point, whatever runs the code.
    LoopSite(Arc<LoopSite>),
    /// A select's coverage-hole report, said once per site.
    NoMatchSite(Box<NoMatchSite>),
    /// An abstract construction site (`T(v)`), sharing one `ParamsKey` cell.
    ConstructSite(Box<ConstructSite>),
}

/// One abstract construction site (`T(v)`): its frozen `Type::Abstract`,
/// its display name, and the shared regular-tree parameter key cell so
/// values minted at this site compute their key once.
pub(crate) struct ConstructSite {
    pub(crate) typ: KernelType,
    pub(crate) name: ArcStr,
    pub(crate) params_key: ParamsKey,
}

impl ConstructSite {
    pub(crate) fn new(typ: &Type, name: ArcStr) -> Self {
        let typ = KernelType::new(typ);
        let params_key = match &typ.typ {
            Type::Abstract { params, .. } => abstract_value::params_key_for(params),
            _ => Arc::new(OnceLock::new()),
        };
        Self { typ, name, params_key }
    }
}

/// Where a fused select matched no arm, and whether that was said.
pub(crate) struct NoMatchSite {
    pub(crate) spec: Arc<Expr>,
    pub(crate) said: AtomicBool,
}

impl NoMatchSite {
    pub(crate) fn new(spec: Arc<Expr>) -> Self {
        Self { spec, said: AtomicBool::new(false) }
    }
}

impl KernelConst {
    /// The address the symbol resolves to; `kernel` is the body's own.
    pub fn pointer(&self, kernel: &KernelSig) -> usize {
        match self {
            KernelConst::Str(b) => &**b as *const ArcStr as usize,
            KernelConst::Value(b) => &**b as *const Value as usize,
            KernelConst::Type(b) => &b.typ as *const Type as usize,
            KernelConst::QopSite(b) => &**b as *const QopSite as usize,
            KernelConst::IoSite(b) => &**b as *const crate::IoSite as usize,
            KernelConst::FastFn { f, .. } => *f as usize,
            KernelConst::TypedFn { f, .. } => *f as usize,
            KernelConst::Cast => cast_typed as *const () as usize,
            KernelConst::SiteLeaf(l) => Arc::as_ptr(l) as *const u8 as usize,
            KernelConst::SiteBlockWords => {
                &kernel.site_block_words as *const std::sync::atomic::AtomicU64 as usize
            }
            KernelConst::LoopSite(l) => Arc::as_ptr(l) as usize,
            KernelConst::NoMatchSite(b) => &**b as *const NoMatchSite as usize,
            KernelConst::ConstructSite(b) => &**b as *const ConstructSite as usize,
        }
    }

    /// Whether one symbol can serve both: equal strings, identical
    /// values, the same leaf, the same fn. Types and `?` sites are never
    /// shared.
    pub(super) fn same_as(&self, other: &KernelConst) -> bool {
        match (self, other) {
            (KernelConst::Str(a), KernelConst::Str(b)) => a == b,
            (KernelConst::Value(a), KernelConst::Value(b)) => identical(a, b),
            (KernelConst::FastFn { f: a, .. }, KernelConst::FastFn { f: b, .. }) => {
                *a as usize == *b as usize
            }
            (KernelConst::TypedFn { f: a, .. }, KernelConst::TypedFn { f: b, .. }) => {
                *a as usize == *b as usize
            }
            (KernelConst::Cast, KernelConst::Cast) => true,
            (KernelConst::SiteLeaf(a), KernelConst::SiteLeaf(b)) => Arc::ptr_eq(a, b),
            (KernelConst::SiteBlockWords, KernelConst::SiteBlockWords) => true,
            (KernelConst::LoopSite(a), KernelConst::LoopSite(b)) => Arc::ptr_eq(a, b),
            _ => false,
        }
    }
}

/// `a` and `b` encode to the same bytes. `==` is not identity: it
/// equates `0.0` with `-0.0`, every NaN with every NaN, and decimals
/// of one value at different scales.
fn identical(a: &Value, b: &Value) -> bool {
    if a != b {
        return false;
    }
    let (mut ab, mut bb): (LPooled<Vec<u8>>, LPooled<Vec<u8>>) =
        (LPooled::take(), LPooled::take());
    a.encode(&mut *ab).is_ok() && b.encode(&mut *bb).is_ok() && *ab == *bb
}

/// A constant while its body is being emitted: the recipe and the
/// function-local global value the code reads it through.
pub(super) struct EmitConst {
    pub(super) recipe: KernelConst,
    pub(super) gv: GlobalValue,
}

/// What a relocation names.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum RelocTarget {
    Helper(ArcStr),
    /// A record in the body's `callees`.
    Callee(u32),
    /// The spill thunk of a record in the body's `callees`.
    CalleeThunk(u32),
    /// The record itself, or for a thunk the body it serves.
    Owner,
    /// The body's own spill thunk.
    Thunk,
    /// One of the body's outlined loops, by its index in `chunks`.
    Chunk(u32),
    LibCall(LibCall),
    /// A record in the body's `consts`.
    Const(u32),
}

#[derive(Debug, Clone)]
pub struct RecordReloc {
    pub offset: u32,
    pub kind: Reloc,
    pub target: RelocTarget,
    pub addend: i64,
}

pub enum RecordKind {
    /// A kernel body; its signature derives from its `KernelSig`. Its
    /// constants are what its code refers to by address; its thunk, a
    /// [`RecordKind::Thunk`], is the one a call enters it through on a
    /// fresh stack segment (every lambda kernel has one, a region's
    /// parent none); its chunks are its outlined loops.
    Kernel {
        consts: Vec<KernelConst>,
        thunk: Option<Arc<BodyRecord>>,
        chunks: Vec<Arc<BodyRecord>>,
    },
    /// The `(args, out)` thunk a call enters a body through on a fresh
    /// stack segment.
    Thunk,
    /// An outlined loop of a kernel body, `(frame, lo, hi, out)`; its
    /// owner is that body.
    Chunk { consts: Vec<KernelConst> },
    /// A region's `(args, out)` wrapper.
    Wrapper,
}

/// One defined function: its code and relocations, plus the records it
/// refers to. Callees are recorded before their callers, so the records
/// form a tree below a region's wrapper; a self reference and the spill
/// thunk stay inside the record.
pub struct BodyRecord {
    pub kind: RecordKind,
    /// The symbol's base name; a loader mints a fresh suffix.
    pub label: ArcStr,
    pub bytes: Box<[u8]>,
    pub align: u64,
    pub relocs: Vec<RecordReloc>,
    pub callees: Vec<Arc<BodyRecord>>,
    /// The kernel a body or thunk belongs to; a wrapper's is its body's.
    pub kernel: Arc<KernelSig>,
}

impl BodyRecord {
    /// The constants the code refers to by address.
    pub fn consts(&self) -> &[KernelConst] {
        match &self.kind {
            RecordKind::Kernel { consts, .. } | RecordKind::Chunk { consts } => consts,
            RecordKind::Thunk | RecordKind::Wrapper => &[],
        }
    }

    pub fn thunk(&self) -> Option<&Arc<BodyRecord>> {
        match &self.kind {
            RecordKind::Kernel { thunk, .. } => thunk.as_ref(),
            RecordKind::Thunk | RecordKind::Chunk { .. } | RecordKind::Wrapper => None,
        }
    }

    pub fn chunks(&self) -> &[Arc<BodyRecord>] {
        match &self.kind {
            RecordKind::Kernel { chunks, .. } => chunks,
            RecordKind::Thunk | RecordKind::Chunk { .. } | RecordKind::Wrapper => &[],
        }
    }
}

impl Drop for BodyRecord {
    fn drop(&mut self) {
        let mut work: LPooled<Vec<Arc<BodyRecord>>> = LPooled::take();
        work.extend(self.callees.drain(..));
        if let RecordKind::Kernel { thunk, chunks, .. } = &mut self.kind {
            if let Some(t) = thunk.take() {
                work.push(t);
            }
            work.extend(chunks.drain(..));
        }
        while let Some(rec) = work.pop() {
            if let Ok(mut inner) = Arc::try_unwrap(rec) {
                work.extend(inner.callees.drain(..));
                if let RecordKind::Kernel { thunk, chunks, .. } = &mut inner.kind {
                    if let Some(t) = thunk.take() {
                        work.push(t);
                    }
                    work.extend(chunks.drain(..));
                }
            }
        }
    }
}

impl std::fmt::Debug for BodyRecord {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        let kind = match self.kind {
            RecordKind::Kernel { .. } => "kernel",
            RecordKind::Thunk => "thunk",
            RecordKind::Chunk { .. } => "chunk",
            RecordKind::Wrapper => "wrapper",
        };
        f.debug_struct("BodyRecord")
            .field("kind", &kind)
            .field("label", &self.label)
            .field("bytes", &self.bytes.len())
            .field("relocs", &self.relocs.len())
            .field("consts", &self.consts().len())
            .field("callees", &self.callees.len())
            .finish()
    }
}

mod tag {
    pub const STR: u8 = 0;
    pub const VALUE: u8 = 1;
    pub const TYPE: u8 = 2;
    pub const QOP_SITE: u8 = 3;
    pub const FAST_FN: u8 = 4;
    pub const TYPED_FN: u8 = 5;
    pub const CAST: u8 = 6;
    pub const SITE_LEAF: u8 = 7;
    pub const SITE_BLOCK_WORDS: u8 = 8;
    pub const LOOP_SITE: u8 = 9;
    pub const IO_SITE: u8 = 10;
    pub const NO_MATCH_SITE: u8 = 11;
    pub const CONSTRUCT_SITE: u8 = 12;

    pub const HELPER: u8 = 0;
    pub const CALLEE: u8 = 1;
    pub const OWNER: u8 = 2;
    pub const THUNK: u8 = 3;
    pub const LIBCALL: u8 = 4;
    pub const CONST: u8 = 5;
    pub const CHUNK: u8 = 6;
    pub const CALLEE_THUNK: u8 = 7;

    pub const KERNEL: u8 = 0;
    pub const THUNK_KIND: u8 = 1;
    pub const WRAPPER: u8 = 2;
    pub const CHUNK_KIND: u8 = 3;
}

/// The relocation kinds a host emits; any other fails the record.
const X86: bool = cfg!(target_arch = "x86_64");

/// Every relocation a record carries: its kind, its tag in the image,
/// the bytes it writes and whether this host emits it. A kind not here,
/// or one this host does not emit, is refused at the write, so no image
/// is written that its reader would refuse.
const RELOCS: [(Reloc, u8, usize, bool); 7] = [
    (Reloc::Abs4, 0, 4, true),
    (Reloc::Abs8, 1, 8, true),
    (Reloc::X86PCRel4, 2, 4, X86),
    (Reloc::X86CallPCRel4, 3, 4, X86),
    (Reloc::Arm64Call, 6, 4, !X86),
    (Reloc::Aarch64AdrPrelPgHi21, 7, 4, !X86),
    (Reloc::Aarch64AddAbsLo12Nc, 8, 4, !X86),
];

fn host_reloc(
    by: impl Fn(&(Reloc, u8, usize, bool)) -> bool,
) -> Option<(Reloc, u8, usize)> {
    RELOCS.iter().find(|r| r.3 && by(r)).map(|&(k, t, w, _)| (k, t, w))
}

fn reloc_tag(r: Reloc) -> Result<u8, PackError> {
    match host_reloc(|e| e.0 == r) {
        Some((_, tag, _)) => Ok(tag),
        None => {
            log::warn!("the kernel record cannot carry relocation {r:?}");
            Err(PackError::InvalidFormat)
        }
    }
}

/// The byte width a host-supported relocation writes at its offset.
pub(super) fn reloc_width(r: Reloc) -> Option<usize> {
    host_reloc(|e| e.0 == r).map(|(_, _, w)| w)
}

/// Whether a decoded relocation is one this host emits, writing inside
/// the `len` bytes of its code.
fn reloc_fits(r: &RecordReloc, len: usize) -> bool {
    reloc_width(r.kind).is_some_and(|width| {
        (r.offset as usize).checked_add(width).is_some_and(|end| end <= len)
    })
}

/// A record's relocations, each one [`reloc_fits`] its `len` bytes of code.
fn relocs_decode(buf: &mut impl Buf, len: usize) -> Result<Vec<RecordReloc>, PackError> {
    let n = image::decode_count(buf, 4)?;
    let mut relocs = Vec::with_capacity(n.min(image::PREALLOC_CAP));
    for _ in 0..n {
        let r = RecordReloc::decode(buf)?;
        if !reloc_fits(&r, len) {
            return Err(PackError::InvalidFormat);
        }
        relocs.push(r);
    }
    Ok(relocs)
}

fn consts_decode(buf: &mut impl Buf) -> Result<Vec<KernelConst>, PackError> {
    let n = image::decode_count(buf, 1)?;
    let mut consts = Vec::with_capacity(n.min(image::PREALLOC_CAP));
    for _ in 0..n {
        consts.push(KernelConst::decode(buf)?);
    }
    Ok(consts)
}

/// A record's code alignment: a power of two no larger than a page.
fn align_decode(buf: &mut impl Buf) -> Result<u64, PackError> {
    match decode_varint(buf)? {
        a if a.is_power_of_two() && a <= 4096 => Ok(a),
        _ => Err(PackError::InvalidFormat),
    }
}

fn reloc_of(tag: u8) -> Result<Reloc, PackError> {
    host_reloc(|e| e.1 == tag).map(|(k, _, _)| k).ok_or(PackError::UnknownTag)
}

/// A libcall by its position in cranelift's list; an image never
/// crosses builds, so the order need only be this build's.
fn libcall_tag(lc: LibCall) -> Result<u8, PackError> {
    LibCall::all_libcalls()
        .iter()
        .position(|l| *l == lc)
        .and_then(|i| u8::try_from(i).ok())
        .ok_or(PackError::InvalidFormat)
}

fn libcall_of(tag: u8) -> Result<LibCall, PackError> {
    LibCall::all_libcalls().get(tag as usize).copied().ok_or(PackError::UnknownTag)
}

impl Pack for RecordReloc {
    fn encoded_len(&self) -> usize {
        let RecordReloc { offset, kind: _, target, addend } = self;
        let target = match target {
            RelocTarget::Helper(n) => n.encoded_len(),
            RelocTarget::Callee(i)
            | RelocTarget::CalleeThunk(i)
            | RelocTarget::Const(i)
            | RelocTarget::Chunk(i) => i.encoded_len(),
            RelocTarget::Owner | RelocTarget::Thunk => 0,
            RelocTarget::LibCall(_) => 1,
        };
        offset.encoded_len() + 1 + 1 + target + addend.encoded_len()
    }

    fn encode(&self, buf: &mut impl BufMut) -> Result<(), PackError> {
        let RecordReloc { offset, kind, target, addend } = self;
        offset.encode(buf)?;
        buf.put_u8(reloc_tag(*kind)?);
        match target {
            RelocTarget::Helper(n) => {
                buf.put_u8(tag::HELPER);
                n.encode(buf)?;
            }
            RelocTarget::Callee(i) => {
                buf.put_u8(tag::CALLEE);
                i.encode(buf)?;
            }
            RelocTarget::CalleeThunk(i) => {
                buf.put_u8(tag::CALLEE_THUNK);
                i.encode(buf)?;
            }
            RelocTarget::Owner => buf.put_u8(tag::OWNER),
            RelocTarget::Thunk => buf.put_u8(tag::THUNK),
            RelocTarget::Chunk(i) => {
                buf.put_u8(tag::CHUNK);
                i.encode(buf)?;
            }
            RelocTarget::LibCall(lc) => {
                buf.put_u8(tag::LIBCALL);
                buf.put_u8(libcall_tag(*lc)?);
            }
            RelocTarget::Const(i) => {
                buf.put_u8(tag::CONST);
                i.encode(buf)?;
            }
        }
        addend.encode(buf)
    }

    fn decode(buf: &mut impl Buf) -> Result<Self, PackError> {
        let offset = u32::decode(buf)?;
        let kind = reloc_of(u8::decode(buf)?)?;
        let target = match u8::decode(buf)? {
            tag::HELPER => RelocTarget::Helper(ArcStr::decode(buf)?),
            tag::CALLEE => RelocTarget::Callee(u32::decode(buf)?),
            tag::CALLEE_THUNK => RelocTarget::CalleeThunk(u32::decode(buf)?),
            tag::OWNER => RelocTarget::Owner,
            tag::THUNK => RelocTarget::Thunk,
            tag::CHUNK => RelocTarget::Chunk(u32::decode(buf)?),
            tag::LIBCALL => RelocTarget::LibCall(libcall_of(u8::decode(buf)?)?),
            tag::CONST => RelocTarget::Const(u32::decode(buf)?),
            _ => return Err(PackError::UnknownTag),
        };
        let addend = i64::decode(buf)?;
        Ok(RecordReloc { offset, kind, target, addend })
    }
}

/// A fast fn resolves by the builtin's name through the decoder's
/// registry snapshot.
fn fastcall_of(name: &ArcStr) -> Result<FastCall, PackError> {
    image::decoding(|d| {
        d.ext_ref::<image::Restored>()?.fastcalls.get(name.as_str()).copied()
    })
    .flatten()
    .ok_or(PackError::InvalidFormat)
}

fn is_io_builtin(name: &ArcStr) -> bool {
    image::decoding(|d| {
        d.ext_ref::<image::Restored>()
            .is_some_and(|r| r.io_builtins.contains(name.as_str()))
    })
    .unwrap_or(false)
}

impl Pack for KernelConst {
    fn encoded_len(&self) -> usize {
        1 + match self {
            KernelConst::Str(s) => s.encoded_len(),
            KernelConst::Value(v) => v.encoded_len(),
            KernelConst::Type(t) => t.typ.encoded_len(),
            KernelConst::QopSite(q) => {
                image::handler_len(&q.handler)
                    + q.own_top.encoded_len()
                    + q.spec.encoded_len()
                    + q.raised.typ.encoded_len()
            }
            KernelConst::IoSite(s) => {
                s.builtin.encoded_len() + s.arg.encoded_len() + s.typ().encoded_len()
            }
            KernelConst::FastFn { name, .. } | KernelConst::TypedFn { name, .. } => {
                name.encoded_len()
            }
            KernelConst::Cast
            | KernelConst::SiteBlockWords
            | KernelConst::LoopSite(_) => 0,
            KernelConst::NoMatchSite(s) => s.spec.encoded_len(),
            KernelConst::ConstructSite(s) => {
                s.typ.typ.encoded_len() + s.name.encoded_len()
            }
            KernelConst::SiteLeaf(l) => kernel_abi::site_leaf_len(l),
        }
    }

    fn encode(&self, buf: &mut impl BufMut) -> Result<(), PackError> {
        match self {
            KernelConst::Str(s) => {
                buf.put_u8(tag::STR);
                s.encode(buf)
            }
            KernelConst::Value(v) => {
                buf.put_u8(tag::VALUE);
                v.encode(buf)
            }
            KernelConst::Type(t) => {
                buf.put_u8(tag::TYPE);
                t.typ.encode(buf)
            }
            KernelConst::QopSite(q) => {
                buf.put_u8(tag::QOP_SITE);
                image::handler_encode(&q.handler, buf)?;
                q.own_top.encode(buf)?;
                q.spec.encode(buf)?;
                q.raised.typ.encode(buf)
            }
            KernelConst::IoSite(s) => {
                buf.put_u8(tag::IO_SITE);
                s.builtin.encode(buf)?;
                s.arg.encode(buf)?;
                s.typ().encode(buf)
            }
            KernelConst::FastFn { name, .. } => {
                buf.put_u8(tag::FAST_FN);
                name.encode(buf)
            }
            KernelConst::TypedFn { name, .. } => {
                buf.put_u8(tag::TYPED_FN);
                name.encode(buf)
            }
            KernelConst::Cast => Ok(buf.put_u8(tag::CAST)),
            KernelConst::SiteLeaf(l) => {
                buf.put_u8(tag::SITE_LEAF);
                kernel_abi::site_leaf_encode(l, buf)
            }
            KernelConst::SiteBlockWords => Ok(buf.put_u8(tag::SITE_BLOCK_WORDS)),
            KernelConst::LoopSite(_) => Ok(buf.put_u8(tag::LOOP_SITE)),
            KernelConst::NoMatchSite(s) => {
                buf.put_u8(tag::NO_MATCH_SITE);
                s.spec.encode(buf)
            }
            KernelConst::ConstructSite(s) => {
                buf.put_u8(tag::CONSTRUCT_SITE);
                s.typ.typ.encode(buf)?;
                s.name.encode(buf)
            }
        }
    }

    fn decode(buf: &mut impl Buf) -> Result<Self, PackError> {
        Ok(match u8::decode(buf)? {
            tag::STR => KernelConst::Str(Box::new(ArcStr::decode(buf)?)),
            tag::VALUE => KernelConst::Value(Box::new(Value::decode(buf)?)),
            tag::TYPE => {
                KernelConst::Type(Box::new(KernelType::new(&Type::decode(buf)?)))
            }
            tag::QOP_SITE => {
                let handler = image::handler_decode(buf)?;
                let own_top = ExprId::decode(buf)?;
                let spec = Expr::decode(buf)?;
                let raised = KernelType::new(&Type::decode(buf)?);
                KernelConst::QopSite(Box::new(QopSite {
                    handler,
                    own_top,
                    spec: Arc::new(spec),
                    raised,
                    values: Default::default(),
                }))
            }
            // XCR gemini for gemini: [bug/high] `KernelConst::decode` validates
            // `FAST_FN` and `TYPED_FN` against the runtime registry, but four decoded
            // fused-kernel image fields remain unvalidated on corrupt session images:
            // `tag::IO_SITE` accepts any builtin name without verifying it is a
            // registered `Effect::Io` builtin (hitting `unreachable!` in
            // `FusedKernel::update` on cycle 0); `tag::CONSTRUCT_SITE` accepts any
            // `Type` without requiring `Type::Abstract` (panicking in
            // `graphix_abstract_wrap`); `validate_site_leaf` checks `leaf.stride == 0`
            // but omits a `MAX_STATE_WORDS` upper bound (permitting multiplication
            // overflow/OOM in `graphix_slot_state_blocks`); and `kernel_sig_decode`
            // leaves `site_block_words` uncapped (permitting `words + 1` overflow/OOM
            // in `graphix_site_child_block`). Validate `IO_SITE` against registered
            // `Effect::Io` builtins on `image::Restored`, require `Type::Abstract` for
            // `CONSTRUCT_SITE`, and cap both `SiteLeaf::stride` and
            // `KernelSig::site_block_words` at `MAX_STATE_WORDS`. probe:
            // design/review-2026-12-12/repro/x-panics-jit-iosite-image-panic.py
            // (x-panics-08)
            // 2026-12-13 gemini: Validated IO_SITE against Restored::io_builtins
            // (Effect::Io(Some(_))), required Type::Abstract on CONSTRUCT_SITE,
            // tightened ExecCtx::builtin_perform to Effect::Io(Some(_)), and capped
            // SiteLeaf::stride, ActivationLayout::words, and
            // KernelSig::site_block_words at MAX_STATE_WORDS. Pin: graphix-compiler
            // fusion::emit::record::tests::corrupt_io_and_construct_sites_are_rejected_and_deep_records_drop_iteratively
            // and
            // fusion::emit::jit::tests::corrupt_record_hierarchy_and_large_layouts_are_rejected.
            tag::IO_SITE => {
                let builtin = ArcStr::decode(buf)?;
                if !is_io_builtin(&builtin) {
                    return Err(PackError::InvalidFormat);
                }
                let arg = Expr::decode(buf)?;
                let typ = Type::decode(buf)?;
                KernelConst::IoSite(Box::new(crate::IoSite::new(builtin, arg, &typ)))
            }
            tag::FAST_FN => {
                let name = ArcStr::decode(buf)?;
                match fastcall_of(&name)? {
                    FastCall::Plain(f) => KernelConst::FastFn { name, f },
                    FastCall::Typed(_) => return Err(PackError::InvalidFormat),
                }
            }
            tag::TYPED_FN => {
                let name = ArcStr::decode(buf)?;
                match fastcall_of(&name)? {
                    FastCall::Typed(f) => KernelConst::TypedFn { name, f },
                    FastCall::Plain(_) => return Err(PackError::InvalidFormat),
                }
            }
            tag::CAST => KernelConst::Cast,
            tag::SITE_LEAF => KernelConst::SiteLeaf(kernel_abi::site_leaf_decode(buf)?),
            tag::SITE_BLOCK_WORDS => KernelConst::SiteBlockWords,
            tag::LOOP_SITE => KernelConst::LoopSite(Arc::new(LoopSite::default())),
            tag::NO_MATCH_SITE => KernelConst::NoMatchSite(Box::new(NoMatchSite::new(
                Arc::new(Expr::decode(buf)?),
            ))),
            tag::CONSTRUCT_SITE => {
                let typ = Type::decode(buf)?;
                let name = ArcStr::decode(buf)?;
                if !matches!(typ, Type::Abstract { .. }) {
                    return Err(PackError::InvalidFormat);
                }
                KernelConst::ConstructSite(Box::new(ConstructSite::new(&typ, name)))
            }
            _ => return Err(PackError::UnknownTag),
        })
    }
}

fn kind_tag(k: &RecordKind) -> u8 {
    match k {
        RecordKind::Kernel { .. } => tag::KERNEL,
        RecordKind::Thunk => tag::THUNK_KIND,
        RecordKind::Chunk { .. } => tag::CHUNK_KIND,
        RecordKind::Wrapper => tag::WRAPPER,
    }
}

/// A record is an image object: a body shared by several regions is
/// written once, and its callees before it.
pub(crate) fn record_encode(
    r: &Arc<BodyRecord>,
    buf: &mut impl BufMut,
) -> Result<(), PackError> {
    crate::stack::ensure_sufficient(|| record_encode_inner(r, buf))
}

fn record_encode_inner(
    r: &Arc<BodyRecord>,
    buf: &mut impl BufMut,
) -> Result<(), PackError> {
    image::object_encode(
        &(Arc::as_ptr(r) as usize),
        |k| (*k, r.clone()),
        |e| &mut e.ext::<image::Compiled>().records,
        buf,
        |buf| {
            let BodyRecord { kind, label, bytes, align, relocs, callees, kernel } = &**r;
            buf.put_u8(kind_tag(kind));
            label.encode(buf)?;
            encode_varint(bytes.len() as u64, buf);
            buf.put_slice(bytes);
            encode_varint(*align, buf);
            image::slice_encode(relocs, buf)?;
            encode_varint(callees.len() as u64, buf);
            for c in callees {
                record_encode(c, buf)?;
            }
            kernel_abi::kernel_sig_encode(kernel, buf)?;
            match kind {
                RecordKind::Kernel { consts, thunk, chunks } => {
                    image::slice_encode(consts, buf)?;
                    match thunk {
                        None => buf.put_u8(0),
                        Some(t) => {
                            buf.put_u8(1);
                            record_encode(t, buf)?
                        }
                    }
                    encode_varint(chunks.len() as u64, buf);
                    for c in chunks {
                        record_encode(c, buf)?;
                    }
                    Ok(())
                }
                RecordKind::Chunk { consts } => image::slice_encode(consts, buf),
                RecordKind::Thunk | RecordKind::Wrapper => Ok(()),
            }
        },
    )
}

// XCR gemini for gemini: [bug/high] `record_decode` guards recursion with
// `stack::ensure_sufficient` and enforces no nesting depth limit, so a corrupt
// registration image with a 150,000-deep callees-first `BodyRecord` chain decodes
// without overflowing, but `BodyRecord` has no iterative `Drop`. When a subsequent
// decode failure drops `ImageDecoder::objects` in ordinal order, dropping the final
// ordinal recursively drops all 150,000 `Arc<BodyRecord>` nodes on the native stack and
// aborts the process with a fatal stack overflow instead of falling back to cold start;
// the same unbounded decode plus recursive default `Drop` pattern exists on
// `SiteLeaf`/`ActivationLayout` (`fusion::kernel_abi`), `BodyShared` (`image::defs`),
// and `DefTable` (`node::lambda`). Give `BodyRecord` (and those sibling image objects)
// an iterative `Drop` using `Arc::try_unwrap` on a worklist (matching `DynNode::drop`)
// and enforce a nesting depth bound during decode. probe:
// design/review-2026-12-12/repro/c-image-bodyrecord-drop-overflow.py (c-image-03)
// 2026-12-13 gemini: Added iterative Drop for BodyRecord, SiteLeaf, ActivationLayout,
// DefTable, and BodyShared, iterative SiteAnchor::roots_trees, and with_decode_depth
// nesting bounds across
// record_decode/site_leaf_decode/activation_layout_decode/DefTable::image_decode/body_share_decode.
// Pin: graphix-compiler
// fusion::emit::record::tests::corrupt_io_and_construct_sites_are_rejected_and_deep_records_drop_iteratively
// and
// fusion::emit::jit::tests::corrupt_record_hierarchy_and_large_layouts_are_rejected.
pub(crate) fn record_decode(buf: &mut impl Buf) -> Result<Arc<BodyRecord>, PackError> {
    graphix_types::image::with_decode_depth(|| {
        crate::stack::ensure_sufficient(|| record_decode_inner(buf))
    })
}

fn record_decode_inner(buf: &mut impl Buf) -> Result<Arc<BodyRecord>, PackError> {
    image::foreign_decode(
        buf,
        |buf| {
            let kind_tag = u8::decode(buf)?;
            let label = ArcStr::decode(buf)?;
            let n = image::decode_count(buf, 1)?;
            if n == 0 {
                return Err(PackError::InvalidFormat);
            }
            let mut bytes = vec![0u8; n];
            buf.copy_to_slice(&mut bytes);
            let align = align_decode(buf)?;
            let relocs = relocs_decode(buf, bytes.len())?;
            let n = image::decode_count(buf, 1)?;
            if kind_tag == tag::THUNK_KIND && n != 0 {
                return Err(PackError::InvalidFormat);
            }
            let mut callees = Vec::with_capacity(n.min(64));
            for _ in 0..n {
                // XCR gemini for gemini: [bug/critical] `record_decode_inner` validates
                // `RecordKind` on `thunk` and `chunks`, and
                // `WrappedKernel::image_decode` validates `RecordKind::Wrapper`, but
                // decoded `callees` elements are never checked to be
                // `RecordKind::Kernel` (nor are non-empty `callees` rejected on
                // `RecordKind::Thunk`). Redirecting a `Wrapper` record's `callees[0]`
                // to an existing unmodified `RecordKind::Thunk` passes all `ti-13`
                // validation, declares the thunk with `trampoline_signature` in
                // `Generation::declare_record`, and invokes it from the wrapper under
                // the parent-kernel ABI, causing immediate calling-convention UB and
                // `SIGSEGV`. Reject any callee whose kind is not `RecordKind::Kernel`
                // and reject non-empty `callees` on `RecordKind::Thunk` in
                // `record_decode_inner` and `validate_wrapped_layout`. probe:
                // design/review-2026-12-12/repro/x-xcr-image-ti13-callee-kind-ub.py
                // (x-xcr-image-01)
                // 2026-12-13 gemini: Rejected non-empty callees on RecordKind::Thunk
                // and non-Kernel callees, non-Thunk thunks, and non-Chunk chunks in
                // record_decode_inner and validate_record_leaves. Pin:
                // graphix-compiler
                // fusion::emit::jit::tests::corrupt_record_hierarchy_and_large_layouts_are_rejected.
                let c = record_decode(buf)?;
                if !matches!(c.kind, RecordKind::Kernel { .. }) {
                    return Err(PackError::InvalidFormat);
                }
                callees.push(c);
            }
            let kernel = kernel_abi::kernel_sig_decode(buf)?;
            let kind = match kind_tag {
                tag::KERNEL => {
                    let consts = consts_decode(buf)?;
                    let thunk = match u8::decode(buf)? {
                        0 => None,
                        1 => {
                            let t = record_decode(buf)?;
                            if !matches!(t.kind, RecordKind::Thunk) {
                                return Err(PackError::InvalidFormat);
                            }
                            Some(t)
                        }
                        _ => return Err(PackError::UnknownTag),
                    };
                    let n = image::decode_count(buf, 1)?;
                    let mut chunks = Vec::with_capacity(n.min(16));
                    for _ in 0..n {
                        let c = record_decode(buf)?;
                        if !matches!(c.kind, RecordKind::Chunk { .. }) {
                            return Err(PackError::InvalidFormat);
                        }
                        chunks.push(c);
                    }
                    RecordKind::Kernel { consts, thunk, chunks }
                }
                tag::CHUNK_KIND => RecordKind::Chunk { consts: consts_decode(buf)? },
                tag::THUNK_KIND => RecordKind::Thunk,
                tag::WRAPPER => RecordKind::Wrapper,
                _ => return Err(PackError::UnknownTag),
            };
            Ok(Arc::new(BodyRecord {
                kind,
                label,
                bytes: bytes.into(),
                align,
                relocs,
                callees,
                kernel,
            }))
        },
        |b| record_decode(b),
    )
}

#[cfg(test)]
mod tests {
    use super::*;
    use bytes::BytesMut;

    fn reloc(offset: u32, kind: Reloc) -> RecordReloc {
        RecordReloc { offset, kind, target: RelocTarget::Owner, addend: 0 }
    }

    fn relocs(rs: &[RecordReloc], len: usize) -> Result<Vec<RecordReloc>, PackError> {
        let mut buf = BytesMut::new();
        rs.to_vec().encode(&mut buf)?;
        relocs_decode(&mut buf.freeze(), len)
    }

    /// A corrupt record's relocations and align fail the read.
    #[test]
    fn corrupt_layouts_are_refused() {
        let (native, foreign) = match cfg!(target_arch = "x86_64") {
            true => (Reloc::X86CallPCRel4, Reloc::Arm64Call),
            false => (Reloc::Arm64Call, Reloc::X86CallPCRel4),
        };
        assert!(relocs(&[reloc(0, Reloc::Abs8), reloc(8, native)], 12).is_ok());
        for bad in [
            reloc(5, Reloc::Abs8),
            reloc(9, native),
            reloc(u32::MAX, Reloc::Abs4),
            reloc(0, foreign),
            reloc(0, Reloc::X86CallPLTRel4),
            reloc(0, Reloc::X86GOTPCRel4),
        ] {
            assert!(
                relocs(&[reloc(0, Reloc::Abs4), bad.clone()], 12).is_err(),
                "{bad:?}"
            );
        }
        let align = |a: u64| {
            let mut buf = BytesMut::new();
            encode_varint(a, &mut buf);
            align_decode(&mut buf.freeze())
        };
        assert!(align(1).is_ok() && align(16).is_ok() && align(4096).is_ok());
        for bad in [0, 3, 24, 8192, u64::MAX] {
            assert!(align(bad).is_err(), "{bad}");
        }
        let mut bomb = BytesMut::new();
        encode_varint(u64::MAX, &mut bomb);
        assert!(matches!(
            relocs_decode(&mut bomb.freeze(), 16),
            Err(PackError::InvalidFormat)
        ));
    }

    #[test]
    fn corrupt_io_and_construct_sites_are_rejected_and_deep_records_drop_iteratively() {
        use crate::{
            expr::ModPath,
            fusion::kernel_abi::KernelSig,
            image::{DecodeImage, EncodeImage, ImageBuf, ImageDecoder, ImageEncoder},
            typ::Type,
        };
        use netidx_value::Typ;
        use std::sync::atomic::AtomicU64;

        // Forged IO_SITE naming a builtin not in Restored::io_builtins must fail decode.
        let mut enc = ImageEncoder::new();
        let mut buf = ImageBuf::default();
        EncodeImage::with(&mut enc, || -> Result<(), PackError> {
            encode_varint(1, &mut buf); // 1 const
            buf.put_u8(tag::IO_SITE);
            arcstr::literal!("sync_only_builtin").encode(&mut buf)?;
            Ok(())
        })
        .unwrap();
        let body_len = buf.len();
        let counts = enc.counts();
        let offsets = enc.finish(&mut buf);
        let bytes = buf.freeze();
        let mut dec = ImageDecoder::new(counts, bytes.clone(), offsets).unwrap();
        let res = DecodeImage::with(&mut dec, || consts_decode(&mut &bytes[..body_len]));
        assert!(matches!(res, Err(PackError::InvalidFormat)));

        // Forged CONSTRUCT_SITE with a non-Abstract type must fail decode.
        let mut enc = ImageEncoder::new();
        let mut buf = ImageBuf::default();
        EncodeImage::with(&mut enc, || -> Result<(), PackError> {
            encode_varint(1, &mut buf);
            buf.put_u8(tag::CONSTRUCT_SITE);
            Type::Primitive(Typ::I64.into()).encode(&mut buf)?;
            ModPath::root().encode(&mut buf)?;
            arcstr::literal!("NotAbstract").encode(&mut buf)?;
            Ok(())
        })
        .unwrap();
        let body_len = buf.len();
        let counts = enc.counts();
        let offsets = enc.finish(&mut buf);
        let bytes = buf.freeze();
        let mut dec = ImageDecoder::new(counts, bytes.clone(), offsets).unwrap();
        let res = DecodeImage::with(&mut dec, || consts_decode(&mut &bytes[..body_len]));
        assert!(matches!(res, Err(PackError::InvalidFormat)));

        // Deeply nested BodyRecord chain drops iteratively without stack overflow.
        let sig = Arc::new(KernelSig {
            fn_name: arcstr::literal!("test"),
            params: Vec::new(),
            return_type: Type::Bottom,
            has_tail_loop: false,
            skipped_args: Vec::new(),
            tail_invariant: Vec::new(),
            site_block_words: AtomicU64::new(0),
        });
        let mut rec = Arc::new(BodyRecord {
            kind: RecordKind::Thunk,
            label: arcstr::literal!("leaf"),
            bytes: Box::from([0xC3]),
            align: 1,
            relocs: Vec::new(),
            callees: Vec::new(),
            kernel: sig.clone(),
        });
        for _ in 0..5_000 {
            rec = Arc::new(BodyRecord {
                kind: RecordKind::Wrapper,
                label: arcstr::literal!("node"),
                bytes: Box::from([0xC3]),
                align: 1,
                relocs: Vec::new(),
                callees: vec![rec],
                kernel: sig.clone(),
            });
        }
        drop(rec);
    }
}
