use crate::{
    PRINT_FLAGS, PrintFlag, SourcePosition,
    env::Env,
    expr::{ModPath, Origin, Source, WrittenAt},
    format_with_flags,
    image::{self, KeyedNode},
    stack::ensure_sufficient,
};
use ahash::AHashMap;
use anyhow::{Result, bail};
use arcstr::ArcStr;
use bytes::{Buf, BufMut};
use compact_str::{CompactString, format_compact};
use enumflags2::BitFlags;
use netidx_core::{
    pack::{Pack as PackTrait, PackError, decode_varint, encode_varint, varint_len},
    path::Path,
};
use netidx_value::Typ;
use nohash::IntMap;
use parking_lot::Mutex;
use poolshark::local::LPooled;
use smallvec::SmallVec;
use std::{
    any::TypeId,
    cell::RefCell,
    collections::hash_map::Entry,
    fmt::Debug,
    hash::{Hash, Hasher},
    mem,
    ops::ControlFlow,
    sync::{
        self, LazyLock, OnceLock, Weak,
        atomic::{AtomicU64, AtomicUsize, Ordering as AtomicOrdering},
    },
};
use triomphe::Arc;

static CORE_SCOPE: LazyLock<ModPath> = LazyLock::new(|| ModPath::from(["core"]));
static ERRCHAIN_NAME: LazyLock<ModPath> = LazyLock::new(|| ModPath::from(["ErrChain"]));

mod arc;
pub use arc::{HasTypeFlags, TypArc, TypSlice, TypeFlags};
pub mod bounds;
mod cast;
pub use cast::{
    CastInput, HoldsMemo, Indiscernible, IsAFlags, Open, ShallowScrutinee, Unnamed,
};
mod cmp;
pub(crate) use cmp::{CmpMemo, FilledRef, HashMemo, LexicalRef, PeekRef, RefCmp};
pub use cmp::{DefFnType, DefSlice, DefType};
mod mismatch;
pub use mismatch::{AmbiguousMember, InfiniteType, TypeMismatch};
pub(crate) mod expansive;
pub mod fntyp;
pub mod sub;
mod trait_dispatch;
pub(crate) use trait_dispatch::find_impl;
mod keys;
#[cfg(test)]
pub(super) use keys::SHAPE_HASH_STEPS;
pub(crate) use keys::{AndAc, Kept, Lazy, RefHist, RefPair, TVarsSeen, Unfolded};
pub use keys::{
    AppKey, NodeKey, ParamKey, PinnedKeySet, PinnedNodeMap, PinnedNodeSet, PinnedPairMap,
    PinnedPairSet,
};
pub(super) use keys::{Copies, NodePairs, cell_hash, node_hash};
use keys::{FixedHashes, shape_hash};
mod matches;
mod normalize;
pub use normalize::{NormKey, norm_key};
mod ops;
pub(crate) use ops::SeedMemo;
pub use ops::UnresolvableRef;
mod print;
pub use print::{Brief, Noted};
mod readoff;
pub mod rigid;
pub use rigid::{
    RigidBuilt, RigidGroup, RigidGroupId, RigidId, RigidRef, seal_reachable_cells_memo,
    unskolemize_reachable_cells, unskolemize_reachable_cells_memo,
};
pub mod scheme;
pub(crate) use scheme::{SchemeBind, SchemeLeft, SchemeUse};
pub use scheme::{
    SchemeGraph, SchemeGraphId, SchemeId, SchemeRef, SchemeRemap, SchemeRemapMap,
    SealedScheme, Settled, SettledId,
};
mod setops;
#[doc(hidden)]
pub use setops::strictly_identical;
#[doc(hidden)]
pub mod settle;
mod textdata;
pub use textdata::{PackRefusal, TextRefusal, toml_root_refusal};
pub(crate) mod tval;
#[doc(hidden)]
pub mod tvar;
pub(crate) mod variance;
mod zonk;
pub use zonk::{RewriteMemo, ZonkMemo};

/// High bit of `Type::Local(u32)` distinguishing `RigidGroup`-internal slot
/// back-references from `SchemeGraph`-internal slot back-references (`0`).
pub(super) const RIGID_LOCAL_BIT: u32 = 1 << 31;

pub use fntyp::{
    DefaultType, FnArgKind, FnArgType, FnType, check_param_bounds_acyclic, seed_conjuncts,
};
pub use tval::{Naked, NakedPrefix, PlainScalar, TVal, member_of};
pub use tvar::TVar;

/// Whether a typedef's body returns to the definition with no
/// constructor between ([`Type::reaches_unguarded`]).
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Unguarded {
    Reaches,
    Guarded,
    /// A name on the way is not defined yet.
    Unknown,
}

impl Unguarded {
    pub(crate) fn or(self, other: Self) -> Self {
        match (self, other) {
            (Self::Reaches, _) | (_, Self::Reaches) => Self::Reaches,
            (Self::Unknown, _) | (_, Self::Unknown) => Self::Unknown,
            _ => Self::Guarded,
        }
    }
}

/// The identity of an abstract type: the low 64 bits of
/// [`abstract_uuid`] of its canonical path. Its `Pack` impl is
/// `uuid_id_codec!`'s.
#[derive(
    Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash, Serialize, Deserialize,
)]
pub struct AbstractId(u64);

impl nohash::IsEnabled for AbstractId {}

/// The refusal of a function type with quantifiers of its own anywhere
/// but a declared signature's top.
pub const QUANTIFIED_FN: &str = "a function type with type variables of its own \
     (`fn<'a: ..>(..)`, or a trait as a parameter's type, `fn(c: Collection)`) \
     stands only as a definition's signature: declare the variables on the \
     definition (`'a: Number |f: fn(x: 'a) -> 'a| ..`), or bind the generic \
     function with `let` and call it by name";

/// The v5 UUID namespace abstract type identities are derived from,
/// so the compile-time [`AbstractId`] and a value's runtime tag agree
/// across processes and builds.
const ABSTRACT_NAMESPACE: uuid::Uuid = uuid::Uuid::from_bytes([
    0x1f, 0x64, 0x9a, 0x2e, 0x7b, 0xd5, 0x4c, 0x8a, 0x9f, 0x3e, 0x21, 0xb7, 0x5c, 0x0d,
    0xe6, 0x42,
]);

/// The UUID of the abstract type at `path` (`package::module::Name`).
/// Rust-backed abstract types register their wrapper under it.
pub fn abstract_uuid(path: &str) -> uuid::Uuid {
    uuid::Uuid::new_v5(&ABSTRACT_NAMESPACE, path.as_bytes())
}

/// A trait a Rust trait object stands behind: a builtin handed a value of
/// the trait asks the value for the object
/// ([`netidx_value::Abstract::as_dyn`]). So an impl of it is admitted only
/// for an abstract type whose registration has the object.
#[derive(Debug, Clone)]
pub struct NativeTrait {
    /// `TypeId::of::<dyn Tr>()`, as the types register it.
    pub object: TypeId,
    /// What an impl for any other type is told to do instead.
    pub instead: ArcStr,
}

/// By the trait's path, `package::module::Name`. What a path names is a
/// fact of the code linked into the process, the same for every context
/// in it.
static NATIVE_TRAITS: LazyLock<Mutex<AHashMap<CompactString, NativeTrait>>> =
    LazyLock::new(|| Mutex::new(AHashMap::default()));

/// Say that the trait at `path` (`package::module::Name`) is backed by
/// the trait object type whose id is `object`; `instead` ends the refusal
/// of an impl for a type that did not register it.
pub fn register_native_trait(path: &str, object: TypeId, instead: &str) {
    let native = NativeTrait { object, instead: ArcStr::from(instead) };
    NATIVE_TRAITS.lock().insert(CompactString::from(path), native);
}

/// The Rust trait object behind the trait at `path`, if it has one.
pub fn native_trait(path: &ModPath) -> Option<NativeTrait> {
    NATIVE_TRAITS.lock().get(format_compact!("{path}").as_str()).cloned()
}

/// Whether the abstract type `name` of `scope`, one Rust backs, registered
/// the object of `native`.
pub fn registered_native(scope: &ModPath, name: &str, native: &NativeTrait) -> bool {
    let id = abstract_uuid(&format_compact!("{scope}::{name}"));
    netidx_value::Abstract::has_trait(id, native.object)
}

/// Where a declaration is written, the same in every process: its source
/// and position, and a source named by its text alone (a REPL input, an
/// embedded program) by its load and text too.
pub fn declaration_place(ori: &Origin, pos: SourcePosition) -> CompactString {
    match &ori.source {
        Source::File(_) | Source::Vfs(_) | Source::Netidx(_) => {
            format_compact!("{}:{pos}", ori.source)
        }
        Source::Program | Source::Unspecified => {
            let (_, text) = abstract_uuid(&ori.text).as_u64_pair();
            format_compact!("{}:{}:{text:x}:{pos}", ori.source, ori.load)
        }
    }
}

/// Who names an abstract type in [`ABSTRACT_NAMES`].
enum NamedBy {
    /// A declaration: the name stays.
    Declaration,
    /// So many live loads or ephemeral blocks, each its own type's
    /// ([`AbstractId::in_load`]): the name goes with the last, and `base`
    /// (for dynamic module own types) is the load-independent id used to
    /// order values deterministically.
    Loads { count: u32, base: Option<AbstractId> },
}

/// The names of the abstract types minted in this process, for
/// diagnostics (`Type::Abstract` carries only the id).
static ABSTRACT_NAMES: LazyLock<Mutex<IntMap<AbstractId, (ArcStr, NamedBy)>>> =
    LazyLock::new(|| Mutex::new(IntMap::default()));

/// Number of live load-private entries in [`ABSTRACT_NAMES`], allowing
/// [`AbstractId::load_base_id`] to skip locking when none are active.
static LOAD_BASES_ACTIVE: AtomicUsize = AtomicUsize::new(0);

/// Monotonic counter incremented when a load-private abstract type leaves
/// [`ABSTRACT_NAMES`], letting caches skip retired-id scans when unchanged.
static ABSTRACT_RETIRE_EPOCH: AtomicU64 = AtomicU64::new(0);

impl AbstractId {
    fn of_unnamed(scope: &ModPath, name: &str) -> Self {
        let path = format_compact!("{scope}::{name}");
        let (_, lo) = abstract_uuid(&path).as_u64_pair();
        AbstractId(lo)
    }

    /// The identity of the abstract type `name` defined in `scope`:
    /// the low 64 bits of [`abstract_uuid`] of its canonical path.
    pub fn of(scope: &ModPath, name: &str) -> Self {
        Self::of_unnamed(scope, name).named(name)
    }

    /// [`Self::declared`] without recording the name in [`ABSTRACT_NAMES`].
    pub(crate) fn declared_unnamed(
        scope: &ModPath,
        name: &str,
        pos: SourcePosition,
        ori: &Origin,
        site: Option<&str>,
    ) -> Self {
        if !crate::env::crosses_body(&scope.0) {
            return Self::of_unnamed(scope, name);
        }
        let stable: ModPath =
            Path::parts(&scope.0).filter(|p| !crate::is_block_component(p)).collect();
        let place = match (crate::env::is_block_scope(&scope.0), site) {
            (true, _) => {
                format_compact!("{stable}::#{}::{name}", declaration_place(ori, pos))
            }
            (false, Some(site)) => format_compact!("{stable}::#{site}::{name}"),
            (false, None) => return Self::of_unnamed(&stable, name),
        };
        let (_, lo) = abstract_uuid(&place).as_u64_pair();
        AbstractId(lo)
    }

    /// The identity of the abstract type `name` declared at `pos` in
    /// `ori`, in `scope`. A component a function body or block opens
    /// (`#fn..`, `#do..`) takes no part: a module's type is its path
    /// without them (an interface's declaration and its implementation's
    /// are one type),
    /// and a type declared in a body is its place there, so every
    /// instance of the enclosing function, cold or warm, declares one. A
    /// dynamic module whose path crosses a body is told from a same-named
    /// one in another body by `site`, the place its `mod` statement is
    /// written ([`declaration_place`]); a file module is its file.
    pub fn declared(
        scope: &ModPath,
        name: &str,
        pos: SourcePosition,
        ori: &Origin,
        site: Option<&str>,
    ) -> Self {
        Self::declared_unnamed(scope, name, pos, ori, site).named(name)
    }

    /// This id, of a type `name` that the load `key` of a dynamic
    /// module's source declares and its interface does not: each load's
    /// type is its own ([`crate::env::LoadToken`]).
    pub(crate) fn in_load(self, key: &str) -> Self {
        let (_, lo) = abstract_uuid(&format_compact!("{:x}@{key}", self.0)).as_u64_pair();
        AbstractId(lo)
    }

    /// This id, its declared name recorded for diagnostics: by a mint,
    /// and by a restored definition, which mints nothing.
    pub(crate) fn named(self, name: &str) -> Self {
        match ABSTRACT_NAMES.lock().entry(self) {
            Entry::Occupied(mut e) => {
                if matches!(e.get().1, NamedBy::Loads { base: Some(_), .. }) {
                    LOAD_BASES_ACTIVE.fetch_sub(1, AtomicOrdering::Relaxed);
                }
                e.get_mut().1 = NamedBy::Declaration;
            }
            Entry::Vacant(e) => {
                e.insert((ArcStr::from(name), NamedBy::Declaration));
            }
        }
        self
    }

    /// Record `name` and (for dynamic module own types) its load-independent
    /// `base` id while the load or ephemeral block lives ([`Self::load_gone`]).
    pub(crate) fn named_by_load(self, name: &str, base: Option<AbstractId>) {
        match ABSTRACT_NAMES.lock().entry(self) {
            Entry::Occupied(mut e) => {
                if let NamedBy::Loads { count, base: slot } = &mut e.get_mut().1 {
                    *count += 1;
                    if slot.is_none() && base.is_some() {
                        *slot = base;
                        LOAD_BASES_ACTIVE.fetch_add(1, AtomicOrdering::Relaxed);
                    }
                }
            }
            Entry::Vacant(e) => {
                if base.is_some() {
                    LOAD_BASES_ACTIVE.fetch_add(1, AtomicOrdering::Relaxed);
                }
                e.insert((ArcStr::from(name), NamedBy::Loads { count: 1, base }));
            }
        }
    }

    /// A load that named this id ([`Self::named_by_load`]) is gone.
    pub(crate) fn load_gone(self) {
        if let Entry::Occupied(mut e) = ABSTRACT_NAMES.lock().entry(self)
            && let NamedBy::Loads { count, base } = &mut e.get_mut().1
        {
            *count -= 1;
            if *count == 0 {
                let had_base = base.is_some();
                e.remove();
                ABSTRACT_RETIRE_EPOCH.fetch_add(1, AtomicOrdering::Release);
                if had_base {
                    LOAD_BASES_ACTIVE.fetch_sub(1, AtomicOrdering::Relaxed);
                }
            }
        }
    }

    /// The load-independent base id if this id is a live load-private
    /// dynamic abstract type.
    pub(crate) fn load_base_id(self) -> Option<Self> {
        if LOAD_BASES_ACTIVE.load(AtomicOrdering::Relaxed) == 0 {
            return None;
        }
        match ABSTRACT_NAMES.lock().get(&self) {
            Some((_, NamedBy::Loads { base: Some(base), .. })) => Some(*base),
            _ => None,
        }
    }

    /// The load-independent base id for deterministic ordering of values
    /// across dynamic module reloads (`self` for non-load-private types).
    pub fn base_id(self) -> Self {
        self.load_base_id().unwrap_or(self)
    }

    /// The core type `Transparent<'a>`, which JSON and TOML write bare.
    pub fn transparent() -> Self {
        static ID: LazyLock<AbstractId> =
            LazyLock::new(|| AbstractId::of(&ModPath::from(["core"]), "Transparent"));
        *ID
    }

    /// Monotonic counter incremented whenever a load-private abstract type
    /// retires from [`ABSTRACT_NAMES`].
    pub fn retire_epoch() -> u64 {
        ABSTRACT_RETIRE_EPOCH.load(AtomicOrdering::Acquire)
    }

    /// The type's declared name, if this process has minted the id.
    pub fn name(&self) -> Option<ArcStr> {
        ABSTRACT_NAMES.lock().get(self).map(|(name, _)| name.clone())
    }

    pub fn inner(&self) -> u64 {
        self.0
    }

    pub fn from_inner(i: u64) -> Self {
        AbstractId(i)
    }
}

/// The identity of a trait: the low 64 bits of a v5 UUID of its
/// canonical path, so an interface's declaration and the
/// implementation's re-declaration name one trait.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct TraitId(u64);

const TRAIT_NAMESPACE: uuid::Uuid = uuid::Uuid::from_bytes([
    0x8c, 0x2b, 0x41, 0x9d, 0xe3, 0x07, 0x4f, 0x6a, 0xb1, 0x5d, 0x77, 0x0a, 0x2e, 0x93,
    0xc8, 0x15,
]);

impl TraitId {
    pub fn of(scope: &ModPath, name: &str) -> Self {
        let path = format_compact!("{scope}::{name}");
        let (_, lo) = uuid::Uuid::new_v5(&TRAIT_NAMESPACE, path.as_bytes()).as_u64_pair();
        TraitId(lo)
    }

    pub fn of_gen(scope: &ModPath, name: &str, epoch: u32) -> Self {
        if epoch == 0 {
            return Self::of(scope, name);
        }
        let path = format_compact!("{scope}::{name}#{epoch}");
        let (_, lo) = uuid::Uuid::new_v5(&TRAIT_NAMESPACE, path.as_bytes()).as_u64_pair();
        TraitId(lo)
    }

    pub fn inner(&self) -> u64 {
        self.0
    }

    pub fn from_inner(i: u64) -> Self {
        TraitId(i)
    }
}

impl nohash::IsEnabled for TraitId {}

/// The core traits, whose implementations the runtime consults on its
/// own: `Eq`, `Ord` and `Display` ride the value, `Cast` carries an
/// abstract type across data.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum CoreTrait {
    Eq,
    Ord,
    Display,
    Cast,
}

static CORE_IDS: LazyLock<[TraitId; 4]> = LazyLock::new(|| {
    let core = ModPath::from(["core"]);
    [
        TraitId::of(&core, "Eq"),
        TraitId::of(&core, "Ord"),
        TraitId::of(&core, "Display"),
        TraitId::of(&core, "Cast"),
    ]
});

impl CoreTrait {
    pub fn id(self) -> TraitId {
        CORE_IDS[self as usize]
    }

    pub fn of_id(id: TraitId) -> Option<Self> {
        [Self::Eq, Self::Ord, Self::Display, Self::Cast]
            .into_iter()
            .find(|t| t.id() == id)
    }

    /// Whether every type has the trait by its structure, and its
    /// methods are the operators and printers: `Eq`, `Ord`, `Display`.
    pub fn structural(self) -> bool {
        self != Self::Cast
    }

    /// Whether a method an implementation leaves out is the type's
    /// representation itself: `Cast`'s.
    pub fn representation_default(id: TraitId) -> bool {
        Self::of_id(id) == Some(Self::Cast)
    }

    /// Whether the runtime calls the method `name` and a program never
    /// does: every `Cast` method, and `Eq`'s `hash`. An implementation
    /// may leave one out.
    pub fn runtime_method(id: TraitId, name: &str) -> bool {
        match Self::of_id(id) {
            Some(Self::Cast) => true,
            Some(Self::Eq) => name == "hash",
            _ => false,
        }
    }
}

// Monotonic identity of a resolved typedef definition (`ResolvedRef`).
netidx_core::atomic_id!(TypeDefId);

/// The resolved target identity of a [`TypeRef`], independent of whether a
/// weak typedef handle can still upgrade.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub enum RefTarget {
    Open,
    Def(TypeDefId),
    Trait(TraitId),
}

/// What a `TypeRef`'s name means: the definition [`Type::lookup_ref`]
/// reads, held by its `TypeDef` and weakly by the ref's write-once
/// `resolved` cell, so a ref resolved once in its native env is
/// env-independent after. A recursive definition's body reaches its own
/// cell, so a strong cell would be a cycle.
#[derive(Debug)]
#[doc(hidden)]
pub struct ResolvedRef {
    id: TypeDefId,
    canonical_scope: ModPath,
    pos: SourcePosition,
    ori: Arc<Origin>,
    params: Arc<[(ArcStr, Option<Type>)]>,
    typ: Type,
    /// `params` is empty and `typ` holds neither a `TVar` nor a structural `Fn`
    /// (so expanding this ref needs no substitution or `lambda_ids` minting).
    plain_body: bool,
    /// [`expansive::expansive`] found it regular with every name it
    /// reached defined, so no flow through it comes back to a definition
    /// made later.
    pub(crate) regular: OnceLock<()>,
    /// How the body meets each parameter ([`variance::meets`]), once
    /// every name it reaches is defined.
    pub(crate) meets: OnceLock<Arc<[variance::Meets]>>,
}

impl ResolvedRef {
    /// Whether parameter `i` stands once in the body, under nothing but
    /// unions, tuples, structs, variants and errors: then the union of
    /// two applications differing only there is exactly the application
    /// at the union of the two.
    pub(crate) fn param_is_linear(&self, i: usize) -> bool {
        fn go(t: &Type, name: &ArcStr, under: bool, n: &mut usize) {
            match t {
                Type::TVar(tv) if &tv.name == name => *n += if under { 2 } else { 1 },
                Type::Param(p) if p == name => *n += if under { 2 } else { 1 },
                Type::Set(_)
                | Type::Tuple(_)
                | Type::Struct(_)
                | Type::Variant(..)
                | Type::Error(_) => {
                    ensure_sufficient(|| t.for_each_child(&mut |c| go(c, name, under, n)))
                }
                t => {
                    ensure_sufficient(|| t.for_each_child(&mut |c| go(c, name, true, n)))
                }
            }
        }
        let Some((formal, _)) = self.params.get(i) else { return false };
        let mut n = 0;
        go(&self.typ, formal, false, &mut n);
        n == 1
    }

    /// Whether the body holds parameter `i` under a constructor, through
    /// the filled cells of the typedefs it names.
    pub(crate) fn param_guarded(&self, i: usize) -> bool {
        self.guarded_memo(i, &mut LPooled::take())
    }

    /// `memo` holds each (definition, parameter) asked and its answer,
    /// false while it is asked: a path back to it adds nothing a shorter
    /// path does not.
    fn guarded_memo(
        &self,
        i: usize,
        memo: &mut AHashMap<(TypeDefId, usize), bool>,
    ) -> bool {
        fn go(
            t: &Type,
            name: &ArcStr,
            under: bool,
            memo: &mut AHashMap<(TypeDefId, usize), bool>,
        ) -> bool {
            ensure_sufficient(|| match t {
                Type::TVar(tv) => under && &tv.name == name,
                Type::Param(p) => under && p == name,
                Type::Set(ms) => ms.iter().any(|m| go(m, name, under, memo)),
                Type::Ref(r) => {
                    let def = r.resolved();
                    r.params.iter().enumerate().any(|(j, p)| {
                        let guarded = under
                            || def.as_ref().is_some_and(|d| d.guarded_memo(j, memo));
                        go(p, name, guarded, memo)
                    })
                }
                t => t
                    .try_for_each_child(&mut |c| match go(c, name, true, memo) {
                        true => ControlFlow::Break(()),
                        false => ControlFlow::Continue(()),
                    })
                    .is_break(),
            })
        }
        let key = (self.def_key(), i);
        if let Some(guarded) = memo.get(&key) {
            return *guarded;
        }
        let Some((formal, _)) = self.params.get(i) else { return false };
        memo.insert(key, false);
        let guarded = go(&self.typ, formal, false, memo);
        memo.insert(key, guarded);
        guarded
    }

    pub(crate) fn new(
        canonical_scope: ModPath,
        pos: SourcePosition,
        ori: Arc<Origin>,
        params: Arc<[(ArcStr, Option<Type>)]>,
        typ: Type,
    ) -> Self {
        Self::with_id(TypeDefId::new(), canonical_scope, pos, ori, params, typ)
    }

    pub(crate) fn with_id(
        id: TypeDefId,
        canonical_scope: ModPath,
        pos: SourcePosition,
        ori: Arc<Origin>,
        params: Arc<[(ArcStr, Option<Type>)]>,
        typ: Type,
    ) -> Self {
        let plain_body =
            params.is_empty() && typ.is_tvar_free() && !typ.contains_fn_structural();
        Self {
            id,
            canonical_scope,
            pos,
            ori,
            params,
            typ,
            plain_body,
            regular: OnceLock::new(),
            meets: OnceLock::new(),
        }
    }

    pub(crate) fn pos(&self) -> SourcePosition {
        self.pos
    }

    pub(crate) fn ori(&self) -> &Arc<Origin> {
        &self.ori
    }

    pub(crate) fn params(&self) -> &Arc<[(ArcStr, Option<Type>)]> {
        &self.params
    }

    pub fn typ(&self) -> &Type {
        &self.typ
    }

    /// Refuse `args` written for `name` unless they are one per parameter.
    fn check_arity(&self, name: &ModPath, args: &[Type]) -> Result<()> {
        if self.params.len() != args.len() {
            bail!("{} expects {} type parameters", name, self.params.len());
        }
        Ok(())
    }

    /// The definition's parameters by name, bound to `args`; `None` when
    /// the arity differs.
    pub(crate) fn bindings(
        &self,
        args: &[Type],
    ) -> Option<LPooled<AHashMap<ArcStr, Type>>> {
        if self.params.len() != args.len() {
            return None;
        }
        let mut known: LPooled<AHashMap<ArcStr, Type>> = LPooled::take();
        for ((name, _), arg) in self.params.iter().zip(args.iter()) {
            known.insert(name.clone(), arg.clone());
        }
        Some(known)
    }

    /// The definition's monotonic identity.
    #[doc(hidden)]
    pub fn def_key(&self) -> TypeDefId {
        self.id
    }

    #[doc(hidden)]
    pub fn canonical_scope(&self) -> &ModPath {
        &self.canonical_scope
    }
}

/// What a type reference's name resolved to, written once: a typedef
/// (held weakly; its `TypeDef` owns it) or a trait, which a bound names.
#[doc(hidden)]
#[derive(Debug, Clone)]
pub enum Resolution {
    Def(TypeDefId, Weak<ResolvedRef>),
    Trait(TraitId),
}

/// What a [`TypeRef`]'s cell holds, without consulting an [`Env`].
pub(crate) enum CellState {
    Open,
    Def(sync::Arc<ResolvedRef>),
    Dead(TypeDefId),
    Trait(TraitId),
}

/// What a [`TypeRef`] resolves to in an [`Env`] without writing its cell.
pub(crate) enum Peeked {
    Def(sync::Arc<ResolvedRef>),
    Trait(TraitId),
    Dead(TypeDefId),
    Unresolved,
}

/// A reference to a named typedef, e.g. `Foo` or `Result<i64, string>`.
/// `pos`/`ori` are IDE metadata and `resolved` is the write-once name
/// resolution cell ([`ResolvedRef`]); neither is part of type identity
/// or of the syntax codec's packed form, while an image session writes
/// all three (and keys them), so a restored ref keeps its resolution and
/// never resolves again. The cell depends on (scope, name, env) but not
/// `params`: [`TypeRef::with_params`] shares it, [`TypeRef::with_scope`]
/// mints a new one. Never overwrite a filled cell — clones share it.
#[derive(Debug, Clone)]
pub struct TypeRef {
    pub scope: ModPath,
    pub name: ModPath,
    pub params: TypSlice<Type>,
    pub pos: Option<SourcePosition>,
    pub ori: Option<Arc<Origin>>,
    pub(in crate::typ) resolved: Arc<OnceLock<Resolution>>,
}

impl HasTypeFlags for TypeRef {
    #[inline]
    fn type_flags(&self) -> TypeFlags {
        self.params.flags()
    }
}

impl TypeRef {
    /// This reference with no parameters: a trait as a bound names no
    /// element, which a parameter typed by it (`c: Collection<string>`)
    /// writes beside it.
    pub fn unapplied(&self) -> TypeRef {
        TypeRef { params: TypSlice::from_iter([]), ..self.clone() }
    }
}

/// A type reference as a path walk keys it: its definition and the
/// parameters it is applied to, so `Id<i64>` and `Id<&i64>` are two.
pub(crate) type RefKey = (TypeDefId, TypSlice<Type>);

pub(crate) fn resolved_encode(
    r: &ResolvedRef,
    buf: &mut impl BufMut,
) -> Result<(), PackError> {
    let ResolvedRef {
        id: _,
        canonical_scope,
        pos,
        ori,
        params,
        typ,
        plain_body: _,
        regular: _,
        meets: _,
    } = r;
    canonical_scope.encode(buf)?;
    image::pos_encode(pos, buf)?;
    image::origin_encode(ori, buf)?;
    params.encode(buf)?;
    typ.encode(buf)
}

pub(crate) fn resolved_decode(
    id: TypeDefId,
    buf: &mut impl Buf,
) -> Result<ResolvedRef, PackError> {
    let canonical_scope = PackTrait::decode(buf)?;
    let pos = image::pos_decode(buf)?;
    let ori = image::origin_decode(buf)?;
    let params = PackTrait::decode(buf)?;
    let typ = PackTrait::decode(buf)?;
    Ok(ResolvedRef::with_id(id, canonical_scope, pos, ori, params, typ))
}

/// The syntax codec writes the name and parameters and mints a fresh
/// cell; under an image the position, origin and the shared resolution
/// cell travel too, so a restored session never re-resolves.
impl PackTrait for TypeRef {
    fn encoded_len(&self) -> usize {
        let TypeRef { scope, name, params, pos, ori, resolved } = self;
        let base = scope.encoded_len() + name.encoded_len() + params.encoded_len();
        if !image::is_encoding() {
            return base;
        }
        let pos = 1 + pos.as_ref().map_or(0, image::pos_len);
        let ori = 1 + ori.as_ref().map_or(0, image::origin_len);
        base + pos + ori + image::refcell_len(resolved)
    }

    fn encode(&self, buf: &mut impl BufMut) -> Result<(), PackError> {
        let TypeRef { scope, name, params, pos, ori, resolved } = self;
        scope.encode(buf)?;
        name.encode(buf)?;
        params.encode(buf)?;
        if !image::is_encoding() {
            return Ok(());
        }
        match pos {
            None => buf.put_u8(0),
            Some(p) => {
                buf.put_u8(1);
                image::pos_encode(p, buf)?;
            }
        }
        match ori {
            None => buf.put_u8(0),
            Some(o) => {
                buf.put_u8(1);
                image::origin_encode(o, buf)?;
            }
        }
        image::refcell_encode(resolved, buf)
    }

    fn decode(buf: &mut impl Buf) -> Result<Self, PackError> {
        let scope = PackTrait::decode(buf)?;
        let name = PackTrait::decode(buf)?;
        let params = PackTrait::decode(buf)?;
        if !image::is_decoding() {
            return Ok(TypeRef::new(scope, name, params, None, None));
        }
        let pos = match u8::decode(buf)? {
            0 => None,
            1 => Some(image::pos_decode(buf)?),
            _ => return Err(PackError::UnknownTag),
        };
        let ori = match u8::decode(buf)? {
            0 => None,
            1 => Some(image::origin_decode(buf)?),
            _ => return Err(PackError::UnknownTag),
        };
        let resolved = image::refcell_decode(buf)?;
        Ok(TypeRef { scope, name, params, pos, ori, resolved })
    }
}

impl TypeRef {
    pub fn new(
        scope: ModPath,
        name: ModPath,
        params: TypSlice<Type>,
        pos: Option<SourcePosition>,
        ori: Option<Arc<Origin>>,
    ) -> Self {
        Self { scope, name, params, pos, ori, resolved: Arc::default() }
    }

    /// A `TypeRef` with no source-position info.
    pub fn synthetic(scope: ModPath, name: ModPath, params: TypSlice<Type>) -> Self {
        Self::new(scope, name, params, None, None)
    }

    /// This ref with different `params`, sharing the resolution cell.
    #[doc(hidden)]
    pub fn with_params(&self, params: TypSlice<Type>) -> Self {
        Self { params, ..self.clone() }
    }

    /// This ref re-scoped, with a new resolution cell pre-filled from
    /// this ref's cell when that is resolved (a filled cell is the
    /// name's final target; a new scope may not even reach it). An
    /// unfilled cell stays fresh.
    pub(crate) fn with_scope(&self, scope: ModPath, params: TypSlice<Type>) -> Self {
        let resolved = OnceLock::new();
        if let Some(r) = self.resolved.get() {
            let _ = resolved.set(r.clone());
        }
        Self {
            scope,
            name: self.name.clone(),
            params,
            pos: self.pos,
            ori: self.ori.clone(),
            resolved: Arc::new(resolved),
        }
    }

    /// Expand this ref through its filled cell, env-free, substituting
    /// params as `lookup_ref` would. `None` when the cell is empty or
    /// the arity mismatches. No constraint checks.
    pub fn expand_cell(&self) -> Option<Type> {
        let r = self.resolved()?;
        if r.plain_body && self.params.is_empty() {
            return Some(r.typ.clone());
        }
        Some(r.typ.replace_tvars(&*r.bindings(&self.params)?))
    }

    /// Read the cell's state without consulting any [`Env`].
    #[inline]
    pub(crate) fn cell_state(&self) -> CellState {
        match self.resolved.get() {
            None => CellState::Open,
            Some(Resolution::Def(id, w)) => match w.upgrade() {
                Some(d) => CellState::Def(d),
                None => CellState::Dead(*id),
            },
            Some(Resolution::Trait(id)) => CellState::Trait(*id),
        }
    }

    /// The resolved target identity stored in the cell, without upgrading any `Weak`.
    #[inline]
    #[doc(hidden)]
    pub fn target(&self) -> RefTarget {
        match self.resolved.get() {
            None => RefTarget::Open,
            Some(Resolution::Def(id, _)) => RefTarget::Def(*id),
            Some(Resolution::Trait(id)) => RefTarget::Trait(*id),
        }
    }

    /// The resolved target identity of this ref, peeking into `env` when open
    /// without mutating the cell.
    #[doc(hidden)]
    pub fn peek_target_id(&self, env: Option<&Env>) -> RefTarget {
        match self.target() {
            RefTarget::Open => match env.and_then(|e| self.resolve_open(e)) {
                Some(crate::env::TypeName::Def(d)) => RefTarget::Def(d.def_key()),
                Some(crate::env::TypeName::Trait(id)) => RefTarget::Trait(id),
                None => RefTarget::Open,
            },
            settled => settled,
        }
    }

    /// Resolve this ref without filling its cell, distinguishing live
    /// typedefs, traits, expired typedef cells, and unresolved open names.
    pub(crate) fn peek_target(&self, env: &Env) -> Peeked {
        match self.cell_state() {
            CellState::Def(d) => Peeked::Def(d),
            CellState::Trait(id) => Peeked::Trait(id),
            CellState::Dead(id) => Peeked::Dead(id),
            CellState::Open => match self.resolve_open(env) {
                Some(crate::env::TypeName::Def(d)) => Peeked::Def(d),
                Some(crate::env::TypeName::Trait(id)) => Peeked::Trait(id),
                None => Peeked::Unresolved,
            },
        }
    }

    /// The definition the cell holds; `None` when it is empty, names a
    /// trait, or when the definition is gone (see [`Self::resolve_in`]).
    pub(crate) fn resolved(&self) -> Option<sync::Arc<ResolvedRef>> {
        match self.cell_state() {
            CellState::Def(d) => Some(d),
            CellState::Open | CellState::Dead(_) | CellState::Trait(_) => None,
        }
    }

    /// The trait the cell holds: a bound resolved once, where its name
    /// was visible.
    pub(crate) fn trait_id(&self) -> Option<TraitId> {
        match self.cell_state() {
            CellState::Trait(id) => Some(id),
            CellState::Open | CellState::Def(_) | CellState::Dead(_) => None,
        }
    }

    /// Fill an open cell with the trait the name means in `env`; the
    /// trait the cell holds, if any.
    pub(crate) fn resolve_trait_in(&self, env: &Env) -> Option<TraitId> {
        match self.cell_state() {
            CellState::Trait(id) => return Some(id),
            CellState::Def(_) | CellState::Dead(_) => return None,
            CellState::Open => (),
        }
        let Ok(Some(crate::env::TypeName::Trait(id))) =
            env.resolve_type_name(&self.scope, &self.name)
        else {
            return None;
        };
        let _ = self.resolved.set(Resolution::Trait(id));
        match self.resolved.get() {
            Some(Resolution::Trait(id)) => Some(*id),
            _ => None,
        }
    }

    /// Identity of the resolution cell: shared by the rebuilds of one ref.
    #[doc(hidden)]
    pub fn cell_addr(&self) -> usize {
        Arc::as_ptr(&self.resolved) as *const () as usize
    }

    /// [`ResolvedRef::def_key`] of the filled cell.
    #[doc(hidden)]
    pub fn def_key(&self) -> Option<TypeDefId> {
        self.resolved().map(|r| r.def_key())
    }

    /// Whether two references name one definition: an open cell names
    /// what its name means in `env`, so the answer does not depend on
    /// which cells a walk filled; two that name nothing, by the written
    /// scope and name. Fills no cell.
    pub(crate) fn same_definition(&self, other: &Self, env: &Env) -> bool {
        let same_name = || self.scope == other.scope && self.name == other.name;
        if self.is_open() && other.is_open() && same_name() {
            return true;
        }
        match (self.peek_target(env), other.peek_target(env)) {
            (Peeked::Def(a), Peeked::Def(b)) => a.def_key() == b.def_key(),
            (Peeked::Trait(a), Peeked::Trait(b)) => a == b,
            (Peeked::Dead(a), Peeked::Dead(b)) => a == b,
            (Peeked::Unresolved, Peeked::Unresolved) => same_name(),
            _ => false,
        }
    }

    /// [`Self::same_definition`] by what the cells hold, for a walk with
    /// no env: a filled cell and an open one are two definitions.
    pub(crate) fn same_filled_definition(&self, other: &Self) -> bool {
        match (self.target(), other.target()) {
            (RefTarget::Def(a), RefTarget::Def(b)) => a == b,
            (RefTarget::Trait(a), RefTarget::Trait(b)) => a == b,
            (RefTarget::Open, RefTarget::Open) => {
                self.scope == other.scope && self.name == other.name
            }
            _ => false,
        }
    }

    /// [`Self::same_filled_definition`] where neither cell is open; `None`
    /// where one is, whose fill may change the answer.
    pub(crate) fn same_settled_definition(&self, other: &Self) -> Option<bool> {
        match (self.target(), other.target()) {
            (RefTarget::Open, _) | (_, RefTarget::Open) => None,
            (RefTarget::Def(a), RefTarget::Def(b)) => Some(a == b),
            (RefTarget::Trait(a), RefTarget::Trait(b)) => Some(a == b),
            _ => Some(false),
        }
    }

    /// Definition-aware equality using filled cells.
    #[doc(hidden)]
    pub fn eq_with_defs(&self, other: &Self) -> bool {
        FilledRef.ref_eq(self, other, &mut CmpMemo::new())
    }

    /// Definition-aware equality peeking open cells in `env` without mutating them.
    #[doc(hidden)]
    pub fn eq_with_defs_in(&self, other: &Self, env: &Env) -> bool {
        PeekRef(env).ref_eq(self, other, &mut CmpMemo::new())
    }

    /// Hold the arguments to `def`'s parameter bounds, as an expansion
    /// does: an open argument cell takes its bound when `commit`, any
    /// other argument must meet it, refused by error when `commit`, else
    /// `false`. A bound that names what `env` does not see (a trait of the
    /// block that wrote this reference, read where a value of the type
    /// went) was held where the reference was written.
    pub(crate) fn hold_bounds_of(
        &self,
        env: &Env,
        def: &ResolvedRef,
        commit: bool,
    ) -> Result<bool> {
        if def.params.iter().all(|(_, b)| b.is_none()) {
            return Ok(true);
        }
        let Some(_active) = ActiveBound::enter(def.def_key(), &self.params) else {
            return Ok(true);
        };
        let Some(known) = def.bindings(&self.params) else { return Ok(true) };
        let unseen = |e: &anyhow::Error| e.downcast_ref::<UnresolvableRef>().is_some();
        let check_rigid = |r: &RigidRef, bound: &Type| -> Result<()> {
            if matches!(bound, Type::Rigid(u) if u.same_rigid(r)) {
                return Ok(());
            }
            if r.conjunct_implies(env, bound)? {
                return Ok(());
            }
            if r.declared_here() {
                bail!("{}", r.undeclared_bound(env, &[bound]))
            }
            let _msg = tvar::Message::enter();
            let name = tvar::printed_rigid_name(r);
            bail!(
                "the body needs '{name} within {bound}, which the signature does not \
                 declare: add {bound} to the bound of '{name}"
            )
        };
        for ((param_name, bound), arg) in def.params.iter().zip(self.params.iter()) {
            let Some(bound) = bound else { continue };
            let bound = bound.replace_tvars(&known);
            if bound.has_param() {
                continue;
            }
            match arg.open_var(env) {
                Some(ops::OpenVarOwned::Cell(tv)) => {
                    if commit {
                        tv.add_body_bound(env, bound)?
                    }
                }
                Some(ops::OpenVarOwned::Rigid(r)) => {
                    if commit {
                        check_rigid(&r, &bound)?;
                    } else if !r.conjunct_implies(env, &bound)? {
                        return Ok(false);
                    }
                }
                Some(ops::OpenVarOwned::Scheme(sr)) => {
                    if !commit && !sr.conjunct_implies(env, &bound)? {
                        return Ok(false);
                    }
                }
                None if commit => {
                    for v in bound.open_members(env, arg) {
                        match v {
                            ops::OpenVarOwned::Cell(tv) => {
                                tv.add_body_bound(env, bound.clone())?
                            }
                            ops::OpenVarOwned::Rigid(r) => check_rigid(&r, &bound)?,
                            ops::OpenVarOwned::Scheme(_) => (),
                        }
                    }
                    if !arg.has_param() {
                        if matches!(
                            bound,
                            Type::Bound(
                                Bound::PackData | Bound::JsonData | Bound::TomlData
                            )
                        ) && !arg.has_unbound()
                            && let Some(r) = bounds::check_typedef_data_bound(
                                env, param_name, &bound, arg,
                            )
                        {
                            match r {
                                Err(e) if unseen(&e) => (),
                                held => held?,
                            }
                        } else {
                            match bound.check_contains(env, arg) {
                                Err(e) if unseen(&e) => (),
                                held => held?,
                            }
                        }
                    }
                }
                None => {
                    if !arg.has_param() {
                        match bound.decided_holds(env, arg) {
                            Ok(true) => (),
                            Ok(false) => return Ok(false),
                            Err(e) if unseen(&e) => (),
                            Err(e) => return Err(e),
                        }
                    }
                }
            }
        }
        Ok(true)
    }

    /// Hold this reference and `twin`, which name one definition, to its
    /// parameter bounds ([`Self::hold_bounds_of`]): what a walk that takes
    /// two applications of one definition by their arguments owes each, as
    /// their expansions would. An open cell takes its twin's definition,
    /// as an expansion would have filled it. Two open cells stay open: the
    /// walk may run under an env that does not see their scope, where the
    /// name means an outer shadow.
    pub(crate) fn hold_bounds_with(
        &self,
        twin: &Self,
        env: &Env,
        commit: bool,
    ) -> Result<bool> {
        let def = match (self.resolved(), twin.resolved()) {
            (Some(d), None) => {
                twin.fill(&d);
                Some(d)
            }
            (None, Some(d)) => {
                self.fill(&d);
                Some(d)
            }
            (Some(d), Some(_)) => Some(d),
            (None, None) => self.resolve_peek(env),
        };
        match def {
            Some(def) => Ok(self.hold_bounds_of(env, &def, commit)?
                && twin.hold_bounds_of(env, &def, commit)?),
            None => Ok(true),
        }
    }

    /// Fill an open cell with `def`.
    fn fill(&self, def: &sync::Arc<ResolvedRef>) {
        let _ =
            self.resolved.set(Resolution::Def(def.def_key(), sync::Arc::downgrade(def)));
    }

    /// Fill an open cell with what `row` names, the same written name as
    /// its definition's check resolved it.
    pub(super) fn fill_as(&self, row: &Self) {
        if self.name == row.name
            && let Some(def) = row.resolved()
        {
            self.fill(&def)
        }
    }

    #[inline]
    pub(crate) fn is_open(&self) -> bool {
        self.resolved.get().is_none()
    }

    /// Does the name mean something: its filled cell, a typedef visible
    /// in `env`, or a trait (a bound)? Never writes the cell: a fill
    /// before every name is registered can capture a shadowed target.
    #[doc(hidden)]
    pub fn names_something(&self, env: &Env) -> bool {
        self.means(env).is_some()
    }

    /// What the name means in `env`, as [`Self::names_something`] reads it.
    #[doc(hidden)]
    pub fn means(&self, env: &Env) -> Option<NameMeans> {
        match self.peek_target(env) {
            Peeked::Def(_) => Some(NameMeans::Type),
            Peeked::Trait(_) => Some(NameMeans::Trait),
            Peeked::Dead(_) | Peeked::Unresolved => None,
        }
    }

    fn check_trait_bound_params(&self, env: &Env, tid: TraitId) -> Result<()> {
        if self.params.is_empty() {
            return Ok(());
        }
        let hole = env.trait_def(tid).is_some_and(|d| d.hole);
        match hole {
            true => bail!(
                "trait {} takes no type arguments in a bound: bound the constructor \
                 (`'c: {}`) and apply it (`'c<T>`), or write `x: {}<T>` on a parameter",
                self.name,
                self.name,
                self.name
            ),
            false => bail!("trait {} takes no type arguments", self.name),
        }
    }

    /// Refuse this application of a name that resolves when it gives the
    /// definition the wrong number of parameters, or a parameter holding
    /// no open cell that the parameter's bound refuses. A parameter that
    /// is a bare open variable takes the parameter's bound, as an
    /// expansion gives it ([`Self::hold_bounds_of`]); no other cell is
    /// written.
    pub fn check_application(&self, env: &Env) -> Result<()> {
        let def = match self.peek_target(env) {
            Peeked::Def(def) => def,
            Peeked::Trait(tid) => return self.check_trait_bound_params(env, tid),
            Peeked::Dead(_) | Peeked::Unresolved => return Ok(()),
        };
        def.check_arity(&self.name, &self.params)?;
        let Some(_active) = ActiveBound::enter(def.def_key(), &self.params) else {
            return Ok(());
        };
        let known = def.bindings(&self.params).expect("arity checked");
        let add_bound = |tv: &TVar, bound: &Type| -> Result<()> {
            if matches!(bound, Type::TVar(u) if u.same_cell(tv)) {
                return Ok(());
            }
            match tvar::cycle_toward_tv(tv, bound, tvar::Toward::Above) {
                Some(tvar::Cycle::Constructor) => {
                    return Err(mismatch::InfiniteType.into());
                }
                Some(tvar::Cycle::Bare) => {
                    bail!(
                        "'{}'s bound reaches '{} through a cycle of bounds",
                        tv.name,
                        tv.name
                    )
                }
                None => (),
            }
            tv.add_body_bound(env, bound.clone())
        };
        let check_rigid = |r: &RigidRef, bound: &Type| -> Result<()> {
            if matches!(bound, Type::Rigid(u) if u.same_rigid(r)) {
                return Ok(());
            }
            if r.conjunct_implies(env, bound)? {
                return Ok(());
            }
            if r.declared_here() {
                bail!("{}", r.undeclared_bound(env, &[bound]))
            }
            let _msg = tvar::Message::enter();
            let name = tvar::printed_rigid_name(r);
            bail!(
                "the body needs '{name} within {bound}, which the signature does not \
                 declare: add {bound} to the bound of '{name}"
            )
        };
        let check_scheme = |sr: &SchemeRef, bound: &Type| -> Result<()> {
            if matches!(bound, Type::Scheme(u) if u.slot_addr() == sr.slot_addr()) {
                return Ok(());
            }
            if sr.conjunct_implies(env, bound)? {
                return Ok(());
            }
            let _msg = tvar::Message::enter();
            let name = tvar::printed_scheme_name(sr);
            bail!(
                "the body needs '{name} within {bound}, which the signature does not \
                 declare: add {bound} to the bound of '{name}"
            )
        };
        for ((param_name, bound), arg) in def.params.iter().zip(self.params.iter()) {
            let Some(bound) = bound else { continue };
            let bound = bound.replace_tvars(&known);
            if bound.has_param() {
                continue;
            }
            match arg.open_var(env) {
                Some(ops::OpenVarOwned::Cell(tv)) => add_bound(&tv, &bound)?,
                Some(ops::OpenVarOwned::Rigid(r)) => check_rigid(&r, &bound)?,
                Some(ops::OpenVarOwned::Scheme(sr)) => check_scheme(&sr, &bound)?,
                None => {
                    for v in bound.open_members(env, arg) {
                        match v {
                            ops::OpenVarOwned::Cell(tv) => add_bound(&tv, &bound)?,
                            ops::OpenVarOwned::Rigid(r) => check_rigid(&r, &bound)?,
                            ops::OpenVarOwned::Scheme(sr) => check_scheme(&sr, &bound)?,
                        }
                    }
                    if !arg.has_unbound() && !bound.has_unbound() && !arg.has_param() {
                        if matches!(
                            bound,
                            Type::Bound(
                                Bound::PackData | Bound::JsonData | Bound::TomlData
                            )
                        ) && let Some(r) =
                            bounds::check_typedef_data_bound(env, param_name, &bound, arg)
                        {
                            r?
                        } else {
                            bound.check_contains(env, arg)?
                        }
                    }
                }
            }
        }
        Ok(())
    }

    /// The canonical [`TypeDefId`] this ref resolves to, without caching.
    pub fn def_key_peek(&self, env: &Env) -> Option<TypeDefId> {
        self.resolve_peek(env).map(|d| d.def_key())
    }

    /// The filled cell's definition, else the name's in its scope now;
    /// fills nothing.
    #[doc(hidden)]
    pub fn resolve_peek(&self, env: &Env) -> Option<sync::Arc<ResolvedRef>> {
        match self.peek_target(env) {
            Peeked::Def(d) => Some(d),
            Peeked::Trait(_) | Peeked::Dead(_) | Peeked::Unresolved => None,
        }
    }

    fn resolve_open(&self, env: &Env) -> Option<crate::env::TypeName> {
        if let Ok(Some(hit)) = env.resolve_type_name(&self.scope, &self.name) {
            return Some(hit);
        }
        if self.pos.is_none()
            && self.ori.is_none()
            && self.scope == *CORE_SCOPE
            && self.name == *ERRCHAIN_NAME
        {
            return env.core_errchain_def().map(crate::env::TypeName::Def);
        }
        None
    }

    /// Why the name does not resolve, when that is a mistake in the path
    /// (an ambiguous glob, `super` past the root, a missing module) and
    /// not an absent name: the error a report names in place of
    /// [`UnresolvableRef`].
    pub fn resolve_error(&self, env: &Env) -> Option<anyhow::Error> {
        env.resolve_type_name(&self.scope, &self.name).err()
    }

    /// Resolve this ref's name in `env` and fill the cell if empty;
    /// `None` iff the name is not visible and the cell is empty. An
    /// existing resolution wins. The snapshot is computed without the
    /// cell lock held (resolution can re-enter). Fills only this ref,
    /// not the snapshot's nested refs: mid-compile the env is
    /// incomplete, and a nested name can resolve to an outer shadow.
    /// A cell whose definition is gone (a type that outlived the env
    /// entry that defined it) is `None` too, and logged: the name may
    /// mean something else now, so it is never re-resolved.
    #[doc(hidden)]
    pub fn resolve_in(&self, env: &Env) -> Option<sync::Arc<ResolvedRef>> {
        let dead = || {
            log::error!(
                "type `{}` outlived its definition in `{}`",
                self.name,
                self.scope
            );
            None
        };
        match self.cell_state() {
            CellState::Def(d) => return Some(d),
            CellState::Dead(_) => return dead(),
            CellState::Trait(_) => return None,
            CellState::Open => (),
        }
        let Some(crate::env::TypeName::Def(r)) = self.resolve_open(env) else {
            return None;
        };
        match self.resolved.set(Resolution::Def(r.def_key(), sync::Arc::downgrade(&r))) {
            Ok(()) => Some(r),
            Err(_) => match self.resolved.get() {
                Some(Resolution::Def(_, w)) => w.upgrade().or_else(dead),
                _ => None,
            },
        }
    }

    /// Refuse this name, a type or a trait, unless `env` resolves it,
    /// whatever its cell holds; an empty cell is filled from `env`.
    pub fn resolve_only_in(&self, env: &Env) -> Result<()> {
        use crate::env::TypeName;
        let Some(hit) = env.resolve_type_name(&self.scope, &self.name)? else {
            return Err(UnresolvableRef::error(self, env));
        };
        let _ = self.resolved.set(match hit {
            TypeName::Def(d) => Resolution::Def(d.def_key(), sync::Arc::downgrade(&d)),
            TypeName::Trait(id) => Resolution::Trait(id),
        });
        Ok(())
    }
}

thread_local! {
    static ACTIVE_BOUNDS: RefCell<SmallVec<[(TypeDefId, u64); 8]>> =
        const { RefCell::new(SmallVec::new_const()) };
}

struct ActiveBound;

impl ActiveBound {
    fn enter(def: TypeDefId, params: &[Type]) -> Option<Self> {
        let mut h = HashMemo::hasher();
        let mut fixed = FixedHashes::new();
        for p in params {
            shape_hash(p, &mut fixed).hash(&mut h);
        }
        let key = (def, h.finish());
        ACTIVE_BOUNDS.with(|s| {
            let mut s = s.borrow_mut();
            if s.contains(&key) {
                None
            } else {
                s.push(key);
                Some(ActiveBound)
            }
        })
    }
}

impl Drop for ActiveBound {
    fn drop(&mut self) {
        ACTIVE_BOUNDS.with(|s| {
            s.borrow_mut().pop();
        });
    }
}

impl Default for TypeRef {
    fn default() -> Self {
        Self {
            scope: ModPath::root(),
            name: ModPath::root(),
            params: TypSlice::from(Vec::<Type>::new()),
            pos: None,
            ori: None,
            resolved: Arc::default(),
        }
    }
}

impl PartialEq for TypeRef {
    fn eq(&self, other: &Self) -> bool {
        LexicalRef.ref_eq(self, other, &mut CmpMemo::new())
    }
}

impl Eq for TypeRef {}

impl PartialOrd for TypeRef {
    fn partial_cmp(&self, other: &Self) -> Option<std::cmp::Ordering> {
        Some(self.cmp(other))
    }
}

impl std::hash::Hash for TypeRef {
    fn hash<H: std::hash::Hasher>(&self, state: &mut H) {
        LexicalRef.ref_hash_memo(self, &mut HashMemo::new()).hash(state);
    }
}

impl Ord for TypeRef {
    fn cmp(&self, other: &Self) -> std::cmp::Ordering {
        LexicalRef.ref_cmp(self, other, &mut CmpMemo::new())
    }
}

/// A bound a cell's constraints may hold beside its types: what a type
/// binding the cell must be, judged as a whole rather than contained.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub enum Bound {
    /// The conjunct `'a: Concrete`: whatever binds the cell is fully known,
    /// with no open cell and no ⊥ in it, so a type-directed builtin can act
    /// on it.
    Concrete,
    /// The conjunct `'a: Data`: whatever binds the cell is data a writer
    /// can write: no reference, no function and no abstract type without
    /// a `Cast` implementation; an open cell holds.
    Data,
    /// The conjunct `'a: Function`: whatever binds the cell is a function
    /// type, so a builtin wrapping a function can read its signature.
    Function,
    /// The conjunct `'a: Singleton`: whatever binds the cell is one type,
    /// not a union of several (arithmetic is `fn<'a: Number + Singleton>`).
    Singleton,
    /// The conjunct `'a: OneNumber`: whatever binds the cell holds at
    /// most one numeric type (`[i64, null]`, not `[i64, f64, null]`).
    OneNumber,
    /// The conjunct `'a: NoError`: no value of whatever binds the cell is
    /// an error (`Result`'s success type).
    NoError,
    /// The conjunct `'a: NoFun`: whatever binds the cell is not a function
    /// and holds no function in any dispatch-tested position (outside a
    /// parameterless abstract type's hidden payload).
    NoFun,
    /// The conjunct `'a: Discernible`: no union anywhere in whatever binds
    /// the cell holds two members with one runtime form
    /// ([`Type::rep_ambiguity`]), so its values compare and hash as their
    /// types do.
    Discernible,
    /// The conjunct `'a: Ordered`: `Discernible`, and no reference where a
    /// comparison looks ([`Type::ref_in`]): a reference's value is its
    /// cell, which neither orders nor names what it points to, so values
    /// of the type order, hash and compare by value alone.
    Ordered,
    /// The conjunct `'a: PackData`: `Data`, plus no union anywhere in
    /// whatever binds the cell holds two distinct abstract types sharing the
    /// same bare type name ([`Type::pack_refusal`]), so what `pack` and `db`
    /// write reads back as the same type; an open cell holds.
    PackData,
    /// The conjunct `'a: JsonData`: `Data`, and every union in whatever binds
    /// the cell tells its members apart by a tag ([`Type::text_refusal`]), so
    /// what `json::read` reads is what was written; an open cell holds.
    JsonData,
    /// `JsonData` for TOML.
    TomlData,
}

/// Type depth is not bounded by source nesting (`let x1 = [x0]; let x2
/// = [x1]; ..` builds a type as deep as the program is long), so every
/// recursive walk, `Eq`, `Ord`, `Hash` and `Debug` included, runs under
/// [`ensure_sufficient`].
#[derive(Clone)]
pub enum Type {
    Bottom,
    Any,
    Primitive(BitFlags<Typ>),
    /// Boxed: inline, a ref (two paths, params, position, origin and
    /// cell) would make every type half again as large.
    Ref(TypArc<TypeRef>),
    Fn(TypArc<FnType>),
    Set(TypSlice<Type>),
    /// Syntactic type variable parameter (parsed AST, signatures, typedefs).
    Param(ArcStr),
    /// Immutable skolem / rigid type variable (never escapes `typecheck0`).
    Rigid(RigidRef),
    /// Immutable quantified scheme variable inside a sealed `Arc<SchemeGraph>`.
    Scheme(SchemeRef),
    /// Immutable provenance tombstone for an input-settled `Bottom` or
    /// upper-bound-fixed (`demanded`) cell.
    Settled(Arc<Settled>),
    /// Private intra-group slot reference inside `RigidGroup` / `SchemeGraph` tables.
    #[doc(hidden)]
    Local(u32),
    TVar(TVar),
    Error(TypArc<Type>),
    Array(TypArc<Type>),
    /// The native linked list. The runtime rep is private to
    /// `node::list`.
    List(TypArc<Type>),
    ByRef(Mutability, TypArc<Type>),
    Tuple(TypSlice<Type>),
    Struct(TypSlice<(ArcStr, Type, WrittenAt)>),
    Variant(ArcStr, TypSlice<Type>, WrittenAt),
    Map(TypArc<MapType>),
    Abstract {
        id: AbstractId,
        params: TypSlice<Type>,
    },
    /// A type constructor applied to one argument (`self<'a>`,
    /// `'c<i64>`). The constructor is a type variable that binds to a
    /// type with a [`Type::Hole`] in its last parameter; once bound the
    /// application is its filled type ([`Type::app`]).
    App(TypArc<Type>, TypArc<Type>),
    /// The hole in a type constructor, written `'_` (`impl Collection
    /// for Array<'_>`). Legal nowhere else.
    Hole,
    /// A conjunct a cell's constraints may hold ([`Bound`]). Legal only as
    /// a constraint.
    Bound(Bound),
}

impl HasTypeFlags for Type {
    #[inline]
    fn type_flags(&self) -> TypeFlags {
        Type::type_flags(self)
    }
}

impl HasTypeFlags for (ArcStr, Type, WrittenAt) {
    #[inline]
    fn type_flags(&self) -> TypeFlags {
        self.1.type_flags()
    }
}

impl HasTypeFlags for (ArcStr, Type) {
    #[inline]
    fn type_flags(&self) -> TypeFlags {
        self.1.type_flags()
    }
}

#[cfg(target_pointer_width = "64")]
const _: () = assert!(size_of::<Type>() <= 32);

impl Type {
    /// O(1) structural bitmask of non-ground variable / provenance variants
    /// reachable in this type without expanding `TypeRef` bodies.
    #[inline]
    pub fn type_flags(&self) -> TypeFlags {
        match self {
            Type::Bottom
            | Type::Any
            | Type::Primitive(_)
            | Type::Hole
            | Type::Bound(_) => TypeFlags::EMPTY,
            Type::TVar(_) => TypeFlags::TVAR,
            Type::Param(_) => TypeFlags::PARAM,
            Type::Rigid(_) => TypeFlags::RIGID,
            Type::Local(slot) => match *slot & RIGID_LOCAL_BIT != 0 {
                true => TypeFlags::RIGID_LOCAL,
                false => TypeFlags::LOCAL,
            },
            Type::Scheme(sr) => TypeFlags::SCHEME | sr.graph().external_flags(),
            Type::Settled(s) => TypeFlags::SETTLED | s.flags,
            Type::Ref(r) => r.flags(),
            Type::Fn(f) => f.flags(),
            Type::Set(ts)
            | Type::Tuple(ts)
            | Type::Variant(_, ts, _)
            | Type::Abstract { params: ts, .. } => ts.flags(),
            Type::Error(t) | Type::Array(t) | Type::List(t) | Type::ByRef(_, t) => {
                t.flags()
            }
            Type::Struct(fs) => fs.flags(),
            Type::Map(m) => m.flags(),
            Type::App(c, a) => c.flags() | a.flags(),
        }
    }

    /// Whether this type contains no variable or provenance node anywhere in
    /// its structural tree (without expanding `TypeRef` bodies). O(1).
    #[inline]
    pub fn is_tvar_free(&self) -> bool {
        self.type_flags().is_empty()
    }

    /// Whether this type holds a typedef formal parameter (`Type::Param`). O(1).
    #[inline]
    pub fn has_param(&self) -> bool {
        self.type_flags().contains(TypeFlags::PARAM)
    }

    pub(crate) fn contains_fn_structural(&self) -> bool {
        fn go(t: &Type, seen: &mut PinnedNodeSet) -> bool {
            ensure_sufficient(|| match t {
                Type::Fn(_) => true,
                t if !seen.visit_part(t) => false,
                t => t
                    .try_for_each_child(&mut |c| match go(c, seen) {
                        true => ControlFlow::Break(()),
                        false => ControlFlow::Continue(()),
                    })
                    .is_break(),
            })
        }
        go(self, &mut PinnedNodeSet::new())
    }
}

/// A map type's key and value types, in one allocation so a map many
/// paths share is one node ([`node_addr`]).
#[derive(Debug)]
pub struct MapType {
    pub key: Type,
    pub value: Type,
}

impl HasTypeFlags for MapType {
    #[inline]
    fn type_flags(&self) -> TypeFlags {
        self.key.type_flags() | self.value.type_flags()
    }
}

impl Debug for Type {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        ensure_sufficient(|| match self {
            Self::Bottom => f.write_str("Bottom"),
            Self::Any => f.write_str("Any"),
            Self::Hole => f.write_str("Hole"),
            Self::Bound(Bound::Concrete) => f.write_str("Concrete"),
            Self::Bound(Bound::Data) => f.write_str("Data"),
            Self::Bound(Bound::Function) => f.write_str("Function"),
            Self::Bound(Bound::Singleton) => f.write_str("Singleton"),
            Self::Bound(Bound::OneNumber) => f.write_str("OneNumber"),
            Self::Bound(Bound::NoError) => f.write_str("NoError"),
            Self::Bound(Bound::NoFun) => f.write_str("NoFun"),
            Self::Bound(Bound::Discernible) => f.write_str("Discernible"),
            Self::Bound(Bound::Ordered) => f.write_str("Ordered"),
            Self::Bound(Bound::PackData) => f.write_str("PackData"),
            Self::Bound(Bound::JsonData) => f.write_str("JsonData"),
            Self::Bound(Bound::TomlData) => f.write_str("TomlData"),
            Self::Primitive(p) => f.debug_tuple("Primitive").field(p).finish(),
            Self::Ref(r) => f.debug_tuple("Ref").field(r).finish(),
            Self::Fn(t) => f.debug_tuple("Fn").field(t).finish(),
            Self::Set(ts) => f.debug_tuple("Set").field(ts).finish(),
            Self::Param(name) => f.debug_tuple("Param").field(name).finish(),
            Self::Rigid(r) => f.debug_tuple("Rigid").field(r).finish(),
            Self::Scheme(sr) => f.debug_tuple("Scheme").field(sr).finish(),
            Self::Settled(s) => f.debug_tuple("Settled").field(s).finish(),
            Self::Local(slot) => f.debug_tuple("Local").field(slot).finish(),
            Self::TVar(tv) => f.debug_tuple("TVar").field(tv).finish(),
            Self::Error(t) => f.debug_tuple("Error").field(t).finish(),
            Self::Array(t) => f.debug_tuple("Array").field(t).finish(),
            Self::List(t) => f.debug_tuple("List").field(t).finish(),
            Self::ByRef(m, t) => f.debug_tuple("ByRef").field(m).field(t).finish(),
            Self::Tuple(ts) => f.debug_tuple("Tuple").field(ts).finish(),
            Self::Struct(fs) => f.debug_tuple("Struct").field(fs).finish(),
            Self::Variant(tag, ts, at) => {
                f.debug_tuple("Variant").field(tag).field(ts).field(at).finish()
            }
            Self::Map(m) => f
                .debug_struct("Map")
                .field("key", &m.key)
                .field("value", &m.value)
                .finish(),
            Self::Abstract { id, params } => f
                .debug_struct("Abstract")
                .field("id", id)
                .field("params", params)
                .finish(),
            Self::App(c, a) => f.debug_tuple("App").field(c).field(a).finish(),
        })
    }
}

/// Whether a reference may be written through: `&T` reads, `&mut T`
/// also writes.
#[derive(
    Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash, netidx_derive::Pack,
)]
pub enum Mutability {
    Shared,
    Mut,
}

impl Mutability {
    fn tag(self) -> u8 {
        match self {
            Mutability::Shared => tag::BYREF,
            Mutability::Mut => tag::BYREF_MUT,
        }
    }

    /// The type and expression prefix: `&` or `&mut `.
    pub fn prefix(self) -> &'static str {
        match self {
            Mutability::Shared => "&",
            Mutability::Mut => "&mut ",
        }
    }
}

mod tag {
    pub const BOTTOM: u8 = 0;
    pub const ANY: u8 = 1;
    pub const PRIMITIVE: u8 = 2;
    pub const REF: u8 = 3;
    pub const FN: u8 = 4;
    pub const SET: u8 = 5;
    pub const TVAR: u8 = 6;
    pub const ERROR: u8 = 7;
    pub const ARRAY: u8 = 8;
    pub const LIST: u8 = 9;
    pub const BYREF: u8 = 10;
    pub const TUPLE: u8 = 11;
    pub const STRUCT: u8 = 12;
    pub const VARIANT: u8 = 13;
    pub const MAP: u8 = 14;
    pub const ABSTRACT: u8 = 15;
    pub const APP: u8 = 16;
    pub const HOLE: u8 = 17;
    pub const CONCRETE: u8 = 18;
    pub const FUNCTION: u8 = 19;
    pub const SINGLETON: u8 = 20;
    pub const ONE_NUMBER: u8 = 21;
    pub const BYREF_MUT: u8 = 22;
    pub const DISCERNIBLE: u8 = 23;
    pub const ORDERED: u8 = 24;
    pub const DATA: u8 = 25;
    pub const NO_ERROR: u8 = 26;
    pub const JSON_DATA: u8 = 27;
    pub const TOML_DATA: u8 = 28;
    pub const PARAM: u8 = 29;
    pub const SETTLED: u8 = 30;
    pub const SCHEME: u8 = 31;
    pub const LOCAL: u8 = 32;
    pub const RIGID: u8 = 33;
    pub const PACK_DATA: u8 = 34;
    pub const NO_FUN: u8 = 35;
}

pub(super) fn key_text(s: &str, out: &mut Vec<u8>) {
    encode_varint(s.len() as u64, out);
    out.put_slice(s.as_bytes());
}

fn key_list(ts: &TypSlice<Type>, out: &mut Vec<u8>) {
    let keep = || KeyedNode::Types(ts.clone());
    image::shared_key(<[Type]>::as_ptr(ts) as usize, keep, out, |out| {
        encode_varint(ts.len() as u64, out);
        for t in ts.iter() {
            t.content_key(out);
        }
    })
}

fn key_map(m: &TypArc<MapType>, out: &mut Vec<u8>) {
    let keep = || KeyedNode::Map(m.clone());
    image::shared_key(TypArc::as_ptr(m) as usize, keep, out, |out| {
        m.key.content_key(out);
        m.value.content_key(out)
    })
}

fn key_one(t: &TypArc<Type>, out: &mut Vec<u8>) {
    let keep = || KeyedNode::Type(t.clone());
    image::shared_key(TypArc::as_ptr(t) as usize, keep, out, |out| t.content_key(out))
}

impl TypeRef {
    fn content_key(&self, out: &mut Vec<u8>) {
        let TypeRef { scope, name, params, pos, ori, resolved } = self;
        key_text(scope, out);
        key_text(name, out);
        key_list(params, out);
        match pos {
            None => out.put_u8(0),
            Some(p) => {
                out.put_u8(1);
                out.put_i32_le(p.line);
                out.put_i32_le(p.column);
            }
        }
        out.put_u64_le(ori.as_ref().map_or(0, |o| Arc::as_ptr(o) as usize as u64));
        out.put_u64_le(Arc::as_ptr(resolved) as *const () as usize as u64);
    }
}

impl Type {
    /// The canonical bytes the image keys this type by: the structure,
    /// with every shared leaf (a variable, a resolution cell, an
    /// origin, a lambda ids cell) by identity.
    pub(crate) fn content_key(&self, out: &mut Vec<u8>) {
        ensure_sufficient(|| self.content_key_inner(out))
    }

    fn content_key_inner(&self, out: &mut Vec<u8>) {
        match self {
            Type::Bottom => out.put_u8(tag::BOTTOM),
            Type::Any => out.put_u8(tag::ANY),
            Type::Hole => out.put_u8(tag::HOLE),
            Type::Bound(Bound::Concrete) => out.put_u8(tag::CONCRETE),
            Type::Bound(Bound::Data) => out.put_u8(tag::DATA),
            Type::Bound(Bound::Function) => out.put_u8(tag::FUNCTION),
            Type::Bound(Bound::Singleton) => out.put_u8(tag::SINGLETON),
            Type::Bound(Bound::OneNumber) => out.put_u8(tag::ONE_NUMBER),
            Type::Bound(Bound::NoError) => out.put_u8(tag::NO_ERROR),
            Type::Bound(Bound::NoFun) => out.put_u8(tag::NO_FUN),
            Type::Bound(Bound::Discernible) => out.put_u8(tag::DISCERNIBLE),
            Type::Bound(Bound::Ordered) => out.put_u8(tag::ORDERED),
            Type::Bound(Bound::PackData) => out.put_u8(tag::PACK_DATA),
            Type::Bound(Bound::JsonData) => out.put_u8(tag::JSON_DATA),
            Type::Bound(Bound::TomlData) => out.put_u8(tag::TOML_DATA),
            Type::Primitive(p) => {
                out.put_u8(tag::PRIMITIVE);
                out.put_u64_le(p.bits() as u64);
            }
            Type::Ref(r) => {
                out.put_u8(tag::REF);
                r.content_key(out);
            }
            Type::Fn(f) => {
                out.put_u8(tag::FN);
                let keep = || KeyedNode::Fn(f.clone());
                image::shared_key(TypArc::as_ptr(f) as usize, keep, out, |out| {
                    f.content_key(out)
                });
            }
            Type::Param(name) => {
                out.put_u8(tag::PARAM);
                key_text(name, out);
            }
            Type::Rigid(r) => {
                out.put_u8(tag::RIGID);
                out.put_u64_le(r.slot_addr() as u64);
            }
            Type::Scheme(sr) => {
                out.put_u8(tag::SCHEME);
                out.put_u64_le(sr.graph.id().inner());
                out.put_u32_le(sr.slot);
                key_text(&sr.name, out);
            }
            Type::Settled(s) => {
                out.put_u8(tag::SETTLED);
                let keep = || KeyedNode::Settled(s.clone());
                image::shared_key(Arc::as_ptr(s) as usize, keep, out, |out| {
                    out.put_u8(tag::SETTLED);
                    out.put_u64_le(Arc::as_ptr(s) as usize as u64);
                });
            }
            Type::Local(slot) => {
                out.put_u8(tag::LOCAL);
                out.put_u32_le(*slot);
            }
            Type::TVar(tv) => {
                out.put_u8(tag::TVAR);
                out.put_u64_le(tv.cell_addr() as u64);
                out.put_u32_le(tv.name.len() as u32);
                out.put_slice(tv.name.as_bytes());
            }
            Type::Set(ts) => {
                out.put_u8(tag::SET);
                key_list(ts, out);
            }
            Type::Tuple(ts) => {
                out.put_u8(tag::TUPLE);
                key_list(ts, out);
            }
            Type::Error(t) => {
                out.put_u8(tag::ERROR);
                key_one(t, out);
            }
            Type::Array(t) => {
                out.put_u8(tag::ARRAY);
                key_one(t, out);
            }
            Type::List(t) => {
                out.put_u8(tag::LIST);
                key_one(t, out);
            }
            Type::ByRef(m, t) => {
                out.put_u8(m.tag());
                key_one(t, out);
            }
            Type::Struct(fs) => {
                out.put_u8(tag::STRUCT);
                image::shared_key(
                    (**fs).as_ptr().addr(),
                    || KeyedNode::Fields(fs.clone()),
                    out,
                    |out| {
                        encode_varint(fs.len() as u64, out);
                        for (n, t, _) in fs.iter() {
                            key_text(n, out);
                            t.content_key(out);
                        }
                    },
                );
            }
            Type::Variant(name, ts, _) => {
                out.put_u8(tag::VARIANT);
                key_text(name, out);
                key_list(ts, out);
            }
            Type::Map(m) => {
                out.put_u8(tag::MAP);
                key_map(m, out);
            }
            Type::Abstract { id, params } => {
                out.put_u8(tag::ABSTRACT);
                out.put_u64_le(id.0);
                key_list(params, out);
            }
            Type::App(c, a) => {
                out.put_u8(tag::APP);
                key_one(c, out);
                key_one(a, out);
            }
        }
    }

    fn shape_len(&self) -> usize {
        ensure_sufficient(|| self.shape_len_inner())
    }

    fn shape_len_inner(&self) -> usize {
        1 + match self {
            Type::Bottom | Type::Any | Type::Hole | Type::Bound(_) => 0,
            Type::Primitive(p) => p.encoded_len(),
            Type::Ref(r) => r.encoded_len(),
            Type::Fn(f) => f.encoded_len(),
            Type::Param(name) => name.encoded_len(),
            Type::Rigid(_) => 0,
            Type::Scheme(sr) => image::scheme_ref_len(sr),
            Type::Settled(s) => image::settled_len(s),
            Type::Local(slot) => varint_len(*slot as u64),
            Type::TVar(tv) => tv.encoded_len(),
            Type::Set(ts) | Type::Tuple(ts) => ts.encoded_len(),
            Type::Error(t) | Type::Array(t) | Type::List(t) | Type::ByRef(_, t) => {
                t.encoded_len()
            }
            Type::Struct(fs) => fs.encoded_len(),
            Type::Variant(name, ts, _) => name.encoded_len() + ts.encoded_len(),
            Type::Map(m) => m.key.encoded_len() + m.value.encoded_len(),
            Type::Abstract { id, params } => id.encoded_len() + params.encoded_len(),
            Type::App(c, a) => c.encoded_len() + a.encoded_len(),
        }
    }

    fn shape_encode(&self, buf: &mut impl BufMut) -> Result<(), PackError> {
        ensure_sufficient(|| self.shape_encode_inner(buf))
    }

    fn shape_encode_inner(&self, buf: &mut impl BufMut) -> Result<(), PackError> {
        match self {
            Type::Bottom => Ok(buf.put_u8(tag::BOTTOM)),
            Type::Any => Ok(buf.put_u8(tag::ANY)),
            Type::Hole => Ok(buf.put_u8(tag::HOLE)),
            Type::Bound(Bound::Concrete) => Ok(buf.put_u8(tag::CONCRETE)),
            Type::Bound(Bound::Data) => Ok(buf.put_u8(tag::DATA)),
            Type::Bound(Bound::Function) => Ok(buf.put_u8(tag::FUNCTION)),
            Type::Bound(Bound::Singleton) => Ok(buf.put_u8(tag::SINGLETON)),
            Type::Bound(Bound::OneNumber) => Ok(buf.put_u8(tag::ONE_NUMBER)),
            Type::Bound(Bound::NoError) => Ok(buf.put_u8(tag::NO_ERROR)),
            Type::Bound(Bound::NoFun) => Ok(buf.put_u8(tag::NO_FUN)),
            Type::Bound(Bound::Discernible) => Ok(buf.put_u8(tag::DISCERNIBLE)),
            Type::Bound(Bound::Ordered) => Ok(buf.put_u8(tag::ORDERED)),
            Type::Bound(Bound::PackData) => Ok(buf.put_u8(tag::PACK_DATA)),
            Type::Bound(Bound::JsonData) => Ok(buf.put_u8(tag::JSON_DATA)),
            Type::Bound(Bound::TomlData) => Ok(buf.put_u8(tag::TOML_DATA)),
            Type::Primitive(p) => {
                buf.put_u8(tag::PRIMITIVE);
                p.encode(buf)
            }
            Type::Ref(r) => {
                buf.put_u8(tag::REF);
                r.encode(buf)
            }
            Type::Fn(f) => {
                buf.put_u8(tag::FN);
                f.encode(buf)
            }
            Type::Param(name) => {
                buf.put_u8(tag::PARAM);
                name.encode(buf)
            }
            Type::Rigid(_) => Err(PackError::InvalidFormat),
            Type::Scheme(sr) => {
                buf.put_u8(tag::SCHEME);
                image::scheme_ref_encode(sr, buf)
            }
            Type::Settled(s) => {
                buf.put_u8(tag::SETTLED);
                image::settled_encode(s, buf)
            }
            Type::Local(slot) => {
                buf.put_u8(tag::LOCAL);
                encode_varint(*slot as u64, buf);
                Ok(())
            }
            Type::TVar(tv) => {
                buf.put_u8(tag::TVAR);
                tv.encode(buf)
            }
            Type::Set(ts) => {
                buf.put_u8(tag::SET);
                ts.encode(buf)
            }
            Type::Tuple(ts) => {
                buf.put_u8(tag::TUPLE);
                ts.encode(buf)
            }
            Type::Error(t) => {
                buf.put_u8(tag::ERROR);
                t.encode(buf)
            }
            Type::Array(t) => {
                buf.put_u8(tag::ARRAY);
                t.encode(buf)
            }
            Type::List(t) => {
                buf.put_u8(tag::LIST);
                t.encode(buf)
            }
            Type::ByRef(m, t) => {
                buf.put_u8(m.tag());
                t.encode(buf)
            }
            Type::Struct(fs) => {
                buf.put_u8(tag::STRUCT);
                fs.encode(buf)
            }
            Type::Variant(name, ts, _) => {
                buf.put_u8(tag::VARIANT);
                name.encode(buf)?;
                ts.encode(buf)
            }
            Type::Map(m) => {
                buf.put_u8(tag::MAP);
                m.key.encode(buf)?;
                m.value.encode(buf)
            }
            Type::Abstract { id, params } => {
                buf.put_u8(tag::ABSTRACT);
                id.encode(buf)?;
                params.encode(buf)
            }
            Type::App(c, a) => {
                buf.put_u8(tag::APP);
                c.encode(buf)?;
                a.encode(buf)
            }
        }
    }

    fn shape_decode(buf: &mut impl Buf) -> Result<Self, PackError> {
        if !buf.has_remaining() {
            return Err(PackError::BufferShort);
        }
        Ok(match buf.get_u8() {
            tag::BOTTOM => Type::Bottom,
            tag::ANY => Type::Any,
            tag::HOLE => Type::Hole,
            tag::CONCRETE => Type::Bound(Bound::Concrete),
            tag::DATA => Type::Bound(Bound::Data),
            tag::FUNCTION => Type::Bound(Bound::Function),
            tag::SINGLETON => Type::Bound(Bound::Singleton),
            tag::ONE_NUMBER => Type::Bound(Bound::OneNumber),
            tag::NO_ERROR => Type::Bound(Bound::NoError),
            tag::NO_FUN => Type::Bound(Bound::NoFun),
            tag::DISCERNIBLE => Type::Bound(Bound::Discernible),
            tag::ORDERED => Type::Bound(Bound::Ordered),
            tag::PACK_DATA => Type::Bound(Bound::PackData),
            tag::JSON_DATA => Type::Bound(Bound::JsonData),
            tag::TOML_DATA => Type::Bound(Bound::TomlData),
            tag::PRIMITIVE => Type::Primitive(PackTrait::decode(buf)?),
            tag::REF => Type::Ref(PackTrait::decode(buf)?),
            tag::FN => Type::Fn(PackTrait::decode(buf)?),
            tag::PARAM => Type::Param(PackTrait::decode(buf)?),
            tag::SCHEME => Type::Scheme(image::scheme_ref_decode(buf)?),
            tag::SETTLED => Type::Settled(image::settled_decode(buf)?),
            tag::LOCAL => {
                if !scheme::allow_scheme_local() {
                    return Err(PackError::InvalidFormat);
                }
                let idx = u32::try_from(decode_varint(buf)?)
                    .map_err(|_| PackError::InvalidFormat)?;
                if idx & RIGID_LOCAL_BIT != 0 {
                    return Err(PackError::InvalidFormat);
                }
                Type::Local(idx)
            }
            tag::TVAR => Type::TVar(PackTrait::decode(buf)?),
            tag::SET => Type::Set(PackTrait::decode(buf)?),
            tag::TUPLE => Type::Tuple(PackTrait::decode(buf)?),
            tag::ERROR => Type::Error(PackTrait::decode(buf)?),
            tag::ARRAY => Type::Array(PackTrait::decode(buf)?),
            tag::LIST => Type::List(PackTrait::decode(buf)?),
            tag::BYREF => Type::ByRef(Mutability::Shared, PackTrait::decode(buf)?),
            tag::BYREF_MUT => Type::ByRef(Mutability::Mut, PackTrait::decode(buf)?),
            tag::STRUCT => Type::Struct(PackTrait::decode(buf)?),
            tag::VARIANT => {
                let name = PackTrait::decode(buf)?;
                Type::Variant(name, PackTrait::decode(buf)?, WrittenAt::NOWHERE)
            }
            tag::MAP => {
                let key = PackTrait::decode(buf)?;
                Type::map(key, PackTrait::decode(buf)?)
            }
            tag::ABSTRACT => {
                let id = PackTrait::decode(buf)?;
                Type::Abstract { id, params: PackTrait::decode(buf)? }
            }
            tag::APP => {
                let c = PackTrait::decode(buf)?;
                Type::App(c, PackTrait::decode(buf)?)
            }
            _ => return Err(PackError::UnknownTag),
        })
    }
}

/// Under an image session a type is an object keyed by its content,
/// written once and referenced afterwards.
impl PackTrait for Type {
    fn encoded_len(&self) -> usize {
        if image::is_encoding() { image::type_len(self) } else { self.shape_len() }
    }

    fn encode(&self, buf: &mut impl BufMut) -> Result<(), PackError> {
        if image::is_encoding() {
            image::type_encode(self, buf, |b| self.shape_encode(b))
        } else {
            self.shape_encode(buf)
        }
    }

    fn decode(buf: &mut impl Buf) -> Result<Self, PackError> {
        // depth follows the encoded bytes (an image or packed AST)
        ensure_sufficient(|| {
            if image::is_decoding() {
                image::object_decode(buf, |b| Self::shape_decode(b), |b| Self::decode(b))
            } else {
                Self::shape_decode(buf)
            }
        })
    }
}

/// Structural equality with content-Arc pointer shortcuts (the

impl Default for Type {
    fn default() -> Self {
        Self::Bottom
    }
}

impl Type {
    /// A `'static` ⊥ for a node whose type is bottom: with drop glue,
    /// `&Type::Bottom` is not promoted.
    pub const BOTTOM: &'static Type = &Type::Bottom;

    /// The type of a literal value, in an expression or a pattern: its
    /// primitive, or for `error:<v>` the error of its payload's type. A
    /// literal no type names (`abstract:..`, a collection) is refused.
    pub fn of_literal(v: &netidx_value::Value) -> Result<Type> {
        use netidx_value::Value;
        ensure_sufficient(|| match v {
            Value::Error(p) => Ok(Type::Error(TypArc::new(Type::of_literal(p)?))),
            Value::Abstract(_) => {
                bail!(
                    "an abstract value literal has no type: build it with its constructor"
                )
            }
            Value::Array(_) | Value::Map(_) => {
                bail!("a collection value literal has no type: write it as an expression")
            }
            v => Ok(Type::Primitive(Typ::get(v).into())),
        })
    }
}

/// Field drop glue runs after `drop` returns and cannot be guarded, so
/// a composite that owns the last reference to its content drops its
/// fields here, under the guard, out of a `ManuallyDrop` copy; the glue
/// then drops the leaf left behind. A shared content only decrements.
impl Drop for Type {
    fn drop(&mut self) {
        use std::{mem::ManuallyDrop, ptr};
        let last = match self {
            Type::Bottom
            | Type::Any
            | Type::Hole
            | Type::Bound(_)
            | Type::Primitive(_)
            | Type::Param(_)
            | Type::Local(_)
            | Type::TVar(_) => false,
            Type::Rigid(r) => r.is_unique(),
            Type::Scheme(sr) => Arc::is_unique(&sr.graph),
            Type::Settled(s) => Arc::is_unique(s),
            Type::Ref(tr) => tr.is_unique(),
            Type::Fn(f) => f.is_unique(),
            Type::Set(ts) | Type::Tuple(ts) | Type::Variant(_, ts, _) => ts.is_unique(),
            Type::Abstract { params, .. } => params.is_unique(),
            Type::Error(a) | Type::Array(a) | Type::List(a) | Type::ByRef(_, a) => {
                a.is_unique()
            }
            Type::Struct(fs) => fs.is_unique(),
            Type::Map(m) => m.is_unique(),
            Type::App(a, b) => a.is_unique() || b.is_unique(),
        };
        if !last {
            return;
        }
        let t = ManuallyDrop::new(mem::take(self));
        // SAFETY: each field is read out once and `t` is never dropped.
        ensure_sufficient(|| unsafe {
            match &*t {
                Type::Bottom
                | Type::Any
                | Type::Hole
                | Type::Bound(_)
                | Type::Primitive(_)
                | Type::Local(_) => (),
                Type::Ref(r) => drop(ptr::read(r)),
                Type::Fn(f) => drop(ptr::read(f)),
                Type::Param(name) => drop(ptr::read(name)),
                Type::Rigid(r) => drop(ptr::read(r)),
                Type::Scheme(sr) => drop(ptr::read(sr)),
                Type::Settled(s) => drop(ptr::read(s)),
                Type::TVar(tv) => drop(ptr::read(tv)),
                Type::Set(ts) | Type::Tuple(ts) => drop(ptr::read(ts)),
                Type::Error(a) | Type::Array(a) | Type::List(a) | Type::ByRef(_, a) => {
                    drop(ptr::read(a))
                }
                Type::Struct(fs) => drop(ptr::read(fs)),
                Type::Variant(tag, ts, _) => {
                    drop(ptr::read(tag));
                    drop(ptr::read(ts))
                }
                Type::Map(m) => drop(ptr::read(m)),
                Type::Abstract { id: _, params } => drop(ptr::read(params)),
                Type::App(c, a) => {
                    drop(ptr::read(c));
                    drop(ptr::read(a))
                }
            }
        })
    }
}

/// An id that is the low 64 bits of a uuid: a fixed eight bytes, where a
/// varint would take ten.
macro_rules! uuid_id_codec {
    ($id:ty) => {
        impl PackTrait for $id {
            fn encoded_len(&self) -> usize {
                self.inner().encoded_len()
            }

            fn encode(&self, buf: &mut impl BufMut) -> Result<(), PackError> {
                self.inner().encode(buf)
            }

            fn decode(buf: &mut impl Buf) -> Result<Self, PackError> {
                Ok(<$id>::from_inner(u64::decode(buf)?))
            }
        }
    };
}

uuid_id_codec!(AbstractId);
uuid_id_codec!(TraitId);

/// What a written name means ([`TypeRef::means`]).
#[doc(hidden)]
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum NameMeans {
    Type,
    Trait,
}

#[cfg(test)]
mod test;
