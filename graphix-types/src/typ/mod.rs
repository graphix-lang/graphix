use crate::{
    AddrMap, AddrSet, Gc, GcSlice, PRINT_FLAGS, PrintFlag, SourcePosition,
    dbgenv::gxdbg_typeref,
    env::Env,
    expr::{ModPath, Origin, Source, WrittenAt},
    format_with_flags,
    gc::Trace,
    image::{self, KeyedNode},
    stack::ensure_sufficient,
};
use ahash::{AHashMap, AHashSet};
use anyhow::{Result, bail};
use arcstr::ArcStr;
use bytes::{Buf, BufMut};
use compact_str::{CompactString, format_compact};
use enumflags2::BitFlags;
use netidx_core::{
    pack::{Pack as PackTrait, PackError, encode_varint},
    path::Path,
};
use netidx_value::Typ;
use nohash::IntMap;
use parking_lot::Mutex;
use poolshark::{IsoPoolable, local::LPooled};
use smallvec::{SmallVec, smallvec};
use std::{
    any::TypeId,
    cell::{OnceCell, RefCell},
    cmp::Ordering,
    collections::hash_map::Entry,
    fmt::Debug,
    hash::{Hash, Hasher},
    iter, mem,
    ops::{ControlFlow, Deref, DerefMut},
    sync::{
        self, LazyLock, OnceLock, Weak,
        atomic::{AtomicUsize, Ordering as AtomicOrdering},
    },
};
use triomphe::Arc;

static CORE_SCOPE: LazyLock<ModPath> = LazyLock::new(|| ModPath::from(["core"]));
static ERRCHAIN_NAME: LazyLock<ModPath> = LazyLock::new(|| ModPath::from(["ErrChain"]));

pub mod bounds;
mod cast;
pub use cast::{CastInput, Indiscernible, IsAFlags, Open, ShallowScrutinee, Unnamed};
mod contains;
pub(crate) use contains::find_impl;
pub use contains::{AmbiguousMember, InfiniteType, TypeMismatch};
pub(crate) mod expansive;
pub mod fntyp;
pub mod holds;
mod matches;
mod normalize;
pub use normalize::{NormKey, norm_key};
mod print;
pub use print::{Brief, Noted};
mod readoff;
pub(crate) mod regular;
mod textdata;
pub use textdata::{TextRefusal, toml_root_refusal};
mod setops;
#[doc(hidden)]
pub use setops::strictly_identical;
#[doc(hidden)]
pub mod settle;
pub(crate) mod tval;
pub(crate) mod variance;
pub use tval::member_of;
#[doc(hidden)]
pub mod tvar;

pub use fntyp::{
    DefaultType, FnArgKind, FnArgType, FnType, ParseDepth, check_bounds_acyclic,
    declared_name, seed_conjuncts, written_name,
};
pub use tval::{Naked, NakedPrefix, PlainScalar, TVal};
pub use tvar::TVar;

struct AndAc(bool);

impl FromIterator<bool> for AndAc {
    fn from_iter<T: IntoIterator<Item = bool>>(iter: T) -> Self {
        AndAc(iter.into_iter().all(|b| b))
    }
}

impl Type {
    /// What a walk that visits each shared node once keys it by: a
    /// composite's content allocation, a reference's, a var's cell;
    /// `None` for a leaf and for `App`, whose content is two allocations.
    pub fn shared_identity(&self) -> Option<usize> {
        match self {
            Type::TVar(tv) => Some(tv.cell_addr()),
            Type::Ref(r) => Some(Gc::as_ptr(r).addr()),
            t => node_addr(t),
        }
    }

    /// What a rewrite keys the nodes it rebuilds by: [`Self::node_key`]
    /// of a node with parts ([`node_addr`]), so `None` for a var, which
    /// it takes by its cell, and for a tag or an abstract type with no
    /// parameter.
    pub(super) fn part_key(&self) -> Option<NodeKey> {
        match self {
            Type::Variant(_, ts, _) | Type::Abstract { params: ts, .. }
                if ts.is_empty() =>
            {
                None
            }
            t => node_addr(t).map(|a| (a, t.name_word())),
        }
    }

    /// What two nodes over one content allocation may differ by: a
    /// variant's tag, an abstract type's id.
    fn name_word(&self) -> usize {
        match self {
            Type::Variant(tag, _, _) => tag.as_ptr().addr(),
            Type::Abstract { id, .. } => id.0 as usize,
            _ => 0,
        }
    }

    /// What a walk that remembers answers about shared nodes keys one by:
    /// its [`Type::shared_identity`] and what that leaves out, which two
    /// nodes over one content allocation may differ by (a variant's tag,
    /// an abstract type's id).
    pub fn node_key(&self) -> Option<NodeKey> {
        Some((self.shared_identity()?, self.name_word()))
    }

    /// [`Self::param_key`], each named type applied to parameters under
    /// this one that `app` knows by two words of its own (the same for
    /// every application of one definition to the same parameters, and
    /// for no other) keyed by them: the key of a parameter nested deep is
    /// then short.
    pub(super) fn param_key_with(&self, app: AppWords<'_>) -> ParamKey {
        let mut words = SmallVec::new();
        self.key_words(&mut words, &mut KeyWalk { at: LPooled::take(), app });
        ParamKey(words)
    }

    /// The words of [`Type::param_key`]: a tag, then the part's content; a
    /// shared node met again in this key by the position its first words
    /// start at (`walk.at`, by its [`Type::node_key`]).
    fn key_words(&self, out: &mut SmallVec<[usize; 8]>, walk: &mut KeyWalk) {
        #[cfg(test)]
        KEY_STEPS.with(|n| n.set(n.get() + 1));
        let each = |ts: &[Type], out: &mut SmallVec<[usize; 8]>, walk: &mut KeyWalk| {
            out.push(ts.len());
            ts.iter().for_each(|t| t.key_words(out, walk))
        };
        if let Some(k) = self.node_key() {
            match walk.at.entry(k) {
                Entry::Occupied(e) => return out.extend([7, *e.get()]),
                Entry::Vacant(e) => {
                    e.insert(out.len());
                }
            }
        }
        ensure_sufficient(|| match self {
            Type::Bottom => out.push(0),
            Type::Any => out.push(1),
            Type::Hole => out.push(2),
            Type::Bound(b) => out.extend([3, *b as usize]),
            Type::Primitive(p) => out.extend([4, p.bits() as usize]),
            Type::TVar(tv) => out.extend([5, tv.cell_addr()]),
            Type::Fn(f) if !f.quantifiers.is_empty() => {
                out.extend([6, Gc::as_ptr(f).addr()])
            }
            Type::Ref(r) => {
                let known = match r.params.is_empty() {
                    true => None,
                    false => (walk.app)(self),
                };
                match known {
                    Some([def, id]) => out.extend([8, def, id]),
                    None => {
                        out.extend([10, Arc::as_ptr(&r.resolved).addr()]);
                        each(&r.params, out, walk)
                    }
                }
            }
            Type::Set(ts) => {
                out.push(11);
                each(ts, out, walk)
            }
            Type::Tuple(ts) => {
                out.push(12);
                each(ts, out, walk)
            }
            Type::Error(t) => {
                out.push(13);
                t.key_words(out, walk)
            }
            Type::Array(t) => {
                out.push(14);
                t.key_words(out, walk)
            }
            Type::List(t) => {
                out.push(15);
                t.key_words(out, walk)
            }
            Type::ByRef(Mutability::Shared, t) => {
                out.push(16);
                t.key_words(out, walk)
            }
            Type::ByRef(Mutability::Mut, t) => {
                out.push(17);
                t.key_words(out, walk)
            }
            Type::Struct(fs) => {
                out.extend([18, fs.len()]);
                for (name, t, _) in fs.iter() {
                    text_words(name, out);
                    t.key_words(out, walk)
                }
            }
            Type::Variant(tag, ts, _) => {
                out.push(19);
                text_words(tag, out);
                each(ts, out, walk)
            }
            Type::Map(m) => {
                out.push(20);
                m.key.key_words(out, walk);
                m.value.key_words(out, walk)
            }
            Type::Abstract { id, params } => {
                out.extend([21, id.0 as usize]);
                each(params, out, walk)
            }
            Type::App(c, a) => {
                out.push(22);
                c.key_words(out, walk);
                a.key_words(out, walk)
            }
            Type::Fn(f) => {
                let FnType {
                    args,
                    vargs,
                    rtype,
                    throws,
                    explicit_throws,
                    quantifiers: _,
                    lambda_ids,
                } = &**f;
                let own = lambda_ids.own().map_or(0, |id| id.inner() as usize + 1);
                out.extend([23, own, args.len()]);
                for a in args.iter() {
                    match &a.kind {
                        FnArgKind::Positional { name: None } => out.push(0),
                        FnArgKind::Positional { name: Some(n) } => {
                            out.push(1);
                            text_words(n, out)
                        }
                        FnArgKind::Labeled { name, default } => {
                            let own = default.as_ref().and_then(|d| d.own());
                            let kind = match default {
                                None => 0,
                                Some(DefaultType::Param) => 1,
                                Some(DefaultType::Of(_)) => 2,
                                Some(DefaultType::Each) => 3,
                            };
                            out.extend([2, kind]);
                            text_words(name, out);
                            if let Some(d) = own {
                                d.key_words(out, walk)
                            }
                        }
                    }
                    a.typ.key_words(out, walk)
                }
                match vargs {
                    None => out.push(0),
                    Some(t) => {
                        out.push(1);
                        t.key_words(out, walk)
                    }
                }
                rtype.key_words(out, walk);
                throws.key_words(out, walk);
                out.push(*explicit_throws as usize)
            }
        })
    }
}

/// `s` as key words: its length, then its bytes eight to a word.
fn text_words(s: &str, out: &mut SmallVec<[usize; 8]>) {
    out.push(s.len());
    out.extend(s.as_bytes().chunks(8).map(|c| {
        let mut w = [0u8; 8];
        w[..c.len()].copy_from_slice(c);
        u64::from_le_bytes(w) as usize
    }))
}

/// A shared node as [`Type::node_key`] keys it: its identity, then a
/// variant's tag or an abstract type's id.
pub type NodeKey = (usize, usize);

/// What a walk knows an application by, if it does
/// ([`Type::param_key_with`]).
pub(super) type AppWords<'a> = &'a mut dyn FnMut(&Type) -> Option<[usize; 2]>;

/// One key's walk: where each shared node's first words start, and the
/// applications its owner knows.
struct KeyWalk<'a> {
    at: LPooled<AHashMap<NodeKey, usize>>,
    app: AppWords<'a>,
}

/// A typedef application's parameter as [`Type::param_key`] keys it: by
/// its content, a variable by its cell, a name by its resolution and
/// parameters (or by what the walk knows it as), a function type with
/// quantifiers of its own by its node and any other with the lambda it
/// is, a shared node met again by where its first words start.
/// Each tag fixes the words that follow it, so equal keys are one type,
/// though not one set of linked lambdas: a function type's
/// `lambda_ids` past its own id are left out, so a memo hit on a second,
/// content-equal pair skips the link its containment would make.
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub struct ParamKey(SmallVec<[usize; 8]>);

/// A typedef application as a walk that meets it many times keys it: its
/// definition and its parameters' keys ([`Type::param_key`]).
pub type AppKey = (TypeDefId, SmallVec<[ParamKey; 2]>);

impl TypeRef {
    /// The [`AppKey`] of this application of the definition `def`.
    pub fn app_key(&self, def: TypeDefId) -> AppKey {
        self.app_key_with(def, &mut |_| None)
    }

    /// [`Self::app_key`] over [`Type::param_key_with`].
    pub(super) fn app_key_with(&self, def: TypeDefId, app: AppWords<'_>) -> AppKey {
        (def, self.params.iter().map(|p| p.param_key_with(app)).collect())
    }
}

/// The typedef applications a walk has expanded, by [`AppKey`], each held
/// so its keys stay its own.
#[derive(Default)]
pub(crate) struct Unfolded(LPooled<AHashMap<AppKey, Type>>);

impl Unfolded {
    /// Whether the walk meets `t`, a resolved typedef application, for
    /// the first time.
    pub(crate) fn first(&mut self, t: &Type) -> bool {
        let Type::Ref(tr) = t else { return true };
        let Some(def) = tr.def_key() else { return true };
        match self.0.entry(tr.app_key(def)) {
            Entry::Occupied(_) => false,
            Entry::Vacant(e) => {
                e.insert(t.clone());
                true
            }
        }
    }
}

/// The pairs of shared composites a walk over two types found to give
/// one answer that holds for the rest of the walk (a conjunctive walk's
/// agreements, a disjunctive walk's falses), so a DAG is walked once per
/// pair of nodes rather than once per path.
/// A walk remembers nothing for its first `NodePairs::EAGER` nodes,
/// which is every walk of a small type. Each pair is held for the walk,
/// so an address stays its node's.
#[derive(Default)]
pub(super) struct NodePairs {
    seen: u32,
    found: Option<LPooled<AHashMap<(NodeKey, NodeKey), (Type, Type)>>>,
}

impl NodePairs {
    pub(super) const EAGER: u32 = 64;

    /// The key of the node pair `t0`, `t1`, when both are shared
    /// composites and the walk has grown past `EAGER`.
    #[inline]
    pub(super) fn key(&mut self, t0: &Type, t1: &Type) -> Option<(NodeKey, NodeKey)> {
        if self.seen < Self::EAGER {
            self.seen += 1;
            return None;
        }
        match (t0, t1) {
            (Type::TVar(_), _) | (_, Type::TVar(_)) => None,
            _ => Some((t0.node_key()?, t1.node_key()?)),
        }
    }

    pub(super) fn contains(&self, key: (NodeKey, NodeKey)) -> bool {
        self.found.as_ref().is_some_and(|f| f.contains_key(&key))
    }

    pub(super) fn insert(&mut self, key: (NodeKey, NodeKey), t0: &Type, t1: &Type) {
        self.found
            .get_or_insert_with(LPooled::take)
            .insert(key, (t0.clone(), t1.clone()));
    }

    pub(super) fn clear(&mut self) {
        if let Some(f) = &mut self.found {
            f.clear()
        }
    }
}

impl Type {
    /// Whether `self` and `other` are one shared node ([`node_addr`]).
    pub fn same_node(&self, other: &Type) -> bool {
        node_addr(self).is_some_and(|a| node_addr(other) == Some(a))
    }
}

/// The address of a composite's content allocation, its low bits telling
/// apart the kinds (and a reference's mutability) that can wrap one
/// allocation, and of a named type applied to parameters, for walks that
/// visit each shared node once; `None` for leaves, a name with no
/// parameter among them, and for `App`, whose content is two allocations.
pub(super) fn node_addr(t: &Type) -> Option<usize> {
    const _: () = assert!(align_of::<Type>() >= 8);
    let slice = |a: &GcSlice<Type>, kind: usize| (**a).as_ptr().addr() | kind;
    let boxed = |a: &Gc<Type>, kind: usize| (&**a as *const Type).addr() | kind;
    match t {
        Type::Set(a) => Some(slice(a, 0)),
        Type::Tuple(a) => Some(slice(a, 1)),
        Type::Variant(_, a, _) => Some(slice(a, 2)),
        Type::Abstract { params: a, .. } => Some(slice(a, 3)),
        Type::Struct(a) => Some((**a).as_ptr().addr()),
        Type::Fn(f) => Some((&**f as *const FnType).addr()),
        Type::Array(a) => Some(boxed(a, 0)),
        Type::List(a) => Some(boxed(a, 1)),
        Type::Error(a) => Some(boxed(a, 2)),
        Type::ByRef(Mutability::Shared, a) => Some(boxed(a, 3)),
        Type::ByRef(Mutability::Mut, a) => Some(boxed(a, 4)),
        Type::Map(m) => Some((&**m as *const MapType).addr()),
        Type::Ref(r) if !r.params.is_empty() => Some(Gc::as_ptr(r).addr()),
        Type::Ref(_)
        | Type::App(..)
        | Type::Hole
        | Type::Bound(_)
        | Type::Primitive(_)
        | Type::Any
        | Type::Bottom
        | Type::TVar(_) => None,
    }
}

/// A `collect_tvars` walk's state: each node walked (`nodes` holds it, so
/// a normalized conjunct dropped mid-walk cannot lend its address to a
/// node never walked), one normal form for every conjunct it meets, so a
/// conjunct met again is the node walked before, and the quantifiers of
/// the signature it is in (`scope`, [`FnType::in_name_scope`]).
struct TVarsSeen {
    nodes: LPooled<AHashMap<usize, Type>>,
    norm: normalize::NormCx,
    scope: Option<LPooled<AHashSet<ArcStr>>>,
}

impl TVarsSeen {
    fn take() -> Self {
        Self { nodes: LPooled::take(), norm: normalize::NormCx::take(), scope: None }
    }

    /// Whether the walk passes `tv`'s conjuncts. A signature's walk passes
    /// those of its own quantifiers alone: a cell declared outside it is
    /// its declarer's, whose bounds name its declarer's variables, never
    /// the signature's. A walk no signature encloses passes every cell's.
    fn passes(&self, tv: &TVar) -> bool {
        self.scope.as_ref().is_none_or(|own| own.contains(&tv.name))
    }
}

/// A relation's question about two types, by their [`RefHist::ref_id`]s.
type RefPair = (Option<usize>, Option<usize>);

/// A walk's answer for a pair of types, kept with the pair, which holds
/// every address the pair's [`RefPair`] reads while the answer is kept.
struct Kept<A> {
    answer: A,
    _sides: (Type, Type),
}

impl<A> Kept<A> {
    fn new(answer: A, t0: &Type, t1: &Type) -> Self {
        Kept { answer, _sides: (t0.clone(), t1.clone()) }
    }
}

/// What a memo holds beside a key that reads a type's address
/// ([`Type::shared_identity`]), so no other type takes the address while
/// the key stands: a var's cell, which a merge takes from the var; any
/// other node itself.
enum Held {
    Cell { _cell: tvar::CellRef },
    Node { _node: Type },
}

impl Held {
    fn of(t: &Type) -> Self {
        match t {
            Type::TVar(tv) => Held::Cell { _cell: tv.cell() },
            t => Held::Node { _node: t.clone() },
        }
    }
}

/// A relation's cycle memo: ids for the types a walk meets, and
/// `inner`, the relation's own record of the pairs in progress.
/// A pooled container taken at its first write: most walks never
/// write theirs.
struct Lazy<T: IsoPoolable>(Option<LPooled<T>>);

impl<T: IsoPoolable> Default for Lazy<T> {
    fn default() -> Self {
        Self::new()
    }
}

impl<T: IsoPoolable> Lazy<T> {
    fn new() -> Self {
        Self(None)
    }

    fn get(&self) -> Option<&T> {
        self.0.as_deref()
    }

    fn get_mut(&mut self) -> &mut T {
        self.0.get_or_insert_with(LPooled::take)
    }
}

struct RefHist<H: IsoPoolable> {
    /// Taken from the pool at the first write; `empty` answers reads before.
    inner: Option<LPooled<H>>,
    empty: OnceCell<H>,
    /// Definition key → the resolution it came from, pinned so the key
    /// is not reused.
    ref_defs: Lazy<AHashMap<TypeDefId, sync::Arc<ResolvedRef>>>,
    /// (Definition key, param list address) → the param list, pinned,
    /// and its application's id: a ref met again keeps its id.
    ref_nodes: Lazy<AHashMap<(TypeDefId, usize), (GcSlice<Type>, usize)>>,
    /// (Definition key, the params' [`Self::param_id`]s) → id.
    ref_apps: Lazy<AHashMap<(TypeDefId, SmallVec<[usize; 4]>), usize>>,
    /// Content identity → id for non-Ref types, so the cycle memo does
    /// not conflate distinct finite sub-problems, each type held so the
    /// address its key reads stays its own.
    content_ids: Lazy<AHashMap<NormKey, (usize, Held)>>,
    /// Structure → id for composite non-Ref types, open cells by their
    /// cell: an expansion rebuilt at every visit meets its earlier self.
    /// A hash bucket holds the types themselves, matched by
    /// `union_identical_in`.
    shape_ids: Lazy<IntMap<u64, SmallVec<[(Type, usize); 1]>>>,
    /// The hashes `shape_ids` takes that read no cell, kept for every
    /// later one.
    fixed_hashes: Lazy<FixedHashes>,
    next_id: usize,
}

/// The shape hashes a [`RefHist`] keeps for all its walks: those of the
/// shared nodes whose hash reads no cell, each node held.
type FixedHashes = AddrMap<(Type, u64)>;

/// A hash of `t`'s structure consistent with `union_identical`: a bound
/// cell is its binding, an open cell its cell (inside a function type,
/// whose identity pairs its cells, any open cell alike), a union's members
/// in any order.
fn shape_hash(t: &Type, fixed: &mut FixedHashes) -> u64 {
    let mut memo = ShapeMemo { outside: LPooled::take(), in_fn: Lazy::new() };
    shape_hash_memo(t, false, &mut memo, fixed).0
}

/// The hashes one [`shape_hash`] took of shared nodes that read a cell,
/// by identity, those taken inside a function type apart.
struct ShapeMemo {
    outside: LPooled<AddrMap<u64>>,
    in_fn: Lazy<AddrMap<u64>>,
}

impl ShapeMemo {
    fn get(&self, in_fn: bool, k: usize) -> Option<u64> {
        match in_fn {
            false => self.outside.get(&k).copied(),
            true => self.in_fn.get().and_then(|m| m.get(&k)).copied(),
        }
    }

    fn insert(&mut self, in_fn: bool, k: usize, h: u64) {
        match in_fn {
            false => self.outside.insert(k, h),
            true => self.in_fn.get_mut().insert(k, h),
        };
    }
}

/// [`shape_hash`], and whether it read no cell: each shared node hashed
/// once (`memo`, by identity), and one that read no cell once for all
/// (`fixed`). `in_fn`: `t` is inside a function type.
fn shape_hash_memo(
    t: &Type,
    in_fn: bool,
    memo: &mut ShapeMemo,
    fixed: &mut FixedHashes,
) -> (u64, bool) {
    let key = t.shared_identity();
    if let Some(k) = key {
        if let Some((_, h)) = fixed.get(&k) {
            return (*h, true);
        }
        if let Some(h) = memo.get(in_fn, k) {
            return (h, false);
        }
    }
    let (h, cell_free) = shape_hash_node(t, in_fn, memo, fixed);
    match key {
        Some(k) if cell_free => {
            fixed.insert(k, (t.clone(), h));
        }
        Some(k) => memo.insert(in_fn, k, h),
        None => (),
    }
    (h, cell_free)
}

fn shape_hash_node(
    t: &Type,
    in_fn: bool,
    memo: &mut ShapeMemo,
    fixed: &mut FixedHashes,
) -> (u64, bool) {
    #[cfg(test)]
    SHAPE_HASH_STEPS.with(|n| n.set(n.get() + 1));
    ensure_sufficient(|| {
        let mut cell_free = true;
        let mut part = |t: &Type, in_fn: bool| {
            let (h, free) = shape_hash_memo(t, in_fn, memo, fixed);
            cell_free &= free;
            h
        };
        let h = match t {
            Type::TVar(tv) => match tv.binding() {
                Some(b) => return (part(&b, in_fn), false),
                None if in_fn => return (0, false),
                None => return (cell_hash(tv), false),
            },
            t => node_hash(t, in_fn, true, &mut part),
        };
        (h, cell_free)
    })
}

/// The hash of an open cell that a hash of structure reads by its cell.
pub(super) fn cell_hash(tv: &TVar) -> u64 {
    let mut h = ahash::AHasher::default();
    (0u8, tv.cell_addr()).hash(&mut h);
    h.finish()
}

/// The hash of the node `t`, no variable, from `part`'s hash of each of
/// its parts (`part` is told whether the part is inside a function type):
/// two nodes an identity of `setops` holds one, their parts hashed alike,
/// hash alike. `named`: a named type hashes its written scope and name,
/// which two names of one definition do not share.
pub(super) fn node_hash(
    t: &Type,
    in_fn: bool,
    named: bool,
    part: &mut impl FnMut(&Type, bool) -> u64,
) -> u64 {
    let mut h = ahash::AHasher::default();
    match t {
        Type::Set(ts) => {
            let members = ts.iter().fold(0u64, |a, t| a.wrapping_add(part(t, in_fn)));
            (1u8, members).hash(&mut h)
        }
        Type::Fn(f) => {
            (2u8, f.args.len(), f.vargs.is_some(), f.quantifiers.len()).hash(&mut h);
            for a in f.args.iter() {
                part(&a.typ, true).hash(&mut h)
            }
            if let Some(v) = &f.vargs {
                part(v, true).hash(&mut h)
            }
            (part(&f.rtype, true), part(&f.throws, true)).hash(&mut h)
        }
        Type::Primitive(p) => (3u8, p.bits()).hash(&mut h),
        Type::Ref(tr) if named => (4u8, &tr.scope, &tr.name).hash(&mut h),
        Type::Ref(_) => 4u8.hash(&mut h),
        Type::Variant(tag, _, _) => (5u8, tag).hash(&mut h),
        Type::Struct(fs) => {
            6u8.hash(&mut h);
            fs.iter().for_each(|(n, _, _)| n.hash(&mut h))
        }
        Type::Abstract { id, .. } => (7u8, id).hash(&mut h),
        Type::ByRef(m, _) => (8u8, m.tag()).hash(&mut h),
        t => (9u8, mem::discriminant(t)).hash(&mut h),
    }
    if !matches!(t, Type::Set(_) | Type::Fn(_)) {
        t.for_each_child(&mut |c| part(c, in_fn).hash(&mut h));
    }
    h.finish()
}

/// How [`Type::scope_refs`] copies the variables of a written type: each
/// cell once, so what was one variable stays one, or each name once, so
/// same-named variables are one.
pub(super) enum Copies<'a> {
    Cells(&'a mut AHashMap<usize, TVar>),
    /// The variable of each name, and the cells of the written type met
    /// so far.
    Names(&'a mut AHashMap<ArcStr, TVar>, LPooled<AHashSet<usize>>),
}

impl Copies<'_> {
    fn get(&self, tv: &TVar) -> Option<TVar> {
        match self {
            Copies::Cells(m) => m.get(&tv.cell_addr()).cloned(),
            Copies::Names(m, _) => m.get(&tv.name).cloned(),
        }
    }

    fn insert(&mut self, tv: &TVar, copy: TVar) {
        match self {
            Copies::Cells(m) => {
                m.insert(tv.cell_addr(), copy);
            }
            Copies::Names(m, _) => {
                m.insert(tv.name.clone(), copy);
            }
        }
    }

    /// `f` with the names `quantifiers` declares its own: none of them is
    /// a variable from outside while it runs.
    pub(super) fn within<T>(
        &mut self,
        quantifiers: &[ArcStr],
        f: impl FnOnce(&mut Self) -> T,
    ) -> T {
        let Copies::Names(m, _) = self else { return f(self) };
        let outer: SmallVec<[(ArcStr, Option<TVar>); 4]> =
            quantifiers.iter().map(|q| (q.clone(), m.remove(q))).collect();
        let r = f(self);
        let Copies::Names(m, _) = self else { unreachable!() };
        for (q, tv) in outer {
            m.remove(&q);
            if let Some(tv) = tv {
                m.insert(q, tv);
            }
        }
        r
    }
}

#[cfg(test)]
thread_local! {
    /// The nodes [`shape_hash`] has hashed on this thread.
    pub(super) static SHAPE_HASH_STEPS: std::cell::Cell<usize> =
        const { std::cell::Cell::new(0) };
    /// The nodes [`Type::param_key`] has keyed on this thread.
    pub(super) static KEY_STEPS: std::cell::Cell<usize> =
        const { std::cell::Cell::new(0) };
}

impl<H: IsoPoolable> Deref for RefHist<H> {
    type Target = H;

    fn deref(&self) -> &H {
        self.inner.as_deref().unwrap_or_else(|| self.empty.get_or_init(H::empty))
    }
}

impl<H: IsoPoolable> DerefMut for RefHist<H> {
    fn deref_mut(&mut self) -> &mut H {
        self.inner.get_or_insert_with(LPooled::take)
    }
}

impl<H: IsoPoolable> RefHist<H> {
    fn new() -> Self {
        RefHist {
            inner: None,
            empty: OnceCell::new(),
            ref_defs: Lazy::new(),
            ref_nodes: Lazy::new(),
            ref_apps: Lazy::new(),
            content_ids: Lazy::new(),
            shape_ids: Lazy::new(),
            fixed_hashes: Lazy::new(),
            next_id: 0,
        }
    }

    fn next(&mut self) -> usize {
        let id = self.next_id;
        self.next_id += 1;
        id
    }

    /// A stable id for a type: a Ref keys on its definition and params
    /// (the cell is filled first, so one ref has one id in a walk); a
    /// bound cell is its binding; an open cell keys on the cell, a
    /// primitive on its bits, anything else (a constructor application
    /// and a hole included) on its content. `None` only for an
    /// unresolvable name, which expands to nothing, so no walk recurses
    /// under its key.
    fn ref_id(&mut self, t: &Type, env: &Env) -> Option<usize> {
        let d = mem::discriminant(t);
        let k = match t {
            Type::Ref(tr) => {
                let r = tr.resolve_in(env)?;
                let key = r.def_key();
                let node = (key, (*tr.params).as_ptr().addr());
                if let Some((_, id)) = self.ref_nodes.get().and_then(|m| m.get(&node)) {
                    return Some(*id);
                }
                self.ref_defs.get_mut().entry(key).or_insert(r);
                let params = tr.params.iter().map(|p| self.param_id(p, env)).collect();
                let id = match self.ref_apps.get_mut().entry((key, params)) {
                    Entry::Occupied(e) => *e.get(),
                    Entry::Vacant(e) => {
                        let id = self.next_id;
                        self.next_id += 1;
                        *e.insert(id)
                    }
                };
                self.ref_nodes.get_mut().insert(node, (tr.params.clone(), id));
                return Some(id);
            }
            Type::TVar(tv) => match tv.binding() {
                Some(b) => return self.ref_id(&b, env),
                None => (d, tv.cell_addr(), 0),
            },
            Type::Primitive(p) => (d, p.bits() as usize, 0),
            Type::Abstract { id, params } => {
                (d, (**params).as_ptr().addr(), id.0 as usize)
            }
            Type::Any | Type::Bottom => (d, 0, 0),
            t => return Some(self.shape_id(t, env)),
        };
        if let Some((id, _)) = self.content_ids.get().and_then(|m| m.get(&k)) {
            return Some(*id);
        }
        let id = self.next();
        self.content_ids.get_mut().insert(k, (id, Held::of(t)));
        Some(id)
    }

    /// The id of a ref's parameter, equal for parameters `union_identical`
    /// holds identical: [`Self::ref_id`]'s, but an abstract type and an
    /// unresolvable name by their structure.
    fn param_id(&mut self, t: &Type, env: &Env) -> usize {
        ensure_sufficient(|| match t {
            Type::TVar(tv) if let Some(b) = tv.binding() => self.param_id(&b, env),
            Type::Abstract { .. } => self.shape_id(t, env),
            t => self.ref_id(t, env).unwrap_or_else(|| self.shape_id(t, env)),
        })
    }

    /// The id of `t` by its structure, open cells by their cell, names by
    /// the definition they mean in `env`.
    fn shape_id(&mut self, t: &Type, env: &Env) -> usize {
        let h = shape_hash(t, self.fixed_hashes.get_mut());
        let found = self.shape_ids.get().and_then(|m| m.get(&h)).and_then(|b| {
            b.iter()
                .find(|(s, _)| setops::union_identical_in(env, s, t))
                .map(|(_, id)| *id)
        });
        if let Some(id) = found {
            return id;
        }
        let id = self.next();
        self.shape_ids.get_mut().entry(h).or_default().push((t.clone(), id));
        id
    }
}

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
    Debug,
    Clone,
    Copy,
    PartialEq,
    Eq,
    PartialOrd,
    Ord,
    Hash,
    Serialize,
    Deserialize,
    Trace,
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

/// Lazy DAG memoization for structural hashing across shared `Type`/`GcSlice`/`TVar`
/// nodes, allocating nothing for small types (below `EAGER` steps) and staying linear on
/// shared DAGs.
pub(crate) struct HashMemo {
    steps: u32,
    types: Lazy<AHashMap<usize, u64>>,
    slices: Lazy<AHashMap<usize, u64>>,
}

impl HashMemo {
    const EAGER: u32 = 16;

    pub(crate) fn new() -> Self {
        Self { steps: 0, types: Lazy::new(), slices: Lazy::new() }
    }

    pub(crate) fn get_type(&mut self, addr: usize) -> Option<u64> {
        if self.steps < Self::EAGER {
            self.steps += 1;
            return None;
        }
        self.types.get().and_then(|m| m.get(&addr).copied())
    }

    pub(crate) fn insert_type(&mut self, addr: usize, h: u64) {
        if self.steps >= Self::EAGER {
            self.types.get_mut().insert(addr, h);
        }
    }

    pub(crate) fn hasher() -> ahash::AHasher {
        use std::hash::BuildHasher;
        ahash::RandomState::with_seeds(
            0x5157_9e37_79b9_7f4a,
            0x243f_6a88_85a3_08d3,
            0x1319_8a2e_0370_7344,
            0xa409_3822_299f_31d0,
        )
        .build_hasher()
    }

    fn gc_type<R: RefCmp>(&mut self, t: &Gc<Type>, rc: R) -> u64 {
        let addr = Gc::as_ptr(t).addr();
        if let Some(h) = self.get_type(addr) {
            return h;
        }
        let h = t.structural_hash(rc, self);
        self.insert_type(addr, h);
        h
    }

    pub(crate) fn slice_hash<R: RefCmp>(&mut self, ts: &GcSlice<Type>, rc: R) -> u64 {
        if ts.is_empty() {
            let mut h = Self::hasher();
            0usize.hash(&mut h);
            return h.finish();
        }
        let addr = (**ts).as_ptr().addr();
        if self.steps < Self::EAGER {
            self.steps += 1;
        } else if let Some(&h) = self.slices.get().and_then(|m| m.get(&addr)) {
            return h;
        }
        let mut h = Self::hasher();
        ts.len().hash(&mut h);
        for t in ts.iter() {
            t.structural_hash(rc, self).hash(&mut h);
        }
        let out = h.finish();
        if self.steps >= Self::EAGER {
            self.slices.get_mut().insert(addr, out);
        }
        out
    }
}

/// Lazy DAG memoization for `eq_with` and `cmp_with`, allocating nothing for
/// small types (below `EAGER` steps) and staying linear on shared DAGs.
pub(crate) struct CmpMemo {
    steps: u32,
    seen: Option<LPooled<AHashSet<(usize, usize)>>>,
}

impl CmpMemo {
    const EAGER: u32 = 32;

    pub(crate) fn new() -> Self {
        Self { steps: 0, seen: None }
    }

    pub(crate) fn hit(&mut self, a: usize, b: usize) -> bool {
        if self.steps < Self::EAGER {
            self.steps += 1;
            return false;
        }
        self.seen.as_ref().is_some_and(|s| s.contains(&(a, b)))
    }

    pub(crate) fn mark(&mut self, a: usize, b: usize) {
        if self.steps >= Self::EAGER {
            self.seen.get_or_insert_with(LPooled::take).insert((a, b));
        }
    }
}

/// How [`TypeRef`]s compare and hash during `Type`/`FnType`/`TVar` operations.
pub(crate) trait RefCmp: Copy {
    fn ref_eq(self, a: &TypeRef, b: &TypeRef, memo: &mut CmpMemo) -> bool;
    fn ref_cmp(self, a: &TypeRef, b: &TypeRef, memo: &mut CmpMemo) -> Ordering;
    fn ref_hash_memo(self, r: &TypeRef, memo: &mut HashMemo) -> u64;
}

#[derive(Clone, Copy)]
pub(crate) struct LexicalRef;

impl RefCmp for LexicalRef {
    fn ref_eq(self, a: &TypeRef, b: &TypeRef, memo: &mut CmpMemo) -> bool {
        a.scope == b.scope
            && a.name == b.name
            && Type::slice_eq_with_memo(&a.params, &b.params, self, memo)
    }

    fn ref_cmp(self, a: &TypeRef, b: &TypeRef, memo: &mut CmpMemo) -> Ordering {
        a.scope
            .cmp(&b.scope)
            .then_with(|| a.name.cmp(&b.name))
            .then_with(|| Type::slice_cmp_with_memo(&a.params, &b.params, self, memo))
    }

    fn ref_hash_memo(self, r: &TypeRef, memo: &mut HashMemo) -> u64 {
        let mut h = HashMemo::hasher();
        r.scope.hash(&mut h);
        r.name.hash(&mut h);
        memo.slice_hash(&r.params, self).hash(&mut h);
        h.finish()
    }
}

#[derive(Clone, Copy)]
pub(crate) struct FilledRef;

impl RefCmp for FilledRef {
    fn ref_eq(self, a: &TypeRef, b: &TypeRef, memo: &mut CmpMemo) -> bool {
        let same_target = match (a.target(), b.target()) {
            (RefTarget::Def(d0), RefTarget::Def(d1)) => d0 == d1,
            (RefTarget::Trait(t0), RefTarget::Trait(t1)) => t0 == t1,
            (RefTarget::Open, RefTarget::Open) => a.scope == b.scope && a.name == b.name,
            _ => false,
        };
        same_target && Type::slice_eq_with_memo(&a.params, &b.params, self, memo)
    }

    fn ref_cmp(self, a: &TypeRef, b: &TypeRef, memo: &mut CmpMemo) -> Ordering {
        let ta = a.target();
        let tb = b.target();
        ta.cmp(&tb)
            .then_with(|| match (ta, tb) {
                (RefTarget::Open, RefTarget::Open) => {
                    a.scope.cmp(&b.scope).then_with(|| a.name.cmp(&b.name))
                }
                _ => Ordering::Equal,
            })
            .then_with(|| Type::slice_cmp_with_memo(&a.params, &b.params, self, memo))
    }

    fn ref_hash_memo(self, r: &TypeRef, memo: &mut HashMemo) -> u64 {
        let mut h = HashMemo::hasher();
        let t = r.target();
        t.hash(&mut h);
        if matches!(t, RefTarget::Open) {
            r.scope.hash(&mut h);
            r.name.hash(&mut h);
        }
        memo.slice_hash(&r.params, self).hash(&mut h);
        h.finish()
    }
}

#[derive(Clone, Copy)]
pub(crate) struct PeekRef<'a>(pub(crate) &'a Env);

impl RefCmp for PeekRef<'_> {
    fn ref_eq(self, a: &TypeRef, b: &TypeRef, memo: &mut CmpMemo) -> bool {
        let same_target =
            match (a.peek_target_id(Some(self.0)), b.peek_target_id(Some(self.0))) {
                (RefTarget::Def(d0), RefTarget::Def(d1)) => d0 == d1,
                (RefTarget::Trait(t0), RefTarget::Trait(t1)) => t0 == t1,
                (RefTarget::Open, RefTarget::Open) => {
                    a.scope == b.scope && a.name == b.name
                }
                _ => false,
            };
        same_target && Type::slice_eq_with_memo(&a.params, &b.params, self, memo)
    }

    fn ref_cmp(self, a: &TypeRef, b: &TypeRef, memo: &mut CmpMemo) -> Ordering {
        let ta = a.peek_target_id(Some(self.0));
        let tb = b.peek_target_id(Some(self.0));
        ta.cmp(&tb)
            .then_with(|| match (ta, tb) {
                (RefTarget::Open, RefTarget::Open) => {
                    a.scope.cmp(&b.scope).then_with(|| a.name.cmp(&b.name))
                }
                _ => Ordering::Equal,
            })
            .then_with(|| Type::slice_cmp_with_memo(&a.params, &b.params, self, memo))
    }

    fn ref_hash_memo(self, r: &TypeRef, memo: &mut HashMemo) -> u64 {
        let mut h = HashMemo::hasher();
        let t = r.peek_target_id(Some(self.0));
        t.hash(&mut h);
        if matches!(t, RefTarget::Open) {
            r.scope.hash(&mut h);
            r.name.hash(&mut h);
        }
        memo.slice_hash(&r.params, self).hash(&mut h);
        h.finish()
    }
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
    params: Arc<[(TVar, Option<Type>)]>,
    typ: Type,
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
        go(&self.typ, &formal.name, false, &mut n);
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
        let guarded = go(&self.typ, &formal.name, false, memo);
        memo.insert(key, guarded);
        guarded
    }

    pub(crate) fn new(
        canonical_scope: ModPath,
        pos: SourcePosition,
        ori: Arc<Origin>,
        params: Arc<[(TVar, Option<Type>)]>,
        typ: Type,
    ) -> Self {
        Self::with_id(TypeDefId::new(), canonical_scope, pos, ori, params, typ)
    }

    pub(crate) fn with_id(
        id: TypeDefId,
        canonical_scope: ModPath,
        pos: SourcePosition,
        ori: Arc<Origin>,
        params: Arc<[(TVar, Option<Type>)]>,
        typ: Type,
    ) -> Self {
        Self {
            id,
            canonical_scope,
            pos,
            ori,
            params,
            typ,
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

    pub(crate) fn params(&self) -> &Arc<[(TVar, Option<Type>)]> {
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
        for ((tv, _), arg) in self.params.iter().zip(args.iter()) {
            known.insert(tv.name.clone(), arg.clone());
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
#[derive(Debug, Clone, Default)]
pub enum Resolution {
    #[default]
    Open,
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
#[derive(Debug, Clone, Trace)]
pub struct TypeRef {
    #[trace(ignore)]
    pub scope: ModPath,
    #[trace(ignore)]
    pub name: ModPath,
    pub params: GcSlice<Type>,
    #[trace(ignore)]
    pub pos: Option<SourcePosition>,
    #[trace(ignore)]
    pub ori: Option<Arc<Origin>>,
    #[trace(ignore)]
    pub(in crate::typ) resolved: Arc<Mutex<Resolution>>,
}

impl TypeRef {
    /// This reference with no parameters: a trait as a bound names no
    /// element, which a parameter typed by it (`c: Collection<string>`)
    /// writes beside it.
    pub fn unapplied(&self) -> TypeRef {
        TypeRef { params: GcSlice::from_iter([]), ..self.clone() }
    }
}

/// A type reference as a path walk keys it: its definition and the
/// parameters it is applied to, so `Id<i64>` and `Id<&i64>` are two.
pub(crate) type RefKey = (TypeDefId, GcSlice<Type>);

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
    Ok(ResolvedRef {
        id,
        canonical_scope: PackTrait::decode(buf)?,
        pos: image::pos_decode(buf)?,
        ori: image::origin_decode(buf)?,
        params: PackTrait::decode(buf)?,
        typ: PackTrait::decode(buf)?,
        regular: OnceLock::new(),
        meets: OnceLock::new(),
    })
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
        params: GcSlice<Type>,
        pos: Option<SourcePosition>,
        ori: Option<Arc<Origin>>,
    ) -> Self {
        Self { scope, name, params, pos, ori, resolved: Arc::default() }
    }

    /// A `TypeRef` with no source-position info.
    pub fn synthetic(scope: ModPath, name: ModPath, params: GcSlice<Type>) -> Self {
        Self::new(scope, name, params, None, None)
    }

    /// This ref with different `params`, sharing the resolution cell.
    #[doc(hidden)]
    pub fn with_params(&self, params: GcSlice<Type>) -> Self {
        Self { params, ..self.clone() }
    }

    /// This ref re-scoped, with a new resolution cell pre-filled from
    /// this ref's cell when that is resolved (a filled cell is the
    /// name's final target; a new scope may not even reach it). An
    /// unfilled cell stays fresh.
    pub(crate) fn with_scope(&self, scope: ModPath, params: GcSlice<Type>) -> Self {
        Self {
            scope,
            name: self.name.clone(),
            params,
            pos: self.pos,
            ori: self.ori.clone(),
            resolved: Arc::new(Mutex::new(self.resolved.lock().clone())),
        }
    }

    /// Expand this ref through its filled cell, env-free, substituting
    /// params as `lookup_ref` would. `None` when the cell is empty or
    /// the arity mismatches. No constraint checks.
    pub fn expand_cell(&self) -> Option<Type> {
        let r = self.resolved()?;
        Some(r.typ.replace_tvars(&*r.bindings(&self.params)?))
    }

    /// Read the cell's state without consulting any [`Env`].
    pub(crate) fn cell_state(&self) -> CellState {
        match &*self.resolved.lock() {
            Resolution::Open => CellState::Open,
            Resolution::Def(id, w) => match w.upgrade() {
                Some(d) => CellState::Def(d),
                None => CellState::Dead(*id),
            },
            Resolution::Trait(id) => CellState::Trait(*id),
        }
    }

    /// The resolved target identity stored in the cell, without upgrading any `Weak`.
    #[doc(hidden)]
    pub fn target(&self) -> RefTarget {
        match &*self.resolved.lock() {
            Resolution::Open => RefTarget::Open,
            Resolution::Def(id, _) => RefTarget::Def(*id),
            Resolution::Trait(id) => RefTarget::Trait(*id),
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
        let mut cell = self.resolved.lock();
        match &*cell {
            Resolution::Open => {
                *cell = Resolution::Trait(id);
                Some(id)
            }
            Resolution::Trait(id) => Some(*id),
            Resolution::Def(..) => None,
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
        for ((_, bound), arg) in def.params.iter().zip(self.params.iter()) {
            let Some(bound) = bound else { continue };
            let bound = bound.replace_tvars(&known);
            match arg.open_cell(env) {
                Some(tv) => {
                    if commit {
                        tv.add_body_bound(env, bound)?
                    }
                }
                None if commit => {
                    for tv in bound.open_members(env, arg) {
                        tv.add_body_bound(env, bound.clone())?
                    }
                    match bound.check_contains(env, arg) {
                        Err(e) if unseen(&e) => (),
                        held => held?,
                    }
                }
                None => match bound.decided_holds(env, arg) {
                    Ok(true) => (),
                    Ok(false) => return Ok(false),
                    Err(e) if unseen(&e) => (),
                    Err(e) => return Err(e),
                },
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
        let mut cell = self.resolved.lock();
        if let Resolution::Open = &*cell {
            *cell = Resolution::Def(def.def_key(), sync::Arc::downgrade(def))
        }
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

    pub(crate) fn is_open(&self) -> bool {
        matches!(&*self.resolved.lock(), Resolution::Open)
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
        // XCR gemini for gemini: [bug/critical]
        // `TypeRef::check_application` unconditionally calls
        // `TVar::add_cell_constraint` when a type argument resolves to
        // an open cell, mutating enclosing rigid declared variables
        // during `defer_written_names` (e.g. `let _: Array<AsInt<'a>> =
        // []` silently narrows a `fn(x: 'a) -> i64` body mid-stream)
        // and mutating already-closed scheme variables when
        // `check_pending_names` runs at block end. This violates exact
        // written signatures, allows cyclic declared bounds bypassing
        // `check_bounds_acyclic`, and causes check-vs-build divergence
        // (`ELAB-AUDIT`) when a deferred typedef tightens a closed
        // trait impl parameter after `bounds::fits` and call sites
        // already checked. Do not mutate rigid or already-closed cells
        // in `TypeRef::check_application` (verify existing bounds
        // already imply `bound`, or refuse with `undeclared_bound`),
        // check added bounds for cycles, and guard
        // `TVar::add_body_bound` against mutating cells where
        // `TVar::is_rigid()` is true even outside `Declaring`. probe:
        // design/review-2026-12-12/repro/t-typ-mod-check-application-mutates-closed-tvar.gx
        // (t-typ-mod-01)
        // 2026-12-13 gemini: Guarded add_body_bound against rigid/closed cells, ran
        // check_application in rewrite_declared_args before generalize, and added cycle
        // checks; pinned in
        // lang::cr_types::check_application_refuses_mutating_closed_scheme_var
        let add_bound = |tv: &TVar, bound: &Type| -> Result<()> {
            if matches!(bound, Type::TVar(u) if u.same_cell(tv)) {
                return Ok(());
            }
            match tvar::cycle_toward(&tv.cell(), bound, tvar::Toward::Above) {
                Some(tvar::Cycle::Constructor) => {
                    return Err(contains::InfiniteType.into());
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
        for ((_, bound), arg) in def.params.iter().zip(self.params.iter()) {
            let Some(bound) = bound else { continue };
            let bound = bound.replace_tvars(&known);
            match arg.open_cell(env) {
                Some(tv) => add_bound(&tv, &bound)?,
                None => {
                    for tv in bound.open_members(env, arg) {
                        add_bound(&tv, &bound)?;
                    }
                    if !arg.has_unbound() && !bound.has_unbound() {
                        bound.check_contains(env, arg)?
                    }
                }
            }
        }
        Ok(())
    }

    /// The filled cell's definition, else the name's in its scope now;
    /// fills nothing.
    pub(crate) fn resolve_peek(&self, env: &Env) -> Option<sync::Arc<ResolvedRef>> {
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
        let mut cell = self.resolved.lock();
        match &*cell {
            Resolution::Def(_, w) => w.upgrade().or_else(dead),
            Resolution::Trait(_) => None,
            Resolution::Open => {
                *cell = Resolution::Def(r.def_key(), sync::Arc::downgrade(&r));
                Some(r)
            }
        }
    }

    /// Refuse this name, a type or a trait, unless `env` resolves it,
    /// whatever its cell holds; an empty cell is filled from `env`.
    pub fn resolve_only_in(&self, env: &Env) -> Result<()> {
        use crate::env::TypeName;
        let Some(hit) = env.resolve_type_name(&self.scope, &self.name)? else {
            return Err(UnresolvableRef::error(self, env));
        };
        let mut cell = self.resolved.lock();
        if let Resolution::Open = &*cell {
            *cell = match hit {
                TypeName::Def(d) => {
                    Resolution::Def(d.def_key(), sync::Arc::downgrade(&d))
                }
                TypeName::Trait(id) => Resolution::Trait(id),
            }
        }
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
        let mut fixed: LPooled<FixedHashes> = LPooled::take();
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
            params: GcSlice::from(Vec::<Type>::new()),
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
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash, Trace)]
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
    /// The conjunct `'a: JsonData`: every union in whatever binds the cell
    /// tells its members apart by a tag ([`Type::text_refusal`]), so what
    /// `json::read` reads is what was written; an open cell holds.
    JsonData,
    /// `JsonData` for TOML.
    TomlData,
}

/// Type depth is not bounded by source nesting (`let x1 = [x0]; let x2
/// = [x1]; ..` builds a type as deep as the program is long), so every
/// recursive walk, `Eq`, `Ord`, `Hash` and `Debug` included, runs under
/// [`ensure_sufficient`].
#[derive(Clone, Trace)]
pub enum Type {
    Bottom,
    Any,
    #[trace(ignore)]
    Primitive(BitFlags<Typ>),
    /// Boxed: inline, a ref (two paths, params, position, origin and
    /// cell) would make every type half again as large.
    Ref(Gc<TypeRef>),
    Fn(Gc<FnType>),
    Set(GcSlice<Type>),
    TVar(TVar),
    Error(Gc<Type>),
    Array(Gc<Type>),
    /// The native linked list. The runtime rep is private to
    /// `node::list`.
    List(Gc<Type>),
    ByRef(Mutability, Gc<Type>),
    Tuple(GcSlice<Type>),
    Struct(GcSlice<(ArcStr, Type, WrittenAt)>),
    Variant(ArcStr, GcSlice<Type>, WrittenAt),
    Map(Gc<MapType>),
    Abstract {
        id: AbstractId,
        params: GcSlice<Type>,
    },
    /// A type constructor applied to one argument (`self<'a>`,
    /// `'c<i64>`). The constructor is a type variable that binds to a
    /// type with a [`Type::Hole`] in its last parameter; once bound the
    /// application is its filled type ([`Type::app`]).
    App(Gc<Type>, Gc<Type>),
    /// The hole in a type constructor, written `'_` (`impl Collection
    /// for Array<'_>`). Legal nowhere else.
    Hole,
    /// A conjunct a cell's constraints may hold ([`Bound`]). Legal only as
    /// a constraint.
    Bound(Bound),
}

#[cfg(target_pointer_width = "64")]
const _: () = assert!(size_of::<Type>() <= 32);

/// A map type's key and value types, in one allocation so a map many
/// paths share is one node ([`node_addr`]).
#[derive(Debug, Trace)]
pub struct MapType {
    pub key: Type,
    pub value: Type,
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
            Self::Bound(Bound::Discernible) => f.write_str("Discernible"),
            Self::Bound(Bound::Ordered) => f.write_str("Ordered"),
            Self::Bound(Bound::JsonData) => f.write_str("JsonData"),
            Self::Bound(Bound::TomlData) => f.write_str("TomlData"),
            Self::Primitive(p) => f.debug_tuple("Primitive").field(p).finish(),
            Self::Ref(r) => f.debug_tuple("Ref").field(r).finish(),
            Self::Fn(t) => f.debug_tuple("Fn").field(t).finish(),
            Self::Set(ts) => f.debug_tuple("Set").field(ts).finish(),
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
    Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash, netidx_derive::Pack, Trace,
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
}

pub(super) fn key_text(s: &str, out: &mut Vec<u8>) {
    encode_varint(s.len() as u64, out);
    out.put_slice(s.as_bytes());
}

fn key_list(ts: &GcSlice<Type>, out: &mut Vec<u8>) {
    let keep = || KeyedNode::Types(ts.clone());
    image::shared_key(<[Type]>::as_ptr(ts) as usize, keep, out, |out| {
        encode_varint(ts.len() as u64, out);
        for t in ts.iter() {
            t.content_key(out);
        }
    })
}

fn key_map(m: &Gc<MapType>, out: &mut Vec<u8>) {
    let keep = || KeyedNode::Map(m.clone());
    image::shared_key(Gc::as_ptr(m) as usize, keep, out, |out| {
        m.key.content_key(out);
        m.value.content_key(out)
    })
}

fn key_one(t: &Gc<Type>, out: &mut Vec<u8>) {
    let keep = || KeyedNode::Type(t.clone());
    image::shared_key(Gc::as_ptr(t) as usize, keep, out, |out| t.content_key(out))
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
            Type::Bound(Bound::Discernible) => out.put_u8(tag::DISCERNIBLE),
            Type::Bound(Bound::Ordered) => out.put_u8(tag::ORDERED),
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
                image::shared_key(Gc::as_ptr(f) as usize, keep, out, |out| {
                    f.content_key(out)
                });
            }
            Type::TVar(tv) => {
                out.put_u8(tag::TVAR);
                out.put_u64_le(tv.wrapper_addr() as u64);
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
            Type::Bound(Bound::Discernible) => Ok(buf.put_u8(tag::DISCERNIBLE)),
            Type::Bound(Bound::Ordered) => Ok(buf.put_u8(tag::ORDERED)),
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
            tag::DISCERNIBLE => Type::Bound(Bound::Discernible),
            tag::ORDERED => Type::Bound(Bound::Ordered),
            tag::JSON_DATA => Type::Bound(Bound::JsonData),
            tag::TOML_DATA => Type::Bound(Bound::TomlData),
            tag::PRIMITIVE => Type::Primitive(PackTrait::decode(buf)?),
            tag::REF => Type::Ref(PackTrait::decode(buf)?),
            tag::FN => Type::Fn(PackTrait::decode(buf)?),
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
/// copy-on-write walks share aggressively). Exhaustive on `self` so a
/// new variant fails to compile.
impl PartialEq for Type {
    fn eq(&self, other: &Self) -> bool {
        self.eq_with(other, LexicalRef)
    }
}

impl Eq for Type {}

impl Type {
    pub(crate) fn eq_with<R: RefCmp>(&self, other: &Self, rc: R) -> bool {
        self.eq_with_memo(other, rc, &mut CmpMemo::new())
    }

    pub(crate) fn eq_with_memo<R: RefCmp>(
        &self,
        other: &Self,
        rc: R,
        memo: &mut CmpMemo,
    ) -> bool {
        match (self, other) {
            (Type::Bottom, _) => matches!(other, Type::Bottom),
            (Type::Any, _) => matches!(other, Type::Any),
            (Type::Hole, _) => matches!(other, Type::Hole),
            (Type::Bound(Bound::Concrete), _) => {
                matches!(other, Type::Bound(Bound::Concrete))
            }
            (Type::Bound(Bound::Data), _) => matches!(other, Type::Bound(Bound::Data)),
            (Type::Bound(Bound::Function), _) => {
                matches!(other, Type::Bound(Bound::Function))
            }
            (Type::Bound(Bound::Singleton), _) => {
                matches!(other, Type::Bound(Bound::Singleton))
            }
            (Type::Bound(Bound::OneNumber), _) => {
                matches!(other, Type::Bound(Bound::OneNumber))
            }
            (Type::Bound(Bound::NoError), _) => {
                matches!(other, Type::Bound(Bound::NoError))
            }
            (Type::Bound(Bound::Discernible), _) => {
                matches!(other, Type::Bound(Bound::Discernible))
            }
            (Type::Bound(Bound::Ordered), _) => {
                matches!(other, Type::Bound(Bound::Ordered))
            }
            (Type::Bound(Bound::JsonData), _) => {
                matches!(other, Type::Bound(Bound::JsonData))
            }
            (Type::Bound(Bound::TomlData), _) => {
                matches!(other, Type::Bound(Bound::TomlData))
            }
            (Type::Primitive(a), _) => matches!(other, Type::Primitive(b) if a == b),
            _ => ensure_sufficient(|| self.eq_composite_with(other, rc, memo)),
        }
    }

    pub(crate) fn slice_eq_with<R: RefCmp>(
        a: &GcSlice<Type>,
        b: &GcSlice<Type>,
        rc: R,
    ) -> bool {
        Self::slice_eq_with_memo(a, b, rc, &mut CmpMemo::new())
    }

    pub(crate) fn slice_eq_with_memo<R: RefCmp>(
        a: &GcSlice<Type>,
        b: &GcSlice<Type>,
        rc: R,
        memo: &mut CmpMemo,
    ) -> bool {
        if GcSlice::ptr_eq(a, b) {
            return true;
        }
        if a.len() != b.len() {
            return false;
        }
        if a.is_empty() {
            return true;
        }
        let (pa, pb) = ((**a).as_ptr().addr(), (**b).as_ptr().addr());
        if memo.hit(pa, pb) {
            return true;
        }
        let eq = a.iter().zip(b.iter()).all(|(x, y)| x.eq_with_memo(y, rc, memo));
        if eq {
            memo.mark(pa, pb);
        }
        eq
    }

    pub(crate) fn slice_cmp_with<R: RefCmp>(
        a: &GcSlice<Type>,
        b: &GcSlice<Type>,
        rc: R,
    ) -> Ordering {
        Self::slice_cmp_with_memo(a, b, rc, &mut CmpMemo::new())
    }

    pub(crate) fn slice_cmp_with_memo<R: RefCmp>(
        a: &GcSlice<Type>,
        b: &GcSlice<Type>,
        rc: R,
        memo: &mut CmpMemo,
    ) -> Ordering {
        if GcSlice::ptr_eq(a, b) {
            return Ordering::Equal;
        }
        let same_len_nonempty = !a.is_empty() && a.len() == b.len();
        let (pa, pb) = if same_len_nonempty {
            ((**a).as_ptr().addr(), (**b).as_ptr().addr())
        } else {
            (0, 0)
        };
        if same_len_nonempty && memo.hit(pa, pb) {
            return Ordering::Equal;
        }
        for (x, y) in a.iter().zip(b.iter()) {
            let ord = x.cmp_with_memo(y, rc, memo);
            if ord != Ordering::Equal {
                return ord;
            }
        }
        let ord = a.len().cmp(&b.len());
        if same_len_nonempty && ord == Ordering::Equal {
            memo.mark(pa, pb);
        }
        ord
    }

    pub(crate) fn slice_hash_with<H: Hasher, R: RefCmp>(
        ts: &GcSlice<Type>,
        state: &mut H,
        rc: R,
    ) {
        let mut memo = HashMemo::new();
        memo.slice_hash(ts, rc).hash(state);
    }

    fn eq_composite_with<R: RefCmp>(
        &self,
        other: &Self,
        rc: R,
        memo: &mut CmpMemo,
    ) -> bool {
        let mut one_eq = |a: &Gc<Type>, b: &Gc<Type>| {
            if Gc::ptr_eq(a, b) {
                return true;
            }
            let (pa, pb) = (Gc::as_ptr(a).addr(), Gc::as_ptr(b).addr());
            if memo.hit(pa, pb) {
                return true;
            }
            let eq = a.eq_with_memo(b, rc, memo);
            if eq {
                memo.mark(pa, pb);
            }
            eq
        };
        match self {
            Type::Bottom => matches!(other, Type::Bottom),
            Type::Any => matches!(other, Type::Any),
            Type::Hole => matches!(other, Type::Hole),
            Type::Bound(Bound::Concrete) => matches!(other, Type::Bound(Bound::Concrete)),
            Type::Bound(Bound::Data) => matches!(other, Type::Bound(Bound::Data)),
            Type::Bound(Bound::Function) => matches!(other, Type::Bound(Bound::Function)),
            Type::Bound(Bound::Singleton) => {
                matches!(other, Type::Bound(Bound::Singleton))
            }
            Type::Bound(Bound::OneNumber) => {
                matches!(other, Type::Bound(Bound::OneNumber))
            }
            Type::Bound(Bound::NoError) => matches!(other, Type::Bound(Bound::NoError)),
            Type::Bound(Bound::Discernible) => {
                matches!(other, Type::Bound(Bound::Discernible))
            }
            Type::Bound(Bound::Ordered) => matches!(other, Type::Bound(Bound::Ordered)),
            Type::Bound(Bound::JsonData) => matches!(other, Type::Bound(Bound::JsonData)),
            Type::Bound(Bound::TomlData) => matches!(other, Type::Bound(Bound::TomlData)),
            Type::Primitive(a) => matches!(other, Type::Primitive(b) if a == b),
            Type::Ref(a) => match other {
                Type::Ref(b) => {
                    if Gc::ptr_eq(a, b) {
                        return true;
                    }
                    let (pa, pb) = (Gc::as_ptr(a).addr(), Gc::as_ptr(b).addr());
                    if memo.hit(pa, pb) {
                        return true;
                    }
                    let eq = rc.ref_eq(a, b, memo);
                    if eq {
                        memo.mark(pa, pb);
                    }
                    eq
                }
                _ => false,
            },
            Type::Fn(a) => match other {
                Type::Fn(b) => {
                    if Gc::ptr_eq(a, b) {
                        return true;
                    }
                    let (pa, pb) = (Gc::as_ptr(a).addr(), Gc::as_ptr(b).addr());
                    if memo.hit(pa, pb) {
                        return true;
                    }
                    let eq = a.eq_with_memo(b, rc, memo);
                    if eq {
                        memo.mark(pa, pb);
                    }
                    eq
                }
                _ => false,
            },
            Type::Set(a) => {
                matches!(other, Type::Set(b) if Self::slice_eq_with_memo(a, b, rc, memo))
            }
            Type::TVar(a) => {
                matches!(other, Type::TVar(b) if a.eq_with_memo(b, rc, memo))
            }
            Type::Error(a) => matches!(other, Type::Error(b) if one_eq(a, b)),
            Type::Array(a) => matches!(other, Type::Array(b) if one_eq(a, b)),
            Type::List(a) => matches!(other, Type::List(b) if one_eq(a, b)),
            Type::ByRef(m, a) => {
                matches!(other, Type::ByRef(n, b) if m == n && one_eq(a, b))
            }
            Type::Tuple(a) => {
                matches!(other, Type::Tuple(b) if Self::slice_eq_with_memo(a, b, rc, memo))
            }
            Type::Struct(a) => match other {
                Type::Struct(b) => {
                    if GcSlice::ptr_eq(a, b) {
                        return true;
                    }
                    if a.len() != b.len() {
                        return false;
                    }
                    if a.is_empty() {
                        return true;
                    }
                    let (pa, pb) = ((**a).as_ptr().addr(), (**b).as_ptr().addr());
                    if memo.hit(pa, pb) {
                        return true;
                    }
                    let eq =
                        a.iter().zip(b.iter()).all(|((n0, t0, w0), (n1, t1, w1))| {
                            n0 == n1 && t0.eq_with_memo(t1, rc, memo) && w0 == w1
                        });
                    if eq {
                        memo.mark(pa, pb);
                    }
                    eq
                }
                _ => false,
            },
            Type::Variant(t0, a, _) => {
                matches!(other, Type::Variant(t1, b, _) if t0 == t1 && Self::slice_eq_with_memo(a, b, rc, memo))
            }
            Type::Map(m0) => match other {
                Type::Map(m1) => {
                    if Gc::ptr_eq(m0, m1) {
                        return true;
                    }
                    let (pa, pb) = (Gc::as_ptr(m0).addr(), Gc::as_ptr(m1).addr());
                    if memo.hit(pa, pb) {
                        return true;
                    }
                    let eq = m0.key.eq_with_memo(&m1.key, rc, memo)
                        && m0.value.eq_with_memo(&m1.value, rc, memo);
                    if eq {
                        memo.mark(pa, pb);
                    }
                    eq
                }
                _ => false,
            },
            Type::Abstract { id: i0, params: p0 } => matches!(
                other,
                Type::Abstract { id: i1, params: p1 } if i0 == i1 && Self::slice_eq_with_memo(p0, p1, rc, memo)
            ),
            Type::App(c0, a0) => matches!(
                other,
                Type::App(c1, a1) if one_eq(c0, c1) && one_eq(a0, a1)
            ),
        }
    }

    /// Definition-aware equality using filled `TypeRef` cells.
    #[doc(hidden)]
    pub fn eq_with_defs(&self, other: &Self) -> bool {
        self.eq_with(other, FilledRef)
    }

    /// Definition-aware equality peeking open `TypeRef` cells in `env` without mutating them.
    #[doc(hidden)]
    pub fn eq_with_defs_in(&self, other: &Self, env: &Env) -> bool {
        self.eq_with(other, PeekRef(env))
    }

    /// Definition-aware slice equality using filled `TypeRef` cells.
    #[doc(hidden)]
    pub fn slice_eq_with_defs(a: &GcSlice<Type>, b: &GcSlice<Type>) -> bool {
        Self::slice_eq_with(a, b, FilledRef)
    }

    /// Definition-aware slice equality peeking open cells in `env`.
    #[doc(hidden)]
    pub fn slice_eq_with_defs_in(
        a: &GcSlice<Type>,
        b: &GcSlice<Type>,
        env: &Env,
    ) -> bool {
        Self::slice_eq_with(a, b, PeekRef(env))
    }

    /// Definition-aware total ordering using filled `TypeRef` cells.
    #[doc(hidden)]
    pub fn cmp_with_defs(&self, other: &Self) -> Ordering {
        self.cmp_with(other, FilledRef)
    }

    /// Definition-aware hash using filled `TypeRef` cells.
    #[doc(hidden)]
    pub fn hash_with_defs<H: Hasher>(&self, state: &mut H) {
        self.hash_with(state, FilledRef)
    }

    /// The variant's position in declaration order (its image tag).
    fn rank(&self) -> u8 {
        match self {
            Type::Bottom => tag::BOTTOM,
            Type::Any => tag::ANY,
            Type::Primitive(_) => tag::PRIMITIVE,
            Type::Ref(_) => tag::REF,
            Type::Fn(_) => tag::FN,
            Type::Set(_) => tag::SET,
            Type::TVar(_) => tag::TVAR,
            Type::Error(_) => tag::ERROR,
            Type::Array(_) => tag::ARRAY,
            Type::List(_) => tag::LIST,
            Type::ByRef(m, _) => m.tag(),
            Type::Tuple(_) => tag::TUPLE,
            Type::Struct(_) => tag::STRUCT,
            Type::Variant(..) => tag::VARIANT,
            Type::Map { .. } => tag::MAP,
            Type::Abstract { .. } => tag::ABSTRACT,
            Type::App(..) => tag::APP,
            Type::Hole => tag::HOLE,
            Type::Bound(Bound::Concrete) => tag::CONCRETE,
            Type::Bound(Bound::Data) => tag::DATA,
            Type::Bound(Bound::Function) => tag::FUNCTION,
            Type::Bound(Bound::Singleton) => tag::SINGLETON,
            Type::Bound(Bound::OneNumber) => tag::ONE_NUMBER,
            Type::Bound(Bound::NoError) => tag::NO_ERROR,
            Type::Bound(Bound::Discernible) => tag::DISCERNIBLE,
            Type::Bound(Bound::Ordered) => tag::ORDERED,
            Type::Bound(Bound::JsonData) => tag::JSON_DATA,
            Type::Bound(Bound::TomlData) => tag::TOML_DATA,
        }
    }

    /// Two types of one variant, field by field in declaration order.
    fn cmp_fields_with<R: RefCmp>(
        &self,
        other: &Self,
        rc: R,
        memo: &mut CmpMemo,
    ) -> Ordering {
        let mut one_cmp = |a: &Gc<Type>, b: &Gc<Type>| {
            if Gc::ptr_eq(a, b) {
                return Ordering::Equal;
            }
            let (pa, pb) = (Gc::as_ptr(a).addr(), Gc::as_ptr(b).addr());
            if memo.hit(pa, pb) {
                return Ordering::Equal;
            }
            let ord = a.cmp_with_memo(b, rc, memo);
            if ord == Ordering::Equal {
                memo.mark(pa, pb);
            }
            ord
        };
        match (self, other) {
            (Type::Primitive(a), Type::Primitive(b)) => a.cmp(b),
            (Type::Ref(a), Type::Ref(b)) => {
                if Gc::ptr_eq(a, b) {
                    return Ordering::Equal;
                }
                let (pa, pb) = (Gc::as_ptr(a).addr(), Gc::as_ptr(b).addr());
                if memo.hit(pa, pb) {
                    return Ordering::Equal;
                }
                let ord = rc.ref_cmp(a, b, memo);
                if ord == Ordering::Equal {
                    memo.mark(pa, pb);
                }
                ord
            }
            (Type::Fn(a), Type::Fn(b)) => {
                if Gc::ptr_eq(a, b) {
                    return Ordering::Equal;
                }
                let (pa, pb) = (Gc::as_ptr(a).addr(), Gc::as_ptr(b).addr());
                if memo.hit(pa, pb) {
                    return Ordering::Equal;
                }
                let ord = a.cmp_with_memo(b, rc, memo);
                if ord == Ordering::Equal {
                    memo.mark(pa, pb);
                }
                ord
            }
            (Type::TVar(a), Type::TVar(b)) => a.cmp_with_memo(b, rc, memo),
            (Type::Set(a), Type::Set(b)) | (Type::Tuple(a), Type::Tuple(b)) => {
                Self::slice_cmp_with_memo(a, b, rc, memo)
            }
            (Type::Error(a), Type::Error(b))
            | (Type::Array(a), Type::Array(b))
            | (Type::List(a), Type::List(b))
            | (Type::ByRef(_, a), Type::ByRef(_, b)) => one_cmp(a, b),
            (Type::Struct(a), Type::Struct(b)) => {
                if GcSlice::ptr_eq(a, b) {
                    return Ordering::Equal;
                }
                let same_len_nonempty = !a.is_empty() && a.len() == b.len();
                let (pa, pb) = if same_len_nonempty {
                    ((**a).as_ptr().addr(), (**b).as_ptr().addr())
                } else {
                    (0, 0)
                };
                if same_len_nonempty && memo.hit(pa, pb) {
                    return Ordering::Equal;
                }
                for ((n0, t0, w0), (n1, t1, w1)) in a.iter().zip(b.iter()) {
                    let ord = n0
                        .cmp(n1)
                        .then_with(|| t0.cmp_with_memo(t1, rc, memo))
                        .then_with(|| w0.cmp(w1));
                    if ord != Ordering::Equal {
                        return ord;
                    }
                }
                let ord = a.len().cmp(&b.len());
                if same_len_nonempty && ord == Ordering::Equal {
                    memo.mark(pa, pb);
                }
                ord
            }
            (Type::Variant(t0, a, w0), Type::Variant(t1, b, w1)) => t0
                .cmp(t1)
                .then_with(|| Self::slice_cmp_with_memo(a, b, rc, memo))
                .then_with(|| w0.cmp(w1)),
            (Type::Map(m0), Type::Map(m1)) if Gc::ptr_eq(m0, m1) => Ordering::Equal,
            (Type::Map(m0), Type::Map(m1)) => {
                let (pa, pb) = (Gc::as_ptr(m0).addr(), Gc::as_ptr(m1).addr());
                if memo.hit(pa, pb) {
                    return Ordering::Equal;
                }
                let ord = m0
                    .key
                    .cmp_with_memo(&m1.key, rc, memo)
                    .then_with(|| m0.value.cmp_with_memo(&m1.value, rc, memo));
                if ord == Ordering::Equal {
                    memo.mark(pa, pb);
                }
                ord
            }
            (
                Type::Abstract { id: i0, params: p0 },
                Type::Abstract { id: i1, params: p1 },
            ) => i0.cmp(i1).then_with(|| Self::slice_cmp_with_memo(p0, p1, rc, memo)),
            (Type::App(c0, a0), Type::App(c1, a1)) => {
                one_cmp(c0, c1).then_with(|| one_cmp(a0, a1))
            }
            _ => Ordering::Equal,
        }
    }

    pub(crate) fn cmp_with<R: RefCmp>(&self, other: &Self, rc: R) -> Ordering {
        self.cmp_with_memo(other, rc, &mut CmpMemo::new())
    }

    pub(crate) fn cmp_with_memo<R: RefCmp>(
        &self,
        other: &Self,
        rc: R,
        memo: &mut CmpMemo,
    ) -> Ordering {
        self.rank().cmp(&other.rank()).then_with(|| match self {
            Type::Bottom
            | Type::Any
            | Type::Hole
            | Type::Bound(_)
            | Type::Primitive(_) => self.cmp_fields_with(other, rc, memo),
            _ => ensure_sufficient(|| self.cmp_fields_with(other, rc, memo)),
        })
    }

    pub(crate) fn structural_hash<R: RefCmp>(&self, rc: R, memo: &mut HashMemo) -> u64 {
        let mut h = HashMemo::hasher();
        self.rank().hash(&mut h);
        match self {
            Type::Bottom | Type::Any | Type::Hole | Type::Bound(_) => return h.finish(),
            Type::Primitive(p) => {
                p.hash(&mut h);
                return h.finish();
            }
            _ => (),
        }
        ensure_sufficient(|| match self {
            Type::Ref(r) => {
                let addr = Gc::as_ptr(r).addr();
                let rh = if let Some(cached) = memo.get_type(addr) {
                    cached
                } else {
                    let rh = rc.ref_hash_memo(r, memo);
                    memo.insert_type(addr, rh);
                    rh
                };
                rh.hash(&mut h);
            }
            Type::Fn(f) => {
                let addr = Gc::as_ptr(f).addr();
                let fh = if let Some(cached) = memo.get_type(addr) {
                    cached
                } else {
                    let fh = f.structural_hash(rc, memo);
                    memo.insert_type(addr, fh);
                    fh
                };
                fh.hash(&mut h);
            }
            Type::TVar(tv) => tv.structural_hash(rc, memo).hash(&mut h),
            Type::Set(ts) | Type::Tuple(ts) => memo.slice_hash(ts, rc).hash(&mut h),
            Type::Error(t) | Type::Array(t) | Type::List(t) | Type::ByRef(_, t) => {
                memo.gc_type(t, rc).hash(&mut h);
            }
            Type::Struct(fs) => {
                if fs.is_empty() {
                    0usize.hash(&mut h);
                } else {
                    let addr = (**fs).as_ptr().addr();
                    let sh = if let Some(cached) = memo.get_type(addr) {
                        cached
                    } else {
                        let mut inner = HashMemo::hasher();
                        fs.len().hash(&mut inner);
                        for (n, t, w) in fs.iter() {
                            n.hash(&mut inner);
                            t.structural_hash(rc, memo).hash(&mut inner);
                            w.hash(&mut inner);
                        }
                        let sh = inner.finish();
                        memo.insert_type(addr, sh);
                        sh
                    };
                    sh.hash(&mut h);
                }
            }
            Type::Variant(tag, ts, _) => {
                tag.hash(&mut h);
                memo.slice_hash(ts, rc).hash(&mut h);
            }
            Type::Map(m) => {
                let addr = Gc::as_ptr(m).addr();
                let mh = if let Some(cached) = memo.get_type(addr) {
                    cached
                } else {
                    let mut inner = HashMemo::hasher();
                    m.key.structural_hash(rc, memo).hash(&mut inner);
                    m.value.structural_hash(rc, memo).hash(&mut inner);
                    let mh = inner.finish();
                    memo.insert_type(addr, mh);
                    mh
                };
                mh.hash(&mut h);
            }
            Type::Abstract { id, params } => {
                id.hash(&mut h);
                memo.slice_hash(params, rc).hash(&mut h);
            }
            Type::App(c, a) => {
                memo.gc_type(c, rc).hash(&mut h);
                memo.gc_type(a, rc).hash(&mut h);
            }
            Type::Bottom
            | Type::Any
            | Type::Hole
            | Type::Bound(_)
            | Type::Primitive(_) => (),
        });
        h.finish()
    }

    pub(crate) fn hash_with<H: Hasher, R: RefCmp>(&self, state: &mut H, rc: R) {
        match self {
            Type::Bottom | Type::Any | Type::Hole | Type::Bound(_) => {
                self.rank().hash(state);
            }
            Type::Primitive(p) => {
                self.rank().hash(state);
                p.hash(state);
            }
            _ => {
                let mut memo = HashMemo::new();
                self.structural_hash(rc, &mut memo).hash(state);
            }
        }
    }

    /// Snapshot any open `TypeRef` cells into private cells (resolving in `env`
    /// if provided without mutating the original cells), returning `None` when
    /// every ref in the tree is already settled.
    pub(crate) fn detach_open_refs(&self, env: Option<&Env>) -> Option<Type> {
        let mut memo = DetachMemo::new();
        self.detach_open_refs_memo(env, &mut memo)
    }

    fn detach_open_refs_memo(
        &self,
        env: Option<&Env>,
        memo: &mut DetachMemo,
    ) -> Option<Type> {
        match self {
            Type::Bottom
            | Type::Any
            | Type::Primitive(_)
            | Type::Hole
            | Type::Bound(_) => None,
            Type::TVar(tv) => {
                let Some(b) = tv.binding() else { return None };
                let addr = tv.cell_addr();
                if let Some(cached) = memo.types.get(&addr) {
                    return cached.clone();
                }
                memo.types.insert(addr, Some(b.clone()));
                let detached =
                    ensure_sufficient(|| b.detach_open_refs_memo(env, memo).unwrap_or(b));
                let res = Some(detached);
                memo.types.insert(addr, res.clone());
                res
            }
            Type::Tuple(ts) => memo.detach_slice(ts, env).map(Type::Tuple),
            Type::Set(ts) => memo.detach_slice(ts, env).map(Type::Set),
            Type::Variant(tag, ts, at) => {
                memo.detach_slice(ts, env).map(|ts| Type::Variant(tag.clone(), ts, *at))
            }
            Type::Abstract { id, params } => memo
                .detach_slice(params, env)
                .map(|params| Type::Abstract { id: *id, params }),
            Type::App(..) => ensure_sufficient(|| {
                self.cow_children(&mut |c| c.detach_open_refs_memo(env, memo))
            }),
            Type::Ref(tr) => {
                let addr = Gc::as_ptr(tr).addr();
                if let Some(cached) = memo.types.get(&addr) {
                    return cached.clone();
                }
                let res = ensure_sufficient(|| {
                    let new_params = memo.detach_slice(&tr.params, env);
                    if tr.is_open() {
                        let res = match env.and_then(|e| tr.resolve_open(e)) {
                            Some(crate::env::TypeName::Def(d)) => {
                                Resolution::Def(d.def_key(), sync::Arc::downgrade(&d))
                            }
                            Some(crate::env::TypeName::Trait(id)) => {
                                Resolution::Trait(id)
                            }
                            None => Resolution::Open,
                        };
                        Some(Type::Ref(Gc::new(TypeRef {
                            scope: tr.scope.clone(),
                            name: tr.name.clone(),
                            params: new_params.unwrap_or_else(|| tr.params.clone()),
                            pos: tr.pos,
                            ori: tr.ori.clone(),
                            resolved: Arc::new(Mutex::new(res)),
                        })))
                    } else {
                        new_params
                            .map(|params| Type::Ref(Gc::new(tr.with_params(params))))
                    }
                });
                memo.types.insert(addr, res.clone());
                res
            }
            Type::Struct(_)
            | Type::Fn(_)
            | Type::Array(_)
            | Type::List(_)
            | Type::Error(_)
            | Type::ByRef(..)
            | Type::Map(_) => {
                let addr = node_addr(self).expect("heap-backed type has node_addr");
                if let Some(cached) = memo.types.get(&addr) {
                    return cached.clone();
                }
                let res = ensure_sufficient(|| {
                    self.cow_children(&mut |c| c.detach_open_refs_memo(env, memo))
                });
                memo.types.insert(addr, res.clone());
                res
            }
        }
    }
}

struct DetachMemo {
    types: LPooled<AHashMap<usize, Option<Type>>>,
    slices: LPooled<AHashMap<usize, Option<GcSlice<Type>>>>,
}

impl DetachMemo {
    fn new() -> Self {
        Self { types: LPooled::take(), slices: LPooled::take() }
    }

    fn detach_slice(
        &mut self,
        ts: &GcSlice<Type>,
        env: Option<&Env>,
    ) -> Option<GcSlice<Type>> {
        if ts.is_empty() {
            return None;
        }
        let addr = (**ts).as_ptr().addr();
        if let Some(cached) = self.slices.get(&addr) {
            return cached.clone();
        }
        let res = Type::cow_slice(ts, |t| t.detach_open_refs_memo(env, self));
        self.slices.insert(addr, res.clone());
        res
    }
}

impl PartialOrd for Type {
    fn partial_cmp(&self, other: &Self) -> Option<Ordering> {
        Some(self.cmp(other))
    }
}

impl Ord for Type {
    fn cmp(&self, other: &Self) -> Ordering {
        self.cmp_with(other, LexicalRef)
    }
}

// XCR gemini for gemini: [bug/high] `Hash` for `Type` and `TypeRef` hashes composite
// children and `TypeRef::params` recursively as trees with no DAG memoization, while
// `bounds::chain_status`, `bounds::members_of`, `select_chain_waits::check_top`, and
// similar walkers insert `deep()`-resolved `Type::Ref` DAGs directly into
// `AHashSet<Type>`. On a 28-step chain with `type P<'a, 'b> = ('a, 'b)` and
// `error(x_n)?`, `--check` blows up O(2^n) (~3s at n=28, quadrupling every +2 steps)
// while the plain-tuple equivalent stays flat (~0.13s). Key type-reference cycle sets
// by DAG-safe identifiers (`node_addr` / `RefKey` / memoized fingerprints) rather than
// `AHashSet<Type>`, or make `Type::hash` DAG-aware and audit `PartialEq`/`Ord` on
// shared DAGs. probe:
// design/review-2026-12-12/repro/t-typ-mod-type-hash-dag-exponential.sh (t-typ-mod-05)
// 2026-12-13 gemini: Added lazy HashMemo and CmpMemo DAG memoization to
// Type/TypeRef/FnType/TVar Eq/Ord/Hash; pinned in
// typ::tests::type_hash_eq_ord_and_named_defs_scale_linearly_on_shared_dags
impl Hash for Type {
    fn hash<H: Hasher>(&self, state: &mut H) {
        self.hash_with(state, LexicalRef)
    }
}

/// A [`Type`] keyed by resolved [`TypeDefId`]/[`TraitId`] identity, with open
/// [`TypeRef`] cells snapshotted into private cells so map/set keys are
/// permanently immutable.
#[derive(Debug, Clone)]
pub struct DefType(Type);

impl DefType {
    /// Resolve `TVar`s, snapshot open `TypeRef`s in `env` without mutating caller
    /// cells, and isolate any unresolved open cells.
    pub fn resolve(t: &Type, env: &Env) -> Self {
        let t = t.resolve_tvars();
        let t = t.detach_open_refs(Some(env)).unwrap_or(t);
        Self(t)
    }

    /// Wrap a type whose `TypeRef` cells are already settled, isolating any
    /// remaining open cells.
    pub fn from_filled(t: Type) -> Self {
        let t = t.detach_open_refs(None).unwrap_or(t);
        Self(t)
    }

    pub fn as_type(&self) -> &Type {
        &self.0
    }
}

impl std::ops::Deref for DefType {
    type Target = Type;
    fn deref(&self) -> &Self::Target {
        &self.0
    }
}

impl PartialEq for DefType {
    fn eq(&self, other: &Self) -> bool {
        self.0.eq_with(&other.0, FilledRef)
    }
}

impl Eq for DefType {}

impl PartialOrd for DefType {
    fn partial_cmp(&self, other: &Self) -> Option<Ordering> {
        Some(self.cmp(other))
    }
}

impl Ord for DefType {
    fn cmp(&self, other: &Self) -> Ordering {
        self.0.cmp_with(&other.0, FilledRef)
    }
}

impl Hash for DefType {
    fn hash<H: Hasher>(&self, state: &mut H) {
        self.0.hash_with(state, FilledRef)
    }
}

/// A [`FnType`] keyed by resolved [`TypeDefId`]/[`TraitId`] identity, with open
/// [`TypeRef`] cells snapshotted into private cells.
#[derive(Debug, Clone)]
pub struct DefFnType(FnType);

impl DefFnType {
    /// Resolve `TVar`s and snapshot open `TypeRef`s in `env` into private cells.
    pub fn resolve(ft: &FnType, env: &Env) -> Self {
        let ft = ft.resolve_tvars();
        let mut memo = DetachMemo::new();
        let ft =
            ft.cow_walk(|t| t.detach_open_refs_memo(Some(env), &mut memo)).unwrap_or(ft);
        Self(ft)
    }

    pub fn from_filled(ft: FnType) -> Self {
        let mut memo = DetachMemo::new();
        let ft = ft.cow_walk(|t| t.detach_open_refs_memo(None, &mut memo)).unwrap_or(ft);
        Self(ft)
    }

    pub fn as_fn(&self) -> &FnType {
        &self.0
    }
}

impl std::ops::Deref for DefFnType {
    type Target = FnType;
    fn deref(&self) -> &Self::Target {
        &self.0
    }
}

impl PartialEq for DefFnType {
    fn eq(&self, other: &Self) -> bool {
        self.0.eq_with(&other.0, FilledRef)
    }
}

impl Eq for DefFnType {}

impl PartialOrd for DefFnType {
    fn partial_cmp(&self, other: &Self) -> Option<Ordering> {
        Some(self.cmp(other))
    }
}

impl Ord for DefFnType {
    fn cmp(&self, other: &Self) -> Ordering {
        self.0.cmp_with(&other.0, FilledRef)
    }
}

impl Hash for DefFnType {
    fn hash<H: Hasher>(&self, state: &mut H) {
        self.0.hash_with(state, FilledRef)
    }
}

/// A `GcSlice<Type>` keyed by resolved [`TypeDefId`]/[`TraitId`] identity.
#[derive(Debug, Clone)]
pub struct DefSlice(GcSlice<Type>);

impl DefSlice {
    pub fn resolve(ts: &GcSlice<Type>, env: &Env) -> Self {
        let mut memo = DetachMemo::new();
        let ts = memo.detach_slice(ts, Some(env)).unwrap_or_else(|| ts.clone());
        Self(ts)
    }

    pub fn from_filled(ts: GcSlice<Type>) -> Self {
        let mut memo = DetachMemo::new();
        let ts = memo.detach_slice(&ts, None).unwrap_or(ts);
        Self(ts)
    }
}

impl PartialEq for DefSlice {
    fn eq(&self, other: &Self) -> bool {
        Type::slice_eq_with(&self.0, &other.0, FilledRef)
    }
}

impl Eq for DefSlice {}

impl PartialOrd for DefSlice {
    fn partial_cmp(&self, other: &Self) -> Option<Ordering> {
        Some(self.cmp(other))
    }
}

impl Ord for DefSlice {
    fn cmp(&self, other: &Self) -> Ordering {
        Type::slice_cmp_with(&self.0, &other.0, FilledRef)
    }
}

impl Hash for DefSlice {
    fn hash<H: Hasher>(&self, state: &mut H) {
        Type::slice_hash_with(&self.0, state, FilledRef)
    }
}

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
            Value::Error(p) => Ok(Type::Error(Gc::new(Type::of_literal(p)?))),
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
            | Type::TVar(_) => false,
            Type::Ref(tr) => tr.is_unique() && tr.params.is_unique(),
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
                | Type::Primitive(_) => (),
                Type::Ref(r) => drop(ptr::read(r)),
                Type::Fn(f) => drop(ptr::read(f)),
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

/// A classifiable resolution failure from [`Type::lookup_ref`]: the
/// name, and where it is written.
#[derive(Debug)]
pub struct UnresolvableRef {
    pub name: ModPath,
    pub scope: ModPath,
    pub pos: Option<SourcePosition>,
    pub ori: Option<Arc<Origin>>,
}

impl UnresolvableRef {
    pub fn of(tr: &TypeRef) -> Self {
        Self {
            name: tr.name.clone(),
            scope: tr.scope.clone(),
            pos: tr.pos,
            ori: tr.ori.clone(),
        }
    }

    /// The error a report names: a mistake in the path when there is
    /// one, else this.
    pub fn error(tr: &TypeRef, env: &Env) -> anyhow::Error {
        tr.resolve_error(env).unwrap_or_else(|| anyhow::Error::new(Self::of(tr)))
    }
}

/// `undefined type T[ in m][ at <pos>[ in <source>]]`: the scope only when
/// it is a module a program names (a block's or function's is minted).
impl std::fmt::Display for UnresolvableRef {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "undefined type {}", self.name)?;
        let minted = crate::env::crosses_body(&self.scope.0);
        if !minted && &*self.scope.0 != "/" {
            write!(f, " in {}", self.scope)?;
        }
        if let Some(pos) = self.pos {
            write!(f, " at {pos}")?;
            match self.ori.as_ref().map(|o| &o.source) {
                None | Some(Source::Program | Source::Unspecified) => (),
                Some(source) => write!(f, " in {source}")?,
            }
        }
        Ok(())
    }
}

/// Tarjan SCC memo for [`Type::seed_refs_memo`]: caches exact reach
/// completeness across definitions, composite nodes, and cells in one pass.
pub(crate) struct SeedMemo {
    index: LPooled<AddrMap<u32>>,
    done: LPooled<AddrMap<bool>>,
    stack: LPooled<Vec<(usize, bool)>>,
    next_index: u32,
}

impl SeedMemo {
    pub(crate) fn new() -> Self {
        Self {
            index: LPooled::take(),
            done: LPooled::take(),
            stack: LPooled::take(),
            next_index: 0,
        }
    }

    pub(crate) fn visit_def(&mut self, r: &ResolvedRef, env: &Env) -> bool {
        self.visit_def_inner(r, env).0
    }

    fn visit_def_inner(&mut self, r: &ResolvedRef, env: &Env) -> (bool, u32) {
        self.visit_node((r as *const ResolvedRef).addr(), |memo| {
            let (mut ok, mut low) = (true, u32::MAX);
            for (_, c) in r.params.iter() {
                if let Some(c) = c {
                    let (co, cl) = memo.visit_type(c, env);
                    ok &= co;
                    low = low.min(cl);
                }
            }
            let (co, cl) = memo.visit_type(&r.typ, env);
            (ok & co, low.min(cl))
        })
    }

    fn visit_node(
        &mut self,
        key: usize,
        body: impl FnOnce(&mut Self) -> (bool, u32),
    ) -> (bool, u32) {
        if let Some(&ok) = self.done.get(&key) {
            return (ok, u32::MAX);
        }
        if let Some(&idx) = self.index.get(&key) {
            return (true, idx);
        }
        let idx = self.next_index;
        self.next_index += 1;
        self.index.insert(key, idx);
        let base = self.stack.len();
        self.stack.push((key, true));
        let (ok, child_low) = body(self);
        self.stack[base].1 = ok;
        let low = idx.min(child_low);
        if low == idx {
            let scc_ok = self.stack[base..].iter().all(|&(_, o)| o);
            for (k, _) in self.stack.drain(base..) {
                self.done.insert(k, scc_ok);
            }
            (scc_ok, u32::MAX)
        } else {
            (ok, low)
        }
    }

    fn visit_type(&mut self, t: &Type, env: &Env) -> (bool, u32) {
        ensure_sufficient(|| match t {
            Type::Bottom
            | Type::Any
            | Type::Primitive(_)
            | Type::Hole
            | Type::Bound(_) => (true, u32::MAX),
            Type::TVar(tv) => {
                let cell = tv.cell();
                self.visit_node(cell.addr(), |memo| {
                    let (binding, cons, lower) = {
                        let cell = cell.read();
                        (
                            cell.binding.clone(),
                            SmallVec::<[Type; 1]>::from(cell.above.all()),
                            cell.lower.clone(),
                        )
                    };
                    let (mut ok, mut low) = (true, u32::MAX);
                    for c in binding.iter().chain(cons.iter()).chain(lower.iter()) {
                        let (co, cl) = memo.visit_type(c, env);
                        ok &= co;
                        low = low.min(cl);
                    }
                    (ok, low)
                })
            }
            Type::Ref(tr) => {
                let step = |memo: &mut Self| {
                    let (mut ok, mut low) = match tr.resolve_in(env) {
                        None if tr.resolve_trait_in(env).is_some() => (true, u32::MAX),
                        None => (false, u32::MAX),
                        Some(r) => memo.visit_def_inner(&r, env),
                    };
                    for p in tr.params.iter() {
                        let (co, cl) = memo.visit_type(p, env);
                        ok &= co;
                        low = low.min(cl);
                    }
                    (ok, low)
                };
                match node_addr(t) {
                    Some(node) => self.visit_node(node, step),
                    None => step(self),
                }
            }
            t => {
                let children = |memo: &mut Self| {
                    let (mut ok, mut low) = (true, u32::MAX);
                    t.for_each_child(&mut |c| {
                        let (co, cl) = memo.visit_type(c, env);
                        ok &= co;
                        low = low.min(cl);
                    });
                    (ok, low)
                };
                match node_addr(t) {
                    Some(node) => self.visit_node(node, children),
                    None => children(self),
                }
            }
        })
    }
}

impl std::error::Error for UnresolvableRef {}

impl Type {
    /// Read-only walk over this type's immediate structural children.
    /// `TVar` is a leaf: cell contents are per-walk policy. A recursive
    /// walk matches its interesting arms and routes the rest here; see
    /// [`Self::cow_children`] for rebuild walks.
    pub(crate) fn try_for_each_child<B>(
        &self,
        f: &mut impl FnMut(&Type) -> ControlFlow<B>,
    ) -> ControlFlow<B> {
        match self {
            Type::Bottom
            | Type::Any
            | Type::Primitive(_)
            | Type::TVar(_)
            | Type::Hole
            | Type::Bound(_) => ControlFlow::Continue(()),
            Type::App(c, a) => {
                f(c)?;
                f(a)
            }
            Type::Ref(tr) => {
                for t in tr.params.iter() {
                    f(t)?;
                }
                ControlFlow::Continue(())
            }
            Type::Abstract { id: _, params } => {
                for t in params.iter() {
                    f(t)?;
                }
                ControlFlow::Continue(())
            }
            Type::Set(ts) | Type::Tuple(ts) | Type::Variant(_, ts, _) => {
                for t in ts.iter() {
                    f(t)?;
                }
                ControlFlow::Continue(())
            }
            Type::Struct(fs) => {
                for (_, t, _) in fs.iter() {
                    f(t)?;
                }
                ControlFlow::Continue(())
            }
            Type::Error(t) | Type::Array(t) | Type::List(t) | Type::ByRef(_, t) => f(t),
            Type::Map(m) => {
                f(&m.key)?;
                f(&m.value)
            }
            Type::Fn(ft) => ft.try_for_each_type(f),
        }
    }

    /// The definitions this type's filled cells name, and theirs, each
    /// once: through bindings and conjuncts.
    #[doc(hidden)]
    pub fn named_defs(
        &self,
        cells: &mut AHashSet<usize>,
        out: &mut AHashMap<usize, sync::Arc<ResolvedRef>>,
    ) {
        ensure_sufficient(|| match self {
            Type::TVar(tv) => {
                if cells.insert(tv.cell_addr()) {
                    if let Some(b) = tv.binding() {
                        b.named_defs(cells, out)
                    }
                    for c in tv.cell_above() {
                        c.named_defs(cells, out)
                    }
                }
            }
            // a shared node's address is another allocation than any cell's
            t if node_addr(t).is_some_and(|n| !cells.insert(n)) => (),
            Type::Ref(tr) => {
                if let Some(r) = tr.resolved()
                    && !out.contains_key(&(sync::Arc::as_ptr(&r) as usize))
                {
                    out.insert(sync::Arc::as_ptr(&r) as usize, r.clone());
                    r.typ.named_defs(cells, out);
                    for c in r.params.iter().filter_map(|(_, c)| c.as_ref()) {
                        c.named_defs(cells, out)
                    }
                }
                self.for_each_child(&mut |c| c.named_defs(cells, out))
            }
            Type::Fn(ft) => ft.for_each_part(&mut |t, _| t.named_defs(cells, out)),
            t => t.for_each_child(&mut |c| c.named_defs(cells, out)),
        })
    }

    /// The traits this type names as a bound, each once: a reference
    /// whose cell holds a trait, in a variable's binding or conjuncts or
    /// in a part. A definition's gate fills the cell of every bound its
    /// signature declares, and a call copies a callee's filled cells. A
    /// typedef's body names no trait (a written type refuses one,
    /// [`Self::rewrite_trait_args`]), so only a typedef's arguments are
    /// walked.
    #[doc(hidden)]
    pub fn named_traits(&self, cells: &mut AddrSet, out: &mut SmallVec<[TraitId; 2]>) {
        ensure_sufficient(|| match self {
            Type::TVar(tv) => {
                if cells.insert(tv.cell_addr()) {
                    if let Some(b) = tv.binding() {
                        b.named_traits(cells, out)
                    }
                    for c in tv.cell_above() {
                        c.named_traits(cells, out)
                    }
                }
            }
            // XCR gemini for gemini: [bug/high] `Type::named_defs` and
            // `Type::named_traits` match `Type::Ref(tr)` before the `node_addr`
            // deduplication arm, so `self.for_each_child` walks shared parameterized
            // `Type::Ref` DAGs as trees in O(2^n) time even though `node_addr`
            // explicitly assigns an address to non-empty `Type::Ref::params`. When
            // `DefTable::imaged` specializes a nested lambda over a resolved
            // `Type::Ref` DAG (during session imaging or LSP type recording),
            // `DefTable::own_typedefs` blows up exponentially (~18s at n=22 while the
            // identical plain-tuple DAG stays flat at ~0.30s). Check `node_addr(self)`
            // in `cells` before recursing into `tr.params` in both `Type::named_defs`
            // and `Type::named_traits`. probe:
            // design/review-2026-12-12/repro/t-typ-mod-named-defs-typeref-dag-exponential.sh
            // (t-typ-mod-04)
            // 2026-12-13 gemini: Deduplicated Type::Ref by node_addr in named_defs and
            // named_traits; pinned in
            // typ::tests::type_hash_eq_ord_and_named_defs_scale_linearly_on_shared_dags
            t if node_addr(t).is_some_and(|n| !cells.insert(n)) => (),
            Type::Ref(tr) => {
                if let Some(id) = tr.trait_id()
                    && !out.contains(&id)
                {
                    out.push(id)
                }
                self.for_each_child(&mut |c| c.named_traits(cells, out))
            }
            Type::Fn(ft) => ft.for_each_type(&mut |t| t.named_traits(cells, out)),
            t => t.for_each_child(&mut |c| c.named_traits(cells, out)),
        })
    }

    /// Whether a trait method's `self` occurs in this type.
    pub fn mentions_self(&self) -> bool {
        crate::stack::ensure_sufficient(|| match self {
            Type::TVar(tv) if &*tv.name == "self" => true,
            t => {
                let mut found = false;
                t.for_each_child(&mut |c| found |= c.mentions_self());
                found
            }
        })
    }

    /// Whether a trait method's `self` occurs in this type where a value
    /// of it is taken in: under a function's parameter an odd number of
    /// times, or as the referent of a writable reference or an abstract
    /// type's parameter, through the typedefs the type names. Where it
    /// only flows out, a union's call returns each member's own.
    pub fn mentions_self_taken_in(&self, env: &Env) -> bool {
        self.self_taken_in(env, false, &mut SmallVec::new())
    }

    fn self_taken_in(
        &self,
        env: &Env,
        taken: bool,
        seen: &mut SmallVec<[(TypeDefId, bool, GcSlice<Type>); 4]>,
    ) -> bool {
        ensure_sufficient(|| match self {
            Type::TVar(tv) => taken && &*tv.name == "self",
            Type::Fn(ft) => {
                ft.bound_mentions_self()
                    || ft.args.iter().any(|a| a.typ.self_taken_in(env, !taken, seen))
                    || ft
                        .vargs
                        .as_ref()
                        .is_some_and(|t| t.self_taken_in(env, !taken, seen))
                    || ft.rtype.self_taken_in(env, taken, seen)
                    || ft.throws.self_taken_in(env, taken, seen)
            }
            Type::ByRef(Mutability::Mut, t) => t.mentions_self(),
            Type::Abstract { params, .. } => params.iter().any(Type::mentions_self),
            Type::Ref(tr) => match self.lookup_ref_probe(env) {
                Some((key, body)) => {
                    let visit = (key, taken, tr.params.clone());
                    !seen.contains(&visit) && {
                        seen.push(visit);
                        body.self_taken_in(env, taken, seen)
                    }
                }
                None => tr.params.iter().any(Type::mentions_self),
            },
            t => {
                let mut found = false;
                t.for_each_child(&mut |c| found |= c.self_taken_in(env, taken, seen));
                found
            }
        })
    }

    /// Cells are garbage-collected and stay alive while referenced.
    pub fn alive(&self) -> bool {
        true
    }

    /// [`Self::try_for_each_child`] without early exit.
    #[doc(hidden)]
    pub fn for_each_child(&self, f: &mut impl FnMut(&Type)) {
        let _ = self.try_for_each_child::<()>(&mut |t| {
            f(t);
            ControlFlow::Continue(())
        });
    }

    /// Whether a value of `v` may be a value of `self` by their outermost
    /// constructors alone: two arrays, lists, maps, errors or function
    /// types; tuples of one arity; structs of one field set; variants of
    /// one tag and arity; two references, unless `self` is writable and `v`
    /// read-only; one abstract type; one typedef by its written name; one
    /// constructor variable applied (`self<'c>`).
    pub fn takes_constructor_of(&self, v: &Type) -> bool {
        match (self, v) {
            (Type::Array(_), Type::Array(_))
            | (Type::List(_), Type::List(_))
            | (Type::Map(_), Type::Map(_))
            | (Type::Error(_), Type::Error(_))
            | (Type::Fn(_), Type::Fn(_)) => true,
            (Type::ByRef(m, _), Type::ByRef(n, _)) => {
                *m == Mutability::Shared || *n == Mutability::Mut
            }
            (Type::Tuple(a), Type::Tuple(b)) => a.len() == b.len(),
            (Type::Struct(a), Type::Struct(b)) => {
                a.len() == b.len() && a.iter().zip(b.iter()).all(|(x, y)| x.0 == y.0)
            }
            (Type::Variant(t, a, _), Type::Variant(u, b, _)) => {
                t == u && a.len() == b.len()
            }
            (Type::Abstract { id: a, .. }, Type::Abstract { id: b, .. }) => a == b,
            (Type::Ref(a), Type::Ref(b)) => a.scope == b.scope && a.name == b.name,
            (Type::App(f, _), Type::App(g, _)) => {
                matches!((&**f, &**g), (Type::TVar(f), Type::TVar(g)) if f.name == g.name)
            }
            _ => false,
        }
    }

    /// Whether one value may be a value of both `self` and `t` by their
    /// outermost constructors ([`Self::takes_constructor_of`] either way).
    pub fn shares_constructor(&self, t: &Type) -> bool {
        self.takes_constructor_of(t) || t.takes_constructor_of(self)
    }

    /// Each own quantifier ([`FnType::each_quantifier`]) of every function
    /// type under this one, itself included, bindings followed.
    pub fn each_quantifier(&self, f: &mut impl FnMut(&ArcStr, &TVar)) {
        self.quantifiers_seen(false, &mut LPooled::take(), f)
    }

    /// [`Self::each_quantifier`]; with `open_only`, a cell proved ground
    /// is passed by: its binding holds no quantifier whose cell is open.
    pub(crate) fn quantifiers_seen(
        &self,
        open_only: bool,
        seen: &mut AHashSet<usize>,
        f: &mut impl FnMut(&ArcStr, &TVar),
    ) {
        ensure_sufficient(|| match self {
            Type::TVar(tv) => {
                if seen.insert(tv.cell_addr())
                    && !(open_only && tv.ground_now())
                    && let Some(b) = tv.binding()
                {
                    b.quantifiers_seen(open_only, seen, f)
                }
            }
            t if node_addr(t).is_some_and(|n| !seen.insert(n)) => (),
            Type::Fn(ft) => {
                ft.each_quantifier(|name, tv| f(name, tv));
                ft.for_each_part(&mut |t, _| t.quantifiers_seen(open_only, seen, f))
            }
            t => t.for_each_child(&mut |c| c.quantifiers_seen(open_only, seen, f)),
        })
    }

    /// Each function type this type holds outside any other function type,
    /// bindings followed, and what flows into a cell still open: the
    /// function values a holder of this type may carry.
    pub fn each_held_fn(&self, f: &mut impl FnMut(&FnType)) {
        self.held_fns_seen(&mut LPooled::take(), f)
    }

    fn held_fns_seen(&self, seen: &mut AHashSet<usize>, f: &mut impl FnMut(&FnType)) {
        ensure_sufficient(|| match self {
            Type::TVar(tv) => {
                if seen.insert(tv.cell_addr()) {
                    match tv.binding() {
                        Some(b) => b.held_fns_seen(seen, f),
                        None => {
                            tv.cell_lower().iter().for_each(|t| t.held_fns_seen(seen, f))
                        }
                    }
                }
            }
            t if node_addr(t).is_some_and(|n| !seen.insert(n)) => (),
            Type::Fn(ft) => f(ft),
            t => t.for_each_child(&mut |c| c.held_fns_seen(seen, f)),
        })
    }

    /// Rebuild this type's immediate structural children through `f`
    /// (`None` from `f` means unchanged); `None` when nothing changed.
    /// Leaves, `TVar` included, return `None`. `Ref` params rebuild
    /// through [`TypeRef::with_params`], sharing the resolution cell.
    #[doc(hidden)]
    pub fn cow_children(
        &self,
        f: &mut impl FnMut(&Type) -> Option<Type>,
    ) -> Option<Type> {
        match self {
            Type::Bottom
            | Type::Any
            | Type::Primitive(_)
            | Type::TVar(_)
            | Type::Hole
            | Type::Bound(_) => None,
            Type::App(c, a) => match (f(c), f(a)) {
                (None, None) => None,
                (c2, a2) => Some(Type::app(
                    c2.unwrap_or_else(|| (**c).clone()),
                    a2.unwrap_or_else(|| (**a).clone()),
                )),
            },
            Type::Ref(tr) => Type::cow_slice(&tr.params, |t| f(t))
                .map(|params| Type::Ref(Gc::new(tr.with_params(params)))),
            Type::Abstract { id, params } => Type::cow_slice(params, |t| f(t))
                .map(|params| Type::Abstract { id: *id, params }),
            Type::Error(t) => f(t).map(|t| Type::Error(Gc::new(t))),
            Type::Array(t) => f(t).map(|t| Type::Array(Gc::new(t))),
            Type::List(t) => f(t).map(|t| Type::List(Gc::new(t))),
            Type::ByRef(m, t) => f(t).map(|t| Type::ByRef(*m, Gc::new(t))),
            Type::Map(m) => match (f(&m.key), f(&m.value)) {
                (None, None) => None,
                (k, v) => Some(Type::map(
                    k.unwrap_or_else(|| m.key.clone()),
                    v.unwrap_or_else(|| m.value.clone()),
                )),
            },
            Type::Tuple(ts) => Type::cow_slice(ts, |t| f(t)).map(Type::Tuple),
            Type::Variant(tag, ts, at) => Type::cow_slice(ts, |t| f(t))
                .map(|ts| Type::Variant(tag.clone(), ts, *at)),
            Type::Set(ts) => Type::cow_slice(ts, |t| f(t)).map(Type::Set),
            Type::Struct(fs) => {
                Type::cow_slice(fs, |(n, t, at)| f(t).map(|t| (n.clone(), t, *at)))
                    .map(Type::Struct)
            }
            Type::Fn(ft) => ft.cow_walk(|t| f(t)).map(|ft| Type::Fn(Gc::new(ft))),
        }
    }

    pub fn empty_tvar() -> Self {
        Type::TVar(TVar::default())
    }

    pub fn map(key: Type, value: Type) -> Type {
        Type::Map(Gc::new(MapType { key, value }))
    }

    /// Apply a constructor to an argument: a concrete constructor (a
    /// type with a hole) is filled, a variable stays an application
    /// until it binds.
    pub fn app(ctor: Type, arg: Type) -> Type {
        match &ctor {
            Type::TVar(_) => Type::App(Gc::new(ctor), Gc::new(arg)),
            c => c
                .fill_hole(&arg)
                .unwrap_or_else(|| Type::App(Gc::new(ctor), Gc::new(arg))),
        }
    }

    /// A bound constructor's application, filled: the constructor
    /// dereferenced through its cell and its hole replaced by `arg`.
    /// `None` while the constructor is an open variable.
    pub(crate) fn app_filled(ctor: &Type, arg: &Type) -> Option<Type> {
        ctor.with_deref(|c| match c {
            None | Some(Type::TVar(_)) => None,
            Some(c) => c.fill_hole(arg),
        })
    }

    /// The other side of a constructor application, dereferenced and
    /// [`Self::decompose`]d: a reference by name, a bare alias through
    /// its expansion.
    #[doc(hidden)]
    pub fn app_split(t: &Type, env: &Env) -> Result<Option<(Type, Type)>> {
        const MAX_HOPS: usize = 64;
        let Some(mut cur) = t.deref_cloned() else { return Ok(None) };
        let mut seen: SmallVec<[TypeDefId; 4]> = SmallVec::new();
        for _ in 0..MAX_HOPS {
            if let Some(parts) = cur.decompose() {
                return Ok(Some(parts));
            }
            match &cur {
                Type::Ref(tr) if tr.params.is_empty() => {
                    if let Some(r) = tr.resolve_in(env) {
                        let key = r.def_key();
                        if seen.contains(&key) {
                            return Ok(None);
                        }
                        seen.push(key);
                    }
                    let next = cur.lookup_ref(env)?;
                    if next == cur {
                        return Ok(None);
                    }
                    let Some(derefed) = next.deref_cloned() else { return Ok(None) };
                    cur = derefed;
                }
                _ => return Ok(None),
            }
        }
        Ok(None)
    }

    /// How a trait signature spells its receiver: `applied` if `self`
    /// occurs as a constructor (`self<'a>`), `bare` if it occurs as a
    /// type. A trait uses one form throughout.
    pub(crate) fn self_shape(&self, applied: &mut bool, bare: &mut bool) {
        ensure_sufficient(|| match self {
            Type::App(c, a) if matches!(&**c, Type::TVar(tv) if &*tv.name == "self") => {
                *applied = true;
                a.self_shape(applied, bare)
            }
            Type::TVar(tv) if &*tv.name == "self" => *bare = true,
            t => t.for_each_child(&mut |c| c.self_shape(applied, bare)),
        })
    }

    /// The number of holes in this type.
    #[doc(hidden)]
    pub fn holes(&self) -> usize {
        ensure_sufficient(|| match self {
            Type::Hole => 1,
            t => {
                let mut n = 0;
                t.for_each_child(&mut |c| n += c.holes());
                n
            }
        })
    }

    /// The name of the element a constructor quantifier `q` is applied
    /// to; a fn type lists it among its quantifiers, so a call copies it.
    pub fn elem_name(q: &str) -> ArcStr {
        format_compact!("{q}#elem").as_str().into()
    }

    /// A synthesized `#`-prefixed quantifier name starting from `base`
    /// that does not collide with any name already `taken`.
    #[doc(hidden)]
    pub fn fresh_trait_quantifier(
        base: ArcStr,
        mut taken: impl FnMut(&str) -> bool,
    ) -> ArcStr {
        if !taken(&base) {
            return base;
        }
        let mut n = 1usize;
        loop {
            let candidate = format_compact!("{base}#{n}");
            if !taken(&candidate) {
                return candidate.as_str().into();
            }
            n += 1;
        }
    }

    /// The type of a parameter whose written type is the trait `tr`:
    /// the fresh bounded quantifier `tv`, applied when the trait is a
    /// constructor trait, to the element written for it (`c:
    /// Collection<string>`, as written: the caller scopes it) or to a
    /// fresh one (`|c: Collection|` ≡ `'c: Collection, c: 'c<'e>`).
    #[doc(hidden)]
    pub fn trait_param(env: &Env, tv: TVar, tr: &TypeRef) -> Result<Type> {
        let hole = env
            .trait_of_ref(tr)
            .and_then(|tid| env.trait_def(tid))
            .is_some_and(|d| d.hole);
        let applied =
            |elem: Type| Type::App(Gc::new(Type::TVar(tv.clone())), Gc::new(elem));
        match (hole, &tr.params[..]) {
            (true, []) => Ok(applied(Type::empty_tvar())),
            (true, [elem]) => Ok(applied(elem.clone())),
            (true, _) => bail!(
                "{} is a constructor trait: it takes one type argument, the element \
                 (`{}<T>`)",
                tr.name,
                tr.name
            ),
            (false, []) => Ok(Type::TVar(tv)),
            (false, _) => bail!(
                "{} takes no type argument: its `self` is a type, not a constructor",
                tr.name
            ),
        }
    }

    /// Whether `tc` bounds by a constructor trait (`Collection`), whose
    /// implementations are constructors (`Array<'_>`).
    #[doc(hidden)]
    pub fn is_ctor_trait_bound(env: &Env, tc: &Type) -> bool {
        match tc {
            Type::Ref(tr) => env
                .trait_of_ref(tr)
                .and_then(|tid| env.trait_def(tid))
                .is_some_and(|d| d.hole),
            _ => false,
        }
    }

    /// This type with each occurrence of a quantifier `ctors` names
    /// applied to that quantifier's element: a variable bounded by a
    /// constructor trait (`'c: Collection`) stands for a constructor
    /// applied (`'c<'e>`), as a trait-typed parameter does
    /// ([`Self::trait_param`]).
    #[doc(hidden)]
    pub fn apply_ctor_quantifiers(&self, ctors: &[(ArcStr, Type)]) -> Type {
        self.apply_ctor_quantifiers_int(ctors).unwrap_or_else(|| self.clone())
    }

    fn apply_ctor_quantifiers_int(&self, ctors: &[(ArcStr, Type)]) -> Option<Type> {
        ensure_sufficient(|| match self {
            Type::TVar(tv) => ctors
                .iter()
                .find(|(name, _)| *name == tv.name)
                .map(|(_, elem)| Type::App(Gc::new(self.clone()), Gc::new(elem.clone()))),
            Type::App(c, a) => a
                .apply_ctor_quantifiers_int(ctors)
                .map(|a| Type::App(c.clone(), Gc::new(a))),
            t => t.cow_children(&mut |c| c.apply_ctor_quantifiers_int(ctors)),
        })
    }

    /// This type with its hole replaced by `arg`; `None` if it has no
    /// hole (it is not a constructor).
    pub fn fill_hole(&self, arg: &Type) -> Option<Type> {
        ensure_sufficient(|| match self {
            Type::Hole => Some(arg.clone()),
            t => t.cow_children(&mut |c| c.fill_hole(arg)),
        })
    }

    /// The constructor form of this type (last parameter replaced by a
    /// hole) with that parameter; `None` if the outermost form has no
    /// parameters. Syntactic: a reference is taken by name.
    pub fn decompose(&self) -> Option<(Type, Type)> {
        match self {
            Type::Array(t) => Some((Type::Array(Gc::new(Type::Hole)), (**t).clone())),
            Type::List(t) => Some((Type::List(Gc::new(Type::Hole)), (**t).clone())),
            Type::Map(m) => Some((Type::map(m.key.clone(), Type::Hole), m.value.clone())),
            Type::Ref(tr) if !tr.params.is_empty() => {
                let n = tr.params.len() - 1;
                let params = GcSlice::from_iter(
                    tr.params.iter().take(n).cloned().chain(iter::once(Type::Hole)),
                );
                Some((Type::Ref(Gc::new(tr.with_params(params))), tr.params[n].clone()))
            }
            Type::Abstract { id, params } if !params.is_empty() => {
                let n = params.len() - 1;
                let ps = GcSlice::from_iter(
                    params.iter().take(n).cloned().chain(iter::once(Type::Hole)),
                );
                Some((Type::Abstract { id: *id, params: ps }, params[n].clone()))
            }
            _ => None,
        }
    }

    /// No TVar anywhere beneath (Ref params, not expansions). A
    /// tvar-free type's identity is stable, so it can key a cache.
    pub fn tvar_free(&self) -> bool {
        ensure_sufficient(|| match self {
            Type::TVar(_) => false,
            t => t
                .try_for_each_child(&mut |c| {
                    if c.tvar_free() {
                        ControlFlow::Continue(())
                    } else {
                        ControlFlow::Break(())
                    }
                })
                .is_continue(),
        })
    }

    /// Every name this written type holds that names nothing in `env`
    /// now ([`TypeRef::names_something`]), into `out`: a name's
    /// parameters and a variable's bounds included, a variable's binding
    /// (inferred, not written) not. A name that does resolve is refused
    /// where it is applied wrongly ([`TypeRef::check_application`]). True
    /// when some name means a trait.
    #[doc(hidden)]
    pub fn unresolved_names(&self, env: &Env, out: &mut Vec<TypeRef>) -> Result<bool> {
        self.unresolved_names_seen(env, &mut LPooled::take(), out)
    }

    #[doc(hidden)]
    pub fn unresolved_names_seen(
        &self,
        env: &Env,
        seen: &mut AddrSet,
        out: &mut Vec<TypeRef>,
    ) -> Result<bool> {
        let mut res = Ok(());
        let mut trait_named = false;
        self.for_each_written_name_seen(seen, &mut |tr| {
            if res.is_ok() {
                res = match tr.means(env) {
                    Some(m) => {
                        trait_named |= m == NameMeans::Trait;
                        tr.check_application(env)
                    }
                    None => Ok(out.push(tr.clone())),
                }
            }
        });
        res.map(|()| trait_named)
    }

    /// [`TypeRef::resolve_only_in`] of every name this written type holds,
    /// as [`Self::unresolved_names`] walks them; the first refusal.
    pub fn resolve_names_only_in(&self, env: &Env) -> Result<()> {
        let mut res = Ok(());
        self.for_each_written_name(&mut |tr| {
            if res.is_ok() {
                res = tr.resolve_only_in(env).and_then(|()| tr.check_application(env))
            }
        });
        res
    }

    /// Each name this written type holds, under any constructor, a
    /// typedef's arguments and its variables' bounds included, no typedef
    /// looked through.
    #[doc(hidden)]
    pub fn for_each_written_name(&self, f: &mut impl FnMut(&TypeRef)) {
        self.for_each_written_name_seen(&mut LPooled::take(), f)
    }

    #[doc(hidden)]
    pub fn for_each_written_name_seen(
        &self,
        seen: &mut AddrSet,
        f: &mut impl FnMut(&TypeRef),
    ) {
        fn go(t: &Type, seen: &mut AddrSet, f: &mut impl FnMut(&TypeRef)) {
            ensure_sufficient(|| match t {
                Type::Ref(tr) => {
                    f(tr);
                    tr.params.iter().for_each(|p| go(p, seen, f))
                }
                Type::TVar(tv) if seen.insert(tv.cell_addr()) => {
                    tv.cell_above().iter().for_each(|c| go(c, seen, f))
                }
                Type::TVar(_) => (),
                Type::Fn(ft) => ft.for_each_type(&mut |t| go(t, seen, f)),
                t => t.for_each_child(&mut |c| go(c, seen, f)),
            })
        }
        go(self, seen, f)
    }

    /// Fill the resolution cell of every `Type::Ref` reachable from
    /// this type against `env`, for a type about to outlive the env
    /// that gives its names meaning. Names not visible are skipped
    /// (they fill at their first in-context lookup) and make the
    /// result false. Recurses through filled snapshot bodies and
    /// through cells' bindings and bounds.
    pub fn seed_refs(&self, env: &Env) -> bool {
        self.seed_refs_memo(env, &mut SeedMemo::new())
    }

    /// [`Self::seed_refs`] sharing Tarjan SCC completeness verdicts across
    /// one pass over an `env` ([`Env::seed_typedef_refs_under`]).
    pub(crate) fn seed_refs_memo(&self, env: &Env, memo: &mut SeedMemo) -> bool {
        memo.visit_type(self, env).0
    }

    /// [`Self::seed_refs`] over types that share `seen`, the cells and
    /// nodes already walked.
    #[doc(hidden)]
    pub fn seed_refs_seen(&self, env: &Env, seen: &mut AddrSet) {
        self.seed_walk(env, seen, true)
    }

    /// [`Self::seed_refs_seen`] but for the bodies of the definitions
    /// the names fill to, which [`Env::seed_typedef_refs`] seeds.
    #[doc(hidden)]
    pub fn seed_names_seen(&self, env: &Env, seen: &mut AddrSet) {
        self.seed_walk(env, seen, false)
    }

    /// [`Self::seed_names_seen`] for the names whose arguments hold no
    /// type variable alone: such a name means the same wherever it is
    /// read, so filling it here changes nothing a later reader sees.
    #[doc(hidden)]
    pub fn seed_closed_names_seen(&self, env: &Env, seen: &mut AddrSet) {
        self.seed_walk_where(env, seen, false, &|tr| {
            tr.params.iter().all(|p| p.tvar_free())
        });
    }

    fn seed_walk(&self, env: &Env, seen: &mut AddrSet, bodies: bool) {
        self.seed_walk_where(env, seen, bodies, &|_| true)
    }

    fn seed_walk_where(
        &self,
        env: &Env,
        seen: &mut AddrSet,
        bodies: bool,
        fills: &dyn Fn(&TypeRef) -> bool,
    ) {
        fn go(
            t: &Type,
            env: &Env,
            seen: &mut AddrSet,
            bodies: bool,
            fills: &dyn Fn(&TypeRef) -> bool,
        ) {
            ensure_sufficient(|| {
                if let Some(node) = node_addr(t)
                    && !seen.insert(node)
                {
                    return;
                }
                match t {
                    // Keyed on the cell: with_params clones share it.
                    Type::Ref(tr)
                        if fills(tr) && seen.insert(Arc::as_ptr(&tr.resolved).addr()) =>
                    {
                        match tr.resolve_in(env) {
                            None => {
                                let _ = tr.resolve_trait_in(env);
                            }
                            Some(_) if !bodies => (),
                            Some(r) => {
                                for (_, c) in r.params.iter() {
                                    if let Some(c) = c {
                                        go(c, env, seen, bodies, fills);
                                    }
                                }
                                go(&r.typ, env, seen, bodies, fills);
                            }
                        }
                    }
                    Type::TVar(tv) => {
                        let cell = tv.cell();
                        if !seen.insert(cell.addr()) {
                            return;
                        }
                        let (binding, cons, lower) = {
                            let cell = cell.read();
                            (
                                cell.binding.clone(),
                                SmallVec::<[Type; 1]>::from(cell.above.all()),
                                cell.lower.clone(),
                            )
                        };
                        for t in binding.iter().chain(cons.iter()).chain(lower.iter()) {
                            go(t, env, seen, bodies, fills);
                        }
                    }
                    _ => (),
                }
                t.for_each_child(&mut |c| go(c, env, seen, bodies, fills));
            })
        }
        go(self, env, seen, bodies, fills)
    }

    /// Whether this type reaches the definition `def` (a
    /// [`ResolvedRef::def_key`]) again through unions, aliases (expanded
    /// with their params) and bound cells alone, with no constructor
    /// between: compared by the definition, so a renaming import is the
    /// same type. A name not defined yet leaves the answer
    /// [`Unguarded::Unknown`]. The walk ends: a cycle among other
    /// definitions was refused when its last member was defined.
    pub(crate) fn reaches_unguarded(&self, env: &Env, def: TypeDefId) -> Unguarded {
        #[derive(Clone)]
        struct Summary {
            direct: Unguarded,
            params: SmallVec<[bool; 4]>,
        }

        struct Walk<'a> {
            env: &'a Env,
            target: TypeDefId,
            memo: LPooled<AHashMap<TypeDefId, Summary>>,
            active: LPooled<Vec<TypeDefId>>,
            cyclic: LPooled<AHashMap<TypeDefId, (sync::Arc<ResolvedRef>, Summary)>>,
        }

        impl Walk<'_> {
            fn eval(
                &mut self,
                t: &Type,
                formals: &[ArcStr],
                out_params: &mut [bool],
                hit_cycle: &mut bool,
                fixpoint: bool,
            ) -> Unguarded {
                ensure_sufficient(|| match t {
                    Type::Set(ts) => {
                        let mut acc = Unguarded::Guarded;
                        for m in ts.iter() {
                            acc = acc
                                .or(self
                                    .eval(m, formals, out_params, hit_cycle, fixpoint));
                            if acc == Unguarded::Reaches {
                                return acc;
                            }
                        }
                        acc
                    }
                    Type::TVar(tv) => match tv.binding() {
                        Some(b) => {
                            self.eval(&b, formals, out_params, hit_cycle, fixpoint)
                        }
                        None => {
                            if let Some(i) = formals.iter().position(|f| *f == tv.name) {
                                out_params[i] = true;
                            }
                            Unguarded::Guarded
                        }
                    },
                    Type::App(c, a) => match Type::app_filled(c, a) {
                        Some(f) => {
                            self.eval(&f, formals, out_params, hit_cycle, fixpoint)
                        }
                        None => Unguarded::Guarded,
                    },
                    Type::Ref(tr) => {
                        let Some(r) = tr.resolve_peek(self.env) else {
                            return Unguarded::Unknown;
                        };
                        let key = r.def_key();
                        if key == self.target {
                            return Unguarded::Reaches;
                        }
                        if r.params.len() != tr.params.len() {
                            return Unguarded::Guarded;
                        }
                        let summary = if fixpoint {
                            self.memo
                                .get(&key)
                                .or_else(|| self.cyclic.get(&key).map(|(_, s)| s))
                                .cloned()
                                .unwrap_or_else(|| Summary {
                                    direct: Unguarded::Guarded,
                                    params: smallvec![false; r.params.len()],
                                })
                        } else {
                            self.summarize(&r, hit_cycle)
                        };
                        let mut acc = summary.direct;
                        if acc == Unguarded::Reaches {
                            return acc;
                        }
                        for (used, arg) in summary.params.iter().zip(tr.params.iter()) {
                            if *used {
                                acc = acc.or(self
                                    .eval(arg, formals, out_params, hit_cycle, fixpoint));
                                if acc == Unguarded::Reaches {
                                    return acc;
                                }
                            }
                        }
                        acc
                    }
                    _ => Unguarded::Guarded,
                })
            }

            fn summarize(
                &mut self,
                r: &sync::Arc<ResolvedRef>,
                parent_hit_cycle: &mut bool,
            ) -> Summary {
                let key = r.def_key();
                if let Some(s) = self.memo.get(&key) {
                    return s.clone();
                }
                if self.active.contains(&key) {
                    *parent_hit_cycle = true;
                    return self.cyclic.get(&key).map(|(_, s)| s.clone()).unwrap_or_else(
                        || Summary {
                            direct: Unguarded::Guarded,
                            params: smallvec![false; r.params.len()],
                        },
                    );
                }
                if let Some((_, s)) = self.cyclic.get(&key) {
                    *parent_hit_cycle = true;
                    return s.clone();
                }
                self.active.push(key);
                let formals: SmallVec<[ArcStr; 4]> =
                    r.params.iter().map(|(tv, _)| tv.name.clone()).collect();
                let mut params = smallvec![false; r.params.len()];
                let mut child_hit_cycle = false;
                let direct =
                    self.eval(&r.typ, &formals, &mut params, &mut child_hit_cycle, false);
                self.active.pop();
                let summary = Summary { direct, params };
                if !child_hit_cycle {
                    self.memo.insert(key, summary.clone());
                    return summary;
                }
                self.cyclic.insert(key, (r.clone(), summary.clone()));
                if self.active.is_empty() {
                    self.solve_cyclic();
                    return self.memo.get(&key).cloned().unwrap_or(summary);
                }
                *parent_hit_cycle = true;
                summary
            }

            fn solve_cyclic(&mut self) {
                let keys: LPooled<Vec<TypeDefId>> = self.cyclic.keys().copied().collect();
                loop {
                    let mut changed = false;
                    for &key in keys.iter() {
                        let (r, prev) = {
                            let (r, s) = &self.cyclic[&key];
                            (r.clone(), s.clone())
                        };
                        let formals: SmallVec<[ArcStr; 4]> =
                            r.params.iter().map(|(tv, _)| tv.name.clone()).collect();
                        let mut next_params = prev.params.clone();
                        let mut dummy = false;
                        let next_direct = prev.direct.or(self.eval(
                            &r.typ,
                            &formals,
                            &mut next_params,
                            &mut dummy,
                            true,
                        ));
                        if next_direct != prev.direct || next_params != prev.params {
                            if let Some((_, s)) = self.cyclic.get_mut(&key) {
                                s.direct = next_direct;
                                s.params = next_params;
                            }
                            changed = true;
                        }
                    }
                    if !changed {
                        break;
                    }
                }
                for (k, (_, s)) in self.cyclic.drain() {
                    self.memo.insert(k, s);
                }
            }
        }

        let mut walk = Walk {
            env,
            target: def,
            memo: LPooled::take(),
            active: LPooled::take(),
            cyclic: LPooled::take(),
        };
        let mut dummy = false;
        walk.eval(self, &[], &mut [], &mut dummy, false)
    }

    /// The abstract type this names without a lookup: itself, or through
    /// filled resolution cells and bound type variables.
    pub(crate) fn resolved_abstract(&self) -> Option<AbstractId> {
        const MAX_HOPS: usize = 64;
        let mut cur = self.clone();
        let mut seen: SmallVec<[(TypeDefId, GcSlice<Type>); 4]> = SmallVec::new();
        for _ in 0..MAX_HOPS {
            match cur {
                Type::Abstract { id, .. } => return Some(id),
                Type::TVar(ref tv) => match tv.binding() {
                    Some(b) => cur = b,
                    None => return None,
                },
                Type::Ref(ref tr) => {
                    let r = tr.resolved()?;
                    if let Type::Abstract { id, .. } = r.typ() {
                        return Some(*id);
                    }
                    let key = r.def_key();
                    if seen.iter().any(|(d, ps)| {
                        *d == key && Type::slice_eq_with_defs(ps, &tr.params)
                    }) {
                        return None;
                    }
                    seen.push((key, tr.params.clone()));
                    cur = if r.params().is_empty() {
                        r.typ().clone()
                    } else {
                        let known = r.bindings(&tr.params)?;
                        r.typ().replace_tvars(&known)
                    };
                }
                _ => return None,
            }
        }
        None
    }

    pub fn lookup_ref(&self, env: &Env) -> Result<Type> {
        Ok(self
            .lookup_ref_with(env, true)?
            .expect("a committing lookup refuses by error"))
    }

    /// [`Self::lookup_ref`] for a relation's walk. Committing, a violated
    /// parameter bound is an error and an open argument takes the bound
    /// as a conjunct; a probe (`!commit`) binds nothing and answers a
    /// violated bound with `None`.
    #[doc(hidden)]
    pub fn lookup_ref_with(&self, env: &Env, commit: bool) -> Result<Option<Type>> {
        self.lookup_ref_by(env, commit, TypeRef::resolve_in)
    }

    /// [`Self::lookup_ref`] that fills no resolution cell: a name whose
    /// cell is empty resolves in its scope as it stands, so a lookup made
    /// while the statements that may yet declare it compile decides
    /// nothing for later ones.
    #[doc(hidden)]
    pub fn lookup_ref_peek(&self, env: &Env) -> Result<Type> {
        Ok(self
            .lookup_ref_by(env, true, TypeRef::resolve_peek)?
            .expect("a committing lookup refuses by error"))
    }

    /// [`Self::lookup_ref_with`]'s probe that fills no resolution cell,
    /// as [`Self::lookup_ref_peek`], with the key of the definition it
    /// found: a walk that only looks decides no name for a check that may
    /// resolve it in another environment. `None` where it does not
    /// resolve or a parameter bound is violated.
    #[doc(hidden)]
    pub fn lookup_ref_probe(&self, env: &Env) -> Option<(TypeDefId, Type)> {
        self.lookup_ref_def(env).map(|(def, t)| (def.def_key(), t))
    }

    /// [`Self::lookup_ref_probe`] with the place the definition was
    /// declared at in place of its key: two cells filled from one
    /// declaration name it alike.
    #[doc(hidden)]
    pub fn lookup_ref_declared(
        &self,
        env: &Env,
    ) -> Option<((ModPath, SourcePosition), Type)> {
        self.lookup_ref_def(env)
            .map(|(def, t)| ((def.canonical_scope.clone(), def.pos), t))
    }

    fn lookup_ref_def(&self, env: &Env) -> Option<(sync::Arc<ResolvedRef>, Type)> {
        let Type::Ref(tr) = self else { return None };
        let def = tr.resolve_peek(env)?;
        let t = self.lookup_ref_by(env, false, TypeRef::resolve_peek).ok()??;
        Some((def, t))
    }

    fn lookup_ref_by(
        &self,
        env: &Env,
        commit: bool,
        resolve: fn(&TypeRef, &Env) -> Option<sync::Arc<ResolvedRef>>,
    ) -> Result<Option<Type>> {
        match self {
            Self::Ref(tr) => {
                let TypeRef { scope, name, params, pos, ori, resolved: _ } = &**tr;
                let resolved = resolve(tr, env).ok_or_else(|| {
                    if gxdbg_typeref() {
                        eprintln!(
                            "TYPEREF-MISS {name} in {scope}; typedef scopes with the name:"
                        );
                        for (s, m) in env.lexical.typedefs.into_iter() {
                            if m.into_iter().any(|(n, _)| name.ends_with(n.as_str())) {
                                eprintln!("  {s}");
                            }
                        }
                    }
                    UnresolvableRef::error(tr, env)
                })?;
                let ResolvedRef {
                    id: _,
                    canonical_scope,
                    pos: _,
                    ori: _,
                    params: _,
                    typ: def_typ,
                    regular: _,
                    meets: _,
                } = &*resolved;
                resolved.check_arity(name, params)?;
                if env.ide.is_lsp() {
                    if let (Some(pos), Some(ori)) = (pos, ori) {
                        env.push_type_ref(crate::ide::TypeRefSite {
                            pos: *pos,
                            ori: ori.clone(),
                            scope: scope.clone(),
                            name: name.clone(),
                            canonical_scope: canonical_scope.clone(),
                            canonical_name: env.canonical_typedef_name(&resolved, name),
                        });
                    }
                }
                if !tr.hold_bounds_of(env, &resolved, commit)? {
                    return Ok(None);
                }
                let known = resolved.bindings(params).expect("arity checked");
                // a raise extends a chain rather than nesting it, so a chain
                // of a chain is that chain
                if env.is_core_errchain(&resolved)
                    && let [payload] = &params[..]
                    && let Some(error) = payload.chain_error_type(env)?
                {
                    let known = resolved.bindings(&[error]).expect("arity checked");
                    return Ok(Some(def_typ.replace_tvars(&known)));
                }
                Ok(Some(def_typ.replace_tvars(&known)))
            }
            t => Ok(Some(t.clone())),
        }
    }

    /// Core's `ErrChain<payload>`.
    pub fn err_chain(payload: Type) -> Type {
        Type::Ref(Gc::new(TypeRef::synthetic(
            CORE_SCOPE.clone(),
            ERRCHAIN_NAME.clone(),
            GcSlice::from_iter([payload]),
        )))
    }

    // XCR gemini for gemini: [bug/high] `Type::chain_error_type` recurses across
    // `Type::TVar`, `Type::Ref`, `Type::App`, and `Type::Set` without
    // `stack::ensure_sufficient` and searches `JUDGING` linearly via `Vec::contains`
    // (invoking `Type::eq` on every entry). On a flat `ErrChain` typedef chain,
    // unguarded recursion drives the stack into `stack::RED_ZONE`, after which every
    // `Type::eq` inside `JUDGING.contains` triggers `stacker::_grow` (`mmap`/`munmap`
    // thrashing), causing a sudden cliff into a hang (>30s at depth 22,000 vs 8s at
    // depth 20,600) and eventual stack overflow. Wrap `Type::chain_error_type` in
    // `stack::ensure_sufficient` and replace the linear `Vec<Type>` scan in `JUDGING`
    // with an O(1) visited set. probe:
    // design/review-2026-12-12/repro/x-stack-chain-error-type-deep.sh (x-stack-07)
    // 2026-12-13 gemini: Added ensure_sufficient and AHashSet JUDGING to
    // Type::chain_error_type; pinned in
    // typ::tests::chain_error_type_handles_deep_errchain_alias_chain
    /// `E` when every value of this type is a link of an error chain,
    /// which a raise extends: core's `ErrChain<E>`, a struct of its field
    /// names that `ErrChain<E>` contains (`E` its `error` field), or a
    /// union of chains (`E` the union of theirs).
    pub fn chain_error_type(&self, env: &Env) -> Result<Option<Type>> {
        thread_local! {
            static JUDGING: RefCell<AHashSet<Type>> = RefCell::new(AHashSet::default());
        }
        struct Judging(Type);
        impl Drop for Judging {
            fn drop(&mut self) {
                JUDGING.with_borrow_mut(|j| {
                    j.remove(&self.0);
                });
            }
        }
        ensure_sufficient(|| {
            if let Type::TVar(tv) = self {
                return match tv.binding() {
                    Some(t) => t.chain_error_type(env),
                    None => Ok(None),
                };
            }
            // a recursive definition met again inside its own judgment is
            // no chain there
            let inserted = JUDGING.with_borrow_mut(|j| j.insert(self.clone()));
            if !inserted {
                return Ok(None);
            }
            let _judging = Judging(self.clone());
            match self {
                Type::Ref(tr) => match tr.resolve_peek(env) {
                    Some(r) if env.is_core_errchain(&r) => match &tr.params[..] {
                        [payload] => Ok(Some(
                            payload
                                .chain_error_type(env)?
                                .unwrap_or_else(|| payload.clone()),
                        )),
                        _ => Ok(None),
                    },
                    _ => match self.lookup_ref_by(env, false, TypeRef::resolve_peek)? {
                        Some(t) => t.chain_error_type(env),
                        None => Ok(None),
                    },
                },
                Type::Struct(fields) => {
                    const NAMES: [&str; 4] = ["cause", "error", "ori", "pos"];
                    if fields.len() != NAMES.len()
                        || !fields.iter().zip(NAMES).all(|((n, _, _), m)| n.as_str() == m)
                    {
                        return Ok(None);
                    }
                    if fields[0].1.has_free()
                        || fields[2].1.has_free()
                        || fields[3].1.has_free()
                    {
                        return Ok(None);
                    }
                    let error = fields[1].1.clone();
                    let fits = Type::err_chain(error.clone()).decided_holds(env, self)?;
                    Ok(fits.then_some(error))
                }
                Type::App(c, x) => match Type::app_filled(c, x) {
                    Some(t) => t.chain_error_type(env),
                    None => Ok(None),
                },
                Type::Set(ts) if !ts.is_empty() => {
                    let mut errors: LPooled<Vec<Type>> = LPooled::take();
                    for t in ts.iter() {
                        if t.with_deref(|u| matches!(u, Some(Type::Bottom))) {
                            continue;
                        }
                        match t.chain_error_type(env)? {
                            Some(e) => errors.push(e),
                            None => return Ok(None),
                        }
                    }
                    match errors.len() {
                        0 => Ok(None),
                        1 => Ok(errors.pop()),
                        _ => Ok(Some(Type::Set(GcSlice::from_iter(errors.drain(..))))),
                    }
                }
                _ => Ok(None),
            }
        })
    }

    /// Push a `TypeRefSite` for every `Type::Ref` beneath that carries
    /// a source position. The caller gates on `env.ide.is_lsp()`.
    pub fn record_ide_refs(&self, env: &Env, fallback_scope: &ModPath) {
        ensure_sufficient(|| match self {
            Type::Ref(tr) => {
                if let (Some(pos), Some(ori)) = (tr.pos, &tr.ori) {
                    let (canonical_scope, canonical_name) = match tr.resolve_peek(env) {
                        Some(r) => (
                            r.canonical_scope.clone(),
                            env.canonical_typedef_name(&r, &tr.name),
                        ),
                        None => (
                            fallback_scope.clone(),
                            Path::basename(&tr.name.0).unwrap_or(&tr.name.0).into(),
                        ),
                    };
                    env.push_type_ref(crate::ide::TypeRefSite {
                        pos,
                        ori: ori.clone(),
                        scope: tr.scope.clone(),
                        name: tr.name.clone(),
                        canonical_scope,
                        canonical_name,
                    });
                }
                for p in tr.params.iter() {
                    p.record_ide_refs(env, fallback_scope);
                }
            }
            Type::TVar(tv) => {
                if let Some(t) = tv.binding() {
                    t.record_ide_refs(env, fallback_scope);
                }
            }
            t => t.for_each_child(&mut |c| c.record_ide_refs(env, fallback_scope)),
        })
    }

    pub fn boolean() -> Self {
        Self::Primitive(Typ::Bool.into())
    }

    /// A `Bottom` anywhere in the type's own structure (fn signatures
    /// and references are leaves): the diagnostic for `_` written in
    /// type position where a wildcard was meant.
    pub fn has_bottom(&self) -> bool {
        ensure_sufficient(|| {
            self.with_deref(|t| match t {
                Some(Type::Bottom) => true,
                None | Some(Type::Fn(_)) => false,
                Some(t) => t
                    .try_for_each_child(&mut |c| match c.has_bottom() {
                        true => ControlFlow::Break(()),
                        false => ControlFlow::Continue(()),
                    })
                    .is_break(),
            })
        })
    }

    /// Whether this type is a function type through bindings and typedef
    /// names: a formal so typed is a callback formal however it is
    /// written. Only looks: it fills no resolution cell and binds nothing.
    pub fn is_function(&self, env: &Env) -> bool {
        ensure_sufficient(|| match self.deref_cloned() {
            Some(Type::Fn(_)) => true,
            Some(r @ Type::Ref(_)) => {
                r.lookup_ref_probe(env).is_some_and(|(_, t)| t.is_function(env))
            }
            _ => false,
        })
    }

    /// The open members of the union `t` this reaches as it reaches an
    /// open cell, where this is a predicate: a union meets one only where
    /// each member does.
    fn open_members(&self, env: &Env, t: &Type) -> SmallVec<[TVar; 2]> {
        match (self, t.deref_cloned()) {
            (Type::Bound(_), Some(Type::Set(ref ms))) => {
                ms.iter().filter_map(|m| m.open_cell(env)).collect()
            }
            _ => SmallVec::new(),
        }
    }

    /// The open cell this type is: an unbound variable, or one bound to
    /// another type that is, through typedef names. Fills nothing.
    pub(crate) fn open_cell(&self, env: &Env) -> Option<TVar> {
        ensure_sufficient(|| match self {
            Self::TVar(tv) => match tv.binding() {
                None => Some(tv.clone()),
                Some(t) => t.open_cell(env),
            },
            Self::Ref(_) => {
                self.lookup_ref_probe(env).and_then(|(_, t)| t.open_cell(env))
            }
            _ => None,
        })
    }

    /// The dereferenced type, cloned; `None` for an unbound cell.
    pub fn deref_cloned(&self) -> Option<Self> {
        self.with_deref(|t| t.cloned())
    }

    /// `f` over this type with bound cells and filled applications
    /// looked through; `None` for an open cell. `f` runs while the read
    /// guard of every cell on the chain is held: an `f` (or a walk it
    /// starts) that writes one of those cells deadlocks.
    pub fn with_deref<R, F: FnOnce(Option<&Self>) -> R>(&self, f: F) -> R {
        match self {
            // A filled application is its filled type to every walk.
            Self::App(c, a) => match Self::app_filled(c, a) {
                Some(filled) => ensure_sufficient(|| filled.with_deref(f)),
                None => f(Some(self)),
            },
            Self::Hole | Self::Bound(_) => f(Some(self)),
            Self::Bottom
            | Self::Abstract { .. }
            | Self::Any
            | Self::Primitive(_)
            | Self::Fn(_)
            | Self::Set(_)
            | Self::Error(_)
            | Self::Array(_)
            | Self::List(_)
            | Self::ByRef(..)
            | Self::Tuple(_)
            | Self::Struct(_)
            | Self::Variant(_, _, _)
            | Self::Ref(_)
            | Self::Map { .. } => f(Some(self)),
            Self::TVar(tv) => {
                let mut cell = tv.cell();
                loop {
                    let next = match &cell.read().binding {
                        Some(Self::TVar(next)) => next.cell(),
                        _ => break,
                    };
                    cell = next;
                }
                match cell.read().binding.as_ref() {
                    Some(t) => ensure_sufficient(|| t.with_deref(f)),
                    None => f(None),
                }
            }
        }
    }

    /// A predicate conjunct: a bound a type passes or fails, never a type
    /// a cell binds to. Exhaustive, so a new variant is decided here.
    pub fn is_predicate(&self) -> bool {
        match self {
            Type::Bound(_) => true,
            Type::Bottom
            | Type::Any
            | Type::Hole
            | Type::Primitive(_)
            | Type::Ref(_)
            | Type::Fn(_)
            | Type::Set(_)
            | Type::TVar(_)
            | Type::Error(_)
            | Type::Array(_)
            | Type::List(_)
            | Type::ByRef(..)
            | Type::Tuple(_)
            | Type::Struct(_)
            | Type::Variant(..)
            | Type::Map { .. }
            | Type::Abstract { .. }
            | Type::App(..) => false,
        }
    }

    /// A bound's conjunct: a trait or a predicate itself, or a type
    /// holding neither a hole nor a trait, which only a parameter's type
    /// may be.
    pub fn check_bound(&self, env: &Env) -> Result<()> {
        match self {
            Type::Ref(tr) if let Some(tid) = env.trait_of_ref(tr) => {
                tr.check_trait_bound_params(env, tid)
            }
            t if t.is_predicate() => Ok(()),
            t => t.rewrite_trait_args(env).map(|_| ()),
        }
    }

    /// A trait named as a parameter's type (`fn(s: Read)`) becomes a
    /// fresh bounded quantifier `fn<'s: Read>(s: 's)` named `#s`; a
    /// trait anywhere else is an error. A function type with quantifiers
    /// of its own is refused ([`QUANTIFIED_FN`]): only a declared
    /// signature's top has them ([`Self::rewrite_declared_args`]).
    /// Returns the rewritten type.
    pub fn rewrite_trait_args(&self, env: &Env) -> Result<Type> {
        self.rewrite_written(env, false)
    }

    /// [`Self::rewrite_trait_args`] over a declared signature (an
    /// interface `val`, a trait method), whose own quantifiers at its top
    /// are its scheme's, which each use picks.
    pub fn rewrite_declared_args(&self, env: &Env) -> Result<Type> {
        let out = self.rewrite_written(env, true)?;
        let mut res = Ok(());
        out.for_each_written_name(&mut |tr| {
            if res.is_ok() {
                res = tr.check_application(env);
            }
        });
        res?;
        Ok(out)
    }

    /// The trait a name of this written type means, outside every
    /// variable's bounds: none where the type was written below the
    /// trait ([`Self::rewrite_trait_args`]).
    pub fn trait_as_type(&self, env: &Env) -> Option<ModPath> {
        ensure_sufficient(|| match self {
            Type::Ref(tr) if env.trait_of_ref(tr).is_some() => Some(tr.name.clone()),
            Type::Ref(tr) => tr.params.iter().find_map(|p| p.trait_as_type(env)),
            Type::TVar(_) => None,
            Type::Fn(ft) => {
                let FnType { args, vargs, rtype, throws, .. } = &**ft;
                // XCR gemini for gemini: [bug/high] `Type::trait_as_type` checks
                // `FnType` parameter, `vargs`, `rtype`, and `throws` types but omits
                // `FnArgKind::own_default` (`DefaultType::Of`). A trait named above its
                // declaration as an optional label's default type (such as `fn(?#d: 'a
                // = Tr, x: i64) -> 'a`) therefore escapes `defer_written_names` and
                // `Pending::Written`, passing `--check` as a first-class type until
                // elaboration fails in `typecheck1` (`ELAB-AUDIT`). Chain
                // `args.iter().filter_map(|a| a.kind.own_default())` into the `FnType`
                // parts checked by `Type::trait_as_type`. probe:
                // design/review-2026-12-12/repro/t-fntyp-trait-as-type-own-default.gx
                // (t-fntyp-07)
                // 2026-12-13 gemini: Chained own_default into Type::trait_as_type
                // FnType parts; pinned in
                // lang::cr_types::trait_as_type_in_optional_label_default_refused
                let parts = args
                    .iter()
                    .map(|a| &a.typ)
                    .chain(args.iter().filter_map(|a| a.kind.own_default()))
                    .chain(vargs.iter());
                parts.chain([rtype, throws]).find_map(|t| t.trait_as_type(env))
            }
            t => {
                let mut found = None;
                t.for_each_child(&mut |c| {
                    if found.is_none() {
                        found = c.trait_as_type(env)
                    }
                });
                found
            }
        })
    }

    /// Refuse a function type with quantifiers of its own, written or a
    /// trait as a parameter's type, anywhere in a written type that
    /// [`Self::rewrite_trait_args`] does not read (a catch's annotation, a
    /// cast's target, a type test).
    pub fn refuse_quantified_fns(&self, env: &Env) -> Result<()> {
        let mut found = false;
        let _ = self.try_for_each_written_fn(&mut |ft| {
            found = !ft.quantifiers.is_empty()
                || ft.args.iter().any(
                    |a| matches!(&a.typ, Type::Ref(tr) if env.trait_of_ref(tr).is_some()),
                );
            match found {
                true => ControlFlow::Break(()),
                false => ControlFlow::Continue(()),
            }
        });
        match found {
            true => bail!("{QUANTIFIED_FN}"),
            false => Ok(()),
        }
    }

    fn try_for_each_written_fn(
        &self,
        f: &mut impl FnMut(&FnType) -> ControlFlow<()>,
    ) -> ControlFlow<()> {
        ensure_sufficient(|| {
            if let Type::Fn(ft) = self {
                f(ft)?;
            }
            self.try_for_each_child(&mut |c| c.try_for_each_written_fn(f))
        })
    }

    fn rewrite_written(&self, env: &Env, scheme: bool) -> Result<Type> {
        if self.holes() > 0 {
            bail!(
                "'_ is the hole of a constructor trait's implementation target \
                 (`impl Collection for Array<'_>`); it is not a type"
            )
        }
        Ok(self.rewrite_trait_args_int(env, scheme)?.unwrap_or_else(|| self.clone()))
    }

    /// The rewrite of what changed; `None` for a type it leaves alone.
    fn rewrite_trait_args_int(&self, env: &Env, scheme: bool) -> Result<Option<Type>> {
        ensure_sufficient(|| self.rewrite_trait_args_inner(env, scheme))
    }

    fn rewrite_trait_args_inner(&self, env: &Env, scheme: bool) -> Result<Option<Type>> {
        match self {
            Type::Ref(tr) if env.trait_of_ref(tr).is_some() => bail!(
                "trait {} used as a type: a trait is a bound — write it as a \
                 parameter's type (`fn(x: {})`) or a quantifier's (`fn<'a: {}>`)",
                tr.name,
                tr.name,
                tr.name
            ),
            Type::Fn(ft) => {
                if !scheme && !ft.quantifiers.is_empty() {
                    bail!("{QUANTIFIED_FN}")
                }
                for (_, c) in ft.constraint_view().iter() {
                    c.check_bound(env)?;
                }
                let mut quantifiers: LPooled<Vec<ArcStr>> =
                    ft.quantifiers.iter().cloned().collect();
                let mut changed = false;
                let mut part = |t: &Type| -> Result<Type> {
                    Ok(match t.rewrite_trait_args_int(env, false)? {
                        Some(r) => {
                            changed = true;
                            r
                        }
                        None => t.clone(),
                    })
                };
                let mut args: LPooled<Vec<FnArgType>> = LPooled::take();
                let mut params_changed = false;
                for (i, a) in ft.args.iter().enumerate() {
                    let typ = match &a.typ {
                        Type::Ref(tr) if env.settled_trait_of_ref(tr)?.is_some() => {
                            let base: ArcStr = match a.name() {
                                Some(n) => format_compact!("#{n}").as_str().into(),
                                None => format_compact!("#arg{i}").as_str().into(),
                            };
                            let name = Type::fresh_trait_quantifier(base, |n| {
                                quantifiers.iter().any(|q| &**q == n)
                            });
                            let tv = TVar::empty_generic(name.clone());
                            tv.add_cell_constraint(Type::Ref(Gc::new(tr.unapplied())));
                            let t = match &Type::trait_param(env, tv, tr)? {
                                Type::App(c, elem) if !tr.params.is_empty() => {
                                    Type::App(c.clone(), Gc::new(part(elem)?))
                                }
                                // a fn type's element is a quantifier, copied per call
                                Type::App(c, _) => {
                                    let elem = Type::elem_name(&name);
                                    quantifiers.push(elem.clone());
                                    let elem = Type::TVar(TVar::empty_generic(elem));
                                    Type::App(c.clone(), Gc::new(elem))
                                }
                                t => t.clone(),
                            };
                            quantifiers.push(name);
                            params_changed = true;
                            t
                        }
                        t => part(t)?,
                    };
                    let kind = match &a.kind {
                        FnArgKind::Labeled {
                            name,
                            default: Some(DefaultType::Of(d)),
                        } => FnArgKind::Labeled {
                            name: name.clone(),
                            default: Some(DefaultType::Of(part(d)?)),
                        },
                        kind => kind.clone(),
                    };
                    args.push(FnArgType { kind, typ });
                }
                let vargs = ft.vargs.as_ref().map(|t| part(t)).transpose()?;
                let rtype = part(&ft.rtype)?;
                let throws = part(&ft.throws)?;
                let ctors = ctor_quantifiers(ft, env);
                if !scheme && !quantifiers.is_empty() {
                    bail!("{QUANTIFIED_FN}")
                }
                if !changed && !params_changed && ctors.is_empty() {
                    return Ok(None);
                }
                quantifiers.extend(ctors.iter().map(|(q, _)| Type::elem_name(q)));
                let ft = FnType {
                    args: GcSlice::from_iter(args.drain(..)),
                    vargs,
                    rtype,
                    throws,
                    explicit_throws: ft.explicit_throws,
                    quantifiers: Arc::from_iter(quantifiers.drain(..)),
                    lambda_ids: ft.lambda_ids.clone(),
                };
                if ctors.is_empty() {
                    return Ok(Some(Type::Fn(Gc::new(ft))));
                }
                let ft =
                    ft.cow_walk(|t| t.apply_ctor_quantifiers_int(&ctors)).unwrap_or(ft);
                Ok(Some(Type::Fn(Gc::new(ft))))
            }
            t => {
                let mut err = None;
                let r =
                    t.cow_children(&mut |c| match c.rewrite_trait_args_int(env, false) {
                        Ok(r) => r,
                        Err(e) => {
                            err = Some(e);
                            None
                        }
                    });
                match err {
                    Some(e) => Err(e),
                    None => Ok(r),
                }
            }
        }
    }

    pub fn scope_refs(&self, scope: &ModPath) -> Type {
        let mut copies: LPooled<AHashMap<usize, TVar>> = LPooled::take();
        self.scope_refs_with(scope, &mut copies)
    }

    /// [`Self::scope_refs`] over `copies`, shared with the other parts of
    /// one type.
    #[doc(hidden)]
    pub fn scope_refs_with(
        &self,
        scope: &ModPath,
        copies: &mut AHashMap<usize, TVar>,
    ) -> Type {
        let mut copies = Copies::Cells(copies);
        self.scope_refs_int(Some(scope), &mut copies).unwrap_or_else(|| self.clone())
    }

    /// [`Self::scope_refs`] where same-named variables are one variable:
    /// a name `names` holds is that variable, and any other is copied once
    /// and goes into `names`. A nested fn type's own quantifiers are its own.
    pub fn scope_refs_named(
        &self,
        scope: &ModPath,
        names: &mut AHashMap<ArcStr, TVar>,
    ) -> Type {
        let mut copies = Copies::Names(names, LPooled::take());
        self.scope_refs_int(Some(scope), &mut copies).unwrap_or_else(|| self.clone())
    }

    /// [`Self::scope_refs_named`] where the type's names stay as they
    /// were scoped.
    pub fn named_in(&self, names: &mut AHashMap<ArcStr, TVar>) -> Type {
        let mut copies = Copies::Names(names, LPooled::take());
        self.scope_refs_int(None, &mut copies).unwrap_or_else(|| self.clone())
    }

    /// `None` when no `Ref` or `TVar` is beneath; a `Ref` takes `scope`
    /// where there is one.
    pub(super) fn scope_refs_int(
        &self,
        scope: Option<&ModPath>,
        copies: &mut Copies,
    ) -> Option<Type> {
        #[cfg(test)]
        fntyp::TVAR_WALK_STEPS.with(|c| c.set(c.get() + 1));
        ensure_sufficient(|| self.scope_refs_int_inner(scope, copies))
    }

    fn scope_refs_int_inner(
        &self,
        scope: Option<&ModPath>,
        copies: &mut Copies,
    ) -> Option<Type> {
        match self {
            Type::TVar(tv) => {
                if let Some(copy) = copies.get(tv) {
                    // a bound written at any occurrence of a name is the
                    // variable's
                    if let Copies::Names(_, met) = copies
                        && met.insert(tv.cell_addr())
                        && !copy.same_cell(tv)
                    {
                        let cons: SmallVec<[Type; 1]> =
                            tv.cell().read().above.declared().into();
                        for c in cons.iter() {
                            let c = c
                                .scope_refs_int(scope, copies)
                                .unwrap_or_else(|| c.clone());
                            copy.add_cell_constraint(c)
                        }
                    }
                    return Some(Type::TVar(copy));
                }
                let (bound, cons) = {
                    let cell = tv.cell();
                    let cell = cell.read();
                    (
                        cell.binding.clone(),
                        SmallVec::<[Type; 1]>::from(cell.above.declared()),
                    )
                };
                let fresh = tv.fresh_copy();
                copies.insert(tv, fresh.clone());
                if let Copies::Names(_, met) = copies {
                    met.insert(tv.cell_addr());
                }
                if let Some(typ) = bound {
                    fresh.bind(typ.scope_refs_int(scope, copies).unwrap_or(typ))
                }
                // The re-minted cell keeps the conjunction (an annotated
                // bound lives only there).
                for c in cons.iter() {
                    let c = c.scope_refs_int(scope, copies).unwrap_or_else(|| c.clone());
                    fresh.add_cell_constraint(c);
                }
                Some(Type::TVar(fresh))
            }
            Type::Ref(tr) => {
                let params = GcSlice::from_iter(tr.params.iter().map(|t| {
                    t.scope_refs_int(scope, copies).unwrap_or_else(|| t.clone())
                }));
                let scope = scope.unwrap_or(&tr.scope).clone();
                Some(Type::Ref(Gc::new(tr.with_scope(scope, params))))
            }
            Type::Fn(ft) => Some(Type::Fn(Gc::new(ft.scope_refs_in(scope, copies)))),
            t => t.cow_children(&mut |c| c.scope_refs_int(scope, copies)),
        }
    }

    /// A unification view of this type with every `Any` leaf replaced
    /// by a throwaway TVar, sharing the existing cells so bindings made
    /// through the view land in the original. Select's arm typecheck
    /// unifies pattern predicates through it: `T.contains(Any)` is
    /// false, which would stop the walk at a `_` slot before later
    /// slots' binds narrowed.
    pub fn any_as_tvar(&self) -> Type {
        self.any_as_tvar_int().unwrap_or_else(|| self.clone())
    }

    /// `None` when no `Any` is beneath. `Ref`/`Abstract` params and
    /// `Fn` signatures are leaves: the select arm walk never descends
    /// them.
    fn any_as_tvar_int(&self) -> Option<Type> {
        ensure_sufficient(|| match self {
            Type::Any => Some(Type::empty_tvar()),
            Type::Ref(_) | Type::Fn(_) | Type::Abstract { .. } => None,
            t => t.cow_children(&mut |c| c.any_as_tvar_int()),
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

/// The declared quantifiers of `ft` bounded by constructor traits alone,
/// each with an element of its own ([`Type::apply_ctor_quantifiers`]).
fn ctor_quantifiers(ft: &FnType, env: &Env) -> LPooled<Vec<(ArcStr, Type)>> {
    let mut out: LPooled<Vec<(ArcStr, Type)>> = LPooled::take();
    if ft.quantifiers.is_empty() {
        return out;
    }
    let mut named: LPooled<AHashMap<ArcStr, TVar>> = LPooled::take();
    ft.collect_tvars(&mut named);
    for q in ft.quantifiers.iter() {
        let Some(tv) = named.get(q) else { continue };
        let cons = tv.cell_above();
        if !tv.is_bound()
            && !cons.is_empty()
            && cons.iter().all(|c| Type::is_ctor_trait_bound(env, c))
        {
            out.push((q.clone(), Type::TVar(TVar::empty_generic(Type::elem_name(q)))));
        }
    }
    out
}

/// What a written name means ([`TypeRef::means`]).
#[doc(hidden)]
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum NameMeans {
    Type,
    Trait,
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::{
        SourcePosition,
        env::Env,
        expr::{ModPath, Origin, TypeDefBody, parser::parse_type},
    };
    use arcstr::literal;
    use std::hash::{Hash, Hasher};

    fn def_type(env: &mut Env, name: &str, params: &[&str], body: &str) {
        let mut pvars: SmallVec<[(TVar, Option<Type>); 4]> = params
            .iter()
            .map(|p| (TVar::empty_generic(ArcStr::from(*p)), None))
            .collect();
        let mut known: AHashMap<ArcStr, Type> = pvars
            .iter()
            .map(|(tv, _)| (tv.name.clone(), Type::TVar(tv.clone())))
            .collect();
        let mut t = parse_type(body).unwrap().scope_refs(&ModPath::root());
        if !known.is_empty() {
            t = t.replace_tvars(&known);
        }
        let params: Arc<[(TVar, Option<Type>)]> = Arc::from_iter(pvars.drain(..));
        known.clear();
        env.deftype(
            &ModPath::root(),
            &ArcStr::from(name),
            params,
            &TypeDefBody::Alias(t),
            true,
            None,
            SourcePosition::default(),
            SourcePosition::default(),
            Arc::new(Origin::default()),
        )
        .unwrap();
    }

    fn pair_dag(depth: usize, wrap_ref: bool) -> (Env, Type) {
        let mut env = Env::default();
        if wrap_ref {
            def_type(&mut env, "P", &["a", "b"], "('a, 'b)");
        }
        let mut cur = Type::Primitive(Typ::I64.into());
        for _ in 0..depth {
            cur = if wrap_ref {
                let r = TypeRef::synthetic(
                    ModPath::root(),
                    ModPath::from(["P"]),
                    GcSlice::from_iter([cur.clone(), cur]),
                );
                let _ = r.resolve_in(&env);
                Type::Ref(Gc::new(r))
            } else {
                Type::Tuple(GcSlice::from_iter([cur.clone(), cur]))
            };
        }
        (env, cur)
    }

    #[test]
    fn type_hash_eq_ord_and_named_defs_scale_linearly_on_shared_dags() {
        for wrap_ref in [false, true] {
            let (_env, t0) = pair_dag(36, wrap_ref);
            let (_, t1) = pair_dag(36, wrap_ref);
            let mut h0 = ahash::AHasher::default();
            let mut h1 = ahash::AHasher::default();
            t0.hash(&mut h0);
            t1.hash(&mut h1);
            assert_eq!(h0.finish(), h1.finish());
            assert_eq!(t0, t1);
            assert_eq!(t0.cmp(&t1), Ordering::Equal);
            let mut cells = AHashSet::default();
            let mut defs = AHashMap::default();
            t0.named_defs(&mut cells, &mut defs);
            assert_eq!(defs.is_empty(), !wrap_ref);
            let mut tcells = AddrSet::default();
            let mut traits = SmallVec::new();
            t0.named_traits(&mut tcells, &mut traits);
            assert!(traits.is_empty());
        }
    }

    #[test]
    fn chain_error_type_handles_deep_errchain_alias_chain() {
        let mut env = Env::default();
        let core = ModPath::from(["core"]);
        env.lexical.modules.insert_cow(core.clone());
        let p = TVar::empty_generic(literal!("e"));
        let mut known = AHashMap::default();
        known.insert(literal!("e"), Type::TVar(p.clone()));
        let ec_body = parse_type(
            "Array<{ error: 'e, origin: string, pos: { col: i32, line: i32 } }>",
        )
        .unwrap()
        .replace_tvars(&known);
        env.deftype(
            &core,
            &literal!("ErrChain"),
            Arc::from_iter([(p, None)]),
            &TypeDefBody::Alias(ec_body),
            true,
            None,
            SourcePosition::default(),
            SourcePosition::default(),
            Arc::new(Origin::default()),
        )
        .unwrap();
        def_type(&mut env, "E0", &[], "core::ErrChain<i64>");
        let depth = 3000;
        for i in 1..=depth {
            def_type(
                &mut env,
                &format!("E{i}"),
                &[],
                &format!("core::ErrChain<E{}>", i - 1),
            );
        }
        let top = parse_type(&format!("E{depth}")).unwrap().scope_refs(&ModPath::root());
        assert!(top.chain_error_type(&env).unwrap().is_some());
    }

    #[test]
    fn tvar_claim_handles_deep_feeder_chain_without_overflow() {
        let owner = crate::LambdaId::new();
        let deep = tvar::Level::Def { depth: 2, owner };
        let vars: Vec<TVar> = (0..3000)
            .map(|i| {
                let tv = TVar::empty_named(ArcStr::from(format!("v{i}")));
                tv.set_level(deep);
                tv
            })
            .collect();
        for i in 0..vars.len() - 1 {
            vars[i].add_lower(Type::TVar(vars[i + 1].clone()));
        }
        vars[0].claim(tvar::Level::Top);
        assert_eq!(vars.last().unwrap().level(), tvar::Level::Top);
    }

    #[test]
    fn readoff_and_fntyp_and_regular_key_scale_linearly_on_shared_dags() {
        let (env, dag) = pair_dag(30, false);
        let tv = TVar::empty_named(literal!("x"));
        let mut cur = Type::TVar(tv.clone());
        for _ in 0..30 {
            cur = Type::Tuple(GcSlice::from_iter([cur.clone(), cur]));
        }
        let ft = FnType {
            args: GcSlice::from_iter([FnArgType {
                kind: FnArgKind::Positional { name: Some(literal!("a")) },
                typ: cur.clone(),
            }]),
            rtype: cur.clone(),
            throws: Type::Bottom,
            ..FnType::default()
        };
        let named = ft.name_auto_variables(&[]);
        assert_eq!(named.args.len(), 1);
        let frozen = cur.frozen(&env);
        let _ = regular::key(&[dag]);
        let _ = regular::key(&[frozen]);
        let _ = Type::Fn(Gc::new(ft)).read_off(&[]);
    }

    #[test]
    fn take_row_refuses_cyclic_binding_unconditionally() {
        let tv = TVar::empty_named(literal!("f"));
        let cyc = Type::Fn(Gc::new(FnType {
            args: GcSlice::from_iter([FnArgType {
                kind: FnArgKind::Labeled {
                    name: literal!("d"),
                    default: Some(DefaultType::Of(Type::TVar(tv.clone()))),
                },
                typ: Type::Any,
            }]),
            rtype: Type::Primitive(Typ::I64.into()),
            throws: Type::Bottom,
            ..FnType::default()
        }));
        assert!(!bounds::take(&Type::TVar(tv), &cyc));
    }

    #[test]
    fn holds_function_skolemizes_outer_quantifiers_and_checks_escape() {
        let env = Env::default();
        let poly = parse_type("fn<'a: Any>(x: 'a) -> 'a").unwrap();
        let mono = parse_type("fn(x: i64) -> i64").unwrap();
        assert!(holds::holds(&env, &mono, &poly).unwrap());
        assert!(!holds::holds(&env, &poly, &mono).unwrap());
        let a = TVar::empty_generic(literal!("a"));
        let b = TVar::empty_generic(literal!("b"));
        let inner_ret_a = Type::Fn(Gc::new(FnType {
            args: GcSlice::from_iter([FnArgType {
                kind: FnArgKind::Positional { name: Some(literal!("x")) },
                typ: Type::TVar(b.clone()),
            }]),
            rtype: Type::TVar(a.clone()),
            throws: Type::Bottom,
            quantifiers: Arc::from_iter([literal!("b")]),
            ..FnType::default()
        }));
        let inner_ret_b = Type::Fn(Gc::new(FnType {
            args: GcSlice::from_iter([FnArgType {
                kind: FnArgKind::Positional { name: Some(literal!("x")) },
                typ: Type::TVar(b.clone()),
            }]),
            rtype: Type::TVar(b),
            throws: Type::Bottom,
            quantifiers: Arc::from_iter([literal!("b")]),
            ..FnType::default()
        }));
        let mk_outer = |cb: Type| {
            Type::Fn(Gc::new(FnType {
                args: GcSlice::from_iter([FnArgType {
                    kind: FnArgKind::Positional { name: Some(literal!("f")) },
                    typ: cb,
                }]),
                rtype: Type::TVar(a.clone()),
                throws: Type::Bottom,
                quantifiers: Arc::from_iter([literal!("a")]),
                ..FnType::default()
            }))
        };
        assert!(
            !holds::holds(&env, &mk_outer(inner_ret_a), &mk_outer(inner_ret_b)).unwrap()
        );
    }

    #[test]
    fn find_impl_defers_open_free_receiver() {
        let env = Env::default();
        let tid = CoreTrait::Eq.id();
        let open = Type::Tuple(GcSlice::from_iter([
            Type::Primitive(Typ::I64.into()),
            Type::TVar(TVar::empty_named(literal!("a"))),
        ]));
        assert!(contains::find_impl(&env, tid, &open).unwrap().is_none());
    }

    #[test]
    fn regular_cache_not_persisted_when_expansive_touches_abstract() {
        let mut env = Env::default();
        let body = TypeDefBody::Abstract(Some(Type::Primitive(Typ::I64.into())));
        env.deftype(
            &ModPath::root(),
            &literal!("Tok"),
            Arc::from_iter([]),
            &body,
            true,
            None,
            SourcePosition::default(),
            SourcePosition::default(),
            Arc::new(Origin::default()),
        )
        .unwrap();
        def_type(&mut env, "Wrap", &[], "Tok");
        let wrap =
            env.lexical.typedefs.get(&ModPath::root()).unwrap().get("Wrap").unwrap();
        assert!(wrap.def.regular.get().is_none());
    }
}
