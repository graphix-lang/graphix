use super::{
    DefaultType, FnArgKind, FnType, MapType, Mutability, NormKey, ResolvedRef, TVar,
    Type, TypeDefId, TypeRef,
};
use crate::{TypArc, TypSlice, env::Env, stack::ensure_sufficient};
use ahash::{AHashMap, AHashSet};
use arcstr::ArcStr;
use nohash::IntMap;
use poolshark::{IsoPoolable, local::LPooled};
use smallvec::SmallVec;
use std::{
    cell::OnceCell,
    collections::hash_map::Entry,
    hash::{Hash, Hasher},
    mem,
    ops::{Deref, DerefMut},
    sync,
};
use triomphe::Arc;

pub(crate) struct AndAc(pub(crate) bool);

impl FromIterator<bool> for AndAc {
    fn from_iter<T: IntoIterator<Item = bool>>(iter: T) -> Self {
        AndAc(iter.into_iter().all(|b| b))
    }
}

impl Type {
    /// What a rewrite keys the nodes it rebuilds by: a composite's content
    /// allocation (its low bits telling apart the kinds and reference
    /// mutability that can wrap one allocation) paired with the extra word
    /// that distinguishes nodes over one slice (a variant's tag, an abstract
    /// type's id); `None` for leaves, vars, tags/abstracts with no parameters,
    /// and `App`.
    #[inline]
    pub(crate) fn part_key(&self) -> Option<NodeKey> {
        const _: () = assert!(align_of::<Type>() >= 8);
        match self {
            Type::Set(a) => Some(((**a).as_ptr().addr(), 0)),
            Type::Tuple(a) => Some(((**a).as_ptr().addr() | 1, 0)),
            Type::Variant(tag, a, _) if !a.is_empty() => {
                Some(((**a).as_ptr().addr() | 2, tag.as_ptr().addr()))
            }
            Type::Abstract { id, params: a } if !a.is_empty() => {
                Some(((**a).as_ptr().addr() | 3, id.0 as usize))
            }
            Type::Struct(a) => Some(((**a).as_ptr().addr(), 0)),
            Type::Fn(f) => Some(((&**f as *const FnType).addr(), 0)),
            Type::Array(a) => Some(((&**a as *const Type).addr(), 0)),
            Type::List(a) => Some(((&**a as *const Type).addr() | 1, 0)),
            Type::Error(a) => Some(((&**a as *const Type).addr() | 2, 0)),
            Type::ByRef(Mutability::Shared, a) => {
                Some(((&**a as *const Type).addr() | 3, 0))
            }
            Type::ByRef(Mutability::Mut, a) => {
                Some(((&**a as *const Type).addr() | 4, 0))
            }
            Type::Map(m) => Some(((&**m as *const MapType).addr(), 0)),
            Type::Ref(r) if !r.params.is_empty() => Some((TypArc::as_ptr(r).addr(), 0)),
            _ => None,
        }
    }

    /// What a walk that remembers answers about shared nodes keys one by:
    /// a var's monotonic id, a settled node's or reference's allocation, or
    /// [`Self::part_key`] for composites.
    #[inline]
    pub fn node_key(&self) -> Option<NodeKey> {
        match self {
            Type::TVar(tv) => Some((tv.cell_addr(), 0)),
            Type::Rigid(r) => Some((r.slot_addr(), 0)),
            Type::Scheme(sr) => Some((sr.slot_addr(), 0)),
            Type::Settled(s) => Some((s.addr(), 0)),
            Type::Ref(r) => Some((TypArc::as_ptr(r).addr(), 0)),
            t => t.part_key(),
        }
    }

    /// [`Self::param_key`], each named type applied to parameters under
    /// this one that `app` knows by two words of its own (the same for
    /// every application of one definition to the same parameters, and
    /// for no other) keyed by them: the key of a parameter nested deep is
    /// then short.
    pub(crate) fn param_key_with(&self, app: AppWords<'_>) -> ParamKey {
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
            Type::Param(name) => {
                let mut h = super::cmp::HashMemo::hasher();
                name.hash(&mut h);
                out.extend([24, h.finish() as usize]);
            }
            Type::Rigid(r) => out.extend([25, r.slot_addr()]),
            Type::Scheme(sr) => out.extend([28, sr.slot_addr()]),
            Type::Settled(s) => out.extend([27, s.addr()]),
            Type::Local(slot) => out.extend([26, *slot as usize]),
            Type::TVar(tv) => out.extend([5, tv.cell_addr()]),
            Type::Fn(f) if !f.quantifiers.is_empty() => {
                out.extend([6, TypArc::as_ptr(f).addr()])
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
                    bounds,
                    lambda_ids,
                } = &**f;
                let own = lambda_ids.own().map_or(0, |id| id.inner() as usize + 1);
                out.extend([23, own, args.len(), bounds.len()]);
                for (name, b) in bounds.iter() {
                    text_words(name, out);
                    b.key_words(out, walk);
                }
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
pub(crate) type AppWords<'a> = &'a mut dyn FnMut(&Type) -> Option<[usize; 2]>;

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
    pub(crate) fn app_key_with(&self, def: TypeDefId, app: AppWords<'_>) -> AppKey {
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
pub(crate) struct NodePairs {
    seen: u32,
    found: Option<LPooled<AHashMap<(NodeKey, NodeKey), (Type, Type)>>>,
}

impl NodePairs {
    pub(crate) const EAGER: u32 = 64;

    /// The key of the node pair `t0`, `t1`, when both are shared
    /// composites and the walk has grown past `EAGER`.
    #[inline]
    pub(crate) fn key(&mut self, t0: &Type, t1: &Type) -> Option<(NodeKey, NodeKey)> {
        if self.seen < Self::EAGER {
            self.seen += 1;
            return None;
        }
        match (t0, t1) {
            (Type::TVar(_), _) | (_, Type::TVar(_)) => None,
            _ => Some((t0.node_key()?, t1.node_key()?)),
        }
    }

    pub(crate) fn contains(&self, key: (NodeKey, NodeKey)) -> bool {
        self.found.as_ref().is_some_and(|f| f.contains_key(&key))
    }

    pub(crate) fn insert(&mut self, key: (NodeKey, NodeKey), t0: &Type, t1: &Type) {
        self.found
            .get_or_insert_with(LPooled::take)
            .insert(key, (t0.clone(), t1.clone()));
    }

    pub(crate) fn clear(&mut self) {
        if let Some(f) = &mut self.found {
            f.clear()
        }
    }
}

impl Type {
    /// Whether `self` and `other` are one shared node ([`Self::part_key`]).
    pub fn same_node(&self, other: &Type) -> bool {
        self.part_key().is_some_and(|k| other.part_key() == Some(k))
    }
}

/// Whether a node's [`NodeKey`] reads a heap allocation address that can be
/// recycled after drop (monotonic variable ids never reuse).
#[inline]
fn needs_pin(t: &Type) -> bool {
    !matches!(t, Type::TVar(_) | Type::Rigid(_) | Type::Scheme(_))
}

/// Visit set over shared [`Type`] nodes keyed by [`NodeKey`], holding each
/// heap-backed node alive until drop so no freed allocation can lend its
/// address to a later node. Monotonic ids (`TVar::cell_addr`,
/// `RigidRef::slot_addr`, `SchemeRef::slot_addr`, `SchemeGraph::graph_addr`)
/// share the key space via [`Self::insert_id`] without pinning.
#[derive(Default)]
pub struct PinnedNodeSet {
    seen: Lazy<AHashSet<NodeKey>>,
    pinned: Lazy<Vec<Type>>,
}

impl PinnedNodeSet {
    pub fn new() -> Self {
        Self::default()
    }

    /// Record `t` by [`Type::node_key`]; returns `true` if `t` should be
    /// visited (first visit or unkeyed leaf), `false` if already seen.
    #[inline]
    pub fn visit_node(&mut self, t: &Type) -> bool {
        let Some(k) = t.node_key() else { return true };
        if !self.seen.get_mut().insert(k) {
            return false;
        }
        if needs_pin(t) {
            self.pinned.get_mut().push(t.clone());
        }
        true
    }

    /// Record `t` by [`Type::part_key`]; returns `true` if `t` should be
    /// visited (first visit or non-composite), `false` if already seen.
    #[inline]
    pub fn visit_part(&mut self, t: &Type) -> bool {
        let Some(k) = t.part_key() else { return true };
        if !self.seen.get_mut().insert(k) {
            return false;
        }
        self.pinned.get_mut().push(t.clone());
        true
    }

    /// Record a monotonic id (`cell_addr`, `slot_addr`, `graph_addr`).
    #[inline]
    pub fn insert_id(&mut self, id: usize) -> bool {
        self.seen.get_mut().insert((id, 0))
    }

    #[inline]
    pub fn contains_id(&self, id: usize) -> bool {
        self.seen.get().is_some_and(|s| s.contains(&(id, 0)))
    }

    #[inline]
    pub fn contains_node(&self, t: &Type) -> bool {
        t.node_key().is_some_and(|k| self.seen.get().is_some_and(|s| s.contains(&k)))
    }

    #[inline]
    pub fn contains_part(&self, t: &Type) -> bool {
        t.part_key().is_some_and(|k| self.seen.get().is_some_and(|s| s.contains(&k)))
    }

    #[inline]
    pub fn pin(&mut self, t: &Type) {
        if needs_pin(t) {
            self.pinned.get_mut().push(t.clone());
        }
    }

    #[inline]
    pub fn clear(&mut self) {
        if let Some(s) = self.seen.0.as_mut() {
            s.clear();
        }
        if let Some(p) = self.pinned.0.as_mut() {
            p.clear();
        }
    }
}

/// Memo map over shared [`Type`] nodes keyed by [`NodeKey`], holding each
/// heap-backed key node alive until drop.
pub struct PinnedNodeMap<V: 'static> {
    map: Lazy<AHashMap<NodeKey, V>>,
    pinned: Lazy<Vec<Type>>,
}

impl<V: 'static> Default for PinnedNodeMap<V> {
    fn default() -> Self {
        Self { map: Lazy::new(), pinned: Lazy::new() }
    }
}

impl<V: 'static> PinnedNodeMap<V> {
    pub fn new() -> Self {
        Self::default()
    }

    #[inline]
    pub fn get_node(&self, t: &Type) -> Option<&V> {
        let k = t.node_key()?;
        self.map.get()?.get(&k)
    }

    #[inline]
    pub fn get_part(&self, t: &Type) -> Option<&V> {
        let k = t.part_key()?;
        self.map.get()?.get(&k)
    }

    #[inline]
    pub fn get_key(&self, k: NodeKey) -> Option<&V> {
        self.map.get()?.get(&k)
    }

    #[inline]
    pub fn get_id(&self, id: usize) -> Option<&V> {
        self.map.get()?.get(&(id, 0))
    }

    /// Insert `(id, 0) -> v` if absent, returning `None`; if already present,
    /// returns `Some(&existing)` without overwriting.
    #[inline]
    pub fn try_insert_id(&mut self, id: usize, v: V) -> Option<&V> {
        match self.map.get_mut().entry((id, 0)) {
            Entry::Vacant(e) => {
                e.insert(v);
                None
            }
            Entry::Occupied(e) => Some(e.into_mut()),
        }
    }

    /// Insert precomputed part key `k -> v` if absent (pinning `t`), returning
    /// `None`; if already present, returns `Some(&existing)` without overwriting.
    #[inline]
    pub fn try_insert_part_key(&mut self, k: NodeKey, t: &Type, v: V) -> Option<&V> {
        match self.map.get_mut().entry(k) {
            Entry::Vacant(e) => {
                self.pinned.get_mut().push(t.clone());
                e.insert(v);
                None
            }
            Entry::Occupied(e) => Some(e.into_mut()),
        }
    }

    #[inline]
    pub fn insert_part_key(&mut self, k: NodeKey, t: &Type, v: V) -> Option<V> {
        match self.map.get_mut().entry(k) {
            Entry::Occupied(mut e) => Some(e.insert(v)),
            Entry::Vacant(e) => {
                self.pinned.get_mut().push(t.clone());
                e.insert(v);
                None
            }
        }
    }

    #[inline]
    pub fn insert_node(&mut self, t: &Type, v: V) -> Option<V> {
        let k = t.node_key()?;
        match self.map.get_mut().entry(k) {
            Entry::Occupied(mut e) => Some(e.insert(v)),
            Entry::Vacant(e) => {
                if needs_pin(t) {
                    self.pinned.get_mut().push(t.clone());
                }
                e.insert(v);
                None
            }
        }
    }

    #[inline]
    pub fn insert_part(&mut self, t: &Type, v: V) -> Option<V> {
        let k = t.part_key()?;
        self.insert_part_key(k, t, v)
    }

    #[inline]
    pub fn insert_id(&mut self, id: usize, v: V) -> Option<V> {
        self.map.get_mut().insert((id, 0), v)
    }

    #[inline]
    pub fn remove_node(&mut self, t: &Type) -> Option<V> {
        let k = t.node_key()?;
        self.map.0.as_mut()?.remove(&k)
    }

    #[inline]
    pub fn clear(&mut self) {
        if let Some(m) = self.map.0.as_mut() {
            m.clear();
        }
        if let Some(p) = self.pinned.0.as_mut() {
            p.clear();
        }
    }
}

/// Pairwise visit set over shared [`Type`] nodes keyed by `(NodeKey, NodeKey)`,
/// holding each heap-backed node alive until drop.
#[derive(Default)]
pub struct PinnedPairSet {
    seen: Lazy<AHashSet<(NodeKey, NodeKey)>>,
    pinned: Lazy<Vec<Type>>,
}

impl PinnedPairSet {
    pub fn new() -> Self {
        Self::default()
    }

    #[inline]
    pub fn visit_nodes(&mut self, a: &Type, b: &Type) -> bool {
        let (Some(ka), Some(kb)) = (a.node_key(), b.node_key()) else {
            return true;
        };
        if !self.seen.get_mut().insert((ka, kb)) {
            return false;
        }
        if needs_pin(a) {
            self.pinned.get_mut().push(a.clone());
        }
        if needs_pin(b) {
            self.pinned.get_mut().push(b.clone());
        }
        true
    }

    #[inline]
    pub fn visit_parts(&mut self, a: &Type, b: &Type) -> bool {
        let (Some(ka), Some(kb)) = (a.part_key(), b.part_key()) else {
            return true;
        };
        if !self.seen.get_mut().insert((ka, kb)) {
            return false;
        }
        self.pinned.get_mut().push(a.clone());
        self.pinned.get_mut().push(b.clone());
        true
    }

    #[inline]
    pub fn clear(&mut self) {
        if let Some(s) = self.seen.0.as_mut() {
            s.clear();
        }
        if let Some(p) = self.pinned.0.as_mut() {
            p.clear();
        }
    }
}

/// Pairwise memo map over shared [`Type`] nodes keyed by `(NodeKey, NodeKey)`,
/// holding each heap-backed key node alive until drop.
pub struct PinnedPairMap<V: 'static> {
    map: Lazy<AHashMap<(NodeKey, NodeKey), V>>,
    pinned: Lazy<Vec<Type>>,
}

impl<V: 'static> Default for PinnedPairMap<V> {
    fn default() -> Self {
        Self { map: Lazy::new(), pinned: Lazy::new() }
    }
}

impl<V: 'static> PinnedPairMap<V> {
    pub fn new() -> Self {
        Self::default()
    }

    #[inline]
    pub fn get_nodes(&self, a: &Type, b: &Type) -> Option<&V> {
        let (ka, kb) = (a.node_key()?, b.node_key()?);
        self.map.get()?.get(&(ka, kb))
    }

    #[inline]
    pub fn get_parts(&self, a: &Type, b: &Type) -> Option<&V> {
        let (ka, kb) = (a.part_key()?, b.part_key()?);
        self.map.get()?.get(&(ka, kb))
    }

    #[inline]
    pub fn insert_nodes(&mut self, a: &Type, b: &Type, v: V) -> Option<V> {
        let (ka, kb) = (a.node_key()?, b.node_key()?);
        match self.map.get_mut().entry((ka, kb)) {
            Entry::Occupied(mut e) => Some(e.insert(v)),
            Entry::Vacant(e) => {
                if needs_pin(a) {
                    self.pinned.get_mut().push(a.clone());
                }
                if needs_pin(b) {
                    self.pinned.get_mut().push(b.clone());
                }
                e.insert(v);
                None
            }
        }
    }

    #[inline]
    pub fn insert_parts(&mut self, a: &Type, b: &Type, v: V) -> Option<V> {
        let (ka, kb) = (a.part_key()?, b.part_key()?);
        match self.map.get_mut().entry((ka, kb)) {
            Entry::Occupied(mut e) => Some(e.insert(v)),
            Entry::Vacant(e) => {
                self.pinned.get_mut().push(a.clone());
                self.pinned.get_mut().push(b.clone());
                e.insert(v);
                None
            }
        }
    }

    #[inline]
    pub fn clear(&mut self) {
        if let Some(m) = self.map.0.as_mut() {
            m.clear();
        }
        if let Some(p) = self.pinned.0.as_mut() {
            p.clear();
        }
    }
}

/// Visit set keyed by `(NodeKey, E)`, holding each heap-backed node alive until
/// drop.
pub struct PinnedKeySet<E: Eq + Hash + 'static> {
    seen: Lazy<AHashSet<(NodeKey, E)>>,
    pinned: Lazy<Vec<Type>>,
}

impl<E: Eq + Hash + 'static> Default for PinnedKeySet<E> {
    fn default() -> Self {
        Self { seen: Lazy::new(), pinned: Lazy::new() }
    }
}

impl<E: Eq + Hash + 'static> PinnedKeySet<E> {
    pub fn new() -> Self {
        Self::default()
    }

    #[inline]
    pub fn visit_node(&mut self, t: &Type, extra: E) -> bool {
        let Some(k) = t.node_key() else { return true };
        if !self.seen.get_mut().insert((k, extra)) {
            return false;
        }
        if needs_pin(t) {
            self.pinned.get_mut().push(t.clone());
        }
        true
    }

    #[inline]
    pub fn visit_part(&mut self, t: &Type, extra: E) -> bool {
        let Some(k) = t.part_key() else { return true };
        self.visit_part_key(k, t, extra)
    }

    #[inline]
    pub fn visit_part_key(&mut self, k: NodeKey, t: &Type, extra: E) -> bool {
        if !self.seen.get_mut().insert((k, extra)) {
            return false;
        }
        self.pinned.get_mut().push(t.clone());
        true
    }

    #[inline]
    pub fn insert_id(&mut self, id: usize, extra: E) -> bool {
        self.seen.get_mut().insert(((id, 0), extra))
    }

    #[inline]
    pub fn clear(&mut self) {
        if let Some(s) = self.seen.0.as_mut() {
            s.clear();
        }
        if let Some(p) = self.pinned.0.as_mut() {
            p.clear();
        }
    }
}

/// A `collect_tvars` walk's state: each node walked (`nodes` holds it, so
/// a normalized conjunct dropped mid-walk cannot lend its address to a
/// node never walked), one normal form for every conjunct it meets, so a
/// conjunct met again is the node walked before, and the quantifiers of
/// the signature it is in (`scope`, [`FnType::in_name_scope`]).
pub(crate) struct TVarsSeen {
    pub(crate) nodes: PinnedNodeSet,
    pub(super) norm: super::normalize::NormCx,
    pub(crate) scope: Option<LPooled<AHashSet<ArcStr>>>,
    pub(crate) conjuncts: LPooled<AHashSet<usize>>,
}

impl TVarsSeen {
    pub(crate) fn take() -> Self {
        Self {
            nodes: PinnedNodeSet::new(),
            norm: super::normalize::NormCx::take(),
            scope: None,
            conjuncts: LPooled::take(),
        }
    }

    /// Whether the walk passes the conjuncts of a variable named `name` at
    /// `addr`, visiting each variable's conjuncts at most once per walk. A
    /// signature's walk passes those of its own quantifiers alone: a variable
    /// declared outside it is its declarer's, whose bounds name its declarer's
    /// variables, never the signature's. A walk no signature encloses passes
    /// every variable's.
    pub(crate) fn passes(&self, name: &ArcStr) -> bool {
        self.scope.as_ref().is_none_or(|own| own.contains(name))
    }

    pub(crate) fn pass_conjunct(&mut self, name: &ArcStr, addr: usize) -> bool {
        self.passes(name) && self.conjuncts.insert(addr)
    }
}

/// A relation's question about two types, by their [`RefHist::ref_id`]s.
pub(crate) type RefPair = (Option<usize>, Option<usize>);

/// A walk's answer for a pair of types, kept with the pair, which holds
/// every address the pair's [`RefPair`] reads while the answer is kept.
pub(crate) struct Kept<A> {
    pub(crate) answer: A,
    _sides: (Type, Type),
}

impl<A> Kept<A> {
    pub(crate) fn new(answer: A, t0: &Type, t1: &Type) -> Self {
        Kept { answer, _sides: (t0.clone(), t1.clone()) }
    }
}

/// What a memo holds beside a key that reads a heap node's address
/// ([`Type::shared_identity`]), so no other node takes the address while
/// the key stands. Cell addresses are monotonic counters and never reuse.
pub(crate) enum Held {
    Cell,
    Node { _node: Type },
}

impl Held {
    pub(crate) fn of(t: &Type) -> Self {
        match t {
            Type::TVar(_) | Type::Param(_) => Held::Cell,
            t => Held::Node { _node: t.clone() },
        }
    }
}

/// A relation's cycle memo: ids for the types a walk meets, and
/// `inner`, the relation's own record of the pairs in progress.
/// A pooled container taken at its first write: most walks never
/// write theirs.
pub(crate) struct Lazy<T: IsoPoolable>(pub(super) Option<LPooled<T>>);

impl<T: IsoPoolable> Default for Lazy<T> {
    fn default() -> Self {
        Self::new()
    }
}

impl<T: IsoPoolable> Lazy<T> {
    pub(crate) fn new() -> Self {
        Self(None)
    }

    pub(crate) fn get(&self) -> Option<&T> {
        self.0.as_deref()
    }

    pub(crate) fn get_mut(&mut self) -> &mut T {
        self.0.get_or_insert_with(LPooled::take)
    }
}

pub(crate) struct RefHist<H: IsoPoolable> {
    /// Taken from the pool at the first write; `empty` answers reads before.
    inner: Option<LPooled<H>>,
    empty: OnceCell<H>,
    /// Definition key → the resolution it came from, pinned so the key
    /// is not reused.
    ref_defs: Lazy<AHashMap<TypeDefId, sync::Arc<ResolvedRef>>>,
    /// (Definition key, param list address) → the param list, pinned,
    /// and its application's id: a ref met again keeps its id.
    ref_nodes: Lazy<AHashMap<(TypeDefId, usize), (TypSlice<Type>, usize)>>,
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
    fixed_hashes: FixedHashes,
    next_id: usize,
}

/// The shape hashes a [`RefHist`] keeps for all its walks: those of the
/// shared nodes whose hash reads no cell, each node held.
pub(super) type FixedHashes = PinnedNodeMap<u64>;

/// A hash of `t`'s structure consistent with `union_identical`: a bound
/// cell is its binding, an open cell its cell (inside a function type,
/// whose identity pairs its cells, any open cell alike), a union's members
/// in any order.
pub(super) fn shape_hash(t: &Type, fixed: &mut FixedHashes) -> u64 {
    let mut memo =
        ShapeMemo { outside: PinnedNodeMap::new(), in_fn: PinnedNodeMap::new() };
    shape_hash_memo(t, false, &mut memo, fixed).0
}

/// The hashes one [`shape_hash`] took of shared nodes that read a cell,
/// by [`NodeKey`], those taken inside a function type apart.
struct ShapeMemo {
    outside: PinnedNodeMap<u64>,
    in_fn: PinnedNodeMap<u64>,
}

impl ShapeMemo {
    fn get(&self, in_fn: bool, t: &Type) -> Option<u64> {
        match in_fn {
            false => self.outside.get_node(t).copied(),
            true => self.in_fn.get_node(t).copied(),
        }
    }

    fn insert(&mut self, in_fn: bool, t: &Type, h: u64) {
        match in_fn {
            false => self.outside.insert_node(t, h),
            true => self.in_fn.insert_node(t, h),
        };
    }
}

/// [`shape_hash`], and whether it read no cell: each shared node hashed
/// once (`memo`, by [`NodeKey`]), and one that read no cell once for all
/// (`fixed`). `in_fn`: `t` is inside a function type.
fn shape_hash_memo(
    t: &Type,
    in_fn: bool,
    memo: &mut ShapeMemo,
    fixed: &mut FixedHashes,
) -> (u64, bool) {
    if let Some(&h) = fixed.get_node(t) {
        return (h, true);
    }
    if let Some(h) = memo.get(in_fn, t) {
        return (h, false);
    }
    let (h, cell_free) = shape_hash_node(t, in_fn, memo, fixed);
    if cell_free {
        fixed.insert_node(t, h);
    } else {
        memo.insert(in_fn, t, h);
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
            Type::Settled(s) => return (part(&s.typ, in_fn), false),
            Type::Rigid(r) => {
                let mut h = ahash::AHasher::default();
                (10u8, r.id()).hash(&mut h);
                return (h.finish(), true);
            }
            Type::Scheme(sr) => {
                if in_fn {
                    return (0, false);
                }
                let mut h = ahash::AHasher::default();
                (11u8, sr.slot_addr()).hash(&mut h);
                return (h.finish(), false);
            }
            t => node_hash(t, in_fn, true, &mut part),
        };
        (h, cell_free)
    })
}

/// The hash of an open cell that a hash of structure reads by its cell.
pub(crate) fn cell_hash(tv: &TVar) -> u64 {
    let mut h = ahash::AHasher::default();
    (0u8, tv.cell_addr()).hash(&mut h);
    h.finish()
}

/// The hash of the node `t`, no variable, from `part`'s hash of each of
/// its parts (`part` is told whether the part is inside a function type):
/// two nodes an identity of `setops` holds one, their parts hashed alike,
/// hash alike. `named`: a named type hashes its written scope and name,
/// which two names of one definition do not share.
pub(crate) fn node_hash(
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
        Type::Ref(tr) => (4u8, tr.params.len()).hash(&mut h),
        Type::Variant(tag, _, _) => (5u8, tag).hash(&mut h),
        Type::Struct(fs) => {
            6u8.hash(&mut h);
            fs.iter().for_each(|(n, _, _)| n.hash(&mut h))
        }
        Type::Abstract { id, .. } => (7u8, id).hash(&mut h),
        Type::ByRef(m, _) => (8u8, m.tag()).hash(&mut h),
        Type::Bound(b) => (12u8, *b as u8).hash(&mut h),
        Type::Param(p) => (13u8, p).hash(&mut h),
        Type::Local(slot) => (14u8, slot).hash(&mut h),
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
pub(crate) enum Copies<'a> {
    Cells(&'a mut AHashMap<usize, TVar>, LPooled<AHashMap<ArcStr, TVar>>),
    /// The variable of each name, and the cells of the written type met
    /// so far.
    Names(&'a mut AHashMap<ArcStr, TVar>, LPooled<AHashSet<usize>>),
    /// Like `Names`, where enclosing definitions' variables may map directly
    /// to immutable `Type::Rigid` or instantiated `Type`s.
    Scoped(&'a mut AHashMap<ArcStr, Type>, LPooled<AHashSet<usize>>),
}

impl Copies<'_> {
    pub(super) fn get(&self, tv: &TVar) -> Option<Type> {
        self.get_by(tv.cell_addr(), &tv.name)
    }

    pub(super) fn get_by(&self, addr: usize, name: &ArcStr) -> Option<Type> {
        match self {
            Copies::Cells(m, _) => m.get(&addr).cloned().map(Type::TVar),
            Copies::Names(m, _) => m.get(name).cloned().map(Type::TVar),
            Copies::Scoped(m, _) => m.get(name).cloned(),
        }
    }

    pub(super) fn insert(&mut self, tv: &TVar, copy: TVar) {
        self.insert_by(tv.cell_addr(), &tv.name, copy)
    }

    pub(super) fn insert_by(&mut self, addr: usize, name: &ArcStr, copy: TVar) {
        match self {
            Copies::Cells(m, _) => {
                m.insert(addr, copy);
            }
            Copies::Names(m, _) => {
                m.insert(name.clone(), copy);
            }
            Copies::Scoped(m, _) => {
                m.insert(name.clone(), Type::TVar(copy));
            }
        }
    }

    /// Resolve a syntactic [`Type::Param`] name to its scoped `Type` (`TVar`
    /// or enclosing `Rigid`), minting a fresh `TVar` once per name in scope.
    pub(crate) fn param(&mut self, name: &ArcStr) -> Type {
        match self {
            Copies::Cells(_, params) => Type::TVar(
                params
                    .entry(name.clone())
                    .or_insert_with(|| TVar::empty_generic(name.clone()))
                    .clone(),
            ),
            Copies::Names(m, _) => Type::TVar(
                m.entry(name.clone())
                    .or_insert_with(|| TVar::empty_generic(name.clone()))
                    .clone(),
            ),
            Copies::Scoped(m, _) => m
                .entry(name.clone())
                .or_insert_with(|| Type::TVar(TVar::empty_generic(name.clone())))
                .clone(),
        }
    }

    /// `f` with the names `quantifiers` declares its own: none of them is
    /// a variable from outside while it runs.
    pub(crate) fn within<T>(
        &mut self,
        quantifiers: &[ArcStr],
        f: impl FnOnce(&mut Self) -> T,
    ) -> T {
        match self {
            Copies::Cells(_, params) => {
                let outer: SmallVec<[(ArcStr, Option<TVar>); 4]> =
                    quantifiers.iter().map(|q| (q.clone(), params.remove(q))).collect();
                let r = f(self);
                let Copies::Cells(_, params) = self else { unreachable!() };
                for (q, tv) in outer {
                    params.remove(&q);
                    if let Some(tv) = tv {
                        params.insert(q, tv);
                    }
                }
                r
            }
            Copies::Names(m, _) => {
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
            Copies::Scoped(m, _) => {
                let outer: SmallVec<[(ArcStr, Option<Type>); 4]> =
                    quantifiers.iter().map(|q| (q.clone(), m.remove(q))).collect();
                let r = f(self);
                let Copies::Scoped(m, _) = self else { unreachable!() };
                for (q, t) in outer {
                    m.remove(&q);
                    if let Some(t) = t {
                        m.insert(q, t);
                    }
                }
                r
            }
        }
    }
}

#[cfg(test)]
thread_local! {
    /// The nodes [`shape_hash`] has hashed on this thread.
    pub(crate) static SHAPE_HASH_STEPS: std::cell::Cell<usize> =
        const { std::cell::Cell::new(0) };
    /// The nodes [`Type::param_key`] has keyed on this thread.
    pub(crate) static KEY_STEPS: std::cell::Cell<usize> =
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
    pub(crate) fn new() -> Self {
        RefHist {
            inner: None,
            empty: OnceCell::new(),
            ref_defs: Lazy::new(),
            ref_nodes: Lazy::new(),
            ref_apps: Lazy::new(),
            content_ids: Lazy::new(),
            shape_ids: Lazy::new(),
            fixed_hashes: FixedHashes::new(),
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
    pub(crate) fn ref_id(&mut self, t: &Type, env: &Env) -> Option<usize> {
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
            Type::Settled(s) => return self.ref_id(&s.typ, env),
            Type::Rigid(r) => (d, r.slot_addr(), 0),
            Type::Scheme(sr) => (d, sr.slot_addr(), 0),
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
    pub(crate) fn param_id(&mut self, t: &Type, env: &Env) -> usize {
        ensure_sufficient(|| match t {
            Type::TVar(tv) if let Some(b) = tv.binding() => self.param_id(&b, env),
            Type::Abstract { .. } => self.shape_id(t, env),
            t => self.ref_id(t, env).unwrap_or_else(|| self.shape_id(t, env)),
        })
    }

    /// The id of `t` by its structure, open cells by their cell, names by
    /// the definition they mean in `env`.
    pub(crate) fn shape_id(&mut self, t: &Type, env: &Env) -> usize {
        let h = shape_hash(t, &mut self.fixed_hashes);
        let found = self.shape_ids.get().and_then(|m| m.get(&h)).and_then(|b| {
            b.iter()
                .find(|(s, _)| super::setops::union_identical_in(env, s, t))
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
