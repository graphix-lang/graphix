use crate::{
    AddrMap, AddrSet, TypArc, TypSlice,
    expr::WrittenAt,
    stack::ensure_sufficient,
    typ::{
        AbstractId, Mutability, NodeKey, PinnedNodeMap, SchemeGraph, SchemeRemapMap,
        TVar, Type,
        setops::{
            Alternatives, Collapsing, strictly_identical, union_collapses,
            written_identical,
        },
    },
};
use ahash::AHashMap;
use arcstr::ArcStr;
use enumflags2::BitFlags;
use netidx_value::Typ;
use poolshark::local::LPooled;
use smallvec::SmallVec;
use std::{
    hash::{DefaultHasher, Hash, Hasher},
    iter,
    mem::{self, Discriminant},
};

/// Per-pass [`Type::normalize`] state.
pub(super) struct NormCx {
    pub(super) visited: Visited,
    /// The ambiguity the pass's collapses met.
    collapsing: Collapsing,
    /// What a collapsing pass visited inside function types.
    signatures: Option<Visited>,
}

/// What a pass visited: `cells` are the visited TVar cells (the first
/// visit normalizes the binding in place); `memo` is a cache of each
/// shared node's result ([`Type::part_key`]). Each entry pins the keyed
/// type: an in-place rebinding frees the old binding, and its address
/// must not be reused under its key.
pub(super) struct Visited {
    pub(super) cells: LPooled<AddrSet>,
    memo: LPooled<AHashMap<NodeKey, (Type, Option<Type>)>>,
    flat: FlatCx,
}

impl Visited {
    fn take() -> Self {
        Self { cells: LPooled::take(), memo: LPooled::take(), flat: FlatCx::default() }
    }
}

#[doc(hidden)]
pub type NormKey = (Discriminant<Type>, usize, usize);

impl NormCx {
    pub(super) fn take() -> Self {
        Self { visited: Visited::take(), collapsing: Collapsing::new(), signatures: None }
    }

    /// `f` over a function type's signature. A union standing there is
    /// the function's own, which its calls decide: a collapsing pass keeps
    /// its members as they stand, visiting what the signature reaches apart
    /// from what it collapses outside.
    fn in_signature<T>(&mut self, f: impl FnOnce(&mut Self) -> T) -> T {
        if !matches!(self.visited.flat.members, Members::Collapsing) {
            return f(self);
        }
        let mut inner = self.signatures.take().unwrap_or_else(Visited::take);
        mem::swap(&mut self.visited, &mut inner);
        let r = f(self);
        mem::swap(&mut self.visited, &mut inner);
        self.signatures = Some(inner);
        r
    }
}

/// A flattening's (or a normalize pass's) memo of the nested unions its
/// merges compare, keyed by the address of their members, each entry
/// pinning its key: a union shared by many payloads is flattened once.
#[derive(Default)]
struct FlatCx {
    flat: Option<LPooled<AHashMap<usize, (TypSlice<Type>, Type)>>>,
    flattened: usize,
    members: Members,
    alts: Alternatives,
}

/// How a flattening tells that two members of a union are one.
#[derive(Default, Clone, Copy)]
enum Members {
    /// Identical, cell by cell ([`strictly_identical`]): nothing merges
    /// the cells two function types would pair, so the two stay apart.
    #[default]
    AsTheyStand,
    /// As the source writes them, a variable by its name
    /// ([`written_identical`]).
    Written,
    /// Function types pair their schemes' cells as a renaming
    /// ([`union_collapses`]); a live cell is identical only to itself.
    Collapsing,
}

impl FlatCx {
    /// Whether a union keeps `t0` in place of `t1`.
    fn collapses(&mut self, t0: &Type, t1: &Type, collapsing: &mut Collapsing) -> bool {
        match self.members {
            Members::AsTheyStand => strictly_identical(t0, t1),
            Members::Written => written_identical(t0, t1),
            Members::Collapsing => {
                let mark = collapsing.mark();
                let same = union_collapses(t0, t1, collapsing);
                if same && self.alts.apart(t0, t1) && !strictly_identical(t0, t1) {
                    collapsing.rewind(mark);
                    return false;
                }
                same
            }
        }
    }

    fn flat(&mut self, t: &Type) -> Type {
        let Type::Set(s) = t else { return t.clone() };
        let key = (**s).as_ptr() as usize;
        if let Some((_, f)) = self.flat.as_ref().and_then(|m| m.get(&key)) {
            return f.clone();
        }
        self.flattened += 1;
        let f = Type::flatten_set_with(s.iter().cloned(), self);
        self.flat.get_or_insert_with(LPooled::take).insert(key, (s.clone(), f.clone()));
        f
    }
}

/// Per-pass [`Type::resolve_tvars`] state: `done` holds completed
/// snapshots of bound cells, `fresh` the one fresh mint per unbound
/// source cell (preserving alias topology), `in_progress` the cycle
/// guard, `memo` a cache of each shared node's result
/// ([`Type::part_key`]).
pub(super) struct ResolveTvarsCx {
    done: LPooled<AddrMap<Type>>,
    fresh: LPooled<AddrMap<TVar>>,
    in_progress: LPooled<AddrSet>,
    memo: PinnedNodeMap<Option<Type>>,
    /// An open cell's copy keeps its predicate conjuncts (`Concrete`,
    /// `Function`), which name no cell.
    predicates: bool,
    /// An open inferred cell keeps its bounds, resolved,
    /// as a quantifier's copy does.
    bounded: bool,
    /// A cell fixed solely from its upper bounds (`CellFact::Demanded`)
    /// resolves to `Type::Bottom` rather than the demanded type.
    demanded_bottom: bool,
    /// The open quantifiers of the function types met: their bounds are
    /// part of the type (`fn<'a: Function>(..)`), so a copy keeps them all.
    pub(super) quantifiers: LPooled<AddrSet>,
    /// How many copies of open cells the walk has made or met.
    opened: usize,
    /// Remapped nested `SchemeGraph`s whose external cells were resolved.
    schemes: LPooled<SchemeRemapMap>,
}

impl ResolveTvarsCx {
    pub(super) fn take() -> Self {
        Self {
            done: LPooled::take(),
            fresh: LPooled::take(),
            in_progress: LPooled::take(),
            memo: PinnedNodeMap::new(),
            predicates: false,
            bounded: false,
            demanded_bottom: false,
            quantifiers: LPooled::take(),
            opened: 0,
            schemes: LPooled::take(),
        }
    }
}

impl TVar {
    /// The cell's binding resolved ([`Type::resolve_tvars`]) when the cell
    /// is proved to reach no open cell, else `None`; the cell keeps it while
    /// the proof stands, so it is resolved once however many ask.
    pub fn ground_resolution(&self) -> Option<Type> {
        self.ground_resolved(|b| {
            let mut cx = ResolveTvarsCx::take();
            let r = b.resolve_tvars_seen_int(&mut cx).unwrap_or_else(|| b.clone());
            (r, cx.opened == 0)
        })
    }
}

#[cfg(test)]
thread_local! {
    /// The nodes a normalize pass walked: those its memo did not hold.
    pub(super) static NORMALIZED: std::cell::Cell<usize> = const { std::cell::Cell::new(0) };
    /// The nodes a resolution walked: those its memo did not hold.
    static RESOLVED: std::cell::Cell<usize> = const { std::cell::Cell::new(0) };
}

/// A composite's identity: its kind and its content allocation's address,
/// and a variant's tag's too, since two tags may wrap one payload
/// allocation. `None` for every other kind.
#[doc(hidden)]
pub fn norm_key(t: &Type) -> Option<NormKey> {
    let d = std::mem::discriminant(t);
    match t {
        Type::Set(a) | Type::Tuple(a) => Some((d, (**a).as_ptr() as usize, 0)),
        Type::Struct(a) => Some((d, (**a).as_ptr() as usize, 0)),
        Type::Fn(a) => Some((d, &**a as *const _ as usize, 0)),
        Type::Array(a) | Type::List(a) | Type::Error(a) => {
            Some((d, &**a as *const Type as usize, 0))
        }
        Type::ByRef(m, a) => Some((d, &**a as *const Type as usize, *m as usize)),
        Type::Map(m) => Some((d, &**m as *const _ as usize, 0)),
        Type::Variant(tag, ts, _) => {
            Some((d, (**ts).as_ptr() as usize, tag.as_ptr() as usize))
        }
        Type::Bottom
        | Type::Any
        | Type::Primitive(_)
        | Type::Abstract { .. }
        | Type::App(..)
        | Type::Hole
        | Type::Bound(_)
        | Type::Ref(_)
        | Type::Param(_)
        | Type::Rigid(_)
        | Type::Scheme(_)
        | Type::Settled(_)
        | Type::Local(_)
        | Type::TVar(_) => None,
    }
}

/// What a member can merge with beyond the unkeyed members: a variant
/// only with one of its tag and arity, a struct only with one of its
/// field names, a reference only with one to its definition (by its
/// written name while its cell is open) and an abstract type only with
/// itself, each of its arity, and an open cell only with itself, where the
/// source does not name its variables (two of one name are one cell then).
#[derive(PartialEq, Eq, Hash)]
enum MergeKey {
    Cell(usize),
    Variant(ArcStr, usize),
    Struct(u64, usize),
    Ref(u64, usize),
    Abstract(AbstractId, usize),
}

/// The open cells a product's first parts are, by address (0 where a part
/// is no open cell): two products with different cells at one position never
/// merge, since two distinct open cells are two members, so a merge is
/// tried only past this test.
#[derive(Default, Clone, Copy)]
struct CellSig([usize; 4]);

impl CellSig {
    fn of(t: &Type, members: &Members) -> Self {
        let mut sig = Self::default();
        if matches!(members, Members::Written) {
            return sig;
        }
        let mut set = |parts: &mut dyn Iterator<Item = &Type>| {
            for (slot, p) in sig.0.iter_mut().zip(parts) {
                match p {
                    Type::TVar(tv) if let Some(c) = tv.open_cell() => {
                        *slot = c.cell_addr()
                    }
                    Type::Rigid(r) => *slot = r.slot_addr(),
                    Type::Scheme(sr) => *slot = sr.slot_addr(),
                    _ => (),
                }
            }
        };
        match t {
            Type::Tuple(ts) | Type::Variant(_, ts, _) => set(&mut ts.iter()),
            Type::Struct(fs) => set(&mut fs.iter().map(|(_, t, _)| t)),
            _ => (),
        }
        sig
    }

    fn clashes(&self, other: &Self) -> bool {
        self.0.iter().zip(other.0).any(|(a, b)| *a != 0 && b != 0 && *a != b)
    }
}

impl MergeKey {
    fn of(t: &Type, members: &Members) -> Option<Self> {
        match t {
            Type::TVar(tv) if !matches!(members, Members::Written) => {
                tv.open_cell().map(|c| Self::Cell(c.cell_addr()))
            }
            Type::Rigid(r) if !matches!(members, Members::Written) => {
                Some(Self::Cell(r.slot_addr()))
            }
            Type::Scheme(sr) if !matches!(members, Members::Written) => {
                Some(Self::Cell(sr.slot_addr()))
            }
            Type::Variant(tag, args, _) => Some(Self::Variant(tag.clone(), args.len())),
            Type::Struct(fields) => {
                let mut h = DefaultHasher::new();
                fields.iter().for_each(|(n, _, _)| n.hash(&mut h));
                Some(Self::Struct(h.finish(), fields.len()))
            }
            Type::Ref(tr) => {
                let mut h = DefaultHasher::new();
                match tr.def_key() {
                    Some(k) => k.hash(&mut h),
                    None => (&tr.scope, &tr.name).hash(&mut h),
                }
                Some(Self::Ref(h.finish(), tr.params.len()))
            }
            Type::Abstract { id, params } => Some(Self::Abstract(*id, params.len())),
            _ => None,
        }
    }
}

/// A union's merge-saturated members in arrival order, indexed by
/// [`MergeKey`] so an incoming member is tried only against those it
/// could merge with: a union of N tags normalizes in linear time.
#[derive(Default)]
struct Kept {
    members: LPooled<Vec<Option<Type>>>,
    keyed: LPooled<AHashMap<MergeKey, SmallVec<[usize; 2]>>>,
    unkeyed: LPooled<Vec<usize>>,
    cells: LPooled<Vec<CellSig>>,
}

impl Kept {
    /// Take out the earliest kept member `t` merges with, and the merge.
    fn merge_with(
        &mut self,
        t: &Type,
        cx: &mut FlatCx,
        collapsing: &mut Collapsing,
    ) -> Option<Type> {
        let key = MergeKey::of(t, &cx.members);
        let keyed: &[usize] = match &key {
            Some(k) => self.keyed.get(k).map(|v| &v[..]).unwrap_or(&[]),
            None => &[],
        };
        let mut candidates: SmallVec<[usize; 8]> = SmallVec::new();
        match key {
            Some(_) => {
                candidates.extend(keyed.iter().copied());
                candidates.extend(self.unkeyed.iter().copied());
                candidates.sort_unstable();
            }
            None => candidates.extend(
                self.members
                    .iter()
                    .enumerate()
                    .filter(|(_, m)| m.is_some())
                    .map(|(i, _)| i),
            ),
        }
        let sig = CellSig::of(t, &cx.members);
        let (j, m, mut met) = candidates.iter().find_map(|&j| {
            if sig.clashes(&self.cells[j]) {
                return None;
            }
            let mut met = Collapsing::new();
            let kept = self.members[j].as_ref()?;
            t.merge(kept, cx, &mut met).map(|m| (j, m, met))
        })?;
        collapsing.absorb(&mut met);
        let kept = self.members[j].take().expect("live");
        match MergeKey::of(&kept, &cx.members) {
            Some(k) => self.keyed.get_mut(&k).expect("indexed").retain(|i| *i != j),
            None => self.unkeyed.retain(|i| *i != j),
        }
        Some(m)
    }

    fn push(&mut self, t: Type, members: &Members) {
        let j = self.members.len();
        match MergeKey::of(&t, members) {
            Some(k) => self.keyed.entry(k).or_default().push(j),
            None => self.unkeyed.push(j),
        }
        self.cells.push(CellSig::of(&t, members));
        self.members.push(Some(t));
    }

    fn into_members(mut self) -> LPooled<Vec<Type>> {
        let mut out: LPooled<Vec<Type>> = LPooled::take();
        out.extend(self.members.drain(..).flatten());
        out
    }
}

impl Type {
    pub(crate) fn flatten_set(set: impl IntoIterator<Item = Self>) -> Self {
        Self::flatten_set_with(set, &mut FlatCx::default())
    }

    /// [`Self::flatten_set`] of the members the source writes in one union:
    /// a variable is told from another by its name, so two function types
    /// are one member only where they name the same variables.
    pub(crate) fn flatten_written(set: impl IntoIterator<Item = Self>) -> Self {
        let mut cx = FlatCx { members: Members::Written, ..FlatCx::default() };
        Self::flatten_set_with(set, &mut cx)
    }

    fn flatten_set_with(set: impl IntoIterator<Item = Self>, cx: &mut FlatCx) -> Self {
        Self::flatten_set_tracked(set, cx, &mut Collapsing::new()).0
    }

    /// [`Self::flatten_set`] reporting whether it changed anything
    /// relative to a `Type::Set` of the input members in input order.
    /// Conservative: `true` may be reported for an identical result.
    /// The ambiguity a collapse meets goes on `collapsing`.
    fn flatten_set_tracked(
        set: impl IntoIterator<Item = Self>,
        cx: &mut FlatCx,
        collapsing: &mut Collapsing,
    ) -> (Self, bool) {
        let mut leaves: LPooled<Vec<Self>> = LPooled::take();
        let mut nested: LPooled<Vec<(TypSlice<Self>, usize)>> = LPooled::take();
        let mut saw_bottom = false;
        let mut changed = false;
        let mut absorb = |t: Self, nested: &mut Vec<(TypSlice<Self>, usize)>| {
            match t {
                Type::Set(ref s) => {
                    changed = true;
                    nested.push((s.clone(), 0));
                }
                Type::Any => return false,
                // ⊥ ∪ X = X; an all-⊥ set is ⊥ (the exit match).
                Type::Bottom => {
                    changed = true;
                    saw_bottom = true
                }
                t => leaves.push(t),
            }
            true
        };
        for t in set {
            if !absorb(t, &mut nested) {
                return (Type::Any, true);
            }
            while let Some((members, i)) = nested.last_mut() {
                match members.get(*i) {
                    None => {
                        nested.pop();
                    }
                    Some(t) => {
                        *i += 1;
                        let t = t.clone();
                        if !absorb(t, &mut nested) {
                            return (Type::Any, true);
                        }
                    }
                }
            }
        }
        // merges are not confluent: saturating in sorted order makes the
        // result a function of the leaves, not of the order they were written
        if !leaves.is_sorted() {
            changed = true;
            leaves.sort();
        }
        let mut acc = Kept::default();
        for t in leaves.drain(..) {
            // `acc` is merge-saturated, so only the incoming element (or
            // its merge result) can enable a new merge.
            let mut incoming = t;
            while let Some(m) = acc.merge_with(&incoming, cx, collapsing) {
                changed = true;
                incoming = m;
            }
            acc.push(incoming, &cx.members);
        }
        let mut acc = acc.into_members();
        if !acc.is_sorted() {
            changed = true;
            acc.sort();
        }
        match &**acc {
            [] if saw_bottom => (Type::Bottom, true),
            [] => (Type::Primitive(BitFlags::empty()), true),
            [t] => (t.clone(), true),
            _ => (Type::Set(TypSlice::from_iter(acc.drain(..))), changed),
        }
    }

    /// Map `f` over a slice, rebuilding into `C` only if some element
    /// changed (`None` from `f` means unchanged). `None` when nothing
    /// changed.
    pub(crate) fn cow_slice<T: Clone, C: FromIterator<T>>(
        orig: &[T],
        mut f: impl FnMut(&T) -> Option<T>,
    ) -> Option<C> {
        let mut rebuilt: Option<LPooled<Vec<T>>> = None;
        for (i, x) in orig.iter().enumerate() {
            match f(x) {
                None => {
                    if let Some(v) = rebuilt.as_mut() {
                        v.push(x.clone())
                    }
                }
                Some(nx) => {
                    let v = rebuilt
                        .get_or_insert_with(|| orig[..i].iter().cloned().collect());
                    v.push(nx);
                }
            }
        }
        rebuilt.map(|mut v| C::from_iter(v.drain(..)))
    }

    /// Snapshot the type with every bound TVar replaced by its binding,
    /// recursively; unbound TVars become fresh cells, one per source
    /// cell, preserving alias topology. The result shares no cell with
    /// the original; TVar-free subtrees are returned shared.
    pub fn resolve_tvars(&self) -> Self {
        if self.is_tvar_free() {
            return self.clone();
        }
        self.resolve_tvars_seen_int(&mut ResolveTvarsCx::take())
            .unwrap_or_else(|| self.clone())
    }

    /// [`Self::resolve_tvars`].
    pub fn detached(&self) -> Self {
        self.resolve_tvars()
    }

    /// [`Self::resolve_tvars`], and the copy it made of the open cell of each
    /// of `cells`, which keeps the name of the cell given.
    pub(super) fn resolve_tvars_copying(
        &self,
        cells: &[TVar],
    ) -> (Self, SmallVec<[TVar; 2]>) {
        let mut cx = ResolveTvarsCx { bounded: true, ..ResolveTvarsCx::take() };
        for c in cells {
            if let Some(open) = c.open_cell() {
                cx.fresh.entry(open.cell_addr()).or_insert_with(|| c.fresh_copy());
            }
        }
        let typ = self.resolve_tvars_seen_int(&mut cx).unwrap_or_else(|| self.clone());
        let copies = cells
            .iter()
            .filter_map(|c| cx.fresh.get(&c.open_cell()?.cell_addr()).cloned())
            .collect();
        (typ, copies)
    }

    /// [`Self::resolve_tvars`] for tooling: an open cell keeps the
    /// predicates it must satisfy.
    pub fn snapshot(&self) -> Self {
        if self.is_tvar_free() {
            return self.clone();
        }
        let mut cx = ResolveTvarsCx { predicates: true, ..ResolveTvarsCx::take() };
        self.resolve_tvars_seen_int(&mut cx).unwrap_or_else(|| self.clone())
    }

    /// [`Self::resolve_tvars`], resolving cells fixed solely from upper
    /// bounds (`CellFact::Demanded`) to `Type::Bottom`.
    #[doc(hidden)]
    pub fn resolve_tvars_demanded_bottom(&self) -> Self {
        if self.is_tvar_free() {
            return self.clone();
        }
        let mut cx = ResolveTvarsCx { demanded_bottom: true, ..ResolveTvarsCx::take() };
        self.resolve_tvars_seen_int(&mut cx).unwrap_or_else(|| self.clone())
    }

    /// `None` = no TVar anywhere beneath — the caller keeps the original.
    pub(super) fn resolve_tvars_seen_int(&self, cx: &mut ResolveTvarsCx) -> Option<Self> {
        if self.is_tvar_free() {
            return None;
        }
        ensure_sufficient(|| self.resolve_tvars_seen(cx))
    }

    fn resolve_tvars_seen(&self, cx: &mut ResolveTvarsCx) -> Option<Self> {
        if let Some(r) = cx.memo.get_part(self) {
            return r.clone();
        }
        #[cfg(test)]
        RESOLVED.with(|n| n.set(n.get() + 1));
        let r = match self {
            Type::Settled(s) => Some(if cx.demanded_bottom && s.demanded {
                Type::Bottom
            } else {
                s.typ.resolve_tvars_seen_int(cx).unwrap_or_else(|| s.typ.clone())
            }),
            Type::Scheme(sr) => {
                if !sr.has_external_vars() {
                    None
                } else {
                    cx.opened += 1;
                    let mut schemes = mem::take(&mut cx.schemes);
                    let ng = SchemeGraph::map_types(
                        sr.graph(),
                        &mut |ext, s| {
                            mem::swap(&mut *cx.schemes, s);
                            let out = ext.resolve_tvars_seen_int(cx);
                            mem::swap(&mut *cx.schemes, s);
                            out
                        },
                        &mut schemes,
                    );
                    cx.schemes = schemes;
                    ng.map(|graph| {
                        Type::Scheme(super::SchemeRef {
                            graph,
                            slot: sr.slot(),
                            name: sr.name().clone(),
                        })
                    })
                }
            }
            Type::TVar(tv) => Some({
                let addr = tv.cell_addr();
                if let Some(t) = cx.done.get(&addr) {
                    return Some(tv.forwarded_as(t.clone()));
                }
                if let Some(fresh) = cx.fresh.get(&addr) {
                    cx.opened += 1;
                    return Some(Type::TVar(fresh.named_as(tv)));
                }
                if !cx.in_progress.insert(addr) {
                    cx.opened += 1;
                    return Some(Type::TVar(tv.fresh_copy()));
                }
                let resolve = |t: &Type, cx: &mut ResolveTvarsCx| {
                    t.resolve_tvars_seen_int(cx).unwrap_or_else(|| t.clone())
                };
                let ground = if cx.demanded_bottom {
                    None
                } else {
                    tv.ground_resolved(|t| {
                        let opened = cx.opened;
                        let r = resolve(t, cx);
                        (r, cx.opened == opened)
                    })
                };
                let r = match ground.or_else(|| tv.binding().map(|t| resolve(&t, cx))) {
                    Some(r) => {
                        cx.done.insert(addr, r.clone());
                        tv.forwarded_as(r)
                    }
                    None => {
                        cx.opened += 1;
                        let fresh = tv.fresh_copy();
                        cx.fresh.insert(addr, fresh.clone());
                        if cx.quantifiers.contains(&addr)
                            || (cx.bounded && tv.generated())
                        {
                            for c in tv.cell_above() {
                                let c = c.resolve_tvars_seen_int(cx).unwrap_or(c);
                                fresh.add_cell_constraint(c);
                            }
                        } else if cx.predicates {
                            for c in tv.cell_above() {
                                if c.is_predicate() {
                                    fresh.add_cell_constraint(c);
                                }
                            }
                        }
                        Type::TVar(fresh)
                    }
                };
                cx.in_progress.remove(&addr);
                r
            }),
            Type::Fn(ft) => {
                ft.resolve_tvars_seen_int(cx).map(|ft| Type::Fn(TypArc::new(ft)))
            }
            t => t.cow_children(&mut |c| c.resolve_tvars_seen_int(cx)),
        };
        cx.memo.insert_part(self, r.clone());
        r
    }

    /// Normalize structure and the bindings of every reachable cell;
    /// each cell is normalized once per pass.
    pub fn normalize(&self) -> Self {
        self.normalize_int(&mut NormCx::take()).unwrap_or_else(|| self.clone())
    }

    /// [`Self::normalize`] for a union: the ambiguity a collapse meets goes
    /// on `collapsing`.
    pub(super) fn normalize_collapsing(&self, collapsing: &mut Collapsing) -> Self {
        let mut cx = NormCx::take();
        cx.visited.flat.members = Members::Collapsing;
        cx.visited.flat.alts = mem::take(&mut collapsing.alts);
        let r = self.normalize_int(&mut cx).unwrap_or_else(|| self.clone());
        collapsing.absorb(&mut cx.collapsing);
        collapsing.alts = mem::take(&mut cx.visited.flat.alts);
        r
    }

    /// `None` when already normal. A `TVar` normalizes its binding in
    /// place inside the shared cell and is therefore always `None`.
    pub(super) fn normalize_int(&self, cx: &mut NormCx) -> Option<Self> {
        ensure_sufficient(|| self.normalize_int_inner(cx))
    }

    fn normalize_int_inner(&self, cx: &mut NormCx) -> Option<Self> {
        let key = self.part_key();
        if let Some(k) = key
            && let Some((_, r)) = cx.visited.memo.get(&k)
        {
            return r.clone();
        }
        #[cfg(test)]
        NORMALIZED.with(|n| n.set(n.get() + 1));
        let r = match self {
            Type::TVar(tv) => {
                tv.normalize_int(cx);
                None
            }
            Type::Set(s) => {
                let (flat, changed) = Self::normalize_members(s.iter(), cx);
                changed.then_some(flat)
            }
            Type::Fn(ft) => cx
                .in_signature(|cx| ft.normalize_int(cx))
                .map(|ft| Type::Fn(TypArc::new(ft))),
            t => t.cow_children(&mut |c| c.normalize_int(cx)),
        };
        if let Some(k) = key {
            cx.visited.memo.insert(k, (self.clone(), r.clone()));
        }
        r
    }

    /// The normal form of the union of `members`, and whether it differs
    /// from a `Type::Set` of them in their order.
    fn normalize_members<'a>(
        members: impl Iterator<Item = &'a Self>,
        cx: &mut NormCx,
    ) -> (Self, bool) {
        let mut members_changed = false;
        let mut normal: LPooled<Vec<Self>> = LPooled::take();
        for t in members {
            match t.normalize_int(cx) {
                Some(n) => {
                    members_changed = true;
                    normal.push(n)
                }
                None => normal.push(t.clone()),
            }
        }
        let (flat, flat_changed) = Self::flatten_set_tracked(
            normal.drain(..),
            &mut cx.visited.flat,
            &mut cx.collapsing,
        );
        (flat, members_changed || flat_changed)
    }

    /// The one member `self` and `t` merge into; the ambiguity a collapse
    /// meets goes on `collapsing`, which a `None` leaves to be dropped.
    fn merge(
        &self,
        t: &Self,
        cx: &mut FlatCx,
        collapsing: &mut Collapsing,
    ) -> Option<Self> {
        ensure_sufficient(|| self.merge_inner(t, cx, collapsing))
    }

    fn merge_inner(
        &self,
        t: &Self,
        cx: &mut FlatCx,
        collapsing: &mut Collapsing,
    ) -> Option<Self> {
        // Equality modulo set-flattening at a nested position.
        fn flat_eq(
            t0: &Type,
            t1: &Type,
            cx: &mut FlatCx,
            collapsing: &mut Collapsing,
        ) -> bool {
            match (t0, t1) {
                (Type::Set(_), _) | (_, Type::Set(_)) => {
                    let (f0, f1) = (cx.flat(t0), cx.flat(t1));
                    cx.collapses(&f0, &f1, collapsing)
                }
                (t0, t1) => cx.collapses(t0, t1, collapsing),
            }
        }
        // Products merge component-wise only when at most one component
        // differs: `(A, X) ∪ (B, Y)` is not `([A, B], [X, Y])`.
        fn merge_one_differing<'a, T: 'a>(
            t0: impl IntoIterator<Item = &'a T>,
            t1: impl IntoIterator<Item = &'a T>,
            typ: impl Fn(&T) -> &Type,
            cx: &mut FlatCx,
            collapsing: &mut Collapsing,
        ) -> Option<Option<(usize, Type)>> {
            let mut differing = None;
            for (i, (a, b)) in t0.into_iter().zip(t1).enumerate() {
                let (a, b) = (typ(a), typ(b));
                if flat_eq(a, b, cx, collapsing) {
                    continue;
                }
                if differing.is_some() {
                    return None;
                }
                // CR claude for claude: [perf/medium] This merges the first differing
                // part in full before the later parts are compared, and the work is
                // thrown away when a second part differs too. Fusion reaches it with
                // expanded recursive types: `composite_member` freezes each member a
                // pattern may pass and `one_form` unions their parts again at every
                // pattern level, so the build is exponential in the pattern's depth.
                // For two mutually recursive unions of `{arg, op}` structs, a partial
                // struct pattern three levels deep builds in 1.6 to 2 s and four levels
                // deep in 75 to 90 s (debug binary); with --no-fusion, or with the
                // fields renamed so the tag sorts first, it takes 0.15 s. Compare the
                // parts with `flat_eq` first, stop at the second that differs, and
                // merge only when exactly one does: the result is the same. (`one_form`
                // could also union the parts as the named types they are and freeze
                // once, but with the tag first the build is fast without that.) probe:
                // design/review-2026-12-26/repro/c-pattern-nested-struct-build-time.gx
                // (c-pattern-01)
                differing = Some((i, a.merge(b, cx, collapsing)?));
            }
            Some(differing)
        }
        // A bound constructor application is its filled type.
        if let Type::App(c, a) = self
            && let Some(filled) = Type::app_filled(c, a)
        {
            return filled.merge(t, cx, collapsing);
        }
        if let Type::App(c, a) = t
            && let Some(filled) = Type::app_filled(c, a)
        {
            return self.merge(&filled, cx, collapsing);
        }
        match (self, t) {
            // Strict tvar/rigid identity: two distinct unbound cells or rigids never merge.
            (Type::Param(a), Type::Param(b)) if a == b => Some(self.clone()),
            (Type::Rigid(a), Type::Rigid(b)) if a.same_rigid(b) => Some(self.clone()),
            (Type::Scheme(_), Type::Scheme(_)) if cx.collapses(self, t, collapsing) => {
                Some(self.clone())
            }
            (Type::Local(a), Type::Local(b)) if a == b => Some(self.clone()),
            (t0v @ Type::TVar(_), t1v @ Type::TVar(_))
                if cx.collapses(t0v, t1v, collapsing) =>
            {
                Some(t0v.clone())
            }
            (Type::Settled(s), other) => s.typ.merge(other, cx, collapsing),
            (other, Type::Settled(s)) => other.merge(&s.typ, cx, collapsing),
            (Type::TVar(tv), other) if let Some(b) = tv.binding() => {
                b.merge(other, cx, collapsing)
            }
            (other, Type::TVar(tv)) if let Some(b) = tv.binding() => {
                other.merge(&b, cx, collapsing)
            }
            (Type::Bottom, t) | (t, Type::Bottom) => Some(t.clone()),
            (Type::Any, _) | (_, Type::Any) => Some(Type::Any),
            (Type::Primitive(s0), Type::Primitive(s1)) => {
                Some(Type::Primitive(*s0 | *s1))
            }
            (Type::Primitive(p), t) | (t, Type::Primitive(p)) if p.is_empty() => {
                Some(t.clone())
            }
            (Type::Set(s0), Type::Set(s1)) => Some(
                Self::flatten_set_tracked(
                    s0.iter().cloned().chain(s1.iter().cloned()),
                    cx,
                    collapsing,
                )
                .0,
            ),
            (Type::Set(s), t) | (t, Type::Set(s)) => Some(
                Self::flatten_set_tracked(
                    s.iter().cloned().chain(iter::once(t.clone())),
                    cx,
                    collapsing,
                )
                .0,
            ),
            (Type::Ref(_), Type::Ref(_)) => {
                if cx.collapses(self, t, collapsing) {
                    Some(self.clone())
                } else {
                    None
                }
            }
            (Type::Ref(_), _) | (_, Type::Ref(_)) => None,
            (Type::App(..), _)
            | (_, Type::App(..))
            | (Type::Hole, _)
            | (_, Type::Hole)
            | (Type::Bound(_), _)
            | (_, Type::Bound(_)) => {
                if cx.collapses(self, t, collapsing) {
                    Some(self.clone())
                } else {
                    None
                }
            }
            (Type::Abstract { .. }, Type::Abstract { .. }) => {
                if cx.collapses(self, t, collapsing) { Some(self.clone()) } else { None }
            }
            (Type::Fn(_), Type::Fn(_)) => {
                if cx.collapses(self, t, collapsing) {
                    Some(self.clone())
                } else {
                    None
                }
            }
            (Type::Array(t0), Type::Array(t1)) => {
                if flat_eq(t0, t1, cx, collapsing) {
                    Some(Type::Array(t0.clone()))
                } else {
                    None
                }
            }
            (Type::List(t0), Type::List(t1)) => {
                if flat_eq(t0, t1, cx, collapsing) {
                    Some(Type::List(t0.clone()))
                } else {
                    None
                }
            }
            (Type::Primitive(p), Type::Array(_))
            | (Type::Array(_), Type::Primitive(p)) => {
                if p.contains(Typ::Array) {
                    Some(Type::Primitive(*p))
                } else {
                    None
                }
            }
            (Type::Map(m0), Type::Map(m1)) => {
                if flat_eq(&m0.key, &m1.key, cx, collapsing)
                    && flat_eq(&m0.value, &m1.value, cx, collapsing)
                {
                    Some(Type::Map(m0.clone()))
                } else {
                    None
                }
            }
            (Type::Error(t0), Type::Error(t1)) => {
                if flat_eq(t0, t1, cx, collapsing) {
                    Some(Type::Error(t0.clone()))
                } else {
                    None
                }
            }
            (
                Type::ByRef(Mutability::Shared, t0),
                Type::ByRef(Mutability::Shared, t1),
            ) => t0
                .merge(t1, cx, collapsing)
                .map(|t| Type::ByRef(Mutability::Shared, TypArc::new(t))),
            (Type::ByRef(m0, t0), Type::ByRef(m1, t1)) => {
                if m0 == m1 && flat_eq(t0, t1, cx, collapsing) {
                    Some(Type::ByRef(*m0, t0.clone()))
                } else {
                    None
                }
            }
            (Type::Tuple(t0), Type::Tuple(t1)) if t0.len() == t1.len() => {
                match merge_one_differing(t0.iter(), t1.iter(), |t| t, cx, collapsing)? {
                    None => Some(self.clone()),
                    Some((i, m)) => {
                        let mut m = Some(m);
                        Some(Type::Tuple(TypSlice::from_iter(t0.iter().enumerate().map(
                            |(j, t)| if j == i { m.take().unwrap() } else { t.clone() },
                        ))))
                    }
                }
            }
            (Type::Variant(tag0, t0, at), Type::Variant(tag1, t1, _))
                if tag0 == tag1 && t0.len() == t1.len() =>
            {
                match merge_one_differing(t0.iter(), t1.iter(), |t| t, cx, collapsing)? {
                    None => Some(self.clone()),
                    Some((i, m)) => {
                        let mut m = Some(m);
                        let ts =
                            TypSlice::from_iter(t0.iter().enumerate().map(|(j, t)| {
                                if j == i { m.take().unwrap() } else { t.clone() }
                            }));
                        Some(Type::Variant(tag0.clone(), ts, *at))
                    }
                }
            }
            (Type::Struct(t0), Type::Struct(t1))
                if t0.len() == t1.len()
                    && t0
                        .iter()
                        .zip(t1.iter())
                        .all(|((n0, _, _), (n1, _, _))| n0 == n1) =>
            {
                match merge_one_differing(
                    t0.iter(),
                    t1.iter(),
                    |(_, t, _)| t,
                    cx,
                    collapsing,
                )? {
                    None => Some(self.clone()),
                    Some((i, m)) => {
                        let mut m = Some(m);
                        let fs: TypSlice<(ArcStr, Type, WrittenAt)> = TypSlice::from_iter(
                            t0.iter().enumerate().map(|(j, (n, t, at))| {
                                let t =
                                    if j == i { m.take().unwrap() } else { t.clone() };
                                (n.clone(), t, *at)
                            }),
                        );
                        Some(Type::Struct(fs))
                    }
                }
            }
            (Type::Param(_), _) | (_, Type::Param(_)) => None,
            (Type::Rigid(_), _) | (_, Type::Rigid(_)) => None,
            (Type::Scheme(_), _) | (_, Type::Scheme(_)) => None,
            (Type::Local(_), _) | (_, Type::Local(_)) => None,
            (Type::TVar(_), _) | (_, Type::TVar(_)) => None,
            (Type::ByRef(..), _)
            | (_, Type::ByRef(..))
            | (Type::Abstract { .. }, _)
            | (_, Type::Abstract { .. })
            | (Type::Array(_), _)
            | (_, Type::Array(_))
            | (Type::List(_), _)
            | (_, Type::List(_))
            | (_, Type::Map { .. })
            | (Type::Map { .. }, _)
            | (Type::Tuple(_), _)
            | (_, Type::Tuple(_))
            | (Type::Struct(_), _)
            | (_, Type::Struct(_))
            | (Type::Variant(_, _, _), _)
            | (_, Type::Variant(_, _, _))
            | (_, Type::Fn(_))
            | (Type::Fn(_), _)
            | (Type::Error(_), _)
            | (_, Type::Error(_)) => None,
        }
    }
}

#[cfg(test)]
#[path = "normalize_test.rs"]
pub(super) mod tests;
