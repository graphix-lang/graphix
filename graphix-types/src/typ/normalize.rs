use crate::{
    AddrMap, AddrSet, Gc, GcSlice,
    expr::WrittenAt,
    stack::ensure_sufficient,
    typ::{
        AbstractId, Mutability, NodeKey, TVar, Type,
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
    flat: Option<LPooled<AHashMap<usize, (GcSlice<Type>, Type)>>>,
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
    memo: LPooled<AHashMap<NodeKey, Option<Type>>>,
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
}

impl ResolveTvarsCx {
    pub(super) fn take() -> Self {
        Self {
            done: LPooled::take(),
            fresh: LPooled::take(),
            in_progress: LPooled::take(),
            memo: LPooled::take(),
            predicates: false,
            bounded: false,
            demanded_bottom: false,
            quantifiers: LPooled::take(),
            opened: 0,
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
                if let Type::TVar(tv) = p
                    && let Some(c) = tv.open_cell()
                {
                    *slot = c.cell_addr()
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
        let mut nested: LPooled<Vec<(GcSlice<Self>, usize)>> = LPooled::take();
        let mut saw_bottom = false;
        let mut changed = false;
        let mut absorb = |t: Self, nested: &mut Vec<(GcSlice<Self>, usize)>| {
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
            _ => (Type::Set(GcSlice::from_iter(acc.drain(..))), changed),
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
        let mut cx = ResolveTvarsCx { predicates: true, ..ResolveTvarsCx::take() };
        self.resolve_tvars_seen_int(&mut cx).unwrap_or_else(|| self.clone())
    }

    /// [`Self::resolve_tvars`], resolving cells fixed solely from upper
    /// bounds (`CellFact::Demanded`) to `Type::Bottom`.
    #[doc(hidden)]
    pub fn resolve_tvars_demanded_bottom(&self) -> Self {
        let mut cx = ResolveTvarsCx { demanded_bottom: true, ..ResolveTvarsCx::take() };
        self.resolve_tvars_seen_int(&mut cx).unwrap_or_else(|| self.clone())
    }

    /// `None` = no TVar anywhere beneath — the caller keeps the original.
    pub(super) fn resolve_tvars_seen_int(&self, cx: &mut ResolveTvarsCx) -> Option<Self> {
        ensure_sufficient(|| self.resolve_tvars_seen(cx))
    }

    fn resolve_tvars_seen(&self, cx: &mut ResolveTvarsCx) -> Option<Self> {
        let key = self.part_key();
        if let Some(k) = key
            && let Some(r) = cx.memo.get(&k)
        {
            return r.clone();
        }
        #[cfg(test)]
        RESOLVED.with(|n| n.set(n.get() + 1));
        let r = match self {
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
                    if tv.is_demanded() { Some(Type::Bottom) } else { None }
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
            Type::Fn(ft) => ft.resolve_tvars_seen_int(cx).map(|ft| Type::Fn(Gc::new(ft))),
            t => t.cow_children(&mut |c| c.resolve_tvars_seen_int(cx)),
        };
        if let Some(k) = key {
            cx.memo.insert(k, r.clone());
        }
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
            Type::Fn(ft) => {
                cx.in_signature(|cx| ft.normalize_int(cx)).map(|ft| Type::Fn(Gc::new(ft)))
            }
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
            // Strict tvar identity: two distinct unbound cells never merge.
            (t0v @ Type::TVar(_), t1v @ Type::TVar(_))
                if cx.collapses(t0v, t1v, collapsing) =>
            {
                Some(t0v.clone())
            }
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
            // XCR gemini for gemini: [bug/high] `Type::merge_inner` places
            // `(Type::Ref(_), _) | (_, Type::Ref(_)) => None` and the
            // `Type::App`/`Type::Hole`/`Type::Bound` arm ahead of the `Type::Bottom`,
            // `Type::Any`, empty `Type::Primitive`, `Type::Set`, and bound `Type::TVar`
            // arms. Consequently, `merge_one_differing` fails to merge `(R, i64)` with
            // `([List<i64>, (i64, i64)], i64)` (producing `false` for `Box(1) ==
            // Box(1)` on structurally identical types where replacing `R` with
            // `Array<i64>` returns `true`), `Type::normalize` on `Type::Set([R,
            // tv_bound_to_Set, i64])` emits a non-flat nested `Type::Set([R,
            // Type::Set([...])])` breaking normalization idempotence, and `[R,
            // tv_bound_to_Any]` fails to collapse to `Any`. Move the `Bottom`, `Any`,
            // empty `Primitive`, `Set`, and bound `TVar` arms above the
            // `Ref`/`App`/`Hole`/`Bound` arms in `Type::merge_inner`. probe:
            // design/review-2026-12-12/repro/t-settle-normalize-ref-merge.gx
            // (t-settle-07)
            // 2026-12-13 gemini: Reordered Type::merge_inner so bound
            // TVar/Bottom/Any/empty Primitive/Set precede Ref/App/Hole/Bound; pinned in
            // lang::cr_types::normalize_merge_absorbs_ref_beside_set_and_regular_key_aliases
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
                .map(|t| Type::ByRef(Mutability::Shared, Gc::new(t))),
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
                        Some(Type::Tuple(GcSlice::from_iter(t0.iter().enumerate().map(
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
                            GcSlice::from_iter(t0.iter().enumerate().map(|(j, t)| {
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
                        let fs: GcSlice<(ArcStr, Type, WrittenAt)> = GcSlice::from_iter(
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
pub(super) mod tests {
    use super::*;
    use crate::{env::Env, expr::ModPath, typ::TypeRef};
    use std::cmp::Ordering;

    /// `S_k = [Error<S_k-1>, Error<T_k-1>, i64]` and `T_k` its twin with
    /// `string`: two unions per level over the two below, a DAG whose tree
    /// doubles at each level.
    fn error_ladder(depth: usize) -> (Type, Type) {
        let mut s = Type::Primitive(Typ::I64.into());
        let mut t = Type::Primitive(Typ::String.into());
        for _ in 0..depth {
            let (es, et) = (Type::Error(Gc::new(s)), Type::Error(Gc::new(t)));
            s = Type::Set(GcSlice::from_iter([
                es.clone(),
                et.clone(),
                Type::Primitive(Typ::I64.into()),
            ]));
            t = Type::Set(GcSlice::from_iter([
                es,
                et,
                Type::Primitive(Typ::String.into()),
            ]));
        }
        (s, t)
    }

    /// Merging `Error<S_n>` with `Error<T_n>` compares their payloads
    /// flattened, and each flattening merges the level below: every
    /// union of the ladder is flattened once.
    #[test]
    fn nested_unions_flatten_once_per_node() {
        let depth = 16;
        let (s, t) = error_ladder(depth);
        let mut cx = FlatCx::default();
        let members = [Type::Error(Gc::new(s)), Type::Error(Gc::new(t))];
        let flat = Type::flatten_set_with(members.iter().cloned(), &mut cx);
        assert!(matches!(&flat, Type::Set(m) if m.len() == 2), "{flat}");
        assert_eq!(cx.flattened, 2 * depth);
    }

    /// Two function types that differ by a renaming of their cells stay
    /// two members where nothing merges the cells: a normalize, a
    /// flattening. The union of alternatives, which does, makes them one.
    #[test]
    fn only_a_union_that_merges_cells_collapses_a_renaming() {
        let parsed = crate::expr::parser::parse_type(
            "(fn<'c: Any>(x: 'c) -> i64, fn<'d: Any>(x: 'd) -> i64, fn<'c: Any>(x: 'c) -> i64)",
        );
        let t = parsed.unwrap().named_in(&mut AHashMap::default());
        let Type::Tuple(fs) = &t else { unreachable!() };
        let members = |t: &Type| match t {
            Type::Set(ms) => ms.len(),
            _ => 1,
        };
        assert_eq!(members(&Type::Set(fs.clone()).normalize()), 3);
        assert_eq!(members(&Type::flatten_set(fs.iter().cloned())), 3);
        let alternatives = Type::union(&Env::default(), &[&fs[0], &fs[1]]).unwrap();
        assert_eq!(members(&alternatives), 1);
    }

    /// A union standing in a function type's signature keeps the members
    /// a renaming of the signature's cells would make one, live or
    /// generic, and the union of alternatives merges none of those cells.
    #[test]
    fn a_union_of_alternatives_keeps_a_signature_union_of_renamings() {
        let sig = "fn(y: 'c, z: 'd) -> [fn(q: 'c) -> i64, fn(q: 'd) -> i64]";
        for generic in [false, true] {
            let t = crate::expr::parser::parse_type(sig).unwrap();
            let Type::Fn(ft) = &t else { unreachable!() };
            if generic {
                ft.generalize(0)
            }
            let read = Type::union(&Env::default(), &[&t]).unwrap();
            let Type::Fn(sig) = &read else { unreachable!() };
            assert!(matches!(&sig.rtype, Type::Set(ms) if ms.len() == 2), "{read}");
            let (Type::TVar(c), Type::TVar(d)) = (&sig.args[0].typ, &sig.args[1].typ)
            else {
                unreachable!()
            };
            assert!(c.stands_for() != d.stands_for(), "{read}");
        }
    }

    /// A node shared by both sides compares equal without walking it.
    #[test]
    fn ordering_does_not_walk_a_shared_node() {
        let (s, t) = error_ladder(64);
        let members = [Type::Error(Gc::new(s)), Type::Error(Gc::new(t))];
        let a = Type::Set(GcSlice::from_iter(members.iter().cloned()));
        let b = Type::Set(GcSlice::from_iter(members.iter().cloned()));
        assert_eq!(a.cmp(&b), Ordering::Equal);
    }

    /// The forward links from `tv` to the cell it stands for.
    fn links(tv: &TVar) -> usize {
        let mut at = tv.clone();
        let mut n = 0;
        while let Some(Type::TVar(next)) = &at.binding() {
            (at, n) = (next.clone(), n + 1)
        }
        n
    }

    /// An array of the union of `cell` standing `k` times: the predicate
    /// of a slice pattern of `k` positions once they are one cell.
    fn slice_of(cell: &TVar, k: usize) -> Type {
        let elems = std::iter::repeat_n(Type::TVar(cell.clone()), k);
        Type::Array(Gc::new(Type::Set(elems.collect())))
    }

    /// The one element cell slice arms leave an open scrutinee is alone
    /// at each member's elements, a union of it or a cell bound to it: no
    /// arm copies it, so none adds a link to it or a lower bound.
    #[test]
    fn narrowing_slice_arms_over_their_one_cell_copies_nothing() {
        let env = Env::default();
        let (c, e) = (TVar::empty_named("c".into()), TVar::empty_named("e".into()));
        c.add_lower(Type::Primitive(Typ::I64.into()));
        e.bind(Type::TVar(c.clone()));
        let mut arms: Vec<Type> = (2..=13).rev().map(|k| slice_of(&c, k)).collect();
        arms.push(Type::Array(Gc::new(Type::TVar(e))));
        let scrut = Type::TVar(TVar::empty_named("x".into()));
        let Type::TVar(x) = &scrut else { unreachable!() };
        x.bind(Type::Set(GcSlice::from_iter(arms.iter().cloned())));
        for arm in arms.iter() {
            assert!(scrut.narrow_pattern(&env, arm).unwrap());
        }
        assert_eq!(links(&c), 0);
        assert_eq!(c.cell_lower().len(), 1);
    }

    /// A union of named or abstract members normalizes in linear time:
    /// each is tried only against members it could merge with.
    #[test]
    fn named_and_abstract_members_are_keyed() {
        let abs = |name| Type::Abstract {
            id: AbstractId::of(&ModPath::root(), name),
            params: GcSlice::from_iter([]),
        };
        let named = |name: &str| {
            Type::Ref(Gc::new(TypeRef::synthetic(
                ModPath::root(),
                ModPath::from([name]),
                GcSlice::from_iter([]),
            )))
        };
        let key = |t: &Type| MergeKey::of(t, &Members::AsTheyStand).expect("keyed");
        assert!(key(&abs("A")) == key(&abs("A")));
        assert!(key(&abs("A")) != key(&abs("B")));
        assert!(key(&named("A")) == key(&named("A")));
        assert!(key(&named("A")) != key(&named("B")));
    }

    fn open_cell() -> Type {
        Type::TVar(TVar::empty_named(arcstr::literal!("c")))
    }

    /// A union of products holding distinct open cells at one position
    /// keeps every member without one identity walk of a pair.
    #[test]
    fn products_of_distinct_cells_are_not_walked_pairwise() {
        use crate::typ::setops::IDENTITY_STEPS;
        let i64t = Type::Primitive(Typ::I64.into());
        let tuple = |a, b| Type::Tuple(GcSlice::from_iter([a, b]));
        let variant = |a, b| {
            Type::Variant(
                arcstr::literal!("A"),
                GcSlice::from_iter([a, b]),
                WrittenAt::default(),
            )
        };
        for product in [&tuple as &dyn Fn(Type, Type) -> Type, &variant] {
            let members: Vec<Type> =
                (0..32).map(|_| product(i64t.clone(), open_cell())).collect();
            IDENTITY_STEPS.with(|s| s.set(0));
            let kept = Type::flatten_set(members);
            assert!(matches!(&kept, Type::Set(ms) if ms.len() == 32), "{kept:?}");
            assert_eq!(IDENTITY_STEPS.with(|s| s.get()), 0);
        }
    }

    /// Two products of one shape that hold different open cells at a
    /// position are two members; the same cell there lets them merge.
    #[test]
    fn products_merge_only_through_one_cell() {
        let (c0, c1) = (open_cell(), open_cell());
        let (i, s) =
            (Type::Primitive(Typ::I64.into()), Type::Primitive(Typ::String.into()));
        let pair =
            |a: &Type, b: &Type| Type::Tuple(GcSlice::from_iter([a.clone(), b.clone()]));
        let apart = Type::flatten_set([pair(&i, &c0), pair(&i, &c1)]);
        assert!(matches!(&apart, Type::Set(ms) if ms.len() == 2), "{apart:?}");
        let joined = Type::flatten_set([pair(&i, &c0), pair(&s, &c0)]);
        assert!(matches!(&joined, Type::Tuple(_)), "{joined:?}");
    }
}
