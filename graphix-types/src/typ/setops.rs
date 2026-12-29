use crate::{
    TypArc, TypSlice,
    env::Env,
    stack::ensure_sufficient,
    typ::{
        Bound, FnType, Kept, Lazy, NodeKey, NodePairs, PinnedKeySet, PinnedNodeSet,
        RefHist, RefPair, SchemeRef, TVar, Type, TypeRef,
        mismatch::AmbiguousMember,
        rigid::QuantVar,
        tvar::{Level, StandingEnds, cell_writes},
    },
};
use ahash::{AHashMap, AHashSet};
use anyhow::Result;
use enumflags2::BitFlags;
use netidx_value::Typ;
use poolshark::local::LPooled;
use smallvec::{SmallVec, smallvec};
use std::{borrow::Cow, iter, mem, ops::ControlFlow, slice};

/// diff's walk state: each pair in progress with what it subtracts when
/// met again inside its own difference (nothing), and the difference of
/// each finished pair whose walk was cut only at itself or below it and
/// whose minuend, of which a difference is made, [`RefHist::ref_id`] keys
/// exactly. A subtrahend keyed alike is read alike: diff reads every part
/// of it through. A finished pair's difference is kept with what its walk
/// reached, and is read again only where the path holds none of it: a
/// fresh walk there would be cut nowhere it was not, so the memo changes
/// no answer.
struct DiffHist {
    /// Each pair in progress: its minuend and its depth on the path, from 1.
    hist: RefHist<AHashMap<RefPair, (Type, usize)>>,
    done: Lazy<AHashMap<RefPair, Kept<Done>>>,
    ids: Lazy<AHashMap<Reach, usize>>,
    unfoldings: Unfoldings,
    pairs: Pairs,
    /// The difference of each pair of shared nodes, by their identities,
    /// met past [`NodePairs::EAGER`] steps, with the [`cell_writes`] it
    /// was reached at: a residual a walk built is a DAG, and its parts are
    /// subtracted once while no cell they may read is written.
    parts: Lazy<AHashMap<(NodeKey, NodeKey), Kept<(Done, u64)>>>,
    steps: u32,
    /// The depth of the shallowest pair in progress the current pair's
    /// walk was cut at, `usize::MAX` for none; 0 where a budget stopped it,
    /// so a walk a budget widened keeps nothing.
    cut: usize,
    /// What the current pair's walk reached.
    reached: Reached,
    /// A budget made the walk subtract less than it would have.
    widened: bool,
    /// What the difference of the pair being walked holds.
    over_cut: OverCut,
}

/// A finished pair's difference, what its walk reached and what the
/// difference holds.
#[derive(Clone)]
struct Done {
    answer: Type,
    reached: Reached,
    over_cut: OverCut,
}

/// The Errors a walk built, nested, around a minuend it answered whole
/// (for a pair met again, past the budget, or a collection or an Error
/// kept whole over one); `None` for a difference that holds no such
/// minuend.
type OverCut = Option<usize>;

/// A minuend answered whole, no Error built around it.
const CUT: OverCut = Some(0);

/// How many Errors, nested, a difference builds around a minuend answered
/// whole: an Error whose payload's difference holds that many keeps its
/// payload whole, so no residual grows with the recursion it was cut in
/// (`design/tvar_constraints.md`, Unfolding a pair of definitions).
pub(super) const ERRORS_OVER_CUT: usize = 3;

/// What a diff walk reached that a path may hold: a pair by its key, a
/// pair of definitions ([`Unfoldings`] cuts a walk at one met again).
#[derive(Clone, Copy, PartialEq, Eq, Hash)]
enum Reach {
    Pair(RefPair),
    Defs(DefPair),
}

/// A set of [`Reach`]es by the ids [`DiffHist`] gives them.
#[derive(Default, Clone)]
struct Reached(SmallVec<[u64; 4]>);

impl Reached {
    fn insert(&mut self, id: usize) {
        let (w, b) = (id / 64, id % 64);
        if self.0.len() <= w {
            self.0.resize(w + 1, 0)
        }
        self.0[w] |= 1 << b
    }

    fn contains(&self, id: usize) -> bool {
        self.0.get(id / 64).is_some_and(|w| w & (1 << (id % 64)) != 0)
    }

    fn union(&mut self, other: &Reached) {
        if self.0.len() < other.0.len() {
            self.0.resize(other.0.len(), 0)
        }
        self.0.iter_mut().zip(other.0.iter()).for_each(|(a, b)| *a |= b)
    }
}

impl DiffHist {
    fn new() -> Self {
        DiffHist {
            hist: RefHist::new(),
            done: Lazy::new(),
            ids: Lazy::new(),
            parts: Lazy::new(),
            steps: 0,
            unfoldings: Unfoldings::default(),
            pairs: Pairs::default(),
            cut: usize::MAX,
            reached: Reached::default(),
            widened: false,
            over_cut: None,
        }
    }

    fn id(&mut self, r: Reach) -> usize {
        let ids = self.ids.get_mut();
        let next = ids.len();
        *ids.entry(r).or_insert(next)
    }

    /// Note that the current walk entered `r`, or was cut at it. Only
    /// what a walk enters is ever on a path, so the ids stay within the
    /// pairs the walk may unfold.
    fn reach(&mut self, r: Reach) {
        let id = self.id(r);
        self.reached.insert(id);
    }

    /// The key [`DiffHist::parts`] holds `t0`, `t1`'s difference by: a
    /// pair diff walks into, a union on a side or two of one constructor.
    #[inline]
    fn parts_key(&mut self, t0: &Type, t1: &Type) -> Option<(NodeKey, NodeKey)> {
        if self.steps < NodePairs::EAGER {
            self.steps += 1;
            return None;
        }
        match (t0, t1) {
            (
                Type::Set(_),
                Type::Set(_)
                | Type::Error(_)
                | Type::Array(_)
                | Type::List(_)
                | Type::Map(_),
            )
            | (
                Type::Error(_) | Type::Array(_) | Type::List(_) | Type::Map(_),
                Type::Set(_),
            )
            | (Type::Error(_), Type::Error(_))
            | (Type::Array(_), Type::Array(_))
            | (Type::List(_), Type::List(_))
            | (Type::Map(_), Type::Map(_)) => (),
            _ => return None,
        }
        Some((t0.node_key()?, t1.node_key()?))
    }

    fn holds(&mut self, c: OverCut) {
        self.over_cut = self.over_cut.max(c)
    }

    /// Replay a kept difference into this walk's `reached` and `over_cut`.
    fn replay(&mut self, done: Done) -> Type {
        self.reached.union(&done.reached);
        self.holds(done.over_cut);
        done.answer
    }

    /// Run `f` with a fresh `cut` and `reached`, folding both back into
    /// the enclosing walk and returning `f`'s result alongside this walk's
    /// `cut` and what it reached.
    fn scoped<T>(&mut self, f: impl FnOnce(&mut Self) -> T) -> (T, usize, Reached) {
        let outer_cut = mem::replace(&mut self.cut, usize::MAX);
        let outer_reached = mem::take(&mut self.reached);
        let r = f(self);
        let cut = mem::replace(&mut self.cut, outer_cut);
        self.cut = self.cut.min(cut);
        let reached = mem::replace(&mut self.reached, outer_reached);
        self.reached.union(&reached);
        (r, cut, reached)
    }

    /// `f`'s difference, apart from the pair being walked: the pair holds
    /// what it holds unless nothing is left of it.
    fn part(&mut self, f: impl FnOnce(&mut Self) -> Result<Type>) -> Result<Type> {
        let outer = mem::take(&mut self.over_cut);
        let r = f(self);
        let part = mem::replace(&mut self.over_cut, outer);
        if r.as_ref().is_ok_and(|d| !is_empty_ty(d)) {
            self.holds(part)
        }
        r
    }

    /// Whether the path holds nothing of `r`.
    fn path_clear_of(&self, r: &Reached) -> bool {
        let Some(ids) = self.ids.get() else { return true };
        let held = |k: Reach| ids.get(&k).is_some_and(|id| r.contains(*id));
        !self.hist.keys().any(|k| held(Reach::Pair(*k)))
            && !self.unfoldings.held().any(|d| held(Reach::Defs(d)))
    }
}

/// How many pairs one walk (a top-level `diff` or `could_match`) unfolds,
/// a pair any side of which is a named type. Past it diff subtracts
/// nothing and could_match answers an overlap, wherever a pair is met: the
/// walk's work is bounded whatever the types, branching recursive unions
/// whose paths multiply with their depth included
/// (`design/tvar_constraints.md`, Unfolding a pair of definitions).
pub(super) const WALK_PAIRS: usize = 1000;

/// The pairs a walk has unfolded, a side of each a named type, counted
/// against [`WALK_PAIRS`].
#[derive(Default)]
pub(super) struct Pairs(usize);

impl Pairs {
    /// Count one more unfolding; false once the walk has used them all.
    pub(super) fn unfold(&mut self) -> bool {
        let more = self.0 < WALK_PAIRS;
        self.0 += more as usize;
        more
    }
}

/// The definitions of a pair of named types a walk unfolds, their
/// arguments ignored.
pub(super) type DefPair = (super::TypeDefId, super::TypeDefId);

/// The pair [`Unfoldings`] counts: none unless both sides are named types.
/// A side that is not walks into its own parts, smaller at every step, until
/// it meets a name, so a pattern written as a type, a name's alias
/// included, is unfolded against the other side as deep as it goes.
/// Whether `def`'s body reaches `def` itself through `Type::Ref` applications.
fn def_is_recursive(env: &Env, def: &super::ResolvedRef) -> bool {
    fn go(
        env: &Env,
        target: super::TypeDefId,
        t: &Type,
        seen_defs: &mut AHashSet<super::TypeDefId>,
        seen_nodes: &mut PinnedNodeSet,
    ) -> bool {
        ensure_sufficient(|| match t {
            Type::TVar(tv) => match tv.binding() {
                Some(b) => go(env, target, &b, seen_defs, seen_nodes),
                None => false,
            },
            Type::Ref(tr) => {
                if tr.params.iter().any(|p| go(env, target, p, seen_defs, seen_nodes)) {
                    return true;
                }
                let Some(d) = tr.resolve_peek(env) else { return false };
                let id = d.def_key();
                if id == target {
                    return true;
                }
                if !seen_defs.insert(id) {
                    return false;
                }
                go(env, target, d.typ(), seen_defs, seen_nodes)
            }
            t => {
                if !seen_nodes.visit_part(t) {
                    return false;
                }
                let mut found = false;
                t.for_each_child(&mut |c| {
                    if !found {
                        found = go(env, target, c, seen_defs, seen_nodes);
                    }
                });
                found
            }
        })
    }
    go(env, def.def_key(), def.typ(), &mut LPooled::take(), &mut PinnedNodeSet::new())
}

/// How many unfoldings of one pair of definitions a walk's path may
/// hold; the next is the pair met again. Types a walk builds as it goes (a
/// union less each member in turn, parameters that grow) are new keys at
/// every level, and an exact difference may repeat only after the lcm of
/// the cycles it walks. Each more unfolding multiplies a walk's cost
/// (`design/tvar_constraints.md`, Unfolding a pair of definitions).
pub(super) const UNFOLDINGS: usize = 1;

/// The pairs of definitions a walk is inside, each with its unfoldings'
/// pairs in progress, innermost last.
#[derive(Default)]
pub(super) struct Unfoldings {
    active: Lazy<AHashMap<DefPair, SmallVec<[RefPair; 1]>>>,
    rec: Lazy<AHashMap<super::TypeDefId, bool>>,
}

impl Unfoldings {
    fn is_recursive(&mut self, env: &Env, def: &super::ResolvedRef) -> bool {
        let id = def.def_key();
        if let Some(&r) = self.rec.get().and_then(|m| m.get(&id)) {
            return r;
        }
        let r = def_is_recursive(env, def);
        self.rec.get_mut().insert(id, r);
        r
    }

    /// `(def(t0), def(t1))` when both are `Type::Ref`s and at least one is
    /// recursive: non-recursive typedefs rely on `WALK_PAIRS` instead of
    /// `UNFOLDINGS`.
    pub(super) fn def_pair(
        &mut self,
        env: &Env,
        t0: &Type,
        t1: &Type,
    ) -> Option<DefPair> {
        let (Type::Ref(tr0), Type::Ref(tr1)) = (t0, t1) else { return None };
        let d0 = tr0.resolve_peek(env)?;
        let d1 = tr1.resolve_peek(env)?;
        if !self.is_recursive(env, &d0) && !self.is_recursive(env, &d1) {
            return None;
        }
        Some((d0.def_key(), d1.def_key()))
    }

    /// The innermost pair in progress of `defs` when the walk has unfolded
    /// it [`UNFOLDINGS`] times.
    pub(super) fn again(&self, defs: Option<DefPair>) -> Option<RefPair> {
        self.active
            .get()?
            .get(&defs?)
            .filter(|ks| ks.len() >= UNFOLDINGS)
            .and_then(|ks| ks.last().copied())
    }

    pub(super) fn enter(&mut self, defs: Option<DefPair>, key: RefPair) {
        if let Some(defs) = defs {
            self.active.get_mut().entry(defs).or_default().push(key)
        }
    }

    pub(super) fn leave(&mut self, defs: Option<DefPair>) {
        if let Some(ks) = defs.and_then(|defs| self.active.0.as_mut()?.get_mut(&defs)) {
            ks.pop();
        }
    }

    /// The pairs of definitions the path holds.
    fn held(&self) -> impl Iterator<Item = DefPair> + '_ {
        self.active
            .get()
            .into_iter()
            .flatten()
            .filter(|(_, ks)| !ks.is_empty())
            .map(|(d, _)| *d)
    }
}

/// Whether [`RefHist::ref_id`] may key `t` alike with a type that prints
/// apart: `t` holds a bound cell, keyed as its binding, or a cell in a
/// function type, paired by position.
fn keyed_loosely(t: &Type) -> bool {
    cell_beneath(t, |tv, in_fn| in_fn || tv.binding().is_some())
}

/// Whether `t` holds a cell `pick` takes (told whether the cell is in a
/// function type), each shared node walked once. A reference's parameters
/// are read, its expansion is not.
fn cell_beneath(t: &Type, pick: impl Fn(&TVar, bool) -> bool) -> bool {
    fn go(
        t: &Type,
        in_fn: bool,
        pick: &impl Fn(&TVar, bool) -> bool,
        seen: &mut PinnedKeySet<bool>,
    ) -> ControlFlow<()> {
        ensure_sufficient(|| match t {
            Type::TVar(tv) if pick(tv, in_fn) => ControlFlow::Break(()),
            Type::TVar(_) => ControlFlow::Continue(()),
            t if !seen.visit_part(t, in_fn) => ControlFlow::Continue(()),
            Type::Fn(_) => t.try_for_each_child(&mut |c| go(c, true, pick, seen)),
            t => t.try_for_each_child(&mut |c| go(c, in_fn, pick, seen)),
        })
    }
    go(t, false, &pick, &mut PinnedKeySet::new()).is_break()
}

fn is_empty_ty(t: &Type) -> bool {
    match t {
        Type::Bottom => true,
        Type::Primitive(p) => p.is_empty(),
        _ => false,
    }
}

impl Type {
    /// No value inhabits this type: bottom, the empty primitive set, or
    /// an empty union (a `diff` residual with nothing left).
    #[doc(hidden)]
    pub fn is_uninhabited(&self) -> bool {
        match self {
            Type::Set(ts) => ts.is_empty(),
            t => is_empty_ty(t),
        }
    }

    /// Whether `self` and `other` are one constraint: they differ by a
    /// renaming of their open cells alone ([`renames`]), and each cell
    /// stands at its image's level, rigidity and lower bounds. A walk
    /// over either reads the same.
    pub fn one_constraint(&self, env: &Env, other: &Type) -> bool {
        if !renames(env, self, other) {
            return false;
        }
        let cells = |t: &Type| {
            let cells = std::cell::RefCell::new(SmallVec::<[TVar; 4]>::new());
            t.first_open(&|tv| {
                cells.borrow_mut().push(tv.clone());
                false
            });
            cells.into_inner()
        };
        let (a, b) = (cells(self), cells(other));
        a.len() == b.len()
            && a.iter().zip(b.iter()).all(|(x, y)| {
                let (lx, ly) = (x.cell_lower(), y.cell_lower());
                x.level().is_generic() == y.level().is_generic()
                    && lx.len() == ly.len()
                    && lx.iter().zip(ly.iter()).all(|(p, q)| strictly_identical(p, q))
            })
    }

    /// Whether a walk of `self` is one of `members`' ([`walks_alike`]).
    pub fn walks_as_one_of(&self, members: &[Type], ends: &mut StandingEnds) -> bool {
        members.iter().any(|m| walks_alike(m, self, ends))
    }
}

fn diff_already_normal(before: &Type, after: &Type) -> bool {
    match (before, after) {
        (_, Type::Primitive(p)) if p.is_empty() => true,
        (Type::Set(s), Type::Set(out)) => {
            let mut i = 0;
            for o in out.iter() {
                loop {
                    if i >= s.len() {
                        return false;
                    }
                    let j = i;
                    i += 1;
                    if s[j] == *o {
                        break;
                    }
                }
            }
            true
        }
        (Type::Set(s), t) => s.iter().any(|m| m == t),
        _ => false,
    }
}

/// Structural identity for union-collapse decisions: two unbound
/// cells are identical only when they are one cell (a collapse must not
/// discard a cell whose future binding may diverge), a bound cell is its
/// binding, and inside a function type the cells pair consistently
/// (`fn('a) -> 'a` is `fn('b) -> 'b`, not `fn('a) -> 'b`).
pub(super) fn union_identical(t0: &Type, t1: &Type) -> bool {
    Identity::new(Pairing::ByPosition, &mut NodePairs::default()).same(t0, t1)
}

/// [`union_identical`] with a name read as the definition it means in
/// `env` ([`TypeRef::same_definition`]), filled or not: what a walk has
/// filled so far tells no two types apart.
pub(super) fn union_identical_in(env: &Env, t0: &Type, t1: &Type) -> bool {
    Identity {
        env: Some(env),
        ..Identity::new(Pairing::ByPosition, &mut NodePairs::default())
    }
    .same(t0, t1)
}

/// Whether each of `a` is [`strictly_identical`] to its own member of `b`,
/// whatever the order the members stand in.
pub(super) fn strictly_same_unordered(a: &[Type], b: &[Type]) -> bool {
    if a.len() < 2 || a.len() != b.len() {
        return false;
    }
    let mut taken: SmallVec<[bool; 8]> = smallvec![false; b.len()];
    a.iter().all(|m| {
        let found = b
            .iter()
            .enumerate()
            .find(|(j, n)| !taken[*j] && strictly_identical(m, n))
            .map(|(j, _)| j);
        found.is_some_and(|j| {
            taken[j] = true;
            true
        })
    })
}

/// [`union_identical`] with every unbound cell by identity, inside a
/// function type too: one signature's variables are its own.
pub fn strictly_identical(t0: &Type, t1: &Type) -> bool {
    Identity::new(Pairing::Strict, &mut NodePairs::default()).same(t0, t1)
}

/// [`strictly_identical`] for two [`FnType`]s without wrapping them in [`Type::Fn`].
pub(crate) fn fn_strictly_identical(f0: &FnType, f1: &FnType) -> bool {
    Identity::new(Pairing::Strict, &mut NodePairs::default()).same_fn(f0, f1)
}

/// [`one_type`] with a union's members but its open cells read in order:
/// a narrowing walks two such types alike, where a union of two members
/// one type with each other walks apart from one of them.
pub(super) fn walks_alike(t0: &Type, t1: &Type, ends: &mut StandingEnds) -> bool {
    Identity::new(Pairing::Sets { ends, in_order: true }, &mut NodePairs::default())
        .same(t0, t1)
}

/// Whether the function types `t0` and `t1` differ by a renaming of their
/// open cells alone ([`union_identical_in`]), a scheme's cell beside a live
/// one too: each part of one stands beside its own image in the other.
pub(super) fn renames(env: &Env, t0: &Type, t1: &Type) -> bool {
    Identity {
        env: Some(env),
        ..Identity::new(Pairing::Across, &mut NodePairs::default())
    }
    .same(t0, t1)
}

impl Type {
    /// Whether `self` and `other` are one type but for the names of their
    /// variables: each open cell of one pairs with one of the other
    /// throughout, under the same bounds, and a name means what its
    /// definition expands to.
    pub fn same_up_to_renaming(&self, env: &Env, other: &Type) -> bool {
        Identity {
            env: Some(env),
            expanding: Some(SmallVec::new()),
            ..Identity::new(Pairing::Renaming, &mut NodePairs::default())
        }
        .same(self, other)
    }
}

/// What a union's collapse of its members carries: the alternatives of the
/// join it is for, and the first ambiguity it met.
#[derive(Default)]
pub(super) struct Collapsing {
    /// The alternatives of the join the collapse is for.
    pub(super) alts: Alternatives,
    /// The first pairing of unions by position a collapse met that another
    /// pairing would have made as cheaply.
    pub(super) ambiguity: Option<Box<Ambiguity>>,
}

impl Collapsing {
    pub(super) fn new() -> Self {
        Self::default()
    }

    pub(super) fn joining(alts: SmallVec<[Type; 4]>) -> Self {
        Self { alts: Alternatives::new(alts), ambiguity: None }
    }

    /// What a collapse that may yet fail starts from ([`Self::rewind`]):
    /// whether an ambiguity was met before it.
    pub(super) fn mark(&self) -> bool {
        self.ambiguity.is_some()
    }

    /// Forget the ambiguity a failed collapse met.
    pub(super) fn rewind(&mut self, ambiguous: bool) {
        if !ambiguous {
            self.ambiguity = None
        }
    }

    /// Take the ambiguity `other` met.
    pub(super) fn absorb(&mut self, other: &mut Collapsing) {
        if self.ambiguity.is_none() {
            self.ambiguity = other.ambiguity.take()
        }
    }
}

/// Whether two strictly ascending slices share at least one element.
fn has_overlap(a: &[u32], b: &[u32]) -> bool {
    let (short, long) = if a.len() <= b.len() { (a, b) } else { (b, a) };
    if short.is_empty() {
        return false;
    }
    if short.len() == 1 {
        return long.binary_search(&short[0]).is_ok();
    }
    if short.len().saturating_mul(8) < long.len() {
        return short.iter().any(|x| long.binary_search(x).is_ok());
    }
    let (mut i, mut j) = (0, 0);
    while i < short.len() && j < long.len() {
        match short[i].cmp(&long[j]) {
            std::cmp::Ordering::Equal => return true,
            std::cmp::Ordering::Less => i += 1,
            std::cmp::Ordering::Greater => j += 1,
        }
    }
    false
}

/// The alternatives of a join, with the nodes each holds indexed once while
/// this thread writes no cell.
#[derive(Default)]
pub(super) struct Alternatives {
    alts: SmallVec<[Type; 4]>,
    held: Option<(u64, LPooled<AHashMap<NodeKey, SmallVec<[u32; 2]>>>)>,
}

impl Alternatives {
    pub(super) fn new(alts: SmallVec<[Type; 4]>) -> Self {
        Self { alts, held: None }
    }

    /// Whether one alternative holds both `t0` and `t1`: two members of one
    /// alternative are two, however alike.
    pub(super) fn apart(&mut self, t0: &Type, t1: &Type) -> bool {
        let (Some(k0), Some(k1)) = (t0.node_key(), t1.node_key()) else {
            return false;
        };
        if self.alts.is_empty() {
            return false;
        }
        let writes = cell_writes();
        if self.held.as_ref().is_none_or(|(at, _)| *at != writes) {
            #[cfg(test)]
            HELD_READS.with(|n| n.set(n.get() + 1));
            let mut index: LPooled<AHashMap<NodeKey, SmallVec<[u32; 2]>>> =
                LPooled::take();
            let mut seen = PinnedNodeSet::new();
            for (i, a) in self.alts.iter().enumerate() {
                seen.clear();
                index_held_nodes(a, i as u32, &mut index, &mut seen);
            }
            self.held = Some((writes, index));
        }
        let (_, index) = self.held.as_ref().unwrap();
        let (Some(l0), Some(l1)) = (index.get(&k0), index.get(&k1)) else {
            return false;
        };
        has_overlap(l0, l1)
    }
}

/// [`union_identical`], for a collapse that keeps `t0` in place of `t1`:
/// two live cells are identical only where they are one, and two members
/// of one alternative of the join `collapsing` is for collapse only where
/// they are identical as they stand.
pub(super) fn union_collapses(t0: &Type, t1: &Type, collapsing: &mut Collapsing) -> bool {
    let mark = collapsing.mark();
    let mut found = NodePairs::default();
    let mut id = Identity::new(Pairing::Collapsing(collapsing), &mut found);
    let mut same = id.same(t0, t1);
    let differs_as_standing = id.renamed || id.reordered;
    drop(id);
    if same
        && differs_as_standing
        && collapsing.alts.apart(t0, t1)
        && !strictly_identical(t0, t1)
    {
        same = false;
    }
    if !same {
        collapsing.rewind(mark)
    }
    same
}

/// [`union_identical`] of two members of a union as the source writes it,
/// where no two occurrences of a variable share a cell yet and its name
/// says which one it is: two open cells are identical when they have one
/// name and the same bounds.
pub(super) fn written_identical(t0: &Type, t1: &Type) -> bool {
    Identity::new(Pairing::ByName, &mut NodePairs::default()).same(t0, t1)
}

/// The verdicts of node pairs whose walk read no cell: no variable, and
/// no name whose resolution cell is open. Neither side can change, so a
/// verdict stands through any write. Each pair is held, so an address
/// stays its node's.
#[derive(Default)]
struct Settled(Option<LPooled<AHashMap<(NodeKey, NodeKey), (Type, Type, bool)>>>);

impl Settled {
    fn get(&self, key: (NodeKey, NodeKey)) -> Option<bool> {
        self.0.as_ref().and_then(|m| m.get(&key)).map(|(_, _, same)| *same)
    }

    fn insert(&mut self, key: (NodeKey, NodeKey), t0: &Type, t1: &Type, same: bool) {
        self.0
            .get_or_insert_with(LPooled::take)
            .insert(key, (t0.clone(), t1.clone(), same));
    }
}

/// A union whose members a walk paired with another union's by position,
/// where `typ`, one of the other's members, could as well have gone to
/// either of `members`.
pub(super) struct Ambiguity {
    pub(super) union: SmallVec<[Type; 4]>,
    pub(super) typ: Type,
    pub(super) members: [Type; 2],
}

impl Ambiguity {
    pub(super) fn refusal(&self) -> anyhow::Error {
        AmbiguousMember::new(
            &self.union,
            &self.typ,
            &[&self.members[0], &self.members[1]],
        )
    }
}

/// How [`Identity`] pairs open cells and reads unions.
enum Pairing<'a> {
    /// Open cells pair only with themselves.
    Strict,
    /// Open cells pair only with themselves, and unions are read as sets
    /// of leaves (open cells through `ends`, the rest in order or not).
    Sets { ends: &'a mut StandingEnds, in_order: bool },
    /// From the start ([`Type::same_up_to_renaming`]), open cells of
    /// matching genericity pair consistently by position.
    Renaming,
    /// Inside a function type, generic open cells pair consistently by
    /// position; live, written, and rigid cells pair only with themselves.
    ByPosition,
    /// Like [`Self::ByPosition`], pairing a scheme's cell with a live one
    /// too ([`renames`]).
    Across,
    /// Open cells of one name pair, wherever they stand
    /// ([`written_identical`]).
    ByName,
    /// Like [`Self::ByPosition`] for a union collapse, recording any
    /// pairing ambiguity on the collapse.
    Collapsing(&'a mut Collapsing),
}

impl Pairing<'_> {
    fn for_probe<'b>(&'b mut self, scratch: &'b mut Collapsing) -> Pairing<'b> {
        match self {
            Pairing::Strict => Pairing::Strict,
            Pairing::Sets { ends, in_order } => {
                Pairing::Sets { ends, in_order: *in_order }
            }
            Pairing::Renaming => Pairing::Renaming,
            Pairing::ByPosition => Pairing::ByPosition,
            Pairing::Across => Pairing::Across,
            Pairing::ByName => Pairing::ByName,
            Pairing::Collapsing(_) => Pairing::Collapsing(scratch),
        }
    }

    fn is_strict(&self) -> bool {
        matches!(self, Pairing::Strict | Pairing::Sets { .. })
    }
}

/// Identity of `t0` and `t1`.
struct Identity<'a> {
    pairing: Pairing<'a>,
    /// Names are compared by what they mean here, else by their cells.
    env: Option<&'a Env>,
    /// Inside a function type (or from the start for [`Pairing::ByName`]
    /// and [`Pairing::Renaming`]): the cells paired so far, by address.
    pairs: Option<SmallVec<[(usize, usize); 4]>>,
    /// Quantified cell addresses of the currently active `(Type::Fn, Type::Fn)` pairs.
    fn_quants: Option<(SmallVec<[usize; 4]>, SmallVec<[usize; 4]>)>,
    /// The nodes found identical outside a function type.
    found: &'a mut NodePairs,
    /// Those found inside the function type being compared, which hold
    /// only under its pairing of cells.
    found_in_fn: NodePairs,
    /// Two distinct cells were paired.
    renamed: bool,
    /// Two unions matched out of order via [`strictly_same_unordered`].
    reordered: bool,
    /// How many pairs of distinct cells were paired.
    paired: usize,
    /// The first pairing of unions the walk took by position that another
    /// pairing would have made as cheaply.
    ambiguity: Option<Box<Ambiguity>>,
    /// Where the verdicts of pairs whose walk read no cell go: a plain
    /// walk's alone ([`IdenticalMemo`]), whose every cell read is a
    /// [`Self::same_inner`] of a variable or of a name.
    settled: Option<&'a mut Settled>,
    /// The pair being walked has read a cell so far.
    read_cell: bool,
    /// Where two names mean different definitions, the pairs of
    /// definitions and types whose expansions are being compared
    /// ([`Type::same_up_to_renaming`]); `None` for a walk that tells names
    /// apart by their definitions.
    expanding: Option<SmallVec<[ExpandingPair; 4]>>,
    /// Walking `cell_lower` of a paired cell outside `throws`: do not invent a
    /// new cell pair for distinct open feeders not already paired by `args`.
    in_lower: bool,
    /// Walking a function type's `throws` component.
    in_throws: bool,
}

#[derive(Clone)]
struct ExpandingPair {
    d0: Option<super::TypeDefId>,
    d1: Option<super::TypeDefId>,
    t0: Type,
    t1: Type,
}

const MAX_EXPANSIONS: usize = 64;

impl<'a> Identity<'a> {
    fn new(pairing: Pairing<'a>, found: &'a mut NodePairs) -> Self {
        let pairs =
            matches!(pairing, Pairing::ByName | Pairing::Renaming).then(SmallVec::new);
        Self {
            pairing,
            env: None,
            pairs,
            fn_quants: None,
            found,
            found_in_fn: NodePairs::default(),
            renamed: false,
            reordered: false,
            paired: 0,
            ambiguity: None,
            settled: None,
            read_cell: false,
            expanding: None,
            in_lower: false,
            in_throws: false,
        }
    }

    /// Whether `t0` and `t1`, a name at least one of them, mean one type:
    /// each name expanded through the definition it holds, a pair of
    /// definitions met again inside its own expansion taken as one.
    fn expansions(&mut self, t0: &Type, t1: &Type) -> bool {
        let Some(env) = self.env else { return false };
        let def = |t: &Type| match t {
            Type::Ref(r) => Some(Some(r.resolve_peek(env)?.def_key())),
            _ => Some(None),
        };
        let expand = |t: &Type| match t {
            Type::Ref(_) => t.lookup_ref(env).ok(),
            t => Some(t.clone()),
        };
        let (Some(d0), Some(d1)) = (def(t0), def(t1)) else { return false };
        if let Some(met) = &self.expanding {
            let mut found = NodePairs::default();
            let seen = met.iter().any(|m| {
                if m.d0 != d0 || m.d1 != d1 {
                    return false;
                }
                let mut s0 = Identity {
                    env: Some(env),
                    ..Identity::new(Pairing::Strict, &mut found)
                };
                if !s0.same(&m.t0, t0) {
                    return false;
                }
                let mut s1 = Identity {
                    env: Some(env),
                    ..Identity::new(Pairing::Strict, &mut found)
                };
                s1.same(&m.t1, t1)
            });
            if seen {
                return true;
            }
            if met.len() >= MAX_EXPANSIONS {
                return false;
            }
        }
        let (Some(e0), Some(e1)) = (expand(t0), expand(t1)) else { return false };
        if let Some(met) = &mut self.expanding {
            met.push(ExpandingPair { d0, d1, t0: t0.clone(), t1: t1.clone() });
        }
        let same = self.same(&e0, &e1);
        if let Some(met) = &mut self.expanding {
            met.pop();
        }
        same
    }

    fn same(&mut self, t0: &Type, t1: &Type) -> bool {
        #[cfg(test)]
        IDENTITY_STEPS.with(|n| n.set(n.get() + 1));
        // one shared node is identical to itself, however large; inside a
        // pairing scope every cell must still be recorded in `pairs`
        if self.pairs.is_none() && t0.node_key().is_some_and(|a| t1.node_key() == Some(a))
        {
            return true;
        }
        let pair = match (t0, t1) {
            (Type::Ref(r0), Type::Ref(r1))
                if self.settled.is_some()
                    && !r0.params.is_empty()
                    && !r1.params.is_empty() =>
            {
                t0.node_key().zip(t1.node_key())
            }
            _ => match self.pairs.is_some() {
                true => self.found_in_fn.key(t0, t1),
                false => self.found.key(t0, t1),
            },
        };
        if let Some(pair) = pair {
            if let Some(same) = self.settled.as_ref().and_then(|s| s.get(pair)) {
                return same;
            }
            let cached = match self.pairs.is_some() {
                true => self.found_in_fn.contains(pair),
                false => self.found.contains(pair),
            };
            if cached {
                self.read_cell = true;
                return true;
            }
        }
        let above = mem::replace(&mut self.read_cell, false);
        let same = ensure_sufficient(|| self.same_inner(t0, t1));
        let read_cell = self.read_cell;
        self.read_cell |= above;
        if let Some(pair) = pair {
            match (&mut self.settled, self.pairs.is_some()) {
                (Some(settled), _) if !read_cell => settled.insert(pair, t0, t1, same),
                _ if !same => (),
                (_, false) => self.found.insert(pair, t0, t1),
                (_, true) => self.found_in_fn.insert(pair, t0, t1),
            }
        }
        same
    }

    fn all(&mut self, a: &[Type], b: &[Type]) -> bool {
        a.len() == b.len() && a.iter().zip(b.iter()).all(|(a, b)| self.same(a, b))
    }

    /// Whether the unions `a` and `b` are one, member by member in their
    /// order, unless the members are the same types in another order: a
    /// pairing by position that renames cells yields to the pairing of
    /// members that are cell for cell the same ([`strictly_same_unordered`]),
    /// which renames none. A pairing by position that renames cells where
    /// the members pair some other way at no more renamed cells is the
    /// walk's [`Ambiguity`]: which members are the same is for the program
    /// to say.
    fn same_unions(&mut self, a: &[Type], b: &[Type]) -> bool {
        let pairs = self.pairs.as_ref().map(|p| p.len());
        let renamed = mem::replace(&mut self.renamed, false);
        let same = self.all(a, b);
        if same && self.renamed {
            if strictly_same_unordered(a, b) {
                if let (Some(pairs), Some(n)) = (&mut self.pairs, pairs) {
                    pairs.truncate(n)
                }
                self.renamed = renamed;
                self.reordered = true;
                return true;
            }
            let no_amb = self.ambiguity.is_none()
                && match &self.pairing {
                    Pairing::Collapsing(c) => c.ambiguity.is_none(),
                    _ => true,
                };
            if no_amb && let Some((i, j)) = self.another_pairing(a, b, pairs.unwrap_or(0))
            {
                let found = Box::new(Ambiguity {
                    union: a.iter().cloned().collect(),
                    typ: b[j].clone(),
                    members: [a[i].clone(), a[j].clone()],
                });
                match &mut self.pairing {
                    Pairing::Collapsing(collapsing) => collapsing.ambiguity = Some(found),
                    _ => self.ambiguity = Some(found),
                }
            }
        }
        self.renamed |= renamed;
        same
    }

    /// The first member `i` of `a` and the member `j` of `b` it pairs with,
    /// where the members pair some way other than by position at no more
    /// renamed cells than by position takes. `base` is how many cell pairs
    /// the walk held on entering the unions.
    fn another_pairing(
        &mut self,
        a: &[Type],
        b: &[Type],
        base: usize,
    ) -> Option<(usize, usize)> {
        let n = a.len();
        if n < 2 || n != b.len() {
            return None;
        }
        let mut costs: LPooled<Vec<Option<usize>>> = LPooled::take();
        costs.reserve(n * n);
        for x in a {
            for y in b {
                let mut found = NodePairs::default();
                let mut scratch = Collapsing::new();
                let mut probe = Identity {
                    env: self.env,
                    pairs: self.pairs.as_ref().map(|p| SmallVec::from_slice(&p[..base])),
                    fn_quants: self.fn_quants.clone(),
                    expanding: self.expanding.clone(),
                    ..Identity::new(self.pairing.for_probe(&mut scratch), &mut found)
                };
                costs.push(probe.same(x, y).then_some(probe.paired));
            }
        }
        non_positive_cycle(n, |i, j| costs[i * n + j])
    }

    /// Whether the unions `a` and `b` hold the same members ([`Leaves`]):
    /// an open cell is one only with itself, any other member is one with
    /// another only by a walk of the two.
    fn same_members(&mut self, a: &[Type], b: &[Type]) -> bool {
        let Pairing::Sets { ends, in_order } = &mut self.pairing else {
            unreachable!("a walk of sets")
        };
        let in_order = *in_order;
        let (a, b) = (Leaves::of(a, ends), Leaves::of(b, ends));
        a.cells[..] == b.cells[..]
            && match in_order {
                true => self.all(&a.rest, &b.rest),
                false => self.within(&a.rest, &b.rest) && self.within(&b.rest, &a.rest),
            }
    }

    /// Whether each of `a` is one of `b`.
    fn within(&mut self, a: &[Type], b: &[Type]) -> bool {
        a.iter().all(|m| b.iter().any(|n| self.same(m, n)))
    }

    /// Unordered element-for-element match over `a` and `b` (for cell conjunct lists),
    /// backtracking `pairs`/`renamed`/`paired` on mismatch for small lists.
    fn same_unordered(&mut self, a: &[Type], b: &[Type]) -> bool {
        if a.len() != b.len() {
            return false;
        }
        if a.len() <= 1 {
            return self.all(a, b);
        }
        if a.len() > 8 {
            return self.within(a, b) && self.within(b, a);
        }
        fn backtrack(
            id: &mut Identity<'_>,
            a: &[Type],
            b: &[Type],
            i: usize,
            used: &mut SmallVec<[bool; 8]>,
        ) -> bool {
            if i == a.len() {
                return true;
            }
            for j in 0..b.len() {
                if used[j] {
                    continue;
                }
                let pairs_len = id.pairs.as_ref().map_or(0, |p| p.len());
                let renamed = id.renamed;
                let paired = id.paired;
                if id.same(&a[i], &b[j]) {
                    used[j] = true;
                    if backtrack(id, a, b, i + 1, used) {
                        return true;
                    }
                    used[j] = false;
                }
                if let Some(p) = &mut id.pairs
                    && p.len() > pairs_len
                {
                    p.truncate(pairs_len);
                    id.found_in_fn.clear();
                }
                id.renamed = renamed;
                id.paired = paired;
            }
            false
        }
        let mut used: SmallVec<[bool; 8]> = smallvec::smallvec![false; b.len()];
        backtrack(self, a, b, 0, &mut used)
    }

    fn vars(&mut self, a: IdVar<'_>, b: IdVar<'_>) -> bool {
        let (x, y) = (a.addr(), b.addr());
        let Some(pairs) = &mut self.pairs else {
            return x == y;
        };
        match &self.pairing {
            Pairing::Strict | Pairing::Sets { .. } => x == y,
            Pairing::ByName => {
                if x == y {
                    return true;
                }
                if a.name() != b.name() {
                    return false;
                }
                if !pairs.contains(&(x, y)) {
                    pairs.push((x, y));
                    let (ca, cb) = (a.above(), b.above());
                    return self.all(&ca, &cb);
                }
                true
            }
            Pairing::Renaming
            | Pairing::ByPosition
            | Pairing::Across
            | Pairing::Collapsing(_) => {
                let across = matches!(self.pairing, Pairing::Across);
                if !across && a.is_generic() != b.is_generic() {
                    return false;
                }
                match pairs.iter().find(|(p, q)| *p == x || *q == y) {
                    Some(&(p, q)) => p == x && q == y,
                    None => {
                        if x == y {
                            pairs.push((x, x));
                            let ca = a.above();
                            if !across {
                                return self.all(&ca, &ca);
                            }
                            let kept = self.pairs.as_ref().map_or(0, |p| p.len());
                            if !self.all(&ca, &ca)
                                && let Some(p) = &mut self.pairs
                            {
                                p.truncate(kept)
                            }
                            return true;
                        }
                        if self.in_lower {
                            return false;
                        }
                        if matches!(
                            self.pairing,
                            Pairing::ByPosition | Pairing::Collapsing(_)
                        ) && (!a.is_level_generic()
                            || !b.is_level_generic()
                            || !self.fn_quants.as_ref().is_some_and(|(q0, q1)| {
                                q0.contains(&x) && q1.contains(&y)
                            }))
                        {
                            return false;
                        }
                        pairs.push((x, y));
                        self.renamed = true;
                        self.paired += 1;
                        let (ca, cb) = (a.above(), b.above());
                        if !across {
                            if !self.same_unordered(&ca, &cb) {
                                return false;
                            }
                            let (la, lb) = (a.lower(), b.lower());
                            if la.is_empty() && lb.is_empty() {
                                return true;
                            }
                            let next_in_lower = self.in_lower
                                || (!self.in_throws && self.expanding.is_none());
                            let prev = mem::replace(&mut self.in_lower, next_in_lower);
                            let ok = self.all(&la, &lb);
                            self.in_lower = prev;
                            return ok;
                        }
                        let kept = self.pairs.as_ref().map_or(0, |p| p.len());
                        if !self.same_unordered(&ca, &cb)
                            && let Some(p) = &mut self.pairs
                        {
                            p.truncate(kept)
                        }
                        true
                    }
                }
            }
        }
    }

    // CR claude for claude: [structure/low] This is `vars` again for a rigid: the
    // `ByName` branch and the whole `Renaming`/`Across` branch (the pair lookup, the
    // same-variable case and its rollback, the comparison of bounds, the lower bounds
    // under `in_lower`) are the same lines with `bounds` for `above`. The one real
    // difference is that a rigid is compared by address under `ByPosition` and
    // `Collapsing`. A fix to the pairing made in one and not the other makes identity
    // depend on which form a variable has. `IdVar` already lets `vars` take a cell or a
    // scheme variable: give it a `Rigid` form, compare that form by address under those
    // two pairings, and delete this function, about 85 lines. Found by reading; not
    // run. (x-dup-06)
    fn rigids(&mut self, a: &super::RigidRef, b: &super::RigidRef) -> bool {
        let (x, y) = (a.slot_addr(), b.slot_addr());
        let Some(pairs) = &mut self.pairs else {
            return x == y;
        };
        match &self.pairing {
            Pairing::Strict
            | Pairing::Sets { .. }
            | Pairing::ByPosition
            | Pairing::Collapsing(_) => x == y,
            Pairing::ByName => {
                if x == y {
                    return true;
                }
                if a.name() != b.name() {
                    return false;
                }
                if !pairs.contains(&(x, y)) {
                    pairs.push((x, y));
                    let (ca, cb) = (a.bounds(), b.bounds());
                    return self.all(&ca, &cb);
                }
                true
            }
            Pairing::Renaming | Pairing::Across => {
                let across = matches!(self.pairing, Pairing::Across);
                match pairs.iter().find(|(p, q)| *p == x || *q == y) {
                    Some(&(p, q)) => p == x && q == y,
                    None => {
                        if x == y {
                            pairs.push((x, x));
                            let ca = a.bounds();
                            if !across {
                                return self.all(&ca, &ca);
                            }
                            let kept = self.pairs.as_ref().map_or(0, |p| p.len());
                            if !self.all(&ca, &ca)
                                && let Some(p) = &mut self.pairs
                            {
                                p.truncate(kept)
                            }
                            return true;
                        }
                        if self.in_lower {
                            return false;
                        }
                        pairs.push((x, y));
                        self.renamed = true;
                        self.paired += 1;
                        let (ca, cb) = (a.bounds(), b.bounds());
                        if !across {
                            if !self.same_unordered(&ca, &cb) {
                                return false;
                            }
                            let (la, lb) = (a.lower(), b.lower());
                            if la.is_empty() && lb.is_empty() {
                                return true;
                            }
                            let next_in_lower = self.in_lower
                                || (!self.in_throws && self.expanding.is_none());
                            let prev = mem::replace(&mut self.in_lower, next_in_lower);
                            let ok = self.all(&la, &lb);
                            self.in_lower = prev;
                            return ok;
                        }
                        let kept = self.pairs.as_ref().map_or(0, |p| p.len());
                        if !self.same_unordered(&ca, &cb)
                            && let Some(p) = &mut self.pairs
                        {
                            p.truncate(kept)
                        }
                        true
                    }
                }
            }
        }
    }

    #[inline(never)]
    fn same_inner(&mut self, t0: &Type, t1: &Type) -> bool {
        self.read_cell |= matches!(t0, Type::TVar(_)) || matches!(t1, Type::TVar(_));
        if matches!(self.pairing, Pairing::Sets { .. }) {
            match (members_of(t0), members_of(t1)) {
                (None, None) => (),
                (s0, s1) => {
                    let s0 = s0.as_deref().unwrap_or(slice::from_ref(t0));
                    let s1 = s1.as_deref().unwrap_or(slice::from_ref(t1));
                    return self.same_members(s0, s1);
                }
            }
        }
        match (t0, t1) {
            (Type::TVar(a), Type::TVar(b)) => match (a.binding(), b.binding()) {
                (Some(x), Some(y)) => {
                    (self.pairs.is_none() && a.same_cell(b)) || self.same(&x, &y)
                }
                (None, None) => self.vars(IdVar::Cell(a), IdVar::Cell(b)),
                (None, Some(y)) => {
                    (matches!(y, Type::TVar(_) | Type::Scheme(_))
                        || (matches!(y, Type::Ref(_)) && self.expanding.is_some()))
                        && self.same(t0, &y)
                }
                (Some(x), None) => {
                    (matches!(x, Type::TVar(_) | Type::Scheme(_))
                        || (matches!(x, Type::Ref(_)) && self.expanding.is_some()))
                        && self.same(&x, t1)
                }
            },
            (Type::TVar(a), Type::Scheme(b)) => match a.binding() {
                Some(x) => self.same(&x, t1),
                None => self.vars(IdVar::Cell(a), IdVar::Scheme(b)),
            },
            (Type::Scheme(a), Type::TVar(b)) => match b.binding() {
                Some(y) => self.same(t0, &y),
                None => self.vars(IdVar::Scheme(a), IdVar::Cell(b)),
            },
            (Type::Scheme(a), Type::Scheme(b)) => {
                self.vars(IdVar::Scheme(a), IdVar::Scheme(b))
            }
            (Type::Settled(s), t) => self.same(&s.typ, t),
            (t, Type::Settled(s)) => self.same(t, &s.typ),
            (Type::TVar(a), t) => match a.binding() {
                Some(x) => self.same(&x, t),
                None => {
                    matches!(t, Type::Ref(_))
                        && self.expanding.is_some()
                        && self.expansions(t0, t1)
                }
            },
            (t, Type::TVar(a)) => match a.binding() {
                Some(x) => self.same(t, &x),
                None => {
                    matches!(t, Type::Ref(_))
                        && self.expanding.is_some()
                        && self.expansions(t0, t1)
                }
            },
            (Type::Scheme(_), Type::Ref(_)) | (Type::Ref(_), Type::Scheme(_)) => {
                self.expanding.is_some() && self.expansions(t0, t1)
            }
            (Type::Bottom, Type::Bottom)
            | (Type::Any, Type::Any)
            | (Type::Hole, Type::Hole)
            | (Type::Bound(Bound::Concrete), Type::Bound(Bound::Concrete))
            | (Type::Bound(Bound::Data), Type::Bound(Bound::Data))
            | (Type::Bound(Bound::Function), Type::Bound(Bound::Function))
            | (Type::Bound(Bound::OneNumber), Type::Bound(Bound::OneNumber))
            | (Type::Bound(Bound::NoError), Type::Bound(Bound::NoError))
            | (Type::Bound(Bound::NoFun), Type::Bound(Bound::NoFun))
            | (Type::Bound(Bound::Discernible), Type::Bound(Bound::Discernible))
            | (Type::Bound(Bound::Ordered), Type::Bound(Bound::Ordered))
            | (Type::Bound(Bound::PackData), Type::Bound(Bound::PackData))
            | (Type::Bound(Bound::JsonData), Type::Bound(Bound::JsonData))
            | (Type::Bound(Bound::TomlData), Type::Bound(Bound::TomlData))
            | (Type::Bound(Bound::Singleton), Type::Bound(Bound::Singleton)) => true,
            (Type::App(c0, a0), Type::App(c1, a1)) => {
                self.same(c0, c1) && self.same(a0, a1)
            }
            (Type::Primitive(a), Type::Primitive(b)) => a == b,
            (Type::Param(a), Type::Param(b)) => a == b,
            (Type::Rigid(a), Type::Rigid(b)) => self.rigids(a, b),
            (Type::Local(a), Type::Local(b)) => a == b,
            (
                Type::Abstract { id: i0, params: p0 },
                Type::Abstract { id: i1, params: p1 },
            ) => i0 == i1 && self.all(p0, p1),
            (Type::Ref(r0), Type::Ref(r1)) => {
                let same = match self.env {
                    Some(env) => r0.same_definition(r1, env),
                    None => r0.same_settled_definition(r1).unwrap_or_else(|| {
                        self.read_cell = true;
                        r0.same_filled_definition(r1)
                    }),
                };
                match same {
                    true => self.all(&r0.params, &r1.params),
                    false => self.expanding.is_some() && self.expansions(t0, t1),
                }
            }
            (Type::Ref(_), _) | (_, Type::Ref(_)) if self.expanding.is_some() => {
                self.expansions(t0, t1)
            }
            (Type::Set(s0), Type::Set(s1)) => self.same_unions(s0, s1),
            (Type::Error(a), Type::Error(b))
            | (Type::Array(a), Type::Array(b))
            | (Type::List(a), Type::List(b)) => self.same(a, b),
            (Type::ByRef(m0, a), Type::ByRef(m1, b)) => m0 == m1 && self.same(a, b),
            (Type::Map(m0), Type::Map(m1)) => {
                self.same(&m0.key, &m1.key) && self.same(&m0.value, &m1.value)
            }
            (Type::Tuple(a), Type::Tuple(b)) => self.all(a, b),
            (Type::Struct(a), Type::Struct(b)) => {
                a.len() == b.len()
                    && a.iter()
                        .zip(b.iter())
                        .all(|((n0, x, _), (n1, y, _))| n0 == n1 && self.same(x, y))
            }
            (Type::Variant(tg0, a, _), Type::Variant(tg1, b, _)) => {
                tg0 == tg1 && self.all(a, b)
            }
            (Type::Fn(f0), Type::Fn(f1)) => self.same_fn(f0, f1),
            _ => false,
        }
    }

    fn same_fn(&mut self, f0: &FnType, f1: &FnType) -> bool {
        let outer = !self.pairing.is_strict() && self.pairs.is_none();
        if outer {
            self.pairs = Some(SmallVec::new());
            self.fn_quants = Some((SmallVec::new(), SmallVec::new()));
        }
        let saved_q = self.fn_quants.as_mut().map(|(q0, q1)| {
            let lens = (q0.len(), q1.len());
            f0.each_quantifier_var(|_, qv| match qv {
                QuantVar::Cell(tv) => {
                    if let Some(open) = tv.open_cell() {
                        q0.push(open.cell_addr());
                    }
                }
                QuantVar::Scheme(sr) => q0.push(sr.slot_addr()),
            });
            f1.each_quantifier_var(|_, qv| match qv {
                QuantVar::Cell(tv) => {
                    if let Some(open) = tv.open_cell() {
                        q1.push(open.cell_addr());
                    }
                }
                QuantVar::Scheme(sr) => q1.push(sr.slot_addr()),
            });
            lens
        });
        let by_name = matches!(self.pairing, Pairing::ByName);
        let r = f0.args.len() == f1.args.len()
            && f0.quantifiers.len() == f1.quantifiers.len()
            && (!by_name || f0.quantifiers == f1.quantifiers)
            && f0.args.iter().zip(f1.args.iter()).all(|(a, b)| {
                a.kind.same_shape(&b.kind)
                    && self.same(&a.typ, &b.typ)
                    && match (a.kind.default(), b.kind.default()) {
                        (Some(da), Some(db)) => self.same(da.of(&a.typ), db.of(&b.typ)),
                        _ => true,
                    }
            })
            && match (&f0.vargs, &f1.vargs) {
                (None, None) => true,
                (Some(a), Some(b)) => self.same(a, b),
                _ => false,
            }
            && self.same(&f0.rtype, &f1.rtype)
            && f0.bounds.len() == f1.bounds.len()
            && f0
                .bounds
                .iter()
                .zip(f1.bounds.iter())
                .all(|((n0, b0), (n1, b1))| n0 == n1 && self.same(b0, b1))
            && {
                let prev = mem::replace(&mut self.in_throws, true);
                let ok = self.same(&f0.throws, &f1.throws);
                self.in_throws = prev;
                ok
            };
        if let (Some((l0, l1)), Some((q0, q1))) = (saved_q, &mut self.fn_quants) {
            q0.truncate(l0);
            q1.truncate(l1);
        }
        if outer {
            self.fn_quants = None;
            self.pairs = None;
            self.found_in_fn.clear();
        }
        r
    }
}

enum IdVar<'a> {
    Cell(&'a TVar),
    Scheme(&'a SchemeRef),
}

enum IdSlice<'a> {
    Cow(Cow<'a, [Type]>),
    Small(SmallVec<[Type; 1]>),
}

impl std::ops::Deref for IdSlice<'_> {
    type Target = [Type];
    fn deref(&self) -> &[Type] {
        match self {
            Self::Cow(c) => c,
            Self::Small(s) => s,
        }
    }
}

impl<'a> IdVar<'a> {
    fn addr(&self) -> usize {
        match self {
            Self::Cell(tv) => tv.cell_addr(),
            Self::Scheme(sr) => sr.slot_addr(),
        }
    }
    fn name(&self) -> &str {
        match self {
            Self::Cell(tv) => tv.name.as_str(),
            Self::Scheme(sr) => sr.name().as_str(),
        }
    }
    fn is_generic(&self) -> bool {
        match self {
            Self::Cell(tv) => tv.level().is_generic(),
            Self::Scheme(_) => true,
        }
    }
    fn is_level_generic(&self) -> bool {
        match self {
            Self::Cell(tv) => tv.level() == Level::Generic,
            Self::Scheme(_) => true,
        }
    }
    fn above(&self) -> IdSlice<'a> {
        match self {
            Self::Cell(tv) => IdSlice::Small(tv.cell_above()),
            Self::Scheme(sr) => IdSlice::Cow(sr.bounds()),
        }
    }
    fn lower(&self) -> IdSlice<'a> {
        match self {
            Self::Cell(tv) => IdSlice::Small(tv.cell_lower()),
            Self::Scheme(sr) => IdSlice::Cow(sr.lower()),
        }
    }
}

/// Given an `n x n` cost matrix with finite diagonal `d[i] = cost(i, i)`,
/// find an off-diagonal pair `(i, j)` (`i != j`) belonging to a non-identity
/// permutation of total cost at most `sum_k d[k]`, iff one exists.
///
/// A non-identity permutation of cost `<= sum d[k]` decomposes into disjoint
/// simple cycles of length >= 2 whose edge weights `w(u -> v) = cost(u, v) -
/// d[u]` sum to `<= 0`, so one exists iff the directed graph has a simple
/// non-positive directed cycle.
fn non_positive_cycle(
    n: usize,
    cost: impl Fn(usize, usize) -> Option<usize>,
) -> Option<(usize, usize)> {
    const INF: i64 = i64::MAX / 4;
    if n < 2 {
        return None;
    }
    let mut diag: LPooled<Vec<i64>> = LPooled::take();
    diag.reserve(n);
    for i in 0..n {
        diag.push(cost(i, i)? as i64);
    }
    let mut dist: LPooled<Vec<i64>> = LPooled::take();
    dist.resize(n * n, INF);
    for i in 0..n {
        for j in 0..n {
            if i != j
                && let Some(c) = cost(i, j)
            {
                dist[i * n + j] = c as i64 - diag[i];
            }
        }
    }
    for k in 0..n {
        // Before relaxing through `k`, `dist[k][k]` is the minimum weight of a
        // non-empty closed walk at `k` through `{0..k-1}`, and `{0..k-1}` has
        // no negative cycle. A shortest-length negative closed walk at `k` in
        // `{0..=k}` is therefore guaranteed to be a simple cycle.
        if dist[k * n + k] < 0 {
            let m = k + 1;
            let mut prev_dp: LPooled<Vec<i64>> = LPooled::take();
            let mut cur_dp: LPooled<Vec<i64>> = LPooled::take();
            let mut parent: LPooled<Vec<u32>> = LPooled::take();
            prev_dp.resize(m, INF);
            prev_dp[k] = 0;
            cur_dp.resize(m, INF);
            parent.resize((m + 1) * m, u32::MAX);
            for len in 1..=m {
                cur_dp.fill(INF);
                for u in 0..m {
                    let du = prev_dp[u];
                    if du == INF {
                        continue;
                    }
                    for v in 0..m {
                        if u != v
                            && let Some(c) = cost(u, v)
                        {
                            let cand = du + (c as i64 - diag[u]);
                            if cand < cur_dp[v] {
                                cur_dp[v] = cand;
                                parent[len * m + v] = u as u32;
                            }
                        }
                    }
                }
                if cur_dp[k] < 0 {
                    let mut best = (usize::MAX, usize::MAX);
                    let mut v = k;
                    for step in (1..=len).rev() {
                        let u = parent[step * m + v] as usize;
                        if u < best.0 {
                            best = (u, v);
                        }
                        v = u;
                    }
                    return Some(best);
                }
                mem::swap(&mut prev_dp, &mut cur_dp);
            }
            unreachable!("dist[k][k] < 0 guarantees a negative cycle of length <= k + 1");
        }
        for i in 0..n {
            let dik = dist[i * n + k];
            if dik == INF {
                continue;
            }
            for j in 0..n {
                let dkj = dist[k * n + j];
                if dkj == INF {
                    continue;
                }
                let cand = dik + dkj;
                if cand < dist[i * n + j] {
                    dist[i * n + j] = cand;
                }
            }
        }
    }
    // No negative cycle exists, so `dist[j][i]` is the weight of a simple path
    // `j -> ... -> i`; `w(i, j) + dist[j][i] <= 0` iff `(i, j)` lies on a
    // zero-weight simple cycle.
    for i in 0..n {
        for j in 0..n {
            if i != j
                && let Some(c) = cost(i, j)
                && dist[j * n + i] < INF
                && (c as i64 - diag[i]) + dist[j * n + i] <= 0
            {
                return Some((i, j));
            }
        }
    }
    None
}

/// Two same-named refs to one definition with identical params.
fn same_ref(env: &Env, r0: &TypeRef, r1: &TypeRef) -> bool {
    r0.same_definition(r1, env)
        && r0.params.len() == r1.params.len()
        && r0.params.iter().zip(r1.params.iter()).all(|(a, b)| union_identical(a, b))
}

/// The members of the union `t` stands for through its bindings.
fn members_of(t: &Type) -> Option<TypSlice<Type>> {
    t.with_deref(|t| match t {
        Some(Type::Set(ms)) => Some(ms.clone()),
        _ => None,
    })
}

/// The members of a union ([`members_of`]), nested unions flattened:
/// its open cells by address, sorted, each once, and the rest.
struct Leaves {
    cells: LPooled<Vec<usize>>,
    rest: LPooled<Vec<Type>>,
}

impl Leaves {
    fn of(ms: &[Type], ends: &mut StandingEnds) -> Self {
        let mut l = Self { cells: LPooled::take(), rest: LPooled::take() };
        l.add(ms, ends);
        l.cells.sort_unstable();
        l.cells.dedup();
        l
    }

    fn add(&mut self, ms: &[Type], ends: &mut StandingEnds) {
        for m in ms {
            #[cfg(test)]
            IDENTITY_STEPS.with(|n| n.set(n.get() + 1));
            if let Type::TVar(tv) = m
                && let Some(c) = ends.open_cell(tv)
            {
                self.cells.push(c);
                continue;
            }
            match members_of(m) {
                Some(ms) => ensure_sufficient(|| self.add(&ms, ends)),
                None => self.rest.push(m.clone()),
            }
        }
    }
}

/// The one alternative `ts` are, `⊥` aside: the same node, however many
/// times it stands. It joins nothing, so a union it holds keeps its
/// members as they stand.
fn sole<'a>(ts: &[&'a Type]) -> Option<&'a Type> {
    let mut held = ts.iter().copied().filter(|t| !matches!(t, Type::Bottom));
    let one = held.next()?;
    let node = one.node_key();
    held.all(|t| node.is_some() && t.node_key() == node).then_some(one)
}

/// Index every node that stands somewhere in `t`, through its bindings,
/// under alternative `alt`.
fn index_held_nodes(
    t: &Type,
    alt: u32,
    index: &mut AHashMap<NodeKey, SmallVec<[u32; 2]>>,
    seen: &mut PinnedNodeSet,
) {
    ensure_sufficient(|| match t {
        Type::TVar(tv) => {
            if let Some(b) = tv.binding() {
                index_held_nodes(&b, alt, index, seen)
            }
        }
        t => {
            if !seen.visit_part(t) {
                return;
            }
            if let Some(k) = t.node_key() {
                let list = index.entry(k).or_default();
                if list.last() != Some(&alt) {
                    list.push(alt);
                }
            }
            t.for_each_child(&mut |c| index_held_nodes(c, alt, index, seen));
        }
    })
}

/// The alternatives `ts` are members of, `tags[i]` the one `ts[i]` is of,
/// each of two or more members a union of them.
fn alternatives(ts: &[&Type], tags: &[u32]) -> SmallVec<[Type; 4]> {
    let mut by_tag: LPooled<AHashMap<u32, usize>> = LPooled::take();
    let mut groups: LPooled<Vec<SmallVec<[Type; 2]>>> = LPooled::take();
    for (t, &tag) in ts.iter().zip(tags) {
        match by_tag.get(&tag) {
            Some(&idx) => groups[idx].push((*t).clone()),
            None => {
                let idx = groups.len();
                by_tag.insert(tag, idx);
                groups.push(smallvec![(*t).clone()]);
            }
        }
    }
    groups
        .drain(..)
        .map(|mut ms| match ms.len() {
            1 => ms.remove(0),
            _ => Type::Set(TypSlice::from_iter(ms)),
        })
        .collect()
}

/// The two-member union of `a` and `b`.
fn pair(a: &Type, b: &Type) -> Type {
    Type::Set(TypSlice::from_iter([a.clone(), b.clone()]))
}

/// How a union treats two applications of one definition that differ
/// in a parameter the body does not hold linearly.
#[derive(Clone, Copy, PartialEq, Eq)]
enum Merge {
    Exact,
    Supertype,
}

impl Type {
    /// Same-named refs `self` (`t0`) and `t` (`t1`): identical params are
    /// one member; one differing param merges param-wise when the merge
    /// holds both (a probe, so only a covariant param merges) and, for an
    /// exact union, the param stands once in the body outside any
    /// collection, so the merge holds no mixed value; more than one would
    /// invent pairs, so they stay two members.
    fn union_ref_params(
        &self,
        env: &Env,
        hist: &mut RefHist<AHashMap<RefPair, Type>>,
        merge: Merge,
        collapsing: &mut Collapsing,
        t0: &TypeRef,
        t1: &TypeRef,
        t: &Self,
    ) -> Result<Self> {
        let mark = collapsing.mark();
        let mut differing = None;
        for (i, (a, b)) in t0.params.iter().zip(t1.params.iter()).enumerate() {
            if !union_collapses(a, b, collapsing) {
                if differing.is_some() {
                    collapsing.rewind(mark);
                    return Ok(pair(self, t));
                }
                differing = Some((i, (a, b)));
            }
        }
        let Some((i, (p0, p1))) = differing else {
            return Ok(self.clone());
        };
        if merge == Merge::Exact
            && !t0.resolve_in(env).is_some_and(|d| d.param_is_linear(i))
        {
            collapsing.rewind(mark);
            return Ok(pair(self, t));
        }
        let mut params: LPooled<Vec<Type>> = t0.params.iter().cloned().collect();
        params[i] = p0.union_int(env, hist, merge, collapsing, p1)?;
        let merged =
            Type::Ref(TypArc::new(t0.with_params(TypSlice::from_iter(params.drain(..)))));
        if merged.decided_holds(env, self)? && merged.decided_holds(env, t)? {
            Ok(merged)
        } else {
            collapsing.rewind(mark);
            Ok(pair(self, t))
        }
    }

    fn union_int(
        &self,
        env: &Env,
        hist: &mut RefHist<AHashMap<RefPair, Type>>,
        merge: Merge,
        collapsing: &mut Collapsing,
        t: &Self,
    ) -> Result<Self> {
        ensure_sufficient(|| self.union_inner(env, hist, merge, collapsing, t))
    }

    fn union_inner(
        &self,
        env: &Env,
        hist: &mut RefHist<AHashMap<RefPair, Type>>,
        merge: Merge,
        collapsing: &mut Collapsing,
        t: &Self,
    ) -> Result<Self> {
        if let Type::App(c, a) = self
            && let Some(filled) = Type::app_filled(c, a)
        {
            return filled.union_int(env, hist, merge, collapsing, t);
        }
        if let Type::App(c, a) = t
            && let Some(filled) = Type::app_filled(c, a)
        {
            return self.union_int(env, hist, merge, collapsing, &filled);
        }
        match (self, t) {
            (Type::Bottom, t) | (t, Type::Bottom) => Ok(t.clone()),
            (Type::Primitive(p), t) | (t, Type::Primitive(p)) if p.is_empty() => {
                Ok(t.clone())
            }
            (Type::Ref(t0), Type::Ref(t1))
                if t0.same_definition(t1, env) && t0.params.len() == t1.params.len() =>
            {
                t0.hold_bounds_with(t1, env, true)?;
                self.union_ref_params(env, hist, merge, collapsing, t0, t1, t)
            }
            (tr @ Type::Ref(_), t) | (t, tr @ Type::Ref(_)) => {
                let key = if matches!(self, Type::Ref(_)) {
                    (hist.ref_id(tr, env), hist.ref_id(t, env))
                } else {
                    (hist.ref_id(t, env), hist.ref_id(tr, env))
                };
                if let Some(u) = hist.get(&key) {
                    return Ok(u.clone());
                }
                let e = tr.lookup_ref(env)?;
                hist.insert(key, tr.clone());
                let r = if matches!(self, Type::Ref(_)) {
                    e.union_int(env, hist, merge, collapsing, t)
                } else {
                    t.union_int(env, hist, merge, collapsing, &e)
                };
                hist.remove(&key);
                r
            }
            (t0 @ Type::Abstract { .. }, t1 @ Type::Abstract { .. })
                if union_collapses(t0, t1, collapsing) =>
            {
                Ok(self.clone())
            }
            (t0 @ Type::Abstract { .. }, t1) | (t0, t1 @ Type::Abstract { .. }) => {
                Ok(pair(t0, t1))
            }
            (Type::Any, _) | (_, Type::Any) => Ok(Type::Any),
            (Type::Primitive(s0), Type::Primitive(s1)) => {
                let mut s = *s0;
                s.insert(*s1);
                Ok(Type::Primitive(s))
            }
            (Type::Primitive(p), Type::Array(_))
            | (Type::Array(_), Type::Primitive(p))
                if p.contains(Typ::Array) =>
            {
                Ok(Type::Primitive(*p))
            }
            (Type::Primitive(p), Type::Map { .. })
            | (Type::Map { .. }, Type::Primitive(p))
                if p.contains(Typ::Map) =>
            {
                Ok(Type::Primitive(*p))
            }
            (Type::Primitive(p), Type::Error(_))
            | (Type::Error(_), Type::Primitive(p))
                if p.contains(Typ::Error) =>
            {
                Ok(Type::Primitive(*p))
            }
            (Type::Error(e0), Type::Error(e1)) => Ok(Type::Error(TypArc::new(
                e0.union_int(env, hist, merge, collapsing, e1)?,
            ))),
            (Type::Set(s0), Type::Set(s1)) => Ok(Type::Set(TypSlice::from_iter(
                s0.iter().cloned().chain(s1.iter().cloned()),
            ))),
            (Type::Set(s), t) | (t, Type::Set(s)) => Ok(Type::Set(TypSlice::from_iter(
                s.iter().cloned().chain(iter::once(t.clone())),
            ))),
            (u @ Type::Variant(tg0, t0, at), t @ Type::Variant(tg1, t1, _)) => {
                // Component-wise union is exact only when at most one
                // position differs: `P(A, X) ∪ `P(B, Y) is not
                // `P([A, B], [X, Y]) (that invents `P(A, Y)).
                let at_most_one_diff = |collapsing: &mut Collapsing| {
                    let mark = collapsing.mark();
                    let mut diffs = 0usize;
                    for (a, b) in t0.iter().zip(t1.iter()) {
                        if !union_collapses(a, b, collapsing) {
                            diffs += 1;
                            if diffs > 1 {
                                break;
                            }
                        }
                    }
                    collapsing.rewind(mark);
                    diffs <= 1
                };
                if tg0 == tg1 && t0.len() == t1.len() && at_most_one_diff(collapsing) {
                    let mut typs = t0
                        .iter()
                        .zip(t1.iter())
                        .map(|(t0, t1)| t0.union_int(env, hist, merge, collapsing, t1))
                        .collect::<Result<LPooled<Vec<_>>>>()?;
                    Ok(Type::Variant(
                        tg0.clone(),
                        TypSlice::from_iter(typs.drain(..)),
                        *at,
                    ))
                } else {
                    Ok(pair(u, t))
                }
            }
            (t0 @ Type::TVar(_), t1 @ Type::TVar(_))
                if union_collapses(t0, t1, collapsing) =>
            {
                Ok(t0.clone())
            }
            // A bound cell unions as its binding; an unbound cell
            // stays its own member.
            (Type::TVar(tv), t1) => match tv.binding() {
                Some(b) => b.union_int(env, hist, merge, collapsing, t1),
                None => Ok(pair(self, t1)),
            },
            (t0, Type::TVar(tv)) => match tv.binding() {
                Some(b) => t0.union_int(env, hist, merge, collapsing, &b),
                None => Ok(pair(t0, t)),
            },
            // Everything left of one variant is kept once if identical,
            // else as two members.
            (t0, t1)
                if std::mem::discriminant(t0) == std::mem::discriminant(t1)
                    && union_collapses(t0, t1, collapsing) =>
            {
                Ok(t0.clone())
            }
            (t0, t1) => Ok(pair(t0, t1)),
        }
    }

    /// The union of `ts`, which may widen an application's parameter
    /// that recurses or sits under a collection (`L<i64> ∪ L<string>` is
    /// `L<[i64, string]>`, which holds mixed lists): a type for the values
    /// of `ts`.
    pub fn union(env: &Env, ts: &[&Type]) -> Result<Self> {
        Self::union_with(env, Merge::Supertype, ts)
    }

    /// [`Self::union_exact`] of the parts `ts` the alternatives of a
    /// pattern take from the members that reach them, `tags[i]` the
    /// alternative `ts[i]` is of: the parts of one alternative are members
    /// of one union, and two of them that differ by a renaming of their
    /// cells are two.
    pub fn union_exact_of_parts(env: &Env, ts: &[&Type], tags: &[u32]) -> Result<Self> {
        Self::union_tagged(env, Merge::Exact, ts, tags)
    }

    fn union_with(env: &Env, merge: Merge, ts: &[&Type]) -> Result<Self> {
        Self::union_joining(env, merge, ts, || ts.iter().map(|t| (*t).clone()).collect())
    }

    /// [`Self::union_with`] of `ts`, `tags[i]` the alternative `ts[i]` is a
    /// member of: members of one alternative collapse only where
    /// identical as they stand.
    fn union_tagged(env: &Env, merge: Merge, ts: &[&Type], tags: &[u32]) -> Result<Self> {
        Self::union_joining(env, merge, ts, || alternatives(ts, tags))
    }

    fn union_joining(
        env: &Env,
        merge: Merge,
        ts: &[&Type],
        alts: impl FnOnce() -> SmallVec<[Type; 4]>,
    ) -> Result<Self> {
        if let Some(one) = sole(ts) {
            return Ok(one.normalize());
        }
        let mut iter = ts.iter().copied();
        let Some(first) = iter.next() else {
            return Ok(Type::Primitive(BitFlags::empty()));
        };
        let mut hist = RefHist::new();
        let mut collapsing = Collapsing::joining(alts());
        let mut acc = first.clone();
        for t in iter {
            acc = acc.union_int(env, &mut hist, merge, &mut collapsing, t)?;
        }
        let acc = acc.normalize_collapsing(&mut collapsing);
        if let Some(a) = collapsing.ambiguity.take() {
            return Err(a.refusal());
        }
        Ok(acc)
    }

    fn diff_int(&self, env: &Env, hist: &mut DiffHist, t: &Self) -> Result<Self> {
        #[cfg(test)]
        DIFF_STEPS.with(|n| n.set(n.get() + 1));
        hist.part(|hist| self.diff_part(env, hist, t))
    }

    /// [`Self::diff_int`], [`DiffHist::over_cut`] this pair's alone.
    fn diff_part(&self, env: &Env, hist: &mut DiffHist, t: &Self) -> Result<Self> {
        let Some(key) = hist.parts_key(self, t) else {
            return ensure_sufficient(|| self.diff_inner(env, hist, t));
        };
        let writes = cell_writes();
        if memo_on()
            && let Some(done) = hist
                .parts
                .get()
                .and_then(|m| m.get(&key))
                .filter(|Kept { answer: (k, at), .. }| {
                    *at == writes && hist.path_clear_of(&k.reached)
                })
                .map(|Kept { answer: (k, _), .. }| k.clone())
        {
            return Ok(hist.replay(done));
        }
        let depth = hist.hist.len() + 1;
        let (r, cut, reached) =
            hist.scoped(|hist| ensure_sufficient(|| self.diff_inner(env, hist, t)));
        if cut >= depth
            && cell_writes() == writes
            && let Ok(d) = &r
        {
            let done =
                (Done { answer: d.clone(), reached, over_cut: hist.over_cut }, writes);
            hist.parts.get_mut().insert(key, Kept::new(done, self, t));
        }
        r
    }

    fn diff_inner(&self, env: &Env, hist: &mut DiffHist, t: &Self) -> Result<Self> {
        if let Type::App(c, a) = self
            && let Some(filled) = Type::app_filled(c, a)
        {
            return filled.diff_int(env, hist, t);
        }
        if let Type::App(c, a) = t
            && let Some(filled) = Type::app_filled(c, a)
        {
            return self.diff_int(env, hist, &filled);
        }
        match (self, t) {
            (Type::Settled(s), t) => s.typ.diff_int(env, hist, t),
            (t, Type::Settled(s)) => t.diff_int(env, hist, &s.typ),
            (Type::Ref(tr0), Type::Ref(tr1)) if same_ref(env, tr0, tr1) => {
                tr0.hold_bounds_with(tr1, env, true)?;
                Ok(Type::Primitive(BitFlags::empty()))
            }
            (t0 @ Type::Ref(_), t1) | (t0, t1 @ Type::Ref(_)) => {
                let key = (hist.hist.ref_id(t0, env), hist.hist.ref_id(t1, env));
                let kept = key.0.is_some() && key.1.is_some() && !keyed_loosely(self);
                let defs = hist.unfoldings.def_pair(env, t0, t1);
                if kept
                    && memo_on()
                    && let Some(done) = hist
                        .done
                        .get()
                        .and_then(|m| m.get(&key))
                        .filter(|k| hist.path_clear_of(&k.answer.reached))
                        .map(|k| k.answer.clone())
                {
                    return Ok(hist.replay(done));
                }
                if let Some((r, depth)) = hist.hist.get(&key) {
                    let r = r.clone();
                    hist.cut = hist.cut.min(*depth);
                    hist.reach(Reach::Pair(key));
                    hist.holds(CUT);
                    return Ok(r);
                }
                // a pair met again inside its own difference subtracts
                // nothing: assuming it covered would drop what it did not
                if let (Some(k), Some(defs)) = (hist.unfoldings.again(defs), defs) {
                    let depth = hist.hist.get(&k).map_or(0, |(_, d)| *d);
                    hist.cut = hist.cut.min(depth);
                    hist.reach(Reach::Defs(defs));
                    hist.holds(CUT);
                    return Ok(self.clone());
                }
                if !hist.pairs.unfold() {
                    hist.cut = 0;
                    hist.widened = true;
                    hist.holds(CUT);
                    return Ok(self.clone());
                }
                #[cfg(test)]
                DIFF_PAIRS.with(|n| n.set(n.get() + 1));
                let t0 = t0.lookup_ref(env)?;
                let t1 = t1.lookup_ref(env)?;
                let depth = hist.hist.len() + 1;
                hist.hist.insert(key, (self.clone(), depth));
                hist.unfoldings.enter(defs, key);
                let (r, cut, reached) = hist.scoped(|hist| {
                    hist.reach(Reach::Pair(key));
                    if let Some(defs) = defs {
                        hist.reach(Reach::Defs(defs));
                    }
                    // a residual keeps the name of a union or an error it took
                    // nothing from (the two a difference builds anew): a later
                    // pair is keyed by it, and met again
                    t0.diff_int(env, hist, &t1).map(|d| match self {
                        Type::Ref(_) if union_identical(&d, &t0) => self.clone(),
                        _ => d,
                    })
                });
                hist.unfoldings.leave(defs);
                hist.hist.remove(&key);
                if kept
                    && cut >= depth
                    && let Ok(d) = &r
                {
                    let done =
                        Done { answer: d.clone(), reached, over_cut: hist.over_cut };
                    hist.done.get_mut().insert(key, Kept::new(done, self, t));
                }
                r
            }
            (Type::Set(s0), Type::Set(s1)) => {
                let mut s: LPooled<Vec<Type>> = LPooled::take();
                for m in s0.iter() {
                    let less = |hist: &mut DiffHist| {
                        s1.iter().try_fold(m.clone(), |d, t| d.diff_int(env, hist, t))
                    };
                    s.push(hist.part(less)?);
                }
                Ok(Self::flatten_set(s.drain(..).filter(|d| !is_empty_ty(d))))
            }
            (Type::Set(s), t) => {
                let mut diffs: LPooled<Vec<Type>> = LPooled::take();
                let mut partial = false;
                for m in s.iter() {
                    let d = m.diff_int(env, hist, t)?;
                    if !is_empty_ty(&d) && d != *m {
                        partial = true;
                    }
                    diffs.push(d);
                }
                if partial {
                    Ok(Self::flatten_set(diffs.drain(..).filter(|d| !is_empty_ty(d))))
                } else {
                    diffs.retain(|d| !is_empty_ty(d));
                    Ok(match diffs.len() {
                        0 => Type::Primitive(BitFlags::empty()),
                        1 => diffs.pop().unwrap(),
                        _ => Type::Set(TypSlice::from_iter(diffs.drain(..))),
                    })
                }
            }
            (t, Type::Set(s)) => {
                let mut t = t.clone();
                for st in s.iter() {
                    t = t.diff_int(env, hist, st)?;
                }
                Ok(t)
            }
            (Type::Tuple(_), Type::Tuple(_))
            | (Type::Struct(_), Type::Struct(_))
            | (Type::Variant(..), Type::Variant(..)) => {
                if union_identical(self, t) {
                    Ok(Type::Primitive(BitFlags::empty()))
                } else {
                    Ok(self.diff_one_part(env, hist, t)?.unwrap_or_else(|| self.clone()))
                }
            }
            (Type::Map(m0), Type::Map(m1)) => {
                let covered = same_type(self, t)
                    || (is_empty_ty(&m0.key.diff_int(env, hist, &m1.key)?)
                        && is_empty_ty(&m0.value.diff_int(env, hist, &m1.value)?));
                match covered {
                    true => Ok(Type::Primitive(BitFlags::empty())),
                    false => {
                        hist.over_cut = hist.over_cut.min(CUT);
                        Ok(self.clone())
                    }
                }
            }
            (Type::Map { .. }, Type::Primitive(p)) => {
                if p.contains(Typ::Map) {
                    Ok(Type::Primitive(BitFlags::empty()))
                } else {
                    Ok(self.clone())
                }
            }
            (Type::Primitive(p), Type::Map(m)) => {
                if is_any(&m.key) && is_any(&m.value) {
                    let mut p = *p;
                    p.remove(Typ::Map);
                    Ok(Type::Primitive(p))
                } else {
                    Ok(Type::Primitive(*p))
                }
            }
            (Type::Fn(_), Type::Fn(_)) => {
                if same_type(self, t) {
                    Ok(Type::Primitive(BitFlags::empty()))
                } else {
                    Ok(self.clone())
                }
            }
            // Bindings are cloned out: the recursion may lock these cells.
            (Type::TVar(tv0), t1 @ Type::TVar(tv1)) => {
                if tv0.same_cell(tv1) {
                    return Ok(Type::Primitive(BitFlags::empty()));
                }
                Ok(match (tv0.binding(), tv1.binding()) {
                    (None, None) => Type::TVar(tv0.clone()),
                    (None, Some(t1)) => self.diff_int(env, hist, &t1)?,
                    (Some(t0), None) => t0.diff_int(env, hist, t1)?,
                    (Some(t0), Some(t1)) => t0.diff_int(env, hist, &t1)?,
                })
            }
            (_, Type::Any) => Ok(Type::Primitive(BitFlags::empty())),
            (Type::TVar(tv), t) => Ok(match tv.binding() {
                Some(tv) => tv.diff_int(env, hist, t)?,
                None => self.clone(),
            }),
            (t, Type::TVar(tv)) => Ok(match tv.binding() {
                Some(tv) => t.diff_int(env, hist, &tv)?,
                None => self.clone(),
            }),
            // A collection that fails an element type test may still hold
            // elements that pass it: one that is not all `t1` is any
            // collection of `t0`, so only a `t1` covering every element
            // subtracts anything.
            (Type::List(t0), Type::List(t1)) | (Type::Array(t0), Type::Array(t1)) => {
                let covered =
                    union_identical(t0, t1) || is_empty_ty(&t0.diff_int(env, hist, t1)?);
                match covered {
                    true => Ok(Type::Primitive(BitFlags::empty())),
                    false => {
                        hist.over_cut = hist.over_cut.min(CUT);
                        Ok(self.clone())
                    }
                }
            }
            (Type::Primitive(p), Type::Array(t)) => {
                if is_any(t) {
                    let mut s = *p;
                    s.remove(Typ::Array);
                    Ok(Type::Primitive(s))
                } else {
                    Ok(Type::Primitive(*p))
                }
            }
            (Type::Array(_), Type::Primitive(p)) => {
                if p.contains(Typ::Array) {
                    Ok(Type::Primitive(BitFlags::empty()))
                } else {
                    Ok(self.clone())
                }
            }
            (Type::Any, _) => Ok(Type::Any),
            (Type::Primitive(s0), Type::Primitive(s1)) => {
                let mut s = *s0;
                s.remove(*s1);
                Ok(Type::Primitive(s))
            }
            (Type::Primitive(p), Type::Error(e)) => {
                if is_any(e) {
                    let mut s = *p;
                    s.remove(Typ::Error);
                    Ok(Type::Primitive(s))
                } else {
                    Ok(Type::Primitive(*p))
                }
            }
            (Type::Error(_), Type::Primitive(p)) => {
                if p.contains(Typ::Error) {
                    Ok(Type::Primitive(BitFlags::empty()))
                } else {
                    Ok(self.clone())
                }
            }
            (Type::Error(e0), Type::Error(e1)) => {
                if union_identical(e0, e1) {
                    Ok(Type::Primitive(BitFlags::empty()))
                } else {
                    match e0.diff_int(env, hist, e1)? {
                        d if is_empty_ty(&d) => Ok(Type::Primitive(BitFlags::empty())),
                        d if hist.over_cut >= Some(ERRORS_OVER_CUT)
                            || union_identical(&d, e0) =>
                        {
                            hist.over_cut = hist.over_cut.min(CUT);
                            Ok(self.clone())
                        }
                        d => {
                            hist.over_cut = hist.over_cut.map(|n| n + 1);
                            Ok(Type::Error(TypArc::new(d)))
                        }
                    }
                }
            }
            (Type::ByRef(m0, t0), Type::ByRef(m1, t1)) => {
                if (m0 == m1 || *m1 == super::Mutability::Shared)
                    && union_identical(t0, t1)
                {
                    Ok(Type::Primitive(BitFlags::empty()))
                } else {
                    Ok(self.clone())
                }
            }
            (Type::Abstract { .. }, Type::Abstract { .. })
            | (Type::App(..), Type::App(..))
            | (Type::Hole, Type::Hole)
            | (Type::Bound(_), Type::Bound(_))
                if same_type(self, t) =>
            {
                Ok(Type::Primitive(BitFlags::empty()))
            }
            (Type::Param(a), Type::Param(b)) if a == b => {
                Ok(Type::Primitive(BitFlags::empty()))
            }
            (Type::Rigid(a), Type::Rigid(b)) if a.same_rigid(b) => {
                Ok(Type::Primitive(BitFlags::empty()))
            }
            (Type::Scheme(a), Type::Scheme(b)) if a.same_scheme(b) => {
                Ok(Type::Primitive(BitFlags::empty()))
            }
            (Type::Local(a), Type::Local(b)) if a == b => {
                Ok(Type::Primitive(BitFlags::empty()))
            }
            (Type::Param(_), _)
            | (_, Type::Param(_))
            | (Type::Rigid(_), _)
            | (_, Type::Rigid(_))
            | (Type::Scheme(_), _)
            | (_, Type::Scheme(_))
            | (Type::Local(_), _)
            | (_, Type::Local(_))
            | (Type::Abstract { .. }, _)
            | (_, Type::Abstract { .. })
            | (Type::App(..), _)
            | (_, Type::App(..))
            | (Type::Hole, _)
            | (_, Type::Hole)
            | (Type::Bound(_), _)
            | (_, Type::Bound(_))
            | (Type::Fn(_), _)
            | (_, Type::Fn(_))
            | (Type::Array(_), _)
            | (_, Type::Array(_))
            | (Type::List(_), _)
            | (_, Type::List(_))
            | (Type::Tuple(_), _)
            | (_, Type::Tuple(_))
            | (Type::Struct(_), _)
            | (_, Type::Struct(_))
            | (Type::Variant(_, _, _), _)
            | (_, Type::Variant(_, _, _))
            | (Type::ByRef(..), _)
            | (_, Type::ByRef(..))
            | (Type::Error(_), _)
            | (_, Type::Error(_))
            | (Type::Primitive(_), _)
            | (_, Type::Primitive(_))
            | (Type::Bottom, _)
            | (Type::Map { .. }, _) => Ok(self.clone()),
        }
    }

    /// The values of `self` that are not values of `t`, or more where the
    /// walk's pair budget stopped it subtracting.
    pub fn diff(&self, env: &Env, t: &Self) -> Result<Self> {
        Ok(self.diff_walk(env, t)?.0)
    }

    /// The values of `self` that are not values of `t`, `None` where a
    /// budget left [`Self::diff`] wider: a caller that reads what a
    /// difference left out needs this one.
    pub fn diff_exact(&self, env: &Env, t: &Self) -> Result<Option<Self>> {
        let (d, widened) = self.diff_walk(env, t)?;
        Ok((!widened).then_some(d))
    }

    /// The tuple, struct or variant `self` less `t`, a product of its
    /// shape, where every position but one is held by `t`'s
    /// ([`held_by_shape`]) and a union there loses whole members to `t`'s
    /// part: `self` with that position's difference. `None` where there is
    /// no such position, or its difference is not a union of the members
    /// it had.
    fn diff_one_part(
        &self,
        env: &Env,
        hist: &mut DiffHist,
        t: &Self,
    ) -> Result<Option<Self>> {
        let (p0, p1): (SmallVec<[&Type; 4]>, SmallVec<[&Type; 4]>) = match (self, t) {
            (Type::Tuple(a), Type::Tuple(b)) => (a.iter().collect(), b.iter().collect()),
            (Type::Variant(tag0, a, _), Type::Variant(tag1, b, _)) if tag0 == tag1 => {
                (a.iter().collect(), b.iter().collect())
            }
            (Type::Struct(a), Type::Struct(b))
                if a.len() == b.len()
                    && a.iter().zip(b.iter()).all(|(x, y)| x.0 == y.0) =>
            {
                (
                    a.iter().map(|(_, t, _)| t).collect(),
                    b.iter().map(|(_, t, _)| t).collect(),
                )
            }
            _ => return Ok(None),
        };
        if p0.len() != p1.len() {
            return Ok(None);
        }
        let mut shrunk: SmallVec<[(usize, Type); 4]> = SmallVec::new();
        for (i, (a, b)) in p0.iter().zip(p1.iter()).enumerate() {
            if held_by_shape(env, hist, a, b) {
                continue;
            }
            if matches!(
                a.deref_cloned(),
                Some(Type::Ref(ref tr))
                    if tr
                        .resolve_peek(env)
                        .is_some_and(|d| hist.unfoldings.is_recursive(env, &d))
            ) {
                return Ok(None);
            }
            let d = a.diff_int(env, hist, b)?;
            if is_empty_ty(&d) {
                continue;
            }
            if union_identical(&d, a) {
                return Ok(None);
            }
            shrunk.push((i, d));
        }
        if shrunk.is_empty() {
            return Ok(Some(Type::Primitive(BitFlags::empty())));
        }
        let rebuild = |replace_idx: usize, replace_ty: &Type| -> Self {
            let part = |j: usize, t: &Type| {
                if j == replace_idx { replace_ty.clone() } else { t.clone() }
            };
            match self {
                Type::Tuple(a) => {
                    Type::Tuple(a.iter().enumerate().map(|(j, t)| part(j, t)).collect())
                }
                Type::Variant(tag, a, at) => Type::Variant(
                    tag.clone(),
                    a.iter().enumerate().map(|(j, t)| part(j, t)).collect(),
                    *at,
                ),
                Type::Struct(a) => Type::Struct(
                    a.iter()
                        .enumerate()
                        .map(|(j, (n, t, at))| (n.clone(), part(j, t), *at))
                        .collect(),
                ),
                _ => unreachable!(),
            }
        };
        if shrunk.len() == 1 {
            let (i, d) = &shrunk[0];
            return Ok(Some(rebuild(*i, d)));
        }
        if shrunk.len() > 4 {
            return Ok(None);
        }
        let branches: SmallVec<[Type; 4]> =
            shrunk.iter().map(|(i, d)| rebuild(*i, d)).collect();
        Ok(Some(Type::flatten_set(branches)))
    }

    fn diff_walk(&self, env: &Env, t: &Self) -> Result<(Self, bool)> {
        let mut hist = DiffHist::new();
        let r = self.diff_int(env, &mut hist, t)?;
        let r = if diff_already_normal(self, &r) { r } else { r.normalize() };
        Ok((r, hist.widened))
    }
}

/// `Any`, read through bound type variables.
fn is_any(t: &Type) -> bool {
    t.with_deref(|t| matches!(t, Some(Type::Any)))
}

/// Equality read through bound type variables, where two open cells are
/// one type only when they are one cell.
fn same_type(t0: &Type, t1: &Type) -> bool {
    let bound = |t: &Type| cell_beneath(t, |tv, _| tv.binding().is_some());
    union_identical(t0, t1) || (bound(t0) || bound(t1)) && identical_normal(t0, t1)
}

/// Both sides read through bound type variables and normalized, where two
/// open cells are one type only when they are one cell: two declared
/// variables may differ in every instance.
fn identical_normal(t0: &Type, t1: &Type) -> bool {
    union_identical(&t0.resolve_tvars().normalize(), &t1.resolve_tvars().normalize())
}

/// Whether every value of `t0` is one of `t1` by their shapes alone
/// ([`Held::of`]), against the pair budget of `hist`'s walk.
fn held_by_shape(env: &Env, hist: &mut DiffHist, t0: &Type, t1: &Type) -> bool {
    Held {
        env,
        hist,
        read: SmallVec::new(),
        minuend_reads: 0,
        memo: Lazy::new(),
        steps: 0,
        read_t1_ref: false,
    }
    .of(t0, t1)
}

/// The walk of [`held_by_shape`].
struct Held<'a> {
    env: &'a Env,
    hist: &'a mut DiffHist,
    /// The definition of each name of `t1` the path is reading, with the
    /// count of `t0`'s names the path was reading when it began.
    read: SmallVec<[(super::TypeDefId, usize); 4]>,
    /// How many names of `t0` the path is reading.
    minuend_reads: usize,
    /// Answers for pairs of shared nodes whose walk read no name of `t1`,
    /// keyed structurally for `Type::Ref`s so fresh parameterized expansions hit.
    memo: Lazy<AHashMap<(HeldKey, HeldKey), Kept<bool>>>,
    steps: u32,
    /// Whether the current pair's walk read any name of `t1`.
    read_t1_ref: bool,
}

#[derive(Clone, Copy, PartialEq, Eq, Hash)]
enum HeldKey {
    Ref(usize),
    Node(NodeKey),
}

impl Held<'_> {
    fn held_key(&mut self, t: &Type) -> Option<HeldKey> {
        if matches!(t, Type::Ref(_)) {
            self.hist.hist.ref_id(t, self.env).map(HeldKey::Ref)
        } else {
            t.node_key().map(HeldKey::Node)
        }
    }

    /// Whether every value of `t0` is one of `t1` by their shapes alone:
    /// `t1` is `Any` or `t0` itself, read through bound cells, primitives
    /// `t1`'s flags hold, or the two are tuples, structs or variants of one
    /// shape whose parts are held so. A union `t0` is held where each of its
    /// members is, and another `t0` by a union `t1` where one of its members
    /// holds it, a primitive flag by flag. Names are read through, one of
    /// `t1` against the pair budget, past which nothing more is held, and
    /// never again on a path once `t0` has read a name since it began: the
    /// walk stops where both sides recur.
    fn of(&mut self, t0: &Type, t1: &Type) -> bool {
        #[cfg(test)]
        HELD_STEPS.with(|n| n.set(n.get() + 1));
        let key = if self.steps < NodePairs::EAGER
            && !matches!(t0, Type::Ref(_))
            && !matches!(t1, Type::Ref(_))
        {
            self.steps += 1;
            None
        } else {
            self.held_key(t0).and_then(|k0| self.held_key(t1).map(|k1| (k0, k1)))
        };
        if memo_on()
            && let Some(k) = key
            && let Some(kept) = self.memo.get().and_then(|m| m.get(&k))
        {
            return kept.answer;
        }
        if is_any(t1) || union_identical(t0, t1) {
            return true;
        }
        let outer_read = mem::replace(&mut self.read_t1_ref, false);
        let held = ensure_sufficient(|| self.of_inner(t0, t1));
        let read_t1 = self.read_t1_ref;
        self.read_t1_ref |= outer_read;
        if !read_t1 && let Some(k) = key {
            self.memo.get_mut().insert(k, Kept::new(held, t0, t1));
        }
        held
    }

    fn of_inner(&mut self, t0: &Type, t1: &Type) -> bool {
        let env = self.env;
        let product =
            |t: &Type| matches!(t, Type::Tuple(_) | Type::Struct(_) | Type::Variant(..));
        match (t0.deref_cloned(), t1.deref_cloned()) {
            (Some(Type::Bottom), _) => true,
            (Some(Type::App(ref c, ref a)), Some(ref t1))
                if let Some(filled) = Type::app_filled(c, a) =>
            {
                self.of(&filled, t1)
            }
            (Some(ref t0), Some(Type::App(ref c, ref a)))
                if let Some(filled) = Type::app_filled(c, a) =>
            {
                self.of(t0, &filled)
            }
            (Some(t0 @ Type::Ref(_)), Some(t1)) => {
                if !product(&t1) && identical_normal(&t0, &t1) {
                    return true;
                }
                if !self.hist.pairs.unfold() {
                    self.hist.cut = 0;
                    self.hist.widened = true;
                    self.hist.holds(CUT);
                    return false;
                }
                let Ok(Some(t)) = t0.lookup_ref_with(env, false) else { return false };
                self.minuend_reads += 1;
                let held = self.of(&t, &t1);
                self.minuend_reads -= 1;
                held
            }
            (Some(t0), Some(ref t1 @ Type::Ref(ref tr))) => {
                self.read_through(&t0, t1, tr)
            }
            (Some(Type::Set(ref ms)), Some(ref t1)) => ms.iter().all(|m| self.of(m, t1)),
            (Some(Type::Primitive(p0)), Some(Type::Set(ref ms))) if p0.len() > 1 => {
                p0.iter().all(|p| {
                    let p = Type::Primitive(p.into());
                    ms.iter().any(|m| self.of(&p, m))
                })
            }
            (_, Some(Type::Set(ref ms))) => ms.iter().any(|m| self.of(t0, m)),
            (Some(Type::Primitive(p0)), Some(Type::Primitive(p1))) => p1.contains(p0),
            (Some(Type::Error(ref e0)), Some(Type::Error(ref e1)))
            | (Some(Type::Array(ref e0)), Some(Type::Array(ref e1)))
            | (Some(Type::List(ref e0)), Some(Type::List(ref e1))) => self.of(e0, e1),
            (Some(Type::Error(_)), Some(Type::Primitive(p))) => p.contains(Typ::Error),
            (Some(Type::Array(_)), Some(Type::Primitive(p))) => p.contains(Typ::Array),
            (Some(Type::Map(_)), Some(Type::Primitive(p))) => p.contains(Typ::Map),
            (Some(Type::Map(ref m0)), Some(Type::Map(ref m1))) => {
                self.of(&m0.key, &m1.key) && self.of(&m0.value, &m1.value)
            }
            (Some(Type::ByRef(m0, ref r0)), Some(Type::ByRef(m1, ref r1))) => match m1 {
                super::Mutability::Shared => self.of(r0, r1),
                super::Mutability::Mut => {
                    m0 == super::Mutability::Mut && self.of(r0, r1) && self.of(r1, r0)
                }
            },
            (Some(Type::Tuple(ref p0)), Some(Type::Tuple(ref p1))) => {
                self.at_each(p0.iter(), p1.iter())
            }
            (
                Some(Type::Variant(ref tag0, ref p0, _)),
                Some(Type::Variant(ref tag1, ref p1, _)),
            ) => tag0 == tag1 && self.at_each(p0.iter(), p1.iter()),
            (Some(Type::Struct(ref f0)), Some(Type::Struct(ref f1))) => {
                f0.len() == f1.len()
                    && f0.iter().zip(f1.iter()).all(|((n0, _, _), (n1, _, _))| n0 == n1)
                    && self.at_each(
                        f0.iter().map(|(_, t, _)| t),
                        f1.iter().map(|(_, t, _)| t),
                    )
            }
            (_, Some(ref t1)) if product(t1) => false,
            _ => identical_normal(t0, t1),
        }
    }

    /// [`Self::of`] with `t1`, the name `tr`, read through: not held where
    /// the path reads it already from before `t0` read a name, or the pair
    /// budget is spent.
    fn read_through(&mut self, t0: &Type, t1: &Type, tr: &TypeRef) -> bool {
        self.read_t1_ref = true;
        let Some(def) = tr.resolve_in(self.env).map(|r| r.def_key()) else {
            return false;
        };
        if self.read.iter().any(|(d, at)| *d == def && *at < self.minuend_reads) {
            return false;
        }
        if !self.hist.pairs.unfold() {
            self.hist.cut = 0;
            self.hist.widened = true;
            self.hist.holds(CUT);
            return false;
        }
        #[cfg(test)]
        DIFF_PAIRS.with(|n| n.set(n.get() + 1));
        self.read.push((def, self.minuend_reads));
        let held = matches!(
            t1.lookup_ref_with(self.env, false),
            Ok(Some(t)) if self.of(t0, &t)
        );
        self.read.pop();
        held
    }

    /// Positional [`Self::of`].
    fn at_each<'a, 'b>(
        &mut self,
        t0: impl IntoIterator<Item = &'a Type>,
        t1: impl IntoIterator<Item = &'b Type>,
    ) -> bool {
        let mut t0 = t0.into_iter();
        let mut t1 = t1.into_iter();
        loop {
            match (t0.next(), t1.next()) {
                (None, None) => return true,
                (Some(a), Some(b)) if self.of(a, b) => (),
                _ => return false,
            }
        }
    }
}

#[cfg(test)]
thread_local! {
    pub(super) static DIFF_PAIRS: std::cell::Cell<usize> = const { std::cell::Cell::new(0) };
    static DIFF_STEPS: std::cell::Cell<usize> = const { std::cell::Cell::new(0) };
    static HELD_STEPS: std::cell::Cell<usize> = const { std::cell::Cell::new(0) };
    pub(super) static IDENTITY_STEPS: std::cell::Cell<usize> = const { std::cell::Cell::new(0) };
    static NO_MEMO: std::cell::Cell<bool> = const { std::cell::Cell::new(false) };
    static HELD_READS: std::cell::Cell<usize> = const { std::cell::Cell::new(0) };
}

/// Whether diff, could_match, [`IdenticalMemo`] and [`Meets`] read their
/// memos: a test compares their answers with the walks' without them.
#[inline(always)]
pub(super) fn memo_on() -> bool {
    #[cfg(test)]
    return !NO_MEMO.with(|m| m.get());
    #[cfg(not(test))]
    true
}

#[cfg(test)]
#[path = "setops_test.rs"]
pub(crate) mod tests;
