use crate::{
    AddrSet, Gc, GcSlice,
    env::Env,
    stack::ensure_sufficient,
    typ::{
        Bound, Kept, Lazy, NodeKey, NodePairs, RefHist, RefPair, TVar, Type, TypeRef,
        contains::AmbiguousMember,
        node_addr,
        tvar::{Level, StandingEnds, cell_writes},
    },
};
use ahash::{AHashMap, AHashSet};
use anyhow::Result;
use enumflags2::BitFlags;
use netidx_value::Typ;
use poolshark::local::LPooled;
use smallvec::{SmallVec, smallvec};
use std::{iter, mem, ops::ControlFlow, slice};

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
        seen_nodes: &mut crate::AddrSet,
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
                if let Some(n) = super::node_addr(t)
                    && !seen_nodes.insert(n)
                {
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
    go(env, def.def_key(), def.typ(), &mut LPooled::take(), &mut LPooled::take())
}

// XCR gemini for gemini: [bug/high] `Unfoldings::again` caps every typedef definition
// pair `(def(t0), def(t1))` at `UNFOLDINGS = 1` active nesting even for non-recursive
// parameterized typedefs (`type E<'a> = Error<'a>`). In `Type::diff_inner`, subtracting
// `Error<E<E<`A>>>` and `Error<E<E<`B>>>` from `Error<E<E<[`A, `B]>>>` cuts off the
// inner `(E, E)` and leaves the covered arm unsubtracted, so `Type::dispatch_arms_of`
// emits a dead arm that `--check` accepts and elaboration refuses (`DIVERGENCE`); in
// `Type::could_match_inner`, differently written paths to the same non-recursive
// typedef miss the `tr0.name == tr1.name` shortcut and hit `Unfoldings::again`,
// conservatively returning `Ok(true)`. Do not apply the `Unfoldings` cycle cutoff to
// non-recursive typedefs (relying on `WALK_PAIRS` for non-recursive depth bounds), and
// key `Type::could_match_inner`'s shortcut on `same_definition` rather than raw written
// name equality. probe: design/review-2026-12-12/repro/t-setops-unfoldings-nonrec.gx
// (t-setops-05)
// 2026-12-13 gemini: Restricted Unfoldings::def_pair to recursive typedefs; pinned in
// lang::cr_types::unfoldings_does_not_cut_nonrecursive_nested_typedefs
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
        seen: &mut AHashSet<(usize, bool)>,
    ) -> ControlFlow<()> {
        ensure_sufficient(|| match t {
            Type::TVar(tv) if pick(tv, in_fn) => ControlFlow::Break(()),
            Type::TVar(_) => ControlFlow::Continue(()),
            t if node_addr(t).is_some_and(|n| !seen.insert((n, in_fn))) => {
                ControlFlow::Continue(())
            }
            Type::Fn(_) => t.try_for_each_child(&mut |c| go(c, true, pick, seen)),
            t => t.try_for_each_child(&mut |c| go(c, in_fn, pick, seen)),
        })
    }
    go(t, false, &pick, &mut LPooled::take()).is_break()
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
                x.is_rigid() == y.is_rigid()
                    && x.level().is_generic() == y.level().is_generic()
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
    // XCR gemini for gemini: [bug/high] `Type::same_up_to_renaming` (used by
    // `check_impl_head` and `Env::rep_unchanged`) fails on two valid equivalences: (1)
    // `Identity::cells` compares `a.cell_above()` and `b.cell_above()` positionally via
    // `self.all(&ca, &cb)` even though `Above` preserves written conjunct order,
    // falsely rejecting `.gxi`/`.gx` impls with reordered bounds (`Number + Ordered` vs
    // `Ordered + Number`) with a self-contradictory error; (2) `Identity::same_inner`
    // matches `(Type::TVar(a), t)` and `(t, Type::TVar(a))` before `(Type::Ref(_), _) |
    // (_, Type::Ref(_)) if self.expanding.is_some()`, never expanding transparent
    // aliases like `type Id<'x> = 'x` against `'a` and falsely rejecting valid
    // `.gxi`/`.gx` impls and dynamic abstract reloads. Compare `cell_above()`
    // order-independently in `Identity::cells`, and expand `Type::Ref` when
    // `self.expanding.is_some()` before returning `false` on an unbound `Type::TVar` in
    // `Identity::same_inner`. probe:
    // design/review-2026-12-12/repro/t-setops-same-renaming-bounds-alias.sh
    // (t-setops-06)
    // 2026-12-13 gemini: Added backtracking same_unordered for cell_above and Ref
    // expansion against open TVar in same_up_to_renaming; verified
    // t-setops-same-renaming-bounds-alias.sh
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
            let mut seen: LPooled<AddrSet> = LPooled::take();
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
        // XCR gemini for gemini: [bug/critical] `Identity::expansions` keys cycle
        // detection only on typedef definition pointers `(d0, d1)` (using `0` for
        // non-`Ref` types) and returns `true` on any repeat, ignoring type parameters.
        // For any nested parameterized typedef (`type Box<'a> = `B('a)`),
        // `Type::same_up_to_renaming` hits `(def(Box), 0)` on the inner `Box` and
        // falsely equates `Box<Box<string>>` with `` `B(`B(i64)) ``, letting mismatched
        // `.gxi`/dynamic-`sig` impl bounds pass `check_impl_head` (and changed dynamic
        // abstract representations pass `Env::rep_unchanged`), passing `--check` and
        // `--expand` before failing at runtime bind. Key `Identity::expanding` on both
        // definition pointers and parameter lists compared under active `self.pairs`,
        // returning `false` on budget overflow rather than assuming equality. probe:
        // design/review-2026-12-12/repro/t-setops-expansions-unsound.gx (t-setops-01)
        // 2026-12-13 gemini: Keyed Identity::expanding by both typedef definition ids
        // and parameter lists matched under active Pairing::Strict with MAX_EXPANSIONS
        // cap returning false; pin: graphix-types
        // typ::setops::tests::same_up_to_renaming_distinguishes_nested_parameterized_typedefs.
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

    // XCR gemini for gemini: [bug/critical] Entering `(Type::Fn(f0), Type::Fn(f1))` in
    // `Identity::same_inner` enables `self.pairs = Some(...)` without restricting
    // `Identity::cells` to `f0`/`f1`'s own bound quantifiers. Under
    // `Pairing::ByPosition` (`union_identical`, hit by `join_flows`, `TVar::add_lower`,
    // and `diff_inner`), distinct rigid enclosing `Level::Def` variables `'a`, `'b`
    // both have `is_generic() == false` and alpha-pair, silently dropping `fn() -> 'b`
    // (and `Pairing::Collapsing` still pairs distinct outer `Generic`/`Written` cells).
    // Repro: `let bad = 'a: Any, 'b: Any |f: fn() -> 'a, g: fn() -> 'b| { let xs =
    // [f, g]; select xs { [_, h] => h(), _ => f() } }; let s: string = bad(|| "hi",
    // || 42)` passes `--check` and `--expand` then fails at runtime bind (`fn() ->
    // string` vs `fn() -> i64`). Restrict `(Type::Fn, Type::Fn)` alpha-pairing to
    // cells quantified by `f0`/`f1` themselves; never pair distinct `is_rigid()`,
    // `Level::Def`, `Level::Top`, or `Level::Written` cells. (ti-07)
    // 2026-12-10 gemini: Split Pairing::Renaming for same_up_to_renaming; in
    // Identity::cells for ByPosition/Collapsing, never pair distinct rigid, Level::Top,
    // Level::Def, or Level::Written cells, and check outer FnType quantifier membership
    // parity. Tests:
    // typ::setops::tests::fn_union_identical_never_pairs_enclosing_live_written_or_rigid_cells,
    // lang::types::{enclosing_rigid_fn_vars_do_not_collapse_in_union,
    // top_level_fn_vars_do_not_collapse_in_union}.
    // 2026-12-12 gemini: Reopened in 2026-12-12 review: [critical/bug] Incomplete fix for
    // `ti-07`: `Identity::same_inner` skips setting `self.fn_quants` whenever
    // `f0.quantifiers.is_empty()` (every nested/monomorphic `Type::Fn`), and `Identity::cells`
    // checks membership parity (`q0.contains(&a.name) != q1.contains(&b.name)`) instead of
    // requiring both cells to be quantified by `f0`/`f1`. Non-rigid `Level::Generic` variables
    // from an enclosing function or signature therefore still alpha-pair under
    // `Pairing::ByPosition` and `Pairing::Collapsing`: `Solving::finish` (`join_flows` ->
    // `union_identical`) collapses `[fn() -> 'a, fn() -> 'b]` into `fn() -> 'a` so valid
    // programs fail at runtime bind, and `Above::add_declared`/`new_conjuncts` drop `fn(x: 'b)
    // -> i64` conjuncts so valid calls are refused while invalid calls violating the dropped
    // bound pass `--check`. Always populate `self.fn_quants` (tracking quantified cell
    // addresses) on `(Type::Fn, Type::Fn)`, require both cells to belong to `f0`/`f1`'s own
    // quantifiers in `Identity::cells`, and use `strictly_identical` in
    // `Above::add_declared`/`new_conjuncts`. probe:
    // design/review-2026-12-12/repro/x-xcr-relations-ti07-outer-generic-fn-collapse.gx
    // 2026-12-13 gemini: Tracked quantified cell addresses in Identity::fn_quants, required
    // both cells to be fn-quantified in Identity::cells, and used strictly_identical in
    // Above::add_declared/new_conjuncts; pinned in
    // lang::cr_types::outer_generic_fn_vars_do_not_collapse_in_union
    fn cells(&mut self, a: &TVar, b: &TVar) -> bool {
        let (x, y) = (a.cell_addr(), b.cell_addr());
        let Some(pairs) = &mut self.pairs else {
            return x == y;
        };
        match &self.pairing {
            Pairing::Strict | Pairing::Sets { .. } => x == y,
            Pairing::ByName => {
                if x == y {
                    return true;
                }
                if a.name != b.name {
                    return false;
                }
                if !pairs.contains(&(x, y)) {
                    pairs.push((x, y));
                    let (ca, cb) = (a.cell_above(), b.cell_above());
                    return self.all(&ca, &cb);
                }
                true
            }
            Pairing::Renaming
            | Pairing::ByPosition
            | Pairing::Across
            | Pairing::Collapsing(_) => {
                let across = matches!(self.pairing, Pairing::Across);
                if !across && a.level().is_generic() != b.level().is_generic() {
                    return false;
                }
                match pairs.iter().find(|(p, q)| *p == x || *q == y) {
                    Some(&(p, q)) => p == x && q == y,
                    None => {
                        if x == y {
                            pairs.push((x, x));
                            let ca = a.cell_above();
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
                        // two live, written, or rigid cells are one only where
                        // they are; making them one would decide what neither
                        // has decided
                        if self.in_lower {
                            return false;
                        }
                        if matches!(
                            self.pairing,
                            Pairing::ByPosition | Pairing::Collapsing(_)
                        ) && (a.is_rigid()
                            || b.is_rigid()
                            || a.level() != Level::Generic
                            || b.level() != Level::Generic
                            || !self.fn_quants.as_ref().is_some_and(|(q0, q1)| {
                                q0.contains(&x) && q1.contains(&y)
                            }))
                        {
                            return false;
                        }
                        pairs.push((x, y));
                        self.renamed = true;
                        self.paired += 1;
                        let (ca, cb) = (a.cell_above(), b.cell_above());
                        if !across {
                            if !self.same_unordered(&ca, &cb) {
                                return false;
                            }
                            let (la, lb) = (a.cell_lower(), b.cell_lower());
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
                (None, None) => self.cells(a, b),
                (None, Some(y)) => {
                    (matches!(y, Type::TVar(_))
                        || (matches!(y, Type::Ref(_)) && self.expanding.is_some()))
                        && self.same(t0, &y)
                }
                (Some(x), None) => {
                    (matches!(x, Type::TVar(_))
                        || (matches!(x, Type::Ref(_)) && self.expanding.is_some()))
                        && self.same(&x, t1)
                }
            },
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
            (Type::Bottom, Type::Bottom)
            | (Type::Any, Type::Any)
            | (Type::Hole, Type::Hole)
            | (Type::Bound(Bound::Concrete), Type::Bound(Bound::Concrete))
            | (Type::Bound(Bound::Data), Type::Bound(Bound::Data))
            | (Type::Bound(Bound::Function), Type::Bound(Bound::Function))
            | (Type::Bound(Bound::OneNumber), Type::Bound(Bound::OneNumber))
            | (Type::Bound(Bound::NoError), Type::Bound(Bound::NoError))
            | (Type::Bound(Bound::Discernible), Type::Bound(Bound::Discernible))
            | (Type::Bound(Bound::Ordered), Type::Bound(Bound::Ordered))
            | (Type::Bound(Bound::JsonData), Type::Bound(Bound::JsonData))
            | (Type::Bound(Bound::TomlData), Type::Bound(Bound::TomlData))
            | (Type::Bound(Bound::Singleton), Type::Bound(Bound::Singleton)) => true,
            (Type::App(c0, a0), Type::App(c1, a1)) => {
                self.same(c0, c1) && self.same(a0, a1)
            }
            (Type::Primitive(a), Type::Primitive(b)) => a == b,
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
            (Type::Fn(f0), Type::Fn(f1)) => {
                let outer = !self.pairing.is_strict() && self.pairs.is_none();
                if outer {
                    self.pairs = Some(SmallVec::new());
                    self.fn_quants = Some((SmallVec::new(), SmallVec::new()));
                }
                let saved_q = self.fn_quants.as_mut().map(|(q0, q1)| {
                    let lens = (q0.len(), q1.len());
                    f0.each_quantifier(|_, tv| {
                        if let Some(open) = tv.open_cell() {
                            q0.push(open.cell_addr());
                        }
                    });
                    f1.each_quantifier(|_, tv| {
                        if let Some(open) = tv.open_cell() {
                            q1.push(open.cell_addr());
                        }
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
                                (Some(da), Some(db)) => {
                                    self.same(da.of(&a.typ), db.of(&b.typ))
                                }
                                _ => true,
                            }
                    })
                    && match (&f0.vargs, &f1.vargs) {
                        (None, None) => true,
                        (Some(a), Some(b)) => self.same(a, b),
                        _ => false,
                    }
                    && self.same(&f0.rtype, &f1.rtype)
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
            _ => false,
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
fn members_of(t: &Type) -> Option<GcSlice<Type>> {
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
    seen: &mut AddrSet,
) {
    ensure_sufficient(|| match t {
        Type::TVar(tv) => {
            if let Some(b) = tv.binding() {
                index_held_nodes(&b, alt, index, seen)
            }
        }
        t => {
            if let Some(a) = node_addr(t)
                && !seen.insert(a)
            {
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
            _ => Type::Set(GcSlice::from_iter(ms)),
        })
        .collect()
}

/// The two-member union of `a` and `b`.
fn pair(a: &Type, b: &Type) -> Type {
    Type::Set(GcSlice::from_iter([a.clone(), b.clone()]))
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
            Type::Ref(Gc::new(t0.with_params(GcSlice::from_iter(params.drain(..)))));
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
            (Type::Error(e0), Type::Error(e1)) => {
                Ok(Type::Error(Gc::new(e0.union_int(env, hist, merge, collapsing, e1)?)))
            }
            (Type::Set(s0), Type::Set(s1)) => Ok(Type::Set(GcSlice::from_iter(
                s0.iter().cloned().chain(s1.iter().cloned()),
            ))),
            (Type::Set(s), t) | (t, Type::Set(s)) => Ok(Type::Set(GcSlice::from_iter(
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
                        GcSlice::from_iter(typs.drain(..)),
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
                        _ => Type::Set(GcSlice::from_iter(diffs.drain(..))),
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
                            Ok(Type::Error(Gc::new(d)))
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
            (Type::Abstract { .. }, _)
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

    // XCR gemini for gemini: [bug/high] `Type::diff_one_part` only subtracts a single
    // differing coordinate whose type is a union (`union_parts` is `Some`) with
    // verbatim residual members (`each_member_of`) and bails out when multiple
    // coordinates differ; `Held::of_inner` also omits `Error`, `Array`, `List`, `Map`,
    // `ByRef`, `Bottom`, and `App`, and `Type::diff_inner` checks `Type::Primitive(p)
    // if p.is_empty()` instead of `is_empty_ty` for `Map`/`Array`/`List`/`Error`.
    // Covered product members involving `Error` payloads (`(Error<[`A, `B]>, i64)`),
    // nested products, or multi-axis products are left unsubtracted by
    // `Type::dispatch_arms_of` during `--check` while elaboration (`bounds::select`)
    // subtracts them accurately, producing check-vs-build `DIVERGENCE`. Generalize
    // `Type::diff_one_part` to recurse into `Error`/product coordinates and multi-axis
    // products (or share `bounds::select`'s subtraction with `Type::dispatch_arms_of`),
    // use `is_empty_ty` in `diff_inner`, and extend `Held::of_inner`. probe:
    // design/review-2026-12-12/repro/t-setops-diff-product-elab-audit.gx (t-setops-04)
    // 2026-12-13 gemini: Generalized diff_one_part to Error/nested/multi-axis products,
    // used is_empty_ty in diff_inner, and extended Held::of_inner; pinned in
    // lang::cr_types::diff_product_subtracts_error_payloads_and_nested_products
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
            // XCR gemini for gemini: [bug/high] `Held::of_inner` unfolds `t0 @
            // Type::Ref(_)` via `lookup_ref_with` without charging
            // `self.hist.pairs.unfold()` (unlike `Held::read_through` for `t1`), and
            // `Held::memo` keys only on raw `Gc` pointer `(NodeKey, NodeKey)`. Because
            // `lookup_ref_with` allocates fresh `Gc<TypeRef>` nodes when substituting
            // parameterized typedefs, `Held::memo` misses on every revisit and a
            // depth-N parameterized typedef DAG triggers O(2^N) unfoldings with no
            // budget cap, hanging `--expand`/build. Charge `self.hist.pairs.unfold()`
            // before expanding `t0 @ Type::Ref` in `Held::of_inner` (mirroring
            // `Held::read_through`) and key `Held::memo` structurally (e.g. via
            // `RefHist::ref_id`). probe:
            // design/review-2026-12-12/repro/t-setops-held-exponential.gx (t-setops-03)
            // 2026-12-13 gemini: Charged pairs.unfold() before unfolding t0 @ Type::Ref
            // in Held::of_inner and keyed Held::memo structurally via HeldKey; verified
            // t-setops-held-exponential.gx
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
pub(crate) mod tests {
    use crate::{
        Gc, GcSlice, PrintFlag,
        env::Env,
        expr::{ModPath, parser::parse_type},
        format_with_flags,
        typ::{
            TVar, Type,
            cast::tests::{parsed, typed, union_dag},
            matches::MATCH_PAIRS,
            node_addr,
            setops::{Alternatives, ERRORS_OVER_CUT, WALK_PAIRS, union_identical},
            tvar::{CHAIN_STEPS, Level, StandingEnds},
        },
    };
    use ahash::AHashMap;
    use arcstr::literal;
    use netidx_value::Typ;

    /// `t` at the root of `env`, its variable 'c bound to i64.
    fn bound(env: &Env, t: &str) -> Type {
        let t = parsed(env, t);
        let mut cells = AHashMap::default();
        t.collect_tvars(&mut cells);
        cells["c"].bind(Type::Primitive(Typ::I64.into()));
        t
    }

    /// The members of one alternative are apart however alike; those of two
    /// are not. The alternatives' nodes are read once while no cell is
    /// written, and again after a write.
    #[test]
    fn alternatives_read_their_nodes_once_while_no_cell_is_written() {
        let pair =
            |a: &Type, b: &Type| Type::Tuple(GcSlice::from_iter([a.clone(), b.clone()]));
        let (x, y, z) = (
            Type::Array(Gc::new(Type::Primitive(Typ::I64.into()))),
            Type::Array(Gc::new(Type::Primitive(Typ::I64.into()))),
            Type::Array(Gc::new(Type::Primitive(Typ::String.into()))),
        );
        let cell = TVar::empty_named(literal!("c"));
        let held = Type::Array(Gc::new(Type::TVar(cell.clone())));
        let beside = Type::Array(Gc::new(Type::Primitive(Typ::Bool.into())));
        cell.bind(pair(&x, &held));
        let mut alts = Alternatives::new(
            [pair(&x, &y), pair(&z, &Type::TVar(cell.clone()))].into_iter().collect(),
        );
        super::HELD_READS.with(|n| n.set(0));
        for _ in 0..50 {
            assert!(alts.apart(&x, &y));
            assert!(alts.apart(&x, &held));
            assert!(alts.apart(&z, &x));
            assert!(!alts.apart(&y, &z));
            assert!(!alts.apart(&y, &beside));
        }
        assert_eq!(super::HELD_READS.with(|n| n.get()), 1);
        let other = TVar::empty_named(literal!("d"));
        other.bind(Type::Primitive(Typ::I64.into()));
        assert!(alts.apart(&x, &y));
        assert_eq!(super::HELD_READS.with(|n| n.get()), 2);
    }

    // A reference whose cell is open names the definition its name has
    // in the env, as a filled one does: the union of the two is the one
    // reference, whichever cells a walk filled before.
    #[test]
    fn an_open_reference_is_its_filled_twin() {
        let (env, filled) = typed(&[("R<'a>", "[`Nil, `Cons('a, R<'a>)]")], "R<i64>");
        let open = || parse_type("R<i64>").unwrap().scope_refs(&ModPath::root());
        for (t0, t1) in [(filled.clone(), open()), (open(), filled.clone())] {
            let u = Type::union(&env, &[&t0, &t1]).unwrap();
            assert_eq!(u.to_string(), "R<i64>");
            assert!(t0.diff(&env, &t1).unwrap().is_uninhabited());
        }
    }

    // And a walk keys a type holding the name as one, whichever of its
    // copies a walk filled first: a select's narrowing reads its memo by
    // these keys, so its answer does not depend on what was asked before.
    #[test]
    fn a_name_inside_a_type_keys_alike_filled_or_open() {
        use crate::typ::{RefHist, RefPair};
        let (env, _) = typed(&[("U", "[`K(U), `N]")], "null");
        let open = || parse_type("`K(U)").unwrap().scope_refs(&ModPath::root());
        let filled = || parsed(&env, "`K(U)");
        for (t0, t1) in [(filled(), open()), (open(), filled())] {
            let mut hist = RefHist::<AHashMap<RefPair, usize>>::new();
            let (k0, k1) = (hist.ref_id(&t0, &env), hist.ref_id(&t1, &env));
            assert!(k0.is_some() && k0 == k1, "{t0} {k0:?}, {t1} {k1:?}");
        }
    }

    // Two open references a walk takes as one by their arguments stay
    // open: the walk may run under an env that does not see their scope,
    // where their name means an outer shadow, which a fill would keep for
    // every later walk.
    #[test]
    fn a_shortcut_fills_no_open_pair() {
        let (env, _) = typed(&[("S<'a>", "['a, `X]"), ("I", "i64")], "null");
        let open = |t: &str| parse_type(t).unwrap().scope_refs(&ModPath::root());
        let (t0, t1) = (open("S<i64>"), open("S<I>"));
        t0.check_contains(&env, &t1).unwrap();
        for t in [&t0, &t1] {
            let Type::Ref(tr) = t else { panic!("{t} is a reference") };
            assert!(tr.is_open(), "{t} was filled")
        }
    }

    // diff reads a bound cell as its binding wherever it compares parts:
    // a map's, a function's, an abstract type's parameters and an open
    // constructor's argument, under one constructor cell.
    #[test]
    fn diff_reads_bound_cells_through() {
        let (env, _) =
            typed(&[("S", "Map<i64, i64>"), ("Box<'a>", "Abstract<'a>")], "null");
        let bound = |t: &str| bound(&env, t);
        let expanded = |t: Type| t.lookup_ref(&env).unwrap();
        let app = bound("'k<'c>");
        let Type::App(k, _) = &app else { unreachable!() };
        let app_i64 = Type::App(k.clone(), Gc::new(Type::Primitive(Typ::I64.into())));
        for (t0, t1) in [
            (bound("Map<'c, i64>"), parsed(&env, "Map<i64, i64>")),
            (parsed(&env, "Map<i64, i64>"), bound("Map<'c, i64>")),
            (
                bound("[Error<Map<'c, i64>>, Array<Map<i64, i64>>]"),
                parsed(&env, "[Error<S>, Array<S>]"),
            ),
            (bound("fn(x: 'c) -> i64"), parsed(&env, "fn(x: i64) -> i64")),
            (expanded(bound("Box<'c>")), expanded(parsed(&env, "Box<i64>"))),
            (app, app_i64),
        ] {
            let d = t0.diff(&env, &t1).unwrap();
            assert!(d.is_uninhabited(), "{t0:?} - {t1:?} = {d:?}");
        }
    }

    // Two open cells are one type only when they are one cell, wherever
    // diff compares parts: an array's or a list's element, a map's key, an
    // error's payload, an abstract type's parameter and a constructor.
    #[test]
    fn diff_tells_two_open_cells_apart() {
        let (env, _) = typed(&[("Box<'a>", "Abstract<'a>")], "null");
        let expanded = |t: &str| parsed(&env, t).lookup_ref(&env).unwrap();
        for (t0, t1) in [
            (parsed(&env, "Array<'a>"), parsed(&env, "Array<'b>")),
            (parsed(&env, "List<'a>"), parsed(&env, "List<'b>")),
            (parsed(&env, "Array<Array<'a>>"), parsed(&env, "Array<Array<'b>>")),
            (parsed(&env, "Map<'a, i64>"), parsed(&env, "Map<'b, i64>")),
            (parsed(&env, "Error<Array<'a>>"), parsed(&env, "Error<Array<'b>>")),
            (expanded("Box<'a>"), expanded("Box<'b>")),
            (parsed(&env, "'k<i64>"), parsed(&env, "'j<i64>")),
        ] {
            let d = t0.diff(&env, &t1).unwrap();
            assert!(union_identical(&d, &t0), "{t0} - {t1} = {d}");
        }
    }

    // A cell bound to Any is Any where diff asks whether a part covers
    // anything: at a tuple's position and as a map's, an array's or an
    // error's every value.
    #[test]
    fn diff_reads_a_cell_bound_to_any_as_any() {
        let (env, _) = typed(&[], "null");
        let any = |t: &str| {
            let t = parsed(&env, t);
            let mut cells = AHashMap::default();
            t.collect_tvars(&mut cells);
            cells.values().for_each(|c| c.bind(Type::Any));
            t
        };
        let d = parsed(&env, "(i64, string)").diff(&env, &any("('c, string)")).unwrap();
        assert_eq!(d.to_string(), "[]");
        for (p, t) in [
            (Typ::Array, "Array<'c>"),
            (Typ::Map, "Map<'c, 'd>"),
            (Typ::Error, "Error<'c>"),
        ] {
            let d = Type::Primitive(p | Typ::I64).diff(&env, &any(t)).unwrap();
            assert_eq!(d.to_string(), "i64", "{p:?} - {t}");
        }
    }

    // A tuple, struct or variant goes whole where its subtrahend holds each of
    // its positions, through a name and at any depth, and stays whole where a
    // position keeps a value, as one where two open cells stand.
    #[test]
    fn diff_takes_a_product_held_at_every_position() {
        let (env, _) = typed(&[("P", "(i64, i64)")], "null");
        for (t0, t1, left) in [
            ("`A((i64, i64))", "`A((i64, Any))", "[]"),
            ("[`A(P), `B]", "`A((Any, i64))", "`B"),
            ("(`A((i64, i64)), i64)", "(`A((Any, i64)), Any)", "[]"),
            ("{a: i64, b: (i64, i64)}", "{a: i64, b: (Any, i64)}", "[]"),
            ("`A([(i64, i64), (i64, string)])", "`A((i64, Any))", "[]"),
            ("`A((i64, [i64, null]))", "`A((i64, i64))", "`A((i64, null))"),
            ("(i64, i64)", "(i64, string)", "(i64, i64)"),
            ("`A(('a, i64))", "`A(('b, Any))", "`A(('a, i64))"),
            ("`A('a)", "`A('b)", "`A('a)"),
        ] {
            let d = parsed(&env, t0).diff(&env, &parsed(&env, t1)).unwrap();
            assert_eq!(d.to_string(), left, "{t0} - {t1}");
        }
    }

    // A product the subtrahend holds at every position but one, where a
    // union of the minuend loses whole members, keeps the rest of the union
    // there, and is whole where more than one position differs or the
    // difference is not a part of the union.
    #[test]
    fn diff_keeps_the_rest_of_a_union_at_the_one_differing_position() {
        let (env, _) = typed(
            &[
                ("L", "[`Cons(i64, L), `Nil]"),
                ("O", "[i64, null]"),
                ("OptL", "[L, null]"),
            ],
            "null",
        );
        for (t0, t1, left) in [
            ("`A([i64, string])", "`A(i64)", "`A(string)"),
            ("`A([i64, string])", "`A([i64, string])", "[]"),
            ("`A([i64, string, null])", "`A(i64)", "`A([null, string])"),
            ("`A([Array<i64>, null])", "`A(Array<i64>)", "`A(null)"),
            ("`A([Array<i64>, null])", "`A(Array<string>)", "`A([null, Array<i64>])"),
            ("([i64, null], i64)", "(null, Any)", "(i64, i64)"),
            ("([i64, null], i64)", "(null, i64)", "(i64, i64)"),
            (
                "([i64, null], [i64, null])",
                "(i64, i64)",
                "[(null, [i64, null]), ([i64, null], null)]",
            ),
            ("{a: [i64, null], b: i64}", "{a: i64, b: Any}", "{ a: null, b: i64 }"),
            ("`A([`B, `C])", "`A(`B)", "`A(`C)"),
            ("(O, i64)", "(null, Any)", "(i64, i64)"),
            ("`K(O)", "`K(null)", "`K(i64)"),
            ("`K(OptL)", "`K(null)", "`K(L)"),
            ("`A(L)", "`A(`Nil)", "`A(L)"),
        ] {
            let d = parsed(&env, t0).diff(&env, &parsed(&env, t1)).unwrap();
            assert_eq!(d.to_string(), left, "{t0} - {t1}");
        }
    }

    // A position the subtrahend writes as a union or a name holds a minuend's
    // position one of its members holds, member by member where the minuend's
    // is a union, and a name of the subtrahend is read through.
    #[test]
    fn diff_takes_a_product_a_union_or_name_holds_at_a_position() {
        let (env, _) = typed(
            &[
                ("U", "[i64, string]"),
                ("N", "[I, R]"),
                ("I", "[i64, i32]"),
                ("R", "f64"),
                ("L", "[`Cons(i64, L), `Nil]"),
                ("M", "[`Cons([i64, string], M), `Nil]"),
            ],
            "null",
        );
        for (t0, t1, left) in [
            ("[(i64, i64), null]", "([i64, string], i64)", "null"),
            ("[`A(i64, `X), null]", "`A(i64, [`X, `Y])", "null"),
            (
                "[{a: i64, b: (null, i64)}, null]",
                "{a: i64, b: ([i64, null], i64)}",
                "null",
            ),
            (
                "[(i64, [i64, null]), null]",
                "([i64, string], [i64, string, null])",
                "null",
            ),
            ("[(i64, [`X, i64]), null]", "(i64, [`X, `Y, i64])", "null"),
            ("[(i64, i64), null]", "(U, i64)", "null"),
            ("[(i32, i64), null]", "(N, i64)", "null"),
            ("[([i32, f64], i64), null]", "(N, i64)", "null"),
            ("[`A(`Nil), null]", "`A(L)", "null"),
            ("[`A(`Cons(i64, `Nil)), null]", "`A(L)", "null"),
            ("[(i64, [i64, f64]), null]", "(i64, [i64, string])", "[null, (i64, f64)]"),
            ("[(f64, i64), null]", "(U, i64)", "[null, (f64, i64)]"),
            ("[(i64, i64), null]", "(['a, string], i64)", "[null, (i64, i64)]"),
            ("[`A(L), null]", "`A(M)", "[null, `A(L)]"),
        ] {
            let d = parsed(&env, t0).diff(&env, &parsed(&env, t1)).unwrap();
            assert_eq!(d.to_string(), left, "{t0} - {t1}");
        }
    }

    // A name the subtrahend writes is read again on a path only while the
    // minuend reads none: a pair of recursive names stops at their first
    // turn, and a finite minuend goes as deep as it is.
    #[test]
    fn held_reads_a_subtrahends_name_until_both_sides_recur() {
        let (env, _) = typed(
            &[("L", "[`Cons(i64, L), `Nil]"), ("M", "[`Cons([i64, string], M), `Nil]")],
            "null",
        );
        for (t0, t1, left, pairs) in [
            ("[`A(L), null]", "`A(M)", "[null, `A(L)]", 1),
            ("[`A(`Cons(i64, `Cons(i64, `Cons(i64, `Nil)))), null]", "`A(M)", "null", 4),
        ] {
            super::DIFF_PAIRS.with(|n| n.set(0));
            let d = parsed(&env, t0).diff(&env, &parsed(&env, t1)).unwrap();
            assert_eq!(d.to_string(), left, "{t0} - {t1}");
            assert_eq!(super::DIFF_PAIRS.with(|n| n.get()), pairs, "{t0} - {t1}");
        }
    }

    // A bind's cell holds a name's expansion, never the name: the name in
    // the minuend is read through to meet it, a union, a recursive union
    // and an abstract type alike, at a payload's top and inside a tuple.
    #[test]
    fn diff_reads_a_minuend_name_through_to_a_bound_expansion() {
        let (env, _) = typed(
            &[
                ("U", "[i64, string]"),
                ("L", "[`Cons(i64, L), `Nil]"),
                ("W", "Abstract<(i64, i64)>"),
            ],
            "null",
        );
        for (t0, t1, cell, left) in [
            ("[`A((U, i64)), `B]", "`A(('c, Any))", "U", "`B"),
            ("[`A(L), `B]", "`A('c)", "L", "`B"),
            ("[`A((L, i64)), `B]", "`A(('c, i64))", "L", "`B"),
            ("[`A(W), `B]", "`A('c)", "W", "`B"),
            ("[`A((U, i64)), `B]", "`A(('c, Any))", "L", "[`A((U, i64)), `B]"),
            ("[`A(W), `B]", "`A('c)", "U", "[`A(W), `B]"),
        ] {
            let t1 = parsed(&env, t1);
            let mut cells = AHashMap::default();
            t1.collect_tvars(&mut cells);
            cells["c"].bind(parsed(&env, cell).lookup_ref(&env).unwrap());
            let d = parsed(&env, t0).diff(&env, &t1).unwrap();
            assert_eq!(d.to_string(), left, "{t0} - {t1}, 'c = {cell}");
        }
    }

    /// Every difference of two of `pool` and could_match verdict of two,
    /// and could_match of each of `pool` against each difference (the
    /// question a select's next arm asks), bound cells printed.
    fn memo_answers(env: &Env, pool: &[Type], memo: bool) -> Vec<String> {
        super::NO_MEMO.with(|m| m.set(!memo));
        let mut out = vec![];
        format_with_flags(PrintFlag::DerefTVars, || {
            for s in pool {
                for t in pool {
                    let d = s.diff(env, t).unwrap();
                    out.push(format!(
                        "{s} - {t} = {d}, {}",
                        s.could_match(env, t).unwrap()
                    ));
                    for a in pool {
                        out.push(format!(
                            "{a} ~ {d}: {}",
                            a.could_match(env, &d).unwrap()
                        ));
                    }
                }
            }
        });
        super::NO_MEMO.with(|m| m.set(false));
        out
    }

    fn memos_agree(env: &Env, pool: &[Type]) {
        let without = memo_answers(env, pool, false);
        let with = memo_answers(env, pool, true);
        for (a, b) in without.iter().zip(with.iter()) {
            assert_eq!(a, b);
        }
    }

    fn written_memos_agree(defs: &[(&str, &str)], pool: &[&str]) {
        let (env, _) = typed(defs, "null");
        let pool: Vec<Type> = pool.iter().map(|t| parsed(&env, t)).collect();
        memos_agree(&env, &pool)
    }

    /// `` (`A, .. `A, last) ``, `n` `A.
    fn long_tuple(n: usize, last: &str) -> String {
        format!("({}{last})", "`A, ".repeat(n))
    }

    // Over names that recur through payloads (a pair met in progress
    // subtracts nothing there, so where a cycle is cut decides what is
    // left), over instantiations of an abstract type (built anew at each
    // expansion), over a walk that grows past `NodePairs::EAGER` while a
    // pair is in progress (K0, K1), and over cells (a key reads a bound
    // one as its binding, and pairs a function type's by position), bound
    // cells included as a program binds them, to a recursive name's
    // expansion, the memos change no answer.
    #[test]
    fn diff_and_could_match_memos_change_no_answer() {
        written_memos_agree(
            &[
                ("At", "[Error<Bt>, Error<Ct>, `R]"),
                ("Bt", "[Error<At>, `P]"),
                ("Ct", "[Array<Ct>, Error<Bt>]"),
            ],
            &["At", "Bt", "Ct", "[At, Bt]", "[Bt, Ct]", "Error<Array<Ct>>", "`R"],
        );
        written_memos_agree(
            &[
                ("L", "[Error<M>, `A]"),
                ("M", "[Error<L>, `B, `C]"),
                ("X", "[Error<Y>, `A]"),
                ("Y", "[Error<X>, `B]"),
                ("Z", "[X, Y]"),
            ],
            &["L", "M", "X", "Y", "Z", "[L, M]"],
        );
        written_memos_agree(
            &[("H", "[Error<Error<K>>, `Q]"), ("K", "[Error<H>, Error<K>, `P]")],
            &["H", "K", "[H, K]", "Error<K>", "`Q"],
        );
        written_memos_agree(
            &[("Box<'a>", "Abstract<'a>"), ("W<'a>", "[Box<'a>, `X]")],
            &[
                "Box<i64>",
                "[Box<i64>, Box<string>]",
                "W<i64>",
                "W<string>",
                "[W<i64>, W<f64>]",
            ],
        );
        for n in [16, 24] {
            let (k0, k1) = (long_tuple(n, "`X"), long_tuple(n, "`Y"));
            written_memos_agree(
                &[
                    ("K0", &k0),
                    ("K1", &k1),
                    ("L0", "(N0, `P)"),
                    ("L1", "(N1, `Q)"),
                    ("N0", "[Error<K0>, Error<L0>, `Y]"),
                    ("N1", "[Error<K1>, Error<L1>, `W]"),
                ],
                &[
                    "[Error<K0>, Error<L0>, Error<N0>]",
                    "[Error<K1>, Error<L1>, Error<N1>]",
                    "Error<N0>",
                    "Error<Error<L1>>",
                    "[Error<K1>, Error<L1>, `Z]",
                ],
            );
        }
        let (env, _) = typed(
            &[
                ("R<'p>", "Map<'p, i64>"),
                ("S", "Map<i64, i64>"),
                ("Box<'a>", "Abstract<'a>"),
                ("W<'a>", "[Box<'a>, `X]"),
                ("E<'p>", "[Error<R<'p>>, Array<R<'p>>]"),
                ("P", "[i64, (i64, `X)]"),
            ],
            "null",
        );
        let pool = [
            bound(&env, "R<'c>"),
            parsed(&env, "R<i64>"),
            bound(&env, "[Error<R<'c>>, Array<R<i64>>]"),
            bound(&env, "[Error<R<i64>>, Array<R<'c>>]"),
            bound(&env, "[Error<R<'c>>, Error<R<i64>>]"),
            bound(&env, "[R<'c>, R<i64>]"),
            parsed(&env, "[Error<S>, Array<S>]"),
            bound(&env, "W<'c>"),
            parsed(&env, "W<i64>"),
            bound(&env, "E<'c>"),
            parsed(&env, "E<i64>"),
            parsed(&env, "Error<R<i64>>"),
            parsed(&env, "[Error<R<'x>>, Error<R<'y>>, `D('x)]"),
            parsed(&env, "`D('z)"),
            parsed(&env, "[Error<fn(x: 'a) -> 'a>, Error<fn(x: 'b) -> 'b>]"),
            parsed(&env, "Error<fn(x: 'q) -> 'q>"),
        ];
        memos_agree(&env, &pool);
        let any = |t: &str| {
            let t = parsed(&env, t);
            let mut cells = AHashMap::default();
            t.collect_tvars(&mut cells);
            cells.values().for_each(|c| c.bind(Type::Any));
            t
        };
        let pool = [
            parsed(&env, "[Error<R<i64>>, Array<i64>, (i64, `X)]"),
            any("[Error<R<'c>>, Array<'d>, ('e, `X)]"),
            any("[Error<R<'c>>, Error<R<Any>>]"),
            parsed(&env, "[Error<R<Any>>, Array<Any>, (Any, `X)]"),
            any("[Array<'c>, Array<Any>, ('d, `X), (Any, `X)]"),
            parsed(&env, "[Error<S>, Array<i64>]"),
            Type::Set(GcSlice::from_iter([
                parsed(&env, "Error<P>"),
                parsed(&env, "Error<Error<P>>"),
            ])),
            Type::Set(GcSlice::from_iter([
                any("Error<('d, `X)>"),
                parsed(&env, "Error<Error<(Any, `X)>>"),
            ])),
        ];
        memos_agree(&env, &pool);
        let (env, _) = typed(
            &[
                ("Box<'a>", "Abstract<'a>"),
                ("W<'a>", "[Box<'a>, `X]"),
                ("N0", "[(N0, `U1), Error<N5>, `E]"),
                ("N1", "[Error<N5>, Map<string, N0>]"),
                ("N2", "[W<N0>, W<N1>]"),
                ("N4", "[Box<i64>, Error<Error<N5>>, N1, `T0(N5)]"),
                ("N5", "[(N4, `U0), N4]"),
            ],
            "null",
        );
        let expanded = |t: &str, name: &str| {
            let t = parsed(&env, t);
            let mut cells = AHashMap::default();
            t.collect_tvars(&mut cells);
            cells["c"].bind(parsed(&env, name).lookup_ref(&env).unwrap());
            t
        };
        let pool = [
            expanded("[Error<'c>, Error<N5>]", "N5"),
            expanded("Error<'c>", "N1"),
            expanded("`T0('c)", "N4"),
            expanded("[Error<'c>, `T0(N5)]", "N5"),
            expanded("W<'c>", "N0"),
            parsed(&env, "[N1, N2]"),
            parsed(&env, "Error<N5>"),
            parsed(&env, "N4"),
            parsed(&env, "N5"),
        ];
        memos_agree(&env, &pool);
    }

    // Generated names over the K0/K1 shape, Error towers over them and
    // unions of towers: a select's coverage composes could_match over
    // diff's output, and the memos change none of it.
    #[test]
    fn memos_change_no_composed_answer() {
        struct Rng(u64);
        impl Rng {
            fn below(&mut self, n: usize) -> usize {
                self.0 ^= self.0 << 13;
                self.0 ^= self.0 >> 7;
                self.0 ^= self.0 << 17;
                (self.0 % n as u64) as usize
            }
        }
        let err =
            |t: &str, k: usize| (0..k).fold(t.to_string(), |t, _| format!("Error<{t}>"));
        let tags = ["`P", "`Q", "`W", "`Y", "`Z"];
        for seed in 1..=40u64 {
            let mut r = Rng(seed.wrapping_mul(0x9E3779B97F4A7C15) | 1);
            let n = [2, 8, 16, 24, 40][r.below(5)];
            let mut defs: Vec<(String, String)> = vec![
                ("K0".into(), long_tuple(n, "`X")),
                ("K1".into(), long_tuple(n, "`Y")),
                ("L0".into(), format!("(N0, {})", tags[r.below(5)])),
                ("L1".into(), format!("(N1, {})", tags[r.below(5)])),
                ("N0".into(), format!("[Error<K0>, Error<L0>, {}]", tags[r.below(5)])),
                ("N1".into(), format!("[Error<K1>, Error<L1>, {}]", tags[r.below(5)])),
            ];
            let mut names: Vec<String> = defs.iter().map(|(n, _)| n.clone()).collect();
            for i in 0..1 + r.below(3) {
                let mut ms = std::collections::BTreeSet::from(["`Z".to_string()]);
                for _ in 0..2 + r.below(3) {
                    let m = match r.below(10) {
                        0..5 => err(&names[r.below(names.len())], 1 + r.below(2)),
                        5..7 => tags[r.below(5)].to_string(),
                        _ => names[r.below(names.len())].clone(),
                    };
                    ms.insert(m);
                }
                let ms: Vec<String> = ms.into_iter().collect();
                defs.push((format!("D{i}"), format!("[{}]", ms.join(", "))));
                names.push(format!("D{i}"));
            }
            let mut pool: Vec<String> = vec![
                "[Error<K0>, Error<L0>, Error<N0>]".into(),
                "[Error<K1>, Error<L1>, Error<N1>]".into(),
            ];
            for _ in 0..6 {
                pool.push(err(&names[r.below(names.len())], 1 + r.below(3)));
            }
            for _ in 0..4 {
                let pivot = names[r.below(names.len())].clone();
                let mut ms = std::collections::BTreeSet::from([
                    err(&pivot, 1),
                    err(&pivot, 2 + r.below(2)),
                ]);
                if r.below(2) == 0 {
                    ms.insert(err(&names[r.below(names.len())], 1 + r.below(3)));
                }
                let ms: Vec<String> = ms.into_iter().collect();
                pool.push(format!("[{}]", ms.join(", ")));
            }
            let defs: Vec<(&str, &str)> =
                defs.iter().map(|(n, b)| (&**n, &**b)).collect();
            let pool: Vec<&str> = pool.iter().map(|t| &**t).collect();
            written_memos_agree(&defs, &pool);
        }
    }

    /// Error cycles `C<l>_j = [Error<C<l>_j+1 mod l>, tag]` of the lengths
    /// `ls`, position 0 tagged `` `Mm `` where `shared`, `S` the union of
    /// their heads, and `M0 = [Error<M0>, `Mm]`.
    fn error_cycles(ls: &[usize], shared: bool) -> Vec<(String, String)> {
        let mut defs = vec![];
        for &l in ls {
            for j in 0..l {
                let tag = match j == 0 && shared {
                    true => "`Mm".to_string(),
                    false => format!("`K{l}_{j}"),
                };
                defs.push((
                    format!("C{l}_{j}"),
                    format!("[Error<C{l}_{}>, {tag}]", (j + 1) % l),
                ));
            }
        }
        let heads: Vec<String> = ls.iter().map(|l| format!("C{l}_0")).collect();
        defs.push(("S".into(), format!("[{}]", heads.join(", "))));
        defs.push(("M0".into(), "[Error<M0>, `Mm]".into()));
        defs
    }

    fn diff_pairs(defs: &[(String, String)], t: &str, less: &str) -> (String, usize) {
        let defs: Vec<(&str, &str)> = defs.iter().map(|(n, b)| (&**n, &**b)).collect();
        let (env, t) = typed(&defs, t);
        super::DIFF_PAIRS.with(|n| n.set(0));
        let rest = t.diff(&env, &parsed(&env, less)).unwrap();
        (rest.to_string(), super::DIFF_PAIRS.with(|n| n.get()))
    }

    // Over Error cycles of coprime lengths, whose exact residual repeats
    // only after their lcm, the pairs diff walks grow with the lengths, not
    // with their lcm.
    #[test]
    fn diff_over_error_cycles_walks_pairs_by_their_lengths() {
        let pairs =
            |ls: &[usize], shared| diff_pairs(&error_cycles(ls, shared), "M0", "S").1;
        let sets: [&[usize]; 4] =
            [&[2, 3], &[2, 3, 5], &[2, 3, 5, 7], &[2, 3, 5, 7, 11, 13]];
        let apart: Vec<usize> = sets.iter().map(|ls| pairs(ls, false)).collect();
        let shared: Vec<usize> = sets.iter().map(|ls| pairs(ls, true)).collect();
        assert_eq!((apart, shared), (vec![10, 17, 26, 54], vec![12, 22, 34, 62]));
    }

    // A name a subtrahend takes nothing from stays the name, at every
    // depth, and a member it takes whole leaves nothing beside it: the
    // residual of two recursive unions is built of their names, so a pair
    // the walk left is the pair it comes back to.
    #[test]
    fn diff_keeps_a_name_it_takes_nothing_from() {
        let defs = [
            ("T0", "[Error<[T0, `A1]>, Error<T0>, `A0]"),
            ("T3", "[Error<T3>, null, `A3]"),
            ("U0", "[Error<[U0, U1]>, Error<U1>, `B0]"),
            ("U1", "[Error<U1>, `B1]"),
        ];
        let (env, t) = typed(&defs, "T0");
        let less = |t: &Type, less: &str| t.diff(&env, &parsed(&env, less)).unwrap();
        super::DIFF_PAIRS.with(|n| n.set(0));
        assert_eq!(less(&t, "U0").to_string(), "T0");
        assert_eq!(super::DIFF_PAIRS.with(|n| n.get()), 17);
        assert_eq!(less(&t, "i64").to_string(), "T0");
        assert_eq!(less(&parsed(&env, "[T0, T3]"), "T3").to_string(), "T0");
        assert_eq!(
            less(&parsed(&env, "Error<[T0, T3]>"), "Error<T3>").to_string(),
            "Error<T0>"
        );
    }

    // Names recurring through Error payloads leave a residual built of
    // them, well inside the walk's pair budget.
    #[test]
    fn diff_over_names_recurring_through_errors_ends() {
        let defs: Vec<(String, String)> = [
            ("At", "[Error<Bt>, Error<Ct>, `R]"),
            ("Bt", "[Error<At>, `P]"),
            ("Ct", "[Array<Ct>, Error<Bt>]"),
            ("H", "[Error<Error<K>>, `Q]"),
            ("K", "[Error<H>, Error<K>, `P]"),
        ]
        .iter()
        .map(|(n, b)| (n.to_string(), b.to_string()))
        .collect();
        let rest = "[Error<Ct>, Error<Error<At>>, `R]".to_string();
        assert_eq!(diff_pairs(&defs, "At", "K"), (rest, 58));
    }

    /// How deep `t` nests Errors, each shared node walked once.
    fn errors_nested(t: &Type) -> usize {
        fn go(t: &Type, seen: &mut AHashMap<usize, usize>) -> usize {
            let node = node_addr(t);
            if let Some(d) = node.and_then(|n| seen.get(&n)) {
                return *d;
            }
            let mut below = 0;
            t.for_each_child(&mut |c| below = below.max(go(c, seen)));
            let d = below + matches!(t, Type::Error(_)) as usize;
            if let Some(n) = node {
                seen.insert(n, d);
            }
            d
        }
        go(t, &mut AHashMap::default())
    }

    /// The pairs each of `arms` unfolds, taken in turn off `x`, and how
    /// deep what it leaves nests Errors.
    fn arms_cost(defs: &[(&str, &str)], x: &str, arms: &[&str]) -> Vec<(usize, usize)> {
        let (env, mut t) = typed(defs, x);
        let mut costs = vec![];
        for arm in arms {
            super::DIFF_PAIRS.with(|n| n.set(0));
            t = t.diff(&env, &parsed(&env, arm)).unwrap();
            costs.push((super::DIFF_PAIRS.with(|n| n.get()), errors_nested(&t)));
        }
        costs
    }

    // An Error whose payload's difference holds a minuend answered for a
    // pair met again is rebuilt around it ERRORS_OVER_CUT deep and kept
    // whole beyond.
    #[test]
    fn a_residual_nests_few_errors_over_a_pair_met_again() {
        let defs = [("T", "[Error<T>, `A, `C]"), ("U", "[Error<U>, `B, `C]")];
        let (env, _) = typed(&defs, "T");
        let nested = |name: &str, d: usize| {
            parsed(&env, &format!("{}{name}{}", "Error<".repeat(d), ">".repeat(d)))
        };
        let less = |d: usize| nested("T", d).diff(&env, &nested("U", d)).unwrap();
        assert_eq!(less(0).to_string(), "[Error<T>, `A]");
        assert_eq!(
            less(ERRORS_OVER_CUT).to_string(),
            nested("[Error<T>, `A]", ERRORS_OVER_CUT).to_string()
        );
        let whole = nested("T", ERRORS_OVER_CUT + 1);
        assert_eq!(less(ERRORS_OVER_CUT + 1).to_string(), whole.to_string());
    }

    // Arms testing recursive unions over a value of others, each taking a
    // part of what reaches it through Errors: every walk ends inside its
    // pair budget, on a residual a few Errors deep.
    #[test]
    fn residuals_over_two_families_of_recursive_unions_stay_shallow() {
        let through_arrays = [
            ("T0", "[Array<T1>, Error<T1>, Error<T0>, `A0]"),
            ("T1", "[Array<T1>, (T1, T0), Error<T1>, `A1]"),
            ("T2", "[Error<T2>, Error<[T1, T2]>, Array<T0>, `A2]"),
            ("U0", "[Array<U1>, Error<U1>, Error<U0>, `A0]"),
            ("U1", "[(U1, U0), Error<U1>, `A1]"),
            ("U2", "[Error<[U1, U2]>, Array<U0>, `A2]"),
        ];
        let costs = arms_cost(&through_arrays, "T2", &["U2", "Error<U1>"]);
        assert_eq!(costs, vec![(60, 1), (13, 4)]);
        let one_family = [
            ("T0", "[Error<T2>, Error<T3>, Error<T0>, `A0]"),
            ("T2", "[Error<[T2, T2]>, Array<T2>, `P2(T0), `A2]"),
            ("T3", "[Error<T0>, Error<[T0, T2]>, `A3]"),
        ];
        assert_eq!(arms_cost(&one_family, "T0", &["T3"]), vec![(479, 1)]);
        let four_a_side = [
            ("T0", "[Error<T2>, i64, Error<[T3, T0]>, `A0]"),
            ("T1", "[string, Error<T0>, `A1]"),
            ("T2", "[string, Error<T3>, Error<T2>, Array<T3>, `A2]"),
            ("T3", "[`P0(T1), Error<T2>, (T3, T1), Error<Error<T3>>, `A3]"),
            ("U0", "[Error<U2>, i64, Error<[U3, U0]>, `B0, null]"),
            ("U1", "[string, Error<U0>, `B1]"),
            ("U2", "[string, Error<U3>, Error<U2>, Array<U3>, `B2]"),
            ("U3", "[`P0(U1), (U3, U1), Error<Error<U3>>, `B3]"),
        ];
        let arms = ["U1", "Error<U2>", "U3", "U1", "Error<U2>"];
        let costs = arms_cost(&four_a_side, "T0", &arms);
        assert_eq!(costs, vec![(149, 4), (98, 4), (69, 4), (149, 4), (98, 4)]);
    }

    /// `T0 .. Tn-1`, each `[Error<Ti+1>, Error<Ti+2>, `Ai]` (indices mod
    /// n), and `U0 .. Un-1` alike with `` `Bi ``: unions whose paths
    /// branch at every level.
    fn branching(n: usize) -> Vec<(String, String)> {
        let mut defs = vec![];
        for (name, tag) in [("T", "A"), ("U", "B")] {
            for i in 0..n {
                let (a, b) = ((i + 1) % n, (i + 2) % n);
                let body = format!("[Error<{name}{a}>, Error<{name}{b}>, `{tag}{i}]");
                defs.push((format!("{name}{i}"), body));
            }
        }
        defs
    }

    /// The steps diff takes (every part pair it walks) for `t` less `less`.
    fn diff_steps(defs: &[(String, String)], t: &str, less: &str) -> usize {
        let defs: Vec<(&str, &str)> = defs.iter().map(|(n, b)| (&**n, &**b)).collect();
        let (env, t) = typed(&defs, t);
        super::DIFF_STEPS.with(|n| n.set(0));
        t.diff(&env, &parsed(&env, less)).unwrap();
        super::DIFF_STEPS.with(|n| n.get())
    }

    // Over branching recursive unions, an Error nesting `d` deep takes steps
    // linear in `d`, and a family of `n` definitions stays within the pairs
    // the walk may unfold.
    #[test]
    fn diff_over_branching_unions_is_bounded() {
        let nested = |d: usize| format!("{}`C{}", "Error<".repeat(d), ">".repeat(d));
        let deep: Vec<usize> = [8, 16]
            .iter()
            .map(|&d| diff_steps(&branching(2), "T0", &nested(d)))
            .collect();
        let wide: Vec<usize> =
            [8, 16].iter().map(|&n| diff_steps(&branching(n), "T0", "U0")).collect();
        assert_eq!((deep, wide), (vec![99, 195], vec![14001, 14001]));
    }

    // could_match over a branching family answers an overlap once it has
    // unfolded its pairs.
    #[test]
    fn could_match_over_branching_unions_is_bounded() {
        let defs: Vec<(String, String)> = branching(16);
        let defs: Vec<(&str, &str)> = defs.iter().map(|(n, b)| (&**n, &**b)).collect();
        let (env, t) = typed(&defs, "T0");
        MATCH_PAIRS.with(|n| n.set(0));
        let could = t.could_match(&env, &parsed(&env, "U0")).unwrap();
        let pairs = MATCH_PAIRS.with(|n| n.get());
        assert_eq!((could, pairs), (true, 14));
    }

    // A select over a DAG of named unions (Li = [Li-1, Mi-1], Mi = [Mi-1,
    // Li-1]) takes an arm's test off each name once, and refutes a test
    // nothing the names hold could match once per name, not once per path.
    #[test]
    fn diff_and_could_match_take_each_name_of_a_union_dag_once() {
        let defs = union_dag(20);
        let defs: Vec<(&str, &str)> = defs.iter().map(|(n, b)| (&**n, &**b)).collect();
        let (env, t) = typed(&defs, "L20");
        super::DIFF_PAIRS.with(|n| n.set(0));
        let rest = t.diff(&env, &parsed(&env, "`A")).unwrap();
        assert_eq!(rest.to_string(), "[`B, `C]");
        assert_eq!(super::DIFF_PAIRS.with(|n| n.get()), 39);
        MATCH_PAIRS.with(|n| n.set(0));
        assert!(!parsed(&env, "`D(i64)").could_match(&env, &t).unwrap());
        assert_eq!(MATCH_PAIRS.with(|n| n.get()), 39);
    }

    // Past the walk's budget a difference is wider than exact, and what it
    // left out is no measure of what the subtrahend holds (the difference
    // from it loses the error behind a name): diff_exact says so.
    #[test]
    fn diff_exact_past_the_budget_is_none() {
        let names: Vec<(String, String)> = (0..WALK_PAIRS + 100)
            .map(|i| (format!("N{i}"), format!("`N{i}")))
            .chain([("Zerr".to_string(), "Error<`E>".to_string())])
            .collect();
        let defs: Vec<(&str, &str)> = names.iter().map(|(n, b)| (&**n, &**b)).collect();
        let all = names.iter().map(|(n, _)| &**n).collect::<Vec<_>>().join(", ");
        let (env, t) = typed(&defs, &format!("[{all}, null]"));
        let error = Type::Primitive(Typ::Error.into());
        assert!(t.diff_exact(&env, &error).unwrap().is_none());
        let twice = t.diff(&env, &t.diff(&env, &error).unwrap()).unwrap();
        assert!(!twice.to_string().contains("Zerr"));
    }

    // Over names that each name the two before them, the paths to the
    // first double at every level: each name is expanded once, and a
    // member two names hold is one member, where it was first met.
    #[test]
    fn dispatch_members_expand_each_name_once() {
        let mut names = vec![
            ("L0".to_string(), "[`A, null, Error<`E>]".to_string()),
            ("M0".to_string(), "[`B, null]".to_string()),
        ];
        for i in 1..=40 {
            names.push((format!("L{i}"), format!("[L{}, M{}]", i - 1, i - 1)));
            names.push((format!("M{i}"), format!("[M{}, L{}]", i - 1, i - 1)));
        }
        let defs: Vec<(&str, &str)> = names.iter().map(|(n, b)| (&**n, &**b)).collect();
        let (env, t) = typed(&defs, "L40");
        let members = Type::dispatch_members(&env, &t).unwrap();
        let printed = format_with_flags(PrintFlag::DerefTVars, || {
            members.iter().map(|m| m.to_string()).collect::<Vec<_>>().join(", ")
        });
        assert_eq!(printed, "null, Error<`E>, `A, `B");
    }

    // Two spellings of one type are one member, and a member another
    // holds stands before it, whichever was met first.
    #[test]
    fn dispatch_arms_are_one_per_type_narrower_first() {
        let defs = [
            ("X", "[i64, string]"),
            ("Wide", "[Array<[i64, string]>, null]"),
            ("Narrow", "[Array<i64>, Array<X>, string]"),
            ("Zed", "[Array<i64>, Array<X>, string]"),
        ];
        let printed = |t: &str| {
            let (env, t) = typed(&defs, t);
            let members = Type::dispatch_arms(&env, &t).unwrap();
            format_with_flags(PrintFlag::DerefTVars, || {
                members.iter().map(|m| m.to_string()).collect::<Vec<_>>().join(", ")
            })
        };
        assert_eq!(printed("[Narrow, Wide]"), "string, Array<i64>, Array<X>, null");
        assert_eq!(
            printed("[Wide, Zed]"),
            "null, Array<i64>, Array<[i64, string]>, string"
        );
        assert_eq!(
            printed("[Wide, Array<[null, i64, string]>, Narrow]"),
            "string, Array<i64>, Array<X>, null, Array<[i64, null, string]>"
        );
    }

    // A member whose every value the arms before it take is no arm, as
    // the select over the arms would find it dead.
    #[test]
    fn dispatch_arms_leave_out_a_member_the_arms_before_cover() {
        let defs = [
            ("P", "[Error<`A>, null]"),
            ("Q", "[Error<`B>, string]"),
            ("R", "[Error<[`A, `B]>, i64]"),
            ("AB", "Error<[`A, `B]>"),
        ];
        let printed = |t: &str| {
            let (env, t) = typed(&defs, t);
            let members = Type::dispatch_arms(&env, &t).unwrap();
            format_with_flags(PrintFlag::DerefTVars, || {
                members.iter().map(|m| m.to_string()).collect::<Vec<_>>().join(", ")
            })
        };
        assert_eq!(printed("[R, Q, P]"), "null, Error<`A>, string, Error<`B>, i64");
        assert_eq!(printed("[AB, Error<`A>, Error<`B>]"), "Error<`A>, Error<`B>");
    }

    // Two members cross where one value may be of both and neither holds
    // the other; the empty array is a value of every array type.
    #[test]
    fn dispatch_crossing_is_a_shared_value_neither_member_holds() {
        let defs = [
            ("S", "Array<[i64, string]>"),
            ("N", "Array<[i64, null]>"),
            ("Arr<'a>", "Array<'a>"),
            ("Rec<'a>", "{v: Array<'a>}"),
            ("L<'a>", "[`Cons('a, L<'a>), `Nil]"),
            ("P<'a>", "('a, i64)"),
        ];
        let crossing = |t: &str| {
            let (env, t) = typed(&defs, t);
            let members = Type::dispatch_members(&env, &t).unwrap();
            Type::dispatch_crossing(&env, &members).unwrap().is_some()
        };
        for t in [
            "[S, N]",
            "[Array<i64>, Array<string>]",
            "[List<i64>, List<string>]",
            "[Map<string, i64>, Map<string, string>]",
            "[(i64, [i64, string]), ([i64, null], i64)]",
            "[Error<[`A, `B]>, Error<[`B, `C]>]",
            "[`T(Array<i64>), `T(Array<string>)]",
            "[{a: Array<i64>}, {a: Array<string>}]",
            "[(i64, Array<i64>), (i64, Array<string>)]",
            "[(Arr<i64>, i64), (Arr<string>, i64)]",
            "[(Rec<i64>, i64), (Rec<string>, i64)]",
            "[(L<i64>, i64), (L<string>, i64)]",
            "[Error<Arr<i64>>, Error<Arr<string>>]",
        ] {
            assert!(crossing(t), "{t}")
        }
        for t in [
            "[Array<i64>, S]",
            "[Array<i64>, null, string]",
            "[(i64, i64), (string, string)]",
            "[(i64, i64), (i64, [i64, string])]",
            "[Error<`A>, Error<`B>, Error<[`A, `B]>]",
            "[`T(Array<i64>), `U(Array<string>)]",
            "[{a: Array<i64>}, {b: Array<string>}]",
            "[Array<i64>, Map<string, i64>, List<i64>]",
            "[(i64, Array<i64>), (string, Array<string>)]",
            "[(Arr<i64>, i64), (Arr<string>, string)]",
            "[(L<i64>, i64), (L<string>, string)]",
            "[(P<i64>, i64), (P<string>, i64)]",
            "[L<i64>, L<string>]",
        ] {
            assert!(!crossing(t), "{t}")
        }
    }

    // One definition applied to two open cells is two types, each
    // expanded; applied to one cell twice, it is expanded once.
    #[test]
    fn dispatch_members_expand_a_name_per_open_cell() {
        let (env, t) = typed(&[("F<'t>", "['t, null]")], "(F<'a>, F<'b>, F<'a>)");
        let t = t.named_in(&mut AHashMap::default());
        let Type::Tuple(members) = &t else { unreachable!() };
        let t = Type::Set(members.clone());
        let members = Type::dispatch_members(&env, &t).unwrap();
        let printed = format_with_flags(PrintFlag::DerefTVars, || {
            members.iter().map(|m| m.to_string()).collect::<Vec<_>>().join(", ")
        });
        assert_eq!(printed, "null, 'a: unbound, 'b: unbound");
    }

    /// `T` and `U`, each `[Error<T>, Error<U>, tag]`, `T` less an Error
    /// tower `d` deep of `` `A ``: a residual whose paths double at every
    /// level, its parts shared.
    fn residual(d: usize) -> (Env, Type) {
        let defs = [("T", "[Error<T>, Error<U>, `A]"), ("U", "[Error<T>, Error<U>, `B]")];
        let (env, t) = typed(&defs, "T");
        let tower = format!("{}`A{}", "Error<".repeat(d), ">".repeat(d));
        let r = t.diff(&env, &parsed(&env, &tower)).unwrap();
        (env, r)
    }

    /// The pairs and the steps diff takes for `t` less `less`, and the
    /// difference, `None` where a budget widened it.
    fn diff_cost(env: &Env, t: &Type, less: &str) -> (usize, usize, Option<Type>) {
        super::DIFF_PAIRS.with(|n| n.set(0));
        super::DIFF_STEPS.with(|n| n.set(0));
        let rest = t.diff_exact(env, &parsed(env, less)).unwrap();
        let pairs = super::DIFF_PAIRS.with(|n| n.get());
        (pairs, super::DIFF_STEPS.with(|n| n.get()), rest)
    }

    // A select's next arm subtracts from the residual the arms before it
    // left, a DAG whose paths double at every level: each pair of its
    // shared parts is walked once, through a named pair in progress below
    // it, so the cost grows with the depth and the difference stays exact.
    #[test]
    fn diff_of_a_shared_residual_walks_each_part_once() {
        let costs: Vec<_> = [8, 12, 16]
            .iter()
            .map(|&d| {
                let (env, r) = residual(d);
                let (pairs, _, rest) = diff_cost(&env, &r, "Error<U>");
                let tower = format!("{}`B{}", "Error<".repeat(d + 1), ">".repeat(d + 1));
                let (_, steps, deeper) = diff_cost(&env, &r, &tower);
                let rest = rest.map(|r| r.to_string());
                (pairs, rest, steps, deeper.is_some())
            })
            .collect();
        let rest = Some("[Error<`A>, `A]".to_string());
        assert_eq!(
            costs,
            vec![
                (17, rest.clone(), 148, true),
                (25, rest.clone(), 198, true),
                (33, rest, 245, true)
            ]
        );
    }

    // Over residuals of the doubling family, where a pair's difference is
    // kept only while the path holds nothing its walk reached, the memos
    // change no answer.
    #[test]
    fn memos_change_no_answer_over_shared_residuals() {
        let (env, _) = residual(0);
        let mut pool: Vec<Type> = [2, 3, 5]
            .iter()
            .map(|&d| {
                let tower = format!("{}`A{}", "Error<".repeat(d), ">".repeat(d));
                parsed(&env, "T").diff(&env, &parsed(&env, &tower)).unwrap()
            })
            .collect();
        for t in ["T", "U", "Error<U>", "Error<Error<`B>>", "[Error<T>, `A]"] {
            pool.push(parsed(&env, t));
        }
        memos_agree(&env, &pool);
    }

    // A difference kept for a pair of shared unions is read again only
    // where the path holds nothing its walk reached: V's rest less U's,
    // each a residual of shared parts, meets a part first off the path of
    // a pair its walk enters and again beneath that pair.
    #[test]
    fn memos_change_no_answer_over_shared_parts() {
        let (env, _) = typed(
            &[
                ("T", "[`C, Array<V>]"),
                ("U", "[Error<Error<U>>, Error<V>, Error<T>, `A]"),
                ("V", "[Array<W>, Error<Error<U>>, `B]"),
                ("W", "[Error<Error<T>>, Error<U>, List<T>, List<W>, `C]"),
            ],
            "null",
        );
        let less = |t: &str, arms: &[&str]| {
            arms.iter()
                .fold(parsed(&env, t), |r, a| r.diff(&env, &parsed(&env, a)).unwrap())
        };
        let pool = [
            less(
                "U",
                &[
                    "`A",
                    "[Error<List<`B>>, Error<T>]",
                    "List<U>",
                    "Error<`B>",
                    "Error<Error<Error<List<Error<Error<Error<`B>>>>>>>",
                ],
            ),
            less("V", &["Error<Array<Array<Error<Error<Error<`B>>>>>>"]),
        ];
        memos_agree(&env, &pool);
    }

    /// Walks asking whether a union is one of several, each holding the
    /// cell at the head of one long chain of forwarding links, read the
    /// chain's end once while no cell is written.
    #[test]
    fn walks_as_one_of_reads_a_long_chain_once() {
        let n = 2000;
        let cells: Vec<TVar> =
            (0..n).map(|i| TVar::empty_named(arcstr::format!("a{i}"))).collect();
        for c in &cells {
            c.set_level(Level::TOP)
        }
        for w in cells.windows(2) {
            w[0].bind(Type::TVar(w[1].clone()))
        }
        let union = |t: Typ| {
            Type::Set(GcSlice::from_iter([
                Type::TVar(cells[0].clone()),
                Type::Primitive(t.into()),
            ]))
        };
        let members = [Typ::I64, Typ::F64, Typ::String, Typ::Bool].map(union);
        CHAIN_STEPS.with(|s| s.set(0));
        let mut ends = StandingEnds::default();
        assert!(!union(Typ::U8).walks_as_one_of(&members, &mut ends));
        assert!(!union(Typ::U16).walks_as_one_of(&members, &mut ends));
        let steps = CHAIN_STEPS.with(|s| s.get());
        assert!(steps <= n + 8, "{steps} links walked for {} members", members.len());
        assert!(union(Typ::Bool).walks_as_one_of(&members, &mut ends));
    }

    #[test]
    fn a_cell_met_beside_itself_pairs_with_no_other() {
        let cell = |n: &str| Type::TVar(TVar::empty_generic(arcstr::ArcStr::from(n)));
        let written = |src: &str, cells: &[(&str, &Type)]| {
            let known: AHashMap<arcstr::ArcStr, Type> = cells
                .iter()
                .map(|(n, t)| (arcstr::ArcStr::from(*n), (*t).clone()))
                .collect();
            parse_type(src).unwrap().replace_tvars(&known)
        };
        let (a, b, c) = (cell("a"), cell("b"), cell("c"));
        let f0 = written("fn<'a: Any>(x: 'a) -> 'a", &[("a", &a)]);
        let shared =
            written("fn<'a: Any, 'b: Any>(x: 'a) -> 'b", &[("a", &a), ("b", &b)]);
        let apart = written("fn<'c: Any, 'b: Any>(x: 'c) -> 'b", &[("c", &c), ("b", &b)]);
        let renamed = written("fn<'c: Any>(x: 'c) -> 'c", &[("c", &c)]);
        assert!(!union_identical(&f0, &shared));
        assert!(!union_identical(&shared, &f0));
        assert!(!union_identical(&f0, &apart));
        assert!(union_identical(&f0, &renamed));
        // Unquantified outer generic cells never alpha-pair.
        let unq_a = written("fn(x: 'a) -> 'a", &[("a", &a)]);
        let unq_c = written("fn(x: 'c) -> 'c", &[("c", &c)]);
        assert!(!union_identical(&unq_a, &unq_c));

        // Also when the shared cell stands inside a shared composite Arc or a bound cell.
        let arr_a = Type::Array(Gc::new(a.clone()));
        let bound_c = cell("c");
        let Type::TVar(cv) = &bound_c else { unreachable!() };
        cv.bind(arr_a.clone());
        let g0 = written("fn(x: 'p) -> 'a", &[("p", &arr_a), ("a", &a)]);
        let g1 = written("fn(x: 'p) -> 'b", &[("p", &arr_a), ("b", &b)]);
        assert!(!union_identical(&g0, &g1));
        let h0 = written("fn(x: 'c) -> 'a", &[("c", &bound_c), ("a", &a)]);
        let h1 = written("fn(x: 'c) -> 'b", &[("c", &bound_c), ("b", &b)]);
        assert!(!union_identical(&h0, &h1));
    }

    #[test]
    fn a_bound_cell_on_the_right_keeps_the_sides() {
        let cell = |n: &str| Type::TVar(TVar::empty_generic(arcstr::ArcStr::from(n)));
        let written = |src: &str, cells: &[(&str, &Type)]| {
            let known: AHashMap<arcstr::ArcStr, Type> = cells
                .iter()
                .map(|(n, t)| (arcstr::ArcStr::from(*n), (*t).clone()))
                .collect();
            parse_type(src).unwrap().replace_tvars(&known)
        };
        let (a, b, c, e) = (cell("a"), cell("b"), cell("c"), cell("e"));
        let f0 = written("fn(x: Array<'a>, y: 'a) -> null", &[("a", &a)]);
        let Type::TVar(cv) = &c else { unreachable!() };
        cv.bind(written("Array<'b>", &[("b", &b)]));
        let bound = written("fn(x: 'c, y: 'e) -> null", &[("c", &c), ("e", &e)]);
        let plain = written("fn(x: Array<'b>, y: 'e) -> null", &[("b", &b), ("e", &e)]);
        assert!(!union_identical(&f0, &bound));
        assert!(!union_identical(&bound, &f0));
        assert!(!union_identical(&f0, &plain));
    }

    #[test]
    fn members_of_one_alternative_collapse_only_as_they_stand() {
        let (env, _) = typed(&[("R<'f>", "{f: 'f}"), ("Pair<'f>", "('f, 'f)")], "null");
        let parse_pair = |written: &str| {
            let t = parsed(&env, written).named_in(&mut AHashMap::default());
            let Type::Set(ref ms) = t else { unreachable!("{t}") };
            (ms[0].clone(), ms[1].clone())
        };
        // Bare functions of one alternative stay two.
        let (p, q) = parse_pair("[fn(q: 'c) -> i64, fn(q: 'd) -> i64]");
        let u = Type::union_exact_of_parts(&env, &[&p, &q], &[0, 0]).unwrap();
        assert!(matches!(&u, Type::Set(ms) if ms.len() == 2), "{u}");
        // Linear applied typedef keeps both distinct function members inside the param.
        let (p, q) = parse_pair("[R<fn(q: 'c) -> i64>, R<fn(q: 'd) -> i64>]");
        let u = Type::union_exact_of_parts(&env, &[&p, &q], &[0, 0]).unwrap();
        assert!(
            matches!(&u, Type::Ref(r) if matches!(&r.params[0], Type::Set(ms) if ms.len() == 2)),
            "{u}"
        );
        // Non-linear applied typedef of one alternative stays two members.
        let (p, q) = parse_pair("[Pair<fn(q: 'c) -> i64>, Pair<fn(q: 'd) -> i64>]");
        let u = Type::union_exact_of_parts(&env, &[&p, &q], &[0, 0]).unwrap();
        assert!(matches!(&u, Type::Set(ms) if ms.len() == 2), "{u}");
        // Variant with two differing positions (one differing only by renaming) stays two.
        let (p, q) =
            parse_pair("[`P(fn(q: 'c) -> i64, i64), `P(fn(q: 'd) -> i64, string)]");
        let u = Type::union_exact_of_parts(&env, &[&p, &q], &[0, 0]).unwrap();
        assert!(matches!(&u, Type::Set(ms) if ms.len() == 2), "{u}");
    }

    #[test]
    fn diff_subtracts_maps_and_open_cells_under_any() {
        let (env, _) = typed(&[], "null");
        for (t0, t1, empty) in [
            ("Map<string, i64>", "Map<Any, Any>", true),
            ("Map<string, i64>", "Map<string, Any>", true),
            ("Map<string, 'a>", "Map<string, Any>", true),
            ("Map<string, 'a>", "Map<Any, Any>", true),
            ("Map<string, i64>", "Map<i64, Any>", false),
            ("Array<'a>", "Array<Any>", true),
            ("List<'a>", "List<Any>", true),
            ("'a", "Any", true),
        ] {
            let d = parsed(&env, t0).diff(&env, &parsed(&env, t1)).unwrap();
            assert_eq!(d.is_uninhabited(), empty, "{t0} - {t1} = {d}");
        }
        // Open cell less another cell bound to Any is empty.
        let a = Type::TVar(TVar::empty_named(literal!("a")));
        let b_var = TVar::empty_named(literal!("b"));
        b_var.bind(Type::Any);
        let d = a.diff(&env, &Type::TVar(b_var)).unwrap();
        assert!(d.is_uninhabited(), "{d}");
    }

    #[test]
    fn diff_one_part_keeps_lone_open_cell_after_subtracting_null() {
        let (env, _) = typed(&[], "null");
        let t0 = parsed(&env, "`B(['b, null])");
        let t1 = parsed(&env, "`B(null)");
        let d = t0.diff(&env, &t1).unwrap();
        assert_eq!(d.to_string(), "`B('b)");
        let t0 = parsed(&env, "(['b, null], i64)");
        let t1 = parsed(&env, "(null, Any)");
        let d = t0.diff(&env, &t1).unwrap();
        assert_eq!(d.to_string(), "('b, i64)");
    }

    #[test]
    fn diff_of_two_tuple_dags_is_linear_in_their_nodes() {
        let env = Env::default();
        let dag = |leaf: &str, depth: usize| {
            let mut t = parsed(&env, leaf);
            for _ in 0..depth {
                t = Type::Tuple(GcSlice::from_iter([t.clone(), t.clone()]));
            }
            t
        };
        let bound_dag = |leaf: &str, depth: usize| {
            let mut t = parsed(&env, leaf);
            for i in 0..depth {
                let tv = TVar::empty_named(arcstr::format!("n{i}"));
                tv.bind(t);
                let v = Type::TVar(tv);
                t = Type::Tuple(GcSlice::from_iter([v.clone(), v]));
            }
            t
        };
        for depth in [16, 26] {
            let narrow = dag("(i64, i64)", depth);
            let wide = dag("([i64, null], i64)", depth);
            super::HELD_STEPS.with(|n| n.set(0));
            assert!(narrow.diff(&env, &wide).unwrap().is_uninhabited());
            let steps = super::HELD_STEPS.with(|n| n.get());
            assert!(
                steps <= depth * 8 + 128,
                "bare tuple DAG depth {depth} took {steps} Held steps"
            );

            let narrow_b = bound_dag("(i64, i64)", depth);
            let wide_b = bound_dag("([i64, null], i64)", depth);
            super::HELD_STEPS.with(|n| n.set(0));
            assert!(narrow_b.diff(&env, &wide_b).unwrap().is_uninhabited());
            let steps_b = super::HELD_STEPS.with(|n| n.get());
            assert!(
                steps_b <= depth * 12 + 128,
                "bound-cell DAG depth {depth} took {steps_b} Held steps"
            );
        }
    }

    #[test]
    fn union_of_many_struct_alternatives_collapses_linearly() {
        let env = Env::default();
        let structs: Vec<Type> = (0..2000)
            .map(|_| {
                Type::Struct(GcSlice::from_iter([
                    (literal!("x"), Type::Primitive(Typ::I64.into()), Default::default()),
                    (
                        literal!("y"),
                        Type::Primitive(Typ::String.into()),
                        Default::default(),
                    ),
                ]))
            })
            .collect();
        let refs: Vec<&Type> = structs.iter().collect();
        super::HELD_READS.with(|n| n.set(0));
        let u = Type::union(&env, &refs).unwrap();
        assert_eq!(u.to_string(), "{ x: i64, y: string }");
        assert_eq!(super::HELD_READS.with(|n| n.get()), 0);
        // Indexed `apart` also handles many distinct alternatives in O(1) lookup.
        let mut alts = Alternatives::new(structs.iter().cloned().collect());
        super::HELD_READS.with(|n| n.set(0));
        for w in structs.windows(2) {
            assert!(!alts.apart(&w[0], &w[1]));
            assert!(alts.apart(&w[0], &w[0]));
        }
        assert_eq!(super::HELD_READS.with(|n| n.get()), 1);
    }

    #[test]
    fn fn_union_identical_never_pairs_enclosing_live_written_or_rigid_cells() {
        use crate::{
            LambdaId,
            typ::{FnArgKind, FnArgType, FnType, tvar::Level},
        };
        let env = Env::default();
        let make_fn0 = |ret: &Type| {
            Type::Fn(Gc::new(FnType {
                rtype: ret.clone(),
                throws: Type::Bottom,
                ..FnType::default()
            }))
        };

        // Enclosing rigid Level::Def variables (`'a`, `'b`) must not pair.
        let def_owner = LambdaId::new();
        let def_a = TVar::empty_named(literal!("a"));
        def_a.set_level(Level::Def { depth: 1, owner: def_owner });
        let _ga = def_a.open_rigid();
        let def_b = TVar::empty_named(literal!("b"));
        def_b.set_level(Level::Def { depth: 1, owner: def_owner });
        let _gb = def_b.open_rigid();
        let f_def_a = make_fn0(&Type::TVar(def_a.clone()));
        let f_def_b = make_fn0(&Type::TVar(def_b.clone()));
        assert!(!union_identical(&f_def_a, &f_def_b));
        assert!(union_identical(&f_def_a, &f_def_a));
        assert!(!super::union_collapses(
            &f_def_a,
            &f_def_b,
            &mut super::Collapsing::new()
        ));

        // Non-rigid Level::Def variables must not pair either.
        let live_a = TVar::empty_named(literal!("la"));
        live_a.set_level(Level::Def { depth: 1, owner: def_owner });
        let live_b = TVar::empty_named(literal!("lb"));
        live_b.set_level(Level::Def { depth: 1, owner: def_owner });
        assert!(!union_identical(
            &make_fn0(&Type::TVar(live_a)),
            &make_fn0(&Type::TVar(live_b)),
        ));

        // Top-level cells must not pair.
        let top_a = TVar::empty_named(literal!("ta"));
        top_a.set_level(Level::Top);
        let top_b = TVar::empty_named(literal!("tb"));
        top_b.set_level(Level::Top);
        assert!(!union_identical(
            &make_fn0(&Type::TVar(top_a.clone())),
            &make_fn0(&Type::TVar(top_b.clone())),
        ));
        // `same_up_to_renaming` still equates separate definitions' top-level cells.
        assert!(
            make_fn0(&Type::TVar(top_a))
                .same_up_to_renaming(&env, &make_fn0(&Type::TVar(top_b)))
        );

        // Body-written Level::Written cells must not pair.
        let wr_a = TVar::empty_named(literal!("wa"));
        wr_a.set_level(Level::Written);
        let wr_b = TVar::empty_named(literal!("wb"));
        wr_b.set_level(Level::Written);
        assert!(!union_identical(
            &make_fn0(&Type::TVar(wr_a)),
            &make_fn0(&Type::TVar(wr_b)),
        ));

        // Rigid Level::Generic cells must not pair.
        let rg_a = TVar::empty_generic(literal!("ra"));
        let _gra = rg_a.open_rigid();
        let rg_b = TVar::empty_generic(literal!("rb"));
        let _grb = rg_b.open_rigid();
        assert!(!union_identical(
            &make_fn0(&Type::TVar(rg_a)),
            &make_fn0(&Type::TVar(rg_b)),
        ));

        // Declared quantifier membership parity: declared vs undeclared generic
        // variables must not pair.
        let qa = TVar::empty_generic(literal!("a"));
        let ub = TVar::empty_generic(literal!("b"));
        let f_q0 = Type::Fn(
            FnType {
                args: GcSlice::from_iter([
                    FnArgType {
                        kind: FnArgKind::Positional { name: Some(literal!("x")) },
                        typ: Type::TVar(qa.clone()),
                    },
                    FnArgType {
                        kind: FnArgKind::Positional { name: Some(literal!("y")) },
                        typ: Type::TVar(ub.clone()),
                    },
                ]),
                rtype: Type::Tuple(GcSlice::from_iter([
                    Type::TVar(qa.clone()),
                    Type::TVar(ub),
                ])),
                throws: Type::Bottom,
                ..FnType::default()
            }
            .declaring(&[(qa, Type::Any)])
            .unwrap(),
        );
        let qc = TVar::empty_generic(literal!("c"));
        let ud = TVar::empty_generic(literal!("d"));
        let f_q1_swapped = Type::Fn(
            FnType {
                args: GcSlice::from_iter([
                    FnArgType {
                        kind: FnArgKind::Positional { name: Some(literal!("x")) },
                        typ: Type::TVar(ud.clone()),
                    },
                    FnArgType {
                        kind: FnArgKind::Positional { name: Some(literal!("y")) },
                        typ: Type::TVar(qc.clone()),
                    },
                ]),
                rtype: Type::Tuple(GcSlice::from_iter([
                    Type::TVar(ud),
                    Type::TVar(qc.clone()),
                ])),
                throws: Type::Bottom,
                ..FnType::default()
            }
            .declaring(&[(qc, Type::Any)])
            .unwrap(),
        );
        assert!(!union_identical(&f_q0, &f_q1_swapped));
    }

    #[test]
    fn union_and_diff_handle_type_app_cells_and_sets() {
        let env = Env::default();
        let f = TVar::empty_generic(literal!("f"));
        let g = TVar::empty_generic(literal!("g"));
        let a = TVar::empty_generic(literal!("a"));
        let b = TVar::empty_generic(literal!("b"));
        let i64_ty = Type::Primitive(Typ::I64.into());
        let str_ty = Type::Primitive(Typ::String.into());
        let app = |c: &TVar, arg: &Type| {
            Type::App(Gc::new(Type::TVar(c.clone())), Gc::new(arg.clone()))
        };

        // Distinct open constructor applications must NOT collapse in union.
        let fa = app(&f, &Type::TVar(a.clone()));
        let gb = app(&g, &Type::TVar(b));
        let u = Type::union(&env, &[&fa, &gb]).unwrap();
        let Type::Set(ms) = &u else { panic!("expected 2-member Set, got {u}") };
        assert_eq!(ms.len(), 2);

        // Same cells collapse.
        let fa2 = app(&f, &Type::TVar(a));
        let u_same = Type::union(&env, &[&fa, &fa2]).unwrap();
        assert!(matches!(u_same, Type::App(..)));

        // Union with a Set flattens cleanly rather than nesting.
        let f_i64 = app(&f, &i64_ty);
        let g_i64 = app(&g, &i64_ty);
        let set_g_str = Type::Set(GcSlice::from_iter([g_i64.clone(), str_ty.clone()]));
        let u_flat = Type::union(&env, &[&f_i64, &set_g_str]).unwrap();
        let Type::Set(ms) = &u_flat else {
            panic!("expected 3-member Set, got {u_flat}")
        };
        assert_eq!(ms.len(), 3);

        // Filled `App` expands in `union` and `diff`.
        let h = TVar::empty_generic(literal!("h"));
        h.bind(Type::Array(Gc::new(Type::Hole)));
        let h_i64 = app(&h, &i64_ty);
        let arr_i64 = Type::Array(Gc::new(i64_ty.clone()));
        let u_filled = Type::union(&env, &[&h_i64, &arr_i64]).unwrap();
        assert_eq!(u_filled.to_string(), "Array<i64>");
        assert!(h_i64.diff(&env, &arr_i64).unwrap().is_uninhabited());

        // `Set.diff(App)` and `App.diff(Set)` handle `App` properly.
        let set_f_str = Type::Set(GcSlice::from_iter([f_i64.clone(), str_ty.clone()]));
        assert_eq!(set_f_str.diff(&env, &f_i64).unwrap(), str_ty);
        let kept = set_f_str.diff(&env, &g_i64).unwrap();
        let Type::Set(ms) = &kept else {
            panic!("expected unchanged 2-member Set, got {kept}")
        };
        assert_eq!(ms.len(), 2);
        assert!(f_i64.diff(&env, &set_f_str).unwrap().is_uninhabited());
    }

    #[test]
    fn non_positive_cycle_matches_brute_force_on_small_matrices() {
        fn brute_has_other(
            n: usize,
            cost: &impl Fn(usize, usize) -> Option<usize>,
            forced: Option<(usize, usize)>,
        ) -> Option<(usize, usize)> {
            let limit: usize =
                (0..n).try_fold(0usize, |s, i| cost(i, i).map(|c| s + c))?;
            fn dfs(
                n: usize,
                i: usize,
                spent: usize,
                limit: usize,
                cost: &impl Fn(usize, usize) -> Option<usize>,
                forced: Option<(usize, usize)>,
                taken: &mut [bool],
                moved: Option<(usize, usize)>,
            ) -> Option<(usize, usize)> {
                if i == n {
                    return moved;
                }
                for j in 0..n {
                    if taken[j] {
                        continue;
                    }
                    if let Some((fi, fj)) = forced
                        && i == fi
                        && j != fj
                    {
                        continue;
                    }
                    let Some(c) = cost(i, j) else { continue };
                    if spent + c > limit {
                        continue;
                    }
                    taken[j] = true;
                    let m = moved.or((i != j).then_some((i, j)));
                    if let Some(ans) =
                        dfs(n, i + 1, spent + c, limit, cost, forced, taken, m)
                    {
                        taken[j] = false;
                        return Some(ans);
                    }
                    taken[j] = false;
                }
                None
            }
            let mut taken = vec![false; n];
            dfs(n, 0, 0, limit, cost, forced, &mut taken, None)
        }

        // Targeted edge cases: zero cycle + negative cycle together, 3-cycle,
        // missing diagonal, n < 2.
        assert_eq!(super::non_positive_cycle(1, |_, _| Some(1)), None);
        assert_eq!(
            super::non_positive_cycle(3, |i, j| (i != 1 || j != 1).then_some(1)),
            None
        );
        // Zero cycle (0 <-> 1) plus negative cycle (2 <-> 3).
        let mixed = [
            [Some(2), Some(2), None, None],
            [Some(2), Some(2), None, None],
            [None, None, Some(2), Some(1)],
            [None, None, Some(1), Some(2)],
        ];
        let got = super::non_positive_cycle(4, |i, j| mixed[i][j]).unwrap();
        assert_ne!(got.0, got.1);
        assert!(brute_has_other(4, &|i, j| mixed[i][j], Some(got)).is_some());

        // Randomized equivalence over n = 2..=6.
        let mut seed = 0x5eed_cafe_1234_5678u64;
        let mut next_u64 = || {
            seed ^= seed << 13;
            seed ^= seed >> 7;
            seed ^= seed << 17;
            seed
        };
        let mut found_some = 0usize;
        let mut found_none = 0usize;
        for n in 2..=6 {
            for _ in 0..200 {
                let mut mat = vec![None; n * n];
                for i in 0..n {
                    mat[i * n + i] = Some((next_u64() % 4) as usize + 1);
                    for j in 0..n {
                        if i != j && next_u64() % 4 != 0 {
                            mat[i * n + j] = Some((next_u64() % 5) as usize);
                        }
                    }
                }
                let cost = |i: usize, j: usize| mat[i * n + j];
                let fast = super::non_positive_cycle(n, cost);
                let brute = brute_has_other(n, &cost, None);
                assert_eq!(fast.is_some(), brute.is_some(), "n={n} mat={mat:?}");
                if let Some((i, j)) = fast {
                    found_some += 1;
                    assert_ne!(i, j);
                    assert!(cost(i, j).is_some());
                    assert!(
                        brute_has_other(n, &cost, Some((i, j))).is_some(),
                        "returned ({i}, {j}) has no witnessing permutation in mat={mat:?}"
                    );
                } else {
                    found_none += 1;
                }
            }
        }
        assert!(found_some > 100 && found_none > 100, "{found_some} / {found_none}");
    }

    #[test]
    fn another_pairing_large_union_is_polynomial() {
        use crate::typ::{FnArgKind, FnArgType, FnType};
        use std::time::Instant;

        // Direct n = 20 worst case (`cost(i, i) = 1`, `cost(i, j) = 2` for `i != j`):
        // would hang under O(n!) backtracking; finishes in milliseconds here.
        let n = 20;
        let t0 = Instant::now();
        assert_eq!(
            super::non_positive_cycle(n, |i, j| Some(if i == j { 1 } else { 2 })),
            None
        );
        // Same n = 20 with one cheap 2-cycle at the end.
        let cheap = super::non_positive_cycle(n, |i, j| {
            Some(if i == j || (i == 18 && j == 19) || (i == 19 && j == 18) {
                1
            } else {
                2
            })
        });
        assert_eq!(cheap, Some((18, 19)));

        // End-to-end `Type::Fn` with two n = 20 unions hitting `another_pairing`.
        let shared: Vec<TVar> =
            (0..n).map(|i| TVar::empty_generic(arcstr::format!("s{i}"))).collect();
        let left: Vec<TVar> =
            (0..n).map(|i| TVar::empty_generic(arcstr::format!("u{i}"))).collect();
        let right: Vec<TVar> =
            (0..n).map(|i| TVar::empty_generic(arcstr::format!("v{i}"))).collect();
        let make_fn = |a: &[TVar], b: &[TVar]| {
            let union =
                Type::Set(GcSlice::from_iter(a.iter().zip(b.iter()).map(|(x, y)| {
                    Type::Tuple(GcSlice::from_iter([
                        Type::TVar(x.clone()),
                        Type::TVar(y.clone()),
                    ]))
                })));
            let quantifiers = triomphe::Arc::from_iter(
                a.iter().chain(b.iter()).map(|tv| tv.name.clone()),
            );
            Type::Fn(Gc::new(FnType {
                args: GcSlice::from_iter([FnArgType {
                    kind: FnArgKind::Positional { name: Some(literal!("x")) },
                    typ: union,
                }]),
                rtype: Type::Primitive(Typ::Null.into()),
                throws: Type::Bottom,
                quantifiers,
                ..FnType::default()
            }))
        };
        let f0 = make_fn(&shared, &left);
        let f1 = make_fn(&shared, &right);
        let mut collapsing = super::Collapsing::new();
        assert!(super::union_collapses(&f0, &f1, &mut collapsing));
        assert!(collapsing.ambiguity.is_none());

        // Swapping the last two shared cells yields an equal-cost 2-cycle (18, 19).
        let mut shared_dup = shared.clone();
        shared_dup[19] = shared[18].clone();
        let f2 = make_fn(&shared_dup, &left);
        let f3 = make_fn(&shared_dup, &right);
        let mut collapsing2 = super::Collapsing::new();
        assert!(super::union_collapses(&f2, &f3, &mut collapsing2));
        assert!(collapsing2.ambiguity.is_some());

        assert!(
            t0.elapsed().as_secs_f64() < 5.0,
            "n = 20 another_pairing took {:?}",
            t0.elapsed()
        );
    }

    #[test]
    fn same_up_to_renaming_distinguishes_nested_parameterized_typedefs() {
        let (env, _) = crate::typ::cast::tests::typed(&[("Box<'a>", "`B('a)")], "null");
        let a = crate::typ::cast::tests::parsed(&env, "Box<Box<string>>");
        let b = crate::typ::cast::tests::parsed(&env, "`B(`B(i64))");
        let c = crate::typ::cast::tests::parsed(&env, "`B(`B(string))");
        assert!(!a.same_up_to_renaming(&env, &b));
        assert!(!b.same_up_to_renaming(&env, &a));
        assert!(a.same_up_to_renaming(&env, &c));
        assert!(c.same_up_to_renaming(&env, &a));
    }
}
