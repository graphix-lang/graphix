use super::super::{
    Solving, TypeSeen, alike, bottom_below, deep, open, shallow, union_of,
};
use super::{empty, has, nothing};
use crate::{
    TypArc, TypSlice,
    env::Env,
    expr::WrittenAt,
    stack::ensure_sufficient,
    typ::{
        AbstractId, Bound, Mutability, NodeKey, RigidRef, TVar, Type,
        setops::strictly_identical, sub,
    },
};
use ahash::AHashMap;
use arcstr::ArcStr;
use netidx_value::Typ;
use poolshark::local::LPooled;
use smallvec::SmallVec;

/// A select's walk over a pair of typedef names: the values in both (as
/// a test or not), or those of the first not in the second.
#[derive(Clone, Copy, PartialEq, Eq, Hash)]
enum Walk {
    Both(bool),
    Less(bool),
}

impl Walk {
    /// Which of the two walks it is, whatever it walks for.
    fn kind(self) -> usize {
        match self {
            Walk::Less(_) => 0,
            Walk::Both(_) => 1,
        }
    }
}

/// The walks over pairs of typedef names in progress. Names recur, so a
/// pair met again inside itself is read without walking it, as giving no
/// value: a value is finite, so what a pair gives is the least set its
/// own unfolding makes of it, which is none where every pair so read ends
/// with none. Where one does not, the outermost pair is walked again
/// reading each pair of that walk ([`Walk::kind`]) as every value it could
/// give: all of the first type, or of the test for the values in both.
/// What a pair inside the outermost gives, where it rests on such a
/// reading, is kept as a name and never as its unfolding, which grows
/// with every pair it passes through. That reading errs only toward more
/// values.
#[derive(Default)]
pub(in crate::typ::bounds) struct Walks {
    /// Each pair in progress, and whether it was met again.
    open: SmallVec<[(Walk, Type, Type, bool); 8]>,
    /// What each pair finished inside the outermost gave, and whether it
    /// rests on a pair read without a walk.
    done: Vec<(Walk, Type, Type, Type, bool)>,
    /// How many times a pair was read without a walk.
    rested: usize,
    /// A pair read as giving nothing gave something, by [`Walk::kind`].
    wrong: [bool; 2],
    /// A pair met again gives every value it could, by [`Walk::kind`].
    whole: [bool; 2],
    /// Declared variables whose bounds are currently being computed, so a
    /// bound cycle (`'a <= '_ (:= 'a)`) resolves to `Any` (identity of `both`).
    bounds_of: SmallVec<[usize; 4]>,
    /// Nesting depth of active `both`/`less` calls; `node_memo` clears at 0.
    depth: usize,
    /// Shared-DAG memo for non-`Ref` pairs `(walk, key(a), key(b))`, used only
    /// when `open` and `bounds_of` are empty.
    node_memo: AHashMap<(Walk, NodeKey, NodeKey), Type>,
    /// Retains memoized input heads while `depth > 0` so `part_key` keys stay unique.
    node_keep: Vec<(Type, Type)>,
}

/// Parameters of two instances of one abstract type `id` narrowed
/// together, honoring D50 (`bottom_below`): differing positions where the
/// representation only reads the parameter become `Bottom`, and `Bottom`
/// is returned only when no value inhabits the merged type.
fn both_abstract(
    env: &Env,
    test: bool,
    id: &AbstractId,
    ps: &[Type],
    qs: &[Type],
) -> Type {
    if ps.len() != qs.len() {
        return Type::Bottom;
    }
    let mut merged: SmallVec<[Type; 4]> = SmallVec::with_capacity(ps.len());
    for (i, (p, q)) in ps.iter().zip(qs.iter()).enumerate() {
        if strictly_identical(p, q) || bottom_below(env, id, i, p) {
            merged.push(p.clone());
        } else if bottom_below(env, id, i, q) {
            merged.push(q.clone());
        } else if p.has_unbound() || q.has_unbound() {
            merged.push(match !test && q.has_unbound() && !p.has_unbound() {
                true => p.clone(),
                false => q.clone(),
            });
        } else if p.contains(env, q).unwrap_or(false)
            && q.contains(env, p).unwrap_or(false)
        {
            merged.push(p.clone());
        } else if bottom_below(env, id, i, &Type::Bottom) {
            merged.push(Type::Bottom);
        } else {
            return Type::Bottom;
        }
    }
    let out = Type::Abstract { id: *id, params: TypSlice::from_iter(merged) };
    if empty(env, &out) { Type::Bottom } else { out }
}

/// Narrow two instances of one abstract type `id` (`ps` vs `qs`), honoring
/// D50 (`bottom_below`) and emptiness.
fn both_abstract_pair(
    env: &Env,
    test: bool,
    id: &AbstractId,
    ps: &[Type],
    qs: &[Type],
) -> Type {
    let out = match same_params(env, id, ps, qs) {
        Some(true) => {
            Type::Abstract { id: *id, params: TypSlice::from_iter(ps.iter().cloned()) }
        }
        Some(false) => return both_abstract(env, test, id, ps, qs),
        None => {
            let a_unbound = ps.iter().any(Type::has_unbound);
            let b_unbound = qs.iter().any(Type::has_unbound);
            let chosen = match !test && b_unbound && !a_unbound {
                true => ps,
                false => qs,
            };
            Type::Abstract {
                id: *id,
                params: TypSlice::from_iter(chosen.iter().cloned()),
            }
        }
    };
    if empty(env, &out) { Type::Bottom } else { out }
}

/// Whether two lists of an abstract type's parameters are the same
/// types; unknown where one holds a variable, which an instance decides.
pub(super) fn same_params(
    env: &Env,
    id: &AbstractId,
    ps: &[Type],
    qs: &[Type],
) -> Option<bool> {
    if ps.len() != qs.len() {
        return Some(false);
    }
    let mut known = true;
    let differ = |(i, (p, q)): &(usize, (&Type, &Type))| {
        !strictly_identical(p, q) && !bottom_below(env, id, *i, p)
    };
    for (_, (p, q)) in ps.iter().zip(qs.iter()).enumerate().filter(differ) {
        match !p.has_unbound() && !q.has_unbound() {
            false => known = false,
            true => {
                let holds = |a: &Type, b: &Type| a.contains(env, b).unwrap_or(false);
                if !holds(p, q) || !holds(q, p) {
                    return Some(false);
                }
            }
        }
    }
    known.then_some(true)
}

pub(super) struct BoundGuard<'a>(&'a std::cell::RefCell<Walks>);

impl Drop for BoundGuard<'_> {
    fn drop(&mut self) {
        self.0.borrow_mut().bounds_of.pop();
    }
}

/// Whether `t` is or unions (through `Set`, filled `App`, or transparent `Ref`)
/// any variable whose address is currently in `active`.
fn holds_active_union_member(env: &Env, t: &Type, active: &[usize]) -> bool {
    let mut seen_refs = TypeSeen::new();
    let mut work: SmallVec<[Type; 4]> = SmallVec::from_iter([t.clone()]);
    while let Some(cur) = work.pop() {
        let s = shallow(&cur);
        match &s {
            Type::TVar(w) if active.contains(&w.cell_addr()) => return true,
            Type::Rigid(w) if active.contains(&w.slot_addr()) => return true,
            Type::Set(ms) => work.extend(ms.iter().cloned()),
            Type::App(c, x) => {
                if let Some(filled) = Type::app_filled(c, x) {
                    work.push(filled);
                }
            }
            Type::Ref(_) if !s.is_trait_ref(env) => {
                if seen_refs.insert(s.clone())
                    && let Ok(body) = s.lookup_ref(env)
                {
                    work.push(body);
                }
            }
            _ => (),
        }
    }
    false
}

impl Solving {
    pub(super) fn enter_bound(&self, addr: usize) -> Option<BoundGuard<'_>> {
        let mut walks = self.walks.borrow_mut();
        if walks.bounds_of.contains(&addr) {
            return None;
        }
        walks.bounds_of.push(addr);
        Some(BoundGuard(&self.walks))
    }

    pub(super) fn bounds_of_empty(&self) -> bool {
        self.walks.borrow().bounds_of.is_empty()
    }

    /// `t` with a typedef at its top unfolded; a type with no value is
    /// nothing.
    pub(super) fn expand(&self, env: &Env, t: &Type) -> Type {
        let t = shallow(t);
        match &t {
            Type::Ref(_) => match t.lookup_ref(env) {
                Ok(e) => ensure_sufficient(|| self.expand(env, &e)),
                Err(_) => t,
            },
            Type::App(c, x) => match Type::app_filled(c, x) {
                Some(filled) => ensure_sufficient(|| self.expand(env, &filled)),
                None => t,
            },
            t if empty(env, t) => Type::Bottom,
            _ => t,
        }
    }

    // XCR claude for claude: [bug/critical] The check runs out of memory on a small
    // program. ``let f = |s, c| { let v = str::parse(s)$; let recent = [v]; (select c {
    // true => opt::ok_or(v, `Missing), false => recent[0] })$ }; f("7", true)`` takes 8
    // GB in 2 s, where 381c57248 asks for an annotation; about a dozen small variants
    // do it. The third probe, a typed read written to a state a select has matched on,
    // does it on 381c57248 too. A variable here can be bounded by a union that holds
    // the variable itself: `both_in` and `less_in` ask for its bound, meet the variable
    // again in what they get, and never end. `meet_demands` now reaches `both_in`
    // through `apart` more often, which is what is new. A bound `v <= [X, v]` says
    // nothing of `v`, so leave it out. Tried, looking at the union's members with
    // `members_of`: the first two programs are refused with a place to annotate and the
    // third runs. Two variables that name each other in their bounds would still go
    // round, so either keep the variable on `bounds_of` while its bound is being met or
    // show that cannot happen. Pin all three under a memory limit. probe:
    // design/review-2026-12-26/repro/rev1230-01-check-eats-memory-default-of-read.gx,
    // rev1230-01-check-eats-memory-was-accepted.gx,
    // rev1230-01-check-eats-memory-read-into-state.gx (rev1230-01)
    // 2026-12-29 gemini: Filter upper bounds holding any active variable as a top-level
    // union member via holds_active_union_member and hold BoundGuard on walks.bounds_of
    // across both_in, less_in, both_any_test, and route_in (with memo gated on
    // bounds_of_empty) so self-referential and mutually recursive union bounds
    // terminate. Pinned by
    // typ::bounds::select::narrow::narrow_test::rev1230_01_self_and_mutually_recursive_union_bounds_terminate
    // and
    // lang::types::rev1230_01_recursive_union_bound_{default_of_read_refused,was_accepted,read_into_state}.
    /// Compute the bound of `v` assuming `v.cell_addr()` is already pushed on
    /// `walks.bounds_of`.
    pub(super) fn bound_of_active(&self, env: &Env, v: &TVar) -> Type {
        let active: SmallVec<[usize; 4]> = self.walks.borrow().bounds_of.clone();
        let res = v
            .cell_above()
            .iter()
            .filter(|u| {
                let s = shallow(u);
                open(&s).is_none()
                    && !holds_active_union_member(env, &s, &active)
                    && !matches!(u, Type::Bound(_))
                    && !u.is_trait_ref(env)
            })
            .fold(Type::Any, |b, u| self.both(env, false, &b, &deep(u)));
        match super::rem::var_no_error(&Type::TVar(v.clone())) {
            true => self.less(env, false, &res, &Type::Primitive(Typ::Error.into())),
            false => res,
        }
    }

    /// Compute the bound of `v` assuming `v.slot_addr()` is already pushed on
    /// `walks.bounds_of`.
    pub(super) fn bound_of_rigid_active(&self, env: &Env, v: &RigidRef) -> Type {
        let active: SmallVec<[usize; 4]> = self.walks.borrow().bounds_of.clone();
        let res = v
            .bounds()
            .iter()
            .filter(|u| {
                let s = shallow(u);
                open(&s).is_none()
                    && !holds_active_union_member(env, &s, &active)
                    && !matches!(u, Type::Bound(_))
                    && !u.is_trait_ref(env)
            })
            .fold(Type::Any, |b, u| self.both(env, false, &b, &deep(u)));
        match super::rem::var_no_error(&Type::Rigid(v.clone())) {
            true => self.less(env, false, &res, &Type::Primitive(Typ::Error.into())),
            false => res,
        }
    }

    /// Run `f` with `v`'s bound while keeping `v` on `walks.bounds_of` so a
    /// bound cycle through `v` or mutually bounded variables terminates.
    fn with_bound_of<R>(&self, env: &Env, v: &TVar, f: impl FnOnce(Type) -> R) -> R {
        let Some(_guard) = self.enter_bound(v.cell_addr()) else {
            let any = match super::rem::var_no_error(&Type::TVar(v.clone())) {
                true => {
                    self.less(env, false, &Type::Any, &Type::Primitive(Typ::Error.into()))
                }
                false => Type::Any,
            };
            return f(any);
        };
        let bound = self.bound_of_active(env, v);
        f(bound)
    }

    fn with_bound_of_rigid<R>(
        &self,
        env: &Env,
        v: &RigidRef,
        f: impl FnOnce(Type) -> R,
    ) -> R {
        let Some(_guard) = self.enter_bound(v.slot_addr()) else {
            let any = match super::rem::var_no_error(&Type::Rigid(v.clone())) {
                true => {
                    self.less(env, false, &Type::Any, &Type::Primitive(Typ::Error.into()))
                }
                false => Type::Any,
            };
            return f(any);
        };
        let bound = self.bound_of_rigid_active(env, v);
        f(bound)
    }

    /// What a declared variable is known to be: its bounds, anything with
    /// none.
    pub(super) fn bound_of(&self, env: &Env, v: &TVar) -> Type {
        self.with_bound_of(env, v, |b| b)
    }

    pub(super) fn bound_of_rigid(&self, env: &Env, v: &RigidRef) -> Type {
        self.with_bound_of_rigid(env, v, |b| b)
    }

    /// The values in both `a` and `b`; where `b` is a `test`, the values
    /// of `a` that pass it, which is more where the test cannot tell.
    pub(in crate::typ::bounds) fn both(
        &self,
        env: &Env,
        test: bool,
        a: &Type,
        b: &Type,
    ) -> Type {
        self.paired(env, Walk::Both(test), a, b, || {
            ensure_sufficient(|| self.both_in(env, test, a, b))
        })
    }

    /// Whether `t` reaches a type whose runtime test ignores its parameters or
    /// mutability (`ByRef`, `Fn`, or a Rust-backed parameterized `Abstract`).
    fn has_untestable_form(&self, env: &Env, t: &Type) -> bool {
        fn go(
            s: &Solving,
            env: &Env,
            t: &Type,
            seen_refs: &mut TypeSeen,
            seen_nodes: &mut AHashMap<NodeKey, Type>,
            seen_tvars: &mut SmallVec<[usize; 4]>,
        ) -> bool {
            let t = shallow(t);
            if matches!(t, Type::Ref(_)) {
                if !seen_refs.insert(t.clone()) {
                    return false;
                }
                let exp = s.expand(env, &t);
                return go(s, env, &exp, seen_refs, seen_nodes, seen_tvars);
            }
            if let Some(key) = t.part_key()
                && seen_nodes.insert(key, t.clone()).is_some()
            {
                return false;
            }
            ensure_sufficient(|| match &t {
                Type::ByRef(..) | Type::Fn(_) => true,
                Type::Abstract { id, params } => {
                    !params.is_empty() && env.abstract_reps.get(id).is_none()
                }
                Type::Rigid(v) => {
                    if seen_tvars.contains(&v.slot_addr()) {
                        return false;
                    }
                    seen_tvars.push(v.slot_addr());
                    let bounds: SmallVec<[Type; 2]> = v
                        .bounds()
                        .iter()
                        .filter(|b| !matches!(b, Type::Bound(_)) && !b.is_trait_ref(env))
                        .cloned()
                        .collect();
                    let leaked = bounds.is_empty()
                        || bounds
                            .iter()
                            .any(|b| go(s, env, b, seen_refs, seen_nodes, seen_tvars));
                    seen_tvars.pop();
                    leaked
                }
                Type::TVar(v) => {
                    if seen_tvars.contains(&v.cell_addr()) {
                        return false;
                    }
                    seen_tvars.push(v.cell_addr());
                    let bounds: SmallVec<[Type; 2]> = v
                        .cell_above()
                        .into_iter()
                        .filter(|b| !matches!(b, Type::Bound(_)) && !b.is_trait_ref(env))
                        .collect();
                    let leaked = bounds.is_empty()
                        || bounds
                            .iter()
                            .any(|b| go(s, env, b, seen_refs, seen_nodes, seen_tvars));
                    seen_tvars.pop();
                    leaked
                }
                Type::Set(ms) | Type::Tuple(ms) | Type::Variant(_, ms, _) => {
                    ms.iter().any(|m| go(s, env, m, seen_refs, seen_nodes, seen_tvars))
                }
                Type::Array(e) | Type::List(e) | Type::Error(e) => {
                    go(s, env, e, seen_refs, seen_nodes, seen_tvars)
                }
                Type::Map(m) => {
                    go(s, env, &m.key, seen_refs, seen_nodes, seen_tvars)
                        || go(s, env, &m.value, seen_refs, seen_nodes, seen_tvars)
                }
                Type::Struct(fs) => fs
                    .iter()
                    .any(|(_, t, _)| go(s, env, t, seen_refs, seen_nodes, seen_tvars)),
                Type::App(c, x) => match Type::app_filled(c, x) {
                    Some(filled) => {
                        go(s, env, &filled, seen_refs, seen_nodes, seen_tvars)
                    }
                    None => {
                        go(s, env, c, seen_refs, seen_nodes, seen_tvars)
                            || go(s, env, x, seen_refs, seen_nodes, seen_tvars)
                    }
                },
                _ => false,
            })
        }
        let mut seen_refs = TypeSeen::new();
        let mut seen_nodes: LPooled<AHashMap<NodeKey, Type>> = LPooled::take();
        let mut seen_tvars = SmallVec::new();
        go(self, env, t, &mut seen_refs, &mut seen_nodes, &mut seen_tvars)
    }

    /// Whether a value of `a` can pass runtime test `b` without belonging to
    /// `b`, through an untestable form (`ByRef`, `Fn`, or Rust-backed
    /// `Abstract`) where `b` does not hold `a`.
    pub(super) fn leaks_form(&self, env: &Env, a: &Type, b: &Type) -> bool {
        if !self.has_untestable_form(env, b) {
            return false;
        }
        fn go(
            s: &Solving,
            env: &Env,
            a: &Type,
            b: &Type,
            seen: &mut Vec<(Type, Type)>,
            seen_nodes: &mut AHashMap<(NodeKey, NodeKey), (Type, Type)>,
            seen_tvars: &mut SmallVec<[(usize, bool); 4]>,
        ) -> bool {
            let (sa, sb) = (shallow(a), shallow(b));
            if strictly_identical(&sa, &sb) {
                return false;
            }
            if matches!(sa, Type::Ref(_)) || matches!(sb, Type::Ref(_)) {
                if seen.iter().any(|(x, y)| {
                    strictly_identical(x, &sa) && strictly_identical(y, &sb)
                }) {
                    return false;
                }
                seen.push((sa.clone(), sb.clone()));
            } else if let (Some(ka), Some(kb)) = (sa.part_key(), sb.part_key())
                && seen_nodes.insert((ka, kb), (sa.clone(), sb.clone())).is_some()
            {
                return false;
            }
            let (a, b) = (s.expand(env, &sa), s.expand(env, &sb));
            ensure_sufficient(|| match (&a, &b) {
                _ if strictly_identical(&a, &b) => false,
                (Type::Bottom, _) | (_, Type::Any) => false,
                (Type::Any, _) => s.has_untestable_form(env, &b),
                (Type::Rigid(v), _) => {
                    let key = (v.slot_addr(), false);
                    if seen_tvars.contains(&key) {
                        return false;
                    }
                    seen_tvars.push(key);
                    let bounds: SmallVec<[Type; 2]> = v
                        .bounds()
                        .iter()
                        .filter(|t| !matches!(t, Type::Bound(_)) && !t.is_trait_ref(env))
                        .cloned()
                        .collect();
                    let leaked = match bounds.is_empty() {
                        true => s.has_untestable_form(env, &b),
                        false => bounds
                            .iter()
                            .any(|t| go(s, env, t, &b, seen, seen_nodes, seen_tvars)),
                    };
                    seen_tvars.pop();
                    leaked
                }
                (_, Type::Rigid(v)) => {
                    let key = (v.slot_addr(), true);
                    if seen_tvars.contains(&key) {
                        return false;
                    }
                    seen_tvars.push(key);
                    let bounds: SmallVec<[Type; 2]> = v
                        .bounds()
                        .iter()
                        .filter(|t| !matches!(t, Type::Bound(_)) && !t.is_trait_ref(env))
                        .cloned()
                        .collect();
                    let leaked = !bounds.is_empty()
                        && bounds
                            .iter()
                            .any(|t| go(s, env, &a, t, seen, seen_nodes, seen_tvars));
                    seen_tvars.pop();
                    leaked
                }
                (Type::TVar(v), _) => {
                    let key = (v.cell_addr(), false);
                    if seen_tvars.contains(&key) {
                        return false;
                    }
                    seen_tvars.push(key);
                    let bounds: SmallVec<[Type; 2]> = v
                        .cell_above()
                        .into_iter()
                        .filter(|t| !matches!(t, Type::Bound(_)) && !t.is_trait_ref(env))
                        .collect();
                    let leaked = match bounds.is_empty() {
                        true => s.has_untestable_form(env, &b),
                        false => bounds
                            .iter()
                            .any(|t| go(s, env, t, &b, seen, seen_nodes, seen_tvars)),
                    };
                    seen_tvars.pop();
                    leaked
                }
                (_, Type::TVar(v)) => {
                    let key = (v.cell_addr(), true);
                    if seen_tvars.contains(&key) {
                        return false;
                    }
                    seen_tvars.push(key);
                    let bounds: SmallVec<[Type; 2]> = v
                        .cell_above()
                        .into_iter()
                        .filter(|t| !matches!(t, Type::Bound(_)) && !t.is_trait_ref(env))
                        .collect();
                    let leaked = !bounds.is_empty()
                        && bounds
                            .iter()
                            .any(|t| go(s, env, &a, t, seen, seen_nodes, seen_tvars));
                    seen_tvars.pop();
                    leaked
                }
                (Type::Set(ms), _) => {
                    ms.iter().any(|m| go(s, env, m, &b, seen, seen_nodes, seen_tvars))
                }
                (_, Type::Set(ms)) => {
                    ms.iter().any(|m| go(s, env, &a, m, seen, seen_nodes, seen_tvars))
                        && !sub::holds(env, &b, &a).unwrap_or(false)
                }
                (Type::ByRef(..), Type::ByRef(..)) | (Type::Fn(_), Type::Fn(_)) => {
                    !sub::holds(env, &b, &a).unwrap_or(false)
                }
                (Type::Abstract { id: x, .. }, Type::Abstract { id: y, .. })
                    if x == y && env.abstract_reps.get(x).is_none() =>
                {
                    !sub::holds(env, &b, &a).unwrap_or(false)
                }
                (p, Type::Error(e)) if has(p, Typ::Error) => {
                    s.has_untestable_form(env, e)
                }
                (p, Type::Array(e)) if has(p, Typ::Array) => {
                    s.has_untestable_form(env, e)
                }
                (p, Type::Map(m)) if has(p, Typ::Map) => {
                    s.has_untestable_form(env, &m.key)
                        || s.has_untestable_form(env, &m.value)
                }
                (Type::Array(x), Type::Array(y))
                | (Type::List(x), Type::List(y))
                | (Type::Error(x), Type::Error(y)) => {
                    go(s, env, x, y, seen, seen_nodes, seen_tvars)
                }
                (Type::Map(x), Type::Map(y)) => {
                    go(s, env, &x.key, &y.key, seen, seen_nodes, seen_tvars)
                        || go(s, env, &x.value, &y.value, seen, seen_nodes, seen_tvars)
                }
                (Type::Tuple(xs), Type::Tuple(ys)) if xs.len() == ys.len() => {
                    xs.iter().zip(ys.iter()).all(|(x, y)| y.may_pass_test(env, x))
                        && xs
                            .iter()
                            .zip(ys.iter())
                            .any(|(x, y)| go(s, env, x, y, seen, seen_nodes, seen_tvars))
                }
                (Type::Variant(_, xs, _), Type::Variant(_, ys, _)) if alike(&a, &b) => {
                    xs.iter().zip(ys.iter()).all(|(x, y)| y.may_pass_test(env, x))
                        && xs
                            .iter()
                            .zip(ys.iter())
                            .any(|(x, y)| go(s, env, x, y, seen, seen_nodes, seen_tvars))
                }
                (Type::Struct(xs), Type::Struct(ys)) if alike(&a, &b) => {
                    xs.iter().zip(ys.iter()).all(|(x, y)| y.1.may_pass_test(env, &x.1))
                        && xs.iter().zip(ys.iter()).any(|(x, y)| {
                            go(s, env, &x.1, &y.1, seen, seen_nodes, seen_tvars)
                        })
                }
                (Type::App(_, x), Type::App(_, y)) => {
                    go(s, env, x, y, seen, seen_nodes, seen_tvars)
                }
                (Type::App(_, x), t) => {
                    Type::app_split(t, env).ok().flatten().is_some_and(|(_, elem)| {
                        go(s, env, x, &elem, seen, seen_nodes, seen_tvars)
                    })
                }
                (t, Type::App(_, y)) => {
                    Type::app_split(t, env).ok().flatten().is_some_and(|(_, elem)| {
                        go(s, env, &elem, y, seen, seen_nodes, seen_tvars)
                    })
                }
                _ => false,
            })
        }
        let mut seen: LPooled<Vec<(Type, Type)>> = LPooled::take();
        let mut seen_nodes: LPooled<AHashMap<(NodeKey, NodeKey), (Type, Type)>> =
            LPooled::take();
        let mut seen_tvars = SmallVec::new();
        go(self, env, a, b, &mut seen, &mut seen_nodes, &mut seen_tvars)
    }

    /// The walk `f` of `a` and `b`, once for a pair holding a typedef's
    /// name ([`Walks`]).
    fn paired(
        &self,
        env: &Env,
        walk: Walk,
        a: &Type,
        b: &Type,
        mut f: impl FnMut() -> Type,
    ) -> Type {
        struct WalkDepth<'a>(&'a std::cell::RefCell<Walks>);
        impl Drop for WalkDepth<'_> {
            fn drop(&mut self) {
                let mut w = self.0.borrow_mut();
                w.depth -= 1;
                if w.depth == 0 {
                    w.node_memo.clear();
                    w.node_keep.clear();
                }
            }
        }
        self.walks.borrow_mut().depth += 1;
        let _depth = WalkDepth(&self.walks);
        // names recur out of step, so a pair with one name is a pair
        let (sa, sb) = (shallow(a), shallow(b));
        if !((matches!(sa, Type::Ref(_)) || matches!(sb, Type::Ref(_)))
            && !strictly_identical(&sa, &sb))
        {
            let key_of = |t: &Type| match t {
                Type::Any => Some((0usize, 0usize)),
                _ => t.part_key(),
            };
            let key = key_of(&sa).zip(key_of(&sb)).map(|(ka, kb)| (walk, ka, kb));
            let can_memo = {
                let w = self.walks.borrow();
                let ok = w.open.is_empty() && w.bounds_of.is_empty();
                if ok
                    && let Some(k) = key
                    && let Some(hit) = w.node_memo.get(&k)
                {
                    return hit.clone();
                }
                ok
            };
            let out = f();
            if can_memo && let Some(k) = key {
                let mut w = self.walks.borrow_mut();
                if w.open.is_empty() && w.bounds_of.is_empty() {
                    w.node_keep.push((sa, sb));
                    w.node_memo.insert(k, out.clone());
                }
            }
            return out;
        }
        let (a, b) = (sa, sb);
        let same = |w: Walk, x: &Type, y: &Type| {
            w == walk && strictly_identical(x, &a) && strictly_identical(y, &b)
        };
        // every value the pair could give, by name
        let all = || match walk {
            Walk::Both(true) if !self.leaks_form(env, &a, &b) => b.clone(),
            Walk::Less(_) | Walk::Both(_) => a.clone(),
        };
        let before = {
            let mut walks = self.walks.borrow_mut();
            let whole = walks.whole[walk.kind()];
            if let Some(p) = walks.open.iter_mut().find(|p| same(p.0, &p.1, &p.2)) {
                p.3 = true;
                walks.rested += 1;
                drop(walks);
                return match whole {
                    false => Type::Bottom,
                    true => all(),
                };
            }
            if let Some(d) = walks.done.iter().find(|d| same(d.0, &d.1, &d.2)) {
                let (left, rests) = (d.3.clone(), d.4);
                walks.rested += rests as usize;
                return left;
            }
            walks.open.push((walk, a.clone(), b.clone(), false));
            walks.rested
        };
        let mut left = f();
        loop {
            let mut walks = self.walks.borrow_mut();
            let met = walks.open.pop().is_some_and(|p| p.3);
            let rests = walks.rested != before;
            let kind = walk.kind();
            walks.wrong[kind] |= met && !walks.whole[kind] && !nothing(&left);
            if !walks.open.is_empty() {
                drop(walks);
                let left = match rests && !nothing(&left) {
                    true => all(),
                    false => left,
                };
                self.walks.borrow_mut().done.push((
                    walk,
                    a.clone(),
                    b.clone(),
                    left.clone(),
                    rests,
                ));
                return left;
            }
            walks.done.clear();
            let wrong = std::mem::take(&mut walks.wrong);
            if wrong == [false; 2] {
                walks.whole = [false; 2];
                return left;
            }
            for (whole, wrong) in walks.whole.iter_mut().zip(wrong) {
                *whole |= wrong
            }
            walks.open.push((walk, a.clone(), b.clone(), false));
            drop(walks);
            left = f()
        }
    }

    fn both_any_test(&self, env: &Env, t: &Type) -> Type {
        fn go(
            s: &Solving,
            env: &Env,
            t: &Type,
            memo: &mut AHashMap<NodeKey, Type>,
            keep: &mut Vec<Type>,
        ) -> Type {
            let head = shallow(t);
            if matches!(head, Type::Ref(_)) {
                return s.paired(env, Walk::Both(true), &Type::Any, &head, || {
                    go(s, env, &s.expand(env, &head), memo, keep)
                });
            }
            let t = s.expand(env, &head);
            let addr = t.part_key();
            let can_memo = {
                let w = s.walks.borrow();
                w.open.is_empty() && w.bounds_of.is_empty()
            };
            if can_memo
                && let Some(a) = addr
                && let Some(cached) = memo.get(&a)
            {
                return cached.clone();
            }
            let out = ensure_sufficient(|| match &t {
                Type::ByRef(..) => {
                    Type::ByRef(Mutability::Shared, TypArc::new(Type::Any))
                }
                Type::Fn(_) => Type::Any,
                Type::Abstract { id, params }
                    if !params.is_empty() && !env.abstract_reps.contains_key(id) =>
                {
                    Type::Any
                }
                Type::Set(ms) => union_of(ms.iter().map(|m| go(s, env, m, memo, keep))),
                Type::Array(e) => Type::Array(TypArc::new(go(s, env, e, memo, keep))),
                Type::List(e) => Type::List(TypArc::new(go(s, env, e, memo, keep))),
                Type::Error(e) => match go(s, env, e, memo, keep) {
                    r if nothing(&r) => Type::Bottom,
                    r => Type::Error(TypArc::new(r)),
                },
                Type::Map(m) => Type::map(
                    go(s, env, &m.key, memo, keep),
                    go(s, env, &m.value, memo, keep),
                ),
                Type::Tuple(ys) => {
                    let ts: SmallVec<[Type; 4]> =
                        ys.iter().map(|y| go(s, env, y, memo, keep)).collect();
                    match ts.iter().any(nothing) {
                        true => Type::Bottom,
                        false => Type::Tuple(TypSlice::from_iter(ts)),
                    }
                }
                Type::Variant(name, ys, at) => {
                    let ts: SmallVec<[Type; 4]> =
                        ys.iter().map(|y| go(s, env, y, memo, keep)).collect();
                    match ts.iter().any(nothing) {
                        true => Type::Bottom,
                        false => {
                            Type::Variant(name.clone(), TypSlice::from_iter(ts), *at)
                        }
                    }
                }
                Type::Struct(ys) => {
                    let fs: SmallVec<[(ArcStr, Type, WrittenAt); 4]> = ys
                        .iter()
                        .map(|y| (y.0.clone(), go(s, env, &y.1, memo, keep), y.2))
                        .collect();
                    match fs.iter().any(|(_, t, _)| nothing(t)) {
                        true => Type::Bottom,
                        false => Type::Struct(TypSlice::from_iter(fs)),
                    }
                }
                Type::App(c, x) => match Type::app_filled(c, x) {
                    Some(filled) => go(s, env, &filled, memo, keep),
                    None => {
                        let nc = go(s, env, c, memo, keep);
                        let nx = go(s, env, x, memo, keep);
                        if nothing(&nc) || nothing(&nx) {
                            Type::Bottom
                        } else {
                            Type::App(TypArc::new(nc), TypArc::new(nx))
                        }
                    }
                },
                Type::Rigid(v) => s.with_bound_of_rigid(env, v, |bound| {
                    let r = s.both(env, true, &Type::Any, &bound);
                    let errors = Type::Primitive(Typ::Error.into());
                    match v.bounds().contains(&Type::Bound(Bound::NoError)) {
                        true => s.less(env, false, &r, &errors),
                        false => r,
                    }
                }),
                Type::TVar(v) => s.with_bound_of(env, v, |bound| {
                    let r = s.both(env, true, &Type::Any, &bound);
                    let errors = Type::Primitive(Typ::Error.into());
                    match v.cell_above().contains(&Type::Bound(Bound::NoError)) {
                        true => s.less(env, false, &r, &errors),
                        false => r,
                    }
                }),
                _ => t.clone(),
            });
            if can_memo && let Some(a) = addr {
                keep.push(t);
                memo.insert(a, out.clone());
            }
            out
        }
        let mut memo: LPooled<AHashMap<NodeKey, Type>> = LPooled::take();
        let mut keep: LPooled<Vec<Type>> = LPooled::take();
        go(self, env, t, &mut memo, &mut keep)
    }

    /// Narrow a decomposed constructor `ctor` (with `elem` at its hole)
    /// against an `App` argument `x`. Abstract constructors keep invariant
    /// parameter narrowing (with D50 `bottom_below` and Rust-backed tag
    /// tests), while covariant containers (`Array`/`List`/`Map`) narrow
    /// their element type with `both`.
    fn both_app(
        &self,
        env: &Env,
        test: bool,
        ctor: &Type,
        elem: &Type,
        x: &Type,
        app_first: bool,
        orig: &Type,
    ) -> Type {
        if let Type::Abstract { id, .. } = ctor {
            if test && env.abstract_reps.get(id).is_none() {
                return orig.clone();
            }
            let Some(Type::Abstract { params: ref app_ps, .. }) = ctor.fill_hole(x)
            else {
                return Type::Bottom;
            };
            let Some(Type::Abstract { params: ref t_ps, .. }) = ctor.fill_hole(elem)
            else {
                return Type::Bottom;
            };
            return match app_first {
                true => both_abstract_pair(env, test, id, app_ps, t_ps),
                false => both_abstract_pair(env, test, id, t_ps, app_ps),
            };
        }
        let e = match app_first {
            true => self.both(env, test, x, elem),
            false => self.both(env, test, elem, x),
        };
        ctor.fill_hole(&e).unwrap_or(Type::Bottom)
    }

    fn both_in(&self, env: &Env, test: bool, a: &Type, b: &Type) -> Type {
        let (a, b) = (self.expand(env, a), self.expand(env, b));
        let each = |xs: &[Type], ys: &[Type]| -> Option<TypSlice<Type>> {
            let ts: SmallVec<[Type; 4]> =
                xs.iter().zip(ys).map(|(x, y)| self.both(env, test, x, y)).collect();
            (!ts.iter().any(nothing)).then(|| TypSlice::from_iter(ts))
        };
        match (&a, &b) {
            _ if strictly_identical(&a, &b) => a,
            (t, Type::Any) => t.clone(),
            (Type::Any, t) if !test || !self.has_untestable_form(env, t) => t.clone(),
            (Type::Any, t) => self.both_any_test(env, t),
            // what passes a test holding a declared variable's whole bound
            // is the variable
            (Type::Rigid(v), t) => self.with_bound_of_rigid(env, v, |bound| {
                if test && nothing(&self.less(env, true, &bound, t)) {
                    return a.clone();
                }
                let r = self.both(env, test, &bound, t);
                let errors = Type::Primitive(Typ::Error.into());
                match v.bounds().contains(&Type::Bound(Bound::NoError)) {
                    true => self.less(env, false, &r, &errors),
                    false => r,
                }
            }),
            (t, Type::Rigid(v)) => self.with_bound_of_rigid(env, v, |bound| {
                let r = self.both(env, test, t, &bound);
                let errors = Type::Primitive(Typ::Error.into());
                match v.bounds().contains(&Type::Bound(Bound::NoError)) {
                    true => self.less(env, false, &r, &errors),
                    false => r,
                }
            }),
            (Type::TVar(v), t) => self.with_bound_of(env, v, |bound| {
                let r = self.both(env, test, &bound, t);
                // a variable that holds no error has none in common with
                // anything
                let errors = Type::Primitive(Typ::Error.into());
                match v.cell_above().contains(&Type::Bound(Bound::NoError)) {
                    true => self.less(env, false, &r, &errors),
                    false => r,
                }
            }),
            (t, Type::TVar(v)) => self.with_bound_of(env, v, |bound| {
                let r = self.both(env, test, t, &bound);
                let errors = Type::Primitive(Typ::Error.into());
                match v.cell_above().contains(&Type::Bound(Bound::NoError)) {
                    true => self.less(env, false, &r, &errors),
                    false => r,
                }
            }),
            (Type::Set(ms), t) => union_of(ms.iter().map(|m| self.both(env, test, m, t))),
            (t, Type::Set(ms)) => union_of(ms.iter().map(|m| self.both(env, test, t, m))),
            // a test tells a reference or a function from what is none,
            // and an abstract type made outside Graphix by its name: the
            // value keeps the type it had
            (Type::ByRef(m1, x), Type::ByRef(m2, y)) => match test {
                true => a,
                false => {
                    let m = match (m1, m2) {
                        (Mutability::Mut, _) | (_, Mutability::Mut) => Mutability::Mut,
                        (Mutability::Shared, Mutability::Shared) => Mutability::Shared,
                    };
                    Type::ByRef(m, TypArc::new(self.both(env, false, x, y)))
                }
            },
            (Type::Fn(_), Type::Fn(_)) => match test {
                true => a,
                false
                    if !a.has_unbound()
                        && !b.has_unbound()
                        && sub::holds(env, &a, &b).unwrap_or(false) =>
                {
                    b
                }
                false => a,
            },
            (Type::Abstract { id: x, .. }, Type::Abstract { id: y, .. })
                if test && x == y && env.abstract_reps.get(x).is_none() =>
            {
                a
            }
            (Type::Primitive(p), Type::Primitive(q)) if p.intersects(*q) => {
                Type::Primitive(*p & *q)
            }
            (Type::Error(_), p) if has(p, Typ::Error) => a,
            (p, Type::Error(e)) if has(p, Typ::Error) => match test {
                true => match self.both(env, true, &Type::Any, e) {
                    r if nothing(&r) => Type::Bottom,
                    r => Type::Error(TypArc::new(r)),
                },
                false => b,
            },
            (Type::Array(_), p) if has(p, Typ::Array) => a,
            (p, Type::Array(e)) if has(p, Typ::Array) => match test {
                true => Type::Array(TypArc::new(self.both(env, true, &Type::Any, e))),
                false => b,
            },
            (Type::Array(x), Type::Array(y)) => {
                Type::Array(TypArc::new(self.both(env, test, x, y)))
            }
            (Type::List(x), Type::List(y)) => {
                Type::List(TypArc::new(self.both(env, test, x, y)))
            }
            (Type::Map(_), p) if has(p, Typ::Map) => a,
            (p, Type::Map(m)) if has(p, Typ::Map) => match test {
                true => Type::map(
                    self.both(env, true, &Type::Any, &m.key),
                    self.both(env, true, &Type::Any, &m.value),
                ),
                false => b,
            },
            // an empty map is a value of any two map types
            (Type::Map(x), Type::Map(y)) => Type::map(
                self.both(env, test, &x.key, &y.key),
                self.both(env, test, &x.value, &y.value),
            ),
            (Type::Error(x), Type::Error(y)) => match self.both(env, test, x, y) {
                t if nothing(&t) => Type::Bottom,
                t => Type::Error(TypArc::new(t)),
            },
            (Type::Tuple(xs), Type::Tuple(ys)) if xs.len() == ys.len() => {
                each(xs, ys).map(Type::Tuple).unwrap_or(Type::Bottom)
            }
            (Type::Variant(name, xs, at), Type::Variant(..)) if alike(&a, &b) => {
                let Type::Variant(_, ys, _) = &b else { unreachable!() };
                each(xs, ys)
                    .map(|ts| Type::Variant(name.clone(), ts, *at))
                    .unwrap_or(Type::Bottom)
            }
            (Type::Struct(xs), Type::Struct(ys)) if alike(&a, &b) => {
                let fs: SmallVec<[(ArcStr, Type, WrittenAt); 4]> = xs
                    .iter()
                    .zip(ys.iter())
                    .map(|(x, y)| (x.0.clone(), self.both(env, test, &x.1, &y.1), x.2))
                    .collect();
                match fs.iter().any(|(_, t, _)| nothing(t)) {
                    true => Type::Bottom,
                    false => Type::Struct(TypSlice::from_iter(fs)),
                }
            }
            (
                Type::Abstract { id: x, params: ps },
                Type::Abstract { id: y, params: qs },
            ) if x == y => both_abstract_pair(env, test, x, ps, qs),
            (Type::App(c, x), Type::App(_, y)) => {
                Type::App(c.clone(), TypArc::new(self.both(env, test, x, y)))
            }
            (Type::App(c, x), t) => {
                if test
                    && let Type::Rigid(cv) = &**c
                    && !cv.bounds().iter().any(|b| {
                        matches!(b, Type::Ref(tr) if env
                            .trait_of_ref(tr)
                            .and_then(|id| env.trait_def(id))
                            .is_some_and(|td| td.sealed))
                    })
                {
                    return self.both(env, true, &Type::Any, t);
                }
                if let Type::Primitive(p) = t
                    && (p.contains(Typ::Array) || p.contains(Typ::Map))
                {
                    Type::Primitive(*p & (Typ::Array | Typ::Map))
                } else if test && let Type::Map(m) = t {
                    Type::map(
                        self.both(env, true, &Type::Any, &m.key),
                        self.both(env, true, x, &m.value),
                    )
                } else if let Ok(Some((ctor, elem))) = Type::app_split(t, env) {
                    self.both_app(env, test, &ctor, &elem, x, true, t)
                } else {
                    Type::Bottom
                }
            }
            (t, Type::App(_, x)) => {
                if let Type::Primitive(p) = t
                    && (p.contains(Typ::Array) || p.contains(Typ::Map))
                {
                    Type::Primitive(*p & (Typ::Array | Typ::Map))
                } else if let Ok(Some((ctor, elem))) = Type::app_split(t, env) {
                    self.both_app(env, test, &ctor, &elem, x, false, t)
                } else {
                    Type::Bottom
                }
            }
            _ => Type::Bottom,
        }
    }

    /// The values of `a` not in `b`; where `b` is a `test`, those that do
    /// not pass it.
    pub(in crate::typ::bounds) fn less(
        &self,
        env: &Env,
        test: bool,
        a: &Type,
        b: &Type,
    ) -> Type {
        self.paired(env, Walk::Less(test), a, b, || {
            ensure_sufficient(|| self.less_in(env, test, a, b))
        })
    }

    fn less_in(&self, env: &Env, test: bool, a: &Type, b: &Type) -> Type {
        let (a, b) = (self.expand(env, a), self.expand(env, b));
        // a product less a product: the products that differ from it in a
        // first component
        let product =
            |xs: &[Type], ys: &[Type], wrap: &dyn Fn(TypSlice<Type>) -> Type| {
                let mut out: SmallVec<[Type; 4]> = SmallVec::new();
                for i in 0..xs.len() {
                    let left = self.less(env, test, &xs[i], &ys[i]);
                    if !nothing(&left) {
                        let mut ts: SmallVec<[Type; 4]> = xs[..i]
                            .iter()
                            .zip(ys)
                            .map(|(x, y)| self.both(env, test, x, y))
                            .collect();
                        ts.push(left);
                        ts.extend(xs[i + 1..].iter().cloned());
                        if !ts.iter().any(nothing) {
                            out.push(wrap(TypSlice::from_iter(ts)))
                        }
                    }
                }
                union_of(out)
            };
        match (&a, &b) {
            _ if strictly_identical(&a, &b) => Type::Bottom,
            (_, Type::Any) | (Type::Bottom, _) => Type::Bottom,
            (Type::Rigid(v), _) => self.with_bound_of_rigid(env, v, |bound| {
                let no_error = v.bounds().contains(&Type::Bound(Bound::NoError));
                let errors = Type::Primitive(Typ::Error.into());
                let b_is_error = nothing(&self.less(env, false, &b, &errors));
                if (no_error && b_is_error) || nothing(&self.both(env, test, &bound, &b))
                {
                    return a.clone();
                }
                let rem = self.less(env, test, &bound, &b);
                let rem = match no_error {
                    true => self.less(env, false, &rem, &errors),
                    false => rem,
                };
                if nothing(&rem) {
                    Type::Bottom
                } else if strictly_identical(&rem, &bound) {
                    a.clone()
                } else {
                    rem
                }
            }),
            (Type::TVar(v), _) => self.with_bound_of(env, v, |bound| {
                let no_error = v.cell_above().contains(&Type::Bound(Bound::NoError));
                let errors = Type::Primitive(Typ::Error.into());
                let b_is_error = nothing(&self.less(env, false, &b, &errors));
                if (no_error && b_is_error) || nothing(&self.both(env, test, &bound, &b))
                {
                    return a.clone();
                }
                let rem = self.less(env, test, &bound, &b);
                let rem = match no_error {
                    true => self.less(env, false, &rem, &errors),
                    false => rem,
                };
                if nothing(&rem) { Type::Bottom } else { rem }
            }),
            (Type::Set(ms), _) => {
                union_of(ms.iter().map(|m| self.less(env, test, m, &b)))
            }
            (_, Type::Set(ms)) => {
                ms.iter().fold(a.clone(), |a, m| self.less(env, test, &a, m))
            }
            (Type::ByRef(..), Type::ByRef(..)) | (Type::Fn(_), Type::Fn(_)) if test => {
                Type::Bottom
            }
            (Type::Abstract { id: x, .. }, Type::Abstract { id: y, .. })
                if test && x == y && env.abstract_reps.get(x).is_none() =>
            {
                Type::Bottom
            }
            (Type::Primitive(p), Type::Primitive(q)) => match *p & !*q {
                left if left.is_empty() => Type::Bottom,
                left => Type::Primitive(left),
            },
            // CR claude for claude: [bug/low] There is no arm here for the primitive
            // `array` or `error` less an `Array<Any>` or `Error<Any>` (`both` above has
            // the pair in each direction), so the test takes nothing away. `select a {
            // Array<Any> as b => 1 }` over `a: array` is refused with "missing match
            // cases: nothing matches array", though the subtype relation holds the two
            // types equal and slice patterns over `array` are routed as over
            // `Array<Any>`; with a `_` arm after it the select is accepted, though that
            // arm is dead. Take the member out of the primitive set where the tested
            // element type leaves nothing of Any, and the same for `Typ::Map`, which no
            // program can write but `both` handles. probe:
            // design/review-2026-12-26/repro/x-rerun-2-select-array-any-not-exhaustive.gx
            // (x-rerun-2-04)
            (Type::Error(_), p) if has(p, Typ::Error) => Type::Bottom,
            (Type::Array(_), p) if has(p, Typ::Array) => Type::Bottom,
            (Type::Map(_), p) if has(p, Typ::Map) => Type::Bottom,
            // CR claude for claude: [bug/low] Where a test holds only some of the
            // elements the whole array is left, the empty one included, but the
            // run-time test for `Array<i64>` takes every `[]`, whatever its element
            // type. So `select x { Array<i64> as a => 0, Array<string> as [h, ..] => 1
            // }` over `[Array<i64>, Array<string>]` is refused with "nothing matches
            // []", and the `[]` arm it asks for never runs in either engine and is not
            // called dead. The same holds for lists and for an array inside a tuple.
            // `less` returns a `Type`, which can't say that only the empty array is
            // gone, so the change belongs in `less_rem` (rem.rs): after a run-time test
            // (`test` true) that leaves an array or list, leave it with length 0 taken
            // (`Rem::lengths` with its first bit set), for a `Rem::Plain` array or
            // list, for one that is a part of a plain product, and for a
            // `Rem::Lengths`. Probe:
            // design/review-2026-12-26/repro/t-narrow-b-empty-array-left-after-test.gx
            // (t-narrow-b-04)
            (Type::Array(x), Type::Array(y)) | (Type::List(x), Type::List(y))
                if nothing(&self.less(env, test, x, y)) =>
            {
                Type::Bottom
            }
            (Type::Map(x), Type::Map(y))
                if nothing(&self.expand(env, &x.key))
                    || nothing(&self.expand(env, &x.value))
                    || (nothing(&self.less(env, test, &x.key, &y.key))
                        && nothing(&self.less(env, test, &x.value, &y.value))) =>
            {
                Type::Bottom
            }
            (
                Type::Abstract { id: x, params: ps },
                Type::Abstract { id: y, params: qs },
            ) if test && x == y && same_params(env, x, ps, qs) == Some(true) => {
                Type::Bottom
            }
            // an error holds one value: what is left of it is an error
            // of what is left of that
            (Type::Error(x), Type::Error(y)) => match self.less(env, test, x, y) {
                left if nothing(&left) => Type::Bottom,
                left => Type::Error(TypArc::new(left)),
            },
            (Type::Tuple(xs), Type::Tuple(ys)) if xs.len() == ys.len() => {
                product(xs, ys, &Type::Tuple)
            }
            (Type::Variant(name, xs, at), Type::Variant(..)) if alike(&a, &b) => {
                let Type::Variant(_, ys, _) = &b else { unreachable!() };
                product(xs, ys, &|ts| Type::Variant(name.clone(), ts, *at))
            }
            (Type::Struct(fs), Type::Struct(gs)) if alike(&a, &b) => {
                let (xs, ys): (SmallVec<[Type; 4]>, SmallVec<[Type; 4]>) = fs
                    .iter()
                    .zip(gs.iter())
                    .map(|(x, y)| (x.1.clone(), y.1.clone()))
                    .unzip();
                product(&xs, &ys, &|ts| {
                    let fields = fs.iter().zip(ts.iter());
                    Type::Struct(TypSlice::from_iter(
                        fields.map(|(f, t)| (f.0.clone(), t.clone(), f.2)),
                    ))
                })
            }
            _ => a,
        }
    }
}

#[cfg(test)]
mod narrow_test {
    use super::*;
    use crate::typ::{
        cast::tests::{parsed, typed},
        tvar::{AtLevel, Level},
    };

    #[test]
    fn rev1230_01_self_and_mutually_recursive_union_bounds_terminate() {
        crate::typ::bounds::scoped(|| {
            let (env, _) = typed(&[], "null");
            let _at = AtLevel::enter(Level::TOP);
            let mut s = Solving::default();

            let v = TVar::empty_named(arcstr::literal!("v"));
            let tv = Type::TVar(v.clone());
            let i64_ty = parsed(&env, "i64");
            let str_ty = parsed(&env, "string");
            s.constrain(
                &env,
                &tv,
                &Type::Set(TypSlice::from_iter([i64_ty.clone(), tv.clone()])),
            )
            .unwrap();

            let b = s.both(&env, true, &tv, &str_ty);
            assert!(strictly_identical(&b, &str_ty), "expected string, got {b}");
            let l = s.less(&env, true, &tv, &i64_ty);
            assert!(!nothing(&l));

            // Mutually bounded variables: a <= [i64, b], b <= [string, a].
            let a = TVar::empty_named(arcstr::literal!("a"));
            let b_var = TVar::empty_named(arcstr::literal!("b"));
            let ta = Type::TVar(a.clone());
            let tb = Type::TVar(b_var.clone());
            s.constrain(
                &env,
                &ta,
                &Type::Set(TypSlice::from_iter([i64_ty.clone(), tb.clone()])),
            )
            .unwrap();
            s.constrain(
                &env,
                &tb,
                &Type::Set(TypSlice::from_iter([str_ty.clone(), ta.clone()])),
            )
            .unwrap();

            let m = s.both(&env, true, &ta, &str_ty);
            assert!(strictly_identical(&m, &str_ty), "expected string, got {m}");
            let lm = s.less(&env, true, &ta, &i64_ty);
            assert!(!nothing(&lm));
        });
    }
}
