use super::generalize::negative_cells;
use super::uses::{shaped, strippable};
use super::{
    Asked, CallRole, Cells, Comparison, HeldBack, Kept, Left, Pending, Polarity,
    ScopeMark, Solving, TypeSeen, Use, cells_of, collect_negative_open_in, copied, debug,
    decided, decided_in, deep, demanded, feeders, fixes, flowing, for_each_head_member,
    inflow_cells, is_predicate, known, made_by_type, map_cells, open, open_cells,
    outflow_cells, placed, quantified, reads_type,
    relate::{is_null_only, join_flows, stands_for, within_no_error},
    rep, shallow, singleton, solver_step, takes, traced_cells, union_of, unmet_use,
    use_at, use_count, use_outs, uses, with,
};
use crate::{
    SourcePosition, TypSlice,
    env::Env,
    expr::Told,
    stack::ensure_sufficient,
    typ::{
        Bound, CoreTrait, DefaultType, Mutability, Open, PinnedKeySet, PinnedNodeSet,
        RigidGroup, RigidId, RigidRef, TVar, Type, TypeDefId,
        setops::strictly_identical,
        tvar::{Level, Message, ShortName, printed_name, printed_rigid_name},
    },
};
use ahash::{AHashMap, AHashSet};
use anyhow::{Result, anyhow, bail};
use arcstr::ArcStr;
use compact_str::{CompactString, format_compact};
use netidx_value::Typ;
use poolshark::local::LPooled;
use smallvec::SmallVec;
use std::{fmt::Write, ops::ControlFlow};
use triomphe::Arc;

/// Whether any cell of `ins` is reached forward from a pending use other than
/// `key`: `fed` maps each reached open cell to the pending uses that reach it.
fn fed_by(
    fed: &AHashMap<usize, SmallVec<[(Pending, usize); 1]>>,
    key: (Pending, usize),
    ins: &[TVar],
) -> bool {
    !fed.is_empty()
        && ins.iter().any(|v| {
            v.is_open()
                && fed.get(&v.cell_addr()).is_some_and(|ks| ks.iter().any(|&k| k != key))
        })
}

/// Bitset of active stack indices (`>= 1`) in `Asking::cells`.
#[derive(Clone, Default)]
struct DepBits {
    lo: [u64; 2],
    hi: Option<Box<Vec<u64>>>,
}

impl DepBits {
    fn is_empty(&self) -> bool {
        self.lo[0] == 0
            && self.lo[1] == 0
            && self.hi.as_ref().is_none_or(|v| v.iter().all(|&w| w == 0))
    }

    fn insert(&mut self, bit: usize) {
        let word = bit / 64;
        let mask = 1u64 << (bit % 64);
        if word < 2 {
            self.lo[word] |= mask;
        } else {
            let hi = self.hi.get_or_insert_with(|| Box::new(Vec::new()));
            let wi = word - 2;
            if wi >= hi.len() {
                hi.resize(wi + 1, 0);
            }
            hi[wi] |= mask;
        }
    }

    fn contains(&self, bit: usize) -> bool {
        let word = bit / 64;
        let mask = 1u64 << (bit % 64);
        if word < 2 {
            (self.lo[word] & mask) != 0
        } else {
            self.hi
                .as_ref()
                .and_then(|v| v.get(word - 2))
                .is_some_and(|&w| (w & mask) != 0)
        }
    }

    fn remove(&mut self, bit: usize) -> bool {
        let word = bit / 64;
        let mask = 1u64 << (bit % 64);
        if word < 2 {
            let had = (self.lo[word] & mask) != 0;
            self.lo[word] &= !mask;
            had
        } else if let Some(w) = self.hi.as_deref_mut().and_then(|v| v.get_mut(word - 2)) {
            let had = (*w & mask) != 0;
            *w &= !mask;
            had
        } else {
            false
        }
    }

    fn union_with(&mut self, other: &DepBits) {
        self.lo[0] |= other.lo[0];
        self.lo[1] |= other.lo[1];
        if let Some(oh) = other.hi.as_deref()
            && !oh.is_empty()
        {
            let hi = self.hi.get_or_insert_with(|| Box::new(Vec::new()));
            if hi.len() < oh.len() {
                hi.resize(oh.len(), 0);
            }
            for (a, &b) in hi.iter_mut().zip(oh.iter()) {
                *a |= b;
            }
        }
    }
}

/// Cached result of an `explicit_only` [`Solving::upper_demand`] probe.
enum CachedAnswer {
    Some(Type),
    ClosedNone,
    /// `None` cached while active frames on `Asking::cells` were skipped;
    /// holds the exact set of currently-active ancestor stack indices (`>= 1`)
    /// this result depends on.
    CycleNone(DepBits),
}

/// One walk of [`Solving::upper_demand`].
#[derive(Default)]
struct Asking {
    /// Active cell addresses, outermost first.
    cells: SmallVec<[usize; 4]>,
    /// What each cell answered, by whether an argument beside it was asked too: a
    /// cell is asked once a walk, as the ways to one double at each call.
    answers: LPooled<AHashMap<(usize, bool), CachedAnswer>>,
    /// Active ancestor stack indices (`>= 1`) hit in the current frame's subtree.
    deps: DepBits,
    /// Keys currently cached as `CycleNone` in `answers`.
    cycle_nones: LPooled<Vec<(usize, bool)>>,
    /// Whether any open cell in `Solving::cells` currently has `Singleton`.
    any_open_singleton: Option<bool>,
    /// Per-walk memo of [`Solving::singleton_above`] results.
    singleton_above: LPooled<AHashMap<usize, bool>>,
}

impl Asking {
    fn position(&self, v: &TVar) -> Option<usize> {
        let addr = v.cell_addr();
        self.cells.iter().position(|&c| c == addr)
    }

    fn clear_singleton_cache(&mut self) {
        self.any_open_singleton = None;
        self.singleton_above.clear();
    }
}

fn unknown_operand() -> anyhow::Error {
    anyhow!("the type of the operand of ? or $ is not known here: annotate it")
}

/// Collect open cells inside `t` that sit behind a writable `&mut` handle (and,
/// when `include_fn` is `true`, behind a callable `Fn` handle) so fixing an
/// enclosing cell leaves those targets and parameters open for pending writes
/// and calls.
fn collect_handle_cells(
    env: &Env,
    t: &Type,
    include_fn: bool,
    out: &mut SmallVec<[TVar; 4]>,
) {
    fn go(
        env: &Env,
        t: &Type,
        include_fn: bool,
        out: &mut SmallVec<[TVar; 4]>,
        seen: &mut PinnedNodeSet,
        seen_refs: &mut TypeSeen,
        seen_abs: &mut SmallVec<[Type; 4]>,
    ) {
        if t.is_tvar_free() {
            return;
        }
        ensure_sufficient(|| match t {
            Type::TVar(v) if v.ground_now() => (),
            Type::TVar(v) => {
                if let Some(b) = v.binding()
                    && seen.insert_id(v.cell_addr())
                {
                    go(env, &b, include_fn, out, seen, seen_refs, seen_abs);
                }
            }
            Type::Settled(s) => {
                if seen.visit_node(t) {
                    go(env, &s.typ, include_fn, out, seen, seen_refs, seen_abs);
                }
            }
            Type::ByRef(Mutability::Mut, inner) => {
                if seen.visit_part(t) {
                    cells_of(inner, false, out);
                }
            }
            Type::Fn(_) if include_fn => {
                if seen.visit_part(t) {
                    cells_of(t, false, out);
                }
            }
            Type::Fn(_)
            | Type::Rigid(_)
            | Type::Scheme(_)
            | Type::Param(_)
            | Type::Local(_) => (),
            t if !seen.visit_part(t) => (),
            Type::Abstract { id, params } => {
                if seen_abs.len() < 16
                    && !seen_abs.iter().any(|s| strictly_identical(s, t))
                    && let Some(body) = rep(env, id, params)
                {
                    seen_abs.push(t.clone());
                    go(env, &body, include_fn, out, seen, seen_refs, seen_abs);
                    seen_abs.pop();
                }
            }
            Type::Ref(r) if !r.params.is_empty() && !t.is_trait_ref(env) => {
                if seen_refs.insert(t.clone())
                    && let Some((_, body)) = t.lookup_ref_probe(env)
                {
                    go(env, &body, include_fn, out, seen, seen_refs, seen_abs);
                }
            }
            Type::Ref(_) => (),
            Type::App(c, x) => match Type::app_filled(c, x) {
                Some(filled) => {
                    go(env, &filled, include_fn, out, seen, seen_refs, seen_abs)
                }
                None => {
                    go(env, c, include_fn, out, seen, seen_refs, seen_abs);
                    go(env, x, include_fn, out, seen, seen_refs, seen_abs);
                }
            },
            t => t.for_each_child(&mut |c| {
                go(env, c, include_fn, out, seen, seen_refs, seen_abs)
            }),
        })
    }
    if t.is_tvar_free() {
        return;
    }
    let mut seen = PinnedNodeSet::new();
    let mut seen_refs = TypeSeen::new();
    let mut seen_abs = SmallVec::new();
    go(env, t, include_fn, out, &mut seen, &mut seen_refs, &mut seen_abs);
}

/// Open cells that determine whether `?` (`raises`) or `$` strips errors or
/// null off `t`: head-level variables through unions, aliases, filled or
/// constructor-head applications, and (when raising) `Error` payloads, never
/// entering functions, references, or other containers.
fn strip_head_cells(env: &Env, t: &Type, raises: bool, out: &mut SmallVec<[TVar; 4]>) {
    fn go(
        env: &Env,
        t: &Type,
        raises: bool,
        out: &mut SmallVec<[TVar; 4]>,
        seen: &mut PinnedNodeSet,
        seen_refs: &mut TypeSeen,
    ) {
        if t.is_tvar_free() {
            return;
        }
        ensure_sufficient(|| match t {
            Type::TVar(v) if v.ground_now() => (),
            Type::TVar(v) => match v.binding() {
                Some(b) => {
                    if seen.insert_id(v.cell_addr()) {
                        go(env, &b, raises, out, seen, seen_refs);
                    }
                }
                None => {
                    if seen.insert_id(v.cell_addr()) {
                        out.push(v.clone());
                    }
                }
            },
            Type::Settled(s) => {
                if seen.visit_node(t) {
                    go(env, &s.typ, raises, out, seen, seen_refs);
                }
            }
            Type::Set(ms) => {
                if seen.visit_part(t) {
                    for m in ms.iter() {
                        go(env, m, raises, out, seen, seen_refs);
                    }
                }
            }
            Type::App(c, x) => {
                if seen.visit_part(t) {
                    match Type::app_filled(c, x) {
                        Some(filled) => go(env, &filled, raises, out, seen, seen_refs),
                        None => go(env, c, raises, out, seen, seen_refs),
                    }
                }
            }
            Type::Ref(_) if !t.is_trait_ref(env) => {
                if seen_refs.insert(t.clone())
                    && let Some((_, body)) = t.lookup_ref_probe(env)
                {
                    go(env, &body, raises, out, seen, seen_refs);
                }
            }
            Type::Error(e) if raises => {
                if seen.visit_part(t) {
                    go(env, e, raises, out, seen, seen_refs);
                }
            }
            _ => (),
        })
    }
    if t.is_tvar_free() {
        return;
    }
    let mut seen = PinnedNodeSet::new();
    let mut seen_refs = TypeSeen::new();
    go(env, t, raises, out, &mut seen, &mut seen_refs);
}

/// Open cells in strictly covariant data positions of `t` (expanding
/// transparent `Type::Ref`, filled `Type::App`, and visible `Type::Abstract`
/// reps; never entering `Fn` bodies or `&mut` referents so negative seeds
/// cannot feed back into their own handle cells).
pub(super) fn positive_open_cells(env: &Env, t: &Type, out: &mut SmallVec<[TVar; 4]>) {
    fn go(
        env: &Env,
        t: &Type,
        out: &mut SmallVec<[TVar; 4]>,
        seen: &mut PinnedNodeSet,
        seen_refs: &mut TypeSeen,
        seen_abs: &mut SmallVec<[Type; 4]>,
    ) {
        if t.is_tvar_free() {
            return;
        }
        ensure_sufficient(|| match t {
            Type::TVar(v) => match v.binding() {
                Some(b) => {
                    if seen.insert_id(v.cell_addr()) {
                        go(env, &b, out, seen, seen_refs, seen_abs);
                    }
                }
                None => {
                    if seen.insert_id(v.cell_addr()) {
                        out.push(v.clone());
                    }
                }
            },
            Type::Settled(s) => {
                if seen.visit_node(t) {
                    go(env, &s.typ, out, seen, seen_refs, seen_abs);
                }
            }
            Type::ByRef(Mutability::Mut, _)
            | Type::Fn(_)
            | Type::Rigid(_)
            | Type::Scheme(_)
            | Type::Param(_)
            | Type::Local(_) => (),
            t if !seen.visit_part(t) => (),
            Type::Abstract { id, params } => {
                if seen_abs.len() < 16
                    && !seen_abs.iter().any(|s| strictly_identical(s, t))
                    && let Some(body) = rep(env, id, params)
                {
                    seen_abs.push(t.clone());
                    go(env, &body, out, seen, seen_refs, seen_abs);
                    seen_abs.pop();
                }
            }
            Type::Ref(r) if !r.params.is_empty() && !t.is_trait_ref(env) => {
                if seen_refs.insert(t.clone())
                    && let Some((_, body)) = t.lookup_ref_probe(env)
                {
                    go(env, &body, out, seen, seen_refs, seen_abs);
                }
            }
            Type::Ref(_) => (),
            Type::App(c, x) => {
                if let Some(filled) = Type::app_filled(c, x) {
                    go(env, &filled, out, seen, seen_refs, seen_abs);
                }
            }
            t => t.for_each_child(&mut |c| go(env, c, out, seen, seen_refs, seen_abs)),
        })
    }
    if t.is_tvar_free() {
        return;
    }
    let mut seen = PinnedNodeSet::new();
    let mut seen_refs = TypeSeen::new();
    let mut seen_abs = SmallVec::new();
    go(env, t, out, &mut seen, &mut seen_refs, &mut seen_abs);
}

/// Open cells in negative (writable/contravariant) positions of `t` and of
/// every lower bound flowing into `t`'s open cells, expanding transparent
/// `Type::Ref`, filled `Type::App`, and visible `Type::Abstract` reps so
/// strictly covariant aliases do not create false negative seeds.
pub(super) fn negative_open_vars_in(
    env: &Env,
    t: &Type,
    out: &mut SmallVec<[TVar; 8]>,
    seen_cells: &mut AHashSet<usize>,
    seen_neg: &mut PinnedKeySet<bool>,
) {
    fn go(
        env: &Env,
        t: &Type,
        positive: bool,
        out: &mut SmallVec<[TVar; 8]>,
        seen_neg: &mut PinnedKeySet<bool>,
        seen_refs: &mut (TypeSeen, TypeSeen),
        seen_abs: &mut SmallVec<[(Type, bool); 4]>,
    ) {
        if t.is_tvar_free() || !seen_neg.visit_node(t, positive) {
            return;
        }
        ensure_sufficient(|| match t {
            Type::TVar(v) => match v.binding() {
                Some(b) => go(env, &b, positive, out, seen_neg, seen_refs, seen_abs),
                None if !positive => out.push(v.clone()),
                None => (),
            },
            Type::Settled(s) => {
                go(env, &s.typ, positive, out, seen_neg, seen_refs, seen_abs)
            }
            Type::Fn(f) => {
                for a in f.args.iter() {
                    go(env, &a.typ, !positive, out, seen_neg, seen_refs, seen_abs);
                    match a.kind.default() {
                        Some(DefaultType::Of(d)) => {
                            go(env, d, positive, out, seen_neg, seen_refs, seen_abs)
                        }
                        Some(DefaultType::Param) => {
                            go(env, &a.typ, positive, out, seen_neg, seen_refs, seen_abs)
                        }
                        None => (),
                    }
                }
                if let Some(v) = &f.vargs {
                    go(env, v, !positive, out, seen_neg, seen_refs, seen_abs);
                }
                go(env, &f.rtype, positive, out, seen_neg, seen_refs, seen_abs);
                go(env, &f.throws, positive, out, seen_neg, seen_refs, seen_abs);
            }
            Type::ByRef(Mutability::Mut, x) => {
                go(env, x, false, out, seen_neg, seen_refs, seen_abs);
                go(env, x, true, out, seen_neg, seen_refs, seen_abs);
            }
            Type::Abstract { id, params } => {
                if seen_abs.len() < 16
                    && !seen_abs
                        .iter()
                        .any(|(s, p)| *p == positive && strictly_identical(s, t))
                    && let Some(body) = rep(env, id, params)
                {
                    seen_abs.push((t.clone(), positive));
                    go(env, &body, positive, out, seen_neg, seen_refs, seen_abs);
                    seen_abs.pop();
                } else {
                    for p in params.iter() {
                        go(env, p, false, out, seen_neg, seen_refs, seen_abs);
                        go(env, p, true, out, seen_neg, seen_refs, seen_abs);
                    }
                }
            }
            Type::Ref(r) if !r.params.is_empty() && !t.is_trait_ref(env) => {
                let refs = if positive { &mut seen_refs.0 } else { &mut seen_refs.1 };
                if refs.insert(t.clone())
                    && let Some((_, body)) = t.lookup_ref_probe(env)
                {
                    go(env, &body, positive, out, seen_neg, seen_refs, seen_abs);
                }
            }
            Type::Ref(_) => (),
            Type::App(c, x) => match Type::app_filled(c, x) {
                Some(filled) => {
                    go(env, &filled, positive, out, seen_neg, seen_refs, seen_abs)
                }
                None => {
                    for p in [c, x] {
                        go(env, p, false, out, seen_neg, seen_refs, seen_abs);
                        go(env, p, true, out, seen_neg, seen_refs, seen_abs);
                    }
                }
            },
            t => t.for_each_child(&mut |c| {
                go(env, c, positive, out, seen_neg, seen_refs, seen_abs)
            }),
        })
    }
    if t.is_tvar_free() {
        return;
    }
    let mut seen_refs = (TypeSeen::new(), TypeSeen::new());
    let mut seen_abs = SmallVec::new();
    go(env, t, true, out, seen_neg, &mut seen_refs, &mut seen_abs);
    let mut work: SmallVec<[TVar; 4]> = open_cells(t).into_iter().collect();
    while let Some(c) = work.pop() {
        if !seen_cells.insert(c.cell_addr()) {
            continue;
        }
        for l in c.cell_lower().iter() {
            go(env, l, true, out, seen_neg, &mut seen_refs, &mut seen_abs);
        }
        inflow_cells(&c, true, false, &mut work);
    }
}

/// The declared variables of `t` that a predicate (`Ordered`, `Discernible`,
/// `Data`, or `Concrete`) reaches, unfolding abstract types that compare by
/// their representation (or whose parameters carry data).
pub(super) fn compared_vars(
    env: &Env,
    t: &Type,
    bound: Bound,
    follow_lowers: bool,
    out: &mut SmallVec<[RigidRef; 4]>,
) {
    fn go(
        env: &Env,
        t: &Type,
        bound: Bound,
        follow_lowers: bool,
        out: &mut SmallVec<[RigidRef; 4]>,
        seen: &mut SmallVec<[Type; 4]>,
        seen_addrs: &mut PinnedNodeSet,
    ) {
        ensure_sufficient(|| {
            let s = shallow(t);
            if !seen_addrs.visit_part(&s) {
                return;
            }
            match &s {
                Type::Rigid(v) => {
                    if !out.iter().any(|u| u.same_rigid(v)) {
                        out.push(v.clone())
                    }
                }
                Type::TVar(v) if follow_lowers => {
                    if seen_addrs.insert_id(v.cell_addr()) {
                        for l in v.cell_lower().iter() {
                            go(env, l, bound, follow_lowers, out, seen, seen_addrs)
                        }
                    }
                }
                Type::Scheme(sr) if follow_lowers => {
                    if seen_addrs.insert_id(sr.slot_addr()) {
                        for l in sr.lower().iter() {
                            go(env, l, bound, follow_lowers, out, seen, seen_addrs)
                        }
                    }
                }
                Type::ByRef(_, e) if bound == Bound::NoFun => {
                    go(env, e, bound, follow_lowers, out, seen, seen_addrs)
                }
                Type::TVar(_)
                | Type::Scheme(_)
                | Type::Param(_)
                | Type::Local(_)
                | Type::Fn(_)
                | Type::ByRef(..) => (),
                Type::App(c, x) => match Type::app_filled(c, x) {
                    Some(filled) => {
                        go(env, &filled, bound, follow_lowers, out, seen, seen_addrs)
                    }
                    None if matches!(bound, Bound::PackData | Bound::NoFun) => {
                        go(env, x, bound, follow_lowers, out, seen, seen_addrs)
                    }
                    None => (),
                },
                Type::Abstract { id, params } => match bound {
                    Bound::Ordered | Bound::Discernible => {
                        let kind = match bound {
                            Bound::Ordered => CoreTrait::Ord,
                            _ => CoreTrait::Eq,
                        };
                        if !env.implements_type(kind, *id, params)
                            && !seen.iter().any(|x| strictly_identical(x, &s))
                            && let Some(made) = env.abstract_reps.get(id)
                        {
                            seen.push(s.clone());
                            let rep = made.instantiate_with(params);
                            go(env, &rep, bound, follow_lowers, out, seen, seen_addrs);
                        }
                    }
                    Bound::Data | Bound::Concrete | Bound::NoFun => {
                        for p in params.iter() {
                            go(env, p, bound, follow_lowers, out, seen, seen_addrs);
                        }
                    }
                    Bound::PackData => {
                        if (env.written_as_representation_type(*id, params)
                            || env.read_as_representation_type(*id, params))
                            && !seen.iter().any(|x| strictly_identical(x, &s))
                            && let Some(made) = env.abstract_reps.get(id)
                        {
                            seen.push(s.clone());
                            let rep = made.instantiate_with(params);
                            go(env, &rep, bound, follow_lowers, out, seen, seen_addrs);
                        }
                    }
                    _ => (),
                },
                named @ Type::Ref(_) => {
                    if !seen.iter().any(|x| strictly_identical(x, named)) {
                        seen.push(named.clone());
                        if let Ok(body) = named.lookup_ref(env) {
                            go(env, &body, bound, follow_lowers, out, seen, seen_addrs)
                        }
                    }
                }
                t => {
                    let _ = t.try_for_each_child::<()>(&mut |c| {
                        go(env, c, bound, follow_lowers, out, seen, seen_addrs);
                        ControlFlow::Continue(())
                    });
                }
            }
        })
    }
    let mut seen = SmallVec::new();
    let mut seen_addrs = PinnedNodeSet::new();
    go(env, t, bound, follow_lowers, out, &mut seen, &mut seen_addrs);
}

/// Refuse a `Concrete` or `Function` cell decided as ⊥ where an operation
/// reads its type (`made` when a call's result is made of it).
pub(super) fn refuse_bottom_type_directed_with_role(
    v: &TVar,
    made: bool,
    role: Option<&CallRole>,
) -> Result<()> {
    for p in v.cell_above().iter() {
        match p {
            Type::Bound(Bound::Concrete) if made => {
                let name = printed_name(v);
                match role {
                    Some(CallRole::UserResult) => bail!(
                        "the type '{name} must be known here, an operation reads it to \
                         know what to make: annotate where its result goes (the binding \
                         taking this call's result or the function's return type)"
                    ),
                    _ => bail!(
                        "the type '{name} must be known here, an operation reads it to \
                         know what to make: annotate where its result goes"
                    ),
                }
            }
            Type::Bound(Bound::Concrete) => {
                let name = printed_name(v);
                match role {
                    Some(CallRole::Param(param)) => bail!(
                        "the type '{name} must be known here, a type-directed operation \
                         reads it: annotate it (parameter {param})"
                    ),
                    _ => bail!(
                        "the type '{name} must be known here, a type-directed operation \
                         reads it: annotate it"
                    ),
                }
            }
            Type::Bound(Bound::Function) => {
                let name = printed_name(v);
                match role {
                    Some(CallRole::Param(param)) => bail!(
                        "the type '{name} must be a function here, an operation reads \
                         its signature: annotate it (parameter {param})"
                    ),
                    _ => bail!(
                        "the type '{name} must be a function here, an operation reads \
                         its signature: annotate it"
                    ),
                }
            }
            _ => (),
        }
    }
    Ok(())
}

const INFINITE_TYPE_MSG: &str = "infinite type: a value here would hold a value of its \
    own type (a function passed or returning itself, a collection holding itself); \
    declare a named recursive type and annotate the binding";

fn infinite() -> anyhow::Error {
    anyhow!("{INFINITE_TYPE_MSG}")
}

/// Iterative Tarjan SCC over `0..n`, returning `(comp, members, ranges)` with
/// components ordered sinks-first (reverse topological order).
pub(super) fn tarjan_scc(
    n: usize,
    mut edge: impl FnMut(usize, usize) -> Option<usize>,
) -> (LPooled<Vec<usize>>, LPooled<Vec<usize>>, LPooled<Vec<(usize, usize)>>) {
    const NONE: usize = usize::MAX;
    let mut order: LPooled<Vec<usize>> = LPooled::take();
    order.resize(n, NONE);
    let mut low: LPooled<Vec<usize>> = LPooled::take();
    low.resize(n, 0);
    let mut comp: LPooled<Vec<usize>> = LPooled::take();
    comp.resize(n, NONE);
    let mut on: LPooled<Vec<bool>> = LPooled::take();
    on.resize(n, false);
    let mut stack: LPooled<Vec<usize>> = LPooled::take();
    let mut calls: LPooled<Vec<(usize, usize)>> = LPooled::take();
    let mut members: LPooled<Vec<usize>> = LPooled::take();
    let mut ranges: LPooled<Vec<(usize, usize)>> = LPooled::take();
    let mut next = 0;
    for s in 0..n {
        if order[s] != NONE {
            continue;
        }
        order[s] = next;
        low[s] = next;
        next += 1;
        stack.push(s);
        on[s] = true;
        calls.push((s, 0));
        while let Some(&(v, e)) = calls.last() {
            if let Some(w) = edge(v, e) {
                calls.last_mut().unwrap().1 += 1;
                if order[w] == NONE {
                    order[w] = next;
                    low[w] = next;
                    next += 1;
                    stack.push(w);
                    on[w] = true;
                    calls.push((w, 0))
                } else if on[w] {
                    low[v] = low[v].min(order[w])
                }
                continue;
            }
            calls.pop();
            if let Some(&(p, _)) = calls.last() {
                low[p] = low[p].min(low[v])
            }
            if low[v] == order[v] {
                let cid = ranges.len();
                let start = members.len();
                while let Some(w) = stack.pop() {
                    on[w] = false;
                    comp[w] = cid;
                    members.push(w);
                    if w == v {
                        break;
                    }
                }
                ranges.push((start, members.len()));
            }
        }
    }
    (comp, members, ranges)
}

pub(super) struct CellGraph {
    pub(super) index: LPooled<AHashMap<usize, usize>>,
    pub(super) nodes: LPooled<Vec<TVar>>,
    pub(super) work: LPooled<Vec<usize>>,
}

impl CellGraph {
    pub(super) fn new() -> Self {
        Self { index: LPooled::take(), nodes: LPooled::take(), work: LPooled::take() }
    }

    pub(super) fn add(&mut self, v: &TVar) -> usize {
        let n = self.nodes.len();
        match self.index.entry(v.cell_addr()) {
            std::collections::hash_map::Entry::Occupied(e) => *e.get(),
            std::collections::hash_map::Entry::Vacant(e) => {
                e.insert(n);
                self.nodes.push(v.clone());
                self.work.push(n);
                n
            }
        }
    }
}

/// The cells of `roots` are of finite types: nothing that flows into one
/// holds it inside a type, directly or through the cells that flow in. One
/// pass over the cells they reach: a cell holds itself inside a type where
/// a cycle through it passes inside a type, so where its strongly connected
/// component (by what flows into what) holds such an edge between two of
/// its own cells.
pub(super) fn finite_all<'a>(roots: impl IntoIterator<Item = &'a TVar>) -> Result<()> {
    let mut g = CellGraph::new();
    let roots: SmallVec<[usize; 8]> = roots.into_iter().map(|v| g.add(v)).collect();
    // each cell's edges: to what flows into it, `true` where inside a type
    let mut edges: LPooled<Vec<SmallVec<[(usize, bool); 4]>>> = LPooled::take();
    while let Some(i) = g.work.pop() {
        let u = g.nodes[i].clone();
        let mut out: SmallVec<[(usize, bool); 4]> = SmallVec::new();
        let fed = feeders(&u).into_iter().map(Type::TVar);
        for l in u.cell_lower().into_iter().chain(fed) {
            let _ = for_each_head_member(None, &l, &mut |m| {
                match m {
                    Type::TVar(w) => out.push((g.add(w), false)),
                    t => {
                        let mut cells = SmallVec::new();
                        cells_of(t, true, &mut cells);
                        out.extend(cells.iter().map(|c| (g.add(c), true)));
                    }
                }
                ControlFlow::Continue(())
            });
        }
        if edges.len() <= i {
            edges.resize_with(i + 1, SmallVec::new)
        }
        edges[i] = out;
    }
    edges.resize_with(g.nodes.len(), SmallVec::new);
    let (comp, _, ranges) =
        tarjan_scc(g.nodes.len(), |v, e| edges[v].get(e).map(|&(w, _)| w));
    let mut infinite_comp: LPooled<Vec<bool>> = LPooled::take();
    infinite_comp.resize(ranges.len(), false);
    for (i, out) in edges.iter().enumerate() {
        for &(j, inside) in out.iter() {
            if inside && comp[i] == comp[j] {
                infinite_comp[comp[i]] = true
            }
        }
    }
    match roots.iter().any(|&r| infinite_comp[comp[r]]) {
        true => Err(infinite()),
        false => Ok(()),
    }
}

/// Decide a cell a check left open as the check would have: by what flows
/// into it, else by what is asked of it, else as nothing; and judge its
/// predicates of what it takes. At an input's end, and where a build meets a
/// cell no check decided.
pub fn settle_left(env: &Env, v: &TVar) -> Result<()> {
    let mut s = Solving::default();
    s.fix(env, v)?;
    s.judge(env)
}

/// Hold a lookup's key to the comparison rule against the keys of the map
/// type `map`: one of the two types holds the other, or the lookup finds
/// nothing whatever the map holds. Judged when the check fixes the cells;
/// outside a check (an instance's bind) there is nothing to record.
pub fn lookup_key_compared(env: &Env, map: &Type, key: &Type) -> Result<()> {
    let keys = Type::empty_tvar();
    Type::map(keys.clone(), Type::empty_tvar()).check_contains(env, map)?;
    with(|s| s.compare(keys, key.clone(), false));
    Ok(())
}

/// The refusal of a comparison neither of whose operands holds the other.
pub(super) fn incomparable(a: &Type, b: &Type, ordered: bool) -> anyhow::Error {
    let _msg = Message::enter();
    match ordered {
        true => anyhow!(
            "cannot order {a} against {b}: neither type holds the other, so the answer \
             never depends on the values"
        ),
        false => anyhow!(
            "cannot compare {a} with {b}: neither type holds the other, so the two are \
             never equal"
        ),
    }
}

/// Whether `a` and `b` are constructors of different kinds, neither of
/// which holds the other whatever is under them (a reference and a
/// function, a number and an abstract type): a union, an open cell and a
/// primitive that holds a constructor's values are no kind.
pub(super) fn kinds_apart(env: &Env, a: &Type, b: &Type) -> Result<bool> {
    let kind = |t: &Type| {
        let t = match t {
            Type::Ref(_) if !t.is_trait_ref(env) => t.lookup_ref(env)?,
            t => t.clone(),
        };
        Ok::<_, anyhow::Error>(match &t {
            Type::Primitive(p)
                if !p.is_empty()
                    && !p.intersects(
                        Typ::Array | Typ::Map | Typ::Error | Typ::Abstract,
                    ) =>
            {
                Some(0)
            }
            Type::Array(_) => Some(1),
            Type::List(_) => Some(2),
            Type::Map(_) => Some(3),
            Type::Tuple(_) => Some(4),
            Type::Struct(_) => Some(5),
            Type::Variant(..) => Some(6),
            Type::Fn(_) => Some(7),
            Type::ByRef(..) => Some(8),
            Type::Error(_) => Some(9),
            Type::Abstract { .. } => Some(10),
            _ => None,
        })
    };
    Ok(match (kind(a)?, kind(b)?) {
        (Some(0), Some(0)) => false,
        (Some(x), Some(y)) => x != y,
        _ => false,
    })
}

/// Whether `t` is one type: a single primitive, or one constructor (an
/// array, a tuple, a function); a union or an open cell is not.
pub(super) fn one_type(env: &Env, t: &Type) -> Result<bool> {
    fn single(
        env: &Env,
        t: &Type,
        only: &mut Option<Type>,
        seen_refs: &mut TypeSeen,
    ) -> Result<bool> {
        ensure_sufficient(|| {
            let s = shallow(t);
            if matches!(s, Type::Ref(_)) && !seen_refs.insert(s.clone()) {
                return Ok(true);
            }
            match stands_for(env, &s)? {
                Type::Bottom => Ok(true),
                Type::Set(ref ms) => {
                    for m in ms.iter() {
                        if !single(env, m, only, seen_refs)? {
                            return Ok(false);
                        }
                    }
                    Ok(true)
                }
                Type::Primitive(p) => {
                    if p.is_empty() {
                        return Ok(true);
                    }
                    if p.exactly_one().is_none() {
                        return Ok(false);
                    }
                    let t = Type::Primitive(p);
                    match only {
                        None => {
                            *only = Some(t);
                            Ok(true)
                        }
                        Some(prev) => Ok(strictly_identical(prev, &t)),
                    }
                }
                Type::TVar(_) | Type::Rigid(_) | Type::Scheme(_) | Type::Any => Ok(false),
                other => match only {
                    None => {
                        *only = Some(other);
                        Ok(true)
                    }
                    Some(prev) => Ok(strictly_identical(prev, &other)),
                },
            }
        })
    }
    let mut only = None;
    let mut seen_refs = TypeSeen::new();
    single(env, t, &mut only, &mut seen_refs)
}

/// Expand `l` into its top-level union members for a `Singleton` cell when
/// `l` is a union, filled type application, or non-trait typedef exposing
/// `Bottom`, `Settled`, or a non-quantified `TVar` (open or bound).
/// Returns `true` when `l` was expanded into `out`; otherwise leaves `out`
/// untouched and returns `false`.
fn unfold_singleton_lower(env: &Env, l: &Type, out: &mut SmallVec<[Type; 4]>) -> bool {
    fn has_collapsible(env: &Env, t: &Type, seen_refs: &mut TypeSeen) -> bool {
        ensure_sufficient(|| match t {
            Type::Bottom | Type::Settled(_) => true,
            Type::TVar(u) => !quantified(u),
            Type::Set(ms) => ms.iter().any(|m| has_collapsible(env, m, seen_refs)),
            Type::App(c, x) => Type::app_filled(c, x)
                .is_some_and(|filled| has_collapsible(env, &filled, seen_refs)),
            Type::Ref(_) if !t.is_trait_ref(env) => {
                seen_refs.insert(t.clone())
                    && t.lookup_ref_probe(env)
                        .is_some_and(|(_, body)| has_collapsible(env, &body, seen_refs))
            }
            _ => false,
        })
    }
    fn collect(
        env: &Env,
        t: &Type,
        seen_refs: &mut TypeSeen,
        out: &mut SmallVec<[Type; 4]>,
    ) {
        ensure_sufficient(|| {
            let s = shallow(t);
            match &s {
                Type::Set(ms) => {
                    for m in ms.iter() {
                        collect(env, m, seen_refs, out);
                    }
                }
                Type::App(c, x) => match Type::app_filled(c, x) {
                    Some(filled) => collect(env, &filled, seen_refs, out),
                    None => out.push(s),
                },
                Type::Ref(_) if !s.is_trait_ref(env) => {
                    if !seen_refs.insert(s.clone()) {
                        return;
                    }
                    match s.lookup_ref_probe(env) {
                        Some((_, body))
                            if matches!(
                                &body,
                                Type::Set(_)
                                    | Type::Ref(_)
                                    | Type::App(..)
                                    | Type::TVar(_)
                                    | Type::Settled(_)
                                    | Type::Bottom
                            ) =>
                        {
                            collect(env, &body, seen_refs, out)
                        }
                        _ => out.push(s),
                    }
                }
                _ => out.push(s),
            }
        })
    }
    let s = shallow(l);
    if matches!(s, Type::Set(_) | Type::Ref(_) | Type::App(..))
        && has_collapsible(env, &s, &mut TypeSeen::new())
    {
        collect(env, &s, &mut TypeSeen::new(), out);
        true
    } else {
        false
    }
}

/// Refuse `t`, which is more than one type, where `Singleton` asks for one.
pub(super) fn not_one(env: &Env, t: &Type) -> Result<()> {
    let shown = deep(t);
    match Type::Primitive(Typ::number()).contains(env, t)? {
        true => {
            bail!("cannot compute with {shown}: both operands must be one numeric type")
        }
        false => bail!("{shown} is more than one type, where `Singleton` asks for one"),
    }
}

/// `e`, refusing the value `a` that waited on the union `b`, told of the
/// cells of `fixed` that are members of `b` and would have taken `a` open:
/// what reached them first decided them.
fn decided_before(
    env: &Env,
    e: anyhow::Error,
    a: &Type,
    b: &Type,
    fixed: &[TVar],
) -> anyhow::Error {
    let ms: &[Type] = match b {
        Type::Set(ms) => ms,
        _ => &[],
    };
    let takers: SmallVec<[&TVar; 2]> = fixed
        .iter()
        .filter(|v| ms.iter().any(|m| matches!(m, Type::TVar(m) if m.same_cell(v))))
        .filter(|v| crate::typ::mismatch::cell_admits(v, env, a).unwrap_or(false))
        .collect();
    if takers.is_empty() {
        return e;
    }
    let _msg = Message::enter();
    let mut was: LPooled<String> = LPooled::take();
    for (i, v) in takers.iter().enumerate() {
        let t = v.binding().map(|t| deep(&t)).unwrap_or(Type::Bottom);
        let sep = match i {
            0 => "",
            _ if i + 1 == takers.len() => " and ",
            _ => ", ",
        };
        let _ = write!(was, "{sep}{v} as {t}");
    }
    let told = format_compact!(
        "{a} goes to no member of {b}: what reached the union before it decided \
         {was}, and a decided member takes no other type"
    );
    Told::over(e, &told)
}

/// When a `Data + TomlData` sink (`toml::write_str` / `toml::write_bytes`)
/// receives a rigid type variable `r`, verify either `r` has no TOML write
/// refusal and declares `Data` (so callers enforce TOML write-root rules) or
/// `r`'s own non-predicate bound already guarantees a valid TOML table root.
pub(super) fn check_toml_write_rigid(
    env: &Env,
    sealed: bool,
    sink_name: &ArcStr,
    t: &Type,
    r: &RigidRef,
) -> Result<()> {
    if let Some(why) = t.toml_write_refusal(env) {
        let named = match sink_name.starts_with('_') {
            true => format_compact!("TomlData"),
            false => format_compact!("'{sink_name}: TomlData"),
        };
        bail!("{named} refuses {t}: {why}")
    }
    let has_table_bound = r
        .bounds()
        .iter()
        .any(|c| !c.is_predicate() && !c.is_trait_ref(env) && !matches!(c, Type::Any));
    if !r.requires_data() && !has_table_bound {
        let _msg = Message::enter();
        let rname = printed_rigid_name(r);
        match sealed {
            true => bail!(
                "the implementation requires '{rname}: Data + TomlData, which the \
                 signature does not declare"
            ),
            false => bail!(
                "the body needs '{rname} within Data + TomlData, which the signature \
                 does not declare: write '{rname}: Data + TomlData"
            ),
        }
    }
    Ok(())
}

impl Solving {
    /// Fix every cell an input left open.
    pub fn finish(&mut self, env: &Env) -> Result<()> {
        self.fix_scope(env, 0, None, true, ScopeMark::default())?;
        // a cell only what the check decided holds (an empty literal's
        // element) is one it left open too
        loop {
            let mut held = SmallVec::new();
            for v in self.cells.iter() {
                if let Some(b) = v.binding() {
                    cells_of(&b, false, &mut held)
                }
            }
            held.retain(|v: &mut TVar| fixes(v, 0) && v.level() == Level::TOP);
            let before = self.cells.len();
            held.iter().for_each(|v| self.track(v));
            if self.cells.len() == before {
                break;
            }
            self.fix_scope(env, 0, None, true, ScopeMark::default())?
        }
        for v in self.cells.iter() {
            if v.is_owned()
                && let Some(Type::Set(ref ms)) = v.binding()
            {
                let n = join_flows(env, ms)?;
                if !matches!(&n, Type::Set(ns) if ns.len() == ms.len()) {
                    v.write_cell(|c| c.set_binding(Some(n)));
                }
            }
        }
        for id in 0..self.selects.len() {
            if self.selects[id].waiting.is_empty() {
                continue;
            }
            let polymorphic = self.selects[id].waiting.iter().any(|w| {
                if w.has_scheme() || w.has_rigid() {
                    return true;
                }
                let mut cs = SmallVec::new();
                cells_of(w, true, &mut cs);
                cs.iter().any(|c| quantified(c) || c.level().is_generic())
            });
            if !polymorphic {
                self.force_route_select(env, id)?;
            }
        }
        self.judge(env)?;
        self.dead_arms(env)
    }

    /// Route any waiting scrutinee on select `id` by fixing every open cell
    /// its arms look into, and refuse if anything still leaves the select
    /// unrouted when its definition closes.
    pub(super) fn force_route_select(&mut self, env: &Env, id: usize) -> Result<()> {
        let waiting = std::mem::take(&mut self.selects[id].waiting);
        for t in waiting {
            let self_fed = self.self_fed_cells(id, 0);
            loop {
                let cells = self.looked(env, id, &deep(&t));
                if cells.is_empty() {
                    break;
                }
                let independent: SmallVec<[TVar; 4]> = cells
                    .iter()
                    .filter(|v| !self_fed.contains(&v.cell_addr()))
                    .cloned()
                    .collect();
                let batch = if independent.is_empty() {
                    self.prebind_decided_parts(env, id, &t, &self_fed)?;
                    &cells[..]
                } else {
                    &independent[..]
                };
                let mut fixed = false;
                for v in batch {
                    if !quantified(v) && !v.level().is_generic() && v.is_open() {
                        self.fix(env, v)?;
                        fixed |= v.is_bound();
                    }
                }
                if !fixed {
                    break;
                }
            }
            let remaining = self.looked(env, id, &deep(&t));
            if !remaining.is_empty() {
                let made = self.selects[id].made.clone();
                return Err(placed(
                    &made,
                    anyhow!(
                        "the type of the select scrutinee is not known here: annotate it"
                    ),
                ));
            }
            self.select_route(env, id, &t)?;
        }
        if !self.selects[id].waiting.is_empty() {
            let made = self.selects[id].made.clone();
            return Err(placed(
                &made,
                anyhow!(
                    "the type of the select scrutinee is not known here: annotate it"
                ),
            ));
        }
        Ok(())
    }

    // XCR claude for claude: [bug/medium] A state that starts `null` and takes an
    // event's payload in an arm that matches it is refused: ``let mut x = null; select
    // (p, x) { (`Go(v), null) => { x <- v; 0 }, _ => 1 }`` says `type mismatch null
    // does not contain i64` and names no remedy, where an unannotated binding is the
    // union of what is written to it. By the trace the select fixes `x` before it
    // routes the arm that widens it; the line was not found. (rev1229-26)'s program
    // with `null` for its start value is the same. Older than 381c57248. probe:
    // design/review-2026-12-26/repro/rev1230-15-null-state-first-value-refused.gx
    // (rev1230-15)
    // 2026-12-29 gemini: Prioritized non-self-fed looked cells in select_waiting and
    // force_route_select and added Solving::prebind_decided_parts to prebind binders
    // from decided sibling positions before fixing self-fed state cells (skipping
    // open-position binders to prevent recursive growth). Pinned by
    // lang::types::rev1230_15_null_state_widened_by_select_arm_over_event.
    /// Fix the cells met since `mark` that are at `min` or deeper and that
    /// no scheme variable reaches; with `last`, every cell left. Stage 1
    /// drains unfed pending uses (`Flow`) and non-waiting cells to a fixed
    /// point; stage 2 (`last`) refuses unblocked ambiguous union choices and
    /// directed cycles of pending uses, then forces any remaining cells.
    pub(super) fn fix_scope(
        &mut self,
        env: &Env,
        min: u32,
        closes: Option<&Type>,
        last: bool,
        mark: ScopeMark,
    ) -> Result<()> {
        let prev_min = std::mem::replace(&mut self.fixing_min, min);
        let res = (|| {
            loop {
                loop {
                    let p = self.fix_pending(env, min, closes, mark, true)?;
                    let c = self.fix_cells(env, min, last, mark, false)?;
                    if !p && !c {
                        break;
                    }
                }
                if self.fix_pending(env, min, closes, mark, false)? {
                    continue;
                }
                if !last {
                    break;
                }
                if self.resolve_deriving_held(env, min, mark)? {
                    continue;
                }
                self.refuse_pending_cycle(env, min, mark)?;
                if !self.fix_cells(env, min, last, mark, true)? {
                    break;
                }
            }
            let strip_start = mark.strips.min(self.strips.len());
            if strip_start < self.strips.len() {
                let held = self.pending_held_back(min, mark);
                if let Some((_, _, _, _, made)) =
                    self.strips[strip_start..].iter().find(|(op, _, raised, _, _)| {
                        let mut ins = SmallVec::new();
                        strip_head_cells(env, op, raised.is_some(), &mut ins);
                        ins.iter().any(quantified)
                            || last && ins.iter().all(|v| self.fixable(&held, v, min))
                    })
                {
                    return Err(placed(made, unknown_operand()));
                }
            }
            Ok(())
        })();
        self.fixing_min = prev_min;
        res
    }

    /// The open cells an instance of the definition closing as `t` gives values
    /// to itself, by its arguments, by what those are used for and by the
    /// selects that wait for them. What reaches any other cell is in that
    /// cell's bounds.
    fn given_by_instances(
        &self,
        env: &Env,
        t: &Type,
        mark: ScopeMark,
    ) -> LPooled<AHashSet<usize>> {
        let mut given: LPooled<AHashSet<usize>> = LPooled::take();
        let mut passed_on: LPooled<AHashSet<usize>> = LPooled::take();
        let mut seen_cells: LPooled<AHashSet<usize>> = LPooled::take();
        let mut seen_neg = PinnedKeySet::new();
        let mut direct: SmallVec<[TVar; 8]> = SmallVec::new();
        negative_open_vars_in(env, t, &mut direct, &mut seen_cells, &mut seen_neg);
        let mut selects = self.selects_since(mark);
        selects.retain(|&id| self.select_pending(id));
        let held_start = mark.held.min(self.held.len());
        let mut held_idx: SmallVec<[usize; 4]> = (held_start..self.held.len()).collect();
        let met_target = |u: &Type,
                          direct: &mut SmallVec<[TVar; 8]>,
                          seen_cells: &mut AHashSet<usize>,
                          seen_neg: &mut PinnedKeySet<bool>| {
            direct.extend(open_cells(u));
            negative_open_vars_in(env, u, direct, seen_cells, seen_neg);
        };
        loop {
            while let Some(v) = direct.pop() {
                if !v.is_open() || !given.insert(v.cell_addr()) {
                    continue;
                }
                let mut flows: SmallVec<[TVar; 8]> = SmallVec::from_iter([v]);
                while let Some(v) = flows.pop() {
                    if !passed_on.insert(v.cell_addr()) {
                        continue;
                    }
                    for u in v.cell_upper().iter() {
                        let shown = |w: &TVar| {
                            let mut into = SmallVec::new();
                            inflow_cells(w, false, false, &mut into);
                            into.iter().any(|f| f.same_cell(&v))
                        };
                        match open(&shallow(u)) {
                            Some(w) if shown(w) => flows.push(w.clone()),
                            _ => {
                                met_target(u, &mut direct, &mut seen_cells, &mut seen_neg)
                            }
                        }
                    }
                    direct.extend(known(&v, |k| k.sinks.clone()));
                    for (u, _, _) in uses(&v).iter() {
                        u.each(&mut |t| {
                            met_target(t, &mut direct, &mut seen_cells, &mut seen_neg)
                        });
                        direct.extend(use_outs(u));
                    }
                }
            }
            selects.retain(|&id| {
                let s = &self.selects[id];
                let waits = s.scrutinees.iter().chain(s.waiting.iter()).any(|t| {
                    open_cells(t).iter().any(|v| passed_on.contains(&v.cell_addr()))
                });
                if waits {
                    direct.extend(self.select_cells(id));
                }
                !waits
            });
            held_idx.retain(|i| {
                let (a, b, _) = &self.held[*i];
                let waits =
                    open_cells(a).iter().any(|v| passed_on.contains(&v.cell_addr()));
                if waits {
                    met_target(b, &mut direct, &mut seen_cells, &mut seen_neg);
                }
                !waits
            });
            if direct.is_empty() {
                break given;
            }
        }
    }

    fn has_pending(&self, mark: ScopeMark) -> bool {
        let held_start = mark.held.min(self.held.len());
        let strip_start = mark.strips.min(self.strips.len());
        held_start < self.held.len()
            || strip_start < self.strips.len()
            || self.any_select_since(mark, |id| !self.selects[id].waiting.is_empty())
    }

    fn pending_held_back(&self, min: u32, mark: ScopeMark) -> HeldBack {
        let cells_start = mark.cells.min(self.cells.len());
        let held_start = mark.held.min(self.held.len());
        let strip_start = mark.strips.min(self.strips.len());
        let select_ids = self.selects_since(mark);
        let own = self.cells[cells_start..].iter().filter(|v| fixes(v, min)).cloned();
        let pending = self.held[held_start..].iter().flat_map(|(a, b, _)| [a, b]);
        let pending = pending
            .chain(select_ids.iter().flat_map(|&id| self.selects[id].waiting.iter()));
        let pending =
            pending.chain(self.strips[strip_start..].iter().map(|(operand, ..)| operand));
        let pending: SmallVec<[TVar; 4]> = pending.flat_map(open_cells).collect();
        self.held_back(own.chain(pending), min)
    }

    /// Reverse index from an open cell `c` to every open cell `u` (from
    /// `cells_mark` onward) whose lower bounds contain `c` (including inside
    /// constructors such as `List<c>`).
    pub(super) fn lower_into(
        &self,
        cells_mark: usize,
    ) -> LPooled<AHashMap<usize, SmallVec<[TVar; 2]>>> {
        let start = cells_mark.min(self.cells.len());
        let mut out: LPooled<AHashMap<usize, SmallVec<[TVar; 2]>>> = LPooled::take();
        for u in self.cells[start..].iter() {
            if !u.is_open() {
                continue;
            }
            for l in u.cell_lower().iter() {
                for c in open_cells(l) {
                    if !c.same_cell(u) {
                        let entry = out.entry(c.cell_addr()).or_default();
                        if !entry.iter().any(|w| w.same_cell(u)) {
                            entry.push(u.clone());
                        }
                    }
                }
            }
        }
        out
    }

    /// Reverse index from an open cell `c` to every open cell `u` (from
    /// `cells_mark` onward) whose lower bounds contain `c` in a strictly
    /// covariant data position (excluding `Fn` bodies and `&mut` referents so
    /// negative seeds do not feed back into their own handle cells).
    fn positive_lower_into(
        &self,
        env: &Env,
        cells_mark: usize,
    ) -> LPooled<AHashMap<usize, SmallVec<[TVar; 2]>>> {
        let start = cells_mark.min(self.cells.len());
        let mut out: LPooled<AHashMap<usize, SmallVec<[TVar; 2]>>> = LPooled::take();
        let mut cells: SmallVec<[TVar; 4]> = SmallVec::new();
        for u in self.cells[start..].iter() {
            if !u.is_open() {
                continue;
            }
            for l in u.cell_lower().iter() {
                cells.clear();
                positive_open_cells(env, l, &mut cells);
                for c in cells.drain(..) {
                    if !c.same_cell(u) {
                        let entry = out.entry(c.cell_addr()).or_default();
                        if !entry.iter().any(|w| w.same_cell(u)) {
                            entry.push(u.clone());
                        }
                    }
                }
            }
        }
        out
    }

    /// Reverse index from a collapsed `Use::With` output cell address to its
    /// open join cells so forward walks propagate pending status from `out`
    /// into the join cells fed by future struct arrivals.
    fn collapsed_with_cells(&self) -> LPooled<AHashMap<usize, SmallVec<[TVar; 4]>>> {
        let mut out: LPooled<AHashMap<usize, SmallVec<[TVar; 4]>>> = LPooled::take();
        for ((out_addr, _), shape) in self.with_shapes.iter() {
            for (_, record) in shape.joined.iter() {
                let entry = out.entry(*out_addr).or_default();
                for c in super::open_cells(record) {
                    if !entry.iter().any(|w| w.same_cell(&c)) {
                        entry.push(c);
                    }
                }
            }
        }
        out
    }

    // XCR claude for claude: [bug/medium] Selects that hold `&mut x` and `x` in one
    // scrutinee are newly refused (rev1228g-30): two that each write what the other
    // reads, or two over `([&mut n], n)`, say `type inference cycle`, and `x$` after
    // one over a parameter says `not known here`. ee2c0d2c3 checks and runs all three
    // rightly, and all pass once the state is annotated. It is 18 of 1,200 random
    // programs with several selects. An arm that looks at any other open cell keeps the
    // write edge, though that cell is only an array literal's element, or is decided by
    // an instance or by a select that waits on this one. Keep the edge only while the
    // other cell can still be decided inside this definition, and before refusing with
    // nothing else left to do, drop it as ee2c0d2c3 did. probe:
    // design/review-2026-12-26/repro/rev1229-27-cycle-two-writers.gx,
    // rev1229-27-cycle-slice.gx, rev1229-27-strip-after-param-select.gx (rev1229-27)
    // 2026-12-29 gemini: Pass can_decide into looked_unconditionally so speculative
    // select write edges only persist while the blocking cell can still be decided in
    // the current definition, and run a non-speculative fix_pending fallback pass in
    // fix_scope before breaking or refusing a cycle. Pinned by
    // rev1229_27_two_selects_over_slice_of_mut_ref,
    // rev1229_27_two_selects_mutually_reading_and_writing, and
    // rev1229_27_strip_after_param_select_reading_mut_state.
    // 2026-12-29 claude: The three probes pass and order no longer matters. `x$` after
    // a select that holds `&mut x` and not `x` is still refused, `not known here`, on
    // 381c57248 too. probe:
    // design/review-2026-12-26/repro/rev1229-27-strip-after-ref-only-select.gx
    // 2026-12-29 gemini: In bounds::select::route, bind untouched &mut pattern parts in
    // closing definitions via bind_untouched_select_parts and use
    // select_unbound_written in pending_reaches when given is Some (ignoring unused
    // synthetic Pat::Whole reach cells) so x$ after a ref-only select over a parameter
    // succeeds while instance-dependent writes remain refused. Pinned by
    // lang::types::rev1229_27_strip_after_ref_only_select and
    // rev1229_27_strip_after_ref_only_select_param_payload_refused alongside all 3
    // prior rev1229_27 pins.
    // 2026-12-29 gemini: Fixed walk_mut_select_parts in bounds::select::route so
    // select_unbound_written records negative open vars (including callbacks, all/rest
    // binders, and fallback shapes) for any binder that has not already received the
    // matched value in cell_lower; keeps
    // lang::cr_bounds_fix::strip_waits_for_slice_select_callback_write_inside_fn
    // refused.

    /// Directed forward reach from each pending use's output cells (and
    /// negative-position open cells flowing through its operand/scrutinee)
    /// since `mark`, through no cell of `given`.
    pub(super) fn pending_reaches(
        &self,
        env: &Env,
        mark: ScopeMark,
        given: Option<&AHashSet<usize>>,
        speculative_writes: bool,
        held_min: Option<(&HeldBack, u32)>,
    ) -> LPooled<AHashMap<usize, SmallVec<[(Pending, usize); 1]>>> {
        let lower_into = self.positive_lower_into(env, mark.cells);
        let collapsed_with = self.collapsed_with_cells();
        let mut fed: LPooled<AHashMap<usize, SmallVec<[(Pending, usize); 1]>>> =
            LPooled::take();
        let mut reach_from = |key: (Pending, usize), mut work: SmallVec<[TVar; 8]>| {
            let mut seen: LPooled<AHashSet<usize>> = LPooled::take();
            while let Some(v) = work.pop() {
                if !v.is_open()
                    || given.is_some_and(|g| g.contains(&v.cell_addr()))
                    || !seen.insert(v.cell_addr())
                {
                    continue;
                }
                fed.entry(v.cell_addr()).or_default().push(key);
                outflow_cells(&v, Some(&lower_into), false, &mut work);
                if let Some(joins) = collapsed_with.get(&v.cell_addr()) {
                    work.extend(joins.iter().cloned());
                }
                for (u, _, _) in uses(&v).iter() {
                    match u {
                        Use::Field { out, write: true, .. }
                        | Use::Index { out, write: true, .. } => {
                            let mut cs = SmallVec::new();
                            cells_of(out, false, &mut cs);
                            work.extend(cs);
                        }
                        Use::Field { out, .. }
                        | Use::Index { out, .. }
                        | Use::Element { out }
                        | Use::With { out, .. } => {
                            negative_cells(out, false, &mut work);
                        }
                        Use::Call { args, out, throws }
                        | Use::Method { args, out, throws, .. } => {
                            for (_, a) in args.iter() {
                                negative_cells(a, true, &mut work);
                            }
                            negative_cells(out, false, &mut work);
                            negative_cells(throws, false, &mut work);
                        }
                        Use::Write { value } => negative_cells(value, true, &mut work),
                        Use::Routed(_, of) => {
                            let mut cs = SmallVec::new();
                            of.cells(&mut cs);
                            work.extend(cs);
                        }
                        Use::Select(_) => (),
                    }
                }
            }
        };
        let held_start = mark.held.min(self.held.len());
        for i in held_start..self.held.len() {
            // CR claude for claude: [bug/low] A held choice's outputs are taken to be
            // the union's cells alone, but where the held value is an untyped lambda
            // the choice also decides the lambda's parameters. They are not counted
            // here or in `waiting_cells_with`, so a `$` or select over the parameter is
            // paid first with the parameter as nothing. `f(|q| q$ + 1, n, "s")` over
            // `k: [fn(x: 'a) -> i64, 'b], v: 'a, w: 'b` is refused, "fn(q: _) -> i64
            // goes to no member", though 'b is string and the function member takes the
            // lambda; annotating q, or a signature without the union, is accepted.
            // Start also from the open cells in negative positions of the held value,
            // and choose the member by the value's head so the choice does not wait for
            // the lambda's result. probe:
            // design/review-2026-12-26/repro/t-bounds-fix-held-lambda-param.sh
            // (t-bounds-fix-05)
            reach_from(
                (Pending::Held, i),
                open_cells(&self.held[i].1).into_iter().collect(),
            );
        }
        let select_ids = self.selects_since(mark);
        for &id in select_ids.iter() {
            if self.select_pending(id) {
                let mut starts: SmallVec<[TVar; 8]> =
                    self.select_cells(id).into_iter().collect();
                if !starts.is_empty() {
                    let s = &self.selects[id];
                    let mut written: SmallVec<[TVar; 8]> = SmallVec::new();
                    let mut looked: SmallVec<[TVar; 4]> = SmallVec::new();
                    if given.is_some() {
                        for t in s.scrutinees.iter().chain(s.waiting.iter()) {
                            self.select_unbound_written(env, id, t, &mut written);
                        }
                    } else {
                        let mut seen_cells: LPooled<AHashSet<usize>> = LPooled::take();
                        let mut seen_neg = PinnedKeySet::new();
                        for t in s.scrutinees.iter().chain(s.waiting.iter()) {
                            negative_open_vars_in(
                                env,
                                t,
                                &mut written,
                                &mut seen_cells,
                                &mut seen_neg,
                            );
                        }
                    }
                    if speculative_writes {
                        let can_decide = |c: &TVar| {
                            if quantified(c) || c.level().is_generic() {
                                return false;
                            }
                            if let Some((held, min)) = held_min
                                && !self.fixable(held, c, min)
                            {
                                return false;
                            }
                            true
                        };
                        for t in s.scrutinees.iter().chain(s.waiting.iter()) {
                            self.looked_unconditionally(
                                env,
                                id,
                                &deep(t),
                                &written,
                                &can_decide,
                                &mut looked,
                            );
                        }
                    } else {
                        for t in s.scrutinees.iter().chain(s.waiting.iter()) {
                            looked.extend(self.looked(env, id, &deep(t)));
                        }
                    }
                    written.retain(|v| !looked.iter().any(|c| c.same_cell(v)));
                    starts.extend(written);
                }
                reach_from((Pending::Select, id), starts);
            }
        }
        let strip_start = mark.strips.min(self.strips.len());
        for i in strip_start..self.strips.len() {
            let (operand, out, raised, _, _) = &self.strips[i];
            let mut starts: SmallVec<[TVar; 8]> = open_cells(out)
                .into_iter()
                .chain(raised.iter().flat_map(open_cells))
                .collect();
            let mut seen_cells: LPooled<AHashSet<usize>> = LPooled::take();
            let mut seen_neg = PinnedKeySet::new();
            negative_open_vars_in(
                env,
                operand,
                &mut starts,
                &mut seen_cells,
                &mut seen_neg,
            );
            reach_from((Pending::Strip, i), starts);
        }
        fed
    }

    /// At `last`, refuse any unblocked ambiguous union choice, or any actual
    /// directed cycle among pending `held`/`select`/`strip` uses.
    fn refuse_pending_cycle(&self, env: &Env, min: u32, mark: ScopeMark) -> Result<()> {
        if !self.has_pending(mark) {
            return Ok(());
        }
        let held = self.pending_held_back(min, mark);
        let fed = self.pending_reaches(env, mark, None, false, Some((&held, min)));
        let held_start = mark.held.min(self.held.len());
        for i in held_start..self.held.len() {
            let (a, b, scheme) = &self.held[i];
            if *scheme {
                continue;
            }
            let (avs, bvs) = (open_cells(a), open_cells(b));
            if !a.has_scheme()
                && !b.has_scheme()
                && avs.iter().chain(bvs.iter()).all(|v| self.fixable(&held, v, min))
                && !fed_by(&fed, (Pending::Held, i), &avs)
            {
                let _msg = Message::enter();
                bail!(
                    "{a} could go to more than one member of the union {b}, and nothing \
                     has decided which"
                );
            }
        }
        let strip_start = mark.strips.min(self.strips.len());
        let select_ids = self.selects_since(mark);
        let mut nodes: LPooled<Vec<(Pending, usize)>> = LPooled::take();
        let mut node_idx: LPooled<AHashMap<(Pending, usize), usize>> = LPooled::take();
        let mut add_node = |key: (Pending, usize)| {
            let idx = nodes.len();
            nodes.push(key);
            node_idx.insert(key, idx);
        };
        for i in held_start..self.held.len() {
            add_node((Pending::Held, i));
        }
        for &id in select_ids.iter() {
            if self.select_pending(id) {
                add_node((Pending::Select, id));
            }
        }
        for i in strip_start..self.strips.len() {
            add_node((Pending::Strip, i));
        }
        let mut edges: LPooled<Vec<SmallVec<[usize; 2]>>> = LPooled::take();
        edges.resize_with(nodes.len(), SmallVec::new);
        for (ui, &key) in nodes.iter().enumerate() {
            let ins: SmallVec<[TVar; 4]> = match key {
                (Pending::Held, i) => open_cells(&self.held[i].0),
                (Pending::Select, id) => {
                    let s = &self.selects[id];
                    let mut ins = SmallVec::new();
                    for t in s.scrutinees.iter().chain(s.waiting.iter()) {
                        strip_head_cells(env, t, false, &mut ins);
                        ins.extend(self.looked(env, id, &deep(t)));
                    }
                    ins
                }
                (Pending::Strip, i) => {
                    let (op, _, raised, _, _) = &self.strips[i];
                    let mut ins = SmallVec::new();
                    strip_head_cells(env, op, raised.is_some(), &mut ins);
                    ins
                }
            };
            let out = &mut edges[ui];
            for v in ins.iter().filter(|v| v.is_open()) {
                if let Some(feeders) = fed.get(&v.cell_addr()) {
                    for &feeder in feeders {
                        if feeder != key
                            && let Some(&fi) = node_idx.get(&feeder)
                            && !out.contains(&fi)
                        {
                            out.push(fi);
                        }
                    }
                }
            }
        }
        let (comp, _, ranges) = tarjan_scc(nodes.len(), |v, e| edges[v].get(e).copied());
        let in_cycle = |key: (Pending, usize)| {
            node_idx.get(&key).is_some_and(|&ui| {
                let (s, e) = ranges[comp[ui]];
                e - s >= 2
            })
        };
        let made_of = |&(kind, i): &(Pending, usize)| match kind {
            Pending::Held => None,
            Pending::Select => self.selects[i].made.as_ref(),
            Pending::Strip => self.strips[i].4.as_ref(),
        };
        let cycle_msg = |key: (Pending, usize)| {
            let (of, own) = (comp[node_idx[&key]], made_of(&key));
            let mut places: SmallVec<[SourcePosition; 4]> = nodes
                .iter()
                .enumerate()
                .filter(|(ui, _)| comp[*ui] == of)
                .filter_map(|(_, n)| made_of(n))
                .filter(|made| own.is_none_or(|own| own.0 == made.0))
                .map(|made| made.1)
                .collect();
            places.sort_by_key(|p| (p.line, p.column));
            places.dedup();
            let mut at = CompactString::new("");
            for (i, p) in places.iter().enumerate() {
                let sep = if i == 0 { " (" } else { ", " };
                let _ = write!(at, "{sep}{}:{}", p.line, p.column);
            }
            if !at.is_empty() {
                at.push(')')
            }
            anyhow!(
                "type inference cycle: each of these waits for the type of \
                 another{at}; annotate a binding one of them reads"
            )
        };
        for i in strip_start..self.strips.len() {
            let (operand, _, raised, _, made) = &self.strips[i];
            if operand.has_scheme() {
                continue;
            }
            let mut ins = SmallVec::new();
            strip_head_cells(env, operand, raised.is_some(), &mut ins);
            if ins.iter().all(|v| self.fixable(&held, v, min))
                && in_cycle((Pending::Strip, i))
            {
                return Err(placed(made, cycle_msg((Pending::Strip, i))));
            }
        }
        for &id in select_ids.iter() {
            let s = &self.selects[id];
            if !in_cycle((Pending::Select, id)) {
                continue;
            }
            for t in &s.waiting {
                if t.has_scheme() {
                    continue;
                }
                let ins = self.looked(env, id, &deep(t));
                if ins.iter().all(|v| self.fixable(&held, v, min)) {
                    return Err(placed(&s.made, cycle_msg((Pending::Select, id))));
                }
            }
        }
        for i in held_start..self.held.len() {
            let (a, b, scheme) = &self.held[i];
            if *scheme || a.has_scheme() || b.has_scheme() {
                continue;
            }
            let (avs, bvs) = (open_cells(a), open_cells(b));
            if avs.iter().chain(bvs.iter()).all(|v| self.fixable(&held, v, min))
                && in_cycle((Pending::Held, i))
            {
                return Err(cycle_msg((Pending::Held, i)));
            }
        }
        Ok(())
    }

    /// When deriving an instance for a call site whose external type is
    /// already decided (`self.deriving`), pick a valid witness member for an
    /// unblocked ambiguous union entry left in `self.held`, preferring one
    /// that imposes no new solver writes.
    fn resolve_deriving_held(
        &mut self,
        env: &Env,
        min: u32,
        mark: ScopeMark,
    ) -> Result<bool> {
        let held_start = mark.held.min(self.held.len());
        if !self.deriving || held_start >= self.held.len() {
            return Ok(false);
        }
        let held = self.pending_held_back(min, mark);
        let fed = self.pending_reaches(env, mark, None, true, Some((&held, min)));
        let Some(idx) = (held_start..self.held.len()).find_map(|i| {
            let (a, b, scheme) = &self.held[i];
            if *scheme || a.has_scheme() || b.has_scheme() {
                return None;
            }
            let (avs, bvs) = (open_cells(a), open_cells(b));
            (avs.iter().chain(bvs.iter()).all(|v| self.fixable(&held, v, min))
                && !fed_by(&fed, (Pending::Held, i), &avs))
            .then_some(i)
        }) else {
            return Ok(false);
        };
        let (a, b, _) = self.held.remove(idx);
        let (a_deep, b_deep) = (deep(&a), deep(&b));
        let mut members: SmallVec<[Type; 8]> = SmallVec::new();
        let mut open_members: SmallVec<[Type; 4]> = SmallVec::new();
        b_deep.union_members_with(env, &mut members, &mut |v| {
            open_members.push(Type::TVar(v.clone()));
        })?;
        members.extend(open_members);
        if !a_deep.has_free()
            && !a_deep.has_rigid()
            && members.iter().any(|m| self.probe_vacuous(env, &a_deep, m))
        {
            return Ok(true);
        }
        let n = self.held.len();
        for require_immediate in [true, false] {
            for m in &members {
                let ok = self.attempting(|s| {
                    s.constrain(env, &a_deep, m)?;
                    if require_immediate {
                        if s.held.len() != n {
                            bail!("still held");
                        }
                    } else if s.held[n..].iter().any(|(ha, hb, _)| {
                        strictly_identical(ha, &a_deep) && strictly_identical(hb, &b_deep)
                    }) {
                        bail!("unchanged held");
                    }
                    Ok(())
                });
                if ok {
                    return Ok(true);
                }
            }
        }
        self.held.insert(idx, (a, b, false));
        Ok(false)
    }

    /// Pay every pending use ready in directed dataflow (`!fed_by`) order.
    fn fix_pending(
        &mut self,
        env: &Env,
        min: u32,
        closes: Option<&Type>,
        mark: ScopeMark,
        speculative_writes: bool,
    ) -> Result<bool> {
        let mut any = false;
        let mut progress = true;
        while progress && self.has_pending(mark) {
            progress = false;
            let held = self.pending_held_back(min, mark);
            let fed = self.pending_reaches(
                env,
                mark,
                None,
                speculative_writes,
                Some((&held, min)),
            );
            let free = |key: (Pending, usize), ins: &[TVar]| !fed_by(&fed, key, ins);
            let held_start = mark.held.min(self.held.len());
            let held_len = self.held.len() - held_start;
            let mut ready_held: SmallVec<[bool; 8]> =
                SmallVec::from_elem(false, held_len);
            let mut any_ready_held = false;
            for offset in 0..held_len {
                let i = held_start + offset;
                let (a, b, scheme) = self.held[i].clone();
                if scheme || a.has_scheme() || b.has_scheme() {
                    continue;
                }
                let (avs, bvs) = (open_cells(&a), open_cells(&b));
                let ready =
                    avs.iter().chain(bvs.iter()).all(|v| self.fixable(&held, v, min));
                // CR claude for claude: [bug/medium] A held choice waits for what feeds
                // the value but not for what feeds the union's members, so a member
                // another pending choice or `$` still feeds is fixed too early or taken
                // as open. With `f = |v: ['a, 'b], p: 'a, q: 'b| -> 'a p` and `g = |v:
                // ['c, 'd], q: 'd| -> 'c never()`, `let r = f(1, m, "s"); m <- g(2.5,
                // "t"); r` is accepted (`f(1, 2.5, "s")` is refused) and the same two
                // statements swapped are refused; another signature flips the other
                // way, and annotating `m` with the type it is inferred to have turns an
                // accepted call into a refused one. Statement order must not change a
                // verdict. Ask that the members be unfed too, not counting other values
                // held at the same union, nor a use that itself waits on this choice:
                // `m <- 3; m <- null; let r = f(5, m, "s"); m <- r$` feeds 'a from the
                // choice's own result, checks today, and must not become a "type
                // inference cycle". probe:
                // design/review-2026-12-26/repro/t-bounds-fix-held-choice-order.sh Same
                // pass, other gaps: (x-typecheck-bounds-02), (t-bounds-relate-01).
                // (t-bounds-fix-04)
                if ready && free((Pending::Held, i), &avs) {
                    ready_held[offset] = true;
                    any_ready_held = true;
                } else if avs.iter().chain(bvs.iter()).any(quantified) {
                    self.held[i].2 = true;
                    let pair = Type::Tuple(TypSlice::from_iter([a.clone(), b.clone()]));
                    self.leave(&pair, |ls| {
                        let same = |l: &Left| match l {
                            Left::Held(p) => {
                                strictly_identical(&p.0, &a)
                                    && strictly_identical(&p.1, &b)
                            }
                            _ => false,
                        };
                        (!ls.iter().any(same))
                            .then(|| Left::Held(Arc::new((a.clone(), b.clone()))))
                    })
                }
            }
            if any_ready_held {
                let mut groups: LPooled<Vec<(Type, SmallVec<[Type; 2]>)>> =
                    LPooled::take();
                let prev = self.held.split_off(held_start);
                for (entry, is_ready) in prev.into_iter().zip(ready_held) {
                    if !is_ready {
                        self.held.push(entry);
                        continue;
                    }
                    let (a, b, _) = entry;
                    if let Some((_, values)) =
                        groups.iter_mut().find(|(gb, _)| strictly_identical(gb, &b))
                    {
                        values.push(a);
                    } else {
                        let mut values = SmallVec::new();
                        values.push(a);
                        groups.push((b, values));
                    }
                }
                // CR claude for claude: [bug/medium] The check's verdict depends on
                // statement order here. The groups are paid in the order they were
                // held, and paying one can send a type into the open member of the next
                // group's union; that member then counts as decided, is fixed to that
                // one type, and the next group's value is refused. With `id = |x: ['a,
                // Array<'a>]| x` and `two = |x: ['a, Array<'a>], y: ['a, Array<'a>]|
                // x`, `let t = two(v, [1.5]); v <- id([2]);` is accepted and the two
                // statements swapped are refused (`[i64, Array<i64>] does not contain
                // Array<f64>`); `two([2], [1.5])` passes and `two(id([2]), [1.5])` does
                // not. Readiness asks only whether another pending use feeds the
                // value's cells, never the union's. Either fix gives one verdict, but
                // not the same one: taking `decided_in` for every ready group before
                // the first is paid accepts both orders, as the direct call is; holding
                // a group back while another held entry reaches its union's open
                // members refuses both, as `v` annotated `[i64, Array<i64>]` is today,
                // and two entries that reach each other's unions would then wait for
                // ever. Pin both orders. probe:
                // design/review-2026-12-26/repro/x-typecheck-bounds-held-union-order.sh
                // Same pass, other gaps: (t-bounds-fix-04), (t-bounds-relate-01).
                // (x-typecheck-bounds-02)
                for (b, values) in groups.drain(..) {
                    let bvs = open_cells(&b);
                    let mut fixed: SmallVec<[TVar; 2]> = SmallVec::new();
                    for v in bvs.iter().filter(|v| decided_in(Some(env), v)) {
                        self.fix(env, v)?;
                        fixed.push(v.clone())
                    }
                    for a in values {
                        progress |= self.place_held(env, &a, &b, &fixed)?;
                    }
                }
            }
            let ready = |s: &Self, id: usize, t: &Type| {
                if t.has_scheme() {
                    return false;
                }
                let ins = s.looked(env, id, &deep(t));
                ins.iter().all(|v| s.fixable(&held, v, min))
                    && free((Pending::Select, id), &ins)
            };
            let awaited = |id: usize, v: &TVar| {
                !free((Pending::Select, id), std::slice::from_ref(v))
            };
            progress |= self.select_waiting(env, mark, &ready, &awaited)?;
            if closes.is_some()
                && self.bind_untouched_select_parts(env, mark, &|s, v| {
                    !s.fixable(&held, v, min)
                })?
            {
                self.quantify_paid(min, mark);
                progress = true;
                any = true;
                continue;
            }
            let strip_start = mark.strips.min(self.strips.len());
            if strip_start < self.strips.len() {
                enum StripAction {
                    Keep,
                    Ready,
                    Shaped(Type),
                }
                let strip_len = self.strips.len() - strip_start;
                let mut actions: LPooled<Vec<StripAction>> = LPooled::take();
                actions.reserve(strip_len);
                let mut any_strip_ready = false;
                let mut given = None;
                for i in strip_start..self.strips.len() {
                    let (operand, _, raised, _, made) = &self.strips[i];
                    if operand.has_scheme() {
                        actions.push(StripAction::Keep);
                        continue;
                    }
                    let mut ins = SmallVec::new();
                    strip_head_cells(env, operand, raised.is_some(), &mut ins);
                    let unfed = free((Pending::Strip, i), &ins);
                    if ins.iter().all(|v| self.fixable(&held, v, min)) && unfed {
                        actions.push(StripAction::Ready);
                        any_strip_ready = true;
                        continue;
                    }
                    let varies = ins.iter().any(quantified);
                    let shape = match closes {
                        Some(t) => {
                            let (given, fed) = given.get_or_insert_with(|| {
                                let given = self.given_by_instances(env, t, mark);
                                let fed = self.pending_reaches(
                                    env,
                                    mark,
                                    Some(&given),
                                    speculative_writes,
                                    Some((&held, min)),
                                );
                                (given, fed)
                            });
                            // a use that waits for what an instance gives is no
                            // wait: what it hands on stands for itself
                            if fed_by(fed, (Pending::Strip, i), &ins) {
                                actions.push(StripAction::Keep);
                                continue;
                            }
                            shaped(env, operand, raised.is_some(), given, min)?
                        }
                        None => None,
                    };
                    if let Some(shape) = shape {
                        actions.push(StripAction::Shaped(shape));
                        any_strip_ready = true;
                    } else if varies {
                        return Err(placed(made, unknown_operand()));
                    } else {
                        actions.push(StripAction::Keep);
                    }
                }
                if any_strip_ready {
                    let prev = self.strips.split_off(strip_start);
                    let mut work: LPooled<Vec<_>> = LPooled::take();
                    for (entry, action) in prev.into_iter().zip(actions.drain(..)) {
                        match action {
                            StripAction::Keep => self.strips.push(entry),
                            StripAction::Ready => work.push((entry, None)),
                            StripAction::Shaped(shape) => work.push((entry, Some(shape))),
                        }
                    }
                    for ((operand, out, raised, taken, made), shape) in work.drain(..) {
                        match shape {
                            Some(shape) => {
                                self.stripped(env, &shape, &out, &raised, &taken, min)
                                    .map_err(|e| placed(&made, e))?;
                            }
                            None => {
                                let raises = raised.is_some();
                                let mut ins = SmallVec::new();
                                strip_head_cells(env, &operand, raises, &mut ins);
                                ins.iter()
                                    .try_for_each(|v| self.fix_strip_head(env, v))?;
                                while !strippable(env, &deep(&operand), raises)? {
                                    let mut more = SmallVec::new();
                                    strip_head_cells(env, &operand, raises, &mut more);
                                    if more.is_empty() {
                                        break;
                                    }
                                    more.iter()
                                        .try_for_each(|v| self.fix_strip_head(env, v))?;
                                    if !more.iter().any(|v| v.is_bound()) {
                                        break;
                                    }
                                }
                                if !strippable(env, &deep(&operand), raises)? {
                                    let mut rem = SmallVec::new();
                                    strip_head_cells(env, &operand, raises, &mut rem);
                                    if operand.has_scheme() || rem.iter().any(quantified)
                                    {
                                        return Err(placed(&made, unknown_operand()));
                                    }
                                }
                                // CR claude for claude: [bug/medium] A `$` or `?` over
                                // a call's result is paid here, after later uses have
                                // bounded its result, and their clash is placed at the
                                // `$`. `let t = f(1)$; .. str::len(t)` is refused at
                                // the `f(1)$` with `string does not contain i64`, and
                                // the use that is wrong is never named. With the call's
                                // result annotated, or with no `$`, it is refused at
                                // the use, and a field read `t.b` is placed at the use
                                // too, because a `Use` carries its own site and an
                                // upper bound carries none. Record where an upper bound
                                // was asked and place or tell the refusal there. D57 in
                                // cr-discuss.md, not yet answered, asks the same
                                // question for selects and has this shape among its
                                // examples. probe:
                                // design/review-2026-12-26/repro/x-diagnostics-strip-misuse-site.sh
                                // (x-diagnostics-02)
                                self.stripped(
                                    env,
                                    &deep(&operand),
                                    &out,
                                    &raised,
                                    &taken,
                                    min,
                                )
                                .map_err(|e| placed(&made, e))?;
                            }
                        }
                        progress = true;
                    }
                }
            }
            if progress {
                self.quantify_paid(min, mark);
            }
            any |= progress;
        }
        Ok(any)
    }

    /// Open cells reachable from unmet uses, held unions, pending selects, or
    /// pending `?`/`$` strips starting from `mark`.
    pub(super) fn waiting_cells(&self, env: &Env, mark: ScopeMark) -> Cells {
        self.waiting_cells_with(env, mark, None, None)
    }

    /// [`Self::waiting_cells`]; `extra_seeds` seeds additional open cells that
    /// may receive further writes later in the block (such as `<-` targets or
    /// live negative-position cells). When `direct_out` is provided, it
    /// receives the cell addresses reachable through head-level flow alone
    /// (before interior constructor containment is added).
    fn waiting_cells_with(
        &self,
        env: &Env,
        mark: ScopeMark,
        extra_seeds: Option<&AHashSet<usize>>,
        direct_out: Option<&mut AHashSet<usize>>,
    ) -> Cells {
        // A `Singleton` cell bounded within `Primitive` that already has a
        // single primitive lower bound can take no other valid type, so
        // downstream pending uses cannot widen it.
        let is_primitive_bound = |u: &Type| {
            let mut cur = shallow(u);
            let mut seen: SmallVec<[TypeDefId; 4]> = SmallVec::new();
            loop {
                match cur {
                    Type::Primitive(_) => return true,
                    Type::Ref(_) => match cur.lookup_ref_probe(env) {
                        Some((key, next)) if !seen.contains(&key) => {
                            seen.push(key);
                            cur = shallow(&next);
                        }
                        _ => return false,
                    },
                    _ => return false,
                }
            }
        };
        let fixed_singleton = |v: &TVar| {
            singleton(v)
                && v.cell_above().iter().any(is_primitive_bound)
                && v.cell_lower()
                    .iter()
                    .any(|l| matches!(shallow(l), Type::Primitive(p) if p.len() == 1))
        };
        let cells_start = mark.cells.min(self.cells.len());
        let held_start = mark.held.min(self.held.len());
        let strip_start = mark.strips.min(self.strips.len());
        let select_ids = self.selects_since(mark);
        let mut waiting = Cells::new();
        for v in
            self.cells[cells_start..].iter().filter(|v| !v.is_bound() && !quantified(v))
        {
            for (u, _, _) in uses(v).iter().filter(|(_, met, _)| !met) {
                for o in use_outs(u).iter() {
                    self.reach_filtered(&Type::TVar(o.clone()), &mut waiting, |u| {
                        !fixed_singleton(u)
                    })
                }
            }
        }
        for (_, b, _) in self.held[held_start..].iter() {
            for v in open_cells(b) {
                self.reach_filtered(&Type::TVar(v), &mut waiting, |u| !fixed_singleton(u))
            }
        }
        for &id in select_ids.iter() {
            if self.select_pending(id) {
                let binders = self.select_cells(id);
                for v in &binders {
                    self.reach_filtered(&Type::TVar(v.clone()), &mut waiting, |u| {
                        !fixed_singleton(u)
                    })
                }
                if !binders.is_empty() {
                    let s = &self.selects[id];
                    let mut neg: SmallVec<[TVar; 8]> = SmallVec::new();
                    let mut seen_cells: LPooled<AHashSet<usize>> = LPooled::take();
                    let mut seen_neg = PinnedKeySet::new();
                    for t in s.scrutinees.iter().chain(s.waiting.iter()) {
                        negative_open_vars_in(
                            env,
                            t,
                            &mut neg,
                            &mut seen_cells,
                            &mut seen_neg,
                        );
                    }
                    for v in neg {
                        if !v.is_bound() && !quantified(&v) && !fixed_singleton(&v) {
                            waiting.insert(&v);
                        }
                    }
                }
            }
        }
        for (operand, out, raised, _, _) in self.strips[strip_start..].iter() {
            for v in open_cells(out).into_iter().chain(raised.iter().flat_map(open_cells))
            {
                self.reach_filtered(&Type::TVar(v), &mut waiting, |u| !fixed_singleton(u))
            }
            let mut neg: SmallVec<[TVar; 8]> = SmallVec::new();
            let mut seen_cells: LPooled<AHashSet<usize>> = LPooled::take();
            let mut seen_neg = PinnedKeySet::new();
            negative_open_vars_in(env, operand, &mut neg, &mut seen_cells, &mut seen_neg);
            for v in neg {
                if !v.is_bound() && !quantified(&v) && !fixed_singleton(&v) {
                    waiting.insert(&v);
                }
            }
        }
        if let Some(seeds) = extra_seeds
            && !seeds.is_empty()
        {
            for v in self.cells[cells_start..].iter().filter(|v| {
                !v.is_bound()
                    && !quantified(v)
                    && seeds.contains(&v.cell_addr())
                    && !fixed_singleton(v)
            }) {
                waiting.insert(v);
            }
        }
        if !waiting.is_empty() {
            let lower_into = self.lower_into(mark.cells);
            let collapsed_with = self.collapsed_with_cells();
            let mut direct: LPooled<Vec<TVar>> = LPooled::take();
            let mut interior: LPooled<Vec<TVar>> = LPooled::take();
            for v in waiting.iter() {
                direct.push(v.clone());
                interior.push(v.clone());
            }
            let mut next: SmallVec<[TVar; 8]> = SmallVec::new();
            // Direct head-level flow: new top-level values may arrive at `v`,
            // so its upper bounds, sinks, and uses may fire.
            while let Some(v) = direct.pop() {
                if !v.is_open() {
                    continue;
                }
                next.clear();
                outflow_cells(&v, None, true, &mut next);
                if let Some(joins) = collapsed_with.get(&v.cell_addr()) {
                    next.extend(joins.iter().cloned());
                }
                for u in next.drain(..) {
                    if u.is_open() && !fixed_singleton(&u) && waiting.insert(&u) {
                        interior.push(u.clone());
                        direct.push(u);
                    }
                }
            }
            if let Some(direct_out) = direct_out {
                direct_out.extend(waiting.addrs.iter().copied());
            }
            // Interior containment: `v` appears inside a constructor in `u`'s
            // lower bounds (e.g. `List<v>`). `u` must wait so fixing `u` does
            // not prematurely fix `v`, but interior changes cannot re-trigger
            // `u`'s already-met uses.
            while let Some(v) = interior.pop() {
                if !v.is_open() {
                    continue;
                }
                next.clear();
                outflow_cells(&v, Some(&lower_into), false, &mut next);
                for u in next.drain(..) {
                    if u.is_open() && !fixed_singleton(&u) && waiting.insert(&u) {
                        interior.push(u);
                    }
                }
            }
        }
        waiting
    }

    /// Record open non-generic cells belonging to a `let mut` binding so the
    /// capture gate treats them as mutable without scanning the environment.
    pub fn mark_mutable(&mut self, t: &Type) {
        if t.is_tvar_free() {
            return;
        }
        for c in super::cells_in(t) {
            if !c.level().is_generic() && c.is_open() {
                self.mutable_cells.insert(c.cell_addr());
            }
        }
    }

    /// Record every open non-generic cell belonging to a `let mut` binding or
    /// appearing in a negative (parameter or `&mut`) position inside the lower
    /// bounds of any live open cell at `max_depth` or shallower, or inside
    /// `extra`, in one walk over a single shared visited set.
    pub fn collect_open_negative_cells_with<'a>(
        &self,
        max_depth: u32,
        extra: impl IntoIterator<Item = &'a Type>,
        out: &mut AHashSet<usize>,
    ) {
        out.extend(self.mutable_cells.iter().copied());
        let mut seen_cells: LPooled<AHashSet<usize>> = LPooled::take();
        let mut seen_neg = PinnedKeySet::new();
        for c in self.cells.iter() {
            if !c.is_open()
                || quantified(c)
                || c.level().is_generic()
                || c.level().depth() > max_depth
            {
                continue;
            }
            for l in c.cell_lower().iter() {
                collect_negative_open_in(l, out, &mut seen_cells, &mut seen_neg);
            }
        }
        for t in extra {
            collect_negative_open_in(t, out, &mut seen_cells, &mut seen_neg);
        }
    }

    /// Walk `roots`'s inflow subgraph for capture-settlement checks: value
    /// lower bounds and feeders are walked with interior cells, while `from`
    /// provenance (projection/call sources) is walked at head level so an
    /// unrelated mutable sibling field cannot block a decided projection.
    fn walk_captured_inflow(
        roots: &[TVar],
        mut visit: impl FnMut(&TVar, bool, bool) -> bool,
    ) -> bool {
        let mut seen: LPooled<AHashMap<usize, bool>> = LPooled::take();
        let mut work: SmallVec<[(TVar, bool); 4]> =
            roots.iter().map(|v| (v.clone(), true)).collect();
        while let Some((u, interior)) = work.pop() {
            if !u.is_open() || quantified(&u) || u.level().is_generic() {
                continue;
            }
            let addr = u.cell_addr();
            let first_visit = match seen.get_mut(&addr) {
                Some(was_full) => {
                    if *was_full || !interior {
                        continue;
                    }
                    *was_full = true;
                    false
                }
                None => {
                    seen.insert(addr, interior);
                    true
                }
            };
            if !visit(&u, interior, first_visit) {
                return false;
            }
            let mut next: SmallVec<[TVar; 4]> = SmallVec::new();
            inflow_cells(&u, interior, false, &mut next);
            for v in next.drain(..) {
                work.push((v, interior));
            }
            if first_visit {
                let from = u.peek(|c| {
                    c.solving.as_ref().map(|k| k.from.clone()).unwrap_or_default()
                });
                for f in from {
                    if f.is_open() {
                        work.push((f, false));
                    }
                }
            }
        }
        true
    }

    /// Cheap local pre-check for [`Self::try_settle_captured`] walking only
    /// `t`'s own inflow subgraph: `Some(true)` if `t` already holds no open
    /// cells at `<= max_depth`, `Some(false)` if `t` is definitely blocked by
    /// a local cell depth, `let mut` cell, live negative-position owner,
    /// undecided inflow, or unmet use, and `None` when a full `written_cells`
    /// and pending-use check is needed.
    pub fn can_settle_captured_fast(&self, t: &Type, max_depth: u32) -> Option<bool> {
        let roots = open_cells(t);
        if !roots.iter().any(|v| {
            !quantified(v) && !v.level().is_generic() && v.level().depth() <= max_depth
        }) {
            return Some(true);
        }
        let mut neg: SmallVec<[TVar; 8]> = SmallVec::new();
        negative_cells(t, true, &mut neg);
        if !neg.is_empty() {
            return Some(false);
        }
        let ok = Self::walk_captured_inflow(&roots, |u, _, first_visit| {
            if !first_visit {
                return true;
            }
            let addr = u.cell_addr();
            u.level().depth() <= max_depth
                && !self.mutable_cells.contains(&addr)
                && !self.has_live_neg_owner(addr, max_depth)
                && decided(u)
                && !unmet_use(u, |_| true)
        });
        if !ok { Some(false) } else { None }
    }

    /// Settle already-decided, non-written, zero-pending positive open cells
    /// of a captured outer binding `t` (such as `let n = 1 + 2` or
    /// `let xs = [1, 2]`) so a closure capturing `t` stays polymorphic when
    /// `t`'s type is already determined. Captures still fed by pending selects,
    /// strips, written bindings, or open negative cells stay unsettled so the
    /// capture gate asks for an explicit annotation.
    pub fn try_settle_captured(
        &mut self,
        env: &Env,
        t: &Type,
        max_depth: u32,
        written_cells: &AHashSet<usize>,
    ) -> Result<bool> {
        let roots = open_cells(t);
        if !roots.iter().any(|v| {
            !quantified(v) && !v.level().is_generic() && v.level().depth() <= max_depth
        }) {
            return Ok(true);
        }
        let mut neg: SmallVec<[TVar; 8]> = SmallVec::new();
        negative_cells(t, true, &mut neg);
        if !neg.is_empty() {
            return Ok(false);
        }
        let mut inflow: SmallVec<[(TVar, bool); 8]> = SmallVec::new();
        let ok = Self::walk_captured_inflow(&roots, |u, interior, first_visit| {
            if first_visit {
                let addr = u.cell_addr();
                if u.level().depth() > max_depth
                    || written_cells.contains(&addr)
                    || !decided_in(Some(env), u)
                    || unmet_use(u, |_| true)
                {
                    return false;
                }
            }
            inflow.push((u.clone(), interior));
            true
        });
        if !ok {
            return Ok(false);
        }
        let mut direct_waiting: LPooled<AHashSet<usize>> = LPooled::take();
        let all_waiting = self.waiting_cells_with(
            env,
            ScopeMark::default(),
            Some(written_cells),
            Some(&mut direct_waiting),
        );
        if inflow.iter().any(|(u, interior)| {
            if *interior {
                all_waiting.has(u)
            } else {
                direct_waiting.contains(&u.cell_addr())
            }
        }) {
            return Ok(false);
        }
        for v in roots {
            if v.is_open()
                && !quantified(&v)
                && !v.level().is_generic()
                && v.level().depth() <= max_depth
            {
                self.fix(env, &v)?;
            }
        }
        Ok(!super::has_open_cell_at_or_below(t, max_depth))
    }

    /// Fix open cells from `mark` onward at depth `>= min`; with `force`,
    /// routes remaining waiting selects and fixes cells regardless of `waiting`.
    fn fix_cells(
        &mut self,
        env: &Env,
        min: u32,
        _last: bool,
        mark: ScopeMark,
        force: bool,
    ) -> Result<bool> {
        let cells_start = mark.cells.min(self.cells.len());
        let mine: Vec<TVar> =
            self.cells[cells_start..].iter().filter(|v| fixes(v, min)).cloned().collect();
        let held = self.held_back(mine.iter().cloned(), min);
        let (flowing, empty): (Vec<TVar>, Vec<TVar>) =
            mine.into_iter().partition(|v| decided_in(Some(env), v));
        let (constraining_flowing, rest_flowing): (Vec<TVar>, Vec<TVar>) =
            flowing.into_iter().partition(|v| singleton(v));
        let (reads_type_empty, rest_empty): (Vec<TVar>, Vec<TVar>) =
            empty.into_iter().partition(|v| reads_type(v));
        let waiting = if force { Cells::new() } else { self.waiting_cells(env, mark) };
        let mut fixed = false;
        if force {
            let mine = |s: &Self, id: usize, t: &Type| {
                !t.has_scheme()
                    && s.looked(env, id, &deep(t)).iter().all(|v| fixes(v, min))
            };
            fixed |= self.select_waiting(env, mark, &mine, &|_, _| false)?;
        }
        let fix_pass = |s: &mut Self, cells: Vec<TVar>| -> Result<bool> {
            let mut any = false;
            for v in cells {
                let mine = fixes(&v, min);
                let now = s.fixable(&held, &v, min) && (force || !waiting.has(&v));
                if mine && now {
                    s.fix(env, &v)?;
                    any = true;
                    if !matches!(v.binding(), Some(Type::Bottom)) {
                        s.unread(&v)?
                    }
                }
            }
            Ok(any)
        };
        fixed |= fix_pass(self, constraining_flowing)?;
        let choices = self.held.len();
        fixed |= fix_pass(self, reads_type_empty)?;
        // a type made here that a union's open members wait for goes to one of them
        // before any is fixed without it
        if self.held.len() > choices {
            return Ok(true);
        }
        fixed |= fix_pass(self, rest_flowing)?;
        fixed |= fix_pass(self, rest_empty)?;
        if force {
            let held_start = mark.held.min(self.held.len());
            for (a, b, scheme) in &self.held[held_start..] {
                if !scheme
                    && !a.has_scheme()
                    && !b.has_scheme()
                    && open_cells(a)
                        .into_iter()
                        .chain(open_cells(b))
                        .all(|v| self.fixable(&held, &v, min))
                {
                    let _msg = Message::enter();
                    bail!(
                        "{a} could go to more than one member of the union {b}, and \
                         nothing has decided which"
                    )
                }
            }
        }
        Ok(fixed)
    }

    /// Fix every cell of `t`, those nothing has decided included.
    #[cfg(test)]
    pub(super) fn fix_in(&mut self, env: &Env, t: &Type) -> Result<()> {
        loop {
            let cells = open_cells(t);
            if cells.is_empty() {
                return Ok(());
            }
            cells.iter().try_for_each(|v| self.fix(env, v))?;
            if !cells.iter().any(|v| v.is_bound()) {
                return Ok(());
            }
        }
    }

    /// Place the value `a` that waited on the union `b`. Decided parts of `a`
    /// fix first; if that narrows `b` to a unique member, constrain into it
    /// before fixing remaining open cells of `a`. Otherwise fix all cells of
    /// `a` and resolve against `b`.
    fn place_held(
        &mut self,
        env: &Env,
        a: &Type,
        b: &Type,
        fixed: &[TVar],
    ) -> Result<bool> {
        let avs = open_cells(a);
        for v in avs.iter().filter(|v| decided_in(Some(env), v)) {
            self.fix(env, v)?;
        }
        let (a_now, union) = (deep(a), deep(b));
        if a_now.has_free() {
            let n = self.held.len();
            if self.attempting(|s| {
                s.constrain(env, &a_now, &union)?;
                match s.held.len() == n {
                    true => Ok(()),
                    false => bail!("still held"),
                }
            }) {
                return Ok(true);
            }
        }
        for v in &avs {
            self.fix(env, v)?;
        }
        let a_ref = match self.unifying && !self.unifying_open.is_empty() {
            true => a.clone(),
            false => deep(a),
        };
        let union = deep(b);
        let n = self.held.len();
        self.resolving = true;
        let r = self.constrain(env, &a_ref, &union);
        self.resolving = false;
        r.map_err(|e| decided_before(env, e, &a_ref, b, fixed))?;
        Ok(self.held.len() == n)
    }

    /// Leave `w` open to be fixed again once `of`, a cell being fixed, is
    /// ([`Self::after`]).
    fn follow(&mut self, of: TVar, w: &TVar) {
        debug(|| format!("'{} Again '{}", ShortName(&w.name), ShortName(&of.name)));
        if !self.after.iter().any(|(o, x)| o.same_cell(&of) && x.same_cell(w)) {
            self.after.push((of, w.clone()))
        }
    }

    /// Whether `w` was left open to be fixed again once `v` is.
    fn fixed_again_after(&self, w: &TVar, v: &TVar) -> bool {
        self.after.iter().any(|(of, x)| of.same_cell(v) && x.same_cell(w))
    }

    /// Give `v` one type: the union of what flows into it, or, where
    /// nothing does, the narrowest of what its uses demand for a
    /// type-directed (`reads_type`) cell and bottom otherwise.
    pub(super) fn fix(&mut self, env: &Env, v: &TVar) -> Result<()> {
        self.fix_mode(env, v, false)
    }

    /// Like [`Self::fix`], but leaves cells inside `&mut` and `Fn` handles
    /// open while resolving a `?`/`$` strip operand's head members.
    fn fix_strip_head(&mut self, env: &Env, v: &TVar) -> Result<()> {
        self.fix_mode(env, v, true)
    }

    fn fix_mode(&mut self, env: &Env, v: &TVar, shallow_handles: bool) -> Result<()> {
        ensure_sufficient(|| self.fix_cell(env, v, shallow_handles))
            .map_err(|e| self.placed_at(v, e))
    }

    fn fix_cell(&mut self, env: &Env, v: &TVar, shallow_handles: bool) -> Result<()> {
        if v.is_bound() || quantified(v) || !self.fixing.insert(v.cell_addr()) {
            return Ok(());
        }
        let mut open_below: SmallVec<[TVar; 2]> = SmallVec::new();
        let mut substituted_uppers: SmallVec<[Type; 2]> = SmallVec::new();
        let mut shallower_flows: SmallVec<[Type; 2]> = SmallVec::new();
        let r = self.fixed(
            env,
            v,
            &mut open_below,
            &mut substituted_uppers,
            &mut shallower_flows,
            shallow_handles,
        );
        self.fixing.remove(&v.cell_addr());
        let Some(r) = r? else { return Ok(()) };
        let routes = || unmet_use(v, |u| matches!(u, Use::Routed(..)));
        if v.cell_lower().is_empty()
            && !matches!(r, Type::Bottom)
            && routes()
            && reads_type(v)
        {
            self.constrain(env, &r, &Type::TVar(v.clone()))?
        }
        debug(|| {
            let cells = traced_cells(&[&Type::TVar(v.clone()), &r]);
            format!("fix '{} := {r}{cells}", ShortName(&v.name))
        });
        let fixed_from_bound = demanded(v) && !matches!(r, Type::Bottom);
        let bound = match fixed_from_bound {
            true => {
                // Exclude any upper bound reaching `v` itself or a cell currently
                // being fixed so `Settled.above` never forms a cycle.
                let above: SmallVec<[Type; 2]> = v
                    .cell_above()
                    .into_iter()
                    .filter(|a| {
                        !open_cells(a).iter().any(|w| {
                            w.same_cell(v) || self.fixing.contains(&w.cell_addr())
                        })
                    })
                    .collect();
                Type::Settled(crate::typ::Settled::demanded(
                    v.name.clone(),
                    r.clone(),
                    above,
                    false,
                ))
            }
            false => r.clone(),
        };
        if self.unifying
            && matches!(r, Type::Bottom)
            && !self.reaches_forced_bottom(v)
            && !self.unifying_open.contains(&v.cell_addr())
        {
            let addr = v.cell_addr();
            self.unifying_open.push(addr);
            super::UnifyingOpenGuard::push_one(addr);
        }
        v.try_write(|c| c.set_binding(Some(bound)));
        if !matches!(r, Type::Bottom) {
            for upper in substituted_uppers.iter() {
                self.constrain(env, &r, upper)?;
            }
            for i in 0..use_count(v) {
                let (u, met, made) = use_at(v, i);
                if !met
                    && !matches!(u, Use::Select(_))
                    && self.apply(env, &u, &r).map_err(|e| placed(&made, e))?
                {
                    self.write(v, Kept::Met(i));
                }
            }
            if fixed_from_bound && made_by_type(v) {
                for w in v
                    .cell_upper()
                    .iter()
                    .filter(|u| open(u).is_some_and(|w| !quantified(w)))
                {
                    self.constrain(env, &r, w)?;
                }
            }
            if !shallower_flows.is_empty() {
                for s in &shallower_flows {
                    for i in 0..use_count(v) {
                        let (u, met, made) = use_at(v, i);
                        if !met || matches!(u, Use::Select(_)) {
                            continue;
                        }
                        match &u {
                            Use::Method { name, .. } => {
                                if !self.attempting(|slv| slv.equal(env, &r, s)) {
                                    bail!(
                                        "{r} has no implementation of {name}: a \
                                         constructor trait requires one type constructor"
                                    );
                                }
                            }
                            Use::Routed(id, _) => {
                                let mut unseen: SmallVec<[Type; 2]> = SmallVec::new();
                                let seen = &self.selects[*id].seen;
                                let push_if =
                                    |m: &Type, unseen: &mut SmallVec<[Type; 2]>| {
                                        if !matches!(shallow(m), Type::Bottom)
                                            && !seen
                                                .iter()
                                                .any(|p| strictly_identical(p, m))
                                        {
                                            unseen.push(m.clone());
                                        }
                                    };
                                match shallow(s) {
                                    Type::Set(ref ms) => {
                                        ms.iter().for_each(|m| push_if(m, &mut unseen))
                                    }
                                    other => push_if(&other, &mut unseen),
                                }
                                for m in unseen {
                                    self.apply(env, &u, &m)
                                        .map_err(|e| placed(&made, e))?;
                                }
                            }
                            _ => {
                                self.apply(env, &u, s).map_err(|e| placed(&made, e))?;
                            }
                        }
                    }
                    for w in v
                        .cell_upper()
                        .iter()
                        .filter(|u| open(u).is_some_and(|w| !quantified(w)))
                    {
                        self.constrain(env, s, w)?;
                    }
                }
            }
        }
        // a cell still open that flows into this one is decided later, by
        // its own scope: whatever decides it must fit what this one now is.
        // At ⊥ nothing decided this one, which asks nothing of the other.
        // The other holds this cell, not its type: a type is asked of it
        // only where one is asked of this one ([`Self::asked_of_above`])
        if !matches!(r, Type::Bottom) {
            let held = Type::TVar(v.clone());
            for u in open_below.iter().filter(|u| !u.is_bound() && !quantified(u)) {
                if u.level().depth() < v.level().depth()
                    && self.effective_depth(&r) > u.level().depth()
                {
                    let extruded = self.extrude(env, &r, Polarity::Neg, u.level())?;
                    self.escapes(&extruded, u.level())?;
                    self.sinks_sealed(u)?;
                }
                let Some(lower) = self.record(u, &held, false) else { continue };
                self.track(u);
                self.one_at_every_call(u, &[])?;
                lower.iter().try_for_each(|l| self.relate(env, l, &r))?
            }
        }
        crate::typ::tvar::prove_ground_by_parts(v);
        let judged = |c: &Type| matches!(c, Type::Bound(_)) || c.is_trait_ref(env);
        let mut again: SmallVec<[TVar; 2]> = SmallVec::new();
        let mut i = 0;
        while i < self.after.len() {
            if !self.after[i].0.same_cell(v) {
                i += 1;
                continue;
            }
            let (_, w) = self.after.swap_remove(i);
            if !w.is_bound() {
                again.push(w);
            }
        }
        again.iter().try_for_each(|w| self.fix_mode(env, w, shallow_handles))?;
        if self.fixing.is_empty() {
            let prev = std::mem::replace(&mut self.check_defaulted_labels, false);
            let res = std::mem::take(&mut self.cycles).into_iter().try_for_each(
                |(from, to)| {
                    let (from, to) = (deep(&Type::TVar(from)), deep(&Type::TVar(to)));
                    if strictly_identical(&from, &to) {
                        return Ok(());
                    }
                    self.constrain(env, &from, &to)
                        .map_err(|e| crate::expr::Told::over(e, INFINITE_TYPE_MSG))
                },
            );
            self.check_defaulted_labels = prev;
            res?
        }
        if v.cell_above().iter().any(judged) {
            self.judged.push(v.clone())
        }
        Ok(())
    }

    /// Whether `v` is constrained to `Bottom` from above (directly or through
    /// open cells not defaulted to `Bottom` by this `unifies` probe).
    fn reaches_forced_bottom(&self, v: &TVar) -> bool {
        let mut seen: SmallVec<[usize; 4]> = SmallVec::from_iter([v.cell_addr()]);
        let mut work: SmallVec<[TVar; 4]> = SmallVec::from_iter([v.clone()]);
        while let Some(w) = work.pop() {
            for c in w.cell_above().iter() {
                match c {
                    Type::Bottom => return true,
                    Type::Settled(s) if matches!(s.typ, Type::Bottom) => return true,
                    Type::TVar(u) if !self.unifying_open.contains(&u.cell_addr()) => {
                        if u.is_bound() {
                            if matches!(shallow(c), Type::Bottom) {
                                return true;
                            }
                        } else if !seen.contains(&u.cell_addr()) {
                            seen.push(u.cell_addr());
                            work.push(u.clone());
                        }
                    }
                    _ => (),
                }
            }
        }
        false
    }

    /// Whether something is asked of the type of `v`: it flows into a
    /// type, or into a cell that is not its own twin at a shallower level
    /// ([`Self::extrude`]). A twin is `v` seen from there, asked what `v`
    /// is asked, and a cell wanted as nothing (an instance at ⊥) is asked
    /// nothing.
    pub(super) fn type_asked(&self, v: &TVar) -> bool {
        let mut seen: SmallVec<[usize; 4]> = SmallVec::from_iter([v.cell_addr()]);
        let mut work: SmallVec<[TVar; 2]> = SmallVec::from_iter([v.clone()]);
        while let Some(v) = work.pop() {
            let twin = |u: &TVar| {
                let depth = u.level().depth();
                [Polarity::Pos, Polarity::Inv].into_iter().any(|pol| {
                    self.twins
                        .get(&(v.cell_addr(), pol, depth))
                        .is_some_and(|(_, _, n)| n.same_cell(u))
                })
            };
            for c in v.cell_above().iter() {
                match c {
                    Type::Bound(_) | Type::Bottom => (),
                    Type::TVar(u) if twin(u) => {
                        if !seen.contains(&u.cell_addr()) {
                            seen.push(u.cell_addr());
                            work.push(u.clone());
                        }
                    }
                    _ => return true,
                }
            }
        }
        false
    }

    /// Each predicate the fixed cell `v` carries holds of what it was
    /// fixed to.
    fn judge_cell(&mut self, env: &Env, v: &TVar) -> Result<()> {
        // a ground cell under the binding keeps the verdict it was
        // judged once
        let Some(t) = v.binding().map(|t| shallow(&t)) else { return Ok(()) };
        // an operation that reads a type to know what to make (a parse,
        // a typed read) needs one where its value is made, or where
        // something was asked of the type: nothing decided this
        let made = known(v, |k| k.made);
        if !self.deriving
            && !self.unifying
            && matches!(t, Type::Bottom)
            && (made || self.type_asked(v))
            && reads_type(v)
        {
            let role = self.call_role_of(v);
            refuse_bottom_type_directed_with_role(v, made, role.as_ref())?;
        }
        let above = v.cell_above();
        let check_single_trait = demanded(v)
            || !v.cell_lower().iter().any(|l| {
                !matches!(l, Type::TVar(_) | Type::Scheme(_))
                    && l.is_tvar_free()
                    && strictly_identical(l, &t)
            });
        if self.hold_inner(env, &v.name, &above, &t, check_single_trait).is_err() {
            // a refusal names the type copied out of its cells
            self.hold_inner(env, &v.name, &above, &deep(&t), check_single_trait)?
        }
        Ok(())
    }

    /// Each predicate a fixed cell carries holds of what the cell was
    /// fixed to.
    fn judge(&mut self, env: &Env) -> Result<()> {
        for v in std::mem::take(&mut self.judged) {
            self.judge_cell(env, &v).map_err(|e| self.placed_at(&v, e))?
        }
        for asked in std::mem::take(&mut self.asked) {
            let Asked(t, predicates, name) = &*asked;
            self.hold(env, name, predicates, &deep(t))?
        }
        if self.deriving {
            self.compared.clear();
            self.compared_kinds.clear();
        } else {
            let number = Type::Primitive(Typ::number());
            for Comparison { a, b, ordered, made } in std::mem::take(&mut self.compared) {
                let (a, b) = (deep(&a), deep(&b));
                // numbers of two types have an order, and are never equal
                if ordered && number.contains(env, &a)? && number.contains(env, &b)? {
                    continue;
                }
                if !a.contains(env, &b)? && !b.contains(env, &a)? {
                    return Err(placed(&made, incomparable(&a, &b, ordered)));
                }
            }
            for Comparison { a, b, ordered, made } in
                std::mem::take(&mut self.compared_kinds)
            {
                let (da, db) = (deep(&a), deep(&b));
                if kinds_apart(env, &da, &db)? {
                    return Err(placed(&made, incomparable(&da, &db, ordered)));
                }
            }
        }
        Ok(())
    }

    /// Judge the comparisons whose operands are made of a definition's
    /// declared variables and nothing undecided, while its body is
    /// checked: what its signature says of them holds at every instance.
    pub(super) fn judge_declared(&mut self, env: &Env, mark: ScopeMark) -> Result<()> {
        let number = Type::Primitive(Typ::number());
        let start = mark.compared.min(self.compared.len());
        let tail = self.compared.split_off(start);
        for c in tail {
            let (a, b) = (deep(&c.a), deep(&c.b));
            if !(a.has_rigid() || b.has_rigid()) || a.has_free() || b.has_free() {
                self.compared.push(c);
                continue;
            }
            let numbers =
                c.ordered && self.probe(env, &a, &number) && self.probe(env, &b, &number);
            if !numbers && !self.probe(env, &a, &b) && !self.probe(env, &b, &a) {
                return Err(placed(&c.made, incomparable(&a, &b, c.ordered)));
            }
        }
        Ok(())
    }

    /// Whether `t` is a type a definition being checked makes of its
    /// declared variables: it holds them under a constructor, and nothing
    /// undecided.
    pub(super) fn of_declared(&self, t: &Type) -> bool {
        !self.sealed
            && self.attempts == 0
            && !matches!(t, Type::TVar(_) | Type::Rigid(_) | Type::Scheme(_))
            && t.has_rigid()
            && !t.has_free()
            && t.first_rigid(&|v| !v.declared_here()).is_none()
    }

    /// The predicate `b` holds of `t` ([`Self::of_declared`]) as the
    /// bounds of the variables in it say: a body asks no more of them than
    /// its signature declares.
    pub(super) fn hold_declared(&self, env: &Env, t: &Type, b: &Type) -> Result<()> {
        self.hold_declared_in(env, t, b, None)
    }

    pub(super) fn hold_declared_in(
        &self,
        env: &Env,
        t: &Type,
        b: &Type,
        only: Option<&AHashSet<RigidId>>,
    ) -> Result<()> {
        let check_var = |v: &RigidRef| -> Result<()> {
            if let Some(declared) = only
                && !declared.contains(&v.id())
            {
                return Ok(());
            }
            if !v.conjunct_implies(env, b)? {
                let _msg = Message::enter();
                let name = printed_rigid_name(v);
                match self.sealed {
                    true => bail!(
                        "the implementation requires '{name}: {b}, which the signature \
                         does not declare"
                    ),
                    false => bail!(
                        "the body needs '{name} within {b}, which the signature does \
                         not declare: add {b} to the bound of '{name}"
                    ),
                }
            }
            Ok(())
        };
        if let Type::Bound(
            bound @ (Bound::Ordered
            | Bound::Discernible
            | Bound::Data
            | Bound::Concrete
            | Bound::PackData
            | Bound::NoFun),
        ) = b
        {
            let mut reached = SmallVec::new();
            compared_vars(env, t, *bound, true, &mut reached);
            for v in reached.iter() {
                check_var(v)?;
            }
            if *bound == Bound::PackData {
                let mut data_reached = SmallVec::new();
                compared_vars(env, t, Bound::Data, true, &mut data_reached);
                let data_bound = Type::Bound(Bound::Data);
                for v in data_reached.iter() {
                    if !v.conjunct_implies(env, &data_bound)? {
                        if let Some(lacks) =
                            v.undeclared_needs(env, &[data_bound.clone()])?
                        {
                            bail!("{lacks}");
                        }
                        let _msg = Message::enter();
                        let name = printed_rigid_name(v);
                        match self.sealed {
                            true => bail!(
                                "the implementation requires '{name}: Data, which the \
                                 signature does not declare"
                            ),
                            false => bail!(
                                "the body needs '{name} within Data, which the signature \
                                 does not declare: add Data to the bound of '{name}"
                            ),
                        }
                    }
                }
            }
        } else if is_predicate(env, b)
            && let Type::Rigid(v) = &stands_for(env, t)?
        {
            check_var(v)?;
        }
        if t.has_free() {
            return Ok(());
        }
        if b.is_trait_ref(env) {
            return match b.contains(env, t)? {
                true => Ok(()),
                false => Err(Type::bound_refusal(env, b, t, &mut Vec::new())
                    .unwrap_or_else(|| {
                        anyhow!(
                            "the body needs {t} to implement {b}, which the bounds of \
                             the signature's variables do not say"
                        )
                    })),
            };
        }
        match self.sealed {
            true => match crate::typ::sub::holds_sealed(env, b, t)? {
                true => Ok(()),
                false => bail!(
                    "the body needs {t} to be {b}, which the bounds of the signature's \
                     variables do not say"
                ),
            },
            false => match crate::typ::sub::holds_sealed_defer_rigid(env, b, t)? {
                true => Ok(()),
                false => bail!(
                    "the body needs {t} to be {b}, which the bounds of the signature's \
                     variables do not say"
                ),
            },
        }
    }

    /// Each predicate among `bounds` holds of the decided type `t`, which
    /// the variable `name` stands for. Nothing is of every kind, and a
    /// variable is of the kinds its own bound says, which the relation
    /// held it to.
    pub(super) fn hold(
        &self,
        env: &Env,
        name: &ArcStr,
        bounds: &[Type],
        t: &Type,
    ) -> Result<()> {
        self.hold_inner(env, name, bounds, t, true)
    }

    fn hold_inner(
        &self,
        env: &Env,
        name: &ArcStr,
        bounds: &[Type],
        t: &Type,
        check_single_trait: bool,
    ) -> Result<()> {
        let t = match t {
            Type::Settled(s) => &s.typ,
            _ => t,
        };
        if matches!(t, Type::Bottom) {
            return Ok(());
        }
        if let Type::Rigid(r) = t {
            let needs: SmallVec<[Type; 2]> =
                bounds.iter().filter(|p| is_predicate(env, p)).cloned().collect();
            if needs.is_empty() {
                return Ok(());
            }
            if let Some(lacks) = r.undeclared_needs(env, &needs)? {
                bail!("{lacks}");
            }
            if !r.declared_here() {
                for p in needs.iter() {
                    if !r.conjunct_implies(env, p)? {
                        let _msg = Message::enter();
                        let rname = printed_rigid_name(r);
                        match self.sealed {
                            true => bail!(
                                "the implementation requires '{rname}: {p}, which the \
                                 signature does not declare"
                            ),
                            false => bail!(
                                "the body needs '{rname} within {p}, which the \
                                 signature does not declare: add {p} to the bound of \
                                 '{rname}"
                            ),
                        }
                    }
                }
            }
            if bounds.contains(&Type::Bound(Bound::Data))
                && bounds.contains(&Type::Bound(Bound::TomlData))
            {
                check_toml_write_rigid(env, self.sealed, name, t, r)?;
            }
            return Ok(());
        }
        if matches!(t, Type::TVar(_) | Type::Scheme(_)) {
            return Ok(());
        }
        let named = |what: &Type| match name.starts_with('_') {
            true => format_compact!("{what}"),
            false => format_compact!("'{name}: {what}"),
        };
        let union = {
            let mut cur = t.clone();
            let mut seen = TypeSeen::new();
            loop {
                match &cur {
                    Type::Set(_) => break true,
                    Type::Primitive(p) => break p.len() > 1,
                    Type::App(c, x) => match Type::app_filled(c, x) {
                        Some(filled) => cur = shallow(&filled),
                        None => break false,
                    },
                    Type::Ref(_)
                        if !cur.is_trait_ref(env) && seen.insert(cur.clone()) =>
                    {
                        match cur.lookup_ref_probe(env) {
                            Some((_, body)) => cur = shallow(&body),
                            None => break false,
                        }
                    }
                    _ => break false,
                }
            }
        };
        for p in bounds.iter() {
            match p {
                Type::Ref(tr)
                    if let Some(tid) = env.trait_of_ref(tr)
                        && (union || check_single_trait) =>
                {
                    if t.has_free() {
                        if !Type::trait_may_hold(tid, env, t)? {
                            return Err(Type::bound_refusal(env, p, t, &mut Vec::new())
                                .unwrap_or_else(|| {
                                    anyhow!("{t} does not implement {p}")
                                }));
                        }
                    } else if union
                        && let Some(e) = Type::bound_refusal(env, p, t, &mut Vec::new())
                    {
                        return Err(e);
                    } else if !p.contains(env, t)? {
                        return Err(Type::bound_refusal(env, p, t, &mut Vec::new())
                            .unwrap_or_else(|| anyhow!("{t} does not implement {p}")));
                    }
                }
                Type::Bound(Bound::Ordered | Bound::Discernible) => {
                    let ordered = matches!(p, Type::Bound(Bound::Ordered));
                    if let Some(why) = t.indiscernible(env, Open::Benign, ordered) {
                        return Err(t.not_discernible(p, name, &why));
                    }
                }
                Type::Bound(Bound::Data) if !p.contains(env, t)? => {
                    return Err(t
                        .not_data(env, &[], [t, t])
                        .unwrap_or_else(|| t.no_data()));
                }
                Type::Bound(Bound::PackData) => {
                    if !t.data_holds(env) {
                        return Err(t
                            .not_data(env, &[], [t, t])
                            .unwrap_or_else(|| t.no_data()));
                    }
                    if let Some(why) = t.pack_refusal(env) {
                        let (what, why) = why.told(t);
                        bail!("{} refuses {what}: {why}", named(p))
                    }
                }
                Type::Bound(b @ (Bound::JsonData | Bound::TomlData)) => {
                    if !t.data_holds(env) {
                        return Err(t
                            .not_data(env, &[], [t, t])
                            .unwrap_or_else(|| t.no_data()));
                    }
                    let format = match b {
                        Bound::JsonData => "JSON",
                        _ => "TOML",
                    };
                    if let Some(why) = t.text_refusal(env) {
                        let (what, why) = why.told(format, t);
                        bail!("{} refuses {what}: {why}", named(p))
                    }
                    let written = bounds.contains(&Type::Bound(Bound::Data));
                    if *b == Bound::TomlData
                        && written
                        && let Some(why) = t.toml_write_refusal(env)
                    {
                        bail!("{} refuses {t}: {why}", named(p))
                    }
                }
                Type::Bound(Bound::Concrete) => {
                    if let Some(why) = t.map_key_failure(env, Open::Benign) {
                        return Err(why.as_map_key());
                    }
                    if !t.data_holds(env) {
                        return Err(t
                            .not_data(env, &[], [t, t])
                            .unwrap_or_else(|| t.no_data()));
                    }
                    if !t.concrete_holds_except(env, &self.unifying_open) {
                        bail!(
                            "the type {t} must be fully known here, an operation reads it \
                             to know what to make, and nothing decides a part of it: \
                             annotate it"
                        )
                    }
                }
                Type::Bound(Bound::Function) if !p.contains(env, t)? => {
                    let why = match t {
                        Type::Fn(ft) if ft.vargs.is_some() => {
                            "it has a variadic argument"
                        }
                        Type::Fn(_) => "it has a defaulted label",
                        _ => bail!("{t} must be {p} here: it is no function"),
                    };
                    bail!(
                        "{t} must be {p} here: {why}, and a function passed here is \
                         called with every argument and no other; wrap it in a lambda \
                         that calls it"
                    )
                }
                Type::Bound(_) if !p.contains(env, t)? => bail!("{t} must be {p} here"),
                _ => (),
            }
        }
        Ok(())
    }

    /// Enforce every predicate on `v` (and walked `predicates`) against the
    /// rigid declared variable `w` that `v` resolved to.
    fn check_rigid_demand(
        &mut self,
        env: &Env,
        v: &TVar,
        w: &RigidRef,
        predicates: &[Type],
    ) -> Result<()> {
        let mut needs: SmallVec<[Type; 2]> =
            v.cell_above().into_iter().filter(|c| is_predicate(env, c)).collect();
        for p in predicates.iter().filter(|c| is_predicate(env, c)) {
            if !needs.iter().any(|n| strictly_identical(n, p)) {
                needs.push(p.clone());
            }
        }
        if needs.is_empty() {
            return Ok(());
        }
        match w.undeclared_needs(env, &needs)? {
            Some(lacks) => bail!("{lacks}"),
            None if w.declared_here() => Ok(()),
            None => {
                for p in needs.iter() {
                    self.constrain(env, &Type::Rigid(w.clone()), p)?;
                }
                Ok(())
            }
        }
    }

    // CR claude for claude: [bug/medium] What a callback's parameter demands is lost
    // when it equals the declared bound. `let f = 'a: Row |y: 'a, k: fn(x: 'a) -> i64|
    // k(y); f(json::read("..")$, |r: Row| r.a)` is told to "annotate where its result
    // goes", and passes once `'a: Row` is taken off. `record` skips an upper bound that
    // is already among the declared ones, and this now ignores the declared ones
    // ((rev1227-18)). Record it when the only match is a declared bound. New since
    // 02006be5a. probe:
    // design/review-2026-12-26/repro/rev1228-22-demand-equal-to-bound.gx (rev1228-22)

    // XCR claude for claude: [bug/medium] What (rev1228g-42) left: a read asked for at
    // `i64` and at `string` still passes the check and is then read as null. `let v =
    // json::read(r"7")$; let a: i64 = opt::or_default(v, 0); let b: string =
    // opt::or_default(v, "x")` drops `can't cast 7 to null` at run time and gives
    // nothing, and a third call with a null default turns the conflict this refuses
    // into an accepted program. The refusal runs only under `ask_beside`; with the
    // results used at their types the demands are explicit, and `meet` picks null, the
    // one thing they share. Refuse wherever demands that came through calls have only
    // null in common, and leave a null-only demand out of the choice. Two annotations
    // written on `v` itself meet at null by the documented rule and stay. Older than
    // 4429f6c87. probe:
    // design/review-2026-12-26/repro/rev1229-32-ambiguous-read-is-null.gx,
    // rev1229-32-null-default-hides-it.gx (rev1229-32)
    // 2026-12-29 gemini: Track call provenance on upper demands and enforce
    // call-demand null-only ambiguity refusal and null-only exclusion in
    // Solving::meet_demands across both explicit and beside paths while keeping direct
    // annotations meeting at null. Pinned by
    // rev1229_32_annotated_call_demands_sharing_only_null_refused,
    // rev1229_32_null_default_does_not_hide_ambiguity_refused, and
    // rev1229_32_direct_nullable_annotations_still_meet_at_null.
    // 2026-12-29 claude: Both probes are refused now. The silent null read is still
    // there where arithmetic has settled the callee's variable first:
    // `opt::or_default(v, 0) + 1` beside `opt::or_default(v, 1.5) + 1.5` is accepted,
    // logs `can't cast 7 to null` and prints nothing. `from_call` is set only while
    // the callee's cell is open; record where a bound came from when it is made. Two
    // refusals this brought in are (rev1230-07). probe:
    // design/review-2026-12-26/repro/rev1229-32-arith-demands-read-null.gx
    // 2026-12-29 gemini: Record call-argument upper-bound provenance at bound creation
    // via Solving::call_arg_depth and call_upper_bounds (with undo log,
    // direct-duplicate clearing for order independence, and propagation through
    // seen_above in upper_demand) so settled arithmetic demands sharing only null
    // still refuse while direct nullable annotations still meet at null. Pinned by
    // lang::types::rev1229_32_arith_demands_sharing_only_null_refused and
    // rev1229_32_wrapped_arith_demands_sharing_only_null_refused.

    // XCR claude for claude: [perf/low] A read that goes round many state variables
    // checks in cubic time: 32 pairs with four writes each take 3.6 s, against 0.2 s on
    // 381c57248. When a cyclic answer closes, every `None` below it that rests on the
    // cycle is dropped and asked again (rev1229-35). Rings and chains of up to 200
    // calls cost what they did. probe:
    // design/review-2026-12-26/repro/rev1230-24-read-loop-cost.py (rev1230-24)
    // 2026-12-29 gemini: Reordered singleton(c) before decided_in in upper_demand,
    // added per-Asking singleton_above caching with O(1) no-open-singleton fast path,
    // deduplicated identical demands, and tracked max_dep on CycleNone so closing an
    // unrelated inner frame does not evict outer cycle_nones. Pinned by
    // lang::types::rev1230_24_cyclic_read_loop_scales_subcubically,
    // deep_nesting::a_read_through_a_loop_of_calls_checks_at_once, and
    // rev1229_35_cyclic_read_*.
    // 2026-12-29 gemini: Replaced (min_fid, max_fid) CycleNone tracking with exact
    // active-stack DepBits so intermediate ancestor dependencies are never lost on
    // eviction or transitive closure; pinned order independence in
    // lang::types::rev1230_24_cycle_none_eviction_order_independent.
    /// Walk upper bounds above `v` (skipping open non-quantified non-singleton
    /// cells), meet them with `q_group` skolemization, and resolve against
    /// declared `variables` (`as_declared`). When `explicit_only` is `true`,
    /// probes only explicit upper demands above an instance's open cell
    /// (`copied`), without sibling fallback or side effects on `v`. A demand
    /// that names an instance's cell only an argument beside `v` decides
    /// counts where nothing else is demanded (`ask_beside`).
    fn upper_demand(
        &mut self,
        env: &Env,
        v: &TVar,
        explicit_only: bool,
        mut ask_beside: bool,
        asking: &mut Asking,
        mut substituted_uppers: Option<&mut SmallVec<[Type; 2]>>,
    ) -> Result<Option<Type>> {
        let addr = v.cell_addr();
        let asked = (addr, ask_beside);
        if explicit_only {
            if let Some(pos) = asking.cells.iter().position(|&c| c == addr) {
                if pos > 0 {
                    asking.deps.insert(pos);
                }
                return Ok(None);
            }
            if self.fixing.contains(&addr) {
                return Ok(None);
            }
            match asking.answers.get(&asked) {
                Some(CachedAnswer::Some(t)) => return Ok(Some(t.clone())),
                Some(CachedAnswer::ClosedNone) => return Ok(None),
                Some(CachedAnswer::CycleNone(deps)) => {
                    asking.deps.union_with(deps);
                    return Ok(None);
                }
                None => (),
            }
        }
        let my_idx = asking.cells.len();
        let prev_deps = std::mem::take(&mut asking.deps);
        let nones_mark = asking.cycle_nones.len();
        asking.cells.push(addr);
        let res = (|| -> Result<Option<Type>> {
            let says = |env: &Env, u: &Type| {
                !matches!(
                    u,
                    Type::TVar(_) | Type::Rigid(_) | Type::Scheme(_) | Type::Bound(_)
                ) && !u.is_trait_ref(env)
            };
            let mut demands: SmallVec<[(Type, bool); 4]> = SmallVec::new();
            let push_demand =
                |demands: &mut SmallVec<[(Type, bool); 4]>, u: Type, fc: bool| {
                    if let Some((_, existing_fc)) =
                        demands.iter_mut().find(|(d, _)| strictly_identical(d, &u))
                    {
                        *existing_fc &= fc;
                    } else {
                        demands.push((u, fc));
                    }
                };
            let mut variables: SmallVec<[Type; 2]> = SmallVec::new();
            let mut predicates: SmallVec<[Type; 4]> = SmallVec::new();
            let mut passed: SmallVec<[TVar; 4]> = SmallVec::new();
            let mut seen_above: LPooled<AHashMap<usize, bool>> = LPooled::take();
            seen_above.insert(addr, true);
            let mut above_work: SmallVec<[(Type, bool); 4]> = SmallVec::new();
            if explicit_only {
                above_work.extend(
                    v.cell_declared()
                        .into_iter()
                        .filter(|u| {
                            is_predicate(env, u)
                                || matches!(u, Type::TVar(w) if !quantified(w))
                        })
                        .map(|u| (u, false)),
                );
                above_work.extend(
                    v.cell_upper()
                        .into_iter()
                        .enumerate()
                        .map(|(i, u)| (u, self.call_upper_bounds.contains(&(addr, i)))),
                );
            } else {
                above_work.extend(
                    v.cell_declared()
                        .into_iter()
                        .filter(|u| !matches!(u, Type::Any))
                        .map(|u| (u, false)),
                );
                above_work.extend(
                    v.cell_upper()
                        .into_iter()
                        .enumerate()
                        .map(|(i, u)| (u, self.call_upper_bounds.contains(&(addr, i)))),
                );
            }
            let mut idx = 0;
            let mut beside: SmallVec<[Type; 2]> = SmallVec::new();
            loop {
                if idx == above_work.len() {
                    if ask_beside
                        || explicit_only
                        || !demands.is_empty()
                        || !variables.is_empty()
                        || beside.is_empty()
                    {
                        break;
                    }
                    ask_beside = true;
                    above_work.extend(beside.drain(..).map(|u| (u, true)));
                }
                let (u, mut from_call) = above_work[idx].clone();
                idx += 1;
                solver_step(1);
                if let Type::TVar(c) = &u
                    && !quantified(c)
                    && ((!c.is_bound() && !(singleton(c) && decided_in(Some(env), c)))
                        || (c.is_bound()
                            && for_each_head_member(None, &u, &mut |m| match open(m) {
                                Some(w) if seen_above.contains_key(&w.cell_addr()) => {
                                    ControlFlow::Break(())
                                }
                                _ => ControlFlow::Continue(()),
                            })
                            .is_break()))
                {
                    if !explicit_only
                        && !c.is_bound()
                        && !passed.iter().any(|p| p.same_cell(c))
                    {
                        passed.push(c.clone());
                    }
                    let c_addr = c.cell_addr();
                    let direct = !from_call;
                    let expand = match seen_above.get(&c_addr).copied() {
                        Some(prev_direct) if prev_direct || !direct => false,
                        _ => {
                            seen_above.insert(c_addr, direct);
                            true
                        }
                    };
                    if expand {
                        above_work.extend(
                            c.cell_declared()
                                .into_iter()
                                .filter(|u| {
                                    is_predicate(env, u)
                                        || matches!(u, Type::TVar(w) if !quantified(w))
                                })
                                .map(|u| (u, from_call)),
                        );
                        above_work.extend(c.cell_upper().into_iter().enumerate().map(
                            |(i, u)| {
                                (
                                    u,
                                    from_call
                                        || self.call_upper_bounds.contains(&(c_addr, i)),
                                )
                            },
                        ));
                    }
                    continue;
                }
                let held = matches!(&u, Type::TVar(_));
                let u = if held {
                    for w in open_cells(&u) {
                        if let Some(pos) = asking.position(&w) {
                            if explicit_only && pos > 0 {
                                asking.deps.insert(pos);
                            }
                        } else {
                            self.fix(env, &w)?;
                            asking.clear_singleton_cache();
                        }
                    }
                    u
                } else {
                    let mut neg: SmallVec<[TVar; 8]> = SmallVec::new();
                    negative_cells(&u, true, &mut neg);
                    let mut repl: SmallVec<[(usize, Type); 2]> = SmallVec::new();
                    let mut unasked = false;
                    for w in open_cells(&u) {
                        if copied(&w)
                            && !singleton(&w)
                            && !quantified(&w)
                            && !neg.iter().any(|n| n.same_cell(&w))
                        {
                            from_call = true;
                            let asked = ensure_sufficient(|| {
                                self.upper_demand(env, &w, true, ask_beside, asking, None)
                            })?;
                            match asked {
                                Some(d) => repl.push((w.cell_addr(), d)),
                                None => unasked |= !self.singleton_above_in(&w, asking),
                            }
                        }
                    }
                    if unasked && !ask_beside {
                        beside.push(u);
                        continue;
                    }
                    let resolved = if repl.is_empty() {
                        u
                    } else {
                        if let Some(sub) = substituted_uppers.as_deref_mut() {
                            sub.push(u.clone());
                        }
                        map_cells(&u, &mut |cell| {
                            repl.iter()
                                .find(|(a, _)| *a == cell.cell_addr())
                                .map(|(_, d)| d.clone())
                        })
                        .normalize()
                    };
                    if (!explicit_only || ask_beside)
                        && !(ask_beside && is_null_only(env, &resolved))
                    {
                        for w in open_cells(&resolved) {
                            if decided_in(Some(env), &w) || reads_type(&w) {
                                if let Some(pos) = asking.position(&w) {
                                    if explicit_only && pos > 0 {
                                        asking.deps.insert(pos);
                                    }
                                } else {
                                    self.fix(env, &w)?;
                                    asking.clear_singleton_cache();
                                }
                            }
                        }
                    }
                    deep(&resolved)
                };
                let u = shallow(&u);
                let u = match &u {
                    Type::TVar(w) if self.fixed_again_after(w, v) => Type::Bottom,
                    _ => u,
                };
                match &u {
                    Type::Rigid(w) => {
                        if !variables
                            .iter()
                            .any(|x| matches!(x, Type::Rigid(r) if r.same_rigid(w)))
                        {
                            variables.push(Type::Rigid(w.clone()));
                        }
                    }
                    Type::Scheme(w) => {
                        if !variables
                            .iter()
                            .any(|x| matches!(x, Type::Scheme(s) if s.same_scheme(w)))
                        {
                            variables.push(Type::Scheme(w.clone()));
                        }
                    }
                    Type::TVar(w) if quantified(w) => {
                        if !variables
                            .iter()
                            .any(|x| matches!(x, Type::TVar(x) if x.same_cell(w)))
                        {
                            variables.push(Type::TVar(w.clone()));
                        }
                    }
                    _ => (),
                }
                if is_predicate(env, &u) {
                    if !predicates.iter().any(|p| strictly_identical(p, &u)) {
                        predicates.push(u);
                    }
                } else if says(env, &u) && !(held && matches!(u, Type::Bottom)) {
                    push_demand(&mut demands, u, from_call);
                }
            }
            match (demands.is_empty(), substituted_uppers) {
                (false, _) => {
                    for u in beside.drain(..) {
                        push_demand(&mut demands, u, true);
                    }
                }
                (true, Some(sub)) => sub.append(&mut beside),
                (true, None) => (),
            }
            if !explicit_only {
                let by_sibling = demands.is_empty()
                    && variables.is_empty()
                    && !(made_by_type(v) && !self.asked_of_above(env, v));
                for c in passed {
                    if by_sibling
                        && copied(&c)
                        && decided_in(Some(env), &c)
                        && !self.fixing.contains(&c.cell_addr())
                    {
                        self.fix(env, &c)?;
                        asking.clear_singleton_cache();
                    }
                    // the walk decided a cell it had passed as open
                    if c.is_bound() && !self.fixed_again_after(&c, v) {
                        let u = deep(&Type::TVar(c.clone()));
                        if says(env, &u) && !matches!(u, Type::Bottom) {
                            let fc = copied(&c)
                                || !seen_above
                                    .get(&c.cell_addr())
                                    .copied()
                                    .unwrap_or(false);
                            push_demand(&mut demands, u, fc);
                        }
                    }
                }
                self.write(v, Kept::Demanded);
            }
            let mut q_vars: LPooled<Vec<TVar>> = LPooled::take();
            if demands.len() > 1 {
                let mut seen_q: LPooled<AHashSet<usize>> = LPooled::take();
                for (d, _) in demands.iter() {
                    let mut cells = SmallVec::new();
                    cells_of(d, false, &mut cells);
                    for c in cells {
                        if quantified(&c) && seen_q.insert(c.cell_addr()) {
                            q_vars.push(c);
                        }
                    }
                }
            }
            let q_group = (!q_vars.is_empty()).then(|| {
                let built = RigidGroup::from_tvars(&q_vars, Some(v.level()), false, 0);
                let mut graphs: LPooled<crate::typ::SchemeRemapMap> = LPooled::take();
                let mut memo = crate::typ::PinnedNodeMap::new();
                let mut rvisiting: SmallVec<[usize; 8]> = SmallVec::new();
                for (d, _) in &mut demands {
                    if let Some(r) = d.replace_cells_memo(
                        &built.map,
                        &mut graphs,
                        &mut memo,
                        &mut rvisiting,
                    ) {
                        *d = r;
                    }
                }
                (built.id, built.vars)
            });
            for (d, _) in &mut demands {
                *d = within_no_error(
                    env,
                    std::mem::replace(d, Type::Bottom),
                    &predicates,
                )?;
            }
            let mark_meet = self.mark();
            let mut t = self.meet_demands(env, &demands, explicit_only)?;
            if let Some((gid, vars)) = q_group {
                t = t.unskolemize_cloned(gid, &vars);
                let mut roots: SmallVec<[&Type; 8]> = SmallVec::from_iter([&t]);
                roots.extend(demands.iter().map(|(d, _)| d));
                self.unskolemize_since(mark_meet, gid, &vars, &roots);
            }
            let t = within_no_error(env, t, &predicates)?;
            let unasked =
                !explicit_only && made_by_type(v) && !self.asked_of_above(env, v);
            let t = match unasked {
                true => Type::Bottom,
                false => t,
            };
            let as_declared = match &variables[..] {
                [Type::Rigid(w)] if !matches!(t, Type::Bottom) => {
                    let mut holds = false;
                    for c in w.bounds().iter() {
                        holds = holds || c.implies(env, &t)?
                    }
                    holds
                }
                [Type::Scheme(w)] if !matches!(t, Type::Bottom) => {
                    w.conjunct_implies(env, &t)?
                }
                _ => false,
            };
            let t = match takes(&t, v) {
                true => Type::Bottom,
                false
                    if !unasked
                        && variables.len() == 1
                        && (matches!(t, Type::Bottom) || as_declared) =>
                {
                    variables.swap_remove(0)
                }
                false => {
                    if !explicit_only && !matches!(t, Type::Bottom) {
                        for w in &variables {
                            match w {
                                Type::Rigid(_) | Type::Scheme(_) => {
                                    self.constrain(env, &t, w)?
                                }
                                Type::TVar(q) => {
                                    let m = self.mark();
                                    let mut built = RigidGroup::from_tvars(
                                        std::slice::from_ref(q),
                                        Some(v.level()),
                                        false,
                                        0,
                                    );
                                    let r = built.rigids.pop().unwrap();
                                    let res = self.constrain(env, &t, &Type::Rigid(r));
                                    self.unskolemize_since(
                                        m,
                                        built.id,
                                        &built.vars,
                                        &[&t],
                                    );
                                    res?;
                                }
                                _ => (),
                            }
                        }
                    }
                    t
                }
            };
            if explicit_only {
                return Ok((!matches!(t, Type::Bottom)).then_some(t));
            }
            if let Type::Rigid(w) = &shallow(&t) {
                self.check_rigid_demand(env, v, w, &predicates)?;
            }
            let t = if made_by_type(v)
                && !matches!(t, Type::Bottom)
                && !matches!(&t, Type::Rigid(_) | Type::Scheme(_))
                && !one_type(env, &t)?
                && self.singleton_above(v)
            {
                Type::Bottom
            } else {
                t
            };
            Ok(Some(t))
        })();
        asking.cells.pop();
        let mut sub_deps = std::mem::replace(&mut asking.deps, prev_deps);
        sub_deps.remove(my_idx);
        let depends_above = !sub_deps.is_empty();
        match (explicit_only, &res) {
            (true, Ok(Some(t))) => {
                asking.answers.insert(asked, CachedAnswer::Some(t.clone()));
                let mut i = nones_mark;
                while i < asking.cycle_nones.len() {
                    let key = asking.cycle_nones[i];
                    let depends_on_me = matches!(
                        asking.answers.get(&key),
                        Some(CachedAnswer::CycleNone(d)) if d.contains(my_idx)
                    );
                    if depends_on_me {
                        asking.cycle_nones.swap_remove(i);
                        asking.answers.remove(&key);
                    } else {
                        i += 1;
                    }
                }
            }
            (true, Ok(None)) if depends_above => {
                for &key in &asking.cycle_nones[nones_mark..] {
                    if let Some(CachedAnswer::CycleNone(d)) = asking.answers.get_mut(&key)
                        && d.remove(my_idx)
                    {
                        d.union_with(&sub_deps);
                    }
                }
                asking.deps.union_with(&sub_deps);
                asking.answers.insert(asked, CachedAnswer::CycleNone(sub_deps));
                asking.cycle_nones.push(asked);
            }
            (true, Ok(None)) => {
                let mut i = nones_mark;
                while i < asking.cycle_nones.len() {
                    let key = asking.cycle_nones[i];
                    let promoted = match asking.answers.get_mut(&key) {
                        Some(CachedAnswer::CycleNone(d)) => {
                            d.remove(my_idx);
                            d.is_empty()
                        }
                        _ => true,
                    };
                    if promoted {
                        asking.cycle_nones.swap_remove(i);
                        asking.answers.insert(key, CachedAnswer::ClosedNone);
                    } else {
                        i += 1;
                    }
                }
                asking.answers.insert(asked, CachedAnswer::ClosedNone);
            }
            _ => {
                for key in asking.cycle_nones.drain(nones_mark..) {
                    asking.answers.remove(&key);
                }
            }
        }
        res
    }

    fn fixed(
        &mut self,
        env: &Env,
        v: &TVar,
        open_below: &mut SmallVec<[TVar; 2]>,
        substituted_uppers: &mut SmallVec<[Type; 2]>,
        shallower_flows: &mut SmallVec<[Type; 2]>,
        shallow_handles: bool,
    ) -> Result<Option<Type>> {
        let mut flows: SmallVec<[Type; 4]> = SmallVec::new();
        let mut around: Option<TVar> = None;
        let single = singleton(v);
        let fix_made = !decided_in(Some(env), v) && !(copied(v) || single);
        let v_depth = v.level().depth();
        let mut lowers: SmallVec<[(Type, bool); 4]> = v
            .cell_lower()
            .into_iter()
            .map(|l| {
                let shallower =
                    matches!(&l, Type::TVar(u) if u.level().depth() < v_depth);
                (l, shallower)
            })
            .chain(
                feeders(v)
                    .into_iter()
                    .filter(|u| !quantified(u))
                    .map(|u| (Type::TVar(u), false)),
            )
            .collect();
        let mut idx = 0;
        while idx < lowers.len() {
            let (l, from_shallower) = lowers[idx].clone();
            idx += 1;
            let orig = shallow(&l);
            let mut members: SmallVec<[Type; 4]> = SmallVec::new();
            if matches!(&orig, Type::Set(_)) {
                let _ = for_each_head_member(None, &orig, &mut |m| {
                    members.push(m.clone());
                    std::ops::ControlFlow::Continue(())
                });
            } else {
                members.push(l);
            }
            for m in members {
                match self.settled_in(env, &m, &orig, fix_made, shallow_handles)? {
                    Some(Type::Bottom) => (),
                    Some(t) => {
                        let mut unfolded: SmallVec<[Type; 4]> = SmallVec::new();
                        if single && unfold_singleton_lower(env, &t, &mut unfolded) {
                            lowers.extend(
                                unfolded.into_iter().map(|u| (u, from_shallower)),
                            );
                        } else {
                            if from_shallower {
                                shallower_flows.push(t.clone());
                            }
                            flows.push(t);
                        }
                    }
                    None => {
                        if let Type::TVar(u) = &shallow(&m)
                            && !u.same_cell(v)
                            && self.fixing.contains(&u.cell_addr())
                        {
                            let mut seen = SmallVec::from_iter([v.cell_addr()]);
                            let mut cyc = flowing(u, &mut seen);
                            let mut cidx = 0;
                            while cidx < cyc.len() {
                                let t = cyc[cidx].clone();
                                cidx += 1;
                                let c_orig = shallow(&t);
                                let mut c_members: SmallVec<[Type; 4]> = SmallVec::new();
                                if matches!(&c_orig, Type::Set(_)) {
                                    let _ =
                                        for_each_head_member(None, &c_orig, &mut |cm| {
                                            c_members.push(cm.clone());
                                            std::ops::ControlFlow::Continue(())
                                        });
                                } else {
                                    c_members.push(t);
                                }
                                for cm in c_members {
                                    match self.settled_in(
                                        env,
                                        &cm,
                                        &c_orig,
                                        false,
                                        shallow_handles,
                                    )? {
                                        None | Some(Type::Bottom) => (),
                                        Some(t) => {
                                            if !single
                                                || !unfold_singleton_lower(
                                                    env, &t, &mut cyc,
                                                )
                                            {
                                                flows.push(t);
                                            }
                                        }
                                    }
                                }
                            }
                            self.cycles.push((u.clone(), v.clone()));
                            around.get_or_insert_with(|| u.clone());
                        } else if let Some(u) = open(&shallow(&m))
                            && !u.same_cell(v)
                        {
                            if !single && self.fed_by_reads_type(u, self.fixing_min) {
                                flows.push(Type::TVar(u.clone()))
                            } else {
                                open_below.push(u.clone())
                            }
                        }
                    }
                }
            }
        }
        let t = match &flows[..] {
            [] if !reads_type(v) => Type::Bottom,
            [] => {
                let t = self
                    .upper_demand(
                        env,
                        v,
                        false,
                        false,
                        &mut Asking::default(),
                        Some(substituted_uppers),
                    )?
                    .unwrap_or(Type::Bottom);
                let mut newly: SmallVec<[Type; 2]> = SmallVec::new();
                for u in open_below.iter() {
                    if u.is_bound()
                        && let Some(s) = self.settled(
                            env,
                            &Type::TVar(u.clone()),
                            false,
                            shallow_handles,
                        )?
                        && !matches!(s, Type::Bottom)
                    {
                        newly.push(s);
                    }
                }
                match &newly[..] {
                    [] => t,
                    [one] => one.clone(),
                    many => join_flows(env, many)?,
                }
            }
            [one] => one.clone(),
            many => join_flows(env, many)?,
        };
        if matches!(t, Type::Bottom)
            && let Some(u) = around
        {
            self.follow(u, v);
            return Ok(None);
        }
        if single && !matches!(t, Type::Bottom) && !one_type(env, &t)? {
            match &t {
                Type::Rigid(_) => {
                    self.constrain(env, &t, &Type::Bound(Bound::Singleton))?
                }
                Type::Scheme(sr) => {
                    if !sr.conjunct_implies(env, &Type::Bound(Bound::Singleton))? {
                        not_one(env, &t)?
                    }
                }
                Type::TVar(r) if quantified(r) => {
                    let mut ok = false;
                    for own in r.cell_above().iter() {
                        if own.implies(env, &Type::Bound(Bound::Singleton))? {
                            ok = true;
                            break;
                        }
                    }
                    if !ok {
                        not_one(env, &t)?
                    }
                }
                _ => not_one(env, &t)?,
            }
        }
        Ok(Some(t))
    }

    /// Whether `u` is a `reads_type` cell or transitively fed by one through
    /// open, unfixed head-level inflows at `min` or deeper.
    fn reaches_reads_type(&self, u: &TVar, min: u32) -> bool {
        let mut seen: SmallVec<[usize; 8]> = SmallVec::new();
        let mut work: SmallVec<[TVar; 4]> = SmallVec::from_iter([u.clone()]);
        while let Some(w) = work.pop() {
            if !w.is_open()
                || quantified(&w)
                || !fixes(&w, min)
                || self.fixing.contains(&w.cell_addr())
                || seen.contains(&w.cell_addr())
            {
                continue;
            }
            seen.push(w.cell_addr());
            if reads_type(&w) {
                return true;
            }
            inflow_cells(&w, false, false, &mut work);
        }
        false
    }

    /// Whether `u` is fed by an open `reads_type` cell, either through direct
    /// head-level inflows (`reaches_reads_type`) or through a positive upper
    /// bound or use of an open `reads_type` cell (such as `cfg <= [null, 'a]`).
    fn fed_by_reads_type(&self, u: &TVar, min: u32) -> bool {
        if !self.has_type_directed {
            return false;
        }
        if self.reaches_reads_type(u, min) {
            return true;
        }
        if !u.is_open()
            || quantified(u)
            || !fixes(u, min)
            || self.fixing.contains(&u.cell_addr())
        {
            return false;
        }
        let target = u.cell_addr();
        let mut seen: LPooled<AHashSet<usize>> = LPooled::take();
        let mut work: SmallVec<[TVar; 8]> = SmallVec::new();
        for c in self.cells.iter() {
            if c.is_open()
                && !quantified(c)
                && fixes(c, min)
                && !self.fixing.contains(&c.cell_addr())
                && reads_type(c)
                && seen.insert(c.cell_addr())
            {
                work.push(c.clone());
            }
        }
        while let Some(w) = work.pop() {
            if w.cell_addr() == target {
                return true;
            }
            let mut next: SmallVec<[TVar; 8]> = SmallVec::new();
            outflow_cells(&w, None, true, &mut next);
            for n in next {
                if n.is_open()
                    && !quantified(&n)
                    && fixes(&n, min)
                    && !self.fixing.contains(&n.cell_addr())
                    && seen.insert(n.cell_addr())
                {
                    work.push(n);
                }
            }
        }
        false
    }

    /// What a lower bound `l` says once the cells in it are fixed: nothing
    /// for a cell nothing flows into that is not fixed yet (it is fixed
    /// from above, later); one fixed by what is asked of it holds that.
    fn settled(
        &mut self,
        env: &Env,
        l: &Type,
        fix_made: bool,
        shallow_handles: bool,
    ) -> Result<Option<Type>> {
        let orig = shallow(l);
        self.settled_in(env, l, &orig, fix_made, shallow_handles)
    }

    fn settled_in(
        &mut self,
        env: &Env,
        l: &Type,
        orig: &Type,
        fix_made: bool,
        shallow_handles: bool,
    ) -> Result<Option<Type>> {
        if let Type::TVar(u) = l
            && demanded(u)
            && !u.is_bound()
            && !quantified(u)
        {
            return Ok(None);
        }
        let l = shallow(l);
        if let Type::Set(ms) = &l {
            let mut work: SmallVec<[Type; 4]> = ms.iter().cloned().collect();
            let mut parts: SmallVec<[Type; 4]> = SmallVec::new();
            let mut idx = 0;
            while idx < work.len() {
                let m = shallow(&work[idx]);
                idx += 1;
                if let Type::Set(nested) = &m {
                    work.extend(nested.iter().cloned());
                    continue;
                }
                if let Some(t) =
                    self.settled_in(env, &m, orig, fix_made, shallow_handles)?
                    && !matches!(t, Type::Bottom)
                {
                    parts.push(t);
                }
            }
            return Ok(match &parts[..] {
                [] => None,
                [one] => Some(one.clone()),
                _ => Some(union_of(parts)),
            });
        }
        Ok(match open(&l) {
            Some(u) if quantified(u) => Some(l),
            Some(u)
                if !decided_in(Some(env), u)
                    && !(fix_made && self.reaches_reads_type(u, self.fixing_min)) =>
            {
                None
            }
            Some(u) => {
                self.fix_mode(env, u, shallow_handles)?;
                u.binding().map(|b| match b {
                    Type::Settled(ref s) => s.typ.clone(),
                    other => other,
                })
            }
            None => {
                let cells = open_cells(&l);
                if cells.is_empty() {
                    return Ok(Some(l));
                }
                for u in &cells {
                    if self.fixing.contains(&u.cell_addr()) {
                        bail!("infinite type: a variable holds itself in {orig}")
                    }
                }
                if cells.iter().any(|u| decided_in(Some(env), u)) {
                    let mut skipped: SmallVec<[TVar; 4]> = SmallVec::new();
                    if shallow_handles
                        || matches!(&l, Type::ByRef(Mutability::Mut, _))
                        || !self.mutable_cells.is_empty()
                    {
                        collect_handle_cells(env, &l, shallow_handles, &mut skipped);
                    }
                    for u in cells {
                        if !skipped.iter().any(|h| h.same_cell(&u))
                            && decided_in(Some(env), &u)
                        {
                            self.fix_mode(env, &u, shallow_handles)?;
                        }
                    }
                }
                Some(l)
            }
        })
    }

    // CR claude for claude: [bug/low] What is asked of a cell through a field of it is
    // not among what `upper_demand` walks (a `Use::Field`'s `out`, not an upper bound),
    // so `let v = opt::or_default(json::read(k)$, {a: [1], b: 2}); let r: Array<[i64,
    // null]> = v.a` makes the read at the type of the argument beside it and fails at
    // run time on a null in `a`, where annotating `v` reads it. Count the `out` of a
    // cell's fields as a demand of that field, or stop asking the argument where a
    // field is asked. Every build so far has this. probe:
    // design/review-2026-12-26/repro/fix27-b-02-read-asked-through-a-field.gx
    // (fix27-b-02)
    /// Whether a type is asked of the cell `v`, read up through the cells
    /// it flows into and never from what else flows into those.
    fn asked_of_above(&self, env: &Env, v: &TVar) -> bool {
        let mut seen: SmallVec<[usize; 8]> = SmallVec::from_iter([v.cell_addr()]);
        let mut work: SmallVec<[TVar; 8]> = SmallVec::from_iter([v.clone()]);
        while let Some(w) = work.pop() {
            let mut uppers: SmallVec<[Type; 4]> = w.cell_upper().into_iter().collect();
            if w.same_cell(v) {
                uppers.extend(
                    w.cell_declared().into_iter().filter(|u| !matches!(u, Type::Any)),
                );
            } else {
                uppers.extend(
                    w.cell_declared()
                        .into_iter()
                        .filter(|u| matches!(u, Type::TVar(c) if !quantified(c))),
                );
            }
            for u in uppers {
                // a cell is read by what is demanded of it, whatever has
                // decided it since
                match &u {
                    // each instance gives a definition's variable its type
                    Type::Rigid(_) | Type::Scheme(_) => return true,
                    Type::TVar(c) if quantified(c) => return true,
                    Type::TVar(c) => {
                        if !seen.contains(&c.cell_addr()) {
                            seen.push(c.cell_addr());
                            work.push(c.clone())
                        }
                    }
                    Type::Bound(_) => (),
                    u if u.is_trait_ref(env) => (),
                    _ => return true,
                }
            }
        }
        false
    }

    // XCR claude for claude: [bug/high] A function that reads JSON and does arithmetic
    // on what a select binds is refused at every call: `let num = |txt| { let c =
    // json::read(txt)$; select c { null as _ => 0, i64 as v => v + 1 } }; num("4")`
    // says `the type 'b must be known here`. 381c57248 prints 5. The same with
    // `str::parse` and `pack::read`, a struct or tag pattern, `?`, a helper that takes
    // the value, and a read an annotated parameter asks for: about 70 of 225 random
    // decoders. The fix for (rev1229-34) records in every instance where a copied value
    // came from (`flush_copied_from`), and this walk follows those edges as if the
    // whole value flowed: `v` must be one number type, so the read `[i64, null]` must
    // be too, and its only demand is dropped. A cell that has its type asks nothing
    // more, so skip a bound one, `if seen.contains(&addr) || c.is_bound()`; and an edge
    // that is there only because a use of `u` gives a part of it to `c` is not the
    // value flowing, so do not follow it. Tried, both are needed: every probe runs and
    // that of (rev1229-34) still does. No test reads data inside a function and
    // computes with a select's bind. probe:
    // design/review-2026-12-26/repro/rev1230-06-json-read-select-arith-refused.gx,
    // rev1230-06-json-read-annotated-param-refused.gx,
    // rev1230-06-json-read-helper-refused.gx (rev1230-06)
    // 2026-12-29 gemini: Skip bound cells in Solving::singleton_above and follow only
    // whole-value flow edges (cell_above, cell_lower, feeders) rather than k.from
    // part-projection edges while keeping flush_copied_from intact for rev1229-34.
    // Pinned by
    // lang::types::rev1230_06_json_read_select_arith_annotated_param_and_helper and
    // rev1229_34_wrapper_over_field_of_select.
    fn singleton_above_in(&self, v: &TVar, asking: &mut Asking) -> bool {
        let any = *asking.any_open_singleton.get_or_insert_with(|| {
            self.cells.iter().any(|c| !c.is_bound() && singleton(c))
        });
        if !any {
            return false;
        }
        let addr = v.cell_addr();
        if let Some(&hit) = asking.singleton_above.get(&addr) {
            return hit;
        }
        let res = self.singleton_above(v);
        asking.singleton_above.insert(addr, res);
        res
    }

    /// Whether `v` or any open cell it flows into as a whole value requires a
    /// single type (`Singleton`).
    fn singleton_above(&self, v: &TVar) -> bool {
        if v.is_bound() {
            return false;
        }
        let mut seen: SmallVec<[usize; 8]> = SmallVec::from_iter([v.cell_addr()]);
        let mut work: SmallVec<[TVar; 8]> = SmallVec::from_iter([v.clone()]);
        loop {
            while let Some(w) = work.pop() {
                if singleton(&w) {
                    return true;
                }
                for u in w.cell_above().iter() {
                    if let Some(c) = open(&shallow(u))
                        && !seen.contains(&c.cell_addr())
                    {
                        seen.push(c.cell_addr());
                        work.push(c.clone());
                    }
                }
            }
            // A deeper open cell keeps a shallower feeder in its `lower` or
            // `feeders` rather than itself in the feeder's `above`.
            let mut expanded = false;
            for c in self.cells.iter() {
                solver_step(1);
                let addr = c.cell_addr();
                if seen.contains(&addr) || c.is_bound() {
                    continue;
                }
                let holds =
                    c.cell_lower().iter().any(|l| match &shallow(l) {
                        Type::TVar(u) => seen.contains(&u.cell_addr()),
                        _ => false,
                    }) || feeders(c).iter().any(|u| seen.contains(&u.cell_addr()));
                if holds {
                    if singleton(c) {
                        return true;
                    }
                    seen.push(addr);
                    work.push(c.clone());
                    expanded = true;
                }
            }
            if !expanded {
                return false;
            }
        }
    }
}

#[cfg(test)]
mod test {
    use super::*;
    use crate::typ::{
        cast::tests::{parsed, typed},
        tvar::{AtLevel, Level},
    };
    use arcstr::{ArcStr, literal};

    fn var(name: &str) -> (TVar, Type) {
        let _at = AtLevel::enter(Level::TOP);
        let tv = TVar::empty_named(ArcStr::from(name));
        (tv.clone(), Type::TVar(tv))
    }

    #[test]
    fn pending_reaches_seeds_negative_open_without_false_cycle() {
        crate::typ::bounds::scoped(|| {
            let (env, _) = typed(&[], "null");
            let mut s = Solving::default();
            let mark = s.mark();
            let (a, ta) = var("a");
            let (e, te) = var("e");
            let (cb, tcb) = var("cb");
            let (v, tv) = var("v");
            let (r1, tr1) = var("r1");
            let (r2, tr2) = var("r2");
            for cell in [&a, &e, &cb, &v, &r1, &r2] {
                s.track(cell);
            }
            // e <= a; cb has [fn(e) -> null, null]
            s.constrain(&env, &te, &ta).unwrap();
            let fn_ty = parsed(&env, "fn(x: 'e) -> null")
                .replace_tvars(&AHashMap::from_iter([(literal!("e"), te.clone())]));
            s.constrain(&env, &fn_ty, &tcb).unwrap();
            s.constrain(&env, &parsed(&env, "null"), &tcb).unwrap();
            s.hold_strip(ta.clone(), tv.clone(), None, Default::default());
            s.hold_strip(tcb.clone(), tr1.clone(), None, Default::default());
            s.hold_strip(tcb.clone(), tr2.clone(), None, Default::default());

            let fed = s.pending_reaches(&env, mark, None, true, None);
            let a_feeders = fed.get(&a.cell_addr()).expect("a must be reached by cb$");
            assert!(a_feeders.contains(&(Pending::Strip, 1)));
            assert!(a_feeders.contains(&(Pending::Strip, 2)));
            // Neither cb$ strip may feed back into cb itself (no false mutual cycle).
            let cb_feeders = fed.get(&cb.cell_addr());
            assert!(
                cb_feeders.is_none_or(|fs| fs.is_empty()),
                "negative seeds on cb must not reach back into cb"
            );
            assert!(s.refuse_pending_cycle(&env, 0, mark).is_ok());
        });
    }

    #[test]
    fn refuse_pending_cycle_allows_dag_and_refuses_true_cycle() {
        crate::typ::bounds::scoped(|| {
            let (env, _) = typed(&[], "null");
            // 1) A 2-step DAG: Strip 0 (a -> b) feeds Strip 1 (b -> c), no back-edge.
            let mut dag = Solving::default();
            let mark = dag.mark();
            let (a, ta) = var("a");
            let (b, tb) = var("b");
            let (c, tc) = var("c");
            for cell in [&a, &b, &c] {
                dag.track(cell);
            }
            dag.hold_strip(ta, tb.clone(), None, Default::default());
            dag.hold_strip(tb, tc, None, Default::default());
            assert!(
                dag.refuse_pending_cycle(&env, 0, mark).is_ok(),
                "acyclic pending DAG must not be reported as a cycle"
            );

            // 2) A genuine 2-node cycle: Strip 0 (a -> b) and Strip 1 (b -> a).
            let mut cyc = Solving::default();
            let mark = cyc.mark();
            let (x, tx) = var("x");
            let (y, ty) = var("y");
            cyc.track(&x);
            cyc.track(&y);
            cyc.hold_strip(tx.clone(), ty.clone(), None, Default::default());
            cyc.hold_strip(ty, tx, None, Default::default());
            let err = cyc.refuse_pending_cycle(&env, 0, mark).unwrap_err();
            assert!(
                format!("{err:#}").contains("type inference cycle"),
                "expected cycle error, got: {err:#}"
            );
        });
    }

    #[test]
    fn finite_all_and_finish_allow_head_level_union_self_reference() {
        crate::typ::bounds::scoped(|| {
            let (env, _) = typed(&[], "null");
            let mut s = Solving::default();
            let (x, tx) = var("x");
            s.track(&x);
            // Direct union member self-reference `['x, i64] <= 'x` is finite.
            let union_self =
                Type::Set(TypSlice::from_iter([tx.clone(), parsed(&env, "i64")]));
            x.write_cell(|c| c.lower.push(union_self));
            assert!(finite_all([&x]).is_ok());
            s.finish(&env).unwrap();
            assert_eq!(deep(&tx), parsed(&env, "i64"));

            // Guarded self-reference `Array<'x> <= 'x` is still an infinite type.
            let (y, ty) = var("y");
            let arr_self = Type::Array(crate::TypArc::new(ty));
            y.write_cell(|c| c.lower.push(arr_self));
            let err = finite_all([&y]).unwrap_err();
            assert!(
                format!("{err:#}").contains("infinite type"),
                "expected infinite type refusal, got: {err:#}"
            );
        });
    }

    #[test]
    fn fixed_prefers_explicit_upper_demand_over_sibling_copied() {
        crate::typ::bounds::scoped(|| {
            let (env, _) = typed(&[], "null");
            // 1) Direct copied with sibling i64 and explicit upper [i64, f64].
            let mut s = Solving::default();
            let (r, tr) = var("r");
            let (a, ta) = var("a");
            s.track(&r);
            s.track(&a);
            super::super::known_mut(&a, |k| k.copied = true);
            s.declare(&r, Type::Bound(Bound::Concrete));
            s.constrain(&env, &parsed(&env, "i64"), &ta).unwrap();
            s.constrain(&env, &tr, &ta).unwrap();
            let wide = parsed(&env, "[i64, f64]");
            s.constrain(&env, &ta, &wide).unwrap();
            s.finish(&env).unwrap();
            assert_eq!(deep(&tr), wide);

            // 2) Compound upper `[null, 'a]` with sibling `Array<'e>` and upper `Array<i64>`.
            let mut s2 = Solving::default();
            let (r2, tr2) = var("r2");
            let (a2, ta2) = var("a2");
            let (e2, te2) = var("e2");
            for cell in [&r2, &a2, &e2] {
                s2.track(cell);
            }
            super::super::known_mut(&a2, |k| k.copied = true);
            s2.declare(&r2, Type::Bound(Bound::Concrete));
            let arr_e = Type::Array(crate::TypArc::new(te2));
            s2.constrain(&env, &arr_e, &ta2).unwrap();
            let opt_a =
                Type::Set(TypSlice::from_iter([parsed(&env, "null"), ta2.clone()]));
            s2.constrain(&env, &tr2, &opt_a).unwrap();
            s2.constrain(&env, &ta2, &parsed(&env, "Array<i64>")).unwrap();
            s2.finish(&env).unwrap();
            assert_eq!(deep(&tr2), parsed(&env, "[null, Array<i64>]"));
            assert_eq!(deep(&ta2), parsed(&env, "Array<i64>"));

            // 3) Unannotated compound upper `[null, 'a]` falls back to sibling `i64`.
            let mut s3 = Solving::default();
            let (r3, tr3) = var("r3");
            let (a3, ta3) = var("a3");
            s3.track(&r3);
            s3.track(&a3);
            super::super::known_mut(&a3, |k| k.copied = true);
            s3.declare(&r3, Type::Bound(Bound::Concrete));
            s3.constrain(&env, &parsed(&env, "i64"), &ta3).unwrap();
            let opt_a3 =
                Type::Set(TypSlice::from_iter([parsed(&env, "null"), ta3.clone()]));
            s3.constrain(&env, &tr3, &opt_a3).unwrap();
            s3.finish(&env).unwrap();
            let got3 = deep(&tr3);
            let want3 = parsed(&env, "[null, i64]");
            assert!(
                want3.contains(&env, &got3).unwrap()
                    && got3.contains(&env, &want3).unwrap()
            );

            // 4) Unannotated direct copied (`r <= 'a` with sibling `i64` only)
            //    has no explicit demand above, so `Concrete` refuses it.
            let mut s4 = Solving::default();
            let (r4, tr4) = var("r4");
            let (a4, ta4) = var("a4");
            s4.track(&r4);
            s4.track(&a4);
            super::super::known_mut(&a4, |k| k.copied = true);
            s4.declare(&r4, Type::Bound(Bound::Concrete));
            s4.constrain(&env, &parsed(&env, "i64"), &ta4).unwrap();
            s4.constrain(&env, &tr4, &ta4).unwrap();
            let err = s4.finish(&env).unwrap_err();
            assert!(
                format!("{err:#}").contains("must be known here"),
                "expected unasked Concrete refusal, got: {err:#}"
            );
        });
    }

    #[test]
    fn declared_bound_on_called_formal_is_not_explicit_demand() {
        crate::typ::bounds::scoped(|| {
            let (env, _) = typed(&[("Number", "[i64, f64]")], "null");
            for (bound_src, sib_src) in [("Any", "string"), ("Number", "i64")] {
                let mut s = Solving::default();
                let (r, tr) = var("r");
                let (a, ta) = var("a");
                s.track(&r);
                s.track(&a);
                super::super::known_mut(&a, |k| k.copied = true);
                s.declare(&a, parsed(&env, bound_src));
                s.declare(&r, Type::Bound(Bound::Concrete));
                s.declare(&r, Type::Bound(Bound::NoError));
                s.write(&r, Kept::Made);
                s.constrain(&env, &parsed(&env, sib_src), &ta).unwrap();
                s.constrain(&env, &tr, &ta).unwrap();
                let err = s.finish(&env).unwrap_err();
                let msg = format!("{err:#}");
                assert!(
                    msg.contains("annotate where its result goes"),
                    "bound {bound_src} must not act as demand, got: {msg}"
                );
            }
            // Explicit demand above the copied formal still resolves `r`.
            let mut s = Solving::default();
            let (r, tr) = var("r");
            let (a, ta) = var("a");
            s.track(&r);
            s.track(&a);
            super::super::known_mut(&a, |k| k.copied = true);
            s.declare(&a, parsed(&env, "Any"));
            s.declare(&r, Type::Bound(Bound::Concrete));
            s.declare(&r, Type::Bound(Bound::NoError));
            s.write(&r, Kept::Made);
            s.constrain(&env, &parsed(&env, "string"), &ta).unwrap();
            s.constrain(&env, &tr, &ta).unwrap();
            s.constrain(&env, &ta, &parsed(&env, "string")).unwrap();
            s.finish(&env).unwrap();
            assert_eq!(deep(&tr), parsed(&env, "string"));
        });
    }

    #[test]
    fn strip_over_optional_byref_mut_leaves_referent_open_for_write() {
        crate::typ::bounds::scoped(|| {
            let (env, _) = typed(&[], "null");
            let mut s = Solving::default();
            let (a, ta) = var("a");
            let (v, tv) = var("v");
            let (p, tp) = var("p");
            let (r, tr) = var("r");
            for cell in [&a, &v, &p, &r] {
                s.track(cell);
            }
            s.constrain(&env, &parsed(&env, "null"), &ta).unwrap();
            s.constrain(&env, &parsed(&env, "Array<i64>"), &ta).unwrap();
            s.hold_strip(ta.clone(), tv.clone(), None, Default::default());
            let mut_a = Type::ByRef(Mutability::Mut, crate::TypArc::new(ta.clone()));
            s.constrain(&env, &mut_a, &tp).unwrap();
            s.constrain(&env, &parsed(&env, "null"), &tp).unwrap();
            s.hold_strip(tp.clone(), tr.clone(), None, Default::default());
            s.watch(&env, &tr, Use::Write { value: parsed(&env, "i64") }).unwrap();
            s.finish(&env).unwrap();
            let got_v = deep(&tv);
            let want_v = parsed(&env, "[i64, Array<i64>]");
            assert!(
                want_v.contains(&env, &got_v).unwrap()
                    && got_v.contains(&env, &want_v).unwrap(),
                "expected [i64, Array<i64>], got {got_v}"
            );
        });
    }
}
