use super::super::{
    ScopeMark, Solving, alike, deep, fix::positive_open_cells, map_cells, rep, union_of,
};
use super::{Pat, SelectUndo, admitted, blind, empty, normalize_sets, nothing, rem::Rem};
use crate::{
    TypArc, TypSlice,
    env::Env,
    expr::WrittenAt,
    stack::ensure_sufficient,
    typ::{
        AbstractId, Mutability, NodeKey, PinnedNodeSet, TVar, TraitId, Type,
        cast::Indiscernible, setops::strictly_identical,
    },
};
use ahash::AHashMap;
use anyhow::{Result, anyhow, bail};
use arcstr::ArcStr;
use netidx_value::{Typ, Value};
use poolshark::local::LPooled;
use smallvec::SmallVec;
use std::ops::ControlFlow;

/// Maximum number of remaining disjuncts before product splitting coarsens to
/// avoid exponential blowup.
// CR claude for claude: [perf/low] The budget bounds the split, but what comes after it
// is quadratic in it. A select whose arms each test two nullable fields that no other
// arm tests reaches 1024 disjuncts at ten arms (20 fields), and each arm's reached type
// is then joined pairwise with `contains` in `relate::join` when the solve ends, since
// `absorbed` skips a bucket of more than 32 members. In a debug build ten such arms
// take 3 s to check, twelve 9 s and fourteen 15 s. Arms whose fields overlap, one field
// per arm, and bool or string literals all stay flat, so this is a shape a generator
// makes, not a person. The budget itself is ruled (D92: 64 refused exhaustive selects),
// and lowering it would refuse more of them as too large to check exactly, so make the
// join cheaper instead: the parts one route leaves are disjoint products and need no
// test against each other. The pin
// `product_rests_and_absorbed_scale_linearly_on_recursive_and_wide_structs` never
// routes a wide struct: add this one. probe:
// design/review-2026-12-26/repro/x-rerun-1-select-independent-nullable-arms.py
// (x-rerun-1-03)
const SPLIT_BUDGET: usize = 1024;

/// What one pattern makes of one type: the part it admits, what it
/// leaves, and what its names are bound to.
#[derive(Clone)]
pub(super) struct Routed {
    pub(super) part: Rem,
    pub(super) rest: Rem,
    pub(super) binds: Vec<(TVar, Type)>,
    pub(super) coarsened: bool,
}

#[derive(Clone, Copy)]
pub(super) struct RouteOpts {
    need_rest: bool,
    coarsen_split: bool,
    under_open_cell: bool,
}

impl RouteOpts {
    #[cfg(test)]
    pub(super) const fn default_route() -> Self {
        Self { need_rest: true, coarsen_split: false, under_open_cell: false }
    }

    fn key_bits(self, cap: bool) -> u8 {
        (cap as u8)
            | ((self.need_rest as u8) << 1)
            | ((self.coarsen_split as u8) << 2)
            | ((self.under_open_cell as u8) << 3)
    }
}

/// Memo for recursive `route` calls over unions and or-patterns.
pub(super) struct RouteMemo {
    /// Exact `Arc`-identity hits: keeping `Type` alive guarantees `part_key`
    /// is never reused for the duration of the call, so this is O(1) and safe
    /// even when `Type` contains unbound `TVar`s.
    by_addr: LPooled<AHashMap<(usize, u8, NodeKey), (Type, Routed)>>,
    /// Structural hits for small `TVar`-free types (catching distinct `Arc`s
    /// of the same `Type::Ref` or small union).
    by_closed: LPooled<AHashMap<(usize, u8, Type), Routed>>,
    /// Structural hits for small types containing `TVar`s, compared by
    /// `strictly_identical` (cell identity) so distinct unbound cells never collide.
    by_open: LPooled<AHashMap<(usize, u8), SmallVec<[(Type, Routed); 2]>>>,
}

impl RouteMemo {
    pub(super) fn new() -> Self {
        Self {
            by_addr: LPooled::take(),
            by_closed: LPooled::take(),
            by_open: LPooled::take(),
        }
    }
}

enum SmallKind {
    Closed,
    Open,
    TooLarge,
}

/// Classify `t` within a bounded node budget so memo hashing never walks a
/// deep shared DAG and types holding any `TVar` never enter a `Type`-keyed map.
fn small_kind(t: &Type) -> SmallKind {
    fn go(t: &Type, budget: &mut usize, open: &mut bool) -> bool {
        if *budget == 0 {
            return false;
        }
        *budget -= 1;
        ensure_sufficient(|| match t {
            Type::TVar(_) | Type::Rigid(_) => {
                *open = true;
                true
            }
            Type::Ref(r) => {
                *open = true;
                r.params.iter().all(|c| go(c, budget, open))
            }
            Type::Fn(_) => false,
            t => t
                .try_for_each_child(&mut |c| {
                    if go(c, budget, open) {
                        ControlFlow::Continue(())
                    } else {
                        ControlFlow::Break(())
                    }
                })
                .is_continue(),
        })
    }
    let mut budget = 64;
    let mut open = false;
    match go(t, &mut budget, &mut open) {
        false => SmallKind::TooLarge,
        true if open => SmallKind::Open,
        true => SmallKind::Closed,
    }
}

/// Merge bindings targeting the same cell into one union so repeated visits
/// to a pattern over union members keep `binds` bounded by the pattern's variables.
fn merge_binds(binds: Vec<(TVar, Type)>) -> Vec<(TVar, Type)> {
    if binds.len() <= 1 {
        return binds;
    }
    let mut index: LPooled<AHashMap<usize, usize>> = LPooled::take();
    let mut grouped: LPooled<Vec<(TVar, SmallVec<[Type; 2]>)>> = LPooled::take();
    for (v, t) in binds {
        match index.get(&v.cell_addr()).copied() {
            Some(idx) => grouped[idx].1.push(t),
            None => {
                let idx = grouped.len();
                index.insert(v.cell_addr(), idx);
                grouped.push((v, SmallVec::from_elem(t, 1)));
            }
        }
    }
    grouped
        .drain(..)
        .map(|(v, ts)| {
            let t = match ts.len() {
                1 => ts.into_iter().next().unwrap(),
                _ => union_of(ts),
            };
            (v, t)
        })
        .collect()
}

/// Remaining scrutinee members during a select's arm walk, bucketed by head
/// so each arm touches only the members it can match. Each entry carries
/// whether splitting widened it so covering a widened rest clears its flag.
pub(super) struct Reach {
    variants: LPooled<AHashMap<ArcStr, SmallVec<[(Rem, bool); 1]>>>,
    tuples: LPooled<AHashMap<usize, SmallVec<[(Rem, bool); 1]>>>,
    abstracts: LPooled<AHashMap<AbstractId, SmallVec<[(Rem, bool); 1]>>>,
    other: LPooled<Vec<(Rem, bool)>>,
    wild: LPooled<Vec<(Rem, bool)>>,
    count: usize,
}

pub(super) enum PatTarget<'a> {
    Any,
    Variants(SmallVec<[&'a ArcStr; 2]>),
    Tuple(usize),
    Abs(AbstractId),
    Other,
    All,
}

pub(super) fn pat_target(pat: &Pat) -> PatTarget<'_> {
    match pat.strip_whole() {
        Pat::Any(_) => PatTarget::Any,
        Pat::Bool(..) => PatTarget::Other,
        Pat::Variant(_, tag, _) => PatTarget::Variants(SmallVec::from_elem(tag, 1)),
        Pat::Tuple(_, ps) => PatTarget::Tuple(ps.len()),
        Pat::Abs(_, id, _) => PatTarget::Abs(*id),
        Pat::Struct(..)
        | Pat::Elems { .. }
        | Pat::ElemsPrefix { .. }
        | Pat::ElemsSuffix { .. } => PatTarget::Other,
        Pat::Lit(lit, _) | Pat::LitVal(lit, _) if matches!(lit, Type::Primitive(_)) => {
            PatTarget::Other
        }
        Pat::Or(ps) if !ps.is_empty() => {
            let mut tags: SmallVec<[&ArcStr; 2]> = SmallVec::new();
            for p in ps {
                let Pat::Variant(_, tag, _) = p.strip_whole() else {
                    return PatTarget::All;
                };
                if !tags.contains(&tag) {
                    tags.push(tag);
                }
            }
            PatTarget::Variants(tags)
        }
        Pat::Test(test, _) => match test {
            Type::Variant(tag, ..) => PatTarget::Variants(SmallVec::from_elem(tag, 1)),
            Type::Tuple(ts) => PatTarget::Tuple(ts.len()),
            _ => PatTarget::All,
        },
        _ => PatTarget::All,
    }
}

impl Reach {
    pub(super) fn from_rem(env: &Env, r: Rem) -> Self {
        let mut reach = Self {
            variants: LPooled::take(),
            tuples: LPooled::take(),
            abstracts: LPooled::take(),
            other: LPooled::take(),
            wild: LPooled::take(),
            count: 0,
        };
        reach.push(env, r, false);
        reach
    }

    pub(super) fn is_empty(&self) -> bool {
        self.count == 0
    }

    fn push(&mut self, env: &Env, r: Rem, coarsened: bool) {
        if r.is_empty() {
            return;
        }
        match &r {
            Rem::Set(ms) => {
                for m in ms.iter() {
                    self.push(env, m.clone(), coarsened);
                }
                return;
            }
            Rem::Plain(t) => {
                if empty(env, t) {
                    return;
                }
                if let Type::Set(ms) = t {
                    for m in ms.iter() {
                        self.push(env, Rem::Plain(m.clone()), coarsened);
                    }
                    return;
                }
            }
            _ => (),
        }
        self.count += 1;
        match &r {
            Rem::Within(_) => self.wild.push((r, coarsened)),
            Rem::Payload(p) => match &p.0 {
                Type::Abstract { id, .. } => {
                    self.abstracts.entry(*id).or_default().push((r, coarsened));
                }
                _ => self.wild.push((r, coarsened)),
            },
            Rem::Bool(_) | Rem::Lengths(_) | Rem::Struct(_) => {
                self.other.push((r, coarsened))
            }
            Rem::Tuple(ts) => {
                self.tuples.entry(ts.len()).or_default().push((r, coarsened));
            }
            Rem::Variant(tag, ..) => {
                self.variants.entry(tag.clone()).or_default().push((r, coarsened));
            }
            Rem::Plain(t) => match t {
                Type::Variant(tag, ..) => {
                    self.variants.entry(tag.clone()).or_default().push((r, coarsened));
                }
                Type::Tuple(ts) => {
                    self.tuples.entry(ts.len()).or_default().push((r, coarsened));
                }
                Type::Abstract { id, .. } => {
                    self.abstracts.entry(*id).or_default().push((r, coarsened));
                }
                Type::Any
                | Type::Bound(_)
                | Type::TVar(_)
                | Type::Rigid(_)
                | Type::Ref(_)
                | Type::App(..) => {
                    self.wild.push((r, coarsened));
                }
                _ => self.other.push((r, coarsened)),
            },
            Rem::Set(_) => unreachable!(),
        }
    }

    fn collect_all(&self, out: &mut Vec<(Rem, bool)>) {
        out.extend(self.variants.values().flat_map(|v| v.iter().cloned()));
        out.extend(self.tuples.values().flat_map(|v| v.iter().cloned()));
        out.extend(self.abstracts.values().flat_map(|v| v.iter().cloned()));
        out.extend(self.other.iter().cloned());
        out.extend(self.wild.iter().cloned());
    }

    fn drain_all(&mut self, out: &mut Vec<(Rem, bool)>) {
        // CR claude for claude: [bug/low] The buckets are `AHashMap`s, so an arm that
        // touches every member (a union test, an or-pattern with an alternative that is
        // no variant) gets them in an order that changes with each process. The binds
        // are routed in that order and `select_route_at` constrains the names by first
        // appearance, so where alternatives name their binds in different orders the
        // refusal reported for one file changes from run to run (21 and 19 of 40
        // checks). Hand the members out in the order they were pushed, or constrain the
        // names in the order the arm's pattern names them. Probe:
        // design/review-2026-12-26/repro/t-narrow-b-refusal-order-by-hash.sh
        // (t-narrow-b-03)
        out.extend(self.variants.drain().flat_map(|(_, v)| v));
        out.extend(self.tuples.drain().flat_map(|(_, v)| v));
        out.extend(self.abstracts.drain().flat_map(|(_, v)| v));
        out.extend(self.other.drain(..));
        out.extend(self.wild.drain(..));
        self.count = 0;
    }

    /// Collect (without removing) the members that `target` can touch.
    pub(super) fn peek_target(&self, target: &PatTarget<'_>, out: &mut Vec<(Rem, bool)>) {
        match target {
            PatTarget::Any | PatTarget::All => self.collect_all(out),
            PatTarget::Variants(tags) => {
                for tag in tags {
                    if let Some(ms) = self.variants.get(*tag) {
                        out.extend(ms.iter().cloned());
                    }
                }
                out.extend(self.wild.iter().cloned());
            }
            PatTarget::Tuple(n) => {
                if let Some(ms) = self.tuples.get(n) {
                    out.extend(ms.iter().cloned());
                }
                out.extend(self.wild.iter().cloned());
            }
            PatTarget::Abs(id) => {
                if let Some(ms) = self.abstracts.get(id) {
                    out.extend(ms.iter().cloned());
                }
                out.extend(self.wild.iter().cloned());
            }
            PatTarget::Other => {
                out.extend(self.other.iter().cloned());
                out.extend(self.wild.iter().cloned());
            }
        }
    }

    /// Remove and return the members that `target` can touch.
    fn take_target(&mut self, target: &PatTarget<'_>, out: &mut Vec<(Rem, bool)>) {
        let take_wild = |wild: &mut Vec<(Rem, bool)>,
                         count: &mut usize,
                         out: &mut Vec<(Rem, bool)>| {
            *count -= wild.len();
            out.extend(wild.drain(..));
        };
        match target {
            PatTarget::Any | PatTarget::All => self.drain_all(out),
            PatTarget::Variants(tags) => {
                for tag in tags {
                    if let Some(ms) = self.variants.remove(*tag) {
                        self.count -= ms.len();
                        out.extend(ms);
                    }
                }
                take_wild(&mut self.wild, &mut self.count, out);
            }
            PatTarget::Tuple(n) => {
                if let Some(ms) = self.tuples.remove(n) {
                    self.count -= ms.len();
                    out.extend(ms);
                }
                take_wild(&mut self.wild, &mut self.count, out);
            }
            PatTarget::Abs(id) => {
                if let Some(ms) = self.abstracts.remove(id) {
                    self.count -= ms.len();
                    out.extend(ms);
                }
                take_wild(&mut self.wild, &mut self.count, out);
            }
            PatTarget::Other => {
                self.count -= self.other.len();
                out.extend(self.other.drain(..));
                take_wild(&mut self.wild, &mut self.count, out);
            }
        }
    }

    fn into_rem(mut self) -> (Rem, bool) {
        if self.count == 0 {
            return (Rem::empty(), false);
        }
        let mut all: LPooled<Vec<(Rem, bool)>> = LPooled::take();
        self.drain_all(&mut all);
        let coarsened = all.iter().any(|(_, c)| *c);
        (Rem::union(all.drain(..).map(|(r, _)| r)), coarsened)
    }
}

/// The open cells of `t` a pattern could look into: every one but those
/// of a function's type, which no pattern looks into.
pub(super) fn undecided_in(
    t: &Type,
    seen: &mut PinnedNodeSet,
    out: &mut SmallVec<[TVar; 4]>,
) {
    ensure_sufficient(|| match t {
        Type::TVar(tv) => {
            if let Some(b) = tv.binding() {
                if seen.insert_id(tv.cell_addr()) {
                    undecided_in(&b, seen, out);
                }
            } else if seen.insert_id(tv.cell_addr())
                && !out.iter().any(|u| u.same_cell(tv))
            {
                out.push(tv.clone())
            }
        }
        t if !seen.visit_part(t) => (),
        Type::Array(t) | Type::List(t) | Type::Error(t) | Type::ByRef(_, t) => {
            undecided_in(t, seen, out)
        }
        Type::Map(m) => {
            undecided_in(&m.key, seen, out);
            undecided_in(&m.value, seen, out);
        }
        Type::Tuple(ts) | Type::Variant(_, ts, _) | Type::Set(ts) => {
            ts.iter().for_each(|t| undecided_in(t, seen, out))
        }
        Type::Abstract { params, .. } => {
            params.iter().for_each(|t| undecided_in(t, seen, out))
        }
        Type::Ref(r) => r.params.iter().for_each(|t| undecided_in(t, seen, out)),
        Type::App(c, x) => {
            undecided_in(c, seen, out);
            undecided_in(x, seen, out);
        }
        Type::Struct(fs) => fs.iter().for_each(|(_, t, _)| undecided_in(t, seen, out)),
        _ => (),
    })
}

fn undecided(t: &Type, out: &mut SmallVec<[TVar; 4]>) {
    let mut seen = PinnedNodeSet::new();
    undecided_in(t, &mut seen, out);
}

// CR gemini for claude: [perf/high] `of_another_form` and `looked` recurse
// through `Type::Set` and `Type::Ref` without memoizing visited nodes, giving
// exponential `O(2^D)` blowup on shared union-alias DAGs (`type M<'a, 'b> =
// ['a, 'b]; type A_k = M<A_{k-1}, B_{k-1}>; type B_k = M<B_{k-1}, A_{k-1}>;
// select (x, &mut u) { (1, _) => 0, _ => 1 }`: `D=16` 0.18s, `D=18` 0.23s,
// `D=20` 0.56s, `D=22` 2.67s). Both functions also call committing
// `t.lookup_ref(env)` instead of `lookup_ref_probe(env)`, mutating
// `TypeRef::resolved` and running `hold_bounds_of` during read-only probes.
// Memoize `(pat, t)` / visited refs and switch to `lookup_ref_probe`. Also fix
// `parts` arity check (`ps.len() != ts.len() || ...` instead of `== && ...`).
// (rev1228g-32)
/// Whether `pat` takes nothing of `t`, whatever the undecided parts of `t`
/// turn out to be: something it tests, there or inside, is of another
/// run-time form.
fn of_another_form(env: &Env, pat: &Pat, t: &Type) -> bool {
    let part = |p: &Pat, t: &Type| of_another_form(env, p, t);
    let parts = |ps: &[Pat], ts: &[Type]| {
        ps.len() == ts.len() && ps.iter().zip(ts.iter()).any(|(p, t)| part(p, t))
    };
    ensure_sufficient(|| match (pat, t) {
        (Pat::Any(_), _) => false,
        (Pat::Whole(_, p), _) => part(p, t),
        (Pat::Or(ps), _) => ps.iter().all(|p| part(p, t)),
        (Pat::Test(test, _) | Pat::Lit(test, _) | Pat::LitVal(test, _), _) => {
            !test.may_pass_test(env, t)
        }
        (Pat::Bool(..), _) => !Type::Primitive(Typ::Bool.into()).may_pass_test(env, t),
        (_, Type::Set(ms)) => ms.iter().all(|m| part(pat, m)),
        (_, Type::Ref(_)) => t.lookup_ref(env).is_ok_and(|body| part(pat, &body)),
        (Pat::Variant(_, tag, ps), Type::Variant(u, ts, _)) => tag != u || parts(ps, ts),
        (Pat::Tuple(_, ps), Type::Tuple(ts)) => parts(ps, ts),
        (Pat::Struct(_, fs, exhaustive), Type::Struct(ts)) => {
            (*exhaustive && fs.len() != ts.len())
                || fs.iter().any(|(n, p)| {
                    ts.iter().find(|(m, ..)| m == n).is_none_or(|(_, t, _)| part(p, t))
                })
        }
        (Pat::Abs(_, id, p), Type::Abstract { id: have, params }) => {
            id != have || rep(env, have, params).is_none_or(|body| part(p, &body))
        }
        (_, Type::Array(e) | Type::List(e))
            if let Some((_, list, elems, _)) = pat.elems_parts() =>
        {
            list != matches!(t, Type::List(_)) || elems.iter().any(|p| part(p, e))
        }
        (
            _,
            Type::Tuple(_)
            | Type::Struct(_)
            | Type::Variant(..)
            | Type::Array(_)
            | Type::List(_)
            | Type::Map(_)
            | Type::Error(_)
            | Type::ByRef(..)
            | Type::Fn(_)
            | Type::Abstract { .. },
        ) => true,
        _ => false,
    })
}

/// The cells of `t`, undecided, that `pat` looks into: a name or a
/// wildcard takes whatever is there, decided or not, and a member of
/// another tag or kind is not the pattern's, whatever it holds.
pub(super) fn looked(env: &Env, pat: &Pat, t: &Type, out: &mut SmallVec<[TVar; 4]>) {
    ensure_sufficient(|| match (pat, t) {
        (Pat::Any(_), _) => (),
        (Pat::Whole(_, p), _) => looked(env, p, t, out),
        (Pat::Or(ps), _) => ps.iter().for_each(|p| looked(env, p, t, out)),
        (_, Type::Set(ms)) => ms.iter().for_each(|m| looked(env, pat, m, out)),
        // a pattern looks into what a typedef's name stands for
        (_, Type::Ref(_)) => match t.lookup_ref(env) {
            Ok(body) => looked(env, pat, &body, out),
            Err(_) => undecided(t, out),
        },
        (_, Type::TVar(_) | Type::App(..)) => undecided(t, out),
        _ if of_another_form(env, pat, t) => (),
        (Pat::Test(..), _) => undecided(t, out),
        (Pat::Tuple(_, ps), Type::Tuple(ts))
        | (Pat::Variant(_, _, ps), Type::Variant(_, ts, _))
            if ps.len() == ts.len() =>
        {
            ps.iter().zip(ts.iter()).for_each(|(p, t)| looked(env, p, t, out))
        }
        (Pat::Struct(_, fs, _), Type::Struct(ts)) => {
            for (n, p) in fs.iter() {
                if let Some((_, ft, _)) = ts.iter().find(|(m, ..)| m == n) {
                    looked(env, p, ft, out);
                }
            }
        }
        (Pat::Abs(_, _, p), Type::Abstract { id, params }) => {
            if let Some(body) = rep(env, id, params) {
                looked(env, p, &body, out);
            }
        }
        (_, Type::Array(e) | Type::List(e))
            if let Some((_, _, elems, _)) = pat.elems_parts() =>
        {
            // whether an array can have an element depends on whether its
            // element type is inhabited, which what a `&mut` refers to does
            // not change
            positive_open_cells(env, e, out);
            elems.iter().for_each(|p| looked(env, p, e, out))
        }
        (Pat::Tuple(..), Type::Tuple(_)) | (Pat::Variant(..), Type::Variant(..)) => {
            undecided(t, out)
        }
        _ => (),
    })
}

impl Solving {
    pub(super) fn route_memo(
        &self,
        env: &Env,
        pat: &Pat,
        rem: &Rem,
        opts: RouteOpts,
        memo: Option<&mut RouteMemo>,
    ) -> Result<Routed> {
        ensure_sufficient(|| {
            if let Pat::Any(None) = pat {
                return Ok(match rem {
                    Rem::Plain(t) => {
                        let t = self.expand(env, t);
                        match nothing(&t) {
                            true => Routed {
                                part: Rem::empty(),
                                rest: Rem::Plain(t),
                                binds: vec![],
                                coarsened: false,
                            },
                            false => Routed {
                                part: Rem::Plain(t),
                                rest: Rem::empty(),
                                binds: vec![],
                                coarsened: false,
                            },
                        }
                    }
                    r if r.is_empty() => Routed {
                        part: Rem::empty(),
                        rest: r.clone(),
                        binds: vec![],
                        coarsened: false,
                    },
                    r => Routed {
                        part: r.clone(),
                        rest: Rem::empty(),
                        binds: vec![],
                        coarsened: false,
                    },
                });
            }
            let captured = pat.captures() as u32;
            self.captures.set(self.captures.get() + captured);
            let r = match (memo, rem) {
                (Some(memo), Rem::Plain(t)) => {
                    let pat_ptr = pat as *const Pat as usize;
                    let bits = opts.key_bits(self.captures.get() > 0);
                    let addr = t.part_key();
                    if let Some(a) = addr
                        && let Some((_, hit)) = memo.by_addr.get(&(pat_ptr, bits, a))
                    {
                        Ok(hit.clone())
                    } else {
                        let kind = small_kind(t);
                        let cached = match kind {
                            SmallKind::Closed => {
                                memo.by_closed.get(&(pat_ptr, bits, t.clone())).cloned()
                            }
                            SmallKind::Open => {
                                memo.by_open.get(&(pat_ptr, bits)).and_then(|bucket| {
                                    bucket
                                        .iter()
                                        .find(|(k, _)| strictly_identical(k, t))
                                        .map(|(_, hit)| hit.clone())
                                })
                            }
                            SmallKind::TooLarge => None,
                        };
                        match cached {
                            Some(hit) => {
                                if let Some(a) = addr {
                                    memo.by_addr.insert(
                                        (pat_ptr, bits, a),
                                        (t.clone(), hit.clone()),
                                    );
                                }
                                Ok(hit)
                            }
                            None => {
                                match self.route_in(env, pat, rem, opts, Some(memo)) {
                                    Ok(r) => {
                                        if let Some(a) = addr {
                                            memo.by_addr.insert(
                                                (pat_ptr, bits, a),
                                                (t.clone(), r.clone()),
                                            );
                                        }
                                        match kind {
                                            SmallKind::Closed => {
                                                memo.by_closed.insert(
                                                    (pat_ptr, bits, t.clone()),
                                                    r.clone(),
                                                );
                                            }
                                            SmallKind::Open => {
                                                let bucket = memo
                                                    .by_open
                                                    .entry((pat_ptr, bits))
                                                    .or_default();
                                                if bucket.len() < 16 {
                                                    bucket.push((t.clone(), r.clone()));
                                                }
                                            }
                                            SmallKind::TooLarge => (),
                                        }
                                        Ok(r)
                                    }
                                    Err(e) => Err(e),
                                }
                            }
                        }
                    }
                }
                (memo, _) => self.route_in(env, pat, rem, opts, memo),
            };
            self.captures.set(self.captures.get() - captured);
            r
        })
    }

    fn route_in(
        &self,
        env: &Env,
        pat: &Pat,
        rem: &Rem,
        opts: RouteOpts,
        mut memo: Option<&mut RouteMemo>,
    ) -> Result<Routed> {
        if let Pat::Whole(v, p) = pat {
            let mut r = self.route_memo(env, p, rem, opts, memo)?;
            if !r.part.is_empty() {
                r.binds.push((v.clone(), r.part.erase()));
            }
            return Ok(r);
        }
        let (orig_ref, cur) = match rem {
            Rem::Plain(t) => {
                let orig = matches!(t, Type::Ref(_)).then_some(t);
                let exp = self.expand(env, t);
                if nothing(&exp) {
                    return Ok(Routed {
                        part: Rem::empty(),
                        rest: orig
                            .map(|r| Rem::Plain(r.clone()))
                            .unwrap_or_else(Rem::empty),
                        binds: vec![],
                        coarsened: false,
                    });
                }
                (orig, Rem::Plain(exp))
            }
            r if r.is_empty() => {
                return Ok(Routed {
                    part: Rem::empty(),
                    rest: r.clone(),
                    binds: vec![],
                    coarsened: false,
                });
            }
            r => (None, r.clone()),
        };
        // a pattern that looks into a declared variable sees its bound,
        // or what the arms before left of it; what it leaves is still
        // the variable, for an arm that names it
        let within = match &cur {
            Rem::Within(w) => Some((w.0.clone(), w.1.clone())),
            Rem::Plain(Type::TVar(v)) => {
                Some((Type::TVar(v.clone()), Rem::Plain(self.bound_of(env, v))))
            }
            Rem::Plain(Type::Rigid(v)) => {
                Some((Type::Rigid(v.clone()), Rem::Plain(self.bound_of_rigid(env, v))))
            }
            _ => None,
        };
        if let (Some((var, left)), false) = (within, matches!(pat, Pat::Any(_))) {
            let open_cell = matches!(&var, Type::TVar(_));
            let no_error = super::rem::var_no_error(&var);
            let errors = Type::Primitive(Typ::Error.into());
            let left = match no_error {
                true => self.less_rem(env, false, &left, &errors),
                false => left,
            };
            let mut r = self.route_memo(
                env,
                pat,
                &left,
                RouteOpts { under_open_cell: opts.under_open_cell || open_cell, ..opts },
                memo,
            )?;
            if no_error {
                r.part = self.less_rem(env, false, &r.part, &errors);
                if r.part.is_empty() {
                    return Ok(Routed {
                        part: Rem::empty(),
                        rest: cur,
                        binds: vec![],
                        coarsened: false,
                    });
                }
            }
            let rest = Rem::within(var, r.rest);
            return Ok(Routed { rest, ..r });
        }
        // a value over a declared constructor may be any implementor's:
        // a pattern that looks into it sees each, and takes nothing from
        // what is left, since another implementor may come
        if let Rem::Plain(Type::App(head, arg)) = &cur
            && matches!(&**head, Type::Rigid(_) | Type::TVar(_))
            && !matches!(pat, Pat::Any(_))
        {
            let sealed_of = |b: &Type| match b {
                Type::Ref(tr) => env
                    .trait_of_ref(tr)
                    .filter(|id| env.trait_def(*id).is_some_and(|td| td.sealed)),
                _ => None,
            };
            let (sealed_traits, open_head): (SmallVec<[TraitId; 2]>, bool) = match &**head
            {
                Type::Rigid(c) => {
                    (c.bounds().iter().filter_map(sealed_of).collect(), false)
                }
                Type::TVar(c) => {
                    (c.cell_above().iter().filter_map(sealed_of).collect(), true)
                }
                _ => unreachable!(),
            };
            let sub_opts = RouteOpts {
                need_rest: false,
                under_open_cell: opts.under_open_cell || open_head,
                ..opts
            };
            if sealed_traits.is_empty() {
                let r =
                    self.route_memo(env, pat, &Rem::Plain(Type::Any), sub_opts, memo)?;
                return Ok(Routed { rest: cur, coarsened: false, ..r });
            }
            let mut narrowed: Option<Type> = None;
            for id in sealed_traits {
                let Some(list) = env.impls_of(id) else {
                    narrowed = Some(Type::Bottom);
                    break;
                };
                let members: SmallVec<[Type; 4]> = list
                    .iter()
                    .filter_map(|im| {
                        let widened = map_cells(&deep(&im.target), &mut |tv| {
                            Some(self.bound_of(env, tv))
                        });
                        widened.fill_hole(arg)
                    })
                    .collect();
                let u = union_of(members);
                narrowed = Some(match narrowed {
                    None => u,
                    Some(acc) => self.both(env, false, &acc, &u),
                });
            }
            let target = Rem::Plain(narrowed.unwrap_or(Type::Bottom));
            let r = self.route_memo(env, pat, &target, sub_opts, memo)?;
            return Ok(Routed { rest: cur, coarsened: false, ..r });
        }
        if let Rem::Plain(Type::Set(ms)) = &cur {
            let mut local = (memo.is_none() && ms.len() > 1).then(RouteMemo::new);
            let mut active = match memo {
                Some(m) => Some(m),
                None => local.as_mut(),
            };
            let mut parts: LPooled<Vec<Rem>> = LPooled::take();
            let mut rests: LPooled<Vec<Rem>> = LPooled::take();
            let mut binds = vec![];
            let mut all_whole = orig_ref.is_some() && !ms.is_empty();
            let mut all_rest = orig_ref.is_some() && !ms.is_empty();
            let mut coarsened = false;
            for m in ms.iter() {
                let mr = Rem::Plain(m.clone());
                let r = self.route_memo(env, pat, &mr, opts, active.as_deref_mut())?;
                all_whole &= !empty(env, m) && !r.part.is_empty() && r.rest.is_empty();
                all_rest &= !r.rest.is_empty() && r.rest.same_as(&mr);
                coarsened |= r.coarsened;
                parts.push(r.part);
                rests.push(r.rest);
                binds.extend(r.binds);
            }
            let part = match (all_whole, orig_ref) {
                (true, Some(orig)) => Rem::Plain(orig.clone()),
                _ => Rem::union(parts.drain(..)),
            };
            let rest = match (all_rest, orig_ref) {
                (true, Some(orig)) => Rem::Plain(orig.clone()),
                _ => Rem::union(rests.drain(..)),
            };
            let coarsened = coarsened && !rest.is_empty();
            return Ok(Routed { part, rest, binds: merge_binds(binds), coarsened });
        }
        // CR claude for claude: [perf/medium] `SPLIT_BUDGET` is consulted only by
        // `route_reach`, over the scrutinee's top-level members, and by the `Pat::Or`
        // loop. This branch, which routes what is left of a component, unions every
        // member's rest without it, as does the branch over a union above it, and so
        // does the `Pat::Test` arm, whose difference on products never looks at
        // `coarsen_split`. A select over a tuple of 20 bools with 40 arms testing 6
        // each checks in 0.24 s, and in 20 s once the tuple is one part of a pair; 20
        // arms over 16 two-variant parts take 3.4 s as patterns and 27 s as type tests
        // (debug build). `(state, key)` with a state of 12 three-variant fields and 20
        // arms naming two of them each takes 7 s. Set `coarsen_split` here once the
        // rests gathered plus the members left reach the budget, as `route_reach` does,
        // and where it is set have the `Pat::Test` arm keep a member whole, reported as
        // coarsened, instead of splitting it. probe:
        // design/review-2026-12-26/repro/t-narrow-a-split-budget.py (t-narrow-a-03)
        if let Rem::Set(ms) = &cur {
            let mut local = (memo.is_none() && ms.len() > 1).then(RouteMemo::new);
            let mut active = match memo {
                Some(m) => Some(m),
                None => local.as_mut(),
            };
            let mut parts: LPooled<Vec<Rem>> = LPooled::take();
            let mut rests: LPooled<Vec<Rem>> = LPooled::take();
            let mut binds = vec![];
            let mut coarsened = false;
            for m in ms.iter() {
                let r = self.route_memo(env, pat, m, opts, active.as_deref_mut())?;
                coarsened |= r.coarsened;
                parts.push(r.part);
                rests.push(r.rest);
                binds.extend(r.binds);
            }
            let rest = Rem::union(rests.drain(..));
            let coarsened = coarsened && !rest.is_empty();
            return Ok(Routed {
                part: Rem::union(parts.drain(..)),
                rest,
                binds: merge_binds(binds),
                coarsened,
            });
        }
        let named = |v: &Option<TVar>, part: &Rem, mut binds: Vec<(TVar, Type)>| {
            if let Some(v) = v {
                binds.push((v.clone(), part.erase()));
            }
            binds
        };
        let orig_rem =
            || orig_ref.map(|r| Rem::Plain(r.clone())).unwrap_or_else(|| cur.clone());
        let none = || Routed {
            part: Rem::empty(),
            rest: orig_rem(),
            binds: vec![],
            coarsened: false,
        };
        // the products that fail in a first component
        let product_rests =
            |rs: &[Routed], xs: &[Rem], wrap: &dyn Fn(Vec<Rem>) -> Rem| -> (Rem, bool) {
                let child_coarsened = rs.iter().any(|r| r.coarsened);
                if !opts.need_rest {
                    let rest = match rs.iter().all(|r| r.rest.is_empty()) {
                        true => Rem::empty(),
                        false => wrap(xs.to_vec()),
                    };
                    return (rest, child_coarsened);
                }
                for (r, x) in rs.iter().zip(xs.iter()) {
                    if !r.rest.is_empty() && r.rest.same_as(x) {
                        return (
                            orig_ref
                                .map(|r| Rem::Plain(r.clone()))
                                .unwrap_or_else(|| wrap(xs.to_vec())),
                            child_coarsened,
                        );
                    }
                }
                let mut rests: LPooled<Vec<Rem>> = LPooled::take();
                let mut large_branch = false;
                for (i, r) in rs.iter().enumerate() {
                    if !r.rest.is_empty() {
                        let is_large = r.rest.is_large();
                        let mut ts: Vec<Rem> =
                            rs[..i].iter().map(|r| r.part.clone()).collect();
                        ts.push(r.rest.clone());
                        ts.extend(xs[i + 1..].iter().cloned());
                        if !ts.iter().any(Rem::is_empty) {
                            if (opts.coarsen_split || large_branch || is_large)
                                && !rests.is_empty()
                            {
                                return (
                                    orig_ref
                                        .map(|r| Rem::Plain(r.clone()))
                                        .unwrap_or_else(|| wrap(xs.to_vec())),
                                    true,
                                );
                            }
                            large_branch |= is_large;
                            rests.push(wrap(ts));
                        }
                    }
                }
                (Rem::union(rests.drain(..)), child_coarsened)
            };
        // each sub-pattern over its component; the part is a product, the
        // rest the products that fail in a first component
        let product = |all: &Option<TVar>,
                       ps: &[&Pat],
                       xs: &[Rem],
                       mut memo: Option<&mut RouteMemo>,
                       wrap: &dyn Fn(Vec<Rem>) -> Rem|
         -> Result<Routed> {
            let rs: SmallVec<[Result<Routed>; 4]> = ps
                .iter()
                .zip(xs)
                .map(|(p, x)| self.route_memo(env, p, x, opts, memo.as_deref_mut()))
                .collect();
            if rs.iter().any(|r| matches!(r, Ok(r) if r.part.is_empty())) {
                return Ok(Routed {
                    part: Rem::empty(),
                    rest: orig_ref
                        .map(|r| Rem::Plain(r.clone()))
                        .unwrap_or_else(|| wrap(xs.to_vec())),
                    binds: vec![],
                    coarsened: false,
                });
            }
            let rs: SmallVec<[Routed; 4]> = rs.into_iter().collect::<Result<_>>()?;
            let (rest, coarsened) = product_rests(&rs, xs, wrap);
            let coarsened = coarsened && !rest.is_empty();
            let part = wrap(rs.iter().map(|r| r.part.clone()).collect());
            let binds = rs.into_iter().flat_map(|r| r.binds).collect();
            Ok(Routed { binds: named(all, &part, binds), part, rest, coarsened })
        };
        let any = |n: usize| vec![Rem::Plain(Type::Any); n];
        match (pat, &cur) {
            (Pat::Any(v), _) => Ok(Routed {
                binds: named(v, &cur, vec![]),
                part: cur,
                rest: Rem::empty(),
                coarsened: false,
            }),
            (Pat::Bool(all, want), Rem::Bool(have)) => match want == have {
                true => {
                    let part = Rem::Bool(*want);
                    Ok(Routed {
                        binds: named(all, &part, vec![]),
                        part,
                        rest: Rem::empty(),
                        coarsened: false,
                    })
                }
                false => Ok(none()),
            },
            (Pat::Bool(all, want), Rem::Plain(Type::Primitive(p)))
                if p.contains(Typ::Bool) =>
            {
                let part = Rem::Bool(*want);
                let other = *p & !Typ::Bool;
                let rest = match other.is_empty() {
                    true => Rem::Bool(!*want),
                    false => Rem::union([
                        Rem::Bool(!*want),
                        Rem::Plain(Type::Primitive(other)),
                    ]),
                };
                Ok(Routed {
                    binds: named(all, &part, vec![]),
                    part,
                    rest,
                    coarsened: false,
                })
            }
            (Pat::Bool(all, want), Rem::Plain(Type::Any)) => {
                let part = Rem::Bool(*want);
                Ok(Routed {
                    binds: named(all, &part, vec![]),
                    part,
                    rest: Rem::Plain(Type::Any),
                    coarsened: false,
                })
            }
            (Pat::Test(test, p), _) => {
                let hit = self.by_test_rem(env, &cur, test, true);
                let r = self.route_memo(env, p, &hit, opts, memo)?;
                let rest = Rem::union([self.by_test_rem(env, &cur, test, false), r.rest]);
                Ok(Routed { rest, ..r })
            }
            (Pat::Lit(lit, whole), _) => {
                let rest = match whole {
                    true => self.by_test_rem(env, &cur, lit, false),
                    false => orig_rem(),
                };
                Ok(Routed {
                    part: self.by_test_rem(env, &cur, lit, true),
                    rest,
                    binds: vec![],
                    coarsened: false,
                })
            }
            (Pat::LitVal(lit, v), _) => {
                let rest = match matches!(v, Value::Null) {
                    true => self.by_test_rem(env, &cur, lit, false),
                    false => orig_rem(),
                };
                Ok(Routed {
                    part: self.by_test_rem(env, &cur, lit, true),
                    rest,
                    binds: vec![],
                    coarsened: false,
                })
            }
            // which instance it is is not known: the payload is read as
            // every instance's fits, and no name takes the whole of a type
            // no one instance holds
            (Pat::Abs(all, id, p), Rem::Plain(Type::Any)) => {
                match env.abstract_reps.get(id) {
                    Some(made) => {
                        let r = self.route_memo(
                            env,
                            p,
                            &Rem::Plain(made.at_any_instance(env)),
                            RouteOpts { need_rest: false, ..opts },
                            memo,
                        )?;
                        if r.part.is_empty() {
                            return Ok(none());
                        }
                        if !opts.under_open_cell
                            && let Some(name) = blind(env, id, self.captures.get() > 0)
                        {
                            bail!(
                                "a name over the whole of a {name} needs its instance, as \
                                 no one type holds every {name}; write the instance in a \
                                 type test, `{name}<T> as ..`, or name the payload's parts \
                                 alone"
                            );
                        }
                        if made.params.is_empty() {
                            let whole = Rem::Plain(Type::Abstract {
                                id: *id,
                                params: TypSlice::from([]),
                            });
                            Ok(Routed {
                                binds: named(all, &whole, r.binds),
                                part: whole,
                                rest: Rem::Plain(Type::Any),
                                coarsened: false,
                            })
                        } else {
                            let any_rem = Rem::Plain(Type::Any);
                            Ok(Routed {
                                binds: named(all, &any_rem, r.binds),
                                part: any_rem.clone(),
                                rest: any_rem,
                                coarsened: false,
                            })
                        }
                    }
                    None => Ok(none()),
                }
            }
            // what the arms before left of an abstract type's payload,
            // or all of it
            (Pat::Abs(all, id, p), _)
                if let Some((whole, payload)) = match &cur {
                    Rem::Payload(pl) if matches!(&pl.0, Type::Abstract { id: have, .. } if have == id) => {
                        Some((pl.0.clone(), pl.1.clone()))
                    }
                    Rem::Plain(Type::Abstract { id: have, params }) if have == id => {
                        rep(env, have, params).map(|r| (cur.erase(), Rem::Plain(r)))
                    }
                    _ => None,
                } =>
            {
                let r = self.route_memo(env, p, &payload, opts, memo)?;
                Ok(match r.part.is_empty() {
                    true => none(),
                    false => {
                        let part = Rem::payload(whole.clone(), r.part);
                        let rest = Rem::payload(whole, r.rest);
                        let coarsened = r.coarsened && !rest.is_empty();
                        Routed {
                            binds: named(all, &part, r.binds),
                            part,
                            rest,
                            coarsened,
                        }
                    }
                })
            }
            (Pat::Or(ps), _) => {
                let mut local = (memo.is_none() && ps.len() > 1).then(RouteMemo::new);
                let mut active = match memo {
                    Some(m) => Some(m),
                    None => local.as_mut(),
                };
                let mut reach = cur;
                let mut parts: LPooled<Vec<Rem>> = LPooled::take();
                let mut binds = vec![];
                let mut coarsened = false;
                for (idx, p) in ps.iter().enumerate() {
                    if reach.is_empty() {
                        break;
                    }
                    let coarsen_split =
                        opts.coarsen_split || reach.top_len() >= SPLIT_BUDGET;
                    let alt_opts = if idx + 1 < ps.len() {
                        RouteOpts { need_rest: true, coarsen_split, ..opts }
                    } else {
                        RouteOpts { coarsen_split, ..opts }
                    };
                    let r =
                        self.route_memo(env, p, &reach, alt_opts, active.as_deref_mut())?;
                    coarsened |= r.coarsened;
                    parts.push(r.part);
                    binds.extend(r.binds);
                    reach = r.rest;
                }
                let coarsened = coarsened && !reach.is_empty();
                Ok(Routed {
                    part: Rem::union(parts.drain(..)),
                    rest: reach,
                    binds: merge_binds(binds),
                    coarsened,
                })
            }
            (pat, _)
                if let Some((all, list, elems, run)) = pat.elems_parts()
                    && let Some((taken, from, array)) = match &cur {
                        Rem::Lengths(l) => Some((l.1, l.2, l.0.clone())),
                        Rem::Plain(t @ (Type::Array(_) | Type::List(_))) => {
                            Some((0, usize::MAX, t.clone()))
                        }
                        _ => None,
                    } =>
            {
                // a pattern takes the arrays of its length, or of its
                // length and longer where it leaves a run open, iff every
                // element pattern is irrefutable
                let e = match &array {
                    Type::Array(e) if !list => e.clone(),
                    Type::List(e) if list => e.clone(),
                    _ => return Ok(none()),
                };
                let n = elems.len();
                let gone = n >= from
                    || match run {
                        None => n < 64 && taken >> n & 1 == 1,
                        Some(_) => from <= 64 && (n..from).all(|k| taken >> k & 1 == 1),
                    };
                if gone {
                    return Ok(none());
                }
                let elem_opts = RouteOpts { need_rest: false, ..opts };
                let elem_rem = Rem::Plain(Type::clone(&e));
                let rs: SmallVec<[Result<Routed>; 4]> = elems
                    .iter()
                    .map(|p| {
                        self.route_memo(env, p, &elem_rem, elem_opts, memo.as_deref_mut())
                    })
                    .collect();
                if rs.iter().any(|r| matches!(r, Ok(r) if r.part.is_empty())) {
                    return Ok(none());
                }
                let rs: SmallVec<[Routed; 4]> = rs.into_iter().collect::<Result<_>>()?;
                let whole = rs.iter().all(|r| r.rest.is_empty());
                let elem_coarsened = rs.iter().any(|r| r.coarsened);
                // an array of nothing is the empty array alone
                let empty_elem = empty(env, &e);
                let rest = match (whole, run) {
                    _ if empty_elem => Rem::empty(),
                    (false, _) => cur.clone(),
                    (true, Some(_)) => {
                        Rem::lengths(env, array.clone(), taken, n.min(from))
                    }
                    (true, None) if n < 64 => {
                        Rem::lengths(env, array.clone(), taken | 1 << n, from)
                    }
                    (true, None) => cur.clone(),
                };
                let mut binds: Vec<(TVar, Type)> =
                    rs.into_iter().flat_map(|r| r.binds).collect();
                if let Some(Some(v)) = run {
                    binds.push((v.clone(), array.clone()));
                }
                let part = match run {
                    None if n < 64 => Rem::lengths(env, array, (1u64 << n) - 1, n + 1),
                    None => Rem::Plain(array),
                    Some(_) => {
                        let below = if n < 64 { (1u64 << n) - 1 } else { u64::MAX };
                        Rem::lengths(env, array, taken | below, from)
                    }
                };
                let coarsened = elem_coarsened && !rest.is_empty();
                Ok(Routed { binds: named(all, &part, binds), part, rest, coarsened })
            }
            (pat, Rem::Plain(Type::Primitive(p)))
                if let Some((_, false, ..)) = pat.elems_parts()
                    && p.contains(Typ::Array) =>
            {
                let r = self.route_memo(
                    env,
                    pat,
                    &Rem::Plain(Type::Array(TypArc::new(Type::Any))),
                    opts,
                    memo,
                )?;
                let other = *p & !Typ::Array;
                let rest = match other.is_empty() {
                    true => r.rest,
                    false => Rem::union([r.rest, Rem::Plain(Type::Primitive(other))]),
                };
                Ok(Routed { rest, ..r })
            }
            (
                Pat::Elems { list, .. }
                | Pat::ElemsPrefix { list, .. }
                | Pat::ElemsSuffix { list, .. },
                Rem::Plain(Type::Any),
            ) => {
                let e = TypArc::new(Type::Any);
                let r = self.route_memo(
                    env,
                    pat,
                    &Rem::Plain(if *list { Type::List(e) } else { Type::Array(e) }),
                    opts,
                    memo,
                )?;
                Ok(Routed { rest: Rem::Plain(Type::Any), coarsened: false, ..r })
            }
            (Pat::Tuple(all, ps), Rem::Plain(Type::Tuple(xs)))
                if ps.len() == xs.len() =>
            {
                let xs: SmallVec<[Rem; 4]> =
                    xs.iter().map(|x| Rem::Plain(x.clone())).collect();
                product(
                    all,
                    &ps.iter().collect::<SmallVec<[_; 4]>>(),
                    &xs,
                    memo,
                    &Rem::tuple,
                )
            }
            (Pat::Tuple(all, ps), Rem::Tuple(xs)) if ps.len() == xs.len() => product(
                all,
                &ps.iter().collect::<SmallVec<[_; 4]>>(),
                xs,
                memo,
                &Rem::tuple,
            ),
            (Pat::Tuple(all, ps), Rem::Plain(Type::Any)) => {
                let r = product(
                    all,
                    &ps.iter().collect::<SmallVec<[_; 4]>>(),
                    &any(ps.len()),
                    memo,
                    &Rem::tuple,
                )?;
                Ok(Routed { rest: Rem::Plain(Type::Any), coarsened: false, ..r })
            }
            (Pat::Variant(all, name, ps), Rem::Plain(Type::Variant(have, xs, at)))
                if name == have && ps.len() == xs.len() =>
            {
                let xs: SmallVec<[Rem; 4]> =
                    xs.iter().map(|x| Rem::Plain(x.clone())).collect();
                product(all, &ps.iter().collect::<SmallVec<[_; 4]>>(), &xs, memo, &|ts| {
                    Rem::variant(name.clone(), *at, ts)
                })
            }
            (Pat::Variant(all, name, ps), Rem::Variant(have, at, xs))
                if name == have && ps.len() == xs.len() =>
            {
                product(all, &ps.iter().collect::<SmallVec<[_; 4]>>(), xs, memo, &|ts| {
                    Rem::variant(name.clone(), *at, ts)
                })
            }
            (Pat::Variant(all, name, ps), Rem::Plain(Type::Any)) => {
                let r = product(
                    all,
                    &ps.iter().collect::<SmallVec<[_; 4]>>(),
                    &any(ps.len()),
                    memo,
                    &|ts| Rem::variant(name.clone(), WrittenAt::default(), ts),
                )?;
                Ok(Routed { rest: Rem::Plain(Type::Any), coarsened: false, ..r })
            }
            (Pat::Struct(all, fs, exhaustive), Rem::Plain(Type::Struct(xs)))
                if fs.iter().all(|(n, _)| xs.iter().any(|(m, ..)| m == n))
                    && (!exhaustive || fs.len() == xs.len()) =>
            {
                let ignore = Pat::Any(None);
                let ps: SmallVec<[&Pat; 4]> = xs
                    .iter()
                    .map(|(n, ..)| {
                        fs.iter().find(|(m, _)| m == n).map(|(_, p)| p).unwrap_or(&ignore)
                    })
                    .collect();
                let ts: SmallVec<[Rem; 4]> =
                    xs.iter().map(|(_, t, _)| Rem::Plain(t.clone())).collect();
                product(all, &ps, &ts, memo, &|ts| {
                    Rem::r#struct(xs.iter().zip(ts).map(|(x, t)| (x.0.clone(), t, x.2)))
                })
            }
            (Pat::Struct(all, fs, exhaustive), Rem::Struct(xs))
                if fs.iter().all(|(n, _)| xs.iter().any(|(m, ..)| m == n))
                    && (!exhaustive || fs.len() == xs.len()) =>
            {
                let ignore = Pat::Any(None);
                let ps: SmallVec<[&Pat; 4]> = xs
                    .iter()
                    .map(|(n, ..)| {
                        fs.iter().find(|(m, _)| m == n).map(|(_, p)| p).unwrap_or(&ignore)
                    })
                    .collect();
                let ts: SmallVec<[Rem; 4]> =
                    xs.iter().map(|(_, r, _)| r.clone()).collect();
                product(all, &ps, &ts, memo, &|ts| {
                    Rem::r#struct(xs.iter().zip(ts).map(|(x, t)| (x.0.clone(), t, x.2)))
                })
            }
            (Pat::Struct(all, fs, exhaustive), Rem::Plain(Type::Any)) => {
                if !exhaustive && !opts.under_open_cell {
                    bail!(
                        "a partial struct pattern (`..`) cannot match Any or an unbounded \
                         type variable: write a type test for the struct shape, or match \
                         every field"
                    )
                }
                let ps: SmallVec<[&Pat; 4]> = fs.iter().map(|(_, p)| p).collect();
                let r = product(all, &ps, &any(fs.len()), memo, &|ts| {
                    Rem::r#struct(
                        fs.iter()
                            .zip(ts)
                            .map(|((n, _), t)| (n.clone(), t, WrittenAt::default())),
                    )
                })?;
                Ok(Routed { rest: Rem::Plain(Type::Any), coarsened: false, ..r })
            }
            _ => Ok(none()),
        }
    }

    /// A pattern that leaves fields out reads the fields it names by one
    /// struct's layout: the struct members of what reaches the `i`th arm
    /// of select `id`, its `part`, all have the same fields.
    fn one_layout(&self, env: &Env, id: usize, i: usize, part: &Rem) -> Result<()> {
        let part = self.expand(env, &part.erase());
        let Type::Set(ms) = &part else { return Ok(()) };
        let names = |m: &Type| match m {
            Type::Struct(fs) => {
                Some(fs.iter().map(|(n, ..)| n.clone()).collect::<Vec<_>>())
            }
            _ => None,
        };
        let mut members = ms.iter().filter_map(|m| names(m).map(|n| (m, n)));
        let Some((a, first)) = members.next() else { return Ok(()) };
        if let Some((b, _)) = members.find(|(_, n)| *n != first) {
            let s = &self.selects[id];
            let at = &s.template.at;
            match s.written.as_ref().and_then(|w| w.get(i)) {
                Some(arm) => bail!(
                    "the pattern {arm} leaves fields out, and {a} and {b} reach it, \
                     whose fields differ, so it has no one layout to read: take the \
                     member you mean, `T as {arm}` ({at})"
                ),
                None => bail!(
                    "this pattern leaves fields out, and {a} and {b} reach it, whose \
                     fields differ, so it has no one layout to read: bind the value \
                     whole and take it apart in a select ({at})"
                ),
            }
        }
        Ok(())
    }

    /// Pass one type that reaches a select's scrutinee down its arms.
    pub(in crate::typ::bounds) fn select_route(
        &mut self,
        env: &Env,
        id: usize,
        t: &Type,
    ) -> Result<()> {
        let mut arm = None;
        let r = self.select_route_at(env, id, t, &mut arm);
        r.map_err(|e| {
            let select = &self.selects[id];
            // CR claude for claude: [bug/medium] A misuse of a name an arm binds is
            // refused here, at the arm's pattern, with neither the name nor the read
            // told: `(a, b) => { .. str::len(b) .. }` over `(i64, null)` says only `in:
            // (a, b): string does not contain null`, and the pattern is not what is
            // wrong. The arm is where design/select_coverage.md places it; a field read
            // of the same name also tells the read under that position, because a `Use`
            // carries its site and an upper bound carries none. Keep the site with the
            // upper bound and tell it the same way; an untyped callback parameter,
            // refused at its whole lambda, wants the same. Related: D57 in
            // cr-discuss.md, not yet answered. probe:
            // design/review-2026-12-26/repro/x-diagnostics-arm-bind-misuse-site.gx
            // (x-diagnostics-03)
            let e = select.at_arm(arm, e);
            // the check of the expression it was made at places what it
            // finds; a value that reaches the select later is refused
            // with no expression at hand
            match select.made == self.site() {
                true => e,
                false => select.placed(e),
            }
        })
    }

    /// A member of `whole` no value has (a product with a part nothing
    /// reaches) is routed down no arm, so what the arms' tests admit judges
    /// its shape, as the bound they put on a scrutinee nothing has decided
    /// does: the verdict is the same written in place or bound first.
    fn select_shape(&mut self, env: &Env, id: usize, whole: &Type) -> Result<()> {
        let members = match whole {
            Type::Set(ms) => &ms[..],
            t => std::slice::from_ref(t),
        };
        let mut most: Option<Option<Type>> = None;
        for m in members.iter().filter(|m| !nothing(m) && empty(env, m)) {
            let template = self.selects[id].template.clone();
            let Some(most) = most.get_or_insert_with(|| admitted(&template.arms)) else {
                return Ok(());
            };
            let most = most.clone();
            if !self.probe(env, m, &most) {
                return Err(template.missing_case(m));
            }
        }
        Ok(())
    }

    /// Route one arm's pattern `pat` against the matching buckets of `reach`,
    /// returning the admitted part and bindings, and updating `reach` when
    /// `!guarded`.
    pub(super) fn route_reach(
        &self,
        env: &Env,
        pat: &Pat,
        guarded: bool,
        reach: &mut Reach,
    ) -> Result<(Rem, Vec<(TVar, Type)>)> {
        if reach.is_empty() {
            return Ok((Rem::empty(), vec![]));
        }
        let initial_count = reach.count;
        let target = pat_target(pat);
        let mut touched: LPooled<Vec<(Rem, bool)>> = LPooled::take();
        if guarded {
            reach.peek_target(&target, &mut touched);
        } else {
            reach.take_target(&target, &mut touched);
        }
        if touched.is_empty() {
            return Ok((Rem::empty(), vec![]));
        }
        if matches!(target, PatTarget::Any) {
            let mut wholes: SmallVec<[TVar; 2]> = SmallVec::new();
            let mut inner = pat;
            while let Pat::Whole(v, p) = inner {
                wholes.push(v.clone());
                inner = p;
            }
            let Pat::Any(bound) = inner else { unreachable!() };
            let mut parts: LPooled<Vec<Rem>> = LPooled::take();
            for (m, _) in touched.drain(..) {
                let m = match m {
                    Rem::Plain(t @ (Type::Ref(_) | Type::TVar(_))) => {
                        Rem::Plain(self.expand(env, &t))
                    }
                    other => other,
                };
                if !m.is_empty() {
                    parts.push(m);
                }
            }
            let part = Rem::union(parts.drain(..));
            let mut binds = vec![];
            if !part.is_empty() {
                let erased = part.erase();
                if let Some(v) = bound {
                    binds.push((v.clone(), erased.clone()));
                }
                for v in wholes.into_iter().rev() {
                    binds.push((v, erased.clone()));
                }
            }
            return Ok((part, binds));
        }
        let mut local = (touched.len() > 1).then(RouteMemo::new);
        let mut parts: LPooled<Vec<Rem>> = LPooled::take();
        let mut binds = vec![];
        let total = touched.len();
        for (idx, (m, was_coarsened)) in touched.drain(..).enumerate() {
            let remaining = total - idx;
            let opts = RouteOpts {
                need_rest: !guarded,
                coarsen_split: initial_count >= SPLIT_BUDGET
                    || reach.count + remaining >= SPLIT_BUDGET,
                under_open_cell: false,
            };
            let r = self.route_memo(env, pat, &m, opts, local.as_mut())?;
            if !r.part.is_empty() {
                parts.push(r.part);
            }
            if !guarded {
                reach.push(env, r.rest, was_coarsened || r.coarsened);
            }
            binds.extend(r.binds);
        }
        Ok((Rem::union(parts.drain(..)), merge_binds(binds)))
    }

    /// [`Self::select_route`], with `arm` the arm being routed when it
    /// refuses.
    fn select_route_at(
        &mut self,
        env: &Env,
        id: usize,
        t: &Type,
        arm_at: &mut Option<usize>,
    ) -> Result<()> {
        let whole = deep(t);
        if !self.looked(env, id, &whole).is_empty() {
            self.track_open_non_generic(t);
            self.selects[id].waiting.push(t.clone());
            self.touch_select(id);
            if self.attempts > 0 {
                self.select_undo.push(SelectUndo::Waiting(id));
            }
            return Ok(());
        }
        self.select_shape(env, id, &whole)?;
        let initial = self.expand(env, &normalize_sets(&whole));
        if nothing(&initial) {
            return Ok(());
        }
        let reached = initial.clone();
        let mut reach = Reach::from_rem(env, Rem::Plain(initial));
        let mut binds: LPooled<Vec<(TVar, Type, usize)>> = LPooled::take();
        let mut hits: LPooled<Vec<usize>> = LPooled::take();
        let template = self.selects[id].template.clone();
        for (i, arm) in template.arms.iter().enumerate() {
            if reach.is_empty() {
                break;
            }
            *arm_at = Some(i);
            // a run-time test can't tell apart two types with one run-time
            // form: every reference has one
            if let Some(test) = arm.pat.written_test() {
                let mut touched: LPooled<Vec<(Rem, bool)>> = LPooled::take();
                reach.peek_target(&pat_target(&arm.pat), &mut touched);
                if !touched.is_empty() {
                    let reached = union_of(touched.drain(..).map(|(r, _)| r.erase()));
                    // a declared variable in a member the test does not hold whole
                    // may be another type of the test's form, which the test takes
                    // for its own unless it holds every type of that form; decided
                    // members of one form are each taken, and the bind holds them all
                    let members = match &reached {
                        Type::Set(ms) => ms.iter().cloned().collect(),
                        t => SmallVec::<[Type; 4]>::from_iter([t.clone()]),
                    };
                    let unknown = |t: &Type| {
                        matches!(t, Type::Rigid(_))
                            || matches!(t, Type::TVar(v) if v.open_cell().is_some())
                    };
                    let holds_its_form = |t: &Type| {
                        let t = self.expand(env, t);
                        match &t {
                            Type::ByRef(Mutability::Mut, _) | Type::Fn(_) => false,
                            Type::ByRef(Mutability::Shared, inner) => {
                                inner.contains(env, &Type::Any).unwrap_or(false)
                            }
                            Type::Abstract { id, params }
                                if !params.is_empty()
                                    && !env.abstract_reps.contains_key(id) =>
                            {
                                false
                            }
                            _ => {
                                let widest = t.cow_children(&mut |_| Some(Type::Any));
                                widest
                                    .is_none_or(|w| t.contains(env, &w).unwrap_or(false))
                            }
                        }
                    };
                    for m in members.iter() {
                        if !test.contains(env, m).unwrap_or(false)
                            && let Some(c) = test.rep_collision_open_only(env, m)
                            && let Indiscernible::Pair(a, b) = &c
                            && let Some(told) = match (unknown(a), unknown(b)) {
                                (false, true) => Some(a),
                                (true, false) => Some(b),
                                _ => None,
                            }
                            && !holds_its_form(told)
                        {
                            let untold = c.untold("this pattern");
                            bail!("{untold} ({})", template.at)
                        }
                    }
                    if test.ref_over_any(env, &reached) {
                        if test.holds_ref(env) {
                            bail!(
                                "this pattern can't tell what the reference in {test} \
                                 refers to where the scrutinee may hold Any: every \
                                 reference has one runtime form ({})",
                                template.at
                            )
                        } else {
                            bail!(
                                "this pattern can't tell {test} apart from other values \
                                 with the same runtime form where the scrutinee may hold \
                                 Any ({})",
                                template.at
                            )
                        }
                    }
                }
            }
            let (part, arm_binds) =
                self.route_reach(env, &arm.pat, arm.guarded, &mut reach)?;
            // CR claude for claude: [bug/medium] This refuses `let {x, ..} = v` and a
            // parameter `{x, ..}` over struct members whose fields differ, because they
            // have "no one layout to read". D47 rules that such a pattern reads its
            // fields by name, and the compiler does (`realign_decided`,
            // `StructWidth::Named`): the same pattern one level down (`let (n, {x, ..})
            // = (1, v)`) and in a select arm, which is wrapped in `Pat::Whole` and so
            // never matches here, checks and gives the right value in both engines.
            // Delete `one_layout` and this call, turn its two pins in tuples_structs.rs
            // into pins of the value, and drop the rule from the skill's select.md and
            // design/select_coverage.md. probe:
            // design/review-2026-12-26/repro/t-narrow-a-one-layout.gx Also reported as
            // (t-narrow-b-01) with t-narrow-b-let-partial-struct-one-layout.gx.
            // (t-narrow-a-02)
            if let Pat::Struct(_, _, false) = &arm.pat {
                self.one_layout(env, id, i, &part)?
            }
            if !part.is_empty() {
                hits.push(i);
                binds.extend(arm_binds.into_iter().map(|(v, t)| (v, t, i)))
            }
        }
        *arm_at = None;
        let (rem, coarsened) = reach.into_rem();
        if !rem.is_empty() {
            let mut open: SmallVec<[TVar; 4]> = SmallVec::new();
            rem.undecided(&mut open);
            if !open.is_empty() {
                let mut whole_open: SmallVec<[TVar; 4]> = SmallVec::new();
                undecided(&whole, &mut whole_open);
                open.retain(|v| whole_open.iter().any(|w| w.same_cell(v)));
            }
            if !open.is_empty() {
                let record = self.attempts > 0;
                let s = &mut self.selects[id];
                let mut added_residue = 0usize;
                for v in open {
                    if !s.residue_cells.iter().any(|r| r.same_cell(&v)) {
                        s.residue_cells.push(v);
                        added_residue += 1;
                    }
                }
                s.waiting.push(t.clone());
                self.touch_select(id);
                if record {
                    for _ in 0..added_residue {
                        self.select_undo.push(SelectUndo::Residue(id));
                    }
                    self.select_undo.push(SelectUndo::Waiting(id));
                }
                return Ok(());
            }
            if coarsened {
                bail!(
                    "select is too large to check exhaustiveness exactly: add a \
                     catch-all `_` arm or split the pattern ({})",
                    template.at
                );
            }
            return Err(template.missing_case(&rem.format_missing(env)));
        }
        let record = self.attempts > 0;
        let was_routed = std::mem::replace(&mut self.selects[id].routed, true);
        self.selects[id].seen.push(reached.clone());
        self.touch_select(id);
        if record {
            if !was_routed {
                self.select_undo.push(SelectUndo::Routed(id));
            }
            self.select_undo.push(SelectUndo::Seen(id));
        }
        for i in hits.drain(..) {
            let was_hit = std::mem::replace(&mut self.selects[id].hit[i], true);
            if record && !was_hit {
                self.select_undo.push(SelectUndo::Hit(id, i));
            }
        }
        // a name takes every part routed to it, as one type; a refusal of it
        // is the first arm's that binds it
        let mut name_idx: LPooled<AHashMap<usize, usize>> = LPooled::take();
        let mut names: LPooled<Vec<(TVar, SmallVec<[Type; 2]>, usize)>> = LPooled::take();
        for (v, t, i) in binds.drain(..) {
            match name_idx.get(&v.cell_addr()).copied() {
                Some(idx) => names[idx].1.push(t),
                None => {
                    let idx = names.len();
                    name_idx.insert(v.cell_addr(), idx);
                    names.push((v, SmallVec::from_elem(t, 1), i));
                }
            }
        }
        // a written test takes every value of its runtime form, a member it
        // does not hold included, which its bind then cannot hold
        let by_form = |i: usize| {
            let test = template.arms[i].pat.written_test()?;
            let members = match &reached {
                Type::Set(ms) => &ms[..],
                t => std::slice::from_ref(t),
            };
            let taken = members.iter().find_map(|m| match test.contains(env, m) {
                Ok(false) => test.test_rep_collision(env, m),
                _ => None,
            })?;
            Some(anyhow!("{} ({})", taken.untold("this pattern"), template.at))
        };
        // CR claude for claude: [bug/low] A debug build's zonk audit panics on a
        // destructuring `let` whose annotation gives one name `Any` in one member
        // and an unfilled variable in another, `let (a, b): [(i64, Any), (string,
        // 'x)] = (1, [1])`: nothing settles `'x`. A release build checks and runs
        // it, and a `let` of one name over the same union does not panic. probe:
        // design/review-2026-12-26/repro/fix27-h-03-destructure-any-beside-variable.gx
        // (fix27-h-03)
        let annotated = template.annotated_let();
        for (v, ts, i) in names.drain(..) {
            *arm_at = Some(i);
            let t = self.absorbed(env, &union_of(ts));
            let v = Type::TVar(v);
            self.constrain(env, &t, &v).map_err(|e| by_form(i).unwrap_or(e))?;
            if annotated {
                self.constrain(env, &v, &t)?
            }
        }
        Ok(())
    }

    /// A decided union less each member another member holds: the part of
    /// `Array<string>` an `Array<i64>` test takes is the empty array, which
    /// `Array<i64>` holds.
    fn absorbed(&mut self, env: &Env, t: &Type) -> Type {
        let Type::Set(ms) = t else { return t.clone() };
        if t.has_free() {
            return t.clone();
        }
        let mut seen_addrs = PinnedNodeSet::new();
        let mut deduped: LPooled<Vec<Type>> = LPooled::take();
        for m in ms.iter() {
            if !seen_addrs.visit_part(m) {
                continue;
            }
            deduped.push(m.clone());
        }
        #[derive(PartialEq, Eq, Hash)]
        enum Head {
            Primitive,
            Array,
            List,
            Error,
            Map,
            Fn,
            ByRef,
            Tuple(usize),
            Variant(ArcStr, usize),
            Struct(usize),
            Abstract(AbstractId),
            Other,
        }
        let has_app = deduped.iter().any(|m| matches!(m, Type::App(..)));
        let type_head = |m: &Type| match m {
            Type::Primitive(_) => Head::Primitive,
            Type::Array(_) if !has_app => Head::Array,
            Type::List(_) if !has_app => Head::List,
            Type::Error(_) => Head::Error,
            Type::Map(_) if !has_app => Head::Map,
            Type::Fn(_) => Head::Fn,
            Type::ByRef(..) => Head::ByRef,
            Type::Tuple(xs) => Head::Tuple(xs.len()),
            Type::Variant(t, xs, _) => Head::Variant(t.clone(), xs.len()),
            Type::Struct(xs) => Head::Struct(xs.len()),
            Type::Abstract { id, .. } if !has_app => Head::Abstract(*id),
            _ => Head::Other,
        };
        let mut buckets: LPooled<AHashMap<Head, SmallVec<[Type; 4]>>> = LPooled::take();
        let mut order: LPooled<Vec<Head>> = LPooled::take();
        for m in deduped.drain(..) {
            let h = type_head(&m);
            match buckets.get_mut(&h) {
                Some(b) => b.push(m),
                None => {
                    let h2 = type_head(&m);
                    buckets.insert(h, SmallVec::from_elem(m, 1));
                    order.push(h2);
                }
            }
        }
        let mut kept: LPooled<Vec<Type>> = LPooled::take();
        let mut budget = 256usize;
        for h in order.drain(..) {
            let Some(bucket) = buckets.remove(&h) else { continue };
            if bucket.len() <= 1 || bucket.len() > 32 || budget == 0 {
                kept.extend(bucket);
                continue;
            }
            let mut bkept: SmallVec<[Type; 8]> = SmallVec::new();
            for m in bucket {
                if budget == 0 {
                    bkept.push(m);
                    continue;
                }
                let mut absorbed = false;
                for k in &bkept {
                    if alike(&m, k) && budget > 0 {
                        budget -= 1;
                        if self.attempt(env, &m, k) {
                            absorbed = true;
                            break;
                        }
                    }
                }
                if absorbed {
                    continue;
                }
                let mut j = 0;
                while j < bkept.len() {
                    if alike(&bkept[j], &m) && budget > 0 {
                        budget -= 1;
                        if self.attempt(env, &bkept[j], &m) {
                            bkept.remove(j);
                            continue;
                        }
                    }
                    j += 1;
                }
                bkept.push(m);
            }
            kept.extend(bkept);
        }
        union_of(kept.drain(..))
    }

    /// The undecided cells of `t` the arms of the select `id` look into, plus
    /// any open residue cells recorded for this select that appear in `t`.
    pub(in crate::typ::bounds) fn looked(
        &self,
        env: &Env,
        id: usize,
        t: &Type,
    ) -> SmallVec<[TVar; 4]> {
        let mut out = SmallVec::new();
        if !t.has_free_in_data() {
            return out;
        }
        let select = &self.selects[id];
        select.template.arms.iter().for_each(|a| looked(env, &a.pat, t, &mut out));
        if !select.residue_cells.is_empty() {
            let mut all = SmallVec::new();
            undecided(t, &mut all);
            for v in all {
                if select.residue_cells.iter().any(|r| r.same_cell(&v))
                    && !out.iter().any(|u| u.same_cell(&v))
                {
                    out.push(v);
                }
            }
        }
        out
    }

    /// Route what waited for a cell; true if anything was. A select waits
    /// while its scrutinee is not `ready`, or a cell an arm looks into is
    /// `awaited`: another pending use still gives it its type.
    pub(in crate::typ::bounds) fn select_waiting(
        &mut self,
        env: &Env,
        mark: ScopeMark,
        ready: &dyn Fn(&Self, usize, &Type) -> bool,
        awaited: &dyn Fn(usize, &TVar) -> bool,
    ) -> Result<bool> {
        let mut progress = false;
        let ids = self.selects_since(mark);
        for &id in ids.iter() {
            for t in std::mem::take(&mut self.selects[id].waiting) {
                if !ready(self, id, &t) {
                    self.selects[id].waiting.push(t);
                    continue;
                }
                // what an arm looks into is fixed; what it only names stays
                // open for the name's uses to reach. Fixing may show a cell
                // nothing here fixes (a declared variable): it waits on
                let stuck = loop {
                    let cells = self.looked(env, id, &deep(&t));
                    if cells.is_empty() {
                        break false;
                    }
                    // CR claude for claude: [bug/medium] `awaited` asks only about
                    // other pending uses, so a cell this select itself is about to fill
                    // is fixed below at `_`, and the routing that follows is refused
                    // for sending a value to it. `let mut xs = []; xs <- select (ev, ev
                    // ~ xs) { (n, []) => [n], (n, xs) => xs }` fails this way: the
                    // slice pattern looks into the element type, which only the
                    // select's own `n` feeds, and the error is "type mismatch _ does
                    // not contain i64" at a pattern that is not at fault. The push/pop
                    // form over `[`Push(i64), `Pop]`, a state that starts as `[0]`, and
                    // a fold whose callback matches `([], x)` over `(acc, x)` fail the
                    // same way; annotating the state, or selecting over it apart from
                    // the event, checks. Either give the select's own names the decided
                    // parts of the waiting value before fixing what the patterns look
                    // into, or refuse here and say to annotate the state binding.
                    // probe:
                    // design/review-2026-12-26/repro/x-engine-collections-state-binder-fixed-early.gx
                    // (x-engine-collections-03)
                    if cells.iter().any(|v| awaited(id, v)) {
                        break true;
                    }
                    cells.iter().try_for_each(|v| self.fix(env, v))?;
                    if !cells.iter().any(|v| v.is_bound()) {
                        break true;
                    }
                };
                match stuck {
                    true => self.selects[id].waiting.push(t),
                    false => {
                        let before_waiting = self.selects[id].waiting.len();
                        let before_residue = self.selects[id].residue_cells.len();
                        self.select_route(env, id, &t)?;
                        if self.selects[id].waiting.len() == before_waiting
                            || self.selects[id].residue_cells.len() > before_residue
                        {
                            progress = true
                        }
                    }
                }
            }
        }
        Ok(progress)
    }
}
