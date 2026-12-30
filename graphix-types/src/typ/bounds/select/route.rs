use super::super::{
    ScopeMark, Solving, TypeSeen, Use, alike, cells_of, deep,
    fix::{negative_open_vars_in, positive_open_cells},
    flowing, known, map_cells, open, outflow_cells, quantified, rep, shallow,
    strict_hash_in, union_of, uses,
};
use super::{Pat, SelectUndo, admitted, blind, empty, normalize_sets, nothing, rem::Rem};
use crate::{
    TypArc, TypSlice,
    env::Env,
    expr::WrittenAt,
    stack::ensure_sufficient,
    typ::{
        AbstractId, Mutability, NodeKey, PinnedKeySet, PinnedNodeSet, TVar, TraitId,
        Type, TypeDefId, cast::Indiscernible, setops::strictly_identical,
    },
};
use ahash::{AHashMap, AHashSet};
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
    /// Exact `TypeDefId` hits for zero-parameter `Type::Ref`s (whose `part_key`
    /// is `None` and whose structural hash omits the ref name).
    by_def: LPooled<AHashMap<(usize, u8, TypeDefId), Routed>>,
    /// Structural hits for small types containing `TVar`s or `Type::Ref`s,
    /// bucketed by structural hash and compared by `strictly_identical` (cell
    /// identity) so distinct unbound cells never collide and large alias DAGs
    /// never exhaust a single bucket.
    by_open: LPooled<AHashMap<(usize, u8, u64), SmallVec<[(Type, Routed); 2]>>>,
    hash_memo: LPooled<AHashMap<NodeKey, (u64, Type)>>,
}

impl RouteMemo {
    pub(super) fn new() -> Self {
        Self {
            by_addr: LPooled::take(),
            by_closed: LPooled::take(),
            by_def: LPooled::take(),
            by_open: LPooled::take(),
            hash_memo: LPooled::take(),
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

#[derive(Default)]
struct LookedMemo {
    form_by_node: LPooled<AHashMap<(usize, NodeKey), (Type, bool)>>,
    form_by_def: LPooled<AHashMap<(usize, TypeDefId), bool>>,
    form_by_ref: LPooled<AHashMap<(usize, TypeDefId, u64), SmallVec<[(Type, bool); 2]>>>,
    active_defs: SmallVec<[(usize, TypeDefId); 4]>,
    active_refs: SmallVec<[(usize, TypeDefId, Type); 4]>,
    looked_nodes: LPooled<AHashSet<(usize, NodeKey)>>,
    looked_defs: LPooled<AHashSet<(usize, TypeDefId)>>,
    looked_refs: LPooled<AHashMap<(usize, TypeDefId, u64), SmallVec<[Type; 2]>>>,
    test_nodes: LPooled<AHashSet<(NodeKey, NodeKey)>>,
    test_defs: LPooled<AHashMap<(bool, u64, TypeDefId), SmallVec<[Type; 2]>>>,
    test_refs:
        LPooled<AHashMap<(bool, u64, TypeDefId, u64), SmallVec<[(Type, Type); 2]>>>,
    hash_memo: LPooled<AHashMap<NodeKey, (u64, Type)>>,
    keep: LPooled<Vec<Type>>,
}

impl LookedMemo {
    fn clear_test(&mut self) {
        self.test_nodes.clear();
        self.test_defs.clear();
        self.test_refs.clear();
    }

    fn hash_ty(&mut self, env: &Env, t: &Type) -> Option<u64> {
        strict_hash_in(env, t, &mut self.hash_memo, &mut SmallVec::new())
    }
}

/// Whether `pat` takes nothing of `t`, whatever the undecided parts of `t`
/// turn out to be: something it tests, there or inside, is of another
/// run-time form.
fn of_another_form(
    env: &Env,
    pat: &Pat,
    t: &Type,
    memo: &mut LookedMemo,
    hit_cycle: &mut bool,
) -> bool {
    let s = shallow(t);
    let pat_ptr = pat as *const Pat as usize;
    if let Some(nk) = s.part_key()
        && let Some((_, res)) = memo.form_by_node.get(&(pat_ptr, nk))
    {
        return *res;
    }
    let mut sub_cycle = false;
    let res = ensure_sufficient(|| match (pat, &s) {
        (Pat::Any(_), _) => false,
        (Pat::Whole(_, p), _) => of_another_form(env, p, &s, memo, &mut sub_cycle),
        (Pat::Or(ps), _) => {
            ps.iter().all(|p| of_another_form(env, p, &s, memo, &mut sub_cycle))
        }
        (_, Type::Set(ms)) => {
            ms.iter().all(|m| of_another_form(env, pat, m, memo, &mut sub_cycle))
        }
        (_, Type::Ref(tr)) => {
            let Some((def_id, body)) = s.lookup_ref_probe(env) else {
                return false;
            };
            if tr.params.is_empty() {
                if let Some(&res) = memo.form_by_def.get(&(pat_ptr, def_id)) {
                    return res;
                }
                if memo.active_defs.contains(&(pat_ptr, def_id)) {
                    sub_cycle = true;
                    return false;
                }
                memo.active_defs.push((pat_ptr, def_id));
                let mut ref_cycle = false;
                let res = of_another_form(env, pat, &body, memo, &mut ref_cycle);
                memo.active_defs.pop();
                if ref_cycle {
                    sub_cycle = true;
                } else {
                    memo.form_by_def.insert((pat_ptr, def_id), res);
                }
                res
            } else {
                let h = memo.hash_ty(env, &s);
                if let Some(h) = h
                    && let Some(bucket) = memo.form_by_ref.get(&(pat_ptr, def_id, h))
                    && let Some((_, res)) =
                        bucket.iter().find(|(k, _)| strictly_identical(k, &s))
                {
                    return *res;
                }
                if memo.active_refs.iter().any(|(p, d, k)| {
                    *p == pat_ptr && *d == def_id && strictly_identical(k, &s)
                }) {
                    sub_cycle = true;
                    return false;
                }
                memo.active_refs.push((pat_ptr, def_id, s.clone()));
                let mut ref_cycle = false;
                let res = of_another_form(env, pat, &body, memo, &mut ref_cycle);
                memo.active_refs.pop();
                if ref_cycle {
                    sub_cycle = true;
                } else if let Some(h) = h {
                    let bucket =
                        memo.form_by_ref.entry((pat_ptr, def_id, h)).or_default();
                    if bucket.len() < 16 {
                        bucket.push((s.clone(), res));
                    }
                }
                res
            }
        }
        (Pat::Test(test, inner), _) => {
            !test.may_pass_test(env, &s)
                || of_another_form(env, inner, &s, memo, &mut sub_cycle)
        }
        (Pat::Lit(test, _) | Pat::LitVal(test, _), _) => !test.may_pass_test(env, &s),
        (Pat::Bool(..), _) => !Type::Primitive(Typ::Bool.into()).may_pass_test(env, &s),
        (Pat::Variant(_, tag, ps), Type::Variant(u, ts, _)) => {
            tag != u
                || ps.len() != ts.len()
                || ps
                    .iter()
                    .zip(ts.iter())
                    .any(|(p, t)| of_another_form(env, p, t, memo, &mut sub_cycle))
        }
        (Pat::Tuple(_, ps), Type::Tuple(ts)) => {
            ps.len() != ts.len()
                || ps
                    .iter()
                    .zip(ts.iter())
                    .any(|(p, t)| of_another_form(env, p, t, memo, &mut sub_cycle))
        }
        (Pat::Struct(_, fs, exhaustive), Type::Struct(ts)) => {
            (*exhaustive && fs.len() != ts.len())
                || fs.iter().any(|(n, p)| {
                    ts.iter().find(|(m, ..)| m == n).is_none_or(|(_, t, _)| {
                        of_another_form(env, p, t, memo, &mut sub_cycle)
                    })
                })
        }
        (Pat::Abs(_, id, p), Type::Abstract { id: have, params }) => {
            id != have
                || rep(env, have, params).is_none_or(|body| {
                    of_another_form(env, p, &body, memo, &mut sub_cycle)
                })
        }
        (_, Type::Array(e) | Type::List(e))
            if let Some((_, list, elems, _)) = pat.elems_parts() =>
        {
            list != matches!(&s, Type::List(_))
                || elems.iter().any(|p| of_another_form(env, p, e, memo, &mut sub_cycle))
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
    });
    if sub_cycle {
        *hit_cycle = true;
    } else if let Some(nk) = s.part_key() {
        memo.form_by_node.insert((pat_ptr, nk), (s, res));
    }
    res
}

/// The open cells of `t` that a runtime type test `test` inspects: a structural
/// test descends only into tested parts, and an `Any` slot (including one from
/// an erased pattern variable) inspects only positive open cells, never `&mut`
/// targets.
fn looked_test(
    env: &Env,
    test: &Type,
    t: &Type,
    memo: &mut LookedMemo,
    out: &mut SmallVec<[TVar; 4]>,
) {
    let test = shallow(test);
    let s = shallow(t);
    if !s.has_free_in_data() {
        return;
    }
    if matches!(&test, Type::Any) {
        positive_open_cells(env, &s, out);
        return;
    }
    if let (Some(tk), Some(sk)) = (test.part_key(), s.part_key()) {
        if !memo.test_nodes.insert((tk, sk)) {
            return;
        }
        memo.keep.push(test.clone());
        memo.keep.push(s.clone());
    }
    ensure_sufficient(|| match (&test, &s) {
        (Type::Set(ms), _) => {
            ms.iter().for_each(|m| looked_test(env, m, &s, memo, out));
        }
        (_, Type::Set(ms)) => {
            ms.iter().for_each(|m| looked_test(env, &test, m, memo, out));
        }
        (Type::Ref(tr), _) => match test.lookup_ref_probe(env) {
            Some((def_id, body)) => {
                let Some(sh) = memo.hash_ty(env, &s) else {
                    undecided(&s, out);
                    return;
                };
                if tr.params.is_empty() {
                    let bucket = memo.test_defs.entry((true, sh, def_id)).or_default();
                    if bucket.iter().any(|ks| strictly_identical(ks, &s)) {
                        return;
                    }
                    bucket.push(s.clone());
                } else {
                    let Some(th) = memo.hash_ty(env, &test) else {
                        undecided(&s, out);
                        return;
                    };
                    let bucket =
                        memo.test_refs.entry((true, sh, def_id, th)).or_default();
                    if bucket.iter().any(|(kt, ks)| {
                        strictly_identical(kt, &test) && strictly_identical(ks, &s)
                    }) {
                        return;
                    }
                    bucket.push((test.clone(), s.clone()));
                }
                looked_test(env, &body, &s, memo, out);
            }
            None => undecided(&s, out),
        },
        (_, Type::Ref(tr)) => match s.lookup_ref_probe(env) {
            Some((def_id, body)) => {
                let Some(th) = memo.hash_ty(env, &test) else {
                    undecided(&s, out);
                    return;
                };
                if tr.params.is_empty() {
                    let bucket = memo.test_defs.entry((false, th, def_id)).or_default();
                    if bucket.iter().any(|kt| strictly_identical(kt, &test)) {
                        return;
                    }
                    bucket.push(test.clone());
                } else {
                    let Some(sh) = memo.hash_ty(env, &s) else {
                        undecided(&s, out);
                        return;
                    };
                    let bucket =
                        memo.test_refs.entry((false, th, def_id, sh)).or_default();
                    if bucket.iter().any(|(kt, ks)| {
                        strictly_identical(kt, &test) && strictly_identical(ks, &s)
                    }) {
                        return;
                    }
                    bucket.push((test.clone(), s.clone()));
                }
                looked_test(env, &test, &body, memo, out);
            }
            None => undecided(&s, out),
        },
        (_, Type::TVar(_) | Type::App(..)) => undecided(&s, out),
        _ if !test.may_pass_test(env, &s) => (),
        (Type::Tuple(ts0), Type::Tuple(ts1)) if ts0.len() == ts1.len() => {
            ts0.iter()
                .zip(ts1.iter())
                .for_each(|(a, b)| looked_test(env, a, b, memo, out));
        }
        (Type::Variant(t0, ts0, _), Type::Variant(t1, ts1, _))
            if t0 == t1 && ts0.len() == ts1.len() =>
        {
            ts0.iter()
                .zip(ts1.iter())
                .for_each(|(a, b)| looked_test(env, a, b, memo, out));
        }
        (Type::Struct(fs0), Type::Struct(fs1)) if fs0.len() == fs1.len() => {
            for (n, a, _) in fs0.iter() {
                if let Some((_, b, _)) = fs1.iter().find(|(m, ..)| m == n) {
                    looked_test(env, a, b, memo, out);
                }
            }
        }
        (Type::Array(a), Type::Array(b))
        | (Type::List(a), Type::List(b))
        | (Type::Error(a), Type::Error(b))
        | (Type::ByRef(_, a), Type::ByRef(_, b)) => {
            looked_test(env, a, b, memo, out);
        }
        (Type::Map(a), Type::Map(b)) => {
            looked_test(env, &a.key, &b.key, memo, out);
            looked_test(env, &a.value, &b.value, memo, out);
        }
        (
            Type::Abstract { id: id0, params: p0 },
            Type::Abstract { id: id1, params: p1 },
        ) if id0 == id1 && p0.len() == p1.len() => {
            p0.iter().zip(p1.iter()).for_each(|(a, b)| looked_test(env, a, b, memo, out));
        }
        _ => undecided(&s, out),
    })
}

/// The cells of `t`, undecided, that `pat` looks into: a name or a
/// wildcard takes whatever is there, decided or not, and a member of
/// another tag or kind is not the pattern's, whatever it holds.
#[cfg(test)]
pub(super) fn looked(env: &Env, pat: &Pat, t: &Type, out: &mut SmallVec<[TVar; 4]>) {
    let mut memo = LookedMemo::default();
    looked_in(env, pat, t, &mut memo, out);
}

fn looked_in(
    env: &Env,
    pat: &Pat,
    t: &Type,
    memo: &mut LookedMemo,
    out: &mut SmallVec<[TVar; 4]>,
) {
    let s = shallow(t);
    if !s.has_free_in_data() {
        return;
    }
    let pat_ptr = pat as *const Pat as usize;
    if let Some(nk) = s.part_key() {
        if !memo.looked_nodes.insert((pat_ptr, nk)) {
            return;
        }
        memo.keep.push(s.clone());
    }
    ensure_sufficient(|| match (pat, &s) {
        (Pat::Any(_), _) => (),
        (Pat::Whole(_, p), _) => looked_in(env, p, &s, memo, out),
        (Pat::Or(ps), _) => ps.iter().for_each(|p| looked_in(env, p, &s, memo, out)),
        (_, Type::Set(ms)) => ms.iter().for_each(|m| looked_in(env, pat, m, memo, out)),
        // a pattern looks into what a typedef's name stands for
        (_, Type::Ref(tr)) => match s.lookup_ref_probe(env) {
            Some((def_id, body)) => {
                if tr.params.is_empty() {
                    if !memo.looked_defs.insert((pat_ptr, def_id)) {
                        return;
                    }
                } else {
                    let Some(h) = memo.hash_ty(env, &s) else {
                        undecided(&s, out);
                        return;
                    };
                    let bucket =
                        memo.looked_refs.entry((pat_ptr, def_id, h)).or_default();
                    if bucket.iter().any(|k| strictly_identical(k, &s)) {
                        return;
                    }
                    bucket.push(s.clone());
                }
                looked_in(env, pat, &body, memo, out)
            }
            None => undecided(&s, out),
        },
        (_, Type::TVar(_) | Type::App(..)) => undecided(&s, out),
        _ if of_another_form(env, pat, &s, memo, &mut false) => (),
        (Pat::Test(test, inner), _) => {
            looked_test(env, test, &s, memo, out);
            looked_in(env, inner, &s, memo, out);
        }
        (Pat::Tuple(_, ps), Type::Tuple(ts))
        | (Pat::Variant(_, _, ps), Type::Variant(_, ts, _))
            if ps.len() == ts.len() =>
        {
            ps.iter().zip(ts.iter()).for_each(|(p, t)| looked_in(env, p, t, memo, out))
        }
        (Pat::Struct(_, fs, _), Type::Struct(ts)) => {
            for (n, p) in fs.iter() {
                if let Some((_, ft, _)) = ts.iter().find(|(m, ..)| m == n) {
                    looked_in(env, p, ft, memo, out);
                }
            }
        }
        (Pat::Abs(_, _, p), Type::Abstract { id, params }) => {
            if let Some(body) = rep(env, id, params) {
                looked_in(env, p, &body, memo, out);
            }
        }
        (_, Type::Array(e) | Type::List(e))
            if let Some((_, _, elems, _)) = pat.elems_parts() =>
        {
            // whether an array can have an element depends on whether its
            // element type is inhabited, which what a `&mut` refers to does
            // not change
            positive_open_cells(env, e, out);
            elems.iter().for_each(|p| looked_in(env, p, e, memo, out))
        }
        (Pat::Tuple(..), Type::Tuple(_)) | (Pat::Variant(..), Type::Variant(..)) => {
            undecided(&s, out)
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
            let r = match (memo.filter(|_| self.bounds_of_empty()), rem) {
                (Some(memo), Rem::Plain(t)) => {
                    let pat_ptr = pat as *const Pat as usize;
                    let bits = opts.key_bits(self.captures.get() > 0);
                    let addr = t.part_key();
                    let def_id = match t {
                        Type::Ref(tr) if tr.params.is_empty() => {
                            tr.resolve_peek(env).map(|r| r.def_key())
                        }
                        _ => None,
                    };
                    if let Some(a) = addr
                        && let Some((_, hit)) = memo.by_addr.get(&(pat_ptr, bits, a))
                    {
                        Ok(hit.clone())
                    } else if let Some(d) = def_id
                        && let Some(hit) = memo.by_def.get(&(pat_ptr, bits, d))
                    {
                        Ok(hit.clone())
                    } else {
                        let kind = if def_id.is_some() {
                            SmallKind::TooLarge
                        } else {
                            small_kind(t)
                        };
                        let open_hash = match kind {
                            SmallKind::Open => strict_hash_in(
                                env,
                                t,
                                &mut memo.hash_memo,
                                &mut SmallVec::new(),
                            ),
                            _ => None,
                        };
                        let cached = match kind {
                            SmallKind::Closed => {
                                memo.by_closed.get(&(pat_ptr, bits, t.clone())).cloned()
                            }
                            SmallKind::Open => open_hash.and_then(|h| {
                                memo.by_open.get(&(pat_ptr, bits, h)).and_then(|bucket| {
                                    bucket
                                        .iter()
                                        .find(|(k, _)| strictly_identical(k, t))
                                        .map(|(_, hit)| hit.clone())
                                })
                            }),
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
                                        if let Some(d) = def_id {
                                            memo.by_def
                                                .insert((pat_ptr, bits, d), r.clone());
                                        }
                                        match kind {
                                            SmallKind::Closed => {
                                                memo.by_closed.insert(
                                                    (pat_ptr, bits, t.clone()),
                                                    r.clone(),
                                                );
                                            }
                                            SmallKind::Open => {
                                                if let Some(h) = open_hash {
                                                    let bucket = memo
                                                        .by_open
                                                        .entry((pat_ptr, bits, h))
                                                        .or_default();
                                                    if bucket.len() < 16 {
                                                        bucket
                                                            .push((t.clone(), r.clone()));
                                                    }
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
        let mut _bound_guard = None;
        let within = match &cur {
            Rem::Within(w) => Some((w.0.clone(), w.1.clone())),
            Rem::Plain(Type::TVar(v)) => {
                let bound = match self.enter_bound(v.cell_addr()) {
                    Some(guard) => {
                        _bound_guard = Some(guard);
                        self.bound_of_active(env, v)
                    }
                    None => Type::Any,
                };
                Some((Type::TVar(v.clone()), Rem::Plain(bound)))
            }
            Rem::Plain(Type::Rigid(v)) => {
                let bound = match self.enter_bound(v.slot_addr()) {
                    Some(guard) => {
                        _bound_guard = Some(guard);
                        self.bound_of_rigid_active(env, v)
                    }
                    None => Type::Any,
                };
                Some((Type::Rigid(v.clone()), Rem::Plain(bound)))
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
        let mut memo = LookedMemo::default();
        select
            .template
            .arms
            .iter()
            .for_each(|a| looked_in(env, &a.pat, t, &mut memo, &mut out));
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

    /// The cells of `written` that some arm of select `id` (or an open residue
    /// cell) looks into unconditionally on `t` — without also looking into any
    /// non-`written` open cell that `can_decide` can still resolve here.
    pub(in crate::typ::bounds) fn looked_unconditionally(
        &self,
        env: &Env,
        id: usize,
        t: &Type,
        written: &[TVar],
        can_decide: &dyn Fn(&TVar) -> bool,
        out: &mut SmallVec<[TVar; 4]>,
    ) {
        if !t.has_free_in_data() {
            return;
        }
        let select = &self.selects[id];
        let mut memo = LookedMemo::default();
        let mut arm_cells: SmallVec<[TVar; 4]> = SmallVec::new();
        for a in &select.template.arms {
            arm_cells.clear();
            memo.clear_test();
            looked_in(env, &a.pat, t, &mut memo, &mut arm_cells);
            if !arm_cells.is_empty()
                && arm_cells
                    .iter()
                    .all(|c| written.iter().any(|w| w.same_cell(c)) || !can_decide(c))
            {
                for c in arm_cells.drain(..) {
                    if written.iter().any(|w| w.same_cell(&c))
                        && !out.iter().any(|u| u.same_cell(&c))
                    {
                        out.push(c);
                    }
                }
            }
        }
        if !select.residue_cells.is_empty() {
            let mut all = SmallVec::new();
            undecided(t, &mut all);
            for v in all {
                if select.residue_cells.iter().any(|r| r.same_cell(&v))
                    && written.iter().any(|w| w.same_cell(&v))
                    && !out.iter().any(|u| u.same_cell(&v))
                {
                    out.push(v);
                }
            }
        }
    }

    /// Whether `t` (or what flows into an open non-quantified cell in it)
    /// carries a writable `&mut` reference in data position.
    fn holds_mut_ref(env: &Env, t: &Type) -> bool {
        fn go(
            env: &Env,
            t: &Type,
            seen_cells: &mut AHashSet<usize>,
            seen_refs: &mut TypeSeen,
            seen_nodes: &mut PinnedNodeSet,
        ) -> bool {
            let s = shallow(t);
            if !seen_nodes.visit_part(&s) {
                return false;
            }
            ensure_sufficient(|| match &s {
                Type::ByRef(Mutability::Mut, _) => true,
                Type::ByRef(Mutability::Shared, e)
                | Type::Array(e)
                | Type::List(e)
                | Type::Error(e) => go(env, e, seen_cells, seen_refs, seen_nodes),
                Type::Map(m) => {
                    go(env, &m.key, seen_cells, seen_refs, seen_nodes)
                        || go(env, &m.value, seen_cells, seen_refs, seen_nodes)
                }
                Type::Set(ms) | Type::Tuple(ms) | Type::Variant(_, ms, _) => {
                    ms.iter().any(|m| go(env, m, seen_cells, seen_refs, seen_nodes))
                }
                Type::Struct(fs) => fs
                    .iter()
                    .any(|(_, ft, _)| go(env, ft, seen_cells, seen_refs, seen_nodes)),
                Type::App(c, x) => match Type::app_filled(c, x) {
                    Some(filled) => go(env, &filled, seen_cells, seen_refs, seen_nodes),
                    None => false,
                },
                Type::Ref(_) if !s.is_trait_ref(env) => {
                    if !seen_refs.insert(s.clone()) {
                        return false;
                    }
                    s.lookup_ref(env)
                        .ok()
                        .is_some_and(|b| go(env, &b, seen_cells, seen_refs, seen_nodes))
                }
                Type::TVar(u) if u.is_open() && !quantified(u) => {
                    if !seen_cells.insert(u.cell_addr()) {
                        return false;
                    }
                    let mut seen = SmallVec::new();
                    flowing(u, &mut seen)
                        .iter()
                        .any(|l| go(env, l, seen_cells, seen_refs, seen_nodes))
                }
                _ => false,
            })
        }
        let mut seen_cells: LPooled<AHashSet<usize>> = LPooled::take();
        let mut seen_refs = TypeSeen::new();
        let mut seen_nodes = PinnedNodeSet::new();
        go(env, t, &mut seen_cells, &mut seen_refs, &mut seen_nodes)
    }

    fn record_unbound(
        env: &Env,
        t: &Type,
        unbound: &mut Option<&mut SmallVec<[TVar; 8]>>,
    ) {
        if let Some(unbound) = unbound.as_deref_mut() {
            let mut seen_cells: LPooled<AHashSet<usize>> = LPooled::take();
            let mut seen_neg = PinnedKeySet::new();
            negative_open_vars_in(env, t, unbound, &mut seen_cells, &mut seen_neg);
        }
    }

    fn binder_has(v: &TVar, s: &Type) -> bool {
        (!v.is_open() && !matches!(v.binding().as_ref().map(shallow), Some(Type::Bottom)))
            || v.cell_lower().iter().any(|l| strictly_identical(&deep(l), s))
    }

    /// Collect `(binder, source_type)` pairs for `&mut`-carrying pattern
    /// positions of `pat` against `t` that are not touched by an undecided
    /// sibling pattern; also records negative open variables (both `&mut`
    /// targets and callback parameters) still behind an unbound pattern
    /// position into `unbound`.
    fn walk_mut_select_parts(
        env: &Env,
        pat: &Pat,
        t: &Type,
        memo: &mut LookedMemo,
        binds: &mut SmallVec<[(TVar, Type); 4]>,
        mut unbound: Option<&mut SmallVec<[TVar; 8]>>,
        seen_refs: &mut TypeSeen,
        touched: &dyn Fn(&TVar) -> bool,
    ) {
        let s = shallow(t);
        if of_another_form(env, pat, &s, memo, &mut false) {
            return;
        }
        ensure_sufficient(|| match (pat, &s) {
            (_, Type::Set(ms)) => {
                for m in ms.iter() {
                    Self::walk_mut_select_parts(
                        env,
                        pat,
                        m,
                        memo,
                        binds,
                        unbound.as_deref_mut(),
                        seen_refs,
                        touched,
                    );
                }
            }
            (_, Type::App(c, x)) if let Some(filled) = Type::app_filled(c, x) => {
                Self::walk_mut_select_parts(
                    env, pat, &filled, memo, binds, unbound, seen_refs, touched,
                );
            }
            (_, Type::Ref(_)) if !s.is_trait_ref(env) => {
                if seen_refs.insert(s.clone())
                    && let Ok(body) = s.lookup_ref(env)
                {
                    Self::walk_mut_select_parts(
                        env, pat, &body, memo, binds, unbound, seen_refs, touched,
                    );
                }
            }
            (Pat::Any(None), _)
            | (Pat::Bool(..), _)
            | (Pat::Lit(..), _)
            | (Pat::LitVal(..), _) => (),
            (Pat::Any(Some(v)), _) => {
                if Self::holds_mut_ref(env, &s) {
                    binds.push((v.clone(), s.clone()));
                }
                if !Self::binder_has(v, &s) {
                    Self::record_unbound(env, &s, &mut unbound);
                }
            }
            (Pat::Whole(v, p), _) => {
                let v_used = !uses(v).is_empty()
                    || !v.cell_upper().is_empty()
                    || known(v, |k| !k.sinks.is_empty());
                if v_used && !Self::binder_has(v, &s) {
                    Self::record_unbound(env, &s, &mut unbound);
                }
                Self::walk_mut_select_parts(
                    env, p, &s, memo, binds, unbound, seen_refs, touched,
                );
            }
            (Pat::Or(ps), _) => {
                for p in ps {
                    Self::walk_mut_select_parts(
                        env,
                        p,
                        &s,
                        memo,
                        binds,
                        unbound.as_deref_mut(),
                        seen_refs,
                        touched,
                    );
                }
            }
            (Pat::Test(_, p), _) => {
                if open(&s).is_some() {
                    Self::record_unbound(env, &s, &mut unbound);
                } else {
                    Self::walk_mut_select_parts(
                        env, p, &s, memo, binds, unbound, seen_refs, touched,
                    );
                }
            }
            (Pat::Tuple(all, ps), Type::Tuple(ts)) if ps.len() == ts.len() => {
                if let Some(v) = all
                    && !Self::binder_has(v, &s)
                {
                    Self::record_unbound(env, &s, &mut unbound);
                }
                for (p, ft) in ps.iter().zip(ts.iter()) {
                    Self::walk_mut_select_parts(
                        env,
                        p,
                        ft,
                        memo,
                        binds,
                        unbound.as_deref_mut(),
                        seen_refs,
                        touched,
                    );
                }
            }
            (Pat::Variant(all, tag, ps), Type::Variant(t2, ts, _))
                if tag == t2 && ps.len() == ts.len() =>
            {
                if let Some(v) = all
                    && !Self::binder_has(v, &s)
                {
                    Self::record_unbound(env, &s, &mut unbound);
                }
                for (p, ft) in ps.iter().zip(ts.iter()) {
                    Self::walk_mut_select_parts(
                        env,
                        p,
                        ft,
                        memo,
                        binds,
                        unbound.as_deref_mut(),
                        seen_refs,
                        touched,
                    );
                }
            }
            (Pat::Struct(all, fs, _), Type::Struct(ts)) => {
                if let Some(v) = all
                    && !Self::binder_has(v, &s)
                {
                    Self::record_unbound(env, &s, &mut unbound);
                }
                for (name, p) in fs {
                    if let Some((_, ft, _)) = ts.iter().find(|(n, ..)| n == name) {
                        Self::walk_mut_select_parts(
                            env,
                            p,
                            ft,
                            memo,
                            binds,
                            unbound.as_deref_mut(),
                            seen_refs,
                            touched,
                        );
                    }
                }
            }
            (Pat::Abs(all, id, p), Type::Abstract { id: have, params }) if id == have => {
                if let Some(v) = all
                    && !Self::binder_has(v, &s)
                {
                    Self::record_unbound(env, &s, &mut unbound);
                }
                if let Some(body) = rep(env, have, params) {
                    Self::walk_mut_select_parts(
                        env, p, &body, memo, binds, unbound, seen_refs, touched,
                    );
                } else {
                    Self::record_unbound(env, &s, &mut unbound);
                }
            }
            (
                Pat::Elems { all, elems, open: rest, .. },
                Type::Array(e) | Type::List(e),
            ) => {
                if let Some(v) = all
                    && !Self::binder_has(v, &s)
                {
                    Self::record_unbound(env, &s, &mut unbound);
                }
                for p in elems {
                    Self::walk_mut_select_parts(
                        env,
                        p,
                        e,
                        memo,
                        binds,
                        unbound.as_deref_mut(),
                        seen_refs,
                        touched,
                    );
                }
                if let Some(Some(v)) = rest {
                    if Self::holds_mut_ref(env, &s) {
                        binds.push((v.clone(), s.clone()));
                    }
                    if !Self::binder_has(v, &s) {
                        Self::record_unbound(env, &s, &mut unbound);
                    }
                }
            }
            (
                Pat::ElemsPrefix { all, elems, tail: rest, .. }
                | Pat::ElemsSuffix { all, elems, head: rest, .. },
                Type::Array(e) | Type::List(e),
            ) => {
                if let Some(v) = all
                    && !Self::binder_has(v, &s)
                {
                    Self::record_unbound(env, &s, &mut unbound);
                }
                for p in elems {
                    Self::walk_mut_select_parts(
                        env,
                        p,
                        e,
                        memo,
                        binds,
                        unbound.as_deref_mut(),
                        seen_refs,
                        touched,
                    );
                }
                if let Some(v) = rest {
                    if Self::holds_mut_ref(env, &s) {
                        binds.push((v.clone(), s.clone()));
                    }
                    if !Self::binder_has(v, &s) {
                        Self::record_unbound(env, &s, &mut unbound);
                    }
                }
            }
            (_, Type::TVar(u)) if u.is_open() && !quantified(u) => {
                if touched(u) {
                    Self::record_unbound(env, &s, &mut unbound);
                    return;
                }
                let mut seen = SmallVec::new();
                let fl = flowing(u, &mut seen);
                if fl.is_empty() {
                    Self::record_unbound(env, &s, &mut unbound);
                } else {
                    for l in fl {
                        Self::walk_mut_select_parts(
                            env,
                            pat,
                            &l,
                            memo,
                            binds,
                            unbound.as_deref_mut(),
                            seen_refs,
                            touched,
                        );
                    }
                }
            }
            _ => Self::record_unbound(env, &s, &mut unbound),
        });
    }

    // XCR claude for claude: [bug/critical] The check accepts programs that then hold a
    // value of the wrong type. In a function with no annotation, ``let g = |p| { let
    // mut x = 0; select (p, &mut x) { (`Go(v), r) => *r <- v, _ => never() }; (x,
    // select x { null as _ => 0, v => v }) }; let z: i64 = g(`Go("z")).1`` checks,
    // native code prints a string's address as `z`, and the interpreter says `no arm
    // matches "z": a coverage hole in the check`. The usual latch with a view of its
    // state beside it stays at its first line. a09a539e8 refuses the first and runs the
    // second. This also refuses right programs: two selects that look at a state and
    // write the same event's payload are a `type inference cycle`, a catch-all capture
    // beside `&mut s` is no longer narrowed, and the program (rev1228g-04) was about is
    // refused at `a + 1`. Its two pins,
    // `rev1228g_04_waiting_select_mut_ref_not_merged_in_contraction` and
    // `rev1228g_04_waiting_select_mut_ref_dead_arm_refused`, had their programs
    // rewritten so that they pass; put the old ones back. The cause: this binds a
    // reference's pattern once for all instances, though what is written through it is
    // the event's payload, which each instance decides. The payload reaches the state's
    // cell after the selects that read it were routed. My wording in (rev1230-14) asked
    // for this without that case. Tried: bind such a part only when its source holds
    // nothing undecided and nothing written through it comes of the part the select
    // waits on. Then every probe here is right, those of (rev1230-14), (rev1230-15) and
    // (rev1229-27) stay right, and the type and language tests pass. Pin these, reading
    // the state through a second select. probe:
    // design/review-2026-12-26/repro/rev1231-01-latch-with-view-never-updates.gx,
    // rev1231-01-string-accepted-as-i64.gx, rev1231-01-wrong-union-accepted.gx,
    // rev1231-01-two-selects-write-state-cycle.gx,
    // rev1231-01-catch-all-not-narrowed.gx, rev1231-01-rev1228g-04-first-program.gx,
    // rev1231-01-rev1228g-04-second-program.gx (rev1231-01)
    // 2026-12-29 gemini: Guarded bind_untouched_select_parts in route.rs so a &mut
    // pattern binder is only bound in the definition when its source holds nothing
    // undecided (src_has_undecided) and nothing written through it depends on undecided
    // cells or other binders of the select (writes_depend_on_undecided), and restored
    // the original rev1228g_04 test programs. Pinned by lang::types::rev1231_01_* and
    // restored rev1228g_04_waiting_select_mut_ref_*.
    /// Whether `src` holds any open cell undecided in the closing definition
    /// (or an uninstantiated scheme).
    fn src_has_undecided(
        &self,
        src: &Type,
        unfixable: &dyn Fn(&Self, &TVar) -> bool,
    ) -> bool {
        if src.has_scheme() {
            return true;
        }
        let mut cs = SmallVec::new();
        cells_of(src, false, &mut cs);
        cs.iter().any(|u| unfixable(self, u))
    }

    /// Whether any write made through `v` (or any pending opaque use of `v`)
    /// depends on an undecided cell or another binder of the same waiting
    /// select.
    fn writes_depend_on_undecided(
        &self,
        v: &TVar,
        other_binders: &AHashSet<usize>,
        unfixable: &dyn Fn(&Self, &TVar) -> bool,
    ) -> bool {
        let value_undecided = |val: &Type| -> bool {
            if val.has_scheme() {
                return true;
            }
            let mut seen: LPooled<AHashSet<usize>> = LPooled::take();
            let mut work: LPooled<Vec<TVar>> = LPooled::take();
            let mut init = SmallVec::new();
            cells_of(val, false, &mut init);
            for c in init {
                if seen.insert(c.cell_addr()) {
                    work.push(c);
                }
            }
            while let Some(c) = work.pop() {
                if !c.is_open() {
                    continue;
                }
                if unfixable(self, &c)
                    || other_binders.contains(&c.cell_addr())
                    || c.cell_lower().is_empty()
                {
                    return true;
                }
                let mut next = SmallVec::new();
                for l in c.cell_lower() {
                    if l.has_scheme() {
                        return true;
                    }
                    cells_of(&l, false, &mut next);
                }
                known(&c, |k| {
                    for f in &k.feeders {
                        if f.is_open() {
                            next.push(f.clone());
                        }
                    }
                    for f in &k.from {
                        if f.is_open() {
                            next.push(f.clone());
                        }
                    }
                });
                for n in next {
                    if seen.insert(n.cell_addr()) {
                        work.push(n);
                    }
                }
            }
            false
        };

        let mut seen_ref: LPooled<AHashSet<usize>> = LPooled::take();
        let mut work_ref: LPooled<Vec<TVar>> = LPooled::take();
        seen_ref.insert(v.cell_addr());
        work_ref.push(v.clone());
        while let Some(u) = work_ref.pop() {
            for ub in u.cell_upper() {
                if let Type::TVar(w) = &shallow(&ub)
                    && w.is_open()
                    && seen_ref.insert(w.cell_addr())
                {
                    work_ref.push(w.clone());
                }
            }
            let (sinks, u_uses) = known(&u, |k| (k.sinks.clone(), k.uses.clone()));
            for s in sinks {
                if s.is_open() && seen_ref.insert(s.cell_addr()) {
                    work_ref.push(s);
                }
            }
            for (use_item, met, _) in u_uses {
                match &use_item {
                    Use::Write { value } => {
                        if value_undecided(value) {
                            return true;
                        }
                    }
                    Use::Field { out, .. }
                    | Use::Index { out, .. }
                    | Use::Element { out } => {
                        let mut out_cells = SmallVec::new();
                        cells_of(out, false, &mut out_cells);
                        for oc in out_cells {
                            if seen_ref.insert(oc.cell_addr()) {
                                work_ref.push(oc);
                            }
                        }
                    }
                    Use::Call { .. }
                    | Use::Method { .. }
                    | Use::Select(_)
                    | Use::Routed(..)
                        if !met =>
                    {
                        return true;
                    }
                    _ => (),
                }
            }
        }
        false
    }

    /// For waiting selects whose scrutinee waits on an unfixable cell in the
    /// closing definition, bind `&mut`-carrying pattern positions whose source
    /// holds nothing undecided and whose writes do not depend on the waited
    /// part, so writes through those references count in the definition.
    /// Returns true if any new constraint was added.
    pub(in crate::typ::bounds) fn bind_untouched_select_parts(
        &mut self,
        env: &Env,
        mark: ScopeMark,
        unfixable: &dyn Fn(&Self, &TVar) -> bool,
    ) -> Result<bool> {
        let mut progress = false;
        let ids = self.selects_since(mark);
        for &id in ids.iter() {
            if self.selects[id].waiting.is_empty()
                || self.selects[id].template.annotated_let()
            {
                continue;
            }
            let waiting: SmallVec<[Type; 2]> =
                self.selects[id].waiting.iter().cloned().collect();
            let template = self.selects[id].template.clone();
            let mut binds: SmallVec<[(TVar, Type); 4]> = SmallVec::new();
            for t in &waiting {
                if t.has_scheme() {
                    continue;
                }
                let td = deep(t);
                let ins = self.looked(env, id, &td);
                if !ins.iter().any(|v| unfixable(self, v)) {
                    continue;
                }
                let mut memo = LookedMemo::default();
                let touched = |u: &TVar| unfixable(self, u);
                for arm in &template.arms {
                    let mut seen_refs = TypeSeen::new();
                    Self::walk_mut_select_parts(
                        env,
                        &arm.pat,
                        &td,
                        &mut memo,
                        &mut binds,
                        None,
                        &mut seen_refs,
                        &touched,
                    );
                }
            }
            if binds.is_empty() {
                continue;
            }
            let all_binders: LPooled<AHashSet<usize>> =
                self.select_cells(id).into_iter().map(|c| c.cell_addr()).collect();
            for (v, src) in binds {
                if !v.is_open() {
                    continue;
                }
                if v.cell_lower().iter().any(|l| strictly_identical(l, &src)) {
                    continue;
                }
                if self.src_has_undecided(&src, unfixable) {
                    continue;
                }
                let mut other_binders: LPooled<AHashSet<usize>> =
                    all_binders.iter().copied().collect();
                other_binders.remove(&v.cell_addr());
                if self.writes_depend_on_undecided(&v, &other_binders, unfixable) {
                    continue;
                }
                let before = v.cell_lower().len();
                self.constrain(env, &src, &Type::TVar(v.clone()))?;
                if v.cell_lower().len() > before || !v.is_open() {
                    progress = true;
                }
            }
        }
        Ok(progress)
    }

    /// Collect `&mut`-referenced open cells in `t` that are still behind an
    /// unbound pattern position of select `id`.
    pub(in crate::typ::bounds) fn select_unbound_written(
        &self,
        env: &Env,
        id: usize,
        t: &Type,
        out: &mut SmallVec<[TVar; 8]>,
    ) {
        let template = &self.selects[id].template;
        let td = deep(t);
        let mut memo = LookedMemo::default();
        let mut binds = SmallVec::new();
        for arm in &template.arms {
            let mut seen_refs = TypeSeen::new();
            Self::walk_mut_select_parts(
                env,
                &arm.pat,
                &td,
                &mut memo,
                &mut binds,
                Some(out),
                &mut seen_refs,
                &|_| false,
            );
        }
    }

    /// Cells reachable forward from select `id`'s own binders (excluding
    /// unrelated `&mut` or invariant `Type::App` scrutinee variables).
    pub(in crate::typ::bounds) fn self_fed_cells(
        &self,
        id: usize,
        cells_mark: usize,
    ) -> LPooled<AHashSet<usize>> {
        let lower_into = self.lower_into(cells_mark);
        let mut self_fed: LPooled<AHashSet<usize>> = LPooled::take();
        let mut work: SmallVec<[TVar; 8]> = self.select_cells(id).into_iter().collect();
        while let Some(c) = work.pop() {
            if !c.is_open() || !self_fed.insert(c.cell_addr()) {
                continue;
            }
            outflow_cells(&c, Some(&lower_into), true, &mut work);
        }
        self_fed
    }

    /// Collect pattern binder cell addresses in `pat` whose matched position
    /// in `t` still holds an open cell (so `prebind_decided_parts` only
    /// prebinds variables extracted from already-decided sibling positions).
    fn collect_open_pos_binders(
        env: &Env,
        pat: &Pat,
        t: &Type,
        out: &mut AHashSet<usize>,
        seen_refs: &mut TypeSeen,
    ) {
        let s = shallow(t);
        if !s.has_free_in_data() {
            return;
        }
        let add_all = |p: &Pat, out: &mut AHashSet<usize>| {
            let mut cs = SmallVec::new();
            p.cells(&mut cs);
            for v in cs {
                out.insert(v.cell_addr());
            }
        };
        ensure_sufficient(|| match (pat, &s) {
            (_, Type::Set(ms)) => {
                for m in ms.iter() {
                    Self::collect_open_pos_binders(env, pat, m, out, seen_refs);
                }
            }
            (_, Type::App(c, x)) => match Type::app_filled(c, x) {
                Some(filled) => {
                    Self::collect_open_pos_binders(env, pat, &filled, out, seen_refs);
                }
                None => add_all(pat, out),
            },
            (_, Type::Ref(_)) if !s.is_trait_ref(env) => {
                if seen_refs.insert(s.clone()) {
                    match s.lookup_ref(env) {
                        Ok(body) => {
                            Self::collect_open_pos_binders(
                                env, pat, &body, out, seen_refs,
                            );
                        }
                        Err(_) => add_all(pat, out),
                    }
                }
            }
            (Pat::Whole(_, p), _) | (Pat::Test(_, p), _) => {
                Self::collect_open_pos_binders(env, p, &s, out, seen_refs);
            }
            (Pat::Or(ps), _) => {
                for p in ps {
                    Self::collect_open_pos_binders(env, p, &s, out, seen_refs);
                }
            }
            (Pat::Tuple(whole, ps), Type::Tuple(ts)) if ps.len() == ts.len() => {
                if let Some(v) = whole {
                    out.insert(v.cell_addr());
                }
                for (p, ft) in ps.iter().zip(ts.iter()) {
                    Self::collect_open_pos_binders(env, p, ft, out, seen_refs);
                }
            }
            (Pat::Variant(whole, tag, ps), Type::Variant(t2, ts, _))
                if tag == t2 && ps.len() == ts.len() =>
            {
                if let Some(v) = whole {
                    out.insert(v.cell_addr());
                }
                for (p, ft) in ps.iter().zip(ts.iter()) {
                    Self::collect_open_pos_binders(env, p, ft, out, seen_refs);
                }
            }
            (Pat::Struct(whole, fs, _), Type::Struct(ts)) => {
                if let Some(v) = whole {
                    out.insert(v.cell_addr());
                }
                for (name, p) in fs {
                    if let Some((_, ft, _)) = ts.iter().find(|(n, ..)| n == name) {
                        Self::collect_open_pos_binders(env, p, ft, out, seen_refs);
                    }
                }
            }
            (Pat::Abs(whole, id, p), Type::Abstract { id: have, params })
                if id == have =>
            {
                if let Some(v) = whole {
                    out.insert(v.cell_addr());
                }
                if let Some(body) = rep(env, have, params) {
                    Self::collect_open_pos_binders(env, p, &body, out, seen_refs);
                }
            }
            (
                Pat::Elems { all, elems, open: rest, .. },
                Type::Array(e) | Type::List(e),
            ) => {
                if let Some(v) = all {
                    out.insert(v.cell_addr());
                }
                if let Some(Some(v)) = rest {
                    out.insert(v.cell_addr());
                }
                for p in elems {
                    Self::collect_open_pos_binders(env, p, e, out, seen_refs);
                }
            }
            (
                Pat::ElemsPrefix { all, elems, tail: rest, .. }
                | Pat::ElemsSuffix { all, elems, head: rest, .. },
                Type::Array(e) | Type::List(e),
            ) => {
                if let Some(v) = all {
                    out.insert(v.cell_addr());
                }
                if let Some(v) = rest {
                    out.insert(v.cell_addr());
                }
                for p in elems {
                    Self::collect_open_pos_binders(env, p, e, out, seen_refs);
                }
            }
            _ => add_all(pat, out),
        });
    }

    // CR claude for claude: [bug/low] Two small faults here. (1) A refusal met on the
    // way has no place: `type mismatch i64 does not contain string` with no line, where
    // a09a539e8 names line 9, so the editor has nothing to mark. (2) Each state written
    // as a pair of the one before it doubles the time to check: 18 states take 2.2 s,
    // 20 take 9 s and 22 more than 30 s, against 0.2 s for all of them before. The
    // second is contrived. Carry the select's site into what this relates, and keep a
    // memo by type so a shared one is walked once. probe:
    // design/review-2026-12-26/repro/rev1231-13-refusal-without-a-place.gx,
    // rev1231-13-states-of-pairs-cost.py (rev1231-13)
    /// Before fixing cells in `self_fed`, under-approximate `t` by substituting
    /// positive occurrences of open `self_fed` cells with their current lower
    /// bounds and route it through select `id`'s arms so decided sibling parts
    /// (whose matched positions contain no open cells) can widen `self_fed`
    /// before fixing.
    pub(in crate::typ::bounds) fn prebind_decided_parts(
        &mut self,
        env: &Env,
        id: usize,
        t: &Type,
        self_fed: &AHashSet<usize>,
    ) -> Result<()> {
        if self_fed.is_empty() || self.selects[id].template.annotated_let() {
            return Ok(());
        }
        fn approx_positive(
            env: &Env,
            t: &Type,
            self_fed: &AHashSet<usize>,
            active_cells: &mut SmallVec<[usize; 8]>,
            seen_refs: &mut TypeSeen,
        ) -> Type {
            let s = shallow(t);
            ensure_sufficient(|| match &s {
                Type::TVar(c) if c.is_open() && self_fed.contains(&c.cell_addr()) => {
                    let addr = c.cell_addr();
                    if active_cells.contains(&addr) {
                        return Type::Bottom;
                    }
                    active_cells.push(addr);
                    let mut seen = SmallVec::new();
                    let fl = flowing(c, &mut seen);
                    let mut parts: SmallVec<[Type; 4]> = SmallVec::new();
                    for l in fl {
                        let a =
                            approx_positive(env, &l, self_fed, active_cells, seen_refs);
                        if !nothing(&a) {
                            parts.push(a);
                        }
                    }
                    active_cells.pop();
                    union_of(parts)
                }
                Type::Set(ms) => {
                    union_of(ms.iter().map(|m| {
                        approx_positive(env, m, self_fed, active_cells, seen_refs)
                    }))
                }
                Type::Tuple(xs) => {
                    let mut out: SmallVec<[Type; 4]> = SmallVec::with_capacity(xs.len());
                    for x in xs.iter() {
                        let a =
                            approx_positive(env, x, self_fed, active_cells, seen_refs);
                        if nothing(&a) {
                            return Type::Bottom;
                        }
                        out.push(a);
                    }
                    Type::Tuple(TypSlice::from_iter(out))
                }
                Type::Variant(tag, xs, at) => {
                    let mut out: SmallVec<[Type; 4]> = SmallVec::with_capacity(xs.len());
                    for x in xs.iter() {
                        let a =
                            approx_positive(env, x, self_fed, active_cells, seen_refs);
                        if nothing(&a) {
                            return Type::Bottom;
                        }
                        out.push(a);
                    }
                    Type::Variant(tag.clone(), TypSlice::from_iter(out), *at)
                }
                Type::Struct(fs) => {
                    let mut out: SmallVec<[(ArcStr, Type, WrittenAt); 4]> =
                        SmallVec::with_capacity(fs.len());
                    for (n, ft, at) in fs.iter() {
                        let a =
                            approx_positive(env, ft, self_fed, active_cells, seen_refs);
                        if nothing(&a) {
                            return Type::Bottom;
                        }
                        out.push((n.clone(), a, *at));
                    }
                    Type::Struct(TypSlice::from_iter(out))
                }
                Type::Array(e) => Type::Array(TypArc::new(approx_positive(
                    env,
                    e,
                    self_fed,
                    active_cells,
                    seen_refs,
                ))),
                Type::List(e) => Type::List(TypArc::new(approx_positive(
                    env,
                    e,
                    self_fed,
                    active_cells,
                    seen_refs,
                ))),
                Type::Map(m) => Type::map(
                    approx_positive(env, &m.key, self_fed, active_cells, seen_refs),
                    approx_positive(env, &m.value, self_fed, active_cells, seen_refs),
                ),
                Type::Error(e) => {
                    let a = approx_positive(env, e, self_fed, active_cells, seen_refs);
                    if nothing(&a) { Type::Bottom } else { Type::Error(TypArc::new(a)) }
                }
                Type::ByRef(Mutability::Shared, e) => Type::ByRef(
                    Mutability::Shared,
                    TypArc::new(approx_positive(
                        env,
                        e,
                        self_fed,
                        active_cells,
                        seen_refs,
                    )),
                ),
                Type::App(c, x) => match Type::app_filled(c, x) {
                    Some(filled) => {
                        approx_positive(env, &filled, self_fed, active_cells, seen_refs)
                    }
                    None => s,
                },
                Type::Ref(_) if s.has_free() && !s.is_trait_ref(env) => {
                    if !seen_refs.insert(s.clone()) {
                        return s;
                    }
                    match s.lookup_ref(env) {
                        Ok(body) => {
                            approx_positive(env, &body, self_fed, active_cells, seen_refs)
                        }
                        Err(_) => s,
                    }
                }
                _ => s,
            })
        }

        let template = self.selects[id].template.clone();
        let td = deep(t);
        let mut open_pos_binders: LPooled<AHashSet<usize>> = LPooled::take();
        for arm in &template.arms {
            let mut seen_refs = TypeSeen::new();
            Self::collect_open_pos_binders(
                env,
                &arm.pat,
                &td,
                &mut open_pos_binders,
                &mut seen_refs,
            );
        }
        let tracked: SmallVec<[TVar; 8]> = self
            .cells
            .iter()
            .filter(|c| c.is_open() && self_fed.contains(&c.cell_addr()))
            .cloned()
            .collect();
        let max_passes = template.arms.len().clamp(1, 16);
        for _ in 0..max_passes {
            let before_lens: SmallVec<[usize; 8]> =
                tracked.iter().map(|c| c.cell_lower().len()).collect();
            let mut active = SmallVec::new();
            let mut seen_refs = TypeSeen::new();
            let approx = approx_positive(env, &td, self_fed, &mut active, &mut seen_refs);
            if nothing(&approx) {
                break;
            }
            let mut rem = Rem::Plain(approx);
            let mut memo = RouteMemo::new();
            let mut binds: SmallVec<[(TVar, Type); 4]> = SmallVec::new();
            let last = template.arms.len().saturating_sub(1);
            for (i, arm) in template.arms.iter().enumerate() {
                if rem.is_empty() {
                    break;
                }
                let r = self.route_memo(
                    env,
                    &arm.pat,
                    &rem,
                    RouteOpts {
                        need_rest: i < last && !arm.guarded,
                        coarsen_split: false,
                        under_open_cell: false,
                    },
                    Some(&mut memo),
                )?;
                if !r.part.is_empty() {
                    binds.extend(r.binds);
                }
                if !arm.guarded {
                    rem = r.rest;
                }
            }
            let mut name_idx: LPooled<AHashMap<usize, usize>> = LPooled::take();
            let mut names: LPooled<Vec<(TVar, SmallVec<[Type; 2]>)>> = LPooled::take();
            for (v, ty) in binds {
                if !v.is_open()
                    || nothing(&ty)
                    || open_pos_binders.contains(&v.cell_addr())
                    || ty.has_free_in_data()
                {
                    continue;
                }
                if let Type::TVar(u) = &shallow(&ty)
                    && u.same_cell(&v)
                {
                    continue;
                }
                match name_idx.get(&v.cell_addr()).copied() {
                    Some(idx) => names[idx].1.push(ty),
                    None => {
                        let idx = names.len();
                        name_idx.insert(v.cell_addr(), idx);
                        names.push((v, SmallVec::from_elem(ty, 1)));
                    }
                }
            }
            let mut any = false;
            for (v, ts) in names.drain(..) {
                let bound_t = self.absorbed(env, &union_of(ts));
                if nothing(&bound_t) {
                    continue;
                }
                let before = v.cell_lower().len();
                self.constrain(env, &bound_t, &Type::TVar(v.clone()))?;
                if v.cell_lower().len() > before || !v.is_open() {
                    any = true;
                }
            }
            let grew = tracked
                .iter()
                .zip(before_lens.iter())
                .any(|(c, &n)| c.cell_lower().len() > n);
            if !any && !grew {
                break;
            }
        }
        Ok(())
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
                let mut written: SmallVec<[TVar; 8]> = SmallVec::new();
                let mut seen_cells: LPooled<AHashSet<usize>> = LPooled::take();
                let mut seen_neg = PinnedKeySet::new();
                negative_open_vars_in(
                    env,
                    &t,
                    &mut written,
                    &mut seen_cells,
                    &mut seen_neg,
                );
                let self_fed = self.self_fed_cells(id, mark.cells);
                // what an arm looks into is fixed; what it only names stays
                // open for the name's uses to reach. Non-written, non-self-fed
                // cells fix first, then remaining non-self-fed cells, and
                // finally self-fed state after prebinding decided sibling parts.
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
                    let independent: SmallVec<[TVar; 4]> = cells
                        .iter()
                        .filter(|v| {
                            !written.iter().any(|w| w.same_cell(v))
                                && !self_fed.contains(&v.cell_addr())
                        })
                        .cloned()
                        .collect();
                    let non_self_fed: SmallVec<[TVar; 4]> = if independent.is_empty() {
                        cells
                            .iter()
                            .filter(|v| !self_fed.contains(&v.cell_addr()))
                            .cloned()
                            .collect()
                    } else {
                        SmallVec::new()
                    };
                    let only_self_fed = independent.is_empty() && non_self_fed.is_empty();
                    let batch = if !independent.is_empty() {
                        &independent[..]
                    } else if !non_self_fed.is_empty() {
                        &non_self_fed[..]
                    } else {
                        &cells[..]
                    };
                    if batch.iter().any(|v| awaited(id, v)) {
                        break true;
                    }
                    if only_self_fed {
                        self.prebind_decided_parts(env, id, &t, &self_fed)?;
                    }
                    batch.iter().try_for_each(|v| self.fix(env, v))?;
                    if !batch.iter().any(|v| v.is_bound()) {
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

#[cfg(test)]
mod route_test {
    use super::*;
    use crate::typ::{
        cast::tests::{parsed, typed},
        tvar::{AtLevel, Level},
    };

    #[test]
    fn rev1228g_32_of_another_form_arity_and_probe_purity() {
        crate::typ::bounds::scoped(|| {
            let mut defs: Vec<(String, String)> =
                vec![("M<'a, 'b>".into(), "['a, 'b]".into())];
            defs.push(("A0".into(), "i64".into()));
            defs.push(("B0".into(), "string".into()));
            for k in 1..=26 {
                defs.push((format!("A{k}"), format!("M<A{}, B{}>", k - 1, k - 1)));
                defs.push((format!("B{k}"), format!("M<B{}, A{}>", k - 1, k - 1)));
            }
            let def_refs: Vec<(&str, &str)> =
                defs.iter().map(|(a, b)| (a.as_str(), b.as_str())).collect();
            let (env, _) = typed(&def_refs, "null");

            // Arity mismatch on Tuple and Variant must report of_another_form = true.
            let pat_tup2 = Pat::Tuple(None, vec![Pat::Any(None), Pat::Any(None)]);
            let ty_tup3 = parsed(&env, "(i64, i64, i64)");
            let mut memo = LookedMemo::default();
            assert!(of_another_form(&env, &pat_tup2, &ty_tup3, &mut memo, &mut false));

            let pat_var1 =
                Pat::Variant(None, arcstr::literal!("Tag"), vec![Pat::Any(None)]);
            let ty_var2 = parsed(&env, "`Tag(i64, i64)");
            assert!(of_another_form(&env, &pat_var1, &ty_var2, &mut memo, &mut false));

            // Shared union-alias DAG at D=26 must probe in linear time without mutating TypeRef::resolved.
            let _at = AtLevel::enter(Level::TOP);
            let u = TVar::empty_named(arcstr::literal!("u"));
            let dag = crate::expr::parser::parse_type("A26")
                .unwrap()
                .scope_refs(&crate::expr::ModPath::root());
            if let Type::Ref(tr) = &dag {
                assert!(tr.resolved().is_none());
            }
            let scrut = Type::Tuple(TypSlice::from_iter([
                dag.clone(),
                Type::ByRef(Mutability::Mut, TypArc::new(Type::TVar(u.clone()))),
            ]));
            let pat = Pat::Tuple(
                None,
                vec![
                    Pat::LitVal(Type::Primitive(Typ::I64.into()), Value::I64(1)),
                    Pat::Any(None),
                ],
            );
            let mut out = SmallVec::new();
            looked(&env, &pat, &scrut, &mut out);
            assert!(out.is_empty(), "non-matching tuple arm must not look into &mut u");
            if let Type::Ref(tr) = &dag {
                assert!(
                    tr.resolved().is_none(),
                    "read-only probe must not commit TypeRef::resolved"
                );
            } else {
                panic!("expected Type::Ref for A26");
            }
        });
    }

    #[test]
    fn rev1228g_32_looked_test_defs_distinct_zero_param_refs_no_collision() {
        crate::typ::bounds::scoped(|| {
            let (env, _) = typed(
                &[("A1", "i64"), ("Z2", "string"), ("Want", "(string, i64)")],
                "null",
            );
            let _at = AtLevel::enter(Level::TOP);
            let v = TVar::empty_named(arcstr::literal!("v"));
            let a1 = parsed(&env, "A1");
            let z2 = parsed(&env, "Z2");
            let want = parsed(&env, "Want");
            let t_a = Type::Tuple(TypSlice::from_iter([a1, Type::TVar(v.clone())]));
            let t_z = Type::Tuple(TypSlice::from_iter([z2, Type::TVar(v.clone())]));
            let pat = Pat::Test(want, Box::new(Pat::Any(None)));

            for order in [
                Type::Set(TypSlice::from_iter([t_a.clone(), t_z.clone()])),
                Type::Set(TypSlice::from_iter([t_z, t_a])),
            ] {
                let mut out = SmallVec::new();
                looked(&env, &pat, &order, &mut out);
                assert!(
                    out.iter().any(|c| c.same_cell(&v)),
                    "looked_test must find 'v regardless of Type::Set member order"
                );
            }
        });
    }
}
