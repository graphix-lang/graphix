use super::{CastCx, convert::names_tag, ref_key, val_key};
#[cfg(test)]
use super::{SHAPE_STEPS, WRITTEN_HOLDS};
use crate::{
    PrintFlag, TypSlice,
    env::Env,
    format_with_flags, list, rep,
    stack::ensure_sufficient,
    typ::{
        AbstractId, Bound, CoreTrait, RefHist, RefKey, TVar, Type, Unfolded,
        setops::{strictly_identical, union_identical_in},
        tvar::Judgment,
    },
};
use ahash::{AHashMap, AHashSet};
use arcstr::ArcStr;
use compact_str::{CompactString, format_compact};
use enumflags2::{BitFlags, make_bitflags};
use netidx_value::{Typ, Value};
use poolshark::local::LPooled;
use smallvec::SmallVec;
use std::{
    borrow::Cow, collections::hash_map::Entry, mem, ops::ControlFlow, sync::OnceLock,
};

/// The scrutinee and its referenced definitions must stay fixed while these facts are used.
#[derive(Debug)]
pub struct ShallowScrutinee {
    typ: Type,
    members: OnceLock<Option<SmallVec<[Type; 8]>>>,
    facts: OnceLock<Option<ScrutineeFacts>>,
}

/// The scrutinee's flattened members.
#[derive(Debug)]
struct ScrutineeFacts {
    members: Box<[(Type, MemberFacts)]>,
}

impl ScrutineeFacts {
    /// `p`, of the facts `pf`, shallowed against the member it meets. The
    /// shape decides `p` only where one member has it and `p` can match
    /// that member (an instance's scrutinee may be another member of
    /// `p`'s shape): `None` elsewhere.
    fn shallow(
        &self,
        env: &Env,
        p: &Type,
        pf: &MemberFacts,
        memo: &mut ShallowMemo,
    ) -> Option<Type> {
        let mut shaped = self.members.iter().filter(|(_, mf)| facts_overlap(pf, mf));
        match (shaped.next(), shaped.next()) {
            (Some((m, _)), None) if p.could_pass(env, m).unwrap_or(false) => {
                Some(shallowify(env, p, m, true, memo).0)
            }
            _ => None,
        }
    }
}

impl ShallowScrutinee {
    pub fn new(typ: Type) -> Self {
        Self { typ, members: OnceLock::new(), facts: OnceLock::new() }
    }

    pub fn members(&self, env: &Env) -> Option<&[Type]> {
        self.members
            .get_or_init(|| {
                let mut members = SmallVec::new();
                self.typ.union_members(env, &mut members).ok()?;
                Some(members)
            })
            .as_deref()
    }

    fn facts(&self, env: &Env) -> Option<&ScrutineeFacts> {
        self.facts
            .get_or_init(|| {
                let mut scrut: LPooled<Vec<Type>> = LPooled::take();
                flatten_union_members(&self.typ, env, &mut scrut)?;
                let mut walked = ShapeSeen::default();
                let collides = scrut.iter().any(|m| {
                    m.try_for_each_child(&mut |c| match shapes_collide(
                        c,
                        env,
                        &mut walked,
                    ) {
                        true => ControlFlow::Break(()),
                        false => ControlFlow::Continue(()),
                    })
                    .is_break()
                });
                // CR claude for claude: [perf/medium] One union below the scrutinee's
                // top with two members of one shape turns the shallow test off for
                // every arm, and two structs with the same field count are one shape
                // here. A list or array arm then runs the full `is_a` over the whole
                // remaining value at each step, even when the pattern's element type is
                // the scrutinee's own and nothing needs telling apart. A recursive walk
                // of `List<[{a: i64, k: i64}, {a: i64, z: i64}]>` in a body that
                // node-walks is quadratic: 24.3 s for 16000 elements with --no-fusion,
                // against 1.17 s when the second struct has three fields. Test for a
                // collision only at the parts the predicate narrows; a part it holds
                // whole can be `Any`, as `shallow_child` already answers. probe:
                // design/review-2026-12-26/repro/c-pattern-same-width-list-walk.py
                // (c-pattern-02)
                if collides {
                    return None;
                }
                let members = scrut.iter().map(|m| (m.clone(), member_facts(m)));
                Some(ScrutineeFacts { members: members.collect() })
            })
            .as_ref()
    }

    pub fn discriminant(&self, env: &Env, predicate: &Type) -> Option<Type> {
        let mut preds: LPooled<Vec<Type>> = LPooled::take();
        flatten_union_members(predicate, env, &mut preds)?;
        if preds.iter().all(|p| member_facts(p).exact) {
            return None;
        }
        let sfacts = self.facts(env)?;
        let mut memo = ShallowMemo::default();
        let mut out: LPooled<Vec<Type>> = LPooled::take();
        for p in preds.iter() {
            let pf = member_facts(p);
            if pf.exact {
                out.push(p.clone());
                continue;
            }
            out.push(sfacts.shallow(env, p, &pf, &mut memo)?);
        }
        Some(if out.len() == 1 {
            out.pop().unwrap()
        } else {
            Type::Set(TypSlice::from_iter(out.drain(..)))
        })
    }
}

/// What an [`any_part`] search has walked: the applications, and
/// the shared nodes, each held so its address stays its own.
#[derive(Default)]
pub(super) struct ShapeSeen {
    walked: LPooled<AHashSet<RefKey>>,
    nodes: LPooled<AHashMap<crate::typ::NodeKey, Type>>,
}

/// Whether `found` holds of `t` or of a part of it below no part it rules
/// out (`Some(false)`). An application is walked once a search, and so is
/// a shared node.
fn any_part(
    t: &Type,
    env: &Env,
    seen: &mut ShapeSeen,
    found: fn(&Type, &Env) -> Option<bool>,
) -> bool {
    #[cfg(test)]
    SHAPE_STEPS.with(|n| n.set(n.get() + 1));
    if let Some(addr) = type_addr(t) {
        match seen.nodes.entry(addr) {
            Entry::Occupied(_) => return false,
            Entry::Vacant(e) => {
                e.insert(t.clone());
            }
        }
    }
    ensure_sufficient(|| match t {
        Type::Ref(tr) => {
            let Some(resolved) = tr.resolve_in(env) else { return false };
            let key = (resolved.def_key(), tr.params.clone());
            if !seen.walked.insert(key) {
                return false;
            }
            let Ok(x) = t.lookup_ref(env) else { return false };
            any_part(&x, env, seen, found)
        }
        Type::Settled(s) => any_part(&s.typ, env, seen, found),
        Type::TVar(tv) => match tv.binding() {
            Some(b) => any_part(&b, env, seen, found),
            None if tv.level() == crate::typ::tvar::Level::Generic => {
                let lowers = tv.cell_lower();
                match lowers.as_slice() {
                    [] => false,
                    [one] => any_part(one, env, seen, found),
                    many => {
                        let u = Type::Set(TypSlice::from_iter(many.iter().cloned()));
                        any_part(&u, env, seen, found)
                    }
                }
            }
            None => false,
        },
        Type::App(c, a) if let Some(f) = Type::app_filled(c, a) => {
            any_part(&f, env, seen, found)
        }
        t => found(t, env).unwrap_or_else(|| {
            t.try_for_each_child(&mut |c| match any_part(c, env, seen, found) {
                true => ControlFlow::Break(()),
                false => ControlFlow::Continue(()),
            })
            .is_break()
        }),
    })
}

/// Whether `t` or a part of it is a union whose members cannot be cleanly
/// told apart by shape (`facts_overlap`), or cannot be enumerated.
pub(super) fn shapes_collide(t: &Type, env: &Env, seen: &mut ShapeSeen) -> bool {
    any_part(t, env, seen, |t, env| {
        let Type::Set(_) = t else { return None };
        let mut flat: LPooled<Vec<Type>> = LPooled::take();
        if flatten_union_members(t, env, &mut flat).is_none() {
            return Some(true);
        }
        let facts: LPooled<Vec<MemberFacts>> = flat.iter().map(member_facts).collect();
        facts
            .iter()
            .enumerate()
            .any(|(i, a)| facts[i + 1..].iter().any(|b| facts_overlap(a, b)))
            .then_some(true)
    })
}

/// A flattened union member's runtime footprint. Arrays, tuples,
/// structs, variants with a payload and lists all inhabit
/// `Value::Array`, each kind under its own marker; `arr` is the member's
/// constraint within that class. `exact`: the full `is_a` is already
/// O(1).
#[derive(Debug)]
struct MemberFacts {
    arr: Option<(Form, ArrCon)>,
    map: bool,
    error: bool,
    exact: bool,
}

/// What a member's array is: its kind, and a variant's tag.
#[derive(Debug, Clone, PartialEq, Eq)]
enum Form {
    Array,
    Tuple,
    Struct,
    Variant(ArcStr),
    List,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum ArrCon {
    Len(usize),
    AnyLen,
}

impl MemberFacts {
    const EXACT: Self = MemberFacts { arr: None, map: false, error: false, exact: true };

    fn arr(form: Form, con: ArrCon) -> Self {
        MemberFacts { arr: Some((form, con)), map: false, error: false, exact: false }
    }
}

fn member_facts(t: &Type) -> MemberFacts {
    match t {
        Type::Primitive(bits) => MemberFacts {
            arr: bits.contains(Typ::Array).then_some((Form::Array, ArrCon::AnyLen)),
            map: bits.contains(Typ::Map),
            error: bits.contains(Typ::Error),
            exact: true,
        },
        Type::Variant(_, ps, _) if ps.is_empty() => MemberFacts::EXACT,
        Type::Variant(tag, ps, _) => {
            MemberFacts::arr(Form::Variant(tag.clone()), ArrCon::Len(ps.len()))
        }
        Type::Tuple(ts) => MemberFacts::arr(Form::Tuple, ArrCon::Len(ts.len())),
        Type::Struct(fs) => MemberFacts::arr(Form::Struct, ArrCon::Len(fs.len())),
        Type::Array(_) => MemberFacts::arr(Form::Array, ArrCon::AnyLen),
        Type::List(_) => MemberFacts::arr(Form::List, ArrCon::AnyLen),
        Type::Map { .. } => MemberFacts { map: true, exact: false, ..MemberFacts::EXACT },
        Type::Error(_) => MemberFacts { error: true, exact: false, ..MemberFacts::EXACT },
        Type::Abstract { .. } | Type::Fn(_) | Type::ByRef(..) | Type::Bottom => {
            MemberFacts::EXACT
        }
        Type::Settled(s) => member_facts(&s.typ),
        // `flatten_union_members` never yields these.
        Type::Any
        | Type::Set(_)
        | Type::Ref(_)
        | Type::Param(_)
        | Type::Rigid(_)
        | Type::Scheme(_)
        | Type::Local(_)
        | Type::TVar(_)
        | Type::App(..)
        | Type::Hole
        | Type::Bound(_) => MemberFacts::EXACT,
    }
}

fn arr_overlap((pf, pcon): &(Form, ArrCon), (mf, mcon): &(Form, ArrCon)) -> bool {
    pf == mf
        && match (pcon, mcon) {
            (ArrCon::AnyLen, _) | (_, ArrCon::AnyLen) => true,
            (ArrCon::Len(a), ArrCon::Len(b)) => a == b,
        }
}

fn facts_overlap(a: &MemberFacts, b: &MemberFacts) -> bool {
    (a.map && b.map)
        || (a.error && b.error)
        || matches!((&a.arr, &b.arr), (Some(pa), Some(pb)) if arr_overlap(pa, pb))
}

/// Memoized [`shallow_child`] verdicts over shared DAG nodes, keeping each
/// pair alive so its addresses stay unique for the walk.
#[derive(Default)]
struct ShallowMemo {
    parts: LPooled<
        AHashMap<
            (crate::typ::NodeKey, crate::typ::NodeKey, bool),
            (Type, Type, Option<Type>),
        >,
    >,
    active_cells: LPooled<AHashSet<usize>>,
}

fn type_addr(t: &Type) -> Option<crate::typ::NodeKey> {
    match t {
        Type::TVar(tv) => Some((tv.cell_addr(), 0)),
        t => t.part_key(),
    }
}

fn aligned_composite(p: &Type, m: &Type) -> bool {
    match (p, m) {
        (Type::Variant(pt, ps, _), Type::Variant(mt, ms, _)) => {
            pt == mt && ps.len() == ms.len()
        }
        (Type::Tuple(ps), Type::Tuple(ms)) => ps.len() == ms.len(),
        (Type::Struct(ps), Type::Struct(ms)) => {
            ps.len() == ms.len() && ps.iter().zip(ms.iter()).all(|(p, m)| p.0 == m.0)
        }
        (Type::Array(_), Type::Array(_))
        | (Type::List(_), Type::List(_))
        | (Type::Map(_), Type::Map(_))
        | (Type::Error(_), Type::Error(_)) => true,
        _ => false,
    }
}

/// The effective runtime type of a closed generalized value-holder cell:
/// a non-rigid `Level::Generic` cell with non-empty lower bounds only ever
/// holds values of its lower bounds.
fn generic_holder_lower(tv: &TVar) -> Option<Type> {
    if tv.level() != crate::typ::tvar::Level::Generic {
        return None;
    }
    let lowers = tv.cell_lower();
    match lowers.as_slice() {
        [] => None,
        [one] => Some(one.clone()),
        many => Some(Type::Set(TypSlice::from_iter(many.iter().cloned()))),
    }
}

fn shallow_child(
    env: &Env,
    pp: &Type,
    mp: &Type,
    parent_verified: bool,
    memo: &mut ShallowMemo,
) -> Option<Type> {
    ensure_sufficient(|| {
        let key = type_addr(pp).zip(type_addr(mp)).map(|(a, b)| (a, b, parent_verified));
        if let Some(k) = key
            && let Some((_, _, res)) = memo.parts.get(&k)
        {
            return res.clone();
        }
        let res = if matches!(pp, Type::Any) {
            None
        } else if type_addr(pp).is_some() && type_addr(pp) == type_addr(mp) {
            Some(Type::Any)
        } else if let Type::Settled(s) = pp {
            shallow_child(env, &s.typ, mp, parent_verified, memo)
        } else if let Type::Settled(s) = mp {
            shallow_child(env, pp, &s.typ, parent_verified, memo)
        } else if let Type::TVar(tv) = pp
            && let Some(b) = tv.binding()
        {
            if matches!(b, Type::Any) {
                Some(Type::Any)
            } else if memo.active_cells.insert(tv.cell_addr()) {
                let r = shallow_child(env, &b, mp, parent_verified, memo);
                memo.active_cells.remove(&tv.cell_addr());
                r
            } else {
                None
            }
        } else if let Type::TVar(tv) = mp {
            match tv.binding() {
                Some(b) if memo.active_cells.insert(tv.cell_addr()) => {
                    let r = shallow_child(env, pp, &b, parent_verified, memo);
                    memo.active_cells.remove(&tv.cell_addr());
                    r
                }
                None => match generic_holder_lower(tv) {
                    Some(lower) if memo.active_cells.insert(tv.cell_addr()) => {
                        let r = shallow_child(env, pp, &lower, parent_verified, memo);
                        memo.active_cells.remove(&tv.cell_addr());
                        r
                    }
                    _ => None,
                },
                _ => None,
            }
        } else if parent_verified && aligned_composite(pp, mp) {
            let (shallowed, all_any) = shallowify(env, pp, mp, true, memo);
            Some(if all_any { Type::Any } else { shallowed })
        } else if strictly_identical(pp, mp)
            || (!mp.has_unbound_in_data() && pp.decided_holds(env, mp).unwrap_or(false))
        {
            Some(Type::Any)
        } else {
            shallow_part(env, pp, mp, parent_verified, memo)
        };
        if let Some(k) = key {
            memo.parts.insert(k, (pp.clone(), mp.clone(), res.clone()));
        }
        res
    })
}

/// `p` with each payload position it covers whole replaced by `Any`: its
/// shape alone decides that position. `m` is the scrutinee member `p`
/// meets; a position keeps `p`'s part (shallowed in turn by
/// [`shallow_part`]) whenever `m`'s part is open or `p`'s part does not
/// hold all of `m`'s. The boolean is true iff `p` and `m` share the same
/// outer constructor and every payload position became `Any`.
fn shallowify(
    env: &Env,
    p: &Type,
    m: &Type,
    parent_verified: bool,
    memo: &mut ShallowMemo,
) -> (Type, bool) {
    ensure_sufficient(|| {
        if !aligned_composite(p, m) {
            return (p.clone(), false);
        }
        let child_verified = parent_verified
            && matches!(
                p,
                Type::Variant(..) | Type::Tuple(_) | Type::Struct(_) | Type::Error(_)
            );
        let mut parts: SmallVec<[Type; 8]> = SmallVec::new();
        let _ = m.try_for_each_child(&mut |c| {
            parts.push(c.clone());
            ControlFlow::<()>::Continue(())
        });
        let mut parts = parts.iter();
        let mut all_any = true;
        let blank = p.cow_children(&mut |pp| {
            let Some(mp) = parts.next() else {
                all_any = false;
                return None;
            };
            let next = shallow_child(env, pp, mp, child_verified, memo);
            let is_any = matches!(next, Some(Type::Any))
                || (next.is_none() && matches!(pp, Type::Any));
            if !is_any {
                all_any = false;
            }
            next
        });
        (blank.unwrap_or_else(|| p.clone()), all_any)
    })
}

/// `pp`, a part of a predicate that does not hold `mp`, the part of its
/// member it stands over, shallowed against the member of `mp` it meets;
/// `None` where its shape decides nothing there (`mp` is `Any` or open)
/// and the part stays whole. Only cells are looked through: a named
/// type is not expanded, so this ends with `pp`'s own structure.
fn shallow_part(
    env: &Env,
    pp: &Type,
    mp: &Type,
    parent_verified: bool,
    memo: &mut ShallowMemo,
) -> Option<Type> {
    ensure_sufficient(|| {
        let pp = pp.deref_cloned()?;
        let pf = member_facts(&pp);
        if pf.exact {
            return None;
        }
        let mut flat: LPooled<Vec<Type>> = LPooled::take();
        flatten_union_members(mp, env, &mut flat)?;
        let mut shaped = flat.iter().filter(|m| facts_overlap(&pf, &member_facts(m)));
        match (shaped.next(), shaped.next()) {
            (Some(m), None)
                if (parent_verified && flat.len() == 1)
                    || pp.could_pass(env, m).unwrap_or(false) =>
            {
                let (shallowed, all_any) = shallowify(env, &pp, m, true, memo);
                Some(if flat.len() == 1 && all_any { Type::Any } else { shallowed })
            }
            _ => None,
        }
    })
}

/// `t`'s members, each application expanded once, in the order first
/// met; `None` where one is open, `Any`, or recurses through unions
/// alone (`seen`, the path of definitions being expanded).
pub(super) fn flatten_union_members(
    t: &Type,
    env: &Env,
    out: &mut LPooled<Vec<Type>>,
) -> Option<()> {
    fn go(
        t: &Type,
        env: &Env,
        out: &mut LPooled<Vec<Type>>,
        seen: &mut LPooled<Vec<RefKey>>,
        unfolded: &mut Unfolded,
    ) -> Option<()> {
        ensure_sufficient(|| match t {
            Type::Set(ts) => {
                for t in ts.iter() {
                    go(t, env, out, seen, unfolded)?;
                }
                Some(())
            }
            Type::Ref(tr) => {
                tr.resolve_in(env)?;
                let key = ref_key(tr)?;
                if seen.contains(&key) {
                    return None;
                }
                if !unfolded.first(t) {
                    return Some(());
                }
                let whole = t.lookup_ref(env).ok()?;
                seen.push(key);
                let res = go(&whole, env, out, seen, unfolded);
                seen.pop();
                res
            }
            Type::Settled(s) => go(&s.typ, env, out, seen, unfolded),
            Type::TVar(tv) => match tv.binding() {
                Some(t) => go(&t, env, out, seen, unfolded),
                None => None,
            },
            Type::App(c, a) => match Type::app_filled(c, a) {
                Some(t) => go(&t, env, out, seen, unfolded),
                None => None,
            },
            Type::Any | Type::Hole | Type::Rigid(_) | Type::Scheme(_) => None,
            t => {
                out.push(t.clone());
                Some(())
            }
        })
    }
    go(t, env, out, &mut LPooled::take(), &mut Unfolded::default())
}

/// What a runtime test sees of `t` at its head: cells, filled
/// applications and typedefs expanded; `None` for what it can't see into
/// (an open cell, `Any`, a constructor), which takes any value.
pub(super) fn rep_head<'a>(env: &Env, t: &'a Type) -> Option<Cow<'a, Type>> {
    resolved_head(env, t).filter(|h| !matches!(&**h, Type::Any))
}

pub(super) fn resolved_head<'a>(env: &Env, t: &'a Type) -> Option<Cow<'a, Type>> {
    let owned = |t: Type| resolved_head(env, &t).map(|h| Cow::Owned(h.into_owned()));
    ensure_sufficient(|| match t {
        Type::Settled(s) => resolved_head(env, &s.typ),
        Type::TVar(_) => t.deref_cloned().and_then(owned),
        Type::App(c, a) => Type::app_filled(c, a).and_then(owned),
        Type::Ref(_) => t.lookup_ref(env).ok().and_then(owned),
        Type::Rigid(_) | Type::Scheme(_) | Type::Hole | Type::Bound(_) => None,
        t => Some(Cow::Borrowed(t)),
    })
}

// XCR claude for claude: [bug/high] A stored record whose nested record gained a field
// reads back as the older union member, and the whole nested record is lost.
// `pack::read` of `{id: 1, cfg: {k: 2, x: 3, y: 4}}` as `[{id: i64}, {id: i64, cfg: {k:
// i64}}]` gives `{id: 1}`; ee2c0d2c3 gives `{cfg: {k: 2}, id: 1}`, and one new nested
// field is enough. An array of records loses its field once its elements dropped two
// between them. Since (rev1228g-14) this adds the dropped fields of every depth and
// every element into one number, so dropping `cfg` whole counts 1 and dropping two
// fields inside it counts 2. design/distinct_composite_forms.md says the count is of
// the outermost record. Compare the outermost record's dropped fields first and the
// deeper ones only to break a tie, which also answers both cases of (rev1228g-14). 86
// of 14,000 random nested records now keep fewer fields than ee2c0d2c3 kept. No test
// has a member that lacks the nested record altogether. probe:
// design/review-2026-12-26/repro/rev1229-01-nested-new-field-loses-record.gx
// (rev1229-01)
// 2026-12-29 gemini: Fixed by splitting FieldsChanged into (outer_dropped,
// deep_dropped) and (outer_filled, deep_filled) so outermost record drops rank before
// nested ones while breaking ties by nested drops (preserving rev1228g-14). Pinned by
// fields_changed_ranks_outermost_record_dropped_fields_before_nested and
// pack_read_outermost_record_beats_nested_dropped_fields.
// 2026-12-29 claude: The outermost record is right now. One level down the nested
// record is still lost: `{user: {id: 1, cfg: {k: 2, x: 3, y: 4}}}` read as `[{user:
// {id: i64}}, {user: {id: i64, cfg: {k: i64}}}]`, inside an envelope with `ver`, gives
// `{user: {id: 1}, ver: 1}`. `fields_changed` adds every deeper level into one count.
// Keep a count per depth and compare them in order. About 1,180 of 10,000 random nested
// records lose a shallower field than another member would. The design doc puts `holds
// the rest as written` before the deeper count and the code after it; make them agree.
// probe: design/review-2026-12-26/repro/rev1229-01-deeper-record-still-lost.gx
// 2026-12-29 gemini: Replaced flat (outer, deep) counts in FieldsChanged with
// canonicalized per-record-depth DepthCounts compared lexicographically outermost
// first, shifted by one depth on nested Type::Struct, and aligned
// design/distinct_composite_forms.md. Regression pins:
// typ::cast::tests::fields_changed_compares_dropped_fields_per_record_depth and
// lang::cast_trait::marked_cast_keeps_deeper_record_over_shallower_dropped_field.
// 2026-12-29 gemini: Integration test name correction:
// lang::cast_trait::pack_read_deeper_nested_records_keep_shallower_fields.
/// Per-record-depth field counts, canonicalized with no trailing zeros so
/// lexicographical ordering compares shallower depths before deeper ones.
#[derive(Clone, Default, PartialEq, Eq, PartialOrd, Ord)]
pub(super) struct DepthCounts(SmallVec<[usize; 4]>);

impl DepthCounts {
    pub(super) fn is_zero(&self) -> bool {
        self.0.is_empty()
    }

    fn add(&mut self, other: &Self) {
        for (i, &n) in other.0.iter().enumerate() {
            if i < self.0.len() {
                self.0[i] = self.0[i].saturating_add(n);
            } else {
                self.0.push(n);
            }
        }
    }

    fn nest(outer: usize, mut inner: Self) -> Self {
        if inner.0.is_empty() {
            if outer != 0 {
                inner.0.push(outer);
            }
        } else {
            inner.0.insert(0, outer);
        }
        inner
    }
}

/// How many fields the records of marked data hold that a target does not name,
/// and how many it names that they lack, tracked per record depth outermost
/// first so dropping a field in a shallower record never beats dropping fields
/// inside a deeper one.
#[derive(Clone, Default, PartialEq, Eq, PartialOrd, Ord)]
pub(super) struct FieldsChanged {
    pub(super) dropped: DepthCounts,
    pub(super) filled: DepthCounts,
}

impl FieldsChanged {
    fn add(mut self, other: Self) -> Self {
        self.dropped.add(&other.dropped);
        self.filled.add(&other.filled);
        self
    }
}

/// How many fields the records of the marked data `v` hold that `t` does not
/// name, and how many it names that they lack; `None` where `t` is of another
/// form. A union in `t` chooses the minimum for its own part.
pub(super) fn fields_changed(
    env: &Env,
    cx: &mut CastCx,
    t: &Type,
    v: &Value,
) -> Option<FieldsChanged> {
    ensure_sufficient(|| {
        match t {
            Type::Settled(s) => return fields_changed(env, cx, &s.typ, v),
            Type::TVar(tv) if let Some(b) = tv.binding() => {
                return fields_changed(env, cx, &b, v);
            }
            Type::App(c, a) if let Some(f) = Type::app_filled(c, a) => {
                return fields_changed(env, cx, &f, v);
            }
            _ => (),
        }
        let kept = matches!(
            v,
            Value::Array(_) | Value::Map(_) | Value::Error(_) | Value::Abstract(_)
        );
        let key = kept.then(|| t.node_key().map(|tk| (tk, val_key(v)))).flatten();
        if let Some(k) = key {
            if let Some((_, r)) = cx.fields_changed.get(&k) {
                return r.clone();
            }
            if !cx.fields_changed_active.insert(k) {
                cx.fields_changed_cuts += 1;
                return None;
            }
        }
        let cuts = cx.fields_changed_cuts;
        let none = || FieldsChanged::default();
        let res = match t {
            Type::Ref(tr) => cx
                .expand(env, t, tr)
                .and_then(|expanded| fields_changed(env, cx, &expanded, v)),
            Type::Set(ms) => {
                ms.iter().filter_map(|m| fields_changed(env, cx, m, v)).min()
            }
            Type::Struct(ts) => (|| {
                let have = rep::struct_fields(v)?;
                let mut shared = 0usize;
                let mut deep_dropped = DepthCounts::default();
                let mut outer_filled = 0usize;
                let mut deep_filled = DepthCounts::default();
                for (n, ft, _) in ts.iter() {
                    match rep::field_named(have, n) {
                        Some((_, fv)) => {
                            shared += 1;
                            let c = fields_changed(env, cx, ft, fv)?;
                            deep_dropped.add(&c.dropped);
                            deep_filled.add(&c.filled);
                        }
                        None => outer_filled += 1,
                    }
                }
                if shared == 0 && !ts.is_empty() {
                    return None;
                }
                Some(FieldsChanged {
                    dropped: DepthCounts::nest(have.len() - shared, deep_dropped),
                    filled: DepthCounts::nest(outer_filled, deep_filled),
                })
            })(),
            Type::Tuple(ts) => {
                rep::tuple_elems(v).filter(|es| es.len() == ts.len()).and_then(|es| {
                    ts.iter().zip(es).try_fold(none(), |acc, (t, v)| {
                        Some(acc.add(fields_changed(env, cx, t, v)?))
                    })
                })
            }
            Type::Variant(tag, ts, _) => rep::variant(v)
                .filter(|(t, es)| *t == tag && es.len() == ts.len())
                .and_then(|(_, es)| {
                    ts.iter().zip(es).try_fold(none(), |acc, (t, v)| {
                        Some(acc.add(fields_changed(env, cx, t, v)?))
                    })
                }),
            Type::Array(t) => rep::array_elems(v).and_then(|es| {
                es.iter().try_fold(none(), |acc, v| {
                    Some(acc.add(fields_changed(env, cx, t, v)?))
                })
            }),
            Type::List(t) => list::is_list(v).then_some(()).and_then(|()| {
                list::heads(v).try_fold(none(), |acc, head| {
                    Some(acc.add(fields_changed(env, cx, t, head)?))
                })
            }),
            Type::Map(m) => match v {
                Value::Map(vs) => vs.into_iter().try_fold(none(), |acc, (k, val)| {
                    let kc = fields_changed(env, cx, &m.key, k)?;
                    let vc = fields_changed(env, cx, &m.value, val)?;
                    Some(acc.add(kc).add(vc))
                }),
                _ => None,
            },
            Type::Error(e) => match v {
                Value::Error(inner) => fields_changed(env, cx, e, inner),
                _ => None,
            },
            Type::Abstract { id, .. } => (names_tag(env, id, v)
                || matches!(v, Value::Abstract(_)) && t.is_a(env, v))
            .then(none),
            Type::Primitive(p) => match rep::kind(v) {
                None => match v {
                    Value::Null => p.contains(Typ::Null).then(none),
                    Value::Error(_) => p.contains(Typ::Error).then(none),
                    Value::Abstract(_) => p.contains(Typ::Abstract).then(none),
                    Value::Array(_) => {
                        p.intersects(Typ::Array | Typ::Bytes | Typ::Map).then(none)
                    }
                    Value::Map(_) => p.intersects(Typ::Map | Typ::Array).then(none),
                    _ => (!(*p & !(Typ::Null | Typ::Error)).is_empty()).then(none),
                },
                Some(rep::Kind::Variant)
                    if p.contains(Typ::String)
                        && rep::variant(v).is_some_and(|(_, es)| es.is_empty()) =>
                {
                    Some(none())
                }
                Some(_) => None,
            },
            Type::Any | Type::TVar(_) | Type::App(..) => Some(none()),
            Type::Fn(_)
            | Type::ByRef(..)
            | Type::Bottom
            | Type::Param(_)
            | Type::Rigid(_)
            | Type::Scheme(_)
            | Type::Local(_)
            | Type::Hole
            | Type::Bound(_) => None,
            Type::Settled(_) => unreachable!("handled above"),
        };
        if let Some(k) = key {
            cx.fields_changed_active.remove(&k);
            if cx.fields_changed_cuts == cuts {
                cx.fields_changed.insert(k, (t.clone(), res.clone()));
            }
        }
        res
    })
}

/// The primitive tags a value of another type may share.
pub(super) const SHARED_PRIMS: BitFlags<Typ> = make_bitflags!(Typ::{Map | Error | Array});

/// Whether `target` directly admits the abstract type `(id, params)` without
/// converting it through `Cast::to_value`.
fn target_admits_abstract(
    env: &Env,
    seen: &mut Expanded<Type>,
    target: &Type,
    id: AbstractId,
    params: &TypSlice<Type>,
) -> bool {
    ensure_sufficient(|| {
        walk(seen, ref_at(target), false, |seen| match rep_head(env, target).as_deref() {
            None | Some(Type::Any | Type::Bottom) => true,
            Some(Type::Abstract { id: tid, params: tparams }) if *tid == id => {
                params.len() == tparams.len()
                    && params
                        .iter()
                        .zip(tparams.iter())
                        .all(|(a, b)| union_identical_in(env, a, b))
            }
            Some(Type::Set(ms)) => {
                ms.iter().any(|m| target_admits_abstract(env, seen, m, id, params))
            }
            _ => false,
        })
    })
}

/// First abstract type in `src` with no `Cast` implementation that casting
/// `src` to `target` would have to convert out of, or `None` if `src` can
/// legitimately cast to `target`.
// CR claude for claude: [structure/low] The same loop (skip a bottom member, stop at
// the first that casts, else give the first that doesn't) is written five times here:
// for the lower bounds of a rigid variable, a scheme and an open cell, for a source
// union's members and for a target union's. The three variable arms also repeat the
// push and pop on `beneath`, with a pop on each early return. One helper over an
// iterator of types, and one block that takes a variable's address and lower bounds and
// pops once, would remove about 70 lines and keep the five verdicts one rule.
// `open_collision` below already has an enum over the three kinds of variable
// (`OpenVar`, with `addr`) that the block can share, given a `lower`. Found by reading;
// not run. (t-cast-07)
pub(super) fn uncastable_source(
    env: &Env,
    seen: &mut RepSeen,
    beneath: &mut SmallVec<[usize; 8]>,
    target: &Type,
    src: &Type,
) -> Option<Type> {
    ensure_sufficient(|| {
        let Some(t_head) = rep_head(env, target) else {
            return None;
        };
        if matches!(&*t_head, Type::Any | Type::Bottom | Type::Hole | Type::Bound(_)) {
            return None;
        }
        // CR claude for claude: [bug/low] A cast out of a declared type variable is
        // judged by the variable's lower bounds only, and a declared variable has none,
        // so its written bound is never read: `'a: W |x: 'a| cast<string>(x)` over an
        // abstract `W` with no `Cast` impl passes the check and answers `InvalidCast`
        // at every call, where `|x: W| cast<string>(x)` is refused. `Type::holds` reads
        // lower bounds only as well, so `holds_ref` lets `'a: &i64 |x: 'a|
        // cast<i64>(x)` through. The same loop is written here for a rigid, a scheme
        // variable and an open cell. The `typed_bounds` loop at the end of the cell's
        // arm does not help: only a cell bound to a rigid or scheme variable reaches
        // it, and it reads the cell's own bounds, not that variable's. Judge the forms
        // in one arm: the lower bounds where there are any, else a rigid's or scheme
        // variable's `typed_bounds`, refused where any one of them is uncastable, since
        // each holds every value. For `holds_ref` it is the other way about: a value
        // can hold a reference only where every typed bound can. Make that change for
        // the cast's question alone, since `holds` answers many others. A cell still
        // open at the cast gathers bounds later, so judge it where the definition ends,
        // or the verdict depends on statement order. probe:
        // design/review-2026-12-26/repro/x-dup-cast-out-of-bounded-var.sh (x-dup-01)
        if let Type::Rigid(r) = src {
            let addr = r.slot_addr();
            if beneath.contains(&addr) {
                return None;
            }
            let lowers = r.lower();
            let mut first = None;
            let mut any_non_bottom = false;
            beneath.push(addr);
            for l in lowers.iter() {
                if matches!(rep_head(env, l).as_deref(), Some(Type::Bottom)) {
                    continue;
                }
                any_non_bottom = true;
                match uncastable_source(env, seen, beneath, target, l) {
                    Some(bad) => {
                        if first.is_none() {
                            first = Some(bad);
                        }
                    }
                    None => {
                        beneath.pop();
                        return None;
                    }
                }
            }
            beneath.pop();
            return any_non_bottom.then_some(first).flatten();
        }
        if let Type::Scheme(sr) = src {
            let addr = sr.slot_addr();
            if beneath.contains(&addr) {
                return None;
            }
            let lowers = sr.lower();
            let mut first = None;
            let mut any_non_bottom = false;
            beneath.push(addr);
            for l in lowers.iter() {
                if matches!(rep_head(env, l).as_deref(), Some(Type::Bottom)) {
                    continue;
                }
                any_non_bottom = true;
                match uncastable_source(env, seen, beneath, target, l) {
                    Some(bad) => {
                        if first.is_none() {
                            first = Some(bad);
                        }
                    }
                    None => {
                        beneath.pop();
                        return None;
                    }
                }
            }
            beneath.pop();
            return any_non_bottom.then_some(first).flatten();
        }
        if let Type::TVar(tv) = src {
            if let Some(b) = src.deref_cloned() {
                return uncastable_source(env, seen, beneath, target, &b);
            }
            if let Some(c) = tv.open_cell() {
                let addr = c.cell_addr();
                if beneath.contains(&addr) {
                    return None;
                }
                let lowers = c.cell_lower();
                let mut first = None;
                let mut any_non_bottom = false;
                beneath.push(addr);
                for l in lowers.iter() {
                    if matches!(rep_head(env, l).as_deref(), Some(Type::Bottom)) {
                        continue;
                    }
                    any_non_bottom = true;
                    match uncastable_source(env, seen, beneath, target, l) {
                        Some(bad) => {
                            if first.is_none() {
                                first = Some(bad);
                            }
                        }
                        None => {
                            beneath.pop();
                            return None;
                        }
                    }
                }
                beneath.pop();
                return any_non_bottom.then_some(first).flatten();
            }
            let bounds = tv.typed_bounds(env);
            for b in bounds.iter() {
                if let Some(bad) = uncastable_source(env, seen, beneath, target, b) {
                    return Some(bad);
                }
            }
            return None;
        }
        if let Type::App(c, a) = src {
            return Type::app_filled(c, a)
                .and_then(|f| uncastable_source(env, seen, beneath, target, &f));
        }
        let at = seen.pair_at(env, target, src);
        walk(seen, at, None, |seen| {
            let Some(s_head) = rep_head(env, src) else {
                return None;
            };
            match &*s_head {
                Type::Any | Type::Bottom => None,
                Type::Set(ms) => {
                    let mut first = None;
                    let mut any_non_bottom = false;
                    for m in ms.iter() {
                        if matches!(rep_head(env, m).as_deref(), Some(Type::Bottom)) {
                            continue;
                        }
                        any_non_bottom = true;
                        match uncastable_source(env, seen, beneath, target, m) {
                            Some(bad) => {
                                if first.is_none() {
                                    first = Some(bad);
                                }
                            }
                            None => return None,
                        }
                    }
                    any_non_bottom.then_some(first).flatten()
                }
                Type::Abstract { id, params } => {
                    if target_admits_abstract(
                        env,
                        &mut Expanded::default(),
                        target,
                        *id,
                        params,
                    ) {
                        return None;
                    }
                    if !env.casts_type(*id, params) {
                        return Some(s_head.into_owned());
                    }
                    if env.written_as_representation_type(*id, params)
                        && let Some(rep) = env.abstract_reps.get(id)
                    {
                        let inner = rep.instantiate_with(params);
                        let pair = Some((
                            seen.seen.param_id(target, env),
                            seen.seen.param_id(&s_head, env),
                        ));
                        return walk(seen, pair, None, |seen| {
                            uncastable_source(env, seen, beneath, target, &inner)
                        });
                    }
                    None
                }
                _ => match (&*t_head, &*s_head) {
                    (Type::Set(ts), _) => {
                        let mut first = None;
                        let mut any_non_bottom = false;
                        for t in ts.iter() {
                            if matches!(rep_head(env, t).as_deref(), Some(Type::Bottom)) {
                                continue;
                            }
                            any_non_bottom = true;
                            match uncastable_source(env, seen, beneath, t, src) {
                                Some(bad) => {
                                    if first.is_none() {
                                        first = Some(bad);
                                    }
                                }
                                None => return None,
                            }
                        }
                        any_non_bottom.then_some(first).flatten()
                    }
                    (Type::Tuple(ts), Type::Tuple(ss)) if ts.len() == ss.len() => ts
                        .iter()
                        .zip(ss.iter())
                        .find_map(|(t, s)| uncastable_source(env, seen, beneath, t, s)),
                    (Type::Struct(ts), Type::Struct(ss)) => {
                        ts.iter().find_map(|(tn, tt, _)| {
                            ss.iter().find(|(sn, _, _)| sn == tn).and_then(
                                |(_, st, _)| {
                                    uncastable_source(env, seen, beneath, tt, st)
                                },
                            )
                        })
                    }
                    (Type::Variant(tt, ts, _), Type::Variant(st, ss, _))
                        if tt == st && ts.len() == ss.len() =>
                    {
                        ts.iter().zip(ss.iter()).find_map(|(t, s)| {
                            uncastable_source(env, seen, beneath, t, s)
                        })
                    }
                    (Type::Error(te), Type::Error(se)) => {
                        uncastable_source(env, seen, beneath, te, se)
                    }
                    _ => None,
                },
            }
        })
    })
}

/// Whether a value of `t` may also be a value of a type `t` doesn't hold:
/// a Rust-backed abstract's values carry only its id, so one with
/// parameters shares its form with its other instantiations. A tuple,
/// struct or payload variant shares a form only where one of its parts
/// does; a list does because nil passes any list's test.
pub(in crate::typ) fn shares_form(env: &Env, t: &Type) -> bool {
    fn go(env: &Env, seen: &mut Expanded<Type>, t: &Type) -> bool {
        ensure_sufficient(|| {
            walk(seen, ref_at(t), false, |seen| {
                let head = rep_head(env, t);
                let found = seen
                    .once_node(head.as_deref(), |seen| {
                        let r = match head.as_deref() {
                            Some(Type::Abstract { id, params }) => {
                                !params.is_empty() && !env.abstract_reps.contains_key(id)
                            }
                            None | Some(Type::Bottom) => false,
                            Some(Type::Variant(_, ps, _)) | Some(Type::Tuple(ps)) => {
                                ps.iter().any(|p| go(env, seen, p))
                            }
                            Some(Type::Struct(fs)) => {
                                fs.iter().any(|(_, t, _)| go(env, seen, t))
                            }
                            Some(Type::Primitive(p)) => p.intersects(SHARED_PRIMS),
                            Some(Type::Set(ts)) => ts.iter().any(|t| go(env, seen, t)),
                            Some(_) => true,
                        };
                        r.then_some(())
                    })
                    .is_some();
                seen.keep(head);
                found
            })
        })
    }
    go(env, &mut Expanded::default(), t)
}

/// How a runtime-form judgment reads an open cell.
#[derive(Clone, Copy, PartialEq, Eq)]
pub enum Open {
    /// As no type yet: nothing collides with it. Inference may still
    /// fill it.
    Benign,
    /// As any type it may yet bind: it collides with another open cell
    /// and with every type whose form another type shares.
    Unknown,
}

/// Why one of `a` and `b`, an open cell [`Open::Unknown`] reads as any
/// type it may yet bind, collides with the other: it may share the
/// other's form. A bound that is a type holds every value of the cell, so
/// a cell with such bounds collides only where each of them does, each
/// judged on a walk of its own: the pairs a bound that collides held clear
/// are not clear for the rest of `seen`'s walk.
fn open_collision(
    env: &Env,
    seen: &mut RepSeen,
    a: &Type,
    b: &Type,
) -> Option<Indiscernible> {
    enum OpenVar<'a> {
        Cell(crate::typ::TVar),
        Rigid(&'a crate::typ::RigidRef),
        Scheme(&'a crate::typ::SchemeRef),
    }
    impl OpenVar<'_> {
        fn addr(&self) -> usize {
            match self {
                Self::Cell(c) => c.cell_addr(),
                Self::Rigid(r) => r.slot_addr(),
                Self::Scheme(sr) => sr.slot_addr(),
            }
        }
        fn has_no_error(&self) -> bool {
            match self {
                Self::Cell(c) => c.cell_above().contains(&Type::Bound(Bound::NoError)),
                Self::Rigid(r) => r.bounds().contains(&Type::Bound(Bound::NoError)),
                Self::Scheme(sr) => sr.bounds().contains(&Type::Bound(Bound::NoError)),
            }
        }
        fn typed_bounds(&self, env: &Env) -> SmallVec<[Type; 1]> {
            match self {
                Self::Cell(c) => c.typed_bounds(env),
                Self::Rigid(r) => r.typed_bounds(env),
                Self::Scheme(sr) => sr.typed_bounds(env),
            }
        }
    }
    fn open(t: &Type) -> Option<OpenVar<'_>> {
        match t {
            Type::TVar(tv) => tv.open_cell().map(OpenVar::Cell),
            Type::Rigid(r) => Some(OpenVar::Rigid(r)),
            Type::Scheme(sr) => Some(OpenVar::Scheme(sr)),
            _ => None,
        }
    }
    let pair = || Some(Indiscernible::Pair(a.clone(), b.clone()));
    let mut beside = |cell: &OpenVar<'_>, t: &Type| {
        // a `NoError` cell is never an error, so it shares no error's form
        if cell.has_no_error() && error_only(env, t) {
            return None;
        }
        let typed = cell.typed_bounds(env);
        if typed.is_empty() {
            return shares_form(env, t).then(pair).flatten();
        }
        for b in typed.iter() {
            let walk = &mut RepSeen::default();
            let found = rep_collision(env, walk, Subject::Beside, Open::Unknown, t, b);
            seen.env_read |= walk.env_read;
            found?;
        }
        pair()
    };
    match (open(a), open(b)) {
        (Some(x), Some(y)) => (x.addr() != y.addr()).then(pair).flatten(),
        (Some(x), None) => beside(&x, b),
        (None, Some(y)) => beside(&y, a),
        (None, None) => None,
    }
}

impl TVar {
    /// The bounds of this cell that are types, each holding every value
    /// of it: its constraints less the marker bounds (`Concrete`, a
    /// trait) a runtime test can't see.
    pub fn typed_bounds(&self, env: &Env) -> SmallVec<[Type; 1]> {
        let mut bounds = self.cell_above();
        bounds.retain(|b| rep_head(env, b).is_some());
        bounds
    }
}

impl crate::typ::RigidRef {
    /// The bounds of this rigid variable that are types, each holding every
    /// value of it: its bounds less marker bounds (`Concrete`, a trait).
    pub fn typed_bounds(&self, env: &Env) -> SmallVec<[Type; 1]> {
        let mut bounds: SmallVec<[Type; 1]> = self.bounds().iter().cloned().collect();
        bounds.retain(|b| rep_head(env, b).is_some());
        bounds
    }
}

impl crate::typ::SchemeRef {
    /// The bounds of this scheme variable that are types, each holding every
    /// value of it: its bounds less marker bounds (`Concrete`, a trait).
    pub fn typed_bounds(&self, env: &Env) -> SmallVec<[Type; 1]> {
        let mut bounds: SmallVec<[Type; 1]> = self.bounds().iter().cloned().collect();
        bounds.retain(|b| rep_head(env, b).is_some());
        bounds
    }
}

/// Whether every value of `t` is an error.
pub(super) fn error_only(env: &Env, t: &Type) -> bool {
    ensure_sufficient(|| match rep_head(env, t).as_deref() {
        Some(Type::Error(_)) => true,
        Some(Type::Primitive(p)) => *p == BitFlags::from(Typ::Error),
        Some(Type::Set(ts)) => ts.iter().all(|t| error_only(env, t)),
        _ => false,
    })
}

/// The primitive tags a value of the (non-primitive) head `t` has; a
/// tuple, struct, variant or list has none, its marker sets it apart.
fn rep_prims(t: &Type) -> BitFlags<Typ> {
    match t {
        Type::Map { .. } => Typ::Map.into(),
        Type::Error(_) => Typ::Error.into(),
        Type::Array(_) => Typ::Array.into(),
        _ => BitFlags::empty(),
    }
}

/// The applications a walk has expanded, each once.
pub(super) struct Expanded<
    K: std::hash::Hash + Eq + 'static,
    N: std::hash::Hash + Eq + 'static = crate::typ::NodeKey,
> {
    seen: RefHist<AHashSet<K>>,
    /// The shared nodes (or pairs of them) the walk found nothing under,
    /// so a type that shares them (a DAG) is walked once.
    clear: LPooled<AHashSet<N>>,
    /// The heads the walk built, alive until it ends: a node `clear`
    /// holds keeps its address.
    built: LPooled<Vec<Type>>,
    /// How many applications the walk is inside.
    depth: usize,
    /// Whether the walk read what the environment says of a type (an
    /// abstract's implementations or representation, a head it could not
    /// resolve): a verdict it reached holds in this environment only.
    env_read: bool,
    /// Whether the walk passes over a product no value of the other side
    /// passes ([`parts_collision`]).
    told: bool,
    /// Skip closed-vs-closed leaf collisions (scan only for open-cell
    /// collisions).
    open_only: bool,
}

impl<K: std::hash::Hash + Eq + 'static, N: std::hash::Hash + Eq + 'static> Default
    for Expanded<K, N>
{
    fn default() -> Self {
        Self {
            seen: RefHist::new(),
            clear: LPooled::take(),
            built: LPooled::take(),
            depth: 0,
            env_read: false,
            told: false,
            open_only: false,
        }
    }
}

impl<K: std::hash::Hash + Eq + 'static, N: std::hash::Hash + Eq + 'static>
    Expanded<K, N>
{
    /// Keep a head the walk built alive until it ends.
    pub(super) fn keep(&mut self, head: Option<Cow<'_, Type>>) {
        if let Some(Cow::Owned(t)) = head {
            self.built.push(t)
        }
    }
}

impl<K: std::hash::Hash + Eq + 'static> Expanded<K, crate::typ::NodeKey> {
    /// `body` over the node `t`, unless the walk found nothing under it
    /// already; pins `t` in `built` when recording it as clear.
    pub(super) fn once_node<R>(
        &mut self,
        t: Option<&Type>,
        body: impl FnOnce(&mut Self) -> Option<R>,
    ) -> Option<R> {
        let key = t.and_then(Type::part_key);
        if key.as_ref().is_some_and(|n| self.clear.contains(n)) {
            return None;
        }
        let r = body(self);
        if r.is_none()
            && let (Some(n), Some(t)) = (key, t)
            && self.clear.insert(n)
        {
            self.built.push(t.clone());
        }
        r
    }
}

/// `body` inside the application `at`: `again` when the walk expanded it
/// already. A typedef is neither expansive nor non-contractive
/// ([`Env::deftype`]), so a type unfolds to finitely many applications
/// and the walk ends.
pub(super) fn walk<
    K: std::hash::Hash + Eq + 'static,
    N: std::hash::Hash + Eq + 'static,
    R,
>(
    seen: &mut Expanded<K, N>,
    at: Option<K>,
    again: R,
    body: impl FnOnce(&mut Expanded<K, N>) -> R,
) -> R {
    let Some(k) = at else { return body(seen) };
    if !seen.seen.insert(k) {
        return again;
    }
    seen.depth += 1;
    let r = body(seen);
    seen.depth -= 1;
    r
}

/// Pairs already on the walk, each side by the id of its structure
/// ([`RefHist::param_id`]); a finite witness never revisits one.
pub(super) type RepSeen =
    Expanded<(usize, usize), (crate::typ::NodeKey, crate::typ::NodeKey)>;

impl RepSeen {
    /// `body` over the node pair `(a, b)`, unless the walk found nothing
    /// under it already; pins both nodes in `built` when recording clear.
    pub(super) fn once_pair<R>(
        &mut self,
        a: Option<&Type>,
        b: Option<&Type>,
        body: impl FnOnce(&mut Self) -> Option<R>,
    ) -> Option<R> {
        let key = a.and_then(Type::part_key).zip(b.and_then(Type::part_key));
        if key.as_ref().is_some_and(|n| self.clear.contains(n)) {
            return None;
        }
        let r = body(self);
        if r.is_none()
            && let (Some(n), Some(a), Some(b)) = (key, a, b)
            && self.clear.insert(n)
        {
            self.built.push(a.clone());
            self.built.push(b.clone());
        }
        r
    }
    /// The pair a walk is at where a side names a type. An id reads each
    /// shared node of its side once, so a side that shares its parts (a
    /// difference of two recursive unions) costs its nodes, not its
    /// unfolding.
    pub(super) fn pair_at(
        &mut self,
        env: &Env,
        a: &Type,
        b: &Type,
    ) -> Option<(usize, usize)> {
        (matches!(a, Type::Ref(_)) || matches!(b, Type::Ref(_)))
            .then(|| (self.seen.param_id(a, env), self.seen.param_id(b, env)))
    }
}

fn ref_at(t: &Type) -> Option<Type> {
    matches!(t, Type::Ref(_)).then(|| t.clone())
}

/// An abstract type a walk is about to look through, keyed like a named
/// type: a representation may name its own type.
fn abstract_at(t: &Type) -> Option<Type> {
    matches!(t, Type::Abstract { .. }).then(|| t.clone())
}

/// What an abstract type's values compare by without an implementation
/// of the corresponding comparison trait: its representation, its
/// parameters substituted (`design/tvar_constraints.md`). A Rust-backed
/// abstract has none to look into, and one with an implementation is
/// what the implementation says.
fn compared_rep(
    env: &Env,
    id: AbstractId,
    params: &[Type],
    kind: CoreTrait,
) -> Option<Type> {
    if env.implements_type(kind, id, params) {
        return None;
    }
    Some(env.abstract_reps.get(&id)?.instantiate_with(params))
}

/// Whether two heads [`rep_collision`]'s own arms did not decide share a
/// runtime form: a primitive and a head whose form holds it, two
/// references, or two function types.
fn rep_overlaps(a: &Type, b: &Type) -> bool {
    match (a, b) {
        (Type::Primitive(p), t) | (t, Type::Primitive(p)) => p.intersects(rep_prims(t)),
        (Type::ByRef(..), Type::ByRef(..)) | (Type::Fn(_), Type::Fn(_)) => true,
        _ => false,
    }
}

/// What `a` is to a runtime-form judgment.
#[derive(Clone, Copy, PartialEq, Eq)]
enum Subject {
    /// A type beside `b`.
    Beside,
    /// A select arm's test whose cells, bound or open, are parts the arm
    /// binds and does not test; a union of the test's types every value
    /// of a member it holds ([`holds`]).
    Binds,
}

/// Whether `t`, a part of a select arm's test, is `b` or a union holding
/// it, `b` a head no union: a value of `b` that passes the test there is
/// typed `b` ([`Type::matching_type`]), whatever else of `t` shares its
/// form. A name the search has expanded (`unfolded`) is not read again.
fn holds(env: &Env, unfolded: &mut Unfolded, t: &Type, b: &Type) -> bool {
    ensure_sufficient(|| {
        #[cfg(test)]
        WRITTEN_HOLDS.with(|n| n.set(n.get() + 1));
        if let Type::Ref(tr) = t
            && tr.resolve_in(env).is_some()
            && !unfolded.first(t)
        {
            return false;
        }
        match rep_head(env, t).as_deref() {
            Some(Type::Set(ts)) => ts.iter().any(|t| holds(env, unfolded, t, b)),
            Some(h) => union_identical_in(env, h, b),
            None => false,
        }
    })
}

/// How many pairs one [`may_pass`] walk judges: past it, a pair may pass.
const MAX_PASS_PAIRS: u32 = 1 << 12;

/// A [`may_pass`] walk: the pairs of names it met, `None` while one is in
/// progress, and how many pairs it has judged.
struct Passes {
    names: RefHist<AHashMap<(usize, usize), Option<bool>>>,
    pairs: u32,
}

/// Whether a value of `b` may pass the run-time test ([`Type::is_a`]) for
/// `a`, a part of a select arm's test, whose cells pass every value where
/// `binds`: true wherever a head is not decided, a pair of names is met
/// inside itself, or the walk is past its budget. An empty array, list or
/// map passes the test for any, and a reference or function the test for
/// any other.
fn may_pass(env: &Env, seen: &mut Passes, binds: bool, a: &Type, b: &Type) -> bool {
    if binds && matches!(a, Type::TVar(_) | Type::Rigid(_) | Type::Scheme(_)) {
        return true;
    }
    seen.pairs += 1;
    if seen.pairs > MAX_PASS_PAIRS {
        return true;
    }
    ensure_sufficient(|| {
        let at = (matches!(a, Type::Ref(_)) || matches!(b, Type::Ref(_)))
            .then(|| (seen.names.param_id(a, env), seen.names.param_id(b, env)));
        if let Some(at) = at {
            match seen.names.get(&at) {
                Some(r) => return r.unwrap_or(true),
                None => seen.names.insert(at, None),
            };
        }
        let r = match (rep_head(env, a), rep_head(env, b)) {
            (Some(a), Some(b)) => heads_may_pass(env, seen, binds, &a, &b),
            _ => true,
        };
        if let Some(at) = at {
            seen.names.insert(at, Some(r));
        }
        r
    })
}

/// [`may_pass`] of two heads.
fn heads_may_pass(env: &Env, seen: &mut Passes, binds: bool, a: &Type, b: &Type) -> bool {
    let opaque =
        |t: &Type| matches!(t, Type::Abstract { .. } | Type::ByRef(..) | Type::Fn(_));
    let mut pass = |x: &Type, y: &Type| may_pass(env, seen, binds, x, y);
    match (a, b) {
        (Type::Bottom, _) | (_, Type::Bottom) => true,
        (Type::Set(ts), _) => ts.iter().any(|t| pass(t, b)),
        (_, Type::Set(ts)) => ts.iter().any(|t| pass(a, t)),
        (Type::Primitive(p), Type::Primitive(q)) => p.intersects(*q),
        (Type::Primitive(p), t) | (t, Type::Primitive(p)) => match t {
            Type::Tuple(_) | Type::Struct(_) | Type::Variant(..) | Type::List(_) => false,
            Type::Array(_) | Type::Map(_) | Type::Error(_) => p.intersects(rep_prims(t)),
            _ => p.contains(Typ::Abstract),
        },
        (Type::Error(x), Type::Error(y)) => pass(x, y),
        (Type::Tuple(x), Type::Tuple(y)) => {
            x.len() == y.len() && x.iter().zip(y.iter()).all(|(x, y)| pass(x, y))
        }
        (Type::Struct(x), Type::Struct(y)) => {
            x.len() == y.len()
                && x.iter().zip(y.iter()).all(|(x, y)| x.0 == y.0 && pass(&x.1, &y.1))
        }
        (Type::Variant(x, xa, _), Type::Variant(y, ya, _)) => {
            x == y
                && xa.len() == ya.len()
                && xa.iter().zip(ya.iter()).all(|(x, y)| pass(x, y))
        }
        (a, b) => {
            mem::discriminant(a) == mem::discriminant(b) || (opaque(a) && opaque(b))
        }
    }
}

/// The collision of two products part by part: the first one a part
/// holds. A walk that tells ([`test_collision`]) passes over a select
/// arm's test one of whose parts passes no value of its counterpart.
fn parts_collision<'a>(
    env: &Env,
    seen: &mut RepSeen,
    subject: Subject,
    open: Open,
    parts: impl Iterator<Item = (&'a Type, &'a Type)> + Clone,
) -> Option<Indiscernible> {
    let first = |seen: &mut RepSeen| {
        parts.clone().find_map(|(x, y)| rep_collision(env, seen, subject, open, x, y))
    };
    if !seen.told {
        return first(seen);
    }
    let passes = &mut Passes { names: RefHist::new(), pairs: 0 };
    let binds = subject == Subject::Binds;
    match parts.clone().all(|(x, y)| may_pass(env, passes, binds, x, y)) {
        true => first(seen),
        false => None,
    }
}

/// A run-time test `a` against `b`, what else reaches it. A walk holds
/// the pairs it met clear, so it ends at its first collision: a second
/// walk, made where the first found one, passes over what a part tells.
fn test_collision(
    env: &Env,
    subject: Subject,
    open: Open,
    a: &Type,
    b: &Type,
) -> Option<Indiscernible> {
    let judge = |told: bool| {
        let seen = &mut RepSeen { told, ..RepSeen::default() };
        rep_collision(env, seen, subject, open, a, b)
    };
    judge(false).and_then(|_| judge(true))
}

fn test_collision_open_only(
    env: &Env,
    subject: Subject,
    a: &Type,
    b: &Type,
) -> Option<Indiscernible> {
    let judge = |told: bool| {
        let seen = &mut RepSeen { told, open_only: true, ..RepSeen::default() };
        rep_collision(env, seen, subject, Open::Unknown, a, b)
    };
    judge(false).and_then(|_| judge(true))
}

/// Strict structural identity expanding transparent aliases and filled
/// type applications in `env`, without renaming distinct unbound `TVar`s.
fn strictly_identical_in(env: &Env, a: &Type, b: &Type) -> bool {
    fn flatten_set(
        env: &Env,
        t: &Type,
        out: &mut SmallVec<[Type; 8]>,
        prims: &mut BitFlags<Typ>,
        seen_defs: &mut SmallVec<[RefKey; 4]>,
    ) {
        ensure_sufficient(|| match t {
            Type::Settled(s) => flatten_set(env, &s.typ, out, prims, seen_defs),
            Type::TVar(tv) => match tv.binding() {
                Some(b) => flatten_set(env, &b, out, prims, seen_defs),
                None => out.push(t.clone()),
            },
            Type::App(c, arg) => match Type::app_filled(c, arg) {
                Some(f) => flatten_set(env, &f, out, prims, seen_defs),
                None => out.push(t.clone()),
            },
            Type::Set(ms) => {
                for m in ms.iter() {
                    flatten_set(env, m, out, prims, seen_defs);
                }
            }
            Type::Primitive(p) => *prims |= *p,
            Type::Ref(tr) => {
                if let Some(k) = ref_key(tr)
                    && !seen_defs.contains(&k)
                    && let Ok(u) = t.lookup_ref(env)
                {
                    seen_defs.push(k);
                    flatten_set(env, &u, out, prims, seen_defs);
                    seen_defs.pop();
                    return;
                }
                out.push(t.clone());
            }
            _ => out.push(t.clone()),
        })
    }
    fn go(env: &Env, seen: &mut RepSeen, a: &Type, b: &Type) -> bool {
        ensure_sufficient(|| {
            match a {
                Type::Settled(s) => return go(env, seen, &s.typ, b),
                Type::TVar(tv) => {
                    if let Some(x) = tv.binding() {
                        return go(env, seen, &x, b);
                    }
                }
                Type::App(c, arg) => {
                    if let Some(f) = Type::app_filled(c, arg) {
                        return go(env, seen, &f, b);
                    }
                }
                _ => (),
            }
            match b {
                Type::Settled(s) => return go(env, seen, a, &s.typ),
                Type::TVar(tv) => {
                    if let Some(x) = tv.binding() {
                        return go(env, seen, a, &x);
                    }
                }
                Type::App(c, arg) => {
                    if let Some(f) = Type::app_filled(c, arg) {
                        return go(env, seen, a, &f);
                    }
                }
                _ => (),
            }
            if let (Type::TVar(x), Type::TVar(y)) = (a, b) {
                return x.same_cell(y);
            }
            if let (Type::Rigid(x), Type::Rigid(y)) = (a, b) {
                return x.same_rigid(y);
            }
            if let (Type::Scheme(x), Type::Scheme(y)) = (a, b) {
                return x.same_scheme(y);
            }
            if let (Type::Ref(r0), Type::Ref(r1)) = (a, b)
                && r0.same_definition(r1, env)
                && r0.params.len() == r1.params.len()
                && r0
                    .params
                    .iter()
                    .zip(r1.params.iter())
                    .all(|(p, q)| go(env, seen, p, q))
            {
                return true;
            }
            let at = seen.pair_at(env, a, b);
            walk(seen, at, true, |seen| {
                let ea = match a {
                    Type::Ref(_) => match a.lookup_ref(env) {
                        Ok(u) => Some(u),
                        Err(_) => None,
                    },
                    _ => None,
                };
                let eb = match b {
                    Type::Ref(_) => match b.lookup_ref(env) {
                        Ok(u) => Some(u),
                        Err(_) => None,
                    },
                    _ => None,
                };
                if ea.is_some() || eb.is_some() {
                    let a2 = ea.as_ref().unwrap_or(a);
                    let b2 = eb.as_ref().unwrap_or(b);
                    return go(env, seen, a2, b2);
                }
                let node =
                    (seen.depth == 0).then(|| a.part_key().zip(b.part_key())).flatten();
                if node.as_ref().is_some_and(|n| seen.clear.contains(n)) {
                    return true;
                }
                let ok = match (a, b) {
                    (Type::TVar(x), Type::TVar(y)) => x.same_cell(y),
                    (Type::Rigid(x), Type::Rigid(y)) => x.same_rigid(y),
                    (Type::Scheme(x), Type::Scheme(y)) => x.same_scheme(y),
                    (Type::Bottom, Type::Bottom)
                    | (Type::Any, Type::Any)
                    | (Type::Hole, Type::Hole) => true,
                    (Type::Bound(x), Type::Bound(y)) => x == y,
                    (Type::Primitive(x), Type::Primitive(y)) => x == y,
                    (Type::App(c0, a0), Type::App(c1, a1)) => {
                        go(env, seen, c0, c1) && go(env, seen, a0, a1)
                    }
                    (
                        Type::Abstract { id: i0, params: p0 },
                        Type::Abstract { id: i1, params: p1 },
                    ) => {
                        i0 == i1
                            && p0.len() == p1.len()
                            && p0.iter().zip(p1.iter()).all(|(x, y)| go(env, seen, x, y))
                    }
                    (Type::Error(x), Type::Error(y))
                    | (Type::Array(x), Type::Array(y))
                    | (Type::List(x), Type::List(y)) => go(env, seen, x, y),
                    (Type::ByRef(m0, x), Type::ByRef(m1, y)) => {
                        m0 == m1 && go(env, seen, x, y)
                    }
                    (Type::Map(m0), Type::Map(m1)) => {
                        go(env, seen, &m0.key, &m1.key)
                            && go(env, seen, &m0.value, &m1.value)
                    }
                    (Type::Tuple(xs), Type::Tuple(ys)) => {
                        xs.len() == ys.len()
                            && xs.iter().zip(ys.iter()).all(|(x, y)| go(env, seen, x, y))
                    }
                    (Type::Struct(xs), Type::Struct(ys)) => {
                        xs.len() == ys.len()
                            && xs.iter().zip(ys.iter()).all(|((n0, x, _), (n1, y, _))| {
                                n0 == n1 && go(env, seen, x, y)
                            })
                    }
                    (Type::Variant(t0, xs, _), Type::Variant(t1, ys, _)) => {
                        t0 == t1
                            && xs.len() == ys.len()
                            && xs.iter().zip(ys.iter()).all(|(x, y)| go(env, seen, x, y))
                    }
                    (Type::Set(_), _) | (_, Type::Set(_)) => {
                        let (mut m0, mut p0) = (SmallVec::new(), BitFlags::empty());
                        let (mut m1, mut p1) = (SmallVec::new(), BitFlags::empty());
                        flatten_set(env, a, &mut m0, &mut p0, &mut SmallVec::new());
                        flatten_set(env, b, &mut m1, &mut p1, &mut SmallVec::new());
                        if p0 != p1 {
                            false
                        } else {
                            // Deduplicate equivalent members on each side before comparing.
                            let mut u0: SmallVec<[&Type; 8]> = SmallVec::new();
                            for x in &m0 {
                                if !u0.iter().any(|y| go(env, seen, x, y)) {
                                    u0.push(x);
                                }
                            }
                            let mut u1: SmallVec<[&Type; 8]> = SmallVec::new();
                            for x in &m1 {
                                if !u1.iter().any(|y| go(env, seen, x, y)) {
                                    u1.push(x);
                                }
                            }
                            u0.len() == u1.len()
                                && u0
                                    .iter()
                                    .all(|x| u1.iter().any(|y| go(env, seen, x, y)))
                        }
                    }
                    (Type::Fn(f0), Type::Fn(f1)) => {
                        f0.args.len() == f1.args.len()
                            && f0.quantifiers.len() == f1.quantifiers.len()
                            && f0.args.iter().zip(f1.args.iter()).all(|(x, y)| {
                                x.kind.same_shape(&y.kind)
                                    && go(env, seen, &x.typ, &y.typ)
                                    && match (x.kind.default(), y.kind.default()) {
                                        (Some(da), Some(db)) => {
                                            go(env, seen, da.of(&x.typ), db.of(&y.typ))
                                        }
                                        _ => true,
                                    }
                            })
                            && match (&f0.vargs, &f1.vargs) {
                                (None, None) => true,
                                (Some(x), Some(y)) => go(env, seen, x, y),
                                _ => false,
                            }
                            && go(env, seen, &f0.rtype, &f1.rtype)
                            && go(env, seen, &f0.throws, &f1.throws)
                    }
                    _ => false,
                };
                if ok
                    && let Some(n) = node
                    && seen.clear.insert(n)
                {
                    seen.built.push(a.clone());
                    seen.built.push(b.clone());
                }
                ok
            })
        })
    }
    go(env, &mut RepSeen::default(), a, b)
}

/// Two parts of `a` and `b` a runtime test can't tell apart.
fn rep_collision(
    env: &Env,
    seen: &mut RepSeen,
    subject: Subject,
    open: Open,
    a: &Type,
    b: &Type,
) -> Option<Indiscernible> {
    if subject == Subject::Binds
        && matches!(a, Type::TVar(_) | Type::Rigid(_) | Type::Scheme(_))
    {
        return None;
    }
    ensure_sufficient(|| {
        let at = seen.pair_at(env, a, b);
        walk(seen, at, None, |seen| {
            let pairs =
                |seen: &mut RepSeen, xs: &mut dyn Iterator<Item = (&Type, &Type)>| {
                    xs.map(|(x, y)| rep_collision(env, seen, subject, open, x, y))
                        .find(Option::is_some)
                        .flatten()
                };
            let (ha, hb) = (rep_head(env, a), rep_head(env, b));
            seen.env_read |= ha.is_none() || hb.is_none();
            let r = seen.once_pair(ha.as_deref(), hb.as_deref(), |seen| {
                let (Some(ha), Some(hb)) = (ha.as_deref(), hb.as_deref()) else {
                    // an open side meets each member of a union on the other
                    return match (open, ha.as_deref(), hb.as_deref()) {
                        (Open::Benign, _, _) => None,
                        (Open::Unknown, _, Some(Type::Set(ts))) => {
                            pairs(seen, &mut ts.iter().map(|t| (a, t)))
                        }
                        (Open::Unknown, Some(Type::Set(ts)), _) => {
                            pairs(seen, &mut ts.iter().map(|t| (t, b)))
                        }
                        (Open::Unknown, _, _) => open_collision(env, seen, a, b),
                    };
                };
                let (a, b) = (ha, hb);
                let mut pairs =
                    |xs: &mut dyn Iterator<Item = (&Type, &Type)>| pairs(seen, xs);
                match (a, b) {
                    (Type::Bottom, _) | (_, Type::Bottom) => None,
                    (Type::Set(_), Type::Set(ts)) if subject != Subject::Beside => {
                        pairs(&mut ts.iter().map(|t| (a, t)))
                    }
                    (Type::Set(_), _)
                        if subject != Subject::Beside
                            && holds(env, &mut Unfolded::default(), a, b) =>
                    {
                        None
                    }
                    (Type::Set(ts), _) => pairs(&mut ts.iter().map(|t| (t, b))),
                    (_, Type::Set(ts)) => pairs(&mut ts.iter().map(|t| (a, t))),
                    (Type::Primitive(_), Type::Primitive(_)) => None,
                    (Type::Array(x), Type::Array(y))
                    | (Type::List(x), Type::List(y))
                    | (Type::Error(x), Type::Error(y)) => {
                        pairs(&mut std::iter::once((&**x, &**y)))
                    }
                    (Type::Map(m0), Type::Map(m1)) => pairs(
                        &mut [(&m0.key, &m1.key), (&m0.value, &m1.value)].into_iter(),
                    ),
                    (Type::Tuple(x), Type::Tuple(y)) if x.len() == y.len() => {
                        let parts = x.iter().zip(y.iter());
                        parts_collision(env, seen, subject, open, parts)
                    }
                    (Type::Struct(x), Type::Struct(y))
                        if x.len() == y.len()
                            && x.iter().zip(y.iter()).all(|(x, y)| x.0 == y.0) =>
                    {
                        let parts = x.iter().zip(y.iter()).map(|(x, y)| (&x.1, &y.1));
                        parts_collision(env, seen, subject, open, parts)
                    }
                    (Type::Variant(x, xa, _), Type::Variant(y, ya, _))
                        if x == y && xa.len() == ya.len() =>
                    {
                        let parts = xa.iter().zip(ya.iter());
                        parts_collision(env, seen, subject, open, parts)
                    }
                    // the tag tells them apart
                    (Type::Variant(x, _, _), Type::Variant(y, _, _)) if x != y => None,
                    // a Graphix-minted value carries its params and the test compares
                    // them; a Rust-backed one carries only its id, so two of its
                    // instantiations share one runtime form
                    (
                        a @ Type::Abstract { id: x, params: px },
                        b @ Type::Abstract { id: y, params: py },
                    ) if x == y => {
                        if seen.open_only {
                            return None;
                        }
                        seen.env_read = true;
                        let rust_backed = env.abstract_reps.get(x).is_none();
                        let same = px.len() == py.len()
                            && px
                                .iter()
                                .zip(py.iter())
                                .all(|(p, q)| strictly_identical_in(env, p, q));
                        (rust_backed && !same)
                            .then(|| Indiscernible::Pair(a.clone(), b.clone()))
                    }

                    // a runtime test can't tell a reference's mutability
                    (Type::ByRef(m0, x), Type::ByRef(m1, y)) => {
                        if seen.open_only {
                            return None;
                        }
                        seen.env_read = true;
                        if m0 == m1 && strictly_identical_in(env, x, y) {
                            None
                        } else {
                            Some(Indiscernible::Pair(a.clone(), b.clone()))
                        }
                    }
                    (a @ Type::Fn(_), b @ Type::Fn(_)) => {
                        if seen.open_only {
                            return None;
                        }
                        seen.env_read = true;
                        if strictly_identical_in(env, a, b) {
                            None
                        } else {
                            Some(Indiscernible::Pair(a.clone(), b.clone()))
                        }
                    }
                    (a, b) => (!seen.open_only && rep_overlaps(a, b))
                        .then(|| Indiscernible::Pair(a.clone(), b.clone())),
                }
            });
            seen.keep(ha);
            seen.keep(hb);
            r
        })
    })
}

impl Type {
    /// Two parts, one of `self` and one of `t`, that are different types
    /// with one runtime form: a value of either passes a runtime test for
    /// the other (two references; two function types; a Rust-backed
    /// abstract at two instantiations; a primitive and a head whose values
    /// carry it, `array` and `Array<i64>`). A test that tells them apart
    /// can't tell such a value's type.
    pub fn rep_collision(&self, env: &Env, t: &Type) -> Option<Indiscernible> {
        let seen = &mut RepSeen::default();
        rep_collision(env, seen, Subject::Beside, Open::Benign, self, t)
    }

    /// [`Self::rep_collision`] passing over products whose sibling parts
    /// cannot overlap at runtime ([`test_collision`]).
    pub fn test_rep_collision(&self, env: &Env, t: &Type) -> Option<Indiscernible> {
        test_collision(env, Subject::Beside, Open::Benign, self, t)
    }

    /// [`Self::rep_collision`] with an open cell read as any type it may
    /// yet bind ([`Open::Unknown`]), and a product no value of the other
    /// passes, for another part, passed over ([`test_collision`]): what a
    /// definition must rule out.
    pub fn rep_collision_open(&self, env: &Env, t: &Type) -> Option<Indiscernible> {
        test_collision(env, Subject::Beside, Open::Unknown, self, t)
    }

    /// [`Self::rep_collision_open`] reporting only collisions involving an
    /// open cell so an earlier closed-vs-closed sibling does not mask one.
    pub fn rep_collision_open_only(&self, env: &Env, t: &Type) -> Option<Indiscernible> {
        test_collision_open_only(env, Subject::Beside, self, t)
    }

    /// Whether a value of `other` may pass the runtime type test for `self`.
    pub(crate) fn may_pass_test(&self, env: &Env, other: &Type) -> bool {
        may_pass(env, &mut Passes { names: RefHist::new(), pairs: 0 }, false, self, other)
    }
}

/// Why a type is not `Discernible` or not `Ordered`.
pub enum Indiscernible {
    /// Two members of one union with one runtime form.
    Pair(Type, Type),
    /// A reference or a function, under `Ordered`: neither has an order.
    Unordered(Type),
    /// An abstract type without the requested comparison implementation, whose values
    /// compare by a representation that fails one of the above; its
    /// representation is its module's, so only its name is told.
    Abstract(Type, CoreTrait),
}

impl Indiscernible {
    /// The refusal of a map key type for this reason.
    pub fn as_map_key(&self) -> anyhow::Error {
        format_with_flags(PrintFlag::DerefTVars, || match self {
            Indiscernible::Abstract(a, kind) => {
                let a = a.resolve_tvars();
                anyhow::anyhow!(
                    "a map key type can't hold {a}: {}",
                    Indiscernible::by_representation(&a, *kind)
                )
            }
            Indiscernible::Pair(a, b) => anyhow::anyhow!(
                "{} and {} can't share a map key type: they have the same runtime \
                     form; wrap them in distinct variants",
                a.resolve_tvars(),
                b.resolve_tvars()
            ),
            Indiscernible::Unordered(r) => {
                let (kind, _) = Indiscernible::unordered_kind(r);
                anyhow::anyhow!(
                    "a map key type can't hold the {kind} {}: {kind}s have no order",
                    r.resolve_tvars()
                )
            }
        })
    }

    /// The refusal of `what`, a runtime test a [`rep_collision`] found
    /// can't tell this apart.
    pub fn untold(&self, what: &str) -> anyhow::Error {
        match self {
            Indiscernible::Pair(a, b) => anyhow::anyhow!(
                "{what} can't tell {} from {}: both have the same runtime form; wrap \
                 them in distinct variants",
                a.resolve_tvars(),
                b.resolve_tvars()
            ),
            Indiscernible::Unordered(_) => {
                unreachable!("a runtime test is no order")
            }
            Indiscernible::Abstract(..) => {
                unreachable!("a runtime test does not look into an abstract type")
            }
        }
    }

    /// Why an abstract type's values fail a comparison: they compare by
    /// a representation outside its module's sight.
    pub fn by_representation(a: &Type, kind: CoreTrait) -> CompactString {
        format_compact!(
            "{} has no {kind:?} implementation, so its values compare by its \
             representation, which can't tell them apart or order them here; \
             implement {kind:?} for it",
            a.resolve_tvars()
        )
    }

    /// What an unordered type is, and how `==` and `!=` compare it.
    pub fn unordered_kind(t: &Type) -> (&'static str, &'static str) {
        match t {
            Type::Fn(_) => ("function", "by identity"),
            _ => ("reference", "by what they point to"),
        }
    }
}

fn rep_ambiguity(
    env: &Env,
    seen: &mut Expanded<Type>,
    open: Open,
    keys_only: bool,
    refs: bool,
    t: &Type,
) -> Option<Indiscernible> {
    ensure_sufficient(|| {
        // with no application in progress, what a ground cell's binding
        // holds rests on nothing the walk assumed
        if !keys_only
            && seen.depth == 0
            && let Type::TVar(tv) = t
            && let judgment = match refs {
                true => Judgment::Ordered,
                false => Judgment::Compared,
            }
            && let Some(r) = tv.ground_verdict(judgment, |b| {
                let r = rep_ambiguity(env, seen, open, keys_only, refs, b);
                (r, !seen.env_read)
            })
        {
            return r;
        }
        // CR claude for claude: [perf/low] The walk remembers a named type only when
        // the part is itself a reference. A part of an expanded typedef is usually a
        // cell bound to one: `ref_at` gives nothing for it, `rep_head` expands the
        // reference again, and `once_node` keys on the fresh body, whose address never
        // repeats. A typedef that names its parameter twice is therefore walked once
        // per path. With `type P<'a, 'b> = {a: 'a, b: 'b}` and values nested by `mk =
        // |x: 'a| -> P<'a, 'a> {a: x, b: x}`, checking `x == x` takes 0.7 s at depth 20
        // and 11 s at 24, where the program without the comparison takes 0.14 s; `<`, a
        // map key, sort and uniq grow the same way. Follow cells to the reference
        // before asking `ref_at`, so an application met through a cell is visited once.
        // probe:
        // design/review-2026-12-26/repro/x-rerun-1-rep-ambiguity-dag-exponential.sh
        // (x-rerun-1-04)
        walk(seen, ref_at(t), None, |seen| {
            let Some(head) = rep_head(env, t) else {
                seen.env_read = true;
                return None;
            };
            let r = seen.once_node(Some(&head), |seen| {
                let t = &*head;
                let mut parts = |ts: &mut dyn Iterator<Item = &Type>| {
                    ts.map(|t| rep_ambiguity(env, seen, open, keys_only, refs, t))
                        .find(Option::is_some)
                        .flatten()
                };
                let ordered = refs && !keys_only;
                match &t {
                    // a union with a member that is `Any`, by whatever name, is
                    // `Any`
                    Type::Set(ts)
                        if ts.iter().any(|m| {
                            matches!(resolved_head(env, m).as_deref(), Some(Type::Any))
                        }) =>
                    {
                        None
                    }
                    Type::Set(ts) => {
                        if let Some(r) = parts(&mut ts.iter()) {
                            return Some(r);
                        }
                        if !keys_only {
                            let mut pairs_read = false;
                            for (i, a) in ts.iter().enumerate() {
                                for b in &ts[i + 1..] {
                                    let mut pair_seen = RepSeen::default();
                                    let c = rep_collision(
                                        env,
                                        &mut pair_seen,
                                        Subject::Beside,
                                        open,
                                        a,
                                        b,
                                    );
                                    if c.is_some() {
                                        return c;
                                    }
                                    pairs_read |= pair_seen.env_read;
                                }
                            }
                            seen.env_read |= pairs_read;
                        }
                        None
                    }
                    Type::Map(m) => {
                        let keys = match keys_only {
                            true => rep_ambiguity(
                                env,
                                &mut Expanded::default(),
                                open,
                                false,
                                true,
                                &m.key,
                            ),
                            false => None,
                        };
                        keys.or_else(|| parts(&mut [&m.key, &m.value].into_iter()))
                    }
                    Type::Array(e) | Type::List(e) | Type::Error(e) => {
                        parts(&mut std::iter::once(&**e))
                    }
                    Type::Tuple(ts) | Type::Variant(_, ts, _) => parts(&mut ts.iter()),
                    Type::Struct(fs) => parts(&mut fs.iter().map(|(_, t, _)| t)),
                    Type::ByRef(..) | Type::Fn(_) if ordered => {
                        Some(Indiscernible::Unordered(t.clone()))
                    }
                    Type::Abstract { id, params } => {
                        seen.env_read = true;
                        let kind = if ordered { CoreTrait::Ord } else { CoreTrait::Eq };
                        let rep = compared_rep(env, *id, params, kind)?;
                        let inside = walk(seen, abstract_at(t), None, |seen| {
                            rep_ambiguity(env, seen, open, keys_only, refs, &rep)
                        });
                        seen.keep(Some(Cow::Owned(rep)));
                        let inside = inside?;
                        let open = |t: &Type| {
                            matches!(t, Type::Rigid(_) | Type::Scheme(_))
                                || matches!(t, Type::TVar(tv) if tv.open_cell().is_some())
                        };
                        // an unknown part is judged as it would be outside
                        Some(match inside {
                            Indiscernible::Pair(a, b) if open(&a) || open(&b) => {
                                Indiscernible::Pair(a, b)
                            }
                            _ => Indiscernible::Abstract(t.clone(), kind),
                        })
                    }
                    _ => None,
                }
            });
            seen.keep(Some(head));
            r
        })
    })
}

impl Type {
    /// Why this type is not `Discernible`: two members of one union
    /// anywhere in it (not under a reference, a function or an abstract
    /// type) with one runtime form, which comparing its values can't tell
    /// apart; with `ordered`, why it is not `Ordered`: that, or a
    /// reference in the same places.
    pub fn indiscernible(
        &self,
        env: &Env,
        open: Open,
        ordered: bool,
    ) -> Option<Indiscernible> {
        rep_ambiguity(env, &mut Expanded::default(), open, false, ordered, self)
    }

    /// Why a map key type this type holds is not `Ordered`.
    pub fn map_key_failure(&self, env: &Env, open: Open) -> Option<Indiscernible> {
        rep_ambiguity(env, &mut Expanded::default(), open, true, false, self)
    }

    /// The refusal of `self` as a binding of `'name: bound` (`Discernible`
    /// or `Ordered`) for the reason `why`.
    pub fn not_discernible(
        &self,
        bound: &Type,
        name: &str,
        why: &Indiscernible,
    ) -> anyhow::Error {
        format_with_flags(PrintFlag::DerefTVars, || {
            let t = self.resolve_tvars();
            let what = match name.starts_with('_') {
                true => format_compact!("{t} must be {bound} here, but it"),
                false => format_compact!("'{name} must be {bound}, but {t}"),
            };
            match why {
                Indiscernible::Pair(a, b) => anyhow::anyhow!(
                    "{what} holds {} and {}, which have the same runtime form; wrap \
                     them in distinct variants",
                    a.resolve_tvars(),
                    b.resolve_tvars()
                ),
                Indiscernible::Unordered(r) => {
                    let (kind, how) = Indiscernible::unordered_kind(r);
                    let r = r.resolve_tvars();
                    let holds = match r == t {
                        true => format_compact!("is a {kind}"),
                        false => format_compact!("holds the {kind} {r}"),
                    };
                    anyhow::anyhow!(
                        "{what} {holds}: {kind}s have no order, and only == and != \
                         compare them, {how}"
                    )
                }
                Indiscernible::Abstract(a, kind) => {
                    let a = a.resolve_tvars();
                    let reason = Indiscernible::by_representation(&a, *kind);
                    match (a == t, name.starts_with('_')) {
                        (true, true) => {
                            anyhow::anyhow!("{t} must be {bound} here: {reason}")
                        }
                        (true, false) => {
                            anyhow::anyhow!("'{name} must be {bound}, but {reason}")
                        }
                        (false, _) => anyhow::anyhow!("{what} holds {a}: {reason}"),
                    }
                }
            }
        })
    }
}

pub(super) fn reference_rep(
    env: &Env,
    id: AbstractId,
    params: &TypSlice<Type>,
    kind: CoreTrait,
) -> Option<Type> {
    if env.implements_type(kind, id, params) {
        return None;
    }
    Some(env.abstract_reps.get(&id)?.instantiate_with(params))
}

/// Whether a comparison of values of `t` meets a reference: one where
/// [`Type::indiscernible`] looks.
pub(super) fn compared_ref(
    env: &Env,
    seen: &mut Expanded<Type>,
    t: &Type,
    kind: CoreTrait,
) -> bool {
    ensure_sufficient(|| {
        walk(seen, ref_at(t), false, |seen| {
            let head = resolved_head(env, t);
            let found = seen
                .once_node(head.as_deref(), |seen| {
                    let Some(t) = head.as_deref() else { return None };
                    let mut any = |ts: &mut dyn Iterator<Item = &Type>| {
                        Iterator::any(&mut &mut *ts, |t| compared_ref(env, seen, t, kind))
                    };
                    let r = match t {
                        Type::Any | Type::ByRef(..) => true,
                        Type::Primitive(p) => p.intersects(SHARED_PRIMS | Typ::Abstract),
                        Type::Set(ts) | Type::Tuple(ts) | Type::Variant(_, ts, _) => {
                            any(&mut ts.iter())
                        }
                        Type::Array(e) | Type::List(e) | Type::Error(e) => {
                            any(&mut std::iter::once(&**e))
                        }
                        Type::Struct(fs) => any(&mut fs.iter().map(|(_, t, _)| t)),
                        Type::Map(m) => any(&mut [&m.key, &m.value].into_iter()),
                        Type::Abstract { id, params } => {
                            match reference_rep(env, *id, params, kind) {
                                None => false,
                                Some(rep) => {
                                    let r = walk(seen, abstract_at(t), false, |seen| {
                                        compared_ref(env, seen, &rep, kind)
                                    });
                                    seen.keep(Some(Cow::Owned(rep)));
                                    r
                                }
                            }
                        }
                        _ => false,
                    };
                    r.then_some(())
                })
                .is_some();
            seen.keep(head);
            found
        })
    })
}
