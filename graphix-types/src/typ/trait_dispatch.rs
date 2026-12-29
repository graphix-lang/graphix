use crate::{
    TypSlice,
    dbgenv::graphix_dbg_bind,
    env::{Env, ImplDef},
    stack::ensure_sufficient,
    typ::{
        Bound, CoreTrait, Indiscernible, Mutability, Open, PinnedKeySet, PinnedNodeMap,
        PinnedNodeSet, RigidRef, SchemeRef, TraitId, Type, TypeDefId,
        setops::strictly_identical, sub,
    },
};
use ahash::{AHashMap, AHashSet};
use anyhow::Result;
use netidx_value::Typ;
use poolshark::local::LPooled;
use smallvec::SmallVec;
use std::mem;
use triomphe::Arc;

/// Per-query coinductive memo shared across [`Type::trait_holds`],
/// [`Type::bound_implies_trait`], and [`find_impl`]. `true` results that relied
/// on an active positive cycle assumption (`ASKED`, `TRYING`, or a
/// `ProvisionalTrue` hit) are stored as `ProvisionalTrue`; any `false` branch
/// invalidates all provisional entries, and a `false` that depended on an
/// inductive `RIGID_ASKED` cutoff is not cached.
#[derive(Clone, Copy)]
enum MemoVal {
    Proven(bool),
    ProvisionalTrue,
}

type MemoKey = (TraitId, bool, u128);

#[derive(Clone, Copy)]
struct MemoSnap {
    pos_cycles: u64,
    neg_cycles: u64,
    provisional: usize,
}

struct TraitMemo {
    results: LPooled<AHashMap<MemoKey, MemoVal>>,
    provisional: LPooled<Vec<MemoKey>>,
    pos_cycles: u64,
    neg_cycles: u64,
}

impl TraitMemo {
    fn new() -> Self {
        Self {
            results: LPooled::take(),
            provisional: LPooled::take(),
            pos_cycles: 0,
            neg_cycles: 0,
        }
    }

    fn get(&mut self, key: &MemoKey) -> Option<bool> {
        match self.results.get(key)? {
            MemoVal::Proven(ans) => Some(*ans),
            MemoVal::ProvisionalTrue => {
                self.pos_cycles = self.pos_cycles.wrapping_add(1);
                Some(true)
            }
        }
    }

    fn record(&mut self, key: MemoKey, ans: bool, before: MemoSnap) {
        let pos_cyclic = self.pos_cycles != before.pos_cycles;
        let neg_cyclic = self.neg_cycles != before.neg_cycles;
        if !ans {
            self.invalidate_provisional_since(before.provisional);
            if !neg_cyclic {
                self.results.insert(key, MemoVal::Proven(false));
            }
        } else if pos_cyclic {
            if !matches!(
                self.results.get(&key),
                Some(MemoVal::Proven(true) | MemoVal::ProvisionalTrue)
            ) {
                self.results.insert(key, MemoVal::ProvisionalTrue);
                self.provisional.push(key);
            }
        } else {
            self.results.insert(key, MemoVal::Proven(true));
        }
    }

    fn invalidate_provisional_since(&mut self, mark: usize) {
        let start = mark.min(self.provisional.len());
        for k in self.provisional.drain(start..) {
            if matches!(self.results.get(&k), Some(MemoVal::ProvisionalTrue)) {
                self.results.remove(&k);
            }
        }
    }
}

struct MemoGuard(bool);

impl MemoGuard {
    fn enter() -> Self {
        let installed = ACTIVE_MEMO.with_borrow_mut(|slot| {
            if slot.is_none() {
                *slot = Some(TraitMemo::new());
                true
            } else {
                false
            }
        });
        Self(installed)
    }
}

impl Drop for MemoGuard {
    fn drop(&mut self) {
        if self.0 {
            ACTIVE_MEMO.with_borrow_mut(|slot| *slot = None);
        }
    }
}

fn memo_get(key: MemoKey) -> Option<bool> {
    ACTIVE_MEMO.with_borrow_mut(|slot| slot.as_mut()?.get(&key))
}

fn memo_provisional_mark() -> usize {
    ACTIVE_MEMO.with_borrow(|slot| slot.as_ref().map_or(0, |m| m.provisional.len()))
}

fn memo_snapshot() -> MemoSnap {
    ACTIVE_MEMO.with_borrow(|slot| {
        slot.as_ref().map_or(
            MemoSnap { pos_cycles: 0, neg_cycles: 0, provisional: 0 },
            |m| MemoSnap {
                pos_cycles: m.pos_cycles,
                neg_cycles: m.neg_cycles,
                provisional: m.provisional.len(),
            },
        )
    })
}

fn memo_record(key: MemoKey, ans: bool, before: MemoSnap) {
    ACTIVE_MEMO.with_borrow_mut(|slot| {
        if let Some(m) = slot.as_mut() {
            m.record(key, ans, before);
        }
    })
}

fn memo_mark_pos_cycle() {
    ACTIVE_MEMO.with_borrow_mut(|slot| {
        if let Some(m) = slot.as_mut() {
            m.pos_cycles = m.pos_cycles.wrapping_add(1);
        }
    })
}

fn memo_mark_neg_cycle() {
    ACTIVE_MEMO.with_borrow_mut(|slot| {
        if let Some(m) = slot.as_mut() {
            m.neg_cycles = m.neg_cycles.wrapping_add(1);
        }
    })
}

fn memo_invalidate_provisional_since(mark: usize) {
    ACTIVE_MEMO.with_borrow_mut(|slot| {
        if let Some(m) = slot.as_mut() {
            m.invalidate_provisional_since(mark);
        }
    })
}

/// The named types a member walk expanded: each definition's parameter
/// lists, told apart by [`strictly_identical`], so two open cells are two.
pub(super) type Expanded = AHashMap<super::TypeDefId, SmallVec<[TypSlice<Type>; 1]>>;

/// Whether `params` of `def` is not in `seen` yet; adds it.
pub(super) fn first_expansion(
    seen: &mut Expanded,
    def: super::TypeDefId,
    params: &TypSlice<Type>,
) -> bool {
    let applied = seen.entry(def).or_default();
    let same = |ps: &TypSlice<Type>| {
        ps.len() == params.len()
            && ps.iter().zip(params.iter()).all(|(p0, p1)| strictly_identical(p0, p1))
    };
    if applied.iter().any(same) {
        return false;
    }
    applied.push(params.clone());
    true
}

/// The walk of [`Type::dispatch_members`]: a named type already
/// expanded is skipped, and a member already in `out` is not added.
fn flatten_members(
    env: &Env,
    t: &Type,
    seen: &mut Expanded,
    out: &mut SmallVec<[Type; 8]>,
) -> Result<()> {
    fn add(out: &mut SmallVec<[Type; 8]>, m: Type) {
        if !out.iter().any(|o| strictly_identical(o, &m)) {
            out.push(m)
        }
    }
    ensure_sufficient(|| match t {
        Type::Settled(s) => flatten_members(env, &s.typ, seen, out),
        Type::TVar(tv) => match tv.binding() {
            Some(b) => flatten_members(env, &b, seen, out),
            None => Ok(add(out, t.clone())),
        },
        Type::App(c, x) => match Type::app_filled(c, x) {
            Some(filled) => flatten_members(env, &filled, seen, out),
            None => Ok(add(out, t.clone())),
        },
        Type::Set(ts) => ts.iter().try_for_each(|t| flatten_members(env, t, seen, out)),
        Type::Ref(tr) => {
            if let Some(r) = tr.resolve_in(env)
                && !first_expansion(seen, r.def_key(), &tr.params)
            {
                return Ok(());
            }
            flatten_members(env, &t.lookup_ref(env)?, seen, out)
        }
        Type::Primitive(p) => {
            Ok(p.iter().for_each(|b| add(out, Type::Primitive(b.into()))))
        }
        t => Ok(add(out, t.clone())),
    })
}

/// The most members [`unfold`] takes one composite apart into.
const UNFOLDED: usize = 64;

/// The members a tuple, variant or struct over a union at a position
/// stands for, one per type of that position: a union folds members that
/// differ at one position into one composite over the union there
/// (`` [`L(i64), `L(string)] `` is `` `L([i64, string]) ``). Empty where
/// `t` has no such position, or more than [`UNFOLDED`] members.
fn unfold(t: &Type) -> SmallVec<[Type; 8]> {
    let mut memo = PinnedNodeMap::new();
    unfold_in(t, &mut memo, false)
}

/// [`unfold`], also splitting scheme variables by their non-empty lower
/// bounds when checking whether a polymorphic composite may still implement
/// a trait by member.
fn unfold_open(t: &Type) -> SmallVec<[Type; 8]> {
    let mut memo = PinnedNodeMap::new();
    unfold_in(t, &mut memo, true)
}

fn unfold_in(
    t: &Type,
    memo: &mut PinnedNodeMap<SmallVec<[Type; 8]>>,
    follow_lowers: bool,
) -> SmallVec<[Type; 8]> {
    let mut t = t;
    while let Type::Settled(s) = t {
        t = &s.typ;
    }
    fn push_unique(out: &mut SmallVec<[Type; 8]>, m: Type) {
        if !out.iter().any(|o| strictly_identical(o, &m)) {
            out.push(m);
        }
    }
    fn position(
        t: &Type,
        memo: &mut PinnedNodeMap<SmallVec<[Type; 8]>>,
        follow_lowers: bool,
        active: &mut SmallVec<[usize; 8]>,
        out: &mut SmallVec<[Type; 8]>,
    ) {
        match t {
            Type::Settled(s) => position(&s.typ, memo, follow_lowers, active, out),
            Type::TVar(tv) => {
                let addr = tv.cell_addr();
                if let Some(cached) = memo.get_id(addr) {
                    match &cached[..] {
                        [] => push_unique(out, t.clone()),
                        ms => {
                            for m in ms {
                                push_unique(out, m.clone());
                            }
                        }
                    }
                    return;
                }
                match tv.binding() {
                    Some(b) => {
                        let start = out.len();
                        position(&b, memo, follow_lowers, active, out);
                        let got: SmallVec<[Type; 8]> =
                            out[start..].iter().cloned().collect();
                        memo.insert_id(addr, got);
                    }
                    None => push_unique(out, t.clone()),
                }
            }
            Type::Scheme(sr) if follow_lowers => {
                let addr = sr.slot_addr();
                if let Some(cached) = memo.get_id(addr) {
                    match &cached[..] {
                        [] => push_unique(out, t.clone()),
                        ms => {
                            for m in ms {
                                push_unique(out, m.clone());
                            }
                        }
                    }
                    return;
                }
                let lowers = sr.lower();
                if active.contains(&addr) || lowers.is_empty() {
                    push_unique(out, t.clone());
                    return;
                }
                active.push(addr);
                let mut got: SmallVec<[Type; 8]> = SmallVec::new();
                for l in lowers.iter() {
                    if !matches!(l, Type::Bottom) {
                        position(l, memo, true, active, &mut got);
                    }
                }
                active.pop();
                if got.is_empty() {
                    push_unique(out, t.clone());
                } else {
                    for m in got.iter() {
                        push_unique(out, m.clone());
                    }
                    memo.insert_id(addr, got);
                }
            }
            Type::Set(ms) => {
                ms.iter().for_each(|m| position(m, memo, follow_lowers, active, out))
            }
            Type::Primitive(p) if p.len() > 1 => {
                p.iter().for_each(|b| push_unique(out, Type::Primitive(b.into())))
            }
            Type::Tuple(_) | Type::Variant(..) | Type::Struct(_) => {
                match &unfold_in(t, memo, follow_lowers)[..] {
                    [] => push_unique(out, t.clone()),
                    ms => {
                        for m in ms {
                            push_unique(out, m.clone());
                        }
                    }
                }
            }
            // CR claude for claude: [bug/medium] A named union at a position is not
            // taken apart, so whether a trait dispatches depends on how the type is
            // spelled. With `impl T for `A(i64)` and `impl T for `A(string)`, `T::m(x)`
            // is accepted and runs for `x: `A([i64, string])`, but for `type U = [i64,
            // string]` and `x: `A(U)` it is refused with "T does not contain `A(U)".
            // `(U, i64)` behaves the same way. `unfold` takes no `Env`, so a
            // `Type::Ref` naming a union falls to this arm and stays whole. Pass the
            // `Env` in, expand a name that is not a trait and take its members, guarded
            // against recursion as `flatten_members` is. probe:
            // design/review-2026-12-26/repro/t-sub-dispatch-named-union.gx (t-sub-03)
            t => push_unique(out, t.clone()),
        }
    }
    if let Some(cached) = memo.get_part(t) {
        return cached.clone();
    }
    let parts: SmallVec<[&Type; 4]> = match t {
        Type::Tuple(ts) | Type::Variant(_, ts, _) => ts.iter().collect(),
        Type::Struct(fs) => fs.iter().map(|(_, t, _)| t).collect(),
        _ => return SmallVec::new(),
    };
    let rebuilt = |parts: &[Type]| match t {
        Type::Tuple(_) => Type::Tuple(TypSlice::from_iter(parts.iter().cloned())),
        Type::Variant(tag, _, at) => {
            Type::Variant(tag.clone(), TypSlice::from_iter(parts.iter().cloned()), *at)
        }
        Type::Struct(fs) => Type::Struct(TypSlice::from_iter(
            fs.iter()
                .zip(parts.iter())
                .map(|((n, _, at), t)| (n.clone(), t.clone(), *at)),
        )),
        t => t.clone(),
    };
    let res = ensure_sufficient(|| {
        let mut all: SmallVec<[SmallVec<[Type; 4]>; 8]> =
            SmallVec::from_iter([parts.iter().map(|p| (*p).clone()).collect()]);
        let mut apart = false;
        let mut active: SmallVec<[usize; 8]> = SmallVec::new();
        for (i, p) in parts.iter().enumerate() {
            let mut members: SmallVec<[Type; 8]> = SmallVec::new();
            position(p, memo, follow_lowers, &mut active, &mut members);
            if members.len() < 2 {
                continue;
            }
            if all.len() * members.len() > UNFOLDED {
                return SmallVec::new();
            }
            apart = true;
            all = all
                .iter()
                .flat_map(|ps| {
                    members.iter().map(move |m| {
                        let mut ps = ps.clone();
                        ps[i] = m.clone();
                        ps
                    })
                })
                .collect();
        }
        match apart {
            true => all.iter().map(|ps| rebuilt(ps)).collect(),
            false => SmallVec::new(),
        }
    });
    memo.insert_part(t, res.clone());
    res
}

/// Is `a` an open cell that `b` reaches (`'r ⊇ fn(..) -> 'r`)?

impl Type {
    /// The members a dispatch over `t` tests, each once, in the order
    /// first met: a union flattened through its type references (each
    /// named type expanded once, however many of the names it reaches
    /// name it), a union of primitives split into its primitives and an
    /// open cell kept as one member.
    pub fn dispatch_members(env: &Env, t: &Self) -> Result<SmallVec<[Type; 8]>> {
        let mut seen: LPooled<Expanded> = LPooled::take();
        let mut members: SmallVec<[Type; 8]> = SmallVec::new();
        flatten_members(env, t, &mut seen, &mut members)?;
        Ok(members)
    }

    /// Whether `t` dispatches a call of non-constructor trait `tid` by
    /// member rather than by a single impl: `t` is a union, or a folded
    /// composite over a union ([`unfold`]) that no impl holds whole.
    pub fn trait_dispatches_by_member(env: &Env, tid: TraitId, t: &Self) -> Result<bool> {
        let mut t = t;
        while let Self::Settled(s) = t {
            t = &s.typ;
        }
        let union = match t {
            Self::Set(_) => true,
            Self::Primitive(p) => p.len() > 1,
            _ => false,
        };
        if union {
            return Ok(true);
        }
        if CoreTrait::of_id(tid).is_some_and(CoreTrait::structural)
            || unfold(t).is_empty()
        {
            return Ok(false);
        }
        Ok(find_impl(env, tid, t)?.is_none())
    }

    /// [`Self::dispatch_members`] for a dispatch of the trait `tid`: a
    /// member no impl holds whole that stands for several ([`unfold`]) is
    /// taken apart into them, since each may have an impl of its own.
    pub fn dispatch_members_of(
        env: &Env,
        tid: TraitId,
        t: &Self,
    ) -> Result<SmallVec<[Type; 8]>> {
        let mut members: SmallVec<[Type; 8]> = SmallVec::new();
        let structural = CoreTrait::of_id(tid).is_some_and(CoreTrait::structural);
        for m in Self::dispatch_members(env, t)? {
            let apart = if structural {
                SmallVec::new()
            } else {
                let u = unfold(&m);
                if u.is_empty() || find_impl(env, tid, &m)?.is_some() {
                    SmallVec::new()
                } else {
                    u
                }
            };
            let each = match apart.is_empty() {
                true => SmallVec::from_iter([m]),
                false => apart,
            };
            for m in each {
                if !members.iter().any(|o| strictly_identical(o, &m)) {
                    members.push(m)
                }
            }
        }
        Ok(members)
    }

    /// The arms of a dispatch over `t`, a type with no open cell and no
    /// two members that cross ([`Self::dispatch_crossing`]): its
    /// [`Self::dispatch_members`], one per type, none after a member
    /// that holds it and none the arms before it leave no value. Of two
    /// that each hold the other the first met stays, and a member
    /// another holds stands before the first that does.
    pub fn dispatch_arms(env: &Env, t: &Self) -> Result<SmallVec<[Type; 8]>> {
        Self::arms_of(env, t, Self::dispatch_members(env, t)?)
    }

    /// [`Self::dispatch_arms`] for a dispatch of the trait `tid`, over its
    /// [`Self::dispatch_members_of`].
    pub fn dispatch_arms_of(
        env: &Env,
        tid: TraitId,
        t: &Self,
    ) -> Result<SmallVec<[Type; 8]>> {
        Self::arms_of(env, t, Self::dispatch_members_of(env, tid, t)?)
    }

    /// Whether no runtime value can inhabit `t`: `Bottom`, an empty primitive
    /// set, a product (`Tuple`, `Variant`, `Struct`) with an empty part, a
    /// union whose every member is empty, or an `Abstract`/`Ref` whose
    /// expansion is empty. Collections (`Array`, `List`, `Map`) have empty
    /// values (`[]`, `[<>]`, `{}`), so they are never empty.
    fn is_empty_member(env: &Env, t: &Self) -> bool {
        fn go(
            env: &Env,
            t: &Type,
            seen_abs: &mut SmallVec<[Type; 4]>,
            seen_refs: &mut SmallVec<[TypeDefId; 4]>,
        ) -> bool {
            ensure_sufficient(|| match t {
                Type::Bottom => true,
                Type::Settled(s) => s.is_bottom() || go(env, &s.typ, seen_abs, seen_refs),
                Type::Primitive(p) => p.is_empty(),
                Type::TVar(tv) => {
                    tv.binding().is_some_and(|b| go(env, &b, seen_abs, seen_refs))
                }
                Type::App(c, a) => Type::app_filled(c, a)
                    .is_some_and(|f| go(env, &f, seen_abs, seen_refs)),
                Type::Tuple(ts) | Type::Variant(_, ts, _) => {
                    ts.iter().any(|c| go(env, c, seen_abs, seen_refs))
                }
                Type::Struct(fs) => {
                    fs.iter().any(|(_, c, _)| go(env, c, seen_abs, seen_refs))
                }
                Type::Set(ms) => ms.iter().all(|c| go(env, c, seen_abs, seen_refs)),
                Type::Abstract { id, params } => {
                    if seen_abs.len() >= 16
                        || seen_abs.iter().any(|s| strictly_identical(s, t))
                    {
                        return false;
                    }
                    let Some(made) = env.abstract_reps.get(id) else {
                        return false;
                    };
                    let body = made.instantiate_with(params);
                    seen_abs.push(t.clone());
                    let e = go(env, &body, seen_abs, seen_refs);
                    seen_abs.pop();
                    e
                }
                Type::Ref(tr) if env.trait_of_ref(tr).is_none() => {
                    let key = tr.resolve_peek(env).map(|r| r.def_key());
                    if let Some(k) = key
                        && seen_refs.contains(&k)
                    {
                        return false;
                    }
                    let Ok(body) = t.lookup_ref(env) else {
                        return false;
                    };
                    if body == *t {
                        return false;
                    }
                    if let Some(k) = key {
                        seen_refs.push(k);
                    }
                    let e = go(env, &body, seen_abs, seen_refs);
                    if key.is_some() {
                        seen_refs.pop();
                    }
                    e
                }
                _ => false,
            })
        }
        go(env, t, &mut SmallVec::new(), &mut SmallVec::new())
    }

    fn arms_of(
        env: &Env,
        t: &Self,
        members: SmallVec<[Type; 8]>,
    ) -> Result<SmallVec<[Type; 8]>> {
        let holds = |a: &Type, b: &Type| a.decided_holds(env, b);
        let mut arms: SmallVec<[Type; 8]> = SmallVec::new();
        let mut shared = false;
        for m in members {
            if Self::is_empty_member(env, &m) {
                continue;
            }
            let mut holder = None;
            for (i, o) in arms.iter().enumerate() {
                if !o.shares_constructor(&m) {
                    continue;
                }
                shared = true;
                if holds(o, &m)? {
                    holder = Some((i, holds(&m, o)?));
                    break;
                }
            }
            match holder {
                Some((_, true)) => (),
                Some((i, false)) => arms.insert(i, m),
                None => arms.push(m),
            }
        }
        if !shared {
            return Ok(arms);
        }
        let mut rest = t.clone();
        let mut i = 0;
        while i < arms.len() {
            if arms[i].could_match(env, &rest)? {
                rest = rest.diff(env, &arms[i])?;
                i += 1
            } else {
                arms.remove(i);
            }
        }
        Ok(arms)
    }

    /// Two members a dispatch's runtime test can't tell apart.
    pub(super) fn dispatch_collision(
        env: &Env,
        members: &[Type],
    ) -> Option<Indiscernible> {
        members.iter().enumerate().find_map(|(i, a)| {
            members[i + 1..].iter().find_map(|b| a.rep_collision_open(env, b))
        })
    }

    /// Whether some other type can cross `t` (share a value with `t` while neither
    /// holds the other).
    fn can_be_crossed(env: &Env, t: &Type) -> bool {
        fn go(
            env: &Env,
            t: &Type,
            nested: bool,
            seen: &mut PinnedKeySet<bool>,
            seen_refs: &mut [LPooled<Expanded>; 2],
            active_refs: &mut SmallVec<[TypeDefId; 4]>,
        ) -> bool {
            ensure_sufficient(|| match t {
                Type::Bottom => false,
                Type::Any => nested,
                Type::Settled(s) => go(env, &s.typ, nested, seen, seen_refs, active_refs),
                Type::Primitive(p) => {
                    p.len() > 1
                        || p.contains(Typ::Map)
                        || p.contains(Typ::Error)
                        || p.contains(Typ::Array)
                }
                Type::TVar(tv) => match tv.binding() {
                    Some(b) => go(env, &b, nested, seen, seen_refs, active_refs),
                    None => true,
                },
                Type::Rigid(_) | Type::Scheme(_) => true,
                Type::App(c, a) => match Type::app_filled(c, a) {
                    Some(filled) => {
                        go(env, &filled, nested, seen, seen_refs, active_refs)
                    }
                    None => true,
                },
                Type::Ref(tr) => {
                    let def = tr.resolve_peek(env).map(|r| r.def_key());
                    if let Some(d) = def {
                        if active_refs.contains(&d)
                            || !first_expansion(
                                &mut seen_refs[nested as usize],
                                d,
                                &tr.params,
                            )
                        {
                            return false;
                        }
                        active_refs.push(d);
                    }
                    let res = match t.lookup_ref_with(env, false) {
                        Ok(Some(body)) => {
                            go(env, &body, nested, seen, seen_refs, active_refs)
                        }
                        _ => false,
                    };
                    if def.is_some() {
                        active_refs.pop();
                    }
                    res
                }
                Type::Array(_)
                | Type::List(_)
                | Type::Map(_)
                | Type::Error(_)
                | Type::ByRef(..)
                | Type::Fn(_) => true,
                Type::Abstract { id, params } => {
                    !params.is_empty() && !env.abstract_reps.contains_key(id)
                }
                t => {
                    if !seen.visit_part(t, nested) {
                        return false;
                    }
                    match t {
                        Type::Set(ms) => {
                            let non_bot = ms
                                .iter()
                                .filter(|m| {
                                    !m.with_deref(|u| matches!(u, Some(Type::Bottom)))
                                })
                                .count();
                            non_bot > 1
                                || ms.iter().any(|m| {
                                    go(env, m, nested, seen, seen_refs, active_refs)
                                })
                        }
                        Type::Tuple(ps) | Type::Variant(_, ps, _) => ps
                            .iter()
                            .any(|p| go(env, p, true, seen, seen_refs, active_refs)),
                        Type::Struct(fs) => fs.iter().any(|(_, p, _)| {
                            go(env, p, true, seen, seen_refs, active_refs)
                        }),
                        _ => false,
                    }
                }
            })
        }
        let mut seen_refs = [LPooled::take(), LPooled::take()];
        go(env, t, false, &mut PinnedKeySet::new(), &mut seen_refs, &mut SmallVec::new())
    }

    /// Whether `self` and `t`, two members of a dispatch, cross: one value
    /// may be a value of both and neither holds the other, so no rule says
    /// which member the value is. A member holding an open cell may cross
    /// whatever it may share a value with. A member that is an open cell
    /// is judged by its form ([`Self::dispatch_collision`]), and by its
    /// typed bounds where it has any: it crosses a type whose form another
    /// shares where every one of them may share a value with it.
    fn crosses(&self, env: &Env, t: &Self) -> Result<bool> {
        enum Open<'a> {
            Cell(super::TVar),
            Rigid(&'a super::RigidRef),
            Scheme(&'a super::SchemeRef),
        }
        fn open(t: &Type) -> Option<Open<'_>> {
            match t {
                Type::TVar(tv) => tv.open_cell().map(Open::Cell),
                Type::Rigid(r) => Some(Open::Rigid(r)),
                Type::Scheme(sr) => Some(Open::Scheme(sr)),
                _ => None,
            }
        }
        let cell = match (open(self), open(t)) {
            (Some(c), None) => Some((c, t)),
            (None, Some(c)) => Some((c, self)),
            (Some(_), Some(_)) | (None, None) => None,
        };
        if let Some((cell, t)) = cell {
            if !Self::can_be_crossed(env, t) {
                return Ok(false);
            }
            let bounds = match cell {
                Open::Cell(c) => c.typed_bounds(env),
                Open::Rigid(r) => r.typed_bounds(env),
                Open::Scheme(sr) => sr.typed_bounds(env),
            };
            for b in bounds.iter() {
                if !b.shares_value(env, t)?
                    || (!b.has_unbound() && t.decided_holds(env, b)?)
                {
                    return Ok(false);
                }
            }
            return Ok(true);
        }
        // of one abstract type made in Graphix they are one type or share
        // no value, whatever a cell in their parameters becomes
        let made = |t: &Type| match t {
            Type::Abstract { id, .. } => env.abstract_reps.contains_key(id),
            _ => false,
        };
        if (made(self) && made(t)) || !self.shares_value(env, t)? {
            return Ok(false);
        }
        if self.has_unbound() || t.has_unbound() {
            return Ok(true);
        }
        let holds = |a: &Type, b: &Type| a.decided_holds(env, b);
        Ok(!(holds(self, t)? || holds(t, self)?))
    }

    /// Two members of a dispatch that cross ([`Self::crosses`]): its arms
    /// would give a value of both to whichever stands first in the union.
    pub fn dispatch_crossing<'a>(
        env: &Env,
        members: &'a [Type],
    ) -> Result<Option<(&'a Type, &'a Type)>> {
        for (i, a) in members.iter().enumerate() {
            for b in &members[i + 1..] {
                if a.crosses(env, b)? {
                    return Ok(Some((a, b)));
                }
            }
        }
        Ok(None)
    }

    /// The refusal of a `name` call over `t`, whose members `a` and `b`
    /// cross.
    pub fn crossing_refusal(name: &str, t: &Type, a: &Type, b: &Type) -> anyhow::Error {
        let _msg = crate::typ::tvar::Message::enter();
        anyhow::anyhow!(
            "a {name} call over {} tests each member, and a value may be both {} and \
             {}, neither of which holds the other: give the value one member's type",
            t.resolve_tvars(),
            a.resolve_tvars(),
            b.resolve_tvars()
        )
    }

    /// Does `t` implement the trait `tid`? ⊥ implements everything,
    /// `Any` nothing, a union iff every member does, an open cell iff it
    /// could still become an implementor (a declared one only through its
    /// own bounds), a typedef by its expansion, anything structural by the
    /// impl table. A question met again inside its own answer holds if the
    /// rest does.
    pub(crate) fn trait_holds(tid: TraitId, env: &Env, t: &Self) -> Result<bool> {
        let _memo = MemoGuard::enter();
        ensure_sufficient(|| Self::trait_holds_in(tid, env, t, false))
    }

    /// Whether some instantiation of `t` (which may still hold open cells or
    /// scheme variables) could implement trait `tid`. Ground types run the
    /// full [`Self::trait_holds`] check; types holding free variables require
    /// at least one visible impl head to unify.
    pub(crate) fn trait_may_hold(tid: TraitId, env: &Env, t: &Self) -> Result<bool> {
        let _memo = MemoGuard::enter();
        ensure_sufficient(|| Self::trait_holds_in(tid, env, t, true))
    }

    /// Whether `t` contains `Any`, an open cell, or a non-atomic primitive
    /// (`Array`/`Map`/`Error`/`Abstract`) whose subtypes can hold unordered or
    /// indiscernible values. Completed `false` identities stay in `seen` so
    /// DAG aliases walk in linear time.
    fn holds_unbounded_subtype(
        env: &Env,
        t: &Self,
        ordered: bool,
        seen: &mut AHashSet<u128>,
    ) -> bool {
        let mut t = t;
        while let Self::Settled(s) = t {
            t = &s.typ;
        }
        ensure_sufficient(|| match t {
            Self::Any | Self::Scheme(_) => true,
            Self::TVar(tv) => match tv.binding() {
                Some(b) => Self::holds_unbounded_subtype(env, &b, ordered, seen),
                None => true,
            },
            Self::Primitive(p) => {
                p.intersects(Typ::Array | Typ::Map | Typ::Error | Typ::Abstract)
            }
            Self::Rigid(_) | Self::Bottom | Self::Bound(_) => false,
            Self::Ref(tr) => {
                if env.trait_of_ref(tr).is_some() {
                    return false;
                }
                let key = sub::identity(env, t);
                if !seen.insert(key) {
                    return false;
                }
                let Ok(body) = t.lookup_ref(env) else { return true };
                if body == *t {
                    return false;
                }
                Self::holds_unbounded_subtype(env, &body, ordered, seen)
            }
            Self::Abstract { params, .. } => {
                if params.is_empty() {
                    return false;
                }
                let key = sub::identity(env, t);
                if !seen.insert(key) {
                    return false;
                }
                params
                    .iter()
                    .any(|p| Self::holds_unbounded_subtype(env, p, ordered, seen))
            }
            _ => t
                .try_for_each_child(&mut |c| match Self::holds_unbounded_subtype(
                    env, c, ordered, seen,
                ) {
                    true => std::ops::ControlFlow::Break(()),
                    false => std::ops::ControlFlow::Continue(()),
                })
                .is_break(),
        })
    }

    /// Whether every subtype of `self` (an upper bound on a declared type
    /// variable) satisfies trait `tid`. Shared by [`Self::trait_holds`] and
    /// [`Self::implies`] so checking and "write `'a: ...`" diagnostics agree.
    pub(crate) fn bound_implies_trait(&self, env: &Env, tid: TraitId) -> Result<bool> {
        let _memo = MemoGuard::enter();
        self.bound_implies_trait_in(env, tid)
    }

    fn bound_implies_trait_in(&self, env: &Env, tid: TraitId) -> Result<bool> {
        self.bound_implies_trait_with(env, tid, false)
    }

    fn bound_implies_trait_with(
        &self,
        env: &Env,
        tid: TraitId,
        excludes_fn: bool,
    ) -> Result<bool> {
        let mut c = self;
        while let Self::Settled(s) = c {
            c = &s.typ;
        }
        match CoreTrait::of_id(tid) {
            Some(CoreTrait::Display) => {
                Self::unions_dispatch(env, tid, c, false, &mut LPooled::take())
            }
            Some(kind @ (CoreTrait::Ord | CoreTrait::Eq)) => {
                let ordered = matches!(kind, CoreTrait::Ord);
                match c {
                    Self::Bottom => Ok(true),
                    Self::Ref(tr) if let Some(o) = env.trait_of_ref(tr) => Ok(env
                        .trait_extends(o, tid)
                        || (!ordered && env.trait_extends(o, CoreTrait::Ord.id()))),
                    Self::Bound(b) => Ok(matches!(b, Bound::Ordered)
                        || (!ordered && matches!(b, Bound::Discernible))),
                    Self::Rigid(r) => {
                        let rkey = (tid, r.slot_addr());
                        if RIGID_ASKED.with_borrow(|a| a.contains(&rkey)) {
                            memo_mark_neg_cycle();
                            return Ok(false);
                        }
                        let _asking = Asking::push(&RIGID_ASKED, rkey);
                        let bound = Type::Bound(if ordered {
                            Bound::Ordered
                        } else {
                            Bound::Discernible
                        });
                        if r.conjunct_implies(env, &bound)? {
                            return Ok(true);
                        }
                        for b in r.bounds().iter() {
                            let pmark = memo_provisional_mark();
                            if b.bound_implies_trait_in(env, tid)? {
                                return Ok(true);
                            }
                            memo_invalidate_provisional_since(pmark);
                        }
                        Ok(false)
                    }
                    _ => {
                        let mut seen: LPooled<AHashSet<u128>> = LPooled::take();
                        if Self::holds_unbounded_subtype(env, c, ordered, &mut seen) {
                            return Ok(false);
                        }
                        Self::core_cmp_trait_holds(tid, env, c, ordered)
                    }
                }
            }
            _ => Self::rigid_bound_implements_in(tid, env, c, excludes_fn),
        }
    }

    /// Whether a call of `tid` (`Display`) takes every union of types within
    /// the bound `c`: `c` declares it, or no two of those share a form and
    /// none holds a function. A `part` is one type only; a tuple, struct or
    /// variant with one part that is not varies as that part does. `seen`
    /// holds the answer for each named type and union asked, `false` while it
    /// is asked, which is where a recursive type comes back to.
    fn unions_dispatch(
        env: &Env,
        tid: TraitId,
        c: &Self,
        part: bool,
        seen: &mut AHashMap<(u128, bool), bool>,
    ) -> Result<bool> {
        #[cfg(test)]
        UNION_STEPS.with(|n| n.set(n.get() + 1));
        let key = matches!(c, Self::Ref(_) | Self::Set(_))
            .then(|| (sub::identity(env, c), part));
        if let Some(key) = key {
            if let Some(ans) = seen.get(&key) {
                return Ok(*ans);
            }
            seen.insert(key, false);
        }
        let parts = |mut varies: bool, seen: &mut AHashMap<_, _>| -> Result<bool> {
            let mut all = Ok(true);
            c.for_each_child(&mut |t| {
                if matches!(all, Ok(true)) {
                    all = Self::unions_dispatch(env, tid, t, true, seen);
                    if matches!(all, Ok(false)) && mem::take(&mut varies) {
                        all = Self::unions_dispatch(env, tid, t, false, seen);
                    }
                }
            });
            all
        };
        let ans = ensure_sufficient(|| match c {
            Self::Bottom => Ok(true),
            Self::Settled(s) => Self::unions_dispatch(env, tid, &s.typ, part, seen),
            Self::Primitive(p) => Ok(!p
                .intersects(Typ::Array | Typ::Map | Typ::Error | Typ::Abstract)
                && (!part || p.len() == 1)),
            Self::Ref(tr) => {
                if let Some(o) = env.trait_of_ref(tr) {
                    return Ok(!part && env.trait_extends(o, tid));
                }
                let Some((_, body)) = c.lookup_ref_probe(env) else {
                    return Ok(false);
                };
                Self::unions_dispatch(env, tid, &body, part, seen)
            }
            Self::Rigid(r) if !part => {
                let key = (tid, r.slot_addr());
                if RIGID_ASKED.with_borrow(|a| a.contains(&key)) {
                    memo_mark_neg_cycle();
                    return Ok(false);
                }
                let _asking = Asking::push(&RIGID_ASKED, key);
                for b in r.bounds().iter() {
                    if Self::unions_dispatch(env, tid, b, false, seen)? {
                        return Ok(true);
                    }
                }
                Ok(false)
            }
            Self::Set(_) if !part => {
                let members = Self::dispatch_members_of(env, tid, c)?;
                if Self::dispatch_collision(env, &members).is_some()
                    || Self::dispatch_crossing(env, &members)?.is_some()
                    || (members.len() > 1
                        && members.iter().any(|m| Self::dispatch_member_holds_fn(env, m)))
                {
                    return Ok(false);
                }
                for m in members.iter() {
                    if !Self::unions_dispatch(env, tid, m, false, seen)? {
                        return Ok(false);
                    }
                }
                Ok(true)
            }
            Self::Array(_)
            | Self::List(_)
            | Self::Error(_)
            | Self::Map(_)
            | Self::ByRef(..)
            | Self::Abstract { .. } => parts(false, seen),
            Self::Tuple(_) | Self::Struct(_) | Self::Variant(..) => parts(!part, seen),
            _ => Ok(false),
        })?;
        if let Some(key) = key {
            seen.insert(key, ans);
        }
        Ok(ans)
    }

    /// Whether visible impl(s) of `tid` cover every non-bottom subtype of
    /// composite bound `c`: an invariant `&mut` match, both `&'e` and `&mut 'e`
    /// covering impls for `&T` (since `&mut U <: &T`), or a matching outer
    /// constructor whose every covariant child is a distinct impl parameter
    /// whose bounds hold for every subtype of the corresponding child of `c`.
    fn composite_impl_covers_subtypes(tid: TraitId, env: &Env, c: &Self) -> Result<bool> {
        let Some(list) = env.impls_all(tid) else { return Ok(false) };
        let wanted_abs = match c {
            Self::Abstract { id, .. } => Some(*id),
            _ => None,
        };
        let is_param = |im: &ImplDef, sr: &SchemeRef| {
            im.params.iter().any(|p| p.slot_addr() == sr.slot_addr())
        };
        let check_param_bounds =
            |sr: &SchemeRef, arg: &Type, invariant: bool| -> Result<bool> {
                for b in sr.bounds().iter() {
                    if b.has_scheme() {
                        return Ok(false);
                    }
                    match b {
                        Self::Any => (),
                        Self::Ref(tr) if let Some(req_tid) = env.trait_of_ref(tr) => {
                            let ok = match invariant {
                                true => Self::trait_holds(req_tid, env, arg)?,
                                false => arg.bound_implies_trait_in(env, req_tid)?,
                            };
                            if !ok {
                                return Ok(false);
                            }
                        }
                        Self::Bound(_) => {
                            if !arg.implies(env, b)? {
                                return Ok(false);
                            }
                        }
                        _ => {
                            if !b.decided_holds(env, arg)? {
                                return Ok(false);
                            }
                        }
                    }
                }
                Ok(true)
            };
        let resolve_head = |target: &Type| -> Type {
            let mut head = target;
            while let Self::Settled(s) = head {
                head = &s.typ;
            }
            if let Self::Ref(tr) = head
                && env.trait_of_ref(tr).is_none()
                && let Ok(expanded) = head.lookup_ref(env)
                && expanded != *head
            {
                return expanded;
            }
            head.clone()
        };
        if let Self::ByRef(Mutability::Shared, ce) = c {
            let find_byref = |want_mut: Mutability| -> Result<bool> {
                for im in list.iter().filter(|im| !env.impl_hidden(im)) {
                    if im.params.is_empty() {
                        continue;
                    }
                    let head = resolve_head(&im.target);
                    let Self::ByRef(m, he) = &head else { continue };
                    if *m != want_mut {
                        continue;
                    }
                    let mut he = he.as_ref();
                    while let Self::Settled(s) = he {
                        he = &s.typ;
                    }
                    let Self::Scheme(sr) = he else { continue };
                    if !is_param(im, sr) {
                        continue;
                    }
                    let pmark = memo_provisional_mark();
                    if check_param_bounds(sr, ce, false)? {
                        return Ok(true);
                    }
                    memo_invalidate_provisional_since(pmark);
                }
                Ok(false)
            };
            return Ok(find_byref(Mutability::Shared)? && find_byref(Mutability::Mut)?);
        }
        for im in list.iter().filter(|im| !env.impl_hidden(im)) {
            if let (Some(a), Some(b)) = (im.target.resolved_abstract(), wanted_abs)
                && a != b
            {
                continue;
            }
            let head = resolve_head(&im.target);
            if let (Self::ByRef(Mutability::Mut, he), Self::ByRef(Mutability::Mut, ce)) =
                (&head, c)
            {
                if im.params.is_empty() && strictly_identical(he, ce) {
                    return Ok(true);
                }
                let pmark = memo_provisional_mark();
                if let Self::Scheme(sr) = he.as_ref()
                    && is_param(im, sr)
                    && check_param_bounds(sr, ce, true)?
                {
                    return Ok(true);
                }
                memo_invalidate_provisional_since(pmark);
                continue;
            }
            if im.params.is_empty() {
                continue;
            }
            let mut pairs: SmallVec<[(&Type, &Type); 4]> = SmallVec::new();
            let same_head = match (&head, c) {
                (Self::Array(he), Self::Array(ce))
                | (Self::List(he), Self::List(ce))
                | (Self::Error(he), Self::Error(ce)) => {
                    pairs.push((he, ce));
                    true
                }
                (Self::Map(hm), Self::Map(cm)) => {
                    pairs.push((&hm.key, &cm.key));
                    pairs.push((&hm.value, &cm.value));
                    true
                }
                (Self::Tuple(hs), Self::Tuple(cs)) if hs.len() == cs.len() => {
                    pairs.extend(hs.iter().zip(cs.iter()));
                    true
                }
                (Self::Struct(hs), Self::Struct(cs))
                    if hs.len() == cs.len()
                        && hs.iter().zip(cs.iter()).all(|((a, ..), (b, ..))| a == b) =>
                {
                    pairs.extend(
                        hs.iter().zip(cs.iter()).map(|((_, ht, _), (_, ct, _))| (ht, ct)),
                    );
                    true
                }
                (Self::Variant(ht, hs, _), Self::Variant(ct, cs, _))
                    if ht == ct && hs.len() == cs.len() =>
                {
                    pairs.extend(hs.iter().zip(cs.iter()));
                    true
                }
                (
                    Self::Abstract { id: hi, params: hp },
                    Self::Abstract { id: ci, params: cp },
                ) if hi == ci && hp.len() == cp.len() => {
                    pairs.extend(hp.iter().zip(cp.iter()));
                    true
                }
                _ => false,
            };
            if !same_head || pairs.is_empty() {
                continue;
            }
            let mut seen_params: SmallVec<[usize; 4]> = SmallVec::new();
            let mut matched: SmallVec<[(&SchemeRef, &Type); 4]> = SmallVec::new();
            let mut linear = true;
            for (hp, cp) in pairs {
                let mut hp = hp;
                while let Self::Settled(s) = hp {
                    hp = &s.typ;
                }
                let Self::Scheme(sr) = hp else {
                    linear = false;
                    break;
                };
                if !is_param(im, sr) || seen_params.contains(&sr.slot_addr()) {
                    linear = false;
                    break;
                }
                seen_params.push(sr.slot_addr());
                matched.push((sr, cp));
            }
            if !linear {
                continue;
            }
            let pmark = memo_provisional_mark();
            let mut all_ok = true;
            for (sr, arg) in matched {
                if !check_param_bounds(sr, arg, false)? {
                    all_ok = false;
                    break;
                }
            }
            if all_ok {
                return Ok(true);
            }
            memo_invalidate_provisional_since(pmark);
        }
        Ok(false)
    }

    /// Whether every subtype of `c` (an upper bound on a declared variable)
    /// implements non-comparison trait `tid`: a trait bound extending `tid`, a
    /// transitive rigid bound that does, an atomic type implementing `tid`, a
    /// composite covered for all subtypes by a single impl, or a union of such
    /// types when `tid` dispatches cleanly by member.
    fn rigid_bound_implements_in(
        tid: TraitId,
        env: &Env,
        c: &Self,
        excludes_fn: bool,
    ) -> Result<bool> {
        let mut c = c;
        while let Self::Settled(s) = c {
            c = &s.typ;
        }
        let is_hole = env.trait_def(tid).is_some_and(|d| d.hole);
        let beyond =
            || env.trait_def(tid).is_some_and(|d| d.self_beyond_receiver(env).is_some());
        ensure_sufficient(|| match c {
            Self::Bottom => Ok(true),
            Self::Rigid(r) => {
                let rkey = (tid, r.slot_addr());
                if RIGID_ASKED.with_borrow(|a| a.contains(&rkey)) {
                    memo_mark_neg_cycle();
                    return Ok(false);
                }
                let _asking = Asking::push(&RIGID_ASKED, rkey);
                let ex = excludes_fn || Self::type_excludes_fn(env, c);
                for b in r.bounds().iter() {
                    let pmark = memo_provisional_mark();
                    if b.bound_implies_trait_with(env, tid, ex)? {
                        return Ok(true);
                    }
                    memo_invalidate_provisional_since(pmark);
                }
                Ok(false)
            }
            Self::Ref(tr) => match env.trait_of_ref(tr) {
                Some(o) => Ok(env.trait_extends(o, tid)),
                None if is_hole => Ok(env.find_impl(tid, c)?.is_some()),
                None => {
                    let cacheable = !c.has_free() && !excludes_fn;
                    let id = sub::identity(env, c);
                    let mkey = (tid, true, id);
                    if cacheable && let Some(ans) = memo_get(mkey) {
                        return Ok(ans);
                    }
                    let akey = (tid, id);
                    if ASKED.with_borrow(|a| a.contains(&akey)) {
                        memo_mark_pos_cycle();
                        return Ok(true);
                    }
                    let _asking = Asking::push(&ASKED, akey);
                    let e = c.lookup_ref(env)?;
                    if e == *c {
                        return Ok(false);
                    }
                    let before = memo_snapshot();
                    let ans = Self::rigid_bound_implements_in(tid, env, &e, excludes_fn)?;
                    if cacheable {
                        memo_record(mkey, ans, before);
                    } else if !ans {
                        memo_invalidate_provisional_since(before.provisional);
                    }
                    Ok(ans)
                }
            },
            Self::Primitive(p) => {
                if p.intersects(Typ::Array | Typ::Map | Typ::Error | Typ::Abstract) {
                    return Ok(false);
                }
                if p.len() == 1 {
                    return Self::trait_holds(tid, env, c);
                }
                if is_hole || beyond() {
                    return Ok(false);
                }
                for m in p.iter() {
                    if env.find_impl(tid, &Self::Primitive(m.into()))?.is_none() {
                        return Ok(false);
                    }
                }
                Ok(true)
            }
            Self::Abstract { params, .. } if params.is_empty() => {
                Self::trait_holds(tid, env, c)
            }
            Self::Variant(_, args, _) if args.is_empty() => {
                Self::trait_holds(tid, env, c)
            }
            Self::Set(_) => {
                if is_hole || beyond() {
                    return Ok(false);
                }
                let members = Self::dispatch_members_of(env, tid, c)?;
                if Self::dispatch_collision(env, &members).is_some()
                    || Self::dispatch_crossing(env, &members)?.is_some()
                    || (members.len() > 1
                        && !excludes_fn
                        && members.iter().any(|m| !Self::type_excludes_fn(env, m)))
                {
                    return Ok(false);
                }
                let pmark = memo_provisional_mark();
                for m in members.iter() {
                    if !Self::rigid_bound_implements_in(tid, env, m, excludes_fn)? {
                        memo_invalidate_provisional_since(pmark);
                        return Ok(false);
                    }
                }
                Ok(true)
            }
            _ if is_hole => {
                if c.holes() > 0 {
                    Self::trait_holds(tid, env, c)
                } else {
                    Ok(false)
                }
            }
            Self::Array(_)
            | Self::List(_)
            | Self::Error(_)
            | Self::Map(_)
            | Self::Tuple(_)
            | Self::Struct(_)
            | Self::Variant(..)
            | Self::ByRef(..)
            | Self::Abstract { .. } => {
                let cacheable = !c.has_free();
                let mkey = (tid, true, sub::identity(env, c));
                if cacheable && let Some(ans) = memo_get(mkey) {
                    return Ok(ans);
                }
                let before = memo_snapshot();
                let ans = Self::composite_impl_covers_subtypes(tid, env, c)?;
                if cacheable {
                    memo_record(mkey, ans, before);
                } else if !ans {
                    memo_invalidate_provisional_since(before.provisional);
                }
                Ok(ans)
            }
            _ => Ok(false),
        })
    }

    fn core_cmp_trait_holds(
        tid: TraitId,
        env: &Env,
        t: &Self,
        ordered: bool,
    ) -> Result<bool> {
        let bound =
            Type::Bound(if ordered { Bound::Ordered } else { Bound::Discernible });
        match t {
            Self::Bottom | Self::Any | Self::Scheme(_) => Ok(true),
            Self::Settled(s) => Self::core_cmp_trait_holds(tid, env, &s.typ, ordered),
            Self::Rigid(r) => {
                let key = (tid, r.slot_addr());
                if RIGID_ASKED.with_borrow(|a| a.contains(&key)) {
                    memo_mark_neg_cycle();
                    return Ok(false);
                }
                let _asking = Asking::push(&RIGID_ASKED, key);
                if r.conjunct_implies(env, &bound)? {
                    return Ok(true);
                }
                let _memo = MemoGuard::enter();
                for c in r.bounds().iter() {
                    let pmark = memo_provisional_mark();
                    if c.bound_implies_trait_in(env, tid)? {
                        return Ok(true);
                    }
                    memo_invalidate_provisional_since(pmark);
                }
                Ok(false)
            }
            Self::TVar(tv) => match tv.binding() {
                Some(b) => Self::core_cmp_trait_holds(tid, env, &b, ordered),
                None => Ok(true),
            },
            Self::Ref(tr) if let Some(o) = env.trait_of_ref(tr) => Ok(env
                .trait_extends(o, tid)
                || (!ordered && env.trait_extends(o, CoreTrait::Ord.id()))),
            _ => {
                if t.indiscernible(env, Open::Benign, ordered).is_some() {
                    return Ok(false);
                }
                if t.has_rigid() { sub::holds_sealed(env, &bound, t) } else { Ok(true) }
            }
        }
    }

    // XCR claude for claude: [risk/high] (D106) A trait call over a union with a declared
    // variable in it is now refused at the definition unless the variable is bounded by
    // `Data`: `let f = 'a: Show |x: ['a, null]| Show::show(x)`, `[Array<'a>, null]`,
    // `'q: Display` over `['q, null]`, and `impl<'a: Show> Show for Row<'a>` over a
    // field `['a, null]`. Each checked, built and printed the right answer on
    // ee2c0d2c3. Four language tests were edited to add `Data +`, no doc states the
    // rule, and the message is only `[null, 'a] does not implement Show`. `Data` is the
    // wrong bound besides: a type `C = Abstract<i64>` with `impl Show` is refused at
    // the call for having no `impl Cast`. The hole behind it (rev1228g-03) is real but
    // smaller: a variable that turns out to be a function. A direct call with one was
    // already refused with a good message, one through a second declared function
    // passed the check and failed the build, and one in an `Eq` impl over the impl's
    // own variable compared by structure without a word. My preference is in D106:
    // carry the requirement to the callers of a declared function, as is done for an
    // untyped one, and refuse at the definition only in an impl over its own variables,
    // where no caller can be asked. probe:
    // design/review-2026-12-26/repro/rev1229-12-nullable-generic-refused.gx,
    // rev1229-12-nullable-generic-impl-refused.gx,
    // rev1229-12-hole-impl-eq-structural.gx, rev1229-12-hole-through-a-function.gx
    // (rev1229-12)
    // 2026-12-29 gemini: Eric ruled (2026-12-29, D106(b)): keep definition-site
    // checking, introduce a dedicated `NoFun` bound ('holds no function') in
    // place of `Data` so non-Cast abstracts work, and name `NoFun` clearly in
    // the refusal message.
    // 2026-12-29 gemini: Implemented D106(b): added Bound::NoFun (holds no function in
    // dispatch-tested positions; Data/Concrete/PackData/JsonData/TomlData imply NoFun,
    // non-Cast abstracts satisfy NoFun, OneNumber does not; union-closed), emitted
    // refusal messages naming NoFun via UndeclaredBound, updated the 4 Data+ language
    // tests to NoFun+, and documented NoFun in generics.md, polymorphism.md, traits.md,
    // and graphix-highlight.js. Pinned by
    // typ::trait_dispatch::test::no_fun_bound_excludes_functions_and_admits_non_cast_abstracts
    // and lang::traits::rev1229_12_*.
    /// Whether every subtype of `b` has `!dispatch_holds_fn(env)`.
    fn bound_excludes_fn(
        env: &Env,
        b: &Self,
        memo: &mut AHashMap<u128, bool>,
        active_refs: &mut SmallVec<[u128; 4]>,
        seen_rigids: &mut SmallVec<[usize; 4]>,
        cycles: &mut u64,
    ) -> bool {
        let mut b = b;
        while let Self::Settled(s) = b {
            b = &s.typ;
        }
        ensure_sufficient(|| match b {
            Self::Bottom => true,
            Self::Primitive(p) => {
                !p.intersects(Typ::Array | Typ::Map | Typ::Error | Typ::Abstract)
            }
            Self::Bound(bound) => matches!(
                bound,
                Bound::NoFun
                    | Bound::Data
                    | Bound::Concrete
                    | Bound::PackData
                    | Bound::JsonData
                    | Bound::TomlData
            ),
            Self::TVar(tv) => tv.binding().is_some_and(|t| {
                Self::bound_excludes_fn(env, &t, memo, active_refs, seen_rigids, cycles)
            }),
            Self::App(c, a) => Self::app_filled(c, a).is_some_and(|t| {
                Self::bound_excludes_fn(env, &t, memo, active_refs, seen_rigids, cycles)
            }),
            Self::Rigid(r) => {
                let addr = r.slot_addr();
                if seen_rigids.contains(&addr) {
                    *cycles = cycles.wrapping_add(1);
                    return false;
                }
                seen_rigids.push(addr);
                let ok = r.bounds().iter().any(|c| {
                    Self::bound_excludes_fn(
                        env,
                        c,
                        memo,
                        active_refs,
                        seen_rigids,
                        cycles,
                    )
                });
                seen_rigids.pop();
                ok
            }
            Self::Ref(tr) => {
                if env.trait_of_ref(tr).is_some() {
                    return false;
                }
                let key = sub::identity(env, b);
                if let Some(&ans) = memo.get(&key) {
                    return ans;
                }
                if active_refs.contains(&key) {
                    *cycles = cycles.wrapping_add(1);
                    return true;
                }
                let Ok(body) = b.lookup_ref(env) else { return false };
                if body == *b {
                    return false;
                }
                let before = *cycles;
                active_refs.push(key);
                let ans = Self::bound_excludes_fn(
                    env,
                    &body,
                    memo,
                    active_refs,
                    seen_rigids,
                    cycles,
                );
                active_refs.pop();
                if *cycles == before {
                    memo.insert(key, ans);
                }
                ans
            }
            Self::Abstract { params, .. } => params.iter().all(|p| {
                Self::bound_excludes_fn(env, p, memo, active_refs, seen_rigids, cycles)
            }),
            Self::Array(e) | Self::List(e) | Self::Error(e) | Self::ByRef(_, e) => {
                Self::bound_excludes_fn(env, e, memo, active_refs, seen_rigids, cycles)
            }
            Self::Map(m) => {
                Self::bound_excludes_fn(
                    env,
                    &m.key,
                    memo,
                    active_refs,
                    seen_rigids,
                    cycles,
                ) && Self::bound_excludes_fn(
                    env,
                    &m.value,
                    memo,
                    active_refs,
                    seen_rigids,
                    cycles,
                )
            }
            Self::Set(ts) | Self::Tuple(ts) | Self::Variant(_, ts, _) => {
                ts.iter().all(|t| {
                    Self::bound_excludes_fn(
                        env,
                        t,
                        memo,
                        active_refs,
                        seen_rigids,
                        cycles,
                    )
                })
            }
            Self::Struct(fs) => fs.iter().all(|(_, t, _)| {
                Self::bound_excludes_fn(env, t, memo, active_refs, seen_rigids, cycles)
            }),
            _ => false,
        })
    }

    /// Whether every subtype of `t` has `!dispatch_holds_fn(env)`.
    pub(super) fn type_excludes_fn(env: &Env, t: &Self) -> bool {
        let mut memo: LPooled<AHashMap<u128, bool>> = LPooled::take();
        let mut active_refs: SmallVec<[u128; 4]> = SmallVec::new();
        let mut seen_rigids: SmallVec<[usize; 4]> = SmallVec::new();
        let mut cycles = 0u64;
        Self::bound_excludes_fn(
            env,
            t,
            &mut memo,
            &mut active_refs,
            &mut seen_rigids,
            &mut cycles,
        )
    }

    /// Whether `NoFun ⊇ self` holds as the type stands: no function in any
    /// dispatch-tested position, no `Any` or untyped container primitive, and
    /// against fixed quantifiers (`rigid`) every reached rigid variable implies
    /// `NoFun`. Open cells are admitted.
    pub(super) fn no_fun_holds(
        &self,
        env: &Env,
        rigid: super::tvar::RigidCheck,
    ) -> Result<bool> {
        fn go(
            env: &Env,
            t: &Type,
            rigid: super::tvar::RigidCheck,
            memo: &mut AHashMap<u128, bool>,
            active_refs: &mut SmallVec<[u128; 4]>,
            cycles: &mut u64,
        ) -> bool {
            ensure_sufficient(|| match t {
                Type::Settled(s) => go(env, &s.typ, rigid, memo, active_refs, cycles),
                Type::Bottom | Type::Scheme(_) => true,
                Type::Any | Type::Fn(_) => false,
                Type::Primitive(p) => {
                    !p.intersects(Typ::Array | Typ::Map | Typ::Error | Typ::Abstract)
                }
                Type::Bound(b) => matches!(
                    b,
                    Bound::NoFun
                        | Bound::Data
                        | Bound::Concrete
                        | Bound::PackData
                        | Bound::JsonData
                        | Bound::TomlData
                ),
                Type::TVar(tv) => match tv.binding() {
                    Some(b) => go(env, &b, rigid, memo, active_refs, cycles),
                    None => true,
                },
                Type::Rigid(r) => match rigid.is_fixed(r) {
                    true => Type::type_excludes_fn(env, t),
                    false => true,
                },
                Type::App(c, a) => match Type::app_filled(c, a) {
                    Some(filled) => go(env, &filled, rigid, memo, active_refs, cycles),
                    None => go(env, a, rigid, memo, active_refs, cycles),
                },
                Type::Ref(tr) => {
                    if env.trait_of_ref(tr).is_some() {
                        return false;
                    }
                    let key = sub::identity(env, t);
                    if let Some(&ans) = memo.get(&key) {
                        return ans;
                    }
                    if active_refs.contains(&key) {
                        *cycles = cycles.wrapping_add(1);
                        return true;
                    }
                    let Ok(body) = t.lookup_ref(env) else {
                        return false;
                    };
                    if body == *t {
                        return false;
                    }
                    let before = *cycles;
                    active_refs.push(key);
                    let ans = go(env, &body, rigid, memo, active_refs, cycles);
                    active_refs.pop();
                    if *cycles == before {
                        memo.insert(key, ans);
                    }
                    ans
                }
                Type::Abstract { params, .. } => {
                    params.iter().all(|p| go(env, p, rigid, memo, active_refs, cycles))
                }
                Type::Array(e) | Type::List(e) | Type::Error(e) | Type::ByRef(_, e) => {
                    go(env, e, rigid, memo, active_refs, cycles)
                }
                Type::Map(m) => {
                    go(env, &m.key, rigid, memo, active_refs, cycles)
                        && go(env, &m.value, rigid, memo, active_refs, cycles)
                }
                Type::Set(ts) | Type::Tuple(ts) | Type::Variant(_, ts, _) => {
                    ts.iter().all(|c| go(env, c, rigid, memo, active_refs, cycles))
                }
                Type::Struct(fs) => fs
                    .iter()
                    .all(|(_, c, _)| go(env, c, rigid, memo, active_refs, cycles)),
                Type::Hole | Type::Param(_) | Type::Local(_) => false,
            })
        }
        let mut memo: LPooled<AHashMap<u128, bool>> = LPooled::take();
        let mut active_refs: SmallVec<[u128; 4]> = SmallVec::new();
        let mut cycles = 0u64;
        Ok(go(env, self, rigid, &mut memo, &mut active_refs, &mut cycles))
    }

    /// Whether a union-dispatch member is/holds a function or contains a
    /// `Type::Rigid` in a dispatch-tested position that can instantiate to one.
    pub(super) fn dispatch_member_holds_fn(env: &Env, m: &Self) -> bool {
        m.dispatch_holds_fn(env) || Self::member_rigid_holding_fn(env, m).is_some()
    }

    /// The first `Type::Rigid` in a dispatch-tested position of `t` (same
    /// positions [`Self::dispatch_holds_fn`] walks) that can instantiate to a
    /// type holding a function.
    pub(super) fn member_rigid_holding_fn(env: &Env, t: &Self) -> Option<RigidRef> {
        if !t.has_rigid() {
            return None;
        }
        fn walk(
            env: &Env,
            t: &Type,
            seen: &mut PinnedNodeSet,
            seen_refs: &mut AHashSet<u128>,
        ) -> Option<RigidRef> {
            if !t.has_rigid() {
                return None;
            }
            ensure_sufficient(|| match t {
                Type::Settled(s) => walk(env, &s.typ, seen, seen_refs),
                Type::TVar(tv) => {
                    tv.binding().and_then(|b| walk(env, &b, seen, seen_refs))
                }
                Type::Rigid(r) => (!Type::type_excludes_fn(env, t)).then(|| r.clone()),
                Type::Fn(_) => None,
                Type::App(c, a) => {
                    Type::app_filled(c, a).and_then(|f| walk(env, &f, seen, seen_refs))
                }
                Type::Ref(tr) => {
                    if env.trait_of_ref(tr).is_some() {
                        return None;
                    }
                    let key = sub::identity(env, t);
                    if !seen_refs.insert(key) {
                        return None;
                    }
                    match t.lookup_ref(env) {
                        Ok(body) if body != *t => walk(env, &body, seen, seen_refs),
                        _ => None,
                    }
                }
                Type::Abstract { params, .. } => {
                    params.iter().find_map(|p| walk(env, p, seen, seen_refs))
                }
                t => {
                    if !seen.visit_part(t) {
                        return None;
                    }
                    match t.try_for_each_child(&mut |c| match walk(
                        env, c, seen, seen_refs,
                    ) {
                        Some(r) => std::ops::ControlFlow::Break(r),
                        None => std::ops::ControlFlow::Continue(()),
                    }) {
                        std::ops::ControlFlow::Break(r) => Some(r),
                        std::ops::ControlFlow::Continue(()) => None,
                    }
                }
            })
        }
        let mut seen = PinnedNodeSet::new();
        let mut seen_refs: LPooled<AHashSet<u128>> = LPooled::take();
        walk(env, t, &mut seen, &mut seen_refs)
    }

    /// Whether `Display::fmt` takes `t` whatever its declared variables stand
    /// for.
    fn display_holds(tid: TraitId, env: &Env, t: &Self) -> Result<bool> {
        let mut t = t;
        while let Self::Settled(s) = t {
            t = &s.typ;
        }
        match t {
            Self::Bottom
            | Self::Any
            | Self::Fn(_)
            | Self::Array(_)
            | Self::List(_)
            | Self::Map(_)
            | Self::Error(_)
            | Self::ByRef(..)
            | Self::Tuple(_)
            | Self::Struct(_)
            | Self::Variant(..)
            | Self::Abstract { .. }
            | Self::Bound(_)
            | Self::Hole
            | Self::Param(_)
            | Self::Local(_)
            | Self::Scheme(_) => return Ok(true),
            Self::Primitive(p) if p.len() <= 1 => return Ok(true),
            Self::Ref(tr) if let Some(o) = env.trait_of_ref(tr) => {
                return Ok(env.trait_extends(o, tid));
            }
            Self::TVar(tv) => {
                return match tv.binding() {
                    Some(b) => Self::display_holds(tid, env, &b),
                    None => Ok(true),
                };
            }
            _ => (),
        }
        let members = Self::dispatch_members_of(env, tid, t)?;
        if members.len() > 1
            && (members.iter().any(|m| Self::dispatch_member_holds_fn(env, m))
                || Self::dispatch_collision(env, &members).is_some()
                || Self::dispatch_crossing(env, &members)?.is_some())
        {
            return Ok(false);
        }
        for m in members.iter() {
            if matches!(m, Self::Rigid(_)) && !m.bound_implies_trait_in(env, tid)? {
                return Ok(false);
            }
        }
        Ok(true)
    }

    // XCR claude for claude: [bug/low] The check accepts a generic over ``[`Some('a),
    // `None]`` that the build refuses: with an impl for `` `Some('a)`` and one for ``
    // `None``, `` let f = 'a: Data |x: [`Some('a), `None]| Show::show(x); f(`None) ``
    // fails to build with ``pattern `Some(_) will never match``. The dispatch arm the
    // build writes for a member this call leaves empty should not be judged as dead.
    // Older than 4429f6c87. probe:
    // design/review-2026-12-26/repro/rev1229-19-variant-none-build-refused.gx
    // (rev1229-19)
    // 2026-12-29 gemini: Filtered uninhabited union members out of
    // Type::dispatch_arms_of via is_empty_member and lowered lower_trait_union with
    // the inhabited member union as scrutinee type (or lower_bottom_self when all
    // members are empty), eliminating dead-arm and missing-case refusals at concrete
    // calls. Pinned by
    // typ::trait_dispatch::test::dispatch_arms_drops_uninhabited_members and
    // lang::traits::rev1229_19_*.
    fn trait_holds_in(tid: TraitId, env: &Env, t: &Self, may_fit: bool) -> Result<bool> {
        let mut t = t;
        while let Self::Settled(s) = t {
            t = &s.typ;
        }
        let may_fit = may_fit && t.has_free();
        // Eq, Ord and Display have a structural default for every type
        match CoreTrait::of_id(tid) {
            Some(CoreTrait::Display) if may_fit => return Ok(true),
            Some(CoreTrait::Display) => return Self::display_holds(tid, env, t),
            Some(CoreTrait::Ord) => return Self::core_cmp_trait_holds(tid, env, t, true),
            Some(CoreTrait::Eq) => return Self::core_cmp_trait_holds(tid, env, t, false),
            _ => (),
        }
        let is_hole = env.trait_def(tid).is_some_and(|d| d.hole);
        if !may_fit {
            // a union implements a trait when every member does, unless a method
            // takes `self` beyond the receiver, which dispatch never narrows
            let by_member = Self::trait_dispatches_by_member(env, tid, t)?;
            if by_member
                && env
                    .trait_def(tid)
                    .is_some_and(|d| d.self_beyond_receiver(env).is_some())
            {
                return Ok(false);
            }
            // nor when its dispatch, which tests each member, can't tell two
            // apart, gives a value of two to the one the union puts first, or
            // must match a member that is or holds a function; each member is
            // asked once, however many names reach it
            if by_member && !is_hole {
                let members = Self::dispatch_members_of(env, tid, t)?;
                if Self::dispatch_collision(env, &members).is_some()
                    || Self::dispatch_crossing(env, &members)?.is_some()
                    || (members.len() > 1
                        && members.iter().any(|m| Self::dispatch_member_holds_fn(env, m)))
                {
                    return Ok(false);
                }
                let pmark = memo_provisional_mark();
                for m in members.iter() {
                    if !Self::trait_holds_in(tid, env, m, false)? {
                        memo_invalidate_provisional_since(pmark);
                        return Ok(false);
                    }
                }
                return Ok(true);
            }
        }
        let asked = |t: &Type, f: &dyn Fn() -> Result<bool>| {
            let cacheable = !t.has_free();
            let id = sub::identity(env, t);
            let mkey = (tid, false, id);
            if cacheable && let Some(ans) = memo_get(mkey) {
                return Ok(ans);
            }
            let akey = (tid, id);
            if ASKED.with_borrow(|a| a.contains(&akey)) {
                memo_mark_pos_cycle();
                return Ok(true);
            }
            let _asking = Asking::push(&ASKED, akey);
            let before = memo_snapshot();
            let ans = f()?;
            if cacheable {
                memo_record(mkey, ans, before);
            } else if !ans {
                memo_invalidate_provisional_since(before.provisional);
            }
            Ok(ans)
        };
        match t {
            Self::Bottom | Self::Scheme(_) => Ok(true),
            Self::Any => Ok(false),
            Self::Rigid(r) => {
                let key = (tid, r.slot_addr());
                if RIGID_ASKED.with_borrow(|a| a.contains(&key)) {
                    memo_mark_neg_cycle();
                    return Ok(false);
                }
                let _asking = Asking::push(&RIGID_ASKED, key);
                let excludes_fn = Self::type_excludes_fn(env, t);
                for c in r.bounds().iter() {
                    let pmark = memo_provisional_mark();
                    if c.bound_implies_trait_with(env, tid, excludes_fn)? {
                        return Ok(true);
                    }
                    memo_invalidate_provisional_since(pmark);
                }
                Ok(false)
            }
            Self::TVar(tv) => match tv.binding() {
                Some(b) => Self::trait_holds_in(tid, env, &b, may_fit),
                None => Ok(true),
            },
            Self::Set(ts) if is_hole => {
                // Constructor traits require a single constructor across all non-bottom
                // members of a union; same-constructor unions collapse to that constructor.
                fn collect(
                    env: &Env,
                    t: &Type,
                    seen: &mut SmallVec<[TypeDefId; 4]>,
                    out: &mut SmallVec<[Type; 4]>,
                ) -> Result<()> {
                    ensure_sufficient(|| match t {
                        Type::Bottom => Ok(()),
                        Type::Settled(s) => collect(env, &s.typ, seen, out),
                        Type::Set(ms) => {
                            for m in ms.iter() {
                                collect(env, m, seen, out)?;
                            }
                            Ok(())
                        }
                        Type::TVar(tv) => match tv.binding() {
                            Some(b) => collect(env, &b, seen, out),
                            None => {
                                out.push(t.clone());
                                Ok(())
                            }
                        },
                        Type::App(c, x) => match Type::app_filled(c, x) {
                            Some(filled) => collect(env, &filled, seen, out),
                            None => {
                                out.push(t.clone());
                                Ok(())
                            }
                        },
                        Type::Ref(tr)
                            if tr.params.is_empty() && env.trait_of_ref(tr).is_none() =>
                        {
                            let key = tr.resolve_in(env).map(|r| r.def_key());
                            if let Some(k) = key
                                && seen.contains(&k)
                            {
                                out.push(t.clone());
                                return Ok(());
                            }
                            if let Ok(body) = t.lookup_ref(env)
                                && !matches!(body, Type::Abstract { .. })
                                && body != *t
                            {
                                if let Some(k) = key {
                                    seen.push(k);
                                }
                                let r = collect(env, &body, seen, out);
                                if key.is_some() {
                                    seen.pop();
                                }
                                return r;
                            }
                            out.push(t.clone());
                            Ok(())
                        }
                        _ => {
                            out.push(t.clone());
                            Ok(())
                        }
                    })
                }
                let mut flat: SmallVec<[Type; 4]> = SmallVec::new();
                let mut seen: SmallVec<[TypeDefId; 4]> = SmallVec::new();
                for m in ts.iter() {
                    collect(env, m, &mut seen, &mut flat)?;
                }
                if flat.is_empty() {
                    return Ok(true);
                }
                let mut ctor: Option<Type> = None;
                let mut has_open = false;
                for m in flat.iter() {
                    match m {
                        Type::TVar(_) | Type::Scheme(_) => {
                            has_open = true;
                            continue;
                        }
                        _ => (),
                    }
                    let c = if m.holes() > 0 {
                        m.clone()
                    } else if let Type::App(c, _) = m {
                        (**c).clone()
                    } else if let Some((c, _)) = Self::app_split(m, env)? {
                        c
                    } else if matches!(m, Type::Rigid(_))
                        && Self::trait_holds_in(tid, env, m, false)?
                    {
                        m.clone()
                    } else {
                        return Ok(false);
                    };
                    match &ctor {
                        None => ctor = Some(c),
                        Some(prev) => {
                            let same = strictly_identical(prev, &c)
                                || (!prev.has_free()
                                    && !c.has_free()
                                    && prev.decided_holds(env, &c)?
                                    && c.decided_holds(env, prev)?);
                            if !same && !(may_fit && (prev.has_free() || c.has_free())) {
                                return Ok(false);
                            }
                        }
                    }
                }
                match ctor {
                    Some(c) => Self::trait_holds_in(tid, env, &c, may_fit),
                    None => Ok(has_open),
                }
            }
            Self::Set(ts) => {
                if env
                    .trait_def(tid)
                    .is_some_and(|d| d.self_beyond_receiver(env).is_some())
                {
                    return Ok(false);
                }
                let pmark = memo_provisional_mark();
                for m in ts.iter() {
                    if !Self::trait_holds_in(tid, env, m, may_fit)? {
                        memo_invalidate_provisional_since(pmark);
                        return Ok(false);
                    }
                }
                Ok(true)
            }
            Self::Primitive(p) if p.len() > 1 => Ok(false),
            Self::Ref(tr) => match env.trait_of_ref(tr) {
                Some(o) => Ok(env.trait_extends(o, tid)),
                // A constructor trait's reference is matched by name,
                // never expanded.
                None if is_hole => Ok(find_impl_in(env, tid, t, may_fit)?.is_some()),
                None => asked(t, &|| {
                    let e = t.lookup_ref(env)?;
                    if e == *t {
                        return Ok(find_impl_in(env, tid, t, may_fit)?.is_some());
                    }
                    Self::trait_holds_in(tid, env, &e, may_fit)
                }),
            },
            t => asked(t, &|| {
                if find_impl_in(env, tid, t, may_fit)?.is_some() {
                    return Ok(true);
                }
                if may_fit && !is_hole {
                    let u = unfold_open(t);
                    if !u.is_empty()
                        && env
                            .trait_def(tid)
                            .is_none_or(|d| d.self_beyond_receiver(env).is_none())
                    {
                        let pmark = memo_provisional_mark();
                        for m in u.iter() {
                            if !Self::trait_holds_in(tid, env, m, true)? {
                                memo_invalidate_provisional_since(pmark);
                                return Ok(false);
                            }
                        }
                        return Ok(true);
                    }
                }
                Ok(false)
            }),
        }
    }

    /// Is this a reference to a trait (in `env`)?
    pub fn is_trait_ref(&self, env: &Env) -> bool {
        matches!(self, Self::Ref(tr) if env.trait_of_ref(tr).is_some())
    }

    /// The one typed bound of an open cell (`'a: {a: i64, b: string}`,
    /// `'a: [i64, {a: i64}]`): every value the cell may hold is a value
    /// of it.
    pub fn open_bound(&self, env: &Env) -> Option<Self> {
        match self {
            Self::TVar(tv) => match &tv.open_cell()?.typed_bounds(env)[..] {
                [b] => Some(b.clone()),
                _ => None,
            },
            Self::Rigid(r) => match &r.typed_bounds(env)[..] {
                [b] => Some(b.clone()),
                _ => None,
            },
            Self::Scheme(sr) => match &sr.typed_bounds(env)[..] {
                [b] => Some(b.clone()),
                _ => None,
            },
            _ => None,
        }
    }
}

/// A question this thread is asking, popped when the answer is in.
struct Asking<T: 'static>(&'static std::thread::LocalKey<std::cell::RefCell<Vec<T>>>);

impl<T: 'static> Asking<T> {
    fn push(
        key: &'static std::thread::LocalKey<std::cell::RefCell<Vec<T>>>,
        q: T,
    ) -> Self {
        key.with_borrow_mut(|s| s.push(q));
        Asking(key)
    }
}

impl<T: 'static> Drop for Asking<T> {
    fn drop(&mut self) {
        self.0.with_borrow_mut(|s| s.pop());
    }
}

thread_local! {
    /// The impls being tried, each for the trait and the identity of the
    /// type it is tried for ([`find_impl`]).
    static TRYING: std::cell::RefCell<Vec<(TraitId, u128, Arc<ImplDef>)>> =
        const { std::cell::RefCell::new(Vec::new()) };
    /// Whether a type implements a trait, being asked ([`Type::trait_holds`]).
    static ASKED: std::cell::RefCell<Vec<(TraitId, u128)>> =
        const { std::cell::RefCell::new(Vec::new()) };
    /// Active rigid-variable bound walks (inductive: re-entry returns false).
    static RIGID_ASKED: std::cell::RefCell<Vec<(TraitId, usize)>> =
        const { std::cell::RefCell::new(Vec::new()) };
    /// Active per-query memo shared across `trait_holds`, `bound_implies_trait`,
    /// and `find_impl`.
    static ACTIVE_MEMO: std::cell::RefCell<Option<TraitMemo>> =
        const { std::cell::RefCell::new(None) };
}

/// The impl of `trait_id` for `t`: the impl whose head can be made `t`. An
/// impl's bound can ask the question again of the type it is being tried
/// for (a recursive typedef under a generic impl): met again, it is
/// answered by the impl being tried.
pub(crate) fn find_impl(
    env: &Env,
    trait_id: TraitId,
    t: &Type,
) -> Result<Option<Arc<ImplDef>>> {
    find_impl_in(env, trait_id, t, false)
}

fn find_impl_in(
    env: &Env,
    trait_id: TraitId,
    t: &Type,
    may_fit: bool,
) -> Result<Option<Arc<ImplDef>>> {
    let _memo = MemoGuard::enter();
    let mut t = t;
    while let Type::Settled(s) = t {
        t = &s.typ;
    }
    let Some(list) = env.impls_all(trait_id) else { return Ok(None) };
    // An open cell inside `t` could still become anything, and two heads
    // that fit it would each commit a guess; a declared (rigid) cell is a
    // constant, which takes the impl's bounds as a body's call hands a
    // declared variable a bound it needs, so each call checks them.
    let free = t.has_free();
    if free && !may_fit {
        return Ok(None);
    }
    let key = (!free).then(|| sub::identity(env, t));
    if let Some(key) = key {
        let trying = TRYING.with_borrow(|s| {
            s.iter()
                .rev()
                .find(|(id, k, _)| *id == trait_id && *k == key)
                .map(|(.., im)| im.clone())
        });
        if trying.is_some() {
            memo_mark_pos_cycle();
            return Ok(trying);
        }
    }
    let wanted = t.with_deref(|t| t.and_then(Type::resolved_abstract));
    for im in list.iter().filter(|im| !env.impl_hidden(im)) {
        if let (Some(a), Some(b)) = (im.target.resolved_abstract(), wanted)
            && a != b
        {
            continue;
        }
        let pmark = memo_provisional_mark();
        let fits = super::bounds::scoped(|| {
            let head = if im.params.is_empty() {
                im.target.clone()
            } else {
                im.target.reset_tvars()
            };
            let fits = match key {
                Some(key) => {
                    let _trying = Asking::push(&TRYING, (trait_id, key, im.clone()));
                    super::bounds::unifies(env, &[(&head, t)])
                }
                None => super::bounds::unifies(env, &[(&head, t)]),
            };
            if graphix_dbg_bind() {
                eprintln!("FIND-IMPL head={head:?} t={t:?} fits={fits}");
            }
            fits
        });
        if fits {
            return Ok(Some(im.clone()));
        }
        memo_invalidate_provisional_since(pmark);
    }
    if graphix_dbg_bind() {
        eprintln!("FIND-IMPL none for {t:?}");
    }
    Ok(None)
}

#[cfg(test)]
thread_local! {
    static UNION_STEPS: std::cell::Cell<usize> = const { std::cell::Cell::new(0) };
}

#[cfg(test)]
#[path = "trait_dispatch_test.rs"]
mod test;
