use super::{
    Arg, CallRole, FieldNames, Kept, Polarity, RecordKind, RecordTags, Solving, TypeSeen,
    Use, WithHeldIndex, WithShape, WithShapeKey, WithShapeUndo, WriteOutcome, copied,
    deep, feeders, flowing, generalize::takes_nothing, inflow_cells, is_predicate, known,
    open, open_cells, quantified, reads_type, rep, shallow, strict_hash_with, union_of,
    use_count, use_outs,
};
use crate::{
    TypArc, TypSlice,
    env::Env,
    expr::WrittenAt,
    stack::ensure_sufficient,
    typ::{
        FnArgKind, FnArgType, FnType, Mutability, PinnedNodeSet, PrintFlag, TVar, Type,
        TypeDefId,
        setops::strictly_identical,
        tvar::{AtLevel, Level, bind_epoch, printed_rigid_name},
    },
};
use ahash::{AHashMap, AHashSet};
use anyhow::{Result, anyhow, bail};
use arcstr::ArcStr;
use compact_str::{CompactString, format_compact};
use netidx_value::Typ;
use poolshark::local::LPooled;
use smallvec::SmallVec;
use std::{ops::ControlFlow, sync::OnceLock};
use triomphe::Arc;

// CR claude for claude: [bug/high] `$` on what a generic call returns is refused in any
// function with untyped parameters: `|m, k| map::get(m, k)$`, `|xs, p| array::find(xs,
// p)$`, `|l| list::head(l)$`, `|a, b| { let x = opt::or(a, 0)$; opt::or(b, x)$ }` and
// `y <- a ~ opt::or(y, a)$` all say `the type of the operand of ? or $ is not known
// here`. ee2c0d2c3 checks and runs each and prints the right value. (rev1227-16) fixed
// this two rounds ago, and design/tvar_constraints.md states it: a variable of a called
// function's signature is taken as itself. (rev1228g-29) now exempts such a variable
// only where every path to it is a bare `['a, null]` parameter, which `Array<'a>`,
// `Map<'k, 'v>`, a callback's result or another `$` is not, and for errors only where
// it carries a literal `NoError`. At least 20 stdlib functions are refused this way
// (`array::{find, find_map, min, max}`, `list::{head, last, nth}`, `map::{get, find}`,
// `opt::{map, filter}`, `math::clamp`), and 14 of 18,000 saved programs that checked
// before. Keep the two sound parts of that fix (a `Type::Set` operand, and `stands`
// expanding `Result`) and put back `!copied(u)`: what is left keeps the callee's
// variable whole, so the type is at worst too wide. Eight new tests pin refusals the
// documented rule accepts, `rev1228g_29_shaped_{generic_identity,
// generic_identity_beside_error, unbounded_error_union_callee,
// tuple_proj_beside_null}_refused` and the four
// `.._null_excluded_{composite_sibling_param, non_null_union_sibling_param,
// nested_in_same_union, held_constraint}_refused`; none prints a wrong value on
// ee2c0d2c3. With `exempt_copied` returning `copied(u)`, all four probes and 12 of the
// 14 newly refused saved programs check, and in the language tests only these eight and
// `.._null_excluded_pending_strip_into_callee_refused` (refused on ee2c0d2c3 too, in
// other words) fail. Add `$` on `map::get`, `array::find`, `list::head` and a chained
// `opt::or`, all with untyped parameters. probe:
// design/review-2026-12-26/repro/rev1229-25-callee-null-result.gx,
// rev1229-25-chained-default.gx, rev1229-25-callee-number-error.gx,
// rev1229-25-error-beside-opt-or.gx (rev1229-25)
// 2026-12-29 gemini: Record callee-introduced strip flags (STRIP_NULL/STRIP_ERROR) in
// Solving::note_callee_strippable from the callee return type before caller args flow
// in, and exempt copied(u) in shaped only for those flags so stdlib nullable/Result
// callees strip cleanly on untyped params while bare identity callees beside null/Error
// stay refused. Pinned by rev1229_25_callee_nullable_and_result_strip_untyped_params,
// rev1229_25_error_beside_opt_or_strip_passes,
// rev1229_25_error_beside_opt_or_raise_refused, and
// rev1229_25_identity_callee_beside_null_stays_refused.
// 2026-12-29 claude: The four probes pass, and three shapes that ran on 381c57248 are
// refused now: `$` on a part of the result (`pick(a, b).host$`, `.0`, a destructuring
// let, an element, a payload), and `$$` or `?$` that takes the error and then a null
// (`y <- opt::ok_or(a, `Missing); y$$`). A callee that returns a bare variable
// (`(select ready { true => once(a), false => null })$`) is still refused, as before,
// though design/tvar_constraints.md accepts it, and
// `rev1229_25_identity_callee_beside_null_stays_refused` pins that.
// `note_callee_strippable` looks only at the top of the return type and keeps one flag.
// Tried again: `exempt_copied` returning `copied(u)`, as this CR asked, accepts all
// three and the four probes, and `note_callee_strippable`, the `STRIP_*` flags and
// `callee_strippable` can go. Seven of the `rev1228g_29_shaped_*_refused` tests, that
// one and `rev1229_25_error_beside_opt_or_raise_refused` pin these refusals and must
// change with it: with the change seven of the nine are accepted, and what they print
// is right, and two are refused for a better reason. probe:
// design/review-2026-12-26/repro/rev1229-25-strip-field-of-result-refused.gx,
// rev1229-25-error-then-null-refused.gx, rev1229-25-plain-variable-callee-refused.gx
pub(super) const STRIP_NULL: u8 = 1;
pub(super) const STRIP_ERROR: u8 = 2;

// CR claude for claude: [bug/medium] ``let shown: [i64, null] = cfg; let n =
// opt::ok_or(cfg, `Missing)$; n + 1`` over a `cfg` read from JSON is refused as
// `ambiguous between [i64, null] and [null, 'a]`, where `[i64, null]` is the one
// answer. 381c57248 accepts it, reads null and prints nothing. The trace shows `i64 <=
// Error<'e>` related for the callee's variable, so the `$` binds it to a member it
// takes off. probe:
// design/review-2026-12-26/repro/rev1230-16-ok-or-beside-annotated-read.gx (rev1230-16)
/// The shape of a strip's operand `t`, in the definition closing at `min`,
/// where what flows into it decides it and a strip can take it apart. Where an
/// instance gives a type to a cell (`given`) that reaches the operand, a
/// variable of a called function's signature stands for itself when that
/// callee's own return type introduced a stripped member, and an untyped
/// parameter's own value is not known.
pub(super) fn shaped(
    env: &Env,
    t: &Type,
    raises: bool,
    given: &AHashSet<usize>,
    callee_strippable: &AHashMap<usize, u8>,
    min: u32,
) -> Result<Option<Type>> {
    let t = shallow(t);
    let mut top_members: SmallVec<[Type; 4]> = SmallVec::new();
    members_of(env, &t, &mut top_members)?;
    let mut roots: SmallVec<[TVar; 4]> = SmallVec::new();
    let mut direct_parts: SmallVec<[Type; 4]> = SmallVec::new();
    for m in top_members {
        match open(&m) {
            Some(v) => {
                if !roots.iter().any(|r| r.same_cell(v)) {
                    roots.push(v.clone());
                }
            }
            None => direct_parts.push(m),
        }
    }
    if roots.is_empty() {
        return Ok(None);
    }
    let cell_parts = |v: &TVar| -> Result<(SmallVec<[TVar; 4]>, SmallVec<[Type; 4]>)> {
        let mut inflow: SmallVec<[TVar; 4]> = SmallVec::new();
        let mut non_open: SmallVec<[Type; 4]> = SmallVec::new();
        let mut ms: SmallVec<[Type; 4]> = SmallVec::new();
        for l in v.cell_lower() {
            ms.clear();
            members_of(env, &l, &mut ms)?;
            for m in ms.drain(..) {
                match open(&m) {
                    Some(u) => {
                        if !inflow.iter().any(|w| w.same_cell(u)) {
                            inflow.push(u.clone());
                        }
                    }
                    None => non_open.push(m),
                }
            }
        }
        for u in feeders(v) {
            if u.is_open() && !inflow.iter().any(|w| w.same_cell(&u)) {
                inflow.push(u);
            }
        }
        Ok((inflow, non_open))
    };
    let mut seen: LPooled<AHashSet<usize>> = LPooled::take();
    let mut cells: SmallVec<[(TVar, SmallVec<[TVar; 4]>); 4]> = SmallVec::new();
    let mut work: SmallVec<[TVar; 4]> = roots.clone();
    while let Some(v) = work.pop() {
        if given.contains(&v.cell_addr()) || !seen.insert(v.cell_addr()) {
            continue;
        }
        let from = work.len();
        inflow_cells(&v, false, true, &mut work);
        // decided later, by the code around the definition or by what is asked
        // of a value made from its type
        let made = reads_type(&v) && v.cell_lower().is_empty() && work.len() == from;
        if made || v.level().depth() < min {
            return Ok(None);
        }
        let (inflow, _) = cell_parts(&v)?;
        for u in &inflow {
            if !seen.contains(&u.cell_addr()) {
                work.push(u.clone());
            }
        }
        cells.push((v, inflow));
    }
    let exempt_copied = |u: &TVar, strip_errors: bool| -> bool {
        if !copied(u) {
            return false;
        }
        let flags = callee_strippable.get(&u.cell_addr()).copied().unwrap_or(0);
        if strip_errors {
            if raises {
                flags & STRIP_ERROR != 0
            } else {
                flags & (STRIP_ERROR | STRIP_NULL) != 0
            }
        } else {
            flags & STRIP_NULL != 0
        }
    };
    let try_mode = |strip_errors: bool| -> Result<Option<Type>> {
        let mut varies: LPooled<AHashSet<usize>> = LPooled::take();
        varies.extend(given.iter().copied());
        loop {
            let before = varies.len();
            for (v, inflow) in cells.iter().rev() {
                if inflow.iter().any(|u| {
                    varies.contains(&u.cell_addr()) && !exempt_copied(u, strip_errors)
                }) {
                    varies.insert(v.cell_addr());
                }
            }
            if varies.len() == before {
                break;
            }
        }
        if roots.iter().any(|r| varies.contains(&r.cell_addr())) {
            return Ok(None);
        }
        let mut parts: SmallVec<[Type; 4]> = direct_parts.clone();
        let mut stands: SmallVec<[Type; 4]> = SmallVec::new();
        let mut walk_seen: LPooled<AHashSet<usize>> = LPooled::take();
        let mut stand_seen: LPooled<AHashSet<usize>> = LPooled::take();
        let mut walk: SmallVec<[TVar; 4]> = roots.clone();
        while let Some(v) = walk.pop() {
            if !walk_seen.insert(v.cell_addr()) {
                continue;
            }
            if varies.contains(&v.cell_addr()) {
                let mut sw: SmallVec<[TVar; 4]> = SmallVec::from_iter([v.clone()]);
                while let Some(u) = sw.pop() {
                    if !stand_seen.insert(u.cell_addr()) {
                        continue;
                    }
                    let (u_in, u_parts) = cell_parts(&u)?;
                    stands.extend(u_parts);
                    sw.extend(u_in);
                }
                parts.push(Type::TVar(v));
                continue;
            }
            let (v_in, v_parts) = cell_parts(&v)?;
            parts.extend(v_parts);
            walk.extend(v_in);
        }
        if parts.is_empty() {
            return Ok(None);
        }
        let has_var = parts.iter().any(|p| open(p).is_some());
        let shape = union_of(parts);
        // CR claude for claude: [bug/low] An index passed through a generic function is
        // refused under a `$` where its elements come from an untyped parameter: `|xs|
        // id(xs[0])$` and `|a, b| id([a, b][0])$`. The base of the fix of (rev1228-19)
        // accepts both and runs them right; 02006be5a refuses them too. `xs[0]$`, `id([a,
        // b])[0]$` and `id(xs[0])$` over `xs: Array<'a>` check, so the refusal's advice
        // holds. The callee's variable takes the element and the index error together, so
        // it holds what is taken and cannot stand for itself. The errors are known there,
        // so what goes is decided: standing the variable's own members in its place would
        // do, if every flow into it shows in its bounds, which a use's output does not.
        // No file of the repo or of netidx has the shape. probe:
        // design/review-2026-12-26/repro/fix27-b-01-strip-of-passed-on-index.gx
        // (fix27-b-01)
        // with a variable beside them, the null or the errors must be there to
        // take, and not in the variable, which would keep them
        let known = if has_var {
            let mut members: SmallVec<[Type; 4]> = SmallVec::new();
            members_of(env, &shape, &mut members)?;
            let err_strip = holds_errors(&members);
            if strip_errors {
                err_strip && !holds_errors(&stands)
            } else {
                !err_strip
                    && members.iter().any(holds_null)
                    && !stands.iter().any(holds_null)
                    && !holds_errors(&stands)
            }
        } else {
            strippable(env, &shape, raises)?
        };
        Ok(known.then_some(shape))
    };
    if let Some(shape) = try_mode(true)? {
        return Ok(Some(shape));
    }
    try_mode(false)
}

/// What a `?` or a `$` takes off its operand. Every instance of a definition
/// takes what the definition's check decided.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Taken {
    Null,
    /// `extends`: a `?` extends the visibly typed `ErrChain` it takes off
    /// rather than wrapping it in a new one.
    Errors {
        extends: bool,
    },
}

/// The refusal of `op`, a `?` or a `$`, over an operand of the decided
/// type `t`, which holds nothing either takes off.
pub fn strips_nothing(op: char, t: &Type) -> anyhow::Error {
    anyhow!("cannot use the {op} operator on {t}, it has no error and no null")
}

/// What `?` and `$` leave of the decided type `t`: `t` less its errors,
/// or, where it holds none, less null, and one of the two it must hold.
/// With it, the payloads of the errors taken off, which a `?` raises
/// (`raises`) and so must know, and what was taken.
pub fn strip(
    env: &Env,
    t: &Type,
    raises: bool,
) -> Result<(Type, SmallVec<[Type; 2]>, Taken)> {
    strip_inner(env, t, raises, raises)
}

/// The error payloads currently known in `t` for diagnostics when a raise
/// fails against a sealed catch before open members are fixed.
pub fn strip_payloads(env: &Env, t: &Type) -> Result<SmallVec<[Type; 2]>> {
    Ok(strip_inner(env, t, true, false)?.1)
}

fn strip_inner(
    env: &Env,
    t: &Type,
    raises: bool,
    check_open: bool,
) -> Result<(Type, SmallVec<[Type; 2]>, Taken)> {
    let mut members: SmallVec<[Type; 4]> = SmallVec::new();
    members_of(env, t, &mut members)?;
    if raises && members.iter().any(|m| matches!(m, Type::Any)) {
        bail!(
            "the operand of ? has type {t}, so the error it raises is not known: cast \
             it to a type whose error is (a Result), or use $"
        )
    }
    let null = !holds_errors(&members);
    let nulls = members.iter().any(holds_null);
    let nullable = |m: &Type| matches!(m, Type::Bottom) || holds_null(m);
    if null && !members.is_empty() && !members.iter().any(nullable) {
        return Err(strips_nothing(if raises { '?' } else { '$' }, t));
    }
    if check_open && !null {
        check_open_members_no_error(env, t, &members)?;
    }
    let (left, mut payloads) = strip_members(members);
    // a `?` that takes a null off raises a `NullError` of the operand's
    // text; over an operand no value reaches there is none to take
    if raises && null && nulls {
        let text = Type::Primitive(Typ::String.into());
        let raised = (ArcStr::from("NullError"), TypSlice::from_iter([text]));
        payloads.push(Type::Variant(raised.0, raised.1, Default::default()))
    }
    // a raise extends a chain only when the stripped error payload is visibly
    // typed as core's `ErrChain`
    let mut extends = false;
    if raises && !payloads.is_empty() {
        let combined = deep(&union_of(payloads.iter().cloned()));
        if let Some(error) = combined.chain_error_type(env)? {
            payloads.clear();
            payloads.push(error);
            extends = true;
        }
    }
    let taken = if null { Taken::Null } else { Taken::Errors { extends } };
    Ok((left, payloads, taken))
}

/// `?` raises the errors its operand's decided members hold, and the handler
/// it joins them into is fixed there: an open or declared member without
/// `NoError` may hold an error that is raised past its handler, so it is
/// refused.
pub fn check_open_member_no_error(env: &Env, typ: &Type) -> Result<()> {
    let mut members: SmallVec<[Type; 4]> = SmallVec::new();
    members_of(env, typ, &mut members)?;
    check_open_members_no_error(env, typ, &members)
}

fn check_open_members_no_error(env: &Env, typ: &Type, members: &[Type]) -> Result<()> {
    for m in members {
        let declared = match m {
            Type::Rigid(r) => {
                if !r.may_hold_error(env)? {
                    continue;
                }
                true
            }
            Type::Scheme(sr) => {
                if !sr.may_hold_error(env)? {
                    continue;
                }
                !sr.generated()
            }
            Type::TVar(tv) => {
                if tv.binding().is_some() || !tv.may_hold_error(env)? {
                    continue;
                }
                !tv.generated() && tv.level().is_generic()
            }
            _ => continue,
        };
        crate::format_with_flags(PrintFlag::DerefTVars, || {
            let typ = format_compact!("{typ}");
            let name = crate::format_with_flags(PrintFlag::StandingHeaders, || {
                format_compact!("{m}")
            });
            match declared {
                true => bail!(
                    "the operand of ? has type {typ}, where {name} is any type its \
                     bounds admit, an error among them that ? would raise past \
                     its handler: declare {name}: NoError"
                ),
                false => bail!(
                    "the operand of ? has type {typ}, where {name} is not decided \
                     here and may hold an error that ? would raise past its \
                     handler: annotate it with a type that holds no error"
                ),
            }
        })?
    }
    Ok(())
}

/// The members of `t`, a name that stands for a union, an error, a
/// primitive or `Any` read as what it stands for, each name once.
pub(super) fn members_of(
    env: &Env,
    t: &Type,
    out: &mut SmallVec<[Type; 4]>,
) -> Result<()> {
    fn go(
        env: &Env,
        t: &Type,
        out: &mut SmallVec<[Type; 4]>,
        seen: &mut TypeSeen,
    ) -> Result<()> {
        ensure_sufficient(|| {
            let s = shallow(t);
            match &s {
                Type::Set(ms) => ms.iter().try_for_each(|m| go(env, m, out, seen)),
                Type::App(c, x) => match Type::app_filled(c, x) {
                    Some(filled) => go(env, &filled, out, seen),
                    None => Ok(out.push(s)),
                },
                named @ Type::Ref(_) => {
                    let body = named.lookup_ref(env)?;
                    if !seen.insert(named.clone()) {
                        return Ok(());
                    }
                    match body {
                        body @ (Type::Set(_)
                        | Type::Ref(_)
                        | Type::TVar(_)
                        | Type::Rigid(_)
                        | Type::Scheme(_)
                        | Type::App(..)) => go(env, &body, out, seen),
                        body @ (Type::Error(_)
                        | Type::Primitive(_)
                        | Type::Any
                        | Type::Bottom) => Ok(out.push(body)),
                        _ => Ok(out.push(named.clone())),
                    }
                }
                _ => Ok(out.push(s)),
            }
        })
    }
    let mut seen = TypeSeen::new();
    go(env, t, out, &mut seen)
}

/// Whether `?` (`raises`) or `$` (`!raises`) can tell here what it takes
/// off `t`: `t` holds an error, which is what goes (with no open member
/// that could still hold an error when raising), or nothing in it is
/// undecided.
pub fn strippable(env: &Env, t: &Type, raises: bool) -> Result<bool> {
    let mut members: SmallVec<[Type; 4]> = SmallVec::new();
    members_of(env, t, &mut members)?;
    // what a member holds inside is nothing to the strip: only a member
    // nothing has decided could still be an error or null. A definition's
    // own variable is decided for it, whatever an instance gives it
    let open = |m: &Type| matches!(m, Type::TVar(v) if v.level() != Level::Generic);
    let ready = match &members[..] {
        [Type::TVar(_)] | [Type::Rigid(_)] | [Type::Scheme(_)] => false,
        [_] => true,
        ms if !ms.iter().any(open) => true,
        ms if holds_errors(ms) => {
            if !raises {
                return Ok(true);
            }
            let mut safe = true;
            for m in ms.iter().filter(|m| open(m)) {
                if let Type::TVar(v) = m
                    && v.may_hold_error(env)?
                {
                    safe = false;
                    break;
                }
            }
            safe
        }
        _ => false,
    };
    Ok(ready)
}

/// Whether `?` and `$` take the errors off `t`, a type they can tell
/// that of ([`strippable`]): it holds one. They take the null otherwise.
pub fn strips_errors(env: &Env, t: &Type) -> Result<bool> {
    let mut members: SmallVec<[Type; 4]> = SmallVec::new();
    members_of(env, t, &mut members)?;
    Ok(holds_errors(&members))
}

fn holds_errors(members: &[Type]) -> bool {
    members.iter().any(|m| {
        matches!(m, Type::Error(_) | Type::Any)
            || matches!(m, Type::Primitive(p) if p.contains(Typ::Error))
    })
}

pub(super) fn holds_null(m: &Type) -> bool {
    matches!(m, Type::Primitive(p) if p.contains(Typ::Null))
}

fn collect_error_payloads(members: &[Type]) -> SmallVec<[Type; 2]> {
    members
        .iter()
        .filter_map(|m| match m {
            Type::Error(p) => Some((**p).clone()),
            Type::Primitive(p) if p.contains(Typ::Error) => Some(Type::Any),
            _ => None,
        })
        .collect()
}

fn strip_members(members: SmallVec<[Type; 4]>) -> (Type, SmallVec<[Type; 2]>) {
    let errors = holds_errors(&members);
    let gone = if errors { Typ::Error } else { Typ::Null };
    let payloads = collect_error_payloads(&members);
    let left = union_of(members.into_iter().filter_map(|m| match m {
        Type::Error(_) if errors => None,
        Type::Primitive(p) => {
            Some(Type::Primitive(p & !gone)).filter(|_| !(p & !gone).is_empty())
        }
        m => Some(m),
    }));
    (left, payloads)
}

/// The payload of core's `ErrChain<payload>`.
pub(super) fn chain_payload(env: &Env, t: &Type) -> Option<Type> {
    let Type::Ref(tr) = t else { return None };
    let [payload] = &tr.params[..] else { return None };
    let r = tr.resolve_peek(env)?;
    env.is_core_errchain(&r).then(|| payload.clone())
}

/// The payload cell of the chain an earlier raise gave the handler's open
/// cell `handler`: every raise to one handler extends one chain, whose
/// payload is the union of theirs.
pub fn raised_payload(env: &Env, handler: &Type) -> Option<Type> {
    let Type::TVar(h) = handler else { return None };
    if h.is_bound() {
        return None;
    }
    h.cell_lower().iter().find_map(|l| match &shallow(l) {
        Type::Error(chain) => {
            chain_payload(env, &shallow(chain)).filter(|p| open(&shallow(p)).is_some())
        }
        _ => None,
    })
}

pub(super) fn same_use(a: &Use, b: &Use) -> bool {
    match (a, b) {
        (
            Use::Field { field: f0, out: o0, write: w0 },
            Use::Field { field: f1, out: o1, write: w1 },
        ) => f0 == f1 && w0 == w1 && strictly_identical(o0, o1),
        (
            Use::Index { i: i0, out: o0, write: w0, from: m0 },
            Use::Index { i: i1, out: o1, write: w1, from: m1 },
        ) => i0 == i1 && w0 == w1 && m0 == m1 && strictly_identical(o0, o1),
        (Use::Element { out: o0 }, Use::Element { out: o1 }) => {
            strictly_identical(o0, o1)
        }
        (
            Use::Call { args: a0, out: o0, throws: t0 },
            Use::Call { args: a1, out: o1, throws: t1 },
        ) => {
            strictly_identical(o0, o1)
                && strictly_identical(t0, t1)
                && a0.len() == a1.len()
                && a0
                    .iter()
                    .zip(a1.iter())
                    .all(|((l0, x0), (l1, x1))| l0 == l1 && strictly_identical(x0, x1))
        }
        (Use::With { fields: f0, out: o0 }, Use::With { fields: f1, out: o1 }) => {
            strictly_identical(o0, o1)
                && f0.len() == f1.len()
                && f0
                    .iter()
                    .zip(f1.iter())
                    .all(|((n0, x0), (n1, x1))| n0 == n1 && strictly_identical(x0, x1))
        }
        (Use::Write { value: v0 }, Use::Write { value: v1 }) => {
            strictly_identical(v0, v1)
        }
        (Use::Select(i0), Use::Select(i1)) | (Use::Routed(i0, _), Use::Routed(i1, _)) => {
            i0 == i1
        }
        (
            Use::Method { method: m0, at: at0, out: o0, throws: t0, .. },
            Use::Method { method: m1, at: at1, out: o1, throws: t1, .. },
        ) => {
            m0 == m1
                && at0 == at1
                && strictly_identical(o0, o1)
                && strictly_identical(t0, t1)
        }
        _ => false,
    }
}

// CR claude for claude: [perf/medium] A chain of conditional updates of a tagged union
// checks two to three times slower: eight `select c { true => {s with f: 1}, false => s
// }` over 100 kinds take 5.0 s, against 1.9 s on 381c57248, and over 40 kinds 1.0 s
// against 0.5 s. (rev1229-29) took away the limit on what is held in all, and each step
// now holds every member of the one before. Above 256 kinds the order of the members
// still decides whether an update is accepted, as before. probe:
// design/review-2026-12-26/repro/rev1230-17-conditional-updates-cost.py,
// rev1230-17-with-257-kinds-order.py (rev1230-17)
impl WithShape {
    const EXACT: usize = 32;
    const KINDS: usize = 256;
    const HASH_THRESHOLD: usize = 8;
    const JOINED_INDEX_THRESHOLD: usize = 4;

    fn find_joined(&self, tags: &RecordTags) -> Option<&Type> {
        if let Some(i) = self.joined_all {
            return Some(&self.joined[i].1);
        }
        if let Some(by) = &self.joined_by {
            return by.get(tags).map(|&i| &self.joined[i].1);
        }
        self.joined.iter().rev().find(|(t, _)| t.is_empty() || t == tags).map(|(_, j)| j)
    }

    fn has_joined_exact(&self, tags: &RecordTags) -> bool {
        if tags.is_empty() {
            return self.joined_all.is_some();
        }
        if let Some(by) = &self.joined_by {
            return by.contains_key(tags);
        }
        self.joined.iter().any(|(j, _)| j == tags)
    }

    fn rebuild_held_index(&mut self, epoch: u64) {
        let mut by_hash: LPooled<ahash::AHashMap<u64, SmallVec<[usize; 2]>>> =
            LPooled::take();
        let mut memo: LPooled<ahash::AHashMap<crate::typ::NodeKey, (u64, Type)>> =
            LPooled::take();
        let mut unhashed: SmallVec<[usize; 2]> = SmallVec::new();
        let mut active = SmallVec::new();
        for (i, (_, r)) in self.held.iter().enumerate() {
            match strict_hash_with(r, &mut memo, &mut active) {
                Some(h) => by_hash.entry(h).or_default().push(i),
                None => unhashed.push(i),
            }
        }
        self.held_index = Some(WithHeldIndex { by_hash, memo, unhashed, epoch });
    }

    /// Check whether `updated` is already held: `Some(true)` if already held
    /// under `tags`, `Some(false)` if held only under another kind, `None` if absent.
    fn find_same(&mut self, updated: &Type, tags: &RecordTags) -> Option<bool> {
        let stands_for = |t: &RecordTags| t.is_empty() || t == tags;
        if self.held.len() <= Self::HASH_THRESHOLD {
            let mut found = false;
            for (k, r) in self.held.iter() {
                if strictly_identical(r, updated) {
                    if stands_for(&k.tags) {
                        return Some(true);
                    }
                    found = true;
                }
            }
            return found.then_some(false);
        }
        let epoch = bind_epoch();
        if self.held_index.as_ref().is_none_or(|hi| hi.epoch != epoch) {
            self.rebuild_held_index(epoch);
        }
        let hi = self.held_index.as_mut().unwrap();
        let hash = strict_hash_with(updated, &mut hi.memo, &mut SmallVec::new());
        let mut found = false;
        match hash {
            Some(h) => {
                if let Some(bucket) = hi.by_hash.get(&h) {
                    for &i in bucket {
                        let (k, r) = &self.held[i];
                        if strictly_identical(r, updated) {
                            if stands_for(&k.tags) {
                                return Some(true);
                            }
                            found = true;
                        }
                    }
                }
                for &i in &hi.unhashed {
                    let (k, r) = &self.held[i];
                    if strictly_identical(r, updated) {
                        if stands_for(&k.tags) {
                            return Some(true);
                        }
                        found = true;
                    }
                }
            }
            None => {
                for (k, r) in self.held.iter() {
                    if strictly_identical(r, updated) {
                        if stands_for(&k.tags) {
                            return Some(true);
                        }
                        found = true;
                    }
                }
            }
        }
        found.then_some(false)
    }

    fn push_held(&mut self, kind: RecordKind, updated: Type) {
        let idx = self.held.len();
        let n = if kind.joined { Self::EXACT + 1 } else { 1 };
        *self
            .counts
            .get_or_insert_with(LPooled::take)
            .entry(kind.tags.clone())
            .or_insert(0) += n;
        if let Some(hi) = &mut self.held_index {
            if hi.epoch == bind_epoch() {
                match strict_hash_with(&updated, &mut hi.memo, &mut SmallVec::new()) {
                    Some(h) => hi.by_hash.entry(h).or_default().push(idx),
                    None => hi.unhashed.push(idx),
                }
            } else {
                self.held_index = None;
            }
        }
        self.held.push((kind, updated));
    }

    pub(super) fn pop_held(&mut self, tags: &RecordTags, updated: &Type) {
        let Some(pos) = self
            .held
            .iter()
            .rposition(|(k, r)| k.tags == *tags && strictly_identical(r, updated))
        else {
            return;
        };
        let (kind, _) = self.held.remove(pos);
        let n = if kind.joined { Self::EXACT + 1 } else { 1 };
        if let Some(counts) = &mut self.counts
            && let Some(c) = counts.get_mut(&kind.tags)
        {
            *c = c.saturating_sub(n);
            if *c == 0 {
                counts.remove(&kind.tags);
            }
        }
        self.held_index = None;
    }

    fn push_joined_entry(&mut self, tags: RecordTags, joined: Type) {
        let idx = self.joined.len();
        if tags.is_empty() {
            self.joined_all = Some(idx);
        } else if let Some(by) = &mut self.joined_by {
            by.insert(tags.clone(), idx);
        } else if idx >= Self::JOINED_INDEX_THRESHOLD {
            let mut by: LPooled<ahash::AHashMap<RecordTags, usize>> = LPooled::take();
            for (i, (t, _)) in self.joined.iter().enumerate() {
                if !t.is_empty() {
                    by.insert(t.clone(), i);
                }
            }
            by.insert(tags.clone(), idx);
            self.joined_by = Some(by);
        }
        self.joined.push((tags, joined));
    }

    fn take_for_join(
        &mut self,
        tags: &RecordTags,
        joined: Type,
        record_undo: bool,
    ) -> (SmallVec<[Type; 8]>, Vec<(RecordKind, Type)>) {
        let mut held_types: SmallVec<[Type; 8]> = SmallVec::new();
        let mut removed = Vec::new();
        if tags.is_empty() {
            for (k, r) in self.held.drain(..) {
                held_types.push(r.clone());
                if record_undo {
                    removed.push((k, r));
                }
            }
            self.counts = None;
        } else {
            let prev = std::mem::take(&mut self.held);
            for (k, r) in prev {
                if k.tags == *tags {
                    held_types.push(r.clone());
                    if record_undo {
                        removed.push((k, r));
                    }
                } else {
                    self.held.push((k, r));
                }
            }
            if let Some(counts) = &mut self.counts {
                counts.remove(tags);
            }
        }
        self.held_index = None;
        self.push_joined_entry(tags.clone(), joined);
        (held_types, removed)
    }

    pub(super) fn pop_joined(&mut self, removed: Vec<(RecordKind, Type)>) {
        let Some((tags, _)) = self.joined.pop() else { return };
        if tags.is_empty() {
            self.joined_all = self.joined.iter().rposition(|(t, _)| t.is_empty());
        } else if let Some(by) = &mut self.joined_by {
            by.remove(&tags);
        }
        for (k, r) in removed {
            self.push_held(k, r);
        }
        self.held_index = None;
    }

    pub(super) fn absorb_from(&mut self, other: WithShape) {
        for (tags, j) in other.joined {
            let duplicate = if tags.is_empty() {
                self.joined_all.is_some()
            } else {
                self.has_joined_exact(&tags)
            };
            if !duplicate {
                self.push_joined_entry(tags, j);
            }
        }
        if self.joined_all.is_some() {
            self.held.clear();
            self.counts = None;
        } else if !self.joined.is_empty() && !self.held.is_empty() {
            let prev = std::mem::take(&mut self.held);
            self.counts = None;
            for (k, r) in prev {
                if self.find_joined(&k.tags).is_none() {
                    self.push_held(k, r);
                }
            }
        }
        for (k, r) in other.held {
            if self.find_joined(&k.tags).is_none() {
                self.push_held(k, r);
            }
        }
        self.held_index = None;
    }

    /// The kinds whose records one record is now to stand for; no tags, for all.
    fn to_join(&self, arrived: &RecordTags) -> SmallVec<[RecordTags; 1]> {
        if self.joined_all.is_some() {
            return SmallVec::new();
        }
        let Some(counts) = &self.counts else {
            return SmallVec::new();
        };
        let total_kinds = counts.len() + self.joined.len();
        if total_kinds > Self::KINDS {
            return SmallVec::from_iter([RecordTags::new()]);
        }
        if counts.get(arrived).is_some_and(|&n| n > Self::EXACT)
            && !self.has_joined_exact(arrived)
        {
            return SmallVec::from_iter([arrived.clone()]);
        }
        SmallVec::new()
    }
}

impl Solving {
    /// Hold a `?` or `$` whose operand is not decided yet: `out` takes
    /// what it leaves of the operand once that is, `raised` the payloads of
    /// the errors a `?` takes off, and `taken` what it was found to take.
    pub fn hold_strip(
        &mut self,
        operand: Type,
        out: Type,
        raised: Option<Type>,
        taken: Arc<OnceLock<Taken>>,
    ) {
        self.track_open_non_generic(&operand);
        self.track_open_non_generic(&out);
        if let Some(r) = &raised {
            self.track_open_non_generic(r);
        }
        self.strips.push((operand, out, raised, taken, self.site()))
    }

    /// What a `?` or `$` leaves of the decided operand `shape` goes to
    /// `out`, and the payloads of the errors a `?` takes off to `raised`.
    /// Where either is a variable of the scheme closing at `min`, what
    /// reaches it now is the scheme's too, as it is where no `?` stands
    /// between: each instance decides it.
    pub(super) fn stripped(
        &mut self,
        env: &Env,
        shape: &Type,
        out: &Type,
        raised: &Option<Type>,
        slot: &OnceLock<Taken>,
        min: u32,
    ) -> Result<()> {
        let (left, payloads, taken) = strip(env, shape, raised.is_some())?;
        slot.get_or_init(|| taken);
        if min > 0 && open_cells(out).iter().any(quantified) {
            self.quantify(&left, min - 1);
        }
        self.constrain(env, &left, out)?;
        for to in raised.iter() {
            if min > 0 && open_cells(to).iter().any(quantified) {
                for p in &payloads {
                    self.quantify(p, min - 1);
                }
            }
            payloads.iter().try_for_each(|p| self.constrain(env, p, to))?
        }
        if min > 0 {
            for to in [out].into_iter().chain(raised.iter()) {
                if open_cells(to).iter().any(quantified) {
                    self.quantify(to, min - 1)
                }
            }
        }
        Ok(())
    }

    fn extrude_use_type(
        &mut self,
        env: &Env,
        v: &TVar,
        t: &mut Type,
        pol: Polarity,
        at: Level,
    ) -> Result<()> {
        if self.effective_depth(t) <= at.depth() {
            return Ok(());
        }
        if pol == Polarity::Neg && open(&shallow(t)).is_some() {
            return Ok(());
        }
        let norm = match pol == Polarity::Pos && self.external_scheme(t) {
            true => self.instantiate(t, Level::GENERIC.depth() - 1, at),
            false => t.clone(),
        };
        let extruded = self.extrude(env, &norm, pol, at)?;
        self.escapes(&extruded, at)?;
        self.sinks_sealed(v)?;
        *t = extruded;
        Ok(())
    }

    pub(super) fn normalize_use_for_cell(
        &mut self,
        env: &Env,
        v: &TVar,
        u: Use,
    ) -> Result<Use> {
        let at = v.level();
        match u {
            Use::Write { mut value } => {
                self.extrude_use_type(env, v, &mut value, Polarity::Pos, at)?;
                Ok(Use::Write { value })
            }
            Use::With { mut fields, mut out } => {
                // Normalize `Use::With` replacement types to the shallower of
                // `v`'s level and `out`'s level so neither a cyclic update nor
                // an outer open cell captures a deeper rigid variable.
                let field_at = match open(&shallow(&out)).map(|w| w.level()) {
                    Some(out_at) if out_at.depth() < at.depth() => out_at,
                    _ => at,
                };
                for (_, ft) in fields.iter_mut() {
                    self.extrude_use_type(env, v, ft, Polarity::Pos, field_at)?;
                }
                self.extrude_use_type(env, v, &mut out, Polarity::Neg, at)?;
                Ok(Use::With { fields, out })
            }
            Use::Field { field, mut out, write } => {
                let pol = if write { Polarity::Inv } else { Polarity::Neg };
                self.extrude_use_type(env, v, &mut out, pol, at)?;
                Ok(Use::Field { field, out, write })
            }
            Use::Index { i, mut out, write, from } => {
                let pol = if write { Polarity::Inv } else { Polarity::Neg };
                self.extrude_use_type(env, v, &mut out, pol, at)?;
                Ok(Use::Index { i, out, write, from })
            }
            Use::Element { mut out } => {
                self.extrude_use_type(env, v, &mut out, Polarity::Neg, at)?;
                Ok(Use::Element { out })
            }
            Use::Call { mut args, mut out, mut throws } => {
                for (_, arg) in args.iter_mut() {
                    self.extrude_use_type(env, v, arg, Polarity::Pos, at)?;
                }
                self.extrude_use_type(env, v, &mut out, Polarity::Neg, at)?;
                self.extrude_use_type(env, v, &mut throws, Polarity::Neg, at)?;
                Ok(Use::Call { args, out, throws })
            }
            Use::Method {
                method,
                name,
                typings,
                receiver,
                at: recv_at,
                mut args,
                mut out,
                mut throws,
                mut level,
            } => {
                for (i, (_, arg)) in args.iter_mut().enumerate() {
                    if i != recv_at {
                        self.extrude_use_type(env, v, arg, Polarity::Pos, at)?;
                    }
                }
                self.extrude_use_type(env, v, &mut out, Polarity::Neg, at)?;
                self.extrude_use_type(env, v, &mut throws, Polarity::Neg, at)?;
                if level.depth() > at.depth() {
                    level = at;
                }
                Ok(Use::Method {
                    method,
                    name,
                    typings,
                    receiver,
                    at: recv_at,
                    args,
                    out,
                    throws,
                    level,
                })
            }
            u @ (Use::Select(_) | Use::Routed(..)) => Ok(u),
        }
    }

    fn watch_method_open(&mut self, env: &Env, recv: &Type, u: Use) -> Result<()> {
        let Use::Method {
            method,
            name,
            typings,
            receiver,
            at: recv_at,
            mut args,
            out,
            throws,
            mut level,
        } = u
        else {
            unreachable!()
        };
        if let Some(min_level) = open_cells(recv)
            .into_iter()
            .map(|v| v.level())
            .min_by_key(|l| l.depth())
            .filter(|l| l.depth() < level.depth())
        {
            level = min_level;
        }
        let (ctor_cell, elem_cell) = {
            let _at = AtLevel::enter(level);
            (
                TVar::empty_named(arcstr::literal!("_ctor")),
                TVar::empty_named(arcstr::literal!("_elem")),
            )
        };
        let app = Type::App(
            TypArc::new(Type::TVar(ctor_cell.clone())),
            TypArc::new(Type::TVar(elem_cell.clone())),
        );
        args[recv_at].1 = app.clone();
        let method_use = Use::Method {
            method,
            name,
            typings,
            receiver,
            at: recv_at,
            args,
            out,
            throws,
            level,
        };
        self.watch_inner(env, &ctor_cell, method_use)?;
        self.constrain(env, recv, &app)
    }

    fn watch_inner(&mut self, env: &Env, v: &TVar, u: Use) -> Result<bool> {
        let addr = v.cell_addr();
        if self.watching.iter().any(|(a, w)| *a == addr && same_use(w, &u)) {
            return Ok(false);
        }
        let u = self.normalize_use_for_cell(env, v, u)?;
        if self.watching.iter().any(|(a, w)| *a == addr && same_use(w, &u)) {
            return Ok(false);
        }
        self.watching.push((addr, u.clone()));
        let res = (|| -> Result<bool> {
            let mut existing = flowing(v, &mut SmallVec::new());
            if matches!(u, Use::With { .. }) {
                existing.sort_by_cached_key(|t| !self.stands_for_many(t))
            }
            let v = v.clone();
            for p in use_outs(&u).iter() {
                self.sent(p, &v)
            }
            let site = self.site();
            u.each(&mut |ut| self.track_open_non_generic(ut));
            let idx = use_count(&v);
            let kept_idx = self.kept.len();
            let outcome = self.write(&v, Kept::Use(u.clone(), false, site.clone()));
            self.track(&v);
            let mut met = false;
            for l in existing {
                if self.apply(env, &u, &l)? {
                    met = true;
                    if matches!(outcome, WriteOutcome::Applied) {
                        self.write(&v, Kept::Met(idx));
                    }
                }
            }
            match outcome {
                WriteOutcome::Applied => {
                    met |= known(&v, |k| k.uses.get(idx).is_some_and(|u| u.1));
                }
                WriteOutcome::Kept if met => {
                    if let Some((_, Kept::Use(_, m, _))) = self.kept.get_mut(kept_idx) {
                        *m = true;
                    }
                }
                WriteOutcome::Kept | WriteOutcome::Skipped => (),
            }
            if !met
                && let Use::Routed(id, _) = &u
                && *id < self.selects.len()
                && self.selects[*id].instance
            {
                self.select_scrutinee(*id, Type::TVar(v.clone()));
            }
            Ok(met)
        })();
        self.watching.pop();
        res
    }

    /// Register a use of whatever `t` turns out to be.
    pub fn watch(&mut self, env: &Env, t: &Type, u: Use) -> Result<()> {
        for v in use_outs(&u) {
            self.track(&v);
        }
        let u = match u {
            Use::Select(id) => {
                self.select_scrutinee(id, t.clone());
                Use::Routed(id, self.selects[id].template.clone())
            }
            u => u,
        };
        let t = shallow(t);
        let t = match &t {
            Type::App(c, x) => Type::app_filled(c, x).unwrap_or(t),
            _ => t,
        };
        if let Some(v) = open(&t) {
            if matches!(&u, Use::Method { .. }) {
                return self.watch_method_open(env, &t, u);
            }
            return self.watch_inner(env, v, u).map(|_| ());
        }
        self.apply(env, &u, &t).map(|_| ())
    }

    /// The part `t` of a value goes to `out`, the place a read or a
    /// reference stands for. One that may be written through takes the
    /// part's exact type: what is written must fit every value the place
    /// may be a part of.
    fn part(&mut self, env: &Env, t: &Type, out: &Type, write: bool) -> Result<()> {
        match write {
            false => self.constrain(env, t, out),
            true => self.equal(env, t, out).map_err(|e| {
                e.context(
                    "a writable reference to a part of a union needs the part to be \
                     one type in every member",
                )
            }),
        }
    }

    #[allow(clippy::too_many_arguments)]
    fn apply_method_typing(
        &mut self,
        env: &Env,
        recv: &Type,
        typings: &[Type],
        receiver: usize,
        at: usize,
        args: &[Arg],
        out: &Type,
        throws: &Type,
        level: Level,
    ) -> Result<bool> {
        for typed in typings.iter() {
            let mut matched = None;
            let ok = self.attempting(|s| {
                let typed = s.instantiate(typed, 0, level);
                let Type::Fn(ft) = &typed else {
                    bail!("method typing is not a function")
                };
                let positional = ft
                    .args
                    .iter()
                    .filter(|a| matches!(a.kind, FnArgKind::Positional { .. }));
                let Some(formal) = positional.clone().nth(receiver) else {
                    bail!("method typing missing receiver")
                };
                s.constrain(env, recv, &formal.typ)?;
                matched = Some(ft.clone());
                Ok(())
            });
            if ok && let Some(ft) = matched {
                let mut args: SmallVec<[Arg; 4]> = args.iter().cloned().collect();
                args[at].1 = recv.clone();
                self.call(env, &ft, &args, out)?;
                self.constrain(env, &ft.throws, throws)?;
                return Ok(true);
            }
        }
        Ok(false)
    }

    /// Apply a use to one type that reaches it; false where the type says
    /// nothing (bottom).
    pub(super) fn apply(&mut self, env: &Env, u: &Use, a: &Type) -> Result<bool> {
        if let Use::Select(id) | Use::Routed(id, _) = u {
            return self.select_route(env, *id, a).map(|()| true);
        }
        let a = shallow(a);
        let a = match &a {
            Type::App(c, x) => Type::app_filled(c, x).unwrap_or(a),
            _ => a,
        };
        if let Use::Method {
            method: _,
            name,
            typings,
            receiver,
            at,
            args,
            out,
            throws,
            level,
        } = u
        {
            if matches!(a, Type::Bottom) {
                return Ok(false);
            }
            if a.holes() > 0 {
                let recv = match &shallow(&args[*at].1) {
                    Type::App(_, elem) => a.fill_hole(elem).unwrap_or(a.clone()),
                    _ => a.clone(),
                };
                if self.apply_method_typing(
                    env, &recv, typings, *receiver, *at, args, out, throws, *level,
                )? {
                    return Ok(true);
                }
                bail!("{recv} has no implementation of {name}");
            }
            if let Type::Rigid(v) = &a {
                if let Type::App(_, elem) = &shallow(&args[*at].1) {
                    let recv = Type::App(TypArc::new(a.clone()), elem.clone());
                    if self.apply_method_typing(
                        env, &recv, typings, *receiver, *at, args, out, throws, *level,
                    )? {
                        return Ok(true);
                    }
                }
                let mut any = false;
                for b in v.bounds().iter() {
                    if !is_predicate(env, b) {
                        any |= self.apply(env, u, b)?;
                    }
                }
                return match any {
                    true => Ok(true),
                    false => bail!(
                        "{} needs its type known here: annotate the binding",
                        u.needs()
                    ),
                };
            }
            if matches!(a, Type::Scheme(_)) {
                return Ok(false);
            }
            if let Type::TVar(v) = &a {
                if v.is_open() && !quantified(v) {
                    self.watch_method_open(env, &a, u.clone())?;
                    return Ok(false);
                }
                return Ok(false);
            }
            if let Type::App(c, _) = &a
                && open(&shallow(c)).is_some()
            {
                self.watch_method_open(env, &a, u.clone())?;
                return Ok(false);
            }
            let mut peeled = a.clone();
            let mut seen: SmallVec<[TypeDefId; 4]> = SmallVec::new();
            while let Type::Ref(tr) = &peeled
                && tr.params.is_empty()
                && !peeled.is_trait_ref(env)
            {
                let Some(r) = tr.resolve_in(env) else { break };
                let key = r.def_key();
                if seen.contains(&key) {
                    break;
                }
                seen.push(key);
                let next = shallow(&peeled.lookup_ref(env)?);
                if next == peeled {
                    break;
                }
                peeled = next;
            }
            if matches!(peeled, Type::Set(_)) {
                bail!(
                    "{a} has no implementation of {name}: a constructor trait requires \
                     one type constructor"
                );
            }
            if self.apply_method_typing(
                env, &a, typings, *receiver, *at, args, out, throws, *level,
            )? {
                return Ok(true);
            }
            bail!("{a} has no implementation of {name}")
        }
        if let Use::With { fields, out } = u {
            return self.apply_with_arrival(env, &a, fields, out);
        }
        ensure_sufficient(|| match (&a, u) {
            (Type::Bottom, _) => Ok(false),
            (Type::Set(ms), _) => {
                let mut any = false;
                for m in ms.iter() {
                    any |= self.apply(env, u, m)?
                }
                Ok(any)
            }
            (Type::Ref(_), _) => self.apply(env, u, &a.lookup_ref(env)?),
            (
                Type::Rigid(v),
                Use::Field { write: true, .. } | Use::Index { write: true, .. },
            ) => {
                bail!(
                    "cannot take a mutable reference to a part of '{}: its upper bound \
                     is covariant and a caller may pass a narrower subtype",
                    printed_rigid_name(v)
                )
            }
            (Type::Rigid(v), _) => {
                let mut any = false;
                for b in v.bounds().iter() {
                    if !is_predicate(env, b) {
                        any |= self.apply(env, u, b)?
                    }
                }
                // CR claude for claude: [bug/medium] A read through a declared variable
                // with no bound that reads is told `annotate the binding`, but `|x: 'a|
                // x.b` is annotated: what helps is a bound, `'a: {b: i64}`, or a type
                // in place of 'a. `node::unknown_read` says exactly that and the check
                // never reaches it; the `Type::Rigid` arm for `Use::Method` above has
                // the same text, and the pins `a_field_read_..` and
                // `a_tuple_read_through_a_declared_variable_names_its_declaration` now
                // expect it. `x[0]`, `x(1)` and `*x` name no remedy and print `'_1:
                // unbound`. Move the declared-variable wording of `unknown_read` here
                // and use it for all of them. probe:
                // design/review-2026-12-26/repro/x-diagnostics-declared-read-remedy.sh
                // (x-diagnostics-09)
                match any {
                    true => Ok(true),
                    false => {
                        bail!(
                            "{} needs its type known here: annotate the binding",
                            u.needs()
                        )
                    }
                }
            }
            // CR claude for claude: [bug/medium] A `Type::App` whose constructor is
            // still an open cell has no arm here: `app_filled` gives nothing for it,
            // and only `Use::Method` waits on the constructor (`watch_method_open`). So
            // an index or an abstract's `.0` on what a function generic over a
            // constructor trait returns is refused: `let f = |c: Collection<i64>|
            // Collection::filter(c, |x| x > 1); let b = f([1, 2]); b[0]$` says
            // "self<'a> is no array and no bytes", while `b[0..1]`, `&b[0]`, a select
            // on `b`, and `let b: Array<i64> = f([1, 2]); b[0]$` are accepted. Apply
            // the use to each constructor already below the cell, filled with the
            // argument, and keep it on the constructor cell for later ones, as
            // `watch_inner` does for a plain cell. probe:
            // design/review-2026-12-26/repro/x-check-build-index-of-constructor-result.gx
            // (x-check-build-01)
            (Type::TVar(v), _) if v.is_open() && !quantified(v) => {
                self.watch_inner(env, v, u.clone())
            }
            (Type::TVar(_) | Type::Scheme(_), _) => Ok(false),
            (Type::Struct(fs), Use::Field { field, out, write }) => {
                match fs.iter().find(|(n, ..)| n == field) {
                    Some((_, t, _)) => self.part(env, t, out, *write).map(|()| true),
                    None => bail!("{a} has no field {field}"),
                }
            }
            (Type::Abstract { id, params }, Use::Index { i: 0, out, write, from }) => {
                match env.abstract_rep(*id, from).and_then(|_| rep(env, id, params)) {
                    Some(rep) => self.part(env, &rep, out, *write).map(|()| true),
                    None => bail!(
                        "the definition of {a} is not visible here, so its payload \
                         cannot be read"
                    ),
                }
            }
            (Type::Error(t), Use::Index { i: 0, out, write, .. }) => {
                self.part(env, t, out, *write).map(|()| true)
            }
            (Type::Tuple(ts), Use::Index { i, out, write, .. }) => match ts.get(*i) {
                Some(t) => self.part(env, t, out, *write).map(|()| true),
                // CR claude for claude: [bug/low] `{a}` prints an inference variable
                // for every part that came through a `let`, though the check knows its
                // type: `let a = 1; let t = (a, "x"); t.7` says `('_1, string) has no
                // element 7`, where the literal tuple says `(i64, string)`. The `has no
                // field` and `is not a function` refusals in `apply`, and a let
                // pattern's in `Template::missing_case`, do the same. Print the type
                // through `Brief`, which follows the variables and caps the length.
                // probe: design/review-2026-12-26/repro/x-rerun-4-refusal-names-cell.sh
                // (x-rerun-4-05)
                None => bail!("{a} has no element {i}"),
            },
            (Type::Array(t), Use::Element { out }) => {
                self.constrain(env, t, out).map(|()| true)
            }
            (Type::Primitive(p), Use::Element { out }) if *p == Typ::Bytes => {
                self.constrain(env, &Type::Primitive(Typ::U8.into()), out).map(|()| true)
            }
            (_, Use::Element { .. }) => bail!("{a} is no array and no bytes"),
            (Type::Fn(ft), Use::Call { args, out, throws }) => {
                self.call(env, ft, args, out)?;
                self.constrain(env, &ft.throws, throws).map(|()| true)
            }
            (Type::ByRef(Mutability::Mut, t), Use::Write { value }) => {
                self.constrain(env, value, t).map(|()| true)
            }
            (Type::ByRef(Mutability::Shared, _), Use::Write { .. }) => {
                bail!(
                    "can't write through a read-only reference ({a}): take it with \
                     `&mut`; one read out of an abstract value is writable only where \
                     a type test names the instance, `W<T> as W(r)`"
                )
            }
            (_, Use::Write { .. }) => bail!("expected a reference not {a}"),
            (_, Use::Field { field, .. }) => bail!("{a} has no field {field}"),
            (_, Use::Index { i, .. }) => bail!("{a} has no element {i}"),
            (_, Use::Call { .. }) => bail!("{a} is not a function"),
            (_, Use::With { .. }) => bail!("{a} is not a struct"),
            (_, Use::Select(_) | Use::Routed(..)) => Ok(false),
            (_, Use::Method { name, .. }) => bail!("{a} has no implementation of {name}"),
        })
    }

    /// Apply `Use::With` to one arrival `a`, each record of a union on its own.
    fn apply_with_arrival(
        &mut self,
        env: &Env,
        a: &Type,
        fields: &[(ArcStr, Type)],
        out: &Type,
    ) -> Result<bool> {
        let mut any = false;
        let mut open_vars: SmallVec<[TVar; 2]> = SmallVec::new();
        let mut seen_refs = TypeSeen::new();
        let mut stack: SmallVec<[Type; 8]> = SmallVec::new();
        stack.push(a.clone());
        while let Some(cur) = stack.pop() {
            let cur = shallow(&cur);
            let cur = match &cur {
                Type::App(c, x) => Type::app_filled(c, x).unwrap_or(cur),
                _ => cur,
            };
            match cur {
                Type::Bottom => (),
                Type::Set(ref ms) => stack.extend(ms.iter().rev().cloned()),
                named @ Type::Ref(_) => {
                    if seen_refs.insert(named.clone()) {
                        stack.push(named.lookup_ref(env)?);
                    }
                }
                Type::Rigid(ref v) => {
                    let mut rigid_any = false;
                    let u = Use::With {
                        fields: fields.iter().cloned().collect(),
                        out: out.clone(),
                    };
                    for b in v.bounds().iter() {
                        if !is_predicate(env, b) {
                            rigid_any |= self.apply(env, &u, b)?;
                        }
                    }
                    if !rigid_any {
                        bail!(
                            "{} needs its type known here: annotate the binding",
                            u.needs()
                        )
                    }
                    any = true;
                }
                Type::TVar(ref v) if v.is_open() && !quantified(v) => {
                    if !open_vars.iter().any(|w| w.same_cell(v)) {
                        open_vars.push(v.clone());
                    }
                }
                Type::TVar(_) | Type::Scheme(_) => (),
                Type::Struct(ref fs) => {
                    self.apply_with_record(env, &cur, fs, fields, out)?;
                    any = true
                }
                other => bail!("{other} is not a struct"),
            }
        }
        if !open_vars.is_empty() {
            let u =
                Use::With { fields: fields.iter().cloned().collect(), out: out.clone() };
            for v in open_vars {
                any |= self.watch_inner(env, &v, u.clone())?;
            }
        }
        Ok(any)
    }

    /// Apply a `Use::With` struct update to the record `a`. A chain of updates
    /// makes a product of what each writes, so past 32 records of one kind in
    /// one `out`, or where one that stands for many of it arrives, one record
    /// stands for that kind; past 256 kinds one stands for all.
    fn apply_with_record(
        &mut self,
        env: &Env,
        a: &Type,
        fs: &[(ArcStr, Type, WrittenAt)],
        fields: &[(ArcStr, Type)],
        out: &Type,
    ) -> Result<()> {
        if let Some((n, _)) =
            fields.iter().find(|(n, _)| !fs.iter().any(|(m, ..)| m == n))
        {
            bail!("{a} has no field {n}")
        }
        let updated = Type::Struct(TypSlice::from_iter(fs.iter().map(|(n, t, at)| {
            let t = fields.iter().find(|(m, _)| m == n).map_or(t, |(_, t)| t);
            (n.clone(), t.clone(), *at)
        })));
        let out_shallow = shallow(out);
        let Some(out_v) = open(&out_shallow).filter(|v| !v.level().is_generic()) else {
            return self.constrain(env, &updated, out);
        };
        let kind = self.record_kind(a, fs);
        let names: FieldNames = fs.iter().map(|(n, ..)| n.clone()).collect();
        let key: WithShapeKey = (out_v.cell_addr(), names);
        let shape = self.with_shapes.entry(key.clone()).or_default();
        let stands_for = |t: &RecordTags| t.is_empty() || *t == kind.tags;
        if let Some(j) = shape.find_joined(&kind.tags) {
            let j = j.clone();
            return self.constrain(env, &updated, &j);
        }
        let sent = match shape.find_same(&updated, &kind.tags) {
            Some(true) => return Ok(()),
            Some(false) => true,
            None => false,
        };
        shape.push_held(kind.clone(), updated.clone());
        let join = shape.to_join(&kind.tags);
        if self.attempts > 0 {
            self.with_shapes_undo.push(WithShapeUndo::Held(
                key.clone(),
                kind.tags.clone(),
                updated.clone(),
            ))
        }
        self.made_record(&updated, &kind);
        let alone = !join.iter().any(stands_for);
        for tags in join {
            self.join_records(env, &key, tags, fs, out_v.level(), out)?
        }
        match alone && !sent {
            true => self.constrain(env, &updated, out),
            false => Ok(()),
        }
    }

    /// Give `out` one record that stands for all it holds of the kind `tags`,
    /// or for all it holds where `tags` is empty. `like` has its fields.
    fn join_records(
        &mut self,
        env: &Env,
        key: &WithShapeKey,
        tags: RecordTags,
        like: &[(ArcStr, Type, WrittenAt)],
        level: Level,
        out: &Type,
    ) -> Result<()> {
        let mut cell = || {
            let _at = AtLevel::enter(level);
            let v = TVar::default();
            self.track(&v);
            Type::TVar(v)
        };
        let fs = like.iter().map(|(n, _, at)| (n.clone(), cell(), *at));
        let joined = Type::Struct(TypSlice::from_iter(fs));
        let record_undo = self.attempts > 0;
        let shape = self.with_shapes.entry(key.clone()).or_default();
        let (held, removed) = shape.take_for_join(&tags, joined.clone(), record_undo);
        if record_undo {
            self.with_shapes_undo.push(WithShapeUndo::Joined(key.clone(), removed))
        }
        self.made_record(&joined, &RecordKind { tags, joined: true });
        for r in held.iter() {
            self.constrain(env, r, &joined)?
        }
        self.constrain(env, &joined, out)
    }

    // CR claude for claude: [bug/low] A verdict can still turn on the order of two arms.
    // Where two updates of records of different kinds give one record, and a select
    // takes both results, the cell of the select keeps the first of the two and drops
    // the other as one it holds, so at the next update the record counts for one kind
    // alone (`apply_with_record` counts it for both where they meet in one `out`). It
    // takes more than 32 records of one kind, some of them shared, and a declared
    // type that keeps them apart. In the probe `let u = {t with n: 1}` is refused, and
    // with the first two arms of `t` swapped it is accepted, as b30e3195f accepts both.
    // `let t: [..] = select ..` with the union written passes in both. Let the kind of
    // a dropped record join that of the one that stays (`Solving::record`). probe:
    // design/review-2026-12-26/repro/fix27-b-05-update-order-of-arms.gx (fix27-b-05)
    /// The kind of the record `a`, whose fields are `fs`: what the update that
    /// made it kept, else what its own tags say.
    fn record_kind(&self, a: &Type, fs: &[(ArcStr, Type, WrittenAt)]) -> RecordKind {
        if let Some((k, _)) = a.part_key().and_then(|k| self.with_made.get(&k)) {
            return k.clone();
        }
        let tag = |t: &Type| match &shallow(t) {
            Type::Variant(tag, ts, _) => Some((tag.clone(), ts.len())),
            _ => None,
        };
        RecordKind { tags: fs.iter().map(|(_, t, _)| tag(t)).collect(), joined: false }
    }

    fn made_record(&mut self, record: &Type, kind: &RecordKind) {
        let Some(key) = record.part_key() else { return };
        self.with_made.insert(key, (kind.clone(), record.clone()));
        if self.attempts > 0 {
            self.with_shapes_undo.push(WithShapeUndo::Made(key))
        }
    }

    /// Whether `t` is a record an update made to stand for many.
    fn stands_for_many(&self, t: &Type) -> bool {
        let made = shallow(t).part_key().and_then(|k| self.with_made.get(&k));
        made.is_some_and(|(k, _)| k.joined)
    }

    /// A call of a function whose type is known: each argument fits its
    /// parameter, in the order written, and the result goes to `out`.
    pub fn call(
        &mut self,
        env: &Env,
        ft: &FnType,
        args: &[Arg],
        out: &Type,
    ) -> Result<()> {
        self.call_at(env, ft, args, out, &mut |_, e| e)
    }

    /// Record copied cells of `rtype` that stand beside `null` or `Error` in
    /// the callee's own return type before any caller arguments flow in.
    fn note_callee_strippable(&mut self, env: &Env, rtype: &Type) {
        if rtype.is_tvar_free() {
            return;
        }
        let mut members: SmallVec<[Type; 4]> = SmallVec::new();
        if members_of(env, rtype, &mut members).is_err() {
            return;
        }
        let mut seen: LPooled<AHashSet<usize>> = LPooled::take();
        let mut candidate_vars: SmallVec<[usize; 4]> = SmallVec::new();
        let mut has_null = false;
        let mut has_err = false;
        let mut idx = 0;
        while idx < members.len() {
            let m = members[idx].clone();
            idx += 1;
            if let Some(u) = open(&m) {
                if !copied(u) || !seen.insert(u.cell_addr()) {
                    continue;
                }
                let lowers = u.cell_lower();
                let feds = feeders(u);
                let mut sub: SmallVec<[Type; 4]> = SmallVec::new();
                for l in lowers {
                    let _ = members_of(env, &l, &mut sub);
                }
                for f in feds {
                    if f.is_open() {
                        sub.push(Type::TVar(f));
                    }
                }
                let has_direct_strip = sub
                    .iter()
                    .any(|s| holds_null(s) || holds_errors(std::slice::from_ref(s)));
                if !has_direct_strip {
                    candidate_vars.push(u.cell_addr());
                }
                if has_direct_strip || sub.iter().any(|s| open(s).is_some()) {
                    members.extend(sub);
                }
            } else {
                has_null |= holds_null(&m);
                has_err |= holds_errors(std::slice::from_ref(&m));
            }
        }
        let flags = (if has_null { STRIP_NULL } else { 0 })
            | (if has_err { STRIP_ERROR } else { 0 });
        if flags != 0 {
            for addr in candidate_vars {
                *self.callee_strippable.entry(addr).or_insert(0) |= flags;
            }
        }
    }

    /// [`Self::call`], a refusal of the argument at index `i` of `args`
    /// told through `at(i, ..)`.
    pub fn call_at(
        &mut self,
        env: &Env,
        ft: &FnType,
        args: &[Arg],
        out: &Type,
        at: &mut dyn FnMut(usize, anyhow::Error) -> anyhow::Error,
    ) -> Result<()> {
        self.note_callee_strippable(env, &ft.rtype);
        let labeled = |a: &FnArgType| match &a.kind {
            FnArgKind::Labeled { name, default } => {
                Some((name.clone(), default.is_some()))
            }
            FnArgKind::Positional { .. } => None,
        };
        let mut formals = ft.args.iter().filter(|a| labeled(a).is_none());
        for (i, (_, arg)) in args.iter().enumerate().filter(|(_, (l, _))| l.is_none()) {
            match (formals.next(), &ft.vargs) {
                (Some(f), _) => self
                    .constrain(env, arg, &f.typ)
                    .map_err(|e| at(i, takes_nothing(&f.typ, e)))?,
                (None, Some(v)) => self.constrain(env, arg, v).map_err(|e| at(i, e))?,
                (None, None) => bail!("too many arguments: the function is {ft}"),
            }
        }
        if formals.next().is_some() {
            bail!("missing argument: the function is {ft}")
        }
        let given = args.iter().enumerate();
        for (i, label, arg) in
            given.filter_map(|(i, (l, t))| l.as_ref().map(|l| (i, l, t)))
        {
            let named = |f: &&FnArgType| labeled(f).is_some_and(|(n, _)| &n == label);
            match ft.args.iter().find(named) {
                Some(f) => self.constrain(env, arg, &f.typ).map_err(|e| at(i, e))?,
                None => bail!("no argument #{label}: the function is {ft}"),
            }
        }
        for a in ft.args.iter() {
            let Some((name, optional)) = labeled(a) else { continue };
            match args.iter().any(|(l, _)| l.as_ref() == Some(&name)) {
                true => (),
                false if optional => self.omitted(env, &name, a)?,
                false => {
                    bail!("missing required argument #{name}: the function is {ft}")
                }
            }
        }
        self.made_by_calls(ft);
        if self.has_type_directed && !self.deriving && self.attempts == 0 {
            self.called.push(ft.clone());
        }
        self.constrain(env, &ft.rtype, out)
    }

    /// Find whether a refused ⊥ type-directed cell belongs to a user-defined
    /// call's return type or to a specific formal parameter, walked only on
    /// the error path so happy-path calls pay nothing.
    pub(super) fn call_role_of(&self, target: &TVar) -> Option<CallRole> {
        let addr = target.cell_addr();
        let reaches = |start: &Type, upward: bool| -> bool {
            let mut seen_cells: LPooled<AHashSet<usize>> = LPooled::take();
            let mut seen_nodes = PinnedNodeSet::new();
            let mut work: LPooled<Vec<Type>> = LPooled::take();
            work.push(start.clone());
            while let Some(t) = work.pop() {
                match &t {
                    Type::TVar(u) => {
                        let a = u.cell_addr();
                        if a == addr {
                            return true;
                        }
                        if !seen_cells.insert(a) {
                            continue;
                        }
                        if let Some(b) = u.binding() {
                            work.push(b);
                        }
                        if upward {
                            work.extend(u.cell_above());
                        } else {
                            work.extend(u.cell_lower());
                            for f in known(u, |k| k.from.clone()) {
                                work.push(Type::TVar(f));
                            }
                        }
                    }
                    other => {
                        if !seen_nodes.visit_part(other) {
                            continue;
                        }
                        let _ = other.try_for_each_child::<()>(&mut |c| {
                            work.push(c.clone());
                            ControlFlow::Continue(())
                        });
                    }
                }
            }
            false
        };
        for ft in self.called.iter() {
            if ft.lambda_ids.own().is_some() && reaches(&ft.rtype, false) {
                return Some(CallRole::UserResult);
            }
            let mut pos_idx = 0usize;
            for a in ft.args.iter() {
                let label = match &a.kind {
                    FnArgKind::Labeled { name, .. } => format_compact!("#{name}"),
                    FnArgKind::Positional { name: Some(n) } => {
                        pos_idx += 1;
                        CompactString::from(n.as_str())
                    }
                    FnArgKind::Positional { name: None } => {
                        let i = pos_idx;
                        pos_idx += 1;
                        format_compact!("arg{i}")
                    }
                };
                if reaches(&a.typ, true) {
                    return Some(CallRole::Param(label));
                }
            }
        }
        None
    }

    /// A call leaves out the label `name` of the argument `a`: its default
    /// goes to the parameter, as if the call had written it.
    pub(super) fn omitted(
        &mut self,
        env: &Env,
        name: &ArcStr,
        a: &FnArgType,
    ) -> Result<()> {
        let Some(default) = a.kind.own_default() else { return Ok(()) };
        self.constrain(env, default, &a.typ).map_err(|e| {
            let e = crate::typ::mismatch::TypeMismatch::noting_settled(env, &a.typ, e);
            e.context(format!(
                "the default of #{name} is passed here, where the call leaves #{name} out"
            ))
        })
    }
}

#[cfg(test)]
mod test {
    use super::*;
    use crate::typ::{
        cast::tests::{parsed, typed},
        setops::IDENTITY_STEPS,
        tvar::{AtLevel, Level},
    };
    use arcstr::literal;

    fn var(name: &str) -> (TVar, Type) {
        let _at = AtLevel::enter(Level::TOP);
        let tv = TVar::empty_named(ArcStr::from(name));
        (tv.clone(), Type::TVar(tv))
    }

    const PRIMITIVES: [&str; 6] = ["i64", "string", "bool", "f64", "bytes", "null"];

    /// The fields `a` and `b` of the record `i` of 36 that hold no tag.
    fn untagged(i: usize) -> CompactString {
        format_compact!("a: {}, b: {}", PRIMITIVES[i / 6], PRIMITIVES[i % 6])
    }

    fn joined(s: &Solving) -> bool {
        s.with_shapes.values().any(|w| !w.joined.is_empty())
    }

    #[test]
    fn with_threshold_keeps_correlated_structs_exact() {
        crate::typ::bounds::scoped(|| {
            let (env, _) = typed(&[], "null");
            let mut s = Solving::default();
            let (src, tsrc) = var("src");
            let (out, tout) = var("out");
            s.track(&src);
            s.track(&out);
            s.watch(
                &env,
                &tsrc,
                Use::With {
                    fields: smallvec::smallvec![(literal!("n"), parsed(&env, "i64"))],
                    out: tout.clone(),
                },
            )
            .unwrap();
            let s1 = parsed(&env, "{ k: `A, n: i64, v: i64 }");
            let s2 = parsed(&env, "{ k: `B, n: i64, v: string }");
            let expected =
                parsed(&env, "[{ k: `A, n: i64, v: i64 }, { k: `B, n: i64, v: string }]");
            s.constrain(&env, &s1, &tsrc).unwrap();
            s.constrain(&env, &s2, &tsrc).unwrap();
            s.constrain(&env, &tout, &expected).unwrap();
            s.finish(&env).unwrap();
            assert!(!joined(&s), "2 correlated records must stay apart");
        });
    }

    #[test]
    fn with_joins_untagged_records_past_the_limit_in_any_order() {
        crate::typ::bounds::scoped(|| {
            let (env, _) = typed(&[], "null");
            let records: Vec<Type> = (0..34)
                .map(|i| parsed(&env, &format_compact!("{{ {}, c: i64 }}", untagged(i))))
                .collect();
            let run = |order: &[usize]| -> Type {
                let mut s = Solving::default();
                let (src, tsrc) = var("src");
                let (out, tout) = var("out");
                s.track(&src);
                s.track(&out);
                let fields = smallvec::smallvec![(literal!("c"), parsed(&env, "string"))];
                s.watch(&env, &tsrc, Use::With { fields, out: tout.clone() }).unwrap();
                for &i in &order[..32] {
                    s.constrain(&env, &records[i], &tsrc).unwrap();
                }
                assert!(!joined(&s), "32 records stay apart");
                let committed = s.attempting(|s| {
                    s.constrain(&env, &records[order[32]], &tsrc)?;
                    assert!(joined(s));
                    bail!("force rollback")
                });
                assert!(!committed);
                assert!(!joined(&s), "a failed attempt joins nothing");
                assert!(s.with_made.values().all(|(k, _)| !k.joined));
                s.constrain(&env, &records[order[32]], &tsrc).unwrap();
                assert!(joined(&s));
                let lowers = out.cell_lower().len();
                s.constrain(&env, &records[order[33]], &tsrc).unwrap();
                assert_eq!(
                    out.cell_lower().len(),
                    lowers,
                    "a later record feeds the joined one's cells"
                );
                s.finish(&env).unwrap();
                deep(&tout)
            };
            let order: Vec<usize> = (0..34).collect();
            let fwd = run(&order);
            let rev = run(&order.into_iter().rev().collect::<Vec<_>>());
            let any = PRIMITIVES.join(", ");
            let expected =
                parsed(&env, &format_compact!("{{ a: [{any}], b: [{any}], c: string }}"));
            for got in [&fwd, &rev] {
                assert!(expected.contains(&env, got).unwrap());
                assert!(got.contains(&env, &expected).unwrap());
            }
        });
    }

    /// Past the limit a tag, bare or with values, keeps its records apart from
    /// another's, through a second update and in either order.
    #[test]
    fn with_joins_records_by_their_tags() {
        crate::typ::bounds::scoped(|| {
            let (env, _) = typed(&[], "null");
            let kinds = [("`A", "i64"), ("`B(i64)", "string"), ("`B(i64, i64)", "null")];
            let records: Vec<Type> = (0..108)
                .map(|i| {
                    let (k, v) = kinds[i % 3];
                    let rest = untagged(i / 3);
                    parsed(&env, &format_compact!("{{ {rest}, c: i64, k: {k}, v: {v} }}"))
                })
                .collect();
            let run = |records: &mut dyn Iterator<Item = &Type>| {
                let mut s = Solving::default();
                let cells: [(TVar, Type); 3] = std::array::from_fn(|_| var("s"));
                for (v, _) in &cells {
                    s.track(v);
                }
                for (pair, c) in cells.windows(2).zip(["string", "null"]) {
                    let fields = smallvec::smallvec![(literal!("c"), parsed(&env, c))];
                    let out = pair[1].1.clone();
                    s.watch(&env, &pair[0].1, Use::With { fields, out }).unwrap();
                }
                for t in records {
                    s.constrain(&env, t, &cells[0].1).unwrap();
                }
                assert!(joined(&s));
                let any = PRIMITIVES.join(", ");
                let whole = kinds.map(|(k, v)| {
                    format_compact!(
                        "{{ a: [{any}], b: [{any}], c: null, k: {k}, v: {v} }}"
                    )
                });
                let whole = parsed(&env, &format_compact!("[{}]", whole.join(", ")));
                s.constrain(&env, &cells[2].1, &whole).unwrap();
                s.finish(&env).unwrap();
                deep(&cells[2].1)
            };
            let (fwd, rev) = (run(&mut records.iter()), run(&mut records.iter().rev()));
            assert!(fwd.contains(&env, &rev).unwrap());
            assert!(rev.contains(&env, &fwd).unwrap());
        });
    }

    /// A record two kinds lead to counts for both, whichever comes first.
    #[test]
    fn with_counts_a_shared_record_for_each_kind() {
        crate::typ::bounds::scoped(|| {
            let (env, _) = typed(&[], "null");
            let of = |k: &str, n: usize| -> Vec<Type> {
                let record = |i| format_compact!("{{ {}, k: `{k} }}", untagged(i));
                (0..n).map(|i| parsed(&env, &record(i))).collect()
            };
            let (many, few) = (of("A", 33), of("B", 20));
            for records in [[&many, &few], [&few, &many]] {
                let mut s = Solving::default();
                let ((src, tsrc), (out, tout)) = (var("src"), var("out"));
                s.track(&src);
                s.track(&out);
                let fields = smallvec::smallvec![(literal!("k"), parsed(&env, "`C"))];
                s.watch(&env, &tsrc, Use::With { fields, out: tout.clone() }).unwrap();
                for t in records.into_iter().flatten() {
                    s.constrain(&env, t, &tsrc).unwrap();
                }
                assert!(joined(&s));
                s.finish(&env).unwrap();
            }
        });
    }

    #[test]
    fn with_joins_all_records_past_the_limit_of_tags() {
        crate::typ::bounds::scoped(|| {
            let (env, _) = typed(&[], "null");
            let mut s = Solving::default();
            let ((src, tsrc), (out, tout)) = (var("src"), var("out"));
            s.track(&src);
            s.track(&out);
            let fields = smallvec::smallvec![(literal!("n"), parsed(&env, "null"))];
            s.watch(&env, &tsrc, Use::With { fields, out: tout.clone() }).unwrap();
            for i in 0..256 {
                let t = parsed(&env, &format_compact!("{{ k: `K{i}, n: i64 }}"));
                s.constrain(&env, &t, &tsrc).unwrap();
            }
            assert!(!joined(&s), "256 tags stay apart");
            for i in 256..300 {
                let t = parsed(&env, &format_compact!("{{ k: `K{i}, n: i64 }}"));
                s.constrain(&env, &t, &tsrc).unwrap();
            }
            assert_eq!(out.cell_lower().len(), 257);
            s.finish(&env).unwrap();
        });
    }

    #[test]
    fn with_shared_out_different_updated_fields_preserves_both() {
        crate::typ::bounds::scoped(|| {
            let (env, _) = typed(&[], "null");
            let mut s = Solving::default();
            let (src1, tsrc1) = var("src1");
            let (src2, tsrc2) = var("src2");
            let (out, tout) = var("out");
            s.track(&src1);
            s.track(&src2);
            s.track(&out);
            s.watch(
                &env,
                &tsrc1,
                Use::With {
                    fields: smallvec::smallvec![(literal!("a"), parsed(&env, "i64"))],
                    out: tout.clone(),
                },
            )
            .unwrap();
            s.watch(
                &env,
                &tsrc2,
                Use::With {
                    fields: smallvec::smallvec![(literal!("b"), parsed(&env, "bytes"))],
                    out: tout.clone(),
                },
            )
            .unwrap();
            for i in 0..33 {
                let [c, d] = [PRIMITIVES[i / 6], PRIMITIVES[i % 6]];
                let t = format_compact!("{{ a: null, b: null, c: {c}, d: {d} }}");
                s.constrain(&env, &parsed(&env, &t), &tsrc1).unwrap();
            }
            assert!(joined(&s));
            // the other update writes `b` and keeps `a: string`
            let last = parsed(&env, "{ a: string, b: null, c: i64, d: i64 }");
            s.constrain(&env, &last, &tsrc2).unwrap();
            s.finish(&env).unwrap();
            let got = deep(&tout);
            let sample = parsed(&env, "{ a: string, b: bytes, c: i64, d: i64 }");
            assert!(
                got.contains(&env, &sample).unwrap(),
                "collapsed shared-out With must receive both kept `a: string` and replaced `b: bytes`, got {got}"
            );
        });
    }

    #[test]
    fn collapsed_with_join_cells_wait_for_pending_held_choice() {
        crate::typ::bounds::scoped(|| {
            let (env, _) = typed(&[], "null");
            let mut s = Solving::default();
            let mark = s.mark();
            let (src, tsrc) = var("src");
            let (out, tout) = var("out");
            let (maybe_last, tmaybe_last) = var("maybe_last");
            let (last_in, tlast_in) = var("last_in");
            let (f5_cell, tf5) = var("f5_cell");
            let (f5_stripped, tf5_stripped) = var("f5_stripped");
            let (zalt, tzalt) = var("zalt");
            for cell in [&src, &out, &maybe_last, &last_in, &f5_cell, &f5_stripped, &zalt]
            {
                s.track(cell);
            }
            s.watch(
                &env,
                &tsrc,
                Use::With {
                    fields: smallvec::smallvec![(literal!("k"), parsed(&env, "i64"))],
                    out: tout.clone(),
                },
            )
            .unwrap();
            s.watch(
                &env,
                &tout,
                Use::Field { field: literal!("f5"), out: tf5.clone(), write: false },
            )
            .unwrap();
            // 33 records with `f5: null` are joined in `out`, with a cell for `f5`
            // that is already decided (`null`).
            for i in 0..33 {
                let t = format_compact!("{{ {}, f5: null, k: i64 }}", untagged(i));
                s.constrain(&env, &parsed(&env, &t), &tsrc).unwrap();
            }
            let last = parsed(&env, "{ a: i64, b: i64, f5: string, k: i64 }");
            let join_f5 = s
                .with_shapes
                .values()
                .find_map(|w| w.joined.first().map(|(_, t)| open_cells(t)[2].clone()))
                .expect("33 records must be joined in out");
            // Pending strip on `out.f5` plus a pending held choice (`deriving = true`)
            // feeding a last record with `f5: string` into `src` via `[maybe_last, null]$`.
            s.hold_strip(tf5.clone(), tf5_stripped.clone(), None, Default::default());
            let maybe_last_opt = Type::Set(TypSlice::from_iter([
                tmaybe_last.clone(),
                parsed(&env, "null"),
            ]));
            s.hold_strip(maybe_last_opt, tlast_in.clone(), None, Default::default());
            s.constrain(&env, &tlast_in, &tsrc).unwrap();
            let union =
                Type::Set(TypSlice::from_iter([tmaybe_last.clone(), tzalt.clone()]));
            s.constrain(&env, &last, &union).unwrap();
            assert!(!s.held.is_empty());

            // Both `waiting_cells` and `pending_reaches` must propagate from `out`
            // into its collapsed join cell `join_f5` (and downstream `f5_cell`).
            let waiting = s.waiting_cells(&env, mark);
            assert!(waiting.has(&join_f5), "join_f5 must be held in waiting");
            let reaches = s.pending_reaches(&env, mark, None, true, None);
            assert!(
                reaches.get(&join_f5.cell_addr()).is_some_and(|fs| !fs.is_empty()),
                "pending_reaches must propagate from collapsed out to join_f5"
            );
            assert!(
                reaches.get(&f5_cell.cell_addr()).is_some_and(|fs| !fs.is_empty()),
                "pending_reaches must propagate from join_f5 to f5_cell"
            );

            s.deriving = true;
            s.fix_scope(&env, 0, None, true, mark).unwrap();
            let got = deep(&tout);
            let sample = parsed(&env, "{ a: i64, b: i64, f5: string, k: i64 }");
            assert!(
                got.contains(&env, &sample).unwrap(),
                "collapsed With join cells must wait for pending held choice, got {got}"
            );
            assert_eq!(deep(&tf5_stripped), parsed(&env, "string"));
        });
    }

    #[test]
    fn with_tagged_records_stay_apart_however_they_arrive() {
        crate::typ::bounds::scoped(|| {
            let (env, _) = typed(&[], "null");
            let mut s = Solving::default();
            let (src, tsrc) = var("src");
            let (out, tout) = var("out");
            s.track(&src);
            s.track(&out);
            s.watch(
                &env,
                &tsrc,
                Use::With {
                    fields: smallvec::smallvec![(literal!("n"), parsed(&env, "i64"))],
                    out: tout.clone(),
                },
            )
            .unwrap();
            let msg = parsed(
                &env,
                "[{ k: `A, v: i64, n: i64 }, { k: `B, v: string, n: i64 }, \
                  { k: `C, v: bool, n: i64 }, { k: `D, v: f64, n: i64 }, \
                  { k: `E, v: null, n: i64 }]",
            );
            s.constrain(&env, &msg, &tsrc).unwrap();
            // Feeding `out` back into `src` models `s <- t ~ {s with n: 1}`.
            s.constrain(&env, &tout, &tsrc).unwrap();
            s.constrain(&env, &tout, &msg).unwrap();
            s.finish(&env).unwrap();
            assert!(!joined(&s), "one decided union of 5 records");

            let mut s2 = Solving::default();
            let (src2, tsrc2) = var("src2");
            let (out2, tout2) = var("out2");
            s2.track(&src2);
            s2.track(&out2);
            s2.watch(
                &env,
                &tsrc2,
                Use::With {
                    fields: smallvec::smallvec![(literal!("n"), parsed(&env, "i64"))],
                    out: tout2.clone(),
                },
            )
            .unwrap();
            for i in 0..20 {
                let ty = format_compact!(
                    "[{{ k: `A{i}, v: i64, n: i64 }}, {{ k: `B{i}, v: string, n: i64 }}]"
                );
                s2.constrain(&env, &parsed(&env, &ty), &tsrc2).unwrap();
            }
            assert!(!joined(&s2), "20 unions of two records");
            assert_eq!(out2.cell_lower().len(), 40);
            s2.finish(&env).unwrap();
        });
    }

    /// An update of a record compares it with none that other updates read.
    #[test]
    fn updates_of_one_record_apart_compare_nothing() {
        crate::typ::bounds::scoped(|| {
            let (env, _) = typed(&[], "null");
            let mut s = Solving::default();
            let record = parsed(&env, "{ a: i64, b: [i64, null] }");
            IDENTITY_STEPS.with(|n| n.set(0));
            for i in 0..100 {
                let (out, tout) = var("out");
                s.track(&out);
                let t = parsed(&env, &format_compact!("`T{i}"));
                let fields = smallvec::smallvec![(literal!("a"), t)];
                s.watch(&env, &record, Use::With { fields, out: tout }).unwrap();
            }
            s.finish(&env).unwrap();
            let steps = IDENTITY_STEPS.with(|n| n.get());
            assert!(steps <= 1_000, "{steps} comparisons over 100 updates");
        });
    }

    /// Twelve functions, each updating what the one before returns or returning
    /// it as it is: a result's records are new ones to its reader, and are still
    /// counted as of one kind.
    #[test]
    fn updates_of_returned_records_stay_few() {
        crate::typ::bounds::scoped(|| {
            let (env, _) = typed(&[], "null");
            let fields: SmallVec<[CompactString; 12]> =
                (0..12).map(|i| format_compact!("f{i}: null")).collect();
            let start = parsed(&env, &format_compact!("{{ {} }}", fields.join(", ")));
            let mut returned: Vec<Type> = vec![start];
            for i in 0..12 {
                let mut s = Solving::default();
                let ((src, tsrc), (out, tout)) = (var("src"), var("out"));
                s.track(&src);
                s.track(&out);
                let name = ArcStr::from(format_compact!("f{i}").as_str());
                let fields = smallvec::smallvec![(name, parsed(&env, "i64"))];
                s.watch(&env, &tsrc, Use::With { fields, out: tout.clone() }).unwrap();
                for record in returned.iter() {
                    s.constrain(&env, record, &tsrc).unwrap();
                    s.constrain(&env, record, &tout).unwrap();
                }
                returned.clear();
                for record in out.cell_lower() {
                    let Type::Struct(fs) = &record else { panic!("{record}") };
                    let copy = TypSlice::from_iter(fs.iter().cloned());
                    returned.push(Type::Struct(copy));
                }
                assert!(returned.len() <= 34 * (i + 1), "{} after {i}", returned.len());
            }
        });
    }

    /// Twelve updates, each of the record before or that record itself: 2^12
    /// records would reach the end if none were joined.
    #[test]
    fn struct_with_many_field_updates_collapses_linearly() {
        const UPDATES: usize = 12;
        let steps = |start_first: bool, from: &str, to: &str| {
            crate::typ::bounds::scoped(|| {
                let (env, _) = typed(&[], "null");
                let mut s = Solving::default();
                let states: SmallVec<[Type; UPDATES + 1]> = (0..=UPDATES)
                    .map(|_| {
                        let (v, t) = var("s");
                        s.track(&v);
                        t
                    })
                    .collect();
                let fields: SmallVec<[CompactString; UPDATES]> =
                    (0..UPDATES).map(|i| format_compact!("f{i}: {from}")).collect();
                let start = parsed(&env, &format_compact!("{{ {} }}", fields.join(", ")));
                IDENTITY_STEPS.with(|n| n.set(0));
                if start_first {
                    s.constrain(&env, &start, &states[0]).unwrap();
                }
                for (i, pair) in states.windows(2).enumerate() {
                    let name = ArcStr::from(format_compact!("f{i}").as_str());
                    s.watch(
                        &env,
                        &pair[0],
                        Use::With {
                            fields: smallvec::smallvec![(name, parsed(&env, to))],
                            out: pair[1].clone(),
                        },
                    )
                    .unwrap();
                    s.constrain(&env, &pair[0], &pair[1]).unwrap();
                }
                if !start_first {
                    s.constrain(&env, &start, &states[0]).unwrap();
                }
                s.finish(&env).unwrap();
                IDENTITY_STEPS.with(|n| n.get())
            })
        };
        for (from, to, limit) in [("null", "i64", 200_000), ("`X", "`Y", 300_000)] {
            let (first, last) = (steps(true, from, to), steps(false, from, to));
            assert!(first <= limit, "{first} comparisons, {from} to {to}");
            assert!(last <= 1_000_000, "{last} comparisons, {from} to {to}");
        }
    }

    #[test]
    fn rev1228g_31_with_many_kinds_and_variants_scales_linearly() {
        crate::typ::bounds::scoped(|| {
            let (env, _) = typed(&[], "null");
            // 1. Joining a single kind removes its joined records from `held`.
            {
                let mut s = Solving::default();
                let (v_in, t_in) = var("in");
                let (v_out, t_out) = var("out");
                s.track(&v_in);
                s.track(&v_out);
                s.watch(
                    &env,
                    &t_in,
                    Use::With {
                        fields: smallvec::smallvec![(
                            ArcStr::from("x"),
                            parsed(&env, "i64")
                        )],
                        out: t_out.clone(),
                    },
                )
                .unwrap();
                for k in 0..=(WithShape::EXACT + 2) {
                    let t = |bit: usize| if (k >> bit) & 1 == 1 { "i64" } else { "null" };
                    let rec = parsed(
                        &env,
                        &format_compact!(
                            "{{ a: {}, b: {}, c: {}, d: {}, e: {}, f: {}, k: `K0, x: null }}",
                            t(0),
                            t(1),
                            t(2),
                            t(3),
                            t(4),
                            t(5),
                        ),
                    );
                    s.constrain(&env, &rec, &t_in).unwrap();
                }
                assert_eq!(s.with_shapes.len(), 1);
                let shape = s.with_shapes.values().next().unwrap();
                assert_eq!(
                    shape.held.len(),
                    0,
                    "joined kind's records must be removed from held"
                );
                assert_eq!(shape.joined.len(), 1);
            }

            // 2. 128 distinct tagged kinds passing through 6 conditional updates
            // (up to 64 variants per kind = 8,192 combinations without capping).
            let mut s = Solving::default();
            const KINDS: usize = 128;
            const UPDATES: usize = 6;
            let states: SmallVec<[(TVar, Type); UPDATES + 1]> =
                (0..=UPDATES).map(|_| var("s")).collect();
            for (v, _) in &states {
                s.track(v);
            }
            for (i, pair) in states.windows(2).enumerate() {
                let name = ArcStr::from(format_compact!("f{i}").as_str());
                s.watch(
                    &env,
                    &pair[0].1,
                    Use::With {
                        fields: smallvec::smallvec![(name, parsed(&env, "i64"))],
                        out: pair[1].1.clone(),
                    },
                )
                .unwrap();
                s.constrain(&env, &pair[0].1, &pair[1].1).unwrap();
            }
            IDENTITY_STEPS.with(|n| n.set(0));
            for k in 0..KINDS {
                let t = parsed(
                    &env,
                    &format_compact!(
                        "{{ f0: null, f1: null, f2: null, f3: null, f4: null, f5: null, k: `K{k} }}"
                    ),
                );
                s.constrain(&env, &t, &states[0].1).unwrap();
            }
            for shape in s.with_shapes.values() {
                assert!(
                    shape.held.len() <= KINDS * WithShape::EXACT,
                    "held must stay bounded by {}, got {}",
                    KINDS * WithShape::EXACT,
                    shape.held.len()
                );
                assert!(
                    shape.joined_all.is_none(),
                    "128 distinct kinds must not collapse across tags"
                );
            }
            let max_out_lower = KINDS + UPDATES * (KINDS * WithShape::EXACT + KINDS * 2);
            assert!(
                states[UPDATES].0.cell_lower().len() <= max_out_lower,
                "final out cell lower bounds must stay bounded by {max_out_lower}, got {}",
                states[UPDATES].0.cell_lower().len()
            );
            s.finish(&env).unwrap();
            let steps = IDENTITY_STEPS.with(|n| n.get());
            assert!(
                steps <= 30_000_000,
                "128 kinds * 6 conditional updates took {steps} identity comparisons"
            );
        });
    }
}
