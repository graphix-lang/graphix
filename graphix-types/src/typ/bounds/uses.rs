use super::{
    Arg, CallRole, Kept, Polarity, Solving, TypeSeen, Use, WriteOutcome, deep, flowing,
    generalize::takes_nothing, is_predicate, known, open, open_cells, quantified, rep,
    shallow, union_of, use_outs, uses,
};
use crate::{
    Gc, GcSlice,
    env::Env,
    stack::ensure_sufficient,
    typ::{
        FnArgKind, FnArgType, FnType, Mutability, PrintFlag, TVar, Type, node_addr,
        setops::strictly_identical,
        tvar::{AtLevel, Level, ShortName},
    },
};
use ahash::AHashSet;
use anyhow::{Result, anyhow, bail};
use arcstr::ArcStr;
use compact_str::{CompactString, format_compact};
use netidx_value::Typ;
use poolshark::local::LPooled;
use smallvec::SmallVec;
use std::{
    ops::ControlFlow,
    sync::atomic::{AtomicBool, Ordering},
};
use triomphe::Arc;

/// The shape of a strip's operand `t` where it is an open cell whose
/// lower bounds decide it: their union, if a strip can take it apart.
pub(super) fn shaped(env: &Env, t: &Type, raises: bool) -> Result<Option<Type>> {
    let t = shallow(t);
    let Type::TVar(v) = &t else { return Ok(None) };
    let lower = v.cell_lower();
    if lower.is_empty() || lower.iter().any(|l| open(&shallow(l)).is_some()) {
        return Ok(None);
    }
    let shape = union_of(lower.iter().cloned());
    Ok(strippable(env, &shape, raises)?.then_some(shape))
}

/// The refusal of `op`, a `?` or a `$`, over an operand of the decided
/// type `t`, which holds nothing either takes off.
pub fn strips_nothing(op: char, t: &Type) -> anyhow::Error {
    anyhow!("cannot use the {op} operator on {t}, it has no error and no null")
}

/// What `?` and `$` leave of the decided type `t`: `t` less its errors,
/// or, where it holds none, less null, and one of the two it must hold.
/// With it, the payloads of the errors taken off, which a `?` raises
/// (`raises`) and so must know, and whether a `?` extends a visibly typed
/// `ErrChain` rather than wrapping a new one.
pub fn strip(
    env: &Env,
    t: &Type,
    raises: bool,
) -> Result<(Type, SmallVec<[Type; 2]>, bool)> {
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
) -> Result<(Type, SmallVec<[Type; 2]>, bool)> {
    let mut members: SmallVec<[Type; 4]> = SmallVec::new();
    members_of(env, t, &mut members)?;
    if raises && members.iter().any(|m| matches!(m, Type::Any)) {
        bail!(
            "the operand of ? has type {t}, so the error it raises is not known: cast \
             it to a type whose error is (a Result), or use $"
        )
    }
    let null = !holds_errors(&members);
    let has_null = |m: &Type| matches!(m, Type::Primitive(p) if p.contains(Typ::Null));
    let nulls = members.iter().any(has_null);
    let nullable = |m: &Type| matches!(m, Type::Bottom) || has_null(m);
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
        let raised = (ArcStr::from("NullError"), GcSlice::from_iter([text]));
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
    Ok((left, payloads, extends))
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
        let Type::TVar(tv) = m else { continue };
        if tv.binding().is_some() || !tv.may_hold_error(env)? {
            continue;
        }
        let name = format_compact!("{tv}");
        let declared = tv.is_rigid() || (!tv.generated() && tv.level().is_generic());
        crate::format_with_flags(PrintFlag::DerefTVars, || match declared {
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
    let open = |m: &Type| matches!(m, Type::TVar(v) if !v.is_rigid() && v.level() != Level::Generic);
    let ready = match &members[..] {
        [Type::TVar(_)] => false,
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

enum CtorCollapse {
    Empty,
    Open,
    One { whole: Type },
    Mixed,
}

fn collapse_constructor(env: &Env, t: &Type) -> Result<CtorCollapse> {
    fn collect(
        env: &Env,
        t: &Type,
        seen: &mut TypeSeen,
        out: &mut SmallVec<[Type; 4]>,
    ) -> Result<()> {
        ensure_sufficient(|| {
            let s = shallow(t);
            match &s {
                Type::Bottom => Ok(()),
                Type::Set(ms) => ms.iter().try_for_each(|m| collect(env, m, seen, out)),
                Type::App(c, x) => match Type::app_filled(c, x) {
                    Some(filled) => collect(env, &filled, seen, out),
                    None => Ok(out.push(s)),
                },
                named @ Type::Ref(r)
                    if r.params.is_empty() && !named.is_trait_ref(env) =>
                {
                    let body = shallow(&named.lookup_ref(env)?);
                    if !seen.insert(named.clone()) {
                        return Ok(());
                    }
                    match &body {
                        Type::Set(_) | Type::TVar(_) | Type::Ref(_) | Type::App(..) => {
                            collect(env, &body, seen, out)
                        }
                        _ => Ok(out.push(s)),
                    }
                }
                _ => Ok(out.push(s)),
            }
        })
    }
    let mut flat: SmallVec<[Type; 4]> = SmallVec::new();
    collect(env, t, &mut TypeSeen::new(), &mut flat)?;
    if flat.is_empty() {
        return Ok(CtorCollapse::Empty);
    }
    let mut seen_ctor: Option<Type> = None;
    let mut elems: SmallVec<[Type; 4]> = SmallVec::new();
    for m in flat.iter() {
        if open(m).is_some() {
            return Ok(CtorCollapse::Open);
        }
        let (ctor, elem) = match m {
            Type::App(c, x) => {
                let cs = shallow(c);
                if open(&cs).is_some() {
                    return Ok(CtorCollapse::Open);
                }
                (cs, (**x).clone())
            }
            _ if m.holes() > 0 => (m.clone(), Type::Hole),
            _ => match Type::app_split(m, env)? {
                Some(pair) => pair,
                None => return Ok(CtorCollapse::Mixed),
            },
        };
        match &seen_ctor {
            None => seen_ctor = Some(ctor),
            Some(prev) => {
                let same = strictly_identical(prev, &ctor)
                    || (!prev.has_free()
                        && !ctor.has_free()
                        && prev.decided_holds(env, &ctor)?
                        && ctor.decided_holds(env, prev)?);
                if !same {
                    if prev.has_free() || ctor.has_free() {
                        return Ok(CtorCollapse::Open);
                    }
                    return Ok(CtorCollapse::Mixed);
                }
            }
        }
        elems.push(elem);
    }
    let Some(ctor) = seen_ctor else { return Ok(CtorCollapse::Empty) };
    let elem = match &mut elems[..] {
        [] => Type::Bottom,
        [one] => std::mem::take(one),
        many => union_of(many.iter().cloned()),
    };
    let whole = match &ctor {
        Type::TVar(_) => Type::App(Gc::new(ctor), Gc::new(elem)),
        _ if matches!(elem, Type::Hole) => ctor,
        _ => match ctor.fill_hole(&elem) {
            Some(w) => w,
            None => return Ok(CtorCollapse::Mixed),
        },
    };
    Ok(CtorCollapse::One { whole })
}

fn same_use(a: &Use, b: &Use) -> bool {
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

impl Solving {
    /// Hold a `?` or `$` whose operand is not decided yet: `out` takes
    /// what it leaves of the operand once that is, `raised` the payloads of
    /// the errors a `?` takes off, and `extends` records whether a `?`
    /// flattened a visibly typed `ErrChain`.
    pub fn hold_strip(
        &mut self,
        operand: Type,
        out: Type,
        raised: Option<Type>,
        extends: Option<Arc<AtomicBool>>,
    ) {
        self.track_open_non_generic(&operand);
        self.track_open_non_generic(&out);
        if let Some(r) = &raised {
            self.track_open_non_generic(r);
        }
        self.strips.push((operand, out, raised, extends, self.site()))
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
        extends: &Option<Arc<AtomicBool>>,
        min: u32,
    ) -> Result<()> {
        let (left, payloads, ext) = strip(env, shape, raised.is_some())?;
        if let Some(slot) = extends {
            slot.store(ext, Ordering::Relaxed);
        }
        self.constrain(env, &left, out)?;
        for to in raised.iter() {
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
            Gc::new(Type::TVar(ctor_cell.clone())),
            Gc::new(Type::TVar(elem_cell.clone())),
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
            let existing = flowing(v, &mut SmallVec::new());
            let v = v.clone();
            for p in use_outs(&u).iter() {
                self.sent(p, &v)
            }
            let site = self.site();
            u.each(&mut |ut| self.track_open_non_generic(ut));
            let idx = uses(&v).len();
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
                    met |= uses(&v).get(idx).is_some_and(|(_, m, _)| *m);
                }
                WriteOutcome::Kept if met => {
                    if let Some((_, Kept::Use(_, m, _))) = self.kept.get_mut(kept_idx) {
                        *m = true;
                    }
                }
                WriteOutcome::Kept | WriteOutcome::Skipped => (),
            }
            Ok(met)
        })();
        self.watching.pop();
        res
    }

    /// Register a use of whatever `t` turns out to be.
    pub fn watch(&mut self, env: &Env, t: &Type, u: Use) -> Result<()> {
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
            if let Type::TVar(v) = &a {
                if v.is_open() && !quantified(v) {
                    self.watch_method_open(env, &a, u.clone())?;
                    return Ok(false);
                }
                if v.is_rigid() {
                    if let Type::App(_, elem) = &shallow(&args[*at].1) {
                        let recv = Type::App(Gc::new(a.clone()), elem.clone());
                        if self.apply_method_typing(
                            env, &recv, typings, *receiver, *at, args, out, throws,
                            *level,
                        )? {
                            return Ok(true);
                        }
                    }
                    let mut any = false;
                    for b in v.cell_above() {
                        if !is_predicate(env, &b) {
                            any |= self.apply(env, u, &b)?;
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
                return Ok(false);
            }
            return match collapse_constructor(env, &a)? {
                CtorCollapse::Empty => Ok(false),
                CtorCollapse::Open => {
                    self.watch_method_open(env, &a, u.clone())?;
                    Ok(false)
                }
                CtorCollapse::Mixed => bail!(
                    "{a} has no implementation of {name}: a constructor trait requires \
                     one type constructor"
                ),
                CtorCollapse::One { whole } => {
                    if !strictly_identical(&a, &whole) {
                        self.constrain(env, &a, &whole)?;
                    }
                    if self.apply_method_typing(
                        env, &whole, typings, *receiver, *at, args, out, throws, *level,
                    )? {
                        Ok(true)
                    } else {
                        bail!("{whole} has no implementation of {name}")
                    }
                }
            };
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
                Type::TVar(v),
                Use::Field { write: true, .. } | Use::Index { write: true, .. },
            ) if v.is_rigid() => {
                let name = v.declared_name().unwrap_or_else(|| v.name.clone());
                bail!(
                    "cannot take a mutable reference to a part of '{}: its upper bound \
                     is covariant and a caller may pass a narrower subtype",
                    ShortName(&name)
                )
            }
            (Type::TVar(v), _) if v.is_rigid() => {
                let mut any = false;
                for b in v.cell_above() {
                    if !is_predicate(env, &b) {
                        any |= self.apply(env, u, &b)?
                    }
                }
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
            (Type::TVar(v), _) if v.is_open() && !quantified(v) => {
                self.watch_inner(env, v, u.clone())
            }
            (Type::TVar(_), _) => Ok(false),
            (Type::Struct(fs), Use::Field { field, out, write }) => {
                match fs.iter().find(|(n, ..)| n == field) {
                    Some((_, t, _)) => self.part(env, t, out, *write).map(|()| true),
                    None => bail!("{a} has no field {field}"),
                }
            }
            (Type::Struct(fs), Use::With { fields, out }) => {
                if let Some((n, _)) =
                    fields.iter().find(|(n, _)| !fs.iter().any(|(m, ..)| m == n))
                {
                    bail!("{a} has no field {n}")
                }
                let new =
                    |n: &ArcStr| fields.iter().find(|(m, _)| m == n).map(|(_, t)| t);
                let fs = fs
                    .iter()
                    .map(|(n, t, at)| (n.clone(), new(n).unwrap_or(t).clone(), *at));
                let updated = Type::Struct(GcSlice::from_iter(fs));
                self.constrain(env, &updated, out).map(|()| true)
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
            let mut seen_nodes: LPooled<AHashSet<usize>> = LPooled::take();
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
                        if node_addr(other).is_some_and(|a| !seen_nodes.insert(a)) {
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
            let e = crate::typ::contains::TypeMismatch::noting_settled(env, &a.typ, e);
            e.context(format!(
                "the default of #{name} is passed here, where the call leaves #{name} out"
            ))
        })
    }
}
