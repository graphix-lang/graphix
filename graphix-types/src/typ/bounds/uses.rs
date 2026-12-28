use super::{
    Arg, CallRole, Kept, Polarity, Solving, StructFields, TypeSeen, Use, WithShape,
    WithShapeKey, WithShapeUndo, WriteOutcome, copied, deep, flowing,
    generalize::takes_nothing, inflow_cells, is_predicate, known, open, open_cells,
    quantified, reads_type, rep, shallow, union_of, use_count, use_outs,
};
use crate::{
    TypArc, TypSlice,
    env::Env,
    stack::ensure_sufficient,
    typ::{
        FnArgKind, FnArgType, FnType, Mutability, PinnedNodeSet, PrintFlag, TVar, Type,
        TypeDefId,
        setops::strictly_identical,
        tvar::{AtLevel, Level, printed_rigid_name},
    },
};
use ahash::AHashSet;
use anyhow::{Result, anyhow, bail};
use arcstr::ArcStr;
use compact_str::{CompactString, format_compact};
use netidx_value::Typ;
use poolshark::local::LPooled;
use smallvec::SmallVec;
use std::{ops::ControlFlow, sync::OnceLock};
use triomphe::Arc;

/// The shape of a strip's operand `t`, in the definition closing at `min`,
/// where what flows into it decides it and a strip can take it apart. Where an
/// instance gives a type to a cell (`given`) that reaches the operand, a
/// variable of a called function's signature stands for itself, and an
/// untyped parameter's own value is not known.
pub(super) fn shaped(
    env: &Env,
    t: &Type,
    raises: bool,
    given: &AHashSet<usize>,
    min: u32,
) -> Result<Option<Type>> {
    let t = shallow(t);
    let Some(root) = open(&t) else { return Ok(None) };
    let mut seen: LPooled<AHashSet<usize>> = LPooled::take();
    let mut cells: SmallVec<[(TVar, SmallVec<[TVar; 4]>); 4]> = SmallVec::new();
    let mut work: SmallVec<[TVar; 4]> = SmallVec::from_iter([root.clone()]);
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
        let mut inflow = SmallVec::new();
        inflow_cells(&v, false, false, &mut inflow);
        cells.push((v, inflow));
    }
    let mut varies: LPooled<AHashSet<usize>> = LPooled::take();
    varies.extend(given.iter().copied());
    loop {
        let before = varies.len();
        for (v, inflow) in cells.iter().rev() {
            if inflow.iter().any(|u| varies.contains(&u.cell_addr()) && !copied(u)) {
                varies.insert(v.cell_addr());
            }
        }
        if varies.len() == before {
            break;
        }
    }
    if varies.contains(&root.cell_addr()) {
        return Ok(None);
    }
    let mut parts: SmallVec<[Type; 4]> = SmallVec::new();
    let mut stands: SmallVec<[Type; 4]> = SmallVec::new();
    seen.clear();
    work.push(root.clone());
    while let Some(v) = work.pop() {
        if !seen.insert(v.cell_addr()) {
            continue;
        }
        if varies.contains(&v.cell_addr()) {
            stands.extend(v.cell_lower());
            parts.push(Type::TVar(v));
            continue;
        }
        parts.extend(v.cell_lower().into_iter().filter(|l| open(&shallow(l)).is_none()));
        inflow_cells(&v, false, false, &mut work);
    }
    if parts.is_empty() {
        return Ok(None);
    }
    let varies = parts.iter().any(|p| open(p).is_some());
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
    let known = if varies {
        let mut members: SmallVec<[Type; 4]> = SmallVec::new();
        members_of(env, &shape, &mut members)?;
        if holds_errors(&members) {
            !holds_errors(&stands)
        } else {
            members.iter().any(holds_null) && !stands.iter().any(holds_null)
        }
    } else {
        strippable(env, &shape, raises)?
    };
    Ok(known.then_some(shape))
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

fn holds_null(m: &Type) -> bool {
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
            let existing = flowing(v, &mut SmallVec::new());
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
            (Type::Struct(fs), Use::With { fields, out }) => {
                self.apply_with_batch(env, &[(a.clone(), fs.clone())], fields, out)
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

    /// Apply `Use::With` to one arrival `a`, peeling a decided union into a
    /// single batch so all records arriving together from one union count as
    /// one arrival rather than tripping `WITH_COLLAPSE_THRESHOLD` on their own.
    fn apply_with_arrival(
        &mut self,
        env: &Env,
        a: &Type,
        fields: &[(ArcStr, Type)],
        out: &Type,
    ) -> Result<bool> {
        let mut any = false;
        let mut structs: SmallVec<[(Type, StructFields); 4]> = SmallVec::new();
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
                Type::Struct(ref fs) => structs.push((cur.clone(), fs.clone())),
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
        if !structs.is_empty() {
            any |= self.apply_with_batch(env, &structs, fields, out)?;
        }
        Ok(any)
    }

    // CR claude for claude: [bug/high] (rev1227-24) is still open for two ordinary
    // updates, both accepted by b30e3195f. `{a with n: ..}` over a `let a = select ok {
    // true => {m with err: null}, false => {m with err: "x"} }` is refused when `m` is
    // a union of three records, and passes with five. `array::map(xs, |m| {m with n:
    // m.n + 1})` over an array of five record literals is refused, and passes with
    // four. A union of up to 4 records is given out one record at a time, each counts
    // as an arrival at the next update, and a fifth arrival collapses the union into
    // one joined record. Give a batch out as one set at every size, and collapse on the
    // number of distinct records held (say 32), not on arrivals. A unit test in uses.rs
    // pins that five arrivals collapse, and
    // `struct_with_many_field_updates_collapses_linearly` allows up to 16 members, so
    // neither sees this. probe:
    // design/review-2026-12-26/repro/rev1228-21-update-after-update-of-three.gx,
    // rev1228-21-update-over-five-literals.gx (rev1228-21)
    /// Apply a `Use::With` struct update to one arrival batch of structs.
    /// Distinct arrivals of one `(out, field-name-set)` propagate individually
    /// up to `WITH_COLLAPSE_THRESHOLD` (with all records arriving together
    /// from one decided union counting as one arrival), then collapse into one
    /// struct with a fresh join cell per field fed by all earlier and future
    /// structs.
    fn apply_with_batch(
        &mut self,
        env: &Env,
        batch: &[(Type, StructFields)],
        fields: &[(ArcStr, Type)],
        out: &Type,
    ) -> Result<bool> {
        const WITH_COLLAPSE_THRESHOLD: usize = 4;

        for (a, fs) in batch {
            if let Some((n, _)) =
                fields.iter().find(|(n, _)| !fs.iter().any(|(m, ..)| m == n))
            {
                bail!("{a} has no field {n}")
            }
        }
        let replaced = |n: &ArcStr| fields.iter().find(|(m, _)| m == n).map(|(_, t)| t);
        let updated_of = |fs: &StructFields| -> StructFields {
            TypSlice::from_iter(
                fs.iter()
                    .map(|(n, t, at)| (n.clone(), replaced(n).unwrap_or(t).clone(), *at)),
            )
        };
        let out_shallow = shallow(out);
        let Some(out_v) = open(&out_shallow).filter(|v| !v.level().is_generic()) else {
            for (_, fs) in batch {
                self.constrain(env, &Type::Struct(updated_of(fs)), out)?;
            }
            return Ok(true);
        };
        let same_struct = |prev: &StructFields, cur: &StructFields| {
            prev.len() == cur.len()
                && prev.iter().zip(cur.iter()).all(|((n0, t0, _), (n1, t1, _))| {
                    n0 == n1 && strictly_identical(t0, t1)
                })
        };
        let mut groups: SmallVec<[(WithShapeKey, SmallVec<[StructFields; 4]>); 2]> =
            SmallVec::new();
        for (_, fs) in batch {
            let key: WithShapeKey =
                (out_v.cell_addr(), fs.iter().map(|(n, ..)| n.clone()).collect());
            let upd = updated_of(fs);
            if let Some((_, list)) = groups.iter_mut().find(|(k, _)| k == &key) {
                if !list.iter().any(|prev| same_struct(prev, &upd)) {
                    list.push(upd);
                }
            } else {
                let mut list = SmallVec::new();
                list.push(upd);
                groups.push((key, list));
            }
        }
        for (key, group) in groups {
            if let Some(WithShape::Collapsed(cells)) = self.with_shapes.get(&key) {
                let targets: SmallVec<[TVar; 8]> = cells.clone();
                for upd in &group {
                    for ((_, t, _), cell) in upd.iter().zip(targets.iter()) {
                        self.constrain(env, t, &Type::TVar(cell.clone()))?;
                    }
                }
                continue;
            }
            let emit_as_set = group.len() > WITH_COLLAPSE_THRESHOLD;
            let emitted_set = emit_as_set.then(|| {
                Type::Set(TypSlice::from_iter(group.iter().cloned().map(Type::Struct)))
            });
            let lower = out_v.cell_lower();
            let already_emitted = match &emitted_set {
                Some(set) => lower.iter().any(|l| strictly_identical(l, set)),
                None => group.iter().all(|upd| {
                    lower.iter().any(
                        |l| matches!(l, Type::Struct(prev) if same_struct(prev, upd)),
                    )
                }),
            };
            if already_emitted {
                continue;
            }
            let summary: StructFields = if group.len() == 1 {
                group[0].clone()
            } else {
                let template = &group[0];
                TypSlice::from_iter((0..template.len()).map(|fi| {
                    let (ref n, _, at) = template[fi];
                    let mut col: SmallVec<[Type; 4]> = SmallVec::new();
                    for upd in &group {
                        let t = &upd[fi].1;
                        if !col.iter().any(|prev| strictly_identical(prev, t)) {
                            col.push(t.clone());
                        }
                    }
                    (n.clone(), union_of(col), at)
                }))
            };
            let should_collapse = match self.with_shapes.get(&key) {
                Some(WithShape::Exact(seen)) => seen.len() >= WITH_COLLAPSE_THRESHOLD,
                Some(WithShape::Collapsed(_)) => unreachable!(),
                None => false,
            };
            if !should_collapse {
                let record = self.attempts > 0;
                match self.with_shapes.get_mut(&key) {
                    Some(WithShape::Exact(seen)) => {
                        seen.push(summary);
                        if record {
                            self.with_shapes_undo.push(WithShapeUndo::PopExact(key));
                        }
                    }
                    Some(WithShape::Collapsed(_)) => unreachable!(),
                    None => {
                        let mut seen = SmallVec::new();
                        seen.push(summary);
                        self.with_shapes.insert(key.clone(), WithShape::Exact(seen));
                        if record {
                            self.with_shapes_undo.push(WithShapeUndo::Remove(key));
                        }
                    }
                }
                match emitted_set {
                    Some(set) => self.constrain(env, &set, out)?,
                    None => {
                        for upd in &group {
                            self.constrain(env, &Type::Struct(upd.clone()), out)?;
                        }
                    }
                }
                continue;
            }
            let out_level = out_v.level();
            let template = &group[0];
            let mut join_cells: SmallVec<[TVar; 8]> =
                SmallVec::with_capacity(template.len());
            let mut collapsed_fields: SmallVec<
                [(ArcStr, Type, crate::expr::WrittenAt); 8],
            > = SmallVec::with_capacity(template.len());
            {
                let _at = AtLevel::enter(out_level);
                for (n, _, at) in template.iter() {
                    let cell = TVar::default();
                    join_cells.push(cell.clone());
                    collapsed_fields.push((n.clone(), Type::TVar(cell), *at));
                }
            }
            for cell in join_cells.iter() {
                self.track(cell);
            }
            let prev_seen = match self
                .with_shapes
                .insert(key.clone(), WithShape::Collapsed(join_cells.clone()))
            {
                Some(WithShape::Exact(prev)) => prev,
                _ => unreachable!(),
            };
            if self.attempts > 0 {
                self.with_shapes_undo
                    .push(WithShapeUndo::RestoreExact(key, prev_seen.clone()));
            }
            for prev_fs in prev_seen.iter().chain(std::iter::once(&summary)) {
                for ((_, t, _), cell) in prev_fs.iter().zip(join_cells.iter()) {
                    self.constrain(env, t, &Type::TVar(cell.clone()))?;
                }
            }
            self.constrain(
                env,
                &Type::Struct(TypSlice::from_iter(collapsed_fields)),
                out,
            )?;
        }
        Ok(true)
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
            assert!(
                s.with_shapes.values().all(|v| matches!(v, WithShape::Exact(_))),
                "2 correlated variants must stay exact below threshold"
            );
        });
    }

    #[test]
    fn with_collapses_past_threshold_order_independently_and_rolls_back() {
        crate::typ::bounds::scoped(|| {
            let (env, _) = typed(&[], "null");
            let inputs = [
                "{ a: `A0, b: i64, c: i64 }",
                "{ a: `A1, b: string, c: i64 }",
                "{ a: `A2, b: bool, c: i64 }",
                "{ a: `A3, b: f64, c: i64 }",
                "{ a: `A4, b: bytes, c: i64 }",
                "{ a: `A5, b: null, c: i64 }",
            ];
            let run = |order: &[usize]| -> Type {
                let mut s = Solving::default();
                let (src, tsrc) = var("src");
                let (out, tout) = var("out");
                s.track(&src);
                s.track(&out);
                s.watch(
                    &env,
                    &tsrc,
                    Use::With {
                        fields: smallvec::smallvec![(
                            literal!("c"),
                            parsed(&env, "string")
                        )],
                        out: tout.clone(),
                    },
                )
                .unwrap();
                for &idx in &order[..4] {
                    s.constrain(&env, &parsed(&env, inputs[idx]), &tsrc).unwrap();
                }
                assert!(
                    s.with_shapes.values().all(|v| matches!(v, WithShape::Exact(_))),
                    "first 4 distinct structs stay Exact"
                );
                // Speculative probe collapsing on 5th struct and failing must roll back.
                let committed = s.attempting(|s| {
                    s.constrain(&env, &parsed(&env, inputs[order[4]]), &tsrc)?;
                    assert!(
                        s.with_shapes
                            .values()
                            .any(|v| matches!(v, WithShape::Collapsed(_)))
                    );
                    bail!("force rollback")
                });
                assert!(!committed);
                assert!(
                    s.with_shapes.values().all(|v| matches!(v, WithShape::Exact(_))),
                    "failed trying probe must roll back collapse to Exact"
                );
                // Real 5th and 6th arrivals collapse and feed earlier structs too.
                s.constrain(&env, &parsed(&env, inputs[order[4]]), &tsrc).unwrap();
                assert!(
                    s.with_shapes.values().any(|v| matches!(v, WithShape::Collapsed(_)))
                );
                let lowers_after_5 = out.cell_lower().len();
                s.constrain(&env, &parsed(&env, inputs[order[5]]), &tsrc).unwrap();
                assert_eq!(
                    out.cell_lower().len(),
                    lowers_after_5,
                    "post-collapse arrival must feed join cells, not add a new struct"
                );
                s.finish(&env).unwrap();
                deep(&tout)
            };
            let fwd = run(&[0, 1, 2, 3, 4, 5]);
            let rev = run(&[5, 4, 3, 2, 1, 0]);
            let expected = parsed(
                &env,
                "{ a: [`A0, `A1, `A2, `A3, `A4, `A5], b: [i64, string, bool, f64, bytes, null], c: string }",
            );
            assert!(expected.contains(&env, &fwd).unwrap());
            assert!(expected.contains(&env, &rev).unwrap());
            assert!(fwd.contains(&env, &rev).unwrap());
            assert!(rev.contains(&env, &fwd).unwrap());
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
            for ty in [
                "{ a: null, b: `B0 }",
                "{ a: null, b: `B1 }",
                "{ a: null, b: `B2 }",
                "{ a: null, b: `B3 }",
                "{ a: null, b: `B4 }",
            ] {
                s.constrain(&env, &parsed(&env, ty), &tsrc1).unwrap();
            }
            // Now `out` is collapsed on `[a, b]`; second `Use::With` updates `b` and keeps `a: string`.
            s.constrain(&env, &parsed(&env, "{ a: string, b: `B5 }"), &tsrc2).unwrap();
            s.finish(&env).unwrap();
            let got = deep(&tout);
            let sample = parsed(&env, "{ a: string, b: bytes }");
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
            let (maybe6, tmaybe6) = var("maybe6");
            let (s6, ts6) = var("s6");
            let (f5_cell, tf5) = var("f5_cell");
            let (f5_stripped, tf5_stripped) = var("f5_stripped");
            let (zalt, tzalt) = var("zalt");
            for cell in [&src, &out, &maybe6, &s6, &f5_cell, &f5_stripped, &zalt] {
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
            // 5 distinct structs with `f5: null` collapse `out` with a join cell
            // for `f5` that is already decided (`null`).
            for ty in [
                "{ a: `A0, f5: null, k: i64 }",
                "{ a: `A1, f5: null, k: i64 }",
                "{ a: `A2, f5: null, k: i64 }",
                "{ a: `A3, f5: null, k: i64 }",
                "{ a: `A4, f5: null, k: i64 }",
            ] {
                s.constrain(&env, &parsed(&env, ty), &tsrc).unwrap();
            }
            let join_f5 = s
                .with_shapes
                .values()
                .find_map(|v| match v {
                    WithShape::Collapsed(cs) => Some(cs[1].clone()),
                    WithShape::Exact(_) => None,
                })
                .expect("5 structs must collapse out");
            // Pending strip on `out.f5` plus a pending held choice (`deriving = true`)
            // feeding a 6th struct with `f5: string` into `src` via `[maybe6, null]$`.
            s.hold_strip(tf5.clone(), tf5_stripped.clone(), None, Default::default());
            let maybe6_opt =
                Type::Set(TypSlice::from_iter([tmaybe6.clone(), parsed(&env, "null")]));
            s.hold_strip(maybe6_opt, ts6.clone(), None, Default::default());
            s.constrain(&env, &ts6, &tsrc).unwrap();
            let sixth = parsed(&env, "{ a: `A5, f5: string, k: i64 }");
            let union = Type::Set(TypSlice::from_iter([tmaybe6.clone(), tzalt.clone()]));
            s.constrain(&env, &sixth, &union).unwrap();
            assert!(!s.held.is_empty());

            // Both `waiting_cells` and `pending_reaches` must propagate from `out`
            // into its collapsed join cell `join_f5` (and downstream `f5_cell`).
            let waiting = s.waiting_cells(&env, mark);
            assert!(waiting.has(&join_f5), "join_f5 must be held in waiting");
            let reaches = s.pending_reaches(&env, mark, None);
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
            let sample = parsed(&env, "{ a: `A5, f5: string, k: i64 }");
            assert!(
                got.contains(&env, &sample).unwrap(),
                "collapsed With join cells must wait for pending held choice, got {got}"
            );
            assert_eq!(deep(&tf5_stripped), parsed(&env, "string"));
        });
    }

    #[test]
    fn with_decided_union_of_five_stays_exact_and_five_distinct_unions_collapse() {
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
            assert!(
                s.with_shapes.values().all(|v| matches!(v, WithShape::Exact(_))),
                "one decided union of 5 records must stay Exact"
            );

            // Five distinct union arrivals still collapse at the 5th arrival.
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
            for ty in [
                "[{ k: `A0, v: i64, n: i64 }, { k: `B0, v: string, n: i64 }]",
                "[{ k: `A1, v: i64, n: i64 }, { k: `B1, v: string, n: i64 }]",
                "[{ k: `A2, v: i64, n: i64 }, { k: `B2, v: string, n: i64 }]",
                "[{ k: `A3, v: i64, n: i64 }, { k: `B3, v: string, n: i64 }]",
                "[{ k: `A4, v: i64, n: i64 }, { k: `B4, v: string, n: i64 }]",
            ] {
                s2.constrain(&env, &parsed(&env, ty), &tsrc2).unwrap();
            }
            assert!(
                s2.with_shapes.values().any(|v| matches!(v, WithShape::Collapsed(_))),
                "5 distinct union arrivals must collapse past threshold"
            );
            s2.finish(&env).unwrap();
        });
    }

    /// Twelve updates, each of the record before or that record itself: 2^12
    /// records would reach the end if none were joined.
    #[test]
    fn struct_with_many_field_updates_collapses_linearly() {
        const UPDATES: usize = 12;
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
                (0..UPDATES).map(|i| format_compact!("f{i}: null")).collect();
            let start = parsed(&env, &format_compact!("{{ {} }}", fields.join(", ")));
            IDENTITY_STEPS.with(|n| n.set(0));
            for (i, pair) in states.windows(2).enumerate() {
                let name = ArcStr::from(format_compact!("f{i}").as_str());
                s.watch(
                    &env,
                    &pair[0],
                    Use::With {
                        fields: smallvec::smallvec![(name, parsed(&env, "i64"))],
                        out: pair[1].clone(),
                    },
                )
                .unwrap();
                s.constrain(&env, &pair[0], &pair[1]).unwrap();
            }
            s.constrain(&env, &start, &states[0]).unwrap();
            s.finish(&env).unwrap();
            let steps = IDENTITY_STEPS.with(|n| n.get());
            assert!(steps <= 200_000, "{steps} comparisons over {UPDATES} updates");
        });
    }
}
