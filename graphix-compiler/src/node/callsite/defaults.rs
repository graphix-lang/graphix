use super::ArgKey;
use crate::{
    CFlag, CompileCtx, GcSlice, Node, Refs, Scope,
    env::{Env, KeptView, Lexical},
    expr::{At, Expr, ExprId, Told},
    node::{
        compiler::compile,
        error::RaiseProbe,
        lambda::{DefOrigin, InstanceTypes, LambdaDef},
    },
    stack::ensure_sufficient,
    typ::{
        FnArgType, FnType, TVar, Type, bounds,
        tvar::{
            AtLevel, BoundAt, Judgment, Level, RigidGate, StandingEnds, current_level,
        },
    },
    wrap,
};
use ahash::{AHashMap, AHashSet};
use anyhow::{Result, anyhow, bail};
use arcstr::ArcStr;
use compact_str::{CompactString, format_compact};
use enumflags2::BitFlags;
use nohash::IntMap;
use poolshark::local::LPooled;
use smallvec::SmallVec;
use std::{collections::hash_map::Entry, fmt::Write as _};

/// Where a site judges a default. At the check, the default compiles in
/// its definition's environment, where a variable of an enclosing
/// definition whose check has closed is that definition's scheme, of which
/// the callee is one instance: the judgment takes a copy of it rather than
/// deciding it. At the bind, the environment is the instance's, and the
/// default takes its types from its definition's check
/// ([`InstanceTypes::of_default`]), as an instance's body does.
#[derive(Clone, Copy)]
pub(super) enum Judge {
    /// The functions the default holds have their own defaults judged at
    /// the label ([`check_hidden_defaults`]), whose cells they narrow so.
    Check(Narrowing),
    Bind,
}

/// How an omitted default meets its formal at a call: given the formal
/// and the default's type, it checks the default as the call's widening
/// checks a written argument; the note names the bindings to annotate
/// where the default is undecided ([`undecided_binds`]).
pub(super) type Join<'a> =
    dyn FnMut(&Env, &ArcStr, &Type, &Type, Option<CompactString>) -> Result<()> + 'a;

/// A labeled default of `f` compiled in `f`'s environment, where its
/// names are, and judged in the site's, where the site's types are:
/// against the site's view of the label, which the default narrows and
/// the instance runs with; where the site hides the label, against `f`'s
/// own parameter, and then against the label of `value`, the function as
/// the site holds it, which it narrows.
#[derive(Clone, Copy)]
pub(super) enum KeptImpls<'a> {
    /// Static/check path: propagate `ctx.env`'s currently visible kept impls.
    Current,
    /// Dynamic-bind path: propagate the call site's saved `KeptView`.
    Saved(Option<&'a KeptView>),
}

impl KeptImpls<'_> {
    pub(super) fn apply(self, ctx: &CompileCtx, env: &mut Lexical) {
        match self {
            KeptImpls::Current => ctx.env.name_kept_impls(env),
            KeptImpls::Saved(Some(kept)) => kept.name_in(env),
            KeptImpls::Saved(None) => (),
        }
    }
}

#[allow(clippy::too_many_arguments)]
pub(super) fn checked_default(
    ctx: &mut CompileCtx,
    flags: BitFlags<CFlag>,
    scope: &Scope,
    top_id: ExprId,
    f: &LambdaDef,
    name: &ArcStr,
    expr: &Expr,
    site: Option<&FnType>,
    value: Option<&FnType>,
    kept: KeptImpls<'_>,
    judge: Judge,
    join: Option<&mut Join<'_>>,
) -> Result<Node> {
    let pass = CFlag::CheckOnly
        | CFlag::FusionDisabled
        | CFlag::ExpandSeq
        | CFlag::WarningsAreErrors;
    let lex_ctx = CFlag::SeqStep | CFlag::InArm | CFlag::RunEvent | CFlag::Dispatch;
    let mut default_flags = match &f.origin {
        DefOrigin::Source { flags: def_flags, .. } => {
            (*def_flags & !(pass | lex_ctx)) | (flags & pass)
        }
        DefOrigin::Runtime(_) => flags & !(lex_ctx | CFlag::ReplaceImports),
    };
    default_flags.remove(CFlag::WarnUnhandled);
    let restored = f.restore_captures(&mut ctx.env);
    let mut env = f.env.called_in(&scope.load);
    kept.apply(ctx, &mut env);
    let local_scope = Scope {
        dynamic: scope.dynamic.clone(),
        lexical: f.scope.lexical.clone(),
        load: env.load.clone(),
    };
    let checking = matches!(judge, Judge::Check(_));
    if checking {
        ctx.default_check_depth += 1;
    }
    let compiled = ctx.with_restored(env, |ctx| {
        let types = match judge {
            Judge::Bind => Some(InstanceTypes::of_default(ctx, f, name, expr.id, site)?),
            Judge::Check(_) => None,
        };
        // a check outside the definition reads its scheme, whose cells it
        // may not decide: it compiles among generic cells, and the copy
        // below is what it judges
        let _level = (matches!(judge, Judge::Check(_)) && !ctx.rec_defs.contains(&f.id))
            .then(|| AtLevel::enter(Level::GENERIC));
        let mut node = f.in_signature(ctx, types.clone(), |ctx| {
            compile(ctx, default_flags, expr.clone(), &local_scope, top_id)
        })?;
        crate::node::bind::name_value(&mut node, true);
        let res = match types {
            Some(mut types) => node.typecheck0_instance(ctx, &mut types),
            None => node.typecheck0(ctx),
        };
        Ok::<_, anyhow::Error>((node, res))
    });
    if checking {
        ctx.default_check_depth -= 1;
    }
    if let Some(restored) = restored {
        restored.forget(&mut ctx.env)
    }
    let (node, res) = compiled?;
    let label = |ft: &FnType| -> Option<Type> {
        ft.args.iter().find(|a| a.label() == Some(name)).map(|a| a.typ.clone())
    };
    let copy = match judge {
        Judge::Check(_) if node.typ().has_unbound() => {
            Some(bounds::instantiate(node.typ(), current_level()))
        }
        Judge::Check(_) | Judge::Bind => None,
    };
    let typ = copy.as_ref().unwrap_or(node.typ());
    let hidden = |ctx: &mut CompileCtx, t: &Type| match judge {
        Judge::Check(narrowing) => {
            check_hidden_defaults(ctx, flags, scope, top_id, t, typ, narrowing)
        }
        Judge::Bind => Ok(()),
    };
    // the check judged the default where the site was checked, and the
    // instance's types are its scheme's: nothing is left to relate
    let judged = matches!(judge, Judge::Bind);
    let res = res.and_then(|()| match site.and_then(|s| label(s)) {
        // what is left is to see that the instance was given what the
        // site was checked with, both decided by now
        Some(t) if judged => {
            let (rt, rtyp) =
                (t.resolve_tvars().normalize(), typ.resolve_tvars().normalize());
            let decided = !rt.has_unbound() && !rtyp.has_unbound();
            let fits = || {
                bounds::fits(&ctx.env, &rtyp, &rt, Level::TOP, false).is_ok() || {
                    let dem = typ.resolve_tvars_demanded_bottom().normalize();
                    dem != rtyp
                        && bounds::fits(&ctx.env, &dem, &rt, Level::TOP, false).is_ok()
                }
            };
            match decided && !rt.contains(&ctx.env, &rtyp)? && !fits() {
                true => bail!(
                    "type mismatch {rt} does not contain {rtyp}: the default of #{name} \
                     is passed where the call leaves #{name} out"
                ),
                false => Ok(()),
            }
        }
        None if judged => Ok(()),
        Some(t) => {
            match join {
                Some(join) => {
                    let undecided = typ
                        .has_free_in_data()
                        .then(|| undecided_binds(ctx, &node, "at this call"))
                        .flatten();
                    join(&ctx.env, name, &t, typ, undecided)
                }
                None => t.check_contains(&ctx.env, typ),
            }?;
            hidden(ctx, &t)
        }
        // the default is held as a written argument is, in the signature
        // the call sees it in
        None => {
            let mut gates: LPooled<Vec<RigidGate>> = LPooled::take();
            let inst = callee_instance(ctx, f, name, site, &mut gates);
            let own = label(&inst);
            let held = value.and_then(|sig| label(sig));
            let already_judged = |ctx: &CompileCtx, t: &Type| {
                ctx.env.kept_impls.len() == 0
                    && ctx.judged_hidden_defaults.get(&(f.id, name.clone())).is_some_and(
                        |(prev, load)| {
                            load.same_snapshot(&scope.load)
                                && ((!prev.has_unbound()
                                    && !t.has_unbound()
                                    && prev == t)
                                    || (t
                                        .first_open(&|tv| !bounds::untouched_cell(tv))
                                        .is_none()
                                        && prev.one_constraint(&ctx.env, t)))
                        },
                    )
            };
            if let Some(t) = &own {
                t.check_contains(&ctx.env, typ)?;
                if !already_judged(ctx, t) {
                    hidden(ctx, t)?;
                }
            }
            match &held {
                None => Ok(()),
                Some(t) => {
                    t.check_contains(&ctx.env, typ)?;
                    // a label that is one constraint in both signatures
                    // reads the same to the walk above, which judged it
                    match &own {
                        Some(own) if !own.has_unbound() && own == t => Ok(()),
                        Some(own) if own.one_constraint(&ctx.env, t) => Ok(()),
                        Some(_) | None if already_judged(ctx, t) => Ok(()),
                        Some(_) | None => hidden(ctx, t),
                    }
                }
            }
        }
    });
    match wrap!(node, res) {
        Ok(()) => Ok(node),
        Err(e) => {
            ctx.discard(node);
            Err(e)
        }
    }
}

/// The labeled defaults of the lambdas `value` may hold that `formal`
/// hides or makes optional, each judged at `formal`'s view.
fn judge_hidden_defaults(
    ctx: &mut CompileCtx,
    flags: BitFlags<CFlag>,
    scope: &Scope,
    top_id: ExprId,
    formal: &FnType,
    value: &FnType,
    narrowing: Narrowing,
) -> Result<()> {
    let def = value.lambda_ids.own().and_then(|id| ctx.lambda_defs.get(&id).cloned());
    let mut bound =
        |env: &Env,
         _: &ArcStr,
         label: &Type,
         default: &Type,
         _: Option<CompactString>| { label.check_contains(env, default) };
    for def in def.iter() {
        let Some(f) = def.downcast_ref::<LambdaDef>() else { continue };
        for (a, spec) in f.typ.args.iter().zip(f.argspec.iter()) {
            let (Some(name), Some(expr)) = (a.label(), spec.kind.default()) else {
                continue;
            };
            let required = formal.args.iter().find(|fa| fa.label() == Some(name));
            if required.is_some_and(|fa| !fa.kind.has_default()) {
                continue;
            }
            // a default whose value holds its own function reaches itself:
            // the judgment in progress is the one it gets
            if !ctx.enter_default(f.id, name) {
                continue;
            }
            let (probe, covered) = RaiseProbe::open(ctx, scope);
            let node = checked_default(
                ctx,
                flags,
                &covered,
                top_id,
                f,
                name,
                expr,
                Some(formal),
                Some(value),
                KeptImpls::Current,
                Judge::Check(match narrowing {
                    Narrowing::Constructed => Narrowing::Constructed,
                    Narrowing::Site | Narrowing::Written | Narrowing::Copy => {
                        Narrowing::Site
                    }
                }),
                match narrowing {
                    Narrowing::Constructed => Some(&mut bound),
                    Narrowing::Site | Narrowing::Written | Narrowing::Copy => None,
                },
            );
            ctx.leave_default(f.id, name);
            let raised = probe.raised(ctx);
            probe.close(ctx);
            let node = node?;
            ctx.discard(node);
            if raised != Type::Bottom {
                formal
                    .throws
                    .check_contains(&ctx.env, &raised)
                    .map_err(|_| {
                        anyhow!(
                            "this default raises {raised}, which the function type it is \
                             called through does not declare: write `throws {raised}` in it",
                            raised = raised.resolve_tvars()
                        )
                    })
                .at(expr)?;
            }
        }
    }
    Ok(())
}

/// Whose cells a hidden default's judgment may narrow.
#[derive(Clone, Copy, PartialEq, Eq)]
pub(crate) enum Narrowing {
    /// A call's formals: the site's own instantiation, which a default
    /// narrows.
    Site,
    /// An abstract constructor's representation: the construction's own
    /// parameters, which a default bounds from below, so the declaration
    /// that takes the value may still widen them.
    Constructed,
    /// The type of a binding something writes (its annotation, a `<-`
    /// target, a reference's referent): one type for every reader,
    /// which a default narrows.
    Written,
    /// A declaration nothing writes (an annotation, a return type) or a
    /// generic binding's copy. A function of it that names the value's
    /// definitions is judged on a copy, which binds nothing of the
    /// declaration: a call through it judges them again. One that names
    /// none (a typedef's body writes it) is judged as it stands, since
    /// no call will.
    Copy,
}

impl Narrowing {
    /// What a default refused as the declaration stands is told, where
    /// the declaration's function holds an open cell.
    fn note(self) -> Option<&'static str> {
        match self {
            Narrowing::Site | Narrowing::Constructed => None,
            Narrowing::Written => Some(
                "a binding something writes holds one function type for every \
                 reader, so this default must fit its type as it is written: write \
                 the default's type in the binding's type",
            ),
            Narrowing::Copy => Some(
                "a function read through a typedef's function type is not known \
                 where it is called, so this default must fit the declared type as \
                 it is written: write the default's type in the declared type",
            ),
        }
    }
}

/// What a hidden-default walk carries.
struct HiddenWalk {
    narrowing: Narrowing,
    /// The pairs of shared nodes walked already, each held for the walk
    /// so an address stays its node's.
    visited: LPooled<AHashMap<(usize, usize), (Type, Type)>>,
    /// The value-side typedef applications already expanded against a
    /// declared type, keyed by the value typedef's definition key.
    visited_refs:
        LPooled<IntMap<crate::typ::TypeDefId, SmallVec<[(Type, GcSlice<Type>); 1]>>>,
    /// The copies [`Narrowing::Copy`] made of a declaration's cells, by
    /// the cell's address.
    copies: LPooled<AHashMap<usize, TVar>>,
    ends: StandingEnds,
}

/// [`judge_hidden_defaults`] wherever `declared` and `value` both give a
/// function at one place: a struct field, a tuple, variant, array, list,
/// map or reference part, what a function returns, through typedefs, and
/// in a union each member the value fits.
/// What a call's formal, a `let`'s annotation, a `<-` target, a declared
/// return type and an abstract constructor's representation hold.
pub(crate) fn check_hidden_defaults(
    ctx: &mut CompileCtx,
    flags: BitFlags<CFlag>,
    scope: &Scope,
    top_id: ExprId,
    declared: &Type,
    value: &Type,
    narrowing: Narrowing,
) -> Result<()> {
    check_hidden_defaults_untouched(ctx, flags, scope, top_id, declared, value, narrowing)
        .map(|_| ())
}

/// [`check_hidden_defaults`], returning whether every open cell of `declared`
/// (including any copies made under [`Narrowing::Copy`]) remained untouched.
pub(crate) fn check_hidden_defaults_untouched(
    ctx: &mut CompileCtx,
    flags: BitFlags<CFlag>,
    scope: &Scope,
    top_id: ExprId,
    declared: &Type,
    value: &Type,
    narrowing: Narrowing,
) -> Result<bool> {
    if !may_hold_fn(declared, &mut LPooled::take())
        || !holds_defaulted(ctx, value, &mut LPooled::take())
    {
        return Ok(declared.first_open(&|tv| !bounds::untouched_cell(tv)).is_none());
    }
    let walk = &mut HiddenWalk {
        narrowing,
        visited: LPooled::take(),
        visited_refs: LPooled::take(),
        copies: LPooled::take(),
        ends: StandingEnds::default(),
    };
    hidden_defaults_at(ctx, flags, scope, top_id, declared, value, walk)?;
    Ok(walk.copies.values().all(bounds::untouched_cell)
        && declared.first_open(&|tv| !bounds::untouched_cell(tv)).is_none())
}

/// Whether a reader of `formal` finds every definition `value` may be:
/// what holding `value` linked onto a function the declaration keeps.
fn names_definitions(formal: &FnType, value: &FnType) -> bool {
    value.lambda_ids.own().is_none_or(|id| formal.lambda_ids.own() == Some(id))
}

/// Whether a function may stand somewhere in `t`, through bindings; a
/// typedef may expand to one. Each shared node is asked once (`seen`).
pub(crate) fn may_hold_fn(t: &Type, seen: &mut AHashSet<usize>) -> bool {
    ensure_sufficient(|| match t {
        _ if t.shared_identity().is_some_and(|n| !seen.insert(n)) => false,
        Type::Fn(_) | Type::Ref(_) => true,
        Type::TVar(tv) => tv
            .ground_holds(Judgment::MayHoldFn, |b| (may_hold_fn(b, seen), true))
            .unwrap_or_else(|| tv.binding().is_some_and(|b| may_hold_fn(&b, seen))),
        t => {
            let mut any = false;
            t.for_each_child(&mut |c| any = any || may_hold_fn(c, seen));
            any
        }
    })
}

/// Whether a function whose definition has a labeled default stands in
/// `t` as a part or as what a function of it returns, through bindings:
/// what [`hidden_defaults_at`] can judge. Each shared node is asked once
/// (`seen`).
fn holds_defaulted(ctx: &CompileCtx, t: &Type, seen: &mut AHashSet<usize>) -> bool {
    ensure_sufficient(|| match t {
        _ if t.shared_identity().is_some_and(|n| !seen.insert(n)) => false,
        Type::Fn(ft) => {
            let defaulted = ft.lambda_ids.own().iter().any(|id| {
                ctx.lambda_defs
                    .get(id)
                    .and_then(|v| v.downcast_ref::<LambdaDef>())
                    .is_some_and(|f| f.argspec.iter().any(|a| a.kind.default().is_some()))
            });
            defaulted || holds_defaulted(ctx, &ft.rtype, seen)
        }
        Type::TVar(tv) => tv.binding().is_some_and(|b| holds_defaulted(ctx, &b, seen)),
        // a typedef's body is a written type, whose functions were judged
        // where they entered it: only its parameters hold the value's own
        t => {
            let mut any = false;
            t.for_each_child(&mut |c| any = any || holds_defaulted(ctx, c, seen));
            any
        }
    })
}

/// The named types expanded on one unfolding chain, keyed by definition
/// key with the parameter lists already seen.
pub(super) type Expanded = IntMap<crate::typ::TypeDefId, SmallVec<[GcSlice<Type>; 1]>>;

pub(super) fn same_type_strict(a: &Type, b: &Type, ends: &mut StandingEnds) -> bool {
    a.walks_as_one_of(std::slice::from_ref(b), ends)
}

fn same_params_strict(a: &[Type], b: &[Type], ends: &mut StandingEnds) -> bool {
    a.len() == b.len()
        && a.iter().zip(b.iter()).all(|(p0, p1)| same_type_strict(p0, p1, ends))
}

pub(super) fn first_expansion(
    seen: &mut Expanded,
    def: crate::typ::TypeDefId,
    params: &GcSlice<Type>,
    ends: &mut StandingEnds,
) -> bool {
    let applied = seen.entry(def).or_default();
    if applied.iter().any(|ps| same_params_strict(ps, params, ends)) {
        return false;
    }
    applied.push(params.clone());
    true
}

/// Walk `declared` and `value` in lockstep, judging hidden defaults where
/// both give a function; a type that shares a part is walked once per part
/// ([`HiddenWalk::visited`]), and a recursive value typedef once per
/// declared type ([`HiddenWalk::visited_refs`]).
#[allow(clippy::too_many_arguments)]
fn hidden_defaults_at(
    ctx: &mut CompileCtx,
    flags: BitFlags<CFlag>,
    scope: &Scope,
    top_id: ExprId,
    declared: &Type,
    value: &Type,
    walk: &mut HiddenWalk,
) -> Result<()> {
    let Some(v) = value.deref_cloned() else { return Ok(()) };
    if let Type::Ref(tr) = &v {
        if !holds_defaulted(ctx, &v, &mut LPooled::take()) {
            return Ok(());
        }
        let Some((def, next)) = v.lookup_ref_probe(&ctx.env) else { return Ok(()) };
        let Some(d) = declared.deref_cloned() else { return Ok(()) };
        let seen = walk.visited_refs.entry(def).or_default();
        if seen.iter().any(|(sd, sp)| {
            same_type_strict(sd, &d, &mut walk.ends)
                && same_params_strict(sp, &tr.params, &mut walk.ends)
        }) {
            return Ok(());
        }
        seen.push((d, tr.params.clone()));
        return ensure_sufficient(|| {
            hidden_defaults_at(ctx, flags, scope, top_id, declared, &next, walk)
        });
    }
    let Some(d) = opened(&ctx.env, declared, &mut LPooled::take(), &mut walk.ends) else {
        return Ok(());
    };
    if let (Some(a), Some(b)) = (d.shared_identity(), v.shared_identity()) {
        match walk.visited.entry((a, b)) {
            Entry::Occupied(_) => return Ok(()),
            Entry::Vacant(e) => e.insert((d.clone(), v.clone())),
        };
    }
    let at = |ctx: &mut CompileCtx, walk: &mut HiddenWalk, d: &Type, v: &Type| {
        hidden_defaults_at(ctx, flags, scope, top_id, d, v, walk)
    };
    ensure_sufficient(|| match (&d, &v) {
        (Type::Fn(formal), Type::Fn(fv)) => {
            let judge = |ctx: &mut CompileCtx, formal: &FnType| {
                judge_hidden_defaults(
                    ctx,
                    flags,
                    scope,
                    top_id,
                    formal,
                    fv,
                    walk.narrowing,
                )
            };
            match walk.narrowing {
                Narrowing::Copy if names_definitions(formal, fv) => {
                    judge(ctx, &formal.reset_tvars_with(&mut walk.copies))
                }
                narrowing => match narrowing.note() {
                    Some(note) if formal.has_unbound() => {
                        judge(ctx, formal).map_err(|e| Told::over(e, note))
                    }
                    Some(_) | None => judge(ctx, formal),
                },
            }?;
            at(ctx, walk, &formal.rtype, &fv.rtype)
        }
        (Type::Set(_), _) | (_, Type::Set(_)) => {
            let mut formals: LPooled<Vec<Type>> = LPooled::take();
            let mut seen: LPooled<Expanded> = LPooled::take();
            union_members(&d, &mut formals, &mut |m| {
                opened(&ctx.env, m, &mut seen, &mut walk.ends)
            });
            let mut values: LPooled<Vec<Type>> = LPooled::take();
            union_members(&v, &mut values, &mut |m| m.deref_cloned());
            values.iter().try_for_each(|v| {
                if let Type::Ref(_) = v {
                    return at(ctx, walk, &d, v);
                }
                let holders: LPooled<Vec<&Type>> =
                    formals.iter().filter(|d| d.takes_constructor_of(v)).collect();
                match &holders[..] {
                    [] => Ok(()),
                    [only] => at(ctx, walk, only, v),
                    many => {
                        many.iter().try_for_each(|d| match d.contains(&ctx.env, v)? {
                            true => at(ctx, walk, d, v),
                            false => Ok(()),
                        })
                    }
                }
            })
        }
        (Type::Struct(df), Type::Struct(vf)) => df.iter().try_for_each(|(n, dt, _)| {
            match vf.iter().find(|(m, _, _)| m == n) {
                Some((_, vt, _)) => at(ctx, walk, dt, vt),
                None => Ok(()),
            }
        }),
        (Type::Tuple(a), Type::Tuple(b))
        | (Type::Variant(_, a, _), Type::Variant(_, b, _))
            if a.len() == b.len() =>
        {
            a.iter().zip(b.iter()).try_for_each(|(d, v)| at(ctx, walk, d, v))
        }
        (Type::Array(d), Type::Array(v))
        | (Type::List(d), Type::List(v))
        | (Type::Error(d), Type::Error(v))
        | (Type::ByRef(_, d), Type::ByRef(_, v)) => at(ctx, walk, d, v),
        (Type::Map(d), Type::Map(v)) => {
            at(ctx, walk, &d.key, &v.key)?;
            at(ctx, walk, &d.value, &v.value)
        }
        _ => Ok(()),
    })
}

/// `t` through its cells and typedefs, probed: a resolution cell another
/// module's check may fill is left as it is. `None` where a cell is open,
/// a typedef does not resolve or its expansion cycles through `seen`.
fn opened(
    env: &Env,
    t: &Type,
    seen: &mut Expanded,
    ends: &mut StandingEnds,
) -> Option<Type> {
    let mut t = t.deref_cloned()?;
    while let Type::Ref(tr) = &t {
        let (def, next) = t.lookup_ref_probe(env)?;
        if !first_expansion(seen, def, &tr.params, ends) {
            return None;
        }
        t = next.deref_cloned()?;
    }
    Some(t)
}

/// The members of the union `t`, nested unions flattened, each through
/// `open`; a member `open` refuses is left out.
fn union_members(
    t: &Type,
    out: &mut LPooled<Vec<Type>>,
    open: &mut impl FnMut(&Type) -> Option<Type>,
) {
    match t {
        Type::Set(ts) => {
            for m in ts.iter() {
                if let Some(m) = open(m) {
                    union_members(&m, out, open)
                }
            }
        }
        t => out.push(t.clone()),
    }
}

/// `f`'s signature as a call through `site` instantiates it to pass the
/// parameter `name`: a fresh instance whose other parameters take the
/// arguments of a copy of the site's, and whose result and throws fit
/// the copy's, so a variable the site fixes through another parameter,
/// its result or its throws fixes `name`'s.
fn callee_instance(
    ctx: &CompileCtx,
    f: &LambdaDef,
    name: &ArcStr,
    site: Option<&FnType>,
    gates: &mut LPooled<Vec<RigidGate>>,
) -> FnType {
    let inst = f.typ.instantiate(current_level());
    if let Some(site) = site {
        // each argument the site passes fits the callee's parameter for it;
        // a site's own quantifiers stand for any type, so they are held
        // rigid while `gates` lives
        let site = site.replace_tvars(&Default::default());
        site.each_quantifier(|_, tv| gates.push(tv.open_rigid()));
        let keys =
            |args: &[FnArgType]| ArgKey::of_formals(args).collect::<SmallVec<[_; 4]>>();
        let (site_keys, inst_keys) = (keys(&site.args), keys(&inst.args));
        for (sa, k) in site.args.iter().zip(site_keys.iter()) {
            if sa.label() == Some(name) {
                continue;
            }
            if let Some(i) = inst_keys.iter().position(|ik| ik == k) {
                let _ = inst.args[i].typ.contains(&ctx.env, &sa.typ);
            }
        }
        let _ = site.rtype.contains(&ctx.env, &inst.rtype);
        let _ = site.throws.contains(&ctx.env, &inst.throws);
    }
    inst
}

/// The bindings `n` reads whose types are undecided `at` the place that
/// needs them, to annotate.
fn undecided_binds(ctx: &CompileCtx, n: &Node, at: &str) -> Option<CompactString> {
    let mut refs = Refs::without_callees();
    n.refs(&mut refs);
    let mut binds: SmallVec<[_; 2]> = SmallVec::new();
    refs.with_external_refs(|id| {
        if let Some(b) = ctx.env.by_id.get(&id)
            && !crate::is_lowered(&b.name)
            && !b.typ.with_deref(|t| matches!(t, Some(Type::Fn(_))))
            && b.typ.has_free()
        {
            binds.push(b)
        }
    });
    binds.sort_by_key(|b| b.id);
    match &*binds {
        [] => None,
        [b] => Some(format_compact!(
            "`{}` is undecided {at}; annotate `{}` ({})",
            b.name,
            b.name,
            BoundAt(b, None)
        )),
        binds => {
            let mut names = CompactString::new("");
            for (i, b) in binds.iter().enumerate() {
                let sep = if i == 0 { "" } else { ", " };
                write!(names, "{sep}`{}` ({})", b.name, BoundAt(b, None)).unwrap();
            }
            write!(names, " are undecided {at}; annotate them").unwrap();
            Some(names)
        }
    }
}
