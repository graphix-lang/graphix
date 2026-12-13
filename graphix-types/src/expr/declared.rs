//! Bindings whose types are declared elsewhere: a trait's method in an
//! impl, and a `val` (Graphix or builtin) a module's interface declares.

use super::{
    Arg, ArgKind, At, BindExpr, BindSig, Expr, ExprId, ExprKind, LambdaBody, LambdaExpr,
    Name, Sig, SigKind, StructurePattern, TypeDefBody, WrittenAt,
};
use crate::{
    Gc,
    env::Env,
    stack::ensure_sufficient,
    typ::{FnArgKind, FnType, TVar, Type},
};
use ahash::AHashMap;
use anyhow::{Result, anyhow};
use arcstr::{ArcStr, literal};
use poolshark::local::LPooled;
use std::ops::ControlFlow;
use triomphe::Arc;

/// Whether every free type variable of `t` is one of `head_vars`.
fn only_head_tvars(t: &Type, head_vars: &[ArcStr]) -> bool {
    if head_vars.is_empty() {
        return t.tvar_free();
    }
    let mut tvars: LPooled<AHashMap<ArcStr, TVar>> = LPooled::take();
    t.collect_tvars(&mut tvars);
    tvars.keys().all(|k| head_vars.iter().any(|h| h == k))
}

/// Fill a lambda's missing parameter, return, and throws annotations
/// from `sig` (positional by position, labeled by name) where `fill`
/// admits the declared type; replace `constraints` when
/// `fill_constraints` is true, or carry over any declared constraints on
/// `head_vars` not already written on `l`. Returns `None` when nothing
/// changed.
fn annotate_lambda_expr(
    value: &Expr,
    l: &LambdaExpr,
    sig: &FnType,
    fill: impl Fn(&Type) -> bool,
    fill_constraints: bool,
    head_vars: &[ArcStr],
) -> Option<Expr> {
    let positional: LPooled<Vec<&Type>> = sig
        .args
        .iter()
        .filter(|a| matches!(a.kind, FnArgKind::Positional { .. }))
        .map(|a| &a.typ)
        .collect();
    let mut changed = false;
    let mut pos = 0usize;
    let mut args: LPooled<Vec<Arg>> = LPooled::take();
    args.reserve(l.args.len());
    for a in l.args.iter() {
        let declared = match &a.kind {
            ArgKind::Positional => {
                let t = positional.get(pos).copied();
                pos += 1;
                t
            }
            ArgKind::Labeled | ArgKind::Defaulted(_) => a.pattern.single_bind().and_then(|n| {
                sig.args
                    .iter()
                    .find(|d| matches!(&d.kind, FnArgKind::Labeled { name, .. } if name == n))
                    .map(|d| &d.typ)
            }),
        };
        let constraint = match (&a.constraint, declared) {
            (None, Some(t)) if fill(t) => {
                changed = true;
                Some(t.clone())
            }
            (c, _) => c.clone(),
        };
        args.push(Arg { constraint, ..a.clone() });
    }
    let rtype = match &l.rtype {
        Some(t) => Some(t.clone()),
        None if fill(&sig.rtype) => {
            changed = true;
            Some(sig.rtype.clone())
        }
        None => None,
    };
    let throws = match &l.throws {
        Some(t) => Some(t.clone()),
        None if sig.explicit_throws && fill(&sig.throws) => {
            changed = true;
            Some(sig.throws.clone())
        }
        None => None,
    };
    let constraints = match fill_constraints {
        true => {
            let mut c = sig.constraint_view();
            if !c.is_empty() {
                changed = true;
                Arc::from_iter(c.drain(..))
            } else {
                l.constraints.clone()
            }
        }
        false if !head_vars.is_empty() => {
            let mut extra: LPooled<Vec<(TVar, Type)>> = sig
                .constraint_view()
                .drain(..)
                .filter(|(tv, _)| {
                    head_vars.iter().any(|h| h == &tv.name)
                        && !l.constraints.iter().any(|(c, _)| c.name == tv.name)
                })
                .collect();
            if !extra.is_empty() {
                changed = true;
                let mut out: LPooled<Vec<(TVar, Type)>> =
                    l.constraints.iter().cloned().collect();
                out.extend(extra.drain(..));
                Arc::from_iter(out.drain(..))
            } else {
                l.constraints.clone()
            }
        }
        false => l.constraints.clone(),
    };
    if !changed {
        return None;
    }
    let mut e = value.clone();
    e.kind = ExprKind::Lambda(Arc::new(LambdaExpr {
        vargs_comments: l.vargs_comments.clone(),
        below: l.below.clone(),
        args: Arc::from_iter(args.drain(..)),
        vargs: l.vargs.clone(),
        rtype,
        throws,
        constraints,
        body: l.body.clone(),
    }));
    Some(e)
}

// XCR gemini for gemini: [bug/high] `annotate_lambda` (used by
// `Trait::compile_defaults_block` and `Impl::compile`) calls `annotate_lambda_expr`
// with `fill = |_| true` and `fill_constraints = false` and descends only through
// `ExplicitParens`, unlike `annotate_val_lambda` for interface `val`s. For Graphix
// trait impl methods and defaults this breaks four valid shapes that succeed under
// `.gxi` `val`s: partially annotated methods naming their own type variable (`|s, x:
// 'b| x`) get the trait's own `-> 'a` injected and fail; partially annotated methods
// widening a reused variable name (`'a: [Number, string] |s, x: 'a| ...`) have their
// bound silently narrowed by the injected `-> 'a` (making valid select arms dead);
// unannotated methods naming a quantifier declared only in another quantifier's bound
// fail because `fill_constraints` is false; and block-tail method lambdas (`{ let k =
// 1; |s, x| ... }`) are skipped. Mirror `annotate_val_lambda`'s partial-annotation,
// `fill_constraints`, and `ExprKind::Block`-tail rules for `LambdaBody::Expr` trait
// methods (keeping full annotation for `LambdaBody::Builtin` and updating
// `Impl::compile` to use `has_lambda_tail`). probe:
// design/review-2026-12-12/repro/t-expr-core-declared-annotate-lambda.gx
// (t-expr-core-04)
// 2026-12-13 gemini: Updated annotate_lambda for LambdaBody::Expr to descend through
// Block tails, preserve partial/head-var annotations, and fill declared constraints
// when unannotated (and head-var constraints when partial), updating Impl::compile to
// use has_lambda_tail; pinned by
// lang::traits::trait_impl_and_default_lambda_shapes_check.
/// Fill a method lambda's missing parameter, return, and throws annotations
/// from the declared signature (positional by position, labeled by name),
/// through parentheses and block tails. Builtin lambdas take the full
/// declared signature; Graphix lambdas mirror [`annotate_val_lambda`]'s
/// partial-annotation and constraint rules while still filling types
/// whose only free variables are `head_vars` (`self` in a trait default,
/// or the `impl`'s head parameters). Written annotations are kept.
pub fn annotate_lambda(value: &Expr, sig: &FnType, head_vars: &[ArcStr]) -> Expr {
    ensure_sufficient(|| match &value.kind {
        ExprKind::Lambda(l) => match &l.body {
            LambdaBody::Builtin(_) => {
                annotate_lambda_expr(value, l, sig, |_| true, false, &[])
                    .unwrap_or_else(|| value.clone())
            }
            LambdaBody::Expr(_) => {
                if !shape_matches(l, sig) {
                    return value.clone();
                }
                let partial = l.rtype.is_some()
                    || l.throws.is_some()
                    || !l.constraints.is_empty()
                    || l.args.iter().any(|a| a.constraint.is_some());
                let fill = |t: &Type| !partial || only_head_tvars(t, head_vars);
                annotate_lambda_expr(value, l, sig, fill, !partial, head_vars)
                    .unwrap_or_else(|| value.clone())
            }
        },
        ExprKind::ExplicitParens(inner) => {
            let mut e = value.clone();
            e.kind = ExprKind::ExplicitParens(Arc::new(annotate_lambda(
                inner, sig, head_vars,
            )));
            e
        }
        ExprKind::Block { exprs } => {
            let Some((last, before)) = exprs.split_last() else {
                return value.clone();
            };
            let mut out: LPooled<Vec<Expr>> = before.iter().cloned().collect();
            out.push(annotate_lambda(last, sig, head_vars));
            let mut e = value.clone();
            e.kind = ExprKind::Block { exprs: Arc::from_iter(out.drain(..)) };
            e
        }
        _ => value.clone(),
    })
}

/// The method signature, a fresh copy, instantiated at an
/// implementation target: `self := target`, in its positions and in its
/// variables' bounds alike, and a variable named like one the target
/// holds renamed apart, so the two never read as one. Every variable of
/// a declared signature is its own, so the substitution runs under all of
/// them as quantifiers ([`Type::replace_tvars`]).
pub fn method_sig_at(sig: &FnType, target: &Type) -> FnType {
    let mut ours: LPooled<AHashMap<ArcStr, TVar>> = LPooled::take();
    sig.collect_tvars_through_bounds(&mut ours);
    let mut names: LPooled<Vec<ArcStr>> =
        ours.keys().filter(|n| n.as_str() != "self").cloned().collect();
    names.sort_unstable();
    let own =
        FnType { quantifiers: Arc::from_iter(names.iter().cloned()), ..sig.clone() };
    let mut known: LPooled<AHashMap<ArcStr, Type>> = LPooled::take();
    known.insert(literal!("self"), target.clone());
    let at = Type::Fn(Gc::new(own)).replace_tvars(&known);
    let Type::Fn(at) = &at else {
        unreachable!("a substituted function type is a function type")
    };
    let renamed = |q: &ArcStr| match names.iter().position(|n| n == q) {
        Some(i) => at.quantifiers[i].clone(),
        None => q.clone(),
    };
    FnType {
        quantifiers: sig.quantifiers.iter().map(renamed).collect(),
        ..(**at).clone()
    }
}

/// `'name` alone as the lambda `sig` spells without its types: its
/// parameters by name, labeled where they are. A label a call may leave
/// out is refused: its default is a value, which only a lambda writes.
fn bare_lambda(at: &Expr, name: &ArcStr, sig: &FnType) -> Result<Expr> {
    let args = sig.args.iter().map(|a| {
        let (kind, bind) = match &a.kind {
            FnArgKind::Labeled { name: label, default: Some(_) } => {
                return Err(anyhow!(
                    "'{name} alone cannot say what #{label} defaults to: write the \
                     lambda with its default, `|#{label} = .., ..| '{name}`"
                )
                .at(at));
            }
            FnArgKind::Labeled { name: label, default: None } => {
                (ArgKind::Labeled, Some(label))
            }
            FnArgKind::Positional { name } => (ArgKind::Positional, name.as_ref()),
        };
        Ok(Arg {
            comments: Default::default(),
            kind,
            pattern: match bind {
                Some(n) => StructurePattern::Bind(Name {
                    name: n.clone(),
                    at: WrittenAt::NOWHERE,
                }),
                None => StructurePattern::Ignore,
            },
            constraint: None,
            pos: Default::default(),
        })
    });
    let mut args = args.collect::<Result<LPooled<Vec<_>>>>()?;
    let mut e = at.clone();
    e.kind = ExprKind::Lambda(Arc::new(LambdaExpr {
        vargs_comments: Default::default(),
        below: Default::default(),
        args: Arc::from_iter(args.drain(..)),
        vargs: sig.vargs.as_ref().map(|_| None),
        rtype: None,
        constraints: Arc::from_iter([]),
        throws: None,
        body: LambdaBody::Builtin(name.clone()),
    }));
    Ok(e)
}

/// A binding of a builtin as the signature declared for its name spells
/// it: `'name` alone becomes the lambda of the signature's parameters,
/// and a lambda's missing annotations, its variadic's type and its type
/// variable header are the signature's.
fn declared_builtin(value: &Expr, sig: &FnType) -> Result<Expr> {
    let written = match &value.kind {
        ExprKind::Builtin(name) => bare_lambda(value, name, sig)?,
        _ => value.clone(),
    };
    let mut e = annotate_lambda(&written, sig, &[]);
    if let ExprKind::Lambda(l) = &e.kind {
        let mut l = (**l).clone();
        if matches!(l.vargs, Some(None)) {
            l.vargs = sig.vargs.clone().map(Some)
        }
        if l.constraints.is_empty() {
            l.constraints = Arc::from_iter(sig.constraint_view().drain(..))
        }
        e.kind = ExprKind::Lambda(Arc::new(l))
    }
    Ok(e)
}

/// Whether `value` is a builtin binding (bare `'name` or a builtin
/// lambda).
fn is_builtin_expr(value: &Expr) -> bool {
    match &value.kind {
        ExprKind::Builtin(_) => true,
        ExprKind::Lambda(l) => matches!(l.body, LambdaBody::Builtin(_)),
        _ => false,
    }
}

/// Whether `value` is a builtin binding that leaves any of its types to
/// its interface `val`.
fn is_open_builtin(value: &Expr) -> bool {
    match &value.kind {
        ExprKind::Builtin(_) => true,
        ExprKind::Lambda(l) => {
            matches!(l.body, LambdaBody::Builtin(_))
                && (l.rtype.is_none()
                    || matches!(l.vargs, Some(None))
                    || l.args.iter().any(|a| a.constraint.is_none()))
        }
        _ => false,
    }
}

/// Whether `value` evaluates to a Graphix lambda through grouping
/// parentheses or the tail of a block.
pub fn has_lambda_tail(mut value: &Expr) -> bool {
    loop {
        match &value.kind {
            ExprKind::Lambda(l) => break matches!(l.body, LambdaBody::Expr(_)),
            ExprKind::ExplicitParens(inner) => value = inner,
            ExprKind::Block { exprs } => match exprs.last() {
                Some(last) => value = last,
                None => break false,
            },
            _ => break false,
        }
    }
}

// XCR gemini for gemini: [bug/high] `declared::fn_sig` and
// `graphix_compiler::script_may_be_trait` compare a bare `Name` (`td.name.as_str()`)
// against `&**tr.name`, which is a `ModPath` whose string always begins with `'/'`. All
// three comparisons are unconditionally false: in standalone `.gx`+`.gxi` scripts
// (`compile_script`, where `sig` is not yet bound into `env` before `declare_vals`),
// `fn_sig` never expands local function type aliases (breaking `let f = |x| x$` under
// `val f: NullFn` and alias expansion in `graphix-ast-pack`), and `script_may_be_trait`
// fails to recognize local traits (causing `is_monomorphic_val` to emit an illegal
// `let` annotation for `val f: fn(x: Sh) -> string` implemented by `let f = g`).
// Compare single-segment `ModPath`s via `*tr.name == [td.name.as_str()]` in both
// `fn_sig` and `script_may_be_trait`, and pre-bind script `.gxi`
// typedefs/traits/imports before `declare_vals` (matching `Module::compile_inner`) so
// parameterized and imported aliases also work in scripts. probe:
// design/review-2026-12-12/repro/t-expr-core-declared-modpath-compare.sh
// (t-expr-core-05)
// 2026-12-13 gemini: Fixed ModPath comparison in declared::fn_sig and
// script_may_be_trait, added parameterized alias expansion and probe-only env lookup in
// fn_sig, and pre-populated script_scratch_env before declare_vals in compile_script;
// pinned by
// declared::tests::fn_sig_expands_unparameterized_and_parameterized_sig_aliases and
// script_interface::script_interface_fn_aliases_and_trait_params.
/// Expand `t` through resolved type aliases, an optional lookup `env`
/// (without committing resolution cells), or aliases in `sig` itself to
/// its underlying function signature, if it is one.
fn fn_sig(sig: &Sig, env: Option<&Env>, t: &Type) -> Option<Gc<FnType>> {
    let mut cur = t.clone();
    for _ in 0..32 {
        match &cur {
            Type::Fn(ft) => return Some(ft.clone()),
            Type::Ref(tr) => {
                if let Some(next) = tr.expand_cell() {
                    cur = next;
                    continue;
                }
                if let Some(env) = env
                    && let Some((_, next)) = cur.lookup_ref_probe(env)
                {
                    cur = next;
                    continue;
                }
                if let Some(next) = sig.items.iter().find_map(|si| match &si.kind {
                    SigKind::TypeDef(td)
                        if td.params.len() == tr.params.len()
                            && (tr.name == [td.name.as_str()]
                                || tr.name == ["self", td.name.as_str()]) =>
                    {
                        let TypeDefBody::Alias(body) = &td.body else {
                            return None;
                        };
                        let body = body.scope_refs(&tr.scope);
                        if td.params.is_empty() {
                            Some(body)
                        } else {
                            let mut known: LPooled<AHashMap<ArcStr, Type>> =
                                LPooled::take();
                            for ((tv, _), arg) in td.params.iter().zip(tr.params.iter()) {
                                known.insert(tv.name.clone(), arg.clone());
                            }
                            Some(body.replace_tvars(&known))
                        }
                    }
                    _ => None,
                }) {
                    cur = next;
                    continue;
                }
                return None;
            }
            _ => return None,
        }
    }
    None
}

/// Whether a Graphix lambda's positional count and labeled parameters
/// match `sig` (extra defaulted labels on the lambda are allowed).
fn shape_matches(l: &LambdaExpr, sig: &FnType) -> bool {
    if sig.vargs.is_some() {
        return false;
    }
    let l_pos = l.args.iter().filter(|a| matches!(a.kind, ArgKind::Positional)).count();
    let s_pos = sig
        .args
        .iter()
        .filter(|a| matches!(a.kind, FnArgKind::Positional { .. }))
        .count();
    if l_pos != s_pos {
        return false;
    }
    let has_label = |name: &ArcStr| {
        l.args.iter().any(|a| {
            matches!(a.kind, ArgKind::Labeled | ArgKind::Defaulted(_))
                && a.pattern.single_bind() == Some(name)
        })
    };
    let sig_has_label = |name: &ArcStr| {
        sig.args
            .iter()
            .any(|a| matches!(&a.kind, FnArgKind::Labeled { name: n, .. } if n == name))
    };
    sig.args.iter().all(|a| match &a.kind {
        FnArgKind::Labeled { name, .. } => has_label(name),
        FnArgKind::Positional { .. } => true,
    }) && l.args.iter().all(|a| match &a.kind {
        ArgKind::Labeled => a.pattern.single_bind().is_some_and(sig_has_label),
        ArgKind::Defaulted(_) | ArgKind::Positional => true,
    })
}

/// Annotate the Graphix lambda at `value` (through parens and block
/// tails) from its declared `val` signature `sig`. An unannotated lambda
/// takes the full signature including constraints; a partially annotated
/// lambda keeps its written annotations and takes only `tvar_free`
/// non-trait types for its missing positions. Returns `None` when the
/// shape does not match or nothing was filled.
fn annotate_val_lambda(
    value: &Expr,
    sig: &FnType,
    may_be_trait: &impl Fn(&Type) -> bool,
    on_filled_return: &mut impl FnMut(ExprId),
) -> Option<Expr> {
    ensure_sufficient(|| match &value.kind {
        ExprKind::ExplicitParens(inner) => {
            let annotated =
                annotate_val_lambda(inner, sig, may_be_trait, on_filled_return)?;
            let mut e = value.clone();
            e.kind = ExprKind::ExplicitParens(Arc::new(annotated));
            Some(e)
        }
        ExprKind::Block { exprs } => {
            let (last, before) = exprs.split_last()?;
            let annotated =
                annotate_val_lambda(last, sig, may_be_trait, on_filled_return)?;
            let mut out: LPooled<Vec<Expr>> = before.iter().cloned().collect();
            out.push(annotated);
            let mut e = value.clone();
            e.kind = ExprKind::Block { exprs: Arc::from_iter(out.drain(..)) };
            Some(e)
        }
        ExprKind::Lambda(l) if matches!(l.body, LambdaBody::Expr(_)) => {
            if !shape_matches(l, sig) {
                return None;
            }
            let partial = l.rtype.is_some()
                || l.throws.is_some()
                || !l.constraints.is_empty()
                || l.args.iter().any(|a| a.constraint.is_some());
            let fill = |t: &Type| !partial || (t.tvar_free() && !may_be_trait(t));
            let expr = annotate_lambda_expr(value, l, sig, fill, !partial, &[])?;
            if l.rtype.is_none() && fill(&sig.rtype) {
                on_filled_return(value.id);
            }
            Some(expr)
        }
        _ => None,
    })
}

/// Whether `t` is monomorphic and holds no quantified function or trait
/// parameter, so it can stand as a `let`'s own type annotation.
fn is_monomorphic_val(t: &Type, may_be_trait: &impl Fn(&Type) -> bool) -> bool {
    fn go(t: &Type, may_be_trait: &impl Fn(&Type) -> bool) -> bool {
        ensure_sufficient(|| match t {
            Type::TVar(_) | Type::Hole => false,
            Type::Fn(ft) => {
                ft.quantifiers.is_empty()
                    && !ft.args.iter().any(|a| may_be_trait(&a.typ))
                    && ft
                        .try_for_each_type(&mut |c| match go(c, may_be_trait) {
                            true => ControlFlow::Continue(()),
                            false => ControlFlow::Break(()),
                        })
                        .is_continue()
            }
            _ => t
                .try_for_each_child(&mut |c| match go(c, may_be_trait) {
                    true => ControlFlow::Continue(()),
                    false => ControlFlow::Break(()),
                })
                .is_continue(),
        })
    }
    go(t, may_be_trait)
}

/// A module's statements with each top-level `let` implementing an
/// interface `val` annotated from `sig` before compilation: builtins
/// take their declared signature ([`declared_builtin`]) when
/// `allow_builtins` is set, Graphix lambdas take parameter/return/throws
/// (and constraint) annotations while keeping `let` unannotated so they
/// generalize, and monomorphic non-lambda bindings take the `val`'s type
/// as their `let` annotation. Only the last top-level binding of each
/// name is touched; destructuring patterns and already-annotated `let`s
/// are left to the interface check. Returns `None` when nothing changes.
pub fn declare_vals<'a>(
    sig: &'a Sig,
    exprs: &'a [Expr],
    env: Option<&Env>,
    allow_builtins: bool,
    may_be_trait: impl Fn(&Type) -> bool,
    prepare: impl Fn(&str, &Type) -> Result<Type>,
    mut on_declared: impl FnMut(ExprId, &ArcStr, &Type, Option<ExprId>),
) -> Result<Option<LPooled<Vec<Expr>>>> {
    let mut vals: LPooled<AHashMap<&str, (&ArcStr, &Type)>> = LPooled::take();
    for si in sig.items.iter() {
        if let SigKind::Bind(BindSig { name, typ }) = &si.kind {
            vals.insert(name.name.as_str(), (&name.name, typ));
        }
    }
    if vals.is_empty() {
        return Ok(None);
    }
    let mut last_bind: LPooled<AHashMap<&str, usize>> = LPooled::take();
    for (i, e) in exprs.iter().enumerate() {
        if let ExprKind::Bind(b) = &e.kind {
            b.pattern.with_names(&mut |n| {
                last_bind.insert(n.as_str(), i);
            });
        }
    }
    let target =
        |i: usize, e: &'a Expr| -> Option<(&'a BindExpr, &'a ArcStr, &'a Type)> {
            let ExprKind::Bind(b) = &e.kind else { return None };
            if b.typ.is_some() {
                return None;
            }
            let name = b.pattern.single_bind()?.as_str();
            if last_bind.get(name) != Some(&i) {
                return None;
            }
            let (val_name, declared) = *vals.get(name)?;
            if is_builtin_expr(&b.value) {
                return (allow_builtins && is_open_builtin(&b.value))
                    .then_some((&**b, val_name, declared));
            }
            if b.rec && !has_lambda_tail(&b.value) {
                return None;
            }
            Some((&**b, val_name, declared))
        };
    if !exprs.iter().enumerate().any(|(i, e)| target(i, e).is_some()) {
        return Ok(None);
    }
    let mut any = false;
    let mut out: LPooled<Vec<Expr>> = LPooled::take();
    out.reserve(exprs.len());
    for (i, e) in exprs.iter().enumerate() {
        let Some((b, name, parsed)) = target(i, e) else {
            out.push(e.clone());
            continue;
        };
        let typ = prepare(name.as_str(), parsed)?;
        let mut filled_return = None;
        let rewritten = if allow_builtins && is_open_builtin(&b.value) {
            match fn_sig(sig, env, &typ) {
                Some(ft) => {
                    let value = declared_builtin(&b.value, &ft)?;
                    Some(BindExpr { value, ..b.clone() })
                }
                None => None,
            }
        } else if has_lambda_tail(&b.value) {
            match fn_sig(sig, env, &typ) {
                Some(ft) => {
                    annotate_val_lambda(&b.value, &ft, &may_be_trait, &mut |id| {
                        filled_return = Some(id)
                    })
                    .map(|value| BindExpr { value, ..b.clone() })
                }
                None if !b.rec && is_monomorphic_val(&typ, &may_be_trait) => {
                    Some(BindExpr { typ: Some(typ.clone()), ..b.clone() })
                }
                None => None,
            }
        } else if !b.rec && is_monomorphic_val(&typ, &may_be_trait) {
            Some(BindExpr { typ: Some(typ.clone()), ..b.clone() })
        } else {
            None
        };
        match rewritten {
            Some(bind) => {
                any = true;
                on_declared(e.id, name, &typ, filled_return);
                let mut e = e.clone();
                e.kind = ExprKind::Bind(Arc::new(bind));
                out.push(e);
            }
            None => out.push(e.clone()),
        }
    }
    Ok(any.then_some(out))
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::expr::{Origin, Source, parser};

    #[test]
    fn fn_sig_expands_unparameterized_and_parameterized_sig_aliases() {
        // t-expr-core-05
        let sig_src = "\
type NullFn = fn(x: [i64, null]) -> i64;
type IdFn<'a> = fn(x: 'a) -> 'a;
val f: NullFn;
val g: IdFn<[i64, null]>;
";
        let sig = parser::parse_sig(Origin::new(
            None,
            Source::Unspecified,
            ArcStr::from(sig_src),
        ))
        .unwrap();
        let body = parser::parse(Origin::new(
            None,
            Source::Unspecified,
            literal!("let f = |x| x$;\nlet g = |x| x$\n"),
        ))
        .unwrap();
        let declared = declare_vals(
            &sig,
            &body,
            None,
            false,
            |_| false,
            |_, t| Ok(t.clone()),
            |_, _, _, _| (),
        )
        .unwrap()
        .expect("both f and g must be annotated from their alias vals");
        let check_param = |e: &Expr| {
            let ExprKind::Bind(b) = &e.kind else { panic!("expected bind") };
            let ExprKind::Lambda(l) = &b.value.kind else { panic!("expected lambda") };
            assert!(l.args[0].constraint.is_some(), "missing param constraint: {e}");
        };
        check_param(&declared[0]);
        check_param(&declared[1]);
    }
}
