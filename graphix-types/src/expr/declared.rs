//! Bindings whose types are declared elsewhere: a trait's method in an
//! impl, and a `val` (Graphix or builtin) a module's interface declares.

use super::{
    Arg, ArgKind, At, BindExpr, BindSig, Expr, ExprId, ExprKind, LambdaBody, LambdaExpr,
    Name, Sig, SigKind, StructurePattern, TypeDefBody, WrittenAt,
};
use crate::{
    TypArc,
    env::Env,
    stack::ensure_sufficient,
    typ::{FnArgKind, FnType, Type},
};
use ahash::{AHashMap, AHashSet};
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
    let mut names: LPooled<AHashSet<ArcStr>> = LPooled::take();
    t.collect_param_names(&mut names);
    names.iter().all(|k| head_vars.iter().any(|h| h == k))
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
            let mut c = sig.param_bounds();
            if !c.is_empty() {
                changed = true;
                Arc::from_iter(c.drain(..))
            } else {
                l.constraints.clone()
            }
        }
        false if !head_vars.is_empty() => {
            let mut extra: LPooled<Vec<(ArcStr, Type)>> = sig
                .param_bounds()
                .drain(..)
                .filter(|(name, _)| {
                    head_vars.iter().any(|h| h == name)
                        && !l.constraints.iter().any(|(c, _)| c == name)
                })
                .collect();
            if !extra.is_empty() {
                changed = true;
                let mut out: LPooled<Vec<(ArcStr, Type)>> =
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
    let mut param_names: LPooled<AHashSet<ArcStr>> = LPooled::take();
    let mut seen = crate::typ::PinnedNodeSet::new();
    sig.for_each_type(&mut |t| t.names_held(&mut param_names, &mut seen));
    for (q, b) in sig.bounds.iter() {
        param_names.insert(q.clone());
        b.names_held(&mut param_names, &mut seen);
    }
    let mut names: LPooled<Vec<ArcStr>> =
        param_names.drain().filter(|n| n.as_str() != "self").collect();
    names.sort_unstable();
    let own =
        FnType { quantifiers: Arc::from_iter(names.iter().cloned()), ..sig.clone() };
    let mut known: LPooled<AHashMap<ArcStr, Type>> = LPooled::take();
    known.insert(literal!("self"), target.clone());
    let at = Type::Fn(TypArc::new(own)).replace_tvars(&known);
    let Type::Fn(at) = &at else {
        unreachable!("a substituted function type is a function type")
    };
    let renamed = |q: &ArcStr| match names.iter().position(|n| n == q) {
        Some(i) => at.quantifiers[i].clone(),
        None => q.clone(),
    };
    let out = FnType {
        quantifiers: sig.quantifiers.iter().map(renamed).collect(),
        ..(**at).clone()
    };
    match &crate::typ::SchemeGraph::seal_declared(&Type::Fn(TypArc::new(out))) {
        Type::Fn(ft) => (**ft).clone(),
        _ => unreachable!("a sealed function type is a function type"),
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
            l.constraints = Arc::from_iter(sig.param_bounds().drain(..))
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

/// Expand `t` through resolved type aliases, an optional lookup `env`
/// (without committing resolution cells), or aliases in `sig` itself to
/// its underlying function signature, if it is one.
fn fn_sig(sig: &Sig, env: Option<&Env>, t: &Type) -> Option<TypArc<FnType>> {
    let mut cur = t.clone();
    for _ in 0..32 {
        match &cur {
            Type::Fn(ft) => {
                if cur.has_tvar() {
                    if let Type::Fn(ref sealed) =
                        crate::typ::SchemeGraph::seal_declared(&cur)
                    {
                        return Some(sealed.clone());
                    }
                }
                return Some(ft.clone());
            }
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
                            for ((name, _), arg) in td.params.iter().zip(tr.params.iter())
                            {
                                known.insert(name.clone(), arg.clone());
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
// CR claude for claude: [structure/low] This and `annotate_lambda` are one walk written
// twice: parens, block tail, `shape_matches`, the four-part `partial` test, then
// `annotate_lambda_expr`. They differ only in which types a partly annotated lambda may
// take, the head variables, the filled-return callback and the builtin arm, which only
// `annotate_lambda` has. Keep one recursion that takes `head_vars` and the predicate,
// with the builtin arm in it, and make `annotate_lambda` a call of it. One visible
// difference is that `let trim = { let q = 1; |s| 'str_trim }` (or the lambda in
// parens) takes its types as a trait method's impl but is refused under an interface
// `val`, by a message that says to declare the name in the interface, where it is
// declared. The merge alone does not fix that: `is_builtin_expr` and `is_open_builtin`
// see only a bare builtin and `has_lambda_tail` is false for one, so `declare_vals`
// never sends such a value to this walk; have them look through parens and block tails
// too. The doc comment describing `declare_vals` sits on `is_direct_lambda`; move it in
// the same change. probe:
// design/review-2026-12-26/repro/t-expr-block-tail-builtin-val.sh (t-expr-03)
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
            Type::TVar(_)
            | Type::Scheme(_)
            | Type::Param(_)
            | Type::Rigid(_)
            | Type::Local(_)
            | Type::Hole => false,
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
pub fn is_direct_lambda(mut value: &Expr) -> bool {
    loop {
        match &value.kind {
            ExprKind::Lambda(l) => break matches!(l.body, LambdaBody::Expr(_)),
            ExprKind::ExplicitParens(inner) => value = inner,
            _ => break false,
        }
    }
}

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
            if b.kind.is_rec() && !has_lambda_tail(&b.value) {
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
            let mono = is_monomorphic_val(&typ, &may_be_trait);
            let generalizable = !b.kind.is_mut() && is_direct_lambda(&b.value);
            match fn_sig(sig, env, &typ) {
                Some(ft) if mono || generalizable => {
                    annotate_val_lambda(&b.value, &ft, &may_be_trait, &mut |id| {
                        filled_return = Some(id)
                    })
                    .map(|value| BindExpr { value, ..b.clone() })
                }
                Some(_) => None,
                None if !b.kind.is_rec() && mono => {
                    Some(BindExpr { typ: Some(typ.clone()), ..b.clone() })
                }
                None => None,
            }
        } else if !b.kind.is_rec() && is_monomorphic_val(&typ, &may_be_trait) {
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
#[path = "declared_test.rs"]
mod tests;
