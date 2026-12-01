//! Bindings whose types are declared elsewhere: a trait's method in an
//! impl, and a builtin a module's interface declares.

use super::{
    Arg, ArgKind, At, BindExpr, BindSig, Expr, ExprKind, LambdaBody, LambdaExpr, Name,
    Sig, SigKind, StructurePattern, WrittenAt,
};
use crate::typ::{FnArgKind, FnType, TVar, Type};
use ahash::AHashMap;
use anyhow::{Result, anyhow};
use arcstr::{ArcStr, literal};
use poolshark::local::LPooled;
use triomphe::Arc;

/// Fill a method lambda's missing parameter and return annotations
/// from the declared signature (positional by position, labeled by
/// name), through parentheses. Written annotations are kept.
pub fn annotate_lambda(value: &Expr, sig: &FnType) -> Expr {
    let l = match &value.kind {
        ExprKind::Lambda(l) => l,
        ExprKind::ExplicitParens(inner) => {
            let mut e = value.clone();
            e.kind = ExprKind::ExplicitParens(Arc::new(annotate_lambda(inner, sig)));
            return e;
        }
        _ => return value.clone(),
    };
    let positional: LPooled<Vec<&Type>> = sig
        .args
        .iter()
        .filter(|a| matches!(a.kind, FnArgKind::Positional { .. }))
        .map(|a| &a.typ)
        .collect();
    let mut pos = 0usize;
    let args = Arc::from_iter(l.args.iter().map(|a| {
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
            (None, Some(t)) => Some(t.clone()),
            (c, _) => c.clone(),
        };
        Arg { constraint, ..a.clone() }
    }));
    let rtype = l.rtype.clone().or_else(|| Some(sig.rtype.clone()));
    let throws =
        l.throws.clone().or_else(|| sig.explicit_throws.then(|| sig.throws.clone()));
    let mut e = value.clone();
    e.kind = ExprKind::Lambda(Arc::new(LambdaExpr {
        vargs_comments: l.vargs_comments.clone(),
        below: l.below.clone(),
        args,
        vargs: l.vargs.clone(),
        rtype,
        throws,
        constraints: l.constraints.clone(),
        body: l.body.clone(),
    }));
    e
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
    let at = Type::Fn(Arc::new(own)).replace_tvars(&known);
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
    let mut e = annotate_lambda(&written, sig);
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

/// The statement's binding and the signature `sig` declares for its
/// name, where it binds a builtin that leaves any of its types to it:
/// `'name` alone, or a builtin's lambda short of an annotation.
fn undeclared<'a>(sig: &'a Sig, e: &'a Expr) -> Option<(&'a BindExpr, &'a FnType)> {
    let ExprKind::Bind(b) = &e.kind else { return None };
    let open = match &b.value.kind {
        ExprKind::Builtin(_) => true,
        ExprKind::Lambda(l) => {
            matches!(l.body, LambdaBody::Builtin(_))
                && (l.rtype.is_none()
                    || matches!(l.vargs, Some(None))
                    || l.args.iter().any(|a| a.constraint.is_none()))
        }
        _ => false,
    };
    let name = b.pattern.single_bind().filter(|_| open)?;
    sig.iter().find_map(|si| match &si.kind {
        SigKind::Bind(BindSig { name: n, typ: Type::Fn(ft) }) if n.name == *name => {
            Some((&**b, &**ft))
        }
        _ => None,
    })
}

/// A module's statements with each builtin binding its interface `sig`
/// declares given the declared signature ([`declared_builtin`]), as
/// `scoped` prepares it for the body; none where no statement is one.
pub fn declare_builtins(
    sig: &Sig,
    exprs: &[Expr],
    scoped: impl Fn(&FnType) -> Result<FnType>,
) -> Result<Option<LPooled<Vec<Expr>>>> {
    if !exprs.iter().any(|e| undeclared(sig, e).is_some()) {
        return Ok(None);
    }
    let exprs = exprs.iter().map(|e| match undeclared(sig, e) {
        None => Ok(e.clone()),
        Some((b, ft)) => {
            let value = declared_builtin(&b.value, &scoped(ft)?)?;
            let mut e = e.clone();
            e.kind = ExprKind::Bind(Arc::new(BindExpr { value, ..b.clone() }));
            Ok(e)
        }
    });
    exprs.collect::<Result<LPooled<Vec<_>>>>().map(Some)
}
