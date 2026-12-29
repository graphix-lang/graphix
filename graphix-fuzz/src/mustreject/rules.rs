use super::{
    Family, RejectProbe, TypeMap, concrete, finish, holds, names, nth_stmt, opaque,
    open_init, parse_sig_items, parse_stmts, primitive, span, spread, writes,
};
use crate::mutate;
use ahash::AHashSet;
use arcstr::ArcStr;
use graphix_compiler::{
    TypArc, TypSlice,
    expr::{
        BindExpr, Expr, ExprKind, ImplExpr, ImplHead, LambdaBody, LambdaExpr, ModuleKind,
        Name, Sig, StructurePattern, TraitExpr, TypeDefBody, TypeDefExpr, parser,
    },
    typ::{Bound, DefaultType, FnArgKind, Mutability, Type, TypeRef},
};
use netidx_core::path::Path;
use netidx_value::Typ;
use poolshark::local::LPooled;
use triomphe::Arc;

/// A primitive type `t` neither contains nor is contained by (matching
/// [`disjoint_literal`]).
fn disjoint_prim(t: &Type) -> Option<Typ> {
    let prim = t.with_deref(|d| match d {
        Some(Type::Primitive(p)) => Some(Some(*p)),
        Some(Type::Struct(_) | Type::Tuple(_) | Type::Array(_) | Type::Map { .. }) => {
            Some(None)
        }
        _ => None,
    })?;
    match prim {
        None => Some(Typ::String),
        Some(p) => {
            [Typ::String, Typ::Bool, Typ::I64].into_iter().find(|k| !p.contains(*k))
        }
    }
}

/// The first positional parameter `x: 'a` of `l` typed directly by a type
/// variable.
fn top_tvar_param(l: &LambdaExpr) -> Option<(&Name, &ArcStr)> {
    l.args.iter().filter(|a| !a.kind.is_labeled()).find_map(|a| {
        let StructurePattern::Bind(x) = &a.pattern else { return None };
        let Some(Type::Param(name)) = a.constraint.as_ref() else { return None };
        Some((x, name))
    })
}

/// Whether `name` appears inside any typedef application (`Type::Ref`) in `t`.
fn tvar_in_ref(t: &Type, name: &str) -> bool {
    match t {
        Type::Ref(tr) => tr.params.iter().any(|p| names(p, name)),
        _ => {
            let mut found = false;
            t.for_each_child(&mut |c| found |= tvar_in_ref(c, name));
            found
        }
    }
}

/// Build a candidate block with `stmts_in` inserted at `at` and emit a probe
/// whose right sites are `expect_stmts`.
fn insert_block_probe(
    block: &[Expr],
    at: usize,
    stmts_in: Vec<Expr>,
    family: Family,
    site: usize,
    expect_stmts: &[usize],
    out: &mut Vec<RejectProbe>,
) {
    let mut v: LPooled<Vec<Expr>> = LPooled::take();
    v.reserve(block.len() + stmts_in.len());
    v.extend_from_slice(&block[..at]);
    v.extend(stmts_in);
    v.extend_from_slice(&block[at..]);
    let cand = ExprKind::Block { exprs: Arc::from_iter(v.drain(..)) }.to_expr_nopos();
    out.extend(finish(family, site, &cand, |back, _| {
        expect_stmts.iter().map(|k| nth_stmt(back, *k).and_then(span)).collect()
    }));
}

/// Family 13. A top-level generic lambda site gets a higher-order factory
/// `tm__mk` fed an outer open `let mut tm__0 = never()` and used to implement
/// a polymorphic trait method (`impl Tm__T for i64 { let m = tm__mk(&mut tm__0) }`).
/// Because `tm__mk` captures nothing and `let m = tm__mk(..)` is a call rather
/// than a lambda literal, B9 does not fire and `Solving::extrude` (through
/// `fits`) must catch the escaping rigid `'a` in invariant (`&mut`), positive
/// (`sunk`), and contravariant typedef (`type Tm__0<'p> = fn('p) -> i64`)
/// positions. Right site: the inserted outer binding(s), trait, and impl.
pub(super) fn escape_mut(root: &Expr, cap: usize, out: &mut Vec<RejectProbe>) {
    let ExprKind::Block { exprs: block } = &root.kind else { return };
    let mut taken = 0usize;
    for si in spread(block.len()) {
        if taken >= cap {
            break;
        }
        let ExprKind::Bind(b) = &block[si].kind else { continue };
        let (StructurePattern::Bind(fname), None, false) =
            (&b.pattern, &b.typ, b.kind.is_rec())
        else {
            continue;
        };
        if b.kind.is_mut() || writes(block, &fname.name) {
            continue;
        }
        let ExprKind::Lambda(l) = &b.value.kind else { continue };
        let LambdaBody::Expr(_) = &l.body else { continue };
        if top_tvar_param(l).is_none() {
            continue;
        }
        let probe_src = match taken % 3 {
            0 => {
                "let mut tm__0 = never(); \
                 let tm__mk = |tm__p| |tm__s, tm__x| { \
                   let mut tm__c = tm__x; *tm__p <- tm__s ~ &mut tm__c; tm__x \
                 }; \
                 trait Tm__T { val m: fn(self, x: 'a) -> 'a }; \
                 impl Tm__T for i64 { let m = tm__mk(&mut tm__0) }"
            }
            1 => {
                "let mut tm__0 = never(); \
                 let tm__mk = |tm__p| |tm__s| { \
                   let mut tm__c = never(); *tm__p <- tm__s ~ &mut tm__c; &mut tm__c \
                 }; \
                 trait Tm__T { val m: fn(self) -> &mut 'a }; \
                 impl Tm__T for i64 { let m = tm__mk(&mut tm__0) }"
            }
            _ => {
                "type Tm__0<'p> = fn('p) -> i64; \
                 let mut tm__0 = never(); \
                 let tm__mk = |tm__p| |tm__s, tm__f| { *tm__p <- tm__s ~ tm__f; 0 }; \
                 trait Tm__T { val m: fn(self, f: Tm__0<'a>) -> i64 }; \
                 impl Tm__T for i64 { let m = tm__mk(&mut tm__0) }"
            }
        };
        let Some(stmts) = parse_stmts(probe_src) else { continue };
        let sites: Vec<usize> = (si..si + stmts.len()).collect();
        insert_block_probe(block, si, stmts, Family::EscapeMut, si, &sites, out);
        taken += 1;
    }
}

/// Family 14. Contravariant and invariant parametric typedef subtyping:
/// (a) an existing 1-parameter alias `type Foo<'a> = ...` whose body uses `'a`
/// in an optional-label param (`DefaultType::Param`, invariant), explicit
/// default (`DefaultType::Of`, covariant), contravariant fn param, or `&mut 'a`
/// (invariant) gets an ill-typed coercion right after it; (b) a top-level
/// concrete non-opaque `let` of type `T` with disjoint primitive `U` gets a
/// synthetic typedef and coercion exercising `DefaultType::Param` invariance,
/// `DefaultType::Of` covariance, and `fn('a) -> i64` contravariance over `T`
/// and `U`. Right site: the coercion lambda.
pub(super) fn variance_coerce(
    root: &Expr,
    types: &TypeMap,
    cap: usize,
    out: &mut Vec<RejectProbe>,
) {
    let ExprKind::Block { exprs: block } = &root.kind else { return };
    let mut taken = 0usize;
    for si in spread(block.len()) {
        if taken >= cap {
            break;
        }
        let ExprKind::TypeDef(td) = &block[si].kind else { continue };
        if td.params.len() != 1 || td.params[0].1.is_some() {
            continue;
        }
        let TypeDefBody::Alias(body) = &td.body else { continue };
        let pname = &*td.params[0].0;
        let coerce = match body {
            Type::Fn(ft) if ft.quantifiers.is_empty() => {
                let in_opt_param = ft.args.iter().any(|a| {
                    matches!(
                        &a.kind,
                        FnArgKind::Labeled { default: Some(DefaultType::Param), .. }
                    ) && names(&a.typ, pname)
                });
                let in_default_of = ft.args.iter().any(|a| {
                    matches!(
                        &a.kind,
                        FnArgKind::Labeled { default: Some(DefaultType::Of(d)), .. }
                            if names(d, pname)
                    )
                });
                let in_pos_or_req =
                    ft.args.iter().any(|a| !a.has_default() && names(&a.typ, pname));
                let in_out = names(&ft.rtype, pname) || names(&ft.throws, pname);
                let in_any_arg_typ = ft.args.iter().any(|a| names(&a.typ, pname));
                if in_opt_param && !in_default_of {
                    Some(format!(
                        "let tm__0 = |tm__1: {}<[i64, string]>| -> {}<i64> tm__1",
                        td.name, td.name
                    ))
                } else if in_default_of && !in_any_arg_typ && !in_out {
                    Some(format!(
                        "let tm__0 = |tm__1: {}<string>| -> {}<i64> tm__1",
                        td.name, td.name
                    ))
                } else if in_pos_or_req && !in_out && !in_default_of && !in_opt_param {
                    Some(format!(
                        "let tm__0 = |tm__1: {}<i64>| -> {}<[i64, string]> tm__1",
                        td.name, td.name
                    ))
                } else {
                    None
                }
            }
            Type::ByRef(Mutability::Mut, inner) if names(inner, pname) => Some(format!(
                "let tm__0 = |tm__1: {}<[i64, string]>| -> {}<i64> tm__1",
                td.name, td.name
            )),
            _ => None,
        };
        let Some(src) = coerce else { continue };
        let Some(stmts_in) = parse_stmts(&src) else { continue };
        if si + 1 < block.len() {
            insert_block_probe(
                block,
                si + 1,
                stmts_in,
                Family::VarianceCoerce,
                si,
                &[si + 1],
                out,
            );
            taken += 1;
        }
    }
    for si in spread(block.len()) {
        if taken >= cap {
            break;
        }
        let ExprKind::Bind(b) = &block[si].kind else { continue };
        let Some(t) = types.of(&b.value).first() else { continue };
        let forbidden = holds(t, &|d| {
            matches!(d, Type::Bottom | Type::Fn(_) | Type::Error(_) | Type::ByRef(..))
        });
        if !concrete(t) || opaque(t) || forbidden {
            continue;
        }
        let Some(u) = disjoint_prim(t) else { continue };
        let t_str = t.resolve_tvars().to_string();
        let u_str = Type::Primitive(u.into()).to_string();
        let src = match taken % 3 {
            0 => format!(
                "type Tm__0<'a> = fn(?#x: 'a) -> i64; \
                 let tm__0 = |tm__1: Tm__0<[{t_str}, {u_str}]>| -> Tm__0<{t_str}> tm__1"
            ),
            1 => format!(
                "type Tm__0<'a> = fn(?#x: [{t_str}, {u_str}] = 'a) -> i64; \
                 let tm__0 = |tm__1: Tm__0<{u_str}>| -> Tm__0<{t_str}> tm__1"
            ),
            _ => format!(
                "type Tm__0<'a> = fn('a) -> i64; \
                 let tm__0 = |tm__1: Tm__0<{t_str}>| -> Tm__0<[{t_str}, {u_str}]> tm__1"
            ),
        };
        let Some(stmts_in) = parse_stmts(&src) else { continue };
        insert_block_probe(
            block,
            si,
            stmts_in,
            Family::VarianceCoerce,
            si,
            &[si, si + 1],
            out,
        );
        taken += 1;
    }
}

/// Family 15. A top-level generic lambda `let f = |.., x: 'a, ..| body`
/// whose declared variable `'a` is unguarded (no bound other than `Any`, and not
/// given a bound via a typedef application in `l`'s signature) gets a `?` strip
/// over an error union holding `'a` inside a local `catch(tm__e) 0` block —
/// cycling across (0) deferred open cell (`let tm__1 = never(); tm__1 <-
/// error(`Tm__0); tm__1 <- x; tm__1?`), (1) direct union (`let tm__1: ['a,
/// Error<`Tm__0>] = x; tm__1?`), and (2) deferred alias (`type Tm__0<'p> = 'p`).
/// `bounds::strip` refuses every mode unless `'a: NoError` is declared.
pub(super) fn qop_no_error(
    root: &Expr,
    pre: &[Expr],
    cap: usize,
    out: &mut Vec<RejectProbe>,
) {
    const ERROR_ADMITTING_TRAITS: [&str; 3] = ["Eq", "Ord", "Display"];
    let ExprKind::Block { exprs: block } = &root.kind else { return };
    let allows_error = |bound: &Type| match bound {
        Type::Any | Type::Bound(Bound::Discernible | Bound::Ordered) => true,
        Type::Ref(tr) => {
            tr.params.is_empty()
                && Path::basename(&tr.name.0)
                    .is_some_and(|n| ERROR_ADMITTING_TRAITS.contains(&n))
        }
        _ => false,
    };
    let mut taken = 0usize;
    for si in spread(block.len()) {
        if taken >= cap {
            break;
        }
        let ExprKind::Bind(b) = &block[si].kind else { continue };
        let (StructurePattern::Bind(fname), None, false) =
            (&b.pattern, &b.typ, b.kind.is_rec())
        else {
            continue;
        };
        if b.kind.is_mut() || writes(block, &fname.name) {
            continue;
        }
        let ExprKind::Lambda(l) = &b.value.kind else { continue };
        let LambdaBody::Expr(body) = &l.body else { continue };
        let Some((x, tv)) = top_tvar_param(l) else { continue };
        let unguarded = l
            .constraints
            .iter()
            .filter(|(c, _)| c == tv)
            .all(|(_, bound)| allows_error(bound));
        let in_typedef = l
            .args
            .iter()
            .filter_map(|a| a.constraint.as_ref())
            .chain(&l.rtype)
            .chain(&l.throws)
            .any(|t| tvar_in_ref(t, tv));
        if !unguarded || in_typedef {
            continue;
        }
        let (outer_prefix, probe_src) = match taken % 3 {
            0 => (
                None,
                format!(
                    "let tm__0 = {{ catch(tm__e) 0; let mut tm__1 = never(); \
                     tm__1 <- error(`Tm__0); tm__1 <- {}; tm__1? }}",
                    x.name
                ),
            ),
            1 => (
                None,
                format!(
                    "let tm__0 = {{ catch(tm__e) 0; let tm__1: ['{}, Error<`Tm__0>] = {}; \
                     tm__1? }}",
                    tv, x.name
                ),
            ),
            _ => (
                Some("type Tm__0<'p> = 'p"),
                format!(
                    "let tm__0 = {{ catch(tm__e) 0; let tm__1: Tm__0<'{}> = {}; \
                     let mut tm__2 = never(); tm__2 <- error(`Tm__0); tm__2 <- tm__1; \
                     tm__2? }}",
                    tv, x.name
                ),
            ),
        };
        let Some(mut inner) = parse_stmts(&probe_src) else { continue };
        inner.push(body.clone());
        let new_body = ExprKind::Block { exprs: Arc::from_iter(inner) }.to_expr_nopos();
        let lambda = ExprKind::Lambda(Arc::new(LambdaExpr {
            body: LambdaBody::Expr(new_body),
            ..(**l).clone()
        }))
        .to_expr_nopos();
        let new_bind =
            ExprKind::Bind(Arc::new(BindExpr { value: lambda, ..(**b).clone() }))
                .to_expr(block[si].pos);
        let prefix = match outer_prefix {
            Some(s) => match parse_stmts(s) {
                Some(p) => p,
                None => continue,
            },
            None => Vec::new(),
        };
        let shift = prefix.len();
        let mut v: LPooled<Vec<Expr>> = LPooled::take();
        v.extend_from_slice(&block[..si]);
        v.extend(prefix);
        v.push(new_bind);
        v.extend_from_slice(&block[si + 1..]);
        let cand = ExprKind::Block { exprs: Arc::from_iter(v.drain(..)) }.to_expr_nopos();
        out.extend(finish(Family::QopNoError, si, &cand, |back, _| {
            vec![nth_stmt(back, si + shift).and_then(span)]
        }));
        taken += 1;
    }
    // Also exercise `?` over unguarded rigid unions on subjects that use `?`/`catch`
    if taken < cap
        && pre.iter().any(|e| matches!(e.kind, ExprKind::Qop { .. } | ExprKind::Catch(_)))
    {
        for si in spread(block.len()) {
            if taken >= cap {
                break;
            }
            let (src, expect_offset) = match taken % 3 {
                0 => (
                    "let tm__0 = |tm__x: 'a| { catch(tm__e) 0; let mut tm__1 = never(); \
                     tm__1 <- error(`Tm__0); tm__1 <- tm__x; tm__1? }",
                    0,
                ),
                1 => (
                    "let tm__0 = |tm__x: ['a, Error<`Tm__0>]| { catch(tm__e) 0; tm__x? }",
                    0,
                ),
                _ => (
                    "type Tm__0<'p> = 'p; \
                     let tm__0 = |tm__x: Tm__0<'a>| { catch(tm__e) 0; let mut tm__1 = never(); \
                     tm__1 <- error(`Tm__0); tm__1 <- tm__x; tm__1? }",
                    1,
                ),
            };
            let Some(stmts_in) = parse_stmts(src) else { continue };
            insert_block_probe(
                block,
                si,
                stmts_in,
                Family::QopNoError,
                si,
                &[si + expect_offset],
                out,
            );
            taken += 1;
        }
    }
}

/// Family 16. Adding unexpected type arguments (`<i64>` or `<'_>`) to
/// a trait bound (`TypeRef::check_trait_bound_params` via `Type::check_bound`
/// and `TypeRef::check_application`): (a) mutates any existing trait bound in a
/// lambda, typedef parameter, or impl header; (b) inserts a bounded lambda after
/// any local `trait T` declaration; (c) adds `core::Eq<i64>` or
/// `core::Collection<i64>` to a top-level generic lambda's constraints.
pub(super) fn trait_bound_args(
    root: &Expr,
    pre: &[Expr],
    cap: usize,
    out: &mut Vec<RejectProbe>,
) {
    const BUILTIN_TRAITS: [&str; 12] = [
        "Eq",
        "Ord",
        "Display",
        "Cast",
        "Collection",
        "CoreCollection",
        "Read",
        "Write",
        "Lines",
        "Close",
        "Seek",
        "Socket",
    ];
    let mut local_traits: LPooled<AHashSet<&str>> = LPooled::take();
    let mut local_types: LPooled<AHashSet<&str>> = LPooled::take();
    for e in pre {
        match &e.kind {
            ExprKind::Trait(t) => {
                local_traits.insert(t.name.as_str());
            }
            ExprKind::TypeDef(td) => {
                local_types.insert(td.name.as_str());
            }
            _ => (),
        }
    }
    let is_trait_ref = |tr: &TypeRef| {
        tr.params.is_empty()
            && Path::basename(&tr.name.0).is_some_and(|n| {
                local_traits.contains(n)
                    || (BUILTIN_TRAITS.contains(&n) && !local_types.contains(n))
            })
    };
    let add_arg = |tr: &TypeRef, hole: bool| {
        let arg = if hole { Type::Hole } else { Type::Primitive(Typ::I64.into()) };
        Type::Ref(TypArc::new(TypeRef::synthetic(
            tr.scope.clone(),
            tr.name.clone(),
            TypSlice::from_iter([arg]),
        )))
    };
    let mut taken = 0usize;
    // (a) mutate existing trait bounds in lambdas, typedefs, and impl headers
    for i in spread(pre.len()) {
        if taken >= cap {
            break;
        }
        let repl =
            match &pre[i].kind {
                ExprKind::Lambda(l) => {
                    let pos = l.constraints.iter().position(
                        |(_, tc)| matches!(tc, Type::Ref(tr) if is_trait_ref(tr)),
                    );
                    pos.map(|k| {
                        let mut cs = l.constraints.to_vec();
                        if let Type::Ref(tr) = &cs[k].1 {
                            cs[k].1 = add_arg(tr, taken % 2 == 1);
                        }
                        ExprKind::Lambda(Arc::new(LambdaExpr {
                            constraints: Arc::from_iter(cs),
                            ..(**l).clone()
                        }))
                        .to_expr(pre[i].pos)
                    })
                }
                ExprKind::TypeDef(td) => {
                    let pos = td.params.iter().position(
                        |(_, tc)| matches!(tc, Some(Type::Ref(tr)) if is_trait_ref(tr)),
                    );
                    pos.map(|k| {
                        let mut ps = td.params.to_vec();
                        if let Some(Type::Ref(tr)) = &ps[k].1 {
                            ps[k].1 = Some(add_arg(tr, false));
                        }
                        ExprKind::TypeDef(Arc::new(TypeDefExpr {
                            params: Arc::from_iter(ps),
                            ..(**td).clone()
                        }))
                        .to_expr(pre[i].pos)
                    })
                }
                ExprKind::Impl(im) => {
                    let pos = im.head.constraints.iter().position(
                        |(_, tc)| matches!(tc, Type::Ref(tr) if is_trait_ref(tr)),
                    );
                    pos.map(|k| {
                        let mut cs = im.head.constraints.to_vec();
                        if let Type::Ref(tr) = &cs[k].1 {
                            cs[k].1 = add_arg(tr, false);
                        }
                        ExprKind::Impl(Arc::new(ImplExpr {
                            head: ImplHead {
                                constraints: Arc::from_iter(cs),
                                ..im.head.clone()
                            },
                            ..(**im).clone()
                        }))
                        .to_expr(pre[i].pos)
                    })
                }
                _ => None,
            };
        let Some(repl) = repl else { continue };
        let cand = mutate::replace(root, i, &repl);
        out.extend(finish(Family::TraitBoundArgs, i, &cand, |_, pre| {
            vec![pre.get(i).and_then(span)]
        }));
        taken += 1;
    }
    let ExprKind::Block { exprs: block } = &root.kind else { return };
    // (b) bounded lambda after any local `trait T`
    for si in spread(block.len()) {
        if taken >= cap {
            break;
        }
        let ExprKind::Trait(t) = &block[si].kind else { continue };
        if si + 1 >= block.len() {
            continue;
        }
        let src = format!("let tm__0 = 'tm__a: {}<i64> |tm__x: 'tm__a| -> i64 0", t.name);
        let Some(stmts_in) = parse_stmts(&src) else { continue };
        insert_block_probe(
            block,
            si + 1,
            stmts_in,
            Family::TraitBoundArgs,
            si,
            &[si + 1],
            out,
        );
        taken += 1;
    }
    // (c) add `core::Eq<i64>` or `core::Collection<i64>` to a top-level generic lambda
    let sizes = mutate::sizes(root);
    let stmts = mutate::top_statements(root, &sizes);
    for k in spread(stmts.len()) {
        if taken >= cap {
            break;
        }
        let (si, at, stmt) = stmts[k];
        let ExprKind::Bind(b) = &stmt.kind else { continue };
        let (StructurePattern::Bind(_), None, false) =
            (&b.pattern, &b.typ, b.kind.is_rec())
        else {
            continue;
        };
        let ExprKind::Lambda(l) = &b.value.kind else { continue };
        let Some((_, tv)) = top_tvar_param(l) else { continue };
        let bad = match taken % 2 {
            0 => parser::parse_type("core::Eq<i64>").ok(),
            _ => parser::parse_type("core::Collection<i64>").ok(),
        };
        let Some(bad) = bad else { continue };
        let mut cs = l.constraints.to_vec();
        cs.push((tv.clone(), bad));
        let lambda = ExprKind::Lambda(Arc::new(LambdaExpr {
            constraints: Arc::from_iter(cs),
            ..(**l).clone()
        }))
        .to_expr_nopos();
        let cand = mutate::replace(root, at + 1, &lambda);
        out.extend(finish(Family::TraitBoundArgs, at, &cand, |back, _| {
            vec![nth_stmt(back, si).and_then(span)]
        }));
        taken += 1;
    }
}

/// Whether `t` is a constructor trait (a method signature applies `self<..>`).
fn is_hole_trait(t: &TraitExpr) -> bool {
    fn has_self_app(ty: &Type) -> bool {
        match ty {
            Type::App(c, _) => {
                matches!(&**c, Type::Param(n) if &**n == "self")
                    || matches!(&**c, Type::TVar(tv) if &*tv.name == "self")
            }
            _ => {
                let mut found = false;
                ty.for_each_child(&mut |c| found |= has_self_app(c));
                found
            }
        }
    }
    t.methods.iter().any(|m| {
        m.typ.args.iter().any(|a| has_self_app(&a.typ))
            || has_self_app(&m.typ.rtype)
            || has_self_app(&m.typ.throws)
    })
}

/// Family 17. Implementing a trait through a 2-hop alias to
/// a forbidden or foreign target (`traits::resolve_target` + `check_target`):
/// (a) mutates an existing local-trait `impl` target to a 2-hop alias to a
/// union, `Any`, or the trait itself; (b) appends a 2-hop union `impl` after a
/// local `trait`; (c) inserts a foreign orphan or non-abstract constructor-trait
/// 2-hop alias impl (`core::Collection` for `core::Transparent<'_>` or a
/// non-abstract variant ADT, or `sys::io::Close` for `sys::process::Proc`)
/// beside a top-level `type` or `mod`.
pub(super) fn alias_orphan(root: &Expr, cap: usize, out: &mut Vec<RejectProbe>) {
    let ExprKind::Block { exprs: block } = &root.kind else { return };
    let mut local_traits: LPooled<AHashSet<&str>> = LPooled::take();
    for s in block.iter() {
        if let ExprKind::Trait(t) = &s.kind
            && !t.sealed
        {
            local_traits.insert(t.name.as_str());
        }
    }
    let mut taken = 0usize;
    // (a) mutate existing local-trait impl target to 2-hop forbidden alias
    for si in spread(block.len()) {
        if taken >= cap {
            break;
        }
        let ExprKind::Impl(im) = &block[si].kind else { continue };
        if !im.head.params.is_empty() || !im.head.constraints.is_empty() {
            continue;
        }
        let tname = im.head.trait_name.to_string();
        if !local_traits.contains(tname.as_str()) {
            continue;
        }
        let holes = im.head.target.holes();
        let (alias_src, target_src) = match holes {
            0 => match taken % 3 {
                0 => (
                    "type Tm__0 = [i64, string]; type Tm__1 = Tm__0".to_string(),
                    "Tm__1",
                ),
                1 => ("type Tm__0 = Any; type Tm__1 = Tm__0".to_string(), "Tm__1"),
                _ => (format!("type Tm__0 = {tname}; type Tm__1 = Tm__0"), "Tm__1"),
            },
            1 => (
                "type Tm__0<'a> = [i64, 'a]; type Tm__1<'a> = Tm__0<'a>".to_string(),
                "Tm__1<'_>",
            ),
            _ => continue,
        };
        let Some(aliases) = parse_stmts(&alias_src) else { continue };
        let Ok(target) = parser::parse_type(target_src) else { continue };
        let shift = aliases.len();
        let new_impl = ExprKind::Impl(Arc::new(ImplExpr {
            head: ImplHead { target, ..im.head.clone() },
            ..(**im).clone()
        }))
        .to_expr(block[si].pos);
        let mut v: LPooled<Vec<Expr>> = LPooled::take();
        v.extend_from_slice(&block[..si]);
        v.extend(aliases);
        v.push(new_impl);
        v.extend_from_slice(&block[si + 1..]);
        let cand = ExprKind::Block { exprs: Arc::from_iter(v.drain(..)) }.to_expr_nopos();
        let sites: Vec<usize> = (si..=si + shift).collect();
        out.extend(finish(Family::AliasOrphan, si, &cand, |back, _| {
            sites.iter().map(|k| nth_stmt(back, *k).and_then(span)).collect()
        }));
        taken += 1;
    }
    // (b) 2-hop forbidden-target impl right after any local `trait T`
    for si in spread(block.len()) {
        if taken >= cap {
            break;
        }
        let ExprKind::Trait(t) = &block[si].kind else { continue };
        if t.sealed || !t.supers.is_empty() || si + 1 >= block.len() {
            continue;
        }
        let src = match is_hole_trait(t) {
            true => format!(
                "type Tm__0<'a> = [i64, 'a]; type Tm__1<'a> = Tm__0<'a>; \
                 impl {} for Tm__1<'_> {{}}",
                t.name
            ),
            false => format!(
                "type Tm__0 = [i64, string]; type Tm__1 = Tm__0; \
                 impl {} for Tm__1 {{}}",
                t.name
            ),
        };
        let Some(stmts_in) = parse_stmts(&src) else { continue };
        insert_block_probe(
            block,
            si + 1,
            stmts_in,
            Family::AliasOrphan,
            si,
            &[si + 3],
            out,
        );
        taken += 1;
    }
    // (c) foreign orphan 2-hop alias impl beside a top-level `type` or `mod`
    for si in spread(block.len()) {
        if taken >= cap {
            break;
        }
        let is_site =
            matches!(block[si].kind, ExprKind::TypeDef(_) | ExprKind::Module { .. })
                || matches!(&block[si].kind, ExprKind::Bind(b)
                if matches!(b.value.kind, ExprKind::Module { .. }));
        if !is_site {
            continue;
        }
        let src = match taken % 3 {
            0 => {
                "type Tm__0<'a> = core::Transparent<'a>; type Tm__1<'a> = Tm__0<'a>; \
                  impl core::Collection for Tm__1<'_> {}"
            }
            1 => {
                "type Tm__0 = sys::process::Proc; type Tm__1 = Tm__0; \
                  impl sys::io::Close for Tm__1 {}"
            }
            _ => {
                "type Tm__0<'a> = [`Tm__A('a), `Tm__B]; type Tm__1<'a> = Tm__0<'a>; \
                  impl core::Collection for Tm__1<'_> {}"
            }
        };
        let Some(stmts_in) = parse_stmts(src) else { continue };
        insert_block_probe(block, si, stmts_in, Family::AliasOrphan, si, &[si + 2], out);
        taken += 1;
    }
}

/// Rewrite one recursive `Type::Ref` to `tname` inside `ty` so a parameter
/// passed as its own formal `'a` is wrapped in `Array<'a>` (expansive recursion).
fn make_expansive(ty: &Type, tname: &str, params: &[ArcStr], done: &mut bool) -> Type {
    if *done {
        return ty.clone();
    }
    if let Type::Ref(tr) = ty
        && Path::basename(&tr.name.0) == Some(tname)
        && tr.params.len() == params.len()
        && let Some(k) = tr
            .params
            .iter()
            .enumerate()
            .position(|(j, arg)| matches!(arg, Type::Param(n) if *n == params[j]))
    {
        *done = true;
        let mut new_params: LPooled<Vec<Type>> = tr.params.iter().cloned().collect();
        new_params[k] = Type::Array(TypArc::new(new_params[k].clone()));
        return Type::Ref(TypArc::new(TypeRef::synthetic(
            tr.scope.clone(),
            tr.name.clone(),
            TypSlice::from_iter(new_params.drain(..)),
        )));
    }
    ty.cow_children(&mut |c| {
        if *done {
            return None;
        }
        let next = make_expansive(c, tname, params, done);
        (*done).then_some(next)
    })
    .unwrap_or_else(|| ty.clone())
}

/// Family 18. Non-contractive and expansive forward typedef
/// cycles (`Type::reaches_unguarded`, `typ::expansive`, `bind_sig_item`):
/// (a) wraps a recursive parameter argument in `Array<'a>` on an existing
/// recursive parametric typedef; (b) appends forward non-contractive or
/// expansive typedef pairs into an existing dynamic module's `sig`; (c) inserts
/// forward 2-hop alias non-contractive or expansive typedefs beside any
/// top-level `type`.
pub(super) fn non_contractive(
    root: &Expr,
    pre: &[Expr],
    cap: usize,
    out: &mut Vec<RejectProbe>,
) {
    let mut taken = 0usize;
    let ExprKind::Block { exprs: block } = &root.kind else { return };
    // (a) make an existing recursive parametric typedef expansive
    for si in spread(block.len()) {
        if taken >= cap {
            break;
        }
        let ExprKind::TypeDef(td) = &block[si].kind else { continue };
        if td.params.is_empty() || td.params.iter().any(|(_, c)| c.is_some()) {
            continue;
        }
        let TypeDefBody::Alias(body) = &td.body else { continue };
        let pnames: Vec<ArcStr> = td.params.iter().map(|(n, _)| n.clone()).collect();
        let mut done = false;
        let grown = make_expansive(body, td.name.as_str(), &pnames, &mut done);
        if !done {
            continue;
        }
        let mut v: LPooled<Vec<Expr>> = block.iter().cloned().collect();
        v[si] = ExprKind::TypeDef(Arc::new(TypeDefExpr {
            body: TypeDefBody::Alias(grown),
            ..(**td).clone()
        }))
        .to_expr(block[si].pos);
        let cand = ExprKind::Block { exprs: Arc::from_iter(v.drain(..)) }.to_expr_nopos();
        out.extend(finish(Family::NonContractive, si, &cand, |back, _| {
            vec![nth_stmt(back, si).and_then(span)]
        }));
        taken += 1;
    }
    // (b) inject forward non-contractive / expansive typedefs into an existing
    // dynamic module's `sig`
    for i in spread(pre.len()) {
        if taken >= cap {
            break;
        }
        let ExprKind::Module { name, value } = &pre[i].kind else { continue };
        let ModuleKind::Dynamic { sig, source } = &**value else { continue };
        let src = match taken % 2 {
            0 => "type Tm__0 = Tm__1<[i64, Tm__0]>; type Tm__1<'a> = 'a",
            _ => {
                "type Tm__0<'a> = [`Tm__N, `Tm__C(Tm__1<Array<'a>>)]; type Tm__1<'b> = Tm__0<'b>"
            }
        };
        let Some(extra) = parse_sig_items(src) else { continue };
        let mut items = sig.items.to_vec();
        items.extend(extra);
        let repl = ExprKind::Module {
            name: name.clone(),
            value: Arc::new(ModuleKind::Dynamic {
                sig: Sig { items: Arc::from_iter(items), ..sig.clone() },
                source: source.clone(),
            }),
        }
        .to_expr(pre[i].pos);
        let cand = mutate::replace(root, i, &repl);
        out.extend(finish(Family::NonContractive, i, &cand, |_, pre| {
            vec![pre.get(i).and_then(span)]
        }));
        taken += 1;
    }
    // (c) forward 2-hop alias non-contractive / expansive cycle beside any `type`
    for si in spread(block.len()) {
        if taken >= cap {
            break;
        }
        if !matches!(block[si].kind, ExprKind::TypeDef(_)) {
            continue;
        }
        let src = match taken % 2 {
            0 => "type Tm__0 = Tm__1<[i64, Tm__0]>; type Tm__1<'a> = 'a",
            _ => {
                "type Tm__0<'a> = [`Tm__N, `Tm__C(Tm__1<Array<'a>>)]; type Tm__1<'b> = Tm__0<'b>"
            }
        };
        let Some(stmts_in) = parse_stmts(src) else { continue };
        insert_block_probe(
            block,
            si,
            stmts_in,
            Family::NonContractive,
            si,
            &[si, si + 1],
            out,
        );
        taken += 1;
    }
}

/// Family 19. Abstract `Cast` soundness:
/// (a) an existing top-level 1-param `type Foo<'a> = Abstract<rep>` whose `rep`
/// mentions `'a` gets `impl Cast for Foo<fn(i64) -> i64> {}` (rep holds a
/// function after instantiation); (b) in a subject using `cast<..>` or
/// `Abstract<..>`, a concrete primitive `let v = e` (unwritten, unannotated) of
/// type `T` with disjoint primitive `U` gets a parameterized `type Tm__0<'a> =
/// Abstract<'a>` implementing `Cast` ONLY for `Tm__0<U>`, then casts `Tm__0<T>`
/// to `Tm__0<U>` or `[Tm__0<U>, null]` (`target_admits_abstract` +
/// `uncastable_source`), or attempts `impl Cast for Tm__0<fn(T) -> U> {}`.
pub(super) fn abstract_cast(
    root: &Expr,
    pre: &[Expr],
    types: &TypeMap,
    cap: usize,
    out: &mut Vec<RejectProbe>,
) {
    let ExprKind::Block { exprs: block } = &root.kind else { return };
    let mut taken = 0usize;
    // (a) existing parameterized abstract type + fn rep in Cast impl
    for si in spread(block.len()) {
        if taken >= cap {
            break;
        }
        let ExprKind::TypeDef(td) = &block[si].kind else { continue };
        if td.params.len() != 1 || td.params[0].1.is_some() || si + 1 >= block.len() {
            continue;
        }
        let TypeDefBody::Abstract(Some(rep)) = &td.body else { continue };
        if !names(rep, &td.params[0].0) {
            continue;
        }
        let src = format!("impl Cast for {}<fn(i64) -> i64> {{}}", td.name);
        let Some(stmts_in) = parse_stmts(&src) else { continue };
        insert_block_probe(
            block,
            si + 1,
            stmts_in,
            Family::AbstractCast,
            si,
            &[si + 1],
            out,
        );
        taken += 1;
    }
    // (b) cross-instantiation cast on subjects exercising `cast<..>` or `Abstract`
    let has_cast_or_abs = pre.iter().any(|e| match &e.kind {
        ExprKind::TypeCast { .. } => true,
        ExprKind::TypeDef(td) => matches!(td.body, TypeDefBody::Abstract(_)),
        _ => false,
    });
    if !has_cast_or_abs {
        return;
    }
    for si in spread(block.len()) {
        if taken >= cap {
            break;
        }
        if si + 1 >= block.len() {
            continue;
        }
        let ExprKind::Bind(b) = &block[si].kind else { continue };
        let (StructurePattern::Bind(v), None, false) =
            (&b.pattern, &b.typ, b.kind.is_rec())
        else {
            continue;
        };
        if open_init(types, block, si, &b.value) || writes(&block[si + 1..], &v.name) {
            continue;
        }
        let Some(t) = types.of(&b.value).first() else { continue };
        let Some(prim) = primitive(t) else { continue };
        let Some(u) = disjoint_prim(t) else { continue };
        let t_str = Type::Primitive(prim.into()).to_string();
        let u_str = Type::Primitive(u.into()).to_string();
        let (src, expect_offset) = match taken % 3 {
            0 => (
                format!(
                    "type Tm__0<'a> = Abstract<'a>; \
                     impl Cast for Tm__0<{u_str}> {{}}; \
                     let tm__0: Tm__0<{t_str}> = Tm__0({}); \
                     let tm__1 = cast<Tm__0<{u_str}>>(tm__0)",
                    v.name
                ),
                3,
            ),
            1 => (
                format!(
                    "type Tm__0<'a> = Abstract<'a>; \
                     impl Cast for Tm__0<{u_str}> {{}}; \
                     let tm__0: Tm__0<{t_str}> = Tm__0({}); \
                     let tm__1 = cast<[Tm__0<{u_str}>, null]>(tm__0)",
                    v.name
                ),
                3,
            ),
            _ => (
                format!(
                    "type Tm__0<'a> = Abstract<'a>; \
                     impl Cast for Tm__0<fn({t_str}) -> {u_str}> {{}}"
                ),
                1,
            ),
        };
        let Some(stmts_in) = parse_stmts(&src) else { continue };
        insert_block_probe(
            block,
            si + 1,
            stmts_in,
            Family::AbstractCast,
            si,
            &[si + 1 + expect_offset],
            out,
        );
        taken += 1;
    }
}

/// Family 20. Whole-capture (`b@ Tm__0(_)`) over a parameterized `Abstract`
/// matched against `Any` has no single type holding every instance and must be
/// refused at the select pattern.
pub(super) fn abstract_whole_capture(
    root: &Expr,
    cap: usize,
    out: &mut Vec<RejectProbe>,
) {
    let ExprKind::Block { exprs: block } = &root.kind else { return };
    let mut taken = 0usize;
    for si in spread(block.len()) {
        if taken >= cap {
            break;
        }
        if si + 1 >= block.len() {
            continue;
        }
        if !matches!(block[si].kind, ExprKind::Bind(_) | ExprKind::TypeDef(_)) {
            continue;
        }
        let src = match taken % 2 {
            0 => {
                "type Tm__B<'a> = Abstract<'a>; \
                 let tm__f = |x: Any| select x { b@ Tm__B(_) => b, _ => Tm__B(i64:0) }"
            }
            _ => {
                "type Tm__B<'a> = Abstract<'a>; \
                 let tm__x: Any = Tm__B(i64:1); \
                 let tm__r = select tm__x { b@ Tm__B(_) => b, _ => Tm__B(i64:0) }"
            }
        };
        let expect_offset = if taken % 2 == 0 { 1 } else { 2 };
        let Some(stmts_in) = parse_stmts(src) else { continue };
        insert_block_probe(
            block,
            si + 1,
            stmts_in,
            Family::AbstractWholeCapture,
            si,
            &[si + 1 + expect_offset],
            out,
        );
        taken += 1;
    }
}

/// Family 21. Partial struct pattern (`{a, ..}`) matching `Any` or an unbounded
/// rigid type variable `'t` must be refused at the select pattern.
pub(super) fn partial_struct_any(root: &Expr, cap: usize, out: &mut Vec<RejectProbe>) {
    let ExprKind::Block { exprs: block } = &root.kind else { return };
    let mut taken = 0usize;
    for si in spread(block.len()) {
        if taken >= cap {
            break;
        }
        if si + 1 >= block.len() {
            continue;
        }
        if !matches!(block[si].kind, ExprKind::Bind(_)) {
            continue;
        }
        let src = match taken % 2 {
            0 => "let tm__ps = |x: Any| select x { {a, ..} => a, _ => i64:0 }",
            _ => "let tm__ps = |x: 't| -> i64 select x { {a, ..} => a, _ => i64:0 }",
        };
        let Some(stmts_in) = parse_stmts(src) else { continue };
        insert_block_probe(
            block,
            si + 1,
            stmts_in,
            Family::PartialStructAny,
            si,
            &[si + 1],
            out,
        );
        taken += 1;
    }
}

/// Family 22. A trait method call over a union holding a type variable without
/// `NoFun` must be refused because the variable could instantiate to a
/// function type whose runtime form cannot be distinguished at dispatch.
pub(super) fn trait_union_nofun(root: &Expr, cap: usize, out: &mut Vec<RejectProbe>) {
    let ExprKind::Block { exprs: block } = &root.kind else { return };
    let mut taken = 0usize;
    for si in spread(block.len()) {
        if taken >= cap {
            break;
        }
        if si + 1 >= block.len() {
            continue;
        }
        if !matches!(block[si].kind, ExprKind::Bind(_)) {
            continue;
        }
        let (src, expect_offset) = match taken % 2 {
            0 => (
                "trait Tm__Nf { val m: fn(self) -> i64 }; \
                 impl Tm__Nf for i64 { let m = |s| s }; \
                 let tm__nf = 'a: Tm__Nf |x: ['a, i64]| Tm__Nf::m(x)",
                2,
            ),
            _ => ("let tm__nf = 'a: Display |x: ['a, i64]| Display::fmt(x)", 0),
        };
        let Some(stmts_in) = parse_stmts(src) else { continue };
        insert_block_probe(
            block,
            si + 1,
            stmts_in,
            Family::TraitUnionNoFun,
            si,
            &[si + 1 + expect_offset],
            out,
        );
        taken += 1;
    }
}
