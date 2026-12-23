use super::{
    Family, RejectProbe, TypeMap, concrete, disjoint_literal, finish, first_param,
    held_constraints, holds, names, nth_stmt, opaque, primitive, primitive_class, span,
    spread, widen,
};
use crate::{mutate, typemorph};
use ahash::AHashSet;
use arcstr::ArcStr;
use compact_str::CompactString;
use graphix_compiler::{
    TypArc,
    expr::{
        ApplyExpr, Arg, ArgKind, BinOp, BindExpr, BindKind, ConnectKind, Expr, ExprKind,
        LambdaBody, LambdaExpr, ModPath, Name, Pattern, SelectExpr, StructurePattern,
        WrittenAt, parser,
    },
    typ::{Bound, FnArgType, FnType, Mutability, Type},
};
use netidx_core::path::Path;
use netidx_value::{Typ, Value};
use triomphe::Arc;

/// Family 10. A select over a concrete scrutinee `s` of type `T` becomes
/// `select <&s or &u> { &T as r => select *r { arms }, _ => never() }`,
/// `u` a literal of a type disjoint from `T`: two references have one
/// runtime form, so no arm may tell them apart. Right site: the outer
/// select.
pub(super) fn same_form(
    root: &Expr,
    pre: &[Expr],
    types: &TypeMap,
    cap: usize,
    out: &mut Vec<RejectProbe>,
) {
    const R: &str = "tm__ref";
    let mut taken = 0usize;
    for i in spread(pre.len()) {
        if taken >= cap {
            break;
        }
        let e = &pre[i];
        let ExprKind::Select(se) = &e.kind else { continue };
        let Some(t) = types.of(&se.arg).first() else { continue };
        // a type test over a function is refused by its own rule first
        let holds_fn = holds(t, &|d| matches!(d, Type::Fn(_)));
        if !concrete(t) || opaque(t) || holds_fn || typemorph::leaks_binds(&se.arg) {
            continue;
        }
        let Some(u) = disjoint_literal(t) else { continue };
        let by_ref =
            |e: Expr| ExprKind::ByRef(Mutability::Shared, Arc::new(e)).to_expr_nopos();
        let deref = ExprKind::Deref(Arc::new(
            ExprKind::Ref { name: ModPath::from([R]) }.to_expr_nopos(),
        ))
        .to_expr_nopos();
        let inner =
            ExprKind::Select(SelectExpr { arg: Arc::new(deref), arms: se.arms.clone() })
                .to_expr_nopos();
        let test = Pattern {
            type_predicate: Some(Type::ByRef(
                Mutability::Shared,
                TypArc::new(t.resolve_tvars()),
            )),
            structure_predicate: StructurePattern::Bind(Name::from(R)),
            guard: None,
            pos: WrittenAt::NOWHERE,
            end: WrittenAt::NOWHERE,
        };
        let ignore = Pattern {
            type_predicate: None,
            structure_predicate: StructurePattern::Ignore,
            guard: None,
            pos: WrittenAt::NOWHERE,
            end: WrittenAt::NOWHERE,
        };
        let never =
            ExprKind::Never { typ: None, args: Arc::from_iter([]) }.to_expr_nopos();
        let sel = ExprKind::Select(SelectExpr {
            arg: Arc::new(widen(&by_ref((*se.arg).clone()), by_ref(u))),
            arms: Arc::from_iter([(test, inner), (ignore, never)]),
        })
        .to_expr(e.pos);
        let cand = mutate::replace(root, i, &sel);
        out.extend(finish(Family::SameForm, i, &cand, |_, pre| {
            vec![pre.get(i).and_then(span)]
        }));
        taken += 1;
    }
}

/// Family 9. A statement `let r = &mut x` over a binding `x`. (a) When a
/// later statement writes `*r <- ..`, the `&mut` becomes `&`: a write
/// needs a writable reference. Right site: the write, or a statement
/// before it that uses `r` (a call taking `&mut`). (b) When the map
/// shows `x` a concrete primitive and a later statement computes with
/// `x`, the let is annotated `&mut Any`: a writable reference is
/// invariant, so `x` is `Any`, which arithmetic refuses. Right site: the
/// let, a statement that uses `r`, or one from `x`'s own let on that reads
/// `x` or a binding built from it: `x` is an `Any` from where it is bound.
pub(super) fn references(
    root: &Expr,
    types: &TypeMap,
    cap: usize,
    out: &mut Vec<RejectProbe>,
) {
    let ExprKind::Block { exprs: stmts } = &root.kind else { return };
    let (mut writes, mut widens) = (0usize, 0usize);
    for (si, stmt) in stmts.iter().enumerate() {
        let ExprKind::Bind(b) = &stmt.kind else { continue };
        let (StructurePattern::Bind(r), None) = (&b.pattern, &b.typ) else { continue };
        let ExprKind::ByRef(Mutability::Mut, x) = &b.value.kind else { continue };
        if !matches!(x.kind, ExprKind::Ref { .. }) {
            continue;
        }
        let rebind = |typ: Option<Type>, value: Expr| {
            let mut stmts = stmts.to_vec();
            stmts[si] =
                ExprKind::Bind(Arc::new(BindExpr { typ, value, ..(**b).clone() }))
                    .to_expr(stmt.pos);
            ExprKind::Block { exprs: Arc::from_iter(stmts) }.to_expr_nopos()
        };
        let later = &stmts[si + 1..];
        let writer = later.iter().position(|s| {
            matches!(&s.kind, ExprKind::Connect { name, kind: ConnectKind::Deref, .. }
                if name.to_string() == *r.name)
        });
        if let Some(w) = writer
            && writes < cap
            && !later[..w].iter().any(|s| typemorph::binds_after(s, &r.name))
        {
            let shared =
                ExprKind::ByRef(Mutability::Shared, x.clone()).to_expr(b.value.pos);
            let cand = rebind(None, shared);
            // a use of `r` or an alias built from it before the write may need it writable too
            let mut sites = affected_stmts(&stmts[..=si + 1 + w], si, &r.name);
            sites.retain(|&k| k > si);
            if !sites.contains(&(si + 1 + w)) {
                sites.push(si + 1 + w);
            }
            out.extend(finish(Family::RefWrite, si, &cand, |back, _| {
                sites.iter().map(|k| nth_stmt(back, *k).and_then(span)).collect()
            }));
            writes += 1;
        }
        let pinned =
            types.of(x).first().is_some_and(|t| concrete(t) && primitive(t).is_some());
        let ExprKind::Ref { name: referent } = &x.kind else { continue };
        let referent = referent.to_string();
        let is_x = |e: &Expr| matches!(&e.kind, ExprKind::Ref { name } if name.to_string() == referent);
        // an arithmetic use the referent's own binding reaches
        let mut computes = false;
        for s in later {
            typemorph::for_each_reached(s, &referent, true, &mut 0, &mut |_, n| {
                computes |= matches!(&n.kind, ExprKind::BinOp { op, lhs, rhs }
                    if arith_or_compare(*op) && !comparison(*op) && (is_x(lhs) || is_x(rhs)))
            });
            if typemorph::binds_after(s, &referent) {
                break;
            }
        }
        // a referent whose uses decide its type: the annotation would decide it
        if pinned && computes && !open_init(types, stmts, si, x) && widens < cap {
            let any = Type::ByRef(Mutability::Mut, TypArc::new(Type::Any));
            let cand = rebind(Some(any), b.value.clone());
            // the reference is a `&mut Any` to whatever takes it, too
            let bound = earlier_let(stmts, si, x).map_or(si, |(j, _)| j);
            let mut sites = affected_stmts(stmts, bound, &referent);
            sites.extend(affected_stmts(stmts, si, &r.name));
            sites.sort_unstable();
            sites.dedup();
            out.extend(finish(Family::RefWiden, si, &cand, |back, _| {
                sites.iter().map(|k| nth_stmt(back, *k).and_then(span)).collect()
            }));
            widens += 1;
        }
    }
}

/// Family 11. A statement `let v = e` the map types `B<i64>`, a
/// generated module's parameterized abstract type: the let is annotated
/// `m::B<string>`. A constructed value's parameter holds its payload's
/// type, and an abstract type's parameters are invariant, whatever its
/// rep does with them. The map does not name the module:
/// it is the one whose `mkb`/`unb` the body reaches, or with several,
/// the one whose `mkb` the let calls. A value with a leaf its uses typed
/// is skipped: the annotation would decide it. Right site: the let and
/// every statement that reads its name, or the let of a binding its value
/// reads and every statement that reads that binding (one decided after
/// this let meets the annotation where its own value arrives, or where a
/// later use asks another type of it or of the annotated name).
pub(super) fn abstract_param(
    root: &Expr,
    pre: &[Expr],
    types: &TypeMap,
    cap: usize,
    out: &mut Vec<RejectProbe>,
) {
    let ExprKind::Block { exprs: stmts } = &root.kind else { return };
    let ctor_module = |e: &Expr| match &e.kind {
        ExprKind::Ref { name } => {
            let name = name.to_string();
            ["::mkb", "::unb"].iter().find_map(|s| name.strip_suffix(s).map(String::from))
        }
        _ => None,
    };
    let mut modules: Vec<String> = pre.iter().filter_map(ctor_module).collect();
    modules.sort();
    modules.dedup();
    let mut n = 0usize;
    for (si, stmt) in stmts.iter().enumerate() {
        if n >= cap {
            break;
        }
        let ExprKind::Bind(b) = &stmt.kind else { continue };
        let (StructurePattern::Bind(_), None) = (&b.pattern, &b.typ) else { continue };
        let boxed_i64 = types.of(&b.value).first().is_some_and(|t| {
            t.to_string() == "B<i64>" && matches!(t, Type::Abstract { .. })
        });
        // an annotation decides a parameter an open initializer left open
        if !boxed_i64 || open_init(types, stmts, si, &b.value) {
            continue;
        }
        let module = match &modules[..] {
            [m] => m.clone(),
            _ => match &b.value.kind {
                ExprKind::Apply(a) => match ctor_module(&a.function) {
                    Some(m) => m,
                    None => continue,
                },
                _ => continue,
            },
        };
        let Ok(widened) = parser::parse_type(&format!("{module}::B<string>")) else {
            continue;
        };
        let StructurePattern::Bind(own) = &b.pattern else { continue };
        let mut sites = affected_stmts(stmts, si, &own.name);
        // the bindings the value reads, and those theirs read: one a `?`
        // or a select still decides takes the refusal at its own let
        let mut read: Vec<(usize, &Expr)> = vec![(si, &b.value)];
        let mut met: Vec<usize> = Vec::new();
        while let Some((before, value)) = read.pop() {
            let mut found: Vec<(usize, &BindExpr)> = Vec::new();
            value.fold((), &mut |(), n| found.extend(earlier_let(stmts, before, n)));
            for (j, from) in found {
                if let StructurePattern::Bind(name) = &from.pattern
                    && !met.contains(&j)
                {
                    met.push(j);
                    sites.extend(affected_stmts(stmts, j, &name.name));
                    read.push((j, &from.value))
                }
            }
        }
        sites.sort_unstable();
        sites.dedup();
        let mut stmts = stmts.to_vec();
        stmts[si] =
            ExprKind::Bind(Arc::new(BindExpr { typ: Some(widened), ..(**b).clone() }))
                .to_expr(stmt.pos);
        let cand = ExprKind::Block { exprs: Arc::from_iter(stmts) }.to_expr_nopos();
        out.extend(finish(Family::AbstractParam, si, &cand, |back, _| {
            sites.iter().map(|k| nth_stmt(back, *k).and_then(span)).collect()
        }));
        n += 1;
    }
}

enum OpenScope<'a> {
    Block(&'a [Expr], usize),
    Names(Vec<CompactString>),
}

/// Resolve `r` to the binding in force across `scopes`: returns `Some((depth, j, bind))`
/// when it names a plain `let` in `scopes[depth]` (a `Block`), or `None` when shadowed
/// by an inner pattern/non-simple bind or unbound in `scopes`.
fn resolve_let<'a>(
    scopes: &[OpenScope<'a>],
    r: &Expr,
) -> Option<(usize, usize, &'a BindExpr)> {
    let ExprKind::Ref { name } = &typemorph::unparen(r).kind else { return None };
    let name = name.to_string();
    for (depth, scope) in scopes.iter().enumerate().rev() {
        match scope {
            OpenScope::Names(ns) => {
                if ns.iter().any(|n| n.as_str() == name) {
                    return None;
                }
            }
            OpenScope::Block(blk, idx) => {
                for (j, s) in blk[..(*idx).min(blk.len())].iter().enumerate().rev() {
                    if let ExprKind::Bind(d) = &s.kind
                        && matches!(&d.pattern, StructurePattern::Bind(n) if *n.name == name)
                    {
                        return Some((depth, j, &**d));
                    }
                    if typemorph::binds_after(s, &name) {
                        return None;
                    }
                }
            }
        }
    }
    None
}

/// Whether `value`, the initializer of a statement at `si` in `block`, is
/// over ⊥: its type a cell its uses decide, so a writer or an annotation
/// decides it rather than being refused. A call's return is decided by
/// its callee and its arguments, open through an open argument, a callee
/// whose type returns a cell no parameter holds ([`open_return`]), or a
/// callee bound to a lambda with no return type whose body is open or
/// reads an open let (a generalized return, fresh at each call; the
/// captures are typemorph's [`typemorph::open_lets`]); an unannotated let
/// read by name shares its initializer's cell; a block is its last
/// expression; an operator, a negation, a `$`/`?` or a read of a part
/// is open through an operand that is, a constructor through a part, and
/// a `$`/`?` also over a value that is only an error.
pub(crate) fn open_init(
    types: &TypeMap,
    block: &[Expr],
    si: usize,
    value: &Expr,
) -> bool {
    let mut scopes = vec![OpenScope::Block(block, si)];
    open_init_in(types, &mut scopes, value)
}

fn open_init_in<'a>(
    types: &TypeMap,
    scopes: &mut Vec<OpenScope<'a>>,
    value: &'a Expr,
) -> bool {
    if typemorph::open_value(value) {
        return true;
    }
    match &typemorph::unparen(value).kind {
        ExprKind::Apply(ap) => {
            types.open_return(&ap.function)
                || payload_read(&ap.function)
                || ap.args.iter().any(|(_, a)| open_init_in(types, scopes, a))
                || resolve_let(scopes, &ap.function).is_some_and(|(depth, j, d)| {
                    let OpenScope::Block(blk, _) = scopes[depth] else { unreachable!() };
                    match &typemorph::unparen(&d.value).kind {
                        ExprKind::Lambda(l) => {
                            l.rtype.is_none()
                                && (matches!(&l.body, LambdaBody::Expr(b)
                                    if open_body(types, d, b))
                                    || matches!(&d.pattern, StructurePattern::Bind(n)
                                        if typemorph::open_lets(&blk[..=j], Some(types))
                                            .contains_key(n.name.as_str())))
                        }
                        _ => false,
                    }
                })
        }
        ExprKind::Ref { .. } => match resolve_let(scopes, value) {
            Some((depth, j, d)) => {
                if d.typ.is_some() {
                    return false;
                }
                let OpenScope::Block(blk, _) = scopes[depth] else { unreachable!() };
                let mut inner: Vec<OpenScope<'a>> = scopes[..depth]
                    .iter()
                    .map(|s| match s {
                        OpenScope::Block(b, i) => OpenScope::Block(b, *i),
                        OpenScope::Names(ns) => OpenScope::Names(ns.clone()),
                    })
                    .collect();
                inner.push(OpenScope::Block(blk, j));
                open_init_in(types, &mut inner, &d.value)
            }
            None => types.cell(value),
        },
        ExprKind::Block { exprs } => {
            let Some(last) = exprs.last() else { return false };
            scopes.push(OpenScope::Block(exprs, exprs.len() - 1));
            let res = open_init_in(types, scopes, last);
            scopes.pop();
            res
        }
        ExprKind::Constant(_)
        | ExprKind::Lambda(_)
        | ExprKind::TypeCast { .. }
        | ExprKind::StringInterpolate { .. }
        | ExprKind::Not { .. } => false,
        ExprKind::BinOp { op, rhs, .. } if sample(*op) => {
            open_init_in(types, scopes, rhs)
        }
        ExprKind::BinOp { op, lhs, rhs } if arith_or_compare(*op) && !comparison(*op) => {
            open_init_in(types, scopes, lhs) || open_init_in(types, scopes, rhs)
        }
        // a comparison or a logical operator is a bool
        ExprKind::BinOp { .. } => false,
        // a value that is only what the operator takes off is ⊥
        ExprKind::OrNever(x) | ExprKind::Qop { arg: x, .. } => {
            open_init_in(types, scopes, x) || !types.of(x).first().is_some_and(succeeds)
        }
        ExprKind::Neg(x)
        | ExprKind::StructRef { source: x, .. }
        | ExprKind::TupleRef { source: x, .. }
        | ExprKind::ArrayRef { source: x, .. }
        | ExprKind::ArraySlice { source: x, .. }
        | ExprKind::MapRef { source: x, .. } => open_init_in(types, scopes, x),
        ExprKind::Array { args }
        | ExprKind::List { args }
        | ExprKind::Tuple { args }
        | ExprKind::Variant { args, .. } => {
            args.iter().any(|a| open_init_in(types, scopes, a))
        }
        ExprKind::Struct(st) => {
            st.args.iter().any(|(_, a)| open_init_in(types, scopes, a))
        }
        ExprKind::Select(se) => {
            !se.arms.is_empty()
                && se.arms.iter().all(|(p, b)| {
                    let mut bound = Vec::new();
                    p.structure_predicate
                        .with_names(&mut |n| bound.push(n.as_str().into()));
                    scopes.push(OpenScope::Names(bound));
                    let res = open_init_in(types, scopes, b);
                    scopes.pop();
                    res
                })
        }
        _ => types.cell(value),
    }
}

/// Whether a definition's body `b` returns what its uses decide: it is
/// open, or a `let rec`'s every branch is open or calls itself again.
fn open_body(types: &TypeMap, d: &BindExpr, b: &Expr) -> bool {
    let StructurePattern::Bind(n) = &d.pattern else { return false };
    let recurses = |e: &Expr| {
        d.kind.is_rec()
            && matches!(&typemorph::unparen(e).kind, ExprKind::Apply(ap)
                if matches!(&typemorph::unparen(&ap.function).kind,
                    ExprKind::Ref { name } if name.to_string() == *n.name))
    };
    match &typemorph::unparen(b).kind {
        ExprKind::Select(se) => {
            !se.arms.is_empty()
                && se.arms.iter().all(|(_, a)| recurses(a) || open_init(types, &[], 0, a))
        }
        _ => open_init(types, &[], 0, b),
    }
}

/// Whether `f` is a generated module's `unb`, which reads a constructed
/// abstract's payload back at its parameter: the payload only bounds the
/// parameter from below, so the uses decide the result's type.
fn payload_read(f: &Expr) -> bool {
    matches!(&typemorph::unparen(f).kind, ExprKind::Ref { name }
        if Path::basename(&name.0) == Some("unb"))
}

/// Whether `x?` or `x$` over a value of `t` may produce: they take off
/// its errors, or its null where it holds no error.
fn succeeds(t: &Type) -> bool {
    fn holds_error(t: &Type) -> bool {
        t.with_deref(|d| match d {
            Some(Type::Error(_)) => true,
            Some(Type::Set(ts)) => ts.iter().any(holds_error),
            Some(Type::Primitive(p)) => p.iter().any(|k| k == Typ::Error),
            _ => false,
        })
    }
    fn left(t: &Type, null: bool) -> bool {
        t.with_deref(|d| match d {
            None | Some(Type::Bottom | Type::Error(_)) => false,
            Some(Type::Set(ts)) => ts.iter().any(|t| left(t, null)),
            Some(Type::Primitive(p)) => {
                p.iter().any(|k| k != Typ::Error && (null || k != Typ::Null))
            }
            Some(_) => true,
        })
    }
    left(t, holds_error(t))
}

/// The last `let` of the name `r` reads among the statements of `block`
/// before `si`, with its index.
fn earlier_let<'a>(
    block: &'a [Expr],
    si: usize,
    r: &Expr,
) -> Option<(usize, &'a BindExpr)> {
    let ExprKind::Ref { name } = &typemorph::unparen(r).kind else { return None };
    let name = name.to_string();
    block[..si.min(block.len())].iter().enumerate().rev().find_map(|(j, s)| {
        match &s.kind {
            ExprKind::Bind(d)
                if {
                    let mut hit = false;
                    d.pattern.with_names(&mut |n| hit |= &**n == name);
                    hit
                } =>
            {
                Some((j, &**d))
            }
            _ => None,
        }
    })
}

/// A structure that matches any value: a bind, `_`, or an or-pattern
/// holding one.
fn catches_any(p: &StructurePattern) -> bool {
    match p {
        StructurePattern::Bind(_) | StructurePattern::Ignore => true,
        StructurePattern::Or(alts) => alts.iter().any(catches_any),
        _ => false,
    }
}

/// A comparison holds two operands of one type, so it refuses a widened
/// operand only when the other side cannot take the union too: a
/// literal. The other side may derive from the widened value (`v < v`,
/// a capture of it) or be an open cell the comparison binds.
fn comparison(op: BinOp) -> bool {
    use BinOp::*;
    matches!(op, Eq | Ne | Lt | Gt | Lte | Gte)
}

fn arith_or_compare(op: BinOp) -> bool {
    !matches!(op, BinOp::And | BinOp::Or) && !sample(op)
}

fn sample(op: BinOp) -> bool {
    matches!(op, BinOp::Sample | BinOp::StrictSample | BinOp::BankedSample)
}

/// The preorder indices of a call's arguments, `i` the call's.
fn arg_indices(i: usize, sizes: &[usize], n: usize) -> Vec<usize> {
    let mut idx = i + 1 + sizes[i + 1];
    let mut out = Vec::with_capacity(n);
    for _ in 0..n {
        out.push(idx);
        idx += sizes[idx];
    }
    out
}

/// The uses of `f` its binding at statement `si` reaches in the
/// statements after it, up to a rebinding: the calls, and the references
/// (a call's callee among them) with the statement each is in, by
/// preorder index.
fn reached_uses(
    stmts: &[(usize, usize, &Expr)],
    si: usize,
    f: &str,
) -> (Vec<usize>, Vec<(usize, usize)>) {
    let (mut calls, mut refs) = (Vec::new(), Vec::new());
    for &(k, at, later) in stmts.iter().skip(si + 1) {
        let mut idx = at;
        let mut here = Vec::new();
        uses_reached(later, f, true, &mut idx, &mut calls, &mut here);
        refs.extend(here.into_iter().map(|r| (r, k)));
        if typemorph::binds_after(later, f) {
            break;
        }
    }
    (calls, refs)
}

/// [`reached_uses`] of `f` and of every name an unannotated `let g = f`
/// forwards it under, transitively (once `f` is not generalized an alias
/// shares its cells), in preorder; and the names it travels under.
fn forwarded_uses<'a>(
    stmts: &[(usize, usize, &'a Expr)],
    si: usize,
    f: &'a str,
) -> (Vec<usize>, Vec<(usize, usize)>, Vec<&'a str>) {
    let (mut calls, mut refs, mut names) = (Vec::new(), Vec::new(), Vec::new());
    let mut todo = vec![(si, f)];
    while let Some((si, f)) = todo.pop() {
        names.push(f);
        let (c, r) = reached_uses(stmts, si, f);
        for &(_, k) in &r {
            let st: &'a Expr = stmts[k].2;
            if let ExprKind::Bind(b) = &st.kind
                && let (StructurePattern::Bind(g), None, false) =
                    (&b.pattern, &b.typ, b.kind.is_rec())
                && matches!(&typemorph::unparen(&b.value).kind,
                    ExprKind::Ref { name } if name.to_string() == f)
            {
                todo.push((k, g.as_str()));
            }
        }
        calls.extend(c);
        refs.extend(r);
    }
    calls.sort_unstable();
    refs.sort_unstable();
    (calls, refs, names)
}

/// Each argument of `ap` with its preorder index (`i` is the call's)
/// and the parameter of `ft` it meets.
fn paired<'a, 'b>(
    ft: &'a FnType,
    ap: &'b ApplyExpr,
    i: usize,
    sizes: &[usize],
) -> Vec<(usize, &'b Expr, Option<&'a FnArgType>)> {
    let mut positional = ft.args.iter().filter(|a| a.is_positional());
    ap.args
        .iter()
        .zip(arg_indices(i, sizes, ap.args.len()))
        .map(|((label, arg), at)| {
            let param = match label {
                Some(l) => ft.args.iter().find(|a| a.label() == Some(l)),
                None => positional.next(),
            };
            (at, arg, param)
        })
        .collect()
}

/// A call's callee type, when the map shows a function.
fn callee_type(types: &TypeMap, ap: &ApplyExpr) -> Option<TypArc<FnType>> {
    types.of(&ap.function).first().and_then(|t| {
        t.with_deref(|d| match d {
            Some(Type::Fn(ft)) => Some(ft.clone()),
            _ => None,
        })
    })
}

fn call(function: Arc<Expr>, args: Vec<(Option<ArcStr>, Expr)>) -> Expr {
    ExprKind::Apply(ApplyExpr { args: Arc::from_iter(args), function }).to_expr_nopos()
}

/// A first statement that fixes one of a lambda's declared variables,
/// as its value and annotation: `x + 1` for a parameter `x: 'a`, or
/// under `RigidProbe::Bottom` `x` annotated `_`, or under
/// `RigidProbe::Needs` `x + x` where the header bounds `'a` by `Any`, a
/// predicate that does not say `Number`; `f(1)` for a parameter `f:
/// fn(x: 'a) -> ..` whose `'a` is not its own quantifier.
fn rigid_probe(l: &LambdaExpr, mode: RigidProbe) -> Option<(Expr, Option<Type>)> {
    let one = || ExprKind::Constant(Value::I64(1)).to_expr_nopos();
    let name_ref = |x: &Name| {
        Arc::new(ExprKind::Ref { name: ModPath::from([x.name.as_str()]) }.to_expr_nopos())
    };
    l.args.iter().filter(|a| !a.kind.is_labeled()).find_map(|a| {
        let StructurePattern::Bind(x) = &a.pattern else { return None };
        match a.constraint.as_ref()? {
            Type::Param(name) if mode == RigidProbe::Needs => {
                let any = l
                    .constraints
                    .iter()
                    .find(|(c, _)| c == name)
                    .is_none_or(|(_, b)| matches!(b, Type::Any));
                any.then(|| {
                    (
                        ExprKind::BinOp {
                            op: BinOp::Add,
                            lhs: name_ref(x),
                            rhs: name_ref(x),
                        }
                        .to_expr_nopos(),
                        None,
                    )
                })
            }
            Type::Param(_) if mode == RigidProbe::Bottom => {
                Some(((*name_ref(x)).clone(), Some(Type::Bottom)))
            }
            Type::Param(_) => Some((
                ExprKind::BinOp {
                    op: BinOp::Add,
                    lhs: name_ref(x),
                    rhs: Arc::new(one()),
                }
                .to_expr_nopos(),
                None,
            )),
            Type::Fn(ft)
                if ft.vargs.is_none()
                    && ft.args.len() == 1
                    && ft.args[0].is_positional()
                    && matches!(&ft.args[0].typ, Type::Param(name)
                        if !ft.quantifiers.contains(name)) =>
            {
                Some((call(name_ref(x), vec![(None, one())]), None))
            }
            _ => None,
        }
    })
}

/// What [`rigid_probe`] does to a declared variable.
#[derive(Clone, Copy, PartialEq, Eq)]
enum RigidProbe {
    Added,
    Bottom,
    Needs,
}

/// Family 2. A lambda with a parameter over a declared variable `'a`
/// gets a first statement fixing `'a` to `i64` or to `_`, or asking more
/// of one bounded `Any` or written bare than that says ([`rigid_probe`],
/// in turn): a def's declared variables are rigid in its body, so `'a`
/// can become neither, and its body adds no bound to it. Right site: the
/// definition.
pub(super) fn rigid_var(root: &Expr, cap: usize, out: &mut Vec<RejectProbe>) {
    with_first_statement(root, cap, Family::RigidVar, out, |l, taken| {
        rigid_probe(
            l,
            match taken % 3 {
                0 => RigidProbe::Added,
                1 => RigidProbe::Bottom,
                _ => RigidProbe::Needs,
            },
        )
    })
}

/// Each top-level `let` of a lambda `probe` gives a first statement for
/// (its value and annotation, bound to `tm__0`), as a `family` mutant,
/// up to `cap`; `probe` is told how many were taken.
fn with_first_statement(
    root: &Expr,
    cap: usize,
    family: Family,
    out: &mut Vec<RejectProbe>,
    probe: impl Fn(&LambdaExpr, usize) -> Option<(Expr, Option<Type>)>,
) {
    let sizes = mutate::sizes(root);
    let stmts = mutate::top_statements(root, &sizes);
    let mut taken = 0usize;
    for k in spread(stmts.len()) {
        let (si, at, stmt) = stmts[k];
        if taken >= cap {
            break;
        }
        let ExprKind::Bind(b) = &stmt.kind else { continue };
        let ExprKind::Lambda(l) = &b.value.kind else { continue };
        let LambdaBody::Expr(body) = &l.body else { continue };
        let Some((test, typ)) = probe(l, taken) else { continue };
        let body = ExprKind::Block {
            exprs: Arc::from_iter([
                ExprKind::Bind(Arc::new(BindExpr {
                    kind: BindKind::Plain,
                    pattern: StructurePattern::Bind(Name::from("tm__0")),
                    typ,
                    value: test,
                }))
                .to_expr_nopos(),
                body.clone(),
            ]),
        }
        .to_expr_nopos();
        let lambda = ExprKind::Lambda(Arc::new(LambdaExpr {
            body: LambdaBody::Expr(body),
            ..(**l).clone()
        }))
        .to_expr_nopos();
        let cand = mutate::replace(root, at + 1, &lambda);
        out.extend(finish(family, at, &cand, |back, _| {
            vec![nth_stmt(back, si).and_then(span)]
        }));
        taken += 1;
    }
}

/// Family 3. A call whose callee declares a positional parameter over a
/// variable its header bounds by a class of primitives (`'a: Number`),
/// the argument there a concrete primitive, gets that argument replaced
/// by a literal the bound does not hold: a variable is within its bound
/// at every call, however its arguments widen it. Where two parameters
/// are of one such variable the second is replaced, the first then giving
/// the variable a type. A call where another argument of the variable has
/// a type its uses decide (`open_init`) is skipped. Right site: the call.
pub(super) fn shared_var(
    root: &Expr,
    pre: &[Expr],
    types: &TypeMap,
    cap: usize,
    out: &mut Vec<RejectProbe>,
) {
    let sizes = mutate::sizes(root);
    let block: &[Expr] = match &root.kind {
        ExprKind::Block { exprs } => exprs,
        _ => &[],
    };
    let stmts = mutate::top_statements(root, &sizes);
    let mut taken = 0usize;
    for i in spread(pre.len()) {
        if taken >= cap {
            break;
        }
        let e = &pre[i];
        let ExprKind::Apply(ap) = &e.kind else { continue };
        if ap.args.iter().any(|(l, _)| l.is_some()) {
            continue;
        }
        let Some(ft) = types.declared(&ap.function) else { continue };
        let params: Vec<&Type> =
            ft.args.iter().filter(|a| a.is_positional()).map(|a| &a.typ).collect();
        if params.len() != ap.args.len() {
            continue;
        }
        // A call inside the callee's own `let rec` definition can alter or
        // bypass an inferred parameter bound when an argument is replaced;
        // only a header-declared bound holds independently of the body.
        let self_rec = match &typemorph::unparen(&ap.function).kind {
            ExprKind::Ref { name } => {
                let cname = name.to_string();
                (0..i).any(|j| {
                    i < j + sizes[j]
                        && matches!(&pre[j].kind, ExprKind::Bind(b) if b.kind.is_rec())
                        && typemorph::binds(&pre[j], &cname)
                })
            }
            _ => false,
        };
        let same = |a: &Type, b: &Type| match (a, b) {
            (Type::TVar(x), Type::TVar(y)) => x.same_cell(y),
            (Type::Scheme(x), Type::Scheme(y)) => x.same_scheme(y),
            _ => false,
        };
        let bound = |t: &Type| match t {
            Type::TVar(tv) if !tv.is_bound() => {
                let bounds = if self_rec { tv.cell_declared() } else { tv.cell_above() };
                bounds.iter().find(|c| primitive_class(c)).cloned()
            }
            Type::Scheme(sr) => {
                let bounds = if self_rec { sr.declared() } else { sr.bounds() };
                bounds.iter().find(|c| primitive_class(c)).cloned()
            }
            _ => None,
        };
        let bounded = |k: &usize| bound(params[*k]).is_some();
        let second = (0..params.len()).find_map(|a| {
            ((a + 1)..params.len()).find(|b| same(params[a], params[*b]) && bounded(b))
        });
        let Some(replaced) = second.or_else(|| (0..params.len()).find(bounded)) else {
            continue;
        };
        let si = stmts
            .iter()
            .find(|(_, at, _)| (*at..*at + sizes[*at]).contains(&i))
            .map_or(0, |(si, ..)| *si);
        // every other argument of the variable must be decided
        let decided = (0..params.len())
            .filter(|c| *c != replaced && same(params[replaced], params[*c]))
            .all(|c| {
                let arg = &ap.args[c].1;
                !open_init(types, block, si, arg)
                    && types.of(arg).first().is_some_and(|t| concrete(t))
            });
        if !decided {
            continue;
        }
        let u = match bound(params[replaced]) {
            Some(b @ Type::Primitive(_)) => match disjoint_literal(&b) {
                Some(u) => u,
                None => continue,
            },
            _ => ExprKind::Constant(Value::String(ArcStr::from("tm"))).to_expr_nopos(),
        };
        let at = arg_indices(i, &sizes, ap.args.len())[replaced];
        let cand = mutate::replace(root, at, &u);
        out.extend(finish(Family::SharedVar, i, &cand, |_, pre| {
            vec![pre.get(i).and_then(span)]
        }));
        taken += 1;
    }
}

/// Whether an argument of the call is no value: such a call is never
/// made, and a seq, which gathers a call's arguments into one value and
/// selects over it, checks nothing of the others.
fn never_made(types: &TypeMap, ap: &ApplyExpr) -> bool {
    ap.args.iter().any(|(_, a)| {
        matches!(typemorph::unparen(a).kind, ExprKind::Never { .. })
            || types.of(a).first().is_some_and(|t| matches!(t, Type::Bottom))
    })
}

/// Family 8. A call argument whose parameter is `'a: Function` (a builtin
/// that wraps a function) replaced by a literal, or by a function with a
/// defaulted label: the bound admits only a function type a generated call
/// passes every argument of (`Type::function_holds`). Right site: the call,
/// one that is made ([`never_made`]).
pub(super) fn function_bound(
    root: &Expr,
    pre: &[Expr],
    types: &TypeMap,
    cap: usize,
    out: &mut Vec<RejectProbe>,
) {
    let bounded = |t: &Type| match t {
        Type::TVar(tv) => {
            tv.cell_above().iter().any(|c| matches!(c, Type::Bound(Bound::Function)))
        }
        Type::Scheme(sr) => {
            sr.bounds().iter().any(|c| matches!(c, Type::Bound(Bound::Function)))
        }
        _ => false,
    };
    let sizes = mutate::sizes(root);
    let mut taken = 0usize;
    for i in spread(pre.len()) {
        if taken >= cap {
            break;
        }
        let e = &pre[i];
        let ExprKind::Apply(ap) = &e.kind else { continue };
        if never_made(types, ap) {
            continue;
        }
        let ft = types.declared(&ap.function).or_else(|| callee_type(types, ap));
        let Some(ft) = ft else { continue };
        let found = paired(&ft, ap, i, &sizes).into_iter().find(|(_, arg, param)| {
            !typemorph::leaks_binds(arg) && param.is_some_and(|p| bounded(&p.typ))
        });
        let Some((at, _, _)) = found else { continue };
        let lit = ExprKind::Constant(Value::I64(1)).to_expr_nopos();
        let defaulted = parser::parse_one("|#d: i64 = 0| d").expect("a lambda");
        for arg in [lit, defaulted] {
            let cand = mutate::replace(root, at, &arg);
            out.extend(finish(Family::FunctionBound, i, &cand, |_, pre| {
                vec![pre.get(i).and_then(span)]
            }));
        }
        taken += 1;
    }
}

/// Family 7. At a call whose callee's labels the map shows: a label the
/// callee lacks, or a required label dropped (the call must name every
/// required label and no other). And a labeled lambda passed as a value
/// where the expected function type omits a defaulted label or keeps it
/// optional loses the default: the value then requires what the expected
/// type lets a caller omit (`fntyp.rs::align`). The expected type is one
/// the callee declares: a parameter typed by a variable, or by nothing,
/// takes the argument's own type and expects nothing of it. Right site:
/// the call, or for the default, the definition and every statement
/// using the lambda.
pub(super) fn labels(
    root: &Expr,
    pre: &[Expr],
    types: &TypeMap,
    cap: usize,
    out: &mut Vec<RejectProbe>,
) {
    let sizes = mutate::sizes(root);
    let (mut unknown, mut dropped) = (0usize, 0usize);
    for i in spread(pre.len()) {
        let e = &pre[i];
        let ExprKind::Apply(ap) = &e.kind else { continue };
        let Some(ft) = callee_type(types, ap) else { continue };
        if !ft.args.iter().any(|a| a.label().is_some()) {
            continue;
        }
        if unknown < cap {
            let mut args = ap.args.to_vec();
            let lit = ExprKind::Constant(Value::I64(1)).to_expr_nopos();
            args.insert(0, (Some(ArcStr::from("tm__0")), lit));
            let cand = mutate::replace(root, i, &call(ap.function.clone(), args));
            out.extend(finish(Family::LabelUnknown, i, &cand, |_, pre| {
                vec![pre.get(i).and_then(span)]
            }));
            unknown += 1;
        }
        // an argument that binds outward takes a name the rest reads
        let required = ap.args.iter().position(|(l, e)| {
            !typemorph::leaks_binds(e)
                && l.as_ref().is_some_and(|l| {
                    ft.args.iter().any(|a| a.label() == Some(l) && !a.has_default())
                })
        });
        if dropped < cap
            && let Some(j) = required
        {
            let mut args = ap.args.to_vec();
            args.remove(j);
            let cand = mutate::replace(root, i, &call(ap.function.clone(), args));
            out.extend(finish(Family::LabelMissing, i, &cand, |_, pre| {
                vec![pre.get(i).and_then(span)]
            }));
            dropped += 1;
        }
    }
    labels_default(root, pre, types, &sizes, cap, out);
}

/// The default half of family 7 (see [`labels`]): a defaulted lambda that a
/// direct call (or alias call) invokes omitting the label loses its default,
/// making the label required and refusing the call that omits it.
fn labels_default(
    root: &Expr,
    pre: &[Expr],
    _types: &TypeMap,
    sizes: &[usize],
    cap: usize,
    out: &mut Vec<RejectProbe>,
) {
    let ExprKind::Block { exprs: block } = &root.kind else { return };
    let stmts = mutate::top_statements(root, sizes);
    let mut taken = 0usize;
    for k in spread(stmts.len()) {
        let (si, at, stmt) = stmts[k];
        if taken >= cap {
            break;
        }
        let ExprKind::Bind(b) = &stmt.kind else { continue };
        let (StructurePattern::Bind(f), ExprKind::Lambda(l)) =
            (&b.pattern, &b.value.kind)
        else {
            continue;
        };
        let (calls, _, _) = forwarded_uses(&stmts, si, f);
        if calls.is_empty() {
            continue;
        }
        // a defaulted label that at least one direct call omits
        let Some(k) = l.args.iter().position(|a| {
            matches!((&a.kind, &a.pattern), (ArgKind::Defaulted(_), StructurePattern::Bind(n))
                if calls.iter().any(|&c| {
                    matches!(&pre[c].kind, ExprKind::Apply(ap)
                        if !ap.args.iter().any(|(lbl, _)| lbl.as_deref() == Some(n.name.as_str())))
                }))
        }) else {
            continue;
        };
        let mut args = l.args.to_vec();
        args[k].kind = ArgKind::Labeled;
        let lambda = ExprKind::Lambda(Arc::new(LambdaExpr {
            args: Arc::from_iter(args),
            ..(**l).clone()
        }))
        .to_expr_nopos();
        let cand = mutate::replace(root, at + 1, &lambda);
        let sites = affected_stmts(block, si, &f.name);
        out.extend(finish(Family::LabelDefault, at, &cand, |back, _| {
            sites.iter().map(|k| nth_stmt(back, *k).and_then(span)).collect()
        }));
        taken += 1;
    }
}

/// Family 4. A value directly under a rigid consumer is widened by a
/// literal of a type its own does not relate to: an arithmetic operand
/// or a comparison operand opposite a literal (exactly one type, each
/// containing the other), a field read's source (a union with a non-struct is refused), or an
/// argument whose parameter is concretely typed (containment) and not
/// inferred, by a literal outside the parameter's type.
pub(super) fn widen_consumer(
    root: &Expr,
    pre: &[Expr],
    types: &TypeMap,
    modules: &[&str],
    cap: usize,
    out: &mut Vec<RejectProbe>,
) {
    let sizes = mutate::sizes(root);
    let block: &[Expr] = match &root.kind {
        ExprKind::Block { exprs } => exprs,
        _ => &[],
    };
    // A callee's parameter may be a cell shared with the environment
    // (`|y| z <- y` over `let z = never()`), which a call widens rather
    // than refuses. A call is a consumer only through a package's module
    // path (never the subject's own modules), a builtin the body does not
    // rebind, or a let-bound lambda literal whose every parameter is
    // annotated with no type variable (a call widens a variable too); any
    // other name the body binds, by any form, may be such a lambda (an
    // alias, a destructured element, an import).
    let mut untyped: AHashSet<&str> = AHashSet::default();
    let mut binds_any = false;
    for e in pre {
        if let ExprKind::Bind(b) = &e.kind
            && let StructurePattern::Bind(_) = &b.pattern
            && let ExprKind::Lambda(l) = &typemorph::unparen(&b.value).kind
            && l.args.iter().all(|a| a.constraint.as_ref().is_some_and(Type::tvar_free))
        {
            continue;
        }
        typemorph::each_bound(e, &mut |n| match n {
            Some(n) => {
                untyped.insert(n);
            }
            None => binds_any = true,
        });
    }
    let consumer_callee = |f: &Expr| match &typemorph::unparen(f).kind {
        ExprKind::Ref { name } => {
            let name = name.to_string();
            match name.split_once("::") {
                Some((m, _)) => !modules.contains(&m),
                None => !binds_any && !untyped.contains(name.as_str()),
            }
        }
        _ => false,
    };
    let mut taken = 0usize;
    for i in spread(pre.len()) {
        if taken >= cap {
            break;
        }
        let e = &pre[i];
        // the consumer's own type, where it is wider than the value's (a
        // parameter): the widening literal must lie outside it
        let mut beside: Vec<usize> = Vec::new();
        let target: Option<(usize, &Expr, Option<Type>)> = match &e.kind {
            // a comparison is no consumer: the widened operand's type
            // holds the other's
            ExprKind::BinOp { op, lhs, rhs }
                if arith_or_compare(*op) && !comparison(*op) =>
            {
                // the operands are one type: the other's written binding
                // meets the literal's too
                beside = written_readers(block, rhs);
                Some((i + 1, &**lhs, None))
            }
            ExprKind::StructRef { source, .. } => {
                let is_struct = types.of(source).first().is_some_and(|t| {
                    t.with_deref(|d| matches!(d, Some(Type::Struct(_))))
                });
                is_struct.then(|| (i + 1, &**source, None))
            }
            // a callee whose type its uses decided (a monomorphic value's
            // cell) has the parameter this very call gave it
            ExprKind::Apply(ap) if types.cell(&ap.function) => None,
            ExprKind::Apply(ap) if !consumer_callee(&ap.function) => None,
            ExprKind::Apply(ap) if never_made(types, ap) => None,
            ExprKind::Apply(ap) => {
                // the first argument whose parameter is declared a concrete
                // primitive: one over a variable widens with its argument
                let ft = types.declared(&ap.function).or_else(|| callee_type(types, ap));
                let Some(ft) = ft else { continue };
                paired(&ft, ap, i, &sizes).into_iter().find_map(|(at, arg, param)| {
                    let p = param?;
                    (concrete(&p.typ)
                        && p.typ.with_deref(|d| matches!(d, Some(Type::Primitive(_)))))
                    .then(|| (at, arg, Some(p.typ.clone())))
                })
            }
            _ => None,
        };
        let Some((at, value, consumer)) = target else { continue };
        if typemorph::leaks_binds(value) {
            continue;
        }
        let Some(t) = types.of(value).first() else { continue };
        if !concrete(t) {
            continue;
        }
        let Some(u) = disjoint_literal(consumer.as_ref().unwrap_or(t)) else { continue };
        let cand = mutate::replace(root, at, &widen(value, u));
        // the consumer keeps its index: what changed comes after it
        out.extend(finish(Family::WidenConsumer, i, &cand, |back, pre| {
            let beside = beside.iter().map(|k| nth_stmt(back, *k).and_then(span));
            [pre.get(i).and_then(span)].into_iter().chain(beside).collect()
        }));
        taken += 1;
    }
}

/// Family 6. An unannotated `let v = e` over a primitive, where a later
/// use pins `v` by a literal (`v + 1`, `v == 1`), gets an initializer of
/// a type `e`'s does not relate to: the use then conflicts. Where the
/// use is arithmetic it gets a writer of such a type too: the write
/// widens `v` to hold both, and arithmetic takes one numeric type (a
/// comparison takes the wider `v`).
pub(super) fn retype(
    root: &Expr,
    pre: &[Expr],
    types: &TypeMap,
    cap: usize,
    out: &mut Vec<RejectProbe>,
) {
    let ExprKind::Block { exprs: block } = &root.kind else { return };
    let sizes = mutate::sizes(root);
    let stmts = mutate::top_statements(root, &sizes);
    let mut taken = 0usize;
    for k in spread(stmts.len()) {
        let (si, at, stmt) = stmts[k];
        if taken >= cap {
            break;
        }
        let ExprKind::Bind(b) = &stmt.kind else { continue };
        let (StructurePattern::Bind(v), None, false) =
            (&b.pattern, &b.typ, b.kind.is_rec())
        else {
            continue;
        };
        // a let over ⊥ (its type a cell the first use decides) takes a
        // writer's type rather than refusing it
        if matches!(b.value.kind, ExprKind::Lambda(_))
            || open_init(types, block, si, &b.value)
        {
            continue;
        }
        let Some(t) = types.of(&b.value).first() else { continue };
        if !concrete(t) || !t.with_deref(|d| matches!(d, Some(Type::Primitive(_)))) {
            continue;
        }
        let Some(u) = disjoint_literal(t) else { continue };
        let (_, refs) = reached_uses(&stmts, si, v);
        let pinned = pre.iter().enumerate().find_map(|(j, n)| {
            let ExprKind::BinOp { op, lhs, rhs } = &n.kind else { return None };
            let op = *op;
            let is_v = |e: &Expr| matches!(&e.kind, ExprKind::Ref { name } if name.to_string() == **v);
            let lit = |e: &Expr| matches!(e.kind, ExprKind::Constant(_));
            let use_at = match (is_v(lhs), is_v(rhs)) {
                (true, false) if lit(rhs) => j + 1,
                (false, true) if lit(lhs) => j + 1 + sizes[j + 1],
                _ => return None,
            };
            (arith_or_compare(op) && refs.iter().any(|(r, _)| *r == use_at))
                .then_some((j, op))
        });
        let Some((j, op)) = pinned else { continue };
        // a write widens `v` to hold the new initializer too, and a
        // comparison takes the wider `v`
        if comparison(op) && writes(&block[si + 1..], v) {
            continue;
        }
        let mut emitted = false;
        // a writer right after the let
        if !comparison(op) {
            let write = ExprKind::Connect {
                name: ModPath::from([v.name.as_str()]),
                at: WrittenAt::NOWHERE,
                value: Arc::new(u.clone()),
                kind: ConnectKind::Direct,
            }
            .to_expr_nopos();
            let mut with_writer: Vec<Expr> = block.to_vec();
            with_writer[si] = ExprKind::Bind(Arc::new(BindExpr {
                kind: BindKind::Mut,
                ..(**b).clone()
            }))
            .to_expr(block[si].pos);
            with_writer.insert(si + 1, write);
            let sites = affected_stmts(&with_writer, si, v);
            let cand =
                ExprKind::Block { exprs: Arc::from_iter(with_writer) }.to_expr_nopos();
            out.extend(finish(Family::Retype, at, &cand, |back, _| {
                sites.iter().map(|k| nth_stmt(back, *k).and_then(span)).collect()
            }));
            emitted = true;
        }
        // Replacing `b.value` drops any type-pinning use it made of an
        // earlier open binding, letting that binding fail before `v`'s use.
        let open_before = typemorph::open_lets(&block[..si], Some(types));
        let drops_open = typemorph::leaks_binds(&b.value)
            || typemorph::stmt_names(&b.value)
                .refs
                .iter()
                .any(|r| open_before.contains_key(r));
        if !drops_open {
            // the initializer retyped
            let cand = mutate::replace(root, at + 1, &u);
            let sites = affected_stmts(block, si, v);
            out.extend(finish(Family::Retype, j, &cand, |back, _| {
                sites.iter().map(|k| nth_stmt(back, *k).and_then(span)).collect()
            }));
            emitted = true;
        }
        if emitted {
            taken += 1;
        }
    }
}

/// Root binding name of a place or parenthesized reference expression
/// (`v`, `(v)`, `v.f`, `v[0]`, `v{"k"}`, `v.0`).
fn place_root_name(mut e: &Expr) -> Option<String> {
    loop {
        e = typemorph::unparen(e);
        match &e.kind {
            ExprKind::Ref { name } => return Some(name.to_string()),
            ExprKind::StructRef { source, .. }
            | ExprKind::TupleRef { source, .. }
            | ExprKind::ArrayRef { source, .. }
            | ExprKind::MapRef { source, .. } => e = source,
            _ => return None,
        }
    }
}

/// Whether a statement of `stmts` writes `v`: a connect to it, or a `&mut`
/// of it (through grouping parens or place projections).
pub(crate) fn writes(stmts: &[Expr], v: &str) -> bool {
    stmts.iter().any(|s| {
        s.fold(false, &mut |m, n| {
            m || match &n.kind {
                ExprKind::Connect { name, kind: ConnectKind::Direct, .. } => {
                    name.to_string() == v
                }
                ExprKind::ByRef(Mutability::Mut, x) => {
                    place_root_name(x).as_deref() == Some(v)
                }
                _ => false,
            }
        })
    })
}

fn is_arith_op(op: BinOp) -> bool {
    matches!(
        op,
        BinOp::Add
            | BinOp::Sub
            | BinOp::Mul
            | BinOp::Div
            | BinOp::Mod
            | BinOp::CheckedAdd
            | BinOp::CheckedSub
            | BinOp::CheckedMul
            | BinOp::CheckedDiv
            | BinOp::CheckedMod
    )
}

fn arith_refs<'a>(e: &'a Expr, out: &mut Vec<&'a Expr>) {
    match &typemorph::unparen(e).kind {
        ExprKind::Ref { .. } => out.push(e),
        ExprKind::BinOp { op, lhs, rhs } if is_arith_op(*op) => {
            arith_refs(lhs, out);
            arith_refs(rhs, out);
        }
        _ => (),
    }
}

/// The statement `si` (a `let v = ..`) and every later one that reads or
/// writes `v` (until a statement binds the name to a value not built from
/// it; one that may, a module, hides nothing for sure), a `let` built
/// from it, or what a connect or arithmetic op (`same_by_bounds`) anywhere in
/// such a statement relates to it: a change to `v`'s type meets all of them,
/// and the checker reports whichever it reaches first.
fn affected_stmts(stmts: &[Expr], si: usize, v: &str) -> Vec<usize> {
    let mut sites = vec![si];
    let mut seen_lets: Vec<usize> = vec![si];
    let mut todo: Vec<(usize, CompactString)> = vec![(si, v.into())];
    while let Some((start, seed)) = todo.pop() {
        let mut affected: Vec<CompactString> = vec![seed];
        for (k, later) in stmts.iter().enumerate().skip(start + 1) {
            let mentions = later.fold(false, &mut |m, n| {
                m || matches!(&n.kind, ExprKind::Ref { name } | ExprKind::Connect { name, .. }
                    if affected.iter().any(|a| name.to_string() == **a))
            });
            // a let or a use binds for the statements after it (a lambda's
            // parameter and an arm's name bind inside their own expression):
            // a name it binds to a value not built from these is another's
            if !mentions && matches!(later.kind, ExprKind::Bind(_) | ExprKind::Use { .. })
            {
                typemorph::each_bound(later, &mut |b| {
                    if let Some(b) = b {
                        affected.retain(|a| **a != *b)
                    }
                });
                if affected.is_empty() {
                    break;
                }
            }
            if mentions {
                sites.push(k);
                if let ExprKind::Bind(lb) = &later.kind {
                    lb.pattern.with_names(&mut |n| {
                        let name: CompactString = n.as_str().into();
                        if !affected.contains(&name) {
                            affected.push(name);
                        }
                    })
                }
                let mut related: Vec<CompactString> = Vec::new();
                let mut peer_lets: Vec<(usize, CompactString)> = Vec::new();
                later.fold((), &mut |(), n| match &n.kind {
                    ExprKind::Connect { name, value, .. } => {
                        let mut names: Vec<CompactString> = vec![name.to_string().into()];
                        value.fold((), &mut |(), n| {
                            if let ExprKind::Ref { name } = &n.kind {
                                names.push(name.to_string().into())
                            }
                        });
                        if names.iter().any(|n| affected.contains(n)) {
                            related.extend(names)
                        }
                    }
                    ExprKind::BinOp { op, lhs, rhs } if is_arith_op(*op) => {
                        let mut refs: Vec<&Expr> = Vec::new();
                        arith_refs(lhs, &mut refs);
                        arith_refs(rhs, &mut refs);
                        let names: Vec<CompactString> = refs
                            .iter()
                            .filter_map(|e| match &typemorph::unparen(e).kind {
                                ExprKind::Ref { name } => Some(name.to_string().into()),
                                _ => None,
                            })
                            .collect();
                        if names.iter().any(|n| affected.contains(n)) {
                            related.extend(names);
                            for p in refs {
                                if let Some((j, from)) = earlier_let(stmts, k, p)
                                    && let StructurePattern::Bind(pn) = &from.pattern
                                {
                                    peer_lets.push((j, pn.name.as_str().into()));
                                }
                            }
                        }
                    }
                    _ => (),
                });
                for (j, name) in peer_lets {
                    if !seen_lets.contains(&j) {
                        seen_lets.push(j);
                        sites.push(j);
                        todo.push((j, name));
                    }
                }
                for r in related {
                    if !affected.contains(&r) {
                        affected.push(r);
                    }
                }
            }
        }
    }
    sites.sort_unstable();
    sites.dedup();
    sites
}

/// The statements of `block` that name a binding something writes (a
/// connect's target, a `&mut`'s referent) which `e` reads. Such a binding
/// is one cell: a type that meets it in `e` reaches every statement that
/// reads it, and the checker reports whichever refuses first.
fn written_readers(block: &[Expr], e: &Expr) -> Vec<usize> {
    let read = |n: &Expr| match &n.kind {
        ExprKind::Ref { name } => Some(name.to_string()),
        _ => None,
    };
    let mut written: Vec<String> = Vec::new();
    for s in block {
        s.fold((), &mut |(), n| match &n.kind {
            ExprKind::Connect { name, .. } => written.push(name.to_string()),
            ExprKind::ByRef(Mutability::Mut, x) => written.extend(place_root_name(x)),
            _ => (),
        })
    }
    let reads = e.fold(Vec::new(), &mut |mut names: Vec<String>, n| {
        names.extend(read(n).filter(|x| written.contains(x)));
        names
    });
    let names = |s: &Expr| {
        s.fold(false, &mut |m, n| {
            m || read(n).is_some_and(|x| reads.contains(&x))
                || matches!(&n.kind, ExprKind::Connect { name, .. }
                    if reads.contains(&name.to_string()))
        })
    };
    (0..block.len()).filter(|k| names(&block[*k])).collect()
}

/// Family 4 through a `let` (the hop, its own id): an unannotated `let w = e` over a
/// concrete type whose variable a reached use puts directly under an
/// arithmetic operator or a field read gets `e` widened.
/// An unannotated `let` takes its initializer's type, so `w` carries the
/// union to the consumer. Right site: the let and every statement `w`'s
/// new type meets.
pub(super) fn widen_through_let(
    root: &Expr,
    pre: &[Expr],
    types: &TypeMap,
    cap: usize,
    out: &mut Vec<RejectProbe>,
) {
    let ExprKind::Block { exprs: block } = &root.kind else { return };
    let sizes = mutate::sizes(root);
    let stmts = mutate::top_statements(root, &sizes);
    let mut taken = 0usize;
    for k in spread(stmts.len()) {
        let (si, at, stmt) = stmts[k];
        if taken >= cap {
            break;
        }
        let ExprKind::Bind(b) = &stmt.kind else { continue };
        let (StructurePattern::Bind(w), None, false) =
            (&b.pattern, &b.typ, b.kind.is_rec())
        else {
            continue;
        };
        if matches!(b.value.kind, ExprKind::Lambda(_))
            || open_init(types, block, si, &b.value)
        {
            continue;
        }
        let Some(t) = types.of(&b.value).first() else { continue };
        if !concrete(t) {
            continue;
        }
        let Some(u) = disjoint_literal(t) else { continue };
        let (_, refs) = reached_uses(&stmts, si, w);
        let refs: Vec<usize> = refs.into_iter().map(|(r, _)| r).collect();
        let struct_t = t.with_deref(|d| matches!(d, Some(Type::Struct(_))));
        let consumed = pre.iter().enumerate().any(|(j, n)| match &n.kind {
            ExprKind::BinOp { op, .. } if arith_or_compare(*op) && !comparison(*op) => {
                refs.contains(&(j + 1)) || refs.contains(&(j + 1 + sizes[j + 1]))
            }
            ExprKind::StructRef { .. } => struct_t && refs.contains(&(j + 1)),
            _ => false,
        });
        if !consumed {
            continue;
        }
        if typemorph::leaks_binds(&b.value) {
            continue;
        }
        let cand = mutate::replace(root, at + 1, &widen(&b.value, u));
        let mut sites = affected_stmts(block, si, w);
        let beside: Vec<usize> =
            sites.iter().flat_map(|k| written_readers(block, &block[*k])).collect();
        sites.extend(beside);
        sites.sort_unstable();
        sites.dedup();
        out.extend(finish(Family::WidenHop, at, &cand, |back, _| {
            sites.iter().map(|k| nth_stmt(back, *k).and_then(span)).collect()
        }));
        taken += 1;
    }
}

/// Family 1. A generalized lambda (`let f = |..| ..`) used at two uses
/// whose instances take different primitive first parameters is routed
/// through a `let mut` binding written with a narrower lambda: a mutable
/// binding is one instance, which `f` forwards, so the two uses meet in it
/// and cannot both hold; an alias `let g = f` forwards the binding, and its
/// value uses are among them.
pub(super) fn mono_reuse(
    root: &Expr,
    pre: &[Expr],
    types: &TypeMap,
    cap: usize,
    out: &mut Vec<RejectProbe>,
) {
    let ExprKind::Block { exprs: block } = &root.kind else { return };
    let sizes = mutate::sizes(root);
    let stmts = mutate::top_statements(root, &sizes);
    let mut taken = 0usize;
    for k in spread(stmts.len()) {
        let (si, at, stmt) = stmts[k];
        if taken >= cap {
            break;
        }
        let ExprKind::Bind(b) = &stmt.kind else { continue };
        let (StructurePattern::Bind(f), ExprKind::Lambda(l), BindKind::Plain) =
            (&b.pattern, &b.value.kind, b.kind)
        else {
            continue;
        };
        // in a written binding an unannotated parameter or return is a cell
        // outside the definition, so meeting a declared variable is its
        // escape, refused first
        if !l.constraints.is_empty()
            && (l.rtype.is_none() || l.args.iter().any(|a| a.constraint.is_none()))
        {
            continue;
        }
        // the first parameter narrowed to one type is its declared variable
        // no more: a body that asks it to be one type with whatever else
        // holds the variable is then refused, at the definition
        let positional = |a: &&Arg| matches!(a.kind, ArgKind::Positional);
        let Some(first_arg) = l.args.iter().find(positional) else { continue };
        let first = first_arg.constraint.as_ref();
        let shared = l.constraints.iter().any(|(name, _)| {
            let named = |t: &Type| names(t, name);
            first.is_some_and(named)
                && l.args
                    .iter()
                    .filter_map(|a| a.constraint.as_ref())
                    .chain(&l.rtype)
                    .filter(|t| named(t))
                    .count()
                    > 1
        });
        if shared {
            continue;
        }
        // an explicitly generic `let` that captures `f` (or a binding built
        // from it) refuses the open monomorphic cell under the generic-capture
        // rule before the two conflicting uses of `f` are reached
        if captured_by_explicit_generic(block, si, &f.name) {
            continue;
        }
        let (calls, values, _) = forwarded_uses(&stmts, si, f);
        // a call's argument types its parameter only where the definition
        // left the parameter open
        let open_param = types.of(&b.value).first().is_some_and(|t| {
            t.with_deref(|d| match d {
                Some(Type::Fn(ft)) => {
                    ft.args.iter().find(|a| a.is_positional()).is_some_and(|a| {
                        matches!(&a.typ, Type::Scheme(_))
                            || matches!(&a.typ, Type::TVar(tv) if !tv.is_bound())
                    })
                }
                _ => false,
            })
        });
        // a use's first parameter: a value's from its type, a call's (its
        // callee's reference sits right after it in preorder) from its
        // first positional argument
        let uses: Vec<(Type, usize)> = values
            .iter()
            .filter_map(|(r, j)| {
                // a call holding an open cell (`f(n)` over `let n = never()`,
                // `array::map(xs, f)` over `let xs = []`) gives that cell the
                // instance's type, so the refusal can land at a later reader
                let enclosing_open = (0..*r).any(|i| {
                    i + sizes[i] > *r
                        && matches!(&pre[i].kind, ExprKind::Apply(ap)
                            if ap.args.iter().any(|(_, a)| open_init(types, block, *j, a)))
                });
                if enclosing_open {
                    return None;
                }
                let first = match calls.iter().find(|c| *c + 1 == *r) {
                    None => types.of(&pre[*r]).first().and_then(first_param)?,
                    Some(_) if !open_param => return None,
                    Some(c) => match &pre[*c].kind {
                        ExprKind::Apply(ap) => ap
                            .args
                            .iter()
                            .find(|(label, _)| label.is_none())
                            .and_then(|(_, a)| types.of(a).first().cloned())?,
                        _ => return None,
                    },
                };
                // a read nothing passes a value through (a plain alias's)
                // decides nothing of the parameter
                let unused = first.with_deref(|d| matches!(d, Some(Type::Bottom)));
                (!unused).then_some((first, *j))
            })
            .collect();
        // a decided type of many values may be the one the others fit
        if uses.iter().any(|(t, _)| concrete(t) && primitive(t).is_none()) {
            continue;
        }
        let firsts: Vec<(Typ, usize)> =
            uses.iter().filter_map(|(t, j)| Some((primitive(t)?, *j))).collect();
        let Some((ta, _)) = firsts
            .iter()
            .enumerate()
            .find_map(|(n, a)| firsts[n + 1..].iter().find(|b| b.0 != a.0).map(|_| a))
        else {
            continue;
        };
        let bind = |name: &str, mutable: bool, value: Expr| {
            ExprKind::Bind(Arc::new(BindExpr {
                kind: if mutable { BindKind::Mut } else { BindKind::Plain },
                pattern: StructurePattern::Bind(Name::from(name)),
                typ: None,
                value,
            }))
            .to_expr_nopos()
        };
        let def = ExprKind::Ref { name: ModPath::from(["tm__0"]) }.to_expr_nopos();
        let inst = ExprKind::Block {
            exprs: Arc::from_iter([
                ExprKind::Constant(Value::I64(0)).to_expr_nopos(),
                def,
            ]),
        }
        .to_expr_nopos();
        let held = ExprKind::Ref { name: ModPath::from(["tm__2"]) }.to_expr_nopos();
        let writer =
            ExprKind::ByRef(Mutability::Mut, Arc::new(held.clone())).to_expr_nopos();
        // the one instance is a cell every value of it flows into: a value
        // taking only the first use's type, written there, is what the
        // other use's argument cannot pass
        let mut narrow = l.as_ref().clone();
        let mut args: Vec<Arg> = narrow.args.iter().cloned().collect();
        let Some(first) = args.iter_mut().find(|a| matches!(a.kind, ArgKind::Positional))
        else {
            continue;
        };
        first.constraint = Some(Type::Primitive((*ta).into()));
        narrow.args = Arc::from(args);
        narrow.constraints = held_constraints(&narrow);
        let narrowed = ExprKind::Lambda(Arc::new(narrow)).to_expr_nopos();
        let write = ExprKind::Connect {
            name: ModPath::from(["tm__1"]),
            at: Default::default(),
            value: Arc::new(
                ExprKind::Ref { name: ModPath::from(["tm__3"]) }.to_expr_nopos(),
            ),
            kind: ConnectKind::Deref,
        }
        .to_expr_nopos();
        let wrapped = ExprKind::Block {
            exprs: Arc::from_iter([
                bind("tm__0", false, b.value.clone()),
                bind("tm__2", true, inst),
                bind("tm__1", false, writer),
                bind("tm__3", false, narrowed),
                write,
                held,
            ]),
        }
        .to_expr_nopos();
        let cand = mutate::replace(root, at + 1, &wrapped);
        // every value use or holder built from `f` shares the wrapped binding's
        // cells, so the checker refuses at whichever reached use conflicts first
        let sites = affected_stmts(block, si, &f.name);
        let probe = finish(Family::MonoReuse, at, &cand, |back, _| {
            sites.iter().map(|j| nth_stmt(back, *j).and_then(span)).collect()
        });
        out.extend(probe);
        taken += 1;
    }
}

/// The calls of `f` and the references to `f` (preorder indices from
/// `idx`) that `f`'s binding reaches under `e`; a call's own callee is
/// among the references.
fn uses_reached(
    e: &Expr,
    f: &str,
    reached: bool,
    idx: &mut usize,
    calls: &mut Vec<usize>,
    refs: &mut Vec<usize>,
) {
    let is_f =
        |n: &Expr| matches!(&n.kind, ExprKind::Ref { name } if name.to_string() == f);
    typemorph::for_each_reached(e, f, reached, idx, &mut |at, n| match &n.kind {
        ExprKind::Apply(ap) if is_f(&ap.function) => calls.push(at),
        _ if is_f(n) => refs.push(at),
        _ => (),
    });
}

fn expr_value(e: &Expr) -> &Expr {
    match &e.kind {
        ExprKind::ExplicitParens(e) | ExprKind::SeqGuard(e) | ExprKind::Live(e) => {
            expr_value(e)
        }
        ExprKind::SeqCapture(c) => expr_value(&c.live),
        ExprKind::BinOp { op: BinOp::Sample | BinOp::StrictSample, rhs, .. } => {
            expr_value(rhs)
        }
        _ => e,
    }
}

fn has_written_tvar(t: &Type) -> bool {
    let mut found = false;
    fn go(t: &Type, found: &mut bool) {
        if *found {
            return;
        }
        match t {
            Type::Param(_) | Type::TVar(_) => *found = true,
            Type::Fn(ft) if !ft.quantifiers.is_empty() || !ft.bounds.is_empty() => {
                *found = true;
            }
            _ => t.for_each_child(&mut |c| go(c, found)),
        }
    }
    go(t, &mut found);
    found
}

fn is_explicit_generic_bind(b: &BindExpr) -> bool {
    if b.kind.is_mut() || b.pattern.single_bind().is_none() {
        return false;
    }
    let ExprKind::Lambda(l) = &expr_value(&b.value).kind else {
        return false;
    };
    !l.constraints.is_empty()
        || l.args.iter().any(|a| a.constraint.as_ref().is_some_and(has_written_tvar))
        || l.rtype.as_ref().is_some_and(has_written_tvar)
        || l.throws.as_ref().is_some_and(has_written_tvar)
        || b.typ.as_ref().is_some_and(has_written_tvar)
}

fn reaches_ref(e: &Expr, name: &str) -> bool {
    let mut found = false;
    let mut idx = 0;
    typemorph::for_each_reached(e, name, true, &mut idx, &mut |_, n| {
        if !found && matches!(&n.kind, ExprKind::Ref { name: r } if r.to_string() == name)
        {
            found = true;
        }
    });
    found
}

// CR claude for claude: [structure/low] This walk and its four helpers are 204 lines, a
// second copy of the compiler's capture rule, for one kind of site. dec22c's finding
// was refused at the right place and flagged only for its words (`WRONG REFUSAL`).
// Adding "a generic function cannot capture" to `Family::MonoReuse` in `refuses_with`,
// as `Family::Retype` has it, does the same job in one line: the finding passes, so do
// 1,100 generated programs that capture `f` in every way I could think of (754 probes,
// none flagged), and `typemorph-scan` over the corpus and 150 generated programs has no
// flips. The skip is right on the programs I gave it, but it has to follow the
// compiler's rule from now on. The test in core.rs then asks that the probe is
// accepted, not that it is absent. (rev1221j-05)
/// Whether wrapping `block[si]` (`let f = |..| ..`) in a monomorphic block
/// leaves an open cell that an explicitly generic `let` captures.
fn captured_by_explicit_generic(block: &[Expr], si: usize, f: &str) -> bool {
    fn walk_stmts(stmts: &[Expr], affected: &mut Vec<CompactString>) -> bool {
        let saved = affected.clone();
        for st in stmts {
            if walk_expr(st, affected) {
                *affected = saved;
                return true;
            }
            let mentions = affected.iter().any(|a| reaches_ref(st, a));
            if !mentions && matches!(st.kind, ExprKind::Bind(_) | ExprKind::Use { .. }) {
                typemorph::each_bound(st, &mut |b| {
                    if let Some(b) = b {
                        affected.retain(|a| **a != *b);
                    }
                });
                if affected.is_empty() {
                    break;
                }
            }
            if mentions && let ExprKind::Bind(lb) = &st.kind {
                lb.pattern.with_names(&mut |n| {
                    let name: CompactString = n.as_str().into();
                    if !affected.contains(&name) {
                        affected.push(name);
                    }
                });
            }
        }
        *affected = saved;
        false
    }

    fn walk_expr(e: &Expr, affected: &mut Vec<CompactString>) -> bool {
        match &e.kind {
            ExprKind::Block { exprs } => walk_stmts(exprs, affected),
            ExprKind::Seq(s) => {
                if let Some(t) = &s.trigger
                    && walk_expr(t.expr(), affected)
                {
                    return true;
                }
                let mut inner = affected.clone();
                typemorph::each_bound(e, &mut |b| {
                    if let Some(b) = b {
                        inner.retain(|a| **a != *b);
                    }
                });
                if inner.is_empty() {
                    return false;
                }
                for h in s.abort.iter().map(|a| &**a).chain(s.kind.flush().map(|a| &**a))
                {
                    if walk_expr(h, &mut inner) {
                        return true;
                    }
                }
                walk_stmts(&s.body, &mut inner)
            }
            ExprKind::TryWith(t) => {
                if walk_stmts(&t.body, affected) {
                    return true;
                }
                let mut inner = affected.clone();
                inner.retain(|a| a.as_str() != t.bind.as_str());
                !inner.is_empty() && walk_stmts(&t.handler, &mut inner)
            }
            ExprKind::Select(se) => {
                if walk_expr(&se.arg, affected) {
                    return true;
                }
                for (p, body) in se.arms.iter() {
                    let mut inner = affected.clone();
                    p.structure_predicate.with_names(&mut |n| {
                        inner.retain(|a| a.as_str() != n.as_str());
                    });
                    if inner.is_empty() {
                        continue;
                    }
                    if p.guard.as_ref().is_some_and(|g| walk_expr(g, &mut inner))
                        || walk_expr(body, &mut inner)
                    {
                        return true;
                    }
                }
                false
            }
            ExprKind::Catch(c) => {
                if let Some(m) = c.role.manual()
                    && walk_expr(m, affected)
                {
                    return true;
                }
                let mut inner = affected.clone();
                inner.retain(|a| a.as_str() != c.bind.as_str());
                if inner.is_empty() {
                    return false;
                }
                walk_expr(&c.handler, &mut inner)
                    || c.role.action().is_some_and(|a| walk_expr(a, &mut inner))
            }
            ExprKind::Bind(b) => {
                let mut sub_affected = affected.clone();
                if b.kind.is_rec() {
                    b.pattern.with_names(&mut |n| {
                        sub_affected.retain(|a| a.as_str() != n.as_str());
                    });
                }
                if is_explicit_generic_bind(b)
                    && sub_affected.iter().any(|a| reaches_ref(expr_value(&b.value), a))
                {
                    return true;
                }
                walk_expr(&b.value, &mut sub_affected)
            }
            ExprKind::Lambda(l) => {
                for d in l.args.iter().filter_map(|a| a.kind.default()) {
                    if walk_expr(d, affected) {
                        return true;
                    }
                }
                let LambdaBody::Expr(body) = &l.body else { return false };
                let mut inner = affected.clone();
                for a in l.args.iter() {
                    a.pattern.with_names(&mut |n| {
                        inner.retain(|x| x.as_str() != n.as_str());
                    });
                }
                !inner.is_empty() && walk_expr(body, &mut inner)
            }
            _ => {
                let mut hit = false;
                e.for_each_child(&mut |c| {
                    if !hit && walk_expr(c, affected) {
                        hit = true;
                    }
                });
                hit
            }
        }
    }

    let mut affected = vec![CompactString::from(f)];
    walk_stmts(&block[si + 1..], &mut affected)
}

/// Family 5. A select over a set of variants with no catch-all and no
/// type-test arm gets a scrutinee widened by a tag it never names: the
/// new member is not covered.
pub(super) fn variant_widen(
    root: &Expr,
    pre: &[Expr],
    types: &TypeMap,
    cap: usize,
    out: &mut Vec<RejectProbe>,
) {
    let block = match &root.kind {
        ExprKind::Block { exprs } => &exprs[..],
        _ => &[],
    };
    let sizes = mutate::sizes(root);
    let stmts = mutate::top_statements(root, &sizes);
    let mut taken = 0usize;
    for i in spread(pre.len()) {
        if taken >= cap {
            break;
        }
        let e = &pre[i];
        let ExprKind::Select(SelectExpr { arg, arms }) = &e.kind else { continue };
        let covers_all = arms.iter().any(|(p, _)| {
            p.type_predicate.is_some() || catches_any(&p.structure_predicate)
        });
        if covers_all {
            continue;
        }
        let Some(t) = types.of(arg).first() else { continue };
        // a scrutinee its arms type (a ⊥ let, a raise) takes the fresh tag
        // as its type rather than refusing it
        let si = stmts.iter().rposition(|(_, at, _)| *at <= i).unwrap_or(0);
        if !only_variants(t)
            || typemorph::leaks_binds(arg)
            || open_init(types, block, si, arg)
        {
            continue;
        }
        let fresh =
            ExprKind::Variant { tag: ArcStr::from("Tm__1"), args: Arc::from_iter([]) };
        let widened = widen(arg, fresh.to_expr_nopos());
        let cand = mutate::replace(root, i + 1, &widened);
        // the select keeps its preorder index: its scrutinee comes after it
        let probe = finish(Family::VariantWiden, i, &cand, |_, pre| {
            vec![pre.get(i).and_then(span)]
        });
        out.extend(probe);
        taken += 1;
    }
}

/// Whether every member of `t` is a variant (a bare one, or a set of
/// them).
fn only_variants(t: &Type) -> bool {
    let variant = |m: &Type| m.with_deref(|d| matches!(d, Some(Type::Variant(..))));
    t.with_deref(|d| match d {
        Some(Type::Variant(..)) => true,
        Some(Type::Set(ts)) => !ts.is_empty() && ts.iter().all(variant),
        _ => false,
    })
}
