//! Lambda-binding emission: typed and poly (unannotated) lambdas,
//! monomorphization call-site pairs, the shadowed-lambda-name template,
//! and guaranteed-terminating `let rec` skeletons. Each emitter returns
//! the statements it produced; the caller owns the statement list.

use super::{
    GenCfg, GenCtx, GenStats, chance, exprs, patterns,
    types::{self, GenType, I64, Label},
};
use crate::mutate::Rng;
use compact_str::format_compact;

/// Two distinct numeric types for a monomorphization pair, from the
/// full 14-type family.
fn distinct_numeric_pair(rng: &mut Rng) -> (GenType, GenType) {
    let a = types::num_ty(rng);
    let mut b = types::num_ty(rng);
    while b == a {
        b = types::num_ty(rng);
    }
    (GenType::Num(a), GenType::Num(b))
}

/// The body of a typed lambda: an expression of the return type, or,
/// with `p_body_block`, a block with a collision-prone local. Params are
/// already in scope.
fn lambda_body(
    ctx: &mut GenCtx,
    rng: &mut Rng,
    cfg: &GenCfg,
    stats: &mut GenStats,
    ret: &GenType,
) -> String {
    if chance(rng, cfg.p_body_block) {
        let lty = types::scalar_type(rng);
        let lval = exprs::gen_typed(ctx, rng, &lty, 2);
        let lname = ctx.name_for_bind(rng, cfg);
        if ctx.in_collision_pool(&lname) {
            stats.collision_local = true;
        }
        let mark = ctx.mark();
        ctx.push(lname.clone(), lty);
        let tail = exprs::gen_typed(ctx, rng, ret, 2);
        ctx.truncate(mark);
        format!("{{ let {lname} = {lval}; {tail} }}")
    } else {
        exprs::gen_typed(ctx, rng, ret, 2)
    }
}

/// A typed lambda binding (`let f = |x: i64, s: string| -> i64 body`),
/// with `p_labeled` labeled params first (`|#a: i64, #b: string = "x",
/// x: i64|`, then possibly no positionals) and then usually a call of it
/// that supplies or omits each default. Params may shadow outer names;
/// the body sees params + everything outer, so it captures naturally. A
/// default sees only the outer scope.
pub(super) fn gen_typed_lambda(
    ctx: &mut GenCtx,
    rng: &mut Rng,
    cfg: &GenCfg,
    stats: &mut GenStats,
) -> Vec<String> {
    let nlabels = if chance(rng, cfg.p_labeled) { 1 + rng.below(3) } else { 0 };
    let arity = if nlabels > 0 { rng.below(3) } else { 1 + rng.below(3) };
    let params: Vec<GenType> = (0..arity).map(|_| signature_type(rng)).collect();
    let ret = signature_type(rng);
    let names = param_names_excluding(ctx, rng, cfg, arity, &[]);
    let mut labeled: Vec<(Label, Option<String>)> = Vec::new();
    for name in param_names_excluding(ctx, rng, cfg, nlabels, &names) {
        let ty = types::scalar_type(rng);
        // half the defaults a literal, half an expression over the outer
        // scope
        let default = chance(rng, 0.5).then(|| match chance(rng, 0.5) {
            true => types::literal(rng, &ty),
            false => exprs::gen_typed(ctx, rng, &ty, 1),
        });
        labeled.push((Label { name, ty, optional: default.is_some() }, default));
    }
    if !labeled.is_empty() {
        stats.labeled_fn = true;
    }
    let mark = ctx.mark();
    for (l, _) in &labeled {
        ctx.push(l.name.clone(), l.ty.clone());
    }
    for (n, t) in names.iter().zip(params.iter()) {
        ctx.push(n.clone(), t.clone());
    }
    let body = lambda_body(ctx, rng, cfg, stats, &ret);
    ctx.truncate(mark);
    let sig: Vec<_> = labeled
        .iter()
        .map(|(l, d)| match d {
            Some(d) => format!("#{}: {} = {d}", l.name, l.ty.render()),
            None => format!("#{}: {}", l.name, l.ty.render()),
        })
        .chain(
            names.iter().zip(params.iter()).map(|(n, t)| format!("{n}: {}", t.render())),
        )
        .collect();
    let labels: Vec<Label> = labeled.into_iter().map(|(l, _)| l).collect();
    let name = ctx.name_for_bind(rng, cfg);
    if ctx.names_function(&name) {
        stats.lambda_rebind = true;
    }
    let mut stmts =
        vec![format!("let {name} = |{}| -> {} {body}", sig.join(", "), ret.render())];
    let call = !labels.is_empty() && chance(rng, 0.7);
    let fty = GenType::Fn {
        labels: labels.clone(),
        params: params.clone(),
        ret: Box::new(ret.clone()),
    };
    // bound before the call's arguments: they must see `name` as the lambda
    ctx.push(name.clone(), fty);
    if call {
        let args = exprs::call_args(ctx, rng, &labels, &params, 1);
        let c = ctx.fresh();
        stmts.push(format!("let {c}: {} = {name}({args})", ret.render()));
        ctx.push(c, ret);
    }
    stmts
}

/// A typed lambda's positional parameter or return type: a scalar, now
/// and then a union of runtime forms.
fn signature_type(rng: &mut Rng) -> GenType {
    match rng.below(16) {
        0 => types::random_union(rng, 1),
        _ => types::scalar_type(rng),
    }
}

/// A union of runtime forms that flows: built at an annotated let, passed
/// through a function that takes and returns it, stored in a struct, and
/// read by a second function's type-test select. Both functions enter the
/// callable vocabulary, so later calls pass and read unions too.
pub(super) fn gen_union_flow(
    ctx: &mut GenCtx,
    rng: &mut Rng,
    cfg: &GenCfg,
    stats: &mut GenStats,
) -> Vec<String> {
    stats.union_flow = true;
    let u = types::random_union(rng, 1);
    let GenType::Union(members) = &u else { unreachable!() };
    let t = u.render();
    let member = rng.pick(members);
    let built = exprs::gen_typed(ctx, rng, member, 2);
    let v = ctx.name_for_bind(rng, cfg);
    let mut stmts = vec![format!("let {v}: {t} = {built}")];
    ctx.push(v.clone(), u.clone());
    let (f, p, k, g, q) =
        (ctx.fresh(), ctx.fresh(), ctx.fresh(), ctx.fresh(), ctx.fresh());
    let other = exprs::gen_typed(ctx, rng, &u, 1);
    stmts.push(format!(
        "let {f} = |{p}: {t}, {k}: i64| -> {t} select {k} {{ i64:0 => {other}, _ => {p} }}"
    ));
    let mut inner = ctx.clone();
    inner.push(q.clone(), u.clone());
    let read = super::patterns::union_select(&inner, rng, &q, members, &I64, 2);
    stmts.push(format!("let {g} = |{q}: {t}| -> i64 {read}"));
    ctx.push(f.clone(), GenType::func(vec![u.clone(), I64], u.clone()));
    ctx.push(g.clone(), GenType::func(vec![u.clone()], I64));
    let n = exprs::gen_typed(ctx, rng, &I64, 1);
    let (w, r) = (ctx.fresh(), ctx.fresh());
    stmts.push(format!("let {w}: {t} = {f}({v}, {n})"));
    let carried = match rng.below(2) {
        0 => w.clone(),
        _ => {
            let s = ctx.fresh();
            stmts.push(format!("let {s} = {{ n: {n}, x: {w} }}"));
            ctx.push(
                s.clone(),
                GenType::Struct(vec![("n".into(), I64), ("x".into(), u.clone())]),
            );
            format!("{s}.x")
        }
    };
    stmts.push(format!("let {r} = {g}({carried})"));
    ctx.push(w, u);
    ctx.push(r, I64);
    stmts
}

/// `n` names for params, distinct from each other and from `taken`.
fn param_names_excluding(
    ctx: &mut GenCtx,
    rng: &mut Rng,
    cfg: &GenCfg,
    n: usize,
    taken: &[String],
) -> Vec<String> {
    let mut names: Vec<String> = Vec::new();
    for _ in 0..n {
        let mut name = ctx.name_for_bind(rng, cfg);
        while names.contains(&name) || taken.contains(&name) {
            name = ctx.fresh();
        }
        names.push(name);
    }
    names
}

/// A labeled lambda passed as a value: a wrapper taking a function of a
/// VIEW of its type and calling it, then the wrapper applied to it. The
/// view keeps every required label and each optional one dropped, kept
/// optional or made required (`fntyp.rs::align` admits all three); the
/// wrapper's call supplies what the view requires and each optional
/// label of the view at even odds. The wrapper stays out of the callable
/// vocabulary (a function-typed argument has no generated value).
pub(super) fn gen_labeled_hof(
    ctx: &mut GenCtx,
    rng: &mut Rng,
    cfg: &GenCfg,
    stats: &mut GenStats,
) -> Vec<String> {
    let labeled: Vec<(String, Vec<Label>, Vec<GenType>, GenType)> = ctx
        .visible_values()
        .into_iter()
        .filter_map(|(n, t)| match t {
            GenType::Fn { labels, params, ret } if !labels.is_empty() => {
                Some((n.to_string(), labels.clone(), params.clone(), (**ret).clone()))
            }
            _ => None,
        })
        .collect();
    if labeled.is_empty() {
        return Vec::new();
    }
    stats.labeled_hof = true;
    let (f, labels, params, ret) = labeled[rng.below(labeled.len())].clone();
    let view: Vec<Label> = labels
        .into_iter()
        .filter_map(|l| match (l.optional, rng.below(3)) {
            (false, _) => Some(l),
            (true, 0) => None,
            (true, 1) => Some(l),
            (true, _) => Some(Label { optional: false, ..l }),
        })
        .collect();
    let fty = GenType::Fn {
        labels: view.clone(),
        params: params.clone(),
        ret: Box::new(ret.clone()),
    };
    let h = ctx.fresh();
    // the wrapper must not shadow the function it is applied to
    let mut w = ctx.name_for_bind(rng, cfg);
    while w == f {
        w = ctx.fresh();
    }
    let mark = ctx.mark();
    ctx.push_entry(h.clone(), super::Entry::Opaque);
    let call = exprs::call_args(ctx, rng, &view, &params, 1);
    ctx.truncate(mark);
    let r = ctx.fresh();
    let stmts = vec![
        format!("let {w} = |{h}: {}| -> {} {h}({call})", fty.render(), ret.render()),
        format!("let {r} = {w}({f})"),
    ];
    // w masks whatever it shadowed and is never called by the generator
    ctx.push_entry(w, super::Entry::Opaque);
    ctx.push(r, ret);
    stmts
}

/// Polymorphic higher-order functions with optional labeled defaults and
/// `select` arms over `fn` types: callers omit vs supply optional labels, pass
/// default-carrying functions through views, and dispatch over tagged, paired,
/// or nullable function unions.
pub(super) fn gen_poly_opt_hof(
    ctx: &mut GenCtx,
    rng: &mut Rng,
    stats: &mut GenStats,
) -> Vec<String> {
    stats.poly_opt_hof = true;
    let n = exprs::gen_typed(ctx, rng, &I64, 1);
    let s = exprs::gen_typed(ctx, rng, &GenType::Str, 1);
    let flag = exprs::gen_typed(ctx, rng, &GenType::Bool, 1);
    let d0 = 1 + rng.below(9);
    let d1 = 2 + rng.below(9);
    let r = ctx.fresh();
    let stmts = match rng.below(4) {
        0 => {
            let (outer, cb, got) = (ctx.fresh(), ctx.fresh(), ctx.fresh());
            let (r1, r2) = (ctx.fresh(), ctx.fresh());
            if rng.below(2) == 0 {
                vec![
                    format!(
                        "let {outer} = 'c: Any |f: fn(?#extra: 'c = i64, x: 'c) -> 'c| \
                         -> [fn(?#extra: 'c = i64, x: 'c) -> 'c, null] \
                         select ({flag}) {{ true => f, false => null }}"
                    ),
                    format!(
                        "let {cb} = |#extra: i64 = i64:{d0}, x: i64| -> i64 (extra + x)"
                    ),
                    format!("let {got}: [fn(x: i64) -> i64, null] = {outer}({cb})"),
                    format!(
                        "let {r1} = select {got} {{ null as _ => i64:0, g => g({n}) }}"
                    ),
                    format!("let {r2} = {cb}({n}) + {cb}(#extra: i64:{d1}, {n})"),
                    format!("let {r} = {r1} + {r2}"),
                ]
            } else {
                vec![
                    format!(
                        "let {outer} = 'c: Any |f: fn(?#extra: 'c, x: 'c) -> 'c| \
                         -> [fn(x: 'c) -> 'c, null] select ({flag}) {{ true => f, false => null }}"
                    ),
                    format!(
                        "let {cb} = |#extra: [i64, string] = i64:{d0}, x: [i64, string]| \
                         -> [i64, string] select x {{ i64 as _ => extra, string as t => t }}"
                    ),
                    format!("let {got} = {outer}({cb})"),
                    format!(
                        "let {r} = select {got} {{ \
                         null as _ => i64:0, \
                         g => select g({s}) {{ i64 as k => k, string as t => str::len(t) }} \
                         }}"
                    ),
                ]
            }
        }
        1 => {
            let (mk, f, f2) = (ctx.fresh(), ctx.fresh(), ctx.fresh());
            let (r1, r2, r3) = (ctx.fresh(), ctx.fresh(), ctx.fresh());
            vec![
                format!(
                    "let {mk} = |k: i64| |#d = i64:{d0}, x: i64| -> string \"[d]:[x + k]\""
                ),
                format!(
                    "let {f} = |#w: fn(?#d: 'z, x: i64) -> string = {mk}(i64:0), y: 'z, x: i64| \
                     -> string select ({flag}) {{ true => w(x), false => w(#d: y, x) }}"
                ),
                format!(
                    "let {f2} = |#w: fn(?#d: 'z, x: i64) -> string = {mk}(i64:1), x: i64| \
                     -> string w(x)"
                ),
                format!("let {r1} = str::len({f}(i64:{d1}, {n}))"),
                format!(
                    "let {r2} = str::len({f}(#w: |#d = {s}, x: i64| -> string \"[d]:[x]\", {s}, {n}))"
                ),
                format!("let {r3} = str::len({f2}({n}))"),
                format!("let {r} = {r1} + {r2} + {r3}"),
            ]
        }
        2 => {
            let (hof, fv) = (ctx.fresh(), ctx.fresh());
            let (r1, r2) = (ctx.fresh(), ctx.fresh());
            vec![
                format!(
                    "let {hof}: [fn(cb: fn(?#opt: i64, x: i64) -> i64) -> i64, null] = \
                     select ({flag}) {{ true => |cb: fn(x: i64) -> i64| cb({n}), false => null }}"
                ),
                format!(
                    "let {r1} = select {hof} {{ \
                     null as _ => i64:0, \
                     h => h(|#opt: i64 = i64:{d0}, x: i64| opt + x) \
                     }}"
                ),
                format!(
                    "let {fv}: [`WithOpt(fn(?#d: i64, x: i64) -> i64), `Plain(fn(x: i64) -> i64)] = \
                     select ({flag}) {{ \
                       true => `WithOpt(|#d: i64 = i64:{d0}, x: i64| d + x), \
                       false => `Plain(|x: i64| x * i64:2) \
                     }}"
                ),
                format!(
                    "let {r2} = select {fv} {{ \
                     `WithOpt(g) => g({n}) + g(#d: i64:{d1}, {n}), \
                     `Plain(g) => g({n}) \
                     }}"
                ),
                format!("let {r} = {r1} + {r2}"),
            ]
        }
        _ => {
            let (id, use_id, ft) = (ctx.fresh(), ctx.fresh(), ctx.fresh());
            vec![
                format!("let {id} = |x: 'a| -> 'a x"),
                format!("let {use_id} = |g: fn(x: i64) -> i64, v: i64| -> i64 g(v)"),
                format!(
                    "let {ft}: [(i64, fn(?#d: i64, x: i64) -> i64), (string, fn(x: i64) -> i64)] = \
                     select ({flag}) {{ \
                       true => ({n}, |#d: i64 = i64:{d0}, x: i64| d + x), \
                       false => ({s}, {id}) \
                     }}"
                ),
                format!(
                    "let {r} = {use_id}({id}, {n}) + select {ft} {{ \
                     (i64, _) as (k, g) => g(k) + g(#d: i64:{d1}, k), \
                     (string, _) as (t, g) => g(str::len(t)) \
                     }}"
                ),
            ]
        }
    };
    ctx.push(r, I64);
    stmts
}

/// A polymorphic lambda binding in the explicit constraint form
/// (`let g = 'a: Number + Singleton |x: 'a, y: 'a| -> 'a x + y`) plus, with
/// `p_mono_pair`, two immediate call-site bindings at distinct numeric
/// types. The body is params-only `+ - *` so the result type follows the
/// args.
pub(super) fn gen_poly_lambda(
    ctx: &mut GenCtx,
    rng: &mut Rng,
    cfg: &GenCfg,
    stats: &mut GenStats,
) -> Vec<String> {
    let arity = 1 + rng.below(2);
    let names = param_names_excluding(ctx, rng, cfg, arity, &[]);
    let body = poly_body(rng, &names);
    let name = ctx.name_for_bind(rng, cfg);
    if ctx.names_function(&name) {
        stats.lambda_rebind = true;
    }
    let sig: Vec<_> = names.iter().map(|n| format!("{n}: 'a")).collect();
    let mut stmts = vec![format!(
        "let {name} = 'a: Number + Singleton |{}| -> 'a {body}",
        sig.join(", ")
    )];
    ctx.push_entry(name.clone(), super::Entry::Poly { arity });
    if chance(rng, cfg.p_mono_pair) {
        stats.mono_pair = true;
        let (ta, tb) = distinct_numeric_pair(rng);
        for ty in [ta, tb] {
            let args: Vec<_> =
                (0..arity).map(|_| exprs::gen_typed(ctx, rng, &ty, 1)).collect();
            let cname = ctx.fresh();
            stmts.push(format!(
                "let {cname}: {} = {name}({})",
                ty.render(),
                args.join(", ")
            ));
            ctx.push(cname, ty);
        }
    }
    stmts
}

/// A bare unannotated lambda (`let f = |a| a + a`) with two unannotated
/// call sites at distinct numeric types: each result has its arguments'
/// type, and the lambda is callable vocabulary like an explicit one.
pub(super) fn gen_bare_lambda(
    ctx: &mut GenCtx,
    rng: &mut Rng,
    cfg: &GenCfg,
) -> Vec<String> {
    let arity = 1 + rng.below(2);
    let names = param_names_excluding(ctx, rng, cfg, arity, &[]);
    let body = poly_body(rng, &names);
    let f = ctx.name_for_bind(rng, cfg);
    let mut stmts = vec![format!("let {f} = |{}| {body}", names.join(", "))];
    ctx.push_entry(f.clone(), super::Entry::Poly { arity });
    let (ta, tb) = distinct_numeric_pair(rng);
    // the two sites: calls, or (one param) the lambda passed as a value,
    // which instantiates per use only because the binding is generalized
    let values = arity == 1 && chance(rng, 0.5);
    for ty in [ta, tb] {
        let cname = ctx.fresh();
        if values {
            let xs: Vec<_> = (0..2).map(|_| types::literal(rng, &ty)).collect();
            stmts.push(format!("let {cname} = array::map([{}], {f})", xs.join(", ")));
            ctx.push(cname, GenType::Array(Box::new(ty)));
        } else {
            let args: Vec<_> = (0..arity).map(|_| types::literal(rng, &ty)).collect();
            stmts.push(format!("let {cname} = {f}({})", args.join(", ")));
            ctx.push(cname, ty);
        }
    }
    stmts
}

/// A literal-free numeric body over exactly the params, combined with
/// `+ - *` only: a literal or division would pin the type, and unary neg
/// constrains its operand to `[Real, Sint]`, which `Number` does not fit.
fn poly_body(rng: &mut Rng, params: &[String]) -> String {
    let mut acc = params[rng.below(params.len())].clone();
    let n = 1 + rng.below(3);
    for _ in 0..n {
        let op = ["+", "-", "*"][rng.below(3)];
        let rhs = &params[rng.below(params.len())];
        acc = format!("({acc} {op} {rhs})");
    }
    acc
}

/// The shadowed-lambda template: bind a lambda `f`, bind a wrapper that
/// calls `f`, rebind `f`, then call the wrapper; or (when `!ctx.codecs`)
/// pass shadowed free-variable or polymorphic closures to a dynamic HOF.
pub(super) fn gen_shadowed_lambda_template(
    ctx: &mut GenCtx,
    rng: &mut Rng,
    cfg: &GenCfg,
    stats: &mut GenStats,
) -> Vec<String> {
    if !ctx.codecs && rng.below(2) == 0 {
        return gen_shadowed_dyn_hof(ctx, rng, stats);
    }
    stats.lambda_rebind = true;
    let ty = types::numeric_type(rng);
    let t = ty.render();
    let fty = GenType::func(vec![ty.clone()], ty.clone());
    let f = ctx.name_for_bind(rng, cfg);
    let mut stmts = Vec::new();
    let p0 = ctx.fresh();
    stmts.push(format!(
        "let {f} = |{p0}: {t}| -> {t} ({p0} {} {})",
        ["+", "-", "*"][rng.below(3)],
        types::literal(rng, &ty)
    ));
    ctx.push(f.clone(), fty.clone());
    let g = ctx.fresh();
    let p1 = ctx.fresh();
    stmts.push(format!(
        "let {g} = |{p1}: {t}| -> {t} ({f}({p1}) {} {})",
        ["+", "*"][rng.below(2)],
        types::literal(rng, &ty)
    ));
    ctx.push(g.clone(), fty.clone());
    if rng.below(2) == 0 {
        let p2 = ctx.fresh();
        stmts.push(format!(
            "let {f} = |{p2}: {t}| -> {t} ({p2} {} {})",
            ["-", "*"][rng.below(2)],
            types::literal(rng, &ty)
        ));
        ctx.push(f, fty);
    } else {
        stmts.push(format!("let {f} = {}", types::literal(rng, &ty)));
        ctx.push(f, ty.clone());
    }
    let call = ctx.fresh();
    stmts.push(format!("let {call} = {g}({})", exprs::gen_typed(ctx, rng, &ty, 1)));
    ctx.push(call, ty);
    stmts
}

/// Shadowed free-variable closures and polymorphic-enclosing closures passed
/// statically to a dynamic HOF wired via `<-`, exercising kernel reuse across
/// capture BindId order flips and distinct enclosing instantiations.
fn gen_shadowed_dyn_hof(
    ctx: &mut GenCtx,
    rng: &mut Rng,
    stats: &mut GenStats,
) -> Vec<String> {
    stats.shadowed_dyn_hof = true;
    stats.lambda_rebind = true;
    let a = exprs::gen_typed(ctx, rng, &I64, 1);
    let b = exprs::gen_typed(ctx, rng, &I64, 1);
    let c = exprs::gen_typed(ctx, rng, &I64, 1);
    let res = ctx.fresh();
    let stmts = if rng.below(2) == 0 {
        let (mk, hdyn, hof, r1, r2) =
            (ctx.fresh(), ctx.fresh(), ctx.fresh(), ctx.fresh(), ctx.fresh());
        vec![
            format!(
                "let {mk} = |x: i64, h: fn(g: fn(y: i64) -> i64) -> i64| -> i64 \
                 {{ let g = |y: i64| -> i64 x + y; h(g) }}"
            ),
            format!("let {hdyn}: fn(g: fn(y: i64) -> i64) -> i64 = never()"),
            format!("let {r1} = {mk}({a}, {hdyn})"),
            format!(
                "let {hof} = {{ let x = {b}; |g: fn(y: i64) -> i64| -> i64 g(i64:1) * i64:10 + x }}"
            ),
            format!("let {r2} = {mk}({c}, {hdyn})"),
            format!("{hdyn} <- {hof}"),
            format!("let {res} = {r1} + {r2}"),
        ]
    } else {
        let tag = format_compact!("Tg{}", ctx.fresh());
        let (mk, hdyn, hof, r1, r2) =
            (ctx.fresh(), ctx.fresh(), ctx.fresh(), ctx.fresh(), ctx.fresh());
        vec![
            format!("type {tag}<'a> = Abstract<i64>"),
            format!("impl Eq for {tag}<i64> {{ let eq = |a, b| a.0 == b.0 }}"),
            format!("impl Eq for {tag}<string> {{ let eq = |a, b| false }}"),
            format!(
                "let {mk} = |w: 'a, h: fn(p: fn(x: i64) -> bool) -> bool| -> bool \
                 {{ let chk = |t: {tag}<'a>| t == t; \
                 let g = |x: i64| {{ let t: {tag}<'a> = {tag}(x); chk(t) }}; h(g) }}"
            ),
            format!("let {hdyn}: fn(p: fn(x: i64) -> bool) -> bool = never()"),
            format!("let {hof} = |p: fn(x: i64) -> bool| -> bool p({a})"),
            format!("let {r1} = {mk}(i64:0, {hdyn})"),
            format!("let {r2} = {mk}(\"hi\", {hdyn})"),
            format!("{hdyn} <- {hof}"),
            format!(
                "let {res} = select ({r1}, {r2}) {{ (true, false) => i64:1, _ => i64:0 }}"
            ),
        ]
    };
    ctx.push(res, I64);
    stmts
}

/// A lambda whose select merges an ok arm with an `error(...)` arm, so
/// its return type is the union `[T, Error<E>]`, plus a call-site
/// binding consumed by one of the legal error consumers; also emits
/// `[bool, Error<`Bad>]` consumed by `?` and `$` and `NoError`-bounded `?`.
pub(super) fn gen_error_arm_lambda(
    ctx: &mut GenCtx,
    rng: &mut Rng,
    cfg: &GenCfg,
    stats: &mut GenStats,
) -> Vec<String> {
    stats.error_lambda = true;
    if rng.below(5) < 2 {
        return gen_bool_error_qop(ctx, rng, stats);
    }
    let f = ctx.name_for_bind(rng, cfg);
    // mask any shadowed binding; the union return keeps f out of the
    // callable vocabulary
    ctx.push_entry(f.clone(), super::Entry::Opaque);
    let n = ctx.fresh();
    let ret = types::scalar_type(rng);
    let mark = ctx.mark();
    ctx.push(n.clone(), I64);
    let ok = exprs::gen_typed(ctx, rng, &ret, 1);
    ctx.truncate(mark);
    let pty = types::scalar_type(rng);
    let payload = types::literal(rng, &pty);
    let lam = format!(
        "let {f} = |{n}: i64| select {n} {{ i64:0 => {ok}, _ => error({payload}) }}"
    );
    // call so the ok arm or the error arm is taken, then consume the union
    let arg = if rng.below(2) == 0 { "i64:0" } else { "i64:1" };
    let consume =
        exprs::consume_fallible(ctx, rng, &format!("{f}({arg})"), &ret, "error", 1);
    let call = ctx.fresh();
    let stmts = vec![lam, format!("let {call} = {consume}")];
    ctx.push(call, ret);
    stmts
}

/// `[bool, Error<`Bad(i64)>]` consumed by both `?` (under a `catch`) and `$`
/// across error, `true`, and `false` paths, plus a `NoError`-bounded generic
/// `?` wrapper.
fn gen_bool_error_qop(
    ctx: &mut GenCtx,
    rng: &mut Rng,
    stats: &mut GenStats,
) -> Vec<String> {
    stats.bool_err_qop = true;
    let f = ctx.fresh();
    let n = ctx.fresh();
    let u = ctx.fresh();
    let (ok_arg, err_arg) = (if rng.below(2) == 0 { "i64:1" } else { "i64:2" }, "i64:0");
    let mut stmts = vec![
        format!(
            "let {f} = |{n}: i64| -> [bool, Error<`Bad(i64)>] \
             select ({n} % i64:3) {{ i64:0 => error(`Bad({n})), i64:1 => true, _ => false }}"
        ),
        format!("let {u} = 'a: NoError |v: ['a, Error<`Bad(i64)>]| -> 'a v?"),
    ];
    let (d_ok, d_err, q_ok, q_err) = (ctx.fresh(), ctx.fresh(), ctx.fresh(), ctx.fresh());
    stmts.push(format!(
        "let {d_ok} = select {f}({ok_arg})$ {{ true => i64:1, false => i64:0 }}"
    ));
    stmts.push(format!(
        "let {d_err} = select {f}({err_arg})$ {{ true => i64:1, false => i64:0 }}"
    ));
    stmts.push(format!("println(\"[{d_err}]\")"));
    if !ctx.codecs {
        stmts.extend(catch_counter(ctx, rng));
    }
    let wrap_catch = |expr: &str| {
        if !ctx.codecs {
            expr.to_string()
        } else {
            format!("{{ catch(e) i64:-1; {expr} }}")
        }
    };
    stmts.push(format!(
        "let {q_ok} = {}",
        wrap_catch(&format!(
            "select {u}({f}({ok_arg})) {{ true => i64:10, false => i64:20 }}"
        ))
    ));
    stmts.push(format!(
        "let {q_err} = {}",
        wrap_catch(&format!(
            "select {f}({err_arg})? {{ true => i64:10, false => i64:20 }}"
        ))
    ));
    stmts.push(format!("println(\"[{q_err}]\")"));
    ctx.push(d_ok, I64);
    ctx.push(q_ok, I64);
    stmts
}

/// An error sink, the `catch` that fills it, and the count of the errors
/// caught: observable, so a raise routed to the wrong handler, or lost,
/// diverges. The count enters `ctx`.
pub(super) fn catch_counter(ctx: &mut GenCtx, rng: &mut Rng) -> [String; 4] {
    let sink = ctx.fresh();
    let count = ctx.fresh();
    let handler = if rng.below(2) == 0 {
        format!("{sink} <- e")
    } else {
        format!("{{ let m = e; {sink} <- m }}")
    };
    let stmts = [
        format!("let {sink}: Error<Any> = never()"),
        format!("catch(e) {handler}"),
        format!("let {count} = i64:0"),
        format!("{count} <- {sink} ~ ({count} + i64:1)"),
    ];
    ctx.push(count, I64);
    stmts
}

/// A [`catch_counter`] and a checked-arithmetic raise it handles: from
/// the block itself, or from a lambda called in it (the handler follows
/// the call).
pub(super) fn gen_catch_slot(ctx: &mut GenCtx, rng: &mut Rng) -> Vec<String> {
    let mut stmts = Vec::from(catch_counter(ctx, rng));
    let op = *rng.pick(&["+?", "-?", "*?", "/?", "%?"]);
    let a = exprs::gen_typed(ctx, rng, &I64, 1);
    let b = exprs::gen_typed(ctx, rng, &I64, 1);
    let raised = ctx.fresh();
    if chance(rng, 0.5) {
        stmts.push(format!("let {raised} = ({a} {op} {b})?"));
    } else {
        let f = ctx.fresh();
        let x = ctx.fresh();
        stmts.push(format!("let {f} = |{x}: i64| -> i64 ({x} {op} {b})?"));
        stmts.push(format!("let {raised} = {f}({a})"));
    }
    ctx.push(raised, I64);
    stmts
}

/// Reference statements: `let r = &<target>` (a visible scalar binding,
/// a place, a moving element, a select arm's own `let` or a callback
/// slot's parameter, else a fresh literal), then sometimes store the
/// ref in a tuple or write through it with a literal RHS (a
/// self-reading RHS re-fires every cycle and never quiesces). The arm
/// sleeps and the slot is deleted in the second cycle while the ref
/// may still hold them. Reads are organic vocabulary from the binding
/// alone.
pub(super) fn gen_ref_stmts(
    ctx: &mut GenCtx,
    rng: &mut Rng,
    cfg: &GenCfg,
    stats: &mut GenStats,
) -> Vec<String> {
    stats.ref_op = true;
    let inner = types::scalar_type(rng);
    let mut stmts = Vec::new();
    let tgts = ctx.local_vars_of(&inner);
    let places = places_of(ctx, &inner);
    let arrays = ctx.local_vars_of(&GenType::Array(Box::new(inner.clone())));
    let (val, var_target) = if !arrays.is_empty() && rng.below(4) == 0 {
        // a moving reference: its key is a variable written below
        let (arr, key) = (arrays[rng.below(arrays.len())].to_string(), ctx.fresh());
        stmts.push(format!("let {key} = i64:0"));
        stmts.push(format!("{key} <- i64:-1"));
        (format!("&mut {arr}[{key}]"), true)
    } else if !places.is_empty() && rng.below(2) == 0 {
        (format!("&mut {}", places[rng.below(places.len())]), true)
    } else if !tgts.is_empty() && rng.below(3) != 0 {
        (format!("&mut {}", tgts[rng.below(tgts.len())]), true)
    } else if rng.below(3) == 0 {
        stats.ref_in_arm = true;
        let tgt = (!tgts.is_empty()).then(|| tgts[rng.below(tgts.len())].to_string());
        let mut local = || {
            let y = ctx.fresh();
            format!("{{ let {y} = {}; &mut {y} }}", types::literal(rng, &inner))
        };
        let (on, off) = (local(), tgt.map_or_else(&mut local, |t| format!("&mut {t}")));
        let sel = ctx.fresh();
        let first = rng.below(2) == 0;
        stmts.push(format!("let {sel} = {first}"));
        stmts.push(format!("{sel} <- {}", !first));
        (format!("select {sel} {{ true => {on}, false => {off} }}"), true)
    } else if rng.below(2) == 0 {
        stats.ref_in_slot = true;
        let (src, refs, x) = (ctx.fresh(), ctx.fresh(), ctx.fresh());
        let mut lit = || types::literal(rng, &inner);
        stmts.push(format!("let {src} = [{}, {}, {}]", lit(), lit(), lit()));
        stmts.push(format!("{src} <- [{}]", lit()));
        stmts.push(format!("let {refs} = array::map({src}, |{x}| &{x})"));
        let rty = GenType::Ref { inner: Box::new(inner.clone()), mutable: false };
        ctx.push(refs.clone(), GenType::Array(Box::new(rty)));
        (format!("{refs}[-1]$"), false)
    } else {
        (format!("&{}", types::literal(rng, &inner)), false)
    };
    let rty = GenType::Ref { inner: Box::new(inner.clone()), mutable: var_target };
    let r = ctx.name_for_bind(rng, cfg);
    stmts.push(format!("let {r} = {val}"));
    ctx.push(r.clone(), rty.clone());
    match rng.below(7) {
        0 => {
            let other = exprs::gen_typed(ctx, rng, &inner, 1);
            let t = ctx.fresh();
            stmts.push(format!("let {t} = ({r}, {other})"));
            ctx.push(t, GenType::Tuple(vec![rty, inner]));
        }
        // write-through requires a variable target, here or in a callee
        1 if var_target && rng.below(2) == 0 => {
            stmts.push(format!("*{r} <- {}", types::literal(rng, &inner)));
        }
        1 if var_target => {
            let w = ctx.fresh();
            let (t, lit) = (inner.render(), types::literal(rng, &inner));
            if rng.below(2) == 0 {
                stmts.push(format!("let {w} = |p: &mut {t}| *p <- {lit}"));
                stmts.push(format!("{w}({r})"));
            } else {
                // an optional writable argument, given and omitted
                stmts.push(format!(
                    "let {w} = |#p: [&mut {t}, null] = null| \
                     select p {{ null => null, q => *q <- {lit} }}"
                ));
                stmts.push(format!("{w}(#p: {r})"));
                stmts.push(format!("{w}()"));
            }
        }
        // array of refs; try_accessor reads it back
        2 => {
            let arr = ctx.fresh();
            stmts.push(format!("let {arr} = [{r}, {r}]"));
            ctx.push(arr, GenType::Array(Box::new(rty)));
        }
        // struct holding `&mut` with write-through
        3 if var_target => {
            stats.escaping_mut_ref = true;
            let (st, tmp) = (ctx.fresh(), ctx.fresh());
            let lit = types::literal(rng, &inner);
            stmts.push(format!("let {st} = {{ cell: {r}, n: i64:1 }}"));
            stmts.push(format!("let {tmp} = {st}.cell"));
            stmts.push(format!("*{tmp} <- {lit}"));
            ctx.push(st, GenType::Struct(vec![("cell".into(), rty), ("n".into(), I64)]));
        }
        // escaping `&mut` returned in struct/tuple or captured by a closure via `MutBox<'a>`
        4 if var_target => {
            stats.escaping_mut_ref = true;
            let (t, lit) = (inner.render(), types::literal(rng, &inner));
            let rd = ctx.fresh();
            if rng.below(2) == 0 {
                let (mk, p, loc, bx, tmp) =
                    (ctx.fresh(), ctx.fresh(), ctx.fresh(), ctx.fresh(), ctx.fresh());
                let init = exprs::gen_typed(ctx, rng, &inner, 1);
                stmts.push(format!(
                    "let {mk} = |{p}: {t}| {{ let {loc} = {p}; ({{ box_r: &mut {loc} }}, {loc}) }}"
                ));
                stmts.push(format!("let {bx} = {mk}({init})"));
                stmts.push(format!("let {tmp} = {bx}.0.box_r"));
                stmts.push(format!("*{tmp} <- {lit}"));
                stmts.push(format!("let {rd} = *{tmp}"));
            } else {
                let mb_ty = format_compact!("Mb{}", ctx.fresh());
                let (id, p, mb, cl, u) =
                    (ctx.fresh(), ctx.fresh(), ctx.fresh(), ctx.fresh(), ctx.fresh());
                stmts.push(format!("type {mb_ty}<'a> = &mut 'a"));
                stmts.push(format!("let {id} = |{p}: {mb_ty}<'a>| -> {mb_ty}<'a> {p}"));
                stmts.push(format!("let {mb}: {mb_ty}<{t}> = {id}({r})"));
                stmts.push(format!(
                    "let {cl} = |{u}: i64| -> {t} {{ *{mb} <- {u} ~ {lit}; *{mb} }}"
                ));
                stmts.push(format!("let {rd} = {cl}(i64:1)"));
            }
            ctx.push(rd, inner);
        }
        // symmetric ref-vs-array-union equality (`&v == [&v]` and `[&v] == &v`)
        5 => {
            stats.ref_union_eq = true;
            let rt = if var_target && rng.below(2) == 0 {
                format_compact!("&mut {}", inner.render())
            } else {
                format_compact!("&{}", inner.render())
            };
            let init = if rng.below(2) == 0 {
                format_compact!("[{r}]")
            } else {
                r.clone().into()
            };
            let (ru, eq1, eq2) = (ctx.fresh(), ctx.fresh(), ctx.fresh());
            stmts.push(format!("let {ru}: [{rt}, Array<{rt}>] = {init}"));
            stmts.push(format!("let {eq1} = ({r} == {ru}) == ({ru} == {r})"));
            stmts.push(format!("let {eq2} = ({r} != {ru}) == ({ru} != {r})"));
            ctx.push(eq1, GenType::Bool);
            ctx.push(eq2, GenType::Bool);
        }
        _ => {}
    }
    stmts
}

/// Places of type `ty` inside visible composite bindings: a struct field,
/// a tuple element, an array element or a map entry (a write through the
/// reference patches the root; a missing element or key addresses
/// nothing).
fn places_of(ctx: &GenCtx, ty: &GenType) -> Vec<String> {
    let mut out = Vec::new();
    for (name, t) in ctx.local_values() {
        match t {
            GenType::Struct(fs) => out.extend(
                fs.iter().filter(|(_, ft)| ft == ty).map(|(f, _)| format!("{name}.{f}")),
            ),
            GenType::Tuple(es) => out.extend(
                es.iter()
                    .enumerate()
                    .filter(|(_, e)| *e == ty)
                    .map(|(i, _)| format!("{name}.{i}")),
            ),
            GenType::Array(e) if **e == *ty => {
                out.push(format!("{name}[0]"));
                out.push(format!("{name}[1]"));
            }
            GenType::Map { key, val } if **val == *ty && **key == GenType::Str => {
                out.push(format!("{name}{{\"k0\"}}"));
                out.push(format!("{name}{{\"a\"}}"));
            }
            _ => (),
        }
    }
    out
}

/// A guaranteed-terminating `let rec` plus a call-site binding: the
/// base arm's `<= 0` guard terminates any argument sign, and call args
/// are small literals (runaway variants are mutation's job).
pub(super) fn gen_rec_lambda(
    ctx: &mut GenCtx,
    rng: &mut Rng,
    cfg: &GenCfg,
    stats: &mut GenStats,
) -> Vec<String> {
    stats.rec = true;
    let f = ctx.name_for_bind(rng, cfg);
    // Inside its own body `f` is the rec lambda: mask any shadowed
    // binding before generating the base expression, or the base could
    // reference `f` at the dead outer type.
    ctx.push_entry(f.clone(), super::Entry::Opaque);
    let n = ctx.fresh();
    let m = ctx.fresh();
    let shape = rng.below(6);
    if shape >= 4 {
        stats.fold_self_call = true;
        let ty = format_compact!("Ft{}", ctx.fresh());
        let p = ctx.fresh();
        let a = exprs::gen_typed(ctx, rng, &I64, 1);
        let b = exprs::gen_typed(ctx, rng, &I64, 1);
        let call = ctx.fresh();
        let stmts = if shape == 4 {
            vec![
                format!("type {ty} = [`Leaf(i64), `Branch(List<{ty}>)]"),
                format!(
                    "let rec {f} = |{p}: {ty}| -> i64 select {p} {{ \
                     `Leaf(x) => x, \
                     `Branch(cs) => list::fold(cs, i64:0, |acc, c| acc + {f}(c)) \
                     }}"
                ),
                format!(
                    "let {call} = {f}(`Branch([<`Leaf({a}), `Branch([<`Leaf({b}), `Leaf(i64:3)>])>]))"
                ),
            ]
        } else {
            vec![
                format!("type {ty} = [`Leaf(i64), `Node(Map<string, {ty}>)]"),
                format!(
                    "let rec {f} = |{p}: {ty}| -> i64 select {p} {{ \
                     `Leaf(x) => x, \
                     `Node(m) => map::fold(m, i64:0, |acc, c| acc + {f}(c)) \
                     }}"
                ),
                format!(
                    "let {call} = {f}(`Node({{\"a\" => `Leaf({a}), \"b\" => `Node({{\"c\" => `Leaf({b})}})}}))"
                ),
            ]
        };
        ctx.push(call, I64);
        return stmts;
    }
    // the tail loop's accumulator, which the base arm returns
    let acc = (shape == 1).then(|| ctx.fresh());
    let mark = ctx.mark();
    ctx.push(m.clone(), I64);
    if let Some(acc) = &acc {
        ctx.push(acc.clone(), I64);
    }
    let base = exprs::gen_typed(ctx, rng, &I64, 1);
    let base = match &acc {
        Some(acc) => format!("({base} + {acc})"),
        None => base,
    };
    ctx.truncate(mark);
    let (sig, stmt_args, step) = match shape {
        // non-tail
        0 => (
            format!("|{n}: i64| -> i64"),
            format!("{}", 1 + rng.below(12)),
            format!("({m} + {f}({m} - i64:1))"),
        ),
        // tail loop with an accumulator
        1 => {
            let acc = acc.as_ref().expect("the tail loop's accumulator");
            (
                format!("|{n}: i64, {acc}: i64| -> i64"),
                format!("{}, i64:0", 1 + rng.below(12)),
                format!("{f}({m} - i64:1, {acc} + {m})"),
            )
        }
        // pure tail
        2 => (
            format!("|{n}: i64| -> i64"),
            format!("{}", 1 + rng.below(12)),
            format!("{f}({m} - i64:1)"),
        ),
        // double recursion: keep the argument small
        _ => (
            format!("|{n}: i64| -> i64"),
            format!("{}", 1 + rng.below(10)),
            format!("({f}({m} - i64:1) + {f}({m} - i64:2))"),
        ),
    };
    // a tail shape whose base calls nothing (a call may hold per-call
    // memory, which no loop shares) and reads no reference (references
    // de-fuse) asserts its loop half the time: a JIT that stops building
    // it refuses (a body that cannot fuse is dropped unrecorded)
    let calls_or_derefs = base.contains("::")
        || base.as_bytes().windows(2).any(|w| {
            ((w[0].is_ascii_alphanumeric() || w[0] == b'_') && w[1] == b'(')
                || (w[0] == b'*' && w[1] != b' ')
        });
    let attr = match (shape, !calls_or_derefs && chance(rng, 0.5)) {
        (1 | 2, true) => "#[tail_recursive] ",
        _ => "",
    };
    let rec = format!(
        "{attr}let rec {f} = {sig} select {n} {{ {m} if {m} <= i64:0 => {base}, {m} => {step} }}"
    );
    // the rec lambda itself is not callable vocabulary: random extra call
    // sites risk deep double-recursion blowups
    let call = ctx.fresh();
    let stmts = vec![rec, format!("let {call} = {f}(i64:{stmt_args})")];
    ctx.push(call, I64);
    stmts
}

/// The members a kind union draws from: its type, a value of it over an
/// `i64` `{n}` and a string `{s}`, and its type-test arm reading an `i64`.
const KIND_MEMBERS: [(&str, &str, &str); 9] = [
    ("Array<i64>", "[{n}, {n}]", "Array<i64> as a => array::len(a)"),
    ("(i64, i64)", "({n}, {n})", "(i64, i64) as (x, y) => x + y"),
    ("List<i64>", "[<{n}>]", "List<i64> as l => list::len(l) + i64:100"),
    ("{a: i64, b: i64}", "{a: {n}, b: {n}}", "{a: i64, b: i64} as {a, b} => a * b"),
    ("`A(i64, i64)", "`A({n}, {n})", "`A(x, y) => x - y"),
    ("string", "{s}", "string as t => str::len(t)"),
    ("`S", "`S", "`S => i64:7"),
    ("i64", "{n}", "i64 as k => k"),
    ("f64", "cast<f64>({n})$", "f64 as f => cast<i64>(f)$"),
];

/// A union of members of different runtime forms (composite kinds, a
/// string beside a bare variant, two numeric types), annotated at its
/// let and read by one type-test arm per member, compared with `==`, and
/// a map's key unless it holds both numeric types, which have no order.
fn kind_union(ctx: &mut GenCtx, rng: &mut Rng, n: &str, s: &str) -> Vec<String> {
    let mut picked: Vec<usize> = (0..KIND_MEMBERS.len()).collect();
    rng.shuffle(&mut picked);
    picked.truncate(2 + rng.below(KIND_MEMBERS.len() - 1));
    let member = |i: usize| KIND_MEMBERS[i];
    let value = |i: usize| member(i).1.replace("{n}", n).replace("{s}", s);
    let ty = format!(
        "[{}]",
        picked.iter().map(|&i| member(i).0).collect::<Vec<_>>().join(", ")
    );
    let arms = picked.iter().map(|&i| member(i).2).collect::<Vec<_>>().join(", ");
    let (u, w, r, e, m) =
        (ctx.fresh(), ctx.fresh(), ctx.fresh(), ctx.fresh(), ctx.fresh());
    let (a, b) = (picked[rng.below(picked.len())], picked[rng.below(picked.len())]);
    let mut stmts = vec![
        format!("let {u}: {ty} = {}", value(a)),
        format!("let {w}: {ty} = {}", value(b)),
        format!("let {r} = select {u} {{ {arms} }}"),
        format!("let {e} = {u} == {w}"),
    ];
    ctx.push(r, I64);
    ctx.push(e, GenType::Bool);
    let numeric = picked.iter().filter(|&&i| matches!(member(i).0, "i64" | "f64"));
    if numeric.count() < 2 {
        stmts.push(format!("let {m} = map::len({{{u} => i64:1, {w} => i64:2}})"));
        ctx.push(m, I64);
    }
    stmts
}

/// Results that reach a let and a typed parameter before they are
/// consumed: a checked product bound as it is, and a `Result` built by a
/// select, annotated, and passed to a function that takes it.
fn result_lets(ctx: &mut GenCtx, n: &str, s: &str) -> Vec<String> {
    let (c, cr, f, p, v, r) =
        (ctx.fresh(), ctx.fresh(), ctx.fresh(), ctx.fresh(), ctx.fresh(), ctx.fresh());
    let stmts = vec![
        format!("let {c} = {n} *? {n}"),
        format!("let {cr} = select {c} {{ error as _ => i64:0, x => x }}"),
        format!(
            "let {f} = |{p}: Result<i64, `E(string)>| -> i64 \
             select {p} {{ error as _ => i64:-1, x => x }}"
        ),
        format!(
            "let {v}: Result<i64, `E(string)> = \
             select ({n} % i64:2) {{ i64:0 => error(`E({s})), _ => {n} }}"
        ),
        format!("let {r} = {f}({v})"),
    ];
    ctx.push(cr, I64);
    ctx.push(r, I64);
    stmts
}

/// Contravariant (`Consumer<'a>`, `OptConsumer<'a>`) and invariant
/// (`MutBox<'a>`) parametric typedefs exercised across subtype coercions and
/// generic wrappers.
fn gen_variance_typedefs(
    ctx: &mut GenCtx,
    rng: &mut Rng,
    stats: &mut GenStats,
    n: &str,
    s: &str,
) -> Vec<String> {
    stats.variance_typedef = true;
    let cons = format_compact!("Cons{}", ctx.fresh());
    let optc = format_compact!("OptC{}", ctx.fresh());
    let mbox = format_compact!("MBox{}", ctx.fresh());
    let (wide, narrow, use_c, optf, optg, cell, mb, pass, r) = (
        ctx.fresh(),
        ctx.fresh(),
        ctx.fresh(),
        ctx.fresh(),
        ctx.fresh(),
        ctx.fresh(),
        ctx.fresh(),
        ctx.fresh(),
        ctx.fresh(),
    );
    let invopt = format_compact!("InvOpt{}", ctx.fresh());
    let (invf, inv_pass, invg) = (ctx.fresh(), ctx.fresh(), ctx.fresh());
    let mut stmts = vec![
        format!("type {cons}<'a> = fn(x: 'a) -> i64"),
        format!(
            "let {wide}: {cons}<[i64, string]> = |x: [i64, string]| \
             select x {{ i64 as k => k, string as t => str::len(t) }}"
        ),
        format!("let {narrow}: {cons}<i64> = {wide}"),
        format!("let {use_c} = |c: {cons}<'a>, v: 'a| -> i64 c(v)"),
        format!("type {optc}<'a> = fn(?#d: 'a = i64, x: i64) -> i64"),
        format!(
            "let {optf}: {optc}<[i64, string]> = |#d = i64:1, x: i64| \
             x + select d {{ i64 as k => k, string as t => str::len(t) }}"
        ),
        format!("let {optg}: {optc}<i64> = {optf}"),
        format!("type {invopt}<'a> = fn(?#d: 'a, x: i64) -> i64"),
        format!("let {invf}: {invopt}<i64> = |#d: i64 = i64:2, x: i64| d + x"),
        format!("let {inv_pass} = |f: {invopt}<'a>| -> {invopt}<'a> f"),
        format!("let {invg} = {inv_pass}({invf})"),
        format!("type {mbox}<'a> = &mut 'a"),
        format!("let {cell} = {n}"),
        format!("let {mb}: {mbox}<i64> = &mut {cell}"),
        format!("let {pass} = |b: {mbox}<'a>| -> {mbox}<'a> b"),
    ];
    let mb2 = ctx.fresh();
    stmts.push(format!("let {mb2} = {pass}({mb})"));
    if !ctx.codecs && rng.below(2) == 0 {
        stmts.push(format!("*{mb2} <- i64:{}", 1 + rng.below(20)));
    }
    stmts.push(format!(
        "let {r} = {narrow}({n}) + {use_c}({wide}, {s}) + {optg}({n}) + {optg}(#d: i64:3, {n}) + {invg}({n}) + {invg}(#d: i64:4, {n}) + *{mb2}"
    ));
    ctx.push(r, I64);
    stmts
}

/// Mutually recursive typedef unions matched in `select`, including subtype
/// narrowing across nested recursive typedefs.
fn gen_nested_rec_typedef_select(
    ctx: &mut GenCtx,
    rng: &mut Rng,
    stats: &mut GenStats,
    n: &str,
    s: &str,
) -> Vec<String> {
    stats.nested_rec_typedef = true;
    let suf = ctx.fresh();
    let (sup_a, sup_b, sub_a, sub_b) = (
        format_compact!("SupA{suf}"),
        format_compact!("SupB{suf}"),
        format_compact!("SubA{suf}"),
        format_compact!("SubB{suf}"),
    );
    let (x, y, r) = (ctx.fresh(), ctx.fresh(), ctx.fresh());
    let init_x = match rng.below(3) {
        0 => format!("`Node(`Val({n}))"),
        1 => format!("`Node(`Str({s}))"),
        _ => format!("`Node(`Node(`Leaf({n})))"),
    };
    let init_y = if rng.below(2) == 0 {
        format!("`Node(`Val({n}))")
    } else {
        format!("({n}, {s})")
    };
    let stmts = vec![
        format!("type {sup_a} = [`Node({sup_b}), `Leaf(i64)]"),
        format!("type {sup_b} = [`Node({sup_a}), `Val(i64), `Str(string)]"),
        format!("type {sub_a} = [`Node({sub_b}), `Leaf(i64)]"),
        format!("type {sub_b} = [`Node({sub_a}), `Val(i64)]"),
        format!("let {x}: ({sup_a}, i64) = ({init_x}, {n})"),
        format!("let {y}: [{sup_a}, (i64, string)] = {init_y}"),
        format!(
            "let {r} = select {x} {{ \
               ({sub_a}, i64) as (v, k) => select v {{ \
                 `Node(`Val(m)) => m + k, \
                 `Node(`Node(`Leaf(m))) => m + k, \
                 `Node(`Node(`Node(_))) => k, \
                 `Leaf(m) => m \
               }}, \
               (_, k) => k \
             }} + select {y} {{ \
               {sup_a} as v => select v {{ \
                 `Node(`Val(m)) => m, \
                 `Node(`Str(t)) => str::len(t), \
                 `Node(`Node(_)) => i64:2, \
                 `Leaf(m) => m \
               }}, \
               (i64, string) as (k, t) => k + str::len(t) \
             }}"
        ),
    ];
    ctx.push(r, I64);
    stmts
}

/// Parameterized `Abstract<'a>` with `impl Cast`, `impl Eq`, and reverse
/// `impl Ord`, used as `Map` keys in `map::map`/`map::fold`/`map::find` and
/// cast through `Any` across matching and mismatched type parameters.
fn gen_param_abstract_map_cast(
    ctx: &mut GenCtx,
    rng: &mut Rng,
    stats: &mut GenStats,
    n: &str,
) -> Vec<String> {
    stats.param_abstract_cast = true;
    let suf = ctx.fresh();
    let bx = format_compact!("Bx{suf}");
    let vlt = format_compact!("Vl{suf}");
    let (m, m2, fsum, fkv, found, a, same, cross, ucast, blocked, jrt, prt, strip, r) = (
        ctx.fresh(),
        ctx.fresh(),
        ctx.fresh(),
        ctx.fresh(),
        ctx.fresh(),
        ctx.fresh(),
        ctx.fresh(),
        ctx.fresh(),
        ctx.fresh(),
        ctx.fresh(),
        ctx.fresh(),
        ctx.fresh(),
        ctx.fresh(),
        ctx.fresh(),
    );
    let k1 = 1 + rng.below(5);
    let k2 = k1 + 1 + rng.below(5);
    let stmts = vec![
        format!("type {bx}<'a> = Abstract<'a>"),
        format!(
            "impl Cast for {bx}<i64> {{ let to_value = |b: {bx}<i64>| b.0 + i64:10 }}"
        ),
        format!("impl Cast for {bx}<string> {{}}"),
        format!("impl Eq for {bx}<i64> {{ let eq = |x, y| x.0 == y.0 }}"),
        format!(
            "impl Ord for {bx}<i64> {{ let cmp = |x, y| select x.0 > y.0 {{ \
             true => `Less, \
             false => select x.0 == y.0 {{ true => `Equal, false => `Greater }} }} }}"
        ),
        format!(
            "let {m}: Map<{bx}<i64>, i64> = {{{bx}({n}) => i64:{k1}, {bx}({n} + i64:1) => i64:{k2}}}"
        ),
        format!("let {m2} = map::map({m}, |v| v + i64:1)"),
        format!("let {fsum} = map::fold({m2}, i64:0, |acc, v| acc + v)"),
        format!("let {fkv} = map::fold_kv({m2}, i64:0, |acc, k, v| acc + k.0 + v)"),
        format!(
            "let {found} = select map::find({m2}, |v| v > i64:0) {{ null as _ => i64:0, v => v }}"
        ),
        format!("let {a}: Any = {bx}({n})"),
        format!("let {same} = cast<{bx}<i64>>({a})$.0"),
        format!("let {cross} = str::len(cast<{bx}<string>>({a})$.0)"),
        format!(
            "let {ucast} = select cast<[{bx}<string>, null]>({a})$ {{ \
             {bx}<string> as b => str::len(b.0), null as _ => i64:0 }}"
        ),
        format!("type {vlt}<'a> = Abstract<'a>"),
        format!("impl Cast for {vlt}<string> {{}}"),
        format!(
            "let {blocked} = {{ let va: Any = {vlt}({n}); \
             select cast<{vlt}<string>>(va) {{ error as _ => i64:1, _ => i64:0 }} }}"
        ),
    ];
    let mut stmts = stmts;
    if ctx.codecs {
        stmts.push(format!(
            "let {jrt}: i64 = {{ \
               let s = json::write_str({bx}({n}))$; \
               let back: {bx}<i64> = json::read(s)$; \
               back.0 }}"
        ));
        stmts.push(format!(
            "let {prt}: i64 = {{ \
               let bs = pack::write_bytes({bx}(\"ok\"))$; \
               let back: {bx}<string> = pack::read(bs)$; \
               str::len(back.0) }}"
        ));
        stmts.push(format!(
            "let {strip}: i64 = {{ \
               let bs = pack::write_bytes([{bx}({n})])$; \
               let arr: Array<Any> = pack::read(bs)$; \
               let elem = arr[i64:0]$; \
               select elem {{ i64 as k => k, _ => i64:-1 }} }}"
        ));
        stmts.push(format!(
            "let {r} = {fsum} + {fkv} + {found} + {same} + {cross} + {ucast} + {blocked} + {jrt} + {prt} + {strip}"
        ));
    } else {
        stmts.push(format!(
            "let {r} = {fsum} + {fkv} + {found} + {same} + {cross} + {ucast} + {blocked}"
        ));
    }
    ctx.push(r, I64);
    stmts
}

/// `array::fold`/`list::fold`/`map::fold` with `never()` as initializer across
/// tuple, string, float, bool, and scalar accumulators (observed via `println`
/// so bottom does not blank the enclosing tail).
fn gen_fold_bottom_init(
    ctx: &mut GenCtx,
    rng: &mut Rng,
    stats: &mut GenStats,
    n: &str,
) -> Vec<String> {
    stats.fold_bottom_init = true;
    let bot = format_compact!("Bot{}", ctx.fresh());
    let (df, ok) = (ctx.fresh(), ctx.fresh());
    let kind = rng.below(3);
    let fold_expr = match rng.below(5) {
        0 => match kind {
            0 => format!(
                "array::fold([{n}, i64:2], b, |a: (i64, i64), x| (a.0 + x, a.1 + i64:1))"
            ),
            1 => format!(
                "list::fold([<{n}, i64:2>], b, |a: (i64, i64), x| (a.0 + x, a.1 + i64:1))"
            ),
            _ => format!(
                "map::fold({{\"k\" => {n}}}, b, |a: (i64, i64), x| (a.0 + x, a.1 + i64:1))"
            ),
        },
        1 => match kind {
            0 => format!("array::fold([{n}, i64:2], b, |a: string, x| \"[a][x]\")"),
            1 => format!("list::fold([<{n}, i64:2>], b, |a: string, x| \"[a][x]\")"),
            _ => format!("map::fold({{\"k\" => {n}}}, b, |a: string, x| \"[a][x]\")"),
        },
        2 => match kind {
            0 => format!("array::fold([{n}, i64:2], b, |a: f64, x| a + f64:1.0)"),
            1 => format!("list::fold([<{n}, i64:2>], b, |a: f64, x| a + f64:1.0)"),
            _ => format!("map::fold({{\"k\" => {n}}}, b, |a: f64, x| a + f64:1.0)"),
        },
        3 => match kind {
            0 => format!("array::fold([{n}, i64:2], b, |a: bool, x| a && (x > i64:0))"),
            1 => format!("list::fold([<{n}, i64:2>], b, |a: bool, x| a && (x > i64:0))"),
            _ => format!("map::fold({{\"k\" => {n}}}, b, |a: bool, x| a && (x > i64:0))"),
        },
        _ => match kind {
            0 => format!("array::fold([{n}, i64:2], b, |a: i32, x| a + i32:1)"),
            1 => format!("list::fold([<{n}, i64:2>], b, |a: i32, x| a + i32:1)"),
            _ => format!("map::fold({{\"k\" => {n}}}, b, |a: i32, x| a + i32:1)"),
        },
    };
    let stmts = vec![
        format!("type {bot} = _"),
        format!("let {df} = {{ let b: {bot} = never(); {fold_expr} }}"),
        format!("println(\"[{df}]\")"),
        format!("let {ok} = {n} + i64:1"),
    ];
    ctx.push(ok, I64);
    stmts
}

/// Constructor trait with optional labeled / reordered arguments and positional
/// `self<'a>`, implemented for `Array<'_>`, `List<'_>`, and a 2-hop alias to a
/// local abstract container.
fn gen_ctor_labeled_trait(
    ctx: &mut GenCtx,
    rng: &mut Rng,
    stats: &mut GenStats,
    n: &str,
) -> Vec<String> {
    stats.ctor_labeled_trait = true;
    stats.alias_trait_target = true;
    let suf = ctx.fresh();
    let tr = format_compact!("CTr{suf}");
    let bag = format_compact!("Bag{suf}");
    let bag1 = format_compact!("BagA{suf}");
    let bag2 = format_compact!("BagB{suf}");
    let r = ctx.fresh();
    let disp = ctx.fresh();
    let by = 1 + rng.below(7);
    let sc = 1 + rng.below(4);
    let seal = if rng.below(2) == 0 { "#[sealed]\n" } else { "" };
    let stmts = vec![
        format!(
            "{seal}trait {tr} {{ \
               val step: fn(?#by: i64, ?#scale: i64, self<'a>, extra: i64) -> i64; \
               val at_second: fn(?#off: i64, k: i64, self<'a>) -> i64 \
             }}"
        ),
        format!(
            "impl {tr} for Array<'_> {{ \
               let step = |#by = i64:10, #scale = i64:2, xs, extra| array::len(xs) * scale + by + extra; \
               let at_second = |#off = i64:1, k, xs| array::len(xs) + k + off \
             }}"
        ),
        format!(
            "impl {tr} for List<'_> {{ \
               let step = |#by = i64:5, #scale = i64:3, xs, extra| list::len(xs) * scale + by + extra; \
               let at_second = |#off = i64:2, k, xs| list::len(xs) + k + off \
             }}"
        ),
        format!("type {bag}<'a> = Abstract<Array<'a>>"),
        format!("type {bag1}<'a> = {bag}<'a>"),
        format!("type {bag2}<'a> = {bag1}<'a>"),
        format!(
            "impl {tr} for {bag2}<'_> {{ \
               let step = |#by = i64:7, #scale = i64:4, b, extra| array::len(b.0) * scale + by + extra; \
               let at_second = |#off = i64:3, k, b| array::len(b.0) + k + off \
             }}"
        ),
        format!("let {disp} = |c: {tr}, k: i64| {tr}::step(c, k)"),
        format!(
            "let {r} = {tr}::step([{n}, i64:1], i64:3) \
             + {tr}::step(#by: i64:{by}, [{n}], i64:2) \
             + {tr}::step(#scale: i64:{sc}, #by: i64:{by}, [<{n}, i64:4>], i64:1) \
             + {tr}::step(#scale: i64:{sc}, {bag}([{n}, i64:2]), i64:5) \
             + {tr}::at_second({n}, [{n}]) \
             + {tr}::at_second(#off: i64:{by}, {n}, [<{n}>]) \
             + {disp}([{n}], i64:2) \
             + {disp}([<{n}, i64:3>], i64:4) \
             + {disp}({bag}([{n}]), i64:6)"
        ),
    ];
    ctx.push(r, I64);
    stmts
}

/// A value of a shape `random_type` never draws, built and consumed in
/// place, its consumer bound as an `i64`: a primitive union read by a
/// type test, an option of a composite, a variant nested in a struct, a
/// recursive typedef with a `let rec` builder and consumer, a union of
/// runtime forms, Results bound before they are consumed, contravariant /
/// invariant typedefs, nested recursive typedef unions, parameterized abstract
/// `Cast`/`Eq`/`Ord` maps, nested partial struct patterns, bottom-init folds,
/// or constructor traits with optional labeled arguments.
pub(super) fn gen_shape_template(
    ctx: &mut GenCtx,
    rng: &mut Rng,
    stats: &mut GenStats,
) -> Vec<String> {
    stats.shape = true;
    let n = exprs::gen_typed(ctx, rng, &I64, 1);
    let s = exprs::gen_typed(ctx, rng, &GenType::Str, 1);
    match rng.below(12) {
        4 => {
            stats.kind_union = true;
            return kind_union(ctx, rng, &n, &s);
        }
        5 => {
            stats.result_let = true;
            return result_lets(ctx, &n, &s);
        }
        6 => return gen_variance_typedefs(ctx, rng, stats, &n, &s),
        7 => return gen_nested_rec_typedef_select(ctx, rng, stats, &n, &s),
        8 => return gen_param_abstract_map_cast(ctx, rng, stats, &n),
        9 => {
            stats.nested_partial_struct = true;
            let r = ctx.fresh();
            let sel = patterns::nested_partial_struct_select(ctx, rng, 1);
            ctx.push(r.clone(), I64);
            return vec![format!("let {r} = {sel}")];
        }
        10 => return gen_fold_bottom_init(ctx, rng, stats, &n),
        11 => return gen_ctor_labeled_trait(ctx, rng, stats, &n),
        _ => (),
    }
    let v = ctx.fresh();
    let r = ctx.fresh();
    let stmts = match rng.below(4) {
        0 => {
            let init = if rng.below(2) == 0 { n } else { s };
            vec![
                format!("let {v}: [i64, string] = {init}"),
                format!(
                    "let {r} = select {v} {{ i64 as x => x, string as t => str::len(t) }}"
                ),
            ]
        }
        1 => {
            let init = if rng.below(3) == 0 {
                "null".to_string()
            } else {
                format!("({n}, {s})")
            };
            vec![
                format!("let {v}: [(i64, string), null] = {init}"),
                format!(
                    "let {r} = select {v} {{ null as _ => i64:-1, (x, t) => x + str::len(t) }}"
                ),
            ]
        }
        2 => {
            let tag =
                if rng.below(2) == 0 { format!("`A({n})") } else { "`B".to_string() };
            vec![
                format!(
                    "let {v}: {{ k: [`A(i64), `B], w: string }} = {{ k: {tag}, w: {s} }}"
                ),
                format!(
                    "let {r} = select {v}.k {{ `A(x) => x + str::len({v}.w), `B => str::len({v}.w) }}"
                ),
            ]
        }
        _ => {
            let t = format!("L{}", ctx.fresh());
            let build = ctx.fresh();
            let sum = ctx.fresh();
            let k = rng.below(8);
            vec![
                format!("type {t} = [`Cons(i64, {t}), `Nil]"),
                format!(
                    "let rec {build} = |m: i64, x: i64| -> {t} select m {{ i64:0 => `Nil, m => `Cons(x, {build}(m - i64:1, x)) }}"
                ),
                format!(
                    "let rec {sum} = |l: {t}| -> i64 select l {{ `Nil => i64:0, `Cons(h, tl) => h + {sum}(tl) }}"
                ),
                format!("let {v} = {build}(i64:{k}, {n})"),
                format!("let {r} = {sum}({v})"),
            ]
        }
    };
    ctx.push(r, I64);
    stmts
}

/// Sibling calls of one `queuefn` wrapper, each its own `let`, fewer
/// released than made: the first runs at once and a counter trigger fires
/// once after birth for each of the next `credits - 1` (its birth fire
/// releases nothing). The calls reach one ORDERED builtin, so the first in
/// program order run and the rest stay queued whatever forks around them.
/// The queued ones print, so a reordered call shows as another left queued.
pub(super) fn gen_queuefn_siblings(ctx: &mut GenCtx, rng: &mut Rng) -> Vec<String> {
    let (qf, x, t) = (ctx.fresh(), ctx.fresh(), ctx.fresh());
    let n = 2 + rng.below(3);
    let credits = 1 + rng.below(n - 1);
    let body = exprs::gen_typed(ctx, rng, &I64, 1);
    let mut stmts = vec![
        format!("let {t} = i64:0"),
        format!(
            "{t} <- select {t} {{ s if s < i64:{} => s + i64:1, _ => never() }}",
            credits - 1
        ),
        format!("let {qf} = queuefn(#clock: {t}, |{x}: i64| -> i64 {x} + {body})"),
    ];
    let calls: Vec<(String, String)> = (0..n)
        .map(|_| (ctx.fresh(), format!("{qf}({})", exprs::gen_typed(ctx, rng, &I64, 1))))
        .collect();
    ctx.push_entry(qf, super::Entry::Opaque);
    for (i, (c, call)) in calls.into_iter().enumerate() {
        stmts.push(format!("let {c} = {call}"));
        match i < credits {
            true => ctx.push(c, I64),
            false => {
                stmts.push(format!("println(\"[{c}]\")"));
                ctx.push_entry(c, super::Entry::Opaque);
            }
        }
    }
    stmts
}

#[cfg(test)]
mod test {
    use super::*;
    use crate::{Outcome, check_only, run_program};
    use graphix_package_core::testing::Mode;
    use std::time::Duration;

    /// Every call the queuefn template types as a value is released, so a
    /// tail reading all of them fires.
    #[tokio::test(flavor = "multi_thread", worker_threads = 2)]
    async fn queuefn_typed_calls_are_released() {
        let mut rng = Rng::new(0x9fe);
        let (mut progs, mut fired) = (0, 0);
        while progs < 12 {
            let mut ctx = GenCtx::new();
            let stmts = gen_queuefn_siblings(&mut ctx, &mut rng);
            let released = ctx.vars_of(&I64);
            if released.len() < 2 {
                continue;
            }
            progs += 1;
            let prog = format!("{{ {}; [{}] }}", stmts.join("; "), released.join(", "));
            if let Outcome::Trace(t) =
                run_program(&prog, Mode::Interp, Duration::from_secs(60)).await
                && t.epochs.iter().any(|e| !e.events.is_empty())
            {
                fired += 1;
            }
        }
        assert!(
            fired * 4 >= progs * 3,
            "{fired} of {progs} programs fired every typed call"
        );
    }

    /// Kind unions and generated comparisons check: nothing orders a type
    /// holding two numeric types.
    #[tokio::test(flavor = "multi_thread", worker_threads = 2)]
    async fn generated_orderings_check() {
        let mut rng = Rng::new(0x0bd);
        let mut ctx = GenCtx::new();
        let mut stmts = Vec::new();
        for _ in 0..40 {
            stmts.extend(kind_union(&mut ctx, &mut rng, "i64:3", "\"a\""));
        }
        for i in 0..40000 {
            let b = exprs::gen_typed(&ctx, &mut rng, &GenType::Bool, 1);
            if b.contains("let l: [") {
                stmts.push(format!("let b{i} = {b}"));
            }
        }
        let prog = format!("{{ {}; i64:0 }}", stmts.join("; "));
        if let Err(e) = check_only(&prog, Duration::from_secs(120)).await {
            panic!("{e}\n{prog}")
        }
    }

    /// A tail shape whose base holds a catch, which the loop gate counts
    /// as state, never asserts its loop.
    #[test]
    fn tail_assertion_skips_catch_bases() {
        let (cfg, mut rng) = (GenCfg::default(), Rng::new(0xca7));
        let mut caught = 0;
        while caught < 10 {
            let mut ctx = GenCtx::new();
            let rec = gen_rec_lambda(&mut ctx, &mut rng, &cfg, &mut GenStats::default());
            if rec[0].contains("catch(") {
                caught += 1;
                assert!(!rec[0].starts_with("#[tail_recursive]"), "{}", rec[0]);
            }
        }
    }

    /// Every Wave 4 template in `funcs` and `patterns` parses, typechecks, and
    /// agrees across differential execution modes.
    #[tokio::test(flavor = "multi_thread", worker_threads = 2)]
    async fn wave4_func_and_shape_templates_check_and_run() {
        let timeout = Duration::from_secs(60);
        let cfg = GenCfg::default();
        let mut rng = Rng::new(0x5a4e);
        let mut progs: Vec<(&str, String)> = Vec::new();
        let wrap = |stmts: Vec<String>, tail: &str| {
            format!("{{ {}; {tail} }}", stmts.join("; "))
        };
        for _ in 0..8 {
            let mut ctx = GenCtx::new();
            let (vn, vs) = (ctx.fresh(), ctx.fresh());
            ctx.push(vn.clone(), I64);
            ctx.push(vs.clone(), GenType::Str);
            let mut pre = vec![format!("let {vn} = i64:5"), format!("let {vs} = \"hi\"")];
            let mut st = GenStats::default();
            pre.extend(gen_poly_opt_hof(&mut ctx, &mut rng, &mut st));
            progs.push(("poly_opt_hof", wrap(pre, &vn)));
        }
        for _ in 0..4 {
            let mut ctx = GenCtx::new();
            let mut st = GenStats::default();
            let stmts =
                gen_variance_typedefs(&mut ctx, &mut rng, &mut st, "i64:3", "\"ab\"");
            progs.push(("variance_typedefs", wrap(stmts, "i64:0")));
        }
        for _ in 0..4 {
            let mut ctx = GenCtx::new();
            let mut st = GenStats::default();
            let stmts = gen_nested_rec_typedef_select(
                &mut ctx, &mut rng, &mut st, "i64:3", "\"ab\"",
            );
            progs.push(("nested_rec_typedef", wrap(stmts, "i64:0")));
        }
        for _ in 0..4 {
            let mut ctx = GenCtx::new();
            let mut st = GenStats::default();
            let stmts = gen_param_abstract_map_cast(&mut ctx, &mut rng, &mut st, "i64:4");
            progs.push(("param_abstract_map_cast", wrap(stmts, "i64:0")));
        }
        for _ in 0..6 {
            let mut ctx = GenCtx::new();
            let mut st = GenStats::default();
            let stmts = gen_fold_bottom_init(&mut ctx, &mut rng, &mut st, "i64:4");
            progs.push(("fold_bottom_init", wrap(stmts, "i64:0")));
        }
        for _ in 0..4 {
            let mut ctx = GenCtx::new();
            let mut st = GenStats::default();
            let stmts = gen_ctor_labeled_trait(&mut ctx, &mut rng, &mut st, "i64:4");
            progs.push(("ctor_labeled_trait", wrap(stmts, "i64:0")));
        }
        for _ in 0..4 {
            let mut ctx = GenCtx::new();
            let mut st = GenStats::default();
            let stmts = gen_bool_error_qop(&mut ctx, &mut rng, &mut st);
            progs.push(("bool_error_qop", wrap(stmts, "i64:0")));
        }
        for _ in 0..4 {
            let mut ctx = GenCtx::new();
            let mut st = GenStats::default();
            let stmts = gen_shadowed_dyn_hof(&mut ctx, &mut rng, &mut st);
            progs.push(("shadowed_dyn_hof", wrap(stmts, "i64:0")));
        }
        for _ in 0..10 {
            let mut ctx = GenCtx::new();
            let sel = patterns::nested_partial_struct_select(&ctx, &mut rng, 1);
            progs.push(("nested_partial_struct", sel));
            let vn = ctx.fresh();
            ctx.push(vn.clone(), I64);
            let mut st = GenStats::default();
            let mut stmts = vec![format!("let {vn} = i64:7")];
            stmts.extend(gen_ref_stmts(&mut ctx, &mut rng, &cfg, &mut st));
            progs.push(("ref_stmts", wrap(stmts, &vn)));
        }
        let mut saw_fold_rec = 0;
        while saw_fold_rec < 6 {
            let mut ctx = GenCtx::new();
            let mut st = GenStats::default();
            let stmts = gen_rec_lambda(&mut ctx, &mut rng, &cfg, &mut st);
            if st.fold_self_call {
                saw_fold_rec += 1;
                progs.push(("fold_self_call", wrap(stmts, "i64:0")));
            }
        }
        let mut failures: Vec<String> = Vec::new();
        for (label, prog) in progs {
            if let Err(e) = check_only(&prog, timeout).await {
                failures.push(format!("{label} check_only failed: {e}\n{prog}"));
                continue;
            }
            if let Some(d) = crate::check(&prog, timeout).await {
                failures.push(format!("{label} diverged: {d:?}\n{prog}"));
                continue;
            }
            if label == "nested_partial_struct" {
                match crate::run_program(
                    &prog,
                    graphix_package_core::testing::Mode::Interp,
                    timeout,
                )
                .await
                {
                    crate::Outcome::Trace(t) if !t.epochs.is_empty() => {}
                    other => failures.push(format!(
                        "{label} produced no value (coverage hole?): {other:?}\n{prog}"
                    )),
                }
            }
        }
        assert!(
            failures.is_empty(),
            "{} template failure(s):\n\n{}",
            failures.len(),
            failures.join("\n---\n")
        );
    }
}
