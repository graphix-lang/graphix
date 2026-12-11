//! Select generation with patterns derived from the scrutinee's
//! [`GenType`], so exhaustiveness and dead-arm validity hold by
//! construction:
//!
//! ```text
//! select scrut {
//!   [0-2 guarded arms]            // first ⇒ can never be dead
//!   [0-1 bound or-arm]            // over a pair of one integer type
//!   [0-1 unguarded refutable arm] // only without an or-arm, which may cover it
//!   [final irrefutable arm]       // one refutable arm never exhausts
//! }
//! ```
//!
//! or a pair built for the or-arm, `select (a, b) { (l0, x) | (x, l1) =>
//! .., (y, z) => .. }`; or, for a variant scrutinee, full-coverage mode:
//! every tag exactly once, unguarded, with irrefutable payload patterns
//! and no trailing wildcard, two tags sometimes sharing an or-arm that
//! binds their one payload.

use super::{
    GenCtx, exprs,
    types::{self, GenType, I64},
};
use crate::mutate::Rng;
use compact_str::{CompactString, format_compact};

/// A generated pattern over one type: its text and whether it can fail
/// to match. The names it binds are pushed into the ctx.
struct Pat {
    text: String,
    refutable: bool,
}

/// A name not bound since `mark`.
fn bind_name(inner: &mut GenCtx, rng: &mut Rng, mark: usize) -> String {
    inner.name_avoiding(rng, |c, n| c.vars[mark..].iter().any(|(m, _)| m == n))
}

fn gen_pattern(
    inner: &mut GenCtx,
    rng: &mut Rng,
    ty: &GenType,
    depth: usize,
    force_irrefutable: bool,
    mark: usize,
) -> Pat {
    // leaf choices shared by every type: `_`, or a bind
    let leaf = |inner: &mut GenCtx, rng: &mut Rng| {
        if rng.below(4) == 0 {
            Pat { text: "_".into(), refutable: false }
        } else {
            let n = bind_name(inner, rng, mark);
            inner.push(n.clone(), ty.clone());
            Pat { text: n, refutable: false }
        }
    };
    match ty {
        // scalar literal leaves are the refutable base case (floats
        // excluded: a value match is vanishingly unlikely)
        t @ (GenType::Num(_) | GenType::Bool | GenType::Str) => {
            let lit_ok = !matches!(t, GenType::Num(n) if n.is_float());
            if lit_ok && !force_irrefutable && rng.below(2) == 0 {
                // sometimes an or-alternation of distinct literals; bool
                // excluded, since `true | false` completes coverage and
                // deadens the final arm
                if !matches!(t, GenType::Bool) && rng.below(4) == 0 {
                    let a = types::literal(rng, ty);
                    let mut b = types::literal(rng, ty);
                    for _ in 0..8 {
                        if b != a {
                            break;
                        }
                        b = types::literal(rng, ty);
                    }
                    if b != a {
                        return Pat { text: format!("{a} | {b}"), refutable: true };
                    }
                }
                let lit = types::literal(rng, ty);
                // sometimes captured: the name is the literal's value
                let text = match rng.below(4) {
                    0 => {
                        let n = bind_name(inner, rng, mark);
                        inner.push(n.clone(), ty.clone());
                        format!("{n}@ {lit}")
                    }
                    _ => lit,
                };
                Pat { text, refutable: true }
            } else {
                leaf(inner, rng)
            }
        }
        GenType::Map { .. } | GenType::Nullable(_) => leaf(inner, rng),
        GenType::Tuple(elems) if depth > 0 => {
            let parts: Vec<Pat> = elems
                .iter()
                .map(|e| gen_pattern(inner, rng, e, depth - 1, force_irrefutable, mark))
                .collect();
            let refutable = parts.iter().any(|p| p.refutable);
            let text: Vec<_> = parts.into_iter().map(|p| p.text).collect();
            Pat { text: format!("({})", text.join(", ")), refutable }
        }
        GenType::Struct(fields) if depth > 0 => {
            // sometimes a partial pattern naming a strict subset of fields
            let partial = fields.len() > 1 && rng.below(4) == 0;
            let named: Vec<&(String, GenType)> = match partial {
                false => fields.iter().collect(),
                true => {
                    let skip = rng.below(fields.len());
                    fields
                        .iter()
                        .enumerate()
                        .filter(|(i, _)| *i != skip)
                        .map(|(_, f)| f)
                        .collect()
                }
            };
            let parts: Vec<(String, Pat)> = named
                .into_iter()
                .map(|(f, t)| {
                    (
                        f.clone(),
                        gen_pattern(inner, rng, t, depth - 1, force_irrefutable, mark),
                    )
                })
                .collect();
            let refutable = parts.iter().any(|(_, p)| p.refutable);
            let mut text: Vec<_> =
                parts.into_iter().map(|(f, p)| format!("{f}: {}", p.text)).collect();
            if partial {
                text.push("..".into());
            }
            Pat { text: format!("{{{}}}", text.join(", ")), refutable }
        }
        GenType::Variant(tags) if !force_irrefutable => {
            let (tag, args) = &tags[rng.below(tags.len())];
            let text = if args.is_empty() {
                format!("`{tag}")
            } else {
                let parts: Vec<_> = args
                    .iter()
                    .map(|t| {
                        gen_pattern(inner, rng, t, depth.saturating_sub(1), false, mark)
                            .text
                    })
                    .collect();
                format!("`{tag}({})", parts.join(", "))
            };
            // refutable even as the only tag pattern: unions have ≥2 tags
            Pat { text, refutable: true }
        }
        GenType::List(e) if !force_irrefutable && depth > 0 => {
            // same one-slice-arm-per-select structure as Array; no suffix
            // form exists for lists
            match rng.below(3) {
                0 => Pat { text: "[<>]".into(), refutable: true },
                1 => {
                    let p = gen_pattern(inner, rng, e, depth - 1, true, mark);
                    Pat { text: format!("[<{}>]", p.text), refutable: true }
                }
                _ => {
                    let p = gen_pattern(inner, rng, e, depth - 1, true, mark);
                    let tl = bind_name(inner, rng, mark);
                    inner.push(tl.clone(), ty.clone());
                    Pat { text: format!("[<{}, {tl}..>]", p.text), refutable: true }
                }
            }
        }
        GenType::Array(e) if !force_irrefutable && depth > 0 => {
            // exactly one slice arm is ever emitted per select, and each
            // shape leaves lengths uncovered, so a final bind-all is never dead
            match rng.below(5) {
                0 => Pat { text: "[]".into(), refutable: true },
                // plain binds: a `_` or a structure in one element infers a
                // predicate the other's does not share
                3 => {
                    let a = bind_name(inner, rng, mark);
                    inner.push(a.clone(), (**e).clone());
                    let b = bind_name(inner, rng, mark);
                    inner.push(b.clone(), (**e).clone());
                    Pat { text: format!("[{a}, {b}]"), refutable: true }
                }
                4 => {
                    let init = bind_name(inner, rng, mark);
                    inner.push(init.clone(), ty.clone());
                    let p = gen_pattern(inner, rng, e, depth - 1, true, mark);
                    Pat { text: format!("[{init}.., {}]", p.text), refutable: true }
                }
                1 => {
                    let p = gen_pattern(inner, rng, e, depth - 1, true, mark);
                    Pat { text: format!("[{}]", p.text), refutable: true }
                }
                _ => {
                    let p = gen_pattern(inner, rng, e, depth - 1, true, mark);
                    let tl = bind_name(inner, rng, mark);
                    inner.push(tl.clone(), ty.clone());
                    Pat { text: format!("[{}, {tl}..]", p.text), refutable: true }
                }
            }
        }
        _ => leaf(inner, rng),
    }
}

/// One arm: pattern (+ optional guard) over `scrut_ty`, body of `ty`,
/// generated in a scope clone so arm binds don't leak.
fn gen_arm(
    ctx: &GenCtx,
    rng: &mut Rng,
    scrut_ty: &GenType,
    ty: &GenType,
    depth: usize,
    force_irrefutable: bool,
    guarded: bool,
) -> (String, bool) {
    let mut inner = ctx.clone();
    let mark = inner.mark();
    let mut pat = gen_pattern(&mut inner, rng, scrut_ty, 2, force_irrefutable, mark);
    // sometimes a capture of the whole match; a tag pattern's capture has
    // the narrowed tag's type, not the union's, so it only masks
    let structure =
        pat.text.starts_with(['(', '{', '[', '`']) && !pat.text.contains(" | ");
    if rng.below(8) == 0 && structure && !pat.text.contains('@') {
        let n = bind_name(&mut inner, rng, mark);
        match scrut_ty {
            GenType::Variant(_) => inner.push_entry(n.clone(), super::Entry::Opaque),
            t => inner.push(n.clone(), t.clone()),
        }
        pat.text = format!("{n}@ {}", pat.text);
    }
    let guard = if guarded {
        format!(" if {}", exprs::gen_typed(&inner, rng, &GenType::Bool, 1))
    } else {
        String::new()
    };
    let body = exprs::gen_typed(&inner, rng, ty, depth);
    (format!("{}{guard} => {body}", pat.text), pat.refutable)
}

/// Maybe wrap an expression of `ty` in a `select`. The scrutinee is a
/// visible composite/variant/scalar binding when one exists (that's
/// where destructuring bites), else a fresh numeric expression.
pub(super) fn maybe_select(
    ctx: &GenCtx,
    rng: &mut Rng,
    ty: &GenType,
    depth: usize,
) -> Option<String> {
    if depth == 0 || rng.below(4) != 0 {
        return None;
    }
    let d = depth - 1;
    // scrutinee: prefer a var whose type has pattern structure
    let structured: Vec<(&str, &GenType)> = ctx
        .visible_values()
        .into_iter()
        .filter(|(_, t)| match t {
            GenType::Tuple(_)
            | GenType::Struct(_)
            | GenType::Variant(_)
            | GenType::Array(_)
            | GenType::List(_)
            | GenType::Nullable(_)
            | GenType::Union(_)
            | GenType::Bool
            | GenType::Str => true,
            GenType::Num(n) => !n.is_float(),
            _ => false,
        })
        .collect();
    let (scrut, scrut_ty) = if !structured.is_empty() && rng.below(10) < 7 {
        let (n, t) = structured[rng.below(structured.len())];
        (n.to_string(), t.clone())
    } else {
        (exprs::gen_typed(ctx, rng, &I64, d), I64)
    };
    if rng.below(16) == 0 {
        return Some(or_pair_select(ctx, rng, ty, d));
    }
    if *ty == I64 && rng.below(20) == 0 {
        return Some(nested_partial_struct_select(ctx, rng, d));
    }
    // nullable coverage mode: null arm + value type-match arm, no wildcard
    if let GenType::Nullable(t) = &scrut_ty {
        if t.is_scalar() && rng.below(2) == 0 {
            let null_body = exprs::gen_typed(ctx, rng, ty, d);
            let mut inner = ctx.clone();
            let mark = inner.mark();
            let n = bind_name(&mut inner, rng, mark);
            inner.push(n.clone(), (**t).clone());
            let val_body = exprs::gen_typed(&inner, rng, ty, d);
            return Some(format!(
                "select {scrut} {{ null as _ => {null_body}, {} as {n} => {val_body} }}",
                t.render()
            ));
        }
    }
    // list ladder mode: `[<>]` + `[<h, t..>]` cover every length, no wildcard
    if let GenType::List(e) = &scrut_ty {
        if rng.below(2) == 0 {
            let mut arms: Vec<String> = Vec::new();
            for _ in 0..rng.below(2) {
                let (a, _) = gen_arm(ctx, rng, &scrut_ty, ty, d, false, true);
                arms.push(a);
            }
            let nil_body = exprs::gen_typed(ctx, rng, ty, d);
            let mut inner = ctx.clone();
            let mark = inner.mark();
            let h = bind_name(&mut inner, rng, mark);
            inner.push(h.clone(), (**e).clone());
            let t = bind_name(&mut inner, rng, mark);
            inner.push(t.clone(), scrut_ty.clone());
            let cons_body = exprs::gen_typed(&inner, rng, ty, d);
            arms.push(format!("[<>] => {nil_body}"));
            arms.push(format!("[<{h}, {t}..>] => {cons_body}"));
            return Some(format!("select {scrut} {{ {} }}", arms.join(", ")));
        }
    }
    if let GenType::Array(e) = &scrut_ty
        && rng.below(2) == 0
    {
        return Some(array_ladder(ctx, rng, &scrut, &scrut_ty, e, ty, d));
    }
    if let GenType::Union(members) = &scrut_ty
        && rng.below(4) != 0
    {
        return Some(union_select(ctx, rng, &scrut, members, ty, d));
    }
    if let GenType::Variant(tags) = &scrut_ty
        && rng.below(2) == 0
    {
        return Some(full_coverage_select(ctx, rng, &scrut, &scrut_ty, tags, ty, d));
    }
    // general mode: guarded arms first, then ≤1 unguarded refutable,
    // then the irrefutable final
    Some(general_select(ctx, rng, scrut, scrut_ty, ty, d))
}

/// A select over a pair of one integer type built for a bound or-arm:
/// `(l0, x) | (x, l1)`, then a final arm binding both.
fn or_pair_select(ctx: &GenCtx, rng: &mut Rng, ty: &GenType, d: usize) -> String {
    let nt = loop {
        let t = types::numeric_type(rng);
        if !matches!(&t, GenType::Num(n) if n.is_float()) {
            break t;
        }
    };
    let (a, b) = (exprs::gen_typed(ctx, rng, &nt, d), exprs::gen_typed(ctx, rng, &nt, d));
    let (l0, l1) = (types::literal(rng, &nt), types::literal(rng, &nt));
    let mut inner = ctx.clone();
    let mark = inner.mark();
    let x = bind_name(&mut inner, rng, mark);
    inner.push(x.clone(), nt.clone());
    let or_body = exprs::gen_typed(&inner, rng, ty, d);
    let mut inner = ctx.clone();
    let y = bind_name(&mut inner, rng, mark);
    inner.push(y.clone(), nt.clone());
    let z = bind_name(&mut inner, rng, mark);
    inner.push(z.clone(), nt.clone());
    let fin = exprs::gen_typed(&inner, rng, ty, d);
    format!(
        "select ({a}, {b}) {{ ({l0}, {x}) | ({x}, {l1}) => {or_body}, ({y}, {z}) => {fin} }}"
    )
}

/// A select over an array whose slice patterns' lengths cover it with no
/// final arm: `[]` then a head and a rest, a one-element arm then a two-
/// element head and a rest, or an init and a last.
fn array_ladder(
    ctx: &GenCtx,
    rng: &mut Rng,
    scrut: &str,
    scrut_ty: &GenType,
    elt: &GenType,
    ty: &GenType,
    d: usize,
) -> String {
    let mut arms = vec![format!("[] => {}", exprs::gen_typed(ctx, rng, ty, d))];
    // each arm's binds, element or rest, in pattern order
    let shapes: &[&[bool]] = match rng.below(3) {
        0 => &[&[false, true]],
        1 => &[&[false], &[false, false, true]],
        _ => &[&[true, false]],
    };
    for shape in shapes {
        let mut inner = ctx.clone();
        let mark = inner.mark();
        let mut parts = Vec::new();
        for &rest in *shape {
            let n = bind_name(&mut inner, rng, mark);
            let (p, t) =
                if rest { (format!("{n}.."), scrut_ty) } else { (n.clone(), elt) };
            inner.push(n, t.clone());
            parts.push(p);
        }
        let body = exprs::gen_typed(&inner, rng, ty, d);
        arms.push(format!("[{}] => {body}", parts.join(", ")));
    }
    format!("select {scrut} {{ {} }}", arms.join(", "))
}

/// A select over a variant value covering every tag once, with no
/// wildcard (guarded arms may precede it; two consecutive tags sometimes
/// share an or-arm).
pub(super) fn full_coverage_select(
    ctx: &GenCtx,
    rng: &mut Rng,
    scrut: &str,
    scrut_ty: &GenType,
    tags: &[(String, Vec<GenType>)],
    ty: &GenType,
    d: usize,
) -> String {
    let mut arms: Vec<String> = Vec::new();
    for _ in 0..rng.below(2) {
        let (a, _) = gen_arm(ctx, rng, scrut_ty, ty, d, false, true);
        arms.push(a);
    }
    let wild_text = |tag: &str, nargs: usize| {
        if nargs == 0 {
            format!("`{tag}")
        } else {
            format!("`{tag}({})", vec!["_"; nargs].join(", "))
        }
    };
    let mut i = 0;
    while i < tags.len() {
        let mut inner = ctx.clone();
        let mark = inner.mark();
        // sometimes group two consecutive tags into one or-arm; one
        // payload of one type each binds the same name, others bind nothing
        if i + 1 < tags.len() && rng.below(3) == 0 {
            let (t0, a0) = &tags[i];
            let (t1, a1) = &tags[i + 1];
            let text = if a0.len() == 1 && a1.len() == 1 && a0[0] == a1[0] {
                let x = bind_name(&mut inner, rng, mark);
                inner.push(x.clone(), a0[0].clone());
                format!("`{t0}({x}) | `{t1}({x})")
            } else {
                format!("{} | {}", wild_text(t0, a0.len()), wild_text(t1, a1.len()))
            };
            let body = exprs::gen_typed(&inner, rng, ty, d);
            arms.push(format!("{text} => {body}"));
            i += 2;
        } else {
            let (tag, args) = &tags[i];
            let text = if args.is_empty() {
                format!("`{tag}")
            } else {
                let parts: Vec<_> = args
                    .iter()
                    .map(|t| gen_pattern(&mut inner, rng, t, 1, true, mark).text)
                    .collect();
                format!("`{tag}({})", parts.join(", "))
            };
            let body = exprs::gen_typed(&inner, rng, ty, d);
            arms.push(format!("{text} => {body}"));
            i += 1;
        }
    }
    format!("select {scrut} {{ {} }}", arms.join(", "))
}

/// A select over a union of runtime forms: one type-test arm per member
/// in random order, a tuple or struct member sometimes destructured after
/// its type, and now and then a final `_` or bind in place of the last
/// test. An `i64` arm usually reads the length of what it bound printed,
/// plus a constant of its own, so a value routed to the wrong arm shows.
pub(super) fn union_select(
    ctx: &GenCtx,
    rng: &mut Rng,
    scrut: &str,
    members: &[GenType],
    ty: &GenType,
    d: usize,
) -> String {
    let mut order: Vec<&GenType> = members.iter().collect();
    rng.shuffle(&mut order);
    let last = order.len() - 1;
    let open_last = rng.below(6) == 0;
    let mut arms = Vec::new();
    for (i, m) in order.into_iter().enumerate() {
        let mut inner = ctx.clone();
        let mark = inner.mark();
        let bind = |inner: &mut GenCtx, rng: &mut Rng, t: &GenType| {
            let n = bind_name(inner, rng, mark);
            inner.push(n.clone(), t.clone());
            n
        };
        let (pat, read) = match m {
            _ if open_last && i == last => match rng.below(2) {
                0 => ("_".to_string(), None),
                _ => {
                    let n = bind(&mut inner, rng, m);
                    (n.clone(), Some(n))
                }
            },
            GenType::Tuple(es) if rng.below(2) == 0 => {
                let ns: Vec<String> =
                    es.iter().map(|e| bind(&mut inner, rng, e)).collect();
                (format!("{} as ({})", m.render(), ns.join(", ")), Some(ns[0].clone()))
            }
            GenType::Struct(fs) if rng.below(2) == 0 => {
                let ps: Vec<(&String, String)> =
                    fs.iter().map(|(f, t)| (f, bind(&mut inner, rng, t))).collect();
                let text: Vec<String> =
                    ps.iter().map(|(f, n)| format!("{f}: {n}")).collect();
                (
                    format!("{} as {{{}}}", m.render(), text.join(", ")),
                    Some(ps[0].1.clone()),
                )
            }
            _ => {
                let n = bind(&mut inner, rng, m);
                (format!("{} as {n}", m.render()), Some(n))
            }
        };
        let body = match read {
            Some(n) if *ty == I64 && rng.below(3) != 0 => {
                format!("(str::len(\"[{n}]\") + i64:{})", 1000 * (i + 1))
            }
            _ => exprs::gen_typed(&inner, rng, ty, d),
        };
        arms.push(format!("{pat} => {body}"));
    }
    format!("select {scrut} {{ {} }}", arms.join(", "))
}

/// A nested partial struct pattern (`{ b, .. }`) over a union of distinct
/// struct layouts wrapped inside a tuple, variant, array, struct, or
/// or-pattern, exercising named-field resolution across layouts.
pub(super) fn nested_partial_struct_select(
    ctx: &GenCtx,
    rng: &mut Rng,
    d: usize,
) -> String {
    let n = exprs::gen_typed(ctx, rng, &I64, d.min(1));
    let s = exprs::gen_typed(ctx, rng, &GenType::Str, d.min(1));
    let (uty, init) = match rng.below(3) {
        0 => (
            "[{a: i64, b: i64}, {a: i64, b: i64, c: string}]",
            match rng.below(2) {
                0 => format!("{{ a: i64:1, b: {n} }}"),
                _ => format!("{{ a: i64:2, b: {n}, c: {s} }}"),
            },
        ),
        1 => (
            "[{a: string, b: i64}, {b: i64, c: f64}]",
            match rng.below(2) {
                0 => format!("{{ a: {s}, b: {n} }}"),
                _ => format!("{{ b: {n}, c: f64:2.5 }}"),
            },
        ),
        _ => (
            "[{a: i64, b: i64, d: bool}, {b: i64, c: string}, {a: string, b: i64, c: i64}]",
            match rng.below(3) {
                0 => format!("{{ a: i64:3, b: {n}, d: true }}"),
                1 => format!("{{ b: {n}, c: {s} }}"),
                _ => format!("{{ a: {s}, b: {n}, c: i64:9 }}"),
            },
        ),
    };
    match rng.below(5) {
        0 => format!(
            "{{ let ps: {uty} = {init}; select (ps, {n}) {{ ({{ b: i64:42, .. }}, k) => k + i64:100, ({{ b, .. }}, k) => b + k }} }}"
        ),
        1 => {
            let v_init = if rng.below(3) == 0 {
                format_compact!("`Other({n})")
            } else {
                CompactString::const_new("`Wrap(ps)")
            };
            format!(
                "{{ let ps: {uty} = {init}; let pv: [`Wrap({uty}), `Other(i64)] = {v_init}; select pv {{ `Wrap({{ b, .. }}) => b + i64:1, `Other(k) => k }} }}"
            )
        }
        2 => format!(
            "{{ let ps: {uty} = {init}; let pa: Array<{uty}> = [ps]; select pa {{ [{{ b, .. }}, ..] => b + i64:2, [] => i64:0 }} }}"
        ),
        3 => format!(
            "{{ let ps: {uty} = {init}; select {{ inner: ps, k: {n} }} {{ {{ inner: {{ b, .. }}, k }} => b + k }} }}"
        ),
        _ => format!(
            "{{ let ps: {uty} = {init}; select ({n} % i64:3, ps) {{ (i64:0, {{ b, .. }}) | (i64:1, {{ b, .. }}) => b + i64:5, (_, {{ b, .. }}) => b }} }}"
        ),
    }
}

fn general_select(
    ctx: &GenCtx,
    rng: &mut Rng,
    scrut: String,
    scrut_ty: GenType,
    ty: &GenType,
    d: usize,
) -> String {
    let mut arms: Vec<String> = Vec::new();
    for _ in 0..rng.below(3) {
        let (a, _) = gen_arm(ctx, rng, &scrut_ty, ty, d, false, true);
        arms.push(a);
    }
    // a bound or-alternation over an equal-typed integer pair: both
    // alternatives bind the same name at the same type; structurally
    // distinct and refutable
    let mut or_arm = false;
    if let GenType::Tuple(es) = &scrut_ty {
        if es.len() == 2
            && es[0].render() == es[1].render()
            && matches!(&es[0], GenType::Num(n) if !n.is_float())
            && rng.below(3) == 0
        {
            let mut inner = ctx.clone();
            let mark = inner.mark();
            let x = bind_name(&mut inner, rng, mark);
            inner.push(x.clone(), es[0].clone());
            let l0 = types::literal(rng, &es[0]);
            let l1 = types::literal(rng, &es[1]);
            let body = exprs::gen_typed(&inner, rng, ty, d);
            arms.push(format!("({l0}, {x}) | ({x}, {l1}) => {body}"));
            or_arm = true;
        }
    }
    if !or_arm && rng.below(2) == 0 {
        let (a, refutable) = gen_arm(ctx, rng, &scrut_ty, ty, d, false, false);
        if refutable {
            arms.push(a);
        }
    }
    let (fin, _) = gen_arm(ctx, rng, &scrut_ty, ty, d, true, false);
    arms.push(fin);
    format!("select {scrut} {{ {} }}", arms.join(", "))
}
