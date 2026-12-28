// A definition over helpers has a scheme no larger for how deep they go, and
// each use of it still has its own types.

use anyhow::{Context, Result};
use arcstr::ArcStr;
use compact_str::format_compact;
use graphix_compiler::{Scope, expr::ModPath, typ::Type};
use graphix_package_core::{
    run,
    testing::{FuseExpect, TestCtx, init, prints, refused},
};

/// The parameters and body of a helper.
const LEAVES: &[(&str, &str)] = &[
    ("x", "x"),
    ("x", "(x, 1)"),
    ("x", "x + x"),
    ("x", "x * 1.5 + 2.0"),
    ("x, y", "x < y"),
    ("x, y", "max(x, y)"),
    ("x", "x.a"),
    ("x", "x.a + x.b"),
    ("x, y", "(x.a, y)"),
    ("x, y", "{x with a: y}"),
    ("x", "x[0]$"),
    ("x", "x(1)"),
    ("x, y", "x(y)"),
    ("x, y", "array::map(x, y)"),
    ("x", "array::map(x, |v| v)"),
    ("x, y", "array::concat(x, y)"),
    ("x", "array::sort(x)"),
    ("x", "opt::or_default(x, 0)"),
    ("x", "select x { 0 => 1, n => n }"),
    ("x", "select x { null as _ => 0, v => v }"),
    ("x, y", "select x { null as _ => y, v => v }"),
    ("x", "select x { [h, t..] => t, [] => [] }"),
    ("x", "|y| (x, y)"),
];

/// How each helper calls the one before it, `F`: with the same arguments
/// twice, by another name for one, and with its two arguments exchanged.
const LINKS: &[(&str, &str)] = &[
    ("x", "{ let a = F(x); let b = F(x); a }"),
    ("x", "{ let a = F(x); let c = x; let b = F(c); b }"),
    ("x, y", "{ let a = F(x, y); let b = F(x, y); a }"),
    ("x, y", "{ let a = F(x, y); let b = F(y, x); a }"),
];

/// How much the scheme of the type `t` holds, as text: its variables, with
/// their bounds and what is asked of each.
fn scheme_size(t: &Type) -> usize {
    match t {
        Type::Scheme(r) => format_compact!("{:?}", r.graph()).len(),
        t => {
            let mut size = 0;
            t.for_each_child(&mut |c| size = size.max(scheme_size(c)));
            size
        }
    }
}

/// The sizes of the schemes of the 3rd and the 8th helper over `leaf`.
async fn layered(
    ctx: &TestCtx,
    params: &str,
    leaf: &str,
    link: &str,
) -> Result<(usize, usize)> {
    let mut src = format!("let f0 = |{params}| {leaf};\n");
    for i in 1..=8 {
        let body = link.replace('F', &format_compact!("f{}", i - 1));
        src.push_str(&format_compact!("let f{i} = |{params}| {body};\n"));
    }
    let _c = ctx.rt.compile(ArcStr::from(src)).await.context(leaf.to_owned())?;
    let env = ctx.rt.get_env().await?;
    let size = |name: &str| -> Result<usize> {
        let path = ModPath::from_iter([name]);
        let bind = env.lookup_bind(&Scope::root().lexical, &path)?;
        Ok(scheme_size(&bind.context("the helper is not bound")?.1.typ))
    };
    Ok((size("f3")?, size("f8")?))
}

#[tokio::test(flavor = "current_thread")]
async fn helper_schemes_do_not_grow_with_depth() -> Result<()> {
    let (tx, _rx) = tokio::sync::mpsc::channel(1000);
    let ctx = init(tx, crate::TEST_REGISTER).await?;
    let mut grown = vec![];
    for (params, leaf) in LEAVES {
        for (_, link) in LINKS.iter().filter(|l| l.0 == *params) {
            let (a, b) = layered(&ctx, params, leaf, link).await?;
            if b * 10 > a * 11 {
                grown.push(format_compact!("|{params}| {leaf} by {link}: {a}, {b}"))
            }
        }
    }
    ctx.shutdown().await;
    assert!(
        grown.is_empty(),
        "schemes that grow from 3 deep to 8:\n{}",
        grown.join("\n")
    );
    Ok(())
}

// Each layer has a select of its own, so the scheme grows by one a layer.
#[tokio::test(flavor = "current_thread")]
async fn helper_schemes_grow_by_what_each_layer_asks() -> Result<()> {
    let (tx, _rx) = tokio::sync::mpsc::channel(1000);
    let ctx = init(tx, crate::TEST_REGISTER).await?;
    let link = "{ let a = F(x); let b = F(x); select a { null as _ => b, v => v } }";
    for leaf in ["x", "x.a + x.b", "x(1)", "select x { null as _ => null, v => v }"] {
        let (a, b) = layered(&ctx, "x", leaf, link).await?;
        assert!(b * 3 <= a * 8, "{leaf}: {a} at 3 deep, {b} at 8")
    }
    ctx.shutdown().await;
    Ok(())
}

run!(
    one_read_twice_is_each_uses_own,
    r#"{
        let get = |s| s.a;
        let two = |s| (get(s), get(s));
        (two({a: 1, b: 2}), two({a: "s"}))
    }"#,
    prints(r#"[[i64:1, i64:1], ["s", "s"]]"#)
);

run!(
    one_read_twice_asked_two_types_refused,
    r#"{
        let get = |s| s.a;
        let two = |s| { let a: i64 = get(s); let b: string = get(s); (a, b) };
        two({a: 1})
    }"#,
    refused("string does not contain i64");
    FuseExpect::None
);

run!(
    one_call_twice_is_each_uses_own,
    r#"{
        let app = |f, x| f(x);
        let two = |f, x, y| (app(f, x), app(f, y), app(f, x));
        (two(|v| [v], 1, "s"), two(|v| (v, 1), null, 2.5))
    }"#,
    prints(
        r#"[[[i64:1], ["s"], [i64:1]], [[null, i64:1], [f64:2.5, i64:1], [null, i64:1]]]"#
    )
);

run!(
    one_call_twice_other_argument_refused,
    r#"{
        let app = |f, x| f(x);
        let two = |f, x, y| (app(f, x), app(f, y));
        two(|v: i64| v, 1, "s")
    }"#,
    refused("i64 does not contain string");
    FuseExpect::None
);

run!(
    selects_over_two_values_stay_two,
    r#"{
        let or = |x, y| select x { null as _ => y, v => v };
        let both = |x, y| (or(x, y), or(y, x), or(x, y));
        let u: [i64, null] = null;
        let s: [string, null] = "s";
        (both(u, s), both(s, 1))
    }"#,
    prints(r#"[["s", "s", "s"], ["s", i64:1, "s"]]"#)
);

run!(
    selects_over_two_values_keep_their_types_refused,
    r#"{
        let or = |x, y| select x { null as _ => y, v => v };
        let both = |x, y| (or(x, y), or(y, x));
        let u: [i64, null] = null;
        let r: (string, string) = both(u, "s");
        r
    }"#,
    refused("does not contain");
    FuseExpect::None
);

run!(
    empty_results_take_their_own_types,
    r#"{
        let tail = |x| select x { [_, t..] => t, [] => [] };
        let two = |x, y| (tail(x), tail(y), tail(x));
        let (a, b, c) = two([1, 2], ["s", "t"]);
        (array::concat(a, [3]), array::concat(b, ["u"]), c)
    }"#,
    prints(r#"[[i64:2, i64:3], ["t", "u"], [i64:2]]"#)
);

run!(
    updates_with_two_values_stay_two,
    r#"{
        let put = |s, v| {s with a: v};
        let two = |s, x, y| (put(s, x).a, put(s, y).a, put(s, x).a);
        let (p, q, r) = two({a: null, b: 1}, 1, "s");
        (p + r, "[q]!")
    }"#,
    prints(r#"[i64:2, "s!"]"#)
);

// A parameter that is given to a cell an argument's elements reach too keeps
// its own type.
run!(
    value_put_with_others_keeps_its_type,
    r#"{
        let among = |xs: Array<'a>, x: 'a| x;
        let both = |xs, x| { let y = among(xs, x); (x, 1) };
        let (s, _) = both([1], "s");
        str::len(s)
    }"#,
    prints("i64:1")
);

// What a writable reference refers to is both taken and given: two of them that
// nothing else is asked of are two types.
run!(
    reads_through_two_references_stay_two,
    r#"{
        let get = |r: &mut 'a| *r;
        let two = |r, s| (get(r), get(s), get(r));
        let mut m = 1;
        let mut n = "s";
        let r: (i64, string, i64) = two(&mut m, &mut n);
        (r, two(&mut n, &mut m))
    }"#,
    prints(r#"[[i64:1, "s", i64:1], ["s", i64:1, "s"]]"#);
    FuseExpect::None
);

run!(
    reads_through_two_references_other_type_refused,
    r#"{
        let get = |r: &mut 'a| *r;
        let two = |r, s| (get(r), get(s), get(r));
        let mut m = 1;
        let mut n = "s";
        let r: (i64, i64, i64) = two(&mut m, &mut n);
        r
    }"#,
    refused("i64 does not contain string");
    FuseExpect::None
);

// The value of `once(x)` is the value of `x`: what is asked of one is asked
// of the other, and an arm that takes neither is dead.
run!(
    arm_over_a_value_asked_through_a_call_refused,
    "|x| (array::len(once(x)), select x { {f: a} => a, w => w })",
    refused("will never match");
    FuseExpect::None
);

run!(
    arm_over_a_value_asked_through_a_call_matches,
    r#"{
        let f = |x| (array::len(once(x)), select x { [a, ..] => a, _ => 0 });
        f([5, 6])
    }"#,
    prints("[i64:2, i64:5]");
    FuseExpect::None
);

// Reads that do the same down two chains are one read a link; a third chain,
// from another value, is not.
run!(
    chains_of_reads_are_each_values_own,
    r#"{
        let last = |v, w| {
            let a = v.p; let b = v.p; let c = w.p;
            let a = a[0]$; let b = b[0]$; let c = c[0]$;
            (a.q, b.q, c.q, b.r)
        };
        let v = {p: [{q: 1, r: null}]};
        let w = {p: [{q: "s", r: 2.5}]};
        let r: (i64, i64, string, null) = last(v, w);
        (r, last(w, v))
    }"#,
    prints(r#"[[i64:1, i64:1, "s", null], ["s", "s", i64:1, f64:2.5]]"#)
);

run!(
    chains_of_reads_other_type_refused,
    r#"{
        let last = |v, w| {
            let a = v.p; let b = v.p; let c = w.p;
            let a = a[0]$; let b = b[0]$; let c = c[0]$;
            (a.q, b.q, c.q)
        };
        let r: (i64, i64, i64) = last({p: [{q: 1}]}, {p: [{q: "s"}]});
        r
    }"#,
    refused("i64 does not contain string");
    FuseExpect::None
);
