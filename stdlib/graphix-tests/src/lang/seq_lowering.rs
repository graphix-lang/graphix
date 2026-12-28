// What the seq lowering keeps of the code it rewrites: annotations,
// attributes, declarations, scopes, places, function arguments and the
// queue's flush (design/seq_blocks.md).

use super::{dense_deltas::run_delta, refused_everywhere};
use anyhow::Result;
use graphix_package_core::{
    run,
    testing::{FuseExpect, Mode, as_i64s, eval, is, prints, refused},
};
use netidx::publisher::Value;

async fn last(code: &str, mode: Mode) -> Result<Value> {
    let (values, _) = run_delta(code, mode).await?;
    Ok(values.last().cloned().expect("a value"))
}

// A `seq let` pattern takes the trigger's annotation, under seq and seqq.
async fn typed_destructuring_trigger(mode: Mode) -> Result<()> {
    for kind in ["seq", "seqq"] {
        let code = format!(
            "{{ let t = {{x: 1, y: 2}}; \
             {kind} let {{x, ..}}: {{x: i64, y: i64}} = t {{ x + 1 }} }}"
        );
        assert_eq!(last(&code, mode).await?, Value::I64(2), "{kind}");
    }
    Ok(())
}

// An error the trigger raises is the enclosing handler's, not the run's.
async fn trigger_error_leaves_the_run(mode: Mode) -> Result<()> {
    let code = r#"{
        let mut step = 0;
        step <- select step { n if n < 40 => n + 1, _ => never() };
        let e: [i64, Error<`T>] = select step { 5 => error(`T), n => n };
        let go = select step { 1 | 5 => step, _ => never() };
        seq let c = (go ~ e)? { until live(step) > c + 10; c }
    }"#;
    assert_eq!(as_i64s(&run_delta(code, mode).await?.0), [1]);
    Ok(())
}

// A try's value takes its let's annotation whatever the pattern.
async fn try_value_takes_the_annotation(mode: Mode) -> Result<()> {
    let code = r#"{
        let f = |v: i64| -> [i64, Error<`Oops>] error(`Oops);
        seq {
            let (v, n): ([i64, null], i64) = try { (f(1)?, 1) } with(_) { (null, 0) };
            n
        }
    }"#;
    assert_eq!(last(code, mode).await?, Value::I64(0));
    Ok(())
}

// A declaration inside a lambda in a seq body is scoped to that lambda
// (including block-wide `use` hoisting and `trait` default shadowing).
async fn declaration_in_lambda_in_seq(mode: Mode) -> Result<()> {
    let code = r#"seq { let f = |_| { use str::len; len("abc") }; f(0) }"#;
    assert_eq!(last(code, mode).await?, Value::I64(3));
    Ok(())
}

#[tokio::test(flavor = "current_thread")]
async fn lowering_refusals() -> Result<()> {
    refused_everywhere("seq { until 1 + 1; 42 }", "bool").await?;
    refused_everywhere("seq { #[bogus] let y = 1; y }", "unknown attribute #[bogus]")
        .await?;
    refused_everywhere("seq { use str::len; 1 }", "a declaration is not a seq step")
        .await?;
    refused_everywhere(
        "seq { let n = { use str::len; len(\"abc\") }; n }",
        "a declaration is not a seq step",
    )
    .await?;
    refused_everywhere(
        "seqq 1 { select 1 { _ => { type T = i64; 1 } } }",
        "a declaration is not a seq step",
    )
    .await?;
    refused_everywhere(
        "{ let f = |x: i64| -> [i64, Error<`E>] x; \
         seq { #[sync] let v = try { f(1)? } with(_) { 0 }; v } }",
        "a try statement takes no attribute",
    )
    .await?;
    // a `{ .. }` statement lowers to machinery an attribute would judge
    refused_everywhere(
        "{ let t = 1; seq t { let x = #[native] { let y = sys::time::now(t); y }; x } }",
        "a `{ .. }` statement takes no attribute",
    )
    .await?;
    Ok(())
}

/// `src` is refused by the build with `needle` in its message: an assertion
/// only a build checks.
async fn build_refused(src: &str, needle: &str) {
    match eval(src, crate::TEST_REGISTER).await {
        Err(e) => {
            let msg = format!("{e:#}");
            assert!(msg.contains(needle), "wrong refusal for {src}: {msg}")
        }
        Ok((v, _)) => panic!("must be refused: {src} => {v:?}"),
    }
}

#[tokio::test(flavor = "current_thread")]
async fn lowering_build_refusals() -> Result<()> {
    // a function a step binds resolves statically, so its assertion is the build's
    build_refused(
        "seq { #[sync] let f = |x| sys::time::after_idle(duration:1.ms, x); \
         let y = f(41) + 1; y }",
        "this function is async",
    )
    .await;
    build_refused(
        "seq { let y = { #[sync] let f = |x| sys::time::after_idle(duration:1.ms, x); \
         f(41) }; y }",
        "this function is async",
    )
    .await;
    // `#[native]` on a statement moves onto the step's value
    build_refused(
        "{ let t = sys::time::timer(duration:1.ms, false); seq { #[native] let y = t ~ 5; y } }",
        "did not fully fuse",
    )
    .await;
    Ok(())
}

// A `use` inside a lambda in a seq body shadows block-wide like a `let`,
// even when written after an earlier reference in the same block.
async fn use_shadows(mode: Mode) -> Result<()> {
    let code = r#"{
        let len = 100;
        let t = 1;
        let a = seqq t { let f = |_| { use str::len; len("abc") }; f(t) };
        let b = seq t { let f = |_| { let n = len("abcd"); use str::len; n }; f(t) };
        a + b
    }"#;
    assert_eq!(last(code, mode).await?, Value::I64(7));
    Ok(())
}

// A reference through parentheses is a reference to the variable: it
// keeps the variable live under seqq.
async fn place_through_parens(mode: Mode) -> Result<()> {
    let code = r#"{
        let mut step = 0;
        step <- select step { n if n < 12 => n + 1, _ => never() };
        let request = select step { 1 | 2 | 3 => step, _ => never() };
        let mut b = 0;
        let mut s = {f: 0, g: 0};
        let paren = seqq request { let r = &mut (b); *r <- b + 1; b };
        let field = seqq request { let r = &mut (s.f); *r <- s.f + 1; s.f };
        (paren, field)
    }"#;
    let tuple = |a, b| Value::Array([Value::I64(a), Value::I64(b)].into());
    let (values, _) = run_delta(code, mode).await?;
    assert_eq!(values.last(), Some(&tuple(3, 3)));
    Ok(())
}

// Each run of a destructured seqq trigger reads its own request, an until
// included.
async fn destructured_trigger_reads_its_request(mode: Mode) -> Result<()> {
    let code = r#"{
        let mut step = 0;
        step <- select step { n if n < 30 => n + 1, _ => never() };
        let request = select step { 1 | 2 | 3 => step, _ => never() };
        seqq let (a, b) = (request, request * 10) { until live(step) > a + 5; a + b }
    }"#;
    assert_eq!(as_i64s(&run_delta(code, mode).await?.0), [11, 22, 33]);
    Ok(())
}

// A function named as a call's argument is the call's to resolve: the
// step is as transparent as with the literal.
async fn named_callback(mode: Mode) -> Result<()> {
    let code = r#"{
        let inc = |x| x + 1;
        let xs = [1, 2, 3];
        let mut step = 0;
        step <- select step { n if n < 20 => n + 1, _ => never() };
        let go = select step { 1 => step, _ => never() };
        let mut k = 0;
        k <- select step { 3 => 100, _ => never() };
        let named = seqq go { let a = array::map(xs, inc); until live(step) > 6; (a, k) };
        named.1
    }"#;
    assert_eq!(last(code, mode).await?, Value::I64(0));
    Ok(())
}

// A request that arrives with the flush is kept.
async fn flush_keeps_a_request_with_it(mode: Mode) -> Result<()> {
    let code = r#"{
        let mut step = 0;
        step <- select step { s if s < 20 => s + 1, _ => never() };
        let cancel = select step { 6 => true, _ => never() };
        let mut ready = false;
        ready <- select step { 10 => true, _ => never() };
        let a = select step { 1 | 6 => step, _ => never() };
        seqq a; flush(cancel) { until live(ready); a }
    }"#;
    assert_eq!(as_i64s(&run_delta(code, mode).await?.0), [6]);
    Ok(())
}

// Dereferencing a trigger reference (`*r <- ...`) inside `seq`, `flush`,
// or `abort` keeps the trigger snapshot live.
async fn deref_connect_keeps_trigger_snapshot_live(mode: Mode) -> Result<()> {
    let code = r#"{
        let mut step = 0;
        step <- select step { s if s < 15 => s + 1, _ => never() };
        let mut ready = false;
        ready <- select step { 6 => true, _ => never() };
        let mut a = 0;
        let mut b = 0;
        let mut c = 0;
        let r_a = &mut a;
        let r_b = &mut b;
        let r_c = &mut c;
        let go = select step { 1 => r_a, _ => never() };
        let fl = select step { 5 => true, _ => never() };
        let ab = select step { 5 => true, _ => never() };
        let _ = seq go { until live(ready); *go <- 42; 0 };
        let _ = seqq r_b; flush({ *r_b <- fl ~ 7; fl }) { until live(ready); 0 };
        let _ = seqq let r = r_c; abort({ *r <- ab ~ 9; ab }) { until live(ready); 0 };
        select step { 14 => step ~ (a, b, c), _ => never() }
    }"#;
    let (values, _) = run_delta(code, mode).await?;
    assert_eq!(
        values.last(),
        Some(&Value::Array([Value::I64(42), Value::I64(7), Value::I64(9)].into()))
    );
    Ok(())
}

// Qualified `self::r` trigger deref-connect keeps the snapshot live, and
// qualified `self::y` connect/ByRef targets under `seqq` stay live.
run!(
    seq_qualified_self_deref_and_seqq_write_liveness,
    |v: Result<&Value>| matches!(v, Ok(Value::Array(a)) if a[..] == [Value::I64(11), Value::I64(2), Value::I64(20)]),
    "/test.gx" => r#"
        let mut step = 0;
        step <- select step { s if s < 15 => s + 1, _ => never() };
        let mut ready = false;
        ready <- select step { 6 => true, _ => never() };
        let mut d = 0;
        let r_d = &mut d;
        let _ = seq r_d { until live(ready); *self::r_d <- 11; 0 };
        let go = select step { 1 | 2 => step, _ => never() };
        let mut y = 0;
        let mut z = 0;
        let a = seqq go { self::y <- y + 1; y };
        let b = seqq go { let r = &mut self::z; *r <- z + 10; z };
        let result = select step { 14 => step ~ (d, a, b), _ => never() }
    "#
);

// A lambda parameter shadowing an outer function name is NOT treated as a
// static function binding in `seq` or `seqq`.
async fn shadowed_param_not_sampled_as_fn(mode: Mode) -> Result<()> {
    let code = r#"{
        let x = |n: i64| n + 1;
        let apply = |f: fn(i64) -> i64| f(10);
        let a = seq 1 { let g = |x: fn(i64) -> i64| apply(x); g(|n| n * 3) };
        let b = seqq 1 { let g = |x: fn(i64) -> i64| apply(x); g(|n| n * 4) };
        a + b
    }"#;
    assert_eq!(last(code, mode).await?, Value::I64(70));
    Ok(())
}

// Annotated `seq let x: i64 = ...` seals `x` at its declared type.
run!(
    seq_let_annotation_seals_trigger_cell,
    r#"{
        let t = 1;
        seq let mut x: i64 = t { x <- "bad"; x }
    }"#,
    refused("i64 does not contain string");
    FuseExpect::None
);

// An annotated destructuring `let` bounds each name by its part of the
// annotation: no write or `&mut` widens one.
#[tokio::test]
async fn let_annotation_seals_destructured_names() -> Result<()> {
    const PAIR: &str = "(a, b): (i64, i64)";
    let lets = [
        format!("let mut {PAIR} = (1, 2); a <- \"bad\"; a"),
        format!("let mut {PAIR} = (1, 2); let r = &mut b; *r <- \"bad\"; b"),
        format!("let mut {PAIR} = (1, 2); let f = |r| *r <- \"bad\"; f(&mut a); a"),
        format!("let v = seq let mut {PAIR} = (1, 2) {{ a <- \"bad\"; a }}; v"),
        format!("let v = seq 0 {{ let mut {PAIR} = (1, 2); a <- \"bad\"; a }}; v"),
        format!("let v = seqq let mut {PAIR} = (1, 2) {{ a <- \"bad\"; a }}; v"),
        format!("let v = on let mut {PAIR} = (1, 2) {{ a <- \"bad\"; a }}; v"),
        format!("let v = fresh let mut {PAIR} = (1, 2) {{ a <- \"bad\"; a }}; v"),
        "let mut {x, y}: {x: i64, y: i64} = {x: 1, y: 2}; y <- \"bad\"; y".into(),
        "let mut (a, (b, _)): (i64, (i64, i64)) = (1, (2, 3)); b <- \"bad\"; b".into(),
        "let mut (a, (b, c)): (i64, 'c) = (1, (2, 3)); a <- \"bad\"; a".into(),
        "let f = |v: i64| { let mut (a, _): (i64, i64) = (v, v); a <- \"bad\"; a }; f(1)"
            .into(),
    ];
    for l in lets {
        let code = format!("{{ {l} }}");
        refused_everywhere(&code, "i64 does not contain string").await?;
    }
    refused_everywhere(
        "{ let mut all@ (a, _): (i64, i64) = (1, 2); all <- (3, \"bad\"); a }",
        "(i64, i64) does not contain (i64, string)",
    )
    .await?;
    refused_everywhere(
        "{ type T = [(i64, string), (string, i64)]; \
         let mut (a, b): T = (1, \"x\"); a <- 1.5; a }",
        "[i64, string] does not contain f64",
    )
    .await?;
    refused_everywhere(
        "{ let f = |v: 'a| { let mut (a, _): ('a, i64) = (v, 1); a <- \"bad\"; a }; \
         f(1) }",
        "does not contain string",
    )
    .await
}

// A write of any part the annotation allows is taken.
run!(
    let_annotation_destructured_names_take_their_parts,
    r#"{
        type T = [(i64, string), (string, i64)];
        let mut (a, b): T = (1, "x");
        let mut {x, y}: {x: i64, y: [i64, null]} = {x: 3, y: 4};
        let f = |v: 'a| { let mut (h, _): ('a, i64) = (v, 1); h <- once(v); h };
        let r = &mut x;
        let t = once(null);
        a <- t ~ "s";
        b <- t ~ 5;
        *r <- t ~ 6;
        y <- t ~ null;
        // a bare variable writes no part: it takes each type that reaches it
        let c = true;
        let (d, _): 'd = select c { true => (7, 8), false => ("s", 9) };
        let mut (g, _): 'g = (1, 2);
        g <- t ~ "w";
        array::group((a, b, x, y, f(1), f("z"), d, g), |i, _| i == 2)
    }"#,
    prints(
        "[[i64:1, \"x\", i64:3, i64:4, i64:1, \"z\", i64:7, i64:1], \
          [\"s\", i64:5, i64:6, null, i64:1, \"z\", i64:7, \"w\"]]"
    );
    FuseExpect::Jit
);

// `seq let` trigger binding shadows an outer function of the same name.
run!(
    seq_let_trigger_shadows_outer_fn,
    r#"{
        let f = |n: i64| n + 1;
        let apply = |g: fn(i64) -> i64| g(5);
        seq let f = (|n: i64| n * 2) { apply(f) }
    }"#,
    is(Value::I64(10));
    FuseExpect::Jit
);

modes!(
    typed_destructuring_trigger,
    trigger_error_leaves_the_run,
    try_value_takes_the_annotation,
    declaration_in_lambda_in_seq,
    use_shadows,
    place_through_parens,
    destructured_trigger_reads_its_request,
    named_callback,
    flush_keeps_a_request_with_it,
    deref_connect_keeps_trigger_snapshot_live,
    shadowed_param_not_sampled_as_fn,
);
