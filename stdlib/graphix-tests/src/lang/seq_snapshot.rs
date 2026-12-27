//! A step sees the world as it stood at its entry; `live` reads it live
//! (`design/seq_blocks.md` §5).

use super::dense_deltas::run_delta;
use anyhow::Result;
use arcstr::literal;
use graphix_compiler::CFlag;
use graphix_package_core::{
    run,
    testing::{FuseExpect, Mode, TestCtx, as_i64s, config, prints},
};
use netidx_value::Value;
use tokio::sync::mpsc;

const CLOCK: &str =
    "let mut step = 0; step <- select step { n if n < 12 => n + 1, _ => never() };";

async fn values(body: &str, mode: Mode) -> Result<Vec<i64>> {
    let code = format!("{{ {CLOCK} {body} }}");
    Ok(as_i64s(&run_delta(&code, mode).await?.0))
}

// A filter written inline and the same filter as a call read the step's
// entry snapshot alike, so both stall where the value at entry fails it;
// `live` follows the variable.
async fn entry_snapshot_and_live(mode: Mode) -> Result<()> {
    for (body, want) in [
        ("seq { select step > 5 { true => step, false => never() } }", &[][..]),
        (
            "let big = |v| v > 5; seq { select big(step) { true => step, false => never() } }",
            &[],
        ),
        ("seq { select live(step) > 5 { true => live(step), false => never() } }", &[6]),
        ("seq { until live(step) > 5; 1 }", &[1]),
    ] {
        assert_eq!(values(body, mode).await?, want, "{body}");
    }
    Ok(())
}

// A variable absent at the step's entry is read at its first arrival, as a
// call's missing argument is.
async fn absent_at_entry_is_read_at_arrival(mode: Mode) -> Result<()> {
    let body = "let mut x = never(); x <- select step { 3 => 42, _ => never() }; \
                seq { let v = x + 1; v }";
    assert_eq!(values(body, mode).await?, [43]);
    Ok(())
}

// A run sees its own effects: a later step is entered after the write
// landed, under seq, and a written variable is read live under seqq.
async fn a_run_reads_its_own_writes(mode: Mode) -> Result<()> {
    for kw in ["seq", "seqq"] {
        let body = format!(
            "let mut n = 0; let t = select step {{ 1 => 1, _ => never() }}; \
             {kw} t {{ n <- 5; let m = n; m }}"
        );
        assert_eq!(values(&body, mode).await?, [5], "{kw}");
    }
    Ok(())
}

// The snapshot is lexical: what the seq's text reads is the request's, what
// a function it calls reads is live.
async fn a_callee_reads_live(mode: Mode) -> Result<()> {
    let body = "let mut x = 0; x <- select step { 3 => 200, _ => never() }; \
                let g = |k: i64| k + x; \
                let t = select step { 1 => 1, _ => never() }; \
                seqq t { until live(step) > 5; let a = x; let c = g(0); a * 1000 + c }";
    assert_eq!(values(body, mode).await?, [200]);
    Ok(())
}

// Entering a step is a birth for the functions it calls too, so a callee
// whose answer starts from a constant completes the step on it, every run.
async fn a_callee_born_with_a_constant_answers_it(mode: Mode) -> Result<()> {
    let body = "let counter = |t| { let mut n = 0; n <- t ~ n + 1; n }; \
                let t = select step { 1 | 4 | 8 => step, _ => never() }; \
                seq t { let a = counter(t); a }";
    assert_eq!(values(body, mode).await?, [0, 0, 0]);
    Ok(())
}

// A write through a reference goes where the reference pointed at the
// writing step's entry, a statement's and a try's alike: both land in `a`
// though `target` moves to `b` before their values fire.
async fn a_write_through_a_reference_reads_it_at_entry(mode: Mode) -> Result<()> {
    let body = "let mut a = 0; let mut b = 0; \
                let target = select step { n if n < 4 => &mut a, _ => &mut b }; \
                let t = select step { 1 => 1, _ => never() }; \
                seq t { *target <- live(select step { 5 => 42, _ => never() }); 1 }; \
                seq t { \
                  *target <- try { live(select step { 6 => 43, _ => never() }) } \
                  with(e) { 0 }; \
                  1 \
                }; \
                select step { 9 => a * 100 + b, _ => never() }";
    assert_eq!(values(body, mode).await?, [4300]);
    Ok(())
}

// A seqq capture that a callee writes is read at the step's entry, as the
// same write spelled in the seq is: the step stalls on the entry value.
async fn a_capture_a_callee_writes_is_read_at_entry(mode: Mode) -> Result<()> {
    for write in ["put(1)", "x <- 1"] {
        let body = format!(
            "let mut x = 0; x <- select step {{ 6 => 10, _ => never() }}; \
             let put = |v| {{ x <- v; v }}; \
             let t = select step {{ 1 => 1, _ => never() }}; \
             seqq t {{ {write}; select x > 2 {{ true => x, false => never() }} }}"
        );
        assert_eq!(values(&body, mode).await?, [0i64; 0], "{write}");
    }
    Ok(())
}

// A callee stays at its call site whatever its binding's type before the
// check: a call through an alias resolves statically, so it writes nothing
// and the capture keeps the request's value.
async fn a_callee_is_never_captured(mode: Mode) -> Result<()> {
    let body = "let mut x = 0; x <- select step { 3 => 200, _ => never() }; \
                let g0 = |k: i64| k + 1; let g = g0; \
                let t = select step { 1 => 1, _ => never() }; \
                seqq t { until live(step) > 5; let c = g(0); x * 1000 + c }";
    assert_eq!(values(body, mode).await?, [1]);
    Ok(())
}

// A builtin handed a function that writes nothing (a pure callback, a
// nested seq's busy gate) leaves the captures queued; one handed a
// function that writes a capture makes it live.
async fn a_callback_that_writes_nothing_keeps_the_captures(mode: Mode) -> Result<()> {
    for (stmt, want) in [
        ("let y = filter(t, |v| v > 0)", 0),
        ("let y = seq { 1 }", 0),
        ("let y = filter(t, |v| { x <- v + 100; v > 0 })", 6),
    ] {
        let body = format!(
            "let mut x = 0; x <- step ~ step; \
             let t = select step {{ 1 => 1, _ => never() }}; \
             seqq t {{ until live(step) > 5; {stmt}; x }}"
        );
        assert_eq!(values(&body, mode).await?, [want], "{stmt}");
    }
    Ok(())
}

// An until that reads only the snapshot and calls nothing cannot change
// after its entry, and the check warns of it; one with a live part, or
// one reading through a reference, is quiet.
async fn a_fixed_until_warns(mode: Mode) -> Result<()> {
    let (tx, _rx) = mpsc::channel(10);
    let flags = mode.flags() | CFlag::WarningsAreErrors;
    let ctx = TestCtx::start(
        config(tx, &crate::TEST_REGISTER, vec![], |ctx| {
            ctx.control.set_par_mode(mode.par())
        })?
        .flags(flags),
    )
    .await?;
    ctx.rt.compile(literal!("{ let r = false; seq { until live(r); 1 } }")).await?;
    ctx.rt
        .compile(literal!("{ let x = 0; let r = &x; seq { until *r > 3; 1 } }"))
        .await?;
    let error = ctx
        .rt
        .compile(literal!("{ let r = false; seq { until r; 1 } }"))
        .await
        .unwrap_err();
    assert!(
        format!("{error:#}").contains("cannot change after the step is entered"),
        "{error:#}"
    );
    ctx.shutdown().await;
    Ok(())
}

#[tokio::test(flavor = "multi_thread")]
async fn live_outside_a_seq_is_refused() -> Result<()> {
    super::refused_everywhere("live(1)", "means nothing outside a seq block").await
}

// A run's trigger (`seq let`, `seq let mut`, bare `seq go`) and a `with(e)`
// error are snapshotted at every step's entry so later steps see them fire in
// select arms and samples, while nested seqs still reach the underlying cell.
run!(
    trigger_and_with_error_fire_in_later_step,
    r#"{
    let mut step = 0;
    step <- select step { n if n < 40 => n + 1, _ => never() };
    let mut open = never();
    open <- select step { 3 => 7, 20 => 9, _ => never() };
    let load = |x: i64| seq x { let a = x; until live(step) % 4 == 0; a + 1 };
    let fail = |x: i64| -> Result<i64, `E(i64)> error(`E(x));
    let mut c1 = 0;
    let mut c2 = 0;
    let mut c3 = 0;
    let mut c4 = 0;
    let mut c5 = 0;
    let mut c6 = 0;
    let mut c7 = 0;
    let mut c8 = 0;
    seq let id = open {
        let r = load(id);
        let inner = (id, seq { id });
        select r > 0 { true => { c1 <- id; c6 <- inner.1; r }, false => 0 }
    };
    seq let mut id = open {
        let r = load(id);
        select r > 0 { true => { c2 <- id; r }, false => 0 }
    };
    seq open {
        let r = load(open);
        let inner = (open, seq { open });
        select r > 0 { true => { c3 <- open; c7 <- inner.1; r }, false => 0 }
    };
    c4 <- seq let id = open { let r = load(id); id ~ r };
    c5 <- seq open { let r = load(open); open ~ r };
    seq let id = open {
        try { fail(id)? }
        with(e) {
            let v = select (e.0).error { `E(n) => n };
            let r = load(v);
            let inner = (e, seq { select (e.0).error { `E(n) => n } });
            select r > 0 {
                true => { c8 <- select (e.0).error { `E(n) => n }; inner.1 },
                false => 0
            }
        }
    };
    select step { 39 => (c1, c2, c3, c4, c5, c6, c7, c8), _ => never() }
}"#,
    prints("[i64:9, i64:9, i64:9, i64:10, i64:10, i64:9, i64:9, i64:9]")
);

// `seq let mut` snapshots its trigger cell at step entry just like `seqq let
// mut` and a step's own `let mut`, while `live(c)` still observes writes made
// through `&mut c`.
run!(
    seq_let_mut_trigger_is_snapshotted_at_step_entry,
    r#"{
    let mut step = 0;
    step <- select step { n if n < 20 => n + 1, _ => never() };
    let t = select step { 3 => step, _ => never() };
    let a = seq let mut c = t { let f = |k| k + c; c <- c + 100; f(0) };
    let b = seqq let mut c = t { let f = |k| k + c; c <- c + 100; f(0) };
    let d = seq t { let mut c = t; let f = |k| k + c; c <- c + 100; f(0) };
    let mut lent1: [&mut i64, null] = null;
    let mut lent2: [&mut i64, null] = null;
    let w = select step { 8 => 60, _ => never() };
    select lent1 { null => never(), r => *r <- w };
    select lent2 { null => never(), r => *r <- w };
    let live_wait = seq let mut c = t { lent1 <- &mut c; until live(c) > 50; c };
    let mut snap_done = false;
    snap_done <- seq let mut c = t { lent2 <- &mut c; until c > 50; true };
    select step { 19 => (a, b, d, live_wait, snap_done), _ => never() }
}"#,
    prints("[i64:3, i64:3, i64:3, i64:60, false]")
);

// An inline callback passed to a collection HOF inside a seq step resolves
// statically: `seqq` keeps captures queued and `#[native]` fuses.
run!(
    inline_callback_in_seq_step_keeps_seqq_capture,
    r#"{
    let mut step = 0;
    step <- select step { n if n < 20 => n + 1, _ => never() };
    let mut n = 0;
    let bump = |x| n <- x;
    bump(step);
    let t = select step { 3 => step, _ => never() };
    let add = |k| k + 1;
    let inline = seqq t { let ys = array::map([1, 2], |k| k + 1); until live(step) > 8; let a = n; (ys, a) };
    let named = seqq t { let ys = array::map([1, 2], add); until live(step) > 8; let a = n; (ys, a) };
    (inline, named)
}"#,
    prints("[[[i64:2, i64:3], i64:2], [[i64:2, i64:3], i64:2]]")
);

run!(
    inline_callback_in_seq_step_fuses_native,
    r#"{
    let xs = [1, 2, 3];
    let t = 1;
    seq t { let ys = #[native] array::map(xs, |k| k * 2 + 1); ys }
}"#,
    |v: Result<&Value>| matches!(
        v,
        Ok(Value::Array(a)) if a.as_ref() == [Value::I64(3), Value::I64(5), Value::I64(7)]
    );
    FuseExpect::Jit; jit_only
);

modes!(entry_snapshot_and_live);
modes!(absent_at_entry_is_read_at_arrival);
modes!(a_run_reads_its_own_writes);
modes!(a_callee_reads_live);
modes!(a_callee_born_with_a_constant_answers_it);
modes!(a_fixed_until_warns);
modes!(a_write_through_a_reference_reads_it_at_entry);
modes!(a_capture_a_callee_writes_is_read_at_entry);
modes!(a_callee_is_never_captured);
modes!(a_callback_that_writes_nothing_keeps_the_captures);
