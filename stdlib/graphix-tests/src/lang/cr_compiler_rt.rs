// Integration tests for compiler runtime and analysis invariants.

use super::dense_deltas::run_delta;
use anyhow::Result;
use graphix_package_core::{
    run,
    testing::{FuseExpect, Mode, as_i64s, is, refused},
};
use netidx::publisher::Value;

// A builtin handed a callback that calls a pure function or writes an
// unrelated variable keeps `seqq` captures of other variables as snapshots.
const SEQQ_BUILTIN_CALLBACK_SNAPSHOTS: &str = r#"{
  let step = 0;
  step <- select step { n if n < 12 => n + 1, _ => never() };
  let x = 0;
  x <- step ~ step;
  let z = 0;
  let t = select step { 1 => 1, _ => never() };
  let b = seqq t { until live(step) > 5; x };
  let c = seqq t { until live(step) > 5; let y = filter(t, |v| str::len("[v]") > 0); x };
  let e = seqq t { until live(step) > 5; let y = filter(t, |v| { z <- v; v > 0 }); x };
  let d = seqq t { until live(step) > 5; let y = array::map([t], |v| str::len("[v]")); x };
  let f = seqq t { until live(step) > 5; let y = array::map([t], |v| { z <- v; v }); x };
  (b, c, e, d, f)
}"#;

async fn check_seqq_builtin_callback_snapshots(mode: Mode) -> Result<()> {
    let (vals, _) = run_delta(SEQQ_BUILTIN_CALLBACK_SNAPSHOTS, mode).await?;
    let want = Value::from([
        Value::I64(0),
        Value::I64(0),
        Value::I64(0),
        Value::I64(0),
        Value::I64(0),
    ]);
    assert_eq!(vals, [want]);
    Ok(())
}

#[tokio::test(flavor = "multi_thread")]
async fn seqq_builtin_callback_snapshots() -> Result<()> {
    for mode in Mode::ALL {
        check_seqq_builtin_callback_snapshots(mode).await?;
    }
    Ok(())
}

// A builtin callback that writes a captured variable (directly or via a
// helper) turns that capture live and orders subsequent reads.
const SEQQ_BUILTIN_CALLBACK_WRITES_CAPTURE: &str = r#"{
  let x1 = 0;
  let x2 = 0;
  let put = |v: i64| -> bool { x2 <- v; v > 0 };
  let go = 1;
  let a = seqq go { filter(42, |v| { x1 <- v; v > 0 }); let s = x1; s };
  let b = seqq go { filter(99, put); let s = x2; s };
  (a, b)
}"#;

run!(
    seqq_builtin_callback_writes_capture,
    SEQQ_BUILTIN_CALLBACK_WRITES_CAPTURE,
    is(Value::from([Value::I64(42), Value::I64(99)]))
);

// A builtin handed a function variable that a `<-` writes is opaque, so
// the following seq step sees its write.
const SEQ_BUILTIN_WRITTEN_CALLBACK: &str = r#"{
  let b = 0;
  let cb = |x: i64| -> bool true;
  cb <- once(b) ~ |x: i64| -> bool { b <- x; true };
  let step = 0;
  step <- select step { n if n < 4 => n + 1, _ => never() };
  let go = select step { 3 => 1, _ => never() };
  seq go { filter(5, cb); let s = b; s }
}"#;

async fn check_seq_builtin_written_callback(mode: Mode) -> Result<()> {
    assert_eq!(as_i64s(&run_delta(SEQ_BUILTIN_WRITTEN_CALLBACK, mode).await?.0), [5]);
    Ok(())
}

#[tokio::test(flavor = "multi_thread")]
async fn seq_builtin_written_callback() -> Result<()> {
    for mode in Mode::ALL {
        check_seq_builtin_written_callback(mode).await?;
    }
    Ok(())
}

// `#[sync]` and `#[pure]` refuse a function calling a binding that a `<-`
// writes, rather than trusting its initial lambda.
const SYNC_WRITTEN_CALLEE: &str = r#"{
  let f = |n: i64| -> i64 n * 2;
  #[sync]
  let g = |n: i64| f(n);
  f <- once(g(1)) ~ |n: i64| -> i64 throttle(#rate: duration:0.001s, n);
  g(21)
}"#;

run!(
    sync_written_callee_refused,
    SYNC_WRITTEN_CALLEE,
    refused("#[sync]: this function is async");
    FuseExpect::None;
    build_only
);

const PURE_WRITTEN_CALLEE: &str = r#"{
  let f = |n: i64| -> i64 n * 2;
  #[pure]
  let g = |n: i64| f(n);
  f <- once(g(1)) ~ |n: i64| -> i64 count(n);
  g(21)
}"#;

run!(
    pure_written_callee_refused,
    PURE_WRITTEN_CALLEE,
    refused("#[pure]");
    FuseExpect::None;
    build_only
);

// An earlier sibling whose callee hands out a closure over its own binding
// must not fork beside a later dynamic call reading that binding, across
// tuple, block, and call-argument fork points.
const FORK_CALLEE_CLOSURE_TUPLE: &str = r#"{
  let a = 0;
  let mk = || { let y = a + 1; |z: i64| y + z };
  let h = |z: i64| z;
  let t = (mk(), h(5));
  h <- once(t.0);
  select a { n if n < 3 => a <- a + 1, _ => never() };
  t.1
}"#;

const FORK_CALLEE_CLOSURE_BLOCK: &str = r#"{
  let a = 0;
  let h = |z: i64| z;
  let mk = || { let y = a + 1; h <- once(|z: i64| y + z); a };
  let out = { mk(); h(5) };
  select a { n if n < 3 => a <- a + 1, _ => never() };
  out
}"#;

const FORK_CALLEE_CLOSURE_CALL: &str = r#"{
  let a = 0;
  let h = |z: i64| z;
  let mk = || { let y = a + 1; h <- once(|z: i64| y + z); (a + 1) * 100 };
  let add = |p: i64, q: i64| p + q;
  let out = add(mk(), h(5));
  select a { n if n < 3 => a <- a + 1, _ => never() };
  out
}"#;

#[tokio::test(flavor = "multi_thread")]
async fn fork_callee_closure_is_dependent() -> Result<()> {
    for mode in Mode::ALL {
        assert_eq!(
            as_i64s(&run_delta(FORK_CALLEE_CLOSURE_TUPLE, mode).await?.0),
            [5, 7, 8, 9]
        );
        assert_eq!(
            as_i64s(&run_delta(FORK_CALLEE_CLOSURE_BLOCK, mode).await?.0),
            [5, 7, 8, 9]
        );
        assert_eq!(
            as_i64s(&run_delta(FORK_CALLEE_CLOSURE_CALL, mode).await?.0),
            [105, 207, 308, 409]
        );
    }
    Ok(())
}

// A builtin given a callback that hands out a reference to its own binding
// must not fork beside a dereference sibling in either order or through a
// wrapper function.
const FORK_BUILTIN_CALLBACK_REF: &str = r#"{
  let a = 0;
  let seed = 0;
  let r: &i64 = &seed;
  let t = (*r, filter(a, |x: i64| { let y = x + 1; r <- once(&y); true }));
  select a { n if n < 5 => a <- a + 1, _ => never() };
  t
}"#;

const FORK_BUILTIN_CALLBACK_REF_WRAPPED: &str = r#"{
  let a = 0;
  let seed = 0;
  let r: &i64 = &seed;
  let run = |v: i64| filter(v, |x: i64| { let y = x + 1; r <- once(&y); true });
  let t = (*r, run(a));
  select a { n if n < 5 => a <- a + 1, _ => never() };
  t
}"#;

const FORK_BUILTIN_CALLBACK_REF_FIRST: &str = r#"{
  let a = 0;
  let seed = 0;
  let r: &i64 = &seed;
  let t = (filter(a, |x: i64| { let y = x + 1; r <- once(&y); true }), *r);
  select a { n if n < 5 => a <- a + 1, _ => never() };
  t
}"#;

#[tokio::test(flavor = "multi_thread")]
async fn fork_builtin_callback_ref_is_dependent() -> Result<()> {
    let want_after: Vec<Value> =
        (0..=6).map(|n| Value::from([Value::I64(n), Value::I64(0)])).collect();
    let want_first: Vec<Value> = [0, 2, 3, 4, 5, 6]
        .into_iter()
        .map(|n| Value::from([Value::I64(0), Value::I64(n)]))
        .collect();
    for mode in Mode::ALL {
        assert_eq!(run_delta(FORK_BUILTIN_CALLBACK_REF, mode).await?.0, want_after);
        assert_eq!(
            run_delta(FORK_BUILTIN_CALLBACK_REF_WRAPPED, mode).await?.0,
            want_after
        );
        assert_eq!(run_delta(FORK_BUILTIN_CALLBACK_REF_FIRST, mode).await?.0, want_first);
    }
    Ok(())
}
