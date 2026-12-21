// Integration tests for compiler runtime and analysis invariants.

use super::dense_deltas::{run_delta, run_delta_with};
use crate::TEST_REGISTER;
use anyhow::{Context, Result};
use arcstr::literal;
use graphix_compiler::{
    BindId, CFlag, ParMode, Scope, StopCause,
    expr::{Load, ModPath},
    rt::{
        GXEvent, RegistrationImage,
        debug::{
            Client, Debugger,
            proto::{Command, Outcome, Reply, When},
        },
    },
};
use graphix_package_core::{
    run,
    testing::{Collect, FuseExpect, Mode, TestCtx, as_i64s, config, data, is, refused},
};
use netidx::publisher::Value;
use std::time::Duration;
use tokio::{
    sync::{mpsc, oneshot},
    time::timeout,
};

// A builtin handed a callback that calls a pure function or writes an
// unrelated variable keeps `seqq` captures of other variables as snapshots.
const SEQQ_BUILTIN_CALLBACK_SNAPSHOTS: &str = r#"{
  let mut step = 0;
  step <- select step { n if n < 12 => n + 1, _ => never() };
  let mut x = 0;
  x <- step ~ step;
  let mut z = 0;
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
  let mut x1 = 0;
  let mut x2 = 0;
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
  let mut b = 0;
  let mut cb = |x: i64| -> bool true;
  cb <- once(b) ~ |x: i64| -> bool { b <- x; true };
  let mut step = 0;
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
  let mut f = |n: i64| -> i64 n * 2;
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
  let mut f = |n: i64| -> i64 n * 2;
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
  let mut a = 0;
  let mk = || { let y = a + 1; |z: i64| y + z };
  let mut h = |z: i64| z;
  let t = (mk(), h(5));
  h <- once(t.0);
  select a { n if n < 3 => a <- a + 1, _ => never() };
  t.1
}"#;

const FORK_CALLEE_CLOSURE_BLOCK: &str = r#"{
  let mut a = 0;
  let mut h = |z: i64| z;
  let mk = || { let y = a + 1; h <- once(|z: i64| y + z); a };
  let out = { mk(); h(5) };
  select a { n if n < 3 => a <- a + 1, _ => never() };
  out
}"#;

const FORK_CALLEE_CLOSURE_CALL: &str = r#"{
  let mut a = 0;
  let mut h = |z: i64| z;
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
  let mut a = 0;
  let seed = 0;
  let mut r: &i64 = &seed;
  let t = (*r, filter(a, |x: i64| { let y = x + 1; r <- once(&y); true }));
  select a { n if n < 5 => a <- a + 1, _ => never() };
  t
}"#;

const FORK_BUILTIN_CALLBACK_REF_WRAPPED: &str = r#"{
  let mut a = 0;
  let seed = 0;
  let mut r: &i64 = &seed;
  let run = |v: i64| filter(v, |x: i64| { let y = x + 1; r <- once(&y); true });
  let t = (*r, run(a));
  select a { n if n < 5 => a <- a + 1, _ => never() };
  t
}"#;

const FORK_BUILTIN_CALLBACK_REF_FIRST: &str = r#"{
  let mut a = 0;
  let seed = 0;
  let mut r: &i64 = &seed;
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

// A failed definition assertion stays pending so subsequent dynamic module
// loads calling the same definition keep refusing it.
const DEF_ASSERTION_REPEATED_LOAD: &str = r#"{
  #[tail_recursive]
  let rec g = |x: i64| -> i64 select x { 0 => 0, n => g(n - 1) + 1 };
  let mut ep = 0;
  ep <- select ep { n if n < 8 => n + 1, _ => never() };
  let mut src: string = never();
  src <- select ep { 2 => "let v = g(3)", 5 => "let v = g(4)", _ => never() };
  let st = mod m dynamic { sig { use super::g; val v: i64 }; source src };
  let mut seen = "";
  seen <- st ~ "[seen]|[select st { error as e => "refused", null as _ => "loaded" }]";
  let v = any(-1, m::v);
  select ep { 8 => ep ~ "[seen]|v=[v]", _ => never() }
}"#;

#[tokio::test(flavor = "multi_thread")]
async fn def_assertion_refused_on_every_load() -> Result<()> {
    let want = Value::from("|refused|refused|v=-1");
    for mode in Mode::ALL {
        assert_eq!(run_delta(DEF_ASSERTION_REPEATED_LOAD, mode).await?.0, [want.clone()]);
    }
    Ok(())
}

// `#[sync]` refuses a builtin callback that reaches an async fn parameter
// through a local lambda or nested builtin, and accepts a sync argument.
const SYNC_CALLBACK_VIA_LOCAL_CALLEE: &str = r#"{
  #[sync]
  let d = |f: fn(v: i64) -> bool, v: i64| {
    let k = |y| f(y);
    let g = |x| k(x);
    filter(v, g)
  };
  d(|x| sys::time::after_idle(duration:10.ms, x) > 0, 3)
}"#;

const SYNC_INLINE_CALLBACK_VIA_LOCAL_CALLEE: &str = r#"{
  #[sync]
  let d = |f: fn(v: i64) -> bool, v: i64|
    filter(v, |x| {
      let k = |y| f(y);
      k(x)
    });
  d(|x| sys::time::after_idle(duration:10.ms, x) > 0, 3)
}"#;

const SYNC_CALLBACK_VIA_LOCAL_CALLEE_SYNC_OK: &str = r#"{
  #[sync]
  let d = |f: fn(v: i64) -> bool, v: i64| {
    let k = |y| f(y);
    let g = |x| k(x);
    filter(v, g)
  };
  d(|x| x > 0, 3)
}"#;

run!(
    sync_callback_via_local_callee_refused,
    SYNC_CALLBACK_VIA_LOCAL_CALLEE,
    refused("#[sync]: this function is async");
    FuseExpect::None;
    build_only
);

run!(
    sync_inline_callback_via_local_callee_refused,
    SYNC_INLINE_CALLBACK_VIA_LOCAL_CALLEE,
    refused("#[sync]: this function is async");
    FuseExpect::None;
    build_only
);

run!(
    sync_callback_via_local_callee_sync_ok,
    SYNC_CALLBACK_VIA_LOCAL_CALLEE_SYNC_OK,
    is(Value::I64(3));
    FuseExpect::None
);

// Builtins handed values holding an abstract type (`array::sort`) and map
// literals keyed by one mark core-trait hook reads (`reads.all`) and do not
// fork in parallel with siblings that publish a reference (`makes_refs`);
// without a conflicting publication they run in parallel cleanly.
const FORK_SORT_HOOK_WRITES_SERIAL: &str = r#"{
  type C = Abstract<i64>;
  let mut a = 0;
  let seed = 0;
  let mut r_slot: &i64 = &seed;
  impl Eq for C { let eq = |x, y| x.0 == y.0 };
  impl Ord for C {
    let cmp = |x, y|
      select (x.0, y.0) {
        (p, q) if p > q => `Less,
        (p, q) if p < q => `Greater,
        _ => `Equal
      }
  };
  let mk = |v: i64| { let y = a + v; r_slot <- once(&y); y };
  let xs = [C(a + 10), C(1), C(30)];
  let t = #[parallel] (mk(1), array::sort(xs));
  select a { n if n < 4 => a <- a + 1, _ => never() };
  t
}"#;

const FORK_MAP_HOOK_WRITES_SERIAL: &str = r#"{
  type C = Abstract<i64>;
  let mut a = 0;
  let seed = 0;
  let mut r_slot: &i64 = &seed;
  impl Eq for C { let eq = |x, y| x.0 == y.0 };
  impl Ord for C {
    let cmp = |x, y|
      select (x.0, y.0) {
        (p, q) if p > q => `Less,
        (p, q) if p < q => `Greater,
        _ => `Equal
      }
  };
  let mk = |v: i64| { let y = a + v; r_slot <- once(&y); y };
  let k1 = C(a + 10);
  let k2 = C(1);
  let k3 = C(30);
  let t = #[parallel] (mk(1), {k1 => 1, k2 => 2, k3 => 3});
  select a { n if n < 4 => a <- a + 1, _ => never() };
  t
}"#;

const FORK_SORT_AND_MAP_HOOK_PURE_OK: &str = r#"{
  type C = Abstract<i64>;
  let mut a = 0;
  impl Eq for C { let eq = |x, y| x.0 == y.0 };
  impl Ord for C {
    let cmp = |x, y|
      select (x.0, y.0) {
        (p, q) if p > q => `Less,
        (p, q) if p < q => `Greater,
        _ => `Equal
      }
  };
  let mk = |v: i64| a + v;
  let s = #[parallel] (mk(1), array::map(array::sort([C(a + 10), C(1), C(30)]), |c: C| c.0));
  let m = #[parallel] (
    mk(1),
    map::fold({C(a + 10) => 1, C(1) => 2, C(30) => 3}, 0, |acc: i64, v: i64| acc * 10 + v)
  );
  select a { n if n < 4 => a <- a + 1, _ => never() };
  (s, m)
}"#;

run!(
    fork_sort_hook_sibling_write_refuses_parallel,
    FORK_SORT_HOOK_WRITES_SERIAL,
    refused("#[parallel] has nothing to run in parallel");
    FuseExpect::None;
    build_only
);

run!(
    fork_map_hook_sibling_write_refuses_parallel,
    FORK_MAP_HOOK_WRITES_SERIAL,
    refused("#[parallel] has nothing to run in parallel");
    FuseExpect::None;
    build_only
);

#[tokio::test(flavor = "multi_thread")]
async fn fork_builtin_and_map_hook_reads_stay_ordered() -> Result<()> {
    let want: Vec<Value> = (0..=4)
        .map(|a| {
            let s = Value::from([
                Value::I64(a + 1),
                Value::from([Value::I64(30), Value::I64(a + 10), Value::I64(1)]),
            ]);
            let m = Value::from([Value::I64(a + 1), Value::I64(312)]);
            Value::from([s, m])
        })
        .collect();
    for mode in Mode::ALL {
        assert_eq!(run_delta(FORK_SORT_AND_MAP_HOOK_PURE_OK, mode).await?.0, want);
    }
    Ok(())
}

// A collection callback calling a function forwarded through an enclosing
// function's formal parameter resolves via `fn_forward_resolutions` and forks.
const PARALLEL_SLOT_THROUGH_FORMAL: &str = r#"{
  let mut n = 0;
  n <- select n { k if k < 6 => k + 1, _ => never() };
  let work = |x: i64, t: i64| -> i64 x * 2 + t;
  let apply = |xs: Array<i64>, t: i64, f: fn(x: i64, t: i64) -> i64| -> Array<i64>
    #[parallel] array::map(xs, |x| f(x, t));
  let r = apply([1, 2, 3, 4, 5, 6, 7, 8], n, work);
  array::fold(r, 0, |a, v| a + v)
}"#;

#[tokio::test(flavor = "multi_thread")]
async fn parallel_slot_call_through_formal_forks() -> Result<()> {
    while graphix_compiler::cost::calibration().is_none() {
        tokio::time::sleep(Duration::from_millis(5)).await;
    }
    let want = Value::I64(72 + 8 * 6);
    for mode in [Mode::Interp, Mode::Jit] {
        let ran = run_delta_with(
            PARALLEL_SLOT_THROUGH_FORMAL,
            mode,
            |ctx| ctx.control.set_par_mode(ParMode::Auto),
            Collect::Settled,
        )
        .await?;
        assert_eq!(ran.values.last(), Some(&want));
        assert!(ran.forks > 0, "{mode:?}: #[parallel] slot through formal did not fork");
    }
    Ok(())
}

// A returned function whose labeled default reads a capture from its enclosing
// definition keeps its held captures and shared `BodyShare` across a warm
// registration image restore, so dynamic modules and later inputs omitting the
// default compile identically cold and warm.
const HELD_DEFAULT_DIRECT_PROG: &str = r#"
let mk = |z: i64| |#d = z, x: i64| d + x;
let g = mk(1);
let status = mod m dynamic {
    sig {
        use super::g;
        val v: i64
    };
    source "let v = g(2)"
};
select status {
    error as e => never(dbg(e)),
    null as _ => m::v
}
"#;

const HELD_DEFAULT_RETURNED_LOCAL_PROG: &str = r#"
let outer = |n: i64| { let inner = |#m: i64 = n * 2, k: i64| k + m; inner };
let st = mod m dynamic {
    sig { use super::outer; val v: i64 };
    source "let v = outer(3)(5)"
};
(st, m::v)
"#;

async fn run_cold_and_warm_program(program: &str, want: Value) -> Result<()> {
    let run_once = |image: Option<bytes::Bytes>| {
        let program = program.to_string();
        async move {
            let (tx, mut rx) = mpsc::channel(256);
            let (reg_tx, _reg_rx) = oneshot::channel();
            let (prog_tx, prog_rx) = oneshot::channel();
            let cfg = config(tx, TEST_REGISTER, vec![], |_| {})?
                .flags(CFlag::FusionDisabled.into());
            let source = Load::Text(program.into());
            let cfg = match image {
                None => cfg
                    .program(source)
                    .registration(RegistrationImage::save(reg_tx))
                    .program_image(prog_tx),
                Some(img) => {
                    drop(prog_tx);
                    cfg.registration(RegistrationImage::load(img))
                }
            };
            let ctx = TestCtx::start(cfg).await?;
            let written = match prog_rx.await {
                Ok(img) => Some(img?.image),
                Err(_) => None,
            };
            let comp = ctx.rt.program().await?.expect("program root");
            let id = comp.exprs[0].id;
            ctx.rt.wait_idle().await?;
            let mut vals = Vec::new();
            while let Ok(mut b) = rx.try_recv() {
                for e in b.drain(..) {
                    if let GXEvent::Updated(eid, v) = e
                        && eid == id
                    {
                        vals.push(data(v));
                    }
                }
            }
            let stats = ctx.rt.env_stats().await?;
            ctx.shutdown().await;
            Ok::<_, anyhow::Error>((vals, written, stats.restored))
        }
    };
    let (cold, image, cold_restored) = run_once(None).await?;
    assert!(!cold_restored);
    assert_eq!(cold, [want.clone()]);
    let (warm, _, warm_restored) = run_once(Some(image.expect("program image"))).await?;
    assert!(warm_restored);
    assert_eq!(warm, [want]);
    Ok(())
}

#[tokio::test(flavor = "multi_thread")]
async fn held_returned_default_survives_warm_image() -> Result<()> {
    run_cold_and_warm_program(HELD_DEFAULT_DIRECT_PROG, Value::I64(3)).await?;
    run_cold_and_warm_program(
        HELD_DEFAULT_RETURNED_LOCAL_PROG,
        Value::from([Value::Null, Value::I64(11)]),
    )
    .await?;
    Ok(())
}

// Many collection slots reading a below-defined variable through a
// later-bound closure promote LateFires to its map representation and
// deliver every late update cleanly across cycles.
const MANY_LATE_MAP_READERS_PROG: &str = r#"{
  let mut n = 0;
  n <- select n { x if x < 3 => x + 1, _ => never() };
  let xs = array::init(32, |i| i);
  let mut f: fn(x: i64) -> i64 = never();
  let ys = array::map(xs, |x| f(x));
  let k = n * 10;
  f <- once(|x: i64| x + k);
  array::fold(ys, 0, |acc, v| acc + v)
}"#;

// A multi-step seq that hands off through many steps in one cycle and
// then waits across a cycle that delivers no pc queues many duplicate
// late pc fires across its readers.
const MANY_LATE_SEQ_WAIT_PROG: &str = r#"{
  let mut tick = 0;
  tick <- select tick { x if x < 2 => x + 1, _ => never() };
  let r = seq let t = 0 {
    let a0 = t + 1;
    let a1 = a0 + 1;
    let a2 = a1 + 1;
    let a3 = a2 + 1;
    let a4 = a3 + 1;
    let a5 = a4 + 1;
    let a6 = a5 + 1;
    let a7 = a6 + 1;
    let a8 = a7 + 1;
    let a9 = a8 + 1;
    let a10 = a9 + 1;
    let a11 = a10 + 1;
    let a12 = a11 + 1;
    let a13 = a12 + 1;
    let a14 = a13 + 1;
    let a15 = a14 + 1;
    until live(tick) == 2;
    a15 + 100
  };
  r
}"#;

#[tokio::test(flavor = "multi_thread")]
async fn many_late_readers_deliver_in_all_modes() -> Result<()> {
    // sum(0..32) = 496; k takes values 0, 10, 20, 30 across cycles.
    let base: i64 = (0..32).sum();
    let want_map = vec![
        Value::I64(base),
        Value::I64(base + 32 * 10),
        Value::I64(base + 32 * 20),
        Value::I64(base + 32 * 30),
    ];
    for mode in Mode::ALL {
        assert_eq!(run_delta(MANY_LATE_MAP_READERS_PROG, mode).await?.0, want_map);
        assert_eq!(
            run_delta(MANY_LATE_SEQ_WAIT_PROG, mode).await?.0,
            vec![Value::I64(116)]
        );
    }
    Ok(())
}

// Patching a map keyed by an `Abstract` type with a user `Ord` impl must run
// under `with_control` in both `GX::deliver` and `GX::set_deref` so activation
// budgets and interrupts stop runaway comparisons.
const MAP_PATCH_ORD_PROG: &str = r#"
type K = Abstract<i64>;
let arm = false;
let rec deep = |n: i64| -> i64 select n { 0 => 0, k => deep(k - 1) + 1 };
impl Eq for K { let eq = |a, b| a.0 == b.0 };
impl Ord for K {
  let cmp = |a, b| {
    let w = deep(select (arm, a) { (true, _) => 200, (false, _) => 0 });
    select (a.0 + (w - w) < b.0, a.0 > b.0) {
      (true, _) => `Less,
      (_, true) => `Greater,
      _ => `Equal
    }
  }
};
let mut m = {K(1) => 10, K(2) => 20};
let r = &mut m{K(1)};
let go: [i64, null] = null;
select go { i64 as v => *r <- v, null => never() };
m{K(1)}$
"#;

async fn check_map_patch_budget(via_set_deref: bool, fusion_off: bool) -> Result<()> {
    let (tx, mut rx) = mpsc::channel(256);
    tokio::spawn(async move { while rx.recv().await.is_some() {} });
    let mut cfg = config(tx, TEST_REGISTER, vec![], |_| {})?;
    if fusion_off {
        cfg = cfg.flags(CFlag::FusionDisabled.into());
    }
    let ctx = TestCtx::start(cfg).await?;
    let _comp = ctx.rt.compile(MAP_PATCH_ORD_PROG.into()).await?;
    ctx.rt.wait_idle().await?;
    let env = ctx.rt.get_env().await?;
    let arm_bid = env
        .lookup_bind(&Scope::root().lexical, &ModPath::from(["arm"]))?
        .context("missing arm")?
        .1
        .id;
    let go_bid = env
        .lookup_bind(&Scope::root().lexical, &ModPath::from(["go"]))?
        .context("missing go")?
        .1
        .id;
    let r_ref =
        ctx.rt.compile_ref_by_name(&env, &Scope::root(), &ModPath::from(["r"])).await?;
    let cell = r_ref.last.clone().context("r has no value")?.cast_to::<BindId>()?;
    drop(r_ref);
    ctx.rt.set(arm_bid, Value::Bool(true))?;
    ctx.rt.wait_idle().await?;
    let budget = ctx.rt.control().live_activations() + 64;
    ctx.rt.control().set_activation_budget(budget);
    if via_set_deref {
        ctx.rt.set_deref(cell, Value::I64(99))?;
    } else {
        ctx.rt.set(go_bid, Value::I64(99))?;
    }
    timeout(Duration::from_secs(5), ctx.rt.ended())
        .await
        .context("runtime did not abort on map patch budget overflow")?;
    assert_eq!(ctx.rt.control().stopped_by(), Some(StopCause::Activations));
    Ok(())
}

#[tokio::test(flavor = "multi_thread")]
async fn map_patch_abstract_ord_honors_budget() -> Result<()> {
    for fusion_off in [true, false] {
        check_map_patch_budget(false, fusion_off).await?;
        check_map_patch_budget(true, fusion_off).await?;
    }
    Ok(())
}

// Debugger `break x == v` evaluates equality under `with_value_hooks` and
// `with_control`, honoring custom `impl Eq` on `Abstract` types and runtime
// budgets.
const DEBUG_BREAK_EQ_PROG: &str = r#"
type Mod10 = Abstract<i64>;
impl Eq for Mod10 { let eq = |a, b| (a.0 % 10) == (b.0 % 10) };
type NeverEq = Abstract<i64>;
impl Eq for NeverEq { let eq = |_, _| false };
let x = Mod10(1);
let y = NeverEq(1);
(x, y)
"#;

const DEBUG_BREAK_EQ_BUDGET_PROG: &str = r#"
type DeepEq = Abstract<i64>;
let arm = false;
let rec deep = |n: i64| -> i64 select n { 0 => 0, k => deep(k - 1) + 1 };
impl Eq for DeepEq {
  let eq = |a, b| {
    let w = deep(select (arm, a) { (true, _) => 200, (false, _) => 0 });
    a.0 + (w - w) == b.0
  }
};
let z = DeepEq(1);
z
"#;

#[tokio::test(flavor = "multi_thread")]
async fn debugger_break_equals_uses_custom_eq_and_respects_budget() -> Result<()> {
    // Part 1: custom Eq semantics (no false break on NeverEq, breaks on Mod10).
    let (tx, mut rx) = mpsc::channel(256);
    tokio::spawn(async move { while rx.recv().await.is_some() {} });
    let cfg = config(tx, TEST_REGISTER, vec![], |_| {})?;
    let ctx = TestCtx::start(cfg).await?;
    let _comp = ctx.rt.compile(DEBUG_BREAK_EQ_PROG.into()).await?;
    ctx.rt.wait_idle().await?;

    let debugger = Debugger::new(ctx.rt.clone());
    let (ours, theirs) = tokio::io::duplex(1 << 16);
    let served = tokio::spawn(async move { debugger.serve(theirs).await });
    let mut client = Client::connect(ours).await?;

    let res = client
        .ask(Command::Break {
            target: "y".into(),
            when: When::Equals { value: literal!("NeverEq(5)") },
        })
        .await?;
    assert!(matches!(res, Outcome::Ok(Reply::Watching { .. })), "{res:?}");
    let res = client
        .ask(Command::Set { target: "y".into(), value: literal!("NeverEq(5)") })
        .await?;
    assert!(matches!(res, Outcome::Ok(Reply::Set { .. })), "{res:?}");
    let Outcome::Ok(Reply::Info { info }) = client.ask(Command::Info).await? else {
        panic!("expected Info reply");
    };
    assert!(!info.held, "NeverEq broke falsely on equal payload");

    let res = client
        .ask(Command::Break {
            target: "x".into(),
            when: When::Equals { value: literal!("Mod10(15)") },
        })
        .await?;
    assert!(matches!(res, Outcome::Ok(Reply::Watching { .. })), "{res:?}");
    let res = client
        .ask(Command::Set { target: "x".into(), value: literal!("Mod10(25)") })
        .await?;
    assert!(matches!(res, Outcome::Ok(Reply::Set { .. })), "{res:?}");
    let Outcome::Ok(Reply::Info { info }) = client.ask(Command::Info).await? else {
        panic!("expected Info reply");
    };
    assert!(info.held, "Mod10 missed break on semantically equal value");

    drop(client);
    let _ = timeout(Duration::from_secs(5), served).await;
    ctx.shutdown().await;

    // Part 2: activation budget enforced inside `break z == v`.
    let (tx, mut rx) = mpsc::channel(256);
    tokio::spawn(async move { while rx.recv().await.is_some() {} });
    let cfg = config(tx, TEST_REGISTER, vec![], |_| {})?;
    let ctx = TestCtx::start(cfg).await?;
    let _comp = ctx.rt.compile(DEBUG_BREAK_EQ_BUDGET_PROG.into()).await?;
    ctx.rt.wait_idle().await?;
    let env = ctx.rt.get_env().await?;
    let arm_bid = env
        .lookup_bind(&Scope::root().lexical, &ModPath::from(["arm"]))?
        .context("missing arm")?
        .1
        .id;

    let debugger = Debugger::new(ctx.rt.clone());
    let (ours, theirs) = tokio::io::duplex(1 << 16);
    let served = tokio::spawn(async move { debugger.serve(theirs).await });
    let mut client = Client::connect(ours).await?;
    let res = client
        .ask(Command::Break {
            target: "z".into(),
            when: When::Equals { value: literal!("DeepEq(2)") },
        })
        .await?;
    assert!(matches!(res, Outcome::Ok(Reply::Watching { .. })), "{res:?}");

    ctx.rt.set(arm_bid, Value::Bool(true))?;
    ctx.rt.wait_idle().await?;
    let budget = ctx.rt.control().live_activations() + 64;
    ctx.rt.control().set_activation_budget(budget);
    let _ = client
        .ask(Command::Set { target: "z".into(), value: literal!("DeepEq(2)") })
        .await;
    timeout(Duration::from_secs(5), ctx.rt.ended())
        .await
        .context("runtime did not abort on break == budget overflow")?;
    assert_eq!(ctx.rt.control().stopped_by(), Some(StopCause::Activations));
    drop(client);
    let _ = timeout(Duration::from_secs(5), served).await;
    Ok(())
}
