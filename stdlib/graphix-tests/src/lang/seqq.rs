use super::dense_deltas::run_delta;
use anyhow::Result;
use arcstr::ArcStr;
use graphix_compiler::CFlag;
use graphix_package_core::testing::{Mode, TestCtx, as_i64s, config};
use netidx_value::{ValArray, Value};
use tokio::sync::mpsc;

const BURST: &str = r#"
    let mut step = 0;
    step <- select step { n if n < 12 => n + 1, _ => never() };
    let request = select step { 1 | 2 | 3 => step, _ => never() };
"#;

async fn burst_captures(mode: Mode) -> Result<()> {
    let code = format!(
        r#"{{
        {BURST}
        let x = step * 10;
        seqq request {{ sys::time::after_idle(duration:20.ms, (request, x)) }}
    }}"#
    );
    let (values, _) = run_delta(&code, mode).await?;
    let expected: Vec<_> = (1..=3)
        .map(|n| Value::Array(ValArray::from([Value::I64(n), Value::I64(n * 10)])))
        .collect();
    assert_eq!(values, expected);
    Ok(())
}

async fn repeated_outputs(mode: Mode) -> Result<()> {
    let code = format!(
        r#"{{
        {BURST}
        let same = request ~ 7;
        seqq same {{ sys::time::after_idle(duration:10.ms, same) }}
    }}"#
    );
    let (values, _) = run_delta(&code, mode).await?;
    assert_eq!(as_i64s(&values), [7, 7, 7]);
    Ok(())
}

async fn delayed_capture(mode: Mode) -> Result<()> {
    let code = format!(
        r#"{{
        {BURST}
        let late = sys::time::after_idle(duration:30.ms, 22);
        seqq request {{ late }}
    }}"#
    );
    let (values, _) = run_delta(&code, mode).await?;
    assert_eq!(as_i64s(&values), [22, 22, 22]);
    Ok(())
}

// A request queued while a capture is bottom waits for it to return,
// matching `seq`: request 1 (at step 1, while x is bottom) waits for
// step 2's 20, request 2 reads 20, and request 3 (at step 3, while x is
// bottom again) waits for step 6's 30.
async fn bottom_capture_waits(mode: Mode) -> Result<()> {
    let code = format!(
        r#"{{
        {BURST}
        let x = select step {{ 0 => 10, 2 => 20, 6 => 30, _ => never() }};
        seqq request {{ (request, x) }}
    }}"#
    );
    let (values, _) = run_delta(&code, mode).await?;
    let expected: Vec<_> = [(1, 20), (2, 20), (3, 30)]
        .into_iter()
        .map(|(a, b)| Value::Array(ValArray::from([Value::I64(a), Value::I64(b)])))
        .collect();
    assert_eq!(values, expected);
    Ok(())
}

// Two captures: when one returns while the other has gone bottom, a
// queued request keeps waiting until both are present together.
async fn two_captures_wait_when_second_goes_bottom(mode: Mode) -> Result<()> {
    let code = r#"{
        let mut step = 0;
        step <- select step { n if n < 16 => n + 1, _ => never() };
        let go = select step { 3 => step, _ => never() };
        let x = select step { 0 => 1, n if n <= 5 => never(), _ => 10 };
        let y = select step { n if n <= 4 => 2, n if n <= 8 => never(), _ => 20 };
        seqq go { (go, x, y) }
    }"#;
    let (values, _) = run_delta(code, mode).await?;
    assert_eq!(
        values,
        [Value::Array(ValArray::from([Value::I64(3), Value::I64(10), Value::I64(20)]))]
    );
    Ok(())
}

async fn call_trigger_debounces(mode: Mode) -> Result<()> {
    let code = format!(
        r#"{{
        {BURST}
        let mut last = 0;
        last <- request;
        seqq sys::time::after_idle(duration:20.ms, request) {{ last }}
    }}"#
    );
    let (values, _) = run_delta(&code, mode).await?;
    assert_eq!(as_i64s(&values), [3]);
    Ok(())
}

// A bound trigger under seqq is the value that queued the run.
async fn let_binds_each_request(mode: Mode) -> Result<()> {
    let code = format!(
        r#"{{
        {BURST}
        seqq let v = request * 10 {{ sys::time::after_idle(duration:20.ms, v) }}
    }}"#
    );
    let (values, _) = run_delta(&code, mode).await?;
    assert_eq!(as_i64s(&values), [10, 20, 30]);
    Ok(())
}

async fn live_until(mode: Mode) -> Result<()> {
    let code = r#"{
        let mut ready = false;
        ready <- sys::time::after_idle(duration:30.ms, true);
        seqq { until live(ready); 42 }
    }"#;
    let (values, _) = run_delta(code, mode).await?;
    assert_eq!(as_i64s(&values), [42]);
    Ok(())
}

// An `until` waits on `live(step)` while `request` is this run's request,
// as it is under `seq`.
async fn until_waits_on_its_own_request(mode: Mode) -> Result<()> {
    for kw in ["seq", "seqq"] {
        let code = format!(
            r#"{{
            let mut step = 0;
            step <- select step {{ n if n < 60 => n + 1, _ => never() }};
            let request = select step {{ 1 | 30 => step, _ => never() }};
            let done = {kw} request {{ until live(step) > request + 10; request }};
            done ~ step - done
        }}"#
        );
        let (values, _) = run_delta(&code, mode).await?;
        let waits = as_i64s(&values);
        assert_eq!(waits.len(), 2, "{kw}: {waits:?}");
        assert!(waits.iter().all(|w| (11..16).contains(w)), "{kw}: {waits:?}");
    }
    Ok(())
}

async fn live_writes(mode: Mode) -> Result<()> {
    for body in ["n <- n + 1; n", "let target = &mut n; *target <- *target + 1; *target"]
    {
        let code = format!(r#"{{ {BURST} let mut n = 0; seqq request {{ {body} }} }}"#);
        let (values, _) = run_delta(&code, mode).await?;
        assert_eq!(as_i64s(&values), [1, 2, 3], "{body}");
    }
    Ok(())
}

async fn capture_scopes(mode: Mode) -> Result<()> {
    let code = format!(
        r#"{{
        {BURST}
        let x = step * 10;
        seqq request {{
            let y = {{ let x = request; x + 1 }};
            let values = array::map([y], |x| x + 1);
            (request, x, values[0]?)
        }}
    }}"#
    );
    let (values, _) = run_delta(&code, mode).await?;
    let expected: Vec<_> = (1..=3)
        .map(|n| {
            Value::Array(ValArray::from([
                Value::I64(n),
                Value::I64(n * 10),
                Value::I64(n + 2),
            ]))
        })
        .collect();
    assert_eq!(values, expected);
    Ok(())
}

async fn abort_releases(mode: Mode) -> Result<()> {
    let code = format!(
        r#"{{
        {BURST}
        let f = |n: i64| select n {{ 2 => error(`Oops)?, n => n }};
        catch(e) println(e);
        seqq request {{ f(request) }}
    }}"#
    );
    let (values, out) = run_delta(&code, mode).await?;
    assert_eq!(as_i64s(&values), [1, 3]);
    assert_eq!(out.lines().count(), 1);
    Ok(())
}

async fn block_lets_are_local(mode: Mode) -> Result<()> {
    let code = format!(
        r#"{{
        {BURST}
        let x = 100;
        seqq request {{
            {{ let x = request; x }};
            x
        }}
    }}"#
    );
    let (values, _) = run_delta(&code, mode).await?;
    assert_eq!(as_i64s(&values), [100, 100, 100]);
    Ok(())
}

// A seqq in an arm runs again when its trigger fires at a later entry;
// one with no trigger runs at the arm's birth only. The arm sleeps once
// its run issued (tick 2) and is entered again at once (tick 3).
async fn sleep_restarts(mode: Mode) -> Result<()> {
    let idle = "sys::time::after_idle(duration:20.ms, tick)";
    for (trigger, expr, expect) in [
        ("", "tick", &[1][..]),
        ("tick", "tick", &[1, 3]),
        ("", idle, &[1]),
        ("tick", idle, &[1, 3]),
    ] {
        let code = format!(
            r#"{{
        let mut tick = 1;
        let mut issued = never<i64>();
        select tick {{
            1 | 3 => seqq {trigger} {{ let value = {expr}; issued <- value; value }},
            _ => never()
        }};
        tick <- select tick {{ 1 => issued ~ 2, 2 => tick ~ 3, _ => never() }};
        issued
    }}"#
        );
        let (values, _) = run_delta(&code, mode).await?;
        assert_eq!(as_i64s(&values), expect, "seqq {trigger}: {expr}");
    }
    Ok(())
}

async fn reference_inputs(mode: Mode) -> Result<()> {
    let code = format!(
        r#"{{
        {BURST}
        let mut a = 0;
        let mut b = 0;
        let target = select step {{ 1 => &mut a, _ => &mut b }};
        let done = seqq request {{ *target <- request; request }};
        done ~ (a, b)
    }}"#
    );
    let (values, _) = run_delta(&code, mode).await?;
    assert_eq!(
        values,
        [
            Value::Array(ValArray::from([Value::I64(1), Value::I64(0)])),
            Value::Array(ValArray::from([Value::I64(1), Value::I64(2)])),
            Value::Array(ValArray::from([Value::I64(1), Value::I64(3)])),
        ]
    );
    Ok(())
}

async fn function_captures_stay_static(mode: Mode) -> Result<()> {
    let code = format!(
        r#"{{
        {BURST}
        let k = 5;
        let h = |x: i64| -> i64 x * 2 + k;
        seqq request {{ let a = #[native] h(request + k); a }}
    }}"#
    );
    let (values, _) = run_delta(&code, mode).await?;
    assert_eq!(as_i64s(&values), [17, 19, 21]);
    Ok(())
}

async fn unhandled_warnings(mode: Mode) -> Result<()> {
    let (tx, _rx) = mpsc::channel(100);
    let flags = mode.flags() | CFlag::WarnUnhandled | CFlag::WarningsAreErrors;
    let ctx = TestCtx::start(
        config(tx, &crate::TEST_REGISTER, vec![], |ctx| {
            ctx.control.set_par_mode(mode.par())
        })?
        .flags(flags),
    )
    .await?;
    for code in [
        "seq { 42 }",
        "{ let f = || seq { 42 }; f() }",
        "seqq { 42 }",
        "{ let f = || seqq { 42 }; f() }",
        "seqq { sys::time::after_idle(duration:1.ms, 42) }",
        "{ catch(e) e ~ null; let v: [i64, Error<`Expected>] = 42; seqq { v? } }",
    ] {
        ctx.rt.compile(ArcStr::from(code)).await?;
    }
    for code in [
        "{ let v: [i64, Error<`Expected>] = 42; seqq { v? } }",
        "{ let f = |n| select n { 0 => (n ~ error(`Expected))?, n => n }; seqq { f(0) } }",
    ] {
        let error = ctx.rt.compile(ArcStr::from(code)).await.unwrap_err();
        assert!(format!("{error:#}").contains("will not be caught"), "{error:#}");
    }
    ctx.shutdown().await;
    Ok(())
}

// A run a sleep aborts returns its queue's credit at the wake, so the
// requests after the wake run in order.
async fn aborted_run_returns_its_credit(mode: Mode) -> Result<()> {
    let code = r#"{
        let tick = count(sys::time::timer(duration:100.ms, 6)?);
        let mut issued = never<i64>();
        select tick {
            2 => never(),
            _ => seqq tick {
                let value = sys::time::after_idle(duration:150.ms, tick);
                issued <- value;
                value
            }
        };
        issued
    }"#;
    let (values, _) = run_delta(code, mode).await?;
    assert_eq!(as_i64s(&values), [3, 4, 5, 6]);
    Ok(())
}

// Requests banked while a capture is absent are each paid when it
// arrives; payments in flight when the arm sleeps are paid at the wake.
async fn banked_requests_survive_a_sleep(mode: Mode) -> Result<()> {
    let code = r#"{
        let mut step = 0;
        step <- select step { n if n < 20 => n + 1, _ => never() };
        let request = select step { 1 | 2 | 3 | 4 => step, _ => never() };
        let mut late: i64 = never();
        late <- select step { 6 => 100, _ => never() };
        let mut is_on = true;
        is_on <- late ~ false;
        is_on <- select step { 10 => true, _ => never() };
        select is_on { true => seqq request { late }, false => never() }
    }"#;
    let (values, _) = run_delta(code, mode).await?;
    assert_eq!(as_i64s(&values), [100, 100, 100, 100]);
    Ok(())
}

modes!(aborted_run_returns_its_credit);
modes!(banked_requests_survive_a_sleep);
modes!(burst_captures);
modes!(repeated_outputs);
modes!(delayed_capture);
modes!(bottom_capture_waits);
modes!(two_captures_wait_when_second_goes_bottom);
modes!(call_trigger_debounces);
modes!(let_binds_each_request);
modes!(live_until);
modes!(until_waits_on_its_own_request);
modes!(live_writes);
modes!(capture_scopes);
modes!(abort_releases);
modes!(block_lets_are_local);
modes!(sleep_restarts);
modes!(reference_inputs);
modes!(unhandled_warnings);
modes!(function_captures_stay_static);

async fn flush_between_short_runs(mode: Mode) -> Result<()> {
    let code = r#"{
        let mut k = 0;
        k <- select k { s if s < 60 => s + 1, _ => never() };
        let go = select k < 10 { true => k, false => never() };
        let fl = filter(k, |x| (x > 12) && (x < 30));
        seqq let c = go; flush(fl) {
            let s = live(k);
            c
        }
    }"#;
    let (values, _) = run_delta(code, mode).await?;
    assert_eq!(as_i64s(&values), [0, 1, 2]);
    Ok(())
}

modes!(flush_between_short_runs);

// A flush at any cycle of the handoff window between run 2 finishing
// (k=11) and run 3 completing (k=15) drops request 3 (and 4..9), whether
// or not the flush reads the dequeued request, and returns the queue
// credit so a request arriving with or after the flush still runs.
async fn flush_cancels_handoff_window(mode: Mode) -> Result<()> {
    for at in [12, 13, 14] {
        for (label, flush_expr) in [
            ("independent", format!("filter(k, |x| x == {at})")),
            ("reads_request", format!("filter(k, |x| x == {at}) ~ c")),
        ] {
            let code = format!(
                r#"{{
                let mut k = 0;
                k <- select k {{ s if s < 60 => s + 1, _ => never() }};
                let go = select k {{ s if s < 10 => s, {at} => 99, 30 => 100, _ => never() }};
                seqq let c = go; flush({flush_expr}) {{
                    let s = live(k);
                    c
                }}
            }}"#
            );
            let (values, _) = run_delta(&code, mode).await?;
            assert_eq!(as_i64s(&values), [0, 1, 2, 99, 100], "at={at} {label}");
        }
    }
    Ok(())
}

modes!(flush_cancels_handoff_window);
pub(super) const DELAYED_CAPTURE_REQUESTS: &str = r#"{
        let mut step = 0;
        step <- select step { n if n < 15 => n + 1, _ => never() };
        let request = select step { 1 | 2 | 3 => step, _ => never() };
        let mut capture = never<i64>();
        capture <- select step { 6 => 22, _ => never() };
        seqq let value = request { (value, capture) }
    }"#;

async fn delayed_capture_keeps_each_request(mode: Mode) -> Result<()> {
    use poolshark::local::LPooled;
    let (values, _) = run_delta(DELAYED_CAPTURE_REQUESTS, mode).await?;
    let expected: LPooled<Vec<_>> = (1..=3)
        .map(|n| Value::Array(ValArray::from([Value::I64(n), Value::I64(22)])))
        .collect();
    assert_eq!(&values[..], &expected[..]);
    Ok(())
}

modes!(delayed_capture_keeps_each_request);

// Requests waiting for a bottom capture share its first complete snapshot,
// even if the capture changes before queued requests dequeue; a request
// arriving after the change takes the new snapshot.
async fn delayed_capture_shares_first_complete_snapshot(mode: Mode) -> Result<()> {
    use poolshark::local::LPooled;
    let code = r#"{
        let mut step = 0;
        step <- select step { n if n < 15 => n + 1, _ => never() };
        let request = select step { 1 | 2 | 3 | 10 => step, _ => never() };
        let mut capture = never<i64>();
        capture <- select step { 6 => 22, 8 => 33, _ => never() };
        seqq let value = request {
            until live(step) >= 12;
            (value, capture)
        }
    }"#;
    let (values, _) = run_delta(code, mode).await?;
    let expected: LPooled<Vec<_>> = [(1, 22), (2, 22), (3, 22), (10, 33)]
        .into_iter()
        .map(|(a, b)| Value::Array(ValArray::from([Value::I64(a), Value::I64(b)])))
        .collect();
    assert_eq!(&values[..], &expected[..]);
    Ok(())
}

modes!(delayed_capture_shares_first_complete_snapshot);

/// The body's period is 11 cycles, so one of these `t` ends a request in the
/// cycle its step completes, wherever the lowering moves that cycle.
const NESTED_RERUN: &str = r#"{
        let mut c = 0;
        c <- select c < 180 { true => c + 1, false => never() };
        let n = select c { 0 => 0, 80 => 1, _ => never() };
        let mut f = 0;
        f <- select c % 7 { 0 => c ~ f + 1, _ => never() };
        let probe = |t: i64| seq let k = n {
            {
                let v = seqq let j = f {
                    until live(c) % 11 == 0;
                    println("[t] [k] [j]");
                    j
                };
                let w = select live(c) >= t + k * 80 { true => true, false => never() };
                v
            };
            k
        };
        [probe(24), probe(25), probe(26), probe(27), probe(28), probe(29),
         probe(30), probe(31), probe(32), probe(33), probe(34)]
    }"#;

async fn a_rerun_keeps_every_request(mode: Mode) -> Result<()> {
    use poolshark::local::LPooled;
    let (_, out) = run_delta(NESTED_RERUN, mode).await?;
    let lines: LPooled<Vec<(i64, i64, i64)>> = out
        .lines()
        .map(|l| {
            let mut n = l.split(' ').map(|n| n.parse::<i64>().unwrap());
            (n.next().unwrap(), n.next().unwrap(), n.next().unwrap())
        })
        .collect();
    for t in 24..=34 {
        for k in 0..=1 {
            let run: LPooled<Vec<i64>> = lines
                .iter()
                .filter(|(a, b, _)| *a == t && *b == k)
                .map(|(_, _, j)| *j)
                .collect();
            assert!(run.len() >= 2, "t {t} run {k} ran {:?}: {out}", &run[..]);
            assert!(
                run.windows(2).all(|w| w[0] + 1 == w[1]),
                "t {t} run {k} lost a request, {:?}: {out}",
                &run[..]
            );
        }
    }
    Ok(())
}

modes!(a_rerun_keeps_every_request);

async fn a_write_a_run_left_does_not_fire_in_the_next(mode: Mode) -> Result<()> {
    let code = r#"{
        let mut c = 0;
        c <- select c < 40 { true => c + 1, false => never() };
        let n = select c { 0 => 0, 20 => 1, _ => never() };
        let mut fires = 0;
        let body = |k: i64| {
            let mut x = never<i64>();
            x <- select c { 6 => 7, _ => never() };
            fires <- x ~ fires + 1;
            select c >= 6 + k * 20 { true => k, false => never() }
        };
        let runs = seq let k = n { body(k); k };
        select c { 40 => (runs, fires), _ => never() }
    }"#;
    let (values, _) = run_delta(code, mode).await?;
    assert_eq!(values, [Value::Array(ValArray::from([Value::I64(1), Value::I64(0)]))]);
    Ok(())
}

modes!(a_write_a_run_left_does_not_fire_in_the_next);

// The arm, the second slot and the call are entered at clk 2: the machine's
// state is made there, and no constant the program wrote fires. The first
// slot is born with the program (`f`). The flush at clk 9 drops the run of
// request 1 and the queued request 2; the abort drops `seq`'s run.
async fn a_later_arm_births_only_the_machines_state(mode: Mode) -> Result<()> {
    let code = r#"{
        let mut clk = 0;
        clk <- select clk { n if n < 30 => n + 1, _ => never() };
        let t = select clk { 0 | 1 => 0, _ => 1 };
        let xs = select clk { 0 | 1 => [1], _ => [1, 2] };
        let req = select clk { 6 => 1, 7 => 2, 16 => 3, _ => never() };
        let cancel = select clk { 9 => true, _ => never() };
        let mut a = 0; let mut b = 0; let mut c = 0; let mut d = 0; let mut e = 0;
        let mut f = 0; let mut g = 0; let mut queued = 0; let mut ran = 0;
        select t { 1 => { on 7 { a <- a + 1 }; 0 }, _ => 0 };
        select t { 1 => { seqq 7 { b <- b + 1 }; 0 }, _ => 0 };
        select t { 1 => { seqq { c <- c + 1 }; 0 }, _ => 0 };
        select t { 1 => { seqq let k = 7 { d <- d + k }; 0 }, _ => 0 };
        select t { 1 => { seq let k: i64 = 7 { e <- e + k }; 0 }, _ => 0 };
        array::map(xs, |x| { seqq 7 { f <- f + 1 }; x });
        let h = |x: i64| { on 7 { g <- g + 1 }; x };
        select t { 1 => h(0), _ => 0 };
        select t {
            1 => {
                seqq req; flush(cancel) {
                    until live(clk) > 14;
                    queued <- queued * 10 + req
                };
                0
            },
            _ => 0
        };
        select t {
            1 => {
                seq req; abort(cancel) { until live(clk) > 14; ran <- ran * 10 + req };
                0
            },
            _ => 0
        };
        select clk { 30 => (a, b, c, d, e, f, g, queued, ran), _ => never() }
    }"#;
    let (values, _) = run_delta(code, mode).await?;
    let expected = [0, 0, 0, 0, 0, 1, 0, 3, 3].map(Value::I64);
    assert_eq!(values, [Value::Array(ValArray::from(expected))]);
    Ok(())
}

modes!(a_later_arm_births_only_the_machines_state);
