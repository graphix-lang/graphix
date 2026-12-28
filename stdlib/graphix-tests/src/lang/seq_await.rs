//! `await(e)`: a seq step that waits for the next event of `e`
//! (`design/seq_blocks.md`). It completes on the first fire of `e` since
//! its run was started that no earlier step of the run read.

use anyhow::Result;
use arcstr::ArcStr;
use graphix_compiler::CFlag;
use graphix_package_core::{
    run,
    testing::{Mode, TestCtx, config, prints, refused},
};

/// A clock of twelve steps and a stream `ev`, with no event yet.
macro_rules! clocked {
    ($body:literal) => {
        concat!(
            "{ let mut step = 0; step <- select step { n if n < 12 => n + 1, _ => never() }; ",
            "let mut ev = never<i64>(); ",
            $body,
            " }"
        )
    };
}

// Two awaits in a row take two events, the second one cycle after the
// first or later: an event completes one await.
run!(
    two_awaits_take_two_events,
    clocked!(
        "ev <- select step { 4 => 40, 5 => 50, 9 => 90, _ => never() }; \
         let t = select step { 2 => null, _ => never() }; \
         seq t { let a = await(ev); let b = await(ev); let c = await(ev); \
                 (a, b, c, live(step)) }"
    ),
    prints("[i64:40, i64:50, i64:90, i64:10]")
);

// With one event the second await waits: the seq does not complete.
run!(
    one_event_completes_one_await,
    clocked!(
        "ev <- select step { 4 => 40, _ => never() }; \
         let t = select step { 2 => null, _ => never() }; \
         let v = seq t { await(ev); let r = await(ev); r }; \
         any(v, select step { 12 => -1, _ => never() })"
    ),
    prints("i64:-1")
);

// An event that fired while an earlier step of the run was under way is
// not lost: the await takes it when it is entered.
run!(
    an_event_during_an_earlier_step_is_taken,
    clocked!(
        "ev <- select step { 3 => 30, 8 => 80, _ => never() }; \
         let t = select step { 1 => null, _ => never() }; \
         seq t { until live(step) >= 5; let got = await(ev); (got, live(step)) }"
    ),
    prints("[i64:30, i64:6]")
);

// An event from before the run was started is not this run's: the await
// waits for the next, where `live(once(ev))` takes the one that stands
// unread.
run!(
    an_event_before_the_run_is_waited_past,
    clocked!(
        "ev <- select step { 1 => 10, 8 => 80, _ => never() }; \
         let t = select step { 5 => null, _ => never() }; \
         let a = seq t { let got = await(ev); (got, live(step)) }; \
         let b = seq t { let got = live(once(ev)); (got, live(step)) }; \
         (a, a ~ b)"
    ),
    prints("[[i64:80, i64:9], [i64:10, i64:6]]")
);

// The cycle the run's trigger fires in counts as the run.
run!(
    an_event_in_the_triggers_cycle_is_the_runs,
    clocked!(
        "ev <- select step { 4 => 40, _ => never() }; \
         let t = select step { 5 => null, _ => never() }; \
         seq t { let got = await(ev); (got, live(step)) }"
    ),
    prints("[i64:40, i64:6]")
);

// An event between two runs is neither's.
run!(
    an_event_between_two_runs_is_waited_past,
    clocked!(
        "ev <- select step { 3 => 30, 6 => 60, 10 => 100, _ => never() }; \
         let t = select step { 1 => null, 8 => null, _ => never() }; \
         let v = seq t { let got = await(ev); (got, live(step)) }; \
         array::group(v, |i, _| i == 2)"
    ),
    prints("[[i64:30, i64:4], [i64:100, i64:11]]")
);

// Each queued run starts its own.
run!(
    a_queued_run_awaits_from_its_own_start,
    clocked!(
        "ev <- select step { 3 => 30, 6 => 60, _ => never() }; \
         let t = select step { 1 => 1, 2 => 2, _ => never() }; \
         let v = seqq t { let got = await(ev); (t, got, live(step)) }; \
         array::group(v, |i, _| i == 2)"
    ),
    prints("[[i64:1, i64:30, i64:4], [i64:2, i64:60, i64:8]]")
);

// A bare `await(e);` waits and discards, and one is a step in a try body.
run!(
    await_is_a_statement_and_a_step_of_a_try,
    clocked!(
        "ev <- select step { 3 => 30, 6 => 60, _ => never() }; \
         let t = select step { 1 => null, _ => never() }; \
         seq t { await(ev); let r = try { let got = await(ev); got + 1 } with(e) { -1 }; \
                 (r, live(step)) }"
    ),
    prints("[i64:61, i64:8]")
);

run!(
    await_nested_in_a_call_is_refused,
    "{ let t = 1; let ev = 1; seq t { let n = str::len(\"[await(ev)]\"); n } }",
    refused("write it as a statement of the seq")
);

run!(
    await_outside_a_seq_is_refused,
    "{ let ev = 1; await(ev) }",
    refused("as a step of a seq block")
);

run!(
    await_in_an_on_block_is_refused,
    "{ let k = 1; let ev = 1; on k { await(ev) } }",
    refused("as a step of a seq block")
);

run!(
    await_is_no_name,
    "{ let await = 1; await }",
    refused("can't use keyword as a function or variable name")
);

// A step that is a bare `live` read of a variable waits for nothing, and
// is warned of; one that awaits, one that reads through `live` in a
// larger expression and an `until live(..)` are not.
async fn idle_live_step_warning(mode: Mode) -> Result<()> {
    let (tx, _rx) = tokio::sync::mpsc::channel(100);
    let flags = mode.flags() | CFlag::WarningsAreErrors;
    let ctx = TestCtx::start(
        config(tx, &crate::TEST_REGISTER, vec![], |ctx| {
            ctx.control.set_par_mode(mode.par())
        })?
        .flags(flags),
    )
    .await?;
    const HEAD: &str = "let t = 1; let ev = 1; let ready = true;";
    for body in [
        "seq t { let r = await(ev); r }",
        "seq t { let r = live(ev) + 1; r }",
        "seq t { until live(ready); ev }",
        "seq t { let r = live(once(ev)); r }",
    ] {
        let src = ArcStr::from(format!("{{ {HEAD} {body} }}"));
        ctx.rt.compile(src.clone()).await.map_err(|e| anyhow::anyhow!("{src}: {e:#}"))?;
    }
    for body in [
        "seq t { let r = live(ev); r }",
        "seq t { live(ev); ev }",
        "seq t { let r = try { let x = live(ev); x } with(e) { 0 }; r }",
    ] {
        let src = ArcStr::from(format!("{{ {HEAD} {body} }}"));
        let error = ctx.rt.compile(src.clone()).await.expect_err(&src);
        let error = format!("{error:#}");
        assert!(error.contains("which waits for nothing"), "{src}: {error}");
    }
    ctx.shutdown().await;
    Ok(())
}

modes!(idle_live_step_warning);

// A standing formal initialized quietly from an already-read event is no
// delivery, so awaiting a defaulted-lambda stream bound outside the seq waits
// for its next event (and compound operands directly in `await` are refused).
run!(
    await_over_nested_defaulted_lambda_waits_for_next_event,
    clocked!(
        "ev <- select step { 2 => 20, 8 => 80, _ => never() }; \
         let t = select step { 5 => null, _ => never() }; \
         let s = { let f = |#d = ev, x: i64| { let g = |y: i64| d; g(0) }; f(0) }; \
         seq t { \
             let b = await(s); \
             (b, live(step)) \
         }"
    ),
    prints("[i64:80, i64:9]")
);

run!(
    await_over_nested_defaulted_lambda_compound_is_refused,
    clocked!(
        "ev <- select step { 4 => 40, 9 => 90, _ => never() }; \
         let t = select step { 2 => null, _ => never() }; \
         seq t { \
             let a = await(ev); \
             let b = await({ let f = |#d = ev, x: i64| { let g = |y: i64| d; g(0) }; f(0) }); \
             (a, b, live(step)) \
         }"
    ),
    refused("`await(v)` takes only a variable name")
);

// x-engine-seq-errors-01: `await(v)` takes only a bare variable name (parens allowed).
run!(
    await_compound_expr_is_refused,
    "{ let t = 1; let ev = 1; seq t { let r = await(ev + 1); r } }",
    refused("`await(v)` takes only a variable name")
);

run!(
    await_call_is_refused,
    "{ let t = 1; let ev = 1; seq t { let r = await(filter(ev, |n| n > 0)); r } }",
    refused("`await(v)` takes only a variable name")
);

run!(
    await_deref_is_refused,
    "{ let t = 1; let ev = 1; let r = &ev; seq t { let x = await(*r); x } }",
    refused("`await(v)` takes only a variable name")
);

run!(
    await_parenthesized_var_is_accepted,
    clocked!(
        "ev <- select step { 4 => 40, _ => never() }; \
         let t = select step { 2 => null, _ => never() }; \
         seq t { let r = await((ev)); (r, live(step)) }"
    ),
    prints("[i64:40, i64:5]")
);

// t-seq-11: `await` inside `out <- try { ... } with(e) { ... }` and `out <- await(ev)`.
run!(
    await_inside_connect_try_and_connect_await,
    clocked!(
        "ev <- select step { 4 => 40, 8 => 80, _ => never() }; \
         let t = select step { 2 => null, _ => never() }; \
         let mut out = 0; \
         seq t { \
             out <- try { let a = await(ev); a } with(_) { -1 }; \
             let first = out; \
             out <- await(ev); \
             (first, out) \
         }"
    ),
    prints("[i64:40, i64:80]")
);

// c-select-seq-06: untaken nested seq's `await` does not wipe outer `live(once(ev))`,
// and a quiet `Tag::MOVED` wake does not trick `await` into completing on a pre-run fire.
run!(
    await_nested_isolation_and_quiet_moved_wake,
    r#"{
    let mut step = 0;
    step <- select step { n if n < 18 => n + 1, _ => never() };
    let mut ev2 = never<i64>();
    let inner_go = never<i64>();
    ev2 <- select step { 1 => 10, _ => never() };
    let go2 = select step { 4 => 1, _ => never() };
    let s_nested = seq go2 {
        let a = live(once(ev2));
        let _ = select false {
            true => seq inner_go { await(ev2) },
            false => 0
        };
        a
    };
    let mut l_nested = [];
    l_nested <- s_nested ~ array::push(l_nested, s_nested);

    let mut outer = true;
    outer <- select step { 3 => false, 5 => true, _ => never() };
    let mut src = 0;
    src <- select step { 1 => 10, _ => never() };
    let mut h = never();
    let _ = select outer {
        true => {
            let inner = src + 1;
            h <- once(inner) ~ (|u: i64| inner);
            0
        },
        false => 0
    };
    let ev3 = h(0);
    let go3 = select step { 6 => 1, _ => never() };
    let s_moved = seq go3 { await(ev3) };
    let mut l_moved = [];
    l_moved <- s_moved ~ array::push(l_moved, s_moved);
    select step { 17 => (l_nested, l_moved), _ => never() }
}"#,
    prints("[[i64:10], []]")
);

// c-select-seq-04: `SeqMachine` preserves `Event::late` fires while earlier steps run.
run!(
    seq_machine_preserves_late_fires_across_steps,
    r#"{
    let mut step = 0;
    step <- select step { n if n < 25 => n + 1, _ => never() };
    let go = select step { 2 => 1, 10 => 2, _ => never() };
    let ready = select step { 4 => true, 16 => true, _ => false };
    let mut tick_above = never<i64>();
    tick_above <- select step { 5 => 100, 12 => 200, _ => never() };
    let y_above = tick_above + 1;
    let mut f_above = never();
    let mut f_below = never();
    let res_above = seq go {
        until live(ready);
        let v = live(once(f_above(0)));
        (go, v)
    };
    let res_below = seq go {
        until live(ready);
        let v = live(once(f_below(0)));
        (go, v)
    };
    let mut tick_below = never<i64>();
    tick_below <- select step { 5 => 100, 12 => 200, _ => never() };
    let y_below = tick_below + 1;
    f_above <- select step { 1 => |_| y_above, _ => never() };
    f_below <- select step { 1 => |_| y_below, _ => never() };
    let mut log_above = [];
    log_above <- res_above ~ array::push(log_above, res_above);
    let mut log_below = [];
    log_below <- res_below ~ array::push(log_below, res_below);
    select step { 24 => (log_above, log_below), _ => never() }
}"#,
    prints(
        "[[[i64:1, i64:101], [i64:2, i64:201]], [[i64:1, i64:101], [i64:2, i64:201]]]"
    )
);

// A collection in a function a step calls is new in every run, so its result
// fires as its source does, whether or not the callback reads an element.
run!(
    a_collection_in_a_steps_call_answers_in_every_run,
    r#"{
        let mut step = 0;
        step <- select step { n if n < 40 => n + 1, _ => never() };
        let go = select step { 3 => 1, 13 => 2, 23 => 3, _ => never() };
        let k = 6;
        let fold = |n: i64| {
            let y = array::fold([n, 1], 0, |a, _| a + k);
            seq n { let r = await(y); (r, live(step)) }
        };
        let map = |n: i64| {
            let y = array::map([n, 1], |_| k);
            seq n { let r = await(y); (r, live(step)) }
        };
        let list = |n: i64| {
            let y = list::fold([<n, 1>], 0, |a, _| a + k);
            seq n { let r = await(y); (r, live(step)) }
        };
        let a = seq go { fold(go) };
        let b = seq go { map(go) };
        let c = seq go { list(go) };
        let mut ra = []; ra <- a ~ array::push(ra, a);
        let mut rb = []; rb <- b ~ array::push(rb, b);
        let mut rc = []; rc <- c ~ array::push(rc, c);
        select step { 39 => (ra, rb, rc), _ => never() }
    }"#,
    prints(
        "[[[i64:12, i64:5], [i64:12, i64:15], [i64:12, i64:25]], \
         [[[i64:6, i64:6], i64:5], [[i64:6, i64:6], i64:15], [[i64:6, i64:6], i64:25]], \
         [[i64:12, i64:5], [i64:12, i64:15], [i64:12, i64:25]]]"
    )
);
