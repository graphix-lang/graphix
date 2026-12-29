//! `await(e)`: a seq step that waits for the next event of `e`
//! (`design/seq_blocks.md`). It completes on the first fire of `e` since
//! its run was started that no earlier step of the run read.

use super::dense_deltas::run_delta;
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

/// Three runs of each `step`, its answers logged with the step it answered at.
macro_rules! runs {
    ($defs:literal, [$($step:literal),+ $(,)?]) => {
        concat!(
            "{ let mut step = 0; step <- select step { n if n < 60 => n + 1, _ => never() }; ",
            "let go = select step { 3 => 1, 18 => 2, 33 => 3, _ => never() }; ",
            "let log = |r| { let mut l = []; l <- r ~ array::push(l, (r, step)); l }; ",
            $defs,
            "let all = [", $("log(seq go { let r = ", $step, "; \"[r]\" }),",)+ "];",
            "select step { 59 => all, _ => never() } }"
        )
    };
}

// A value a called function makes of constants alone is born with the call,
// in the run: `await` takes it, in every run, however it was made.
run!(
    await_takes_a_value_made_of_constants,
    runs!(
        r#"let lit = |n: i64| { let c = "a"; seq n { let r = await(c); r } };
           let two = |n: i64| lit(n);
           let dflt = |#h = "d", n: i64| seq n { let r = await(h); r };
           let dflt2 = |n: i64| dflt(n);
           let open = |h: string| "to [h]";
           let call = |n: i64| { let c = open("db0"); seq n { let r = await(c); r } };
           let list = |n: i64| { let c = [<1, 2>]; seq n { let r = await(c); r } };
           let empty = |n: i64| { let c: Array<i64> = []; seq n { let r = await(c); r } };
           let map = |n: i64| {
               let c = array::map([1, 2], |x| x * 2);
               seq n { let r = await(c); r }
           };
           let args = |n: i64| {
               let c = sys::args();
               let l = array::len(c) >= 0;
               seq n { let r = await(l); r }
           };
           let place = |n: i64| {
               let v = [5, 6];
               let p = &v[1];
               let c = *p;
               seq n { let r = await(c); r }
           };
           let rec sum = |i: i64| -> i64 select i { x if x <= 0 => 0, _ => i + sum(i - 1) };
           let deep = |n: i64| { let c = sum(3); seq n { let r = await(c); r } };
           let mut inc = |x: i64| x + 1;
           let dynamic = |n: i64| { let c = inc(1); seq n { let r = await(c); r } };
           let nested = |n: i64| seq n { let r = lit(n); r };"#,
        [
            "lit(go)",
            "two(go)",
            "dflt(go)",
            "dflt2(go)",
            "call(go)",
            "list(go)",
            "empty(go)",
            "map(go)",
            "args(go)",
            "place(go)",
            "deep(go)",
            "dynamic(go)",
            "nested(go)",
        ]
    ),
    prints(
        "[[[\"a\", i64:7], [\"a\", i64:22], [\"a\", i64:37]], \
         [[\"a\", i64:7], [\"a\", i64:22], [\"a\", i64:37]], \
         [[\"d\", i64:7], [\"d\", i64:22], [\"d\", i64:37]], \
         [[\"d\", i64:7], [\"d\", i64:22], [\"d\", i64:37]], \
         [[\"to db0\", i64:7], [\"to db0\", i64:22], [\"to db0\", i64:37]], \
         [[\"[<1, 2>]\", i64:7], [\"[<1, 2>]\", i64:22], [\"[<1, 2>]\", i64:37]], \
         [[\"[]\", i64:7], [\"[]\", i64:22], [\"[]\", i64:37]], \
         [[\"[2, 4]\", i64:7], [\"[2, 4]\", i64:22], [\"[2, 4]\", i64:37]], \
         [[\"true\", i64:7], [\"true\", i64:22], [\"true\", i64:37]], \
         [[\"6\", i64:7], [\"6\", i64:22], [\"6\", i64:37]], \
         [[\"6\", i64:7], [\"6\", i64:22], [\"6\", i64:37]], \
         [[\"2\", i64:8], [\"2\", i64:23], [\"2\", i64:38]], \
         [[\"a\", i64:9], [\"a\", i64:24], [\"a\", i64:39]]]"
    )
);

// A value made of a constant and an event is as old as the event: `await`
// waits past one made of the reply that stands, the run before's, and
// takes one made of this run's request. `kept` never fires: its slots read no
// element, and the length that decides it stands.
run!(
    a_constant_beside_an_event_is_as_old_as_the_event,
    runs!(
        r#"let mut req = 0; let mut wire = 0; wire <- req; let rep = wire * 10; let reps = [rep, 7];
           let str = |n: i64| {
               let y = "x[rep]"; seq n { req <- n; let r = await(y); r }
           };
           let deep = |n: i64| str(n);
           let array = |n: i64| {
               let y = [1, rep]; seq n { req <- n; let r = await(y); r }
           };
           let fold = |n: i64| {
               let y = array::fold([1, 2], 0, |a, x| a + x + rep);
               seq n { req <- n; let r = await(y); r }
           };
           let arm = |n: i64| {
               let y = select rep { 1000 => 1, m => m + 1 };
               seq n { req <- n; let r = await(y); r }
           };
           let kept = |n: i64| {
               let y = array::map(reps, |_| 1); seq n { req <- n; let r = await(y); r }
           };
           let taken = |n: i64| {
               let y = select rep { 1000 => 1, _ => 2 };
               seq n { req <- n; let r = await(y); r }
           };
           let place = |n: i64| {
               let p = &reps[0]; let y = *p + 1;
               seq n { req <- n; let r = await(y); r }
           };
           let arg = |n: i64, y: i64| seq n { req <- n; let r = await(y); r };
           let spent = |n: i64| seq n { let _ = rep; let r = arg(n, live(rep) + 1); r };
           let trigger = |n: i64| { let y = "n[n]"; seq n { let r = await(y); r } };"#,
        [
            "str(go)",
            "deep(go)",
            "array(go)",
            "fold(go)",
            "arm(go)",
            "kept(go)",
            "taken(go)",
            "place(go)",
            "arg(go, live(rep) + 1)",
            "spent(go)",
            "trigger(go)",
        ]
    ),
    prints(
        "[[[\"x10\", i64:9], [\"x20\", i64:24], [\"x30\", i64:39]], \
         [[\"x10\", i64:9], [\"x20\", i64:24], [\"x30\", i64:39]], \
         [[\"[1, 10]\", i64:9], [\"[1, 20]\", i64:24], [\"[1, 30]\", i64:39]], \
         [[\"23\", i64:9], [\"43\", i64:24], [\"63\", i64:39]], \
         [[\"11\", i64:9], [\"21\", i64:24], [\"31\", i64:39]], \
         [], \
         [[\"2\", i64:9], [\"2\", i64:24], [\"2\", i64:39]], \
         [[\"11\", i64:9], [\"21\", i64:24], [\"31\", i64:39]], \
         [[\"11\", i64:9], [\"21\", i64:24], [\"31\", i64:39]], \
         [[\"11\", i64:10], [\"21\", i64:25], [\"31\", i64:40]], \
         [[\"n1\", i64:7], [\"n2\", i64:22], [\"n3\", i64:37]]]"
    )
);

// A fresh block's start is a birth, as a step's call is.
run!(
    await_takes_a_constant_of_a_fresh_block,
    r#"{
        let mut step = 0;
        step <- select step { n if n < 60 => n + 1, _ => never() };
        let mut go = never();
        go <- select step { 3 => 1, 18 => 2, 33 => 3, _ => never() };
        let mut ev = 0;
        ev <- select step { 10 => 10, 25 => 25, 40 => 40, _ => never() };
        let open = |h: string| "to [h]";
        let a = fresh go { let c = open("db0"); seq { let r = await(c); (r, live(step)) } };
        let b = fresh go { let c = "ev [ev]"; seq { let r = await(c); (r, live(step)) } };
        let mut la = []; la <- a ~ array::push(la, a);
        let mut lb = []; lb <- b ~ array::push(lb, b);
        select step { 59 => (la, lb), _ => never() }
    }"#,
    prints(
        "[[[\"to db0\", i64:5], [\"to db0\", i64:20], [\"to db0\", i64:35]], \
         [[\"ev 10\", i64:11], [\"ev 25\", i64:26], [\"ev 40\", i64:41]]]"
    )
);

// In an arm a step enters, which nothing calls: a constant is this run's,
// a value that reads what stands is not.
run!(
    an_arm_in_a_step_awaits_its_constants,
    runs!(
        r#"let mut req = 0; let mut wire = 0; wire <- req; let rep = wire * 10;
           req <- select step { 10 => 1, 25 => 2, 40 => 3, _ => never() };"#,
        [
            r#"select go { _ => { let y = "k"; seq go { let r = await(y); r } } }"#,
            "select go { _ => { let y = array::map([1, 2], |x| x + 1); seq go { let r = await(y); r } } }",
            "select go { _ => { let y = live(rep) + 1; seq go { let r = await(y); r } } }",
            r#"select go { _ => { let y = ["[live(rep)]!"]; seq go { let r = await(y); r } } }"#,
        ]
    ),
    prints(
        "[[[\"k\", i64:7], [\"k\", i64:22], [\"k\", i64:37]], \
         [[\"[2, 3]\", i64:7], [\"[2, 3]\", i64:22], [\"[2, 3]\", i64:37]], \
         [[\"11\", i64:14], [\"21\", i64:29], [\"31\", i64:44]], \
         [[\"[\\\"10!\\\"]\", i64:14], [\"[\\\"20!\\\"]\", i64:29], \
         [\"[\\\"30!\\\"]\", i64:44]]]"
    )
);

// What a builtin gives in the cycle an input fires in answers that input: it
// is as old as the input, a reply that stands or this run's.
run!(
    an_answer_is_as_old_as_the_input_it_answers,
    runs!(
        r#"let mut req = 0; let mut wire = 0; wire <- req; let rep = wire * 10; let text = "[rep]";
           let now = |n: i64| {
               let t = sys::time::now(rep); seq n { req <- n; await(t); rep }
           };
           let rand = |n: i64| {
               let t = rand::rand(#start: 0., #end: 1., #clock: rep);
               seq n { req <- n; await(t); rep }
           };
           let pick = |n: i64| {
               let t = rand::pick([rep]); seq n { req <- n; let r = await(t); r }
           };
           let shuffle = |n: i64| {
               let t = rand::shuffle([rep]); seq n { req <- n; let r = await(t); r }
           };
           let group = |n: i64| {
               let t = array::group(rep, |n, _| n == 1);
               seq n { req <- n; let r = await(t); r }
           };
           let read = |n: i64| {
               let t: i64 = json::read(text)$; seq n { req <- n; let r = await(t); r }
           };"#,
        ["now(go)", "rand(go)", "pick(go)", "shuffle(go)", "group(go)", "read(go)"]
    ),
    prints(
        "[[[\"10\", i64:9], [\"20\", i64:24], [\"30\", i64:39]], \
         [[\"10\", i64:9], [\"20\", i64:24], [\"30\", i64:39]], \
         [[\"10\", i64:9], [\"20\", i64:24], [\"30\", i64:39]], \
         [[\"[10]\", i64:9], [\"[20]\", i64:24], [\"[30]\", i64:39]], \
         [[\"[10]\", i64:9], [\"[20]\", i64:24], [\"[30]\", i64:39]], \
         [[\"10\", i64:9], [\"20\", i64:24], [\"30\", i64:39]]]"
    )
);

// So it is where the builtin acts on the world, and where it answers with an
// error.
run!(
    an_error_is_as_old_as_the_input_it_answers,
    runs!(
        r#"let mut req = 0; let mut wire = 0; wire <- req; let rep = wire * 10; let text = "[rep]";
           let call_id = |n: i64| {
               let t = sys::net::call_id(rep); seq n { req <- n; await(t); rep }
           };
           let subscribe = |n: i64| {
               let t: Result<i64, [`InvalidCast(string), `SubscribeError(string)]> =
                   sys::net::subscribe(text);
               seq n { req <- n; await(t); rep }
           };
           let write = |n: i64| {
               let t = sys::net::write(text, 1); seq n { req <- n; await(t); rep }
           };
           let publish = |n: i64| {
               let t = sys::net::publish(text, 1); seq n { req <- n; await(t); rep }
           };
           let list = |n: i64| {
               let t = sys::net::list(text); seq n { req <- n; await(t); rep }
           };
           let timer = |n: i64| {
               let t = sys::time::timer(duration:1.s, rep - 100);
               seq n { req <- n; await(t); rep }
           };
           let watcher = |n: i64| {
               let t = sys::fs::watch::create(rep); seq n { req <- n; await(t); rep }
           };"#,
        [
            "call_id(go)",
            "subscribe(go)",
            "write(go)",
            "publish(go)",
            "list(go)",
            "timer(go)",
            "watcher(go)",
        ]
    ),
    prints(
        "[[[\"10\", i64:9], [\"20\", i64:24], [\"30\", i64:39]], \
         [[\"10\", i64:9], [\"20\", i64:24], [\"30\", i64:39]], \
         [[\"10\", i64:9], [\"20\", i64:24], [\"30\", i64:39]], \
         [[\"10\", i64:9], [\"20\", i64:24], [\"30\", i64:39]], \
         [[\"10\", i64:10], [\"20\", i64:25], [\"30\", i64:40]], \
         [[\"10\", i64:9], [\"20\", i64:24], [\"30\", i64:39]], \
         [[\"10\", i64:9], [\"20\", i64:24], [\"30\", i64:39]]]"
    )
);

// An answer made of constants alone is new where it is born, as they are, and
// an argument with no value (`list`'s trigger by default) does not age it.
run!(
    an_answer_to_a_constant_is_this_runs,
    runs!(
        r#"let pick = |n: i64| { let t = rand::pick([7]); seq n { let r = await(t); r } };
           let group = |n: i64| {
               let t = array::group(7, |n, _| n == 1); seq n { let r = await(t); r }
           };
           let read = |n: i64| {
               let t: i64 = json::read("7")$; seq n { let r = await(t); r }
           };
           let list = |n: i64| { let t = sys::net::list("7"); seq n { await(t); n } };
           let write = |n: i64| {
               let t = sys::net::write("7", never()); seq n { await(t); n }
           };"#,
        ["pick(go)", "group(go)", "read(go)", "list(go)", "write(go)"]
    ),
    prints(
        "[[[\"7\", i64:7], [\"7\", i64:22], [\"7\", i64:37]], \
         [[\"[7]\", i64:7], [\"[7]\", i64:22], [\"[7]\", i64:37]], \
         [[\"7\", i64:7], [\"7\", i64:22], [\"7\", i64:37]], \
         [[\"1\", i64:8], [\"2\", i64:23], [\"3\", i64:38]], \
         [[\"1\", i64:7], [\"2\", i64:22], [\"3\", i64:37]]]"
    )
);

// What lands in a later cycle than what it was made of is an event of its
// own: a write, and what a builtin gives an element or a tick at a time. An
// `await` of one takes a copy of the reply that stood.
run!(
    what_lands_in_a_later_cycle_is_a_new_event,
    runs!(
        r#"let mut req = 0; let mut wire = 0; wire <- req; let rep = wire * 10; let xs = [5, 6];
           let read = |n: i64| {
               let t = rep; seq n { req <- n; let r = await(t); r }
           };
           let write = |n: i64| {
               let mut t = never(); t <- rep; seq n { req <- n; let r = await(t); r }
           };
           let iter = |n: i64| {
               let t = array::iter([rep]); seq n { req <- n; let r = await(t); r }
           };
           let queue = |n: i64| {
               let t = queue(#clock: rep, rep); seq n { req <- n; let r = await(t); r }
           };
           let range = |n: i64| {
               let t = range(rep, rep + 1); seq n { req <- n; let r = await(t); r }
           };
           let level = |n: i64| {
               let t = array::iter(xs); seq n { let r = await(t); r }
           };"#,
        ["read(go)", "write(go)", "iter(go)", "queue(go)", "range(go)", "level(go)"]
    ),
    prints(
        "[[[\"10\", i64:9], [\"20\", i64:24], [\"30\", i64:39]], \
         [[\"0\", i64:8], [\"10\", i64:23], [\"20\", i64:38]], \
         [[\"0\", i64:8], [\"10\", i64:23], [\"20\", i64:38]], \
         [[\"0\", i64:8], [\"10\", i64:23], [\"20\", i64:38]], \
         [[\"0\", i64:8], [\"10\", i64:23], [\"20\", i64:38]], \
         [[\"5\", i64:7], [\"5\", i64:22], [\"5\", i64:37]]]"
    )
);

/// Runs `seq` over the body `let a = <step>; let b = await(ev); (a, b)` with
/// one event in each of `cycles`, and says whose it was, a letter a cycle:
/// `r`, the step read it and the `await` took the next one; `a`, the step
/// read what stood before it and the `await` took it. Runs start as `t`
/// fires in cycle 5, and as `again` fires in 5 and in 20.
async fn whose_event(
    mode: Mode,
    cycles: std::ops::Range<i64>,
    step: &str,
    seq: fn(&str) -> String,
) -> Result<String> {
    let mut code = String::from(
        "{ let mut step = 0; step <- select step { n if n < 60 => n + 1, _ => never() };
         let t = select step { 5 => 1, _ => never() };
         let again = select step { 5 | 20 => 1, _ => never() };
         let shown = select step { 10 | 11 | 12 => false, _ => true };
         let stop = select step { 11 => 1, _ => never() };
         let tick = select step { 6 | 10 => 1, _ => never() };
         let slow = |x, n| seq (x, n) { let a: i64 = x; until live(step) >= n; a };
         let slowq = |x, n| seqq (x, n) { let a: i64 = x; until live(step) >= n; a };",
    );
    let body = seq(&format!("let a = {step}; let b = await(ev); (a, b)"));
    for c in cycles.clone() {
        code.push_str(&format!(
            "{{ let mut ev = 1; ev <- select step {{ {} => {c}, 49 => 50, _ => never() }};
             let r = &ev;
             let called = |n| seq n {{ let q = slow(ev, n); q }};
             let captures = |n| {{ let q = slow(0, n); q + ev }};
             let held = &called;
             let v = {body};
             println(\"{c} [v]\") }};",
            c - 1,
        ));
    }
    code.push_str("select step { 60 => 0, _ => never() } }");
    let (_, out) = run_delta(&code, mode).await?;
    let whose = |c| {
        let line = out.lines().find(|l| l.starts_with(&format!("{c} ")));
        match line {
            Some(l) if l == format!("{c} ({c}, 50)") => 'r',
            Some(l) if l == format!("{c} (1, {c})") => 'a',
            l => {
                panic!("{step}: the event of cycle {c} was nobody's or twice read: {l:?}")
            }
        }
    };
    Ok(cycles.map(whose).collect())
}

/// `r` for the events up to cycle `last` of `cycles`, then `a`.
fn read_until(cycles: std::ops::Range<i64>, last: i64) -> String {
    cycles.map(|c| if c <= last { 'r' } else { 'a' }).collect()
}

/// Steps that name `ev` in plain text and take until cycle {n}, each with
/// how many cycles after its run starts it reads it.
const PLAIN: [(&str, i64); 17] = [
    ("slow(ev, {n})", 1),
    ("slowq(ev, {n})", 1),
    ("slow(*r, {n})", 1),
    ("ev + slow(0, {n})", 1),
    ("(|x| slow(x, {n}))(ev)", 1),
    ("array::map([ev], |x| slow(x, {n}))[0]$", 1),
    ("select ev { x => slow(x, {n}) }", 1),
    ("select live(step) { 0 => ev, _ => slow(ev, {n}) }", 1),
    ("try { let q = slow(ev, {n}); q } with(e) { 0 }", 1),
    ("{ let q = slow(ev, {n}); q }", 1),
    ("called({n})", 2),
    ("(*held)({n})", 2),
    ("array::map([1, 2], |_| called({n}))[0]$", 2),
    ("array::fold([1, 2], 0, |_, _| called({n}))", 2),
    ("seq { let q = slow(ev, {n}); q }", 2),
    ("seq { let e = ev; let q = slow(0, {n}); e + q }", 2),
    ("seq { let q = seq { let p = slow(ev, {n}); p }; q }", 3),
];

// A step reads what it names in plain text once, as it starts: an event
// after that is the `await`'s, in whatever cycle it comes, and the one the
// step read is not.
async fn an_event_after_a_step_read_its_name_is_the_awaits(mode: Mode) -> Result<()> {
    for (step, reads) in PLAIN {
        let step = step.replace("{n}", "14");
        let got = whose_event(mode, 2..20, &step, |b| format!("seq t {{ {b} }}")).await?;
        assert_eq!(got, read_until(2..20, 5 + reads), "{step}");
    }
    Ok(())
}

// So in a run after one that was stopped as its step waited.
async fn an_event_is_the_awaits_in_the_run_after_a_stopped_one(mode: Mode) -> Result<()> {
    let stopped: [fn(&str) -> String; 2] = [
        |b| format!("select shown {{ true => seq again {{ {b} }}, false => never() }}"),
        |b| format!("seq again; abort(stop) {{ {b} }}"),
    ];
    for (step, reads) in &PLAIN[9..] {
        let step = step.replace("{n}", "30");
        for seq in stopped {
            let got = whose_event(mode, 15..36, &step, seq).await?;
            assert_eq!(got, read_until(15..36, 20 + reads), "{step}");
        }
    }
    Ok(())
}

// A seq inside the step may run more than once in it. Each run reads what
// stands as its step starts, an event from between two runs too.
async fn an_event_a_seq_run_again_in_a_step_read_is_not_the_awaits(
    mode: Mode,
) -> Result<()> {
    for step in [
        "{ let z = seq tick { ev }; let w = slow(0, 14); live(z) + w }",
        "{ let z = seq tick { let k = slow(ev, 0); k }; let w = slow(0, 14); live(z) + w }",
    ] {
        let got = whose_event(mode, 2..20, step, |b| format!("seq t {{ {b} }}")).await?;
        assert_eq!(got, read_until(2..20, 11), "{step}");
    }
    Ok(())
}

// A `with` step that has not run has read nothing.
async fn an_event_an_untaken_with_names_is_the_awaits(mode: Mode) -> Result<()> {
    for step in [
        "seq { let q = try { let z = slow(0, 14); z + 1 } with(e) { ev }; q }",
        "seq { let q = try { until live(step) >= 14; 1 } with(e) { ev }; q }",
    ] {
        let got = whose_event(mode, 7..20, step, |b| format!("seq t {{ {b} }}")).await?;
        assert_eq!(got, read_until(7..20, 6), "{step}");
    }
    Ok(())
}

// What a step reads live, or a function it calls reads, it reads as long as
// it runs: the `await` waits for the event after.
async fn an_event_a_step_reads_live_is_not_the_awaits(mode: Mode) -> Result<()> {
    for (step, last) in [
        ("{ let q = slow(0, 14); live(ev) + q }", 15),
        ("captures(14)", 15),
        ("seq { let q = slow(0, 14); ev + q }", 15),
        ("seq { until live(step) >= 14 && live(ev) > 0; ev }", 14),
    ] {
        let got = whose_event(mode, 2..20, step, |b| format!("seq t {{ {b} }}")).await?;
        assert_eq!(got, read_until(2..20, last), "{step}");
    }
    Ok(())
}

// The fire is owed to whatever reads the stream live in a later step.
async fn an_event_after_a_step_read_its_name_reaches_live(mode: Mode) -> Result<()> {
    let code =
        "{ let mut step = 0; step <- select step { n if n < 40 => n + 1, _ => never() };
        let mut ev = 1; ev <- select step { 6 => 7, 29 => 30, _ => never() };
        let t = select step { 3 => 1, _ => never() };
        let slow = |x| seq x { until live(step) >= 12; x };
        let v = seq t { let a = slow(ev); let n = live(count(ev)); (a, n, live(step)) };
        println(\"[v]\"); select step { 40 => 0, _ => never() } }";
    let (_, out) = run_delta(code, mode).await?;
    assert_eq!(out.trim(), "(1, 1, 13)");
    Ok(())
}

modes!(
    an_event_after_a_step_read_its_name_is_the_awaits,
    an_event_is_the_awaits_in_the_run_after_a_stopped_one,
    an_event_a_seq_run_again_in_a_step_read_is_not_the_awaits,
    an_event_an_untaken_with_names_is_the_awaits,
    an_event_a_step_reads_live_is_not_the_awaits,
    an_event_after_a_step_read_its_name_reaches_live,
);

// rev1228g-23: `Select::refs` under `external_refs()` reports only the active
// arm and consulted guards, and `CatchUp::read_after` / `last_read` tracks real
// consumption including same-cycle reads without hanging Run 2 or re-delivering
// Run 1's event.
run!(
    rev1228g_23_select_untaken_arm_and_same_cycle_read,
    r#"{
    let mut step = 0;
    step <- select step { n if n < 40 => n + 1, _ => never() };
    let go1 = select step { 2 => 0, _ => never() };
    let mut x1 = never<i64>(); x1 <- select step { 10 => 10, _ => never() };
    let mut ev1 = never<i64>(); ev1 <- select step { 6 => 42, _ => never() };
    let mut ok1 = true;
    let pure_arm = seq go1 {
        let a = select go1 { 0 => live(x1), _ => live(ev1) };
        let b = await(ev1);
        (a, b)
    };
    let once_arm = seq go1 {
        let a = select go1 { 0 => live(once(x1)), _ => live(once(ev1)) };
        let b = await(ev1);
        (a, b)
    };
    let guarded_arm = seq go1 {
        let a = select go1 { 0 if live(ok1) => live(x1), _ => live(ev1) };
        let b = await(ev1);
        (a, b)
    };

    let go2 = select step { 2 => 1, 16 => 2, _ => never() };
    let mut x2 = never<i64>(); x2 <- select step { 8 => 10, _ => never() };
    let mut y2 = never<i64>(); y2 <- select step { 12 => 20, _ => never() };
    let mut ev2 = never<i64>(); ev2 <- select step { 5 => 100, 10 => 200, _ => never() };
    let untaken_step1 = seq go2 {
        let a = select go2 { 1 => live(once(x2)), _ => live(once(ev2)) };
        let b = select go2 { 1 => live(once(y2)), 2 => 0, _ => live(once(ev2)) };
        (a, b)
    };
    let mut log2 = [];
    log2 <- untaken_step1 ~ array::push(log2, (untaken_step1, step));

    let go3 = select step { 2 => 1, 14 => 2, _ => never() };
    let mut x3 = never<i64>(); x3 <- select step { 8 => 10, _ => never() };
    let mut ev3 = never<i64>(); ev3 <- select step { 8 => 100, 22 => 200, _ => never() };
    let same_cycle = seq go3 {
        let a = select go3 { 1 => live(once(x3)), _ => live(once(ev3)) };
        let b = select go3 { 1 => live(once(ev3)), _ => 0 };
        (a, b)
    };
    let mut log3 = [];
    log3 <- same_cycle ~ array::push(log3, (same_cycle, step));

    let mut k_sw = 0;
    k_sw <- select step { 8 => 1, _ => never() };
    let mut x_sw = never<i64>();
    x_sw <- select step { 15 => 10, _ => never() };
    let mut ev_sw = never<i64>();
    ev_sw <- select step { 5 => 100, 20 => 200, _ => never() };
    let switch_arm = seq go1 {
        let a = select live(k_sw) { 0 => live(x_sw), _ => live(ev_sw) };
        let b = await(ev_sw);
        (a, b)
    };
    let mut k_one = never<i64>();
    k_one <- select step { 8 => 1, _ => never() };
    let one_arm_wake = seq go1 {
        let a = select live(k_one) { _ => live(ev_sw) };
        let b = await(ev_sw);
        (a, b)
    };

    let f_pure = |k: i64| select k { 0 => x1, _ => ev1 };
    let lambda_select = seq go1 {
        let a = f_pure(go1);
        let b = await(ev1);
        (a, b)
    };
    let mut log_lam = [];
    log_lam <- lambda_select ~ array::push(log_lam, lambda_select);

    let k_bot: [i64, null] = null;
    let mut done_bot = never<i64>();
    done_bot <- select step { 12 => 7, _ => never() };
    let one_arm_bottom = seq go1 {
        let a = any(
            live(select k_bot$ { n => n + ev1 * 2 + 3 + 4 + 5 }),
            live(done_bot)
        );
        let b = await(ev1);
        (a, b)
    };

    select step {
        39 => (
            pure_arm,
            once_arm,
            guarded_arm,
            log2,
            log3,
            switch_arm,
            one_arm_wake,
            log_lam,
            one_arm_bottom
        ),
        _ => never()
    }
}"#,
    prints(
        "[[i64:10, i64:42], [i64:10, i64:42], [i64:10, i64:42], \
         [[[i64:10, i64:20], i64:14], [[i64:200, i64:0], i64:18]], \
         [[[i64:10, i64:100], i64:10], [[i64:200, i64:0], i64:24]], \
         [i64:100, i64:200], [i64:100, i64:200], [], [i64:7, i64:42]]"
    )
);

// rev1228g-24: `SeqMachine::refs` under `external_refs()` reports only the
// active step (not unreached future steps via `onward`), and `update_serial`
// updates `told` + `learned` on abort (`target == Some(None)`).
run!(
    rev1228g_24_nested_seq_unreached_step_and_abort,
    r#"{
    let mut step = 0;
    step <- select step { n if n < 40 => n + 1, _ => never() };
    let go = select step { 2 => 1, _ => never() };
    let mut fail: Result<i64, `Boom> = never();
    fail <- select step { 10 => error(`Boom), _ => never() };
    let mut ok_earlier: Result<i64, `Boom> = never();
    ok_earlier <- select step { 10 => 10, _ => never() };
    let mut ok_same: Result<i64, `Boom> = never();
    ok_same <- select step { 6 => 10, _ => never() };
    let mut ev = never<i64>();
    ev <- select step { 6 => 42, 20 => 99, _ => never() };

    let inline_err = seq go {
        let a = try { let x = live(fail)?; let y = live(ev) + 0; x + y } with(e) { 0 };
        let b = await(ev);
        (a, b)
    };
    let nested_err = seq go {
        let a = seq {
            try { let x = live(fail)?; let y = live(ev) + 0; x + y } with(e) { 0 }
        };
        let b = await(ev);
        (a, b)
    };
    let nested_ok_earlier = seq go {
        let a = seq {
            try { let x = live(ok_earlier)?; let y = live(ev) + 0; x + y } with(e) { 0 }
        };
        let b = await(ev);
        (a, b)
    };
    let nested_ok_same = seq go {
        let a = seq {
            try { let x = live(ok_same)?; let y = live(ev) + 0; x + y } with(e) { 0 }
        };
        let b = await(ev);
        (a, b)
    };

    let go_abort = select step { 2 => 1, _ => never() };
    let cancel = select step { 7 => 1, _ => never() };
    let mut ev_abort = never<i64>();
    ev_abort <- select step { 8 => 42, _ => never() };
    let mut done_abort = never<i64>();
    done_abort <- select step { 10 => 7, _ => never() };
    let nested_abort = seq go_abort {
        let a = any(
            seq go_abort; abort(cancel) { let x = live(ev_abort) + 0; x },
            live(done_abort)
        );
        let b = await(ev_abort);
        (a, b)
    };

    let mut a_refire = never<i64>();
    a_refire <- select step { 6 => 10, 10 => 77, _ => never() };
    let mut b_refire = never<i64>();
    b_refire <- select step { 14 => 5, _ => never() };
    let nested_same_cycle_refire = seq go {
        let a = seq { let x = live(a_refire) + 0; let y = live(b_refire) + 0; x + y };
        let b = await(a_refire);
        (a, b)
    };

    let go_sel = select step { 2 => 0, _ => never() };
    let mut x_sel = never<i64>();
    x_sel <- select step { 8 => 1, _ => never() };
    let mut y_sel = never<i64>();
    y_sel <- select step { 14 => 10, _ => never() };
    let mut ev_sel = never<i64>();
    ev_sel <- select step { 5 => 42, 20 => 99, _ => never() };
    let nested_step1_untaken = seq go_sel {
        let a = seq {
            let _ = live(x_sel) + 0;
            select go_sel { 0 => live(y_sel), _ => live(ev_sel) }
        };
        let b = await(ev_sel);
        (a, b)
    };
    let nested_step1_taken = seq go {
        let a = seq {
            let _ = live(x_sel) + 0;
            select go { 0 => live(y_sel), _ => live(ev_sel) }
        };
        let b = await(ev_sel);
        (a, b)
    };

    select step {
        39 => (
            inline_err,
            nested_err,
            nested_ok_earlier,
            nested_ok_same,
            nested_abort,
            nested_same_cycle_refire,
            nested_step1_untaken,
            nested_step1_taken
        ),
        _ => never()
    }
}"#,
    prints(
        "[[i64:0, i64:42], [i64:0, i64:42], [i64:52, i64:99], [i64:52, i64:99], \
         [i64:7, i64:42], [i64:15, i64:77], [i64:10, i64:42], [i64:42, i64:99]]"
    )
);

// rev1228g-46: label argument tags (`#strict`, `#poll_interval`,
// `#poll_batch_size`) propagate into synchronous outputs so pre-run standing
// labels are `Tag::CAUGHT_UP` rather than `Tag::BORN`, while literal/default
// labels remain `Tag::BORN`.
run!(
    rev1228g_46_reader_label_tags_propagate,
    runs!(
        r#"let mut standing_bool = false;
           let mut standing_pi: [duration, null] = duration:1.s;
           let mut standing_bs: [i64, null] = 100;
           let json_strict_standing = |n: i64| {
               let t: {a: i64} = json::read(#strict: standing_bool, "{\"a\": 1, \"extra\": 2}")$;
               seq n { let r = await(t); r.a }
           };
           let json_const = |n: i64| {
               let t: {a: i64} = json::read(#strict: false, "{\"a\": 1, \"extra\": 2}")$;
               seq n { let r = await(t); r.a }
           };
           let watch_pi_standing = |n: i64| {
               let t = sys::fs::watch::create(#poll_interval: standing_pi, 1);
               seq n { await(t); n }
           };
           let watch_bs_standing = |n: i64| {
               let t = sys::fs::watch::create(#poll_batch_size: standing_bs, 1);
               seq n { await(t); n }
           };
           let watch_const = |n: i64| {
               let t = sys::fs::watch::create(#poll_interval: duration:1.s, #poll_batch_size: 100, 1);
               seq n { await(t); n }
           };
           let sub_strict_standing = |n: i64| {
               let t: Result<i64, [`InvalidCast(string), `SubscribeError(string)]> =
                   sys::net::subscribe(#strict: standing_bool, "not_absolute");
               seq n { await(t); n }
           };
           let sub_const = |n: i64| {
               let t: Result<i64, [`InvalidCast(string), `SubscribeError(string)]> =
                   sys::net::subscribe(#strict: false, "not_absolute");
               seq n { await(t); n }
           };"#,
        [
            "json_strict_standing(go)",
            "json_const(go)",
            "watch_pi_standing(go)",
            "watch_bs_standing(go)",
            "watch_const(go)",
            "sub_strict_standing(go)",
            "sub_const(go)",
        ]
    ),
    prints(
        "[[], \
         [[\"1\", i64:7], [\"1\", i64:22], [\"1\", i64:37]], \
         [], [], \
         [[\"1\", i64:7], [\"2\", i64:22], [\"3\", i64:37]], \
         [], \
         [[\"1\", i64:7], [\"2\", i64:22], [\"3\", i64:37]]]"
    )
);

// rev1229-20: A nested `seq` starting a run drops pending fires already read
// by an enclosing tracker (including through a helper and under `seqq`).
run!(
    rev1229_20_nested_seq_drops_outer_read_events,
    r#"{
    let mut step = 0;
    step <- select step { n if n < 90 => n + 1, _ => never() };
    let go = select step { 5 => 1, 30 => 2, _ => never() };
    let mut x = never<i64>(); x <- select step { 15 => 7, _ => never() };
    let mut ev = never<i64>(); ev <- select step { 10 => 100, 45 => 200, _ => never() };
    let helper = |g: i64| seq { let q = select g { 1 => live(once(x)), _ => live(once(ev)) }; q };
    let nested = seq go {
        let a = select go { 2 => live(once(ev)), _ => 0 };
        let b = seq { let q = select go { 1 => live(once(x)), _ => live(once(ev)) }; q };
        (a, b)
    };
    let called = seq go {
        let a = select go { 2 => live(once(ev)), _ => 0 };
        let b = helper(go);
        (a, b)
    };
    let mut delay = 0;
    let called_delayed = seq go {
        let a = select go { 2 => live(once(ev)), _ => 0 };
        delay <- delay + 1;
        let _ = delay;
        let b = helper(go);
        (a, b)
    };
    let queued = seqq go {
        let a = select go { 2 => live(once(ev)), _ => 0 };
        let b = seq { let q = select go { 1 => live(once(x)), _ => live(once(ev)) }; q };
        (a, b)
    };
    let inline = seq go {
        let a = select go { 2 => live(once(ev)), _ => 0 };
        let b = select go { 1 => live(once(x)), _ => live(once(ev)) };
        (a, b)
    };

    let go_p = select step { 5 => 1, 50 => 2, _ => never() };
    let mut ev_p = never<i64>();
    ev_p <- select step { 10 => 100, 20 => 200, 70 => 300, 85 => 400, _ => never() };
    let mut d_p = never<i64>();
    d_p <- select step { 30 => 1, 60 => 2, 75 => 3, _ => never() };
    let helper_p = |_: i64| seq { let p = live(once(ev_p)); let q = await(d_p); (p, q) };
    let plain_nested = seq go_p {
        let a = seq { let p = live(once(ev_p)); let q = await(d_p); (p, q) };
        let b = await(ev_p);
        (a, b)
    };
    let plain_called = seq go_p {
        let a = helper_p(0);
        let b = await(ev_p);
        (a, b)
    };
    let plain_inline = seq go_p {
        let p = live(once(ev_p)); let q = await(d_p);
        let b = await(ev_p);
        ((p, q), b)
    };

    let mut ln = []; ln <- nested ~ array::push(ln, nested);
    let mut lc = []; lc <- called ~ array::push(lc, called);
    let mut lcd = []; lcd <- called_delayed ~ array::push(lcd, called_delayed);
    let mut lq = []; lq <- queued ~ array::push(lq, queued);
    let mut li = []; li <- inline ~ array::push(li, inline);
    let mut lpn = []; lpn <- plain_nested ~ array::push(lpn, plain_nested);
    let mut lpc = []; lpc <- plain_called ~ array::push(lpc, plain_called);
    let mut lpi = []; lpi <- plain_inline ~ array::push(lpi, plain_inline);
    select step { 89 => (ln, lc, lcd, lq, li, lpn, lpc, lpi), _ => never() }
}"#,
    prints(
        "[[[i64:0, i64:7], [i64:100, i64:200]], \
         [[i64:0, i64:7], [i64:100, i64:200]], \
         [[i64:0, i64:7], [i64:100, i64:200]], \
         [[i64:0, i64:7], [i64:100, i64:200]], \
         [[i64:0, i64:7], [i64:100, i64:200]], \
         [[[i64:100, i64:1], i64:200], [[i64:300, i64:2], i64:400]], \
         [[[i64:100, i64:1], i64:200], [[i64:300, i64:2], i64:400]], \
         [[[i64:100, i64:1], i64:200], [[i64:300, i64:2], i64:400]]]"
    )
);

// rev1229-21: `SeqMachine` tracks its own `asleep` flag so on entry (`at == None`)
// it does not report all steps' untaken arms, and abort-by-raise releases active reads.
run!(
    rev1229_21_nested_seq_asleep_and_abort_by_raise,
    r#"{
    let mut step = 0;
    step <- select step { n if n < 60 => n + 1, _ => never() };

    let go1 = select step { 10 => 1, 30 => 2, _ => never() };
    let mut ev1 = never<i64>(); ev1 <- select step { 5 => 100, _ => never() };
    let k1 = 1;
    let nested_untaken = seq go1 {
        let a = select go1 { 2 => live(once(ev1)), _ => 0 };
        let b = seq { let q = select live(k1) { 0 => live(ev1) + 0, _ => 7 }; q };
        (a, b)
    };
    let mut l1 = []; l1 <- nested_untaken ~ array::push(l1, nested_untaken);

    let go2 = select step { 10 => 1, _ => never() };
    let mut ev2 = never<i64>(); ev2 <- select step { 20 => 100, _ => never() };
    let mut d2 = never<i64>(); d2 <- select step { 30 => 1, _ => never() };
    let nested_first = seq go2 {
        let w = await(d2);
        let a = seq { let q = select go2 { 1 => 7, _ => live(once(ev2)) }; q };
        let b = await(ev2);
        (a, b)
    };
    let mut l2 = []; l2 <- nested_first ~ array::push(l2, nested_first);

    // A 1-step nested seq still reports its active step once entered, so an
    // event it reads is spent for a following await.
    let go3 = select step { 5 => 1, _ => never() };
    let mut ev3 = never<i64>(); ev3 <- select step { 12 => 100, 25 => 200, _ => never() };
    let one_step_reads = seq go3 {
        let a = seq { let q = live(once(ev3)); q };
        let b = await(ev3);
        (a, b)
    };

    // Abort-by-raise half of rev1228g-24: a nested seq ended by `?` (with no
    // inner `try`) tells the enclosing seq it no longer reads `ev4`.
    let go4 = select step { 2 => 1, _ => never() };
    let mut fail4: Result<i64, `Boom> = never();
    fail4 <- select step { 7 => error(`Boom), _ => never() };
    let mut ev4 = never<i64>();
    ev4 <- select step { 12 => 42, 30 => 99, _ => never() };
    let mut done4 = never<i64>();
    done4 <- select step { 18 => 7, _ => never() };
    let mut caught4 = 0;
    let run_raise = |_: i64| {
        catch(e) caught4 <- e ~ caught4 + 1;
        any(seq { let _ = live(ev4) + live(fail4)?; 0 }, done4)
    };
    let nested_raise = seq go4 {
        let a = run_raise(go4);
        let b = await(ev4);
        (a, b)
    };

    select step { 59 => (l1, l2, one_step_reads, nested_raise, caught4), _ => never() }
}"#,
    prints(
        "[[[i64:0, i64:7], [i64:100, i64:7]], [[i64:7, i64:100]], [i64:100, i64:200], [i64:7, i64:42], i64:1]"
    )
);

// rev1229-22: One event completes only one await even when the second await
// lives in a nested seq or a helper function.
run!(
    rev1229_22_nested_and_called_await_take_two_events,
    r#"{
    let mut step = 0;
    step <- select step { n if n < 80 => n + 1, _ => never() };
    let go = select step { 5 => 1, 45 => 2, _ => never() };
    let mut ev = never<i64>();
    ev <- select step { 10 => 100, 30 => 200, 55 => 300, 56 => 400, _ => never() };
    let next = |_: i64| seq { let c = await(ev); c };
    let nested = seq go { let a = await(ev); let b = seq { let c = await(ev); c }; (a, b) };
    let called = seq go { let a = await(ev); let b = next(0); (a, b) };
    let inline = seq go { let a = await(ev); let b = await(ev); (a, b) };
    let mut ln = []; ln <- nested ~ array::push(ln, nested);
    let mut lc = []; lc <- called ~ array::push(lc, called);
    let mut li = []; li <- inline ~ array::push(li, inline);
    select step { 79 => (ln, lc, li), _ => never() }
}"#,
    prints(
        "[[[i64:100, i64:200], [i64:300, i64:400]], \
         [[i64:100, i64:200], [i64:300, i64:400]], \
         [[i64:100, i64:200], [i64:300, i64:400]]]"
    )
);

// rev1229-24: Naming `ev` in an untaken arm beside a read through `*rf` gives
// the same result as `*rf` alone and as reading `ev` directly, and an untaken
// arm does not wipe a pending fire needed by `*rf` in a later step.
run!(
    rev1229_24_reference_beside_untaken_arm,
    r#"{
    let mut step = 0;
    step <- select step { n if n < 60 => n + 1, _ => never() };
    let go = select step { 10 => 1, 30 => 2, _ => never() };
    let mut ev = never<i64>();
    ev <- select step { 5 => 100, 40 => 200, 50 => 300, _ => never() };
    let rf = &ev;
    let plain = seq go {
        let a = select go { 2 => live(once(ev)), _ => 0 };
        let b = live(once(*rf));
        (a, b)
    };
    let named = seq go {
        let a = select go { 2 => live(once(ev)), _ => 0 };
        let b = select go { 9 => live(once(ev)), _ => live(once(*rf)) };
        (a, b)
    };
    let direct = seq go {
        let a = select go { 2 => live(once(ev)), _ => 0 };
        let b = live(once(ev));
        (a, b)
    };

    // Second run with `go == 1` after `rf`'s birth fire was spent: `ev2 = 200`
    // arriving before Run 2 must still be owed to `*rf2` in step 1.
    let go_r = select step { 10 => 1, 30 => 1, _ => never() };
    let mut ev2 = never<i64>();
    ev2 <- select step { 5 => 100, 20 => 200, _ => never() };
    let rf2 = &ev2;
    let ref_second_run = seq go_r {
        let a = select go_r { 2 => live(once(ev2)), _ => 0 };
        let b = live(once(*rf2));
        (a, b)
    };

    let mut lp = []; lp <- plain ~ array::push(lp, plain);
    let mut ln = []; ln <- named ~ array::push(ln, named);
    let mut ld = []; ld <- direct ~ array::push(ld, direct);
    let mut lr = []; lr <- ref_second_run ~ array::push(lr, ref_second_run);
    select step { 59 => (lp, ln, ld, lr), _ => never() }
}"#,
    prints(
        "[[[i64:0, i64:100], [i64:200, i64:200]], \
         [[i64:0, i64:100], [i64:200, i64:200]], \
         [[i64:0, i64:100], [i64:200, i64:200]], \
         [[i64:0, i64:100], [i64:0, i64:200]]]"
    )
);

const REV1230_05_NESTED_SEQ_PROGRAM: &str = r#"{
    let mut step = 0;
    step <- select step { n if n < 120 => n + 1, _ => never() };

    let mut y_m = never<i64>();
    let mut ev_m = never<i64>();
    ev_m <- select step { 5 => 1, 35 => 5, 65 => 9, _ => never() };
    y_m <- select step { 10 => 20, 40 => 60, 70 => 100, _ => never() };
    let multi_until = seq ev_m { let r = seq y_m { until live(count(y_m)) > 0; y_m }; r };
    let multi_double = seq ev_m {
        let r = seq let v = y_m {
            let q = seq y_m { let p = v; let q = p + 1; (p, q) };
            q
        };
        r
    };
    let mut la = []; la <- multi_until ~ array::push(la, multi_until);
    let mut ld = []; ld <- multi_double ~ array::push(ld, multi_double);

    let go0 = 1;
    let x0 = 1;
    let y0 = 2;
    let alone = seq y0 { let w = live(count(y0)); w };
    let nested = seq go0 { let r = seq y0 { let w = live(count(y0)); w }; r };
    let until_q = seqq go0 { let r = seqq y0 { until live(count(y0)) > 0; y0 }; r };
    let h0 = |_: i64| seq y0 { let v = live(y0 ~ x0); v };
    let helper = seq go0 { let r = h0(0); r };
    let any_ = seq go0 { let r = seq y0 { let v = live(any(y0, x0)); v }; r };
    let twice = seq go0 {
        let r = seq let v = y0 {
            let q = seq y0 { let a = 1; let b = 2; (a, b, v) };
            q
        };
        r
    };

    let go = select step { 10 => 1, _ => never() };
    let mut ev = never<i64>(); ev <- select step { 4 => 100, 60 => 200, _ => never() };
    let mut one = never<i64>(); one <- select step { 4 => 100, _ => never() };
    let mut mid = never<i64>(); mid <- select step { 20 => 100, 60 => 200, _ => never() };
    let mut c = never<i64>(); c <- select step { 80 => 1, _ => never() };
    let mut k = 1; k <- select step { 30 => 2, _ => never() };
    let h_ref = |_: &i64| seq { let v = live(once(ev)); v };
    let direct = seq go { let a = select go { 1 => live(once(ev)), _ => ev }; a };
    let untaken = seq go { let a = select go { 1 => seq { let v = live(once(ev)); v }, _ => ev }; a };
    let hang = seq go { let a = select go { 1 => seq { let v = live(once(one)); v }, _ => one }; (1, a) };
    let sib_direct = seq go { let a = select live(k) { 2 => live(once(mid)), _ => live(once(mid)) + live(c) }; a };
    let sibling = seq go { let a = select live(k) { 2 => seq { let v = live(once(mid)); v }, _ => live(once(mid)) + live(c) }; a };
    let scrutinee = seq go { let a = select ev { 100 => seq { let v = live(once(ev)); v }, _ => 0 }; a };
    let block = seq go { let a = { let cur = ev; seq { let v = live(once(ev)); v } }; a };
    let by_ref = seq go { let a = h_ref(&ev); a };

    // Multi-run and same-cycle guards: earlier run or earlier step in the same
    // cycle must still drop already-consumed events.
    let go2 = select step { 10 => 1, 50 => 2, _ => never() };
    let mut ev2 = never<i64>(); ev2 <- select step { 4 => 100, 70 => 200, _ => never() };
    let mut k2 = 1; k2 <- select step { 50 => 2, _ => never() };
    let mut c2 = never<i64>(); c2 <- select step { 20 => 1, _ => never() };
    let sib_two_runs = seq go2 {
        let a = select live(k2) {
            2 => seq { let v = live(once(ev2)); v },
            _ => live(once(ev2)) + live(c2)
        };
        a
    };
    let mut lsib2 = []; lsib2 <- sib_two_runs ~ array::push(lsib2, sib_two_runs);

    let untaken_two_runs = seq go2 {
        let a = select go2 { 2 => seq { let v = live(once(ev2)); v }, _ => ev2 };
        a
    };
    let mut lunt2 = []; lunt2 <- untaken_two_runs ~ array::push(lunt2, untaken_two_runs);

    let h_ref2 = |_: &i64| seq { let v = live(once(ev2)); v };
    let by_ref_two_runs = seq go2 { let a = h_ref2(&ev2); a };
    let mut lref2 = []; lref2 <- by_ref_two_runs ~ array::push(lref2, by_ref_two_runs);

    let mut ev_sc = never<i64>(); ev_sc <- select step { 25 => 100, 45 => 200, _ => never() };
    let same_cycle_with_plain = seq go {
        let a = await(ev_sc);
        let b = { let cur = ev_sc; (cur, seq { let v = await(ev_sc); v }) };
        (a, b)
    };

    select step {
        119 => (
            la, ld,
            (alone, nested, until_q, helper, any_, twice),
            (direct, untaken, hang, sib_direct, sibling, scrutinee, block, by_ref),
            (lsib2, lunt2, lref2, same_cycle_with_plain)
        ),
        _ => never()
    }
}"#;

const REV1230_05_NESTED_SEQ_EXPECTED: &str = "[[i64:20, i64:60, i64:100], \
     [[i64:20, i64:21], [i64:60, i64:61], [i64:100, i64:101]], \
     [i64:1, i64:1, i64:2, i64:1, i64:2, [i64:1, i64:2, i64:2]], \
     [i64:100, i64:100, [i64:1, i64:100], i64:100, i64:100, i64:100, i64:100, i64:100], \
     [[i64:101, i64:200], [i64:100, i64:200], [i64:100, i64:200], [i64:100, [i64:100, i64:200]]]]";

run!(
    rev1230_05_nested_seq_keeps_own_trigger_and_steps_event,
    REV1230_05_NESTED_SEQ_PROGRAM,
    prints(REV1230_05_NESTED_SEQ_EXPECTED)
);

#[tokio::test]
async fn rev1230_05_nested_seq_warm_image() -> Result<()> {
    use graphix_compiler::{
        expr::Load,
        rt::{GXEvent, RegistrationImage},
    };
    use graphix_package_core::testing::{self, TestCtx, config};
    use tokio::sync::{mpsc, oneshot};

    for mode in [Mode::Jit, Mode::Interp] {
        let (tx, mut cold_rx) = mpsc::channel(32);
        let (reg_tx, _reg_rx) = oneshot::channel();
        let (prog_tx, prog_rx) = oneshot::channel();
        let par = mode.par();
        let cold = TestCtx::start(
            config(tx, &crate::TEST_REGISTER, vec![], move |ctx| {
                ctx.control.set_par_mode(par);
            })?
            .flags(mode.flags())
            .registration(RegistrationImage::save(reg_tx))
            .program(Load::Text(REV1230_05_NESTED_SEQ_PROGRAM.into()))
            .program_image(prog_tx),
        )
        .await?;
        let image = prog_rx.await??.image;
        let _ = cold.rt.program().await?.expect("cold program");
        tokio::time::timeout(testing::HANG_GUARD, cold.rt.wait_settled()).await??;
        let mut cold_last = None;
        while let Ok(mut batch) = cold_rx.try_recv() {
            for e in batch.drain(..) {
                if let GXEvent::Updated(_, v) = e {
                    cold_last = Some(testing::data(v).to_string());
                }
            }
        }
        cold.shutdown().await;

        let (tx, mut warm_rx) = mpsc::channel(32);
        let warm = TestCtx::start(
            config(tx, &crate::TEST_REGISTER, vec![], move |ctx| {
                ctx.control.set_par_mode(par);
            })?
            .flags(mode.flags())
            .registration(RegistrationImage::load(image)),
        )
        .await?;
        assert!(warm.rt.env_stats().await?.restored);
        let _ = warm.rt.program().await?.expect("warm program");
        tokio::time::timeout(testing::HANG_GUARD, warm.rt.wait_settled()).await??;
        let mut warm_last = None;
        while let Ok(mut batch) = warm_rx.try_recv() {
            for e in batch.drain(..) {
                if let GXEvent::Updated(_, v) = e {
                    warm_last = Some(testing::data(v).to_string());
                }
            }
        }
        warm.shutdown().await;

        assert_eq!(
            cold_last.as_deref(),
            Some(REV1230_05_NESTED_SEQ_EXPECTED),
            "{mode:?}"
        );
        assert_eq!(warm_last, cold_last, "{mode:?}");
    }
    Ok(())
}

run!(
    rev1230_25_untaken_plain_name_spends_while_live_does_not,
    r#"{
    let mut step = 0;
    step <- select step { n if n < 60 => n + 1, _ => never() };
    let go = select step { 5 => 1, _ => never() };
    let mut d: i64 = never(); d <- select step { 20 => 1, _ => never() };
    let mut ev: i64 = never(); ev <- select step { 2 => 50, 10 => 100, 30 => 200, _ => never() };
    let plain = seq go { let w = await(d); let a = select go { 1 => 7, _ => ev }; let b = await(ev); (a, b) };
    let live_ = seq go { let w = await(d); let a = select go { 1 => 7, _ => live(ev) }; let b = await(ev); (a, b) };
    let liveo = seq go { let w = await(d); let a = select go { 1 => 7, _ => live(once(ev)) }; let b = await(ev); (a, b) };
    let nested = seq go { let w = await(d); let a = seq { let q = select go { 1 => 7, _ => ev }; q }; let b = await(ev); (a, b) };
    let noname = seq go { let w = await(d); let a = 7; let b = await(ev); (a, b) };
    select step { 59 => (plain, live_, liveo, nested, noname), _ => never() }
}"#,
    prints(
        "[[i64:7, i64:200], [i64:7, i64:100], [i64:7, i64:100], [i64:7, i64:200], [i64:7, i64:100]]"
    )
);
