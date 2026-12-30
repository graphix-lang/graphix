//! `on e { .. }`: a block clocked to one event (`design/on_blocks.md`).
//! Every binding outside the block that its text reads is its value when
//! the event fires, a constant acts once an event, and nothing is paid
//! late.

use arcstr::{ArcStr, literal};
use graphix_compiler::{
    CFlag,
    expr::{Load, VfsEntry, VfsResolver},
    rt::{GXEvent, RegistrationImage},
};
use graphix_package_core::{
    run,
    testing::{self, Mode, TestCtx, config, prints, refused},
};
use netidx_core::path::Path;
use tokio::sync::{mpsc, oneshot};

/// A clock of eight steps and an event `k` at steps 2, 5 and 7.
macro_rules! clocked {
    ($body:literal) => {
        concat!(
            "{ let mut step = 0; step <- select step { n if n < 8 => n + 1, _ => never() }; ",
            "let k = select step { 2 => null, 5 => null, 7 => null, _ => never() }; ",
            $body,
            " }"
        )
    };
}

// `on x { y <- z }` is `y <- x ~! z`.
run!(
    a_connect_is_sampled_on_the_event,
    clocked!(
        "let z = step * 10; let mut y = -1; on k { y <- z }; array::group(y, |i, _| i == 4)"
    ),
    prints("[i64:-1, i64:20, i64:50, i64:70]")
);

// A read of a binding the block also writes is its value before the event.
run!(
    a_binding_read_and_written_counts_the_events,
    clocked!("let mut n = 0; on k { n <- n + 1 }; array::group(n, |i, _| i == 4)"),
    prints("[i64:0, i64:1, i64:2, i64:3]")
);

// What reads no variable is fired by the event: a connect's constant, a
// constant in an arm, the block's own value.
run!(
    a_constant_acts_once_an_event,
    clocked!("let mut n = 5; on k { n <- 0 }; array::group(n, |i, _| i == 4)"),
    prints("[i64:5, i64:0, i64:0, i64:0]")
);

run!(
    the_blocks_value_fires_at_each_event,
    clocked!("let r = on k { 7 }; array::group(r, |i, _| i == 3)"),
    prints("[i64:7, i64:7, i64:7]")
);

// A read with no value at the event stops what reads it and nothing else,
// and is not paid when the value arrives.
run!(
    a_read_with_no_value_stops_only_what_reads_it,
    clocked!(
        "let mut late = never(); late <- select step { 6 => 100, _ => never() }; \
         let mut a = 0; let mut b = 0; on k { a <- a + 1; b <- late }; \
         array::group((a, b), |i, _| i == 4)"
    ),
    prints("[[i64:0, i64:0], [i64:1, i64:0], [i64:2, i64:0], [i64:3, i64:100]]")
);

// `on let` names the event's value.
run!(
    the_events_value_is_named,
    clocked!(
        "let ev = select step { 3 => (1, \"a\"), 6 => (2, \"b\"), _ => never() }; \
         let mut got = (0, \"\"); on let (n, s) = ev { got <- (n * 10, s) }; \
         array::group(got, |i, _| i == 3)"
    ),
    prints(r#"[[i64:0, ""], [i64:10, "a"], [i64:20, "b"]]"#)
);

// Every argument a call takes is the event's, a constant beside a read
// included, so which argument is written as a literal changes nothing: a
// callee driven by one of its parameters runs at each event either way.
// Here the count of a constant argument's fires, beside a literal and
// beside a read.
run!(
    a_constant_argument_beside_a_read_is_the_events_too,
    clocked!(
        "let seen = |tag: string, ev: i64| count(ev); let p = \"read\"; \
         let lit = on k { seen(\"literal\", 1) }; let var = on k { seen(p, 1) }; \
         array::group((lit, var), |i, _| i == 3)"
    ),
    prints("[[i64:1, i64:1], [i64:2, i64:2], [i64:3, i64:3]]")
);

// A helper whose effect follows one parameter is driven at every event,
// whichever of its arguments the handler writes as a constant.
run!(
    a_callee_driven_by_a_constant_argument_runs_at_each_event,
    clocked!(
        "let mut total = 0; let bump = |label: string, by: i64| total <- by ~ total + by; \
         let name = \"hits\"; on k { bump(name, 1) }; array::group(total, |i, _| i == 4)"
    ),
    prints("[i64:0, i64:1, i64:2, i64:3]")
);

// A fired constant is a cell ahead of the block's body, never a sample
// among a call's arguments, so a pure call over constants is native,
// beside a read and alone.
run!(
    a_call_over_fired_constants_is_native,
    clocked!(
        "let add = |a: i64, b: i64| a * 10 + b; let p = 4; \
         let one = on k { #[native] add(p, 1) }; let both = on k { #[native] add(2, 1) }; \
         array::group((one, both), |i, _| i == 3)"
    ),
    prints("[[i64:41, i64:21], [i64:41, i64:21], [i64:41, i64:21]]")
);

// A constant the event fires stands until the next event, as a read does:
// an arm a live read wakes between two events finds it there, written as
// a call's argument, as a `let` of the arm or as a binding read. `y` moves
// between the events at steps 2 and 5, and each write has landed by 5.
run!(
    a_constant_stands_between_events_as_a_read_does,
    clocked!(
        "let h2 = |p: i64, q: i64| p + count(q); let mut y = 0; \
         y <- select step { 3 => 4, _ => never() }; \
         let mut a = 0; let mut b = 0; let mut c = 0; let seven = 7; \
         on k { select live(y) { 4 => a <- h2(7, live(y)), _ => never() } }; \
         on k { select live(y) { 4 => { let s = 7; b <- h2(s, live(y)) }, _ => never() } }; \
         on k { select live(y) { 4 => c <- h2(seven, live(y)), _ => never() } }; \
         select step { n@ 5 => n ~ (a, b, c), _ => never() }"
    ),
    prints("[i64:8, i64:8, i64:8]")
);

// An argument that calls a function the block defines cannot stand ahead
// of the definition: it is fired where it is written.
run!(
    an_argument_that_calls_a_function_of_the_block_is_fired_in_place,
    clocked!(
        "let h2 = |p: i64, q| p + count(q); let mut a = 0; \
         on k { let z = || 5; a <- h2(z(), k) }; array::group(a, |i, _| i == 4)"
    ),
    prints("[i64:0, i64:6, i64:7, i64:8]")
);

// A call none of whose arguments fires is issued by the event.
run!(
    a_call_over_constants_is_issued_at_each_event,
    clocked!(
        "let mut n = 0; let bump = |x| n <- x ~ n + x; on k { bump(10) }; \
         array::group(n, |i, _| i == 4)"
    ),
    prints("[i64:0, i64:10, i64:20, i64:30]")
);

// The seq rule: a lambda written in the block reads the event's values
// too, so nothing in the block moves between two events.
run!(
    a_lambda_written_in_the_block_reads_the_events_values,
    clocked!(
        "let scale = step; let r = on k { array::map([1, 2], |x| x * scale) }; \
         array::group(r, |i, _| i == 3)"
    ),
    prints("[[i64:2, i64:4], [i64:5, i64:10], [i64:7, i64:14]]")
);

// State inside the block is in the clock's domain: a count there counts
// the events, where `k ~ count(step)` counts every step.
run!(
    a_stateful_call_in_the_block_sees_the_events,
    clocked!(
        "let c = on k { count(step) }; let d = k ~ count(step); \
         array::group((c, d), |i, _| i == 3)"
    ),
    prints("[[i64:1, i64:3], [i64:2, i64:6], [i64:3, i64:8]]")
);

// A read through a reference follows its target, and is taken at the
// event as a variable is: the write does not feed itself.
run!(
    a_read_through_a_reference_is_taken_at_the_event,
    clocked!(
        "let mut v = 1; let r = &mut v; on k { *r <- *r + 10 }; array::group(v, |i, _| i == 4)"
    ),
    prints("[i64:1, i64:11, i64:21, i64:31]")
);

// `live(e)` reads where it stands, as in a seq.
run!(
    live_reads_between_events,
    clocked!("let r = on k { live(step) }; array::group(r, |i, _| i == 5)"),
    prints("[i64:0, i64:1, i64:2, i64:3, i64:4]")
);

// A handler: the answer and the writes of the arm the event selects, each
// once an event.
run!(
    a_handler_answers_and_writes_in_the_events_cycle,
    clocked!(
        "let mut m = 0; let mut s = 0; \
         let h = |c| on c { select c { \
           2 => { m <- m + 1; `Stop }, \
           5 => { s <- 9; m <- 0; `Stop }, \
           _ => `Continue } }; \
         let ans = h(k ~ step); \
         array::group((k ~ ans, m, s), |i, _| i == 5)"
    ),
    prints(
        r#"[["Stop", i64:0, i64:0], ["Stop", i64:1, i64:0], ["Stop", i64:1, i64:0], ["Stop", i64:0, i64:9], ["Continue", i64:0, i64:9]]"#
    )
);

// A read through a reference is its target's value at the event wherever
// it stands, as a variable's is: in a lambda the block writes, which a
// later fire of the target does not call again.
run!(
    a_reference_read_in_a_lambda_is_taken_at_the_event,
    clocked!(
        "let r = &step; let mut out = -1; on k { let g = |q: i64| q + *r; out <- g(0) }; \
         array::group(out, |i, _| i == 4)"
    ),
    prints("[i64:-1, i64:2, i64:5, i64:7]")
);

// And where the read runs: in an arm that wakes between two events it is made at
// the wake, so each entry at an even step gives that step.
run!(
    a_reference_read_in_an_arm_is_made_when_the_arm_wakes,
    clocked!(
        "let r = &step; let mut out = -1; \
         on k { out <- select live(step) % 2 { 0 => *r, _ => -5 } }; \
         array::group(out, |i, _| i == 9)"
    ),
    prints("[i64:-1, i64:-5, i64:2, i64:-5, i64:4, i64:-5, i64:6, i64:-5, i64:8]")
);

// What a reference is called says nothing of when it is read. The event is at 5,
// where the target is 10; it is 20 from 9, the late rows call at 9 and the arms
// are taken at 11. The target's own value at the event is a read of the variable,
// or of a `let` of `*one` at the head of the block.
run!(
    a_reference_reads_when_the_read_runs_whatever_it_is_called,
    r#"{
    let mut step = 0;
    step <- select step { n if n < 20 => n + 1, _ => never() };
    let open = select step { 5 => 1, _ => never() };
    let mut cell = 10;
    cell <- select step { 8 => 20, _ => never() };
    let mut show = false;
    show <- select step { 10 => true, _ => never() };
    let one = &cell;
    let fetch = |x: i64| -> Array<i64> {
        let mut a = never();
        let mut b = never();
        let mut c = never();
        let mut d = never();
        a <- x;
        b <- a;
        c <- b;
        d <- c;
        select d { _ => [0] }
    };
    let rows = (
        on open { array::map(fetch(open), |_| *one) },
        on open { array::map(fetch(open), |_| { let q = one; *q }) },
        on open { let q = one; array::map(fetch(open), |_| *q) },
        on open { let read = |r: &i64| *r; array::map(fetch(open), |_| read(one)) }
    );
    let arms = (
        on open { select live(show) { true => *one, false => 0 } },
        on open { select live(show) { true => { let q = one; *q }, false => 0 } },
        on open { let q = one; select live(show) { true => *q, false => 0 } }
    );
    let callback_arms = (
        on open { array::map([0], |_| select live(show) { true => *one, false => 0 }) },
        on open {
            array::map([0], |_| select live(show) { true => { let q = one; *q }, false => 0 })
        },
        on open {
            array::map([0], |_| { let q = one; select live(show) { true => *q, false => 0 } })
        }
    );
    let awake = on open { let q = one; (*q, *one) };
    let at_the_event = (
        on open { let v = *one; array::map(fetch(open), |_| v) },
        on open { let v = *one; select live(show) { true => v, false => 0 } },
        on open { array::map(fetch(open), |_| cell) },
        on open { select live(show) { true => cell, false => 0 } }
    );
    select step {
        s@ 20 => s ~! (rows, arms, callback_arms, awake, at_the_event),
        _ => never()
    }
}"#,
    prints(
        "[[[i64:20], [i64:20], [i64:20], [i64:20]], [i64:20, i64:20, i64:20], [[i64:20], [i64:20], [i64:20]], [i64:10, i64:10], [[i64:10], i64:10, [i64:10], i64:10]]"
    )
);

// An on block nested in another is clocked by its own event alone.
run!(
    a_nested_block_takes_its_own_clock,
    clocked!(
        "let j = select step { 3 => null, _ => never() }; let mut n = 0; \
         on k { on j { n <- step } }; array::group(n, |i, _| i == 2)"
    ),
    prints("[i64:0, i64:3]")
);

run!(
    a_catch_in_the_block_is_refused,
    "{ let k = 1; let mut x = 0; on k { catch(e) x <- 0; x <- 1 } }",
    refused("catch is not allowed inside an on block")
);

run!(
    an_until_in_the_block_is_refused,
    "{ let k = 1; let mut x = 0; on k { until x > 0; x <- 1 } }",
    refused("`until` is only legal in a seq block")
);

run!(
    on_is_no_name,
    "{ let on = 1; on }",
    refused("can't use keyword as a function or variable name")
);

run!(
    a_block_with_no_event_is_refused,
    "{ let x = 0; on { x <- 1 } }",
    refused("an on block names the event that clocks it")
);

run!(
    on_block_nested_typedef_in_block_wrapped_cast_refused,
    r#"{
    let k = 1;
    let f = |n: i64| on n {
        select n % 2 {
            0 => (0, 0),
            _ => {
                type F = f32;
                (cast<[i64, F]>(3.0)$, { let c = cast<[i64, F]>("3.0"); c }$)
            }
        }
    };
    f(k)
}"#,
    refused("a declaration is not allowed inside an on block")
);

run!(
    on_block_typedef_inside_lambda_is_allowed,
    r#"{
    let k = 1;
    let f = |n: i64| on n {
        let g = |m: i64| {
            type F = f32;
            (cast<[i64, F]>(3.0)$, { let c = cast<[i64, F]>("3.0"); c }$)
        };
        g(n)
    };
    f(k)
}"#,
    prints("[f32:3., f32:3.]")
);

run!(
    untaken_arm_calls_raises_ops_and_mut_refs_are_not_hoisted,
    r#"{
    let mut step = 0;
    step <- select step { n if n < 6 => n + 1, _ => never() };
    let tick = select step { 2 => null, 4 => null, _ => never() };
    let mut hits = 0;
    let boom = || { hits <- 1; 99 };
    let flag = false;
    let mut out = -1;
    let mut errs = 0;
    catch(e) errs <- e ~ errs + 1;
    on tick {
        select flag {
            true => {
                let a = boom();
                let b = cast<i64>("bad")?;
                let c = [1][5]?;
                let d = 1 / 0;
                let r = &mut 0;
                *r <- a + b + c + d;
                out <- *r
            },
            false => out <- 42
        }
    };
    select step { 5 => (out, hits, errs), _ => never() }
}"#,
    prints("[i64:42, i64:0, i64:0]")
);

run!(
    unfired_on_block_does_not_run_arm_calls_or_raises,
    r#"{
    let mut step = 0;
    step <- select step { n if n < 4 => n + 1, _ => never() };
    let tick: null = never();
    let mut hits = 0;
    let boom = || { hits <- 1; 99 };
    let flag = true;
    let mut out = -1;
    let mut errs = 0;
    catch(e) errs <- e ~ errs + 1;
    on tick {
        select flag {
            true => {
                let a = boom();
                out <- a + cast<i64>("bad")?
            },
            false => out <- 42
        }
    };
    select step { 3 => (out, hits, errs), _ => never() }
}"#,
    prints("[i64:-1, i64:0, i64:0]")
);

// t-seq-09: `fresh` inside `on` and `seq` allows `catch` and is its own scope.
run!(
    fresh_with_catch_inside_on_and_seq,
    r#"{
    let k = 1;
    let a = on k { fresh k { catch(e) e ~ 0; k } };
    let b = seq k { fresh k { catch(e) e ~ 0; k } };
    (a, b)
}"#,
    prints("[i64:1, i64:1]")
);

// x-check-build-02: `&mut (*r)[0]`, `&mut (*r).f`, `&mut *r` inside `on` mutate the
// real referent; wrong-typed writes and `&mut` through read-only `&` are refused.
run!(
    on_place_through_deref_mutates_real_referent,
    r#"{
    let mut a = [10, 20];
    let mut s = { f: 1 };
    let mut x = 7;
    let k = 1;
    let go = |ra: &mut Array<i64>, rs: &mut { f: i64 }, rx: &mut i64, k| on k {
        let pa = &mut (*ra)[0];
        let pf = &mut (*rs).f;
        let px = &mut *rx;
        *pa <- 5;
        *pf <- 9;
        *px <- 42;
        0
    };
    let _ = go(&mut a, &mut s, &mut x, k);
    let mut step = 0;
    step <- select step { n if n < 4 => n + 1, _ => never() };
    select step { 3 => (a, s.f, x), _ => never() }
}"#,
    prints("[[i64:5, i64:20], i64:9, i64:42]")
);

run!(
    on_place_through_deref_refuses_ill_typed_write,
    r#"{
    let mut a = [10, 20];
    let k = 1;
    let go = |ra: &mut Array<i64>, k| on k { let p = &mut (*ra)[0]; *p <- "kiwi"; 0 };
    go(&mut a, k)
}"#,
    refused("does not contain")
);

run!(
    on_place_through_deref_refuses_mut_through_readonly,
    r#"{
    let a = [10, 20];
    let k = 1;
    let go = |ra: &Array<i64>, k| on k { let p = &mut (*ra)[0]; *p <- 5; 0 };
    go(&a, k)
}"#,
    refused("read-only")
);

// x-on-fresh-04: constant arms of `any` inside `on` are clocked.
run!(
    on_any_constant_arms_are_clocked,
    r#"{
    let mut step = 0;
    step <- select step { n if n < 10 => n + 1, _ => never() };
    let mut k = never<i64>();
    k <- select step { 2 | 6 => step, _ => never() };
    let v = step * 10;
    let mut late = never<i64>();
    late <- select step { 5 => 555, _ => never() };
    let mut out_any = -1;
    on k { out_any <- any(late, 0) };
    let val_any = on k { any(v, 999) };
    let mut log = [];
    log <- select step { 2 | 4 | 7 | 8 => array::push(log, (step, out_any, val_any)), _ => never() };
    select step { 9 => log, _ => never() }
}"#,
    prints("[[i64:4, i64:0, i64:30], [i64:7, i64:0, i64:70], [i64:8, i64:555, i64:70]]")
);

// Compound derefs and derefs in lambdas are read at the event, and in an arm that
// wakes later at the wake.
run!(
    on_compound_and_lambda_derefs_are_clocked,
    r#"{
    let mut step = 0;
    step <- select step { n if n < 10 => n + 1, _ => never() };
    let mut k = never<i64>();
    k <- select step { 2 | 6 => step, _ => never() };
    let v = step * 10;
    let r = &v;
    let rr = &r;
    let s = { r };
    let lam_plain = on k { let f = |q: i64| q + *r; f(0) };
    let lam_paren = on k { let f = |q: i64| q + *(r); f(0) };
    let lam_dbl = on k { let f = |q: i64| q + **rr; f(0) };
    let lam_field = on k { let f = |q: i64| q + *(s.r); f(0) };
    let lam_local = on k { let loc = &v; let f = |q: i64| q + *loc; f(0) };
    let wake_plain = on k { select live(step) { 4 => *r, _ => -1 } };
    let wake_paren = on k { select live(step) { 4 => *(r), _ => -1 } };
    let wake_dbl = on k { select live(step) { 4 => **rr, _ => -1 } };
    let wake_field = on k { select live(step) { 4 => *(s.r), _ => -1 } };
    let mut hoisted_lam_cap: fn(q: i64) -> i64 = |q: i64| q;
    on k { hoisted_lam_cap <- |q: i64| q + v };
    let snap4 = (step ~ lam_plain, step ~ lam_paren, step ~ lam_dbl, step ~ lam_field, step ~ lam_local, step ~ wake_plain, step ~ wake_paren, step ~ wake_dbl, step ~ wake_field, step ~ hoisted_lam_cap(1));
    let snap8 = (step ~ lam_plain, step ~ lam_paren, step ~ lam_dbl, step ~ lam_field, step ~ lam_local, step ~ hoisted_lam_cap(1));
    let mut at4 = never();
    at4 <- select step { 4 => snap4, _ => never() };
    let mut at8 = never();
    at8 <- select step { 8 => snap8, _ => never() };
    (at4, at8)
}"#,
    prints(
        "[[i64:30, i64:30, i64:30, i64:30, i64:30, i64:40, i64:40, i64:40, i64:40, i64:31], [i64:70, i64:70, i64:70, i64:70, i64:70, i64:71]]"
    )
);

// x-on-fresh-03: outer functions in value position, written fn vars, local inline
// lambdas, lambda literals, and `&place` values are all clocked in `on`.
run!(
    on_clocks_function_and_ref_values,
    r#"{
    let mut step = 0;
    step <- select step { n if n < 12 => n + 1, _ => never() };
    let mut key = never<i64>();
    key <- select step { 2 | 5 | 8 => step, _ => never() };
    let menu = |x: i64| "menu [x]";
    let settings = |x: i64| "settings [x]";
    let a = 10;
    let b = 20;
    let mut cb: fn(x: i64) -> string = menu;
    let mut cur = &a;
    let mut lit: fn(x: i64) -> i64 = |x: i64| x;
    on key { cb <- settings; cur <- &b; lit <- |x: i64| x + 100 };
    let apply = |f: fn(x: i64) -> string| f(1);
    let answer = on key { apply(settings) };
    let mut calls = 0;
    calls <- answer ~ calls + 1;
    let mut screen: fn(x: i64) -> string = menu;
    let mut cur2 = &a;
    let h = |e: i64| on e {
        select e {
            5 => { screen <- settings; cur2 <- &b; `Stop },
            _ => `Continue
        }
    };
    h(key);
    let inc = |x: i64| x + 1;
    let dbl = |x: i64| x * 2;
    let mut strategy: fn(x: i64) -> i64 = inc;
    strategy <- select step { 6 => dbl, _ => never() };
    let mut saved: fn(x: i64) -> i64 = |x: i64| x;
    on key { saved <- strategy };
    let mut loc_calls = 0;
    let bump = |f: fn(x: i64) -> i64| loc_calls <- f ~ loc_calls + f(1);
    let mut loc_cb: fn(x: i64) -> i64 = |x: i64| x;
    on key {
        let local_inc = |x: i64| x + 10;
        bump(local_inc);
        loc_cb <- local_inc
    };
    let snap = (step ~ cb(1), step ~ *cur, step ~ lit(1), step ~ calls, step ~ screen(1), step ~ *cur2, step ~ saved(10), step ~ loc_calls, step ~ loc_cb(1));
    let mut log = [];
    log <- select step { 2 | 4 | 8 | 10 => array::push(log, snap), _ => never() };
    select step { 11 => log, _ => never() }
}"#,
    prints(
        r#"[["menu 1", i64:10, i64:1, i64:0, "menu 1", i64:10, i64:10, i64:0, i64:1], ["settings 1", i64:20, i64:101, i64:1, "menu 1", i64:10, i64:11, i64:11, i64:11], ["settings 1", i64:20, i64:101, i64:2, "settings 1", i64:20, i64:11, i64:22, i64:11], ["settings 1", i64:20, i64:101, i64:3, "settings 1", i64:20, i64:20, i64:33, i64:11]]"#
    )
);

// x-on-fresh-05: shadowed function-typed param/let in `on` does not exclude outer `x`
// from sampling.
run!(
    on_shadowed_fn_name_still_samples_outer,
    r#"{
    let mut step = 0;
    step <- select step { n if n < 10 => n + 1, _ => never() };
    let mut k = never<i64>();
    k <- select step { 3 | 7 => step, _ => never() };
    let x = step * 10;
    let apply = |f: fn(i64) -> i64| f(1);
    let mut out_a = -1;
    on k {
        out_a <- x;
        let g = |x: fn(i64) -> i64| apply(x);
        g(|a| a + 1)
    };
    let mut out_b = -1;
    on k {
        out_b <- x;
        let x = |a: i64| a + 1;
        apply(x)
    };
    let snap = (step ~ out_a, step ~ out_b);
    let mut log = [];
    log <- select step { 3 | 5 | 9 => array::push(log, snap), _ => never() };
    select step { 10 => log, _ => never() }
}"#,
    prints("[[i64:-1, i64:-1], [i64:40, i64:40], [i64:80, i64:80]]")
);

// Lambdas called synchronously inside an `on` block clock derefs of their own
// parameters and local aliases to the block's event.
run!(
    on_called_lambda_param_deref_is_clocked,
    r#"{
    let mut step = 0;
    step <- select step { n if n < 10 => n + 1, _ => never() };
    let mut name = "n0";
    let mut email = "e0";
    name <- select step { 4 => "n1", 7 => "n2", _ => never() };
    let v = step * 10;
    let r = &v;
    let refs = [&v];
    let fields = [&name, &email];
    let save = select step { 2 => step, _ => never() };
    let mut saved = [];
    let mut one = "";
    let mut mapped_local = [];
    let mut folded = 0;
    let mut aliased = 0;
    let mut nested = [];
    let mut imm = "";
    on save { saved <- array::map(fields, |f| *f) };
    on save { let get = |p: &string| *p; one <- get(&name) };
    on save { let get = |p: &string| *p; mapped_local <- array::map(fields, get) };
    on save { folded <- array::fold(refs, 0, |acc, p| acc + *p) };
    on save { aliased <- array::fold([1], 0, |acc, _| { let q = r; acc + *q }) };
    on save { nested <- array::map([fields], |row| array::map(row, |f| *f)) };
    on save { imm <- (|p: &string| *p)(&name) };
    let writes = (
        count(saved),
        count(one),
        count(mapped_local),
        count(folded),
        count(aliased),
        count(nested),
        count(imm)
    );
    select step {
        9 => (saved, one, mapped_local, folded, aliased, nested, imm, writes),
        _ => never()
    }
}"#,
    prints(
        r#"[["n0", "e0"], "n0", ["n0", "e0"], i64:20, i64:20, [["n0", "e0"]], "n0", [i64:2, i64:2, i64:2, i64:2, i64:2, i64:2, i64:2]]"#
    )
);

// Escaping lambdas (returned, written via `<-`, stored in structs or widgets,
// passed by label, or local lambdas that escape) leave parameter derefs live so
// calls between events read their argument live.
run!(
    on_escaping_lambda_param_deref_stays_live,
    r#"{
    let mut step = 0;
    step <- select step { n if n < 10 => n + 1, _ => never() };
    let mut name = "n0";
    name <- select step { 4 => "n1", 7 => "n2", _ => never() };
    let save = select step { 2 => step, _ => never() };
    let ret_cb = on save { |r: &string| *r };
    let mut conn_cb: fn(&string) -> string = |_| "";
    on save { conn_cb <- |r: &string| *r };
    let mut box_cb: { get: fn(&string) -> string } = { get: |_| "" };
    on save { box_cb <- { get: |r: &string| *r } };
    let mut esc_local: fn(&string) -> string = |_| "";
    on save { let get = |r: &string| *r; let _ = get(&name); esc_local <- get };
    let mut esc_chain: fn(&string) -> string = |_| "";
    on save {
        let a = |r: &string| *r;
        let b = |r: &string| a(r);
        esc_chain <- b
    };
    let mk_widget = |#on_click: fn(&string) -> string| { on_click };
    let mut widget: { on_click: fn(&string) -> string } = { on_click: |_| "" };
    on save { widget <- mk_widget(#on_click: |r: &string| *r) };
    let mk_unann = |on_click: fn(&string) -> string| { on_click };
    let mut w_unann: { on_click: fn(&string) -> string } = { on_click: |_| "" };
    on save { w_unann <- mk_unann(|r: &string| *r) };
    let mk_poly = |f| { cb: f };
    let mut w_poly: { cb: fn(&string) -> string } = { cb: |_| "" };
    on save { w_poly <- mk_poly(|r: &string| *r) };
    let id = |x| x;
    let mut id_cb: fn(&string) -> string = |_| "";
    let mut once_cb: fn(&string) -> string = |_| "";
    on save { id_cb <- id(|r: &string| *r); once_cb <- once(|r: &string| *r) };
    let mut loc_box: { cb: fn(&string) -> string } = { cb: |_| "" };
    let mut loc_wrap: fn(&string) -> string = |_| "";
    on save {
        let mk = |f: fn(&string) -> string| { cb: f };
        loc_box <- mk(|r: &string| *r);
        let wrap = |f: fn(&string) -> string| |r: &string| f(r);
        loc_wrap <- wrap(|r: &string| *r)
    };
    let factory = { mk: |f: fn(&string) -> string| { cb: f } };
    let mut field_box: { cb: fn(&string) -> string } = { cb: |_| "" };
    let mut inline_cb: fn(&string) -> string = |_| "";
    on save {
        field_box <- (factory.mk)(|r: &string| *r);
        inline_cb <- (|f: fn(&string) -> string| f)(|r: &string| *r)
    };
    type W = Abstract<fn(&string) -> string>;
    let mk_w = |f: fn(&string) -> string| -> W W(f);
    let mut w_abs: W = W(|_| "");
    on save { w_abs <- mk_w(|r: &string| *r) };
    let mut map_cb: fn(Array<&string>) -> Array<string> = |_| [];
    on save { map_cb <- |fs: Array<&string>| array::map(fs, |f| *f) };
    let fields = [&name];
    let probe = |s: i64| (
        s ~! ret_cb(&name),
        s ~! conn_cb(&name),
        s ~! (box_cb.get)(&name),
        s ~! esc_local(&name),
        s ~! esc_chain(&name),
        s ~! (widget.on_click)(&name),
        s ~! (w_unann.on_click)(&name),
        s ~! (w_poly.cb)(&name),
        s ~! id_cb(&name),
        s ~! once_cb(&name),
        s ~! (loc_box.cb)(&name),
        s ~! loc_wrap(&name),
        s ~! (field_box.cb)(&name),
        s ~! inline_cb(&name),
        s ~! (w_abs.0)(&name),
        s ~! map_cb(fields)
    );
    let mut at5 = never();
    at5 <- select step { 5 => probe(step), _ => never() };
    let mut at8 = never();
    at8 <- select step { 8 => probe(step), _ => never() };
    (at5, at8)
}"#,
    prints(
        r#"[["n1", "n1", "n1", "n1", "n1", "n1", "n1", "n1", "n1", "n1", "n1", "n1", "n1", "n1", "n1", ["n1"]], ["n2", "n2", "n2", "n2", "n2", "n2", "n2", "n2", "n2", "n2", "n2", "n2", "n2", "n2", "n2", ["n2"]]]"#
    )
);

// An `on` block holds its own event value like every other captured variable:
// it stands while the event is bottom and wakes to the last event the block ran
// at after sleeping through another.
run!(
    on_event_value_is_latched_between_events_and_across_sleep,
    r#"{
    let mut step = 0;
    step <- select step { n if n < 10 => n + 1, _ => never() };
    let row = select step { 2 | 6 => step, _ => never() };
    let title_let = on let r = row { "row [r]" };
    let title_bare = on row { "bare [row]" };
    let mut cb: fn(i64) -> i64 = |_| 0;
    on let r = row { cb <- |u: i64| u ~ r };
    let mut last = never<i64>();
    last <- row;
    let up = select step { 4 | 5 | 6 | 7 => false, _ => true };
    let pair_let = select up { true => on let r = last { (r, step) }, false => (0, 0) };
    let pair_bare = select up { true => on last { (last, step) }, false => (0, 0) };
    let mut at4 = never();
    at4 <- select step { s@ 4 => (s ~! title_let, s ~! title_bare, cb(s)), _ => never() };
    let mut at8 = never();
    at8 <- select step { s@ 8 => (s ~! pair_let, s ~! pair_bare), _ => never() };
    (at4, at8)
}"#,
    prints(r#"[["row 2", "bare 2", i64:2], [[i64:2, i64:3], [i64:2, i64:3]]]"#)
);

// Callbacks invoked inside an `on` block answer when late rows arrive, read the
// target anew in an arm that wakes later, do not leak target writes between
// calls, do not pay a bottom target late, and update on the next event.
run!(
    rev1227_32_on_callback_late_rows_and_arms,
    r#"{
    let mut step = 0;
    step <- select step { n if n < 40 => n + 1, _ => never() };
    let open = select step { 5 => 1, 25 => 2, _ => never() };
    let mut show = false;
    show <- select step { 10 => true, _ => never() };
    let mut cell = 10;
    cell <- select step { 8 => 20, 15 => 30, _ => never() };
    let mut late_cell = never<i64>();
    late_cell <- select step { 9 => 99, _ => never() };
    let one = &cell;
    let late_ref = &late_cell;
    let fetch = |x: i64| -> Array<&i64> {
        let mut a = never();
        let mut b = never();
        a <- x;
        b <- a;
        select b { _ => [&cell] }
    };
    let a = on open { array::map(fetch(open), |r| *r) };
    let b = on open {
        array::map([one], |r| select live(show) { true => *r, false => 0 })
    };
    let c = on open {
        let rows = fetch(open);
        array::fold(rows, 0, |acc, r| acc + *r)
    };
    let opts: Array<[`Some(&i64), `None]> = [`Some(one)];
    let pat_arm = on open {
        array::map(opts, |opt| select opt {
            `Some(p) => select live(show) { true => *p, false => 0 },
            `None => 0
        })
    };
    let nested = on open {
        let outer = |r: &i64| {
            let inner = |x: i64| *r + x;
            inner(1)
        };
        outer(one)
    };
    let ignored_arg = on open {
        array::map(fetch(open), |_| {
            let q = one;
            *q
        })
    };
    let bottom_ref = on open { array::map([late_ref], |r| *r) };
    let refs = [&cell];
    let fetch_idx = |x: i64| -> Array<i64> {
        let mut a = never();
        let mut b = never();
        a <- x;
        b <- a;
        select b { _ => [0] }
    };
    let indexed_late = on open { array::map(fetch_idx(open), |i| *(refs[i]$)) };
    let mut log_a = [];
    log_a <- a ~ array::push(log_a, (step, a));
    let mut log_b = [];
    log_b <- b ~ array::push(log_b, (step, b));
    let mut log_c = [];
    log_c <- c ~ array::push(log_c, (step, c));
    let mut log_nested = [];
    log_nested <- nested ~ array::push(log_nested, (step, nested));
    let mut log_ignored = [];
    log_ignored <- ignored_arg ~ array::push(log_ignored, (step, ignored_arg));
    let mut log_bottom = [];
    log_bottom <- bottom_ref ~ array::push(log_bottom, (step, bottom_ref));
    let mut log_idx = [];
    log_idx <- indexed_late ~ array::push(log_idx, (step, indexed_late));
    let mut pat_at_12 = never();
    pat_at_12 <- select step { s@ 12 => s ~! pat_arm, _ => never() };
    let mut pat_at_30 = never();
    pat_at_30 <- select step { s@ 30 => s ~! pat_arm, _ => never() };
    select step {
        35 => (
            log_a,
            log_b,
            log_c,
            pat_at_12,
            pat_at_30,
            log_nested,
            log_ignored,
            log_bottom,
            log_idx
        ),
        _ => never()
    }
}"#,
    prints(
        r#"[[[i64:7, [i64:10]], [i64:25, [i64:30]], [i64:27, [i64:30]]], [[i64:5, [i64:0]], [i64:11, [i64:20]], [i64:25, [i64:30]]], [[i64:7, i64:10], [i64:25, i64:30], [i64:27, i64:30]], [i64:20], [i64:30], [[i64:5, i64:11], [i64:25, i64:31]], [[i64:7, [i64:10]], [i64:25, [i64:30]], [i64:27, [i64:30]]], [[i64:25, [i64:99]]], [[i64:7, [i64:10]], [i64:25, [i64:30]], [i64:27, [i64:30]]]]"#
    )
);

// Zero-arg and nested constant-arg lambdas with local `&v` follow each `on`
// event without leaking between events (and stay live when escaped); nested
// lambdas capturing an outer parameter stay live on escape and follow `live`
// calls in-block; a place that dangles in an untaken arm does not reach the value.
run!(
    rev1227_32_on_callback_nested_event_and_untaken_arm,
    r#"{
    let mut step = 0;
    step <- select step { n if n < 30 => n + 1, _ => never() };
    let mut v = 10;
    v <- select step { 7 => 20, 14 => 30, _ => never() };
    let mut other = 100;
    other <- select step { 7 => 200, _ => never() };
    let k = select step { 3 => 1, 10 => 2, 18 => 3, _ => never() };
    let tick = select step { 5 => 1, 12 => 2, _ => never() };
    let mut b_zero = 0;
    on k {
        let f = || {
            let q = &v;
            *q
        };
        b_zero <- f()
    };
    let mut log_zero = [];
    log_zero <- b_zero ~ array::push(log_zero, b_zero);
    let mut cb_zero: [fn() -> i64, null] = null;
    on k {
        cb_zero <- || {
            let q = &v;
            *q
        }
    };
    let live_zero = (cb_zero$)();
    let mut out_const = 0;
    on k {
        let f = |p: &i64| {
            let g = |x: i64| {
                let p = &other;
                *p + x
            };
            g(1)
        };
        out_const <- f(&v)
    };
    let mut log_const = [];
    log_const <- out_const ~ array::push(log_const, out_const);
    let mut cb_nested: [fn(i64) -> i64, null] = null;
    on k {
        let f = |p: &i64| |x: i64| *p + x;
        cb_nested <- f(&v)
    };
    let esc_nested = select cb_nested {
        null as _ => never(),
        g => g(tick)
    };
    let mut log_esc = [];
    log_esc <- tick ~ array::push(log_esc, esc_nested);
    let mut out_live_tick = 0;
    on k {
        let f = |p: &i64| {
            let g = |x: i64| *p + x;
            g(live(tick))
        };
        out_live_tick <- f(&v)
    };
    let mut log_live_tick = [];
    log_live_tick <- out_live_tick ~ array::push(log_live_tick, out_live_tick);
    let arr = [1, 2];
    let mut idx = 0;
    idx <- select step { 2 => 99, _ => never() };
    let mut ok = true;
    ok <- select step { 2 => false, _ => never() };
    let rows = [{ ok, r: &arr[idx] }];
    let mut out_guard = [];
    on k {
        out_guard <- array::map(rows, |p| select p.ok {
            true => *(p.r),
            false => -1
        })
    };
    let mut cb_guard: [fn({ ok: bool, r: &i64 }) -> i64, null] = null;
    on k {
        cb_guard <- |p: { ok: bool, r: &i64 }| select p.ok {
            true => *(p.r),
            false => -1
        }
    };
    let esc_guard = (cb_guard$)({ ok, r: &arr[idx] });
    select step {
        25 => (
            log_zero,
            live_zero,
            log_const,
            log_esc,
            log_live_tick,
            out_guard,
            esc_guard
        ),
        _ => never()
    }
}"#,
    prints(
        r#"[[i64:0, i64:10, i64:20, i64:30], i64:30, [i64:0, i64:101, i64:201, i64:201], [i64:11, i64:22], [i64:0, i64:11, i64:22], [i64:-1], i64:-1]"#
    )
);

// A `select` arm that wakes between `on` events reads its target anew, whether or
// not an event fired while it slept, and a lambda's read in a block that sleeps
// whole does too, where the block's own is a sample and stands; a read follows a
// local reference that is written (`q <- p`); nested 0-arg and constant-arg lambdas inherit their enclosing
// lambda's call clock (including across a non-`on` helper).
run!(
    rev1227_32_on_callback_wake_rebind_and_outer_call_clock,
    r#"{
    let mut step = 0;
    step <- select step { n if n < 30 => n + 1, _ => never() };
    let mut v = 10;
    v <- select step { 6 => 20, 18 => 30, _ => never() };
    let mut w = 100;
    w <- select step { 9 => 200, 18 => 300, _ => never() };
    let k = select step { 3 => 1, 14 => 2, 22 => 3, _ => never() };
    let mut show = true;
    show <- select step { 5 => false, 8 => true, 16 => false, 20 => true, _ => never() };
    let mut wake_call = 0;
    on k {
        let f = |p: &i64| select live(show) { true => *p, false => -1 };
        wake_call <- f(&v)
    };
    let mut wake_event = 0;
    on k {
        let f = |x: i64| {
            let q = &v;
            select live(show) { true => *q + x, false => -1 }
        };
        wake_event <- f(k)
    };
    let r = &v;
    let outer_wake_dir = select show {
        true => on k { *r + k },
        false => -1
    };
    let outer_wake_ev = select show {
        true => on k {
            let f = |x: i64| {
                let q = &v;
                *q + x
            };
            f(k)
        },
        false => -1
    };
    let mut log_owd = [];
    log_owd <- outer_wake_dir ~ array::push(log_owd, outer_wake_dir);
    let mut log_owe = [];
    log_owe <- outer_wake_ev ~ array::push(log_owe, outer_wake_ev);
    let mut show2 = true;
    show2 <- select step { 5 => false, 16 => true, _ => never() };
    let mut wake_sleep_k = 0;
    on k {
        let f = |p: &i64| select live(show2) { true => *p + 1, false => -1 };
        wake_sleep_k <- f(&v)
    };
    let mut wake_map = [];
    on k {
        let rows = [&v];
        wake_map <- array::map(rows, |p| select live(show) { true => *p + 1, false => -1 })
    };
    let mut wake_map_sleep_k = [];
    on k {
        let rows = [&v];
        wake_map_sleep_k <- array::map(
            rows,
            |p| select live(show2) { true => *p + 1, false => -1 }
        )
    };
    let mut nest_wake = 0;
    on k {
        let f = |p: &i64, _: i64| {
            let g = |x: i64| *p + x;
            select live(show) { true => g(1), false => -1 }
        };
        nest_wake <- f(live(&v), k)
    };
    let mut nest_wake_sleep_k = 0;
    on k {
        let f = |p: &i64, _: i64| {
            let g = |x: i64| *p + x;
            select live(show2) { true => g(1), false => -1 }
        };
        nest_wake_sleep_k <- f(live(&v), k)
    };
    let mut rebind = 0;
    on k {
        let f = |p: &i64| {
            let mut q = &v;
            q <- p;
            *q
        };
        rebind <- f(&w)
    };
    let mut log_rebind = [];
    log_rebind <- rebind ~ array::push(log_rebind, rebind);
    let mut pick = true;
    pick <- select step { 6 => false, _ => never() };
    let mut sel_rebind = 0;
    on k {
        let f = |_: i64| {
            let q = select live(pick) { true => &v, false => &w };
            *q
        };
        sel_rebind <- f(k)
    };
    let mut log_sr = [];
    log_sr <- sel_rebind ~ array::push(log_sr, sel_rebind);
    let mut nest_zero = 0;
    on k {
        let f = |p: &i64, q: i64| {
            let g = || *p + q;
            g()
        };
        nest_zero <- f(live(&v), k)
    };
    let mut log_nz = [];
    log_nz <- nest_zero ~ array::push(log_nz, nest_zero);
    let mut nest_const = 0;
    on k {
        let f = |p: &i64, q: i64| {
            let g = |x: i64| *p + q + x;
            g(1)
        };
        nest_const <- f(live(&v), k)
    };
    let mut log_nc = [];
    log_nc <- nest_const ~ array::push(log_nc, nest_const);
    let apply1 = |h: fn(i64) -> i64| h(1);
    let mut nest_helper = 0;
    on k {
        let f = |p: &i64, q: i64| apply1(|x| *p + q + x);
        nest_helper <- f(live(&v), k)
    };
    let mut log_nh = [];
    log_nh <- nest_helper ~ array::push(log_nh, nest_helper);
    let mut at11 = never();
    at11 <- select step {
        s@ 11 => (s ~! wake_call, s ~! wake_event, s ~! wake_map, s ~! nest_wake),
        _ => never()
    };
    let mut at18 = never();
    at18 <- select step {
        s@ 18 => (s ~! wake_sleep_k, s ~! wake_map_sleep_k, s ~! nest_wake_sleep_k),
        _ => never()
    };
    let mut at22 = never();
    at22 <- select step {
        s@ 22 => (s ~! wake_call, s ~! wake_event, s ~! wake_map, s ~! nest_wake),
        _ => never()
    };
    select step {
        26 => (
            at11,
            at18,
            at22,
            log_owd,
            log_owe,
            log_rebind,
            log_sr,
            log_nz,
            log_nc,
            log_nh
        ),
        _ => never()
    }
}"#,
    prints(
        r#"[[i64:20, i64:21, [i64:21], i64:21], [i64:21, [i64:21], i64:21], [i64:30, i64:32, [i64:31], i64:31], [i64:11, i64:-1, i64:11, i64:22, i64:-1, i64:22, i64:33], [i64:11, i64:-1, i64:21, i64:22, i64:-1, i64:32, i64:33], [i64:0, i64:10, i64:100, i64:200, i64:200, i64:300, i64:300], [i64:0, i64:10, i64:100, i64:200, i64:300], [i64:0, i64:11, i64:22, i64:33], [i64:0, i64:12, i64:23, i64:34], [i64:0, i64:12, i64:23, i64:34]]"#
    )
);

// Stored/escaping callbacks stay live even when stored via a null-returning
// helper without `&mut` params; callbacks called on a callee's own later events
// sample current targets at each call; the same lambda can be both clocked
// inside its `on` block and live outside it; nested `on` blocks match outer
// definitions and keep escaped inner lambdas live.
run!(
    rev1227_32_on_callback_kept_later_and_nested_on,
    r#"{
    let mut step = 0;
    step <- select step { n if n < 30 => n + 1, _ => never() };
    let mut cell = 10;
    cell <- select step { 8 => 20, 14 => 30, _ => never() };
    let ev = select step { 5 => 1, _ => never() };
    let ev2 = select step { 6 => 1, _ => never() };
    let ask = select step { 11 => 100, 17 => 200, _ => never() };
    let mut cb: [fn(r: &i64, x: i64) -> i64, null] = null;
    let store = |f: fn(r: &i64, x: i64) -> i64| -> null {
        cb <- f;
        null
    };
    on ev { store(|r, x| *r + x) };
    let s = (cb$)(&cell, ask);
    let mut cb1: [fn(r: &i64) -> i64, null] = null;
    let store1 = |f: fn(r: &i64) -> i64| -> null {
        cb1 <- f;
        null
    };
    on ev { store1(|r| *r) };
    let s1 = (cb1$)(&cell);
    let later = |f: fn(r: &i64, x: i64) -> i64, t: i64| -> i64 f(&cell, ask);
    let l = on ev { later(|r, x| *r + x, ev) };
    let mut dual_in = 0;
    let dual_out = on ev {
        let f = |r: &i64| *r;
        dual_in <- f(&cell);
        f
    };
    let dual_live = dual_out(&cell);
    let mut outer_in_inner = 0;
    let mut inner_escaped: [fn(r: &i64) -> i64, null] = null;
    on ev {
        let f = |r: &i64| *r;
        on ev2 {
            outer_in_inner <- f(&cell);
            inner_escaped <- |r: &i64| *r
        }
    };
    let inner_esc_val = (inner_escaped$)(&cell);
    let mut log_s = [];
    log_s <- ask ~ array::push(log_s, s);
    let mut log_l = [];
    log_l <- ask ~ array::push(log_l, l);
    let c_dual = count(dual_in);
    let c_outer = count(outer_in_inner);
    select step {
        25 => (
            log_s,
            log_l,
            s1,
            dual_in,
            c_dual,
            dual_live,
            outer_in_inner,
            c_outer,
            inner_esc_val
        ),
        _ => never()
    }
}"#,
    prints(
        r#"[[i64:120, i64:230], [i64:120, i64:230], i64:30, i64:10, i64:2, i64:30, i64:10, i64:2, i64:30]"#
    )
);

// A deref of a lambda's parameter is read at every event of the block, whether
// or not the reference or an argument of the call fired at it: `direct`'s times
// and values on every line, and a write that reads through the parameter acts
// once an event.
run!(
    on_param_deref_is_read_at_every_event,
    r#"{
    let mut step = 0;
    step <- select step { n if n < 25 => n + 1, _ => never() };
    let click = select step { 3 => 1, 9 => 2, 16 => 3, _ => never() };
    let mut rows = [1, 2, 3];
    rows <- select step { 6 => [10, 20, 30], 12 => [100, 200, 300], _ => never() };
    let sel = 1;
    let cell = &rows[1];
    let with_row = |f: fn(p: &i64) -> i64| -> i64 f(&rows[1]);
    let with_row2 = |f| with_row(|p| f(p));
    let log = |v| {
        let mut l = [];
        l <- v ~ array::push(l, (step, v));
        l
    };
    let direct = log(on click { *(&rows[sel]) });
    let place = log(on click { let read = |p: &i64| *p; read(&rows[sel]) });
    let map = log(on click { array::map([&rows[sel]], |p| *p)[0]$ });
    let live_arg = log(on click { let read = |p: &i64| *p; read(live(cell)) });
    let nested = log(on click {
        let read = |p: &i64| *p;
        let f = |c: i64| c ~ read(&rows[1]);
        f(click)
    });
    let closure = log(on click {
        let read = |p: &i64| { let g = || *p; g() };
        read(&rows[sel])
    });
    let field = log(on click {
        let read = |s: {r: &i64}| *(s.r);
        read({r: &rows[sel]})
    });
    let helper = log(on click { with_row(|p| *p) });
    let helper2 = log(on click { with_row2(|p| *p) });
    let mut called = [0, 0];
    on click { let bump = |p: &mut i64| *p <- *p + 1; bump(&mut called[sel]) };
    let mut mapped = [0, 0];
    on click { array::map([&mut mapped[sel]], |p| { *p <- *p + 1; null }) };
    select step {
        25 => (
            direct,
            [place, map, live_arg, nested, closure, field, helper, helper2] == [
                direct, direct, direct, direct, direct, direct, direct, direct
            ],
            called,
            mapped
        ),
        _ => never()
    }
}"#,
    prints(
        "[[[i64:3, i64:2], [i64:9, i64:20], [i64:16, i64:200]], true, [i64:0, i64:3], [i64:0, i64:3]]"
    )
);

// The construct a call stands in is what its parameter derefs follow: in a
// nested `on` the nested block's event and not the outer one's, in that block's
// own event the outer one's, and in a step of a nested `seq` the call alone, so
// an event during a run acts on nothing.
run!(
    on_param_deref_follows_the_block_of_the_call,
    r#"{
    let mut step = 0;
    step <- select step { n if n < 30 => n + 1, _ => never() };
    let outer = select step { 2 => 1, 5 => 2, 20 => 3, _ => never() };
    let inner = select step { 3 => 1, 9 => 2, 16 => 3, _ => never() };
    let mut rows = [1, 2, 3];
    rows <- select step { 4 => [10, 20, 30], 12 => [100, 200, 300], _ => never() };
    let sel = 1;
    let mut place = [];
    on outer {
        let f = |p: &i64| *p;
        on inner { place <- array::push(place, (inner, f(&rows[sel]))) }
    };
    let mut map = [];
    on outer {
        let f = |p: &i64| *p;
        on inner { map <- array::push(map, (inner, array::map([&rows[sel]], f)[0]$)) }
    };
    let mut event = [];
    on outer {
        let f = |p: &i64| *p;
        on let x = f(&rows[sel]) { event <- array::push(event, x) }
    };
    let slow = |x: i64| -> i64 {
        let mut a = never();
        let mut b = never();
        let mut c = never();
        a <- x;
        b <- a;
        c <- b;
        c
    };
    let mut asked = 0;
    let mut n = 0;
    let ran = on outer {
        let ask = |p: &i64| { let v = *p; asked <- v ~ asked + 1; slow(v) };
        let bump = |p: &mut i64| { *p <- *p + 1; slow(1) };
        seq outer {
            bump(&mut n);
            ask(&rows[sel])
        }
    };
    let mut runs = [];
    runs <- ran ~ array::push(runs, ran);
    select step { 30 => (place, map, event, runs, asked, n), _ => never() }
}"#,
    prints(
        "[[[i64:1, i64:2], [i64:2, i64:20], [i64:3, i64:200]], [[i64:1, i64:2], [i64:2, i64:20], [i64:3, i64:200]], [i64:2, i64:20, i64:200], [i64:20, i64:200], i64:2, i64:2]"
    )
);

// A lambda of the block reads through a reference at the event, and an arm of it
// that wakes later reads then, whether or not it was awake at the event; called
// outside the block it reads live. `v` is 10 at the first event, 20 from 7, 30 from
// 13 and 40 from 19; the arm is first taken at 10, sleeps through the second event
// and wakes at 21. The guard is consulted throughout, so it reads at the events.
run!(
    on_lambda_arm_deref_is_read_when_the_arm_wakes,
    r#"{
    let mut step = 0;
    step <- select step { n if n < 30 => n + 1, _ => never() };
    let k = select step { 5 => 1, 16 => 2, _ => never() };
    let mut v = 10;
    v <- select step { 6 => 20, 12 => 30, 18 => 40, _ => never() };
    let mut show = false;
    show <- select step { 9 => true, 14 => false, 20 => true, _ => never() };
    let r = &v;
    let arm = on k { array::map([r], |p| select live(show) { true => *p, false => 0 }) };
    let guard = on k {
        let f = |p: &i64| select live(show) { s if s && *p > 15 => 1, _ => 0 };
        f(r)
    };
    let alias = on k {
        let f = |p: &i64| { let q = p; select live(show) { true => *q, false => 0 } };
        f(r)
    };
    let own = on k {
        let f = |x: i64| { let q = &v; select live(show) { true => *q + x, false => 0 } };
        f(1)
    };
    let pattern = on k {
        array::map([`Some({ at: r })], |o: [`Some({ at: &i64 }), `None]| select o {
            `Some(p) => select live(show) { true => *(p.at), false => 0 },
            `None => 0
        })
    };
    let inner = on k {
        let f = |pp: &&i64| {
            let g = |x: i64| select live(show) { true => **pp + x, false => 0 };
            g(1)
        };
        f(&r)
    };
    let nullable: [i64, null] = null;
    let mut raised = "";
    let _ = {
        catch(e) raised <- "[e.0.error]";
        on k {
            let f = |p: &[i64, null]| select k { 1 => (*p)?, _ => 0 };
            f(&nullable)
        }
    };
    let mut kept: [fn(&i64) -> i64, null] = null;
    on k { kept <- |p: &i64| select live(show) { true => *p, false => 0 } };
    let live_kept = (kept$)(r);
    let at = |s: i64| s ~! (arm, guard, alias, own, pattern, inner, live_kept);
    let mut out = [];
    out <- select step { s@ 11 | s@ 13 | s@ 22 => array::push(out, at(s)), _ => never() };
    select step { 30 => (out, raised), _ => never() }
}"#,
    prints(
        r#"[[[[i64:20], i64:0, i64:20, i64:21, [i64:20], i64:21, i64:20], [[i64:20], i64:0, i64:20, i64:21, [i64:20], i64:21, i64:30], [[i64:40], i64:1, i64:40, i64:41, [i64:40], i64:41, i64:40]], "`NullError(\"(*p)\")"]"#
    )
);

// A guard that holds a select of its own reads the reference its arm's pattern
// binds, at the event and when its arm wakes. `v` is 10 at the first event, 20 from
// 7 and 30 at the second; `show` is true from 10, where the guard's inner arm finds
// 20, so the second arm is taken and reads it too.
run!(
    on_lambda_guard_with_a_select_reads_its_patterns_reference,
    r#"{
    let mut step = 0;
    step <- select step { n if n < 30 => n + 1, _ => never() };
    let k = select step { 5 => 1, 16 => 2, _ => never() };
    let mut v = 10;
    v <- select step { 6 => 20, 12 => 30, 18 => 40, _ => never() };
    let mut show = false;
    show <- select step { 9 => true, _ => never() };
    let r = &v;
    let f = on k {
        array::map([`Some(r)], |o: [`Some(&i64), `None]| select o {
            `Some(p) if (select live(show) { true => *p < 15, false => true }) =>
                select live(show) { true => *p, false => 0 },
            `Some(p) => -*p,
            `None => -1
        })
    };
    let mut out = [];
    out <- select step { s@ 8 | s@ 11 | s@ 14 | s@ 22 => array::push(out, s ~! f), _ => never() };
    select step { 30 => out, _ => never() }
}"#,
    prints("[[i64:0], [i64:-20], [i64:-20], [i64:-30]]")
);

// An arm that slept through events reads its call's parameter anew when it
// wakes, as `*r` written there does, and not the value of an event before them.
run!(
    on_param_deref_in_an_arm_that_slept_through_events,
    r#"{
    let mut step = 0;
    step <- select step { n if n < 30 => n + 1, _ => never() };
    let mut v = 10;
    v <- select step { 5 => 20, 12 => 30, 20 => 40, _ => never() };
    let k = select step { 3 => 1, 9 => 2, 16 => 3, 23 => 4, _ => never() };
    let mut show = false;
    show <- select step {
        7 => true, 14 => false, 18 => true, 22 => false, 25 => true, _ => never()
    };
    let r = &v;
    let direct = on k { select live(show) { true => *r, false => 0 } };
    let call = on k {
        let read = |p: &i64| *p;
        select live(show) { true => read(r), false => 0 }
    };
    let map = on k { select live(show) { true => array::map([r], |p| *p), false => [0] } };
    let at = |s: i64| s ~! (direct, call, map);
    let mut out = [];
    out <- select step { s@ 10 | s@ 19 | s@ 26 => array::push(out, at(s)), _ => never() };
    select step { 30 => out, _ => never() }
}"#,
    prints(
        "[[i64:20, i64:20, [i64:20]], [i64:30, i64:30, [i64:30]], [i64:40, i64:40, [i64:40]]]"
    )
);

// Waking an arm between two events is no call: a closure called with no argument
// writes at the events alone. A place whose key moved during the sleep is read anew
// in an arm of the block and in a lambda; the block's own read is a sample of the
// event, and stands while the whole block sleeps.
run!(
    on_param_deref_is_read_at_a_wake_between_events,
    r#"{
    let mut step = 0;
    step <- select step { n if n < 30 => n + 1, _ => never() };
    let k = select step { 3 => 1, 13 => 2, _ => never() };
    let mut show = true;
    show <- select step { 5 => false, 9 => true, 15 => false, 19 => true, _ => never() };
    let mut sel = 0;
    sel <- select step { 7 => 1, 17 => 2, _ => never() };
    let rows = [10, 20, 30];
    let place = &rows[sel];
    let direct = select show { true => on k { *place }, false => 0 };
    let call = select show {
        true => on k { let read = |p: &i64| *p; read(place) },
        false => 0
    };
    let map = on k {
        select live(show) { true => array::map([place], |p| *p)[0]$, false => 0 }
    };
    let mut n = 0;
    on k {
        let mk = |p: &mut i64| || { *p <- *p + 1; null };
        select live(show) { true => { let bump = mk(&mut n); bump() }, false => null }
    };
    let at = |s: i64| s ~! (direct, call, map, n);
    let mut out = [];
    out <- select step {
        s@ 4 | s@ 11 | s@ 14 | s@ 21 => array::push(out, at(s)),
        _ => never()
    };
    select step { 30 => out, _ => never() }
}"#,
    prints(
        "[[i64:10, i64:10, i64:10, i64:1], [i64:10, i64:20, i64:20, i64:1], [i64:20, i64:20, i64:20, i64:2], [i64:20, i64:30, i64:30, i64:2]]"
    )
);

// A collection's callback reads at every call of the lambda it is written in,
// whatever its elements do.
run!(
    on_callback_reads_at_a_call_between_events,
    r#"{
    let mut step = 0;
    step <- select step { n if n < 30 => n + 1, _ => never() };
    let save = select step { 3 => 1, 9 => 2, 16 => 3, _ => never() };
    let tick = select step { 5 => 1, 11 => 2, 13 => 3, 20 => 4, _ => never() };
    let mut name = "a";
    name <- select step { 4 => "b", 7 => "c", 12 => "d", 18 => "e", _ => never() };
    let each = |cb| array::map([&name], cb);
    let got = on save {
        let plain = |_| array::map([&name], |f| *f);
        let nested = |_| array::map([1], |_| array::map([&name], |f| *f));
        let wrapped = |_| each(|f| *f);
        let inner = |_| array::map([&name], |f| { let g = |r| *r; g(f) });
        let kept = |_| array::filter_map([&name], |f| `Keep(*f));
        let mapped = |_| map::map({"k" => &name}, |f| *f);
        (
            plain(live(tick)),
            nested(live(tick)),
            wrapped(live(tick)),
            inner(live(tick)),
            kept(live(tick)),
            mapped(live(tick)){"k"}$
        )
    };
    let mut log = [];
    log <- got ~ array::push(log, (step, got));
    select step { 30 => log, _ => never() }
}"#,
    prints(
        r#"[[i64:3, [["a"], [["a"]], ["a"], ["a"], ["a"], "a"]], [i64:5, [["b"], [["b"]], ["b"], ["b"], ["b"], "b"]], [i64:9, [["c"], [["c"]], ["c"], ["c"], ["c"], "c"]], [i64:11, [["c"], [["c"]], ["c"], ["c"], ["c"], "c"]], [i64:13, [["d"], [["d"]], ["d"], ["d"], ["d"], "d"]], [i64:16, [["d"], [["d"]], ["d"], ["d"], ["d"], "d"]], [i64:20, [["e"], [["e"]], ["e"], ["e"], ["e"], "e"]]]"#
    )
);

// All callee spellings (`array::map`, `Collection::map`, annotated fn,
// unannotated fn, labeled callback, struct field) clock `|r| *r` identically.
run!(
    rev1227_33_on_callee_forms_uniform,
    r#"{
    let mut step = 0;
    step <- select step { n if n < 25 => n + 1, _ => never() };
    let mut cell = 10;
    cell <- select step { 8 => 20, _ => never() };
    let ev = select step { 5 => 1, 15 => 2, _ => never() };
    let one = &cell;
    let typed = |f: fn(r: &i64) -> i64, x: &i64| -> i64 f(x);
    let inferred = |f: fn(r: &i64) -> i64, x: &i64| f(x);
    let label = |#f: fn(r: &i64) -> i64, x: &i64| -> i64 f(x);
    let h = { typed };
    let m = on ev { array::map([one], |r| *r) };
    let t = on ev { Collection::map([one], |r| *r) };
    let ty = on ev { typed(|r| *r, one) };
    let inf = on ev { inferred(|r| *r, one) };
    let lab = on ev { label(#f: |r| *r, one) };
    let fld = on ev { (h.typed)(|r| *r, one) };
    let cm = count(m);
    let ct = count(t);
    let cty = count(ty);
    let cinf = count(inf);
    let clab = count(lab);
    let cfld = count(fld);
    let mut at12 = never();
    at12 <- select step {
        s@ 12 => (
            s ~! m,
            s ~! t,
            s ~! ty,
            s ~! inf,
            s ~! lab,
            s ~! fld,
            s ~! cm,
            s ~! ct,
            s ~! cty,
            s ~! cinf,
            s ~! clab,
            s ~! cfld
        ),
        _ => never()
    };
    let mut at20 = never();
    at20 <- select step {
        s@ 20 => (
            s ~! m,
            s ~! t,
            s ~! ty,
            s ~! inf,
            s ~! lab,
            s ~! fld,
            s ~! cm,
            s ~! ct,
            s ~! cty,
            s ~! cinf,
            s ~! clab,
            s ~! cfld
        ),
        _ => never()
    };
    (at12, at20)
}"#,
    prints(
        r#"[[[i64:10], [i64:10], i64:10, i64:10, i64:10, i64:10, i64:1, i64:1, i64:1, i64:1, i64:1, i64:1], [[i64:20], [i64:20], i64:20, i64:20, i64:20, i64:20, i64:2, i64:2, i64:2, i64:2, i64:2, i64:2]]"#
    )
);

async fn triggerless_seq_in_on_warns(mode: Mode) -> anyhow::Result<()> {
    let (tx, _rx) = tokio::sync::mpsc::channel(32);
    let flags = mode.flags() | CFlag::WarningsAreErrors;
    let ctx = TestCtx::start(
        config(tx, &crate::TEST_REGISTER, vec![], |ctx| {
            ctx.control.set_par_mode(mode.par())
        })?
        .flags(flags),
    )
    .await?;
    for ok in [
        "{ let click = 1; on click { seq click { 1 } } }",
        "{ let click = 1; on let ev = click { seq ev { 1 } } }",
        "{ let click = 1; on click { seqq click { 1 } } }",
    ] {
        ctx.rt
            .compile(ArcStr::from(ok))
            .await
            .map_err(|e| anyhow::anyhow!("{ok}: {e:#}"))?;
    }
    for (bad, needle) in [
        ("{ let click = 1; on click { seq { 1 } } }", "write `seq click { .. }`"),
        ("{ let click = 1; on click { seq 1 { 1 } } }", "write `seq click { .. }`"),
        ("{ let click = 1; on click { seqq { 1 } } }", "write `seqq click { .. }`"),
        ("{ let click = 1; on let ev = click { seq { 1 } } }", "write `seq ev { .. }`"),
        (
            "{ let click = 1; on click { select (seq { 1 }) { 1 => 2, _ => 3 } } }",
            "write `seq click { .. }`",
        ),
        (
            "{ let click = 1; on click { select click { n if (seq { true }) => n, _ => 0 } } }",
            "write `seq click { .. }`",
        ),
    ] {
        let err = ctx.rt.compile(ArcStr::from(bad)).await.expect_err(bad);
        let msg = format!("{err:#}");
        assert!(msg.contains(needle), "{bad}: {msg}");
    }
    ctx.shutdown().await;
    Ok(())
}

modes!(triggerless_seq_in_on_warns);

async fn on_callback_program_image_round_trips(mode: Mode) -> anyhow::Result<()> {
    let program = r#"{
    let mut step = 0;
    step <- select step { n if n < 25 => n + 1, _ => never() };
    let mut cell = 10;
    cell <- select step { 8 => 20, 14 => 30, _ => never() };
    let ev = select step { 5 => 1, 16 => 2, _ => never() };
    let ask = select step { 11 => 100, 18 => 200, _ => never() };
    let one = &cell;
    let typed = |f: fn(r: &i64) -> i64, x: &i64| -> i64 f(x);
    let h = { typed };
    let mut cb: [fn(r: &i64, x: i64) -> i64, null] = null;
    let store = |f: fn(r: &i64, x: i64) -> i64| -> null { cb <- f; null };
    on ev { store(|r, x| *r + x) };
    let s = (cb$)(&cell, ask);
    let mut log_s = [];
    log_s <- ask ~ array::push(log_s, s);
    let m = on ev { array::map([one], |r| *r) };
    let t = on ev { Collection::map([one], |r| *r) };
    let fld = on ev { (h.typed)(|r| *r, one) };
    let mut zero_ev = 0;
    on ev {
        let f = || {
            let q = &cell;
            *q
        };
        zero_ev <- f()
    };
    let mut nest_ev = 0;
    on ev {
        let f = |p: &i64, q: i64| {
            let g = |x: i64| *p + q + x;
            g(1)
        };
        nest_ev <- f(live(&cell), ev)
    };
    let sel = 0;
    let cells = [cell];
    let place = on ev { array::map([&cells[sel]], |r| *r) };
    let called = on ev { let read = |r: &i64| *r; read(&cells[sel]) };
    let def_called = on ev { let f = |#d = *one, x: i64| d + x; f(live(ask)) };
    let mut log_def = [];
    log_def <- def_called ~ array::push(log_def, (step, def_called));
    let outer_ev = select step { 5 => 1, 13 => 2, _ => never() };
    let inner_ev = select step { 6 => 1, 16 => 2, _ => never() };
    let nested_foreign = on outer_ev {
        let f = |_: i64| *one;
        on inner_ev { f(0) }
    };
    let mut log_nf = [];
    log_nf <- nested_foreign ~ array::push(log_nf, (step, nested_foreign));
    let esc_same_fn = once(on ev { |p: &i64| *p + cell });
    let esc_same = esc_same_fn(ev ~ &cell);
    let mut log_esc_same = [];
    log_esc_same <- esc_same ~ array::push(log_esc_same, (step, esc_same));
    let mut p_ev = &cell;
    p_ev <- select step { 4 => &cell, 12 => &cell, _ => never() };
    let nested_live = on outer_ev {
        let q_ev = live(p_ev);
        let f = |x: i64| x + *q_ev;
        on inner_ev { f(0) }
    };
    let mut log_nl = [];
    log_nl <- nested_live ~ array::push(log_nl, (step, nested_live));
    let esc_live_fn = once(on ev { let a_live = live(cell) + 1; |x: i64| a_live + x });
    let esc_live = esc_live_fn(0);
    let mut log_el = [];
    log_el <- esc_live ~ array::push(log_el, (step, esc_live));
    let g_pure = |y: i64| y + 4;
    let f_nat = |#n = g_pure(3), x: i64| x + n;
    let nat_def = on ev { #[native] f_nat(ev) };
    let cm = count(m);
    let ct = count(t);
    let cfld = count(fld);
    let cz = count(zero_ev);
    let cnest = count(nest_ev);
    let mut at12 = never();
    at12 <- select step {
        s@ 12 => (s ~! m, s ~! t, s ~! fld, s ~! zero_ev, s ~! nest_ev, s ~! cm, s ~! ct, s ~! cfld, s ~! cz, s ~! cnest),
        _ => never()
    };
    let mut at20 = never();
    at20 <- select step {
        s@ 20 => (s ~! m, s ~! t, s ~! fld, s ~! zero_ev, s ~! nest_ev, s ~! cm, s ~! ct, s ~! cfld, s ~! cz, s ~! cnest, s ~! log_s, s ~! place, s ~! called, s ~! log_def, s ~! log_nf, s ~! log_esc_same, s ~! log_nl, s ~! log_el, s ~! nat_def),
        _ => never()
    };
    (at12, at20)
}"#;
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
        .program(Load::Text(program.into()))
        .program_image(prog_tx),
    )
    .await?;
    let image = prog_rx.await??.image;
    let _cold_prog = cold.rt.program().await?.expect("cold program");
    let cold_vals = drain_settled(&cold.rt, &mut cold_rx).await?;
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
    assert!(warm.rt.env_stats().await?.restored, "warm runtime must restore image");
    let _warm_prog = warm.rt.program().await?.expect("warm program");
    let warm_vals = drain_settled(&warm.rt, &mut warm_rx).await?;
    warm.shutdown().await;

    assert_eq!(cold_vals, warm_vals);
    assert_eq!(
        warm_vals.last().map(String::as_str),
        Some(
            "[[[i64:10], [i64:10], i64:10, i64:10, i64:12, i64:1, i64:1, i64:1, i64:2, i64:2], \
             [[i64:30], [i64:30], i64:30, i64:30, i64:33, i64:2, i64:2, i64:2, i64:3, i64:3, [i64:120, i64:230], [i64:30], i64:30, [[i64:11, i64:120], [i64:18, i64:230]], [[i64:6, i64:10], [i64:13, i64:20], [i64:16, i64:30]], [[i64:5, i64:20], [i64:9, i64:30], [i64:15, i64:40], [i64:16, i64:60]], [[i64:6, i64:10], [i64:13, i64:20], [i64:16, i64:30]], [[i64:5, i64:11], [i64:9, i64:21], [i64:15, i64:31]], i64:9]]"
        )
    );
    Ok(())
}

async fn drain_settled(
    rt: &graphix_compiler::rt::GXHandle,
    rx: &mut mpsc::Receiver<poolshark::global::GPooled<Vec<GXEvent>>>,
) -> anyhow::Result<Vec<String>> {
    let mut out = Vec::new();
    let settled = tokio::time::timeout(testing::HANG_GUARD, rt.wait_settled());
    tokio::pin!(settled);
    loop {
        tokio::select! {
            r = &mut settled => {
                r??;
                break;
            }
            batch = rx.recv() => match batch {
                None => break,
                Some(mut batch) => {
                    for e in batch.drain(..) {
                        if let GXEvent::Updated(_, v) = e {
                            out.push(testing::data(v).to_string());
                        }
                    }
                }
            }
        }
    }
    while let Ok(mut batch) = rx.try_recv() {
        for e in batch.drain(..) {
            if let GXEvent::Updated(_, v) = e {
                out.push(testing::data(v).to_string());
            }
        }
    }
    Ok(out)
}

modes!(on_callback_program_image_round_trips);

/// A module whose `x` follows what `bump` is called with.
const IMPORTED_MOD: &str = "let mut x = 0;\nlet bump = |v: i64| x <- v\n";
const IMPORTED_SIG: &str = "val x: i64;\nval bump: fn(v: i64) -> _;\n";

/// Lambdas in `on` blocks that read module items through their own `use`s,
/// each beside a clock that moves them every cycle.
const IMPORTED: &str = r#"
mod m;
let mut step = 0;
step <- select step { n if n < 8 => n + 1, _ => never() };
let mut n = 0;
n <- step * 10;
m::bump(step * 100);
let r = &n;
let mut w = 0;
w <- step;
let mut g = |v: i64| v + 1;
g <- select step { 4 => |v: i64| v + 2, _ => never() };
let sq = |v: i64| v * v;
let k = select step { 2 => step, 5 => step, _ => never() };
let plain = on k { let f = |z: i64| { let q = 0; n + z + q }; f(0) };
let name = on k { let f = |z: i64| { use self::n; let q = 0; n + z + q }; f(0) };
let renamed = on k { let f = |z: i64| { use self::n as o; let q = 0; o + z + q }; f(0) };
let globbed = on k { let f = |z: i64| { use self::*; let q = 0; n + z + q }; f(0) };
let nested = on k {
    let f = |z: i64| { use self::n as o; let g = |y: i64| o + y; let q = 0; g(z + q) };
    f(0)
};
let item = on k { let f = |z: i64| { use self::m::x; let q = 0; x + z + q }; f(0) };
let module = on k { let f = |z: i64| { use self::m as o; let q = 0; o::x + z + q }; f(0) };
let chained = on k {
    let f = |z: i64| { use self::m as o; use o::x as y; let q = 0; y + o::x + z + q };
    f(0)
};
let module_glob = on k { let f = |z: i64| { use self::m::*; let q = 0; x + z + q }; f(0) };
let shadowing = on k { let f = |n: i64| { use self::*; let q = 0; n + q }; f(1000) };
let live_import = on k { let f = |z: i64| { use self::n as o; let q = 0; live(o) + z + q }; f(0) };
let through = on k { let f = |z: i64| { use self::r as o; let q = 0; *o + z + q }; f(0) };
let written = on k { let f = |z: i64| { use self::w as o; o <- z; o }; f(100) };
let function = on k {
    let f = |z: i64| { use self::g as o; let q = 0; array::map([z + q], o) };
    f(100)
};
let native = on k {
    let f = |z: i64| { use self::sq; let q = 0; #[native] array::map([z + q, 3], sq) };
    f(2)
};
let result = (
    array::group(plain, |i, _| i == 2),
    array::group(name, |i, _| i == 2),
    array::group(renamed, |i, _| i == 2),
    array::group(globbed, |i, _| i == 2),
    array::group(nested, |i, _| i == 2),
    array::group(item, |i, _| i == 2),
    array::group(module, |i, _| i == 2),
    array::group(chained, |i, _| i == 2),
    array::group(module_glob, |i, _| i == 2),
    array::group(through, |i, _| i == 2),
    array::group(written, |i, _| i == 2),
    array::group(function, |i, _| i == 2),
    array::group(native, |i, _| i == 2),
    array::group(shadowing, |i, _| i == 2),
    once(array::group(live_import, |i, _| i == 2))
)
"#;

// A name a `use` in the block's text brings in is read as the path it names.
run!(
    a_name_a_lambda_imports_is_taken_at_the_event,
    prints(concat!(
        "[[i64:10, i64:40], [i64:10, i64:40], [i64:10, i64:40], [i64:10, i64:40], ",
        "[i64:10, i64:40], [i64:100, i64:400], [i64:100, i64:400], ",
        "[i64:200, i64:800], [i64:100, i64:400], [i64:10, i64:40], [i64:1, i64:3], ",
        "[[i64:101], [i64:102]], [[i64:4, i64:9], [i64:4, i64:9]], ",
        "[i64:10, i64:40], [i64:10, i64:20]]"
    )),
    "/test.gx" => IMPORTED,
    "/test/m.gx" => IMPORTED_MOD,
    "/test/m.gxi" => IMPORTED_SIG
);

// An import the lowering reads by its path still counts as used, and no
// other name of its statement does.
async fn an_import_a_block_samples_is_used(mode: Mode) -> anyhow::Result<()> {
    let (tx, _rx) = tokio::sync::mpsc::channel(32);
    let unused = IMPORTED
        .replace("n + z + q }; f(0) };\nlet renamed", "z + q }; f(0) };\nlet renamed");
    let one_of_two = IMPORTED.replace(
        "use self::n; let q = 0; n + z + q",
        "use self::{n, w}; let q = 0; n + z + q",
    );
    assert_ne!(unused, IMPORTED);
    assert_ne!(one_of_two, IMPORTED);
    for (program, warns) in [
        (IMPORTED, None),
        (&*unused, Some("unused import `n`")),
        (&*one_of_two, Some("unused import `w`")),
    ] {
        let files = ahash::AHashMap::from_iter(
            [
                ("/test.gx", program),
                ("/test/m.gx", IMPORTED_MOD),
                ("/test/m.gxi", IMPORTED_SIG),
            ]
            .map(|(p, c)| (Path::from(p), VfsEntry::from(ArcStr::from(c)))),
        );
        let ctx = TestCtx::start(
            config(
                tx.clone(),
                &crate::TEST_REGISTER,
                vec![VfsResolver::new(files)],
                |ctx| ctx.control.set_par_mode(mode.par()),
            )?
            .flags(mode.flags() | CFlag::WarningsAreErrors),
        )
        .await?;
        let program = Load::Text(literal!("{ mod test; test::result }"));
        let got = ctx.rt.check(program, None).await;
        match warns {
            None => drop(got?),
            Some(needle) => {
                let msg = format!("{:#}", got.expect_err("an unused import"));
                assert!(msg.contains(needle), "{msg}");
            }
        }
        ctx.shutdown().await;
    }
    Ok(())
}

modes!(an_import_a_block_samples_is_used);

/// Inner lambdas that import through an outer lambda's module alias, over
/// outer functions of the same names.
const OUTER_ALIAS: &str = r#"
mod m;
let sq = |v: i64| v + 1;
let double = |v: i64| v + 1;
let mut step = 0;
step <- select step { n if n < 2 => n + 1, _ => never() };
let result = on step {
    let f = |z: i64| {
        use self::m as o;
        let g = |q: i64| { use o::double as sq; let w = 0; array::map([q + w], sq) };
        let h = |q: i64| { use o::*; let w = 0; array::map([q + w], double) };
        (g(z), h(z))
    };
    (f(3), array::map([1], sq), array::map([1], double))
}
"#;

// An inner block's `use` resolves through the `use`s of the blocks around it.
run!(
    an_import_through_an_outer_blocks_alias_hides_the_outer_name,
    prints("[[[i64:6], [i64:6]], [i64:2], [i64:2]]"),
    "/test.gx" => OUTER_ALIAS,
    "/test/m.gx" => "let double = |v: i64| v * 2\n",
    "/test/m.gxi" => "val double: fn(v: i64) -> i64;\n"
);

/// A block reading a module item through a lambda's own `use` alias.
const IMPORTED_REF: &str = r#"
mod m;
let mut step = 0;
step <- select step { n if n < 8 => n + 1, _ => never() };
let result = on step { let f = |z: i64| { use self::m::x as o; let q = 0; o + z + q }; f(0) }
"#;

// Each reference the language server is told of is written where it says.
#[tokio::test(flavor = "current_thread")]
async fn an_imported_read_is_referenced_as_written() -> anyhow::Result<()> {
    let (tx, _rx) = mpsc::channel(32);
    let files = ahash::AHashMap::from_iter(
        [
            ("/test.gx", IMPORTED_REF),
            ("/test/m.gx", IMPORTED_MOD),
            ("/test/m.gxi", IMPORTED_SIG),
        ]
        .map(|(p, c)| (Path::from(p), VfsEntry::from(ArcStr::from(c)))),
    );
    let ctx = TestCtx::start(
        config(tx, &crate::TEST_REGISTER, vec![VfsResolver::new(files)], |_| {})?
            .lsp_mode(true),
    )
    .await?;
    let got =
        ctx.rt.check(Load::Text(literal!("{ mod test; test::result }")), None).await?;
    let mut seen = 0;
    for r in got.ide.references.iter().filter(|r| r.ori.text.contains("self::m::x as o"))
    {
        let line = r.ori.text.lines().nth(r.pos.line as usize - 1);
        let written = line.and_then(|l| l.get(r.pos.column as usize - 1..));
        let name = r.name.0.trim_start_matches('/').replace('/', "::");
        assert!(written.is_some_and(|w| w.starts_with(&name)), "{r:?}");
        seen += 1;
    }
    assert!(seen > 0);
    ctx.shutdown().await;
    Ok(())
}

run!(
    on_labeled_default_deref_is_clocked,
    r#"{
    let mut step = 0;
    step <- select step { n if n < 14 => n + 1, _ => never() };
    let mut v = 10;
    v <- select step { 4 => 20, 6 => 30, _ => never() };
    let k = select step { 2 => 1, 8 => 2, _ => never() };
    let j = select step { 3 => 1, _ => never() };
    let mut tv = 0;
    tv <- select step { 1 => 1, 5 => 2, _ => never() };
    let mut show = false;
    show <- select step { 5 => true, _ => never() };
    let r = &v;
    let direct = on k {
        let f = |#d = *r, x: i64| d + x;
        f(1)
    };
    let in_lam = on k {
        let f = |#d = *r, x: i64| d + x;
        let g = |x: i64| f(x);
        g(live(tv))
    };
    let in_arm = on k {
        let f = |#d = *r, x: i64| d + x;
        select live(show) { true => f(1), false => 0 }
    };
    let esc = once(on k { |#d = *r, x: i64| d + x });
    let esc_live = esc(1);
    let esc_in_j = on j { esc(1) };
    let mut log_direct = [];
    log_direct <- direct ~ array::push(log_direct, (step, direct));
    let mut log_lam = [];
    log_lam <- in_lam ~ array::push(log_lam, (step, in_lam));
    let mut log_esc = [];
    log_esc <- esc_live ~ array::push(log_esc, (step, esc_live));
    let mut log_j = [];
    log_j <- esc_in_j ~ array::push(log_j, (step, esc_in_j));
    let mut arm_at7 = never();
    arm_at7 <- select step { s@ 7 => s ~! in_arm, _ => never() };
    select step {
        13 => (log_direct, log_lam, arm_at7, log_esc, log_j),
        _ => never()
    }
}"#,
    prints(
        "[[[i64:2, i64:11], [i64:8, i64:31]], [[i64:2, i64:11], [i64:6, i64:22], [i64:8, i64:32]], i64:21, [[i64:2, i64:11], [i64:5, i64:21], [i64:7, i64:31], [i64:8, i64:31]], [[i64:3, i64:11], [i64:5, i64:21], [i64:7, i64:31], [i64:8, i64:31]]]"
    )
);

run!(
    on_captured_ref_lambda_follows_outer_clock_in_nested_on_seq_and_escape,
    r#"{
    let mut step = 0;
    step <- select step { n if n < 20 => n + 1, _ => never() };
    let outer = select step { 2 => 1, 6 => 2, _ => never() };
    let inner = select step { 3 => 1, 9 => 2, _ => never() };
    let mut v = 10;
    v <- select step { 5 => 20, _ => never() };
    let r = &v;
    let s = { r };
    let mut out_direct = [];
    on outer {
        let f = |_: i64| *r;
        on inner { out_direct <- array::push(out_direct, (step, inner, f(0))) }
    };
    let mut out_alias = [];
    on outer {
        let f = |_: i64| { let q = r; *q };
        on inner { out_alias <- array::push(out_alias, (step, inner, f(0))) }
    };
    let mut out_field = [];
    on outer {
        let f = |_: i64| *(s.r);
        on inner { out_field <- array::push(out_field, (step, inner, f(0))) }
    };
    let slow = |x: i64| -> i64 {
        let mut a = never();
        let mut b = never();
        let mut c = never();
        let mut d = never();
        let mut e = never();
        a <- x;
        b <- a;
        c <- b;
        d <- c;
        e <- d;
        e
    };
    let mut asked = 0;
    let ran = on outer {
        let ask = |_: i64| { let x = *r; asked <- x ~ asked + 1; slow(x) };
        seq outer { ask(0) }
    };
    let mut runs = [];
    runs <- ran ~ array::push(runs, ran);
    let mut v2 = 10;
    v2 <- select step { 4 => 20, _ => never() };
    let r2 = &v2;
    let saved = once(on outer { |_: i64| *r2 });
    let esc_val = saved(0);
    let saved_alias = once(on outer { |_: i64| { let q = r2; *q } });
    let esc_alias_val = saved_alias(0);
    let mut out_early_direct = [];
    let mut out_early_alias = [];
    let early_inner = select step { 1 => 1, 9 => 2, _ => never() };
    on outer {
        let f = |_: i64| *r;
        let g = |_: i64| { let q = r; *q };
        on early_inner {
            out_early_direct <- array::push(out_early_direct, (step, early_inner, f(0)));
            out_early_alias <- array::push(out_early_alias, (step, early_inner, g(0)))
        }
    };
    let mut log_esc = [];
    log_esc <- esc_val ~ array::push(log_esc, (step, esc_val));
    let mut log_esc_alias = [];
    log_esc_alias <- esc_alias_val ~ array::push(log_esc_alias, (step, esc_alias_val));
    select step {
        19 => (
            out_direct,
            out_alias,
            out_field,
            out_early_direct,
            out_early_alias,
            asked,
            runs,
            log_esc,
            log_esc_alias
        ),
        _ => never()
    }
}"#,
    prints(
        "[[[i64:3, i64:1, i64:20], [i64:9, i64:2, i64:20]], [[i64:3, i64:1, i64:20], [i64:9, i64:2, i64:20]], [[i64:3, i64:1, i64:20], [i64:9, i64:2, i64:20]], [[i64:1, i64:1, i64:20], [i64:9, i64:2, i64:20]], [[i64:1, i64:1, i64:20], [i64:9, i64:2, i64:20]], i64:2, [i64:10], [[i64:2, i64:10], [i64:5, i64:20], [i64:6, i64:20]], [[i64:2, i64:10], [i64:5, i64:20], [i64:6, i64:20]]]"
    )
);

run!(
    on_call_clock_propagates_through_named_helpers_and_external_hofs,
    r#"{
    let mut step = 0;
    step <- select step { n if n < 14 => n + 1, _ => never() };
    let mut v = 10;
    v <- select step { 4 => 20, _ => never() };
    let k = select step { 2 => 1, 10 => 2, _ => never() };
    let tick = select step { 2 => 1, 6 => 2, _ => never() };
    let run = |cb: fn(&i64) -> i64, p: &i64, _: i64| cb(p);
    let named = on k {
        let get = |p: &i64| *p;
        let f = |_: i64| get(&v);
        f(live(tick))
    };
    let mapped = on k {
        let get = |p: &i64| *p;
        let f = |_: i64| array::map([&v], get);
        f(live(tick))
    };
    let ext_hof = on k {
        let get = |p: &i64| *p;
        run(get, &v, live(tick))
    };
    let mut log_named = [];
    log_named <- named ~ array::push(log_named, (step, named));
    let mut log_mapped = [];
    log_mapped <- mapped ~ array::push(log_mapped, (step, mapped));
    let mut log_hof = [];
    log_hof <- ext_hof ~ array::push(log_hof, (step, ext_hof));
    select step {
        13 => (log_named, log_mapped, log_hof),
        _ => never()
    }
}"#,
    prints(
        "[[[i64:2, i64:10], [i64:6, i64:20], [i64:10, i64:20]], [[i64:2, [i64:10]], [i64:6, [i64:20]], [i64:10, [i64:20]]], [[i64:2, i64:10], [i64:6, i64:20], [i64:10, i64:20]]]"
    )
);

run!(
    on_waking_arm_borrows_and_zero_arg_calls_produce_values,
    r#"{
    let mut step = 0;
    step <- select step { n if n < 16 => n + 1, _ => never() };
    let mut v = 10;
    v <- select step { 4 => 20, 8 => 30, _ => never() };
    let rows = [v];
    let k = select step { 2 => 1, 12 => 2, _ => never() };
    let mut show = false;
    show <- select step { 5 => true, 7 => false, 9 => true, _ => never() };
    let r = &v;
    let with_row = |f: fn(&i64) -> i64| f(&v);
    let zero_let = on k {
        let f = || *r;
        select live(show) { true => { let y = f(); y }, false => 0 }
    };
    let zero_bare = on k {
        let f = || *r;
        select live(show) { true => f(), false => 0 }
    };
    let let_ref = on k {
        select live(show) { true => { let p = &v; *p }, false => 0 }
    };
    let call_ref = on k {
        let read = |p: &i64| *p;
        select live(show) { true => read(&v), false => 0 }
    };
    let call_place = on k {
        let read = |p: &i64| *p;
        select live(show) { true => read(&rows[0]), false => 0 }
    };
    let map_ref = on k {
        select live(show) { true => array::map([&v], |p| *p)[0]$, false => 0 }
    };
    let cb_only = on k {
        select live(show) { true => with_row(|p| *p), false => 0 }
    };
    let mut writes = 0;
    on k {
        let f = || *r;
        select live(show) {
            true => { let y = f(); writes <- y ~ writes + 1 },
            false => never()
        }
    };
    let snap = |s: i64| (
        s ~! zero_let,
        s ~! zero_bare,
        s ~! let_ref,
        s ~! call_ref,
        s ~! call_place,
        s ~! map_ref,
        s ~! cb_only
    );
    let mut at6 = never();
    at6 <- select step { s@ 6 => snap(s), _ => never() };
    let mut at10 = never();
    at10 <- select step { s@ 10 => snap(s), _ => never() };
    let mut at13 = never();
    at13 <- select step { s@ 13 => (snap(s), s ~! writes), _ => never() };
    select step { 15 => (at6, at10, at13), _ => never() }
}"#,
    prints(
        "[[i64:20, i64:20, i64:20, i64:20, i64:20, i64:20, i64:20], [i64:30, i64:30, i64:30, i64:30, i64:30, i64:30, i64:30], [[i64:30, i64:30, i64:30, i64:30, i64:30, i64:30, i64:30], i64:1]]"
    )
);

run!(
    on_byref_through_deref_is_clocked,
    r#"{
    let mut step = 0;
    step <- select step { n if n < 12 => n + 1, _ => never() };
    let arr = [{ x: 10 }, { x: 20 }];
    let mut idx = 0;
    idx <- select step { 5 => 1, _ => never() };
    let r = &arr[idx];
    let k = select step { 2 => 1, 8 => 2, _ => never() };
    let direct = on k {
        let read = |p: &i64| *p;
        read(&(*r).x)
    };
    let in_lam = on k {
        array::map([r], |p| {
            let read = |q: &i64| *q;
            read(&(*p).x)
        })[0]$
    };
    let mut log_direct = [];
    log_direct <- direct ~ array::push(log_direct, (step, direct));
    let mut log_lam = [];
    log_lam <- in_lam ~ array::push(log_lam, (step, in_lam));
    select step { 11 => (log_direct, log_lam), _ => never() }
}"#,
    prints("[[[i64:2, i64:10], [i64:8, i64:20]], [[i64:2, i64:10], [i64:8, i64:20]]]")
);

run!(
    on_nested_trigger_in_lambda_preserves_call_clock,
    r#"{
    let mut step = 0;
    step <- select step { n if n < 12 => n + 1, _ => never() };
    let mut v = 10;
    v <- select step { 4 => 20, _ => never() };
    let r = &v;
    let outer = select step { 2 => 1, 8 => 2, _ => never() };
    let tick = select step { 2 => 1, 6 => 2, _ => never() };
    let out = on outer {
        let read = |_: i64| *r;
        let f = |_: i64| on let x = read(0) { x };
        f(live(tick))
    };
    let mut log = [];
    log <- out ~ array::push(log, (step, out));
    select step { 11 => log, _ => never() }
}"#,
    prints("[[i64:2, i64:10], [i64:6, i64:20], [i64:8, i64:20]]")
);

run!(
    on_mut_lambda_binding_is_not_standing,
    r#"{
    let mut step = 0;
    step <- select step { n if n < 12 => n + 1, _ => never() };
    let k = select step { 2 => 1, 8 => 2, _ => never() };
    let sw = select step { 5 => null, _ => never() };
    let mut out: fn(i64) -> i64 = |x: i64| x;
    on k {
        let mut f = |x: i64| x + 1;
        f <- live(sw) ~ |x: i64| x + 10;
        out <- f
    };
    let mut at4 = never();
    at4 <- select step { s@ 4 => s ~! out(1), _ => never() };
    let mut at7 = never();
    at7 <- select step { s@ 7 => s ~! out(1), _ => never() };
    let mut at10 = never();
    at10 <- select step { s@ 10 => s ~! out(1), _ => never() };
    select step { 11 => (at4, at7, at10), _ => never() }
}"#,
    prints("[i64:2, i64:11, i64:2]")
);

run!(
    on_escaped_lambda_local_ref_alias_fires_like_formal,
    r#"{
    let mut step = 0;
    step <- select step { n if n < 14 => n + 1, _ => never() };
    let mut v = 10;
    v <- select step { 5 => 20, _ => never() };
    let r = &v;
    let refs = [&v];
    let k = select step { 2 => 1, 9 => 2, _ => never() };
    let tick = select step { 3 => 1, 7 => 2, 11 => 3, _ => never() };
    let pack = on k {
        let qr = r;
        let qv = &v;
        (
            |p: &i64| *p,
            |p: &i64| { let q = p; *q },
            |p: &i64, b: bool| { let q = select b { true => p, false => &v }; *q },
            |i: i64| *(refs[i]$),
            |_: i64| *qr,
            |_: i64| *qv
        )
    };
    let f1 = once(pack.0);
    let f2 = once(pack.1);
    let f3 = once(pack.2);
    let f4 = once(pack.3);
    let f5 = once(pack.4);
    let f6 = once(pack.5);
    let o1 = f1(tick ~ &v);
    let o2 = f2(tick ~ &v);
    let o3 = f3(tick ~ &v, true);
    let o4 = f4(tick ~ 0);
    let o5 = f5(0);
    let o6 = f6(0);
    let mut l1 = [];
    l1 <- o1 ~ array::push(l1, (step, o1));
    let mut l2 = [];
    l2 <- o2 ~ array::push(l2, (step, o2));
    let mut l3 = [];
    l3 <- o3 ~ array::push(l3, (step, o3));
    let mut l4 = [];
    l4 <- o4 ~ array::push(l4, (step, o4));
    let mut l5 = [];
    l5 <- o5 ~ array::push(l5, (step, o5));
    let mut l6 = [];
    l6 <- o6 ~ array::push(l6, (step, o6));
    select step { 13 => (l1, l2, l3, l4, l5, l6), _ => never() }
}"#,
    prints(
        "[[[i64:3, i64:10], [i64:6, i64:20], [i64:7, i64:20], [i64:11, i64:20]], [[i64:3, i64:10], [i64:6, i64:20], [i64:7, i64:20], [i64:11, i64:20]], [[i64:3, i64:10], [i64:6, i64:20], [i64:7, i64:20], [i64:11, i64:20]], [[i64:3, i64:10], [i64:6, i64:20], [i64:7, i64:20], [i64:9, i64:20], [i64:11, i64:20]], [[i64:2, i64:10], [i64:6, i64:20], [i64:9, i64:20]], [[i64:2, i64:10], [i64:6, i64:20], [i64:9, i64:20]]]"
    )
);

run!(
    on_moving_ref_aliases_follow_outer_clock_in_nested_on_and_seq,
    r#"{
    let mut step = 0;
    step <- select step { n if n < 15 => n + 1, _ => never() };
    let rows = [10, 20, 30];
    let mut idx = 0;
    idx <- select step { 4 => 1, _ => never() };
    let r = &rows[idx];
    let v1 = 10;
    let v2 = 20;
    let v3 = 30;
    let mut refs = [&v1, &v2];
    refs <- select step { 4 => [&v2, &v3], _ => never() };
    let outer = select step { 2 => 1, 6 => 2, 10 => 3, _ => never() };
    let inner = select step { 2 => 1, 10 => 2, _ => never() };
    let mut tick_i = 0;
    tick_i <- select step { 6 => 1, _ => never() };
    let done_ev = select step { 12 => 1, _ => never() };
    let mut log_direct = [];
    let mut log_alias = [];
    let mut log_place = [];
    let mut log_struct = [];
    let mut log_lam_alias = [];
    let mut log_lam_place = [];
    let mut log_indexed = [];
    let mut log_indexed_alias = [];
    let mut log_indexed_live = [];
    on outer {
        let q = r;
        let p = &rows[idx];
        let s = { r };
        let r2 = refs;
        let f_direct = |_: i64| *r;
        let f_alias = |_: i64| *q;
        let f_place = |_: i64| *p;
        let f_struct = |_: i64| *(s.r);
        let f_lam_alias = |_: i64| { let lq = r; *lq };
        let f_lam_place = |_: i64| { let lp = &rows[idx]; *lp };
        let f_indexed = |i: i64| *(refs[i]$);
        let f_indexed_alias = |i: i64| *(r2[i]$);
        on inner {
            log_direct <- array::push(log_direct, (step, f_direct(0)));
            log_alias <- array::push(log_alias, (step, f_alias(0)));
            log_place <- array::push(log_place, (step, f_place(0)));
            log_struct <- array::push(log_struct, (step, f_struct(0)));
            log_lam_alias <- array::push(log_lam_alias, (step, f_lam_alias(0)));
            log_lam_place <- array::push(log_lam_place, (step, f_lam_place(0)));
            log_indexed <- array::push(log_indexed, (step, f_indexed(0)));
            log_indexed_alias <- array::push(log_indexed_alias, (step, f_indexed_alias(0)));
            let live_out = f_indexed_alias(live(tick_i));
            log_indexed_live <- live_out ~ array::push(live(log_indexed_live), (live(step), live_out));
            0
        }
    };
    let mut asked_direct = 0;
    let mut asked_alias = 0;
    let mut asked_place = 0;
    let mut asked_lam_alias = 0;
    let mut asked_indexed = 0;
    let seq_res = on outer {
        let q = r;
        let p = &rows[idx];
        let r2 = refs;
        let ask_d = |_: i64| {
            let x = *r;
            asked_direct <- x ~ asked_direct + 1;
            live(done_ev) ~ x
        };
        let ask_a = |_: i64| {
            let x = *q;
            asked_alias <- x ~ asked_alias + 1;
            live(done_ev) ~ x
        };
        let ask_p = |_: i64| {
            let x = *p;
            asked_place <- x ~ asked_place + 1;
            live(done_ev) ~ x
        };
        let ask_la = |_: i64| {
            let lq = r;
            let x = *lq;
            asked_lam_alias <- x ~ asked_lam_alias + 1;
            live(done_ev) ~ x
        };
        let ask_idx = |i: i64| {
            let x = *(r2[i]$);
            asked_indexed <- x ~ asked_indexed + 1;
            live(done_ev) ~ x
        };
        (
            seq outer { ask_d(0) },
            seq outer { ask_a(0) },
            seq outer { ask_p(0) },
            seq outer { ask_la(0) },
            seq outer { ask_idx(0) }
        )
    };
    select step {
        14 => (
            log_direct,
            log_alias,
            log_place,
            log_struct,
            log_lam_alias,
            log_lam_place,
            log_indexed,
            log_indexed_alias,
            log_indexed_live,
            asked_direct,
            asked_alias,
            asked_place,
            asked_lam_alias,
            asked_indexed,
            seq_res
        ),
        _ => never()
    }
}"#,
    prints(
        "[[[i64:2, i64:20], [i64:10, i64:20]], [[i64:2, i64:20], [i64:10, i64:20]], [[i64:2, i64:20], [i64:10, i64:20]], [[i64:2, i64:20], [i64:10, i64:20]], [[i64:2, i64:20], [i64:10, i64:20]], [[i64:2, i64:20], [i64:10, i64:20]], [[i64:2, i64:20], [i64:10, i64:20]], [[i64:2, i64:20], [i64:10, i64:20]], [[i64:2, i64:10], [i64:6, i64:20], [i64:7, i64:30], [i64:10, i64:30]], i64:3, i64:3, i64:2, i64:3, i64:3, [i64:20, i64:20, i64:20, i64:20, i64:20]]"
    )
);

run!(
    on_reinvoked_zero_arg_lambda_refreshes_on_call,
    r#"{
    let mut step = 0;
    step <- select step { n if n < 10 => n + 1, _ => never() };
    let mut v = 10;
    v <- select step { 4 => 20, _ => never() };
    let k = select step { 2 => 1, 8 => 2, _ => never() };
    let sw = select step { 6 => null, _ => never() };
    let out = on k {
        let g = || *(&v);
        let mut cur = g;
        cur <- live(sw) ~ g;
        live(cur)()
    };
    let nested = on k {
        let g = || {
            let m = |x: i64| *(&v) + x;
            m(1)
        };
        let mut cur = g;
        cur <- live(sw) ~ g;
        live(cur)()
    };
    let in_lam = on k {
        let g = || *(&v);
        let h = |_: i64| {
            let mut cur = g;
            cur <- live(sw) ~ g;
            cur()
        };
        h(0)
    };
    let mut log_out = [];
    log_out <- out ~ array::push(log_out, (step, out));
    let mut log_nested = [];
    log_nested <- nested ~ array::push(log_nested, (step, nested));
    let mut log_in_lam = [];
    log_in_lam <- in_lam ~ array::push(log_in_lam, (step, in_lam));
    select step { 10 => (log_out, log_nested, log_in_lam), _ => never() }
}"#,
    prints(
        "[[[i64:2, i64:10], [i64:7, i64:20], [i64:8, i64:20]], [[i64:2, i64:11], [i64:7, i64:21], [i64:8, i64:21]], [[i64:2, i64:10], [i64:7, i64:20], [i64:8, i64:20]]]"
    )
);

run!(
    rev1229_07_on_zero_arg_call_in_arm_acts_once_per_event,
    r#"{
    let mut step = 0;
    step <- select step { n if n < 16 => n + 1, _ => never() };
    let mut a = 10;
    a <- select step { 4 => 20, 7 => 30, _ => never() };
    let b = 1;
    let total = || a + b;
    let key = select step { 2 => `Save, 10 => `Save, _ => never() };
    let mut saved_arm = never();
    let mut saved_top = never();
    on key { select key { `Save => saved_arm <- total() } };
    on key { saved_top <- total() };
    let mut arm_log = [];
    arm_log <- saved_arm ~ array::push(arm_log, (step, saved_arm));
    let mut top_log = [];
    top_log <- saved_top ~ array::push(top_log, (step, saved_top));
    let mut n = 0;
    let next = || n + 1;
    on key { select key { `Save => n <- next() } };
    let mut text = 0;
    text <- select step { 4 => 1, 6 => 2, 13 => 3, _ => never() };
    let doc = || text * 10;
    let mut stored = 0;
    let store = |_: i64, d: i64| stored <- d ~ stored + 1;
    on key { select key { `Save => store(1, doc()) } };
    let mut show = false;
    show <- select step { 6 => true, 8 => false, 12 => true, _ => never() };
    let mut wake_writes = 0;
    let wake_val = on key {
        select live(show) {
            true => {
                let y = total();
                wake_writes <- y ~ wake_writes + 1;
                y
            },
            false => 0
        }
    };
    let mut at7 = never();
    at7 <- select step { s@ 7 => s ~! (wake_val, wake_writes), _ => never() };
    let mut at14 = never();
    at14 <- select step { s@ 14 => s ~! (wake_val, wake_writes), _ => never() };
    select step { 15 => (arm_log, top_log, n, stored, at7, at14), _ => never() }
}"#,
    prints(
        "[[[i64:3, i64:11], [i64:11, i64:31]], [[i64:3, i64:11], [i64:11, i64:31]], i64:2, i64:2, [i64:21, i64:0], [i64:31, i64:0]]"
    )
);

run!(
    rev1229_08_on_late_and_refired_refs_and_nested_mut_and_escape_uniform,
    r#"{
    let mut step = 0;
    step <- select step { n if n < 18 => n + 1, _ => never() };
    let mut v = 10;
    v <- select step { 4 => 20, 8 => 30, _ => never() };
    let k = select step { 2 => 0, 12 => 1, _ => never() };
    let xs = [2, 2];
    let recs = [v, v];
    let r = &v;
    let find = |x: i64| -> i64 { let mut a = never(); let mut b = never(); a <- x; b <- a; b };
    let late = |p: &i64| -> &i64 { let mut a = never(); let mut b = never(); a <- p; b <- a; b };
    let rows = on k { let i = find(k); let p = &recs[i]; array::map(xs, |x| x + *p) };
    let arm_late = on k { let q = late(r); select 1 { 1 => *q, _ => 0 } };
    let lam_late = on k { let f = |_: i64| { let q = late(r); *q }; f(0) };
    let named_late = on k { let read = |p: &i64| *p; read(late(r)) };
    let tick = select step { 4 => 1, 7 => 2, 10 => 3, _ => never() };
    let k1 = select step { 2 => 1, _ => never() };
    let arm_rf = on k1 { let q = live(tick) ~ &v; select 1 { 1 => *q, _ => 0 } };
    let lam_rf = on k1 { let f = |_: i64| { let q = live(tick) ~ &v; *q }; f(0) };
    let named_rf = on k1 { let read = |p: &i64| *p; read(live(tick) ~ &v) };
    let mut idx = 0;
    idx <- select step { 5 => 1, _ => never() };
    let imm_rows = [1000, 2000];
    let mut mut_rows = [1000, 2000];
    let ko = select step { 2 => 1, 8 => 2, _ => never() };
    let ki = select step { 3 => 1, 11 => 2, _ => never() };
    let nested_imm = on ko { let f = |_: i64| *(&imm_rows[idx]); on ki { f(0) } };
    let nested_mut = on ko { let f = |_: i64| *(&mut_rows[idx]); on ki { f(0) } };
    let nested_lam = on ko {
        let f = |_: i64| { let h = |_: i64| *(&mut_rows[idx]); h(0) };
        on ki { f(0) }
    };
    let sv = 10;
    let sr = &sv;
    let srefs = [&sv];
    let ke = select step { 2 => 1, 9 => 2, _ => never() };
    let esc_plain = once(on ke { |_: i64| *sr })(0);
    let esc_idx = once(on ke { |i: i64| *(srefs[i]$) })(0);
    let esc_const = once(on ke { |_: i64| *(srefs[0]$) })(0);
    let log = |x| { let mut l = []; l <- x ~ array::push(l, (step, x)); l };
    let l_rows = log(rows);
    let l_arm_late = log(arm_late);
    let l_lam_late = log(lam_late);
    let l_named_late = log(named_late);
    let l_arm_rf = log(arm_rf);
    let l_lam_rf = log(lam_rf);
    let l_named_rf = log(named_rf);
    let l_imm = log(nested_imm);
    let l_mut = log(nested_mut);
    let l_nlam = log(nested_lam);
    let l_ep = log(esc_plain);
    let l_ei = log(esc_idx);
    let l_ec = log(esc_const);
    select step {
        17 => (
            l_rows,
            l_arm_late,
            l_lam_late,
            l_named_late,
            l_arm_rf,
            l_lam_rf,
            l_named_rf,
            l_imm,
            l_mut,
            l_nlam,
            l_ep,
            l_ei,
            l_ec
        ),
        _ => never()
    }
}"#,
    prints(
        "[[[i64:4, [i64:12, i64:12]], [i64:12, [i64:32, i64:32]], [i64:14, [i64:32, i64:32]]], [[i64:4, i64:10], [i64:12, i64:30], [i64:14, i64:30]], [[i64:4, i64:10], [i64:12, i64:30], [i64:14, i64:30]], [[i64:4, i64:10], [i64:12, i64:30], [i64:14, i64:30]], [[i64:4, i64:10], [i64:7, i64:20], [i64:10, i64:30]], [[i64:4, i64:10], [i64:7, i64:20], [i64:10, i64:30]], [[i64:4, i64:10], [i64:7, i64:20], [i64:10, i64:30]], [[i64:3, i64:1000], [i64:8, i64:2000], [i64:11, i64:2000]], [[i64:3, i64:1000], [i64:8, i64:2000], [i64:11, i64:2000]], [[i64:3, i64:1000], [i64:8, i64:2000], [i64:11, i64:2000]], [[i64:2, i64:10], [i64:9, i64:10]], [[i64:2, i64:10], [i64:9, i64:10]], [[i64:2, i64:10], [i64:9, i64:10]]]"
    )
);

run!(
    rev1229_09_on_labeled_default_reads_at_call,
    r#"{
    let mut step = 0;
    step <- select step { n if n < 14 => n + 1, _ => never() };
    let mut v = 10;
    v <- select step { 4 => 20, _ => never() };
    let r = &v;
    let k = select step { 2 => 1, _ => never() };
    let j = select step { 3 => 1, 8 => 2, _ => never() };
    let sw = select step { 7 => null, _ => never() };
    let direct = on k { let f = |#d = *r, x: i64| d + x; f(live(j)) };
    let body = on k { let f = |x: i64| *r + x; f(live(j)) };
    let wrapped = on k { let f = |#d = *r, x: i64| d + x; let g = |x: i64| f(x); g(live(j)) };
    let const_wrap = on k { let f = |#d = *r, x: i64| d + x; let g = |_: i64| f(1); g(live(j)) };
    let helper_def = on k {
        let read = |p: &i64| *p;
        let f = |#d = read(r), x: i64| d + x;
        f(live(j))
    };
    let reinvoked = on k {
        let f = |#d = *r, x: i64| d + x;
        let mut cur = f;
        cur <- live(sw) ~ f;
        live(cur)(1)
    };
    let k2 = select step { 2 => 1, 6 => 2, _ => never() };
    let nested = on k2 {
        let f = |#d = *r, x: i64| d + x;
        on j { f(j) }
    };
    let log = |x| { let mut l = []; l <- x ~ array::push(l, (step, x)); l };
    let l0 = log(direct);
    let l1 = log(body);
    let l2 = log(wrapped);
    let l3 = log(const_wrap);
    let l4 = log(helper_def);
    let l5 = log(reinvoked);
    let l6 = log(nested);
    select step { 13 => (l0, l1, l2, l3, l4, l5, l6), _ => never() }
}"#,
    prints(
        "[[[i64:3, i64:11], [i64:8, i64:22]], [[i64:3, i64:11], [i64:8, i64:22]], [[i64:3, i64:11], [i64:8, i64:22]], [[i64:2, i64:11], [i64:3, i64:11], [i64:8, i64:21]], [[i64:3, i64:11], [i64:8, i64:22]], [[i64:2, i64:11], [i64:8, i64:21]], [[i64:3, i64:11], [i64:6, i64:21], [i64:8, i64:22]]]"
    )
);

run!(
    rev1229_11_on_reinvoked_any_arity_refreshes_on_call,
    r#"{
    let mut step = 0;
    step <- select step { n if n < 14 => n + 1, _ => never() };
    let mut v = 10;
    v <- select step { 4 => 20, _ => never() };
    let k = select step { 2 => 1, _ => never() };
    let sw = select step { 6 => null, _ => never() };
    let zero = on k { let g = || *(&v); let mut cur = g; cur <- live(sw) ~ g; live(cur)() };
    let one = on k { let g = |_: i64| *(&v); let mut cur = g; cur <- live(sw) ~ g; live(cur)(0) };
    let two = on k { let g = |_: i64, _: i64| *(&v); let mut cur = g; cur <- live(sw) ~ g; live(cur)(0, 1) };
    let nested = on k { let g = |_: i64| { let m = || *(&v); m() }; let mut cur = g; cur <- live(sw) ~ g; live(cur)(0) };
    let log = |x| { let mut l = []; l <- x ~ array::push(l, (step, x)); l };
    let l0 = log(zero);
    let l1 = log(one);
    let l2 = log(two);
    let l3 = log(nested);
    select step { 13 => (l0, l1, l2, l3), _ => never() }
}"#,
    prints(
        "[[[i64:2, i64:10], [i64:7, i64:20]], [[i64:2, i64:10], [i64:7, i64:20]], [[i64:2, i64:10], [i64:7, i64:20]], [[i64:2, i64:10], [i64:7, i64:20]]]"
    )
);

run!(
    rev1229_07_on_zero_arg_call_as_arm_value,
    r#"{
    let mut step = 0;
    step <- select step { n if n < 40 => n + 1, _ => never() };
    let key = select step { 2 => `Inc, 10 => `Dec, 20 => `Inc, _ => never() };
    let mut a = 0;
    let na = || a + 1;
    let pa = || a - 1;
    on key { select key { `Inc => a <- na(), `Dec => a <- pa() } };
    let mut b = 0;
    let nb = || b + 1;
    let pb = || b - 1;
    on key { b <- select key { `Inc => nb(), `Dec => pb() } };
    let mut v = 10;
    v <- select step { 4 => 20, 14 => 30, _ => never() };
    let total = || v + 1;
    let mut show = false;
    show <- select step { 6 => true, 8 => false, 16 => true, _ => never() };
    let wake_val = on key { select live(show) { true => total(), false => 0 } };
    let mut wake_log = [];
    wake_log <- wake_val ~ array::push(wake_log, (step, wake_val));
    select step { 39 => (a, b, wake_log), _ => never() }
}"#,
    prints(
        "[i64:1, i64:1, [[i64:0, i64:0], [i64:7, i64:21], [i64:9, i64:0], [i64:17, i64:31], [i64:20, i64:31]]]"
    )
);

run!(
    rev1230_04_escaped_lambda_keeps_calls_in_defining_event_cycle,
    r#"{
    let mut step = 0;
    step <- select step { n if n < 22 => n + 1, _ => never() };
    let open = select step { 2 => "a", 9 => "b", 16 => "c", _ => never() };
    let click = select step { 5 => 1, 9 => 2, 12 => 3, _ => never() };
    let mut text = "a";
    text <- select step { 7 => "b", 14 => "c", _ => never() };
    let mut l_load = [];
    let mut l_save = [];
    let mut l_plain = [];
    let load = on open { |doc: &string| l_load <- *doc ~ array::push(l_load, (step, *doc)) };
    load(open ~ &text);
    let save = once(on open { |doc: &string| *doc });
    let got_save = save(click ~ &text);
    l_save <- got_save ~ array::push(l_save, (step, got_save));
    let plain = |doc: &string| *doc;
    let got_plain = plain(click ~ &text);
    l_plain <- got_plain ~ array::push(l_plain, (step, got_plain));
    let mut v = 10;
    v <- select step { 4 => 20, _ => never() };
    let r = &v;
    let refs = [&v];
    let k = select step { 2 => 1, 9 => 2, _ => never() };
    let j = select step { 6 => 1, 11 => 2, _ => never() };
    let rd_esc = once(on k { |p: &i64| *p });
    let rd_plain = |p: &i64| *p;
    let idx_esc = once(on k { |i: i64| *(refs[i]$) });
    let idx_plain = |i: i64| *(refs[i]$);
    let o_esc = rd_esc(k ~ r);
    let o_plain = rd_plain(k ~ r);
    let o_esc2 = rd_esc(any(k, j) ~ r);
    let o_plain2 = rd_plain(any(k, j) ~ r);
    let o_idx_called = idx_esc(k ~ 0);
    let o_idx_plain = idx_plain(k ~ 0);
    let sv = 10;
    let sr = &sv;
    let srefs = [&sv];
    let s_plain = once(on k { |_: i64| *sr })(0);
    let s_idx = once(on k { |i: i64| *(srefs[i]$) })(0);
    let s_const = once(on k { |_: i64| *(srefs[0]$) })(0);
    let s_val = once(on k { |_: i64| sv })(0);
    let log = |x| { let mut l = []; l <- x ~ array::push(l, (step, x)); l };
    let le = log(o_esc);
    let lp = log(o_plain);
    let le2 = log(o_esc2);
    let lp2 = log(o_plain2);
    let lic = log(o_idx_called);
    let lip = log(o_idx_plain);
    let l_sp = log(s_plain);
    let l_si = log(s_idx);
    let l_sc = log(s_const);
    let l_sv = log(s_val);
    select step {
        21 => (l_load, l_save, l_plain, le, lp, le2, lp2, lic, lip, l_sp, l_si, l_sc, l_sv),
        _ => never()
    }
}"#,
    prints(
        "[[[i64:2, \"b\"], [i64:9, \"c\"], [i64:16, \"c\"]], \
          [[i64:5, \"a\"], [i64:8, \"b\"], [i64:9, \"b\"], [i64:12, \"b\"], [i64:15, \"c\"]], \
          [[i64:5, \"a\"], [i64:8, \"b\"], [i64:9, \"b\"], [i64:12, \"b\"], [i64:15, \"c\"]], \
          [[i64:2, i64:10], [i64:5, i64:20], [i64:9, i64:20]], \
          [[i64:2, i64:10], [i64:5, i64:20], [i64:9, i64:20]], \
          [[i64:2, i64:10], [i64:5, i64:20], [i64:6, i64:20], [i64:9, i64:20], [i64:11, i64:20]], \
          [[i64:2, i64:10], [i64:5, i64:20], [i64:6, i64:20], [i64:9, i64:20], [i64:11, i64:20]], \
          [[i64:2, i64:10], [i64:5, i64:20], [i64:9, i64:20]], \
          [[i64:2, i64:10], [i64:5, i64:20], [i64:9, i64:20]], \
          [[i64:2, i64:10], [i64:9, i64:10]], [[i64:2, i64:10], [i64:9, i64:10]], [[i64:2, i64:10], [i64:9, i64:10]], [[i64:2, i64:10], [i64:9, i64:10]]]"
    )
);

run!(
    rev1230_11_live_reference_in_outer_lambda_in_nested_on,
    r#"{
    let mut step = 0;
    step <- select step { n if n < 16 => n + 1, _ => never() };
    let mut a = 10;
    let mut b = 100;
    let k = select step { 2 => 1, 9 => 2, _ => never() };
    let j = select step { 3 => 1, 12 => 2, _ => never() };
    let mut p = &a;
    p <- select step { 5 => &b, 8 => &a, 10 => &b, _ => never() };
    let o_outer = on k { let f = |x: i64| x + *(live(p)); on j { f(0) } };
    let o_named = on k { let q = live(p); let f = |x: i64| x + *q; on j { f(0) } };
    let o_formal = on k { let f = |q: &i64, x: i64| x + *q; on j { f(live(p), 0) } };
    let o_inner = on k { on j { let f = |x: i64| x + *(live(p)); f(0) } };
    let log = |x| { let mut l = []; l <- x ~ array::push(l, (step, x)); l };
    let l_outer = log(o_outer);
    let l_named = log(o_named);
    let l_formal = log(o_formal);
    let l_inner = log(o_inner);
    select step { 15 => (l_outer, l_named, l_formal, l_inner), _ => never() }
}"#,
    prints(
        "[[[i64:3, i64:10], [i64:6, i64:100], [i64:9, i64:10], [i64:11, i64:100], [i64:12, i64:100]], \
          [[i64:3, i64:10], [i64:6, i64:100], [i64:9, i64:10], [i64:11, i64:100], [i64:12, i64:100]], \
          [[i64:3, i64:10], [i64:6, i64:100], [i64:9, i64:10], [i64:11, i64:100], [i64:12, i64:100]], \
          [[i64:3, i64:10], [i64:6, i64:100], [i64:9, i64:10], [i64:11, i64:100], [i64:12, i64:100]]]"
    )
);

run!(
    rev1230_04_escaped_live_mut_and_factory_locals_stay_live,
    r#"{
    let mut step = 0;
    step <- select step { n if n < 14 => n + 1, _ => never() };
    let mut v = 10;
    v <- select step { 5 => 20, 8 => 30, _ => never() };
    let k = select step { 2 => 1, _ => never() };
    let k2 = select step { 2 => 1, 10 => 2, _ => never() };
    let f_live = once(on k { let a = live(v) + 1; |x: i64| a + x });
    let r_live = f_live(0);
    let f_mut = once(on k {
        let mut st = 0;
        st <- live(v);
        let y = st + 1;
        |x: i64| y + x
    });
    let r_mut = f_mut(0);
    let f_factory_val = once(on k {
        let make = |x: i64| { let local_y = x + 1; |b: i64| local_y + b };
        make(live(v))
    });
    let r_factory_val = f_factory_val(100);
    let f_factory_ref = once(on k2 {
        let make = |r: &i64| { let local_y = *r + 1; |b: i64| local_y + b };
        make(live(&v))
    });
    let r_factory_ref = f_factory_ref(100);
    let f_factory_refire = once(on k {
        let make = |r: &i64| { let local_y = *r + 1; |b: i64| local_y + b };
        make(live(v) ~ &v)
    });
    let r_factory_refire = f_factory_refire(100);
    let log = |x| { let mut l = []; l <- x ~ array::push(l, (step, x)); l };
    let l_live = log(r_live);
    let l_mut = log(r_mut);
    let l_fv = log(r_factory_val);
    let l_fr = log(r_factory_ref);
    let l_ff = log(r_factory_refire);
    select step { 13 => (l_live, l_mut, l_fv, l_fr, l_ff), _ => never() }
}"#,
    prints(
        "[[[i64:2, i64:11], [i64:6, i64:21], [i64:9, i64:31]], \
          [[i64:2, i64:1], [i64:7, i64:21], [i64:10, i64:31]], \
          [[i64:0, i64:111], [i64:6, i64:121], [i64:9, i64:131]], \
          [[i64:2, i64:111], [i64:10, i64:131]], \
          [[i64:2, i64:111], [i64:6, i64:121], [i64:9, i64:131]]]"
    )
);

run!(
    rev1230_12_non_deref_call_defaults_stay_native,
    r#"{
    let mut step = 0;
    step <- select step { n if n < 12 => n + 1, _ => never() };
    let k = select step { 2 => 1, 9 => 2, _ => never() };
    let mut v = 5;
    v <- select step { 5 => 2, _ => never() };
    let xs = [1, 2, 3, 4];
    let g = |y: i64| y + 4;
    let h = |y: i64| g(y);
    let f_call = |#n = g(3), x: i64| x + n;
    let f_trans = |#n = h(3), x: i64| x + n;
    let f_min = |#n = min(v, 3), x: i64| x + n;
    let f_alen = |#n = array::len(xs), x: i64| x + n;
    let f_slen = |#n = str::len("abc"), x: i64| x + n;
    let a = on k { #[native] f_call(k) };
    let b = on k { #[native] f_trans(k) };
    let c = on k { #[native] f_min(k) };
    let d = on k { #[native] f_alen(k) };
    let e = on k { #[native] f_slen(k) };
    let folded = on k { #[native] array::fold(xs, 0, |acc, x| acc + f_call(x)) };
    let log = |x| { let mut l = []; l <- x ~ array::push(l, (step, x)); l };
    let la = log(a);
    let lb = log(b);
    let lc = log(c);
    let ld = log(d);
    let le = log(e);
    let lf = log(folded);
    select step { 11 => (la, lb, lc, ld, le, lf), _ => never() }
}"#,
    prints(
        "[[[i64:2, i64:8], [i64:9, i64:9]], \
          [[i64:2, i64:8], [i64:9, i64:9]], \
          [[i64:2, i64:4], [i64:6, i64:3], [i64:9, i64:4]], \
          [[i64:2, i64:5], [i64:9, i64:6]], \
          [[i64:2, i64:4], [i64:9, i64:5]], \
          [[i64:2, i64:38], [i64:9, i64:38]]]"
    )
);

run!(
    rev1230_13_woken_arm_indexed_place_does_not_fire_on_root,
    r#"{
    let mut step = 0;
    step <- select step { n if n < 24 => n + 1, _ => never() };
    let mut rows: Array<string> = [];
    rows <- select step { 7 => ["ant", "bat", "cat"], _ => never() };
    let sel = 2;
    let open = select step { 2 => 1, 18 => 2, _ => never() };
    let mut picked_ref = "none";
    let mut picked_val = "none";
    let mut picked_deref = "none";
    let mut picked_idx = "none";
    let rrows = &rows;
    let mut live_sel = 0;
    live_sel <- select step { 7 => 1, _ => never() };
    on open {
        select live(array::len(rows)) {
            0 => never(),
            _ => {
                let row = &rows[sel];
                picked_ref <- "[*row]!"
            }
        }
    };
    on open {
        select live(array::len(rows)) {
            0 => never(),
            _ => picked_val <- "[rows[sel]$]!"
        }
    };
    on open {
        select live(array::len(rows)) {
            0 => never(),
            _ => {
                let row = &(*rrows)[sel];
                picked_deref <- "[*row]!"
            }
        }
    };
    on open {
        select live(array::len(rows)) {
            0 => never(),
            _ => {
                let row = &rows[live(live_sel)];
                picked_idx <- "[*row]!"
            }
        }
    };
    let log = |x| { let mut l = []; l <- x ~ array::push(l, (step, x)); l };
    let lr = log(picked_ref);
    let lv = log(picked_val);
    let ld = log(picked_deref);
    let li = log(picked_idx);
    select step { 23 => (lr, lv, ld, li), _ => never() }
}"#,
    prints(
        "[[[i64:0, \"none\"], [i64:19, \"cat!\"]], \
          [[i64:0, \"none\"], [i64:19, \"cat!\"]], \
          [[i64:0, \"none\"], [i64:19, \"cat!\"]], \
          [[i64:0, \"none\"], [i64:9, \"bat!\"], [i64:19, \"bat!\"]]]"
    )
);

run!(
    rev1231_04_on_lambda_captures_stay_live_in_seq_loops_and_native,
    r#"{
    let mut step = 0;
    step <- select step { n if n < 50 => n + 1, _ => never() };
    let open = select step { 5 => 1, 15 => 2, 25 => 3, _ => never() };
    let mut zero = [];
    on open { let d = open * 10; let total = || d; seq open { let r = total(); zero <- array::push(zero, (open, r)) } };
    let mut ignored = [];
    on open { let d = open * 10; let total = |_| d; seq open { let r = total(open); ignored <- array::push(ignored, (open, r)) } };
    let mut queued = [];
    on open { let d = open * 10; let total = || d; seqq open { let r = total(); queued <- array::push(queued, (open, r)) } };
    let mut helper = [];
    let run_it = |ev, act: fn() -> i64| seqq ev { let r = act(); (ev, r) };
    let ran = on open { let d = open * 10; run_it(open, || d) };
    helper <- ran ~ array::push(helper, ran);
    let mut made = [];
    on open { let d = open * 10; let mk = |z| |y| y + z; let f = |x| { let add = mk(d); add(x) }; seq open { let r = f(open); made <- array::push(made, (open, r)) } };
    let mut outside = [];
    let open2 = select step { 2 => 1, 20 => 2, _ => never() };
    let go = select step { 5 => 1, 10 => 2, 25 => 3, 32 => 4, _ => never() };
    let api = on open2 { let base = open2 * 10; {total: || base} };
    seq go { let r = (api.total)(); outside <- array::push(outside, (go, r)) };
    let click = select step { 10 => 1, 30 => 3, _ => never() };
    let rows = [1, 2];
    let mut named_loop = [];
    on open {
        let rate = open * 7;
        let cells = |r: i64| array::map([r, r + 1], |c| c * rate);
        on click { named_loop <- array::push(named_loop, (step, array::map(rows, |r| cells(r)))) }
    };
    let k = select step { 2 => 1, 9 => 2, 16 => 3, _ => never() };
    let j = select step { 4 => 1, 12 => 2, 20 => 3, _ => never() };
    let log = |x| { let mut l = []; l <- x ~ array::push(l, (step, x)); l };
    let l_inline = log(on k { let v = k * 10; on j { j + live(v) } });
    let l_named = log(on k { let v = k * 10; on j { let f = |x| x + live(v); f(j) } });
    let l_mapped = log(on k { let v = k * 10; on j { array::map([j], |x| x + live(v))[0]$ } });
    let ten = |x: i64| x * 10;
    let n_plain = log(on open { let d = open * 10; let f = |x: i64| x + d; on click { f(click) } });
    let n_call = log(on open { let d = ten(open); let f = |x: i64| x + d; on click { f(click) } });
    let mut nat_tot = 0;
    on open {
        let scale = open * 3;
        let f = |x| x * scale + 1;
        on click { let t = #[native] array::fold([1, 2, 3, 4], 0, |acc, x| acc + f(x)); nat_tot <- nat_tot + t }
    };
    select step {
        49 => (
            zero,
            ignored,
            queued,
            helper,
            made,
            outside,
            named_loop,
            l_inline == l_named && l_inline == l_mapped,
            l_inline,
            n_plain == n_call,
            nat_tot
        ),
        _ => never()
    }
}"#,
    prints(
        "[[[i64:1, i64:10], [i64:2, i64:20], [i64:3, i64:30]], \
          [[i64:1, i64:10], [i64:2, i64:20], [i64:3, i64:30]], \
          [[i64:1, i64:10], [i64:2, i64:20], [i64:3, i64:30]], \
          [[i64:1, i64:10], [i64:2, i64:20], [i64:3, i64:30]], \
          [[i64:1, i64:11], [i64:2, i64:22], [i64:3, i64:33]], \
          [[i64:1, i64:10], [i64:2, i64:10], [i64:3, i64:20], [i64:4, i64:20]], \
          [[i64:10, [[i64:21, i64:42], [i64:42, i64:63]]], [i64:30, [[i64:21, i64:42], [i64:42, i64:63]]]], \
          true, \
          [[i64:4, i64:11], [i64:9, i64:21], [i64:12, i64:22], [i64:16, i64:32], [i64:20, i64:33]], \
          true, \
          i64:188]"
    )
);

run!(
    rev1229_07_on_zero_arg_call_in_guard_and_borrow_arm_value,
    r#"{
    let mut step = 0;
    step <- select step { n if n < 40 => n + 1, _ => never() };
    let key = select step { 10 => 1, 20 => 2, 30 => 1, _ => never() };
    let mut w = 0;
    let more = || w < 2;
    let mut called = 0;
    let r = on key { select key { _ if more() => { w <- w + 1; `Stop }, _ => `Continue } };
    called <- r ~ called + 1;
    let mut w2 = 0;
    let mut written = 0;
    let r2 = on key { select key { _ if w2 < 2 => { w2 <- w2 + 1; `Stop }, _ => `Continue } };
    written <- r2 ~ written + 1;
    let mut w3 = 0;
    let more3 = || w3 < 2;
    let mut compound = 0;
    let r3 = on key { select key { k if more3() && k > 0 => { w3 <- w3 + 1; `Stop }, _ => `Continue } };
    compound <- r3 ~ compound + 1;
    let show = {
        let mut s = false;
        s <- select step { 3 => true, 7 => false, 12 => true, _ => never() };
        s
    };
    let a = 1;
    let b = 2;
    let log = |x| { let mut l = []; l <- x ~ array::push(l, (step, x)); l };
    let br = on key { select live(show) { true => &a, false => &b } };
    let borrow = log(br ~ *br);
    let const_arm = log(on key { select live(show) { true => 1, false => 2 } });
    select step {
        39 => (called, written, compound, borrow == const_arm, borrow),
        _ => never()
    }
}"#,
    prints(
        "[i64:3, i64:3, i64:3, true, [[i64:0, i64:2], [i64:4, i64:1], [i64:8, i64:2], [i64:13, i64:1]]]"
    )
);

run!(
    rev1232_01_local_zero_arg_lambda_delivers_late_answer_and_live_reads,
    r#"{
    let mut step = 0;
    step <- select step { n if n < 30 => n + 1, _ => never() };
    let click = select step { 5 => 1, 15 => 2, _ => never() };
    let mut v = 100;
    v <- select step { 3 => 101, 10 => 102, 20 => 103, _ => never() };
    let late = |x: i64| -> i64 { let mut d = never(); d <- x; d };
    let log = |x| { let mut l = []; l <- x ~ array::push(l, (step, x)); l };
    let one = log(on click { let save = |_| late(click * 10); "[click]:[save(click)]" });
    let text = log(on click { let save = || late(click * 10); "[click]:[save()]" });
    let tup = log(on click { let save = || late(click * 10); (click, save()) });
    let let_ = log(on click { let save = || late(click * 10); let r = save(); "[click]:[r]" });
    let scrut = log(on click {
        let save = || late(click * 10);
        select save() { n => "[click]:[n]" }
    });
    let live1 = log(on click { let cur = |_| live(v); (click, cur(click)) });
    let live0 = log(on click { let cur = || live(v); (click, cur()) });
    select step {
        29 => (text == one, let_ == one, scrut == one, tup, live0 == live1, live0),
        _ => never()
    }
}"#,
    prints(
        "[true, true, true, [[i64:6, [i64:1, i64:10]], [i64:15, [i64:2, i64:10]], [i64:16, [i64:2, i64:20]]], true, [[i64:5, [i64:1, i64:101]], [i64:11, [i64:1, i64:102]], [i64:15, [i64:2, i64:102]], [i64:21, [i64:2, i64:103]]]]"
    )
);

run!(
    rev1233_01_local_zero_arg_lambda_answering_a_constant_answers_at_each_event,
    r#"{
    let mut step = 0;
    step <- select step { n if n < 30 => n + 1, _ => never() };
    let click = select step { 5 => 1, 15 => 2, _ => never() };
    let mut msg = "";
    let log = |x| { let mut l = []; l <- x ~ array::push(l, (step, x)); l };
    let stmt = log(on click { let save = || { msg <- "saved [click]"; 7 }; save() });
    let let_ = log(on click { let save = || { msg <- "saved [click]"; 7 }; let r = save(); r });
    let text = log(on click { let save = || { let _ = click; 7 }; "r[save()]" });
    let inner = log(on click { let save = || { let f = |x| x + click; 7 }; save() });
    let valref = log(on click { let save = || &(click + 1); let r = save(); *r });
    select step { 29 => (stmt, let_, text, inner, valref), _ => never() }
}"#,
    prints(
        "[[[i64:5, i64:7], [i64:15, i64:7]], [[i64:5, i64:7], [i64:15, i64:7]], [[i64:5, \"r7\"], [i64:15, \"r7\"]], [[i64:5, i64:7], [i64:15, i64:7]], [[i64:5, i64:2], [i64:15, i64:3]]]"
    )
);

run!(
    rev1232_01_local_zero_arg_lambda_delivers_late_answer_of_a_callback,
    r#"{
    let mut step = 0;
    step <- select step { n if n < 30 => n + 1, _ => never() };
    let click = select step { 5 => 1, 15 => 2, _ => never() };
    let late = |x: i64| -> i64 { let mut d = never(); d <- x; d };
    let log = |x| { let mut l = []; l <- x ~ array::push(l, (step, x)); l };
    let map = log(on click { let save = || array::map([1, 2], |x| late(click * x)); (click, save()) });
    let inner = log(on click { let save = || { let f = |x| late(click * x); f(3) }; "[click]:[save()]" });
    let zero = log(on click { let save = || { let f = || late(click * 10); f() }; "[click]:[save()]" });
    let held = log(on click { let save = || { let o: [i64, null] = 1; opt::map(o, |x| x + late(click)) }; "[click]:[save()$]" });
    let idx_ref = log(on click { let rows = [0, 10, 20]; let save = || { let r = &rows[late(click)]; *r }; (click, save()) });
    select step { 29 => (map, inner, zero, held, idx_ref), _ => never() }
}"#,
    prints(
        "[[[i64:6, [i64:1, [i64:1, i64:2]]], [i64:15, [i64:2, [i64:1, i64:2]]], [i64:16, [i64:2, [i64:2, i64:4]]]], [[i64:6, \"1:3\"], [i64:15, \"2:3\"], [i64:16, \"2:6\"]], [[i64:6, \"1:10\"], [i64:15, \"2:10\"], [i64:16, \"2:20\"]], [[i64:6, \"1:2\"], [i64:15, \"2:2\"], [i64:16, \"2:3\"]], [[i64:6, [i64:1, i64:10]], [i64:15, [i64:2, i64:10]], [i64:16, [i64:2, i64:20]]]]"
    )
);

run!(
    rev1232_04_native_over_zero_arg_call_in_on_block,
    r#"{
    let mut step = 0;
    step <- select step { n if n < 10 => n + 1, _ => never() };
    let key = select step { 5 => 3, _ => never() };
    let v = 100;
    let g = || v;
    let a = on key { #[native] (key + g()) };
    let b = on key { let half = || key / 2; #[native] (key + half()) };
    let c = on key { #[native] array::fold([1, 2, 3], g() + key, |acc, x| acc + x) };
    select step { 9 => (a, b, c), _ => never() }
}"#,
    prints("[i64:103, i64:4, i64:109]")
);

run!(
    t_seq_03_on_named_static_callback_fuses_and_dynamic_stays_sampled,
    r#"{
    let mut step = 0;
    step <- select step { n if n < 16 => n + 1, _ => never() };
    let mut dm_src = "let inc = |x: i64| x + 10";
    dm_src <- select step { 6 => "let inc = |x: i64| x + 20", _ => never() };
    let dm_status = mod dm dynamic {
        sig { val inc: fn(x: i64) -> i64 };
        source dm_src
    };
    trait Bump { val bump: fn(self) -> i64 };
    impl Bump for i64 { let bump = |self| self + 2 };
    let k = select step { 4 => step, 10 => step, _ => never() };
    let mut y = 0;
    y <- select step { 0 => 0, 5 => 4, 12 => 8, _ => never() };
    let xs = [1, 2, 3];
    let f = |x: i64| x + 1;
    let f_alias = f;
    let rec fact = |n: i64| select n <= 1 { true => 1, false => n * fact(n - 1) };
    let hof = |cb: fn(i64) -> i64, q: i64| cb(q);
    let only_fn = |cb: fn(i64) -> i64| cb(10);
    let log = |x| { let mut l = []; l <- x ~ array::push(l, (step, x)); l };

    // Static outer functions fuse under #[native] inside `on`, including aliases,
    // stdlib .gxi vals, and trait dispatchers.
    let nat_fn = on k { #[native] array::map(xs, f) };
    let nat_alias = on k { #[native] array::map(xs, f_alias) };
    let nat_local_alias = on k { let a = f; #[native] array::map(xs, a) };
    let nat_gxi = on k { #[native] array::map(["", "bb", ""], str::is_empty) };
    let nat_trait = on k { #[native] array::map(xs, Bump::bump) };
    let nat_rec = on k { array::map(xs, fact) };

    // Passing a static outer function to a HOF beside `live(y)` or inside a nested `on`
    // matches direct and eta-expanded calls (fires on early `y`, no spurious fire on `k`).
    let f_live = |q: i64| q * 2 + y;
    let direct_top = log(on k { f_live(live(y)) });
    let eta_top = log(on k { hof(|z| f_live(z), live(y)) });
    let named_top = log(on k { hof(f_live, live(y)) });
    let mut nested_eta = [];
    let mut nested_named = [];
    let outer_ev = select step { 2 => step, 8 => step, _ => never() };
    on outer_ev {
        let g1 = |q: i64| q * f_live(q);
        on k {
            let g_eta = |q: i64| q + hof(|z| g1(z), 1);
            let g_named = |q: i64| q + hof(g1, 1);
            let ve = g_eta(live(y));
            let vn = g_named(live(y));
            nested_eta <- ve ~ array::push(live(nested_eta), (live(step), ve));
            nested_named <- vn ~ array::push(live(nested_named), (live(step), vn));
            0
        }
    };

    // A call whose only argument is a static function is still issued at every event.
    let sole = log(on k { only_fn(f) });

    // Dynamic, mutable, sampled, and dynamic-module functions MUST stay sampled so
    // changes between events do not leak into the `on` block.
    let mut sel_flag = false;
    sel_flag <- select step { 6 => true, _ => never() };
    let f1 = |x: i64| x + 10;
    let f2 = |x: i64| x + 100;
    let dyn_sel = select sel_flag { false => f1, true => f2 };
    let mut mut_fn: fn(i64) -> i64 = f1;
    mut_fn <- select step { 6 => f2, _ => never() };
    let samp_ev = select step { 6 => null, _ => never() };
    let samp_fn = samp_ev ~ f2;
    let dyn_log = log(on k { array::map([1], dyn_sel) });
    let mut_log = log(on k { array::map([1], mut_fn) });
    let samp_log = log(on k { array::map([1], samp_fn) });
    let dm_log = log(on k { array::map([1], dm::inc) });

    select step {
        15 => (
            dm_status,
            nat_fn,
            nat_alias,
            nat_local_alias,
            nat_gxi,
            nat_trait,
            nat_rec,
            named_top == direct_top && named_top == eta_top,
            nested_named == nested_eta,
            sole,
            dyn_log,
            mut_log,
            samp_log,
            dm_log
        ),
        _ => never()
    }
}"#,
    prints(
        "[null, [i64:2, i64:3, i64:4], [i64:2, i64:3, i64:4], [i64:2, i64:3, i64:4], [true, false, true], [i64:3, i64:4, i64:5], [i64:1, i64:2, i64:6], true, true, [[i64:4, i64:11], [i64:10, i64:11]], [[i64:4, [i64:11]], [i64:10, [i64:101]]], [[i64:4, [i64:11]], [i64:10, [i64:101]]], [[i64:10, [i64:101]]], [[i64:4, [i64:11]], [i64:10, [i64:21]]]]"
    )
);
