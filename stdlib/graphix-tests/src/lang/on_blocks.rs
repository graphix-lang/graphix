//! `on e { .. }`: a block clocked to one event (`design/on_blocks.md`).
//! Every binding outside the block that its text reads is its value when
//! the event fires, a constant acts once an event, and nothing is paid
//! late.

use graphix_package_core::{
    run,
    testing::{prints, refused},
};

/// A clock of eight steps and an event `k` at steps 2, 5 and 7.
macro_rules! clocked {
    ($body:literal) => {
        concat!(
            "{ let step = 0; step <- select step { n if n < 8 => n + 1, _ => never() }; ",
            "let k = select step { 2 => null, 5 => null, 7 => null, _ => never() }; ",
            $body,
            " }"
        )
    };
}

// `on x { y <- z }` is `y <- x ~ z`.
run!(
    a_connect_is_sampled_on_the_event,
    clocked!(
        "let z = step * 10; let y = -1; on k { y <- z }; array::group(y, |i, _| i == 4)"
    ),
    prints("[i64:-1, i64:20, i64:50, i64:70]")
);

// A read of a binding the block also writes is its value before the event.
run!(
    a_binding_read_and_written_counts_the_events,
    clocked!("let n = 0; on k { n <- n + 1 }; array::group(n, |i, _| i == 4)"),
    prints("[i64:0, i64:1, i64:2, i64:3]")
);

// What reads no variable is fired by the event: a connect's constant, a
// constant in an arm, the block's own value.
run!(
    a_constant_acts_once_an_event,
    clocked!("let n = 5; on k { n <- 0 }; array::group(n, |i, _| i == 4)"),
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
        "let late = never(); late <- select step { 6 => 100, _ => never() }; \
         let a = 0; let b = 0; on k { a <- a + 1; b <- late }; \
         array::group((a, b), |i, _| i == 4)"
    ),
    prints("[[i64:0, i64:0], [i64:1, i64:0], [i64:2, i64:0], [i64:3, i64:100]]")
);

// `on let` names the event's value.
run!(
    the_events_value_is_named,
    clocked!(
        "let ev = select step { 3 => (1, \"a\"), 6 => (2, \"b\"), _ => never() }; \
         let got = (0, \"\"); on let (n, s) = ev { got <- (n * 10, s) }; \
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
        "let total = 0; let bump = |label: string, by: i64| total <- by ~ total + by; \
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
        "let h2 = |p: i64, q: i64| p + count(q); let y = 0; \
         y <- select step { 3 => 4, _ => never() }; \
         let a = 0; let b = 0; let c = 0; let seven = 7; \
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
        "let h2 = |p: i64, q| p + count(q); let a = 0; \
         on k { let z = || 5; a <- h2(z(), k) }; array::group(a, |i, _| i == 4)"
    ),
    prints("[i64:0, i64:6, i64:7, i64:8]")
);

// A call none of whose arguments fires is issued by the event.
run!(
    a_call_over_constants_is_issued_at_each_event,
    clocked!(
        "let n = 0; let bump = |x| n <- x ~ n + x; on k { bump(10) }; \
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
        "let v = 1; let r = &mut v; on k { *r <- *r + 10 }; array::group(v, |i, _| i == 4)"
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
        "let m = 0; let s = 0; \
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
        "let r = &step; let out = -1; on k { let g = |q: i64| q + *r; out <- g(0) }; \
         array::group(out, |i, _| i == 4)"
    ),
    prints("[i64:-1, i64:2, i64:5, i64:7]")
);

// And in an arm that wakes between two events: the arm slept through the
// events at 5 and 7, and reads the value they took.
run!(
    a_reference_read_in_an_arm_that_wakes_late_is_the_last_events,
    clocked!(
        "let r = &step; let out = -1; \
         on k { out <- select live(step) % 2 { 0 => *r, _ => -5 } }; \
         array::group(out, |i, _| i == 9)"
    ),
    prints("[i64:-1, i64:-5, i64:2, i64:-5, i64:2, i64:-5, i64:5, i64:-5, i64:7]")
);

// An on block nested in another is clocked by its own event alone.
run!(
    a_nested_block_takes_its_own_clock,
    clocked!(
        "let j = select step { 3 => null, _ => never() }; let n = 0; \
         on k { on j { n <- step } }; array::group(n, |i, _| i == 2)"
    ),
    prints("[i64:0, i64:3]")
);

run!(
    a_catch_in_the_block_is_refused,
    "{ let k = 1; let x = 0; on k { catch(e) x <- 0; x <- 1 } }",
    refused("catch is not allowed inside an on block")
);

run!(
    an_until_in_the_block_is_refused,
    "{ let k = 1; let x = 0; on k { until x > 0; x <- 1 } }",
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
    on_block_nested_typedef_in_block_wrapped_cast,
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
    prints("[f32:3., f32:3.]")
);

run!(
    untaken_arm_calls_raises_ops_and_mut_refs_are_not_hoisted,
    r#"{
    let step = 0;
    step <- select step { n if n < 6 => n + 1, _ => never() };
    let tick = select step { 2 => null, 4 => null, _ => never() };
    let hits = 0;
    let boom = || { hits <- 1; 99 };
    let flag = false;
    let out = -1;
    let errs = 0;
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
    let step = 0;
    step <- select step { n if n < 4 => n + 1, _ => never() };
    let tick: null = never();
    let hits = 0;
    let boom = || { hits <- 1; 99 };
    let flag = true;
    let out = -1;
    let errs = 0;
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
