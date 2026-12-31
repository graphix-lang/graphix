// seq (design/seq_blocks.md): pc-machine atoms, then the surface
// construct. Straight-line only.

use super::{
    dense_deltas::{run_delta, run_delta_with},
    test_builtins::Notes,
};
use anyhow::Result;
use graphix_package_core::{
    run,
    testing::{Collect, FuseExpect, Mode, as_i64s, eval_modes, is, prints, refused},
};
use netidx::publisher::Value;

// A machine written by hand as selects: the nested arm is entered when
// the delayed value arrives, three cycles after `pc` fired. No fire is
// kept for an arm that did not run, so `pc ~ v` issues nothing.
const BY_HAND_NESTED_ARM_IS_OWED_NO_PC_FIRE: &str = r#"
{
  let mut step = 0;
  step <- select step { s if s < 8 => s + 1, _ => never() };
  type Pc = [`Idle, `Wait];
  let mut pc: Pc = `Idle;
  pc <- select step { 1 => `Wait, _ => never() };
  let mut delayed = never<i64>();
  delayed <- select step { 4 => 42, _ => never() };
  let mut issued = 0;
  select pc {
    `Idle => never(),
    `Wait => select delayed {
      v => issued <- pc ~ v
    }
  };
  select step { 8 => issued, _ => never() }
}
"#;

run!(by_hand_nested_arm_is_owed_no_pc_fire, BY_HAND_NESTED_ARM_IS_OWED_NO_PC_FIRE, is(Value::I64(0)); FuseExpect::Jit);

// The seq that machine stands for: its step waits for the delayed value
// and issues it.
const SEQ_STEP_WAITS_FOR_AN_ABSENT_VALUE: &str = r#"
{
  let mut step = 0;
  step <- select step { s if s < 8 => s + 1, _ => never() };
  let go = select step { 1 => step, _ => never() };
  let mut delayed = never<i64>();
  delayed <- select step { 4 => 42, _ => never() };
  let mut issued = 0;
  seq go { let v = delayed; issued <- v };
  select step { 8 => issued, _ => never() }
}
"#;

run!(seq_step_waits_for_an_absent_value, SEQ_STEP_WAITS_FOR_AN_ABSENT_VALUE, is(Value::I64(42)); FuseExpect::Jit);

// A pattern bind of the outer scrutinee is a facet of that match and
// is not re-raised into the nested watch.
const SEQ_PC_PATTERN_BIND_NOT_RERAISED: &str = r#"
{
  let mut step = 0;
  step <- select step { s if s < 8 => s + 1, _ => never() };
  type Pc = [`Idle, `Wait];
  let mut pc: Pc = `Idle;
  pc <- select step { 1 => `Wait, _ => never() };
  let mut delayed = never<i64>();
  delayed <- select step { 4 => 42, _ => never() };
  let mut issued = 0;
  select pc {
    `Idle => never(),
    p@ `Wait => select delayed {
      v => issued <- p ~ v
    }
  };
  select step { 8 => issued, _ => never() }
}
"#;

run!(seq_pc_pattern_bind_not_reraised, SEQ_PC_PATTERN_BIND_NOT_RERAISED, is(Value::I64(0)); FuseExpect::Jit);

// The same machine by hand over two runs: `pc` fires at each run's start,
// while `x` is bottom and the nested arm does not run, and stands at each
// arrival of `x`. Neither run issues.
const BY_HAND_NESTED_ARM_IS_OWED_NO_PC_FIRE_IN_EITHER_RUN: &str = r#"
{
  let mut step = 0;
  step <- select step { s if s < 16 => s + 1, _ => never() };
  type Pc = [`Idle, `Wait];
  let mut pc: Pc = `Idle;
  pc <- select step { 1 => `Wait, 7 => `Idle, 8 => `Wait, _ => never() };
  let x = select step {
    s if s < 4 => never(),
    s if s < 6 => 1,
    s if s < 12 => never(),
    _ => 2
  };
  let mut n = 0;
  select pc {
    `Idle => never(),
    `Wait => select x {
      v => {
        n <- pc ~ (n + 1);
        pc <- pc ~ `Idle
      }
    }
  };
  select step { 16 => n, _ => never() }
}
"#;

run!(
    by_hand_nested_arm_is_owed_no_pc_fire_in_either_run,
    BY_HAND_NESTED_ARM_IS_OWED_NO_PC_FIRE_IN_EITHER_RUN,
    is(Value::I64(0));
    FuseExpect::Jit
);

// The seq that machine stands for issues on both runs, including a run
// that finds `x` bottom after it had been a value.
const SEQ_STEP_WAITS_FOR_AN_ABSENT_VALUE_IN_EACH_RUN: &str = r#"
{
  let mut step = 0;
  step <- select step { s if s < 16 => s + 1, _ => never() };
  let go = select step { 1 | 8 => step, _ => never() };
  let x = select step {
    s if s < 4 => never(),
    s if s < 6 => 1,
    s if s < 12 => never(),
    _ => 2
  };
  let mut n = 0;
  seq go { let v = x; n <- n + 1 };
  select step { 16 => n, _ => never() }
}
"#;

run!(
    seq_step_waits_for_an_absent_value_in_each_run,
    SEQ_STEP_WAITS_FOR_AN_ABSENT_VALUE_IN_EACH_RUN,
    is(Value::I64(2));
    FuseExpect::Jit
);

// A bare `trig ~ x` at an entry that finds `x` bottom banks the fire, and
// sleep drops that bank (as `~!` drops it immediately): when `x` arrives
// after the arm wakes again, neither `~` nor `~!` pays it (both give 0).
const SEQ_BARE_SAMPLE_DROPS_BANK_ACROSS_SLEEP: &str = r#"
{
  let mut step = 0;
  step <- select step { s if s < 16 => s + 1, _ => never() };
  let mut awake = true;
  awake <- select step { 3 => false, 9 => true, _ => never() };
  let trig = select step { 1 => step, _ => never() };
  let x = select step {
    s if s < 4 => never(),
    s if s < 6 => 1,
    s if s < 12 => never(),
    _ => 2
  };
  let mut n = 0;
  select awake {
    false => never(),
    true => n <- (trig ~ x) ~ (n + 1)
  };
  select step { 16 => n, _ => never() }
}
"#;

run!(
    seq_bare_sample_drops_bank_across_sleep,
    SEQ_BARE_SAMPLE_DROPS_BANK_ACROSS_SLEEP,
    is(Value::I64(0));
    FuseExpect::Jit
);

run!(
    seq_strict_sample_drops_bank_across_sleep,
    SEQ_BARE_SAMPLE_DROPS_BANK_ACROSS_SLEEP.replace("trig ~ x", "trig ~! x"),
    is(Value::I64(0));
    FuseExpect::Jit
);

// Busy-drop: the first trigger runs; two arriving mid-run are dropped.
const SEQ_BUSY_DROPS_RETRIGGER: &str = r#"
{
  let mut step = 0;
  step <- select step { s if s < 8 => s + 1, _ => never() };
  type Pc = [`Idle, `A];
  let mut pc: Pc = `Idle;
  let idle = select pc { `Idle => true, `A => false };
  let trig = select step { 1 | 2 | 3 => step, _ => never() };
  let t = filter(trig, |x| x ~ idle);
  let mut starts = 0;
  starts <- t ~ (starts + 1);
  pc <- t ~ `A;
  select pc {
    `Idle => never(),
    `A => pc <- select step { 6 => `Idle, _ => never() }
  };
  select step { 8 => starts, _ => never() }
}
"#;

run!(seq_busy_drops_retrigger, SEQ_BUSY_DROPS_RETRIGGER, is(Value::I64(1)); FuseExpect::Jit);

// Same-arm re-entry sampled on the trigger: three entries, three issues.
const SEQ_SAME_ARM_REENTRY: &str = r#"
{
  let mut step = 0;
  step <- select step { s if s < 8 => s + 1, _ => never() };
  type Pc = [`Idle, `A];
  let mut pc: Pc = `Idle;
  pc <- select step { 1 | 3 | 5 => step ~ `A, _ => never() };
  let mut n = 0;
  select pc {
    `Idle => never(),
    `A => n <- pc ~ (n + 1)
  };
  select step { 8 => n, _ => never() }
}
"#;

run!(seq_same_arm_reentry, SEQ_SAME_ARM_REENTRY, is(Value::I64(3)); FuseExpect::Jit);

// An until written by hand: the level flips three cycles after `pc`
// fired, the arm it selects is entered with `pc` standing, and
// `pc ~ `Done` writes nothing: the machine stays in `Until`.
const BY_HAND_UNTIL_ARM_IS_OWED_NO_PC_FIRE: &str = r#"
{
  let mut step = 0;
  step <- select step { s if s < 8 => s + 1, _ => never() };
  type Pc = [`Idle, `Until, `Done];
  let mut pc: Pc = `Idle;
  pc <- select step { 1 => `Until, _ => never() };
  let mut released = false;
  released <- select step { 4 => true, _ => never() };
  select pc {
    `Idle => never(),
    `Until => select released {
      true => pc <- pc ~ `Done,
      false => never()
    },
    `Done => never()
  };
  select step { 8 => pc, _ => never() }
}
"#;

run!(by_hand_until_arm_is_owed_no_pc_fire, BY_HAND_UNTIL_ARM_IS_OWED_NO_PC_FIRE, prints(r#""Until""#); FuseExpect::Jit);

// until: enter while the level is false, then it flips.
const SEQ_UNTIL_LEVEL_FLIPS: &str = r#"
{
  let mut step = 0;
  step <- select step { s if s < 8 => s + 1, _ => never() };
  let go = select step { 1 => step, _ => never() };
  let mut released = false;
  released <- select step { 4 => true, _ => never() };
  let mut pc = "Idle";
  seq go { pc <- "Until"; until live(released); pc <- "Done" };
  select step { 3 => pc, 8 => pc, _ => never() }
}
"#;

async fn seq_until_level_flips(mode: Mode) -> Result<()> {
    let (values, _) = run_delta(SEQ_UNTIL_LEVEL_FLIPS, mode).await?;
    let shown: Vec<_> = values.iter().map(|v| v.to_string()).collect();
    assert_eq!(shown, [r#""Until""#, r#""Done""#]);
    Ok(())
}

modes!(seq_until_level_flips);

const SEQ_VALUE: &str = r#"
{
  let mut step = 0;
  step <- select step { s if s < 4 => s + 1, _ => never() };
  let y = seq { 7 };
  select step { 4 => y, _ => never() }
}
"#;

run!(seq_value, SEQ_VALUE, is(Value::I64(7)); FuseExpect::Jit);

const SEQ_LET_THEN_USE: &str = r#"
{
  let mut step = 0;
  step <- select step { s if s < 6 => s + 1, _ => never() };
  let y = seq {
    let x = 3;
    x + 1
  };
  select step { 6 => y, _ => never() }
}
"#;

run!(seq_let_then_use, SEQ_LET_THEN_USE, is(Value::I64(4)); FuseExpect::Jit);

const SEQ_TRIGGER_AND_UNTIL: &str = r#"
{
  let mut step = 0;
  step <- select step { s if s < 10 => s + 1, _ => never() };
  let go = select step { 2 => true, _ => never() };
  let mut ready = false;
  ready <- select step { 5 => true, _ => never() };
  let y = seq go {
    until live(ready);
    9
  };
  select step { 10 => y, _ => never() }
}
"#;

run!(seq_trigger_and_until, SEQ_TRIGGER_AND_UNTIL, is(Value::I64(9)); FuseExpect::Jit);

const SEQ_BUSY_DROPS: &str = r#"
{
  let mut step = 0;
  step <- select step { s if s < 12 => s + 1, _ => never() };
  let trig = select step { 1 | 2 | 3 => step, _ => never() };
  let mut go = false;
  go <- select step { 8 => true, _ => never() };
  let mut n = 0;
  n <- seq trig {
    until live(go);
    n + 1
  };
  select step { 12 => n, _ => never() }
}
"#;

run!(seq_busy_drops, SEQ_BUSY_DROPS, is(Value::I64(1)); FuseExpect::Jit);

const SEQ_BLOCK_RERUNS: &str = r#"
{
  let mut step = 0;
  step <- select step { s if s < 10 => s + 1, _ => never() };
  let trig = select step { 1 | 5 => step, _ => never() };
  let mut n = 0;
  seq trig {
    {
      n <- n + 1;
      n
    }
  };
  select step { 10 => n, _ => never() }
}
"#;

run!(seq_block_reruns, SEQ_BLOCK_RERUNS, is(Value::I64(2)); FuseExpect::Jit);

#[tokio::test]
async fn seq_nested_connect_completion() -> Result<()> {
    let code = r#"{
        let mut step = 0;
        step <- select step { s if s < 20 => s + 1, _ => never() };
        let go = select step { 1 | 10 => step, _ => never() };
        let mut refresh = never<i64>();
        seq go {
            {
                let r = go;
                select r { r => { refresh <- r; null } }
            };
            go
        }
    }"#;
    for mode in Mode::ALL {
        let (values, _) = run_delta(code, mode).await?;
        assert_eq!(as_i64s(&values), [1, 10]);
    }
    Ok(())
}

const SEQ_BLOCK_LET_INSIDE: &str = r#"
{
  let mut step = 0;
  step <- select step { s if s < 8 => s + 1, _ => never() };
  let go = select step { 1 => true, _ => never() };
  let mut delayed = never<i64>();
  delayed <- select step { 4 => 42, _ => never() };
  let mut y = 0;
  seq go {
    {
      let x = delayed;
      y <- x
    }
  };
  select step { 8 => y, _ => never() }
}
"#;

run!(seq_block_let_inside, SEQ_BLOCK_LET_INSIDE, is(Value::I64(42)); FuseExpect::Jit);

const SEQ_BLOCK_TWO_WRITES: &str = r#"
{
  let mut step = 0;
  step <- select step { s if s < 6 => s + 1, _ => never() };
  let go = select step { 1 => true, _ => never() };
  let mut a = 0;
  let mut b = 0;
  seq go {
    {
      let x = 3;
      a <- x;
      b <- x + 1
    }
  };
  select step { 6 => a * 10 + b, _ => never() }
}
"#;

run!(seq_block_two_writes, SEQ_BLOCK_TWO_WRITES, is(Value::I64(34)); FuseExpect::Jit);

const SEQ_BLOCK_VALUE: &str = r#"
{
  let mut step = 0;
  step <- select step { s if s < 6 => s + 1, _ => never() };
  let y = seq {
    {
      let x = 3;
      x + 1
    }
  };
  select step { 6 => y, _ => never() }
}
"#;

run!(seq_block_value, SEQ_BLOCK_VALUE, is(Value::I64(4)); FuseExpect::Jit);

const SEQ_BLOCK_VALUE_AFTER_WAIT: &str = r#"
{
  let mut step = 0;
  step <- select step { s if s < 8 => s + 1, _ => never() };
  let go = select step { 1 => true, _ => never() };
  let mut delayed = never<i64>();
  delayed <- select step { 4 => 42, _ => never() };
  let y = seq go {
    {
      let r = delayed;
      r + 1
    }
  };
  select step { 8 => y, _ => never() }
}
"#;

run!(seq_block_value_after_wait, SEQ_BLOCK_VALUE_AFTER_WAIT, is(Value::I64(43)); FuseExpect::Jit);

const SEQ_BLOCK_VALUE_NOT_LAST: &str = r#"
{
  let mut step = 0;
  step <- select step { s if s < 6 => s + 1, _ => never() };
  let y = seq {
    {
      let x = 3;
      x + 1
    };
    99
  };
  select step { 6 => y, _ => never() }
}
"#;

run!(seq_block_value_not_last, SEQ_BLOCK_VALUE_NOT_LAST, is(Value::I64(99)); FuseExpect::Jit);

// Two writes with no read between them share an arm and land in one
// cycle; the statement that reads them is the next arm, the next cycle.
const SEQ_ARM_WRITES_LAND_TOGETHER: &str = r#"
{
  let mut step = 0;
  step <- select step { s if s < 8 => s + 1, _ => never() };
  let go = select step { 1 => true, _ => never() };
  let mut a = 0;
  let mut b = 0;
  let mut s = 0;
  seq go {
    a <- 10;
    b <- 20;
    s <- a + b
  };
  let first = once(select a { 0 => never(), _ => (a, b) });
  select step { 8 => (first, s), _ => never() }
}
"#;

run!(seq_arm_writes_land_together, SEQ_ARM_WRITES_LAND_TOGETHER, |v: Result<&Value>| {
    matches!(v, Ok(Value::Array(a)) if a.len() == 2
        && matches!(&a[0], Value::Array(p) if p.len() == 2
            && p[0] == Value::I64(10) && p[1] == Value::I64(20))
        && a[1] == Value::I64(30))
}; FuseExpect::Jit);

// A statement that reads what an earlier one wrote runs a cycle later
// and sees the write.
const SEQ_ARM_READ_AFTER_WRITE: &str = r#"
{
  let mut step = 0;
  step <- select step { s if s < 8 => s + 1, _ => never() };
  let go = select step { 1 => true, _ => never() };
  let mut n = 0;
  let mut m = 0;
  seq go {
    n <- n + 1;
    n <- n + 1;
    m <- n
  };
  select step { 8 => n * 10 + m, _ => never() }
}
"#;

run!(seq_arm_read_after_write, SEQ_ARM_READ_AFTER_WRITE, |v: Result<&Value>| {
    matches!(v, Ok(Value::I64(22)))
}; FuseExpect::Jit);

// A second write to one variable is the next arm, else the reader
// would see the first write while the second is still queued.
const SEQ_ARM_WRITE_AFTER_WRITE: &str = r#"
{
  let mut step = 0;
  step <- select step { s if s < 8 => s + 1, _ => never() };
  let go = select step { 1 => true, _ => never() };
  let mut a = 0;
  let mut r = 0;
  seq go {
    a <- 1;
    a <- 2;
    r <- a
  };
  select step { 8 => a * 10 + r, _ => never() }
}
"#;

run!(seq_arm_write_after_write, SEQ_ARM_WRITE_AFTER_WRITE, |v: Result<&Value>| {
    matches!(v, Ok(Value::I64(22)))
}; FuseExpect::Jit);

// A nested seq without a trigger runs at every entry of its statement;
// the step waits for that run's result, never the previous run's.
const SEQ_NESTED_REENTRY: &str = r#"
{
  let mut step = 0;
  step <- select step { s if s < 30 => s + 1, _ => never() };
  let go = select step { 1 | 12 => step, _ => never() };
  let out = seq go {
    let r = seq { let a = go; a * 10 };
    r + 1
  };
  select step { 30 => out, _ => never() }
}
"#;

run!(seq_nested_reentry, SEQ_NESTED_REENTRY, |v: Result<&Value>| {
    matches!(v, Ok(Value::I64(121)))
}; FuseExpect::Jit);

// The same with the nested seq inside a select arm, an operand and a
// call argument of its step: each waits for its run's result.
const SEQ_NESTED_REENTRY_IN_EXPR: &str = r#"
{
  let mut step = 0;
  step <- select step { s if s < 30 => s + 1, _ => never() };
  let go = select step { 1 | 12 => step, _ => never() };
  let id = |x: i64| x;
  let out = seq go {
    let a = select go { 0 => 0, _ => seq { let a = go; a * 10 } };
    let b = seq { let b = go; b } + 0;
    let c = id(seq { let c = go; c });
    a + b + c
  };
  select step { 30 => out, _ => never() }
}
"#;

run!(seq_nested_reentry_in_expr, SEQ_NESTED_REENTRY_IN_EXPR, |v: Result<&Value>| {
    matches!(v, Ok(Value::I64(144)))
}; FuseExpect::Jit);

// A block's lets are its own; the statement after it reads the outer x.
const SEQ_BLOCK_LET_LOCAL: &str = r#"
{
  let mut step = 0;
  step <- select step { s if s < 6 => s + 1, _ => never() };
  let x = 100;
  let y = seq {
    { let x = 5; x };
    x
  };
  select step { 6 => y, _ => never() }
}
"#;

run!(seq_block_let_local, SEQ_BLOCK_LET_LOCAL, |v: Result<&Value>| {
    matches!(v, Ok(Value::I64(100)))
}; FuseExpect::Jit);

// A block issues its statements at entry, so both calls in one block have
// started before either answers; as separate steps the second starts only
// once the first has answered. Each call answers with the last start it
// sees once the runtime is idle, so `a` is 2 together and 1 apart.
async fn block_issues_together(mode: Mode) -> Result<()> {
    for (body, first) in [("{ a <- f(1); b <- f(2) }", 2), ("a <- f(1); b <- f(2)", 1)] {
        let code = format!(
            r#"{{
                let mut started = 0;
                let f = |v| {{
                    started <- v;
                    sys::time::after_idle(duration:20.ms, v) ~ started
                }};
                let mut a = never<i64>();
                let mut b = never<i64>();
                seq {{ {body} }};
                b ~ a
            }}"#
        );
        let (values, _) = run_delta(&code, mode).await?;
        assert_eq!(values, [Value::I64(first)], "{body}");
    }
    Ok(())
}

modes!(block_issues_together);

// A block's connect writes its call's answer on every run, and a level
// as it stands at entry, once.
async fn block_connect_every_run(mode: Mode) -> Result<()> {
    let code = r#"{
        let t = sys::time::timer(duration:300.ms, 3) ~ 1;
        let mut n = 0;
        n <- t ~ n + 1;
        let mut a = 0;
        let mut l = 0;
        let mut lw = 0;
        lw <- l ~ lw + 1;
        let r = seq t {
            { a <- sys::time::after_idle(duration:30.ms, n); l <- n; 0 };
            n
        };
        let out = sys::time::after_idle(duration:50.ms, r) ~ (r, a, l, lw);
        array::group(out, |c, _| c == 3)
    }"#;
    let (values, _) = run_delta(code, mode).await?;
    assert_eq!(values.len(), 1, "{values:?}");
    assert_eq!(
        values[0].to_string(),
        "[[i64:1, i64:1, i64:1, i64:2], [i64:2, i64:2, i64:2, i64:3], [i64:3, i64:3, i64:3, i64:4]]"
    );
    Ok(())
}

modes!(block_connect_every_run);

async fn block_trailing_semicolon(mode: Mode) -> Result<()> {
    use arcstr::format;

    for form in ["seq", "seqq"] {
        let requests =
            if form == "seq" { "1 => 1, 15 => 2, 30 => 3" } else { "1 | 2 | 3 => step" };
        for semi in ["", ";"] {
            for (body, tail) in [
                ("null; n <- n + 1", ""),
                ("let x = request; x", ""),
                ("let x = request; n <- x", "; n"),
            ] {
                let code = format!(
                    r#"{{
                        let mut step = 0;
                        step <- select step {{ n if n < 40 => n + 1, _ => never() }};
                        let request = select step {{ {requests}, _ => never() }};
                        let mut n = 0;
                        {form} request {{ {{ {body}{semi} }}{tail} }}
                    }}"#
                );
                let (values, _) = run_delta(&code, mode).await?;
                assert_eq!(as_i64s(&values), [1, 2, 3], "{code}");
            }
        }
        for body in ["request; never();", "{ let x = request; never(); };"] {
            let code = format!("{form} {{ {{ let request = 1; {body} }}; 42 }}");
            let (values, _) = run_delta(&code, mode).await?;
            assert!(values.is_empty(), "{code}: {values:?}");
        }
    }
    Ok(())
}

modes!(block_trailing_semicolon);

// A step completes on a fired production after its entry, never on a
// standing value. Each fixture runs three requests; a machine that
// accepts the previous run's resident answers one behind.
async fn reentry_fired_only(mode: Mode) -> Result<()> {
    use arcstr::format;

    const CLOCK: &str = r#"
        let mut step = 0;
        step <- select step { n if n < 60 => n + 1, _ => never() };
        let request = select step { 1 | 2 | 3 => step, _ => never() };
    "#;
    const BAD: &str =
        "let bad = |v| -> [i64, Error<`Oops>] select v { 1 => error(`Oops), _ => v };";
    let cases: [(&str, &str, Vec<i64>); 8] = [
        // the `~` resident is re-presented at wake; the timer's fire is the answer
        (
            "held_sample",
            "let x = try { bad(request)? } with(e) { 0 }; sys::time::timer(duration:2.ms, false) ~ x",
            vec![0, 2, 3],
        ),
        // the instance's `r` is standing at re-dispatch; its write is the answer
        (
            "lambda_state",
            "let f = |v| { let mut r = never(); catch(e) r <- e ~ -2; r <- bad(v)?; r }; f(request)",
            vec![-2, 2, 3],
        ),
        // an async writer inside the lambda: bottom at dispatch, fired a cycle later
        (
            "lambda_writer",
            "let g = |v| { let mut r = never(); r <- v * 2; r }; g(request)",
            vec![2, 4, 6],
        ),
        // a step's own level, a timer born at each run's entry, is waited for
        // in every run
        (
            "absent_level",
            "let lvl = sys::time::timer(duration:20.ms, false) ~ 42; let q = request; let y = lvl; q * 100 + y",
            vec![142, 242, 342],
        ),
        // a carried cell bound two steps earlier is standing at the reading step
        ("old_cell", "let a = request; let b = request + 10; a", vec![1, 2, 3]),
        (
            "old_cell_in_block",
            "let a = request; let b = request + 10; { let c = b; a }",
            vec![1, 2, 3],
        ),
        // `until` on a level the step before it writes: entered a cycle after
        // the write, it reads `flag` true in every run
        (
            "until_present",
            "let mut flag = false; flag <- sys::time::timer(duration:20.ms, false) ~ true; until live(flag); request",
            vec![1, 2, 3],
        ),
        // the effect helper: its `null` is born at each dispatch
        (
            "effect_null",
            "let mut w = 0; let e = |v| { w <- v; null }; e(request); request",
            vec![1, 2, 3],
        ),
    ];
    for (name, body, expected) in cases {
        let code = format!("{{ {CLOCK} {BAD} seqq request {{ {body} }} }}");
        let (values, out) = run_delta(&code, mode).await?;
        assert_eq!(as_i64s(&values), expected, "{name}\n{out}");
    }
    // The level of `absent_level` bound outside the body instead: born
    // once, before the first entry, it stands as it is for every run.
    let outside = format!(
        "{{ {CLOCK} {BAD} let lvl = sys::time::timer(duration:20.ms, false) ~ 42; \
         seqq request {{ let q = request; let y = lvl; q * 100 + y }} }}"
    );
    let (values, out) = run_delta(&outside, mode).await?;
    assert_eq!(as_i64s(&values), [142, 242, 342], "absent_level_outside\n{out}");
    // A call a step issues is a fresh frame: a lambda whose result is a
    // standing level not derived from its argument answers at every run.
    let level =
        format!("{{ {CLOCK} let k = 7; let f = |v| k; seqq request {{ f(request) }} }}");
    let (values, _) = run_delta(&level, mode).await?;
    assert_eq!(as_i64s(&values), [7, 7, 7]);
    let sampled = format!(
        "{{ {CLOCK} let k = 7; let f = |v| v ~ k; seqq request {{ f(request) }} }}"
    );
    let (values, _) = run_delta(&sampled, mode).await?;
    assert_eq!(as_i64s(&values), [7, 7, 7]);
    Ok(())
}

modes!(reentry_fired_only);

// The machine's generated calls name `core::` explicitly, so a user
// binding called `filter` does not capture them.
const SEQ_SHADOWED_CORE_NAMES: &str = r#"
{
  let filter = 42;
  let once = 1;
  let mut out = 0;
  seq { out <- once + filter };
  select out { 0 => never(), n => n }
}
"#;

run!(seq_shadowed_core_names, SEQ_SHADOWED_CORE_NAMES, is(Value::I64(43)); FuseExpect::Jit);

// `until` has no value: using the statement's value is refused.
#[tokio::test(flavor = "current_thread")]
async fn until_last_refused() -> Result<()> {
    for src in [
        "{ let go = true; seq go { let x = 1; until (x > 0) } }",
        "{ let go = true; seq go { let y = try { until go } with(e) { 1 }; y } }",
        "{ let go = true; seq go { let y = try { 1 } with(e) { until go }; y } }",
    ] {
        super::refused_everywhere(src, "until has no value").await?;
    }
    // A bare try in the middle of a seq uses no value: until may end it.
    let v = eval_modes(
        "{ let go = true; seq go { try { until go } with(e) { 1 }; 5 } }",
        crate::TEST_REGISTER,
    )
    .await?;
    assert_eq!(v, Ok(Value::I64(5)));
    Ok(())
}

// A `?` in a seq step raises the NullError of its operand as written, as
// the same `?` outside a seq does.
run!(
    seq_null_error_names_the_operand,
    r#"{
    let x: [i64, null] = null;
    let go = sys::time::timer(duration:10.ms, false);
    seq go {
        let v = try { let y = x?; "[y]" } with(e) {
            select (e.0).error { `NullError("x") => "x was null", `NullError(s) => "names [s]" }
        };
        v
    }
}"#,
    |v: Result<&Value>| matches!(v, Ok(Value::String(s)) if &**s == "x was null")
);

// A level `x?` in a step reads `x` once, at entry, or at its first
// arrival when absent then. Only `live(x)?` sees an error `x` takes after
// the entry while a sibling holds the step (the next fixture).
run!(seq_qop_level_waits, r#"{
    let mut n = 0;
    n <- select n { s if s < 10 => s + 1, _ => never() };
    let trig = select n { 1 => n, _ => never() };
    let mut x: [i64, Error<`E>] = never();
    x <- select n { 3 => 42, _ => never() };
    seq let t = trig { let v = x?; (t, v) }
}"#, |v: Result<&Value>| matches!(v, Ok(v) if v.to_string() == "[i64:1, i64:42]"); FuseExpect::Jit);

run!(seq_qop_level_raises_after_entry, r#"{
    let mut n = 0;
    n <- select n { s if s < 10 => s + 1, _ => never() };
    let trig = select n { 1 => n, _ => never() };
    let late: [i64, Error<`Late>] = select n { 5 => error(`Late), s => s };
    let mut caught = never();
    catch(e) caught <- select (e.0).error { `Late => "late" };
    let r = seq let t = trig {
        let w = select live(n) > 6 { true => live(n), false => never() } + live(late)?;
        w
    };
    caught
}"#, |v: Result<&Value>| matches!(v, Ok(Value::String(s)) if &**s == "late"); FuseExpect::Jit);

// A step whose call sits only in an untaken select arm re-enters on every
// run: its call-free scrutinee fires at entry, so the standing level arm
// re-emits.
async fn select_level_arm_every_run(mode: Mode) -> Result<()> {
    let code = r#"{
        let fetch = |k: i64| k * 100;
        let cached = 7;
        let hit = true;
        let t = sys::time::timer(duration:20.ms, 4) ~ 3;
        let mut runs = 0;
        let r = seq let k = t {
            let v = select hit { true => cached, false => fetch(k) };
            v
        };
        runs <- r ~ runs + 1;
        sys::time::after_idle(duration:100.ms, runs)
    }"#;
    let (values, _) = run_delta(code, mode).await?;
    assert_eq!(as_i64s(&values), [4]);
    Ok(())
}

modes!(select_level_arm_every_run);

// `seqq let x = e` binds x as the run's own: a body write to it updates
// the run's value and enqueues nothing.
run!(
    seqq_let_name_write_stays_in_run,
    r#"{
    let t = sys::time::timer(duration:10.ms, false) ~ 1;
    let mut n = 0;
    let r = seqq let mut x = t { x <- x + 1; n <- n + 1; x };
    sys::time::after_idle(duration:100.ms, (r, n))
}"#,
    |v: Result<&Value>| matches!(v, Ok(v) if v.to_string() == "[i64:2, i64:1]")
);

// A write through a reference makes no capture live: three queued
// requests reading the target through the reference accumulate, while
// reading it by name reads each request's snapshot.
run!(
    seqq_ref_write_reads_live_only_through_the_ref,
    r#"{
    let mut step = 0;
    step <- select step { n if n < 60 => n + 1, _ => never() };
    let request = select step { 1 | 2 | 3 => step, _ => never() };
    let open = step > 10;
    let mut a = 0;
    let r = &mut a;
    let mut b = 0;
    let s = &mut b;
    let done = seqq request { until live(open); *r <- *r + 1; *s <- b + 1; request };
    sys::time::after_idle(duration:100.ms, (a, b))
}"#,
    |v: Result<&Value>| matches!(v, Ok(v) if v.to_string() == "[i64:3, i64:1]")
);

// A variable a `seqq` body lends by `&mut` counts as written by the run:
// what is derived from it is read as under `seq`, a later body `let` of the
// name notwithstanding. A reference made outside the body, a `&` lend and a
// shadowing local leave the request's snapshot.
run!(
    seqq_lent_variable_makes_derived_capture_live,
    r#"{
    let mut step = 0;
    step <- select step { n if n < 20 => n + 1, _ => never() };
    let t = select step { 3 => step, _ => never() };
    let set = |p: &mut i64, v| { *p <- v; v };
    let mut a = 0;
    let a1 = a + 0;
    let call = seqq t { set(&mut a, 5); until live(step) > 8; (a, a1) };
    let mut b = 0;
    let b1 = b + 0;
    let local = seqq t { let p = &mut b; *p <- 5; until live(step) > 8; (b, b1) };
    let mut s = {f: 0};
    let s1 = s.f + 0;
    let place = seqq t { set(&mut s.f, 5); until live(step) > 8; (s.f, s1) };
    let mut c = 0;
    let c1 = c + 0;
    let callback = seqq t { array::map([5], |x| set(&mut c, x)); until live(step) > 8; (c, c1) };
    let mut e = 0;
    let e1 = e + 0;
    let nested = seqq t { let v = seq { set(&mut e, 5); until live(step) > 8; e }; (v, e1) };
    let f = |start: i64| {
        let mut x = start;
        let x1 = x + 0;
        seqq t { set(&mut x, 5); until live(step) > 8; (x, x1) }
    };
    let activation = f(1);
    let mut j = 0;
    let j1 = j + 0;
    let later = seqq t { set(&mut j, 5); until live(step) > 8; let r = (j, j1); let j = 1; r };
    let mut trig = 0;
    let trig1 = trig + 0;
    let lent_trigger = once(seqq trig {
        select trig < 5 { true => set(&mut trig, 5), false => 0 };
        until live(step) > 8;
        (trig, trig1)
    });
    let mut g = 0;
    let g1 = g + 0;
    g <- select step { 5 => 7, _ => never() };
    let shadowed = seqq t { let mut g = 0; set(&mut g, 5); until live(step) > 8; (g, g1) };
    let mut h = 0;
    let h1 = h + 0;
    h <- select step { 5 => 7, _ => never() };
    let read_only = seqq t { let p = &h; until live(step) > 8; (*p, h1) };
    let mut i = 0;
    let p = &mut i;
    let i1 = i + 0;
    let held = seqq t { *p <- 5; until live(step) > 8; (*p, i1) };
    select step {
        19 => (
            (call, local, place, callback, nested, activation, later),
            lent_trigger,
            (shadowed, read_only, held)
        ),
        _ => never()
    }
}"#,
    |v: Result<&Value>| matches!(v, Ok(v) if v.to_string() == concat!(
        "[[[i64:5, i64:5], [i64:5, i64:5], [i64:5, i64:5], [i64:5, i64:5], ",
        "[i64:5, i64:5], [i64:5, i64:5], [i64:5, i64:5]], [i64:0, i64:5], ",
        "[[i64:5, i64:0], [i64:7, i64:0], [i64:5, i64:0]]]"
    ))
);

// A `{ .. }` statement of declarations alone is no step, and neither is a
// `let rec`, a try's included.
run!(seq_declaration_block_refused, r#"seq { { type T = i64; use str }; 1 }"#, refused("a declaration is not a seq step"); FuseExpect::None);

run!(seq_let_rec_try_refused, r#"seq { let rec x = try { 1 } with(e) { 2 }; x }"#, refused("let rec is not a seq step"); FuseExpect::None);

// A dynamic module is no seq step; inside a lambda in a seq body its
// source reads the body's names, the trigger's included.
run!(seq_dynamic_module_refused, r#"seq { mod foo dynamic { sig { val x: i64 }; source "let x = 1" }; foo::x }"#,
    refused("a dynamic module is not allowed inside a seq"); FuseExpect::None);

run!(seq_dynamic_source_reads_trigger, r#"{
    let t = 1;
    seq let s = (t ~ "let x = 5") {
        let f = |u: i64| {
            mod foo dynamic { sig { val x: i64 }; source s };
            foo::x + u
        };
        f(1)
    }
}"#, is(Value::I64(6)); FuseExpect::Jit);

// A select arm's bind that shadows a function is a value: the call reads
// it from the entry snapshot and is issued once.
run!(
    seq_arm_bind_shadowing_function_is_snapshot,
    r#"{
    let g = |x| x;
    let mut v = 0;
    v <- sys::time::timer(duration:20.ms, 5)$ ~ v + 1;
    let t = 1;
    let r = seq t { select v { g => sys::time::after_idle(duration:150.ms, g) } };
    sys::time::after_idle(duration:300.ms, r)
}"#,
    is(Value::I64(0))
);

// A trigger spelled as a module path is snapshotted as a bare name is:
// the run reads the value it started with, not m::t live.
run!(
    qualified_trigger_is_snapshotted,
    |v: Result<&Value>| matches!(v, Ok(Value::String(s)) if s == "started 0"),
    "/test.gx" => r#"
        mod m;
        let result = seq m::t {
            let w = sys::time::timer(duration:70.ms, false);
            "started [m::t]"
        }
    "#,
    "/test/m.gx" => r#"
        let mut t = 0;
        t <- select t { k if k < 4 => (k ~ t) + 1, _ => never() }
    "#; FuseExpect::Jit);

// A seqq abort clause that spells the trigger's variable another way
// reads the run's request, never the variable live: the first run is
// not aborted when the variable moves on.
run!(seqq_abort_reads_the_request_by_any_spelling,
    |v: Result<&Value>| matches!(v, Ok(Value::I64(0))),
    "/test.gx" => r#"
        mod m;
        use m::t;
        let result = seqq t; abort(select m::t { 3 => true, _ => never() }) {
            let w = sys::time::timer(duration:70.ms, false);
            m::t
        }
    "#,
    "/test/m.gx" => r#"
        let mut t = 0;
        t <- select t { k if k < 4 => (k ~ t) + 1, _ => never() }
    "#);

// A read that spells the trigger's variable another way (`use m::t;
// seq t { .. m::t .. }`) is snapshotted too.
run!(trigger_read_by_another_spelling_is_snapshotted,
    |v: Result<&Value>| matches!(v, Ok(Value::String(s)) if s == "started 0"),
    "/test.gx" => r#"
        mod m;
        use m::t;
        let result = seq t {
            let w = sys::time::timer(duration:70.ms, false);
            "started [m::t]"
        }
    "#,
    "/test/m.gx" => r#"
        let mut t = 0;
        t <- select t { k if k < 4 => (k ~ t) + 1, _ => never() }
    "#; FuseExpect::Jit);

run!(sample_bank_cleared_at_seq_rebirth, r#"{
    let mut step = 0;
    step <- select step { s if s < 16 => s + 1, _ => never() };
    let go = select step { 1 | 8 => step, _ => never() };
    let ev = select step { 3 => step, _ => never() };
    let cancel = select step { 5 => null, _ => never() };
    let mut v = never();
    v <- select step { 10 => 100, _ => never() };
    let result = seq go; abort(cancel) { let r = live(ev ~ v); r };
    let mut completed = 0;
    completed <- result ~ completed + 1;
    select step { 16 => completed, _ => never() }
}"#, is(Value::I64(0)); FuseExpect::Jit);

run!(nested_seq_in_seqq_takes_own_entry, r#"{
    let mut step = 0;
    step <- select step { n if n < 12 => n + 1, _ => never() };
    let mut x = 1;
    let mut ready = false;
    x <- select step { 4 => 2, _ => never() };
    ready <- select step { 5 => true, _ => never() };
    let go = 0;
    seqq go {
        until live(ready);
        let a = x;
        let b = seq { x };
        (a, b)
    }
}"#, prints("[i64:1, i64:2]"); FuseExpect::Jit);

run!(step_waits_for_untaken_arm, r#"{
    let mut step = 0;
    step <- select step { n if n < 8 => n + 1, _ => never() };
    let mode: [`A, `B] = `A;
    let present = 1;
    let absent = never<i64>();
    let mut completed = 0;
    let go = 0;
    let result = seq go { select mode { `A => present, `B => absent } };
    completed <- result ~ completed + 1;
    select step { 8 => completed, _ => never() }
}"#, is(Value::I64(0)); FuseExpect::Jit);

run!(step_reads_present_values_when_untaken_arm_arrives, r#"{
    let mut step = 0;
    step <- select step { n if n < 8 => n + 1, _ => never() };
    let mode: [`A, `B] = `A;
    let present = step;
    let mut absent = never<i64>();
    absent <- select step { 4 => 100, _ => never() };
    let go = 0;
    seq go { select mode { `A => present, `B => absent } }
}"#, is(Value::I64(5)); FuseExpect::Jit);

// A function a seq's body makes prints the names its program wrote, not the
// cells the lowering renamed them to.
run!(seq_function_prints_written_names, r#"{
    let pt = {x: 1, y: 2};
    let f = seq let {x, y} = pt { |x| x + y };
    "[f]"
}"#, prints(r#""|x| x + y""#); FuseExpect::Jit);

// A step's entry snapshot of a variable, a seqq's capture, a with's error
// and a connect's target print as the names the program wrote.
run!(seq_step_function_prints_written_names, r#"{
    let mut y = 2;
    let r = &mut y;
    let go = 1;
    let f = seq go { |x| x + y };
    let g = seq go { |x| *r <- x };
    let pt = {a: 1};
    let h = seq let mut {a} = pt { |x| a <- x };
    let q = seqq go { |x| x + y + go };
    let w = seq go { let v = try { error(`E)? } with(e) { |x| e }; v };
    "[f] [g] [h] [q] [w]"
}"#, prints(r#""|x| x + y |x| *r <- x |x| a <- x |x| x + y + go |x| e""#); FuseExpect::Jit);

// A trigger spelled as a module path prints as the path it was written.
run!(
    seq_function_prints_written_module_path,
    |v: Result<&Value>| matches!(v, Ok(Value::String(s)) if s == "|x| x + m::t"),
    "/test.gx" => r#"
        mod m;
        let f = seq m::t { |x| x + m::t };
        let result = "[f]"
    "#,
    "/test/m.gx" => r#"let t = 0"#; FuseExpect::Jit);

run!(
    seq_deferred_collection_wake_in_fresh_frame,
    r#"{
    let in0 = 0;
    let in1 = 1;
    let tm_f = |_: i64| {
        let a = seq in0 {
            let _ = await(in1);
            (in0, {
                let n = array::iter([0, 1, 2, 3, 4, 5]);
                let tab = { let t = |_: i64| uniq(select n { 3 => `B, _ => `A }); t(0) };
                let click = select n { 1 => null, 2 => null, _ => never() };
                let h = |ev: Any| -> i64 {
                    let mut c = array::fold([1, 1], 0, |a, x| a + x);
                    c <- ev ~ c + 10;
                    c
                };
                let r = select tab { `A => h(click), `B => 0 };
                select n { 5 => r, _ => never() }
            })
        };
        a
    };
    let (_, v) = ({ let g = |#d = tm_f, _: i64| d; g(0) })(0);
    v
}"#,
    is(Value::I64(12)); FuseExpect::None
);

run!(
    seq_dynamic_callee_wake_in_fresh_frame,
    r#"{
    let in0 = 0;
    let in1 = 1;
    let f = select in0 == 0 { true => |x: i64| x + 1, false => |x: i64| x + 2 };
    let tm_f = |_: i64| {
        let a = seq in0 {
            let _ = await(in1);
            (in0, {
                let n = array::iter([0, 1, 2, 3, 4, 5]);
                let tab = { let t = |_: i64| uniq(select n { 3 => `B, _ => `A }); t(0) };
                let click = select n { 1 => null, 2 => null, _ => never() };
                let h = |ev: Any| -> i64 {
                    let mut c = f(1);
                    c <- ev ~ c + 10;
                    c
                };
                let r = select tab { `A => h(click), `B => 0 };
                select n { 5 => r, _ => never() }
            })
        };
        a
    };
    let (_, v) = ({ let g = |#d = tm_f, _: i64| d; g(0) })(0);
    v
}"#,
    is(Value::I64(12)); FuseExpect::Jit
);

run!(
    seq_dynamic_callee_wake_then_replace_not_born,
    r#"{
    let go = 0;
    let run = |away: i64, replace_at: i64| {
        let mut born = 0;
        let mut f = |x: i64| x + 1;
        let (_, res) = seq go {
            (
                go,
                {
                    let n = array::iter([0, 1, 2, 3, 4, 5, 6, 7, 8]);
                    let page = |_: i64| -> [`A, `B] uniq(select n {
                        m if m == away => `B,
                        _ => `A
                    });
                    let tab = page(0);
                    let call = |ev: Any| -> i64 { let _ = ev; f(1) };
                    f <- select n {
                        m if m == replace_at => |x: i64| { born <- 1; x + 7 },
                        _ => never()
                    };
                    let r = select tab { `A => call(n), `B => 0 };
                    select n { 8 => (r, live(born)), _ => never() }
                }
            )
        };
        res
    };
    (
        run(-1, 5),
        run(3, 5),
        run(-1, 2),
        run(3, 2),
        run(-1, 3),
        run(3, 3)
    )
}"#,
    prints("[[i64:8, i64:0], [i64:8, i64:0], [i64:8, i64:0], [i64:8, i64:0], [i64:8, i64:0], [i64:8, i64:0]]");
    FuseExpect::Jit
);

run!(
    seq_deferred_collection_first_bind_in_wake_arm,
    r#"{
    let in0 = 0;
    let in1 = 1;
    let tm_f = |_: i64| seq in0 {
        let _ = await(in1);
        (in0, {
            let n = array::iter([0, 1, 2, 3, 4, 5, 6]);
            let tab = { let t = |_: i64| uniq(select n { 3 => `B, _ => `A }); t(0) };
            let click = select n { 1 => null, _ => never() };
            let h = |ev: Any| -> i64 {
                let _ = ev;
                select n {
                    m if m >= 4 => {
                        let mut c = 99;
                        c <- array::fold([1, 1], 0, |acc, x| acc + x);
                        c
                    },
                    _ => 0
                }
            };
            let r = select tab { `A => h(click), `B => 0 };
            select n { 6 => r, _ => never() }
        })
    };
    let (_, v) = ({ let g = |#d = tm_f, _: i64| d; g(0) })(0);
    v
}"#,
    is(Value::I64(99)); FuseExpect::None
);

run!(
    seq_dynamic_callee_bottom_on_wake_not_born,
    r#"{
    let go = 0;
    let run = |away: i64| {
        let mut born = 0;
        let f0 = |x: i64| { born <- 1; x + 1 };
        let (_, res) = seq go {
            (
                go,
                {
                    let n = array::iter([0, 1, 2, 3, 4, 5, 6, 7, 8]);
                    let page = |_: i64| -> [`A, `B] uniq(select n {
                        m if m == away => `B,
                        _ => `A
                    });
                    let tab = page(0);
                    let f_live = select n { 4 => never(), _ => f0 };
                    let call = |ev: Any| -> i64 { let _ = ev; f_live(1) };
                    born <- select n { 1 => 0, _ => never() };
                    let r = select tab { `A => call(n), `B => 0 };
                    select n { 8 => (r, live(born)), _ => never() }
                }
            )
        };
        res
    };
    (run(-1), run(3))
}"#,
    prints("[[i64:2, i64:0], [i64:2, i64:0]]");
    FuseExpect::Jit
);

run!(
    seq_dynamic_callee_gone_before_sleep_and_first_on_wake_not_born,
    r#"{
    let go = 0;
    let gone = |away: i64| {
        let mut born = 0;
        let f = |x: i64| { born <- 1; x + 1 };
        let (_, res) = seq go {
            (
                go,
                {
                    let n = array::iter([0, 1, 2, 3, 4, 5, 6, 7, 8]);
                    let page = |_: i64| -> [`A, `B] uniq(select n {
                        m if m == away => `B,
                        _ => `A
                    });
                    let tab = page(0);
                    let live_f = select n { m if m >= 2 && m <= 4 => never(), _ => f };
                    let call = |ev: Any| -> i64 { let _ = ev; live_f(1) };
                    born <- select n { 1 => 0, _ => never() };
                    let r = select tab { `A => call(n), `B => 0 };
                    select n { 8 => (r, live(born)), _ => never() }
                }
            )
        };
        res
    };
    let first = |away: i64| {
        let mut born = 0;
        let f = |x: i64| { born <- 1; x + 1 };
        let g = |x: i64| x + 50;
        let (_, res) = seq go {
            (
                go,
                {
                    let n = array::iter([0, 1, 2, 3, 4, 5, 6, 7, 8]);
                    let page = |_: i64| -> [`A, `B] uniq(select n {
                        m if m == away => `B,
                        _ => `A
                    });
                    let tab = page(0);
                    let live_f = select n { 100 => g, _ => f };
                    let call = |ev: Any| -> i64 {
                        let _ = ev;
                        select n { m if m >= 4 => live_f(1), _ => 0 }
                    };
                    let r = select tab { `A => call(n), `B => 0 };
                    select n { 8 => (r, live(born)), _ => never() }
                }
            )
        };
        res
    };
    let waiting = |away: i64| {
        let mut born = 0;
        let f = |x: i64| { born <- 1; x + 1 };
        let (_, res) = seq go {
            (
                go,
                {
                    let n = array::iter([0, 1, 2, 3, 4, 5, 6, 7, 8]);
                    let page = |_: i64| -> [`A, `B] uniq(select n {
                        m if m == away => `B,
                        _ => `A
                    });
                    let tab = page(0);
                    let live_f = select n { m if m < 5 => never(), _ => f };
                    let call = |ev: Any| -> i64 { let _ = ev; live_f(1) };
                    let r = select tab { `A => call(n), `B => 0 };
                    select n { 8 => (r, live(born)), _ => never() }
                }
            )
        };
        res
    };
    (gone(-1), gone(3), first(-1), first(3), waiting(-1), waiting(3))
}"#,
    prints("[[i64:2, i64:0], [i64:2, i64:0], [i64:2, i64:0], [i64:2, i64:0], [i64:2, i64:1], [i64:2, i64:1]]");
    FuseExpect::Jit
);

run!(
    seq_dynamic_callee_bottom_then_replacement_born,
    r#"{
    let mut n = 0;
    n <- select n { m if m < 6 => m + 1, _ => never() };
    let slow = |x: i64| -> i64 never(x);
    let load = |x: i64| -> i64 1 ~ (x + 1);
    let f = select n { 3 => never(), m if m > 3 => load, _ => slow };
    let go = 0;
    let mut done = 0;
    done <- seq go { f(1) };
    select n { 6 => done, _ => never() }
}"#,
    is(Value::I64(2)); FuseExpect::Jit
);

run!(
    seq_parens_block_write_completes_before_step_ends,
    r#"{
    let mut n = 0;
    n <- select n { m if m < 4 => m + 1, _ => never() };
    let t = select n { 2 => true, _ => never() };
    let go = 0;
    let mut a = 0;
    let r = seq go { ({ let x = t ~ 3; a <- x; 7 }) };
    r ~ a
}"#,
    is(Value::I64(3)); FuseExpect::Jit
);

run!(
    seq_unnamed_polymorphic_lambda_refused,
    r#"{
    let go = 0;
    seq go { 'a: Discernible |x: 'a| x }
}"#,
    refused("a type variable ('a) on an unnamed lambda cannot be generalized");
    FuseExpect::None
);

run!(
    seq_block_unnamed_polymorphic_lambda_refused,
    r#"{
    let go = 0;
    let mut a = 0;
    seq go { { let x = 3; a <- x; 'a: Discernible |x: 'a| x } }
}"#,
    refused("a type variable ('a) on an unnamed lambda cannot be generalized");
    FuseExpect::None
);

run!(
    seq_parens_block_unnamed_polymorphic_lambda_refused,
    r#"{
    let go = 0;
    let mut a = 0;
    seq go { ({ let x = 3; a <- x; 'a: Discernible |x: 'a| x }) }
}"#,
    refused("a type variable ('a) on an unnamed lambda cannot be generalized");
    FuseExpect::None
);

run!(
    on_unnamed_polymorphic_lambda_refused,
    r#"on ('a: Discernible |x: 'a| x) { 1 }"#,
    refused("a type variable ('a) on an unnamed lambda cannot be generalized");
    FuseExpect::None
);

run!(
    seq_bound_sampled_and_live_generic_lambda,
    r#"{
    let go = 1;
    seq go {
        let f = go ~ 'a: Any |x: 'a| x;
        let g = go ~! 'a: Any |x: 'a| x;
        let h = live('a: Any |x: 'a| x);
        let u = go ~ |x| x;
        let mapped = array::map([1, 2], f);
        (f(1), f("a"), g(2), g("b"), h(3), h("c"), u(4), u("d"), mapped)
    }
}"#,
    prints(r#"[i64:1, "a", i64:2, "b", i64:3, "c", i64:4, "d", [i64:1, i64:2]]"#);
    FuseExpect::Jit
);

run!(
    seqq_generic_lambda_captures_outer_and_trigger,
    r#"{
    let go = 0;
    let k: i64 = 3;
    let k_plain = 4;
    let mut m = 0;
    let a = seqq go {
        let _ = m;
        let f = 'a: Any |x: 'a| (k, x);
        let u = |x| (k_plain, x);
        let g = 'a: Any |x: 'a| (go, x);
        (f(1), f("a"), u(2), u("b"), g(3), g("c"))
    };
    let b = seqq let t = go {
        let f = 'a: Any |x: 'a| (t, x);
        (f(1), f("a"))
    };
    (a, b)
}"#,
    prints(r#"[[[i64:3, i64:1], [i64:3, "a"], [i64:4, i64:2], [i64:4, "b"], [i64:0, i64:3], [i64:0, "c"]], [[i64:0, i64:1], [i64:0, "a"]]]"#);
    FuseExpect::Jit
);

run!(
    seq_generic_lambda_captures_trigger,
    r#"{
    let go = 10;
    let a = seq go {
        let f = 'a: Any |x: 'a| (go, x);
        let u = |x| (go, x);
        (f(1), f("a"), u(2), u("b"))
    };
    let b = seq let g = go {
        let f = 'a: Any |x: 'a| (g, x);
        (f(1), f("a"))
    };
    let c = seq let (p, q) = (1, "hi") {
        let f = 'a: Any |x: 'a| (p, q, x);
        (f(1), f("a"))
    };
    (a, b, c)
}"#,
    prints(r#"[[[i64:10, i64:1], [i64:10, "a"], [i64:10, i64:2], [i64:10, "b"]], [[i64:10, i64:1], [i64:10, "a"]], [[i64:1, "hi", i64:1], [i64:1, "hi", "a"]]]"#);
    FuseExpect::Jit
);

run!(
    generic_lambda_captures_polymorphic_call_result,
    r#"{
    let id = 'a: Any |x: 'a| x;
    let y = id(3);
    let k: i64 = 5;
    let q = core::queue(#clock: true, (0, (k, 0)));
    let z = q.1.0;
    let f = 'b: Any |w: 'b| (y, z, w);
    (f(1), f("a"))
}"#,
    prints(r#"[[i64:3, i64:5, i64:1], [i64:3, i64:5, "a"]]"#);
    FuseExpect::Jit
);

run!(
    seqq_generic_lambda_mutable_capture_names_written_var,
    r#"{
    let go = 0;
    let mut k = 3;
    seqq go { let f = 'a: Any |x: 'a| (k, x); f(1) }
}"#,
    refused("a generic function cannot capture `k` whose type is not yet decided: annotate `k` where it is bound");
    FuseExpect::None
);

run!(
    seq_generic_lambda_mutable_trigger_names_written_var,
    r#"{
    let mut go = 0;
    seq go { let f = 'a: Any |x: 'a| (go, x); f(1) }
}"#,
    refused("a generic function cannot capture `go` whose type is not yet decided: annotate `go` where it is bound");
    FuseExpect::None
);

run!(
    seq_let_mut_trigger_generic_capture_names_written_var,
    r#"{
    let go = 0;
    seq let mut g = go { let f = 'a: Any |x: 'a| (g, x); f(1) }
}"#,
    refused("a generic function cannot capture `g` whose type is not yet decided: annotate `g` where it is bound");
    FuseExpect::None
);

run!(
    seq_arm_sleep_wake_replacement_not_born,
    r#"{
    let mut n = 0;
    n <- select n { m if m < 12 => m + 1, _ => never() };
    let go = 0;
    let mut born_a = 0;
    let mut born_b = 0;
    let a = |x: i64| -> i64 { born_a <- 1; never(x) };
    let b = |x: i64| -> i64 { born_b <- 1; x + 1 };
    let h = select n { m if m > 7 => b, _ => a };
    let tab = uniq(n == 3 || n == 4);
    let outer = |x: i64| -> i64 {
        let q = select tab { true => 0, false => h(x) };
        select n { 11 => q, _ => never() }
    };
    let r = seq go { until live(n) > 1; outer(5) };
    r ~ (r, born_a, born_b)
}"#,
    prints("[i64:6, i64:1, i64:0]");
    FuseExpect::Jit
);

run!(
    seq_step_mut_fn_arg_snapshot_at_entry,
    r#"{
    let mut n = 0;
    n <- select n { m if m < 12 => m + 1, _ => never() };
    let go = 0;
    let num = |v: i64| select n { 9 => v, _ => never() };
    let fun = |g, v: i64| { let q = g(v); select n { 9 => q, _ => never() } };
    let rn = seq go {
        let r = {
            let mut v = 1;
            v <- once(select live(n) { t@ 5 => t ~ 100, _ => never() });
            num(v)
        };
        r
    };
    let rf = seq go {
        let r = {
            let mut f = |x: i64| x;
            f <- once(select live(n) { t@ 5 => t ~ |x: i64| x + 99, _ => never() });
            fun(f, 1)
        };
        r
    };
    (rn, rf)
}"#,
    prints("[i64:1, i64:1]");
    FuseExpect::Jit
);

run!(
    seq_capture_inflow_follows_from_provenance,
    r#"{
    let fz = |p| {
        let y = select select 0 == 1 { true => 1.5, false => p } { q => q };
        let g = |z| { let k = y; z };
        g(1);
        y
    };
    (fz(1), fz("s"))
}"#,
    prints(r#"[i64:1, "s"]"#);
    FuseExpect::Jit
);

run!(
    seqq_mono_capture_note_names_written_var,
    r#"{
    let go = 0;
    let mut k = 3;
    seqq go { let f = |x| { let j = k; x + x }; (f(1), f(1.5)) }
}"#,
    refused("`f` was not generalized because it captures `k` whose type is not yet decided: annotate `k` where it is bound");
    FuseExpect::None
);

run!(
    seq_mono_capture_mutable_trigger_note_names_written_var,
    r#"{
    let mut go = 0;
    seq go { let f = |x| { let j = go; x + x }; (f(1), f(1.5)) }
}"#,
    refused("`f` was not generalized because it captures `go` whose type is not yet decided: annotate `go` where it is bound");
    FuseExpect::None
);

run!(
    seq_let_mut_trigger_mono_capture_note_names_written_var,
    r#"{
    let go = 0;
    seq let mut g = go { let f = |x| { let j = g; x + x }; (f(1), f(1.5)) }
}"#,
    refused("`f` was not generalized because it captures `g` whose type is not yet decided: annotate `g` where it is bound");
    FuseExpect::None
);

// Step-entry fires (`#seqpc` and `#seqs...`) are tracked per consumer in a
// step's select, so an earlier arm reading them does not steal them from a
// later arm's call or write, including nested step selects and across runs.
run!(
    t_seq_01_later_arm_call_and_write_issued_across_runs,
    r#"{
    let mut step = 0;
    step <- select step { n if n < 45 => n + 1, _ => never() };
    let ready = (step >= 10 && step < 20) || step >= 30;
    let inner = (step >= 14 && step < 20) || step >= 34;
    let start = select step { 4 => 1, 24 => 2, _ => never() };
    let mut msg = 5;
    msg <- select step { 20 => 9, _ => never() };
    let mut note_n = 0;
    let note = |m: i64| -> i64 { note_n <- m ~ note_n + 1; m };
    let send = |m: i64| -> i64 m * 10;
    let hello = || -> i64 77;
    let mut wrote = [];
    let a = seq start {
        select live(ready) {
            false => { note(msg); never() },
            true => send(msg)
        }
    };
    let b = seq start {
        select live(ready) {
            false => { note(msg); never() },
            true => hello()
        }
    };
    let c = seq start {
        select live(ready) {
            false => { note(msg); never() },
            true => { wrote <- array::push(wrote, msg); msg }
        }
    };
    let d = seq start {
        select live(ready) {
            false => { note(msg); never() },
            true => select live(inner) {
                false => { note(msg); never() },
                true => send(msg)
            }
        }
    };
    let mut ra = []; ra <- a ~ array::push(ra, a);
    let mut rb = []; rb <- b ~ array::push(rb, b);
    let mut rc = []; rc <- c ~ array::push(rc, c);
    let mut rd = []; rd <- d ~ array::push(rd, d);
    select step { 44 => (ra, rb, rc, rd, wrote), _ => never() }
}"#,
    prints("[[i64:50, i64:90], [i64:77, i64:77], [i64:5, i64:9], [i64:50, i64:90], [i64:5, i64:9]]");
    FuseExpect::Jit
);

// A guard in a step's select receives its own per-consumer step-entry delivery
// on first reach (without stealing its arm's delivery), across runs.
run!(
    t_seq_02_guard_call_issued_on_first_reach_across_runs,
    r#"{
    let mut step = 0;
    step <- select step { n if n < 45 => n + 1, _ => never() };
    let start = select step { 2 => 1, 22 => 2, _ => never() };
    let limit = 5;
    let under = |n: i64| -> bool n < 50;
    let send = |m: i64| -> i64 m * 10;
    let delayed = |k: i64| -> i64 select step {
        n if (k == 1 && n == 8) || (k == 2 && n == 28) => k,
        _ => never()
    };
    let a = seq start {
        select delayed(start) {
            n if under(limit) => send(limit),
            _ => 0
        }
    };
    let b = seq start {
        select delayed(start) {
            n if str::len("abc") == 3 => n * 100,
            _ => 0
        }
    };
    let c = seq start {
        select live(step) {
            n if (start == 1 && n < 10) || (start == 2 && n < 30) => never(),
            n if under(n) => send(limit),
            _ => 0
        }
    };
    let mut ra = []; ra <- a ~ array::push(ra, a);
    let mut rb = []; rb <- b ~ array::push(rb, b);
    let mut rc = []; rc <- c ~ array::push(rc, c);
    select step { 44 => (ra, rb, rc), _ => never() }
}"#,
    prints("[[i64:50, i64:50], [i64:100, i64:200], [i64:50, i64:50]]");
    FuseExpect::Jit
);

// Enclosing select pattern binds are tracked as ordinary inputs: awaiting a
// pattern bind receives missed fires, and reading one half of a tuple
// scrutinee does not spend a sibling's pending fire.
run!(
    c_select_wake_03_await_enclosing_pattern_bind_and_tuple_sibling,
    r#"{
    let mut step = 0;
    step <- select step { n if n < 16 => n + 1, _ => never() };
    let a = 1;
    let mut ev = 0;
    ev <- select step { 5 => 10, 11 => 20, _ => never() };
    let ready = select step { n if n >= 8 => true, _ => false };
    let go = select step { 2 => 1, _ => never() };
    let bind = select ev { x => seq go { until live(ready); let v = await(x); v } };
    let pair_bind = select (a, ev) {
        (x, _) => seq go { until live(ready); let k = x; let v = await(ev); v * k }
    };
    let mut lb = []; lb <- once(bind) ~ array::push(lb, bind);
    let mut lp = []; lp <- once(pair_bind) ~ array::push(lp, pair_bind);
    select step { 15 => (lb, lp), _ => never() }
}"#,
    prints("[[i64:10], [i64:10]]");
    FuseExpect::Jit
);

// `await(e)` preserves an event that fired while an earlier step ran or in the
// trigger's own cycle even if `e` goes bottom before (or on) the cycle `await`
// is entered, and drops pre-run values on the next run.
run!(
    x_on_fresh_02_await_preserves_event_after_stream_bottoms,
    r#"{
    let mut step = 0;
    step <- select step { n if n < 30 => n + 1, _ => never() };
    let mut msg: [`Reply(i64), `Progress] = `Progress;
    msg <- select step {
        2 => `Reply(30),
        3 => `Progress,
        14 => `Reply(60),
        15 => `Progress,
        22 => `Reply(90),
        23 => `Progress,
        _ => never()
    };
    let reply = select msg { `Reply(n) => n, `Progress => never() };
    let t_early = select step { 1 => 1, 18 => 2, _ => never() };
    let a = seq t_early {
        until live(step) >= (select t_early { 1 => 5, _ => 25 });
        let r = await(reply);
        r
    };
    // Event arrives in trigger cycle (14) and goes bottom on entry cycle (15).
    let t_same = select step { 14 => null, _ => never() };
    let b = seq t_same { let r = await(reply); r };
    let mut ra = []; ra <- a ~ array::push(ra, a);
    let mut rb = []; rb <- b ~ array::push(rb, b);
    select step { 29 => (ra, rb), _ => never() }
}"#,
    prints("[[i64:30, i64:90], [i64:60]]");
    FuseExpect::Jit
);

// `await(e)` inside a nested or called seq ignores catch-up deliveries
// injected by the enclosing step or FreshFrame, while still taking a genuine
// fire in its trigger cycle.
run!(
    x_engine_seq_errors_02_nested_and_called_seq_await_drops_prerun_event,
    r#"{
    let mut step = 0;
    step <- select step { n if n < 65 => n + 1, _ => never() };
    let go = select step { k@ 3 => k, k@ 30 => k, _ => never() };
    let mut req = never();
    let mut d1 = never();
    d1 <- req ~ req * 100;
    let mut reply = never();
    reply <- d1;
    let ask = |n: i64| seq n { req <- n; let r = await(reply); r };
    let v = seq go { let a = ask(go + 1); let b = ask(go + 2); let c = ask(go + 3); (a, b, c) };

    let mut lines = never<string>();
    lines <- select step { 2 => "greeting", 10 => "reply", _ => never() };
    let go2 = select step { 6 => null, _ => never() };
    let request = |cmd: string| seq cmd { let r = await(lines); r };
    let nested = seq go2 { let r = seq { let l = await(lines); l }; r };
    let called = seq go2 { let r = request("GET"); r };
    let queued = seq go2 { let r = seqq go2 { let l = await(lines); l }; r };

    // Genuine fire in the inner trigger cycle (10) is still taken.
    let go3 = select step { 9 => null, _ => never() };
    let same_cycle = seq go3 { let r = seq { let l = await(lines); l }; r };

    let mut rv = []; rv <- v ~ array::push(rv, v);
    select step { 64 => (rv, nested, called, queued, same_cycle), _ => never() }
}"#,
    prints(r#"[[[i64:400, i64:500, i64:600], [i64:3100, i64:3200, i64:3300]], "reply", "reply", "reply", "reply"]"#);
    FuseExpect::Jit
);

// An arm or guard entered in the update of a step's birth stays in the call's
// FreshFrame so dynamically bound callees receive their standing captures.
run!(
    c_callsite_03_dynamic_callee_in_arm_and_guard_born_with_step,
    r#"{
    let mut step = 0;
    step <- select step { n if n < 20 => n + 1, _ => never() };
    let go = select step { 2 => 1, 10 => 2, _ => never() };
    let mode: [`Local, `Off] = `Local;
    let seed = 42;
    let read_seed = |_: i64| -> i64 once(seed);
    let read_dyn = select mode { `Local => read_seed, `Off => |_: i64| -> i64 0 };
    let in_arm = |f: fn(i64) -> i64, u: i64| -> i64 select u {
        n if n > 0 => f(n),
        _ => 0
    };
    let in_guard = |f: fn(i64) -> i64, u: i64| -> i64 select u {
        n if f(n) == 42 => n,
        _ => 0
    };
    let a = seq go { in_arm(read_seed, go) };
    let b = seq go { in_arm(read_dyn, go) };
    let c = seq go { in_guard(read_seed, go) };
    let d = seq go { in_guard(read_dyn, go) };
    let mut ra = []; ra <- a ~ array::push(ra, a);
    let mut rb = []; rb <- b ~ array::push(rb, b);
    let mut rc = []; rc <- c ~ array::push(rc, c);
    let mut rd = []; rd <- d ~ array::push(rd, d);
    select step { 19 => (ra, rb, rc, rd), _ => never() }
}"#,
    prints("[[i64:42, i64:42], [i64:42, i64:42], [i64:1, i64:2], [i64:1, i64:2]]");
    FuseExpect::Jit
);

// A select inside a step's callee whose arm or guard is entered after the
// issue starts its state afresh on rebirth without firing constants, across
// node-walk and fused arms.
run!(
    c_callsite_01_late_arm_and_guard_rebirth_without_firing_constants,
    r#"{
    let mut step = 0;
    step <- select step { n if n < 45 => n + 1, _ => never() };
    let go = select step { 2 => 1, 16 => 2, 30 => 3, _ => never() };
    let stage1 = |n: i64| -> [i64, Error<`Miss(i64)>] once(select step {
        s if (n == 1 && s == 6) || (n == 2 && s == 20) || (n == 3 && s == 34) => error(`Miss(n)),
        _ => never()
    });
    let stage2 = |n: i64| -> i64 once(select step {
        s if (n == 1 && s == 9) || (n == 2 && s == 23) || (n == 3 && s == 37) => n * 100,
        _ => never()
    });
    let mut const_flag = 0;
    let load = |n: i64| -> (i64, i64, i64) select stage1(n) {
        error as e if count(e) == 1 => {
            const_flag <- 1;
            let mut acc = 0;
            acc <- e ~ acc + 10;
            let r = stage2(e ~ n);
            (r, count(e), r ~ acc)
        },
        _ => (0, 0, 0)
    };
    // Also exercise a fused late arm containing a loop over a local array.
    let load_fused = |n: i64| -> i64 select stage1(n) {
        error as e => {
            let xs = [n, n + 1];
            e ~ array::fold(xs, 0, |a, x| a + x)
        },
        _ => 0
    };
    let a = seq go { load(go) };
    let b = seq go { load_fused(go) };
    let mut ra = []; ra <- a ~ array::push(ra, a);
    let mut rb = []; rb <- b ~ array::push(rb, b);
    select step { 44 => (ra, rb, const_flag), _ => never() }
}"#,
    prints("[[[i64:100, i64:1, i64:10], [i64:200, i64:1, i64:10], [i64:300, i64:1, i64:10]], [i64:3, i64:5, i64:7], i64:0]");
    FuseExpect::Jit
);

// Async two-stage `read_all` in a step's callee returns each run's fallback
// file rather than run 0's cached result.
run!(
    c_callsite_01_late_arm_async_read_all_reborn,
    r#"{
    let td = sys::fs::tempdir::create(null)$;
    let dir = sys::fs::tempdir::path(td);
    let mut run_id = 0;
    let load = |n: i64| -> string select sys::fs::read_all("[dir]/primary-[n]") {
        error as e => sys::fs::read_all(e ~ "[dir]/fallback-[n]")$,
        s => s
    };
    let out = seq run_id {
        let n = run_id;
        sys::fs::write_all(#path: "[dir]/fallback-[n]", "file [n]")$;
        load(n)
    };
    run_id <- select out {
        "file 0" => 1,
        "file 1" => 2,
        _ => never()
    };
    let mut results = [];
    results <- out ~ array::push(results, out);
    select results { [_, _, _] => results, _ => never() }
}"#,
    prints(r#"["file 0", "file 1", "file 2"]"#);
    FuseExpect::Jit
);

// An arm of a step's select taken twice in one run issues a call once per run
// if it already answered, and re-issues it as a fresh call if arm sleep
// aborted it before answering.
run!(
    x_seq_sampling_04_step_arm_reentry_issues_once_unless_aborted,
    r#"{
    let mut step = 0;
    step <- select step { n if n < 45 => n + 1, _ => never() };
    let level = select step { 5 | 7 | 9 | 25 | 27 => 1, _ => 0 };
    let t = select step { 3 => 1, 23 => 2, _ => never() };
    let mut calls = 0;
    let bump = |v: i64| -> i64 { calls <- v ~ calls + 1; v };
    let mut w = never<i64>();
    let writes = count(w);
    let a = seq t {
        select live(level) {
            0 => {
                bump(t);
                w <- t;
                select live(step) {
                    n if (t == 1 && n > 13) || (t == 2 && n > 33) => n,
                    _ => never()
                }
            },
            _ => never()
        }
    };
    // Aborted before answering: sleep at step 6 aborts the slow call (which
    // would only answer at step 10); re-entry at step 8 re-issues it fresh
    // (firing its constant `started <- 1`) and it completes at step 12.
    let busy = select step { 6 | 7 => true, _ => false };
    let mut started = 0;
    let slow = |v: i64| -> i64 {
        let born = once(1);
        started <- born ~ started + 1;
        select step { 12 => v * 10, _ => never() }
    };
    let t2 = select step { 4 => 7, _ => never() };
    let b = seq t2 {
        select live(busy) {
            false => slow(t2),
            true => never()
        }
    };
    let mut ra = []; ra <- a ~ array::push(ra, a);
    select step { 44 => (ra, calls, writes, b, started), _ => never() }
}"#,
    prints("[[i64:14, i64:34], i64:2, i64:2, i64:70, i64:2]");
    FuseExpect::Jit
);

// `MapQ`, `FoldQ` (over a bottom-on-entry source) and `seqq` inside a late arm
// of a step's callee reset their slot/credit state on `View::Reborn`.
run!(
    c_callsite_01_late_arm_mapq_foldq_and_seqq_reborn,
    r#"{
    let mut step = 0;
    step <- select step { n if n < 48 => n + 1, _ => never() };
    let go = select step { 2 => 1, 16 => 2, 30 => 3, _ => never() };
    let stage1 = |n: i64| -> [i64, Error<`Miss(i64)>] once(select step {
        s if (n == 1 && s == 6) || (n == 2 && s == 20) || (n == 3 && s == 34) => error(`Miss(n)),
        _ => never()
    });
    let load_coll = |n: i64| -> (Array<i64>, i64) select stage1(n) {
        error as e => {
            let mut xs: Array<i64> = never();
            xs <- e ~ [n, n + 1];
            (array::map(xs, |x| count(x)), array::fold(xs, 0, |a, x| a + count(x)))
        },
        _ => ([], 0)
    };
    let load_seqq = |n: i64| -> i64 select stage1(n) {
        error as e => seqq e {
            let x = n * 10;
            x + 1
        },
        _ => 0
    };
    let a = seq go { load_coll(go) };
    let b = seq go { load_seqq(go) };
    let mut ra = []; ra <- a ~ array::push(ra, a);
    let mut rb = []; rb <- b ~ array::push(rb, b);
    select step { 47 => (ra, rb), _ => never() }
}"#,
    prints("[[[[i64:1, i64:1], i64:2], [[i64:1, i64:1], i64:2], [[i64:1, i64:1], i64:2]], [i64:11, i64:21, i64:31]]");
    FuseExpect::Jit
);

// `MapQ` (array/map) and `FoldQ` with element-ignoring callbacks over a
// late-arriving collection answer in every run of a seq step.
run!(
    rev1227_29_second_run_collection_element_ignoring_callback,
    r#"{
    let mut step = 0;
    step <- select step { n if n < 70 => n + 1, _ => never() };
    let go = select step { 3 => 1, 23 => 2, 43 => 3, _ => never() };
    let fetch = |x: i64| -> Array<string> { let mut a = never(); a <- ["row [x]", "row [x + 1]"]; a };
    let fetch_map = |x: i64| -> Map<string, i64> { let mut a = never(); a <- {"a" => x, "b" => x + 1}; a };
    let save = |x: Array<Any>| -> i64 { let mut a = never(); a <- array::len(x); a };
    let name = "none";
    let a = |x: i64| select fetch(x) { rows => save(array::map(rows, |_| {name: &name, on: false})) };
    let b = |x: i64| select fetch(x) { rows => save(array::map(rows, |_| false)) };
    let c = |x: i64| select fetch(x) { rows => { let n = array::fold(rows, 0, |n, _| { let mut one = 1; n + one }); save([n, n]) } };
    let d = |x: i64| select fetch_map(x) { m => save([map::len(map::map(m, |_| false))]) };
    let ra_v = seq go { let r = a(go); (go, r) };
    let rb_v = seq go { let r = b(go); (go, r) };
    let rc_v = seq go { let r = c(go); (go, r) };
    let rd_v = seq go { let r = d(go); (go, r) };
    let mut ra = []; ra <- ra_v ~ array::push(ra, ra_v);
    let mut rb = []; rb <- rb_v ~ array::push(rb, rb_v);
    let mut rc = []; rc <- rc_v ~ array::push(rc, rc_v);
    let mut rd = []; rd <- rd_v ~ array::push(rd, rd_v);
    select step { 69 => (ra, rb, rc, rd), _ => never() }
}"#,
    prints("[[[i64:1, i64:2], [i64:2, i64:2], [i64:3, i64:2]], [[i64:1, i64:2], [i64:2, i64:2], [i64:3, i64:2]], [[i64:1, i64:2], [i64:2, i64:2], [i64:3, i64:2]], [[i64:1, i64:1], [i64:2, i64:1], [i64:3, i64:1]]]");
    FuseExpect::Jit
);

// The first release of a `queuefn` in each run of a seq step runs in the birth
// cycle so calls on captured arguments in guards and arms fire in every run.
run!(
    rev1227_30_second_run_queuefn_captured_arg,
    r#"{
    let mut step = 0;
    step <- select step { n if n < 70 => n + 1, _ => never() };
    let go = select step { 3 => 1, 23 => 2, 43 => 3, _ => never() };
    let slow = |x: i64| { let mut a = never(); a <- x; a };
    let a = |x: i64| {
        let mut done = 0;
        let get = queuefn(#clock: done, |y: i64| { done <- y ~ y; select y { n if slow(x) > 0 => 10, _ => 0 } });
        get(x)
    };
    let b = |x: i64| {
        let mut done = 0;
        let get = queuefn(#clock: done, |y: i64| { done <- y ~ y; select y { n if slow(x) > 0 => n, _ => 0 } });
        get(x)
    };
    let c = |x: i64| {
        let mut done = 0;
        let get = queuefn(#clock: done, |y: i64| { done <- y ~ y; select y { 0 => 0, _ => slow(x) } });
        get(x)
    };
    let ra_v = seq go { let r = a(go); (go, r) };
    let rb_v = seq go { let r = b(go); (go, r) };
    let rc_v = seq go { let r = c(go); (go, r) };
    let mut ra = []; ra <- ra_v ~ array::push(ra, ra_v);
    let mut rb = []; rb <- rb_v ~ array::push(rb, rb_v);
    let mut rc = []; rc <- rc_v ~ array::push(rc, rc_v);
    select step { 69 => (ra, rb, rc), _ => never() }
}"#,
    prints("[[[i64:1, i64:10], [i64:2, i64:10], [i64:3, i64:10]], [[i64:1, i64:1], [i64:2, i64:2], [i64:3, i64:3]], [[i64:1, i64:1], [i64:2, i64:2], [i64:3, i64:3]]]");
    FuseExpect::Jit
);

// `await` ignores catch-up deliveries carried through pattern binds, `let`s,
// parameters, `filter`, and fused arithmetic, while taking genuine fires.
run!(
    rev1227_31_await_derived_stream_ignores_caught_up,
    r#"{
    let mut step = 0;
    step <- select step { n if n < 45 => n + 1, _ => never() };
    let go = select step { 3 => 1, 15 => 2, 27 => 3, _ => never() };
    let pat_r = {
        let mut req = 0; let mut wire = 0; wire <- req; let rep = wire * 10;
        let ask = |n: i64| select rep { m => seq n { req <- n; let r = await(m); r } };
        seq go { let x = ask(go); (go, x) }
    };
    let let_r = {
        let mut req = 0; let mut wire = 0; wire <- req; let rep = wire * 10;
        let ask = |n: i64| { let y = rep; seq n { req <- n; let r = await(y); r } };
        seq go { let x = ask(go); (go, x) }
    };
    let param_r = {
        let mut req = 0; let mut wire = 0; wire <- req; let rep = wire * 10;
        let ask = |n: i64, replies: i64| seq n { req <- n; let r = await(replies); r };
        seq go { let x = ask(go, live(rep)); (go, x) }
    };
    let filter_r = {
        let mut req = 0; let mut wire = 0; wire <- req; let rep = wire * 10;
        let ask = |n: i64| { let good = filter(rep, |v| v >= 0); seq n { req <- n; let r = await(good); r } };
        seq go { let x = ask(go); (go, x) }
    };
    let fused_r = {
        let mut req = 0; let mut wire = 0; wire <- req; let rep = wire * 10;
        let ask = |n: i64| { let y = rep + 1; seq n { req <- n; let r = await(y); r } };
        seq go { let x = ask(go); (go, x) }
    };
    let genuine_r = {
        let mut req = 0; let mut wire = 0; wire <- req; let rep = wire * 10;
        let ask = |n: i64| { let y = n + rep; seq n { req <- n; let r = await(y); r } };
        seq go { let x = ask(go); (go, x) }
    };
    let mut r1 = []; r1 <- pat_r ~ array::push(r1, pat_r);
    let mut r2 = []; r2 <- let_r ~ array::push(r2, let_r);
    let mut r3 = []; r3 <- param_r ~ array::push(r3, param_r);
    let mut r4 = []; r4 <- filter_r ~ array::push(r4, filter_r);
    let mut r5 = []; r5 <- fused_r ~ array::push(r5, fused_r);
    let mut r6 = []; r6 <- genuine_r ~ array::push(r6, genuine_r);
    select step { 44 => (r1, r2, r3, r4, r5, r6), _ => never() }
}"#,
    prints("[[[i64:1, i64:10], [i64:2, i64:20], [i64:3, i64:30]], [[i64:1, i64:10], [i64:2, i64:20], [i64:3, i64:30]], [[i64:1, i64:10], [i64:2, i64:20], [i64:3, i64:30]], [[i64:1, i64:10], [i64:2, i64:20], [i64:3, i64:30]], [[i64:1, i64:11], [i64:2, i64:21], [i64:3, i64:31]], [[i64:1, i64:1], [i64:2, i64:12], [i64:3, i64:23]]]");
    FuseExpect::Jit
);

// `CAUGHT_UP` propagates through fused select/block/constant/fastcall paths,
// `ByRef`/`Deref`/place references, `TargetWatch` ref equality, and 0-arg
// stateless builtins at step birth with JIT == interpreter parity.
run!(
    rev1227_31_await_caught_up_fusion_refs_and_nullary,
    r#"{
    let mut step = 0;
    step <- select step { n if n < 45 => n + 1, _ => never() };
    let go = select step { 3 => 1, 15 => 2, 27 => 3, _ => never() };
    let fused_sel_r = {
        let mut req = 0; let mut wire = 0; wire <- req; let rep = wire * 10;
        let flag = true;
        let ask = |n: i64| {
            let y = select flag { true => rep, false => n };
            seq n { req <- n; let r = await(y); r }
        };
        seq go { let x = ask(go); (go, x) }
    };
    let fused_dead_r = {
        let mut req = 0; let mut wire = 0; wire <- req; let rep = wire * 10;
        let ask = |n: i64| {
            let y = { let _ = n; rep };
            seq n { req <- n; let r = await(y); r }
        };
        seq go { let x = ask(go); (go, x) }
    };
    let fused_const_r = {
        let mut req = 0; let mut wire = 0; wire <- req; let rep = wire * 10;
        let flag = wire == 0;
        let ask = |n: i64| {
            let y = select flag { true => 999, false => rep + n * 0 };
            seq n { req <- n; let r = await(y); r }
        };
        seq go { let x = ask(go); (go, x) }
    };
    let fused_fast_r = {
        let mut req = 0; let mut wire = 0; wire <- req; let rep = wire * 10;
        let ask = |n: i64| {
            let y = str::concat("r", "[rep]");
            seq n { req <- n; let r = await(y); r }
        };
        seq go { let x = ask(go); (go, x) }
    };
    let ref_r = {
        let mut req = 0; let mut wire = 0; wire <- req; let rep = wire * 10;
        let r = &rep;
        let ask = |n: i64| {
            let y = *r;
            seq n { req <- n; let got = await(y); got }
        };
        seq go { let x = ask(go); (go, x) }
    };
    let place_out_r = {
        let arr = [0, 10, 20, 30];
        let mut req = 0;
        let mut wire = 0;
        wire <- any(req, select step { 10 | 22 => 0, _ => never() });
        let r1 = &arr[wire];
        let ask = |n: i64| {
            let y = *r1;
            seq n { req <- n; let got = await(y); got }
        };
        seq go { let x = ask(go); (go, x) }
    };
    let place_in_r = {
        let arr = [0, 10, 20, 30];
        let mut req = 0; let mut wire = 0; wire <- req;
        let ask = |n: i64| {
            let p = &arr[wire];
            let y = *p;
            seq n { req <- n; let got = await(y); got }
        };
        seq go { let x = ask(go); (go, x) }
    };
    let ref_eq_r = {
        let arr = [0, 10, 20, 30];
        let mut req = 0;
        let mut wire = 0;
        wire <- any(req, select step { 10 | 22 => 0, _ => never() });
        let r1 = &arr[wire];
        let r2 = &arr[2];
        let ask = |n: i64| {
            let y = r1 == r2;
            seq n { req <- n; let got = await(y); got }
        };
        seq go { let x = ask(go); (go, x) }
    };
    let nullary_r = {
        let mut req = 0; let mut wire = 0; wire <- req; let rep = wire * 10;
        let ask = |n: i64| {
            let y = (sys::args(), rep);
            seq n { req <- n; let (_, r) = await(y); r }
        };
        seq go { let x = ask(go); (go, x) }
    };
    let mut a1 = []; a1 <- fused_sel_r ~ array::push(a1, fused_sel_r);
    let mut a2 = []; a2 <- fused_dead_r ~ array::push(a2, fused_dead_r);
    let mut a3 = []; a3 <- fused_const_r ~ array::push(a3, fused_const_r);
    let mut a4 = []; a4 <- fused_fast_r ~ array::push(a4, fused_fast_r);
    let mut a5 = []; a5 <- ref_r ~ array::push(a5, ref_r);
    let mut a6 = []; a6 <- place_out_r ~ array::push(a6, place_out_r);
    let mut a7 = []; a7 <- place_in_r ~ array::push(a7, place_in_r);
    let mut a8 = []; a8 <- ref_eq_r ~ array::push(a8, ref_eq_r);
    let mut a9 = []; a9 <- nullary_r ~ array::push(a9, nullary_r);
    select step { 44 => (a1, a2, a3, a4, a5, a6, a7, a8, a9), _ => never() }
}"#,
    prints(r#"[[[i64:1, i64:10], [i64:2, i64:20], [i64:3, i64:30]], [[i64:1, i64:10], [i64:2, i64:20], [i64:3, i64:30]], [[i64:1, i64:10], [i64:2, i64:10], [i64:3, i64:20]], [[i64:1, "r10"], [i64:2, "r20"], [i64:3, "r30"]], [[i64:1, i64:10], [i64:2, i64:20], [i64:3, i64:30]], [[i64:1, i64:10], [i64:2, i64:20], [i64:3, i64:30]], [[i64:1, i64:10], [i64:2, i64:20], [i64:3, i64:30]], [[i64:1, false], [i64:2, true], [i64:3, false]], [[i64:1, i64:10], [i64:2, i64:20], [i64:3, i64:30]]]"#);
    FuseExpect::Jit
);

// Each arm and guard of a step's select keeps its own `live` pending bits, so
// another arm reading a change does not hide it from an arm or guard that wakes.
run!(
    rev1227_34_live_level_after_other_arm,
    r#"{
    let mut step = 0;
    step <- select step { n if n < 40 => n + 1, _ => never() };
    let go = select step { 3 => 1, _ => never() };
    let mut phase = 0; phase <- select step { 9 => 1, 19 => 0, _ => never() };
    let mut conn = 0; conn <- select step { 14 => 1, _ => never() };
    let a = seq go { select live(phase) { 0 => select live(conn) { 1 => "up", _ => never() }, _ => { let _ = live(conn); never() } } };
    let b = seq go { select live(phase) { 0 => select live(conn) { 1 => "up", _ => never() }, _ => never() } };
    let c = seq go { select live(phase) { 0 if live(conn) == 1 => "up", 0 => never(), _ => { let _ = live(conn); never() } } };
    let d = seq go { select live(phase) { 0 if select live(conn) { 1 => true, _ => false } => "up", 0 => never(), _ => { let _ = live(conn); never() } } };
    let e = seq go { select live(phase) { 0 => filter(uniq(live(conn)), |v| v == 1), _ => { let _ = live(conn); never() } } };
    select step { 39 => (a, b, c, d, e), _ => never() }
}"#,
    prints(r#"["up", "up", "up", "up", i64:1]"#);
    FuseExpect::Jit
);

/// Lambdas in `seq` and `seqq` steps that read and lend module items
/// through their own `use`s, each called after the items have moved.
const STEP_IMPORTS: &str = r#"
mod m;
let mut step = 0;
step <- select step { n if n < 20 => n + 1, _ => never() };
let mut n = 0;
n <- step * 10;
m::bump(step * 100);
let go = select step { 2 => step, _ => never() };
let plain = seq go { let f = |z: i64| { let q = 0; n + z + q }; until live(step) > 6; f(0) };
let name = seq go {
    let f = |z: i64| { use self::n; let q = 0; n + z + q };
    until live(step) > 6;
    f(0)
};
let renamed = seqq go {
    let f = |z: i64| { use self::n as o; let q = 0; o + z + q };
    until live(step) > 6;
    f(0)
};
let globbed = seqq go {
    let f = |z: i64| { use self::*; let q = 0; n + z + q };
    until live(step) > 6;
    f(0)
};
let module = seq go {
    let f = |z: i64| { use self::m as o; use o::x as y; let q = 0; y + o::x + z + q };
    until live(step) > 6;
    f(0)
};
let mut trig: i64 = never();
trig <- select step { 2 => 1, 4 => 2, _ => never() };
let trigger = seq trig {
    let f = |z: i64| { use self::trig as o; let q = 0; o + z + q };
    until live(step) > 8;
    f(0)
};
let mut a = 0;
let a1 = a + 0;
let lent = seqq go {
    let f = |v: i64| { use self::a as o; let p = &mut o; *p <- v; v };
    f(5);
    until live(step) > 8;
    (a, a1)
};
let mut b = 0;
let b1 = b + 0;
let lent_glob = seqq go {
    let f = |v: i64| { use self::*; let p = &mut b; *p <- v; v };
    f(5);
    until live(step) > 8;
    (b, b1)
};
let result = select step {
    19 => ((plain, name, renamed, globbed, module), trigger, lent, lent_glob),
    _ => never()
}
"#;

// A name a `use` in a step's text brings in is read, and lent, as the path
// it names.
run!(
    a_name_a_step_lambda_imports_is_read_at_the_step,
    prints(
        "[[i64:20, i64:20, i64:10, i64:10, i64:400], i64:1, [i64:5, i64:5], [i64:5, i64:5]]"
    ),
    "/test.gx" => STEP_IMPORTS,
    "/test/m.gx" => "let mut x = 0;\nlet bump = |v: i64| x <- v\n",
    "/test/m.gxi" => "val x: i64;\nval bump: fn(v: i64) -> _;\n"
);

// An event one arm or guard of a step's select takes is taken for every later
// run: each run waits for its own event, as the same step without the select does.
run!(
    an_event_a_selects_arm_took_is_not_the_next_runs,
    r#"{
    let mut step = 0;
    step <- select step { n if n < 100 => n + 1, _ => never() };
    let go = select step { 3 => 1, 23 => 2, 43 => 3, 63 => 4, _ => never() };
    let mut ev = never();
    ev <- select step { 10 => 100, 30 => 200, 50 => 300, 70 => 400, _ => never() };
    let rd = |u: i64| once(ev);
    let rf = &ev;
    let plain = seq go { let r = live(once(ev)); r };
    let two = seq go { let r = select go % 2 { 1 => live(once(ev)), _ => live(once(ev)) }; r };
    let slept = seq go { let r = select go { 1 => live(once(ev)), 2 | 3 => live(once(ev)), _ => live(once(ev)) }; r };
    let call = seq go { let r = select go % 2 { 1 => live(rd(0)), _ => live(once(ev)) }; r };
    let nested = seq go { let r = select go % 2 { 1 => select go { 1 => live(once(ev)), _ => live(once(ev)) }, _ => live(once(ev)) }; r };
    let guard = seq go { let r = select go % 2 { 1 if live(once(ev)) > 0 => 7, 1 => 8, _ => live(once(ev)) }; r };
    let guard_call = seq go { let r = select go % 2 { 1 if live(rd(0)) > 0 => 7, 1 => 8, _ => live(once(ev)) }; r };
    let guard_ref = seq go { let r = select go % 2 { 1 if live(once(*rf)) > 0 => 7, 1 => 8, _ => live(once(ev)) }; r };
    let mut a0 = []; a0 <- plain ~ array::push(a0, (plain, step));
    let mut a1 = []; a1 <- two ~ array::push(a1, (two, step));
    let mut a2 = []; a2 <- slept ~ array::push(a2, (slept, step));
    let mut a3 = []; a3 <- call ~ array::push(a3, (call, step));
    let mut a4 = []; a4 <- nested ~ array::push(a4, (nested, step));
    let mut g0 = []; g0 <- guard ~ array::push(g0, (guard, step));
    let mut g1 = []; g1 <- guard_call ~ array::push(g1, (guard_call, step));
    let mut g2 = []; g2 <- guard_ref ~ array::push(g2, (guard_ref, step));
    select step { 99 => ("[a0]", a1 == a0, a2 == a0, a3 == a0, a4 == a0, "[g0]", g1 == g0, g2 == g0), _ => never() }
}"#,
    prints(r#"["[(100, 12), (200, 32), (300, 52), (400, 72)]", true, true, true, true, "[(7, 12), (200, 32), (7, 52), (400, 72)]", true, true]"#);
    FuseExpect::Jit
);

// A guard sees a fire once, also in the cycle the select changes arms.
run!(
    a_guard_sees_a_fire_once_as_the_arm_changes,
    r#"{
    let mut step = 0;
    step <- select step { n if n < 60 => n + 1, _ => never() };
    let go = select step { 3 => 1, _ => never() };
    let mut a = 0; a <- select step { 10 => 1, 14 => 2, 18 => 3, 22 => 4, _ => never() };
    let mut ev = 0; ev <- select step { 10 => 100, 18 => 200, _ => never() };
    let r = seq go { let r = select live(a) { n if live(count(ev)) >= 3 => n, 0 => never(), 1 => never(), _ => never() }; r };
    let mut at = []; at <- r ~ array::push(at, (r, step));
    select step { 59 => "[at]", _ => never() }
}"#,
    prints(r#""[(3, 20)]""#);
    FuseExpect::Jit
);

// A fire an untaken arm did not read stays owed to another arm or step; once
// taken there, the sleeping select drops it on rebirth and waits for the next.
run!(
    an_event_taken_as_a_select_slept_is_not_its_next_runs,
    r#"{
    let mut step = 0;
    step <- select step { n if n < 70 => n + 1, _ => never() };
    let go = select step { 3 => 1, 23 => 2, 43 => 3, _ => never() };
    let mut ev = never();
    ev <- select step { 5 => 100, 30 => 200, 50 => 300, _ => never() };
    let mut ev2 = never();
    ev2 <- select step { 5 => 100, 50 => 300, _ => never() };
    let mut other = never(); other <- select step { 10 => 1, _ => never() };
    let arm = seq go { let r = select go { 2 => live(once(ev)), _ => select go { 1 => live(once(other)), _ => live(once(ev)) } }; r };
    let arm_taken = seq go { let r = select go { 2 => live(once(ev2)), _ => select go { 1 => live(once(other)), _ => live(once(ev2)) } }; r };
    let later = seq go { let r = select go { 1 => live(once(other)), _ => live(once(ev)) }; let q = select go { 1 => live(once(ev)), _ => 0 }; (r, q) };
    let owed = seq go { let r = select go { 1 => live(once(other)), _ => live(once(ev)) }; r };
    let mut a0 = []; a0 <- arm ~ array::push(a0, (arm, step));
    let mut a0b = []; a0b <- arm_taken ~ array::push(a0b, (arm_taken, step));
    let mut a1 = []; a1 <- later ~ array::push(a1, (later, step));
    let mut a2 = []; a2 <- owed ~ array::push(a2, (owed, step));
    select step { 69 => "[a0] [a0b] [a1] [a2]", _ => never() }
}"#,
    prints(r#""[(1, 12), (100, 25), (200, 45)] [(1, 12), (100, 25), (300, 52)] [((1, 100), 12), ((200, 0), 32), ((300, 0), 52)] [(1, 12), (100, 25), (200, 45)]""#);
    FuseExpect::Jit
);

// A nested select's unread fire is gone in the next run once an arm around it
// took it, and stays owed where nobody did, also when the seq slept through a
// newer one.
run!(
    a_nested_selects_unread_event_is_owed_until_taken,
    r#"{
    let mut step = 0;
    step <- select step { n if n < 90 => n + 1, _ => never() };
    let go = select step { 3 => 1, 23 => 2, 43 => 3, 63 => 4, _ => never() };
    let mut m = 0; m <- select step { 14 => 1, 20 => 0, _ => never() };
    let mut on_ = true; on_ <- select step { 12 => false, 20 => true, _ => never() };
    let mut fin = 0; fin <- select step { 8 => 1, _ => never() };
    let mut ev = never();
    ev <- select step { 10 => 100, 30 => 200, 50 => 300, 70 => 400, _ => never() };
    let mut ew = never();
    ew <- select step { 5 => 100, 15 => 200, 50 => 300, 70 => 400, _ => never() };
    let taken = seq go { let r = select live(m) { 0 => select go { 1 => never(), _ => live(once(ev)) }, _ => live(once(ev)) }; r };
    let owed = select on_ { false => never(), true => seq go { let r = select go { 1 => 0, _ => 1 }; until live(fin) == 1; let q = select go { 1 => 0, _ => live(once(ew)) }; q } };
    let mut a0 = []; a0 <- taken ~ array::push(a0, (taken, step));
    let mut a1 = []; a1 <- owed ~ array::push(a1, (owed, step));
    select step { 89 => "[a0] [a1]", _ => never() }
}"#,
    prints(r#""[(100, 16), (200, 32), (300, 52), (400, 72)] [(0, 10), (0, 21), (200, 25), (300, 52), (400, 72)]""#);
    FuseExpect::Jit
);

// rev1228g-57: JIT `source_firing` on an empty collection (`len == 0`) woken
// with `resized == false` and `src == Tag::MOVED` matches node-walk `mapq`/`foldq`.
#[tokio::test(flavor = "multi_thread")]
async fn rev1228g_57_empty_collection_wake_moved_tag() -> Result<()> {
    let code = r#"{
        let note = |s: string| -> string 'test_note;
        let clk = array::iter(array::init(10, |i| i));
        let mut n = 0;
        n <- filter(clk, |c| c % 2 == 0) ~ (n + 1);
        let mut sel = 0;
        sel <- filter(clk, |c| c % 4 == 1) ~ (1 - sel);
        let mk = |xs: Array<i64>| |y: i64| {
            let m = #[native] array::map(xs, |e| e + y);
            let f = #[native] array::fold(xs, 0, |a, e| a + e + y);
            let _ = note("map:[m]");
            let _ = note("fold:[f]");
            (array::len(m), f)
        };
        let empty: Array<i64> = select n { _ => [] };
        let g = select sel { 0 => mk(empty), _ => mk([1]) };
        let h = once(g);
        let k = 0;
        let v = select k { 0 => h(1), _ => (-1, -1) };
        clk ~ (clk, v)
    }"#;
    let mut expected = None;
    for mode in Mode::ALL {
        let notes = Notes::default();
        let d = run_delta_with(code, mode, |ctx| notes.install(ctx), Collect::Settled)
            .await?;
        let got = notes.take();
        if matches!(mode, Mode::Jit | Mode::JitPar) {
            assert!(d.regions > 0, "{mode:?} fused nothing");
        }
        match &expected {
            None => {
                assert_eq!(
                    got.iter().filter(|s| s.as_str() == "map:[]").count(),
                    5,
                    "{mode:?}: {got:?}"
                );
                assert_eq!(
                    got.iter().filter(|s| s.as_str() == "fold:0").count(),
                    5,
                    "{mode:?}: {got:?}"
                );
                expected = Some(got);
            }
            Some(exp) => assert_eq!(&got, exp, "{mode:?}"),
        }
    }
    Ok(())
}

// `Select::arms_read_live` skips statically resolved call targets (and their
// static callback arguments), keeping pure-call selects and pure trait
// dispatches fused under `#[native]`, while still tracking untaken arms that
// call a closure or trait impl capturing a live variable.
run!(
    rev1229_23_step_select_fn_and_dispatch_stay_native,
    r#"{
    trait Ready { val ready: fn(self) -> bool; };
    impl Ready for i64 { let ready = |self| self > 3 };
    impl Ready for f64 { let ready = |self| self > 3.0 };
    type Pred = fn(i64) -> i64;
    let f = |x: i64| x * 3 + 1;
    let fp: Pred = |x: i64| x * 3 + 1;
    let id = |x| x;
    let apply = |h: fn(i64) -> i64, x: i64| h(x);
    let add = |a: i64, b: i64| a + b;
    let rec sum_to = |k: i64| select k { 0 => 0, _ => k + sum_to(k - 1) };
    let limit = 30;
    let mut step = 0;
    step <- select step { s if s < 40 => s + 1, _ => never() };
    let mut n: [i64, f64] = 0;
    n <- select step { 10 => 2.0, 20 => 7, _ => never() };
    let go = select step { 3 => 1, _ => never() };
    let r_fn = seq go { until #[native] (select live(step) { 0 => false, i => f(i) > limit }); step };
    let r_alias = seq go { until #[native] (select live(step) { 0 => false, i => fp(i) > limit }); step };
    let r_gen = seq go { until #[native] (select live(step) { 0 => false, i => id(i) > 10 }); step };
    let r_hof = seq go { until #[native] (select live(step) { 0 => false, i => apply(f, i) > limit }); step };
    let r_fold = seq go { until #[native] (select live(step) { 0 => false, i => array::fold([i, i + 1], 0, add) > limit }); step };
    let r_rec = seq go { until #[native] (select live(step) { 0 => false, i => sum_to(i) > limit }); step };
    let r_bi = seq go { until #[native] (select live(step) { 0 => false, i => max(i * 3, 10) > limit }); step };
    let r_guard = seq go { until #[native] (select live(step) { i if f(i) > limit => true, _ => false }); step };
    let r_trait = seq go { until #[native] Ready::ready(live(n)); step };

    let mut ev = never<i64>();
    ev <- select step { 15 => 100, _ => never() };
    let mut x = never<i64>();
    x <- select step { 25 => 10, _ => never() };
    let read_ev = |v: i64| v + ev;
    let r_capture = seq go {
        let a = select go { 1 => live(x), _ => live(read_ev(go)) };
        let b = await(ev);
        (a, b)
    };
    let r_capture_const = seq go {
        let a = select go { 1 => 0, _ => live(read_ev(go)) };
        let b = await(ev);
        (a, b)
    };

    select step { 39 => (r_fn, r_alias, r_gen, r_hof, r_fold, r_rec, r_bi, r_guard, r_trait, r_capture, r_capture_const), _ => never() }
}"#,
    prints("[i64:10, i64:10, i64:11, i64:10, i64:15, i64:8, i64:11, i64:10, i64:21, [i64:10, i64:100], [i64:0, i64:100]]");
    FuseExpect::Jit
);

// rev1229-23: dynamic closure calls, reactive immutable function streams,
// HOFs given dynamic closures, static helpers with local dynamic closures,
// and callback-taking stateful builtins keep `live_arms = true` on both cold
// compile and warm image restore so untaken arms never spend live events.
const REV1229_23_DYNAMIC_FN_PROGRAM: &str = r#"{
    let mut step = 0;
    step <- select step { s if s < 60 => s + 1, _ => never() };
    let go = select step { 5 => 1, 25 => 2, _ => never() };
    let ev = select step { 10 => 100, 20 => 200, 30 => 300, 45 => 400, _ => never() };
    let x = select step { 35 => 7, _ => never() };
    let flag = true;
    let cb = select flag { true => |v: i64| v + ev, false => |v: i64| v };
    let wx = select flag { true => |_: i64| x, false => |_: i64| 0 };
    let apply = |h: fn(i64) -> i64, v: i64| h(v);
    let pred = |v: i64| v + ev > 0;
    let call_local = |v: i64| {
        let loc = select flag { true => |u: i64| u + ev, false => |u: i64| u };
        loc(v)
    };

    let dyn_r = seq let g = go {
        let a = select g { 1 => cb(g), _ => wx(g) };
        let b = await(ev);
        (a, b)
    };
    let mut dyn_log: Array<(i64, i64)> = [];
    dyn_log <- dyn_r ~ array::push(dyn_log, dyn_r);

    let hof_r = seq let g = go {
        let a = select g { 1 => apply(cb, g), _ => wx(g) };
        let b = await(ev);
        (a, b)
    };
    let mut hof_log: Array<(i64, i64)> = [];
    hof_log <- hof_r ~ array::push(hof_log, hof_r);

    let loc_r = seq let g = go {
        let a = select g { 1 => call_local(g), _ => wx(g) };
        let b = await(ev);
        (a, b)
    };
    let mut loc_log: Array<(i64, i64)> = [];
    loc_log <- loc_r ~ array::push(loc_log, loc_r);

    let flt_r = seq let g = go {
        let a = select g { 1 => filter(g, pred), _ => wx(g) };
        let b = await(ev);
        (a, b)
    };
    let mut flt_log: Array<(i64, i64)> = [];
    flt_log <- flt_r ~ array::push(flt_log, flt_r);

    let flt_live_r = seq let g = go {
        let a = select g { 1 => filter(g, |v| v + live(ev) > 0), _ => wx(g) };
        let b = await(ev);
        (a, b)
    };
    let mut flt_live_log: Array<(i64, i64)> = [];
    flt_live_log <- flt_live_r ~ array::push(flt_live_log, flt_live_r);

    let rstream = {
        let mut f: fn(i64) -> i64 = never();
        f <- select step { 5 => |v: i64| v + 100, 30 => |v: i64| v + 200, _ => never() };
        f
    };
    let go_once = select step { 10 => 1, _ => never() };
    let r_fn = seq go_once {
        let a = select go_once { 2 => live(rstream)(1), _ => 0 };
        let b = live(once(rstream));
        (a, b(1))
    };
    let r_fn_val = seq go_once {
        let a = select go_once { 2 => live(rstream), _ => |v: i64| v };
        let b = live(once(rstream));
        b(1)
    };

    select step { 59 => (dyn_log, hof_log, loc_log, flt_log, flt_live_log, r_fn, r_fn_val), _ => never() }
}"#;

const REV1229_23_DYNAMIC_FN_EXPECTED: &str = "[[[i64:101, i64:200], [i64:7, i64:300]], [[i64:101, i64:200], [i64:7, i64:300]], [[i64:101, i64:200], [i64:7, i64:300]], [[i64:1, i64:200], [i64:7, i64:300]], [[i64:1, i64:200], [i64:7, i64:300]], [i64:0, i64:101], i64:101]";

run!(
    rev1229_23_dynamic_fn_and_reactive_fn_stream_stay_tracked,
    REV1229_23_DYNAMIC_FN_PROGRAM,
    prints(REV1229_23_DYNAMIC_FN_EXPECTED)
);

pub(super) async fn assert_warm_image_matches(
    program: &str,
    expected: &str,
) -> Result<()> {
    use graphix_compiler::{expr::Load, rt::RegistrationImage};
    use graphix_package_core::testing::{self, Collect, TestCtx, config, updates_until};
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
            .program(Load::Text(program.into()))
            .program_image(prog_tx),
        )
        .await?;
        let image = prog_rx.await??.image;
        let compiled = cold.rt.program().await?.expect("cold program");
        let cold_vals = updates_until(
            &cold.rt,
            &mut cold_rx,
            compiled.exprs.last().unwrap().id,
            Collect::Settled,
        )
        .await?;
        let cold_last =
            cold_vals.into_iter().last().map(|v| testing::data(v).to_string());
        drop(compiled);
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
        let compiled = warm.rt.program().await?.expect("warm program");
        let warm_vals = updates_until(
            &warm.rt,
            &mut warm_rx,
            compiled.exprs.last().unwrap().id,
            Collect::Settled,
        )
        .await?;
        let warm_last =
            warm_vals.into_iter().last().map(|v| testing::data(v).to_string());
        drop(compiled);
        warm.shutdown().await;

        assert_eq!(cold_last.as_deref(), Some(expected), "{mode:?}");
        assert_eq!(warm_last, cold_last, "{mode:?}");
    }
    Ok(())
}

#[tokio::test]
async fn rev1229_23_dynamic_fn_and_reactive_fn_stream_warm_image() -> Result<()> {
    assert_warm_image_matches(
        REV1229_23_DYNAMIC_FN_PROGRAM,
        REV1229_23_DYNAMIC_FN_EXPECTED,
    )
    .await
}

const REV1230_18_TRAIT_DISPATCH_PROGRAM: &str = r#"{
    let mut step = 0;
    step <- select step { n if n < 90 => n + 1, _ => never() };
    let go = select step { 5 => 1, _ => never() };
    let mut d = never<i64>(); d <- select step { 19 => 1, _ => never() };
    let mut ev = never<i64>(); ev <- select step { 9 => 100, 29 => 200, _ => never() };
    let mut once_ev = never<i64>(); once_ev <- select step { 9 => 100, _ => never() };
    let mut shape: [i64, f64] = 1; shape <- select step { 75 => 2.0, _ => never() };
    trait Next { val next: fn(self) -> i64; };
    impl Next for i64 { let next = |self| self + 1 };
    impl Next for f64 { let next = |self| 5 + ev };
    trait Next1 { val next1: fn(self) -> i64; };
    impl Next1 for i64 { let next1 = |self| self + 1 };
    impl Next1 for f64 { let next1 = |self| 5 + once_ev };
    let fi = |x: i64| x + 1;
    let ff = |x: f64| 5 + ev;
    let r_trait = seq go { let w = await(d); let a = Next::next(live(shape)); let b = await(ev); (a, b) };
    let r_plain = seq go { let w = await(d); let a = Next::next(shape); let b = await(ev); (a, b) };
    let r_hang = seq go { let w = await(d); let a = Next1::next1(shape); let b = await(once_ev); (a, b) };
    let r_select = seq go { let w = await(d); let a = select shape { i64 as i => fi(i), f64 as f => ff(f) }; let b = await(ev); (a, b) };

    let go2 = select step { 5 => 1, 50 => 2, _ => never() };
    let mut ev2 = never<i64>(); ev2 <- select step { 9 => 100, 60 => 200, _ => never() };
    let mut sh2: [i64, f64] = 1; sh2 <- select step { 45 => 2.0, _ => never() };
    trait Next2 { val next2: fn(self) -> i64; };
    impl Next2 for i64 { let next2 = |self| self + 1 };
    impl Next2 for f64 { let next2 = |self| 5 + ev2 };
    let two_runs = seq go2 {
        let a = Next2::next2(sh2);
        let b = await(ev2);
        (a, b)
    };
    let mut log2 = []; log2 <- two_runs ~ array::push(log2, two_runs);

    select step { 89 => (r_trait, r_plain, r_hang, r_select, log2), _ => never() }
}"#;

const REV1230_18_TRAIT_DISPATCH_EXPECTED: &str = "[[i64:2, i64:100], [i64:2, i64:100], [i64:2, i64:100], [i64:2, i64:100], \
     [[i64:2, i64:100], [i64:105, i64:200]]]";

run!(
    rev1230_18_trait_dispatch_untaken_impl_does_not_spend_event,
    REV1230_18_TRAIT_DISPATCH_PROGRAM,
    prints(REV1230_18_TRAIT_DISPATCH_EXPECTED)
);

#[tokio::test]
async fn rev1230_18_trait_dispatch_warm_image() -> Result<()> {
    assert_warm_image_matches(
        REV1230_18_TRAIT_DISPATCH_PROGRAM,
        REV1230_18_TRAIT_DISPATCH_EXPECTED,
    )
    .await
}

const FUSED_KERNEL_EXTRA_REFS_PROGRAM: &str = r#"{
    let mut step = 0;
    step <- select step { s if s < 60 => s + 1, _ => never() };
    let rstream = {
        let mut f: fn(i64) -> i64 = never();
        f <- select step { 5 => |v: i64| v + 100, 30 => |v: i64| v + 200, _ => never() };
        f
    };
    let x1 = 100;
    let x2 = 200;
    let refstream = {
        let mut r: &i64 = never();
        r <- select step { 5 => &x1, 30 => &x2, _ => never() };
        r
    };
    let static_fn = |v: i64| v + 100;
    let go_once = select step { 10 => 1, _ => never() };

    let r_default = seq go_once {
        let a = {
            let tm_f = |#tm_d = (select go_once { 2 => live(rstream), _ => |v: i64| v }), tm_x: i64| tm_x;
            #[native] tm_f(0)
        };
        let b = live(once(rstream));
        b(1)
    };
    let r_pos_arg = seq go_once {
        let a = {
            let tm_f = |tm_d: fn(i64) -> i64, tm_x: i64| tm_x;
            #[native] tm_f(live(rstream), 0)
        };
        let b = live(once(rstream));
        b(1)
    };
    let r_dead_fn = seq go_once {
        let a = #[native] (0 + { let u = live(rstream); 0 });
        let b = live(once(rstream));
        b(1)
    };
    let r_dead_ref = seq go_once {
        let a = #[native] (0 + { let u = live(refstream); 0 });
        let b = live(once(refstream));
        *b + 1
    };
    let r_static_call = seq go_once {
        let a = #[native] static_fn(0);
        let b = live(once(static_fn));
        b(1)
    };
    let mut static_call_hit = 0;
    static_call_hit <- r_static_call ~ 1;
    let r_static_none = seq go_once {
        let a = 0;
        let b = live(once(static_fn));
        b(1)
    };
    let r_select_warm = seq go_once {
        until select go_once {
            2 => #[native] (static_fn(go_once) > 0),
            _ => array::len(array::sort([go_once, 2])) > 0
        };
        let b = live(once(static_fn));
        b(1)
    };
    let mut select_warm_hit = 0;
    select_warm_hit <- r_select_warm ~ 1;

    select step {
        59 => (r_default, r_pos_arg, r_dead_fn, r_dead_ref, static_call_hit, r_static_none, select_warm_hit),
        _ => never()
    }
}"#;

const FUSED_KERNEL_EXTRA_REFS_EXPECTED: &str =
    "[i64:201, i64:201, i64:201, i64:201, i64:0, i64:101, i64:0]";

run!(
    fused_kernel_preserves_extra_refs_in_seq,
    FUSED_KERNEL_EXTRA_REFS_PROGRAM,
    prints(FUSED_KERNEL_EXTRA_REFS_EXPECTED);
    FuseExpect::Jit
);

#[tokio::test]
async fn fused_kernel_preserves_extra_refs_in_seq_warm_image() -> Result<()> {
    assert_warm_image_matches(
        FUSED_KERNEL_EXTRA_REFS_PROGRAM,
        FUSED_KERNEL_EXTRA_REFS_EXPECTED,
    )
    .await
}

const REV1235_01_UNUSED_STEP_SELECT_PROGRAM: &str = r#"{
    let mut step = 0;
    step <- select step { s if s < 40 => s + 1, _ => never() };
    let mut x = 0;
    x <- select step { 6 => 1, 18 => 2, _ => never() };
    let fs = {
        let mut f: fn(i64) -> i64 = never();
        f <- select step { 5 => |v: i64| v + 100, 17 => |v: i64| v + 200, _ => never() };
        f
    };
    let (x1, x2) = (1000, 2000);
    let rs = {
        let mut r: &i64 = never();
        r <- select step { 5 => &x1, 17 => &x2, _ => never() };
        r
    };
    let go = select step { 10 => 1, _ => never() };
    let five = 5;
    let unused = |f: fn(i64) -> i64, v: i64| v;
    let unused_i64 = |u: i64, v: i64| v;
    let shape: [i64, f64] = 1;
    trait ReadLive { val read_live: fn(self) -> i64; };
    impl ReadLive for i64 { let read_live = |self| self };
    impl ReadLive for f64 { let read_live = |self| 5 + x };

    let fn_untaken = seq go {
        let a = unused(select five { 2 => live(fs), _ => |v: i64| v }, 0);
        let b = live(once(fs));
        b(a)
    };
    let fn_taken = seq go {
        let a = unused(select five { 5 => live(fs), _ => |v: i64| v }, 0);
        let b = live(once(fs));
        b(a)
    };
    let ref_untaken = seq go {
        let a = 0 + { let u = select five { 2 => live(rs), _ => &x1 }; 0 };
        let b = live(once(rs));
        *b + a
    };
    let int_untaken = seq go {
        let a = 0 + { let u = select five { 2 => live(x), _ => 1 }; 0 };
        let b = live(once(x));
        b + a
    };
    let int_taken = seq go {
        let a = 0 + { let u = select five { 5 => live(x), _ => 1 }; 0 };
        let b = live(once(x));
        b + a
    };
    let int_arg_untaken = seq go {
        let a = unused_i64(select five { 2 => live(x), _ => 1 }, 0);
        let b = live(once(x));
        b + a
    };
    let int_arg_taken = seq go {
        let a = unused_i64(select five { 5 => live(x), _ => 1 }, 0);
        let b = live(once(x));
        b + a
    };
    let guard_unasked = seq go {
        let a = 0 + { let u = select five { 5 => 1, n if live(x) > n => 2, _ => 3 }; 0 };
        let b = live(once(x));
        b + a
    };
    let trait_untaken = seq go {
        let a = 0 + { let u = ReadLive::read_live(shape); 0 };
        let b = live(once(x));
        b + a
    };
    select step {
        39 => (
            fn_untaken,
            fn_taken,
            ref_untaken,
            int_untaken,
            int_taken,
            int_arg_untaken,
            int_arg_taken,
            guard_unasked,
            trait_untaken,
        ),
        _ => never()
    }
}"#;

const REV1235_01_UNUSED_STEP_SELECT_EXPECTED: &str =
    "[i64:100, i64:200, i64:1000, i64:1, i64:2, i64:1, i64:2, i64:1, i64:1]";

run!(
    rev1235_01_an_unused_step_select_spends_only_its_taken_arm,
    REV1235_01_UNUSED_STEP_SELECT_PROGRAM,
    prints(REV1235_01_UNUSED_STEP_SELECT_EXPECTED)
);

#[tokio::test]
async fn rev1235_01_unused_step_select_warm_image() -> Result<()> {
    assert_warm_image_matches(
        REV1235_01_UNUSED_STEP_SELECT_PROGRAM,
        REV1235_01_UNUSED_STEP_SELECT_EXPECTED,
    )
    .await
}
