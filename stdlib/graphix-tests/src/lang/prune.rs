// Walk pruning (design/walk_pruning.md): a boundary nothing it reads
// delivered to is not walked, and the program computes what the unpruned
// node-walk does.

use super::dense_deltas::{FIVE_MODES, agrees, agrees_with, run_delta_with, show_value};
use anyhow::Result;
use graphix_compiler::PruneMode;
use graphix_package_core::testing::{Collect, Mode, TestState};
use netidx::publisher::Value;

/// Every update of `code`'s result and the boundaries walked and skipped,
/// in `mode`, pruning for real.
async fn walks(code: &str, mode: Mode) -> Result<(Vec<Value>, (u64, u64))> {
    let setup = |ctx: &mut TestState| ctx.control.set_prune_mode(mode.prune());
    let d = run_delta_with(code, mode, setup, Collect::Settled).await?;
    Ok((d.values, d.boundaries))
}

/// An idle map of `size` slots beside a counter ticking 100 times, in a
/// statement of its own, `(n, array::len(m))`.
fn idle_map(size: usize) -> String {
    format!(
        "{{
  let mut n = 0;
  select n {{ x if x < 100 => n <- (x ~ n) + 1, _ => never() }};
  let m = array::map(array::init({size}, |i| i), |x| once(x) * 2);
  (n, array::len(m))
}}"
    )
}

/// The same map in the arm of a select whose scrutinee every tick
/// delivers.
fn idle_map_in_an_arm(size: usize) -> String {
    format!(
        "{{
  let mut n = 0;
  select n {{ x if x < 100 => n <- (x ~ n) + 1, _ => never() }};
  let m = select n >= 0 {{
    true => array::map(array::init({size}, |i| i), |x| once(x) * 2),
    false => []
  }};
  (n, array::len(m))
}}"
    )
}

/// The same map in the body of a function every tick calls.
fn idle_map_in_an_instance(size: usize) -> String {
    format!(
        "{{
  let mut n = 0;
  select n {{ x if x < 100 => n <- (x ~ n) + 1, _ => never() }};
  let g = |k: i64| {{
    let m = array::map(array::init({size}, |i| i), |x| once(x) * 2);
    (k, array::len(m))
  }};
  g(n)
}}"
    )
}

// The counter's ticks walk none of the idle map's slots: the walks a
// thousand more slots cost are their first ones, where unpruned every
// tick walks them all again.
async fn ticks_skip_the_idle_map(program: fn(usize) -> String) -> Result<()> {
    let (small, (small_walks, _)) = walks(&program(10), Mode::Interp).await?;
    let (big, (big_walks, big_skips)) = walks(&program(1010), Mode::Interp).await?;
    let (unpruned, (unpruned_walks, _)) = walks(&program(1010), Mode::Unpruned).await?;
    let expected: Vec<Value> =
        (0..=100).map(|n| Value::from(vec![Value::I64(n), Value::I64(1010)])).collect();
    assert_eq!(big, expected);
    assert_eq!(unpruned, expected);
    assert_eq!(small.len(), expected.len());
    assert!(
        big_walks - small_walks <= 3 * 1000,
        "pruned: {small_walks} walks at 10 slots, {big_walks} at 1010"
    );
    assert!(
        unpruned_walks - small_walks >= 100 * 1000,
        "unpruned: {unpruned_walks} walks at 1010 slots"
    );
    assert!(big_skips >= 100, "Mode::Interp skipped {big_skips} boundaries");
    Ok(())
}

// A standing refresh of a reference cell at an arm's wake (ByRef) marks
// the cell's readers, so a pruned reader reads the refreshed cell.
#[tokio::test(flavor = "multi_thread")]
async fn standing_reference_refresh_marks_its_readers() -> Result<()> {
    let code = "{
  let clk = array::iter(array::init(10, |i| i));
  let mut n = 0;
  n <- filter(clk, |c| c % 2 == 0) ~ (n + 1);
  let mut sel = 0;
  sel <- filter(clk, |c| c % 4 == 1) ~ (1 - sel);
  let r = select sel { 0 => &(n + 1), _ => &(n + 100) };
  let holder = once(r);
  let k = 0;
  let a = clk ~ { let u = 1; *holder };
  let b = clk ~ select k { 0 => *holder, _ => -1 };
  (clk, n, sel, a, b)
}";
    agrees(
        code,
        &[
            "[0, 0, 0, 1, 1]",
            "[1, 1, 0, 2, 2]",
            "[2, 1, 1, 2, 2]",
            "[3, 2, 1, 2, 2]",
            "[4, 2, 1, 2, 2]",
            "[5, 3, 1, 2, 2]",
            "[6, 3, 0, 4, 4]",
            "[7, 4, 0, 5, 5]",
            "[8, 4, 0, 5, 5]",
            "[9, 5, 0, 6, 6]",
            "[9, 5, 1, 6, 6]",
        ],
    )
    .await
}

// A write that lands in the cycle its let's arm is deselected stands: the
// woken arm reads 30 with no fire, and `count` does not tick for it.
#[tokio::test(flavor = "multi_thread")]
async fn write_landing_at_the_deselect_stands() -> Result<()> {
    let code = "{
  let mut n = 0;
  n <- select n { x if x < 6 => (x ~ n) + 1, _ => never() };
  let mut m = 0;
  m <- n;
  let sel = select m { 2 => false, 3 => false, _ => true };
  select sel {
    true => { let mut x = 0; x <- n ~ x + 10; (x, count(x)) },
    false => (-1, -1)
  }
}";
    agrees(
        code,
        &[
            "[0, 1]", "[10, 2]", "[20, 3]", "[-1, -1]", "[-1, -1]", "[30, 3]", "[40, 4]",
            "[50, 5]",
        ],
    )
    .await
}

// An enclosing deselect sleeps an arm already asleep: a write that
// landed between the two sleeps stands at the wake, read with no fire.
#[tokio::test(flavor = "multi_thread")]
async fn write_between_two_sleeps_stands() -> Result<()> {
    let code = "{
  let mut n = 0;
  n <- select n { x if x < 8 => (x ~ n) + 1, _ => never() };
  let si = select n { 0 => true, 1 => true, k if k >= 6 => true, _ => false };
  let so = select n { 4 => false, 5 => false, _ => true };
  let mut holder: [&mut i64, null] = null;
  let inner = select so {
    true => select si {
      true => { let mut x = 0; holder <- &mut x; (x, count(x)) },
      false => (-1, -1)
    },
    false => (-2, -2)
  };
  let h = holder$;
  *h <- select n { 3 => n ~ 100, _ => never() };
  inner
}";
    agrees_last(code, "[100, 1]").await
}

/// `f` becomes `g`, which counts `v`'s fires, while the arm of `sc` that
/// calls it sleeps (n = 13 to 20). `v` fires once while that arm stands
/// selected and its walk is skipped (n = 11), and once while it sleeps
/// (n = 17).
const FRESH_CALLEE_AT_A_WAKE: &str = "{
  let mut n = 0;
  n <- select n < 30 { true => n + 1, false => never() };
  let mut v = 0;
  v <- select n { 10 => 7, 16 => 8, _ => never() };
  let g = |x: i64| count(v) * 100 + x;
  let k = |x: i64| x;
  let f = select uniq(n >= 15) { true => g, false => k };
  let mut sc = 0;
  sc <- select n { 5 => 1, 12 => 2, 20 => 1, _ => never() };
  select sc { 1 => CALL, _ => 0 }
}";

// A callee bound fresh at its arm's wake is entered into a `v` that
// stands: it counts neither fire, so its count has no value and the woken
// arm is bottom, pruned or not.
#[tokio::test(flavor = "multi_thread")]
async fn fresh_callee_at_a_wake_counts_nothing() -> Result<()> {
    agrees(&FRESH_CALLEE_AT_A_WAKE.replace("CALL", "f(1)"), &["0", "1", "0"]).await
}

// The same where the arm falls asleep with the select around it while
// still selected.
#[tokio::test(flavor = "multi_thread")]
async fn fresh_callee_at_an_enclosing_wake_counts_nothing() -> Result<()> {
    let code = FRESH_CALLEE_AT_A_WAKE.replace("CALL", "select 0 { 0 => f(1), _ => 0 }");
    agrees(&code, &["0", "1", "0"]).await
}

// The same in a guard, which sleeps where its pattern does not admit the
// value: at its resume the guard is bottom and so is the select.
#[tokio::test(flavor = "multi_thread")]
async fn fresh_callee_in_a_resumed_guard_counts_nothing() -> Result<()> {
    let code = FRESH_CALLEE_AT_A_WAKE
        .replace("1 => CALL, _ => 0", "1 if f(1) > 50 => 1, 1 => 2, _ => 0");
    agrees(&code, &["0", "2", "0"]).await
}

// Or in a guard that sleeps with the select around it.
#[tokio::test(flavor = "multi_thread")]
async fn fresh_callee_in_a_guard_at_an_enclosing_wake_counts_nothing() -> Result<()> {
    let code = FRESH_CALLEE_AT_A_WAKE
        .replace("CALL", "select 0 { 0 if f(1) > 50 => 1, _ => 2 }");
    agrees(&code, &["0", "2", "0"]).await
}

// `x` fires while arm 1 of the `in2` select stands selected and its
// statement is skipped (n = 2), and again while the arm sleeps (n = 4):
// the callee the arm binds at its wake, a closure over `x`, counts
// neither, and `b` is bottom from the wake on.
#[tokio::test(flavor = "multi_thread")]
async fn fresh_closure_at_a_wake_counts_nothing() -> Result<()> {
    let code = "{
  let mut n = 0;
  n <- select n { k if k < 7 => (k ~ n) + 1, _ => never() };
  let mut in1 = 0;
  in1 <- select n { 1 => 5, 3 => 6, _ => never() };
  let mut in2 = 1;
  in2 <- select n { 2 => 0, 4 => 0, 5 => 1, _ => never() };
  let mut in3 = 0;
  in3 <- select n { 3 => 1, _ => never() };
  let mut g: fn(v: i64) -> i64 = |v| v + 100;
  let a = {
    let x = in1 + 0;
    g <- select in3 { 0 => never(), _ => |v| count(x) };
    count(x)
  };
  let b = select in2 { 0 => -7, _ => g(5) };
  (a, b)
}";
    agrees(code, &["[1, 105]", "[2, 105]", "[2, -7]", "[3, -7]", "[3, -7]"]).await
}

async fn agrees_last(code: &str, expected: &str) -> Result<()> {
    for mode in FIVE_MODES {
        let d = run_delta_with(code, mode, |_| (), Collect::Settled).await?;
        let last = d.values.into_iter().map(show_value).last();
        assert_eq!(last.as_deref(), Some(expected), "{mode:?}");
    }
    Ok(())
}

#[tokio::test(flavor = "multi_thread")]
async fn idle_map_beside_a_ticking_counter() -> Result<()> {
    ticks_skip_the_idle_map(idle_map).await
}

// The ticks walk into the arm, and skip its slots.
#[tokio::test(flavor = "multi_thread")]
async fn idle_map_in_a_walked_arm() -> Result<()> {
    ticks_skip_the_idle_map(idle_map_in_an_arm).await
}

// The ticks walk into the instance, and skip its slots.
#[tokio::test(flavor = "multi_thread")]
async fn idle_map_in_a_walked_instance() -> Result<()> {
    ticks_skip_the_idle_map(idle_map_in_an_instance).await
}

// A guard sits in a boundary of its own, and its arm's pattern binds,
// delivered again when the arm is taken, pass no reader inside it: the guard
// read them as it ran, so no late copy schedules a cycle more than a guard
// reading the scrutinee itself makes.
#[tokio::test(flavor = "current_thread")]
async fn a_guard_reading_its_bind_is_not_passed_by_its_arm() -> Result<()> {
    let bind = "{ let t = once(1); select t { x if x > 0 => x, _ => 0 } }";
    let scrutinee = "{ let t = once(1); select t { x if t > 0 => x, _ => 0 } }";
    let (bv, (b_walks, b_skips)) = walks(bind, Mode::Interp).await?;
    let (sv, (s_walks, s_skips)) = walks(scrutinee, Mode::Interp).await?;
    assert_eq!(bv, [Value::I64(1)]);
    assert_eq!(sv, [Value::I64(1)]);
    assert_eq!((b_walks, b_skips), (s_walks, s_skips));
    Ok(())
}

// The same for a reader in a block statement of the guard, which sits in a
// boundary of its own inside the guard's.
#[tokio::test(flavor = "current_thread")]
async fn a_guard_statement_reading_its_bind_is_not_passed_by_its_arm() -> Result<()> {
    let bind = "{ let t = once(1); select t { x if { let y = x; y > 0 } => x, _ => 0 } }";
    let scrutinee =
        "{ let t = once(1); select t { x if { let y = t; y > 0 } => x, _ => 0 } }";
    for mode in [Mode::Interp, Mode::Jit, Mode::Par, Mode::JitPar] {
        let (bv, (b_walks, b_skips)) = walks(bind, mode).await?;
        let (sv, (s_walks, s_skips)) = walks(scrutinee, mode).await?;
        assert_eq!(bv, [Value::I64(1)]);
        assert_eq!(sv, [Value::I64(1)]);
        assert_eq!((b_walks, b_skips), (s_walks, s_skips), "{mode:?}");
    }
    Ok(())
}

// A guard's statement counts each fire of its arm's bind once.
#[tokio::test(flavor = "multi_thread")]
async fn a_guard_statement_counts_each_fire_of_its_bind_once() -> Result<()> {
    let code = "{
  let t = array::iter([1, 2, 3, 4]);
  let mut seen = 0;
  let r = select t { x if { seen <- count(x); x > 0 } => x, _ => 0 };
  (r, seen)
}";
    agrees(code, &["[1, 0]", "[2, 1]", "[3, 2]", "[4, 3]", "[4, 4]"]).await
}

// A bind its arm stands moved, at a flip of the guard after a fire of the
// scrutinee the arm was not taken for, passes no reader inside the guard
// either: a guard reading it runs in the cycles a guard reading the
// scrutinee does, and so does a block statement of the guard.
#[tokio::test(flavor = "current_thread")]
async fn a_guard_reading_its_moved_bind_is_not_passed_by_its_arm() -> Result<()> {
    let program = |guard: &str| {
        format!(
            "{{
  let clk = array::iter([0, 1, 2, 3, 4, 5, 6, 7]);
  let t = filter(clk, |c| c < 3);
  let flag = uniq(clk >= 1 && clk < 5);
  select t {{ x if !flag && {guard} => x * 10, x => -x }}
}}"
        )
    };
    let expected = [0, -1, -2, 20].map(Value::I64);
    for mode in [Mode::Interp, Mode::Jit, Mode::Par, Mode::JitPar] {
        let (bv, bind) = walks(&program("x >= 0"), mode).await?;
        let (sv, scrutinee) = walks(&program("t >= 0"), mode).await?;
        let (bbv, block_bind) = walks(&program("{ let y = x; y >= 0 }"), mode).await?;
        let (sbv, block_scrutinee) =
            walks(&program("{ let y = t; y >= 0 }"), mode).await?;
        for v in [bv, sv, bbv, sbv] {
            assert_eq!(v, expected, "{mode:?}");
        }
        assert_eq!(bind, scrutinee, "{mode:?}");
        assert_eq!(block_bind, block_scrutinee, "{mode:?}");
    }
    Ok(())
}

// A guard consulted again over a scrutinee that stands holds its binds: a
// run of the select another input makes (the guard's own, or the taken
// arm's) walks what reads a bind where it walks what reads the scrutinee,
// a statement of the guard and the guard whole.
#[tokio::test(flavor = "current_thread")]
async fn a_guard_holding_its_bind_skips_as_its_scrutinee_twin() -> Result<()> {
    let statement = |read: &str| {
        format!(
            "{{
  let t = once(3);
  let lim = array::iter([5, 1, 5, 1]);
  select t {{ x if {{ let y = {read}; y > lim }} => x, _ => 0 }}
}}"
        )
    };
    let whole = |read: &str| {
        format!(
            "{{
  let t = once(3);
  let clk = array::iter([5, 1, 5, 1]);
  select t {{ x if {read} > 0 => x + clk, _ => 0 }}
}}"
        )
    };
    for mode in [Mode::Interp, Mode::Jit, Mode::Par, Mode::JitPar] {
        let (bv, bind) = walks(&statement("x"), mode).await?;
        let (sv, scrutinee) = walks(&statement("t"), mode).await?;
        for v in [bv, sv] {
            assert_eq!(v, [0, 3, 0, 3].map(Value::I64), "{mode:?}");
        }
        assert_eq!(bind, scrutinee, "{mode:?}");
        let (bv, bind) = walks(&whole("x"), mode).await?;
        let (sv, scrutinee) = walks(&whole("t"), mode).await?;
        for v in [bv, sv] {
            assert_eq!(v, [8, 4, 8, 4].map(Value::I64), "{mode:?}");
        }
        assert_eq!(bind, scrutinee, "{mode:?}");
    }
    Ok(())
}

// A pure collection callback with a select wakes whenever a capture read by
// any element's arm fires, not only the last element's arm.
#[tokio::test(flavor = "multi_thread")]
async fn pure_runner_select_wakes_on_earlier_elements_arm_capture() -> Result<()> {
    let code = r#"{
  let mut v0 = 0;
  v0 <- select v0 { n if n < 3 => n + 1, _ => never() };
  let m = map::filter_map_kv({2 => true, 7 => false}, |_, b| select b {
    true => `Keep((v0, true)),
    false => null
  });
  let a = array::map([true, false], |b| select b { true => v0, false => -1 });
  (m, a)
}"#;
    agrees(
        code,
        &[
            "[{0 => true}, [0, -1]]",
            "[{1 => true}, [1, -1]]",
            "[{2 => true}, [2, -1]]",
            "[{3 => true}, [3, -1]]",
        ],
    )
    .await
}

// A multi-statement catch handler behind a `Prune` boundary sees the error
// delivery's mark on both the `suppress_rethrow` and `Receipt::Passed`
// overlay paths under `PruneMode::Audit`.
#[tokio::test(flavor = "multi_thread")]
async fn catch_overlay_marks_handler_statement_readers() -> Result<()> {
    let suppress_code = r#"{
  let mut step = 0;
  step <- select step { k if k < 8 => k + 1, _ => never() };
  let go = filter(step, |k| k == 1 || k == 4);
  let ab = filter(step, |k| k == 3);
  let mut seen = 0;
  let r = seq go; abort(ab) {
    try {
      select live(step) { 2 => error(`Bad(20))?, 5 => error(`Bad(50))?, _ => never() }
    } with(e) {
      let copy = e;
      let code = select copy.0.error { `Bad(x) => x };
      seen <- code;
      code
    }
  };
  (step, seen)
}"#;
    let passed_code = r#"{
  let mut step = 0;
  step <- select step { k if k < 6 => k + 1, _ => never() };
  let awake = select step { 2 => false, _ => true };
  let mut seen = 0;
  let r = select awake {
    true => {
      catch(e) {
        let copy = e;
        let code = select copy.0.error { `Bad(x) => x };
        seen <- code;
        code
      };
      select step { k@ 1 => error(k ~ `Bad(10))?, k@ 4 => error(k ~ `Bad(40))?, _ => 0 }
    },
    false => -1
  };
  (step, seen)
}"#;
    for (code, last) in [(suppress_code, "[8, 50]"), (passed_code, "[6, 40]")] {
        let d_audit = run_delta_with(
            code,
            Mode::Interp,
            |ctx| ctx.control.set_prune_mode(PruneMode::Audit),
            Collect::Settled,
        )
        .await?;
        let expected: Vec<String> = d_audit.values.into_iter().map(show_value).collect();
        assert_eq!(expected.last().map(String::as_str), Some(last), "{expected:?}");
        agrees_with(
            code,
            &expected,
            |ctx| ctx.control.set_prune_mode(PruneMode::Audit),
            false,
        )
        .await?;
        agrees(code, &expected).await?;
    }
    Ok(())
}

// A `seq` step whose block statement reads a binding that fired while the step
// waited receives its injected catch-up fire under both `PruneMode::Audit` and
// real pruning without skipping the statement's boundary.
#[tokio::test(flavor = "multi_thread")]
async fn seq_step_block_statement_receives_injected_catch_up_fire() -> Result<()> {
    let code = r#"{
  let mut step = 0;
  step <- select step { k if k < 8 => k + 1, _ => never() };
  let mut x = never();
  x <- select step { 1 => 10, 4 => 20, _ => never() };
  let go = select step { 1 | 4 => step, _ => never() };
  let gate = select step { 3 => 1, 6 => 2, _ => never() };
  let mut out = 0;
  let r = seq go {
    gate;
    {
      let doubled = live(x) * 2;
      let bumped = doubled + 1;
      out <- bumped;
      bumped
    }
  };
  (step, out)
}"#;
    let d_audit = run_delta_with(
        code,
        Mode::Interp,
        |ctx| ctx.control.set_prune_mode(PruneMode::Audit),
        Collect::Settled,
    )
    .await?;
    let expected: Vec<String> = d_audit.values.into_iter().map(show_value).collect();
    assert_eq!(expected.last().map(String::as_str), Some("[8, 41]"), "{expected:?}");
    agrees_with(
        code,
        &expected,
        |ctx| ctx.control.set_prune_mode(PruneMode::Audit),
        false,
    )
    .await?;
    agrees(code, &expected).await
}
