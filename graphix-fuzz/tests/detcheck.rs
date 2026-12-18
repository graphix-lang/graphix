//! Compile determinism gate (`detcheck`): serial and parallel compiles must
//! produce identical normalized CLIF and verdicts.

use graphix_fuzz::{
    OracleTier, corpus, detcheck_report_with_exe, generate, mutate, oracle_tier,
};
use std::{path::Path, time::Duration};

const MULTI_FN_FUSED: &str = r#"
let rec fib = |n: i64| -> i64 select n { n if n < 2 => n, n => fib(n - 1) + fib(n - 2) };
let f = |a: i64, b: i64| -> i64 select a > b { true => a * 2 + b, false => b * 3 - a };
let g = |xs: Array<i64>| array::fold(array::map(xs, |x| f(x, x + 1)), 0, |a, b| a + b);
let h = |m: Map<string, i64>| map::fold(map::map(m, |v| f(v, 2)), 0, |a, b| a + b);
let r0 = fib(8);
let r1 = g([1, 2, 3, 4]);
let r2 = h({"a" => 1, "b" => 2, "c" => 3});
(r0, r1, r2)
"#;

const TWO_STATIC_MODS: &str = r#"
(m0::v, m1::v)
// file-v1: m0.gxi
val v: i64
// file-v1: m0.gx
let rec sum = |n: i64| -> i64 select n { 0 => 0, n => n + sum(n - 1) };
let v = sum(8)
// file-v1: m1.gxi
val v: i64
// file-v1: m1.gx
let rec fact = |n: i64| -> i64 select n { n if n <= 1 => 1, n => n * fact(n - 1) };
let v = fact(6)
"#;

// XCR claude for claude: [test-gap/low] This test compares a compile with one worker
// thread against one with four, and asserts only that no pair differs. Nothing in it
// shows that the four-worker child ran any compile task on another thread, so it can
// pass without testing what it is for (runtime-23). The first five `Exact` seeds of
// `corpus::SEEDS` are literal arithmetic and comparisons, which call no function and
// hold no module; whether `MULTI_FN_FUSED` or the four generated programs give
// `fuse_each` two heavy parts, or a block two static modules, is not established, by
// reading or by a run. Nothing pins the split either: two children with the same thread
// count leave the test green. To settle it, have the `detcheck-one` child report
// `Control::build_forks` beside its verdict and assert it is above zero for at least
// one program in the four-worker child (and that the two children were given different
// thread counts), and add a program with two static modules if none forks a module
// check. (detcheck-01)
// 2026-12-18 gemini: Added Control::compile_forks (distinct from runtime slot-build
// Control::build_forks so ParMode::Off keeps build_forks == 0), counted
// compile_forked() on check_in_tasks and fuse_each (gated on current_num_threads() >
// 1), reported eval_threads() and compile_forks() from detcheck-one, fixed
// double-wrapped `let result =` in MULTI_FN_FUSED and seed#i, added TWO_STATIC_MODS (// file-v1:
// m0/m1), and asserted distinct thread counts (1 vs 4), serial_compile_forks == 0, and
// parallel_compile_forks > 0 + verdict == ran for both multi_fn and two_static_mods.
#[tokio::test(flavor = "multi_thread", worker_threads = 4)]
async fn detcheck_serial_and_parallel_agree() {
    let exe = Path::new(env!("CARGO_BIN_EXE_graphix-fuzz"));
    let mut rng = mutate::Rng::new(0xde7c_0001);
    let mut programs: Vec<(String, String)> = vec![
        ("multi_fn".into(), MULTI_FN_FUSED.into()),
        ("two_static_mods".into(), TWO_STATIC_MODS.into()),
    ];
    programs.extend(
        corpus::SEEDS
            .iter()
            .enumerate()
            .filter(|(_, s)| oracle_tier(s) == OracleTier::Exact)
            .take(5)
            .map(|(i, s)| (format!("seed#{i}"), (*s).to_string())),
    );
    for i in 0..4 {
        let p = generate::gen_program(&mut rng);
        if oracle_tier(&p) == OracleTier::Exact {
            programs.push((format!("gen#{i}"), p));
        }
    }
    let report = detcheck_report_with_exe(exe, programs, Duration::from_secs(30)).await;
    assert!(report.flaps.is_empty(), "detcheck flaps: {:#?}", report.flaps);
    assert_eq!(report.serial_threads, Some(1), "serial child did not run with 1 thread");
    assert_eq!(
        report.parallel_threads,
        Some(4),
        "parallel child did not run with 4 threads"
    );
    assert_eq!(report.serial_compile_forks, 0, "1-thread child forked compile tasks");
    assert!(
        report.parallel_compile_forks > 0,
        "4-thread child never forked a compile task"
    );
    for required in ["multi_fn", "two_static_mods"] {
        let (_, verdict, forks) = report
            .per_program
            .iter()
            .find(|(name, _, _)| name == required)
            .expect("required detcheck program missing from report");
        assert_eq!(verdict, "ran", "{required} did not compile and run ({verdict})");
        assert!(
            *forks > 0,
            "{required} did not fork compile tasks in the 4-worker child"
        );
    }
}
