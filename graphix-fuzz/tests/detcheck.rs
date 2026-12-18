//! Compile determinism gate (`detcheck`): serial and parallel compiles must
//! produce identical normalized CLIF and verdicts.

use graphix_fuzz::{
    OracleTier, corpus, detcheck_with_exe, generate, mutate, oracle_tier,
};
use std::{path::Path, time::Duration};

const MULTI_FN_FUSED: &str = r#"
let result = {
  let rec fib = |n: i64| -> i64 select n { n if n < 2 => n, n => fib(n - 1) + fib(n - 2) };
  let f = |a: i64, b: i64| -> i64 select a > b { true => a * 2 + b, false => b * 3 - a };
  let g = |xs: Array<i64>| array::fold(array::map(xs, |x| f(x, x + 1)), 0, |a, b| a + b);
  let h = |m: Map<string, i64>| map::fold(map::map(m, |v| f(v, 2)), 0, |a, b| a + b);
  (fib(8), g([1, 2, 3, 4]), h({"a" => 1, "b" => 2, "c" => 3}))
}
"#;

// CR claude for claude: [test-gap/low] This test compares a compile with one worker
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
#[tokio::test(flavor = "multi_thread", worker_threads = 4)]
async fn detcheck_serial_and_parallel_agree() {
    let exe = Path::new(env!("CARGO_BIN_EXE_graphix-fuzz"));
    let mut rng = mutate::Rng::new(0xde7c_0001);
    let mut programs: Vec<(String, String)> =
        vec![("multi_fn".into(), MULTI_FN_FUSED.into())];
    programs.extend(
        corpus::SEEDS
            .iter()
            .enumerate()
            .filter(|(_, s)| oracle_tier(s) == OracleTier::Exact)
            .take(5)
            .map(|(i, s)| (format!("seed#{i}"), format!("let result = {s}"))),
    );
    for i in 0..4 {
        let p = generate::gen_program(&mut rng);
        if oracle_tier(&p) == OracleTier::Exact {
            programs.push((format!("gen#{i}"), p));
        }
    }
    let flaps = detcheck_with_exe(exe, programs, Duration::from_secs(30)).await;
    assert!(flaps.is_empty(), "detcheck flaps: {flaps:#?}");
}
