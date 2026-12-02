//! A warm start decodes a chain of statically bound functions in time
//! linear in its length: each imaged call site the dispatch of the one
//! above it decodes is dispatched in the same pass, so it registers no
//! reads to release again.

mod common;
#[cfg(target_os = "linux")]
use common::Instructions;
use common::{CACHE_LOG, graphix, program_image};
use std::fmt::Write;

fn chain_program(n: usize) -> (String, String) {
    let mut program = String::new();
    for i in 0..n {
        writeln!(program, "let v{i} = i64:{i};").unwrap();
    }
    writeln!(program, "let f{n} = |x: i64| -> i64 x;").unwrap();
    for i in (0..n).rev() {
        writeln!(program, "let f{i} = |x: i64| -> i64 f{}(x) + v{i};", i + 1).unwrap();
    }
    program.push_str("println(\"[f0(i64:1)]\");\n");
    program.push_str("sys::exit(sys::time::after_idle(duration:1.ms, 0))\n");
    let sum = (n * (n - 1) / 2 + 1).to_string();
    (program, sum)
}

#[cfg(target_os = "linux")]
fn warm_work(n: usize) -> u64 {
    let (program, sum) = chain_program(n);
    let dir = tempfile::tempdir().expect("tempdir");
    let env = [CACHE_LOG, ("GRAPHIX_EVAL_THREADS", "1")];
    let cold = graphix(dir.path(), &program, &["--no-fusion"], &env);
    assert!(cold.status.success(), "{}", cold.stderr);
    assert_eq!(program_image(&cold), (true, false), "{}", cold.log);
    assert_eq!(cold.stdout.trim(), sum);
    let count = Instructions::count()
        .expect("count instructions (kernel.perf_event_paranoid must be 2 or lower)");
    let warm = graphix(dir.path(), &program, &["--no-fusion"], &env);
    let work = count.read();
    assert!(warm.status.success(), "{}", warm.stderr);
    assert_eq!(program_image(&warm), (false, true), "{}", warm.log);
    assert_eq!(warm.stdout.trim(), sum);
    work
}

#[test]
fn a_warm_chain_decodes_in_linear_time() {
    #[cfg(target_os = "linux")]
    {
        const N: usize = 1500;
        let base = warm_work(1);
        let one = warm_work(N).saturating_sub(base);
        let two = warm_work(2 * N).saturating_sub(base);
        let ratio = two as f64 / one.max(1) as f64;
        eprintln!(
            "warm chain decode: N={N} -> {one}, 2N={} -> {two}, ratio {ratio:.2}",
            2 * N
        );
        assert!(
            ratio < 2.8,
            "warm chain decode grew super-linearly: {one} at {N}, {two} at {} ({ratio:.2}x)",
            2 * N
        );
    }
    #[cfg(not(target_os = "linux"))]
    {
        let (program, sum) = chain_program(3000);
        let dir = tempfile::tempdir().expect("tempdir");
        let cold = graphix(dir.path(), &program, &["--no-fusion"], &[CACHE_LOG]);
        assert_eq!(program_image(&cold), (true, false), "{}", cold.log);
        let warm = graphix(dir.path(), &program, &["--no-fusion"], &[CACHE_LOG]);
        assert_eq!(program_image(&warm), (false, true), "{}", warm.log);
        assert_eq!(cold.stdout.trim(), sum);
        assert_eq!(warm.stdout.trim(), sum);
    }
}
