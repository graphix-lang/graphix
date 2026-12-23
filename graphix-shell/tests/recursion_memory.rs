//! The peak RSS a call activation and a collection slot cost the
//! node-walk, its stack included: the backstop for what
//! `stdlib/graphix-tests/tests/activation_heap.rs` does not count, which
//! holds their live heap bytes exactly, to caps a few percent over the cost.
//!
//! RSS is not exact: a run's peak moves by up to 2 MB with its timing (the
//! compile's thread-local pools), so a slope over 15,000 items spreads over
//! about 500 bytes between runs. The child runs one evaluation thread and
//! one glibc malloc arena (`MALLOC_ARENA_MAX=1`): otherwise preemption
//! across the runtime's threads spreads allocations over multiple arenas. The
//! slopes measure 8.8 to 9.4 KB an activation and 3.2 KB a slot. The
//! activation's ceiling sits 5% over the larger and the slot's 0.9 KB over
//! its slope; under heavy parallel load a single child can occasionally catch
//! a transient RSS spike, so if the first sample exceeds the ceiling or
//! linearity bound we take the minimum peak RSS over three runs at each size.
//! Only real growth past the ceiling (1 KB an activation) fails every run;
//! smaller growth is `activation_heap`'s to catch.

#![cfg(target_os = "linux")]

use compact_str::{CompactString, format_compact};
use std::{
    fs,
    process::{Command, Stdio},
};

const SIZES: [i64; 3] = [1, 5_000, 20_000];
const MAX_BYTES_PER_ACTIVATION: i64 = 9_850;

fn peak_rss_kb(program: &str) -> i64 {
    let file = tempfile::Builder::new().suffix(".gx").tempfile().unwrap();
    fs::write(file.path(), program).unwrap();
    let child = Command::new(env!("CARGO_BIN_EXE_graphix"))
        .arg("--no-cache")
        .arg("--no-fusion")
        .arg("--no-netidx")
        .env("GRAPHIX_PAR", "off")
        .env("GRAPHIX_EVAL_THREADS", "1")
        .env("MALLOC_ARENA_MAX", "1")
        .arg(file.path())
        .stdin(Stdio::null())
        .stdout(Stdio::null())
        .stderr(Stdio::inherit())
        .spawn()
        .unwrap();
    let pid = child.id() as libc::pid_t;
    let mut status = 0;
    let mut usage: libc::rusage = unsafe { std::mem::zeroed() };
    let reaped = unsafe { libc::wait4(pid, &mut status, 0, &mut usage) };
    assert_eq!(reaped, pid, "wait4 failed");
    assert!(
        libc::WIFEXITED(status) && libc::WEXITSTATUS(status) == 0,
        "the program did not compute the expected result (status {status:#x}): {program}"
    );
    usage.ru_maxrss
}

fn assert_linear_cost(what: &str, ceiling: i64, program: impl Fn(i64) -> CompactString) {
    let programs = SIZES.map(program);
    let mut peaks = programs.each_ref().map(|p| peak_rss_kb(p));
    let slopes = |[base, mid, deep]: [i64; 3]| {
        let low = (mid - base) * 1024 / (SIZES[1] - SIZES[0]);
        let high = (deep - mid) * 1024 / (SIZES[2] - SIZES[1]);
        (low, high)
    };
    let ok = |low: i64, high: i64| {
        high <= ceiling && high <= 2 * low.max(1024) && low <= 2 * high.max(1024)
    };
    let (mut low, mut high) = slopes(peaks);
    if !ok(low, high) {
        for _ in 0..2 {
            for (peak, prog) in peaks.iter_mut().zip(programs.iter()) {
                *peak = (*peak).min(peak_rss_kb(prog));
            }
            (low, high) = slopes(peaks);
            if ok(low, high) {
                break;
            }
        }
    }
    let [base, mid, deep] = peaks;
    eprintln!(
        "{what}: peak RSS at {SIZES:?}: {base}KB {mid}KB {deep}KB; {low}/{high} bytes per {what}"
    );
    assert!(high <= ceiling, "one {what} costs {high} bytes, over {ceiling}");
    assert!(
        high <= 2 * low.max(1024) && low <= 2 * high.max(1024),
        "{what} cost {low} bytes below {} deep, {high} bytes above",
        SIZES[1]
    );
}

#[test]
fn deep_recursion_memory_is_linear() {
    assert_linear_cost("activation", MAX_BYTES_PER_ACTIVATION, |depth| {
        let expected = depth * (depth + 1) / 2;
        format_compact!(
            "let rec f = |n: i64| -> i64 select n {{\n  0 => 0,\n  _ => n + f(n - 1)\n}};\n\
             sys::exit(select f({depth}) {{ {expected} => 0, _ => 1 }})\n"
        )
    });
}

const MAX_BYTES_PER_SLOT: i64 = 4 * 1024;

#[test]
fn collection_slot_memory_is_linear() {
    assert_linear_cost("slot", MAX_BYTES_PER_SLOT, |n| {
        let last = n - 1;
        format_compact!(
            "let values = array::init({n}, |i| i);\n\
             sys::exit(select (array::len(values), values[0]$, values[-1]$) {{\n\
             ({n}, 0, {last}) => 0, _ => 1\n}})\n"
        )
    });
}
