//! Differential oracle for the graphix fusion/JIT backend.
//!
//! A program runs under two configurations of the same front-end:
//! **interp** (`CFlag::FusionDisabled`, the node-walk reference) and
//! **jit** (fusion + cranelift, the system under test). For any
//! deterministic program they must produce the same observable result:
//! a per-cycle trace ([`trace::Trace`]) of every value `result` emits,
//! so extra fires, missing fires and wrong pacing are divergences too.
//! A program that never emits is an instant empty-trace agreement.
//! See `design/graphix_fuzz.md`.

pub mod callable;
pub mod corpus;
pub mod files;
pub mod generate;
pub mod image_fuzz;
pub mod mustreject;
pub mod mutate;
mod oracle;
mod orders;
mod outcome;
mod persistent;
mod regress;
pub mod repl_fuzz;
pub mod schedule;
mod subject;
#[cfg(test)]
mod test;
mod tm;
pub mod trace;
pub mod typemorph;
mod watched;
mod worker;

use graphix_compiler::ParMode;
use graphix_package::Package;

pub use oracle::{
    BatchVerdict, CheckOutcome, Divergence, Pair, Recorded, Run, Verdict, check,
    check_classified, check_judged, check_outcome, check_verdict, run_batch, run_named,
};
pub use orders::{
    Finding, Judge, SOURCE_KINDS, SOURCES, SourceKind, WorkOrder, minimize,
    run_work_order,
};
pub(crate) use orders::{OrderResult, Suspect, write_program};
pub(crate) use outcome::normalize_diag;
pub use outcome::{
    Containment, OracleTier, Outcome, Route, Strength, TWIN_TAG, oracle_tier, render,
    session_routes,
};
#[cfg(test)]
pub(crate) use persistent::PersistentRt;
pub(crate) use regress::collapse_numbers;
pub use regress::{
    Corpus, EXPECT_REJECT, FUSECHECK_MANIFEST, FuzzStats, Measured, OUTCOME_MANIFEST,
    Regression, fusecheck_mismatches, outcome_mismatches, pins_in_flight,
    regression_corpus_len, run_fusecheck, run_regression, selfcheck,
};
pub(crate) use subject::{
    Limits, RunOpts, SessionImage, registration_image, registration_image_source,
    run_subject, runtime_config,
};
pub use subject::{
    Session, Subject, check_only, cold_warm, compile_program, run_program,
    run_program_detcheck, run_program_routed, run_program_with_stats,
    run_program_with_stats_routed,
};
pub use tm::{
    Probed, TM_CAP, TmReport, TmVerdict, tm_checks, typemorph_child, typemorph_scan,
    typemorph_subject,
};
pub(crate) use worker::parallelism;
pub use worker::{
    ACTIVATION_BUDGET, CAMPAIGN_MINIMIZE_BUDGET, DetcheckReport, apply_mem_limit,
    check_isolated_report, detcheck, detcheck_one_pair, detcheck_report_with_exe,
    detcheck_with_exe, disable_core_dumps, fuzz, generate_campaign, normalize_clif,
    report_self_cpu, run_aggregator, self_cpu, selfcheck_one, set_budgets, windowed,
};

/// Every stdlib package, so generated programs can use the whole
/// language surface. Mirrors `graphix-tests`'s `TEST_REGISTER` (which is
/// `#[cfg(test)]`-gated and so not importable).
pub const REGISTER: &[&dyn Package] = graphix_package::package_refs!();

pub use graphix_package_core::testing::Mode;

/// The fork mode the fuzzer runs `mode` in: the node-walk's parallel runs
/// fork every fork point; the JIT's run the default mode over a tiny
/// base wake threshold ([`AUTO_T`]), exercising `Auto`'s probes, shapes
/// and feedback; the serial modes fork nothing, whatever
/// `GRAPHIX_PAR` says.
pub fn fuzz_par(mode: Mode) -> ParMode {
    match mode {
        Mode::Par => ParMode::Force,
        Mode::JitPar => ParMode::Auto,
        Mode::Interp | Mode::Jit | Mode::Unpruned => ParMode::Off,
    }
}

/// The base wake threshold, in ticks, fixed for the fuzzer's `Auto` runs.
/// Sites still account for observed overhead and unprofitable forks.
pub const AUTO_T: u64 = 4;

/// `GRAPHIX_FUZZ_FORK=0` disables the forced-fork runs (default on).
pub(crate) fn par_enabled() -> bool {
    std::env::var("GRAPHIX_FUZZ_FORK").map_or(true, |v| v != "0")
}

/// `GRAPHIX_FUZZ_CLEANUP=0` disables the post-delete cleanup/leak oracle
/// (default on).
pub(crate) fn cleanup_enabled() -> bool {
    std::env::var("GRAPHIX_FUZZ_CLEANUP").map_or(true, |v| v != "0")
}
