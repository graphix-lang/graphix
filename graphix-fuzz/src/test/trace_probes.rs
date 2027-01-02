use crate::{
    Mode, REGISTER, fuzz_par,
    oracle::{
        BatchVerdict, Divergence, Oracle, Pair, Run, Verdict, check_verdict, run_batch,
    },
    orders::{
        Judge, crash_claim, crash_class, finding_key, refusal_class, typemorph_work_order,
    },
    outcome::{
        Containment, OracleTier, Outcome, Route, environment_stopped_it,
        environmental_hang, oracle_tier,
    },
    regress::{Corpus, EXPECT_REJECT, misdeclared},
    subject::{NoImage, Session, no_image, restorable, run_program},
    tm::{Flip, confirmed_flips, tm_report},
    trace,
    worker::{
        CPU_REPORT, child_command, child_cpu, report_self_cpu, sandbox, selfcheck_label,
        selfcheck_one,
    },
};
use ahash::AHashMap;
use arcstr::ArcStr;
use graphix_compiler::{
    FusionStats, Scope,
    expr::{ModPath, VfsResolver},
    rt::{TraceEvent, TraceSegment},
};
use graphix_package_core::testing::{TestCtx, config};
use netidx_core::path::Path;
use netidx_value::Value;
use std::time::Duration;
use tokio::sync::mpsc;

/// Drive one traced run: `trace_start`, compile (`prelude` top-level
/// decls, then the `{ mod test; test::result }` wrap over `program`),
/// wait for epoch 0, then per epoch set every named root input and
/// wait again. Returns one segment per epoch and the program's own
/// [`FusionStats`] delta. Input decls go in `prelude`, where they are
/// reachable by name from root.
async fn drive_traced(
    mode: Mode,
    prelude: &str,
    program: &str,
    max_events: usize,
    max_cycles: u64,
    epochs: &[&[(&str, i64)]],
) -> (Vec<TraceSegment>, FusionStats) {
    let (tx, rx) = mpsc::channel(1024);
    let tbl = AHashMap::from_iter([(
        Path::from("/test.gx"),
        graphix_compiler::expr::VfsEntry::from(ArcStr::from(format!(
            "use super::*; {program}"
        ))),
    )]);
    let resolver = VfsResolver::new(tbl);
    let ctx = async {
        TestCtx::start(
            config(tx, REGISTER, vec![resolver], move |ctx| {
                ctx.control.set_par_mode(fuzz_par(mode));
                ctx.control.set_prune_mode(mode.prune())
            })?
            .flags(mode.flags()),
        )
        .await
    }
    .await
    .expect("runtime init");
    let base = ctx.fusion_stats().await.expect("base stats");
    ctx.rt.trace_start(max_events, max_cycles).expect("trace_start");
    let text = format!("{prelude}\n{{ mod test; test::result }}");
    let comp = ctx.rt.compile(ArcStr::from(text)).await.expect("compile");
    let mut stats = ctx.fusion_stats().await.expect("stats");
    stats.attempted -= base.attempted;
    stats.fused -= base.fused;
    stats.failed.drain(..base.failed.len());
    let mut segs = vec![ctx.rt.trace_wait_idle().await.expect("epoch 0")];
    let mut refs = AHashMap::new();
    for sets in epochs {
        for (name, v) in sets.iter() {
            if !refs.contains_key(name) {
                let r = ctx
                    .rt
                    .compile_ref_by_name(
                        &comp.env,
                        &Scope::root(),
                        &ModPath::from([*name]),
                    )
                    .await
                    .unwrap_or_else(|e| panic!("no input {name}: {e}"));
                refs.insert(*name, r);
            }
            refs.get_mut(name).unwrap().set(*v).expect("set");
        }
        segs.push(ctx.rt.trace_wait_idle().await.expect("epoch segment"));
    }
    // `comp` and the refs hold GXHandle clones and must drop before
    // the channel receiver
    drop(refs);
    drop(comp);
    ctx.shutdown().await;
    drop(rx);
    (segs, stats)
}

/// Project a segment onto mode-comparable data: (cycle relative to
/// the segment's first event, value), `None` for the `Compiled`
/// anchor. ExprIds are process-local and dropped.
fn shape(seg: &TraceSegment) -> Vec<(u64, Option<Value>)> {
    let base = match seg.events.first() {
        None => 0,
        Some(TraceEvent::Compiled { cycle, .. } | TraceEvent::Updated { cycle, .. }) => {
            *cycle
        }
    };
    seg.events
        .iter()
        .map(|e| match e {
            TraceEvent::Compiled { cycle, .. } => (*cycle - base, None),
            TraceEvent::Updated { cycle, value, .. } => {
                (*cycle - base, Some(value.clone()))
            }
        })
        .collect()
}

fn shapes(segs: &[TraceSegment]) -> Vec<Vec<(u64, Option<Value>)>> {
    segs.iter().map(shape).collect()
}

/// A synchronous program's value, emitted during the compile cycle,
/// is in the trace at offset 0 under both modes.
#[tokio::test(flavor = "multi_thread", worker_threads = 2)]
async fn trace_captures_sync_result() {
    let prog = "let result = i64:2 + i64:3";
    let (i, _) = drive_traced(Mode::Interp, "", prog, 512, 64, &[]).await;
    let (j, _) = drive_traced(Mode::Jit, "", prog, 512, 64, &[]).await;
    let want = vec![vec![(0, None), (0, Some(Value::I64(5)))]];
    assert_eq!(shapes(&i), want, "interp trace");
    assert_eq!(shapes(&j), want, "jit trace");
    for s in i.iter().chain(j.iter()) {
        assert!(!s.capped_cycles && !s.capped_events, "no caps: {s:?}");
    }
}

/// One panic site reached with other values, dumped or not, is one
/// crash class, and a crash's key minimizes in children.
#[test]
fn crash_classes_ignore_values() {
    let a = crash_class(
        "signal: 6 (SIGABRT) (core dumped) | range start index 1 out of range for \
             slice of length 0 | note: run with `RUST_BACKTRACE=1` environment variable",
    );
    let b = crash_class(
        "signal: 6 (SIGABRT) | range start index 2 out of range for slice of length 1 \
             | note: run with `RUST_BACKTRACE=1` environment variable",
    );
    assert_eq!(a, b);
    assert_eq!(
        a,
        "CRASH signal: N (SIGABRT) | range start index N out of range for slice of length N"
    );
    let t = Duration::from_secs(1);
    assert!(matches!(Judge::for_key(Some(&a), t), Judge::Isolated(_)));
    assert!(matches!(Judge::for_key(Some("Engine (..)"), t), Judge::InProcess(_)));
}

/// Two panic sites with one message are two classes; a crash with no
/// words claims per program, and a recorded crash's claim counts on
/// reload.
#[test]
fn crash_claims_tell_causes_apart() {
    let at = |site: &str| {
        format!(
            "signal: 6 (SIGABRT) | panicked at {site} | called `Option::unwrap()` on a \
                 `None` value | note: run with `RUST_BACKTRACE=1` environment variable"
        )
    };
    let (a, b) = (at("src/a.rs:12:5"), at("src/a.rs:40:5"));
    assert_ne!(crash_class(&a), crash_class(&b));
    assert!(
        crash_class(&a).contains("panicked at src/a.rs:12:5 | "),
        "{}",
        crash_class(&a)
    );
    assert_eq!(crash_claim(&a, "1"), crash_class(&a));
    let hang = "HANG (outer deadline)";
    assert_eq!(crash_claim(hang, "f(1)"), crash_claim(hang, "f(2)"));
    assert_ne!(crash_claim(hang, "f(1)"), crash_claim(hang, "g(1)"));
    let dir = tempfile::tempdir().unwrap();
    let corpus = Corpus::load(dir.path());
    let claim = crash_claim(hang, "f(1)");
    assert!(corpus.claim(&claim));
    assert!(corpus.record_crash("f(1)", hang, &claim, None));
    let reloaded = Corpus::load(dir.path());
    assert_eq!(reloaded.keys.lock().unwrap().get(&claim), Some(&1));
}

/// Two builds that refuse what the check accepted for two reasons are
/// two keys; one reason met with other variable ids, at another place
/// in another program, is one.
#[test]
fn check_findings_key_on_what_the_build_refused() {
    let refused = |code: &str, cause: &str| {
        Divergence {
        code: code.to_string(),
        reference: Outcome::Checked,
        tested: Outcome::CompileErr(
            format!(
                "in program\n\nCaused by:\n    0: at: line: 1, column: 3, in: {code}\n    \
                 1: {cause}"
            )
            .into(),
        ),
        tier: OracleTier::Exact,
        pair: Pair::Check,
    }
    };
    let instance = "an instance at fn(a: '_8360: unbound) -> _ of a definition typed X";
    let a = finding_key(&refused("f(1)", instance));
    let b = finding_key(&refused("{ g(2) }", &instance.replace("8360", "9117")));
    let c = finding_key(&refused("f(1)", "type mismatch i64 does not contain string"));
    assert_eq!(a, b);
    assert_ne!(a, c);
    assert!(
        a.ends_with("an instance at fn(a: '_N: unbound) -> _ of a definition typed X")
    );
    assert_eq!(refusal_class("no chain at all 12"), "no chain at all N");
}

/// A marker names a builtin, not the tail of a longer name, a string's
/// text or a binding's name; what a string interpolates is code.
#[test]
fn oracle_markers_are_whole_names() {
    assert_eq!(oracle_tier("{ let s = \"throttle\"; s }"), OracleTier::Exact);
    assert_eq!(oracle_tier("{ let s = r#\"rand::\"#; s }"), OracleTier::Exact);
    assert_eq!(oracle_tier("{ let local_addr = 1; local_addr }"), OracleTier::Exact);
    assert_eq!(oracle_tier("{ let s = \"\\\"rand::\"; s }"), OracleTier::Exact);
    assert_eq!(oracle_tier("rand::rand()"), OracleTier::Excluded);
    let interp = "\"[a[0]]-[json::read(\"1\")$]\"";
    assert_eq!(oracle_tier(interp), OracleTier::FinalValues);
    let template = "\"\"\"[x] \\[pack::read(b)$]\"\"\"";
    assert_eq!(oracle_tier(template), OracleTier::FinalValues);
    assert_eq!(oracle_tier("\"\\[json::read(b)]\""), OracleTier::Exact);
    assert_eq!(oracle_tier("r\"[json::read(b)]\""), OracleTier::Exact);
    let read = "sys::fs::read_all(\"/x\")";
    assert_eq!(oracle_tier(read), OracleTier::FinalValues);
    let err = "{ let e = error(`X); sys::fs::read_all(\"/x\") }";
    assert_eq!(oracle_tier(err), OracleTier::FinalValues);
    let pure = "sys::time::add(datetime:\"2020-01-01T00:00:00Z\", duration:1.s)";
    assert_eq!(oracle_tier(pure), OracleTier::Exact);
    let summed = "{ let t = m0::tsum(i64:1); sys::fs::read_all(\"/x\") }";
    assert_eq!(oracle_tier(summed), OracleTier::FinalValues);
    let counted = "{ let c = count(i64:1); sys::fs::read_all(\"/x\") }";
    assert_eq!(oracle_tier(counted), OracleTier::Excluded);
    let ranged = "(range(i64:0, i64:4), sys::fs::read_all(\"/x\"))";
    assert_eq!(oracle_tier(ranged), OracleTier::Excluded);
    let queued = "{ let qf = queuefn(#clock: 1, |x: i64| x); qf(json::read(b)$) }";
    assert_eq!(oracle_tier(queued), OracleTier::Excluded);
    let comment_quote =
        "let a = 1; // a \"quote\nrand::rand(#start: 0, #end: 10, #clock: a)";
    assert_eq!(oracle_tier(comment_quote), OracleTier::Excluded);
    assert_eq!(oracle_tier("let a = 1; // rand::rand()\na"), OracleTier::Exact);
    assert_eq!(
        oracle_tier("audio::effect::custom(|s, _, l, r, _| (s, l, r))"),
        OracleTier::Excluded
    );
}

/// A session pair's labels name its mode, route and session, the
/// forked modes' included.
#[test]
fn session_labels_name_the_route_and_session() {
    let labels = |p: Pair| {
        let (a, b) = p.labels();
        (a.to_string(), b.to_string())
    };
    let cold = labels(Pair::Cold(Mode::JitPar, Route::Dispatch));
    assert_eq!(cold, ("jit/par/dispatch/nocache".into(), "jit/par/dispatch/cold".into()));
    let warm = labels(Pair::Warm(Mode::Par, Route::InLanguage));
    assert_eq!(warm, ("interp/par/cold".into(), "interp/par/warm".into()));
    let jpw = labels(Pair::Warm(Mode::JitPar, Route::InLanguage));
    assert_eq!(jpw, ("jit/par/nocache".into(), "jit/par/warm".into()));
    assert_eq!(labels(Pair::Par(Mode::JitPar)), ("interp".into(), "jit/par".into()));
    let jit = labels(Pair::Cold(Mode::Jit, Route::InLanguage));
    assert_eq!(jit, ("jit/nocache".into(), "jit/cold".into()));
}

/// A net program that did nothing beside one that ran away says nothing;
/// a run that showed anything, a program off the environment and a
/// construction timeout all still do.
#[test]
fn the_environment_decides_whether_a_program_runs_at_all() {
    let net = "sys::net::subscribe(\"/a\")";
    let idle = Outcome::Trace(trace::Trace {
        epochs: Vec::new(),
        stdout: Vec::new(),
        exit: None,
    });
    let stuck = Outcome::Timeout(Containment::ActivationBudget);
    assert!(environment_stopped_it(net, &idle, &stuck));
    assert!(environment_stopped_it(net, &stuck, &idle));
    assert!(!environment_stopped_it("1 + 1", &idle, &stuck));
    let compile = Outcome::Timeout(Containment::Compile);
    assert!(!environment_stopped_it(net, &idle, &compile));
    assert!(!environment_stopped_it(net, &stuck, &stuck));
    let shown = Outcome::single(Value::I64(1));
    assert!(!environment_stopped_it(net, &shown, &stuck));
}

/// A run contained after the runtime's construction wrote its image
/// there, so a failed write is the warm outcome, never the cold one;
/// a JIT that could not be built is the environment's failure, which
/// leaves the warm outcome the cold one.
#[test]
fn contained_runs_report_a_failed_image_write() {
    let failed = || Err(NoImage::Failed("x".to_string()));
    for c in
        [Containment::Deadline, Containment::StackBudget, Containment::ActivationBudget]
    {
        let warm = restorable(&Outcome::Timeout(c), failed());
        assert!(matches!(warm, Err(Outcome::RuntimeErr(_))), "{c:?}: {warm:?}");
    }
    let unfused = Outcome::Timeout(Containment::Deadline);
    let warm = restorable(&unfused, Err(NoImage::NoJit));
    assert!(matches!(warm, Err(Outcome::Timeout(Containment::Deadline))), "{warm:?}");
    let shown = Outcome::single(Value::I64(1));
    let warm = restorable(&shown, Err(NoImage::NoJit));
    assert!(matches!(warm, Err(Outcome::Trace(_))), "{warm:?}");
    let compile = Outcome::Timeout(Containment::Compile);
    let warm = restorable(&compile, no_image());
    assert!(matches!(warm, Err(Outcome::Timeout(Containment::Compile))), "{warm:?}");
    let rejected = Outcome::CompileErr("e".into());
    assert!(matches!(restorable(&rejected, no_image()), Err(Outcome::CompileErr(_))));
}

/// A FinalValues epoch spans every settle round, so a print that
/// follows an async reply landing after the first idle is captured in
/// the epoch it happened in.
#[tokio::test(flavor = "multi_thread", worker_threads = 2)]
async fn settle_rounds_capture_late_prints() {
    let dir = tempfile::tempdir().unwrap();
    let path = dir.path().join("big.txt");
    std::fs::write(&path, format!("{}\n", "x".repeat(99)).repeat(200_000)).unwrap();
    let escaped = path.to_string_lossy().replace('\\', "\\\\");
    let prog = format!(
        "{{ let n = str::len(sys::fs::read_all(\"{escaped}\")$); println(\"got [n]\"); n }}"
    );
    assert_eq!(oracle_tier(&prog), OracleTier::FinalValues);
    let Outcome::Trace(t) =
        run_program(&prog, Mode::Interp, std::time::Duration::from_secs(60)).await
    else {
        panic!("{prog}: no trace");
    };
    let printed: Vec<_> = t.stdout.iter().map(|l| (l.epoch, l.text.as_str())).collect();
    assert_eq!(printed, [(0, "got 20000000\n")], "{prog}");
}

/// A subject's `sys::exit` ends it in the cycle that asks, on both
/// engines: the trace stops at that cycle's value, short of its cap,
/// and holds the code. A counter that ran on would fill the trace.
#[tokio::test(flavor = "multi_thread", worker_threads = 2)]
async fn exit_ends_the_trace_in_its_cycle() {
    let prog = "{ let mut n = 0; n <- n + 1; \
                    sys::exit(select n { m if m == 20 => m - 17, _ => never() }); n }";
    let counted: Vec<Value> = (0..=20).map(Value::I64).collect();
    for mode in [Mode::Interp, Mode::Jit] {
        let o = run_program(prog, mode, std::time::Duration::from_secs(60)).await;
        let Outcome::Trace(t) = o else { panic!("{mode:?}: {o:?}") };
        assert_eq!(t.exit, Some(3), "{mode:?}");
        assert!(!t.epochs.iter().any(|e| e.capped), "{mode:?}: {t:?}");
        let values: Vec<Value> = t
            .epochs
            .iter()
            .flat_map(|e| e.events.iter().map(|(_, v)| v.clone()))
            .collect();
        assert_eq!(values, counted, "{mode:?}");
    }
}

/// A comment above the body is legal, the reject marker included: a
/// well-typed program under `// expect: reject` runs, so a pin whose
/// refusal regressed to acceptance fails the gate.
#[tokio::test(flavor = "multi_thread", worker_threads = 2)]
async fn leading_comments_do_not_reject() {
    for prog in
        ["// expect: reject\ni64:2 + i64:3", "// a note\n{ let x = i64:1; x + i64:1 }"]
    {
        let (d, v) = check_verdict(prog, std::time::Duration::from_secs(60)).await;
        assert!(d.is_none(), "{prog}: {d:?}");
        assert!(matches!(v, Verdict::Ran), "{prog}: {v:?}");
    }
}

/// A reference's bind id and a lambda's minted id differ between runs;
/// the trace shows neither, so such a program compares like any other.
#[tokio::test(flavor = "multi_thread", worker_threads = 2)]
async fn references_and_abstract_fns_compare() {
    for prog in [
        "{ let x = i64:5; (&x, &x, &i64:1, x + i64:1) }",
        "type F = Abstract<fn(x: i64) -> i64>;\n{ let f = F(|x: i64| x + i64:1); (f, i64:2) }",
    ] {
        let (d, v) = check_verdict(prog, std::time::Duration::from_secs(60)).await;
        assert!(d.is_none(), "{prog}: {d:?}");
        assert!(matches!(v, Verdict::Ran), "{prog}: {v:?}");
    }
}

/// A trace whose observable is a first-class function value is
/// compile-stable (fn values normalize to their source).
#[tokio::test(flavor = "multi_thread", worker_threads = 2)]
async fn selfcheck_fn_valued_trace_is_stable() {
    let prog = r#"
{
  let rec sum_to = |n, acc| select n {
    i64:0 => acc,
    _ => sum_to(n - i64:1, acc)
  };
  sum_to(i64:3, buffer::to_string)
}
"#;
    let flaky = selfcheck_one(prog, std::time::Duration::from_secs(60)).await;
    assert_eq!(flaky, Vec::<&'static str>::new());
}

/// A bottom program resolves instantly with an anchor-only trace.
#[tokio::test(flavor = "multi_thread", worker_threads = 2)]
async fn trace_bottom_is_instant_and_empty() {
    let prog = "let result = i64:1 / i64:0";
    let (i, _) = drive_traced(Mode::Interp, "", prog, 512, 64, &[]).await;
    let (j, _) = drive_traced(Mode::Jit, "", prog, 512, 64, &[]).await;
    let want = vec![vec![(0, None)]];
    assert_eq!(shapes(&i), want, "interp trace");
    assert_eq!(shapes(&j), want, "jit trace");
}

/// The injection contract: a root-level `let in0: T = default; in0
/// <- never(default)` is a settable input that fuses under Jit, each
/// epoch's set flows through, traces agree across modes, and
/// segments drain.
#[tokio::test(flavor = "multi_thread", worker_threads = 2)]
async fn trace_d4_injection_contract() {
    let prelude = "let mut in0: i64 = 0;\nin0 <- never(0);";
    let prog = "let result = in0 * i64:2";
    let epochs: &[&[(&str, i64)]] = &[&[("in0", 21)], &[("in0", 5)]];
    let (i, _) = drive_traced(Mode::Interp, prelude, prog, 512, 64, epochs).await;
    let (j, jstats) = drive_traced(Mode::Jit, prelude, prog, 512, 64, epochs).await;
    let si = shapes(&i);
    let sj = shapes(&j);
    assert_eq!(si, sj, "interp vs jit traces");
    assert_eq!(si.len(), 3, "epoch 0 + 2 injection epochs");
    // epoch 0: one `Compiled` anchor per top-level expr plus the
    // default flowing through
    assert_eq!(si[0], vec![(0, None), (0, None), (0, None), (0, Some(Value::I64(0)))]);
    // injection epochs: result and the input-ref's own echo, same
    // cycle, nothing carried over
    for (seg, (r, in0)) in si[1..].iter().zip([(42, 21), (10, 5)]) {
        let vals: Vec<_> = seg.iter().filter_map(|(_, v)| v.clone()).collect();
        assert_eq!(vals, vec![Value::I64(r), Value::I64(in0)], "epoch events: {seg:?}");
        assert!(seg.iter().all(|(c, _)| *c == seg[0].0), "single-cycle epoch");
    }
    assert!(
        jstats.fused > 0,
        "the never-gated input region must fuse; failures: {:?}",
        jstats.failed
    );
}

/// A runaway `x <- x + 1` is cut by the cycle cap at a point that is
/// a pure function of the program's own event stream, in both modes.
#[tokio::test(flavor = "multi_thread", worker_threads = 2)]
async fn trace_runaway_cap_determinism() {
    let prog = "let mut x = i64:0;\nx <- x + i64:1;\nlet result = x";
    let (i1, _) = drive_traced(Mode::Interp, "", prog, 512, 24, &[]).await;
    let (i2, _) = drive_traced(Mode::Interp, "", prog, 512, 24, &[]).await;
    let (j1, _) = drive_traced(Mode::Jit, "", prog, 512, 24, &[]).await;
    let (j2, _) = drive_traced(Mode::Jit, "", prog, 512, 24, &[]).await;
    assert_eq!(shapes(&i1), shapes(&i2), "interp self-determinism");
    assert_eq!(shapes(&j1), shapes(&j2), "jit self-determinism");
    assert_eq!(shapes(&i1), shapes(&j1), "interp vs jit");
    let seg = &i1[0];
    assert!(seg.capped_cycles, "runaway must hit the cycle cap: {seg:?}");
    let vals: Vec<_> = shape(seg).into_iter().filter_map(|(_, v)| v).collect();
    assert_eq!(vals.len(), 24, "one value per active cycle up to the cap");
    assert_eq!(vals[0], Value::I64(0));
    assert_eq!(vals[23], Value::I64(23));
}

/// An eventless spinner (a self-connect loop whose only traced
/// output is permanently bottom) hits the worked-cycle cap in both
/// modes with identical traces.
#[tokio::test(flavor = "multi_thread", worker_threads = 2)]
async fn trace_eventless_spinner_caps() {
    let prog = "let mut x = i64:0;\nx <- x + i64:1;\nlet result = x + (x % i64:0)";
    let (i1, _) = drive_traced(Mode::Interp, "", prog, 512, 24, &[]).await;
    let (i2, _) = drive_traced(Mode::Interp, "", prog, 512, 24, &[]).await;
    let (j1, _) = drive_traced(Mode::Jit, "", prog, 512, 24, &[]).await;
    assert_eq!(shapes(&i1), shapes(&i2), "interp self-determinism");
    assert_eq!(shapes(&i1), shapes(&j1), "interp vs jit");
    let seg = &i1[0];
    assert!(seg.capped_cycles, "spinner must hit the cycle cap: {seg:?}");
    let jseg = &j1[0];
    assert!(jseg.capped_cycles, "jit spinner must cap too: {jseg:?}");
}

/// A reference that loops inside one cycle is probed for the stall
/// whatever its session: a cold run's too, the warm pair's reference.
#[tokio::test(flavor = "multi_thread", worker_threads = 2)]
async fn a_cold_reference_that_loops_in_a_cycle_stalls() {
    let code = "{ let rec lp = |n: i64| -> i64 \
                    select n { i64:0 => i64:0, _ => lp(n - i64:1) }; \
                    lp(i64:9000000000000000000) }";
    // the loop never ends: any budget past the cold compile shows the stall
    let budget = Duration::from_secs(4);
    let o = Oracle::new(code, OracleTier::Exact, budget, None);
    let cold = Run {
        mode: Mode::Jit,
        route: Route::InLanguage,
        session: Session::Cold,
        callable_reuse: true,
    };
    let stalled = o.stalled(cold, budget).await;
    assert!(
        matches!(stalled, Some(Outcome::Timeout(Containment::Deadline))),
        "{stalled:?}"
    );
}

/// A subject typemorph cannot run comes back unjudged, for the
/// fresh-process path to record, never as an agreement.
#[tokio::test(flavor = "multi_thread", worker_threads = 2)]
async fn a_typemorph_subject_that_cannot_run_is_handed_back() {
    let bad = "// schedule-v1: cap=x events=64; in0=i64:1\n{ let a = in0; a + 1 }";
    let mut out = Vec::new();
    typemorph_work_order(&[bad.to_string()], Duration::from_secs(10), &mut out).await;
    let text = String::from_utf8(out).unwrap();
    assert!(text.starts_with(&format!("V 0 U\nP 0 {}\n{bad}\n", bad.len())), "{text}");
    assert_eq!(tm_report("HARNESS no runtime\n".into()), Err("no runtime".into()));
    assert_eq!(tm_report("BASE accept\n".into()), Ok("BASE accept\n".into()));
}

/// Only a flip both the batch child and the fresh process showed is
/// confirmed; one only either showed is the unconfirmed class.
#[test]
fn a_typeflip_is_confirmed_only_by_the_probe_the_batch_flipped() {
    let flip = |id: &str| Flip { id: id.into(), head: "h".into(), mutant: None };
    let ids = |f: &[Flip]| f.iter().map(|f| f.id.clone()).collect::<Vec<_>>();
    let batch = ["a#1".to_string()];
    let (f, ok) = confirmed_flips(vec![flip("a#1"), flip("b#2")], &batch);
    assert_eq!((ids(&f), ok), (vec!["a#1".into(), "unconfirmed".into()], true));
    let (f, ok) = confirmed_flips(vec![flip("b#2")], &batch);
    assert_eq!((ids(&f), ok), (vec!["unconfirmed".into()], false));
    let (f, ok) = confirmed_flips(vec![flip("a#1")], &batch);
    assert_eq!((ids(&f), ok), (vec!["a#1".into()], true));
    let (f, ok) = confirmed_flips(vec![], &batch);
    assert_eq!((ids(&f), ok), (vec!["unconfirmed".into()], false));
}

/// A marked pin that compiles is misdeclared whatever its verdict
/// says, an unsure or excluded one included.
#[tokio::test(flavor = "multi_thread", worker_threads = 2)]
async fn a_marked_pin_that_compiles_is_misdeclared() {
    let prog = format!("{EXPECT_REJECT}\ni64:1");
    for v in [Verdict::Ran, Verdict::Contained, Verdict::Unsure, Verdict::Excluded] {
        let d = misdeclared(&prog, v, Duration::from_secs(10)).await;
        assert!(d.is_some_and(|d| d.pair == Pair::Accepted), "{v}");
    }
    assert!(
        misdeclared(&prog, Verdict::Rejected, Duration::from_secs(10)).await.is_none()
    );
}

/// Both builds refusing a subject is its own batch verdict, which a
/// campaign counts.
#[tokio::test(flavor = "multi_thread", worker_threads = 2)]
async fn a_subject_both_builds_refuse_is_counted() {
    let mut got = None;
    let prog = ["i64:1 + \"x\"".to_string()];
    run_batch(&prog, Duration::from_secs(10), |_, v| got = Some(v)).await;
    assert_eq!(got, Some(BatchVerdict::Refused));
}

/// A worker child runs below the directory of the files its parent
/// reads back, so no relative path a subject writes reaches them.
#[test]
fn a_subject_cannot_write_its_own_verdict() {
    let mut cmd = child_command();
    let sb = sandbox(&mut cmd);
    let cwd = cmd.as_std().get_current_dir().expect("a cwd").to_path_buf();
    assert!(cwd.is_dir() && cwd.starts_with(sb.path()) && cwd != sb.path());
    report_self_cpu(&sb.path().join("verdict"));
    assert!(child_cpu(sb.path()) > Duration::ZERO);
    assert!(!cwd.join(CPU_REPORT).exists());
}

#[test]
fn selfcheck_labels_are_what_its_children_write() {
    for l in ["interp", "jit", "interp-dispatch", "jit-dispatch", "inconclusive"] {
        assert_eq!(selfcheck_label(l), Some(l));
    }
    assert_eq!(selfcheck_label("par"), None);
}

/// The pure time arithmetic reads no clock, so its hang is no
/// environment's.
#[test]
fn pure_time_arithmetic_hangs_are_findings() {
    assert!(!environmental_hang("sys::time::add_dur(d, duration:1.s)"));
    assert!(!environmental_hang("sys::time::diff(a, b)"));
    assert!(environmental_hang("sys::time::timer(duration:1.s, false)"));
    assert!(environmental_hang("rand::rand(#clock: x)"));
}

/// `trace_wait_idle` without `trace_start` is an error, not a hang.
#[tokio::test(flavor = "multi_thread", worker_threads = 2)]
async fn trace_wait_without_start_errors() {
    let (tx, _rx) = mpsc::channel(64);
    let ctx = async {
        TestCtx::start(config(tx, REGISTER, vec![], |_| {})?.flags(Mode::Interp.flags()))
            .await
    }
    .await
    .expect("runtime init");
    let r = ctx.rt.trace_wait_idle().await;
    assert!(r.is_err(), "expected an error, got {r:?}");
    ctx.shutdown().await;
}

/// Once a trace cap trips, the runtime holds program cycles until `trace_stop`
/// or a fresh `trace_start`, so a past-cap infinite recursion cannot race ahead
/// and trip `ActivationBudget` before `trace_wait_idle` is read.
#[tokio::test(flavor = "multi_thread", worker_threads = 2)]
async fn trace_cap_holds_runtime_past_cap() {
    let prog = "{ let mut ep = -100; \
        ep <- select ep { n if n < 5 => n + 1, _ => never() }; \
        let mut in0 = 0; \
        in0 <- select ep { \
            3 => 0, \
            5 => { let rec f = |n, acc| select n { 0 => acc, _ => f(9, acc) }; f(3, 0) }, \
            _ => never() \
        }; \
        select in0 { 0 => 10, _ => -1 } }";
    let (tx, _rx) = mpsc::channel(64);
    let ctx = async {
        TestCtx::start(config(tx, REGISTER, vec![], |_| {})?.flags(Mode::Interp.flags()))
            .await
    }
    .await
    .expect("runtime init");
    ctx.rt.trace_start(512, 64).expect("trace_start");
    let _comp = ctx
        .rt
        .compile(ArcStr::from(format!("let result = {prog}")))
        .await
        .expect("compile");
    let seg = ctx.rt.trace_wait_idle().await.expect("trace_wait_idle");
    assert!(seg.capped_cycles, "expected cycle cap: {seg:?}");
    let at_cap = ctx.rt.control().cycles();
    tokio::time::sleep(Duration::from_millis(25)).await;
    assert!(!ctx.rt.budget_aborted(), "runtime ran past cap and hit budget");
    assert_eq!(
        ctx.rt.control().cycles(),
        at_cap,
        "runtime kept executing cycles past the trace cap"
    );
    ctx.shutdown().await;
}
