use crate::{
    Mode,
    oracle::{
        CheckOutcome, Divergence, Oracle, Pair, Recorded, Run, Settled, Verdict, judged,
        run_one,
    },
    outcome::{Containment, OracleTier, Outcome, Route, Strength, oracle_tier},
    regress::{Regression, fusecheck_mismatches, outcome_mismatches},
    subject::{CompileOutcome, check_traced_types, compile_with_stats},
    worker::{BoundedLogStderr, LOG_HEAD_CAP, LOG_MARKERS_CAP, LOG_TAIL_CAP, cap_death},
};
use arcstr::ArcStr;
use graphix_compiler::{
    env::Env,
    expr::ExprId,
    rt::{TraceEvent, TraceSegment},
    typ::Type,
};
use netidx_value::Value;
use std::time::Duration;

#[test]
fn mismatches_name_every_way_the_manifest_can_be_wrong() {
    let manifest = "3\tholds\n2\tlost\n1\tgained\n0\tgone\n";
    let live = [
        ("holds", Ok(3)),
        ("lost", Ok(1)),
        ("gained", Ok(2)),
        ("unrecorded", Ok(5)),
        ("wedged", Err("runtime init failed\ncompile timed out".to_string())),
    ]
    .map(|(n, c)| (n.to_string(), c));
    assert_eq!(
        fusecheck_mismatches(manifest, &live),
        [
            "LOST fusion: lost: 2 -> 1",
            "changed fusion: gained: 1 -> 2",
            "unrecorded: unrecorded (5) — bless to record",
            "unreadable: wedged: compile timed out",
            "stale manifest row: gone (0) — bless to drop",
        ]
    );
}

/// A program whose run a budget stops, at its birth or at the cycle
/// its first input arrives, has its count: the measurement runs no
/// cycle, so no abort can land before the count is read.
#[tokio::test(flavor = "multi_thread", worker_threads = 2)]
async fn a_budget_abort_leaves_the_count() {
    let at_birth = "{let rec f = |n: i64| -> i64 select n { i64:-1 => i64:0, \
                        _ => n + f(n + {let mut s = i64:0; s <- i64:0}) }; f(i64:0)}";
    let at_first_input = "{let x = array::iter([i64:0, i64:2, i64:0, i64:4]); \
                              let rec f = |n: i64| -> i64 select n {i64:0 => i64:0, \
                              _ => i64:4 - f(n - i64:1)}; f(x - i64:1)}";
    for (code, fused) in [(at_birth, 0), (at_first_input, 1)] {
        for _ in 0..8 {
            match compile_with_stats(code, Mode::Jit, Duration::from_secs(60)).await {
                CompileOutcome::Compiled(s) => assert_eq!(s.fused, fused, "{code}"),
                CompileOutcome::Rejected(e, _) | CompileOutcome::Failed(e) => {
                    panic!("{code}: {e}")
                }
            }
        }
    }
}

#[test]
fn outcome_mismatches_skip_regressed_pins() {
    let manifest = "trace\tholds\ncontained\tchanged\nunsure\tvouched\ntrace\tregressed\ntrace\tgone\n";
    let o = Outcome::RuntimeErr("stub".to_string());
    let regressed = Divergence {
        code: "regressed".to_string(),
        reference: o.clone(),
        tested: o,
        tier: OracleTier::Exact,
        pair: Pair::Engine,
    };
    let r = Regression {
        regressions: vec![("regressed".to_string(), regressed)],
        verdicts: [
            ("holds", Verdict::Ran),
            ("changed", Verdict::Ran),
            ("vouched", Verdict::Rejected),
            ("new", Verdict::Excluded),
        ]
        .map(|(n, verdict)| (n.to_string(), Recorded { verdict, why: None }))
        .into(),
    };
    assert_eq!(
        outcome_mismatches(manifest, &r),
        [
            "changed outcome: changed: contained -> trace",
            "unrecorded: new (excluded) — bless to record",
            "stale manifest row: gone (trace) — bless to drop",
        ]
    );
}

#[test]
fn type_violation_oracle_catches_ill_typed_trace() {
    let env = Env::default();
    let eid = ExprId::new();
    let other = ExprId::new();
    let int = Type::Primitive(netidx_value::Typ::I64.into());
    let segs = [TraceSegment {
        events: poolshark::global::GPooled::orphan(vec![
            TraceEvent::Updated {
                cycle: 1,
                id: other,
                value: Value::String(ArcStr::from("ignored")),
            },
            TraceEvent::Updated { cycle: 1, id: eid, value: Value::I64(42) },
        ]),
        end_cycle: 1,
        capped_events: false,
        capped_cycles: false,
    }];
    assert_eq!(check_traced_types(&segs, eid, &int, &env), None);

    let bad_segs = [TraceSegment {
        events: poolshark::global::GPooled::orphan(vec![TraceEvent::Updated {
            cycle: 3,
            id: eid,
            value: Value::String(ArcStr::from("oops")),
        }]),
        end_cycle: 3,
        capped_events: false,
        capped_cycles: false,
    }];
    let err = check_traced_types(&bad_segs, eid, &int, &env)
        .expect("string must fail i64 is_a");
    assert!(err.contains("epoch 0 offset 0"), "{err}");
    assert!(err.contains("i64"), "{err}");

    let tv = Outcome::TypeViolation(err);
    let tr = Outcome::single(Value::I64(42));
    assert!(!tr.agrees_at(&tv, Strength::Kind));
    assert!(tv.agrees_at(&tv, Strength::Exact));

    let mut oracle =
        Oracle::new("test", OracleTier::Excluded, Duration::from_secs(1), None);
    let (ra, rb) = Pair::Engine.runs().unwrap();
    oracle.runs.extend([(ra, tv.clone()), (rb, tv)]);
    let div = oracle.type_violation().expect("excluded tier still flags soundness");
    assert_eq!(div.pair, Pair::TypeSoundness);
}

#[tokio::test(flavor = "multi_thread", worker_threads = 2)]
async fn strength_kind_drops_runtime_disagreements_and_keeps_compile_verdicts() {
    let pair = Pair::Cold(Mode::Interp, Route::InLanguage);
    let (ra, rb) = pair.runs().unwrap();
    let tr = Outcome::single(Value::I64(1));
    let re = Outcome::RuntimeErr("err".to_string());
    for other in [
        Outcome::Timeout(Containment::ActivationBudget),
        Outcome::Timeout(Containment::StackBudget),
        Outcome::Timeout(Containment::Deadline),
        re.clone(),
    ] {
        for (a, b) in [(tr.clone(), other.clone()), (other.clone(), tr.clone())] {
            let mut oracle = Oracle::new(
                "rand::pick([1, 2])",
                OracleTier::Excluded,
                Duration::from_secs(2),
                None,
            );
            oracle.runs.extend([(ra, a.clone()), (rb, b.clone())]);
            let settled = oracle.settle(pair).await;
            assert!(
                matches!(settled, Settled::Drop),
                "Strength::Kind must drop {a:?} beside {b:?}, got {settled:?}"
            );
        }
    }
    // Timeout(runtime) beside RuntimeErr also drops at Strength::Kind.
    let mut oracle = Oracle::new(
        "rand::pick([1, 2])",
        OracleTier::Excluded,
        Duration::from_secs(2),
        None,
    );
    oracle.runs.extend([(ra, Outcome::Timeout(Containment::ActivationBudget)), (rb, re)]);
    assert!(matches!(oracle.settle(pair).await, Settled::Drop));

    // Engine node-walk ActivationBudget beside JIT Deadline agrees at
    // Strength::Kind without entering the 4x-activation rerun ladder.
    let (ea, eb) = Pair::Engine.runs().unwrap();
    let mut oracle = Oracle::new(
        "rand::pick([1, 2])",
        OracleTier::Excluded,
        Duration::from_secs(2),
        None,
    );
    oracle.runs.extend([
        (ea, Outcome::Timeout(Containment::ActivationBudget)),
        (eb, Outcome::Timeout(Containment::Deadline)),
    ]);
    assert!(matches!(oracle.settle(Pair::Engine).await, Settled::Agree));

    // Compile verdicts and construction timeouts are NOT dropped at
    // Strength::Kind; only runtime outcomes drop beside each other.
    let ce_a = Outcome::CompileErr("a".to_string());
    let ce_b = Outcome::CompileErr("b".to_string());
    let tc = Outcome::Timeout(Containment::Compile);
    assert!(!oracle.runtime_contained(Pair::Engine, &ce_a, &tr));
    assert!(!oracle.runtime_contained(Pair::Engine, &tr, &ce_a));
    assert!(!oracle.runtime_contained(Pair::Engine, &ce_a, &ce_b));
    assert!(!oracle.runtime_contained(Pair::Engine, &tc, &tr));
    assert!(!oracle.runtime_contained(Pair::Engine, &tr, &tc));

    // Real Excluded program where `Interp` runs to a trace and `Jit`
    // refuses at compile (`#[native]`): still diverges at Strength::Kind.
    let native_excluded = "#[native] rand::pick([1, 2])";
    assert_eq!(oracle_tier(native_excluded), OracleTier::Excluded);
    let interp_o = run_one(native_excluded, ea, Duration::from_secs(10)).await;
    let jit_o = run_one(native_excluded, eb, Duration::from_secs(10)).await;
    assert!(matches!(interp_o, Outcome::Trace(_)), "{interp_o:?}");
    assert!(matches!(jit_o, Outcome::CompileErr(_)), "{jit_o:?}");
    let mut oracle =
        Oracle::new(native_excluded, OracleTier::Excluded, Duration::from_secs(10), None);
    oracle.runs.extend([(ea, interp_o), (eb, jit_o)]);
    assert!(matches!(
        oracle.settle(Pair::Engine).await,
        Settled::Diverge(Pair::Engine, ..)
    ));

    // Probe: random runaway vs trace never records a divergence.
    let runaway = "\
let rec spin = |n: i64| -> i64 1 + spin(n + 1);
let r = rand::pick([true, false]);
select r { true => spin(0), false => 1 }";
    assert_eq!(oracle_tier(runaway), OracleTier::Excluded);
    for _ in 0..4 {
        match judged(runaway, Duration::from_secs(10), Some(100)).await {
            CheckOutcome::Agree(_) => (),
            other => panic!("Excluded runaway/trace must never diverge: {other:?}"),
        }
    }
}

#[tokio::test(flavor = "multi_thread", worker_threads = 2)]
async fn jit_par_fallback_compares_against_serial_jit_when_node_walk_contained() {
    assert_eq!(Pair::JitPar.labels(), ("jit".into(), "jit/par".into()));
    let (ra, rb) = Pair::JitPar.runs().unwrap();
    let interp = Run::plain(Mode::Interp, Route::InLanguage);

    // Fallback trigger check.
    let mut oracle = Oracle::new("1", OracleTier::Exact, Duration::from_secs(5), None);
    oracle.runs.extend([
        (interp, Outcome::Timeout(Containment::ActivationBudget)),
        (ra, Outcome::single(Value::I64(1))),
        (rb, Outcome::single(Value::I64(1))),
    ]);
    assert!(oracle.needs_jit_par_fallback(Pair::Par(Mode::JitPar), true, true));
    assert!(oracle.needs_jit_par_fallback(Pair::Par(Mode::JitPar), true, false));
    assert!(oracle.needs_jit_par_fallback(Pair::Par(Mode::JitPar), false, true));
    assert!(!oracle.needs_jit_par_fallback(Pair::Par(Mode::JitPar), false, false));
    assert!(!oracle.needs_jit_par_fallback(Pair::Par(Mode::Par), true, true));
    assert!(matches!(oracle.settle(Pair::JitPar).await, Settled::Agree));

    // When serial node-walk ran cleanly, no fallback is needed.
    let mut clean = Oracle::new("1", OracleTier::Exact, Duration::from_secs(5), None);
    clean.runs.push((interp, Outcome::single(Value::I64(1))));
    assert!(!clean.needs_jit_par_fallback(Pair::Par(Mode::JitPar), false, true));

    // Forked JIT disagreement against serial JIT diverges as Pair::JitPar.
    let mut diverge = Oracle::new("1", OracleTier::Exact, Duration::from_secs(5), None);
    diverge.runs.extend([
        (interp, Outcome::Timeout(Containment::ActivationBudget)),
        (ra, Outcome::single(Value::I64(1))),
        (rb, Outcome::single(Value::I64(2))),
    ]);
    let settled = diverge.settle(Pair::JitPar).await;
    match settled {
        Settled::Diverge(pair, reference, tested) => {
            assert_eq!(pair, Pair::JitPar);
            let d = Divergence {
                code: "1".to_string(),
                reference,
                tested,
                tier: OracleTier::Exact,
                pair,
            };
            assert!(d.bisect().contains("serial fused/JIT"), "{}", d.bisect());
        }
        other => panic!("expected Pair::JitPar divergence, got {other:?}"),
    }

    // Par StackBudget containment still holds on Pair::JitPar.
    for (a, b) in [
        (Outcome::single(Value::I64(1)), Outcome::Timeout(Containment::StackBudget)),
        (Outcome::Timeout(Containment::StackBudget), Outcome::single(Value::I64(1))),
    ] {
        let mut sb = Oracle::new("1", OracleTier::Exact, Duration::from_secs(5), None);
        sb.runs.extend([(ra, a), (rb, b)]);
        assert!(matches!(sb.settle(Pair::JitPar).await, Settled::Drop));
    }
}

#[test]
fn outcome_mismatches_flags_confident_verdict_going_unsure() {
    let manifest = "\
trace\tp_trace
contained\tActivationBudget/ActivationBudget\tp_contained
reject\ttype error\tp_reject
excluded\tp_excluded
unsure\tp_wild_trace
unsure\tp_wild_unsure
";
    let unsure = Recorded { verdict: Verdict::Unsure, why: None };
    let r = Regression {
        regressions: Vec::new(),
        verdicts: vec![
            ("p_trace".to_string(), unsure.clone()),
            ("p_contained".to_string(), unsure.clone()),
            ("p_reject".to_string(), unsure.clone()),
            ("p_excluded".to_string(), unsure.clone()),
            ("p_wild_trace".to_string(), Recorded { verdict: Verdict::Ran, why: None }),
            ("p_wild_unsure".to_string(), unsure),
        ],
    };
    assert_eq!(
        outcome_mismatches(manifest, &r),
        [
            "changed outcome: p_trace: trace -> unsure",
            "changed outcome: p_contained: contained\tActivationBudget/ActivationBudget -> unsure",
            "changed outcome: p_reject: reject\ttype error -> unsure",
            "changed outcome: p_excluded: excluded -> unsure",
        ]
    );
}

#[test]
fn bounded_log_stderr_caps_noise_and_keeps_markers_head_and_tail() {
    let mut acc = BoundedLogStderr::default();
    acc.push_bytes(b"RUN interp in-lang\n");
    acc.push_bytes(b"first diagnostic line\n");
    let noise = "ERROR graphix::failure repeated noisy failure message\n";
    for _ in 0..10_000 {
        acc.push_bytes(noise.as_bytes());
    }
    acc.push_bytes(b"DONE interp in-lang\nRUN jit in-lang\n");
    // Single giant line with no newlines must stay bounded too.
    acc.push_bytes(&vec![b'x'; 50_000]);
    acc.push_bytes(b"\nmemory allocation of 80 bytes failed\n");
    acc.push_bytes(b"DONE jit in-lang\n");
    let out = acc.finish();
    assert!(
        out.len() <= LOG_MARKERS_CAP + LOG_HEAD_CAP + LOG_TAIL_CAP,
        "unexpected size {}",
        out.len()
    );
    let markers: Vec<&str> =
        out.lines().filter(|l| l.starts_with("RUN ") || l.starts_with("DONE ")).collect();
    assert_eq!(
        markers,
        [
            "RUN interp in-lang",
            "DONE interp in-lang",
            "RUN jit in-lang",
            "DONE jit in-lang",
        ]
    );
    assert!(out.contains("first diagnostic line"));
    assert!(out.contains("memory allocation of 80 bytes failed"));
    assert_eq!(cap_death(&out, 1 << 30), Some(false));
}
