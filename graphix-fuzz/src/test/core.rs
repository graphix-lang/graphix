use crate::{
    Mode, corpus, generate, mutate,
    oracle::{
        CheckOutcome, Divergence, Oracle, Pair, Recorded, Run, Settled, Verdict, check,
        comparisons, judged, run_one,
    },
    orders::{Judge, SourceKind, WorkOrder, bucket, finding_key, minimize},
    outcome::{
        Containment, OracleTier, Outcome, Route, Strength, normalize_diag, oracle_tier,
        render,
    },
    par_enabled,
    regress::{Corpus, Regression, crash_key, outcome_mismatches},
    repl_fuzz, schedule,
    subject::{
        RunOpts, Session, SessionImage, check_only, is_os_start_error, run_program,
        run_program_with_stats, run_subject,
    },
    tm::{TM_CAP, TmVerdict, tm_flips, typemorph_subject},
    trace,
    worker::{
        BreakageWindow, cap_death, crash_words, default_parallelism, failed_requests,
    },
};
use graphix_compiler::FusionStats;
use netidx_value::Value;
use std::time::Duration;

#[test]
fn construction_timeouts_only_agree_with_construction() {
    use Containment::{ActivationBudget, Compile, Deadline, StackBudget};
    let kinds = [Compile, Deadline, StackBudget, ActivationBudget];
    let agrees = [
        [true, false, false, false],
        [false, true, true, true],
        [false, true, true, true],
        [false, true, true, true],
    ];
    for (i, a) in kinds.iter().copied().enumerate() {
        for (j, b) in kinds.iter().copied().enumerate() {
            let (left, right) = (Outcome::Timeout(a), Outcome::Timeout(b));
            for strength in [Strength::Exact, Strength::Final, Strength::Kind] {
                assert_eq!(
                    left.agrees_at(&right, strength),
                    agrees[i][j],
                    "{a:?} beside {b:?} at {strength:?}"
                );
            }
            assert_eq!(
                Verdict::of(&left, &right),
                if agrees[i][j] { Verdict::Contained } else { Verdict::Unsure }
            );
        }
    }
}

#[tokio::test]
async fn mixed_construction_timeouts_retry_the_construction_side() {
    for runtime in
        [Containment::Deadline, Containment::StackBudget, Containment::ActivationBudget]
    {
        for compile_left in [false, true] {
            let pair = Pair::Engine;
            let (ra, rb) = pair.runs().unwrap();
            let mut oracle =
                Oracle::new("1", OracleTier::Exact, Duration::from_secs(2), None);
            let (compile, running) =
                (Outcome::Timeout(Containment::Compile), Outcome::Timeout(runtime));
            let (a, b) =
                if compile_left { (compile, running) } else { (running, compile) };
            oracle.runs.extend([(ra, a), (rb, b)]);
            let settled = oracle.settle(pair).await;
            if runtime == Containment::Deadline {
                assert!(
                    matches!(settled, Settled::Agree),
                    "compile_left={compile_left}: Deadline beside Compile should settle Agree"
                );
            } else {
                assert!(!matches!(settled, Settled::Agree));
                if !compile_left {
                    assert!(
                        matches!(settled, Settled::Drop),
                        "a recovered JIT beside a node-walk budget is still containment"
                    );
                }
            }
            assert!(oracle.confirmed);
            assert!(
                matches!(
                    oracle.get(if compile_left { ra } else { rb }),
                    Outcome::Trace(_)
                ),
                "the construction side must be remade"
            );
            assert_eq!(oracle.verdict(), Verdict::Unsure);
        }
    }
}

/// A tested run that met the deadline before its own budget, as a
/// loaded box makes one, is run again with the room the node-walk
/// takes to finish: both finish and agree.
#[tokio::test(flavor = "multi_thread")]
async fn a_deadline_beside_a_node_walk_budget_gets_the_same_room() {
    let code = "array::init(300, |i| i + count(i))";
    let budget = 100;
    let opts = RunOpts { activations: Some(budget), ..RunOpts::default() };
    let hang_guard = Duration::from_secs(300);
    let (mode, route, image) = (Mode::Interp, Route::InLanguage, SessionImage::None);
    let tight = run_subject(code, mode, route, image, hang_guard, opts).await.outcome;
    assert!(
        matches!(tight, Outcome::Timeout(Containment::ActivationBudget)),
        "{tight:?}"
    );
    let pair = Pair::Engine;
    let (ra, rb) = pair.runs().unwrap();
    let mut oracle =
        Oracle::new(code, OracleTier::Exact, Duration::from_secs(40), Some(budget));
    oracle.runs.extend([(ra, tight), (rb, Outcome::Timeout(Containment::Deadline))]);
    let settled = oracle.settle(pair).await;
    assert!(matches!(settled, Settled::Agree), "the engines agree given the room");
    assert_eq!(oracle.verdict(), Verdict::Unsure);
}

/// Where a program's values may ride the order its replies land in, a
/// tested run that does not repeat its answer says nothing, and the
/// comparison is dropped. A pure program's is a finding either way.
#[tokio::test(flavor = "multi_thread")]
async fn a_tested_run_that_does_not_repeat_is_dropped_where_replies_race() {
    let pair = Pair::Engine;
    let (ra, rb) = pair.runs().unwrap();
    let budget = Duration::from_secs(60);
    let other = Outcome::single(Value::I64(8));
    for (code, tier) in [
        ("{ let r: i64 = json::read(json::write_str(7)$)$; r }", OracleTier::FinalValues),
        ("7", OracleTier::Exact),
    ] {
        assert_eq!(oracle_tier(code), tier);
        let first = run_one(code, ra, budget).await;
        assert!(matches!(first, Outcome::Trace(_)), "{first:?}");
        let mut oracle = Oracle::new(code, tier, budget, None);
        oracle.runs.extend([(ra, first), (rb, other.clone())]);
        let settled = oracle.settle(pair).await;
        match tier {
            OracleTier::Exact => {
                assert!(matches!(settled, Settled::Diverge(Pair::Engine, ..)), "{code}")
            }
            _ => assert!(matches!(settled, Settled::Drop), "{code}"),
        }
    }
}

#[test]
fn render_prints_composites_in_graphix_syntax() {
    let pair = graphix_compiler::rep::tuple([Value::I64(1), Value::I64(2)].into_iter());
    assert_eq!(render(&Outcome::single(pair)), "Trace([0:(1, 2)])");
}

/// With forking on, a subject's sessions include a warm start under
/// the forked JIT (restoring the serial JIT's image), which its Par
/// pair ties to the serial runs.
#[test]
fn sessions_include_the_forked_jit() {
    if !par_enabled() {
        return;
    }
    let pairs = comparisons("1", true);
    for p in [
        Pair::Cold(Mode::Jit, Route::InLanguage),
        Pair::Warm(Mode::Jit, Route::InLanguage),
        Pair::Warm(Mode::JitPar, Route::InLanguage),
        Pair::Par(Mode::JitPar),
    ] {
        assert!(pairs.contains(&p), "{p:?} missing from {pairs:?}");
    }
    assert!(
        !pairs.contains(&Pair::Cold(Mode::JitPar, Route::InLanguage)),
        "JitPar shares Jit's cold image: {pairs:?}"
    );
}

#[test]
fn normalize_diag_strips_fresh_counters() {
    let n = normalize_diag;
    assert_eq!(
        n("`let [h, ..] = #seqv4611686018427390_1` in #seqpc12"),
        "`let [h, ..] = #seqvN_1` in #seqpcN"
    );
    assert_eq!(n("'_6070 <abstract#12> #do123 #fn45"), "'_N <abstract#N> #doN #fnN");
    assert_eq!(n("`#do3.5~9fa2::#sel7.1.2~9fa2` x"), "`#doN::#selN` x");
    assert_eq!(n("myseqv12 seq x2 'a1 s3"), "myseqv12 seq x2 'a1 s3");
}

#[test]
fn default_parallelism_bounds_by_memory() {
    // 16-thread, 16 GB box: memory caps well below 16*8 = 128
    assert_eq!(default_parallelism(16, Some(16 << 30)), 28);
    // 4-thread, 64 GB box: CPU 8x caps below memory
    assert_eq!(default_parallelism(4, Some(64 << 30)), 32);
    // tiny memory still floors at 2
    assert_eq!(default_parallelism(8, Some(512 << 20)), 2);
}

#[test]
fn breakage_window_trips_only_on_sustained_majority() {
    let mut w = BreakageWindow::new();
    for _ in 0..10_000 {
        assert!(!w.note(false));
    }
    // a sub-majority burst of real findings does not trip
    for _ in 0..BreakageWindow::LEN / 2 {
        assert!(!w.note(true));
    }
    for _ in 0..BreakageWindow::LEN {
        assert!(!w.note(false));
    }
    // every subject a finding: trips within one window
    assert!((0..BreakageWindow::LEN).any(|_| w.note(true)));
    // never trips before the window fills
    let mut w = BreakageWindow::new();
    for _ in 0..BreakageWindow::LEN - 1 {
        assert!(!w.note(true));
    }
    assert!(w.note(true));
}

#[test]
fn addr_getters_are_excluded_tier() {
    // OS-assigned ephemeral ports leak into values through the addr
    // getters
    for getter in ["server_addr", "local_addr", "peer_addr"] {
        let prog = format!("{{let a = sys::tcp::{getter}(s)?; a}}");
        assert_eq!(oracle_tier(&prog), OracleTier::Excluded);
    }
    assert_eq!(
        oracle_tier("sys::tcp::connect(\"127.0.0.1:5000\")"),
        OracleTier::FinalValues
    );
}

#[test]
fn a_program_reading_handle_order_is_excluded_tier() {
    // handles order by identity, a run's: a sort of them, or a fold,
    // search or print of a map they key, differs between two runs of
    // one program
    let hm = "let hm = map::map_kv(m, |k, v| (sys::io::stdout(null), v))";
    for prog in [
            "array::map(array::sort(array::map(m, |v| (sys::io::stdout(null), v))), |(h, v)| v)"
                .to_string(),
            format!("{{ {hm}; map::fold_kv(hm, [], |acc, k, v| array::push(acc, v)) }}"),
            format!("{{ {hm}; Collection::fold(hm, [], |acc, v| array::push(acc, v)) }}"),
            format!("{{ use Collection::*; {hm}; fold(hm, [], |acc, v| array::push(acc, v)) }}"),
            format!("{{ {hm}; Collection::find(hm, |v| v > 2) }}"),
            format!("{{ {hm}; println(hm) }}"),
            format!("{{ {hm}; dbg(hm) }}"),
            "{ let t = sys::tcp::connect(a)?; let u = sys::tcp::connect(b)?; array::dedup([t, u]) }"
                .into(),
            "{ use sys::io; let a = io::stdout(null); array::sort([a, io::stderr(null)]) }".into(),
        ] {
            assert_eq!(oracle_tier(&prog), OracleTier::Excluded, "{prog}");
        }
    // the trace names a handle-keyed map's entries in an order no run
    // decides; a reader named in a string, or a sort with no handle,
    // reads no handle's order
    for prog in [
        format!("{{ {hm}; hm }}"),
        "{ let out = sys::io::stdout(null); Write::write_exact(out, \"sort, print\") }"
            .into(),
        "array::sort(array::map(sys::fs::readdir(p)$, |e| e.path))".into(),
    ] {
        assert_eq!(oracle_tier(&prog), OracleTier::FinalValues, "{prog}");
    }
}

#[test]
fn child_processes_are_excluded_tier() {
    // a child's lifetime is program data: `wait` and its stdout land
    // in whichever epoch the wall clock reaches
    assert_eq!(
        oracle_tier(
            "{let c = sys::process::spawn(o)?; let w = sys::process::wait(c.proc)?; w.code}"
        ),
        OracleTier::Excluded
    );
    assert_eq!(
        oracle_tier("// spawn in a comment\nsys::fs::metadata(p)"),
        OracleTier::FinalValues
    );
}

#[test]
fn throttle_is_excluded_tier() {
    // `throttle` reads the wall clock and must exclude on its own,
    // with no sys:: in the program
    assert_eq!(
        oracle_tier("count(throttle(#rate: duration:0.001s, x))"),
        OracleTier::Excluded
    );
    // the other fire-count-sensitive builtins stay Exact
    assert_eq!(oracle_tier("count(x)"), OracleTier::Exact);
    assert_eq!(oracle_tier("array::iter([1, 2, 100]) > 3"), OracleTier::Exact);
}

#[test]
fn a_self_clocked_sequence_beside_an_async_value_is_excluded() {
    // `iter` emits one element per cycle; the cycle an async
    // handle lands in decides which element a group's predicate
    // answers over: `[]` or `[Stderr]` by load
    assert_eq!(
        oracle_tier(
            "array::group(sys::io::stderr(null), |n, _| array::iter([1, 2, 100]) > 3)"
        ),
        OracleTier::Excluded
    );
    assert_eq!(
        oracle_tier("sys::io::stderr(null) ~ array::iter([1, 2, 3])"),
        OracleTier::Excluded
    );
    assert_eq!(oracle_tier("array::len(sys::fs::readdir(p))"), OracleTier::FinalValues);
    // a comment naming the builtin must not un-gate the program
    assert_eq!(oracle_tier("// a header naming throttle\ncount(x)"), OracleTier::Exact);
}

/// Every queue twin holds, and settles inside its trace budget: inverted, its
/// check fails where `check` sees it.
#[tokio::test(flavor = "multi_thread")]
async fn queue_twins_hold_and_settle() {
    let t = Duration::from_secs(120);
    let mut rng = mutate::Rng::new(31);
    for _ in 0..8 {
        let prog = generate::twin::gen_queue_twin(&mut rng);
        let d = check(&prog, t).await;
        assert!(d.is_none(), "{prog}: {d:?}");
        let broken = prog.replace("seen.1 != prev.1 + 1", "seen.1 == prev.1 + 1");
        let d = check(&broken, t).await;
        assert!(matches!(&d, Some(d) if d.pair == Pair::Twin), "{broken}: {d:?}");
    }
}

/// An on twin holds, and settles on the tag where the hand-written
/// form is made wrong the way a bug in the lowering would make the
/// block wrong: a read left live, a constant the event does not fire,
/// a constant argument left bare beside one that fires, a constant
/// fired where it is written.
#[tokio::test(flavor = "multi_thread")]
async fn on_twins_hold_and_settle() {
    use generate::on_twin::{Fault, gen_on_twin, gen_on_twin_faulty};
    const N: usize = 32;
    let t = Duration::from_secs(120);
    let mut rng = mutate::Rng::new(47);
    for _ in 0..N {
        let prog = gen_on_twin(&mut rng);
        let d = check(&prog, t).await;
        assert!(d.is_none(), "{prog}: {d:?}");
    }
    for (fault, least) in [
        (Fault::LiveOuter, 16),
        (Fault::NoRoot, 18),
        (Fault::BareArg, 10),
        (Fault::InPlace, 6),
    ] {
        let mut rng = mutate::Rng::new(47);
        let mut seen = 0;
        for _ in 0..N {
            let prog = gen_on_twin_faulty(&mut rng, fault);
            let d = check(&prog, t).await;
            seen += matches!(&d, Some(d) if d.pair == Pair::Twin) as usize;
        }
        assert!(seen >= least, "{fault:?} seen in only {seen} of {N} twins");
    }
}

/// An await twin holds, and settles on the tag where the model is
/// made wrong the way a bug in the machine would make the seq wrong:
/// a fire from before the run taken, one fire taken by two awaits.
#[tokio::test(flavor = "multi_thread")]
async fn await_twins_hold_and_settle() {
    use generate::await_twin::{Fault, gen_await_twin, gen_await_twin_faulty};
    const N: usize = 24;
    let t = Duration::from_secs(120);
    let mut rng = mutate::Rng::new(53);
    for _ in 0..N {
        let prog = gen_await_twin(&mut rng);
        let d = check(&prog, t).await;
        assert!(d.is_none(), "{prog}: {d:?}");
    }
    for (fault, least) in [(Fault::Leftover, 6), (Fault::Shared, 6)] {
        let mut rng = mutate::Rng::new(53);
        let mut seen = 0;
        for _ in 0..N {
            let prog = gen_await_twin_faulty(&mut rng, fault);
            let d = check(&prog, t).await;
            seen += matches!(&d, Some(d) if d.pair == Pair::Twin) as usize;
        }
        assert!(seen >= least, "{fault:?} seen in only {seen} of {N} twins");
    }
}

#[tokio::test(flavor = "multi_thread")]
async fn must_reject_families_are_refused_where_their_rules_say() {
    let per = Duration::from_secs(60);
    for (prog, family) in [
        (
            "{ let f = |x| x; let a = array::map([1], f); let b = array::map([\"s\"], f); (a, b) }",
            "mono-reuse#",
        ),
        ("{ let v: [`A, `B] = `A; select v { `A => 1, `B => 2 } }", "variant-widen#"),
        ("{ let a = 1; let b = a + 2; b }", "widen-consumer#"),
        ("{ let s = {x: 1}; s.x }", "widen-consumer#"),
        ("{ let f = |x: i64| -> i64 x; f(3) }", "widen-consumer#"),
        ("{ let v = 1; let w = v + 1; w }", "retype#"),
        // a call's return is no cell its uses decide
        ("{ let f = |x: i64| -> i64 x; let v = f(1); let w = v + 1; w }", "retype#"),
        // nor is an operator's, a negation's or a `$`'s over concrete operands
        ("{ let v = 2 + 1; v + 1 }", "retype#"),
        ("{ let v = -(2 + 1); v + 1 }", "retype#"),
        ("{ let v = cast<i64>(2.5)$; v + 1 }", "retype#"),
        // a callee whose declared return every argument decides
        ("{ let v = str::len(\"a\"); let w = v + 1; w }", "retype#"),
        // the hop: the widened `a` reaches `+` through `w`'s let
        ("{ let a = 1; let w = a; let z = w + 2; z }", "widen-hop#"),
        ("{ let f = 'a: Number + Singleton |x: 'a| -> 'a x + x; f(1) }", "rigid-var#"),
        // a body asks no more of a declared variable than its bound says
        ("{ let f = 'a: Any |x: 'a| -> i64 1; f(1) }", "rigid-var#"),
        (
            "{ let g = 'a: Number + Singleton |x: 'a, y: 'a| -> 'a x + y; g(1, 2) }",
            "shared-var#",
        ),
        // a bounded variable one parameter holds is within its bound too
        ("{ let g = 'a: Number |x: 'a| -> 'a x; g(1) }", "shared-var#"),
        // an alias's value uses share the wrapped binding's cells
        (
            "{ let f = |x| x; let g = f; let a = array::map([1], f); \
                 let c = array::map([\"s\"], g); let b = array::map([\"s\"], f); (a, b, c) }",
            "mono-reuse#",
        ),
        // a labeled default reads the binding outside its lambda, even
        // where a parameter shadows it in the body: a use, refused first
        (
            "{ let f = |x| x; let a = f(1); \
                 let g = |#f: string = f(\"s\"), y: i64| -> i64 y; \
                 let b = f(2.5); (a, g(2), b) }",
            "mono-reuse#",
        ),
        // a declared variable the narrowed copy no longer holds goes with it
        ("{ let f = 'x: NoError |a: 'x| -> i64 { 2; -100 }; f(f(true)) }", "mono-reuse#"),
        ("{ let f = |#a: i64, x: i64| -> i64 a + x; f(#a: 1, 3) }", "label-unknown#"),
        ("{ let f = |#a: i64, x: i64| -> i64 a + x; f(#a: 1, 3) }", "label-missing#"),
        ("{ let qf = queuefn(#clock: 0, |x: i64| -> i64 x); qf(7) }", "function-bound#"),
        ("{ let f = |#a: i64 = 1, x: i64| -> i64 a + x; f(2) }", "label-default#"),
        (
            "{ let f = |#a: i64 = 1, x: i64| -> i64 a + x; \
                 let g = f; let p = g(2); let q = f(3); p + q }",
            "label-default#",
        ),
        // the retyped `m` reaches the writer of `src` through `src`'s let
        (
            "{ let m = 1; let mut src = [m]; src <- [2]; let w = m + 1; (src, w) }",
            "retype#",
        ),
        // retyping `y` makes the reference union collide on runtime form at `==`
        ("{ let x = 1; let y = 2; [&x, y < 5] == [&x, &y] }", "retype#"),
        ("{ let mut x = 1; let r = &mut x; let y = 2; *r <- 5; x + y }", "ref-write#"),
        // a use before the write that needs `r` writable refuses first
        (
            "{ let mut x = 1; let f = |p: &mut i64| -> i64 *p; let r = &mut x; \
                 let y = f(r); *r <- 5; x + y }",
            "ref-write#",
        ),
        ("{ let mut x = 1; let r = &mut x; let y = 2; *r <- 5; x + y }", "ref-widen#"),
        (
            "{ let s: [string, null] = \"a\"; select s { null as _ => 0, string as v => 1 } }",
            "same-form#",
        ),
        (
            "{ let v = m0::mkb(1); m0::unb(v) }\n// file-v1: m0.gx\n\
                 type B<'a> = Abstract<'a>;\nlet mkb = |x| B(x);\nlet unb = |b: B<'a>| b.0\n",
            "abstract-param#",
        ),
        // an operator argument is no open cell
        (
            "{ let x = i64:2; let v = m0::mkb(x + i64:1); m0::unb(v) }\n// file-v1: m0.gx\n\
                 type B<'a> = Abstract<'a>;\nlet mkb = |x| B(x);\nlet unb = |b: B<'a>| b.0\n",
            "abstract-param#",
        ),
        // an open `?` cell tied by arithmetic (`same_by_bounds`) to another
        // open `?` cell refuses at the peer's consumer or its own let
        (
            "{ let x = (i64:1 +? i64:1)?; let y = (i64:1 /? i64:1)?; \
                 let f = || y % x; let v = m0::mkb(x); let z = y %? i64:2; (m0::unb(v), z) }\n\
                 // file-v1: m0.gx\n\
                 type B<'a> = Abstract<'a>;\nlet mkb = |x| B(x);\nlet unb = |b: B<'a>| b.0\n",
            "abstract-param#",
        ),
        (
            "{ let y = (i64:1 /? i64:1)?; let x = ((i64:1 /? i64:1)? +? i64:1)?; \
                 let f = || y % x; let v = m0::mkb(x); m0::unb(v) }\n\
                 // file-v1: m0.gx\n\
                 type B<'a> = Abstract<'a>;\nlet mkb = |x| B(x);\nlet unb = |b: B<'a>| b.0\n",
            "abstract-param#",
        ),
    ] {
        let rep = typemorph_subject(prog, per, TM_CAP).await.unwrap();
        assert!(rep.base == TmVerdict::Accept, "{prog}");
        assert!(
            rep.rejects.iter().any(|p| p.id.starts_with(family) && p.verdict.is_none()),
            "{prog}: {:?}",
            rep.rejects
        );
    }
    // family 2 asks more of a variable bounded `Any`, or written bare, than
    // that says, in the third of its sites: refused, naming the bound to
    // write
    for header in ["'a: Any ", ""] {
        let prog = format!(
            "{{ let f = {header}|x: 'a| -> i64 1; let g = {header}|x: 'a| -> i64 2; \
                 let h = {header}|x: 'a| -> i64 3; (f(1), g(1), h(1)) }}"
        );
        let rep = typemorph_subject(&prog, per, TM_CAP).await.unwrap();
        let rigid: Vec<_> =
            rep.rejects.iter().filter(|p| p.id.starts_with("rigid-var#")).collect();
        assert!(
            rigid.len() == 3 && rigid.iter().all(|p| p.verdict.is_none()),
            "{prog}: {:?}",
            rep.rejects
        );
    }
    // family 1 leaves a declared variable beside an unannotated parameter
    // or return, whose escape a written binding refuses first, and one
    // the first parameter shares, which its narrowed copy no longer is
    for declared in [
        "{ let f = 'a: Number |a: 'a, b| -> bool a == b; [f(3, 4), f(2.5, 1.5)] }",
        "{ let f = 'a: Number + Singleton |a: 'a, b: 'a| a + b; [f(3, 4), f(2.5, 1.5)] }",
        "{ let f = 'a: Number + Singleton |a: 'a, b: 'a| -> 'a a - b; \
             [f(3, 4), f(2.5, 1.5)] }",
    ] {
        let rep = typemorph_subject(declared, per, TM_CAP).await.unwrap();
        assert!(
            !rep.rejects.iter().any(|p| p.id.starts_with("mono-reuse#")),
            "{:?}",
            rep.rejects
        );
    }
    // a use of a wider type may be the one the others fit
    let rep = typemorph_subject(
        "{ let f = 'a: [null, Number] + OneNumber |x: 'a| -> 'a x; \
             let a: [i64, null] = 3; let b = null; (f(a), f(b), f(2)) }",
        per,
        TM_CAP,
    )
    .await
    .unwrap();
    assert!(
        !rep.rejects.iter().any(|p| p.id.starts_with("mono-reuse#")),
        "{:?}",
        rep.rejects
    );
    // a value use's first parameter is its first positional, not a label
    let labeled = "{ let f = |#s = \"a\", x| \"[s]:[x]\"; \
                       (array::map([1, 100], f), f(#s: \"top\", 1)) }";
    let rep = typemorph_subject(labeled, per, TM_CAP).await.unwrap();
    assert!(
        !rep.rejects.iter().any(|p| p.id.starts_with("mono-reuse#")),
        "{:?}",
        rep.rejects
    );
    // a lambda captured (directly or through a binding built from it) by an
    // explicitly generic `let` hits the generic-capture rule at that binding,
    // which mono-reuse accepts as a valid refusal
    for captured in [
        "{ let f = |a| { let g = |x| (x, a); 0 }; \
           let k: fn(x: 'a) -> 'a = |x| { let tm_f = once; f }; \
           (f(1.0), f(true), k(-1), k(\"t\")) }",
        "{ let f = |a| 0; let g = |y| f; \
           let k = |x: 'a| { let _ = g; x }; \
           (f(1.0), f(true), k(1)) }",
    ] {
        let rep = typemorph_subject(captured, per, TM_CAP).await.unwrap();
        assert!(
            rep.rejects
                .iter()
                .any(|p| p.id.starts_with("mono-reuse#") && p.verdict.is_none()),
            "{captured}: {:?}",
            rep.rejects
        );
        assert!(
            rep.rejects.iter().all(|p| p.verdict.is_none()),
            "{captured}: {:?}",
            rep.rejects
        );
    }
    // a writer's refusal meets what a let's uses decided, and a widening
    // what a connect decides: both are right sites
    for (prog, family) in [
        (
            "{ let m = map::filter_map_kv({1 => 2}, |k, v| select v > 0 { true => `Keep((k, v)), false => null }); let v = m{1}$; v + 1 }",
            "retype#",
        ),
        (
            "{ let v = u8:1; let w = select 0 { 0 => v, _ => error(`E) }; \
                 let z = select w { error as _ => u8:0, u8 as n => n }; v - u8:2 + z }",
            "retype#",
        ),
        (
            "{ let s = never(); let mut n = 0; n <- s ~ s; let mut last = 0; last <- s; \
                 n * 1000 + last }",
            "widen-hop#",
        ),
        // the widened `v` reaches a select through an abstract's
        // parameter, which the arms' literal cannot decide to hold it
        (
            "{ type W<'a> = Abstract<'a>; let v = 3; \
                 let s = select W(v).0 { 0 => 1, _ => 2 }; v + s }",
            "widen-hop#",
        ),
    ] {
        let rep = typemorph_subject(prog, per, TM_CAP).await.unwrap();
        let up: Vec<_> =
            rep.rejects.iter().filter(|p| p.id.starts_with(family)).collect();
        assert!(
            !up.is_empty() && up.iter().all(|p| p.verdict.is_none()),
            "{prog}: {up:?}"
        );
    }
    // family 8 refuses a literal and a function with a defaulted label
    let qf = "{ let qf = queuefn(#clock: 0, |x: i64| -> i64 x); qf(7) }";
    let rep = typemorph_subject(qf, per, TM_CAP).await.unwrap();
    let fb: Vec<_> =
        rep.rejects.iter().filter(|p| p.id.starts_with("function-bound#")).collect();
    assert!(fb.len() >= 2 && fb.iter().all(|p| p.verdict.is_none()), "{fb:?}");
    // a call through a binding no let generalizes shares its cells: a site
    let calls = "{ let f = |x| x + x; let a = f(1); let b = f(1.5); (a, b) }";
    let rep = typemorph_subject(calls, per, TM_CAP).await.unwrap();
    assert!(
        rep.rejects
            .iter()
            .any(|p| p.id.starts_with("mono-reuse#") && p.verdict.is_none()),
        "{:?}",
        rep.rejects
    );
    // a let over ⊥ takes its first writer's type: no retype site
    let bottom = "{ let v = { catch(e) 7; (error(true))? }; let w = v + 1; w }";
    let rep = typemorph_subject(bottom, per, TM_CAP).await.unwrap();
    assert!(
        !rep.rejects.iter().any(|p| p.id.starts_with("retype#")),
        "{:?}",
        rep.rejects
    );
    // no family's mutant was accepted or refused elsewhere
    assert!(rep.rejects.iter().all(|p| p.verdict.is_none()), "{:?}", rep.rejects);
    // a parameter wider than its argument, a binding that a seq step
    // shadows, a widening that splits a writable field's struct: every
    // mutant is refused in place
    for prog in [
        "{ let f = |a: [string, null]| -> i64 1; f(null) }",
        "{ let a = 0; let mut s = 0; seq true { let a = 7; s <- a + 1 }; (a, s) }",
        "{ let a = 1; let w = a; let mut s = select 1 == 1 { true => {c: w, d: 1}, \
             false => {c: 2, d: w} }; let r = &mut s.c; let z = w + 2; (z, *r) }",
    ] {
        let rep = typemorph_subject(prog, per, TM_CAP).await.unwrap();
        assert!(
            rep.rejects.iter().all(|p| p.verdict.is_none()),
            "{prog}: {:?}",
            rep.rejects
        );
    }
}

/// A rewrite that changes which statement first reads an open cell
/// (`let z = never()`) changes its type: the cell is reached through a
/// lambda capturing it or an alias as well as by name.
#[tokio::test(flavor = "multi_thread", worker_threads = 2)]
async fn typemorph_keeps_the_first_reader_of_an_open_cell() {
    let per = Duration::from_secs(60);
    for prog in [
        "{ let z = never(); let f = |x: i64| z; let b: i64 = f(2); let a: [i64, string] = f(1); (a, b) }",
        "{ let z = never(); let v = z; let b: i64 = z; let a: [i64, string] = v; (a, b) }",
        "{ let z = never(); let f = |x: i64| z; let v = { let q: i64 = f(1); q }; \
             let a: [i64, string] = f(2); let b = v; (a, b) }",
        "{ let v = str::parse(\"1\")$; let a: i64 = v; let b: [i64, string] = v; (a, b) }",
        "{ let v = list::nil(null); let a: List<i64> = v; let b: [List<i64>, string] = v; (a, b) }",
    ] {
        let rep = typemorph_subject(prog, per, TM_CAP).await.unwrap();
        assert!(rep.base == TmVerdict::Accept, "{prog}");
        let flips = tm_flips(&rep.render());
        assert!(
            flips.is_empty(),
            "{prog}: {:?}",
            flips.iter().map(|f| &f.id).collect::<Vec<_>>()
        );
    }
}

/// Must-reject families follow aliases/holders for RefWrite, LabelDefault
/// and MonoReuse, skip shadowed bindings in open_init, and skip open-arg
/// calls in MonoReuse so no valid refusal is filed as MISPLACED.
#[tokio::test(flavor = "multi_thread", worker_threads = 2)]
async fn must_reject_alias_and_shadowing_sites_stay_placed() {
    let per = Duration::from_secs(60);
    for prog in [
        "{ let mut x = i64:1; let r = &mut x; let p = r; let f = |u: &mut i64| *u; let y = f(p); *r <- i64:2; y }",
        "{ let x = i64:1; let n = never(); let v = select n { x => x }; let r = n + i64:1; (v, r) }",
        "{ let f = |#a = i64:1, x: i64| a + x; let g = f; let p = g(i64:2); f(i64:2) + p }",
        "{ let f = |x| x; let n = never(); let a = f(n); let b = f(\"s\"); let c = n + i64:1; (a, b, c) }",
        "{ let f = |x| x; let s = { g: f }; let a = f(i64:1); let b = s.g(\"s\"); (a, b) }",
        // Retype must not delete an initializer that pins an earlier open binding
        "{ let x = array::iter([1, 2, 3, sys::net::subscribe(\"/local/dimpl0\")?]); let m = { let h = |a: i64| x / 3; h(0) }; select 0 { 0 if m == 0 => 1, _ => 2 } }",
        // Let-inline must not inline a literal holding a generic-named field into a destructuring let
        "{ let x = { bar: never(), baz: args::parse, foo: \"bar\" }; let { bar, baz, foo: _ } = x; bar + baz }",
    ] {
        let rep = typemorph_subject(prog, per, TM_CAP).await.unwrap();
        assert!(rep.base == TmVerdict::Accept, "{prog}");
        let flips = tm_flips(&rep.render());
        assert!(
            flips.is_empty(),
            "{prog}: {:?}",
            flips.iter().map(|f| (&f.id, &f.head)).collect::<Vec<_>>()
        );
    }
}

/// A `let` of a callback decides its unannotated parameters from its
/// body alone, where the call pushed its arguments' types first: a
/// refusal the call's types explain is expected, never filed.
#[tokio::test(flavor = "multi_thread", worker_threads = 2)]
async fn let_extract_files_no_flip_the_call_types_explain() {
    let per = Duration::from_secs(60);
    for prog in [
        // the select's literal arm decides `v`
        "{ let x = array::iter([1, 1.0 / 0.0, 3, 4, 5, 6]); \
             filter(x, |v| v == select 5 { 2 => v, _ => 6 }) ~ count(once(x)) }",
        // the default decides `'a`, and the widening gives it to `j`
        "{ let f = |#x: Array<'a> = [1], y: 'a| -> 'a y; \
             array::map([((1, 2), (0, 100)), 2], |j| f(j)) }",
        // a default reading an open type is refused in a generic factory
        "{ let f = |c| cast<Array<i64>>(c); \
             f(|k| { let mul = |#by = k, x| array::group; mul(0) }) }",
        // inner uncalled lambda's open parameter stripped through aliases,
        // local lambdas, composites, or writes (refused as "is not known here")
        r#"{ let a = ["a"]; array::map(a, |s| |x| { let tm_f = |tm_a: i64| { let tm_g = |tm_b: i64| (x); tm_g(0) }; tm_f(0) }$) }"#,
        r#"{ let a = ["a"]; array::map(a, |s| |x| { let g = |q: i64| x; g(0)$ }) }"#,
        r#"{ let a = ["a"]; array::map(a, |s| |x| { let t = (x, 1); t.0$ }) }"#,
        r#"{ let a = ["a"]; array::map(a, |s| |x| { let t = {v: x}; t.v$ }) }"#,
        r#"{ let a = ["a"]; array::map(a, |s| |x| { let t = [x]; t[0]$$ }) }"#,
        r#"{ let a = ["a"]; array::map(a, |s| |x| { let g = |q: i64| (q, x); g(0).1$ }) }"#,
        r#"{ let a = ["a"]; array::map(a, |s| |x| { let mut st = never(); st <- x; st$ }) }"#,
        r#"{ let a = ["a"]; array::map(a, |s| |x| { let mut st = never(); st <- (x, 1); st.0$ }) }"#,
    ] {
        let rep = typemorph_subject(prog, per, TM_CAP).await.unwrap();
        assert!(rep.base == TmVerdict::Accept, "{prog}");
        let extract: Vec<_> =
            rep.probes.iter().filter(|p| p.id.starts_with("let-extract#")).collect();
        assert!(
            !extract.is_empty()
                && extract.iter().all(|p| matches!(
                    p.verdict,
                    TmVerdict::Accept | TmVerdict::AcceptTyped
                )),
            "{prog}: {extract:?}"
        );
    }
}

#[tokio::test(flavor = "multi_thread", worker_threads = 2)]
async fn must_reject_mutates_inside_lambda_bodies() {
    let per = Duration::from_secs(60);
    for (prog, family) in [
        (
            "{ let f = |k: i64| -> i64 { let v: [`A, `B] = `A; select v { `A => 1, `B => 2 } + k }; f(1) }",
            "variant-widen#",
        ),
        (
            "{ let f = |k: i64| -> i64 { let a = 1; let s = {x: a}; s.x + a + k }; f }",
            "widen-consumer#",
        ),
        (
            "{ let g = 'a: Number + Singleton |x: 'a, y: 'a| -> 'a x + y; let f = |k: i64| -> i64 g(1, k); f }",
            "shared-var#",
        ),
        (
            "{ let f = || { let qf = queuefn(#clock: 0, |x: i64| -> i64 x); qf(7) }; f }",
            "function-bound#",
        ),
        (
            "{ let f = || { let s: [string, null] = \"a\"; select s { null as _ => 0, string as v => 1 } }; f }",
            "same-form#",
        ),
        (
            "{ let f = |k: i64| -> i64 { let a = 1; let s = {x: a}; let v: [`A, `B] = `A; let t = select v { `A => 1, `B => 2 }; s.x + a + t + k }; f(1) }",
            "variant-widen#",
        ),
        (
            "{ let f = |k: i64| -> i64 { let g = |m: i64| -> i64 { let s = {x: m}; s.x + k }; g(1) }; f }",
            "widen-consumer#",
        ),
        (
            "{ let rec f = 'a: Number |n: 'a, x: i64| -> i64 select x { 0 => 0, _ => f(n, x - 1) }; f(3, 2) }",
            "shared-var#",
        ),
    ] {
        let rep = typemorph_subject(prog, per, TM_CAP).await.unwrap();
        assert_eq!(rep.base, TmVerdict::Accept, "{prog}");
        assert!(
            rep.rejects.iter().any(|p| p.id.starts_with(family) && p.verdict.is_none()),
            "{prog}: expected passing {family} probe, got {:?}",
            rep.rejects
        );
        assert!(
            rep.rejects.iter().all(|p| p.verdict.is_none()),
            "{prog}: unexpected leak/wrong-site in {:?}",
            rep.rejects
        );
    }
}

/// Where a family's rule does not apply it makes no mutant there, or
/// its mutant is refused for the rule's reason: a site the rule cannot
/// refuse would read as a leak, and a refusal for another reason
/// would hide the rule's regression.
#[tokio::test(flavor = "multi_thread", worker_threads = 2)]
async fn must_reject_families_skip_what_their_rules_allow() {
    let per = Duration::from_secs(60);
    for (prog, family) in [
        // `Any` has no runtime form to collide with
        ("{ let s: Any = \"a\"; select s { string as x => 1, _ => 2 } }", "same-form#"),
        // a bind catches all: no dead `_ => never()` arm to refuse
        (
            "{ let s: [string, i64] = \"a\"; let r = select s { string as x => 1, y => 2 }; r }",
            "same-form#",
        ),
        // a callee with an unannotated parameter widens the cell it
        // shares with the environment, however the call reaches it
        (
            "{ let mut z = never(); let f = |y| z <- y; let r = f(1); (r, z) }",
            "widen-consumer#",
        ),
        (
            "{ let mut z = never(); let s = {f: |y| z <- y}; let r = s.f(1); (r, z) }",
            "widen-consumer#",
        ),
        ("{ let mut z = never(); let r = (|y| z <- y)(1); (r, z) }", "widen-consumer#"),
        // nor through the subject's own module
        (
            "{ let r = m0::f(1); r }\n// file-v1: m0.gx\nlet mut z = never();\nlet f = |y| z <- y;\n",
            "widen-consumer#",
        ),
        (
            "{ let mut z = never(); let f = |y| z <- y; let g = f; let r = g(1); (r, z) }",
            "widen-consumer#",
        ),
        (
            "{ let mut z = never(); let f = { let k = 0; |y| z <- y }; let r = f(1); (r, z) }",
            "widen-consumer#",
        ),
        // a callee a destructuring let or a `use` binds
        (
            "{ let mut z = never(); let (f, k) = (|y| z <- y, 0); let r = f(1); (r, z, k) }",
            "widen-consumer#",
        ),
        (
            "{ use m0::f; let r = f(1); r }\n// file-v1: m0.gx\nlet mut z = never();\nlet f = |y| z <- y;\n",
            "widen-consumer#",
        ),
        (
            "{ use m0::f as g; let r = g(1); r }\n// file-v1: m0.gx\nlet mut z = never();\nlet f = |y| z <- y;\n",
            "widen-consumer#",
        ),
        // a call's result is the open cell its callee's body captures
        (
            "{ let z = never(); let mk = |u: i64| z; let v = mk(1); let w = v + 1; w }",
            "retype#",
        ),
        // a callee's declared return holds a type-directed variable no parameter
        // holds: the first use decides it, a writer's or the reader's
        (
            "{ let s = str::parse(\"1\"); \
                 select s { error as e => 1, i64 as n => n } }",
            "retype#",
        ),
        ("{ let v = str::parse(\"1\")$; let w = v + 1; w }", "retype#"),
        (
            "{ let mk = |t| str::parse(t); let s = mk(\"1\"); \
                 select s { error as e => 1, i64 as n => n } }",
            "retype#",
        ),
        // a seq gathers a call's arguments into one value, which a
        // `never()` among them makes none: nothing reaches the callee
        (
            "{ let step = seq { 1; { let qf = queuefn(#clock: never(), \
                 |x: i64| -> i64 x); qf(7) } }; 0 }",
            "function-bound#",
        ),
        // the annotation would decide the open referent
        ("{ let mut x = never(); let r = &mut x; *r <- 2; x }", "ref-widen#"),
        (
            "{ let mut x = str::parse(\"1\")$; let r = &mut x; let y = x + 1; y }",
            "ref-widen#",
        ),
        // the call decides the open first argument's type
        (
            "{ let g = |x: 'a, y: 'a| -> 'a x; let z = never(); let r = g(z, 1); [r, z] }",
            "shared-var#",
        ),
        // a third argument of the variable holds both
        (
            "{ let g = |x: 'a, y: 'a, z: 'a| -> 'a x; let u: [i64, string] = 1; \
                 let r = g(1, 2, u); r }",
            "shared-var#",
        ),
        // a variable a select tests is refused by the select
        (
            "{ let g = |c, a, b| { let s = select c { true => a, false => b }; \
                 let t = select c { true => b, false => a }; s + t }; g(false, 1, 1) }",
            "shared-var#",
        ),
        // the only arithmetic over the referent's name is a parameter's
        (
            "{ let mut x = 1; let r = &mut x; let f = |x: i64| -> i64 x + 1; *r <- 2; \
                 println(\"[x]\"); f(3) }",
            "ref-widen#",
        ),
        // a write widens the binding, and a comparison takes it wider
        ("{ let mut step = 0; step <- step ~ 2; step == 3 }", "retype#"),
        // a select over the operand's binding places the refusal the
        // consumer's check finds
        (
            "{ let v = 3; let w = select v { n if n > 2 => n - n, _ => 0 }; (v - v) - w }",
            "widen-consumer#",
        ),
        // an inferred parameter bound on a recursive self-call inside the
        // callee's own `let rec` may be deleted by the replacement or
        // refused at the body's return annotation
        (
            "{ let rec f = |n, acc| select n { 0 => acc, _ => f(n - 1, acc) }; f(3, 0) }",
            "shared-var#",
        ),
        (
            "{ let rec h = |x: i64, a| -> i64 select x { 0 => a, _ => { \
                 let k = |y: i64| -> i64 y + 2; h(x - 1, k(a)) } }; h(3, 0) }",
            "shared-var#",
        ),
    ] {
        let rep = typemorph_subject(prog, per, TM_CAP).await.unwrap();
        assert!(rep.base == TmVerdict::Accept, "{prog}");
        let bad: Vec<_> = rep
            .rejects
            .iter()
            .filter(|p| p.id.starts_with(family) && p.verdict.is_some())
            .map(|p| (&p.id, &p.mutant, &p.verdict))
            .collect();
        assert!(bad.is_empty(), "{prog}: {bad:?}");
    }
}

#[tokio::test(flavor = "multi_thread", worker_threads = 2)]
async fn new_must_reject_families_are_refused_at_right_site() {
    let per = Duration::from_secs(60);
    for (prog, family) in [
        // Family 13: escaping `&mut` and contravariant typedef
        ("{ let f = |x: 'a| x; let g = |y: 'a| y; (f(1), g(\"s\")) }", "escape-mut#"),
        (
            "{ let f = 'a: Number |x: 'a| -> 'a x; let g = 'a: Number |y: 'a| -> 'a y; \
                 (f(1), g(2.5)) }",
            "escape-mut#",
        ),
        // Family 14: invariant/covariant/contravariant typedef coercion
        ("{ type F<'a> = fn(?#x: 'a) -> i64; 0 }", "variance-coerce#"),
        ("{ type G<'a> = fn(?#x: [i64, string] = 'a) -> i64; 0 }", "variance-coerce#"),
        ("{ type C<'a> = fn('a) -> i64; 0 }", "variance-coerce#"),
        ("{ type M<'a> = &mut 'a; 0 }", "variance-coerce#"),
        ("{ let a = 1; let b = \"s\"; let c = {x: 1}; (a, b, c) }", "variance-coerce#"),
        // Family 15: `?` over unguarded rigid type variable without `NoError`
        (
            "{ let f = |x: 'a| x; let g = |y: 'a| y; let h = 'a: Any |z: 'a| z; \
                 (f(1), g(2), h(3)) }",
            "qop-no-error#",
        ),
        // Family 16: trait bound with unexpected type arguments
        (
            "{ trait Sh { val sh: fn(self) -> i64 }; \
                 let f = 'a: Sh |x: 'a| -> i64 Sh::sh(x); f }",
            "trait-bound-args#",
        ),
        (
            "{ type Bag<'a: Eq> = Array<'a>; let xs: Bag<i64> = [1]; xs }",
            "trait-bound-args#",
        ),
        (
            "{ trait Sh { val sh: fn(self) -> i64 }; \
                 impl<'a: Eq> Sh for Array<'a> { let sh = |s| array::len(s) }; Sh::sh([1]) }",
            "trait-bound-args#",
        ),
        ("{ let f = |x: 'a| x; let g = |y: 'a| y; (f(1), g(2)) }", "trait-bound-args#"),
        // Family 17: alias orphan and coherence bypass
        (
            "{ trait T { val m: fn(self) -> i64 }; \
                 impl T for i64 { let m = |s| s }; T::m(1) }",
            "alias-orphan#",
        ),
        (
            "{ trait Fun { val fm: fn(self<'a>, f: fn('a) -> 'b) -> self<'b> }; \
                 impl Fun for Array<'_> { let fm = |xs, f| array::map(xs, f) }; \
                 Fun::fm([1], |x| x + 1) }",
            "alias-orphan#",
        ),
        (
            "{ type Local = i64; type Local2 = string; type Local3 = bool; let x: Local = 1; x }",
            "alias-orphan#",
        ),
        // Family 18: non-contractive and expansive forward typedefs
        (
            "{ type L<'a> = [`Nil, `Cons('a, L<'a>)]; let x: L<i64> = `Nil; x }",
            "non-contractive#",
        ),
        (
            "{ let st = mod m dynamic { sig { use core; val x: i64 }; source \"let x = 1\" }; st }",
            "non-contractive#",
        ),
        ("{ type Alias = i64; let x: Alias = 1; x }", "non-contractive#"),
        // Family 19: abstract `Cast` violations
        ("{ type Vault<'a> = Abstract<'a>; let v = Vault(1); v.0 }", "abstract-cast#"),
        ("{ let a = 1; let b = 2; let c = 3; cast<string>(a)$ }", "abstract-cast#"),
    ] {
        let rep = typemorph_subject(prog, per, TM_CAP).await.unwrap();
        assert_eq!(rep.base, TmVerdict::Accept, "{prog}");
        assert!(
            rep.rejects.iter().any(|p| p.id.starts_with(family) && p.verdict.is_none()),
            "{prog}: expected passing {family} probe, got {:?}",
            rep.rejects
        );
        assert!(
            rep.rejects.iter().all(|p| p.verdict.is_none()),
            "{prog}: unexpected finding in {:?}",
            rep.rejects
        );
    }
    // `qop-no-error` must skip lambdas whose variable gets `NoError` (directly or via `Result`)
    for prog in [
        "{ let f = 'a: NoError |x: 'a| x; f(1) }",
        "{ let f = |x: 'a, r: Result<'a, `E>| x; f(1, 1) }",
        "{ let f = 'a: Number |x: 'a| x; f(1) }",
    ] {
        let rep = typemorph_subject(prog, per, TM_CAP).await.unwrap();
        assert_eq!(rep.base, TmVerdict::Accept, "{prog}");
        assert!(
            !rep.rejects.iter().any(|p| p.id.starts_with("qop-no-error#")),
            "{prog}: expected qop-no-error skip, got {:?}",
            rep.rejects
        );
        assert!(
            rep.rejects.iter().all(|p| p.verdict.is_none()),
            "{prog}: {:?}",
            rep.rejects
        );
    }
}

#[test]
fn work_order_round_trips_its_pins() {
    let order = WorkOrder {
        kind: SourceKind::Typemorph,
        seed: 7,
        count: 3,
        ring: vec!["1 + 2".into(), "{ let x = 1; x }".into()],
        pins: 4..6,
    };
    let back = WorkOrder::decode(&order.encode()).unwrap();
    assert_eq!(back.kind, SourceKind::Typemorph);
    assert_eq!((back.seed, back.count, back.pins.clone()), (7, 3, 4..6));
    assert_eq!(back.ring, order.ring);
    let mut next = back.generator();
    for i in 4..6 {
        assert_eq!(next(), corpus::REGRESSION_CORPUS[i].1, "pins come first");
    }
    let repl = WorkOrder {
        kind: SourceKind::Repl,
        seed: 9,
        count: 2,
        ring: Vec::new(),
        pins: 0..0,
    };
    let back = WorkOrder::decode(&repl.encode()).unwrap();
    assert_eq!(back.kind, SourceKind::Repl);
    let mut rgen = back.generator();
    let sess = repl_fuzz::ReplSession::parse(&rgen()).expect("repl order emits repl-v1");
    assert!(sess.inputs.len() >= 2);
}

#[test]
fn a_typeflip_class_is_recorded_once_across_loads() {
    let dir = tempfile::tempdir().unwrap();
    let corpus = Corpus::load(dir.path());
    let head = "N: unreachable arm";
    assert!(corpus.record_typeflip("f(1)", "let-extract#3", head, None));
    assert!(!corpus.record_typeflip("g(2)", "let-extract#9", head, None), "same class");
    assert!(
        corpus.record_typeflip("g(2)", "block-wrap#0", head, Some("g(3)")),
        "another kind"
    );
    let reloaded = Corpus::load(dir.path());
    assert!(!reloaded.record_typeflip("h(3)", "let-extract#1", head, None));
    assert!(reloaded.record_typeflip("h(3)", "let-extract#1", "N: type mismatch", None));
    let files = std::fs::read_dir(dir.path()).unwrap().count();
    assert_eq!(files, 3);
}

#[test]
fn crash_key_sign_fold() {
    // a leading minus folds into the digit run
    assert_eq!(crash_key("range(-9223372036854775808, 4)"), crash_key("range(0, 4)"));
    assert_ne!(crash_key("n <= 1"), crash_key("n == 1"));
    // a minus not followed by a digit keys literally
    assert_ne!(crash_key("a - b"), crash_key("a b"));
    assert_eq!(crash_key("x -> y"), crash_key("x -> y"));
}

#[test]
fn failed_requests_read_interleaved_lines() {
    let sizes = |l| failed_requests(l).collect::<Vec<_>>();
    assert_eq!(sizes("memory allocation of 80 bytes failed"), [80]);
    assert_eq!(sizes("memory allocation of memory allocation of 80 bytes failed"), [80]);
    assert_eq!(
        sizes("memory allocation of 96memory allocation of 80 bytes failed bytes failed"),
        [80]
    );
    assert!(sizes("skipping backtrace printing").is_empty());
}

#[test]
fn cap_death_reads_every_way_the_cap_ends_a_child() {
    let cap = 8 << 30;
    assert_eq!(cap_death("memory allocation of 80 bytes failed", cap), Some(false));
    assert_eq!(
        cap_death("memory allocation of 9000000000 bytes failed", cap),
        Some(true)
    );
    assert_eq!(cap_death("thread 'x': mmap failed to allocate stack", cap), Some(false));
    // a darwin child's own stop
    let resident = "RUN jit in-language\nmemory limit: 8610136064 bytes resident, past the \
             8589934592-byte cap";
    assert_eq!(cap_death(resident, cap), Some(false));
    assert_eq!(cap_death("thread 'main' panicked at src/lib.rs:1:1:", cap), None);
}

#[cfg(unix)]
#[test]
fn disable_core_dumps_zeroes_rlimit_core() {
    crate::disable_core_dumps();
    let mut rl = libc::rlimit { rlim_cur: 1, rlim_max: 1 };
    // SAFETY: `getrlimit` initializes `rl` on success.
    assert_eq!(unsafe { libc::getrlimit(libc::RLIMIT_CORE, &mut rl) }, 0);
    assert_eq!(rl.rlim_cur, 0);
    assert_eq!(rl.rlim_max, 0);
}

#[test]
fn harness_err_never_agrees() {
    let h1 = Outcome::HarnessErr("starting the runtime's thread".into());
    let h2 = Outcome::HarnessErr("starting the runtime's thread".into());
    let rt = Outcome::RuntimeErr("image restore failed".into());
    assert!(!h1.agrees_with(&h2));
    assert!(!h1.agrees_with(&rt));
    assert_eq!(Verdict::of(&h1, &h2), Verdict::Unsure);
    let io_err: anyhow::Error = std::io::Error::from_raw_os_error(libc::ENOMEM).into();
    assert!(is_os_start_error(&io_err.context("starting the runtime's thread")));
    assert!(is_os_start_error(&anyhow::Error::new(graphix_compiler::rt::JitUnavailable)));
    let restore_err = anyhow::anyhow!("program image version mismatch");
    assert!(!is_os_start_error(&restore_err));
}

#[test]
fn crash_words_filters_silent_signals_and_keeps_panics_and_aborts() {
    let silent = "RUN Jit InLanguage NoCache\n\
                      CONTAINED — stack budget\n\
                          program: let x = 1; x / 0\n\
                      [ERROR graphix::failure] division by zero";
    assert!(crash_words(silent).is_empty());

    let panic = "CONTAINED — earlier\n\
                     thread 'graphix-runtime' panicked at graphix-compiler/src/x.rs:10:5:\n\
                     index out of bounds\n\
                     note: run with `RUST_BACKTRACE=1`";
    assert_eq!(crash_words(panic), vec!["index out of bounds"]);

    let cap = "RUN Interp InLanguage NoCache\n\
                   memory allocation of 80 bytes failed";
    assert_eq!(crash_words(cap), vec!["memory allocation of 80 bytes failed"]);

    let hole = "RUN Jit InLanguage NoCache\n\
                    [ERROR graphix::failure] select: a coverage hole in the check";
    assert_eq!(
        crash_words(hole),
        vec!["[ERROR graphix::failure] select: a coverage hole in the check"]
    );
}

#[test]
fn run_reference_covers_every_tested_run() {
    let plain = Run::plain;
    assert_eq!(
        plain(Mode::Jit, Route::InLanguage).reference(),
        Some(plain(Mode::Interp, Route::InLanguage))
    );
    assert_eq!(
        plain(Mode::Par, Route::InLanguage).reference(),
        Some(plain(Mode::Interp, Route::InLanguage))
    );
    assert_eq!(
        plain(Mode::JitPar, Route::InLanguage).reference(),
        Some(plain(Mode::Interp, Route::InLanguage))
    );
    assert_eq!(
        plain(Mode::Interp, Route::InLanguage).reference(),
        Some(plain(Mode::Unpruned, Route::InLanguage))
    );
    assert_eq!(
        plain(Mode::Interp, Route::Dispatch).reference(),
        Some(plain(Mode::Interp, Route::InLanguage))
    );
    assert_eq!(plain(Mode::Unpruned, Route::InLanguage).reference(), None);
    let cold = Run {
        mode: Mode::Interp,
        route: Route::InLanguage,
        session: Session::Cold,
        callable_reuse: true,
    };
    let warm = Run { session: Session::Warm, ..cold };
    assert_eq!(cold.reference(), Some(plain(Mode::Interp, Route::InLanguage)));
    assert_eq!(warm.reference(), Some(cold));
    let recycle_fresh = Run::no_reuse(Mode::Interp, Route::DispatchRecycle);
    let recycle_reuse = Run::plain(Mode::Interp, Route::DispatchRecycle);
    assert_eq!(recycle_reuse.reference(), Some(recycle_fresh));
    assert_eq!(
        Run::plain(Mode::Jit, Route::DispatchRecycle).reference(),
        Some(Run::no_reuse(Mode::Jit, Route::DispatchRecycle))
    );
    assert_eq!(Run::parse(&recycle_fresh.token()), Some(recycle_fresh));
    assert_eq!(Run::parse(&recycle_reuse.token()), Some(recycle_reuse));
    assert_eq!(
        Pair::CallableReuse(Mode::Interp).labels(),
        ("interp/recycle/fresh".into(), "interp/recycle/reuse".into())
    );
    assert_eq!(
        Pair::CallableReuse(Mode::Jit).labels(),
        ("jit/recycle/fresh".into(), "jit/recycle/reuse".into())
    );
    let callable_pairs =
        comparisons("// callable-v1: handler=m0::h; cx0=i64:1\n{ 0 }", false);
    assert!(callable_pairs.contains(&Pair::CallableReuse(Mode::Interp)));
    assert!(callable_pairs.contains(&Pair::CallableReuse(Mode::Jit)));
    let plain_pairs = comparisons("i64:1", false);
    assert!(!plain_pairs.contains(&Pair::CallableReuse(Mode::Interp)));
    assert!(!plain_pairs.contains(&Pair::CallableReuse(Mode::Jit)));
}

#[test]
fn bucket_collapses_final_value_epoch() {
    let mk = |ep: usize| {
        let mut a_eps =
            vec![
                trace::Epoch { events: vec![(0, Value::I64(1))], capped: false };
                ep + 1
            ];
        let mut b_eps = a_eps.clone();
        b_eps[ep].events[0].1 = Value::I64(2);
        let a = Outcome::Trace(trace::Trace {
            epochs: a_eps.drain(..).collect(),
            stdout: vec![],
            exit: None,
        });
        let b = Outcome::Trace(trace::Trace {
            epochs: b_eps.drain(..).collect(),
            stdout: vec![],
            exit: None,
        });
        Divergence {
            code: String::new(),
            reference: a,
            tested: b,
            tier: OracleTier::FinalValues,
            pair: Pair::Engine,
        }
    };
    assert_eq!(bucket(&mk(0)), bucket(&mk(3)));
}

#[tokio::test(flavor = "multi_thread", worker_threads = 2)]
async fn standing_reply_finishes_within_budget() {
    let listener = std::net::TcpListener::bind("127.0.0.1:0").expect("bind");
    let addr = listener.local_addr().expect("local_addr");
    let code = format!(
        "let c = sys::tcp::connect(\"{addr}\")$;\n\
             let r = sys::io::Read::read(c, u64:1);\n\
             str::len(\"abc\") * 7"
    );
    assert_eq!(oracle_tier(&code), OracleTier::FinalValues);
    let o = run_program(&code, Mode::Interp, Duration::from_secs(3)).await;
    drop(listener);
    assert!(
        matches!(o, Outcome::Trace(_)),
        "standing read must end settle round, not time out the run: {o:?}"
    );
    assert!(o.agrees_at(&Outcome::single(Value::I64(21)), Strength::Final));
}

#[tokio::test(flavor = "multi_thread", worker_threads = 2)]
async fn dispatch_gap_prints_discarded_before_first_epoch() {
    let code = r#"// callable-v1: handler=m0::handler; cx0=i64:7; cx0=i64:9
{ let o = m0::observe; o }
// file-v1: m0.gx
let observe = i64:0;
let handler = |x: i64| -> null { println("born"); println("got [x]"); null };"#;
    let d = check(code, Duration::from_secs(10)).await;
    assert!(d.is_none(), "dispatch gap prints caused false divergence: {d:?}");
}

#[tokio::test(flavor = "multi_thread", worker_threads = 2)]
async fn construction_stores_slow_rerun_outcome() {
    let (ra, rb) = Pair::Engine.runs().unwrap();
    let mut oracle = Oracle::new("1", OracleTier::Exact, Duration::from_secs(2), None);
    oracle.runs.extend([
        (ra, Outcome::Timeout(Containment::Compile)),
        (rb, Outcome::Timeout(Containment::Compile)),
    ]);
    assert!(oracle.construction().await.is_none());
    assert!(oracle.confirmed);
    assert!(
        matches!(oracle.get(ra), Outcome::Trace(_)),
        "construction must store slow rerun in runs: {:?}",
        oracle.get(ra)
    );
    let settled = oracle.settle(Pair::Engine).await;
    assert!(matches!(settled, Settled::Agree));
    assert!(matches!(oracle.get(rb), Outcome::Trace(_)));
}

#[tokio::test(flavor = "multi_thread", worker_threads = 2)]
async fn minimize_shrinks_twin_finding_preserving_key() {
    let orig = r#"{ let a = i64:1; let b = a + i64:2; let c = "TwinDiverged"; let d = b * i64:3; (d, c) }"#;
    let t = Duration::from_secs(10);
    let d0 = check(orig, t).await.expect("orig must diverge as Pair::Twin");
    let key0 = finding_key(&d0);
    let (shrunk, _) = minimize(orig, Judge::InProcess(t), 40, Some(&key0), &|_| ()).await;
    assert!(shrunk.len() < orig.len(), "minimize did not shrink `{orig}` -> `{shrunk}`");
    let d1 = check(&shrunk, t).await.expect("minimized must still diverge");
    assert_eq!(finding_key(&d1), key0, "minimized changed key: `{shrunk}`");
}

#[test]
fn corpus_load_keys_by_filename_prefix() {
    let dir = tempfile::tempdir().expect("tempdir");
    let pin = "// minimized:\ni64:1\n";
    let corpus = Corpus::load(dir.path());
    assert!(corpus.record_typeflip(pin, "retype#1", "mismatch", None));
    let reloaded = Corpus::load(dir.path());
    assert!(!reloaded.record_typeflip(pin, "retype#1", "mismatch", None));
    assert!(reloaded.record_typeflip(pin, "widen#2", "other", None));
}

#[test]
fn recorded_contained_records_both_containment_kinds() {
    let (ra, rb) = Pair::Engine.runs().unwrap();
    let make = |ca, cb| {
        let mut o = Oracle::new("i64:1", OracleTier::Exact, Duration::from_secs(1), None);
        o.runs = vec![(ra, Outcome::Timeout(ca)), (rb, Outcome::Timeout(cb))];
        o.recorded()
    };
    let budget = make(Containment::ActivationBudget, Containment::ActivationBudget);
    let deadline = make(Containment::Deadline, Containment::Deadline);
    assert_eq!(budget.verdict, Verdict::Contained);
    assert_eq!(budget.why.as_deref(), Some("ActivationBudget/ActivationBudget"));
    assert_eq!(deadline.why.as_deref(), Some("Deadline/Deadline"));
    assert_eq!(budget.to_string().parse::<Recorded>().ok(), Some(budget.clone()));
    assert_ne!(budget, deadline);
    let manifest = format!("{budget}\tpin.gx\n");
    let r = Regression {
        regressions: Vec::new(),
        verdicts: vec![("pin.gx".to_string(), deadline)],
    };
    assert_eq!(
        outcome_mismatches(&manifest, &r),
        [
            "changed outcome: pin.gx: contained\tActivationBudget/ActivationBudget -> contained\tDeadline/Deadline"
        ]
    );
}

/// How much fusion a probe demands under the JIT, beyond value
/// agreement. Value agreement alone cannot distinguish "fused
/// correctly" from "silently never fused".
#[derive(Clone, Copy, PartialEq)]
enum Fuse {
    /// No fusion assertion: value agreement only.
    No,
    /// At least one region fused. An auxiliary region can satisfy
    /// this while the construct under test node-walks; use `Clean`
    /// when the whole program is expected to fuse.
    Some,
    /// `fused > 0` and no real blocker: the only tolerated failed
    /// entries are the ancestor noise ("the node-walk computes" for
    /// the Module/Bind wrappers above the fused region).
    Clean,
}

async fn check_jit(code: &str, fuse: Fuse) {
    let t = Duration::from_secs(10);
    let (interp, (jit, stats)) = tokio::join!(
        run_program(code, Mode::Interp, t),
        run_program_with_stats(code, Mode::Jit, t),
    );
    assert!(
        matches!(interp, Outcome::Trace(_)),
        "probe `{code}` did not run: {}",
        render(&interp)
    );
    assert!(
        interp.agrees_with(&jit),
        "Interp vs Jit disagree for `{code}`: {interp:?} vs {jit:?}"
    );
    if fuse == Fuse::No {
        return;
    }
    let stats = stats.unwrap_or_else(|| panic!("the runtime answered no stats: {jit:?}"));
    let why: String = stats
        .failed
        .iter()
        .map(|failure| format!("\n  {:?}: {}", failure.id, failure.reason))
        .collect();
    assert!(
        stats.fused > 0,
        "expected `{code}` to fuse under the JIT but no region \
             compiled (attempted={}); failures:{why}",
        stats.attempted,
    );
    if fuse == Fuse::Clean {
        for failure in &stats.failed {
            let id = failure.id;
            let reason = &failure.reason;
            // Structural noise, not coverage gaps: the ancestor
            // wrappers, a `mod` statement, a function-valued let, and
            // a fn-typed call site whose instance body fuses.
            assert!(
                reason.contains("the node-walk computes")
                    || reason.contains("module statement is structure")
                    || reason.contains("function-valued let")
                    || reason.contains("not discovered")
                    || reason.contains("no static callee"),
                "expected `{code}` to fuse cleanly under the JIT \
                     but {id:?} hit a real blocker: {reason}"
            );
        }
    }
}

async fn agree(code: &str) {
    check_jit(code, Fuse::No).await
}

/// [`agree`] + at least one region fused.
async fn agree_fused(code: &str) {
    check_jit(code, Fuse::Some).await
}

/// [`agree_fused`] + nothing but ancestor noise refused. Prefer this
/// for new probes.
async fn agree_fused_clean(code: &str) {
    check_jit(code, Fuse::Clean).await
}

/// `#[tail_recursive]` over a body that does not fuse runs on the
/// node-walk and is refused by the JIT, which alone builds the loop:
/// the oracle records nothing.
#[tokio::test(flavor = "multi_thread")]
async fn tail_recursive_loop_is_the_jits() {
    // any budget stops the runaway; a small one stops it soon
    let budget = Some(2_000);
    let hang_guard = Duration::from_secs(300);
    for code in [
        "{ #[tail_recursive] let rec f = |n: i64, acc: i64| -> i64 \
             select n { 0 => acc, _ => f(n - 1, *(&acc) + 1) }; f(10, 0) }",
        // the node-walk's run is a runaway the activation budget stops
        "{ #[tail_recursive] let rec f = |n: i64, acc: i64| -> i64 \
             select n { -1 => acc, _ => f(n, *(&acc)) }; f(0, 0) }",
    ] {
        let r = judged(code, hang_guard, budget).await;
        assert!(matches!(r, CheckOutcome::Agree(_)), "{code}: {r:?}");
    }
    let runaway = "{ #[tail_recursive] let rec f = |n: i64, acc: i64| -> i64 \
                       select n { -1 => acc, _ => f(n, *(&acc)) }; f(0, 0) }";
    let opts = RunOpts { activations: budget, ..RunOpts::default() };
    let o = run_subject(
        runaway,
        Mode::Interp,
        Route::InLanguage,
        SessionImage::None,
        hang_guard,
        opts,
    )
    .await
    .outcome;
    assert!(matches!(o, Outcome::Timeout(Containment::ActivationBudget)), "{o:?}");
}

/// Each engine's watched run is owed, runs to a trace (a session that
/// found no binding to watch fails a run that traced), and agrees
/// with the run alone.
#[tokio::test(flavor = "multi_thread", worker_threads = 2)]
async fn a_watched_run_agrees_with_the_run_alone() {
    let code = "{ let x = i64:41; let y = x + i64:1; y }";
    let budget = Duration::from_secs(60);
    let opts = RunOpts { watched: true, ..RunOpts::default() };
    let (i, none) = (Route::InLanguage, SessionImage::None);
    let watched = run_subject(code, Mode::Interp, i, none, budget, opts).await;
    assert!(matches!(watched.outcome, Outcome::Trace(_)), "{:?}", watched.outcome);
    let pairs = comparisons(code, false);
    for mode in [Mode::Interp, Mode::Jit] {
        assert!(pairs.contains(&Pair::Watched(mode)), "{pairs:?}")
    }
    let r = judged(code, budget, None).await;
    assert!(matches!(r, CheckOutcome::Agree(_)), "{r:?}");
}

#[tokio::test(flavor = "multi_thread", worker_threads = 2)]
async fn jit_scalar_probes() {
    agree_fused("{ let x = i64:5; x * i64:3 }").await;
    agree_fused("{ let x = i64:5; let y = i64:2; (x + y) * (x - y) }").await;
    // div-by-zero bottoms at runtime inside the compiled kernel
    agree_fused("i64:10 / i64:0").await;
    agree_fused("{ let a = i64:7; a > i64:3 && a < i64:10 }").await;
    agree_fused("f64:3.0 + f64:1.0").await;
    // a cast
    agree_fused_clean("cast<f64>(i64:7)$ + f64:1.0").await;
    // the inner block reads `outer`, a scalar kernel param
    agree_fused("{ let outer = i64:100; { let t = outer - i64:1; t * i64:2 } }").await;
    agree_fused("{ let a = i64:9; { let b = a * i64:2; b + a } }").await;
}

/// `?`/`$` unwrap and builtin call emission. The generated sweep
/// produces neither construct.
#[tokio::test(flavor = "multi_thread", worker_threads = 2)]
async fn jit_qop_dyncall_probes() {
    // scalar-success `$`
    agree_fused("{ let a = [i64:1, i64:2, i64:3]; a[0]$ + a[1]$ }").await;
    // out-of-bounds bottoms at runtime
    agree_fused("{ let a = [i64:1]; a[5]$ }").await;
    agree_fused(r#"{ let m = {"a" => i64:7}; m{"a"}$ + i64:1 }"#).await;
    // value-shape success `$`
    agree_fused("{ let a = [duration:1.s]; a[0]$ }").await;
    agree_fused(r#"{ let s = "hello"; str::len(s) }"#).await;
    agree_fused(r#"{ let s = "hello"; str::len(s) + i64:1 }"#).await;
    // string return
    agree_fused(r#"{ let s = "abc"; str::to_upper(s) }"#).await;
    // composite-success `$`
    agree_fused("{ let a = [i64:1, i64:2, i64:3]; a[1..]$ }").await;
    agree_fused("{ let a = [i64:1, i64:2, i64:3]; let x = a[1..]; x$ }").await;
    agree_fused("{ let t = [(i64:1, i64:2)]; t[0]$ }").await;
}

/// `select` emission: literal arms, scrutinee binds, guards (one
/// bottoming at runtime), null/Nullable type predicates in both arm
/// orders, variant payload binds, a computed scrutinee, nested select.
#[tokio::test(flavor = "multi_thread", worker_threads = 2)]
async fn jit_select_probes() {
    agree_fused(
        "{ let x = i64:7; select x { i64:0 => i64:100, \
             i64:7 => i64:200, _ => i64:1 } }",
    )
    .await;
    agree_fused("{ let x = i64:5; select x { i64:0 => i64:100, n => n * i64:2 } }").await;
    agree_fused(
        "{ let x = i64:3; select x { n if n > i64:10 => n, \
             n => n + i64:1 } }",
    )
    .await;
    agree_fused(
        "{ let x = i64:42; select x { n if n > i64:10 => n * i64:2, \
             n => n } }",
    )
    .await;
    // a guard that bottoms at runtime does not match
    agree_fused(
        "{ let x = i64:9; select x { n if n / i64:0 == i64:1 => i64:1, \
             m => m } }",
    )
    .await;
    // nullable scrutinee, both arm orders, both runtime values
    agree_fused(
        "{ let v: [i64, null] = null; select v { i64 as _ => i64:1, \
             null as _ => i64:0 } }",
    )
    .await;
    agree_fused(
        "{ let v: [i64, null] = null; select v { null as _ => i64:0, \
             i64 as _ => i64:1 } }",
    )
    .await;
    agree_fused(
        "{ let v: [i64, null] = i64:42; select v { i64 as _ => i64:1, \
             null as _ => i64:0 } }",
    )
    .await;
    agree_fused(
        "{ let v: [i64, null] = i64:42; select v { null as _ => i64:0, \
             i64 as _ => i64:1 } }",
    )
    .await;
    // nullable result
    agree_fused(
        "{ let v: [i64, null] = i64:42; select v { i64 as _ => i64:1, \
             null as _ => null } }",
    )
    .await;
    agree_fused(
        "{ let v: [`Add(i64), `Neg] = `Add(i64:3); \
             select v { `Add(n) => n + i64:1, `Neg => i64:0 } }",
    )
    .await;
    agree_fused(
        "{ let v: [`Add(i64), `Neg] = `Neg; \
             select v { `Add(n) => n + i64:1, `Neg => i64:0 } }",
    )
    .await;
    // computed scrutinee, evaluated once
    agree_fused(
        "{ let x = i64:5; select (x * i64:2) { i64:10 => i64:1, \
             _ => i64:0 } }",
    )
    .await;
    // bottom scrutinee with an irrefutable final arm
    agree_fused("{ let x = i64:0; select (i64:10 / x) { n => n + i64:1 } }").await;
    // bool-literal pair
    agree_fused("{ let b = true; select b { true => i64:1, false => i64:0 } }").await;
    agree_fused("{ let b = false; select b { true => i64:1, false => i64:0 } }").await;
    agree_fused(r#"{ let x = i64:1; select x { i64:0 => "zero", _ => "other" } }"#).await;
    agree_fused(
        "{ let x = i64:5; select (select x { i64:0 => i64:1, \
             n => n + i64:1 }) { i64:6 => i64:100, m => m } }",
    )
    .await;
}

/// String interpolation and checked arithmetic. Checked overflow /
/// div-by-zero is a catchable error value, never bottom.
#[tokio::test(flavor = "multi_thread", worker_threads = 2)]
async fn jit_string_checked_probes() {
    agree_fused(r#"{ let x = i64:7; "x is [x]" }"#).await;
    agree_fused(r#"{ let a = "foo"; let b = i64:2; "[a]-[b]!" }"#).await;
    agree_fused(r#"{ let a = "foo"; let b = "bar"; "[a][b]" }"#).await;
    agree_fused(r#"{ let f = f64:1.5; let b = true; "f=[f] b=[b]" }"#).await;
    agree_fused(r#""n=[i64:42]""#).await;
    // a non-scalar part: the interpolation node-walks
    agree(r#"{ let a = [i64:1, i64:2]; "e=[a[0]]" }"#).await;
    agree_fused("{ let x = i64:5; (x +? i64:3)$ }").await;
    agree_fused("{ let x = i64:10; (x -? i64:3)$ * (i64:2 *? i64:3)$ }").await;
    agree_fused("{ let x = i64:10; (x %? i64:3)$ }").await;
    // overflow yields the ArithError value
    agree_fused("i64:9223372036854775807 +? i64:1").await;
    agree_fused("is_err(i64:9223372036854775807 +? i64:1)").await;
    // checked div0 flows as an error value
    agree_fused("is_err(i64:0 /? i64:0)").await;
    // overflow through `$` drops: bottom
    agree_fused("(i64:9223372036854775807 +? i64:1)$").await;
    // checked arith inside a select
    agree_fused(
        "{ let x = i64:6; select (x +? i64:1) { i64 as n => n * i64:2, \
             _ => i64:0 } }",
    )
    .await;
    // a may-bottom interpolated part
    agree_fused_clean(r#"{ let x = i64:5; "v=[(x +? i64:1)$]" }"#).await;
}

/// Composite lets and accessors fuse as one region.
#[tokio::test(flavor = "multi_thread", worker_threads = 2)]
async fn jit_composite_probes() {
    agree_fused("{ let t = (i64:1, i64:2); t.0 + t.1 }").await;
    agree_fused("{ let s = { a: i64:4, b: i64:5 }; s.a + s.b }").await;
}

/// Inline `array::map` emission.
#[tokio::test(flavor = "multi_thread", worker_threads = 2)]
async fn jit_map_probes() {
    agree_fused_clean("{ let a = [i64:1, i64:2, i64:3]; array::map(a, |x| x * i64:2) }")
        .await;
    // composite out
    agree_fused_clean("{ let a = [i64:1, i64:2]; array::map(a, |x| (x, x * i64:2)) }")
        .await;
    // composite element
    agree_fused_clean(
        "{ let a = [(i64:1, i64:2), (i64:3, i64:4)]; \
             array::map(a, |p| p.0 + p.1) }",
    )
    .await;
    // nullable out
    agree_fused_clean(
        "{ let a = [i64:1, i64:2]; \
             array::map(a, |x| select x { i64:1 => i64:10, _ => null }) }",
    )
    .await;
    // capture
    agree_fused_clean(
        "{ let k = i64:10; let a = [i64:1, i64:2]; \
             array::map(a, |x| x * k) }",
    )
    .await;
    // nested map-in-map
    agree_fused_clean(
        "{ let a = [[i64:1, i64:2], [i64:3]]; \
             array::map(a, |row| array::map(row, |x| x + i64:1)) }",
    )
    .await;
    agree_fused_clean(r#"{ let a = [i64:1, i64:2]; array::map(a, |x| "v[x]") }"#).await;
    // qop in the body
    agree_fused_clean("{ let a = [i64:1, i64:2]; array::map(a, |x| (x +? i64:1)$) }")
        .await;
    // owned input array
    agree_fused_clean("{ let a = [i64:1, i64:2, i64:3]; array::map((a[1..])$, |x| x) }")
        .await;
    // destructured callback
    agree_fused_clean("{ let a = [(i64:1, i64:2)]; array::map(a, |(k, v)| k + v) }")
        .await;
}

/// Inline `array::filter` emission. A may-bottom predicate de-fuses
/// at build time: there is no runtime keep-vs-drop answer for it.
#[tokio::test(flavor = "multi_thread", worker_threads = 2)]
async fn jit_filter_probes() {
    agree_fused_clean(
        "{ let a = [i64:1, i64:2, i64:3, i64:4]; \
             array::filter(a, |x| x > i64:2) }",
    )
    .await;
    agree_fused_clean("{ let a = [true, false, true]; array::filter(a, |x| x) }").await;
    // composite element
    agree_fused_clean(
        "{ let a = [(i64:1, i64:2), (i64:3, i64:1)]; \
             array::filter(a, |p| p.0 > p.1) }",
    )
    .await;
    agree_fused_clean(
        "{ let k = i64:2; let a = [i64:1, i64:2, i64:3]; \
             array::filter(a, |x| x > k) }",
    )
    .await;
    agree_fused_clean(
        "{ let a = [i64:1, i64:2, i64:3]; \
             array::filter(a, |x| select x { i64:2 => false, _ => true }) }",
    )
    .await;
    // statically may-bottom predicate with no zero present
    agree_fused_clean(
        "{ let a = [i64:1, i64:5, i64:20]; \
             array::filter(a, |x| i64:10 / x > i64:1) }",
    )
    .await;
    // with an actual 0 the output never fires in any mode
    agree_fused_clean(
        "{ let a = [i64:0, i64:1, i64:5]; \
             array::filter(a, |x| i64:10 / x > i64:1) }",
    )
    .await;
    // string element
    agree_fused_clean(r#"{ let a = ["aa", "b"]; array::filter(a, |s| s == "aa") }"#)
        .await;
    // owned input array
    agree_fused_clean(
        "{ let a = [i64:1, i64:2, i64:3]; \
             array::filter((a[1..])$, |x| x > i64:1) }",
    )
    .await;
    // destructured predicate
    agree_fused_clean("{ let a = [(i64:1, i64:2)]; array::filter(a, |(k, v)| k < v) }")
        .await;
}

/// Inline `array::fold` emission. A may-bottom init or body
/// de-fuses at build time.
#[tokio::test(flavor = "multi_thread", worker_threads = 2)]
async fn jit_fold_probes() {
    agree_fused_clean(
        "{ let a = [i64:1, i64:2, i64:3, i64:4]; \
             array::fold(a, i64:0, |acc, x| acc + x) }",
    )
    .await;
    agree_fused_clean(
        "{ let k = i64:2; let a = [i64:1, i64:2, i64:3]; \
             array::fold(a, k * i64:10, |acc, x| acc + x * k) }",
    )
    .await;
    // composite element
    agree_fused_clean(
        "{ let a = [(i64:1, i64:2), (i64:3, i64:4)]; \
             array::fold(a, i64:0, |acc, p| acc + p.0 * p.1) }",
    )
    .await;
    agree_fused_clean(
        "{ let a = [i64:1, i64:2, i64:3]; \
             array::fold(a, i64:0, |acc, x| \
               select x { i64:2 => acc, _ => acc + x }) }",
    )
    .await;
    // outer binding with the same name as the acc, used as the init
    agree_fused_clean(
        "{ let acc = i64:100; let a = [i64:1, i64:2]; \
             array::fold(a, acc, |acc, x| acc + x) }",
    )
    .await;
    // HOF call in operand position
    agree_fused_clean(
        "{ let k = i64:100; let a = [i64:1, i64:2]; \
             k + array::fold(a, i64:0, |acc, x| acc + x) }",
    )
    .await;
    // HOF in a select arm
    agree_fused_clean(
        "{ let a = [i64:1, i64:2]; let x = i64:1; \
             select x { \
               i64:1 => array::fold(a, i64:0, |acc, y| acc + y), \
               _ => i64:0 } }",
    )
    .await;
    // HOF as an array-literal element
    agree_fused_clean(
        "{ let a = [i64:1, i64:2]; \
             [array::fold(a, i64:0, |acc, x| acc + x), i64:5] }",
    )
    .await;
    // statically may-bottom body: de-fuses
    agree_fused_clean(
        "{ let a = [i64:1, i64:2]; \
             array::fold(a, i64:100, |acc, x| acc / x) }",
    )
    .await;
    // statically may-bottom init
    agree_fused_clean(
        "{ let n = i64:2; let a = [i64:1, i64:2]; \
             array::fold(a, i64:10 / n, |acc, x| acc + x) }",
    )
    .await;
    // string accumulator
    agree_fused_clean(
        r#"{ let a = [i64:1, i64:2]; array::fold(a, "", |acc, x| "[acc][x]") }"#,
    )
    .await;
    // owned input array
    agree_fused_clean(
        "{ let a = [i64:1, i64:2, i64:3]; \
             array::fold((a[1..])$, i64:0, |acc, x| acc + x) }",
    )
    .await;
    // destructured callback
    agree_fused_clean(
        "{ let a = [(i64:1, i64:2)]; \
             array::fold(a, i64:0, |acc, (k, v)| acc + k * v) }",
    )
    .await;
}

/// Inline `array::flat_map` emission.
#[tokio::test(flavor = "multi_thread", worker_threads = 2)]
async fn jit_flat_map_probes() {
    // scalar element, fresh array body
    agree_fused_clean(
        "{ let a = [i64:1, i64:2]; \
             array::flat_map(a, |x| [x, x * i64:10]) }",
    )
    .await;
    // composite element flattened to its fields
    agree_fused_clean(
        "{ let a = [(i64:1, i64:2), (i64:3, i64:4)]; \
             array::flat_map(a, |p| [p.0, p.1]) }",
    )
    .await;
    // capture
    agree_fused_clean(
        "{ let k = i64:2; let a = [i64:1, i64:2]; \
             array::flat_map(a, |x| [x * k]) }",
    )
    .await;
    // borrowed body source, cloned per iteration
    agree_fused_clean(
        "{ let b = [i64:9]; let a = [i64:1, i64:2]; \
             array::flat_map(a, |x| b) }",
    )
    .await;
    // owned input array
    agree_fused_clean(
        "{ let a = [i64:1, i64:2, i64:3]; \
             array::flat_map((a[1..])$, |x| [x]) }",
    )
    .await;
    // destructured callback
    agree_fused_clean(
        "{ let a = [(i64:1, i64:2)]; \
             array::flat_map(a, |(k, v)| [k, v]) }",
    )
    .await;
}

/// Cross-kernel lambda calls: callee kernels, closure-converted
/// captures, self-recursion and the tail rebind-and-jump.
#[tokio::test(flavor = "multi_thread", worker_threads = 2)]
async fn jit_lambda_call_probes() {
    agree_fused_clean("{ let f = |x: i64| x * i64:2; f(i64:21) }").await;
    agree_fused_clean("{ let f = |x: i64| x + i64:1; f(i64:1) + f(i64:2) }").await;
    // scalar capture, closure-converted
    agree_fused_clean("{ let k = i64:10; let f = |x: i64| x * k; f(i64:4) }").await;
    agree_fused_clean("{ let f = |x: f64| x * f64:2.5; f(f64:4.0) }").await;
    // composite arg, owned caller-side
    agree_fused_clean(
        "{ let f = |a: Array<i64>| a[i64:0]$ + a[i64:1]$; \
             f([i64:1, i64:2, i64:3]) }",
    )
    .await;
    // HOF inside the callee body
    agree_fused_clean(
        "{ let f = |a: Array<i64>| \
               array::fold(a, i64:0, |acc, x| acc + x); \
             f([i64:1, i64:2, i64:3]) }",
    )
    .await;
    // labeled arg, explicit and defaulted
    agree_fused_clean(
        "{ let f = |#k: i64 = i64:5, x: i64| x + k; \
             f(#k: i64:3, i64:2) + f(i64:2) }",
    )
    .await;
    // nullable return from a select body
    agree_fused_clean(
        "{ let f = |x: i64| -> [i64, null] \
               select x { i64:0 => null, _ => x }; \
             f(i64:5) }",
    )
    .await;
    // self-recursion: native recursion
    agree_fused_clean(
        "{ let rec f = |n: i64| -> i64 \
               select n { i64:0 => i64:0, _ => n + f(n - i64:1) }; \
             f(i64:10) }",
    )
    .await;
    // double recursion
    agree_fused_clean(
        "{ let rec fib = |n: i64| -> i64 \
               select n { i64:0 => i64:0, i64:1 => i64:1, \
               _ => fib(n - i64:1) + fib(n - i64:2) }; \
             fib(i64:15) }",
    )
    .await;
    // tail recursion: a native loop; depth kept stack-safe for the
    // node-walk (the fused-only probe below runs it at 5M)
    agree_fused_clean(
        "{ let rec lp = |n: i64, acc: i64| -> i64 \
               select n { i64:0 => acc, _ => lp(n - i64:1, acc + n) }; \
             lp(i64:500, i64:0) }",
    )
    .await;
    // tail recursion with a capture: the capture slot is loop-invariant
    agree_fused_clean(
        "{ let k = i64:3; let rec f = |n: i64| -> i64 \
               select n { i64:0 => k, _ => f(n - i64:1) }; \
             f(i64:4) }",
    )
    .await;
    // shadowed lambda name: f2's body calls the outer f; de-fuses
    agree_fused_clean(
        "{ let f = |x: i64| -> i64 x + i64:1; \
             let f = |n: i64| -> i64 f(n) * i64:2; f(i64:3) }",
    )
    .await;
    // lambda call inside a HOF callback body
    agree_fused_clean(
        "{ let f = |x: i64| x * i64:2; let a = [i64:1, i64:2]; \
             array::map(a, |x| f(x)) }",
    )
    .await;
}

/// `code` under the JIT with its fusion stats, holding as many
/// activations as it reaches whatever budget the process set.
async fn run_deep(code: &str, timeout: Duration) -> (Outcome, Option<FusionStats>) {
    let opts = RunOpts { stats: true, activations: Some(u64::MAX), ..RunOpts::default() };
    let run = run_subject(
        code,
        Mode::Jit,
        Route::InLanguage,
        SessionImage::None,
        timeout,
        opts,
    )
    .await;
    (run.outcome, run.stats)
}

/// A 5M-deep tail recursion is only runnable as the compiled
/// rebind-and-jump loop (the node-walk overflows around ~50k), so
/// only Jit runs; `fused > 0` pins that the loop compiled.
#[tokio::test(flavor = "multi_thread", worker_threads = 2)]
async fn jit_deep_tail_probe() {
    let code = "{ let rec lp = |n: i64, acc: i64| -> i64 \
                     select n { i64:0 => acc, _ => lp(n - i64:1, acc + n) }; \
                     lp(i64:5000000, i64:0) }";
    let (out, stats) = run_deep(code, Duration::from_secs(30)).await;
    let stats = stats.unwrap_or_else(|| panic!("the runtime answered no stats: {out:?}"));
    assert!(
        stats.fused > 0,
        "deep tail probe did not fuse (attempted={}): {:?}",
        stats.attempted,
        stats.failed,
    );
    let expected = Outcome::single(Value::I64(12_500_002_500_000));
    assert!(
        out.agrees_with(&expected),
        "deep tail loop produced {out:?}, expected {expected:?}"
    );
}

/// Depth is bounded by memory, not a counter: a 2M-deep non-tail
/// recursion re-enters through the spill thunk inside the red zone.
#[tokio::test(flavor = "multi_thread", worker_threads = 2)]
async fn jit_deep_nontail_probe() {
    let code = "{ let rec f = |n: i64| -> i64 \
                     select n { i64:0 => i64:0, _ => n + f(n - i64:1) }; \
                     f(i64:2000000) }";
    let (out, stats) = run_deep(code, Duration::from_secs(60)).await;
    let stats = stats.unwrap_or_else(|| panic!("the runtime answered no stats: {out:?}"));
    assert!(
        stats.fused > 0,
        "deep non-tail probe did not fuse (attempted={}): {:?}",
        stats.attempted,
        stats.failed,
    );
    let expected = Outcome::single(Value::I64(2_000_001_000_000));
    assert!(
        out.agrees_with(&expected),
        "deep non-tail recursion produced {out:?}, expected {expected:?}"
    );
}

/// Destructured `|(k, v)|` callbacks.
#[tokio::test(flavor = "multi_thread", worker_threads = 2)]
async fn jit_destructure_probes() {
    // mixed-prim leaves
    agree_fused_clean(
        "{ let a = [(i64:1, f64:2.5), (i64:3, f64:0.5)]; \
             array::map(a, |(k, v)| v) }",
    )
    .await;
    // sparse leaves: `_` positions get no bind
    agree_fused_clean(
        "{ let a = [(i64:1, i64:2), (i64:3, i64:4)]; \
             array::map(a, |(k, _)| k * i64:10) }",
    )
    .await;
    // find with a destructured predicate yields the whole tuple
    agree_fused_clean(
        "{ let a = [(i64:1, i64:2), (i64:3, i64:1)]; \
             array::find(a, |(k, v)| k > v) }",
    )
    .await;
    // 3-leaf tuple through fold
    agree_fused_clean(
        "{ let a = [(i64:1, i64:2, i64:3), (i64:4, i64:5, i64:6)]; \
             array::fold(a, i64:0, |acc, (x, y, z)| acc + x * y + z) }",
    )
    .await;
    // composite leaf
    agree_fused_clean(
        "{ let a = [((i64:1, i64:2), i64:3)]; \
             array::map(a, |(p, x)| x) }",
    )
    .await;
}

/// Inline `array::filter_map` emission.
#[tokio::test(flavor = "multi_thread", worker_threads = 2)]
async fn jit_filter_map_probes() {
    // keep evens doubled
    agree_fused_clean(
        "{ let a = [i64:1, i64:2, i64:3, i64:4]; \
             array::filter_map(a, |x| \
               select x % i64:2 { i64:0 => `Keep(x * i64:10), _ => null }) }",
    )
    .await;
    // capture
    agree_fused_clean(
        "{ let k = i64:2; let a = [i64:1, i64:2, i64:3]; \
             array::filter_map(a, |x| \
               select x { i64:2 => `Keep(x * k), _ => null }) }",
    )
    .await;
    // composite element
    agree_fused_clean(
        "{ let a = [(i64:1, i64:2)]; \
             array::filter_map(a, |p| \
               select p.0 { i64:1 => `Keep(p.1), _ => null }) }",
    )
    .await;
    // owned input array
    agree_fused_clean(
        "{ let a = [i64:1, i64:2, i64:3]; \
             array::filter_map((a[1..])$, |x| \
               select x { i64:2 => `Keep(x), _ => null }) }",
    )
    .await;
}

/// Inline `array::find` emission: early exit, `Nullable<elem>`
/// result; a may-bottom predicate de-fuses at build.
#[tokio::test(flavor = "multi_thread", worker_threads = 2)]
async fn jit_find_probes() {
    // found
    agree_fused_clean(
        "{ let a = [i64:1, i64:5, i64:3]; \
             array::find(a, |x| x > i64:2) }",
    )
    .await;
    // not found
    agree_fused_clean("{ let a = [i64:1, i64:2]; array::find(a, |x| x > i64:9) }").await;
    // composite element
    agree_fused_clean(
        "{ let a = [(i64:1, i64:2), (i64:3, i64:1)]; \
             array::find(a, |p| p.0 > p.1) }",
    )
    .await;
    // may-bottom predicate: de-fuses
    agree_fused_clean(
        "{ let a = [i64:1, i64:5]; \
             array::find(a, |x| i64:10 / x > i64:4) }",
    )
    .await;
    // owned input array
    agree_fused_clean(
        "{ let a = [i64:1, i64:2, i64:3]; \
             array::find((a[1..])$, |x| x > i64:1) }",
    )
    .await;
}

/// Inline `array::find_map` emission.
#[tokio::test(flavor = "multi_thread", worker_threads = 2)]
async fn jit_find_map_probes() {
    // found: first even, doubled
    agree_fused_clean(
        "{ let a = [i64:1, i64:2, i64:3]; \
             array::find_map(a, |x| \
               select x % i64:2 { i64:0 => x * i64:10, _ => null }) }",
    )
    .await;
    // not found
    agree_fused_clean(
        "{ let a = [i64:1, i64:3]; \
             array::find_map(a, |x| \
               select x % i64:2 { i64:0 => x, _ => null }) }",
    )
    .await;
    // owned input array
    agree_fused_clean(
        "{ let a = [i64:1, i64:2, i64:3]; \
             array::find_map((a[1..])$, |x| \
               select x { i64:2 => x, _ => null }) }",
    )
    .await;
}

/// Fresh-producer arrays (literals, slices, inlined-HOF results)
/// feed the loop scaffolds directly; HOF-of-HOF args fuse as
/// multi-loop single kernels.
#[tokio::test(flavor = "multi_thread", worker_threads = 2)]
async fn jit_owned_input_probes() {
    // array literal as the direct argument
    agree_fused_clean("array::map([i64:1, i64:2, i64:3], |x| x * i64:2)").await;
    // filter over an inlined map: two loops, one kernel
    agree_fused_clean(
        "{ let a = [i64:1, i64:2, i64:3]; \
             array::filter(array::map(a, |x| x * i64:2), |x| x > i64:2) }",
    )
    .await;
    // fold over an inlined map
    agree_fused_clean(
        "{ let a = [i64:1, i64:2, i64:3]; \
             array::fold(array::map(a, |x| x * x), i64:0, |acc, x| acc + x) }",
    )
    .await;
    // find over an inlined filter
    agree_fused_clean(
        "{ let a = [i64:1, i64:2, i64:3, i64:4]; \
             array::find(array::filter(a, |x| x % i64:2 == i64:0), \
               |x| x > i64:2) }",
    )
    .await;
    // init's output into flat_map
    agree_fused_clean("array::flat_map(array::init(i64:3, |i| i), |x| [x, x])").await;
    // the outer map's body bottom-aborts mid-loop while the inner
    // map's result is adopted: the pending cleanup must free it
    agree_fused_clean(
        "{ let a = [i64:9223372036854775807, i64:1]; \
             array::map(array::map(a, |x| x), |x| (x +? i64:1)$) }",
    )
    .await;
}

/// Inline `array::init` emission.
#[tokio::test(flavor = "multi_thread", worker_threads = 2)]
async fn jit_init_probes() {
    agree_fused_clean("array::init(i64:4, |i| i * i)").await;
    agree_fused_clean("array::init(i64:3, |i| (i, i + i64:1))").await;
    agree_fused_clean("{ let k = i64:10; array::init(i64:3, |i| i * k) }").await;
    agree_fused_clean("{ let n = i64:2; array::init(n + i64:1, |i| i) }").await;
    // negative n clamps to the empty array
    agree_fused_clean("array::init(i64:0 - i64:2, |i| i)").await;
    // may-bottom n: de-fuses
    agree_fused_clean("{ let d = i64:2; array::init(i64:4 / d, |i| i) }").await;
}

/// Broad differential sweep over generated programs: Interp and Jit
/// must agree on every one. Deterministic seed.
#[tokio::test(flavor = "multi_thread", worker_threads = 4)]
async fn jit_generated_sweep() {
    use crate::{generate::gen_program, mutate::Rng};
    let t = Duration::from_secs(10);
    let mut rng = Rng::new(0xD17EC7);
    let mut fused = 0usize;
    let mut dropped = 0usize;
    for _ in 0..120 {
        let code = gen_program(&mut rng);
        let tier = oracle_tier(&code);
        let mut oracle = Oracle::new(&code, tier, t, None);
        let ((), (_, stats)) = tokio::join!(
            oracle.make(&[Pair::Engine]),
            run_program_with_stats(&code, Mode::Jit, t),
        );
        fused += stats.map_or(0, |s| s.fused);
        match oracle.settle(Pair::Engine).await {
            Settled::Agree => (),
            Settled::Drop => dropped += 1,
            Settled::Harness(e) => panic!("harness failure for `{code}`: {e}"),
            Settled::Diverge(pair, a, b) => {
                panic!("{pair:?} diverge for `{code}`: {a:?} vs {b:?}")
            }
        }
    }
    eprintln!("sweep: {fused} regions fused across 120 programs ({dropped} dropped)");
}

/// Every hand seed passes the check: a refused seed only ever seeds
/// compile errors.
#[tokio::test(flavor = "multi_thread", worker_threads = 4)]
async fn hand_seeds_check() {
    let t = Duration::from_secs(30);
    let mut refused = Vec::new();
    for seed in corpus::SEEDS {
        if let Err(e) = check_only(seed, t).await {
            refused.push(format!("{seed}\n{e}"));
        }
    }
    assert!(refused.is_empty(), "hand seeds refused:\n{}", refused.join("\n\n"));
}

/// A generated filter_map callback that keeps a payload as
/// `` `Keep(..) `` passes the check.
#[tokio::test(flavor = "multi_thread", worker_threads = 4)]
async fn generated_keep_bodies_check() {
    let mut rng = mutate::Rng::new(0x4ee9);
    let keeps: Vec<String> = std::iter::repeat_with(|| generate::gen_program(&mut rng))
        .take(20_000)
        .filter(|p| p.contains("=> `Keep("))
        .take(8)
        .collect();
    assert_eq!(keeps.len(), 8);
    let mut refused = Vec::new();
    for p in &keeps {
        if let Err(e) = check_only(p, Duration::from_secs(30)).await {
            refused.push(format!("{p}\n{e}"));
        }
    }
    assert!(refused.is_empty(), "refused:\n{}", refused.join("\n\n"));
}

/// Generated programs that mint a reference in a select arm or a
/// callback slot pass the check and agree across modes.
#[tokio::test(flavor = "multi_thread", worker_threads = 4)]
async fn generated_minted_refs_agree() {
    let mut rng = mutate::Rng::new(0x3ef5);
    let cfg = generate::GenCfg::default();
    let (mut arm, mut slot) = (Vec::new(), Vec::new());
    for _ in 0..20_000 {
        if arm.len() == 4 && slot.len() == 4 {
            break;
        }
        let (p, s) = generate::gen_program_stats(&cfg, &mut rng);
        if s.ref_in_arm && arm.len() < 4 {
            arm.push(p);
        } else if s.ref_in_slot && slot.len() < 4 {
            slot.push(p);
        }
    }
    assert_eq!((arm.len(), slot.len()), (4, 4));
    let minted = arm.iter().chain(&slot);
    let t = Duration::from_secs(30);
    let mut failed = Vec::new();
    for p in minted {
        if let Err(e) = check_only(p, t).await {
            failed.push(format!("{p}\nrefused: {e}"));
        } else if let Some(d) = check(p, t).await {
            failed.push(format!("{p}\ndiverged: {d:?}"));
        }
    }
    assert!(failed.is_empty(), "{}", failed.join("\n\n"));
}

/// Every scheduled hand seed agrees across modes at trace strength:
/// the injection driver's permanent gate.
#[tokio::test(flavor = "multi_thread", worker_threads = 4)]
async fn scheduled_seed_sweep() {
    let t = Duration::from_secs(10);
    for seed in corpus::all_seeds() {
        if !seed.starts_with(schedule::HEADER_PREFIX) {
            continue;
        }
        if let Some(d) = check(seed, t).await {
            panic!(
                "scheduled seed diverges:\n{seed}\n  interp={:?}\n  jit={:?}",
                d.reference, d.tested
            );
        }
    }
}

/// Every `callable-v1` hand seed agrees across all routes and callable reuse
/// (both interp and jit at exact strength).
#[tokio::test(flavor = "multi_thread", worker_threads = 4)]
async fn callable_reuse_seed_sweep() {
    let t = Duration::from_secs(30);
    let mut count = 0usize;
    for seed in corpus::SEEDS {
        if !crate::callable::has_header(seed) {
            continue;
        }
        count += 1;
        if let Some(d) = check(seed, t).await {
            panic!(
                "callable seed diverges ({:?}):\n{seed}\n  ref={:?}\n  tested={:?}",
                d.pair, d.reference, d.tested
            );
        }
    }
    assert!(count >= 7, "expected at least 7 callable-v1 hand seeds, got {count}");
}

/// Long-running opt-in soak over `Pair::CallableReuse(Interp | Jit)` and all
/// callable oracle routes (`cargo test -p graphix-fuzz -- --ignored callable_reuse_soak --nocapture`).
#[tokio::test(flavor = "multi_thread", worker_threads = 4)]
#[ignore]
async fn callable_reuse_soak() {
    let n: usize = std::env::var("GRAPHIX_CALLABLE_SOAK_N")
        .ok()
        .and_then(|v| v.parse().ok())
        .unwrap_or(1000);
    let seed: u64 = std::env::var("GRAPHIX_CALLABLE_SOAK_SEED")
        .ok()
        .and_then(|v| v.parse().ok())
        .unwrap_or(1);
    let mut rng = mutate::Rng::new(seed);
    let progs: Vec<String> =
        (0..n).map(|_| generate::reactive::gen_callable_program(&mut rng)).collect();
    let par =
        std::thread::available_parallelism().map(|p| p.get().clamp(2, 8)).unwrap_or(4);
    let timeout = Duration::from_secs(30);
    let (mut ran, mut refused, mut other, mut harness, mut diverged) = (0, 0, 0, 0, 0);
    let mut first_div: Option<String> = None;
    let job = |i: usize| {
        let p = progs[i].clone();
        async move { crate::check_outcome(&p, timeout).await }
    };
    crate::windowed(n, par, job, |i, res| match res.expect("soak task panicked") {
        CheckOutcome::Agree(r) => match r.verdict {
            Verdict::Ran => ran += 1,
            Verdict::Rejected => refused += 1,
            Verdict::Contained | Verdict::Excluded | Verdict::Unsure => other += 1,
        },
        CheckOutcome::Harness(e) => {
            harness += 1;
            eprintln!("HARNESS #{i}: {e}");
        }
        CheckOutcome::Diverge(d) => {
            diverged += 1;
            if first_div.is_none() {
                let (la, lb) = d.pair.labels();
                first_div = Some(format!(
                    "#{i} ({:?}) — {}\n  {la}: {}\n  {lb}: {}\nprogram:\n{}",
                    d.pair,
                    d.bisect(),
                    render(&d.reference),
                    render(&d.tested),
                    progs[i]
                ));
            }
        }
    })
    .await;
    println!(
        "callable_reuse_soak: seed={seed} total={n} ran={ran} refused={refused} \
         other={other} harness={harness} diverged={diverged}"
    );
    assert_eq!(harness, 0, "soak hit {harness} harness errors");
    assert_eq!(
        diverged,
        0,
        "soak found {diverged} divergences; first:\n{}",
        first_div.unwrap_or_default()
    );
    assert!(ran > 0, "soak ran 0 trace-producing programs");
}

/// `regress` and `fusecheck` route `// repl-v1:` pins through the REPL
/// session oracle and fusion counter.
#[tokio::test(flavor = "multi_thread", worker_threads = 4)]
async fn regress_routes_repl_v1_pins() {
    let sess = repl_fuzz::ReplSession::new(
        "pin_smoke",
        &["let x = 10", "let f = |n: i64| n + x", "f(5)"],
    );
    let text = sess.render();
    assert!(repl_fuzz::is_repl_session(&text));
    let outcome = crate::regress::check_pin(&text, Duration::from_secs(15)).await;
    assert!(
        matches!(outcome, crate::oracle::CheckOutcome::Agree(ref r) if r.verdict == Verdict::Ran),
        "expected Agree(Ran), got {outcome:?}"
    );
    let fused = crate::regress::fusecheck_pin(&text, Duration::from_secs(15))
        .await
        .expect("repl fusecheck succeeds");
    assert!(fused > 0, "expected fused regions in repl pin, got {fused}");
}
