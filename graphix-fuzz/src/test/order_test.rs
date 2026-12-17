use crate::{
    oracle::{BatchVerdict, run_batch},
    orders::{Finding, SourceKind, Suspect, WorkOrder, order_result},
    persistent::Held,
};
use std::time::Duration;

#[test]
fn a_dead_order_child_hands_back_every_subject_without_a_verdict() {
    let order = WorkOrder {
        kind: SourceKind::Generate,
        seed: 5,
        count: 6,
        ring: vec![],
        pins: 0..0,
    };
    let mut next = order.generator();
    let progs: Vec<String> = (0..order.count).map(|_| next()).collect();
    let p1 = &progs[1];
    let head = format!("V 0 A\nV 1 O\nP 1 {}\n{p1}\nV 2 R\n", p1.len());
    let r = order_result(&order, &head, false);
    assert!(!r.clean);
    assert_eq!(r.agreed, 2);
    let unjudged = |i: usize| Suspect::Unjudged(progs[i].clone());
    assert_eq!(
        r.suspect,
        [Suspect::Flagged(p1.clone(), vec![]), unjudged(3), unjudged(4), unjudged(5)]
    );
    // a subject's `sys::exit(0)` is not a clean order
    assert!(!order_result(&order, &head, true).clean);
    let tail: String = (3..6).map(|i| format!("V {i} A\n")).collect();
    let r = order_result(&order, &format!("{head}{tail}CPU 7\n"), true);
    assert!(r.clean);
    assert_eq!(r.agreed, 5);
    assert_eq!(r.suspect, [Suspect::Flagged(p1.clone(), vec![])]);
}

/// A `V` line says how its `P` line hands the subject back: flagged
/// with the probes that flipped, or unjudged; `J` is an agreement both
/// builds refused.
#[test]
fn an_order_line_says_how_a_subject_comes_back() {
    let order = WorkOrder {
        kind: SourceKind::Typemorph,
        seed: 5,
        count: 4,
        ring: vec![],
        pins: 0..0,
    };
    let (p1, p2) = ("one", "two");
    let text =
        format!("V 0 J\nV 1 O a#1 b#2\nP 1 3\n{p1}\nV 2 U\nP 2 3\n{p2}\nV 3 A\nCPU 1\n");
    let r = order_result(&order, &text, true);
    assert!(r.clean);
    assert_eq!((r.agreed, r.refused), (2, 1));
    assert_eq!(
        r.suspect,
        [
            Suspect::Flagged(p1.into(), vec!["a#1".into(), "b#2".into()]),
            Suspect::Unjudged(p2.into())
        ]
    );
}

#[test]
fn a_dead_fuzz_order_child_replays_the_attempt_it_died_on() {
    let order =
        WorkOrder { kind: SourceKind::Fuzz, seed: 9, count: 3, ring: vec![], pins: 0..0 };
    let mut next = order.generator();
    let progs: Vec<String> = (0..8).map(|_| next()).collect();
    // attempts 0..=4 resolved (past order.count = 3), died while running attempt 5
    let head = "V 0 J\nV 1 J\nV 2 R\nV 3 J\nV 4 R\n";
    let r = order_result(&order, head, false);
    assert!(!r.clean);
    assert_eq!((r.agreed, r.refused), (5, 3));
    assert_eq!(r.suspect, [Suspect::Unjudged(progs[5].clone())]);
    // dying before any output replays attempt 0
    let r0 = order_result(&order, "", false);
    assert!(!r0.clean);
    assert_eq!(r0.suspect, [Suspect::Unjudged(progs[0].clone())]);
}

#[test]
fn order_result_parses_contamination_verdict() {
    let order = WorkOrder {
        kind: SourceKind::Generate,
        seed: 1,
        count: 2,
        ring: vec![],
        pins: 0..0,
    };
    let rep = "// contamination: Engine\n// prior-0:\n1\n// subject:\n2\n";
    let text = format!("V 0 R\nV 1 C\nP 1 {}\n{rep}\nCPU 5\n", rep.len());
    let r = order_result(&order, &text, true);
    assert!(r.clean);
    assert_eq!(r.agreed, 1);
    assert_eq!(r.suspect, [Suspect::Contaminated(rep.to_string())]);
}

#[test]
fn held_grew_same_requires_monotonic_growth() {
    let base = Held {
        store_len: 10,
        aliases_len: 0,
        ref_var_keys: 5,
        ref_var_total: 5,
        by_id_len: 20,
        lambda_defs_len: 3,
        lowerings_len: 1,
        nodes_len: 1,
        outstanding: 0,
        trait_methods: 0,
        trait_defs: 0,
        impls: 0,
        kept_traits: 0,
        poly_binds: 0,
        lexical_binds: 10,
        lexical_typedefs: 0,
        lexical_traits: 0,
        lexical_modules: 0,
        names: 0,
        kept_impls: 0,
        abstract_reps: 0,
    };
    // one-time cache warm on round 1 -> 2, stable on round 2 -> 3
    let mut warm = base;
    warm.lowerings_len = 2;
    assert!(warm.grew_over(&base));
    assert!(warm.grew_same(&warm, &base).is_empty());
    // monotonic leak across all three rounds
    let mut r2 = base;
    r2.store_len = 12;
    r2.lambda_defs_len = 4;
    let mut r3 = r2;
    r3.store_len = 14;
    assert_eq!(r3.grew_same(&r2, &base), vec![("store_len", 10, 12, 14)]);
}

#[tokio::test(flavor = "multi_thread", worker_threads = 2)]
async fn persistent_pool_reuses_and_recycles_cleanly() {
    let progs = [
        "i64:1 + i64:2".to_string(),
        "m0::k0\n// file-v1: m0.gx\nlet k0 = i64:7\n".to_string(),
        "i64:1 + \"bad\"".to_string(),
        "{ let n = 0; sys::exit(0); n }".to_string(),
        "m0::k0\n// file-v1: m0.gx\nlet k0 = \"after_exit\"\n".to_string(),
    ];
    let mut got = Vec::new();
    run_batch(&progs, Duration::from_secs(20), |i, v| got.push((i, v))).await;
    assert_eq!(
        got,
        vec![
            (0, BatchVerdict::Ran),
            (1, BatchVerdict::Ran),
            (2, BatchVerdict::Refused),
            (3, BatchVerdict::Ran),
            (4, BatchVerdict::Ran),
        ]
    );
}

#[tokio::test(flavor = "multi_thread", worker_threads = 2)]
async fn persistent_pool_recycles_after_static_abstract_types() {
    let progs = [
            // First subject defines public `/m0::T = Abstract<i64>`
            "m0::un(m0::mk(i64:7))\n// file-v1: m0.gx\n\
             type T = Abstract<i64>;\nlet mk = |x: i64| -> T T(x);\nlet un = |t: T| -> i64 t.0;\n"
                .to_string(),
            // Second subject reuses `/m0::T` with a different representation
            "m0::un(m0::mk(i64:7))\n// file-v1: m0.gx\n\
             type T = Abstract<(i64, i64)>;\nlet mk = |x: i64| -> T T((x, x + i64:1));\n\
             let un = |t: T| -> i64 { let T((a, _)) = t; a };\n"
                .to_string(),
            // Third subject hides `/m0::T` behind `.gxi` and attempts external construction (must refuse)
            "m0::T(i64:1)\n// file-v1: m0.gxi\ntype T;\n// file-v1: m0.gx\ntype T = Abstract<i64>;\n"
                .to_string(),
        ];
    let mut got = Vec::new();
    run_batch(&progs, Duration::from_secs(20), |i, v| got.push((i, v))).await;
    assert_eq!(
        got,
        vec![(0, BatchVerdict::Ran), (1, BatchVerdict::Ran), (2, BatchVerdict::Refused),]
    );
}

#[test]
fn a_finding_round_trips_its_file() {
    let f = Finding {
        key: "Engine (\"x\\y\", 1, 2, None)".into(),
        bisect: "b".into(),
        labels: ("interp".into(), "jit".into()),
        reference: "Trace([0:i64:1])".into(),
        tested: "line\nbreak".into(),
    };
    assert_eq!(Finding::decode(&f.encode()), Some(f));
}
