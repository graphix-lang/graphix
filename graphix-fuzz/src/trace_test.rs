use super::*;

fn tr(epochs: Vec<Vec<(u32, i64)>>) -> Trace {
    Trace {
        epochs: epochs
            .into_iter()
            .map(|e| Epoch {
                events: e.into_iter().map(|(o, v)| (o, Value::I64(v))).collect(),
                capped: false,
            })
            .collect(),
        stdout: Vec::new(),
        exit: None,
    }
}

#[derive(Debug, Clone)]
struct Handle {
    inner: triomphe::Arc<u8>,
}

graphix_package_core::impl_abstract_arc!(Handle, static HANDLE = "fuzz::test::Handle");

#[test]
fn handles_compare_by_aliasing() {
    let h = || HANDLE.wrap(Handle { inner: triomphe::Arc::new(0) });
    let norm = |vs: &[&Value]| {
        let mut ids = RunIds::default();
        vs.iter().map(|v| normalize(v, &mut ids)).collect::<Vec<_>>()
    };
    let (a, b, c, d) = (h(), h(), h(), h());
    let nested = Value::Array([b.clone(), a.clone()].into_iter().collect());
    let nested2 = Value::Array([d.clone(), c.clone()].into_iter().collect());
    assert_eq!(norm(&[&a, &a, &nested]), norm(&[&c, &c, &nested2]));
    assert_ne!(norm(&[&a, &a, &b]), norm(&[&c, &d, &d]));
}

/// A map keyed by handles holds them in address order, a run's: two
/// runs pairing the same values with handles in another address order
/// compare equal, and a handle the trace saw before the map keeps its
/// name in it.
#[test]
fn handle_keyed_maps_compare_by_aliasing() {
    let map = |pairs: &[(&Value, &Value)]| {
        Value::Map(pairs.iter().map(|(k, v)| ((*k).clone(), (*v).clone())).collect())
    };
    let norm = |vs: &[&Value]| {
        let mut ids = RunIds::default();
        vs.iter().map(|v| normalize(v, &mut ids)).collect::<Vec<_>>()
    };
    let name = |i: usize| Value::String(ArcStr::from(format!("&handle{i}")));
    let mut hs: Vec<Value> =
        (0..6).map(|_| HANDLE.wrap(Handle { inner: triomphe::Arc::new(0) })).collect();
    hs.sort();
    let [lo, mid, hi] = [&hs[0], &hs[1], &hs[2]];
    let i = Value::I64;
    let one = map(&[(lo, &i(2)), (mid, &i(4)), (hi, &i(200))]);
    let other = map(&[(lo, &i(200)), (mid, &i(2)), (hi, &i(4))]);
    let named = map(&[(&name(0), &i(2)), (&name(1), &i(4)), (&name(2), &i(200))]);
    assert_eq!(norm(&[&one]), vec![named.clone()]);
    assert_eq!(norm(&[&other]), vec![named]);
    assert_eq!(norm(&[lo, &one]), norm(&[mid, &other]));
    assert_ne!(norm(&[lo, &one]), norm(&[lo, &other]));
    let tuple = |h: &Value| Value::Array([h.clone(), i(1)].into_iter().collect());
    let keyed = |a: &Value, b: &Value| map(&[(&tuple(a), &i(7)), (&tuple(b), &i(8))]);
    assert_eq!(norm(&[&keyed(lo, hi)]), norm(&[&keyed(hi, lo)]));
    let nested = |h: [&Value; 6]| {
        map(&[
            (h[0], &map(&[(h[1], &i(1)), (h[2], &i(2))])),
            (h[3], &map(&[(h[4], &i(1)), (h[5], &i(3))])),
        ])
    };
    let up = nested([&hs[0], &hs[1], &hs[2], &hs[3], &hs[4], &hs[5]]);
    let down = nested([&hs[5], &hs[4], &hs[3], &hs[2], &hs[1], &hs[0]]);
    assert_eq!(norm(&[&up]), norm(&[&down]));
}

#[test]
fn first_difference_classification() {
    let a = tr(vec![vec![(0, 1), (1, 2)]]);
    assert_eq!(a.first_difference(&a), None);
    // Value beats pacing when both differ at the same index.
    let b = tr(vec![vec![(0, 1), (2, 3)]]);
    assert_eq!(a.first_difference(&b), Some(TraceDiff::ValueMismatch));
    let c = tr(vec![vec![(0, 1), (2, 2)]]);
    assert_eq!(a.first_difference(&c), Some(TraceDiff::Pacing));
    let d = tr(vec![vec![(0, 1)]]);
    assert_eq!(a.first_difference(&d), Some(TraceDiff::MissingFire));
    assert_eq!(d.first_difference(&a), Some(TraceDiff::ExtraFire));
    let e = tr(vec![vec![(0, 1), (1, 2)], vec![]]);
    assert_eq!(a.first_difference(&e), Some(TraceDiff::EpochCount));
    let mut f = a.clone();
    f.epochs[0].capped = true;
    assert_eq!(a.first_difference(&f), Some(TraceDiff::CapMismatch));
    // A difference in a common epoch wins over the epoch count.
    let g = tr(vec![vec![(0, 9), (1, 2)], vec![]]);
    assert_eq!(a.first_difference(&g), Some(TraceDiff::ValueMismatch));
}

#[test]
fn final_strength() {
    // Same settled value per epoch — pacing and intermediates
    // differ, finals agree.
    let a = tr(vec![vec![(0, 1), (1, 2), (2, 7)], vec![(0, 9)]]);
    let b = tr(vec![vec![(0, 2), (3, 7)], vec![(1, 9)]]);
    assert!(a.agrees_final(&b));
    assert!(!a.agrees_with(&b));
    assert_eq!(a.first_final_difference(&b), None);
    // A different settled value in epoch 1.
    let c = tr(vec![vec![(0, 7)], vec![(0, 8)]]);
    assert!(!a.agrees_final(&c));
    assert_eq!(a.first_final_difference(&c), Some(TraceDiff::FinalValue(1)));
    // Quiet-vs-fired epochs disagree at final strength.
    let d = tr(vec![vec![(0, 7)], vec![]]);
    assert!(!a.agrees_final(&d));
    assert_eq!(a.first_final_difference(&d), Some(TraceDiff::FinalValue(1)));
    // Epoch count still matters.
    let e = tr(vec![vec![(0, 7)]]);
    assert_eq!(a.first_final_difference(&e), Some(TraceDiff::EpochCount));
    // Any cap on either side falls back to EXACT agreement.
    let mut f = b.clone();
    f.epochs[0].capped = true;
    assert!(!a.agrees_final(&f));
    assert_eq!(a.first_final_difference(&f), a.first_difference(&f));
}

/// A fresh cell's id is a run's: two runs' errors naming their cells
/// alike compare equal, two naming them differently do not.
#[test]
fn fresh_cells_are_numbered_by_first_sight() {
    let a = "Array<'_6775: unbound> does not contain '_6775 or '_12";
    let b = "Array<'_6959: unbound> does not contain '_6959 or '_3";
    assert_eq!(fresh_cells(a), fresh_cells(b));
    assert_eq!(
        fresh_cells(a).as_deref(),
        Some("Array<'_cell0: unbound> does not contain '_cell0 or '_cell1")
    );
    assert_ne!(fresh_cells(a), fresh_cells("'_1 and '_2 and '_2"));
    assert_eq!(fresh_cells("'_ and 'a, no cell"), None);
    // a printed function reads a name a seq's lowering bound
    let c = "|x| x + #seqt4611686018427390981_y + #seqt4611686018427390981_y";
    let d = "|x| x + #seqt4611686018427391205_y + #seqt4611686018427391205_y";
    assert_eq!(fresh_cells(c), fresh_cells(d));
    assert_eq!(fresh_cells(c).as_deref(), Some("|x| x + #seqt0_y + #seqt0_y"));
    assert_ne!(fresh_cells(c), fresh_cells("|x| x + #seqt1_y + #seqt2_y"));
    assert_eq!(fresh_cells("# a header #tag and it's"), None);
    // user text with plain `#N` or hex colors is untouched
    for user in ["item #1", "item #2", "row #7", "#ff0000", "#ff0001", "#1", "#2"] {
        assert_eq!(fresh_cells(user), None, "must keep user string {user:?}");
    }
    assert_eq!(fresh_cells("<abstract#12>"), Some("<abstract#0>".into()));
    assert_eq!(fresh_cells("#do3.5~9fa2::#sel7.1.2~9fa2"), Some("#do0::#sel1".into()));
}

/// Plain `#N` map keys stay distinct and untouched, and distinct
/// compiler-minted names across separate strings stay distinct through
/// shared `RunIds`.
#[test]
fn trace_normalization_preserves_user_strings_and_tracks_minted_names_across_values() {
    let s = |t: &str| Value::String(ArcStr::from(t));
    let mut ids = RunIds::default();
    let user_map = Value::Map(
        [(s("#1"), Value::I64(10)), (s("#2"), Value::I64(20))].into_iter().collect(),
    );
    assert_eq!(normalize(&user_map, &mut ids), user_map);
    assert_ne!(normalize(&s("item #1"), &mut ids), normalize(&s("item #2"), &mut ids));
    assert_ne!(normalize(&s("#ff0000"), &mut ids), normalize(&s("#ff0001"), &mut ids));
    let minted_map = Value::Map(
        [
            (s("#seqt4611686018427390981_a"), Value::I64(1)),
            (s("#seqt4611686018427390982_a"), Value::I64(2)),
        ]
        .into_iter()
        .collect(),
    );
    let norm_map = normalize(&minted_map, &mut ids);
    let expected_map = Value::Map(
        [(s("#seqt0_a"), Value::I64(1)), (s("#seqt1_a"), Value::I64(2))]
            .into_iter()
            .collect(),
    );
    assert_eq!(norm_map, expected_map);
    // a later string naming the second id reuses its trace-wide index
    assert_eq!(normalize(&s("#seqt4611686018427390982_a"), &mut ids), s("#seqt1_a"));
}

/// At final strength an epoch's prints are a set: a print fired
/// once per cycle its async inputs landed in compares as one, and a
/// different text still differs.
#[test]
fn final_prints_are_a_set() {
    let printed = |lines: &[(u32, i64, &str)]| {
        let mut t = tr(vec![vec![(0, 7)]]);
        t.stdout = lines
            .iter()
            .map(|&(epoch, offset, text)| Printed { epoch, offset, text: text.into() })
            .collect();
        t
    };
    let once = printed(&[(0, 1, "hello\n")]);
    let twice = printed(&[(0, 2, "hello\n"), (0, 3, "hello\n")]);
    assert!(once.agrees_final(&twice));
    assert_eq!(once.first_final_difference(&twice), None);
    let other = printed(&[(0, 1, "hello\n"), (0, 1, "bye\n")]);
    assert!(!once.agrees_final(&other));
    assert_eq!(once.first_final_difference(&other), Some(TraceDiff::Stdout));
}

#[test]
fn trace_same_compares_abstracts_by_id_and_payload() {
    use graphix_compiler::{
        SourcePosition, TypSlice, abstract_value,
        env::Env,
        expr::{ModPath, Origin, Source, TypeDefBody},
        typ::{AbstractId, Type, TypeRef},
    };
    use netidx_value::Typ;
    use triomphe::Arc;

    let id = AbstractId::of(&ModPath::from(["test"]), "Box");
    let other_id = AbstractId::of(&ModPath::from(["test"]), "Other");
    let make_val = |id: AbstractId, scope_str: &str, body: Type, payload: Value| {
        let mut env = Env::default();
        let scope = ModPath::from([scope_str]);
        let ori = Arc::new(Origin::new(None, Source::Unspecified, ArcStr::new()));
        let pos = SourcePosition { line: 1, column: 1 };
        let _ = env
            .deftype(
                &scope,
                "Q",
                Arc::from_iter([]),
                &TypeDefBody::Alias(body),
                true,
                None,
                pos,
                pos,
                ori,
            )
            .unwrap();
        let tr = TypeRef::new(
            scope.clone(),
            ModPath::from(["Q"]),
            TypSlice::from_iter([]),
            None,
            None,
        );
        assert!(tr.resolve_in(&env).is_some());
        let params = TypSlice::from_iter([Type::Ref(tr.into())]);
        let v = abstract_value::wrap(id, ArcStr::from("Box"), params, payload);
        assert_eq!(v, v);
        v
    };
    let a = make_val(id, "#do1.1~aaaa", Type::Primitive(Typ::I64.into()), Value::I64(7));
    let b = make_val(id, "#do1.1~bbbb", Type::Primitive(Typ::I64.into()), Value::I64(7));
    assert_eq!(a, b);
    assert!(same(&a, &b));

    let c =
        make_val(id, "#do1.1~cccc", Type::Primitive(Typ::String.into()), Value::I64(7));
    assert_eq!(a, c);
    assert!(same(&a, &c));

    let diff_payload =
        make_val(id, "#do1.1~dddd", Type::Primitive(Typ::I64.into()), Value::I64(8));
    assert_ne!(a, diff_payload);
    assert!(!same(&a, &diff_payload));

    let diff_id = make_val(
        other_id,
        "#do1.1~eeee",
        Type::Primitive(Typ::I64.into()),
        Value::I64(7),
    );
    assert_ne!(a, diff_id);
    assert!(!same(&a, &diff_id));
}

#[tokio::test]
async fn persistent_rt_abstract_params_agree_across_load_generations() {
    use crate::{Mode, Outcome, PersistentRt, Route, Strength, Subject};
    use std::time::Duration;

    let prior = Subject::parse("1", "prior").unwrap();
    let subject = Subject::parse(
        r#"{ type B<'p> = Abstract<'p>; type Q<'b> = Array<'b>; type P<'a> = [Q<i64>, Q<'a>]; let mk = |x: 'a| -> [null, P<'a>] [{ let tm_f = |#tm_d = (x), tm_x: i64| tm_d; tm_f(0) }]; let t = false; let mut b = B(1); b <- B({ let tm_f = |tm_a: i64| { let tm_g = |tm_b: i64| (mk(math::e)); tm_g(0) }; tm_f(0) }); b }"#,
        "subject",
    )
    .unwrap();
    let timeout = Duration::from_secs(10);
    let mut interp =
        PersistentRt::start(Mode::Interp, false, None, timeout).await.unwrap();
    let mut jit = PersistentRt::start(Mode::Jit, false, None, timeout).await.unwrap();
    // Advance JIT's load counter ahead of interp (as a round-2 stabilization retry does).
    let (_, _, ok) = jit.run_subject(&prior, Route::InLanguage, timeout).await;
    assert!(ok);
    let ((oa, _, _), (ob, _, _)) = tokio::join!(
        interp.run_subject(&subject, Route::InLanguage, timeout),
        jit.run_subject(&subject, Route::InLanguage, timeout),
    );
    interp.shutdown().await;
    jit.shutdown().await;
    assert!(matches!(oa, Outcome::Trace(_)), "expected interp Trace, got {oa:?}");
    assert!(matches!(ob, Outcome::Trace(_)), "expected jit Trace, got {ob:?}");
    assert!(oa.agrees_at(&ob, Strength::Exact), "diverged: interp={oa:?} vs jit={ob:?}");
}

#[tokio::test]
async fn persistent_rt_scheme_slot_addrs_do_not_collide_after_drop() {
    use crate::{Mode, Outcome, PersistentRt, Route, Strength, Subject};
    use std::time::Duration;

    let cases = [
        (
            r#"{ let t = [(1, { let tm_f = |#tm_d = (2), tm_x: i64| tm_d; tm_f(0) })]; t[0]$ }"#,
            r#"{ let g = |a: ('x, 'y), b: ('x, 'y), c: ('x, 'y)| ({ let tm_f = |tm_x: i64| ({ let tm_f = |tm_a: i64| { let tm_g = |tm_b: i64| { let tm_f = |tm_x: i64| ((a)); tm_f(0) }; ({ let tm_f = |tm_x| ({ let tm_f = |#tm_d = (tm_g), tm_x: i64| tm_d; tm_f(0) }); tm_f(0) })(0) }; tm_f(0) }); tm_f(0) }, b, c); let i: [i64, f64] = 1; ({ let tm_f = |tm_a: i64| { let tm_g = |tm_b: i64| ({ let tm_f = |#tm_d = ({ let tm_f = |tm_a: i64| { let tm_g = |tm_b: i64| (g); tm_g(0) }; tm_f({ let tm_f = |#tm_d = (2), tm_x: i64| tm_x; tm_f(0) }) }), tm_x: i64| tm_d; tm_f(0) }); tm_g(0) }; ({ let tm_f = |tm_x: i64| (tm_f); tm_f(0) })(0) })((1, 1), (i, 2), (3, i)) }"#,
        ),
        (
            r#"{ let first = |rows: [null, Array<'a>]| -> [null, 'a] { let tm_f = |tm_x: i64| (select rows { null as _ => null, [a, ..] => { let tm_f = |tm_a: i64| { let tm_g = |tm_b: i64| ({ let tm_f = |tm_x: i64| ({ let tm_f = |tm_x: i64| (a); { let tm_f = |#tm_d = (tm_f(0)), tm_x| tm_d; tm_f(0) } }); tm_f(0) }); tm_g(0) }; tm_f(0) }, _ => null }); tm_f(0) }; { let tm_f = |tm_x: i64| (select ({ let tm_f = |tm_x| ({ let tm_f = |#tm_d = (first), tm_x: i64| tm_d; tm_f(-9223372036854775808) }); tm_f(0) })([{ let tm_f = { let tm_f = |tm_x: i64| (|tm_a: i64| { let tm_g = |tm_b: i64| (1); tm_g(0) }); tm_f(0) }; tm_f(0) }, { let tm_f = |#tm_d = (datetime:"2024-11-05 00:00:00 UTC"), tm_x: i64| tm_x; tm_f(0) }]) { null as _ => 0, v => { let tm_f = |#tm_d = (v), tm_x: i64| tm_d; tm_f(0) } }); tm_f(0) } }"#,
            r#"{ let first = |rows: [null, Array<'a>]| -> [null, 'a] { let tm_f = |tm_x: i64| (select { let tm_f = |tm_a: i64| { let tm_g = |tm_b: i64| (rows); tm_g(0) }; tm_f(0) } { null as _ => null, [a, ..] => a, _ => null }); tm_f(-1) }; select ({ let tm_f = |tm_x: i64| { let tm_f = |tm_a: i64| { let tm_g = |tm_b: i64| (({ let tm_f = |#tm_d = (first), tm_x: i64| tm_d; { let tm_f = |tm_x: i64| (tm_f(0)); tm_f(0) } })); tm_g(0) }; tm_f(0) }; tm_f(0) })([{ let tm_f = { let tm_f = |tm_x: i64| (|tm_a: i64| { let tm_g = |tm_b: i64| (1); tm_g(0) }); { let tm_f = |tm_x: i64| (tm_f(0)); tm_f(0) } }; tm_f(0) }, { let tm_f = |#tm_d = (datetime:"2024-11-05 00:00:00 UTC"), tm_x| { let tm_f = |tm_x: i64| (tm_x); tm_f(0) }; tm_f(0) }]) { null as _ => 0, v => v } }"#,
        ),
    ];
    let timeout = Duration::from_secs(10);
    let mut interp =
        PersistentRt::start(Mode::Interp, false, None, timeout).await.unwrap();
    let mut jit = PersistentRt::start(Mode::Jit, false, None, timeout).await.unwrap();
    let mut jit_par =
        PersistentRt::start(Mode::JitPar, false, None, timeout).await.unwrap();
    for (ci, (prior_src, subj_src)) in cases.iter().enumerate() {
        let prior = Subject::parse(prior_src, "prior").unwrap();
        let subject = Subject::parse(subj_src, "subject").unwrap();
        let (expected, _, ok) =
            interp.run_subject(&subject, Route::InLanguage, timeout).await;
        assert!(ok, "case {ci} interp failed");
        assert!(matches!(expected, Outcome::Trace(_)), "case {ci}: {expected:?}");
        for round in 0..16 {
            if round % 2 == 0 {
                let (_, _, ok_j) =
                    jit.run_subject(&prior, Route::InLanguage, timeout).await;
                let (_, _, ok_p) =
                    jit_par.run_subject(&prior, Route::InLanguage, timeout).await;
                assert!(ok_j && ok_p, "case {ci} round {round} prior failed");
            }
            let (oj, _, ok_j) =
                jit.run_subject(&subject, Route::InLanguage, timeout).await;
            let (op, _, ok_p) =
                jit_par.run_subject(&subject, Route::InLanguage, timeout).await;
            assert!(ok_j && ok_p, "case {ci} round {round} subject failed");
            assert!(
                expected.agrees_at(&oj, Strength::Exact),
                "case {ci} round {round} jit diverged: expected={expected:?} got={oj:?}"
            );
            assert!(
                expected.agrees_at(&op, Strength::Exact),
                "case {ci} round {round} jit_par diverged: expected={expected:?} got={op:?}"
            );
        }
    }
    interp.shutdown().await;
    jit.shutdown().await;
    jit_par.shutdown().await;
}
