use super::super::{Solving, Use};
use super::{Arm, FALSE, Pat, TRUE};
use crate::{
    Gc, GcSlice, LambdaId,
    env::Env,
    typ::{
        TVar, Type,
        cast::tests::{parsed, typed},
        tvar::{AtLevel, Level},
    },
};
use ahash::AHashMap;
use arcstr::ArcStr;
use compact_str::format_compact;
use netidx_value::Value;
use std::time::Instant;

fn var(name: &str) -> (TVar, Type) {
    let _at = AtLevel::enter(Level::TOP);
    let tv = TVar::empty_named(ArcStr::from(name));
    (tv.clone(), Type::TVar(tv))
}

fn var_at(name: &str, depth: u32) -> (TVar, Type) {
    let _at = AtLevel::enter(Level::Def { depth, owner: LambdaId::new() });
    let tv = TVar::empty_named(ArcStr::from(name));
    (tv.clone(), Type::TVar(tv))
}

fn over(env: &Env, t: &str, vars: &[(&str, &Type)]) -> Type {
    let known = vars.iter().map(|(n, t)| (ArcStr::from(*n), (*t).clone()));
    parsed(env, t).replace_tvars(&AHashMap::from_iter(known))
}

fn shown(ts: &[Type]) -> Vec<String> {
    ts.iter().map(|t| t.to_string()).collect()
}

#[test]
fn map_test_covers_map_holding_declared_tvar() {
    let (env, _) = typed(&[], "null");
    for (scrut_spec, map_test_spec, expected_map) in [
        ("[Map<string, 'a>, Array<'a>]", "Map<string, 'u>", "Map<string, 'a>"),
        ("[Map<string, 'a>, Array<'a>]", "Map<'k, 'v>", "Map<string, 'a>"),
        ("[Map<Any, 'a>, Array<'a>]", "Map<Any, 'v>", "Map<Any, 'a>"),
    ] {
        let mut s = Solving::default();
        let (a_decl, ta) = var_at("a", 1);
        let _gate = a_decl.open_rigid();
        let (arr_bind, _) = var_at("arr", 1);
        let (map_bind, _) = var_at("m", 1);
        let (_, tu) = var_at("u", 1);
        let (_, tk) = var_at("k", 1);
        let (_, tv) = var_at("v", 1);
        let arr_pat = s
            .tested(
                &env,
                &over(&env, "Array<'u>", &[("u", &tu)]),
                Pat::Any(Some(arr_bind.clone())),
                TVar::default(),
            )
            .unwrap();
        let map_pat = s
            .tested(
                &env,
                &over(&env, map_test_spec, &[("u", &tu), ("k", &tk), ("v", &tv)]),
                Pat::Any(Some(map_bind.clone())),
                TVar::default(),
            )
            .unwrap();
        let id = s.select(
            vec![
                Arm { pat: arr_pat, guarded: false },
                Arm { pat: map_pat, guarded: false },
            ],
            ArcStr::from("here"),
        );
        let scrut = over(&env, scrut_spec, &[("a", &ta)]);
        assert!(
            s.watch(&env, &scrut, Use::Select(id)).is_ok(),
            "expected {map_test_spec} to cover {scrut_spec}"
        );
        assert_eq!(shown(&arr_bind.cell_lower()), ["Array<'a>"]);
        assert_eq!(shown(&map_bind.cell_lower()), [expected_map]);
        assert!(s.finish(&env).is_ok());
    }

    // A mismatched key type or concrete value type over an unbounded declared
    // variable must still be refused.
    for bad_test in ["Map<i64, 'u>", "Map<string, i64>"] {
        let mut s = Solving::default();
        let (a_decl, ta) = var_at("a", 1);
        let _gate = a_decl.open_rigid();
        let (_, tu) = var_at("u", 1);
        let arr_pat = s
            .tested(
                &env,
                &over(&env, "Array<'u>", &[("u", &tu)]),
                Pat::Any(None),
                TVar::default(),
            )
            .unwrap();
        let map_pat = s
            .tested(
                &env,
                &over(&env, bad_test, &[("u", &tu)]),
                Pat::Any(None),
                TVar::default(),
            )
            .unwrap();
        let id = s.select(
            vec![
                Arm { pat: arr_pat, guarded: false },
                Arm { pat: map_pat, guarded: false },
            ],
            ArcStr::from("here"),
        );
        let scrut = over(&env, "[Map<string, 'a>, Array<'a>]", &[("a", &ta)]);
        let err = s.watch(&env, &scrut, Use::Select(id)).unwrap_err();
        assert!(
            err.to_string().contains("missing match cases"),
            "expected missing match cases for {bad_test}, got {err}"
        );
    }
}

#[test]
fn residue_with_open_cell_waits_for_fixing_before_refusal() {
    let (env, _) = typed(&[], "null");
    let tuple_arm = |lit: &str| {
        let (b, _) = var("b");
        Arm {
            pat: Pat::Tuple(
                None,
                vec![Pat::Lit(parsed(&env, lit), false), Pat::Any(Some(b))],
            ),
            guarded: false,
        }
    };

    // `let p = never(); select (1, p) { (1, b) => 1 }` agrees with `(1, never())`.
    let mut s = Solving::default();
    let (p, tp) = var("p");
    s.track(&p);
    let id = s.select(vec![tuple_arm("i64")], ArcStr::from("here"));
    let scrut = over(&env, "(i64, 'p)", &[("p", &tp)]);
    assert!(s.watch(&env, &scrut, Use::Select(id)).is_ok());
    assert!(s.finish(&env).is_ok());
    assert_eq!(p.binding(), Some(Type::Bottom));

    // When `p` receives `i64`, the residue is refused with the fixed type.
    let mut s = Solving::default();
    let (p, tp) = var("p");
    s.track(&p);
    let id = s.select(vec![tuple_arm("i64")], ArcStr::from("here"));
    let scrut = over(&env, "(i64, 'p)", &[("p", &tp)]);
    assert!(s.watch(&env, &scrut, Use::Select(id)).is_ok());
    assert!(s.constrain(&env, &parsed(&env, "i64"), &tp).is_ok());
    let err = s.finish(&env).unwrap_err().to_string();
    assert!(
        err.contains("missing match cases: nothing matches (i64, i64)"),
        "unexpected error: {err}"
    );

    // When `p` is fixed to bottom but the first component mismatches the arm's shape,
    // `select_shape` still refuses.
    let mut s = Solving::default();
    let (p, tp) = var("p");
    s.track(&p);
    let id = s.select(vec![tuple_arm("string")], ArcStr::from("here"));
    let scrut = over(&env, "(i64, 'p)", &[("p", &tp)]);
    assert!(s.watch(&env, &scrut, Use::Select(id)).is_ok());
    let err = s.finish(&env).unwrap_err().to_string();
    assert!(err.contains("missing match cases"), "unexpected error: {err}");

    // A rigid variable in the residue is refused immediately without waiting.
    let mut s = Solving::default();
    let (a, ta) = var_at("a", 1);
    let _gate = a.open_rigid();
    let id = s.select(vec![tuple_arm("i64")], ArcStr::from("here"));
    let scrut = over(&env, "(i64, 'a)", &[("a", &ta)]);
    let err = s.watch(&env, &scrut, Use::Select(id)).unwrap_err().to_string();
    assert!(err.contains("missing match cases"), "unexpected error: {err}");

    // A quantified cell in a residue never spins in `select_waiting`.
    let mut s = Solving::default();
    let (q, tq) = var_at("q", 1);
    q.generalize();
    let id = s.select(vec![tuple_arm("i64")], ArcStr::from("here"));
    let scrut = over(&env, "(i64, 'q)", &[("q", &tq)]);
    assert!(s.watch(&env, &scrut, Use::Select(id)).is_ok());
    assert!(s.finish(&env).is_ok());
}

#[test]
fn dead_arms_checks_structural_covers_on_judged_selects() {
    let (env, _) = typed(&[], "null");

    // `Array<i64> as [a, ..]` followed by `Array<i64> as [b, ..]` over
    // `Array<[i64, bool]>` is refused even though `reach` still holds the union.
    let mut s = Solving::default();
    let (a, _) = var("a");
    let (b, _) = var("b");
    let arms = vec![
        Arm {
            pat: Pat::Test(
                parsed(&env, "Array<i64>"),
                Box::new(Pat::Elems {
                    all: None,
                    list: false,
                    elems: vec![Pat::Any(Some(a))],
                    open: Some(None),
                }),
            ),
            guarded: false,
        },
        Arm {
            pat: Pat::Test(
                parsed(&env, "Array<i64>"),
                Box::new(Pat::Elems {
                    all: None,
                    list: false,
                    elems: vec![Pat::Any(Some(b))],
                    open: Some(None),
                }),
            ),
            guarded: false,
        },
        Arm { pat: Pat::Any(None), guarded: false },
    ];
    let id = s.select(arms, ArcStr::from("here"));
    assert!(s.watch(&env, &parsed(&env, "Array<[i64, bool]>"), Use::Select(id)).is_ok());
    let err = s.finish(&env).unwrap_err().to_string();
    assert!(err.contains("will never match"), "unexpected error: {err}");

    // `[a, ..]` covers `[a, b]` on a judged select.
    let mut s = Solving::default();
    let arms = vec![
        Arm {
            pat: Pat::Elems {
                all: None,
                list: false,
                elems: vec![Pat::Any(None)],
                open: Some(None),
            },
            guarded: false,
        },
        Arm {
            pat: Pat::Elems {
                all: None,
                list: false,
                elems: vec![Pat::Any(None), Pat::Any(None)],
                open: None,
            },
            guarded: false,
        },
        Arm { pat: Pat::Any(None), guarded: false },
    ];
    let id = s.select(arms, ArcStr::from("here"));
    assert!(s.watch(&env, &parsed(&env, "Array<i64>"), Use::Select(id)).is_ok());
    let err = s.finish(&env).unwrap_err().to_string();
    assert!(err.contains("will never match"), "unexpected error: {err}");

    // `bool as true` followed by `true` (and reverse) are both refused.
    for reverse in [false, true] {
        let mut s = Solving::default();
        let plain = Arm { pat: Pat::Variant(None, TRUE, vec![]), guarded: false };
        let tested = Arm {
            pat: Pat::Test(
                parsed(&env, "bool"),
                Box::new(Pat::Variant(None, TRUE, vec![])),
            ),
            guarded: false,
        };
        let rest = Arm { pat: Pat::Variant(None, FALSE, vec![]), guarded: false };
        let arms =
            if reverse { vec![plain, tested, rest] } else { vec![tested, plain, rest] };
        let id = s.select(arms, ArcStr::from("here"));
        assert!(s.watch(&env, &parsed(&env, "bool"), Use::Select(id)).is_ok());
        let err = s.finish(&env).unwrap_err().to_string();
        assert!(err.contains("will never match"), "unexpected error: {err}");
    }

    // Open slice with non-wildcard element does not cover another open slice
    // (`[1, ..]` vs `[.., 1]` share `Pat::Elems`), and distinct non-null
    // literals remain accepted.
    let mut s = Solving::default();
    let arms = vec![
        Arm {
            pat: Pat::Elems {
                all: None,
                list: false,
                elems: vec![Pat::Lit(parsed(&env, "i64"), false)],
                open: Some(None),
            },
            guarded: false,
        },
        Arm {
            pat: Pat::Elems {
                all: None,
                list: false,
                elems: vec![Pat::Lit(parsed(&env, "i64"), false)],
                open: Some(None),
            },
            guarded: false,
        },
        Arm { pat: Pat::Any(None), guarded: false },
    ];
    let id = s.select(arms, ArcStr::from("here"));
    assert!(s.watch(&env, &parsed(&env, "Array<i64>"), Use::Select(id)).is_ok());
    assert!(s.finish(&env).is_ok());
}

#[test]
fn many_arms_scale_linearly_for_variants_and_literals() {
    let (env, _) = typed(&[], "null");
    let n = 600usize;

    // 600-tag variant union with one arm per tag.
    let members: Vec<Type> = (0..n)
        .map(|i| {
            let tag = format_compact!("`V{i}");
            Type::Variant(
                ArcStr::from(tag.as_str()),
                GcSlice::from_iter([parsed(&env, "i64")]),
                Default::default(),
            )
        })
        .collect();
    let scrut = Type::flatten_set(members);
    let arms: Vec<Arm> = (0..n)
        .map(|i| {
            let tag = format_compact!("`V{i}");
            let (x, _) = var("x");
            let (w, _) = var("w");
            Arm {
                pat: Pat::Whole(
                    w,
                    Box::new(Pat::Variant(
                        None,
                        ArcStr::from(tag.as_str()),
                        vec![Pat::Any(Some(x))],
                    )),
                ),
                guarded: false,
            }
        })
        .collect();
    let start = Instant::now();
    let mut s = Solving::default();
    let id = s.select(arms, ArcStr::from("here"));
    assert!(s.watch(&env, &scrut, Use::Select(id)).is_ok());
    assert!(s.finish(&env).is_ok());
    assert!(
        start.elapsed().as_secs_f64() < 2.0,
        "600-variant select took {:?}",
        start.elapsed()
    );

    // 1000 literal arms plus catch-all.
    let m = 1000usize;
    let i64_ty = parsed(&env, "i64");
    let mut arms: Vec<Arm> = (0..m)
        .map(|_| {
            let (w, _) = var("w");
            Arm {
                pat: Pat::Whole(w, Box::new(Pat::Lit(i64_ty.clone(), false))),
                guarded: false,
            }
        })
        .collect();
    arms.push(Arm { pat: Pat::Any(None), guarded: false });
    let start = Instant::now();
    let mut s = Solving::default();
    let id = s.select(arms, ArcStr::from("here"));
    assert!(s.watch(&env, &i64_ty, Use::Select(id)).is_ok());
    assert!(s.finish(&env).is_ok());
    assert!(
        start.elapsed().as_secs_f64() < 2.0,
        "1000-literal select took {:?}",
        start.elapsed()
    );
}

#[test]
fn nested_tuple_over_recursive_union_routes_linearly() {
    let nested_pat = |depth: usize, leaf: TVar| -> Pat {
        let mut p = Pat::Any(Some(leaf));
        for _ in 0..depth {
            p = Pat::Tuple(None, vec![p, Pat::Any(None)]);
        }
        p
    };

    // Recursive union with two tuple members at every level: D=22 must be fast.
    let (env, _) = typed(&[("T", "[(T, i64), ([T, null], string), null]")], "null");
    let mut s = Solving::default();
    let (v, _) = var("v");
    let (w, _) = var("w");
    let arms = vec![
        Arm { pat: nested_pat(22, v.clone()), guarded: true },
        Arm { pat: nested_pat(22, w.clone()), guarded: false },
        Arm { pat: Pat::Any(None), guarded: false },
    ];
    let start = Instant::now();
    let id = s.select(arms, ArcStr::from("here"));
    assert!(s.watch(&env, &parsed(&env, "T"), Use::Select(id)).is_ok());
    assert!(s.finish(&env).is_ok());
    assert!(!v.cell_lower().is_empty());
    assert!(!w.cell_lower().is_empty());
    assert!(
        start.elapsed().as_secs_f64() < 2.0,
        "D=22 recursive union select took {:?}",
        start.elapsed()
    );

    // Mutually recursive unions at D=22.
    let (env, _) = typed(
        &[("T", "[(T, i64), (U, string)]"), ("U", "[(T, bool), (U, f64)]")],
        "null",
    );
    let mut s = Solving::default();
    let (v, _) = var("v");
    let start = Instant::now();
    let id = s.select(
        vec![Arm { pat: nested_pat(22, v.clone()), guarded: false }],
        ArcStr::from("here"),
    );
    assert!(s.watch(&env, &parsed(&env, "T"), Use::Select(id)).is_ok());
    assert!(s.finish(&env).is_ok());
    assert!(!v.cell_lower().is_empty());
    assert!(
        start.elapsed().as_secs_f64() < 2.0,
        "D=22 mutually recursive select took {:?}",
        start.elapsed()
    );

    // Generic recursive union over a rigid type variable at D=20.
    let (env, _) =
        typed(&[("T<'a>", "[(T<'a>, i64), ([T<'a>, null], string), null]")], "null");
    let mut s = Solving::default();
    let (a_decl, ta) = var_at("a", 1);
    let _gate = a_decl.open_rigid();
    let (v, _) = var_at("v", 1);
    let start = Instant::now();
    let id = s.select(
        vec![
            Arm { pat: nested_pat(20, v.clone()), guarded: false },
            Arm { pat: Pat::Any(None), guarded: false },
        ],
        ArcStr::from("here"),
    );
    let scrut = over(&env, "T<'a>", &[("a", &ta)]);
    assert!(s.watch(&env, &scrut, Use::Select(id)).is_ok());
    assert!(s.finish(&env).is_ok());
    assert!(!v.cell_lower().is_empty());
    assert!(
        start.elapsed().as_secs_f64() < 2.0,
        "D=20 generic recursive select took {:?}",
        start.elapsed()
    );
}

#[test]
fn route_memo_keeps_distinct_unbound_tvars_apart() {
    let (env, _) = typed(&[], "null");
    let mut s = Solving::default();
    let (a, ta) = var_at("a", 1);
    let (b, tb) = var_at("b", 1);
    let _ga = a.open_rigid();
    let _gb = b.open_rigid();
    let (elem, _) = var_at("elem", 1);
    let arms = vec![
        Arm {
            pat: Pat::Elems {
                all: None,
                list: false,
                elems: vec![Pat::Any(Some(elem.clone()))],
                open: None,
            },
            guarded: false,
        },
        Arm { pat: Pat::Any(None), guarded: false },
    ];
    let id = s.select(arms, ArcStr::from("here"));
    let scrut = over(&env, "[Array<'a>, Array<'b>]", &[("a", &ta), ("b", &tb)]);
    assert!(s.watch(&env, &scrut, Use::Select(id)).is_ok());
    let bound = shown(&elem.cell_lower()).join(",");
    assert!(
        bound.contains("'a") && bound.contains("'b"),
        "expected both 'a and 'b in elem binding, got {bound}"
    );
    assert!(s.finish(&env).is_ok());
}

#[test]
fn literal_values_and_directed_slices_coverage_and_routing() {
    let (env, _) = typed(&[], "null");
    let i64_ty = parsed(&env, "i64");
    let u64_ty = parsed(&env, "u64");
    let arr_i64 = parsed(&env, "Array<i64>");
    let lit_i = |n: i64| Pat::LitVal(i64_ty.clone(), Value::I64(n));

    // Repeated literal value is refused; distinct literal values and
    // distinct primitive types with the same numeric value stay accepted.
    let mut s = Solving::default();
    let id = s.select(
        vec![
            Arm { pat: lit_i(1), guarded: false },
            Arm { pat: lit_i(1), guarded: false },
            Arm { pat: Pat::Any(None), guarded: false },
        ],
        ArcStr::from("here"),
    );
    assert!(s.watch(&env, &i64_ty, Use::Select(id)).is_ok());
    assert!(s.finish(&env).unwrap_err().to_string().contains("will never match"));

    // Repeated literal across written and inferred tests (`A(1) vs `A(i64) as `A(1)).
    for reverse in [false, true] {
        let mut s = Solving::default();
        let plain = Arm {
            pat: Pat::Variant(None, ArcStr::from("A"), vec![lit_i(1)]),
            guarded: false,
        };
        let tested = Arm {
            pat: Pat::Test(
                parsed(&env, "`A(i64)"),
                Box::new(Pat::Variant(None, ArcStr::from("A"), vec![lit_i(1)])),
            ),
            guarded: false,
        };
        let rest = Arm { pat: Pat::Any(None), guarded: false };
        let arms =
            if reverse { vec![plain, tested, rest] } else { vec![tested, plain, rest] };
        let id = s.select(arms, ArcStr::from("here"));
        assert!(s.watch(&env, &parsed(&env, "`A(i64)"), Use::Select(id)).is_ok());
        assert!(s.finish(&env).unwrap_err().to_string().contains("will never match"));
    }

    // Distinct literals and distinct types (`1i64` vs `1u64`) stay accepted.
    let mut s = Solving::default();
    let id = s.select(
        vec![
            Arm { pat: lit_i(1), guarded: false },
            Arm { pat: lit_i(2), guarded: false },
            Arm { pat: Pat::LitVal(u64_ty.clone(), Value::U64(1)), guarded: false },
            Arm { pat: Pat::Any(None), guarded: false },
        ],
        ArcStr::from("here"),
    );
    assert!(s.watch(&env, &parsed(&env, "[i64, u64]"), Use::Select(id)).is_ok());
    assert!(s.finish(&env).is_ok());

    // Prefix `[1, ..]` covers `[1, 2, ..]` and `[1, 2]`, NOT `[.., 1]`.
    for (a0, a1, should_fail) in [
        (
            Pat::ElemsPrefix {
                all: None,
                list: false,
                elems: vec![lit_i(1)],
                tail: None,
            },
            Pat::ElemsPrefix {
                all: None,
                list: false,
                elems: vec![lit_i(1), lit_i(2)],
                tail: None,
            },
            true,
        ),
        (
            Pat::ElemsPrefix {
                all: None,
                list: false,
                elems: vec![lit_i(1)],
                tail: None,
            },
            Pat::Elems {
                all: None,
                list: false,
                elems: vec![lit_i(1), lit_i(2)],
                open: None,
            },
            true,
        ),
        (
            Pat::ElemsSuffix {
                all: None,
                list: false,
                head: None,
                elems: vec![lit_i(2)],
            },
            Pat::ElemsSuffix {
                all: None,
                list: false,
                head: None,
                elems: vec![lit_i(1), lit_i(2)],
            },
            true,
        ),
        (
            Pat::ElemsSuffix {
                all: None,
                list: false,
                head: None,
                elems: vec![lit_i(2)],
            },
            Pat::Elems {
                all: None,
                list: false,
                elems: vec![lit_i(1), lit_i(2)],
                open: None,
            },
            true,
        ),
        (
            Pat::ElemsPrefix {
                all: None,
                list: false,
                elems: vec![lit_i(1)],
                tail: None,
            },
            Pat::ElemsSuffix {
                all: None,
                list: false,
                head: None,
                elems: vec![lit_i(1)],
            },
            false,
        ),
        (
            Pat::ElemsSuffix {
                all: None,
                list: false,
                head: None,
                elems: vec![lit_i(1)],
            },
            Pat::ElemsPrefix {
                all: None,
                list: false,
                elems: vec![lit_i(1)],
                tail: None,
            },
            false,
        ),
        (
            Pat::ElemsPrefix {
                all: None,
                list: false,
                elems: vec![Pat::Any(None)],
                tail: None,
            },
            Pat::ElemsSuffix {
                all: None,
                list: false,
                head: None,
                elems: vec![lit_i(1)],
            },
            true,
        ),
    ] {
        let mut s = Solving::default();
        let id = s.select(
            vec![
                Arm { pat: a0, guarded: false },
                Arm { pat: a1, guarded: false },
                Arm { pat: Pat::Any(None), guarded: false },
            ],
            ArcStr::from("here"),
        );
        assert!(s.watch(&env, &arr_i64, Use::Select(id)).is_ok());
        let res = s.finish(&env);
        if should_fail {
            assert!(
                res.unwrap_err().to_string().contains("will never match"),
                "expected dead arm refusal"
            );
        } else {
            assert!(res.is_ok(), "unexpected refusal: {:?}", res.unwrap_err());
        }
    }

    // Suffix routing against `elems_left`: after `[`A, `A]` leaves
    // `(`A, `B) | (`B, `A) | (`B, `B)`, `[.., `A]` takes `(`B, `A)` and
    // `[`B, `A]` after it is unreachable while `[`A, `B]` remains live.
    let arr_ab = parsed(&env, "Array<[`A, `B]>");
    let a = || Pat::Variant(None, ArcStr::from("A"), vec![]);
    let b = || Pat::Variant(None, ArcStr::from("B"), vec![]);
    let mut s = Solving::default();
    let id = s.select(
        vec![
            Arm {
                pat: Pat::Elems {
                    all: None,
                    list: false,
                    elems: vec![a(), a()],
                    open: None,
                },
                guarded: false,
            },
            Arm {
                pat: Pat::ElemsSuffix {
                    all: None,
                    list: false,
                    head: None,
                    elems: vec![a()],
                },
                guarded: false,
            },
            Arm {
                pat: Pat::Elems {
                    all: None,
                    list: false,
                    elems: vec![b(), a()],
                    open: None,
                },
                guarded: false,
            },
            Arm { pat: Pat::Any(None), guarded: false },
        ],
        ArcStr::from("here"),
    );
    assert!(s.watch(&env, &arr_ab, Use::Select(id)).is_ok());
    assert!(s.finish(&env).unwrap_err().to_string().contains("will never match"));

    // 1000 distinct `Pat::LitVal` arms stay linear.
    let mut arms: Vec<Arm> = (0..1000i64)
        .map(|n| {
            let (w, _) = var("w");
            Arm { pat: Pat::Whole(w, Box::new(lit_i(n))), guarded: false }
        })
        .collect();
    arms.push(Arm { pat: Pat::Any(None), guarded: false });
    let start = Instant::now();
    let mut s = Solving::default();
    let id = s.select(arms, ArcStr::from("here"));
    assert!(s.watch(&env, &i64_ty, Use::Select(id)).is_ok());
    assert!(s.finish(&env).is_ok());
    assert!(
        start.elapsed().as_secs_f64() < 2.0,
        "1000 LitVal arms took {:?}",
        start.elapsed()
    );
}

#[test]
fn nested_slice_pattern_routing_is_linear() {
    use std::time::Instant;
    let (env, _) = typed(&[("A", "[Array<A>, i64]")], "null");
    let mut pat = Pat::LitVal(parsed(&env, "i64"), Value::I64(0));
    for _ in 0..100 {
        pat = Pat::Elems { all: None, list: false, elems: vec![pat], open: None };
    }
    let mut s = Solving::default();
    let id = s.select(
        vec![Arm { pat, guarded: false }, Arm { pat: Pat::Any(None), guarded: false }],
        ArcStr::from("here"),
    );
    let start = Instant::now();
    assert!(s.watch(&env, &parsed(&env, "A"), Use::Select(id)).is_ok());
    assert!(s.finish(&env).is_ok());
    assert!(
        start.elapsed().as_secs_f64() < 1.0,
        "depth-100 slicepat routing took {:?}",
        start.elapsed()
    );
}

#[test]
fn paired_keeps_untestable_form_across_recursive_typedefs() {
    // Mutually recursive &string vs &mut i64 collision keeps A/A2, never B2.
    let (env, _) = typed(
        &[
            ("A", "[`Node(A2), `Leaf]"),
            ("A2", "[`Node(A), `Ref(&string)]"),
            ("B", "[`Node(B2), `Leaf]"),
            ("B2", "[`Node(B), `Ref(&mut i64)]"),
        ],
        "null",
    );
    let s = Solving::default();
    let res = s.both(&env, true, &parsed(&env, "A"), &parsed(&env, "B"));
    let shown = format!("{res}");
    assert!(
        !shown.contains("B2") && !shown.contains("&mut"),
        "expected untestable &string collision to stay A/A2, got {shown}"
    );

    // Directly recursive Fn collision keeps A.
    let (env, _) = typed(
        &[
            ("F", "[`Node(F), `Fn(fn(i64) -> string)]"),
            ("G", "[`Node(G), `Fn(fn(string) -> i64)]"),
        ],
        "null",
    );
    let res = s.both(&env, true, &parsed(&env, "F"), &parsed(&env, "G"));
    let shown = format!("{res}");
    assert!(
        shown.contains("fn(i64) -> string") && !shown.contains("G"),
        "expected Fn collision to preserve F, got {shown}"
    );

    // Non-colliding recursive typedefs still narrow to the tested type.
    let (env, _) = typed(
        &[
            ("Val", "[`Node(Val), `Int(i64), `Str(string)]"),
            ("IntTree", "[`Node(IntTree), `Int(i64)]"),
        ],
        "null",
    );
    let res = s.both(&env, true, &parsed(&env, "Val"), &parsed(&env, "IntTree"));
    assert!(
        format!("{res}").contains("IntTree"),
        "expected clean recursive narrowing to IntTree, got {res}"
    );
}

#[test]
fn by_test_narrows_elems_marker_and_drops_empty_lengths() {
    use super::{elems, elems_left, left, nothing};
    let (env, _) = typed(&[], "null");
    let s = Solving::default();
    let arr = parsed(&env, "Array<[i64, string]>");
    let rem = elems(&arr, 1, parsed(&env, "(string)"));
    assert!(nothing(&s.by_test(&env, &rem, &parsed(&env, "Array<i64>"), true)));
    let kept = s.by_test(&env, &rem, &parsed(&env, "Array<i64>"), false);
    assert!(elems_left(&kept).is_some(), "expected #elems preserved, got {kept}");
    let taken_zero = left(&parsed(&env, "Array<string>"), 1, usize::MAX);
    assert!(nothing(&s.by_test(&env, &taken_zero, &parsed(&env, "Array<i64>"), true)));
}

#[test]
fn route_memo_distinguishes_same_named_distinct_typedefs() {
    use super::{Pat, nothing, route::RouteMemo};
    use crate::{Gc, expr::ModPath, typ::TypeRef};
    use arcstr::literal;
    use netidx_value::Typ;
    let mut env = Env::default();
    let root = ModPath::root();
    let m1 = ModPath::from(["m1"]);
    let m2 = ModPath::from(["m2"]);
    let pos = crate::SourcePosition::default();
    let ori = triomphe::Arc::new(crate::expr::Origin::default());
    env.deftype(
        &m1,
        "T",
        triomphe::Arc::from_iter([]),
        &crate::expr::TypeDefBody::Alias(Type::Primitive(Typ::Null.into())),
        true,
        None,
        pos,
        pos,
        ori.clone(),
    )
    .unwrap();
    env.deftype(
        &m2,
        "T",
        triomphe::Arc::from_iter([]),
        &crate::expr::TypeDefBody::Alias(Type::Primitive(Typ::String.into())),
        true,
        None,
        pos,
        pos,
        ori.clone(),
    )
    .unwrap();
    let mk_imp = |scope: &ModPath| crate::env::ImportEntry {
        scope: scope.clone(),
        name: "T".into(),
        keyword_anchored: false,
        pos,
        ori: ori.clone(),
        name_at: pos,
        used: triomphe::Arc::new(std::sync::atomic::AtomicBool::new(false)),
    };
    env.import(&root, "T", mk_imp(&m1), true).unwrap();
    let t_null = Type::Ref(Gc::new(TypeRef::synthetic(
        root.clone(),
        ModPath::from(["T"]),
        GcSlice::from_iter([]),
    )));
    t_null.seed_refs(&env);
    env.import(&root, "T", mk_imp(&m2), true).unwrap();
    let t_str = Type::Ref(Gc::new(TypeRef::synthetic(
        root.clone(),
        ModPath::from(["T"]),
        GcSlice::from_iter([]),
    )));
    t_str.seed_refs(&env);

    let a_pair = Type::Tuple(GcSlice::from_iter([
        Type::Variant(literal!("A"), GcSlice::from_iter([]), Default::default()),
        t_null,
    ]));
    let b_pair = Type::Tuple(GcSlice::from_iter([
        Type::Variant(literal!("B"), GcSlice::from_iter([]), Default::default()),
        t_str,
    ]));
    let scrut = Type::Set(GcSlice::from_iter([a_pair, b_pair]));
    let pat = Pat::Tuple(
        None,
        vec![
            Pat::Any(None),
            Pat::Test(Type::Primitive(Typ::Null.into()), Box::new(Pat::Any(None))),
        ],
    );
    let s = Solving::default();
    let mut memo = RouteMemo::new();
    let r = s
        .route_memo(
            &env,
            &pat,
            &scrut,
            super::route::RouteOpts::default_route(),
            Some(&mut memo),
        )
        .unwrap();
    assert!(!nothing(&r.part));
    assert!(
        !nothing(&r.rest),
        "(`B, m2::T) must remain uncovered after routing (_, null)"
    );
}

#[test]
fn blind_parameterized_abstract_and_partial_struct_refused_order_independently() {
    use super::{
        Pat, nothing,
        route::{RouteMemo, RouteOpts},
    };
    use crate::{
        expr::{ModPath, TypeDefBody},
        typ::{AbstractId, TVar},
    };
    use arcstr::literal;
    let mut env = Env::default();
    let pos = crate::SourcePosition::default();
    let ori = triomphe::Arc::new(crate::expr::Origin::default());
    let param = TVar::empty_named(literal!("a"));
    env.deftype(
        &ModPath::root(),
        "W",
        triomphe::Arc::from_iter([(param.clone(), None)]),
        &TypeDefBody::Abstract(Some(Type::TVar(param))),
        true,
        None,
        pos,
        pos,
        ori,
    )
    .unwrap();
    let wid = AbstractId::of(&ModPath::root(), "W");
    let s = Solving::default();
    let mut memo = RouteMemo::new();

    // v@ W(_) over [W<i64>, Any] refuses (even though W<i64> is present)
    let cap_v = TVar::default();
    let pat_cap = Pat::Abs(Some(cap_v), wid, Box::new(Pat::Any(None)));
    let scrut_union = Type::Set(GcSlice::from_iter([
        Type::Abstract { id: wid, params: GcSlice::from_iter([parsed(&env, "i64")]) },
        Type::Any,
    ]));
    let err = s
        .route_memo(
            &env,
            &pat_cap,
            &scrut_union,
            RouteOpts::default_route(),
            Some(&mut memo),
        )
        .err()
        .expect("expected blind abstract refusal");
    assert!(err.to_string().contains("a name over the whole of a W needs its instance"));

    // W(x) without whole-capture over Any succeeds and keeps part = Type::Any
    let inner_v = TVar::default();
    let pat_nocap = Pat::Abs(None, wid, Box::new(Pat::Any(Some(inner_v))));
    let ok = s
        .route_memo(
            &env,
            &pat_nocap,
            &Type::Any,
            RouteOpts::default_route(),
            Some(&mut memo),
        )
        .unwrap();
    assert_eq!(ok.part, Type::Any);

    // Partial struct {a, ..} over Any refuses, but ({a, ..}, `K) over (Any, `J) returns none()
    let partial = Pat::Struct(None, vec![(literal!("a"), Pat::Any(None))], false);
    let err = s
        .route_memo(
            &env,
            &partial,
            &Type::Any,
            RouteOpts::default_route(),
            Some(&mut memo),
        )
        .err()
        .expect("expected partial struct refusal");
    assert!(err.to_string().contains("partial struct pattern"));

    let k_tag = Pat::Variant(None, literal!("K"), vec![]);
    let tup_pat = Pat::Tuple(None, vec![partial, k_tag]);
    let j_pair = Type::Tuple(GcSlice::from_iter([
        Type::Any,
        Type::Variant(literal!("J"), GcSlice::from_iter([]), Default::default()),
    ]));
    let res = s
        .route_memo(&env, &tup_pat, &j_pair, RouteOpts::default_route(), Some(&mut memo))
        .unwrap();
    assert!(nothing(&res.part));
}

#[test]
fn nested_markers_preserved_in_both_and_less_with_noerror_tvar() {
    use super::{elems, elems_left, left, lengths, nothing};
    use crate::typ::{Bound, TVar};
    use arcstr::literal;
    let env = Env::default();
    let s = Solving::default();

    // #lengths nested inside a Tuple is preserved and narrowed through both & less
    let arr_u = parsed(&env, "Array<[i64, string]>");
    let non_empty = left(&arr_u, 1, usize::MAX);
    let tup = Type::Tuple(GcSlice::from_iter([non_empty, parsed(&env, "i64")]));
    let test = parsed(&env, "(Array<i64>, i64)");
    let hit = s.by_test(&env, &tup, &test, true);
    let Type::Tuple(parts) = &hit else { panic!("expected Tuple, got {hit}") };
    assert!(lengths(&parts[0]).is_some(), "expected nested #lengths in {hit}");
    let miss = s.by_test(&env, &tup, &test, false);
    let Type::Tuple(mparts) = &miss else { panic!("expected Tuple, got {miss}") };
    assert!(lengths(&mparts[0]).is_some(), "expected nested #lengths in miss {miss}");

    // #elems nested inside a Tuple is preserved
    let el = elems(&arr_u, 1, parsed(&env, "(string)"));
    let etup = Type::Tuple(GcSlice::from_iter([el, parsed(&env, "i64")]));
    assert!(nothing(&s.by_test(&env, &etup, &test, true)));
    let em = s.by_test(&env, &etup, &test, false);
    let Type::Tuple(eparts) = &em else { panic!("expected Tuple, got {em}") };
    assert!(elems_left(&eparts[0]).is_some());

    // NoError rigid TVar minus error stays the rigid TVar (not Any)
    let a = TVar::empty_named(literal!("a"));
    let _rg = a.open_rigid();
    a.add_cell_constraint(Type::Bound(Bound::NoError));
    let ta = Type::TVar(a.clone());
    let rem = s.by_test(&env, &ta, &parsed(&env, "error"), false);
    assert!(
        matches!(&rem, Type::TVar(v) if v.same_cell(&a)),
        "expected 'a preserved, got {rem}"
    );
}

#[test]
fn product_rests_and_absorbed_scale_linearly_on_recursive_and_wide_structs() {
    use super::{
        Pat, nothing,
        route::{RouteMemo, RouteOpts},
    };
    use crate::{
        expr::{ModPath, TypeDefBody, WrittenAt},
        typ::TypeRef,
    };
    use arcstr::literal;
    use std::time::Instant;
    let mut env = Env::default();
    let pos = crate::SourcePosition::default();
    let ori = triomphe::Arc::new(crate::expr::Origin::default());
    let expr_ref = Type::Ref(Gc::new(TypeRef::synthetic(
        ModPath::root(),
        ModPath::from(["Expr"]),
        GcSlice::from_iter([]),
    )));
    let body = Type::Set(GcSlice::from_iter([
        Type::Variant(
            literal!("Add"),
            GcSlice::from_iter([expr_ref.clone(), expr_ref.clone()]),
            WrittenAt::default(),
        ),
        Type::Variant(
            literal!("Lit"),
            GcSlice::from_iter([parsed(&env, "i64")]),
            WrittenAt::default(),
        ),
    ]));
    env.deftype(
        &ModPath::root(),
        "Expr",
        triomphe::Arc::from_iter([]),
        &TypeDefBody::Alias(body),
        true,
        None,
        pos,
        pos,
        ori,
    )
    .unwrap();
    expr_ref.seed_refs(&env);

    let lit0 = Pat::Variant(
        None,
        literal!("Lit"),
        vec![Pat::LitVal(parsed(&env, "i64"), Value::I64(0))],
    );
    let mut pat = lit0.clone();
    for _ in 0..15 {
        pat = Pat::Variant(None, literal!("Add"), vec![pat, lit0.clone()]);
    }
    let s = Solving::default();
    let mut memo = RouteMemo::new();
    let t0 = Instant::now();
    let r = s
        .route_memo(&env, &pat, &expr_ref, RouteOpts::default_route(), Some(&mut memo))
        .unwrap();
    assert!(!nothing(&r.part));
    assert!(matches!(r.rest, Type::Ref(_)), "expected Ref preserved, got {}", r.rest);
    assert!(t0.elapsed().as_millis() < 200, "took {:?}", t0.elapsed());
}

#[test]
fn same_params_bool_alias_and_leaks_form_siblings_and_array_prim() {
    use super::{
        Pat,
        narrow::same_params,
        nothing,
        route::{RouteMemo, RouteOpts},
        split,
    };
    use crate::{
        expr::{ModPath, TypeDefBody},
        typ::{AbstractId, Mutability, TVar, TypeRef},
    };
    use arcstr::literal;
    use netidx_value::Typ;
    let mut env = Env::default();
    let pos = crate::SourcePosition::default();
    let ori = triomphe::Arc::new(crate::expr::Origin::default());
    env.deftype(
        &ModPath::root(),
        "B",
        triomphe::Arc::from_iter([]),
        &TypeDefBody::Alias(Type::Primitive(Typ::Bool.into())),
        true,
        None,
        pos,
        pos,
        ori.clone(),
    )
    .unwrap();
    let param = TVar::empty_named(literal!("a"));
    env.deftype(
        &ModPath::root(),
        "W",
        triomphe::Arc::from_iter([(param.clone(), None)]),
        &TypeDefBody::Abstract(Some(Type::TVar(param))),
        true,
        None,
        pos,
        pos,
        ori,
    )
    .unwrap();
    let wid = AbstractId::of(&ModPath::root(), "W");
    let b_ref = Type::Ref(Gc::new(TypeRef::synthetic(
        ModPath::root(),
        ModPath::from(["B"]),
        GcSlice::from_iter([]),
    )));
    b_ref.seed_refs(&env);
    let split_bool = split(&Type::Primitive(Typ::Bool.into()));
    assert_eq!(same_params(&env, &wid, &[b_ref], &[split_bool]), Some(true));

    // Disjoint sibling separates untestable ByRef in leaks_form
    let s = Solving::default();
    let p_str = Type::Tuple(GcSlice::from_iter([
        Type::ByRef(Mutability::Shared, Gc::new(parsed(&env, "string"))),
        parsed(&env, "string"),
    ]));
    let p_int = Type::Tuple(GcSlice::from_iter([
        Type::ByRef(Mutability::Shared, Gc::new(parsed(&env, "i64"))),
        parsed(&env, "i64"),
    ]));
    assert!(!s.leaks_form(&env, &p_str, &p_int));

    // Type::Primitive(Typ::Array) routes [h, ..] to h: Any
    let h_var = TVar::default();
    let pat_slice = Pat::ElemsPrefix {
        all: None,
        list: false,
        elems: vec![Pat::Any(Some(h_var.clone()))],
        tail: None,
    };
    let mut memo = RouteMemo::new();
    let arr_prim = Type::Primitive(Typ::Array.into());
    let r = s
        .route_memo(
            &env,
            &pat_slice,
            &arr_prim,
            RouteOpts::default_route(),
            Some(&mut memo),
        )
        .unwrap();
    assert!(!nothing(&r.part));
    assert!(r.binds.iter().any(|(v, t)| v.same_cell(&h_var) && *t == Type::Any));
}

#[test]
fn trying_rolls_back_select_hits_and_waiting() {
    let (env, _) = typed(&[], "null");
    let mut s = Solving::default();
    let (x, tx) = var("x");
    s.track(&x);
    let id = s.select(
        vec![
            Arm {
                pat: Pat::Test(parsed(&env, "i64"), Box::new(Pat::Any(None))),
                guarded: false,
            },
            Arm {
                pat: Pat::Test(parsed(&env, "string"), Box::new(Pat::Any(None))),
                guarded: false,
            },
        ],
        arcstr::ArcStr::from("here"),
    );
    s.watch(&env, &tx, Use::Select(id)).unwrap();
    s.constrain(&env, &parsed(&env, "i64"), &tx).unwrap();

    // A failed speculative probe pushing `string` must roll back `hit[1]`,
    // `seen`, and `waiting` so dead-arm checking still rejects the dead arm.
    let ok = s.trying(false, |s| {
        s.constrain(&env, &parsed(&env, "string"), &tx)?;
        assert!(s.selects[id].hit[1]);
        anyhow::bail!("abort probe")
    });
    assert!(!ok);
    assert!(!s.selects[id].hit[1]);
    assert!(s.selects[id].hit[0]);
    let err = s.finish(&env).unwrap_err().to_string();
    assert!(err.contains("will never match"), "unexpected error: {err}");
}

#[test]
fn open_array_select_handles_longer_first_and_opposite_ends() {
    use super::{FALSE, TRUE};
    let (env, _) = typed(&[], "null");
    let arr_bool = parsed(&env, "Array<bool>");
    let p_true = || Pat::Variant(None, TRUE.clone(), vec![]);
    let p_false = || Pat::Variant(None, FALSE.clone(), vec![]);
    let prefix = |elems: Vec<Pat>| Arm {
        pat: Pat::ElemsPrefix { all: None, list: false, elems, tail: None },
        guarded: false,
    };
    let suffix = |elems: Vec<Pat>| Arm {
        pat: Pat::ElemsSuffix { all: None, list: false, head: None, elems },
        guarded: false,
    };
    let exact = |elems: Vec<Pat>| Arm {
        pat: Pat::Elems { all: None, list: false, elems, open: None },
        guarded: false,
    };

    // S-open-n: longer open pattern before shorter over Array<bool>.
    let mut s = Solving::default();
    let (x, tx) = var("x");
    s.track(&x);
    let id = s.select(
        vec![
            prefix(vec![p_true(), p_true()]),
            prefix(vec![p_true(), p_false()]),
            prefix(vec![p_false()]),
            exact(vec![p_true()]),
            exact(vec![]),
        ],
        arcstr::ArcStr::from("s_open_n"),
    );
    s.watch(&env, &tx, Use::Select(id)).unwrap();
    s.constrain(&env, &arr_bool, &tx).unwrap();
    s.finish(&env).unwrap();

    // S-open-n2: prefix open pattern followed by suffix open patterns covering
    // all non-empty arrays.
    let mut s = Solving::default();
    let (x, tx) = var("x");
    s.track(&x);
    let id = s.select(
        vec![
            prefix(vec![p_true()]),
            suffix(vec![p_true()]),
            suffix(vec![p_false()]),
            exact(vec![]),
        ],
        arcstr::ArcStr::from("s_open_n2"),
    );
    s.watch(&env, &tx, Use::Select(id)).unwrap();
    s.constrain(&env, &arr_bool, &tx).unwrap();
    s.finish(&env).unwrap();

    // Missing case when [.., false] is omitted names both [false] and [false, .., false].
    let mut s = Solving::default();
    let (x, tx) = var("x");
    s.track(&x);
    let id = s.select(
        vec![prefix(vec![p_true()]), suffix(vec![p_true()]), exact(vec![])],
        arcstr::ArcStr::from("s_open_n2_missing"),
    );
    s.watch(&env, &tx, Use::Select(id)).unwrap();
    let err = s
        .constrain(&env, &arr_bool, &tx)
        .and_then(|()| s.finish(&env))
        .unwrap_err()
        .to_string();
    assert!(err.contains("[false]"), "expected [false] in missing case: {err}");
    assert!(
        err.contains("[false, .., false]"),
        "expected [false, .., false] in missing case: {err}"
    );
}

#[test]
fn elems_open_type_test_narrowing_soundness() {
    let (env, _) = typed(&[], "null");
    let arr_bool = parsed(&env, "Array<bool>");
    let arr_bool_or_i64 = parsed(&env, "[Array<bool>, i64]");
    let arr_ab = parsed(&env, "Array<[`A, `B]>");
    let arr_b = parsed(&env, "Array<`B>");
    let p_true = || Pat::Variant(None, TRUE.clone(), vec![]);
    let p_a = || Pat::Variant(None, ArcStr::from("A"), vec![]);
    let prefix = |elems: Vec<Pat>| Arm {
        pat: Pat::ElemsPrefix { all: None, list: false, elems, tail: None },
        guarded: false,
    };
    let suffix = |elems: Vec<Pat>| Arm {
        pat: Pat::ElemsSuffix { all: None, list: false, head: None, elems },
        guarded: false,
    };
    let exact = |elems: Vec<Pat>| Arm {
        pat: Pat::Elems { all: None, list: false, elems, open: None },
        guarded: false,
    };

    // Suffix open pattern followed by a union type test must preserve the
    // array remainder in the binder (not drop it by building a 0-tuple).
    let mut s = Solving::default();
    let (x, tx) = var("x");
    let (a, ta) = var("a");
    s.track(&x);
    s.track(&a);
    let id = s.select(
        vec![
            exact(vec![]),
            suffix(vec![p_true()]),
            Arm {
                pat: Pat::Test(
                    arr_bool_or_i64.clone(),
                    Box::new(Pat::Any(Some(a.clone()))),
                ),
                guarded: false,
            },
        ],
        arcstr::ArcStr::from("suffix_union_test"),
    );
    s.watch(&env, &tx, Use::Select(id)).unwrap();
    s.constrain(&env, &arr_bool_or_i64, &tx).unwrap();
    s.finish(&env).unwrap();
    assert!(
        ta.contains(&env, &arr_bool).unwrap(),
        "arm binder must include Array<bool>, got {ta}"
    );
    assert!(
        ta.contains(&env, &parsed(&env, "i64")).unwrap(),
        "arm binder must include i64, got {ta}"
    );

    // Open prefix followed by a proper-subset array type test cannot exhaust
    // arrays with untracked middle elements (e.g. [`B, `A]).
    let mut s = Solving::default();
    let (x, tx) = var("x");
    s.track(&x);
    let id = s.select(
        vec![
            exact(vec![]),
            prefix(vec![p_a()]),
            Arm {
                pat: Pat::Test(arr_b.clone(), Box::new(Pat::Any(None))),
                guarded: false,
            },
        ],
        arcstr::ArcStr::from("open_sub_elem_not_exhaustive"),
    );
    s.watch(&env, &tx, Use::Select(id)).unwrap();
    let err = s
        .constrain(&env, &arr_ab, &tx)
        .and_then(|()| s.finish(&env))
        .unwrap_err()
        .to_string();
    assert!(
        err.contains("missing match cases"),
        "expected missing match cases for [`B, `A], got: {err}"
    );

    // When only length min_len remains, a proper-subset array type test does
    // exhaust that length because there are no untracked middle elements.
    let mut s = Solving::default();
    let (x, tx) = var("x");
    s.track(&x);
    let id = s.select(
        vec![
            prefix(vec![Pat::Any(None), Pat::Any(None)]),
            exact(vec![]),
            prefix(vec![p_a()]),
            Arm { pat: Pat::Test(arr_b, Box::new(Pat::Any(None))), guarded: false },
        ],
        arcstr::ArcStr::from("open_single_len_sub_elem_exhaustive"),
    );
    s.watch(&env, &tx, Use::Select(id)).unwrap();
    s.constrain(&env, &arr_ab, &tx).unwrap();
    s.finish(&env).unwrap();
}
