use super::*;
use crate::typ::{
    cast::tests::{parsed, typed},
    tvar::{InTask, RigidGate, new_task},
};

fn hold_rigid(t: &Type, gates: &mut Vec<RigidGate>) {
    let mut held = AddrSet::default();
    super::super::mismatch::hold_rigid_through_bounds(t, &mut held, gates);
    let mut walked = ahash::AHashSet::default();
    t.quantifiers_seen(true, &mut walked, &mut |_, tv| {
        if let Some(open) = tv.open_cell()
            && held.insert(open.cell_addr())
        {
            gates.push(open.open_rigid());
        }
    });
}

#[test]
fn held_function_quantifiers_instantiate_locally() {
    let (env, _) = typed(&[("Number", "[i64, f64]")], "null");
    for (s, t, want) in [
        (
            "[fn(x: string) -> i64, fn(x: string) -> string]",
            "fn<'c: Any>(x: 'c) -> 'c",
            true,
        ),
        (
            "[`A(fn(x: string) -> i64), `A(fn(x: string) -> string)]",
            "`A(fn<'c: Any>(x: 'c) -> 'c)",
            true,
        ),
        (
            "[fn(x: string) -> i64, fn(x: bool) -> string]",
            "fn<'c: Any>(x: 'c) -> 'c",
            false,
        ),
        (
            "[fn(x: string) -> string, fn(x: i64) -> i64]",
            "fn<'c: Number>(x: 'c) -> 'c",
            true,
        ),
        ("fn(x: string) -> string", "fn<'c: Number>(x: 'c) -> 'c", false),
        (
            "fn(x: (string, bool)) -> bool",
            "fn<'c: Any>(x: [('c, i64), (string, 'c)]) -> 'c",
            true,
        ),
        (
            "fn(x: i64, y: Number) -> Number",
            "fn<'a: Any, 'b: 'a>(x: 'b, y: 'a) -> 'a",
            true,
        ),
        (
            "fn(x: string, y: Number) -> Number",
            "fn<'a: Any, 'b: 'a>(x: 'b, y: 'a) -> 'a",
            false,
        ),
        ("fn<'a: i64>(x: 'a) -> 'a", "fn<'c: Number>(x: 'c) -> 'c", true),
        ("fn<'a: Any>(x: 'a) -> 'a", "fn<'c: i64>(x: 'c) -> 'c", false),
        ("fn(x: i64) -> i64", "fn<'c: NoError>(x: 'c) -> 'c", true),
        ("fn(x: Error<string>) -> Error<string>", "fn<'c: NoError>(x: 'c) -> 'c", false),
        ("[Error<i64>, Error<string>]", "Error<[i64, string]>", true),
        ("Error<[i64, string]>", "[Error<i64>, Error<string>]", true),
        ("[Error<i64>, Error<bool>]", "Error<[i64, string]>", false),
    ] {
        let (s, t) = (parsed(&env, s), parsed(&env, t));
        let mut gates = vec![];
        hold_rigid(&s, &mut gates);
        hold_rigid(&t, &mut gates);
        let _later = InTask::enter(new_task());
        assert_eq!(holds(&env, &s, &t).unwrap(), want, "{s} ⊇ {t}");
        // Local instantiation never mutates the quantifier cells.
        let mut cells = AHashMap::default();
        t.collect_tvars(&mut cells);
        assert!(cells.values().all(|tv| !tv.is_bound()), "mutated cell in {t}");
    }
}

#[test]
fn holds_fn_optional_labels_reflexive_and_rejects_omitted() {
    let (env, _) = typed(&[("Number", "[i64, f64]")], "null");
    // Passing a defaulted-label fn where the label is omitted is refused.
    let s = parsed(&env, "fn(x: i64) -> i64");
    let t_ok = parsed(&env, "fn(?#extra: Number = i64, x: i64) -> i64");
    assert!(!holds(&env, &s, &t_ok).unwrap());

    // Reflexive and covariant in default type for decided `holds` (bounds
    // solver refuses higher-order `fn(?#...)` outside top-level declarations).
    assert!(holds(&env, &t_ok, &t_ok).unwrap());
    let s_opt = parsed(&env, "fn(?#extra: i64 = Number, x: i64) -> i64");
    assert!(holds(&env, &s_opt, &t_ok).unwrap());
    assert!(!holds(&env, &t_ok, &s_opt).unwrap());

    // Passing a defaulted-label fn where the label is required is allowed.
    let s_req = parsed(&env, "fn(#extra: i64, x: i64) -> i64");
    assert!(holds(&env, &s_req, &t_ok).unwrap());
    assert!(!holds(&env, &t_ok, &s_req).unwrap());
}

#[test]
fn holds_fn_skolemizes_outer_quantifiers_without_hold_rigid() {
    let (env, _) = typed(&[("Number", "[i64, f64]")], "null");
    // Direct calls to `holds` / `holds_sealed` without `hold_rigid` must
    // treat `f0`'s quantifiers as rigid skolems, even when `f1` has none.
    for (s_src, t_src, want) in [
        ("fn<'a: Any>(x: 'a) -> 'a", "fn(x: i64) -> i64", false),
        ("fn<'a: Any>(x: 'a) -> 'a", "fn<'c: NoError>(x: 'c) -> 'c", false),
        ("fn<'a: Any>(x: 'a) -> 'a", "fn<'c: Number>(x: 'c) -> 'c", false),
        ("fn<'a: i64>(x: 'a) -> 'a", "fn<'c: Number>(x: 'c) -> 'c", true),
        ("fn<'a: Any>(x: 'a) -> 'a", "fn<'c: Any>(x: 'c) -> 'c", true),
        ("fn<'a: 'b, 'b: Any>(x: 'a) -> 'a", "fn(x: i64) -> i64", false),
    ] {
        let (s, t) = (parsed(&env, s_src), parsed(&env, t_src));
        assert_eq!(holds(&env, &s, &t).unwrap(), want, "holds({s}, {t})");
        assert_eq!(holds_sealed(&env, &s, &t).unwrap(), want, "holds_sealed({s}, {t})");
        let mut cells = AHashMap::default();
        s.collect_tvars(&mut cells);
        t.collect_tvars(&mut cells);
        assert!(cells.values().all(|tv| !tv.is_bound()));
    }
    let poly = parsed(&env, "fn<'a: Any>(x: 'a) -> 'a");
    assert!(holds(&env, &poly, &poly).unwrap());
    assert!(holds_sealed(&env, &poly, &poly).unwrap());
}

#[test]
fn holds_checks_json_data_and_toml_data_predicates() {
    let (env, _) = typed(&[], "null");
    let json = Type::Bound(Bound::JsonData);
    let toml = Type::Bound(Bound::TomlData);

    assert!(holds(&env, &json, &parsed(&env, "i64")).unwrap());
    assert!(holds(&env, &json, &parsed(&env, "Array<i64>")).unwrap());
    assert!(holds(&env, &json, &parsed(&env, "[`A(i64), `B(string)]")).unwrap());
    assert!(!holds(&env, &json, &parsed(&env, "[i64, string]")).unwrap());
    assert!(!holds(&env, &json, &parsed(&env, "[`A(i64), `A(string)]")).unwrap());

    assert!(holds(&env, &toml, &parsed(&env, "{a: i64}")).unwrap());
    assert!(!holds(&env, &toml, &parsed(&env, "i64")).unwrap());
    assert!(!holds(&env, &toml, &parsed(&env, "{a: [i64, string]}")).unwrap());

    let data_var = TVar::empty_generic(arcstr::literal!("a"));
    data_var.add_cell_constraint(Type::Bound(Bound::Data));
    let _g1 = data_var.open_rigid();
    assert!(!holds_sealed(&env, &json, &Type::TVar(data_var.clone())).unwrap());
    assert!(!holds_sealed(&env, &toml, &Type::TVar(data_var)).unwrap());

    let json_var = TVar::empty_generic(arcstr::literal!("j"));
    json_var.add_cell_constraint(Type::Bound(Bound::JsonData));
    let _g2 = json_var.open_rigid();
    assert!(holds_sealed(&env, &json, &Type::TVar(json_var.clone())).unwrap());
    assert!(!holds_sealed(&env, &toml, &Type::TVar(json_var.clone())).unwrap());

    // Rigid open variable beside a tag in an array stays deferred under
    // `holds_sealed` (judged at the call), while unsealed `holds` refuses.
    let arr_with_var = Type::Array(Gc::new(Type::Set(GcSlice::from_iter([
        Type::TVar(json_var),
        parsed(&env, "`A"),
    ]))));
    assert!(holds_sealed(&env, &json, &arr_with_var).unwrap());
    assert!(!holds(&env, &json, &arr_with_var).unwrap());

    let toml_var = TVar::empty_generic(arcstr::literal!("t"));
    toml_var.add_cell_constraint(Type::Bound(Bound::TomlData));
    let _g3 = toml_var.open_rigid();
    assert!(holds_sealed(&env, &toml, &Type::TVar(toml_var.clone())).unwrap());
    assert!(!holds_sealed(&env, &json, &Type::TVar(toml_var)).unwrap());
}

#[test]
fn holds_expanded_rolls_back_speculative_inst_and_keys_names_by_invariant() {
    // Part 1: speculative `own` binding during equal-params check must roll
    // back before expanding `T<'z, 'a> = [Array<'z>, Array<'a>]`.
    let (env, _) = typed(&[("T<'z, 'a>", "[Array<'z>, Array<'a>]")], "null");
    let s = parsed(&env, "fn(y: T<i64, string>) -> string");
    let t = parsed(&env, "fn<'q: Any>(y: T<'q, i64>) -> 'q");
    assert!(holds(&env, &s, &t).unwrap());
    let s_bad = parsed(&env, "fn(y: T<i64, bool>) -> string");
    assert!(!holds(&env, &s_bad, &t).unwrap());

    // Part 2: `self.names` must not reuse a covariant coinductive memo entry
    // inside an invariant (`&mut`) check.
    let (env, _) =
        typed(&[("A", "[`N, `C(i64, A)]"), ("B", "[`N, `C([i64, string], B)]")], "null");
    assert!(holds(&env, &parsed(&env, "B"), &parsed(&env, "A")).unwrap());
    assert!(!holds(&env, &parsed(&env, "&mut B"), &parsed(&env, "&mut A")).unwrap());
    assert!(
        !holds(&env, &parsed(&env, "(B, &mut B)"), &parsed(&env, "(A, &mut A)")).unwrap()
    );
    assert!(
        !holds(&env, &parsed(&env, "(&mut B, B)"), &parsed(&env, "(&mut A, A)")).unwrap()
    );
}

#[test]
fn holds_distributes_nested_containers_and_mutually_recursive_typedefs() {
    let (env, _) = typed(
        &[
            ("A", "[`Node(B), `Leaf(i64)]"),
            ("B", "[`Node(A), `Val(i64)]"),
            ("C", "[`Node(`Node(C)), `Node(`Val(i64)), `Leaf(i64)]"),
            ("C_bad", "[`Node(`Node(C_bad)), `Node(`Val(i64)), `Leaf(string)]"),
            ("A2", "[`Node(B2, i64), `Leaf(i64)]"),
            ("B2", "[`Node(A2, i64), `Val(i64)]"),
            ("Tree", "[`Leaf(i64), `Node(Tree, Tree)]"),
        ],
        "null",
    );

    // 3-deep mutually recursive pattern coverage (positive and negative).
    let cov3 = parsed(
        &env,
        "[`Leaf(Any), `Node(`Node(`Leaf(Any))), `Node(`Node(`Node(Any))), `Node(`Val(Any))]",
    );
    assert!(holds(&env, &cov3, &parsed(&env, "A")).unwrap());
    let cov3_missing =
        parsed(&env, "[`Leaf(Any), `Node(`Node(`Leaf(Any))), `Node(`Val(Any))]");
    assert!(!holds(&env, &cov3_missing, &parsed(&env, "A")).unwrap());

    // 5-deep mutually recursive coverage (positive and negative).
    let cov5 = parsed(
        &env,
        "[`Leaf(Any), `Node(`Val(Any)), `Node(`Node(`Leaf(Any))), \
              `Node(`Node(`Node(`Val(Any)))), `Node(`Node(`Node(`Node(`Leaf(Any))))), \
              `Node(`Node(`Node(`Node(`Node(Any)))))]",
    );
    assert!(holds(&env, &cov5, &parsed(&env, "A")).unwrap());
    let cov5_missing = parsed(
        &env,
        "[`Leaf(Any), `Node(`Val(Any)), `Node(`Node(`Leaf(Any))), \
              `Node(`Node(`Node(`Val(Any)))), `Node(`Node(`Node(`Node(`Leaf(Any)))))]",
    );
    assert!(!holds(&env, &cov5_missing, &parsed(&env, "A")).unwrap());

    // Coinductive equivalence across mutually recursive typedefs.
    assert!(holds(&env, &parsed(&env, "C"), &parsed(&env, "A")).unwrap());
    assert!(holds(&env, &parsed(&env, "A"), &parsed(&env, "C")).unwrap());
    assert!(!holds(&env, &parsed(&env, "C_bad"), &parsed(&env, "A")).unwrap());

    // Multi-arity variant and tuple of mutually recursive typedef + union.
    let cov2 = parsed(
        &env,
        "[`Leaf(Any), `Node(`Val(Any), Any), `Node(`Node(`Leaf(Any), Any), Any), \
              `Node(`Node(`Node(Any, Any), Any), Any)]",
    );
    assert!(holds(&env, &cov2, &parsed(&env, "A2")).unwrap());
    let cov_tup = parsed(
        &env,
        "[(`Leaf(Any), [`X, `Y]), (`Node(`Val(Any)), `X), (`Node(`Val(Any)), `Y), \
              (`Node(`Node(`Leaf(Any))), [`X, `Y]), (`Node(`Node(`Node(Any))), [`X, `Y])]",
    );
    assert!(holds(&env, &cov_tup, &parsed(&env, "(A, [`X, `Y])")).unwrap());

    // Nested variants, tuples, structs, errors, and multi-coordinate nested products.
    for (sup, sub, want) in [
        ("[`A(`B(i64)), `A(`B(string))]", "`A(`B([i64, string]))", true),
        ("[((`A, i64), bool), ((`B, i64), bool)]", "(([`A, `B], i64), bool)", true),
        ("[{a: {b: i64}}, {a: {b: string}}]", "{a: {b: [i64, string]}}", true),
        ("[Error<`A(i64)>, Error<`A(string)>]", "Error<`A([i64, string])>", true),
        (
            "[(`Wrap(`X), `Wrap(`P)), (`Wrap(`X), `Wrap(`Q)), \
                  (`Wrap(`Y), `Wrap(`P)), (`Wrap(`Y), `Wrap(`Q))]",
            "(`Wrap([`X, `Y]), `Wrap([`P, `Q]))",
            true,
        ),
        (
            "[(`Wrap(`X), `Wrap(`P)), (`Wrap(`X), `Wrap(`Q)), (`Wrap(`Y), `Wrap(`P))]",
            "(`Wrap([`X, `Y]), `Wrap([`P, `Q]))",
            false,
        ),
        ("[`Node(`Leaf(i64), `Leaf(i64)), `Leaf(i64)]", "Tree", false),
    ] {
        assert_eq!(
            holds(&env, &parsed(&env, sup), &parsed(&env, sub)).unwrap(),
            want,
            "{sup} ⊇ {sub}"
        );
    }

    // Rigid variable bound nested inside containers.
    let mut names = AHashMap::default();
    let sub = crate::expr::parser::parse_type("`Wrap(`Inner('b))")
        .unwrap()
        .named_in(&mut names);
    let b_tv = names.get("b").unwrap().clone();
    b_tv.add_cell_constraint(parsed(&env, "[`X, `Y]"));
    let _gate = b_tv.open_rigid();
    assert!(
        holds(&env, &parsed(&env, "[`Wrap(`Inner(`X)), `Wrap(`Inner(`Y))]"), &sub)
            .unwrap()
    );
}

#[test]
fn holds_ident_distinguishes_same_named_distinct_typedefs() {
    use crate::{expr::ModPath, typ::TypeRef};
    let mut env = Env::default();
    let root = ModPath::root();
    let a_scope = ModPath::from(["a"]);
    let b_scope = ModPath::from(["b"]);
    let pos = crate::SourcePosition::default();
    let ori = triomphe::Arc::new(crate::expr::Origin::default());
    env.deftype(
        &a_scope,
        "T",
        triomphe::Arc::from_iter([]),
        &crate::expr::TypeDefBody::Alias(Type::Primitive(Typ::I64.into())),
        true,
        None,
        pos,
        pos,
        ori.clone(),
    )
    .unwrap();
    env.deftype(
        &b_scope,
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
    env.import(&root, "T", mk_imp(&a_scope), true).unwrap();
    let t_i64 = Type::Ref(Gc::new(TypeRef::synthetic(
        root.clone(),
        ModPath::from(["T"]),
        GcSlice::from_iter([]),
    )));
    t_i64.seed_refs(&env);
    env.import(&root, "T", mk_imp(&b_scope), true).unwrap();
    let t_str = Type::Ref(Gc::new(TypeRef::synthetic(
        root.clone(),
        ModPath::from(["T"]),
        GcSlice::from_iter([]),
    )));
    t_str.seed_refs(&env);

    assert!(!holds(&env, &t_str, &t_i64).unwrap());
    assert!(!holds(&env, &t_i64, &t_str).unwrap());
    assert!(holds(&env, &t_i64, &t_i64).unwrap());
    assert!(holds(&env, &t_str, &t_str).unwrap());
}

#[test]
fn union_containing_unfilled_app_holds_itself() {
    let env = Env::default();
    let app = Type::App(Gc::new(Type::Bottom), Gc::new(Type::Primitive(Typ::I64.into())));
    let u =
        Type::Set(GcSlice::from_iter([Type::Primitive(Typ::String.into()), app.clone()]));
    assert!(holds(&env, &u, &app).unwrap());
    assert!(holds(&env, &u, &u).unwrap());
    assert!(holds(&env, &Type::Any, &app).unwrap());
    assert!(holds(&env, &app, &Type::Bottom).unwrap());
    assert!(!holds(&env, &Type::Bottom, &app).unwrap());
}

#[test]
fn shared_byref_distributes_over_unions_while_mut_stays_invariant() {
    let (env, _) = typed(&[("Number", "[i64, f64]")], "null");
    for (sup, sub, want) in [
        ("[&i64, &null]", "&[i64, null]", true),
        ("[(&string, i64), (&bool, i64)]", "(&[bool, string], i64)", true),
        ("[&i64, &null]", "&mut [i64, null]", true),
        ("[(&string, i64), (&bool, i64)]", "(&mut [bool, string], i64)", true),
        ("[&mut i64, &mut null]", "&mut [i64, null]", false),
        ("[&mut i64, &mut null]", "&[i64, null]", false),
        ("[&mut i64, &mut null, Number]", "&mut [i64, null]", false),
        ("[&i64, &mut null]", "&[i64, null]", false),
        ("[&i64, &mut null]", "&mut [i64, null]", false),
        (
            "[(&mut [i64, string], i64), (&mut [i64, string], bool)]",
            "(&mut [i64, string], [i64, bool])",
            true,
        ),
        (
            "[(&mut [i64, string], (&mut [bool, null], i64)), \
              (&mut [i64, string], (&mut [bool, null], string))]",
            "(&mut [i64, string], (&mut [bool, null], [i64, string]))",
            true,
        ),
    ] {
        let a = parsed(&env, sup);
        let b = parsed(&env, sub);
        assert_eq!(holds(&env, &a, &b).unwrap(), want, "holds({sup}, {sub})");
    }
}

#[test]
fn unified_subtyping_eliminates_mode_divergences() {
    use crate::{
        SourcePosition,
        expr::{ModPath, Origin},
        typ::bounds,
    };
    use arcstr::literal;
    use triomphe::Arc;

    let mut env = Env::default();
    let scope = ModPath::root();
    let pos = SourcePosition::default();
    let ori = Arc::new(Origin::default());
    let base = env
        .deftrait(
            &scope,
            &literal!("Base"),
            &[],
            false,
            std::iter::empty(),
            None,
            pos,
            ori.clone(),
        )
        .unwrap();
    env.deftrait(
        &scope,
        &literal!("Sub"),
        &[base.id],
        false,
        std::iter::empty(),
        None,
        pos,
        ori,
    )
    .unwrap();
    let base_ref = Type::Ref(Gc::new(TypeRef {
        scope: scope.clone(),
        name: ModPath::from(["Base"]),
        params: GcSlice::default(),
        pos: None,
        ori: None,
        resolved: Default::default(),
    }));
    let sub_ref = Type::Ref(Gc::new(TypeRef {
        scope,
        name: ModPath::from(["Sub"]),
        params: GcSlice::default(),
        pos: None,
        ori: None,
        resolved: Default::default(),
    }));

    // 1. `[Base, i64] >= Sub` (trait sub on left against union sup containing supertrait).
    let base_or_i64 = Type::Set(GcSlice::from_iter([
        base_ref.clone(),
        Type::Primitive(Typ::I64.into()),
    ]));
    assert!(holds(&env, &base_or_i64, &sub_ref).unwrap());
    assert!(!holds(&env, &Type::Primitive(Typ::I64.into()), &sub_ref).unwrap());

    // 2. Rigid variable with lower bound holds that lower bound in Decided too.
    let rigid = TVar::empty_named(literal!("r"));
    rigid.with_cell(|c| c.write().lower.push(Type::Primitive(Typ::I64.into())));
    let _gate = rigid.open_rigid();
    assert!(holds(&env, &Type::TVar(rigid), &Type::Primitive(Typ::I64.into())).unwrap());

    // 3. `Primitive(Array) <= [Array<'x>, i64]` succeeds in Solving too.
    let _check = bounds::Check::begin();
    let x = TVar::empty_named(literal!("_x"));
    let union = Type::Set(GcSlice::from_iter([
        Type::Array(Gc::new(Type::TVar(x.clone()))),
        Type::Primitive(Typ::I64.into()),
    ]));
    let prim_arr = Type::Primitive(Typ::Array.into());
    union.check_contains(&env, &prim_arr).unwrap();
    bounds::end(&env).unwrap();
    assert_eq!(x.binding(), Some(Type::Any));
}
