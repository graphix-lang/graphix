use super::*;
use crate::typ::{
    RigidRef,
    cast::tests::{parsed, typed},
    tvar::Level,
};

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
        crate::typ::bounds::scoped(|| {
            assert_eq!(holds(&env, &s, &t).unwrap(), want, "{s} ⊇ {t}");
        });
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
    // `TomlData` alone (as on `toml::read`) checks tag unambiguity; write-root
    // table restrictions apply only alongside `Data` (`toml::write_str`).
    assert!(holds(&env, &toml, &parsed(&env, "i64")).unwrap());
    assert!(!holds(&env, &toml, &parsed(&env, "{a: [i64, string]}")).unwrap());
    assert!(
        !holds(
            &env,
            &parsed(&env, "fn<'a: Data + TomlData>(x: 'a) -> i64"),
            &parsed(&env, "fn(x: i64) -> i64"),
        )
        .unwrap()
    );
    assert!(
        holds(
            &env,
            &parsed(&env, "fn(x: {a: i64}) -> i64"),
            &parsed(&env, "fn<'a: Data + TomlData>(x: 'a) -> i64"),
        )
        .unwrap()
    );
    assert!(
        !holds(
            &env,
            &parsed(&env, "fn(x: i64) -> i64"),
            &parsed(&env, "fn<'a: Data + TomlData>(x: 'a) -> i64"),
        )
        .unwrap()
    );

    let data_var = Type::Rigid(RigidRef::single(
        arcstr::literal!("a"),
        [Type::Bound(Bound::Data)],
        [],
        Level::GENERIC,
        false,
        0,
    ));
    assert!(!holds_sealed(&env, &json, &data_var).unwrap());
    assert!(!holds_sealed(&env, &toml, &data_var).unwrap());

    let json_var = Type::Rigid(RigidRef::single(
        arcstr::literal!("j"),
        [Type::Bound(Bound::JsonData)],
        [],
        Level::GENERIC,
        false,
        0,
    ));
    assert!(holds_sealed(&env, &json, &json_var).unwrap());
    assert!(!holds_sealed(&env, &toml, &json_var).unwrap());

    // Rigid open variable beside a tag in an array must be refused even under
    // `holds_sealed`, because a caller can instantiate `'j = i64` (untagged).
    let arr_with_var = Type::Array(TypArc::new(Type::Set(TypSlice::from_iter([
        json_var,
        parsed(&env, "`A"),
    ]))));
    assert!(!holds_sealed(&env, &json, &arr_with_var).unwrap());
    assert!(!holds(&env, &json, &arr_with_var).unwrap());

    let toml_var = Type::Rigid(RigidRef::single(
        arcstr::literal!("t"),
        [Type::Bound(Bound::TomlData)],
        [],
        Level::GENERIC,
        false,
        0,
    ));
    assert!(holds_sealed(&env, &toml, &toml_var).unwrap());
    assert!(!holds_sealed(&env, &json, &toml_var).unwrap());
}

#[test]
fn holds_checks_pack_data_and_bound_hierarchy() {
    use crate::{
        BindId, SourcePosition,
        env::ImplDef,
        expr::{ModPath, Origin, TypeDefBody, parser::parse_type},
        typ::{
            TVar,
            scheme::{SchemeGraph, SchemeRef},
        },
    };
    use imhm::Map;
    use triomphe::Arc;

    let mut env = Env::default();
    let root = ModPath::root();
    let ma = ModPath(root.append("ma"));
    let mb = ModPath(root.append("mb"));
    let ori = Arc::new(Origin::default());
    let pos = SourcePosition::default();

    // Register abstract types: Id<'a>, Box<'a>, Meters, Feet, NoCast, Wrap, ma::Id, mb::Id
    let reg_abs = |env: &mut Env, scope: &ModPath, name: &str, ps: &[&str], rep: &str| {
        let params: Arc<[(ArcStr, Option<Type>)]> =
            Arc::from_iter(ps.iter().map(|p| (ArcStr::from(*p), None)));
        let rep_t = parse_type(rep).unwrap().scope_refs(scope);
        env.deftype(
            scope,
            name,
            params,
            &TypeDefBody::Abstract(Some(rep_t)),
            true,
            None,
            pos,
            pos,
            ori.clone(),
        )
        .unwrap();
    };
    reg_abs(&mut env, &root, "Id", &["a"], "i64");
    reg_abs(&mut env, &root, "Box", &["a"], "'a");
    reg_abs(&mut env, &root, "Meters", &[], "f64");
    reg_abs(&mut env, &root, "Feet", &[], "f64");
    reg_abs(&mut env, &root, "NoCast", &[], "i64");
    reg_abs(&mut env, &root, "Wrap", &[], "[Id<`User>, Id<`Order>]");
    reg_abs(&mut env, &root, "CustomWrap", &[], "[Id<`User>, Id<`Order>]");
    reg_abs(&mut env, &ma, "Id", &[], "i64");
    reg_abs(&mut env, &mb, "Id", &[], "i64");
    env.deftype(
        &root,
        "U",
        Arc::from_iter([]),
        &TypeDefBody::Alias(parse_type("`User").unwrap()),
        true,
        None,
        pos,
        pos,
        ori.clone(),
    )
    .unwrap();
    env.deftype(
        &root,
        "Alias",
        Arc::from_iter([(arcstr::literal!("x"), None)]),
        &TypeDefBody::Alias(parse_type("'x").unwrap()),
        true,
        None,
        pos,
        pos,
        ori.clone(),
    )
    .unwrap();
    env.seed_typedef_refs();
    let ma_id_ty =
        Type::Abstract { id: AbstractId::of(&ma, "Id"), params: TypSlice::from_iter([]) };
    let mb_id_ty =
        Type::Abstract { id: AbstractId::of(&mb, "Id"), params: TypSlice::from_iter([]) };

    let reg_cast = |env: &mut Env,
                    scope: &ModPath,
                    name: &str,
                    nparams: usize,
                    custom_both: bool| {
        let id = AbstractId::of(scope, name);
        let (target, params): (Type, Arc<[SchemeRef]>) = if nparams == 0 {
            (Type::Abstract { id, params: TypSlice::from_iter([]) }, Arc::from_iter([]))
        } else {
            let tv = TVar::empty_named(arcstr::literal!("a"));
            let raw =
                Type::Abstract { id, params: TypSlice::from_iter([Type::TVar(tv)]) };
            let sealed = SchemeGraph::seal_declared(&raw);
            let sr = match &sealed {
                Type::Abstract { params, .. } => match &params[0] {
                    Type::Scheme(sr) => sr.clone(),
                    _ => unreachable!(),
                },
                _ => unreachable!(),
            };
            (sealed, Arc::from_iter([sr]))
        };
        let mut methods = Map::new();
        if custom_both {
            methods = methods
                .insert(compact_str::CompactString::const_new("to_value"), BindId::new())
                .0;
            methods = methods
                .insert(
                    compact_str::CompactString::const_new("from_value"),
                    BindId::new(),
                )
                .0;
        }
        env.register_impl(Arc::new(ImplDef {
            trait_id: CoreTrait::Cast.id(),
            trait_anchor: BindId::new(),
            target,
            params,
            scope: scope.clone(),
            methods,
            declared: false,
            load: None,
            pos,
            ori: ori.clone(),
        }))
        .unwrap();
    };
    reg_cast(&mut env, &root, "Id", 1, false);
    reg_cast(&mut env, &root, "Box", 1, false);
    reg_cast(&mut env, &root, "Meters", 0, false);
    reg_cast(&mut env, &root, "Feet", 0, false);
    reg_cast(&mut env, &root, "Wrap", 0, false);
    reg_cast(&mut env, &root, "CustomWrap", 0, true);
    reg_cast(&mut env, &ma, "Id", 0, false);
    reg_cast(&mut env, &mb, "Id", 0, false);

    let data = Type::Bound(Bound::Data);
    let concrete = Type::Bound(Bound::Concrete);
    let pack = Type::Bound(Bound::PackData);
    let json = Type::Bound(Bound::JsonData);
    let toml = Type::Bound(Bound::TomlData);

    // Valid PackData types (including non-JSON/TOML types and non-colliding abstracts).
    for ok_ty in [
        "i64",
        "bytes",
        "datetime",
        "duration",
        "[i64, string]",
        "[u8, i64, f64]",
        "Map<i64, bytes>",
        "Map<(i64, string), duration>",
        "Array<[i64, string, bytes]>",
        "[`A(i64), `A(string)]",
        "[{a: i64}, {b: string}]",
        "[Meters, Feet]",
        "[Id<`User>, i64, null]",
        "[Id<`User>, `Id]",
        "[Id<U>, Id<`User>]",
        "[`U(Id<`User>), `O(Id<`Order>)]",
        "CustomWrap",
        "[i64, Error<string>]",
        "Error<[i64, string]>",
    ] {
        let t = parsed(&env, ok_ty);
        assert!(holds(&env, &pack, &t).unwrap(), "PackData should admit {ok_ty}");
    }

    // Refused by PackData: non-Data types and colliding abstract unions.
    for bad_ty in [
        "fn(i64) -> i64",
        "&i64",
        "&mut i64",
        "NoCast",
        "[Id<`User>, Id<`Order>]",
        "[Box<i64>, Box<string>]",
        "Array<[Id<`User>, Id<`Order>]>",
        "List<[Id<`User>, Id<`Order>]>",
        "(i64, [Id<`User>, Id<`Order>])",
        "{k: [Id<`User>, Id<`Order>]}",
        "Map<[Id<`User>, Id<`Order>], i64>",
        "Map<i64, [Id<`User>, Id<`Order>]>",
        "`Tag([Id<`User>, Id<`Order>])",
        "Error<[Id<`User>, Id<`Order>]>",
        "Wrap",
    ] {
        let t = parsed(&env, bad_ty);
        assert!(!holds(&env, &pack, &t).unwrap(), "PackData should refuse {bad_ty}");
    }

    let diff_mod_same_name =
        Type::Set(TypSlice::from_iter([ma_id_ty.clone(), mb_id_ty.clone()]));
    assert!(
        !holds(&env, &pack, &diff_mod_same_name).unwrap(),
        "PackData should refuse [ma::Id, mb::Id]"
    );
    assert!(holds(&env, &pack, &ma_id_ty).unwrap());
    assert!(holds(&env, &pack, &mb_id_ty).unwrap());

    // JsonData and TomlData also refuse non-Data types and colliding abstract unions in Error.
    for bad_text in ["fn(i64) -> i64", "&i64", "NoCast", "Error<[Id<`User>, Id<`Order>]>"]
    {
        let t = parsed(&env, bad_text);
        assert!(!holds(&env, &json, &t).unwrap(), "JsonData should refuse {bad_text}");
        assert!(!holds(&env, &toml, &t).unwrap(), "TomlData should refuse {bad_text}");
    }

    // Bound hierarchy: JsonData / TomlData <= PackData <= Data; Concrete <= Data.
    let mk_var = |name: &'static str, bounds: &[Type]| {
        Type::Rigid(RigidRef::single(
            ArcStr::from(name),
            bounds.iter().cloned(),
            [],
            Level::GENERIC,
            false,
            0,
        ))
    };
    let data_var = mk_var("d", &[data.clone()]);
    let conc_var = mk_var("c", &[concrete.clone()]);
    let pack_var = mk_var("p", &[pack.clone()]);
    let json_var = mk_var("j", &[json.clone()]);
    let toml_var = mk_var("t", &[toml.clone()]);

    // PackData <= Data, not vice versa; PackData incomparable with Concrete.
    assert!(holds_sealed(&env, &data, &pack_var).unwrap());
    assert!(!holds_sealed(&env, &pack, &data_var).unwrap());
    assert!(!holds_sealed(&env, &pack, &conc_var).unwrap());
    assert!(!holds_sealed(&env, &concrete, &pack_var).unwrap());

    // JsonData <= PackData <= Data; TomlData <= PackData <= Data.
    assert!(holds_sealed(&env, &pack, &json_var).unwrap());
    assert!(holds_sealed(&env, &data, &json_var).unwrap());
    assert!(holds_sealed(&env, &pack, &toml_var).unwrap());
    assert!(holds_sealed(&env, &data, &toml_var).unwrap());
    assert!(!holds_sealed(&env, &json, &pack_var).unwrap());
    assert!(!holds_sealed(&env, &toml, &pack_var).unwrap());
    assert!(!holds_sealed(&env, &json, &toml_var).unwrap());
    assert!(!holds_sealed(&env, &toml, &json_var).unwrap());

    // Sealed rigid variable interactions inside unions under PackData.
    let id_user = parsed(&env, "Id<`User>");
    let num_var = mk_var("n", &[parsed(&env, "[i64, f64]")]);
    let meters_var = mk_var("m", &[parsed(&env, "Meters")]);
    let feet_var = mk_var("f", &[parsed(&env, "Feet")]);
    let pack_var2 = mk_var("p2", &[pack.clone()]);
    let union2 = |a: Type, b: Type| Type::Set(TypSlice::from_iter([a, b]));

    assert!(
        !holds_sealed(&env, &pack, &union2(pack_var.clone(), id_user.clone())).unwrap()
    );
    assert!(
        holds_sealed_defer_rigid(&env, &pack, &union2(pack_var.clone(), id_user.clone()))
            .unwrap()
    );
    assert!(!holds_sealed(&env, &pack, &union2(pack_var.clone(), pack_var2)).unwrap());
    assert!(
        holds_sealed(&env, &pack, &union2(pack_var.clone(), pack_var.clone())).unwrap()
    );
    assert!(
        holds_sealed(&env, &pack, &union2(pack_var.clone(), parsed(&env, "null")))
            .unwrap()
    );
    assert!(
        holds_sealed(&env, &pack, &union2(pack_var.clone(), parsed(&env, "i64")))
            .unwrap()
    );
    assert!(
        holds_sealed(&env, &pack, &union2(pack_var.clone(), parsed(&env, "`A"))).unwrap()
    );
    assert!(
        holds_sealed(&env, &pack, &union2(num_var.clone(), id_user.clone())).unwrap()
    );
    assert!(
        holds_sealed(&env, &pack, &union2(meters_var.clone(), id_user.clone())).unwrap()
    );
    assert!(
        holds_sealed(&env, &pack, &union2(num_var.clone(), pack_var.clone())).unwrap()
    );
    assert!(holds_sealed(&env, &pack, &union2(meters_var, feet_var)).unwrap());

    // Aliased rigid vars (`type Alias<'x> = 'x`) in unions under sealed PackData.
    let alias_of = |arg: Type| {
        let t = Type::Ref(TypArc::new(TypeRef::new(
            root.clone(),
            ModPath::from(["Alias"]),
            TypSlice::from_iter([arg]),
            None,
            None,
        )));
        t.seed_refs(&env);
        t
    };
    let i64_var = mk_var("i", &[parsed(&env, "i64")]);
    assert!(
        !holds_sealed(&env, &pack, &union2(alias_of(pack_var.clone()), id_user.clone()))
            .unwrap()
    );
    assert!(
        holds_sealed(&env, &pack, &union2(alias_of(i64_var), id_user.clone())).unwrap()
    );

    // Unfilled `Type::App(c, a)` in sealed PackData unions and argument walk.
    let ctor_c = mk_var("c", &[]);
    let ctor_d = mk_var("d", &[]);
    let app = |c: &Type, a: Type| Type::App(TypArc::new(c.clone()), TypArc::new(a));
    let app_c_i64 = app(&ctor_c, parsed(&env, "i64"));
    let app_c_str = app(&ctor_c, parsed(&env, "string"));
    let app_d_str = app(&ctor_d, parsed(&env, "string"));
    let colliding = parsed(&env, "[Id<`User>, Id<`Order>]");
    assert!(!holds_sealed(&env, &pack, &union2(app_c_i64.clone(), id_user)).unwrap());
    assert!(!holds_sealed(&env, &pack, &union2(app_c_i64.clone(), app_c_str)).unwrap());
    assert!(!holds_sealed(&env, &pack, &union2(app_c_i64.clone(), app_d_str)).unwrap());
    assert!(holds_sealed(&env, &pack, &union2(app_c_i64.clone(), app_c_i64)).unwrap());
    assert!(!holds_sealed(&env, &pack, &app(&ctor_c, colliding)).unwrap());
    assert!(!holds_sealed(&env, &pack, &app(&ctor_c, data_var)).unwrap());
    assert!(holds_sealed(&env, &pack, &app(&ctor_c, pack_var)).unwrap());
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
    let (sub, _) = sub.skolemize_open(Level::TOP);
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
    let t_i64 = Type::Ref(TypArc::new(TypeRef::synthetic(
        root.clone(),
        ModPath::from(["T"]),
        TypSlice::from_iter([]),
    )));
    t_i64.seed_refs(&env);
    env.import(&root, "T", mk_imp(&b_scope), true).unwrap();
    let t_str = Type::Ref(TypArc::new(TypeRef::synthetic(
        root.clone(),
        ModPath::from(["T"]),
        TypSlice::from_iter([]),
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
    let app = Type::App(
        TypArc::new(Type::Bottom),
        TypArc::new(Type::Primitive(Typ::I64.into())),
    );
    let u = Type::Set(TypSlice::from_iter([
        Type::Primitive(Typ::String.into()),
        app.clone(),
    ]));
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
    let base_ref = Type::Ref(TypArc::new(TypeRef {
        scope: scope.clone(),
        name: ModPath::from(["Base"]),
        params: TypSlice::default(),
        pos: None,
        ori: None,
        resolved: Default::default(),
    }));
    let sub_ref = Type::Ref(TypArc::new(TypeRef {
        scope,
        name: ModPath::from(["Sub"]),
        params: TypSlice::default(),
        pos: None,
        ori: None,
        resolved: Default::default(),
    }));

    // 1. `[Base, i64] >= Sub` (trait sub on left against union sup containing supertrait).
    let base_or_i64 = Type::Set(TypSlice::from_iter([
        base_ref.clone(),
        Type::Primitive(Typ::I64.into()),
    ]));
    assert!(holds(&env, &base_or_i64, &sub_ref).unwrap());
    assert!(!holds(&env, &Type::Primitive(Typ::I64.into()), &sub_ref).unwrap());

    // 2. Rigid variable with lower bound holds that lower bound in Decided too.
    let rigid = Type::Rigid(RigidRef::single(
        literal!("r"),
        [],
        [Type::Primitive(Typ::I64.into())],
        Level::TOP,
        false,
        0,
    ));
    assert!(holds(&env, &rigid, &Type::Primitive(Typ::I64.into())).unwrap());

    // 3. `Primitive(Array) <= [Array<'x>, i64]` succeeds in Solving too.
    let _check = bounds::Check::begin();
    let x = crate::typ::TVar::empty_named(literal!("_x"));
    let union = Type::Set(TypSlice::from_iter([
        Type::Array(TypArc::new(Type::TVar(x.clone()))),
        Type::Primitive(Typ::I64.into()),
    ]));
    let prim_arr = Type::Primitive(Typ::Array.into());
    union.check_contains(&env, &prim_arr).unwrap();
    bounds::end(&env).unwrap();
    assert_eq!(x.binding(), Some(Type::Any));
}

#[test]
fn rigid_group_and_inner_scheme_graph_locals_do_not_collide() {
    use crate::{
        LambdaId,
        typ::{FnArgKind, FnArgType, RigidGroup, SchemeGraph, TVar},
    };
    use arcstr::literal;

    let outer = TVar::empty_named(literal!("a"));
    outer.set_level(Level::Def { depth: 1, owner: LambdaId::new() });
    let inner = TVar::empty_generic(literal!("b"));
    inner.add_cell_constraint(Type::TVar(outer.clone()));
    inner.generalize();

    let inner_fn = Type::Fn(TypArc::new(FnType {
        args: TypSlice::from_iter([FnArgType {
            kind: FnArgKind::Positional { name: None },
            typ: Type::TVar(inner.clone()),
        }]),
        rtype: Type::TVar(inner),
        ..FnType::default()
    }));
    let sealed_inner = SchemeGraph::seal(&inner_fn).typ;
    outer.add_cell_constraint(sealed_inner);

    let built = RigidGroup::from_tvars(&[outer], None, false, 0);
    assert_eq!(built.rigids.len(), 1);
    let bounds = built.rigids[0].bounds();
    assert_eq!(bounds.len(), 1);
    let Type::Fn(ft) = &bounds[0] else {
        panic!("expected hydrated inner FnType, got {}", bounds[0]);
    };
    let Type::Scheme(sr) = &ft.rtype else {
        panic!("expected inner SchemeRef, got {}", ft.rtype);
    };
    let inner_bounds = sr.bounds();
    assert_eq!(inner_bounds.len(), 1);
    let Type::Rigid(r) = &inner_bounds[0] else {
        panic!("expected outer Rigid inside inner SchemeRef, got {}", inner_bounds[0]);
    };
    assert_eq!(r.group_id(), built.id);
}

#[test]
fn mutually_cyclic_scheme_graphs_zonk_without_leaving_tvars() {
    use crate::typ::{SchemeGraph, TVar, ZonkMemo};
    use arcstr::literal;

    let a = TVar::empty_generic(literal!("a"));
    let b = TVar::empty_generic(literal!("b"));
    let c = TVar::empty_generic(literal!("c"));
    let d = TVar::empty_generic(literal!("d"));

    a.add_cell_constraint(Type::Array(TypArc::new(Type::TVar(b.clone()))));
    c.add_cell_constraint(Type::Array(TypArc::new(Type::TVar(d.clone()))));
    a.generalize();
    c.generalize();

    let sa = SchemeGraph::seal_declared(&Type::TVar(a));
    let sc = SchemeGraph::seal_declared(&Type::TVar(c));

    // Close a mutual cycle across the two SchemeGraphs via their external TVars.
    b.bind(sc.clone());
    d.bind(sa.clone());

    let mut memo = ZonkMemo::input_end();
    let mut z = sa;
    z.zonk(&mut memo);

    assert!(
        !z.has_tvar(),
        "zonked mutually cyclic SchemeGraphs must not retain raw TVars: {z}"
    );
    let Type::Scheme(sr) = &z else { panic!("expected SchemeRef, got {z}") };
    assert!(
        !sr.graph.has_external_vars(),
        "merged cyclic SchemeGraph must have no external vars"
    );
}

#[test]
fn part_key_and_same_node_distinguish_variant_and_abstract() {
    use crate::{
        expr::{ModPath, WrittenAt},
        typ::AbstractId,
    };
    use arcstr::literal;

    let va = Type::Variant(literal!("A"), TypSlice::default(), WrittenAt::default());
    let vb = Type::Variant(literal!("B"), TypSlice::default(), WrittenAt::default());
    assert_eq!(va.part_key(), None);
    assert_eq!(vb.part_key(), None);
    assert!(!va.same_node(&vb));
    assert!(!va.same_node(&va));

    let shared = TypSlice::from_iter([Type::Primitive(Typ::I64.into())]);
    let va1 = Type::Variant(literal!("A"), shared.clone(), WrittenAt::default());
    let vb1 = Type::Variant(literal!("B"), shared.clone(), WrittenAt::default());
    assert!(va1.part_key().is_some());
    assert_ne!(va1.part_key(), vb1.part_key());
    assert!(!va1.same_node(&vb1));
    assert!(va1.same_node(&va1));

    let id1 = AbstractId::of(&ModPath::root(), "A1");
    let id2 = AbstractId::of(&ModPath::root(), "A2");
    let aa = Type::Abstract { id: id1, params: TypSlice::default() };
    let ab = Type::Abstract { id: id2, params: TypSlice::default() };
    assert_eq!(aa.part_key(), None);
    assert_eq!(ab.part_key(), None);
    assert!(!aa.same_node(&ab));
    assert!(!aa.same_node(&aa));

    let aa1 = Type::Abstract { id: id1, params: shared.clone() };
    let ab1 = Type::Abstract { id: id2, params: shared };
    assert!(aa1.part_key().is_some());
    assert_ne!(aa1.part_key(), ab1.part_key());
    assert!(!aa1.same_node(&ab1));
    assert!(aa1.same_node(&aa1));
}

#[test]
fn decided_negative_cache_not_poisoned_by_through_cycle() {
    use crate::{
        LambdaId,
        typ::{RigidGroup, TVar},
    };
    use arcstr::literal;

    let (env, _) = typed(&[], "null");
    let a = TVar::empty_named(literal!("a"));
    let b = TVar::empty_named(literal!("b"));
    a.set_level(Level::Def { depth: 1, owner: LambdaId::new() });
    b.set_level(Level::Def { depth: 1, owner: LambdaId::new() });
    a.add_cell_constraint(Type::TVar(b.clone()));
    a.add_cell_constraint(Type::Primitive(Typ::I64.into()));
    b.add_cell_constraint(Type::TVar(a.clone()));
    let built = RigidGroup::from_tvars(&[a, b], None, false, 0);
    let ra = Type::Rigid(built.rigids[0].clone());
    let rb = Type::Rigid(built.rigids[1].clone());
    let i64_t = Type::Primitive(Typ::I64.into());
    let sub_t = Type::Tuple(TypSlice::from_iter([
        Type::Array(TypArc::new(rb)),
        Type::Array(TypArc::new(ra)),
    ]));
    let sup_t = Type::Tuple(TypSlice::from_iter([
        Type::Array(TypArc::new(i64_t.clone())),
        Type::Array(TypArc::new(i64_t)),
    ]));
    assert!(holds(&env, &sup_t, &sub_t).unwrap());
}

#[test]
fn rewrite_memo_distinguishes_shared_slice_variant_and_abstract() {
    use crate::{
        LambdaId,
        expr::{ModPath, WrittenAt},
        typ::{AbstractId, RewriteMemo, RigidGroup, SchemeGraph, SchemeRemapMap, TVar},
    };
    use arcstr::literal;

    let v = TVar::empty_generic(literal!("a"));
    v.generalize();
    let sealed = SchemeGraph::seal(&Type::TVar(v.clone()));
    let shared = TypSlice::from_iter([Type::TVar(v)]);
    let va = Type::Variant(literal!("A"), shared.clone(), WrittenAt::default());
    let vb = Type::Variant(literal!("B"), shared.clone(), WrittenAt::default());
    let id1 = AbstractId::of(&ModPath::root(), "A1");
    let id2 = AbstractId::of(&ModPath::root(), "A2");
    let aa = Type::Abstract { id: id1, params: shared.clone() };
    let ab = Type::Abstract { id: id2, params: shared };

    let mut graphs = sealed.graphs.clone();
    let mut memo = RewriteMemo::new();
    let sa = va.seal_with_memo(&sealed.map, &mut graphs, &mut memo).unwrap();
    let sb = vb.seal_with_memo(&sealed.map, &mut graphs, &mut memo).unwrap();
    let saa = aa.seal_with_memo(&sealed.map, &mut graphs, &mut memo).unwrap();
    let sab = ab.seal_with_memo(&sealed.map, &mut graphs, &mut memo).unwrap();
    assert!(matches!(&sa, Type::Variant(tag, _, _) if &**tag == "A"), "{sa}");
    assert!(matches!(&sb, Type::Variant(tag, _, _) if &**tag == "B"), "{sb}");
    assert!(matches!(&saa, Type::Abstract { id, .. } if *id == id1), "{saa}");
    assert!(matches!(&sab, Type::Abstract { id, .. } if *id == id2), "{sab}");

    let rvar = TVar::empty_named(literal!("r"));
    rvar.set_level(Level::Def { depth: 1, owner: LambdaId::new() });
    let built = RigidGroup::from_tvars(&[rvar], None, false, 0);
    let rep = vec![TVar::empty_named(literal!("r"))];
    let rshared = TypSlice::from_iter([Type::Rigid(built.rigids[0].clone())]);
    let rva = Type::Variant(literal!("A"), rshared.clone(), WrittenAt::default());
    let rvb = Type::Variant(literal!("B"), rshared.clone(), WrittenAt::default());
    let raa = Type::Abstract { id: id1, params: rshared.clone() };
    let rab = Type::Abstract { id: id2, params: rshared };

    let mut ugraphs = SchemeRemapMap::default();
    let mut umemo = RewriteMemo::new();
    let ua = rva.unskolemize_memo(built.id, &rep, &mut ugraphs, &mut umemo).unwrap();
    let ub = rvb.unskolemize_memo(built.id, &rep, &mut ugraphs, &mut umemo).unwrap();
    let uaa = raa.unskolemize_memo(built.id, &rep, &mut ugraphs, &mut umemo).unwrap();
    let uab = rab.unskolemize_memo(built.id, &rep, &mut ugraphs, &mut umemo).unwrap();
    assert!(matches!(&ua, Type::Variant(tag, _, _) if &**tag == "A"), "{ua}");
    assert!(matches!(&ub, Type::Variant(tag, _, _) if &**tag == "B"), "{ub}");
    assert!(matches!(&uaa, Type::Abstract { id, .. } if *id == id1), "{uaa}");
    assert!(matches!(&uab, Type::Abstract { id, .. } if *id == id2), "{uab}");
}

#[test]
fn seal_reachable_cells_memo_pins_dropped_fntypes_against_aba() {
    use crate::typ::{
        FnArgKind, FnArgType, FnType, RewriteMemo, SchemeGraph, TVar,
        seal_reachable_cells_memo,
    };
    use arcstr::literal;

    let g = TVar::empty_generic(literal!("g"));
    g.generalize();
    let sealed = SchemeGraph::seal(&Type::TVar(g.clone()));
    let i64_t = Type::Primitive(Typ::I64.into());
    let mk_fn = |param: &str, rtype: Type| {
        Type::Fn(TypArc::new(FnType {
            args: TypSlice::from_iter([FnArgType {
                kind: FnArgKind::Positional { name: Some(ArcStr::from(param)) },
                typ: i64_t.clone(),
            }]),
            vargs: None,
            rtype,
            throws: Type::Bottom,
            explicit_throws: false,
            quantifiers: triomphe::Arc::from_iter([]),
            bounds: TypSlice::default(),
            lambda_ids: Default::default(),
        }))
    };

    // Alternating single-ref FnType bindings and indirect TVar wrappers exercise
    // allocator reuse across in-place `c.set_binding` updates sharing one memo.
    let mut pairs = Vec::new();
    let mut extra = Vec::new();
    for _ in 0..64 {
        let inner = TVar::empty_named(literal!("_inner"));
        inner.bind(mk_fn("x5", Type::TVar(g.clone())));
        let outer = TVar::empty_named(literal!("_outer"));
        outer.bind(mk_fn("b4", Type::TVar(inner.clone())));
        let alias = TVar::empty_named(literal!("_alias"));
        alias.bind(Type::TVar(outer.clone()));
        extra.push(inner.clone());
        extra.push(outer.clone());
        extra.push(alias.clone());
        pairs.push((inner, outer, alias));
    }

    let mut graphs = sealed.graphs.clone();
    let mut memo = RewriteMemo::new();
    seal_reachable_cells_memo(&[], &extra, &sealed.map, &mut graphs, &mut memo);
    for (_, outer, alias) in &pairs {
        let alias_t = Type::TVar(alias.clone());
        let sealed_alias = alias_t
            .seal_with_memo(&sealed.map, &mut graphs, &mut memo)
            .unwrap_or_else(|| alias_t.resolve_tvars());
        let Type::Fn(ref ft) = sealed_alias.resolve_tvars() else {
            panic!("expected fn(b4: i64) -> ..., got {sealed_alias}");
        };
        assert_eq!(
            ft.args[0].kind,
            FnArgKind::Positional { name: Some(literal!("b4")) },
            "outer fn corrupted by ABA memo reuse: {ft} (outer={})",
            Type::TVar(outer.clone()).resolve_tvars(),
        );
    }
}

#[test]
fn shared_slice_variants_and_abstracts_do_not_collide() {
    use crate::{
        expr::{ModPath, WrittenAt},
        typ::{AbstractId, PinnedNodeMap, PinnedNodeSet, bounds},
    };
    use arcstr::literal;

    let env = Env::default();
    let shared = TypSlice::from_iter([Type::Primitive(Typ::I64.into())]);
    let va = Type::Variant(literal!("A"), shared.clone(), WrittenAt::default());
    let vb = Type::Variant(literal!("B"), shared.clone(), WrittenAt::default());
    let id1 = AbstractId::of(&ModPath::root(), "SharedA1");
    let id2 = AbstractId::of(&ModPath::root(), "SharedA2");
    let aa = Type::Abstract { id: id1, params: shared.clone() };
    let ab = Type::Abstract { id: id2, params: shared.clone() };

    assert_ne!(va.node_key(), vb.node_key());
    assert_ne!(aa.node_key(), ab.node_key());
    assert_ne!(va.node_key(), aa.node_key());
    assert!(!va.same_node(&vb));
    assert!(!aa.same_node(&ab));
    assert!(!va.same_node(&aa));

    // Decided subtyping (exercises Decided::idents with shared slices)
    assert!(!holds(&env, &va, &vb).unwrap());
    assert!(!holds(&env, &vb, &va).unwrap());
    assert!(!holds(&env, &aa, &ab).unwrap());
    assert!(!holds(&env, &ab, &aa).unwrap());
    let t_ab = Type::Tuple(TypSlice::from_iter([va.clone(), vb.clone()]));
    let t_aa = Type::Tuple(TypSlice::from_iter([va.clone(), va.clone()]));
    assert!(!holds(&env, &t_ab, &t_aa).unwrap());
    assert!(!holds(&env, &t_aa, &t_ab).unwrap());
    let a_ab = Type::Tuple(TypSlice::from_iter([aa.clone(), ab.clone()]));
    let a_aa = Type::Tuple(TypSlice::from_iter([aa.clone(), aa.clone()]));
    assert!(!holds(&env, &a_ab, &a_aa).unwrap());
    assert!(!holds(&env, &a_aa, &a_ab).unwrap());

    // Bounds relate (exercises one_node fast path)
    let mut check = bounds::Check::begin();
    assert!(va.check_contains(&env, &vb).and_then(|()| check.end(&env)).is_err());
    let mut check = bounds::Check::begin();
    assert!(aa.check_contains(&env, &ab).and_then(|()| check.end(&env)).is_err());
    let mut check = bounds::Check::begin();
    assert!(va.check_contains(&env, &va).and_then(|()| check.end(&env)).is_ok());
    let mut check = bounds::Check::begin();
    assert!(aa.check_contains(&env, &aa).and_then(|()| check.end(&env)).is_ok());

    // Structural equality and PinnedNodeSet / PinnedNodeMap pinning + separation
    assert!(!crate::typ::strictly_identical(&va, &vb));
    assert!(!crate::typ::strictly_identical(&aa, &ab));

    let base_rc = TypSlice::strong_count(&shared);
    {
        let mut set = PinnedNodeSet::new();
        assert!(set.visit_node(&va));
        assert!(!set.visit_node(&va));
        assert!(set.visit_node(&vb));
        assert!(set.visit_node(&aa));
        assert!(set.visit_node(&ab));
        assert!(TypSlice::strong_count(&shared) > base_rc);

        let mut map = PinnedNodeMap::new();
        map.insert_node(&va, 1u32);
        map.insert_node(&vb, 2u32);
        map.insert_node(&aa, 3u32);
        map.insert_node(&ab, 4u32);
        assert_eq!(map.get_node(&va), Some(&1));
        assert_eq!(map.get_node(&vb), Some(&2));
        assert_eq!(map.get_node(&aa), Some(&3));
        assert_eq!(map.get_node(&ab), Some(&4));
    }
    assert_eq!(TypSlice::strong_count(&shared), base_rc);
}

#[test]
fn cmp_memo_pins_fn_constraints_against_aba() {
    use std::cmp::Ordering;

    let (env, _) = typed(&[], "null");
    let f_i64 = parsed(&env, "fn<'a: i64>(x: 'a) -> 'a");
    let f_str = parsed(&env, "fn<'a: string>(x: 'a) -> 'a");
    let f_any = parsed(&env, "fn<'a: Any>(x: 'a) -> 'a");

    // Repeatedly build fresh compound types holding distinct constrained FnTypes
    // so constraint_view() allocations churn during a single recursive eq/cmp.
    let left = Type::Tuple(TypSlice::from_iter(
        (0..32).map(|i| if i % 2 == 0 { f_i64.clone() } else { f_str.clone() }),
    ));
    let right = Type::Tuple(TypSlice::from_iter(
        (0..32).map(|i| if i % 2 == 0 { f_i64.clone() } else { f_any.clone() }),
    ));
    assert_ne!(left, right);
    assert_eq!(left, left.clone());
    assert_eq!(right, right.clone());
    let ord = left.cmp(&right);
    assert_ne!(ord, Ordering::Equal);
    assert_eq!(right.cmp(&left), ord.reverse());
}

#[test]
fn variable_outside_functions_distinguishes_typedef_instantiations_and_memoizes_dags() {
    let (env, _) = typed(
        &[
            ("Wrap<'x>", "{v: 'x}"),
            ("Pair<'x>", "{a: Wrap<i64>, b: Wrap<'x>}"),
            ("Fn0<'x>", "fn(x: 'x) -> 'x"),
            ("D1<'x>", "{f: Fn0<'x>, g: Fn0<'x>}"),
            ("D2<'x>", "{f: D1<'x>, g: D1<'x>}"),
            ("D3<'x>", "{f: D2<'x>, g: D2<'x>}"),
            ("D4<'x>", "{f: D3<'x>, g: D3<'x>}"),
            ("D5<'x>", "{f: D4<'x>, g: D4<'x>}"),
            ("D6<'x>", "{f: D5<'x>, g: D5<'x>}"),
            ("D7<'x>", "{f: D6<'x>, g: D6<'x>}"),
            ("D8<'x>", "{f: D7<'x>, g: D7<'x>}"),
            ("D9<'x>", "{f: D8<'x>, g: D8<'x>}"),
            ("D10<'x>", "{f: D9<'x>, g: D9<'x>}"),
            ("D11<'x>", "{f: D10<'x>, g: D10<'x>}"),
            ("D12<'x>", "{f: D11<'x>, g: D11<'x>}"),
            ("D13<'x>", "{f: D12<'x>, g: D12<'x>}"),
            ("D14<'x>", "{f: D13<'x>, g: D13<'x>}"),
            ("D15<'x>", "{f: D14<'x>, g: D14<'x>}"),
            ("D16<'x>", "{f: D15<'x>, g: D15<'x>}"),
            ("D17<'x>", "{f: D16<'x>, g: D16<'x>}"),
            ("D18<'x>", "{f: D17<'x>, g: D17<'x>}"),
            ("D19<'x>", "{f: D18<'x>, g: D18<'x>}"),
            ("D20<'x>", "{f: D19<'x>, g: D19<'x>}"),
        ],
        "null",
    );
    // Distinct instantiations of Wrap (Wrap<i64> then Wrap<'a>) must not
    // ABA-collide after Wrap<i64>'s transient expansion drops.
    for _ in 0..32 {
        let p = parsed(&env, "Pair<'a>");
        assert_eq!(p.variable_outside_functions(&env).as_deref(), Some("a"));
    }
    // Deep binary typedef DAG where 'a only appears inside Fn0 terminates in O(depth).
    let d20 = parsed(&env, "D20<'a>");
    assert_eq!(d20.variable_outside_functions(&env), None);
}

#[test]
fn typedef_check_application_and_hold_bounds_skip_type_param() {
    use crate::expr::{ModPath, TypeDefBody, parser::parse_type};
    use arcstr::literal;
    use triomphe::Arc;

    let root = ModPath::root();
    let (mut env, _) = typed(&[("Number", "[i64, f64]")], "null");
    let def_with = |env: &mut Env, name: &str, bound: Option<&str>, body: &str| {
        let b = bound.map(|s| parse_type(s).unwrap().scope_refs(&root));
        let body = parse_type(body).unwrap().scope_refs(&root);
        env.deftype(
            &root,
            name,
            Arc::from_iter([(literal!("a"), b)]),
            &TypeDefBody::Alias(body),
            true,
            None,
            Default::default(),
            Default::default(),
            Arc::new(Default::default()),
        )
        .unwrap();
    };
    def_with(&mut env, "Point", Some("Number"), "{x: 'a, y: 'a}");
    def_with(&mut env, "Line", Some("Number"), "{from: Point<'a>, to: Point<'a>}");
    def_with(&mut env, "LineUnbounded", None, "{from: Point<'a>}");
    def_with(&mut env, "Tree", Some("Number"), "[`Leaf, `Node('a, Tree<'a>)]");
    def_with(&mut env, "OptNum", Some("[Number, null]"), "{v: 'a}");
    def_with(&mut env, "WrapOpt", None, "OptNum<['a, null]>");

    let param0 = Type::Param(literal!("a"));
    let point_param = TypeRef {
        scope: root.clone(),
        name: ModPath::from(["Point"]),
        params: TypSlice::from_iter([param0.clone()]),
        pos: None,
        ori: None,
        resolved: Default::default(),
    };
    let opt_param = TypeRef {
        scope: root,
        name: ModPath::from(["OptNum"]),
        params: TypSlice::from_iter([Type::Set(TypSlice::from_iter([
            param0,
            Type::Primitive(Typ::Null.into()),
        ]))]),
        pos: None,
        ori: None,
        resolved: Default::default(),
    };
    crate::typ::bounds::scoped(|| {
        point_param.check_application(&env).unwrap();
        opt_param.check_application(&env).unwrap();
        let point_def = point_param.resolve_peek(&env).unwrap();
        assert!(point_param.hold_bounds_of(&env, &point_def, true).unwrap());
        assert!(point_param.hold_bounds_of(&env, &point_def, false).unwrap());
        let opt_def = opt_param.resolve_peek(&env).unwrap();
        assert!(opt_param.hold_bounds_of(&env, &opt_def, true).unwrap());
        assert!(opt_param.hold_bounds_of(&env, &opt_def, false).unwrap());

        // Valid concrete instantiations succeed through expansion.
        assert!(parsed(&env, "Line<f64>").lookup_ref(&env).is_ok());
        assert!(parsed(&env, "Tree<i64>").lookup_ref(&env).is_ok());
        assert!(parsed(&env, "LineUnbounded<f64>").lookup_ref(&env).is_ok());
        let wrap_ok = parsed(&env, "WrapOpt<i64>").lookup_ref(&env).unwrap();
        assert!(wrap_ok.lookup_ref(&env).is_ok());

        // Invalid concrete instantiations are still rejected on expansion.
        let line_bad = parsed(&env, "LineUnbounded<string>").lookup_ref(&env).unwrap();
        let Type::Struct(ref fields) = line_bad else { panic!("expected struct") };
        assert!(fields[0].1.lookup_ref(&env).is_err());
        let wrap_bad = parsed(&env, "WrapOpt<string>").lookup_ref(&env).unwrap();
        assert!(wrap_bad.lookup_ref(&env).is_err());
    });
}

#[test]
fn below_upper_preserves_declared_var_and_blocks_trait_into_open_cell() {
    use crate::{
        SourcePosition,
        expr::{ModPath, Origin},
        typ::{TVar, bounds, tvar::Level},
    };
    use arcstr::literal;
    use triomphe::Arc;

    let (mut env, _) = typed(&[("Number", "[i64, f64]")], "null");
    let scope = ModPath::root();
    let pos = SourcePosition::default();
    let ori = Arc::new(Origin::default());
    env.deftrait(&scope, &literal!("Tr"), &[], false, std::iter::empty(), None, pos, ori)
        .unwrap();
    let tr_ref = Type::Ref(TypArc::new(TypeRef {
        scope,
        name: ModPath::from(["Tr"]),
        params: TypSlice::default(),
        pos: None,
        ori: None,
        resolved: Default::default(),
    }));
    let null_t = Type::Primitive(Typ::Null.into());

    // Rigid `'a: Number` and `'a: Any` into `['q, null]` give `'a` itself to `'q`.
    for bound in [parsed(&env, "Number"), Type::Any] {
        let mut check = bounds::Check::begin();
        let a = Type::Rigid(RigidRef::single(
            literal!("a"),
            [bound],
            [],
            Level::TOP,
            false,
            0,
        ));
        let q = TVar::empty_named(literal!("_q"));
        let opt_q =
            Type::Set(TypSlice::from_iter([Type::TVar(q.clone()), null_t.clone()]));
        opt_q.check_contains(&env, &a).unwrap();
        a.check_contains(&env, &Type::TVar(q)).unwrap();
        check.end(&env).unwrap();
    }

    // Rigid `'a: [i64, null]` into `['q, null]` still splits `null` out.
    {
        let mut check = bounds::Check::begin();
        let a = Type::Rigid(RigidRef::single(
            literal!("a"),
            [parsed(&env, "[i64, null]")],
            [],
            Level::TOP,
            false,
            0,
        ));
        let q = TVar::empty_named(literal!("_q"));
        let opt_q =
            Type::Set(TypSlice::from_iter([Type::TVar(q.clone()), null_t.clone()]));
        opt_q.check_contains(&env, &a).unwrap();
        check.end(&env).unwrap();
        assert_eq!(q.binding(), Some(Type::Primitive(Typ::I64.into())));
    }

    // Rigid `'a: Array<i64>` into `[Array<'q>, null]` still matches `Array<'q>`.
    {
        let mut check = bounds::Check::begin();
        let a = Type::Rigid(RigidRef::single(
            literal!("a"),
            [parsed(&env, "Array<i64>")],
            [],
            Level::TOP,
            false,
            0,
        ));
        let q = TVar::empty_named(literal!("_q"));
        let arr_opt = Type::Set(TypSlice::from_iter([
            Type::Array(TypArc::new(Type::TVar(q.clone()))),
            null_t.clone(),
        ]));
        arr_opt.check_contains(&env, &a).unwrap();
        check.end(&env).unwrap();
        assert_eq!(q.binding(), Some(Type::Primitive(Typ::I64.into())));
    }

    // A trait ref never flows into a bare open value cell (directly or in a union).
    {
        let mut check = bounds::Check::begin();
        let q = TVar::empty_named(literal!("_q"));
        let res = Type::TVar(q).check_contains(&env, &tr_ref);
        assert!(res.is_err());
        let _ = check.end(&env);
    }
    {
        let mut check = bounds::Check::begin();
        let q = TVar::empty_named(literal!("_q"));
        let opt_q = Type::Set(TypSlice::from_iter([Type::TVar(q), null_t]));
        let res = opt_q.check_contains(&env, &tr_ref);
        assert!(res.is_err());
        let _ = check.end(&env);
    }
}

#[test]
fn union_holds_app_handles_deep_parametrized_union_dag() {
    const DEPTH: usize = 40;
    let mut defs: Vec<(String, String)> = vec![
        ("L0<'t, 'u>".into(), "['t, 'u]".into()),
        ("M0<'t, 'u>".into(), "['t, 'u]".into()),
    ];
    for i in 1..=DEPTH {
        let p = i - 1;
        defs.push((format!("L{i}<'t, 'u>"), format!("[L{p}<'t, 'u>, M{p}<'t, 'u>]")));
        defs.push((format!("M{i}<'t, 'u>"), format!("[L{p}<'t, 'u>, M{p}<'t, 'u>]")));
    }
    let def_refs: Vec<(&str, &str)> =
        defs.iter().map(|(k, v)| (k.as_str(), v.as_str())).collect();
    let (env, _) = typed(&def_refs, "null");

    let plain = parsed(&env, &format!("L{DEPTH}<i64, string>"));
    assert!(!ref_holds_app_union(&env, &plain).unwrap());

    let app =
        Type::App(TypArc::new(parsed(&env, "i64")), TypArc::new(parsed(&env, "string")));
    let Type::Ref(ref tr) = plain else { unreachable!() };
    let with_app = Type::Ref(TypArc::new(TypeRef {
        params: TypSlice::from_iter([parsed(&env, "i64"), app]),
        ..(**tr).clone()
    }));
    assert!(ref_holds_app_union(&env, &with_app).unwrap());
}

#[test]
fn app_search_handles_mutual_cycles_shared_sets_and_over_64_params() {
    let (env, _) = typed(
        &[
            ("Box<'a>", "Array<'a>"),
            ("KeepSecond<'a, 'b>", "[Array<'a>, 'b]"),
            ("Loop1<'t>", "[Box<Loop2<'t>>, 't]"),
            ("Loop2<'t>", "[Loop1<'t>, i64]"),
            ("Dead1<'t>", "[Box<Dead2<'t>>, i64]"),
            ("Dead2<'t>", "[Dead1<'t>, string]"),
        ],
        "null",
    );
    let app =
        Type::App(TypArc::new(parsed(&env, "i64")), TypArc::new(parsed(&env, "string")));

    let replace_arg = |base: &Type, args: Vec<Type>| match base {
        Type::Ref(tr) => Type::Ref(TypArc::new(TypeRef {
            params: TypSlice::from_iter(args),
            ..(**tr).clone()
        })),
        _ => unreachable!(),
    };

    // Mutual cycle in arg 0 must not poison `(Loop2, 1)` for arg 1.
    let loop1_app = replace_arg(&parsed(&env, "Loop1<i64>"), vec![app.clone()]);
    let loop2_app = replace_arg(&parsed(&env, "Loop2<i64>"), vec![app.clone()]);
    let ks_cycle =
        replace_arg(&parsed(&env, "KeepSecond<i64, i64>"), vec![loop1_app, loop2_app]);
    assert!(ref_holds_app_union(&env, &ks_cycle).unwrap());

    // Mutual cycle without any app returns false.
    let dead1_app = replace_arg(&parsed(&env, "Dead1<i64>"), vec![app.clone()]);
    assert!(!ref_holds_app_union(&env, &dead1_app).unwrap());

    // Shared Type::Set argument appearing in both positions keeps its `true` result.
    let shared_set = Type::Set(TypSlice::from_iter([app.clone(), parsed(&env, "i64")]));
    let ks_shared = replace_arg(
        &parsed(&env, "KeepSecond<i64, i64>"),
        vec![shared_set.clone(), shared_set],
    );
    assert!(ref_holds_app_union(&env, &ks_shared).unwrap());

    // Over 64 parameters: `App` passed in parameter 65 is preserved through `body_has_app`.
    let ps = (0..66).map(|i| format!("'p{i}")).collect::<Vec<_>>().join(", ");
    let def_lhs = format!("Wide<{ps}>");
    let def_rhs = format!(
        "[{}, 'p65]",
        (0..65).map(|i| format!("Array<'p{i}>")).collect::<Vec<_>>().join(", ")
    );
    let wrap_lhs = format!("WrapWide<{ps}>");
    let wrap_rhs = format!("Wide<{ps}>");
    let (env_wide, _) = typed(&[(&def_lhs, &def_rhs), (&wrap_lhs, &wrap_rhs)], "null");
    let sixty_six_i64 = vec!["i64"; 66].join(", ");
    let base_wide = parsed(&env_wide, &format!("WrapWide<{sixty_six_i64}>"));
    assert!(!ref_holds_app_union(&env_wide, &base_wide).unwrap());
    let mut wide_args: Vec<Type> = (0..65).map(|_| parsed(&env_wide, "i64")).collect();
    wide_args.push(app);
    let wide_with_app = replace_arg(&base_wide, wide_args);
    assert!(ref_holds_app_union(&env_wide, &wide_with_app).unwrap());
}

#[test]
fn below_upper_does_not_poison_shared_ref_across_bounds() {
    use crate::typ::{TVar, bounds};
    use arcstr::literal;
    let (env, _) = typed(
        &[
            ("S<'t>", "[i64, 't]"),
            ("U0", "[S<string>, fn(x: i64) -> i64]"),
            ("U1", "[S<string>, bool]"),
        ],
        "null",
    );
    let mut check = bounds::Check::begin();
    let a = Type::Rigid(RigidRef::single(
        literal!("a"),
        [parsed(&env, "U0"), parsed(&env, "U1"), Type::Bound(Bound::Data)],
        [],
        Level::TOP,
        false,
        0,
    ));
    let x = TVar::empty_named(literal!("_x"));
    x.write_cell(|c| c.above.push_declared(Type::Bound(Bound::Data)));
    let sup =
        Type::Set(TypSlice::from_iter([parsed(&env, "i64"), Type::TVar(x.clone())]));
    sup.check_contains(&env, &a).unwrap();
    Type::TVar(x.clone()).check_contains(&env, &parsed(&env, "string")).unwrap();
    parsed(&env, "[string, bool]").check_contains(&env, &Type::TVar(x)).unwrap();
    check.end(&env).unwrap();
}

#[test]
fn alias_into_ctor_union_and_ctor_into_nested_alias() {
    use crate::{
        BindId, SourcePosition,
        env::{ImplDef, TraitMethodSig},
        expr::{ModPath, Origin, TypeDefBody, parser::parse_type},
        typ::{TVar, bounds, scheme::SchemeGraph},
    };
    use arcstr::literal;
    use imhm::Map;
    use triomphe::Arc;

    let mut env = Env::default();
    let root = ModPath::root();
    let ori = Arc::new(Origin::default());
    let pos = SourcePosition::default();
    let def_alias = |env: &mut Env, name: &str, ps: &[&str], body: &str| {
        let params: Arc<[(ArcStr, Option<Type>)]> =
            Arc::from_iter(ps.iter().map(|p| (ArcStr::from(*p), None)));
        let t = parse_type(body).unwrap().scope_refs(&root);
        env.deftype(
            &root,
            name,
            params,
            &TypeDefBody::Alias(t),
            true,
            None,
            pos,
            pos,
            ori.clone(),
        )
        .unwrap();
    };
    def_alias(&mut env, "Opt", &["a"], "['a, null]");
    def_alias(&mut env, "L", &["a"], "Array<'a>");
    def_alias(&mut env, "U", &["a"], "[Opt<'a>, `X]");
    let self_tv = TVar::empty_named(literal!("self"));
    let elem_tv = TVar::empty_named(literal!("a"));
    let method_sig = TraitMethodSig {
        name: literal!("len"),
        pos,
        typ: TypArc::new(FnType {
            args: TypSlice::from_iter([FnArgType {
                kind: FnArgKind::Positional { name: Some(literal!("self")) },
                typ: Type::App(
                    TypArc::new(Type::TVar(self_tv)),
                    TypArc::new(Type::TVar(elem_tv)),
                ),
            }]),
            vargs: None,
            rtype: Type::Primitive(Typ::I64.into()),
            throws: Type::Bottom,
            explicit_throws: false,
            quantifiers: Arc::from_iter([]),
            bounds: Default::default(),
            lambda_ids: Default::default(),
        }),
        self_index: Some(0),
        requires: Arc::from_iter([]),
    };
    let c_def = env
        .deftrait(
            &root,
            &literal!("C"),
            &[],
            false,
            std::iter::once(method_sig),
            None,
            pos,
            ori.clone(),
        )
        .unwrap();
    let arr_target = SchemeGraph::seal_declared(&Type::Array(TypArc::new(Type::Hole)));
    env.register_impl(Arc::new(ImplDef {
        trait_id: c_def.id,
        trait_anchor: BindId::new(),
        scope: root.clone(),
        target: arr_target,
        params: Arc::from_iter([]),
        methods: Map::new(),
        declared: false,
        pos,
        ori: ori.clone(),
        load: None,
    }))
    .unwrap();
    env.seed_typedef_refs();

    let c_trait = Type::Ref(TypArc::new(TypeRef {
        scope: root.clone(),
        name: ModPath::from_iter(["C"]),
        params: TypSlice::from_iter([]),
        pos: None,
        ori: None,
        resolved: Default::default(),
    }));

    // 1) Alias inside alias (`Opt<L<i64>>`) into `['c<'e>, null]` with `'c: C`.
    {
        let mut check = bounds::Check::begin();
        let c = TVar::empty_named(literal!("c"));
        let e = TVar::empty_named(literal!("e"));
        c.write_cell(|cell| cell.above.push_declared(c_trait.clone()));
        let app = Type::App(TypArc::new(Type::TVar(c)), TypArc::new(Type::TVar(e)));
        let sup = Type::Set(TypSlice::from_iter([app, parsed(&env, "null")]));
        sup.check_contains(&env, &parsed(&env, "Opt<L<i64>>")).unwrap();
        assert!(sup.check_contains(&env, &parsed(&env, "Opt<string>")).is_err());
        check.end(&env).unwrap();
    }

    // 2) Constructor application `'c<'e>` (fed `Array<_>`) into `U<'q>` (`[Opt<'q>, `X]`)
    //    when `'q` already holds `i64`.
    {
        let mut check = bounds::Check::begin();
        let c = TVar::empty_named(literal!("c"));
        let e = TVar::empty_named(literal!("e"));
        let q = TVar::empty_named(literal!("q"));
        c.write_cell(|cell| cell.above.push_declared(c_trait.clone()));
        let arr_hole = Type::Array(TypArc::new(Type::Hole));
        Type::TVar(c.clone()).check_contains(&env, &arr_hole).unwrap();
        Type::TVar(q.clone()).check_contains(&env, &parsed(&env, "i64")).unwrap();
        let u_q = Type::Ref(TypArc::new(TypeRef {
            scope: root.clone(),
            name: ModPath::from_iter(["U"]),
            params: TypSlice::from_iter([Type::TVar(q.clone())]),
            pos: None,
            ori: None,
            resolved: Default::default(),
        }));
        let app = Type::App(TypArc::new(Type::TVar(c)), TypArc::new(Type::TVar(e)));
        u_q.check_contains(&env, &app).unwrap();
        check.end(&env).unwrap();
        let got_q = bounds::deep(&Type::TVar(q));
        assert!(got_q.contains(&env, &parsed(&env, "i64")).unwrap());
        assert!(got_q.contains(&env, &parsed(&env, "Array<_>")).unwrap());
    }
}
