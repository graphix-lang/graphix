use super::*;
use crate::{
    expr::ModPath,
    typ::{AbstractId, FnType, TVar, TypeRef},
};
use arcstr::literal;
use proptest::prelude::*;
use triomphe::Arc;

fn i64_t() -> Type {
    Type::Primitive(Typ::I64.into())
}

/// Two nodes whose parts are variants of different tags over one
/// payload allocation are two nodes.
#[test]
fn shallow_same_tells_apart_variants_over_one_payload() {
    let ts: TypSlice<Type> = TypSlice::from_iter([i64_t()]);
    let v = |tag| Type::Variant(tag, ts.clone(), Default::default());
    let a = Type::Tuple(TypSlice::from_iter([v(literal!("A"))]));
    let b = Type::Tuple(TypSlice::from_iter([v(literal!("B"))]));
    assert!(!shallow_same(&a, &b));
}

/// A type that shares its parts unfolds exponentially: one 40 levels
/// of `(t, t)` has 2^40 leaves, past any kernel. The freeze refuses
/// it at once instead of walking it as a tree.
#[test]
fn shared_type_refused_without_unfolding() {
    let mut t = i64_t();
    for _ in 0..40 {
        t = Type::Tuple(TypSlice::from_iter([t.clone(), t.clone()]));
    }
    assert_eq!(try_freeze_for_abi_normalized(&t), Err(FreezeError::Unsupported));
}

/// A deeply nested finite type freezes; only expansion identity, not
/// structural depth, is cycle-checked.
#[test]
fn deep_finite_type_freezes() {
    let mut t = i64_t();
    for _ in 0..40 {
        t = Type::Array(TypArc::new(t));
    }
    assert!(
        freeze_for_abi(&t).is_some(),
        "a 40-deep nested array is finite and should freeze"
    );
}

#[test]
fn normalized_freeze_preserves_shared_cells() {
    crate::typ::bounds::scoped(|| {
        let raw = Type::Set(TypSlice::from_iter([i64_t(), i64_t()]));
        let cell = TVar::named(literal!("payload"), raw.clone());
        let typ = Type::Variant(
            literal!("V"),
            TypSlice::from_iter([Type::TVar(cell.clone())]),
            WrittenAt::NOWHERE,
        );
        assert_eq!(
            freeze_for_abi_normalized(&typ),
            Some(Type::Variant(
                literal!("V"),
                TypSlice::from_iter([i64_t()]),
                WrittenAt::NOWHERE,
            ))
        );
        assert_eq!(Type::TVar(cell).deref_cloned(), Some(raw));
    });
}

/// Freezing a union of composites reads whether the normalizer would
/// collapse it without normalizing the cells its members bind.
#[test]
fn composite_union_freeze_preserves_shared_cells() {
    crate::typ::bounds::scoped(|| {
        let raw = Type::Tuple(TypSlice::from_iter([Type::Set(TypSlice::from_iter([
            i64_t(),
            i64_t(),
        ]))]));
        let cell = TVar::named(literal!("payload"), raw.clone());
        let pair = Type::Tuple(TypSlice::from_iter([i64_t(), i64_t()]));
        let typ = Type::Set(TypSlice::from_iter([Type::TVar(cell.clone()), pair]));
        assert!(freeze_for_abi(&typ).is_some());
        assert_eq!(Type::TVar(cell).deref_cloned(), Some(raw));
    });
}

/// The type `name` in an env holding `defs` at the root, each named
/// `Name` or `Name<'a, ..>`.
pub(crate) fn typed(defs: &[(String, String)], name: &str) -> (crate::env::Env, Type) {
    use crate::expr::{TypeDefBody, parser::parse_type};
    let mut env = crate::env::Env::default();
    for (name, body) in defs {
        let (name, params) = name.split_once('<').unwrap_or((name, ""));
        let params = params.trim_end_matches('>').split(',').map(str::trim);
        let params = params
            .filter(|p| !p.is_empty())
            .map(|p| (ArcStr::from(p.trim_start_matches('\'')), None));
        env.deftype(
            &ModPath::root(),
            name,
            Arc::from_iter(params),
            &TypeDefBody::Alias(parse_type(body).unwrap()),
            true,
            None,
            Default::default(),
            Default::default(),
            Arc::new(Default::default()),
        )
        .unwrap();
    }
    env.seed_typedef_refs();
    let t = parse_type(name).unwrap().scope_refs(&ModPath::root());
    t.seed_refs(&env);
    (env, t)
}

/// A typedef DAG two wide (`A_i` and `B_i` each name `A_{i+1}` and
/// `B_{i+1}`) freezes each definition once, not once per path.
#[test]
fn two_wide_typedef_dag_freezes_once_per_definition() {
    let depth = 22;
    let mut defs = vec![(format!("A{depth}"), "i64".to_string())];
    defs.push((format!("B{depth}"), "f64".into()));
    for i in 0..depth {
        let (a, b) = (format!("A{}", i + 1), format!("B{}", i + 1));
        defs.push((format!("A{i}"), format!("({a}, {b})")));
        defs.push((format!("B{i}"), format!("{{x: {a}, y: {b}}}")));
    }
    let (_env, t) = typed(&defs, "A0");
    EXPANSIONS.with(|c| c.set(0));
    let frozen = freeze_for_abi(&t).expect("a finite typedef DAG freezes");
    let expansions = EXPANSIONS.with(|c| c.get());
    assert!(expansions <= defs.len(), "{expansions} expansions over {depth} layers");
    assert!(matches!(frozen, Type::Tuple(ref ts) if ts.len() == 2));
}

/// A ref's expansion is the same wherever it is met: over two types
/// that name each other, `B` in `(A, B)` unrolls as `B` alone does,
/// whichever site expanded `A` before it.
#[test]
fn expansion_is_the_same_wherever_the_ref_is_met() {
    let defs = [
        ("A".to_string(), "[`A, `X(B)]".to_string()),
        ("B".into(), "[`B, `Y(A)]".into()),
    ];
    let expanded = |root: &str| {
        let (env, t) = typed(&defs, root);
        crate::fusion::lowering::expand_refs(&t, &env)
    };
    let ab = expanded("(A, B)");
    let Type::Tuple(ab) = &ab else { panic!("a tuple") };
    let ba = expanded("(B, A)");
    let Type::Tuple(ba) = &ba else { panic!("a tuple") };
    assert_eq!(ab[0].to_string(), expanded("A").to_string());
    assert_eq!(ab[1].to_string(), expanded("B").to_string());
    assert_eq!(ba[0].to_string(), expanded("B").to_string());
    assert_eq!(ba[1].to_string(), expanded("A").to_string());
}

/// A ref named twice where no ref encloses it, `(T1, T1)` over
/// `type T_i = [null, (T_{i+1}, T_{i+1})]`, freezes once too.
#[test]
fn typedef_chain_named_twice_at_the_top_freezes_once() {
    let depth = 22;
    let mut defs = vec![(format!("T{depth}"), "i64".to_string())];
    for i in 0..depth {
        defs.push((format!("T{i}"), format!("[null, (T{}, T{})]", i + 1, i + 1)));
    }
    let (_env, t) = typed(&defs, "(T1, T1)");
    EXPANSIONS.with(|c| c.set(0));
    assert!(freeze_for_abi_normalized(&t).is_some());
    let expansions = EXPANSIONS.with(|c| c.get());
    assert!(expansions <= defs.len(), "{expansions} expansions over {depth} layers");
}

/// Layers of two definitions each naming both of the layer below,
/// over `X<'y>`, which names the first layer again at `<'y, 'y>`: `X`
/// recurs inside its own expansion and meets none of the refs above
/// it, so each application freezes once, not once per path.
#[test]
fn layers_over_a_recursive_definition_freeze_each_application_once() {
    let m = 8;
    let mut defs = vec![(
        "X<'y>".to_string(),
        "[`X('y), `XA(A1<'y, 'y>), `XB(B1<'y, 'y>), null]".to_string(),
    )];
    for i in 1..=m {
        for n in ["A", "B"] {
            let below = match i < m {
                true => {
                    format!("`{n}{i}a(A{j}<'x, 'y>), `{n}{i}b(B{j}<'x, 'y>)", j = i + 1)
                }
                false => format!("`{n}{i}x(X<'y>)"),
            };
            defs.push((
                format!("{n}{i}<'x, 'y>"),
                format!("[`{n}{i}('x), {below}, null]"),
            ));
        }
    }
    let (_env, t) = typed(&defs, "A1<null, i64>");
    EXPANSIONS.with(|c| c.set(0));
    assert!(freeze_for_abi_normalized(&t).is_some());
    let expansions = EXPANSIONS.with(|c| c.get());
    assert!(expansions <= 4 * m + 1, "{expansions} expansions over {m} layers");
}

/// A ref freezes again where the refs open among those its walk met
/// differ: `C` under `B` holds `B` as a leaf where `C` at the root
/// expands it, and `A` at the root expands `B` where under `B` it
/// holds the leaf.
#[test]
fn a_ref_freezes_by_the_open_refs_it_meets() {
    let defs = [
        ("A".to_string(), "[`A, `X(B)]".to_string()),
        ("B".into(), "[`B, `Y(A), `Z(C)]".into()),
        ("C".into(), "[`C, `W(A)]".into()),
    ];
    let b = "[`B, `Y([`A, `X(B)]), `Z([`C, `W([`A, `X(B)])])]";
    for (root, frozen) in [
        ("(B, C)", format!("({b}, [`C, `W([`A, `X([`B, `Y(A), `Z(C)])])])")),
        ("(A, B)", format!("([`A, `X([`B, `Y(A), `Z([`C, `W(A)])])], {b})")),
    ] {
        let (_env, t) = typed(&defs, root);
        let f = freeze_for_abi_normalized(&t).expect("a recursive typedef freezes");
        assert_eq!(f.to_string(), frozen, "{root}");
    }
}

/// `L<i> = [L<i-1>, M<i-1>]` and `M<i> = [M<i-1>, L<i-1>]` to `L<n>`,
/// over `L0` and `M0`, each name taking the parameters `params`.
fn union_dag(n: usize, params: &str, l0: &str, m0: &str) -> Vec<(String, String)> {
    let mut defs = vec![(format!("L0{params}"), l0.into())];
    defs.push((format!("M0{params}"), m0.into()));
    for i in 1..=n {
        let (l, m) = (format!("L{}{params}", i - 1), format!("M{}{params}", i - 1));
        defs.push((format!("L{i}{params}"), format!("[{l}, {m}]")));
        defs.push((format!("M{i}{params}"), format!("[{m}, {l}]")));
    }
    defs
}

/// Classifying and freezing a DAG of named unions expands each name
/// applied to each parameter list a bounded number of times: walked
/// as a tree, `L<n>` is 2^n paths.
#[test]
fn a_dag_of_named_unions_classifies_and_freezes_once_per_name() {
    let freezes = |t: &Type, flat: &str| {
        let (_env, flat) = typed(&[], flat);
        freeze_for_abi_normalized(t) == freeze_for_abi_normalized(&flat)
    };
    for n in [4, 8, 16, 32] {
        for (params, l0, m0, t, flat) in [
            ("", "[i64, string]", "[string, i64]", "L{n}", "[i64, string]"),
            ("", "[i64, Array<i64>]", "[Array<i64>, i64]", "L{n}", "[i64, Array<i64>]"),
            ("", "[`A, `B]", "[`B, `A]", "L{n}", "[`A, `B]"),
            (
                "<'a>",
                "['a, string]",
                "[string, 'a]",
                "[L{n}<i64>, L{n}<bool>]",
                "[i64, bool, string]",
            ),
            (
                "<'a>",
                "['a, string]",
                "[string, 'a]",
                "[L{n}<i64>, M{n}<Array<i64>>]",
                "[i64, string, Array<i64>]",
            ),
        ] {
            let t = t.replace("{n}", &n.to_string());
            let (_env, typ) = typed(&union_dag(n, params, l0, m0), &t);
            EXPANSIONS.with(|c| c.set(0));
            assert_eq!(abi_kind(&typ), Some(AbiKind::Value), "{t} over {l0}");
            let classified = EXPANSIONS.with(|c| c.replace(0));
            assert!(freezes(&typ, flat), "{t} over {l0} freezes as {flat}");
            let frozen = EXPANSIONS.with(|c| c.get());
            assert!(
                classified <= 8 * n + 8 && frozen <= 8 * n + 8,
                "{t} over {l0}: {classified} expansions to classify, {frozen} to freeze"
            );
        }
    }
}

/// Deeply nested applications of a single generic alias (`W<W<...<i64>...>>`)
/// all share one `(scope, name, arity)` and must classify, freeze, and
/// `expand_refs` without superlinear `TypeRef::eq` blowup.
#[test]
fn deeply_nested_generic_alias_expands_classifies_and_freezes_linearly() {
    const N: usize = 400;
    let defs = [("W<'a>".to_string(), "'a".to_string())];
    let mut expr = String::with_capacity(N * 3 + 3);
    for _ in 0..N {
        expr.push_str("W<");
    }
    expr.push_str("i64");
    for _ in 0..N {
        expr.push('>');
    }
    let (env, typ) = typed(&defs, &expr);
    EXPANSIONS.with(|c| c.set(0));
    assert_eq!(abi_kind(&typ), Some(AbiKind::Scalar(PrimType::I64)));
    let classified = EXPANSIONS.with(|c| c.replace(0));
    assert_eq!(freeze_for_abi_normalized(&typ), Some(i64_t()));
    let frozen = EXPANSIONS.with(|c| c.get());
    assert_eq!(classified, N);
    assert_eq!(frozen, N);
    assert_eq!(crate::fusion::lowering::expand_refs(&typ, &env), i64_t());

    // Equal TypeRefs to the same definition at distinct allocations produce
    // identical `TypeFp` fingerprints, while distinct definitions with the
    // same name produce distinct fingerprints.
    let (_, pair) = typed(&defs, "(W<W<i64>>, W<W<i64>>)");
    let Type::Tuple(elts) = &pair else { unreachable!() };
    let (Type::Ref(ra), Type::Ref(rb)) = (&elts[0], &elts[1]) else { unreachable!() };
    assert!(!TypArc::ptr_eq(ra, rb));
    assert!(Type::eq_with_defs(&elts[0], &elts[1]));
    let mut fp = TypeFp::default();
    assert_eq!(fp.fp_ref(ra), fp.fp_ref(rb));
    assert!(fp.fp_ref(ra).1);

    let (_, other) = typed(&defs, "W<W<i64>>");
    let Type::Ref(rc) = &other else { unreachable!() };
    assert!(!Type::eq_with_defs(&elts[0], &other));
    assert_ne!(fp.fp_ref(ra).0, fp.fp_ref(rc).0);

    crate::typ::bounds::scoped(|| {
        let open_leaf = TVar::empty_named(literal!("a"));
        let alias_open = TVar::named(literal!("b"), Type::TVar(open_leaf.clone()));
        let r_open1 = TypArc::new(TypeRef::synthetic(
            ModPath::root(),
            ModPath::from(["W"]),
            TypSlice::from_iter([Type::TVar(open_leaf)]),
        ));
        let r_open2 = TypArc::new(TypeRef::synthetic(
            ModPath::root(),
            ModPath::from(["W"]),
            TypSlice::from_iter([Type::TVar(alias_open)]),
        ));
        assert_eq!(r_open1, r_open2);
        assert_eq!(fp.fp_ref(&r_open1), fp.fp_ref(&r_open2));
        assert!(!fp.fp_ref(&r_open1).1);
    });
}

/// A union naming union typedefs freezes as the flat union written out.
#[test]
fn union_of_named_unions_freezes_flat() {
    let defs = [
        ("L".to_string(), "[`A, `X]".to_string()),
        ("M".into(), "[`B, `Y]".into()),
        ("K".into(), "[`A, i64]".into()),
        ("P".into(), "[`N(i64), `Z]".into()),
        ("T".into(), "[`Nil, `Cons(i64, T)]".into()),
    ];
    for (named, flat) in [
        ("[L, `Y]", "[`A, `X, `Y]"),
        ("[L, M]", "[`A, `B, `X, `Y]"),
        ("[L, `A]", "[`A, `X]"),
        ("[K, string]", "[`A, i64, string]"),
        ("[P, `S(string)]", "[`N(i64), `S(string), `Z]"),
        ("Array<[L, M]>", "Array<[`A, `B, `X, `Y]>"),
    ] {
        let (_env, named_t) = typed(&defs, named);
        let (_env, flat_t) = typed(&defs, flat);
        let frozen = freeze_for_abi_normalized(&named_t);
        assert!(frozen.is_some(), "{named} freezes");
        assert_eq!(frozen, freeze_for_abi_normalized(&flat_t), "{named} as {flat}");
    }
    let (_env, t) = typed(&defs, "[T, `Y]");
    let frozen = freeze_for_abi_normalized(&t).expect("[T, `Y] freezes");
    assert!(
        matches!(&frozen, Type::Set(ms) if ms.len() == 3),
        "[T, `Y] freezes as three members: {frozen}"
    );
}

#[test]
fn constructor_union_normalizes() {
    let typ = Type::App(
        TypArc::new(Type::Set(TypSlice::from_iter([Type::Hole, Type::Hole]))),
        TypArc::new(i64_t()),
    );
    assert_eq!(freeze_for_abi(&typ), Some(i64_t()));
    assert_eq!(freeze_for_abi_normalized(&typ), Some(i64_t()));
}

/// A constructor union one of whose members is a cell bound to the
/// hole freezes as its normalized form, the union collapsed to the hole.
#[test]
fn constructor_union_with_hole_cell_normalizes() {
    crate::typ::bounds::scoped(|| {
        let arg = abstract_type(TypSlice::from_iter([]));
        let typ = Type::App(
            TypArc::new(Type::Set(TypSlice::from_iter([
                Type::Hole,
                Type::TVar(TVar::named(literal!("a"), Type::Hole)),
            ]))),
            TypArc::new(arg.clone()),
        );
        assert_eq!(freeze_for_abi(&typ.resolve_tvars().normalize()), Some(arg.clone()));
        assert_eq!(freeze_for_abi_normalized(&typ), Some(arg));
    });
}

fn unresolved_ref(params: TypSlice<Type>) -> Type {
    Type::Ref(TypArc::new(TypeRef::synthetic(
        ModPath::root(),
        ModPath::from(["T"]),
        params,
    )))
}

fn abstract_type(params: TypSlice<Type>) -> Type {
    Type::Abstract { id: AbstractId::of(&ModPath::root(), "A"), params }
}

fn abi_types() -> impl Strategy<Value = Type> {
    prop_oneof![
        Just(unresolved_ref(TypSlice::from_iter([]))),
        Just(abstract_type(TypSlice::from_iter([]))),
        Just(i64_t()),
        Just(Type::Primitive((Typ::I64 | Typ::Null).into())),
        Just(Type::Primitive(Typ::Null.into())),
        Just(Type::Primitive(Typ::String.into())),
        Just(Type::Any),
        Just(Type::Bottom),
        Just(Type::Hole),
        Just(Type::Param(literal!("a"))),
        Just(Type::Fn(TypArc::new(FnType::default()))),
    ]
    .prop_recursive(4, 64, 4, |inner| {
        prop_oneof![
            inner.clone().prop_map(|t| Type::Array(TypArc::new(t))),
            inner.clone().prop_map(|t| Type::ByRef(
                crate::typ::Mutability::Shared,
                TypArc::new(t)
            )),
            inner.clone().prop_map(|t| Type::Error(TypArc::new(t))),
            inner.clone().prop_map(|t| unresolved_ref(TypSlice::from_iter([t]))),
            inner.clone().prop_map(|t| abstract_type(TypSlice::from_iter([t]))),
            inner.clone().prop_map(|t| {
                Type::Struct(TypSlice::from_iter([(
                    literal!("f"),
                    t,
                    WrittenAt::NOWHERE,
                )]))
            }),
            inner.clone().prop_map(|t| {
                Type::Variant(literal!("V"), TypSlice::from_iter([t]), WrittenAt::NOWHERE)
            }),
            (inner.clone(), inner.clone()).prop_map(|(a, b)| { Type::map(a, b) }),
            (inner.clone(), inner.clone())
                .prop_map(|(a, b)| Type::Tuple(TypSlice::from_iter([a, b]))),
            (inner.clone(), inner.clone())
                .prop_map(|(a, b)| Type::App(TypArc::new(a), TypArc::new(b))),
            proptest::collection::vec(inner, 0..4)
                .prop_map(|ts| Type::Set(TypSlice::from_iter(ts))),
        ]
    })
}

proptest! {
    #![proptest_config(ProptestConfig::with_cases(512))]
    #[test]
    fn selective_retry_matches_unconditional_retry(typ in abi_types()) {
        let expected = freeze_for_abi(&typ).or_else(|| {
            freeze_for_abi(&typ.resolve_tvars().normalize())
        });
        prop_assert_eq!(freeze_for_abi_normalized(&typ), expected);
    }
}

/// A union nested past any thread's stack folds to its primitives:
/// the depth of a chain of union typedefs is the program's.
#[test]
fn deep_union_folds_without_overflow() {
    let mut levels = vec![i64_t()];
    for _ in 0..200_000 {
        let inner = levels.last().unwrap().clone();
        levels.push(Type::Set(TypSlice::from_iter([
            inner,
            Type::Primitive(Typ::I32.into()),
        ])));
    }
    let members = [levels.last().unwrap().clone(), Type::Primitive(Typ::String.into())];
    let want = Type::Primitive(Typ::I64 | Typ::I32 | Typ::String);
    assert_eq!(primitive_union(&members, &mut Folds::default()), Some(want));
    drop(members);
    // outermost first, so no drop recurses
    while levels.pop().is_some() {}
}

#[test]
fn same_named_distinct_typedefs_do_not_collide_in_abi_caches() {
    let mut env = crate::env::Env::default();
    let root = ModPath::root();
    let a = ModPath::from(["a"]);
    let b = ModPath::from(["b"]);
    let pos = crate::SourcePosition::default();
    let ori = Arc::new(crate::expr::Origin::default());
    let _ = env
        .deftype(
            &a,
            "T",
            Arc::from_iter([]),
            &crate::expr::TypeDefBody::Alias(Type::Primitive(Typ::String.into())),
            true,
            None,
            pos,
            pos,
            ori.clone(),
        )
        .unwrap();
    let _ = env
        .deftype(
            &b,
            "T",
            Arc::from_iter([]),
            &crate::expr::TypeDefBody::Alias(Type::Primitive(Typ::I64.into())),
            true,
            None,
            pos,
            pos,
            ori.clone(),
        )
        .unwrap();
    let id_p = literal!("a");
    let _ = env
        .deftype(
            &root,
            "Id",
            Arc::from_iter([(id_p.clone(), None)]),
            &crate::expr::TypeDefBody::Alias(Type::Param(id_p)),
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
        used: Arc::new(std::sync::atomic::AtomicBool::new(false)),
    };
    env.import(&root, "T", mk_imp(&a), true).unwrap();
    let id_str = Type::Ref(TypArc::new(TypeRef::synthetic(
        root.clone(),
        ModPath::from(["Id"]),
        TypSlice::from_iter([Type::Ref(TypArc::new(TypeRef::synthetic(
            root.clone(),
            ModPath::from(["T"]),
            TypSlice::from_iter([]),
        )))]),
    )));
    id_str.seed_refs(&env);
    env.import(&root, "T", mk_imp(&b), true).unwrap();
    let id_i64 = Type::Ref(TypArc::new(TypeRef::synthetic(
        root.clone(),
        ModPath::from(["Id"]),
        TypSlice::from_iter([Type::Ref(TypArc::new(TypeRef::synthetic(
            root,
            ModPath::from(["T"]),
            TypSlice::from_iter([]),
        )))]),
    )));
    id_i64.seed_refs(&env);

    let union = Type::Set(TypSlice::from_iter([id_str.clone(), id_i64.clone()]));
    assert_eq!(
        primitive_union(&[id_str.clone(), id_i64.clone()], &mut Folds::default()),
        Some(Type::Primitive(Typ::String | Typ::I64))
    );
    assert_eq!(abi_kind(&union), Some(AbiKind::Value));
    let frozen = freeze_for_abi_normalized(&union).unwrap();
    assert_eq!(frozen, Type::Primitive(Typ::String | Typ::I64));
    assert_ne!(
        ParamKind::Value { typ: id_str.clone() },
        ParamKind::Value { typ: id_i64.clone() }
    );
    assert_eq!(
        crate::fusion::lowering::expand_refs(&union, &env),
        Type::Set(TypSlice::from_iter([
            Type::Primitive(Typ::String.into()),
            Type::Primitive(Typ::I64.into()),
        ]))
    );
}
