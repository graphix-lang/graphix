use crate::env::Env;

/// The refusal of the typedefs `defs`, defined in order, if any.
fn refusal(defs: &[(&str, &str)]) -> Option<String> {
    Env::typed_at_root(defs, "i64").err().map(|e| e.to_string())
}

/// A forward chain of parametric typedefs, each naming the next
/// before it is defined, or a cycle of them, checked again in order
/// as the end of a check does, scans each definition a bounded number
/// of times: the first walk settles every definition it reached.
#[test]
fn a_walk_settles_every_definition_it_finds_regular() {
    use crate::{expr::ModPath, typ::Unguarded};
    const TYPES: usize = 200;
    for last in ["[`End, `C('a)]", "[`End, `C('a, A0<'a>)]"] {
        let defs: Vec<(String, String)> = (0..TYPES)
            .map(|i| (format!("A{i}<'a>"), format!("[`N, `C('a, A{}<'a>)]", i + 1)))
            .chain([(format!("A{TYPES}<'a>"), last.to_string())])
            .collect();
        let defs: Vec<(&str, &str)> =
            defs.iter().map(|(n, b)| (n.as_str(), b.as_str())).collect();
        let (env, _) = Env::typed_at_root(&defs, "i64").expect("regular");
        super::SCANS.with(|n| n.set(0));
        for i in 0..=TYPES {
            let u = env.check_typedef(&ModPath::root(), &format!("A{i}"));
            assert_eq!(u.expect("regular"), Unguarded::Guarded, "{last}");
        }
        let scans = super::SCANS.with(|n| n.get());
        assert!(scans <= TYPES + 1, "{last}: {scans} scans of {TYPES} definitions");
    }
}

#[test]
fn a_parameter_wrapped_on_its_way_back_is_refused() {
    let grows = |defs: &[(&str, &str)], name: &str, param: &str| {
        let e = refusal(defs).expect("refused");
        let want = format!("recursive type {name} grows its parameter {param}");
        assert!(e.starts_with(&want), "{e}");
    };
    grows(&[("N<'a>", "[`Nil, `Cons('a, N<Array<'a>>)]")], "N", "'a");
    grows(&[("P<'a>", "[`Leaf('a), `Node(P<('a, 'a)>)]")], "P", "'a");
    grows(&[("T<'a>", "[`N, `C(T<T<'a>>)]")], "T", "'a");
    grows(&[("F<'a>", "[`N, `C(F<fn(x: 'a) -> i64>)]")], "F", "'a");
    grows(&[("Q<'a, 'b>", "[`N, `C('a, Q<'b, Array<'a>>)]")], "Q", "'a");
    grows(&[("A<'a>", "[`N, `C(B<'a>)]"), ("B<'b>", "A<Array<'b>>")], "B", "'b");
    grows(&[("W<'a>", "Abstract<[`N, `C(W<Array<'a>>)]>")], "W", "'a");
    grows(&[("U<'a>", "[`N, `C(U<['a, Array<'a>]>)]")], "U", "'a");
    grows(&[("R<'b>", "Array<'b>"), ("A<'a>", "[`N('a), `C(A<R<'a>>)]")], "A", "'a");
    grows(&[("M<'b>", "['b, Array<'b>]"), ("A<'a>", "[`N, `C(A<M<'a>>)]")], "A", "'a");
    grows(&[("O<'b>", "['b, null]"), ("A<'a>", "[`N, `C(A<O<Array<'a>>>)]")], "A", "'a");
    grows(
        &[("L<'b>", "[`Nil, `Cons('b, L<'b>)]"), ("A<'a>", "[`N, `C(A<L<'a>>)]")],
        "A",
        "'a",
    );
    grows(
        &[("O<'b>", "['b, null]"), ("W<'a>", "Abstract<[`N, `C(W<Array<O<'a>>>)]>")],
        "W",
        "'a",
    );
}

/// The body the typedef `name` of `env` stores.
fn stored(env: &Env, name: &str) -> String {
    use crate::expr::ModPath;
    let defs = env.lexical.typedefs.get(&ModPath::root()).expect("root typedefs");
    defs.get(name).expect("defined").typ().to_string()
}

const OPT: (&str, &str) = ("O<'b>", "['b, null]");

#[test]
fn an_alias_applied_to_a_parameter_is_its_expansion() {
    let t = |defs: &[(&str, &str)], name: &str| {
        let (env, _) = Env::typed_at_root(defs, "i64").expect("regular");
        stored(&env, name)
    };
    assert_eq!(t(&[OPT, ("T<'a>", "[`N, `C('a, T<O<'a>>)]")], "T"), {
        t(&[("T<'a>", "[`N, `C('a, T<['a, null]>)]")], "T")
    });
    let id = [("I<'b>", "J<'b>"), ("J<'c>", "'c"), ("T<'a>", "[`N('a), `C(T<I<'a>>)]")];
    assert_eq!(t(&id, "T"), t(&[("T<'a>", "[`N('a), `C(T<'a>)]")], "T"));
    let nested =
        [OPT, ("P<'b>", "O<O<'b>>"), ("T<'a>", "[`N, `C(T<P<[O<'a>, string]>>)]")];
    assert_eq!(t(&nested, "T"), t(&[("T<'a>", "[`N, `C(T<['a, null, string]>)]")], "T"));
    let two = [OPT, ("V<'a, 'b>", "[`N('a), `C(V<O<['a, 'b]>, 'a>)]")];
    assert_eq!(
        t(&two, "V"),
        t(&[("V<'a, 'b>", "[`N('a), `C(V<['a, 'b, null], 'a>)]")], "V")
    );
    let alias = [OPT, ("A<'a>", "[`N('a), `C(B<'a>)]"), ("B<'b>", "A<O<'b>>")];
    let written = [("A<'a>", "[`N('a), `C(B<'a>)]"), ("B<'b>", "A<['b, null]>")];
    assert_eq!(t(&alias, "B"), t(&written, "B"));
    let later = [OPT, ("A<'a>", "[`N('a), `C(B<O<'a>>)]"), ("B<'b>", "[`M, `D(A<'b>)]")];
    assert_eq!(t(&later, "A"), t(&[("A<'a>", "[`N('a), `C(B<['a, null]>)]")], "A"));
    let rep = [OPT, ("W<'a>", "Abstract<[`N('a), `C(W<O<'a>>)]>")];
    let (env, _) = Env::typed_at_root(&rep, "i64").expect("regular");
    let rep = env.abstract_reps.into_iter().next().expect("a representation").1;
    assert_eq!(rep.rep.to_string(), "[`C(W<[null, 'a]>), `N('a)]");
}

/// An application that cannot unfold back to the definition stores
/// its arguments as written: what its unfolding prints is unchanged.
#[test]
fn an_alias_argument_of_a_closed_definition_stays_as_written() {
    let defs =
        [OPT, ("L<'a>", "[`Nil, `Cons('a, L<'a>)]"), ("F<'a>", "[`F(L<O<'a>>), `G('a)]")];
    let (env, _) = Env::typed_at_root(&defs, "i64").expect("regular");
    assert_eq!(stored(&env, "F"), "[`F(L<O<'a>>), `G('a)]");
}

#[test]
fn an_alias_defined_below_its_application_is_named() {
    let late = |defs: &[(&str, &str)], name: &str, param: &str, alias: &str| {
        let e = refusal(defs).expect("refused");
        let want = format!(
            "recursive type {name} passes its parameter {param} back to itself \
                 through {alias}, which is not defined above"
        );
        assert!(e.starts_with(&want), "{e}");
    };
    late(&[("T<'a>", "[`N, `C('a, T<O<'a>>)]"), OPT], "T", "'a", "O");
    let nested = [("I<'b>", "J<'b>"), ("T<'a>", "[`N, `C(T<I<'a>>)]"), ("J<'c>", "'c")];
    late(&nested, "T", "'a", "J");
    let cycle = [("A<'a>", "[`N('a), `C(B<O<'a>>)]"), OPT, ("B<'b>", "[`M, `D(A<'b>)]")];
    late(&cycle, "B", "'b", "O");
}

/// A DAG of aliases, each naming the two below it, is looked through
/// once per alias, not once per path.
#[test]
fn an_alias_met_again_is_looked_through_once() {
    const DEPTH: usize = 40;
    let mut defs = vec![
        ("A0<'a>".to_string(), "['a, null]".to_string()),
        ("B0<'a>".to_string(), "['a, string]".to_string()),
    ];
    for i in 1..=DEPTH {
        defs.push((format!("A{i}<'a>"), format!("[A{}<'a>, B{}<'a>]", i - 1, i - 1)));
        defs.push((format!("B{i}<'a>"), format!("[B{}<'a>, A{}<'a>]", i - 1, i - 1)));
    }
    defs.push(("T<'a>".to_string(), format!("[`N, `C('a, T<A{DEPTH}<'a>>)]")));
    let defs: Vec<(&str, &str)> =
        defs.iter().map(|(n, b)| (n.as_str(), b.as_str())).collect();
    super::LOOKS.with(|n| n.set(0));
    let (env, _) = Env::typed_at_root(&defs, "i64").expect("regular");
    let looks = super::LOOKS.with(|n| n.get());
    assert!(looks <= 2 * (DEPTH + 1), "{looks} looks through {DEPTH} levels");
    let written = [("T<'a>", "[`N, `C('a, T<['a, null, string]>)]")];
    let (twin, _) = Env::typed_at_root(&written, "i64").expect("regular");
    assert_eq!(stored(&env, "T"), stored(&twin, "T"));
}

#[test]
fn parameters_passed_on_are_regular() {
    for defs in [
        &[("L<'a>", "[`Nil, `Cons('a, L<'a>)]")][..],
        &[("S<'a, 'b>", "[`Nil, `C('a, S<'b, 'a>)]")],
        &[("K<'a>", "[`Nil, `C('a, K<Array<i64>>)]")],
        &[("Q<'a, 'b, 'c>", "[`A('a), `R(Q<'b, 'c, 'c>)]")],
        &[
            ("L<'a>", "[`Nil, `Cons('a, L<'a>)]"),
            ("W<'a>", "[`N, `C(L<Array<'a>>, W<'a>)]"),
        ],
        &[("O<'a>", "['a, null]"), ("A", "O<Array<B>>"), ("B", "[`X, `Y(O<Array<A>>)]")],
        &[("R<'a>", "Abstract<[`N, `C('a, R<'a>)]>")],
        &[("U<'a>", "{n: [U<['a, string]>, null], v: 'a}")],
        &[("V<'a, 'b>", "[`N('a), `C(V<['a, 'b], 'a>)]")],
        &[("I<'b>", "'b"), ("A<'a>", "[`N('a), `C(A<I<'a>>)]")],
        &[OPT, ("T<'a>", "[`N, `C('a, T<O<'a>>)]")],
        &[OPT, ("P<'b>", "O<O<'b>>"), ("T<'a>", "[`N, `C('a, T<P<'a>>)]")],
        &[OPT, ("A<'a>", "[`N, `C(B<'a>)]"), ("B<'b>", "A<O<'b>>")],
        &[OPT, ("B<'b>", "A<O<'b>>"), ("A<'a>", "[`N, `C(B<'a>)]")],
        &[OPT, ("A<'a>", "[`N('a), `C(B<O<'a>>)]"), ("B<'b>", "[`M, `D(A<'b>)]")],
        &[OPT, ("W<'a>", "Abstract<[`N('a), `C(W<O<'a>>)]>")],
    ] {
        assert_eq!(refusal(defs), None, "{defs:?}");
    }
}

#[test]
fn opaque_abstract_does_not_cache_regular_before_rep_registered() {
    use crate::{
        SourcePosition, TypArc, TypSlice,
        expr::{ModPath, Origin, TypeDefBody},
        typ::{TVar, Type, TypeRef, Unguarded},
    };
    use arcstr::ArcStr;
    use triomphe::Arc;

    let mut env = Env::default();
    let m = ModPath::from(["m"]);
    let root = ModPath::root();
    let ori = Arc::new(Origin::default());
    let pos = SourcePosition::default();
    env.lexical.modules.insert_cow(m.clone());

    // 1. Opaque abstract `type W<'a>;` in `m`'s sig (no AbstractRep yet).
    let a = TVar::empty_named(ArcStr::from("a"));
    let u_w = env
        .deftype(
            &m,
            "W",
            Arc::from_iter([(a.name.clone(), None)]),
            &TypeDefBody::Abstract(None),
            true,
            None,
            pos,
            pos,
            ori.clone(),
        )
        .unwrap();
    assert_eq!(u_w, Unguarded::Unknown);

    // 2. Outer `type Helper<'a> = [`N, `C(m::W<Array<'a>>)]` must NOT cache `regular`.
    let w_app = Type::Ref(TypArc::new(TypeRef::new(
        root.clone(),
        ModPath::from(["m", "W"]),
        TypSlice::from_iter([Type::Array(TypArc::new(Type::TVar(a.clone())))]),
        Some(pos),
        Some(ori.clone()),
    )));
    let helper_body = Type::flatten_set([
        Type::Variant(
            ArcStr::from("N"),
            TypSlice::from_iter([]),
            crate::expr::WrittenAt::default(),
        ),
        Type::Variant(
            ArcStr::from("C"),
            TypSlice::from_iter([w_app]),
            crate::expr::WrittenAt::default(),
        ),
    ]);
    let u_h = env
        .deftype(
            &root,
            "Helper",
            Arc::from_iter([(a.name.clone(), None)]),
            &TypeDefBody::Alias(helper_body),
            true,
            None,
            pos,
            pos,
            ori.clone(),
        )
        .unwrap();
    assert_eq!(u_h, Unguarded::Unknown);
    let helper_def =
        env.lexical.typedefs.get(&root).unwrap().get("Helper").unwrap().def.clone();
    assert!(helper_def.regular.get().is_none(), "Helper must not cache regular");
    env.seed_typedef_refs();

    // 3. When `m` (importing `Helper`) later defines `type W<'a> = Abstract<Helper<'a>>`,
    // the expansive cycle through `Helper` and `sig`'s `W` is caught.
    let mut body_env = env.clone();
    body_env.undeftype(&m, "W");
    body_env
        .import(
            &m,
            "Helper",
            crate::env::ImportEntry {
                scope: root,
                name: "Helper".into(),
                keyword_anchored: false,
                pos,
                ori: ori.clone(),
                name_at: pos,
                used: Default::default(),
            },
            false,
        )
        .unwrap();
    let helper_ref = Type::Ref(TypArc::new(TypeRef::new(
        m.clone(),
        ModPath::from(["Helper"]),
        TypSlice::from_iter([Type::TVar(a.clone())]),
        Some(pos),
        Some(ori.clone()),
    )));
    let err = body_env
        .deftype(
            &m,
            "W",
            Arc::from_iter([(a.name.clone(), None)]),
            &TypeDefBody::Abstract(Some(helper_ref)),
            false,
            None,
            pos,
            pos,
            ori,
        )
        .unwrap_err();
    assert!(
        err.to_string().starts_with("recursive type W grows its parameter 'a"),
        "{err}"
    );
}
