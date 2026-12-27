use super::*;
use crate::{expr::parser::parse_type, typ::cast::tests::typed};

fn refused(t: &str) -> bool {
    let env = Env::default();
    parse_type(t).unwrap().text_refusal(&env).is_some()
}

/// [`refused`] over the typedefs `defs`.
fn named(defs: &[(&str, &str)], t: &str) -> bool {
    let (env, t) = typed(defs, t);
    t.text_refusal(&env).is_some()
}

#[test]
fn unions_tell_their_members_apart_by_a_tag() {
    assert!(!refused("[`A, `B(i64), `C(string, f64), null]"));
    assert!(!refused("[i64, null]"));
    assert!(!refused("[{a: i64}, null]"));
    assert!(!refused("Array<[`A(Array<i64>), `B({x: [f32, null]})]>"));
    assert!(!refused("[[`A, `B], `C]"));
    assert!(!refused("[[`A, null], `A]"));
    assert!(refused("[u8, i64]"));
    assert!(refused("[i64, f64]"));
    assert!(refused("[i64, string]"));
    assert!(refused("[`A, string]"));
    assert!(refused("[`A, null, string]"));
    assert!(refused("[`A(i64), `A(string)]"));
    assert!(refused("[`A, `A(i64)]"));
    assert!(refused("[{a: i64}, {b: i64}]"));
    assert!(refused("[Array<i64>, null, Map<string, i64>]"));
    assert!(refused("Array<[i64, string]>"));
    assert!(refused("{a: [`A, bool]}"));
    assert!(refused("Map<[i64, string], i64>"));
    assert!(!refused("{a: [i64, Error<string>]}"));
    assert!(!refused("[i64, error]"));
    assert!(!refused("[`A, error]"));
    assert!(!refused("Map<[`A, `B], [`C(i64), null]>"));
}

#[test]
fn named_members_are_judged_by_their_constructors() {
    assert!(!named(&[("AB", "[`A, `B]")], "[AB, `C]"));
    assert!(!named(&[("AB", "[`A, `B]")], "[AB, `B]"));
    assert!(!named(&[("O<'a>", "['a, null]")], "O<O<[`A, `B]>>"));
    assert!(named(&[("O<'a>", "['a, null]")], "[O<i64>, `B]"));
    assert!(named(&[("AB", "[`A, `B(i64)]")], "[AB, `B(string)]"));
    assert!(named(&[("S", "{a: i64}")], "[S, `A]"));
    assert!(!named(&[("S", "{a: [S, null]}")], "[S, null]"));
    assert!(!named(
        &[("R<'a>", "[`Nil, `Cons('a, R<'a>)]")],
        "{k: R<i64>, l: R<[`A, `B]>}"
    ));
    assert!(named(&[("R<'a>", "[`Nil, `Cons('a, R<'a>)]")], "[R<i64>, R<string>]"));
    assert!(named(&[("R<'a>", "[`Nil, `Cons('a, R<'a>)]")], "R<[i64, string]>"));
    assert!(!named(&[("P<'a, 'b>", "[`N, `C('a, P<'b, 'a>)]")], "{k: P<i64, string>}"));
}

// Members under one tag that are one type, written through names or
// not, are one member.
#[test]
fn one_type_under_one_tag_through_names() {
    let k = [("K", "string"), ("AK", "[`A(K), `B]")];
    assert!(!named(&k, "Array<[`A(K), `A(string), `B]>"));
    assert!(!named(&k, "Array<[AK, `A(string)]>"));
    assert!(!named(&k, "[`A([K, null]), `A([string, null])]"));
    assert!(!named(&k, "[`A({a: K, b: i64}), `A({a: string, b: i64})]"));
    assert!(named(&k, "[`A(K), `A(i64)]"));
    assert!(named(&[("K", "[string, null]")], "[`A(K), `A(string)]"));
    let r = [
        ("R", "[`Nil, `Cons(i64, R)]"),
        ("S", "[`Nil, `Cons(i64, S)]"),
        ("T", "[`Nil, `Cons(string, T)]"),
    ];
    assert!(!named(&r, "[`A(R), `A(S)]"));
    assert!(named(&r, "[`A(R), `A(T)]"));
}

// A TOML document's root must be a table (struct, string-keyed map, or
// abstract; Any and open vars are left to run time), and TOML writes
// refuse decimal and duration anywhere in the type.
#[test]
fn toml_write_refuses_non_table_roots_and_unsupported_leaves() {
    let why = |defs: &[(&str, &str)], t: &str| {
        let (env, t) = typed(defs, t);
        t.toml_write_refusal(&env).map(|m| m.to_string())
    };
    assert!(why(&[], "Map<i64, string>").unwrap().contains("Map<i64, string>"));
    assert!(why(&[], "[Map<[`A, `B], i64>, null]").is_some());
    assert!(why(&[("M", "Map<i64, i64>")], "M").unwrap().contains("M, a map"));
    assert!(why(&[], "i64").unwrap().contains("put it in a struct's field"));
    assert!(why(&[], "null").unwrap().contains("put it in a struct's field"));
    assert!(why(&[], "Array<i64>").unwrap().contains("put it in a struct's field"));
    assert!(why(&[], "(i64, i64)").unwrap().contains("put it in a struct's field"));
    assert!(why(&[], "`Tag").unwrap().contains("put it in a struct's field"));
    assert!(
        why(&[], "Array<(string, i64)>").unwrap().contains("put it in a struct's field")
    );
    assert!(why(&[], "{d: decimal}").unwrap().contains("decimal"));
    assert!(why(&[], "{t: duration}").unwrap().contains("duration"));
    assert!(why(&[], "{xs: Array<decimal>}").unwrap().contains("decimal"));
    assert!(why(&[], "{t: [duration, null]}").unwrap().contains("duration"));
    assert_eq!(why(&[("K", "string")], "Map<K, i64>"), None);
    assert_eq!(why(&[], "Map<string, i64>"), None);
    assert_eq!(why(&[], "{m: Map<i64, i64>}"), None);
    assert_eq!(why(&[], "Any"), None);
    assert_eq!(why(&[], "'a"), None);
}

// A union's members past the unions its names hold expand each name
// once, however many paths reach it.
#[test]
fn union_members_expand_each_name_once() {
    let defs = crate::typ::cast::tests::union_dag(20);
    let defs: Vec<(&str, &str)> = defs.iter().map(|(n, b)| (&**n, &**b)).collect();
    let (env, t) = typed(&defs, "[L20, `D]");
    let walk = Walk::new(&env);
    let mut out = SmallVec::new();
    walk.members(&t, &mut out, &mut vec![], None);
    let leaves: Vec<String> = out.iter().map(|(h, _)| h.to_string()).collect();
    assert_eq!(leaves, ["`A", "`B", "`A", "`C", "`D"]);
    assert!(t.text_refusal(&env).is_none());
}

// A typedef expands once for each list of arguments it is applied to,
// so a recursion that passes its parameters on, or replaces one with a
// closed type, is a cycle.
#[test]
fn a_typedef_over_a_closed_argument_is_a_cycle() {
    assert!(!named(&[("A<'a>", "[`Here('a), `Next(A<Array<i64>>)]")], "A<i64>"));
}

// A non-recursive typedef applied to ever larger arguments down a
// finite chain is judged by its expansions.
#[test]
fn a_finite_chain_of_larger_arguments_is_judged() {
    let (env, t) = crate::typ::cast::tests::typed_chain("O", 8);
    assert!(t.text_refusal(&env).is_none());
}

// A shared structural DAG is walked once per node rather than once per path.
#[test]
fn shared_dag_walks_linearly() {
    let mut t = Type::Primitive(Typ::I64.into());
    for _ in 0..30 {
        t = Type::Tuple(TypSlice::from_iter([t.clone(), t]));
    }
    let env = Env::default();
    WALK_STEPS.with(|n| n.set(0));
    assert!(t.text_refusal(&env).is_none());
    let steps = WALK_STEPS.with(|n| n.get());
    assert!(steps <= 128, "{steps} walk steps over a depth-30 shared DAG");
}

#[test]
fn pack_refusal_catches_shared_abstract_tags_and_walks_dags_linearly() {
    use crate::{
        BindId, SourcePosition,
        env::ImplDef,
        expr::{ModPath, Origin},
        typ::CoreTrait,
    };
    use imhm::Map;
    use triomphe::Arc;

    let (mut env, _) = typed(
        &[
            ("Id<'a>", "Abstract<i64>"),
            ("Meters", "Abstract<f64>"),
            ("Feet", "Abstract<f64>"),
            ("Wrap", "Abstract<[Id<`User>, Id<`Order>]>"),
        ],
        "i64",
    );
    let root = ModPath::root();
    let ori = Arc::new(Origin::default());
    let pos = SourcePosition::default();
    for name in ["Meters", "Feet", "Wrap"] {
        env.register_impl(Arc::new(ImplDef {
            trait_id: CoreTrait::Cast.id(),
            trait_anchor: BindId::new(),
            target: Type::Abstract {
                id: AbstractId::of(&root, name),
                params: TypSlice::from_iter([]),
            },
            params: Arc::from_iter([]),
            scope: root.clone(),
            methods: Map::new(),
            declared: false,
            load: None,
            pos,
            ori: ori.clone(),
        }))
        .unwrap();
    }

    let check = |s: &str| {
        let t = parse_type(s).unwrap().scope_refs(&root);
        t.seed_refs(&env);
        t.pack_refusal(&env)
    };
    let why = check("[Id<`User>, Id<`Order>]").expect("colliding Id");
    let (_, msg) = why.told(&parse_type("[Id<`User>, Id<`Order>]").unwrap());
    assert!(msg.contains("share the abstract tag Id"), "{msg}");
    assert!(check("Array<[Id<`User>, Id<`Order>]>").is_some());
    assert!(check("{x: [Id<`User>, Id<`Order>]}").is_some());
    assert!(check("Error<[Id<`User>, Id<`Order>]>").is_some());
    assert!(check("Wrap").is_some());
    assert!(check("[Meters, Feet]").is_none());
    assert!(check("[i64, string, bytes, duration, datetime]").is_none());
    assert!(check("[Id<`User>, `Id]").is_none());

    // Shared structural DAG walks linearly in pack_refusal too.
    let mut t = Type::Primitive(Typ::I64.into());
    for _ in 0..30 {
        t = Type::Tuple(TypSlice::from_iter([t.clone(), t]));
    }
    WALK_STEPS.with(|n| n.set(0));
    assert!(t.pack_refusal(&env).is_none());
    let steps = WALK_STEPS.with(|n| n.get());
    assert!(steps <= 128, "{steps} pack_walk steps over a depth-30 shared DAG");
}

#[test]
fn pack_refusal_checks_composites_nested_aliases_and_alias_dags() {
    use crate::{
        TypArc,
        expr::ModPath,
        typ::{Bound, RigidRef, tvar::Level},
    };

    let mut defs: Vec<(String, String)> = vec![
        ("Id<'a>".into(), "Abstract<i64>".into()),
        ("Meters".into(), "Abstract<f64>".into()),
        ("Feet".into(), "Abstract<f64>".into()),
        ("U".into(), "`User".into()),
        ("Same<'x>".into(), "'x".into()),
        ("WrapSet<'x>".into(), "['x, null]".into()),
        ("UserEvent".into(), "{id: Id<`User>, by: Id<`User>, at: i64}".into()),
        ("OrderEvent".into(), "{id: Id<`Order>, by: Id<`Order>, at: i64}".into()),
        ("Rec<'a>".into(), "[`Nil, `Cons('a, Rec<'a>)]".into()),
        ("A0".into(), "[`A0, `D0]".into()),
        ("B0".into(), "[`B0, `C0]".into()),
        ("P0".into(), "i64".into()),
        ("Q0".into(), "i64".into()),
        ("Number".into(), "[i64, f64]".into()),
    ];
    for i in 1..26 {
        defs.push((format!("A{i}"), format!("[A{}, B{}]", i - 1, i - 1)));
        defs.push((format!("B{i}"), format!("[B{}, A{}]", i - 1, i - 1)));
        defs.push((format!("P{i}"), format!("(P{}, Q{})", i - 1, i - 1)));
        defs.push((format!("Q{i}"), format!("(Q{}, P{})", i - 1, i - 1)));
    }
    let def_refs: Vec<(&str, &str)> = defs.iter().map(|(k, v)| (&**k, &**v)).collect();
    let (env, _) = typed(&def_refs, "i64");
    let root = ModPath::root();
    let parse = |s: &str| {
        let t = parse_type(s).unwrap().scope_refs(&root);
        t.seed_refs(&env);
        t
    };

    // Colliding composites and self-applied aliases must be refused.
    for bad in [
        "[UserEvent, OrderEvent]",
        "[{id: Id<`User>, at: i64}, {id: Id<`Order>, at: i64}]",
        "[{x: [Id<`User>, null]}, {x: [Id<`Order>, null]}]",
        "[{k: [i64, `A], id: Id<`User>}, {k: [string, `A], id: Id<`Order>}]",
        "[(Id<`User>, i64), (Id<`Order>, i64)]",
        "[(`Row, Id<`User>, Id<`User>), (`Row, Id<`Order>, Id<`Order>)]",
        "[(Array<i64>, Id<`User>), (Array<string>, Id<`Order>)]",
        "[(List<i64>, Id<`User>), (List<string>, Id<`Order>)]",
        "[(Map<i64, i64>, Id<`User>), (Map<string, string>, Id<`Order>)]",
        "[(Number, Id<`User>), (i64, Id<`Order>)]",
        "[([i64, f64], Id<`User>), (i64, Id<`Order>)]",
        // Numeric siblings (int-vs-int and real-vs-real) convert with zero Choice penalty.
        "[(Id<`User>, i64), (Id<`Order>, u64)]",
        "[(Id<`User>, i8), (Id<`Order>, u8)]",
        "[(Id<`User>, i32), (Id<`Order>, v64)]",
        "[{id: Id<`User>, n: i64}, {id: Id<`Order>, n: u64}]",
        "[Map<Id<`User>, i64>, Map<Id<`Order>, u64>]",
        "[(Id<`User>, f32), (Id<`Order>, f64)]",
        "[(Id<`Order>, decimal), (Id<`User>, f64)]",
        // Array vs List inside composites share unmarked Array in in_own_class.
        "[(Id<`User>, Array<i64>), (Id<`Order>, List<i64>)]",
        "[(Id<`Order>, List<string>), (Id<`User>, Array<i64>)]",
        "[{a: Id<`Order>, b: List<i64>}, {a: Id<`User>, b: Array<i64>}]",
        "[`A(Id<`Order>, Array<i64>), `A(Id<`User>, List<i64>)]",
        "[Array<Array<Id<`User>>>, Array<List<Id<`Order>>>]",
        // Same-tag Variant and Error payloads cast across classes.
        "[`A(Id<`User>, i64), `A(Id<`Order>, string)]",
        "[`A(Id<`Order>, i64), `A(Id<`User>, string)]",
        "[`A(Id<`Order>, string), `A(Id<`User>, bool)]",
        "[`A(Id<`Order>, string), `A(Id<`User>, duration)]",
        "[`A(Id<`Order>, string), `A(Id<`User>, datetime)]",
        "[`A(Id<`Order>, string), `A(Id<`User>, `Foo)]",
        "[`A(Id<`Order>, i64), `A(Id<`User>, bool)]",
        "[`A(Id<`Order>, (i64, i64)), `A(Id<`User>, Array<i64>)]",
        "[`A(Id<`Order>, bytes), `A(Id<`User>, Array<i64>)]",
        "[`A(Id<`Order>, Meters), `A(Id<`User>, f64)]",
        "[`A({id: Id<`User>}), `A({id: Id<`Order>, opt: [i64, null]})]",
        "[Error<(Id<`Order>, string)>, Error<(Id<`User>, i64)>]",
        "[Error<(Id<`Order>, string)>, Error<(Id<`User>, `Foo)>]",
        "[`A(Id<`User>), `A(Id<`Order>)]",
        "[Array<Id<`User>>, Array<Id<`Order>>]",
        "[List<Id<`User>>, List<Id<`Order>>]",
        "[Map<Id<`User>, i64>, Map<Id<`Order>, i64>]",
        "[Map<i64, Id<`User>>, Map<i64, Id<`Order>>]",
        "[Error<Id<`User>>, Error<Id<`Order>>]",
        "[Rec<Id<`User>>, Rec<Id<`Order>>]",
        "[Same<Same<Id<`User>>>, Id<`Order>]",
        "[Same<Same<Same<Id<`User>>>>, Id<`Order>]",
        "[{id: Same<Same<Id<`User>>>}, {id: Id<`Order>}]",
        "[Same<Same<{id: Id<`User>}>>, {id: Id<`Order>}]",
        "[WrapSet<WrapSet<Id<`User>>>, Id<`Order>]",
    ] {
        let t = parse(bad);
        assert!(t.pack_refusal(&env).is_some(), "PackData should refuse {bad}");
    }

    // Disjoint composites and identical aliased types stay accepted.
    for ok in [
        "[{a: Id<`User>}, {b: Id<`Order>}]",
        "[`A(Id<`User>), `B(Id<`Order>)]",
        "[`A(Id<`User>), `A(Id<`Order>, i64)]",
        "[{k: `A, id: Id<`User>}, {k: `B, id: Id<`Order>}]",
        "[(Id<`User>, `A), (Id<`Order>, `B)]",
        "[(Id<`User>, i64), (Id<`Order>, string)]",
        "[(Id<`User>, i64), (Id<`Order>, f64)]",
        "[(Meters, Id<`User>), (Feet, Id<`Order>)]",
        "[`A(Id<`Order>, Meters), `A(Id<`User>, Feet)]",
        "[`A(Id<`Order>, Meters), `A(Id<`User>, null)]",
        "[`A({id: Id<`User>}), `A({id: Id<`Order>, req: i64})]",
        "[`A(Id<`User>, null), `A(Id<`Order>, i64)]",
        "[Array<Meters>, Array<Feet>]",
        "[Array<Id<`User>>, List<Id<`Order>>]",
        "[Map<`A, Id<`User>>, Map<`B, Id<`Order>>]",
        "[Map<Id<`User>, `A>, Map<Id<`Order>, `B>]",
        "[Error<`A(Id<`User>)>, Error<`B(Id<`Order>)>]",
        "[Rec<Meters>, Rec<Feet>]",
        "[{id: Id<`User>}, {id: Id<U>}]",
        "[Id<[Same<Same<`A>>, `B]>, Id<[`A, `B]>]",
        "[Id<[Same<Same<[`A, `B]>>, `C]>, Id<[`A, `B, `C]>]",
    ] {
        let t = parse(ok);
        assert!(t.pack_refusal(&env).is_none(), "PackData should admit {ok}");
    }

    // Sealed rigid and unfilled App interactions inside and beside composites.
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
    let pack = Type::Bound(Bound::PackData);
    let p = mk_var("p", &[pack.clone()]);
    let p2 = mk_var("p2", &[pack.clone()]);
    let n = mk_var("n", &[parse("[i64, f64]")]);
    let s = mk_var("s", &[parse("string")]);
    let dag_var = mk_var("d", &[parse("A25"), pack.clone()]);
    let ctor_c = mk_var("c", &[]);
    let app = |c: &Type, a: Type| Type::App(TypArc::new(c.clone()), TypArc::new(a));
    let tuple2 = |a: Type, b: Type| Type::Tuple(TypSlice::from_iter([a, b]));
    let union2 = |a: Type, b: Type| Type::Set(TypSlice::from_iter([a, b]));
    let id_u = parse("Id<`User>");
    let id_o = parse("Id<`Order>");

    assert!(
        union2(p.clone(), tuple2(id_u.clone(), parse("i64")))
            .pack_refusal(&env)
            .is_some()
    );
    assert!(
        union2(p.clone(), tuple2(parse("i64"), parse("string")))
            .pack_refusal(&env)
            .is_none()
    );
    assert!(
        union2(tuple2(p.clone(), parse("i64")), tuple2(id_u.clone(), parse("i64")))
            .pack_refusal(&env)
            .is_some()
    );
    assert!(
        union2(tuple2(p.clone(), parse("`A")), tuple2(id_u.clone(), parse("`B")))
            .pack_refusal(&env)
            .is_none()
    );
    assert!(
        union2(tuple2(p.clone(), parse("i64")), tuple2(p2, parse("i64")))
            .pack_refusal(&env)
            .is_some()
    );
    assert!(
        union2(tuple2(n, id_u.clone()), tuple2(parse("i64"), id_o.clone()))
            .pack_refusal(&env)
            .is_some()
    );
    assert!(
        union2(tuple2(s, id_u.clone()), tuple2(parse("i64"), id_o.clone()))
            .pack_refusal(&env)
            .is_none()
    );
    assert!(
        union2(p.clone(), tuple2(p.clone(), parse("i64"))).pack_refusal(&env).is_some()
    );
    assert!(
        union2(
            tuple2(app(&ctor_c, parse("i64")), parse("i64")),
            tuple2(id_u.clone(), parse("i64"))
        )
        .pack_refusal(&env)
        .is_some()
    );
    assert!(
        union2(
            tuple2(app(&ctor_c, parse("i64")), parse("i64")),
            tuple2(app(&ctor_c, parse("string")), parse("i64"))
        )
        .pack_refusal(&env)
        .is_some()
    );
    assert!(
        union2(
            tuple2(app(&ctor_c, parse("i64")), parse("`A")),
            tuple2(app(&ctor_c, parse("string")), parse("`B"))
        )
        .pack_refusal(&env)
        .is_none()
    );

    // Chained rigid bounds (`'a: 'b + PackData` vs `'b: 'a + PackData`) must be
    // symmetric and order-independent.
    let chain_b = mk_var("cb", &[pack.clone()]);
    let chain_a = mk_var("ca", &[chain_b.clone(), pack.clone()]);
    let arr_i64 = parse("Array<i64>");
    let arr_str = parse("Array<string>");
    assert!(
        union2(
            tuple2(arr_i64.clone(), chain_a.clone()),
            tuple2(arr_str.clone(), chain_b.clone()),
        )
        .pack_refusal(&env)
        .is_some()
    );
    assert!(
        union2(tuple2(arr_i64.clone(), chain_b), tuple2(arr_str.clone(), chain_a))
            .pack_refusal(&env)
            .is_some()
    );
    let int_b = mk_var("ib", &[parse("i64")]);
    let int_a = mk_var("ia", &[int_b.clone()]);
    assert!(
        union2(
            tuple2(arr_i64.clone(), int_a.clone()),
            tuple2(arr_str.clone(), int_b.clone())
        )
        .pack_refusal(&env)
        .is_none()
    );
    assert!(
        union2(tuple2(arr_i64, int_b), tuple2(arr_str, int_a))
            .pack_refusal(&env)
            .is_none()
    );

    // Alias DAG bound and composite alias DAG walk linearly (not 2^26).
    WIRE_STEPS.with(|c| c.set(0));
    assert!(union2(dag_var, id_u.clone()).pack_refusal(&env).is_none());
    let steps = WIRE_STEPS.with(|c| c.get());
    assert!(steps <= 512, "{steps} wire steps on depth-26 alias DAG bound");

    WIRE_STEPS.with(|c| c.set(0));
    assert!(parse("[A25, Id<`User>]").pack_refusal(&env).is_none());
    let steps = WIRE_STEPS.with(|c| c.get());
    assert!(steps <= 512, "{steps} wire steps on depth-26 alias union");

    WIRE_STEPS.with(|c| c.set(0));
    assert!(parse("[(P25, Id<`User>), (Q25, Id<`Order>)]").pack_refusal(&env).is_some());
    let steps = WIRE_STEPS.with(|c| c.get());
    assert!(steps <= 512, "{steps} wire steps on depth-26 tuple alias DAG");
}
