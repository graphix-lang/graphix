use super::*;
use crate::{
    expr::parser::parse_type,
    typ::{CastInput, Unnamed, cast::tests::typed},
};
use arcstr::literal;
use netidx_value::{Map, Value};
use std::time::Duration;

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

/// Declare `impl Cast for T {}` in `env` of each abstract type `names` names.
fn impl_cast(env: &mut Env, names: &[&str]) {
    use crate::{
        BindId, SourcePosition,
        env::ImplDef,
        expr::{ModPath, Origin},
        typ::CoreTrait,
    };
    use triomphe::Arc;

    let root = ModPath::root();
    let ori = Arc::new(Origin::default());
    let pos = SourcePosition::default();
    for name in names {
        env.register_impl(Arc::new(ImplDef {
            trait_id: CoreTrait::Cast.id(),
            trait_anchor: BindId::new(),
            target: Type::Abstract {
                id: AbstractId::of(&root, name),
                params: TypSlice::from_iter([]),
            },
            params: Arc::from_iter([]),
            scope: root.clone(),
            methods: imhm::Map::new(),
            declared: false,
            load: None,
            pos,
            ori: ori.clone(),
        }))
        .unwrap();
    }
}

#[test]
fn pack_refusal_catches_shared_abstract_tags_and_walks_dags_linearly() {
    use crate::expr::ModPath;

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
    impl_cast(&mut env, &["Meters", "Feet", "Wrap"]);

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
        "[`A(Id<`User>), `A(Id<`Order>)]",
        "[Array<Id<`User>>, Array<Id<`Order>>]",
        "[List<Id<`User>>, List<Id<`Order>>]",
        "[Map<Id<`User>, i64>, Map<Id<`Order>, i64>]",
        "[(array, Id<`User>), (Array<i64>, Id<`Order>)]",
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
        // A stored value keeps its number type, its kind and its fields.
        "[`A(Id<`User>, i64), `A(Id<`Order>, f64)]",
        "[Array<Array<Id<`User>>>, Array<List<Id<`Order>>>]",
        "[Map<Id<`User>, i64>, Map<Id<`Order>, u64>]",
        "[(Id<`User>, i64), (Id<`Order>, u64)]",
        "[(Id<`User>, i8), (Id<`Order>, u8)]",
        "[(Id<`User>, i32), (Id<`Order>, v64)]",
        "[{id: Id<`User>, n: i64}, {id: Id<`Order>, n: u64}]",
        "[(Id<`User>, f32), (Id<`Order>, f64)]",
        "[(Id<`Order>, decimal), (Id<`User>, f64)]",
        "[(Id<`User>, Array<i64>), (Id<`Order>, List<i64>)]",
        "[(Id<`Order>, List<string>), (Id<`User>, Array<i64>)]",
        "[{a: Id<`Order>, b: List<i64>}, {a: Id<`User>, b: Array<i64>}]",
        "[`A(Id<`Order>, Array<i64>), `A(Id<`User>, List<i64>)]",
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

/// `t` with a declared variable of the bounds `bounds` for its `'v`.
fn with_var(t: &Type, bounds: &[Type]) -> Type {
    use crate::typ::{RigidRef, tvar::Level};

    let name = ArcStr::from("v");
    let bounds = bounds.iter().cloned();
    let var = RigidRef::single(name.clone(), bounds, [], Level::GENERIC, false, 0);
    let mut known: LPooled<AHashMap<ArcStr, Type>> = LPooled::take();
    known.insert(name, Type::Rigid(var));
    t.replace_tvars(&known)
}

/// Whether `PackData` refuses `t` over the typedefs `defs`, and the steps of
/// the walk that says so.
fn pack_judged(defs: &[(String, String)], t: &str) -> (bool, usize) {
    let mut all = vec![("Id<'a>", "Abstract<i64>")];
    all.extend(defs.iter().map(|(name, body)| (&**name, &**body)));
    let (env, t) = typed(&all, t);
    let t = with_var(&t, &[]);
    WIRE_STEPS.with(|c| c.set(0));
    (t.pack_refusal(&env).is_some(), WIRE_STEPS.with(|c| c.get()))
}

/// `n` typedefs, `name`0 and on, each naming the `near` after it, or all of
/// them, in a union's variants or in a struct's nullable fields.
fn naming_each_other(
    name: &str,
    n: usize,
    near: usize,
    union: bool,
    end: &str,
) -> Vec<(String, String)> {
    (0..n)
        .map(|i| {
            let mut body = String::from(if union { "[" } else { "{" });
            for k in 1..=near {
                let j = (i + k) % n;
                let _ = match union {
                    true => write!(body, "`T{i}_{j}({name}{j}<'a>, i64), "),
                    false => write!(body, "f{j}: [{name}{j}<'a>, null], "),
                };
            }
            let _ = match union {
                true => write!(body, "`Z{i}({end})]"),
                false => write!(body, "z: {end}}}"),
            };
            (format!("{name}{i}<'a>"), body)
        })
        .collect()
}

// `PackData` asks once of each type and of each pair of types that name each
// other, not once along every path between them.
#[test]
fn pack_refusal_walks_types_that_name_each_other_once() {
    let (user, order) = ("Id<`User>", "Id<`Order>");
    for (t, ends, refuses) in [
        ("A0<i64>", ["i64", "i64"], false),
        ("A0<i64>", [user, order], false),
        ("A0<'v>", ["'a", "i64"], false),
        ("[(A0<i64>, Id<`User>), (B0<i64>, Id<`Order>)]", ["i64", "i64"], true),
        ("[(A0<i64>, `A), (B0<i64>, `A)]", [user, order], true),
        ("[(A0<i64>, i64), (B0<i64>, string)]", [user, order], false),
        ("[(A0<'v>, `A), (B0<'v>, `A)]", ["('a, i64)", "('a, string)"], false),
        ("[(A0<'v>, `A), (B0<'v>, `A)]", ["'a", order], true),
        ("[(Id<A0<i64>>, `A), (Id<B0<i64>>, `B)]", ["i64", "i64"], false),
        ("[(Id<A0<i64>>, `A), (Id<B0<i64>>, `A)]", ["i64", "i64"], false),
        ("[(Id<A0<i64>>, `A), (Id<B0<i64>>, `A)]", ["i64", "string"], true),
    ] {
        for union in [true, false] {
            for (n, near) in [(40, 2), (6, 6), (12, 12), (24, 24)] {
                let mut defs = naming_each_other("A", n, near, union, ends[0]);
                defs.extend(naming_each_other("B", n, near, union, ends[1]));
                let (refused, steps) = pack_judged(&defs, t);
                let what = format!("{t} ending {ends:?}, {near} of {n}, union: {union}");
                assert_eq!(refused, refuses, "{what}");
                // a pair of unions compares each member with each
                let pairs = if t.starts_with('[') && union { near } else { 0 };
                let limit = n * (near + 1) * (20 + 3 * pairs);
                assert!(steps <= limit, "{what}: {steps} steps, limit {limit}");
            }
        }
    }
}

// `JsonData` asks once of each type of those that name each other, and of a
// recursive one whose part is nullable.
#[test]
fn text_refusal_walks_types_that_name_each_other_once() {
    for (n, near) in [(1, 1), (40, 2), (24, 24)] {
        for (union, end, refuses) in
            [(true, "'a", false), (false, "'a", false), (false, "['a, string]", true)]
        {
            let mut defs = naming_each_other("A", n, near, union, end);
            defs.push(("L<'a>".into(), "[`Cons('a, [L<'a>, null]), `Of(A0<'a>)]".into()));
            let defs: Vec<_> = defs.iter().map(|(k, v)| (&**k, &**v)).collect();
            let (env, t) = typed(&defs, "L<i64>");
            WALK_STEPS.with(|c| c.set(0));
            let refused = t.text_refusal(&env).is_some();
            let steps = WALK_STEPS.with(|c| c.get());
            let what = format!("{near} of {n}, union: {union}, ending {end}");
            assert_eq!(refused, refuses, "{what}");
            let limit = 20 + 5 * n * (near + 1);
            assert!(steps <= limit, "{what}: {steps} steps, limit {limit}");
        }
    }
}

// An answer found while a type in progress was assumed to be what it turned
// out not to be is found again.
#[test]
fn pack_refusal_asks_again_what_rested_on_a_wrong_assumption() {
    let user_order = |name: &str, body: &str| {
        [("1", "Id<`User>", "i64"), ("2", "Id<`Order>", "string")].map(
            |(n, id, other)| {
                let body = body.replace("ID", id).replace("OTHER", other).replace('#', n);
                (format!("{name}{n}"), body)
            },
        )
    };
    let judged = |defs: &[(&str, &str)], t: &str| {
        let defs: Vec<_> = defs.iter().flat_map(|(n, b)| user_order(n, b)).collect();
        pack_judged(&defs, t).0
    };
    // Y holds no abstract but through K, whose pair is asked of first and
    // collides where another part tells its two sides apart
    let defs = [("K", "(Y#, ID)"), ("Y", "[`C(K#, i64), `N]")];
    let t = "[`R([`P(K1, i64), `Q(Y1)]), `R([`P(K2, string), `Q(Y2)])]";
    assert!(judged(&defs, t));
    // the same of whether a type holds an abstract at all
    assert!(judged(&defs, "[`J(K1), `K(K2), `M(Y1), `M(Y2)]"));
    // Y collides only if K's two sides meet, and they do not
    let defs = [("K", "(Y#, OTHER)"), ("Y", "[`B(Y#, i64), `C(K#, ID)]")];
    assert!(!judged(&defs, "[`R([`P(K1), `Q(Y1)]), `R([`P(K2), `Q(Y2)])]"));
    // the two Y are one type only if the two K are, and they are not
    let defs = [("K", "(Y#, OTHER)"), ("Y", "Array<K#>")];
    let t = "[`R([`P(Id<K1>, i64), `Q(Id<Y1>)]), `R([`P(Id<K2>, string), `Q(Id<Y2>)])]";
    assert!(judged(&defs, t));
}

// `PackData` judges a type as the walk along every path of it does, which
// keeps no answer.
#[test]
fn pack_refusal_judges_as_the_walk_along_every_path() {
    /// A type over the names N0 to N`n` and G, a leaf as often as not.
    fn part(g: &mut Gen, n: usize, leaves: &[&str], depth: usize) -> CompactString {
        match g.pick(if depth == 0 { 7 } else { 13 }) {
            0..2 => return g.one(leaves).into(),
            2..5 => return format_compact!("N{}", g.pick(n)),
            5 => return format_compact!("G<{}>", g.one(leaves)),
            6 => return format_compact!("Id<N{}>", g.pick(n)),
            _ => (),
        }
        let a = part(g, n, leaves, depth - 1);
        let b = part(g, n, leaves, depth - 1);
        match g.pick(6) {
            0 => format_compact!("G<{a}>"),
            1 => format_compact!("Array<{a}>"),
            2 => format_compact!("[{a}, null]"),
            3 => format_compact!("[{a}, {b}]"),
            4 => format_compact!("({a}, {b})"),
            _ => format_compact!("{}({a}, {b})", g.one(&["`T", "`U"])),
        }
    }

    let leaves = ["i64", "string", "`A", "array", "Id<`User>", "Id<`User>", "Id<`Order>"];
    let open = [&leaves[..], &["'v", "'v"]].concat();
    let mut g = Gen(0x2545f4914f6cdd1d);
    let (mut admitted, mut refused) = (0, 0);
    for _ in 0..8000 {
        let n = 1 + g.pick(3);
        let mut defs = vec![("Id<'a>".to_string(), "Abstract<i64>".to_string())];
        // each name twice, alike but for what the second holds of the first's
        for i in 0..n {
            let mut member = |tag| {
                let (a, b) = (part(&mut g, n, &leaves, 1), part(&mut g, n, &leaves, 1));
                format!("{tag}({a}, {b})")
            };
            let body = format!("[{}, {}, `A]", member("`T"), member("`U"));
            let other =
                body.replace('N', "M").replace("G<", "H<").replace("User", "Order");
            let other = match g.pick(3) {
                0 => other.replace("i64", "string"),
                _ => other,
            };
            defs.push((format!("N{i}"), body));
            defs.push((format!("M{i}"), other));
        }
        let rec = format!("[`T(G<'a>, 'a), `U('a, N{}), `A]", g.pick(n));
        defs.push(("H<'a>".into(), rec.replace('N', "M").replace("G<", "H<")));
        defs.push(("G<'a>".into(), rec));
        let defs: Vec<(&str, &str)> = defs.iter().map(|(k, v)| (&**k, &**v)).collect();
        // the parts met one after another in one walk, the last to say what
        // the ones before it left behind
        let parts = [(); 3].map(|_| (g.pick(n), part(&mut g, n, &open, 1)));
        let first = parts.each_ref().map(|(i, p)| format!("(N{i}, {p})"));
        let second = parts.map(|(i, p)| {
            let p = match g.pick(2) {
                0 => p.replace('N', "M").replace("G<", "H<"),
                _ => part(&mut g, n, &open, 1).into(),
            };
            format!("(M{i}, {p})")
        });
        let side = |[a, b, c]: [String; 3]| format!("`R([`P{a}, `Q{b}, `S{c}])");
        let (first, second) = (side(first), side(second));
        let Ok((env, t)) = Env::typed_at_root(&defs, &format!("[{first}, {second}]"))
        else {
            continue;
        };
        let bounds: Vec<Type> = (0..g.pick(3))
            .map(|_| crate::typ::cast::tests::parsed(&env, &part(&mut g, n, &leaves, 1)))
            .collect();
        let t = with_var(&t, &bounds);
        WIRE_STEPS.with(|c| c.set(0));
        WALK_STEPS.with(|c| c.set(0));
        let kept = t.pack_refusal(&env);
        // the paths of a larger one are too many to walk
        if WIRE_STEPS.with(|c| c.get()) > 150 {
            continue;
        }
        WIRE_EVERY_PATH.with(|p| p.set(true));
        let every = t.pack_refusal(&env);
        WIRE_EVERY_PATH.with(|p| p.set(false));
        // which abstract type of several is named may differ
        let why = |r: &Option<PackRefusal>| {
            r.as_ref().map(|r| {
                r.told(&t).1.split(" the abstract tag").next().unwrap().to_string()
            })
        };
        assert_eq!(why(&kept), why(&every), "{t} where {defs:?}, 'v: {bounds:?}");
        match kept {
            Some(_) => refused += 1,
            None => admitted += 1,
        }
    }
    assert!(admitted > 500 && refused > 1000, "{admitted} admitted, {refused} refused");
}

/// Random types of few names and shapes, so that a union's members are
/// often alike, and values of them.
struct Gen(u64);

impl Gen {
    fn pick(&mut self, n: usize) -> usize {
        self.0 ^= self.0 << 13;
        self.0 ^= self.0 >> 7;
        self.0 ^= self.0 << 17;
        (self.0 >> 33) as usize % n
    }

    fn one<T: Copy>(&mut self, of: &[T]) -> T {
        of[self.pick(of.len())]
    }

    /// A type with `?` for each leaf.
    fn shape(&mut self, depth: usize) -> CompactString {
        if depth == 0 {
            return "?".into();
        }
        let list = |g: &mut Self, n: usize, each: &dyn Fn(usize) -> &'static str| {
            let mut out = CompactString::default();
            for i in 0..n {
                let _ = write!(out, "{}{}", if i > 0 { ", " } else { "" }, each(i));
                out.push_str(&g.shape(depth - 1));
            }
            out
        };
        match self.pick(10) {
            0 | 1 => "?".into(),
            2 => format_compact!("({})", list(self, 2, &|_| "")),
            3 | 4 => {
                let n = 1 + self.pick(3);
                format_compact!("{{{}}}", list(self, n, &|i| ["a: ", "b: ", "c: "][i]))
            }
            5 | 6 => {
                let n = 1 + self.pick(2);
                format_compact!("{}({})", self.one(&["`A", "`B"]), list(self, n, &|_| ""))
            }
            7 => format_compact!(
                "{}<{}>",
                self.one(&["Array", "List", "Error"]),
                self.shape(depth - 1)
            ),
            8 => format_compact!(
                "Map<{}, {}>",
                self.one(&["string", "`A", "[i64, u64]"]),
                self.shape(depth - 1)
            ),
            _ => {
                let n = 2 + self.pick(2);
                format_compact!("[{}]", list(self, n, &|_| ""))
            }
        }
    }

    /// A union of a few types: most of one shape, alike in most leaves.
    fn union(&mut self) -> CompactString {
        const LEAVES: &[&str] = &[
            "i64",
            "i64",
            "u64",
            "z32",
            "f64",
            "f32",
            "decimal",
            "string",
            "string",
            "bool",
            "null",
            "duration",
            "bytes",
            "`A",
            "`B",
            "Meters",
            "Feet",
            "Box",
            "Id<`User>",
            "Id<`Order>",
            "Id<`User>",
            "Id<`Order>",
            "Any",
            "array",
        ];
        let shape = self.shape(2);
        let common: Vec<&str> = shape.matches('?').map(|_| self.one(LEAVES)).collect();
        let mut out = CompactString::from("[");
        for i in 0..2 + self.pick(3) {
            let other = (self.pick(4) == 0).then(|| self.shape(2));
            let mut leaf = 0;
            out.push_str(if i > 0 { ", " } else { "" });
            for c in other.as_ref().unwrap_or(&shape).chars() {
                match c {
                    '?' => {
                        let same = other.is_none() && self.pick(3) > 0;
                        out.push_str(if same { common[leaf] } else { self.one(LEAVES) });
                        leaf += 1
                    }
                    c => out.push(c),
                }
            }
        }
        out.push(']');
        out
    }

    fn value(&mut self, env: &Env, t: &Type) -> Value {
        use crate::{list, rep};
        let vals = |g: &mut Self, ts: &[Type]| -> Vec<Value> {
            ts.iter().map(|t| g.value(env, t)).collect()
        };
        match t {
            Type::Primitive(p) => {
                let ts: Vec<Typ> = p.iter().collect();
                let text = self.one(&["i64:5", "5", "true", "A", "1.5"]);
                match self.one(&ts) {
                    Typ::I64 => Value::I64(5),
                    Typ::U64 => Value::U64(5),
                    Typ::Z32 => Value::Z32(5),
                    Typ::F64 => Value::F64(self.one(&[5.0, 1.5])),
                    Typ::F32 => Value::F32(self.one(&[5.0, 1.5])),
                    Typ::Decimal => Value::Decimal(triomphe::Arc::new(5.into())),
                    Typ::String => Value::String(text.into()),
                    Typ::Bool => Value::Bool(true),
                    Typ::Null => Value::Null,
                    Typ::Duration => {
                        Value::Duration(triomphe::Arc::new(Duration::from_secs(5)))
                    }
                    Typ::Bytes => Value::Bytes(bytes::Bytes::from_static(&[5]).into()),
                    Typ::Array => Value::Array([Value::I64(5)].into()),
                    Typ::Map => {
                        Value::Map(Map::from_iter([(Value::from("k"), Value::I64(5))]))
                    }
                    Typ::Error => Value::Error(Value::I64(5).into()),
                    t => panic!("no value of {t:?}"),
                }
            }
            Type::Set(ts) => {
                let t = &ts[self.pick(ts.len())];
                self.value(env, t)
            }
            Type::Tuple(ts) => rep::tuple(vals(self, ts)),
            Type::Struct(fs) => rep::structure(
                fs.iter()
                    .map(|(n, t, _)| (n.clone(), self.value(env, t)))
                    .collect::<Vec<_>>(),
            ),
            Type::Variant(tag, ts, _) => rep::make_variant(tag.clone(), vals(self, ts)),
            Type::Array(e) | Type::List(e) => {
                let vs: Vec<Value> =
                    (0..self.pick(3)).map(|_| self.value(env, e)).collect();
                match t {
                    Type::Array(_) => Value::Array(vs.into()),
                    _ => list::from_iter(vs.into_iter()),
                }
            }
            Type::Map(m) => {
                let n = self.pick(3);
                Value::Map(Map::from_iter(
                    (0..n)
                        .map(|_| (self.value(env, &m.key), self.value(env, &m.value)))
                        .collect::<Vec<_>>(),
                ))
            }
            Type::Error(e) => Value::Error(self.value(env, e).into()),
            Type::Abstract { id, params } => {
                let rep = env.abstract_reps.get(id).unwrap();
                let inside = self.value(env, &rep.instantiate_with(params));
                crate::abstract_value::wrap(*id, rep.name.clone(), params.clone(), inside)
            }
            Type::Ref(_) => self.value(env, &t.lookup_ref(env).unwrap()),
            // data alone: what reads an abstract as `Any` reads its data
            Type::Any => match self.pick(2) {
                0 => Value::I64(5),
                _ => Value::Array([Value::Null].into()),
            },
            t => panic!("no value of {t}"),
        }
    }
}

/// Whether `a` and `b` are one value of one type.
fn identical(a: &Value, b: &Value) -> bool {
    use crate::{abstract_value::get, rep};
    match (a, b) {
        (Value::Array(x), Value::Array(y)) => {
            rep::kind(a) == rep::kind(b)
                && x.len() == y.len()
                && x.iter().zip(y.iter()).all(|(x, y)| identical(x, y))
        }
        (Value::Map(x), Value::Map(y)) => {
            x.len() == y.len()
                && x.into_iter()
                    .zip(y.into_iter())
                    .all(|((k, v), (l, w))| identical(k, l) && identical(v, w))
        }
        (Value::Error(x), Value::Error(y)) => identical(x, y),
        _ => match (get(a), get(b)) {
            (Some(x), Some(y)) => {
                x.id == y.id && x.params == y.params && identical(&x.payload, &y.payload)
            }
            _ => Typ::get(a) == Typ::get(b) && a == b,
        },
    }
}

/// Stored data as a program whose every record has a field more wrote it.
fn newer_records(v: &Value) -> Value {
    use crate::rep;
    let parts = rep::map_parts(v, &mut |v| Ok::<_, ()>(Some(newer_records(v)))).unwrap();
    let v = parts.unwrap_or_else(|| v.clone());
    match rep::struct_fields(&v) {
        Some(fs) => {
            let more = rep::make_field(literal!("zz"), Value::Bool(true));
            rep::structure_of_fields(
                fs.iter().cloned().chain([more]).collect::<Vec<_>>().into_iter(),
            )
        }
        None => v,
    }
}

// `PackData` admits a union where every value of it reads back as it was
// written, in the member it was of, and refuses one where some value does
// not. A field no member names changes nothing of that.
#[test]
fn stored_values_read_back_as_the_member_that_wrote_them() {
    use crate::{
        abstract_value::{CastHook, ValueHookDispatch, to_marked_data, with_value_hooks},
        rep::{decode_marked_data, encode_marked_data},
    };

    let (mut env, _) = typed(
        &[
            ("Id<'a>", "Abstract<i64>"),
            ("Meters", "Abstract<f64>"),
            ("Feet", "Abstract<f64>"),
            ("Box", "Abstract<{a: [Meters, f64], b: [i64, string]}>"),
        ],
        "i64",
    );
    impl_cast(&mut env, &["Meters", "Feet", "Box"]);
    let hooks = ValueHookDispatch {
        state: std::ptr::null_mut(),
        eq: |_, _, _| None,
        eq_applies: |_, _| false,
        hash: |_, _| None,
        cmp: |_, _, _| None,
        cmp_applies: |_, _| false,
        fmt: |_, _| None,
        to_value: |_, _| Some(CastHook::Representation),
        from_value: |_, _, _| Some(CastHook::Representation),
        read_as_rep: |_, _| true,
    };
    let mut g = Gen(0x9e3779b97f4a7c15);
    let (mut admitted, mut refused) = (0, 0);
    with_value_hooks(&hooks, || {
        for _ in 0..4000 {
            let union = g.union();
            // no value here holds an abstract as `Any` does
            let open = union.contains("Any") || union.contains("array");
            let t = parse_type(&union)
                .unwrap()
                .scope_refs(&crate::expr::ModPath::root())
                .normalize();
            t.seed_refs(&env);
            let mut reads_back = || {
                let v = g.value(&env, &t);
                let mut buf = Vec::new();
                encode_marked_data(&to_marked_data(&v).unwrap(), &mut buf).unwrap();
                let stored = decode_marked_data(&mut &*buf).unwrap();
                let newer = newer_records(&stored);
                let back = t.cast_marked_value(&env, stored);
                let from_newer = t
                    .cast_with(
                        &env,
                        None,
                        newer,
                        CastInput::Marked,
                        true,
                        Unnamed::Dropped,
                    )
                    .unwrap_or_else(|e| e);
                (
                    identical(&v, &back) && identical(&v, &from_newer),
                    v,
                    (back, from_newer),
                )
            };
            match t.pack_refusal(&env) {
                Some(_) => {
                    refused += 1;
                    assert!(
                        open || (0..1000).any(|_| !reads_back().0),
                        "{t} refused needlessly"
                    );
                }
                None => {
                    admitted += 1;
                    for _ in 0..8 {
                        let (same, v, back) = reads_back();
                        assert!(same, "{t}: wrote {v:?}, read {back:?}");
                    }
                }
            }
        }
    });
    assert!(admitted > 2000 && refused > 100, "{admitted} admitted, {refused} refused");
}

// A union reads a stored value of a recursive type in one walk of it, not
// one for each level: what a part was written as is decided once.
#[test]
fn a_stored_value_of_a_recursive_type_is_placed_in_one_walk() {
    use crate::{rep, typ::cast::tests::is_a_steps};

    let l = "[`Cons(L<'a>, 'a), `Cons(L<'a>, i64), `Nil]";
    let (env, t) = typed(&[("W", "Abstract<i64>"), ("L<'a>", l)], "L<W>");
    let v = (0..200).fold(rep::make_variant(ArcStr::from("Nil"), []), |v, _| {
        rep::make_variant(ArcStr::from("Cons"), [v, Value::I64(1)])
    });
    let steps = is_a_steps(|| assert_eq!(t.cast_marked_value(&env, v.clone()), v));
    assert!(steps <= 2 * 200, "{steps} steps for 200 levels");

    // every record of it a newer one, which two members take
    let (env, t) =
        typed(&[("T", "[{n: i64, t: T}, {n: i64, t: T, z: [i64, null]}, null]")], "T");
    let nest = |more: bool| {
        (0..200).fold(Value::Null, |v, _| {
            let more = more.then(|| (literal!("x"), Value::Bool(true)));
            let fields = [(literal!("n"), Value::I64(1)), (literal!("t"), v)];
            rep::structure(fields.into_iter().chain(more).collect::<Vec<_>>().into_iter())
        })
    };
    let steps = is_a_steps(|| {
        let back = t.cast_with(
            &env,
            None,
            nest(true),
            CastInput::Marked,
            true,
            Unnamed::Dropped,
        );
        assert_eq!(back, Ok(nest(false)))
    });
    assert!(steps <= 12 * 200, "{steps} steps for 200 newer levels");

    // a member that takes the rest as `Any`, tried first at every level
    let (env, t) = typed(
        &[("W", "Abstract<i64>"), ("T", "[`A(Any, u8), `A(T, i64), `Nil]")],
        "[(W, T), (W, T, i64)]",
    );
    let v = (0..200).fold(rep::make_variant(ArcStr::from("Nil"), []), |v, _| {
        rep::make_variant(ArcStr::from("A"), [v, Value::I64(1)])
    });
    let v = rep::tuple([rep::make_abstract(ArcStr::from("W"), Value::I64(1)), v]);
    let steps = is_a_steps(|| drop(t.cast_marked_value(&env, v)));
    assert!(steps <= 4 * 200, "{steps} steps for 200 levels under `Any`");
}

#[test]
fn same_inner_distinguishes_error_members_in_unions() {
    use crate::expr::ModPath;

    let (mut env, _) =
        typed(&[("Id<'a>", "Abstract<i64>"), ("Res<'r, 'e>", "['r, Error<'e>]")], "i64");
    let root = ModPath::root();
    impl_cast(&mut env, &["Id"]);

    let parse = |s: &str| {
        let t = parse_type(s).unwrap().scope_refs(&root);
        t.seed_refs(&env);
        t
    };

    for bad in [
        "[Id<Res<i64, `A>>, Id<Res<i64, `B>>]",
        "[Id<Res<i64, `A>>, Id<i64>]",
        "[Id<[i64, error]>, Id<i64>]",
        "[Id<[i64, error]>, Id<Res<i64, `A>>]",
    ] {
        let t = parse(bad);
        assert!(t.pack_refusal(&env).is_some(), "PackData should refuse {bad}");
        assert!(t.text_refusal(&env).is_some(), "JsonData should refuse {bad}");
    }
    assert!(
        parse("[`A(Res<i64, `A>), `A(Res<i64, `B>)]").text_refusal(&env).is_some(),
        "JsonData should refuse variants differing only in error payload"
    );
    assert!(
        parse("[`A(Id<[i64, error]>), `A(Id<i64>)]").text_refusal(&env).is_some(),
        "JsonData should refuse variants holding abstracts differing only by primitive error"
    );
    assert!(
        parse("[`A(Id<[i64, error]>), `A(Id<Res<i64, `A>>)]")
            .text_refusal(&env)
            .is_some(),
        "JsonData should refuse variants holding abstracts differing between error and Error<`A>"
    );

    for ok in [
        "[Id<Res<i64, `A>>, Id<Res<i64, `A>>]",
        "[Id<[i64, error]>, Id<[i64, error]>]",
        "[`A(Res<i64, `A>), `A([i64, Error<`A>])]",
    ] {
        let t = parse(ok);
        assert!(t.pack_refusal(&env).is_none(), "PackData should admit {ok}");
        assert!(t.text_refusal(&env).is_none(), "JsonData should admit {ok}");
    }
}

#[test]
fn pack_refusal_tracks_bare_abstract_mode_for_custom_from_value() {
    use crate::{
        BindId, SourcePosition,
        env::ImplDef,
        expr::{ModPath, Origin},
        typ::CoreTrait,
    };
    use triomphe::Arc;

    let (mut env, _) = typed(
        &[
            ("Meters", "Abstract<f64>"),
            ("Feet", "Abstract<f64>"),
            ("Ai64", "Abstract<i64>"),
            ("Bu64", "Abstract<u64>"),
            ("Af32", "Abstract<f32>"),
            ("Adec", "Abstract<decimal>"),
            ("Aarr", "Abstract<Array<i64>>"),
            ("AarrStr", "Abstract<Array<string>>"),
            ("Astr", "Abstract<string>"),
            ("ErrAbs", "Abstract<Error<string>>"),
            ("MetersAlias", "Meters"),
            ("Custom", "Abstract<i64>"),
            ("Outer", "Abstract<[Meters, f64]>"),
            ("SharedUnion", "[Meters, f64]"),
            ("BoxDirect", "Abstract<[Meters, f64]>"),
            ("BoxTwoAbs", "Abstract<[Meters, Feet]>"),
            ("BoxNumAbs", "Abstract<[Ai64, Bu64]>"),
            ("BoxNumPrim", "Abstract<[Ai64, u64]>"),
            ("BoxF32F64", "Abstract<[Af32, f64]>"),
            ("BoxDecF64", "Abstract<[Adec, f64]>"),
            ("BoxNumProd", "Abstract<[(Meters, i64), (f64, u64)]>"),
            ("BoxTuple", "Abstract<[(Meters, i64), (f64, i64)]>"),
            ("BoxTupleStr", "Abstract<[(Meters, i64), (f64, string)]>"),
            ("BoxArrList", "Abstract<[Aarr, List<i64>]>"),
            ("BoxArrTuple", "Abstract<[Aarr, (i64, i64)]>"),
            ("BoxArrVar", "Abstract<[AarrStr, `Tag(string)]>"),
            ("BoxArrMetersTuple", "Abstract<[Array<Meters>, (f64, f64)]>"),
            ("BoxArrMetersList", "Abstract<[Array<Meters>, List<f64>]>"),
            ("BoxBareTag", "Abstract<[Astr, `Tag]>"),
            ("BoxArray", "Abstract<[Array<Meters>, Array<f64>]>"),
            ("BoxStruct", "Abstract<[{a: Meters}, {a: f64}]>"),
            ("BoxCustom", "Abstract<[Custom, string]>"),
            ("BoxAlias", "Abstract<SharedUnion>"),
            ("BoxNested", "Abstract<Outer>"),
            ("BoxRec", "Abstract<[BoxRec, i64]>"),
            ("BoxAny", "Abstract<[(Meters, [i64, string]), (Any, i64)]>"),
            ("BoxPrimArr", "Abstract<[(Array<Meters>, [i64, string]), (array, i64)]>"),
            ("BoxErrCollision", "Abstract<[Error<Meters>, Error<f64>]>"),
            ("BoxErrAny", "Abstract<[Error<Meters>, error]>"),
            ("BoxErrAbsVsErr", "Abstract<[ErrAbs, Error<`E>]>"),
            ("BoxCustomVsErr", "Abstract<[Custom, Error<string>]>"),
            ("BoxSameTag", "Abstract<[`M(Meters), `M(f64)]>"),
            ("BoxErrSameTag", "Abstract<[Error<`M(Meters)>, Error<`M(f64)>]>"),
            ("BoxNull", "Abstract<[Meters, null]>"),
            ("BoxResult", "Abstract<[Meters, Error<`E>]>"),
            ("BoxNullErr", "Abstract<[Meters, null, error]>"),
            ("BoxTagged", "Abstract<[`M(Meters), `F(f64)]>"),
            ("BoxTaggedNull", "Abstract<[`M(Meters), `F(Feet), null]>"),
            ("BoxErrTagged", "Abstract<[Error<`M(Meters)>, Error<`F(f64)>]>"),
            ("BoxDupAbs", "Abstract<[Meters, MetersAlias]>"),
            ("Aopt", "Abstract<[i64, null]>"),
            ("State", "Abstract<[`On, `Off]>"),
            ("Port", "Abstract<i64>"),
            ("BoxListPortArrPort", "Abstract<[List<Port>, Array<Port>]>"),
            ("BoxArrPortTuplePort", "Abstract<[Array<Port>, (Port, Port)]>"),
            ("BoxArrF64TupleF64", "Abstract<[Array<f64>, (f64, f64)]>"),
            (
                "BoxArrF64TupleF64Named",
                "Abstract<[Array<f64>, (f64, f64), `Named(Port)]>",
            ),
            ("BoxAoptNull", "Abstract<[Aopt, null]>"),
            ("BoxCustomNull", "Abstract<[Custom, null]>"),
            ("BoxMapStateArr", "Abstract<[Map<string, State>, Array<(string, State)>]>"),
            ("BoxPlainUnion", "Abstract<[i64, string]>"),
        ],
        "i64",
    );
    let root = ModPath::root();
    impl_cast(
        &mut env,
        &[
            "Meters", "Feet", "Ai64", "Bu64", "Af32", "Adec", "Aarr", "AarrStr", "Astr",
            "ErrAbs", "Outer", "Aopt", "State", "Port",
        ],
    );

    let ori = Arc::new(Origin::default());
    let pos = SourcePosition::default();
    let mut reg_cast = |name: &str, has_to: bool, has_from: bool| {
        let mut methods = imhm::Map::new();
        if has_to {
            methods =
                methods.insert(CompactString::const_new("to_value"), BindId::new()).0;
        }
        if has_from {
            methods =
                methods.insert(CompactString::const_new("from_value"), BindId::new()).0;
        }
        env.register_impl(Arc::new(ImplDef {
            trait_id: CoreTrait::Cast.id(),
            trait_anchor: BindId::new(),
            target: Type::Abstract {
                id: AbstractId::of(&root, name),
                params: TypSlice::from_iter([]),
            },
            params: Arc::from_iter([]),
            scope: root.clone(),
            methods,
            declared: false,
            load: None,
            pos,
            ori: ori.clone(),
        }))
        .unwrap();
    };
    reg_cast("Custom", true, false);
    for name in [
        "BoxDirect",
        "BoxTwoAbs",
        "BoxNumAbs",
        "BoxNumPrim",
        "BoxF32F64",
        "BoxDecF64",
        "BoxNumProd",
        "BoxTuple",
        "BoxTupleStr",
        "BoxArrList",
        "BoxArrTuple",
        "BoxArrVar",
        "BoxArrMetersTuple",
        "BoxArrMetersList",
        "BoxBareTag",
        "BoxArray",
        "BoxStruct",
        "BoxCustom",
        "BoxAlias",
        "BoxNested",
        "BoxRec",
        "BoxAny",
        "BoxPrimArr",
        "BoxErrCollision",
        "BoxErrAny",
        "BoxErrAbsVsErr",
        "BoxCustomVsErr",
        "BoxSameTag",
        "BoxErrSameTag",
        "BoxNull",
        "BoxResult",
        "BoxNullErr",
        "BoxTagged",
        "BoxTaggedNull",
        "BoxErrTagged",
        "BoxDupAbs",
        "BoxListPortArrPort",
        "BoxArrPortTuplePort",
        "BoxArrF64TupleF64",
        "BoxArrF64TupleF64Named",
        "BoxAoptNull",
        "BoxCustomNull",
        "BoxMapStateArr",
        "BoxPlainUnion",
    ] {
        reg_cast(name, false, true);
    }

    let check = |s: &str| {
        let t = parse_type(s).unwrap().scope_refs(&root);
        t.seed_refs(&env);
        t.pack_refusal(&env)
    };

    for bad in [
        "BoxDirect",
        "BoxTwoAbs",
        "BoxNumAbs",
        "BoxNumPrim",
        "BoxF32F64",
        "BoxDecF64",
        "BoxNumProd",
        "BoxTuple",
        "BoxArrList",
        "BoxArrTuple",
        "BoxArrVar",
        "BoxArrMetersTuple",
        "BoxArrMetersList",
        "BoxBareTag",
        "BoxArray",
        "BoxStruct",
        "BoxCustom",
        "BoxAlias",
        "BoxNested",
        "BoxRec",
        "BoxAny",
        "BoxPrimArr",
        "BoxErrCollision",
        "BoxErrAny",
        "BoxErrAbsVsErr",
        "BoxCustomVsErr",
        "BoxSameTag",
        "BoxErrSameTag",
        "BoxListPortArrPort",
        "BoxArrPortTuplePort",
        "BoxArrF64TupleF64",
        "BoxArrF64TupleF64Named",
        "BoxAoptNull",
        "{a: SharedUnion, b: BoxAlias}",
    ] {
        assert!(check(bad).is_some(), "PackData should refuse {bad}");
        WIRE_EVERY_PATH.with(|p| p.set(true));
        let every = check(bad);
        WIRE_EVERY_PATH.with(|p| p.set(false));
        assert!(every.is_some(), "WIRE_EVERY_PATH should also refuse {bad}");
    }
    for ok in [
        "SharedUnion",
        "BoxTupleStr",
        "BoxNull",
        "BoxResult",
        "BoxNullErr",
        "BoxTagged",
        "BoxTaggedNull",
        "BoxErrTagged",
        "BoxDupAbs",
        "BoxCustomNull",
        "BoxMapStateArr",
        "BoxPlainUnion",
    ] {
        assert!(check(ok).is_none(), "PackData should admit {ok}");
        WIRE_EVERY_PATH.with(|p| p.set(true));
        let every = check(ok);
        WIRE_EVERY_PATH.with(|p| p.set(false));
        assert!(every.is_none(), "WIRE_EVERY_PATH should also admit {ok}");
    }
}

#[test]
fn bare_abstract_pack_refusal_admits_disjoint_and_refuses_colliding() {
    use crate::{
        BindId, SourcePosition,
        env::ImplDef,
        expr::{ModPath, Origin},
        typ::CoreTrait,
    };
    use triomphe::Arc;

    let (mut env, _) = typed(
        &[
            ("Port", "Abstract<i64>"),
            ("Meters", "Abstract<f64>"),
            ("Astr", "Abstract<string>"),
            ("Aarr", "Abstract<Array<i64>>"),
            ("ATuple", "Abstract<(i64, i64)>"),
            ("AVar", "Abstract<`Foo>"),
            ("Alist", "Abstract<List<i64>>"),
            ("Wrap<'a>", "Abstract<'a>"),
            ("StrOrInt", "Abstract<[string, i64]>"),
            ("InnerFromVal", "Abstract<i64>"),
            ("Endpoint", "Abstract<[Port, string]>"),
            ("OkPortBool", "Abstract<[Port, bool]>"),
            ("OkPortBytes", "Abstract<[Port, bytes]>"),
            ("OkPortTuple", "Abstract<[Port, (i64, i64)]>"),
            ("OkPortStruct", "Abstract<[Port, {a: i64}]>"),
            ("OkPortArr", "Abstract<[Port, Array<i64>]>"),
            ("OkStrPayloadTag", "Abstract<[Astr, `Tag(string)]>"),
            ("OkArrTupleDisjoint", "Abstract<[Array<Meters>, (string, string)]>"),
            ("OkArrArrDisjoint", "Abstract<[Array<Meters>, Array<string>]>"),
            ("OkMapDisjoint", "Abstract<[Map<string, Meters>, Map<string, string>]>"),
            ("OkErrDisjoint", "Abstract<[Error<Meters>, Error<string>]>"),
            ("OkTupleDiffTags", "Abstract<[(Meters, `A), (f64, `B)]>"),
            ("OkTupleNull", "Abstract<[(Meters, i64), (f64, null)]>"),
            ("OkStructDiffFields", "Abstract<[{a: Meters}, {b: f64}]>"),
            ("OkListArrNull", "Abstract<[List<Meters>, Array<null>]>"),
            ("OkWrapDisjoint", "Abstract<[Wrap<Port>, Wrap<string>]>"),
            ("OkUnionAbsDisjoint", "Abstract<[StrOrInt, bool]>"),
            ("OkMergedTupleSameAbs", "Abstract<[(Meters, i64), (Meters, string)]>"),
            ("TMi", "(Meters, i64)"),
            ("TMs", "(Meters, string)"),
            ("OkTupleFlip", "Abstract<[(Meters, i64), (string, f64)]>"),
            ("OkTupleSameAbsStr", "Abstract<[TMi, TMs]>"),
            (
                "OkTupleSameAbsTwoPos",
                "Abstract<[(Meters, i64, bool), (Meters, string, i64)]>",
            ),
            ("OkSameTagStr", "Abstract<[`M(Meters), `M(string)]>"),
            ("OkStructStr", "Abstract<[{a: Meters}, {a: string}]>"),
            ("OkStructOpt", "Abstract<[{a: Meters}, {a: f64, b: [i64, null]}]>"),
            ("OkListStr", "Abstract<[List<Meters>, List<string>]>"),
            ("OkListArrStr", "Abstract<[List<Meters>, Array<string>]>"),
            ("BadAarrArrStr", "Abstract<[Aarr, Array<string>]>"),
            ("BadAarrListStr", "Abstract<[Aarr, List<string>]>"),
            ("OkATupleStr", "Abstract<[ATuple, (string, string)]>"),
            ("BadAVarStr", "Abstract<[AVar, string]>"),
            ("BadAlistArrStr", "Abstract<[Alist, Array<string>]>"),
            ("OkInnerFromValStr", "Abstract<[InnerFromVal, string]>"),
            ("ArrM", "Array<Meters>"),
            ("BadArrStruct", "Abstract<[Array<Array<[string, Meters]>>, {a: f64}]>"),
            ("BadRecNull", "Abstract<[BadRecNull, null]>"),
            ("BadArrPrim", "Abstract<[ArrM, array]>"),
            ("OkAbsAny", "Abstract<[(Meters, i64), (Any, string)]>"),
            ("BadUnionAbsTag", "Abstract<[StrOrInt, `Tag]>"),
        ],
        "i64",
    );
    let root = ModPath::root();
    impl_cast(
        &mut env,
        &["Port", "Meters", "Astr", "Aarr", "ATuple", "AVar", "Alist", "StrOrInt"],
    );

    let ori = Arc::new(Origin::default());
    let pos = SourcePosition::default();
    let tv = crate::typ::TVar::empty_named(literal!("a"));
    let raw = Type::Abstract {
        id: AbstractId::of(&root, "Wrap"),
        params: crate::TypSlice::from_iter([Type::TVar(tv)]),
    };
    let sealed = crate::typ::SchemeGraph::seal_declared(&raw);
    let sr = match &sealed {
        Type::Abstract { params, .. } => match &params[0] {
            Type::Scheme(sr) => sr.clone(),
            _ => unreachable!(),
        },
        _ => unreachable!(),
    };
    env.register_impl(Arc::new(ImplDef {
        trait_id: CoreTrait::Cast.id(),
        trait_anchor: BindId::new(),
        target: sealed,
        params: Arc::from_iter([sr]),
        scope: root.clone(),
        methods: imhm::Map::new(),
        declared: false,
        load: None,
        pos,
        ori: ori.clone(),
    }))
    .unwrap();

    let mut reg_from = |name: &str| {
        let mut methods = imhm::Map::new();
        methods = methods.insert(CompactString::const_new("from_value"), BindId::new()).0;
        env.register_impl(Arc::new(ImplDef {
            trait_id: CoreTrait::Cast.id(),
            trait_anchor: BindId::new(),
            target: Type::Abstract {
                id: AbstractId::of(&root, name),
                params: crate::TypSlice::from_iter([]),
            },
            params: Arc::from_iter([]),
            scope: root.clone(),
            methods,
            declared: false,
            load: None,
            pos,
            ori: ori.clone(),
        }))
        .unwrap();
    };
    for name in [
        "InnerFromVal",
        "Endpoint",
        "OkPortBool",
        "OkPortBytes",
        "OkPortTuple",
        "OkPortStruct",
        "OkPortArr",
        "OkStrPayloadTag",
        "OkArrTupleDisjoint",
        "OkArrArrDisjoint",
        "OkMapDisjoint",
        "OkErrDisjoint",
        "OkTupleDiffTags",
        "OkTupleNull",
        "OkStructDiffFields",
        "OkListArrNull",
        "OkWrapDisjoint",
        "OkUnionAbsDisjoint",
        "OkMergedTupleSameAbs",
        "OkTupleFlip",
        "OkTupleSameAbsStr",
        "OkTupleSameAbsTwoPos",
        "OkSameTagStr",
        "OkStructStr",
        "OkStructOpt",
        "OkListStr",
        "OkListArrStr",
        "BadAarrArrStr",
        "BadAarrListStr",
        "OkATupleStr",
        "BadAVarStr",
        "BadAlistArrStr",
        "OkInnerFromValStr",
        "BadArrStruct",
        "BadRecNull",
        "BadArrPrim",
        "OkAbsAny",
        "BadUnionAbsTag",
    ] {
        reg_from(name);
    }

    let check = |s: &str| {
        let t = parse_type(s).unwrap().scope_refs(&root);
        t.seed_refs(&env);
        t.pack_refusal(&env)
    };

    for ok in [
        "Endpoint",
        "OkPortBool",
        "OkPortBytes",
        "OkPortTuple",
        "OkPortStruct",
        "OkPortArr",
        "OkStrPayloadTag",
        "OkArrTupleDisjoint",
        "OkArrArrDisjoint",
        "OkMapDisjoint",
        "OkErrDisjoint",
        "OkTupleDiffTags",
        "OkTupleNull",
        "OkStructDiffFields",
        "OkListArrNull",
        "OkWrapDisjoint",
        "OkUnionAbsDisjoint",
        "OkMergedTupleSameAbs",
        "OkTupleFlip",
        "OkTupleSameAbsStr",
        "OkTupleSameAbsTwoPos",
        "OkSameTagStr",
        "OkStructStr",
        "OkStructOpt",
        "OkListStr",
        "OkListArrStr",
        "OkATupleStr",
        "OkInnerFromValStr",
        "OkAbsAny",
    ] {
        assert!(check(ok).is_none(), "PackData should admit {ok}");
        WIRE_EVERY_PATH.with(|p| p.set(true));
        let every = check(ok);
        WIRE_EVERY_PATH.with(|p| p.set(false));
        assert!(every.is_none(), "WIRE_EVERY_PATH should also admit {ok}");
    }
    for bad in [
        "BadAarrArrStr",
        "BadAarrListStr",
        "BadAVarStr",
        "BadAlistArrStr",
        "BadArrStruct",
        "BadRecNull",
        "BadArrPrim",
        "BadUnionAbsTag",
    ] {
        assert!(check(bad).is_some(), "PackData should refuse {bad}");
        WIRE_EVERY_PATH.with(|p| p.set(true));
        let every = check(bad);
        WIRE_EVERY_PATH.with(|p| p.set(false));
        assert!(every.is_some(), "WIRE_EVERY_PATH should also refuse {bad}");
    }
}

#[test]
fn bare_abstract_stored_values_read_back_when_pack_admits() {
    use crate::{
        BindId, CAST_ERR_TAG, SourcePosition,
        abstract_value::{CastHook, ValueHookDispatch, to_marked_data, with_value_hooks},
        env::ImplDef,
        errf,
        expr::{ModPath, Origin},
        rep::{self, decode_marked_data, encode_marked_data},
        typ::CoreTrait,
    };
    use triomphe::Arc;

    let (mut env, _) = typed(
        &[
            ("Port", "Abstract<i64>"),
            ("Meters", "Abstract<f64>"),
            ("Feet", "Abstract<f64>"),
            ("Astr", "Abstract<string>"),
            ("Aarr", "Abstract<Array<i64>>"),
            ("ATuple", "Abstract<(i64, i64)>"),
            ("Alist", "Abstract<List<i64>>"),
            ("Amap", "Abstract<Map<string, i64>>"),
            ("State", "Abstract<[`On, `Off]>"),
            ("AOpt", "Abstract<[i64, null]>"),
            ("Pos", "Abstract<i64>"),
            ("Day", "Abstract<i64>"),
            ("Opt", "Abstract<i64>"),
            ("ADay", "Day"),
            ("ZNull", "null"),
            ("ToOnly", "Abstract<i64>"),
            ("LPort", "List<Port>"),
            ("LMeters", "List<Meters>"),
            ("LStr", "List<string>"),
            ("OptStruct", "{a: Meters, b: [i64, null]}"),
            ("Outer", "Abstract<i64>"),
        ],
        "i64",
    );
    impl_cast(
        &mut env,
        &[
            "Port", "Meters", "Feet", "Astr", "Aarr", "ATuple", "Alist", "Amap", "State",
            "AOpt",
        ],
    );
    let root = ModPath::root();
    let ori = Arc::new(Origin::default());
    let pos = SourcePosition::default();
    let outer_id = AbstractId::of(&root, "Outer");
    let pos_id = AbstractId::of(&root, "Pos");
    let day_id = AbstractId::of(&root, "Day");
    let opt_id = AbstractId::of(&root, "Opt");
    let to_only_id = AbstractId::of(&root, "ToOnly");

    let mut reg_cast = |id: AbstractId, has_to: bool, has_from: bool| {
        let mut methods = imhm::Map::new();
        if has_to {
            methods =
                methods.insert(CompactString::const_new("to_value"), BindId::new()).0;
        }
        if has_from {
            methods =
                methods.insert(CompactString::const_new("from_value"), BindId::new()).0;
        }
        env.register_impl(Arc::new(ImplDef {
            trait_id: CoreTrait::Cast.id(),
            trait_anchor: BindId::new(),
            target: Type::Abstract { id, params: crate::TypSlice::from_iter([]) },
            params: Arc::from_iter([]),
            scope: root.clone(),
            methods,
            declared: false,
            load: None,
            pos,
            ori: ori.clone(),
        }))
        .unwrap();
    };
    reg_cast(outer_id, false, true);
    reg_cast(pos_id, false, true);
    reg_cast(day_id, true, true);
    reg_cast(opt_id, true, true);
    reg_cast(to_only_id, true, false);

    struct OuterState {
        target: std::cell::Cell<Option<(*const Env, *const Type)>>,
        hooks: std::cell::Cell<*const ValueHookDispatch>,
    }
    let outer_state = OuterState {
        target: std::cell::Cell::new(None),
        hooks: std::cell::Cell::new(std::ptr::null()),
    };
    let hooks = ValueHookDispatch {
        state: (&outer_state as *const OuterState).cast::<u8>().cast_mut(),
        eq: |_, _, _| None,
        eq_applies: |_, _| false,
        hash: |_, _| None,
        cmp: |_, _, _| None,
        cmp_applies: |_, _| false,
        fmt: |_, _| None,
        to_value: |_, g| {
            if g.name == "Day" {
                let Value::I64(n) = g.payload else { return Some(CastHook::Ran(None)) };
                let s = format_compact!("day {n}");
                Some(CastHook::Ran(Some(Value::String(ArcStr::from(s.as_str())))))
            } else if g.name == "Opt" {
                let Value::I64(n) = g.payload else { return Some(CastHook::Ran(None)) };
                let out = if n == 0 { Value::Null } else { Value::I64(n) };
                Some(CastHook::Ran(Some(out)))
            } else if g.name == "ToOnly" {
                let Value::I64(n) = g.payload else { return Some(CastHook::Ran(None)) };
                let s = format_compact!("{n}");
                Some(CastHook::Ran(Some(Value::String(ArcStr::from(s.as_str())))))
            } else {
                Some(CastHook::Representation)
            }
        },
        from_value: |state, t, v| {
            if let Type::Abstract { id, .. } = t
                && id.name().as_deref() == Some("Outer")
            {
                let st = unsafe { &*state.cast::<OuterState>() };
                let (env_p, u_p) = st.target.get().expect("Outer target set");
                let (env, u, h) = unsafe { (&*env_p, &*u_p, &*st.hooks.get()) };
                let res = match with_value_hooks(h, || {
                    u.cast_with(
                        env,
                        None,
                        v.clone(),
                        CastInput::Data,
                        true,
                        Unnamed::Dropped,
                    )
                }) {
                    Ok(inner) => crate::abstract_value::wrap(
                        *id,
                        literal!("Outer"),
                        crate::TypSlice::from_iter([]),
                        inner,
                    ),
                    Err(e) => e,
                };
                return Some(CastHook::Ran(Some(res)));
            }
            if let Type::Abstract { id, .. } = t
                && id.name().as_deref() == Some("Day")
            {
                let res = match v {
                    Value::String(s) => {
                        match s.strip_prefix("day ").and_then(|n| n.parse::<i64>().ok()) {
                            Some(n) => crate::abstract_value::wrap(
                                *id,
                                literal!("Day"),
                                crate::TypSlice::from_iter([]),
                                Value::I64(n),
                            ),
                            None => errf!(CAST_ERR_TAG, "not a day"),
                        }
                    }
                    _ => errf!(CAST_ERR_TAG, "not a day"),
                };
                return Some(CastHook::Ran(Some(res)));
            }
            if let Type::Abstract { id, .. } = t
                && id.name().as_deref() == Some("Opt")
            {
                let res = match v {
                    Value::Null => crate::abstract_value::wrap(
                        *id,
                        literal!("Opt"),
                        crate::TypSlice::from_iter([]),
                        Value::I64(0),
                    ),
                    Value::I64(n) => crate::abstract_value::wrap(
                        *id,
                        literal!("Opt"),
                        crate::TypSlice::from_iter([]),
                        Value::I64(*n),
                    ),
                    _ => errf!(CAST_ERR_TAG, "bad"),
                };
                return Some(CastHook::Ran(Some(res)));
            }
            Some(CastHook::Representation)
        },
        read_as_rep: |_, g| {
            g.name != "Outer" && g.name != "Pos" && g.name != "Day" && g.name != "Opt"
        },
    };

    const ABS_LEAVES: &[&str] = &[
        "Port",
        "Meters",
        "Feet",
        "Astr",
        "Aarr",
        "ATuple",
        "Alist",
        "Amap",
        "State",
        "AOpt",
        "Pos",
        "Day",
        "ToOnly",
        "LPort",
        "LMeters",
        "LStr",
        "OptStruct",
    ];
    const ALL_LEAVES: &[&str] = &[
        "i64",
        "u64",
        "f64",
        "f32",
        "decimal",
        "string",
        "bool",
        "null",
        "duration",
        "bytes",
        "`A",
        "`B",
        "Port",
        "Meters",
        "Feet",
        "Astr",
        "Aarr",
        "ATuple",
        "Alist",
        "Amap",
        "State",
        "AOpt",
        "Pos",
        "Day",
        "ToOnly",
        "LPort",
        "LMeters",
        "LStr",
        "OptStruct",
        "Any",
        "array",
        "error",
    ];
    let fill = |g: &mut Gen, shape: &str, must_abs: bool, shared: &str| {
        let mut out = CompactString::default();
        let n = shape.matches('?').count();
        let force_at = if must_abs && n > 0 { Some(g.pick(n)) } else { None };
        let mut idx = 0;
        for c in shape.chars() {
            if c == '?' {
                if force_at == Some(idx) {
                    out.push_str(g.one(ABS_LEAVES));
                } else if g.pick(3) == 0 {
                    out.push_str(shared);
                } else {
                    out.push_str(g.one(ALL_LEAVES));
                }
                idx += 1;
            } else {
                out.push(c);
            }
        }
        out
    };

    outer_state.hooks.set(&hooks as *const ValueHookDispatch);
    let round_trip_one = |env: &Env, u: &Type, inner_val: &Value| {
        let wrapped = crate::abstract_value::wrap(
            outer_id,
            literal!("Outer"),
            crate::TypSlice::from_iter([]),
            inner_val.clone(),
        );
        let marked = to_marked_data(&wrapped).unwrap();
        let mut buf = Vec::new();
        encode_marked_data(&marked, &mut buf).unwrap();
        let decoded = decode_marked_data(&mut &*buf).unwrap();
        let outer_ty =
            Type::Abstract { id: outer_id, params: crate::TypSlice::from_iter([]) };
        outer_state.target.set(Some((env as *const Env, u as *const Type)));
        let back_outer = outer_ty
            .cast_with(
                env,
                None,
                decoded.clone(),
                CastInput::Marked,
                true,
                Unnamed::Dropped,
            )
            .unwrap_or_else(|e| panic!("Outer({u}) cast failed on {decoded:?}: {e:#}"));
        outer_state.target.set(None);
        let back = crate::abstract_value::get(&back_outer)
            .expect("Outer wrapper")
            .payload
            .clone();
        assert!(
            identical(inner_val, &back),
            "bare-abstract {u}: wrote {inner_val:?}, decoded {decoded:?}, read {back:?}"
        );
    };

    let check_round_trip = |g: &mut Gen, env: &Env, u: &Type, tries: usize| {
        for _ in 0..tries {
            let inner_val = g.value(env, u);
            round_trip_one(env, u, &inner_val);
        }
    };

    let mut g = Gen(0x517cc1b727220a95);
    let (mut admitted, mut refused) = (0usize, 0usize);
    with_value_hooks(&hooks, || {
        // Admitted bare-abstract unions that must round-trip cleanly.
        for union_str in [
            "[Day, null]",
            "[ToOnly, null]",
            "{joined: [Day, null], name: string}",
            "[(Day, Port), (null, Port)]",
            "[(ADay, Port), (ZNull, Port)]",
            "[(Day, i64), (Day, string)]",
            "[Array<(string, Opt)>, Map<string, Opt>]",
            "[(Opt, Array<(string, i64)>), (Opt, Map<string, i64>)]",
            "[(Opt, `Tag), (Opt, string)]",
            "[Map<string, Day>, Array<(string, Day)>]",
            "[Map<string, ToOnly>, Array<(string, ToOnly)>]",
            "[Map<string, State>, Array<(string, State)>]",
            "[(Meters, i64), (f64, string)]",
            "[(Meters, i64), (string, f64)]",
            "[(Meters, i64), (Meters, string)]",
            "[(i64, Port), (u64, Port)]",
            "[(f64, Port), (f32, Port)]",
            "[(f64, Port), (decimal, Port)]",
            "[`M(Meters), `M(string)]",
            "[{a: Meters}, {a: string}]",
            "[{a: Meters}, {a: f64, b: [i64, null]}]",
            "[List<Meters>, List<string>]",
            "[List<Meters>, Array<string>]",
            "[LPort, Array<string>]",
            "[Array<LPort>, Array<Array<string>>]",
            "[Error<LPort>, Error<Array<string>>]",
            "[Map<string, LPort>, Map<string, Array<string>>]",
            "[ATuple, (string, string)]",
            "[Pos, string]",
            "[(Meters, i64), (Any, string)]",
        ] {
            let u = parse_type(union_str).unwrap().scope_refs(&root).normalize();
            u.seed_refs(&env);
            let mut env = env.clone();
            let mut rep = (**env.abstract_reps.get(&outer_id).unwrap()).clone();
            rep.rep = u.clone();
            env.abstract_reps.insert(outer_id, Arc::new(rep));
            let outer_ty =
                Type::Abstract { id: outer_id, params: crate::TypSlice::from_iter([]) };
            assert!(outer_ty.pack_refusal(&env).is_none(), "should admit {union_str}");
            check_round_trip(&mut g, &env, &u, 20);
        }

        // Empty unmarked array values beside a `Type::Ref` alias to `List<...>`
        // must stay arrays instead of converting to empty lists, and custom
        // `to_value` emitting `null` must stay in its enclosing composite class.
        let opt0 = crate::abstract_value::wrap(
            opt_id,
            literal!("Opt"),
            crate::TypSlice::from_iter([]),
            Value::I64(0),
        );
        for (union_str, inner_val) in [
            ("[LPort, Array<string>]", Value::Array(netidx_value::ValArray::from([]))),
            (
                "[Array<LPort>, Array<Array<string>>]",
                Value::Array(netidx_value::ValArray::from([Value::Array(
                    netidx_value::ValArray::from([]),
                )])),
            ),
            (
                "[Error<LPort>, Error<Array<string>>]",
                Value::Error(
                    Arc::new(Value::Array(netidx_value::ValArray::from([]))).into(),
                ),
            ),
            (
                "[Map<string, LPort>, Map<string, Array<string>>]",
                Value::Map(netidx_value::Map::from_iter([(
                    Value::String(literal!("a")),
                    Value::Array(netidx_value::ValArray::from([])),
                )])),
            ),
            (
                "[Array<(string, Opt)>, Map<string, Opt>]",
                Value::Map(netidx_value::Map::from_iter([(
                    Value::String(literal!("a")),
                    opt0.clone(),
                )])),
            ),
            (
                "[(Opt, Array<(string, i64)>), (Opt, Map<string, i64>)]",
                rep::tuple([
                    opt0.clone(),
                    Value::Map(netidx_value::Map::from_iter([(
                        Value::String(literal!("a")),
                        Value::I64(1),
                    )])),
                ]),
            ),
            (
                "[(Opt, `Tag), (Opt, string)]",
                rep::tuple([opt0, rep::make_variant(literal!("Tag"), [])]),
            ),
        ] {
            let u = parse_type(union_str).unwrap().scope_refs(&root).normalize();
            u.seed_refs(&env);
            let mut env = env.clone();
            let mut rep = (**env.abstract_reps.get(&outer_id).unwrap()).clone();
            rep.rep = u.clone();
            env.abstract_reps.insert(outer_id, Arc::new(rep));
            let outer_ty =
                Type::Abstract { id: outer_id, params: crate::TypSlice::from_iter([]) };
            assert!(outer_ty.pack_refusal(&env).is_none(), "should admit {union_str}");
            round_trip_one(&env, &u, &inner_val);
        }

        // Colliding bare-abstract unions that must be refused.
        for union_str in [
            "[List<Port>, Array<Port>]",
            "[Array<Port>, (Port, Port)]",
            "[Array<f64>, (f64, f64)]",
            "[Array<f64>, (f64, f64), `Named(Port)]",
            "[AOpt, null]",
            "[Array<string>, `A(string)]",
            "[Array<Array<[string, Port]>>, {a: Port}]",
            "[error, Error<List<Aarr>>]",
            "[(Any, [i64, string]), (List<Port>, [i64, bool])]",
            "[array, List<Port>]",
            "[(array, [i64, string]), (Array<List<Port>>, [i64, bool])]",
        ] {
            let u = parse_type(union_str).unwrap().scope_refs(&root).normalize();
            u.seed_refs(&env);
            let mut env = env.clone();
            let mut rep = (**env.abstract_reps.get(&outer_id).unwrap()).clone();
            rep.rep = u.clone();
            env.abstract_reps.insert(outer_id, Arc::new(rep));
            let outer_ty =
                Type::Abstract { id: outer_id, params: crate::TypSlice::from_iter([]) };
            assert!(outer_ty.pack_refusal(&env).is_some(), "should refuse {union_str}");
        }

        // Randomized 2- and 3-member bare-abstract unions (including list/array/tuple/
        // struct/variant/map/non-abstract mixes).
        for _ in 0..4000 {
            let shared = g.one(ALL_LEAVES);
            let arity = if g.pick(3) == 0 { 3 } else { 2 };
            let s1 = g.shape(2);
            let mut parts: SmallVec<[CompactString; 3]> = SmallVec::new();
            for i in 0..arity {
                let s = if i == 0 || g.pick(2) == 0 { s1.clone() } else { g.shape(2) };
                let must_abs = i == 0 && g.pick(3) != 0;
                parts.push(fill(&mut g, &s, must_abs, shared));
            }
            let union_str = format_compact!("[{}]", parts.join(", "));
            let u = parse_type(&union_str).unwrap().scope_refs(&root).normalize();
            u.seed_refs(&env);
            let mut env = env.clone();
            let mut rep = (**env.abstract_reps.get(&outer_id).unwrap()).clone();
            rep.rep = u.clone();
            env.abstract_reps.insert(outer_id, Arc::new(rep));
            let outer_ty =
                Type::Abstract { id: outer_id, params: crate::TypSlice::from_iter([]) };
            match outer_ty.pack_refusal(&env) {
                Some(_) => refused += 1,
                None => {
                    admitted += 1;
                    check_round_trip(&mut g, &env, &u, 8);
                }
            }
        }
    });
    assert!(admitted > 800 && refused > 400, "{admitted} admitted, {refused} refused");
}
