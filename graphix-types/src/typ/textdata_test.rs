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
