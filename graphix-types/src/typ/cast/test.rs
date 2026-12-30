use crate::{
    TypArc, TypSlice,
    env::Env,
    expr::{ModPath, parser::parse_type},
    typ::{AbstractId, CastInput, FnType, Mutability, TVar, Type, Unnamed},
};
use ahash::AHashMap;
use arcstr::{ArcStr, literal};
use netidx_value::{Map, Typ, ValArray, Value};
use std::{borrow::Cow, time::Duration};
use triomphe::Arc;

/// An env holding the typedefs `defs` at the root, and `t` there.
pub(crate) fn typed(defs: &[(&str, &str)], t: &str) -> (Env, Type) {
    Env::typed_at_root(defs, t).unwrap()
}

/// The type `t` written at the root of `env`.
pub(crate) fn parsed(env: &Env, t: &str) -> Type {
    let t = parse_type(t).unwrap().scope_refs(&ModPath::root());
    t.seed_refs(env);
    t
}

/// `links` applications over a `leaf`, each of `P` to the two below
/// it but the top, of `top`: every link one node, shared by the two
/// above it.
fn application_dag(env: &Env, links: usize, top: &str, leaf: &str) -> Type {
    let mut below = vec![parsed(env, leaf), parsed(env, "[Array<i64>, null]")];
    for i in 0..links {
        let name = if i + 1 == links { top } else { "P" };
        let [q, p] = below.last_chunk().unwrap().clone();
        let params = AHashMap::from_iter([(literal!("p"), p), (literal!("q"), q)]);
        below.push(parsed(env, &format!("{name}<'p, 'q>")).replace_tvars(&params));
    }
    below.pop().unwrap()
}

// A search for a part (`Type::holds`) walks each shared application
// of a DAG once: where it finds nothing and where every link holds
// what it looks for, and inside a definition being decided, which the
// top link of `Q` is when the links below it are met again. As a
// tree, the links below one are Fibonacci many.
#[test]
fn a_search_walks_a_dag_of_applications_once() {
    const LINKS: usize = 40;
    let defs = [
        ("P<'x, 'y>", "[Array<'x>, Array<'y>, null]"),
        ("Q<'x, 'y>", "[List<'x>, List<'y>, null]"),
    ];
    let (env, _) = typed(&defs, "i64");
    for (top, leaf, held) in
        [("P", "i64", false), ("Q", "i64", false), ("Q", "Any", true)]
    {
        let dag = application_dag(&env, LINKS, top, leaf);
        super::HOLDS_STEPS.with(|s| s.set(0));
        assert_eq!(dag.holds_abstract(&env), held, "{top} over {leaf}");
        let steps = super::HOLDS_STEPS.with(|s| s.get());
        assert!(steps <= 32 * LINKS, "{top} over {leaf}: {steps} steps");
    }
}

// What may hold a function is found through an abstract type's payload and
// parameters, and each alias of a chain that names the one below twice is
// walked once.
#[test]
fn a_type_may_hold_a_function_it_names_or_carries() {
    let mut defs: Vec<(String, String)> = [
        ("F", "fn(x: i64) -> i64"),
        ("H", "Abstract<{f: F}>"),
        ("Bx<'a>", "Abstract<['a, null]>"),
        ("Tree", "Abstract<[Array<Tree>, i64]>"),
        ("Fs", "Abstract<[Array<Fs>, F]>"),
        ("RecBx", "[`Some(Bx<RecBx>), `None]"),
        ("RecBxFn", "[`Some(Bx<RecBxFn>), `Fn(F)]"),
        ("MutA", "Abstract<(MutB, F)>"),
        ("MutB", "Abstract<MutA>"),
        ("MutCleanA", "Abstract<MutCleanB>"),
        ("MutCleanB", "Abstract<MutCleanA>"),
        ("RecAbs<'a>", "Abstract<[`Val('a), `Next(RecAbs<'a>)]>"),
        ("A0<'x>", "{x: 'x}"),
    ]
    .map(|(n, d)| (n.to_string(), d.to_string()))
    .into();
    defs.extend((1..=20).map(|i| {
        (format!("A{i}<'x>"), format!("{{l: A{0}<'x>, r: [A{0}<'x>, null]}}", i - 1))
    }));
    let defs: Vec<_> = defs.iter().map(|(n, d)| (n.as_str(), d.as_str())).collect();
    let (env, _) = typed(&defs, "i64");
    for (t, held) in [
        ("Array<{id: i64, name: string}>", false),
        ("Array<{id: i64, act: F}>", true),
        ("Any", true),
        ("&i64", false),
        ("&F", true),
        ("H", true),
        ("(Bx<i64>, Bx<string>)", false),
        ("(Bx<i64>, Bx<F>)", true),
        ("Tree", false),
        ("Fs", true),
        ("RecBx", false),
        ("RecBxFn", true),
        ("MutA", true),
        ("MutB", true),
        ("MutCleanA", false),
        ("MutCleanB", false),
        ("RecAbs<i64>", false),
        ("RecAbs<F>", true),
        ("A20<i64>", false),
        ("A20<F>", true),
    ] {
        super::HOLDS_STEPS.with(|s| s.set(0));
        assert_eq!(parsed(&env, t).may_hold_fn(&env), held, "{t}");
        let steps = super::HOLDS_STEPS.with(|s| s.get());
        assert!(steps <= 400, "{t}: {steps} steps");
    }
}

// A search that finds nothing under an application while a definition
// it names is being decided says nothing of the application: `B`'s
// `C<i64>` is first met inside `A`, before `A`'s own `_`, and `W`
// holds what its second parameter does alone.
#[test]
fn a_search_keeps_no_verdict_that_rests_on_a_definition_being_decided() {
    let defs = [
        ("A", "[`Go(B), `Yes(_)]"),
        ("B", "(C<i64>, i64)"),
        ("C<'p>", "[Array<A>, 'p]"),
        ("W<'x, 'y>", "(fn(a: 'x) -> i64, 'y)"),
    ];
    let (env, both) = typed(&defs, "W<A, B>");
    assert!(both.holds_bottom(&env));
    assert!(!parsed(&env, "W<B, i64>").holds_bottom(&env));
}

// A select's shallow test over `type T0 = [null, (T1, T1)]`, .. walks
// each typedef once, not once per path.
#[test]
fn shallow_discriminant_walks_a_typedef_dag_once() {
    let depth = 26;
    let names: Vec<String> = (0..=depth).map(|i| format!("T{i}")).collect();
    let bodies: Vec<String> = (0..=depth)
        .map(|i| match i {
            i if i == depth => "i64".into(),
            i => format!("[null, (T{}, T{})]", i + 1, i + 1),
        })
        .collect();
    let defs: Vec<(&str, &str)> =
        names.iter().zip(bodies.iter()).map(|(n, b)| (&**n, &**b)).collect();
    let (env, scrutinee) = typed(&defs, "T0");
    let pred = parse_type("(T1, T1)").unwrap().scope_refs(&ModPath::root());
    pred.seed_refs(&env);
    super::SHAPE_STEPS.with(|s| s.set(0));
    pred.shallow_discriminant(&env, &scrutinee);
    let steps = super::SHAPE_STEPS.with(|s| s.get());
    assert!(steps <= 16 * depth, "{steps} steps over depth {depth}");
}

/// `type O<'a> = ['a, null]` and, to `n`, `type Oi = Array<O<Array<..
/// Oi+1>>>`, each `O` applied to a larger argument than the last: a
/// finite chain, the root `O0`.
pub(crate) fn opt_chain(o: &str, n: usize) -> Vec<(String, String)> {
    let mut defs = vec![(format!("{o}<'a>"), "['a, null]".to_string())];
    for i in 0..n {
        let next = match i + 1 == n {
            true => "i64".to_string(),
            false => format!("{o}{}", i + 1),
        };
        let arg = (0..=i).fold(next, |t, _| format!("Array<{t}>"));
        defs.push((format!("{o}{i}"), format!("Array<{o}<{arg}>>")));
    }
    defs
}

pub(crate) fn typed_chain(o: &str, n: usize) -> (Env, Type) {
    let defs = opt_chain(o, n);
    let defs: Vec<(&str, &str)> = defs.iter().map(|(n, b)| (&**n, &**b)).collect();
    typed(&defs, &format!("{o}0"))
}

// A non-recursive typedef applied to ever larger arguments down a
// finite chain of typedefs is compared and keyed as its expansion.
#[test]
fn a_finite_chain_of_larger_arguments_is_discernible() {
    let (env, t) = typed_chain("O", 8);
    assert!(t.indiscernible(&env, super::Open::Benign, true).is_none());
    assert!(t.map_key_failure(&env, super::Open::Benign).is_none());
    let u = parsed(&env, "[O0, string]");
    assert!(u.indiscernible(&env, super::Open::Benign, true).is_none());
}

// A value read through one definition applied twice, the second time
// to a larger argument, is read by the inner application.
#[test]
fn a_definition_applied_twice_over_one_value_reads_it() {
    let v = crate::rep::structure([(arcstr::literal!("x"), Value::I64(1))]);
    for o in ["['a, null]", "'a"] {
        let defs = [("O<'a>", o), ("B", "O<{x: i64}>"), ("A", "O<B>")];
        let (env, a) = typed(&defs, "A");
        assert_eq!(a.try_cast_value(&env, v.clone()), Ok(v.clone()), "{o}");
        assert!(a.is_a(&env, &v), "{o}");
        let b = parsed(&env, "B");
        let printed =
            |t: &Type| format!("{}", crate::typ::tval::TVal { env: &env, typ: t, v: &v });
        assert_eq!(printed(&a), printed(&b), "{o}");
    }
}

// A definition nested in its own argument is walked at each
// application: a union of one shape inside the inner is found.
#[test]
fn a_nested_application_is_searched_for_shapes() {
    let defs = [("O<'a>", "['a, null]"), ("X", "[(i64, i64), (string, string)]")];
    let (env, t) = typed(&defs, "Array<O<O<X>>>");
    assert!(super::shape::shapes_collide(
        &t,
        &env,
        &mut super::shape::ShapeSeen::default()
    ));
}

/// A select's shallow test over a union holding a DAG of tuples walks
/// each shared node once, not once per path.
#[test]
fn shallow_discriminant_walks_a_shared_dag_once() {
    let n = 20;
    let mut t = parse_type("i64").unwrap();
    for _ in 0..n {
        t = Type::Tuple(TypSlice::from_iter([t.clone(), t]));
    }
    let scrutinee =
        Type::Set(TypSlice::from_iter([parse_type("null").unwrap(), t.clone()]));
    super::SHAPE_STEPS.with(|s| s.set(0));
    assert!(t.shallow_discriminant(&Env::default(), &scrutinee).is_some());
    let steps = super::SHAPE_STEPS.with(|s| s.get());
    assert!(steps <= 4 * n, "{steps} steps over a DAG of depth {n}");
}

/// Where the member a predicate meets holds `Any`, the shallow test
/// keeps the predicate's part that does not hold the member's: the
/// arm's own types there, which only this test checks. A part behind
/// a function type or a reference is no test's to read.
#[test]
fn shallow_discriminant_keeps_a_part_narrower_than_any() {
    let (env, _) = typed(&[("V", "Any"), ("P", "(V, i64)")], "V");
    let shallow = |pred: &str, scrutinee: &str| {
        let d = parsed(&env, pred).shallow_discriminant(&env, &parsed(&env, scrutinee));
        d.map(|t| t.to_string())
    };
    let some = |t: &str| Some(t.to_string());
    assert_eq!(shallow("((i64, i64), i64)", "(Any, i64)"), some("((i64, i64), Any)"));
    assert_eq!(shallow("(Any, i64)", "(Any, i64)"), some("(Any, Any)"));
    assert_eq!(shallow("(Array<i64>, i64)", "[P, null]"), some("(Array<i64>, Any)"));
    assert_eq!(
        shallow("(Array<i64>, Array<i64>)", "(Array<i64>, Array<Any>)"),
        some("(Any, Array<i64>)")
    );
    assert_eq!(
        shallow("`S({a: `K(i64)}, i64)", "[`S({a: Any}, i64), `N]"),
        some("`S({ a: `K(i64) }, Any)")
    );
    assert_eq!(shallow("Array<(i64, i64)>", "Array<Any>"), some("Array<(i64, i64)>"));
    assert_eq!(
        shallow("Map<string, (i64, i64)>", "Map<string, V>"),
        some("Map<Any, (i64, i64)>")
    );
    assert_eq!(
        shallow("(fn() -> Any, &Any, i64)", "(fn() -> Any, &Any, i64)"),
        some("(Any, Any, Any)")
    );
    assert_eq!(shallow("((i64, i64), i64)", "((i64, i64), i64)"), some("(Any, Any)"));
}

/// A part kept under a member holding `Any` is shallowed in turn, so
/// the test of a nested pattern over a recursive type reads the
/// pattern's depth, never the value's. A named part is not expanded:
/// a written predicate recursive beside its member ends.
#[test]
fn shallow_discriminant_shallows_a_kept_part_in_turn() {
    let defs = [
        ("L", "[`Cons(Any, L), `Nil]"),
        ("N", "[`Cons(i64, N), `Nil]"),
        ("T", "[`Node(Any, T, T), `Leaf]"),
    ];
    let (env, _) = typed(&defs, "L");
    let shallow = |pred: &str, scrutinee: &str| {
        let d = parsed(&env, pred).shallow_discriminant(&env, &parsed(&env, scrutinee));
        d.map(|t| t.to_string())
    };
    let some = |t: &str| Some(t.to_string());
    assert_eq!(
        shallow("`Cons(Any, `Cons(Any, L))", "L"),
        some("`Cons(Any, `Cons(Any, Any))")
    );
    assert_eq!(
        shallow("`Cons(Any, `Cons((i64, i64), `Cons(Any, L)))", "L"),
        some("`Cons(Any, `Cons((i64, i64), `Cons(Any, Any)))")
    );
    assert_eq!(
        shallow("`Node(Any, `Node((i64, i64), T, T), `Leaf)", "T"),
        some("`Node(Any, `Node((i64, i64), Any, Any), `Leaf)")
    );
    assert_eq!(
        shallow("(((i64, i64), i64), i64)", "((Any, i64), i64)"),
        some("(((i64, i64), Any), Any)")
    );
    assert_eq!(
        shallow("([(i64, i64), null], i64)", "([(Any, i64), null], i64)"),
        some("([null, (i64, i64)], Any)")
    );
    assert_eq!(shallow("N", "L"), some("[`Cons(i64, N), `Nil]"));
}

/// A runtime-form walk keys the pair it is at by its sides' nodes: a
/// named type against a DAG of tuples 64 deep, 2^64 leaves read as a
/// tree, ends.
#[test]
fn a_form_walk_keys_a_shared_side_by_its_nodes() {
    let (env, r) = typed(&[("R", "[(R, R), `Z]")], "R");
    let mut t = parsed(&env, "`Y");
    for _ in 0..64 {
        t = Type::Tuple(TypSlice::from_iter([t.clone(), t]));
    }
    assert!(r.rep_collision(&env, &t).is_none());
    assert!(t.rep_collision(&env, &r).is_none());
}

/// A cell with two bounds that are types collides where each bound
/// does, and a bound that collides clears no pair of names for the
/// parts of the walk after it.
#[test]
fn a_bound_that_collides_clears_no_pair_for_the_next_part() {
    let defs = [("X", "{r: &i64}"), ("Y", "{r: &string}")];
    let (env, _) = typed(&defs, "null");
    let cell = TVar::empty_named(literal!("c"));
    cell.add_cell_constraint(parsed(&env, "X"));
    cell.add_cell_constraint(parsed(&env, "{q: i64}"));
    let cell = Type::TVar(cell);
    let (x, y) = (parsed(&env, "X"), parsed(&env, "Y"));
    let tuple =
        |a: &Type, b: &Type| Type::Tuple(TypSlice::from_iter([a.clone(), b.clone()]));
    assert!(cell.rep_collision_open(&env, &y).is_none());
    assert!(x.rep_collision_open(&env, &y).is_some());
    assert!(y.rep_collision_open(&env, &x).is_some());
    assert!(tuple(&cell, &y).rep_collision_open(&env, &tuple(&y, &x)).is_some());
}

/// A dispatch's members collide at a part only where every other part
/// of one passes a value of the other, as a select arm's test does.
#[test]
fn a_dispatch_member_is_told_by_another_part() {
    let (env, _) = typed(&[], "null");
    let judged = |a: &str, b: &str| {
        let (a, b) = (parsed(&env, a), parsed(&env, b));
        a.rep_collision_open(&env, &b).is_some()
    };
    assert!(!judged("(&i64, i64)", "(&string, string)"));
    assert!(!judged("`K(&i64, i64)", "`K(&string, null)"));
    assert!(judged("(&i64, Array<i64>)", "(&string, Array<string>)"));
    assert!(judged("(&i64, i64)", "(&string, 'a)"));
}

/// `type L1 = [`A, `B]; type M1 = [`A, `C]` and, to `n`, `type Li =
/// [Li-1, Mi-1]; type Mi = [Mi-1, Li-1]`: each name holds the next two.
pub(crate) fn union_dag(n: usize) -> Vec<(String, String)> {
    let mut defs =
        vec![("L1".into(), "[`A, `B]".into()), ("M1".into(), "[`A, `C]".into())];
    for i in 2..=n {
        defs.push((format!("L{i}"), format!("[L{}, M{}]", i - 1, i - 1)));
        defs.push((format!("M{i}"), format!("[M{}, L{}]", i - 1, i - 1)));
    }
    defs
}

// A union's members past the unions its names hold expand each name
// once, however many paths reach it.
#[test]
fn union_members_expand_each_name_once() {
    let defs = union_dag(20);
    let defs: Vec<(&str, &str)> = defs.iter().map(|(n, b)| (&**n, &**b)).collect();
    let (env, t) = typed(&defs, "L20");
    let head = super::rep_head(&env, &t).map(|h| h.into_owned());
    let Some(Type::Set(ms)) = &head else { panic!("L20 is a union") };
    let mut out = smallvec::SmallVec::new();
    let mut named = poolshark::local::LPooled::take();
    for m in ms.iter() {
        super::members_by_class(&env, Cow::Borrowed(m), &mut out, &mut named, 0)
    }
    let leaves: Vec<String> = out.iter().map(|m| m.to_string()).collect();
    assert_eq!(leaves, ["`A", "`B", "`A", "`C"]);
    let v = Value::String(arcstr::literal!("C"));
    let flat = parse_type("[`A, `B, `C]").unwrap();
    assert_eq!(t.cast_value(&env, v.clone()), flat.cast_value(&env, v));
}

// So do the member lists a select reads (`union_members`, the
// shallow test's `flatten_union_members`): L1 and M1 once each, not
// 2^15 times.
#[test]
fn select_members_expand_each_application_once() {
    let defs = union_dag(16);
    let defs: Vec<(&str, &str)> = defs.iter().map(|(n, b)| (&**n, &**b)).collect();
    let (env, t) = typed(&defs, "L16");
    let mut members = smallvec::SmallVec::new();
    t.union_members(&env, &mut members).unwrap();
    let leaves: Vec<String> = members.iter().map(|m| m.to_string()).collect();
    assert_eq!(leaves, ["`A", "`B", "`A", "`C"]);
    let mut flat = poolshark::local::LPooled::take();
    super::shape::flatten_union_members(&t, &env, &mut flat).unwrap();
    assert_eq!(&*flat, &members[..]);
}

// An is_a walk over a DAG of named unions decides each reference once
// at a value, and may_be_error expands each name once: a value no
// member holds costs each of the 39 names at most once per reference
// to it (two), and a type no member of which is an error each name
// once, not each of the 2^19 paths.
#[test]
fn walks_over_a_union_dag_take_each_name_once() {
    let defs = union_dag(20);
    let defs: Vec<(&str, &str)> = defs.iter().map(|(n, b)| (&**n, &**b)).collect();
    let (env, t) = typed(&defs, "L20");
    let d = crate::rep::make_variant(arcstr::literal!("D"), [Value::I64(1)]);
    let c = crate::rep::make_variant(arcstr::literal!("C"), []);
    let names = |v: &Value| {
        super::IS_A_STEPS.with(|n| n.set(0));
        let r = t.is_a(&env, v);
        (r, super::IS_A_STEPS.with(|n| n.get()))
    };
    let (holds, n) = names(&d);
    assert!(!holds && n <= 2 * 39, "{n} names");
    assert!(names(&c).0);
    crate::typ::tvar::MAY_BE_ERROR_NAMES.with(|n| n.set(0));
    assert!(!t.may_be_error(&env, false, crate::typ::tvar::RigidCheck::None).unwrap());
    assert_eq!(crate::typ::tvar::MAY_BE_ERROR_NAMES.with(|n| n.get()), 39);
}

// A text cast into a union parses the text as a literal once, and only
// where a member may read the scalar it parses as.
#[test]
fn a_union_parses_its_text_once_and_only_for_a_scalar_member() {
    let parses = |t: &str, v: Value| {
        let (env, t) = typed(&[], t);
        super::LITERALS.with(|n| n.set(0));
        let r = t.cast_value(&env, v);
        (r, super::LITERALS.with(|n| n.get()))
    };
    let s = |s: &str| Value::String(s.into());
    let strs = |ss: &[&str]| Value::Array(ss.iter().map(|x| s(x)).collect());
    let a = crate::rep::make_variant(arcstr::literal!("A"), []);
    assert_eq!(parses("[`A, null]", s("A")), (a.clone(), 0));
    assert_eq!(parses("[`A, `B(i64)]", s("A")), (a.clone(), 0));
    assert_eq!(parses("[string, `Z]", s("w1")), (s("w1"), 0));
    assert_eq!(parses("Array<[`A, null]>", strs(&["A", "A", "A"])).1, 0);
    assert_eq!(parses("[i64, `A]", s("3")), (Value::I64(3), 1));
    assert_eq!(parses("[i64, `A]", s("A")), (a, 1));
    assert_eq!(parses("[f32, bool, `A]", s("true")), (Value::Bool(true), 1));
    let d = "3.0".parse::<rust_decimal::Decimal>().unwrap();
    let d = Value::Decimal(triomphe::Arc::new(d));
    assert_eq!(parses("[duration, decimal]", s("3.0")), (d, 1));
    assert_eq!(parses("Array<[i64, `A]>", strs(&["3", "A", "4"])).1, 3);
}

// A failing union read costs what the data's size does: each union
// reads each value once, however many members try it.
#[test]
fn failing_union_read_is_linear() {
    let (env, j) = typed(&[("J", "[i64, (J, i64), Array<J>]")], "J");
    let mut v = Value::Array([Value::from("x"), Value::I64(1)].into_iter().collect());
    for _ in 0..22 {
        v = Value::Array([v, Value::I64(1)].into_iter().collect());
    }
    super::CAST_MEMBERS.with(|n| n.set(0));
    let r = j.cast_value(&env, v);
    let calls = super::CAST_MEMBERS.with(|n| n.get());
    assert!(format!("{r}").contains("no member admits it"), "{r}");
    assert!(calls <= 128, "{calls} cast_member calls for depth 22");
}

/// Struct data as a text format hands it over: `[name, value]` pairs.
fn object(fields: &[(&str, Value)]) -> Value {
    let pairs = fields.iter().map(|(n, v)| {
        Value::Array([Value::String((*n).into()), v.clone()].into_iter().collect())
    });
    Value::Array(pairs.collect())
}

/// What `t` reads of `v`, or the text of its refusal.
fn read(env: &Env, t: &Type, v: Value, unnamed: Unnamed) -> Result<Value, String> {
    t.cast_with(env, None, v, CastInput::Data, true, unnamed).map_err(|e| match &e {
        Value::Error(inner) => match crate::rep::variant(inner) {
            Some((_, [Value::String(why)])) => why.to_string(),
            _ => format!("{e}"),
        },
        _ => format!("{e}"),
    })
}

// A struct reads the fields it names. A field of the data it does not
// name is dropped where the cast is told to drop it and refused by its
// name otherwise, as a field the data omits is.
#[test]
fn a_struct_reads_the_fields_it_names() {
    let (env, t) = typed(&[], "{name: string, qty: i64}");
    let named = [("name", Value::from("a")), ("qty", Value::I64(1))];
    let more = [named[0].clone(), ("note", Value::from("hi")), named[1].clone()];
    let whole = read(&env, &t, object(&named), Unnamed::Refused).unwrap();
    assert_eq!(read(&env, &t, object(&more), Unnamed::Dropped), Ok(whole));
    let refused = read(&env, &t, object(&more), Unnamed::Refused).unwrap_err();
    assert!(refused.ends_with("the type names no field note"), "{refused}");
    for unnamed in [Unnamed::Dropped, Unnamed::Refused] {
        let missing = read(&env, &t, object(&named[..1]), unnamed).unwrap_err();
        assert!(missing.ends_with("the field qty is missing"), "{missing}");
    }
}

// A datetime and a duration are read from the text a cast writes and
// from the one interpolation prints; a text that is neither is refused,
// and a string member of a union keeps the text.
#[test]
fn a_time_is_read_from_both_its_text_forms() {
    let cast = |t: &str, s: &str| {
        let (env, t) = typed(&[], t);
        t.cast_value(&env, Value::String(arcstr::ArcStr::from(s)))
    };
    let at = cast("datetime", "2020-01-01T00:00:00+00:00");
    assert!(matches!(at, Value::DateTime(_)), "{at}");
    assert_eq!(cast("datetime", "2020-01-01 00:00:00 UTC"), at);
    assert_eq!(cast("[datetime, null]", "2020-01-01 00:00:00 UTC"), at);
    let long = cast("duration", "90.0");
    assert!(matches!(long, Value::Duration(_)), "{long}");
    assert_eq!(cast("duration", "90.s"), long);
    assert_eq!(cast("[i64, duration]", "90.s"), long);
    assert_eq!(cast("[string, duration]", "90.s"), Value::String(literal!("90.s")));
    for (t, s) in
        [("datetime", "2020-01-01 UTC"), ("duration", "90.x"), ("duration", "s")]
    {
        assert!(matches!(cast(t, s), Value::Error(_)), "{t} read {s}");
    }
}

// A member of a union that names every field of the data reads it
// before one that would drop a field.
#[test]
fn a_union_reads_a_struct_whole_before_it_drops_a_field() {
    let (env, t) = typed(&[], "[{a: i64}, {a: i64, b: string}]");
    let (_, both) = typed(&[], "{a: i64, b: string}");
    let doc = object(&[("a", Value::I64(1)), ("b", Value::from("x"))]);
    let whole = read(&env, &both, doc.clone(), Unnamed::Refused).unwrap();
    assert_eq!(read(&env, &t, doc, Unnamed::Dropped), Ok(whole));
}

// A stored record no member is the type of was written by an older or a newer
// declaration of one, whose fields it holds as they were written: a field it
// lacks is null, and one it does not name is dropped. A member that converts
// comes after that one, but before it where it drops fewer fields.
#[test]
fn a_stored_record_reads_as_the_member_whose_declaration_changed() {
    use crate::{list, rep};
    let stored = |t: &str, fields: &[(&str, Value)], unnamed| {
        let (env, t) = typed(&[("A", "{id: i64}")], t);
        let fields = fields.iter().map(|(n, v)| (ArcStr::from(*n), v.clone()));
        let v = rep::structure(fields);
        match t.cast_with(&env, None, v, CastInput::Marked, true, unnamed) {
            Ok(v) => format!("{}", crate::typ::TVal { env: &env, typ: &t, v: &v }),
            Err(_) => "refused".into(),
        }
    };
    let int = "{id: i64, v: i64}";
    let float = "{id: i64, v: f64}";
    let string = "{id: i64, v: string}";
    let nullable = "{id: i64, v: string, z: [i64, null]}";
    let id = ("id", Value::I64(1));
    let text = [id.clone(), ("v", Value::from("05"))];
    let more = [id.clone(), text[1].clone(), ("x", Value::Bool(true))];
    let num = [id.clone(), ("v", Value::I64(2))];
    let inner = [("r", rep::structure([(literal!("id"), Value::I64(1))]))];
    for (members, fields, dropped, refused) in [
        // a field more, a field fewer, and both
        ([int, string], &more[..], r#"{id: 1, v: "05"}"#, "refused"),
        ([int, nullable], &text, r#"{id: 1, v: "05", z: null}"#, ""),
        ([int, nullable], &more, r#"{id: 1, v: "05", z: null}"#, "refused"),
        // the member that drops the fewest, then the one that fills the fewest
        (["A", string], &more, r#"{id: 1, v: "05"}"#, "refused"),
        ([nullable, string], &more, r#"{id: 1, v: "05"}"#, "refused"),
        (
            ["{a: [i64, null], id: i64, v: string}", string],
            &more,
            r#"{id: 1, v: "05"}"#,
            "refused",
        ),
        // `v` converts before it is dropped
        ([float, "A"], &num, "{id: 1, v: 2.0}", ""),
        ([float, "A"], &text, "{id: 1, v: 5.0}", ""),
        ([float, "A"], &more, "{id: 1, v: 5.0}", "refused"),
        // a member that shares no field declares some other record
        (["{a: [i64, null], b: [i64, null]}", float], &num, "{id: 1, v: 2.0}", ""),
        (["{r: {z: [i64, null]}}", "{r: {id: f64}}"], &inner, "{r: {id: 1.0}}", ""),
        // a record is no `array`
        (["array", string], &more, r#"{id: 1, v: "05"}"#, "refused"),
    ] {
        let refused = if refused.is_empty() { dropped } else { refused };
        for [a, b] in [members, [members[1], members[0]]] {
            let t = format!("[{a}, {b}]");
            assert_eq!(stored(&t, fields, Unnamed::Dropped), dropped, "{t}");
            assert_eq!(stored(&t, fields, Unnamed::Refused), refused, "{t}");
        }
    }
    // of two members that convert, the one that drops the fewest
    let wide = "{id: i64, v: f64, w: f64}";
    let three = [id.clone(), num[1].clone(), ("w", Value::I64(3))];
    let t = format!("[A, {float}, {wide}]");
    assert_eq!(stored(&t, &three, Unnamed::Dropped), "{id: 1, v: 2.0, w: 3.0}");
    // the record a part of the value holds is counted as the value's own
    let more = || rep::structure(more.iter().map(|(n, v)| (ArcStr::from(*n), v.clone())));
    let one = Value::I64(1);
    for (form, v, read) in [
        ("(#, i64)", rep::tuple([more(), one]), "(#, 1)"),
        ("`T(#)", rep::make_variant(literal!("T"), [more()]), "`T(#)"),
        ("Array<#>", Value::Array([more()].into_iter().collect()), "[#]"),
        ("List<#>", list::from_iter([more()]), "[<#>]"),
        (
            "Map<string, #>",
            Value::Map(rep::build_map([(Value::from("k"), more())])),
            r#"{"k" => #}"#,
        ),
    ] {
        let (a, b) = (form.replace('#', "A"), form.replace('#', string));
        let (env, t) = typed(&[("A", "{id: i64}")], &format!("[{a}, {b}]"));
        let v = t
            .cast_with(&env, None, v, CastInput::Marked, true, Unnamed::Dropped)
            .unwrap();
        let v = format!("{}", crate::typ::TVal { env: &env, typ: &t, v: &v });
        assert_eq!(v, read.replace('#', r#"{id: 1, v: "05"}"#), "{t}");
    }
}

// A struct member that must fill a field with null comes after every
// member other than an array the data is written as, and an empty array
// is no struct.
#[test]
fn a_union_fills_a_field_only_where_no_member_is_written_so() {
    let opt = "[{b: i64}, {a: [i64, null], b: i64}]";
    let cases = [
        (opt, r#"[["b", 1]]"#, "{b: 1}"),
        (opt, r#"[["b", "7"]]"#, "{b: 7}"),
        // a member after the last struct that fills nothing keeps its place
        (
            "[{b: null}, {a: [i64, null], b: i64}, Map<string, i64>]",
            r#"[["b", "7"]]"#,
            "{a: null, b: 7}",
        ),
        (opt, r#"[["b", 1], ["z", 2]]"#, "{b: 1}"),
        ("[{a: [i64, null]}, Array<i64>]", "[]", "[]"),
        ("[{a: [i64, null]}, {b: [i64, null]}, null]", "[]", "{a: null}"),
        ("[{a: [i64, null]}, null]", "[]", "{a: null}"),
        ("[{a: [i64, null], b: i64}, Array<Any>]", r#"[["b", 1]]"#, "{a: null, b: 1}"),
        ("[{a: [i64, null], b: string}, {b: [`X, `Y]}]", r#"[["b", "X"]]"#, "{b: `X}"),
        (
            "[{x: Array<Any>, y: [i64, null]}, {x: (string, string)}]",
            r#"[["x", ["a", "b"]]]"#,
            r#"{x: ("a", "b")}"#,
        ),
        (
            "Array<[{b: i64}, {a: [i64, null], b: i64}]>",
            r#"[[["b", 1]], [["a", 2], ["b", 3]]]"#,
            "[{b: 1}, {a: 2, b: 3}]",
        ),
    ];
    let value = |v| crate::expr::parser::parse_literal_value(v).unwrap();
    for (t, data, want) in cases {
        let (env, typ) = typed(&[], t);
        let got = read(&env, &typ, value(data), Unnamed::Dropped);
        assert_eq!(got, Ok(value(want)), "{data} read as {t}");
    }
}

// A refusal names the path from the cast's value to what it refused,
// through a union too, whose own refusal stands where no member's was
// raised inside the value.
#[test]
fn a_refusal_names_the_path_of_what_it_refused() {
    let array = |vs: &[Value]| Value::Array(vs.iter().cloned().collect());
    let order = "{id: i64, items: Array<{name: string, qty: i64}>, \
                     ship: [{city: string, zip: i64}, null]}";
    let (env, t) = typed(&[], order);
    let item = |q: Value| object(&[("name", Value::from("a")), ("qty", q)]);
    let items = array(&[item(Value::I64(1)), item(Value::from("x"))]);
    let doc = object(&[("id", Value::I64(1)), ("items", items)]);
    let e = read(&env, &t, doc, Unnamed::Dropped).unwrap_err();
    assert!(e.starts_with(r#"items[1].qty: can't cast "x" to i64"#), "{e}");
    let ship = object(&[("city", Value::from("x")), ("zip", Value::from("no"))]);
    let doc = object(&[("id", Value::I64(1)), ("items", array(&[])), ("ship", ship)]);
    let e = read(&env, &t, doc, Unnamed::Dropped).unwrap_err();
    assert!(e.starts_with(r#"ship.zip: can't cast "no" to i64"#), "{e}");
    let (env, t) = typed(&[], "(i64, (i64, Map<string, i64>))");
    let map = object(&[("k", array(&[]))]);
    let doc = array(&[Value::I64(1), array(&[Value::I64(2), map])]);
    let e = read(&env, &t, doc, Unnamed::Refused).unwrap_err();
    assert!(e.starts_with(r#".1.1{"k"}: can't cast [] to i64"#), "{e}");
    let (env, t) = typed(&[], "[`A(i64), `B]");
    let e = read(&env, &t, Value::from("x"), Unnamed::Refused).unwrap_err();
    assert!(e.ends_with("no member admits it"), "{e}");
}

#[test]
fn decimal_casts_to_duration_exactly() {
    let (env, dur_t) = typed(&[], "duration");
    assert!(dur_t.holds_exact_number(&env));
    let text_exact = CastInput::Text { exact_floats: true };
    let exact = |s: &str| {
        let d: rust_decimal::Decimal = s.parse().unwrap();
        dur_t.cast_with(
            &env,
            None,
            Value::Decimal(Arc::new(d)),
            text_exact,
            true,
            Unnamed::Refused,
        )
    };
    assert_eq!(exact("0.0"), Ok(Value::Duration(Arc::new(Duration::ZERO))));
    assert_eq!(exact("1.000000001"), Ok(Value::Duration(Arc::new(Duration::new(1, 1)))));
    assert_eq!(
        exact("18446744073709551615.999999999"),
        Ok(Value::Duration(Arc::new(Duration::new(u64::MAX, 999_999_999))))
    );
    assert!(exact("-1.0").is_err());
    assert!(exact("18446744073709551616.0").is_err());
    // union `[duration, decimal]` keeps a decimal as decimal rather than converting
    let (env, both) = typed(&[], "[duration, decimal]");
    let d = Value::Decimal(Arc::new("3.5".parse().unwrap()));
    assert_eq!(
        both.cast_with(&env, None, d.clone(), text_exact, true, Unnamed::Refused),
        Ok(d)
    );
    // union `[duration, string]` reads exact decimal seconds as duration
    let (env, dur_or_str) = typed(&[], "[duration, string]");
    let d = Value::Decimal(Arc::new("90.000000123".parse().unwrap()));
    assert_eq!(
        dur_or_str.cast_with(&env, None, d, text_exact, true, Unnamed::Refused),
        Ok(Value::Duration(Arc::new(Duration::new(90, 123))))
    );
}

#[test]
fn unmarked_data_starting_with_a_tag_falls_back_when_payload_misses() {
    let arr = Value::Array([Value::from("A"), Value::from("x")].into_iter().collect());
    let (env, u_arr) = typed(&[], "[`A(i64), Array<string>]");
    assert_eq!(read(&env, &u_arr, arr.clone(), Unnamed::Refused), Ok(arr.clone()));
    let (env, u_tup) = typed(&[], "[`A(i64), (string, string)]");
    let expected_tup = crate::rep::tuple([Value::from("A"), Value::from("x")]);
    assert_eq!(read(&env, &u_tup, arr.clone(), Unnamed::Refused), Ok(expected_tup));
    // when the payload fits, the tagged variant still has priority
    let fits = Value::Array([Value::from("A"), Value::I64(7)].into_iter().collect());
    let (env, u_any) = typed(&[], "[`A(i64), Array<Any>]");
    let expected_var = crate::rep::make_variant(literal!("A"), [Value::I64(7)]);
    assert_eq!(read(&env, &u_any, fits, Unnamed::Refused), Ok(expected_var));
    // when no other member reads it, the tagged refusal surfaces
    let (env, u_only) = typed(&[], "[`A(i64), `B(bool)]");
    let err = read(&env, &u_only, arr, Unnamed::Refused).unwrap_err();
    assert!(err.contains(r#"can't cast "x" to i64"#), "{err}");
}

#[test]
fn ordered_admits_numeric_unions_without_tls_and_does_not_poison_ground_verdict() {
    let mut env = Env::default();
    let root = ModPath::root();
    let params =
        Arc::from_iter([(literal!("a"), Some(Type::Bound(crate::typ::Bound::Ordered)))]);
    env.deftype(
        &root,
        "OrdBox",
        params,
        &crate::expr::TypeDefBody::Alias(parse_type("{ v: 'a }").unwrap()),
        true,
        None,
        Default::default(),
        Default::default(),
        Arc::new(Default::default()),
    )
    .unwrap();
    env.seed_typedef_refs();
    let ord_box = parsed(&env, "OrdBox<[i64, f64]>");
    let num_union = parsed(&env, "[i64, f64]");
    assert!(num_union.indiscernible(&env, super::Open::Benign, true).is_none());
    assert!(num_union.indiscernible(&env, super::Open::Unknown, true).is_none());
    let map_t = parsed(&env, "Map<[i64, f64], string>");
    assert!(map_t.map_key_failure(&env, super::Open::Benign).is_none());
    let v = crate::rep::structure([(literal!("v"), Value::I64(1))]);
    assert!(ord_box.is_a(&env, &v));
    assert_eq!(ord_box.try_cast_value(&env, v.clone()), Ok(v));
    let tv = TVar::empty_named(literal!("a"));
    tv.bind(num_union.clone());
    let t_tv = Type::TVar(tv);
    assert!(t_tv.indiscernible(&env, super::Open::Benign, true).is_none());
    // References and functions remain unordered.
    assert!(matches!(
        parsed(&env, "[&i64, i64]").indiscernible(&env, super::Open::Benign, true),
        Some(super::Indiscernible::Unordered(_))
    ));
    assert!(matches!(
        parsed(&env, "fn(x: i64) -> i64").indiscernible(&env, super::Open::Benign, true),
        Some(super::Indiscernible::Unordered(_))
    ));
}

#[test]
fn shallow_discriminant_preserves_narrowed_composite_without_any() {
    let (env, _) = typed(&[], "null");
    let shallow = |pred: &str, scrutinee: &str| {
        parsed(&env, pred)
            .shallow_discriminant(&env, &parsed(&env, scrutinee))
            .map(|t| t.to_string())
    };
    assert_eq!(
        shallow("`Wrap(i64)", "`Wrap([i64, string])"),
        Some("`Wrap(i64)".to_string())
    );
    assert_eq!(
        shallow("`Wrap((i64, i64))", "`Wrap([(i64, i64), string])"),
        Some("`Wrap((Any, Any))".to_string())
    );
    assert_eq!(
        shallow("Array<i64>", "[Array<[i64, string]>, null]"),
        Some("Array<i64>".to_string())
    );
    assert_eq!(
        shallow("(i64, string)", "([i64, bool], string)"),
        Some("(i64, Any)".to_string())
    );
    // Narrowing a deep shared DAG walks each distinct (pred, scrutinee) pair once.
    let mut p = parsed(&env, "i64");
    let mut m = parsed(&env, "[i64, string]");
    for _ in 0..40 {
        p = Type::Tuple(TypSlice::from_iter([p.clone(), p]));
        m = Type::Tuple(TypSlice::from_iter([m.clone(), m]));
    }
    assert!(p.shallow_discriminant(&env, &m).is_some());
}

#[test]
fn shapes_collide_resolves_refs_flattens_sets_and_checks_map_error() {
    let defs = [
        ("A", "(i64, i64)"),
        ("B", "(string, string)"),
        ("U", "[A, B]"),
        ("W", "`W(U)"),
        ("P", "[(i64, i64), null]"),
        ("X", "(i64, i64)"),
        ("Y", "(i64, i64, i64)"),
    ];
    let (env, _) = typed(&defs, "null");
    // Unresolved Ref (deliberately no seed_refs) must still resolve in any_part.
    let unseeded = parse_type("W").unwrap().scope_refs(&ModPath::root());
    assert!(super::shape::shapes_collide(
        &unseeded,
        &env,
        &mut super::shape::ShapeSeen::default()
    ));
    // Nested Set and Ref expansion.
    assert!(super::shape::shapes_collide(
        &parsed(&env, "[P, (string, string)]"),
        &env,
        &mut super::shape::ShapeSeen::default(),
    ));
    // Map and Error collisions.
    for ty in [
        parsed(&env, "[Map<string, i64>, Map<string, string>]"),
        Type::Set(TypSlice::from_iter([
            parsed(&env, "Map<string, i64>"),
            Type::Primitive(Typ::Map.into()),
        ])),
        parsed(&env, "[Error<`A>, Error<`B>]"),
        parsed(&env, "[Error<`A>, error]"),
    ] {
        assert!(
            super::shape::shapes_collide(
                &ty,
                &env,
                &mut super::shape::ShapeSeen::default()
            ),
            "{ty} must collide"
        );
    }
    assert!(!super::shape::shapes_collide(
        &parsed(&env, "[X, Y]"),
        &env,
        &mut super::shape::ShapeSeen::default(),
    ));
}

#[test]
fn rep_collision_distinguishes_unbound_tvars_in_byref_fn_and_rust_abstract() {
    let (env, _) = typed(&[], "null");
    let a = Type::TVar(TVar::empty_named(literal!("a")));
    let b = Type::TVar(TVar::empty_named(literal!("b")));
    let ref_a = Type::ByRef(Mutability::Shared, TypArc::new(a.clone()));
    let ref_b = Type::ByRef(Mutability::Shared, TypArc::new(b.clone()));
    assert!(ref_a.rep_collision(&env, &ref_b).is_some());
    assert!(ref_a.rep_collision(&env, &ref_a).is_none());

    let mk_fn =
        |ret: Type| Type::Fn(TypArc::new(FnType { rtype: ret, ..FnType::default() }));
    let fn_a = mk_fn(a.clone());
    let fn_b = mk_fn(b.clone());
    assert!(fn_a.rep_collision(&env, &fn_b).is_some());
    assert!(fn_a.rep_collision(&env, &fn_a).is_none());

    let rust_id = AbstractId::of(&ModPath::from(["test"]), "RustHandle");
    let abs_a = Type::Abstract { id: rust_id, params: TypSlice::from_iter([a]) };
    let abs_b = Type::Abstract { id: rust_id, params: TypSlice::from_iter([b]) };
    assert!(abs_a.rep_collision(&env, &abs_b).is_some());
    assert!(abs_a.rep_collision(&env, &abs_a).is_none());

    let abs_fn_a = Type::Abstract { id: rust_id, params: TypSlice::from_iter([fn_a]) };
    let abs_fn_b = Type::Abstract { id: rust_id, params: TypSlice::from_iter([fn_b]) };
    assert!(abs_fn_a.rep_collision(&env, &abs_fn_b).is_some());
    assert!(abs_fn_a.rep_collision(&env, &abs_fn_a).is_none());
}

#[test]
fn is_a_rejects_bottom_and_strictly_checks_abstracts() {
    let (mut env, _) = typed(&[], "null");
    let pos = crate::SourcePosition::default();
    let ori = triomphe::Arc::new(crate::expr::Origin::default());
    let param = TVar::empty_named(literal!("a"));
    env.deftype(
        &ModPath::root(),
        "W",
        triomphe::Arc::from_iter([(param.name.clone(), None)]),
        &crate::expr::TypeDefBody::Abstract(Some(Type::TVar(param))),
        true,
        None,
        pos,
        pos,
        ori,
    )
    .unwrap();
    let wid = AbstractId::of(&ModPath::root(), "W");
    assert!(!Type::Bottom.is_a(&env, &Value::I64(1)));
    assert!(!Type::Bottom.is_a(&env, &Value::Null));

    let w_i64 =
        Type::Abstract { id: wid, params: TypSlice::from_iter([parsed(&env, "i64")]) };
    let w_str_val = crate::abstract_value::wrap(
        wid,
        literal!("W"),
        TypSlice::from_iter([parsed(&env, "string")]),
        Value::String(literal!("s")),
    );
    assert!(!w_i64.is_a(&env, &w_str_val));
    let w_i64_val = crate::abstract_value::wrap(
        wid,
        literal!("W"),
        TypSlice::from_iter([parsed(&env, "i64")]),
        Value::I64(42),
    );
    assert!(w_i64.is_a(&env, &w_i64_val));
}

#[test]
fn rep_collision_expands_transparent_aliases_while_distinguishing_tvars() {
    let (env, _) = typed(&[("IntAlias", "i64")], "null");
    let ref_alias =
        Type::ByRef(Mutability::Shared, TypArc::new(parsed(&env, "IntAlias")));
    let ref_i64 = Type::ByRef(Mutability::Shared, TypArc::new(parsed(&env, "i64")));
    assert!(ref_alias.rep_collision(&env, &ref_i64).is_none());
    let rust_id = AbstractId::of(&ModPath::from(["test"]), "RustHandle");
    let a_alias = Type::Abstract {
        id: rust_id,
        params: TypSlice::from_iter([parsed(&env, "IntAlias")]),
    };
    let a_i64 = Type::Abstract {
        id: rust_id,
        params: TypSlice::from_iter([parsed(&env, "i64")]),
    };
    assert!(a_alias.rep_collision(&env, &a_i64).is_none());
}

#[test]
fn compared_ref_shares_form_and_shallow_linear_on_deep_dags_and_composites() {
    use std::time::Instant;
    let (env, _) = typed(&[], "null");
    let mut dag = parsed(&env, "i64");
    for _ in 0..35 {
        dag = Type::Tuple(TypSlice::from_iter([dag.clone(), dag]));
    }
    let t0 = Instant::now();
    assert!(!super::shape::shares_form(&env, &dag));
    assert!(!super::shape::compared_ref(
        &env,
        &mut super::shape::Expanded::default(),
        &dag,
        crate::typ::CoreTrait::Eq,
    ));
    assert!(t0.elapsed().as_millis() < 100, "DAG walk took {:?}", t0.elapsed());

    // Deep composite shallow_discriminant runs without stack overflow
    let mut p = parsed(&env, "i64");
    let mut s = parsed(&env, "[i64, string]");
    for _ in 0..250 {
        p = Type::Tuple(TypSlice::from_iter([p]));
        s = Type::Tuple(TypSlice::from_iter([s]));
    }
    assert!(p.shallow_discriminant(&env, &s).is_some());
}

#[test]
fn primitive_shared_prims_report_abstract_unknown_and_strip_marked_abstract() {
    let (env, _) = typed(&[], "null");
    for p in [Typ::Array, Typ::Error, Typ::Map, Typ::Abstract] {
        let t = Type::Primitive(p.into());
        assert!(t.holds_abstract(&env), "{t} must report holds_abstract");
        assert!(
            t.holds_unknown_in(&env, &mut super::check::Verdicts::new()),
            "{t} must report holds_unknown_in"
        );
        assert!(t.reaches_out(&env), "{t} must report reaches_out");
        assert!(
            super::shape::compared_ref(
                &env,
                &mut super::shape::Expanded::default(),
                &t,
                crate::typ::CoreTrait::Eq,
            ),
            "{t} must report compared_ref"
        );
    }
    let marked = crate::rep::build(
        crate::rep::Kind::Abstract,
        [Value::String(literal!("M")), Value::I64(7)],
    );
    let got = Type::Any
        .cast_with(&env, None, marked, CastInput::Marked, true, Unnamed::Refused)
        .unwrap();
    assert_eq!(got, Value::I64(7));
}

#[test]
fn ref_over_any_covers_aliases_prim_containers_tvars_and_rust_abstracts() {
    let (env, _) = typed(&[("A1", "Any"), ("A2", "A1")], "null");
    let ref_mut = parsed(&env, "&mut i64");
    assert!(ref_mut.ref_over_any(&env, &parsed(&env, "A2")));
    assert!(
        parsed(&env, "Array<&mut i64>")
            .ref_over_any(&env, &Type::Primitive(Typ::Array.into()))
    );
    assert!(
        parsed(&env, "Error<&mut i64>")
            .ref_over_any(&env, &Type::Primitive(Typ::Error.into()))
    );
    assert!(
        parsed(&env, "Map<string, &mut i64>")
            .ref_over_any(&env, &Type::Primitive(Typ::Map.into()))
    );
    let rust_id = AbstractId::of(&ModPath::from(["db"]), "Tree");
    let tree = Type::Abstract {
        id: rust_id,
        params: TypSlice::from_iter([parsed(&env, "string"), parsed(&env, "i64")]),
    };
    assert!(tree.ref_over_any(&env, &Type::Any));
    let rigid = Type::Rigid(crate::typ::RigidRef::single(
        literal!("a"),
        [parsed(&env, "(Any, i64)")],
        [],
        crate::typ::tvar::Level::TOP,
        false,
        0,
    ));
    assert!(parsed(&env, "(&mut i64, i64)").ref_over_any(&env, &rigid));
}

#[test]
fn cast_abstract_caches_params_key_per_cast() {
    use crate::{
        SourcePosition,
        abstract_value::{self, CastHook, ValueHookDispatch, with_value_hooks},
        expr::{Origin, Source, TypeDefBody},
    };
    use arcstr::ArcStr;
    use netidx_value::ValArray;
    use std::{fmt::Write, ptr};

    let mut fields = String::from("{");
    for i in 0..30 {
        if i > 0 {
            fields.push_str(", ");
        }
        let _ = write!(
            &mut fields,
            "f{i}: [string, null, Array<{{a{i}: i64, b{i}: string}}>]"
        );
    }
    fields.push('}');
    let (mut env, _) = typed(&[("Row", fields.as_str())], "null");
    let scope = ModPath::root();
    let ori = Arc::new(Origin::new(None, Source::Unspecified, ArcStr::new()));
    let pos = SourcePosition { line: 1, column: 1 };
    env.deftype(
        &scope,
        "Id",
        Arc::from_iter([(literal!("a"), None)]),
        &TypeDefBody::Abstract(Some(parse_type("i64").unwrap())),
        true,
        None,
        pos,
        pos,
        ori,
    )
    .unwrap();
    let id = AbstractId::of(&scope, "Id");
    let arr_id_row = Type::Array(TypArc::new(Type::Abstract {
        id,
        params: TypSlice::from_iter([parsed(&env, "Row")]),
    }));
    let hooks = ValueHookDispatch {
        state: ptr::null_mut(),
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
    let input = Value::Array(ValArray::from_iter((0..2000i64).map(Value::I64)));
    let out = with_value_hooks(&hooks, || {
        arr_id_row
            .cast_with(&env, None, input, CastInput::Data, false, Unnamed::Dropped)
            .unwrap()
    });
    let Value::Array(elems) = out else { panic!("expected array") };
    assert_eq!(elems.len(), 2000);
    let first = abstract_value::get(&elems[0]).unwrap();
    let last = abstract_value::get(&elems[1999]).unwrap();
    assert!(first.shares_params_key(last));
    assert_eq!(first.id, id);
    assert_eq!(last.id, id);
    assert_eq!(first.payload, Value::I64(0));
    assert_eq!(last.payload, Value::I64(1999));
}

// Placing a value in a member of its source union tests each part once a
// cast, however deep the value, under `Any` too, where no member matches
// strictly and the plain matches decide.
#[test]
fn a_cast_places_a_deep_value_in_its_source_union_once_a_part() {
    const DEPTH: usize = 200;
    // under `Any` a strict walk and then a plain one
    for (typ, walks) in [
        ("[(T, string, i64, i64), (T, string, string, string), null]", 1),
        ("[(T, Any, i64, i64), (T, Any, string, string), null]", 2),
    ] {
        let (env, t) = typed(&[("T", typ)], "T");
        let mut v = Value::Null;
        for _ in 0..DEPTH {
            let [x, y, z] = ["x", "y", "z"].map(Value::from);
            v = crate::rep::tuple([v, x, y, z]);
        }
        super::IS_A_STEPS.with(|n| n.set(0));
        let src = Some(&t);
        let r =
            t.cast_with(&env, src, v.clone(), CastInput::Data, true, Unnamed::Refused);
        let n = super::IS_A_STEPS.with(|n| n.get());
        assert_eq!(r, Ok(v));
        assert!(n > 0 && n <= walks * 2 * DEPTH, "{typ}: {n} names");
    }
}

// Data carries no markers: a union reads it as a member it is written as,
// parts included, before one it has to convert for, a string as a string
// where a member takes one and as a bare tag where none does.
#[test]
fn a_union_reads_data_as_the_member_that_wrote_it() {
    let p = [("P", "(i64, i64)")];
    let rec = [("R", "[(i64, R, i64), (string, R, string), null]")];
    let cases: &[(&[(&str, &str)], &str, &str)] = &[
        (&p, "[{at: P, b: i64}, {at: P, b: string}]", r#"{at: (1, 2), b: "007"}"#),
        (&p, "[(P, i64, i64), (P, string, string)]", r#"((1, 2), "5", "007")"#),
        (&p, "[(List<P>, i64), (List<P>, string)]", r#"([<(1, 2)>], "007")"#),
        (&p, "[Array<(P, i64)>, Array<(P, string)>]", r#"[((1, 2), "007")]"#),
        (&[], "[`A(i64, i64), `A(string, string)]", r#"`A("5", "007")"#),
        (
            &[],
            "[`X(`Y(i64, i64), i64), `X(`Y(string, string), string)]",
            r#"`X(`Y("1", "2"), "007")"#,
        ),
        (&[], "[`A(i64), (string, string)]", r#"("A", "007")"#),
        (&[], "[`A(i64), (string, string)]", "`A(7)"),
        (
            &[],
            "[{x: `A, s: i64, t: i64}, {x: `A, s: string, t: string}]",
            r#"{s: "007", t: "008", x: `A}"#,
        ),
        (&[], "[(`A, i64, i64), (string, string, string)]", r#"("A", "5", "007")"#),
        (&[], "[(string, i64), (`A, string)]", r#"(`A, "007")"#),
        (&[], "[(string, f64), (`A, i64)]", "(`A, 7)"),
        (
            &[],
            "[{a: {b: i64}, s: i64}, {a: {b: i64}, s: string}]",
            r#"{a: {b: 1}, s: "7"}"#,
        ),
        (
            &[],
            "[{m: Map<string, (i64, i64)>, s: i64}, {m: Map<string, (i64, i64)>, s: string}]",
            r#"{m: {"k" => (1, 2)}, s: "007"}"#,
        ),
        (&rec, "R", r#"("1", ("2", null, "3"), "007")"#),
    ];
    for (defs, t, v) in cases {
        let (env, t) = typed(defs, t);
        let v = crate::expr::parser::parse_literal_value(v).unwrap();
        let data = crate::rep::strip(&v).unwrap_or_else(|| v.clone());
        assert_eq!(t.cast_value(&env, data), v, "{t}");
    }
}

// A map read as pairs builds each pair: what is beneath one is still read
// and placed once, whether the member read it, refused it, or is judged by
// the form its data is written in.
#[test]
fn a_map_read_as_pairs_walks_its_values_once_a_part() {
    const DEPTH: usize = 16;
    for (typ, extra) in [
        ("[(T, i64, i64), (T, string, string), null]", &["a", "b"][..]),
        ("[`N(T, i64, i64), `N(T, string, string), null]", &["5", "7"][..]),
    ] {
        let (env, t) = typed(&[("T", typ)], "Array<(string, T)>");
        let mut v = Value::Null;
        for _ in 0..DEPTH {
            let tag = typ.starts_with("[`").then(|| Value::from("N"));
            let parts =
                tag.into_iter().chain([v]).chain(extra.iter().map(|s| Value::from(*s)));
            v = Value::from(parts.collect::<Vec<_>>());
        }
        let map = Value::Map(Map::from_iter([(Value::from("k"), v)]));
        super::CAST_MEMBERS.with(|n| n.set(0));
        super::OWN_CLASS_WALKS.with(|n| n.set(0));
        let r = t.cast_with(&env, None, map, CastInput::Data, true, Unnamed::Refused);
        let members = super::CAST_MEMBERS.with(|n| n.get());
        let walks = super::OWN_CLASS_WALKS.with(|n| n.get());
        assert!(r.is_ok(), "{typ}: {r:?}");
        assert!(members <= 4 * DEPTH, "{typ}: {members} union readings");
        assert!(walks <= 40 * DEPTH, "{typ}: {walks} walks");
    }
}

/// How many names, and parts under a type that takes any value, `is_a` walked
/// under `f`.
pub(crate) fn is_a_steps(f: impl FnOnce()) -> usize {
    super::IS_A_STEPS.with(|n| n.set(0));
    f();
    super::IS_A_STEPS.with(|n| n.get())
}

#[test]
fn cast_read_memo_distinguishes_source_types_for_shared_composite() {
    let (env, target) = typed(
        &[("U", "[{x: [(i64, i64), Array<i64>]}, string]")],
        "[(Array<U>, Array<U>), i64]",
    );
    let src_wt = parsed(&env, "(Array<{x: Any}>, Array<{x: Array<i64>}>)");
    let src_tw = parsed(&env, "(Array<{x: Array<i64>}>, Array<{x: Any}>)");
    let elem = crate::rep::structure([(
        literal!("x"),
        Value::Array([Value::I64(1), Value::I64(2)].into_iter().collect()),
    )]);
    let arr = Value::Array([elem].into_iter().collect());
    let pair = crate::rep::tuple([arr.clone(), arr]);

    let wt = target
        .cast_with(
            &env,
            Some(&src_wt),
            pair.clone(),
            CastInput::Data,
            true,
            Unnamed::Refused,
        )
        .unwrap();
    let tw = target
        .cast_with(&env, Some(&src_tw), pair, CastInput::Data, true, Unnamed::Refused)
        .unwrap();
    let fmt = |v: &Value| format!("{}", crate::typ::TVal { env: &env, typ: &target, v });
    assert_eq!(fmt(&wt), "([{x: (1, 2)}], [{x: [1, 2]}])");
    assert_eq!(fmt(&tw), "([{x: [1, 2]}], [{x: (1, 2)}])");
}

#[test]
fn fields_changed_and_marked_changed_union_handle_unions_nesting_strict_and_overflow() {
    use crate::{
        BindId, SourcePosition,
        abstract_value::{CastHook, ValueHookDispatch, with_value_hooks},
        env::ImplDef,
        expr::Origin,
        rep,
        typ::CoreTrait,
    };

    let (mut env, _) = typed(&[("Box", "Abstract<{id: i64, x: f64}>")], "null");
    let root = ModPath::root();
    env.register_impl(Arc::new(ImplDef {
        trait_id: CoreTrait::Cast.id(),
        trait_anchor: BindId::new(),
        target: Type::Abstract {
            id: AbstractId::of(&root, "Box"),
            params: TypSlice::from_iter([]),
        },
        params: Arc::from_iter([]),
        scope: root.clone(),
        methods: imhm::Map::new(),
        declared: false,
        load: None,
        pos: SourcePosition::default(),
        ori: Arc::new(Origin::default()),
    }))
    .unwrap();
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

    let cast_marked = |t_str: &str, v: Value, unnamed: Unnamed| {
        let t = parsed(&env, t_str);
        with_value_hooks(&hooks, || {
            let out =
                t.cast_with(&env, None, v, CastInput::Marked, true, unnamed).unwrap();
            format!("{}", crate::typ::TVal { env: &env, typ: &t, v: &out })
        })
    };

    let rec = rep::structure([
        (literal!("id"), Value::I64(1)),
        (literal!("v"), Value::from("05")),
        (literal!("x"), Value::Bool(true)),
    ]);
    let pair = rep::tuple([rec, Value::I64(42)]);
    assert_eq!(
        cast_marked(
            "[({id: i64, v: string}, i64), ([{id: i64}, null], string)]",
            pair,
            Unnamed::Dropped
        ),
        r#"({id: 1, v: "05"}, 42)"#
    );

    let nested = rep::structure([(
        literal!("outer"),
        rep::structure([(literal!("id"), Value::I64(1)), (literal!("x"), Value::I64(2))]),
    )]);
    for unnamed in [Unnamed::Dropped, Unnamed::Refused] {
        assert_eq!(
            cast_marked(
                "[{outer: {id: i64}}, {outer: {id: i64, x: f64}}]",
                nested.clone(),
                unnamed
            ),
            "{outer: {id: 1, x: 2.0}}"
        );
    }
    let rec_ix =
        rep::structure([(literal!("id"), Value::I64(1)), (literal!("x"), Value::I64(2))]);
    assert_eq!(
        cast_marked("[{id: i64}, Box]", rec_ix.clone(), Unnamed::Refused),
        "Box({id: 1, x: 2.0})"
    );
    let map_key = Value::Map(rep::build_map([(rec_ix.clone(), Value::from("ok"))]));
    for unnamed in [Unnamed::Dropped, Unnamed::Refused] {
        assert_eq!(
            cast_marked(
                "[Map<{id: i64}, string>, Map<{id: i64, x: f64}, string>]",
                map_key.clone(),
                unnamed
            ),
            r#"{{id: 1, x: 2.0} => "ok"}"#
        );
    }
    let err_v = Value::Error(rec_ix.into());
    for unnamed in [Unnamed::Dropped, Unnamed::Refused] {
        assert_eq!(
            cast_marked(
                "[Error<{id: i64}>, Error<{id: i64, x: f64}>]",
                err_v.clone(),
                unnamed
            ),
            "error:{id: 1, x: 2.0}"
        );
    }

    let big = rep::structure([
        (literal!("id"), Value::I64(1)),
        (literal!("v"), Value::from("1e300")),
        (literal!("x"), Value::Bool(true)),
    ]);
    assert_eq!(
        cast_marked(
            "[{id: i64, v: string}, {id: i64, v: f32, x: bool}]",
            big,
            Unnamed::Dropped
        ),
        r#"{id: 1, v: "1e300"}"#
    );
}

#[test]
fn in_own_class_checks_abstract_identity_and_nested_parametric_abstracts() {
    use crate::{
        BindId, SourcePosition,
        abstract_value::{self, CastHook, ValueHookDispatch, with_value_hooks},
        env::ImplDef,
        expr::Origin,
        rep,
        typ::{CoreTrait, SchemeGraph},
    };

    let (mut env, _) = typed(
        &[
            ("W", "Abstract<i64>"),
            ("S", "Abstract<string>"),
            ("A", "Abstract<i64>"),
            ("B", "Abstract<i64>"),
            ("Id<'a>", "Abstract<i64>"),
            ("Wrap<'a>", "Abstract<'a>"),
        ],
        "null",
    );
    let root = ModPath::root();
    let ori = Arc::new(Origin::default());
    let pos = SourcePosition::default();
    for (name, has_param) in [
        ("W", false),
        ("S", false),
        ("A", false),
        ("B", false),
        ("Id", true),
        ("Wrap", true),
    ] {
        let id = AbstractId::of(&root, name);
        let (target, params) = if has_param {
            let tv = TVar::empty_named(literal!("a"));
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
        } else {
            (Type::Abstract { id, params: TypSlice::from_iter([]) }, Arc::from_iter([]))
        };
        env.register_impl(Arc::new(ImplDef {
            trait_id: CoreTrait::Cast.id(),
            trait_anchor: BindId::new(),
            target,
            params,
            scope: root.clone(),
            methods: imhm::Map::new(),
            declared: false,
            load: None,
            pos,
            ori: ori.clone(),
        }))
        .unwrap();
    }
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

    with_value_hooks(&hooks, || {
        let s_val = abstract_value::wrap(
            AbstractId::of(&root, "S"),
            literal!("S"),
            TypSlice::from_iter([]),
            Value::from("05"),
        );
        let t1 = parsed(&env, "[(W, i64), (string, i64)]");
        let got1 = t1.try_cast_value(&env, rep::tuple([s_val, Value::I64(1)])).unwrap();
        assert_eq!(got1, rep::tuple([Value::from("05"), Value::I64(1)]));

        let b_val = abstract_value::wrap(
            AbstractId::of(&root, "B"),
            literal!("B"),
            TypSlice::from_iter([]),
            Value::I64(1),
        );
        let t2 = parsed(&env, "[(A, i64), (B, i64)]");
        let got2 =
            t2.try_cast_value(&env, rep::tuple([b_val.clone(), Value::I32(1)])).unwrap();
        assert_eq!(got2, rep::tuple([b_val, Value::I64(1)]));

        let id_order = abstract_value::wrap(
            AbstractId::of(&root, "Id"),
            literal!("Id"),
            TypSlice::from_iter([parsed(&env, "`Order")]),
            Value::I64(1),
        );
        let t_id = parsed(&env, "[(Id<`User>, i64), (Id<`Order>, i64)]");
        let got_id = t_id
            .try_cast_value(&env, rep::tuple([id_order.clone(), Value::I32(1)]))
            .unwrap();
        assert_eq!(got_id, rep::tuple([id_order, Value::I64(1)]));

        let t3 = parsed(&env, "[i64, Wrap<Wrap<string>>]");
        let got3 = t3.try_cast_value(&env, Value::from("05")).unwrap();
        assert_eq!(
            format!("{}", crate::typ::TVal { env: &env, typ: &t3, v: &got3 }),
            r#"Wrap(Wrap("05"))"#
        );

        let t4 = parsed(&env, "[Wrap<Wrap<i64>>, Wrap<Wrap<string>>]");
        let got4 = t4.try_cast_value(&env, Value::from("05")).unwrap();
        assert_eq!(
            format!("{}", crate::typ::TVal { env: &env, typ: &t4, v: &got4 }),
            r#"Wrap(Wrap("05"))"#
        );
    });
}

#[test]
fn failing_whole_member_and_interleaved_ref_aliases_do_not_demote_filling_struct() {
    let value = |v| crate::expr::parser::parse_literal_value(v).unwrap();

    let (env, t1) = typed(
        &[],
        "[{a: [i64, null], b: i64, c: i64}, Array<(string, i64)>, ((string, u8), (string, u8))]",
    );
    assert_eq!(
        read(&env, &t1, value(r#"[["b", 1000], ["c", 2]]"#), Unnamed::Refused),
        Ok(value("{a: null, b: 1000, c: 2}"))
    );
    let (env, t2) = typed(
        &[],
        "[{a: [i64, null], b: string, c: i64}, Array<(string, Any)>, {b: [`X, `Y], c: u8}]",
    );
    assert_eq!(
        read(&env, &t2, value(r#"[["b", "X"], ["c", 1000]]"#), Unnamed::Refused),
        Ok(value(r#"{a: null, b: "X", c: 1000}"#))
    );

    let (env, t3) = typed(
        &[
            ("A_Fill", "{a: [i64, null], b: i64}"),
            ("B_Map", "Map<string, i64>"),
            ("C_Exact", "{b: null}"),
        ],
        "[A_Fill, B_Map, C_Exact]",
    );
    assert_eq!(
        read(&env, &t3, value(r#"[["b", "7"]]"#), Unnamed::Refused),
        Ok(value("{a: null, b: 7}"))
    );

    let (env, t4) = typed(&[("A_Map", "Map<string, i64>")], "[A_Map, {a: [i64, null]}]");
    assert_eq!(
        read(&env, &t4, value("[]"), Unnamed::Refused),
        Ok(Value::Map(Map::default()))
    );
}

#[test]
fn fields_changed_ranks_outermost_record_dropped_fields_before_nested() {
    use crate::rep;

    let (env, _) = typed(&[], "null");
    let cast_marked = |t_str: &str, v: Value, unnamed: Unnamed| {
        let t = parsed(&env, t_str);
        let out = t.cast_with(&env, None, v, CastInput::Marked, true, unnamed).unwrap();
        format!("{}", crate::typ::TVal { env: &env, typ: &t, v: &out })
    };

    let v_two = rep::structure([
        (literal!("id"), Value::I64(1)),
        (
            literal!("cfg"),
            rep::structure([
                (literal!("k"), Value::I64(2)),
                (literal!("x"), Value::I64(3)),
                (literal!("y"), Value::I64(4)),
            ]),
        ),
    ]);
    assert_eq!(
        cast_marked("[{id: i64}, {id: i64, cfg: {k: i64}}]", v_two, Unnamed::Dropped),
        "{cfg: {k: 2}, id: 1}"
    );

    let v_one = rep::structure([
        (literal!("id"), Value::I64(1)),
        (
            literal!("cfg"),
            rep::structure([
                (literal!("k"), Value::I64(2)),
                (literal!("x"), Value::I64(3)),
            ]),
        ),
    ]);
    assert_eq!(
        cast_marked("[{id: i64}, {id: i64, cfg: {k: i64}}]", v_one, Unnamed::Dropped),
        "{cfg: {k: 2}, id: 1}"
    );

    let item = |k: i64| {
        rep::structure([(literal!("k"), Value::I64(k)), (literal!("x"), Value::I64(0))])
    };
    let v_arr = rep::structure([
        (literal!("id"), Value::I64(1)),
        (literal!("items"), Value::Array([item(1), item(2), item(3)].into())),
        (literal!("rev"), Value::I64(9)),
    ]);
    assert_eq!(
        cast_marked(
            "[{id: i64, items: Array<{k: i64}>, rev: i64}, {id: i64}]",
            v_arr,
            Unnamed::Dropped
        ),
        "{id: 1, items: [{k: 1}, {k: 2}, {k: 3}], rev: 9}"
    );
}

#[test]
fn data_form_beats_loose_tuple_struct_and_abstract_defers_filling_struct() {
    use crate::{
        BindId, SourcePosition,
        abstract_value::{CastHook, ValueHookDispatch, with_value_hooks},
        env::ImplDef,
        expr::Origin,
        typ::CoreTrait,
    };

    let (mut env, _) = typed(
        &[
            ("P", "Abstract<i64>"),
            ("Arr", "Abstract<Array<(string, i64)>>"),
            ("ArrU8", "Abstract<Array<(string, u8)>>"),
        ],
        "null",
    );
    let root = ModPath::root();
    let ori = Arc::new(Origin::default());
    let pos = SourcePosition::default();
    for name in ["P", "Arr", "ArrU8"] {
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

    let value = |v| crate::expr::parser::parse_literal_value(v).unwrap();
    let fmt = |t_str: &str, v: Value| {
        let t = parsed(&env, t_str);
        let out = t.try_cast_value(&env, v).unwrap();
        format!("{}", crate::typ::TVal { env: &env, typ: &t, v: &out })
    };

    with_value_hooks(&hooks, || {
        assert_eq!(
            fmt("[Array<string>, (`A, `B)]", value(r#"["A", "B"]"#)),
            r#"["A", "B"]"#
        );
        assert_eq!(fmt("[Array<i64>, (P, i64)]", value("[1, 2]")), "[1, 2]");
        assert_eq!(
            fmt("[Array<(string, string)>, {k: `A}]", value(r#"[["k", "A"]]"#)),
            r#"[("k", "A")]"#
        );
        assert_eq!(
            fmt("[{a: [i64, null], b: i64}, Arr]", value(r#"[["b", 1]]"#)),
            r#"Arr([("b", 1)])"#
        );
        assert_eq!(
            fmt(
                "[{a: [i64, null], b: i64}, Array<(string, i64)>, ArrU8]",
                value(r#"[["b", 1000]]"#)
            ),
            "{a: null, b: 1000}"
        );
        assert_eq!(
            fmt(
                "[{a: [i64, null], b: f64}, Array<(string, f64)>, {b: i64}]",
                value(r#"[["b", 1.5]]"#)
            ),
            "{a: null, b: 1.5}"
        );
    });
}

#[test]
fn shared_generic_recursive_source_cast_is_linear_in_depth() {
    use crate::rep;

    let (env, target) = typed(
        &[
            ("T<'a>", "[`Leaf('a), `Node(T<'a>, T<'a>)]"),
            ("U", "[`Leaf(string), `Node(U, U)]"),
            ("OptT<'a>", "[`Leaf('a), `Node([OptT<'a>, null], [OptT<'a>, null])]"),
            ("OptU", "[`Leaf(string), `Node([OptU, null], [OptU, null])]"),
        ],
        "U",
    );
    let src = parsed(&env, "T<i64>");
    let build = |depth: usize| {
        let mut v = rep::make_variant(literal!("Leaf"), [Value::I64(1)]);
        for _ in 0..depth {
            v = rep::make_variant(literal!("Node"), [v.clone(), v]);
        }
        v
    };

    for depth in [14usize, 20] {
        let v = build(depth);
        super::CAST_MEMBERS.with(|n| n.set(0));
        let res = target.cast_with(
            &env,
            Some(&src),
            v,
            CastInput::Data,
            true,
            Unnamed::Refused,
        );
        let steps = super::CAST_MEMBERS.with(|n| n.get());
        assert!(res.is_ok(), "depth {depth}: {res:?}");
        assert!(steps <= 4 * depth, "depth {depth} took {steps} cast_member calls");
    }

    let opt_src = parsed(&env, "OptT<i64>");
    let opt_dst = parsed(&env, "OptU");
    let v = build(14);
    super::CAST_MEMBERS.with(|n| n.set(0));
    let res = opt_dst.cast_with(
        &env,
        Some(&opt_src),
        v,
        CastInput::Data,
        true,
        Unnamed::Refused,
    );
    let steps = super::CAST_MEMBERS.with(|n| n.get());
    assert!(res.is_ok(), "opt depth 14: {res:?}");
    assert!(steps <= 8 * 14, "opt depth 14 took {steps} cast_member calls");
}

#[test]
fn strict_marked_union_refusal_names_unnamed_field() {
    use crate::rep;

    let (env, _) = typed(&[("A", "{id: i64}"), ("B", "{name: string}")], "null");
    let v =
        rep::structure([(literal!("id"), Value::I64(1)), (literal!("x"), Value::I64(2))]);
    for t_str in ["[{id: i64}, null]", "[A, B]"] {
        let t = parsed(&env, t_str);
        let err = t
            .cast_with(&env, None, v.clone(), CastInput::Marked, true, Unnamed::Refused)
            .unwrap_err();
        let msg = format!("{err}");
        assert!(msg.contains("the type names no field x"), "{t_str} refused with: {msg}");
    }

    let v3 = rep::structure([
        (literal!("a"), Value::I64(2)),
        (literal!("id"), Value::I64(1)),
        (literal!("x"), Value::I64(3)),
    ]);
    let t = parsed(&env, "[{id: i64}, {id: i64, a: i64}]");
    let err = t
        .cast_with(&env, None, v3, CastInput::Marked, true, Unnamed::Refused)
        .unwrap_err();
    let msg = format!("{err}");
    assert!(
        msg.contains("the type names no field x"),
        "expected best member refusal naming x, got: {msg}"
    );
}

#[test]
fn converting_union_keeps_arrays_and_lists_before_tuples_and_structs() {
    let check = |t_str: &str, v_str: &str, want: &str| {
        let (env, t) = typed(&[], t_str);
        let v = crate::expr::parser::parse_literal_value(v_str).unwrap();
        let out = t.try_cast_value(&env, v).unwrap();
        let got = format!("{}", crate::typ::TVal { env: &env, typ: &t, v: &out });
        assert_eq!(got, want, "{t_str} on {v_str}");
    };
    check("[Array<string>, (string, string)]", r#"["A", 7]"#, r#"["A", "7"]"#);
    check(
        "[List<Array<i64>>, Array<(string, i64)>, {a: i64}]",
        r#"[["a", "2"]]"#,
        r#"[("a", 2)]"#,
    );
    check("[Array<i64>, (i64, i64)]", "[1, true]", "[1, 1]");
}

#[test]
fn fields_changed_compares_dropped_fields_per_record_depth() {
    use crate::rep;

    let (env, _) = typed(&[], "null");
    let cast_marked = |t_str: &str, v: Value, unnamed: Unnamed| {
        let t = parsed(&env, t_str);
        let out = t.cast_with(&env, None, v, CastInput::Marked, true, unnamed).unwrap();
        format!("{}", crate::typ::TVal { env: &env, typ: &t, v: &out })
    };

    let cfg = rep::structure([
        (literal!("k"), Value::I64(2)),
        (literal!("x"), Value::I64(3)),
        (literal!("y"), Value::I64(4)),
    ]);
    let user = rep::structure([(literal!("cfg"), cfg), (literal!("id"), Value::I64(1))]);
    let v_two_deep = rep::structure([(literal!("user"), user.clone())]);
    assert_eq!(
        cast_marked(
            "[{user: {id: i64}}, {user: {id: i64, cfg: {k: i64}}}]",
            v_two_deep,
            Unnamed::Dropped
        ),
        "{user: {cfg: {k: 2}, id: 1}}"
    );

    let v_envelope =
        rep::structure([(literal!("user"), user), (literal!("ver"), Value::I64(1))]);
    assert_eq!(
        cast_marked(
            "[{ver: i64, user: {id: i64}}, {ver: i64, user: {id: i64, cfg: {k: i64}}}]",
            v_envelope.clone(),
            Unnamed::Dropped
        ),
        "{user: {cfg: {k: 2}, id: 1}, ver: 1}"
    );

    // Three levels deep: dropping `leaf` at depth 2 must lose to dropping 3 fields inside `leaf` at depth 3.
    let leaf = rep::structure([
        (literal!("a"), Value::I64(1)),
        (literal!("b"), Value::I64(2)),
        (literal!("c"), Value::I64(3)),
        (literal!("d"), Value::I64(4)),
    ]);
    let deep3 = rep::structure([(
        literal!("env"),
        rep::structure([(
            literal!("user"),
            rep::structure([(literal!("id"), Value::I64(1)), (literal!("leaf"), leaf)]),
        )]),
    )]);
    assert_eq!(
        cast_marked(
            "[{env: {user: {id: i64}}}, {env: {user: {id: i64, leaf: {a: i64}}}}]",
            deep3,
            Unnamed::Dropped
        ),
        "{env: {user: {id: 1, leaf: {a: 1}}}}"
    );

    // Randomized nested records (depths 1..4): the chosen member never drops
    // more fields at the shallowest differing record depth than another
    // `IsAFlags::Changed` member.
    let mut seed = 0x243f6a8885a308d3u64;
    let mut next = || {
        seed = seed.wrapping_mul(6364136223846793005).wrapping_add(1442695040888963407);
        (seed >> 33) as usize
    };
    fn make_nested_val(next: &mut impl FnMut() -> usize, depth: usize) -> Value {
        let mut fs: Vec<(ArcStr, Value)> = Vec::new();
        fs.push((literal!("id"), Value::I64(1)));
        let extras = 1 + (next() % 3);
        for e in 0..extras {
            fs.push((ArcStr::from(format!("x{e}")), Value::I64(e as i64)));
        }
        if depth > 0 {
            fs.push((literal!("sub"), make_nested_val(next, depth - 1)));
        }
        fs.sort_by(|a, b| a.0.cmp(&b.0));
        rep::structure(fs)
    }
    fn make_schema(
        next: &mut impl FnMut() -> usize,
        depth: usize,
        max_extras: usize,
    ) -> String {
        let mut parts = vec!["id: i64".to_string()];
        let keep_extras = next() % (max_extras + 1);
        for e in 0..keep_extras {
            parts.push(format!("x{e}: i64"));
        }
        if depth > 0 && next() % 3 != 0 {
            parts.push(format!("sub: {}", make_schema(next, depth - 1, max_extras)));
        }
        format!("{{{}}}", parts.join(", "))
    }
    fn count_dropped_by_depth(
        orig: &Value,
        read: &Value,
        depth: usize,
        out: &mut Vec<usize>,
    ) {
        if let (Some(ofs), Some(rfs)) =
            (rep::struct_fields(orig), rep::struct_fields(read))
        {
            let dropped = ofs.len() - rfs.len();
            if dropped > 0 {
                if out.len() <= depth {
                    out.resize(depth + 1, 0);
                }
                out[depth] += dropped;
            }
            for rf in rfs {
                if let Some((rn, rv)) = rep::field(rf)
                    && let Some((_, ov)) = rep::field_named(ofs, rn)
                {
                    count_dropped_by_depth(ov, rv, depth + 1, out);
                }
            }
        }
    }
    for _ in 0..1000 {
        let depth = 1 + (next() % 3);
        let v = make_nested_val(&mut next, depth);
        let m1_s = make_schema(&mut next, depth, 2);
        let m2_s = make_schema(&mut next, depth, 2);
        if m1_s == m2_s {
            continue;
        }
        let m1 = parsed(&env, &m1_s);
        let m2 = parsed(&env, &m2_s);
        let u = parsed(&env, &format!("[{m1_s}, {m2_s}]"));
        let r1 = m1.cast_with(
            &env,
            None,
            v.clone(),
            CastInput::Marked,
            true,
            Unnamed::Dropped,
        );
        let r2 = m2.cast_with(
            &env,
            None,
            v.clone(),
            CastInput::Marked,
            true,
            Unnamed::Dropped,
        );
        let ru =
            u.cast_with(&env, None, v.clone(), CastInput::Marked, true, Unnamed::Dropped);
        if let (Ok(v1), Ok(v2), Ok(vu)) = (r1, r2, ru) {
            let (mut d1, mut d2, mut du) = (Vec::new(), Vec::new(), Vec::new());
            count_dropped_by_depth(&v, &v1, 0, &mut d1);
            count_dropped_by_depth(&v, &v2, 0, &mut d2);
            count_dropped_by_depth(&v, &vu, 0, &mut du);
            let best = d1.min(d2);
            assert_eq!(du, best, "union [{m1_s}, {m2_s}] on {v:?}: got {vu:?}");
        }
    }
}

#[test]
fn strict_unmarked_union_refusal_names_unnamed_field() {
    let (env, _) = typed(&[("A", "{id: i64}"), ("B", "{name: string}")], "null");
    let doc = object(&[("id", Value::I64(1)), ("x", Value::I64(2))]);
    for input in [
        CastInput::Text { exact_floats: true },
        CastInput::Text { exact_floats: false },
        CastInput::Data,
    ] {
        for t_str in [
            "[{id: i64}, null]",
            "[A, B]",
            "[{id: i64}, {id: i64, y: string}]",
            "[{id: i64}, string]",
            "[{id: string}, {name: string}]",
        ] {
            let t = parsed(&env, t_str);
            let err = t
                .cast_with(&env, None, doc.clone(), input, true, Unnamed::Refused)
                .unwrap_err();
            let msg = format!("{err}");
            assert!(
                msg.contains("the type names no field x"),
                "{t_str} refused with: {msg}"
            );
        }
        // Best struct (fewest dropped fields) wins for reporting the field name.
        let doc3 =
            object(&[("a", Value::I64(2)), ("id", Value::I64(1)), ("x", Value::I64(3))]);
        let t = parsed(&env, "[{id: i64}, {id: i64, a: i64}]");
        let err =
            t.cast_with(&env, None, doc3, input, true, Unnamed::Refused).unwrap_err();
        let msg = format!("{err}");
        assert!(msg.contains("the type names no field x"), "got: {msg}");

        // Non-struct inputs still report "no member admits it".
        let t_opt = parsed(&env, "[{id: i64}, null]");
        for bad in [Value::I64(42), Value::Array(ValArray::default())] {
            let err = t_opt
                .cast_with(&env, None, bad, input, true, Unnamed::Refused)
                .unwrap_err();
            let msg = format!("{err}");
            assert!(msg.contains("no member admits it"), "got: {msg}");
        }
    }
}

#[test]
fn inline_generic_source_param_resolves_def_slice_once_per_allocation() {
    use crate::rep;

    let mut leaf = String::from("{");
    for i in 0..30 {
        if i > 0 {
            leaf.push_str(", ");
        }
        leaf.push_str(&format!("f{i:02}: i64"));
    }
    leaf.push('}');
    let mut big_i64 = leaf;
    for _ in 0..3 {
        big_i64 = format!("{{g0: {big_i64}, g1: {big_i64}}}");
    }
    let big_str = big_i64.replace("i64", "string");

    let (env, _) = typed(&[("Opt<'a>", "[`Some(i64), `Phantom('a), `None]")], "null");
    let src = parsed(&env, &format!("Array<Opt<{big_i64}>>"));
    let dst = parsed(
        &env,
        &format!("[Array<[`Some(string), `Phantom({big_str}), `None]>, null]"),
    );
    let xs = Value::Array(ValArray::from_iter_exact(
        (0..2000usize)
            .map(|i| rep::make_variant(literal!("Some"), [Value::I64(i as i64)])),
    ));

    super::SRC_DEF_SLICE_RESOLVES.with(|n| n.set(0));
    let res =
        dst.cast_with(&env, Some(&src), xs, CastInput::Data, true, Unnamed::Refused);
    let resolves = super::SRC_DEF_SLICE_RESOLVES.with(|n| n.get());
    assert!(res.is_ok(), "{res:?}");
    assert!(
        resolves <= 2,
        "expected DefSlice::resolve to be cached per params allocation, got {resolves}"
    );
}

#[test]
fn shared_abstract_dag_cast_is_linear_in_depth() {
    use crate::{
        BindId, SourcePosition,
        abstract_value::{self, CastHook, ValueHookDispatch, with_value_hooks},
        env::ImplDef,
        expr::Origin,
        rep,
        typ::{CoreTrait, SchemeGraph},
    };

    let (mut env, _) = typed(
        &[
            ("A", "Abstract<T>"),
            ("T", "[`Leaf(i64), `Node(A, A)]"),
            ("GA<'a>", "Abstract<'a>"),
            ("GT<'a>", "[`Leaf('a), `Node(GA<GT<'a>>, GA<GT<'a>>)]"),
            ("CA", "Abstract<CT>"),
            ("CT", "[`Leaf(i64), `Node(CA, CA)]"),
            ("U", "[`Leaf(string), `Node(U, U)]"),
        ],
        "null",
    );
    let root = ModPath::root();
    let ori = Arc::new(Origin::default());
    let pos = SourcePosition::default();
    for (name, has_param, has_to) in
        [("A", false, false), ("GA", true, false), ("CA", false, true)]
    {
        let id = AbstractId::of(&root, name);
        let (target, params) = if has_param {
            let tv = TVar::empty_named(literal!("a"));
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
        } else {
            (Type::Abstract { id, params: TypSlice::from_iter([]) }, Arc::from_iter([]))
        };
        let mut methods = imhm::Map::new();
        if has_to {
            methods = methods
                .insert(compact_str::CompactString::const_new("to_value"), BindId::new())
                .0;
        }
        env.register_impl(Arc::new(ImplDef {
            trait_id: CoreTrait::Cast.id(),
            trait_anchor: BindId::new(),
            target,
            params,
            scope: root.clone(),
            methods,
            declared: false,
            load: None,
            pos,
            ori: ori.clone(),
        }))
        .unwrap();
    }

    let hooks = ValueHookDispatch {
        state: std::ptr::null_mut(),
        eq: |_, _, _| None,
        eq_applies: |_, _| false,
        hash: |_, _| None,
        cmp: |_, _, _| None,
        cmp_applies: |_, _| false,
        fmt: |_, _| None,
        to_value: |_, g| {
            if g.name == "CA" {
                Some(CastHook::Ran(Some(g.payload.clone())))
            } else {
                Some(CastHook::Representation)
            }
        },
        from_value: |_, _, _| Some(CastHook::Representation),
        read_as_rep: |_, _| true,
    };

    let dst = parsed(&env, "U");
    let depth = 24usize;
    with_value_hooks(&hooks, || {
        // Non-generic representation abstract.
        let a_id = AbstractId::of(&root, "A");
        let mut v = rep::make_variant(literal!("Leaf"), [Value::I64(1)]);
        for _ in 0..depth {
            let l = abstract_value::wrap(
                a_id,
                literal!("A"),
                TypSlice::from_iter([]),
                v.clone(),
            );
            let r = abstract_value::wrap(a_id, literal!("A"), TypSlice::from_iter([]), v);
            v = rep::make_variant(literal!("Node"), [l, r]);
        }
        let src_t = parsed(&env, "T");
        super::CAST_MEMBERS.with(|n| n.set(0));
        let res =
            dst.cast_with(&env, Some(&src_t), v, CastInput::Data, true, Unnamed::Refused);
        let steps = super::CAST_MEMBERS.with(|n| n.get());
        assert!(res.is_ok(), "non-generic: {res:?}");
        assert!(steps <= 4 * depth, "non-generic depth {depth} took {steps} steps");

        // Generic representation abstract.
        let ga_id = AbstractId::of(&root, "GA");
        let gt_i64 = parsed(&env, "GT<i64>");
        let mut vg = rep::make_variant(literal!("Leaf"), [Value::I64(1)]);
        for _ in 0..depth {
            let l = abstract_value::wrap(
                ga_id,
                literal!("GA"),
                TypSlice::from_iter([gt_i64.clone()]),
                vg.clone(),
            );
            let r = abstract_value::wrap(
                ga_id,
                literal!("GA"),
                TypSlice::from_iter([gt_i64.clone()]),
                vg,
            );
            vg = rep::make_variant(literal!("Node"), [l, r]);
        }
        super::CAST_MEMBERS.with(|n| n.set(0));
        let res = dst.cast_with(
            &env,
            Some(&gt_i64),
            vg,
            CastInput::Data,
            true,
            Unnamed::Refused,
        );
        let steps = super::CAST_MEMBERS.with(|n| n.get());
        assert!(res.is_ok(), "generic: {res:?}");
        assert!(steps <= 4 * depth, "generic depth {depth} took {steps} steps");

        // Custom to_value returning shared payload.
        let ca_id = AbstractId::of(&root, "CA");
        let mut vc = rep::make_variant(literal!("Leaf"), [Value::I64(1)]);
        for _ in 0..depth {
            let l = abstract_value::wrap(
                ca_id,
                literal!("CA"),
                TypSlice::from_iter([]),
                vc.clone(),
            );
            let r =
                abstract_value::wrap(ca_id, literal!("CA"), TypSlice::from_iter([]), vc);
            vc = rep::make_variant(literal!("Node"), [l, r]);
        }
        let src_ct = parsed(&env, "CT");
        super::CAST_MEMBERS.with(|n| n.set(0));
        let res = dst.cast_with(
            &env,
            Some(&src_ct),
            vc,
            CastInput::Data,
            true,
            Unnamed::Refused,
        );
        let steps = super::CAST_MEMBERS.with(|n| n.get());
        assert!(res.is_ok(), "custom to_value: {res:?}");
        assert!(steps <= 4 * depth, "custom to_value depth {depth} took {steps} steps");
    });
}

#[test]
fn holds_memo_linear_on_shared_dags_and_distinguishes_fn_producer_params() {
    use super::{HOLDS_STEPS, HoldsMemo};

    let (env, _) =
        typed(&[("H<'a>", "fn() -> 'a"), ("Box<'a>", "Abstract<fn() -> 'a>")], "null");

    // Depth-60 shared pair DAG holding a non-fn-producing callback and i64.
    let cb = parsed(&env, "fn(i64) -> i64");
    let int = Type::Primitive(Typ::I64.into());
    let mut links = Vec::with_capacity(61);
    let mut cur = Type::Tuple(TypSlice::from_iter([cb.clone(), int.clone()]));
    links.push(cur.clone());
    for _ in 0..60 {
        cur = Type::Tuple(TypSlice::from_iter([cur.clone(), cur]));
        links.push(cur.clone());
    }

    HOLDS_STEPS.with(|n| n.set(0));
    let mut prod_memo = HoldsMemo::new();
    let mut fn_memo = HoldsMemo::new();
    for t in &links {
        assert!(!t.may_hold_fn_producer_in(&env, &mut prod_memo, &mut fn_memo));
    }
    let prod_steps = HOLDS_STEPS.with(|n| n.get());
    assert!(
        prod_steps <= 400,
        "may_hold_fn_producer_in over 61 shared DAG links took {prod_steps} steps"
    );

    HOLDS_STEPS.with(|n| n.set(0));
    let mut ref_memo = HoldsMemo::new();
    for t in &links {
        assert!(!t.may_hold_ref_in(&env, &mut ref_memo));
    }
    let ref_steps = HOLDS_STEPS.with(|n| n.get());
    assert!(
        ref_steps <= 400,
        "may_hold_ref_in over 61 shared DAG links took {ref_steps} steps"
    );

    // Shared data DAG over 61 links: shared HoldsMemo keeps may_hold_fn_in linear.
    let mut data_links = Vec::with_capacity(61);
    let mut dcur = int.clone();
    data_links.push(dcur.clone());
    for _ in 0..60 {
        dcur = Type::Tuple(TypSlice::from_iter([dcur.clone(), dcur]));
        data_links.push(dcur.clone());
    }
    HOLDS_STEPS.with(|n| n.set(0));
    let mut data_fn_memo = HoldsMemo::new();
    for t in &data_links {
        assert!(!t.may_hold_fn_in(&env, &mut data_fn_memo));
    }
    let fn_steps = HOLDS_STEPS.with(|n| n.get());
    assert!(
        fn_steps <= 250,
        "may_hold_fn_in over 61 shared data DAG links took {fn_steps} steps"
    );

    // Parameterized Ref / Abstract promoting fn(i64)->i64 to a fn producer must
    // not collide in Verdicts::known with i64 under either query order.
    let h_int = parsed(&env, "H<i64>");
    let h_fn = parsed(&env, "H<fn(i64) -> i64>");
    let b_int = parsed(&env, "Box<i64>");
    let b_fn = parsed(&env, "Box<fn(i64) -> i64>");
    for (a, a_exp, b, b_exp) in [
        (&h_int, false, &h_fn, true),
        (&h_fn, true, &h_int, false),
        (&b_int, false, &b_fn, true),
        (&b_fn, true, &b_int, false),
    ] {
        let mut p = HoldsMemo::new();
        let mut f = HoldsMemo::new();
        assert_eq!(a.may_hold_fn_producer_in(&env, &mut p, &mut f), a_exp);
        assert_eq!(b.may_hold_fn_producer_in(&env, &mut p, &mut f), b_exp);
    }

    // may_hold_ref_in inspects only Fn::rtype, not Fn::args.
    let mut rm = HoldsMemo::new();
    assert!(!parsed(&env, "fn(&mut i64) -> i64").may_hold_ref_in(&env, &mut rm));
    assert!(parsed(&env, "fn(i64) -> &mut i64").may_hold_ref_in(&env, &mut rm));
}

#[test]
fn rev1231_09_unmarked_union_order_keeps_documented_steps() {
    use crate::{
        BindId, SourcePosition,
        abstract_value::{CastHook, ValueHookDispatch, with_value_hooks},
        env::ImplDef,
        expr::{ModPath, Origin},
        typ::{AbstractId, CoreTrait},
    };
    use netidx_value::ValArray;
    use triomphe::Arc;

    let (mut env, _) = typed(
        &[
            ("P", "Abstract<i64>"),
            ("Tp", "Abstract<(i64, i64)>"),
            ("V1", "{id: u32, name: string}"),
            ("V2", "{id: i64, name: string, note: [string, null]}"),
        ],
        "null",
    );
    let root = ModPath::root();
    let ori = Arc::new(Origin::default());
    let pos = SourcePosition::default();
    for name in ["P", "Tp"] {
        let id = AbstractId::of(&root, name);
        env.register_impl(Arc::new(ImplDef {
            trait_id: CoreTrait::Cast.id(),
            trait_anchor: BindId::new(),
            target: Type::Abstract { id, params: crate::TypSlice::from_iter([]) },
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
    let arr = |xs: Vec<Value>| Value::Array(ValArray::from_iter(xs));
    let cast_str = |env: &Env, t_str: &str, v: Value| {
        let t = parsed(env, t_str);
        let out = t.cast_value(env, v);
        format!("{}", crate::typ::TVal { env, typ: &t, v: &out })
    };
    with_value_hooks(&hooks, || {
        // 1: exact struct before filling struct despite numeric width
        let d = arr(vec![
            arr(vec![Value::String(literal!("id")), Value::I64(5)]),
            arr(vec![Value::String(literal!("name")), Value::String(literal!("x"))]),
        ]);
        assert_eq!(cast_str(&env, "[V1, V2]", d), "{id: u32:5, name: \"x\"}");
        // 2: tuple of exact arity before array of abstracts
        let t = arr(vec![Value::I64(7), Value::I64(7), Value::I64(1)]);
        assert_eq!(cast_str(&env, "[(i64, u8, u8), Array<P>]", t), "(7, u8:7, u8:1)");
        // 3: Data tuple before Loose tuple
        let u = arr(vec![Value::I64(2), Value::I64(1)]);
        assert_eq!(cast_str(&env, "[(i64, u8), (P, i64)]", u), "(2, u8:1)");
        // 4: converting Array<string> before List<i64> (as_other != crossed)
        let s = arr(vec![Value::String(literal!("7")), Value::I64(2)]);
        assert_eq!(cast_str(&env, "[Array<string>, List<i64>]", s), "[\"7\", \"2\"]");
        // 5: canonical order within Loose (Tp before Array<P>)
        let w = arr(vec![Value::I64(1000), Value::I64(0)]);
        assert_eq!(cast_str(&env, "[Tp, Array<P>]", w), "Tp((1000, 0))");
        // 6: statically typed Array<i64> prefers List<i64> over converting Array<string>
        let src_arr = parsed(&env, "Array<i64>");
        let list_union = parsed(&env, "[List<i64>, Array<string>]");
        let xs = arr(vec![Value::I64(1), Value::I64(2)]);
        let out = list_union
            .cast_with(&env, Some(&src_arr), xs, CastInput::Data, true, Unnamed::Dropped)
            .expect("cast [1, 2] to [List<i64>, Array<string>]");
        assert_eq!(
            format!("{}", crate::typ::TVal { env: &env, typ: &list_union, v: &out }),
            "[<1, 2>]"
        );
    });
}

#[test]
fn rev1231_12_depth_counts_fixed_size_and_linear_on_deep_chains() {
    use super::shape::{DepthCounts, FieldsChanged};
    use crate::rep;

    // DepthCounts and FieldsChanged must be fixed-size Copy values with no heap buffer.
    assert!(std::mem::size_of::<DepthCounts>() <= 64);
    assert!(std::mem::size_of::<FieldsChanged>() <= 128);

    // A 3,000-deep marked record chain dropping field `x` casts linearly to New
    // without quadratic memory growth in `fields_changed`.
    let (env, _) = typed(&[("New", "{next: [New, null], v: i64}")], "null");
    let target = parsed(&env, "[New, null]");
    let mut cur = Value::Null;
    for i in 0..3000i64 {
        cur = rep::structure([
            (literal!("next"), cur),
            (literal!("v"), Value::I64(i)),
            (literal!("x"), Value::I64(i)),
        ]);
    }
    let out = target
        .cast_with(&env, None, cur, CastInput::Marked, true, Unnamed::Dropped)
        .expect("deep chain cast");
    let fields = rep::struct_fields(&out).expect("New struct");
    assert_eq!(rep::field_named(fields, "v").map(|(_, v)| v), Some(&Value::I64(2999)));
    assert!(rep::field_named(fields, "x").is_none());
}
