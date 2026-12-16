use super::{Meets, bodies_embed, covariant_in, held_at_every, meets};
use crate::{env::Env, typ::Type};
use arcstr::ArcStr;

fn of(defs: &[(&str, &str)], name: &str) -> Vec<Meets> {
    let (env, t) = Env::typed_at_root(defs, name).expect("defined");
    let Type::Ref(tr) = &t else { panic!("{name} is no name") };
    let def = tr.resolve_peek(&env).expect("resolved");
    meets(&env, &def).expect("known").to_vec()
}

const CO: Meets = Meets::COVARIANT;
const CONTRA: Meets = Meets(Meets::HELD_SWAPPED);
const UNUSED: Meets = Meets::UNUSED;

#[test]
fn a_parameter_is_met_as_its_positions_are() {
    let one = |body: &str| of(&[("T<'a>", body)], "T<i64>")[0];
    assert_eq!(one("[`Leaf('a), `Node(Array<T<'a>>)]"), CO);
    assert_eq!(one("{v: 'a, next: [T<'a>, null]}"), CO);
    assert_eq!(one("[`Nil, `Cons(fn(x: 'a) -> i64, T<'a>)]"), CONTRA);
    assert_eq!(one("fn(k: fn(x: 'a) -> i64) -> i64"), CO);
    assert_eq!(one("[`N, `C(T<'a>)]"), UNUSED);
    assert_eq!(one("(fn(x: 'a) -> i64, 'a)"), Meets(Meets::HOLDS | Meets::HELD_SWAPPED));
    assert_eq!(one("&mut 'a"), Meets(Meets::HOLDS | Meets::HELD));
    assert_eq!(
        one("fn(r: &mut 'a) -> i64"),
        Meets(Meets::HELD_SWAPPED | Meets::HOLDS_SWAPPED)
    );
    assert_eq!(one("Map<'a, Array<'a>>"), CO);
}

// What every instance's payload fits: a parameter read at its type, a
// writable reference over one read-only, a function's parameter over
// one ⊥, a part inside an abstract type `Any`; a definition that
// only reads its parameter keeps its name.
#[test]
fn a_type_held_at_every_instance() {
    let defs = [
        ("G<'t>", "fn(x: i64) -> 't"),
        ("F<'t>", "fn(x: 't) -> i64"),
        ("B<'t>", "Abstract<'t>"),
        ("R<'t>", "[`N, `C(&mut 't, R<'t>)]"),
    ];
    let view = |body: &str| {
        let (env, t) = Env::typed_at_root(&defs, body).expect("defined");
        let at = [(ArcStr::from("a"), Type::Any)].into_iter().collect();
        held_at_every(&env, &t, &at).to_string()
    };
    assert_eq!(view("(i64, 'a)"), "(i64, Any)");
    assert_eq!(view("&mut 'a"), "&Any");
    assert_eq!(view("&mut i64"), "&mut i64");
    assert_eq!(view("(G<'a>, &'a)"), "(G<Any>, &Any)");
    assert_eq!(view("F<'a>"), "fn(x: _) -> i64");
    assert_eq!(
        view("fn(k: fn(x: 'a) -> i64) -> Array<'a>"),
        "fn(k: fn(x: Any) -> i64) -> Array<Any>"
    );
    assert_eq!(view("fn(r: &mut 'a) -> i64"), "fn(r: _) -> i64");
    assert_eq!(view("{b: B<'a>, n: i64}"), "{ b: Any, n: i64 }");
    assert_eq!(view("R<'a>"), "[`C(&Any, Any), `N]");
}

#[test]
fn a_union_with_a_choice_is_left_to_the_walk() {
    let one = |body: &str| of(&[("T<'a>", body)], "T<i64>")[0];
    assert!(one("['a, null]").walk());
    assert!(one("[Array<'a>, Array<i64>]").walk());
    assert_eq!(one("[`A('a), `A('a, i64)]"), CO);
    assert!(one("[`A('a), `B(['a, null])]").walk());
    assert_eq!(one("[('a, i64), ('a, i64, i64), i64]"), CO);
    assert_eq!(one("[{a: 'a}, {b: 'a}]"), CO);
    assert_eq!(one("[Array<i64>, array, `A('a)]"), CO);
}

#[test]
fn a_parameter_only_the_recursion_passes_on_is_unused() {
    let defs = [(
        "D<'a0, 'a1, 'a2>",
        "[Error<D<'a1, 'a2, 'a0>>, Error<D<'a1, 'a0, 'a2>>, `Y(D<'a1, 'a2, 'a0>)]",
    )];
    assert_eq!(of(&defs, "D<i64, i64, i64>"), [UNUSED; 3]);
    let defs = [("D<'a0, 'a1>", "[Error<D<'a1, 'a0>>, Error<D<'a0, 'a0>>, `P('a0)]")];
    let d = of(&defs, "D<i64, i64>");
    assert!(d[0].walk() && d[1].walk());
    let defs = [("D<'a0, 'a1>", "[Error<D<'a0, 'a1>>, Error<D<'a0, 'a0>>, `P('a0)]")];
    let d = of(&defs, "D<i64, i64>");
    assert!(d[0].walk());
    assert_eq!(d[1], UNUSED);
}

#[test]
fn a_permuting_recursion_meets_every_parameter() {
    let defs = [(
        "D<'a0, 'a1, 'a2>",
        "[`N, `X(fn(x: 'a0) -> i64, D<'a1, 'a0, 'a2>), `Y(D<'a1, 'a2, 'a0>)]",
    )];
    assert_eq!(of(&defs, "D<i64, i64, i64>"), [CONTRA; 3]);
    let defs = [("D<'a0, 'a1>", "[`R(D<'a1, 'a0>), `U('a0)]")];
    assert_eq!(of(&defs, "D<i64, i64>"), [CO; 2]);
}

#[test]
fn an_application_is_met_through_its_definition() {
    let defs = [
        ("T<'p>", "[`Nil, `Cons(fn(x: 'p) -> i64, T<'p>)]"),
        ("W<'p>", "(T<'p>, fn(k: T<'p>) -> i64)"),
    ];
    assert_eq!(of(&defs, "W<i64>"), [Meets(Meets::HELD_SWAPPED | Meets::HOLDS)]);
    let defs = [
        ("A<'p>", "[`Nil, `A(fn(x: 'p) -> i64, B<'p>)]"),
        ("B<'p>", "[`Nil, `B(A<'p>)]"),
    ];
    assert_eq!(of(&defs, "B<i64>"), [CONTRA]);
    assert_eq!(of(&defs, "A<i64>"), [CONTRA]);
}

#[test]
fn an_alias_left_to_the_walk_is_looked_through() {
    let defs = [("O<'t>", "['t, null]"), ("W<'a>", "{v: 'a, next: O<W<'a>>}")];
    assert_eq!(of(&defs, "W<i64>"), [CO]);
    assert!(of(&defs, "O<i64>")[0].walk());
    let defs = [("O<'t>", "['t, null]"), ("W<'a>", "{v: O<'a>, next: O<W<'a>>}")];
    assert!(of(&defs, "W<i64>")[0].walk());
    let defs = [("O<'t>", "['t, null]"), ("L<'a>", "[`Cons('a, L<'a>), O<i64>]")];
    assert_eq!(of(&defs, "L<i64>"), [CO]);
    let defs =
        [("O<'t>", "['t, null]"), ("L<'a>", "[`Cons('a, L<'a>), O<`Cons(i64, 'a)>]")];
    assert!(of(&defs, "L<i64>")[0].walk());
}

#[test]
fn a_body_is_covariant_where_each_parameter_is() {
    let co = |defs: &[(&str, &str)]| {
        let (env, t) = Env::typed_at_root(defs, "T<i64>").expect("defined");
        let Type::Ref(tr) = &t else { panic!("T is no name") };
        let def = tr.resolve_peek(&env).expect("resolved");
        let formals: Vec<arcstr::ArcStr> =
            def.params().iter().map(|(tv, _)| tv.name.clone()).collect();
        covariant_in(&env, def.typ(), &formals)
    };
    assert!(co(&[("T<'a>", "&'a")]));
    assert!(co(&[("T<'a>", "fn(k: fn(x: 'a) -> i64) -> 'a")]));
    assert!(co(&[("T<'a>", "[`N, `C('a, T<'a>)]")]));
    assert!(co(&[("O<'t>", "['t, null]"), ("T<'a>", "O<Array<'a>>")]));
    assert!(co(&[("T<'a>", "(i64, fn(x: i64) -> 'a)")]));
    assert!(!co(&[("T<'a>", "&mut 'a")]));
    assert!(!co(&[("T<'a>", "{v: i64, g: fn(x: 'a) -> i64}")]));
    assert!(!co(&[("F<'t>", "fn(x: 't) -> i64"), ("T<'a>", "[F<'a>, null]")]));
    assert!(!co(&[("O<'t>", "['t, null]"), ("T<'a>", "O<&mut 'a>")]));
    assert!(!co(&[("T<'a>", "[`N, `C(fn(x: 'a) -> i64, T<'a>)]")]));
    assert!(!co(&[("V<'a>", "Abstract<'a>"), ("T<'a>", "V<'a>")]));
}

#[test]
fn bodies_embed_handles_equal_and_disjoint_subset_bodies() {
    let embeds = |defs: &[(&str, &str)], sub: &str, sup: &str| {
        let pair = format!("({sub}, {sup})");
        let (env, t) = Env::typed_at_root(defs, &pair).expect("pair");
        let Type::Tuple(ts) = &t else { panic!("tuple") };
        let (Type::Ref(ra), Type::Ref(rb)) = (&ts[0], &ts[1]) else { panic!("refs") };
        let da = ra.resolve_peek(&env).expect("da");
        let db = rb.resolve_peek(&env).expect("db");
        bodies_embed(&env, &da, &db)
    };
    let same = [
        ("F<'a0, 'a1>", "[`N, `X(fn(x: 'a0) -> i64, F<'a1, 'a0>)]"),
        ("D<'b0, 'b1>", "[`N, `X(fn(x: 'b0) -> i64, D<'b1, 'b0>)]"),
    ];
    assert!(embeds(&same, "F<i64, i64>", "D<i64, i64>"));
    assert!(embeds(&same, "D<i64, i64>", "F<i64, i64>"));
    let wider = [
        ("F<'a0, 'a1>", "[`N, `X(fn(x: 'a0) -> i64, F<'a1, 'a0>)]"),
        ("D<'b0, 'b1>", "[`N, `Z, `X(fn(x: 'b0) -> i64, D<'b1, 'b0>)]"),
    ];
    assert!(embeds(&wider, "F<i64, i64>", "D<i64, i64>"));
    assert!(!embeds(&wider, "D<i64, i64>", "F<i64, i64>"));
    // Overlapping extra tag in sup must NOT embed (would miss alternative match).
    let overlap = [("F<'a>", "[`A('a)]"), ("D<'b>", "[`A('b), `A(i64)]")];
    assert!(!embeds(&overlap, "F<i64>", "D<string>"));
    let divergent = [
        ("F<'a0, 'a1, 'a2>", "[`N, `X(fn(x: 'a0) -> i64, F<'a1, 'a0, 'a2>)]"),
        ("D<'b0, 'b1, 'b2>", "[`N, `X(fn(x: 'b0) -> i64, D<'b2, 'b1, 'b0>)]"),
    ];
    assert!(!embeds(&divergent, "F<i64, i64, i64>", "D<i64, i64, i64>"));
    let contra_same = [
        ("F<'a>", "[`N, `C(fn(x: F<'a>) -> i64)]"),
        ("D<'b>", "[`N, `C(fn(x: D<'b>) -> i64)]"),
    ];
    assert!(embeds(&contra_same, "F<i64>", "D<i64>"));
    let contra_wider = [
        ("F<'a>", "[`N, `C(fn(x: F<'a>) -> i64)]"),
        ("D<'b>", "[`N, `Z, `C(fn(x: D<'b>) -> i64)]"),
    ];
    assert!(!embeds(&contra_wider, "F<i64>", "D<i64>"));
    let mut_wider =
        [("F<'a>", "[`N, `C(&mut F<'a>)]"), ("D<'b>", "[`N, `Z, `C(&mut D<'b>)]")];
    assert!(!embeds(&mut_wider, "F<i64>", "D<i64>"));
    let neg_wider = [
        ("Neg<'t>", "fn(x: 't) -> i64"),
        ("F<'a>", "[`N, `C(Neg<F<'a>>)]"),
        ("D<'b>", "[`N, `Z, `C(Neg<D<'b>>)]"),
    ];
    assert!(!embeds(&neg_wider, "F<i64>", "D<i64>"));
    let abs_wider = [
        ("V<'t>", "Abstract<'t>"),
        ("F<'a>", "[`N, `C(V<F<'a>>)]"),
        ("D<'b>", "[`N, `Z, `C(V<D<'b>>)]"),
    ];
    assert!(!embeds(&abs_wider, "F<i64>", "D<i64>"));
    let double_neg_wider = [
        ("F<'a>", "[`N, `C(fn(k: fn(x: F<'a>) -> i64) -> i64)]"),
        ("D<'b>", "[`N, `Z, `C(fn(k: fn(x: D<'b>) -> i64) -> i64)]"),
    ];
    assert!(embeds(&double_neg_wider, "F<i64>", "D<i64>"));
}

#[test]
fn fn_labeled_defaults_record_covariant_and_invariant_variance() {
    let co = |defs: &[(&str, &str)]| {
        let (env, t) = Env::typed_at_root(defs, "T<i64>").expect("defined");
        let Type::Ref(tr) = &t else { panic!("T is no name") };
        let def = tr.resolve_peek(&env).expect("resolved");
        let formals: Vec<arcstr::ArcStr> =
            def.params().iter().map(|(tv, _)| tv.name.clone()).collect();
        covariant_in(&env, def.typ(), &formals)
    };
    let inv = Meets(Meets::HOLDS | Meets::HELD_SWAPPED);
    // Optional label with implicit `DefaultType::Param` is invariant.
    assert_eq!(of(&[("F<'a>", "fn(?#x: 'a) -> i64")], "F<i64>"), [inv]);
    assert!(!co(&[("T<'a>", "fn(?#x: 'a) -> i64")]));
    // Optional label with explicit `DefaultType::Of` is covariant in the
    // default and contravariant in the parameter.
    assert_eq!(of(&[("G<'a>", "fn(?#x: [i64, string] = 'a) -> i64")], "G<i64>"), [CO]);
    assert!(co(&[("T<'a>", "fn(?#x: [i64, string] = 'a) -> i64")]));
    assert_eq!(
        of(&[("H<'a>", "fn(?#x: [i64, string] = fn(y: 'a) -> i64) -> i64")], "H<i64>"),
        [CONTRA]
    );
    assert!(!co(&[("T<'a>", "fn(?#x: [i64, string] = fn(y: 'a) -> i64) -> i64")]));
    assert_eq!(
        of(&[("K<'a, 'b>", "fn(?#x: Array<'a> = 'b) -> i64")], "K<i64, i64>"),
        [CONTRA, CO]
    );
    // Nested under a contravariant argument flips the default's variance.
    assert_eq!(
        of(&[("N<'a>", "fn(cb: fn(?#x: [i64, string] = 'a) -> i64) -> i64")], "N<i64>",),
        [CONTRA]
    );
    assert!(!co(&[("T<'a>", "fn(cb: fn(?#x: [i64, string] = 'a) -> i64) -> i64",)]));
}
