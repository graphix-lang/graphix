use super::UNION_STEPS;
use crate::{
    env::Env,
    typ::{CoreTrait, Type},
};

fn implies_display(defs: &[(String, String)], t: &str) -> (bool, usize) {
    let defs: Vec<(&str, &str)> = defs.iter().map(|(n, b)| (&**n, &**b)).collect();
    let (env, t): (Env, Type) = Env::typed_at_root(&defs, t).unwrap();
    UNION_STEPS.with(|n| n.set(0));
    let holds = t.bound_implies_trait(&env, CoreTrait::Display.id()).unwrap();
    (holds, UNION_STEPS.with(|n| n.get()))
}

/// Aliases that each name the one below twice are 2^n paths to `A0`: each
/// is asked once as a part and once whole.
#[test]
fn a_bound_of_doubling_aliases_is_asked_in_linear_steps() {
    for (leaf, body, holds) in [
        ("{x: 'x}", "(B<'x>, B<'x>)", true),
        ("{x: 'x}", "{l: Array<B<'x>>, r: `T(B<'x>, B<'x>)}", true),
        ("[`N, `C('x)]", "(i64, B<'x>)", true),
        ("[`N, `C('x)]", "(B<'x>, B<'x>)", false),
        ("['x, Array<'x>]", "(B<'x>, B<'x>)", false),
    ] {
        let run = |n: usize| {
            let mut defs = vec![("A0<'x>".to_string(), leaf.to_string())];
            defs.extend((1..=n).map(|i| {
                (format!("A{i}<'x>"), body.replace("B<", &format!("A{}<", i - 1)))
            }));
            let (ans, steps) = implies_display(&defs, &format!("A{n}<i64>"));
            assert_eq!(ans, holds, "{leaf} under {body} at {n}");
            steps
        };
        let (few, some, many) = (run(5), run(10), run(20));
        assert!(few <= some, "{leaf} under {body}: {few} {some}");
        assert_eq!(many - some, 2 * (some - few), "{leaf} under {body}: {few} {some}");
    }
}

/// A recursive type comes back to itself, as itself or in a union, and has no
/// answer but `Display`; one definition inside another's argument is no
/// recursion.
#[test]
fn a_bound_of_a_recursive_type_is_asked_once() {
    let defs = |ds: &[(&str, &str)]| -> Vec<(String, String)> {
        ds.iter().map(|(n, b)| (n.to_string(), b.to_string())).collect()
    };
    for (def, holds) in [
        ("{v: i64, next: [T, null]}", false),
        ("[`Nil, `Cons(i64, T)]", false),
        ("(i64, Array<T>)", false),
        ("Two<Two<i64>>", true),
        ("Array<Two<Array<Two<i64>>>>", true),
    ] {
        let (ans, steps) =
            implies_display(&defs(&[("Two<'x>", "('x, 'x)"), ("T", def)]), "T");
        assert_eq!(ans, holds, "{def}");
        assert!(steps < 20, "{def}: {steps}");
    }
}

#[test]
fn display_holds_rejects_aliased_crossing_union_and_unbounded_nested_rigid() {
    use crate::typ::{Bound, RigidRef, tvar::Level};
    use arcstr::literal;

    let (env, aliased_crossing): (Env, Type) =
        Env::typed_at_root(&[("U", "[Array<i64>, Array<string>]")], "U").unwrap();
    assert!(
        !Type::trait_holds(CoreTrait::Display.id(), &env, &aliased_crossing).unwrap()
    );

    let (env, aliased_valid): (Env, Type) =
        Env::typed_at_root(&[("U", "[i64, string]")], "U").unwrap();
    assert!(Type::trait_holds(CoreTrait::Display.id(), &env, &aliased_valid).unwrap());

    let any_rigid = Type::Rigid(RigidRef::single(
        literal!("q"),
        [Type::Any],
        [],
        Level::TOP,
        true,
        0,
    ));
    let nested_any = Type::Set(crate::TypSlice::from_iter([
        Type::Tuple(crate::TypSlice::from_iter([
            any_rigid,
            Type::Primitive(netidx_value::Typ::I64.into()),
        ])),
        Type::Primitive(netidx_value::Typ::Null.into()),
    ]));
    assert!(!Type::trait_holds(CoreTrait::Display.id(), &env, &nested_any).unwrap());

    let concrete_rigid = Type::Rigid(RigidRef::single(
        literal!("q"),
        [Type::Bound(Bound::Concrete)],
        [],
        Level::TOP,
        true,
        0,
    ));
    let nested_concrete = Type::Set(crate::TypSlice::from_iter([
        Type::Tuple(crate::TypSlice::from_iter([
            concrete_rigid,
            Type::Primitive(netidx_value::Typ::I64.into()),
        ])),
        Type::Primitive(netidx_value::Typ::Null.into()),
    ]));
    assert!(Type::trait_holds(CoreTrait::Display.id(), &env, &nested_concrete).unwrap());

    let one_number_rigid = Type::Rigid(RigidRef::single(
        literal!("q"),
        [Type::Bound(Bound::OneNumber)],
        [],
        Level::TOP,
        true,
        0,
    ));
    let nested_one_number = Type::Set(crate::TypSlice::from_iter([
        Type::Tuple(crate::TypSlice::from_iter([
            one_number_rigid,
            Type::Primitive(netidx_value::Typ::I64.into()),
        ])),
        Type::Primitive(netidx_value::Typ::Null.into()),
    ]));
    assert!(
        !Type::trait_holds(CoreTrait::Display.id(), &env, &nested_one_number).unwrap()
    );

    let no_fun_rigid = Type::Rigid(RigidRef::single(
        literal!("q"),
        [Type::Bound(Bound::NoFun)],
        [],
        Level::TOP,
        true,
        0,
    ));
    let nested_no_fun = Type::Set(crate::TypSlice::from_iter([
        Type::Tuple(crate::TypSlice::from_iter([
            no_fun_rigid,
            Type::Primitive(netidx_value::Typ::I64.into()),
        ])),
        Type::Primitive(netidx_value::Typ::Null.into()),
    ]));
    assert!(Type::trait_holds(CoreTrait::Display.id(), &env, &nested_no_fun).unwrap());

    let (env_fn, bad_ref): (Env, Type) =
        Env::typed_at_root(&[("Bad", "fn(x: i64) -> i64")], "Bad").unwrap();
    let multi_bad_rigid = Type::Rigid(RigidRef::single(
        literal!("q"),
        [
            Type::Tuple(crate::TypSlice::from_iter([
                bad_ref.clone(),
                Type::Primitive(netidx_value::Typ::I64.into()),
            ])),
            bad_ref,
        ],
        [],
        Level::TOP,
        true,
        0,
    ));
    let nested_multi_bad = Type::Set(crate::TypSlice::from_iter([
        Type::Tuple(crate::TypSlice::from_iter([
            multi_bad_rigid,
            Type::Primitive(netidx_value::Typ::I64.into()),
        ])),
        Type::Primitive(netidx_value::Typ::Null.into()),
    ]));
    assert!(
        !Type::trait_holds(CoreTrait::Display.id(), &env_fn, &nested_multi_bad).unwrap()
    );

    let data_rigid = Type::Rigid(RigidRef::single(
        literal!("q"),
        [Type::Bound(Bound::Data)],
        [],
        Level::TOP,
        true,
        0,
    ));
    let nested_data = Type::Set(crate::TypSlice::from_iter([
        Type::Tuple(crate::TypSlice::from_iter([
            data_rigid,
            Type::Primitive(netidx_value::Typ::I64.into()),
        ])),
        Type::Primitive(netidx_value::Typ::Null.into()),
    ]));
    assert!(Type::trait_holds(CoreTrait::Display.id(), &env, &nested_data).unwrap());
}

#[test]
fn no_fun_bound_excludes_functions_and_admits_non_cast_abstracts() {
    use crate::typ::{Bound, RigidRef, tvar::Level};
    use arcstr::literal;

    let (env, _) = Env::typed_at_root(
        &[
            ("C", "Abstract<i64>"),
            ("H", "Abstract<fn(x: i64) -> i64>"),
            ("Bx<'a>", "Abstract<'a>"),
            ("Tree", "{v: i64, next: [Tree, null]}"),
            ("FnTree", "{f: fn(x: i64) -> i64, next: [FnTree, null]}"),
        ],
        "null",
    )
    .unwrap();
    let no_fun = Type::Bound(Bound::NoFun);
    for ok in ["i64", "Array<i64>", "C", "H", "Bx<i64>", "Tree", "[C, null]"] {
        let t = crate::expr::parser::parse_type(ok).unwrap();
        assert!(no_fun.contains(&env, &t).unwrap(), "expected NoFun to contain {ok}");
    }
    for bad in [
        "fn(x: i64) -> i64",
        "Array<fn(x: i64) -> i64>",
        "Bx<fn(x: i64) -> i64>",
        "Any",
        "FnTree",
        "[i64, fn(x: i64) -> i64]",
    ] {
        let t = crate::expr::parser::parse_type(bad).unwrap();
        assert!(!no_fun.contains(&env, &t).unwrap(), "expected NoFun to reject {bad}");
    }
    for b in [
        Bound::NoFun,
        Bound::Data,
        Bound::Concrete,
        Bound::PackData,
        Bound::JsonData,
        Bound::TomlData,
    ] {
        let r = Type::Rigid(RigidRef::single(
            literal!("a"),
            [Type::Bound(b)],
            [],
            Level::TOP,
            true,
            0,
        ));
        assert!(r.implies(&env, &no_fun).unwrap(), "expected {b:?} to imply NoFun");
    }
    for b in [Bound::OneNumber, Bound::Discernible, Bound::Ordered, Bound::NoError] {
        let r = Type::Rigid(RigidRef::single(
            literal!("a"),
            [Type::Bound(b)],
            [],
            Level::TOP,
            true,
            0,
        ));
        assert!(!r.implies(&env, &no_fun).unwrap(), "expected {b:?} not to imply NoFun");
    }
}

#[test]
fn dispatch_arms_drops_uninhabited_members() {
    use crate::expr::WrittenAt;
    use arcstr::literal;

    let (env, _) = Env::typed_at_root(&[], "null").unwrap();
    let some_bot = Type::Variant(
        literal!("Some"),
        crate::TypSlice::from_iter([Type::Bottom]),
        WrittenAt::NOWHERE,
    );
    let none = Type::Variant(
        literal!("None"),
        crate::TypSlice::from_iter([]),
        WrittenAt::NOWHERE,
    );
    let opt_bot = Type::Set(crate::TypSlice::from_iter([some_bot.clone(), none.clone()]));
    let arms = Type::dispatch_arms_of(&env, CoreTrait::Display.id(), &opt_bot).unwrap();
    assert_eq!(arms.as_slice(), &[none]);

    let tup_bot = Type::Tuple(crate::TypSlice::from_iter([
        Type::Bottom,
        Type::Primitive(netidx_value::Typ::I64.into()),
    ]));
    let all_empty = Type::Set(crate::TypSlice::from_iter([some_bot, tup_bot]));
    let arms = Type::dispatch_arms_of(&env, CoreTrait::Display.id(), &all_empty).unwrap();
    assert!(arms.is_empty(), "expected no arms, got {arms:?}");

    let (env, bx_arr_bot) =
        Env::typed_at_root(&[("Bx<'z>", "Abstract<'z>")], "[Bx<Array<_>>, null]")
            .unwrap();
    let arms =
        Type::dispatch_arms_of(&env, CoreTrait::Display.id(), &bx_arr_bot).unwrap();
    assert_eq!(arms.len(), 2, "expected Bx<Array<_>> and null to stay, got {arms:?}");
}
