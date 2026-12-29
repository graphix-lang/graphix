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
    assert!(!Type::trait_holds(CoreTrait::Display.id(), &env, &nested_concrete).unwrap());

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
