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
