use super::*;
use crate::fusion::kernel_abi::test::typed;

fn steps_and_hits(
    t: &Type,
    pending: &IntSet<AbstractId>,
    env: &Env,
) -> (usize, IntSet<AbstractId>) {
    let mut hits = IntSet::default();
    PENDING_STEPS.with(|n| n.set(0));
    collect_pending_ids(t, pending, env, &mut hits);
    (PENDING_STEPS.with(|n| n.get()), hits)
}

/// Aliases that each name the one below twice are 2^n paths to `A0`: what
/// they mention is found in a step or so for each, whatever each passes on.
#[test]
fn a_type_mentions_what_its_aliases_do_in_linear_steps() {
    let watched = AbstractId::of(&crate::expr::ModPath::root(), "P");
    let pending = IntSet::from_iter([watched]);
    let p = Type::Abstract { id: watched, params: TypSlice::from_iter([]) };
    for body in [
        "{l: B<'x>, r: [B<'x>, null]}",
        "(B<'x>, Array<B<Array<'x>>>)",
        "[`L(B<'x>), `R(B<['x, null]>)]",
        "fn(x: B<'x>) -> B<('x, 'x)>",
    ] {
        let run = |n: usize| {
            let mut defs = vec![("A0<'x>".to_string(), "{x: 'x}".to_string())];
            defs.extend((1..=n).map(|i| {
                (format!("A{i}<'x>"), body.replace("B<", &format!("A{}<", i - 1)))
            }));
            let (env, t) = typed(&defs, &format!("A{n}<i64>"));
            let Type::Ref(tr) = &t else { unreachable!() };
            let of_p =
                Type::Ref(TypArc::new(tr.with_params(TypSlice::from_iter([p.clone()]))));
            let (steps, hits) = steps_and_hits(&t, &pending, &env);
            assert!(hits.is_empty(), "{body} at {n}");
            let both = Type::Tuple(TypSlice::from_iter([t.clone(), of_p]));
            let (_, hits) = steps_and_hits(&both, &pending, &env);
            assert_eq!(hits, pending, "{body} at {n}");
            steps
        };
        let (few, some, many) = (run(5), run(10), run(20));
        assert!(few < some, "{body}: {few} {some}");
        assert_eq!(many - some, 2 * (some - few), "{body}: {few} {some} {many}");
    }
}
