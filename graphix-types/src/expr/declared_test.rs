use super::*;
use crate::expr::{Origin, Source, parser};

#[test]
fn fn_sig_expands_unparameterized_and_parameterized_sig_aliases() {
    // t-expr-core-05
    let sig_src = "\
type NullFn = fn(x: [i64, null]) -> i64;
type IdFn<'a> = fn(x: 'a) -> 'a;
val f: NullFn;
val g: IdFn<[i64, null]>;
";
    let sig =
        parser::parse_sig(Origin::new(None, Source::Unspecified, ArcStr::from(sig_src)))
            .unwrap();
    let body = parser::parse(Origin::new(
        None,
        Source::Unspecified,
        literal!("let f = |x| x$;\nlet g = |x| x$\n"),
    ))
    .unwrap();
    let declared = declare_vals(
        &sig,
        &body,
        None,
        false,
        |_, _| false,
        |_| false,
        |_, t| Ok(t.clone()),
        |_, _, _, _| (),
    )
    .unwrap()
    .expect("both f and g must be annotated from their alias vals");
    let check_param = |e: &Expr| {
        let ExprKind::Bind(b) = &e.kind else { panic!("expected bind") };
        let ExprKind::Lambda(l) = &b.value.kind else { panic!("expected lambda") };
        assert!(l.args[0].constraint.is_some(), "missing param constraint: {e}");
    };
    check_param(&declared[0]);
    check_param(&declared[1]);
}
