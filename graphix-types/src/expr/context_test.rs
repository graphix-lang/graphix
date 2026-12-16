use super::{At, Origin, Told, parser};
use crate::expr::{Expr, ExprKind, Source};

/// A note told again over itself, through a frame, is in the chain
/// once; a different one between them keeps both.
#[test]
fn a_note_told_over_itself_is_told_once() {
    let at = |line| ExprKind::NoOp.to_expr(crate::SourcePosition { line, column: 1 });
    let e = Told::over(anyhow::anyhow!("leaf").at(&at(2)), "annotate `fs`");
    let e = Told::over(e.at(&at(1)), "annotate `fs`");
    let message = format!("{e:#}");
    assert_eq!(message.matches("annotate `fs`").count(), 1, "{message}");
    let e = Told::over(Told::over(e, "annotate `g`"), "annotate `fs`");
    let told = e.downcast_ref::<Told>().unwrap();
    assert_eq!(
        told.lines().collect::<Vec<_>>(),
        ["annotate `fs`", "annotate `g`", "annotate `fs`"]
    );
}

#[test]
fn a_rewritten_frame_keeps_its_source_text() {
    fn lower(expr: &Expr) -> Expr {
        let mut expr = expr.map_children(&mut lower);
        if matches!(expr.kind, ExprKind::Ref { .. }) {
            expr.kind = ExprKind::Ref { name: ["#seq_snapshot"].into() };
        }
        expr
    }
    for source in [
        "\u{feff}let a = 1; a + \"s\"",
        "let a = 1; a + \"s\"",
        "let a = \"é\";\r\na +\r\n\"s\"",
        "let a = \"é\";\r\n{\r\n0;\r\n// comment\r\na + \"s\"\r\n}",
    ] {
        let parsed =
            parser::parse(Origin::new(None, Source::Unspecified, source.into())).unwrap();
        let e = anyhow::anyhow!("boom").at(&lower(parsed.last().unwrap()));
        let message = compact_str::format_compact!("{e}");
        assert!(message.contains("in:"), "{message}");
        assert!(message.contains("a + \"s\""), "{message}");
        assert!(!message.contains("#seq") && !message.contains("comment"), "{message}");
    }
}

#[test]
fn a_frame_names_its_expression_on_one_line() {
    let bind: Expr = "let x =\n    #[serial]\n    s + 1".parse().unwrap();
    let ExprKind::Bind(b) = &bind.kind else { panic!("not a bind: {bind}") };
    let e = anyhow::anyhow!("boom").at(&b.value).at(&bind);
    let frames: Vec<String> = e.chain().map(|c| c.to_string()).collect();
    let snippets: Vec<&str> =
        frames.iter().filter_map(|f| f.split_once(", in: ").map(|(_, s)| s)).collect();
    assert_eq!(snippets, ["let x = #[serial] s + 1", "s + 1"], "{frames:?}");
}

#[test]
fn an_annotated_lambda_frame_keeps_its_source_text() {
    let source = "let f = |x| x + 1";
    let parsed =
        parser::parse(Origin::new(None, Source::Unspecified, source.into())).unwrap();
    let ExprKind::Bind(b) = &parsed[0].kind else { panic!("not a bind") };
    let ExprKind::Lambda(l) = &b.value.kind else { panic!("not a lambda") };
    let mut rewritten = (**l).clone();
    rewritten.rtype = Some(parser::parse_type("i64").unwrap());
    let mut spec = b.value.clone();
    spec.kind = ExprKind::Lambda(triomphe::Arc::new(rewritten));
    let e = anyhow::anyhow!("boom").at(&spec);
    let msg = format!("{e}");
    assert!(msg.contains("in: |x| x + 1"), "{msg}");
    assert!(!msg.contains("-> i64"), "{msg}");
}
