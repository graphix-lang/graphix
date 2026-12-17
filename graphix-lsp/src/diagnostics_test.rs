use super::*;
use anyhow::anyhow;
use arcstr::literal;
use graphix_types::{
    SourcePosition,
    expr::{At, Expr, ExprKind, Origin},
};
use std::str::FromStr;
use triomphe::Arc;

fn ori(path: &str) -> Arc<Origin> {
    Arc::new(Origin::new(
        None,
        Source::File(PathBuf::from_str(path).unwrap()),
        literal!(""),
    ))
}

fn expr_at(line: i32, column: i32, ori: Arc<Origin>) -> Expr {
    // Only pos and ori matter for ErrorContext.
    let pos = SourcePosition { line, column };
    let mut e = ExprKind::NoOp.to_expr(pos);
    e.ori = ori;
    e
}

#[test]
fn a_compile_error_is_located_where_it_arose() {
    let o = ori("/tmp/foo.gx");
    let err = anyhow!("raw not defined")
        .at(&expr_at(20, 26, o.clone()))
        .at(&expr_at(12, 4, o.clone()))
        .at(&expr_at(1, 1, o.clone()));
    let loc = error_location(&err);
    assert_eq!(loc.position, Some(Position { line: 19, character: 25 }));
    assert_eq!(loc.file, Some(PathBuf::from("/tmp/foo.gx")));
}

/// An interface item places only an error that has no site: one
/// raised at an implementation's expression stays there, and one it
/// places keeps its place through the frames above it.
#[test]
fn an_interface_item_places_only_an_unsited_error() {
    let imp = ori("/tmp/util.gx");
    let sig = ori("/tmp/util.gxi");
    let pos = SourcePosition { line: 1, column: 1 };
    let err = anyhow!("delete this definition")
        .at(&expr_at(4, 1, imp.clone()))
        .placed(&sig, pos)
        .at(&expr_at(1, 1, imp.clone()));
    let loc = error_location(&err);
    assert_eq!(loc.position, Some(Position { line: 3, character: 0 }));
    assert_eq!(loc.file, Some(PathBuf::from("/tmp/util.gx")));
    let err = anyhow!("missing").placed(&sig, pos).at(&expr_at(9, 2, imp));
    let loc = error_location(&err);
    assert_eq!(loc.position, Some(Position { line: 0, character: 0 }));
    assert_eq!(loc.file, Some(PathBuf::from("/tmp/util.gxi")));
}

/// What the check told above an error leads its leaf, outermost
/// first, through the frames between, a line told twice running once;
/// the frames themselves are not told.
#[test]
fn what_was_told_leads_the_leaf() {
    let o = ori("/tmp/foo.gx");
    let err = anyhow!("type mismatch i64 does not contain string").at(&expr_at(
        3,
        2,
        o.clone(),
    ));
    let err = Told::over(err, "annotate `g`");
    let err = Told::over(err.at(&expr_at(2, 1, o.clone())), "annotate `fs`");
    let err = Told::over(err, "annotate `fs`").context("compiling module m");
    assert_eq!(
        error_leaf_message(&err),
        "annotate `fs`\nannotate `g`\ntype mismatch i64 does not contain string"
    );
    let plain = anyhow!("missing not defined").at(&expr_at(1, 1, o));
    assert_eq!(error_leaf_message(&plain), "missing not defined");
}

/// Parser failures wrap their error in `ParserContext`. The LSP
/// recovers position + file the same way it does for compile errors.
#[test]
fn error_location_from_parser_context() {
    let o = ori("/tmp/bar.gx");
    let pc = ParserContext { ori: o.clone(), pos: SourcePosition { line: 3, column: 7 } };
    let err = anyhow!("unexpected token").context(pc);
    let loc = error_location(&err);
    assert_eq!(loc.position, Some(Position { line: 2, character: 6 }));
    assert_eq!(loc.file, Some(PathBuf::from("/tmp/bar.gx")));
}
