use super::free_refs;
use crate::expr::{Expr, ExprKind, LambdaBody, ModPath, Origin, Source, parser};
use arcstr::ArcStr;
use triomphe::Arc;

fn parse(text: &str) -> Arc<[Expr]> {
    let ori = Origin::new(None, Source::Unspecified, ArcStr::from(text));
    parser::parse(ori).expect("parses")
}

#[test]
fn free_refs_respects_defaults_shadowing_and_catch_roles() {
    let parsed =
        parse("|#f = { f <- 1; outer }, z: i64| { let local = 1; f + z + local + cap }");
    let ExprKind::Lambda(lam) = &parsed[0].kind else { panic!("expected lambda") };
    let LambdaBody::Expr(body) = &lam.body else { panic!("expected expr body") };
    let refs = free_refs(&lam.args, body);
    let has = |n: &str| refs.iter().any(|p| *p == ModPath::from([n]));
    assert!(has("f"), "default sees outer f before #f parameter shadows it");
    assert!(has("outer"), "default captures outer");
    assert!(has("cap"), "body captures cap");
    assert!(!has("z"), "parameter z is bound");
    assert!(!has("local"), "local let is bound");
}
