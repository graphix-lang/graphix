use super::free_binds;
use crate::{
    BindId, SourcePosition,
    env::Env,
    expr::{Expr, ExprKind, LambdaBody, ModPath, Origin, Source, parser},
    typ::Type,
};
use arcstr::ArcStr;
use triomphe::Arc;

fn parse(text: &str) -> Arc<[Expr]> {
    let ori = Origin::new(None, Source::Unspecified, ArcStr::from(text));
    parser::parse(ori).expect("parses")
}

fn bind(env: &mut Env, scope: &ModPath, name: &str) -> BindId {
    let ori = Arc::new(Origin::unspecified(""));
    env.bind_variable(scope, name, Type::Bottom, SourcePosition::NOWHERE, ori).id
}

fn lambda_binds(env: &Env, scope: &ModPath, text: &str) -> Vec<BindId> {
    let parsed = parse(text);
    let ExprKind::Lambda(lam) = &parsed[0].kind else { panic!("expected lambda") };
    let LambdaBody::Expr(body) = &lam.body else { panic!("expected expr body") };
    free_binds(env, scope, &lam.args, body).drain(..).collect()
}

#[test]
fn free_binds_respects_defaults_shadowing_and_catch_roles() {
    let mut env = Env::default();
    let root = ModPath::root();
    let f = bind(&mut env, &root, "f");
    let outer = bind(&mut env, &root, "outer");
    let z = bind(&mut env, &root, "z");
    let local = bind(&mut env, &root, "local");
    let cap = bind(&mut env, &root, "cap");
    let ids = lambda_binds(
        &env,
        &root,
        "|#f = { f <- 1; outer }, z: i64| { let local = 1; f + z + local + cap }",
    );
    assert!(ids.contains(&f), "default sees outer f before #f parameter shadows it");
    assert!(ids.contains(&outer), "default captures outer");
    assert!(ids.contains(&cap), "body captures cap");
    assert!(!ids.contains(&z), "parameter z is bound");
    assert!(!ids.contains(&local), "local let is bound");
}

#[test]
fn free_binds_resolves_body_uses_and_fresh() {
    let mut env = Env::default();
    let root = ModPath::root();
    let st = ModPath::from(["st"]);
    let sub = ModPath::from(["sub"]);
    env.lexical.modules.insert_cow(root.clone());
    env.lexical.modules.insert_cow(st.clone());
    env.lexical.modules.insert_cow(sub.clone());
    let acc = bind(&mut env, &root, "acc");
    let cur = bind(&mut env, &st, "cur");

    // named & renamed use (including read above use and shadowing param)
    let named = lambda_binds(&env, &root, "|x| { use self::acc; (acc.a, x) }");
    assert_eq!(named, vec![acc]);
    let renamed = lambda_binds(&env, &root, "|b| { use self::acc as b; (b.a, 1) }");
    assert_eq!(renamed, vec![acc]);
    let above =
        lambda_binds(&env, &root, "|x| { let v = (b.a, x); use self::acc as b; v }");
    assert_eq!(above, vec![acc]);

    // module use & glob use from inside submodule
    let by_mod = lambda_binds(&env, &sub, "|x| { use package::st; (st::cur.sel, x) }");
    assert_eq!(by_mod, vec![cur]);
    let by_glob = lambda_binds(&env, &sub, "|x| { use super::*; (acc.a, x) }");
    assert_eq!(by_glob, vec![acc]);

    // use inside a fresh body
    let in_fresh =
        lambda_binds(&env, &root, "|x| fresh x { use self::acc as b; (b.a, x) }");
    assert_eq!(in_fresh, vec![acc]);
}
