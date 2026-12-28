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
    free_binds(env, scope, &lam.args, body, false).drain(..).collect()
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

#[test]
fn free_binds_depth_shadowing_and_frame_pop_restore() {
    let mut env = Env::default();
    let root = ModPath::root();
    let st = ModPath::from(["st"]);
    let sub = ModPath::from(["sub"]);
    env.lexical.modules.insert_cow(root.clone());
    env.lexical.modules.insert_cow(st.clone());
    env.lexical.modules.insert_cow(sub.clone());
    let acc = bind(&mut env, &root, "acc");
    let a = bind(&mut env, &root, "a");
    let cur = bind(&mut env, &st, "cur");

    // Same-frame `let b` shadows `use self::acc as b` after the let,
    // while its initializer still reads through the `use`.
    assert!(
        lambda_binds(&env, &root, "|b| { use self::acc as b; let b = 1; b }").is_empty()
    );
    assert_eq!(
        lambda_binds(&env, &root, "|b| { use self::acc as b; let b = b; b }"),
        vec![acc]
    );

    // Popping an inner block restores outer parameter shadowing and outer `use` frames.
    assert_eq!(
        lambda_binds(&env, &root, "|a| { let r = { use self::acc as a; a }; r + a }"),
        vec![acc],
        "outer param `a` must stay bound after inner `use` frame pops"
    );
    assert!(
        lambda_binds(&env, &root, "|a| { let _ = { let a = 1; let a = 2; a }; a }")
            .is_empty(),
        "rebinding `a` twice in inner block must still restore outer param `a`"
    );
    assert_eq!(
        lambda_binds(
            &env,
            &root,
            "|x| { use self::acc as y; let u = { let y = 1; y }; u + y }"
        ),
        vec![acc],
        "inner `let y` shadows outer `use`, then popping restores outer `use`"
    );
    assert!(
        lambda_binds(&env, &root, "|x| { use self::acc as y; { let y = 1; y } }")
            .is_empty(),
        "inner `let y` completely shadows outer `use`"
    );

    // Local module shadows imported module in inner frame and restores on pop.
    assert!(
        lambda_binds(
            &env,
            &sub,
            "|x| { use package::st; { mod st dynamic { sig { val cur: i64 }; source \"let cur = 1\" }; st::cur } }"
        )
        .is_empty()
    );
    assert_eq!(
        lambda_binds(
            &env,
            &sub,
            "|x| { use package::st; let u = { mod st dynamic { sig { val cur: i64 }; source \"let cur = 1\" }; st::cur }; u + st::cur }"
        ),
        vec![cur]
    );

    // Unshadowed outer `a` still captured after inner block that bound `a` pops.
    assert_eq!(
        lambda_binds(&env, &root, "|x| { let u = { let a = 1; a }; u + a }"),
        vec![a]
    );
}

#[test]
fn free_binds_walks_static_modules_and_nested_mods() {
    use crate::expr::{ModuleKind, Name};

    let mut env = Env::default();
    let root = ModPath::root();
    env.lexical.modules.insert_cow(root.clone());
    let acc = bind(&mut env, &root, "acc");

    let make_mod = |name: &str, body_src: &str, sig_src: Option<&str>| {
        let exprs = parse(body_src);
        let sig = sig_src.map(|s| {
            let ori = Origin::new(None, Source::Unspecified, ArcStr::from(s));
            parser::parse_sig(ori).expect("sig parses")
        });
        let exprs = match &sig {
            Some(s) => crate::expr::add_interface_modules(exprs, s),
            None => exprs,
        };
        Expr::new(
            ExprKind::Module {
                name: Name::from(ArcStr::from(name)),
                value: Arc::new(ModuleKind::Resolved {
                    exprs,
                    sig,
                    from_interface: false,
                }),
            },
            SourcePosition::NOWHERE,
        )
    };

    let wrap_lambda = |param: &str, stmts: Vec<Expr>| {
        let body = Expr::new(
            ExprKind::Block { exprs: Arc::from_iter(stmts) },
            SourcePosition::NOWHERE,
        );
        let parsed = parse(&format!("|{param}| 0"));
        let ExprKind::Lambda(lam) = &parsed[0].kind else { panic!("expected lambda") };
        free_binds(&env, &root, &lam.args, &body, false).drain(..).collect::<Vec<_>>()
    };

    // 1. `use super::acc` inside a static mod
    let m1 = make_mod("sub", "use super::acc; let get = |y| acc.a", None);
    let tail1 = parse("(sub::get(0), x)")[0].clone();
    assert_eq!(wrap_lambda("x", vec![m1, tail1]), vec![acc]);

    // 2. Direct `super::acc.a` inside a static mod
    let m2 = make_mod("sub", "let v = super::acc.a", None);
    let tail2 = parse("(sub::v, x)")[0].clone();
    assert_eq!(wrap_lambda("x", vec![m2, tail2]), vec![acc]);

    // 3. Static mod with a `.gxi` whose body reads `super::acc`
    let m3 = make_mod(
        "sub",
        "let v = super::acc.a",
        Some("use super::acc; val v: Array<string>"),
    );
    let tail3 = parse("(sub::v, x)")[0].clone();
    assert_eq!(wrap_lambda("x", vec![m3, tail3]), vec![acc]);

    // 4. Local parameter `acc` shadows outer `acc` for `super::acc` inside static mod
    let m4 = make_mod("sub", "let v = super::acc.a", None);
    let tail4 = parse("(sub::v, acc)")[0].clone();
    assert!(wrap_lambda("acc", vec![m4, tail4]).is_empty());

    // 5. Local `let acc` BEFORE `mod sub` shadows outer `acc`; AFTER does not
    let let_acc = parse("let acc = {a: [\"local\"]}")[0].clone();
    let m5 = make_mod("sub", "let v = super::acc.a", None);
    let tail5 = parse("(sub::v, x)")[0].clone();
    assert!(
        wrap_lambda("x", vec![let_acc.clone(), m5.clone(), tail5.clone()]).is_empty()
    );
    assert_eq!(wrap_lambda("x", vec![m5, let_acc, tail5]), vec![acc]);
}

#[test]
fn free_binds_matches_compiler_use_order_all_five_shapes() {
    let mut env = Env::default();
    let root = ModPath::root();
    let sub = ModPath::from(["sub"]);
    let sub_k = ModPath::from(["sub", "k"]);
    let a = ModPath::from(["a"]);
    let a_sub = ModPath::from(["a", "sub"]);
    let m = ModPath::from(["m"]);
    let m_sub = ModPath::from(["m", "sub"]);
    let n = ModPath::from(["n"]);
    let n_sub = ModPath::from(["n", "sub"]);
    let n_sub_k = ModPath::from(["n", "sub", "k"]);
    for p in [&root, &sub, &sub_k, &a, &a_sub, &m, &m_sub, &n, &n_sub, &n_sub_k] {
        env.lexical.modules.insert_cow(p.clone());
    }
    let open_sub_acc = bind(&mut env, &sub, "acc");
    let a_sub_acc = bind(&mut env, &a_sub, "acc");
    let open_n_sub_acc = bind(&mut env, &n_sub, "acc");

    // Shape 1: `use sub::acc; use a::*;`, in either order
    for uses in ["use sub::acc; use a::*;", "use a::*; use sub::acc;"] {
        assert_eq!(
            lambda_binds(&env, &root, &format!("|p| {{ {uses} (acc.a, p) }}")),
            vec![a_sub_acc]
        );
    }
    // Shape 2: `use {a::sub, sub::acc};`
    assert_eq!(
        lambda_binds(&env, &root, "|p| { use {a::sub, sub::acc}; (acc.a, p) }"),
        vec![open_sub_acc]
    );
    // Shape 3: `use sub as t; use a::*;`, in either order
    for uses in ["use sub as t; use a::*;", "use a::*; use sub as t;"] {
        assert_eq!(
            lambda_binds(&env, &root, &format!("|p| {{ {uses} (t::acc.a, p) }}")),
            vec![a_sub_acc]
        );
    }
    // Shape 4: `use {m::*, sub::*};`
    assert_eq!(
        lambda_binds(&env, &root, "|p| { use {m::*, sub::*}; (acc.a, p) }"),
        vec![open_sub_acc]
    );
    // Shape 5: `use n::sub; use sub::k as t;`, in either order
    for uses in ["use n::sub; use sub::k as t;", "use sub::k as t; use n::sub;"] {
        assert_eq!(
            lambda_binds(&env, &root, &format!("|p| {{ {uses} (sub::acc.a, p) }}")),
            vec![open_n_sub_acc]
        );
    }
}
