use super::{BlockWrites, WRITES_STEPS};
use crate::expr::{Expr, ExprKind, ModuleKind, Origin, Source, parser};
use arcstr::ArcStr;
use triomphe::Arc;

fn parse(text: &str) -> Arc<[Expr]> {
    let ori = Origin::new(None, Source::Unspecified, ArcStr::from(text));
    parser::parse(ori).expect("parses")
}

/// A chain of `d` modules, each holding a let, the next module and a
/// let reading it, as files would: the outermost block's statements.
fn nested(d: usize) -> Arc<[Expr]> {
    let mut body = parse(&format!("let x = {d};\nlet y = x"));
    for k in (0..d).rev() {
        let stmts =
            parse(&format!("let x = {k};\nmod m{};\nlet y = m{}::y + x", k + 1, k + 1));
        body = Arc::from_iter(stmts.iter().map(|e| match &e.kind {
            ExprKind::Module { name, .. } => {
                let value = ModuleKind::Resolved {
                    exprs: body.clone(),
                    sig: None,
                    from_interface: false,
                };
                let mut m =
                    ExprKind::Module { name: name.clone(), value: Arc::new(value) }
                        .to_expr(e.pos);
                m.id = e.id;
                m
            }
            _ => e.clone(),
        }));
    }
    body
}

/// The statements the writes walks visit compiling `top` and each
/// module in it, block inside block, as `compile_block_children`
/// enters and exits them (`nested`), or each block on its own.
fn compile_steps(top: &Arc<[Expr]>, nested: bool) -> usize {
    let mut written = BlockWrites::default();
    WRITES_STEPS.with(|n| n.set(0));
    let mut block = top.clone();
    let mut depth = 0;
    loop {
        let exprs: Vec<&Expr> = block.iter().collect();
        written.enter(&exprs, None);
        if nested {
            depth += 1
        } else {
            written.exit()
        }
        let inner = block.iter().find_map(|e| match &e.kind {
            ExprKind::Module { value, .. } => match &**value {
                ModuleKind::Resolved { exprs, .. } => Some(exprs.clone()),
                _ => None,
            },
            _ => None,
        });
        match inner {
            Some(exprs) => block = exprs,
            None => break,
        }
    }
    for _ in 0..depth {
        written.exit()
    }
    assert!(written.is_empty());
    WRITES_STEPS.with(|n| n.get())
}

// A chain of d modules, each with a let before its `mod`, visits each
// module's own statements once: cross-module writes are refused, so a
// block's walk never descends into static child modules.
#[test]
fn nested_modules_walk_linear() {
    for d in [100, 400] {
        let top = nested(d);
        for nested in [true, false] {
            let steps = compile_steps(&top, nested);
            assert!(steps <= 4 * (d + 1), "{d} (nested={nested}): {steps}");
        }
    }
}

#[test]
fn lambda_default_before_param_shadowing_and_catch_roles_record_writes() {
    let has_written = |w: &BlockWrites, name: &str| {
        w.innermost().is_some_and(|set| set.iter().any(|(_, n)| n.as_str() == name))
    };
    let stmts = parse(
        "let f = |x| x; \
         let g = |#f = { f <- |y: i64| y + 1; 0 }, z: i64| f + z; \
         g(1)",
    );
    let refs: Vec<&Expr> = stmts.iter().collect();
    let mut written = BlockWrites::default();
    written.enter(&refs, None);
    assert!(
        has_written(&written, "f"),
        "write to outer `f` inside lambda default shadowed by `#f` must be recorded"
    );
    written.exit();

    let decls = parse("let m = 0; let a = 0; let h = 0; let e = 0");
    let man = parse("m <- 1");
    let act = parse("a <- 1; e <- 2");
    let handler = parse("h <- 1");
    let mk_catch = |manual: Option<Expr>, action: Expr| {
        ExprKind::Catch(Arc::new(crate::expr::CatchExpr {
            bind: crate::expr::Name {
                name: arcstr::literal!("e"),
                at: Default::default(),
            },
            constraint: None,
            handler: Arc::new(handler[0].clone()),
            role: crate::expr::CatchRole::Machine {
                manual: manual.map(Arc::new),
                action: Arc::new(action),
                pc: arcstr::literal!("#pc"),
                clock: None,
            },
        }))
        .to_expr(Default::default())
    };
    let catch_expr = mk_catch(Some(man[0].clone()), act[0].clone());
    let mut block: Vec<&Expr> = decls.iter().collect();
    block.push(&catch_expr);
    let mut written = BlockWrites::default();
    written.enter(&block, None);
    assert!(has_written(&written, "m"), "CatchRole::manual write must be recorded");
    assert!(has_written(&written, "a"), "CatchRole::action write must be recorded");
    assert!(has_written(&written, "h"), "Catch handler write must be recorded");
    written.exit();

    // `e` in `manual` is outside catch bind `e`, whereas `e` in `action` is shadowed.
    let manual_shadow = mk_catch(Some(act[1].clone()), act[0].clone());
    let mut block: Vec<&Expr> = decls.iter().collect();
    block.push(&manual_shadow);
    let mut written = BlockWrites::default();
    written.enter(&block, None);
    assert!(
        has_written(&written, "e"),
        "CatchRole::manual sits outside catch bind scope"
    );
    written.exit();

    let action_shadow = mk_catch(None, act[1].clone());
    let mut block: Vec<&Expr> = decls.iter().collect();
    block.push(&action_shadow);
    let mut written = BlockWrites::default();
    written.enter(&block, None);
    assert!(
        !has_written(&written, "e"),
        "CatchRole::action sits inside catch bind scope"
    );
    written.exit();
}

#[test]
fn written_formal_names_handles_nested_globs_and_live_mut_places() {
    let parsed = parse(
        "|x: [i64, string], y: {a: i64}, z: i64| { \
            let _ = { use str::*; x <- \"hi\"; 0 }; \
            let r1 = &mut live(y).a; \
            let r2 = &mut live(z); \
            (r1, r2) \
         }",
    );
    let ExprKind::Lambda(lam) = &parsed[0].kind else { panic!("expected lambda") };
    let crate::expr::LambdaBody::Expr(body) = &lam.body else {
        panic!("expected expr body")
    };
    let names = super::written_formal_names(&lam.args, body);
    assert!(names.contains("x"), "write under glob import must be detected");
    assert!(names.contains("y"), "&mut live(y).a must detect write to y");
    assert!(names.contains("z"), "&mut live(z) must detect write to z");
}
