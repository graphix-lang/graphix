use super::*;
use crate::{Outcome, check_only, run_program};
use graphix_package_core::testing::Mode;
use std::time::Duration;

/// Every call the queuefn template types as a value is released, so a
/// tail reading all of them fires.
#[tokio::test(flavor = "multi_thread", worker_threads = 2)]
async fn queuefn_typed_calls_are_released() {
    let mut rng = Rng::new(0x9fe);
    let (mut progs, mut fired) = (0, 0);
    while progs < 12 {
        let mut ctx = GenCtx::new();
        let stmts = gen_queuefn_siblings(&mut ctx, &mut rng);
        let released = ctx.vars_of(&I64);
        if released.len() < 2 {
            continue;
        }
        progs += 1;
        let prog = format!("{{ {}; [{}] }}", stmts.join("; "), released.join(", "));
        if let Outcome::Trace(t) =
            run_program(&prog, Mode::Interp, Duration::from_secs(60)).await
            && t.epochs.iter().any(|e| !e.events.is_empty())
        {
            fired += 1;
        }
    }
    assert!(fired * 4 >= progs * 3, "{fired} of {progs} programs fired every typed call");
}

/// Kind unions and generated comparisons check: nothing orders a type
/// holding two numeric types.
#[tokio::test(flavor = "multi_thread", worker_threads = 2)]
async fn generated_orderings_check() {
    let mut rng = Rng::new(0x0bd);
    let mut ctx = GenCtx::new();
    let mut stmts = Vec::new();
    for _ in 0..40 {
        stmts.extend(kind_union(&mut ctx, &mut rng, "i64:3", "\"a\""));
    }
    for i in 0..40000 {
        let b = exprs::gen_typed(&ctx, &mut rng, &GenType::Bool, 1);
        if b.contains("let l: [") {
            stmts.push(format!("let b{i} = {b}"));
        }
    }
    let prog = format!("{{ {}; i64:0 }}", stmts.join("; "));
    if let Err(e) = check_only(&prog, Duration::from_secs(120)).await {
        panic!("{e}\n{prog}")
    }
}

/// A tail shape whose base holds a catch, which the loop gate counts
/// as state, never asserts its loop.
#[test]
fn tail_assertion_skips_catch_bases() {
    let (cfg, mut rng) = (GenCfg::default(), Rng::new(0xca7));
    let mut caught = 0;
    while caught < 10 {
        let mut ctx = GenCtx::new();
        let rec = gen_rec_lambda(&mut ctx, &mut rng, &cfg, &mut GenStats::default());
        if rec[0].contains("catch(") {
            caught += 1;
            assert!(!rec[0].starts_with("#[tail_recursive]"), "{}", rec[0]);
        }
    }
}

/// Every Wave 4 template in `funcs` and `patterns` parses, typechecks, and
/// agrees across differential execution modes.
#[tokio::test(flavor = "multi_thread", worker_threads = 2)]
async fn wave4_func_and_shape_templates_check_and_run() {
    let timeout = Duration::from_secs(60);
    let cfg = GenCfg::default();
    let mut rng = Rng::new(0x5a4e);
    let mut progs: Vec<(&str, String)> = Vec::new();
    let wrap =
        |stmts: Vec<String>, tail: &str| format!("{{ {}; {tail} }}", stmts.join("; "));
    for _ in 0..8 {
        let mut ctx = GenCtx::new();
        let (vn, vs) = (ctx.fresh(), ctx.fresh());
        ctx.push(vn.clone(), I64);
        ctx.push(vs.clone(), GenType::Str);
        let mut pre = vec![format!("let {vn} = i64:5"), format!("let {vs} = \"hi\"")];
        let mut st = GenStats::default();
        pre.extend(gen_poly_opt_hof(&mut ctx, &mut rng, &mut st));
        progs.push(("poly_opt_hof", wrap(pre, &vn)));
    }
    for _ in 0..4 {
        let mut ctx = GenCtx::new();
        let mut st = GenStats::default();
        let stmts = gen_variance_typedefs(&mut ctx, &mut rng, &mut st, "i64:3", "\"ab\"");
        progs.push(("variance_typedefs", wrap(stmts, "i64:0")));
    }
    for _ in 0..4 {
        let mut ctx = GenCtx::new();
        let mut st = GenStats::default();
        let stmts =
            gen_nested_rec_typedef_select(&mut ctx, &mut rng, &mut st, "i64:3", "\"ab\"");
        progs.push(("nested_rec_typedef", wrap(stmts, "i64:0")));
    }
    for _ in 0..4 {
        let mut ctx = GenCtx::new();
        let mut st = GenStats::default();
        let stmts = gen_param_abstract_map_cast(&mut ctx, &mut rng, &mut st, "i64:4");
        progs.push(("param_abstract_map_cast", wrap(stmts, "i64:0")));
    }
    for _ in 0..6 {
        let mut ctx = GenCtx::new();
        let mut st = GenStats::default();
        let stmts = gen_fold_bottom_init(&mut ctx, &mut rng, &mut st, "i64:4");
        progs.push(("fold_bottom_init", wrap(stmts, "i64:0")));
    }
    for _ in 0..4 {
        let mut ctx = GenCtx::new();
        let mut st = GenStats::default();
        let stmts = gen_ctor_labeled_trait(&mut ctx, &mut rng, &mut st, "i64:4");
        progs.push(("ctor_labeled_trait", wrap(stmts, "i64:0")));
    }
    for _ in 0..4 {
        let mut ctx = GenCtx::new();
        let mut st = GenStats::default();
        let stmts = gen_bool_error_qop(&mut ctx, &mut rng, &mut st);
        progs.push(("bool_error_qop", wrap(stmts, "i64:0")));
    }
    for _ in 0..4 {
        let mut ctx = GenCtx::new();
        let mut st = GenStats::default();
        let stmts = gen_shadowed_dyn_hof(&mut ctx, &mut rng, &mut st);
        progs.push(("shadowed_dyn_hof", wrap(stmts, "i64:0")));
    }
    for _ in 0..10 {
        let mut ctx = GenCtx::new();
        let sel = patterns::nested_partial_struct_select(&ctx, &mut rng, 1);
        progs.push(("nested_partial_struct", sel));
        let vn = ctx.fresh();
        ctx.push(vn.clone(), I64);
        let mut st = GenStats::default();
        let mut stmts = vec![format!("let {vn} = i64:7")];
        stmts.extend(gen_ref_stmts(&mut ctx, &mut rng, &cfg, &mut st));
        progs.push(("ref_stmts", wrap(stmts, &vn)));
    }
    let mut saw_fold_rec = 0;
    while saw_fold_rec < 6 {
        let mut ctx = GenCtx::new();
        let mut st = GenStats::default();
        let stmts = gen_rec_lambda(&mut ctx, &mut rng, &cfg, &mut st);
        if st.fold_self_call {
            saw_fold_rec += 1;
            progs.push(("fold_self_call", wrap(stmts, "i64:0")));
        }
    }
    let mut failures: Vec<String> = Vec::new();
    for (label, prog) in progs {
        if let Err(e) = check_only(&prog, timeout).await {
            failures.push(format!("{label} check_only failed: {e}\n{prog}"));
            continue;
        }
        if let Some(d) = crate::check(&prog, timeout).await {
            failures.push(format!("{label} diverged: {d:?}\n{prog}"));
            continue;
        }
        if label == "nested_partial_struct" {
            match crate::run_program(
                &prog,
                graphix_package_core::testing::Mode::Interp,
                timeout,
            )
            .await
            {
                crate::Outcome::Trace(t) if !t.epochs.is_empty() => {}
                other => failures.push(format!(
                    "{label} produced no value (coverage hole?): {other:?}\n{prog}"
                )),
            }
        }
    }
    assert!(
        failures.is_empty(),
        "{} template failure(s):\n\n{}",
        failures.len(),
        failures.join("\n---\n")
    );
}
