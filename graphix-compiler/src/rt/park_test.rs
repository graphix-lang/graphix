use super::*;
use crate::{
    BindId, CFlag, CustomBuiltinType, Scope,
    expr::ModPath,
    node::genn,
    prune::{BoundaryRef, Reader},
    rt::{GXConfig, GXEvent, GXHandle, GXRt},
    typ::Type,
};
use anyhow::{Context, Result};
use arcstr::{ArcStr, literal};
use enumflags2::BitFlags;
use netidx_value::{ValArray, Value};
use std::time::Duration;
use tokio::{sync::mpsc as tmpsc, time::timeout};

fn dummy_node() -> Node {
    genn::constant(Value::Null, Type::Bottom)
}

#[test]
fn parked_callables_lru_caps_and_lifo() {
    let mut pool = ParkedCallables::<u64>::with_limits(3, 5);
    let l1 = LambdaId::new();
    let l2 = LambdaId::new();
    let l3 = LambdaId::new();
    let mut evicted = Vec::new();

    // LIFO pop within a lambda.
    for tag in 1..=3 {
        pool.push(l1, tag, dummy_node(), |c, _| evicted.push(c));
    }
    assert!(evicted.is_empty());
    assert_eq!(pool.len(), 3);
    assert_eq!(pool.len_for(l1), 3);
    assert_eq!(pool.pop(l1).map(|(c, _)| c), Some(3));
    assert_eq!(pool.pop(l1).map(|(c, _)| c), Some(2));
    assert_eq!(pool.len(), 1);

    // Per-lambda cap (3): 4th entry evicts oldest (tag 1).
    pool.push(l1, 10, dummy_node(), |c, _| evicted.push(c));
    pool.push(l1, 11, dummy_node(), |c, _| evicted.push(c));
    pool.push(l1, 12, dummy_node(), |c, _| evicted.push(c));
    assert_eq!(evicted, vec![1]);
    assert_eq!(pool.len_for(l1), 3);
    evicted.clear();

    // Global cap (5): fill with l2 and l3, then push one more -> evicts oldest global (10).
    pool.push(l2, 20, dummy_node(), |c, _| evicted.push(c));
    pool.push(l2, 21, dummy_node(), |c, _| evicted.push(c));
    assert_eq!(pool.len(), 5);
    assert!(evicted.is_empty());
    pool.push(l3, 30, dummy_node(), |c, _| evicted.push(c));
    assert_eq!(evicted, vec![10]);
    assert_eq!(pool.len(), 5);
    assert_eq!(pool.len_for(l1), 2);
    evicted.clear();

    // retain keeps selected entries while preserving ascending seq order for LRU.
    pool.retain(|lid, _| lid != l2, |c, _| evicted.push(c));
    assert_eq!(evicted, vec![20, 21]);
    assert_eq!(pool.len(), 3);
    assert_eq!(pool.len_for(l2), 0);
    evicted.clear();

    // evict_lambda removes every entry for l1.
    pool.evict_lambda(l1, |c, _| evicted.push(c));
    assert_eq!(evicted, vec![11, 12]);
    assert_eq!(pool.len(), 1);
    evicted.clear();

    // clear empties the rest.
    pool.clear(|c, _| evicted.push(c));
    assert_eq!(evicted, vec![30]);
    assert!(pool.is_empty());
}

async fn start_rt(
    disable_fusion: bool,
    reuse: bool,
) -> Result<(GXHandle, tmpsc::Receiver<poolshark::global::GPooled<Vec<GXEvent>>>)> {
    let ctx = GXRt::new_state()?;
    ctx.control.set_callable_reuse(reuse);
    let (tx, rx) = tmpsc::channel(256);
    let mut flags = BitFlags::from(CFlag::BindBuiltins);
    if disable_fusion {
        flags |= CFlag::FusionDisabled;
    }
    let gx = GXConfig::builder(ctx, tx).flags(flags).build()?.start().await?;
    Ok((gx, rx))
}

async fn lookup_val(gx: &GXHandle, name: &str) -> Result<Value> {
    let env = gx.get_env().await?;
    let r = gx.compile_ref_by_name(&env, &Scope::root(), &ModPath::from([name])).await?;
    r.last.clone().with_context(|| format!("{name} has no standing value"))
}

async fn parked_count(gx: &GXHandle) -> Result<usize> {
    gx.with_ctx(|ctx| ctx.rt.parked_roots.len()).await
}

#[tokio::test(flavor = "current_thread")]
async fn allowlist_accepts_and_rejects_expected_forms() -> Result<()> {
    for disable_fusion in [false, true] {
        let (gx, _rx) = start_rt(disable_fusion, true).await?;
        let src = literal!(
            "let mut g: i64 = 10;\n\
             let mut out: i64 = 0;\n\
             let out_ref: &mut i64 = &mut out;\n\
             let out_ro: &i64 = &out;\n\
             let mut trig: i64 = 0;\n\
             let ok_arith = |c: i64| c + 1;\n\
             let ok_connect = |c: i64| { out <- c + g; c };\n\
             let ok_let_mut = |c: i64| { let mut n = 0; n <- n + c; n };\n\
             let ok_select = |c: i64| select c { 0 => 10, n => n + 1 };\n\
             let ok_any = |c: i64| any(c, g);\n\
             let ok_sample = |c: i64| c ~ g;\n\
             let ok_connect_deref = |c: i64| { *out_ref <- c; c };\n\
             let ok_eq = |c: i64| c == 5;\n\
             let ok_qop_ignore = |c: [i64, null]| c$;\n\
             let ok_qop_unhandled = |c: [i64, null]| -> i64 throws Any c? + 1;\n\
             let no_catch = |c: [i64, null]| { let mut caught = 0; catch(e) caught <- e ~ 1; c? + 1 };\n\
             let no_clocked_default = on trig { |#d = *out_ro, c: i64| c + d };\n\
             let no_byref = |c: i64| { let r = &mut (c + 1); r };\n\
             let no_deref = |c: i64| c + *out_ro;\n\
             let no_lambda = |c: i64| |y: i64| c + y;\n\
             let no_fresh = |c: i64| fresh c { c + 1 };\n\
             let no_compared_refs = |c: &i64| c == out_ro;"
        );
        let _m = gx.compile(src).await?;
        gx.wait_idle().await?;

        let accepted = [
            "ok_arith",
            "ok_connect",
            "ok_let_mut",
            "ok_select",
            "ok_any",
            "ok_sample",
            "ok_connect_deref",
            "ok_eq",
            "ok_qop_ignore",
            "ok_qop_unhandled",
        ];
        let mut expected_parked = 0usize;
        for name in accepted {
            let fv = lookup_val(&gx, name).await?;
            let c = gx.compile_callable(fv).await?;
            gx.wait_idle().await?;
            drop(c);
            gx.wait_idle().await?;
            expected_parked += 1;
            assert_eq!(
                parked_count(&gx).await?,
                expected_parked,
                "expected `{name}` to park (fusion_disabled={disable_fusion})"
            );
        }

        let rejected = [
            "no_catch",
            "no_clocked_default",
            "no_byref",
            "no_deref",
            "no_lambda",
            "no_fresh",
            "no_compared_refs",
        ];
        for name in rejected {
            let fv = lookup_val(&gx, name).await?;
            let c = gx.compile_callable(fv).await?;
            gx.wait_idle().await?;
            drop(c);
            gx.wait_idle().await?;
            assert_eq!(
                parked_count(&gx).await?,
                expected_parked,
                "expected `{name}` to be rejected from parking (fusion_disabled={disable_fusion})"
            );
        }

        gx.shutdown().await;
    }
    Ok(())
}

#[tokio::test(flavor = "current_thread")]
async fn same_batch_drop_and_revive_with_pending_answered_call() -> Result<()> {
    for disable_fusion in [false, true] {
        let (gx, mut rx) = start_rt(disable_fusion, true).await?;
        let _m = gx.compile(literal!("let f = |c: i64| c + 10;")).await?;
        gx.wait_idle().await?;
        let fv = lookup_val(&gx, "f").await?;

        let c1 = gx.compile_callable(fv.clone()).await?;
        let (c1_expr, c1_ans) = (c1.expr, c1.answer);
        gx.wait_idle().await?;
        while rx.try_recv().is_ok() {}

        // Queue an answered call on c1, drop c1 (parks it), immediately compile
        // c2 (revives the parked root), and queue an answered call on c2.
        c1.call_answered(ValArray::from_iter_exact([Value::I64(1)].into_iter()))?;
        drop(c1);
        let c2 = gx.compile_callable(fv).await?;
        let (c2_expr, c2_ans) = (c2.expr, c2.answer);
        c2.call_answered(ValArray::from_iter_exact([Value::I64(2)].into_iter()))?;

        assert_ne!(c1_expr, c2_expr, "revived callable must mint a fresh public ExprId");
        assert_ne!(c1_ans, c2_ans, "revived callable must mint a fresh answer ExprId");

        gx.wait_idle().await?;
        let mut events = Vec::new();
        while let Ok(mut b) = rx.try_recv() {
            events.extend(b.drain(..));
        }

        let ans1 = events.iter().find_map(|e| match e {
            GXEvent::Updated(id, v) if *id == c1_ans => Some(v.clone()),
            _ => None,
        });
        let ans2 = events.iter().find_map(|e| match e {
            GXEvent::Updated(id, v) if *id == c2_ans => Some(v.clone()),
            _ => None,
        });
        let expr1_fired =
            events.iter().any(|e| matches!(e, GXEvent::Updated(id, _) if *id == c1_expr));
        let expr2_val = events.iter().find_map(|e| match e {
            GXEvent::Updated(id, v) if *id == c2_expr => Some(v.clone()),
            _ => None,
        });

        assert_eq!(ans1, Some(Value::Null), "dropped c1's pending call must answer Null");
        assert_eq!(ans2, Some(Value::I64(12)), "revived c2 must answer its own call");
        assert!(!expr1_fired, "dropped c1's ExprId must not receive c2's update");
        assert_eq!(expr2_val, Some(Value::I64(12)));

        drop(c2);
        gx.shutdown().await;
    }
    Ok(())
}

#[tokio::test(flavor = "current_thread")]
async fn wake_readers_and_notify_skip_parked_roots() -> Result<()> {
    let (gx, mut rx) = start_rt(false, true).await?;
    let _m = gx.compile(literal!("let mut g: i64 = 1;\nlet f = |c: i64| c + g;")).await?;
    gx.wait_idle().await?;
    let env = gx.get_env().await?;
    let g_id = env.lookup_bind(&ModPath::root(), &ModPath::from(["g"]))?.unwrap().1.id;
    let fv = lookup_val(&gx, "f").await?;

    let c1 = gx.compile_callable(fv.clone()).await?;
    let c1_expr = c1.expr;
    gx.wait_idle().await?;
    c1.call(ValArray::from_iter_exact([Value::I64(5)].into_iter())).await?;
    gx.wait_idle().await?;
    while rx.try_recv().is_ok() {}

    drop(c1);
    gx.wait_idle().await?;
    assert_eq!(parked_count(&gx).await?, 1);

    // Mutating the captured variable must not schedule or emit updates for the
    // parked root, and `notify_set` / `has_live_reader` must ignore parked roots.
    gx.set(g_id, Value::I64(2))?;
    gx.wait_idle().await?;
    gx.set(g_id, Value::I64(3))?;
    gx.wait_idle().await?;

    while let Ok(mut b) = rx.try_recv() {
        for e in b.drain(..) {
            if let GXEvent::Updated(id, v) = e {
                assert_ne!(id, c1_expr, "parked root emitted {v} on capture change");
            }
        }
    }

    let (parked_only_live, scheduled_after_notify) = gx
        .with_ctx(move |ctx| {
            let parked_root =
                *ctx.rt.parked_roots.iter().next().expect("one parked root");
            let synthetic = BindId::new();
            ctx.rt.ref_var(
                synthetic,
                Reader { root: parked_root, boundary: None, late: true, read: None },
            );
            let live = ctx.rt.has_live_reader(&synthetic);
            ctx.rt.notify_set(ctx.rt.var_of(synthetic));
            let scheduled = ctx.rt.updated.contains_key(&parked_root);
            ctx.rt.unref_var(
                synthetic,
                Reader { root: parked_root, boundary: None, late: true, read: None },
            );
            (live, scheduled)
        })
        .await?;
    assert!(!parked_only_live, "parked-only reader must not count as live");
    assert!(!scheduled_after_notify, "notify_set must skip parked roots");

    // Exercise `GX::wake_readers` via `GX::deliver_custom`: a synthetic custom
    // variable watched by both a live root and the parked root must mark the
    // live boundary and skip the parked boundary.
    let live_boundary = BoundaryRef::new(None);
    let parked_boundary = BoundaryRef::new(None);
    let live_root = _m.exprs.last().context("no module expr")?.id;
    let synthetic_custom = BindId::new();
    let (cycle_before, parked_root) = gx
        .with_ctx({
            let live_b = live_boundary.clone();
            let parked_b = parked_boundary.clone();
            move |ctx| {
                let parked_root =
                    *ctx.rt.parked_roots.iter().next().expect("one parked root");
                let before = ctx.rt.cycle();
                ctx.rt.ref_var(
                    synthetic_custom,
                    Reader {
                        root: live_root,
                        boundary: Some(live_b),
                        late: true,
                        read: None,
                    },
                );
                ctx.rt.ref_var(
                    synthetic_custom,
                    Reader {
                        root: parked_root,
                        boundary: Some(parked_b),
                        late: true,
                        read: None,
                    },
                );
                ctx.rt.spawn(async move {
                    (
                        synthetic_custom,
                        Box::new(Value::Null) as Box<dyn CustomBuiltinType>,
                    )
                });
                (before, parked_root)
            }
        })
        .await?;
    gx.wait_idle().await?;
    let cycle_after = gx
        .with_ctx({
            let live_b = live_boundary.clone();
            let parked_b = parked_boundary.clone();
            move |ctx| {
                ctx.rt.unref_var(
                    synthetic_custom,
                    Reader {
                        root: live_root,
                        boundary: Some(live_b),
                        late: true,
                        read: None,
                    },
                );
                ctx.rt.unref_var(
                    synthetic_custom,
                    Reader {
                        root: parked_root,
                        boundary: Some(parked_b),
                        late: true,
                        read: None,
                    },
                );
                ctx.rt.cycle()
            }
        })
        .await?;
    assert!(
        (cycle_before..=cycle_after).any(|c| live_boundary.marked(c)),
        "GX::wake_readers must mark live readers on custom delivery"
    );
    assert!(
        !(cycle_before..=cycle_after).any(|c| parked_boundary.marked(c)),
        "GX::wake_readers must skip parked roots on custom delivery"
    );

    // Reviving picks up the latest capture value (3) without re-firing mount 0's arg (5).
    let c2 = gx.compile_callable(fv).await?;
    let c2_ans = c2.answer;
    gx.wait_idle().await?;
    while rx.try_recv().is_ok() {}
    c2.call_answered(ValArray::from_iter_exact([Value::I64(10)].into_iter()))?;
    let got = timeout(Duration::from_secs(5), async {
        while let Some(mut b) = rx.recv().await {
            for e in b.drain(..) {
                if let GXEvent::Updated(id, v) = e
                    && id == c2_ans
                {
                    return Some(v);
                }
            }
        }
        None
    })
    .await?
    .context("c2 did not answer")?;
    assert_eq!(got, Value::I64(13));

    drop(c2);
    gx.shutdown().await;
    Ok(())
}

#[tokio::test(flavor = "current_thread")]
async fn per_lambda_cap_evicts_excess_in_runtime() -> Result<()> {
    let (gx, _rx) = start_rt(false, true).await?;
    let before_m = gx.env_stats().await?.store_len;
    let m = gx.compile(literal!("let f = |c: i64| c + 1;")).await?;
    gx.wait_idle().await?;
    let fv = lookup_val(&gx, "f").await?;
    let base_store = gx.env_stats().await?.store_len;

    // Measure store entries held by a single parked instance.
    let one = gx.compile_callable(fv.clone()).await?;
    gx.wait_idle().await?;
    drop(one);
    gx.wait_idle().await?;
    let per_instance = gx.env_stats().await?.store_len - base_store;
    assert!(per_instance > 0);

    // Mount MAX_PARKED_PER_LAMBDA + 6 simultaneously, then drop all of them.
    let mut live = Vec::with_capacity(MAX_PARKED_PER_LAMBDA + 6);
    for _ in 0..(MAX_PARKED_PER_LAMBDA + 6) {
        live.push(gx.compile_callable(fv.clone()).await?);
    }
    gx.wait_idle().await?;
    drop(live);
    gx.wait_idle().await?;

    assert_eq!(parked_count(&gx).await?, MAX_PARKED_PER_LAMBDA);
    assert_eq!(
        gx.env_stats().await?.store_len,
        base_store + MAX_PARKED_PER_LAMBDA * per_instance
    );

    // Dropping the defining statement evicts every parked entry for `f`.
    drop(m);
    gx.wait_idle().await?;
    assert_eq!(parked_count(&gx).await?, 0);
    assert_eq!(gx.env_stats().await?.store_len, before_m);

    gx.shutdown().await;
    Ok(())
}

#[tokio::test(flavor = "current_thread")]
async fn lambda_delete_and_module_retirement_evict_parked_callables() -> Result<()> {
    // 1. Lambda::delete via dropping the compiled root holding the lambda.
    let (gx, _rx) = start_rt(false, true).await?;
    let base = gx.env_stats().await?;
    let m = gx.compile(literal!("let f = |c: i64| c * 2;")).await?;
    gx.wait_idle().await?;
    let fv = lookup_val(&gx, "f").await?;
    let c = gx.compile_callable(fv).await?;
    gx.wait_idle().await?;
    drop(c);
    gx.wait_idle().await?;
    assert_eq!(parked_count(&gx).await?, 1);

    drop(m);
    gx.wait_idle().await?;
    assert_eq!(parked_count(&gx).await?, 0);
    let after = gx.env_stats().await?;
    assert_eq!(after.store_len, base.store_len);
    assert_eq!(after.ref_var_keys, base.ref_var_keys);
    assert_eq!(after.nodes_len, base.nodes_len);
    assert_eq!(after.lambda_defs_len, base.lambda_defs_len);

    // 2. Dynamic module reload retires old module's lambdas and evicts parked callables.
    let dyn_m = gx
        .compile(literal!(
            "let mut src: string = \"let f = |c: i64| c + 1\";\n\
             mod dm dynamic {\n\
                 sig { val f: fn(i64) -> i64 };\n\
                 source src\n\
             };\n\
             let cur = dm::f;"
        ))
        .await?;
    gx.wait_idle().await?;
    let env = gx.get_env().await?;
    let src_id =
        env.lookup_bind(&ModPath::root(), &ModPath::from(["src"]))?.unwrap().1.id;
    let f1 = lookup_val(&gx, "cur").await?;
    let c1 = gx.compile_callable(f1).await?;
    gx.wait_idle().await?;
    drop(c1);
    gx.wait_idle().await?;
    assert_eq!(parked_count(&gx).await?, 1);

    // Reload the dynamic module with new source -> old load retires -> parked c1 evicted.
    gx.set(src_id, Value::String(ArcStr::from("let f = |c: i64| c + 100")))?;
    gx.wait_idle().await?;
    assert_eq!(
        parked_count(&gx).await?,
        0,
        "reloading a dynamic module must evict parked callables from the retired load"
    );

    drop(dyn_m);
    gx.shutdown().await;
    Ok(())
}

#[tokio::test(flavor = "current_thread")]
async fn revived_callable_resets_state_identically_to_fresh_compile() -> Result<()> {
    async fn run_seq(reuse: bool, disable_fusion: bool) -> Result<Vec<Value>> {
        let (gx, mut rx) = start_rt(disable_fusion, reuse).await?;
        let _m = gx
            .compile(literal!(
                "let mut g: i64 = 10;\n\
                 let f = |c: i64| {\n\
                     let mut acc = 0;\n\
                     on c { acc <- acc + c + g };\n\
                     acc\n\
                 };"
            ))
            .await?;
        gx.wait_idle().await?;
        let env = gx.get_env().await?;
        let g_id =
            env.lookup_bind(&ModPath::root(), &ModPath::from(["g"]))?.unwrap().1.id;
        let fv = lookup_val(&gx, "f").await?;
        let mut out = Vec::new();
        for round in 0..2 {
            let c = gx.compile_callable(fv.clone()).await?;
            let expr = c.expr;
            gx.wait_idle().await?;
            while rx.try_recv().is_ok() {}
            for a in [1i64, 2] {
                c.call(ValArray::from_iter_exact([Value::I64(a)].into_iter())).await?;
                let v = timeout(Duration::from_secs(5), async {
                    while let Some(mut b) = rx.recv().await {
                        for e in b.drain(..) {
                            if let GXEvent::Updated(id, v) = e
                                && id == expr
                            {
                                return Some(v);
                            }
                        }
                    }
                    None
                })
                .await?
                .context("callable did not emit updated acc")?;
                out.push(v);
            }
            drop(c);
            gx.wait_idle().await?;
            if round == 0 {
                gx.set(g_id, Value::I64(100))?;
                gx.wait_idle().await?;
            }
        }
        gx.shutdown().await;
        Ok(out)
    }

    for disable_fusion in [false, true] {
        let fresh = run_seq(false, disable_fusion).await?;
        let reused = run_seq(true, disable_fusion).await?;
        assert_eq!(
            fresh, reused,
            "revived callable diverged from fresh compile (fusion_disabled={disable_fusion})"
        );
        // Round 0 (g=10): call(1) -> 11, call(2) -> 23; Round 1 (g=100, acc reset to 0): call(1) -> 101, call(2) -> 203.
        assert_eq!(
            reused,
            vec![Value::I64(11), Value::I64(23), Value::I64(101), Value::I64(203)]
        );
    }
    Ok(())
}

#[tokio::test(flavor = "current_thread")]
async fn dynamic_unbound_parks_only_when_virgin_and_matches_fresh() -> Result<()> {
    for disable_fusion in [false, true] {
        // 1. Virgin `DynamicUnbound` inside an untaken select arm (`press_cb` pattern):
        //    parks when unclicked, revives cleanly, executes dynamically when clicked,
        //    and falls back to non-parked (`DynamicBound`) when dropped after clicking.
        async fn run_press(
            disable_fusion: bool,
            reuse: bool,
        ) -> Result<(Vec<Value>, usize, usize)> {
            let (gx, mut rx) = start_rt(disable_fusion, reuse).await?;
            let m = gx
                .compile(literal!(
                    "let mut g: i64 = 10;\n\
                     let mut out: i64 = 0;\n\
                     let on_press: [fn(null) -> i64, null] = |u: null| on u { out <- out + g; out + g };\n\
                     let press_cb = select on_press {\n\
                         null as _ => null,\n\
                         f => |btn: i64| on btn {\n\
                             select btn { 1 => f(null), _ => 0 }\n\
                         }\n\
                     };\n\
                     let mut bot_f: fn(i64) -> i64 = never();\n\
                     let top_unbound = |c: i64| bot_f(c);"
                ))
                .await?;
            gx.wait_idle().await?;
            let env = gx.get_env().await?;
            let g_id =
                env.lookup_bind(&ModPath::root(), &ModPath::from(["g"]))?.unwrap().1.id;
            let press_fv = lookup_val(&gx, "press_cb").await?;
            let top_fv = lookup_val(&gx, "top_unbound").await?;

            // Mount 0: click non-f arm (btn = 2), drop -> `f(null)` stayed virgin DynamicUnbound.
            let c0 = gx.compile_callable(press_fv.clone()).await?;
            gx.wait_idle().await?;
            c0.call(ValArray::from_iter_exact([Value::I64(2)].into_iter())).await?;
            gx.wait_idle().await?;
            drop(c0);
            gx.wait_idle().await?;
            let parked_after_unclicked = parked_count(&gx).await?;

            // Mutate standing capture while parked.
            gx.set(g_id, Value::I64(25))?;
            gx.wait_idle().await?;

            // Mount 1: revive, now click btn = 1 (dynamically binds `f(null)`) and btn = 1 again.
            let c1 = gx.compile_callable(press_fv).await?;
            let c1_expr = c1.expr;
            gx.wait_idle().await?;
            while rx.try_recv().is_ok() {}
            let mut out = Vec::new();
            for btn in [1i64, 2, 1] {
                c1.call(ValArray::from_iter_exact([Value::I64(btn)].into_iter())).await?;
                let v = timeout(Duration::from_secs(5), async {
                    while let Some(mut b) = rx.recv().await {
                        for e in b.drain(..) {
                            if let GXEvent::Updated(id, v) = e
                                && id == c1_expr
                            {
                                return Some(v);
                            }
                        }
                    }
                    None
                })
                .await?
                .context("press_cb did not emit")?;
                out.push(v);
            }
            // Drop after clicking: now `DynamicBound`, so must NOT park.
            drop(c1);
            gx.wait_idle().await?;
            let parked_after_clicked = parked_count(&gx).await?;

            // Top-level `DynamicUnbound` whose `f` stayed bottom after a fired arg
            // stores an arg value / non-phantom resident and must NOT park.
            let t0 = gx.compile_callable(top_fv).await?;
            gx.wait_idle().await?;
            t0.call(ValArray::from_iter_exact([Value::I64(42)].into_iter())).await?;
            gx.wait_idle().await?;
            drop(t0);
            gx.wait_idle().await?;
            assert_eq!(
                parked_count(&gx).await?,
                0,
                "DynamicUnbound with stored arg must not park (fusion_disabled={disable_fusion})"
            );

            drop(m);
            gx.wait_idle().await?;
            assert_eq!(parked_count(&gx).await?, 0);
            gx.shutdown().await;
            Ok((out, parked_after_unclicked, parked_after_clicked))
        }

        let (fresh_out, fresh_p0, fresh_p1) = run_press(disable_fusion, false).await?;
        let (reused_out, reused_p0, reused_p1) = run_press(disable_fusion, true).await?;
        assert_eq!(fresh_p0, 0);
        assert_eq!(fresh_p1, 0);
        assert_eq!(
            reused_p0, 1,
            "unclicked press_cb with virgin DynamicUnbound must park (fusion_disabled={disable_fusion})"
        );
        assert_eq!(
            reused_p1, 0,
            "clicked press_cb (DynamicBound) must not park (fusion_disabled={disable_fusion})"
        );
        assert_eq!(
            fresh_out, reused_out,
            "revived press_cb diverged from fresh compile (fusion_disabled={disable_fusion})"
        );
        assert_eq!(reused_out, vec![Value::I64(25), Value::I64(0), Value::I64(50)]);
    }
    Ok(())
}
