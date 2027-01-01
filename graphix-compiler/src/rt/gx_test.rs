use super::*;
use crate::rt::{
    GXRt,
    debug::{
        Client, Debugger,
        proto::{Command, Reply},
    },
};
use arcstr::literal;
use tokio::time::timeout;

/// Pins `c-debug-05`: while held (`pause`), `GX::run` stops polling bounded
/// `var_watches` channels so backpressure holds until `continue`.
#[tokio::test(flavor = "multi_thread", worker_threads = 2)]
async fn held_runtime_does_not_poll_watch_channel() -> Result<()> {
    static VAR_BATCH: std::sync::LazyLock<Pool<Vec<(BindId, Value)>>> =
        std::sync::LazyLock::new(|| Pool::new(8, 64));

    let ctx = GXRt::new_state()?;
    let (tx, mut rx) = tmpsc::channel(64);
    let gx = GXConfig::builder(ctx, tx).build()?.start().await?;
    let comp = gx.compile(literal!("let n = 0;\nn")).await?;
    let out = comp.exprs.last().unwrap().id;
    let n_id =
        comp.env.lookup_bind(&ModPath::root(), &ModPath::from_iter(["n"]))?.unwrap().1.id;

    // Wait for initial 0 delivery
    loop {
        let batch = timeout(Duration::from_secs(5), rx.recv()).await?.unwrap();
        if batch
            .iter()
            .any(|e| matches!(e, GXEvent::Updated(id, Value::I64(0)) if *id == out))
        {
            break;
        }
    }

    let (mut wtx, wrx) = futures::channel::mpsc::channel(2);
    gx.with_ctx(move |ctx| ctx.rt.watch_var(wrx)).await?;

    let debugger = Debugger::new(gx.clone());
    let (ours, theirs) = tokio::io::duplex(1 << 16);
    let served = tokio::spawn(async move { debugger.serve(theirs).await });
    let mut client = Client::connect(ours).await?;
    assert!(matches!(client.request(Command::Pause).await?, Reply::Paused { .. }));

    let mut filled = 0usize;
    for i in 1..=16i64 {
        let mut batch = VAR_BATCH.take();
        batch.push((n_id, Value::I64(i)));
        match wtx.try_send(batch) {
            Ok(()) => filled += 1,
            Err(e) if e.is_full() => break,
            Err(e) => bail!("unexpected watch error: {e}"),
        }
    }
    assert!(filled <= 4, "bounded watch channel should saturate, filled {filled}");

    // Round-trip a debugger command while paused; channel must remain full
    assert!(
        matches!(client.request(Command::Info).await?, Reply::Info { info } if info.held)
    );
    let mut probe = VAR_BATCH.take();
    probe.push((n_id, Value::I64(999)));
    assert!(
        wtx.try_send(probe).is_err_and(|e| e.is_full()),
        "held runtime must not drain watch channels"
    );

    assert!(matches!(client.request(Command::Continue).await?, Reply::Running));
    loop {
        let batch = timeout(Duration::from_secs(5), rx.recv()).await?.unwrap();
        if batch.iter().any(
            |e| matches!(e, GXEvent::Updated(id, Value::I64(v)) if *id == out && *v >= 1),
        ) {
            break;
        }
    }

    drop(wtx);
    drop(client);
    let _ = served.await?;
    drop(comp);
    gx.shutdown().await;
    Ok(())
}

/// Compiling a callable visits as many map entries beside 5 unrelated
/// definitions as beside 300, and leaves no `Type::TVar` in the context's maps
/// or in the callable's nodes.
#[tokio::test(flavor = "current_thread")]
async fn compile_callable_zonk_cost_is_o1_and_leaves_no_tvars() -> Result<()> {
    use std::fmt::Write as _;

    async fn measure_for(
        unrelated: usize,
        disable_fusion: bool,
    ) -> Result<Vec<(&'static str, usize)>> {
        let ctx = GXRt::new_state()?;
        let (tx, mut rx) = tmpsc::channel(256);
        let mut flags = BitFlags::from(CFlag::BindBuiltins);
        if disable_fusion {
            flags |= CFlag::FusionDisabled;
        }
        let gx = GXConfig::builder(ctx, tx).flags(flags).build()?.start().await?;

        let mut src = String::new();
        for i in 0..unrelated {
            writeln!(src, "let u{i} = |x: i64| -> i64 {{ let a = x + {i}; a * 2 }};")?;
        }
        writeln!(
            src,
            "trait Sh {{ val sh: fn(self) -> i64 }};\n\
             impl Sh for i64 {{ let sh = |x| x * 10 }};\n\
             impl Sh for string {{ let sh = |s| 99 }};\n\
             let mut acc: i64 = 0;\n\
             let simple = |x: i64| -> i64 x + 1;\n\
             let contra = |v| {{ acc <- v; acc }};\n\
             let nested_poly = |x: i64| {{ let id = |a| a; (id(x), id(\"ok\")) }};\n\
             let defaulted = |#d = {{ let k = 10; let g = |y: i64| -> i64 y + k; g(5) }}, x: i64| -> i64 x + d;\n\
             let union_trait = |x: [i64, string]| Sh::sh(x);\n\
             let byref_cell = |x: i64| {{ let r = &mut (x + 1); *r }};\n\
             let rec countdown = |#step = 1, n: i64| -> i64 select n {{ 0 => 0, _ => countdown(n - step) }};\n\
             let with_catch = |x: [i64, null]| {{ let mut caught = 0; catch(e) caught <- e ~ 1; x? + 1 }};\n\
             let mk = |k: i64| |x: i64| -> i64 x + k;\n\
             let from_factory = mk(10);"
        )?;
        let _m = gx.compile(ArcStr::from(src)).await?;
        let env = gx.get_env().await?;

        let cases: &[(&'static str, Value, Value)] = &[
            ("simple", Value::I64(4), Value::I64(5)),
            ("contra", Value::I64(7), Value::I64(7)),
            (
                "nested_poly",
                Value::I64(3),
                crate::rep::tuple([Value::I64(3), Value::String(literal!("ok"))]),
            ),
            ("defaulted", Value::I64(2), Value::I64(17)),
            ("union_trait", Value::I64(6), Value::I64(60)),
            ("byref_cell", Value::I64(9), Value::I64(10)),
            ("countdown", Value::I64(3), Value::I64(0)),
            ("with_catch", Value::I64(4), Value::I64(5)),
            ("from_factory", Value::I64(8), Value::I64(18)),
        ];

        let mut counts = Vec::with_capacity(cases.len());
        let mut held = Vec::with_capacity(cases.len());
        for &(name, ref arg, ref expected) in cases {
            let r = gx
                .compile_ref_by_name(&env, &Scope::root(), &ModPath::from([name]))
                .await?;
            let fv = r.last.clone().with_context(|| format!("{name} has no value"))?;
            crate::input::ZONK_MAP_ENTRIES.with(|n| n.set(0));
            let c = gx.compile_callable(fv).await?;
            let zonked = crate::input::ZONK_MAP_ENTRIES.with(|n| n.get());
            counts.push((name, zonked));
            assert!(
                !crate::typ::Type::Fn(crate::TypArc::new(c.typ.clone())).has_tvar(),
                "callable `{name}` ftype retained a TVar: {:?}",
                c.typ
            );
            // Verify zero TVars survive in any context map.
            gx.with_ctx(|ctx| {
                crate::input::assert_maps_zonked_since(
                    &ctx.cx,
                    BindId::from_inner(0),
                    crate::LambdaId::from_inner(0),
                );
            })
            .await?;
            gx.wait_settled().await?;
            while rx.try_recv().is_ok() {}
            c.call(ValArray::from_iter_exact([arg.clone()].into_iter())).await?;
            let cid = c.expr;
            let got = timeout(Duration::from_secs(5), async {
                while let Some(mut b) = rx.recv().await {
                    for e in b.drain(..) {
                        if let GXEvent::Updated(id, v) = e
                            && id == cid
                        {
                            return Some(v);
                        }
                    }
                }
                None
            })
            .await?
            .with_context(|| format!("{name} callable did not answer"))?;
            assert_eq!(&got, expected, "unexpected answer for callable `{name}`");
            held.push(c);
        }
        drop(held);
        gx.wait_settled().await?;
        gx.shutdown().await;
        Ok(counts)
    }

    for disable_fusion in [false, true] {
        let small = measure_for(5, disable_fusion).await?;
        let large = measure_for(300, disable_fusion).await?;
        assert_eq!(small.len(), large.len());
        for ((name_s, cnt_s), (name_l, cnt_l)) in small.iter().zip(large.iter()) {
            assert_eq!(name_s, name_l);
            assert_eq!(
                cnt_s, cnt_l,
                "compile_callable zonk work for `{name_s}` (fusion_disabled={disable_fusion}) \
                 scaled with unrelated defs: small={cnt_s}, large={cnt_l}"
            );
        }
    }
    Ok(())
}

#[tokio::test(flavor = "current_thread")]
async fn with_batch_compile_refs_props_and_reconcile_sync() -> Result<()> {
    crate::props! {
        struct WidgetProps {
            count: i64,
            label: ArcStr,
        }
    }

    let ctx = GXRt::new_state()?;
    let (tx, mut rx) = tmpsc::channel(256);
    let gx = GXConfig::builder(ctx, tx).build()?.start().await?;
    let _m = gx
        .compile(literal!(
            "let mut count: i64 = 10;\n\
             let mut label: string = \"hi\";\n\
             let h1 = |x: i64| x + count;\n\
             let h2 = |x: i64| x * 2;\n\
             let w = { count: &count, label: &label, on_click: &h1, alt: &h2 };\n\
             let items = [&count, &label];"
        ))
        .await?;
    gx.wait_idle().await?;
    let env = gx.get_env().await?;
    let count_id =
        env.lookup_bind(&ModPath::root(), &ModPath::from(["count"]))?.unwrap().1.id;
    let label_id =
        env.lookup_bind(&ModPath::root(), &ModPath::from(["label"]))?.unwrap().1.id;

    // 1. Async compile_refs, compile_fields, and props!::compile.
    let refs = gx.compile_refs([count_id, label_id]).await?;
    assert_eq!(refs.len(), 2);
    assert_eq!(refs[0].last, Some(Value::I64(10)));
    assert_eq!(refs[1].last, Some(Value::String(literal!("hi"))));
    drop(refs);

    let w_ref =
        gx.compile_ref_by_name(&env, &Scope::root(), &ModPath::from(["w"])).await?;
    let w_val = w_ref.last.clone().context("w has no value")?;
    let f_refs = gx.compile_fields(&w_val, &["count", "label"]).await?;
    assert_eq!(f_refs.len(), 2);
    assert_eq!(f_refs[0].last, Some(Value::I64(10)));
    assert_eq!(f_refs[1].last, Some(Value::String(literal!("hi"))));
    drop(f_refs);
    assert!(gx.compile_fields(&w_val, &["missing"]).await.is_err());
    assert!(gx.compile_fields(&Value::I64(7), &["count"]).await.is_err());
    assert!(gx.compile_fields(&w_val, &[]).await?.is_empty());

    let async_props = WidgetProps::compile(&gx, &w_val).await?;
    assert_eq!(async_props.count.t, Some(10));
    assert_eq!(async_props.label.t.as_deref(), Some("hi"));
    drop(async_props);
    gx.wait_idle().await?;

    // 2. Whole-tree sync compile in one GXHandle::with_batch RTT.
    let rebuilds_before = gx.control().rebuilds();
    let expected_ctl = gx.control().id();
    let (mut sync_props, items_out, _h_ref, handler) = gx
        .with_batch({
            let env = env.clone();
            let w_val = w_val.clone();
            move |b| -> Result<_> {
                assert_eq!(b.handle().control().id(), expected_ctl);
                let _ = b.ctx().env.by_id.len();
                let props = WidgetProps::compile_in(b, &w_val)?;
                let h_ref = b.compile_field(&w_val, "on_click")?;
                let alt_ref = b.compile_field(&w_val, "alt")?;
                let items_ref = b.compile_ref_by_name(
                    &env,
                    &Scope::root(),
                    &ModPath::from(["items"]),
                )?;
                let mut children: Vec<(Value, Ref)> = Vec::new();
                let raw_items: LPooled<Vec<Value>> = match items_ref.last.clone() {
                    Some(Value::Array(a)) => a.iter().cloned().collect(),
                    other => bail!("unexpected items: {other:?}"),
                };
                crate::rt::reconcile_sync(&mut children, raw_items, |v| {
                    let bid = v.cast_to::<BindId>()?;
                    b.compile_ref(bid)
                })?;

                let h1_val = h_ref.last.clone().context("h1 missing")?;
                let h2_val = alt_ref.last.clone().context("h2 missing")?;
                let mut cur = Some(b.compile_callable(h1_val.clone())?);
                assert!(b.update_callable(&mut cur, &h1_val)?.is_none());
                assert!(b.update_callable(&mut cur, &h2_val)?.is_some());
                assert!(b.update_callable(&mut cur, &h1_val)?.is_some());
                let cleared = b.update_callable(&mut cur, &Value::Null)?;
                assert!(cleared.is_some() && cur.is_none());
                let _ = b.update_callable(&mut cur, &h1_val)?;
                Ok((props, children, h_ref, cur.expect("handler compiled")))
            }
        })
        .await??;
    assert_eq!(sync_props.count.t, Some(10));
    assert_eq!(sync_props.label.t.as_deref(), Some("hi"));
    assert_eq!(items_out.len(), 2);
    assert!(gx.control().rebuilds() > rebuilds_before);

    // Ref-only with_batch bumps rebuilds() exactly once regardless of ref count.
    let before = gx.control().rebuilds();
    let batch_refs = gx
        .with_batch(move |b| -> Result<Vec<Ref>> {
            let mut out = Vec::with_capacity(10);
            for _ in 0..10 {
                out.push(b.compile_ref(count_id)?);
            }
            Ok(out)
        })
        .await??;
    assert_eq!(gx.control().rebuilds(), before + 1);
    drop(batch_refs);

    // Verify compiled refs and callable work live.
    gx.wait_idle().await?;
    while rx.try_recv().is_ok() {}
    gx.set(count_id, Value::I64(42))?;
    gx.wait_idle().await?;
    let mut saw_count = false;
    while let Ok(mut b) = rx.try_recv() {
        for e in b.drain(..) {
            if let GXEvent::Updated(id, v) = e
                && sync_props.update(id, &v)?
            {
                saw_count = true;
            }
        }
    }
    assert!(saw_count);
    assert_eq!(sync_props.count.t, Some(42));

    let ans_id = handler.answer;
    handler.call_answered(ValArray::from_iter_exact([Value::I64(5)].into_iter()))?;
    let ans = timeout(Duration::from_secs(5), async {
        while let Some(mut b) = rx.recv().await {
            for e in b.drain(..) {
                if let GXEvent::Updated(id, v) = e
                    && id == ans_id
                {
                    return Some(v);
                }
            }
        }
        None
    })
    .await?
    .context("handler did not answer")?;
    assert_eq!(ans, Value::I64(47));

    drop(handler);
    drop(sync_props);
    drop(items_out);
    drop(w_ref);
    gx.shutdown().await;
    Ok(())
}

#[tokio::test(flavor = "current_thread")]
async fn with_batch_partial_failure_keeps_earlier_refs_and_cleans_up() -> Result<()> {
    let ctx = GXRt::new_state()?;
    ctx.control.set_callable_reuse(false);
    let (tx, mut rx) = tmpsc::channel(256);
    let gx = GXConfig::builder(ctx, tx).build()?.start().await?;
    let _m = gx
        .compile(literal!(
            "let mut x: i64 = 1;\n\
             let mut y: i64 = 2;\n\
             let ok_fn = |a: i64| a + x;\n\
             let bad_poly = |a| a;"
        ))
        .await?;
    gx.wait_idle().await?;
    let env = gx.get_env().await?;
    let x_id = env.lookup_bind(&ModPath::root(), &ModPath::from(["x"]))?.unwrap().1.id;
    let y_id = env.lookup_bind(&ModPath::root(), &ModPath::from(["y"]))?.unwrap().1.id;
    let ok_val = gx
        .compile_ref_by_name(&env, &Scope::root(), &ModPath::from(["ok_fn"]))
        .await?
        .last
        .clone()
        .context("ok_fn missing")?;
    let bad_val = gx
        .compile_ref_by_name(&env, &Scope::root(), &ModPath::from(["bad_poly"]))
        .await?
        .last
        .clone()
        .context("bad_poly missing")?;
    gx.wait_idle().await?;

    // 1. Failing compile_callable rolls back drop_deferred() without unregistering
    // earlier compile_ref_direct refs in the same batch.
    let (rx_ref, ry_ref) = gx
        .with_batch({
            let bad_val = bad_val.clone();
            move |b| -> Result<(Ref, Ref)> {
                let r1 = b.compile_ref(x_id)?;
                let r2 = b.compile_ref(y_id)?;
                assert!(b.compile_callable(bad_val).is_err());
                Ok((r1, r2))
            }
        })
        .await??;
    gx.wait_idle().await?;
    while rx.try_recv().is_ok() {}
    gx.set(x_id, Value::I64(11))?;
    gx.set(y_id, Value::I64(22))?;
    gx.wait_idle().await?;
    let mut got_x = None;
    let mut got_y = None;
    while let Ok(mut b) = rx.try_recv() {
        for e in b.drain(..) {
            if let GXEvent::Updated(id, v) = e {
                if id == rx_ref.id {
                    got_x = Some(v);
                } else if id == ry_ref.id {
                    got_y = Some(v);
                }
            }
        }
    }
    assert_eq!(got_x, Some(Value::I64(11)));
    assert_eq!(got_y, Some(Value::I64(22)));
    drop(rx_ref);
    drop(ry_ref);
    gx.wait_idle().await?;

    // 2. Returning Err from with_batch drops partial refs and callables cleanly
    // without deadlocking or leaking registry entries, leaving runtime healthy.
    let base = gx.env_stats().await?;
    let failed: Result<()> = gx
        .with_batch({
            let ok_val = ok_val.clone();
            let bad_val = bad_val.clone();
            move |b| {
                let _r1 = b.compile_ref(x_id)?;
                let _r2 = b.compile_ref(y_id)?;
                let _c1 = b.compile_callable(ok_val)?;
                let _c2 = b.compile_callable(bad_val)?;
                Ok(())
            }
        })
        .await?;
    assert!(failed.is_err());
    gx.wait_idle().await?;
    assert_eq!(gx.env_stats().await?, base);

    // Runtime remains healthy after rollback.
    let c = gx.compile_callable(ok_val).await?;
    let ans_id = c.answer;
    gx.wait_idle().await?;
    while rx.try_recv().is_ok() {}
    c.call_answered(ValArray::from_iter_exact([Value::I64(9)].into_iter()))?;
    let ans = timeout(Duration::from_secs(5), async {
        while let Some(mut b) = rx.recv().await {
            for e in b.drain(..) {
                if let GXEvent::Updated(id, v) = e
                    && id == ans_id
                {
                    return Some(v);
                }
            }
        }
        None
    })
    .await?
    .context("callable failed after batch rollback")?;
    assert_eq!(ans, Value::I64(20));

    drop(c);
    gx.shutdown().await;
    Ok(())
}

#[tokio::test(flavor = "current_thread")]
async fn batch_delete_coalesces_env_events() -> Result<()> {
    let ctx = GXRt::new_state()?;
    let (tx, mut rx) = tmpsc::channel(256);
    let gx = GXConfig::builder(ctx, tx).build()?.start().await?;
    let _m = gx.compile(literal!("let x: i64 = 1;")).await?;
    gx.wait_idle().await?;
    let env = gx.get_env().await?;
    let x_id = env.lookup_bind(&ModPath::root(), &ModPath::from(["x"]))?.unwrap().1.id;
    let base = gx.env_stats().await?;

    let refs = gx.compile_refs(std::iter::repeat_n(x_id, 32)).await?;
    gx.wait_idle().await?;
    while rx.try_recv().is_ok() {}

    drop(refs);
    gx.wait_idle().await?;
    assert_eq!(gx.env_stats().await?, base);

    let mut env_events = 0usize;
    while let Ok(mut b) = rx.try_recv() {
        for e in b.drain(..) {
            if matches!(e, GXEvent::Env(_)) {
                env_events += 1;
            }
        }
    }
    assert!(env_events >= 1, "expected coalesced GXEvent::Env after delete");
    assert!(env_events < 32, "expected Env events to coalesce, got {env_events}");

    gx.shutdown().await;
    Ok(())
}
