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

/// Guards both halves of `(c-ctx-02)` and `(callable-04)`:
/// 1. Map entries zonked during `compile_callable` are O(1) in program size
///    (identical counts beside 5 vs 300 unrelated defs), failing immediately if
///    a full map scan returns.
/// 2. With map zonking omitted in `check_and_fuse_with` (leaving `node.zonk`
///    plus each inner bind's own `ZonkMark`), zero `Type::TVar`s survive across
///    `env.by_id`, `lambda_defs`, `builtin_bindings`, `open_uses`, or the
///    callable's node tree for monomorphic, contravariant, polymorphic-nested,
///    defaulted-label, union-trait, unnamed-`ByRef`, recursive, `catch`, and
///    factory-closure callables.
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
