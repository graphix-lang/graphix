//! The runtime's handle: settling, aborting, a check that panics, the
//! output flag of a compiled statement and the typing of an embedder's
//! writes.

use ahash::AHashMap;
use anyhow::{Context, Result, bail};
use arcstr::{ArcStr, literal};
use enumflags2::BitFlags;
use graphix_compiler::rt::{
    GXConfig, GXEvent, GXHandle, GXRt, TRef,
    debug::{
        Client, Debugger,
        proto::{Command, Outcome, Reply, When},
    },
    props,
};
use graphix_compiler::{
    Apply, BindId, BuiltIn, CFlag, CompileCtx, Effect, ExecCtx, Node, Notify, Scope,
    StopCause, TagValue, TypArc,
    expr::{
        Load, ModPath, ModuleResolver, Origin, Probes, Resolution, ResolverRef, VfsEntry,
        VfsResolver,
    },
    image::ImageBuf,
    rep,
    typ::FnType,
};
use netidx_core::{pack::PackError, path::Path};
use netidx_value::Value;
use poolshark::{global::GPooled, local::LPooled};
use std::{future::Future, pin::Pin, time::Duration};
use tokio::{sync::mpsc, time::timeout};

type Batch = GPooled<Vec<GXEvent>>;
type Watch = futures::channel::mpsc::Sender<GPooled<Vec<(BindId, Value)>>>;

async fn start(flags: BitFlags<CFlag>) -> Result<(GXHandle, mpsc::Receiver<Batch>)> {
    let ctx = GXRt::new_state()?;
    let (tx, rx) = mpsc::channel::<Batch>(100);
    let gx = GXConfig::builder(ctx, tx).flags(flags).build()?.start().await?;
    Ok((gx, rx))
}

/// A runtime holding one watch of its own, and the watch's sender.
async fn watched() -> Result<(GXHandle, Watch)> {
    let (gx, mut rx) = start(BitFlags::empty()).await?;
    tokio::spawn(async move { while rx.recv().await.is_some() {} });
    let (wtx, wrx) = futures::channel::mpsc::channel(1);
    gx.with_ctx(move |ctx| ctx.rt.watch_var(wrx)).await?;
    Ok((gx, wtx))
}

#[tokio::test(flavor = "multi_thread", worker_threads = 2)]
async fn settles_when_a_watch_ends() -> Result<()> {
    let (gx, wtx) = watched().await?;
    let settled = gx.wait_settled();
    tokio::pin!(settled);
    if timeout(Duration::from_millis(300), &mut settled).await.is_ok() {
        bail!("settled with a live watch")
    }
    drop(wtx);
    timeout(Duration::from_secs(3), &mut settled)
        .await
        .context("wait_settled did not answer after the only watch ended")??;
    Ok(())
}

/// A reply in flight holds `wait_replies` and a live watch does not; the
/// watch still holds `wait_settled`.
#[tokio::test(flavor = "multi_thread", worker_threads = 2)]
async fn replies_settle_beside_a_live_watch() -> Result<()> {
    let (gx, _wtx) = watched().await?;
    let (gate, opened) = tokio::sync::oneshot::channel::<()>();
    gx.with_ctx(move |ctx| {
        ctx.rt.spawn_var(async move {
            let _ = opened.await;
            (BindId::new(), Value::Null)
        })
    })
    .await?;
    let replies = gx.wait_replies();
    tokio::pin!(replies);
    if timeout(Duration::from_millis(300), &mut replies).await.is_ok() {
        bail!("replies settled with a call in flight")
    }
    let _ = gate.send(());
    timeout(Duration::from_secs(3), &mut replies)
        .await
        .context("wait_replies did not answer after the call replied")??;
    if timeout(Duration::from_millis(300), gx.wait_settled()).await.is_ok() {
        bail!("settled with a live watch")
    }
    Ok(())
}

#[tokio::test(flavor = "multi_thread", worker_threads = 2)]
async fn abort_answers_a_pending_settle() -> Result<()> {
    let (gx, _wtx) = watched().await?;
    let settled = gx.wait_settled();
    tokio::pin!(settled);
    if timeout(Duration::from_millis(300), &mut settled).await.is_ok() {
        bail!("settled with a live watch")
    }
    gx.abort();
    match timeout(Duration::from_secs(3), &mut settled).await {
        Err(_) => bail!("wait_settled still pending 3 s after abort()"),
        Ok(Ok(())) => bail!("an aborted runtime answered the settle"),
        Ok(Err(_)) => Ok(()),
    }
}

#[tokio::test]
async fn a_use_is_not_an_output() -> Result<()> {
    let ctx = GXRt::new_state()?;
    let (tx, _rx) = mpsc::channel::<Batch>(100);
    let vfs = [(Path::from("/m.gx"), VfsEntry::from(literal!("let x = 1")))];
    let gx = GXConfig::builder(ctx, tx)
        .resolvers(vec![VfsResolver::new(AHashMap::from_iter(vfs))])
        .build()?
        .start()
        .await?;
    let m = gx.compile(literal!("mod m")).await?;
    assert!(!m.exprs[0].output, "a mod statement is an output");
    let u = gx.compile(literal!("use m")).await?;
    assert!(!u.exprs[0].output, "a use statement is an output");
    let e = gx.compile(literal!("m::x + 1")).await?;
    assert!(e.exprs[0].output, "an expression is not an output");
    Ok(())
}

/// A resolver that panics: a bug in the check of one buffer.
#[derive(Debug)]
struct Panics;

impl ModuleResolver for Panics {
    fn resolve<'a>(
        &'a self,
        _: &'a ModPath,
        _: &'a triomphe::Arc<Origin>,
        _: &'a Path,
        _: &'a mut Vec<anyhow::Error>,
        _: Option<&'a Probes>,
    ) -> Pin<Box<dyn Future<Output = Resolution> + Send + Sync + 'a>> {
        Box::pin(async { panic!("a resolver bug") })
    }
}

/// A check that panics answers the panic, and the runtime checks and
/// compiles on.
#[tokio::test(flavor = "multi_thread")]
async fn a_panicking_check_leaves_the_runtime_checking() -> Result<()> {
    let (gx, _rx) = start(BitFlags::empty()).await?;
    let panics: ResolverRef = std::sync::Arc::new(Panics);
    let src = Load::Text(literal!("mod m;\nm::x\n"));
    let e = gx.check_with_resolvers(src, vec![panics], None).await.err();
    let e = e.context("a panicking check passed")?;
    assert!(format!("{e:#}").contains("the check panicked: a resolver bug"), "{e:#}");
    gx.check(Load::Text(literal!("let x = 1;\nx + 1\n")), None).await?;
    let c = gx.compile(literal!("1 + 1")).await?;
    assert!(c.exprs[0].output);
    Ok(())
}

/// A builtin whose binding panics: a bug in the check of a definition's
/// body.
struct PanicsAtBind;

impl BuiltIn for PanicsAtBind {
    const NAME: &str = "test_panics_at_bind";
    const EFFECT: Effect = Effect::Sync;

    fn init<'a, 'b, 'c, 'd>(
        _: &'a mut CompileCtx,
        _: &'a FnType,
        _: Option<&'d FnType>,
        _: &'b Scope,
        _: &'c [Node],
        _: graphix_compiler::expr::ExprId,
    ) -> Result<Box<dyn Apply>> {
        panic!("a builtin bug")
    }

    fn image_decode(
        _: &mut ExecCtx<'_>,
        _: &[Node],
        _: &mut &[u8],
    ) -> std::result::Result<Box<dyn Apply>, PackError> {
        Err(PackError::InvalidFormat)
    }
}

/// A check that panics inside a definition's body leaves no definition
/// open: the next check starts from an empty resolution scratch.
#[tokio::test(flavor = "multi_thread")]
async fn a_check_panicking_in_a_definition_leaves_none_open() -> Result<()> {
    let (gx, _rx) = start(CFlag::BindBuiltins.into()).await?;
    gx.with_ctx(|ctx| ctx.register_builtin::<PanicsAtBind>()).await??;
    let src = "let boom = |x: i64| -> i64 'test_panics_at_bind;\n\
               let f = |x: i64| boom(x);\nf(1)\n";
    let e = gx.check(Load::Text(ArcStr::from(src)), None).await.err();
    let e = e.context("a panicking check passed")?;
    assert!(format!("{e:#}").contains("the check panicked: a builtin bug"), "{e:#}");
    gx.check(Load::Text(literal!("let g = |x: i64| x + 1;\ng(1)\n")), None).await?;
    Ok(())
}

/// What `id` produced, from the receiver's last drain until the runtime
/// settles.
async fn produced(
    gx: &GXHandle,
    rx: &mut mpsc::Receiver<Batch>,
    id: graphix_compiler::expr::ExprId,
) -> Vec<Value> {
    let mut seen = vec![];
    let mut take = |mut b: Batch| {
        for e in b.drain(..) {
            if let GXEvent::Updated(i, v) = e
                && i == id
            {
                seen.push(v)
            }
        }
    };
    let settled = timeout(Duration::from_secs(30), gx.wait_settled());
    tokio::pin!(settled);
    loop {
        tokio::select! {
            r = &mut settled => {
                r.expect("the runtime settles").expect("the runtime lives");
                break;
            }
            b = rx.recv() => match b {
                Some(b) => take(b),
                None => break,
            },
        }
    }
    while let Ok(b) = rx.try_recv() {
        take(b)
    }
    seen
}

/// A string set into an `i64` binding read by a function (fused, or
/// node-walked) is refused, alone or in a set, and the runtime goes on.
async fn wrong_typed_set(flags: BitFlags<CFlag>) -> Result<()> {
    let (gx, mut rx) = start(flags).await?;
    let m = gx
        .compile(literal!(
            "let x: i64 = 0; let y: i64 = 0; let f = |a: i64| -> i64 a * 2 + 1; f(x) + y"
        ))
        .await?;
    let out = m.exprs.last().context("no result")?.id;
    produced(&gx, &mut rx, out).await;
    let env = gx.get_env().await?;
    let x = gx.compile_ref_by_name(&env, &Scope::root(), &ModPath::from(["x"])).await?;
    let y = gx.compile_ref_by_name(&env, &Scope::root(), &ModPath::from(["y"])).await?;
    gx.set(x.bid, Value::from("hello"))?;
    gx.set_many([(y.bid, Value::I64(10)), (x.bid, Value::from("hello"))])?;
    assert_eq!(produced(&gx, &mut rx, out).await, vec![], "a wrong-typed write landed");
    gx.set(x.bid, Value::I64(3))?;
    assert_eq!(produced(&gx, &mut rx, out).await, vec![Value::I64(7)]);
    Ok(())
}

#[tokio::test(flavor = "multi_thread", worker_threads = 2)]
async fn a_wrong_typed_set_is_refused_jit() -> Result<()> {
    wrong_typed_set(BitFlags::empty()).await
}

#[tokio::test(flavor = "multi_thread", worker_threads = 2)]
async fn a_wrong_typed_set_is_refused_interp() -> Result<()> {
    wrong_typed_set(CFlag::FusionDisabled.into()).await
}

/// A write through a place reference is checked by the root it makes.
#[tokio::test]
async fn a_wrong_typed_set_deref_is_refused() -> Result<()> {
    let (gx, mut rx) = start(BitFlags::empty()).await?;
    let m = gx.compile(literal!("let mut s = {a: 1, b: 2}; let r = &mut s.a; s")).await?;
    let sid = m.exprs[2].id;
    produced(&gx, &mut rx, sid).await;
    let env = gx.get_env().await?;
    let r = gx.compile_ref_by_name(&env, &Scope::root(), &ModPath::from(["r"])).await?;
    let cell = r.last.clone().context("r has no value")?.cast_to::<BindId>()?;
    gx.set_deref(cell, Value::from("hello"))?;
    assert_eq!(produced(&gx, &mut rx, sid).await, vec![], "a wrong-typed patch landed");
    gx.set_deref(cell, Value::I64(5))?;
    let st =
        rep::structure([(literal!("a"), Value::I64(5)), (literal!("b"), Value::I64(2))]);
    assert_eq!(produced(&gx, &mut rx, sid).await, vec![st]);
    // a writable reference to an expression is its own cell, of its own type
    let m = gx.compile(literal!("let c = &mut 0; let y = *c; y")).await?;
    let yid = m.exprs[2].id;
    produced(&gx, &mut rx, yid).await;
    let env = gx.get_env().await?;
    let c = gx.compile_ref_by_name(&env, &Scope::root(), &ModPath::from(["c"])).await?;
    let cell = c.last.clone().context("c has no value")?.cast_to::<BindId>()?;
    gx.set_deref(cell, Value::from("hello"))?;
    assert_eq!(produced(&gx, &mut rx, yid).await, vec![], "a wrong-typed write landed");
    gx.set_deref(cell, Value::I64(5))?;
    assert_eq!(produced(&gx, &mut rx, yid).await, vec![Value::I64(5)]);
    Ok(())
}

/// A write through a `Ref` lands though the `Ref` drops before the write
/// is applied: the drop deletes the reference node, never the write.
#[tokio::test(flavor = "multi_thread", worker_threads = 2)]
async fn a_write_through_a_dropped_ref_lands() -> Result<()> {
    let (gx, mut rx) = start(BitFlags::empty()).await?;
    let m = gx.compile(literal!("let x: i64 = 0; x")).await?;
    let out = m.exprs.last().context("no result")?.id;
    produced(&gx, &mut rx, out).await;
    let env = gx.get_env().await?;
    let bid =
        gx.compile_ref_by_name(&env, &Scope::root(), &ModPath::from(["x"])).await?.bid;
    for i in 1..=300i64 {
        let mut r = gx.compile_ref(bid).await?;
        r.set(i)?;
        drop(r);
        let arrived = timeout(Duration::from_secs(5), async {
            loop {
                let Some(mut b) = rx.recv().await else { return false };
                for e in b.drain(..) {
                    if let GXEvent::Updated(id, Value::I64(n)) = e
                        && id == out
                        && n == i
                    {
                        return true;
                    }
                }
            }
        })
        .await;
        assert!(
            matches!(arrived, Ok(true)),
            "the write of {i} through a dropped ref was lost"
        );
    }
    Ok(())
}
#[tokio::test(flavor = "multi_thread", worker_threads = 2)]
async fn a_refused_ref_set_leaves_last_unchanged() -> Result<()> {
    let (gx, mut rx) = start(BitFlags::empty()).await?;
    let _m = gx.compile(literal!("let x: i64 = 0; x")).await?;
    gx.wait_idle().await?;
    let env = gx.get_env().await?;
    let mut r =
        gx.compile_ref_by_name(&env, &Scope::root(), &ModPath::from(["x"])).await?;
    let mut tr: TRef<i64> = TRef::new(gx.compile_ref(r.bid).await?)?;
    while rx.try_recv().is_ok() {}
    r.set(Value::from("hello"))?;
    gx.wait_idle().await?;
    let fresh = gx.compile_ref(r.bid).await?;
    assert_eq!(r.last, Some(Value::I64(0)));
    assert_eq!(r.last, fresh.last);
    tr.set(42)?;
    assert_eq!(tr.t, Some(0), "TRef::set updated cached value before delivery");
    gx.wait_idle().await?;
    while let Ok(mut b) = rx.try_recv() {
        for e in b.drain(..) {
            if let GXEvent::Updated(id, v) = e {
                r.update(id, &v);
                tr.update(id, &v)?;
            }
        }
    }
    assert_eq!(r.last, Some(Value::I64(42)));
    assert_eq!(tr.t, Some(42));
    Ok(())
}

#[tokio::test(flavor = "multi_thread", worker_threads = 2)]
async fn props_update_changed_skips_equal_deliveries() -> Result<()> {
    props! {
        struct SampleProps {
            label: ArcStr,
            count: i64,
        }
    }
    let (gx, mut rx) = start(BitFlags::empty()).await?;
    let m = gx
        .compile(literal!(
            "let s = { label: \"hi\", count: 1 };\n\
             { label: &s.label, count: &s.count }"
        ))
        .await?;
    let wid = m.exprs.last().context("no widget expr")?.id;
    let vals = produced(&gx, &mut rx, wid).await;
    let w = vals.last().context("widget produced no value")?;
    let mut p = SampleProps::compile(&gx, w).await?;
    assert_eq!(p.label.t, Some(literal!("hi")));
    assert_eq!(p.count.t, Some(1));
    assert!(!p.update_changed(p.label.r.id, &Value::from("hi"))?);
    assert!(p.update(p.label.r.id, &Value::from("hi"))?);
    assert!(p.update_changed(p.label.r.id, &Value::from("bye"))?);
    assert_eq!(p.label.t, Some(literal!("bye")));
    assert!(!p.update_changed(p.label.r.id, &Value::from("bye"))?);
    Ok(())
}

#[tokio::test(flavor = "multi_thread", worker_threads = 2)]
async fn stopped_reports_each_budget_cause_distinctly() -> Result<()> {
    let (gx_stack, _rx1) = start(BitFlags::empty()).await?;
    gx_stack.control().stop(StopCause::Stack);
    let msg = gx_stack.stopped("fallback").to_string();
    assert!(msg.contains("exceeded the runtime's budget"), "{msg}");
    assert!(msg.contains("GRAPHIX_STACK_BUDGET"), "{msg}");
    assert!(!msg.contains("GRAPHIX_ACTIVATION_BUDGET"), "{msg}");

    let (gx_act, _rx2) = start(BitFlags::empty()).await?;
    gx_act.control().stop(StopCause::Activations);
    let msg = gx_act.stopped("fallback").to_string();
    assert!(msg.contains("exceeded the runtime's budget"), "{msg}");
    assert!(msg.contains("calls and collection slots"), "{msg}");
    assert!(msg.contains("GRAPHIX_ACTIVATION_BUDGET"), "{msg}");
    assert!(!msg.contains("GRAPHIX_STACK_BUDGET"), "{msg}");
    assert!(!msg.contains("runaway recursion"), "{msg}");
    Ok(())
}

#[tokio::test(flavor = "multi_thread", worker_threads = 2)]
async fn an_armed_timer_does_not_hold_wait_replies() -> Result<()> {
    let (gx, mut rx) = start(BitFlags::empty()).await?;
    tokio::spawn(async move { while rx.recv().await.is_some() {} });
    gx.wait_replies().await?;
    let tid = BindId::new();
    gx.with_ctx(move |ctx| ctx.rt.set_timer(tid, Duration::from_secs(3600))).await?;
    timeout(Duration::from_secs(3), gx.wait_replies())
        .await
        .context("armed timer held wait_replies")??;
    assert!(
        timeout(Duration::from_millis(100), gx.wait_settled()).await.is_err(),
        "wait_settled answered while timer was armed"
    );
    gx.with_ctx(move |ctx| ctx.rt.cancel_timer(tid)).await?;
    timeout(Duration::from_secs(3), gx.wait_settled())
        .await
        .context("wait_settled did not answer after timer was cancelled")??;
    Ok(())
}

#[tokio::test(flavor = "multi_thread", worker_threads = 2)]
async fn queries_run_no_cycles_and_send_no_empty_batches() -> Result<()> {
    let (gx, mut rx) = start(BitFlags::empty()).await?;
    let m = gx.compile(literal!("let x = 1; x")).await?;
    gx.wait_idle().await?;
    while rx.try_recv().is_ok() {}
    let before = gx.control().cycles();
    for _ in 0..10 {
        let env = gx.get_env().await?;
        let _ = gx.env_stats().await?;
        let _ = gx.fusion_stats().await?;
        let r =
            gx.compile_ref_by_name(&env, &Scope::root(), &ModPath::from(["x"])).await?;
        std::mem::forget(r);
    }
    gx.wait_idle().await?;
    assert_eq!(gx.control().cycles(), before, "queries ran cycles");
    assert!(rx.try_recv().is_err(), "queries sent empty batches");
    // Deleting a root sends Env without starting a cycle.
    drop(m);
    let env_event = timeout(Duration::from_secs(3), rx.recv())
        .await
        .context("delete did not send Env")?
        .context("subscriber channel closed")?;
    assert!(env_event.iter().any(|e| matches!(e, GXEvent::Env(_))));
    gx.wait_idle().await?;
    assert_eq!(gx.control().cycles(), before, "delete ran a cycle");
    Ok(())
}

#[tokio::test(flavor = "multi_thread", worker_threads = 2)]
async fn empty_and_trailing_semicolon_compiles_drop_noop() -> Result<()> {
    let (gx, mut rx) = start(BitFlags::empty()).await?;
    gx.wait_idle().await?;
    while rx.try_recv().is_ok() {}
    let before = gx.control().cycles();
    let empty = gx.compile(literal!("")).await?;
    let comment = gx.compile(literal!("// nothing here")).await?;
    assert!(empty.exprs.is_empty());
    assert!(comment.exprs.is_empty());
    gx.wait_idle().await?;
    assert_eq!(gx.control().cycles(), before, "empty compiles ran cycles");
    let bind = gx.compile(literal!("let b = 1;")).await?;
    assert_eq!(bind.exprs.len(), 1);
    assert!(!bind.exprs[0].output);
    let expr = gx.compile(literal!("b + 1;")).await?;
    assert_eq!(expr.exprs.len(), 1);
    assert!(expr.exprs[0].output);
    Ok(())
}

#[tokio::test(flavor = "multi_thread", worker_threads = 2)]
async fn debugger_why_marks_again_on_cycle_and_depth_limit() -> Result<()> {
    let ask_why = async |code: ArcStr, target: &'static str| -> Result<_> {
        let (gx, mut rx) = start(BitFlags::empty()).await?;
        tokio::spawn(async move { while rx.recv().await.is_some() {} });
        let _m = timeout(Duration::from_secs(5), gx.compile(code))
            .await
            .context("compile timed out")??;
        timeout(Duration::from_secs(5), gx.wait_idle())
            .await
            .context("wait_idle timed out")??;
        let debugger = Debugger::new(gx.clone());
        let (ours, theirs) = tokio::io::duplex(1 << 16);
        let served = tokio::spawn(async move { debugger.serve(theirs).await });
        let mut client = timeout(Duration::from_secs(5), Client::connect(ours))
            .await
            .context("connect timed out")??;
        let outcome = timeout(
            Duration::from_secs(5),
            client.ask(Command::Why { target: target.into() }),
        )
        .await
        .context("why timed out")??;
        drop(client);
        let _ = timeout(Duration::from_secs(5), served)
            .await
            .context("serve teardown timed out")?;
        match outcome {
            Outcome::Ok(Reply::Why { why }) => Ok(why),
            other => bail!("unexpected debugger reply: {other:?}"),
        }
    };
    let cycle = ask_why(
        literal!(
            "{\n\
               let u: i64 = cast<i64>(\"x\")$;\n\
               let mut f: fn() -> i64 = || u;\n\
               let a = f();\n\
               let b = a ~ 1;\n\
               f <- || b;\n\
               a\n\
             }"
        ),
        "a",
    )
    .await?;
    assert!(!cycle.again, "{cycle:?}");
    let b = cycle.reads.iter().find(|w| w.binding.name == "b").context("missing b")?;
    assert!(!b.again, "{b:?}");
    let a_again = b
        .reads
        .iter()
        .find(|w| w.binding.name == "a")
        .context("missing cycle back to a")?;
    assert!(a_again.again, "expected cycle stop on a: {a_again:?}");

    use std::fmt::Write;
    let mut chain: LPooled<String> = LPooled::take();
    chain.push_str("let v0: i64 = cast<i64>(\"x\")$;\n");
    for i in 1..=35 {
        writeln!(&mut chain, "let v{i} = v{} + 1;", i - 1).unwrap();
    }
    let deep = ask_why(ArcStr::from(chain.as_str()), "v35").await?;
    let mut cur = &deep;
    let mut steps = 0;
    while !cur.again {
        cur = cur
            .reads
            .first()
            .with_context(|| format!("chain stopped at step {steps}"))?;
        steps += 1;
    }
    assert!(steps > 32, "expected depth limit > 32, stopped at {steps}");
    Ok(())
}

/// On a current-thread runtime, a write-only loop that emits no root
/// updates yields cooperatively so peer tasks and shutdown are never
/// starved.
#[tokio::test(flavor = "current_thread")]
async fn empty_batch_write_loop_does_not_starve_current_thread() -> Result<()> {
    let (gx, _rx) = start(BitFlags::empty()).await?;
    let _loop = gx.compile(literal!("let mut n = 0; n <- n + 1")).await?;
    let env = timeout(Duration::from_secs(3), async {
        for _ in 0..5 {
            tokio::task::yield_now().await;
        }
        gx.get_env().await
    })
    .await
    .context("write-only loop starved current_thread peer")??;
    assert!(!env.by_id.is_empty());
    assert!(gx.control().cycles() > 0);
    gx.abort();
    timeout(Duration::from_secs(3), gx.ended())
        .await
        .context("aborted runtime did not end on current_thread")?;
    Ok(())
}

/// An exited runtime that has been aborted ends without running commands
/// queued beside the abort.
#[tokio::test(flavor = "multi_thread", worker_threads = 2)]
async fn aborted_exited_runtime_ignores_queued_commands() -> Result<()> {
    for i in 0..32 {
        let (gx, mut rx) = start(BitFlags::empty()).await?;
        tokio::spawn(async move { while rx.recv().await.is_some() {} });
        gx.control().exit();
        let _m = gx.compile(literal!("1")).await?;
        timeout(Duration::from_secs(3), gx.wait_idle())
            .await
            .context("exited runtime did not park")??;
        gx.abort();
        let res = timeout(Duration::from_secs(3), gx.get_env())
            .await
            .context("post-abort get_env hung")?;
        assert!(res.is_err(), "iter {i}: aborted exited runtime answered get_env");
        timeout(Duration::from_secs(3), gx.ended())
            .await
            .context("aborted exited runtime did not end")?;
    }
    Ok(())
}

/// Sequential `load_with_resolvers` calls isolate per-load virtual files,
/// stop tracing cleanly, and leave `EnvStats` at baseline once dropped.
#[tokio::test(flavor = "multi_thread", worker_threads = 2)]
async fn load_with_resolvers_cleans_up_between_programs() -> Result<()> {
    let (gx, mut rx) = start(BitFlags::empty()).await?;
    tokio::spawn(async move { while rx.recv().await.is_some() {} });
    gx.wait_idle().await?;
    let base = gx.env_stats().await?;
    for (body, m0, want) in [
        ("mod m0; m0::v + 1", "let v = 41", Value::I64(42)),
        ("mod m0; m0::v", "let v = \"ok\"", Value::String(literal!("ok"))),
    ] {
        let mut table = AHashMap::default();
        table.insert(Path::from("/m0.gx"), VfsEntry::from(ArcStr::from(m0)));
        let vfs: ResolverRef = VfsResolver::new(table).into();
        gx.trace_start(64, 64)?;
        let res =
            gx.load_with_resolvers(Load::Text(ArcStr::from(body)), vec![vfs]).await?;
        let eid = res.exprs[0].id;
        let seg = gx.trace_wait_idle().await?;
        let got = seg.events.iter().find_map(|e| match e {
            graphix_compiler::rt::TraceEvent::Updated { id, value, .. } if *id == eid => {
                Some(value.clone())
            }
            _ => None,
        });
        assert_eq!(got, Some(want));
        gx.trace_stop()?;
        drop(res);
        gx.wait_idle().await?;
        assert!(gx.trace_wait_idle().await.is_err());
        assert_eq!(gx.env_stats().await?, base);
    }
    Ok(())
}

/// Embedder writes arriving in the same input batch before `Delete`, or after
/// `Delete`, never re-insert a deleted binding into `rt.store`.
#[tokio::test(flavor = "multi_thread", worker_threads = 2)]
async fn embedder_writes_to_deleted_bindings_do_not_leak_store() -> Result<()> {
    let (gx, mut rx) = start(BitFlags::empty()).await?;
    tokio::spawn(async move { while rx.recv().await.is_some() {} });
    gx.wait_idle().await?;
    let base = gx.env_stats().await?;
    let path_x = ModPath::from(["x"]);
    let path_s = ModPath::from(["s"]);
    let path_r = ModPath::from(["r"]);
    for _ in 0..3 {
        let m = gx
            .compile(literal!(
                "let x: i64 = 0; let mut s = {a: 1, b: 2}; let r = &mut s.a"
            ))
            .await?;
        gx.wait_idle().await?;
        let env = gx.get_env().await?;
        let x_bid = env.lookup_bind(&Scope::root().lexical, &path_x)?.context("x")?.1.id;
        let s_bid = env.lookup_bind(&Scope::root().lexical, &path_s)?.context("s")?.1.id;
        let r_ref = gx.compile_ref_by_name(&env, &Scope::root(), &path_r).await?;
        let cell = r_ref.last.clone().context("r has no value")?.cast_to::<BindId>()?;
        drop(r_ref);
        gx.wait_idle().await?;

        // Hold the runtime inside `process_input_batch` so `Set`, `SetMany`,
        // `SetDeref`, and `Delete` are drained together in the next batch.
        let (entered_tx, entered_rx) = tokio::sync::oneshot::channel();
        let (release_tx, release_rx) = std::sync::mpsc::channel();
        let gx_hold = gx.clone();
        let hold = tokio::spawn(async move {
            gx_hold
                .with_ctx(move |_| {
                    let _ = entered_tx.send(());
                    let _ = release_rx.recv();
                })
                .await
        });
        entered_rx.await?;
        let sv = rep::structure([
            (literal!("a"), Value::I64(3)),
            (literal!("b"), Value::I64(4)),
        ]);
        gx.set(x_bid, Value::I64(1))?;
        gx.set_many([(x_bid, Value::I64(2)), (s_bid, sv)])?;
        gx.set_deref(cell, Value::I64(4))?;
        drop(m);
        let _ = release_tx.send(());
        hold.await??;
        gx.wait_idle().await?;
        assert_eq!(gx.env_stats().await?, base, "same-batch write + delete leaked");

        // Writes arriving after `Delete` are refused and do not touch `store`.
        gx.set(x_bid, Value::I64(5))?;
        gx.set_many([(x_bid, Value::I64(6))])?;
        gx.set_deref(cell, Value::I64(7))?;
        gx.wait_idle().await?;
        assert_eq!(gx.env_stats().await?, base, "post-delete write leaked");
    }
    Ok(())
}

/// Re-arming or cancelling a timer on the same `BindId` after an earlier timer
/// completed in Tokio's `JoinSet` ignores the stale completion and preserves
/// the live timer's `AbortHandle` (and unrelated `spawn_var` replies on the
/// same `BindId` do not evict an armed timer handle).
#[tokio::test(flavor = "multi_thread", worker_threads = 2)]
async fn rearmed_or_cancelled_timer_ignores_stale_completion_and_keeps_handle()
-> Result<()> {
    let (gx, mut rx) = start(BitFlags::empty()).await?;
    let m = gx.compile(literal!("let x: Any = null; x")).await?;
    let out = m.exprs.last().context("no output expr")?.id;
    produced(&gx, &mut rx, out).await;
    let env = gx.get_env().await?;
    let x_bid = env
        .lookup_bind(&Scope::root().lexical, &ModPath::from(["x"]))?
        .context("missing x")?
        .1
        .id;

    // Arm T1 (1ms), hold the runtime thread until T1 completes in Tokio's
    // JoinSet, then re-arm T2 (3600s) on the same BindId.
    let (in_tx, in_rx) = tokio::sync::oneshot::channel();
    let (go_tx, go_rx) = std::sync::mpsc::channel();
    let gx_hold = gx.clone();
    let hold = tokio::spawn(async move {
        gx_hold
            .with_ctx(move |ctx| {
                ctx.rt.set_timer(x_bid, Duration::from_millis(1));
                let _ = in_tx.send(());
                let _ = go_rx.recv();
                ctx.rt.set_timer(x_bid, Duration::from_secs(3600));
            })
            .await
    });
    in_rx.await?;
    tokio::time::sleep(Duration::from_millis(40)).await;
    let _ = go_tx.send(());
    hold.await??;

    gx.wait_idle().await?;
    let mut got = Vec::new();
    while let Ok(mut b) = rx.try_recv() {
        for e in b.drain(..) {
            if let GXEvent::Updated(id, v) = e
                && id == out
            {
                got.push(v);
            }
        }
    }
    assert!(got.is_empty(), "stale timer T1 delivered after re-arm: {got:?}");
    assert!(
        timeout(Duration::from_millis(100), gx.wait_settled()).await.is_err(),
        "stale T1 evicted live T2's timer handle"
    );

    // An unrelated spawn_var reply on the same BindId must not evict T2.
    gx.with_ctx(move |ctx| ctx.rt.spawn_var(async move { (x_bid, Value::I64(77)) }))
        .await?;
    timeout(Duration::from_secs(3), gx.wait_replies())
        .await
        .context("spawn_var reply did not settle")??;
    gx.wait_idle().await?;
    while let Ok(mut b) = rx.try_recv() {
        for e in b.drain(..) {
            if let GXEvent::Updated(id, v) = e
                && id == out
            {
                got.push(v);
            }
        }
    }
    assert_eq!(got, [Value::I64(77)]);
    assert!(
        timeout(Duration::from_millis(100), gx.wait_settled()).await.is_err(),
        "spawn_var reply evicted live T2's timer handle"
    );

    gx.with_ctx(move |ctx| ctx.rt.cancel_timer(x_bid)).await?;
    timeout(Duration::from_secs(3), gx.wait_settled())
        .await
        .context("T2 did not settle after cancel")??;

    // Arm T3 (1ms), hold until T3 completes in JoinSet, then cancel_timer.
    let (in_tx, in_rx) = tokio::sync::oneshot::channel();
    let (go_tx, go_rx) = std::sync::mpsc::channel();
    let gx_hold = gx.clone();
    let hold = tokio::spawn(async move {
        gx_hold
            .with_ctx(move |ctx| {
                ctx.rt.set_timer(x_bid, Duration::from_millis(1));
                let _ = in_tx.send(());
                let _ = go_rx.recv();
                ctx.rt.cancel_timer(x_bid);
            })
            .await
    });
    in_rx.await?;
    tokio::time::sleep(Duration::from_millis(40)).await;
    let _ = go_tx.send(());
    hold.await??;

    timeout(Duration::from_secs(3), gx.wait_settled())
        .await
        .context("cancelled timer did not settle")??;
    got.clear();
    while let Ok(mut b) = rx.try_recv() {
        for e in b.drain(..) {
            if let GXEvent::Updated(id, v) = e
                && id == out
            {
                got.push(v);
            }
        }
    }
    assert!(got.is_empty(), "cancelled timer T3 delivered stale value: {got:?}");
    Ok(())
}

/// Failing `compile_script_root` (on `CFlag::WarningsAreErrors`) and failing
/// `compile_callable` (in `check_and_fuse_with` after elaborating an instance)
/// both roll back `env`, `lambda_defs`, `tags`, and `bind_reads`.
#[tokio::test(flavor = "multi_thread", worker_threads = 2)]
async fn failed_script_warning_and_callable_compile_roll_back_state() -> Result<()> {
    // Part 1: compile_script_root failing on unused import under WarningsAreErrors.
    let ctx = GXRt::new_state()?;
    let (tx, mut rx) = mpsc::channel::<Batch>(100);
    let vfs = [(Path::from("/m.gx"), VfsEntry::from(literal!("let leaked = 1")))];
    let gx = GXConfig::builder(ctx, tx)
        .flags(CFlag::WarningsAreErrors.into())
        .resolvers(vec![VfsResolver::new(AHashMap::from_iter(vfs))])
        .build()?
        .start()
        .await?;
    tokio::spawn(async move { while rx.recv().await.is_some() {} });
    let _m = gx.compile(literal!("mod m")).await?;
    gx.wait_idle().await?;
    let base = gx.env_stats().await?;
    let err = gx
        .load(Load::Text(literal!(
            "use m;\ntype LeakedT = i64;\nlet f = |x: i64| x;\nlet t = `LeakedTag;\n0\n"
        )))
        .await
        .err()
        .context("unused import should fail under WarningsAreErrors")?;
    assert!(format!("{err:#}").contains("unused import"), "{err:#}");
    assert_eq!(gx.env_stats().await?, base, "failed load mutated env_stats");
    assert!(
        gx.compile(literal!("leaked")).await.is_err(),
        "unused `use m` leaked into env"
    );
    assert!(
        gx.compile(literal!("let v: LeakedT = 1; v")).await.is_err(),
        "typedef LeakedT leaked into env"
    );

    // Part 2: compile_callable failing in check_and_fuse_with after elaborating body.
    let (gx, mut rx) = start(BitFlags::empty()).await?;
    let m = gx
        .compile(literal!(
            "#[tail_recursive]\n\
             let rec bad = |x: i64| -> i64 {\n\
               let inner = |y: i64| y + 1;\n\
               let mut v = 0;\n\
               v <- x;\n\
               let tag = `CallableLeakedTag;\n\
               select x { 0 => inner(0), n => bad(n - 1) + 1 }\n\
             };\n\
             bad"
        ))
        .await?;
    let out = m.exprs.last().context("no bad expr")?.id;
    let vals = produced(&gx, &mut rx, out).await;
    let bad_val = vals.last().context("bad produced no value")?.clone();
    let before_stats = gx.env_stats().await?;
    let before = gx
        .with_ctx(|ctx| {
            (
                ctx.env.by_id.len(),
                ctx.cx.lambda_defs.len(),
                ctx.env.by_id.iter().filter(|(_, b)| b.mutable).count(),
                ctx.cx.bind_to_lambda.len(),
            )
        })
        .await?;
    let err = gx
        .compile_callable(bad_val)
        .await
        .err()
        .context("non-tail-recursive callable should fail")?;
    assert!(format!("{err:#}").contains("tail_recursive"), "{err:#}");
    assert_eq!(gx.env_stats().await?, before_stats, "failed callable leaked env_stats");
    let after = gx
        .with_ctx(|ctx| {
            (
                ctx.env.by_id.len(),
                ctx.cx.lambda_defs.len(),
                ctx.env.by_id.iter().filter(|(_, b)| b.mutable).count(),
                ctx.cx.bind_to_lambda.len(),
            )
        })
        .await?;
    assert_eq!(after, before, "failed compile_callable leaked compiler state");
    Ok(())
}

#[derive(Clone, Default)]
struct HeldWakeState(
    triomphe::Arc<parking_lot::Mutex<(usize, usize, Vec<BindId>, Option<BindId>)>>,
);

#[derive(Debug)]
struct HeldProbe {
    typ: TypArc<FnType>,
    out: TagValue,
}

impl BuiltIn for HeldProbe {
    const NAME: &str = "test_held_probe";
    const EFFECT: Effect = Effect::Sync;

    fn init<'a, 'b, 'c, 'd>(
        _: &'a mut CompileCtx,
        typ: &'a FnType,
        _: Option<&'d FnType>,
        _: &'b Scope,
        _: &'c [Node],
        _: graphix_compiler::expr::ExprId,
    ) -> Result<Box<dyn Apply>> {
        Ok(Box::new(HeldProbe {
            typ: TypArc::new(typ.clone()),
            out: TagValue::phantom(),
        }))
    }

    fn image_decode(
        _: &mut ExecCtx<'_>,
        _: &[Node],
        _: &mut &[u8],
    ) -> std::result::Result<Box<dyn Apply>, PackError> {
        Err(PackError::InvalidFormat)
    }
}

impl Apply for HeldProbe {
    fn update(&mut self, ctx: &mut ExecCtx<'_>, from: &mut [Node]) -> &TagValue {
        let slot = from[0].update(ctx).clone();
        let val = from[1].update(ctx).clone();
        let st = ctx.libstate.get_or_default::<HeldWakeState>();
        let mut guard = st.0.lock();
        if !slot.is_bottom() && slot.value_cloned() == Value::I64(0) {
            guard.0 += 1;
        } else {
            guard.1 += 1;
        }
        self.out = val;
        &self.out
    }

    fn typ(&self) -> TypArc<FnType> {
        self.typ.clone()
    }

    fn sleep(&mut self, _: &mut ExecCtx<'_>) {}

    fn image_encode(&self, _: &mut ImageBuf) -> std::result::Result<(), PackError> {
        Err(PackError::InvalidFormat)
    }
}

#[derive(Debug)]
struct HeldNotify {
    typ: TypArc<FnType>,
    out: TagValue,
}

impl BuiltIn for HeldNotify {
    const NAME: &str = "test_held_notify";
    const EFFECT: Effect = Effect::Sync;

    fn init<'a, 'b, 'c, 'd>(
        _: &'a mut CompileCtx,
        typ: &'a FnType,
        _: Option<&'d FnType>,
        _: &'b Scope,
        _: &'c [Node],
        _: graphix_compiler::expr::ExprId,
    ) -> Result<Box<dyn Apply>> {
        Ok(Box::new(HeldNotify {
            typ: TypArc::new(typ.clone()),
            out: TagValue::phantom(),
        }))
    }

    fn image_decode(
        _: &mut ExecCtx<'_>,
        _: &[Node],
        _: &mut &[u8],
    ) -> std::result::Result<Box<dyn Apply>, PackError> {
        Err(PackError::InvalidFormat)
    }
}

impl Apply for HeldNotify {
    fn update(&mut self, ctx: &mut ExecCtx<'_>, from: &mut [Node]) -> &TagValue {
        let _ = from[0].update(ctx);
        let st = ctx.libstate.get_or_default::<HeldWakeState>();
        let (targets, pub_var) = {
            let guard = st.0.lock();
            (guard.2.clone(), guard.3)
        };
        for id in targets {
            ctx.rt.notify_set(id);
        }
        if let Some(pub_id) = pub_var {
            ctx.deliver(pub_id, TagValue::fired(Value::I64(99)), Notify::Walk);
        }
        self.out = TagValue::fired(Value::I64(1));
        &self.out
    }

    fn typ(&self) -> TypArc<FnType> {
        self.typ.clone()
    }

    fn sleep(&mut self, _: &mut ExecCtx<'_>) {}

    fn image_encode(&self, _: &mut ImageBuf) -> std::result::Result<(), PackError> {
        Err(PackError::InvalidFormat)
    }
}

/// A held (`quiet`) debugger cycle neither runs program roots ordered after
/// the debugger root nor drops newly queued program wakeups ordered at or
/// before it.
#[tokio::test(flavor = "multi_thread", worker_threads = 2)]
async fn held_debugger_cycle_neither_runs_program_roots_nor_drops_wakeups() -> Result<()>
{
    let (gx, mut rx) = start(CFlag::BindBuiltins | CFlag::FusionDisabled).await?;
    gx.with_ctx(|ctx| {
        ctx.register_builtin::<HeldProbe>()?;
        ctx.register_builtin::<HeldNotify>()
    })
    .await??;

    // Program root ordered BEFORE the debugger root.
    let _p_before = gx
        .compile(literal!(
            "let probe = |slot: i64, x: i64| -> i64 'test_held_probe;\n\
             let notify = |x: i64| -> i64 'test_held_notify;\n\
             let b_before = 0;\n\
             let b_after = 0;\n\
             probe(0, b_before)"
        ))
        .await?;
    gx.wait_idle().await?;
    while rx.try_recv().is_ok() {}

    let debugger = Debugger::new(gx.clone());
    let (ours, theirs) = tokio::io::duplex(1 << 16);
    let served = tokio::spawn(async move { debugger.serve(theirs).await });
    let mut client = Client::connect(ours).await?;

    // Debugger root ordered BETWEEN p_before and p_after.
    let res = client
        .ask(Command::Eval {
            text: literal!(
                "let d_trigger = 0; let d_pub = 1; let d_run = notify(d_trigger); d_run"
            ),
        })
        .await?;
    assert!(matches!(res, Outcome::Ok(Reply::Evaled { .. })), "{res:?}");

    // Program root ordered AFTER the debugger root, reading b_after and d_pub.
    let p_after = gx.compile(literal!("probe(1, b_after + d_pub)")).await?;
    let after_id = p_after.exprs[0].id;
    let init_vals = produced(&gx, &mut rx, after_id).await;
    assert_eq!(init_vals, [Value::I64(1)]);

    let env = gx.get_env().await?;
    let lookup = |name: &'static str| -> Result<BindId> {
        Ok(env
            .lookup_bind(&Scope::root().lexical, &ModPath::from([name]))?
            .with_context(|| format!("missing {name}"))?
            .1
            .id)
    };
    let b_before = lookup("b_before")?;
    let b_after = lookup("b_after")?;
    let d_trigger = lookup("d_trigger")?;
    let d_pub = lookup("d_pub")?;

    let state = gx
        .with_ctx(move |ctx| {
            let st = ctx.libstate.get_or_default::<HeldWakeState>();
            let mut g = st.0.lock();
            g.2 = vec![b_before, b_after];
            g.3 = Some(d_pub);
            st.clone()
        })
        .await?;
    let (before_at_pause, after_at_pause) = {
        let g = state.0.lock();
        (g.0, g.1)
    };
    assert_eq!((before_at_pause, after_at_pause), (1, 1));

    // Pause the program, then wake d_run during a held debugger cycle.
    let res = client.ask(Command::Pause).await?;
    assert!(matches!(res, Outcome::Ok(Reply::Paused { .. })), "{res:?}");
    gx.with_ctx(move |ctx| {
        let var = ctx.rt.var_of(d_trigger);
        ctx.rt.notify_set(var);
    })
    .await?;
    let res = client.ask(Command::Eval { text: literal!("1") }).await?;
    assert!(matches!(res, Outcome::Ok(Reply::Evaled { .. })), "{res:?}");

    // Neither program root may have executed while paused.
    let (before_while_held, after_while_held) = {
        let g = state.0.lock();
        (g.0, g.1)
    };
    assert_eq!(
        (before_while_held, after_while_held),
        (1, 1),
        "program root ran during held debugger cycle"
    );
    while let Ok(mut b) = rx.try_recv() {
        for e in b.drain(..) {
            if let GXEvent::Updated(id, v) = e {
                assert_ne!(id, after_id, "p_after emitted {v} while paused");
            }
        }
    }

    // Resume: both p_before's wakeup and p_after's wakeup + d_pub fire must land.
    let res = client.ask(Command::Continue).await?;
    assert!(matches!(res, Outcome::Ok(Reply::Running)), "{res:?}");
    let after_vals = produced(&gx, &mut rx, after_id).await;
    let (before_after_resume, after_after_resume) = {
        let g = state.0.lock();
        (g.0, g.1)
    };
    assert_eq!(
        before_after_resume, 2,
        "p_before wakeup queued during held cycle was dropped"
    );
    assert_eq!(
        after_after_resume, 2,
        "p_after wakeup queued during held cycle did not run on resume"
    );
    assert_eq!(after_vals, [Value::I64(99)], "d_pub fire to p_after was lost");

    drop(client);
    let _ = timeout(Duration::from_secs(5), served).await;
    Ok(())
}

/// After `Control::exit()`, post-mortem read-only debugger inspection keeps
/// working while pending or new mutating/cycle-waiting commands return an
/// explicit exited error instead of hanging.
#[tokio::test(flavor = "multi_thread", worker_threads = 2)]
async fn debugger_post_exit_allows_inspection_and_rejects_mutating_or_waiting_ops()
-> Result<()> {
    let (gx, mut rx) = start(BitFlags::empty()).await?;
    let _rx_drain = tokio::spawn(async move { while rx.recv().await.is_some() {} });

    let _m = gx.compile(literal!("let x: i64 = 42; x")).await?;
    gx.wait_idle().await?;

    let debugger = Debugger::new(gx.clone());

    let (ours1, theirs1) = tokio::io::duplex(1 << 16);
    let served1 = tokio::spawn({
        let d = debugger.clone();
        async move { d.serve(theirs1).await }
    });
    let mut client = Client::connect(ours1).await?;

    let (ours_w, theirs_w) = tokio::io::duplex(1 << 16);
    let served_w = tokio::spawn({
        let d = debugger.clone();
        async move { d.serve(theirs_w).await }
    });
    let mut waiter = Client::connect(ours_w).await?;
    // Attach waiter before queuing an in-flight `wait`.
    let res = waiter.ask(Command::Info).await?;
    assert!(matches!(res, Outcome::Ok(Reply::Info { .. })), "{res:?}");

    let pending_wait = tokio::spawn(async move {
        let r = waiter.ask(Command::Wait).await;
        (waiter, r)
    });
    // Ensure the runtime processed `Op::WhenHeld` before exiting.
    let res = client.ask(Command::Info).await?;
    assert!(matches!(res, Outcome::Ok(Reply::Info { .. })), "{res:?}");

    // Transition the runtime into `GX::run_exited`.
    gx.with_ctx(|ctx| ctx.control.exit()).await?;
    // Wake the loop once so `GX::run` observes `control.exited()` and enters `run_exited`.
    let _ = gx.get_env().await?;

    // The in-flight `wait` must fail immediately instead of hanging.
    let (waiter, wait_res) = timeout(Duration::from_secs(5), pending_wait)
        .await
        .context("in-flight wait hung after Control::exit()")??;
    let wait_outcome = wait_res?;
    assert!(
        matches!(&wait_outcome, Outcome::Err(msg) if msg.contains("exited")),
        "expected exited error for in-flight wait, got {wait_outcome:?}"
    );
    drop(waiter);

    // Post-mortem read-only inspection keeps working.
    let res = timeout(
        Duration::from_secs(5),
        client.ask(Command::Print { target: "x".into() }),
    )
    .await
    .context("print hung after exit")??;
    match res {
        Outcome::Ok(Reply::Bindings { bindings, .. }) => {
            assert_eq!(bindings.len(), 1);
            assert_eq!(bindings[0].value.as_deref(), Some("42"));
        }
        other => bail!("expected binding x = 42, got {other:?}"),
    }
    let res = timeout(Duration::from_secs(5), client.ask(Command::List { scope: None }))
        .await
        .context("list hung after exit")??;
    assert!(matches!(res, Outcome::Ok(Reply::Bindings { .. })), "{res:?}");
    let res =
        timeout(Duration::from_secs(5), client.ask(Command::Why { target: "x".into() }))
            .await
            .context("why hung after exit")??;
    assert!(matches!(res, Outcome::Ok(Reply::Why { .. })), "{res:?}");
    let res =
        timeout(Duration::from_secs(5), client.ask(Command::Cycles { last: Some(10) }))
            .await
            .context("cycles hung after exit")??;
    assert!(matches!(res, Outcome::Ok(Reply::Cycles { .. })), "{res:?}");
    let res = timeout(Duration::from_secs(5), client.ask(Command::Info))
        .await
        .context("info hung after exit")??;
    assert!(matches!(res, Outcome::Ok(Reply::Info { .. })), "{res:?}");

    // Mutating and cycle-waiting commands must return an explicit exited error.
    for (label, cmd) in [
        ("eval", Command::Eval { text: literal!("let leaked = 99; leaked") }),
        ("set", Command::Set { target: "x".into(), value: literal!("7") }),
        (
            "break ==",
            Command::Break {
                target: "x".into(),
                when: When::Equals { value: literal!("42") },
            },
        ),
        ("wait", Command::Wait),
    ] {
        let res = timeout(Duration::from_secs(5), client.ask(cmd))
            .await
            .with_context(|| format!("{label} hung after Control::exit()"))??;
        assert!(
            matches!(&res, Outcome::Err(msg) if msg.contains("exited")),
            "expected exited error for {label}, got {res:?}"
        );
    }

    // Rejected `eval` must not have mutated `env` or `x`.
    let env = gx.get_env().await?;
    assert!(
        env.lookup_bind(&Scope::root().lexical, &ModPath::from(["leaked"]))?.is_none(),
        "rejected eval leaked binding into env"
    );

    // A fresh session attaching post-mortem can inspect and gets exited errors on eval/wait.
    let (ours2, theirs2) = tokio::io::duplex(1 << 16);
    let served2 = tokio::spawn(async move { debugger.serve(theirs2).await });
    let mut post = Client::connect(ours2).await?;
    let res =
        timeout(Duration::from_secs(5), post.ask(Command::Print { target: "x".into() }))
            .await
            .context("fresh post-mortem print hung")??;
    match res {
        Outcome::Ok(Reply::Bindings { bindings, .. }) => {
            assert_eq!(bindings.len(), 1);
            assert_eq!(bindings[0].value.as_deref(), Some("42"));
        }
        other => bail!("expected binding x = 42 in fresh session, got {other:?}"),
    }
    let res = timeout(Duration::from_secs(5), post.ask(Command::Wait))
        .await
        .context("fresh post-mortem wait hung")??;
    assert!(matches!(&res, Outcome::Err(msg) if msg.contains("exited")), "{res:?}");

    drop(client);
    drop(post);
    let _ = timeout(Duration::from_secs(5), served1).await;
    let _ = timeout(Duration::from_secs(5), served_w).await;
    let _ = timeout(Duration::from_secs(5), served2).await;
    Ok(())
}

/// `GX::compile` and `GX::check` must release dead references before taking
/// their `Saved` snapshot so CoW cloning of `bind_to_lambda` inside `Saved`
/// cannot inflate orphan `Arc` counts during `Lives::collect` and rolling back
/// `Saved` (in `check` or a failed `compile`) cannot resurrect released entries.
#[tokio::test(flavor = "multi_thread", worker_threads = 2)]
async fn release_references_runs_before_saved_snapshot_in_compile_and_check() -> Result<()>
{
    let (gx, mut rx) = start(BitFlags::empty()).await?;
    let _rx_drain = tokio::spawn(async move { while rx.recv().await.is_some() {} });

    let _saved =
        gx.compile(literal!("let mut saved: fn(x: i64) -> i64 = |x: i64| x")).await?;
    gx.wait_idle().await?;

    let trait_src = literal!(
        "trait Sh { val sh: fn(self) -> i64; val twice: fn(self) -> i64 = |s| sh(s) * 2 }"
    );
    let impl_src =
        literal!("type C = Abstract<i64>; impl Sh for C { let sh = |c: C| c.0 * 5 }");
    let fn_src = literal!("{ saved <- |x: i64| Sh::sh(C(x)) + 1; 1 }");
    let clear_src = literal!("{ saved <- |x: i64| x + 1; 1 }");

    for round in 0..32 {
        let declared = gx.compile(trait_src.clone()).await?;
        let implemented = gx.compile(impl_src.clone()).await?;
        let function = gx.compile(fn_src.clone()).await?;
        gx.wait_idle().await?;
        drop((function, implemented, declared));
        gx.wait_idle().await?;

        // Overwrite `saved` and wait for delivery without dropping `clear`, so
        // `Sh:sh` is in `Lives.dirty` and `C::sh` is in `Lives.released` right
        // as `check` or `compile` runs.
        let clear = gx.compile(clear_src.clone()).await?;
        gx.wait_idle().await?;

        // Immediately run either `check` (which always rolls back `Saved`) or a
        // fresh `compile` (which takes `Saved` before compiling statements).
        let probe = if round % 2 == 0 {
            gx.check(Load::Text(literal!("let y = 1; y + 1")), None).await?;
            None
        } else {
            Some(gx.compile(literal!("{ let f = saved; f(3) }")).await?)
        };

        let (kept_traits, kept_impls, in_saved) = gx
            .with_ctx(|ctx| {
                (
                    ctx.env.kept_traits.len(),
                    ctx.env.kept_impls.len(),
                    ctx.control.in_saved(),
                )
            })
            .await?;
        assert!(!in_saved, "round {round}: saved_snapshots leaked");
        assert_eq!(
            (kept_traits, kept_impls),
            (0, 0),
            "round {round}: dead trait/impl orphans survived compile/check"
        );
        drop((probe, clear));
        gx.wait_idle().await?;
    }
    Ok(())
}

/// Non-recursive nested helpers with many sibling calls stay under `#[native]`
/// regardless of core count or scheduling, branching closure recursion is
/// bounded by the per-chain budget, and a depth-capped call reports the real
/// cap reason under `#[native]`.
#[tokio::test(flavor = "multi_thread", worker_threads = 4)]
async fn reentry_budget_allows_non_recursive_siblings_and_reports_cap() -> Result<()> {
    let small = literal!(
        r#"{
            let or0 = |v: [i64, null], f: fn(x: i64) -> i64| -> i64
                select v { null as _ => 0, i64 as x => f(x) };
            let half = |x: i64| -> [i64, null] select x % 2 { 0 => x / 2, _ => null };
            let leaf = |x: i64| -> i64
                or0(half(x), |y| y + 1) + or0(half(x + 1), |y| y + 2);
            let quad = |x: i64| -> i64
                leaf(x) + leaf(x + 1) + leaf(x + 2) + leaf(x + 3);
            let all = |x: i64| -> i64
                quad(x) + quad(x + 4) + quad(x + 8) + quad(x + 12);
            let app = |x: i64| -> i64 or0(half(x), |y| all(y));
            #[native] app(40)
        }"#
    );
    let (gx, mut rx) = start(BitFlags::empty()).await?;
    let comp = gx.compile(small).await?;
    let vals = produced(&gx, &mut rx, comp.exprs[0].id).await;
    assert_eq!(vals, vec![Value::I64(248)]);

    let many_siblings = literal!(
        r#"{
            let twice = |f: fn(x: i64) -> i64, x: i64| -> i64 f(f(x));
            let app = |n: i64| -> i64 twice(|x| {
                let a0 = twice(|y| y + 0, x);
                let a1 = twice(|y| y + 1, x);
                let a2 = twice(|y| y + 2, x);
                let a3 = twice(|y| y + 3, x);
                let a4 = twice(|y| y + 4, x);
                let a5 = twice(|y| y + 5, x);
                let a6 = twice(|y| y + 6, x);
                let a7 = twice(|y| y + 7, x);
                let a8 = twice(|y| y + 8, x);
                let a9 = twice(|y| y + 9, x);
                let a10 = twice(|y| y + 10, x);
                let a11 = twice(|y| y + 11, x);
                let a12 = twice(|y| y + 12, x);
                let a13 = twice(|y| y + 13, x);
                let a14 = twice(|y| y + 14, x);
                let a15 = twice(|y| y + 15, x);
                let a16 = twice(|y| y + 16, x);
                let a17 = twice(|y| y + 17, x);
                let a18 = twice(|y| y + 18, x);
                let a19 = twice(|y| y + 19, x);
                let a20 = twice(|y| y + 20, x);
                let a21 = twice(|y| y + 21, x);
                a0 + a1 + a2 + a3 + a4 + a5 + a6 + a7 + a8 + a9 + a10 + a11 + a12 + a13
                    + a14 + a15 + a16 + a17 + a18 + a19 + a20 + a21
            }, n);
            #[native] app(3)
        }"#
    );
    for _ in 0..4 {
        let (gx, mut rx) = start(BitFlags::empty()).await?;
        let comp = gx.compile(many_siblings.clone()).await?;
        let vals = produced(&gx, &mut rx, comp.exprs[0].id).await;
        assert_eq!(vals.len(), 1);
    }

    // 60 sibling calls to `visible` inside an outer `visible` (depth 2) all
    // resolve statically and preserve state when the outer select arm sleeps.
    {
        let mut src = String::from(
            "let visible = |show: bool, body: fn() -> i64| -> i64 \
             select show { true => body(), false => 0 };\n\
             let mut step: i64 = 0;\n\
             let shown = select step { 2 => false, _ => true };\n\
             visible(shown, || {\n\
             let f0 = visible(true, || { let mut c = 0; c <- step ~ c + 1; c });\n",
        );
        for i in 1..60 {
            src.push_str(&format!("let f{i} = visible(true, || {i});\n"));
        }
        src.push_str("f0\n})");
        let (gx, mut rx) = start(BitFlags::empty()).await?;
        let comp = gx.compile(ArcStr::from(src)).await?;
        let out = comp.exprs.last().unwrap().id;
        let mut vals = vec![produced(&gx, &mut rx, out).await.last().cloned().unwrap()];
        let env = gx.get_env().await?;
        let mut step = gx
            .compile_ref_by_name(&env, &Scope::root(), &ModPath::from(["step"]))
            .await?;
        for s in 1..=4i64 {
            step.set(s)?;
            vals.push(produced(&gx, &mut rx, out).await.last().cloned().unwrap());
        }
        // Step 0 -> 1, step 1 -> 2, step 2 (hidden) -> 0, step 3 (wakes) -> 3, step 4 -> 4
        assert_eq!(
            vals,
            vec![
                Value::I64(1),
                Value::I64(2),
                Value::I64(0),
                Value::I64(3),
                Value::I64(4),
            ]
        );
    }

    // Branching continuation recursion stays bounded and compiles quickly.
    let (gx, mut rx) = start(BitFlags::empty()).await?;
    let t0 = std::time::Instant::now();
    let comp = gx
        .compile(literal!(
            r#"{
                let rec f = |n: i64, g: fn(y: i64) -> i64| -> i64 select n {
                    0 => g(0),
                    _ => f(n - 1, |y| g(y + {
                        let tm_f = |#tm_d = ({ let tm_f = |tm_x: i64| (1); tm_f(0) }), tm_x: i64| tm_d;
                        g(0)
                    }))
                };
                f(3, |x| x)
            }"#
        ))
        .await?;
    let vals = produced(&gx, &mut rx, comp.exprs[0].id).await;
    assert_eq!(vals, vec![Value::I64(0)]);
    assert!(t0.elapsed() < Duration::from_secs(5), "took {:?}", t0.elapsed());

    // `#[native]` on a call that hits the static re-entry cap reports the cap
    // directly rather than claiming the callee is a run-time value.
    let (gx, _rx) = start(BitFlags::empty()).await?;
    let err = gx
        .compile(literal!(
            r#"{
                let rec f = |n: i64, g: fn(y: i64) -> i64| -> i64 select n {
                    0 => g(0),
                    _ => f(n - 1, |y| g(y + 1))
                };
                #[native] f(3, |x| x)
            }"#
        ))
        .await
        .expect_err("depth-capped recursion must be refused by #[native]");
    let msg = format!("{err:#}");
    assert!(
        msg.contains("hit the static re-entry cap"),
        "expected re-entry cap reason, got: {msg}"
    );
    assert!(
        !msg.contains("run-time value"),
        "must not claim function is a run-time value: {msg}"
    );

    // Three nested uses of a HOF with many plain helper calls in between stay
    // static and fuse under `#[native]` (rev1227-35).
    let (gx, mut rx) = start(BitFlags::from(CFlag::BindBuiltins)).await?;
    let comp = gx
        .compile(literal!(
            r#"{
                let fold = |a: Array<'a>, init: 'b, f: fn(acc: 'b, x: 'a) -> 'b throws 'e| -> 'b throws 'e 'array_fold;
                let sum_by = |xs: Array<i64>, f: fn(x: i64) -> i64| -> i64 fold(xs, 0, |acc, x| acc + f(x));
                let sq = |x: i64| -> i64 x * x;
                let clamp = |x: i64| -> i64 select x { x if x > 100 => 100, x => x };
                let grid = |xs: Array<i64>| -> i64 sum_by(xs, |a| sum_by(xs, |b| {
                    let p = clamp(sq(a) + sq(b)) + clamp(sq(a) - sq(b)) + clamp(a * b) + clamp(sq(a + b)) + clamp(sq(a - b));
                    let q = clamp(sq(a) + sq(p)) + clamp(sq(p) - sq(b)) + clamp(p * b) + clamp(sq(p + b)) + clamp(sq(p - b));
                    let r = clamp(sq(q) + sq(p)) + clamp(sq(p) - sq(q)) + clamp(p * q) + clamp(sq(p + q)) + clamp(sq(p - q));
                    r + sum_by(xs, |c| clamp(c * p))
                }));
                #[native] grid([1, 2, 3])
            }"#
        ))
        .await?;
    let vals = produced(&gx, &mut rx, comp.exprs[0].id).await;
    assert_eq!(vals, vec![Value::I64(-1762727)]);

    // A CPS evaluator with 30 recursive arms stays bounded and compiles fast
    // instead of blowing up quadratically before the budget kicks in (rev1227-36).
    let mut cps = String::from("{\ntype E = [`Lit(i64)");
    for i in 0..30 {
        cps.push_str(&format!(", `Op{i}(E)"));
    }
    cps.push_str(
        "];\nlet rec eval = |e: E, k: fn(x: i64) -> i64| -> i64 select e {\n  `Lit(x) => k(x)",
    );
    for i in 0..30 {
        cps.push_str(&format!(",\n  `Op{i}(a) => eval(a, |x| k(x + {i}))"));
    }
    cps.push_str("\n};\neval(`Op0(`Op1(`Op2(`Lit(1)))), |x| x)\n}");
    let (gx, mut rx) = start(BitFlags::empty()).await?;
    let t_cps = std::time::Instant::now();
    let comp = gx.compile(ArcStr::from(cps)).await?;
    let vals = produced(&gx, &mut rx, comp.exprs[0].id).await;
    assert_eq!(vals, vec![Value::I64(4)]);
    assert!(
        t_cps.elapsed() < Duration::from_secs(3),
        "30-arm CPS evaluator took {:?}",
        t_cps.elapsed()
    );
    Ok(())
}

/// Passing a function over a 26-layer acyclic helper DAG, a 28-layer helper DAG
/// over a `let rec` helper, and running a closure-wrapping recursion all finish
/// linearly thanks to closed-cycle fingerprint memoization and O(1) stack checks.
#[tokio::test(flavor = "multi_thread", worker_threads = 2)]
async fn fn_def_fingerprint_dag_and_closure_chain_scale_linearly() -> Result<()> {
    let mut src = String::from(
        "{\nlet a0 = |x: i64| -> i64 x + 1;\nlet b0 = |x: i64| -> i64 x + 2;\n",
    );
    for i in 1..=26 {
        for name in ["a", "b"] {
            src.push_str(&format!(
                "let {name}{i} = |x: i64| -> i64 select x {{ 0 => a{}(x), _ => b{}(x) }};\n",
                i - 1,
                i - 1
            ));
        }
    }
    src.push_str("let app = |g: fn(x: i64) -> i64, x: i64| -> i64 x;\napp(a26, 3)\n}");
    let (gx, mut rx) = start(CFlag::FusionDisabled.into()).await?;
    let t0 = std::time::Instant::now();
    let comp = gx.compile(ArcStr::from(src)).await?;
    let vals = produced(&gx, &mut rx, comp.exprs[0].id).await;
    assert_eq!(vals, vec![Value::I64(3)]);
    assert!(
        t0.elapsed() < Duration::from_secs(3),
        "26-layer DAG took {:?} (expected milliseconds)",
        t0.elapsed()
    );

    // 28 layers of helpers sitting above a `let rec` helper stay linear too
    // (rev1227-38: took >40s before closed-cycle memoization).
    let mut rec_dag = String::from(
        "{\nlet rec down = |x: i64| -> i64 select x { 0 => 0, _ => down(x - 1) };\n\
         let a0 = |x: i64| -> i64 down(x);\nlet b0 = |x: i64| -> i64 down(x) + 1;\n",
    );
    for i in 1..28 {
        rec_dag.push_str(&format!(
            "let a{i} = |x: i64| -> i64 a{}(x) + b{}(x);\n\
             let b{i} = |x: i64| -> i64 a{}(x) - b{}(x);\n",
            i - 1,
            i - 1,
            i - 1,
            i - 1
        ));
    }
    rec_dag.push_str(
        "let pick = |f: fn(x: i64) -> i64, x: i64| -> i64 x + 1;\npick(a27, 3)\n}",
    );
    let (gx, mut rx) = start(CFlag::FusionDisabled.into()).await?;
    let t_rec = std::time::Instant::now();
    let comp = gx.compile(ArcStr::from(rec_dag)).await?;
    let vals = produced(&gx, &mut rx, comp.exprs[0].id).await;
    assert_eq!(vals, vec![Value::I64(4)]);
    assert!(
        t_rec.elapsed() < Duration::from_secs(3),
        "28-layer DAG over let rec took {:?} (expected milliseconds)",
        t_rec.elapsed()
    );

    // Deep closure-wrapping chain (rev1227-28): at depth 5000, unmemoized
    // fingerprinting takes >10s (cubic in depth), while memoized finishes well
    // under 3s.
    // CR claude for claude: [test-gap/low] The timing asserts of this test
    // count seconds, so they fail under the whole suite's load: the depth-5000
    // chain took 3.2 s of its 3 s in a gate at load 250, and the whole test
    // takes 1.1 s alone. Its instructions are the same on the base and on the
    // fix round's lane (3.85G for the chain). Count the fingerprint walks
    // instead, as `WIRE_STEPS` does for the wire bounds. (fix27-h-04)
    let (gx, mut rx) = start(CFlag::FusionDisabled.into()).await?;
    let t1 = std::time::Instant::now();
    let comp = gx
        .compile(literal!(
            r#"{
                let rec f = |n: i64, g: fn(x: i64) -> i64| -> i64 select n {
                    0 => 0,
                    _ => f(n - 1, |x| g(x) + 1)
                };
                f(5000, |x| x)
            }"#
        ))
        .await?;
    let vals = produced(&gx, &mut rx, comp.exprs[0].id).await;
    assert_eq!(vals, vec![Value::I64(0)]);
    assert!(
        t1.elapsed() < Duration::from_secs(3),
        "depth-5000 closure-wrapping chain took {:?}",
        t1.elapsed()
    );

    let (gx, mut rx) = start(CFlag::FusionDisabled.into()).await?;
    let t2 = std::time::Instant::now();
    let comp = gx
        .compile(literal!(
            r#"{
                let rec sum = |n: i64, k: fn(x: i64) -> i64| -> i64 select n {
                    0 => k(0),
                    n => sum(n - 1, |x| k(x + n))
                };
                sum(400, |x| x)
            }"#
        ))
        .await?;
    let vals = produced(&gx, &mut rx, comp.exprs[0].id).await;
    assert_eq!(vals, vec![Value::I64(80200)]);
    assert!(
        t2.elapsed() < Duration::from_secs(5),
        "depth-400 CPS chain took {:?}",
        t2.elapsed()
    );
    Ok(())
}

/// Nested uses of a HOF (`array::map` inside `array::map`, data-dispatched
/// views, nested `panel`/`wrap` through a struct field) pause and resume across
/// arm sleep in both engines, while single-turn dynamic mutual recursion still
/// deletes shrunk depths.
#[tokio::test(flavor = "multi_thread", worker_threads = 2)]
async fn nested_hof_and_data_view_pause_while_dynamic_mutual_rec_deletes() -> Result<()> {
    for flags in
        [BitFlags::from(CFlag::BindBuiltins), CFlag::BindBuiltins | CFlag::FusionDisabled]
    {
        // 1. Nested map inside select arm inside map callback keeps state.
        let (gx, mut rx) = start(flags).await?;
        let comp = gx
            .compile(literal!(
                r#"
                let map = |a: Array<'a>, f: fn(x: 'a) -> 'b throws 'e| -> Array<'b> throws 'e 'array_map;
                let mut clk: i64 = 0;
                let open = select clk { 3 | 4 => false, _ => true };
                let tick = |k: i64| -> i64 {
                    let mut n = 0;
                    n <- k ~ n + 1;
                    n
                };
                let nested = map([1], |i|
                    select open { true => map([1, 2], |j| tick(clk)), false => [] });
                nested
                "#
            ))
            .await?;
        let out = comp.exprs.last().unwrap().id;
        let mut seen = vec![produced(&gx, &mut rx, out).await.last().cloned().unwrap()];
        let env = gx.get_env().await?;
        let mut clk =
            gx.compile_ref_by_name(&env, &Scope::root(), &ModPath::from(["clk"])).await?;
        for step in 1..=6i64 {
            clk.set(step)?;
            seen.push(produced(&gx, &mut rx, out).await.last().cloned().unwrap());
        }
        let counts: Vec<Vec<i64>> = seen
            .iter()
            .map(|v| match v {
                Value::Array(outer) => match outer.first() {
                    Some(Value::Array(inner)) => inner
                        .iter()
                        .map(|x| match x {
                            Value::I64(n) => *n,
                            other => panic!("unexpected inner {other:?}"),
                        })
                        .collect(),
                    other => panic!("unexpected outer {other:?}"),
                },
                other => panic!("unexpected {other:?}"),
            })
            .collect();
        assert_eq!(
            counts,
            vec![
                vec![1, 1],
                vec![2, 2],
                vec![3, 3],
                vec![],
                vec![],
                vec![4, 4],
                vec![5, 5],
            ],
            "nested map reset on wake (flags={flags:?})"
        );

        // 2. Data-dispatched view in map callback calling map resumes in both engines.
        let (gx, mut rx) = start(flags).await?;
        let comp = gx
            .compile(literal!(
                r#"
                let map = |a: Array<'a>, f: fn(x: 'a) -> 'b throws 'e| -> Array<'b> throws 'e 'array_map;
                let mut clk: i64 = 0;
                let tab = select clk { 3 | 4 => `Log, _ => `Table };
                let table = |k: i64| -> i64 {
                    let mut n = 0;
                    n <- k ~ n + 1;
                    let rows = map([1, 2], |r| r + n);
                    rows[1]$
                };
                let page = |k: i64| -> i64 select tab { `Table => table(k), `Log => 0 };
                let views = [{ render: page }];
                map(views, |v| (v.render)(clk))
                "#
            ))
            .await?;
        let out = comp.exprs.last().unwrap().id;
        let mut seen = vec![produced(&gx, &mut rx, out).await.last().cloned().unwrap()];
        let env = gx.get_env().await?;
        let mut clk =
            gx.compile_ref_by_name(&env, &Scope::root(), &ModPath::from(["clk"])).await?;
        for step in 1..=6i64 {
            clk.set(step)?;
            seen.push(produced(&gx, &mut rx, out).await.last().cloned().unwrap());
        }
        let vals: Vec<i64> = seen
            .iter()
            .map(|v| match v {
                Value::Array(a) => match a.first() {
                    Some(Value::I64(n)) => *n,
                    other => panic!("unexpected {other:?}"),
                },
                other => panic!("unexpected {other:?}"),
            })
            .collect();
        assert_eq!(vals, vec![3, 4, 5, 0, 0, 6, 7], "flags={flags:?}");

        // 3. Nested `wrap` -> `panel` through struct field keeps state.
        let (gx, mut rx) = start(flags).await?;
        let comp = gx
            .compile(literal!(
                r#"
                let mut step: i64 = 0;
                let panel = |show: bool, body: fn() -> i64| -> i64 select show {
                    true => body(),
                    false => -1
                };
                let wrap = |show: bool, body: fn() -> i64| -> i64 panel(show, body);
                let b = select step { 3 => false, _ => true };
                let leaf = || {
                    let mut n = 0;
                    n <- step ~ n + 1;
                    n
                };
                let mid = || wrap(true, leaf);
                let pages = [{ body: mid }];
                wrap(b, pages[0]$.body)
                "#
            ))
            .await?;
        let out = comp.exprs.last().unwrap().id;
        let mut seen = vec![produced(&gx, &mut rx, out).await.last().cloned().unwrap()];
        let env = gx.get_env().await?;
        let mut step = gx
            .compile_ref_by_name(&env, &Scope::root(), &ModPath::from(["step"]))
            .await?;
        for s in 1..=5i64 {
            step.set(s)?;
            seen.push(produced(&gx, &mut rx, out).await.last().cloned().unwrap());
        }
        let vals: Vec<i64> = seen
            .iter()
            .map(|v| match v {
                Value::I64(n) => *n,
                other => panic!("unexpected {other:?}"),
            })
            .collect();
        assert_eq!(vals, vec![1, 2, 3, -1, 4, 5], "wrap in wrap reset (flags={flags:?})");

        // 4. Single-turn dynamic mutual recursion (`a -> b -> a(0)`) still deletes
        // shrunk depths when driven by 2, 0, 2.
        let (gx, mut rx) = start(flags).await?;
        let comp = gx
            .compile(literal!(
                r#"
                let mut b: fn(n: i64) -> i64 = |m: i64| 0;
                let a = |n: i64| -> i64 select n {
                    0 => 0,
                    _ => {
                        let mut c = 0;
                        c <- n ~ c + 1;
                        c + b(n - 1)
                    }
                };
                b <- |m: i64| -> i64 select m {
                    0 => 0,
                    _ => {
                        let mut c = 0;
                        c <- m ~ c + 1;
                        c + a(m - 1)
                    }
                };
                let mut t: i64 = 0;
                a(t)
                "#
            ))
            .await?;
        let out = comp.exprs.last().unwrap().id;
        let _ = produced(&gx, &mut rx, out).await;
        let env = gx.get_env().await?;
        let mut t =
            gx.compile_ref_by_name(&env, &Scope::root(), &ModPath::from(["t"])).await?;
        let mut answers = Vec::new();
        for v in [2i64, 0, 2] {
            t.set(v)?;
            let batch = produced(&gx, &mut rx, out).await;
            answers.push(batch.last().cloned().unwrap());
        }
        // First t=2: a(2) settles to c=1, b(1) settles to c=1 -> 2.
        // t=0: 0 (b(1) deleted!).
        // Second t=2: a(2) settles to c=2, fresh b(1) settles to c=1 -> 3 (NOT 4!).
        assert_eq!(
            answers,
            vec![Value::I64(2), Value::I64(0), Value::I64(3)],
            "single-turn dynamic mutual recursion did not delete depth (flags={flags:?})"
        );

        // 5. Single-turn dynamic mutual recursion with a `fn(..)` parameter
        // (even one that the body calls) and with an `Any` parameter (even when
        // passed `b` itself) still deletes shrunk depths (rev1227-37).
        for (label, prog) in [
            (
                "fn param",
                literal!(
                    r#"
                    let mut b: fn(n: i64, f: fn(x: i64) -> i64) -> i64 = |m: i64, f: fn(x: i64) -> i64| 0;
                    let a = |n: i64, f: fn(x: i64) -> i64| -> i64 select n {
                        0 => 0,
                        _ => {
                            let mut c = 0;
                            c <- n ~ c + 1;
                            f(c) + b(n - 1, f)
                        }
                    };
                    b <- |m: i64, f: fn(x: i64) -> i64| -> i64 select m {
                        0 => 0,
                        _ => {
                            let mut c = 0;
                            c <- m ~ c + 1;
                            f(c) + a(m - 1, f)
                        }
                    };
                    let mut t: i64 = 0;
                    a(t, |x| x)
                    "#
                ),
            ),
            (
                "any param",
                literal!(
                    r#"
                    let mut b: fn(n: i64, f: Any) -> i64 = |m: i64, f: Any| 0;
                    let a = |n: i64, f: Any| -> i64 select n {
                        0 => 0,
                        _ => {
                            let mut c = 0;
                            c <- n ~ c + 1;
                            c + b(n - 1, f)
                        }
                    };
                    b <- |m: i64, f: Any| -> i64 select m {
                        0 => 0,
                        _ => {
                            let mut c = 0;
                            c <- m ~ c + 1;
                            c + a(m - 1, f)
                        }
                    };
                    let mut t: i64 = 0;
                    a(t, b)
                    "#
                ),
            ),
        ] {
            let (gx, mut rx) = start(flags).await?;
            let comp = gx.compile(prog).await?;
            let out = comp.exprs.last().unwrap().id;
            let _ = produced(&gx, &mut rx, out).await;
            let env = gx.get_env().await?;
            let mut t = gx
                .compile_ref_by_name(&env, &Scope::root(), &ModPath::from(["t"]))
                .await?;
            let mut answers = Vec::new();
            for v in [2i64, 0, 2] {
                t.set(v)?;
                let batch = produced(&gx, &mut rx, out).await;
                answers.push(batch.last().cloned().unwrap());
            }
            assert_eq!(
                answers,
                vec![Value::I64(2), Value::I64(0), Value::I64(3)],
                "mutual recursion ({label}) did not delete depth (flags={flags:?})"
            );
        }

        // 6. Nested HOF passing a struct holding a callback pauses and resumes.
        let (gx, mut rx) = start(flags).await?;
        let comp = gx
            .compile(literal!(
                r#"
                let mut step: i64 = 0;
                let render_box = |show: bool, w: { draw: fn() -> i64 }| -> i64 select show {
                    true => (w.draw)(),
                    false => -1
                };
                let b = select step { 3 => false, _ => true };
                let leaf = || {
                    let mut n = 0;
                    n <- step ~ n + 1;
                    n
                };
                let mid = || render_box(true, { draw: leaf });
                let boxes = [{ draw: mid }];
                render_box(b, boxes[0]$)
                "#
            ))
            .await?;
        let out = comp.exprs.last().unwrap().id;
        let mut seen = vec![produced(&gx, &mut rx, out).await.last().cloned().unwrap()];
        let env = gx.get_env().await?;
        let mut step = gx
            .compile_ref_by_name(&env, &Scope::root(), &ModPath::from(["step"]))
            .await?;
        for s in 1..=5i64 {
            step.set(s)?;
            seen.push(produced(&gx, &mut rx, out).await.last().cloned().unwrap());
        }
        let vals: Vec<i64> = seen
            .iter()
            .map(|v| match v {
                Value::I64(n) => *n,
                other => panic!("unexpected {other:?}"),
            })
            .collect();
        assert_eq!(
            vals,
            vec![1, 2, 3, -1, 4, 5],
            "nested struct-callback HOF reset (flags={flags:?})"
        );
    }
    Ok(())
}

/// Pure collection runners (`MapQ` and `FoldQ`) preserve trait-dispatch `MOVED`
/// results when a union element, union capture, or union fold `init` fires.
#[tokio::test(flavor = "multi_thread", worker_threads = 2)]
async fn pure_collection_dispatch_updates_on_union_element_capture_and_init() -> Result<()>
{
    for flags in
        [CFlag::BindBuiltins | CFlag::FusionDisabled, BitFlags::from(CFlag::BindBuiltins)]
    {
        let (gx, mut rx) = start(flags).await?;
        let comp = gx
            .compile(literal!(
                r#"
                let map = |a: Array<'a>, f: fn(x: 'a) -> 'b throws 'e| -> Array<'b> throws 'e 'array_map;
                let fold = |a: Array<'a>, init: 'b, f: fn(acc: 'b, x: 'a) -> 'b throws 'e| -> 'b throws 'e 'array_fold;
                trait T { val m: fn(self, s: string) -> i64 };
                impl T for i64 { let m = |s, k| select k { "a" => 1, _ => -1 } };
                impl T for string { let m = |s, k| select k { "a" => 2, _ => -2 } };
                let name = "a";
                let mut step: i64 = 0;
                let a: Array<[i64, string]> = select step {
                    0 => [1, 1],
                    1 => [1, "b"],
                    2 => ["a", "b"],
                    _ => ["a", 1]
                };
                let cap: [i64, string] = select step { 0 | 2 => 1, _ => "b" };
                let init_u: [i64, string] = select step { 0 | 2 => 1, _ => "b" };
                let map_elem = map(a, |x| T::m(x, name));
                let fold_elem = fold(a, 0, |acc, x| acc * 10 + T::m(x, name));
                let map_cap = map([0], |_| T::m(cap, name));
                let fold_cap = fold([0], 0, |acc, _| acc * 10 + T::m(cap, name));
                let fold_init = fold([0], init_u, |acc, _| T::m(acc, name));
                (step ~ map_elem, step ~ fold_elem, step ~ map_cap, step ~ fold_cap, step ~ fold_init)
                "#
            ))
            .await?;
        let out = comp.exprs.last().unwrap().id;
        let mut seen = produced(&gx, &mut rx, out).await;
        let env = gx.get_env().await?;
        let mut step = gx
            .compile_ref_by_name(&env, &Scope::root(), &ModPath::from(["step"]))
            .await?;
        for s in 1..=3i64 {
            step.set(s)?;
            seen.extend(produced(&gx, &mut rx, out).await);
        }
        let printed: Vec<String> =
            seen.iter().map(|v| format!("{}", graphix_compiler::typ::Naked(v))).collect();
        assert_eq!(
            printed,
            vec![
                "([1, 1], 11, [1], 1, 1)",
                "([1, 2], 12, [2], 2, 2)",
                "([2, 2], 22, [1], 1, 1)",
                "([2, 1], 21, [2], 2, 2)",
            ],
            "flags={flags:?}"
        );
    }
    Ok(())
}

/// The debugger cycle log drops `Value::Abstract` handles immediately instead
/// of retaining them for 256 cycles, and caps large collections without walking
/// every element.
#[tokio::test(flavor = "multi_thread", worker_threads = 2)]
async fn debugger_cycle_log_drops_abstracts_and_caps_large_values() -> Result<()> {
    use netidx_value::{Abstract, ValArray};
    use std::sync::{
        Arc as StdArc,
        atomic::{AtomicBool, Ordering},
    };

    #[derive(Debug)]
    struct DropWitness(StdArc<AtomicBool>);
    impl Drop for DropWitness {
        fn drop(&mut self) {
            self.0.store(true, Ordering::SeqCst);
        }
    }
    impl PartialEq for DropWitness {
        fn eq(&self, other: &Self) -> bool {
            StdArc::ptr_eq(&self.0, &other.0)
        }
    }
    impl Eq for DropWitness {}
    impl PartialOrd for DropWitness {
        fn partial_cmp(&self, other: &Self) -> Option<std::cmp::Ordering> {
            Some(self.cmp(other))
        }
    }
    impl Ord for DropWitness {
        fn cmp(&self, other: &Self) -> std::cmp::Ordering {
            (StdArc::as_ptr(&self.0) as usize).cmp(&(StdArc::as_ptr(&other.0) as usize))
        }
    }
    impl std::hash::Hash for DropWitness {
        fn hash<H: std::hash::Hasher>(&self, state: &mut H) {
            (StdArc::as_ptr(&self.0) as usize).hash(state);
        }
    }
    impl netidx_core::pack::Pack for DropWitness {
        fn encoded_len(&self) -> usize {
            0
        }
        fn encode(
            &self,
            _: &mut impl bytes::BufMut,
        ) -> std::result::Result<(), PackError> {
            Err(PackError::InvalidFormat)
        }
        fn decode(_: &mut impl bytes::Buf) -> std::result::Result<Self, PackError> {
            Err(PackError::InvalidFormat)
        }
    }

    static WITNESS_WRAP: std::sync::OnceLock<
        netidx_value::abstract_type::AbstractWrapper<DropWitness>,
    > = std::sync::OnceLock::new();
    let wrap = WITNESS_WRAP.get_or_init(|| {
        Abstract::register(graphix_compiler::AbstractTypeRegistry::uuid::<DropWitness>(
            "test_drop_witness",
        ))
        .expect("register DropWitness")
    });

    let (gx, mut rx) = start(BitFlags::empty()).await?;
    let _drain = tokio::spawn(async move { while rx.recv().await.is_some() {} });
    let _comp = gx
        .compile(literal!("let mut res: Any = null; let mut rows: Any = null; res"))
        .await?;
    gx.wait_idle().await?;

    let debugger = Debugger::new(gx.clone());
    let (ours, theirs) = tokio::io::duplex(1 << 16);
    let served = tokio::spawn(async move { debugger.serve(theirs).await });
    let mut client = Client::connect(ours).await?;
    let info = client.ask(Command::Info).await?;
    assert!(matches!(info, Outcome::Ok(Reply::Info { .. })), "{info:?}");

    let env = gx.get_env().await?;
    let mut res_ref =
        gx.compile_ref_by_name(&env, &Scope::root(), &ModPath::from(["res"])).await?;
    let mut rows_ref =
        gx.compile_ref_by_name(&env, &Scope::root(), &ModPath::from(["rows"])).await?;

    // Deliver a Value::Abstract witness, then replace it: the cycle log must
    // NOT pin the old Abstract handle.
    let dropped1 = StdArc::new(AtomicBool::new(false));
    res_ref.set(wrap.wrap(DropWitness(dropped1.clone())))?;
    gx.wait_idle().await?;
    assert!(!dropped1.load(Ordering::SeqCst), "live binding must hold handle");

    let dropped2 = StdArc::new(AtomicBool::new(false));
    res_ref.set(wrap.wrap(DropWitness(dropped2.clone())))?;
    gx.wait_idle().await?;
    assert!(
        dropped1.load(Ordering::SeqCst),
        "replaced Abstract handle must drop immediately even with debugger cycle log active"
    );

    // Deliver a short `Value::Bytes` slice of a 2 MB backing buffer, then
    // replace it: the cycle log must NOT pin the backing buffer (rev1227-39).
    struct DropBuf(Vec<u8>, StdArc<AtomicBool>);
    impl AsRef<[u8]> for DropBuf {
        fn as_ref(&self) -> &[u8] {
            &self.0
        }
    }
    impl Drop for DropBuf {
        fn drop(&mut self) {
            self.1.store(true, Ordering::SeqCst);
        }
    }
    let buf_dropped = StdArc::new(AtomicBool::new(false));
    let backing = bytes::Bytes::from_owner(DropBuf(
        vec![0xabu8; 2 * 1024 * 1024],
        buf_dropped.clone(),
    ));
    let hdr = backing.slice(0..8);
    drop(backing);
    res_ref.set(Value::Bytes(hdr.into()))?;
    gx.wait_idle().await?;
    assert!(!buf_dropped.load(Ordering::SeqCst), "live binding must hold slice");
    res_ref.set(Value::Null)?;
    gx.wait_idle().await?;
    assert!(
        buf_dropped.load(Ordering::SeqCst),
        "short Bytes slice must not pin its backing buffer in the debugger cycle log"
    );

    // Deliver a large array containing a drop witness, then replace it:
    // the array must not be pinned and the logged string must be capped.
    let arr_dropped = StdArc::new(AtomicBool::new(false));
    let big = Value::Array(ValArray::from_iter(
        std::iter::once(wrap.wrap(DropWitness(arr_dropped.clone())))
            .chain((1..50_000i64).map(Value::I64)),
    ));
    rows_ref.set(big)?;
    gx.wait_idle().await?;
    rows_ref.set(Value::Null)?;
    gx.wait_idle().await?;
    assert!(
        arr_dropped.load(Ordering::SeqCst),
        "replaced large array must drop immediately even with debugger cycle log active"
    );

    // Deliver nested 10 MB Bytes and quoted String leaves over several cycles:
    // formatting must stop at the leaf cap without encoding or escaping whole
    // payloads.
    let big_bytes =
        Value::Bytes(bytes::Bytes::from(vec![0x5au8; 10 * 1024 * 1024]).into());
    let big_quoted = Value::String(ArcStr::from(r#"x"y[z]"#.repeat(1_500_000)));
    let nested_bytes = Value::Array(ValArray::from_iter([Value::I64(7), big_bytes]));
    let nested_str = Value::Array(ValArray::from_iter([Value::I64(8), big_quoted]));
    let t_start = std::time::Instant::now();
    for _ in 0..8 {
        rows_ref.set(nested_bytes.clone())?;
        gx.wait_idle().await?;
        rows_ref.set(nested_str.clone())?;
        gx.wait_idle().await?;
    }
    assert!(
        t_start.elapsed() < Duration::from_secs(2),
        "nested large leaf logging took too long: {:?}",
        t_start.elapsed()
    );

    let cycles = client.ask(Command::Cycles { last: Some(25) }).await?;
    match cycles {
        Outcome::Ok(Reply::Cycles { cycles }) => {
            let logged: Vec<&str> = cycles
                .iter()
                .flat_map(|c| c.delivered.iter())
                .filter(|d| d.name == "rows" && d.value.as_deref() != Some("null"))
                .filter_map(|d| d.value.as_deref())
                .collect();
            assert!(!logged.is_empty(), "expected logged rows deliveries");
            for text in &logged {
                assert!(text.ends_with('…'), "expected truncated rows text, got: {text}");
                assert!(
                    text.len() <= 264,
                    "logged text too long ({} bytes): {text}",
                    text.len()
                );
            }
            assert!(
                logged.iter().any(|t| t.starts_with("[7, bytes:")),
                "expected capped nested bytes entry in {logged:?}"
            );
            assert!(
                logged.iter().any(|t| t.starts_with(r#"[8, "x\"y\[z\]"#)),
                "expected capped nested quoted string entry in {logged:?}"
            );
            let res_bytes: Vec<&str> = cycles
                .iter()
                .flat_map(|c| c.delivered.iter())
                .filter(|d| d.name == "res")
                .filter_map(|d| d.value.as_deref())
                .filter(|v| v.starts_with("bytes:"))
                .collect();
            assert!(
                !res_bytes.is_empty(),
                "expected formatted short bytes slice logged for res"
            );
        }
        other => bail!("unexpected cycles reply: {other:?}"),
    }

    drop(client);
    let _ = timeout(Duration::from_secs(5), served).await;
    Ok(())
}
