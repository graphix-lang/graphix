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
        proto::{Command, Outcome, Reply},
    },
    props,
};
use graphix_compiler::{
    Apply, BindId, BuiltIn, CFlag, CompileCtx, Effect, ExecCtx, Node, Scope, StopCause,
    expr::{
        Load, ModPath, ModuleResolver, Origin, Probes, Resolution, ResolverRef, VfsEntry,
        VfsResolver,
    },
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
    let m = gx.compile(literal!("let s = {a: 1, b: 2}; let r = &mut s.a; s")).await?;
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
               let f: fn() -> i64 = || u;\n\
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
    let _loop = gx.compile(literal!("let n = 0; n <- n + 1")).await?;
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
            .compile(literal!("let x: i64 = 0; let s = {a: 1, b: 2}; let r = &mut s.a"))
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
