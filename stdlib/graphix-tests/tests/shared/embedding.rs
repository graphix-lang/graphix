//! The embedder's API over a running program: callables, their
//! arguments, and `set_many`.

use crate::TEST_REGISTER;
use ahash::AHashMap;
use anyhow::{Context, Result, bail};
use arcstr::{ArcStr, literal};
use graphix_compiler::{
    expr::{VfsEntry, VfsResolver},
    rep,
    rt::{GXEvent, GXHandle},
};
use graphix_package_core::testing::{self, TestCtx, find_bind_id};
use netidx::{path::Path, protocol::valarray::ValArray, publisher::Value};
use poolshark::global::GPooled;
use std::time::Duration;
use tokio::sync::mpsc;

const PROG: &str = r#"
let h = 'a: Number |x: 'a| -> 'a x;
let g = |x| x;
let k = |x| x;
let sq = |x| x * x;
let lbl = |#tag, x: i64| (tag, x);
let arr = |xs: Array<'a>| array::len(xs);
let def_concrete = |#d = 1, x: i64| d + x;
let add1 = |x| x + 1;
let sel = |x| select x { `A => 1, `B => 2 };
let mut sink_val: bool = false;
let sink = |v| { sink_val <- v; null };
let any_arg = |x: Any| x;
let i = |x: i64| -> i64 x;
let z = || 42;
let d = |#k: i64 = 5| k + 1;
let kref: &fn(x: i64) -> i64 = &k;
let sx = 0;
let sy = 0;
let result = 0
"#;

async fn runtime_with_reuse(
    tx: mpsc::Sender<GPooled<Vec<GXEvent>>>,
    callable_reuse: bool,
) -> Result<TestCtx> {
    let tbl = AHashMap::from_iter([(
        Path::from("/test.gx"),
        VfsEntry::from(ArcStr::from(PROG)),
    )]);
    testing::TestCtx::start(testing::config(
        tx,
        TEST_REGISTER,
        vec![VfsResolver::new(tbl)],
        move |ctx| ctx.control.set_callable_reuse(callable_reuse),
    )?)
    .await
}

async fn runtime(tx: mpsc::Sender<GPooled<Vec<GXEvent>>>) -> Result<TestCtx> {
    runtime_with_reuse(tx, true).await
}

async fn compiles(gx: &GXHandle, text: &'static str) -> Result<()> {
    gx.compile(ArcStr::from(text)).await.map(|_| ()).with_context(|| format!("`{text}`"))
}

/// Refusing a generic lambda as a callable names the parameter to annotate
/// and leaves the definition's signature untouched for later calls.
#[tokio::test(flavor = "multi_thread")]
async fn a_callable_leaves_its_definitions_signature_alone() -> Result<()> {
    let (tx, mut rx) = mpsc::channel(1000);
    let ctx = runtime(tx).await?;
    let gx = ctx.rt.clone();
    let drain = tokio::spawn(async move { while rx.recv().await.is_some() {} });
    let m = gx.compile(literal!("mod test")).await?;
    for (name, param, uses) in [
        ("test::h", "`x`", ["test::h(2) + 2", "test::h(2.5) + 2.5"].as_slice()),
        ("test::g", "`x`", ["test::g(2) + 2", "str::len(test::g(\"t\"))"].as_slice()),
        ("test::k", "`x`", ["test::k(2) + 2", "str::len(test::k(\"t\"))"].as_slice()),
        ("test::sq", "`x`", ["test::sq(3)", "test::sq(1.5)"].as_slice()),
        ("test::lbl", "`#tag`", [].as_slice()),
        ("test::arr", "`xs`", [].as_slice()),
    ] {
        let r = gx.compile_ref(find_bind_id(&m.env, name)?).await?;
        let e = match gx.compile_callable(r.last.clone().context("no value")?).await {
            Ok(_) => bail!("{name} compiled as a callable with an open parameter"),
            Err(e) => e,
        };
        let msg = e.to_string();
        if !msg.contains(param) || !msg.contains("annotate") {
            bail!("{name}: unexpected refusal `{msg}`");
        }
        for u in uses {
            compiles(&gx, u).await?;
        }
    }
    // Concrete parameters — including `Any`, a defaulted label, an inferred
    // concrete parameter (`|x| x + 1`), and a contravariant sink/select
    // handler — compile and enforce their parameter type at call time.
    for (name, good, bad) in [
        ("test::def_concrete", Value::I64(1), Some(Value::from("bad"))),
        ("test::add1", Value::I64(1), Some(Value::from("bad"))),
        ("test::sink", Value::Bool(true), Some(Value::I64(1))),
        ("test::sel", rep::make_variant(literal!("A"), []), Some(Value::I64(1))),
        ("test::any_arg", Value::I64(1), None),
    ] {
        let r = gx.compile_ref(find_bind_id(&m.env, name)?).await?;
        let c = gx.compile_callable(r.last.clone().context("no value")?).await?;
        c.call(ValArray::from_iter_exact([good].into_iter())).await?;
        if let Some(bad) = bad {
            if c.call(ValArray::from_iter_exact([bad].into_iter())).await.is_ok() {
                bail!("{name} accepted a mistyped argument");
            }
        }
    }
    drop(m);
    ctx.shutdown().await;
    drain.abort();
    Ok(())
}

/// A dropped callable frees its arguments immediately when reuse is off,
/// and holds a single O(1) parked instance when reuse is on (freed when its
/// defining module drops).
#[tokio::test(flavor = "multi_thread")]
async fn a_dropped_callable_frees_its_arguments() -> Result<()> {
    // Reuse off: every dropped callable frees its argument entries immediately.
    let (tx, mut rx) = mpsc::channel(1000);
    let ctx = runtime_with_reuse(tx, false).await?;
    let gx = ctx.rt.clone();
    let drain = tokio::spawn(async move { while rx.recv().await.is_some() {} });
    let m = gx.compile(literal!("mod test")).await?;
    let r = gx.compile_ref(find_bind_id(&m.env, "test::i")?).await?;
    let lambda = r.last.clone().context("i has no value")?;
    for (call, wait) in [(false, true), (true, true), (true, false)] {
        gx.wait_idle().await?;
        let s0 = gx.env_stats().await?.store_len;
        for i in 0..20 {
            let c = gx.compile_callable(lambda.clone()).await?;
            if call {
                c.call(ValArray::from_iter_exact([Value::I64(i)].into_iter())).await?;
            }
            if wait {
                gx.wait_idle().await?;
            }
            drop(c);
        }
        gx.wait_idle().await?;
        let s1 = gx.env_stats().await?.store_len;
        if s1 != s0 {
            bail!(
                "reuse=false: 20 dropped callables (called: {call}, waited: {wait}) \
                 left {} store entries",
                s1 - s0
            );
        }
        let parked = gx.with_ctx(|ctx| ctx.rt.parked_roots_len()).await?;
        if parked != 0 {
            bail!("reuse=false: expected 0 parked roots, got {parked}");
        }
    }
    drop(r);
    drop(m);
    ctx.shutdown().await;
    drain.abort();

    // Reuse on: 20 sequential mount/drop cycles hold O(1) parked store entries
    // (after_20 == after_1), and dropping `m` returns store_len to s0.
    let (tx, mut rx) = mpsc::channel(1000);
    let ctx = runtime_with_reuse(tx, true).await?;
    let gx = ctx.rt.clone();
    let drain = tokio::spawn(async move { while rx.recv().await.is_some() {} });
    for (call, wait) in [(false, true), (true, true), (true, false)] {
        gx.wait_idle().await?;
        let s0 = gx.env_stats().await?.store_len;
        let m = gx.compile(literal!("mod test")).await?;
        let r = gx.compile_ref(find_bind_id(&m.env, "test::i")?).await?;
        let lambda = r.last.clone().context("i has no value")?;
        let mut after_1 = 0;
        let mut after_2 = 0;
        for i in 0..20 {
            let c = gx.compile_callable(lambda.clone()).await?;
            if call {
                c.call(ValArray::from_iter_exact([Value::I64(i)].into_iter())).await?;
            }
            if wait {
                gx.wait_idle().await?;
            }
            drop(c);
            if i == 0 || i == 1 {
                gx.wait_idle().await?;
                let len = gx.env_stats().await?.store_len;
                if i == 0 {
                    after_1 = len;
                } else {
                    after_2 = len;
                }
                let parked = gx.with_ctx(|ctx| ctx.rt.parked_roots_len()).await?;
                if parked != 1 {
                    bail!(
                        "reuse=true: expected 1 parked root after drop {i} \
                         (called: {call}, waited: {wait}), got {parked}"
                    );
                }
            }
        }
        gx.wait_idle().await?;
        let after_20 = gx.env_stats().await?.store_len;
        if call && wait {
            if after_20 != after_1 {
                bail!(
                    "reuse=true: 20 dropped callables (called: {call}, waited: {wait}) \
                     grew store from {after_1} to {after_20}"
                );
            }
        } else if after_20 != after_2 || after_2 > after_1 + 1 {
            bail!(
                "reuse=true: 20 dropped callables (called: {call}, waited: {wait}) \
                 grew store across {after_1} -> {after_2} -> {after_20}"
            );
        }
        let parked = gx.with_ctx(|ctx| ctx.rt.parked_roots_len()).await?;
        if parked != 1 {
            bail!(
                "reuse=true: expected 1 parked root after 20 drops \
                 (called: {call}, waited: {wait}), got {parked}"
            );
        }
        drop(r);
        drop(m);
        gx.wait_idle().await?;
        let after_drop = gx.env_stats().await?.store_len;
        let parked_after = gx.with_ctx(|ctx| ctx.rt.parked_roots_len()).await?;
        if after_drop != s0 || parked_after != 0 {
            bail!(
                "reuse=true: drop(m) (called: {call}, waited: {wait}) left \
                 store_len={after_drop} (expected {s0}) and parked={parked_after}"
            );
        }
    }
    ctx.shutdown().await;
    drain.abort();
    Ok(())
}

/// A lambda with no argument to deliver a call with is no callable.
#[tokio::test(flavor = "multi_thread")]
async fn a_callable_needs_an_argument() -> Result<()> {
    let (tx, mut rx) = mpsc::channel(1000);
    let ctx = runtime(tx).await?;
    let gx = ctx.rt.clone();
    let drain = tokio::spawn(async move { while rx.recv().await.is_some() {} });
    let m = gx.compile(literal!("mod test")).await?;
    for name in ["test::z", "test::d"] {
        let r = gx.compile_ref(find_bind_id(&m.env, name)?).await?;
        let e = match gx.compile_callable(r.last.clone().context("no value")?).await {
            Ok(_) => bail!("{name} compiled as a callable"),
            Err(e) => e,
        };
        if !e.to_string().contains("needs an argument") {
            bail!("{name}: {e}");
        }
    }
    drop(m);
    ctx.shutdown().await;
    drain.abort();
    Ok(())
}

/// The runtime refuses a call whose argument does not fit the callable's
/// signature, however the call was sent.
#[tokio::test(flavor = "multi_thread")]
async fn a_mistyped_call_is_refused() -> Result<()> {
    let (tx, mut rx) = mpsc::channel(1000);
    let ctx = runtime(tx).await?;
    let gx = ctx.rt.clone();
    let m = gx.compile(literal!("mod test")).await?;
    let r = gx.compile_ref(find_bind_id(&m.env, "test::i")?).await?;
    let c = gx.compile_callable(r.last.clone().context("i has no value")?).await?;
    let outputs = |rx: &mut mpsc::Receiver<poolshark::global::GPooled<Vec<GXEvent>>>| {
        let mut out = vec![];
        while let Ok(mut b) = rx.try_recv() {
            for e in b.drain(..) {
                if let GXEvent::Updated(id, v) = e
                    && id == c.expr
                {
                    out.push(graphix_package_core::testing::data(v))
                }
            }
        }
        out
    };
    gx.wait_idle().await?;
    outputs(&mut rx);
    let bad = ValArray::from_iter_exact([Value::String(literal!("no"))].into_iter());
    c.call_unchecked(bad.clone())?;
    gx.call(c.id(), bad)?;
    gx.wait_idle().await?;
    assert_eq!(outputs(&mut rx), Vec::<Value>::new());
    c.call(ValArray::from_iter_exact([Value::I64(3)].into_iter())).await?;
    gx.wait_idle().await?;
    assert_eq!(outputs(&mut rx), [Value::I64(3)]);
    drop((c, r, m));
    ctx.shutdown().await;
    Ok(())
}

/// An input that fails to compile changes nothing: no statement before
/// the failure runs or keeps a name, and a `catch` in it handles nothing
/// later.
#[tokio::test(flavor = "multi_thread")]
async fn a_failed_input_changes_nothing() -> Result<()> {
    let (tx, mut rx) = mpsc::channel(1000);
    let ctx = runtime(tx).await?;
    let gx = ctx.rt.clone();
    let drain = tokio::spawn(async move { while rx.recv().await.is_some() {} });
    gx.wait_idle().await?;
    let s0 = gx.env_stats().await?.store_len;
    if gx.compile(literal!("let b = 5; let d = nosuch")).await.is_ok() {
        bail!("an undefined name compiled");
    }
    if gx.compile(literal!("catch(e) e; let w = nosuch")).await.is_ok() {
        bail!("an undefined name compiled");
    }
    gx.wait_idle().await?;
    let s1 = gx.env_stats().await?.store_len;
    if s1 != s0 {
        bail!("failed inputs left {} store entries", s1 - s0);
    }
    gx.compile(literal!("error(`Boom)?")).await.context("a `?` after a failed catch")?;
    ctx.shutdown().await;
    drain.abort();
    Ok(())
}

/// A write still waiting when its expression is deleted goes with it.
#[tokio::test(flavor = "multi_thread")]
async fn a_deleted_writer_leaves_no_store_entry() -> Result<()> {
    let (tx, mut rx) = mpsc::channel(1000);
    let ctx = runtime(tx).await?;
    let gx = ctx.rt.clone();
    let drain = tokio::spawn(async move { while rx.recv().await.is_some() {} });
    gx.wait_idle().await?;
    let s0 = gx.env_stats().await?.store_len;
    for _ in 0..5 {
        let e = gx.compile(literal!("{ let mut x = 0; x <- x + 1; x }")).await?;
        tokio::time::sleep(Duration::from_millis(20)).await;
        drop(e);
    }
    gx.wait_idle().await?;
    let s1 = gx.env_stats().await?.store_len;
    if s1 != s0 {
        bail!("5 deleted writers left {} store entries", s1 - s0);
    }
    ctx.shutdown().await;
    drain.abort();
    Ok(())
}

async fn drain_until_idle(
    gx: &GXHandle,
    rx: &mut mpsc::Receiver<GPooled<Vec<GXEvent>>>,
    wid: Option<graphix_compiler::expr::ExprId>,
) -> Result<Vec<String>> {
    let mut seen = Vec::new();
    let mut take = |mut b: GPooled<Vec<GXEvent>>| {
        if let Some(wid) = wid {
            for e in b.drain(..) {
                if let GXEvent::Updated(id, v) = e
                    && id == wid
                {
                    seen.push(format!("{}", testing::data(v)));
                }
            }
        }
    };
    let idle = gx.wait_idle();
    tokio::pin!(idle);
    loop {
        tokio::select! {
            r = &mut idle => {
                r?;
                while let Ok(b) = rx.try_recv() {
                    take(b);
                }
                return Ok(seen);
            }
            Some(b) = rx.recv() => take(b),
        }
    }
}

/// Every write of a `set_many` lands in one cycle, even one whose
/// variable already has a write waiting: the set waits with it. Holding
/// the capacity-1 update channel parks the runtime in `send_batch`, so
/// both sends are queued into the next cycle's `sets` before it runs.
#[tokio::test(flavor = "current_thread")]
async fn set_many_lands_in_one_cycle() -> Result<()> {
    let (tx, mut rx) = mpsc::channel(1);
    let probe = tx.clone();
    let ctx = runtime(tx).await?;
    let gx = ctx.rt.clone();
    let m = gx.compile(literal!("mod test")).await?;
    drain_until_idle(&gx, &mut rx, None).await?;
    let sx = find_bind_id(&m.env, "test::sx")?;
    let sy = find_bind_id(&m.env, "test::sy")?;
    let w = gx.compile(literal!("(test::sx, test::sy)")).await?;
    let wid = w.exprs.last().context("no expr")?.id;
    drain_until_idle(&gx, &mut rx, None).await?;
    // Hold the sole channel slot so the blocker write's cycle parks in `send_batch`.
    let hold = probe.reserve().await?;
    gx.set(sx, Value::I64(99))?;
    // First query drains `Set(99)` into `do_cycle`; the second can answer only from
    // inside `send_batch`, once `do_cycle` has reached it and blocked on `hold`.
    gx.get_env().await?;
    gx.get_env().await?;
    gx.set(sx, Value::I64(5))?;
    gx.set_many([(sx, Value::I64(1)), (sy, Value::I64(2))])?;
    // Confirm `send_batch` pushed both writes into `sets` before releasing `hold`.
    gx.get_env().await?;
    drop(hold);
    let seen = drain_until_idle(&gx, &mut rx, Some(wid)).await?;
    assert_eq!(seen, ["[i64:99, i64:0]", "[i64:5, i64:0]", "[i64:1, i64:2]"]);
    drop(w);
    drop(m);
    ctx.shutdown().await;
    Ok(())
}

/// Netidx root loading runs through the same `RootFile` path as disk:
/// a sibling `.gxi` is fetched and enforced for both `root(Load::Netidx(..))`
/// and `check_with_resolvers(Load::Netidx(..), ..)`, and `check_with_resolvers`
/// uses the explicit override resolvers rather than the runtime's own.
#[tokio::test(flavor = "multi_thread")]
async fn netidx_root_enforces_sibling_gxi_and_uses_override_resolvers() -> Result<()> {
    use graphix_compiler::expr::Load;
    use graphix_package_sys::loader::NetidxResolver;

    let env = netidx::InternalOnly::new().await?;
    let _p_ok_gx = env.publisher().publish(
        Path::from("/app/ok.gx"),
        Value::String(literal!("#!/usr/bin/env graphix\nlet answer = 42;\nanswer\n")),
    )?;
    let _p_ok_gxi = env.publisher().publish(
        Path::from("/app/ok.gxi"),
        Value::String(literal!("val answer: i64\n")),
    )?;
    let _p_bad_gx = env.publisher().publish(
        Path::from("/app/bad.gx"),
        Value::String(literal!("let answer = \"not_an_int\";\nanswer\n")),
    )?;
    let _p_bad_gxi = env.publisher().publish(
        Path::from("/app/bad.gxi"),
        Value::String(literal!("val answer: i64\n")),
    )?;
    let _p_nosig_gx = env.publisher().publish(
        Path::from("/app/nosig.gx"),
        Value::String(literal!("let x = 7;\nx\n")),
    )?;
    env.publisher().flushed().await;

    let resolver = NetidxResolver::new(
        env.subscriber().clone(),
        Path::from("/app"),
        Some(Duration::from_secs(2)),
    );

    // 1. Runtime configured with NO netidx resolver: `check_with_resolvers`
    //    must consult the passed override resolver for `Load::Netidx`.
    let (tx, _rx) = mpsc::channel(10);
    let check_ctx =
        TestCtx::start(testing::config(tx, TEST_REGISTER, vec![], |_| {})?).await?;
    check_ctx
        .rt
        .check_with_resolvers(
            Load::Netidx(Path::from("/app/ok.gx")),
            vec![resolver.clone()],
            None,
        )
        .await
        .context("matching netidx root + .gxi should pass check")?;
    let mismatch = check_ctx
        .rt
        .check_with_resolvers(
            Load::Netidx(Path::from("/app/bad.gx")),
            vec![resolver.clone()],
            None,
        )
        .await
        .expect_err("mismatched netidx .gxi must be refused at check");
    let msg = format!("{mismatch:#}");
    assert!(
        msg.contains("val answer") && msg.contains("i64") && msg.contains("string"),
        "unexpected mismatch error: {msg}"
    );
    check_ctx
        .rt
        .check_with_resolvers(
            Load::Netidx(Path::from("/app/nosig.gx")),
            vec![resolver.clone()],
            None,
        )
        .await
        .context("netidx root without sibling .gxi should pass check")?;
    check_ctx.shutdown().await;

    // 2. Full runtime root execution (`Load::Netidx`) enforces `.gxi` too.
    let (tx, mut rx) = mpsc::channel(16);
    let ok_ctx = TestCtx::start(
        testing::config(tx, TEST_REGISTER, vec![resolver.clone()], |_| {})?
            .program(Load::Netidx(Path::from("/app/ok.gx"))),
    )
    .await?;
    let prog = ok_ctx.rt.program().await?.context("netidx root program")?;
    let prog_id = prog.exprs.last().context("no program expr")?.id;
    let seen = drain_until_idle(&ok_ctx.rt, &mut rx, Some(prog_id)).await?;
    assert_eq!(seen, ["i64:42"]);
    ok_ctx.shutdown().await;

    let (tx, _rx) = mpsc::channel(16);
    let bad_ctx = TestCtx::start(
        testing::config(tx, TEST_REGISTER, vec![resolver], |_| {})?
            .program(Load::Netidx(Path::from("/app/bad.gx"))),
    )
    .await?;
    let err = bad_ctx
        .rt
        .program()
        .await
        .expect_err("mismatched netidx .gxi must be refused at root load");
    let msg = format!("{err:#}");
    assert!(
        msg.contains("val answer") && msg.contains("i64") && msg.contains("string"),
        "unexpected root load mismatch error: {msg}"
    );
    bad_ctx.shutdown().await;
    Ok(())
}
