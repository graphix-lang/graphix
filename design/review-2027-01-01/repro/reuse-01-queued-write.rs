//! A write a callable queued to its own `let mut` outlives its drop: the next mount of
//! the same lambda gets it.
//!
//! cp this file to stdlib/graphix-tests/tests/shared/reuse_01.rs, add `mod reuse_01;` to
//! main.rs there, and run
//!   cargo test -p graphix-tests --test shared reuse_01 -- --nocapture
//!
//! expected: the second mount shows [0] with reuse off and on
//! observed (d93ffa8aa): reuse off [0]; reuse on [0, 3, 4], fused and not

use crate::TEST_REGISTER;
use anyhow::{Context, Result};
use arcstr::literal;
use enumflags2::BitFlags;
use graphix_compiler::{
    CFlag,
    rt::{
        GXEvent,
        debug::{Client, Debugger, proto::Command},
    },
};
use graphix_package_core::testing::{self, TestCtx};
use netidx::publisher::Value;
use netidx_value::ValArray;
use tokio::sync::mpsc;

async fn second_mount(no_fusion: bool, reuse: bool) -> Result<Vec<Value>> {
    let (tx, mut rx) = mpsc::channel(1000);
    let flags = match no_fusion {
        true => CFlag::FusionDisabled.into(),
        false => BitFlags::empty(),
    };
    let cfg = testing::config(tx, TEST_REGISTER, vec![], move |ctx| {
        ctx.control.set_callable_reuse(reuse)
    })?;
    let ctx = TestCtx::start(cfg.flags(flags)).await?;
    let gx = ctx.rt.clone();
    let f = gx
        .compile(literal!(
            "|c: i64| { let mut n = 0; n <- c; n <- c + 1; n <- c + 2; n }"
        ))
        .await?;
    let id = f.exprs.last().context("no expression")?.id;
    gx.wait_idle().await?;
    let mut seen = |id| {
        let mut vs = vec![];
        while let Ok(mut b) = rx.try_recv() {
            vs.extend(b.drain(..).filter_map(|e| match e {
                GXEvent::Updated(i, v) if i == id => Some(v),
                _ => None,
            }))
        }
        vs
    };
    let lambda = seen(id).pop().context("no lambda")?;
    let c1 = gx.compile_callable(lambda.clone()).await?;
    gx.wait_idle().await?;

    let (ours, theirs) = tokio::io::duplex(1 << 16);
    let dbg = Debugger::new(gx.clone());
    tokio::spawn(async move { dbg.serve(theirs).await });
    let mut client = Client::connect(ours).await?;
    client.request(Command::Pause).await?;
    c1.call_answered(ValArray::from_iter_exact([Value::I64(2)].into_iter()))?;
    // one cycle: the call runs, and its three writes wait
    client.request(Command::Step { cycles: None }).await?;
    client.request(Command::Wait).await?;
    drop(c1);
    let c2 = gx.compile_callable(lambda).await?;
    client.request(Command::Continue).await?;
    gx.wait_idle().await?;
    let vs = seen(c2.expr);
    drop((c2, client, f));
    ctx.shutdown().await;
    Ok(vs)
}

#[tokio::test(flavor = "multi_thread")]
async fn a_dropped_mounts_write_stays_out_of_the_next() -> Result<()> {
    let mut wrong = false;
    for no_fusion in [false, true] {
        for reuse in [false, true] {
            let vs = second_mount(no_fusion, reuse).await?;
            println!("no_fusion={no_fusion} reuse={reuse}: {vs:?}");
            wrong |= vs != [Value::I64(0)];
        }
    }
    assert!(!wrong);
    Ok(())
}
