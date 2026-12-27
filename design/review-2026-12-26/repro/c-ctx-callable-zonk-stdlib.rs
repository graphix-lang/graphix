//! c-ctx-callable-zonk.rs with graphix-tests' packages registered and no program.
//!
//! cp this file to stdlib/graphix-tests/tests/review_c_ctx_2.rs and run
//!   cargo test -p graphix-tests --test review_c_ctx_2 -- --nocapture
//!
//! observed (dev profile): 1346 binds, 610 definitions; about 970 us a callable
//!   and 290 us an input, where an empty program's callable costs 40 us

use anyhow::{Context, Result};
use arcstr::{ArcStr, literal};
use enumflags2::BitFlags;
use graphix_compiler::{CFlag, rt::GXEvent};
use graphix_package_core::testing;
use std::time::Instant;
use tokio::sync::mpsc;

const TEST_REGISTER: &[&dyn graphix_package::Package] = graphix_package::package_refs!();

#[tokio::test(flavor = "multi_thread")]
async fn a_callable_under_the_stdlib() -> Result<()> {
    let (tx, mut rx) = mpsc::channel(1000);
    let cfg = testing::config(tx, TEST_REGISTER, vec![], |_| {})?
        .flags(BitFlags::from(CFlag::FusionDisabled));
    let ctx = testing::TestCtx::start(cfg).await?;
    let gx = ctx.rt.clone();
    let m = gx.compile(literal!("|c: i64| c + 1")).await?;
    let out = m.exprs.last().context("no callback")?.id;
    let cb = 'found: loop {
        let mut batch = rx.recv().await.context("runtime ended")?;
        for e in batch.drain(..) {
            if let GXEvent::Updated(id, v) = e
                && id == out
            {
                break 'found v;
            }
        }
    };
    let drain = tokio::spawn(async move { while rx.recv().await.is_some() {} });
    gx.wait_idle().await?;
    let s = gx.env_stats().await?;
    println!("{} binds, {} definitions", s.by_id_len, s.lambda_defs_len);
    for _ in 0..3 {
        const N: usize = 100;
        let mut held = Vec::with_capacity(N);
        let st = Instant::now();
        for _ in 0..N {
            held.push(gx.compile_callable(cb.clone()).await?);
        }
        let callable = st.elapsed().as_secs_f64() * 1e6 / N as f64;
        let st = Instant::now();
        for i in 0..N {
            gx.compile(ArcStr::from(format!("(|c: i64| c + 1)({i})").as_str())).await?;
        }
        let input = st.elapsed().as_secs_f64() * 1e6 / N as f64;
        println!("{callable:.0} us a callable, {input:.0} us an input");
    }
    ctx.shutdown().await;
    drain.abort();
    Ok(())
}
