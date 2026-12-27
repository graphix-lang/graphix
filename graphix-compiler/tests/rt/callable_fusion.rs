//! A callable's call site binds the lambda it was given when it is
//! compiled, so a pure body fuses as the same call written in Graphix
//! would.

use anyhow::{Context, Result};
use arcstr::literal;
use graphix_compiler::rt::{GXConfig, GXEvent, GXRt};
use graphix_compiler::{Scope, expr::ModPath};
use netidx_value::{ValArray, Value};
use poolshark::global::GPooled;
use std::time::Duration;
use tokio::sync::mpsc;

#[tokio::test(flavor = "multi_thread", worker_threads = 2)]
async fn a_pure_callable_fuses() -> Result<()> {
    let ctx = GXRt::new_state()?;
    let (tx, mut rx) = mpsc::channel::<GPooled<Vec<GXEvent>>>(100);
    let gx = GXConfig::builder(ctx, tx).build()?.start().await?;
    let _m = gx.compile(literal!("let h = |x: i64| -> i64 x * 2 + 1")).await?;
    let env = gx.get_env().await?;
    let r = gx.compile_ref_by_name(&env, &Scope::root(), &ModPath::from(["h"])).await?;
    let before = gx.fusion_stats().await?.fused;
    let c = gx.compile_callable(r.last.clone().context("h has no value")?).await?;
    assert!(gx.fusion_stats().await?.fused > before, "the callable's body did not fuse");
    c.call(ValArray::from_iter_exact([Value::I64(20)].into_iter())).await?;
    let answer = tokio::time::timeout(Duration::from_secs(5), async {
        while let Some(mut b) = rx.recv().await {
            for e in b.drain(..) {
                if let GXEvent::Updated(id, v) = e
                    && id == c.expr
                {
                    return Some(v);
                }
            }
        }
        None
    })
    .await?;
    assert_eq!(answer, Some(Value::I64(41)));
    Ok(())
}

#[tokio::test(flavor = "multi_thread", worker_threads = 2)]
async fn dropping_or_failed_callable_forgets_its_fusion_failures() -> Result<()> {
    let ctx = GXRt::new_state()?;
    let (tx, _rx) = mpsc::channel::<GPooled<Vec<GXEvent>>>(100);
    let gx = GXConfig::builder(ctx, tx).build()?.start().await?;
    let _m = gx
        .compile(literal!(
            "let mut s = 0; let h = |x: i64| { s <- x; x }; let bad = |x: i64| #[native] { s <- x; x }"
        ))
        .await?;
    let env = gx.get_env().await?;
    let r = gx.compile_ref_by_name(&env, &Scope::root(), &ModPath::from(["h"])).await?;
    let hv = r.last.clone().context("h has no value")?;
    let base = gx.fusion_stats().await?.failed.len();

    let c = gx.compile_callable(hv.clone()).await?;
    assert!(
        gx.fusion_stats().await?.failed.len() > base,
        "callable with connect must record a fusion failure"
    );
    drop(c);
    gx.wait_settled().await?;
    assert_eq!(
        gx.fusion_stats().await?.failed.len(),
        base,
        "dropping a callable must forget its fusion failures"
    );

    let rbad =
        gx.compile_ref_by_name(&env, &Scope::root(), &ModPath::from(["bad"])).await?;
    let badv = rbad.last.clone().context("bad has no value")?;
    assert!(gx.compile_callable(badv).await.is_err());
    assert_eq!(
        gx.fusion_stats().await?.failed.len(),
        base,
        "failed compile_callable rollback must forget its fusion failures"
    );
    Ok(())
}
