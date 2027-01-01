//! Callables that are added and never dropped never give back the JIT's code space:
//! `Jit::sweep` returns before it asks whether the generation is mostly dead.
//!
//! cp this file to graphix-compiler/tests/callable_01.rs and run
//!   cargo test -p graphix-compiler --test callable_01 -- --nocapture
//!
//! expected (a55678702, and this branch with callable-fixes.patch), at 6000 live:
//!   3544 KiB committed, 6 relocations
//! observed (aa50b1ce1): 24000 KiB committed, 0 relocations, 4 KiB a callable

use anyhow::{Context, Result};
use arcstr::literal;
use graphix_compiler::{
    Scope,
    expr::ModPath,
    rt::{GXConfig, GXEvent, GXRt},
};
use netidx_value::{ValArray, Value};
use poolshark::global::GPooled;
use tokio::sync::mpsc;

#[tokio::test(flavor = "multi_thread", worker_threads = 2)]
async fn growth() -> Result<()> {
    let ctx = GXRt::new_state()?;
    let (tx, mut rx) = mpsc::channel::<GPooled<Vec<GXEvent>>>(100);
    tokio::spawn(async move { while rx.recv().await.is_some() {} });
    let gx = GXConfig::builder(ctx, tx).build()?.start().await?;
    let _h = gx.compile(literal!("let h = |x: i64| -> i64 x * 2 + 1")).await?;
    let env = gx.get_env().await?;
    let r = gx.compile_ref_by_name(&env, &Scope::root(), &ModPath::from(["h"])).await?;
    let h = r.last.clone().context("h has no value")?;
    let mut held = Vec::new();
    for i in 1..=6000i64 {
        let c = gx.compile_callable(h.clone()).await?;
        c.call(ValArray::from_iter_exact([Value::I64(i)].into_iter())).await?;
        held.push(c);
        if i % 1000 == 0 {
            let s = gx.fusion_stats().await?;
            println!(
                "{i:>5} live callables: {:>6} KiB committed, {} relocations, retained {}",
                s.jit_committed / 1024,
                s.jit_relocations,
                s.retained
            );
        }
    }
    Ok(())
}
