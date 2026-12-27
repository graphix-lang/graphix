//! Compiling a callable costs the size of the whole program: `check_and_fuse_with`
//! zonks from `BindId::from_inner(0)`/`LambdaId::from_inner(0)`, so each callable
//! walks the type of every live binding and definition, twice.
//!
//! cp this file to graphix-compiler/tests/review_c_ctx_1.rs and run
//!   cargo test -p graphix-compiler --test review_c_ctx_1 -- --nocapture
//!
//! expected: the time per callable does not depend on how many unrelated
//!   functions the program holds, as an input that calls the same function
//! observed (dev profile):
//!       1 functions:       40 us a callable,      216 us an input
//!     500 functions:      273 us a callable,      235 us an input
//!    1000 functions:      579 us a callable,      249 us an input
//!    2000 functions:     1247 us a callable,      319 us an input
//!    4000 functions:     2491 us a callable,      400 us an input
//!    8000 functions:     5120 us a callable,      500 us an input
//!       1 functions:       35 us a callable,      220 us an input
//! c-ctx-callable-zonk-stdlib.rs measures it with the stdlib registered.

use anyhow::{Context, Result};
use arcstr::ArcStr;
use enumflags2::BitFlags;
use graphix_compiler::{
    CFlag,
    rt::{GXConfig, GXEvent, GXRt},
};
use poolshark::global::GPooled;
use std::{fmt::Write, time::Instant};
use tokio::sync::mpsc;

async fn per_callable(functions: usize) -> Result<(f64, f64)> {
    let ctx = GXRt::new_state()?;
    let (tx, mut rx) = mpsc::channel::<GPooled<Vec<GXEvent>>>(100);
    let gx = GXConfig::builder(ctx, tx)
        .flags(BitFlags::from(CFlag::FusionDisabled))
        .build()?
        .start()
        .await?;
    let mut src = String::new();
    for i in 0..functions {
        writeln!(src, "let f{i} = |x: i64| -> i64 {{ let a = x + {i}; a * 2 }};")?;
    }
    writeln!(src, "|c: i64| c + 1")?;
    let m = gx.compile(ArcStr::from(src.as_str())).await?;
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
    tokio::spawn(async move { while rx.recv().await.is_some() {} });
    gx.wait_idle().await?;
    const N: usize = 100;
    let mut held = Vec::with_capacity(N);
    let st = Instant::now();
    for _ in 0..N {
        held.push(gx.compile_callable(cb.clone()).await?);
    }
    let callable = st.elapsed().as_secs_f64() * 1e6 / N as f64;
    // the same work as an input of its own, whose zonk starts at its own ids
    let st = Instant::now();
    for i in 0..N {
        gx.compile(ArcStr::from(format!("(|c: i64| c + 1)({i})").as_str())).await?;
    }
    let input = st.elapsed().as_secs_f64() * 1e6 / N as f64;
    Ok((callable, input))
}

#[tokio::test(flavor = "multi_thread", worker_threads = 2)]
async fn a_callable_costs_the_program() -> Result<()> {
    for n in [1, 500, 1000, 2000, 4000, 8000, 1] {
        let (callable, input) = per_callable(n).await?;
        println!("{n:>5} functions: {callable:>8.0} us a callable, {input:>8.0} us an input");
    }
    Ok(())
}
