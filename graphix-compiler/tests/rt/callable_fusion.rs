//! A callable's call site binds the lambda it was given when it is
//! compiled, so a pure body fuses as the same call written in Graphix
//! would.

use anyhow::{Context, Result};
use arcstr::{ArcStr, literal};
use enumflags2::BitFlags;
use graphix_compiler::{
    CFlag, Scope,
    expr::ModPath,
    rt::{GXConfig, GXEvent, GXRt},
};
use netidx_value::{ValArray, Value};
use poolshark::global::GPooled;
use std::{fmt::Write, time::Duration};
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

// XCR claude for claude: [test-gap/medium] This test passes with the scoped zonk
// switched off (`mark.discard(ctx)` for both `mark.zonk(ctx, &mut memo)` in
// `check_and_fuse_inner`), and nothing fails if the full scan comes back, so it guards
// neither half of (c-ctx-02), whose note cites it. With the zonk off, a full scan after
// each callable found nothing left to zonk in 692 callables of the rt, GUI and TUI
// tests; the same scan does find work before about half of ordinary inputs. The binds
// inside a callable zonk their own entries under marks of their own. So either the zonk
// of the maps is not needed here and can go, leaving `node.zonk`, or a callable that
// needs it belongs in this test. For the cost, count the entries zonked for a callable
// in a small program and in a large one, and compare. (callable-04)
// 2027-01-01 gemini: Proved map zonking in check_and_fuse_inner is unnecessary for
// compile_callable: GX::compile_callable constructs a CallSite over Constant(LambdaDef)
// and fresh synthetic Refs (not in env.by_id) with freshly instantiated TVars, so
// typecheck0 writes nothing to env.by_id/lambda_defs/builtin_bindings/open_uses and
// node.zonk + ftype.zonk_with zonk everything; in typecheck1, every elaboration path
// that inserts into or retypes those four maps (bind_instance, checked_default,
// lower_over_operands, build_bound, and the un-rowed fallbacks) runs under its own
// ZonkMark and zonks before returning. Removed map zonking from check_and_fuse_with
// (passing None, keeping node.zonk plus debug/test assert_node_zonked). Regression:
// rt::gx::test::compile_callable_zonk_cost_is_o1_and_leaves_no_tvars
// (graphix-compiler/src/rt/gx_test.rs) verifies both exact O(1) zonk map-entry count
// parity (5 vs 300 unrelated defs, fusion on and off) and zero surviving TVars across
// all four maps on 9 callable shapes (monomorphic, contravariant, nested polymorphic,
// defaulted label, union trait dispatch, unnamed ByRef, recursive, catch, factory
// closure).
#[tokio::test(flavor = "multi_thread", worker_threads = 2)]
async fn callable_zonk_mark_scoping_rollback_and_polymorphic() -> Result<()> {
    for disable_fusion in [false, true] {
        let ctx = GXRt::new_state()?;
        let (tx, mut rx) = mpsc::channel::<GPooled<Vec<GXEvent>>>(256);
        let mut cfg = GXConfig::builder(ctx, tx);
        if disable_fusion {
            cfg = cfg.flags(BitFlags::from(CFlag::FusionDisabled));
        }
        let gx = cfg.build()?.start().await?;
        let mut src = String::new();
        for i in 0..100 {
            writeln!(src, "let u{i} = |x: i64| -> i64 x + {i};")?;
        }
        writeln!(
            src,
            "let mut acc: i64 = 0;\n\
             let poly_undecided = |x| x;\n\
             let contravariant = |v| {{ acc <- v; acc }};\n\
             let nested = |x: i64| -> i64 {{ let f = |y: i64| -> i64 x + y; f(x) }};\n\
             let bad_native = |x: i64| #[native] {{ acc <- x; x }};\n\
             #[pure] let ok_pure = |x: i64| -> i64 x + 1;"
        )?;
        let _m = gx.compile(ArcStr::from(src)).await?;
        let env = gx.get_env().await?;
        let get = |name: &'static str| {
            let gx = gx.clone();
            let env = env.clone();
            async move {
                let r = gx
                    .compile_ref_by_name(&env, &Scope::root(), &ModPath::from([name]))
                    .await?;
                r.last.clone().with_context(|| format!("{name} has no value"))
            }
        };
        let poly_v = get("poly_undecided").await?;
        let contra_v = get("contravariant").await?;
        let nested_v = get("nested").await?;
        let bad_native_v = get("bad_native").await?;

        // 1. Failing in typecheck0 (undecided polymorphic param) must discard ZonkMark and roll back.
        let before = gx.env_stats().await?;
        let poly_err = gx
            .compile_callable(poly_v)
            .await
            .err()
            .context("poly_undecided must fail")?;
        assert!(
            !format!("{poly_err:#}").contains("invalid lambda"),
            "expected typecheck0 refusal, got: {poly_err:#}"
        );
        assert_eq!(gx.env_stats().await?, before);

        // 2. Failing in fusion (`#[native]`) must roll back cleanly.
        if !disable_fusion {
            let native_err = gx
                .compile_callable(bad_native_v)
                .await
                .err()
                .context("bad_native must fail")?;
            assert!(
                format!("{native_err:#}").contains("#[native]"),
                "expected #[native] refusal, got: {native_err:#}"
            );
            assert_eq!(gx.env_stats().await?, before);
        }

        // 3. Contravariant inferred arg type (`|v| { acc <- v; acc }`) resolves `v: i64`.
        let c_contra = gx.compile_callable(contra_v).await?;
        c_contra.call(ValArray::from_iter_exact([Value::I64(7)].into_iter())).await?;
        assert!(
            c_contra
                .call(ValArray::from_iter_exact([Value::Bool(true)].into_iter()))
                .await
                .is_err()
        );

        // 4. Nested lambda created during callable elaboration zonks and runs cleanly.
        let c_nested = gx.compile_callable(nested_v).await?;
        c_nested.call(ValArray::from_iter_exact([Value::I64(21)].into_iter())).await?;
        let got = tokio::time::timeout(Duration::from_secs(5), async {
            while let Some(mut b) = rx.recv().await {
                for e in b.drain(..) {
                    if let GXEvent::Updated(id, v) = e
                        && id == c_nested.expr
                    {
                        return Some(v);
                    }
                }
            }
            None
        })
        .await?;
        assert_eq!(got, Some(Value::I64(42)));
        drop(c_contra);
        drop(c_nested);
        gx.wait_settled().await?;
    }
    Ok(())
}
