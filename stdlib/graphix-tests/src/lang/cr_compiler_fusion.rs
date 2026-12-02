use anyhow::Result;
use arcstr::{ArcStr, literal};
use compact_str::format_compact;
use graphix_compiler::{ParMode, expr::Load, rt::RegistrationImage};
use graphix_package_core::{
    run,
    testing::{
        Collect, FuseExpect, Mode, TestCtx, config, fixture_runtime, is, next_update,
        updates_until,
    },
};
use netidx_value::Value;
use poolshark::local::LPooled;
use std::fmt::Write;
use tokio::sync::{mpsc, oneshot};

run!(
    tail_rebind_wildcard_formal_capture_name,
    r#"{
        let a = 100;
        let rec f: fn(a: i64, n: i64) -> i64 = |_, n| select n {
            0 => a,
            k => f(k * 1000, k - 1)
        };
        let r = |n: i64| -> i64 f(7, n);
        #[native] r(3)
    }"#,
    is(Value::I64(100));
    FuseExpect::Jit
);

run!(
    tail_rebind_wildcard_formal_capture_drop,
    r#"{
        let a = 100;
        let rec f: fn(a: string, n: i64) -> i64 = |_, n| select n {
            0 => a,
            k => f("[k]", k - 1)
        };
        let r = |n: i64| -> i64 f("x", n);
        #[native] r(3)
    }"#,
    is(Value::I64(100));
    FuseExpect::Jit
);

#[tokio::test]
async fn forked_bind_emission_ids_do_not_collide() -> Result<()> {
    for mode in Mode::ALL {
        // Same-signature collision: root caches `sq`, forked bind compiles `cube`,
        // later root compile calls `sq` and must not land in `cube`.
        let (ctx, mut rx) =
            fixture_runtime([], crate::TEST_REGISTER, mode, |_| {}).await?;
        let _d0 = ctx.rt.compile(literal!("let sq = |x: i64| x * x + 1")).await?;
        let _d1 = ctx.rt.compile(literal!("let cube = |x: i64| x * x * x")).await?;
        let r0 = ctx.rt.compile(literal!("once(sq(5) + 1)")).await?;
        let v0 = next_update(&ctx.rt, &mut rx, r0.exprs[0].id).await?;
        assert_eq!(v0, Value::I64(27), "{mode:?}");
        let _d2 = ctx
            .rt
            .compile(literal!(
                "let g = |p: i64| { let u = once(cube(p) + 2); let v = once(cube(p) + 3); u + v }"
            ))
            .await?;
        let _d3 = ctx.rt.compile(literal!("let h = |p: i64| p")).await?;
        let _d4 = ctx.rt.compile(literal!("let x = 1")).await?;
        let _d5 = ctx.rt.compile(literal!("let f = select x { 1 => g, _ => h }")).await?;
        let r1 = ctx.rt.compile(literal!("(f(2), 0)")).await?;
        let v1 = next_update(&ctx.rt, &mut rx, r1.exprs[0].id).await?;
        assert_eq!(format_compact!("{v1}"), "[i64:21, i64:0]", "{mode:?}");
        let r2 = ctx.rt.compile(literal!("once(sq(4) + 1)")).await?;
        let v2 = next_update(&ctx.rt, &mut rx, r2.exprs[0].id).await?;
        assert_eq!(v2, Value::I64(18), "{mode:?}");
        ctx.shutdown().await;

        // Mismatched-ABI collision: forked bind compiles an Array-taking callee at the
        // FuncId where root cached `sq(i64)`.
        let (ctx, mut rx) =
            fixture_runtime([], crate::TEST_REGISTER, mode, |_| {}).await?;
        let _d0 = ctx.rt.compile(literal!("let sq = |x: i64| x * x + 1")).await?;
        let _d1 = ctx
            .rt
            .compile(literal!("let alen = |a: Array<i64>| array::len(a) + 1"))
            .await?;
        let r0 = ctx.rt.compile(literal!("once(sq(5) + 1)")).await?;
        let v0 = next_update(&ctx.rt, &mut rx, r0.exprs[0].id).await?;
        assert_eq!(v0, Value::I64(27), "{mode:?}");
        let _d2 = ctx
            .rt
            .compile(literal!(
                "let g = |p: i64| { let u = once(alen([p, p]) + 2); let v = once(alen([p]) + 3); u + v }"
            ))
            .await?;
        let _d3 = ctx.rt.compile(literal!("let h = |p: i64| p")).await?;
        let _d4 = ctx.rt.compile(literal!("let x = 1")).await?;
        let _d5 = ctx.rt.compile(literal!("let f = select x { 1 => g, _ => h }")).await?;
        let r1 = ctx.rt.compile(literal!("(f(2), 0)")).await?;
        let v1 = next_update(&ctx.rt, &mut rx, r1.exprs[0].id).await?;
        assert_eq!(format_compact!("{v1}"), "[i64:10, i64:0]", "{mode:?}");
        let r2 = ctx.rt.compile(literal!("once(sq(4) + 1)")).await?;
        let v2 = next_update(&ctx.rt, &mut rx, r2.exprs[0].id).await?;
        assert_eq!(v2, Value::I64(18), "{mode:?}");
        ctx.shutdown().await;
    }
    Ok(())
}

#[tokio::test]
async fn warm_image_par_dynamic_module_in_collection() -> Result<()> {
    let program = r#"
        let n = 0;
        select n { k if k < 12 => n <- k + 1, _ => never() };
        let app = |x: i64| x + 8;
        let xs = select n % 4 { 0 => [1, 2, 3], 1 => [], 2 => [4, 5], _ => [4, 5, 6] };
        let r = array::map(xs, |i| {
            let st = mod foo dynamic {
                sig { use super::app; val f: fn(x: i64) -> i64 };
                source "let f = |y| app(y) + [i]"
            };
            foo::f(10)
        });
        (n, r)
    "#;
    // Cold run writes the fused program image.
    let (tx, mut rx) = mpsc::channel(16);
    let (reg_tx, _reg_rx) = oneshot::channel();
    let (prog_tx, prog_rx) = oneshot::channel();
    let cfg = config(tx, crate::TEST_REGISTER, vec![], |ctx| {
        ctx.control.set_par_mode(ParMode::Force);
    })?
    .program(Load::Text(program.into()))
    .registration(RegistrationImage::save(reg_tx))
    .program_image(prog_tx);
    let ctx = TestCtx::start(cfg).await?;
    let image = prog_rx.await??.image;
    let compiled = ctx.rt.program().await?.expect("program compiled");
    let cold = updates_until(
        &ctx.rt,
        &mut rx,
        compiled.exprs.last().unwrap().id,
        Collect::Settled,
    )
    .await?;
    ctx.shutdown().await;

    // Warm run restores the image and mixes forked collection binds with a later root compile
    // calling the same outer function `app`.
    let (tx, mut rx) = mpsc::channel(16);
    let cfg = config(tx, crate::TEST_REGISTER, vec![], |ctx| {
        ctx.control.set_par_mode(ParMode::Force);
    })?
    .registration(RegistrationImage::load(image));
    let ctx = TestCtx::start(cfg).await?;
    assert!(ctx.rt.env_stats().await?.restored, "warm run must restore image");
    let compiled = ctx.rt.program().await?.expect("program restored");
    let warm = updates_until(
        &ctx.rt,
        &mut rx,
        compiled.exprs.last().unwrap().id,
        Collect::Settled,
    )
    .await?;
    assert_eq!(warm, cold);
    assert_eq!(
        format_compact!("{}", warm.last().unwrap()),
        "[i64:12, [i64:19, i64:20, i64:21]]"
    );
    let root_call = ctx.rt.compile(literal!("once(app(10) + 1)")).await?;
    let root_val = next_update(&ctx.rt, &mut rx, root_call.exprs[0].id).await?;
    assert_eq!(root_val, Value::I64(19));
    ctx.shutdown().await;
    Ok(())
}

#[tokio::test]
async fn runtime_bind_exact_link_batch_regions() -> Result<()> {
    let mut src = LPooled::<String>::take();
    src.push_str("{\nlet sq = |x: i64| x * x + 1;\nlet g = |p: i64| {\n");
    for i in 0..255 {
        writeln!(src, "  let a{i} = once(sq(p) + {i});").unwrap();
    }
    src.push_str("  a0");
    for i in 1..255 {
        write!(src, " + a{i}").unwrap();
    }
    src.push_str(
        "\n};\nlet h = |p: i64| p;\nlet x = 1;\nlet f = select x { 1 => g, _ => h };\nf(2)\n}",
    );
    let src = ArcStr::from(src.as_str());
    for mode in Mode::ALL {
        let (ctx, mut rx) =
            fixture_runtime([], crate::TEST_REGISTER, mode, |_| {}).await?;
        let res = ctx.rt.compile(src.clone()).await?;
        let val = next_update(&ctx.rt, &mut rx, res.exprs[0].id).await?;
        assert_eq!(val, Value::I64(33660), "{mode:?}");
        if !mode.node_walk() {
            assert_eq!(ctx.rt.fusion_stats().await?.fused, 256, "{mode:?}");
        }
        ctx.shutdown().await;
    }
    Ok(())
}

run!(
    value_arith_div_rem_zero_bottoms_native,
    r#"{
        let zv = v64:0;
        let zz = z64:0;
        let zd = decimal:0.0;
        let f = |a: v64, b: z64, c: decimal| -> i64 {
            let _ = v64:7 / a;
            let _ = z64:7 % b;
            let _ = decimal:7.0 / c;
            42
        };
        #[native] f(zv, zz, zd)
    }"#,
    is(Value::I64(42));
    FuseExpect::Jit
);

#[tokio::test]
async fn fed_builtin_callback_raise_order_matches_node_walk() -> Result<()> {
    for mode in Mode::ALL {
        let (ctx, mut rx) =
            fixture_runtime([], crate::TEST_REGISTER, mode, |_| {}).await?;
        let res = ctx
            .rt
            .compile(literal!(
                r#"{
                    let x = 0;
                    select x { n if n < 4 => x <- x + 1, _ => never() };
                    let f = |a: i64, b: i64| a * 100 + b;
                    let chk = |tag: i64, v: i64| -> Result<i64, `Bad(i64)>
                        select v { 2 => error(`Bad(tag)), v => v };
                    let seen: Array<i64> = [];
                    let _ = {
                        catch(e) {
                            let tag = select e.0.error { `Bad(t) => t };
                            seen <- array::push(tag ~ seen, tag)
                        };
                        f(chk(1, x)?, filter(x, |v: i64| chk(2, v)? >= 0))
                    };
                    (x, seen)
                }"#
            ))
            .await?;
        let vals =
            updates_until(&ctx.rt, &mut rx, res.exprs[0].id, Collect::Settled).await?;
        assert_eq!(
            format_compact!("{}", vals.last().unwrap()),
            "[i64:4, [i64:1, i64:2]]",
            "{mode:?}"
        );
        ctx.shutdown().await;
    }
    Ok(())
}

run!(
    variant_payload_slice_tail_loop_native,
    r#"{
        let rec f = |v: [`A(Array<i64>), `B], acc: i64| -> i64 select v {
            `A([h, rest..]) => f(`A(rest), acc + h),
            `A([]) => acc,
            `B => acc
        };
        let g = |v: [`A([Array<i64>, null]), `B]| -> i64 select v {
            `A([]) => 10,
            `A([h, ..]) => h,
            `A(null) => 20,
            `B => 30
        };
        let h = |v: [`A(Array<i64>), `A(Array<string>)]| -> i64 select v {
            `A(Array<i64>) as `A([x, ..]) => x,
            `A(Array<string>) as `A([s, ..]) => str::len(s),
            _ => 0
        };
        let k = |v: [`A(Array<i64>), (string, Array<string>)]| -> i64 select v {
            `A([x, ..]) => x,
            _ => 99
        };
        #[native] (
            f(`A(array::init(2000, |i| i)), 0),
            g(`A(null)),
            g(`A([])),
            g(`B),
            h(`A([7, 8])),
            h(`A(["hello"])),
            k(("A", ["not-i64"]))
        )
    }"#,
    is(Value::Array(netidx_value::ValArray::from_iter_exact(
        [1999000, 20, 10, 30, 7, 5, 99].into_iter().map(Value::I64)
    )));
    FuseExpect::Jit
);

run!(
    capture_chain_fuses_with_shared_grow_slot,
    {
        let n = 200usize;
        let mut src = LPooled::<String>::take();
        src.push_str("{\nlet v0 = 0;\nlet f0 = |x: i64| -> i64 x + v0;\nlet g0 = |t: {a: i64, b: string}| -> i64 t.a + f0(1);\n");
        for i in 1..n {
            writeln!(src, "let v{i} = {i};").unwrap();
            writeln!(src, "let f{i} = |x: i64| -> i64 x + v{i} + f{}(x);", i - 1).unwrap();
            writeln!(src, "let g{i} = |t: {{a: i64, b: string}}| -> i64 t.a + f{i}(1);").unwrap();
        }
        src.push_str("#[native] (");
        for i in 0..n {
            if i > 0 {
                src.push_str(" + ");
            }
            write!(src, "g{i}({{a: {i}, b: \"x\"}})").unwrap();
        }
        src.push_str(")\n}");
        ArcStr::from(src.as_str())
    },
    // sum_{i=0}^{199} (i + (i+1) + i*(i+1)/2) = 199*200/2 + 200*201/2 + 199*200*201/6 = 19900 + 20100 + 1333300 = 1373300
    is(Value::I64(1373300));
    FuseExpect::Jit
);

run!(
    parent_refusal_keeps_emitted_callees,
    r#"{
        let c1 = |x: i64| x + 10;
        let c2 = |x: i64| c1(x) * 2;
        let c3 = |x: i64| c2(x) + 1;
        let a: Any = 5;
        let bad = (c3(3), select a { i64 as n => n, _ => 0 });
        (bad.0, bad.1, #[native] c3(4))
    }"#,
    is(Value::Array(netidx_value::ValArray::from_iter_exact(
        [27, 5, 29].into_iter().map(Value::I64)
    )));
    FuseExpect::Jit
);

#[tokio::test]
async fn hof_deleted_callees_do_not_grow_retained() -> Result<()> {
    let (tx, mut rx) = mpsc::channel(32);
    let ctx = TestCtx::start(config(tx, crate::TEST_REGISTER, vec![], |_| {})?).await?;
    let _ap =
        ctx.rt.compile(literal!("let ap = |f: fn(x: i64) -> i64, x: i64| f(x)")).await?;
    let warmup = ctx.rt.compile(literal!("ap(|x| x + 1, 1)")).await?;
    let _ = next_update(&ctx.rt, &mut rx, warmup.exprs[0].id).await?;
    drop(warmup);
    let base = ctx.rt.fusion_stats().await?.retained;
    for i in 2..62 {
        let src = ArcStr::from(format_compact!("ap(|x| x + {i}, 1)").as_str());
        let res = ctx.rt.compile(src).await?;
        let val = next_update(&ctx.rt, &mut rx, res.exprs[0].id).await?;
        assert_eq!(val, Value::I64(1 + i));
        drop(res);
    }
    let after = ctx.rt.fusion_stats().await?.retained;
    assert!(
        after <= base + 16,
        "retained grew across dropped HOF callees: base={base} after={after}"
    );
    ctx.shutdown().await;
    Ok(())
}

#[tokio::test]
async fn dropped_failing_inputs_release_fusion_failures() -> Result<()> {
    let (tx, mut rx) = mpsc::channel(32);
    let ctx = TestCtx::start(config(tx, crate::TEST_REGISTER, vec![], |_| {})?).await?;
    let base = ctx.rt.fusion_stats().await?.failed.len();
    for i in 0..40 {
        let src = ArcStr::from(
            format_compact!(
                "{{ let f = |k: i64| {{ let s = 0; s <- k; s + 1 }}; f({i}) }}"
            )
            .as_str(),
        );
        let res = ctx.rt.compile(src).await?;
        let _ = next_update(&ctx.rt, &mut rx, res.exprs[0].id).await?;
        assert!(ctx.rt.fusion_stats().await?.failed.len() > base);
        drop(res);
    }
    let after = ctx.rt.fusion_stats().await?.failed.len();
    assert_eq!(after, base, "dropped failing inputs retained fusion failures");
    ctx.shutdown().await;
    Ok(())
}

#[tokio::test]
async fn dynamic_module_reload_does_not_grow_bound_kernels() -> Result<()> {
    let (tx, mut rx) = mpsc::channel(32);
    let ctx = TestCtx::start(config(tx, crate::TEST_REGISTER, vec![], |_| {})?).await?;
    let res = ctx
        .rt
        .compile(literal!(
            r#"{
                let n = 0;
                let st = mod foo dynamic {
                    sig { use opt; val f: fn(x: i64) -> i64 };
                    source "let f = |x: i64| { let y: \[i64, null\] = x; opt::or_default(opt::map(y, |v| v + 7), 0) + [n] }"
                };
                let v = st ~ foo::f(1);
                n <- select v { x if x < 40 => n + 1, _ => never() };
                v
            }"#
        ))
        .await?;
    let vals = updates_until(&ctx.rt, &mut rx, res.exprs[0].id, Collect::Settled).await?;
    assert_eq!(vals.last(), Some(&Value::I64(40)));
    let after_first = ctx.rt.fusion_stats().await?.retained;
    drop(res);
    let res2 = ctx
        .rt
        .compile(literal!(
            r#"{
                let n = 0;
                let st = mod foo2 dynamic {
                    sig { use opt; val f: fn(x: i64) -> i64 };
                    source "let f = |x: i64| { let y: \[i64, null\] = x; opt::or_default(opt::map(y, |v| v + 7), 0) + [n] }"
                };
                let v = st ~ foo2::f(1);
                n <- select v { x if x < 40 => n + 1, _ => never() };
                v
            }"#
        ))
        .await?;
    let vals2 =
        updates_until(&ctx.rt, &mut rx, res2.exprs[0].id, Collect::Settled).await?;
    assert_eq!(vals2.last(), Some(&Value::I64(40)));
    drop(res2);
    let after_second = ctx.rt.fusion_stats().await?.retained;
    assert!(
        after_second <= after_first + 32,
        "retained grew across dynamic module reloads: first={after_first} second={after_second}"
    );
    ctx.shutdown().await;
    Ok(())
}
