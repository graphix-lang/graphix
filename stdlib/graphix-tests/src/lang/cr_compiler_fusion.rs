use anyhow::Result;
use arcstr::{ArcStr, literal};
use compact_str::format_compact;
use graphix_compiler::{
    Attribute, CompileCtx, Node, ParMode,
    expr::{Attr, Load},
    rt::RegistrationImage,
};
use graphix_package_core::{
    run,
    testing::{
        Collect, FuseExpect, Mode, TestCtx, config, fixture_runtime, is, next_update,
        prints, refused, updates_until,
    },
};
use netidx_value::Value;
use poolshark::local::LPooled;
use std::{
    fmt::Write,
    sync::atomic::{AtomicUsize, Ordering},
};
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
        let mut n = 0;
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
                    let mut x = 0;
                    select x { n if n < 4 => x <- x + 1, _ => never() };
                    let f = |a: i64, b: i64| a * 100 + b;
                    let chk = |tag: i64, v: i64| -> Result<i64, `Bad(i64)>
                        select v { 2 => error(`Bad(tag)), v => v };
                    let mut seen: Array<i64> = [];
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
                "{{ let f = |k: i64| {{ let mut s = 0; s <- k; s + 1 }}; f({i}) }}"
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
                let mut n = 0;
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
                let mut n = 0;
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

run!(
    union_accessors_and_struct_with_native,
    r#"{
        type T = [(i64, `V(i64)), (i64, `W)];
        type T2 = [(i64, i64), (i64, i64, i64)];
        type S = [{a: i64, b: `V(i64)}, {a: i64, b: `W}];
        type S2 = [{a: i64, z: i64}, {z: i64}];
        type E = [Error<`A(i64)>, Error<`B(string)>];
        type Dom = {name: string};
        let ft = |t: T| -> i64 #[native] t.0;
        let ft2 = |t: T2| -> i64 #[native] (t.1 + 1);
        let fs = |s: S| -> i64 #[native] s.a;
        let fw = |s: S| -> S #[native] {s with a: 7};
        let fw2 = |s: S2| -> S2 #[native] {s with z: 10};
        let fe = |e: E| -> [`A(i64), `B(string)] #[native] e.0;
        let xs = [{act: `A, n: 1}, {act: `B, n: 2}];
        let o: [i64, null] = null;
        let a: {d: Dom} = {d: {name: "x"}};
        let b = {d: {name: "y"}};
        let r = select o { null as _ => b, _ => a };
        let w1 = fw({a: 1, b: `V(2)});
        let w2 = fw2({z: 3});
        let w3 = fw2({a: 4, z: 3});
        let e1 = fe(error(`A(5)));
        let e2 = fe(error(`B("hi")));
        #[native] (
            ft((11, `V(1))),
            ft((12, `W)),
            ft2((1, 20)),
            ft2((1, 30, 40)),
            fs({a: 4, b: `W}),
            w1.a,
            select w2 { {a, z} => a + z, {z} => z },
            select w3 { {a, z} => a + z, {z} => z },
            select e1 { `A(n) => n, `B(_) => 0 },
            select e2 { `A(_) => 0, `B(s) => str::len(s) },
            array::fold(array::map(xs, |x| x.n), 0, |acc, v| acc + v),
            str::len(r.d.name)
        )
    }"#,
    is(Value::Array(netidx_value::ValArray::from_iter_exact(
        [11, 12, 21, 31, 4, 7, 10, 14, 5, 2, 3, 1].into_iter().map(Value::I64)
    )));
    FuseExpect::Jit
);

run!(
    guarded_list_head_scalar_over_string_variant_native,
    r#"{
        type V = [`A(List<i64>), `B(List<string>)];
        let f = |v: V| -> i64 #[native] select v {
            `A([<h, ..>]) if h / 2 > 0 => h,
            `B([<s, ..>]) => str::len(s),
            _ => 0
        };
        #[native] (
            f(`A([<6, 2>])),
            f(`A([<1, 2>])),
            f(`B([<"hello", "world">]))
        )
    }"#,
    is(Value::Array(netidx_value::ValArray::from_iter_exact(
        [6, 0, 5].into_iter().map(Value::I64)
    )));
    FuseExpect::Jit
);

run!(
    list_pattern_over_option_and_union_native,
    r#"{
        let f = |v: [List<i64>, null]| -> i64 #[native] select v {
            [<h, t..>] => h + list::len(t),
            [<>] => 10,
            null => 20
        };
        let g = |v: [List<i64>, Error<string>]| -> i64 #[native] select v {
            [<h, t..>] => h + list::len(t),
            [<>] => 10,
            error as _ => 99
        };
        let h = |v: [List<i64>, Array<i64>]| -> i64 #[native] select v {
            [<x, t..>] => x + list::len(t),
            [<>] => 0,
            [a, ..] => a,
            [] => 0
        };
        #[native] (
            f([<5, 6, 7>]),
            f([<>]),
            f(null),
            g([<1, 2>]),
            g(error("bad")),
            h([<1, 2, 3>]),
            h([42, 43])
        )
    }"#,
    is(Value::Array(netidx_value::ValArray::from_iter_exact(
        [7, 10, 20, 2, 99, 3, 42].into_iter().map(Value::I64)
    )));
    FuseExpect::Jit
);

#[tokio::test]
async fn standing_bottom_input_does_not_rerun_kernel() -> Result<()> {
    async fn run_with_k(k_init: &str) -> Result<u64> {
        let (tx, mut rx) = mpsc::channel(64);
        let ctx =
            TestCtx::start(config(tx, crate::TEST_REGISTER, vec![], |_| {})?).await?;
        ctx.rt.control().reset_invocations();
        let src = ArcStr::from(
            format_compact!(
                r#"{{
                    let f = |arr: Array<i64>, k: i64| -> i64 {{
                        let s = array::fold(arr, 0, |acc, x| acc + x);
                        select s > 0 {{ true => s, false => k }}
                    }};
                    let mut n = 0;
                    select n {{ x if x < 20 => n <- x + 1, _ => never() }};
                    let k: i64 = {k_init};
                    let arr = array::init(64, |i| i);
                    (#[native] f(arr, k), n)
                }}"#
            )
            .as_str(),
        );
        let res = ctx.rt.compile(src).await?;
        let vals =
            updates_until(&ctx.rt, &mut rx, res.exprs[0].id, Collect::Settled).await?;
        assert_eq!(format_compact!("{}", vals.last().unwrap()), "[i64:2016, i64:20]");
        let (_, jit_entries) = ctx.rt.control().invocations();
        ctx.shutdown().await;
        Ok(jit_entries)
    }
    let with_bottom = run_with_k("never()").await?;
    let with_value = run_with_k("3").await?;
    assert_eq!(
        with_bottom, with_value,
        "standing bottom input caused extra kernel runs: bottom={with_bottom} value={with_value}"
    );
    Ok(())
}

#[tokio::test]
async fn kernel_carrying_abstract_without_hook_forks() -> Result<()> {
    let (tx, mut rx) = mpsc::channel(32);
    let ctx = TestCtx::start(config(tx, crate::TEST_REGISTER, vec![], |_| {})?).await?;
    ctx.rt.control().set_par_mode(ParMode::Force);
    let before = ctx.rt.control().forks();
    let res = ctx
        .rt
        .compile(literal!(
            r#"{
                type Tok = Abstract<i64>;
                let heavy = |x: i64| array::fold(array::init(20, |i| i), x, |acc, i| (acc * 31 + i) % 1000003);
                let rows = array::init(200, |i| (Tok(i), i));
                let f = |rows: Array<(Tok, i64)>| array::map(rows, |r| heavy(r.1));
                #[native] array::fold(f(rows), 0, |a, b| (a + b) % 1000007)
            }"#
        ))
        .await?;
    let val = next_update(&ctx.rt, &mut rx, res.exprs[0].id).await?;
    assert_eq!(val, Value::I64(241861));
    let forks = ctx.rt.control().forks() - before;
    assert!(
        forks > 0,
        "kernel merely carrying an abstract value did not fork under ParMode::Force"
    );
    ctx.shutdown().await;
    Ok(())
}

#[tokio::test]
async fn native_region_collision_names_colliding_site() -> Result<()> {
    let (tx, _rx) = mpsc::channel(16);
    let ctx = TestCtx::start(config(tx, crate::TEST_REGISTER, vec![], |_| {})?).await?;
    let res = ctx
        .rt
        .compile(literal!(
            r#"{
                let h = |x| x + x;
                let g = |x| h(x) * x;
                let xs: Array<i64> = [1, 2, 0];
                let ys: Array<f64> = [1.5, 2.5, 0.0];
                #[native] (array::map(xs, g), array::map(ys, g))
            }"#
        ))
        .await;
    let err =
        format_compact!("{:#}", res.expect_err("region collision must refuse #[native]"));
    assert!(
        err.contains("two instances in one region call"),
        "expected collision reason in #[native] refusal, got: {err}"
    );
    ctx.shutdown().await;
    Ok(())
}

run!(
    varint_index_and_slice_fuse_native,
    r#"{
        let a = [10, 20, 30];
        let b = bytes:aGVsbG8=;
        let fz = |i: z64| #[native] (a[i]$, a[i..]$);
        let fv = |i: v64| #[native] (is_err(a[i]), is_err(a[..i]));
        let fz32 = |i: z32| #[native] b[i]$;
        let fv32 = |i: v32| #[native] a[i..v32:2]$;
        (fz(z64:-2), fv(v64:18446744073709551615), fz32(z32:1), fv32(v32:0))
    }"#,
    prints("[[i64:20, [i64:20, i64:30]], [true, true], u8:101, [i64:10, i64:20]]");
    FuseExpect::Jit
);

run!(
    written_type_test_over_lone_variant_native,
    r#"{
        let f = |x: `A([i64, null])| #[native] select x {
            `A(null) => 0,
            `A(i64) as `A(n) => n
        };
        (f(`A(null)), f(`A(42)))
    }"#,
    prints("[i64:0, i64:42]");
    FuseExpect::Jit
);

run!(
    never_in_block_and_parens_value_select_native,
    r#"{
        let v = |x: i64| #[native] select x {
            0 => 1,
            1 => (never()),
            n if n > 5 => { let y = n * 2; never(y) },
            n => n
        };
        let rec t = |x: i64, acc: i64| -> i64 #[native] select x {
            0 => acc,
            n if n > 50 => { let y = n * 2; never(y) },
            n => t(n - 1, acc + n)
        };
        ((v(0), v(3)), (t(1, 0), t(2, 0)))
    }"#,
    prints("[[i64:1, i64:3], [i64:1, i64:3]]");
    FuseExpect::Jit
);

run!(
    never_bound_to_typed_locals_and_destructures_native,
    r#"{
        let f = |x: i64| #[native] {
            let s: string = never();
            let d: f64 = never();
            let a: Array<i64> = never();
            let (p, q): (i64, string) = never();
            select x {
                0 => "live",
                1 => s,
                2 => "[d][a][p][q]",
                _ => "other"
            }
        };
        (f(0), f(9))
    }"#,
    prints(r#"["live", "other"]"#);
    FuseExpect::Jit
);

run!(
    opaque_list_and_abstract_holding_fn_fuse,
    r#"{
        type Cb<'f> = Abstract<'f>;
        let c: Cb<fn(x: i64) -> i64> = Cb(|x| x + 1);
        let fs = [<|x: i64| x + 1, |x: i64| x * 2>];
        let g = |xs: Array<i64>, fs: List<fn(x: i64) -> i64>| #[native] array::map(xs, |x| (x * 2, fs));
        let h = |xs: Array<i64>, c: Cb<fn(x: i64) -> i64>| #[native] array::map(xs, |x| (x * 2, c));
        (array::len(g([1, 2, 3], fs)), array::len(h([1, 2, 3], c)))
    }"#,
    prints("[i64:3, i64:3]");
    FuseExpect::Jit
);

#[tokio::test]
async fn bound_callback_collection_reuses_prototype_kernels() -> Result<()> {
    for par in [false, true] {
        let (tx, mut rx) = mpsc::channel(16);
        let ctx =
            TestCtx::start(config(tx, crate::TEST_REGISTER, vec![], |_| {})?).await?;
        if par {
            ctx.rt.control().set_par_mode(ParMode::Force);
        }
        let res = ctx
            .rt
            .compile(literal!(
                r#"
                let sq = |v: i64| v * v + 1;
                let mut k: fn(xs: Array<i64>) -> Array<i64> = |xs: Array<i64>| [0];
                let mut xs = [1, 2, 3, 4];
                let mut trigger = never<i64>();
                k <- trigger ~ (|xs: Array<i64>| array::map(xs, |v| (sq(v) + 1) + count(v)));
                k(xs)
                "#
            ))
            .await?;
        let out_id = res.exprs.last().expect("output expr").id;
        let _ = next_update(&ctx.rt, &mut rx, out_id).await?;
        let before = ctx.rt.fusion_stats().await?;
        let _trig = ctx.rt.compile(literal!("trigger <- 1")).await?;
        let _fire = ctx.rt.compile(literal!("xs <- [1, 2, 3, 4]")).await?;
        let updated = next_update(&ctx.rt, &mut rx, out_id).await?;
        let Value::Array(arr) = updated else {
            anyhow::bail!("expected array, got {updated:?}")
        };
        assert_eq!(
            &arr[..],
            &[Value::I64(4), Value::I64(7), Value::I64(12), Value::I64(19)]
        );
        let after = ctx.rt.fusion_stats().await?;
        assert_eq!(
            after.fused - before.fused,
            1,
            "par={par}: expected 1 fused prototype region, got {} (reused delta {})",
            after.fused - before.fused,
            after.reused - before.reused
        );
        assert_eq!(
            after.reused - before.reused,
            4,
            "par={par}: expected all 4 collection slots to reuse the prototype kernel"
        );
        ctx.shutdown().await;
    }
    Ok(())
}

#[tokio::test]
async fn serial_and_task_fusion_stats_match() -> Result<()> {
    let corpus: &[ArcStr] = &[
        literal!(
            r#"{
                let sq = |x: i64| x * x;
                let cube = |x: i64| sq(x) * x;
                let rec sum = |n: i64, acc: i64| -> i64 select n {
                    0 => acc,
                    k => sum(k - 1, acc + sq(k))
                };
                let xs = [1, 2, 3, 4];
                (
                    array::map(xs, |v| cube(v) + 1),
                    array::fold(xs, 0, |a, v| a + sq(v)),
                    sum(5, 0),
                    (cube(3), sq(4))
                )
            }"#
        ),
        literal!(
            r#"{
                let f = |x: i64| x + 1;
                let g = |x: i64| { let c = count(x); f(x) + c };
                let h = |x: i64| { let mut y = x; y <- x + 1; f(y) };
                (g(1), g(2), h(3), f(4) + f(5))
            }"#
        ),
    ];
    let run_corpus = |serial: bool| async move {
        let mut out = Vec::new();
        for src in corpus {
            let (tx, mut rx) = mpsc::channel(16);
            let ctx =
                TestCtx::start(config(tx, crate::TEST_REGISTER, vec![], move |ctx| {
                    ctx.fusion.set_serial(serial)
                })?)
                .await?;
            let res = ctx.rt.compile(src.clone()).await?;
            let val = next_update(&ctx.rt, &mut rx, res.exprs[0].id).await?;
            let stats = ctx.rt.fusion_stats().await?;
            let mut failed: Vec<(i32, i32, ArcStr)> = stats
                .failed
                .iter()
                .map(|f| (f.pos().line, f.pos().column, f.reason.clone()))
                .collect();
            failed.sort();
            out.push((val, stats.attempted, stats.fused, stats.reused, failed));
            ctx.shutdown().await;
        }
        Ok::<_, anyhow::Error>(out)
    };
    let serial = run_corpus(true).await?;
    let parallel = run_corpus(false).await?;
    assert_eq!(serial, parallel);
    assert!(serial[0].2 > 0, "corpus[0] should fuse regions");
    assert!(!serial[1].4.is_empty(), "corpus[1] should record failures to compare");
    Ok(())
}

#[tokio::test]
async fn deep_static_call_chain_fuses_native() -> Result<()> {
    let depth = 200usize;
    let mut src: LPooled<String> = LPooled::take();
    src.push_str("{\n  let f0 = |x: i64| x + 1;\n");
    for i in 1..depth {
        let _ = writeln!(src, "  let f{i} = |x: i64| f{}(x) + 1;", i - 1);
    }
    let _ = writeln!(src, "  #[native] f{}(0)\n}}", depth - 1);
    let (tx, mut rx) = mpsc::channel(16);
    let ctx = TestCtx::start(config(tx, crate::TEST_REGISTER, vec![], |_| {})?).await?;
    let res = ctx.rt.compile(ArcStr::from(src.as_str())).await?;
    let val = next_update(&ctx.rt, &mut rx, res.exprs[0].id).await?;
    assert_eq!(val, Value::I64(depth as i64));
    ctx.shutdown().await;
    Ok(())
}

#[tokio::test]
async fn native_refusal_formats_clean_deduped_reasons() -> Result<()> {
    let (tx, _rx) = mpsc::channel(16);
    let ctx = TestCtx::start(config(tx, crate::TEST_REGISTER, vec![], |_| {})?).await?;
    let err_write = format_compact!(
        "{:#}",
        ctx.rt
            .compile(literal!(
                r#"{
                    let g = |x: i64| { let mut y = 0; y <- x; y };
                    let f = |x: i64| #[native] (g(x) + 1);
                    f(1)
                }"#
            ))
            .await
            .expect_err("write in callee must refuse #[native]")
    );
    assert!(
        !err_write.contains("emit_clif:"),
        "expected emit_clif prefix stripped, got: {err_write}"
    );
    assert!(
        !err_write.contains("not discovered"),
        "expected wrapper bullet deduplicated, got: {err_write}"
    );
    let bullets: Vec<&str> =
        err_write.lines().filter(|l| l.trim_start().starts_with("- ")).collect();
    assert_eq!(bullets.len(), 1, "expected 1 deduped bullet, got: {bullets:?}");

    let err_any = format_compact!(
        "{:#}",
        ctx.rt
            .compile(literal!(
                r#"{
                    let f = |x: Any| #[native] select x { i64 as n => n, _ => 0 };
                    f(1)
                }"#
            ))
            .await
            .expect_err("select over Any must refuse #[native]")
    );
    assert!(
        err_any.contains("a select over Any cannot be fused"),
        "expected author-facing Any wording, got: {err_any}"
    );
    assert!(
        !err_any.contains("emit_clif:") && !err_any.contains("freeze concrete"),
        "expected no internal wording, got: {err_any}"
    );
    ctx.shutdown().await;
    Ok(())
}

#[tokio::test]
async fn mut_ref_chain_compiles_cleanly() -> Result<()> {
    let depth = 400usize;
    let mut src: LPooled<String> = LPooled::take();
    src.push_str("{\n  let mut x0 = 0;\n");
    for i in 1..=depth {
        let _ = writeln!(src, "  let mut x{i} = &mut x{};", i - 1);
    }
    let _ = writeln!(src, "  let _ = x{depth};\n  x0\n}}");
    let (tx, mut rx) = mpsc::channel(16);
    let ctx = TestCtx::start(config(tx, crate::TEST_REGISTER, vec![], |_| {})?).await?;
    let res = ctx.rt.compile(ArcStr::from(src.as_str())).await?;
    let val = next_update(&ctx.rt, &mut rx, res.exprs[0].id).await?;
    assert_eq!(val, Value::I64(0));
    ctx.shutdown().await;
    Ok(())
}

run!(
    trait_with_args_above_decl_names_trait,
    r#"{
        let x: Array<Sh<i64>> = [1];
        trait Sh { val show: fn(self) -> string };
        impl Sh for i64 { let show = |i| "i" };
        x
    }"#,
    refused("trait Sh used as a type above its declaration");
    FuseExpect::None
);

run!(
    bare_trait_above_decl_names_trait,
    r#"{
        let x: Sh = 1;
        trait Sh { val show: fn(self) -> string };
        impl Sh for i64 { let show = |i| "i" };
        x
    }"#,
    refused("trait Sh used as a type above its declaration");
    FuseExpect::None
);

run!(
    fused_map_literal_uses_shared_build_map,
    r#"{
        let f = |a: i64, b: i64| #[native] {
            let m = { "k" => a, "k" => b, "other" => a + b };
            (m{"k"}$, m{"other"}$)
        };
        f(10, 25)
    }"#,
    prints("[i64:25, i64:35]");
    FuseExpect::Jit
);

run!(
    fused_parametric_abstract_construct_shares_params_key,
    r#"{
        type Wrap<'a> = Abstract<'a>;
        let f = |xs: Array<i64>| #[native] {
            let ws = array::map(xs, |x| Wrap(x));
            (ws[0]$ == Wrap(1), ws[0]$ == ws[1]$, ws[2]$ == Wrap(3))
        };
        f([1, 2, 3])
    }"#,
    prints("[true, false, true]");
    FuseExpect::Jit
);

#[tokio::test]
async fn warm_image_roundtrips_construct_site() -> Result<()> {
    let program = r#"
        type Wrap<'a> = Abstract<'a>;
        let make = |x: i64| #[native] Wrap(x + 1);
        (make(4) == Wrap(5), make(4) == Wrap(6))
    "#;
    let (tx, mut rx) = mpsc::channel(16);
    let (reg_tx, _reg_rx) = oneshot::channel();
    let (prog_tx, prog_rx) = oneshot::channel();
    let cold_cfg = config(tx, crate::TEST_REGISTER, vec![], |_| {})?
        .program(Load::Text(program.into()))
        .registration(RegistrationImage::save(reg_tx))
        .program_image(prog_tx);
    let ctx = TestCtx::start(cold_cfg).await?;
    let image = prog_rx.await??.image;
    let compiled = ctx.rt.program().await?.expect("program compiled");
    let cold = next_update(&ctx.rt, &mut rx, compiled.exprs.last().unwrap().id).await?;
    ctx.shutdown().await;

    let (tx, mut rx) = mpsc::channel(16);
    let warm_cfg = config(tx, crate::TEST_REGISTER, vec![], |_| {})?
        .registration(RegistrationImage::load(image));
    let ctx = TestCtx::start(warm_cfg).await?;
    assert!(ctx.rt.env_stats().await?.restored, "warm run must restore image");
    let compiled = ctx.rt.program().await?.expect("program restored");
    let warm = next_update(&ctx.rt, &mut rx, compiled.exprs.last().unwrap().id).await?;
    assert_eq!(warm, cold);
    assert_eq!(format_compact!("{warm}"), "[true, false]");
    ctx.shutdown().await;
    Ok(())
}

run!(
    reused_kernel_shadowed_captures_bind_id_flip,
    r#"{
        let mk = |x: i64, h: fn(fn(i64) -> i64) -> i64| {
            let g = |y: i64| x + y;
            h(g)
        };
        let mut h_dyn: fn(fn(i64) -> i64) -> i64 = never();
        let r1 = mk(1000, h_dyn);
        let hof = {
            let x = 500;
            |g: fn(i64) -> i64| #[native] (g(1) * 10 + x)
        };
        let r2 = mk(2000, h_dyn);
        h_dyn <- hof;
        (r1, r2)
    }"#,
    prints("[i64:10510, i64:20510]");
    FuseExpect::Jit
);

run!(
    reused_kernel_capture_aliasing_mismatch,
    r#"{
        let mk = |x: i64, k: fn(fn(i64) -> i64) -> i64| {
            let f = |y: i64| x + y;
            k(f)
        };
        let mut h_dyn: fn(fn(i64) -> i64, fn(i64) -> i64, fn(i64) -> i64) -> i64 = never();
        let hof = |f: fn(i64) -> i64, g: fn(i64) -> i64, k: fn(i64) -> i64|
            #[native] (f(1) * 100 + g(1) * 10 + k(1));
        let r1 = mk(10, |a| { let a1 = a; mk(100, |b| { let b1 = b; h_dyn(a1, a1, b1) }) });
        let r2 = mk(10, |a| { let a1 = a; mk(100, |b| { let b1 = b; h_dyn(a1, b1, b1) }) });
        let r3 = mk(20, |a| { let a1 = a; mk(200, |b| { let b1 = b; h_dyn(a1, a1, b1) }) });
        h_dyn <- hof;
        (r1, r2, r3)
    }"#,
    prints("[i64:1311, i64:2211, i64:2511]");
    FuseExpect::Jit
);

#[tokio::test]
async fn reused_kernel_shadowed_captures_reuses_and_wires_correctly() -> Result<()> {
    let (tx, mut rx) = mpsc::channel(16);
    let ctx = TestCtx::start(config(tx, crate::TEST_REGISTER, vec![], |_| {})?).await?;
    let _d0 = ctx
        .rt
        .compile(literal!(
            "let mk = |x: i64, h: fn(fn(i64) -> i64) -> i64| { let g = |y: i64| x + y; h(g) }"
        ))
        .await?;
    let _d1 = ctx
        .rt
        .compile(literal!("let mut h_dyn: fn(fn(i64) -> i64) -> i64 = never()"))
        .await?;
    let _r1 = ctx.rt.compile(literal!("let r1 = mk(1000, h_dyn)")).await?;
    let _hof = ctx
        .rt
        .compile(literal!(
            "let hof = { let x = 500; |g: fn(i64) -> i64| #[native] (g(1) * 10 + x) }"
        ))
        .await?;
    let _r2 = ctx.rt.compile(literal!("let r2 = mk(2000, h_dyn)")).await?;
    let res = ctx.rt.compile(literal!("(r1, r2)")).await?;
    let before = ctx.rt.fusion_stats().await?;
    let _bind = ctx.rt.compile(literal!("h_dyn <- hof")).await?;
    let val = next_update(&ctx.rt, &mut rx, res.exprs[0].id).await?;
    assert_eq!(format_compact!("{val}"), "[i64:10510, i64:20510]");
    let after = ctx.rt.fusion_stats().await?;
    assert_eq!(
        after.fused - before.fused,
        1,
        "expected exactly 1 fused kernel for hof prototype, before={before:?} after={after:?}"
    );
    assert_eq!(
        after.reused - before.reused,
        1,
        "expected flipped-BindId shadowed captures to reuse kernel cleanly, before={before:?} after={after:?}"
    );
    ctx.shutdown().await;
    Ok(())
}

run!(
    bound_kernels_distinguish_callee_enclosing_and_ftype,
    r#"{
        type Tag<'a> = Abstract<i64>;
        impl Display for Tag<i64> { let fmt = |a| "i" };
        impl Display for Tag<string> { let fmt = |a| "s" };
        let mk = |witness: 'a, h: fn(fn(i64) -> bool) -> bool| {
            let check = |t: Tag<'a>| "[t]" == "i";
            let g = |x: i64| {
                let t: Tag<'a> = Tag(x);
                check(t)
            };
            h(g)
        };
        let mut h_dyn: fn(fn(i64) -> bool) -> bool = never();
        let hof = |p: fn(i64) -> bool| #[native] p(42);
        let r1 = mk(0, h_dyn);
        let r2 = mk("hi", h_dyn);
        h_dyn <- hof;
        (r1, r2)
    }"#,
    prints("[true, false]");
    FuseExpect::Jit
);

run!(
    fused_map_ops_with_abstract_keys_install_hooks,
    r#"{
        type RevKey = Abstract<i64>;
        impl Eq for RevKey { let eq = |a, b| a.0 == b.0 };
        impl Ord for RevKey {
            let cmp = |a, b| select a.0 > b.0 {
                true => `Less,
                false => select a.0 == b.0 { true => `Equal, false => `Greater }
            }
        };
        let mut step = 0;
        step <- select step { 0 => 1, _ => never() };
        let xs = array::init(80, |i| (RevKey(i + step), i + step));
        let m = array::fold(xs, {}, |acc, kv| map::insert(acc, kv.0, kv.1));
        let found = #[native] select map::find(m, |v| v == 5) {
            null => -1,
            v => v
        };
        let found_map = #[native] select map::find_map(m, |v| select v == 6 {
            true => v * 10,
            false => null
        }) {
            null => -1,
            v => v
        };
        let remapped = #[native] {
            let m2 = map::map_kv(m, |k, v| (k.0, v + 1));
            m2{5}$
        };
        let flat = #[native] {
            let m3 = map::flat_map_kv(m, |k, v| select v == 5 {
                true => { k.0 => v * 100 },
                false => {}
            });
            m3{5}$
        };
        let folded = #[native] map::fold(m, 0, |acc, v| select v < 4 {
            true => acc * 10 + v,
            false => acc
        });
        select step {
            1 => (found, found_map, remapped, flat, folded),
            _ => never()
        }
    }"#,
    prints("[i64:5, i64:60, i64:6, i64:500, i64:321]");
    FuseExpect::Jit
);

#[tokio::test]
async fn share_reuse_with_attr_census_does_not_strand_bodyless_kernels() -> Result<()> {
    static TARGET_CHECKS: AtomicUsize = AtomicUsize::new(0);
    struct TargetCheckAttr;
    impl Attribute for TargetCheckAttr {
        const NAME: &str = "test_share_target";
        fn check(_ctx: &CompileCtx, _attr: &Attr, _node: &Node) -> Result<()> {
            Ok(())
        }
        fn check_target(_attr: &Attr, _node: &Node) -> Result<()> {
            TARGET_CHECKS.fetch_add(1, Ordering::Relaxed);
            Ok(())
        }
    }

    let program = r#"
        let mk = |k: i64, run: fn(fn(i64) -> i64) -> 'a| {
            let h = |y: i64| k + y;
            run(h)
        };
        let mut xs = [1];
        let ys = mk(10, |h| {
            let h1 = h;
            array::map(xs, |x| {
                let _ = count(x);
                #[native] (#[test_share_target] h1(x) + 1)
            })
        });
        ys
    "#;
    let (tx, mut rx) = mpsc::channel(16);
    let (reg_tx, _reg_rx) = oneshot::channel();
    let (prog_tx, prog_rx) = oneshot::channel();
    let cold_cfg = config(tx, crate::TEST_REGISTER, vec![], |ctx| {
        ctx.register_attribute::<TargetCheckAttr>().expect("register attr");
    })?
    .program(Load::Text(program.into()))
    .registration(RegistrationImage::save(reg_tx))
    .program_image(prog_tx);
    let ctx = TestCtx::start(cold_cfg).await?;
    let compiled = ctx.rt.program().await?.expect("program compiled");
    let image = prog_rx.await??.image;
    let cold = next_update(&ctx.rt, &mut rx, compiled.exprs.last().unwrap().id).await?;
    assert_eq!(format_compact!("{cold}"), "[i64:12]");
    ctx.shutdown().await;

    // Warm start: `Emission` has not been created yet, and `SlotShare` for
    // `array::map` is restored from the image. Growing `xs` exercises
    // `share::reuse` with a non-empty `attr_census`. It must check attribute
    // targets on absorbed nodes without stranding `h1`'s bodyless kernel key
    // in `Emission::caches.kernels` for the subsequent fresh compile of `h2`.
    TARGET_CHECKS.store(0, Ordering::Relaxed);
    let (tx, mut rx) = mpsc::channel(16);
    let warm_cfg = config(tx, crate::TEST_REGISTER, vec![], |ctx| {
        ctx.register_attribute::<TargetCheckAttr>().expect("register attr");
    })?
    .registration(RegistrationImage::load(image));
    let ctx = TestCtx::start(warm_cfg).await?;
    assert!(ctx.rt.env_stats().await?.restored, "warm run must restore image");
    let compiled = ctx.rt.program().await?.expect("program restored");
    let ys_id = compiled.exprs.last().unwrap().id;
    let warm0 = next_update(&ctx.rt, &mut rx, ys_id).await?;
    assert_eq!(format_compact!("{warm0}"), "[i64:12]");

    let before = ctx.rt.fusion_stats().await?;
    let _grow = ctx.rt.compile(literal!("xs <- [1, 2]")).await?;
    let warm1 = next_update(&ctx.rt, &mut rx, ys_id).await?;
    assert_eq!(format_compact!("{warm1}"), "[i64:12, i64:13]");
    let mid = ctx.rt.fusion_stats().await?;
    assert_eq!(
        mid.fused - before.fused,
        0,
        "expected slot reuse without new emit: {mid:?}"
    );
    assert_eq!(
        mid.reused - before.reused,
        1,
        "expected slot 1 to reuse restored SlotShare: {mid:?}"
    );
    assert!(
        TARGET_CHECKS.load(Ordering::Relaxed) >= 1,
        "expected share::reuse to run check_attribute_targets on absorbed node"
    );

    let r2 = ctx.rt.compile(literal!("mk(20, |h2| #[native] (h2(5) + 1))")).await?;
    let v2 = next_update(&ctx.rt, &mut rx, r2.exprs[0].id).await?;
    assert_eq!(v2, Value::I64(26));
    let after = ctx.rt.fusion_stats().await?;
    assert_eq!(
        after.fused - mid.fused,
        1,
        "expected fresh compile of h2 to fuse: {after:?}"
    );
    ctx.shutdown().await;
    Ok(())
}

#[tokio::test]
async fn warm_fused_kernel_forks_on_cycle_zero_and_materialize_bumps_rebuilds()
-> Result<()> {
    async fn run_par_image(
        program: &str,
        image: Option<bytes::Bytes>,
    ) -> Result<(Vec<Value>, u64, bool, Option<bytes::Bytes>)> {
        let (tx, mut rx) = mpsc::channel(32);
        let (reg_tx, _reg_rx) = oneshot::channel();
        let (prog_tx, prog_rx) = oneshot::channel();
        let builder = config(tx, crate::TEST_REGISTER, vec![], |ctx| {
            ctx.control.set_par_mode(ParMode::Force)
        })?;
        let is_cold = image.is_none();
        let cfg = match image {
            None => builder
                .program(Load::Text(program.into()))
                .registration(RegistrationImage::save(reg_tx))
                .program_image(prog_tx),
            Some(img) => builder.registration(RegistrationImage::load(img)),
        };
        let ctx = TestCtx::start(cfg).await?;
        let restored = ctx.rt.env_stats().await?.restored;
        let saved = match is_cold {
            true => Some(prog_rx.await??.image),
            false => None,
        };
        let compiled = ctx.rt.program().await?.expect("program compiled");
        let id = compiled.exprs.last().unwrap().id;
        let vals = updates_until(&ctx.rt, &mut rx, id, Collect::Settled).await?;
        let forks = ctx.rt.control().forks();
        ctx.shutdown().await;
        Ok((vals, forks, restored, saved))
    }

    // 1. Warm `FusedKernel` with two unfused `Callee::Imaged` feeders carries its
    //    planned `ForkSite` verdict through the image and forks on cycle 0.
    let program = r#"
        let g1 = |x: i64| { let c = count(x); x + c };
        let g2 = |x: i64| { let c = count(x); x * 2 + c };
        let add = |a: i64, b: i64| a + b;
        let mut k = 0;
        let r = add(g1(k), g2(k));
        k <- r ~ select k { n if n < 4 => n + 1, _ => never() };
        r
    "#;
    let (cold_vals, cold_forks, cold_restored, saved) =
        run_par_image(program, None).await?;
    assert!(!cold_restored);
    assert_eq!(cold_vals.len(), 5);
    assert!(
        cold_forks >= 5,
        "expected cold FusedKernel to fork every cycle: {cold_forks}"
    );
    let (warm_vals, warm_forks, warm_restored, _) = run_par_image(program, saved).await?;
    assert!(warm_restored, "warm run must restore image");
    assert_eq!(warm_vals, cold_vals);
    assert_eq!(
        warm_forks, cold_forks,
        "warm FusedKernel lost forking (cold={cold_forks}, warm={warm_forks})"
    );

    // 2. Materializing a 0-arg constant lambda (`Callee::Imaged`) with no deferred
    //    refs or discards still bumps `rebuilds` so an enclosing undecided fork site
    //    re-decides and forks on subsequent cycles.
    let program2 = r#"
        let c1 = || { let _ = count(0); 10 };
        let id = |x: i64| x;
        let mut tick = 0;
        let dyn_f = select tick { 0 => never(), _ => id };
        let r = (
            select tick { 0 => 0, 1 => 0, _ => c1() },
            dyn_f(tick)
        );
        tick <- select tick { n if n < 5 => n + 1, _ => never() };
        r
    "#;
    let (cold_vals, cold_forks, _, saved) = run_par_image(program2, None).await?;
    assert_eq!(cold_vals.len(), 5);
    assert!(cold_forks > 0, "expected cold tuple to fork after dynamic bind");
    let (warm_vals, warm_forks, warm_restored, _) =
        run_par_image(program2, saved).await?;
    assert!(warm_restored);
    assert_eq!(warm_vals, cold_vals);
    assert!(
        warm_forks > 0,
        "warm fork site stayed stuck after materializing constant lambda"
    );
    Ok(())
}
