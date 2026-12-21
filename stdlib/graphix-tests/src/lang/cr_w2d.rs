use anyhow::Result;
use arcstr::{ArcStr, literal};
use compact_str::format_compact;
use graphix_compiler::{ParMode, expr::Load, rt::RegistrationImage};
use graphix_package_core::{
    PrintSink, run,
    testing::{
        Collect, FuseExpect, Mode, TestCtx, config, fixture_runtime, is, next_update,
        updates_until,
    },
};
use netidx_value::Value;
use poolshark::local::LPooled;
use std::fmt::Write;
use tokio::sync::{mpsc, oneshot};

// f-scaffold-body-01: normalized `['a, string]` (`'a = Bottom`) and transparent
// string typedefs must classify as Owned in `node_composite_source` (no double clone).
run!(
    f_scaffold_body_01_normalized_string_ref_and_typedef,
    r#"{
        type Str = string;
        let g = |c: bool, x: 'a, y: string| -> [['a, string], i64] #[native] {
            let s: ['a, string] = select c {
                true => never(),
                false => "[y]!"
            };
            let v: [['a, string], i64] = s;
            v
        };
        let h = |s: Str| -> [Str, i64] #[native] {
            let v: [Str, i64] = s;
            v
        };
        let r1 = g(false, never(), "hello");
        let r2 = h("world");
        (r1, r2)
    }"#,
    |v: Result<&Value>| matches!(v, Ok(v) if format_compact!("{v}") == r#"["hello!", "world"]"#);
    FuseExpect::Jit
);

// x-engine-firing-01: `emit_fastcall` preserves stale bottom on birth (`fresh`).
#[tokio::test]
async fn x_engine_firing_01_fastcall_preserves_stale_bottom() -> Result<()> {
    let src = literal!(
        r#"
        let run = |trig: i64, x: string, old: i64| {
            let b = fresh trig { str::len(x) };
            any(old, b)
        };
        let mut n = 0;
        n <- select n {
            k if k < 4 => k + 1,
            _ => never()
        };
        let trig = select n { 2 => 1, _ => never() };
        let x: string = never();
        (n, run(trig, x, 42))
        "#
    );
    for mode in Mode::ALL {
        let (ctx, mut rx) =
            fixture_runtime([], crate::TEST_REGISTER, mode, |_| {}).await?;
        let compiled = ctx.rt.compile(src.clone()).await?;
        let id = compiled.exprs.last().unwrap().id;
        let vals = updates_until(&ctx.rt, &mut rx, id, Collect::Settled).await?;
        let formatted: Vec<String> = vals.iter().map(|v| v.to_string()).collect();
        assert_eq!(
            formatted,
            vec![
                "[i64:0, i64:42]",
                "[i64:1, i64:42]",
                "[i64:2, i64:42]",
                "[i64:3, i64:42]",
                "[i64:4, i64:42]",
            ],
            "{mode:?}"
        );
        ctx.shutdown().await;
    }
    Ok(())
}

// x-sleep-wake-06 (fusion/JIT SiteDispatch::Io half): `#dest` transitioning to
// bottom clears `#[native] dbg(#dest: dst, 42)` and recovers cleanly without
// spuriously re-printing. (The node-walk `PrintCall::update` half is `x-sleep-wake-08`.)
#[tokio::test]
async fn x_sleep_wake_06_jit_dbg_dest_bottom_transitions() -> Result<()> {
    let src = literal!(
        r#"
        let clk = array::iter(array::init(10, |i| i));
        let mut phase = 0;
        phase <- filter(clk, |c| c == 2) ~ 1;
        phase <- filter(clk, |c| c == 6) ~ 2;

        let d: `Stderr = select phase {
            0 => `Stderr,
            1 => never(),
            _ => `Stderr
        };

        let f = |dst: `Stderr| #[native] dbg(#dest: dst, 42);
        let y_jit = f(d);

        let mut s_dir = 0;
        s_dir <- clk ~ (dbg(#dest: d, 42) * 0 + s_dir + 1);
        let mut s_jit = 0;
        s_jit <- clk ~ (y_jit * 0 + s_jit + 1);

        clk ~ (clk, phase, s_dir, s_jit)
        "#
    );
    for mode in [Mode::Jit, Mode::JitPar] {
        let sink = PrintSink::default();
        let (ctx, mut rx) = fixture_runtime([], crate::TEST_REGISTER, mode, |ctx| {
            ctx.libstate.set(sink.clone());
        })
        .await?;
        let compiled = ctx.rt.compile(src.clone()).await?;
        let id = compiled.exprs.last().unwrap().id;
        let vals = updates_until(&ctx.rt, &mut rx, id, Collect::Settled).await?;
        let last = vals.last().expect("settled updates").to_string();
        assert_eq!(last, "[i64:9, i64:2, i64:5, i64:5]", "{mode:?}");
        ctx.shutdown().await;
    }
    Ok(())
}

// t-typ-mod-09: fusion bailout formatting of a 24-level DAG type through `?`
// stays bounded (uses `Brief`) instead of hanging O(2^n).
#[tokio::test]
async fn t_typ_mod_09_qop_huge_dag_type_compiles_bounded() -> Result<()> {
    let mut src = LPooled::<String>::take();
    src.push_str(
        "{\n\
         type P<'a, 'b> = Array<['a, 'b]>;\n\
         let mk = |x: 'a| -> P<'a, 'a> [x];\n\
         let h = |u: i64, v: Error<'v>| { let mut res = never(); catch(e) res <- e ~ u; any(res, { let r = (select u > 0 { true => v, false => u + 1 })?; r + 2 }) };\n\
         let f = |a: i64| {\n\
         let x0 = a + 1;\n",
    );
    for i in 1..=24 {
        writeln!(src, "let x{i} = mk(x{});", i - 1).unwrap();
    }
    src.push_str("h(a, error(x24))\n};\nf(1)\n}\n");
    let src = ArcStr::from(src.as_str());

    let (ctx, mut rx) =
        fixture_runtime([], crate::TEST_REGISTER, Mode::Jit, |_| {}).await?;
    let compiled = ctx.rt.compile(src).await?;
    let id = compiled.exprs.last().unwrap().id;
    let val = next_update(&ctx.rt, &mut rx, id).await?;
    assert_eq!(val, Value::I64(1));
    ctx.shutdown().await;
    Ok(())
}

// f-helpers-02: tainted map HOFs (`map_kv`, `filter_map_kv`, `filter`, `flat_map`)
// must skip `graphix_valarray_into_cmap*` instead of running `Ord::cmp`.
#[tokio::test]
async fn f_helpers_02_cmap_hof_tainted_skips_ord() -> Result<()> {
    let src = literal!(
        r#"
        type K = Abstract<i64>;
        let rec spin = |n: i64| -> i64 select n {
            0 => 0,
            n => spin(n + 1) + 1
        };
        impl Ord for K {
            let cmp = |a, b| select (a.0 == 99 || b.0 == 99) {
                true => { let _ = spin(1); `Equal },
                false => select a.0 < b.0 {
                    true => `Less,
                    false => select a.0 > b.0 { true => `Greater, false => `Equal }
                }
            }
        };
        let m = {K(1) => 1, K(2) => 2, K(3) => 3};
        let f_map = |xs: Map<K, i64>| #[native] map::map_kv(xs, |k, v| select k.0 {
            1 => never(),
            _ => (K(99), v)
        });
        let f_fmap = |xs: Map<K, i64>| #[native] map::filter_map_kv(xs, |k, v| select k.0 {
            1 => never(),
            _ => `Keep((K(99), v))
        });
        let f_flat = |xs: Map<K, i64>| #[native] map::flat_map_kv(xs, |k, v| select k.0 {
            1 => never(),
            _ => {K(99) => v}
        });
        let f_filt = |xs: Map<K, i64>| #[native] map::filter_kv(xs, |k, _| select k.0 {
            1 => never(),
            _ => true
        });
        let _ = f_map(m);
        let _ = f_fmap(m);
        let _ = f_flat(m);
        let _ = f_filt(m);
        42
        "#
    );
    for mode in Mode::ALL {
        let (ctx, mut rx) = fixture_runtime([], crate::TEST_REGISTER, mode, |ctx| {
            ctx.control.set_activation_budget(200);
        })
        .await?;
        let compiled = ctx.rt.compile(src.clone()).await?;
        let id = compiled.exprs.last().unwrap().id;
        let vals = updates_until(&ctx.rt, &mut rx, id, Collect::Settled).await?;
        assert_eq!(vals, vec![Value::I64(42)], "{mode:?}");
        ctx.shutdown().await;
    }
    Ok(())
}

// f-call-flow-03: `array::flat_map` with empty-array union (`Value`-shaped body) fuses cleanly.
#[tokio::test]
async fn f_call_flow_03_array_flat_map_value_union() -> Result<()> {
    let src = literal!(
        r#"
        let mut step = 0;
        step <- select step { x if x < 1 => x + 1, _ => never() };
        let f = |a: Array<i64>| array::flat_map(a, |x| select x > 1 {
            true => [x, x + 1],
            false => []
        });
        #[native] f([step, step + 1, step + 2])
        "#
    );
    for mode in Mode::ALL {
        let (ctx, mut rx) =
            fixture_runtime([], crate::TEST_REGISTER, mode, |_| {}).await?;
        let compiled = ctx.rt.compile(src.clone()).await?;
        let id = compiled.exprs.last().unwrap().id;
        let vals = updates_until(&ctx.rt, &mut rx, id, Collect::Settled).await?;
        let formatted: Vec<String> = vals.iter().map(|v| v.to_string()).collect();
        assert_eq!(
            formatted,
            vec!["[i64:2, i64:3]", "[i64:2, i64:3, i64:3, i64:4]"],
            "{mode:?}"
        );
        ctx.shutdown().await;
    }
    Ok(())
}

// f-call-flow-02: `unpackable_acc` detects callee captures of `acc` inside tuple fold body.
#[tokio::test]
async fn f_call_flow_02_unpackable_acc_callee_capture() -> Result<()> {
    let src = literal!(
        r#"
        let mut step = 0;
        step <- select step { x if x < 1 => x + 1, _ => never() };
        let f = |a: Array<i64>| array::fold(a, (10, 20), |acc, x| (
            { let g = |z: i64| acc.0 + z; g(x) },
            acc.1 + x
        ));
        #[native] f([step + 1, step + 2])
        "#
    );
    for mode in Mode::ALL {
        let (ctx, mut rx) =
            fixture_runtime([], crate::TEST_REGISTER, mode, |_| {}).await?;
        let compiled = ctx.rt.compile(src.clone()).await?;
        let id = compiled.exprs.last().unwrap().id;
        let vals = updates_until(&ctx.rt, &mut rx, id, Collect::Settled).await?;
        let formatted: Vec<String> = vals.iter().map(|v| v.to_string()).collect();
        assert_eq!(formatted, vec!["[i64:13, i64:23]", "[i64:15, i64:25]"], "{mode:?}");
        ctx.shutdown().await;
    }
    Ok(())
}

// fe-02: `emit_fold_kind` handles `Value`-shaped union init without crashing.
#[tokio::test]
async fn fe_02_fold_value_shaped_init_union() -> Result<()> {
    let tainted_src = literal!(
        r#"
        let mut step = 0;
        step <- select step { x if x < 2 => x + 1, _ => never() };
        let b1 = (never(), 20);
        let b2 = (10, never());
        let f = |a: Array<i64>, st: i64| {
            let fl = select st { 0 => never(), 1 => true, _ => false };
            array::fold(a, select fl { true => b1, false => b2 }, |acc, x| (acc.0 + x, acc.1 + x))
        };
        f([1, 2], step)
        "#
    );
    for mode in Mode::ALL {
        let (ctx, mut rx) =
            fixture_runtime([], crate::TEST_REGISTER, mode, |_| {}).await?;
        let compiled = ctx.rt.compile(tainted_src.clone()).await?;
        let id = compiled.exprs.last().unwrap().id;
        let vals = updates_until(&ctx.rt, &mut rx, id, Collect::Settled).await?;
        assert!(
            vals.is_empty(),
            "expected no values for tainted fold init in {mode:?}, got {vals:?}"
        );
        ctx.shutdown().await;
    }
    Ok(())
}

run!(
    fe_02_fold_value_shaped_init_live_union,
    r#"{
        let b1 = (never(), 20);
        let b2 = (10, 20);
        let f = |a: Array<i64>, fl: bool| #[native] array::fold(
            a,
            select fl { true => b1, false => b2 },
            |acc, x| (acc.0 + x, acc.1 + x)
        );
        f([1, 2], false)
    }"#,
    |v: Result<&Value>| matches!(v, Ok(v) if format_compact!("{v}") == "[i64:13, i64:23]");
    FuseExpect::Jit
);

// f-nodes-scalar-02: string interpolation evaluates all parts before formatting
// so a tainted part skips `Display::fmt` hooks on other parts.
#[tokio::test]
async fn f_nodes_scalar_02_interp_tainted_skips_display_hook() -> Result<()> {
    let src = literal!(
        r#"
        {
            type W = Abstract<i64>;
            let rec blow = |k: i64| -> string select k == 0 {
                true => "[blow(0)]x",
                false => "ok"
            };
            impl Display for W { let fmt = |w| blow(w.0) };
            let f = |w: W, y: [i64, null]| #[native] "[y$]-[w]";
            let r = f(W(0), null);
            any(r, "done")
        }
        "#
    );
    for mode in Mode::ALL {
        let (ctx, mut rx) = fixture_runtime([], crate::TEST_REGISTER, mode, |ctx| {
            ctx.control.set_activation_budget(200);
        })
        .await?;
        let compiled = ctx.rt.compile(src.clone()).await?;
        let id = compiled.exprs.last().unwrap().id;
        let vals = updates_until(&ctx.rt, &mut rx, id, Collect::Settled).await?;
        assert_eq!(vals, vec![Value::String(literal!("done"))], "{mode:?}");
        ctx.shutdown().await;
    }
    Ok(())
}

// c-data-map-04: `MapRef`, `bytes` `ArrayRef`, and `bytes` `ArraySlice` fuse
// under `#[native]` through transparent type aliases.
run!(
    c_data_map_04_typedef_map_and_bytes_native,
    r#"{
        type Dict = Map<string, i64>;
        type Buf = bytes;
        let get_m = |d: Dict| #[native] d{"a"}$;
        let get_b = |b: Buf| #[native] (b[0]$, b[1..]$);
        (get_m({ "a" => 1 }), get_b(bytes:AQID))
    }"#,
    |v: Result<&Value>| matches!(v, Ok(v) if format_compact!("{v}") == "[i64:1, [u8:1, bytes:AgM=]]");
    FuseExpect::Jit
);

// f-select-01: non-binding or-pattern branches preserve `exact=false` on both
// composite leaves and list leaves.
run!(
    f_select_01_nonbinding_or_inexact_leaf,
    r#"{
        let f = |x: [`W(`A((bool, i64))), `W(`A((null, i64)))]| #[native] select x {
            `W(`A((false, 0)) | `A((true, 1))) => 1,
            _ => 2
        };
        let g = |x: [`W(`A(List<bool>)), `W(`A(List<i64>))]| #[native] select x {
            `W(`A([<false>]) | `A([<true>])) => 1,
            _ => 2
        };
        (
            f(`W(`A((null, 0)))),
            f(`W(`A((false, 0)))),
            g(`W(`A([<0>]))),
            g(`W(`A([<false>])))
        )
    }"#,
    |v: Result<&Value>| matches!(v, Ok(v) if format_compact!("{v}") == "[i64:2, i64:1, i64:2, i64:1]");
    FuseExpect::Jit
);

// f-select-02: `SelectArmBind::ListHead` / `Value` checks `clean_disc == BOOL`
// before constructing a `Bool` local in or-pattern binds.
run!(
    f_select_02_or_bind_list_head_nonbool,
    r#"{
        let f = |x: [`A(List<bool>), `A(List<i64>), `B(i64)], flag: bool| #[native] select x {
            `A(List<i64>) as _ => 0,
            `A([<v, ..>]) | `B(v) if flag => select v { bool as _ => 1, i64 as n => n },
            _ => 2
        };
        (f(`A([<42>]), true), f(`A([<true>]), true), f(`B(7), true), f(`B(7), false))
    }"#,
    |v: Result<&Value>| matches!(v, Ok(v) if format_compact!("{v}") == "[i64:0, i64:1, i64:7, i64:2]");
    FuseExpect::Jit
);

// f-select-03: `SelectArmBind::Or` propagates `MOVED` on tainted scrutinees so
// downstream consumers clear to bottom rather than sticking on stale values.
#[tokio::test]
async fn f_select_03_nested_or_bind_propagates_moved_bottom() -> Result<()> {
    let src = literal!(
        r#"
        trait T { val m: fn(self) -> ([`A(i64), `B(i64)], i64) };
        impl T for i64 { let m = |s| (`A(10), 0) };
        impl T for string { let m = |s| never() };
        let mut r: [i64, string] = 1;
        let mut step = 0;
        step <- select step { 0 => 1, 1 => 2, _ => never() };
        r <- select step { 1 => "switch", _ => never() };
        let extract = |s: ([`A(i64), `B(i64)], i64)| #[native] {
            let (`A(x) | `B(x), _) = s;
            x
        };
        let v = extract(T::m(r));
        let res = v + 1;
        select step { 2 => 1, _ => never() } ~! res
        "#
    );
    for mode in Mode::ALL {
        let (ctx, mut rx) =
            fixture_runtime([], crate::TEST_REGISTER, mode, |_| {}).await?;
        let compiled = ctx.rt.compile(src.clone()).await?;
        let id = compiled.exprs.last().unwrap().id;
        let vals = updates_until(&ctx.rt, &mut rx, id, Collect::Settled).await?;
        assert!(vals.is_empty(), "expected empty trace in {mode:?}, got {vals:?}");
        ctx.shutdown().await;
    }
    Ok(())
}

// f-helpers-01: sleeping recursive call sites inside `select` and loops keep
// their activation trees intact until they actually run again with shallower depth.
#[tokio::test]
async fn f_helpers_01_sleep_preserves_recursive_self_blocks() -> Result<()> {
    let select_src = literal!(
        r#"
        let k: [i64, Error<`E>] = error(`E);
        let mut step = 0;
        let mut xs = [1, 2];
        let mut raised = 0;
        let rec g = |d: i64, a: Array<i64>| -> i64 select d {
            0 => {
                let m = array::map(a, |_| k);
                let _ = select m { [x, ..] => x?, [] => 0 };
                0
            },
            n => g(n - 1, a) + 1
        };
        let run = |s: i64, a: Array<i64>| #[native] select s {
            0 | 2 => g(3, a),
            _ => 0
        };
        let out = {
            catch(e) raised <- e ~ raised + 1;
            run(step, xs)
        };
        select step {
            s@ 0 => { step <- s ~ 1; never() },
            s@ 1 => { step <- s ~ 2; xs <- s ~ [1, 2]; never() },
            _ => never()
        };
        (step, raised, out)
        "#
    );
    for mode in Mode::ALL {
        let (ctx, mut rx) =
            fixture_runtime([], crate::TEST_REGISTER, mode, |_| {}).await?;
        let compiled = ctx.rt.compile(select_src.clone()).await?;
        let id = compiled.exprs.last().unwrap().id;
        let vals = updates_until(&ctx.rt, &mut rx, id, Collect::Settled).await?;
        let formatted: Vec<String> = vals.iter().map(|v| v.to_string()).collect();
        assert_eq!(
            formatted,
            vec![
                "[i64:0, i64:0, i64:3]",
                "[i64:1, i64:1, i64:0]",
                "[i64:2, i64:1, i64:3]"
            ],
            "select sleep in {mode:?}"
        );
        ctx.shutdown().await;
    }

    // Loop with tainted source must also retain recursive callee blocks across the skipped cycle.
    let loop_src = literal!(
        r#"
        let k: [i64, Error<`E>] = error(`E);
        let mut step = 0;
        let mut xs = [1, 2];
        let mut raised = 0;
        let rec g = |d: i64, a: Array<i64>| -> i64 select d {
            0 => {
                let m = array::map(a, |_| k);
                let _ = select m { [x, ..] => x?, [] => 0 };
                0
            },
            n => g(n - 1, a) + 1
        };
        let items: Array<i64> = select step {
            1 => never(),
            _ => [1]
        };
        let run = |its: Array<i64>, a: Array<i64>| #[native] array::map(its, |_| g(3, a));
        let out = {
            catch(e) raised <- e ~ raised + 1;
            any(run(items, xs), [0])
        };
        select step {
            s@ 0 => { step <- s ~ 1; never() },
            s@ 1 => { step <- s ~ 2; xs <- s ~ [1, 2]; never() },
            _ => never()
        };
        (step, raised, out)
        "#
    );
    for mode in Mode::ALL {
        let (ctx, mut rx) =
            fixture_runtime([], crate::TEST_REGISTER, mode, |_| {}).await?;
        let compiled = ctx.rt.compile(loop_src.clone()).await?;
        let id = compiled.exprs.last().unwrap().id;
        let vals = updates_until(&ctx.rt, &mut rx, id, Collect::Settled).await?;
        let last = vals.last().expect("settled updates").to_string();
        assert_eq!(last, "[i64:2, i64:1, [i64:3]]", "loop sleep in {mode:?}");
        ctx.shutdown().await;
    }
    Ok(())
}

// fc-04: 35-level union-typedef DAG over `Map<i64, i64>` compiles in bounded time.
run!(
    fc_04_map_key_abstract_typedef_dag_bounded,
    {
        let mut s = LPooled::<String>::take();
        s.push_str("{\ntype T0 = Map<i64, i64>;\ntype T1 = Map<i64, i64>;\n");
        for i in 2..=35 {
            writeln!(s, "type T{i} = [T{}, T{}];", i - 1, i - 2).unwrap();
        }
        s.push_str("let f = |m: T35| m{1}$;\nf({ 1 => 2 })\n}");
        ArcStr::from(s.as_str())
    },
    is(Value::I64(2));
    FuseExpect::None
);

// f-jit-02: `body_own_fingerprint` includes `own_top` so a cached callee built
// under outer catch `(H1, T1)` is not mistakenly reused via a wrapper under
// inner catch `(H2, T3)`.
#[tokio::test]
async fn f_jit_02_qop_own_top_redirect() -> Result<()> {
    for mode in Mode::ALL {
        let (ctx, mut rx) =
            fixture_runtime([], crate::TEST_REGISTER, mode, |_| {}).await?;
        let _d0 =
            ctx.rt.compile(literal!("let f = |x: [i64, Error<`E>]| x? + 1")).await?;
        let _d1 = ctx
            .rt
            .compile(literal!("let w = |x: [i64, Error<`E>]| #[native] f(x)"))
            .await?;
        let _d2 = ctx.rt.compile(literal!("let mut log1 = 0")).await?;
        let _d3 = ctx.rt.compile(literal!("let mut log2 = 0")).await?;
        let _d4 = ctx
            .rt
            .compile(literal!("catch(e: Error<ErrChain<`E>>) log1 <- e ~ log1 + 1"))
            .await?;
        let _d5 = ctx.rt.compile(literal!("let okv: [i64, Error<`E>] = 1")).await?;
        let _d6 =
            ctx.rt.compile(literal!("let errv: [i64, Error<`E>] = error(`E)")).await?;
        let _d7 = ctx.rt.compile(literal!("let s2 = #[native] f(okv)")).await?;
        let _d8 =
            ctx.rt.compile(literal!("{ let mut g1 = w; g1 <- w; g1(okv) }")).await?;
        let _d9 = ctx
            .rt
            .compile(literal!(
                "{ catch(e: Error<ErrChain<`E>>) log2 <- e ~ log2 + 10; let mut g2 = w; g2 <- w; g2(errv) }"
            ))
            .await?;
        let out = ctx.rt.compile(literal!("(log1, log2)")).await?;
        let vals =
            updates_until(&ctx.rt, &mut rx, out.exprs[0].id, Collect::Settled).await?;
        let last = vals.last().expect("settled output").to_string();
        assert_eq!(last, "[i64:0, i64:10]", "{mode:?}");
        ctx.shutdown().await;
    }
    Ok(())
}

// f-kernel-02: `site_memory` accounts for deferred collections during runtime
// binds so tail-loop lowering does not fold per-activation collection state.
#[tokio::test]
async fn f_kernel_02_rt_tail_deferred_collection() -> Result<()> {
    let src = literal!(
        r#"
        let rec t = |n: i64, xs: Array<i64>, acc: i64| -> i64 {
            let mapped = array::map(xs, |_| 1);
            select n {
                0 => acc,
                _ => t(n - 1, xs[1..]$, acc + array::len(mapped))
            }
        };
        let f: fn(i64, Array<i64>, i64) -> i64 = select 1 { 1 => t, _ => t };
        let mut step = 0;
        step <- select step { 0 => 1, _ => never() };
        let xs = select step { 0 => [1, 2, 3], _ => [4, 5, 6] };
        f(2, xs, 0)
        "#
    );
    for mode in Mode::ALL {
        let (ctx, mut rx) =
            fixture_runtime([], crate::TEST_REGISTER, mode, |_| {}).await?;
        let compiled = ctx.rt.compile(src.clone()).await?;
        let id = compiled.exprs.last().unwrap().id;
        let vals = updates_until(&ctx.rt, &mut rx, id, Collect::Settled).await?;
        assert_eq!(vals, vec![Value::I64(5)], "{mode:?}");
        ctx.shutdown().await;
    }
    Ok(())
}

#[tokio::test]
async fn f_kernel_02_tail_recursive_refuses_deferred_collection() -> Result<()> {
    let src = literal!(
        r#"{
            #[tail_recursive]
            let rec t = |n: i64, xs: Array<i64>, acc: i64| -> i64 {
                let mapped = array::map(xs, |_| 1);
                select n {
                    0 => acc,
                    _ => t(n - 1, xs[1..]$, acc + array::len(mapped))
                }
            };
            t(2, [1, 2, 3], 0)
        }"#
    );
    for mode in Mode::ALL {
        let (ctx, _rx) = fixture_runtime([], crate::TEST_REGISTER, mode, |_| {}).await?;
        let err = ctx
            .rt
            .compile(src.clone())
            .await
            .expect_err("tail_recursive must refuse deferred collection");
        let msg = format!("{err:#}");
        assert!(msg.contains("tail_recursive"), "wrong refusal in {mode:?}: {msg}");
        ctx.shutdown().await;
    }
    Ok(())
}

// f-mod-lowering-05: `fuse_instance` materializes deferred collections before
// computing `BoundKey::of` so uncaught and caught binds do not collide.
#[tokio::test]
async fn f_mod_lowering_05_boundkey_deferred_qop_native() -> Result<()> {
    let src = literal!(
        r#"{
            let f = |a: Array<[i64, Error<string>]>| #[native] array::map(a, |x| x?);
            let mut tick = 0;
            tick <- select tick { 0 => 1, 1 => 2, _ => never() };
            let mut a: Array<[i64, Error<string>]> = [1];
            a <- select tick { 1 => [error("boom")], 2 => [2], _ => never() };
            let mut seen2 = 0;
            let mut h1 = never();
            h1 <- select tick { 0 => f, _ => never() };
            let r1 = h1(a);
            let r2 = {
                catch(e2) seen2 <- e2 ~ (seen2 + 1);
                let mut h2 = never();
                h2 <- select tick { 1 => f, _ => never() };
                h2(a)
            };
            (tick, seen2, r1, r2)
        }"#
    );
    for mode in Mode::ALL {
        let (ctx, mut rx) =
            fixture_runtime([], crate::TEST_REGISTER, mode, |_| {}).await?;
        let compiled = ctx.rt.compile(src.clone()).await?;
        let id = compiled.exprs.last().unwrap().id;
        let vals = updates_until(&ctx.rt, &mut rx, id, Collect::Settled).await?;
        let last = vals.last().expect("settled output").to_string();
        assert_eq!(last, "[i64:2, i64:1, [i64:2], [i64:2]]", "{mode:?}");
        ctx.shutdown().await;
    }
    Ok(())
}

// f-kernel-03: `SlotShare` `Prototype { root, end }` spans keep slot reuse in
// sync across skipped deferred collections, nested dynamic-callback collections,
// and cold/warm program images.
#[tokio::test]
async fn f_kernel_03_share_skipped_collection_and_warm_image() -> Result<()> {
    let src = literal!(
        r#"
        let dyn_id = |b: bool| select b { true => |x: i64| x, false => |x: i64| x + 1 };
        let df = dyn_id(true);
        let h = |x| {
            let k = #[native] (select x {
                i64 as n => n * 2 + 1,
                Array<i64> as xs => array::len(xs) * 10
            });
            df(k)
        };
        array::map([1, 2], |z: i64| h(array::map([z, z + 1], h)))
        "#
    );
    for mode in Mode::ALL {
        let (ctx, mut rx) =
            fixture_runtime([], crate::TEST_REGISTER, mode, |_| {}).await?;
        let compiled = ctx.rt.compile(src.clone()).await?;
        let id = compiled.exprs.last().unwrap().id;
        let vals = updates_until(&ctx.rt, &mut rx, id, Collect::Settled).await?;
        let formatted: Vec<String> = vals.iter().map(|v| v.to_string()).collect();
        assert_eq!(formatted, vec!["[i64:20, i64:20]"], "{mode:?}");
        ctx.shutdown().await;
    }

    // Inner dynamic-callback collection (no prototype) inside outer static-callback
    // collection must not skip the outer prototype span during reuse.
    let nested_dyn = literal!(
        r#"
        let pick = |b: bool| select b { true => |x: i64| x + 1, false => |x: i64| x + 2 };
        let cb = pick(true);
        let xs = [1, 2];
        array::map(xs, |z: i64| {
            let inner = array::map([z, z + 1], cb);
            #[native] (array::len(inner) + z)
        })
        "#
    );
    for mode in Mode::ALL {
        let (ctx, mut rx) =
            fixture_runtime([], crate::TEST_REGISTER, mode, |_| {}).await?;
        let compiled = ctx.rt.compile(nested_dyn.clone()).await?;
        let id = compiled.exprs.last().unwrap().id;
        let vals = updates_until(&ctx.rt, &mut rx, id, Collect::Settled).await?;
        let formatted: Vec<String> = vals.iter().map(|v| v.to_string()).collect();
        assert_eq!(formatted, vec!["[i64:3, i64:4]"], "{mode:?}");
        ctx.shutdown().await;
    }

    // Cold -> warm image round-trip exercising `SlotShare` tag 2 (`Prototype`).
    let (tx, mut rx) = mpsc::channel(16);
    let (reg_tx, _reg_rx) = oneshot::channel();
    let (prog_tx, prog_rx) = oneshot::channel();
    let cfg = config(tx, crate::TEST_REGISTER, vec![], |ctx| {
        ctx.control.set_par_mode(ParMode::Force);
    })?
    .program(Load::Text(src.clone()))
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

    let (tx, mut rx) = mpsc::channel(16);
    let cfg = config(tx, crate::TEST_REGISTER, vec![], |ctx| {
        ctx.control.set_par_mode(ParMode::Force);
    })?
    .registration(RegistrationImage::load(image));
    let ctx = TestCtx::start(cfg).await?;
    let compiled = ctx.rt.program().await?.expect("warm program restored");
    let warm = updates_until(
        &ctx.rt,
        &mut rx,
        compiled.exprs.last().unwrap().id,
        Collect::Settled,
    )
    .await?;
    ctx.shutdown().await;
    assert_eq!(warm, cold);
    assert_eq!(warm.last().unwrap().to_string(), "[i64:20, i64:20]");
    Ok(())
}

// f-jit-03, x-leaks-05, x-leaks-06: dynamic module reloads with local catch,
// private Abstract, >64-capture Scoped, and declined expressions keep
// `FusionStats::retained` and `failed.len()` strictly O(1), and failed REPL
// fusion attempts leave zero retained entries once dropped.
#[tokio::test]
async fn f_jit_03_x_leaks_05_06_dynamic_reload_and_failed_attempts_bounded() -> Result<()>
{
    async fn run_reload_case(
        label: &str,
        src_fn: impl Fn(usize) -> String,
    ) -> Result<()> {
        let src_small = ArcStr::from(src_fn(3));
        let src_large = ArcStr::from(src_fn(15));

        let measure = |src: ArcStr| async move {
            let (ctx, mut rx) =
                fixture_runtime([], crate::TEST_REGISTER, Mode::Jit, |_| {}).await?;
            let compiled = ctx.rt.compile(src).await?;
            let id = compiled.exprs.last().unwrap().id;
            let vals = updates_until(&ctx.rt, &mut rx, id, Collect::Settled).await?;
            assert!(!vals.is_empty(), "{label}: expected settled values");
            let stats = ctx.rt.fusion_stats().await?;
            drop(compiled);
            // Flush delete so the final dynamic load retires cleanly before shutdown.
            let _ = ctx.rt.fusion_stats().await?;
            ctx.shutdown().await;
            Ok::<_, anyhow::Error>(stats)
        };

        let s3 = measure(src_small).await?;
        let s15 = measure(src_large).await?;
        let s30 = measure(ArcStr::from(src_fn(30))).await?;
        assert!(
            s30.retained <= s15.retained + 2 && s15.retained <= s3.retained + 2,
            "{label}: retained grew across reloads: 3->{}, 15->{}, 30->{}",
            s3.retained,
            s15.retained,
            s30.retained
        );
        assert!(
            s15.failed.len() <= s3.failed.len() + 2,
            "{label}: failed grew across reloads: 3->{}, 15->{}",
            s3.failed.len(),
            s15.failed.len()
        );
        Ok(())
    }

    // 1. Local catch (`f-jit-03` QopCoverage)
    run_reload_case("local_catch", |reloads| {
        format!(
            r#"
            let f = |x: [i64, Error<`E>]| x? + 1;
            let mut tick = 0;
            tick <- select tick < {reloads} {{ true => tick + 1, false => never() }};
            let src = tick ~ r"let e: [i64, Error<`E>] = 1; let v = {{ catch(err) {{ let _ = err; 0 }}; #[native] super::f(e) }}";
            let st = mod m dynamic {{ sig {{ use super::f; val v: i64 }}; source src }};
            (tick, m::v)
            "#
        )
    })
    .await?;

    // 2. Load-private Abstract (`f-jit-03` retired AbstractId)
    run_reload_case("private_abstract", |reloads| {
        format!(
            r#"
            let wrap = |x| (x, x);
            let mut tick = 0;
            tick <- select tick < {reloads} {{ true => tick + 1, false => never() }};
            let src = tick ~ r"type T = Abstract<i64>; let v = #[native] super::wrap(T(1)).0.0";
            let st = mod m dynamic {{ sig {{ use super::wrap; val v: i64 }}; source src }};
            (tick, m::v)
            "#
        )
    })
    .await?;

    // 3. >64-capture Scoped (`f-jit-03` RegionLayout::Scoped)
    run_reload_case("scoped_65_caps", |reloads| {
        let mut s = LPooled::<String>::take();
        for i in 0..65 {
            writeln!(s, "let c{i} = {i};").unwrap();
        }
        s.push_str("let f = |x: i64| x");
        for i in 0..65 {
            write!(s, " + c{i}").unwrap();
        }
        writeln!(
            s,
            ";\n\
             let mut tick = 0;\n\
             tick <- select tick < {reloads} {{ true => tick + 1, false => never() }};\n\
             let src = tick ~ r\"let v = #[native] super::f(1)\";\n\
             let st = mod m dynamic {{ sig {{ use super::f; val v: i64 }}; source src }};\n\
             (tick, m::v)"
        )
        .unwrap();
        s.to_string()
    })
    .await?;

    // 4. Declined dynamic module body (`x-leaks-05` FusionFailure load sweep)
    run_reload_case("declined_reload", |reloads| {
        format!(
            r#"
            let mut n = 0;
            n <- select n < {reloads} {{ true => n + 1, false => never() }};
            let src = "let v = [n]; let get = |x| count(x) + v";
            let st = mod m dynamic {{
                sig {{ use core; val v: i64; val get: fn(x: i64) -> i64 }};
                source src
            }};
            (n, m::get(n))
            "#
        )
    })
    .await?;

    // 5. Failed fusion attempts across sequential REPL inputs (`x-leaks-06`)
    let (ctx, mut rx) =
        fixture_runtime([], crate::TEST_REGISTER, Mode::Jit, |_| {}).await?;
    let base = ctx.rt.fusion_stats().await?;
    for i in 0..20 {
        let mut line = LPooled::<String>::take();
        write!(line, "{{ let f0 = |x: i64| count(x) + {i}; ").unwrap();
        for k in 1..16 {
            write!(line, "let f{k} = |x: i64| f{}(x) + {k}; ", k - 1).unwrap();
        }
        line.push_str("f15(1) }");
        let compiled = ctx.rt.compile(ArcStr::from(line.as_str())).await?;
        let val = next_update(&ctx.rt, &mut rx, compiled.exprs[0].id).await?;
        assert_eq!(val, Value::I64(1 + i + (1..16).sum::<i64>()));
        drop(compiled);
    }
    let after = ctx.rt.fusion_stats().await?;
    assert_eq!(
        after.retained, base.retained,
        "failed fusion attempts leaked retained cache/fingerprints"
    );
    assert_eq!(
        after.failed.len(),
        base.failed.len(),
        "dropped inputs leaked fusion failures"
    );
    ctx.shutdown().await;
    Ok(())
}
