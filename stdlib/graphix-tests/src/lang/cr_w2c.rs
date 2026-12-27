// Regression pins for Wave 2 Track C (45 standalone CRs + Consolidations A4/A5 + PrintCall half of x-sleep-wake-06).

use anyhow::Result;
use arcstr::{ArcStr, literal};
use compact_str::format_compact;
use graphix_package_core::{
    PrintSink, run,
    testing::{
        Collect, FuseExpect, Mode, fixture_runtime, is, next_update, prints, refused,
        updates_until,
    },
};
use netidx::publisher::Value;
use poolshark::local::LPooled;
use std::fmt::Write;

async fn run_settled_all_modes(src: ArcStr) -> Result<Vec<(Mode, Vec<Value>)>> {
    let mut out = Vec::new();
    for mode in Mode::ALL {
        let sink = PrintSink::default();
        let (ctx, mut rx) = fixture_runtime([], crate::TEST_REGISTER, mode, |ctx| {
            ctx.libstate.set(sink.clone());
        })
        .await?;
        let compiled = ctx.rt.compile(src.clone()).await?;
        let id = compiled.exprs.last().expect("result expr").id;
        let vals = updates_until(&ctx.rt, &mut rx, id, Collect::Settled).await?;
        ctx.shutdown().await;
        out.push((mode, vals));
    }
    Ok(out)
}

// =========================================================================
// Cluster C1: Saved::restore (c-branch-01, c-lib-04)
// =========================================================================

// c-branch-01: Saved::restore in a forked branch must not wipe sibling's bind_reads.
#[tokio::test]
async fn c_branch_01_fork_saved_bind_reads_preserved() -> Result<()> {
    let src = literal!(
        r#"{
        trait T {
            #[pure] val m: fn(self) -> i64
        };
        impl T for i64 {
            let m = |n| n + 1
        };
        impl T for string {
            let m = |s| {
                let p: [i64, Error<`ParseError(string)>] = str::parse(s);
                select p { error as _ => 0, i64 as n => n }
            }
        };
        let h = |x: T| #[native] T::m(x);
        let ok = h(1);
        let rec fail_rec = |n: i64, s: string| select n {
            0 => h(s),
            _ => fail_rec(n - 1, s)
        };
        let rec spin = |n: i64| select n {
            0 => 0,
            _ => spin(n - 1)
        };
        type W2 = Abstract<string>;
        impl Eq for W2 {
            let eq = |a, b| {
                let z = spin(50);
                fail_rec(1 + (z - z), a.0) == fail_rec(1, b.0)
            }
        };
        let mut tick = 0;
        let step = select tick {
            t@ 0 => {
                tick <- t ~ 1;
                t
            },
            t@ 1 => t,
            _ => never()
        };
        let pair = #[parallel] (
            W2("1") == W2("1"),
            mod dyn_ok dynamic {
                sig {
                    use core;
                    val f: fn(t: i64) -> i64
                };
                source "let mut x = 0; let y = x + 1; let f = |t: i64| seqq t { x <- 10; y }"
            }
        );
        let out = select tick {
            t@ 1 => dyn_ok::f(t),
            _ => never()
        };
        out
        }"#
    );
    for (mode, vals) in run_settled_all_modes(src).await? {
        assert_eq!(vals.last(), Some(&Value::I64(11)), "{mode:?}: {vals:?}");
    }
    Ok(())
}

// c-lib-04: Saved::restore restores retired #[async] def_assertions after failed dynamic load.
#[tokio::test]
async fn c_lib_04_saved_def_assertions_rollback_restores_async() -> Result<()> {
    let src = literal!(
        r##"{
        let mut step = 0;
        step <- select step { n if n < 4 => n + 1, _ => never() };
        #[async] let f = |cb: fn(i64) -> i64, x: i64| cb(x);
        let src = select step {
            1 => r"#[sync] let bad = |x: i64| seq x { x }; let a = f(|x| seq x { x }, 1); let v = bad(a)",
            2 => r"let v = f(|x| x + 1, 41)",
            _ => never()
        };
        let m = mod d dynamic {
            sig {
                use core;
                use super::f;
                val v: i64
            };
            source src
        };
        let load2_err = select step {
            2 => select m { error as _ => true, null as _ => false },
            _ => never()
        };
        load2_err
        }"##
    );
    for (mode, vals) in run_settled_all_modes(src).await? {
        assert_eq!(vals.last(), Some(&Value::Bool(true)), "{mode:?}: {vals:?}");
    }
    Ok(())
}

// =========================================================================
// Cluster C2: Wake, Birth, Stand, ConnectDeref, Any, TrackedFires
// (c-node-mod-03, c-node-mod-05, x-sleep-wake-03, x-engine-firing-05,
//  nd-07, c-prune-wake-02, c-prune-wake-03, c-prune-wake-04)
// =========================================================================

// c-node-mod-03: ExecCtx::stand must not overwrite rt.store behind a live same-cycle write.
#[tokio::test]
async fn c_node_mod_03_stand_does_not_clobber_live_write() -> Result<()> {
    for src in [
        literal!(
            r#"{
            let mut arm = true;
            let a = 10;
            let mut rx = never();
            let mut step = 0;
            step <- select step {
                0 => 1, 1 => 2, 2 => 3, 3 => 4, 4 => 5, 5 => 6, 6 => 7, _ => never()
            };
            let f2 = |x: i64| {
                let mut m = x;
                rx <- once(x) ~ &mut m;
                m
            };
            *rx <- select step { 4 => 99, _ => never() };
            arm <- select step { 2 => false, 4 => true, _ => never() };
            (step, select arm { true => f2(a), false => -1 })
            }"#
        ),
        // Chainless `&mut expr` exercises `ByRef::publish` -> `ExecCtx::stand` on wake.
        literal!(
            r#"{
            let mut arm = true;
            let a = 10;
            let mut rx = never();
            let mut step = 0;
            step <- select step {
                0 => 1, 1 => 2, 2 => 3, 3 => 4, 4 => 5, 5 => 6, 6 => 7, _ => never()
            };
            let f2 = |x: i64| {
                let r = &mut (x + 0);
                rx <- once(r) ~ r;
                *r
            };
            *rx <- select step { 4 => 99, _ => never() };
            arm <- select step { 2 => false, 4 => true, _ => never() };
            (step, select arm { true => f2(a), false => -1 })
            }"#
        ),
    ] {
        for (mode, vals) in run_settled_all_modes(src).await? {
            assert_eq!(
                vals.last().map(ToString::to_string).as_deref(),
                Some("[i64:7, i64:99]"),
                "{mode:?}: {vals:?}"
            );
        }
    }
    Ok(())
}

// c-node-mod-05: ConnectDeref retargets on Tag::MOVED delivered via stand.
#[tokio::test]
async fn c_node_mod_05_connect_deref_tracks_stand_move() -> Result<()> {
    let src = literal!(
        r#"{
        let mut x = 1;
        let mut y = 2;
        let mut arm = true;
        let mut pick = true;
        let mut go = never();
        let mut ref_fn = never();

        let _ = select arm {
            true => {
                let r = select pick { true => &mut x, false => &mut y };
                ref_fn <- once(r) ~ || r;
                0
            },
            false => 0
        };

        let writer = |r: &mut i64, v: i64| {
            *r <- v;
            *r
        };

        let cur = writer(ref_fn(), go);

        let mut step = 0;
        step <- select step {
            0 => 1, 1 => 2, 2 => 3, 3 => 4, 4 => 5, 5 => 6, 6 => 7, _ => never()
        };

        arm <- select step { 2 => false, 4 => true, _ => never() };
        pick <- select step { 3 => false, _ => never() };
        go <- select step { 6 => 99, _ => never() };

        (step, x, y, cur)
        }"#
    );
    for (mode, vals) in run_settled_all_modes(src).await? {
        assert_eq!(
            vals.last().map(ToString::to_string).as_deref(),
            Some("[i64:7, i64:1, i64:99, i64:99]"),
            "{mode:?}: {vals:?}"
        );
    }
    Ok(())
}

// x-sleep-wake-03: delivered_view promotes Tag::STALE to Tag::FIRED under View::Birth.
#[tokio::test]
async fn x_sleep_wake_03_fresh_promotes_stale_arm_let() -> Result<()> {
    let src = literal!(
        r#"
        let clk = array::iter(array::init(8, |i| i));
        let mut sel = 1;
        sel <- filter(clk, |c| c == 2) ~ 0;

        let outer = 10;
        let mut out_o = -9;
        let mut out_l = -9;

        let arm = select sel {
            k@ 0 => {
                let a = 10;
                let r_outer = fresh k { outer ~ 42 };
                let r_local = fresh k { a ~ 42 };
                out_o <- r_outer;
                out_l <- r_local;
                0
            },
            _ => 1
        };
        let _ = arm;

        clk ~ (clk, sel, out_o, out_l)
        "#
    );
    for (mode, vals) in run_settled_all_modes(src).await? {
        assert_eq!(
            vals.last().map(ToString::to_string).as_deref(),
            Some("[i64:7, i64:0, i64:42, i64:42]"),
            "{mode:?}: {vals:?}"
        );
    }
    Ok(())
}

// x-engine-firing-05: Any resets resident on seq step rebirth.
#[tokio::test]
async fn x_engine_firing_05_any_resets_on_seq_rebirth() -> Result<()> {
    let src = literal!(
        r#"
        let mut n = 0;
        select n { k if k < 12 => n <- k + 1, _ => never() };
        let mut ev: i64 = never();
        ev <- select n { 2 => 10, 9 => 20, _ => never() };
        let mut trig: i64 = never();
        trig <- select n { 0 => 1, 5 => 2, _ => never() };
        let r_any = seq trig {
            any(live(ev), never())
        };
        let r_samp = seq trig {
            live(ev) ~ live(ev)
        };
        (n, r_any, r_samp)
        "#
    );
    for (mode, vals) in run_settled_all_modes(src).await? {
        assert_eq!(
            vals.last().map(ToString::to_string).as_deref(),
            Some("[i64:12, i64:20, i64:20]"),
            "{mode:?}: {vals:?}"
        );
    }
    Ok(())
}

// nd-07: ByRef::publish marks differing birth resets Tag::MOVED so awake readers clear.
#[tokio::test]
async fn nd_07_byref_birth_reset_emits_moved() -> Result<()> {
    let src = literal!(
        r#"
        let clk = array::iter([0, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10]);
        let trig = select clk { 0 => 1, 5 => 2, _ => never() };
        let mut h: &mut i64 = &mut 0;
        let inner = seq trig {
            let r: &mut i64 = &mut never();
            let _ = select live(clk) {
                1 => { h <- r; *r <- 88; 1 },
                7 => 2,
                _ => never()
            };
            trig
        };
        let v_let = *h;
        let v_any = any(*h, never());
        (
            clk,
            any(clk ~! *h, clk ~ -1),
            any(clk ~! v_let, clk ~ -1),
            any(clk ~! v_any, clk ~ -1)
        )
        "#
    );
    for (mode, vals) in run_settled_all_modes(src).await? {
        assert_eq!(
            vals.last().map(ToString::to_string).as_deref(),
            Some("[i64:10, i64:-1, i64:-1, i64:-1]"),
            "{mode:?}: {vals:?}"
        );
    }
    Ok(())
}

// c-prune-wake-03: wake::resumes and delivered_view preserve Tag::MOVED under View::Step.
#[tokio::test]
async fn c_prune_wake_03_step_view_preserves_moved() -> Result<()> {
    let src = literal!(
        r#"
        let mut step = 0;
        step <- select step { n if n < 10 => n + 1, _ => never() };
        let trig = select step { 1 => 1, 5 => 2, _ => never() };
        let mut a = 0;
        a <- select step { 3 => 10, _ => never() };
        let b = 100;
        let tab = 0;

        let got = seq trig {
            let _ = select live(a) { _ => 0 };
            select live(tab) {
                0 => {
                    let y = live(a) + live(b);
                    &y
                },
                _ => never()
            }
        };
        let held = once(got);
        let out = *held + 1;
        (step, out)
        "#
    );
    for (mode, vals) in run_settled_all_modes(src).await? {
        assert_eq!(
            vals.last().map(ToString::to_string).as_deref(),
            Some("[i64:10, i64:111]"),
            "{mode:?}: {vals:?}"
        );
    }
    Ok(())
}

// c-prune-wake-02: wake::stands_since preserves Tag::MOVED on nested wakes.
#[tokio::test]
async fn c_prune_wake_02_stands_since_nested_wake_preserves_moved() -> Result<()> {
    let src = literal!(
        r#"
        let mut step = 0;
        step <- select step { n if n < 8 => n + 1, _ => never() };
        let mut outer_tab = 0;
        outer_tab <- select step { 3 => 1, 5 => 0, _ => never() };
        let mut inner_tab = 0;
        inner_tab <- select step { 1 => 1, 4 => 0, _ => never() };
        let mut ev = 0;
        ev <- select step { 2 => 10, _ => never() };
        let getter = select outer_tab {
            0 => {
                let a = ev ~ ev;
                select inner_tab {
                    0 => {
                        let y = a + 100;
                        |_: i64| y + 1
                    },
                    _ => never()
                }
            },
            _ => never()
        };
        let held = once(getter);
        let res = held(0);
        (step, res)
        "#
    );
    for (mode, vals) in run_settled_all_modes(src).await? {
        assert_eq!(
            vals.last().map(ToString::to_string).as_deref(),
            Some("[i64:8, i64:111]"),
            "{mode:?}: {vals:?}"
        );
    }
    Ok(())
}

// c-prune-wake-04: TrackedFires canonicalizes aliases across dynamic module interfaces.
#[tokio::test]
async fn c_prune_wake_04_tracked_fires_canonicalizes_dynmod_aliases() -> Result<()> {
    // Bump at step 6 (lands at 7 while step 1 reads `m::read_inner`): canonicalizing
    // the inner/interface alias spends `m::x`, so step 2 skips 10 and waits for 20.
    let template = r#"
        let _ = mod m dynamic {
            sig {
                val x: i64;
                val bump: fn(v: i64) -> null;
                val read_inner: fn(k: i64) -> i64
            };
            source "let mut x = 0; let bump = |v: i64| -> null { x <- v; null }; let read_inner = |k: i64| -> i64 x"
        };
        let mut step = 0;
        step <- select step { n if n < 14 => n + 1, _ => never() };
        let _ = m::bump(select step { 6 => 10, 11 => 20, _ => never() });
        let res = seq {
            until live(step) >= 3;
            STEP1;
            live(uniq(m::x))
        };
        (step, any(res, 0))
        "#;
    let spent = ArcStr::from(
        template.replace("STEP1", "until live(m::read_inner(0) * 0 + step) >= 9"),
    );
    for (mode, vals) in run_settled_all_modes(spent).await? {
        assert_eq!(
            vals.last().map(ToString::to_string).as_deref(),
            Some("[i64:14, i64:20]"),
            "spent {mode:?}: {vals:?}"
        );
    }
    // Control: without `m::read_inner(0)` in step 1, `m::x`'s 10 stays pending
    // and step 2 catches up on 10 instead of waiting for 20.
    let unspent = ArcStr::from(template.replace("STEP1", "until live(step) >= 9"));
    for (mode, vals) in run_settled_all_modes(unspent).await? {
        assert_eq!(
            vals.last().map(ToString::to_string).as_deref(),
            Some("[i64:14, i64:10]"),
            "unspent {mode:?}: {vals:?}"
        );
    }
    Ok(())
}

// =========================================================================
// Cluster C3: Analysis & Traits (x-rerun-1-03, c-analysis-07, c-analysis-03,
// c-lambda-04, c-analysis-01, c-analysis-02, c-analysis-05,
// x-xcr-data-nodes-06, c-analysis-06, c-analysis-08)
// =========================================================================

// x-rerun-1-03: #[pure] refuses functions and core-trait impls reading dynamic module vals.
run!(
    x_rerun_1_03_pure_refuses_dynmod_val_in_eq,
    r#"{
        let st = mod d dynamic {
            sig { val strict: bool };
            source "let strict = false"
        };
        type T = Abstract<i64>;
        impl Eq for T { let eq = |a, b| !d::strict || a.0 == b.0 };
        (st, T(1) == T(2))
    }"#,
    refused("#[pure]: this function is not a pure function");
    FuseExpect::None;
    build_only
);

// c-analysis-07: #[sync] refuses callback calling an async trait method.
run!(
    c_analysis_07_sync_refuses_callback_calling_async_trait,
    r#"{
        trait Bad { val bad: fn(self) -> bool };
        impl Bad for i64 {
            let bad = |s| {
                let t = sys::time::timer(duration:1.ms, false);
                t ~ (s > 0)
            }
        };
        let cb = |x: i64| Bad::bad(x);
        #[sync] let f = |x: i64| core::filter(x, cb);
        f(1)
    }"#,
    refused("#[sync]: this function is async");
    FuseExpect::None;
    build_only
);

// c-analysis-07: uncalled #[pure] trait impl calling an async trait method is refused.
run!(
    c_analysis_07_uncalled_pure_trait_impl_calling_async_trait_refused,
    r#"{
        trait Bad { val bad: fn(self) -> i64 };
        impl Bad for i64 {
            let bad = |s| {
                let t = sys::time::timer(duration:1.ms, false);
                t ~ s
            }
        };
        trait Score { #[pure] val score: fn(self) -> i64 };
        impl Score for i64 { let score = |s| Bad::bad(s) };
        0
    }"#,
    refused("#[pure]: this function is not a pure function");
    FuseExpect::None;
    build_only
);

// c-analysis-03: #[pure] refuses core::all comparing reference places.
run!(
    c_analysis_03_pure_refuses_core_all_on_refs,
    r#"{
        type K = Abstract<&i64>;
        impl Eq for K {
            let eq = |x, y| select all(x.0, y.0) { _ => true }
        };
        let a = 1;
        K(&a) == K(&a)
    }"#,
    refused("#[pure]: this function is not a pure function");
    FuseExpect::None;
    build_only
);

// c-lambda-04: typedef-typed callback sleeps on select-arm deselect.
#[tokio::test]
async fn c_lambda_04_typedef_callback_sleeps_on_deselect() -> Result<()> {
    let src = literal!(
        r#"
        type Cb = fn(i64) -> i64;
        let mut step = 0;
        step <- select step < 6 { true => step + 1, false => never() };
        let mut out = 0;
        let cb: Cb = |_| seq step == 0 {
            until live(step) == 4;
            out <- 777;
            777
        };
        let r = select step {
            0 | 3 | 4 | 5 => array::map([1], cb)[0]$,
            _ => -1
        };
        (r, out)
        "#
    );
    for (mode, vals) in run_settled_all_modes(src).await? {
        assert_eq!(
            vals.last().map(ToString::to_string).as_deref(),
            Some("[i64:-1, i64:777]"),
            "{mode:?}: {vals:?}"
        );
    }
    Ok(())
}

// c-analysis-01: TypeCast running Cast hooks serializes against siblings under par.
run!(
    c_analysis_01_cast_hook_serializes_under_par,
    r#"{
        type Key = Abstract<i64>;
        let base = 3;
        let k = base * 10;
        let out = cast<i64>(Key(base))$;
        impl Cast for Key {
            let to_value = |a| a.0 + k;
            let from_value = |v| select v { i64 as n => Key(n + k), _ => error(`InvalidCast("bad")) }
        };
        out
    }"#,
    is(Value::I64(33))
);

// c-analysis-02: dynamic module capturing outer binding is marked escaping under par.
#[tokio::test]
async fn c_analysis_02_dynmod_escaping_serializes_under_par() -> Result<()> {
    let src = literal!(
        r#"
        let mut x = 0;
        let mut slot: [&i64, null] = null;
        let read_r = select slot { null as _ => -1, r => *r };
        let z = x + 1;
        let st = mod d dynamic {
            sig { use super::z; val get: fn(u: i64) -> &i64 };
            source "let get = |u| &z"
        };
        let loaded = select st { null as _ => 1, error as _ => never() };
        slot <- loaded ~ d::get(loaded);
        x <- select (loaded, x) { (1, n) if n < 3 => n + 1, _ => never() };
        (x, read_r)
        "#
    );
    for (mode, vals) in run_settled_all_modes(src).await? {
        assert_eq!(
            vals.last().map(ToString::to_string).as_deref(),
            Some("[i64:3, i64:4]"),
            "{mode:?}: {vals:?}"
        );
    }
    Ok(())
}

// c-analysis-05: formal parameter bind_reads propagates through seq.
run!(
    c_analysis_05_formal_bind_reads_in_seq,
    r#"{
        let mut x = 0;
        let go = 1;
        let run = |a: i64| seq go {
            x <- 42;
            a
        };
        run(x)
    }"#,
    is(Value::I64(42))
);

// x-xcr-data-nodes-06: lambda defaults evaluate in outer scope without shadowing by earlier params.
#[tokio::test]
async fn x_xcr_data_nodes_06_lambda_default_outer_write_visible_to_seqq() -> Result<()> {
    let src = literal!(
        r#"
        let clk = array::iter([0, 1, 2, 3, 4, 5, 6, 7]);
        let mut a = 0;
        let w1 = |#a = 1, #b = { a <- 99; 0 }, z: i64| z + a + b;
        let w2 = |#a = 1, #b = 0, z: i64| z + a + b;
        let fn_var = select clk { n if n < 4 => w1, _ => w2 };
        let res = seqq clk {
            let _ = fn_var(1);
            a
        };
        once(array::group(res, |n, _| n == 2))
        "#
    );
    for (mode, vals) in run_settled_all_modes(src).await? {
        assert_eq!(
            vals.last().map(ToString::to_string).as_deref(),
            Some("[i64:99, i64:99]"),
            "{mode:?}: {vals:?}"
        );
    }
    Ok(())
}

// c-analysis-06: seqq captures of dynamic module vals stay live across calls.
run!(
    c_analysis_06_seqq_dynmod_capture_live,
    r#"{
        let st = mod m dynamic {
            sig {
                val x: i64;
                val set: fn(v: i64) -> i64
            };
            source "let mut x = 0; let set = |v| { x <- v; v }"
        };
        let go = select st { null as _ => 1, error as _ => never() };
        seqq go {
            m::set(42);
            m::x
        }
    }"#,
    is(Value::I64(42))
);

// c-analysis-08: #[parallel] under #[serial] refused in both --check and build.
run!(
    c_analysis_08_parallel_under_serial_refused_in_check_and_build,
    r#"#[serial] {
        let a = 1 + 1;
        #[parallel] {
            let x = a + 1;
            let y = a + 2;
            x + y
        }
    }"#,
    refused("#[parallel] under #[serial]");
    FuseExpect::None
);

// =========================================================================
// Cluster C4: ForkRt (c-branch-03, c-branch-04)
// =========================================================================

// c-branch-04: ForkRt alias departure migrates readers without bogus RtOp::Late on outer.
#[tokio::test]
async fn c_branch_04_fork_alias_departure_no_bogus_late() -> Result<()> {
    let src = literal!(
        r#"
        let mut tick = 0;
        let mut wake_arm = true;
        let mut flag = 0;
        let mut p_inner: [&i64, null] = null;
        let mut p_outer: [&i64, null] = null;
        let mut r_outer: [&&i64, null] = null;

        let step = select tick {
            t@ 0 => { tick <- t ~ 1; t },
            t@ 1 => { tick <- t ~ 2; wake_arm <- t ~ false; t },
            t@ 2 => { tick <- t ~ 3; flag <- t ~ 1; t },
            t@ 3 => { tick <- t ~ 4; wake_arm <- t ~ true; t },
            t@ 4 => t,
            _ => never()
        };

        let src = select tick {
            t@ 0 => t ~ "let x = 1; let r = &x",
            t@ 3 => t ~ "let x = 2; let r = &x",
            _ => never()
        };

        let res = #[parallel] (
            {
                let w = select wake_arm {
                    true => {
                        let slot_y = select flag {
                            0 => p_inner$,
                            _ => p_outer$
                        };
                        r_outer <- once(slot_y) ~ &slot_y;
                        0
                    },
                    false => 0
                };
                let d = select r_outer {
                    null as _ => never(),
                    &&i64 as pp => **pp
                };
                let c = count(d);
                let st = mod m dynamic {
                    sig { val x: i64; val r: &i64 };
                    source src
                };
                p_inner <- once(m::r);
                p_outer <- once(m::x) ~ &m::x;
                (c, d, w)
            },
            1 + 2
        );

        (res.0, tick)
        "#
    );
    for (mode, vals) in run_settled_all_modes(src).await? {
        assert_eq!(
            vals.last().map(ToString::to_string).as_deref(),
            Some("[[i64:1, i64:2, i64:0], i64:4]"),
            "{mode:?}: {vals:?}"
        );
    }
    Ok(())
}

// c-branch-03: ForkRt::unref_var masks parent readers from each_reader.
#[tokio::test]
async fn c_branch_03_fork_unref_masks_parent_readers() -> Result<()> {
    let src = literal!(
        r#"
        let mut tick = 0;
        let other = 1;
        let mut wake_arm = true;
        let mut flag = 0;
        let mut p_late: [&i64, null] = null;
        let mut p_y: [&&i64, null] = null;
        let mut r_outer: [&&i64, null] = null;

        let step = select tick {
            t@ 0 => { tick <- t ~ 1; wake_arm <- t ~ false; t },
            t@ 1 => { tick <- t ~ 2; flag <- t ~ 1; t },
            t@ 2 => { wake_arm <- t ~ true; t },
            _ => never()
        };

        let res = #[parallel] (
            {
                let w = select wake_arm {
                    true => {
                        let slot_y = select flag {
                            0 => &other,
                            _ => p_late$
                        };
                        p_y <- once(slot_y) ~ &slot_y;
                        0
                    },
                    false => 0
                };
                let d = select r_outer {
                    null as _ => never(),
                    &&i64 as pp => **pp
                };
                let c = count(d);
                let late_x = select tick {
                    0 => 10,
                    1 => 20,
                    2 => 30,
                    _ => 30
                };
                let slot_x = &late_x;
                p_late <- once(late_x) ~ &late_x;
                r_outer <- select tick {
                    t@ 0 => t ~ &slot_x,
                    t@ 1 => t ~ p_y$,
                    _ => never()
                };
                (c, d, w)
            },
            1 + 2
        );

        res.0
        "#
    );
    for (mode, vals) in run_settled_all_modes(src).await? {
        assert_eq!(
            vals.last().map(ToString::to_string).as_deref(),
            Some("[i64:2, i64:30, i64:0]"),
            "{mode:?}: {vals:?}"
        );
    }
    Ok(())
}

// =========================================================================
// Cluster C5: lib, place, rep (c-lib-01, c-lib-02, c-bind-06, c-bind-04, t-rep-03)
// =========================================================================

// c-lib-01: same_param_types compares rtype and throws for return-poly recursion.
run!(
    c_lib_01_poly_rec_rtype_agrees_across_modes,
    r#"{
        use math;
        trait Rec {
            val rec_fn: fn<'a: Concrete + Number + Singleton>(self, n: i64) -> ['a, string];
        };
        impl Rec for i64 {
            let rec_fn = |self, n| select n {
                0 => math::one(),
                _ => {
                    let s: [f64, string] = Rec::rec_fn(self, n - 1);
                    select s {
                        f64 as x => select x == 1.0 { true => math::one(), false => "wrong" },
                        string as _ => "was_str"
                    }
                }
            }
        };
        let a: [i64, string] = Rec::rec_fn(0, 1);
        a
    }"#,
    is(Value::I64(1))
);

// c-lib-02: settle_input catches shadowed bindings captured by dynamic modules.
run!(
    c_lib_02_settle_input_catches_shadowed_dynmod_capture,
    r#"{
        let mk = |u| {
            let g = 'a: Concrete + NoError |x: [i64, 'a]| -> 'a str::parse("\"hello\"")$;
            g
        };
        let f = mk(0);
        let src = "let n: i64 = f(1); let res = n + 1";
        let st = mod d dynamic {
            sig {
                use core;
                use super::f;
                val res: i64
            };
            source src
        };
        let f = 0;
        (st, d::res)
    }"#,
    refused("must be known here");
    FuseExpect::None
);

run!(
    dec18c_unimported_dynmod_does_not_force_sibling_bottom_td_survival,
    r#"{
        let f = (|u: i64| |a: i64| queuefn)(0);
        let src = "let h = 1";
        let st = mod d dynamic {
            sig {
                use core;
                val h: i64
            };
            source src
        };
        select st {
            error as _ => -1,
            null => d::h
        }
    }"#,
    refused("must be a function here");
    FuseExpect::None
);

run!(
    dec18c_glob_imported_dynmod_still_refuses_sibling_bottom_td,
    r#"{
        let f = (|u: i64| |a: i64| queuefn)(0);
        let src = "let h = 1";
        let st = mod d dynamic {
            sig {
                use core;
                use super::*;
                val h: i64
            };
            source src
        };
        (st, d::h)
    }"#,
    refused("must be a function here");
    FuseExpect::None
);

// c-bind-06: writing through `&mut *r` over bottom sets the root binding directly.
run!(
    c_bind_06_bare_deref_write_over_never,
    r#"{
        let mut b: i64 = never();
        let r = &mut b;
        let s = &mut *r;
        *s <- 99;
        b
    }"#,
    is(Value::I64(99));
    FuseExpect::None
);

// c-bind-04: `&mut m{k}` requires Ordered keys, `&ro{k}` checks lookup_key_compared.
run!(
    c_bind_04_mut_map_place_refuses_unorderable_key,
    r#"{
        let mut m = { 1 => "a" };
        let f = |x: i64| x;
        let r = &mut m{f};
        *r <- "b";
        m
    }"#,
    refused("Ordered");
    FuseExpect::None
);

run!(
    c_bind_04_ro_map_place_refuses_incompatible_key,
    r#"{
        let ro: Map<i64, string> = { 1 => "a" };
        let bad_ro: &string = &ro{"oops"};
        *bad_ro
    }"#,
    refused("cannot compare i64 with string");
    FuseExpect::None
);

// t-rep-03: ref_targets preserves custom Ord when rebuilding Maps in ==, !=, all, uniq.
#[tokio::test]
async fn t_rep_03_map_ref_targets_preserves_custom_ord() -> Result<()> {
    let src = literal!(
        r#"
        type R = Abstract<i64>;
        impl Eq for R { let eq = |a, b| a.0 == b.0 };
        impl Ord for R {
            let cmp = |a, b| select a.0 < b.0 {
                true => `Greater,
                false => select a.0 > b.0 { true => `Less, false => `Equal }
            }
        };
        let rev1: Map<R, [i64, &i64]> = {R(1) => 10, R(2) => 20};
        let rev2: Map<R, i64> = {R(1) => 10, R(2) => 20};
        let rev3: Any = rev2;

        type W = Abstract<i64>;
        impl Eq for W { let eq = |a, b| a.0 % 10 == b.0 % 10 };
        impl Ord for W {
            let cmp = |a, b| select a.0 % 10 < b.0 % 10 {
                true => `Less,
                false => select a.0 % 10 > b.0 % 10 { true => `Greater, false => `Equal }
            }
        };
        let x = 7;
        let r = &x;
        let m1 = {W(1) => r, W(12) => r};
        let m2 = {W(11) => r, W(2) => r};
        let n1 = {W(1) => 7, W(12) => 7};
        let n2 = {W(11) => 7, W(2) => 7};
        let c_m = count(uniq(array::iter([m1, m2])));
        let c_n = count(uniq(array::iter([n1, n2])));
        (
            (rev1 == rev2, rev1 != rev2, rev1 == rev3, rev3 == rev2),
            (m1 == m2, n1 == n2, any(all(m1, m2) ~ true, false), any(all(n1, n2) ~ true, false), c_m, c_n)
        )
        "#
    );
    for (mode, vals) in run_settled_all_modes(src).await? {
        assert_eq!(
            vals.last().map(ToString::to_string).as_deref(),
            Some("[[true, false, true, true], [true, true, true, true, i64:1, i64:1]]"),
            "{mode:?}: {vals:?}"
        );
    }
    Ok(())
}

// =========================================================================
// Cluster C6: Collection MapQ/FoldQ (x-sleep-wake-07, x-prune-02, x-prune-01,
// x-stack-04, c-collection-03, c-collection-02, f-nodes-scalar-01)
// =========================================================================

// x-sleep-wake-07: PureRunner ignores dormant select-arm captures and passes prune audit.
#[tokio::test]
async fn x_sleep_wake_07_purerunner_dormant_arm_clean() -> Result<()> {
    let src = literal!(
        r#"
        let clk = array::iter(array::init(14, |i| i));
        let mut n = 0;
        n <- filter(clk, |c| c % 2 == 0) ~ (n + 1);
        let mut sel = 0;
        sel <- filter(clk, |c| c % 4 == 1) ~ (1 - sel);

        let z = 0;
        let mv = *once(select sel {
            0 => { let a = n * 10; &a },
            _ => &z
        });

        let m = array::map([1, 1], |x: i64| select x {
            1 => { let p: Result<i64, `ParseError(string)> = str::parse("[x]"); p$ },
            _ => mv
        });

        clk ~ (clk, m)
        "#
    );
    for (mode, vals) in run_settled_all_modes(src).await? {
        assert_eq!(
            vals.last().map(ToString::to_string).as_deref(),
            Some("[i64:13, [i64:1, i64:1]]"),
            "{mode:?}: {vals:?}"
        );
    }
    Ok(())
}

// x-prune-02: PureMap over abstract Eq does not fabricate MOVED or livelock.
#[tokio::test]
async fn x_prune_02_puremap_abstract_eq_no_livelock() -> Result<()> {
    let src = literal!(
        r#"{
        type K = Abstract<i64>;
        impl Eq for K { let eq = |a, b| a.0 == b.0 };
        let k1 = once(K(1));
        let xs = once([k1, K(2)]);
        let f = once(|x: K| x == k1);
        let mut cb: fn() -> Array<bool> = || [];
        let obs = cb();
        let eqs = array::map(xs, f);
        cb <- once(xs) ~ || eqs;
        obs
        }"#
    );
    for (mode, vals) in run_settled_all_modes(src).await? {
        assert_eq!(
            vals.last().map(ToString::to_string).as_deref(),
            Some("[true, false]"),
            "{mode:?}: {vals:?}"
        );
    }
    Ok(())
}

// x-prune-01: PureMap rejects ref-eq so per-element TargetWatch tracks moving place refs.
#[tokio::test]
async fn x_prune_01_puremap_ref_eq_tracks_moving_places() -> Result<()> {
    let src = literal!(
        r#"
        let mut n = 0;
        n <- select n { k if k < 6 => k + 1, _ => never() };
        let xs = [10, 20, 30];
        let i0 = uniq(select n { k if k < 3 => 0, _ => 2 });
        let i1 = 1;
        let r0 = once(&xs[i0]);
        let r1 = once(&xs[i1]);
        let target = once(&xs[2]);
        let refs = once([r0, r1]);
        let eqs = {
            let _ = 0;
            array::map(refs, |r| r == target)
        };
        select n { 5 => n ~ eqs, _ => never() }
        "#
    );
    for (mode, vals) in run_settled_all_modes(src).await? {
        assert_eq!(
            vals.last().map(ToString::to_string).as_deref(),
            Some("[true, false]"),
            "{mode:?}: {vals:?}"
        );
    }
    Ok(())
}

// x-stack-04: deep pure collection callback chain does not overflow stack.
#[tokio::test]
async fn x_stack_04_deep_pure_collection_walk_no_overflow() -> Result<()> {
    let mut src = LPooled::<String>::take();
    src.push_str("{\nlet g0 = |x: i64| never(x);\n");
    let pre: String = "never(".repeat(40);
    let suf: String = ")".repeat(40);
    for i in 1..=200 {
        writeln!(src, "let g{i} = |x: i64| {pre}g{}(x){suf};", i - 1).unwrap();
    }
    src.push_str("let r = array::map([1], |x| g200(x));\n1\n}\n");
    let src = ArcStr::from(src.as_str());
    let (ctx, mut rx) =
        fixture_runtime([], crate::TEST_REGISTER, Mode::Interp, |_| {}).await?;
    let compiled = ctx.rt.compile(src).await?;
    let id = compiled.exprs.last().unwrap().id;
    let v = next_update(&ctx.rt, &mut rx, id).await?;
    assert_eq!(v, Value::I64(1));
    ctx.shutdown().await;
    Ok(())
}

// c-collection-03: same-length ValueMap key replacement marks MOVED and rebuilds residents.
#[tokio::test]
async fn c_collection_03_map_same_len_key_swap_rebuilds_residents() -> Result<()> {
    let src = literal!(
        r#"
        let mut clk = 0;
        clk <- select clk { n if n < 5 => n + 1, _ => never() };
        let mut m = {"a" => 1};
        m <- select clk { 2 => {"b" => 2}, _ => never() };
        let r = map::map_kv(m, |_, _| {
            let mut s = 10;
            s <- select clk { 1 => 100, _ => never() };
            ("x", s)
        });
        let f = map::fold_kv(m, 0, |_, _, _| {
            let mut s = 10;
            s <- select clk { 1 => 100, _ => never() };
            s
        });
        (clk, r, f)
        "#
    );
    for (mode, vals) in run_settled_all_modes(src).await? {
        assert_eq!(
            vals.last().map(ToString::to_string).as_deref(),
            Some(r#"[i64:5, {"x" => i64:10}, i64:10]"#),
            "{mode:?}: {vals:?}"
        );
    }
    Ok(())
}

// c-collection-02: FoldQ shrinking quietly to empty with bottom init propagates MOVED.
#[tokio::test]
async fn c_collection_02_fold_empty_bottom_preserves_moved() -> Result<()> {
    let src = literal!(
        r#"
        let mut clk = 0;
        clk <- select clk { n if n < 8 => n + 1, _ => never() };
        let on_arm = select clk { 0 | 1 | 4 | 5 | 6 => true, _ => false };
        let mut xs = [10];
        xs <- select clk { 2 => [], _ => never() };
        let get_xs = once(select on_arm {
            true => {
                let v = xs;
                || v
            },
            false => || [99]
        });
        let f = array::fold(get_xs(), never(), |acc, x| x);
        let r = f + 1;
        select clk { 0 | 5 => r, _ => never() }
        "#
    );
    for (mode, vals) in run_settled_all_modes(src).await? {
        assert_eq!(vals, vec![Value::I64(11)], "{mode:?}: {vals:?}");
    }
    Ok(())
}

// f-nodes-scalar-01 (A5): recursive fold passes accumulator type (&self.typ) to emit_fold_kind.
run!(
    f_nodes_scalar_01_recursive_fold_uses_acc_type,
    r#"{
        type Tree = [`Leaf(string), `Node(Array<Tree>)];
        let rec g = |acc: [string, null], x: Tree| -> string select x {
            `Leaf(s) => s,
            `Node(xs) => select array::fold(xs, null, g) {
                string as s => s,
                null => "empty"
            }
        };
        (g(null, `Node([])), g(null, `Node([`Leaf("a")])))
    }"#,
    |v: Result<&Value>| matches!(v, Ok(v) if format_compact!("{v}") == r#"["empty", "a"]"#);
    FuseExpect::Jit
);

// =========================================================================
// Cluster C7: Core & Stdlib Builtins (x-sleep-wake-08, x-sleep-wake-06,
// x-node-contract-01, x-xcr-data-nodes-09, x-sleep-wake-11, x-sleep-wake-10,
// x-prune-03, x-sleep-wake-09, c-cost-misc-02, c-cost-misc-01)
// =========================================================================

// x-sleep-wake-08: bottom_of, Resident, Uniq, Invocation::Bottom, WrapperApply preserve MOVED.
#[tokio::test]
async fn x_sleep_wake_08_core_bottom_helpers_preserve_moved() -> Result<()> {
    let src = literal!(
        r#"
        let clk = array::iter(array::init(12, |i| i));
        let mut sel = 0;
        sel <- filter(clk, |c| c == 2) ~ 1;
        sel <- filter(clk, |c| c == 6) ~ 0;

        let mut flag = 0;
        flag <- filter(clk, |c| c == 4) ~ 1;

        let z = 0;
        let mv = *once(select sel {
            0 => { let a = select flag { 0 => 5, _ => never() }; &a },
            _ => &z
        });

        let u = uniq(mv);
        let c = count(mv);
        let t = take(#n: 5, mv);
        let f = filter(mv, |x| x > 0);
        let qf = queuefn(#clock: clk, |x: i64| x + 1);
        let q = qf(mv);

        let mut s_mv = 0; s_mv <- clk ~ (mv * 0 + s_mv + 1);
        let mut s_dir = 0; s_dir <- clk ~ (uniq(mv) * 0 + s_dir + 1);
        let mut s_u = 0; s_u <- clk ~ (u * 0 + s_u + 1);
        let mut s_c = 0; s_c <- clk ~ (c * 0 + s_c + 1);
        let mut s_t = 0; s_t <- clk ~ (t * 0 + s_t + 1);
        let mut s_f = 0; s_f <- clk ~ (f * 0 + s_f + 1);
        let mut s_q = 0; s_q <- clk ~ (q * 0 + s_q + 1);

        clk ~ [s_mv, s_dir, s_u, s_c, s_t, s_f, s_q]
        "#
    );
    for (mode, vals) in run_settled_all_modes(src).await? {
        assert_eq!(
            vals.last().map(ToString::to_string).as_deref(),
            Some("[i64:7, i64:7, i64:7, i64:7, i64:7, i64:7, i64:7]"),
            "{mode:?}: {vals:?}"
        );
    }
    Ok(())
}

// x-sleep-wake-06 (PrintCall::update half): both node-walk and JIT dbg track #dest bottom.
#[tokio::test]
async fn x_sleep_wake_06_printcall_dbg_dest_bottom_all_modes() -> Result<()> {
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

        let y = dbg(#dest: d, 42);
        let f = |dst: `Stderr| #[native] dbg(#dest: dst, 42);
        let y_jit = f(d);

        let mut s_dir = 0;
        s_dir <- clk ~ (dbg(#dest: d, 42) * 0 + s_dir + 1);
        let mut s_let = 0;
        s_let <- clk ~ (y * 0 + s_let + 1);
        let mut s_jit = 0;
        s_jit <- clk ~ (y_jit * 0 + s_jit + 1);

        clk ~ (clk, phase, s_dir, s_let, s_jit)
        "#
    );
    for (mode, vals) in run_settled_all_modes(src).await? {
        assert_eq!(
            vals.last().map(ToString::to_string).as_deref(),
            Some("[i64:9, i64:2, i64:5, i64:5, i64:5]"),
            "{mode:?}: {vals:?}"
        );
    }
    Ok(())
}

// x-node-contract-01: deleting a non-cancel-safe CachedArgsAsync (read_exact) reclaims bytes.
#[tokio::test]
async fn x_node_contract_01_fresh_delete_reclaims_read_exact_bytes() -> Result<()> {
    let src = literal!(
        r#"
        use sys::io::{Read, Write};
        let mut server: sys::tcp::TcpStream = never();
        let srv = sys::tcp::serve(#addr: "127.0.0.1:0", #handler: |c: sys::tcp::TcpStream| server <- c)?;
        let addr = sys::tcp::server_addr(srv);
        let client = sys::tcp::connect(addr)?;
        let w1 = Write::write_exact(server, buffer::from_string("hello"))?;
        let again = sys::time::timer(w1 ~ duration:80.ms, false)?;
        let mut k = 0;
        k <- again ~ 1;
        let later = sys::time::timer(again ~ duration:80.ms, false)?;
        let w2 = Write::write_exact(later ~ server, buffer::from_string("0123456789"))?;
        let got = fresh k { Read::read_exact(client, u64:10)? };
        select got { `Eof => "<eof>", b => buffer::to_string(b)? }
        "#
    );
    for mode in [Mode::Interp, Mode::Jit] {
        let (ctx, mut rx) =
            fixture_runtime([], crate::TEST_REGISTER, mode, |_| {}).await?;
        let compiled = ctx.rt.compile(src.clone()).await?;
        let id = compiled.exprs.last().unwrap().id;
        let v = next_update(&ctx.rt, &mut rx, id).await?;
        assert_eq!(v, Value::String(literal!("hello01234")), "{mode:?}");
        ctx.shutdown().await;
    }
    Ok(())
}

// x-xcr-data-nodes-09: AllEv normalizes each argument under its own type.
run!(
    x_xcr_data_nodes_09_all_asymmetric_ref_eq,
    r#"{
        let r = &1;
        let x: [&i64, Array<&i64>] = [r];
        let lr = any(all(r, x) ~ true, false);
        let rl = any(all(x, r) ~ true, false);
        (lr, rl)
    }"#,
    prints("[false, false]")
);

// x-sleep-wake-11: Filter and array::group go bottom when predicate f goes bottom.
#[tokio::test]
async fn x_sleep_wake_11_filter_and_group_predicate_bottom() -> Result<()> {
    let src = literal!(
        r#"
        let clk = array::iter(array::init(10, |i| i));
        let f_ok: fn(i64) -> bool = |x| x >= 0;
        let f: fn(i64) -> bool = select clk {
            c if c < 4 => f_ok,
            _ => never()
        };
        let flt = filter(clk, f);
        let mut out_log: Array<i64> = [];
        out_log <- flt ~ array::push(out_log, flt);

        let g_ok: fn(i64, i64) -> bool = |n, _| n == 2;
        let g: fn(i64, i64) -> bool = select clk {
            c if c < 4 => g_ok,
            _ => never()
        };
        let grp = array::group(clk, g);
        let mut grp_log: Array<Array<i64>> = [];
        grp_log <- grp ~ array::push(grp_log, grp);

        clk ~ (out_log, grp_log)
        "#
    );
    for (mode, vals) in run_settled_all_modes(src).await? {
        assert_eq!(
            vals.last().map(ToString::to_string).as_deref(),
            Some("[[i64:0, i64:1, i64:2, i64:3], [[i64:0, i64:1], [i64:2, i64:3]]]"),
            "{mode:?}: {vals:?}"
        );
    }
    Ok(())
}

// x-sleep-wake-10: Throttle and AfterIdle preserve held pre-sleep last_v on wake
// and Throttle never emits synchronously on the wake cycle.
#[tokio::test]
async fn x_sleep_wake_10_throttle_and_after_idle_preserve_held_on_wake() -> Result<()> {
    let src = literal!(
        r#"
        let t = sys::time::timer(duration:30.ms, true);
        let mut tick = 0;
        tick <- t ~ (tick + 1);

        let mut sel = 0;
        sel <- filter(tick, |k| k == 2) ~ 1;
        sel <- filter(tick, |k| k == 7) ~ 0;

        let mut x = 1;
        x <- filter(tick, |k| k == 1) ~ 2;
        x <- filter(tick, |k| k == 3) ~ 99;

        let mut th_fires = 0;
        let mut th_val = -1;
        let mut th_at_wake = -1;
        let mut ai_fires = 0;
        let mut ai_val = -1;
        let wake_edge = filter(sel, |s| s == 0 && tick == 7);

        let arm = select sel {
            0 => {
                let th = throttle(#rate: duration:150.ms, x);
                th_fires <- th ~ (th_fires + 1);
                th_val <- th;
                th_at_wake <- wake_edge ~ any(th, wake_edge ~ -2);
                let ai = sys::time::after_idle(duration:150.ms, x);
                ai_fires <- ai ~ (ai_fires + 1);
                ai_val <- ai;
                0
            },
            _ => -1
        };
        let _ = arm;

        select tick {
            k if k >= 14 && ai_val != -1 && th_at_wake != -1 => tick ~ (th_at_wake, th_val, ai_val),
            _ => never()
        }
        "#
    );
    for mode in [Mode::Interp, Mode::Jit] {
        let (ctx, mut rx) =
            fixture_runtime([], crate::TEST_REGISTER, mode, |_| {}).await?;
        let compiled = ctx.rt.compile(src.clone()).await?;
        let id = compiled.exprs.last().unwrap().id;
        let v = next_update(&ctx.rt, &mut rx, id).await?;
        assert_eq!(v.to_string(), "[i64:-2, i64:2, i64:2]", "{mode:?}");
        ctx.shutdown().await;
    }
    Ok(())
}

// x-prune-03: QueueFn subscribes to moving #count place reference cells.
#[tokio::test]
async fn x_prune_03_queuefn_tracks_moving_count_ref() -> Result<()> {
    let src = literal!(
        r#"
        let mut n = 0;
        n <- select n { k if k < 6 => k + 1, _ => never() };
        let mut counts = [99, 99];
        let mut idx = 0;
        idx <- select n { 2 => 1, _ => never() };
        let c = &mut counts[idx];
        let r = once(c);
        let clk: i64 = never();
        let qf = queuefn(#clock: clk, #count: r, |x: i64| -> i64 x + 1);
        let out = qf(select n { 1 => 10, 2 => 20, _ => never() });
        let _ = out;
        select n { 5 => n ~ counts, _ => never() }
        "#
    );
    for (mode, vals) in run_settled_all_modes(src).await? {
        assert_eq!(
            vals.last().map(ToString::to_string).as_deref(),
            Some("[i64:1, i64:1]"),
            "{mode:?}: {vals:?}"
        );
    }
    Ok(())
}

// x-sleep-wake-09: QueueFn does not spuriously fire on late arm entry.
#[tokio::test]
async fn x_sleep_wake_09_queuefn_late_arm_quiet() -> Result<()> {
    let src = literal!(
        r#"
        let clk = array::iter(array::init(8, |i| i));
        let mut sel = 1;
        sel <- filter(clk, |c| c == 2) ~ 0;

        let never_clk: i64 = never();
        let x = 100;
        let mut qf_fires = 0;
        let mut res_fires = 0;

        let arm = select sel {
            0 => {
                let qf = queuefn(#clock: never_clk, |a: i64| a + 1);
                qf_fires <- qf ~ (qf_fires + 1);
                let r = qf(x);
                res_fires <- r ~ (res_fires + 1);
                any(r, clk ~ -9)
            },
            _ => -1
        };

        clk ~ (arm, [qf_fires, res_fires])
        "#
    );
    for (mode, vals) in run_settled_all_modes(src).await? {
        assert_eq!(
            vals.last().map(ToString::to_string).as_deref(),
            Some("[i64:-9, [i64:0, i64:0]]"),
            "{mode:?}: {vals:?}"
        );
    }
    Ok(())
}

// c-cost-misc-02: Handler::set_fn picks up standing handlers on arm entry and moved handlers on wake.
#[tokio::test]
async fn c_cost_misc_02_handler_set_fn_standing_and_wake() -> Result<()> {
    let src = literal!(
        r#"
        use sys::tcp;
        use sys::time;

        let mut got_a: Array<string> = [];
        let mut got_b: Array<string> = [];

        let f_a = |conn: tcp::TcpStream| -> i64 {
            got_a <- conn ~ array::push(got_a, "A");
            never()
        };
        let f1 = |conn: tcp::TcpStream| -> i64 {
            got_b <- conn ~ array::push(got_b, "OLD");
            never()
        };
        let f2 = |conn: tcp::TcpStream| -> i64 {
            got_b <- conn ~ array::push(got_b, "NEW");
            never()
        };

        let mut start_a = false;
        start_a <- time::after_idle(duration:15.ms, true);
        let srv_a = select start_a {
            k@ true => tcp::serve(#addr: k ~ "127.0.0.1:0", #handler: f_a)$,
            false => never()
        };
        let addr_a = tcp::server_addr(srv_a);
        let c_a = tcp::connect(addr_a)$;

        let mut on_off = true;
        let mut h: fn(conn: tcp::TcpStream) -> i64 = f1;
        let srv_b = select on_off {
            k@ true => tcp::serve(#addr: k ~ "127.0.0.1:0", #handler: h)$,
            false => never()
        };
        let addr_b = tcp::server_addr(srv_b);

        let c_b1 = tcp::connect(once(addr_b))$;
        let s2 = time::after_idle(duration:20.ms, c_b1 ~ false);
        on_off <- s2;
        let s3 = time::after_idle(duration:20.ms, s2 ~ f2);
        h <- s3;
        let s4 = time::after_idle(duration:20.ms, s3 ~ true);
        on_off <- s4;
        let c_b2 = tcp::connect(time::after_idle(duration:20.ms, s4 ~ addr_b))$;

        let done = time::after_idle(duration:60.ms, (c_a, c_b2) ~ 0);
        done ~ (got_a, got_b)
        "#
    );
    for mode in [Mode::Interp, Mode::Jit] {
        let (ctx, mut rx) =
            fixture_runtime([], crate::TEST_REGISTER, mode, |_| {}).await?;
        let compiled = ctx.rt.compile(src.clone()).await?;
        let id = compiled.exprs.last().unwrap().id;
        let v = next_update(&ctx.rt, &mut rx, id).await?;
        assert_eq!(v.to_string(), r#"[["A"], ["OLD", "NEW"]]"#, "{mode:?}");
        ctx.shutdown().await;
    }
    Ok(())
}

// c-cost-misc-01: Handler runs mixed-generation requests serially without stale fork verdict.
#[tokio::test]
async fn c_cost_misc_01_handler_mixed_gen_no_stale_fork_verdict() -> Result<()> {
    let src = literal!(
        r#"
        use sys::tcp;
        use sys::time;

        let mut shared_ref: [&i64, null] = null;
        let mut tick = 0;
        let mut mismatches = 0;

        let rec burn = |n: i64, acc: i64| -> i64
            #[serial]
            select n {
                0 => acc,
                k => burn(k - 1, acc + k)
            };

        let f1 = |conn: tcp::TcpStream| -> i64 {
            let _ = (conn, burn(20, tick));
            never()
        };

        let f2 = |conn: tcp::TcpStream| -> i64 {
            let is_first = select shared_ref { null => true, _ => false };
            let role = once(conn ~ is_first);
            let _ = burn(20, tick);
            let local = tick + 1;
            let r = &local;
            shared_ref <- select role { true => r, false => never() };
            let seen = select shared_ref {
                null => 0,
                p => *p
            };
            let bad = select role {
                false => select tick > 0 {
                    true => seen != tick + 1,
                    false => false
                },
                true => false
            };
            mismatches <- select bad { true => tick ~ (mismatches + 1), false => never() };
            never()
        };

        let mut h: fn(conn: tcp::TcpStream) -> i64 = f1;
        let srv = tcp::serve(#addr: "127.0.0.1:0", #handler: h)$;
        let addr = tcp::server_addr(srv);

        let clk = time::timer(duration:15.ms, true);
        tick <- on clk { select tick < 10 { true => tick + 1, false => never() } };

        let c1 = tcp::connect(addr)$;
        let c2 = tcp::connect(addr)$;
        h <- select tick { 2 => f2, _ => never() };
        let c3 = tcp::connect(select tick { 4 => addr, _ => never() })$;
        let c4 = tcp::connect(select tick { 6 => addr, _ => never() })$;
        let _ = (c1, c2, c3, c4);

        let done = select tick >= 10 { true => true, false => never() };
        time::after_idle(duration:30.ms, done ~ 0) ~ (tick, mismatches)
        "#
    );
    for mode in [Mode::Par, Mode::JitPar] {
        let (ctx, mut rx) =
            fixture_runtime([], crate::TEST_REGISTER, mode, |_| {}).await?;
        let compiled = ctx.rt.compile(src.clone()).await?;
        let id = compiled.exprs.last().unwrap().id;
        let v = next_update(&ctx.rt, &mut rx, id).await?;
        assert_eq!(v.to_string(), "[i64:10, i64:0]", "{mode:?}");
        ctx.shutdown().await;
    }
    Ok(())
}

run!(
    c_lib_03_same_boundary_seqguard_poller,
    r#"{
      use array;
      let mut tick = 0;
      tick <- select tick { n if n < 8 => n + 1, _ => never() };
      let trig = select tick { 1 => 1, _ => never() };
      let f = |_: i64| {
        catch(err) err;
        array::map([1, 2, 3], |v| {
          let r: [i64, Error<`Bad(i64)>] = error(`Bad(v));
          r?
        });
        0
      };
      let a = seq trig {
        let pair = (
          seq { 42 },
          f(0)
        );
        pair.0
      };
      a
    }"#,
    is(Value::I64(42))
);
