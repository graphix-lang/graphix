//! Callable parking and reuse equivalence, eviction, batching, and capture tests.

use crate::TEST_REGISTER;
use anyhow::{Context, Result, bail};
use arcstr::{ArcStr, literal};
use compact_str::format_compact;
use enumflags2::BitFlags;
use graphix_compiler::{
    BindId, CFlag, Scope,
    expr::{ExprId, ModPath},
    rt::{
        Callable, GXEvent, GXHandle,
        debug::{Client, Debugger, proto::Command},
    },
};
use graphix_package_core::testing::{self, TestCtx};
use netidx::publisher::Value;
use netidx_value::ValArray;
use parking_lot::Mutex;
use poolshark::{global::GPooled, local::LPooled};
use std::{fmt::Write as _, sync::Arc};
use tokio::sync::{mpsc, oneshot};

#[derive(Clone, Copy)]
enum ParkExpect {
    /// Parks in both fused and `--no-fusion` modes.
    Both,
    /// Parks when fused; falls back cleanly to fresh compile when unfused.
    FusedOnly,
    /// Excluded by the allowlist in both modes (must still match fresh compile).
    Never,
    /// Fails to compile in both modes (refusal must match).
    Refused,
}

struct Case {
    name: &'static str,
    src: &'static str,
    park: ParkExpect,
    wait_sources: bool,
}

const fn case(name: &'static str, src: &'static str, park: ParkExpect) -> Case {
    Case { name, src, park, wait_sources: false }
}

const CASES: &[Case] = &[
    // 29 cases ported from the prototype evaluation harness
    case("write", "|c: i64| on c { out <- c + g }", ParkExpect::Both),
    case(
        "let_mut",
        "|c: i64| { let mut n = 0; on c { n <- n + 1 }; n }",
        ParkExpect::Both,
    ),
    case(
        "let_mut_never",
        "|c: i64| { let mut m = never(); m <- c; m }",
        ParkExpect::Both,
    ),
    case("count", "|c: i64| count(c)", ParkExpect::Both),
    case("uniq", "|c: i64| uniq(c / 10)", ParkExpect::Both),
    case("take", "|c: i64| take(#n: 2, c)", ParkExpect::Both),
    case("skip", "|c: i64| skip(#n: 2, c)", ParkExpect::Both),
    case(
        "hold",
        "|c: i64| hold(#clock: c, select c { 1 => 1, _ => never() })",
        ParkExpect::Both,
    ),
    case(
        "hold_refused",
        "|c: i64| hold(select c { 1 => 1, _ => never() })",
        ParkExpect::Refused,
    ),
    case("once", "|c: i64| once(c)", ParkExpect::Both),
    case("map_slots", "|c: i64| array::map([1, 2], |x| count(c ~ x))", ParkExpect::Never),
    case(
        "map_grow",
        "|c: i64| array::map(array::init(c, |i| i), |x| count(c ~ x))",
        ParkExpect::Never,
    ),
    case(
        "fold",
        "|c: i64| array::fold([1, 2], 0, |acc, x| acc + x + count(c))",
        ParkExpect::Never,
    ),
    case(
        "select_state",
        "|c: i64| select c { t@ 1 => count(t), n => count(n) + 100 }",
        ParkExpect::Both,
    ),
    case(
        "nested_let_mut",
        "|c: i64| select c { 9 => 0, n => { let mut k = 0; on n { k <- k + n }; k } }",
        ParkExpect::Both,
    ),
    case(
        "recursive",
        "|c: i64| { let rec f = |n: i64| select n { 0 => count(c), m => f(m - 1) }; f(2) }",
        ParkExpect::Never,
    ),
    case("bank", "|c: i64| c ~ late", ParkExpect::Both),
    case("bank_on", "|c: i64| c ~! late", ParkExpect::Both),
    case("level", "|c: i64| g + 1", ParkExpect::Both),
    case("constant", "|c: i64| 7", ParkExpect::Both),
    case("const_write", "|c: i64| { out <- 99; c }", ParkExpect::Both),
    case("any", "|c: i64| any(c, g)", ParkExpect::Both),
    case("seqq", "|c: i64| seqq c { let a = c + 1; a * 2 }", ParkExpect::Never),
    case("seq_state", "|c: i64| seq c { let a = count(c); a + g }", ParkExpect::Never),
    case("fresh", "|c: i64| fresh c { count(c) }", ParkExpect::Never),
    case(
        "catch",
        "|c: i64| { catch(e) out <- e ~ -1; error(c ~ `X)? }",
        ParkExpect::Never,
    ),
    // CR claude for claude: [test-gap/medium] This case fails the gate under load: it did
    // in the review's `cargo xtest` of this branch merged with main, and in 8 of 17 runs
    // with six copies of this binary side by side. Its 10 ms timer races the calls, so the
    // tick lands under one call or the next ("g=20>i64:1" against "call(1)>i64:1"). A body
    // with a timer never parks, so the case only compares two fresh compiles. Keep the
    // refusal in `allowlist_accepts_and_rejects_expected_forms` and drop the case, or wait
    // for the tick before each next act.
    //
    // Two things around it: the test stops at the first case that differs, so a flake
    // here hides every case after it (collect them and fail at the end); and `Refused`
    // says "fails to compile in both modes", which this body does not, yet the
    // `(Ok, Ok, expect)` arm passes it. (reuse-02)
    case(
        "timer_refused",
        "|c: i64| count(sys::time::timer(c ~ duration:10.ms, 3)$)",
        ParkExpect::Refused,
    ),
    case("default_refused", "|#d = count(g), c: i64| (c, d)", ParkExpect::Refused),
    case("default", "|#d: i64 = count(g), c: i64| (c, d)", ParkExpect::Both),
    case(
        "inner_fn",
        "|c: i64| { let f = |x: i64| { let mut s = 0; on x { s <- s + x }; s }; f(c) }",
        ParkExpect::Never,
    ),
    case(
        "queue",
        "|c: i64| { let mut done = 0; let q = queue(#clock: done, c); q }",
        ParkExpect::Never,
    ),
    // Expanded coverage: Sirius patterns, fast builtins, stream/collection/fallback edges
    case("connect_deref", "|c: i64| on c { *out_ref <- c + g; c }", ParkExpect::Both),
    case("map_named_fn", "|c: i64| array::map([c, g], bump)", ParkExpect::Both),
    case("fold_named_fn", "|c: i64| array::fold([c, g], 0, add2)", ParkExpect::Both),
    case(
        "array_find",
        "|c: i64| on c { *out_ref <- opt::or_default(array::find([1, 2, 12], |x| x >= c), -1); c }",
        ParkExpect::FusedOnly,
    ),
    case(
        "math_round_floor",
        "|c: i64| (math::round(cast<f64>(c)$ + 0.4), math::floor(cast<f64>(c)$ + 0.9))",
        ParkExpect::Both,
    ),
    case(
        "qop_ignore",
        "|c: i64| select c > 1 { true => c, false => null }$",
        ParkExpect::Both,
    ),
    case(
        "let_mut_capture_init",
        "|c: i64| { let mut acc = g; on c { acc <- acc + c }; acc }",
        ParkExpect::Both,
    ),
    case("cached_fast_builtin", "|c: i64| str::len(\"[c]-[g]\")", ParkExpect::Both),
    case(
        "filter_err",
        "|c: i64| filter_err(select c == 1 { true => error(`Bad), false => c })",
        ParkExpect::Both,
    ),
    case(
        "select_guard_capture",
        "|c: i64| select c { n if n + g > 20 => count(n), n => n }",
        ParkExpect::Both,
    ),
    case(
        "byref_deref_fallback",
        "|c: i64| { let mut loc = c + g; let r = &mut loc; *r }",
        ParkExpect::Never,
    ),
    case("filter_fallback", "|c: i64| filter(c, |x| x > 1)", ParkExpect::Never),
    case(
        "press_cb_unclicked",
        "select dyn_cb { null as _ => null, f => |c: i64| on c { select c { 99 => f(null), _ => null } } }",
        ParkExpect::Both,
    ),
    case(
        "press_cb_clicked",
        "select dyn_cb { null as _ => null, f => |c: i64| on c { select c { 1 => f(null), _ => null } } }",
        ParkExpect::Never,
    ),
    case("dynamic_unbound_arg_ran", "|c: i64| bot_fn(c)", ParkExpect::Never),
    Case {
        name: "timer_once",
        src: "|c: i64| count(sys::time::timer(c ~ duration:5.ms, false)$)",
        park: ParkExpect::Never,
        wait_sources: true,
    },
];

async fn start_rt(
    disable_fusion: bool,
    callable_reuse: bool,
) -> Result<(TestCtx, mpsc::Receiver<GPooled<Vec<GXEvent>>>)> {
    let (tx, rx) = mpsc::channel(1000);
    let mut flags = BitFlags::empty();
    if disable_fusion {
        flags |= CFlag::FusionDisabled;
    }
    let cfg = testing::config(tx, TEST_REGISTER, vec![], move |ctx| {
        ctx.control.set_callable_reuse(callable_reuse);
    })?
    .flags(flags);
    let ctx = TestCtx::start(cfg).await?;
    Ok((ctx, rx))
}

async fn lookup_val(gx: &GXHandle, name: &str) -> Result<Value> {
    let env = gx.get_env().await?;
    let r = gx.compile_ref_by_name(&env, &Scope::root(), &ModPath::from([name])).await?;
    r.last.clone().with_context(|| format!("{name} has no value"))
}

async fn lookup_bind(gx: &GXHandle, name: &str) -> Result<BindId> {
    let env = gx.get_env().await?;
    Ok(env
        .lookup_bind(&ModPath::root(), &ModPath::from([name]))?
        .with_context(|| format!("missing bind {name}"))?
        .1
        .id)
}

async fn parked_count(gx: &GXHandle) -> Result<usize> {
    gx.with_ctx(|ctx| ctx.rt.parked_roots_len()).await
}

async fn settle(gx: &GXHandle, wait_sources: bool) -> Result<()> {
    gx.wait_idle().await?;
    if wait_sources {
        gx.wait_settled().await?;
        gx.wait_idle().await?;
    }
    Ok(())
}

async fn drain_events(
    gx: &GXHandle,
    rx: &mut mpsc::Receiver<GPooled<Vec<GXEvent>>>,
    wait_sources: bool,
) -> Result<LPooled<Vec<(ExprId, Value)>>> {
    let mut out: LPooled<Vec<(ExprId, Value)>> = LPooled::take();
    let idle = settle(gx, wait_sources);
    tokio::pin!(idle);
    loop {
        tokio::select! {
            r = &mut idle => {
                r?;
                while let Ok(mut b) = rx.try_recv() {
                    for e in b.drain(..) {
                        if let GXEvent::Updated(id, v) = e {
                            out.push((id, v));
                        }
                    }
                }
                return Ok(out);
            }
            Some(mut b) = rx.recv() => {
                for e in b.drain(..) {
                    if let GXEvent::Updated(id, v) = e {
                        out.push((id, v));
                    }
                }
            }
        }
    }
}

async fn run_case(
    c: &Case,
    disable_fusion: bool,
    callable_reuse: bool,
) -> Result<(Result<String>, usize)> {
    let (ctx, mut rx) = start_rt(disable_fusion, callable_reuse).await?;
    let gx = ctx.rt.clone();
    let seen: Arc<Mutex<Vec<(ExprId, Value)>>> = Arc::default();
    let (flush_tx, mut flush_rx) = mpsc::channel::<oneshot::Sender<()>>(1);
    let drain = tokio::spawn({
        let seen = seen.clone();
        async move {
            loop {
                tokio::select! {
                    biased;
                    ev = rx.recv() => {
                        let Some(mut b) = ev else { break };
                        let mut s = seen.lock();
                        for e in b.drain(..) {
                            if let GXEvent::Updated(id, v) = e {
                                s.push((id, v));
                            }
                        }
                    }
                    ack = flush_rx.recv() => {
                        let Some(ack) = ack else { break };
                        let mut s = seen.lock();
                        while let Ok(mut b) = rx.try_recv() {
                            for e in b.drain(..) {
                                if let GXEvent::Updated(id, v) = e {
                                    s.push((id, v));
                                }
                            }
                        }
                        let _ = ack.send(());
                    }
                }
            }
        }
    });
    let flush = || {
        let flush_tx = flush_tx.clone();
        async move {
            let (tx, rx) = oneshot::channel();
            let _ = flush_tx.send(tx).await;
            let _ = rx.await;
        }
    };
    let g = gx.compile(literal!("let mut g: i64 = 10")).await?;
    let l = gx.compile(literal!("let mut late: i64 = never()")).await?;
    let o = gx.compile(literal!("let mut out: i64 = 0")).await?;
    let oref = gx.compile(literal!("let out_ref: &mut i64 = &mut out")).await?;
    let bump = gx.compile(literal!("let bump = |x: i64| x + 1")).await?;
    let add2 = gx.compile(literal!("let add2 = |acc: i64, x: i64| acc + x")).await?;
    let dyn_cb = gx
        .compile(literal!(
            "let dyn_cb: [fn(null) -> null, null] = |u: null| on u { *out_ref <- out + g; null }"
        ))
        .await?;
    let bot_fn = gx.compile(literal!("let mut bot_fn: fn(i64) -> i64 = never()")).await?;
    let outr = gx.compile(literal!("out")).await?;
    let out_id = outr.exprs.last().context("no out expr")?.id;
    let compiled_fn = gx.compile(ArcStr::from(c.src)).await;
    let f = match compiled_fn {
        Ok(f) => f,
        Err(e) => {
            drop((g, l, o, oref, bump, add2, dyn_cb, bot_fn, outr));
            ctx.shutdown().await;
            drain.abort();
            return Ok((Err(e), 0));
        }
    };
    let fid = f.exprs.last().context("no fn expr")?.id;
    settle(&gx, false).await?;
    flush().await;
    let cb = seen
        .lock()
        .iter()
        .rev()
        .find(|(i, _)| *i == fid)
        .map(|(_, v)| v.clone())
        .context("no callback value")?;
    let mut transcript: LPooled<String> = LPooled::take();
    let mut max_parked = 0usize;
    let mut keep = vec![g, l, o, oref, bump, add2, dyn_cb, bot_fn, outr, f];
    for round in 0..3 {
        seen.lock().clear();
        let callable: Callable = match gx.compile_callable(cb.clone()).await {
            Ok(c) => c,
            Err(e) => {
                drop(keep);
                ctx.shutdown().await;
                drain.abort();
                return Ok((Err(e), max_parked));
            }
        };
        let note = |t: &mut String, what: &str, expr: ExprId| {
            let mut s = seen.lock();
            let mut parts: LPooled<Vec<compact_str::CompactString>> = LPooled::take();
            for (i, v) in s.drain(..) {
                if i == expr {
                    parts.push(format_compact!("{v}"));
                } else if i == out_id {
                    parts.push(format_compact!("out={v}"));
                }
            }
            let _ = write!(t, " {what}>{}", parts.join(","));
        };
        settle(&gx, c.wait_sources).await?;
        flush().await;
        note(&mut transcript, &format_compact!("| mount{round}"), callable.expr);
        for a in [1i64, 2, 1, 12] {
            callable.call(ValArray::from_iter_exact([Value::I64(a)].into_iter())).await?;
            settle(&gx, c.wait_sources).await?;
            flush().await;
            note(&mut transcript, &format_compact!("call({a})"), callable.expr);
        }
        if round == 0 {
            keep.push(gx.compile(literal!("g <- 20")).await?);
            settle(&gx, c.wait_sources).await?;
            flush().await;
            note(&mut transcript, "g=20", callable.expr);
        }
        let expr = callable.expr;
        drop(callable);
        settle(&gx, c.wait_sources).await?;
        max_parked = max_parked.max(parked_count(&gx).await?);
        if round == 1 {
            keep.push(gx.compile(literal!("late <- 5")).await?);
            keep.push(gx.compile(literal!("g <- 30")).await?);
            settle(&gx, c.wait_sources).await?;
        }
        flush().await;
        note(&mut transcript, "unmounted", expr);
    }
    let out = transcript.to_string();
    drop(keep);
    gx.wait_idle().await?;
    let leftover = parked_count(&gx).await?;
    ctx.shutdown().await;
    drain.abort();
    if leftover != 0 {
        bail!("case `{}` left {leftover} parked roots after dropping program", c.name);
    }
    Ok((Ok(out), max_parked))
}

/// All 29 prototype cases plus expanded Sirius/stream/collection/fallback cases
/// must produce identical transcripts with `callable_reuse = false` vs `true`,
/// under both fused and `--no-fusion` execution.
// CR claude for claude: [test-gap/medium] Most of the steps that restart a revived callable
// can be undone and nothing notices. Each of these was undone alone, and this file, the
// `rt::` unit tests, 300 programs of `callable-soak` (seed 7201) and about a hundred more
// bodies all still passed:
// - `MapQ::update` and `FoldQ::update`: dropping the slots at a birth;
// - the kernel node: the reset of `resident`, and `!born` in its wake flag;
// - `Ref::update`: the phantom where a reborn read misses;
// - `GXLambda::reborn`: putting the arguments at phantom, and `first_dispatch`;
// - `CachedArgs::reset` in the cached builtins' `reborn`, and the reset in `Any::update`;
// - `delete_callable`: the `late.retain`, and `forget_writes` of the arguments.
// The same runs do notice the arguments' values left standing (159 of 300 programs), the
// pending call sets kept, and `notify_inner` reaching a parked root. So for each step above
// either write the body that needs it, or show that something else already does its work and
// delete it. `wake_readers_and_notify_skip_parked_roots` also passes with the skip in
// `wake_readers` undone, so its name claims more than it checks. (reuse-03)
#[tokio::test(flavor = "multi_thread", worker_threads = 4)]
async fn callable_reuse_matches_fresh_compile_transcripts() -> Result<()> {
    for disable_fusion in [false, true] {
        let mode = if disable_fusion { "no-fusion" } else { "fused" };
        for c in CASES {
            let (fresh, fresh_parked) = run_case(c, disable_fusion, false).await?;
            let (reused, reused_parked) = run_case(c, disable_fusion, true).await?;
            assert_eq!(fresh_parked, 0, "{}/{mode}: parked with reuse=false", c.name);
            match (fresh, reused, c.park) {
                (Err(_), Err(_), ParkExpect::Refused) => {}
                (Ok(f), Ok(r), expect) => {
                    assert_eq!(
                        f, r,
                        "case `{}` ({mode}) transcript diverged:\n  fresh:  {f}\n  reused: {r}",
                        c.name
                    );
                    let want_park = match expect {
                        ParkExpect::Both => true,
                        ParkExpect::FusedOnly => !disable_fusion,
                        ParkExpect::Never | ParkExpect::Refused => false,
                    };
                    if want_park {
                        assert!(
                            reused_parked >= 1,
                            "case `{}` ({mode}) should have parked, max_parked={reused_parked}",
                            c.name
                        );
                    } else {
                        assert_eq!(
                            reused_parked, 0,
                            "case `{}` ({mode}) should not park, max_parked={reused_parked}",
                            c.name
                        );
                    }
                }
                (f, r, _) => {
                    bail!(
                        "case `{}` ({mode}) compile outcome mismatch: fresh={f:?}, reused={r:?}",
                        c.name
                    );
                }
            }
        }
    }
    Ok(())
}

/// Shrinking an `array::map` or `list::map` collection deletes dropped slots'
/// lambdas (`Lambda::delete`) and evicts their parked callables while keeping
/// surviving slots reusable.
#[tokio::test(flavor = "multi_thread")]
async fn list_and_array_shrink_evicts_parked_callables() -> Result<()> {
    for (kind, init_src, shrink1, shrink0) in [
        (
            "array",
            literal!(
                "let mut xs = [1, 2, 3];\n\
                 let fns = array::map(xs, |x| |c: i64| c + x);"
            ),
            Value::Array(ValArray::from_iter_exact([Value::I64(1)].into_iter())),
            Value::Array(ValArray::from_iter_exact(std::iter::empty())),
        ),
        (
            "list",
            literal!(
                "let mut xs = [<1, 2, 3>];\n\
                 let fns = list::to_array(list::map(xs, |x| |c: i64| c + x));"
            ),
            // list::nil / cons via Graphix update below
            Value::Null,
            Value::Null,
        ),
    ] {
        let (ctx, mut rx) = start_rt(false, true).await?;
        let gx = ctx.rt.clone();
        drain_events(&gx, &mut rx, false).await?;
        let base_store = gx.env_stats().await?.store_len;
        let m = gx.compile(init_src).await?;
        drain_events(&gx, &mut rx, false).await?;
        let fns_val = lookup_val(&gx, "fns").await?;
        let Value::Array(lambdas) = fns_val else {
            bail!("{kind}: expected array of lambdas, got {fns_val}");
        };
        assert_eq!(lambdas.len(), 3, "{kind}: expected 3 slot lambdas");

        // Compile, call, and drop one callable per slot -> 3 parked entries.
        let mut live = Vec::with_capacity(3);
        for lv in lambdas.iter() {
            let c = gx.compile_callable(lv.clone()).await?;
            c.call(ValArray::from_iter_exact([Value::I64(10)].into_iter())).await?;
            live.push(c);
        }
        drain_events(&gx, &mut rx, false).await?;
        drop(live);
        drain_events(&gx, &mut rx, false).await?;
        assert_eq!(parked_count(&gx).await?, 3, "{kind}: expected 3 parked callables");

        // Shrink collection from 3 elements to 1 -> 2 evicted, 1 surviving.
        let keep1 = if kind == "array" {
            let xs_id = lookup_bind(&gx, "xs").await?;
            gx.set(xs_id, shrink1)?;
            None
        } else {
            Some(gx.compile(literal!("xs <- [<1>]")).await?)
        };
        drain_events(&gx, &mut rx, false).await?;
        assert_eq!(
            parked_count(&gx).await?,
            1,
            "{kind}: shrinking 3 -> 1 must evict 2 parked callables"
        );

        // Surviving slot's parked callable still revives and computes 10 + 1 = 11.
        let survivor = gx.compile_callable(lambdas[0].clone()).await?;
        assert_eq!(parked_count(&gx).await?, 0, "{kind}: surviving slot must revive");
        drain_events(&gx, &mut rx, false).await?;
        survivor
            .call_answered(ValArray::from_iter_exact([Value::I64(10)].into_iter()))?;
        let evs = drain_events(&gx, &mut rx, false).await?;
        let ans =
            evs.iter().find_map(|(id, v)| (*id == survivor.answer).then_some(v.clone()));
        assert_eq!(ans, Some(Value::I64(11)), "{kind}: revived survivor answer");
        drop(survivor);
        drain_events(&gx, &mut rx, false).await?;
        assert_eq!(parked_count(&gx).await?, 1);

        // Shrink to empty -> last parked callable evicted too.
        let keep0 = if kind == "array" {
            let xs_id = lookup_bind(&gx, "xs").await?;
            gx.set(xs_id, shrink0)?;
            None
        } else {
            Some(gx.compile(literal!("xs <- [<>]")).await?)
        };
        drain_events(&gx, &mut rx, false).await?;
        assert_eq!(
            parked_count(&gx).await?,
            0,
            "{kind}: shrinking to empty must evict every parked callable"
        );

        drop((lambdas, keep1, keep0, m));
        drain_events(&gx, &mut rx, false).await?;
        assert_eq!(gx.env_stats().await?.store_len, base_store, "{kind}: store leak");
        ctx.shutdown().await;
    }
    Ok(())
}

/// Reloading a dynamic module retires its old load (`Module::retire`), evicting
/// parked callables defined in the retired load.
#[tokio::test(flavor = "multi_thread")]
async fn dynamic_module_reload_evicts_parked_callables() -> Result<()> {
    let (ctx, mut rx) = start_rt(false, true).await?;
    let gx = ctx.rt.clone();
    drain_events(&gx, &mut rx, false).await?;
    let base_store = gx.env_stats().await?.store_len;
    let m = gx
        .compile(literal!(
            "let mut src: string = \"let handler = |c: i64| c + 1\";\n\
             let status = mod dm dynamic {\n\
                 sig { val handler: fn(i64) -> i64 };\n\
                 source src\n\
             };\n\
             let cur = dm::handler;"
        ))
        .await?;
    drain_events(&gx, &mut rx, false).await?;
    let src_id = lookup_bind(&gx, "src").await?;

    // Mount, call, and park v1 handler.
    let f1 = lookup_val(&gx, "cur").await?;
    let c1 = gx.compile_callable(f1).await?;
    drain_events(&gx, &mut rx, false).await?;
    c1.call_answered(ValArray::from_iter_exact([Value::I64(10)].into_iter()))?;
    let evs = drain_events(&gx, &mut rx, false).await?;
    let ans1 = evs.iter().find_map(|(id, v)| (*id == c1.answer).then_some(v.clone()));
    assert_eq!(ans1, Some(Value::I64(11)));
    drop(c1);
    drain_events(&gx, &mut rx, false).await?;
    assert_eq!(parked_count(&gx).await?, 1);

    // Reload dynamic module -> Module::retire evicts v1's parked callable.
    gx.set(src_id, Value::String(literal!("let handler = |c: i64| c + 100")))?;
    drain_events(&gx, &mut rx, false).await?;
    assert_eq!(
        parked_count(&gx).await?,
        0,
        "dynamic module reload must evict parked callables from the retired load"
    );

    // Mount, call, and park v2 handler.
    let f2 = lookup_val(&gx, "cur").await?;
    let c2 = gx.compile_callable(f2).await?;
    drain_events(&gx, &mut rx, false).await?;
    c2.call_answered(ValArray::from_iter_exact([Value::I64(10)].into_iter()))?;
    let evs = drain_events(&gx, &mut rx, false).await?;
    let ans2 = evs.iter().find_map(|(id, v)| (*id == c2.answer).then_some(v.clone()));
    assert_eq!(ans2, Some(Value::I64(110)));
    drop(c2);
    drain_events(&gx, &mut rx, false).await?;
    assert_eq!(parked_count(&gx).await?, 1);

    drop(m);
    drain_events(&gx, &mut rx, false).await?;
    assert_eq!(parked_count(&gx).await?, 0);
    assert_eq!(gx.env_stats().await?.store_len, base_store);
    ctx.shutdown().await;
    Ok(())
}

/// Same-batch `c1.call_answered`, `drop(c1)`, and `compile_callable` (held
/// under debugger pause so no cycle runs between them) must answer
/// `Value::Null` on `c1.answer`, emit nothing on `c1.expr`, mint
/// `c2.expr != c1.expr` and `c2.answer != c1.answer`, and deliver `c2`'s own
/// answer cleanly.
#[tokio::test(flavor = "multi_thread")]
async fn same_batch_drop_and_recompile_with_pending_answered_call() -> Result<()> {
    for disable_fusion in [false, true] {
        for callable_reuse in [false, true] {
            let (ctx, mut rx) = start_rt(disable_fusion, callable_reuse).await?;
            let gx = ctx.rt.clone();
            let _m = gx.compile(literal!("let f = |c: i64| c + 10;")).await?;
            drain_events(&gx, &mut rx, false).await?;
            let fv = lookup_val(&gx, "f").await?;

            let c1 = gx.compile_callable(fv.clone()).await?;
            let (c1_expr, c1_ans) = (c1.expr, c1.answer);
            drain_events(&gx, &mut rx, false).await?;

            // Pause the runtime so call, drop, and recompile execute before any cycle runs.
            let (ours, theirs) = tokio::io::duplex(1 << 16);
            let dbg = Debugger::new(gx.clone());
            let served = tokio::spawn(async move { dbg.serve(theirs).await });
            let mut client = Client::connect(ours).await?;
            client.request(Command::Pause).await?;

            c1.call_answered(ValArray::from_iter_exact([Value::I64(1)].into_iter()))?;
            drop(c1);
            let c2 = gx.compile_callable(fv).await?;
            let (c2_expr, c2_ans) = (c2.expr, c2.answer);
            c2.call_answered(ValArray::from_iter_exact([Value::I64(2)].into_iter()))?;

            client.request(Command::Continue).await?;
            drop(client);
            served.await??;

            assert_ne!(
                c1_expr, c2_expr,
                "revived callable must mint a fresh public ExprId"
            );
            assert_ne!(
                c1_ans, c2_ans,
                "revived callable must mint a fresh answer ExprId"
            );

            let evs = drain_events(&gx, &mut rx, false).await?;
            let ans1 =
                evs.iter().find_map(|(id, v)| (*id == c1_ans).then_some(v.clone()));
            let ans2 =
                evs.iter().find_map(|(id, v)| (*id == c2_ans).then_some(v.clone()));
            let expr1_fired = evs.iter().any(|(id, _)| *id == c1_expr);
            let expr2_val =
                evs.iter().find_map(|(id, v)| (*id == c2_expr).then_some(v.clone()));

            assert_eq!(
                ans1,
                Some(Value::Null),
                "fusion_disabled={disable_fusion} reuse={callable_reuse}: c1 must answer Null"
            );
            assert_eq!(
                ans2,
                Some(Value::I64(12)),
                "fusion_disabled={disable_fusion} reuse={callable_reuse}: c2 must answer 12"
            );
            assert!(
                !expr1_fired,
                "fusion_disabled={disable_fusion} reuse={callable_reuse}: c1.expr fired"
            );
            assert_eq!(expr2_val, Some(Value::I64(12)));

            drop(c2);
            ctx.shutdown().await;
        }
    }
    Ok(())
}

/// Mutating standing captures while a callable is parked must not schedule the
/// parked root (`wake_readers` / `notify_set`), and reviving the callable must
/// observe the latest standing value under `View::Birth` identically to a fresh
/// compile.
#[tokio::test(flavor = "multi_thread")]
async fn standing_capture_updates_while_parked() -> Result<()> {
    async fn run_one(disable_fusion: bool, callable_reuse: bool) -> Result<Vec<Value>> {
        let (ctx, mut rx) = start_rt(disable_fusion, callable_reuse).await?;
        let gx = ctx.rt.clone();
        let _m = gx
            .compile(literal!(
                "let mut g: i64 = 10;\n\
                 let f_any = |c: i64| any(c, g);\n\
                 let f_lvl = |c: i64| g + 1;\n\
                 let f_acc = |c: i64| { let mut n = 0; on c { n <- n + c + g }; n };"
            ))
            .await?;
        drain_events(&gx, &mut rx, false).await?;
        let g_id = lookup_bind(&gx, "g").await?;
        let f_any = lookup_val(&gx, "f_any").await?;
        let f_lvl = lookup_val(&gx, "f_lvl").await?;
        let f_acc = lookup_val(&gx, "f_acc").await?;

        // Mount all three, call them with 5, then drop (parks all 3 when reuse=true).
        let a1 = gx.compile_callable(f_any.clone()).await?;
        let l1 = gx.compile_callable(f_lvl.clone()).await?;
        let k1 = gx.compile_callable(f_acc.clone()).await?;
        let dropped_ids = [a1.expr, l1.expr, k1.expr];
        drain_events(&gx, &mut rx, false).await?;
        let five = ValArray::from_iter_exact([Value::I64(5)].into_iter());
        a1.call(five.clone()).await?;
        l1.call(five.clone()).await?;
        k1.call(five).await?;
        drain_events(&gx, &mut rx, false).await?;
        drop((a1, l1, k1));
        drain_events(&gx, &mut rx, false).await?;
        assert_eq!(parked_count(&gx).await?, if callable_reuse { 3 } else { 0 });

        // Update standing capture twice while parked: must not schedule or fire parked roots.
        gx.set(g_id, Value::I64(20))?;
        let evs1 = drain_events(&gx, &mut rx, false).await?;
        gx.set(g_id, Value::I64(30))?;
        let evs2 = drain_events(&gx, &mut rx, false).await?;
        for (id, v) in evs1.iter().chain(evs2.iter()) {
            if dropped_ids.contains(id) {
                bail!("parked callable emitted {v} on capture change");
            }
        }
        if callable_reuse {
            let any_live = gx.with_ctx(move |ctx| ctx.rt.has_live_reader(&g_id)).await?;
            assert!(
                !any_live,
                "g should have no live readers when only parked callables capture it"
            );
        }

        // Revive all three under View::Birth: must observe g=30, reset n=0, and not replay 5.
        let a2 = gx.compile_callable(f_any).await?;
        let l2 = gx.compile_callable(f_lvl).await?;
        let k2 = gx.compile_callable(f_acc).await?;
        let birth = drain_events(&gx, &mut rx, false).await?;
        let mut out = Vec::new();
        for id in [a2.expr, l2.expr, k2.expr] {
            for (eid, v) in birth.iter() {
                if *eid == id {
                    out.push(v.clone());
                }
            }
        }
        k2.call(ValArray::from_iter_exact([Value::I64(4)].into_iter())).await?;
        let call = drain_events(&gx, &mut rx, false).await?;
        for (eid, v) in call.iter() {
            if *eid == k2.expr {
                out.push(v.clone());
            }
        }
        drop((a2, l2, k2));
        ctx.shutdown().await;
        Ok(out)
    }

    for disable_fusion in [false, true] {
        let fresh = run_one(disable_fusion, false).await?;
        let reused = run_one(disable_fusion, true).await?;
        assert_eq!(
            fresh, reused,
            "standing capture revival diverged (fusion_disabled={disable_fusion})"
        );
        // Birth: f_any -> 30, f_lvl -> 31, f_acc -> 0; then k2(4) -> 34.
        assert_eq!(
            reused,
            vec![Value::I64(30), Value::I64(31), Value::I64(0), Value::I64(34)]
        );
    }
    Ok(())
}

/// Sirius `press_cb`-style closures capturing a dynamic `f` called only in an
/// untaken `select` arm park when unclicked (virgin `Callee::DynamicUnbound`),
/// revive identically to a fresh compile even when the revived mount clicks
/// into `f(null)` (including bottom-returning `f` and stateful/ref-using `f`),
/// and cleanly fall back to non-parked (`Callee::DynamicBound`) once clicked.
#[tokio::test(flavor = "multi_thread")]
async fn press_cb_dynamic_unbound_parks_until_clicked_and_matches_fresh() -> Result<()> {
    async fn run_one(disable_fusion: bool, callable_reuse: bool) -> Result<Vec<Value>> {
        let (ctx, mut rx) = start_rt(disable_fusion, callable_reuse).await?;
        let gx = ctx.rt.clone();
        drain_events(&gx, &mut rx, false).await?;
        let base_store = gx.env_stats().await?.store_len;
        let m = gx
            .compile(literal!(
                "let mut g: i64 = 10;\n\
                 let mut out: i64 = 0;\n\
                 let out_ref: &mut i64 = &mut out;\n\
                 let on_press_val: [fn(null) -> i64, null] = |u: null| on u {\n\
                     let mut loc = g;\n\
                     let r = &mut loc;\n\
                     *out_ref <- out + *r;\n\
                     *r + out\n\
                 };\n\
                 let on_press_bot: [fn(null) -> i64, null] = |_: null| never();\n\
                 let press_val = select on_press_val {\n\
                     null as _ => null,\n\
                     f => |btn: i64| on btn {\n\
                         select btn { 1 => f(null), _ => 0 }\n\
                     }\n\
                 };\n\
                 let press_bot = select on_press_bot {\n\
                     null as _ => null,\n\
                     f => |btn: i64| on btn {\n\
                         select btn { 1 => any(1, f(null)), _ => 0 }\n\
                     }\n\
                 };"
            ))
            .await?;
        drain_events(&gx, &mut rx, false).await?;
        let g_id = lookup_bind(&gx, "g").await?;
        let out_id = lookup_bind(&gx, "out").await?;
        let fv_val = lookup_val(&gx, "press_val").await?;
        let fv_bot = lookup_val(&gx, "press_bot").await?;

        // Mount 0: click only the non-f arm (`btn = 2`), then drop -> both park.
        let v0 = gx.compile_callable(fv_val.clone()).await?;
        let b0 = gx.compile_callable(fv_bot.clone()).await?;
        drain_events(&gx, &mut rx, false).await?;
        let two = ValArray::from_iter_exact([Value::I64(2)].into_iter());
        v0.call(two.clone()).await?;
        b0.call(two).await?;
        drain_events(&gx, &mut rx, false).await?;
        drop((v0, b0));
        drain_events(&gx, &mut rx, false).await?;
        assert_eq!(
            parked_count(&gx).await?,
            if callable_reuse { 2 } else { 0 },
            "unclicked press_cb closures must park (fusion_disabled={disable_fusion})"
        );

        // Mutate standing capture while parked.
        gx.set(g_id, Value::I64(25))?;
        drain_events(&gx, &mut rx, false).await?;

        // Mount 1: revive both, now click `btn = 1` so `f(null)` dynamically binds and runs.
        let v1 = gx.compile_callable(fv_val).await?;
        let b1 = gx.compile_callable(fv_bot).await?;
        assert_eq!(parked_count(&gx).await?, 0);
        drain_events(&gx, &mut rx, false).await?;
        let mut transcript = Vec::new();
        for btn in [1i64, 2, 1] {
            let arg = ValArray::from_iter_exact([Value::I64(btn)].into_iter());
            v1.call(arg.clone()).await?;
            b1.call(arg).await?;
            let evs = drain_events(&gx, &mut rx, false).await?;
            for (id, v) in evs.iter() {
                if *id == v1.expr || *id == b1.expr {
                    transcript.push(v.clone());
                }
            }
        }
        transcript.push(
            gx.with_ctx(move |c| c.rt.store_value(c.rt.var_of(out_id)))
                .await?
                .unwrap_or(Value::Null),
        );

        // Drop after clicking: both are now `DynamicBound` and must not park.
        drop((v1, b1));
        drain_events(&gx, &mut rx, false).await?;
        assert_eq!(
            parked_count(&gx).await?,
            0,
            "clicked press_cb closures (`DynamicBound`) must not park"
        );

        drop(m);
        drain_events(&gx, &mut rx, false).await?;
        assert_eq!(gx.env_stats().await?.store_len, base_store);
        ctx.shutdown().await;
        Ok(transcript)
    }

    for disable_fusion in [false, true] {
        let fresh = run_one(disable_fusion, false).await?;
        let reused = run_one(disable_fusion, true).await?;
        assert_eq!(
            fresh, reused,
            "press_cb revival diverged from fresh compile (fusion_disabled={disable_fusion})"
        );
    }
    Ok(())
}
