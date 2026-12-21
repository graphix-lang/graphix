// Regression pins for Wave 2 Track B (31 CRs + c-error-op-03 + t-fntyp-05 + 5 cross-track seams).

use anyhow::Result;
use arcstr::ArcStr;
use graphix_package_core::{
    run,
    testing::{
        Collect, FuseExpect, Mode, fixture_runtime, prints, refused, updates_until,
    },
};

// =========================================================================
// Cluster 1: Pre-Compile AST Walkers (t-seq-05, x-xcr-data-nodes-06, c-bind-02)
// =========================================================================

run!(
    t_seq_05_unguarded_rec_in_on_refused,
    r#"{
        let trig = never();
        let rec f = |x: i64| on trig { f(x) };
        f(1)
    }"#,
    refused("outside every `select` arm");
    FuseExpect::None
);

run!(
    t_seq_05_unguarded_rec_in_fresh_refused,
    r#"{
        let trig = never();
        let rec f = |x: i64| fresh trig { f(x) };
        f(1)
    }"#,
    refused("outside every `select` arm");
    FuseExpect::None
);

run!(
    t_seq_05_fresh_bind_shadowing_rec_allowed,
    r#"{
        let trig = 1;
        let rec f = |x: i64| fresh let f = trig { f + x };
        f(2)
    }"#,
    prints("i64:3");
    FuseExpect::None
);

run!(
    x_xcr_data_nodes_06_rec_default_shadowed_by_earlier_param_refused,
    r#"{
        let rec f = |#f = 0, #b = f(0), z: i64| f + b + z;
        f(1)
    }"#,
    refused("outside every `select` arm");
    FuseExpect::None
);

run!(
    c_bind_02_formal_written_under_nested_glob_keeps_wide_type,
    r#"{
        let f = |x: [i64, string]| {
            let u = { use str::*; x <- "hello"; 0 };
            x == 1
        };
        let apply = |h: fn(x: i64) -> bool| h(1);
        array::group(apply(f), |n, _| n == 2)
    }"#,
    refused("function parameters are immutable");
    FuseExpect::None
);

run!(
    c_bind_02_formal_written_via_mut_live_keeps_wide_type,
    r#"{
        let f = |x: [i64, string]| {
            let s = seq once(1) {
                let r = &mut live(x);
                *r <- "hello";
                0
            };
            let _ = s;
            x == 1
        };
        let apply = |h: fn(x: i64) -> bool| h(1);
        array::group(apply(f), |n, _| n == 2)
    }"#,
    refused("function parameters are immutable");
    FuseExpect::None
);

// =========================================================================
// Cluster 2: Let-Polymorphism, Destructuring Aliases & HolderReads
// (c-bind-03, c-bind-01, c-bind-10)
// =========================================================================

run!(
    c_bind_03_destructuring_newly_written_sibling_checks_singleton_refused,
    refused("cannot compute with"),
    "/test.gx" => r#"
        let mut (f, k) = (|x, y| x + y, |z| z);
        use self::f as g;
        let r = &mut g;
        let result = (f(1, 1.5), k(1), k("s"))
    "#;
    FuseExpect::None
);

run!(
    c_bind_01_destructuring_alias_is_not_bottom_refused,
    r#"{
        let (f, g) = (|x| x, |y| y);
        let h = f;
        let bad: i64 = h;
        bad + 1
    }"#,
    refused("does not contain");
    FuseExpect::None
);

run!(
    c_bind_01_destructuring_alias_stays_polymorphic,
    r#"{
        let (f, g) = (|x| x, |y| y);
        let h = f;
        (h(1), h("ok"), g(true))
    }"#,
    prints(r#"[i64:1, "ok", true]"#);
    FuseExpect::None
);

run!(
    c_bind_10_holder_reads_suspended_in_struct_lambdas,
    r#"{
        let h = {
            a: |xs: Array<i64>| array::map(xs, uniq),
            b: |ys: Array<string>| array::map(ys, uniq)
        };
        let r: Array<i64> = h.a([1, 2]);
        (r, h.b(["a", "b"]))
    }"#,
    prints(r#"[[i64:1, i64:2], ["a", "b"]]"#);
    FuseExpect::None
);

run!(
    c_bind_10_holder_reads_declared_tvar_lambda_in_literal,
    r#"{
        let s = |x| x;
        let h = { id: 'a: Any |y: 'a| -> Array<'a> array::map([y], s) };
        (h.id(1), h.id("z"))
    }"#,
    refused("a type variable ('a) on an unnamed lambda cannot be generalized");
    FuseExpect::None
);

// =========================================================================
// Cluster 3 & 6: Catch Scoping, Sealed Handlers, Seq Aborts, Type::App & Leaks
// (x-typecheck-bounds-02, c-error-op-06, c-error-op-07, c-callsite-06,
//  c-error-op-03, x-leaks-01, x-leaks-04)
// =========================================================================

run!(
    x_typecheck_bounds_02_catch_resolves_block_local_typedef,
    r#"{
        type E = Error<ErrChain<`Boom>>;
        let mut out = "none";
        catch(e: E) out <- e ~ "[e.0.error]";
        let r: Result<i64, `Boom> = error(`Boom);
        let _ = r?;
        array::group(out, |n, _| n == 2)
    }"#,
    prints(r#"["none", "`Boom"]"#)
);

run!(
    x_typecheck_bounds_02_catch_trait_as_type_refused,
    r#"{
        trait T { val m: fn(self) -> i64 };
        catch(e: T) e;
        0
    }"#,
    refused("used as a type");
    FuseExpect::None
);

run!(
    c_callsite_06_sealed_catch_in_unannotated_fn_param,
    r#"{
        let r_param = |h| {
            catch(e: Error<Any>) e?;
            h(0)
        };
        r_param(|x| x + 1)
    }"#,
    prints("i64:1")
);

run!(
    c_error_op_07_union_annotated_catch_two_qop_sites,
    r#"{
        let mut out = never();
        {
            catch(e: [Error<ErrChain<`A>>, Error<ErrChain<`B>>]) out <- e.0.error;
            let a: Result<i64, `A> = error(`A);
            let b: Result<i64, `B> = error(`B);
            let _ = a?;
            b?
        };
        array::group(out, |n, _| n == 2)
    }"#,
    prints(r#"["A", "B"]"#)
);

run!(
    c_error_op_06_seq_abort_suppresses_draining_try_jump,
    r#"{
        let trig = 1;
        let mut c = 0;
        c <- select c { n if n < 10 => n + 1, _ => never() };
        let ab = select c { 3 => true, _ => never() };
        let e1: [i64, Error<`E1>] = select c { 2 => error(`E1), _ => never() };
        let e2: [i64, Error<`E2>] = select c { 2 => error(`E2), _ => never() };
        let mut with_ran = 0;
        let mut out = 0;
        let helper = |a: [i64, Error<`E1>], b: [i64, Error<`E2>]| {
            catch(e) select e.0.error { `E2 => e?, _ => never() };
            let _ = a?;
            let _ = b?;
            never()
        };
        let s = seq trig; abort(ab) {
            try {
                let _ = helper(live(e1), live(e2));
                1
            } with(e) {
                with_ran <- with_ran + 1;
                2
            }
        };
        out <- s;
        select c { 10 => (with_ran, out), _ => never() }
    }"#,
    prints("[i64:0, i64:0]")
);

run!(
    c_error_op_03_filled_type_app_error_constructor_stripped,
    r#"{
        trait Id {
            val id: fn(self<'a>) -> self<'a>
        };
        type ErrBox<'e> = Error<'e>;
        impl Id for ErrBox<'_> {
            let id = |x: ErrBox<'a>| x
        };
        let mut got = "none";
        {
            catch(e) got <- e ~ "[e.0.error]";
            let f = |n: i64| #[native] (n + 1);
            let run = 'c: Id |x: 'c<`A>| Id::id(x);
            let b: ErrBox<`A> = error(`A);
            let r = run(b);
            let x: i64 = r?;
            f(x)
        };
        array::group(got, |n, _| n == 2)
    }"#,
    prints(r#"["none", "`A"]"#)
);

run!(
    x_leaks_01_escaped_closure_capturing_catch_binder_survives_delete,
    r#"{
        let mut n = 0;
        n <- select n < 6 { true => n + 1, false => never() };
        let mut saved: fn(i64) -> string = |_| "init";
        let xs = array::init(n % 2, |i| i + n);
        let ys = array::map(xs, |x| {
            catch(e) saved <- e ~ |_| "[e.0.error]";
            let r: Result<i64, `Boom(i64)> = error(`Boom(x));
            r?
        });
        let out = saved(n);
        let _ = ys;
        select n { 6 => out, _ => never() }
    }"#,
    prints(r#""`Boom(5)""#)
);

#[tokio::test]
async fn x_leaks_04_escaped_closure_fused_after_delete_reclaims_jit_defs() -> Result<()> {
    async fn run_rounds(rounds: usize) -> Result<usize> {
        let (ctx, mut rx) =
            fixture_runtime([], crate::TEST_REGISTER, Mode::Jit, |_| {}).await?;
        let _saved =
            ctx.rt.compile(ArcStr::from("let mut saved: fn(i64) -> i64 = |x| x")).await?;
        for i in 0..rounds {
            let producer = ctx
                .rt
                .compile(ArcStr::from(format!(
                    "{{ let f = |y: i64| y * 2 + {i}; let g = |x: i64| f(x) + f(x + 1); saved <- g; 0 }}"
                )))
                .await?;
            let pid = producer.exprs.last().unwrap().id;
            let _ = updates_until(&ctx.rt, &mut rx, pid, Collect::Settled).await?;
            drop(producer);
            let call = ctx.rt.compile(ArcStr::from(format!("saved({i})"))).await?;
            let cid = call.exprs.last().unwrap().id;
            let vals = updates_until(&ctx.rt, &mut rx, cid, Collect::Settled).await?;
            assert!(!vals.is_empty());
            drop(call);
        }
        let reset = ctx.rt.compile(ArcStr::from("saved <- |x| x")).await?;
        let rid = reset.exprs.last().unwrap().id;
        let _ = updates_until(&ctx.rt, &mut rx, rid, Collect::Settled).await?;
        drop(reset);
        let stats = ctx.rt.fusion_stats().await?;
        ctx.shutdown().await;
        Ok(stats.retained)
    }
    let r5 = run_rounds(5).await?;
    let r25 = run_rounds(25).await?;
    assert!(
        r25 <= r5 + 2,
        "escaped closure JIT retained count grew across rounds: 5->{r5}, 25->{r25}"
    );
    Ok(())
}

// =========================================================================
// Cluster 4: Labeled Defaults & Constructor-Trait Defaults
// (c-callsite-02, c-callsite-08, x-rerun-2-02, c-data-map-02, c-node-mod-02,
//  nc-02, t-fntyp-05)
// =========================================================================

run!(
    c_callsite_02_default_select_inside_seq_step_keeps_lexical_semantics,
    r#"{
        let mut flag = false;
        let mut tick = 0;
        tick <- select tick { k if k < 4 => k + 1, _ => never() };
        flag <- select tick { 2 => true, _ => never() };
        let mut caught = 0;
        let f = |#d: i64 = select flag { false => 0, true => error(`E)? }, y: i64| d + y;
        let _ = {
            catch(e) caught <- e ~ (caught + 1);
            seq once(tick) {
                (f(1), select live(tick) { 4 => 0, _ => never() })
            }
        };
        select tick { 4 => caught, _ => never() }
    }"#,
    prints("i64:0")
);

run!(
    c_callsite_08_dyn_mod_omitted_default_sees_load_private_impl,
    r#"{
        trait Show {
            val show: fn(self) -> i64
        };
        let mk_default = 'a: Show |#f: fn(x: 'a) -> i64 = |x| Show::show(x), y: 'a| -> fn(x: 'a) -> i64 f;
        let mk_body = 'a: Show |y: 'a| -> fn(x: 'a) -> i64 |x| Show::show(x);
        let _ = mod d dynamic {
            sig {
                use super::{Show, mk_default, mk_body};
                type W;
                val w: W;
                val cb_default: fn(x: W) -> i64;
                val cb_body: fn(x: W) -> i64
            };
            source "
                type W = Abstract<i64>;
                impl Show for W { let show = |w| w.0 + 1 };
                let w = W(41);
                let cb_default = mk_default(w);
                let cb_body = mk_body(w)
            "
        };
        (d::cb_body(d::w), d::cb_default(d::w))
    }"#,
    prints("[i64:42, i64:42]");
    FuseExpect::None
);

run!(
    c_callsite_08_dyn_mod_omitted_default_closure_retires_on_reload,
    r#"{
        let mk_default = |#f: fn(x: i64) -> i64 = |x| x + 1, y: i64| -> fn(x: i64) -> i64 f;
        let mut saved_def: [fn(x: i64) -> i64, null] = null;
        let mut step = 0;
        step <- select step < 6 { true => step + 1, false => never() };
        let mut src = "let cb_def = mk_default(1)";
        src <- select step { 2 => "let cb_def = mk_default(2)", _ => never() };
        let _ = mod d dynamic {
            sig {
                use super::mk_default;
                val cb_def: fn(x: i64) -> i64
            };
            source src
        };
        saved_def <- once(d::cb_def);
        let tick = select step { 1 => 1, 5 => 2, _ => never() };
        let mut seen = 0;
        let r_def = saved_def$(tick);
        seen <- r_def ~ seen + 1;
        select step { 6 => seen, _ => never() }
    }"#,
    prints("i64:1")
);

run!(
    x_rerun_2_02_fresh_root_labeled_default_static_and_dynamic,
    r#"{
        let k = 1;
        let f = |#v: i64 = fresh k { 20 }, y: i64| v + y;
        let mk = |z: i64| |#v: i64 = fresh k { z }, y: i64| v + y;
        let g = select k { 1 => mk(10), _ => mk(20) };
        (f(2), g(2))
    }"#,
    prints("[i64:22, i64:12]")
);

run!(
    c_data_map_02_native_in_labeled_default_compiles,
    r#"{
        let f = |#d = #[native] (1 + 2), x: i64| x + d;
        let g = |x: i64| x;
        let h = select true { true => f, false => g };
        h(2)
    }"#,
    prints("i64:5");
    FuseExpect::None
);

run!(
    c_data_map_02_native_in_collection_callback_default,
    r#"{
        let f = |#d = #[native] (1 + 2), x: i64| x + d;
        array::map([1, 2], |x| f(x))
    }"#,
    prints("[i64:4, i64:5]")
);

run!(
    c_node_mod_02_judge_default_instantiates_generic_scheme_refused,
    r#"{
        let g = |#d: fn(x: i64, y: f64) -> i64 = |x, y| { let _ = x + y; 0 }, z: i64| d(z, 1.5);
        g(1)
    }"#,
    refused("cannot compute with");
    FuseExpect::None
);

run!(
    nc_02_ctor_trait_generic_caller_impl_default_refused,
    r#"{
        trait T { val m: fn(?#w: 'z, self<'a>, y: 'z) -> 'z };
        impl T for Array<'_> {
            let m = |#w: 'z = 1, xs, y: 'z| select true { true => w, false => y }
        };
        let call_it = |c: T<'a>, y: 'z| T::m(c, y);
        str::len(call_it([1], "q"))
    }"#,
    refused("trait methods do not support defaulted labels");
    FuseExpect::None
);

// =========================================================================
// Cluster 5: Static Resolution, Fn-Params, Deferral, Capture Identity & Fusion
// (x-on-fresh-01, x-xcr-fusion-core-02, c-callsite-04, c-callsite-03,
//  c-lambda-02, c-callsite-07, c-lambda-03)
// =========================================================================

run!(
    x_on_fresh_01_sampled_lambda_argument_respects_clock,
    r#"{
        let mut step = 0;
        step <- select step { n if n < 10 => n + 1, _ => never() };
        let mut k = never<i64>();
        k <- select step { 2 | 5 | 8 => step, _ => never() };
        let reg = |f: fn(x: i64) -> i64| f(1);
        let direct = reg(k ~! |x: i64| x + 1);
        let g = k ~! |x: i64| x + 1;
        let named = reg(g);
        let block = on k { reg(|x: i64| x + 1) };
        let mut nd = 0;
        nd <- direct ~ nd + 1;
        let mut nn = 0;
        nn <- named ~ nn + 1;
        let mut nb = 0;
        nb <- block ~ nb + 1;
        select step { 10 => (nd, nn, nb), _ => never() }
    }"#,
    prints("[i64:3, i64:3, i64:3]")
);

run!(
    x_xcr_fusion_core_02_hof_collection_slot_fuses_native,
    r#"{
        let hof = |ys: Array<i64>, g: fn(i64) -> i64| array::map(ys, |v| {
            let _ = count(v);
            #[native] (g(v) * 10)
        });
        hof([1, 2], |y| y + 1)
    }"#,
    prints("[i64:20, i64:30]")
);

run!(
    c_callsite_04_deferred_collection_checks_ref_captured_fn_param,
    r#"{
        let f = |g: fn(i64) -> i64, arr: Array<i64>| {
            let h = |x: i64| g(x);
            #[native] array::map(arr, h)
        };
        let dyn_f = select true { true => f, false => f };
        dyn_f(|x| x + 1, [1, 2, 3])
    }"#,
    prints("[i64:2, i64:3, i64:4]");
    FuseExpect::None
);

run!(
    c_callsite_03_deferred_collection_analyzes_let_rec_callback,
    r#"{
        let f = |arr: Array<i64>| #[native] array::map(arr, |n| {
            let rec go = |k: i64, acc: i64| -> i64 select k {
                0 => acc,
                _ => go(k - 1, acc + k)
            };
            go(n, 0)
        });
        let dyn_f = select true { true => f, false => f };
        dyn_f([5, 10])
    }"#,
    prints("[i64:15, i64:55]");
    FuseExpect::None
);

run!(
    c_lambda_02_fn_arg_identity_distinguishes_captured_callbacks,
    r#"{
        let mut x = 0;
        let h = |n: i64, cb: fn(k: i64) -> i64| cb(n);
        let mk = |n: i64, f: fn(k: i64) -> i64| {
            let g = |k: i64| f(k);
            h(n, g)
        };
        let r = &mut x;
        let a = mk(1, |k| mk(0, |y| { *r <- 10; y }) + k);
        let b = *r;
        array::group((a, b, x), |n, _| n == 2)
    }"#,
    prints("[[i64:1, i64:0, i64:0], [i64:1, i64:10, i64:10]]");
    FuseExpect::None
);

run!(
    c_lambda_02_wrapper_recursion_hits_depth_cap_cleanly,
    r#"{
        let rec loop = |n: i64, f: fn(i64) -> i64| -> i64 select n {
            0 => f(0),
            _ => loop(n - 1, |x: i64| f(x) + 1)
        };
        loop(4, |x: i64| x)
    }"#,
    prints("i64:4")
);

run!(
    c_callsite_07_fuse_recurses_into_fnode_curried_call,
    r#"{
        let make_adder = |a: i64| {
            let k = #[native] (a + 1);
            |b: i64| k + b
        };
        make_adder(10)(5)
    }"#,
    prints("i64:16")
);

run!(
    c_lambda_03_three_level_nested_closure_captured_fn_param_sleeps_arm,
    r#"{
        let mut step = 0;
        step <- select step < 6 { true => step + 1, false => never() };
        let mut out = 0;
        let outer = || {
            let mid = |g: fn(x: i64) -> i64| {
                let inner = |x: i64| g(x);
                select step {
                    0 | 3 | 4 | 5 => inner(1),
                    _ => -1
                }
            };
            mid(|_| seq step == 0 {
                until live(step) == 4;
                out <- 777;
                777
            })
        };
        let _ = outer();
        select step { 6 => out, _ => never() }
    }"#,
    prints("i64:777")
);

// =========================================================================
// Cluster 7: Runtime Firing, Wake, fresh Latch, Rebirth & Recursive Sleep
// (c-bind-05, nd-07, x-sleep-wake-04, x-on-fresh-09, x-engine-firing-02,
//  x-engine-firing-06, c-callsite-01, nc-06, c-node-mod-04)
// =========================================================================

run!(
    c_bind_05_quiet_non_bottom_bind_resets_on_seq_rebirth,
    r#"{
        let x = 10;
        let mut go = 0;
        let res = seq go {
            select true {
                true => {
                    let mut y = live(x);
                    let first = true ~ y;
                    y <- 99;
                    select y { 99 => (first, y), _ => never() }
                },
                false => never()
            }
        };
        go <- once(res) ~ 1;
        array::group(res, |n, _| n == 2)
    }"#,
    prints("[[i64:10, i64:99], [i64:10, i64:99]]")
);

run!(
    nd_07_bind_birth_reset_notifies_awake_escaped_ref,
    r#"{
        let mut step = 0;
        step <- select step < 8 { true => step + 1, false => never() };
        let trig = select step { 0 => 0, 4 => 1, _ => never() };
        let mut held: [&i64, null] = null;
        let _ = seq trig {
            select true {
                true => {
                    let mut s: i64 = never();
                    held <- &s;
                    s <- select live(step) { 1 => 42, _ => never() };
                    select live(step) { 2 | 7 => 0, _ => never() }
                },
                false => never()
            }
        };
        let v = select held { null => -1, r => any(step ~! *r, step ~ -2) };
        let v_at_2 = once(select step { 2 => v, _ => never() });
        select step { 5 => (v_at_2, v), _ => never() }
    }"#,
    prints("[i64:42, i64:-2]")
);

run!(
    x_sleep_wake_04_fresh_in_seq_rebirth_waits_for_new_trigger,
    r#"{
        let clk = array::iter(array::init(12, |i| i));
        let trig = filter(clk, |c| c == 1 || c == 6);
        let ev = filter(clk, |c| c == 3);
        let mut log: Array<(i64, i64)> = [];
        let r = seq trig {
            let res = fresh let x = ev {
                let c = 10;
                (x, c)
            };
            log <- array::push(log, res);
            res
        };
        let _ = r;
        select clk { 11 => log, _ => never() }
    }"#,
    prints("[[i64:3, i64:10]]")
);

run!(
    x_on_fresh_09_fresh_let_latches_across_bottom_and_arm_wake,
    r#"{
        let mut step = 0;
        step <- select step { n if n < 12 => n + 1, _ => never() };
        let ev = select step { 2 => 20, 6 => 60, _ => never() };
        let mut reply = never<i64>();
        reply <- select step { 3 => 40, 7 => 80, _ => never() };
        let a = fresh let x = ev { (x, count(step)) };
        let a_seq = fresh let run = ev {
            seq { let r = await(reply); (run, r) }
        };
        let mut k = 1;
        k <- select step { 4 => 99, _ => never() };
        let mode = select step { 3 | 4 | 5 | 6 => `B, _ => `A };
        let c = select mode {
            `A => fresh let x = k { (x, count(step)) },
            `B => (-1, -1)
        };
        let seqs = array::group(a_seq, |n, _| n == 2);
        let a_at_5 = once(select step { 5 => a, _ => never() });
        let c_at_7 = once(select step { 7 => c, _ => never() });
        (seqs, a_at_5, c_at_7)
    }"#,
    prints("[[[i64:20, i64:40], [i64:60, i64:80]], [i64:20, i64:4], [i64:1, i64:4]]")
);

run!(
    x_engine_firing_02_deferred_collection_in_fresh_keeps_stale_bottom,
    r#"{
        let run = |trig: i64, xs: Array<i64>, old: Array<i64>| {
            let b = fresh trig { array::map(xs, |k| k) };
            any(old, b)
        };
        let mut n = 0;
        n <- select n { k if k < 4 => k + 1, _ => never() };
        let trig = select n { 2 => 1, _ => never() };
        let xs: Array<i64> = never();
        let res = run(trig, xs, [42]);
        select n { 4 => res, _ => never() }
    }"#,
    prints("[i64:42]")
);

run!(
    x_engine_firing_06_dynamic_callee_quiet_bottom_and_quiet_return,
    r#"{
        let mut n = 0;
        select n { k if k < 14 => n <- k + 1, _ => never() };
        let m = select n / 3 { 1 => `B, 3 => `B, _ => `A };
        let mut dd = 1;
        dd <- select n { 3 => 0, 9 => 1, _ => never() };
        let mut hfn: fn(x: i64) -> fn(y: i64) -> i64 = never();
        select uniq(m) {
            t@ `A => {
                let g = select dd { 0 => never(), _ => |z: i64| z + 1 };
                hfn <- once(t) ~ (|x: i64| g)
            },
            `B => never()
        };
        let dc = (hfn(1))(5);
        let mut cdc = 0;
        cdc <- dc ~ cdc + 1;
        let raw = hfn(1);
        let mut craw = 0;
        craw <- raw ~ craw + 1;
        let mid_bottom = once(select n { 8 => any(n ~! dc, n ~ -1), _ => never() });
        select n { 14 => (mid_bottom, cdc, craw), _ => never() }
    }"#,
    prints("[i64:-1, i64:1, i64:1]")
);

run!(
    c_callsite_01_fresh_renew_stale_bottom_clears_let_store,
    r#"{
        let mut step = 0;
        step <- select step { s if s < 4 => s + 1, _ => never() };
        let tick = select step { 0 => 0, 3 => 1, _ => never() };
        let ev = select step { 1 => 10, 2 => never(), _ => never() };
        let r = fresh let t = tick {
            let mut acc = never();
            acc <- ev;
            acc
        };
        let seen = once(array::group((step, r), |n, _| n == 1));
        let end = select step { 4 => any(step ~! r, step ~ -1), _ => never() };
        (seen, end)
    }"#,
    prints("[[[i64:2, i64:10]], i64:-1]")
);

run!(
    nc_06_unrun_mutually_recursive_static_callee_survives_sleep,
    r#"{
        let mut step = 0;
        step <- select step { s if s < 4 => s + 1, _ => never() };
        let outer = select step { 0 => 1, 1 => 0, 2 => 1, _ => 1 };
        let inner = select step { 0 => 0, 1 => 0, 2 => 1, _ => 1 };
        let run_rec = |cb: fn(i64) -> i64| {
            let rec a = |k: i64| -> i64 {
                let b = |m: i64| -> i64 select m {
                    0 => #[native] cb(1),
                    _ => a(m - 1)
                };
                select outer {
                    0 => 0,
                    _ => select inner {
                        0 => 0,
                        _ => b(k)
                    }
                }
            };
            a(0)
        };
        let v = run_rec(|x| x + 1);
        select step { 4 => v, _ => never() }
    }"#,
    prints("i64:2")
);

run!(
    c_node_mod_04_written_lambda_formal_preserved_across_arm_wake,
    r#"{
        let mut step = 0;
        step <- select step < 6 { true => step + 1, false => never() };
        let arm = select step { 2 | 3 => `B, _ => `A };
        let f = |x: i64| {
            x <- select step { 1 => 99, _ => never() };
            x
        };
        let v = select arm {
            `A => f(10),
            `B => -1
        };
        select step { 5 => v, _ => never() }
    }"#,
    refused("function parameters are immutable");
    FuseExpect::None
);

// =========================================================================
// Adversarial Audit Regression Pins (Wave 0-2)
// =========================================================================

run!(
    audit_toml_nested_rigid_duration_refused,
    r#"{
        let f = 'a: 'b, 'b: duration |x: 'a| toml::write_str({ k: x });
        0
    }"#,
    refused("toml");
    FuseExpect::None
);

run!(
    audit_toml_nested_rigid_fn_refused,
    r#"{
        let f = 'a: fn(i64) -> i64 |x: 'a| toml::write_str({ k: x });
        0
    }"#,
    refused("toml");
    FuseExpect::None
);

run!(
    audit_toml_alias_seen_respects_nested_flag,
    r#"{
        type Id<'x> = 'x;
        let f = 'a: i64 |x: [{ k: Id<'a> }, Id<'a>]| toml::write_str(x);
        0
    }"#,
    refused("toml");
    FuseExpect::None
);

run!(
    audit_ord_subtrait_implies_ordered_and_transitive_rigid,
    r#"{
        trait MyOrd: Ord {};
        impl MyOrd for i64 {};
        let f = 'a: MyOrd |x: 'a, y: 'a| (x < y, x == y, Ord::cmp([x], [y]));
        let g = 'a: 'b, 'b: MyOrd |x: 'a, y: 'a| (x < y, x == y, Ord::cmp(x, y), Ord::cmp([x], [y]));
        (f(1, 2), g(2, 1))
    }"#,
    prints(r#"[[true, false, "Less"], [false, false, "Greater", "Greater"]]"#)
);

run!(
    audit_on_lambda_deref_of_param_and_exported_cb_unclocked,
    r#"{
        let mut step = 0;
        step <- select step { n if n < 6 => n + 1, _ => never() };
        let k = select step { 1 => 1, _ => never() };
        let mut cb: fn(p: &i64) -> i64 = |p| 0;
        on k {
            cb <- |p: &i64| *p + 1;
            let f = |p: &i64| *p;
            let v = 10;
            f(&v)
        };
        let x = step * 10;
        let r = cb(&x);
        select step { 5 => r, _ => never() }
    }"#,
    prints("i64:51")
);

run!(
    audit_seq_lambda_local_mod_glob_shadows_outer,
    r#"{
        trait T { val x: fn(self) -> i64 = |self| 1 };
        impl T for i64 {};
        let mut step = 0;
        step <- select step { n if n < 4 => n + 1, _ => never() };
        let mut len = 10;
        len <- select step { 2 => 99, _ => never() };
        let mut x = 20;
        x <- select step { 2 => 88, _ => never() };
        let r = seq step == 0 {
            let f = || {
                use array as a;
                use a::*;
                len([1, 2, 3])
            };
            let g = || {
                use T as U;
                use U::*;
                x(0)
            };
            until live(step) == 3;
            (len, x, f(), g())
        };
        r
    }"#,
    prints("[i64:99, i64:88, i64:3, i64:1]")
);

run!(
    audit_dynamic_module_delete_keeps_sig_trait_default,
    r#"{
        let mut step = 0;
        step <- select step { n if n < 4 => n + 1, _ => never() };
        let alive = select step { 0 | 1 => true, _ => false };
        let mut keep: fn(x: i64) -> i64 = |x| x;
        let _ = select alive {
            true => {
                mod d dynamic {
                    sig {
                        trait T {
                            val m: fn(self) -> i64 = |self| 42
                        };
                        impl T for i64;
                        val dummy: i64
                    };
                    source "impl T for i64 {}; let dummy = 1"
                };
                impl d::T for string {};
                keep <- |x: i64| d::T::m("hi") + x;
                0
            },
            false => 1
        };
        select step { 3 => keep(8), _ => never() }
    }"#,
    prints("i64:50")
);
