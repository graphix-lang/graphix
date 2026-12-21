use crate::TEST_REGISTER;
use anyhow::Result;
use arcstr::{ArcStr, literal};
use graphix_compiler::{
    Apply, BuiltIn, CFlag, CompileCtx, Effect, ExecCtx, Node, Scope, TagValue,
    expr::{ExprId, Load},
    image::ImageBuf,
    node::coretraits,
    rt::{GXEvent, RegistrationImage},
    typ::FnType,
};
use graphix_package_core::{
    run,
    testing::{self, FuseExpect, TestCtx, config, is, prints, refused},
};
use netidx::publisher::Value;
use netidx_core::pack::PackError;
use std::sync::{
    Arc,
    atomic::{AtomicUsize, Ordering},
};
use tokio::sync::{mpsc, oneshot};

// A shared cell across nested call arguments cannot widen after an earlier argument
// commits it to a narrower type.

run!(
    shared_cell_declared_tvar_outer_write_refused,
    r#"{
    let n: [i64, null] = null;
    let mut st = never();
    let h = |x: 'a, y: 'a| -> 'a { st <- y; st };
    let g = |v: i64| v + 1;
    h(g(h(1, 1)), n)
}"#,
    refused("a generic function cannot capture `st` whose type is not yet decided: annotate `st` where it is bound");
    FuseExpect::None
);

run!(
    shared_cell_unannotated_outer_write_refused,
    r#"{
    let n: [i64, null] = null;
    let mut st = never();
    let h = |x, y| { st <- y; st };
    let g = |v: i64| v + 1;
    h(g(h(1, 1)), n)
}"#,
    refused("does not contain");
    FuseExpect::None
);

run!(
    shared_cell_one_instance_factory_refused,
    r#"{
    let n: [i64, null] = null;
    let mk = |z| |x, y| y;
    let h = mk(0);
    let g = |v: i64| v + 1;
    h(g(h(1, 1)), n)
}"#,
    refused("does not contain");
    FuseExpect::None
);

// Widening a generic call over a tuple holding an unannotated closure keeps the
// closure's parameter and return cells tied to the wider sibling in both element orders.

run!(
    widen_keeps_open_fn_cells_second_elem,
    r#"{
    let n: [i64, null] = null;
    let g: fn(q: i64) -> i64 = |q: i64| q;
    let f = |x: 'a, y: 'a| -> 'a x;
    let mut st = never();
    let h = |q| { st <- q; st };
    let r = f((1, h), (n, g));
    st <- "s";
    (r.1)(3) + 1
}"#,
    refused("i64 does not contain string");
    FuseExpect::None
);

run!(
    widen_keeps_open_fn_cells_first_elem,
    r#"{
    let n: [i64, null] = null;
    let g: fn(q: i64) -> i64 = |q: i64| q;
    let f = |x: 'a, y: 'a| -> 'a x;
    let mut st = never();
    let h = |q| { st <- q; st };
    let r = f((h, 1), (g, n));
    st <- "s";
    (r.0)(3) + 1
}"#,
    refused("i64 does not contain string");
    FuseExpect::None
);

// An omitted labeled default checked outside its enclosing generic factory must not
// settle the factory's declared type variable to bottom.

run!(
    omitted_default_preserves_enclosing_scheme_tvar,
    r#"{
    let len = |v: Array<'q>| array::len(v);
    let mk = |x: 'a| |#pre: i64 = len([x]), y: i64| (pre, y);
    let a = mk(1);
    a(2)
}"#,
    prints("[i64:1, i64:2]");
    FuseExpect::None
);

run!(
    omitted_default_hidden_by_annotation_preserves_scheme_tvar,
    r#"{
    let len = |v: Array<'q>| array::len(v);
    let mk = |x: 'a| |#pre: i64 = len([x]), y: i64| (pre, y);
    let a: fn(y: i64) -> (i64, i64) = mk(1);
    a(2)
}"#,
    refused("defaults are only allowed on direct calls (wrap the call in a lambda)");
    FuseExpect::None
);

run!(
    omitted_default_trait_call_preserves_scheme_tvar,
    r#"{
    trait Show {
        val show: fn(self) -> string;
    };
    impl Show for i64 {
        let show = |x| "[x]"
    };
    let mk = |x: Show| |#pre: string = Show::show(x), y: i64| (pre, y);
    let a = mk(1);
    a(2)
}"#,
    prints(r#"["1", i64:2]"#);
    FuseExpect::None
);

// An arm over an `Any` scrutinee cannot narrow an untested bind to a reference or
// an abstract type.

run!(
    any_arm_deciding_readonly_ref_refused,
    r#"{
    let f = |x: Any| select x { (r, n) => { let q: &i64 = r; *q + n }, _ => 0 };
    let s = "str";
    let v: Any = (&s, 1);
    f(v)
}"#,
    refused("does not contain Any");
    FuseExpect::None
);

run!(
    any_arm_guard_deciding_ref_refused,
    r#"{
    let f = |x: Any| select x { (r, n) if *r == 1 => 0, _ => 0 };
    let s = "str";
    let v: Any = (&s, 1);
    f(v)
}"#,
    refused("does not contain Any");
    FuseExpect::None
);

run!(
    any_arm_written_tvar_deciding_ref_refused,
    r#"{
    let f = |x: Any| select x { ('a, i64) as (r, n) => { *r <- n + 1; 0 }, _ => 0 };
    let mut s = "str";
    let v: Any = (&mut s, 1);
    f(v)
}"#,
    refused("expected a reference not Any");
    FuseExpect::None
);

run!(
    any_arm_deciding_graphix_abstract_refused,
    r#"{
    type W<'a> = Abstract<'a>;
    let f = |x: Any| select x { (a, b) => { let q: W<i64> = a; q.0 + 1 }, _ => 0 };
    let v: Any = (W("s"), 1);
    f(v)
}"#,
    refused("W<i64> does not contain Any");
    FuseExpect::None
);

run!(
    any_arm_deciding_rust_abstract_refused,
    r#"{
    use sys::io;
    let f = |x: Any| select x { (a, b) => { let q: io::Stdout = a; "a Stdout" }, _ => "other" };
    let v: Any = (io::stdin(1), 1);
    f(v)
}"#,
    refused("io::Stdout does not contain Any");
    FuseExpect::None
);

run!(
    any_arm_abstract_ctor_widest_payload_refused,
    r#"{
    type W<'a> = Abstract<'a>;
    let f = |x: Any| select x { W(a) => a + 1, _ => 0 };
    let v: Any = W("s");
    f(v)
}"#,
    refused("i64 does not contain Any");
    FuseExpect::None
);

// `_` in a written type test stands for any value there, never bottom.

run!(
    written_test_underscore_beside_live_member_refused,
    r#"{
    let f = |x: [`A(i64), `B]| select x { [`A(_), `B] as `A(a) => str::len(a), _ => 1 };
    f(`A(7))
}"#,
    refused("string does not contain i64");
    FuseExpect::None
);

run!(
    written_test_underscore_over_any_refused,
    r#"{
    let f = |x: Any| select x { (_, i64) as (a, b) => str::len(a) + b, _ => 0 };
    let v: Any = (7, 1);
    f(v)
}"#,
    refused("string does not contain Any");
    FuseExpect::None
);

run!(
    written_test_underscore_whole_capture_refused,
    r#"{
    let f = |x: [(i64, i64), null]| select x {
        [(_, i64), null] as v => select v { null as _ => 0, (a, b) => str::len(a) + b },
        _ => 1
    };
    f((7, 1))
}"#,
    refused("string does not contain i64");
    FuseExpect::None
);

run!(
    written_test_underscore_admits_real_type,
    r#"{
    let f = |x: [`A(i64), `B]| select x { [`A(_), `B] as `A(a) => a + 1, _ => 1 };
    f(`A(7))
}"#,
    is(Value::I64(8))
);

// Sample rebirth clears both its bank and its resident output so a later seq run
// does not complete on a previous run's sampled value.

run!(
    sample_output_does_not_survive_seq_step_rebirth,
    r#"{
    let c = array::iter([0, 1, 2, 3, 4, 5, 6, 7, 8, 9]);
    let ev = select c { 2 => 10, _ => never() };
    let go = select c { 1 => null, 5 => null, _ => never() };
    let r = seq go { let s = live(ev) ~ 7; s };
    let mut runs = 0;
    runs <- r ~ runs + 1;
    let out = select c { 9 => runs, _ => never() };
    out
}"#,
    is(Value::I64(1))
);

run!(
    strict_sample_and_callee_sample_do_not_survive_seq_step_rebirth,
    r#"{
    let c = array::iter([0, 1, 2, 3, 4, 5, 6, 7, 8, 9]);
    let ev = select c { 2 => 10, _ => never() };
    let go = select c { 1 => null, 5 => null, _ => never() };
    let w = |e: i64| (e ~! 7) + 1;
    let r = seq go { w(live(ev)) };
    let mut runs = 0;
    runs <- r ~ runs + 1;
    select c { 9 => runs, _ => never() }
}"#,
    is(Value::I64(1))
);

// `any` outside a woken arm stands bottom when the child its resident came from
// moves quietly to bottom.

run!(
    any_outside_arm_stands_bottom_on_moved_bottom,
    r#"{
    let clk = array::iter([0, 1, 2, 3, 4, 5, 6, 7, 8, 9]);
    let mut opt: [i64, null] = 5;
    opt <- select clk { 3 => null, _ => never() };
    let mut sel = 0;
    sel <- filter(clk, |c| c % 4 == 1) ~ (1 - sel);
    let r = select sel { 0 => &(opt$ + 1), _ => &(opt$ + 100) };
    let holder = once(r);
    let x = any(*holder, never());
    let seen = count(clk ~ x);
    select clk { 9 => seen, _ => never() }
}"#,
    is(Value::I64(6))
);

// A static callee that has never been dispatched is not slept when an enclosing
// arm sleeps.

#[derive(Debug, Default, Clone)]
struct SleepCounters {
    sleeps_before_update: Arc<AtomicUsize>,
    updates: Arc<AtomicUsize>,
}

#[derive(Debug)]
struct WatchSleepProbe {
    updated: bool,
    resident: TagValue,
}

impl BuiltIn for WatchSleepProbe {
    const NAME: &str = "test_watch_sleep_probe";
    const EFFECT: Effect = Effect::Sync;

    fn init(
        _ctx: &mut CompileCtx,
        _typ: &FnType,
        _resolved: Option<&FnType>,
        _scope: &Scope,
        _from: &[Node],
        _top_id: ExprId,
    ) -> Result<Box<dyn Apply>> {
        Ok(Box::new(Self { updated: false, resident: TagValue::phantom() }))
    }

    fn image_decode(
        _ctx: &mut ExecCtx<'_>,
        _from: &[Node],
        _buf: &mut &[u8],
    ) -> Result<Box<dyn Apply>, PackError> {
        Err(PackError::Application(graphix_compiler::image::NOT_QUIESCENT))
    }
}

impl Apply for WatchSleepProbe {
    fn update(&mut self, ctx: &mut ExecCtx<'_>, from: &mut [Node]) -> &TagValue {
        self.updated = true;
        if let Some(c) = ctx.libstate.get::<SleepCounters>() {
            c.updates.fetch_add(1, Ordering::Relaxed);
        }
        let tv = from[0].update(ctx).clone();
        self.resident.set(tv)
    }

    fn sleep(&mut self, ctx: &mut ExecCtx<'_>) {
        if !self.updated
            && let Some(c) = ctx.libstate.get::<SleepCounters>()
        {
            c.sleeps_before_update.fetch_add(1, Ordering::Relaxed);
        }
    }

    fn image_encode(&self, _buf: &mut ImageBuf) -> Result<(), PackError> {
        Err(PackError::Application(graphix_compiler::image::NOT_QUIESCENT))
    }
}

#[tokio::test]
async fn never_dispatched_static_callee_is_not_slept() -> Result<()> {
    let (tx, mut rx) = mpsc::channel(32);
    let counters = SleepCounters::default();
    let counters_reg = counters.clone();
    let ctx = TestCtx::start(
        config(tx, TEST_REGISTER, vec![], move |ctx| {
            ctx.libstate.set(counters_reg.clone());
            ctx.register_builtin::<WatchSleepProbe>().expect("register WatchSleepProbe");
        })?
        .flags(CFlag::BindBuiltins.into()),
    )
    .await?;
    let src = literal!(
        r#"{
        let probe = |x: i64| -> i64 'test_watch_sleep_probe;
        let f = |k: i64| probe(k);
        let n = array::iter([0, 1, 2, 3, 4, 5, 6, 7, 8, 9]);
        let out = select n % 8 < 4 {
            true => select n > 6 { true => f(n), false => never() },
            false => never()
        };
        select n { 9 => out, _ => never() }
    }"#
    );
    let _compiled = ctx.rt.compile(src).await?;
    let deadline = tokio::time::sleep(std::time::Duration::from_secs(5));
    tokio::pin!(deadline);
    let mut got_done = false;
    loop {
        tokio::select! {
            _ = &mut deadline => break,
            batch = rx.recv() => {
                let Some(batch) = batch else { break };
                for ev in batch.iter() {
                    if let GXEvent::Updated(_, Value::I64(9)) = ev {
                        got_done = true;
                    }
                }
                if got_done {
                    break;
                }
            }
        }
    }
    assert!(got_done, "program did not reach n = 9");
    assert_eq!(
        counters.sleeps_before_update.load(Ordering::Relaxed),
        0,
        "sleep() was called on a static callee before its first dispatch"
    );
    assert!(
        counters.updates.load(Ordering::Relaxed) > 0,
        "probe should have been dispatched once n > 6"
    );
    Ok(())
}

// Core-trait impls require `#[pure]` and refuse capturing a stream derived
// from an async or stateful source (`array::iter` / `uniq`).

run!(
    core_trait_hook_capturing_stream_refused,
    r#"{
    type T = Abstract<i64>;
    let n = array::iter([0, 1, 2, 3, 4]);
    let strict = uniq(n >= 1);
    impl Eq for T { let eq = |a, b| !strict || a.0 == b.0 };
    let x = T(uniq(select n { 0 => 1, 1 => 1, _ => 2 }));
    let y = T(5);
    let h = x == y;
    select n { 4 => (h, x == y), _ => never() }
}"#,
    refused("reads a written binding");
    FuseExpect::None;
    build_only
);

// Alias-spelled abstract instantiations share Eq/Ord dispatch with canonical ones.

run!(
    alias_spelled_abstract_honors_eq_and_ord,
    r#"{
    type I = i64;
    type W<'a> = Abstract<('a, i64)>;
    impl<'a> Cast for W<'a> {};
    impl<'a> Eq for W<'a> {
        let eq = |a, b| false;
        let hash = |a| 0
    };
    impl<'a> Ord for W<'a> {
        let cmp = |a, b| select a.0.1 < b.0.1 {
            true => `Greater,
            false => select a.0.1 == b.0.1 { true => `Equal, false => `Less }
        }
    };
    let b = W((0, 2));
    let c: Any = W((0, 2));
    let d: W<I> = cast<W<I>>(c)$;
    let e: W<i64> = cast<W<i64>>(c)$;
    let b2 = W((0, 3));
    let m = map::insert(
        map::insert(
            map::insert(
                map::insert({W((0, 1)) => "one"}, W((0, 3)), "three"),
                d,
                "two"
            ),
            W((0, 4)),
            "four"
        ),
        W((0, 0)),
        "zero"
    );
    (b == d, b == b, d < b2, e < b2, map::len(m), map::get(m, d), map::get(m, W((0, 1))), map::get(m, W((0, 3))))
}"#,
    prints(r#"[false, false, false, false, i64:5, "two", "one", "three"]"#)
);

// Empty `Cast` marker impls (such as core's `impl<'a> Cast for Transparent<'a> {}`)
// keep `cast_hooks_live`/`hooks_live` true for casting while leaving
// `value_hooks_live`, `eq_hooks_live`, `ord_hooks_live`, and `display_hooks_live` false.

#[tokio::test]
async fn empty_cast_impl_leaves_value_hooks_not_live() -> Result<()> {
    let (tx, _rx) = mpsc::channel(8);
    let ctx = TestCtx::start(config(tx, TEST_REGISTER, vec![], |_| {})?).await?;
    let env = ctx.rt.get_env().await?;
    assert!(coretraits::cast_hooks_live(&env));
    assert!(coretraits::hooks_live(&env));
    assert!(
        !coretraits::value_hooks_live(&env),
        "empty Transparent Cast impl must not arm non-Cast value hooks"
    );
    assert!(!coretraits::eq_hooks_live(&env));
    assert!(!coretraits::ord_hooks_live(&env));
    assert!(!coretraits::display_hooks_live(&env));
    let env = ctx
        .rt
        .compile(literal!(
            "{ type T = Abstract<i64>; impl Display for T { let fmt = |x| \"x\" }; T(1) }"
        ))
        .await?
        .env;
    assert!(coretraits::value_hooks_live(&env));
    assert!(coretraits::display_hooks_live(&env));
    assert!(!coretraits::eq_hooks_live(&env));
    assert!(!coretraits::ord_hooks_live(&env));
    Ok(())
}

// An Eq impl on one abstract instantiation does not disable payload hashing
// on other instantiations of the same abstract type.

run!(
    eq_impl_on_one_instantiation_does_not_affect_other_instantiation_hash,
    r#"{
    type W<'a> = Abstract<'a>;
    impl Eq for W<i64> { let eq = |a, b| a.0 == b.0 };
    let xs = array::init(4000, |i| W("s[i]"));
    array::len(array::dedup(xs))
}"#,
    is(Value::I64(4000))
);

// A writable chainless cell (`&mut <expr>`) retains its written value across arm wakes.

run!(
    mut_default_cell_keeps_written_value_across_wake,
    r#"{
    let c = array::iter([0, 1, 2, 3, 4, 5]);
    let comp = |#sel: &mut [i64, null] = &mut null, t: i64| {
        *sel <- select t { 0 => 99, _ => never() };
        *sel
    };
    let out = select c % 2 == 0 {
        true => comp(c),
        false => -1
    };
    let o = (c, out);
    array::group(o, |n, _| n == 6)
}"#,
    prints(
        "[[i64:0, null], [i64:1, i64:-1], [i64:2, i64:99], [i64:3, i64:-1], [i64:4, i64:99], [i64:5, i64:-1]]"
    )
);

run!(
    mut_expr_cell_keeps_written_value_across_wake,
    r#"{
    let c = array::iter([0, 1, 2, 3, 4, 5]);
    let base = 1;
    let out = select c % 2 == 0 {
        true => {
            let r1 = &mut 0;
            let r2 = &mut (base + 0);
            *r1 <- select c { 0 => 50, _ => never() };
            *r2 <- select c { 0 => 50, _ => never() };
            (*r1, *r2)
        },
        false => (-1, -1)
    };
    select c { 4 => out, _ => never() }
}"#,
    prints("[i64:50, i64:50]")
);

// A place reference stands quietly on first arm entry and moves quietly at a wake
// when its key changed while asleep.

run!(
    place_ref_is_quiet_on_first_entry_and_quiet_wake_retarget,
    r#"{
    let mut n = 0;
    n <- select n { k if k < 6 => k + 1, _ => never() };
    let mut b = 1;
    b <- select n { 2 => 3, _ => never() };
    let src = [10, 20, 30];
    let st = {p: 1, q: 2};
    let x = 7;
    let mut e1 = 0; let mut e2 = 0; let mut e3 = 0; let mut e4 = 0; let mut w = -1;
    let mut k1 = 0; let mut k2 = 0; let mut v = -1;
    select 5 {
        kk if n > 2 => {
            let r1 = &src[0];
            e1 <- count(*r1);
            w <- *r1;
            let r2 = &st.p;
            e2 <- count(*r2);
            let r3 = &x;
            e3 <- count(*r3);
            e4 <- count(src[0]$);
            0
        },
        _ => -1
    };
    select n % 4 < 2 {
        true => {
            let re = &src[b - 1];
            k1 <- count(*re);
            v <- *re;
            k2 <- count(src[b - 1]$);
            0
        },
        false => -1
    };
    select n { 6 => (e1, e2, e3, e4, w, k1, k2, v), _ => never() }
}"#,
    prints("[i64:0, i64:0, i64:0, i64:0, i64:-1, i64:1, i64:1, i64:10]")
);

run!(
    moving_place_ref_updates_value_quietly_at_wake,
    r#"{
    let clk = array::iter([0, 1, 2, 3, 4, 5, 6, 7, 8, 9]);
    let mut n = 0;
    n <- filter(clk, |c| c % 2 == 0) ~ (n + 1);
    let mut sel = 0;
    sel <- filter(clk, |c| c % 4 == 1) ~ (1 - sel);
    let arr = [10, 20, 30];
    let mut w = 0;
    let a = select sel { 0 => { let r = &arr[n % 3]; w <- *r; *r }, _ => -1 };
    let mut a6 = -1;
    a6 <- select clk { 6 => a, _ => never() };
    select clk { 7 => (a6, w), _ => never() }
}"#,
    prints("[i64:10, i64:20]")
);

// Dereferencing outside a woken arm takes a quiet retarget without firing.

run!(
    deref_outside_arm_is_quiet_on_quiet_target_retarget,
    r#"{
    let c = array::iter([0, 1, 2, 3, 4, 5]);
    let x = 10;
    let y = 20;
    let mut which = 0;
    which <- select c { 0 => 1, _ => never() };
    let mut h = never();
    h <- once(select c % 2 == 0 {
        true => { let t = select which { 0 => &x, _ => &y }; &t },
        false => never()
    });
    let o = (c, count(**h), **h);
    array::group(o, |n, _| n == 5)
}"#,
    prints(
        "[[i64:1, i64:1, i64:10], [i64:2, i64:1, i64:20], [i64:3, i64:1, i64:20], [i64:4, i64:1, i64:20], [i64:5, i64:1, i64:20]]"
    )
);

// A deref of a held copy of a moving place bottoms when the place moves out of bounds.

run!(
    deref_of_held_copy_bottoms_when_place_moves_out_of_bounds,
    r#"{
    let c = array::iter([0, 1, 2, 3, 4, 5]);
    let a = [10, 20, 30];
    let mut i = 0;
    i <- select c { 0 => 1, 2 => 9, _ => never() };
    let r = &a[i];
    let mut h = never();
    h <- once(r);
    let v = *h;
    let w = *r;
    let nv = count(c ~ v);
    let nw = count(c ~ w);
    select c { 5 => (nv, nw), _ => never() }
}"#,
    prints("[i64:3, i64:3]")
);

// A bare trait name used as a type reports the trait refusal above and below its declaration.

run!(
    bare_trait_annotation_above_declaration_refused_as_trait,
    r#"{
    let x: T = 1;
    trait T { val m: fn(self) -> i64 };
    0
}"#,
    refused("trait T used as a type above its declaration");
    FuseExpect::None
);

run!(
    cast_target_trait_refused_as_trait,
    r#"{
    trait Sh { val show: fn(self) -> string };
    cast<Sh>(1)
}"#,
    refused("trait Sh used as a type");
    FuseExpect::None
);

run!(
    pattern_test_trait_refused_as_trait,
    r#"{
    trait Sh { val show: fn(self) -> string };
    let x: Any = 1;
    select x { Sh as s => 1, _ => 0 }
}"#,
    refused("trait Sh used as a type");
    FuseExpect::None
);

run!(
    written_sibling_in_literal_destructure_keeps_unwritten_lambda_generic,
    r#"{
    let mut (f, n) = (|x| x + x, 1);
    n <- 2;
    (f(1), f(1.5))
}"#,
    refused("cannot compute with [i64, f64]: both operands must be one numeric type");
    FuseExpect::None
);

run!(
    glob_written_sibling_does_not_generalize_through_closure,
    r#"{
    let mut (f, g) = (|x| x + x, |y| y);
    let h = || g;
    { use str; g <- |x: i64| x + 1 };
    (f(1), f(1.5), h()("s"))
}"#,
    refused("does not contain");
    FuseExpect::None
);

run!(
    glob_written_single_lambda_does_not_generalize_through_closure,
    r#"{
    let mut g = |y| y;
    let h = || g;
    { use str; g <- |x: i64| x + 1 };
    h()("s")
}"#,
    refused("does not contain");
    FuseExpect::None
);

// A `let` of a block whose value is a lambda binds calls statically and fuses.

run!(
    let_of_block_returning_lambda_fuses_statically,
    r#"{
    let c = array::iter([0, 1, 2]);
    let f = { let n = 1; |x: i64| x + n };
    let g = |y: i64| #[native] f(y) * 2;
    select c { 2 => g(c), _ => never() }
}"#,
    is(Value::I64(6))
);

// A deref of a chained reference built below its reader evaluates without extra cell traffic.

run!(
    chained_ref_deref_before_byref_evaluates_cleanly,
    r#"{
    let n = array::iter([0, 1, 2, 3, 4]);
    let b = n * 2;
    let mut p: &i64 = never();
    let ys = array::map([1], |x| select x { v => v + *p });
    p <- once(&b);
    select n { 4 => ys, _ => never() }
}"#,
    prints("[i64:9]")
);

// A quietly moved callback rebinds both pure and stateful maps under walk pruning.

run!(
    moved_callback_rebinds_pure_map_under_prune,
    r#"{
    let mut n = 0;
    n <- select n { k if k < 4 => k + 1, _ => never() };
    let sel = uniq(select n { 0 => 0, 1 => 1, 2 => 1, _ => 0 });
    let k = uniq(select n < 2 { true => 0, false => 1 });
    let f1 = |x: i64| x + 1;
    let f2 = |x: i64| x * 100;
    let r = select sel {
        0 => { let w = select k { 0 => f1, _ => f2 }; &w },
        _ => { let w = f1; &w }
    };
    let h = once(r);
    let cb = *h;
    let m = array::map([1, 2, 3], cb);
    let cm = count(m);
    select n { 4 => (m, cb(5), cm), _ => never() }
}"#,
    prints("[[i64:100, i64:200, i64:300], i64:500, i64:1]")
);

run!(
    moved_callback_rebinds_stateful_map_under_prune,
    r#"{
    let mut n = 0;
    n <- select n { k if k < 4 => k + 1, _ => never() };
    let sel = uniq(select n { 0 => 0, 1 => 1, 2 => 1, _ => 0 });
    let k = uniq(select n < 2 { true => 0, false => 1 });
    let f1 = |x: i64| x + count(n);
    let f2 = |x: i64| x * 100 + count(n);
    let r = select sel {
        0 => { let w = select k { 0 => f1, _ => f2 }; &w },
        _ => { let w = f1; &w }
    };
    let h = once(r);
    let cb = *h;
    let m = array::map([1, 2, 3], cb);
    select n { 4 => m, _ => never() }
}"#,
    prints("[i64:102, i64:202, i64:302]")
);

// Rebinding a collection callback while the source is bottom redecides sibling order.

run!(
    callback_rebound_while_source_bottom_redecides_order,
    r#"{
    let mut n = 0;
    n <- select n { k if k < 36 => k + 1, _ => never() };
    let mut got: Array<i64> = [];
    let pop = select n { k if k >= 6 && (k % 2 == 0) => k ~ true, _ => never() };
    let q = queuefn(#clock: pop, |x: i64| -> i64 { got <- x ~ array::push(got, x); x });
    let g1 = |x: i64| -> i64 x + count(x);
    let g2 = |x: i64| -> i64 q(x);
    let f = select uniq(n < 3) { true => g1, false => g2 };
    let phase = uniq(select n { k if k < 3 => k, k if k < 5 => -1, k if k < 20 => 5, _ => 6 });
    let src = select phase {
        -1 => never(),
        p => array::init(8, |j| j + 100 * p)
    };
    array::map(src, f);
    select n {
        36 => got,
        _ => never()
    }
}"#,
    prints(
        "[i64:500, i64:501, i64:502, i64:503, i64:504, i64:505, i64:506, i64:507, i64:600, i64:601, i64:602, i64:603, i64:604, i64:605, i64:606, i64:607]"
    )
);

// Re-firing a callback binding with the same function preserves the parallel fork verdict.

#[tokio::test(flavor = "multi_thread")]
async fn refired_same_callback_keeps_forking() -> Result<()> {
    use arcstr::ArcStr;
    use graphix_package_core::testing::{Mode, fixture_runtime, next_update};

    for (label, code) in [
        (
            "pure",
            r#"{
                let n = array::iter([0, 1, 2, 3, 4, 5]);
                let g1 = |x: i64| -> i64 x + n;
                let g2 = |x: i64| -> i64 x + n + 1;
                let f = select n { k if k < 100 => g1, _ => g2 };
                let r = array::map([1, 2, 3, 4, 5, 6, 7, 8], f);
                select n { 5 => r, _ => never() }
            }"#,
        ),
        (
            "stateful",
            r#"{
                let n = array::iter([0, 1, 2, 3, 4, 5]);
                let g1 = |x: i64| -> i64 x + n + count(n);
                let g2 = |x: i64| -> i64 x + n + count(n) + 1;
                let f = select n { k if k < 100 => g1, _ => g2 };
                let r = array::map([1, 2, 3, 4, 5, 6, 7, 8], f);
                select n { 5 => r, _ => never() }
            }"#,
        ),
    ] {
        let (ctx, mut rx) =
            fixture_runtime([], crate::TEST_REGISTER, Mode::Par, |_| {}).await?;
        let forks_before = ctx.rt.control().forks();
        let compiled = ctx.rt.compile(ArcStr::from(code)).await?;
        let id = compiled.exprs.last().unwrap().id;
        let _v = next_update(&ctx.rt, &mut rx, id).await?;
        let forks = ctx.rt.control().forks() - forks_before;
        assert!(
            forks > 0,
            "{label}: expected map slots to fork when callback refires with same fn"
        );
        drop(compiled);
        ctx.shutdown().await;
    }
    Ok(())
}

// Both builtin and stateful-lambda collection slot growth stop promptly at the activation budget.

#[tokio::test(flavor = "multi_thread")]
async fn collection_slot_growth_stops_at_activation_budget() -> Result<()> {
    use arcstr::ArcStr;
    use graphix_package_core::testing::{HANG_GUARD, TestCtx, config};

    for (flags, code) in [
        (
            graphix_compiler::CFlag::FusionDisabled.into(),
            r#"{ let n = array::iter([50000]); let a = array::init(n, count); array::len(a) }"#,
        ),
        (
            graphix_compiler::CFlag::FusionDisabled.into(),
            r#"{ let n = array::iter([200000]); let a = array::init(n, |i| i + count(i)); array::len(a) }"#,
        ),
    ] {
        let (tx, _rx) = tokio::sync::mpsc::channel(10);
        let ctx = TestCtx::start(
            config(tx, &crate::TEST_REGISTER, vec![], |_| {})?.flags(flags),
        )
        .await?;
        let base = ctx.rt.control().live_activations();
        ctx.rt.control().set_activation_budget(base + 200);
        let _compiled = ctx.rt.compile(ArcStr::from(code)).await?;
        let deadline = tokio::time::Instant::now() + HANG_GUARD;
        while !ctx.rt.budget_aborted() && tokio::time::Instant::now() < deadline {
            tokio::time::sleep(std::time::Duration::from_millis(10)).await;
        }
        assert!(
            ctx.rt.budget_aborted(),
            "slot growth was not stopped by activation budget"
        );
        let held = ctx.rt.control().live_activations().saturating_sub(base);
        assert!(held <= 1000, "too many slots allocated past budget: {held}");
        drop(_compiled);
        ctx.shutdown().await;
    }
    Ok(())
}

// Filtering a map under a non-total user Ord implementation builds without panicking.

run!(
    map_filter_survives_non_total_user_ord,
    r#"{
    type W = Abstract<i64>;
    impl Eq for W { let eq = |a, b| a.0 == b.0 };
    impl Ord for W {
        let cmp = |a, b| select ((a.0 * 2654435761 + b.0 * 40503 + a.0 * b.0 * 977) / 13) % 3 {
            0 => `Less,
            1 => `Greater,
            -1 => `Greater,
            _ => `Equal
        }
    };
    let ks = array::init(80, |i| i);
    let m = array::fold(ks, {W(100000) => 0}, |acc, i| map::insert(acc, W(i * 31 + 7), i));
    let f = map::filter_kv(m, |_, v| v >= 0);
    map::len(f) > 0
}"#,
    is(Value::Bool(true))
);

// Struct field reads and updates flatten nested unions and union aliases.

run!(
    nested_union_alias_struct_field_read_and_update,
    r#"{
    type AB = [{a: i64, b: i64}, {a: i64, c: i64}];
    let v: [AB, {a: i64, d: i64}] = {a: 1, b: 2};
    let w = {v with a: 9};
    (v.a, w.a)
}"#,
    prints("[i64:1, i64:9]")
);

run!(
    nested_generic_call_tuple_and_struct_field_read,
    r#"{
    let pick = |a, b| select 1 { 1 => a, _ => b };
    let wt = pick((3, 4), (5, 6));
    let vt = pick((1, 2), wt);
    let ws = pick({x: 3, a: 1}, {x: 5, b: 2});
    let vs = pick({x: 1, c: 3}, ws);
    (vt.0 + 1, vs.x + 1)
}"#,
    prints("[i64:2, i64:2]")
);

// Payload read `.0` over a union of errors fuses natively.

run!(
    error_union_payload_read_fuses,
    r#"{
    let f = |e: [Error<`A(i64)>, Error<`B(i64)>]| #[native] (e.0);
    let e: [Error<`A(i64)>, Error<`B(i64)>] = error(`A(7));
    f(e)
}"#,
    prints(r#"["A", i64:7]"#);
    FuseExpect::Jit
);

// Dynamic module in a function body whose sig declares a trait is refused at check time.

run!(
    dynamic_module_sig_trait_in_function_body_refused,
    r#"{
    let mk = |x: i64| {
        let st = mod m dynamic {
            sig { trait Sh { val sh: fn(self) -> i64 } };
            source "let y = 1"
        };
        select st { _ => x }
    };
    mk(1)
}"#,
    refused("trait Sh is in a function body");
    FuseExpect::None
);

// Generic body-private type aliases resolve when checking a module's interface.

run!(
    static_module_generic_body_private_alias_in_val_fn,
    prints("[i64:0, i64:1]"),
    "/test.gx" => r#"mod m; let result = (m::f([1, 2]), m::g(["a"]))"#,
    "/test/m.gxi" => "val f: fn(x: Array<'a>) -> i64; val g: fn(x: Array<'a>) -> i64",
    "/test/m.gx" => "type Inner<'a> = Array<'a>; type V<'a> = Inner<'a>; let f = |x: V<'a>| 0; let g: fn(x: V<'a>) -> i64 = |x| 1"
);

run!(
    dynamic_module_generic_body_private_alias_in_val_fn,
    r#"{
    let st = mod m dynamic {
        sig {
            val f: fn(x: Array<'a>) -> i64;
            val g: fn(x: Array<'a>) -> i64
        };
        source "type Inner<'a> = Array<'a>; type V<'a> = Inner<'a>; let f = |x: V<'a>| 0; let g: fn(x: V<'a>) -> i64 = |x| 1"
    };
    select st {
        error as e => never(dbg(e)),
        null as _ => (m::f([1, 2]), m::g(["a"]))
    }
}"#,
    prints("[i64:0, i64:1]");
    FuseExpect::None
);

run!(
    static_module_generic_body_private_alias_shadowing_outer,
    is(Value::I64(7)),
    "/test.gx" => "type V<'a> = List<'a>; mod m; let result = m::f([1, 2])",
    "/test/m.gxi" => "val f: fn(x: Array<'a>) -> i64",
    "/test/m.gx" => "type V<'a> = Array<'a>; let f = |x: V<'a>| 7"
);

// A `use` whose leading segment another `use` in the same block binds resolves through that import.

run!(
    use_prefix_defers_to_later_use_binding_same_name,
    prints("[i64:2, i64:2]"),
    "/test.gx" => r#"
        mod a;
        mod b;
        let result = (
            { use b::x; use a::b; x },
            { use b::*; use a::b; x }
        )
    "#,
    "/test/b.gx" => "let x = 1",
    "/test/a.gx" => "mod b",
    "/test/a/b.gx" => "let x = 2"
);

// Same-named different definitions in a signature mismatch are told apart.

run!(
    dynamic_module_sig_mismatch_same_name_abstract_tells_apart,
    |v: Result<&Value>| matches!(v, Ok(Value::String(s)) if s.contains("the two C are different definitions")),
    "/test.gx" => r#"
        type C = Abstract<i64>;
        let st = mod foo dynamic {
            sig {
                use super::C;
                val f: fn(x: C) -> C
            };
            source "let f = { type C = Abstract<string>; |x: C| -> C x }"
        };
        let result = select st {
            error as e => select e.0 { `DynamicLoadError(msg) => msg },
            null as _ => never()
        }
    "#
);

run!(
    static_module_sig_mismatch_same_name_abstract_tells_apart,
    refused("the two C are different definitions"),
    "/test.gx" => "type C = Abstract<i64>; mod foo; let result = 1",
    "/test/foo.gxi" => "use super::C; val f: fn(x: C) -> C",
    "/test/foo.gx" => r#"type C = Abstract<string>; let f = |x: C| C("s")"#
    ; FuseExpect::None
);

// A duplicate impl fulfilling an interface declaration is sited at the second impl in `.gx`.

run!(
    duplicate_impl_of_interface_sited_at_second_impl,
    |v: Result<&Value>| matches!(v, Err(e) if {
        let s = format!("{e:#}");
        s.contains("impl T for i64 is implemented twice (first at line: 1, column: 1)")
            && s.contains("at: line: 2, column: 1 in module /test/m, in: impl T for i64 { let f = |x| x + 1 }")
    }),
    "/test.gx" => "mod m; let result = 1",
    "/test/m.gxi" => "trait T { val f: fn(self) -> i64 }; impl T for i64",
    "/test/m.gx" => "impl T for i64 { let f = |x| x };\nimpl T for i64 { let f = |x| x + 1 }"
    ; FuseExpect::None
);

// Constructor-trait impl heads reject union aliases, bare parameter aliases and overlapping ADTs.

run!(
    constructor_trait_impl_for_union_alias_refused,
    r#"{
    type Opt<'a> = ['a, null];
    trait Ctor { val f: fn(self<'a>) -> i64 };
    impl Ctor for Opt<'_> { let f = |x| 1 };
    1
}"#,
    refused("a union is never an implementation target");
    FuseExpect::None
);

run!(
    constructor_trait_impl_for_bare_param_alias_refused,
    r#"{
    type Id<'a> = 'a;
    trait Ctor { val f: fn(self<'a>) -> i64 };
    impl Ctor for Id<'_> { let f = |x| 1 };
    1
}"#,
    refused("a bare type parameter is not an implementation target");
    FuseExpect::None
);

run!(
    constructor_trait_impl_for_overlapping_adt_aliases_refused,
    r#"{
    type A<'a> = [`X('a), `Y];
    type B<'a> = [`X('a), `Z];
    trait Ctor { val f: fn(self<'a>) -> i64 };
    impl Ctor for A<'_> { let f = |x| 1 };
    impl Ctor for B<'_> { let f = |x| 2 };
    1
}"#,
    refused("conflicting implementation");
    FuseExpect::None
);

// Impl head constraints reject invalid bounds (quantified fn types and nested trait-as-type).

run!(
    impl_head_constraint_quantified_fn_refused,
    r#"{
    trait T { val f: fn(self) -> i64 };
    impl<'a: fn<'b: Number>(x: 'b) -> 'b> T for Array<'a> { let f = |xs| 1 };
    1
}"#,
    refused("a function type with type variables of its own");
    FuseExpect::None
);

run!(
    impl_head_constraint_nested_trait_as_type_refused,
    r#"{
    trait Show { val show: fn(self) -> string };
    trait T { val f: fn(self) -> i64 };
    impl<'k: Array<Show>> T for Map<'k, i64> { let f = |m| 1 };
    1
}"#,
    refused("trait Show used as a type: a trait is a bound");
    FuseExpect::None
);

// `#[pure]` / `#[sync]` trait methods report clear diagnostics for non-lambdas and impure lambdas.

run!(
    pure_trait_method_non_lambda_names_method_trait_and_remedy,
    r#"{
    type W = Abstract<i64>;
    let show = |w: W| w.0;
    trait Show { #[pure] val fmt: fn(self) -> i64 };
    impl Show for W { let fmt = show };
    1
}"#,
    |v: Result<&Value>| matches!(v, Err(e) if {
        let s = format!("{e:#}");
        s.contains("method fmt of trait Show requires #[pure]")
            && s.contains("|s| show(s)")
    });
    FuseExpect::None
);

run!(
    pure_trait_default_non_lambda_names_method_and_trait,
    r#"{
    trait Show { #[pure] val fmt: fn(self) -> i64 = { let c = 1; |s| c } };
    1
}"#,
    refused("method fmt of trait Show requires #[pure]");
    FuseExpect::None
);

run!(
    pure_trait_method_impure_lambda_names_method_trait_and_site,
    r#"{
    type W = Abstract<i64>;
    trait Show { #[pure] val fmt: fn(self) -> i64 };
    impl Show for W {
        let fmt = |w: W| count(w.0)
    };
    1
}"#,
    |v: Result<&Value>| matches!(v, Err(e) if {
        let s = format!("{e:#}");
        s.contains("method fmt of trait Show requires #[pure]: this function is not a pure function")
            && s.contains("line: 5")
    });
    FuseExpect::None;
    build_only
);

// A dynamic module declared inside a function body blames the module declaration when a load writes an impl.

run!(
    dynamic_module_in_fn_body_loading_impl_blames_module,
    r#"{
    trait T { val f: fn(self) -> i64 };
    let mk = |x: i64| {
        let st = mod m dynamic {
            sig { val y: i64 };
            source "type W = Abstract<i64>; impl T for W { let f = |w| w.0 }; let y = 1"
        };
        select st {
            error as e => select e.0 { `DynamicLoadError(msg) => msg },
            null as _ => never()
        }
    };
    mk(1)
}"#,
    |v: Result<&Value>| matches!(v, Ok(Value::String(s)) if s.contains("is in a dynamic module declared inside a function body"))
);

// Redeclaring a constructor-trait impl while a live function keeps the old impl succeeds.

#[tokio::test(flavor = "multi_thread")]
async fn redeclared_constructor_trait_impl_with_kept_impl_succeeds() -> Result<()> {
    use arcstr::literal;
    use graphix_package_core::testing::{Mode, fixture_runtime, next_update};

    let (ctx, mut rx) =
        fixture_runtime([], crate::TEST_REGISTER, Mode::Interp, |_| {}).await?;
    let _t = ctx
        .rt
        .compile(literal!(
            "trait MyMap { val map: fn(self<'a>, f: fn(x: 'a) -> 'b) -> self<'b> }"
        ))
        .await?;
    let im1 = ctx
        .rt
        .compile(literal!(
            "impl MyMap for Array<'_> { let map = |xs, f| array::map(xs, f) }"
        ))
        .await?;
    let _keep = ctx
        .rt
        .compile(literal!("let keep_old = |xs: Array<i64>| MyMap::map(xs, |x| x + 1)"))
        .await?;
    drop(im1);
    let im2 = ctx
        .rt
        .compile(literal!(
            "impl MyMap for Array<'_> { let map = |xs, f| array::map(xs, f) }; MyMap::map([1, 2], |x| x + 10)"
        ))
        .await?;
    let out_id = im2.exprs.last().unwrap().id;
    let v = next_update(&ctx.rt, &mut rx, out_id).await?;
    assert_eq!(v.to_string(), "[i64:11, i64:12]");
    drop(im2);
    drop(_keep);
    drop(_t);
    ctx.shutdown().await;
    Ok(())
}

// A guard's tentative bind does not deliver late fires to readers above the select
// or trigger readers in an earlier root when the guard rejects the arm.

run!(
    tentative_guard_bind_does_not_leak_late_above_select,
    r#"{
    let mut i = 0;
    i <- filter(i + 1, |v| v < 7);
    let x = select i { 1 => 10, 2 => 3, 3 => 4, 4 => 20, _ => 0 };
    let mut f: fn(a: i64) -> i64 = |a: i64| -> i64 a;
    let out = f(0);
    let mut log: Array<i64> = [];
    log <- out ~ array::push(log, out);
    let s = select x {
        n if n > 5 => {
            f <- (n ~ (|a: i64| -> i64 n + a));
            n
        },
        _ => -1
    };
    select i { 6 => (s, out, log), _ => never() }
}"#,
    prints("[i64:-1, i64:20, [i64:0, i64:10, i64:20]]")
);

run!(
    tentative_guard_bind_count_matches_taken_only_above_select,
    r#"{
    let step = array::iter([0, 1, 2, 3, 4]);
    let v = select step { 0 => 20, 1 => 5, 2 => 6, 3 => 30, _ => 7 };
    let mut f: fn() -> i64 = never();
    let r = f();
    let c = count(r);
    let s = select v {
        n if n > 10 => { f <- n ~ (|| n); n },
        m => m
    };
    select step { 4 => (r, c, s), _ => never() }
}"#,
    prints("[i64:30, i64:2, i64:7]")
);

#[tokio::test(flavor = "multi_thread")]
async fn tentative_guard_bind_does_not_fire_earlier_root() -> Result<()> {
    use arcstr::literal;
    use graphix_package_core::testing::{Mode, fixture_runtime, next_update};

    for mode in [Mode::Interp, Mode::Jit] {
        let (ctx, mut rx) =
            fixture_runtime([], crate::TEST_REGISTER, mode, |_| {}).await?;
        let r1 = ctx
            .rt
            .compile(literal!(
                "let mut f: fn() -> i64 = never(); let r = f(); let c = count(r); let mut done = false; select done { true => (r, c), false => never() }"
            ))
            .await?;
        let out_id = r1.exprs.last().unwrap().id;
        let _r2 = ctx
            .rt
            .compile(literal!(
                "{ let step = array::iter([0, 1, 2, 3, 4]); let v = select step { 0 => 20, 1 => 5, 2 => 6, 3 => 30, _ => 7 }; let s = select v { n if n > 10 => { f <- n ~ (|| n); n }, m => m }; done <- select step { 4 => true, _ => never() }; s }"
            ))
            .await?;
        let v = next_update(&ctx.rt, &mut rx, out_id).await?;
        assert_eq!(v.to_string(), "[i64:30, i64:2]");
        drop(_r2);
        drop(r1);
        ctx.shutdown().await;
    }
    Ok(())
}

// Partial struct patterns check and evaluate over decided type variables.

run!(
    partial_struct_pattern_over_decided_cell,
    r#"{
    type W<'a> = Abstract<'a>;
    let xs = [{a: 1, b: 2}, {a: 3, b: 4}];
    let m = {"k" => {a: 5, b: 6}};
    let id = |x| x;
    let s = id({a: 7, b: 8});
    let ps = [(1, s)];
    let w = W({a: 9, b: 10});
    (
        array::map(xs, |{a, ..}| a),
        array::map(xs, |x| { let {a, ..} = x; a }),
        map::map(m, |{a, ..}| a),
        map::map_kv(m, |k, {a, ..}| (k, a)),
        array::map(ps, |(n, {a, ..})| a),
        select w { W<{a: i64, b: i64}> as W({a, ..}) => a }
    )
}"#,
    prints(
        "[[i64:1, i64:3], [i64:1, i64:3], {\"k\" => i64:5}, {\"k\" => i64:5}, [i64:7], i64:9]"
    )
);

// Tuple and struct constructor patterns cover unions whose every member matches the shape.

run!(
    constructor_pattern_covers_written_union,
    r#"{
    let f1 = |v: [(i64, i64), (string, string)]| {
        let (a, b): [(i64, i64), (string, string)] = v;
        "[a][b]"
    };
    let f2 = |(a, b): [(i64, i64), (string, string)]| "[a][b]";
    let f3 = |{a, b: _}: [{a: i64, b: i64}, {a: string, b: string}]| "[a]";
    let xs: Array<[(i64, i64), (string, string)]> = [(1, 2), ("x", "y")];
    let v: ([(i64, i64), (string, string)], bool) = ((3, 4), true);
    let ((a, b), c) = v;
    let ps: Array<([(i64, i64), (string, string)], bool)> = [((5, 6), false)];
    (
        f1((1, 2)),
        f2(("a", "b")),
        f3({a: 7, b: 8}),
        array::map(xs, |(p, q)| "[p][q]"),
        "[a][b][c]",
        array::map(ps, |((p, q), r)| "[p][q][r]")
    )
}"#,
    prints(r#"["12", "ab", "7", ["12", "xy"], "34true", ["56false"]]"#)
);

// Distinct unbound type variables in union members keep both cells during pattern typing.

run!(
    pattern_memo_preserves_distinct_unbound_tvars,
    r#"{
    let pick = |a: 'a, b: 'b, flag: bool| {
        let p: [(Array<'a>, i64), (Array<'b>, i64)] = select flag {
            true => ([a], 0),
            false => ([b], 1)
        };
        select p { ([x], _) => x, _ => a }
    };
    let r1 = select pick(1, "hi", true) {
        i64 as n => n + 10,
        string as s => str::len(s)
    };
    let r2 = select pick(1, "hi", false) {
        i64 as n => n + 10,
        string as s => str::len(s)
    };
    (r1, r2)
}"#,
    prints("[i64:11, i64:2]")
);

// A default holding a `let` over never() written by a generic helper checks and builds alike.

run!(
    default_with_generic_writer_to_never_builds,
    r#"{
    let w = |#d = {
        let mut last = never();
        let note = |z| { last <- z; z };
        (note(3), last)
    }, x: i64| (x, d);
    w(1)
}"#,
    prints("[i64:1, [i64:3, i64:3]]")
);

run!(
    hidden_default_behind_deep_typedef_chain_refused,
    r#"{
    type T0<'z> = {cb: fn(?#d: 'z, x: i64) -> string, n: i64};
    type T1<'z> = T0<'z>;
    type T2<'z> = T1<'z>;
    type T3<'z> = T2<'z>;
    type T4<'z> = T3<'z>;
    type T5<'z> = T4<'z>;
    type T6<'z> = T5<'z>;
    type T7<'z> = T6<'z>;
    type T8<'z> = T7<'z>;
    type T9<'z> = T8<'z>;
    type T10<'z> = T9<'z>;
    type T11<'z> = T10<'z>;
    type T12<'z> = T11<'z>;
    type T13<'z> = T12<'z>;
    type T14<'z> = T13<'z>;
    type T15<'z> = T14<'z>;
    type T16<'z> = T15<'z>;
    type T17<'z> = T16<'z>;
    let mk = |j: i64| -> T17<'z> {cb: |#d = 1, x: i64| cast<string>(d)$, n: 1};
    let w = mk(0);
    w.cb(7)
}"#,
    refused("defaults are only allowed on direct calls (wrap the call in a lambda)");
    FuseExpect::None
);

run!(
    hidden_default_behind_deep_typedef_chain_written_passes,
    r#"{
    type T0<'z> = {cb: fn(?#d: 'z, x: i64) -> string, n: i64};
    type T1<'z> = T0<'z>;
    type T2<'z> = T1<'z>;
    type T3<'z> = T2<'z>;
    type T4<'z> = T3<'z>;
    type T5<'z> = T4<'z>;
    type T6<'z> = T5<'z>;
    type T7<'z> = T6<'z>;
    type T8<'z> = T7<'z>;
    type T9<'z> = T8<'z>;
    type T10<'z> = T9<'z>;
    type T11<'z> = T10<'z>;
    type T12<'z> = T11<'z>;
    type T13<'z> = T12<'z>;
    type T14<'z> = T13<'z>;
    type T15<'z> = T14<'z>;
    type T16<'z> = T15<'z>;
    type T17<'z> = T16<'z>;
    let mk = |j: i64| -> T17<i64> {cb: |#d = 1, x: i64| cast<string>(d)$, n: 1};
    let w = mk(0);
    w.cb(7)
}"#,
    refused("defaults are only allowed on direct calls (wrap the call in a lambda)");
    FuseExpect::None
);

// Ordering a string against an i64 refuses directly as an ordering error.

run!(
    ordered_refusal_reports_incompatible_types,
    r#"{
    let f = |x| x < 1;
    (f(1), f("a"))
}"#,
    refused("cannot order string against i64");
    FuseExpect::None
);

// Type-test patterns cannot name a declared type variable, bounded or unbounded.

run!(
    select_bounded_tvar_type_test_refused,
    r#"{
    let f = 'b: [i64, string] |x: 'a, y: 'b| select x { 'b as _ => 1, _ => 0 };
    f(1, 2)
}"#,
    refused("a test cannot name a declared type variable ('b)");
    FuseExpect::None
);

// Exhaustive select patterns refuse dead arms and missing deep tuple cases.

run!(
    select_dead_arm_after_covering_null_refused,
    r#"{
    let f = |x: null| select x { null as _ => 0, v => v + 1 };
    f(null)
}"#,
    refused("pattern v will never match");
    FuseExpect::None
);

run!(
    select_dead_catchall_after_covering_union_refused,
    r#"{
    let f = |x: [i64, string]| select x { i64 as n => n, string as s => 0, _ => 1 };
    f(1)
}"#,
    refused("pattern _ will never match");
    FuseExpect::None
);

run!(
    select_missing_deep_tuple_case_refused,
    r#"{
    let x: [i64, (i64, (i64, i64))] = 1;
    select x { (1, (2, (3, _))) => 1, i64 as n => n }
}"#,
    refused("missing match cases");
    FuseExpect::None
);

// A guarded select over a standing scrutinee still re-evaluates its guard when guard inputs
// change, and re-tests shape when the scrutinee changes or recovers from bottom.

run!(
    guarded_select_over_standing_array_tracks_guard_and_scrutinee_changes,
    r#"{
    let c = array::iter([0, 1, 2, 3, 4, 5]);
    let mut big: Array<[i64, string]> = [10, 20, 30];
    big <- select c {
        2 => ["a", "b"],
        4 => [40, 50],
        _ => never()
    };
    let mut ok = true;
    ok <- select c { 0 => false, 2 => true, _ => never() };
    let r = select big {
        Array<i64> as [h, ..] if ok => h + c,
        _ => -1
    };
    array::group(c ~ r, |n, _| n == 6)
}"#,
    prints("[i64:10, i64:-1, i64:-1, i64:-1, i64:-1, i64:45]")
);

// A constant deref write in a select arm is warned as reading no variable, and constant arm
// action warnings describe body birth rather than cycle 0 alone.

#[tokio::test(flavor = "current_thread")]
async fn constant_arm_deref_write_and_birth_wording_warnings() -> Result<()> {
    let (tx, _rx) = mpsc::channel(100);
    let flags = CFlag::WarningsAreErrors;
    let ctx =
        TestCtx::start(config(tx, &TEST_REGISTER, vec![], |_| ())?.flags(flags.into()))
            .await?;
    for (src, warning) in [
        (
            literal!(
                "{ let mut r = 0; let mr = &mut r; let x = 0; select x { 0 => *mr <- 6, _ => never() } }"
            ),
            "this write reads no variable",
        ),
        (
            literal!(
                "{ let x = 0; select x { 0 => seq 1 { println(\"a\"); 0 }, _ => 1 } }"
            ),
            "this seq's trigger reads no variable",
        ),
    ] {
        let error = ctx.rt.compile(src).await.unwrap_err();
        let error = format!("{error:#}");
        assert!(
            error.contains(warning)
                && error.contains("taken as its body is born (the program's first cycle, or a call a seq step makes)"),
            "{error}"
        );
    }
    ctx.shutdown().await;
    Ok(())
}

// Distinct open-cell applications of a typedef with a hidden default are each judged.

run!(
    hidden_default_distinct_open_cell_typedef_apps_both_judged,
    r#"{
    type Wrap<'t> = { cb: fn(?#d: 't, x: i64) -> string };
    let f = |u: 'u, v: 'v| -> (Wrap<'u>, Wrap<'z>) {
        let w1: Wrap<'u> = { cb: |#d = u, x: i64| "[d]" };
        let w2: Wrap<'v> = { cb: |#d = v, x: i64| "[d]" };
        (w1, w2)
    };
    f(1, "hi")
}"#,
    refused("defaults are only allowed on direct calls");
    FuseExpect::None
);

// A recursive call inside a seq step evaluates cleanly without quadratic ref re-walks.

run!(
    recursive_seq_call_evaluates_deeply,
    r#"{
    let rec f = |n: i64| -> i64 seq {
        select n { 0 => 0, m => f(m - 1) + 1 }
    };
    f(80)
}"#,
    is(Value::I64(80))
);

// When a callee inside a tracked seq step rebinds to capture a new external variable,
// the enclosing tracker learns that variable and delivers its updates across runs.

run!(
    seq_step_learns_new_external_ref_when_callee_rebinds,
    r#"{
    let mut c = 0;
    c <- select c { n if n < 10 => n + 1, _ => never() };
    let mut z = 10;
    let k = |x: i64| x + 1;
    let h = |x: i64| x + z;
    let mut f = k;
    let wrap = |v: i64| f(v);
    f <- select c { 2 => h, _ => never() };
    z <- select c { 5 => 100, _ => never() };
    let go = select c { 0 | 3 | 6 => c, _ => never() };
    let r = seq go {
        wrap(1)
    };
    array::group(r, |n, _| n == 3)
}"#,
    prints("[i64:2, i64:11, i64:101]")
);

// Repeated runs of a same-cycle seq with chained lets notify #seqidle and carry let fires.

run!(
    chained_same_cycle_seq_runs_repeatedly_with_carried_lets,
    r#"{
    let mut i = 0;
    let r = seq let t = i {
        let a0 = t + 1;
        let a1 = a0 + 1;
        let a2 = a1 + 1;
        let a3 = a2 + 1;
        let a4 = a3 + 1;
        a4
    };
    i <- r ~ select i { x if x < 5 => x + 1, _ => never() };
    array::group(r, |n, _| n == 6)
}"#,
    prints("[i64:5, i64:6, i64:7, i64:8, i64:9, i64:10]")
);

// A same-cycle handoff that stops at an await step notifies #seqidle without queueing a
// spurious late fire of pc for the waiting step.

run!(
    same_cycle_seq_handoff_before_await_does_not_double_fire,
    r#"{
    let trig = array::iter([1, 2, 3]);
    let mut ticks = 10;
    ticks <- select ticks { n if n < 200 => n + 10, _ => never() };
    let r = seqq trig {
        let a = trig + 1;
        let b = a * 2;
        let c = b + 3;
        let w = await(ticks);
        c + w
    };
    array::group(r, |n, _| n == 3)
}"#,
    prints("[i64:57, i64:109, i64:161]")
);

// A select arm that only raises leaves the select's type decided by the other arms.

run!(
    raise_arm_leaves_select_decided,
    r#"{
    let x = array::iter([1, 2, 3, 4]);
    let mut seen: Array<i64> = [];
    let v = {
        catch(e) seen <- e ~ array::push(seen, 1);
        select x { 2 => error(`E(x))?, _ => x }
    };
    let r = select v { 0 => 1, n => n };
    array::group(r, |n, _| n == 3)
}"#,
    prints("[i64:1, i64:3, i64:4]")
);

// Uncaught error raised inside seq warns when WarnUnhandled is enabled.

#[tokio::test(flavor = "current_thread")]
async fn uncaught_seq_raise_warns() -> Result<()> {
    let (tx, _rx) = mpsc::channel(100);
    let flags = CFlag::WarnUnhandled | CFlag::WarningsAreErrors;
    let ctx =
        TestCtx::start(config(tx, &TEST_REGISTER, vec![], |_| ())?.flags(flags)).await?;
    let src = literal!("{ let x = 0; seq x { let r = error(`Boom)?; r } }");
    let err = format!("{:#}", ctx.rt.compile(src).await.unwrap_err());
    assert!(
        err.contains("error raised inside seq will not be caught"),
        "expected seq unhandled warning, got: {err}"
    );
    ctx.shutdown().await;
    Ok(())
}

// A recursive function whose body nests its own return type gets the infinite-type refusal,
// while an annotated named recursive type checks and evaluates.

run!(
    rec_fn_nesting_return_in_tuple_refused_as_infinite_type,
    r#"{
    let rec f = |n| select n { 0 => null, _ => (n, f(n - 1)) };
    f(3)
}"#,
    refused("declare a named recursive type");
    FuseExpect::None
);

run!(
    rec_fn_nesting_return_in_struct_refused_as_infinite_type,
    r#"{
    let rec f = |n| select n { 0 => null, _ => {v: n, next: f(n - 1)} };
    f(3)
}"#,
    refused("declare a named recursive type");
    FuseExpect::None
);

run!(
    rec_fn_nesting_return_in_array_refused_as_infinite_type,
    r#"{
    let rec f = |n| select n { 0 => null, _ => [f(n - 1)] };
    f(3)
}"#,
    refused("declare a named recursive type");
    FuseExpect::None
);

run!(
    rec_fn_nesting_return_annotated_recursive_type_runs,
    r#"{
    type P = [null, (i64, P)];
    let rec f = |n: i64| -> P select n { 0 => null, _ => (n, f(n - 1)) };
    f(3)
}"#,
    prints("[i64:3, [i64:2, [i64:1, null]]]")
);

// After a mid-cycle activation budget stop, later writes in the cut cycle do not run.

#[tokio::test(flavor = "multi_thread")]
async fn interrupted_cycle_performs_no_later_writes() -> Result<()> {
    use arcstr::ArcStr;
    use graphix_package_core::testing::{HANG_GUARD, TestCtx, config};

    let (tx, mut rx) = mpsc::channel(32);
    let flags = CFlag::FusionDisabled.into();
    let ctx =
        TestCtx::start(config(tx, &TEST_REGISTER, vec![], |_| {})?.flags(flags)).await?;
    let base = ctx.rt.control().live_activations();
    ctx.rt.control().set_activation_budget(base + 150);
    let src = ArcStr::from(
        r#"{
            let rec f = |n: i64| -> i64 select n { 0 => 0, _ => 1 + f(n - 1) };
            let i = array::iter([1, 2, 3]);
            let d = select i { 3 => 100000, _ => 5 };
            let mut last = 0;
            let big = f(d);
            last <- i;
            (i, big, last)
        }"#,
    );
    let compiled = ctx.rt.compile(src).await?;
    let id = compiled.exprs.last().unwrap().id;
    let mut seen = Vec::new();
    let deadline = tokio::time::Instant::now() + HANG_GUARD;
    while !ctx.rt.budget_aborted() && tokio::time::Instant::now() < deadline {
        while let Ok(batch) = rx.try_recv() {
            for e in batch.iter() {
                if let graphix_compiler::rt::GXEvent::Updated(eid, v) = e
                    && *eid == id
                {
                    seen.push(v.to_string());
                }
            }
        }
        tokio::time::sleep(std::time::Duration::from_millis(10)).await;
    }
    assert!(ctx.rt.budget_aborted(), "expected activation budget abort");
    assert!(
        !seen.iter().any(|s| s.contains("i64:3")),
        "cut cycle should not have produced or written cycle-3 state: {seen:?}"
    );
    drop(compiled);
    ctx.shutdown().await;
    Ok(())
}

// Writing a rigid quantifier value to a narrower outer binding suggests an escape-safe
// annotation (`Any` or a writable bound) rather than naming the rigid parameter.

run!(
    rigid_write_mismatch_suggests_any_not_quantifier,
    r#"{
    let mut y: i64 = 0;
    let f = 'a: Any |x: 'a| -> 'a { y <- x; x };
    f(1)
}"#,
    refused("declare y: Any where it is bound");
    FuseExpect::None
);

run!(
    rigid_write_mismatch_any_twin_runs,
    r#"{
    let mut y: Any = 0;
    let f = 'a: Any |x: 'a| -> 'a { y <- x; x };
    let r = f(1);
    select y { 0 => never(), v => (r, v) }
}"#,
    prints("[i64:1, i64:1]");
    FuseExpect::None
);

run!(
    rigid_write_mismatch_bounded_suggests_writable_bound,
    r#"{
    let mut y: i64 = 0;
    let f = 'a: [i64, string] |x: 'a| -> 'a { y <- x; x };
    f(1)
}"#,
    refused("declare y: [i64, string] where it is bound");
    FuseExpect::None
);

run!(
    rigid_write_mismatch_bounded_twin_runs,
    r#"{
    let mut y: [i64, string] = 0;
    let f = 'a: [i64, string] |x: 'a| -> 'a { y <- x; x };
    let r = f("ok");
    select y { 0 => never(), v => (r, v) }
}"#,
    prints(r#"["ok", "ok"]"#)
);

// Writing a decided abstract application to another application of the same abstract
// suggests the union of the two applications rather than an invariant parameter union.

run!(
    decided_abstract_write_mismatch_suggests_union_of_apps,
    r#"{
    type B<'p> = Abstract<'p>;
    let mut b: B<i64> = B(1);
    let c: B<string> = B("s");
    b <- c;
    0
}"#,
    refused("declare b: [B<i64>, B<string>] where it is bound");
    FuseExpect::None
);

run!(
    decided_abstract_write_mismatch_declared_union_runs,
    r#"{
    type B<'p> = Abstract<'p>;
    let mut b: [B<i64>, B<string>] = B(1);
    let c: B<string> = B("s");
    b <- c;
    select b { B<string> as B(s) => s, B<i64> as _ => never() }
}"#,
    is(Value::String(literal!("s")))
);

// Consumer-decided writes do not recommend a broken wider declaration.

#[tokio::test(flavor = "current_thread")]
async fn consumer_decided_write_refusal_offers_no_broken_declaration() -> Result<()> {
    let (tx, _rx) = mpsc::channel(32);
    let ctx = TestCtx::start(config(tx, &TEST_REGISTER, vec![], |_| ())?).await?;
    for src in [
        literal!(
            "{ let f = 'a: &mut [i64, null] |v: 'a| v; let mut z = never(); let r = f(&mut z); z <- \"hello\"; *r }"
        ),
        literal!(
            "{ let f = 'a: [(i64, i64), (string, string)] |v: 'a| v; let mut z = never(); let r = f((z, 1)); z <- 2.5; r }"
        ),
        literal!("{ let mut x = never(); let y = x + 1; x <- \"s\"; y }"),
    ] {
        let err = format!("{:#}", ctx.rt.compile(src).await.unwrap_err());
        assert!(
            !err.contains("declare z:") && !err.contains("declare x:"),
            "unexpected broken declaration hint: {err}"
        );
    }
    ctx.shutdown().await;
    Ok(())
}

// A recursive Cast::from_value stops cleanly at the activation budget without unwinding
// quadratic error chains.

#[tokio::test(flavor = "multi_thread")]
async fn recursive_cast_from_value_stops_at_activation_budget() -> Result<()> {
    use arcstr::ArcStr;
    use graphix_package_core::testing::{HANG_GUARD, TestCtx, config};

    let (tx, _rx) = mpsc::channel(16);
    let ctx = TestCtx::start(
        config(tx, &TEST_REGISTER, vec![], |_| {})?.flags(CFlag::FusionDisabled.into()),
    )
    .await?;
    let base = ctx.rt.control().live_activations();
    ctx.rt.control().set_activation_budget(base + 300);
    let src = ArcStr::from(
        r#"{
            type T = Abstract<i64>;
            impl Cast for T { let from_value = |v| cast<T>(v) };
            cast<T>(1)
        }"#,
    );
    let _compiled = ctx.rt.compile(src).await?;
    let deadline = tokio::time::Instant::now() + HANG_GUARD;
    while !ctx.rt.budget_aborted() && tokio::time::Instant::now() < deadline {
        tokio::time::sleep(std::time::Duration::from_millis(10)).await;
    }
    assert!(
        ctx.rt.budget_aborted(),
        "recursive Cast::from_value was not stopped by activation budget"
    );
    drop(_compiled);
    ctx.shutdown().await;
    Ok(())
}

// A refusal inside an impl method omits the redundant position-less bare origin frame.

#[tokio::test(flavor = "current_thread")]
async fn impl_method_refusal_omits_redundant_bare_origin_frame() -> Result<()> {
    let (tx, _rx) = mpsc::channel(16);
    let ctx = TestCtx::start(config(tx, &TEST_REGISTER, vec![], |_| ())?).await?;
    let src = literal!(
        "{ trait T { val m: fn(self, x: string) -> string }; \
           impl T for i64 { let m = |s, x: self| x }; \
           T::m(1, \"q\") }"
    );
    let err = ctx.rt.compile(src).await.unwrap_err();
    let bare_origins =
        err.chain().filter(|c| c.to_string().starts_with("in expr ")).count();
    assert_eq!(bare_origins, 1, "unexpected redundant Origin frame in chain: {err:?}");
    let rendered = format!("{err:?}");
    assert!(
        rendered.contains("in: let m = |s, x: self| x")
            && rendered.contains("in: |s, x: self| x"),
        "expected written source text in impl refusal frames: {rendered}"
    );
    assert!(
        !rendered.contains("let m: fn(") && !rendered.contains("|s: i64, x: i64|"),
        "unexpected synthetic annotated lambda in impl refusal frames: {rendered}"
    );
    ctx.shutdown().await;
    Ok(())
}

// A catch handler whose binder settles to Bottom warns under WarnUnhandled,
// while catches over an open callee or a raising seq do not falsely warn.

#[tokio::test(flavor = "current_thread")]
async fn silent_catch_warnings() -> Result<()> {
    let (tx, _rx) = mpsc::channel(100);
    let flags = CFlag::WarnUnhandled | CFlag::WarningsAreErrors;
    let ctx =
        TestCtx::start(config(tx, &TEST_REGISTER, vec![], |_| ())?.flags(flags)).await?;
    for src in [
        literal!("{ catch(e) println(\"[e]\"); 1 + 2 }"),
        literal!("{ let x = 0; catch(e) println(\"[e]\"); seq x { 1 + 2 } }"),
    ] {
        let err = format!("{:#}", ctx.rt.compile(src).await.unwrap_err());
        assert!(
            err.contains("catch handler hears nothing"),
            "expected silent-catch warning, got: {err}"
        );
    }
    for src in [
        literal!(
            "{ let f = |cb| { catch(e) println(\"[e]\"); cb(1) }; f(|x| error(`E(x))?) }"
        ),
        literal!("{ let x = 0; catch(e) println(\"[e]\"); seq x { error(`E)? } }"),
    ] {
        ctx.rt
            .compile(src)
            .await
            .expect("catch over throwing callee or seq should not warn");
    }
    ctx.shutdown().await;
    Ok(())
}

// An untaken select arm stays dormant while another arm runs, then wakes and
// tracks its free reads once selected.

run!(
    dormant_select_arm_wakes_on_switch,
    r#"{
    let i = array::iter([1, 2, 3, 4]);
    let flag = select i { 3 => true, 4 => true, _ => false };
    let z = 10;
    let rs = array::init(4, |_| &z);
    let ts = array::map(rs, |r| select flag { true => i, false => *r + 1 });
    array::group(ts[0]$, |n, _| n == 4)
}"#,
    prints("[i64:11, i64:11, i64:3, i64:4]")
);

// References to an interface val and the module binding implementing it
// compare equal through `==`.

run!(
    ref_equality_across_module_interface_val,
    prints("[[i64:0, true, true, i64:5, i64:5], [i64:1, true, true, i64:9, i64:9], [i64:2, true, true, i64:9, i64:9]]"),
    "/test.gx" => r#"
mod m;
let c = array::iter([0, 1, 2]);
m::set_x(select c { 0 => 9, _ => never() });
let o = &m::x;
let result = array::group((c, m::r == o, m::same(o), *m::r, *o), |n, _| n == 3)
"#,
    "/test/m.gxi" => r#"
val x: i64;
val r: &i64;
val same: fn(a: &i64) -> bool;
val set_x: fn(v: i64) -> null;
"#,
    "/test/m.gx" => r#"
let mut x = 5;
let r = &x;
let same = |a: &i64| a == &x;
let set_x = |v: i64| { x <- v; null }
"#
    ; FuseExpect::None
);

// Field reads over unions of structs, tuples, and errors, and struct-with
// over a union of structs, all fuse under #[native].

run!(
    union_struct_field_read_fuses,
    r#"{
    let g = |s: [{a: i64, b: i64}, {a: i64, c: string}]| #[native] (s.a + 1);
    let y: [{a: i64, b: i64}, {a: i64, c: string}] = {a: 5, c: "z"};
    g(y)
}"#,
    is(Value::I64(6));
    FuseExpect::Jit
);

run!(
    union_tuple_index_read_fuses,
    r#"{
    let g = |t: [(i64, i64), (i64, string, i64)]| #[native] (t.0 + 1);
    let y: [(i64, i64), (i64, string, i64)] = (5, "z", 9);
    g(y)
}"#,
    is(Value::I64(6));
    FuseExpect::Jit
);

run!(
    union_struct_with_fuses,
    r#"{
    let g = |s: [{a: i64, b: i64}, {a: string, b: i64}]| #[native] ({s with b: 3}.b);
    let y: [{a: i64, b: i64}, {a: string, b: i64}] = {a: "z", b: 9};
    g(y)
}"#,
    is(Value::I64(3));
    FuseExpect::Jit
);

run!(
    union_error_payload_read_fuses,
    r#"{
    let g = |e: [Error<`A(i64)>, Error<`B(i64)>]| #[native] select e.0 { `A(n) => n, `B(n) => n + 1 };
    let y: [Error<`A(i64)>, Error<`B(i64)>] = error(`B(5));
    g(y)
}"#,
    is(Value::I64(6));
    FuseExpect::Jit
);

// Always-stripped Qop operands settle to Bottom so never(error(..)$) and
// never(error(..)?) arms fuse natively.

run!(
    never_arm_with_always_ignored_error_fuses,
    r#"{
    let x = array::iter([1, 2, 3]);
    let w = #[native] select x { 2 => never(error(`E(x))$), _ => x };
    array::group(w, |n, _| n == 2)
}"#,
    prints("[i64:1, i64:3]");
    FuseExpect::Jit
);

run!(
    never_arm_with_always_raised_error_fuses,
    r#"{
    let x = array::iter([1, 2, 3]);
    let mut n = 0;
    let w = {
        catch(e) n <- e ~ n + 1;
        #[native] select x { 2 => never(error(`E(x))?), _ => x }
    };
    select count(x) { 3 => (w, n), _ => never() }
}"#,
    prints("[i64:3, i64:1]");
    FuseExpect::Jit
);

run!(
    never_arm_with_deferred_always_error_fuses,
    r#"{
    let x = array::iter([1, 2, 3]);
    let mut n = 0;
    let w = {
        catch(e) n <- e ~ n + 1;
        #[native] select x {
            2 => {
                let e = error(`E(x));
                never(e?)
            },
            _ => x
        }
    };
    select count(x) { 3 => (w, n), _ => never() }
}"#,
    prints("[i64:3, i64:1]");
    FuseExpect::Jit
);

run!(
    unannotated_select_always_error_arms_fuse,
    r#"{
    let x = array::iter([1, 2, 3]);
    let w = #[native] select x { 2 => error(`E(x))$, _ => x };
    array::group(w, |n, _| n == 2)
}"#,
    prints("[i64:1, i64:3]");
    FuseExpect::Jit
);

// Duplicate literal and slice prefix/suffix arms are refused as dead while
// distinct prefix and suffix arms remain live.

run!(
    repeated_literal_arm_refused,
    r#"|x: i64| select x { 1 => 0, 1 => 1, _ => 2 }"#,
    refused("will never match: nothing reaches it");
    FuseExpect::None
);

run!(
    repeated_variant_literal_across_written_test_refused,
    r#"|x: [`A(i64), `B]| select x { `A(1) => 0, `A(i64) as `A(1) => 1, _ => 2 }"#,
    refused("will never match: nothing reaches it");
    FuseExpect::None
);

run!(
    repeated_slice_prefix_arm_refused,
    r#"|x: Array<[i64, bool]>| select x { Array<i64> as [a, ..] => 0, Array<i64> as [b, ..] => 1, _ => 2 }"#,
    refused("will never match: nothing reaches it");
    FuseExpect::None
);

run!(
    repeated_slice_suffix_arm_refused,
    r#"|x: Array<i64>| select x { [.., a] => 0, [.., b] => 1, _ => 2 }"#,
    refused("will never match: nothing reaches it");
    FuseExpect::None
);

run!(
    distinct_slice_prefix_and_suffix_both_live,
    r#"{
    let f = |x: Array<i64>| select x { [1, ..] => 0, [.., 1] => 1, _ => 2 };
    (f([1, 2]), f([2, 1]), f([2, 3]))
}"#,
    prints("[i64:0, i64:1, i64:2]");
    FuseExpect::Jit
);

// Declared type variables cannot appear in written runtime type tests (bare,
// inside composites, or through type aliases), and binds extracted from `Any`
// stay `Any` without narrowing to a declared variable.

run!(
    select_declared_tvar_test_at_reference_refused,
    r#"{
    let f = |x: [(&i64, i64), i64], y: 't| select x { ('t, i64) as (a, _) => a, _ => y };
    let n = 1;
    let s = "s";
    f((&n, 1), &s)
}"#,
    refused("a test cannot name a declared type variable ('t)");
    FuseExpect::None
);

run!(
    select_declared_tvar_test_at_function_refused,
    r#"{
    let f = |x: [(i64, i64), i64], y: 't| select x { ('t, i64) as (a, _) => a, _ => y };
    let h = f((1, 1), |b: string| "[b]!");
    h("s")
}"#,
    refused("a test cannot name a declared type variable ('t)");
    FuseExpect::None
);

run!(
    select_declared_tvar_in_alias_test_refused,
    r#"{
    type Wrap<'a> = ('a, i64);
    let f = |x: Any, y: 't| select x { Wrap<'t> as (a, _) => a, _ => y };
    f((1, 2), 3)
}"#,
    refused("a test cannot name a declared type variable ('t)");
    FuseExpect::None
);

run!(
    select_declared_tvar_in_array_test_refused,
    r#"{
    let g = |x: Any, y: 't| select x { Array<'t> as a => a, _ => [y] };
    g([1], 2)
}"#,
    refused("a test cannot name a declared type variable ('t)");
    FuseExpect::None
);

run!(
    select_any_bind_narrowing_to_declared_tvar_refused,
    r#"{
    let f = |x: Any, y: 't| select x { (a, b) => { let q: 't = a; q }, _ => y };
    f((1, 2), "s")
}"#,
    refused("does not contain Any");
    FuseExpect::None
);

// A type variable appearing twice in a single decided argument widens across
// its parts in either order (tuples, structs, let-bound values, arrays).

run!(
    one_argument_repeated_tvar_widens_both_orders,
    r#"{
    let first = |p: ('a, 'a)| p.0;
    let first_s = |s: {a: 'a, b: 'a}| s.a;
    let first_a = |xs: Array<('a, 'a)>| xs[0]$.0;
    let x: [i64, null] = null;
    let t = (1, x);
    (first((1, x)), first((x, 1)), first(t), first_s({a: 1, b: x}), first_a([(1, x)]))
}"#,
    prints("[i64:1, null, i64:1, i64:1, i64:1]");
    FuseExpect::Jit
);

// Exhaustive decision lists over 11+ bool positions check without hitting a
// product-enumeration cap, and refuse both redundant catch-alls and missing cases.

run!(
    select_eleven_bool_decision_list_exhaustive,
    r#"{
    let f = |t: (bool, bool, bool, bool, bool, bool, bool, bool, bool, bool, bool)| select t {
        (true, _, _, _, _, _, _, _, _, _, _) => 1,
        (false, true, _, _, _, _, _, _, _, _, _) => 2,
        (false, false, true, _, _, _, _, _, _, _, _) => 3,
        (false, false, false, true, _, _, _, _, _, _, _) => 4,
        (false, false, false, false, true, _, _, _, _, _, _) => 5,
        (false, false, false, false, false, true, _, _, _, _, _) => 6,
        (false, false, false, false, false, false, true, _, _, _, _) => 7,
        (false, false, false, false, false, false, false, true, _, _, _) => 8,
        (false, false, false, false, false, false, false, false, true, _, _) => 9,
        (false, false, false, false, false, false, false, false, false, true, _) => 10,
        (false, false, false, false, false, false, false, false, false, false, true) => 11,
        (false, false, false, false, false, false, false, false, false, false, false) => 12
    };
    (
        f((false, false, false, false, false, false, false, false, false, false, true)),
        f((false, false, false, false, false, false, false, false, false, false, false))
    )
}"#,
    prints("[i64:11, i64:12]");
    FuseExpect::Jit
);

run!(
    select_eleven_bool_decision_list_dead_catchall_refused,
    r#"|t: (bool, bool, bool, bool, bool, bool, bool, bool, bool, bool, bool)| select t {
    (true, _, _, _, _, _, _, _, _, _, _) => 1,
    (false, true, _, _, _, _, _, _, _, _, _) => 2,
    (false, false, true, _, _, _, _, _, _, _, _) => 3,
    (false, false, false, true, _, _, _, _, _, _, _) => 4,
    (false, false, false, false, true, _, _, _, _, _, _) => 5,
    (false, false, false, false, false, true, _, _, _, _, _) => 6,
    (false, false, false, false, false, false, true, _, _, _, _) => 7,
    (false, false, false, false, false, false, false, true, _, _, _) => 8,
    (false, false, false, false, false, false, false, false, true, _, _) => 9,
    (false, false, false, false, false, false, false, false, false, true, _) => 10,
    (false, false, false, false, false, false, false, false, false, false, true) => 11,
    (false, false, false, false, false, false, false, false, false, false, false) => 12,
    _ => 0
}"#,
    refused("pattern _ will never match");
    FuseExpect::None
);

run!(
    select_eleven_bool_decision_list_missing_case_refused,
    r#"|t: (bool, bool, bool, bool, bool, bool, bool, bool, bool, bool, bool)| select t {
    (true, _, _, _, _, _, _, _, _, _, _) => 1,
    (false, true, _, _, _, _, _, _, _, _, _) => 2,
    (false, false, true, _, _, _, _, _, _, _, _) => 3,
    (false, false, false, true, _, _, _, _, _, _, _) => 4,
    (false, false, false, false, true, _, _, _, _, _, _) => 5,
    (false, false, false, false, false, true, _, _, _, _, _) => 6,
    (false, false, false, false, false, false, true, _, _, _, _) => 7,
    (false, false, false, false, false, false, false, true, _, _, _) => 8,
    (false, false, false, false, false, false, false, false, true, _, _) => 9,
    (false, false, false, false, false, false, false, false, false, true, _) => 10,
    (false, false, false, false, false, false, false, false, false, false, true) => 11
}"#,
    refused("missing match cases");
    FuseExpect::None
);

// Seq step reads close transitively over initializers of unwritten bindings
// (including static callees), and seqq captures whose closure meets a machine's
// writes become live.

run!(
    seq_derived_read_sees_own_write,
    r#"{
    let mut step = 0;
    step <- select step { n if n < 12 => n + 1, _ => never() };
    let go = select step { 2 => step, _ => never() };
    let mut a = 0;
    let f = || a * 2;
    let b = f();
    let c = b + 1;
    seq go { a <- 5; let d = c; let g = a; [d, g, c] }
}"#,
    prints("[i64:11, i64:5, i64:11]")
);

run!(
    seq_until_derived_binding_completes,
    r#"{
    let mut step = 0;
    step <- select step { n if n < 12 => n + 1, _ => never() };
    let go = select step { 2 => step, _ => never() };
    let mut busy = true;
    let idle = !busy;
    let a = seq go { busy <- false; until !busy; 1 };
    let b = seq go { busy <- false; until idle; 2 };
    let mut av = 0;
    av <- a;
    let mut bv = 0;
    bv <- b;
    select step { 12 => (av, bv), _ => never() }
}"#,
    prints("[i64:1, i64:2]")
);

run!(
    seqq_derived_capture_live_on_write,
    r#"{
    let mut step = 0;
    step <- select step { n if n < 12 => n + 1, _ => never() };
    let go = select step { 1 => step, _ => never() };
    let nxt = step >= 5;
    let mut a = 0;
    let b = a * 2;
    seqq go { a <- 5; until live(nxt); let d = b; let g = a; [d, g] }
}"#,
    prints("[i64:10, i64:5]")
);

// Pure core-trait hooks write nothing, and untraced dynamic calls only taint
// seqq captures whose read closure reaches a binding written by some lambda.

run!(
    seqq_dynamic_struct_call_keeps_captures,
    r#"{
    let mut step = 0;
    step <- select step { n if n < 16 => n + 1, _ => never() };
    let go = select step { 1 | 2 => step, _ => never() };
    let x = step * 10;
    let ready = step >= 8;
    let h = {f: |a: i64| a + 1};
    let out = seqq go {
        until live(ready);
        let c = h.f(0);
        [go, c, x]
    };
    array::group(out, |n, _| n == 2)
}"#,
    prints("[[i64:1, i64:1, i64:10], [i64:2, i64:1, i64:20]]")
);

run!(
    seqq_select_callee_keeps_top_level_written_captures,
    r#"{
    let b = true;
    let g = select b { true => |x: i64| x + 1, false => |x: i64| x + 2 };
    let mut step = 0;
    step <- select step { n if n < 16 => n + 1, _ => never() };
    let go = select step { 1 | 2 | 3 => step, _ => never() };
    let mut k = 0;
    k <- go ~ k + 10;
    let ready = step >= 8;
    let out = seqq go {
        until live(ready);
        let a = g(go);
        (a, k)
    };
    array::group(out, |n, _| n == 3)
}"#,
    prints("[[i64:2, i64:0], [i64:3, i64:10], [i64:4, i64:20]]")
);

run!(
    seqq_pure_display_hook_keeps_captures_even_with_lambda_writer,
    r#"{
    type W = Abstract<i64>;
    impl Display for W { let fmt = |w| "W" };
    let mut step = 0;
    step <- select step { n if n < 16 => n + 1, _ => never() };
    let go = select step { 1 | 2 => step, _ => never() };
    let mut x = 0;
    x <- go ~ x + 10;
    let unused_writer = |v: i64| { x <- v; 0 };
    let ready = step >= 8;
    let out = seqq go {
        until live(ready);
        let c = "[W(go)]";
        (c, go, x)
    };
    let _ = unused_writer;
    array::group(out, |n, _| n == 2)
}"#,
    prints("[[\"W\", i64:1, i64:0], [\"W\", i64:2, i64:10]]")
);

run!(
    seqq_dynamic_call_taints_only_lambda_written_captures,
    r#"{
    let mut step = 0;
    step <- select step { n if n < 16 => n + 1, _ => never() };
    let go = select step { 1 | 2 => step, _ => never() };
    let mut a = 0;
    let derived = a * 2;
    let mut z = 0;
    z <- go ~ z + 10;
    let writer = |v: i64| { a <- v; v };
    let h = {f: writer};
    let ready = step >= 8;
    let out = seqq go {
        until live(ready);
        let _ = h.f(go * 5);
        [derived, z]
    };
    array::group(out, |n, _| n == 2)
}"#,
    prints("[[i64:10, i64:0], [i64:20, i64:10]]")
);

run!(
    seq_step_local_bind_not_expanded_after_sleep,
    r#"{
    let mut step = 0;
    step <- select step { n if n < 12 => n + 1, _ => never() };
    let go = select step { 1 => step, _ => never() };
    let mut a = 1;
    let r_snap = seq go { let snap = a * 2; a <- 5; (snap, step) };
    let mut a2 = 1;
    let r_lit = seq go { let snap = 2; a2 <- 5; (snap, step) };
    (r_snap, r_lit)
}"#,
    prints("[[i64:2, i64:2], [i64:2, i64:2]]")
);

run!(
    seqq_dynamic_call_does_not_leak_seq_local_into_outer_write,
    r#"{
    let mut step = 0;
    step <- select step { n if n < 16 => n + 1, _ => never() };
    let go = select step { 1 | 2 => step, _ => never() };
    let mut a = 0;
    let mut z = 0;
    z <- go ~ z + 10;
    let writer = |v: i64| {
        let _ = seq v { let a = 1; a };
        a <- v;
        v
    };
    let h = {f: writer};
    let ready = step >= 8;
    let out = seqq go {
        until live(ready);
        let _ = h.f(go * 5);
        [a, z]
    };
    array::group(out, |n, _| n == 2)
}"#,
    prints("[[i64:5, i64:0], [i64:10, i64:10]]")
);

#[tokio::test]
async fn bind_reads_survives_warm_image_round_trip() -> Result<()> {
    let prog = r#"
let mut step = 0;
step <- select step { n if n < 12 => n + 1, _ => never() };
let mut a = 0;
let b = a * 2;
let run_seq = |g: i64| seq g { a <- 5; let d = b; [d, a] };
let mut fv: fn(g: i64) -> Array<i64> = never();
fv <- select step { 2 => step ~ run_seq, _ => never() };
let go = select step { 3 => step, _ => never() };
fv(go)
"#;
    let (reg_tx, _reg_rx) = oneshot::channel();
    let (prog_tx, prog_rx) = oneshot::channel();
    let (tx, mut cold_rx) = mpsc::channel(32);
    let cold = TestCtx::start(
        config(tx, TEST_REGISTER, vec![], |_| {})?
            .registration(RegistrationImage::save(reg_tx))
            .program(Load::Text(ArcStr::from(prog)))
            .program_image(prog_tx),
    )
    .await?;
    let _cold_prog = cold.rt.program().await?.expect("cold program");
    let image = prog_rx.await??.image;
    let (tx, mut warm_rx) = mpsc::channel(32);
    let warm = TestCtx::start(
        config(tx, TEST_REGISTER, vec![], |_| {})?
            .registration(RegistrationImage::load(image)),
    )
    .await?;
    assert!(warm.rt.env_stats().await?.restored);
    let _warm_prog = warm.rt.program().await?.expect("warm program");
    async fn settle_last(
        rt: &graphix_compiler::rt::GXHandle,
        rx: &mut mpsc::Receiver<poolshark::global::GPooled<Vec<GXEvent>>>,
    ) -> Result<Value> {
        let mut last = None;
        let mut take = |mut batch: poolshark::global::GPooled<Vec<GXEvent>>| {
            for ev in batch.drain(..) {
                if let GXEvent::Updated(_, v) = ev {
                    last = Some(testing::data(v));
                }
            }
        };
        let settled = tokio::time::timeout(testing::HANG_GUARD, rt.wait_settled());
        tokio::pin!(settled);
        loop {
            tokio::select! {
                r = &mut settled => {
                    r??;
                    break;
                }
                batch = rx.recv() => match batch {
                    None => break,
                    Some(batch) => take(batch),
                },
            }
        }
        while let Ok(batch) = rx.try_recv() {
            take(batch);
        }
        Ok(last.expect("settled root value"))
    }
    let cold_v = settle_last(&cold.rt, &mut cold_rx).await?;
    let warm_v = settle_last(&warm.rt, &mut warm_rx).await?;
    assert_eq!(cold_v.to_string(), "[i64:10, i64:5]");
    assert_eq!(warm_v.to_string(), "[i64:10, i64:5]");

    let followup = literal!("let go2 = 1; seq go2 { a <- 7; let d2 = b; [d2, a] }");
    let c2 = cold.rt.compile(followup.clone()).await?;
    let w2 = warm.rt.compile(followup).await?;
    let cv2 =
        testing::next_update(&cold.rt, &mut cold_rx, c2.exprs.last().unwrap().id).await?;
    let wv2 =
        testing::next_update(&warm.rt, &mut warm_rx, w2.exprs.last().unwrap().id).await?;
    assert_eq!(cv2.to_string(), "[i64:14, i64:7]");
    assert_eq!(wv2.to_string(), "[i64:14, i64:7]");
    cold.shutdown().await;
    warm.shutdown().await;
    Ok(())
}

// Overwriting or reloading a function while a seq step's call through it is
// pending re-issues the pending step on the replacement instance (with birth
// and fresh frame) rather than wedging the seq.

run!(
    seq_step_fn_write_while_pending_reissues_on_replacement,
    r#"{
    let mut step = 0;
    step <- select step { n if n < 24 => n + 1, _ => never() };
    let slow1 = |x: i64| seq x { until live(step) >= x + 4; x };
    let slow2 = |x: i64| seq x { until live(step) >= x + 6; x + 1000 };
    let mut fv = slow1;
    fv <- select step { 2 => step ~ slow2, _ => never() };
    let go = select step { 1 => step, 12 => step, _ => never() };
    let r = seq go { let a = fv(go); a + 1 };
    array::group(r, |n, _| n == 2)
}"#,
    prints("[i64:1002, i64:1013]")
);

run!(
    seq_step_dynamic_module_reload_while_pending_reissues,
    r#"{
    let mut step = 0;
    step <- select step { n if n < 30 => n + 1, _ => never() };
    let ver = select step { 0 | 1 => 0, _ => 1 };
    let st = mod foo dynamic {
        sig { use core; use super::step; val slow: fn(x: i64) -> i64 };
        source "let slow = |x| seq x { until live(step) >= x + 5; x + [uniq(ver)] * 1000 }"
    };
    let go = select step { 1 => step, 14 => step, _ => never() };
    let r = seq go { let a = foo::slow(go); a + 1 };
    let _ = st;
    array::group(r, |n, _| n == 2)
}"#,
    prints("[i64:1002, i64:1015]")
);

run!(
    seq_step_fn_write_sync_replacement_while_pending_answers,
    r#"{
    let mut step = 0;
    step <- select step { n if n < 20 => n + 1, _ => never() };
    let slow1 = |x: i64| seq x { until live(step) >= x + 5; x };
    let fast2 = |x: i64| x + 500;
    let mut fv = slow1;
    fv <- select step { 2 => step ~ fast2, _ => never() };
    let go = select step { 1 => step, 10 => step, _ => never() };
    let r = seq go { let a = fv(go); a + 1 };
    array::group(r, |n, _| n == 2)
}"#,
    prints("[i64:502, i64:511]")
);

run!(
    seq_step_fn_repeated_overwrite_while_pending_reissues,
    r#"{
    let mut step = 0;
    step <- select step { n if n < 24 => n + 1, _ => never() };
    let slow1 = |x: i64| seq x { until live(step) >= x + 5; x };
    let slow2 = |x: i64| seq x { until live(step) >= x + 6; x + 1000 };
    let slow3 = |x: i64| seq x { until live(step) >= x + 7; x + 2000 };
    let mut fv = slow1;
    fv <- select step { 2 => step ~ slow2, 3 => step ~ slow3, _ => never() };
    let go = select step { 1 => step, 12 => step, _ => never() };
    let r = seq go { let a = fv(go); a + 1 };
    array::group(r, |n, _| n == 2)
}"#,
    prints("[i64:2002, i64:2013]")
);

run!(
    seq_step_fn_bottom_then_same_fn_returns_while_pending_reissues,
    r#"{
    let mut step = 0;
    step <- select step { n if n < 24 => n + 1, _ => never() };
    let slow1 = |x: i64| seq x { until live(step) >= x + 5; x + 100 };
    let fv = select step { 2 => never(), _ => slow1 };
    let go = select step { 1 => step, 12 => step, _ => never() };
    let r = seq go { let a = fv(go); a + 1 };
    array::group(r, |n, _| n == 2)
}"#,
    prints("[i64:102, i64:113]")
);

// Written bindings whose initializer is bottom (including seq lowering result
// cells) reset to bottom at step birth so callee and callback seqs agree with
// inline seqs across runs.

run!(
    seq_step_callee_pair_of_seqs_resets_slow_result_on_birth,
    r#"{
    let mut step = 0;
    step <- select step { n if n < 40 => n + 1, _ => never() };
    let mut go = 0;
    go <- select step { 1 | 10 | 20 => step, _ => never() };
    let pair = |x: i64| (seq x { until live(step) > x + 4; x * 2 }, seq x { x * 3 });
    let r = seq go { let p = pair(go); p };
    array::group(r, |n, _| n == 3)
}"#,
    prints("[[i64:0, i64:0], [i64:20, i64:30], [i64:40, i64:60]]")
);

run!(
    seq_step_collection_callback_seq_resets_result_on_birth,
    r#"{
    let mut step = 0;
    step <- select step { n if n < 40 => n + 1, _ => never() };
    let mut go = 0;
    go <- select step { 10 | 20 => step, _ => never() };
    let r = seq go {
        let xs = array::map([go, go + 1], |x| seq x { until live(step) > x + 2; x * 2 });
        xs
    };
    array::group(r, |n, _| n == 3)
}"#,
    prints("[[i64:0, i64:2], [i64:20, i64:22], [i64:40, i64:42]]")
);

// Strict wake-fires-nothing rule: banked `~` pays only on an actual firing of
// its argument (never on a quiet/MOVED arrival) and drops its debt on sleep,
// and `ConnectDeref` drops any pending pre-arrival write on sleep.

run!(
    banked_sample_drops_debt_on_sleep_and_does_not_pay_at_wake,
    r#"{
    let clk = array::iter([0, 1, 2, 3, 4, 5, 6, 7, 8, 9]);
    let mut late_asleep = never<i64>();
    late_asleep <- select clk { 3 => 42, _ => never() };
    let mut late_after = never<i64>();
    late_after <- select clk { 7 => 99, _ => never() };
    let mut is_on = true;
    is_on <- select clk { 1 => false, 5 => true, _ => never() };
    let mut w1 = 0;
    let mut w2 = 0;
    let cw1 = count(w1);
    let cw2 = count(w2);
    let _ = select is_on {
        true => {
            w1 <- once(clk) ~ late_asleep;
            w2 <- once(clk) ~ late_after;
            0
        },
        false => 1
    };
    select clk { 9 => (w1, cw1, w2, cw2), _ => never() }
}"#,
    prints("[i64:0, i64:1, i64:0, i64:1]")
);

run!(
    banked_sample_does_not_pay_on_moved_arrival_outside_arm,
    r#"{
    let clk = array::iter(array::init(12, |i| i));
    let mut late = never<i64>();
    late <- select clk { 3 => 42, 9 => 100, _ => never() };
    let mut sel = 0;
    sel <- select clk { 1 => 1, 5 => 0, _ => never() };
    let r = select sel { 0 => &(late + 1), _ => &(late + 100) };
    let holder = once(r);
    let s = once(clk) ~ *holder;
    let mut w = 0;
    w <- s;
    let cw = count(w);
    let snap = select clk { 7 | 11 => (w, cw), _ => never() };
    array::group(snap, |n, _| n == 2)
}"#,
    prints("[[i64:0, i64:1], [i64:101, i64:2]]")
);

run!(
    banked_sample_outside_arm_via_closure_not_paid_by_wake,
    r#"{
    let mut step = 0;
    step <- select step { n if n < 10 => n + 1, _ => never() };
    let is_on = select step { 0 | 1 | 7 | 8 | 9 => true, _ => false };
    let mut src: i64 = never();
    src <- select step { 4 => 100, _ => never() };
    let mut h: fn(a: i64) -> i64 = never();
    let _ = select is_on {
        true => { let y = src + 1; h <- once(is_on) ~ (|a: i64| a + y); count(is_on) },
        false => 0
    };
    let e = select step { 3 => step, _ => never() };
    let s = e ~ h(1);
    let plain = h(1);
    let mut writes = 0;
    writes <- s ~ writes + 1;
    let mut pw = 0;
    pw <- plain ~ pw + 1;
    select step { 10 => (writes, pw), _ => never() }
}"#,
    prints("[i64:0, i64:0]")
);

run!(
    connect_deref_drops_pending_write_on_sleep,
    r#"{
    let clk = array::iter([0, 1, 2, 3, 4, 5, 6, 7, 8, 9]);
    let mut x = 0;
    let mut y = 0;
    let cx = count(x);
    let cy = count(y);
    let mut rx: &mut i64 = never();
    rx <- select clk { 3 => &mut x, _ => never() };
    let mut ry: &mut i64 = never();
    ry <- select clk { 7 => &mut y, _ => never() };
    let mut is_on = true;
    is_on <- select clk { 1 => false, 5 => true, _ => never() };
    let _ = select is_on {
        true => {
            *rx <- once(clk) ~ 77;
            *ry <- once(clk) ~ 88;
            0
        },
        false => 1
    };
    select clk { 9 => (x, cx, y, cy), _ => never() }
}"#,
    prints("[i64:0, i64:1, i64:0, i64:1]")
);

// Pre-arrival `*r <- v` unifies absent and initial delivered-bottom across
// `let`, formal parameters, and `select .. never()`, while post-arrival bottom
// still drops writes.

run!(
    connect_deref_prearrival_write_unified_across_let_formal_and_select_never,
    r#"{
    let mut step = 0;
    step <- select step { s if s < 8 => s + 1, _ => never() };
    let mut a = 0;
    let mut b = 0;
    let mut c = 0;
    let mut d = 0;
    let mut ra = never<&mut i64>();
    let mut rb = never<&mut i64>();
    ra <- select step { 3 => step ~ &mut a, _ => never() };
    rb <- select step { 3 => step ~ &mut b, _ => never() };
    let rc = select step { k if k >= 4 => k ~ &mut c, _ => never() };
    let go = select step { 4 => null, _ => never() };
    let rd = go ~ &mut d;
    let v = select step { 1 => step * 10, _ => never() };
    { let r = ra; *r <- v };
    let f = |r: &mut i64| { *r <- v; 0 };
    let _ = f(rb);
    *rc <- v;
    *rd <- v;
    select step { 8 => (a, b, c, d), _ => never() }
}"#,
    prints("[i64:10, i64:10, i64:10, i64:10]")
);

run!(
    connect_deref_post_arrival_bottom_still_drops_writes,
    r#"{
    let mut step = 0;
    step <- select step { s if s < 10 => s + 1, _ => never() };
    let mut x = 1;
    let mut y = 1;
    let mut k: [&mut i64, null] = &mut x;
    k <- select step { 2 => null, 6 => &mut y, _ => never() };
    let wk = k$;
    *wk <- select step { 4 => 99, _ => never() };
    select step { 9 => (x, y), _ => never() }
}"#,
    prints("[i64:1, i64:1]")
);

// `==` and `!=` over references subscribe to operand reference cells' moves so
// comparisons over held copies stay consistent with `*held` and live refs.

run!(
    ref_eq_and_ne_over_held_copy_tracks_moving_place,
    r#"{
    let mut step = 0;
    step <- select step { s if s < 8 => s + 1, _ => never() };
    let a = [10, 20, 30];
    let mut i = 0;
    let r = &a[i];
    let mut held: &i64 = never();
    held <- once(r);
    i <- (select step { 3 => null, _ => never() }) ~ 2;
    let eq_copy = held == &a[0];
    let ne_copy = held != &a[0];
    let eq_live = r == &a[0];
    let tup_copy = (held, 1) == (&a[0], 1);
    select step { 6 => (i, *held, eq_live, eq_copy, ne_copy, tup_copy), _ => never() }
}"#,
    prints("[i64:2, i64:30, false, false, true, false]")
);

run!(
    ref_eq_over_held_copy_recomputes_quietly_on_arm_wake,
    r#"{
    let mut step = 0;
    step <- select step { s if s < 10 => s + 1, _ => never() };
    let a = [10, 20, 30];
    let mut i = 0;
    let r = &a[i];
    let mut held: &i64 = never();
    held <- once(r);
    let mut is_on = true;
    is_on <- select step { 2 => false, 6 => true, _ => never() };
    i <- select step { 4 => 2, _ => never() };
    let mut hits = 0;
    let res = select is_on {
        true => {
            let eq = held == &a[0];
            hits <- eq ~ hits + 1;
            eq
        },
        false => true
    };
    select step { 9 => (res, hits), _ => never() }
}"#,
    prints("[false, i64:1]")
);

run!(
    ref_eq_does_not_fire_on_in_place_referent_write,
    r#"{
    let mut step = 0;
    step <- select step { s if s < 8 => s + 1, _ => never() };
    let mut a = [10, 20, 30];
    let i = 0;
    let r = &a[i];
    let mut held: &i64 = never();
    held <- once(r);
    a <- select step { 3 => [99, 20, 30], _ => never() };
    let eq_live = r == &a[0];
    let eq_copy = held == &a[0];
    let eq_static = &a[0] == &a[0];
    let hits_live = count(eq_live);
    let hits_copy = count(eq_copy);
    let hits_static = count(eq_static);
    select step { 6 => (*held, eq_live, eq_copy, eq_static, hits_live, hits_copy, hits_static), _ => never() }
}"#,
    prints("[i64:99, true, true, true, i64:1, i64:1, i64:1]")
);

run!(
    ref_eq_before_byref_in_same_block_tracks_move,
    r#"{
    let mut step = 0;
    step <- select step { s if s < 10 => s + 1, _ => never() };
    let a = [10, 20, 30];
    let mut i = 0;
    let mut held: &i64 = never();
    let eq_copy = held == &a[0];
    let hits = count(eq_copy);
    let r = &a[i];
    held <- once(r);
    i <- select step { 4 => 2, _ => never() };
    select step { 8 => (i, *held, eq_copy, hits), _ => never() }
}"#,
    prints("[i64:2, i64:30, false, i64:2]")
);

// `let rec` refuses direct self-calls outside every `select` arm, nested
// lambda, and `seq` step (naming `select` as what ends a recursion).

run!(
    let_rec_unguarded_self_call_refused,
    r#"{
    type N = {v: i64, next: [N, null]};
    let rec walk = |n: N| -> null { let _ = n.v; walk(n.next$) };
    let l: N = {v: 1, next: null};
    walk(l)
}"#,
    refused("guard the recursive call in a `select` arm");
    FuseExpect::None
);

run!(
    let_rec_unguarded_aliased_self_call_refused,
    r#"{
    let rec f = |n: i64| -> i64 { let g = f; g(n - 1) };
    f(3)
}"#,
    refused("guard the recursive call in a `select` arm");
    FuseExpect::None
);

run!(
    let_rec_unguarded_self_call_in_select_scrutinee_refused,
    r#"{
    let rec f = |n: i64| -> i64 select f(n) { 0 => 0, _ => 1 };
    f(3)
}"#,
    refused("guard the recursive call in a `select` arm");
    FuseExpect::None
);

run!(
    let_rec_guarded_in_select_nested_lambda_seq_and_collection_allowed,
    r#"{
    type T = Array<T>;
    let rec sum_tree = |t: T| -> i64 1 + array::fold(array::map(t, sum_tree), 0, |a, b| a + b);
    let rec down = |n: i64| -> i64 select n { 0 => 0, _ => n + down(n - 1) };
    let rec delayed = |n: i64| -> i64 {
        let th = |_| select n { 0 => 0, _ => delayed(n - 1) + 1 };
        th(0)
    };
    let rec shadow = |shadow: fn(x: i64) -> i64| -> i64 shadow(9);
    let rec step_rec = |n: i64| -> i64 seq n { select n { 0 => 0, _ => step_rec(n - 1) + 2 } };
    (sum_tree([[], [[]]]), down(4), delayed(3), shadow(|x| x + 1), step_rec(2))
}"#,
    prints("[i64:4, i64:10, i64:3, i64:10, i64:4]")
);

// Static instance sharing keys on `(FnArgIdentity, parameter types)` with a
// depth cap falling back to lazy edges past the cap, so nested generic impl
// re-entry fuses natively while type-growing polymorphic recursion terminates.

run!(
    generic_impl_reentry_fuses_native_across_nested_arrays,
    r#"{
    trait Total { val total: fn(self) -> i64 };
    impl Total for i64 { let total = |s| s };
    impl<'a: Total> Total for Array<'a> {
        let total = |s| array::fold(s, 0, |acc, e| acc + Total::total(e))
    };
    let one = |xs: Array<i64>| #[native] Total::total(xs);
    let two = |xs: Array<Array<i64>>| #[native] Total::total(xs);
    let three = |xs: Array<Array<Array<i64>>>| #[native] Total::total(xs);
    (one([1, 2, 3]), two([[1, 2], [3]]), three([[[1], [2]], [[3]]]))
}"#,
    prints("[i64:6, i64:6, i64:6]")
);

run!(
    polymorphic_type_growing_recursion_hits_cap_and_falls_back_lazily,
    r#"{
    trait Grow { val grow: fn(self, n: i64) -> i64 };
    impl Grow for i64 {
        let grow = |s, n| select n { 0 => 0, _ => 1 + Grow::grow([s], n - 1) }
    };
    impl<'a: Grow> Grow for Array<'a> {
        let grow = |s, n| select n { 0 => 0, _ => 1 + Grow::grow([s], n - 1) }
    };
    Grow::grow(1, 20)
}"#,
    is(Value::I64(20));
    FuseExpect::None
);

// `#[pure]` (including `Eq`/`Ord`/`Display`/`Cast` methods) refuses bodies
// that capture a binding something writes (`connect_targets`), directly or
// through a callee, while still admitting unwritten captures.

run!(
    pure_core_ord_impl_reading_written_binding_refused,
    r#"{
    type K = Abstract<i64>;
    let mut flip = false;
    impl Ord for K {
        let cmp = |a, b| select (flip, a.0 < b.0, a.0 > b.0) {
            (false, true, _) => `Less,
            (false, _, true) => `Greater,
            (true, true, _) => `Greater,
            (true, _, true) => `Less,
            _ => `Equal
        }
    };
    flip <- true;
    K(1) < K(2)
}"#,
    refused("reads a written binding");
    FuseExpect::None;
    build_only
);

run!(
    pure_core_eq_via_helper_reading_written_binding_refused,
    r#"{
    type K = Abstract<i64>;
    let mut flip = false;
    let norm = |x: i64| select flip { true => -x, false => x };
    impl Eq for K { let eq = |a, b| norm(a.0) == norm(b.0) };
    flip <- true;
    K(1) == K(1)
}"#,
    refused("reads a written binding");
    FuseExpect::None;
    build_only
);

run!(
    pure_function_reading_written_binding_refused,
    r#"{
    let mut bias = 0;
    #[pure]
    let f = |x: i64| x + bias;
    bias <- 1;
    f(2)
}"#,
    refused("reads a written binding");
    FuseExpect::None;
    build_only
);

run!(
    pure_core_ord_impl_reading_binding_written_inside_later_lambda_refused,
    r#"{
    type C = Abstract<i64>;
    let mut r = 1;
    impl Ord for C {
        let cmp = |a, b| select (a.0 * r < b.0 * r, a.0 * r > b.0 * r) {
            (true, _) => `Less,
            (_, true) => `Greater,
            _ => `Equal
        }
    };
    let mk = |v: i64| { r <- v; v };
    (mk(-1), C(1) < C(2))
}"#,
    refused("reads a written binding");
    FuseExpect::None;
    build_only
);

run!(
    pure_fn_reading_binding_written_only_inside_another_lambda_refused,
    r#"{
    let mut r = 1;
    #[pure]
    let f = |x: i64| x + r;
    let w = |v: i64| { r <- v; v };
    (w(2), f(3))
}"#,
    refused("reads a written binding");
    FuseExpect::None;
    build_only
);

run!(
    pure_core_impl_reading_unwritten_binding_allowed,
    r#"{
    type K = Abstract<i64>;
    let factor = 2;
    impl Eq for K { let eq = |a, b| a.0 * factor == b.0 * factor };
    (K(3) == K(3), K(3) == K(4))
}"#,
    prints("[true, false]")
);

run!(
    pure_core_eq_impl_reading_derived_written_binding_refused,
    r#"{
    type C = Abstract<i64>;
    let mut a = 0;
    let b = a % 2;
    impl Eq for C { let eq = |x, y| (x.0 * b) == (y.0 * b) };
    a <- 1;
    C(1) == C(2)
}"#,
    refused("reads a written binding");
    FuseExpect::None;
    build_only
);

run!(
    pure_core_eq_impl_reading_deref_of_ref_refused,
    r#"{
    type C = Abstract<i64>;
    let mut seed = 0;
    let r = &mut seed;
    impl Eq for C { let eq = |x, y| (x.0 * *r) == (y.0 * *r) };
    *r <- 1;
    C(1) == C(2)
}"#,
    refused("reads a written binding");
    FuseExpect::None;
    build_only
);

run!(
    pure_core_ord_impl_reading_aliased_ref_slot_refused,
    r#"{
    type C = Abstract<i64>;
    let a = 0;
    let seed = 0;
    let mut r_slot: &i64 = &seed;
    let r = r_slot;
    impl Ord for C {
        let cmp = |x, y| select (x.0 * *r, y.0 * *r) {
            (p, q) if p < q => `Less,
            (p, q) if p > q => `Greater,
            _ => `Equal
        }
    };
    let mk = |v: i64| { let y = 1 - 2 * (a % 2); r_slot <- once(&y); y + v };
    (mk(1), {0 => 1, C(1) => 2, C(30) => 3})
}"#,
    refused("reads a written binding");
    FuseExpect::None;
    build_only
);

run!(
    pure_core_eq_impl_comparing_refs_refused,
    r#"{
    type C = Abstract<i64>;
    let x = 0;
    let y = 0;
    let r1 = &x;
    let r2 = &y;
    impl Eq for C { let eq = |a, b| (r1 == r2) && a.0 == b.0 };
    C(1) == C(1)
}"#,
    refused("reads a written binding");
    FuseExpect::None;
    build_only
);

run!(
    pure_fn_reading_stateful_init_binding_refused,
    r#"{
    let a = 0;
    let c = count(a);
    #[pure]
    let f = |x: i64| x + c;
    f(1)
}"#,
    refused("reads a written binding");
    FuseExpect::None;
    build_only
);

run!(
    pure_fn_reading_user_stateful_helper_init_refused,
    r#"{
    let h = |x: i64| count(x);
    let c = h(0);
    #[pure]
    let f = |x: i64| x + c;
    f(1)
}"#,
    refused("reads a written binding");
    FuseExpect::None;
    build_only
);

run!(
    pure_fn_reading_select_bind_of_written_refused,
    r#"{
    let mut a = 0;
    let res = select a {
        n => {
            #[pure]
            let f = |x: i64| x + n;
            f(1)
        }
    };
    a <- 1;
    res
}"#,
    refused("reads a written binding");
    FuseExpect::None;
    build_only
);

run!(
    pure_fn_reading_catch_binder_refused,
    r#"{
    let mut out: Any = null;
    catch(e) {
        #[pure]
        let f = |x: i64| (x, e);
        out <- f(1)
    };
    let _: i64 = error(`E)?;
    out
}"#,
    refused("reads a written binding");
    FuseExpect::None;
    build_only
);

run!(
    pure_fn_reading_pure_hook_result_over_constants_allowed,
    r#"{
    type K = Abstract<i64>;
    impl Eq for K { let eq = |a, b| a.0 == b.0 };
    let eq = K(1) == K(2);
    #[pure]
    let f = |x: i64| (x == 1) == eq;
    f(2)
}"#,
    is(Value::Bool(true))
);

run!(
    pure_fn_reading_pure_hook_result_over_written_refused,
    r#"{
    type K = Abstract<i64>;
    impl Eq for K { let eq = |a, b| a.0 == b.0 };
    let mut a = 0;
    let eq = K(a) == K(2);
    #[pure]
    let f = |x: i64| (x == 1) == eq;
    a <- 1;
    f(2)
}"#,
    refused("reads a written binding");
    FuseExpect::None;
    build_only
);

// Core-trait impls refuse direct self-dispatch (`a == b`, `a < b`, `"[w]"`)
// naming `{param}.0`, allow structural recursion in `select` arms, and hash
// the payload when `Eq::hash` returns `self`.

run!(
    core_eq_self_recursion_refused_naming_field_zero,
    r#"{
    type W = Abstract<i64>;
    impl Eq for W { let eq = |a, b| a == b };
    W(1) == W(1)
}"#,
    refused("a.0");
    FuseExpect::None
);

run!(
    core_ord_self_recursion_in_scrutinee_refused,
    r#"{
    type W = Abstract<i64>;
    impl Ord for W {
        let cmp = |a, b| select (a < b, a > b) {
            (true, _) => `Less,
            (_, true) => `Greater,
            _ => `Equal
        }
    };
    W(1) < W(2)
}"#,
    refused("a.0");
    FuseExpect::None
);

run!(
    core_display_self_recursion_refused,
    r#"{
    type W = Abstract<i64>;
    impl Display for W { let fmt = |w| "W([w])" };
    "[W(1)]"
}"#,
    refused("w.0");
    FuseExpect::None
);

run!(
    core_recursive_tree_eq_and_display_in_select_arm_allowed,
    r#"{
    type Tree = Abstract<[`Leaf(i64), `Branch(Tree, Tree)]>;
    impl Eq for Tree {
        let eq = |a, b| select (a.0, b.0) {
            (`Leaf(x), `Leaf(y)) => x == y,
            (`Branch(l1, r1), `Branch(l2, r2)) => l1 == l2 && r1 == r2,
            _ => false
        }
    };
    impl Display for Tree {
        let fmt = |t| select t.0 {
            `Leaf(x) => "[x]",
            `Branch(l, r) => "([l],[r])"
        }
    };
    let t1 = Tree(`Branch(Tree(`Leaf(1)), Tree(`Leaf(2))));
    let t2 = Tree(`Branch(Tree(`Leaf(1)), Tree(`Leaf(2))));
    let t3 = Tree(`Branch(Tree(`Leaf(1)), Tree(`Leaf(3))));
    (t1 == t2, t1 == t3, "[t1]")
}"#,
    prints("[true, false, \"(1,2)\"]")
);

run!(
    core_hash_returning_self_hashes_payload_without_wedging,
    r#"{
    type W = Abstract<i64>;
    impl Eq for W { let eq = |a, b| a.0 == b.0; let hash = |w| w };
    array::len(array::dedup([W(1), W(2), W(1)]))
}"#,
    is(Value::I64(2));
    FuseExpect::None
);

// Dynamic module `sig` trait default bodies compile and check once with the
// `mod` statement in the `sig`'s env, and splice into loads without defaults.

run!(
    dynamic_sig_trait_default_type_error_refused_by_check,
    r#"{
    let st = mod m dynamic {
        sig {
            trait T {
                val m: fn(self) -> i64;
                val d: fn(self) -> i64 = |s| T::m(s) + "x"
            };
            impl T for i64;
            val v: i64
        };
        source "impl T for i64 { let m = |s| s }; let v = T::d(5)"
    };
    (st, m::v)
}"#,
    refused("cannot compute");
    FuseExpect::None
);

run!(
    dynamic_sig_trait_default_undefined_name_refused_by_check,
    r#"{
    let st = mod m dynamic {
        sig {
            trait T {
                val m: fn(self) -> i64;
                val d: fn(self) -> i64 = |s| nosuch(T::m(s))
            };
            impl T for i64;
            val v: i64
        };
        source "impl T for i64 { let m = |s| s }; let v = T::d(5)"
    };
    (st, m::v)
}"#,
    refused("nosuch not defined");
    FuseExpect::None
);

run!(
    dynamic_sig_trait_default_uses_host_scope_and_survives_reload,
    r#"{
    let mut step = 0;
    step <- select step { s if s < 6 => s + 1, _ => never() };
    let src = select step {
        0 => "type C = Abstract<i64>; impl Sh for C { let sh = |c| c.0 }; let mk = |x| C(x)",
        3 => "type C = Abstract<i64>; impl Sh for C { let sh = |c| c.0 * 10 }; let mk = |x| C(x)",
        _ => never()
    };
    let st = mod m dynamic {
        sig {
            trait Sh {
                val sh: fn(self) -> i64;
                val twice: fn(self) -> i64 = |s| array::len([sh(s)]) + sh(s)
            };
            type C;
            impl Sh for C;
            val mk: fn(x: i64) -> C
        };
        source src
    };
    let out = select st { error as _ => -1, null as _ => m::Sh::twice(m::mk(2)) };
    let seen = array::group(out, |n, _| n == 2);
    seen
}"#,
    prints("[i64:3, i64:21]")
);

run!(
    dynamic_sig_trait_default_does_not_leak_host_imports_to_guest,
    r#"{
    let st = mod m dynamic {
        sig {
            trait Sh {
                val sh: fn(self) -> i64;
                val twice: fn(self) -> i64 = |s| array::len([sh(s)]) + sh(s)
            };
            val v: i64
        };
        source "let v = array::len([1])"
    };
    select st { error as e => "[e]", null as _ => "ok" }
}"#,
    |v: Result<&Value>| matches!(v, Ok(Value::String(s)) if s.contains("array::len not defined"))
);

// Dynamic module top-level statements enforce `#[native]` target placement
// everywhere and fuse/verify `#[native]` when fusion is enabled.

run!(
    dynamic_module_top_level_native_placement_refused_in_all_modes,
    r##"{
    let st = mod foo dynamic {
        sig { val v: i64 };
        source "#\[native\]\nlet f = |x: i64| x + 1;\nlet v = f(2)"
    };
    select st { error as e => "[e]", null as _ => "ok" }
}"##,
    |v: Result<&Value>| matches!(v, Ok(Value::String(s)) if s.contains("not a function"))
);

run!(
    dynamic_module_top_level_pure_native_loads_and_runs,
    r##"{
    let k = 5;
    let st = mod foo dynamic {
        sig { use core; use super::k; val v: i64 };
        source "let v = #\[native\] (k + 1)"
    };
    select st { error as e => "err [e]", null as _ => "ok [foo::v]" }
}"##,
    |v: Result<&Value>| matches!(v, Ok(Value::String(s)) if s == "ok 6")
);

#[tokio::test]
async fn dynamic_module_top_level_unfusable_native_refused_when_fused() {
    let code = r##"{
        let k = 5;
        let st = mod foo dynamic {
            sig { use core; use super::k; val v: i64 };
            source "let v = #\[native\] (count(k) + 1)"
        };
        select st { error as e => "[e]", null as _ => "ok [foo::v]" }
    }"##;
    let (v, _) = graphix_package_core::testing::eval(code, crate::TEST_REGISTER)
        .await
        .expect("outer script compiles and returns DynamicLoadError");
    let s = format!("{v}");
    assert!(
        s.contains("did not fully fuse") && s.contains("count"),
        "expected #[native] refusal on loaded top-level statement, got: {s}"
    );
}

// Callbacks of collections over non-constant sources warn on constant raises,
// writes, effectful calls, and triggerless `seq`, while constant sources and
// parameter-driven actions stay quiet.

#[tokio::test(flavor = "current_thread")]
async fn non_constant_collection_slot_constant_action_and_triggerless_seq_warnings()
-> Result<()> {
    let (tx, _rx) = mpsc::channel(100);
    let flags = CFlag::WarningsAreErrors;
    let ctx =
        TestCtx::start(config(tx, &TEST_REGISTER, vec![], |_| ())?.flags(flags.into()))
            .await?;
    for (src, warning) in [
        (
            literal!(
                "{ let xs = [1, 2]; array::map(xs, |x| { catch(e) e ~ 0; error(`Bad)? }) }"
            ),
            "this raise reads no variable",
        ),
        (
            literal!("{ let xs = [1, 2]; array::map(xs, |_| println(\"slot\")) }"),
            "this call reads no variable",
        ),
        (
            literal!(
                "{ let mut out = 0; let xs = [1, 2]; array::map(xs, |x| { out <- 1; x }) }"
            ),
            "this write reads no variable",
        ),
        (
            literal!("{ let xs = [1, 2]; array::fold(xs, 0, |acc, x| seq { acc + x }) }"),
            "this seq has no trigger",
        ),
        (
            literal!("{ let n = 1; array::init(n + 1, |i| seq 1 { i }) }"),
            "this seq's trigger reads no variable",
        ),
        (
            literal!(
                "array::map(sys::time::after_idle(duration:1.ms, [1, 2]), |_| println(\"late\"))"
            ),
            "this call reads no variable",
        ),
    ] {
        let check_err = format!(
            "{:#}",
            ctx.rt
                .check(graphix_compiler::expr::Load::Text(src.clone()), None)
                .await
                .unwrap_err()
        );
        let build_err = format!("{:#}", ctx.rt.compile(src).await.unwrap_err());
        for err in [check_err, build_err] {
            assert!(
                err.contains(warning)
                    && err.contains("slots born with the collection")
                    && err.contains("never in slots added later"),
                "{err}"
            );
        }
    }
    for ok_src in [
        literal!("array::map([1, 2, 3], |_| println(\"ok\"))"),
        literal!("array::init(3, |_| seq { 1 })"),
        literal!(
            "array::map(array::init(3, |i| i), |_| { catch(e) e ~ 0; error(`Bad)? })"
        ),
        literal!(
            "{ let xs = [1, 2]; array::map(xs, |x| { catch(e) e ~ 0; (x ~ error(`Bad))? }) }"
        ),
        literal!("{ let xs = [1, 2]; array::map(xs, |x| seq x { x }) }"),
    ] {
        ctx.rt.check(graphix_compiler::expr::Load::Text(ok_src.clone()), None).await?;
        let _ = ctx.rt.compile(ok_src).await?;
    }
    ctx.shutdown().await;
    Ok(())
}

// Refutable or shape-mismatched `let` destructuring patterns name `let` and
// the written pattern, including through generic function instances, while
// valid polymorphic destructuring still infers.

run!(
    let_destructure_union_misfit_names_let_and_written_pattern,
    r#"{
    let f = |x: [(i64, i64), null]| {
        let (a, b) = x;
        a
    };
    0
}"#,
    refused("let pattern (a, b) does not match [null, (i64, i64)]");
    FuseExpect::None
);

run!(
    let_destructure_wrong_arity_tuple_names_let_and_written_pattern,
    r#"{
    let p = (1, 2, 3);
    let (a, b) = p;
    a
}"#,
    refused("let pattern (a, b) does not match (i64, i64, i64)");
    FuseExpect::None
);

run!(
    let_destructure_refutable_array_prefix_names_let_and_written_pattern,
    r#"{
    let [h, ..] = [1, 2];
    h
}"#,
    refused("let pattern [h, ..] does not match []");
    FuseExpect::None
);

run!(
    let_destructure_in_generic_fn_preserves_written_pattern_at_call,
    r#"{
    let f = |xs| {
        let [h, ..] = xs;
        h
    };
    f([1, 2])
}"#,
    refused("let pattern [h, ..] does not match []");
    FuseExpect::None
);

run!(
    let_destructure_valid_polymorphic_function_still_infers,
    r#"{
    let f = |x| {
        let (a, b) = x;
        a
    };
    (f((1, "s")), f(("hi", 2)))
}"#,
    prints("[i64:1, \"hi\"]")
);

// A generic val capturing an undecided outer binding holding a one-instance
// function (directly, through a typedef, or past a helper) is refused.

run!(
    val_holder_instance_names_binding_and_lambda_remedy,
    refused(
        "a generic function cannot capture `s0` whose type is not yet decided: annotate `s0` where it is bound"
    ),
    "/test.gx" => "mod m; let result = (m::f(1), m::f(\"s\"))",
    "/test/m.gxi" => "val f: fn(x: 'a) -> 'a",
    "/test/m.gx" => "let mk = || |x| x; let s0 = {g: |x| x, h: mk()}; let f = |x| { s0.h(x); x }"
);

run!(
    val_holder_instance_through_typedef_names_binding_and_lambda_remedy,
    refused(
        "a generic function cannot capture `s0` whose type is not yet decided: annotate `s0` where it is bound"
    ),
    "/test.gx" => "mod m; let result = (m::f(1), m::f(\"s\"))",
    "/test/m.gxi" => "val f: fn(x: 'a) -> 'a",
    "/test/m.gx" => "type H<'b> = {h: fn(x: 'b) -> 'b}; let mk = || |x| x; let s0: H<'b> = {h: mk()}; let f = |x| { s0.h(x); x }"
);

run!(
    val_holder_instance_past_calling_struct_names_inner_holder,
    refused(
        "a generic function cannot capture `b0` whose type is not yet decided: annotate `b0` where it is bound"
    ),
    "/test.gx" => "mod m; let result = (m::f(1), m::f(\"s\"))",
    "/test/m.gxi" => "val f: fn(x: 'a) -> 'a",
    "/test/m.gx" => "let mk = || |x| x; let b1 = {h: mk()}; let b0 = {g: |x| { b1.h(x); x }}; let f = |x| b0.g(x)"
);

run!(
    val_holder_written_past_generic_helper_names_written_lambda,
    refused(
        "a generic function cannot capture `g` whose type is not yet decided: annotate `g` where it is bound"
    ),
    "/test.gx" => "mod m; let result = (m::f(1), m::f(\"s\"))",
    "/test/m.gxi" => "val f: fn(x: 'a) -> 'a",
    "/test/m.gx" => "let mut k = |x| x; k <- |x| x; let g = |x| { k(x); x }; let f = |x| { g(x); x }"
);

run!(
    nested_partial_struct_named_width_matches_in_jit,
    r#"{
    let s1: [{a: i64, b: i64}, {a: i64, b: i64, c: i64}, null] = {a: 1, b: 42};
    let r1 = select (s1, 0) { ({ b, .. }, _) => b, _ => 0 };
    let s2: [{a: i64, b: i64}, {a: i64, b: i64, c: i64}, null] = {a: 1, b: 99, c: 3};
    let r2 = select `Wrap(s2) { `Wrap({ b, .. }) => b, _ => 0 };
    let s3: [{a: i64, b: i64}, {a: i64, c: i64, b: i64}] = {a: 1, c: 2, b: 77};
    let r3 = select (s3, 1) { ({ b, .. }, 1) => b, _ => 0 };
    (r1, r2, r3)
}"#,
    prints("[i64:42, i64:99, i64:77]")
);

run!(
    guarded_select_bind_connect_flag_guard,
    r#"{
    let clk = array::iter([0, 1, 2, 3, 4]);
    let flag = true;
    let s = 10;
    let out = select s {
        x if flag => {
            x <- select clk { 1 => 99, 3 => 50, _ => never() };
            x + 1
        },
        _ => 0
    };
    array::group(out, |n, _| n == 3)
}"#,
    refused("select pattern bindings are immutable");
    FuseExpect::None
);

run!(
    guarded_select_bind_connect_reads_bind_in_guard,
    r#"{
    let clk = array::iter([0, 1, 2, 3, 4]);
    let s = 10;
    let out = select s {
        x if x > 0 => {
            x <- select clk { 1 => -5, 3 => 50, _ => never() };
            x + 1
        },
        _ => -999
    };
    array::group(out, |n, _| n == 3)
}"#,
    refused("select pattern bindings are immutable");
    FuseExpect::None
);

run!(
    lambda_default_writing_shadowed_outer_fn_compiles,
    r#"{
    let mut f = |x| x;
    let a = f(1);
    let g = |#f = { f <- |y: i64| y + 10; 0 }, z: i64| f + z;
    let b = g(5);
    (array::group(a, |n, _| n == 2), b)
}"#,
    prints("[[i64:1, i64:11], i64:5]")
);

run!(
    default_replays_bound_outer_cell_into_select,
    r#"{
    let a = [
        0,
        {
            let rec f = |n, acc| select n {
                0 => acc,
                _ => { let g = |#d = f(n - 1, acc), x: i64| 4; g(0) }
            };
            f(3, "hi")
        },
        sys::time::add_dur(duration:0.s, duration:30.m)$
    ];
    let h = |#d = array::map(a, |x| select x { i64 as n => n > 3, _ => x }), x: i64| d;
    h(0)
}"#,
    prints("[false, true, duration:30.m]")
);

run!(
    default_replays_bound_outer_cell_into_select_dynamic,
    r#"{
    let a = [
        0,
        {
            let rec f = |n, acc| select n {
                0 => acc,
                _ => { let g = |#d = f(n - 1, acc), x: i64| 4; g(0) }
            };
            f(3, "hi")
        },
        sys::time::add_dur(duration:0.s, duration:30.m)$
    ];
    let h = |#d = array::map(a, |x| select x { i64 as n => n > 3, _ => x }), x: i64| d;
    let mut hh = h;
    hh <- h;
    hh(0)
}"#,
    prints("[false, true, duration:30.m]")
);

run!(
    checked_default_inherits_definition_bind_builtins,
    r#"{
    let f = |#n = { let f = |@args: bool| -> bool 'core_and; let f = || 42; f() }, x: i64| (x, n);
    array::map([0, 2, 3], |x| f(x))
}"#,
    prints("[[i64:0, i64:42], [i64:2, i64:42], [i64:3, i64:42]]")
);

run!(
    static_module_compile_before_typecheck_does_not_leak_dangling_cells,
    is(Value::I64(2)),
    "/test.gx" => "let f = |x: 'a| x; mod m; let result = f(1) + m::v",
    "/test/m.gxi" => "val v: i64",
    "/test/m.gx" => "let mut w = 1; w <- 2; let v = w"
);

run!(
    dynamic_collection_on_never_does_not_leak_unzonked_element_types,
    r#"{
        let dummy_map = |a, g| [];
        let fm = select true { true => array::map, false => dummy_map };
        let rm = fm(never(), |x| 1);
        let dummy_fold = |a, init, g| init;
        let ff = select true { true => array::fold, false => dummy_fold };
        let rf = ff(never(), 0, |acc, x| acc + 1);
        any(array::len(rm), rf, 42)
    }"#,
    is(Value::I64(42));
    FuseExpect::None
);

run!(
    calling_never_directly_compiles_and_runs_without_panic,
    r#"{
        let r = never()(1, 2);
        any(r, 7)
    }"#,
    is(Value::I64(7));
    FuseExpect::None
);

run!(
    seqq_capture_in_lambda_default_zonks_cleanly,
    r#"{
        let f = |#d = ({
            let step = 0;
            let request = select step { 1 | 2 | 3 => step, _ => never() };
            let mut capture = never<i64>();
            capture <- select step { 6 => 22, _ => never() };
            seqq let value = request {
                { let g = |a: i64| { let h = |b: i64| ((value, capture)); h(0) }; g(0) }
            }
        }), x: i64| x;
        f(42)
    }"#,
    is(Value::I64(42))
);

run!(
    seqq_capture_inside_nested_lambda_default_zonks_cleanly,
    r#"{
        let f = |#d = ({
            let c = 0;
            let n = c;
            let g = 0;
            let probe = |t: i64| seq let k = n {
                {
                    let v = seqq let j = g { live(c) % 11 == 0; "[t] [k] [j]"; j };
                    v
                };
                k
            };
            probe(24)
        }), x: i64| x;
        f(7)
    }"#,
    is(Value::I64(7))
);
