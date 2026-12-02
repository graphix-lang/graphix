use crate::TEST_REGISTER;
use anyhow::Result;
use arcstr::literal;
use graphix_compiler::{
    Apply, BuiltIn, CFlag, CompileCtx, Effect, ExecCtx, Node, Scope, TagValue,
    expr::ExprId, image::ImageBuf, node::coretraits, rt::GXEvent, typ::FnType,
};
use graphix_package_core::{
    run,
    testing::{FuseExpect, TestCtx, config, is, prints, refused},
};
use netidx::publisher::Value;
use netidx_core::pack::PackError;
use std::sync::{
    Arc,
    atomic::{AtomicUsize, Ordering},
};
use tokio::sync::mpsc;

// A shared cell across nested call arguments cannot widen after an earlier argument
// commits it to a narrower type.

run!(
    shared_cell_declared_tvar_outer_write_refused,
    r#"{
    let n: [i64, null] = null;
    let st = never();
    let h = |x: 'a, y: 'a| -> 'a { st <- y; st };
    let g = |v: i64| v + 1;
    h(g(h(1, 1)), n)
}"#,
    refused("outside the definition");
    FuseExpect::None
);

run!(
    shared_cell_unannotated_outer_write_refused,
    r#"{
    let n: [i64, null] = null;
    let st = never();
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
    let st = never();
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
    let st = never();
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
    prints("[i64:1, i64:2]");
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
    let s = "str";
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
    let runs = 0;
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
    let runs = 0;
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
    let opt: [i64, null] = 5;
    opt <- select clk { 3 => null, _ => never() };
    let sel = 0;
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

// Core-trait hook dispatch recomputes captures that changed between dispatches.

run!(
    core_trait_hook_sees_capture_changed_between_dispatches,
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
    prints("[false, false]")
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
