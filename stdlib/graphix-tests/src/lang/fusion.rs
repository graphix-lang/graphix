// End-to-end fusion tests over `rt.load()`.

use crate::init;
use anyhow::{Context, Result, bail};
use arcstr::ArcStr;
use graphix_compiler::rt::EnvStats;
use graphix_compiler::{
    BitFlags, CFlag, Scope,
    expr::{ExprId, Load, ModPath},
};
use graphix_package_core::{
    run,
    testing::{Events, FuseExpect, TestCtx, config, is, next_update, prints, refused},
};
use netidx::publisher::Value;
use tokio::sync::mpsc;

// A function value bound in the first cycle fuses at its bind, after the
// build: `FuseExpect` counts what the build fused, none here.
run!(first_cycle_bind_is_not_the_builds, r#"
{
    let b = true;
    let g = select b { true => |x: i64| #[native] (x + 1), false => |x: i64| x };
    g(41)
}
"#, is(Value::I64(42)); FuseExpect::None);

// A call whose function changes binds again at each change: a later bind
// of a definition takes the kernels its first bind built.
// CR claude for claude: [test-gap/low] This fixture,
// bound_function_rebinds_over_a_deleted_builder and
// bound_definitions_raise_to_their_slots_handler say the bound lambdas run in kernels.
// But FuseExpect counts only what the build fused, and a run-time bind fuses after it.
// A change that left fusion::fuse_instance node-walking them would pass every mode. Put
// `#[native]` in the bound lambdas' bodies, as first_cycle_bind_is_not_the_builds does:
// a bind that fails it leaves the call bottom. With it, this fixture and the slots one
// run and give their values today. probe:
// design/review-2026-11-16/repro/tests-fusion-bound-defs-unpinned.sh (tests-fusion-06)
run!(bound_function_value_rebinds, r#"
{
    let fs = [|x: i64| -> i64 x * 2, |x: i64| -> i64 x + 7];
    let i = array::iter([0, 1, 0, 1, 0]);
    let f = fs[i]$;
    array::group(f(i + 10), |n, _| n == 5)
}
"#, prints("[i64:20, i64:18, i64:20, i64:18, i64:20]"); FuseExpect::None);

// A function bound again takes the kernels its first bind built, after
// the instance that built them and its lambda are deleted.
run!(bound_function_rebinds_over_a_deleted_builder, r#"
{
    let oa = |n: i64| -> i64 { let h = |x: i64| -> i64 x + n; h(n) };
    let ob = |n: i64| -> i64 { let h = |x: i64| -> i64 x * n; h(n) };
    let fs = [oa, ob];
    let i = array::iter([0, 1, 0, 1, 0, 1]);
    let f = fs[i]$;
    array::group(f(i + 3), |n, _| n == 6)
}
"#, prints("[i64:6, i64:16, i64:6, i64:16, i64:6, i64:16]"); FuseExpect::None);

// Each slot's definition of a lambda takes the kernels the first slot's
// bind built, and its raise reaches the slot's own handler.
run!(
    bound_definitions_raise_to_their_slots_handler,
    r#"
{
    let r = array::map(array::init(8, |i| i), |k| {
        let res = -1;
        let h = select k % 2 {
            0 => |x: i64| -> i64 select x % 4 { 0 => error(`Bad(x))?, _ => x },
            _ => |x: i64| -> i64 x * 10
        };
        let v = { catch(e) res <- select e.0.error { `Bad(b) => b + 100 }; h(k) };
        res <- v;
        res
    });
    filter(r, |a| array::len(array::filter(a, |x| x == -1)) == 0)
}
"#,
    prints("[i64:100, i64:10, i64:2, i64:30, i64:104, i64:50, i64:6, i64:70]")
);

// ..and a handler in the lambda's own body is its definition's.
run!(
    bound_definitions_raise_to_their_own_handler,
    r#"
{
    let r = array::map(array::init(8, |i| i), |k| {
        let h = select k % 2 {
            0 => |x: i64| -> i64 {
                let got = -1;
                let v = {
                    catch(e) got <- select e.0.error { `Bad(b) => b + 100 };
                    select x % 4 { 0 => error(`Bad(x))?, _ => x }
                };
                got <- v;
                got
            },
            _ => |x: i64| -> i64 x * 10
        };
        h(k)
    });
    filter(r, |a| array::len(array::filter(a, |x| x == -1)) == 0)
}
"#,
    prints("[i64:100, i64:10, i64:2, i64:30, i64:104, i64:50, i64:6, i64:70]")
);

// A type a lambda's body writes may name a variable of the definition
// around it: an instance of that definition at another type tests
// another type, though the lambda's own type and captures are the same.
run!(
    bound_definitions_test_their_enclosing_instances_type,
    r#"
{
    let e = 'b: [i64, string] |k: 'b, n: i64| -> i64 {
        let v: [i64, string] = select n % 3 { 0 => n, 1 => "s", _ => n * 2 };
        let h = select n % 2 {
            0 => |x: [i64, string]| -> i64 select x { 'b as w => 10, _ => 20 },
            _ => |x: [i64, string]| -> i64 select x { 'b as w => 30, _ => 40 }
        };
        h(v)
    };
    array::map(array::init(6, |i| i), |n| (e(1, n), e("z", n)))
}
"#,
    refused(
        "a test cannot name a declared type variable ('b): write `_` there, and the name takes the value's own type"
    )
);

run!(neg_value_shapes, r#"
{
    let d = decimal:1.5;
    let z = z32:7;
    let w = z64:9;
    #[native] (-d, -z, -w)
}
"#, |v: Result<&Value>| matches!(v, Ok(v) if v.to_string() == "[decimal:-1.5, z32:-7, z64:-9]"); FuseExpect::Jit);

// A `let` naming a builtin is the builtin: its call fuses as a direct one.
run!(builtin_alias_fuses, r#"
{
    let l = str::len;
    let l = l;
    #[native] l("abc")
}
"#, |v: Result<&Value>| matches!(v, Ok(Value::I64(3))); FuseExpect::Jit);

// The builtin is the binding's, not the name's: a later `let` of the name
// leaves an earlier reader the builtin it read..
run!(builtin_alias_outlives_a_later_let_of_its_name, r#"
{
    let f = str::len;
    let g = |s: string| -> i64 #[native] f(s) + 1;
    let f = 3;
    g("abc") + f
}
"#, |v: Result<&Value>| matches!(v, Ok(Value::I64(7))); FuseExpect::Jit);

// ..and a reader of the name before a later alias is no call of its builtin.
run!(a_name_a_later_alias_shadows_is_not_its_builtin, r#"
{
    let f = |x: i64| -> i64 x + 1;
    let g = |y: i64| -> i64 f(y) * 10;
    let f = dbg;
    g(4)
}
"#, |v: Result<&Value>| matches!(v, Ok(Value::I64(50))); FuseExpect::Jit);

// An alias whose written type leaves out the builtin's defaulted label is
// called as that type says: its site has no default to marshal, so it runs
// in the node-walk.
run!(an_alias_typed_without_a_builtin_label, r#"
{
    let g: fn(x: i64) -> i64 = dbg;
    g(7)
}
"#, |v: Result<&Value>| matches!(v, Ok(Value::I64(7))); FuseExpect::None);

run!(neg_widened_f64, r#"
{
    let y = f64:2.5;
    let ignored = filter_err({ let x = -y; x });
    -y
}
"#, |v: Result<&Value>| matches!(v, Ok(Value::F64(n)) if *n == -2.5);
FuseExpect::Jit);

run!(neg_widened_i32, r#"
{
    let y = i32:7 * i32:3;
    let ignored = filter_err({ let x = -y; x });
    -y
}
"#, is(Value::I32(-21)); FuseExpect::Jit);

/// What a run of [`run_code`] made.
struct Run {
    /// The program's first value.
    value: Value,
    /// The regions its build fused.
    regions: usize,
    /// The (fused kernel runs, JIT wrapper entries) the runtime made
    /// from just before the build.
    invocations: (u64, u64),
    /// The regions fusion tried, the regions a slot or a bind took from
    /// an earlier walk's kernels, and the failures it recorded, from just
    /// before the build to its first value.
    attempts: usize,
    reused: usize,
    failures: usize,
    /// What fusion holds at the first value (its stats' `retained`).
    retained: usize,
}

impl Run {
    /// `self`, once its build fused as `expect` says (debug builds).
    fn fused_as(self, expect: FuseExpect) -> Self {
        #[cfg(debug_assertions)]
        {
            use graphix_package_core::testing::{FuseObserved, check_fuse_expectation};
            check_fuse_expectation(
                FuseObserved { regions: Some(self.regions), runs: self.invocations },
                expect,
            );
        }
        #[cfg(not(debug_assertions))]
        let _ = (expect, self.regions);
        self
    }
}

/// Run `code` in a fresh runtime compiled with `flags`, after compiling
/// each of `pre` (kept alive): loaded as a file when `as_file`, else
/// compiled.
async fn run_code(
    flags: BitFlags<CFlag>,
    pre: &[&str],
    code: &str,
    as_file: bool,
) -> Result<Run> {
    let (tx, mut rx) = mpsc::channel(10);
    let ctx =
        TestCtx::start(config(tx, crate::TEST_REGISTER, vec![], |_| {})?.flags(flags))
            .await?;
    let mut held = Vec::new();
    for p in pre {
        held.push(ctx.rt.compile(ArcStr::from(*p)).await?);
    }
    ctx.rt.control().reset_invocations();
    let before = ctx.fusion_stats().await?;
    let res = match as_file {
        true => ctx.rt.load(Load::Text(ArcStr::from(code))).await?,
        false => ctx.rt.compile(ArcStr::from(code)).await?,
    };
    let regions = res.fused - before.fused;
    let eid = res.exprs.first().context("no top-level expr")?.id;
    let value = next_update(&ctx.rt, &mut rx, eid).await?;
    let invocations = ctx.rt.control().invocations();
    let after = ctx.fusion_stats().await?;
    let attempts = after.attempted - before.attempted;
    let reused = after.reused - before.reused;
    let failures = after.failed.len() - before.failed.len();
    ctx.shutdown().await;
    Ok(Run {
        value,
        regions,
        invocations,
        attempts,
        reused,
        failures,
        retained: after.retained,
    })
}

/// Load `code` as a file and return its first value and the runtime's
/// (fused kernel runs, JIT wrapper entries); its build must fuse.
async fn load_and_count(code: &str) -> Result<(Value, (u64, u64))> {
    let run =
        run_code(BitFlags::empty(), &[], code, true).await?.fused_as(FuseExpect::Jit);
    Ok((run.value, run.invocations))
}

/// [`load_and_count`]'s value.
// CR claude for claude: [structure/low] About 45 value tests here (closure_*,
// nested_hof_*, impure_*, fused_select_*, load_*) run the fused engine alone through
// run_code. It reads the first update without holding it to its static type
// (testing::observed), and three programs are written twice by hand to get the
// node-walk (the *_node_walk twins). As run! fixtures (is/prints, `#[native]` where the
// point is a kernel, a fn building the impure program text) they would run all four
// modes and the check against the build. Then the twins and
// assert_i64s/assert_strs/assert_nested_i64s go. Keep run_code for the tests that read
// fusion stats or counts. Found by reading; not run. (tests-fusion-09)
async fn load_and_await(code: &str) -> Result<Value> {
    Ok(load_and_count(code).await?.0)
}

/// [`load_and_await`] under the node-walk.
async fn load_node_walked(code: &str) -> Result<Value> {
    let run = run_code(CFlag::FusionDisabled.into(), &[], code, true).await?;
    Ok(run.fused_as(FuseExpect::None).value)
}

#[cfg(debug_assertions)]
#[tokio::test(flavor = "current_thread")]
async fn load_qop_unwraps_result() -> Result<()> {
    // A `?` over checked arith: the unwrap emits in-kernel and the JIT
    // fires.
    let (v, (_, inv)) = load_and_count("(i64:1 +? i64:1)? == i64:2\n").await?;
    assert_eq!(v, Value::Bool(true));
    assert!(inv > 0, "JIT_INVOCATIONS=0 — Qop kernel didn't run via JIT");
    Ok(())
}

#[cfg(debug_assertions)]
#[tokio::test(flavor = "current_thread")]
async fn load_variadic_fuses() -> Result<()> {
    // A variadic builtin with a fast call fuses like any other.
    let (v, (_, inv)) = load_and_count("and(true, true, false)").await?;
    assert_eq!(v, Value::Bool(false));
    assert!(inv > 0, "JIT_INVOCATIONS=0 — the variadic fast call didn't run via JIT");
    Ok(())
}

#[cfg(debug_assertions)]
#[tokio::test(flavor = "current_thread")]
async fn load_array_literal_jits() -> Result<()> {
    // `[1, 2, 3]` as a program body; the counter proves the kernel ran.
    let (v, (_, inv)) = load_and_count("[1, 2, 3]").await?;
    assert_i64s(&v, &[1, 2, 3])?;
    assert!(inv > 0, "JIT_INVOCATIONS=0 — array literal kernel didn't run via JIT");
    Ok(())
}

#[tokio::test(flavor = "current_thread")]
async fn load_single_arith() -> Result<()> {
    // The smallest fusable program: one expression, no free variables.
    let v = load_and_await("1 + 2").await?;
    assert_eq!(v, Value::I64(3));
    Ok(())
}

/// A sync builtin call (`core::bit_and`) in a fused region.
#[cfg(debug_assertions)]
#[tokio::test(flavor = "current_thread")]
async fn load_calls_builtin_bit_and() -> Result<()> {
    let (v, (_, inv)) = load_and_count("bit_and(i64:0xFF, i64:0x0F)").await?;
    assert_eq!(v, Value::I64(0x0F));
    assert!(inv > 0, "JIT_INVOCATIONS=0 — bit_and call didn't run via JIT");
    Ok(())
}

/// The JIT-invocation counter itself: `1 + 2` through `rt.load()`
/// counts.
#[cfg(debug_assertions)]
#[tokio::test(flavor = "current_thread")]
async fn jit_counter_bumps_on_load() -> Result<()> {
    let (v, (_, inv)) = load_and_count("3 * 4 + 5").await?;
    assert_eq!(v, Value::I64(17));
    assert!(
        inv > 0,
        "JIT_INVOCATIONS=0 after a kernel-spliced load — the JIT \
         wrapper should have run at least once",
    );
    Ok(())
}

#[tokio::test(flavor = "current_thread")]
async fn load_arith_chain() -> Result<()> {
    // Nested arithmetic, zero free variables.
    let v = load_and_await("(2 * 3) + (4 * 5)").await?;
    assert_eq!(v, Value::I64(26));
    Ok(())
}

#[tokio::test(flavor = "current_thread")]
async fn load_bind_then_expr() -> Result<()> {
    // A Bind followed by an output expression referencing it.
    let v = load_and_await("let x = 5; x + 1").await?;
    assert_eq!(v, Value::I64(6));
    Ok(())
}

#[tokio::test(flavor = "current_thread")]
async fn compile_then_compile_external_scalar() -> Result<()> {
    // A compile registers a binding a subsequent compile sees.
    let run = run_code(BitFlags::empty(), &["let foo = 7;"], "foo * 6", false).await?;
    assert_eq!(run.value, Value::I64(42));
    Ok(())
}

/// A function value bound at run time fuses as a call naming it does:
/// the build fuses nothing, and the bound recursion runs in kernels.
#[cfg(debug_assertions)]
#[tokio::test(flavor = "current_thread")]
async fn bound_function_value_fuses() -> Result<()> {
    let code = "{
  let rec fib = |n: i64| -> i64 select n { 0 => 0, 1 => 1, _ => fib(n - 1) + fib(n - 2) };
  let b = true;
  let g = select b { true => fib, false => |n: i64| -> i64 n };
  g(20)
}";
    let run = run_code(BitFlags::empty(), &[], code, true).await?;
    assert_eq!(run.value, Value::I64(6765));
    assert_eq!(run.regions, 0, "the build fused a region");
    assert!(run.invocations.0 > 0, "the bound instance ran no kernel");
    Ok(())
}

/// A node-walked recursion binds an instance per level; one whose body
/// does not fuse is tried once, however deep it goes, and leaves fusion
/// holding nothing for the levels.
#[tokio::test(flavor = "current_thread")]
async fn bound_unfused_instance_tried_once() -> Result<()> {
    let code = |depth: i64| {
        format!(
            "{{
  let rec f = |n: i64| -> i64 select n {{ 0 => 0, _ => count(n) + f(n - 1) }};
  let b = true;
  let g = select b {{ true => f, false => |n: i64| -> i64 n }};
  g({depth})
}}"
        )
    };
    let shallow = run_code(BitFlags::empty(), &[], &code(5), true).await?;
    let deep = run_code(BitFlags::empty(), &[], &code(200), true).await?;
    assert_eq!((&shallow.value, &deep.value), (&Value::I64(5), &Value::I64(200)));
    assert!(shallow.failures > 0, "the unfused body records its failure");
    assert_eq!(shallow.attempts, deep.attempts);
    assert_eq!(shallow.failures, deep.failures);
    assert_eq!(shallow.retained, deep.retained);
    Ok(())
}

/// A lambda in a body is a definition of its own in each instance of the
/// body, so each level's bind of it is walked: one whose body does not
/// fuse says why once, however many levels bind it.
#[tokio::test(flavor = "current_thread")]
async fn bound_unfused_definitions_report_once() -> Result<()> {
    let code = |depth: i64| {
        format!(
            "{{
  let rec f = |n: i64| -> i64 select n {{
    0 => 0,
    _ => {{
      let h = select n % 2 {{
        0 => |x: i64| -> i64 x + count(x),
        _ => |x: i64| -> i64 x - count(x)
      }};
      h(n) + f(n - 1)
    }}
  }};
  f({depth})
}}"
        )
    };
    let shallow = run_code(BitFlags::empty(), &[], &code(6), true).await?;
    let deep = run_code(BitFlags::empty(), &[], &code(200), true).await?;
    assert_eq!((&shallow.value, &deep.value), (&Value::I64(21), &Value::I64(20100)));
    assert!(shallow.failures > 0, "the unfused bodies record their failures");
    assert_eq!(shallow.failures, deep.failures);
    Ok(())
}

/// A lambda in a body is a definition of its own in each instance of the
/// body; a level's bind of it takes the kernels the first level's built.
#[tokio::test(flavor = "current_thread")]
async fn bound_definitions_of_one_lambda_share_kernels() -> Result<()> {
    let code = |depth: i64| {
        format!(
            "{{
  let rec f = |n: i64| -> i64 select n {{
    0 => 0,
    _ => {{
      let h = select n % 2 {{ 0 => |x: i64| -> i64 x + 1, _ => |x: i64| -> i64 x - 1 }};
      h(n) + f(n - 1)
    }}
  }};
  f({depth})
}}"
        )
    };
    let shallow = run_code(BitFlags::empty(), &[], &code(6), true).await?;
    let deep = run_code(BitFlags::empty(), &[], &code(200), true).await?;
    assert_eq!((&shallow.value, &deep.value), (&Value::I64(21), &Value::I64(20100)));
    assert_eq!(shallow.attempts, deep.attempts);
    // a level takes its own body's region and its lambda's
    assert_eq!(deep.reused - shallow.reused, 2 * (200 - 6));
    Ok(())
}

/// A body whose call of its own lambda resolves statically is the same
/// body in every instance: a function bound again takes the kernels its
/// first bind built.
#[tokio::test(flavor = "current_thread")]
async fn bound_body_calling_its_own_lambda_shares_kernels() -> Result<()> {
    let code = |n: i64| {
        format!(
            "{{
  let oa = |n: i64| -> i64 {{ let h = |x: i64| -> i64 x + n; h(n) }};
  let ob = |n: i64| -> i64 {{ let h = |x: i64| -> i64 x * n; h(n) }};
  let fs = [oa, ob];
  let r = array::map(array::init({n}, |i| i), |k| {{ let g = fs[k % 2]$; g(k) }});
  array::fold(r, 0, |a, x| a + x)
}}"
        )
    };
    let few = run_code(BitFlags::empty(), &[], &code(4), true).await?;
    let many = run_code(BitFlags::empty(), &[], &code(40), true).await?;
    assert_eq!((&few.value, &many.value), (&Value::I64(14), &Value::I64(11420)));
    assert_eq!(few.attempts, many.attempts);
    assert_eq!(many.reused - few.reused, 40 - 4);
    Ok(())
}

/// Definitions of one lambda in instances of a body at two types share
/// nothing where what they capture differs: each type's binds build their
/// own kernels, and both run them.
#[tokio::test(flavor = "current_thread")]
async fn bound_definitions_capturing_two_types_build_apart() -> Result<()> {
    let code = |a: &str, b: &str| {
        format!(
            "{{
  let e = |k| {{
    let r = array::map(array::init(4, |i| i), |j| {{
      let h = select j % 2 {{
        0 => |x: i64| -> i64 x + cast<i64>(k)$,
        _ => |x: i64| -> i64 x - cast<i64>(k)$
      }};
      h(j)
    }});
    array::fold(r, 0, |s, x| s + x)
  }};
  e({a}) + e({b})
}}"
        )
    };
    let one = run_code(BitFlags::empty(), &[], &code("3", "4"), true).await?;
    let two = run_code(BitFlags::empty(), &[], &code("3", "4.5"), true).await?;
    assert_eq!((&one.value, &two.value), (&Value::I64(12), &Value::I64(12)));
    // the second type's first bind of each lambda builds where the first
    // type's second instance reuses
    assert_eq!(two.attempts, one.attempts + 2);
    assert_eq!(two.reused + 2, one.reused);
    Ok(())
}

/// ..and where a function they call captures them: the instances of the
/// definition around them at two types build apart.
#[tokio::test(flavor = "current_thread")]
async fn bound_definitions_calling_over_two_types_build_apart() -> Result<()> {
    let code = |a: &str, b: &str| {
        format!(
            "{{
  let e = |k| {{
    let g = |y: i64| -> i64 y * 100 + cast<i64>(k)$;
    let r = array::map(array::init(4, |i| i), |j| {{
      let h = select j % 2 {{
        0 => |x: i64| -> i64 g(x) + 1,
        _ => |x: i64| -> i64 g(x) - 1
      }};
      h(j)
    }});
    array::fold(r, 0, |s, x| s + x)
  }};
  e({a}) + e({b})
}}"
        )
    };
    let one = run_code(BitFlags::empty(), &[], &code("3", "4"), true).await?;
    let two = run_code(BitFlags::empty(), &[], &code("3", "4.0"), true).await?;
    assert_eq!((&one.value, &two.value), (&Value::I64(1228), &Value::I64(1228)));
    assert_eq!(two.attempts, one.attempts + 2);
    assert_eq!(two.reused + 2, one.reused);
    Ok(())
}

/// An external string binding flows into a fused kernel as a string
/// param consumed by `str::len`.
#[cfg(debug_assertions)]
#[tokio::test(flavor = "current_thread")]
async fn external_string_region_param() -> Result<()> {
    let run = run_code(BitFlags::empty(), &["let s = \"hello\";"], "str::len(s)", false)
        .await?;
    assert_eq!(run.value, Value::I64(5));
    assert!(run.invocations.1 > 0, "string region-param kernel should JIT-dispatch");
    Ok(())
}

/// An external `datetime` binding flows into a fused kernel as a value
/// param consumed by `d + duration:1.s`.
#[cfg(debug_assertions)]
#[tokio::test(flavor = "current_thread")]
async fn external_datetime_region_param() -> Result<()> {
    let run = run_code(
        BitFlags::empty(),
        &["let d = datetime:\"2024-01-01T00:00:00Z\";"],
        "sys::time::add(d, duration:1.s)",
        false,
    )
    .await?;
    let expected: chrono::DateTime<chrono::Utc> = "2024-01-01T00:00:01Z".parse().unwrap();
    assert!(
        matches!(&run.value, Value::DateTime(dt) if **dt == expected),
        "expected 2024-01-01T00:00:01Z, got {:?}",
        run.value
    );
    assert!(
        run.invocations.1 > 0,
        "a datetime fastcall site fuses across a region param"
    );
    Ok(())
}

#[tokio::test(flavor = "current_thread")]
async fn load_uses_external_scalar() -> Result<()> {
    // `foo` is bound at root scope by an earlier compile, so it is a
    // free-var Ref inside the loaded file: a scalar kernel input.
    let run = run_code(BitFlags::empty(), &["let foo = 7;"], "foo * 6", true).await?;
    assert_eq!(run.value, Value::I64(42));
    run.fused_as(FuseExpect::Jit);
    Ok(())
}

// Closure conversion: a capturing lambda's captures become extra kernel
// args the caller forwards.

/// A single primitive capture: `let y = 7; let f = |x| x + y; f(3)` is 10.
#[tokio::test(flavor = "current_thread")]
async fn closure_primitive_capture() -> Result<()> {
    let v = load_and_await("let y = 7; let f = |x| x + y; #[native] f(3)").await?;
    assert_eq!(v, Value::I64(10));
    Ok(())
}

/// A composite (tuple) capture passed across the kernel boundary:
/// `g(10)` is 13.
#[tokio::test(flavor = "current_thread")]
async fn closure_tuple_capture() -> Result<()> {
    let v = load_and_await("let t = (1, 2); let g = |x| t.0 + t.1 + x; #[native] g(10)")
        .await?;
    assert_eq!(v, Value::I64(13));
    Ok(())
}

/// Nested closures both capturing `z`: `outer(5)` is 105.
#[tokio::test(flavor = "current_thread")]
async fn closure_nested_capture() -> Result<()> {
    let v = load_and_await(
        "let z = 100; let outer = |x| { let inner = |y| y + z; inner(x) }; #[native] outer(5)",
    )
    .await?;
    assert_eq!(v, Value::I64(105));
    Ok(())
}

/// A capture resolves by BindId, not name: `f` captures the outer y=7
/// past an inner `let y = 100`, so `f(5)` is 12.
#[tokio::test(flavor = "current_thread")]
async fn closure_capture_respects_shadow() -> Result<()> {
    let v = load_and_await("let y = 7; let f = |x| x + y; { let y = 100; f(5) }").await?;
    assert_eq!(v, Value::I64(12));
    Ok(())
}

/// A fn-typed external resolves statically to a cross-kernel call:
/// `g(5)` is 12.
#[tokio::test(flavor = "current_thread")]
async fn closure_fn_external_static() -> Result<()> {
    let v = load_and_await("let f = |x| x + 1; let g = |y| f(y) * 2; g(5)").await?;
    assert_eq!(v, Value::I64(12));
    Ok(())
}

/// Cross-kernel call args are bucketed by ABI kind: `g((10,20), 5)` is
/// 35 with `(composite, scalar)` formals.
#[tokio::test(flavor = "current_thread")]
async fn call_arg_order_composite_then_scalar() -> Result<()> {
    let v = load_and_await(
        "let g = |p: (i64, i64), n: i64| p.0 + p.1 + n; let pair = (10, 20); g(pair, 5)",
    )
    .await?;
    assert_eq!(v, Value::I64(35));
    Ok(())
}

/// An impure HOF callback (`counter <- v`): the sync sub-region fuses
/// while the connect node-walks.
#[tokio::test(flavor = "current_thread")]
async fn impure_hof_callback_splits() -> Result<()> {
    let v = load_and_await(
        "let counter = 0; \
         array::map([1, 2, 3], |x| { let v = #[native] (x * 2 + 1); counter <- v; v })",
    )
    .await?;
    match v {
        Value::Array(a) if &a[..] == [Value::I64(3), Value::I64(5), Value::I64(7)] => {}
        other => bail!("unexpected value: {other:?}"),
    }
    Ok(())
}

/// The impure callback's sync sub-region captures an outer binding `k`:
/// `[10,20,30]`.
#[tokio::test(flavor = "current_thread")]
async fn impure_hof_callback_split_captures() -> Result<()> {
    let v = load_and_await(
        "let k = 10; let counter = 0; \
         array::map([1, 2, 3], |x| { let v = #[native] (x * k); counter <- v; v })",
    )
    .await?;
    match v {
        Value::Array(a) if &a[..] == [Value::I64(10), Value::I64(20), Value::I64(30)] => {
        }
        other => bail!("unexpected value: {other:?}"),
    }
    Ok(())
}

/// An async builtin (`sys::net::publish`) inside an impure callback
/// leaves the map value `[2,4,6]`.
#[tokio::test(flavor = "current_thread")]
async fn impure_hof_builtin_in_residue() -> Result<()> {
    let v = load_and_await(
        "array::map([1, 2, 3], |x| { \
           let v = x * 2; \
           sys::net::publish(\"/local/clone_residue_test_[x]\", v); \
           v \
         })",
    )
    .await?;
    match v {
        Value::Array(a) if &a[..] == [Value::I64(2), Value::I64(4), Value::I64(6)] => {}
        other => bail!("unexpected value: {other:?}"),
    }
    Ok(())
}

// Impure callbacks: `counter <- x` gives each slot an instance of its
// own (sharing the prototype's kernels); each fixture captures an outer
// `k`.

/// Map `body` (an expr over element `x: i64` and captured `k: i64 = 3`)
/// over `[1,2,3,4]` as an impure callback.
/// Its build must fuse.
async fn impure_map(body: &str) -> Result<Value> {
    Ok(impure_run(body).await?.fused_as(FuseExpect::Jit).value)
}

/// [`impure_map`]'s run, whatever its build fused.
async fn impure_run(body: &str) -> Result<Run> {
    // `counter <- x` makes the callback async; `body` may be `let …; expr`.
    let prog = format!(
        "let counter = 0; let k = 3; \
         array::map([1, 2, 3, 4], |x: i64| {{ counter <- x; {body} }})"
    );
    run_code(BitFlags::empty(), &[], &prog, true).await
}

/// The same `body` over the same inputs as a pure callback, the native
/// loop. `body` must be a single expression.
async fn pure_map(body: &str) -> Result<Value> {
    load_and_await(&pure_map_program(body)).await
}

fn pure_map_program(body: &str) -> String {
    format!("let k = 3; array::map([1, 2, 3, 4], |x: i64| {body})")
}

fn assert_i64s(v: &Value, expected: &[i64]) -> Result<()> {
    let Value::Array(a) = v else { bail!("not an array: {v:?}") };
    let got: Vec<Option<i64>> = a
        .iter()
        .map(|x| match x {
            Value::I64(n) => Some(*n),
            _ => None,
        })
        .collect();
    let ok = got.len() == expected.len()
        && got.iter().zip(expected).all(|(g, e)| *g == Some(*e));
    if ok { Ok(()) } else { bail!("expected {expected:?}, got {v:?}") }
}

fn assert_strs(v: &Value, expected: &[&str]) -> Result<()> {
    let Value::Array(a) = v else { bail!("not an array: {v:?}") };
    let ok = a.len() == expected.len()
        && a.iter()
            .zip(expected)
            .all(|(x, e)| matches!(x, Value::String(s) if s.as_str() == *e));
    if ok { Ok(()) } else { bail!("expected {expected:?}, got {v:?}") }
}

fn assert_nested_i64s(v: &Value, expected: &[&[i64]]) -> Result<()> {
    let Value::Array(outer) = v else { bail!("not an array: {v:?}") };
    if outer.len() != expected.len() {
        bail!("outer len {} != {}, got {v:?}", outer.len(), expected.len());
    }
    for (inner, exp) in outer.iter().zip(expected) {
        assert_i64s(inner, exp)?;
    }
    Ok(())
}

// Nested HOFs: an inner callback referencing a grandparent capture (a
// binding outside both HOFs) resolves.

#[tokio::test(flavor = "current_thread")]
async fn nested_hof_grandparent_capture() -> Result<()> {
    let v = load_and_await(
        "let n = 100; \
         array::map([1, 2], |y: i64| array::map([1], |x: i64| x + n))",
    )
    .await?;
    assert_nested_i64s(&v, &[&[101], &[101]])
}

/// The inner callback captures both the outer element `y` and a
/// grandparent `n`.
#[tokio::test(flavor = "current_thread")]
async fn nested_hof_capture_element_and_grandparent() -> Result<()> {
    let v = load_and_await(
        "let n = 5; \
         array::map([1, 2], |y: i64| array::map([1], |x: i64| x + y + n))",
    )
    .await?;
    assert_nested_i64s(&v, &[&[7], &[8]])
}

/// A nested `fold` referencing a grandparent capture.
#[tokio::test(flavor = "current_thread")]
async fn nested_fold_grandparent_capture() -> Result<()> {
    let v = load_and_await(
        "let n = 100; \
         array::map([1, 2], |y: i64| \
           array::fold([1], 0, |acc: i64, x: i64| acc + x + n))",
    )
    .await?;
    assert_i64s(&v, &[101, 101])
}

/// The grandparent-capture nest under the pure node-walk.
#[tokio::test(flavor = "current_thread")]
async fn nested_hof_grandparent_capture_node_walk() -> Result<()> {
    let v = load_node_walked(
        "let n = 100; \
         array::map([1, 2], |y: i64| array::map([1], |x: i64| x + n))",
    )
    .await?;
    assert_nested_i64s(&v, &[&[101], &[101]])
}

// A function-typed grandparent capture called from a nested HOF's
// inner callback resolves.

#[tokio::test(flavor = "current_thread")]
async fn nested_hof_function_capture() -> Result<()> {
    let v = load_and_await(
        "let f = |z: i64| z * 2; \
         array::map([1, 2], |y: i64| array::map([1], |x: i64| f(x)))",
    )
    .await?;
    assert_nested_i64s(&v, &[&[2], &[2]])
}

/// A function capture mixed with a value capture.
#[tokio::test(flavor = "current_thread")]
async fn nested_hof_function_and_value_capture() -> Result<()> {
    let v = load_and_await(
        "let n = 100; let f = |z: i64| z * 2; \
         array::map([1, 2], |y: i64| array::map([1], |x: i64| f(x) + n))",
    )
    .await?;
    assert_nested_i64s(&v, &[&[102], &[102]])
}

/// A nested anonymous lambda call capturing a grandparent.
#[tokio::test(flavor = "current_thread")]
async fn nested_hof_anon_lambda_capture() -> Result<()> {
    let v = load_and_await(
        "let n = 5; \
         array::map([1, 2], |y: i64| array::map([1], |x: i64| (|z: i64| z + n)(x)))",
    )
    .await?;
    assert_nested_i64s(&v, &[&[6], &[6]])
}

/// The function-typed grandparent capture under the pure node-walk.
#[tokio::test(flavor = "current_thread")]
async fn nested_hof_function_capture_node_walk() -> Result<()> {
    let v = load_node_walked(
        "let f = |z: i64| z * 2; \
         array::map([1, 2], |y: i64| array::map([1], |x: i64| f(x)))",
    )
    .await?;
    assert_nested_i64s(&v, &[&[2], &[2]])
}

// Captures in `StructWith.source` and labeled-arg default positions
// inside a nested HOF resolve.

/// `{base with a: x}` whose `base` is a grandparent capture.
#[tokio::test(flavor = "current_thread")]
async fn nested_hof_structwith_source_capture() -> Result<()> {
    let v = load_and_await(
        "let base = {a: 1, b: 9}; \
         array::map([1, 2], |y: i64| \
           array::map([10], |x: i64| { let r = {base with a: x}; r.b }))",
    )
    .await?;
    assert_nested_i64s(&v, &[&[9], &[9]])
}

/// A labeled-arg default that captures a grandparent (`#off = n`).
#[tokio::test(flavor = "current_thread")]
async fn nested_hof_labeled_default_capture() -> Result<()> {
    let v = load_and_await(
        "let n = 100; let g = |#off: i64 = n, x: i64| x + off; \
         array::map([1, 2], |y: i64| array::map([1], |x: i64| g(x)))",
    )
    .await?;
    assert_nested_i64s(&v, &[&[101], &[101]])
}

/// `Add`/`Mul` carrying a capture (`x*k + k`).
#[tokio::test(flavor = "current_thread")]
async fn impure_arith_capture() -> Result<()> {
    assert_i64s(&impure_map("x * k + k").await?, &[6, 9, 12, 15])
}

/// `Select` (single arm + wildcard) on the element, returning a capture.
#[tokio::test(flavor = "current_thread")]
async fn impure_select_capture() -> Result<()> {
    assert_i64s(&impure_map("select x { 1 => k, n => n * k }").await?, &[3, 6, 9, 12])
}

/// `Select` with TWO arms binding the SAME name (`a`) — the transient
/// name-map case; each arm re-mints `a` and its body must resolve to the
/// fresh id.
#[tokio::test(flavor = "current_thread")]
async fn impure_select_same_name() -> Result<()> {
    assert_i64s(
        &impure_map("select x { i64 as a if a > k => a + k, i64 as a => a * k }").await?,
        &[3, 6, 9, 7],
    )
}

/// Comparison (`Gt`) + capture in the scrutinee.
#[tokio::test(flavor = "current_thread")]
async fn impure_compare_capture() -> Result<()> {
    assert_i64s(
        &impure_map("select x > k { true => k * 10, false => x }").await?,
        &[1, 2, 3, 30],
    )
}

/// `Or` + `Eq` + capture.
#[tokio::test(flavor = "current_thread")]
async fn impure_boolops_capture() -> Result<()> {
    assert_i64s(
        &impure_map("select (x > k) || (x == 1) { true => 1, false => 0 }").await?,
        &[1, 0, 0, 1],
    )
}

/// `Not` + capture.
#[tokio::test(flavor = "current_thread")]
async fn impure_not_capture() -> Result<()> {
    assert_i64s(
        &impure_map("select !(x > k) { true => x, false => k }").await?,
        &[1, 2, 3, 3],
    )
}

/// `Tuple` producer + `TupleRef` accessor, both touching a capture.
#[tokio::test(flavor = "current_thread")]
async fn impure_tuple_accessor_capture() -> Result<()> {
    assert_i64s(&impure_map("let t = (x, k); t.0 + t.1").await?, &[4, 5, 6, 7])
}

/// `Struct` producer + `StructRef` accessor + capture.
#[tokio::test(flavor = "current_thread")]
async fn impure_struct_accessor_capture() -> Result<()> {
    assert_i64s(&impure_map("let s = {a: x, b: k}; s.a * s.b").await?, &[3, 6, 9, 12])
}

/// `Array` producer + `ArrayRef` accessor + capture.
#[tokio::test(flavor = "current_thread")]
async fn impure_array_accessor_capture() -> Result<()> {
    assert_i64s(&impure_map("let a2 = [x, k, x + k]; a2[2]").await?, &[4, 5, 6, 7])
}

/// `Variant` producer + `Select` destructure of it + capture.
#[tokio::test(flavor = "current_thread")]
async fn impure_variant_capture() -> Result<()> {
    assert_i64s(
        &impure_map("let v = `Pair(x, k); select v { `Pair(a, b) => a + b }").await?,
        &[4, 5, 6, 7],
    )
}

/// `Map` producer + `MapRef` access + capture.
#[tokio::test(flavor = "current_thread")]
async fn impure_map_accessor_capture() -> Result<()> {
    assert_i64s(
        &impure_map("let m = {\"a\" => x, \"b\" => k}; m{\"b\"}").await?,
        &[3, 3, 3, 3],
    )
}

/// `StringInterpolate` carrying both element and capture.
#[tokio::test(flavor = "current_thread")]
async fn impure_string_capture() -> Result<()> {
    assert_strs(&impure_map("\"[x]:[k]\"").await?, &["1:3", "2:3", "3:3", "4:3"])
}

/// Nested: `Tuple` + `Add`/`Mul` + `TupleRef` + `StringInterpolate`.
#[tokio::test(flavor = "current_thread")]
async fn impure_nested_capture() -> Result<()> {
    assert_strs(
        &impure_map("let p = (x * k, x + k); \"[p.0]/[p.1]\"").await?,
        &["3/4", "6/5", "9/6", "12/7"],
    )
}

/// A `select` with an arm binding (`n =>` catch-all) as a `let` value
/// inside an impure callback.
#[tokio::test(flavor = "current_thread")]
async fn impure_select_let_bound() -> Result<()> {
    assert_i64s(
        &impure_map("let r = select x { 1 => k, n => n * k }; r").await?,
        &[3, 6, 9, 12],
    )
}

/// The same body as a pure block-bodied callback.
async fn region_map(body: &str) -> Result<Value> {
    let prog = format!("let k = 3; array::map([1, 2, 3, 4], |x: i64| {{ {body} }})");
    load_and_await(&prog).await
}

#[tokio::test(flavor = "current_thread")]
async fn region_select_let_bound() -> Result<()> {
    assert_i64s(
        &region_map("let r = select x { 1 => k, n => n * k }; r").await?,
        &[3, 6, 9, 12],
    )
}

// Selects with bindings in a pure callback, #[native]: the select is
// in the callback's kernel.

/// [`pure_map`] with `body` under `#[native]`.
async fn native_map(body: &str) -> Result<Value> {
    load_and_await(&pure_map_program(&format!("#[native] ({body})"))).await
}

/// Catch-all binding `n =>` binds the scrutinee. `[3,6,9,12]`, fused.
#[tokio::test(flavor = "current_thread")]
async fn fused_select_catch_all() -> Result<()> {
    assert_i64s(&native_map("select x { 1 => k, n => n * k }").await?, &[3, 6, 9, 12])
}

/// Typed capture `i64 as n =>`: `[3,6,9,12]`, fused.
#[tokio::test(flavor = "current_thread")]
async fn fused_select_typed_capture() -> Result<()> {
    assert_i64s(
        &native_map("select x { 1 => k, i64 as n => n * k }").await?,
        &[3, 6, 9, 12],
    )
}

/// Typed capture used in a guard and the body: `[3,6,9,7]`, fused.
#[tokio::test(flavor = "current_thread")]
async fn fused_select_guard_capture() -> Result<()> {
    assert_i64s(
        &native_map("select x { i64 as a if a > k => a + k, i64 as a => a * k }").await?,
        &[3, 6, 9, 7],
    )
}

/// A binding select in arithmetic position: `[4,7,10,13]`, fused.
#[tokio::test(flavor = "current_thread")]
async fn fused_select_arith_wrapped() -> Result<()> {
    assert_i64s(
        &native_map("1 + (select x { 1 => k, n => n * k })").await?,
        &[4, 7, 10, 13],
    )
}

/// A non-Local scrutinee `x + 1` bound to a temp and referenced three
/// times: `[6,9,12,15]`, fused.
#[tokio::test(flavor = "current_thread")]
async fn fused_select_stabilize_multiref() -> Result<()> {
    assert_i64s(&native_map("select (x + 1) { m => m + m + m }").await?, &[6, 9, 12, 15])
}

/// A variant payload bind whose name shadows a kernel input reads the
/// payload, not the input: `[14,15,16,17]`.
#[tokio::test(flavor = "current_thread")]
async fn fused_variant_payload_shadow() -> Result<()> {
    let v = load_and_await(
        "let k = 3; \
         array::map([1, 2, 3, 4], |x: i64| { \
           let v = `Pair(x + 10, k); \
           select v { `Pair(x, b) => x + b } })",
    )
    .await?;
    assert_i64s(&v, &[14, 15, 16, 17])
}

#[tokio::test(flavor = "current_thread")]
async fn shadow_arm_binding_outer_ref() -> Result<()> {
    let v = load_and_await(
        "let n = 100; \
         array::map([1, 2, 3, 4], |x: i64| select x { 1 => n, n => n * 2 })",
    )
    .await?;
    assert_i64s(&v, &[100, 4, 6, 8])
}

/// The same under the pure node-walk: `[100,4,6,8]`.
#[tokio::test(flavor = "current_thread")]
async fn shadow_arm_binding_node_walk() -> Result<()> {
    let v = load_node_walked(
        "let n = 100; \
         array::map([1, 2, 3, 4], |x: i64| select x { 1 => n, n => n * 2 })",
    )
    .await?;
    assert_i64s(&v, &[100, 4, 6, 8])
}

// Env accounting: every per-slot grow mints bindings and every shrink
// must reverse them. Drives an impure HOF array up and down and asserts
// the registries return to the same size at the bottom of every cycle.

/// Drain `rx` until the map at `eid` emits an array of `target` length.
async fn await_map_len(
    ctx: &TestCtx,
    rx: &mut Events,
    eid: ExprId,
    target: usize,
) -> Result<()> {
    loop {
        if let Value::Array(a) = next_update(&ctx.rt, rx, eid).await?
            && a.len() == target
        {
            return Ok(());
        }
    }
}

/// `Value::Array([1, 2, …, n])`.
fn iota(n: i64) -> Value {
    let v: Vec<Value> = (1..=n).map(Value::I64).collect();
    Value::Array(netidx_value::ValArray::from(v))
}

/// `code` mapping `arr: Array<i64>` churned `cycles` times: `arr` filled
/// with `n` elements, the runtime settled, then emptied. The env stats at
/// each empty `arr`, and at the last full one.
async fn churn(code: &str, n: i64, cycles: usize) -> Result<(Vec<EnvStats>, EnvStats)> {
    let (tx, mut rx) = mpsc::channel(64);
    let ctx = init(tx).await?;
    // Kept alive so its Delete does not race the second compile.
    let _arr = ctx.rt.compile(ArcStr::from("let arr: Array<i64> = [];")).await?;
    let res = ctx.rt.compile(ArcStr::from(code)).await?;
    let eid = res.exprs[0].id;
    // From the env: a compiled Ref would mint a binding of its own and
    // skew the baseline.
    let env = ctx.rt.get_env().await?;
    let arr_id = env
        .lookup_bind(&Scope::root().lexical, &ModPath::from_iter(["arr"]))?
        .ok_or_else(|| anyhow::anyhow!("arr not in scope"))?
        .1
        .id;
    let mut bottoms = Vec::new();
    let mut peak = None;
    for _ in 0..cycles {
        ctx.rt.set(arr_id, iota(n))?;
        await_map_len(&ctx, &mut rx, eid, n as usize).await?;
        ctx.rt.wait_settled().await?;
        peak = Some(ctx.rt.env_stats().await?);
        ctx.rt.set(
            arr_id,
            Value::Array(netidx_value::ValArray::from_iter_exact(std::iter::empty())),
        )?;
        await_map_len(&ctx, &mut rx, eid, 0).await?;
        bottoms.push(ctx.rt.env_stats().await?);
    }
    ctx.shutdown().await;
    Ok((bottoms, peak.context("no cycle ran")?))
}

#[tokio::test(flavor = "current_thread")]
async fn env_accounting_grow_shrink() -> Result<()> {
    // `throttle(x)` is the async fusion boundary that forces the per-slot
    // node-walk residue this test measures.
    let (bottoms, peak) =
        churn("array::map(arr, |x| { let v = throttle(x) * 2 + 1; v })", 4, 4).await?;

    // Every bottom-of-cycle snapshot (0 slots) must be identical.
    let base = bottoms[0];
    for (i, b) in bottoms.iter().enumerate() {
        if *b != base {
            bail!(
                "env-accounting leak: cycle {i} bottom {b:?} != baseline \
                 {base:?} — a slot's instance minted bindings/refs that \
                 Slot::delete did not reverse. Full series: {bottoms:?}"
            );
        }
    }

    // The peak (N slots) must exceed the bottom, or the invariant holds
    // trivially.
    if !(peak.by_id_len > base.by_id_len) {
        bail!(
            "env-accounting test is vacuous: peak {peak:?} did not exceed \
             bottom {base:?} — per-slot bindings aren't being minted, so \
             this wouldn't catch a leak"
        );
    }
    Ok(())
}

// A statement that builds and then fails its typecheck releases what it
// registered: the REPL keeps running after it.
#[tokio::test(flavor = "current_thread")]
async fn failed_statement_releases_refs() -> Result<()> {
    let (tx, _rx) = mpsc::channel(64);
    let ctx = init(tx).await?;
    let _x = ctx.rt.compile(ArcStr::from("let x = 1;")).await?;
    let base = ctx.rt.env_stats().await?;
    for _ in 0..4 {
        let r = ctx.rt.compile(ArcStr::from(r#"{ let y = x + 1; y + "a" }"#)).await;
        if r.is_ok() {
            bail!("the ill-typed statement compiled")
        }
    }
    let after = ctx.rt.env_stats().await?;
    ctx.shutdown().await;
    if after != base {
        bail!("failed statements leaked: {base:?} -> {after:?}")
    }
    Ok(())
}

// A seqq's request queue that paid banked requests through its private
// variable takes that variable's store entry with it when its slot is
// deleted: two requests bank before `v` arrives, one is answered, the
// other is paid.
#[tokio::test(flavor = "current_thread")]
async fn deleted_sample_releases_store() -> Result<()> {
    let (bottoms, peak) = churn(
        "array::map(arr, |x| { let v = never(); v <- x; let t = never(); \
         t <- x; seqq any(x, t) { v } })",
        4,
        3,
    )
    .await?;
    let base = bottoms[0].store_len;
    if bottoms.iter().any(|b| b.store_len != base) {
        bail!("deleted slots leaked store entries: {bottoms:?}")
    }
    if !(peak.store_len > base) {
        bail!("vacuous: the store did not grow at the peak {peak:?} over {base}")
    }
    Ok(())
}

// Env/reference nodes (TryCatch, Sample, ByRef/Deref, ...) inside an
// impure callback that captures the outer `k`: each slot must resolve
// the capture without contaminating a sibling slot.

/// A catch handler that fires for the even elements only and captures
/// both the element `x` and the outer `k`, driving `res <- x + k`; an odd
/// element writes itself: `[1,5,3,7]`.
#[tokio::test(flavor = "current_thread")]
async fn impure_trycatch_catch_capture() -> Result<()> {
    assert_i64s(
        &impure_run(
            "let res = never(); \
             catch(e) res <- e ~ (x + k); \
             res <- (k /? (x % 2))? ~ x; \
             res",
        )
        .await?
        .fused_as(FuseExpect::None)
        .value,
        &[1, 5, 3, 7],
    )
}

/// A covered block that captures `k` and does not error: `x / k`.
#[tokio::test(flavor = "current_thread")]
async fn impure_trycatch_try_capture() -> Result<()> {
    assert_i64s(&impure_map("{ catch(e) -1; x / k }").await?, &[0, 0, 1, 1])
}

/// `x ~ k` emits `k` when the element fires: `[3,3,3,3]`.
#[tokio::test(flavor = "current_thread")]
async fn impure_sample_capture() -> Result<()> {
    assert_i64s(
        &impure_run("x ~ k").await?.fused_as(FuseExpect::None).value,
        &[3, 3, 3, 3],
    )
}

/// ByRef + Deref capturing `k`: `*r + x` is `[4,5,6,7]`.
#[tokio::test(flavor = "current_thread")]
async fn impure_byref_deref_capture() -> Result<()> {
    assert_i64s(
        &impure_run("let r = &k; *r + x").await?.fused_as(FuseExpect::None).value,
        &[4, 5, 6, 7],
    )
}

// Proptest swarm: random total i64 callback bodies over `x` and `k`;
// the impure callback must agree with the pure one.

/// A random single-expression i64 body over `x`, `k`, and small literals.
fn body_strategy() -> impl proptest::strategy::Strategy<Value = String> {
    use proptest::prelude::*;
    let leaf = prop_oneof![
        Just("x".to_string()),
        Just("k".to_string()),
        (0i64..5).prop_map(|n| n.to_string()),
    ];
    leaf.prop_recursive(4, 48, 8, |inner| {
        prop_oneof![
            (inner.clone(), inner.clone()).prop_map(|(a, b)| format!("({a} + {b})")),
            (inner.clone(), inner.clone()).prop_map(|(a, b)| format!("({a} - {b})")),
            (inner.clone(), inner.clone()).prop_map(|(a, b)| format!("({a} * {b})")),
            // literal-pattern select
            (inner.clone(), inner.clone(), inner.clone())
                .prop_map(|(a, b, c)| format!("(select {a} {{ 0 => {b}, _ => {c} }})")),
            // arm-binding select; `q` is fresh so no sibling arm reads it
            (inner.clone(), inner.clone(), inner.clone()).prop_map(|(a, b, c)| format!(
                "(select {a} {{ 0 => {b}, q => (q + {c}) }})"
            )),
            // tuple + accessor needs a binding (`(a,b).0` is a parse error)
            (inner.clone(), inner.clone())
                .prop_map(|(a, b)| format!("({{ let p = ({a}, {b}); p.0 }})")),
            (inner.clone(), inner.clone())
                .prop_map(|(a, b)| format!("({{ let p = ({a}, {b}); p.1 }})")),
            // struct + accessor
            (inner.clone(), inner.clone())
                .prop_map(|(a, b)| format!("({{ let s = {{f: {a}, g: {b}}}; s.f }})")),
            (inner.clone(), inner.clone())
                .prop_map(|(a, b)| format!("({{ let s = {{f: {a}, g: {b}}}; s.g }})")),
        ]
    })
}

/// The node-walk, the pure native loop and the impure callback agree on
/// `body` over the same inputs.
fn impure_matches_pure(body: &str) -> Result<(), proptest::test_runner::TestCaseError> {
    let rt = tokio::runtime::Builder::new_current_thread().enable_all().build().unwrap();
    let (walked, reference, cloned) = rt
        .block_on(async {
            let w = load_node_walked(&pure_map_program(&body)).await?;
            let r = pure_map(&body).await?;
            let c = impure_run(&body).await?.value;
            anyhow::Ok((w, r, c))
        })
        .map_err(|e| {
            proptest::test_runner::TestCaseError::fail(format!(
                "runtime error for body `{body}`: {e}"
            ))
        })?;
    proptest::prop_assert_eq!(
        &walked,
        &reference,
        "body `{}`: node-walk {:?} != fused {:?}",
        body,
        walked,
        reference
    );
    proptest::prop_assert_eq!(
        &reference,
        &cloned,
        "body `{}`: reference {:?} != clone {:?}",
        body,
        reference,
        cloned
    );
    Ok(())
}

// the cases split over eight tests, so they run side by side
proptest::proptest! {
    #![proptest_config(proptest::prelude::ProptestConfig {
        cases: 16,
        max_shrink_iters: 256,
        ..proptest::prelude::ProptestConfig::default()
    })]
    #[test]
    fn impure_matches_pure_0(body in body_strategy()) {
        impure_matches_pure(&body)?
    }
    #[test]
    fn impure_matches_pure_1(body in body_strategy()) {
        impure_matches_pure(&body)?
    }
    #[test]
    fn impure_matches_pure_2(body in body_strategy()) {
        impure_matches_pure(&body)?
    }
    #[test]
    fn impure_matches_pure_3(body in body_strategy()) {
        impure_matches_pure(&body)?
    }
    #[test]
    fn impure_matches_pure_4(body in body_strategy()) {
        impure_matches_pure(&body)?
    }
    #[test]
    fn impure_matches_pure_5(body in body_strategy()) {
        impure_matches_pure(&body)?
    }
    #[test]
    fn impure_matches_pure_6(body in body_strategy()) {
        impure_matches_pure(&body)?
    }
    #[test]
    fn impure_matches_pure_7(body in body_strategy()) {
        impure_matches_pure(&body)?
    }
}

// `NodeShape` asserts on the compiled artifact: `foo * 6` with `foo`
// external fuses into one kernel with a scalar input.
#[tokio::test(flavor = "current_thread")]
async fn node_shape_external_scalar() -> Result<()> {
    use graphix_compiler::{
        fusion::kernel_abi::{PrimType, prim_type},
        node_shape::{KernelMatcher, NodeShape},
    };

    let (tx, _rx) = mpsc::channel(10);
    let ctx = init(tx).await?;
    let _first = ctx.rt.compile(ArcStr::from("let foo = 7;")).await?;
    let res = ctx.rt.compile(ArcStr::from("foo * 6")).await?;
    let eid = res.exprs[0].id;

    let spec = NodeShape::fused(
        KernelMatcher::new().returns(prim_type(PrimType::I64)).params(&["foo"]),
    );
    ctx.rt.match_shape(eid, spec).await?;

    // A wrong criterion must produce a mismatch.
    let bad = NodeShape::fused(KernelMatcher::new().params(&["nope"]));
    let err = ctx.rt.match_shape(eid, bad).await;
    assert!(err.is_err(), "matcher should reject a wrong spec, but passed");

    // Asserting a plain node on a fused root must fail too.
    let bad2 = NodeShape::node("Block");
    assert!(
        ctx.rt.match_shape(eid, bad2).await.is_err(),
        "root is Fused, a Block spec should not match"
    );

    ctx.shutdown().await;
    Ok(())
}

// A node is matched by its own kind's name and refused by another's
// (fusion off, so the root is the node itself, not a kernel).
#[tokio::test(flavor = "current_thread")]
async fn node_shape_matches_by_kind_name() -> Result<()> {
    use graphix_compiler::node_shape::NodeShape;

    let (tx, _rx) = mpsc::channel(10);
    let ctx = TestCtx::start(
        config(tx, crate::TEST_REGISTER, vec![], |_| {})?
            .flags(CFlag::FusionDisabled.into()),
    )
    .await?;
    let res = ctx.rt.compile(ArcStr::from(r#""a""#)).await?;
    let eid = res.exprs[0].id;
    ctx.rt.match_shape(eid, NodeShape::node("Constant")).await?;
    assert!(
        ctx.rt.match_shape(eid, NodeShape::node("Other")).await.is_err(),
        "a Constant matched the kind Other"
    );
    ctx.shutdown().await;
    Ok(())
}

#[tokio::test(flavor = "current_thread")]
async fn load_just_bind_no_output() -> Result<()> {
    // A file whose last statement is a Bind emits nothing; `load()`
    // reports `output: false`.
    let (tx, _rx) = mpsc::channel(10);
    let ctx = init(tx).await?;
    let res = ctx.rt.load(Load::Text(ArcStr::from("let x = 5"))).await?;
    let comp = res.exprs.first().ok_or_else(|| anyhow::anyhow!("no comp expr"))?;
    assert!(!comp.output, "let-only file should have output=false");
    ctx.shutdown().await;
    Ok(())
}

#[tokio::test]
async fn effect_rejection_preserves_native_children() -> Result<()> {
    for code in [
        "{ let x = 1; let c = count(x); #[native] c + 1 }",
        "{ let f = |x: i64| { let c = count(x); #[native] c + 1 }; f(1) }",
        "{ let x = 1; let r = &x; let v = *r; #[native] v + 1 }",
    ] {
        let (tx, _rx) = mpsc::channel(10);
        let ctx = init(tx).await?;
        let before = ctx.rt.fusion_stats().await?;
        ctx.rt.compile(ArcStr::from(code)).await?;
        let stats = ctx.rt.fusion_stats().await?;
        assert!(
            stats.rejected_before_emit > before.rejected_before_emit,
            "{code}: {stats:?}"
        );
        assert!(stats.fused > before.fused, "{code}: {stats:?}");
        ctx.shutdown().await;
    }
    Ok(())
}

#[tokio::test]
async fn effect_rejection_reports_native_blocker() -> Result<()> {
    let (tx, _rx) = mpsc::channel(10);
    let ctx = init(tx).await?;
    let error = ctx
        .rt
        .compile(arcstr::literal!("#[native] count(1)"))
        .await
        .expect_err("stateful builtin must reject #[native]");
    let message = format!("{error:#}");
    assert!(message.contains("count(1)"), "{message}");
    assert!(message.contains("fast-call entry"), "{message}");
    ctx.shutdown().await;
    Ok(())
}

// A `#[native]` call names why its callee has no kernel, the callee one
// call deeper included.
#[tokio::test]
async fn native_reports_callee_cause() -> Result<()> {
    let (tx, _rx) = mpsc::channel(10);
    let ctx = init(tx).await?;
    for prog in [
        "{ let a = 5; let g = |x: i64| uniq(x) + 1; #[native] g(a) }",
        "{ let a = 5; let g = |x: i64| uniq(x) + 1; \
         let h = |x: i64| g(x) * 3; #[native] h(a) }",
    ] {
        let error = ctx
            .rt
            .compile(ArcStr::from(prog))
            .await
            .expect_err("uniq must reject #[native]");
        let message = format!("{error:#}");
        assert!(message.contains("`uniq` has no fast-call entry"), "{prog}: {message}");
    }
    ctx.shutdown().await;
    Ok(())
}

// Of two refusals, the one reported is the first in source order, as the
// serial walk's is.
#[tokio::test]
async fn native_reports_first_refusal() -> Result<()> {
    let (tx, _rx) = mpsc::channel(10);
    let ctx = init(tx).await?;
    let error = ctx
        .rt
        .compile(arcstr::literal!(
            "{ let a = 5; let g = |x: i64| uniq(x) + 1; \
             let r = { #[native] g(a); #[native] once(a); 0 }; r }"
        ))
        .await
        .expect_err("both parts must reject #[native]");
    let message = format!("{error:#}");
    assert!(message.contains("g(a)"), "{message}");
    ctx.shutdown().await;
    Ok(())
}

#[tokio::test]
async fn native_block_discards_unused_reference() -> Result<()> {
    let (tx, _rx) = mpsc::channel(10);
    let ctx = init(tx).await?;
    ctx.rt
        .compile(arcstr::literal!("#[native] { let x = 1; let unused = &x; x + 1 }"))
        .await?;
    ctx.shutdown().await;
    Ok(())
}

#[tokio::test]
async fn root_rejection_preserves_binding_values_and_dead_statements() -> Result<()> {
    assert_eq!(
        load_and_await(
            "let x = #[native] 1 + 2; \
             #[native] { let unused = never<i64>(x); x * 2 }"
        )
        .await?,
        Value::I64(6)
    );
    Ok(())
}

// A `never()` arm is a bottom production of the merge shape: the select
// fuses, fires only with the scrutinee, and never writes a connect.
const NEVER_ARM_FUSES: &str = r#"
{
  let x = 0;
  x <- select x { n if n < 4 => n + 1, _ => never() };
  let s = #[native] select x { 1 | 3 => x * 10, _ => never() };
  let n = 0;
  n <- s ~ (n + 1);
  let last = 0;
  last <- s;
  let t = #[native] select x { 2 => "two", _ => never<string>(x) };
  let k = 0;
  k <- t ~ (k + 1);
  select x { 4 => n * 1000 + k * 100 + last, _ => never() }
}
"#;

run!(never_arm_fuses, NEVER_ARM_FUSES, is(Value::I64(2130)); FuseExpect::Jit);

// An arm whose body is bottom-TYPED but not `never()` still runs: `g`
// returns the connect's bottom, so the arm's value is a bottom of the
// merge shape, but the call must reach `g` and land the write. The
// select node-walks (the callee has no kernel); the guard below fuses.
const BOTTOM_TYPED_ARM_RUNS: &str = r#"
{
  let z = 0;
  let g = |y| z <- y;
  let w = 5;
  select w { i64:0 => 1, _ => g(w) };
  select z { 0 => never(), n => n }
}
"#;

run!(bottom_typed_arm_runs, BOTTOM_TYPED_ARM_RUNS, is(Value::I64(5)); FuseExpect::Jit);

// A `never(args..)` arm is a standing bottom whatever its args do, but
// the args are consumed: the handler-ful `?` inside one delivers its
// raise at the fire of `x` that takes the arm (its select node-walks: a
// raise to a handler under an arm is refused a kernel).
// CR claude for claude: [doc-drift/medium] The comment above says a raise to a handler
// under an arm is refused a kernel. strict_fusion.md says a handler-ful `?` in an arm's
// body fuses, and it does once the select's type is decided: `let w: i64 = #[native]
// select x { 2 => error(`E(n))?, _ => x }` fuses and gives 0 here, and 1 for the `E(x)`
// form, in both engines. What keeps this select and ARM_RAISE_STANDING_INPUT's
// node-walked is the open result type of `error(..)?` ("discarded result of type '_N
// doesn't classify", see Qop::typecheck0_with). So FuseExpect::None pins that cliff,
// and neither JIT run runs the kernel the next comment speaks of. Fix both comments;
// once the cliff is fixed, put `#[native]` on the selects and assert FuseExpect::Jit.
// probe: design/review-2026-11-16/repro/tests-fusion-arm-raise-defuses.sh
// (tests-fusion-03)
const NEVER_ARM_ARGS_RAISE: &str = r#"
{
  let x = array::iter([1, 2, 3]);
  let n = 0;
  let v = { catch(e) n <- e ~ n + 1; select x { 2 => never(error(`E(x))?), _ => x } };
  select count(x) { 3 => n, _ => never() }
}
"#;

run!(never_arm_args_raise, NEVER_ARM_ARGS_RAISE, is(Value::I64(1)); FuseExpect::None);

// The error derives from `n`, which stands when the arm is entered:
// nothing fires in the arm, so nothing raises and `n` stays 0, in the
// node-walk as in a kernel reading `n` standing.
const ARM_RAISE_STANDING_INPUT: &str = r#"
{
  let x = array::iter([1, 2, 3]);
  let n = 0;
  { catch(e) n <- e ~ n + 1; select x { 2 => never(error(`E(n))?), _ => x } };
  select count(x) { 3 => n, _ => never() }
}
"#;

run!(arm_raise_standing_input_does_not_raise, ARM_RAISE_STANDING_INPUT, is(Value::I64(0)); FuseExpect::None);

// The soak's shape: a call into a connecting body inside a never arm of
// a collection callback. The call must reach `g` and land the write;
// the map region node-walks (the callee has no kernel), the guard fuses.
const NEVER_ARM_ARGS_EFFECT: &str = r#"
{
  let z = 0;
  let g = |y| z <- y;
  array::map([1, null], |v| select v { i64 as n => never(g(n)), null as _ => true });
  select z { 0 => never(), n => n }
}
"#;

run!(never_arm_args_effect, NEVER_ARM_ARGS_EFFECT, is(Value::I64(1)); FuseExpect::Jit);

// A tail call whose new value for one composite formal is another
// formal's old value: the rebind owns every new value before an old one
// drops.
const TAIL_REBIND_SWAPPED_COMPOSITES: &str = r#"
{
  let rec f = |n: i64, a: Array<i64>, b: Array<i64>| -> Array<i64> select n {
    0 => b,
    n => f(n - 1, [n, n, n, n], a)
  };
  #[native] f(3, [0], [1])
}
"#;

run!(tail_rebind_swapped_composites, TAIL_REBIND_SWAPPED_COMPOSITES, |v: Result<&Value>| {
    match v {
        Ok(Value::Array(a)) => a.iter().all(|v| *v == Value::I64(2)) && a.len() == 4,
        _ => false,
    }
}; FuseExpect::Jit);

// A let shadowing a formal is a body local like any other: the rebind
// drops it by position, and the formal's new value is its clone.
const TAIL_REBIND_SHADOWED_FORMAL: &str = r#"
{
  let rec f = |n: i64, a: Array<i64>| -> Array<i64> {
    let a = [n, n, n];
    select n { 0 => a, n => f(n - 1, a) }
  };
  #[native] f(3, [7])
}
"#;

run!(tail_rebind_shadowed_formal, TAIL_REBIND_SHADOWED_FORMAL, |v: Result<&Value>| {
    match v {
        Ok(Value::Array(a)) => a.iter().all(|v| *v == Value::I64(0)) && a.len() == 3,
        _ => false,
    }
}; FuseExpect::Jit);

// A string read into a value-shaped formal is owned (a string read
// clones), in a lambda call and in a tail rebind.
const STRING_READ_INTO_VALUE_FORMAL: &str = r#"
{
  let g = |v: [string, null]| -> i64 select v { null as _ => 0, _ => 1 };
  let rec f = |n: i64, acc: i64, last: [string, null]| -> [string, null] {
    let s = "s[n]";
    select n { 0 => select acc { 5 => last, _ => null }, n => f(n - 1, acc + g(s), s) }
  };
  #[native] f(5, 0, null)
}
"#;

run!(string_read_into_value_formal, STRING_READ_INTO_VALUE_FORMAL, |v: Result<&Value>| {
    matches!(v, Ok(Value::String(s)) if &**s == "s1")
}; FuseExpect::Jit);

// Two constants equal under `==` but not identical keep their own
// symbols: -0.0 is not 0.0.
const DISTINCT_ZERO_CONSTANTS: &str = r#"
{
  let k = 6;
  #[native] select k { 5 => {"a" => 0.0}, _ => {"a" => -0.0} }
}
"#;

run!(distinct_zero_constants, DISTINCT_ZERO_CONSTANTS, |v: Result<&Value>| match v {
    Ok(Value::Map(m)) => matches!(
        m.get(&Value::from("a")),
        Some(Value::F64(x)) if *x == 0.0 && x.is_sign_negative()
    ),
    _ => false,
}; FuseExpect::Jit);

// A guarded nested tuple pattern: its leaf binds read through an
// interior pointer the guard prologue computes in straight-line code.
const NESTED_TUPLE_GUARD: &str = r#"
{
  let a = ((7, 1), 2);
  let limit = 5;
  #[native] select a { ((x, y), z) if x > limit => x + y + z, _ => 0 }
}
"#;

run!(nested_tuple_guard, NESTED_TUPLE_GUARD, |v: Result<&Value>| {
    matches!(v, Ok(Value::I64(10)))
}; FuseExpect::Jit);

// An owned composite scrutinee in tail position: every terminator drops
// it with the rest of the env.
const TAIL_SELECT_OWNED_SCRUTINEE: &str = r#"
{
  let rec f = |n: i64, acc: i64| -> i64 select (n, acc) {
    (0, a) => a,
    (m, a) => f(m - 1, a + m)
  };
  #[native] f(10, 0)
}
"#;

run!(tail_select_owned_scrutinee, TAIL_SELECT_OWNED_SCRUTINEE, |v: Result<&Value>| {
    matches!(v, Ok(Value::I64(55)))
}; FuseExpect::Jit);

// A string arm widens to a value-shaped merge.
const STRING_ARM_VALUE_MERGE: &str = r#"
{
  let x = 0;
  #[native] select x { 0 => "a", _ => null }
}
"#;

run!(string_arm_value_merge, STRING_ARM_VALUE_MERGE, |v: Result<&Value>| {
    matches!(v, Ok(Value::String(s)) if &**s == "a")
}; FuseExpect::Jit);

// A recursive body whose activations each own a nested loop's slot
// chain, at alternating depth: a shrink deletes the activations below it,
// and they free their chains.
const DELETED_ACTIVATIONS_FREE_CHAINS: &str = r#"
{
  let rec f = |k: i64, a: Array<Array<i64>>| -> i64 select k {
    0 => 0,
    _ => array::len(array::map(a, |r| array::map(r, |x| x + k))) + f(k - 1, a)
  };
  let d = array::iter([20, 1, 20, 1, 3]);
  let r = #[native] f(d, [[1, 2], [3, 4]]);
  select count(r) { 5 => r, _ => never() }
}
"#;

run!(deleted_activations_free_chains, DELETED_ACTIVATIONS_FREE_CHAINS, |v: Result<&Value>| {
    matches!(v, Ok(Value::I64(6)))
}; FuseExpect::Jit);

// A loop over calls to a recursive callee, at alternating length: a
// dropped slot's block frees the callee's activation tree.
const DROPPED_SLOTS_FREE_TREES: &str = r#"
{
  let rec f = |k: i64| -> i64 select k { 0 => 0, _ => k + f(k - 1) };
  let src = array::iter([[1, 2, 3, 4, 5, 6], [1], [4, 5, 6], [2]]);
  let r = #[native] array::map(src, |x| f(x));
  select count(r) { 4 => r, _ => never() }
}
"#;

run!(dropped_slots_free_trees, DROPPED_SLOTS_FREE_TREES, |v: Result<&Value>| {
    matches!(v, Ok(Value::Array(a)) if a.len() == 1 && a[0] == Value::I64(3))
}; FuseExpect::Jit);
// A float `%` is Rust's (`fmod`: the sign of the dividend) in both
// engines and fuses.
const FLOAT_REM_FUSES: &str = r#"
{
  let x = -7.5;
  let y = 2.;
  let z = f32:5.5;
  let w = f32:2.;
  let a = #[native] (x % y);
  let b = #[native] (z % w);
  (a, b)
}
"#;

run!(float_rem_fuses, FLOAT_REM_FUSES, |v: Result<&Value>| match v {
    Ok(Value::Array(a)) => a[0] == Value::F64(-1.5) && a[1] == Value::F32(1.5),
    _ => false,
}; FuseExpect::Jit);

// Region inputs resolve by BindId, so a capture and an argument of one
// basename are two inputs.
const SHADOWED_INPUTS_FUSE: &str = r#"
{
  let x = [1, 2, 3];
  let f = |y: i64| y + array::len(x);
  let x = [4, 5];
  let r = #[native] f(array::len(x));
  r
}
"#;

run!(shadowed_inputs_fuse, SHADOWED_INPUTS_FUSE, is(Value::I64(5)); FuseExpect::Jit);

// A statically resolved call of a lambda literal has a kernel.
const LAMBDA_LITERAL_CALL_FUSES: &str = r#"
{
  let n = 3;
  let r = #[native] ((|x: i64| x * 2 + 1)(n));
  r
}
"#;

run!(lambda_literal_call_fuses, LAMBDA_LITERAL_CALL_FUSES, is(Value::I64(7)); FuseExpect::Jit);

// A call that is the argument of a node fusion does not descend into
// as a whole (a builtin without a fast call) is its own region: the
// kernel whose only input is `m` is the loop's call.
const LOOP_UNDER_A_NODE_WALKED_BUILTIN: &str = r#"
{
  let m = 10;
  let rec f = |n: i64, acc: i64| -> i64 select n { 0 => acc, _ => f(n - 1, acc + n) };
  count(f(m, 0))
}
"#;

run!(loop_under_a_node_walked_builtin, LOOP_UNDER_A_NODE_WALKED_BUILTIN, is(Value::I64(1)); FuseExpect::Jit; shape: graphix_compiler::node_shape::NodeShape::contains_fused(
    graphix_compiler::node_shape::KernelMatcher::new().params(&["m"])
));

// The same in every position a failed region descends: an array element
// beside a node-walked sibling, an operand, a sample, a connect.
const LOOP_BESIDE_NODE_WALKED_SIBLINGS: &str = r#"
{
  let m = 10;
  let rec f = |n: i64, acc: i64| -> i64 select n { 0 => acc, _ => f(n - 1, acc + n) };
  let y = never();
  y <- #[native] f(m, 0);
  let a = [#[native] f(m, 0), count(m)];
  let b = (#[native] f(m, 0)) + count(m);
  let c = m ~ (#[native] f(m, 0));
  select y { y => (a, b, c, y) }
}
"#;

run!(loop_beside_node_walked_siblings, LOOP_BESIDE_NODE_WALKED_SIBLINGS, |v: Result<&Value>| match v {
    Ok(Value::Array(t)) => matches!(
        &t[..],
        [Value::Array(a), Value::I64(56), Value::I64(55), Value::I64(55)]
            if matches!(&a[..], [Value::I64(55), Value::I64(1)])
    ),
    _ => false,
}; FuseExpect::Jit);

// A local `let rec` fuses wherever its block sits: an operand, an array
// element, a collection callback. A kernel calls a local lambda
// statically, so the binding emits nothing.
const LOCAL_LET_REC_IN_NESTED_BLOCKS: &str = r#"
{
  let a = { let rec f = |n: i64, acc: i64| -> i64 select n { 0 => acc, _ => f(n - 1, acc + n) }; #[native] f(10, 0) } + 1;
  let b = [1, { let rec f = |n: i64, acc: i64| -> i64 select n { 0 => acc, _ => f(n - 1, acc + n) }; #[native] f(10, 0) }];
  let c = array::init(2, |x| { let rec f = |n: i64, acc: i64| -> i64 select n { 0 => acc, _ => f(n - 1, acc + n) }; #[native] f(10, x) });
  (a, b, c)
}
"#;

run!(local_let_rec_in_nested_blocks, LOCAL_LET_REC_IN_NESTED_BLOCKS, |v: Result<&Value>| match v {
    Ok(Value::Array(t)) => match &t[..] {
        [Value::I64(56), Value::Array(b), Value::Array(c)] => {
            matches!(&b[..], [Value::I64(1), Value::I64(55)])
                && matches!(&c[..], [Value::I64(55), Value::I64(56)])
        }
        _ => false,
    },
    _ => false,
}; FuseExpect::Jit);

// A lambda bound by a `let` inside a loop body does not keep the loop
// out of native code.
const LOCAL_LAMBDA_IN_A_LOOP_BODY: &str = r#"
{
  let rec g = |n: i64| -> i64 select n { 0 => { let h = |k: i64| k + 1; h(n) }, _ => g(n - 1) };
  #[native] g(3)
}
"#;

run!(local_lambda_in_a_loop_body, LOCAL_LAMBDA_IN_A_LOOP_BODY, is(Value::I64(1)); FuseExpect::Jit);

// A lambda call whose arguments do not all fuse (an effect, a stateful
// builtin) fuses with each such argument as a feeder: the node-walk runs
// it and the kernel reads its production as an input.
const CALL_FED_BY_NODE_WALKED_ARGS: &str = r#"
{
  let rec f = |n: i64, acc: i64| -> i64 select n { 0 => acc, _ => f(n - 1, acc + n) };
  let a = f(10, { let s = 0; s <- 1; s });
  let b = f(10, count(a));
  select count(a) { 2 => (a, b), _ => never() }
}
"#;

run!(call_fed_by_node_walked_args, CALL_FED_BY_NODE_WALKED_ARGS, |v: Result<&Value>| match v {
    Ok(Value::Array(t)) => matches!(&t[..], [Value::I64(56), Value::I64(57)]),
    _ => false,
}; FuseExpect::Jit; shape: graphix_compiler::node_shape::NodeShape::contains_fused(
    graphix_compiler::node_shape::KernelMatcher::new().params(&["arg"])
));

// A select nested in tail position reads its outer arm's binds on every
// path: a tail jump in one inner arm drops them at run time only, and
// the sibling arm still reads them (the `filter_map` shape).
const NESTED_TAIL_SELECT_KEEPS_OUTER_BINDS: &str = r#"
{
  type L = [`C(i64, L), `N];
  let rec fm = |l: L| -> L select l {
    `N => `N,
    `C(x, rest) => select x > 1 { false => fm(rest), true => `C(x, fm(rest)) }
  };
  let r = #[native] fm(`C(1, `C(2, `C(3, `N))));
  r
}
"#;

run!(nested_tail_select_keeps_outer_binds, NESTED_TAIL_SELECT_KEEPS_OUTER_BINDS, |v: Result<&Value>| match v {
    Ok(Value::Array(a)) => match &a[..] {
        [Value::String(c), Value::I64(2), Value::Array(t)] if &**c == "C" => matches!(
            &t[..],
            [Value::String(c), Value::I64(3), Value::String(n)] if &**c == "C" && &**n == "N"
        ),
        _ => false,
    },
    _ => false,
}; FuseExpect::Jit);

// A nullable's non-scalar payload binds natively: a string, an array, a
// struct; the guard's masked bind of a null is a drop-safe default.
const NULLABLE_VALUE_BINDS: &str = r#"
{
  let s: [null, string] = "abc";
  let z: [null, string] = null;
  let a: [null, Array<i64>] = [1, 2, 3];
  let t: [null, {x: i64, y: string}] = {x: 3, y: "ab"};
  let b = #[native] select s { null as _ => 0, s => str::len(s) };
  let c = #[native] select z { null as _ => 10, s if str::len(s) > 1 => 1, _ => 2 };
  let d = #[native] select a { null as _ => 0, a => array::len(a) };
  let e = #[native] select t { null as _ => 0, t => t.x + str::len(t.y) };
  (b, c, d, e)
}
"#;

run!(nullable_value_binds, NULLABLE_VALUE_BINDS, |v: Result<&Value>| match v {
    Ok(Value::Array(t)) => {
        matches!(&t[..], [Value::I64(3), Value::I64(10), Value::I64(3), Value::I64(5)])
    }
    _ => false,
}; FuseExpect::Jit);

// Slice patterns bind their rest, head and whole slice natively, as
// owned subslices; a guard's masked bind of a short array reads empty.
const SLICE_REST_BINDS: &str = r#"
{
  let rec g = |a: Array<i64>, acc: i64| -> i64 select a { [] => acc, [x, tail..] => g(tail, acc + x) };
  let a = [1, 2, 3];
  let p = #[native] g([1, 2, 3, 4], 0);
  let q = #[native] select a { [init.., l] => l * 10 + array::len(init), [] => 0 };
  let r = #[native] select a { all@ [x, ..] => x + array::len(all), [] => 0 };
  let s = #[native] select [5] { [x, rest..] if array::len(rest) > 0 => x, [x, ..] => x + 100, [] => 0 };
  (p, q, r, s)
}
"#;

run!(slice_rest_binds, SLICE_REST_BINDS, |v: Result<&Value>| match v {
    Ok(Value::Array(t)) => {
        matches!(&t[..], [Value::I64(10), Value::I64(32), Value::I64(4), Value::I64(105)])
    }
    _ => false,
}; FuseExpect::Jit);

// A composite pattern binds non-scalar elements natively: strings and
// arrays out of arrays, tuples and structs.
const NON_SCALAR_ELEMENT_BINDS: &str = r#"
{
  let rec g = |a: Array<string>, acc: i64| -> i64 select a { [] => acc, [s, tail..] => g(tail, acc + str::len(s)) };
  let p = #[native] g(["ab", "c"], 0);
  let q = #[native] select (3, "abcd") { (n, s) => n + str::len(s) };
  let r = #[native] select {x: 3, y: "ab"} { {x, y} => x + str::len(y) };
  let s = #[native] select [[1, 2], [3]] { [a, b] => array::len(a) * 10 + array::len(b), _ => 0 };
  (p, q, r, s)
}
"#;

run!(non_scalar_element_binds, NON_SCALAR_ELEMENT_BINDS, |v: Result<&Value>| match v {
    Ok(Value::Array(t)) => {
        matches!(&t[..], [Value::I64(3), Value::I64(7), Value::I64(5), Value::I64(21)])
    }
    _ => false,
}; FuseExpect::Jit);

// A primitive union is one two-word Value in a kernel: a loop may return
// one, and a select over one tests and binds its members natively.
const PRIMITIVE_UNION_VALUES: &str = r#"
{
  let rec g = |n: i64| select n { 0 => 1.5, 1 => 2, _ => g(n - 1) };
  let n = 0;
  let u = select n { 0 => null, 1 => 7, _ => 2.5 };
  let a = #[native] g(5);
  let b = #[native] g(0);
  let c = #[native] select g(0) { i64 as i => i, f => cast<i64>(f)$ + 10 };
  let d = #[native] select u { null as _ => 99, i64 as i => i, f64 as _ => 3 };
  (a, b, c, d)
}
"#;

run!(primitive_union_values, PRIMITIVE_UNION_VALUES, |v: Result<&Value>| match v {
    Ok(Value::Array(t)) => {
        matches!(&t[..], [Value::I64(2), Value::F64(b), Value::I64(11), Value::I64(99)] if *b == 1.5)
    }
    _ => false,
}; FuseExpect::Jit);

// A varint is a Value in a kernel: it passes through and casts natively;
// its arithmetic stays in the node-walk.
const VARINT_VALUES: &str = r#"
{
  let z = z64:-5;
  let n = 300;
  let a = #[native] cast<i64>(z)$ + 1;
  let b = #[native] cast<v64>(n)$;
  let c = #[native] select n { 300 => v32:7, _ => v32:0 };
  (a, b, c)
}
"#;

run!(varint_values, VARINT_VALUES, |v: Result<&Value>| match v {
    Ok(Value::Array(t)) => matches!(&t[..], [Value::I64(-4), Value::V64(300), Value::V32(7)]),
    _ => false,
}; FuseExpect::Jit);

// Over a result union, `error as _` tests the error tag and a later
// untested bind reads the success payload.
const RESULT_UNION_BINDS: &str = r#"
{
  let o: [Error<`E>, string] = "abc";
  let e: [Error<`E>, string] = error(`E);
  let a = #[native] select o { error as _ => 0, s => str::len(s) };
  let b = #[native] select e { error as _ => 10, s => str::len(s) };
  (a, b)
}
"#;

run!(result_union_binds, RESULT_UNION_BINDS, |v: Result<&Value>| match v {
    Ok(Value::Array(t)) => matches!(&t[..], [Value::I64(3), Value::I64(10)]),
    _ => false,
}; FuseExpect::Jit);

// A lambda that captures a recursive lambda calls it statically: the
// capture takes no slot, so the caller fuses.
const CAPTURED_RECURSION_CALLS_STATICALLY: &str = r#"
{
  let rec build = |n: i64| -> i64 select n { 0 => 1, _ => 2 * build(n - 1) };
  let run = |i: i64| -> i64 build(i) + 1;
  let r = #[native] run(3);
  r
}
"#;

run!(captured_recursion_calls_statically, CAPTURED_RECURSION_CALLS_STATICALLY, |v: Result<&Value>| {
    matches!(v, Ok(Value::I64(9)))
}; FuseExpect::Jit);

// A scalar literal matches over an option or a result by tag, then by
// payload.
const LITERAL_OVER_A_VALUE_SCRUTINEE: &str = r#"
{
  let f = |n: i64| select n { 0 => 100, _ => error(`E) };
  let o: [null, i64] = 5;
  let a = #[native] select f(0) { 100 => 1, _ => 2 };
  let b = #[native] select f(1) { 100 => 1, _ => 2 };
  let c = #[native] select o { 5 => 1, _ => 2 };
  (a, b, c)
}
"#;

run!(literal_over_a_value_scrutinee, LITERAL_OVER_A_VALUE_SCRUTINEE, |v: Result<&Value>| match v {
    Ok(Value::Array(t)) => matches!(&t[..], [Value::I64(1), Value::I64(2), Value::I64(1)]),
    _ => false,
}; FuseExpect::Jit);

// A varint is a two-word Value: its literal matches by its own tag, not
// its fixed-width prim's.
const LITERAL_OVER_A_VARINT: &str = r#"
{
  let z: z32 = z32:0;
  let v: v64 = v64:7;
  let a = #[native] select z { z32:0 => 1, _ => 2 };
  let b = #[native] select v { v64:7 => 1, _ => 2 };
  let c = #[native] select v { v64:0 => 1, _ => 2 };
  (a, b, c)
}
"#;

run!(literal_over_a_varint, LITERAL_OVER_A_VARINT, |v: Result<&Value>| match v {
    Ok(Value::Array(t)) => matches!(&t[..], [Value::I64(1), Value::I64(1), Value::I64(2)]),
    _ => false,
}; FuseExpect::Jit);

// Variant payload patterns nest natively: a variant in a payload, a
// literal in a payload, binds under both, a guard over a nested bind.
const NESTED_VARIANT_PATTERNS: &str = r#"
{
  type S = [`Connect, `Panel([`D, `Q])];
  type T = [`A(`B(i64, string)), `C];
  type L = [`K(i64, L), `N];
  let rec g = |l: L, acc: i64| -> i64 select l {
    `N => acc,
    `K(0, rest) => g(rest, acc + 100),
    `K(x, rest) => g(rest, acc + x)
  };
  let s: S = `Panel(`Q);
  let t: T = `A(`B(7, "xy"));
  let a = #[native] select s { `Connect => 0, `Panel(`Q) => 1, `Panel(`D) => 2 };
  let b = #[native] select t { `A(`B(n, y)) if n > 3 => n + str::len(y), `A(_) => 1, `C => 0 };
  let c = #[native] g(`K(1, `K(0, `K(3, `N))), 0);
  (a, b, c)
}
"#;

run!(nested_variant_patterns, NESTED_VARIANT_PATTERNS, |v: Result<&Value>| match v {
    Ok(Value::Array(t)) => matches!(&t[..], [Value::I64(1), Value::I64(9), Value::I64(104)]),
    _ => false,
}; FuseExpect::Jit);

// A collection handed a self-recursive function itself fuses whole: the
// loop runs the callback instance's body inline, and its self-calls call
// that instance's kernel, a tail recursion's native loop included.
run!(native_collection_of_a_recursive_function, r#"{
    #[tail_recursive]
    let rec tri = |n: i64, acc: i64| -> i64 select n { 0 => acc, _ => tri(n - 1, acc + n) };
    #[tail_recursive]
    let rec step = |acc: i64, x: i64| -> i64 select x { 0 => acc, _ => step(acc + x, x - 1) };
    let rec sum = |n: i64| -> i64 select n { 0 => 0, _ => n + sum(n - 1) };
    let rec fib = |n: i64| -> i64 select n { 0 => 0, 1 => 1, _ => fib(n - 1) + fib(n - 2) };
    let xs = [1, 2, 3, 10];
    (#[native] array::map(xs, fib), #[native] array::map(xs, sum),
        #[native] array::fold(xs, 0, step), #[native] array::fold(xs, 0, tri))
}"#, prints("[[i64:1, i64:1, i64:2, i64:55], [i64:1, i64:3, i64:6, i64:55], i64:65, i64:55]");
    FuseExpect::Jit);

// A collection callback that does not fuse whole (a stateful builtin
// beside the loop) runs its fusing regions natively in every slot: the
// slots' instances take the kernels the prototype's fusion built. The
// slots are the only place a kernel can run.
const CALLBACK_REGIONS_FUSE_IN_SLOTS: &str = r#"
array::map([1, 2, 3], |x| {
  let rec lp = |n: i64, a: i64| -> i64 select n { 0 => a, _ => lp(n - 1, a + n) };
  let l = #[native] lp(100, x);
  l + count(x)
})
"#;

run!(callback_regions_fuse_in_slots, CALLBACK_REGIONS_FUSE_IN_SLOTS, |v: Result<&Value>| match v {
    Ok(Value::Array(m)) => {
        matches!(&m[..], [Value::I64(5052), Value::I64(5053), Value::I64(5054)])
    }
    _ => false,
}; FuseExpect::Jit);

const FOLD_CALLBACK_REGIONS_FUSE_IN_SLOTS: &str = r#"
array::fold([1, 2], 0, |acc, x| {
  let rec lp = |n: i64, a: i64| -> i64 select n { 0 => a, _ => lp(n - 1, a + n) };
  let l = #[native] lp(10, x);
  acc + l + count(x)
})
"#;

run!(fold_callback_regions_fuse_in_slots, FOLD_CALLBACK_REGIONS_FUSE_IN_SLOTS, is(Value::I64(115)); FuseExpect::Jit);

// A slot's call fed by a node-walked argument takes the prototype's
// kernel with the slot's own feeder.
const FED_CALLBACK_REGIONS_FUSE_IN_SLOTS: &str = r#"
array::map([1, 2, 3], |x| {
  let rec lp = |n: i64, a: i64| -> i64 select n { 0 => a, _ => lp(n - 1, a + n) };
  lp(10, count(x) + x)
})
"#;

run!(fed_callback_regions_fuse_in_slots, FED_CALLBACK_REGIONS_FUSE_IN_SLOTS, |v: Result<&Value>| match v {
    Ok(Value::Array(m)) => matches!(&m[..], [Value::I64(57), Value::I64(58), Value::I64(59)]),
    _ => false,
}; FuseExpect::Jit);

// Each slot runs the fed kernel: one run a slot, where a slot that did not
// take the prototype's kernel would node-walk its call.
#[cfg(debug_assertions)]
#[tokio::test(flavor = "current_thread")]
async fn fed_callback_kernel_runs_in_each_slot() -> Result<()> {
    let (v, (fused, _)) = load_and_count(FED_CALLBACK_REGIONS_FUSE_IN_SLOTS).await?;
    assert!(
        matches!(&v, Value::Array(m) if m[..] == [Value::I64(57), Value::I64(58), Value::I64(59)]),
        "{v}"
    );
    assert_eq!(fused, 3, "fused kernel runs");
    Ok(())
}

// A collection nested in a slot's callback shares its own prototype's
// kernels with its slots.
const NESTED_CALLBACK_REGIONS_FUSE_IN_SLOTS: &str = r#"
{
  let rec lp = |n: i64, a: i64| -> i64 select n { 0 => a, _ => lp(n - 1, a + n) };
  array::map([1, 2], |x| array::map([x, 10], |y| { let l = #[native] lp(10, y); l + count(y) }))
}
"#;

run!(nested_callback_regions_fuse_in_slots, NESTED_CALLBACK_REGIONS_FUSE_IN_SLOTS, |v: Result<&Value>| match v {
    Ok(Value::Array(t)) => match &t[..] {
        [Value::Array(a), Value::Array(b)] => {
            matches!(&a[..], [Value::I64(57), Value::I64(66)])
                && matches!(&b[..], [Value::I64(58), Value::I64(66)])
        }
        _ => false,
    },
    _ => false,
}; FuseExpect::Jit);

// A shared kernel's `?` raises to the handler of the slot that runs it:
// only the third element overflows, and only its slot's `r` moves.
const SHARED_REGION_RAISES_TO_ITS_SLOT: &str = r#"
skip(#n: 1, array::map([1, 2, 3], |x| {
  let r = 0;
  catch(e) r <- e ~ 1;
  let rec lp = |n: i64, a: i64| -> i64 select n { 0 => a, _ => lp(n - 1, a + n) };
  let v = #[native] (lp(200, x) +? (9223372036854775807 - 20100 - 2))?;
  r
}))
"#;

run!(shared_region_raises_to_its_slot, SHARED_REGION_RAISES_TO_ITS_SLOT, |v: Result<&Value>| match v {
    Ok(Value::Array(m)) => matches!(&m[..], [Value::I64(0), Value::I64(0), Value::I64(1)]),
    _ => false,
}; FuseExpect::Jit);

// A scalar binding read where its declared type is wider emits that
// type's two-word value: the float's bits, not the float register.
const SCALAR_READ_AT_A_NULLABLE: &str = r#"
{
  let a: [f64, null] = 1.5;
  let b: [i64, null] = 2;
  let c: [bool, null] = true;
  (a, b, c)
}
"#;

run!(scalar_read_at_a_nullable, SCALAR_READ_AT_A_NULLABLE, |v: Result<&Value>| match v {
    Ok(Value::Array(a)) => matches!(
        &a[..],
        [Value::F64(x), Value::I64(2), Value::Bool(true)] if *x == 1.5
    ),
    _ => false,
}; FuseExpect::Jit);

// A capture of that binding passes its declared type's value word to the
// callee kernel, not the scalar register.
const SCALAR_LET_CAPTURED_AT_A_NULLABLE: &str = r#"
{
  let v0: [bool, null] = !false;
  let f = |x: i64| -> bool select v0 { null as _ => false, bool as n => n && (x > 0) };
  #[native] f(3)
}
"#;

run!(scalar_let_captured_at_a_nullable, SCALAR_LET_CAPTURED_AT_A_NULLABLE, is(Value::Bool(true)); FuseExpect::Jit);

// A tail call passing a scalar to a value-shaped formal widens it to the
// formal's Value encoding.
const TAIL_SCALAR_TO_NULLABLE: &str = r#"
{
  let rec last = |best: [f64, null], xs: Array<f64>| -> [f64, null] select xs {
    [] => best,
    [h, t..] => last(h, t)
  };
  #[native] last(null, [1.0, 2.0, 3.0])
}
"#;

run!(tail_scalar_to_nullable, TAIL_SCALAR_TO_NULLABLE, is(Value::F64(3.0)); FuseExpect::Jit);

// A `?` that always raises stands in its consumer's shape: here an f64
// operand, which the fused add reads as one.
async fn always_raising_operand(mode: graphix_package_core::testing::Mode) -> Result<()> {
    let (values, _) = super::dense_deltas::run_delta_fused(
        r#"{
            let got = 0;
            let f = |v: f64| v * 2.0 + error(`Boom)?;
            let r = { catch(e) got <- e ~ 1; f(1.5) };
            got
        }"#,
        mode,
        graphix_package_core::testing::FuseExpect::Jit,
    )
    .await?;
    assert_eq!(graphix_package_core::testing::as_i64s(&values), vec![0, 1]);
    Ok(())
}

modes!(always_raising_operand);

// A callee body cached for one instance and emitted from another binds
// its own formals: both arms' `#[native]` fuse, `g -> h` reached directly
// and through `k`.
const CALLEE_BODY_OTHER_INSTANCE: &str = r#"
{
  let h = |a: i64| a * 3 + 1;
  let g = |a: i64| h(a) + 1;
  let k = |c: i64| g(c) * 3;
  let x = array::iter([3, 4]);
  let r = select count(x) { 1 => #[native] (g(x) + 1), _ => #[native] (k(x) + 2) };
  array::group(r, |n, _| n == 2)
}
"#;

run!(callee_body_other_instance, CALLEE_BODY_OTHER_INSTANCE, prints("[i64:12, i64:44]"); FuseExpect::Jit);

// A tail-recursive body holding a collection loop recurses natively:
// each depth's loop keeps its own length, as each activation's does.
async fn tail_body_with_collection(
    mode: graphix_package_core::testing::Mode,
) -> Result<()> {
    let (values, _) = super::dense_deltas::run_delta_fused(
        r#"{
            let z = 0;
            z <- 1;
            let rec f = |a: Array<i64>, acc: i64, z: i64| -> i64 select a {
                [] => acc,
                [x, rest..] => f(rest, acc + array::len(array::map(a, |v| v)), z)
            };
            f([1, 2, 3], 0, z)
        }"#,
        mode,
        graphix_package_core::testing::FuseExpect::Jit,
    )
    .await?;
    assert_eq!(graphix_package_core::testing::as_i64s(&values), vec![6]);
    Ok(())
}

modes!(tail_body_with_collection);

// A recursion depth first reached after init is a fresh activation
// entered, not born, in the JIT as in the node-walk: its constants do not
// fire, so its constant-derived error raises in the three depths born
// with the root and in neither of the two reached later.
async fn fresh_depth_is_entered_not_born(
    mode: graphix_package_core::testing::Mode,
) -> Result<()> {
    let (values, _) = super::dense_deltas::run_delta_fused(
        r#"{
            let errors = 0;
            let depth = 2;
            depth <- 4;
            let rec f = |n: i64| -> i64 {
                cast<i64>("x")?;
                select n { 0 => 0, n => f(n - 1) + 1 }
            };
            let r = { catch(e) errors <- e ~ errors + 1; f(depth) };
            errors
        }"#,
        mode,
        graphix_package_core::testing::FuseExpect::Jit,
    )
    .await?;
    assert_eq!(graphix_package_core::testing::as_i64s(&values), [0, 1, 2, 3]);
    Ok(())
}

modes!(fresh_depth_is_entered_not_born);

// The same in a tail recursion: the three depths born with the root raise,
// the two reached later do not.
async fn fresh_tail_depth_is_entered_not_born(
    mode: graphix_package_core::testing::Mode,
) -> Result<()> {
    let (values, _) = super::dense_deltas::run_delta_fused(
        r#"{
            let errors = 0;
            let depth = 2;
            depth <- 4;
            let rec f = |n: i64, acc: i64| -> i64 {
                let bad = cast<i64>("x")?;
                select n { 0 => acc + bad, n => f(n - 1, acc + 1) }
            };
            let r = { catch(e) errors <- e ~ errors + 1; f(depth, 0) };
            errors
        }"#,
        mode,
        graphix_package_core::testing::FuseExpect::Jit,
    )
    .await?;
    assert_eq!(graphix_package_core::testing::as_i64s(&values), [0, 1, 2, 3]);
    Ok(())
}

modes!(fresh_tail_depth_is_entered_not_born);

// A kernel-built abstract value carries its type's params resolved, as a
// node-walked one does: one instantiation, so the user's Eq applies.
const KERNEL_BUILT_ABSTRACT_EQ: &str = r#"
{
  type Box<'a> = Abstract<('a, i64)>;
  impl<'a> Eq for Box<'a> { let eq = |a, b| a.0.1 == b.0.1 };
  #[native] array::map([1, 2, 3], |i| Box(("x", i)) == Box(("y", 2)))
}
"#;

run!(kernel_built_abstract_eq, KERNEL_BUILT_ABSTRACT_EQ, |v: Result<&Value>| {
    matches!(v, Ok(v) if v.to_string() == "[false, true, false]")
});

// A payload or field read emits the form its type freezes to, the form
// its readers take it in. The select's patterns bind the open cell to a
// union of two arrays that resolve alike, which freezes to the array: a
// bottom source's placeholder is an empty array, never a null.
run!(abstract_payload_select_over_bottom, r#"{
  type B<'p> = Abstract<'p>;
  let x: i64 = never();
  let b = B([x]);
  let v = select b.0 { [1, ..] => 0, [h, ..] => 1, _ => 2 };
  x <- 1;
  v
}"#, is(Value::I64(0)); FuseExpect::Jit);

run!(abstract_payload_rest_over_bottom, r#"{
  type B<'p> = Abstract<'p>;
  let x: i64 = never();
  let b = B([x, 5]);
  let v = select b.0 { [1, rest..] => array::len(rest) + 10, [h, rest..] => h, _ => 2 };
  x <- 1;
  v
}"#, is(Value::I64(11)); FuseExpect::Jit);

run!(abstract_payload_decided_before_select, r#"{
  type B<'p> = Abstract<'p>;
  let x = never();
  x <- 1;
  let b = B([x]);
  select b.0 { [1, ..] => 0, [h, ..] => 1, _ => 2 }
}"#, is(Value::I64(0)); FuseExpect::Jit);

run!(abstract_payload_select_in_a_loop, r#"{
  type B<'p> = Abstract<'p>;
  let x: i64 = never();
  let f = |i: i64| { let b = B([x, i]); select b.0 { [1, ..] => i, [h, ..] => h, _ => 2 } };
  let v = array::map([1, 2, 3], |i| f(i));
  x <- 1;
  v
}"#, prints("[i64:1, i64:2, i64:3]"); FuseExpect::Jit);

run!(tuple_field_select_over_bottom, r#"{
  let y = never();
  let p = (y, 2);
  let v = select p.0 { [1, ..] => 0, [h, ..] => h + 10, _ => 2 };
  y <- [3];
  v
}"#, is(Value::I64(13)); FuseExpect::Jit);

run!(struct_field_select_over_bottom, r#"{
  let y = never();
  let s = {a: y, b: 2};
  let v = select s.a { [1, ..] => 0, [h, ..] => h + 10, _ => 2 };
  y <- [4];
  v
}"#, is(Value::I64(14)); FuseExpect::Jit);

// A type test over an option tests the value's own type: "is a string"
// over `[Array<i64>, null]` is never "is not null".
const OPTION_TYPE_TEST_TESTS_THE_TYPE: &str = r#"
{
  let f = |x: ['a, null]| -> i64 select x {
    string as s => str::len(s) + 100,
    null as _ => 0,
    _ => 7
  };
  let a: [Array<i64>, null] = [1];
  let d: [datetime, null] = datetime:"2020-01-01T00:00:00Z";
  let c: [string, null] = "ab";
  #[native] (f(a), f(d), f(c))
}
"#;

run!(option_type_test_tests_the_type, OPTION_TYPE_TEST_TESTS_THE_TYPE, |v: Result<
    &Value,
>| {
    matches!(v, Ok(v) if v.to_string() == "[i64:7, i64:7, i64:102]")
});

// Two instantiations of one typedef with bodies of one size expand each
// to its own type: `p` is `[i64, f64]`, never `[i64, i64]`.
const TYPEDEF_INSTANCES_EXPAND_APART: &str = r#"
{
  type Inner = i64;
  type W<'a> = ['a, Inner];
  let p: [W<i64>, W<f64>] = once(f64:1.5);
  let g = |q: [W<i64>, W<f64>], k: i64| -> i64 k + 1;
  g(p, 1)
}
"#;

run!(typedef_instances_expand_apart, TYPEDEF_INSTANCES_EXPAND_APART, |v: Result<
    &Value,
>| {
    matches!(v, Ok(Value::I64(2)))
});

// A select over a DAG of named unions fuses as the primitives the names
// reach, each application of a name read as its own: `L2<i64>` holds
// `i64` and `M2<bool>` holds `bool`.
run!(native_select_over_a_dag_of_named_unions, r#"{
  type L0<'a> = ['a, string];
  type M0<'a> = [string, 'a];
  type L1<'a> = [L0<'a>, M0<'a>];
  type M1<'a> = [M0<'a>, L0<'a>];
  type L2<'a> = [L1<'a>, M1<'a>];
  type M2<'a> = [M1<'a>, L1<'a>];
  let f = |x: [L2<i64>, M2<bool>]| -> i64 #[native] select x {
    i64 as i => i,
    bool as b => select b { true => 10, false => 20 },
    string as s => str::len(s)
  };
  [f(3), f(true), f("quux")]
}"#, |v: Result<&Value>| {
    matches!(v, Ok(v) if v.to_string() == "[i64:3, i64:10, i64:4]")
}; FuseExpect::Jit);

// A labeled formal is passed by its name: a self-recursive lambda with
// one and a lambda with a labeled callback both fuse.
const LABELED_FORMALS_FUSE: &str = r#"
{
  let rec f = |#k: i64, n: i64| -> i64 select n { 0 => k, m => f(#k: k + 1, m - 1) + 1 };
  let g = |#cb: fn(v: i64) -> i64, x: i64| -> i64 cb(x) + 1;
  #[native] (f(#k: 0, 5), g(#cb: |v| v * 2, 3))
}
"#;

run!(labeled_formals_fuse, LABELED_FORMALS_FUSE, |v: Result<&Value>| {
    matches!(v, Ok(v) if v.to_string() == "[i64:10, i64:7]")
});

// A callback formal typed by a typedef naming a function type is a
// callback formal like its written spelling: its call has a static
// callee and fuses.
const TYPEDEF_CALLBACK_FORMAL: &str = r#"
{
  type K = fn(x: i64) -> i64;
  let outer = |#k: K, z: i64| (k(z), z);
  #[native] outer(#k: |x| x + 1, 1)
}
"#;

run!(typedef_callback_formal_fuses, TYPEDEF_CALLBACK_FORMAL, |v: Result<&Value>| {
    matches!(v, Ok(v) if v.to_string() == "[i64:2, i64:1]")
});

// A result union's error test is the value's own tag, whatever the
// success type: the split fuses over `[i64, Error<E>]`.
const RESULT_SPLIT_OVER_A_SCALAR: &str = r#"
{
  let o: [Error<`E>, i64] = 4;
  let e: [Error<`E>, i64] = error(`E);
  let a = #[native] select o { error as _ => 0, x => x + 1 };
  let b = #[native] select e { error as _ => 10, x => x + 1 };
  (a, b)
}
"#;

run!(result_split_over_a_scalar, RESULT_SPLIT_OVER_A_SCALAR, |v: Result<&Value>| match v {
    Ok(Value::Array(t)) => matches!(&t[..], [Value::I64(5), Value::I64(10)]),
    _ => false,
}; FuseExpect::Jit);

// A map literal whose keys or values are variants or structs is a
// constant: it fuses.
const CONSTANT_MAP_OF_VARIANTS_FUSES: &str = r#"
{
  let f = |k: i64| #[native] (k, {`A => 1, `B => 2}, {"a" => {x: 1}}, {"t" => `C(3)});
  let (k, m, n, o) = f(4);
  (k, m{`B}$, (n{"a"}$).x, o{"t"}$)
}
"#;

run!(constant_map_of_variants_fuses, CONSTANT_MAP_OF_VARIANTS_FUSES, |v: Result<&Value>| {
    matches!(v, Ok(v) if v.to_string() == r#"[i64:4, i64:2, i64:1, ["C", i64:3]]"#)
}; FuseExpect::Jit);

// A `T | null` union whose `T` has no register form is a plain Value:
// a record carrying one fuses, and a select over one tests it.
const NULLABLE_DURATION_IS_A_VALUE: &str = r#"
{
  let rows: Array<{n: i64, t: [duration, null]}> = [{n: 1, t: duration:1.s}, {n: 2, t: null}];
  let a = #[native] array::map(rows, |r| r.n * 2);
  let b = #[native] array::map(rows, |r| select r.t { null as _ => 0, _ => r.n });
  (a, b)
}
"#;

run!(nullable_duration_is_a_value, NULLABLE_DURATION_IS_A_VALUE, |v: Result<&Value>| {
    matches!(v, Ok(v) if v.to_string() == "[[i64:2, i64:4], [i64:1, i64:0]]")
}; FuseExpect::Jit);

// A union-typed call result is one kernel shape for every consumer: a
// struct field, an equality and an index all fuse over it.
const UNION_RESULT_CONSUMERS_AGREE: &str = r#"
{
  let b = true;
  let pick = |b, x, y| select b { true => x, false => y };
  #[native] ({a: pick(b, 1, 2) + 1, c: 0}, pick(b, "a", "b") == "a", pick(b, [1, 2], [3])[0])
}
"#;

run!(union_result_consumers_agree, UNION_RESULT_CONSUMERS_AGREE, |v: Result<&Value>| {
    matches!(v, Ok(v) if v.to_string() == r#"[[["a", i64:2], ["c", i64:0]], true, i64:1]"#)
}; FuseExpect::Jit);

// Ordering over operands with no register form, and arithmetic on a
// decimal or a varint, fuse through the Value helpers.
const VALUE_ORDERING_AND_ARITH_FUSE: &str = r#"
{
  let names = ["apple", "melon", "kiwi", "zebra", "m"];
  let small = #[native] array::filter(names, |n| n < "m");
  let o: [i64, null] = null;
  let p: [i64, null] = 3;
  let ords = #[native] (o < p, p <= p, "b" >= "a", "a" > "b");
  let d = decimal:1.5;
  let ar = #[native] (d * decimal:2.0, z64:7 - z64:10, v32:3 + v32:4, d / decimal:0.5);
  (small, ords, ar)
}
"#;

run!(value_ordering_and_arith_fuse, VALUE_ORDERING_AND_ARITH_FUSE, |v: Result<&Value>| {
    matches!(v, Ok(v) if v.to_string()
        == r#"[["apple", "kiwi"], [false, true, true, false], [decimal:3.00, z64:-3, v32:7, decimal:3.]]"#)
}; FuseExpect::Jit);

// Whole-value binds, `@` captures of every shape and string literal
// patterns lower: these selects fuse.
const WHOLE_BINDS_AND_STRING_LITERALS: &str = r#"
{
  let g = |v: [`A, `B(i64)]| select v { `A => 0, other => select other { `B(n) => n } };
  let h = |a: Array<i64>| select a { [] => 0, all => array::len(all) };
  let t = |p: (i64, i64)| select p { all@ (x, y) => x + y + all.0 };
  let s = |p: {x: i64, y: i64}| select p { all@ {x, y} => x + y + all.x };
  let w = |v: [`Some(i64), `None]| select v { all@ `Some(n) => select all { `Some(m) => m + n }, `None => 0 };
  let l = |xs: List<i64>| select xs { all@ [<h, ..>] => h + list::len(all), [<>] => 0 };
  let k = |s: string| select s { "a" => 1, "bc" => 2, other => str::len(other) };
  let c = |e: [`Char(string), `Key(i64)]| select e { `Char("q") => 1, `Char(_) => 2, `Key(n) => n };
  #[native] (g(`B(3)), h([1, 2]), t((1, 2)), s({x: 1, y: 2}), w(`Some(2)), l([<4, 5>]),
    k("a"), k("bc"), k("xyz"), c(`Char("q")), c(`Char("r")), c(`Key(7)))
}
"#;

run!(whole_binds_and_string_literals, WHOLE_BINDS_AND_STRING_LITERALS, |v: Result<&Value>| {
    matches!(v, Ok(v) if v.to_string()
        == "[i64:3, i64:2, i64:4, i64:4, i64:4, i64:6, i64:1, i64:2, i64:3, i64:1, i64:2, i64:7]")
}; FuseExpect::Jit);

// A region past the backtracking allocator's budget compiles with the
// single-pass one: still one native kernel, its answer the node-walk's.
run!(large_region_fuses_whole, {
    let n = 800;
    let mut src = String::from("{\n  let f = |a: i64| -> i64 {\n    let x0 = 1;\n");
    for i in 1..n {
        src.push_str(&format!("    let x{i} = x{} * 3 + {i};\n", i - 1));
    }
    src.push_str(&format!("    x{} + a\n  }};\n  #[native] f(2)\n}}", n - 1));
    src
}, |v: Result<&Value>| {
    let mut x: i64 = 1;
    for i in 1..800 {
        x = x.wrapping_mul(3).wrapping_add(i);
    }
    matches!(v, Ok(Value::I64(r)) if *r == x.wrapping_add(2))
}; FuseExpect::Jit);

// A `#[native]` refusal names the blocker that stopped the region, a
// stateful builtin, though the call's argument fused beneath it.
run!(native_names_the_blocker_over_a_fused_argument, r#"{
    let g = |x: f64| x + 1.0;
    let f = |p: {a: f64, b: f64}| uniq(p.a) + p.b;
    let x = 1.0;
    #[native] f({a: g(x), b: g(x)})
}"#, refused("builtin `uniq` has no fast-call entry"); FuseExpect::None; jit_only);

// A call whose function is a run-time value is refused as one, printed
// without its attributes.
run!(native_names_a_call_with_no_static_callee, r#"{
    let f: fn(x: i64) -> i64 = |x| x + 1;
    f <- |x| x * 2;
    #[native] f(2)
}"#, refused("call `f(2)` has no static callee"); FuseExpect::None; jit_only);

// `#[native]` on a `<-` right side makes it a region of its own, as on a
// let initializer, whatever it calls.
run!(native_on_a_connect_right_side, r#"{
    let t = array::iter([1, 2, 3]);
    let x = 0;
    x <- #[native] (t * 2);
    let y = 0;
    y <- #[native] array::len([x, t]);
    array::group((x, y), |n, _| n == 3)
}"#, prints("[[i64:0, i64:0], [i64:2, i64:2], [i64:4, i64:2]]"); FuseExpect::Jit);

// An error's payload `.0` fuses as an abstract's payload does.
run!(native_error_payload_read, r#"{
    let f = |x: i64| -> i64 #[native] {
        let e = error(`E(x));
        select e.0 { `E(n) => n + 1 }
    };
    f(3)
}"#, is(Value::I64(4)); FuseExpect::Jit);

// A region of type null fuses: an effect-only body, a select whose arms
// are all null.
run!(native_null_regions, r#"{
    let f = |x: i64| #[native] println(x + 1);
    let g = |x: i64| #[native] select x { 0 => null, _ => null };
    (f(3), g(4))
}"#, prints("[null, null]"); FuseExpect::Jit);

// A map literal with entries computed from arguments fuses, built in
// written order with a later key replacing an earlier one.
run!(native_dynamic_map_literal, r#"{
    let f = |x: i64| #[native] {"a" => x, "b" => x + 1, "a" => x * 10};
    let g = |k: string, x: i64| #[native] {k => x, "z" => 0};
    (f(3), g("q", 7), g("z", 1))
}"#, prints(r#"[{"a" => i64:30, "b" => i64:4}, {"q" => i64:7, "z" => i64:0}, {"z" => i64:0}]"#);
    FuseExpect::Jit);

// A loop whose callback returns null fuses, run for its effects, its
// result an array of nulls.
run!(native_null_element_loops, r#"{
    let f = |xs: Array<i64>| #[native] array::map(xs, |x| println(x));
    let g = |n: i64| #[native] array::init(n, |i| println(i));
    (f([1, 2]), g(2))
}"#, prints("[[null, null], [null, null]]");
    FuseExpect::Jit);

// A variant pattern tests a nullable variant, null failing the tag test.
run!(native_variant_pattern_over_a_nullable, r#"{
    let f = |v: [`Found(i64), null]| select v {
        `Found(x) => x,
        null as _ => 0
    };
    (#[native] f(`Found(7)), #[native] f(null))
}"#, prints("[i64:7, i64:0]");
    FuseExpect::Jit);

// A variant pattern at a tuple element, a struct field or a payload whose
// type is variants beside null tests the tag, null failing it.
run!(native_variant_pattern_at_a_nullable_element, r#"{
    let f = |o: [`A(i64), `B(i64), null], n: [`C(string), null], w: `W([`A(i64), null])| #[native] {
        let t = select (o, 1) { (`A(z), _) => z, (`B(z), _) => z * 10, _ => -1 };
        let s = select {n, k: 2} { {n: `C(s), k} => str::len(s) * k, _ => -2 };
        let p = select w { `W(`A(z)) => z + 100, _ => -3 };
        (t, s, p)
    };
    (f(`A(1), `C("abc"), `W(`A(5))), f(`B(2), null, `W(null)), f(null, `C(""), `W(`A(0))))
}"#, prints("[[i64:1, i64:6, i64:105], [i64:20, i64:-2, i64:-3], [i64:-1, i64:0, i64:100]]");
    FuseExpect::Jit);

// A bind the guard and the body both read is installed once, for the
// guard, and the body reads it; every exit drops it, the arms not taken,
// a false guard and the fallback included.
run!(native_guard_and_body_share_a_bind, r#"{
    let f = |v: [`A(Array<i64>), `B(string)], lim: i64| select v {
        `A(xs) if array::len(xs) > lim => array::len(xs) + xs[0]$,
        `B(s) if str::len(s) > lim => str::len(s),
        _ => 0
    };
    (#[native] f(`A([5, 6, 7]), 2), #[native] f(`A([5]), 2), #[native] f(`B("abcd"), 2), #[native] f(`B("a"), 2))
}"#, prints("[i64:8, i64:0, i64:4, i64:0]");
    FuseExpect::Jit);

// A union of composites rides a kernel as the Value it is: an arm that
// tests a member's type reads the value as that member, its guard
// included, and a function taking such a union has a kernel.
run!(native_union_of_composites_select, r#"{
    let g = |p: [(i64, string), (string, i64)]| select p {
        (i64, string) as (a, _) => a,
        (string, i64) as (_, b) => b * 10
    };
    let h = |s: [{x: i64, y: i64}, {name: string}]| select s {
        {x: i64, y: i64} as {x, y} if x > 0 => x + y,
        {x: i64, y: i64} as {x, ..} => x,
        {name: string} as {name} => str::len(name)
    };
    (#[native] g((1, "s")), #[native] g(("t", 4)), #[native] h({x: 2, y: 3}), #[native] h({x: -2, y: 3}), #[native] h({name: "abcd"}))
}"#, prints("[i64:1, i64:40, i64:5, i64:-2, i64:4]");
    FuseExpect::Jit);

// A fold whose acc is a tuple of scalars, built by a tuple literal and
// read field by field, carries each field in a register: the same values
// as the node-walk, an empty source included.
run!(native_tuple_acc_folds, r#"{
    let xs = array::init(1000, |i| i);
    let e: Array<i64> = [];
    let init = (3, 4);
    (
        #[native] array::fold(xs, (0, 1.0), |p, x| (p.0 + x, p.1 * 1.0001)),
        #[native] array::fold(e, (7, 8), |p, x| (p.1 + x, p.0)),
        #[native] array::fold(xs, init, |p, x| (p.1, p.0 + x)),
        #[native] array::map([[1, 2], [3, 4, 5]], |row| array::fold(row, (0, 0), |p, x| (p.0 + x, p.1 + 1)))
    )
}"#, prints("[[i64:499500, f64:1.1051653926032188], [i64:7, i64:8], [i64:249503, i64:250004], [[i64:3, i64:2], [i64:12, i64:3]]]");
    FuseExpect::Jit);

// A tuple acc read whole only inside a nested collection's callback is
// carried whole, and one read field by field there is carried by field.
run!(native_tuple_acc_read_in_a_nested_callback, r#"{
    let ys = [10, 3, 1];
    (
        #[native] array::fold([1, 2, 3], (0, 0), |p, x| (p.0 + x, p.1 + array::len(array::filter(ys, |y| { let (u, v) = p; y > u + v })))),
        #[native] array::fold([1, 2, 3], (0, 0), |p, x| (p.0 + x, p.1 + array::len(array::filter(ys, |y| y > p.0 + p.1))))
    )
}"#, prints("[[i64:6, i64:5], [i64:6, i64:5]]");
    FuseExpect::Jit);

// A tuple acc destructured into names carries each field in a register,
// a name left out (`_`) included.
run!(native_destructured_tuple_acc_folds, r#"{
    let xs = array::init(1000, |i| i);
    let e: Array<i64> = [];
    (
        #[native] array::fold(xs, (0, 0), |(s, n), x| (s + x, n + 1)),
        #[native] array::fold(e, (7, 8), |(a, b), x| (b + x, a)),
        #[native] array::fold(xs, (1, 2.0), |(_, f), x| (x, f * 1.0001))
    )
}"#, prints("[[i64:499500, i64:1000], [i64:7, i64:8], [i64:999, f64:2.2103307852064376]]");
    FuseExpect::Jit);

// A destructuring let's `_` decides nothing of the value it matches: a
// fold whose accumulator a `(_, found)` takes apart keeps its own
// accumulator type, so the loop fuses.
run!(native_let_wildcard_keeps_the_value_type, r#"{
    let myfind = |c: Array<'a>, f: fn(x: 'a) -> bool| -> Option<'a> {
        let init: Option<'a> = null;
        let (_, found) = array::fold(c, (false, init), |(done, acc), x| select done {
            true => (true, acc),
            false => select f(x) { true => (true, x), false => (false, acc) }
        });
        found
    };
    #[native] myfind([10, 20, 30, 40], |x| x > 35)
}"#, is(Value::I64(40)); FuseExpect::Jit);

// An interpolated part of any kind fuses, rendered as the node-walk
// renders it at its type, a core Display impl included.
run!(native_interpolates_every_part_kind, r#"{
    type Money = Abstract<i64>;
    impl Display for Money { let fmt = |m| "$[m.0]" };
    let f = |x: [i64, null], v: [`A, `B(string)], s: {a: i64, b: string}, xs: Array<f64>, m: Money, d: decimal| -> string
        #[native] "x=[x] v=[v] s=[s] xs=[xs] m=[m] d=[d]";
    (f(null, `B("q"), {a: 1, b: "z"}, [1.5, 2.0], Money(7), decimal:1.25), f(4, `A, {a: 2, b: "y"}, [], Money(-1), decimal:0.5))
}"#, prints(r#"["x=null v=`B(\"q\") s={a: 1, b: \"z\"} xs=[1.5, 2.0] m=$7 d=1.25", "x=4 v=`A s={a: 2, b: \"y\"} xs=[] m=$-1 d=0.5"]"#);
    FuseExpect::Jit);

// A literal is no fusion region, its value held by its node, and
// #[native] on one passes: nothing node-walks.
run!(native_on_a_literal, r#"{
    let x = #[native] (5);
    let y = #[native] "s";
    (x, y)
}"#, prints(r#"[i64:5, "s"]"#); FuseExpect::Jit);

// A let annotated through a typedef over a method's variable, in a trait
// default body, freezes and fuses (Option<'b> in find_map's default).
run!(native_trait_default_option_let, r#"{
    type Bag<'a> = Abstract<Array<'a>>;
    impl Collection for Bag<'_> {
        let fold = |b, init, f| array::fold(b.0, init, f);
        let filter_map = |b, f| Bag(array::filter_map(b.0, f));
        let flat_map = |b, f| Bag(array::flat_map(b.0, |x| f(x).0))
    };
    let b = Bag([1, 2, 3, 4]);
    #[native] Collection::find_map(b, |x| select x > 2 { true => x, false => null })
}"#, is(Value::I64(3)); FuseExpect::Jit);

// A destructuring let fuses: its leaves bind over the value, owned ones
// cloned out, inside a loop callback too.
run!(native_destructuring_let, r#"{
    let f = |x: i64| #[native] {
        let (a, b) = (x, x + 1);
        let {p, q: (s, n)} = {p: a * 2, q: ("s[b]", b)};
        let (_, t) = ("ignored", s);
        "[a] [b] [p] [t] [n]"
    };
    let g = |xs: Array<i64>| #[native] array::map(xs, |x| { let (u, v) = (x, "v[x]"); "[u][v]" });
    (f(3), g([1, 2]))
}"#, prints(r#"["3 4 6 s4 4", ["1v1", "2v2"]]"#);
    FuseExpect::Jit);

// A let typed as an array over a select whose arms are arrays of
// different element types: the select merges as a value, and its bottom
// (the failed cast) must bind as an empty array placeholder, not as the
// value's null payload.
run!(composite_let_over_value_select, r#"{
    let b = v64:1000000;
    b <- v64:3;
    {
        let x: Array<[i64, null]> = select (u8:255, cast<u8>(b)$) {
            (u8:0, v) => [null, i64:7, null],
            (v, w) => [null]
        };
        x
    }
}"#, prints("[null]"); FuseExpect::Jit);

// A struct pattern reads the fields of a tainted scrutinee's empty
// placeholder, which has no struct marker.
run!(struct_pattern_over_placeholder, r#"{
    let v6 = {
        let v1 = queuefn(#clock: cast<i64>(i8:127)$, |v2: i64| -> i64 v2);
        let v3 = (v1(i64:1 * i64:-9223372036854775808), v1(i64:100 - i64:-9223372036854775808), v1(3));
        let v4: {n: Map<string, f64>, y: [i64, null]} = select v3 {
            (v4, i64:7 | i64:-100, i64:7 | i64:100) => { n: {"k1" => f64:2.5}, y: i64:-100 },
            (v1, _, v4) => { n: {"k1" => f64:-1.0}, y: null }
        };
        let v5 = select v4 {
            {n: v5, y: _} if ({ let l: bytes = bytes:aGVsbG8=; l } <= { let r: bytes = bytes:/+8=; r }) => i64:100,
            {n: _, y: v1} if (true || false) => v3.1,
            {n: v3, y: v5} => 3
        };
        ({ y: v5 }, v5)
    };
    null
}"#, is(Value::Null); FuseExpect::Jit);

// Two instances of one generic callback in a region share their call
// sites' ids; each must call its own instance's kernel (u64::MAX < 0 is
// false, and an f64 instance never calls an i64 kernel).
// CR claude for claude: [test-gap/low] The comment says each instance calls its own
// kernel inside one region. But a region holding both maps is refused ("two instances
// in one region call this site's lambda apart", fusion::build_region), and this fixture
// and the next pass because each map fuses alone: `#[native]` on the tuple is refused,
// while `#[native]` on each map fuses. Say what happens. Put `#[native]` on each map,
// and pin the tuple's refusal by its reason in a jit_only fixture once the #[native]
// message names it. probe:
// design/review-2026-11-16/repro/tests-fusion-two-instances-region-refused.sh
// (tests-fusion-07)
run!(callback_instances_call_their_own_kernels, r#"{
  let h = |a, b| a < b;
  let g = |x| h(x, x - x);
  let n = 0;
  n <- select n { k if k < 2 => k + 1, _ => never() };
  let xs: Array<i64> = [0 - 1, n];
  let ys: Array<u64> = [u64:18446744073709551615, cast<u64>(n)$];
  (array::map(xs, g), array::map(ys, g))
}"#, |v: Result<&Value>| {
    matches!(v, Ok(v) if v.to_string() == "[[true, false], [false, false]]")
}; FuseExpect::Jit);

run!(callback_instances_at_float_and_int, r#"{
  let h = |x| x + x;
  let g = |x| h(x) * x;
  let n = 0;
  n <- select n { k if k < 2 => k + 1, _ => never() };
  let xs: Array<i64> = [1, 2, n];
  let ys: Array<f64> = [1.5, 2.5, cast<f64>(n)$];
  (array::map(xs, g), array::map(ys, g))
}"#, |v: Result<&Value>| {
    matches!(v, Ok(v) if v.to_string() == "[[i64:2, i64:8, i64:0], [f64:4.5, f64:12.5, f64:0.]]")
}; FuseExpect::Jit);

// A value whose type is bare null is a kernel value like any other: a
// formal, an argument a kernel passes, a let and a loop's element.
run!(null_formal_fuses, r#"
{
  let show = |p| -> string #[native] "<[p]>";
  (show(null), show(1))
}
"#, prints(r#"["<null>", "<1>"]"#); FuseExpect::Jit);
run!(null_argument_fuses_in_a_kernel_call, r#"
{
  let show = |p| "<[p]>";
  let f = |x: i64| -> string #[native] "[show(null)][x]";
  f(1)
}
"#, prints(r#""<null>1""#); FuseExpect::Jit);
run!(null_let_fuses, r#"
{
  let show = |p| -> string #[native] { let q = p; "<[q]>" };
  show(null)
}
"#, prints(r#""<null>""#); FuseExpect::Jit);
run!(null_elements_fuse_in_a_map, r#"
{
  let xs = [null, null];
  #[native] array::map(xs, |x| "<[x]>")
}
"#, prints(r#"["<null>", "<null>"]"#); FuseExpect::Jit);
run!(null_elements_destructure, r#"
{
  let p: null = null;
  let m = 3;
  #[native] { let (a, b) = (p, m); let {c, d} = {c: p, d: m}; "[a][b][c][d]" }
}
"#, prints(r#""null3null3""#); FuseExpect::Jit);
run!(null_slice_pattern_binds, r#"
{
  let xs: Array<null> = [null, null];
  #[native] select xs { [a, b] => "[a][b]", _ => "x" }
}
"#, prints(r#""nullnull""#); FuseExpect::Jit);
run!(null_scrutinee_selects, r#"
{
  let p: null = null;
  let m = 3;
  #[native] select p { null => m }
}
"#, is(Value::I64(3)); FuseExpect::Jit);
run!(null_operands_compare, r#"
{
  let p: null = null;
  let q: null = null;
  #[native] (p == q, p != q)
}
"#, prints("[true, false]"); FuseExpect::Jit);
run!(null_returning_callees_fuse, r#"
{
  let p: null = null;
  let id = |v| v;
  let rec f = |k: i64, acc: null| -> null select k { 0 => acc, _ => f(k - 1, acc) };
  let rec g = |k: i64| -> null select k { 0 => null, _ => g(k - 1) };
  #[native] "[id(p)][f(3, p)][g(3)]"
}
"#, prints(r#""nullnullnull""#); FuseExpect::Jit);
run!(null_accumulator_folds, r#"
{
  let p: null = null;
  #[native] array::fold([p, p], null, |acc, x| x)
}
"#, is(Value::Null); FuseExpect::Jit);
run!(null_success_unwraps, r#"
{
  let m = 3;
  let r: Result<null, `E> = select m > 2 { true => null, false => error(`E) };
  #[native] "[r?][r$]"
}
"#, prints(r#""nullnull""#); FuseExpect::Jit);
run!(nested_sample_argument_is_fed, r#"{
    let f = |x: i64, y: i64| x * y + 1;
    let a = 3;
    let t = 4;
    f(a, (t ~ a) + 1)
}"#, is(Value::I64(13)); FuseExpect::Jit; shape: graphix_compiler::node_shape::NodeShape::contains_fused(
    graphix_compiler::node_shape::KernelMatcher::new().params(&["a", "arg"])
));
// Each attempt names one blocker; the call is retried until no new one.
run!(two_nested_sample_arguments_are_fed, r#"{
    let f = |x: i64, y: i64, z: i64| x * y + z;
    let a = 3;
    let t = 4;
    f(a, (t ~ a) + 1, (a ~ t) + 2)
}"#, is(Value::I64(18)); FuseExpect::Jit; shape: graphix_compiler::node_shape::NodeShape::contains_fused(
    graphix_compiler::node_shape::KernelMatcher::new().params(&["a", "arg", "arg"])
));

pub(super) const NESTED_SAMPLE_ARGUMENT_IN_SLOTS: &str = r#"
array::map([1, 2, 3], |a| {
    let f = |x: i64, y: i64| y;
    f(a, (a ~ a) + 1)
})
"#;

run!(nested_sample_argument_in_slots, NESTED_SAMPLE_ARGUMENT_IN_SLOTS, |v: Result<&Value>| {
    matches!(v, Ok(Value::Array(a)) if a[..] == [Value::I64(2), Value::I64(3), Value::I64(4)])
}; FuseExpect::Jit);

#[cfg(debug_assertions)]
#[tokio::test(flavor = "current_thread")]
async fn nested_sample_argument_kernel_runs_in_each_slot() -> Result<()> {
    let (v, (fused, _)) = load_and_count(NESTED_SAMPLE_ARGUMENT_IN_SLOTS).await?;
    assert!(
        matches!(&v, Value::Array(a) if a[..] == [Value::I64(2), Value::I64(3), Value::I64(4)])
    );
    assert_eq!(fused, 3);
    Ok(())
}

/// Two 40-link chains of a constructor whose result is a union over its
/// argument: each link's type is a tree of 2^link nodes over shared
/// parts, and every region of one is refused, the refusal naming it.
fn shared_union_chains() -> String {
    let mut code = String::from(
        "{\n    let pair = |f| select 0 { 0 => (f, f), _ => null };\n    \
         let tags = |f| select 0 { 0 => `A(f, f), _ => `B(f) };\n    \
         let x0 = (|x| x, 1);\n    let y0 = x0;\n",
    );
    for i in 1..=40 {
        let j = i - 1;
        code.push_str(&format!(
            "    let x{i} = pair(x{j});\n    let y{i} = tags(y{j});\n"
        ));
    }
    code.push_str("    0\n}");
    code
}

run!(refused_regions_of_shared_unions, &shared_union_chains(), is(Value::I64(0)); FuseExpect::None);
