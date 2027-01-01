// Tests for lambdas, first-class functions, labeled arguments, recursive functions

use super::dense_deltas::{run_delta, run_delta_fused};
use anyhow::Result;
use graphix_package_core::{
    run,
    testing::{FuseExpect, Mode, as_i64s, eval, is, prints, refused},
};
use netidx::publisher::Value;

const LAMBDA: &str = r#"
{
  let y = 10;
  let f = |x| x + y;
  f(10)
}
"#;

run!(lambda, LAMBDA, is(Value::I64(20)); FuseExpect::Jit);

const FIRST_CLASS_LAMBDAS: &str = r#"
{
  let doit = |x: i64| x + 1;
  let g = |f: fn(x: i64) -> i64, y| f(y) + 1;
  g(doit, 1)
}
"#;

run!(first_class_lambdas, FIRST_CLASS_LAMBDAS, is(Value::I64(3)); FuseExpect::Jit);

const TWO_RIGID_VARS_INDEPENDENT: &str = r#"
{
  let pair = 'a: Number, 'b: Number |x: 'a, y: 'b| -> ('a, 'b) (x, y);
  let (a, _) = pair(1, 1.5);
  let (_, b) = pair(2, 2);
  a + b
}
"#;

// A body that keeps its two declared variables apart accepts equal and
// unequal instantiations alike.
run!(two_rigid_vars_independent, TWO_RIGID_VARS_INDEPENDENT, is(Value::I64(3)); FuseExpect::Jit);

const TWO_RIGID_VARS_UNIFIED: &str = r#"
{
  let add = 'a: Number, 'b: Number |x: 'a, y: 'b| -> 'a x + y;
  add(1, 2)
}
"#;

// `+` is ('a, 'a) -> 'a, so this body is well typed only where 'a = 'b:
// a promise the signature does not make. Refused at the definition.
run!(two_rigid_vars_unified, TWO_RIGID_VARS_UNIFIED, refused("both operands must be one numeric type"); FuseExpect::None);

const DEFAULT_ILL_TYPED_AT_DEFINITION: &str = r#"
{
  let h = |#bar: i64 = |i| i, baz| bar + baz;
  1
}
"#;

// A default is checked at the definition, called or not: a lambda is
// not an i64.
run!(default_ill_typed_at_definition, DEFAULT_ILL_TYPED_AT_DEFINITION, |v: Result<&Value>| matches!(v, Err(e) if format!("{e:#}").contains("i64 does not contain fn(i:")); FuseExpect::None);

const DEFAULT_IN_CONSTRAINT_SET: &str = r#"
{
  let f = 'a: [Int, Float] + Singleton |#start: 'a = 0.0, x: 'a| -> 'a start + x;
  select (f(1.5), f(#start: 1, 1)) {
    (f64:1.5, i64:2) => 1,
    _ => 0
  }
}
"#;

// Against a declared variable a default must fit the variable's
// constraints, not the variable: the site that omits the argument takes
// the default's type, a site that passes it takes its own.
run!(default_in_constraint_set, DEFAULT_IN_CONSTRAINT_SET, is(Value::I64(1)); FuseExpect::Jit);

const DEFAULT_OUTSIDE_CONSTRAINT_SET: &str = r#"
{
  let f = 'a: Int + Singleton |#start: 'a = 0.0, x: 'a| -> 'a start + x;
  f(1)
}
"#;

run!(default_outside_constraint_set, DEFAULT_OUTSIDE_CONSTRAINT_SET, refused("Int does not contain f64"); FuseExpect::None);

const LABELED_ARGS: &str = r#"
{
  let f = |#foo: i64, #bar: i64 = 42| foo + bar;
  f(#foo: 0)
}
"#;

run!(labeled_args, LABELED_ARGS, is(Value::I64(42)); FuseExpect::Jit);

const REQUIRED_ARGS: &str = r#"
{
  let f = |#foo: i64, #bar: i64 = 42| foo + bar;
  f(#bar: 0)
}
"#;

run!(required_args, REQUIRED_ARGS, refused("missing required argument foo"); FuseExpect::None);

const MIXED_ARGS: &str = r#"
{
  let f = |#foo: i64, #bar: i64 = 42, baz| foo + bar + baz;
  f(#foo: 0, 0)
}
"#;

run!(mixed_args, MIXED_ARGS, is(Value::I64(42)); FuseExpect::Jit);

const ARG_SUBTYPING: &str = r#"
{
  let f = |#foo: i64, #bar: i64 = 42| foo + bar;
  let g = |f: fn(#foo: i64) -> i64| f(#foo: 3);
  g(f)
}
"#;

run!(
    arg_subtyping,
    ARG_SUBTYPING,
    refused("defaults are only allowed on direct calls");
    FuseExpect::None
);

const ARG_SUBTYPING_REQUIRED_LABEL: &str = r#"
{
  let f = |#foo: i64, #bar: i64 = 42| foo + bar;
  let g = |f: fn(#foo: i64, #bar: i64) -> i64| f(#foo: 3, #bar: 10);
  g(f)
}
"#;

run!(arg_subtyping_required_label, ARG_SUBTYPING_REQUIRED_LABEL, is(Value::I64(13)); FuseExpect::Jit);

const ARG_NAME_SHORT: &str = r#"
{
  let f = |#foo: i64, #bar: i64 = 42| foo + bar;
  let foo = 3;
  f(#foo)
}
"#;

run!(arg_name_short, ARG_NAME_SHORT, is(Value::I64(45)); FuseExpect::Jit);

const LATE_BINDING0: &str = r#"
{
  type T = { foo: string, bar: i64, f: fn(#x: i64, #y: i64) -> i64 };
  let t: T = { foo: "hello world", bar: 3, f: |#x: i64, #y: i64| x - y };
  let u: T = { foo: "hello foo", bar: 42, f: |#y: i64, #x: i64| x - y + 1 };
  let f = t.f;
  f(#y: 3, #x: 4)
}
"#;

run!(late_binding0, LATE_BINDING0, is(Value::I64(1)); FuseExpect::None);

const LATE_BINDING1: &str = r#"
{
  type F = fn(#x: i64, #y: i64) -> i64;
  type T = { foo: string, bar: i64, f: F };
  let t: T = { foo: "hello world", bar: 3, f: |#x: i64, #y: i64| x - y };
  let u: T = { foo: "hello foo", bar: 42, f: |#y: i64, #x: i64| (x - y) + 1 };
  let f: F = select array::iter([0, 1]) {
    0 => t.f,
    1 => u.f,
    _ => never()
  };
  array::group(f(#y: 3, #x: 4), |n, _| n == 2)
}
"#;

run!(late_binding1, LATE_BINDING1, prints("[i64:1, i64:2]"); FuseExpect::None);

const LATE_BINDING2: &str = r#"
{
  type T = { foo: string, bar: i64, f: fn(#x: i64, #y: i64) -> i64 };
  let t: T = { foo: "hello world", bar: 3, f: |#x: i64, #y: i64| x - y };
  (t.f)(#y: 3, #x: 4)
}
"#;

run!(late_binding2, LATE_BINDING2, is(Value::I64(1)); FuseExpect::None);

const LATE_BINDING3: &str = r#"
{
    let mut f: fn(x: i64) -> i64 = never();
    let res = f(1);
    f <- |i: i64| i + 1;
    res
}
"#;

run!(late_binding3, LATE_BINDING3, is(Value::I64(2)); FuseExpect::None);

const LATE_BINDING4: &str = r#"
{
    let f = |#foo: i64 = 0, #bar: i64 = 1, baz| (foo - bar) + baz;
    let g = |#bar: i64 = 1, #foo: i64 = 0, baz| (foo - bar) + baz;
    let h = |#bar: i64 = 1, #zam: i64 = 55, #foo: i64 = 0, baz| (foo - bar) + baz + zam;
    let fs = [f, g, h];
    let mut f: fn(x: i64) -> i64 = never();
    f <- array::iter(fs);
    array::group(f(1), |n, _| n == 3)
}
"#;

run!(late_binding4, LATE_BINDING4, refused("defaults are only allowed on direct calls"); FuseExpect::None);

// Every depth of a recursion is its own activation, so each iteration
// owns its `count`.
const TAIL_STATEFUL_PER_ITERATION: &str = r#"
{
  let rec go = |a: Array<i64>, acc: i64| -> i64 select a {
    [] => acc,
    [x, rest..] => go(rest, acc + count(x))
  };
  go([i64:10, i64:20, i64:30], i64:0)
}
"#;

run!(tail_stateful_per_iteration, TAIL_STATEFUL_PER_ITERATION, is(Value::I64(3)); FuseExpect::None);

// A stateful builtin in a value-position select arm inside native
// recursion node-walks; each activation owns its `once`.
const TAIL_STATEFUL_SCALAR: &str = r#"
{
  let rec f = |n: i64, acc: i64| -> i64 select n {
    i64:0 => acc,
    _ => f(n - i64:1, acc + once(n))
  };
  f(i64:10, i64:0)
}
"#;

run!(tail_stateful_scalar, TAIL_STATEFUL_SCALAR, is(Value::I64(55)); FuseExpect::None);

const FOLD_STATEFUL_PER_SLOT: &str = r#"
array::fold([i64:10, i64:20, i64:30], i64:0, |acc, x| acc + count(x))
"#;

run!(fold_stateful_per_slot, FOLD_STATEFUL_PER_SLOT, is(Value::I64(3)); FuseExpect::None);

// The same loop over `+` alone: a stateless body.
const TAIL_STATELESS_COLLAPSES: &str = r#"
{
  let rec go = |a: Array<i64>, acc: i64| -> i64 select a {
    [] => acc,
    [x, rest..] => go(rest, acc + x)
  };
  go([i64:10, i64:20, i64:30], i64:0)
}
"#;

run!(tail_stateless_collapses, TAIL_STATELESS_COLLAPSES, is(Value::I64(60)); FuseExpect::Jit);

const RECURSIVE_LAMBDA0: &str = r#"
{
    let rec f = |x: i64| select x { x if x < 10 => f(x + 1), x => x };
    #[native] f(0)
}
"#;

// A `let rec` self-call knots to the def's own cells, so the loop fuses.
run!(recursive_lambda0, RECURSIVE_LAMBDA0, is(Value::I64(10)); FuseExpect::Jit);

// A fully annotated arithmetic lambda.
const FUSED_ARITH: &str = r#"
{
    let f = |a: i64, b: i64| -> i64 a * a + b * b;
    #[native] f(3, 4)
}
"#;

run!(fused_arith, FUSED_ARITH, is(Value::I64(25)); FuseExpect::Jit);

// A tail-recursive countdown: self-call in tail position loops.
const FUSED_TAIL_LOOP: &str = r#"
{
    let rec countdown = |n: i64, acc: i64| -> i64
        select n {
            0 => acc,
            _ => countdown(n - 1, acc + n)
        };
    #[native] countdown(100, 0)
}
"#;

run!(fused_tail_loop, FUSED_TAIL_LOOP, is(Value::I64(5050)); FuseExpect::Jit);

// Deep tail recursion runs in constant stack as a native loop. The
// node-walk recurses, an activation per level.
const TAIL_LOOP_DEEP: &str = r#"
{
    let rec count = |n: i64, acc: i64| -> i64
        select n {
            0 => acc,
            _ => count(n - 1, acc + 1)
        };
    #[native] count(500000, 0)
}
"#;

run!(tail_loop_deep, TAIL_LOOP_DEEP, is(Value::I64(500000)); FuseExpect::Jit; jit_only);

// An arm a tail depth moves to is entered into a world that stands: `y`
// fired while depth 1 took arm `0`, so at its move to arm `1` `y` stands
// and the arm writes nothing. `x` stays 0.
async fn tail_depth_arm_entered_later_writes_nothing(mode: Mode) -> Result<()> {
    let (values, _) = run_delta_fused(
        r#"{
            let t = array::iter([1, 2]);
            let y = uniq(select t { _ => 10 });
            let n = select t { 1 => 2, _ => 3 };
            let mut x = 0;
            let rec f = |n| select n { 0 => 0, 1 => { x <- y; 1 }, n => f(n - 2) };
            (f(n), x)
        }"#,
        mode,
        FuseExpect::Jit,
    )
    .await?;
    let shown: Vec<String> = values.iter().map(|v| v.to_string()).collect();
    assert_eq!(shown, ["[i64:0, i64:0]", "[i64:1, i64:0]"]);
    Ok(())
}

modes!(tail_depth_arm_entered_later_writes_nothing);

// A self-call in operand position (`n * fact(n - 1)`) is not a tail
// call and must not be looped.
const FACT_VALUE_POSITION: &str = r#"
{
    let rec fact = |n: i64| -> i64 select n {
        0 => 1,
        _ => n * fact(n - 1)
    };
    fact(5)
}
"#;

run!(fact_value_position, FACT_VALUE_POSITION, is(Value::I64(120)); FuseExpect::Jit);

// A mandelbrot-shape kernel.
const FUSED_MANDELBROT: &str = r#"
{
    let rec iterate = |zr: f64, zi: f64, cr: f64, ci: f64, i: i64| -> i64
        select i {
            0 => 0,
            _ if zr * zr + zi * zi > 4.0 => i,
            _ => iterate(zr * zr - zi * zi + cr, 2.0 * zr * zi + ci, cr, ci, i - 1)
        };
    #[native] iterate(0.0, 0.0, 1.0, 0.0, 10)
}
"#;

run!(fused_mandelbrot, FUSED_MANDELBROT, is(Value::I64(7)); FuseExpect::Jit);

// An unannotated callback passed to a HOF.
const FOLD_DEFERRED_CALLBACK: &str = r#"
{
    let xs = array::init(100, |idx: i64| idx);
    array::fold(xs, 0, |acc, x| acc + x * 2)
}
"#;

run!(fold_deferred_callback, FOLD_DEFERRED_CALLBACK, is(Value::I64(9900)));

// A recursive lambda with no annotations still computes correctly.
const UNANNOTATED_RECURSION: &str = r#"
{
    let rec sum_to = |n, acc|
        select n {
            0 => acc,
            _ => sum_to(n - 1, acc + n)
        };
    sum_to(100, 0)
}
"#;

run!(unannotated_recursion, UNANNOTATED_RECURSION, is(Value::I64(5050)); FuseExpect::Jit);

// A recursive definition's name is its own signature while it is checked,
// whatever its `let` writes; the written type takes one instance after,
// and is the name's type for every use outside.
run!(
    let_rec_annotated_on_the_let_and_on_its_lambda,
    r#"{
  let rec m: fn(s: i64, x: 'a) -> i64 = |s: i64, x: 'a| select s { 0 => 0, n => m(n - 1, x) };
  (m(1, 1), m(2, "s"))
}"#,
    prints("[i64:0, i64:0]")
);

run!(
    let_rec_annotated_on_the_let_and_on_its_lambda_under_other_names,
    r#"{
  let rec m: fn(s: i64, x: 'a) -> i64 = |s: i64, x: 'b| select s { 0 => 0, n => m(n - 1, x) };
  m(1, 1)
}"#,
    is(Value::I64(0))
);

run!(
    let_rec_annotation_narrower_than_its_lambda_holds_outside,
    r#"{
  let rec m: fn(s: i64, x: string) -> i64 = |s: i64, x: 'a| select s { 0 => 0, n => m(n - 1, x) };
  m(1, 1)
}"#,
    refused("type mismatch string does not contain i64");
    FuseExpect::None
);

// A call whose callee is written in place is one use of that
// definition, as a call by name is: what the definition left to its
// instances (a comparison over its parameter) is judged for the call.
run!(
    comparison_in_a_lambda_called_in_place_is_judged,
    r#"(|n| n == 3)((1, 2))"#,
    refused("cannot compare (i64, i64) with i64");
    FuseExpect::None
);

run!(
    comparison_in_a_lambda_called_in_place_inside_a_function_is_judged,
    r#"{ let g = |a: i64, b: i64, c| (|n, _| n == 3)((a, b), c); g(10, 20, 5) }"#,
    refused("cannot compare (i64, i64) with i64");
    FuseExpect::None
);

run!(
    lambda_called_in_place_compares_what_it_is_passed,
    r#"((|n| n == 3)(3), (|n| n == 3)(4))"#,
    prints("[true, false]")
);

/// A comparison, an ordering, a `?`, a `$` or the read of a chain's error
/// is judged once its operands are decided, with no expression at hand:
/// its refusal is placed at the expression, or at the use of the generic
/// definition that makes it.
#[tokio::test(flavor = "current_thread")]
async fn a_refusal_judged_once_its_types_are_decided_is_placed() -> Result<()> {
    use graphix_compiler::expr::ParserContext;
    for (src, site) in [
        (r#"{ let m = "tm"; m == 0 }"#, "m == 0"),
        (r#"{ let m = "tm"; m < 3 }"#, "m < 3"),
        (r#"{ let m = "tm"; select 0 { 0 if m == 0 => 9, _ => 2 } }"#, "m == 0"),
        (r#"{ let f = |x| x == 3; f("s") }"#, r#"f("s")"#),
        (r#"{ let v: string = (-1 /? 2)$; 0 }"#, "(-1 /? 2)$"),
        (
            r#"{ let mut r = never(); catch(e) r <- e.0.error; (1 +? 1)?; let t: null = r; t }"#,
            "(1 +? 1)?",
        ),
    ] {
        let e = match eval(src, crate::TEST_REGISTER).await {
            Err(e) => e,
            Ok((v, _)) => panic!("must be refused: {src} => {v:?}"),
        };
        let at = e.downcast_ref::<ParserContext>().and_then(|p| {
            let line = p.ori.text.lines().nth(p.pos.line as usize - 1)?;
            line.get(p.pos.column as usize - 1..)
        });
        assert!(at.is_some_and(|at| at.starts_with(site)), "{src}: {e:#}");
    }
    Ok(())
}

run!(
    let_rec_annotation_its_lambda_does_not_fit_refused,
    r#"{
  let rec m: fn(s: i64) -> string = |s: i64| -> i64 select s { 0 => 0, n => m(n - 1) };
  m(1)
}"#,
    refused("type mismatch fn(s: i64) -> string does not contain fn(s: i64) -> i64");
    FuseExpect::None
);

// A three-level call chain with no annotations. outer(5) = 20.
const UNANNOTATED_THREE_LEVEL: &str = r#"
{
    let inner = |x| x * x + 1;
    let middle = |x| inner(x) + inner(x + 1);
    let outer = |x| middle(x) - middle(x - 1);
    #[native] outer(5)
}
"#;

// The bare lambdas' operand cells settle to i64, so the chain fuses.
run!(unannotated_three_level, UNANNOTATED_THREE_LEVEL, is(Value::I64(20)); FuseExpect::Jit);

// A higher-order function with a function-typed argument: 5*5 + 1 = 26.
const FN_FORMAL_HOF: &str = r#"
{
    let square = |x: i64| -> i64 x * x;
    let combine = |f: fn(x: i64) -> i64, x: i64| -> i64 f(x) + 1;
    combine(square, 5)
}
"#;

run!(fn_formal_hof, FN_FORMAL_HOF, is(Value::I64(26)); FuseExpect::Jit);

// A let-bound helper whose body is `array::fold` over a literal, called
// transitively: helper(5) + 1 = 51.
const STATIC_FOLD_HELPER: &str = r#"
{
    let helper = |x: i64| -> i64 array::fold([x, x], 0, |a, b| a + b * b);
    let outer = |x: i64| -> i64 helper(x) + 1;
    outer(5)
}
"#;

run!(
    static_fold_helper_fuses,
    STATIC_FOLD_HELPER,
    is(Value::I64(51)); FuseExpect::Jit);

// A transitive chain g1 -> g2 -> g3 fuses whole: g1(10) = 21.
const TRANSITIVE_CHAIN: &str = r#"
{
    let g3 = |n: i64| -> i64 n + 1;
    let g2 = |n: i64| -> i64 g3(n) * 2;
    let g1 = |n: i64| -> i64 g2(n) - 1;
    #[native] g1(10)
}
"#;

run!(transitive_chain, TRANSITIVE_CHAIN, is(Value::I64(21)); FuseExpect::Jit);

// A transitively-called callee whose body contains a cast: g(true) = 1.
const CALL_THROUGH_CAST_CALLEE: &str = r#"
{
    let g = |b: bool| cast<i64>(b)$;
    g(true) + g(false)
}
"#;

run!(call_through_cast_callee, CALL_THROUGH_CAST_CALLEE, is(Value::I64(1)); FuseExpect::Jit);

// The cast two callee levels deep: g(b) = h(b) + 10 = 21.
const CAST_TWO_CALLEES_DEEP: &str = r#"
{
    let h = |b: bool| cast<i64>(b)$;
    let g = |b: bool| h(b) + 10;
    g(true) + g(false)
}
"#;

run!(cast_two_callees_deep, CAST_TWO_CALLEES_DEEP, is(Value::I64(21)); FuseExpect::Jit);

// A callee shared by two separate regions must compile per region.
// a = g(true) + cast(false) = 1; bb = g(false) = 0; a + bb = 1.
const CROSS_REGION_CALLEE_BASE: &str = r#"
{
    let g = |b: bool| cast<i64>(b)$;
    let a = g(true) + cast<i64>(false)$;
    let bb = g(false);
    a + bb
}
"#;

run!(cross_region_callee_base, CROSS_REGION_CALLEE_BASE, is(Value::I64(1)); FuseExpect::Jit);

// A recursive callee whose base case is a cast: g(3) = 1.
const RECURSIVE_CALLEE_CAST_BASE: &str = r#"
{
    let rec g = |n: i64| -> i64 select n { 0 => cast<i64>(true)$, _ => g(n - 1) };
    g(3)
}
"#;

run!(recursive_callee_cast_base, RECURSIVE_CALLEE_CAST_BASE, is(Value::I64(1)); FuseExpect::Jit);

const LAMBDAMATCH0: &str = r#"
{
  type T = { foo: Array<f64>, bar: i64, baz: f64 };
  let x = { foo: [ 1.0, 2.0, 4.3, 55.23 ], bar: 42, baz: 84.0 };
  let f = |{bar, ..}: T| bar + bar;
  f(x)
}
"#;

run!(lambdamatch0, LAMBDAMATCH0, is(Value::I64(84)); FuseExpect::Jit);

const LAMBDAMATCH1: &str = r#"
{
  type T = { foo: Array<f64>, bar: i64, baz: f64 };
  let x = { foo: [ 1.0, 2.0, 4.3, 55.23 ], bar: 42, baz: 84.0 };
  let f = |{bar, ..}| bar + bar;
  f(x)
}
"#;

run!(lambdamatch1, LAMBDAMATCH1, prints("i64:84"); FuseExpect::Jit);

const LAMBDAMATCH2: &str = r#"
{
  let x = { foo: [ 1.0, 2.0, 4.3, 55.23 ], bar: 42, baz: 84.0 };
  let f = |{foo: _, bar, baz: _}| bar + bar;
  f(x)
}
"#;

run!(lambdamatch2, LAMBDAMATCH2, is(Value::I64(84)); FuseExpect::Jit);

const LAMBDAMATCH3: &str = r#"
{
  let f = |{foo: _, bar, baz: _}| bar + bar;
  f({bar: 42, baz: 1})
}
"#;

run!(lambdamatch3, LAMBDAMATCH3, refused("missing match cases: nothing matches { bar: i64, baz: i64 } (3:12)"); FuseExpect::None);

const LAMBDAMATCH4: &str = r#"
{
  let f = |(i, _)| i * 2;
  f((42, "foo"))
}
"#;

run!(lambdamatch4, LAMBDAMATCH4, is(Value::I64(84)); FuseExpect::Jit);

const LAMBDAMATCH5: &str = r#"
{
  let f = |(i, _)| i * 2;
  f("foo")
}
"#;

run!(lambdamatch5, LAMBDAMATCH5, refused("missing match cases: nothing matches string (3:12)"); FuseExpect::None);

const NESTED_OPTIONAL0: &str = r#"
{
    type T = { foo: i64, bar: i64 };
    let f = |#foo: i64 = 42, #bar: i64 = 42| -> T { foo, bar };
    type U = { f: T, baz: i64 };
    let g = |#f: T = f(), baz: i64| -> U { f, baz };

    let r = g(42);
    r.baz
}
"#;

run!(nested_optional0, NESTED_OPTIONAL0, is(Value::I64(42)); FuseExpect::Jit);

// Callsite args are updated every cycle, not only when the function
// binds: the function sees the last arg value delivered before binding.
const ARG_UPDATE_BEFORE_BIND: &str = r#"
{
    let vals = array::iter([10, 20, 30]);
    let mut step = 0;
    step <- select step {
        n if n < 5 => step + 1,
        _ => never()
    };
    let mut f: fn(x: i64) -> i64 = never();
    f <- select step {
        5 => |i: i64| -> i64 i + 1,
        _ => never()
    };
    f(vals)
}
"#;

run!(arg_update_before_bind, ARG_UPDATE_BEFORE_BIND, is(Value::I64(31)); FuseExpect::Jit);

// Arg changes propagate after the function is already bound.
const ARG_UPDATE_AFTER_BIND: &str = r#"
{
    let mut x = 0;
    x <- select x {
        n if n < 3 => x + 1,
        _ => never()
    };
    let f = |i: i64| i * 10;
    array::group(f(x), |n, _| n == 4)
}
"#;

run!(arg_update_after_bind, ARG_UPDATE_AFTER_BIND, |v: Result<&Value>| match v {
    Ok(v) => match v.clone().cast_to::<[i64; 4]>() {
        Ok([0, 10, 20, 30]) => true,
        _ => false,
    },
    _ => false,
}; FuseExpect::Jit);

// Variadic args: extra positional args beyond the fixed signature.
const VARGS0: &str = r#"
array::push([1, 2], 3, 4, 5)
"#;

run!(vargs0, VARGS0, prints("[i64:1, i64:2, i64:3, i64:4, i64:5]"));

// Cross-kernel callee resolution keys on kernel identity, not source
// name: g's call to the outer f survives a later `let f` shadow.
const SHADOWED_NAME_CROSS_KERNEL: &str = r#"
{
  let f = |x: i64| -> i64 x + 1;
  let g = |y: i64| -> i64 f(y) * 2;
  let f = |x: i64| -> i64 x - 1;
  let q = 0;
  g(1) + f(2) + q
}
"#;

run!(shadowed_name_cross_kernel, SHADOWED_NAME_CROSS_KERNEL, is(Value::I64(5)); FuseExpect::Jit);

// One polymorphic lambda called at two monomorphizations in one region
// keys two kernels.
const TWO_MONOMORPHIZATIONS_ONE_REGION: &str = r#"
{
  let f = 'a: Number + Singleton |x: 'a| -> 'a x + x;
  {
    let a = f(3);
    let b = f(2.5);
    cast<f64>(a)$ + b
  }
}
"#;

run!(two_monomorphizations_one_region, TWO_MONOMORPHIZATIONS_ONE_REGION, is(Value::F64(11.0)); FuseExpect::Jit);

// A fold-callback local sharing a name with a nested callee's parameter
// resolves by BindId; the collection still fuses.
const FOLD_CALLBACK_NAME_COLLISION: &str = r#"
{
  let rec pair = |e: i64| -> i64 select e { 0 => 0, _ => e * 10 };
  let run_one = |s: i64| -> i64 {
    let e = s + 1;
    pair(e + 1) + e
  };
  #[native] array::fold(array::init(1, |i| i), 0, |acc, i| acc + run_one(i))
}
"#;

run!(fold_callback_name_collision, FOLD_CALLBACK_NAME_COLLISION, is(Value::I64(21)); FuseExpect::Jit);

// An abandoned kernel-closure build (the rec lambda de-fuses on the
// base case's type test, which has no tag form) must not break a later
// region's compile.
const ABANDONED_KERNEL_CLOSURE: &str = r#"
{
  let rec f = |n: i64| -> i64 select n {
    m if m <= i64:0 => {
      let d: [datetime, Error<`E>] = error(`E);
      select d { datetime as _ => i64:1, error as _ => i64:2 }
    },
    m => (m + f(m - i64:1))
  };
  let v = f(i64:8);
  (v, false)
}
"#;

run!(abandoned_kernel_closure, ABANDONED_KERNEL_CLOSURE, prints("[i64:38, false]"); FuseExpect::Jit);

// Taint escalation: a locally-unconsumed bottom bottoms only the
// consuming path, never the whole kernel.

// A fold whose init is bottom still dispatches a callback that never
// reads acc: the fold yields 7.
const FOLD_BOTTOM_INIT_UNREAD_ACC: &str = r#"
{
  let b = i64:1 / i64:0;
  any(array::fold([i64:5, i64:7], b, |acc, x| x), i64:-1)
}
"#;

run!(fold_bottom_init_unread_acc, FOLD_BOTTOM_INIT_UNREAD_ACC, |v: Result<&Value>| {
    matches!(v, Ok(Value::I64(7)))
}; FuseExpect::Jit);

// A bottom beside a collection operation in a composite bottoms the
// composite, not the block: the tail still fires.
const UNUSED_BOTTOM_COMPOSITE_WITH_HOF: &str = r#"
{
  let v = (array::map([i64:1], |i| i), (i64:1 / i64:0));
  false
}
"#;

run!(
    unused_bottom_composite_with_hof,
    UNUSED_BOTTOM_COMPOSITE_WITH_HOF,
    is(Value::Bool(false));
    FuseExpect::Jit
);

// A bottom map slot taints the map's result, not the kernel.
const UNUSED_BOTTOM_MAP_SLOT: &str = r#"
{
  let m = array::map([i64:1, i64:0], |x| i64:5 / x);
  false
}
"#;

run!(unused_bottom_map_slot, UNUSED_BOTTOM_MAP_SLOT, is(Value::Bool(false)); FuseExpect::Jit);

// find scans all slots: a bottom predicate after the matching element
// bottoms the find; the independent tail fires.
const FIND_BOTTOM_AFTER_MATCH: &str = r#"
{
  let r = array::find([i64:1, i64:0], |x| (i64:5 / x) > i64:0);
  any(r, i64:-1)
}
"#;

run!(find_bottom_after_match, FIND_BOTTOM_AFTER_MATCH, is(Value::I64(-1)); FuseExpect::Jit);

// A tainted fold init poisons the acc delivery only: a callback that
// never consumes the acc recovers.
const FOLD_TAINTED_INIT_RECOVERS: &str = r#"
{
  let rec f = |n: i64| -> i64 select n { m if m <= i64:0 => i64:1 % m, m => f(m - i64:1) };
  let v = f(i64:1);
  array::fold([i64:5, i64:7], v, |a, x| x)
}
"#;

run!(fold_tainted_init_recovers, FOLD_TAINTED_INIT_RECOVERS, |v: Result<&Value>| {
    matches!(v, Ok(Value::I64(7)))
});

// The consuming twin: a callback that reads the acc bottoms the fold.
const FOLD_TAINTED_INIT_CONSUMED_BOTTOMS: &str = r#"
{
  let rec f = |n: i64| -> i64 select n { m if m <= i64:0 => i64:1 % m, m => f(m - i64:1) };
  let v = f(i64:1);
  let r = array::fold([i64:5, i64:7], v, |a, x| a + x);
  any(r, i64:-1)
}
"#;

run!(
    fold_tainted_init_consumed_bottoms,
    FOLD_TAINTED_INIT_CONSUMED_BOTTOMS,
    is(Value::I64(-1))
);

// A capture read only by a sleeping select arm does not re-fire the
// retained collection slot.
const HOF_SLEEPING_ARM_CAPTURE_QUIET: &str = r#"
{
  let y = array::iter([1, 2, 3, 4]);
  let m = array::map([1], |x| select 1 { 1 => x, _ => y });
  let c = count(m);
  select count(y) { 4 => c, _ => never() }
}
"#;

run!(
    hof_sleeping_arm_capture_quiet,
    HOF_SLEEPING_ARM_CAPTURE_QUIET,
    is(Value::I64(1));
    FuseExpect::Jit
);

// The dual: the body reads y in the taken path, so the map re-fires per
// y event.
const HOF_CONSUMED_CAPTURE_FIRES: &str = r#"
{
  let y = array::iter([1, 2, 3, 4]);
  let m = array::map([1], |x| x + y);
  let c = count(m);
  select count(y) { 4 => c, _ => never() }
}
"#;

run!(hof_consumed_capture_fires, HOF_CONSUMED_CAPTURE_FIRES, |v: Result<&Value>| {
    matches!(v, Ok(Value::I64(4)))
}; FuseExpect::Jit);

// A same-length source update with a constant callback body emits only
// initially.
const HOF_CONST_BODY_PREV_LEN: &str = r#"
{
  let y = array::iter([1, 2, 3, 4]);
  let src = [y];
  let m = array::map(src, |x| 7);
  let c = count(m);
  select count(y) { 4 => c, _ => never() }
}
"#;

run!(hof_const_body_prev_len, HOF_CONST_BODY_PREV_LEN, |v: Result<&Value>| {
    matches!(v, Ok(Value::I64(1)))
}; FuseExpect::Jit);

/// Every update of `code`'s `raised`, a count of the errors its slots
/// raise.
async fn raised(code: &str, mode: Mode) -> Result<Vec<i64>> {
    let (values, _) = run_delta_fused(code, mode, FuseExpect::Jit).await?;
    Ok(as_i64s(&values))
}

/// `code` with its growing source, whose slots arrive after the root's
/// first cycle, replaced by four slots born with the root.
fn born_with_the_root(code: &str) -> String {
    let grown = "array::init(n, |i| i)";
    assert!(code.contains(grown));
    code.replace(grown, "array::init(4, |i| i)")
}

// Each slot of a growing map calls `g` as an instance of its own, which
// is entered, not born: its constant error never fires, so nothing
// raises. Called from slots born with the root it raises once per slot.
const HOF_SLOT_CALLEE_FIRST_CALL: &str = r#"
{
  let n = array::iter([1, 2, 3, 4]);
  let mut raised = 0;
  let out = {
    catch(e) raised <- e ~ raised + 1;
    let g = |x: i64| -> i64 {
      let e: [i64, Error<`E>] = error(`E);
      e? + x
    };
    array::map(array::init(n, |i| i), |x| g(x))
  };
  raised
}
"#;

async fn hof_slot_callee_is_entered_not_born(mode: Mode) -> Result<()> {
    assert_eq!(raised(HOF_SLOT_CALLEE_FIRST_CALL, mode).await?, [0]);
    let born = born_with_the_root(HOF_SLOT_CALLEE_FIRST_CALL);
    assert_eq!(raised(&born, mode).await?, [0, 1, 2, 3, 4]);
    Ok(())
}

modes!(hof_slot_callee_is_entered_not_born);

// A nested map over a source outside the loop is an instance per outer
// slot: a new slot's inner map reads `ys` standing, and its first
// observation of it is no fire, so the error derived from it never
// raises. In slots born with the root it fires and raises once per slot.
const HOF_SLOT_NESTED_PREV_LEN: &str = r#"
{
  let n = array::iter([1, 2, 3, 4]);
  let mut raised = 0;
  let out = {
    catch(e) raised <- e ~ raised + 1;
    let ys = [1, 2, 3];
    array::map(array::init(n, |i| i), |x| {
      let k = array::len(array::map(ys, |y| y * 2));
      let e: [i64, Error<`E>] = select k { 0 => 0, _ => error(`E) };
      e? + x
    })
  };
  raised
}
"#;

async fn hof_slot_nested_map_is_quiet_over_a_standing_source(mode: Mode) -> Result<()> {
    assert_eq!(raised(HOF_SLOT_NESTED_PREV_LEN, mode).await?, [0]);
    let born = born_with_the_root(HOF_SLOT_NESTED_PREV_LEN);
    assert_eq!(raised(&born, mode).await?, [0, 1, 2, 3, 4]);
    Ok(())
}

modes!(hof_slot_nested_map_is_quiet_over_a_standing_source);

// A slot that arrives after the root's first cycle is entered, not born:
// a constant in the callback body does not fire in it, and its error
// never raises. In slots born with the root it fires and raises once per
// slot.
const HOF_SLOT_CONSTANT_FIRES: &str = r#"
{
  let n = array::iter([1, 2, 3, 4]);
  let mut raised = 0;
  let out = {
    catch(e) raised <- e ~ raised + 1;
    array::map(array::init(n, |i| i), |x| {
      let e: [i64, Error<`E>] = error(`E);
      e? + x
    })
  };
  raised
}
"#;

async fn hof_slot_constant_fires_only_in_a_birth(mode: Mode) -> Result<()> {
    assert_eq!(raised(HOF_SLOT_CONSTANT_FIRES, mode).await?, [0]);
    let born = born_with_the_root(HOF_SLOT_CONSTANT_FIRES);
    assert_eq!(raised(&born, mode).await?, [0, 1, 2, 3, 4]);
    Ok(())
}

modes!(hof_slot_constant_fires_only_in_a_birth);

// Non-tail recursion depth is bounded by memory, not a counter: depth
// 1000 completes on both engines.
const DEEP_NONTAIL_RECURSION_COMPLETES: &str = r#"
{
  let rec f = |n: i64| -> i64 select n { i64:0 => i64:0, _ => n + f(n - i64:1) };
  f(i64:1000)
}
"#;

run!(
    deep_nontail_recursion_completes,
    DEEP_NONTAIL_RECURSION_COMPLETES,
    |v: Result<&Value>| { matches!(v, Ok(Value::I64(500500))) };
    FuseExpect::Jit
);

// A fold at the bottom of a non-tail recursion fires once.
const NONTAIL_RECURSION_WITH_FOLD_AT_BASE: &str = r#"
{
  let rec f = |n: i64| -> i64 select n {
    i64:0 => {
      let xs = array::init(i64:100, |idx: i64| idx);
      array::fold(xs, i64:0, |acc, x| acc + x * i64:2)
    },
    _ => n + f(n - i64:1)
  };
  f(i64:254)
}
"#;

run!(
    nontail_recursion_with_fold_at_base,
    NONTAIL_RECURSION_WITH_FOLD_AT_BASE,
    |v: Result<&Value>| { matches!(v, Ok(Value::I64(42285))) };
    FuseExpect::Jit
);

// A non-tail recursion's result as a fold's init: the fold reads it.
const NONTAIL_RESULT_AS_FOLD_INIT: &str = r#"
{
  let rec f = |n: i64| -> i64 select n { i64:0 => i64:0, _ => n + f(n - i64:1) };
  any(array::fold([i64:41], f(i64:256), |acc, x| acc + x), i64:-1)
}
"#;

run!(nontail_result_as_fold_init, NONTAIL_RESULT_AS_FOLD_INIT, is(Value::I64(32937)); FuseExpect::Jit);

// A tail-recursive `let rec` nested in another lambda's body.
const NESTED_TAIL_LOOP: &str = r#"
{
  let f = |x: i64| -> i64 {
    let rec lp = |n: i64, acc: i64| -> i64 select n { i64:0 => acc, _ => lp(n - i64:1, acc + n) };
    lp(i64:500, i64:0) + x
  };
  f(i64:1)
}
"#;

// Mode parity at depth 500.
run!(nested_tail_loop, NESTED_TAIL_LOOP, |v: Result<&Value>| {
    matches!(v, Ok(Value::I64(125251)))
}; FuseExpect::Jit);

// An `-> i64` rtype annotation rejects an error-producing arm.
const RTYPE_REJECTS_ERROR_ARM: &str = r#"
{
  let countdown = |n: i64, acc| -> i64 select n {
    i64:0 => acc,
    _ => error(i64:0)
  };
  countdown(i64:100, i64:0)
}
"#;

run!(rtype_rejects_error_arm, RTYPE_REJECTS_ERROR_ARM, refused("type mismatch i64 does not contain Error<'a: unbound above i64>"); FuseExpect::None);

// A fn-valued element does not slip through a recursive-type HOF chain:
// `acc + <fn>` is rejected.
run!(
    list_map_fn_element_fold_rejected,
    refused("type mismatch Number does not contain fn(#clock: Any, v: 'a: unbound) -> 'a: unbound"),
    "/test.gx" => r#"
        let result = list::fold(
            list::map(list::from_array([true]), |x| hold),
            i64:0,
            |acc, x| acc + x
        )
    "#;
    FuseExpect::None
);

// Parens are transparent: `let rec f = (|n| …)` is the bare spelling.
run!(
    rec_through_parens,
    is(Value::I64(0)),
    "/test.gx" => r#"
        let rec f = (|n: i64| -> i64 select n { i64:0 => i64:0, _ => f(n - i64:1) });
        let result = f(i64:3)
    "#;
    FuseExpect::Jit
);

// A generalized fn-valued argument's cells bind at callback
// finalization; the call site settles after, so the extracted callback
// typechecks like the inline one.
run!(
    extracted_callback_settles_after_finalize,
    is(Value::I64(3)),
    "/test.gx" => r#"
        let a = [(i64:0, i64:1), (i64:2, i64:3)];
        let g = |(k, v)| select k == i64:2 { true => v, false => null };
        let result = array::find_map(a, g)
    "#
);

// Arithmetic takes one numeric type: a nullable element, or a union of
// two numeric types, is refused at the operator.
const OPERAND_REFUSES_NULLABLE_ELEMENT: &str = r#"
{
  let a = array::init(i64:3, |i| {
    let l = list::from_array([i64:0, i64:2, i64:3]);
    list::find(l, |x| x > i64:10)
  });
  array::fold(a, i64:0, |acc, x| acc + x)
}
"#;

run!(
    operand_refuses_nullable_element,
    OPERAND_REFUSES_NULLABLE_ELEMENT,
    refused("type mismatch Number does not contain null");
    FuseExpect::None
);

const OPERAND_REFUSES_MIXED_NUMERIC_ELEMENT: &str = r#"
array::fold(array::map([f64:23.5, i64:2, i64:3], |x| x * i64:2), i64:0, |res, v| res / v)
"#;

run!(
    operand_refuses_mixed_numeric_element,
    OPERAND_REFUSES_MIXED_NUMERIC_ELEMENT,
    refused("type mismatch i64 does not contain f64");
    FuseExpect::None
);

// The `let rec` twin: recursion typing admits nothing the non-recursive
// form rejects.
const REC_RTYPE_REJECTS_ERROR_ARM: &str = r#"
{
  let rec countdown = |n: i64, acc| -> i64 select n {
    i64:0 => acc,
    _ => error(i64:0)
  };
  countdown(i64:100, i64:0)
}
"#;

run!(rec_rtype_rejects_error_arm, REC_RTYPE_REJECTS_ERROR_ARM, refused("type mismatch i64 does not contain Error<'a: unbound above i64>"); FuseExpect::None);

// Monomorphic recursion: a self-call arg disagreeing with the entry
// call's narrowing is a def-time error.
const REC_SELFCALL_ARG_MISMATCH: &str = r#"
{
  let rec sum_to = |n, acc| select n {
    i64:0 => acc,
    _ => sum_to("hello", acc + n)
  };
  sum_to(i64:100, i64:0)
}
"#;

run!(rec_selfcall_arg_mismatch, REC_SELFCALL_ARG_MISMATCH, refused("type mismatch Number does not contain string"); FuseExpect::None);

// Two distinct unbound tvars in an arm union do not collapse; both
// bindings survive into the select's type (direct-return shape only).
const ARM_UNION_KEEPS_BOTH_TVARS: &str = r#"
{
  let pick = |which: bool, a, b| select which {
    true => a,
    false => b
  };
  pick(true, i64:1, "x")
}
"#;

run!(arm_union_keeps_both_tvars, ARM_UNION_KEEPS_BOTH_TVARS, |v: Result<&Value>| {
    matches!(v, Ok(Value::I64(1)))
}; FuseExpect::Jit);

// An unannotated variant-returning non-tail rec lambda infers its union.
const REC_VARIANT_UNION_INFERS: &str = r#"
{
  let rec f = |n: i64| select n {
    i64:0 => `A,
    _ => select f(n - i64:1) { `A => `B, `B => `A }
  };
  select f(i64:5) { `A => i64:1, `B => i64:2 }
}
"#;

run!(rec_variant_union_infers, REC_VARIANT_UNION_INFERS, |v: Result<&Value>| {
    matches!(v, Ok(Value::I64(2)))
}; FuseExpect::Jit);

// A select over [`A, `B] missing the `B arm is a compile error.
const SELECT_VARIANT_NONEXHAUSTIVE: &str = r#"
{
  let x: [`A, `B] = `A;
  select x { `A => i64:1 }
}
"#;

run!(select_variant_nonexhaustive, SELECT_VARIANT_NONEXHAUSTIVE, refused("missing match cases"); FuseExpect::None);

// A tail-recursive `let rec` inside a HOF callback (depth 500).
const REC_IN_HOF_CALLBACK: &str = r#"
{
  let a = array::init(i64:1, |x: i64| -> i64 {
    let rec lp = |n: i64, acc: i64| -> i64 select n {i64:0 => acc, _ => lp(n - i64:1, acc + n)};
    lp(i64:500, i64:0) + x
  });
  array::fold(a, i64:0, |acc, x| acc + x)
}
"#;

run!(rec_in_hof_callback, REC_IN_HOF_CALLBACK, is(Value::I64(125250)); FuseExpect::Jit);

// The split-callback twin: a catch in the same callback splits it and
// the rec runs in the node-walk residue.
const REC_IN_SPLIT_CALLBACK: &str = r#"
{
  let v0 = array::fold([i64:-1], i64:255, |acc, x| {
    let rec lp = |n: i64, a: i64| -> i64 select n {i64:0 => a, _ => lp(n - i64:1, a + n)};
    (lp(i64:500, i64:0) * i64:0) + { catch(e) i64:42; ((x /? i64:-1))? }
  });
  [i64:7 + v0]
}
"#;

run!(rec_in_split_callback, REC_IN_SPLIT_CALLBACK, prints("[i64:8]"); FuseExpect::Jit);

// A recursion stays live to its captures: each cap fire recomputes.
// Collects [100, 101, 102].
const REC_TRANSIENT_CAPTURE_WAKE: &str = r#"
{
  let mut cap = 100;
  cap <- select cap { n if n < 102 => n + 1, _ => never() };
  let rec f = |n: i64| -> i64 select n {i64:0 => cap, _ => f(n - i64:1)};
  array::group(f(i64:5), |n, _| n == 3)
}
"#;

run!(rec_transient_capture_wake, REC_TRANSIENT_CAPTURE_WAKE, prints("[i64:100, i64:101, i64:102]"); FuseExpect::Jit);

// State inside a recursive function persists across fires: three
// levels of count step across three fires, sums [3, 6, 9].
const REC_TRANSIENT_STATEFUL_RETAINED: &str = r#"
{
  let mut go = 0;
  go <- select go { n if n < 2 => n + 1, _ => never() };
  let rec f = |n: i64| -> i64 select n {i64:0 => i64:0, _ => count(n) + f(n - i64:1)};
  array::group(f(go ~ i64:3), |n, _| n == 3)
}
"#;

run!(rec_transient_stateful_retained, REC_TRANSIENT_STATEFUL_RETAINED, prints("[i64:3, i64:6, i64:9]"); FuseExpect::Jit);

// Shrink is delete: a depth no fire reaches is deleted and starts fresh
// when reached again, while a depth still reached, its arm asleep
// included, keeps its count. Retained depths would give 3, 2, 7, 0, 10.
async fn rec_shrink_deletes_unreached_depths(mode: Mode) -> Result<()> {
    let code = r#"{
        let t = array::iter([3, 1, 3, 0, 3]);
        let rec f = |n: i64| -> i64 select n { 0 => 0, _ => count(n) + f(n - 1) };
        f(t)
    }"#;
    let (values, _) = run_delta(code, mode).await?;
    assert_eq!(as_i64s(&values), [3, 2, 6, 0, 6]);
    Ok(())
}

modes!(rec_shrink_deletes_unreached_depths);

// Variable recursion obeys the same shrink = delete rule as `let rec`.
async fn rec_variable_shrink_deletes_unreached_depths(mode: Mode) -> Result<()> {
    let code = r#"{
        let mut h: fn(n: i64) -> i64 = never();
        let f = |n: i64| -> i64 select n { 0 => 0, _ => count(n) + h(n - 1) };
        h <- f;
        let t = array::iter(once(h) ~ [3, 1, 3, 0, 3]);
        f(t)
    }"#;
    let (values, _) = run_delta(code, mode).await?;
    assert_eq!(as_i64s(&values), [3, 2, 6, 0, 6]);
    Ok(())
}

modes!(rec_variable_shrink_deletes_unreached_depths);

// Static mutual recursion obeys shrink = delete.
async fn rec_mutual_static_shrink_deletes_unreached_depths(mode: Mode) -> Result<()> {
    let code = r#"{
        let t = array::iter([3, 1, 3, 0, 3]);
        let rec a = |n: i64| -> i64 {
            let b = |m: i64| -> i64 select m { 0 => 0, _ => count(m) + a(m - 1) };
            select n { 0 => 0, _ => count(n) + b(n - 1) }
        };
        a(t)
    }"#;
    let (values, _) = run_delta(code, mode).await?;
    assert_eq!(as_i64s(&values), [3, 2, 6, 0, 6]);
    Ok(())
}

modes!(rec_mutual_static_shrink_deletes_unreached_depths);

// Dynamic mutual recursion through a function variable obeys shrink = delete.
async fn rec_mutual_dynamic_shrink_deletes_unreached_depths(mode: Mode) -> Result<()> {
    let code = r#"{
        let mut b: fn(n: i64) -> i64 = never();
        let a = |n: i64| -> i64 select n { 0 => 0, _ => count(n) + b(n - 1) };
        b <- |m: i64| -> i64 select m { 0 => 0, _ => count(m) + a(m - 1) };
        let t = array::iter(once(b) ~ [3, 1, 3, 0, 3]);
        a(t)
    }"#;
    let (values, _) = run_delta(code, mode).await?;
    assert_eq!(as_i64s(&values), [3, 2, 6, 0, 6]);
    Ok(())
}

modes!(rec_mutual_dynamic_shrink_deletes_unreached_depths);

// Recursion through a closure passed as an argument obeys shrink = delete.
async fn rec_closure_arg_shrink_deletes_unreached_depths(mode: Mode) -> Result<()> {
    let code = r#"{
        let apply = |g: fn(i64) -> i64, x: i64| -> i64 g(x);
        let mut h: fn(n: i64) -> i64 = never();
        let f = |n: i64| -> i64 select n {
            0 => 0,
            _ => count(n) + apply(|k| h(k), n - 1)
        };
        h <- f;
        let t = array::iter(once(h) ~ [3, 1, 3, 0, 3]);
        f(t)
    }"#;
    let (values, _) = run_delta(code, mode).await?;
    assert_eq!(as_i64s(&values), [3, 2, 6, 0, 6]);
    Ok(())
}

modes!(rec_closure_arg_shrink_deletes_unreached_depths);

// Recursive call inside a collection callback (both `let rec` and variable)
// obeys shrink = delete.
async fn rec_collection_callback_shrink_deletes_unreached_depths(
    mode: Mode,
) -> Result<()> {
    let static_code = r#"{
        let t = array::iter([3, 1, 3, 0, 3]);
        let rec f = |n: i64| -> i64 select n {
            0 => 0,
            _ => count(n) + array::fold([n - 1], 0, |a, x| a + f(x))
        };
        f(t)
    }"#;
    let (values, _) = run_delta(static_code, mode).await?;
    assert_eq!(as_i64s(&values), [3, 2, 6, 0, 6]);

    let dyn_code = r#"{
        let mut h: fn(n: i64) -> i64 = never();
        let f = |n: i64| -> i64 select n {
            0 => 0,
            _ => count(n) + array::fold([n - 1], 0, |a, x| a + h(x))
        };
        h <- f;
        let t = array::iter(once(h) ~ [3, 1, 3, 0, 3]);
        f(t)
    }"#;
    let (values, _) = run_delta(dyn_code, mode).await?;
    assert_eq!(as_i64s(&values), [3, 2, 6, 0, 6]);
    Ok(())
}

modes!(rec_collection_callback_shrink_deletes_unreached_depths);

// A depth that shrinks and grows again is built once more, where each level
// recurses in a collection's callback and hands down a closure over its own
// function argument: no level's collection is built without end.
async fn rec_collection_closure_arg_regrows(mode: Mode) -> Result<()> {
    let cases: [(&str, &[i64]); 11] = [
        (
            r#"{
                let rec f = |n: i64, e: fn(x: i64) -> i64| -> i64 select n {
                    0 => 0,
                    _ => count(n) + array::fold([n - 1], 0, |a, x| a + f(x, |x| e(x)))
                };
                f(array::iter([3, 1, 3, 0, 3]), |x| x)
            }"#,
            &[3, 2, 6, 0, 6],
        ),
        (
            r#"{
                let rec f = |n: i64, e: fn(x: i64) -> i64| -> i64 select n {
                    0 => e(0),
                    _ => count(n)
                        + list::fold(list::map([<n - 1>], |x| f(x, |x| e(x) + 1)), 0, |a, b| a + b)
                };
                f(array::iter([1, 0, 2, 1, 2]), |x| x)
            }"#,
            &[2, 0, 5, 4, 8],
        ),
        (
            r#"{
                let rec f = |n: i64, e: fn(x: i64) -> i64| -> i64 select n {
                    0 => 0,
                    _ => count(n)
                        + array::fold([n - 1], 0, |a, x| a + f(x, |x| e(x)))
                        + array::fold([n - 1], 0, |a, x| a + f(x, |x| e(x) + 1))
                };
                f(array::iter([2, 0, 2]), |x| x)
            }"#,
            &[3, 0, 4],
        ),
        (
            r#"{
                let rec f = |n: i64, e: fn(x: i64) -> i64| -> i64 select n {
                    0 => 0,
                    _ => count(n) + array::fold([n - 1], 0, |a, x| a + f(x, |x| e(x)))
                };
                let t = array::iter([3, 1, 3, 0, 3]);
                array::fold(array::map([t], |n| f(n, |x| x)), 0, |a, b| a + b)
            }"#,
            &[3, 2, 6, 0, 6],
        ),
        (
            r#"{
                type Tree = {name: string, open: bool, kids: Array<Tree>};
                let rec lines = |t: Tree, indent: fn(s: string) -> string| -> Array<string>
                    select t.open {
                        false => [indent("+ [t.name]")],
                        true => {
                            let seen = count(t);
                            array::push(
                                array::flatten(array::map(t.kids, |k| lines(k, |s| indent("  [s]")))),
                                indent("- [t.name] ([seen])")
                            )
                        }
                    };
                let leaf = |n: string| -> Tree {name: n, open: true, kids: []};
                let root = |open: bool| -> Tree {name: "root", open, kids: [leaf("a"), leaf("b")]};
                let tree = array::iter([root(true), root(false), root(true)]);
                select lines(tree, |s| s) {
                    ["  - a (1)", "  - b (1)", "- root (1)"] => 1,
                    ["+ root"] => 2,
                    ["  - a (1)", "  - b (1)", "- root (2)"] => 3,
                    _ => 0
                }
            }"#,
            &[1, 2, 3],
        ),
        (
            r#"{
                let sum = |xs: Array<i64>, g: fn(x: i64) -> i64| -> i64
                    array::fold(xs, 0, |a, x| a + g(x));
                let rec f = |n: i64, e: fn(x: i64) -> i64| -> i64 select n {
                    0 => 0,
                    _ => count(n) + array::fold([n - 1], 0, |a, x|
                        a + sum([x], |y| f(y, |x| e(x))))
                };
                f(array::iter([3, 1, 3, 0, 3]), |x| x)
            }"#,
            &[3, 2, 6, 0, 6],
        ),
        (
            r#"{
                trait G { val g: fn(self, n: i64, e: fn(x: i64) -> i64) -> i64 };
                impl G for i64 {
                    let g = |x, n, e| select n {
                        0 => 0,
                        _ => count(n) + array::fold([n - 1], 0, |a, m| a + G::g("s", m, |x| e(x)))
                    }
                };
                impl G for string {
                    let g = |x, n, e| select n {
                        0 => 0,
                        _ => count(n) + array::fold([n - 1], 0, |a, m| a + G::g(1, m, |x| e(x)))
                    }
                };
                G::g(1, array::iter([3, 1, 3, 0, 3]), |x| x)
            }"#,
            &[3, 2, 6, 0, 6],
        ),
        // a function handed to itself, with no `let rec`
        (
            r#"{
                type W = fn(n: i64, e: fn(x: i64) -> i64, w: W) -> i64;
                let f = |n: i64, e: fn(x: i64) -> i64, w: W| -> i64 select n {
                    0 => e(0),
                    _ => count(n) + array::fold([n - 1], 0, |a, x| a + w(x, |x| e(x) + 1, w))
                };
                f(array::iter([2, 0, 2, 1]), |x| x, f)
            }"#,
            &[4, 0, 5, 4],
        ),
        // a recursion that calls the one around it
        (
            r#"{
                let rec f = |n: i64, e: fn(x: i64) -> i64, h: fn(x: i64) -> i64| -> i64 {
                    let rec g = |m: i64, k: fn(x: i64) -> i64| -> i64 select m {
                        0 => f(n - 1, |x| e(x) + 1, h),
                        _ => array::fold([m - 1], 0, |a, x| a + g(x, |x| k(x)))
                    };
                    select n {
                        0 => e(0),
                        _ => count(n) + array::fold([2], 0, |a, x| a + g(x, |x| x) + h(0))
                    }
                };
                f(array::iter([2, 0, 2, 1]), |x| x, |x| f(x, |y| y, |z| z))
            }"#,
            &[4, 0, 5, 4],
        ),
        // two traits whose methods call each other through a function
        (
            r#"{
                trait A { val a: fn(self, n: i64, e: fn(x: i64) -> i64) -> i64 };
                trait B { val b: fn(self, n: i64, e: fn(x: i64) -> i64) -> i64 };
                let h = |n: i64, e: fn(x: i64) -> i64| -> i64 A::a(1, n, |y| e(y) + 1);
                impl B for i64 { let b = |s, n, e| h(n, |y| e(y)) };
                impl A for i64 {
                    let a = |s, n, e| select n {
                        0 => e(0),
                        _ => count(n) + array::fold([n - 1], 0, |a, x| a + B::b(s, x, |y| e(y)))
                    }
                };
                A::a(1, array::iter([2, 0, 2, 1]), |x| x)
            }"#,
            &[4, 0, 5, 4],
        ),
        // more collection calls between two levels than the cap allows
        (
            r#"{
                let one = |x: i64, g: fn(x: i64) -> i64| -> i64 array::fold([x], 0, |a, x| a + g(x));
                let rec f = |n: i64, e: fn(x: i64) -> i64| -> i64 select n {
                    0 => e(0),
                    _ => count(n) + one(n - 1, |x| one(x, |x| one(x, |x| one(x, |x| one(x, |x|
                        one(x, |x| one(x, |x| one(x, |x| one(x, |x| one(x, |x|
                            f(x, |x| e(x) + 1)))))))))))
                };
                f(array::iter([2, 0, 2, 1]), |x| x)
            }"#,
            &[4, 0, 5, 4],
        ),
    ];
    for (idx, (code, expected)) in cases.iter().enumerate() {
        let (values, _) = run_delta(code, mode).await?;
        assert_eq!(as_i64s(&values), *expected, "case {idx} in mode {mode:?}");
    }
    Ok(())
}

modes!(rec_collection_closure_arg_regrows);

// Static nested higher-order calls (`panel(a, || panel(b, || count(x)))`) are
// distinct instantiations, not recursion: deselecting pauses rather than
// deleting their state.
async fn static_nested_hof_pauses_not_deletes(mode: Mode) -> Result<()> {
    let code = r#"{
        let step = array::iter([0, 1, 2, 3, 4]);
        let panel = |show: bool, body: fn() -> i64| -> i64 select show {
            true => body(),
            false => -1
        };
        let a = select step { 2 => false, _ => true };
        let b = select step { 1 => false, _ => true };
        panel(a, || panel(b, || count(step)))
    }"#;
    let (values, _) = run_delta(code, mode).await?;
    assert_eq!(as_i64s(&values), [1, -1, -1, 2, 3]);
    Ok(())
}

modes!(static_nested_hof_pauses_not_deletes);

// Nested `array::map` inside a select arm inside an `array::map` callback,
// data-dispatched views, and nested `wrap`/`panel` through struct fields are
// nested HOF uses (not recursion), so deselecting pauses rather than deleting.
async fn nested_map_and_dynamic_views_pause_not_delete(mode: Mode) -> Result<()> {
    let nested_map = r#"{
        let clk = array::iter(array::init(8, |i| i));
        let open = select clk { 3 | 4 => false, _ => true };
        let flat = select open { true => array::map([1, 2], |j| count(clk)), false => [] };
        let nested = array::map([1], |i|
            select open { true => array::map([1, 2], |j| count(clk)), false => [] });
        (flat, nested)
    }"#;
    let (values, _) = run_delta(nested_map, mode).await?;
    let shown: Vec<String> = values.iter().map(|v| format!("{v}")).collect();
    assert_eq!(
        shown,
        vec![
            "[[i64:1, i64:1], [[i64:1, i64:1]]]",
            "[[i64:2, i64:2], [[i64:2, i64:2]]]",
            "[[i64:3, i64:3], [[i64:3, i64:3]]]",
            "[[], [[]]]",
            "[[], [[]]]",
            "[[i64:4, i64:4], [[i64:4, i64:4]]]",
            "[[i64:5, i64:5], [[i64:5, i64:5]]]",
            "[[i64:6, i64:6], [[i64:6, i64:6]]]",
        ]
    );

    let view_in_map = r#"{
        let clk = array::iter(array::init(8, |i| i));
        let tab = select clk { 3 | 4 => `Log, _ => `Table };
        let table = |k: i64| -> i64 {
            let mut n = 0;
            n <- k ~ n + 1;
            let rows = array::map([1, 2], |r| r + n);
            rows[1]$
        };
        let page = |k: i64| -> i64 select tab { `Table => table(k), `Log => 0 };
        let views = [{ render: page }];
        array::map(views, |v| (v.render)(clk))[0]$
    }"#;
    let (values, _) = run_delta(view_in_map, mode).await?;
    assert_eq!(as_i64s(&values), [2, 3, 4, 0, 0, 5, 6, 7, 8]);

    let wrap_panel = r#"{
        let step = array::iter([0, 1, 2, 3, 4, 5]);
        let panel = |show: bool, body: fn() -> i64| -> i64 select show {
            true => body(),
            false => -1
        };
        let wrap = |show: bool, body: fn() -> i64| -> i64 panel(show, body);
        let b = select step { 3 => false, _ => true };
        let leaf = || count(step);
        let mid = || wrap(true, leaf);
        let pages = [{ body: mid }];
        let r0 = wrap(b, mid);
        let r1 = wrap(b, pages[0]$.body);
        (r0, r1)
    }"#;
    let (values, _) = run_delta(wrap_panel, mode).await?;
    let shown: Vec<String> = values.iter().map(|v| format!("{v}")).collect();
    assert_eq!(
        shown,
        vec![
            "[i64:1, i64:1]",
            "[i64:2, i64:2]",
            "[i64:3, i64:3]",
            "[i64:-1, i64:-1]",
            "[i64:4, i64:4]",
            "[i64:5, i64:5]",
        ]
    );
    Ok(())
}

modes!(nested_map_and_dynamic_views_pause_not_delete);

// Single-turn dynamic mutual recursion (`a -> b -> a(0)`) still deletes its
// depth on shrink (`2, 0, 2` -> `2, 0, 3`, not `2, 0, 4`).
async fn rec_mutual_dynamic_single_turn_deletes_unreached_depth(
    mode: Mode,
) -> Result<()> {
    let code = r#"{
        let mut b: fn(n: i64) -> i64 = never();
        let a = |n: i64| -> i64 select n { 0 => 0, _ => count(n) + b(n - 1) };
        b <- |m: i64| -> i64 select m { 0 => 0, _ => count(m) + a(m - 1) };
        let t = array::iter(once(b) ~ [2, 0, 2]);
        a(t)
    }"#;
    let (values, _) = run_delta(code, mode).await?;
    assert_eq!(as_i64s(&values), [2, 0, 3]);
    Ok(())
}

modes!(rec_mutual_dynamic_single_turn_deletes_unreached_depth);

// Single-turn dynamic mutual recursion over a parametric Graphix abstract
// (`Box<i64>`) still deletes its shrunk depth: `Box<i64>` is instantiated
// before checking whether the parameter may hold a function.
async fn rec_mutual_dynamic_parametric_abstract_deletes_unreached_depth(
    mode: Mode,
) -> Result<()> {
    let code = r#"{
        type Box<'a> = Abstract<'a>;
        let mut b: fn(x: Box<i64>) -> i64 = never();
        let a = |x: Box<i64>| -> i64 select x.0 { 0 => 0, n => count(n) + b(Box(n - 1)) };
        b <- |y: Box<i64>| -> i64 select y.0 { 0 => 0, m => count(m) + a(Box(m - 1)) };
        let t = array::iter(once(b) ~ [2, 0, 2]);
        a(Box(t))
    }"#;
    let (values, _) = run_delta(code, mode).await?;
    assert_eq!(as_i64s(&values), [2, 0, 3]);
    Ok(())
}

modes!(rec_mutual_dynamic_parametric_abstract_deletes_unreached_depth);

// Direct dynamic self-recursion of a HOF at depth 1 marks only the self-call
// `runtime_recursive`, so shrinking `1 -> 0 -> 1` deletes the inner `f(0)`
// activation while preserving the outer arm's state (`2, 1, 3`, not `2, 1, 4`).
async fn rec_dynamic_hof_self_depth_one_deletes_unreached_depth(
    mode: Mode,
) -> Result<()> {
    let code = r#"{
        let mut f: fn(n: i64, g: fn(x: i64) -> i64) -> i64 = never();
        f <- |n, g| select n {
            0 => count(n) + g(0),
            _ => count(n) + f(n - 1, g)
        };
        let t = array::iter(once(f) ~ [1, 0, 1]);
        f(t, |x| x)
    }"#;
    let (values, _) = run_delta(code, mode).await?;
    assert_eq!(as_i64s(&values), [2, 1, 3]);
    Ok(())
}

modes!(rec_dynamic_hof_self_depth_one_deletes_unreached_depth);

// Non-recursive nested helpers with >32 sibling instances stay static under
// `#[native]`, while a call that actually hits the static re-entry cap reports
// the cap reason rather than claiming the callee is a run-time value.
run!(
    reentry_budget_allows_non_recursive_nested_siblings_native,
    r#"{
        let or0 = |v: [i64, null], f: fn(x: i64) -> i64| -> i64
            select v { null as _ => 0, i64 as x => f(x) };
        let half = |x: i64| -> [i64, null] select x % 2 { 0 => x / 2, _ => null };
        let leaf = |x: i64| -> i64
            or0(half(x), |y| y + 1) + or0(half(x + 1), |y| y + 2);
        let quad = |x: i64| -> i64
            leaf(x) + leaf(x + 1) + leaf(x + 2) + leaf(x + 3);
        let all = |x: i64| -> i64
            quad(x) + quad(x + 4) + quad(x + 8) + quad(x + 12);
        let app = |x: i64| -> i64 or0(half(x), |y| all(y));
        #[native] app(40)
    }"#,
    is(Value::I64(248));
    FuseExpect::Jit
);

// A nest of collection calls the program wrote out is no recursion, so it
// fuses past the re-entry cap, through a helper that comes round again too.
run!(
    reentry_cap_does_not_stop_a_written_collection_nest_native,
    r#"{
        let sum = |xs: Array<i64>, g: fn(x: i64) -> i64| -> i64
            array::fold(xs, 0, |a, x| a + g(x)) + array::fold(xs, 0, |a, x| a + g(x));
        let xs = [1, 2];
        #[native] sum(xs, |a| array::fold(xs, 0, |s, b| s + sum(xs, |c|
            array::fold(xs, 0, |s, d| s + sum(xs, |e| a * b * c * d * e))
                + array::fold(xs, 0, |s, d| s + d))))
    }"#,
    is(Value::I64(2040));
    FuseExpect::Jit
);

// Nor is one whose helper calls a trait method, or calls itself.
run!(
    reentry_cap_does_not_stop_a_nest_through_a_trait_method_native,
    r#"{
        trait Sc { val sc: fn(self) -> i64 };
        impl Sc for i64 { let sc = |x| x };
        let sum = |xs: Array<i64>, g: fn(x: i64) -> i64| -> i64
            array::fold(xs, 0, |a, x| a + Sc::sc(g(x)))
                + array::fold(xs, 0, |a, x| a + g(x))
                + array::fold(xs, 0, |a, x| a + g(x));
        let xs = [1, 2];
        #[native] sum(xs, |a| array::fold(xs, 0, |s, b| s + sum(xs, |c|
            array::fold(xs, 0, |s, d| s + sum(xs, |e| sum(xs, |f| a * b * c * d * e * f))))))
    }"#,
    is(Value::I64(59049));
    FuseExpect::Jit
);

run!(
    reentry_cap_does_not_stop_a_nest_of_a_recursive_helper_native,
    r#"{
        let rec each = |xs: Array<i64>, g: fn(x: i64) -> i64| -> i64 select xs {
            [] => 0,
            [x, rest..] => array::fold([x], 0, |a, x| a + g(x))
                + array::fold([x], 0, |a, x| a + g(x))
                + each(rest, g)
        };
        let xs = [1, 2];
        #[native] each(xs, |a| array::fold(xs, 0, |s, b| s + each(xs, |c|
            array::fold(xs, 0, |s, d| s + each(xs, |e| each(xs, |f| a * b * c * d * e * f))))))
    }"#,
    is(Value::I64(11664));
    FuseExpect::Jit
);

// A nest of one helper's calls is the program's text, however many it writes.
run!(
    reentry_cap_does_not_stop_a_written_helper_nest_native,
    r#"{
        let sum_by = |xs: Array<i64>, f: fn(x: i64) -> i64| -> i64
            array::fold(xs, 0, |acc, x| acc + f(x));
        let g = |xs: Array<i64>| -> i64 sum_by(xs, |a| sum_by(xs, |b|
            sum_by(xs, |c| sum_by(xs, |d| a + d) + sum_by(xs, |d| b + d)
                + sum_by(xs, |d| c + d))
                + sum_by(xs, |c| a * c) + sum_by(xs, |c| b * c)));
        #[native] g([1, 2, 3])
    }"#,
    is(Value::I64(1188));
    FuseExpect::Jit
);

// So is one through a wrapper, whose own call of the helper is written once.
run!(
    reentry_cap_does_not_stop_a_nest_through_a_wrapper_native,
    r#"{
        let ap = |x: i64, f: fn(x: i64) -> i64| -> i64 select x { 7 => 0, x => f(x) };
        let w = |x: i64, f: fn(x: i64) -> i64| -> i64 ap(x + 1, f);
        let g = |x: i64| -> i64 w(x, |a| w(a, |b| w(b, |c| c + a) + w(b, |c| c + b)
            + w(b, |c| c * a) + w(b, |c| c - a) + w(b, |c| c - b) + w(b, |c| c * b)
            + w(b, |c| a)
            + w(b, |c| w(c, |d| w(d, |e| e + d) + w(d, |e| e)) + w(c, |d| d))));
        #[native] g(1)
    }"#,
    is(Value::I64(60));
    FuseExpect::Jit
);

run!(
    reentry_cap_does_not_stop_a_nest_twenty_deep_native,
    {
        let nest = (1..20).rev().fold(String::from("a19"), |s, i| {
            format!("ap(a{} + 1, |a{i}| {s})", i - 1)
        });
        format!(
            r#"{{
                let ap = |x: i64, f: fn(x: i64) -> i64| -> i64
                    select x {{ 70 => 0, x => f(x) }};
                let g = |x: i64| -> i64 ap(x, |a0| {nest});
                #[native] g(1)
            }}"#
        )
    },
    is(Value::I64(20));
    FuseExpect::Jit
);

// So is one whose helper was handed to the function that writes it.
run!(
    reentry_cap_does_not_stop_a_nest_of_a_handed_helper_native,
    r#"{
        let sum_by = |xs: Array<i64>, f: fn(x: i64) -> i64| -> i64
            array::fold(xs, 0, |acc, x| acc + f(x));
        let g = |
            xs: Array<i64>,
            sb: fn(xs: Array<i64>, f: fn(x: i64) -> i64) -> i64
        | -> i64 sum_by(xs, |a| sb(xs, |b|
            sum_by(xs, |c| sb(xs, |d| a + d) + sum_by(xs, |d| b + d)
                + sum_by(xs, |d| c + d))
                + sb(xs, |c| a * c) + sum_by(xs, |c| b * c)));
        #[native] g([1, 2, 3], sum_by)
    }"#,
    is(Value::I64(1188));
    FuseExpect::Jit
);

// So is one in the body of a recursion that hands down no new function.
run!(
    reentry_cap_does_not_stop_a_nest_inside_a_recursion_native,
    r#"{
        let rec f = |n: i64, xs: Array<i64>| -> i64 select n {
            0 => 1,
            _ => array::fold(xs, 0, |a, x| a + array::fold(xs, 0, |a, y| a
                + array::fold(xs, 0, |a, z| a
                    + array::fold(xs, 0, |a, w| a + w * f(n - 1, xs))
                    + array::fold(xs, 0, |a, w| a + f(n - 1, xs))
                    + array::fold(xs, 0, |a, w| a + x * f(n - 1, xs)))
                + array::fold(xs, 0, |a, z| a + y * f(n - 1, xs))
                + array::fold(xs, 0, |a, z| a + z * f(n - 1, xs))))
        };
        #[native] f(1, [1, 2])
    }"#,
    is(Value::I64(88));
    FuseExpect::Jit
);

// Nor does a helper around a method's call of itself make a tree of the walk.
run!(
    reentry_cap_does_not_stop_a_walk_through_a_helper_native,
    r#"{
        trait Sz { val sz: fn(self) -> i64 };
        let add = |a: i64, b: i64| -> i64 a + b;
        impl Sz for i64 { let sz = |x| x };
        impl<'a: Sz, 'b: Sz> Sz for ('a, 'b) { let sz = |x| add(Sz::sz(x.0), Sz::sz(x.1)) };
        let x = 1;
        #[native] Sz::sz((((((x, 2), 3), 4), 5), ((6, 7), (8, 9))))
    }"#,
    is(Value::I64(45));
    FuseExpect::Jit
);

// A trait method over the parts of a type ends where the type does.
run!(
    reentry_cap_does_not_stop_a_walk_of_a_nested_type_native,
    r#"{
        trait Sz { val sz: fn(self) -> i64 };
        impl Sz for i64 { let sz = |x| x };
        impl<'a: Sz, 'b: Sz> Sz for ('a, 'b) {
            let sz = |x| Sz::sz(x.0) + Sz::sz(x.1)
        };
        let x = 1;
        #[native] Sz::sz((((((x, 2), 3), 4), 5), ((6, 7), (8, 9))))
    }"#,
    is(Value::I64(45));
    FuseExpect::Jit
);

// One that takes a part in each of two arms makes a tree as deep as the type.
run!(
    reentry_cap_stops_a_method_that_takes_a_part_in_two_arms,
    {
        let nested = (0..28).fold(String::from("1"), |s, i| format!("({s}, {i})"));
        format!(
            r#"{{
                trait M {{ val m: fn(self, n: i64) -> i64 }};
                impl M for i64 {{ let m = |x, n| x + n }};
                impl<'a: M, 'b: M> M for ('a, 'b) {{
                    let m = |x, n| select n {{
                        0 => 0,
                        1 => M::m(x.0, n + 1),
                        _ => M::m(x.0, n - 1) + M::m(x.1, n)
                    }}
                }};
                M::m({nested}, 3)
            }}"#
        )
    },
    is(Value::I64(242));
    FuseExpect::Jit
);

#[tokio::test]
async fn reentry_cap_does_not_stop_disjoint_struct_and_variant_walk_native() -> Result<()>
{
    let disjoint = r#"{
        trait Sz { val sz: fn(self) -> i64 };
        impl Sz for i64 { let sz = |x| x };
        impl<'a: Sz, 'b: Sz> Sz for { a: 'a, b: 'b } {
            let sz = |x| Sz::sz(x.a) + Sz::sz(x.b)
        };
        impl<'a: Sz, 'b: Sz> Sz for `Pair('a, 'b) {
            let sz = |x| select x { `Pair(a, b) => Sz::sz(a) + Sz::sz(b) }
        };
        let p = |a, b| `Pair(a, b);
        let s = p(
            { a: p({ a: 1, b: 2 }, { a: 3, b: 4 }), b: p(5, { a: 6, b: 7 }) },
            { a: p(8, 9), b: { a: p(10, 11), b: 12 } }
        );
        #[native] Sz::sz(s)
    }"#;
    let (v, ctx) = eval(disjoint, crate::TEST_REGISTER).await?;
    ctx.shutdown().await;
    assert_eq!(v, Value::I64(78));

    let non_disjoint_struct = r#"{
        trait Sz { val sz: fn(self) -> i64 };
        impl Sz for i64 { let sz = |x| x };
        impl<'a: Sz, 'b: Sz> Sz for { a: 'a, b: 'b } {
            let sz = |x| Sz::sz(x.a) + Sz::sz(x.a)
        };
        let s0 = 1;
        let s1 = { a: s0, b: s0 };
        let s2 = { a: s1, b: s1 };
        let s3 = { a: s2, b: s2 };
        let s4 = { a: s3, b: s3 };
        let s5 = { a: s4, b: s4 };
        let s6 = { a: s5, b: s5 };
        let s7 = { a: s6, b: s6 };
        let s8 = { a: s7, b: s7 };
        let s9 = { a: s8, b: s8 };
        let s10 = { a: s9, b: s9 };
        #[native] Sz::sz(s10)
    }"#;
    match eval(non_disjoint_struct, crate::TEST_REGISTER).await {
        Ok((v, ctx)) => {
            ctx.shutdown().await;
            panic!("non-disjoint struct walk must hit static re-entry cap, got {v}");
        }
        Err(err) => assert!(
            format!("{err:#}").contains("hit the static re-entry cap"),
            "unexpected error: {err:#}"
        ),
    }

    let non_disjoint_variant = r#"{
        trait Sz { val sz: fn(self) -> i64 };
        impl Sz for i64 { let sz = |x| x };
        impl<'a: Sz, 'b: Sz> Sz for `Pair('a, 'b) {
            let sz = |x| select x { `Pair(a, _) => Sz::sz(a) + Sz::sz(a) }
        };
        let s0 = 1;
        let s1 = `Pair(s0, s0);
        let s2 = `Pair(s1, s1);
        let s3 = `Pair(s2, s2);
        let s4 = `Pair(s3, s3);
        let s5 = `Pair(s4, s4);
        let s6 = `Pair(s5, s5);
        let s7 = `Pair(s6, s6);
        let s8 = `Pair(s7, s7);
        let s9 = `Pair(s8, s8);
        let s10 = `Pair(s9, s9);
        #[native] Sz::sz(s10)
    }"#;
    match eval(non_disjoint_variant, crate::TEST_REGISTER).await {
        Ok((v, ctx)) => {
            ctx.shutdown().await;
            panic!("non-disjoint variant walk must hit static re-entry cap, got {v}");
        }
        Err(err) => assert!(
            format!("{err:#}").contains("hit the static re-entry cap"),
            "unexpected error: {err:#}"
        ),
    }
    Ok(())
}

#[tokio::test]
async fn reentry_cap_stops_non_disjoint_seven_tuple_walk() -> Result<()> {
    let header = r#"
        trait M { val m: fn(self, n: i64) -> i64 };
        impl M for i64 { let m = |x, n| x + n };
        impl<'a: M, 'b: M, 'c: M, 'd: M, 'e: M, 'f: M, 'g: M> M for ('a, 'b, 'c, 'd, 'e, 'f, 'g) {
            let m = |x, n| select n {
                0 => M::m(x.0, 0),
                1 => M::m(x.0, 1),
                2 => M::m(x.0, 2),
                3 => M::m(x.0, 3),
                4 => M::m(x.0, 4),
                5 => M::m(x.0, 5),
                _ => M::m(x.0, 6)
            }
        };
        let t0 = 1;
        let t1 = (t0, t0, t0, t0, t0, t0, t0);
        let t2 = (t1, t1, t1, t1, t1, t1, t1);
        let t3 = (t2, t2, t2, t2, t2, t2, t2);
        let t4 = (t3, t3, t3, t3, t3, t3, t3);
        let t5 = (t4, t4, t4, t4, t4, t4, t4);
        let t6 = (t5, t5, t5, t5, t5, t5, t5);
    "#;
    let (v, ctx) =
        eval(&format!("{{ {header} M::m(t6, 3) }}"), crate::TEST_REGISTER).await?;
    ctx.shutdown().await;
    assert_eq!(v, Value::I64(4));

    // `t4` has type size 2801 <= 4096, so only the disjoint-part check caps it.
    match eval(&format!("{{ {header} #[native] M::m(t4, 3) }}"), crate::TEST_REGISTER)
        .await
    {
        Ok((v, ctx)) => {
            ctx.shutdown().await;
            panic!("non-disjoint 7-tuple walk must hit static re-entry cap, got {v}");
        }
        Err(err) => assert!(
            format!("{err:#}").contains("hit the static re-entry cap"),
            "unexpected error: {err:#}"
        ),
    }
    Ok(())
}

run!(
    reentry_cap_stops_branching_hof_nest,
    {
        let nest = (0..10).rev().fold(String::from("1"), |s, i| format!("h(|x{i}| {s})"));
        format!(
            r#"{{
                let h = |cb: fn(x: i64) -> i64| -> i64 cb(0) + cb(1);
                {nest}
            }}"#
        )
    },
    is(Value::I64(1024));
    FuseExpect::None
);

run!(
    native_reports_static_reentry_cap_on_branching_hof_nest,
    {
        let nest = (0..10).rev().fold(String::from("x9"), |s, i| format!("h(|x{i}| {s})"));
        format!(
            r#"{{
                let h = |cb: fn(x: i64) -> i64| -> i64 cb(0) + cb(1);
                #[native] {nest}
            }}"#
        )
    },
    refused("hit the static re-entry cap");
    FuseExpect::None;
    jit_only
);

run!(
    reentry_nest_budget_allows_plain_helpers_under_folds_native,
    r#"{
        type V = (f64, f64, f64);
        let sum = |a: Array<f64>| -> f64 array::fold(a, 0.0, |s, x| s + x);
        let norm = |v: V| -> f64 sum([v.0 * v.0, v.1 * v.1, v.2 * v.2]);
        let edge = |p: V, q: V| -> f64 norm((p.0 - q.0, p.1 - q.1, p.2 - q.2));
        let tri = |a: V, b: V, c: V| -> f64 edge(a, b) + edge(b, c) + edge(c, a);
        let quad = |a: V, b: V, c: V, d: V| -> f64 tri(a, b, c) + tri(c, d, a);
        let cube = |o: V, s: f64| -> f64 {
            let p = |i: f64, j: f64, k: f64| -> V (o.0 + i * s, o.1 + j * s, o.2 + k * s);
            quad(p(0.0, 0.0, 0.0), p(1.0, 0.0, 0.0), p(1.0, 1.0, 0.0), p(0.0, 1.0, 0.0))
                + quad(p(0.0, 0.0, 1.0), p(1.0, 0.0, 1.0), p(1.0, 1.0, 1.0), p(0.0, 1.0, 1.0))
                + quad(p(0.0, 0.0, 0.0), p(1.0, 0.0, 0.0), p(1.0, 0.0, 1.0), p(0.0, 0.0, 1.0))
                + quad(p(0.0, 1.0, 0.0), p(1.0, 1.0, 0.0), p(1.0, 1.0, 1.0), p(0.0, 1.0, 1.0))
                + quad(p(0.0, 0.0, 0.0), p(0.0, 1.0, 0.0), p(0.0, 1.0, 1.0), p(0.0, 0.0, 1.0))
                + quad(p(1.0, 0.0, 0.0), p(1.0, 1.0, 0.0), p(1.0, 1.0, 1.0), p(1.0, 0.0, 1.0))
        };
        let row = [0.0, 1.0, 2.0];
        #[native] array::fold(row, 0.0, |acc, x| acc + array::fold(row, 0.0, |acc, y| acc + cube((x, y, 0.0), 1.0)))
    }"#,
    is(Value::F64(432.0));
    FuseExpect::Jit
);

run!(
    reentry_nest_budget_allows_parallel_helpers,
    r#"{
        let sum = |a: Array<i64>| -> i64 array::fold(a, 0, |s, x| s + x);
        let sq = |x: i64| -> i64 sum(array::map([x, x + 1], |y| y * y));
        let edge = |x: i64| -> i64 sq(x) + sq(x + 1) + sq(x + 2);
        let face = |x: i64| -> i64 edge(x) + edge(x + 1) + edge(x + 2) + edge(x + 3);
        let cube = |x: i64| -> i64 face(x) + face(x + 1) + face(x + 2);
        let xs = array::init(4, |i| i);
        #[parallel] array::map(xs, |x| sum(array::map(xs, |y| cube(x + y))))
    }"#,
    is(Value::from([9888i64, 13344, 17376, 21984]));
    FuseExpect::Jit
);

run!(
    reentry_nest_budget_allows_five_nested_quads_native,
    r#"{
        let quad = |f: fn(x: i64) -> i64| -> i64 f(0) + f(1) + f(2) + f(3);
        #[native] quad(|a| quad(|b| quad(|c| quad(|d| quad(|e| a + b + c + d + e)))))
    }"#,
    is(Value::I64(7680));
    FuseExpect::Jit
);

run!(
    reentry_nest_resolves_deferred_collection_native,
    r#"{
        let quad = |f: fn(x: i64) -> i64| -> i64 f(0) + f(1) + f(2) + f(3);
        #[native] array::fold([1], 0, |acc, _| acc + quad(|a| quad(|b| quad(|c| quad(|d| quad(|e|
            array::fold([1], 0, |s1, _| s1 + array::fold([1], 0, |s2, _| s2 + array::fold([a, b, c, d, e], 0, |s3, x| s3 + x)))
        ))))))
    }"#,
    is(Value::I64(7680));
    FuseExpect::Jit
);

run!(
    native_reports_per_statement_static_instance_cap,
    {
        let mut s = String::from("{ let f0 = |x: i64| -> i64 x + 1; ");
        for i in 1..=16 {
            s.push_str(&format!(
                "let f{i} = |x: i64| -> i64 f{}(x) + f{}(x); ",
                i - 1,
                i - 1
            ));
        }
        s.push_str("#[native] f16(0) }");
        s
    },
    refused("hit the per-statement static instance cap");
    FuseExpect::None;
    jit_only
);

run!(
    nested_block_tree_under_instance_cap_stays_native,
    r#"{
        let t0 = |x: i64| -> i64 x + 1;
        let t1 = |x: i64| -> i64 t0(x) + t0(x + 1);
        let t2 = |x: i64| -> i64 t1(x) + t1(x + 1);
        let t3 = |x: i64| -> i64 t2(x) + t2(x + 1);
        let t4 = |x: i64| -> i64 t3(x) + t3(x + 1);
        let t5 = |x: i64| -> i64 t4(x) + t4(x + 1);
        let t6 = |x: i64| -> i64 t5(x) + t5(x + 1);
        let t7 = |x: i64| -> i64 t6(x) + t6(x + 1);
        let t8 = |x: i64| -> i64 t7(x) + t7(x + 1);
        let t9 = |x: i64| -> i64 t8(x) + t8(x + 1);
        let scene = |x: i64| -> i64 { let a = t9(x) + t0(x); let b = t0(x); a + b };
        let frame = |x: i64| -> i64 { let a = scene(x); let b = t0(x); a + b };
        let view = |x: i64| -> i64 { let a = frame(x); let b = t0(x); a + b };
        let k = 1;
        #[native] view(k)
    }"#,
    is(Value::I64(3336));
    FuseExpect::Jit
);

run!(
    nested_block_eight_cube_scene_stays_native,
    r#"{
        type V = (f64, f64, f64);
        let sum = |a: Array<f64>| -> f64 array::fold(a, 0.0, |s, x| s + x);
        let norm = |v: V| -> f64 sum([v.0 * v.0, v.1 * v.1, v.2 * v.2]);
        let edge = |p: V, q: V| -> f64 norm((p.0 - q.0, p.1 - q.1, p.2 - q.2));
        let tri = |a: V, b: V, c: V| -> f64 edge(a, b) + edge(b, c) + edge(c, a);
        let quad = |a: V, b: V, c: V, d: V| -> f64 tri(a, b, c) + tri(c, d, a);
        let cube = |o: V, s: f64| -> f64 {
            let p = |i: f64, j: f64, k: f64| -> V (o.0 + i * s, o.1 + j * s, o.2 + k * s);
            quad(p(0.0, 0.0, 0.0), p(1.0, 0.0, 0.0), p(1.0, 1.0, 0.0), p(0.0, 1.0, 0.0))
                + quad(p(0.0, 0.0, 1.0), p(1.0, 0.0, 1.0), p(1.0, 1.0, 1.0), p(0.0, 1.0, 1.0))
                + quad(p(0.0, 0.0, 0.0), p(1.0, 0.0, 0.0), p(1.0, 0.0, 1.0), p(0.0, 0.0, 1.0))
                + quad(p(0.0, 1.0, 0.0), p(1.0, 1.0, 0.0), p(1.0, 1.0, 1.0), p(0.0, 1.0, 1.0))
                + quad(p(0.0, 0.0, 0.0), p(0.0, 1.0, 0.0), p(0.0, 1.0, 1.0), p(0.0, 0.0, 1.0))
                + quad(p(1.0, 0.0, 0.0), p(1.0, 1.0, 0.0), p(1.0, 1.0, 1.0), p(1.0, 0.0, 1.0))
        };
        let scene = |t: f64| -> f64 {
            let v = cube((t, 0.0, 0.0), 1.0)
                + cube((t, 1.0, 0.0), 1.0)
                + cube((t, 2.0, 0.0), 1.0)
                + cube((t, 3.0, 0.0), 1.0)
                + cube((t, 4.0, 0.0), 1.0)
                + cube((t, 5.0, 0.0), 1.0)
                + cube((t, 6.0, 0.0), 1.0)
                + cube((t, 7.0, 0.0), 1.0);
            let e = norm((t, 1.0, 2.0));
            v + e
        };
        let frame = |t: f64| -> f64 { let v = scene(t); let e = norm((t, 1.0, 2.0)); v + e };
        let view = |t: f64| -> f64 { let v = frame(t); let e = norm((t, 1.0, 2.0)); v + e };
        let xs = array::init(4, |i| cast<f64>(i)$);
        #[native] array::fold(xs, 0.0, |acc, t| acc + view(t))
    }"#,
    is(Value::F64(1638.0));
    FuseExpect::Jit
);

run!(
    trait_walk_through_qop_sample_block_and_call_stays_native,
    r#"{
        trait Sum { val sum: fn(self) -> i64 };
        impl Sum for i64 { let sum = |r| r };
        impl<'a: Sum, 'b: Sum> Sum for {a: ['a, null], b: ['b, null]} {
            let sum = |x| Sum::sum(x.a$) + Sum::sum(x.b$)
        };
        let n = 'a: NoError |a: 'a, b: 'a| -> {a: ['a, null], b: ['a, null]} {a, b};
        let t1 = n(1, 1);
        let t2 = n(t1, t1);
        let t3 = n(t2, t2);
        let t4 = n(t3, t3);
        let r_opt = #[native] Sum::sum(n(t4, t4));

        trait S2 { val s2: fn(self) -> i64 };
        impl S2 for i64 { let s2 = |x| x };
        let id = |v| v;
        impl<'a: S2, 'b: S2> S2 for ('a, 'b) {
            let s2 = |x| S2::s2({ let u = 1; id(x.0) }) + S2::s2(id(x.1))
        };
        let p0 = 1;
        let p1 = (p0, p0);
        let p2 = (p1, p1);
        let p3 = (p2, p2);
        let p4 = (p3, p3);
        let r_id = #[native] S2::s2(p4);

        trait S3 { val s3: fn(self) -> i64 };
        impl S3 for i64 { let s3 = |x| x };
        impl<'a: S3, 'b: S3> S3 for ('a, 'b) {
            let s3 = |x| S3::s3(x.0) + S3::s3(x.1)
        };
        let b0 = 1;
        let b1 = (b0, b0);
        let b2 = (b1, b1);
        let b3 = (b2, b2);
        let b4 = (b3, b3);
        let b5 = (b4, b4);
        let b6 = (b5, b5);
        let b7 = (b6, b6);
        let b8 = (b7, b7);
        let b9 = (b8, b8);
        let r_512 = #[native] S3::s3(b9);

        trait S4 { val s4: fn(self) -> i64 throws Any };
        impl S4 for i64 { let s4 = |x| x };
        impl<'a: S4 + NoError, 'b: S4 + NoError> S4 for {a: ['a, Error<`E>], b: ['b, Error<`E>]} {
            let s4 = |x| S4::s4(x.a?) + S4::s4(x.b?)
        };
        let mk = 'a: NoError |a: 'a, b: 'a| -> {a: ['a, Error<`E>], b: ['a, Error<`E>]} {a, b};
        let q1 = mk(1, 1);
        let q2 = mk(q1, q1);
        let q3 = mk(q2, q2);
        let q4 = mk(q3, q3);
        let r_qop = {
            let mut err = 0;
            catch(e) err <- e ~ 1;
            #[native] S4::s4(mk(q4, q4))
        };

        (r_opt, r_id, r_512, r_qop)
    }"#,
    is(Value::from([32i64, 16, 512, 32]));
    FuseExpect::Jit
);

run!(
    trait_walk_through_call_still_caps_non_disjoint_native,
    r#"{
        trait M { val m: fn(self, n: i64) -> i64 };
        impl M for i64 { let m = |x, n| x + n };
        let id = |v| v;
        impl<'a: M, 'b: M> M for ('a, 'b) {
            let m = |x, n| select n { 0 => M::m(id(x.0), 0), _ => M::m(id(x.0), 1) }
        };
        let t0 = 1;
        let t1 = (t0, t0);
        let t2 = (t1, t1);
        let t3 = (t2, t2);
        let t4 = (t3, t3);
        let t5 = (t4, t4);
        let t6 = (t5, t5);
        let t7 = (t6, t6);
        let t8 = (t7, t7);
        let t9 = (t8, t8);
        let t10 = (t9, t9);
        #[native] M::m(t10, 0)
    }"#,
    refused("hit the static re-entry cap");
    FuseExpect::None;
    jit_only
);

// A callback for each arm of a recursion is no nest: its levels count, or the
// build would make every order the arms can follow one another in.
run!(
    reentry_cap_stops_a_recursion_with_a_callback_per_arm,
    r#"{
        let a = |n: i64, g: fn(x: i64) -> i64| -> i64 g(n - 1);
        let rec f = |n: i64, e: fn(x: i64) -> i64| -> i64
            select n {
                0 => e(0),
                1 => a(n, |m| f(m, |x| e(x) + 1)),
                2 => a(n, |m| f(m, |x| e(x) + 2)),
                3 => a(n, |m| f(m, |x| e(x) + 3)),
                4 => a(n, |m| f(m, |x| e(x) + 4)),
                5 => a(n, |m| f(m, |x| e(x) + 5)),
                _ => 0
            };
        let rec g = |n: i64, e: fn(x: i64) -> i64| -> i64
            select n {
                0 => e(0),
                1 => array::fold([n - 1], 0, |s, m| s + g(m, |x| e(x) + 1)),
                2 => array::fold([n - 1], 0, |s, m| s + g(m, |x| e(x) + 2)),
                3 => array::fold([n - 1], 0, |s, m| s + g(m, |x| e(x) + 3)),
                4 => array::fold([n - 1], 0, |s, m| s + g(m, |x| e(x) + 4)),
                5 => array::fold([n - 1], 0, |s, m| s + g(m, |x| e(x) + 5)),
                _ => 0
            };
        f(4, |x| x) * 100 + g(5, |x| x)
    }"#,
    is(Value::I64(1015));
    FuseExpect::Jit
);

run!(
    native_reports_static_reentry_cap_reason,
    r#"{
        let rec f = |n: i64, g: fn(y: i64) -> i64| -> i64 select n {
            0 => g(0),
            _ => f(n - 1, |y| g(y + 1))
        };
        #[native] f(3, |x| x)
    }"#,
    refused("hit the static re-entry cap");
    FuseExpect::None;
    jit_only
);

// Three nested uses of a HOF with many plain helper calls in between stay
// static and fuse under `#[native]` (rev1227-35).
run!(
    reentry_budget_allows_three_nested_uses_with_plain_helpers_native,
    r#"{
        let sum_by = |xs: Array<i64>, f: fn(x: i64) -> i64| -> i64
            array::fold(xs, 0, |acc, x| acc + f(x));
        let sq = |x: i64| -> i64 x * x;
        let clamp = |x: i64| -> i64 select x { x if x > 100 => 100, x => x };
        let grid = |xs: Array<i64>| -> i64 sum_by(xs, |a| sum_by(xs, |b| {
            let p = clamp(sq(a) + sq(b)) + clamp(sq(a) - sq(b)) + clamp(a * b)
                + clamp(sq(a + b)) + clamp(sq(a - b));
            let q = clamp(sq(a) + sq(p)) + clamp(sq(p) - sq(b)) + clamp(p * b)
                + clamp(sq(p + b)) + clamp(sq(p - b));
            let r = clamp(sq(q) + sq(p)) + clamp(sq(p) - sq(q)) + clamp(p * q)
                + clamp(sq(p + q)) + clamp(sq(p - q));
            r + sum_by(xs, |c| clamp(c * p))
        }));
        #[native] grid([1, 2, 3])
    }"#,
    is(Value::I64(-1762727));
    FuseExpect::Jit
);

// Single-turn dynamic mutual recursion deletes unreached depths even when a
// parameter may hold a function (`fn(..)`, `Any`, `Array<Any>`, a struct with
// a function field, or an unbounded `'a`, including when `b` itself is passed
// as an unused `Any` argument) (rev1227-37).
async fn rec_mutual_dynamic_with_fn_or_any_param_deletes_unreached_depth(
    mode: Mode,
) -> Result<()> {
    let cases = [
        r#"{
            let mut b: fn(n: i64, f: fn(x: i64) -> i64) -> i64 = never();
            let a = |n: i64, f: fn(x: i64) -> i64| -> i64
                select n { 0 => 0, _ => f(count(n)) + b(n - 1, f) };
            b <- |m: i64, f: fn(x: i64) -> i64| -> i64
                select m { 0 => 0, _ => f(count(m)) + a(m - 1, f) };
            let t = array::iter(once(b) ~ [2, 0, 2]);
            a(t, |x| x)
        }"#,
        r#"{
            let mut b: fn(n: i64, f: Any) -> i64 = never();
            let a = |n: i64, f: Any| -> i64
                select n { 0 => 0, _ => count(n) + b(n - 1, f) };
            b <- |m: i64, f: Any| -> i64
                select m { 0 => 0, _ => count(m) + a(m - 1, f) };
            let t = array::iter(once(b) ~ [2, 0, 2]);
            a(t, 7)
        }"#,
        r#"{
            let mut b: fn(n: i64, f: Any) -> i64 = never();
            let a = |n: i64, f: Any| -> i64
                select n { 0 => 0, _ => count(n) + b(n - 1, f) };
            b <- |m: i64, f: Any| -> i64
                select m { 0 => 0, _ => count(m) + a(m - 1, f) };
            let t = array::iter(once(b) ~ [2, 0, 2]);
            a(t, b)
        }"#,
        r#"{
            let mk = || {
                let mut b: fn(n: i64, f: Any) -> i64 = never();
                let a = |n: i64, f: Any| -> i64
                    select n { 0 => 0, _ => count(n) + b(n - 1, f) };
                b <- |m: i64, f: Any| -> i64
                    select m { 0 => 0, _ => count(m) + a(m - 1, f) };
                let t = array::iter(once(b) ~ [2, 0, 2]);
                a(t, b)
            };
            mk()
        }"#,
        r#"{
            let mut b: fn(n: i64, f: Array<Any>) -> i64 = never();
            let a = |n: i64, f: Array<Any>| -> i64
                select n { 0 => 0, _ => count(n) + b(n - 1, f) };
            b <- |m: i64, f: Array<Any>| -> i64
                select m { 0 => 0, _ => count(m) + a(m - 1, f) };
            let t = array::iter(once(b) ~ [2, 0, 2]);
            a(t, [1, "x"])
        }"#,
        r#"{
            let mut b: fn(n: i64, f: { g: fn(x: i64) -> i64 }) -> i64 = never();
            let a = |n: i64, f: { g: fn(x: i64) -> i64 }| -> i64
                select n { 0 => 0, _ => (f.g)(count(n)) + b(n - 1, f) };
            b <- |m: i64, f: { g: fn(x: i64) -> i64 }| -> i64
                select m { 0 => 0, _ => (f.g)(count(m)) + a(m - 1, f) };
            let t = array::iter(once(b) ~ [2, 0, 2]);
            a(t, { g: |x| x })
        }"#,
        r#"{
            let mut b: fn(n: i64, f: i64) -> i64 = never();
            let a = |n: i64, f: 'a| -> i64
                select n { 0 => 0, _ => count(n) + b(n - 1, 0) };
            b <- |m: i64, f: i64| -> i64
                select m { 0 => 0, _ => count(m) + a(m - 1, f) };
            let t = array::iter(once(b) ~ [2, 0, 2]);
            a(t, 7)
        }"#,
    ];
    for (idx, code) in cases.iter().enumerate() {
        let (values, _) = run_delta(code, mode).await?;
        assert_eq!(as_i64s(&values), [2, 0, 3], "case {idx} failed in mode {mode:?}");
    }
    Ok(())
}

modes!(rec_mutual_dynamic_with_fn_or_any_param_deletes_unreached_depth);

// The mutual recursion of `b` through every way of naming it, handed `b` itself:
// what the call names says it is a recursion, whatever the arguments hold.
async fn rec_mutual_dynamic_by_another_name_deletes_unreached_depth(
    mode: Mode,
) -> Result<()> {
    let calls = [
        "let h = b; h(n - 1, f)",
        "let h = b; let k = h; k(n - 1, f)",
        "let mut h = b; h(n - 1, f)",
        "let r = {g: b, f}; (r.g)(n - 1, f)",
        "let (h, z) = (b, f); h(n - 1, f)",
        "let r = &b; (*r)(n - 1, f)",
        "let h = select n % 2 { 0 => b, _ => b }; h(n - 1, f)",
        "0; (select n % 2 { 0 => b, _ => b })(n - 1, f)",
        "0; select b { h => h(n - 1, f) }",
        "let h = first(b, f); h(n - 1, f)",
        "0; app(b, n - 1, f)",
        "let h = b; app(|x, y| h(x, y), n - 1, f)",
        "let h = b; array::fold([n - 1], 0, |acc, x| acc + h(x, f))",
    ];
    for call in calls {
        for handed in ["b", "{g: b, k: 1}"] {
            let code = format!(
                r#"{{
                    let mut b: fn(n: i64, f: Any) -> i64 = never();
                    let first = |g: fn(n: i64, f: Any) -> i64, z: Any| g;
                    let app = |g: fn(n: i64, f: Any) -> i64, n: i64, f: Any| -> i64 g(n, f);
                    let a = |n: i64, f: Any| -> i64
                        select n {{ 0 => 0, _ => count(n) + {{ {call} }} }};
                    b <- |m: i64, f: Any| -> i64
                        select m {{ 0 => 0, _ => count(m) + a(m - 1, f) }};
                    let t = array::iter(once(b) ~ [2, 0, 2]);
                    a(t, {handed})
                }}"#
            );
            let (values, _) = run_delta(&code, mode).await?;
            assert_eq!(as_i64s(&values), [2, 0, 3], "{call}, handed {handed}, {mode:?}");
        }
    }
    // two functions, each calling the one it is handed and handing it itself
    let code = r#"{
        type W = fn(n: i64, w: W) -> i64;
        let mut a: W = never();
        let mut b: W = never();
        a <- |n, w| select n { 0 => 0, _ => count(n) + w(n - 1, a) };
        b <- |n, w| select n { 0 => 0, _ => count(n) + w(n - 1, b) };
        let t = array::iter(once((a, b)) ~ [2, 0, 2]);
        a(t, b)
    }"#;
    let (values, _) = run_delta(code, mode).await?;
    assert_eq!(as_i64s(&values), [2, 0, 3], "handed to each other, {mode:?}");
    Ok(())
}

modes!(rec_mutual_dynamic_by_another_name_deletes_unreached_depth);

// A higher-order function that calls another through a function variable, used
// under its own callback: a nested use, so what closes pauses.
async fn nested_hof_over_a_function_variable_pauses_not_deletes(
    mode: Mode,
) -> Result<()> {
    let opened = [
        "h0(true, body, x)",
        "h0(true, |y| body(y), x)",
        "{ let h = h0; let k = body; h(true, k, x) }",
        "{ let mut k = body; k <- body; h0(true, k, x) }",
        "{ let r = {d: body}; h0(true, r.d, x) }",
        "{ let r = &body; h0(true, *r, x) }",
        "{ let k = first(body, leaf); h0(true, k, x) }",
        "{ let k = select x > 100 { true => leaf, false => body }; h0(true, k, x) }",
        "array::fold([x], 0, |a, x| a + h0(true, body, x))",
    ];
    let uses = [
        "h1(true, |x| h1(open, |x| h0(true, leaf, x), x), step)",
        "h0(true, |x| h1(open, |x| h0(true, leaf, x), x), step)",
        "h1(open, |x| h0(true, leaf, x), step)",
        "Draw::draw(P(|x| Draw::draw(P(|x| h0(true, leaf, x)), open, x)), true, step)",
    ];
    for used in uses {
        for arm in opened {
            let code = format!(
                r#"{{
                    type P = Abstract<fn(x: i64) -> i64>;
                    trait Draw {{ val draw: fn(self, show: bool, x: i64) -> i64 }};
                    let leaf = |x: i64| -> i64 count(x);
                    let first = |g: fn(x: i64) -> i64, z: fn(x: i64) -> i64| {{ let q = g; q }};
                    let mut h0: fn(show: bool, body: fn(x: i64) -> i64, x: i64) -> i64 = never();
                    h0 <- |show, body, x| select show {{ true => body(x), false => -1 }};
                    let h1 = |show: bool, body: fn(x: i64) -> i64, x: i64| -> i64
                        select show {{ true => {arm}, false => -1 }};
                    impl Draw for P {{ let draw = |s, show, x| h1(show, s.0, x) }};
                    let step = array::iter(once(h0) ~ [0, 1, 2, 3, 4, 5]);
                    let open = select step {{ 2 | 3 => false, _ => true }};
                    {used}
                }}"#
            );
            let (values, _) = run_delta(&code, mode).await?;
            assert_eq!(
                as_i64s(&values),
                [1, 2, -1, -1, 3, 4],
                "{used} of {arm}, {mode:?}"
            );
        }
    }
    Ok(())
}

modes!(nested_hof_over_a_function_variable_pauses_not_deletes);

// A recursion entered from a function handed to one of its own functions: the
// calls that led to it are not its depths, and closing them pauses.
async fn rec_under_its_own_callback_leaves_the_caller_paused(mode: Mode) -> Result<()> {
    let cases: [(&str, &[i64]); 2] = [
        (
            r#"{
                let mut k: fn(n: i64, body: fn(x: i64) -> i64, x: i64) -> i64 = never();
                let mut f: fn(n: i64) -> i64 = never();
                f <- |n| k(n - 1, |x| x, n);
                k <- |n, body, x| select n { 99 => body(x), 0 => 0, 98 => -1, _ => f(n) };
                let step = array::iter(once((k, f)) ~ [0, 1, 2, 3, 4, 5]);
                let sel = select step { 2 | 3 => 98, _ => 99 };
                k(sel, |x| count(x) + f(x ~ 5), step)
            }"#,
            &[1, 2, -1, -1, 3, 4],
        ),
        (
            r#"{
                let mut h0: fn(show: bool, body: fn(x: i64) -> i64, x: i64) -> i64 = never();
                h0 <- |show, body, x| select show { true => body(x), false => -1 };
                let mut f: fn(n: i64, e: i64) -> i64 = never();
                f <- |n, e| count(e)
                    + (select n { 0 => 0, _ => h0(true, |x| f(x, e), n - 1) });
                let step = array::iter(once((h0, f)) ~ [0, 1, 2, 3, 4, 5]);
                let open = select step { 2 | 3 => false, _ => true };
                h0(open, |x| f(2, x), step)
            }"#,
            &[3, 6, -1, -1, 9, 12],
        ),
    ];
    for (code, expected) in cases {
        let (values, _) = run_delta(code, mode).await?;
        assert_eq!(as_i64s(&values), expected, "{code} {mode:?}");
    }
    Ok(())
}

modes!(rec_under_its_own_callback_leaves_the_caller_paused);

// A callee that is the text's own function or an argument's row is judged by
// what each holds now: the row's while `own` holds another, a recursion once
// `own` is written the same function, or a reference comes to lead to it.
async fn rec_or_handed_is_judged_again_when_a_value_changes(mode: Mode) -> Result<()> {
    let never: &[i64] = &[1, 2, -1, 3, 4, 5, -1, 6, 7];
    let at_3: &[i64] = &[1, 2, -1, 3, 4, 5, -1, 1, 2];
    for callee in ["own", "*by.act", "*place.act"] {
        for (written_at, expected) in [("99", never), ("3", at_3)] {
            let code = format!(
                r#"{{
                    type F = fn(x: i64) -> i64;
                    let leaf = |x: i64| -> i64 count(x);
                    let mut own: F = leaf;
                    let by = {{act: &own}};
                    let near = {{f: leaf}};
                    let mut far: {{f: F}} = {{f: leaf}};
                    let mut at_far = false;
                    let target = select at_far {{ false => &near, true => &far }};
                    let place = once({{act: &(*target).f}});
                    let mut show: fn(open: bool, rows: Array<{{act: F}}>, x: i64) -> i64 =
                        never();
                    show <- |open, rows, x| select open {{
                        true => {{
                            let f = select x > 100 {{ true => {callee}, false => rows[0]$.act }};
                            f(x)
                        }},
                        false => -1
                    }};
                    let step = array::iter(once(show) ~ [0, 1, 2, 3, 4, 5, 6, 7, 8]);
                    let open = select step {{ 2 | 6 => false, _ => true }};
                    let inner = |x: i64| -> i64 show(true, [{{act: leaf}}], x);
                    far <- once(show) ~ {{f: inner}};
                    let written = select step {{ s@ {written_at} => s, _ => never() }};
                    own <- written ~ inner;
                    at_far <- written ~ true;
                    show(open, [{{act: inner}}], step)
                }}"#
            );
            let (values, _) = run_delta(&code, mode).await?;
            assert_eq!(
                as_i64s(&values),
                expected,
                "{callee} written at {written_at}, {mode:?}"
            );
        }
    }
    Ok(())
}

modes!(rec_or_handed_is_judged_again_when_a_value_changes);

async fn escaped_hof_from_deleted_slot_pauses_not_deletes(mode: Mode) -> Result<()> {
    let code = r#"{
        type F = fn(x: i64) -> i64;
        type H = fn(show: bool, body: F, x: i64) -> i64;
        let leaf: F = |x| count(x);
        let mut xs = [0];
        let hs = array::map(xs, |_| {
            let h: H = |show, body, x| select show { true => body(x), false => -1 };
            h
        });
        let saved = once(hs);
        xs <- saved ~ [];
        let gone = select array::len(xs) { 0 => xs ~ saved, _ => never() };
        let mut h: H = never();
        h <- gone[0]$;
        let step = array::iter(once(h) ~ [0, 1, 2, 3, 4, 5, 6, 7]);
        let open = select step { 2 | 3 => false, _ => true };
        h(open, |x| h(true, leaf, x), step)
    }"#;
    let (values, _) = run_delta(code, mode).await?;
    assert_eq!(as_i64s(&values), [1, 2, -1, -1, 3, 4, 5, 6], "{mode:?}");
    Ok(())
}

modes!(escaped_hof_from_deleted_slot_pauses_not_deletes);

async fn nested_hof_via_connect_deref_seq_step_and_catch_pauses_not_deletes(
    mode: Mode,
) -> Result<()> {
    let deref_cases = [
        r#"{
            type F = fn(x: i64) -> i64;
            let leaf: F = |x| count(x);
            let mut h0: fn(show: bool, body: F, x: i64) -> i64 = never();
            h0 <- |show, body, x| select show {
                true => {
                    let mut f: [F, null] = null;
                    let r = &mut f;
                    *r <- once(x) ~ body;
                    f$(x)
                },
                false => -1
            };
            let step = array::iter(once(h0) ~ [0, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10]);
            let open = select step { 5 | 6 => false, _ => true };
            h0(open, |x| h0(true, leaf, x), step)
        }"#,
        r#"{
            type F = fn(x: i64) -> i64;
            let leaf: F = |x| count(x);
            let set = |p: &mut [F, null], v: F| *p <- v;
            let mut h0: fn(show: bool, body: F, x: i64) -> i64 = never();
            h0 <- |show, body, x| select show {
                true => {
                    let mut f: [F, null] = null;
                    set(&mut f, once(x) ~ body);
                    f$(x)
                },
                false => -1
            };
            let step = array::iter(once(h0) ~ [0, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10]);
            let open = select step { 5 | 6 => false, _ => true };
            h0(open, |x| h0(true, leaf, x), step)
        }"#,
    ];
    for (idx, code) in deref_cases.iter().enumerate() {
        let (values, _) = run_delta(code, mode).await?;
        assert_eq!(
            as_i64s(&values),
            [1, 2, 3, -1, -1, 4, 5, 6, 7],
            "deref case {idx} failed in {mode:?}"
        );
    }

    let step_and_catch_cases: [(&str, &[i64]); 5] = [
        (
            r#"{
                type F = fn(x: i64) -> i64;
                let leaf: F = |x| count(x);
                let mut h0: fn(show: bool, body: F, x: i64) -> i64 = never();
                h0 <- |show, body, x| {
                    let mut f: [F, null] = null;
                    seq once(x) {
                        let g = body;
                        f <- g;
                        null
                    };
                    select show { true => f$(x), false => -1 }
                };
                let step = array::iter(once(h0) ~ [0, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11]);
                let open = select step { 6 | 7 => false, _ => true };
                h0(open, |x| h0(true, leaf, x), step)
            }"#,
            &[1, 2, -1, -1, 3, 4, 5, 6],
        ),
        (
            r#"{
                type F = fn(x: i64) -> i64;
                let leaf: F = |x| count(x);
                let mut h0: fn(show: bool, body: F, x: i64) -> i64 = never();
                h0 <- |show, body, x| {
                    let mut f: [F, null] = null;
                    seq once(x) {
                        select body {
                            g => { f <- g; null }
                        }
                    };
                    select show { true => f$(x), false => -1 }
                };
                let step = array::iter(once(h0) ~ [0, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11]);
                let open = select step { 6 | 7 => false, _ => true };
                h0(open, |x| h0(true, leaf, x), step)
            }"#,
            &[1, 2, -1, -1, 3, 4, 5, 6],
        ),
        (
            r#"{
                type F = fn(x: i64) -> i64;
                let leaf: F = |x| count(x);
                let mut h0: fn(show: bool, body: F, x: i64) -> i64 = never();
                h0 <- |show, body, x| {
                    let mut f: [F, null] = null;
                    seqq once(x) {
                        let g = body;
                        f <- g;
                        null
                    };
                    select show { true => f$(x), false => -1 }
                };
                let step = array::iter(
                    once(h0) ~ [0, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14],
                );
                let open = select step { 8 | 9 => false, _ => true };
                h0(open, |x| h0(true, leaf, x), step)
            }"#,
            &[1, 2, -1, -1, 3, 4, 5, 6, 7],
        ),
        (
            r#"{
                type F = fn(x: i64) -> i64;
                let leaf: F = |x| count(x);
                let mut h0: fn(show: bool, body: F, x: i64) -> i64 = never();
                h0 <- |show, body, x| {
                    let mut f: [F, null] = null;
                    catch(e) f <- e.0.error;
                    error(once(x) ~ body)?;
                    select show { true => f$(x), false => -1 }
                };
                let step = array::iter(once(h0) ~ [0, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10]);
                let open = select step { 5 | 6 => false, _ => true };
                h0(open, |x| h0(true, leaf, x), step)
            }"#,
            &[1, 2, 3, -1, -1, 4, 5, 6, 7],
        ),
        (
            r#"{
                type F = fn(x: i64) -> i64;
                let leaf: F = |x| count(x);
                let mut h0: fn(show: bool, body: F, x: i64) -> i64 = never();
                h0 <- |show, body, x| {
                    let mut f: [F, null] = null;
                    seq once(x) {
                        try {
                            error(body)?;
                            null
                        } with(e) {
                            f <- e.0.error;
                            null
                        }
                    };
                    select show { true => f$(x), false => -1 }
                };
                let step = array::iter(
                    once(h0) ~ [0, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16],
                );
                let open = select step { 10 | 11 => false, _ => true };
                h0(open, |x| h0(true, leaf, x), step)
            }"#,
            &[1, 2, 3, 4, -1, -1, 5, 6, 7, 8, 9],
        ),
    ];
    for (idx, (code, expected)) in step_and_catch_cases.iter().enumerate() {
        let (values, _) = run_delta(code, mode).await?;
        assert_eq!(as_i64s(&values), *expected, "case {idx} failed in {mode:?}");
    }

    // Recursive calls routed through `&mut` still classify as recursion and
    // delete unreached depths on shrink.
    let rec_deref = r#"{
        type G = fn(n: i64, f: Any) -> i64;
        let mut b: G = never();
        let a = |n: i64, f: Any| -> i64 select n {
            0 => 0,
            _ => {
                let mut g: [G, null] = null;
                let r = &mut g;
                *r <- once(n) ~ b;
                count(n) + g$(n - 1, f)
            }
        };
        b <- |m: i64, f: Any| -> i64 select m { 0 => 0, _ => count(m) + a(m - 1, f) };
        let t = array::iter(once(b) ~ [2, 2, 0, 2, 2]);
        a(t, b)
    }"#;
    let (values, _) = run_delta(rec_deref, mode).await?;
    assert_eq!(as_i64s(&values), [3, 0, 4, 6], "rec_deref failed in {mode:?}");
    Ok(())
}

modes!(nested_hof_via_connect_deref_seq_step_and_catch_pauses_not_deletes);

async fn rec_through_omitted_labeled_default_deletes_unreached_depth(
    mode: Mode,
) -> Result<()> {
    let omitted = r#"{
        let mut step_fn: fn(x: i64) -> i64 = never();
        let mut show = |#cb = step_fn, n: i64, x: i64| -> i64 select n {
            0 => count(x),
            _ => cb(x)
        };
        step_fn <- |x| show(0, x);
        let step = array::iter(once(step_fn) ~ [0, 1, 2, 3, 4]);
        let n = select step { 2 => 0, _ => 1 };
        show(n, step)
    }"#;
    let (values, _) = run_delta(omitted, mode).await?;
    assert_eq!(as_i64s(&values), [1, 2, 1, 1, 2], "omitted default {mode:?}");

    let passed = r#"{
        let mut step_fn: fn(x: i64) -> i64 = never();
        let mut show = |#cb = step_fn, n: i64, x: i64| -> i64 select n {
            0 => count(x),
            _ => cb(x)
        };
        let leaf = |x: i64| -> i64 count(x);
        step_fn <- leaf;
        let inner = |x: i64| -> i64 show(0, x);
        let step = array::iter(once(step_fn) ~ [0, 1, 2, 3, 4]);
        let n = select step { 2 => 0, _ => 1 };
        show(#cb: inner, n, step)
    }"#;
    let (values, _) = run_delta(passed, mode).await?;
    assert_eq!(as_i64s(&values), [1, 2, 1, 3, 4], "passed callback {mode:?}");
    Ok(())
}

modes!(rec_through_omitted_labeled_default_deletes_unreached_depth);

async fn rec_or_handed_through_closure_captured_mut_deletes_after_write(
    mode: Mode,
) -> Result<()> {
    let never_written: &[i64] = &[1, 2, -1, 3, 4, 5, -1, 6, 7];
    let at_3: &[i64] = &[1, 2, -1, 3, 4, 5, -1, 1, 2];
    for (written_at, expected) in [("99", never_written), ("3", at_3)] {
        let code = format!(
            r#"{{
                type F = fn(x: i64) -> i64;
                let leaf: F = |x| count(x);
                let (pick, set_own) = {{
                    let mut own: F = leaf;
                    (|| own, |f: F| own <- f)
                }};
                let mut show: fn(open: bool, rows: Array<{{act: F}}>, x: i64) -> i64 =
                    never();
                show <- |open, rows, x| select open {{
                    true => {{
                        let f = select x > 100 {{ true => pick(), false => rows[0]$.act }};
                        f(x)
                    }},
                    false => -1
                }};
                let step = array::iter(once(show) ~ [0, 1, 2, 3, 4, 5, 6, 7, 8]);
                let open = select step {{ 2 | 6 => false, _ => true }};
                let inner: F = |x| show(true, [{{act: leaf}}], x);
                let written = select step {{ s@ {written_at} => s, _ => never() }};
                set_own(written ~ inner);
                show(open, [{{act: inner}}], step)
            }}"#
        );
        let (values, _) = run_delta(&code, mode).await?;
        assert_eq!(
            as_i64s(&values),
            expected,
            "written_at={written_at} failed in {mode:?}"
        );
    }
    Ok(())
}

modes!(rec_or_handed_through_closure_captured_mut_deletes_after_write);

async fn nested_callback_with_wrapper_preserves_state(mode: Mode) -> Result<()> {
    let cases = [
        // Direct wrapper beside callback.
        r#"{
            let panel = |open: bool, body: fn(x: i64) -> i64, x: i64| -> i64 {
                let traced = |x: i64| -> i64 body(x) + 1000;
                let run = select x < 0 { true => traced, false => body };
                select open { true => run(x), false => -1 }
            };
            let step = array::iter([0, 1, 2, 3, 4, 5]);
            let open = select step { 2 | 3 => false, _ => true };
            panel(open, |x| panel(true, |x| count(x), x), step)
        }"#,
        // Wrapper in an array.
        r#"{
            let panel = |open: bool, body: fn(x: i64) -> i64, x: i64| -> i64 {
                let traced = |x: i64| -> i64 body(x) + 1000;
                let fs = [traced, body];
                let idx = select x < 0 { true => 0, false => 1 };
                select open { true => (fs[idx]$)(x), false => -1 }
            };
            let step = array::iter([0, 1, 2, 3, 4, 5]);
            let open = select step { 2 | 3 => false, _ => true };
            panel(open, |x| panel(true, |x| count(x), x), step)
        }"#,
        // Wrapper in a struct.
        r#"{
            let panel = |open: bool, body: fn(x: i64) -> i64, x: i64| -> i64 {
                let traced = |x: i64| -> i64 body(x) + 1000;
                let s = { t: traced, b: body };
                let run = select x < 0 { true => s.t, false => s.b };
                select open { true => run(x), false => -1 }
            };
            let step = array::iter([0, 1, 2, 3, 4, 5]);
            let open = select step { 2 | 3 => false, _ => true };
            panel(open, |x| panel(true, |x| count(x), x), step)
        }"#,
        // Wrapper in a `let mut`.
        r#"{
            let panel = |open: bool, body: fn(x: i64) -> i64, x: i64| -> i64 {
                let traced = |x: i64| -> i64 body(x) + 1000;
                let mut f = body;
                f <- select x < 0 { true => traced, false => never() };
                select open { true => f(x), false => -1 }
            };
            let step = array::iter([0, 1, 2, 3, 4, 5]);
            let open = select step { 2 | 3 => false, _ => true };
            panel(open, |x| panel(true, |x| count(x), x), step)
        }"#,
        // Wrapper returned by a picker closure.
        r#"{
            let panel = |open: bool, body: fn(x: i64) -> i64, x: i64| -> i64 {
                let traced = |x: i64| -> i64 body(x) + 1000;
                let pick = |b: bool| select b { true => traced, false => body };
                select open { true => pick(x < 0)(x), false => -1 }
            };
            let step = array::iter([0, 1, 2, 3, 4, 5]);
            let open = select step { 2 | 3 => false, _ => true };
            panel(open, |x| panel(true, |x| count(x), x), step)
        }"#,
        // Wrapper returned by a 2-level curried picker bound to a `let`.
        r#"{
            let panel = |open: bool, body: fn(x: i64) -> i64, x: i64| -> i64 {
                let traced = |x: i64| -> i64 body(x) + 1000;
                let p1 = || traced;
                let p2 = || p1;
                let run = select x < 0 { true => p2()(), false => body };
                select open { true => run(x), false => -1 }
            };
            let step = array::iter([0, 1, 2, 3, 4, 5]);
            let open = select step { 2 | 3 => false, _ => true };
            panel(open, |x| panel(true, |x| count(x), x), step)
        }"#,
    ];
    for (idx, code) in cases.iter().enumerate() {
        let (values, _) = run_delta(code, mode).await?;
        assert_eq!(
            as_i64s(&values),
            [1, 2, -1, -1, 3, 4],
            "wrapper case {idx} failed in {mode:?}"
        );
    }
    Ok(())
}

modes!(nested_callback_with_wrapper_preserves_state);

async fn nested_callback_through_getter_and_setter_closures_preserves_state(
    mode: Mode,
) -> Result<()> {
    let getter_cases = [
        r#"{
            let panel = |open: bool, body: fn(x: i64) -> i64, x: i64| -> i64 {
                let get = || body;
                select open { true => get()(x), false => -1 }
            };
            let step = array::iter([0, 1, 2, 3, 4, 5]);
            let open = select step { 2 | 3 => false, _ => true };
            panel(open, |x| panel(true, |x| count(x), x), step)
        }"#,
        r#"{
            let panel = |open: bool, body: fn(x: i64) -> i64, x: i64| -> i64 {
                let get = || body;
                let f = get();
                select open { true => f(x), false => -1 }
            };
            let step = array::iter([0, 1, 2, 3, 4, 5]);
            let open = select step { 2 | 3 => false, _ => true };
            panel(open, |x| panel(true, |x| count(x), x), step)
        }"#,
        r#"{
            let panel = |open: bool, body: fn(x: i64) -> i64, x: i64| -> i64 {
                let get = || body;
                let f = get;
                select open { true => f()(x), false => -1 }
            };
            let step = array::iter([0, 1, 2, 3, 4, 5]);
            let open = select step { 2 | 3 => false, _ => true };
            panel(open, |x| panel(true, |x| count(x), x), step)
        }"#,
        r#"{
            let panel = |open: bool, body: fn(x: i64) -> i64, x: i64| -> i64 {
                let get1 = || body;
                let get2 = || get1;
                select open { true => get2()()(x), false => -1 }
            };
            let step = array::iter([0, 1, 2, 3, 4, 5]);
            let open = select step { 2 | 3 => false, _ => true };
            panel(open, |x| panel(true, |x| count(x), x), step)
        }"#,
        r#"{
            let panel = |open: bool, body: fn(x: i64) -> i64, x: i64| -> i64 {
                let get1 = || body;
                let get2 = || get1();
                select open { true => get2()(x), false => -1 }
            };
            let step = array::iter([0, 1, 2, 3, 4, 5]);
            let open = select step { 2 | 3 => false, _ => true };
            panel(open, |x| panel(true, |x| count(x), x), step)
        }"#,
        r#"{
            let panel = |open: bool, body: fn(x: i64) -> i64, x: i64| -> i64 {
                let get1 = || body;
                let get2 = || get1;
                let f = get2()();
                select open { true => f(x), false => -1 }
            };
            let step = array::iter([0, 1, 2, 3, 4, 5]);
            let open = select step { 2 | 3 => false, _ => true };
            panel(open, |x| panel(true, |x| count(x), x), step)
        }"#,
        r#"{
            let panel = |open: bool, body: fn(x: i64) -> i64, x: i64| -> i64 {
                let get1 = || body;
                let get2 = || get1;
                let h = || get2()();
                select open { true => h()(x), false => -1 }
            };
            let step = array::iter([0, 1, 2, 3, 4, 5]);
            let open = select step { 2 | 3 => false, _ => true };
            panel(open, |x| panel(true, |x| count(x), x), step)
        }"#,
        r#"{
            let panel = |open: bool, body: fn(x: i64) -> i64, x: i64| -> i64 {
                let get1 = || body;
                let get2 = || get1;
                let h = || { let f = get2(); f() };
                select open { true => h()(x), false => -1 }
            };
            let step = array::iter([0, 1, 2, 3, 4, 5]);
            let open = select step { 2 | 3 => false, _ => true };
            panel(open, |x| panel(true, |x| count(x), x), step)
        }"#,
        r#"{
            let panel = |open: bool, body: fn(x: i64) -> i64, x: i64| -> i64 {
                let call = |f: fn() -> fn(x: i64) -> i64| f();
                select open { true => call(|| body)(x), false => -1 }
            };
            let step = array::iter([0, 1, 2, 3, 4, 5]);
            let open = select step { 2 | 3 => false, _ => true };
            panel(open, |x| panel(true, |x| count(x), x), step)
        }"#,
        r#"{
            let panel = |open: bool, body: fn(x: i64) -> i64, x: i64| -> i64 {
                let thunk = || body;
                let call = |f: fn() -> fn(x: i64) -> i64| f();
                select open { true => call(thunk)(x), false => -1 }
            };
            let step = array::iter([0, 1, 2, 3, 4, 5]);
            let open = select step { 2 | 3 => false, _ => true };
            panel(open, |x| panel(true, |x| count(x), x), step)
        }"#,
        r#"{
            let panel = |open: bool, body: fn(x: i64) -> i64, x: i64| -> i64 {
                let run = select (|| body, 1) { (f, _) => f() };
                select open { true => run(x), false => -1 }
            };
            let step = array::iter([0, 1, 2, 3, 4, 5]);
            let open = select step { 2 | 3 => false, _ => true };
            panel(open, |x| panel(true, |x| count(x), x), step)
        }"#,
        r#"{
            let panel = |open: bool, body: fn(x: i64) -> i64, x: i64| -> i64
                select open {
                    true => (select (|| body, 1) { (f, _) => f() })(x),
                    false => -1
                };
            let step = array::iter([0, 1, 2, 3, 4, 5]);
            let open = select step { 2 | 3 => false, _ => true };
            panel(open, |x| panel(true, |x| count(x), x), step)
        }"#,
        r#"{
            let panel = |open: bool, body: fn(x: i64) -> i64, x: i64| -> i64 {
                let run = fresh once(x) { body };
                select open { true => run(x), false => -1 }
            };
            let step = array::iter([0, 1, 2, 3, 4, 5]);
            let open = select step { 2 | 3 => false, _ => true };
            panel(open, |x| panel(true, |x| count(x), x), step)
        }"#,
        r#"{
            let panel = |open: bool, body: fn(x: i64) -> i64, x: i64| -> i64 {
                let view = fresh once(x) { {f: body, k: 1} };
                select open { true => view.f(x), false => -1 }
            };
            let step = array::iter([0, 1, 2, 3, 4, 5]);
            let open = select step { 2 | 3 => false, _ => true };
            panel(open, |x| panel(true, |x| count(x), x), step)
        }"#,
        r#"{
            let panel = |open: bool, body: fn(x: i64) -> i64, x: i64| -> i64
                select open { true => (fresh once(x) { body })(x), false => -1 };
            let step = array::iter([0, 1, 2, 3, 4, 5]);
            let open = select step { 2 | 3 => false, _ => true };
            panel(open, |x| panel(true, |x| count(x), x), step)
        }"#,
    ];
    for (idx, code) in getter_cases.iter().enumerate() {
        let (values, _) = run_delta(code, mode).await?;
        assert_eq!(
            as_i64s(&values),
            [1, 2, -1, -1, 3, 4],
            "getter case {idx} failed in {mode:?}"
        );
    }

    let setter_cases = [
        r#"{
            type F = fn(x: i64) -> i64;
            let panel = |open: bool, body: F, x: i64| -> i64 {
                let mut g: [F, null] = null;
                let put = |f: F| g <- f;
                put(once(x) ~ body);
                select open { true => g$(x), false => -1 }
            };
            let step = array::iter([0, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15]);
            let open = select step { 9 | 10 => false, _ => true };
            panel(open, |x| panel(true, |x| count(x), x), step)
        }"#,
        r#"{
            type F = fn(x: i64) -> i64;
            let panel = |open: bool, body: F, x: i64| -> i64 {
                let mut g: [F, null] = null;
                let put = |h: fn() -> F| g <- h();
                put(once(x) ~ (|| body));
                select open { true => g$(x), false => -1 }
            };
            let step = array::iter([0, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15]);
            let open = select step { 9 | 10 => false, _ => true };
            panel(open, |x| panel(true, |x| count(x), x), step)
        }"#,
    ];
    for (idx, setter) in setter_cases.iter().enumerate() {
        let (values, _) = run_delta(setter, mode).await?;
        assert_eq!(
            as_i64s(&values),
            [1, 2, 3, 4, 5, 6, 7, -1, -1, 8, 9, 10, 11, 12],
            "setter closure case {idx} failed in {mode:?}"
        );
    }
    Ok(())
}

modes!(nested_callback_through_getter_and_setter_closures_preserves_state);

async fn rec_or_handed_through_curried_getter_deletes_after_write(
    mode: Mode,
) -> Result<()> {
    let cases = [
        r#"{
            type F = fn(x: i64) -> i64;
            let step = array::iter([0, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15]);
            let open = select step { 9 | 10 => false, _ => true };
            let mut own_slot: F = |x| x;
            let g_own1 = || own_slot;
            let mk_own = || g_own1;
            let h_own = |open: bool, body: F, x: i64| -> i64 {
                let f = select x < 0 { true => mk_own()(), false => body };
                select open { true => f(x), false => -1 }
            };
            let inner_own = |x: i64| -> i64 h_own(true, |y| count(y), x);
            own_slot <- select step { 3 => inner_own, _ => never() };
            h_own(open, inner_own, step)
        }"#,
        r#"{
            type F = fn(x: i64) -> i64;
            let step = array::iter([0, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15]);
            let open = select step { 9 | 10 => false, _ => true };
            let mut own_slot: F = |x| x;
            let g_own1 = || own_slot;
            let mk_own = || g_own1;
            let wrap = || mk_own()();
            let h_own = |open: bool, body: F, x: i64| -> i64 {
                let f = select x < 0 { true => wrap(), false => body };
                select open { true => f(x), false => -1 }
            };
            let inner_own = |x: i64| -> i64 h_own(true, |y| count(y), x);
            own_slot <- select step { 3 => inner_own, _ => never() };
            h_own(open, inner_own, step)
        }"#,
        r#"{
            type F = fn(x: i64) -> i64;
            let step = array::iter([0, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15]);
            let open = select step { 9 | 10 => false, _ => true };
            let mut own: F = |x| x;
            let g = (|| own, 1);
            let get = || select g { (h, _) => h() };
            let h = |open: bool, body: F, x: i64| -> i64 {
                let f = select x < 0 { true => get(), false => body };
                select open { true => f(x), false => -1 }
            };
            let inner = |x: i64| -> i64 h(true, |y| count(y), x);
            own <- select step { 3 => inner, _ => never() };
            h(open, inner, step)
        }"#,
        r#"{
            type F = fn(x: i64) -> i64;
            let step = array::iter([0, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15]);
            let open = select step { 9 | 10 => false, _ => true };
            let mut own: F = |x| x;
            let tabs = [|| own];
            let view = || array::fold(tabs, |x: i64| x, |acc, t| t());
            let h = |open: bool, body: F, x: i64| -> i64 {
                let f = select x < 0 { true => view(), false => body };
                select open { true => f(x), false => -1 }
            };
            let inner = |x: i64| -> i64 h(true, |y| count(y), x);
            own <- select step { 3 => inner, _ => never() };
            h(open, inner, step)
        }"#,
        r#"{
            type F = fn(x: i64) -> i64;
            let step = array::iter([0, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15]);
            let open = select step { 9 | 10 => false, _ => true };
            let mut own: F = |x| x;
            let get = || || own;
            let call = |f: fn() -> fn() -> F| f()();
            let h = |open: bool, body: F, x: i64| -> i64 {
                let f = select x < 0 { true => call(get), false => body };
                select open { true => f(x), false => -1 }
            };
            let inner = |x: i64| -> i64 h(true, |y| count(y), x);
            own <- select step { 3 => inner, _ => never() };
            h(open, inner, step)
        }"#,
        r#"{
            type F = fn(x: i64) -> i64;
            let step = array::iter([0, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15]);
            let open = select step { 9 | 10 => false, _ => true };
            let mut own: F = |x| x;
            let h = |open: bool, body: F, x: i64| -> i64 {
                let f = select x < 0 { true => fresh once(x) { own }, false => body };
                select open { true => f(x), false => -1 }
            };
            let inner = |x: i64| -> i64 h(true, |y| count(y), x);
            own <- select step { 3 => inner, _ => never() };
            h(open, inner, step)
        }"#,
    ];
    for (idx, code) in cases.iter().enumerate() {
        let (values, _) = run_delta(code, mode).await?;
        assert_eq!(
            as_i64s(&values),
            [1, 2, 3, 4, 5, 6, 7, 8, 9, -1, -1, 1, 2, 3, 4, 5],
            "curried getter own case {idx} failed in {mode:?}"
        );
    }
    Ok(())
}

modes!(rec_or_handed_through_curried_getter_deletes_after_write);

async fn nested_callback_three_deep_map_and_deref_engines_agree(
    mode: Mode,
) -> Result<()> {
    let cases = [
        r#"{
            let panel = |open: bool, body: fn(x: i64) -> i64, x: i64| -> i64 {
                let runs = array::map([0], |i| body);
                let mut run: [fn(x: i64) -> i64, null] = null;
                array::map([&mut run], |r| *r <- once(x) ~ runs[0]$);
                let get = || run$;
                select open { true => get()(x), false => -1 }
            };
            let step = array::iter([0, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15]);
            let open = select step { 7 | 8 | 12 => false, _ => true };
            let open2 = select step { 10 | 11 => false, _ => true };
            panel(open, |x| panel(open2, |x| panel(true, |x| count(x), x), x), step)
        }"#,
        r#"{
            let panel = |open: bool, body: fn(x: i64) -> i64, x: i64| -> i64 {
                let b = body;
                let runs = array::map([0], |i| b);
                let mut run: [fn(x: i64) -> i64, null] = null;
                array::map([&mut run], |r| *r <- once(x) ~ runs[0]$);
                let get = || run$;
                select open { true => get()(x), false => -1 }
            };
            let step = array::iter([0, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15]);
            let open = select step { 7 | 8 | 12 => false, _ => true };
            let open2 = select step { 10 | 11 => false, _ => true };
            panel(open, |x| panel(open2, |x| panel(true, |x| count(x), x), x), step)
        }"#,
    ];
    for (idx, code) in cases.iter().enumerate() {
        let (values, _) = run_delta(code, mode).await?;
        assert_eq!(
            as_i64s(&values),
            [1, 2, 3, 4, -1, -1, 5, -1, -1, -1, 6, 7, 8],
            "3-deep map+deref case {idx} failed in {mode:?}"
        );
    }
    Ok(())
}

modes!(nested_callback_three_deep_map_and_deref_engines_agree);

// Nested HOF calls where the callback arrives inside a struct, behind a `&`
// reference, or invoked through a nested closure pause and resume rather than
// deleting state.
async fn nested_hof_struct_and_ref_callbacks_pause_not_delete(mode: Mode) -> Result<()> {
    let cases = [
        r#"{
            let step = array::iter([0, 1, 2, 3, 4, 5]);
            let render_box = |show: bool, w: { draw: fn() -> i64 }| -> i64
                select show { true => (w.draw)(), false => -1 };
            let b = select step { 3 => false, _ => true };
            let leaf = || count(step);
            let mid = || render_box(true, { draw: leaf });
            let boxes = [{ draw: mid }];
            render_box(b, boxes[0]$)
        }"#,
        r#"{
            let step = array::iter([0, 1, 2, 3, 4, 5]);
            let panel = |show: bool, body: fn() -> i64| -> i64 {
                let run = || body();
                select show { true => run(), false => -1 }
            };
            let b = select step { 3 => false, _ => true };
            let leaf = || count(step);
            let mid = || panel(true, leaf);
            let pages = [{ body: mid }];
            panel(b, pages[0]$.body)
        }"#,
        r#"{
            let step = array::iter([0, 1, 2, 3, 4, 5]);
            let panel = |show: bool, r: &fn() -> i64| -> i64
                select show { true => (*r)(), false => -1 };
            let b = select step { 3 => false, _ => true };
            let leaf = || count(step);
            let lr = &leaf;
            let mid = || panel(true, lr);
            let mr = &mid;
            let refs = [mr];
            panel(b, refs[0]$)
        }"#,
    ];
    for (idx, code) in cases.iter().enumerate() {
        let (values, _) = run_delta(code, mode).await?;
        assert_eq!(
            as_i64s(&values),
            [1, 2, 3, -1, 4, 5],
            "case {idx} failed in mode {mode:?}"
        );
    }
    Ok(())
}

modes!(nested_hof_struct_and_ref_callbacks_pause_not_delete);

// A pure recursion's depth swinging 10, 5, 10, .. for 250 cycles: each
// shrink deletes the depths below it, each deep cycle enters them afresh,
// and every cycle answers its own sum.
async fn rec_pure_depth_swing_answers_each_cycle(mode: Mode) -> Result<()> {
    let code = r#"{
        let t = array::iter(array::init(250, |i| 10 - i % 2 * 5));
        let rec f = |n: i64| -> i64 select n { 0 => 0, _ => n + f(n - 1) };
        f(t)
    }"#;
    let (values, _) = run_delta(code, mode).await?;
    let expected: Vec<i64> = (0..250).map(|i| if i % 2 == 0 { 55 } else { 15 }).collect();
    assert_eq!(as_i64s(&values), expected);
    Ok(())
}

modes!(rec_pure_depth_swing_answers_each_cycle);

// A depth entered again after a shrink reads its capture as it stands:
// the capture is written once, while depths 2 and 3 do not exist, and the
// depths regrown a cycle after the write read 200 with nothing firing it.
async fn rec_regrown_depth_reads_its_capture_as_it_stands(mode: Mode) -> Result<()> {
    let code = r#"{
        let t = array::iter([3, 1, 1, 3]);
        let mut base = 100;
        base <- once(select t {1 => 200, _ => never()});
        let rec f = |n: i64| -> i64 select n { 0 => base, _ => n + f(n - 1) };
        f(t)
    }"#;
    let (values, _) = run_delta(code, mode).await?;
    assert_eq!(as_i64s(&values), [106, 101, 201, 206]);
    Ok(())
}

modes!(rec_regrown_depth_reads_its_capture_as_it_stands);

const LINEAR: &str = "let rec f = |n: i64| -> i64 select n { 0 => 0, _ => n + f(n - 1) }";
const FIB: &str =
    "let rec f = |n: i64| -> i64 select n { n if n < 2 => n, n => f(n - 1) + f(n - 2) }";

fn linear(n: i64) -> i64 {
    n * (n + 1) / 2
}

fn fib(n: i64) -> i64 {
    if n < 2 { n } else { fib(n - 1) + fib(n - 2) }
}

/// The recursion called on `t` directly.
const DIRECT: &str = "f(t)";

/// What a node-walked run of the recursion `def`, called by `call` over
/// the arguments `t`, one a cycle, a 0 a cycle in which the recursion does
/// not run, left: its values and the activations live once it settled.
async fn run_rec(
    def: &str,
    call: &str,
    ts: &[i64],
    mode: Mode,
) -> Result<(Vec<i64>, u64)> {
    use graphix_package_core::testing::{
        Collect, compile_result, fixture_runtime, result_source, updates_until,
    };
    use std::fmt::Write;
    let mut code = String::from("{\n let t = filter(array::iter([");
    for (i, t) in ts.iter().enumerate() {
        write!(code, "{}{t}", if i == 0 { "" } else { ", " })?;
    }
    write!(code, "]), |n| n > 0);\n {def};\n {call}\n}}")?;
    let (ctx, mut rx) = fixture_runtime(
        [("/test.gx", result_source(&code))],
        &crate::TEST_REGISTER,
        mode,
        |_| (),
    )
    .await?;
    let control = ctx.rt.control();
    let res = compile_result(&ctx).await?;
    let values =
        updates_until(&ctx.rt, &mut rx, res.exprs[0].id, Collect::Settled).await?;
    let live = control.live_activations();
    ctx.shutdown().await;
    Ok((as_i64s(&values), live))
}

/// A shrink deletes the callee: a transient deep recursion leaves nothing
/// behind it. After its first run at a shallow depth, and after many, the
/// live activations are those of a recursion that only ever ran shallow; a
/// cycle the recursion does not run changes nothing.
async fn rec_transient_depth_is_deleted(mode: Mode) -> Result<()> {
    let cases: [(&str, i64, i64, fn(i64) -> i64); 3] =
        [(LINEAR, 200, 5, linear), (LINEAR, 50, 5, linear), (FIB, 12, 4, fib)];
    for (def, deep, shallow, eval) in cases {
        for exits in [0, 1, 50] {
            let mut ts = vec![deep];
            ts.extend(std::iter::repeat_n([shallow, 0], exits + 1).flatten());
            let (values, live) = run_rec(def, DIRECT, &ts, mode).await?;
            let runs = ts.iter().filter(|n| **n > 0);
            assert_eq!(values, runs.map(|n| eval(*n)).collect::<Vec<_>>());
            let (_, base) = run_rec(def, DIRECT, &vec![shallow; exits + 2], mode).await?;
            assert_eq!(live, base, "{def}: {exits} shallow runs after the first");
        }
    }
    Ok(())
}

/// A depth a shrink deleted is reached again: its activations are entered
/// afresh and every cycle answers its own value, through a shrink, a
/// regrow to the first depth, a shrink part of the way and one further.
/// What the last, shallowest runs do not reach is deleted.
async fn rec_deleted_depth_reached_again(mode: Mode) -> Result<()> {
    let cases: [(&str, [i64; 4], fn(i64) -> i64); 2] =
        [(LINEAR, [200, 5, 150, 3], linear), (FIB, [12, 4, 11, 3], fib)];
    for (def, [deep, shallow, again, last], eval) in cases {
        let ts = [deep, shallow, shallow, deep, again, last, last];
        let (values, live) = run_rec(def, DIRECT, &ts, mode).await?;
        assert_eq!(values, ts.iter().map(|n| eval(*n)).collect::<Vec<_>>());
        let (_, base) = run_rec(def, DIRECT, &[last; 7], mode).await?;
        assert_eq!(live, base, "{def}");
    }
    Ok(())
}

/// A chain a later run reaches only part of the way leaves nothing below
/// what that run reaches, and every cycle answers its own value. Linear
/// 200 then 5, 6, 5 and 6 from then on, 200 then 5 and 6 swinging, and
/// 200 then 5 called from a seq step, each of whose runs rebirths the
/// recursion, hold what a recursion that only ever ran at the last depth
/// does; so does fib(12) then the same shapes over 4 and 5.
async fn rec_partly_reached_chain_leaves_nothing_below(mode: Mode) -> Result<()> {
    const IN_SEQ: &str = "seqq let n = t { f(n) }";
    let regrown_short = |d: i64, s: i64, exits: usize| {
        let mut ts = vec![d, s, s + 1, s];
        ts.extend(std::iter::repeat_n(s + 1, exits));
        ts
    };
    let swing = |d: i64, s: i64, exits: usize| {
        let mut ts = vec![d, s, s + 1];
        ts.extend(std::iter::repeat_n([s, s + 1], exits).flatten());
        ts
    };
    let seq_runs = |d: i64, s: i64, exits: usize| {
        let mut ts = vec![d];
        ts.extend(std::iter::repeat_n(s, exits + 1));
        ts
    };
    let shapes: [(&str, &dyn Fn(i64, i64, usize) -> Vec<i64>); 3] =
        [(DIRECT, &regrown_short), (DIRECT, &swing), (IN_SEQ, &seq_runs)];
    for (call, shape) in shapes {
        for (def, eval, deep, shallow, all_exits) in [
            (LINEAR, linear as fn(i64) -> i64, 200, 5, &[1, 50, 150][..]),
            (FIB, fib, 12, 4, &[150]),
        ] {
            let last = *shape(deep, shallow, 1).last().unwrap();
            let (_, base) = run_rec(def, call, &[last; 4], mode).await?;
            for exits in all_exits {
                let ts = shape(deep, shallow, *exits);
                let (values, live) = run_rec(def, call, &ts, mode).await?;
                assert_eq!(values, ts.iter().map(|n| eval(*n)).collect::<Vec<_>>());
                assert_eq!(live, base, "{def} by {call}: {ts:?}");
            }
        }
    }
    Ok(())
}

#[tokio::test(flavor = "current_thread")]
async fn rec_transient_depth_is_deleted_interp() -> Result<()> {
    rec_transient_depth_is_deleted(Mode::Interp).await
}

#[tokio::test(flavor = "current_thread")]
async fn rec_transient_depth_is_deleted_par() -> Result<()> {
    rec_transient_depth_is_deleted(Mode::Par).await
}

#[tokio::test(flavor = "current_thread")]
async fn rec_transient_depth_is_deleted_unpruned() -> Result<()> {
    rec_transient_depth_is_deleted(Mode::Unpruned).await
}

#[tokio::test(flavor = "current_thread")]
async fn rec_deleted_depth_reached_again_interp() -> Result<()> {
    rec_deleted_depth_reached_again(Mode::Interp).await
}

#[tokio::test(flavor = "current_thread")]
async fn rec_deleted_depth_reached_again_par() -> Result<()> {
    rec_deleted_depth_reached_again(Mode::Par).await
}

#[tokio::test(flavor = "current_thread")]
async fn rec_partly_reached_chain_leaves_nothing_below_interp() -> Result<()> {
    rec_partly_reached_chain_leaves_nothing_below(Mode::Interp).await
}

#[tokio::test(flavor = "current_thread")]
async fn rec_partly_reached_chain_leaves_nothing_below_par() -> Result<()> {
    rec_partly_reached_chain_leaves_nothing_below(Mode::Par).await
}

/// A recursion a seq step calls is born again at each run, fused or not:
/// the activations its last run left are let go, so after many runs at one
/// depth the live activations are those one run holds in the node-walk.
async fn rec_seq_runs_hold_one_run(mode: Mode) -> Result<()> {
    for call in ["seqq let n = t { f(n) }", "seq let n = t { f(n) }"] {
        let (_, one) = run_rec(LINEAR, call, &[5], Mode::Interp).await?;
        let mut live = vec![];
        for runs in [1, 5, 30] {
            let (values, n) = run_rec(LINEAR, call, &vec![5; runs], mode).await?;
            assert_eq!(values.last(), Some(&15), "{call}: {runs} runs");
            live.push(n);
        }
        assert_eq!(live, [one; 3], "{call}: live after 1, 5 and 30 runs");
    }
    Ok(())
}

#[tokio::test(flavor = "current_thread")]
async fn rec_seq_runs_hold_one_run_interp() -> Result<()> {
    rec_seq_runs_hold_one_run(Mode::Interp).await
}

#[tokio::test(flavor = "current_thread")]
async fn rec_seq_runs_hold_one_run_jit() -> Result<()> {
    rec_seq_runs_hold_one_run(Mode::Jit).await
}

#[tokio::test(flavor = "current_thread")]
async fn rec_seq_runs_hold_one_run_jit_par() -> Result<()> {
    rec_seq_runs_hold_one_run(Mode::JitPar).await
}

// Pure non-tail recursion re-fired with changing args recomputes:
// [fib(8), fib(9), fib(10)] = [21, 34, 55].
const REC_TRANSIENT_PURE_REFIRE: &str = r#"
{
  let mut go = 0;
  go <- select go { n if n < 2 => n + 1, _ => never() };
  let rec f = |n: i64| -> i64 select n {i64:0 => i64:0, i64:1 => i64:1, _ => f(n - i64:1) + f(n - i64:2)};
  array::group(f(go + i64:8), |n, _| n == 3)
}
"#;

run!(rec_transient_pure_refire, REC_TRANSIENT_PURE_REFIRE, prints("[i64:21, i64:34, i64:55]"); FuseExpect::Jit);

// A recursion re-fired with the same argument value fires per delivery;
// `uniq` is the damp. count(f(10)) reaches 3.
const REC_SAME_ARG_REFIRE_FIRES: &str = r#"
{
  let mut go = 0;
  go <- select go { n if n < 2 => n + 1, _ => never() };
  let rec f = |n: i64| -> i64 select n {i64:0 => i64:0, i64:1 => i64:1, _ => f(n - i64:1) + f(n - i64:2)};
  let c = count(f(go ~ i64:10));
  select count(go) { 3 => c, _ => never() }
}
"#;

run!(rec_same_arg_refire_fires, REC_SAME_ARG_REFIRE_FIRES, is(Value::I64(3)); FuseExpect::Jit);

// Stateless builtins in a recursive body: f(4) = 7 per fire.
const REC_TRANSIENT_STATELESS_BUILTIN: &str = r#"
{
  let mut go = 0;
  go <- select go { n if n < 2 => n + 1, _ => never() };
  let rec f = |n: i64| -> i64 select n {i64:0 => str::len("abc"), _ => f(n - i64:1) + array::len([n])};
  array::group(f(go ~ i64:4), |n, _| n == 3)
}
"#;

run!(rec_transient_stateless_builtin, REC_TRANSIENT_STATELESS_BUILTIN, prints("[i64:7, i64:7, i64:7]"); FuseExpect::Jit);

// Generic Graphix wrappers over compiler-owned collection nodes; a
// lambda param called inside the body resolves statically per callsite.

const INLANG_MAP: &str = r#"
{
  let m = |a: Array<'a>, f: fn(x: 'a) -> 'b| -> Array<'b>
    array::fold(a, [], |acc, v| array::push(acc, f(v)));
  (m([1, 2, 3], |x| x * 2), m(["a", "b"], |s| "[s]!"))
}
"#;

// The generic wrapper instantiates independently per call site; the
// fold callback captures the wrapper's fn formal.
run!(inlang_map, INLANG_MAP, |v: Result<&Value>| match v {
    Ok(Value::Array(t)) => match &t[..] {
        [Value::Array(a), Value::Array(b)] => {
            matches!(&a[..], [Value::I64(2), Value::I64(4), Value::I64(6)])
                && matches!(&b[..], [Value::String(x), Value::String(y)]
                    if &**x == "a!" && &**y == "b!")
        }
        _ => false,
    },
    _ => false,
}; FuseExpect::Jit);

// `x + i64:1` under `-> 'a: Number` is ill-typed for an arbitrary 'a.
const PARAM_KNOT_NO_LEAK: &str = r#"
{
  let f = 'a: Number |x: 'a| -> 'a x + i64:1;
  (f(i64:3), f(f64:2.5))
}
"#;

run!(param_knot_no_leak, PARAM_KNOT_NO_LEAK, refused("both operands must be one numeric type");
     FuseExpect::None);

// A recursive callee whose self-call passes a fn-typed arg compiles
// (no infinite pre-materialization).
const REC_FN_ARG_COMPILES: &str = r#"
{
  let rec sum_to = |n, acc| select n {
    i64:0 => acc,
    _ => sum_to(n - i64:1, acc)
  };
  sum_to(i64:3, buffer::to_string)(buffer::from_string("hi"))$
}
"#;

run!(rec_fn_arg_compiles, REC_FN_ARG_COMPILES, is(Value::String("hi".into()));
     FuseExpect::None);

const MUTUAL_RECURSIVE_STATIC_CALLS: &str = r#"
{
  let rec even = |n: i64| -> bool {
    let odd = |m: i64| -> bool select m {
      i64:0 => false,
      _ => even(m - i64:1)
    };
    select n {
      i64:0 => true,
      _ => odd(n - i64:1)
    }
  };
  even(i64:10)
}
"#;

run!(
    mutual_recursive_static_calls,
    MUTUAL_RECURSIVE_STATIC_CALLS,
    is(Value::Bool(true));
    FuseExpect::None
);

// A tail-call argument that is bottom on every pass does not bottom a
// base arm that never reads it: the result is the base's 0.0.
const TAIL_ARG_BOTTOM_UNREAD_BY_BASE: &str = r#"
{
    let rec f = |n: i64, acc: i64| -> f64
        select n {
            0 => 0.0,
            _ => f(n - 1, str::parse("nan")? + n)
        };
    f(3, 0)
}
"#;

run!(
    tail_arg_bottom_unread_by_base,
    TAIL_ARG_BOTTOM_UNREAD_BY_BASE,
    |v: Result<&Value>| { matches!(v, Ok(Value::F64(x)) if *x == 0.0) };
    FuseExpect::None
);

// The consuming twin: a base arm that reads the bottomed argument is
// bottom, it does not ride an earlier value.
const TAIL_ARG_BOTTOM_READ_BY_BASE: &str = r#"
{
    let rec f = |n: i64, acc: i64| -> i64
        select n {
            0 => acc,
            _ => f(n - 1, (i64:1 / i64:0) + n)
        };
    any(f(3, 0), i64:-1)
}
"#;

run!(
    tail_arg_bottom_read_by_base,
    TAIL_ARG_BOTTOM_READ_BY_BASE,
    |v: Result<&Value>| { matches!(v, Ok(Value::I64(-1))) };
    FuseExpect::Jit
);

// A bare-Array arg under a `[Array<i64>, null]` signature slot marshals
// as a Value.
const CALL_ARG_VALUE_SLOT_NARROW: &str = r#"
{
    let f = |v: [Array<i64>, null]| v;
    f([1, 2])
}
"#;

run!(call_arg_value_slot_narrow, CALL_ARG_VALUE_SLOT_NARROW, prints("[i64:1, i64:2]"));

// The result twin: a call result whose node type promises a Value is
// widened from the callee's raw array box.
const CALL_RESULT_VALUE_WIDEN_XKERNEL: &str = r#"
{
    let g = || [1];
    let f = |v: [null, Array<i64>]| v;
    f(g())
}
"#;

run!(call_result_value_widen_xkernel, CALL_RESULT_VALUE_WIDEN_XKERNEL, prints("[i64:1]"));

const CALL_RESULT_VALUE_WIDEN_HOF: &str = r#"
{
    let f = |v: [null, Array<i64>]| v;
    f(array::map([1, 2], |x| x + 1))
}
"#;

run!(call_result_value_widen_hof, CALL_RESULT_VALUE_WIDEN_HOF, prints("[i64:2, i64:3]"));

// String args and returns marshal cross-kernel.
const XKERNEL_STRING_ARG_RET: &str = r#"
{
    let f = |s: string| "[s]!";
    f("hello")
}
"#;

run!(xkernel_string_arg_ret, XKERNEL_STRING_ARG_RET, prints(r#""hello!""#));

// A string-returning callee feeding a union-typed param.
const XKERNEL_STRING_WIDEN: &str = r#"
{
    let g = || "abc";
    let f = |v: [null, string]| v;
    f(g())
}
"#;

run!(xkernel_string_widen, XKERNEL_STRING_WIDEN, prints(r#""abc""#));

const EXCESS_POSITIONAL_REJECTED: &str = r#"
{
  type T = {bar: i64, foo: i64};
  let f = |#foo: i64 = i64:42, #bar: i64 = i64:42| -> T { bar: i64:0, foo: i64:0 };
  f(i64:5)
}
"#;

run!(
    excess_positional_rejected,
    EXCESS_POSITIONAL_REJECTED,
    refused("too many positional arguments");
    FuseExpect::None
);

const SITE_IDENTITY_STATE: &str = r#"
{
  let f0 = |v: f64| -> f64 once(v);
  f0(f0(10.0) + 10.0)
}
"#;

// Two call sites of one callee own separate builtin instances: `once`
// at the outer site passes 20, its own first value.
run!(site_identity_state, SITE_IDENTITY_STATE, |v: Result<&Value>| {
    match v {
        Ok(Value::F64(x)) => *x == 20.0,
        _ => false,
    }
}; FuseExpect::None);

const BUILTIN_SLOT_BACKEDGE: &str = r#"
{
  let g = |s: string| -> i64 str::len(s);
  let rec f = |n: i64| -> i64 select n {
    x if x <= i64:0 => g("a"),
    x => x + f(x - i64:1)
  };
  g("bb") + f(i64:2)
}
"#;

// A pre-bound builtin slot dispatched both from the root and from a
// recursive activation.
run!(builtin_slot_backedge, BUILTIN_SLOT_BACKEDGE, |v: Result<&Value>| {
    match v {
        Ok(Value::I64(6)) => true,
        _ => false,
    }
}; FuseExpect::Jit);

// A List reaching arithmetic is a compile error, even when the call
// elaborates per call site with the List still abstract.
const ARITH_REJECTS_ABSTRACT_OPERAND: &str = r#"
{
  let f = |x| {
    let s = |n, acc| select n {
      i64:0 => acc,
      _ => list::from_array([x])
    };
    s(i64:100, i64:20)
  };
  let v = f("foo");
  v + i64:1
}
"#;

run!(
    arith_rejects_abstract_operand,
    ARITH_REJECTS_ABSTRACT_OPERAND,
    refused("both operands must be one numeric type");
    FuseExpect::None
);

// The counterpart: the same union without arithmetic compiles.
const ABSTRACT_UNION_RETURN_IS_FINE: &str = r#"
{
  let f = |x| {
    let s = |n, acc| select n {
      i64:0 => acc,
      _ => list::from_array([x])
    };
    s(i64:100, i64:20)
  };
  "[f("foo")]"
}
"#;

run!(abstract_union_return_is_fine, ABSTRACT_UNION_RETURN_IS_FINE, |v: Result<
    &Value,
>| matches!(v, Ok(Value::String(s)) if s.as_str() == r#"[<"foo">]"#));

// A declared return type must be proven when the body reaches it
// through a call whose callee return is still open: `-> i64` over an
// `Array<'n>` is rejected.
const DECLARED_RTYPE_PROVEN_THROUGH_OPEN_CALLEE: &str = r#"
{
  let g = |#x: i64| -> i64 {
    let s = |n| [n];
    s(x)
  };
  g(#x: i64:4)
}
"#;

run!(
    declared_rtype_proven_through_open_callee,
    DECLARED_RTYPE_PROVEN_THROUGH_OPEN_CALLEE,
    refused("i64 does not contain");
    FuseExpect::None
);

// The counterpart: an honest declared type propagates inward to select
// the generic callee's instance.
const DECLARED_RTYPE_DRIVES_OPEN_CALLEE: &str = r#"
{
  let g = |#x: i64| -> Array<i64> {
    let s = |n| [n];
    s(x)
  };
  g(#x: i64:4)
}
"#;

run!(
    declared_rtype_drives_open_callee,
    DECLARED_RTYPE_DRIVES_OPEN_CALLEE,
    |v: Result<&Value>| matches!(v, Ok(Value::Array(a)) if &**a == [Value::I64(4)])
);

// The obligation is per instance: two sites of one open callee at
// different element types both compile.
const OPEN_CALLEE_OBLIGATION_IS_PER_INSTANCE: &str = r#"
{
  let s = |n| [n];
  let a: Array<i64> = s(i64:1);
  let b: Array<string> = s("two");
  (a, b)
}
"#;

run!(
    open_callee_obligation_is_per_instance,
    OPEN_CALLEE_OBLIGATION_IS_PER_INSTANCE,
    prints(r#"[[i64:1], ["two"]]"#)
);

// Defaulted labels are only allowed on direct calls, never omitted on a
// collection callback.
const LABELED_CALLBACK_DEFAULT: &str =
    r#"array::map([i64:7], |#foo: i64 = i64:42, x| foo + x)"#;
run!(
    labeled_callback_default,
    LABELED_CALLBACK_DEFAULT,
    refused("defaults are only allowed on direct calls");
    FuseExpect::None
);

// A callback with only labeled parameters has no slot for the element:
// a type error.
#[tokio::test]
async fn labeled_only_callback_is_compile_error() {
    let r =
        eval("array::map([i64:7], |#foo: i64 = i64:42| foo)", crate::TEST_REGISTER).await;
    let msg = match r {
        Err(e) => format!("{e:#}"),
        Ok((v, _)) => {
            panic!("a labeled-only callback must not satisfy fn(x: 'a) -> 'b, got {v:?}")
        }
    };
    assert!(msg.contains("a function of 0 arguments where one of 1 is wanted"), "{msg}");
}

// A HOF callback calling a lambda whose return cell is still open (a
// trailing-`;` block) typechecks.
const OPEN_RETURN_CALLEE_IN_CALLBACK: &str = r#"
{
  let f = |a: string| { print(a); };
  let r = array::init(4, |i| f("x-[i]"));
  i64:42
}
"#;

run!(open_return_callee_in_callback, OPEN_RETURN_CALLEE_IN_CALLBACK, is(Value::I64(42)));

// A formal every self-call passes through unchanged is never rebound,
// so an fn-typed invariant formal does not gate the tail loop.

const FN_INVARIANT_TAIL_LOOP: &str = r#"
{
  let rec fold_go = |f: fn(acc: i64, x: i64) -> i64, i: i64, acc: i64| -> i64
    select i {
      0 => acc,
      _ => fold_go(f, i - 1, f(acc, i))
    };
  #[native] fold_go(|a, x| a + x, 10, 0)
}
"#;

run!(fn_invariant_tail_loop, FN_INVARIANT_TAIL_LOOP, is(Value::I64(55)); FuseExpect::Jit);

// An invariant String formal is a kernel slot that is never rebound.
const STRING_INVARIANT_TAIL_LOOP: &str = r#"
{
  let rec label = |tag: string, n: i64, acc: i64| -> string
    select n {
      0 => "[tag]:[acc]",
      _ => label(tag, n - 1, acc + n)
    };
  #[native] label("sum", 10, 0)
}
"#;

run!(string_invariant_tail_loop, STRING_INVARIANT_TAIL_LOOP, prints(r#""sum:55""#); FuseExpect::Jit);

// Two call sites, one recursive helper, two different callbacks of
// identical type key two kernels (3008, not 3003 or 8008).
const FN_FORMAL_TWO_CALLBACKS: &str = r#"
{
  let rec ap = |f: fn(x: i64) -> i64, n: i64, acc: i64| -> i64
    select n {
      0 => acc,
      _ => ap(f, n - 1, f(acc))
    };
  #[native] ap(|x| x + 1, 3, 0) * 1000 + ap(|x| x * 2, 3, 1)
}
"#;

run!(fn_formal_two_callbacks, FN_FORMAL_TWO_CALLBACKS, is(Value::I64(3008)); FuseExpect::Jit);

// A non-invariant fn formal (rebound by a self-call): the callbacks
// fuse, `g` does not.
const FN_FORMAL_REBOUND: &str = r#"
{
  let rec g = |f: fn(x: i64) -> i64, n: i64| -> i64
    select n {
      0 => f(0),
      _ => g(|x| x + 100, n - 1)
    };
  g(|x| x + 1, 0) * 1000 + g(|x| x + 1, 2)
}
"#;

run!(fn_formal_rebound, FN_FORMAL_REBOUND, is(Value::I64(1100)); FuseExpect::Jit);

// A helper forwarding its fn formal to another helper: the two
// forwarding instances key two kernels (110 vs 102 in the low part).
const FN_FORMAL_FORWARDED: &str = r#"
{
  let call1 = |f: fn(x: i64) -> i64, x: i64| -> i64 f(x);
  let call2 = |f: fn(x: i64) -> i64, x: i64| -> i64 call1(f, x) + 100;
  #[native] call2(|x| x + 1, 1) * 1000 + call2(|x| x * 10, 1)
}
"#;

run!(fn_formal_forwarded, FN_FORMAL_FORWARDED, is(Value::I64(102110)); FuseExpect::Jit);

// A forwarded callback capturing an outer binding spelled like the
// callee's formal `n`: the tail rebind targets the formal by BindId.
const FN_FORMAL_CAPTURE_COLLIDES_BOUND: &str = r#"
{
  let n = 10;
  let rec ap = |f: fn(x: i64) -> i64, n: i64, acc: i64| -> i64
    select n { 0 => acc, _ => ap(f, n - 1, f(acc)) };
  #[native] ap(|x| n + 1, 3, 0)
}
"#;

run!(fn_formal_capture_collides_bound, FN_FORMAL_CAPTURE_COLLIDES_BOUND,
    is(Value::I64(11));
    FuseExpect::Jit);

// The same collision on the accumulator formal `acc`.
const FN_FORMAL_CAPTURE_COLLIDES_ACC: &str = r#"
{
  let acc = 5;
  let rec fold_go = |f: fn(acc: i64, x: i64) -> i64, i: i64, acc: i64| -> i64
    select i { 0 => acc, _ => fold_go(f, i - 1, f(acc, i)) };
  #[native] fold_go(|a, x| a + acc + 1, 3, 0)
}
"#;

run!(fn_formal_capture_collides_acc, FN_FORMAL_CAPTURE_COLLIDES_ACC,
    is(Value::I64(18));
    FuseExpect::Jit);

// Instantiation identity keys on the callback's source lambda, so a CPS
// wrapper recursion knots at level two instead of instantiating forever.
const CPS_WRAPPER_RECURSION: &str = r#"
{
  let rec f = |n: i64, g: fn(y: i64) -> i64| -> i64 select n {
    i64:0 => g(i64:0),
    _ => f(n - i64:1, |y| g(y + i64:1))
  };
  f(i64:3, |x| x)
}
"#;

run!(cps_wrapper_recursion, CPS_WRAPPER_RECURSION, is(Value::I64(3)); FuseExpect::Jit);

// A returned lambda called through an alias and directly: both calls
// dispatch at run time (the fn-valued `let` node-walks).
const RETURNED_LAMBDA_RESOLVES: &str = r#"
{
  let mk = |x: i64| |y: i64| x + y;
  let add1 = mk(i64:1);
  add1(i64:2) + mk(i64:10)(i64:20)
}
"#;

run!(returned_lambda_resolves, RETURNED_LAMBDA_RESOLVES, is(Value::I64(33)); FuseExpect::None);

// Loop-carried non-register formals: the tail rebind carries every
// kernel param kind.

const STRING_CARRIED_TAIL_LOOP: &str = r#"
{
  let rec go = |n: i64, acc: string| -> string
    select n { 0 => acc, _ => go(n - 1, "[acc].") };
  #[native] go(5, "x")
}
"#;

run!(string_carried_tail_loop, STRING_CARRIED_TAIL_LOOP, prints(r#""x.....""#); FuseExpect::Jit);

const VALUE_CARRIED_TAIL_LOOP: &str = r#"
{
  let rec go = |n: i64, m: Map<string, i64>| -> Map<string, i64>
    select n { 0 => m, _ => go(n - 1, map::insert(m, "k[n]", n)) };
  #[native] map::len(go(3, {}))
}
"#;

run!(value_carried_tail_loop, VALUE_CARRIED_TAIL_LOOP, is(Value::I64(3)); FuseExpect::Jit);

// A List tail bound by a non-scalar payload pattern is carried through
// the tail loop.
const LIST_CARRIED_FOLD: &str = r#"
{
  type L<'a> = [`C('a, L<'a>), `N];
  let rec fold_l = |l: L<i64>, acc: i64| -> i64
    select l { `N => acc, `C(x, rest) => fold_l(rest, acc + x) };
  #[native] fold_l(`C(1, `C(2, `C(3, `N))), 0)
}
"#;

run!(list_carried_fold, LIST_CARRIED_FOLD, is(Value::I64(6)); FuseExpect::Jit);

// A dynamic callee that became null makes the call bottom; the bound
// instance is not invoked in its place.
const NULL_CALLEE_IS_BOTTOM: &str = r#"
{
  let mut f: [fn(x: i64) -> i64, null] = |x| x + 1;
  f <- null;
  let late = (f$)(sys::time::timer(duration:0.02s, false) ~ 10);
  any(late, sys::time::timer(duration:0.1s, false) ~ -1)
}
"#;

run!(null_callee_is_bottom, NULL_CALLEE_IS_BOTTOM, |v: Result<&Value>| {
    matches!(v, Ok(Value::I64(-1)))
}; FuseExpect::None);

// A bottom argument to a tail self-call bottoms the formal, as it does
// for a non-tail call: the loop does not keep the previous value. `obs`
// is written only by a value, so it stays null while the result is
// bottom.
const TAIL_REBIND_CARRIES_BOTTOM: &str = r#"
{
  let rec f = |n: i64, x: i64, k: i64| -> i64 select n {
    0 => x,
    _ => f(n - 1, select n { m if m == k => null$, _ => x }, k)
  };
  let mut step = 0;
  step <- select step { s if s < 6 => s + 1, _ => never() };
  let mut k = 2;
  k <- select step { 3 => 9, _ => never() };
  let r = #[native] f(3, 7, k);
  let mut obs: [i64, null] = null;
  obs <- r;
  let mut first: [i64, null] = never();
  first <- select step { 1 => obs, _ => never() };
  select step { 6 => (first, obs), _ => never() }
}
"#;

run!(tail_rebind_carries_bottom, TAIL_REBIND_CARRIES_BOTTOM, prints("[null, i64:7]"); FuseExpect::Jit);

// An omitted default is checked against its own parameter, found by
// name, when the declared type lists the labels in another order.
const DEFAULT_CHECKED_BY_NAME: &str = r#"
{
  let f: fn(?#b: i64, ?#a: string, x: i64) -> string =
    |#a: string = "s", #b: i64 = 2, x: i64| "[a] [b] [x]";
  f(1)
}
"#;

run!(default_checked_by_name, DEFAULT_CHECKED_BY_NAME, |v: Result<&Value>| {
    matches!(v, Ok(Value::String(s)) if &**s == "s 2 1")
}; FuseExpect::Jit);

// A fn-typed parameter after a labeled one resolves to its own
// argument, not the next positional one.
const FN_PARAM_AFTER_LABELED: &str = r#"
{
  let apply2 = |#k = 0, f: fn(x: i64) -> i64, g: fn(x: i64) -> i64| f(k) + g(k) * 100;
  apply2(|x| x + 1, |x| x + 2)
}
"#;

run!(fn_param_after_labeled, FN_PARAM_AFTER_LABELED, |v: Result<&Value>| {
    matches!(v, Ok(Value::I64(201)))
}; FuseExpect::Jit);

// A call's own refusals are placed at the call.
const DUPLICATE_LABEL_PLACED: &str = r#"
{
  let f = |#a: i64, y: i64| a + y;
  f(#a: 1, #a: 2, 3)
}
"#;

run!(duplicate_label_placed, DUPLICATE_LABEL_PLACED, |v: Result<&Value>| {
    matches!(v, Err(e) if {
        let e = format!("{e:#}");
        e.contains("duplicate argument #a") && e.contains("in: f(#a: 1, #a: 2, 3)")
    })
}; FuseExpect::None);

const DEAD_VARIADIC_PLACED: &str = r#"
str::concat()
"#;

run!(dead_variadic_placed, DEAD_VARIADIC_PLACED, |v: Result<&Value>| {
    matches!(v, Err(e) if {
        let e = format!("{e:#}");
        e.contains("never fires") && e.contains("in: str::concat()")
    })
}; FuseExpect::None);

// A written binding cannot hold a defaulted-label function type.
const REQUIRED_LABEL_CONNECT: &str = r#"
{
  let mut f: fn(?#a: i64, x: i64) -> i64 = |#a: i64 = 1, x: i64| a + x;
  let g = |#a: i64, x: i64| a * x;
  f <- sys::time::timer(duration:0.02s, false) ~ g;
  f(10)
}
"#;

run!(
    required_label_connect_refused,
    REQUIRED_LABEL_CONNECT,
    refused("defaults are only allowed on direct calls");
    FuseExpect::None
);

// A quiet bottom argument inside a tail recursion is bottom to the
// callee: after `g(5)` ran and `x` went bottom, `f(2, x)` is bottom, as
// the inline body `x + 1` is.
const TAIL_QUIET_BOTTOM_CALL: &str = r#"{
  let t = array::iter([0, 1, 2, 3, 4]);
  let g = |y| y + 1;
  let rec f = |n, x| select n { 0 => g(x), n => f(n - 1, x) };
  let n = uniq(select t { 0 => 0, 1 => 1, 2 => 1, _ => 2 });
  let b = uniq(select t { 0 => 1, 1 => 1, _ => 0 });
  f(n, 5 / b)
}"#;

const TAIL_QUIET_BOTTOM_INLINE: &str = r#"{
  let t = array::iter([0, 1, 2, 3, 4]);
  let rec f = |n, x| select n { 0 => x + 1, n => f(n - 1, x) };
  let n = uniq(select t { 0 => 0, 1 => 1, 2 => 1, _ => 2 });
  let b = uniq(select t { 0 => 1, 1 => 1, _ => 0 });
  f(n, 5 / b)
}"#;

async fn tail_quiet_bottom(code: &str, mode: Mode) -> Result<()> {
    let (values, _) = run_delta(code, mode).await?;
    assert_eq!(as_i64s(&values), vec![6, 6]);
    Ok(())
}

async fn tail_quiet_bottom_call(mode: Mode) -> Result<()> {
    tail_quiet_bottom(TAIL_QUIET_BOTTOM_CALL, mode).await
}

async fn tail_quiet_bottom_inline(mode: Mode) -> Result<()> {
    tail_quiet_bottom(TAIL_QUIET_BOTTOM_INLINE, mode).await
}

modes!(tail_quiet_bottom_call, tail_quiet_bottom_inline);

// A `let rec` annotation holds no function type with a variable of its
// own, as a plain `let` does: the lambda declares it instead.
const REC_ANNOTATION_TRAIT_PARAM: &str = r#"
{
  let rec f: fn(x: Display) -> string = |x| "a";
  f(1)
}
"#;

run!(
    rec_annotation_trait_param,
    REC_ANNOTATION_TRAIT_PARAM,
    refused("stands only as a definition's signature");
    FuseExpect::None
);

run!(rec_trait_param_on_the_lambda, r#"{
  let rec f = |x: Display| -> string "a";
  (f(1), f("s"))
}"#, prints(r#"["a", "a"]"#); FuseExpect::Jit);

// A `let` that shadows a builtin binding is not a builtin.
const BUILTIN_BINDING_SHADOWED: &str = r#"
{
  let f = |@args: bool| -> bool 'core_and;
  let f = || -> i64 42;
  f()
}
"#;

run!(builtin_binding_shadowed, BUILTIN_BINDING_SHADOWED, |v: Result<&Value>| {
    matches!(v, Ok(Value::I64(42)))
}; FuseExpect::Jit);

// Only a builtin takes a variadic argument.
const USER_VARIADIC: &str = r#"
{
  let rec f = |@args: i64| -> i64 0;
  f(0, 0)
}
"#;

run!(user_variadic_refused, USER_VARIADIC, refused("is for builtins only"); FuseExpect::None);

// A type variable only data arguments hold widens to an argument wider
// than the ones before it, so two decided arguments settle it alike in
// either order.
const WIDEST_ARG_EITHER_ORDER: &str = r#"
{
  let n: [u64, null] = null;
  let f = |x: 'a, y: 'a| -> 'a y;
  (f(u64:0, n), f(n, u64:0))
}
"#;

run!(widest_arg_either_order, WIDEST_ARG_EITHER_ORDER, prints("[null, u64:0]"));

const LIST_CONS_WIDER_TAIL: &str = r#"
{
  let t: List<[u64, null]> = [<u64:1, null>];
  list::cons(u64:0, t)
}
"#;

run!(list_cons_wider_tail, LIST_CONS_WIDER_TAIL, prints("[u64:0, u64:1, null]"));

// Arguments are met in order and nothing waits: an argument that holds
// the ones after it settles the variable, and two neither of which holds
// the other are refused where the second stands, whatever follows.
const WIDEST_ARG_FIRST: &str = r#"
{
  let f = |x: 'a, y: 'a, z: 'a| -> 'a y;
  let ab: [`A, `B] = `A;
  f(ab, `B, `A)
}
"#;

run!(widest_arg_first, WIDEST_ARG_FIRST, prints("\"B\""));

const WIDEST_ARG_LAST: &str = r#"
{
  let f = |x: 'a, y: 'a, z: 'a| -> 'a y;
  let ab: [`A, `B] = `A;
  f(`A, `B, ab)
}
"#;

run!(widest_arg_last, WIDEST_ARG_LAST, prints("\"B\""); FuseExpect::Jit);

run!(
    widest_arg_last_types_the_result_refused,
    r#"{
  let f = |x: 'a, y: 'a, z: 'a| -> 'a y;
  let ab: [`A, `B] = `A;
  let r: `B = f(`A, `B, ab);
  r
}"#,
    refused("`B does not contain `A");
    FuseExpect::None
);

// A lambda in parentheses is a lambda: its binding generalizes.
run!(
    parenthesized_lambda_generalizes,
    r#"{ let f = (|v| v * v); (array::map([u8:3], f), array::map([4], f)) }"#,
    prints("[[u8:9], [i64:16]]")
);

// A call's refusal is placed at the call, in parentheses or not.
#[tokio::test(flavor = "current_thread")]
async fn a_call_error_is_placed_at_the_call() -> Result<()> {
    use graphix_compiler::expr::ErrorSite;
    let src = "{ let f = |x: i64| x; (f(#y: 1, 2)) }";
    let e = match eval(src, crate::TEST_REGISTER).await {
        Err(e) => e,
        Ok((v, _)) => panic!("must be refused: {src} => {v:?}"),
    };
    let at = e.downcast_ref::<ErrorSite>().map(|s| s.expr().to_string());
    assert_eq!(at.as_deref(), Some("f(#y: 1, 2)"), "{e:#}");
    Ok(())
}

// A wider argument after the one that settled the variable is checked
// as written, whatever its shape.
run!(
    widest_arg_literal,
    r#"{ let a = [1]; array::concat(a, [4, null]) }"#,
    prints("[i64:1, i64:4, null]")
);

// A generalized callback's result is at most its inferred shape: an
// annotation may widen it, never narrow it.
run!(
    generalized_callback_result_widens,
    r#"{ let f = |a| (a, u8:100); let v: Array<(i64, [u8, null])> = array::map([1], f); v }"#,
    prints("[[i64:1, u8:100]]")
);

run!(
    generalized_callback_result_does_not_narrow,
    r#"{ let f = |a| (a, null); let v: Array<(i64, u8)> = array::map([1], f); v }"#,
    refused("type mismatch u8 does not contain null");
    FuseExpect::None
);

// Neither argument holds the other: the variable widens to their union,
// in either order.
run!(
    no_widest_arg_widens_to_both,
    r#"{ let f = |x: 'a, y: 'a| -> 'a y; (f(`A, `B), f(`B, `A)) }"#,
    prints("[\"B\", \"A\"]");
    FuseExpect::Jit
);

// The call's type is the widest argument's.
run!(
    widest_arg_types_the_result,
    r#"{ let n: [u64, null] = null; let f = |x: 'a, y: 'a| -> 'a y; let r: u64 = f(u64:0, n); r }"#,
    refused(r#"type mismatch u64 does not contain [u64, null]"#);
    FuseExpect::None
);

// An argument whose type is undecided takes its formal as the arguments
// before it left it. First, it decides the variable with what follows;
// after a decided one it must fit that, and the refusal asks for an
// annotation.
run!(
    undecided_argument_first_refused,
    r#"{ let f = |x: 'a, y: 'a| -> 'a y; f(str::parse("5"), 1) }"#,
    refused("must be known here, an operation reads it to know what to make")
);

run!(
    undecided_argument_last_refused,
    r#"{ let f = |x: 'a, y: 'a| -> 'a y; f(1, str::parse("5")) }"#,
    refused("the type 'b must be known here, an operation reads it to know what to make: annotate where its result goes");
    FuseExpect::None
);

run!(
    undecided_binding_first_refused,
    r#"{ let f = |x: 'a, y: 'a| -> 'a y; let p = str::parse("5"); f(p, 1) }"#,
    refused("must be known here, an operation reads it to know what to make")
);

run!(
    undecided_binding_last_named,
    r#"{ let f = |x: 'a, y: 'a| -> 'a y; let p = str::parse("5"); f(1, (p, 0).0) }"#,
    refused("the type 'b must be known here, an operation reads it to know what to make: annotate where its result goes");
    FuseExpect::None
);

run!(
    annotated_argument_joins_either_order,
    r#"{
  let f = |x: 'a, y: 'a| -> 'a y;
  let p: [i64, Error<`ParseError(string)>] = str::parse("5");
  (f(p, 1), f(1, p))
}"#,
    prints("[i64:1, i64:5]")
);

// An instance holds a variable another's bound names at that variable's own
// place, wider than the bound's holder alone would decide it.
run!(
    bound_naming_a_wider_variable_builds,
    r#"{
  let f = 'b: Array<'a> |x: 'b, y: 'a| y;
  let g = 'a: Any, 'b: Array<'a> |x: 'b, y: 'a| x;
  let e: [i64, string] = 1;
  (f([2], e), g([2], e))
}"#,
    prints("[i64:1, [i64:2]]")
);

// The variable the bound names stands among a union's members, where it has
// no place: its formal decides it before the bound's holder is placed.
run!(
    bound_naming_a_wider_variable_in_a_union_builds,
    r#"{
  let f = 'b: Array<'a> |x: 'b, y: ['a, null]| y;
  let g = 'b: Array<'a> |x: ['b, null], y: Array<['a, Error<`E>]>| (x, y);
  let e: [i64, string] = 1;
  (f([2], e), g([2], [e]), f([e], 2))
}"#,
    prints("[i64:1, [[i64:2], [i64:1]], i64:2]")
);

// An argument whose cell stands above lower bounds widens the call's
// variable to hold them: the unannotated call checks, while narrowing its
// result past those bounds is refused.
run!(
    undecided_binding_above_a_lower_bound_widens,
    r#"{
  type B<'p> = Abstract<'p>;
  let mut x = B(1);
  x <- B("a");
  let v = x.0;
  let f = |a: Array<'a>, b: 'a| b;
  f([10], v)
}"#,
    prints("i64:1");
    FuseExpect::Jit
);

run!(
    undecided_binding_above_a_lower_bound_builtin_widens,
    r#"{
  type B<'p> = Abstract<'p>;
  let mut x = B(1);
  x <- B("a");
  let v = x.0;
  array::push([10], v)
}"#,
    prints("[i64:10, i64:1]");
    FuseExpect::Jit
);

run!(
    undecided_binding_above_a_lower_bound_refused,
    r#"{
  type B<'p> = Abstract<'p>;
  let mut x = B(1);
  x <- B("a");
  let v = x.0;
  let f = |a: Array<'a>, b: 'a| b;
  let r: i64 = f([10], v);
  r
}"#,
    refused("type mismatch i64 does not contain string");
    FuseExpect::None
);

run!(
    undecided_binding_above_a_lower_bound_builtin_refused,
    r#"{
  type B<'p> = Abstract<'p>;
  let mut x = B(1);
  x <- B("a");
  let v = x.0;
  let r: Array<i64> = array::push([10], v);
  r
}"#,
    refused("type mismatch i64 does not contain string");
    FuseExpect::None
);

run!(
    undecided_binding_above_a_lower_bound_it_holds_joins,
    r#"{
  type B<'p> = Abstract<'p>;
  let x = B(1);
  let v = x.0;
  let f = |a: Array<'a>, b: 'a| b;
  let n: [i64, null] = null;
  let r: i64 = f([10], v);
  (r, f([n], v))
}"#,
    prints("[i64:1, i64:1]")
);

// So does one whose cell an operator left a conjunct on: what the others
// settle must fit it, whichever the call, and whatever stands between; no
// unfollowable annotation note is printed.
run!(
    undecided_parameter_within_a_conjunct_refused,
    r#"{
  let g = |p, q| {
    let s = p + q;
    let f = |a: Array<'a>, b: 'a| b;
    (s, f(["s"], p))
  };
  g("a", "b")
}"#,
    refused_without_annotate("type mismatch Number does not contain string");
    FuseExpect::None
);

run!(
    undecided_parameter_within_a_conjunct_builtin_refused,
    r#"{
  let g = |p, q| {
    let s = -p;
    (s, array::push(["s"], p))
  };
  g("a", "b")
}"#,
    refused_without_annotate("type mismatch [Real, Sint] does not contain string");
    FuseExpect::None
);

run!(
    undecided_index_within_a_conjunct_refused,
    r#"{
  let g = |p| {
    let a = [1, 2, 3];
    (a[p], array::push([1.5], p))
  };
  g(1.5)
}"#,
    refused_without_annotate("type mismatch Int does not contain f64");
    FuseExpect::None
);

run!(
    undecided_binding_within_a_conjunct_refused,
    r#"{
  let mut v = never();
  let s = v + v;
  let r = array::push(["s"], v);
  v <- "x";
  (s, r)
}"#,
    refused_without_annotate("type mismatch Number does not contain string");
    FuseExpect::None
);

run!(
    undecided_parameter_within_a_conjunct_widens_to_a_wider_union,
    r#"{
  let g = |p, q| {
    let s = p + q;
    let n: [i64, null] = null;
    let f = |a: Array<'a>, b: 'a| b;
    (s, f([n], p))
  };
  g(1, 2)
}"#,
    prints("[i64:3, i64:1]");
    FuseExpect::Jit
);

// undecided_parameter_within_a_conjunct_widens_to_a_wider_union (was
// numeric type.
run!(
    undecided_parameter_within_a_conjunct_wider_union_under_arithmetic_refused,
    r#"{
  let g = |p, q| {
    let s = p + q;
    let n: [i64, null] = null;
    let f = |a: Array<'a>, b: 'a| b;
    (s, f([n], p) + q)
  };
  g(1, 2)
}"#,
    refused("Number does not contain [i64, null]");
    FuseExpect::None
);

run!(
    undecided_parameter_within_a_conjunct_annotated_joins,
    r#"{
  let g = |p: i64, q| {
    let s = p + q;
    let n: [i64, null] = null;
    let f = |a: Array<'a>, b: 'a| b;
    (s, f([n], p))
  };
  g(1, 2)
}"#,
    prints("[i64:3, i64:1]")
);

run!(
    undecided_parameter_within_a_conjunct_it_fits_joins,
    r#"{
  let h = 'a: Number |a: Array<'a>, b: 'a| b;
  let g = |p, q| {
    let a = [1, 2, 3];
    let s = p + q;
    let f = |a: Array<'a>, b: 'a| b;
    (s, a[q]$, f([1], p), h([1], q), array::push([1], q))
  };
  g(1, 2)
}"#,
    prints("[i64:3, i64:3, i64:1, i64:2, [i64:1, i64:2]]")
);

// A copy is held to the bounds its argument brought where an undecided
// argument before it gave the formal's cell a conjunct of its own and
// another's parts then decided that cell.
run!(
    undecided_parameter_within_a_conjunct_after_two_waiters_refused,
    r#"{
  let g = |p, q, y| {
    let a = [1, 2, 3];
    let s = p + p;
    let f = |u: 'a, v: ('a, 'b), w: 'a| w;
    (s, a[q], f(p, (1.5, y), q))
  };
  g(2.5, 1.5, 0)
}"#,
    refused("type mismatch Int does not contain f64");
    FuseExpect::None
);

run!(
    undecided_parameter_within_a_conjunct_after_two_waiters_it_fits_joins,
    r#"{
  let g = |p, q, y| {
    let a = [1, 2, 3];
    let s = p + p;
    let f = |u: 'a, v: ('a, 'b), w: 'a| w;
    (s, a[q]$, f(p, (1, y), q))
  };
  g(2, 1, 0)
}"#,
    prints("[i64:4, i64:2, i64:1]")
);

// A variable a callback also holds is decided by the first argument: an
// undecided argument after it is refused naming the argument that decided
// it, one before it runs, and so does the deciding argument annotated wide.
run!(
    callback_variable_undecided_first_refused,
    r#"{ let f = |x: 'a, y: 'a, k: fn(v: 'a) -> i64| -> 'a y; f(str::parse("5"), 1, |v| 0) }"#,
    refused("must be known here, an operation reads it to know what to make")
);

run!(
    callback_variable_undecided_last_refused,
    r#"{ let f = |x: 'a, y: 'a, k: fn(v: 'a) -> i64| -> 'a y; f(1, str::parse("5"), |v| 0) }"#,
    refused("the type 'b must be known here, an operation reads it to know what to make: annotate where its result goes");
    FuseExpect::None
);

run!(
    callback_variable_annotated_argument_decides_no_parse,
    r#"{
  let f = |x: 'a, y: 'a, k: fn(v: 'a) -> i64| -> 'a y;
  let one: [i64, Error<`ParseError(string)>] = 1;
  f(one, str::parse("5"), |v| 0)
}"#,
    refused("must be known here, an operation reads it to know what to make")
);

// The note is only where a wider decision of the variable could hold the
// argument: a formal with no variable, or one no decision makes hold it,
// names nothing.
run!(
    undecided_at_closed_formal_names_nothing,
    r#"{ let f = |x: i64| x; f(str::parse("5")) }"#,
    refused_naming_nothing;
    FuseExpect::None
);

run!(
    callback_variable_unrelated_undecided_widens,
    r#"{ let f = |x: 'a, y: 'a, k: fn(v: 'a) -> i64| -> 'a y; f(1, [], |v| 0) }"#,
    prints("[]");
    FuseExpect::Jit
);

run!(
    seq_step_tuple_read_of_a_lambda_is_generic,
    r#"{ let t = 1; seq t { let v = (|x| x, 1).0; (v(1), v("s")) } }"#,
    prints("[i64:1, \"s\"]");
    FuseExpect::Jit
);

run!(
    seqq_step_select_of_lambdas_widens,
    r#"{ let t = 1; seqq t { let v = select true { true => |x| x, false => |y| y }; (v(1), v("s")) } }"#,
    prints("[i64:1, \"s\"]");
    FuseExpect::Jit
);

// Lambdas selected inside an Error payload are called through it, as
// inside a tuple.
run!(
    a_call_through_lambdas_selected_in_an_error_payload,
    r#"{
  let pick = |b| {
    let u = select b { true => error(|x| x), false => error(|x: i64| x + 1) };
    select u { error as e => (e.0)(1) }
  };
  (pick(true), pick(false))
}"#,
    prints("[i64:1, i64:2]");
    FuseExpect::None
);

run!(
    let_rec_self_call_mismatch_names_nothing,
    r#"{
  let rec f = |n, acc| select n { 0 => acc, _ => f(buffer::to_string(buffer::from_string("hello")), acc + n) };
  f(i64:100, i64:0)
}"#,
    refused_naming_nothing;
    FuseExpect::None
);

// An undecided argument at a callback formal is refused for its own
// bounds: no decision of the callback's variable fits it, so the refusal
// names nothing, however the formal wraps the function type.
run!(
    undecided_at_callback_formal_names_nothing,
    r#"{ let f = |x: 'a, k: fn(v: 'a) -> i64| -> 'a x; f(1, { let v = str::parse("42")?; v }) }"#,
    refused("fn(v: i64) -> i64 is not data");
    FuseExpect::None
);

run!(
    undecided_at_aliased_callback_formal_names_nothing,
    r#"{
  type K<'a> = fn(v: 'a) -> i64;
  let f = |x: 'a, k: K<'a>| -> 'a x;
  f(1, { let v = str::parse("42")?; v })
}"#,
    refused("K<i64> is not data");
    FuseExpect::None
);

run!(
    undecided_at_callback_field_formal_names_nothing,
    r#"{ let f = |x: 'a, k: {g: fn(v: 'a) -> i64}| -> 'a x; f(1, { let v = str::parse("42")?; v }) }"#,
    refused("{ g: fn(v: i64) -> i64 } is not data");
    FuseExpect::None
);

run!(
    undecided_argument_takes_the_closed_join,
    r#"{ let s = "5"; let d = opt::or_default(str::parse(s)$, 0); d + 1 }"#,
    prints("i64:6")
);

// Two undecided arguments at one variable: the second meets what the
// first gave it.
run!(
    two_undecided_arguments_first_refused,
    r#"{ let f = |x: 'a, y: 'a| -> 'a y; f(str::parse("5"), str::parse("6")$) }"#,
    refused("the type 'b must be known here, an operation reads it to know what to make: annotate where its result goes");
    FuseExpect::None
);

run!(
    two_undecided_arguments_last_refused,
    r#"{ let f = |x: 'a, y: 'a| -> 'a x; f(str::parse("6")$, str::parse("5")) }"#,
    refused("the type 'b must be known here, an operation reads it to know what to make: annotate where its result goes");
    FuseExpect::None
);

// An omitted labeled default joins the other arguments as written.
run!(
    omitted_default_joins_as_written,
    r#"{
  let f = |#x: Array<'a> = [1, null], y: 'a| -> 'a y;
  (f(1), f(#x: [1, null], 1))
}"#,
    prints("[i64:1, i64:1]")
);

run!(
    omitted_default_widens_the_result,
    r#"{ let f = |#x: Array<'a> = [1, null], y: 'a| -> 'a y; let r: i64 = f(1); r }"#,
    refused("type mismatch i64 does not contain null");
    FuseExpect::None
);

// An omitted default is met after the written arguments, as one written
// last: neither wider nor narrower than what they gave the variable, it
// is the mismatch.
run!(
    omitted_incomparable_default_widens,
    r#"{ let f = |#a: 'a = "s", y: 'a| -> 'a y; f(1) }"#,
    prints("i64:1");
    FuseExpect::Jit
);

// A generic function capturing an undecided parse binding in a default is
// refused.
run!(
    omitted_default_of_a_parse_nothing_asks_of_is_refused,
    r#"{
  let u = str::parse("abc")$;
  let n: [i64, string] = 2;
  let f = |#b: 'a = n, #a: 'a = u, y: 'a| -> 'a y;
  (f(1), u)
}"#,
    refused("a generic function cannot capture `u` whose type is not yet decided: annotate `u` where it is bound");
    FuseExpect::None
);

// An operator's operands are one type: a decided operand asks it of a
// parse beside it.
run!(
    a_parse_beside_a_decided_operand_takes_its_type,
    r#"str::parse("41")$ + 1"#,
    prints("i64:42");
    FuseExpect::None
);

// A generic function capturing an undecided parse binding in a default is
// refused regardless of default parameter order.
run!(
    omitted_undecided_default_before_a_wider_one_refused,
    r#"{
  let u = str::parse("abc")$;
  let n: [i64, string] = 2;
  let f = |#a: 'a = u, #b: 'a = n, y: 'a| -> 'a y;
  (f(1), u)
}"#,
    refused("a generic function cannot capture `u` whose type is not yet decided: annotate `u` where it is bound");
    FuseExpect::None
);

run!(
    omitted_undecided_default_takes_what_stands_before_a_later_write,
    r#"{
  let mut u = never();
  let n: [i64, null] = null;
  let f = |#b: 'a = n, #a: 'a = u, y: 'a| -> 'a y;
  let r = f(1);
  u <- null;
  r
}"#,
    refused("a generic function cannot capture `u` whose type is not yet decided: annotate `u` where it is bound");
    FuseExpect::None
);

// A generic function capturing an undecided binding in a compound default is
// refused, naming that binding.
run!(
    omitted_undecided_default_is_decided_by_a_later_write,
    r#"{
  let mut u = never();
  let f = |#x: Array<'a> = [u, null], y: 'a| -> 'a y;
  let r = f(1);
  u <- 3;
  r
}"#,
    refused("a generic function cannot capture `u` whose type is not yet decided: annotate `u` where it is bound");
    FuseExpect::None
);

run!(
    omitted_annotated_default_joins,
    r#"{
  let mut u: [i64, null] = never();
  let f = |#x: Array<'a> = [u, null], y: 'a| -> 'a y;
  let r = f(1);
  u <- 3;
  r
}"#,
    prints("i64:1")
);

// A lambda's open cells are not undecided data: an argument holding one
// beside closed data meets its formal at once.
run!(
    lambda_beside_closed_data_joins,
    r#"{
  let n: [i64, null] = null;
  let f = |x: {a: 'a, k: fn(x: i64) -> i64}, y: 'a| -> 'a y;
  let g = |x: ('a, fn(x: 'b) -> 'b), y: 'a| -> 'a y;
  let h = |#p: ('a, fn(x: 'b) -> 'b) = (n, |x| x), y: 'a| -> 'a y;
  let s = {a: n, k: |x| x};
  (f({a: n, k: |x: i64| -> i64 x}, 1), f({a: n, k: |x| x}, 1), f(s, 1), g((n, |x| x), 1),
   h(#p: (n, |x| x), 1))
}"#,
    prints("[i64:1, i64:1, i64:1, i64:1, i64:1]");
    FuseExpect::None
);

// A waiting argument decides at once the variables of its formal that do
// not widen, so a callback after it reads them.
run!(
    waiting_argument_decides_its_callback_variable,
    r#"{
  let f = |x: {p: 'a, q: 'c}, y: 'a, k: fn(v: 'c) -> string| -> ('a, string) (y, k(x.q));
  let g = |x: Array<{p: 'a, q: 'c}>, y: 'a, k: fn(v: 'c) -> string| -> 'a y;
  (f({p: [], q: {name: "s"}}, [2], |v| v.name), g([{p: [], q: {name: "t"}}], [3], |v| v.name))
}"#,
    prints(r#"[[[i64:2], "s"], [i64:3]]"#)
);

/// A refusal that asks for no annotation.
fn refused_naming_nothing(v: Result<&Value>) -> bool {
    matches!(v, Err(e) if {
        let e = format!("{e:#}");
        e.contains("does not contain") && !e.contains("annotate")
    })
}

/// A refusal matching `needle` that asks for no annotation.
fn refused_without_annotate(needle: &'static str) -> impl Fn(Result<&Value>) -> bool {
    move |v: Result<&Value>| {
        matches!(v, Err(e) if {
            let e = format!("{e:#}");
            e.contains(needle) && !e.contains("annotate")
        })
    }
}

// A refusal no annotation of the undecided argument passes names none,
// nor does one of an argument undecided only inside a function type.
run!(
    undecided_argument_of_another_shape_widens,
    r#"{ let f = |x: 'a, y: 'a| -> 'a y; f(1, []) }"#,
    prints("[]");
    FuseExpect::Jit
);

run!(
    closed_arguments_of_two_struct_types_widen,
    r#"{
  let f = |x: 'a, y: 'a| -> 'a y;
  let k = |v: i64| -> i64 v;
  let w: [i64, null] = null;
  f({n: 1, k}, {n: w, k}).n
}"#,
    prints("null");
    FuseExpect::None
);

// A variable a callback holds widens across arguments; a writable
// reference stays invariant unless both arguments share its type.
run!(
    callback_variable_widens,
    r#"{
  let n: [u64, null] = null;
  let g = |x: 'a, f: fn(v: 'a) -> 'a, y: 'a| -> 'a f(y);
  g(u64:0, |v| v, n)
}"#,
    prints("null");
    FuseExpect::Jit
);

run!(
    writable_reference_variable_does_not_widen,
    r#"{
  let r: &mut u64 = &mut u64:0;
  let n: &mut [u64, null] = &mut null;
  let f = |x: &mut 'a, y: &mut 'a| -> &mut 'a y;
  f(r, n)
}"#,
    refused("type mismatch u64 does not contain [u64, null]");
    FuseExpect::None
);

run!(
    writable_reference_variable_annotated,
    r#"{
  let r: &mut [u64, null] = &mut u64:0;
  let n: &mut [u64, null] = &mut null;
  let f = |x: &mut 'a, y: &mut 'a| -> &mut 'a y;
  *f(r, n)
}"#,
    prints("null");
    FuseExpect::None
);

// What a formal's walk finds does not depend on the formals before it:
// `D<'b, 'a>` reaches `A<'a>` inside `D`'s own expansion, where an earlier
// `A<'a>` formal walks it outside, and either order of the two settles
// `'a` alike.
const RECURSIVE_TYPEDEFS: &str = "
  type A<'y> = [`A(D<'y, i64>), null];
  type D<'x, 'y> = [`D('x), `F(A<'y>), null];
  let a: A<i64> = null;
  let s: [i64, string] = 1;";

run!(
    widening_through_recursive_typedefs_after_their_part,
    format!(
        "{{ {RECURSIVE_TYPEDEFS} let d: D<string, i64> = null;
  let f = |y: A<'a>, x: D<'b, 'a>, z: 'a| -> 'a z;
  f(a, d, s) }}"
    ),
    prints("i64:1");
    FuseExpect::Jit
);

run!(
    widening_through_recursive_typedefs_before_their_part,
    format!(
        "{{ {RECURSIVE_TYPEDEFS} let d: D<string, i64> = null;
  let f = |x: D<'b, 'a>, y: A<'a>, z: 'a| -> 'a z;
  f(d, a, s) }}"
    ),
    prints("i64:1");
    FuseExpect::Jit
);

run!(
    argument_order_through_recursive_typedefs_ignores_formal_order,
    format!(
        "{{ {RECURSIVE_TYPEDEFS} let d: D<string, [i64, string]> = null;
  let f = |y: A<'a>, x: D<'b, 'a>, h: fn(v: 'a) -> i64| -> i64 1;
  let g = |x: D<'b, 'a>, y: A<'a>, h: fn(v: 'a) -> i64| -> i64 2;
  (f(a, d, |v| 1), g(d, a, |v| 1)) }}"
    ),
    prints("[i64:1, i64:2]")
);

// A generalized function's reference is its own instance from compile
// on: a call's argument types reach it through parens or a block
// before it typechecks, and must not bind the definition's cells.
const WRAPPED_POLY_REF_TWICE: &str = r#"
{
  let a = filter((array::flat_map), |x| true);
  let b = filter({ let z = 1; array::flat_map }, |x| true);
  let c = filter((array::flat_map), |x| true);
  (a([1], |x| [x, x]), b(["s"], |x| [x]), c([2], |x| [x]))
}
"#;

run!(wrapped_poly_ref_twice, WRAPPED_POLY_REF_TWICE, prints(r#"[[i64:1, i64:1], ["s"], [i64:2]]"#); FuseExpect::None);

const FORWARDED_POLY_REF_TWICE: &str = r#"
{
  let t = array::flat_map;
  let a = filter((t), |x| true);
  let b = filter({ let z = 1; t }, |x| true);
  (a([1], |x| [x, x]), b(["s"], |x| [x]))
}
"#;

run!(forwarded_poly_ref_twice, FORWARDED_POLY_REF_TWICE, prints(r#"[[i64:1, i64:1], ["s"]]"#); FuseExpect::None);

// `flat_map`'s callback returns the collection, never a bare element:
// whether to splice is never decided by a value's shape.
const FLAT_MAP_BARE_ELEMENT: &str = r#"
{
  let t: fn(a: Array<i64>, f: fn(x: i64) -> [i64, Array<i64>]) -> Array<i64> = array::flat_map;
  t([1, 2], |x| select x { 1 => x, n => [n, n] })
}
"#;

run!(flat_map_bare_element_refused, FLAT_MAP_BARE_ELEMENT, refused("type mismatch Array<'b: unbound> does not contain i64"); FuseExpect::None);

// A tuple callback result is refused.
const FLAT_MAP_TUPLE_REFUSED: &str = r#"
{
  let r = array::flat_map([1, 2], |x| (x, x * 10));
  r
}
"#;

run!(flat_map_tuple_refused, FLAT_MAP_TUPLE_REFUSED,
    refused("type mismatch Array<'b: unbound> does not contain (i64, i64)"); FuseExpect::None);

// A binding that is not generalized holds one instance: used twice, the
// second use meets cells the first linked. Unwritten, it is generic.
const WRITTEN_CALLBACK_IS_ONE_INSTANCE: &str = r#"
{
  let mut t = |x| [x, x];
  t <- never();
  (array::flat_map([1], t), array::flat_map(["s"], t))
}
"#;

run!(written_callback_is_one_instance, WRITTEN_CALLBACK_IS_ONE_INSTANCE,
    prints("[[i64:1, i64:1], [\"s\", \"s\"]]"); FuseExpect::None);

run!(a_generic_value_written_to_a_generic_binding, r#"
{
    let mut f = |x| x;
    let a = f("s");
    let h = |y| y;
    f <- h;
    f <- |z| z;
    str::len(a)
}
"#, is(Value::I64(1)); FuseExpect::Jit);

const UNWRITTEN_CALLBACK_IS_GENERIC: &str = r#"
{
  let t = |x| [x, x];
  (array::flat_map([1], t), array::flat_map(["s"], t))
}
"#;

run!(
    unwritten_callback_is_generic,
    UNWRITTEN_CALLBACK_IS_GENERIC,
    prints(r#"[[i64:1, i64:1], ["s", "s"]]"#)
);

// A callback typed body-first keeps a cell constrained to an array;
// `` [`Keep('b), null] `` holds it through `'b`.
const EXTRACTED_FILTER_MAP_CALLBACK: &str = r#"
{
  let tm = |x| `Keep([x, x]);
  array::filter_map([1, 2], tm)
}
"#;

run!(
    extracted_filter_map_callback,
    EXTRACTED_FILTER_MAP_CALLBACK,
    prints("[[i64:1, i64:1], [i64:2, i64:2]]")
);

// A callback's argument type holding another function's `'b` stays apart
// from the collection's own `'b`: type variables are cells, not names.
const SAME_NAMED_TVAR_IN_CALLBACK_ARG: &str = r#"
{
  let g = |x: 'b| x;
  let a = array::map([100, g, 3], |x| [x, 1]);
  let b = array::filter_map([100, array::find_map, 3], |x| `Keep([x, 1]));
  (array::len(a), array::len(b))
}
"#;

run!(same_named_tvar_in_callback_arg, SAME_NAMED_TVAR_IN_CALLBACK_ARG, prints("[i64:3, i64:3]"); FuseExpect::None);

// A call through any expression that reaches a parameter (parens, an
// alias) types against the definition's own cells: an open gate's
// signature is not generalized yet.
const PARAM_CALLED_THROUGH_AN_EXPRESSION: &str = r#"
{
  let m = |a, f: fn(x: 'a) -> 'b| -> Array<'b> array::map(a, |v| ((f))(v));
  let n = |a, f: fn(x: 'a) -> 'b| -> Array<'b> { let g = f; array::map(a, |v| g(v)) };
  (m([1, 2], |x| x * 2), n(["a"], |s| "[s]!"))
}
"#;

run!(
    param_called_through_an_expression,
    PARAM_CALLED_THROUGH_AN_EXPRESSION,
    prints(r#"[[i64:2, i64:4], ["a!"]]"#);
    FuseExpect::Jit
);

// A definition does not generalize a cell it shares with its environment:
// `x + y` gives `x` the outer `y`'s cell, so each call types `y` too, as
// the inline callback does.
const ENVIRONMENT_CELL_IS_NOT_GENERALIZED: &str = r#"
{
  let y = array::iter(never());
  let t = |x| x + y;
  let m = array::map([1], t);
  let z: string = y;
  z
}
"#;

run!(
    environment_cell_is_not_generalized,
    ENVIRONMENT_CELL_IS_NOT_GENERALIZED,
    refused("type mismatch string does not contain i64");
    FuseExpect::None
);

// So that definition is monomorphic: a second call at another type is
// refused where it is made.
run!(
    environment_cell_makes_the_definition_monomorphic,
    refused("cannot compute with [i64, f64]: both operands must be one numeric type"),
    "/test.gx" => r#"
        let y = array::iter(never());
        let t = |x| x + y;
        let result = (t(1), t(2.0))
    "#
; FuseExpect::None);

// A cell only the definition's body reaches is generalized when its
// gate closes, nested definitions included.
const CLOSED_DEFINITIONS_ARE_POLYMORPHIC: &str = r#"
{
  let f = |a| { let g = |x| (x, a); (g(1), g("s")) };
  let rec h = |x| x;
  let k: fn(x: 'a) -> 'a = |x| x;
  (f(1.0), f(true), h(1), h("s"), k(2), k("t"))
}
"#;

run!(closed_definitions_are_polymorphic, CLOSED_DEFINITIONS_ARE_POLYMORPHIC, prints(r#"[[[i64:1, f64:1.], ["s", f64:1.]], [[i64:1, true], ["s", true]], i64:1, "s", i64:2, "t"]"#); FuseExpect::Jit);

// A definition whose gate has not run yet (a submodule the interface
// declares first calls into its parent) is called at its declared
// scheme: each call copies its cells.
run!(
    call_before_the_definition_is_checked,
    prints(r#"[i64:1, "s"]"#),
    "/test.gx" => r#"
mod m;
let result = m::sub::both
"#,
    "/test/m.gxi" => r#"
val first: fn(a: Array<'r>) -> 'r;
mod sub;
"#,
    "/test/m.gx" => r#"
let first = |a: Array<'r>| -> 'r a[0]$;
"#,
    "/test/m/sub.gx" => r#"
use super::first;
let both = (first([1]), first(["s"]));
"#
; FuseExpect::Jit);

// A declared type variable is rigid in its definition's body: passing
// it where a concrete type is wanted is refused at the definition, for
// every 'r a caller could pick, not at the instance that picks one.
run!(
    rigid_argument_to_a_concrete_parameter,
    |v: Result<&Value>| matches!(v, Err(e) if format!("{e:#}").contains("i64 does not contain 'r")
        && !format!("{e:#}").contains("in the instance of")),
    "/test.gx" => r#"
        let g = |a: i64| 3;
        let f = |x: 'r| g(x);
        let result = f("a")
    "#
; FuseExpect::None);

// So is an annotation that would narrow it, and a concrete container.
run!(
    rigid_under_a_concrete_annotation,
    refused("i64 does not contain 'r"),
    "/test.gx" => r#"
        let f = |x: 'r| { let y: i64 = x; y };
        let result = 0
    "#
; FuseExpect::None);

run!(
    rigid_element_to_a_concrete_container,
    refused("type mismatch i64 does not contain 'r"),
    "/test.gx" => r#"
        let g = |a: Array<i64>| 3;
        let f = |x: Array<'r>| g(x);
        let result = 0
    "#
; FuseExpect::None);

// What holds 'r for every 'r still does: a union naming it, Any, or a
// constraint the parameter accepts.
run!(
    rigid_where_every_choice_fits,
    is(Value::I64(3)),
    "/test.gx" => r#"
        let anything = |a: Any| 1;
        let num = |a: Number| 1;
        let f = |x: 'r| -> ['r, null] { let o: ['r, null] = x; o };
        let g = |x: 'r| anything(x);
        let h = 'r: Number |x: 'r| num(x);
        let o = f("a");
        let result = g("a") + h(2) + h(1.5)
    "#
);

// A let annotation's same-named variables are one variable: the
// annotation claims `fn(x: 'a) -> 'a`, which `fn(string) -> bytes` is not.
run!(
    annotation_variable_is_one_variable,
    refused("type mismatch string does not contain bytes"),
    "/test.gx" => r#"
        let f: fn(x: 'a) -> 'a = buffer::from_string;
        let result = 0
    "#
; FuseExpect::None);

// A function value prints as its source (cold and warm alike:
// lang::image::a_restored_function_prints_its_source).
const FN_PRINTS_ITS_SOURCE: &str = r#"
{
  let f = |acc, x| str::len(x) + acc;
  "[f]"
}
"#;

run!(fn_prints_its_source, FN_PRINTS_ITS_SOURCE, |v: Result<&Value>| {
    matches!(v, Ok(Value::String(s)) if s.as_str() == "|acc, x| str::len(x) + acc")
}; FuseExpect::None);

// A `let` holds no value: it is a statement, never an element.
const LET_IN_VALUE_POSITION: &str = r#"
{
  let a = "s";
  let t = (let a = 3, 1);
  a
}
"#;

run!(let_in_value_position, LET_IN_VALUE_POSITION, refused("a let binding is not an expression"); FuseExpect::None);

// An instance's node can be born knowing a type its definition's check
// widened: the callback's `d.domain` is `string` in the instance, where
// the check unified its cell with `f`'s formal. The instance takes the
// narrower type; it refuses nothing its definition's check accepted.
run!(
    instance_node_narrower_than_its_row,
    r#"{
        let f = |x: [Array<i64>, string]| "ok";
        let rows = [{domain: "a"}, {domain: "b"}];
        array::map(rows, |d| f(d.domain))
    }"#,
    prints(r#"["ok", "ok"]"#)
);

// A binding that aliases a lambda resolves statically, annotated or not.
const LAMBDA_ALIAS_NATIVE: &str = r#"
{
  let f = |i: i64| i + 1;
  let h = f;
  let g: fn(i: i64) -> i64 = f;
  #[native]
  (h(1) + g(2))
}
"#;

run!(lambda_alias_native, LAMBDA_ALIAS_NATIVE, is(Value::I64(5)));

// An alias of a generalized function stays generic, parenthesized or not.
run!(
    parenthesized_alias_stays_generic,
    r#"{ let g = |x| x; let f = (g); (array::map([1], f), array::map(["s"], f)) }"#,
    prints(r#"[[i64:1], ["s"]]"#)
);

// A default that calls its own function and omits its own label is
// checked and built once: its inner call binds at run time, if it is
// ever taken.
run!(
    self_calling_default_checks_once,
    r#"{
    let n = 0;
    let rec f = |#a = select n > 0 { true => f(1), false => 0 }, b: i64| -> i64 a + b;
    f(1)
}"#,
    is(Value::I64(1))
);

// Functions gathered in an array, a map or an `any` meet, as a select's
// alternatives do: a call through one accepts each alike.
run!(
    gathered_functions_meet,
    r#"{
    let fs = [|x| x, |x| x + 1];
    let m = {"a" => |x| x, "b" => |x| x + 1};
    let g = m{"a"}$;
    let h = any(|x| x, |x| x + 1);
    let ks = [|x: i64| x * 2, |x| x];
    (array::map(fs, |f| f(1)), g(1), h(1), array::map(ks, |k| k(5)))
}"#,
    prints("[[i64:1, i64:2], i64:1, i64:1, [i64:10, i64:5]]");
    FuseExpect::None
);

// An alias a `<-` writes stays a dynamic call and follows the write.
const LAMBDA_ALIAS_WRITTEN: &str = r#"
{
  let f = |i: i64| i + 1;
  let mut h = f;
  h <- |i: i64| i * 10;
  filter(h(2), |v| v == 20)
}
"#;

run!(lambda_alias_written, LAMBDA_ALIAS_WRITTEN, is(Value::I64(20)); FuseExpect::None);

// A labeled default is its expression, read in the callee: at a callee's
// first dispatch after its root's first cycle it stands, so a sample on
// it has nothing to take, at an arm's first selection as at a rebind. The
// callee dispatched in the root's first cycle samples it.
async fn default_stands_at_a_later_first_dispatch(mode: Mode) -> Result<()> {
    let code = r#"{
        let d = 5;
        let f = |#k = d, x: i64| k ~ x;
        select array::iter([0, 1]) { 0 => 0, _ => f(10) }
    }"#;
    let (values, _) = run_delta(code, mode).await?;
    assert_eq!(as_i64s(&values), [0]);
    let code = r#"{
        let t = array::iter([0, 1]);
        let d = 5;
        let mut g = |#k = d, x: i64| k ~ x;
        g <- select t { 1 => |#k = d, x: i64| k ~ (x + 1), _ => never() };
        g(10)
    }"#;
    let (values, _) = run_delta(code, mode).await?;
    assert_eq!(as_i64s(&values), [10]);
    Ok(())
}

modes!(default_stands_at_a_later_first_dispatch);

// A fresh bind runs each omitted default once: a counting default in a
// collection callback reads 1 in every slot, in every mode.
const DEFAULT_RUNS_ONCE_PER_BIND: &str = r#"
{
    let f = |#n = count(1), x: i64| (x, n);
    array::map([1, 2, 3], |x| f(x))
}
"#;

run!(default_runs_once_per_bind, DEFAULT_RUNS_ONCE_PER_BIND, |v: Result<&Value>| {
    let pair = |x: i64| Value::Array([Value::I64(x), Value::I64(1)].into_iter().collect());
    matches!(v, Ok(Value::Array(a)) if a[..] == [pair(1), pair(2), pair(3)])
}; FuseExpect::Jit);

// A default that calls a trait method resolves in its definition's
// environment and is elaborated at every bind: a slot's and a recursive
// activation's.
const TRAIT_CALL_IN_A_DEFAULT: &str = r#"
{
    trait Show { val show: fn(self) -> string };
    impl Show for i64 { let show = |x| "int [x]" };
    let f = |#s = Show::show(5), x: i64| "[s]:[x]";
    let rec g = |#s = Show::show(5), x: i64| -> string select x { 0 => s, x => g(x - 1) };
    (array::map([1, 2], |x| f(x)), g(#s: "top", 1))
}
"#;

run!(trait_call_in_a_default, TRAIT_CALL_IN_A_DEFAULT, |v: Result<&Value>| {
    let s = |s: &str| Value::String(s.into());
    matches!(v, Ok(Value::Array(a))
        if a[0] == Value::Array([s("int 5:1"), s("int 5:2")].into_iter().collect())
            && a[1] == s("int 5"))
}; FuseExpect::Jit);

// A variable widens to each wider argument in turn, a formal holding two
// of them included.
const WIDEST_ARGUMENT_ANY_ORDER: &str = r#"
{
    let g = |a: ('x, 'y), b: ('x, 'y), c: ('x, 'y)| (a, b, c);
    let i: [i64, f64] = 1;
    g((1, 1), (i, 2), (3, i))
}
"#;

run!(widest_argument_any_order, WIDEST_ARGUMENT_ANY_ORDER, prints("[[i64:1, i64:1], [i64:1, i64:2], [i64:3, i64:1]]"); FuseExpect::Jit);

// Passing a function with a defaulted label through a function type that
// keeps it optional is refused: defaults are only allowed on direct calls.
const DEFAULT_THROUGH_A_NARROWER_FN_TYPE: &str = r#"
{
    let g = |#n: [i64, string] = "hello", x: i64| -> i64 x + 1;
    let h = |f: fn(?#n: i64, x: i64) -> i64| f(1);
    h(g)
}
"#;

run!(
    default_through_a_narrower_fn_type,
    DEFAULT_THROUGH_A_NARROWER_FN_TYPE,
    refused("defaults are only allowed on direct calls");
    FuseExpect::None
);

// Two lambdas in one array are one function type, and a call through an
// element may reach either: it judges both defaults against the label.
run!(array_defaults_of_two_types, r#"{
    let fs = [
        |#d = 1, x: i64| cast<string>(d)$,
        |#d = "q", x: i64| cast<string>(d)$
    ];
    fs[0]$(7)
}"#, prints("\"1\""); FuseExpect::None);

// The array's one member is a type of its own: a direct call of a named
// member still judges only that member's default.
run!(array_member_called_directly_keeps_its_default, r#"{
    let mut f1 = |#d = 1, x: i64| cast<string>(d)$;
    f1 <- never();
    let mut f2 = |#d = "q", x: i64| cast<string>(d)$;
    f2 <- never();
    let fs = [f1, f2];
    f1(7)
}"#, |v: Result<&Value>| matches!(v, Ok(Value::String(s)) if &**s == "1"); FuseExpect::None);

run!(array_member_beside_a_literal_called_directly, r#"{
    let mut f2 = |#d = "q", x: i64| cast<string>(d)$;
    f2 <- never();
    let fs = [|#d = 1, x: i64| cast<string>(d)$, f2];
    f2(7)
}"#, |v: Result<&Value>| matches!(v, Ok(Value::String(s)) if &**s == "q"); FuseExpect::None);

// Every lambda of a longer array is one member: the odd default is judged
// wherever it stands.
run!(array_defaults_of_three_odd_last, r#"{
    let fs = [
        |#d = 1, x: i64| cast<string>(d)$,
        |#d = 2, x: i64| cast<string>(d)$,
        |#d = "q", x: i64| cast<string>(d)$
    ];
    fs[0]$(7)
}"#, prints("\"1\""); FuseExpect::None);

run!(array_defaults_of_three_named, r#"{
    let mut f1 = |#d = 1, x: i64| cast<string>(d)$;
    f1 <- never();
    let mut f2 = |#d = "q", x: i64| cast<string>(d)$;
    f2 <- never();
    let mut f3 = |#d = 2, x: i64| cast<string>(d)$;
    f3 <- never();
    let fs = [f1, f3, f2];
    fs[0]$(7)
}"#, prints("\"1\""); FuseExpect::None);

// Each function keeps its own default, so the call's result holds both
// defaults' types.
run!(array_defaults_of_three_named_reach_the_result_refused, r#"{
    let mut f1 = |#d = 1, x: i64| d;
    f1 <- never();
    let mut f2 = |#d = "q", x: i64| d;
    f2 <- never();
    let mut f3 = |#d = 2, x: i64| d;
    f3 <- never();
    let fs = [f1, f3, f2];
    let r: i64 = fs[0]$(7);
    r
}"#, refused("i64 does not contain string"); FuseExpect::None);

// Met defaults are judged in the order the program writes them, though a
// struct literal compiles its fields sorted by name: `1` first, so `"q"` is
// refused, at a formal that hides the label and at a call that omits it.
run!(met_defaults_of_two_types_pass_a_formal, r#"{
    let s = {
        f: |#d = 1, x: i64| cast<string>(d)$,
        e: |#d = "q", x: i64| cast<string>(d)$,
        d: |#d = "q", x: i64| cast<string>(d)$,
        c: |#d = "q", x: i64| cast<string>(d)$,
        b: |#d = "q", x: i64| cast<string>(d)$,
        a: |#d = "q", x: i64| cast<string>(d)$
    };
    array::len([s.a, s.b, s.c, s.d, s.e, s.f])
}"#, prints("i64:6"); FuseExpect::None);

run!(met_defaults_of_two_types_each_taken_at_a_call, r#"{
    let s = {
        b: |#d = 1, x: i64| cast<string>(d)$,
        a: |#d = "q", x: i64| cast<string>(d)$
    };
    let f = select true { true => s.a, false => s.b };
    f(7)
}"#, prints("\"q\""); FuseExpect::None);

run!(met_defaults_of_two_types_reach_the_result_at_a_call_refused, r#"{
    let s = {
        b: |#d = 1, x: i64| d,
        a: |#d = "q", x: i64| d
    };
    let f = select true { true => s.a, false => s.b };
    let r: string = f(7);
    r
}"#, refused("string does not contain i64"); FuseExpect::None);

// A function the array is passed to may call through it, and each default
// is judged where that call leaves the label out.
run!(array_defaults_passed_on_need_no_annotation, r#"{
    let fs = [
        |#d = 1, x: i64| cast<string>(d)$,
        |#d = "q", x: i64| cast<string>(d)$
    ];
    array::len(fs)
}"#, prints("i64:2"); FuseExpect::None);

run!(array_defaults_passed_on_annotated, r#"{
    let fs: Array<fn(?#d: [i64, string], x: i64) -> string> = [
        |#d = 1, x: i64| cast<string>(d)$,
        |#d = "q", x: i64| cast<string>(d)$
    ];
    "[array::len(fs)] [fs[1]$(7)] [fs[0]$(7)]"
}"#, refused("defaults are only allowed on direct calls"); FuseExpect::None);

// Lambdas in the parts of a literal's elements meet as the elements' own
// lambdas do: a call through the part judges every default.
run!(nested_array_defaults_of_two_types, r#"{
    let fs = [
        [|#d = 1, x: i64| cast<string>(d)$],
        [|#d = "q", x: i64| cast<string>(d)$]
    ];
    fs[0]$[0]$(7)
}"#, prints("\"1\""); FuseExpect::None);

run!(nested_array_defaults_of_two_types_reach_the_result_refused, r#"{
    let fs = [
        [|#d = 1, x: i64| d],
        [|#d = "q", x: i64| d]
    ];
    let r: string = fs[0]$[0]$(7);
    r
}"#, refused("string does not contain i64"); FuseExpect::None);

run!(tuple_part_defaults_of_two_types, r#"{
    let fs = [
        ([(0, |#d = 1, x: i64| cast<string>(d)$)], 0),
        ([(1, |#d = "q", x: i64| cast<string>(d)$)], 1)
    ];
    fs[0]$.0[0]$.1(7)
}"#, prints("\"1\""); FuseExpect::None);

run!(select_of_structs_defaults_of_two_types, r#"{
    let i = 0;
    let s = select i {
        0 => {f: |#d = 1, x: i64| cast<string>(d)$},
        _ => {f: |#d = "q", x: i64| cast<string>(d)$}
    };
    s.f(7)
}"#, prints("\"1\""); FuseExpect::None);

// A read-only and a writable reference may be one value: a call through
// either reaches the functions behind both.
run!(select_of_mixed_references_defaults_of_two_types, r#"{
    let i = 0;
    let f1 = |#d = 1, x: i64| cast<string>(d)$;
    let mut f2 = |#d = "q", x: i64| cast<string>(d)$;
    let r = select i { 0 => &f1, _ => &mut f2 };
    (*r)(7)
}"#, prints("\"1\""); FuseExpect::None);

run!(nested_array_defaults_passed_on_need_no_annotation, r#"{
    let fs = [
        [|#d = 1, x: i64| cast<string>(d)$],
        [|#d = "q", x: i64| cast<string>(d)$]
    ];
    array::len(fs)
}"#, prints("i64:2"); FuseExpect::None);

run!(nested_array_defaults_of_one_type, r#"{
    let fs = [[|#d = 1, x: i64| d + x], [|#d = 2, x: i64| d * x]];
    "[fs[0]$[0]$(7)] [fs[1]$[0]$(7)] [fs[1]$[0]$(#d: 3, 7)]"
}"#, |v: Result<&Value>| matches!(v, Ok(Value::String(s)) if &**s == "8 14 21"); FuseExpect::None);

run!(nested_array_of_generic_lambdas, r#"{
    let fs = [[|x| x], [|y| y]];
    "[fs[0]$[0]$(1)] [fs[1]$[0]$(2)]"
}"#, |v: Result<&Value>| matches!(v, Ok(Value::String(s)) if &**s == "1 2"); FuseExpect::None);

// A select of structs of lambdas in a definition is one struct: each call
// of the definition instantiates the lambda it picks.
run!(select_of_structs_of_lambdas_in_a_definition, r#"{
    let mk = |b| select b { true => {f: |x| x}, false => {f: |y| y} };
    "[mk(true).f(1)] [mk(false).f("s")]"
}"#, |v: Result<&Value>| matches!(v, Ok(Value::String(s)) if &**s == "1 s"); FuseExpect::None);

// Calling a defaulted function extracted from a select pattern without the
// label is refused: defaults are only allowed on direct calls.
run!(select_of_optional_defaults_of_two_types, r#"{
    let i = 0;
    let j = 0;
    let o1 = select j { 0 => |#d = 1, x: i64| cast<string>(d)$, _ => null };
    let o2 = select j { 0 => |#d = "q", x: i64| cast<string>(d)$, _ => null };
    let o = select i { 0 => o1, _ => o2 };
    select o { null as _ => "n", f => f(7) }
}"#, prints("\"1\""); FuseExpect::None);

// A lambda beside a declared variable's optional callback takes the
// variable; one of a concrete type beside it is no one function.
run!(lambda_beside_a_generic_optional_callback, r#"{
    let g = |cb: [fn(x: 'a) -> 'a, null], v: 'a, b: bool| {
        let h = select b { true => cb, false => |x| x };
        select h { null as _ => v, f => f(v) }
    };
    "[g(|s: string| "[s]!", "k", true)] [g(null, 3, false)]"
}"#, |v: Result<&Value>| matches!(v, Ok(Value::String(s)) if &**s == "k! 3"); FuseExpect::None);

run!(concrete_lambda_beside_a_generic_optional_callback, r#"{
    let g = |cb: [fn(x: 'a) -> 'a, null], v: 'a, b: bool| {
        let h = select b { true => cb, false => |x: i64| x + 1 };
        select h { null as _ => 0, f => f(2) }
    };
    g(|s: string| "[s]!", "k", true)
}"#, refused("type mismatch 'a: unbound does not contain i64"); FuseExpect::None);

// A lambda beside an optional callback is the callback's instance.
run!(lambda_beside_an_optional_callback, r#"{
    let g = |cb: [fn(x: i64) -> i64, null], b: bool| {
        let h = select b { true => cb, false => |x| x + 1 };
        select h { null as _ => 0, f => f(2) }
    };
    "[g(null, false)] [g(|x| x * 10, true)] [g(null, true)]"
}"#, |v: Result<&Value>| matches!(v, Ok(Value::String(s)) if &**s == "3 20 0"); FuseExpect::None);

run!(array_defaults_with_declared_types, r#"{
    let fs = [
        |#d: [i64, string] = 1, x: i64| cast<string>(d)$,
        |#d: [i64, string] = "q", x: i64| cast<string>(d)$
    ];
    fs[1]$(7)
}"#, |v: Result<&Value>| matches!(v, Ok(Value::String(s)) if &**s == "q"); FuseExpect::None);

run!(array_defaults_of_one_type, r#"{
    let fs = [
        |#d = 1, x: i64| cast<string>(d)$,
        |#d = 2, x: i64| cast<string>(d)$
    ];
    fs[1]$(7)
}"#, |v: Result<&Value>| matches!(v, Ok(Value::String(s)) if &**s == "2"); FuseExpect::None);

// Passing a function with a defaulted label where a function type omits or
// keeps optional that label is refused: defaults are only allowed on direct
// calls.
const DEFAULT_HIDDEN_BY_A_FN_TYPE: &str = r#"
{
    let g = |#x = 4096, y| x == y;
    let apply = |h: fn(y: string) -> bool| h("seven");
    apply(g)
}
"#;

run!(
    default_hidden_by_a_fn_type,
    DEFAULT_HIDDEN_BY_A_FN_TYPE,
    refused("defaults are only allowed on direct calls");
    FuseExpect::None
);

run!(default_hidden_by_an_annotation, r#"
{
    let g = |#x = 4096, y| x == y;
    let h: fn(y: string) -> bool = g;
    h("seven")
}
"#, refused("defaults are only allowed on direct calls"); FuseExpect::None);

run!(default_hidden_by_a_field, r#"
{
    type T = {f: fn(y: string) -> bool};
    let t: T = {f: |#x = 4096, y| x == y};
    (t.f)("seven")
}
"#, refused("defaults are only allowed on direct calls"); FuseExpect::None);

run!(default_hidden_by_a_connect, r#"
{
    let f = |#x = 1, y| x == y;
    let g = |y: string| y == "s";
    let mut pick: fn(y: string) -> bool = g;
    pick <- f;
    pick("s")
}
"#, refused("defaults are only allowed on direct calls"); FuseExpect::None);

run!(default_kept_by_a_bare_with_update, r#"
{
    let f = 'a: Number + Singleton |#d: 'a = 5, x: 'a| x + d;
    let s = {h: |x: f64| x};
    let s2 = {s with h: f};
    (s2.h)(#d: 2.5, 1.5)
}
"#, prints("f64:4."); FuseExpect::None);

run!(default_hidden_by_a_reference_write, r#"
{
    let f = 'a: Number + Singleton |#d: 'a = 5, x: 'a| x + d;
    let mut g = |x: f64| x;
    let r = &mut g;
    *r <- f;
    let h = *r;
    h(1.5)
}
"#, refused("cannot compute with [i64, f64]: both operands must be one numeric type"); FuseExpect::None);

run!(default_hidden_by_a_return_type, r#"
{
    let f = 'a: Number + Singleton |#d: 'a = 5, x: 'a| x + d;
    let mk = |u: i64| -> fn(x: f64) -> f64 f;
    let h = mk(0);
    h(1.5)
}
"#, refused("defaults are only allowed on direct calls"); FuseExpect::None);

run!(default_behind_a_typedef_return_type_written, r#"
{
    type W<'z> = {cb: fn(?#d: 'z, x: i64) -> string, n: i64};
    let mk = |j: i64| -> W<i64> {cb: |#d = 1, x: i64| cast<string>(d)$, n: 1};
    let w = mk(0);
    w.cb(7)
}
"#, refused("defaults are only allowed on direct calls"); FuseExpect::None);

run!(default_decides_a_written_bindings_label, r#"
{
    let mut v: fn(?#d: 'q, x: i64) -> string = never();
    v <- |#d = "q", x: i64| cast<string>(d)$;
    v(7)
}
"#, refused("defaults are only allowed on direct calls"); FuseExpect::None);

run!(default_of_another_type_written_beside_a_null_no_call_omits, r#"
{
    let j = 0;
    let mut o = select j { 0 => |#d = 1, x: i64| cast<string>(d)$, _ => null };
    o <- once(j) ~ |#d = "q", x: i64| cast<string>(d)$;
    select o { null as _ => "n", f => f(#d: "z", 7) }
}
"#, prints("\"z\""); FuseExpect::None);

run!(default_of_another_type_written_to_a_select_of_one, r#"
{
    let j = 0;
    let mut o = select j { 0 => |#d = 1, x: i64| cast<string>(d)$, _ => never() };
    o <- once(j) ~ |#d = "q", x: i64| cast<string>(d)$;
    o(7)
}
"#, prints("\"1\""); FuseExpect::None);

run!(default_of_another_type_written_after_a_select_met_them, r#"
{
    let j = 0;
    let mut o = select j { 0 => |#d = 1, x: i64| cast<string>(d)$, _ => null };
    let p = select j { 0 => |#d = "q", x: i64| cast<string>(d)$, _ => null };
    let either = select j { 0 => o, _ => p };
    o <- once(j) ~ p;
    select o { null as _ => "n", f => f(#d: "z", 7) }
}
"#, prints("\"z\""); FuseExpect::None);

run!(default_behind_a_callbacks_return, r#"
{
    let app = |f: fn(j: i64) -> fn(?#d: 'z, x: i64) -> string| f(0)(7);
    app(|j: i64| |#d = 1, x: i64| cast<string>(d)$)
}
"#, refused("defaults are only allowed on direct calls"); FuseExpect::None);

// A default that calls a function returning a union of members holding
// open cells builds as the call does in a body.
run!(a_default_reading_a_union_result_of_open_members, r#"
{
    let view = |done: bool| select done {
        true => {a: 1, notes: []},
        false => {a: 2, notes: []}
    };
    let w = |#d = view(false).a, x: i64| x + d;
    w(1)
}
"#, prints("i64:3"); FuseExpect::Jit);

run!(a_default_calling_one_of_two_functions, r#"
{
    let w = |#d = { let pick = |c, a, b| select c { true => a, false => b };
                    let f = |x: i64| x; pick(false, f, f)(1) }, x: i64| x + d;
    w(1)
}
"#, prints("i64:2"); FuseExpect::Jit);

run!(default_under_a_bodys_annotation_in_a_seqs_steps, r#"
{
    let mk = |t: 'a| {
        let v: fn(?#d: 'q, x: i64) -> string = |#d = t, x: i64| cast<string>(d)$;
        v
    };
    seq { let a = mk(1)(7); let b = mk("z")(8); "[a] [b]" }
}
"#, |v: Result<&Value>| matches!(v, Ok(Value::String(s)) if &**s == "1 z"); FuseExpect::Jit);

run!(default_under_a_bodys_annotation_per_element, r#"
{
    let mk = |t: 'a| {
        let v: fn(?#d: 'q, x: i64) -> string = |#d = t, x: i64| cast<string>(d)$;
        v
    };
    "[array::map([1, 2], |x| mk(x)(7))] [array::map(["a", "b"], |x| mk(x)(8))]"
}
"#, |v: Result<&Value>| matches!(v, Ok(Value::String(s)) if &**s == r#"["1", "2"] ["a", "b"]"#); FuseExpect::None);

run!(default_holding_a_defaulted_fn, r#"
{
    let f = |#w: fn(?#d: 'z, x: i64) -> string = |#d = 1, x: i64| cast<string>(d)$, x: i64| w(x);
    f(7)
}
"#, refused("defaults are only allowed on direct calls"); FuseExpect::None);

run!(default_behind_an_abstract_constructor, r#"
{
    type C<'z> = Abstract<fn(?#d: 'z, x: i64) -> string>;
    let c = C(|#d = 1, x: i64| cast<string>(d)$);
    c.0(7)
}
"#, refused("defaults are only allowed on direct calls"); FuseExpect::None);

const DEFAULT_HIDDEN_BY_A_CALLBACK: &str = r#"
{
    let scale = |#by = 2, x| x * by;
    array::map([1.5, 2.5], scale)
}
"#;

run!(
    default_hidden_by_a_callback,
    DEFAULT_HIDDEN_BY_A_CALLBACK,
    refused("defaults are only allowed on direct calls");
    FuseExpect::None
);

// Elaboration of callback builtins (`filter`, `array::group`, ...) checks
// synthetic calls against already-checked types, so a defaulted-label
// function carried as data (for example in a raised error payload) is not
// refused during build.
run!(
    defaulted_label_in_callback_throws,
    r#"{
        let c = array::iter([1, 2, 3]);
        let mut r: [null, `Caught] = null;
        {
            catch(e) r <- e ~ `Caught;
            filter(c, |v| select v { 2 => error(v ~ { let x = 0; dbg })?, _ => true })
        };
        r$
    }"#,
    prints("\"Caught\"");
    FuseExpect::Jit
);

run!(
    defaulted_label_in_group_callback_throws,
    r#"{
        let mut r: [null, `Caught] = null;
        {
            catch(e) r <- e ~ `Caught;
            array::group(0, |n, x| error(x ~ { let y = 0; dbg })?)
        };
        r$
    }"#,
    prints("\"Caught\"");
    FuseExpect::Jit
);

// Core trait hooks (`Eq`, `Ord`, `Display`, `Cast`) on an abstract value
// carrying a defaulted-label function must build and dispatch to the impls
// rather than failing elaboration and falling back to representation semantics.
run!(
    defaulted_label_abstract_core_trait_hooks,
    r#"{
        type B<'a> = Abstract<'a>;
        impl<'a: Any> Eq for B<'a> { let eq = |a, b| true };
        impl<'a: Any> Ord for B<'a> { let cmp = |a, b| `Equal };
        impl<'a: Any> Display for B<'a> { let fmt = |b| "HOOK" };
        impl<'a: Any> Cast for B<'a> {
            let to_value = |b| 5;
            let from_value = |v| error(`InvalidCast("no"))
        };
        let v = B(|#d = 1, x: i64| x + d);
        let w = B(|#d = 1, x: i64| x - d);
        let a: Any = v;
        let b: Any = w;
        "[v == w] [map::len({a => 1, b => 2})] [v] [cast<i64>(a)$]"
    }"#,
    prints("\"true 1 HOOK 5\"");
    FuseExpect::None
);

// Generic impl head matching (`match_head`) accepts abstract values carrying
// defaulted-label functions, both direct lambdas and typedef-annotated bindings.
run!(
    defaulted_label_abstract_generic_trait_impl,
    r#"{
        type B<'a> = Abstract<'a>;
        type F = fn(?#k: i64, x: i64) -> i64;
        trait T { val m: fn(self) -> i64 };
        impl<'a: Any> T for B<'a> { let m = |s| 7 };
        let h: F = |#k: i64 = 10, x: i64| x + k;
        (T::m(B(|#d = 1, x: i64| x + d)), T::m(B(h)))
    }"#,
    prints("[i64:7, i64:7]");
    FuseExpect::Jit
);

// Solver cycle re-checks and inferred cell fixing do not refuse defaulted-label
// functions as infinite types or higher-order optional-default writes.
run!(
    defaulted_label_cycle_in_mut_bind_and_fold,
    r#"{
        let mut f = |#d = 1, x: i64| x + d;
        f <- once(f);
        let mut a = |#d = 1, x: i64| x + d;
        let g = |z: i64| {
            let mut b = a;
            b <- a;
            b
        };
        let folded = array::fold([1, 2], |#d = 1, x: i64| x + d, |acc, x| acc);
        let _ = array::fold([1, 2], dbg, |acc, x| acc);
        (f(1), g(0)(2), folded(2))
    }"#,
    prints("[i64:2, i64:3, i64:3]");
    FuseExpect::None
);

// A mutable lambda cycling through `once(f)` inside a generic maker called
// from another generic function must not fail cycle re-checking when the
// outer scheme seals the lambda's parameter/return cells.
run!(
    generic_mut_lambda_cycle_through_generic_call,
    r#"{
        let make = |start| {
            let mut f = |x| (start, x);
            f <- once(f);
            f
        };
        let go = |n: i64| make("a")(n);
        go(1)
    }"#,
    prints("[\"a\", i64:1]");
    FuseExpect::None
);

// Same cycle routed through a wider nullable mutable binding and back via
// select exercises `relate_fn` seeing a sealed signature related to itself.
run!(
    generic_mut_lambda_nullable_cycle_through_generic_call,
    r#"{
        let make = |start| {
            let mut f = |x| (start, x);
            let mut h = null;
            h <- any(once(f), null);
            f <- select h { null as _ => never(), g => g };
            f
        };
        let go = |n: i64| make("a")(n);
        go(1)
    }"#,
    prints("[\"a\", i64:1]");
    FuseExpect::None
);

// Siblings that reach one ordered queuefn wrapper keep their serial
// order when the fields, arguments or operands would fork.
const ORDERED_SIBLINGS_STAY_SERIAL: &str = r#"
{
    let clk = sys::time::timer(duration:1.ms, true);
    let mut n = 0;
    n <- clk ~ n + 1;
    let mut fields: Array<i64> = [];
    let mut args: Array<i64> = [];
    let mut operands: Array<i64> = [];
    let qf = queuefn(#clock: clk, |x: i64| -> i64 { fields <- x ~ array::push(fields, x); x });
    let qa = queuefn(#clock: clk, |x: i64| -> i64 { args <- x ~ array::push(args, x); x });
    let qo = queuefn(#clock: clk, |x: i64| -> i64 { operands <- x ~ array::push(operands, x); x });
    let f = |a: i64, b: i64, c: i64, d: i64, e: i64, g: i64| -> i64 a + b + c + d + e + g;
    let t = (qf(1), qf(2), qf(3), qf(4), qf(5), qf(6));
    let s = f(qa(1), qa(2), qa(3), qa(4), qa(5), qa(6));
    let o = ((qo(1) + qo(2)) + (qo(3) + qo(4))) + (qo(5) + qo(6));
    select n { x if x > 9 => (fields, args, operands), _ => never() }
}
"#;

run!(ordered_siblings_stay_serial, ORDERED_SIBLINGS_STAY_SERIAL, |v: Result<&Value>| {
    let seq = || Value::Array((1..=6).map(Value::I64).collect());
    matches!(v, Ok(Value::Array(a)) if a[..] == [seq(), seq(), seq()])
}; FuseExpect::Jit);

// Slots that reach one ordered queuefn wrapper keep their serial order.
const ORDERED_SLOTS_STAY_SERIAL: &str = r#"
{
    let mut i = 0;
    let clock = sys::time::timer(duration:1.ms, true);
    i <- clock ~ i + 1;
    let q = queuefn(#clock: clock, |x: i64| -> i64 x);
    let r = array::map(array::init(16, |j| j), |x| (q(x) ~ i, x));
    select i {
        n if n > 20 => array::find(array::init(15, |j| j), |j| r[j + 1]$.0 < r[j]$.0),
        _ => never()
    }
}
"#;

run!(ordered_slots_stay_serial, ORDERED_SLOTS_STAY_SERIAL, |v: Result<&Value>| {
    matches!(v, Ok(Value::Null))
}; FuseExpect::Jit);

// Slots whose callback changes to one that calls an ordered builtin run
// in order from the cycle it changes: the queue sees its calls in slot
// order.
const ORDERED_SLOTS_AFTER_A_CALLBACK_CHANGE: &str = r#"
{
    let clk = sys::time::timer(duration:1.ms, true);
    let mut n = 0;
    n <- clk ~ n + 1;
    let mut got: Array<i64> = [];
    let pop = clk ~! select n { k if k >= 3 => true, _ => never() };
    let q = queuefn(#clock: pop, |x: i64| -> i64 { got <- x ~ array::push(got, x); x });
    let g1 = |x: i64| -> i64 x;
    let g2 = |x: i64| -> i64 q(x);
    let f = select n { k if k < 3 => g1, _ => g2 };
    let r = array::map(array::init(8, |j| j + 100 * n), f);
    select n {
        k if k > 20 => (
            got[0]$,
            array::find(array::init(9, |j| j), |j| got[j + 1]$ < got[j]$)
        ),
        _ => never()
    }
}
"#;

run!(
    ordered_slots_after_a_callback_change,
    ORDERED_SLOTS_AFTER_A_CALLBACK_CHANGE,
    prints("[i64:300, null]");
    FuseExpect::Jit
);

// A lambda two definitions deep reads the outermost one's cells renamed
// through every enclosing instance.
const NESTED_TWO_DEEP: &str = r#"
{
    let outer = |d, s: string| {
        let middle = |y: string| {
            let inner = |z: string| str::parse(z)$ == d;
            inner(y)
        };
        middle(s)
    };
    (outer(1.0, "1"), outer(7, "7"))
}
"#;

run!(nested_two_deep, NESTED_TWO_DEEP, refused("must be known here, an operation reads it to know what to make"); FuseExpect::None);

// Passing a builtin with a defaulted label where the site's function type
// omits the label is refused: defaults are only allowed on direct calls.
const BUILTIN_BOUND_WITHOUT_ITS_DEFAULT: &str = r#"
{
    let apply = |f: fn(a: Array<i64>) -> Array<i64>, a: Array<i64>| f(a);
    apply(array::rotate, [1, 2, 3])
}
"#;

run!(
    builtin_bound_without_its_default,
    BUILTIN_BOUND_WITHOUT_ITS_DEFAULT,
    refused("defaults are only allowed on direct calls");
    FuseExpect::None
);

// A builtin's variadic type is written like its other types: a trait
// parameter in a function type there is refused as it is elsewhere.
const BUILTIN_VARIADIC_TRAIT: &str = r#"
{
    let f = |a: i64, @args: fn(x: Eq) -> i64| -> Any 'core_all;
    let r = f(0, |x| 1, |x| 2);
    0
}
"#;

run!(
    builtin_variadic_trait,
    BUILTIN_VARIADIC_TRAIT,
    refused("stands only as a definition's signature");
    FuseExpect::None
);

// A builtin binding in a collection callback: forked slots each compile it,
// and the binding is entered once.
const BUILTIN_BOUND_IN_FORKED_SLOTS: &str = r#"
array::map([1, 2], |x: i64| {
    let f = |a: fn(x: i64) -> i64, @args: fn(x: i64) -> i64| -> Any 'core_all;
    let r = f(|y| y, |y| y);
    x
})
"#;

run!(builtin_bound_in_forked_slots, BUILTIN_BOUND_IN_FORKED_SLOTS, |v: Result<&Value>| matches!(
    v,
    Ok(Value::Array(a)) if &a[..] == [Value::I64(1), Value::I64(2)]
); FuseExpect::None);

// An abstract type whose representation names itself, defined in a
// function body: each instance defines it again, the same.
const RECURSIVE_ABSTRACT_IN_A_BODY: &str = r#"
{
    let f = |x: i64| {
        type N = Abstract<[`Cons(i64, N), `Nil]>;
        let a = N(`Cons(x, N(`Nil)));
        a == N(`Cons(1, N(`Nil)))
    };
    (f(1), f(2))
}
"#;

run!(recursive_abstract_in_a_body, RECURSIVE_ABSTRACT_IN_A_BODY, |v: Result<&Value>| matches!(
    v,
    Ok(Value::Array(a)) if &a[..] == [Value::Bool(true), Value::Bool(false)]
); FuseExpect::Jit);

// A parametric abstract type in a function body: each instance's
// representation is written over the definition's own formals.
run!(
    parametric_abstract_in_a_body,
    r#"{
        let f = |b: i64| {
            type B<'p> = Abstract<'p>;
            let x = B(b);
            x.0 + 1
        };
        (f(1), f(2))
    }"#,
    |v: Result<&Value>| matches!(
        v,
        Ok(Value::Array(a)) if &a[..] == [Value::I64(2), Value::I64(3)]
    )
);

// An abstract type whose representation names a typedef its block
// declares after it, in a function body: each instance compares the
// representation once both are declared.
run!(
    abstract_naming_a_later_typedef_in_a_body,
    r#"{
        let f = |x: i64| {
            type N = Abstract<[`C(M), `Nil]>;
            type M = [N, i64];
            N(`C(x)) == N(`C(1))
        };
        (f(1), f(2))
    }"#,
    |v: Result<&Value>| matches!(
        v,
        Ok(Value::Array(a)) if &a[..] == [Value::Bool(true), Value::Bool(false)]
    )
);

// The representation's `M` is the body's own, which shadows the block's:
// a static call's instance and each slot of a run-time bind declare N
// again before that `M`, and take it.
run!(
    abstract_naming_a_shadowing_typedef_in_a_body,
    r#"{
        type M = i64;
        let f = |x: i64| {
            type N = Abstract<[`C(M), `Nil]>;
            type M = string;
            select N(`C("[x]")) { N(`C(s)) => s, N(`Nil) => "nil" }
        };
        (f(1), array::map([2, 3], f))
    }"#,
    |v: Result<&Value>| match v {
        Ok(Value::Array(t)) => match &t[..] {
            [Value::String(a), Value::Array(b)] => {
                &**a == "1"
                    && matches!(&b[..], [Value::String(x), Value::String(y)]
                        if &**x == "2" && &**y == "3")
            }
            _ => false,
        },
        _ => false,
    }
);

run!(
    abstract_naming_a_shadowing_typedef_in_a_body_refuses_the_outer,
    r#"{
        type M = i64;
        let f = |x: i64| {
            type N = Abstract<[`C(M), `Nil]>;
            type M = string;
            select N(`C(x)) { N(`C(s)) => s, N(`Nil) => "nil" }
        };
        f(1)
    }"#,
    refused("does not contain `C(i64)")
);

// A generic lambda literal a function body uses at one type: each instance
// of the body types the literal as the definition's check did, its
// quantifier decided.
run!(
    a_body_lambdas_quantifier_decided_by_its_use,
    r#"{
        let f = |x: i64| { let l: fn(s: f64) -> f64 = 'a: Number |s: 'a| -> 'a s; l(1.5) };
        f(1)
    }"#,
    is(Value::F64(1.5))
);

run!(
    a_body_lambdas_quantifier_decided_through_an_array,
    r#"{
        let g = |a: Array<'q>| array::len(a);
        let f = |x: i64| g(['a: Number |#start: 'a = 0.0| -> 'a start]);
        f(1)
    }"#,
    refused("cannot be generalized");
    FuseExpect::None
);

const DEFAULT_OF_A_BOUNDED_PARAMETER: &str = r#"
{
    let scale = |k| {
        let mul = |#by = k, x| x * by;
        mul(3)
    };
    scale(2)
}
"#;

run!(default_of_a_bounded_parameter, DEFAULT_OF_A_BOUNDED_PARAMETER,
    prints("i64:6"); FuseExpect::Jit);

run!(default_of_a_closed_bounded_parameter, r#"{
    let scale = |k: i64| {
        let mul = |#by = k, x| x * by;
        mul(3)
    };
    scale(2)
}"#, is(Value::I64(6)); FuseExpect::Jit);

const DEFAULT_FROM_THE_ENVIRONMENT: &str = r#"
{
    let mut d = never();
    let f = 'a: Number |#x: 'a = d, y: 'a| [x, y];
    d <- 2;
    (f(3), d + 1)
}
"#;

run!(
    default_from_the_environment,
    DEFAULT_FROM_THE_ENVIRONMENT,
    refused("a generic function cannot capture `d` whose type is not yet decided: annotate `d` where it is bound");
    FuseExpect::None
);

// A destructuring let that rebinds a builtin-bound name forgets the
// builtin: the call reaches the new function.
const DESTRUCTURING_REBINDS_A_BUILTIN: &str = r#"
{
    let slen = |s: string| -> i64 'str_len;
    let (slen, k) = (|s: string| -> i64 42, 0);
    let f = |s: string| slen(s);
    f("abc")
}
"#;

run!(destructuring_rebinds_a_builtin, DESTRUCTURING_REBINDS_A_BUILTIN, |v: Result<&Value>| {
    matches!(v, Ok(Value::I64(42)))
}; FuseExpect::None);

// A site whose function changes binds the new definition over its quiet
// arguments as they stand: `x` fired once, at init.
async fn rebind_reads_quiet_args(mode: Mode) -> Result<()> {
    let (values, _) = run_delta(
        r#"{
            let t = array::iter([0, 1]);
            let x = 5;
            let f = select t { 0 => |v| v + 1, _ => |v| v * 10 };
            f(x)
        }"#,
        mode,
    )
    .await?;
    assert_eq!(as_i64s(&values), vec![6, 50]);
    Ok(())
}

modes!(rebind_reads_quiet_args);

// A default whose parameter's type nests a declared variable fits some
// instance of it; each omitting call checks it with its own.
const NESTED_TVAR_DEFAULT: &str = r#"
{
  let f = |#x: Array<'a> = [1], y: 'a| -> 'a y;
  let g = 'a: Number + Singleton |#x: Array<'a> = [1], y: 'a| -> 'a array::fold(x, y, |a, b| a + b);
  "[f(2)] [f(#x: ["s"], "t")] [g(3)] [g(#x: [1.5], 2.0)]"
}
"#;

run!(nested_tvar_default, NESTED_TVAR_DEFAULT, |v: Result<&Value>| {
    matches!(v, Ok(Value::String(s)) if &**s == "2 t 4 3.5")
});

const NESTED_TVAR_DEFAULT_REFUSED: &str = r#"
{
  let f = |#x: Array<'a> = [1], y: 'a| -> 'a y;
  f("s")
}
"#;

run!(
    nested_tvar_default_widens,
    NESTED_TVAR_DEFAULT_REFUSED,
    prints("\"s\"");
    FuseExpect::Jit
);

/// An embedder bounds the activations its runtime holds: a node-walked
/// recursion without end aborts the runtime at the budget, where it would
/// otherwise fill memory, and the count follows the program.
/// `code` under a 2000-activation budget, built with `flags`: the runtime
/// stops it there, holding `live` activations.
async fn budget_stops(
    flags: enumflags2::BitFlags<graphix_compiler::CFlag>,
    code: &str,
    live: std::ops::Range<u64>,
) -> anyhow::Result<()> {
    use graphix_package_core::testing::{HANG_GUARD, TestCtx, config};
    let (tx, _rx) = tokio::sync::mpsc::channel(10);
    let ctx =
        TestCtx::start(config(tx, &crate::TEST_REGISTER, vec![], |_| {})?.flags(flags))
            .await?;
    ctx.rt.control().set_activation_budget(2000);
    ctx.rt.compile(arcstr::ArcStr::from(code)).await?;
    let deadline = tokio::time::Instant::now() + HANG_GUARD;
    while !ctx.rt.budget_aborted() && tokio::time::Instant::now() < deadline {
        tokio::time::sleep(std::time::Duration::from_millis(20)).await;
    }
    assert!(ctx.rt.budget_aborted(), "the runaway recursion was not stopped");
    let held = ctx.rt.control().live_activations();
    assert!(live.contains(&held), "{held} live activations");
    ctx.shutdown().await;
    Ok(())
}

/// The node-walk counts a recursion's calls.
#[tokio::test(flavor = "multi_thread")]
async fn activation_budget_stops_a_runaway_recursion() -> anyhow::Result<()> {
    budget_stops(
        graphix_compiler::CFlag::FusionDisabled.into(),
        r#"{
            let rec go = |n: i64, acc: string| -> string select n { 0 => acc, _ => go(n - 1, "x") };
            go(-1, "x")
        }"#,
        2000..10_000,
    )
    .await
}

/// A fused non-tail recursion counts its kernel blocks.
#[tokio::test(flavor = "multi_thread")]
async fn activation_budget_stops_a_fused_runaway_recursion() -> anyhow::Result<()> {
    budget_stops(
        Default::default(),
        r#"{
            let rec f = |n: i64| -> i64 select n { 0 => 0, _ => n + f(n - 1) };
            #[native] f(-1)
        }"#,
        2000..10_000,
    )
    .await
}

/// A native tail loop holds one activation and queues what it raises: the
/// queue counts.
#[tokio::test(flavor = "multi_thread")]
async fn activation_budget_stops_a_fused_runaway_loop_that_raises() -> anyhow::Result<()>
{
    budget_stops(
        Default::default(),
        r#"{
            let e: Result<i64, `E> = error(`E);
            let mut caught = 0;
            catch(x) caught <- x ~ 1;
            #[tail_recursive]
            let rec f = |n: i64, acc: i64| -> i64 {
                let k = e?;
                select n { 0 => acc + k, _ => f(n * 1, acc + n) }
            };
            f(3, 0)
        }"#,
        0..100,
    )
    .await
}

/// Runaway recursion that allocates fresh closures per frame counts each
/// closure against the activation budget.
#[tokio::test(flavor = "multi_thread")]
async fn activation_budget_stops_closure_heavy_runaway_recursion() -> anyhow::Result<()> {
    budget_stops(
        Default::default(),
        r#"{
            let rec f = |n: i64| -> i64 {
                let g = |#d = select n {
                    0 => 0,
                    _ => n + f(n - (|_: i64| { let h = |_: i64| 1; f(7) })(0))
                }, x: i64| d;
                g(0)
            };
            f(10)
        }"#,
        2000..15_000,
    )
    .await
}

/// Outlined `#[parallel(64)]` chunks share one deferred-effect counter against
/// the runtime's activation budget, so splitting a raising loop across small
/// chunks still aborts at the budget instead of bypassing it.
#[tokio::test(flavor = "multi_thread")]
async fn activation_budget_stops_parallel_raising_loop() -> anyhow::Result<()> {
    use graphix_package_core::testing::{HANG_GUARD, TestCtx, config};
    for par in [graphix_compiler::ParMode::Off, graphix_compiler::ParMode::Force] {
        let (tx, _rx) = tokio::sync::mpsc::channel(10);
        let ctx =
            TestCtx::start(config(tx, &crate::TEST_REGISTER, vec![], |_| {})?).await?;
        ctx.rt.control().set_par_mode(par);
        ctx.rt.control().set_activation_budget(2000);
        ctx.rt
            .compile(arcstr::ArcStr::from(
                r#"{
                    let mut raised = 0;
                    catch(e) raised <- e ~ (raised + 1);
                    let _ = #[parallel(64)] array::map(array::init(5000, |i| i), |x| {
                        let e: [i64, Error<i64>] = error(x);
                        e? + x
                    });
                    raised
                }"#,
            ))
            .await?;
        let deadline = tokio::time::Instant::now() + HANG_GUARD;
        while !ctx.rt.budget_aborted() && tokio::time::Instant::now() < deadline {
            tokio::time::sleep(std::time::Duration::from_millis(20)).await;
        }
        assert!(ctx.rt.budget_aborted(), "par={par:?} did not stop at activation budget");
        ctx.shutdown().await;
    }
    Ok(())
}

/// Outlined `#[parallel(64)]` chunks do not double-count raises on merge, and
/// sibling forked kernels each under budget do not falsely trip the budget.
#[tokio::test(flavor = "multi_thread")]
async fn parallel_raising_loops_under_budget_complete() -> anyhow::Result<()> {
    use graphix_package_core::testing::{HANG_GUARD, TestCtx, config};
    let (tx, mut rx) = tokio::sync::mpsc::channel(128);
    let ctx = TestCtx::start(config(tx, &crate::TEST_REGISTER, vec![], |_| {})?).await?;
    ctx.rt.control().set_par_mode(graphix_compiler::ParMode::Force);
    ctx.rt.control().set_activation_budget(2000);
    let comp = ctx
        .rt
        .compile(arcstr::ArcStr::from(
            r#"{
                let mk = |n: i64| {
                    let mut raised = 0;
                    catch(e) raised <- e ~ (raised + 1);
                    let _ = #[parallel(64)] array::map(array::init(n, |i| i), |x| {
                        let e: [i64, Error<i64>] = error(x);
                        e? + x
                    });
                    select raised { k if k == n => k, _ => never() }
                };
                mk(1200) + mk(1200)
            }"#,
        ))
        .await?;
    let id = comp.exprs.last().unwrap().id;
    let deadline = tokio::time::Instant::now() + HANG_GUARD;
    let mut got = None;
    while tokio::time::Instant::now() < deadline && got.is_none() {
        let Some(batch) =
            tokio::time::timeout(std::time::Duration::from_secs(5), rx.recv()).await?
        else {
            break;
        };
        for ev in batch.iter() {
            if let graphix_compiler::rt::GXEvent::Updated(eid, v) = ev
                && *eid == id
            {
                got = Some(v.clone());
            }
        }
    }
    assert!(!ctx.rt.budget_aborted(), "under-budget sibling kernels falsely aborted");
    assert_eq!(got, Some(Value::I64(2400)));
    ctx.shutdown().await;
    Ok(())
}

// A sampled function value is written without parens: a lambda is the last
// operand of its chain.
run!(lambda_sampled_on_a_trigger, r#"{
  let t = 1;
  let mut f = |x: i64| x * 10;
  f <- t ~ |x: i64| x + 1;
  let g = t ~ 'a: Number + Singleton |x: 'a| -> 'a x + x;
  select f(5) { 6 => g(4), _ => never() }
}"#, is(Value::I64(8)); FuseExpect::None);

// A declared variable beside a concrete member cannot be made one type:
// the body is refused, not the variable narrowed to the member.
run!(
    rigid_member_beside_a_known_one_is_refused,
    refused("['r, i64] must be one type, but the declared variable 'r may differ from its other members"),
    "/test.gx" => r#"
        let g = 'a: Singleton |x: 'a| -> 'a x;
        let f = 'r: Number |x: 'r, b: bool| g(select b { true => x, false => 1 });
        let result = f(3, false)
    "#
; FuseExpect::None);

// A settled cell keeps its relation to the live cells its bound names:
// 'b settles to Array<'a> with 'a the caller's i64, so h takes no array
// of strings, at the check as at the build.
run!(
    a_settled_bound_keeps_its_live_cells,
    refused("a test cannot name a declared type variable ('a): write `_` there, and the name takes the value's own type"),
    "/test.gx" => r#"
        let f = 'b: Array<'a> |x: 'a| -> fn(v: 'b) -> 'a |v: 'b| select v {
          Array<'a> as [h, ..] => h,
          _ => x
        };
        let g = |y| {
          let k = f(y);
          let z: i64 = y;
          k
        };
        let h = g(1);
        let result = h(["a", "b"])
    "#
; FuseExpect::None);

// Function values held in collections are monomorphic instances, whether
// returned from a call or bound in an array literal.
run!(
    call_result_function_elements_are_one_instance,
    r#"{
        let h = 'a: Number + Singleton |x: 'a, y: 'a| -> 'a x + y;
        let fs = array::map([1, 2], |x| h);
        (fs[0]$(1, 2), fs[0]$(f32:1.5, f32:2.0))
    }"#,
    refused("cannot compute with [i64, f32]: both operands must be one numeric type");
    FuseExpect::None
);

run!(
    let_bound_array_function_element_is_monomorphic,
    r#"{
        let h = 'a: Number + Singleton |x: 'a, y: 'a| -> 'a x + y;
        let fs = [h];
        (fs[0]$(1, 2), fs[0]$(f32:1.5, f32:2.0))
    }"#,
    refused("cannot compute with [i64, f32]: both operands must be one numeric type");
    FuseExpect::None
);

// A parameter the body unifies with a declared quantifier is that
// quantifier in every copy of the signature: a call site's settle leaves
// it to the function value's callers.
run!(
    generic_function_element_with_an_unannotated_parameter,
    r#"{
        let f = 'a: Number + Singleton |x, y: 'a| -> 'a x + y;
        let tm = |x| 0;
        array::map([f, 2], tm)
    }"#,
    prints("[i64:0, i64:0]");
    FuseExpect::None
);

run!(
    generic_function_value_with_an_unannotated_parameter,
    r#"{
        let f = 'a: Number + Singleton |x, y: 'a| -> 'a x + y;
        let tm = |x| 0;
        tm(f)
    }"#,
    is(Value::I64(0));
    FuseExpect::Jit
);

/// The statements of a block elaborate in compile tasks of their own, in
/// parallel. A quantifier the check left open in a type both read (`m`'s
/// element) is compared as a fresh copy and written by neither, so the
/// build accepts the program whatever order the tasks run in.
#[tokio::test(flavor = "multi_thread")]
async fn generic_function_elements_elaborate_in_any_task_order() -> Result<()> {
    use graphix_package_core::testing::init;
    const RUNS: usize = 60;
    let code = arcstr::literal!(
        "{ let f = 'a: Number + Singleton |x: 'a, y: 'a| -> 'a x + y; \
         let m = array::map([1, 2], |x| f); array::len(m) }"
    );
    let (tx, _rx) = tokio::sync::mpsc::channel(1000);
    let ctx = init(tx, crate::TEST_REGISTER).await?;
    let mut refused: Vec<String> = Vec::new();
    for _ in 0..RUNS {
        if let Err(e) = ctx.rt.compile(code.clone()).await {
            refused.push(format!("{e:#}"));
        }
    }
    ctx.shutdown().await;
    assert!(
        refused.is_empty(),
        "{} of {RUNS} builds refused: {}",
        refused.len(),
        refused[0]
    );
    Ok(())
}

// Copies of a generic function in an array literal are monomorphic: one
// type across the array, refused when called at two types.
const GENERIC_ADD: &str = "let g = 'q: Number + Singleton |x, y: 'q| -> 'q x + y;";

run!(
    generic_function_copies_in_an_array,
    is(Value::I64(3)),
    "/test.gx" => format!("{GENERIC_ADD} let fs = [g, g]; let result = fs[0]$(1, 2)")
; FuseExpect::None);

run!(
    generic_function_copies_in_an_array_called_at_two_types,
    refused("cannot compute with [u8, i64]: both operands must be one numeric type"),
    "/test.gx" => format!(
        "{GENERIC_ADD} let fs = [g, g]; let result = (fs[0]$(u8:1, u8:2), fs[1]$(i64:1, i64:2))"
    )
; FuseExpect::None);

run!(
    two_generic_lambdas_in_an_array_instantiated_at_two_types,
    refused("type mismatch i64 does not contain string"),
    "/test.gx" => r#"
        let fs = [|x| x, |y| y];
        let n: Array<fn(x: i64) -> i64> = fs;
        let s: Array<fn(x: string) -> string> = fs;
        let result = (n[0]$(1), s[1]$("s"))
    "#
; FuseExpect::None);

run!(
    generic_function_copies_mapped,
    prints("[i64:3, i64:3]"),
    "/test.gx" => format!(
        "{GENERIC_ADD} let fs = [g, g]; let result = array::map(fs, |f| f(1, 2))"
    )
; FuseExpect::None);

run!(
    generic_function_copies_mapped_at_another_type,
    prints("[u8:3, u8:3]"),
    "/test.gx" => format!(
        "{GENERIC_ADD} let result = array::map([g, g], |f| f(u8:1, u8:2))"
    )
; FuseExpect::None);

run!(
    generic_function_copies_through_a_select,
    prints("u8:3"),
    "/test.gx" => format!(
        "{GENERIC_ADD} let s = select 1 {{ 0 => g, _ => g }}; let result = s(u8:1, u8:2)"
    )
; FuseExpect::None);

run!(
    generic_function_literals_in_an_array,
    refused("cannot be generalized"),
    "/test.gx" => r#"
        let fs = ['q: Number + Singleton |x, y: 'q| -> 'q x + y, 'q: Number + Singleton |x, y: 'q| -> 'q x * y];
        let result = array::map(fs, |f| (f(u8:1, u8:2), f(1.5, 2.5)))
    "#
; FuseExpect::None);

run!(
    generic_function_beside_a_function_literal_in_an_array,
    refused("cannot compute with [u8, f64]: both operands must be one numeric type"),
    "/test.gx" => format!(
        "{GENERIC_ADD} let fs = [|x, y| x * y, g]; \
         let result = array::map(fs, |f| (f(u8:2, u8:3), f(1.5, 2.0)))"
    )
; FuseExpect::None);

run!(
    generic_function_returned_through_a_select,
    refused("cannot compute with [u8, f64]: both operands must be one numeric type"),
    "/test.gx" => format!(
        "{GENERIC_ADD} let pick = |b: bool| select b {{ true => g, false => g }}; \
         let h = pick(true); let result = (h(u8:2, u8:3), h(1.5, 2.0))"
    )
; FuseExpect::None);

// A written array of generic copies is one instance, decided by its call
// at u8: a later write of a matching u8 function checks, while a write at
// i64 is refused.
run!(
    generic_function_copies_refuse_a_monomorphic_write,
    refused("type mismatch i64 does not contain u8"),
    "/test.gx" => format!(
        "{GENERIC_ADD} let mut fs = [g, g]; let a = fs[0]$(u8:1, u8:2); \
         fs <- [|x: i64, y: i64| x * y]; let result = a"
    )
; FuseExpect::None);

run!(
    generic_function_copies_accept_a_matching_write,
    prints("u8:3"),
    "/test.gx" => format!(
        "{GENERIC_ADD} let mut fs = [g, g]; let a = fs[0]$(u8:1, u8:2); \
         fs <- [|x: u8, y: u8| x * y]; let result = a"
    )
; FuseExpect::None);

/// A later input copies an earlier input's generic function value twice,
/// and the copies stay generic, as in one program.
#[tokio::test(flavor = "current_thread")]
async fn generic_function_copies_in_a_later_input() -> Result<()> {
    use graphix_package_core::testing::{init, next_update};
    let (tx, mut rx) = tokio::sync::mpsc::channel(1000);
    let ctx = init(tx, crate::TEST_REGISTER).await?;
    let _g = ctx.rt.compile(arcstr::ArcStr::from(GENERIC_ADD)).await?;
    let mut values = Vec::new();
    for input in ["array::map([g, g], |f| f(u8:1, u8:2))", "g(1.5, 2.5)"] {
        let res = ctx.rt.compile(arcstr::ArcStr::from(input)).await?;
        values.push(next_update(&ctx.rt, &mut rx, res.exprs[0].id).await?);
        drop(res);
    }
    ctx.shutdown().await;
    assert!(
        matches!(&values[..], [Value::Array(a), Value::F64(f)]
            if a[..] == [Value::U8(3), Value::U8(3)] && *f == 4.0),
        "{values:?}"
    );
    Ok(())
}

// A callee's own declared quantifier that only its return holds is the
// caller's to narrow: its check held it rigid, so the body produced
// nothing into it.
run!(declared_quantifier_in_the_return_narrows, r#"
{
    let f = 'b: Any |s: string| -> Array<'b> [];
    let r: Array<i64> = f("1");
    array::len(r)
}
"#, is(Value::I64(0)); FuseExpect::Jit);

run!(declared_bound_quantifier_in_the_return_narrows, r#"
{
    type E = `ParseError(string);
    let f = 'b: Number + Concrete |s: string| -> Result<'b, E> str::parse(s);
    let r: Result<i64, E> = f("12");
    r$ + 1
}
"#, is(Value::I64(13)); FuseExpect::Jit);

// A builtin or collection intrinsic bound with a callback type of
// another arity than it calls is refused, never built short.
run!(builtin_callback_arity_refused, r#"{
    let g = |a: i64, f: fn() -> bool| -> Array<i64> 'array_group;
    g(1, || true)
}"#, refused("this function is called with 2 arguments, but its type fn() -> bool takes 0"); FuseExpect::None);

run!(intrinsic_callback_arity_refused, r#"{
    let g = |a: Array<i64>, f: fn() -> bool| -> Array<i64> 'array_filter;
    g([1], || true)
}"#, refused("this collection's callback takes 1 argument, but its type fn() -> bool takes 0"); FuseExpect::None);

// A quantified function handed to a builtin that calls it back: the
// formal's quantifier is the argument's own, generic in it, not a
// variable of its environment.
run!(quantified_lambda_through_a_builtin_callback, r#"{
    let id = 'a: Number |x: 'a| -> 'a x;
    let gs = array::group(id, |n, _| n == 1);
    array::map(gs, |f| f(2))
}"#, |v: Result<&Value>| matches!(v, Ok(Value::Array(a)) if a[..] == [Value::I64(2)]); FuseExpect::None);

// A compile job stolen while a statement waits in a join runs under its
// own context: the defaults in check are the compile's, not the
// thread's, so every `f(i)` omitting `#k` resolves statically and fuses.
const STOLEN_JOB_CALLS: i64 = 60;

run!(omitted_defaults_resolve_under_stolen_jobs, {
    use std::fmt::Write;
    let mut src = poolshark::local::LPooled::<String>::take();
    src.push_str("{\n  let f = |#k = 1, x: i64| -> i64 { let a = x + k; let c = a * 3; let b = c * 2; b };\n");
    for i in 0..STOLEN_JOB_CALLS {
        writeln!(src, "  let r{i} = #[native] f({i});").unwrap();
    }
    src.push_str("  [");
    for i in 0..STOLEN_JOB_CALLS {
        write!(src, "r{i}, ").unwrap();
    }
    src.push_str("]\n}");
    arcstr::ArcStr::from(src.as_str())
}, |v: Result<&Value>| {
    matches!(v, Ok(Value::Array(a)) if as_i64s(a) == (1..=STOLEN_JOB_CALLS).map(|i| i * 6).collect::<Vec<i64>>())
}; FuseExpect::Jit);

// A recursive call omitting a labeled default is a self-call, not a site
// its own default's check keeps dynamic: it fuses under #[native] (the
// recursion runs at k = 1: 5 * 2 + 4 + 3 + 2 + 1).
run!(
    omitted_default_self_call_fuses,
    r#"{
  let rec f = |#k: i64 = i64:1, n: i64| -> i64 select n { m if m <= i64:0 => i64:0, m => m * k + f(m - i64:1) };
  let g = |x: i64| -> i64 #[native] f(#k: i64:2, x);
  g(i64:5)
}"#,
    |v: Result<&Value>| matches!(v, Ok(Value::I64(20)))
);

// An argument whose type is an open cell widens across arguments in
// either order.
run!(
    open_argument_takes_the_variable_as_it_stands,
    r#"{
  let pick = |x: 'a, y: 'a, z: 'a| -> Array<'a> [x, y, z];
  let v: [i64, null] = null;
  let h = |z| pick(v, z, i64:1);
  h(null)
}"#,
    |v: Result<&Value>| matches!(v, Ok(v) if v.to_string() == "[null, null, i64:1]")
);

run!(
    open_argument_before_a_wider_one_widens,
    r#"{
  let pick = |x: 'a, y: 'a, z: 'a| -> Array<'a> [x, y, z];
  let v: [i64, null] = null;
  let h = |z| pick(i64:1, z, v);
  h(null)
}"#,
    prints("[i64:1, null, null]");
    FuseExpect::Jit
);

// The same with the open cell nested inside the argument.
run!(
    nested_open_argument_takes_the_variable_as_it_stands,
    r#"{
  let pick = |x: Array<'a>, y: Array<'a>, z: Array<'a>| -> Array<Array<'a>> [x, y, z];
  let v: [i64, null] = null;
  let h = |z| pick([v], [z], [i64:1]);
  h(null)
}"#,
    |v: Result<&Value>| matches!(v, Ok(v) if v.to_string() == "[[null], [null], [i64:1]]")
);

run!(
    nested_open_argument_before_a_wider_one_widens,
    r#"{
  let pick = |x: Array<'a>, y: Array<'a>, z: Array<'a>| -> Array<Array<'a>> [x, y, z];
  let v: [i64, null] = null;
  let h = |z| pick([i64:1], [z], [v]);
  h(null)
}"#,
    prints("[[i64:1], [null], [null]]");
    FuseExpect::Jit
);

// A generic function held at a written function type meets the type's
// positions in the order written, and nothing waits: a variable takes the
// first position's type and the later ones must fit it, two parts of one
// position being two positions. The written type's earlier position is as
// wide as its later ones need.
run!(
    written_fn_type_first_position_decides,
    r#"{
  let f = |b: 'y, k: 'y, j: 'y| -> 'y k;
  let p = |t: ('y, 'y)| -> 'y t.0;
  let g: fn(b: [i64, null], k: null, j: i64) -> [i64, null] = f;
  let q: fn(t: ([i64, null], i64)) -> [i64, null] = p;
  (g(1, null, 2), q((3, 4)))
}"#,
    prints("[null, i64:3]")
);

run!(
    written_fn_type_wider_later_position_widens,
    r#"{ let f = |b: 'y, k: 'y| -> 'y k; let g: fn(b: i64, k: [i64, null]) -> [i64, null] = f; g(1, null) }"#,
    prints("null");
    FuseExpect::Jit
);

// The same wherever the function meets the written type: a callback
// argument, a struct's field, a write.
run!(
    written_fn_type_first_position_everywhere,
    r#"{
  let f = |b: 'y, k: 'y| -> 'y k;
  let app = |h: fn(b: [i64, null], k: i64) -> [i64, null]| h(null, 1);
  let s: {h: fn(b: [i64, null], k: i64) -> [i64, null]} = {h: f};
  let mut w: fn(b: [i64, null], k: i64) -> [i64, null] = never();
  w <- f;
  (app(f), (s.h)(1, 2), w(1, 3))
}"#,
    prints("[i64:1, i64:2, i64:3]")
);

// A declared variable of the enclosing definition is a closed type there.
run!(
    written_fn_type_first_position_declared,
    r#"{
  let outer = |a: 'a, n: ['a, null]| {
    let f = |b: 'y, k: 'y| -> 'y k;
    let g: fn(b: ['a, null], k: 'a) -> ['a, null] = f;
    g(n, a)
  };
  outer(1, null)
}"#,
    prints("i64:1")
);

// The first position types the result too: a narrower written result is
// refused.
run!(
    written_fn_type_first_position_types_the_result,
    r#"{ let f = |b: 'y, k: 'y| -> 'y k; let g: fn(b: [i64, null], k: i64) -> i64 = f; g(1, 2) }"#,
    refused("type mismatch i64 does not contain [i64, null]");
    FuseExpect::None
);

run!(
    written_fn_type_widest_position_types_the_result_reversed,
    r#"{ let f = |k: 'y, b: 'y| -> 'y k; let g: fn(k: [i64, null], b: i64) -> i64 = f; g(null, 1) }"#,
    refused("type mismatch i64 does not contain [i64, null]");
    FuseExpect::None
);

// No position holds the others: refused, in either order, as a call is.
run!(
    written_fn_type_no_widest_position_widens,
    r#"{ let f = |b: 'y, k: 'y| 0; let g: fn(b: i64, k: string) -> i64 = f; g(1, "s") }"#,
    prints("i64:0");
    FuseExpect::Jit
);

run!(
    written_fn_type_no_widest_position_widens_reversed,
    r#"{ let f = |k: 'y, b: 'y| 0; let g: fn(k: string, b: i64) -> i64 = f; g("s", 1) }"#,
    prints("i64:0");
    FuseExpect::Jit
);

// A union's member beside closed members holds the variable as data, and
// decides it where it is the first position.
run!(
    written_fn_type_position_in_a_union,
    r#"{
  let f = |b: ['y, null], k: 'y| -> 'y k;
  let f2 = |k: 'y, b: ['y, null]| -> 'y k;
  let g: fn(b: [i64, null], k: i64) -> i64 = f;
  let h: fn(k: [i64, string], b: [i64, null, string]) -> [i64, string] = f2;
  (g(1, 5), h(2, "t"))
}"#,
    prints("[i64:5, i64:2]")
);

// A position that holds the variable exactly (a writable reference, a
// nominal type) decides it as any other does, where it is written: first,
// the others fit it; after a narrower one it is refused.
run!(
    written_fn_type_exact_position_first,
    r#"{
  type B<'a> = Abstract<'a>;
  let f = |p: &mut 'y, k: 'y| -> 'y k;
  let f2 = |b: B<'y>, k: 'y| -> 'y k;
  let mut x: [i64, null] = null;
  let b: B<[i64, null]> = B(null);
  let g: fn(p: &mut [i64, null], k: i64) -> [i64, null] = f;
  let h: fn(b: B<[i64, null]>, k: i64) -> [i64, null] = f2;
  (g(&mut x, 1), h(b, 2))
}"#,
    prints("[i64:1, i64:2]")
);

run!(
    written_fn_type_exact_position_after_a_narrower_one_takes_its_type,
    r#"{
  let f = |k: 'y, p: &mut 'y| -> 'y k;
  let mut x: [i64, null] = null;
  let g: fn(k: i64, p: &mut [i64, null]) -> [i64, null] = f;
  g(1, &mut x)
}"#,
    prints("i64:1");
    FuseExpect::None
);

run!(
    written_fn_type_exact_position_narrower_refused,
    r#"{
  let f = |k: 'y, p: &mut 'y| -> 'y k;
  let mut x = 1;
  let g: fn(k: [i64, null], p: &mut i64) -> [i64, null] = f;
  g(null, &mut x)
}"#,
    refused("type mismatch i64 does not contain [i64, null]");
    FuseExpect::None
);

run!(
    written_fn_type_exact_position_narrower_refused_reversed,
    r#"{
  let f = |p: &mut 'y, k: 'y| -> 'y k;
  let mut x = 1;
  let g: fn(p: &mut i64, k: [i64, null]) -> [i64, null] = f;
  g(&mut x, null)
}"#,
    refused("type mismatch i64 does not contain [i64, null]");
    FuseExpect::None
);

// A variable a function type also holds takes the first position's type,
// as at a call: the written type's first position is written as wide as
// the later ones need.
run!(
    written_fn_type_callback_variable_first_position,
    r#"{
  let f = |b: 'y, k: 'y, c: fn(v: 'y) -> i64| c(k);
  let g: fn(b: Any, k: i64, c: fn(v: Any) -> i64) -> i64 = f;
  g(1, 2, |v| 7)
}"#,
    prints("i64:7");
    FuseExpect::None
);

run!(
    written_fn_type_callback_variable_first_position_widens,
    r#"{
  let f = |b: 'y, k: 'y, c: fn(v: 'y) -> i64| c(k);
  let g: fn(b: i64, k: Any, c: fn(v: Any) -> i64) -> i64 = f;
  g(1, 2, |v| 7)
}"#,
    prints("i64:7");
    FuseExpect::None
);

// So does one a recursive typedef holds under a function type where it
// applies itself to other parameters.
run!(
    written_fn_type_typedef_callback_variable_first_position_widens,
    r#"{
  type S<'a, 'b> = [`N, `C('a, fn(x: 'b) -> i64, S<'b, 'a>)];
  let f = |a: 'x, b: 'y, k: S<'x, 'y>| a;
  let g: fn(a: i64, b: i64, k: S<i64, Any>) -> i64 = f;
  g(1, 2, `N)
}"#,
    prints("i64:1");
    FuseExpect::None
);

// A variable an application of a typedef holds as data is decided in
// order as any other, the typedef reaching itself or not: two applications
// over a variable are related through their expansions.
run!(
    written_fn_type_typedef_variable_after_its_position,
    r#"{
  type T<'a> = [`Leaf('a), `Node(T<i64>)];
  type W<'a> = {inner: T<'a>};
  let f = |k: 'y, t: T<'y>| -> 'y k;
  let fw = |k: 'y, w: W<'y>| -> 'y k;
  let g: fn(k: [i64, null], t: T<i64>) -> [i64, null] = f;
  let gw: fn(k: [i64, null], w: W<i64>) -> [i64, null] = fw;
  let app = |h: fn(k: [i64, null], t: T<i64>) -> [i64, null]| h(4, `Leaf(1));
  (g(null, `Leaf(1)), gw(2, {inner: `Leaf(1)}), app(f))
}"#,
    prints("[null, i64:2, i64:4]")
);

run!(
    written_fn_type_typedef_variable_before_a_wider_position_widens,
    r#"{
  type T<'a> = [`Leaf('a), `Node(T<i64>)];
  let fr = |t: T<'y>, k: 'y| -> 'y k;
  let gr: fn(t: T<i64>, k: [i64, null]) -> [i64, null] = fr;
  gr(`Leaf(1), 1)
}"#,
    prints("i64:1");
    FuseExpect::Jit
);

// A variable the typedef passes on to its own application keeps the
// first position: the walk expands no definition inside its own
// expansion, where a function type may hold the variable.
run!(
    written_fn_type_recursive_typedef_variable_first_position,
    r#"{
  type L<'a> = [`Nil, `Cons('a, L<'a>)];
  let f = |k: 'y, l: L<'y>| -> 'y k;
  let g: fn(k: [i64, null], l: L<i64>) -> [i64, null] = f;
  g(null, `Cons(1, `Nil))
}"#,
    prints("null")
);

run!(
    written_fn_type_recursive_typedef_variable_first_position_widens,
    r#"{
  type L<'a> = [`Nil, `Cons('a, L<'a>)];
  let f = |l: L<'y>, k: 'y| -> 'y k;
  let g: fn(l: L<i64>, k: [i64, null]) -> [i64, null] = f;
  g(`Cons(1, `Nil), null)
}"#,
    prints("null");
    FuseExpect::Jit
);

// A rigid variable going into a union whose member is a variable is held
// by the member, or by its bound's parts, as the positions before it left
// the member: the position that decides the member is written first.
run!(
    written_fn_type_union_beside_a_declared_variable,
    r#"{
  let g = 'b: [i64, null] |x: 'b| {
    let h: fn(s: i64, v: 'b) -> i64 = |s: 'a, v: ['a, null]| 1;
    let hw: fn(v: 'b, w: 'b) -> i64 = |v: ['d, null], w: 'd| 3;
    h(1, x) + hw(x, x)
  };
  [g(2), g(null)]
}"#,
    prints("[i64:4, i64:4]")
);

run!(
    written_fn_type_union_before_its_members_position_fits,
    r#"{
  let g = 'b: [i64, null] |x: 'b| {
    let hr: fn(v: 'b, s: i64) -> i64 = |v: ['c, null], s: 'c| 2;
    hr(x, 1)
  };
  [g(2), g(null)]
}"#,
    prints("[i64:2, i64:2]");
    FuseExpect::Jit
);

run!(
    written_fn_type_union_beside_a_declared_variable_fits,
    r#"{
  let g = 'b: [i64, null] |x: 'b| {
    let h: fn(s: string, v: 'b) -> i64 = |s: 'a, v: ['a, null]| 0;
    h("s", x)
  };
  g(2)
}"#,
    prints("i64:0");
    FuseExpect::Jit
);

// A lambda an instance builds takes its parameters from the row in order:
// a variable under a typedef's union is decided by the positions before
// it.
run!(
    instance_lambda_typedef_union_parameters,
    r#"{
  type O<'x> = ['x, null];
  let g = 'b: [i64, null] |x: 'b| {
    let h: fn(v: 'b, w: 'b) -> i64 = |v: O<'a>, w: 'a| 1;
    let k: fn(s: i64, v: 'b) -> i64 = |s: 'c, v: Option<'c>| 2;
    h(x, x) + k(1, x)
  };
  [g(2), g(null)]
}"#,
    prints("[i64:3, i64:3]")
);

// A builtin binding declares every argument's type, its variadic's too.
run!(builtin_binding_needs_a_typed_variadic, r#"{
  let s = |@args| -> bool 'core_and;
  s(true, false)
}"#, refused("builtin function core_and requires all arguments to have type annotations"); FuseExpect::None);

// A returned function's type is parenthesized where its function's
// throws follows, an inferred one (a variable bound to it) included.
run!(returned_function_type_parenthesized_before_the_throws, r#"{
  let f = |x: i64| { let g = |y: i64| y + 1; let e = select x { 0 => error(`E)?, n => n }; g };
  let h: i64 = f;
  h
}"#, refused("i64 does not contain fn(x: i64) -> fn(y: i64) -> i64"); FuseExpect::None);

// A labeled default's block names the types it declares, at the
// definition's check and at each call that omits it.
run!(default_names_a_type_its_block_declares, r#"{
  let f = |#d = { type M = [i64, null]; let q: M = 3; q }, x: i64| (d, x);
  (f(1), f(#d: null, 2))
}"#, prints("[[i64:3, i64:1], [null, i64:2]]"); FuseExpect::Jit);

run!(default_compares_a_type_its_block_declares, r#"{
  let f = |#d = {
    type M = [i64, null];
    type N = Abstract<[`C(M), `Nil]>;
    N(`C(3)) == N(`C(3))
  }, x: i64| (d, x);
  let fs = [f, f];
  let g = fs[1]$;
  (array::map([1, 2], |x| f(x)), g(5), f(#d: false, 2))
}"#, prints("[[[true, i64:1], [true, i64:2]], [true, i64:5], [false, i64:2]]"); FuseExpect::Jit);

run!(same_function_write_fires_without_reset, r#"{
    let mut step = 0;
    step <- select step { s if s < 7 => s + 1, _ => never() };
    let f = |x: i64| count(x);
    let mut function = f;
    function <- select step { 3 => f, _ => never() };
    let mut argument = 5;
    argument <- select step { 1 => 6, _ => never() };
    let result = function(argument);
    let mut seen = [];
    seen <- result ~ array::push(seen, result);
    select step { 7 => seen, _ => never() }
}"#, prints("[i64:1, i64:2, i64:2]"); FuseExpect::Jit);

run!(readonly_reference_variable_widens, r#"{
    let r: &u64 = &u64:0;
    let n: &[u64, null] = &null;
    let f = |x: &'a, y: &'a| -> &'a y;
    *f(r, n)
}"#, is(Value::Null); FuseExpect::None);

run!(readonly_reference_variable_widens_reversed, r#"{
    let r: &u64 = &u64:0;
    let n: &[u64, null] = &null;
    let f = |x: &'a, y: &'a| -> &'a y;
    *f(n, r)
}"#, is(Value::U64(0)); FuseExpect::None);

run!(writable_reference_variable_does_not_widen_reversed, r#"{
    let r: &mut u64 = &mut u64:0;
    let n: &mut [u64, null] = &mut null;
    let f = |x: &mut 'a, y: &mut 'a| -> &mut 'a y;
    f(n, r)
}"#, refused("does not contain"); FuseExpect::None);

pub(super) const CLOSURE_OUTLIVES_SLOT: &str = r#"{
        let mut n = 0;
        n <- select n { k if k < 8 => k + 1, _ => never() };
        let src = select n { k if k < 2 => [10], _ => [] };
        let gs = array::map(src, |k| |x: i64| -> i64 x * k);
        let mut saved: fn(x: i64) -> i64 = never();
        saved <- gs[0]$;
        select n { k if k >= 4 => saved(k), _ => never() }
    }"#;

run!(closure_outlives_collection_slot, CLOSURE_OUTLIVES_SLOT, is(Value::I64(40)));

run!(
    closure_outlives_collection_slot_transitively,
    r#"{
        let mut n = 0;
        n <- select n { k if k < 8 => k + 1, _ => never() };
        let src = select n { k if k < 2 => [10], _ => [] };
        let gs = array::map(src, |k| |x: i64| |y: i64| -> i64 k * x + y);
        let mut saved: fn(x: i64) -> fn(y: i64) -> i64 = never();
        saved <- gs[0]$;
        select n { k if k >= 4 => saved(k)(1), _ => never() }
    }"#,
    is(Value::I64(41))
);

run!(
    closure_outlives_collection_slot_default,
    r#"{
        let mut n = 0;
        n <- select n { k if k < 8 => k + 1, _ => never() };
        let src = select n { k if k < 2 => [10], _ => [] };
        let gs = array::map(src, |k: i64| |#factor: i64 = k, x: i64| -> i64 x * factor);
        let mut saved = never();
        saved <- gs[0]$;
        select n { k if k >= 4 => saved(k), _ => never() }
    }"#,
    is(Value::I64(40))
);

// An unnamed lambda with a declared type variable in argument position is
// refused: bind it with `let` to generalize.
run!(
    an_argument_lambdas_quantifier_stays_open,
    r#"{ let f = |x: 'z| 0; let g = || f('c: Collection |c: 'c| 0); g() }"#,
    refused("cannot be generalized");
    FuseExpect::None
);

// A `let rec` self-call that omits a default checks it against the shared
// signature, which a monomorphic recursion narrows.
run!(
    a_self_calls_omitted_default_is_checked,
    r#"{ let rec g = |#s = 0, x: i64| select x { 0 => 0, _ => g(x - 1) }; g(#s: "top", 1) }"#,
    prints("i64:0")
);

run!(
    a_self_calls_omitted_default_takes_the_shared_type,
    r#"{
        let rec g = |#s = 0, x: i64| select x { 0 => s, x => g(x - 1) };
        (g(#s: 5, 1), g(1))
    }"#,
    |v: Result<&Value>| matches!(v, Ok(Value::Array(a)) if a[..] == [Value::I64(0), Value::I64(0)])
);

// A select may return two function types as one value: an instance's
// signature holds `fn(i: 'c) -> 'c` by its own member, never by the
// `fn(path: string) -> ..` written before it.
run!(
    a_returned_union_of_two_function_types_instantiates,
    r#"{
        let f = |x| {
            let s = |n, acc| select n { 0 => str::row_col, _ => |i| i };
            s(-1, 20)
        };
        let v = f("foo");
        v ~ 3
    }"#,
    is(Value::I64(3));
    FuseExpect::None
);

run!(
    a_returned_union_of_two_function_types_typed_member_first,
    r#"{
        let f = |x| select x { 0 => |p: string| -> i64 0, _ => |i| i };
        f(1) ~ 3
    }"#,
    is(Value::I64(3));
    FuseExpect::None
);

// Two function types that do not meet stay two members of the select's
// type, and the attempt decides nothing of either: `h` (monomorphic, it is
// written) still takes an i64.
run!(
    a_failed_meet_of_function_arms_binds_nothing,
    r#"{
        let mut h = |i| i;
        h <- |i| i;
        let u = select 0 { 0 => |p: string| -> i64 0, _ => h };
        h(1)
    }"#,
    is(Value::I64(1));
    FuseExpect::None
);

// A use decides the cell beside the tuple, so the element is one type at the
// instance, and the annotated pattern covers it.
const A_PATTERN_OVER_A_UNION_OF_ONE_TYPE: &str = r#"{
    let mut e = never();
    let z = [e, ("a", 1)];
    let m = array::map(z, |(k, v): (string, i64)| v);
    e <- ("b", 2);
    m
}"#;

// `s + a` makes `a` and `b` one cell, whose instance the array's end settles to
// ⊥, and the definition's return is still the union of its two names.
const A_RETURN_OVER_A_UNION_OF_ONE_TYPE: &str = r#"{
    let k = |y| |a, b| { let s = select true { true => a, false => b }; s + a };
    let z = [1, k(2)];
    array::len(z)
}"#;

run!(
    a_return_over_a_union_of_one_type,
    A_RETURN_OVER_A_UNION_OF_ONE_TYPE,
    prints("i64:2");
    FuseExpect::None
);

run!(
    a_pattern_over_a_union_of_one_type,
    A_PATTERN_OVER_A_UNION_OF_ONE_TYPE,
    prints("[i64:2, i64:1]");
    FuseExpect::Jit
);

// A default omitted at a call is judged against the site's view of its label,
// each cell of the default's own copy at its place in that view, so a union of
// two of the function's variables holds the default's argument as it does the
// site's.
const A_DEFAULT_OVER_A_TYPEDEF_UNION: &str = r#"{
    type P<'p, 'q> = [Array<'p>, Array<'q>];
    let f = |#k: fn(q: P<'b, 'a>) -> i64 = |q| 7, y: 'a| k;
    let r = f(1.5);
    r([1.5])
}"#;

const A_DEFAULT_OVER_A_TYPEDEF_UNION_OF_TWO_DECIDED: &str = r#"{
    type P<'p, 'q> = [Array<'p>, Array<'q>];
    let f = |#k: fn(q: P<'b, 'a>) -> i64 = |q| 7, y: 'a, z: 'b| k;
    let r = f(1.5, "s");
    r([1.5])
}"#;

const A_DEFAULT_OVER_A_TYPEDEF_UNION_THROUGH_A_WRAPPER: &str = r#"{
    type P<'p, 'q> = [Array<'p>, Array<'q>];
    let f = |#k: fn(q: P<'b, 'a>) -> i64 = |q| 7, y: 'a, z: 'b| k;
    let g = |t| f(t, "s");
    let r = g(1.5);
    r([1.5])
}"#;

const A_DEFAULT_OVER_A_TYPEDEF_UNION_WRAPPED_UNDECIDED: &str = r#"{
    type P<'p, 'q> = [Array<'p>, Array<'q>];
    let f = |#k: fn(q: P<'b, 'a>) -> i64 = |q| 7, y: 'a| k;
    let g = |t| f(t);
    let r = g(1.5);
    r([1.5])
}"#;

run!(
    a_default_over_a_typedef_union,
    A_DEFAULT_OVER_A_TYPEDEF_UNION,
    is(Value::I64(7));
    FuseExpect::None
);

run!(
    a_default_over_a_typedef_union_of_two_decided,
    A_DEFAULT_OVER_A_TYPEDEF_UNION_OF_TWO_DECIDED,
    is(Value::I64(7));
    FuseExpect::None
);

run!(
    a_default_over_a_typedef_union_through_a_wrapper,
    A_DEFAULT_OVER_A_TYPEDEF_UNION_THROUGH_A_WRAPPER,
    is(Value::I64(7));
    FuseExpect::None
);

run!(
    a_default_over_a_typedef_union_wrapped_undecided,
    A_DEFAULT_OVER_A_TYPEDEF_UNION_WRAPPED_UNDECIDED,
    is(Value::I64(7));
    FuseExpect::None
);

// A default that is a call's result holding a function with an open cell
// leaves the cell to the omitting call's bind, which places it at the site's
// view of the label.
const A_DEFAULT_CALL_RESULT_WITH_AN_OPEN_CELL: &str = r#"{
    let mk = |k: i64| |d, x: i64| cast<string>(d)$;
    let f = |#w: fn(d: 'z, x: i64) -> string = mk(0), y: 'z, x: i64| w(y, x);
    f(1, 7)
}"#;

const A_DEFAULT_CALL_RESULT_WITH_AN_OPEN_CELL_AT_TWO_TYPES: &str = r#"{
    let mk = |k: i64| |d, x: i64| cast<string>(d)$;
    let f = |#w: fn(d: 'z, x: i64) -> string = mk(0), y: 'z, x: i64| w(y, x);
    "[f(1, 7)][f("a", 7)]"
}"#;

const A_DEFAULT_CALL_RESULT_THAT_FIXES_THE_VARIABLE: &str = r#"{
    let mk = |k: i64| |d: i64, x: i64| cast<string>(d)$;
    let f = |#w: fn(d: 'z, x: i64) -> string = mk(0), y: 'z, x: i64| w(y, x);
    f("a", 7)
}"#;

run!(
    a_default_call_result_with_an_open_cell,
    A_DEFAULT_CALL_RESULT_WITH_AN_OPEN_CELL,
    is(Value::from("1"));
    FuseExpect::None
);

run!(
    a_default_call_result_with_an_open_cell_at_two_types,
    A_DEFAULT_CALL_RESULT_WITH_AN_OPEN_CELL_AT_TWO_TYPES,
    is(Value::from("1a"));
    FuseExpect::None
);

run!(
    a_default_call_result_that_fixes_the_variable,
    A_DEFAULT_CALL_RESULT_THAT_FIXES_THE_VARIABLE,
    refused("does not contain");
    FuseExpect::None
);

const A_RAISING_DEFAULT_NAMED_BY_ITS_CALL: &str = r#"{
    let mk = |k: i64| |#d = error(`E)?, x: i64| d + x;
    let mut r: [i64, null] = null;
    {
        catch(e) r <- e ~ 42;
        mk(0)(7)
    };
    r$
}"#;

run!(
    a_raising_default_named_by_its_call,
    A_RAISING_DEFAULT_NAMED_BY_ITS_CALL,
    is(Value::I64(42));
    FuseExpect::Jit
);

// A default that raises through a variable its factory declares: the
// returned function's `throws` is what names the instance.
const A_DEFAULT_RAISING_THROUGH_THE_FACTORYS_VARIABLE: &str = r#"{
    let mk = |k: Result<i64, 'e>| |#d = k?, x: i64| d + x;
    let mut r: [string, null] = null;
    {
        catch(e) r <- e ~ "[e.0.error]";
        mk(error(`E))(7)
    };
    r$
}"#;

const A_DEFAULT_RAISING_THROUGH_THE_FACTORYS_VARIABLE_CLOSED: &str = r#"{
    let mk = |k: Result<i64, `E>| |#d = k?, x: i64| d + x;
    let mut r: [string, null] = null;
    {
        catch(e) r <- e ~ "[e.0.error]";
        mk(error(`E))(7)
    };
    r$
}"#;

const A_DEFAULT_RAISING_THROUGH_THE_FACTORYS_VARIABLE_USED_INSIDE: &str = r#"{
    let mk = |k: Result<i64, 'e>| { let g = |#d = k?, x: i64| d + x; g(1) };
    let mut r: [string, null] = null;
    {
        catch(e) r <- e ~ "[e.0.error]";
        mk(error(`E))
    };
    r$
}"#;

run!(
    a_default_raising_through_the_factorys_variable_infers_the_throws,
    A_DEFAULT_RAISING_THROUGH_THE_FACTORYS_VARIABLE,
    prints("\"`E\"");
    FuseExpect::Jit
);

run!(
    a_default_raising_through_the_factorys_variable_to_a_catch_of_another_type_refused,
    r#"{
    let mk = |k: Result<i64, 'e>| |#d = k?, x: i64| d + x;
    let mut r: [string, null] = null;
    {
        catch(e: Error<ErrChain<`Z>>) r <- e ~ "[e.0.error]";
        mk(error(`E))(7)
    };
    r$
}"#,
    refused("type mismatch `Z does not contain `E");
    FuseExpect::None
);

run!(
    a_default_raising_through_the_factorys_variable_closed,
    A_DEFAULT_RAISING_THROUGH_THE_FACTORYS_VARIABLE_CLOSED,
    |v: Result<&Value>| matches!(v, Ok(Value::String(s)) if &**s == "`E");
    FuseExpect::Jit
);

run!(
    a_default_raising_through_the_factorys_variable_used_inside,
    A_DEFAULT_RAISING_THROUGH_THE_FACTORYS_VARIABLE_USED_INSIDE,
    |v: Result<&Value>| matches!(v, Ok(Value::String(s)) if &**s == "`E");
    FuseExpect::Jit
);

// A comparison is judged where the check decides its operands' types: a
// binding something writes is one function, here `y: [i64, string]`, and
// a value held in data is its copy's type. A call's instance, narrower,
// is not judged again.
run!(written_binding_with_a_declared_variable_is_one_function, r#"
{
    let f = 'a: Number |x: 'a, y| -> bool x == y;
    let mut t = f;
    let r = &mut t;
    [t(1, 2), t(1, "s"), t(1, 1)]
}
"#, |v: Result<&Value>| matches!(v, Ok(Value::Array(a))
    if a[..] == [Value::Bool(false), Value::Bool(false), Value::Bool(true)]);
    FuseExpect::None);

run!(written_binding_called_through_data_is_one_function, r#"
{
    let f = 'a: Number |x: 'a, y| -> bool x == y;
    let mut t = f;
    let r = &mut t;
    let fs = [t];
    let g = fs[0]$;
    [g(1, 2), g(1, "s"), g(1, 1)]
}
"#, |v: Result<&Value>| matches!(v, Ok(Value::Array(a))
    if a[..] == [Value::Bool(false), Value::Bool(false), Value::Bool(true)]);
    FuseExpect::None);

run!(written_binding_called_at_one_type_that_cannot_compare, r#"
{
    let f = 'a: Number |x: 'a, y| -> bool x == y;
    let mut t = f;
    let r = &mut t;
    t(1, "s")
}
"#, refused("cannot compare i64 with string"); FuseExpect::None);

run!(generic_function_called_through_data_at_two_types, r#"
{
    let t = |x, y| x == y;
    let fs = [t];
    let g = fs[0]$;
    [g(1, 2), g(1, "s"), g(1, 1)]
}
"#, |v: Result<&Value>| matches!(v, Ok(Value::Array(a))
    if a[..] == [Value::Bool(false), Value::Bool(false), Value::Bool(true)]);
    FuseExpect::None);

run!(generic_function_with_a_declared_variable_called_through_data_at_two_types, r#"
{
    let t = 'a: Number |x: 'a, y| -> bool x == y;
    let fs = [t];
    let g = fs[0]$;
    [g(1, 2), g(1, "s"), g(1, 1)]
}
"#, |v: Result<&Value>| matches!(v, Ok(Value::Array(a))
    if a[..] == [Value::Bool(false), Value::Bool(false), Value::Bool(true)]);
    FuseExpect::None);

run!(generic_function_called_through_data_at_one_type_that_cannot_compare, r#"
{
    let t = |x, y| x == y;
    let fs = [t];
    let g = fs[0]$;
    g(1, "s")
}
"#, refused("cannot compare i64 with string"); FuseExpect::None);

// A call through an element that leaves the label out passes every
// element's default, so the result holds each default's type.
run!(array_defaults_of_two_types_reach_the_result_refused, r#"{
    let fs = [
        |#d = 1, x: i64| d,
        |#d = "q", x: i64| d
    ];
    let r: string = fs[0]$(7);
    r
}"#, refused("string does not contain i64"); FuseExpect::None);

// A run-time bind of a written function builds its instance at the types
// the check decided for the binding's call: a variable nothing decides
// there is ⊥, which a `Concrete` bound nothing asks of admits, at the
// call and at the bind alike.
run!(run_time_bind_at_a_bottom_variable_of_a_concrete_bound, r#"
{
    let f = 'a: Concrete |#h: [fn(v: 'a) -> i64, null] = null, x: i64| x + 1;
    let k = 'b: Concrete |#h: [fn(v: 'b) -> i64, null] = null, x: i64| x;
    let mut t = f;
    t <- k;
    select t(3) { 3 => "k", _ => never() }
}
"#, |v: Result<&Value>| matches!(v, Ok(Value::String(s)) if &**s == "k"); FuseExpect::None);

// A variadic builtin is called as one where its own type is at hand, a
// field or an element among them; held as a function type that lists its
// arguments it is refused, at the check and in an instance alike.
run!(
    variadic_called_through_data,
    r#"{ let s = {f: all}; let t = (all, 1); (s.f(2, 2), t.0(3, 3)) }"#,
    prints("[i64:2, i64:3]");
    FuseExpect::None
);

run!(
    variadic_held_as_a_fixed_function_type_is_refused,
    r#"{ let f: fn(x: i64) -> i64 = all; f(1) }"#,
    refused("a variadic function where one of 1 arguments is wanted");
    FuseExpect::None
);

run!(
    variadic_passed_as_a_fixed_function_type_in_a_body_is_refused,
    r#"{ let h = |f: fn(x: i64) -> i64| f(1); let k = |u: i64| h(all); k(1) }"#,
    refused("a variadic function where one of 1 arguments is wanted");
    FuseExpect::None
);

// A function that holds a generic builtin in its result, called through a
// collection or by another function: the instance built for the call is
// held to nothing its definition's check did not ask.
run!(
    a_function_holding_a_generic_builtin_is_called_through_a_collection,
    r#"{ let t = |x| [once, x]; array::len(array::flat_map([1], t)) }"#,
    is(Value::I64(2));
    FuseExpect::None
);

run!(
    a_function_holding_a_generic_builtin_is_called_by_another,
    r#"{ let t = |x| [once, x]; let u = |f| f(1); array::len(u(t)) }"#,
    is(Value::I64(2));
    FuseExpect::None
);

run!(
    a_function_holding_uncalled_function_bounded_builtin_is_refused,
    r#"{ let t = |x| [queuefn, x]; let u = |f| f(1); array::len(u(t)) }"#,
    refused("must be a function here");
    FuseExpect::None
);

// A labeled default the compile rewrites, or that holds something it
// rewrites (a seq, a trait method named as a value): a call that omits
// the label builds the default over the definition's own rewrite, so it
// finds the types the definition's check recorded.
run!(
    an_omitted_default_holding_a_seq_builds,
    r#"{ let f = |#k = { let out = seq 0 { let r = 0; r }; 1 }, y| (k, y); f("s") }"#,
    prints(r#"[i64:1, "s"]"#)
);

run!(
    an_omitted_default_that_is_a_seq_builds,
    r#"{ let f = |#k: i64 = seq 0 { 5 }, y| (k, y); f("s") }"#,
    prints(r#"[i64:5, "s"]"#)
);

run!(
    an_omitted_default_that_is_a_trait_method_builds,
    r#"{
    trait Desc { val desc: fn(self) -> string };
    impl Desc for i64 { let desc = |x| "i" };
    let f = |#show: fn(x: i64) -> string = Desc::desc, y: i64| show(y);
    f(1)
}"#,
    prints(r#""i""#)
);

run!(
    an_omitted_default_holding_a_function_with_a_seq_builds,
    r#"{ let f = |#k = |q| { let step = 0; let out = seq 0 { let r = 0; r }; step }, y: 'a, z| k;
        let r = f(-1.0 / 0.0, "s"); r(1.5) }"#,
    is(Value::I64(0));
    FuseExpect::None
);

// A function inside another calls a generic function over a value built
// from the outer parameter: the inner call's type is the outer scheme's,
// so each instance of the outer function has its own.
run!(
    a_nested_function_s_call_over_the_outer_parameter_builds,
    r#"{ let f = |x| { let z = [x]; let g = |y: i64| array::len(z); let r = g(0); r };
        (f(3), f("s")) }"#,
    prints("[i64:1, i64:1]")
);

// A callback over a collection nothing is in: its parameter is no type,
// whatever its uses would ask of a value.
run!(
    an_indexing_callback_over_no_value_builds,
    r#"{ let second = |xs| xs[1]$; let a: Array<string> = array::map(never(), second); 0 }"#,
    is(Value::I64(0));
    FuseExpect::None
);

run!(
    a_selecting_callback_over_no_value_builds,
    r#"{ let f = |x| select x { i64 as n => n, string as s => s };
        let a = array::map(never(), f); 0 }"#,
    is(Value::I64(0));
    FuseExpect::None
);

run!(
    a_folding_callback_over_no_value_builds,
    r#"{ let second = |acc, xs| xs[1]$; let a = array::fold(never(), "x", second); 0 }"#,
    is(Value::I64(0));
    FuseExpect::None
);

// An argument that is no value says nothing of its parameter: the
// instance keeps the definition's own type for it, a trait method's
// callback included, which a collection is built from.
run!(
    a_trait_s_fold_over_a_callback_that_is_no_value_builds,
    r#"{ let c = ["a", "b"]; let r = Collection::fold(c, 0, never()); 0 }"#,
    is(Value::I64(0))
);

run!(
    a_generic_function_s_trait_call_over_a_callback_that_is_no_value_builds,
    r#"{ let csize = 'c: Collection |c: 'c| Collection::fold(c, 0, never());
        let r = (csize(["a", "b"]), csize([<1, 2, 3>])); 0 }"#,
    is(Value::I64(0));
    FuseExpect::None
);

// A function that returns what a typed read makes, through a `$` or a
// `?`, is as generic in it as one that returns the read's result whole:
// the definition checks, each call decides the type by what is asked of
// its result, and a call nothing asks a type of is refused there.
run!(
    a_function_returning_a_typed_read_through_or_never_is_decided_by_its_call,
    r#"{ let t = |k: i64| str::parse("[k]")$; let m: i64 = t(0); m }"#,
    is(Value::I64(0));
    FuseExpect::None
);

run!(
    a_function_returning_a_typed_read_is_decided_by_each_call,
    r#"{ let t = |k: i64| str::parse("[k]")$; let a: i64 = t(1); let b: f64 = t(2); (a, b) }"#,
    prints("[i64:1, f64:2.]")
);

run!(
    a_function_returning_a_typed_read_checks_uncalled,
    r#"{ let t = |k: i64| str::parse("[k]")$; 0 }"#,
    is(Value::I64(0))
);

run!(
    a_function_returning_a_typed_read_through_a_raise_is_decided_by_its_call,
    r#"{ let t = |k: i64| str::parse("[k]")?; let a: i64 = t(7); a }"#,
    is(Value::I64(7));
    FuseExpect::None
);

run!(
    a_named_callback_returning_a_typed_read_is_decided_by_the_collection,
    r#"{ let t = |s| json::read(s)$; let a: Array<bool> = array::map(["true"], t); a }"#,
    prints("[true]");
    FuseExpect::None
);

run!(
    a_function_a_call_returns_that_returns_a_typed_read_is_decided_by_its_call,
    r#"{ let mk = |z| |k: i64| str::parse("[k]")$; let t = mk(0); let m: i64 = t(3); m }"#,
    is(Value::I64(3));
    FuseExpect::None
);

run!(
    a_call_of_a_function_returning_a_typed_read_nothing_asks_is_refused,
    r#"{ let t = |k: i64| str::parse("[k]")$; t(0) }"#,
    refused("the type 'b must be known here, an operation reads it to know what to make");
    FuseExpect::None
);

// What a `?` or a `$` leaves is the scheme's only where it goes to one of
// the scheme's variables. A decided value a field is read from after the
// `$` is the definition's own: every instance reads the one type.
run!(
    a_field_read_of_what_a_strip_leaves_in_a_function_is_the_definitions,
    "{ let f = |v| { let r = cast<{ x: i64 }>({ x: 1 }); r$.x }; f(0) }",
    is(Value::I64(1))
);

run!(
    a_field_read_of_what_a_strip_leaves_under_local_type_names_is_the_definitions,
    "{ let rec f = |v| { type I<'a> = 'a; type B = I<{ x: i64 }>; type A = I<B>; \
       let r = cast<A>({ x: 1 }); r$.x }; f(0) }",
    is(Value::I64(1))
);

// What a `?` raises goes to the scheme's variable its handler reads, and
// is the scheme's too: a function called where it is written raises an
// error made of its argument, and the instance's error is of that
// argument's type.
run!(
    a_function_called_in_place_raises_an_error_of_its_argument,
    "{ let mut got = never(); catch(e) got <- select e.0.error { `E(n) => n }; \
       (|x| error(`E(x))?)(7); got }",
    is(Value::I64(7))
);

run!(
    a_function_called_in_place_raises_a_named_error_of_its_argument,
    "{ let mut got = never(); catch(e) got <- select e.0.error { `E(n) => n }; \
       (|x| { let e = error(`E(x)); e? })(7); got }",
    is(Value::I64(7))
);

// A cell a function inside another leaves undecided because of the outer
// one's parameter is the outer one's to leave to its instances: the
// arithmetic of a recursive function two definitions deep is judged at
// each call of the outermost.
run!(
    arithmetic_over_an_outer_parameter_two_definitions_deep_is_judged_at_the_call,
    "{ let f = |a| { let g = |x| { \
         let rec s = |n| select n { 0 => 0, _ => s(n - a) }; s(3) }; g(0) }; f(1.0) }",
    refused("cannot compute with [i64, f64]: both operands must be one numeric type")
);

run!(
    arithmetic_over_an_outer_parameter_through_a_returned_function_is_judged_at_the_call,
    "{ let f = |a| { let g = |x| { \
         let rec s = |n| select n { 0 => 0, _ => s(n - a) }; s(3) }; g }; (f(1.0))(0) }",
    refused("cannot compute with [i64, f64]: both operands must be one numeric type")
);

run!(
    arithmetic_over_an_outer_parameter_two_definitions_deep_runs_at_one_type,
    "{ let f = |a| { let g = |x| { \
         let rec s = |n| select n { 0 => 0, _ => s(n - a) }; s(3) }; g(0) }; f(1) }",
    is(Value::I64(0))
);

// A parameter no value reaches takes the type its uses demand, but never
// one that would hold the parameter itself: it is no type then, and the
// function checks as one nothing calls.
run!(
    an_uncalled_functions_parameter_its_own_use_would_hold_is_no_type,
    "{ |x| [x, cast<string>(x), `N(\"foobarbaz\"), |acc, (k, v)| map::insert(acc, k, x)]; \
       100 }",
    is(Value::I64(100))
);

run!(
    a_read_functions_parameter_passed_itself_through_a_binding_is_no_type,
    "{ let r = |x| { let inp = x; \
         let inner = select true { true => { let x = inp; let y = inp; (x, y) }, \
                                   false => (0, 0) }; \
         x(inner) }; r; 1 }",
    is(Value::I64(1))
);

// An unnamed lambda with a bare type variable cannot be generalized; bound
// with `let`, each instance of the enclosing function decides the variable.
run!(
    a_bare_variable_of_a_lambda_called_in_place_is_each_instances,
    "{ let ka = |s| { let r = (|x: [i64, 'a]| -> [i64, 'a] x)(s); \"[r]\" }; \
       (ka(\"abc\"), ka(1.5)) }",
    refused("cannot be generalized");
    FuseExpect::None
);

run!(
    a_bare_variable_of_a_let_lambda_under_a_select_is_each_instances,
    "{ let ka = |v| select v { \
         f32 as f => 1, \
         string as s => { let id = |x: [i64, 'a]| -> [i64, 'a] x; \"text, [id(s)]\" }, \
         `A => \"A\" }; \
       (ka(\"x\"), array::map(cast<Array<[f32, string, `A]>>([\"y\", \"z\"])$, ka)) }",
    prints(r#"["text, x", ["text, y", "text, z"]]"#)
);

// A `$` whose operand waits on a binding of the code around is paid after
// its function closes. What it leaves then reaches the function's result
// through a dereference, a field, an index or a call, none of which a copy
// of the scheme replays: such a result is the one type the code around
// decides, at every call.
run!(
    a_dereference_of_what_a_late_strip_leaves_is_the_calls_result,
    "{ let v1 = [&\"a\"]; let v4 = |v5: i64| { let t = v1[-1]; *(t$) }; v4(1) }",
    is(Value::String("a".into()));
    FuseExpect::None
);

run!(
    a_dereference_of_what_a_late_strip_leaves_holds_the_call_to_its_type,
    "{ let v1 = [&\"a\"]; let v4 = |v5: i64| { let t = v1[-1]; *(t$) }; \
       let s: i64 = v4(1); s }",
    refused("type mismatch i64 does not contain string")
);

run!(
    a_dereference_of_what_a_late_strip_leaves_is_placed_among_a_selects_patterns,
    "{ let v1 = [&\"a\"]; \
       let v4 = |v5: i64| { let t = v1[-1]; \
         select v5 { 0 => *(t$), _ => error(\"a\") } }; \
       select v4(0) { error as _ => \"e\", string as n => n } }",
    is(Value::String("a".into()))
);

run!(
    a_field_of_what_a_late_strip_leaves_holds_the_call_to_its_type,
    "{ let v1 = [{x: \"a\"}]; let v4 = |v5: i64| { let t = v1[-1]; (t$).x }; \
       let s: i64 = v4(1); s }",
    refused("type mismatch i64 does not contain string")
);

run!(
    a_strip_of_an_element_of_what_a_late_strip_leaves_holds_the_call_to_its_type,
    "{ let v1 = [[&\"a\"]]; let v4 = |v5: i64| { let t = v1[-1]; *((t$)[0]$) }; \
       let s: i64 = v4(1); s }",
    refused("type mismatch i64 does not contain string")
);

run!(
    a_strip_of_an_element_of_what_a_late_strip_leaves_is_the_calls_result,
    "{ let v1 = [[&\"a\"]]; let v4 = |v5: i64| { let t = v1[-1]; *((t$)[0]$) }; v4(1) }",
    is(Value::String("a".into()));
    FuseExpect::None
);

run!(
    a_call_of_what_a_late_strip_leaves_holds_its_argument_to_the_parameter,
    "{ let fs = [|x: i64| x + 1]; let v4 = |a| { let t = fs[0]; (t$)(a) }; v4(\"s\") }",
    refused("type mismatch i64 does not contain string")
);

run!(
    a_call_of_what_a_late_strip_leaves_runs,
    "{ let fs = [|x: i64| x + 1]; let v4 = |a| { let t = fs[0]; (t$)(a) }; v4(41) }",
    is(Value::I64(42));
    FuseExpect::None
);

// A comparison one of whose operands waits on a variable of the function is
// each call's to judge, whether the operand is written in place or bound
// first.
run!(
    a_comparison_over_a_bound_operand_that_waits_on_a_parameter_is_each_calls,
    "{ let f = |x| [<1>] == { let t = [<x>]; t }; (f(1), f(2)) }",
    prints("[true, false]")
);

run!(
    a_comparison_over_a_bound_operand_that_waits_on_a_parameter_is_refused_at_the_call,
    "{ let f = |x| [<1>] == { let t = [<x>]; t }; f(\"a\") }",
    refused("cannot compare List<i64> with List<string>")
);

run!(
    a_comparison_over_a_bound_operand_in_a_function_nothing_calls_checks,
    "{ let f = |x, y| cast<[i64, duration]>(\"3.0\")$ == { let t = [<0, x>]; t }; 1 }",
    is(Value::I64(1))
);

// A binding outside a function that the function computes with beside its
// parameter is one type, as the operand it flows into is: with nothing
// flowing into it it is none, so a read of the function nothing calls checks
// as its definition does, and a call gives the binding its argument's type.
run!(
    a_read_nothing_calls_of_a_function_computing_with_a_binding_nothing_reaches_checks,
    "{ let y = never(); let t = |x| x + y; let m = t; 42 }",
    is(Value::I64(42))
);

run!(
    a_block_ending_in_a_read_of_a_function_computing_with_a_binding_nothing_reaches_checks,
    "{ let y = array::iter(never()); let t = |x| x + y; \
       let m = { let z = 1; { let q = t; q } }; 42 }",
    is(Value::I64(42));
    FuseExpect::None
);

run!(
    a_call_of_a_function_computing_with_a_binding_nothing_reaches_types_the_binding,
    "{ let y = never(); let t = |x| x + y; let m = t; (m(1), y + 2.0) }",
    refused("type mismatch f64 does not contain i64")
);

run!(
    calls_at_two_types_of_a_function_computing_with_a_binding_nothing_reaches_are_refused,
    "{ let y = never(); let t = |x| x + y; let m = t; (m(1), m(2.0)) }",
    refused("cannot compute with [i64, f64]: both operands must be one numeric type")
);

run!(
    a_binding_of_two_types_a_function_computes_with_is_refused_written_before_or_after,
    "{ let mut y = never(); let t = |x| x + y; y <- 1; y <- 2.5; 0 }",
    refused("cannot compute with [i64, f64]: both operands must be one numeric type")
);

// What is asked of a binding outside a function is asked of it after the
// function closes too, so it is no part of what the function's parameter is
// held to: the definition checks whichever is written first, and a call's
// argument is judged where it flows into the binding.
run!(
    a_parameter_computed_with_a_binding_used_as_a_function_checks_written_before_the_use,
    "{ let y = array::iter(never()); let t = |x| x + y; let m = array::map([1], y); 42 }",
    is(Value::I64(42));
    FuseExpect::None
);

run!(
    a_parameter_computed_with_a_binding_used_as_a_function_checks_written_after_the_use,
    "{ let y = array::iter(never()); let m = array::map([1], y); let t = |x| x + y; 42 }",
    is(Value::I64(42));
    FuseExpect::None
);

run!(
    a_call_of_a_function_computing_with_a_binding_used_as_a_function_is_refused_before_the_use,
    "{ let y = array::iter(never()); let t = |x| x + y; let m = array::map([1], y); t(1) }",
    refused("does not contain i64")
);

run!(
    a_call_of_a_function_computing_with_a_binding_used_as_a_function_is_refused_after_the_use,
    "{ let y = array::iter(never()); let m = array::map([1], y); let t = |x| x + y; t(1) }",
    refused("does not contain i64")
);

run!(
    a_parameter_used_as_a_number_and_as_a_function_is_refused_when_called,
    "{ let t = |x| { let g = |z| z + x; x(1) }; t(1) }",
    refused("does not contain i64")
);

// A recursive function's result reaches a lambda called where it is written
// through the cell the lambda's own call left, which took the result's type
// after the lambda closed: each instance of the function has it.
run!(
    a_recursive_function_called_through_a_lambda_written_in_place_builds,
    "{ let rec f = |x: i64| select x > 5 { true => (|v| f(v))(x - 1), false => x }; f(8) }",
    is(Value::I64(5))
);

run!(
    a_recursive_function_called_through_a_lambda_in_a_guarded_arm_builds,
    "{ let rec f = |x: i64| select x { x if never() => (|v| f(v))(x), x => x }; \
       any(f(0), 7) }",
    is(Value::I64(7));
    FuseExpect::None
);

// A cell nothing flows into and nothing is asked of holds what the cells
// that flow into it become, whichever is fixed first: a callback's parameter
// is the type a builtin's variable took from what was asked of its result.
run!(
    a_seq_triggered_by_a_binding_nothing_reaches_builds_in_a_function,
    "{ let n = never(); let probe = |t: i64| seq let k = n { t + k; k }; any(probe(24), 3) }",
    is(Value::I64(3))
);

// A function's result that holds only what a select over a bound operand
// leaves is the type that select's result takes, fixed around it.
run!(
    a_read_nothing_calls_of_a_function_selecting_over_a_bound_operand_checks,
    "{ let f = |acc, v| select { let t = v; t } % 2 { 0 => v, _ => acc }; \
       let m = { let z = 1; { let q = f; q } }; 7 }",
    is(Value::I64(7))
);

// Function formal parameters are immutable, including in callbacks and
// functions passed as arguments, whether written directly or via `&mut`.
run!(
    a_callback_writes_its_parameter_a_type_its_site_never_passes,
    "{ let m = array::map([1], |x| { x <- \"hello\"; \
       select x { i64 as n => n + 1, string as s => str::len(s) } }); \
     array::group(m, |i, _| i == 2) }",
    refused("function parameters are immutable");
    FuseExpect::None
);

run!(
    a_declared_callback_parameter_is_written_past_its_site,
    "{ let m = array::map([1], |x: [i64, string]| { x <- \"hello\"; \
       select x { i64 as n => n + 1, string as s => str::len(s) } }); \
     array::group(m, |i, _| i == 2) }",
    refused("function parameters are immutable");
    FuseExpect::None
);

run!(
    a_function_passed_as_an_argument_writes_its_parameter_past_its_site,
    "{ let apply = |g: fn(x: i64) -> i64, v: i64| g(v); \
       let r = apply(|x| { x <- \"hello\"; \
         select x { i64 as n => n + 1, string as s => str::len(s) } }, 1); \
     array::group(r, |i, _| i == 2) }",
    refused("function parameters are immutable");
    FuseExpect::None
);

run!(
    a_callback_writes_its_parameter_through_a_reference,
    "{ let m = array::map([1], |x| { let r = &mut x; *r <- \"hello\"; x }); \
     array::group(m, |i, _| i == 2) }",
    refused("function parameters are immutable");
    FuseExpect::None
);

// A parameter nothing writes holds what its site passes, and is typed by
// it: the callback fuses over an i64 where it is declared to take more.
run!(
    a_parameter_nothing_writes_is_its_sites_type,
    "array::map([1], |x: [i64, string]| \
       #[native] select x { i64 as n => n + 1, string as s => str::len(s) })",
    prints("[i64:2]");
    FuseExpect::Jit
);

// A deferred select inside a function waiting on an outer binding does not
// quantify its result before the outer binding settles: every arm reaches
// the function's return type.
run!(
    deferred_select_over_outer_cell_in_lambda_keeps_all_arms,
    r#"{
    let mut name = "a";
    let r = args::parse(args::command(#name: "test", [args::flag(#name)]));
    name <- r ~ "b";
    let f = |x: i64| select map::get(((|_| (|_| r)(0)$)(0)).values, "b") {
        null => all,
        s => s
    };
    select f(0) { string as s => s, _ => never() }
}"#,
    prints("\"false\"")
);

run!(
    deferred_select_over_outer_cell_in_default_builds,
    r#"{
    let name = "a";
    let r = { let f = |a: i64| { let g = |b: i64|
        args::parse(args::command(#name: "test", [{ let h = |c: i64| args::flag(#name); h(0) }])); g(0) }; f(0) };
    let f = |#d = select map::get(r$.values, "b") { null => never(), s => s }, x: i64| x;
    f(0)
}"#,
    is(Value::I64(0))
);

// Cross-depth flows from a pending select's bind into a deeper labeled
// default wait for the select before the default's parameter is fixed.
run!(
    pending_select_holds_negatively_extruded_default_cell,
    r#"{
    let l = [<1, 2, 0>];
    let f = |#d = select l {
        [<>] => -1,
        [<_, t..>] => { let g = |x: i64| list::len(t); g(0) }
    }, x: i64| d;
    f(0)
}"#,
    is(Value::I64(2))
);

run!(
    pending_select_holds_nested_default_argument_cell,
    r#"{
    let a = 3;
    let f = |x: i64| select (
        (|k: i64| (|b: i64| 1)(0))(0),
        (|k: i64| (|b: i64| a % (|c: i64| 100)(0))(0))(0)
    ) {
        (0, y) => { let g = |#d = { let h = |#d = y, z: i64| z; h(0) }, z: i64| z; g(0) },
        (u, y) => u + y
    };
    f(0)
}"#,
    is(Value::I64(4))
);

// Copying or freezing a nested scheme preserves already-decided feeders
// from enclosing scopes.
run!(
    nested_default_keeps_outer_decided_feeder,
    r#"{
    let f = |x| {
        let s = |n, acc| {
            let g = |#d = { let h = |#d = n, z: i64| d; h(0) }, z: i64| d + z;
            g(1)
        };
        s(41, 0)
    };
    f("foo")
}"#,
    is(Value::I64(42))
);

run!(
    nested_default_keeps_captured_lambda_feeder,
    r#"{
    let f = |#d = 200, x: i64| {
        let g = |a: i64| {
            let h = |b: i64| d;
            (|c: i64| (|e: i64| h(0))(0))(0)
        };
        (|a: i64| (|b: i64| { let u = |#d = g(0), z: i64| d + z; u(1) })(0))(0)
    };
    f(0)
}"#,
    is(Value::I64(201))
);

// An undecided local cell whose upper bounds flow into a closing scheme's
// quantified variable belongs to its instances rather than mutating the
// original scheme when outer fixing runs.
run!(
    undecided_local_flowing_into_scheme_variable_in_default,
    r#"{
    let f = |#d = {
        let a = never();
        array::find_map(a, |x: i64| { let g = |y: i64| a; g(0) })
    }, x: i64| any(d, x);
    f(7)
}"#,
    is(Value::I64(7));
    FuseExpect::None
);

run!(
    callback_inside_labeled_default_decides_error_cell,
    r#"{
    let outer = |#d = {
        let inner = |#d = {
            let f = |i: i64| (|a: i64| (|b: i64| { let g = |#d = i - 1, x: i64| x; g(0) })(0))(0);
            let mut h = f;
            h <- (|x: i64| {
                let g = |#d = (|a: i64| (|b: i64| |i| i * { let k = |#d = 10, x| d; k(0) })(0))(0), x: i64| d;
                g(0)
            })(0);
            filter(h(-1), |v| {
                let b = true;
                let xs = { let g = |#d = select b { true => [], false => [1] }, x: i64| d; g(0) };
                array::len(xs) > 20
            })
        }, x: i64| x;
        inner(0)
    }, x: i64| 0;
    outer(0)
}"#,
    is(Value::I64(0));
    FuseExpect::Jit
);

run!(
    callback_over_struct_mutated_in_uncalled_nested_lambda,
    r#"{
    let f = |a: i64| {
        let g = |b: i64| {
            let mut selected = { x: 0, y: 0 };
            let handle = |e: [`Down, `Left, `Right, `Up]| -> `Stop select e {
                e@ `Left => {
                    selected <- e ~ (|p: i64| (|q: i64| { selected with x: selected.x - 1 })(0))(0);
                    `Stop
                },
                e@ `Right => {
                    selected <- e ~ { selected with x: selected.x + 1 };
                    `Stop
                },
                e@ `Down => {
                    selected <- (|p| (|q: i64| e ~ { selected with y: selected.y + 1 })(0))(0);
                    `Stop
                },
                e@ `Up => {
                    selected <- e ~ { selected with y: selected.y - 1 };
                    `Stop
                }
            };
            array::group(selected, |n, _| n == 1)
        };
        g(0)
    };
    array::len(f(0))
}"#,
    is(Value::I64(1));
    FuseExpect::Jit
);

run!(
    type_directed_parse_inside_optional_default_builds,
    r#"{
    let p = |s: string| -> { x: i64, y: string } {
        let r = {
            let f = |x| {
                let g = |#d = str::parse(s), x: i64| d;
                g(0)
            }$;
            f(0)
        };
        r
    };
    let { x, y } = p("\[\[\"x\", 41\], \[\"y\", \"z\"\]\]");
    (x + 1, y)
}"#,
    prints(r#"[i64:42, "z"]"#);
    FuseExpect::Jit
);

run!(
    block_wrap_outer_tuple_and_struct_in_nested_lambdas,
    r#"{
    let ts = array::map([((1, 2), 2), ((3, 4), 20)], |(pt, n)| {
        let f = |a: i64| {
            let g = |b: i64| ({ let t = pt; t }).0 + pt.1;
            g(0)
        };
        f(0) + n
    });
    let rows: Array<{ n: i64, t: [null, duration] }> = [
        { n: 1, t: duration:1.s },
        { n: 2, t: null }
    ];
    let bs = array::map(rows, |r| select r.t {
        null as _ => 0,
        _ => {
            let f = |x: i64| ({ let s = r; s }).n;
            (|a: i64| (|b: i64| f(-1))(0))(0)
        }
    });
    (ts, bs)
}"#,
    prints("[[i64:5, i64:27], [i64:1, i64:0]]");
    FuseExpect::Jit
);

run!(
    block_wrap_type_directed_scheme_forwarding,
    r#"{
    let f = |x: i64| ({
        let g = |#d = str::parse, x: i64| d;
        (|a: i64| (|b: i64| g)(0))(0)(0)
    })("42")$;
    let r: i64 = ((|a: i64| (|b: i64| { let h = f; h })(0))(0))(0);
    r
}"#,
    is(Value::I64(42));
    FuseExpect::None
);

run!(
    block_wrap_singleton_propagates_through_nested_lambda,
    r#"{
    let k = |y| |a, b| {
        let f = |#d = {
            let s = select (|x: i64| true)(0) { true => a, false => b };
            (|p: i64| (|q: i64| s + { let t = a; t })(0))(0)
        }, x: i64| d;
        f(0)
    };
    k(0)(20, 1)
}"#,
    is(Value::I64(40));
    FuseExpect::None
);

run!(
    nested_lambda_outer_capture_cycle_refused,
    r#"{
    type B<'p> = Abstract<'p>;
    let t = sys::time::timer(duration:10.ms, false);
    let mut b = B(|r| { let _ = *r; 1 });
    let f = |r| {
        let g = |a: i64| { *r <- t ~ b.0; 2 };
        g(0);
        2
    };
    let mut slot = never();
    f(&mut slot);
    b <- B(f);
    0
}"#,
    refused("infinite type: a variable holds itself");
    FuseExpect::None
);

run!(
    nested_lambda_outer_capture_widening_refused,
    r#"{
    type B<'p> = Abstract<'p>;
    let t = sys::time::timer(duration:10.ms, false);
    let mut b = B(1);
    let f = |x| {
        let mut m = x;
        let g = |a: i64| {
            let c = b;
            m <- t ~ c.0;
            2
        };
        g(0);
        m
    };
    let y = f(1);
    b <- B("hello");
    y + 1
}"#,
    refused("type mismatch i64 does not contain string");
    FuseExpect::None
);

run!(
    queuefn_constant_callee_in_dynamic_branch_delivers_on_entry,
    r#"{
    let mut c = 0;
    c <- select c { n if n < 5 => n + 1, _ => never() };
    let k = 100;
    let f = |x: i64, y: i64| -> i64 { let g = |#d = x + y, z: i64| z; g(0) };
    let q = queuefn(#clock: c, (|a: i64| f)(0));
    let xs = select c { n if n < 2 => [1], _ => [1, 2] };
    let rq = array::map(xs, |x| q(x, k));
    select c { 5 => rq, _ => never() }
}"#,
    prints("[i64:0, i64:0]")
);

run!(
    instance_above_skips_earlier_task_open_cells,
    r#"{
    let _ = {
        "a" => 1,
        "b" => 2,
        "c" => {
            let mut feedback: Any = never();
            let qf = (|#d = queuefn(#clock: feedback, |x: i64| -> i64 x + 1), x: i64| d)(0);
            let out = (|a: i64| (|b: i64| qf(array::iter([10, 20, 30])))(0))(never(""));
            feedback <- out
        }
    };
    1
}"#,
    is(Value::I64(1));
    FuseExpect::None
);

run!(
    checked_default_handles_normalized_error_and_demanded_types,
    r#"{
    trait Ctor { val size: fn(self<'a>) -> i64 };
    let f = { let h = 'c: Ctor |x: ['z, 'c<i64>]| 100; let g = |#d = h, x: i64| d; g(0) };
    let b = true;
    let e: [Error<i64>, Error<string>] = {
        let g = |#d = select b { true => error(1), false => error("x") }, x: i64| d;
        g(0)
    };
    let t = never();
    let u = never();
    let _ = t + (|a: i64| (|#d = u, x: i64| x)(0))(0);
    let _ = t < u;
    let mut w = never();
    let _ = w + w;
    w <- 2.5;
    (f(`C("a", 0)), select e { error as _ => 1 })
}"#,
    prints("[i64:100, i64:1]")
);

run!(
    mut_fn_written_in_nested_lambda_not_statically_bound,
    r#"{
    let apply2 = |#k = 0, f: fn(x: i64) -> i64, g: fn(x: i64) -> i64| {
        let mut h = f;
        let r = h(k);
        let w = |_: i64| { h <- g; 0 };
        let _ = g(w(0));
        select r { 2 => r, _ => never() }
    };
    let shadowed = |f: fn(x: i64) -> i64| {
        let a = f(1);
        let mut f = |x: i64| x + 10;
        f <- |x: i64| x + 20;
        select f(1) { 21 => a + 21, _ => never() }
    };
    (apply2(|x| x, |x| x + 2), shadowed(|x| x + 1))
}"#,
    prints("[i64:2, i64:23]");
    FuseExpect::Jit
);

run!(
    written_formal_in_nested_lambda_refused,
    r#"{
    let apply2 = |#k = 0, f: fn(x: i64) -> i64, g: fn(x: i64) -> i64| {
        let r = f(k);
        let w = |_: i64| { f <- g; 0 };
        let _ = g(w(0));
        r
    };
    apply2(|x| x, |x| x + 2)
}"#,
    refused("function parameters are immutable");
    FuseExpect::None
);

run!(
    escaped_closure_outlives_deleted_map_slot_arena,
    r#"{
    let mut n = 0;
    n <- select n { k if k < 6 => k + 1, _ => never() };
    let src = select n { k if k < 2 => [10], _ => [] };
    let gs = array::map(src, |k| {
        let f = {
            let g = |#d = (|_: i64| (|x: i64| -> i64 x * k)), _: i64| d;
            g(0)
        };
        f(0)
    });
    let mut saved: fn(x: i64) -> i64 = never();
    saved <- gs[0]$;
    select n { 4 => saved(4), _ => never() }
}"#,
    is(Value::I64(40))
);

run!(
    deferred_unknown_label_placed_at_call_site,
    "{\n    let mut f = never();\n    let res = f(#unknown: 1, 1);\n    f <- |#foo = 42, x| foo + x;\n    res\n}",
    |v: Result<&Value>| match v {
        Err(e) => {
            let msg = format!("{e:#}");
            let line = e
                .downcast_ref::<graphix_compiler::expr::ErrorSite>()
                .map(|s| s.expr().pos.line)
                .or_else(|| {
                    e.downcast_ref::<graphix_compiler::expr::ParserContext>()
                        .map(|p| p.pos.line)
                });
            msg.contains("no argument #unknown") && line == Some(3)
        }
        Ok(_) => false,
    };
    FuseExpect::None
);

run!(
    function_bound_not_implied_by_fn_type_with_bottom,
    r#"{
        let wrap = 'a: fn(x: i64) -> i64 |c: Array<'a>| -> 'a queuefn(#clock: 1, never());
        wrap([])
    }"#,
    refused("the body needs 'a within Function, which the signature does not declare");
    FuseExpect::None
);

run!(
    function_bound_not_implied_by_fn_type_with_defaulted_arg,
    r#"{
        let wrap = 'a: fn(x: i64) -> i64 |f: 'a| -> 'a queuefn(#clock: 1, f);
        let g: fn(x: i64) -> i64 = |#d: i64 = 1, x: i64| d + x;
        wrap(g)
    }"#,
    refused("the body needs 'a within Function, which the signature does not declare");
    FuseExpect::None
);

run!(
    nested_open_cells_in_default_seq_empty_array,
    r#"{
        let mut a = 0;
        let mut r = 0;
        let f = |#d = seq [] { a <- 1; a <- 2; r <- a }, x: i64| x;
        f(42)
    }"#,
    |v: Result<&Value>| matches!(v, Ok(Value::I64(42)))
);

run!(
    nested_open_cells_in_filter_empty_collections,
    r#"{
        let f = |x: i64| {
            let _ = filter([], |_| true);
            let _ = filter([<>], |_| true);
            let _ = filter({}, |_| true);
            let u = select x { 0 => 1, _ => [] };
            let _ = filter(u, |_| true);
            x + 1
        };
        f(41)
    }"#,
    |v: Result<&Value>| matches!(v, Ok(Value::I64(42)))
);

run!(
    nested_open_cells_in_poly_return_stay_polymorphic,
    r#"{
        let mk = |_: i64| [];
        (array::push(mk(0), 1), array::push(mk(0), "a"))
    }"#,
    |v: Result<&Value>| match v {
        Ok(Value::Array(pair)) if pair.len() == 2 => match (&pair[0], &pair[1]) {
            (Value::Array(a), Value::Array(b)) => {
                a.as_ref() == [Value::I64(1)]
                    && b.as_ref() == [Value::String(arcstr::literal!("a"))]
            }
            _ => false,
        },
        _ => false,
    }
);

run!(
    deriving_unmade_empty_sibling_bool_upper_bound,
    r#"{
        let outer = |_: i64| {
            let mid = |#d = {
                let x = { let mk = |_: i64| never(); mk(0) };
                select 0 {
                    0 => select { let inner = |a| x.baz; inner(0) } { error as _ => true, _ => false },
                    _ => x
                }
            }, z| z;
            mid(0)
        };
        outer(0)
    }"#,
    is(Value::I64(0));
    FuseExpect::None
);

run!(
    deriving_unmade_empty_sibling_struct_upper_bound,
    r#"{
        let outer = |_: i64| {
            let mid = |#d = {
                let x = { let mk = |_: i64| never(); mk(0) };
                select 0 {
                    0 => { let _ = { let inner = |a| x.baz; inner(0) }; { a: 1 } },
                    _ => x
                }
            }, z| z;
            mid(0)
        };
        outer(0)
    }"#,
    is(Value::I64(0))
);

run!(
    unnamed_lambda_with_trait_param_refused,
    r#"{
        use Collection::*;
        let wrap = |_: i64| (|c: Collection, y| map(c, |x| y));
        wrap(0)
    }"#,
    refused("an unnamed lambda cannot be generic");
    FuseExpect::None
);

run!(
    dynamic_closure_defining_generic_map_helper,
    r#"{
        let outer = |_: i64| |_: i64| {
            let n = |a, f: fn(x: 'a) -> 'b| -> Array<'b> {
                let g = f;
                array::map(a, |v| ({ let inner = |_| g; inner(0) })(v))
            };
            n(["a"], |s| "[s]!")
        };
        (outer(0))(0)
    }"#,
    prints(r#"["a!"]"#);
    FuseExpect::None
);

run!(
    rev1231_06_stored_callback_keeps_state_across_sleep,
    r#"{
        type F = fn(x: i64) -> i64;
        let empty = |x: i64| -> i64 0;
        let mut step = 0;
        step <- select step { n if n < 12 => n + 1, _ => never() };
        let ev = select step { n if n > 0 && n <= 9 => n, _ => never() };
        let panel = |open: bool, body: F, x: i64| -> i64 {
            let mut content: fn() -> F = || empty;
            let show = |f: fn() -> F| -> null { content <- x ~ f; null };
            show(|| body);
            let view = content();
            select open { true => view(x), false => -1 }
        };
        let open = select ev { 5 | 6 => false, _ => true };
        let out = panel(open, |x| panel(true, |x| count(x), x), ev);
        let mut log = [];
        log <- out ~ array::push(log, out);
        select step { 12 => log, _ => never() }
    }"#,
    prints("[i64:0, i64:0, i64:1, i64:2, i64:-1, i64:-1, i64:3, i64:4, i64:5]");
    FuseExpect::Jit
);

run!(
    rev1231_06_seqq_reads_fresh_value_written_through_stored_closure,
    r#"{
        type F = fn(x: i64) -> i64;
        let mut step = 0;
        step <- select step { n if n < 12 => n + 1, _ => never() };
        let mut k = 0;
        let mut price: F = |x| x;
        let mut price_imm: F = |x| x;
        let mut price_wrap: F = |x| x;
        let install = |t: i64| -> null {
            let mut f: F = |x| x;
            f <- t ~ (|x| x + k);
            let g: F = |x| x + k;
            price <- step ~ f;
            price_imm <- step ~ g;
            price_wrap <- step ~ (|x| g(x));
            null
        };
        install(1);
        let total = price(100);
        let total_imm = price_imm(200);
        let total_wrap = price_wrap(300);
        let go = select step { 6 | 9 | 12 => step, _ => never() };
        let res = seqq go { k <- k + 1; let t = (total, total_imm, total_wrap); t };
        array::group(res, |n, _| n == 3)
    }"#,
    prints("[[i64:101, i64:201, i64:301], [i64:102, i64:202, i64:302], [i64:103, i64:203, i64:303]]");
    FuseExpect::Jit
);

run!(
    rev1232_06_nested_panel_stored_through_local_closure_keeps_state,
    r#"{
        type F = fn(x: i64) -> i64;
        let mut step = 0;
        step <- select step { n if n < 12 => n + 1, _ => never() };
        let ev = select step { n if n > 0 && n <= 10 => n, _ => never() };
        let panel = |open: bool, page: fn(i: i64) -> F, x: i64| -> i64 {
            let mut content: [F, null] = null;
            on x { let get = || page(0); content <- get() };
            select open { true => content$(x), false => -1 }
        };
        let open = select ev { 5 | 6 => false, _ => true };
        let out = panel(open, |i| |x| panel(true, |i| |x| count(x), x), ev);
        let mut log = [];
        log <- out ~ array::push(log, out);
        select step { 12 => log, _ => never() }
    }"#,
    prints("[i64:1, i64:2, i64:-1, i64:-1, i64:3, i64:4, i64:5, i64:6]");
    FuseExpect::Jit
);

run!(
    recursive_functions_called_through_data_match_across_engines,
    r#"{
        #[tail_recursive]
        let rec sum = |n: i64, acc: i64| -> i64
            select n { 0 => acc, n => sum(n - 1, acc + n) };
        let rec fib = |n: i64| -> i64
            select n { 0 => 0, 1 => 1, n => fib(n - 1) + fib(n - 2) };
        let rec ticks = |n: i64| -> i64
            select n { 0 => count(n), n => ticks(n - 1) + count(n) };
        let fs = [sum, |n: i64, acc: i64| -> i64 acc - n];
        let gs = [fib, ticks];
        let step = array::iter([(0, 6), (0, 7), (1, 7), (1, 3), (0, 5)]);
        let (which, x) = step;
        let out = (fs[which]$(x, 0), gs[which]$(x), gs[1]$(x));
        array::group(out, |n, _| n == 5)
    }"#,
    prints("[[i64:21, i64:8, i64:7], [i64:28, i64:13, i64:14], [i64:-7, i64:8, i64:22], [i64:-3, i64:7, i64:13], [i64:15, i64:5, i64:21]]");
    FuseExpect::None
);
