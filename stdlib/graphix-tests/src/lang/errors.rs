// Tests for try/catch and error handling

use anyhow::Result;
use graphix_package_core::{
    run,
    testing::{FuseExpect, Mode, is, prints, refused, settles},
};
use netidx::publisher::Value;

const UNCHECKED0: &str = r#"
2 + 2
"#;

run!(unchecked0, UNCHECKED0, is(Value::I64(4)); FuseExpect::Jit);

const CHECKED0: &str = r#"
2 +? 2
"#;

run!(checked0, CHECKED0, is(Value::I64(4)); FuseExpect::Jit);

const CHECKED_DIV0: &str = r#"
{
    let mut res = never();
    catch(e) select (e.0).error {
        `ArithError(s) => res <- s
    };
    (0 /? 0)?;
    res
}
"#;

run!(checked_div0, CHECKED_DIV0, |v: Result<&Value>| match v {
    Ok(Value::String(s)) => s == "attempt to divide by zero",
    _ => false,
});

// Checked decimal arithmetic names each cause, as an integer's does.
run!(
    checked_decimal_names_its_cause,
    r#"{
    let f = |n: i64| {
        let d = cast<decimal>(n)$;
        let max = decimal:79228162514264337593543950335.0;
        (max +? d, d /? decimal:0.0, d %? decimal:0.0, max *? d)
    };
    f(3)
}"#,
    prints(
        r#"[error:["ArithError", "attempt to add with overflow"], error:["ArithError", "attempt to divide by zero"], error:["ArithError", "attempt to calculate the remainder with a divisor of zero"], error:["ArithError", "attempt to multiply with overflow"]]"#
    )
);

// `x % -1` is 0 for every x, MIN included, checked or not; `%` fails
// only on a zero divisor. The divisor is a parameter, so the kernel
// guards it at run time.
const REM_BY_NEG_ONE_IS_ZERO: &str = r#"
{
    let rem = |a: i64, b: i64| -> i64 a % b;
    let rem8 = |a: i8, b: i8| -> i8 a % b;
    let mn = -9223372036854775807 - 1;
    let n1 = -1;
    (#[native] rem(mn, n1), #[native] rem(7, n1), #[native] rem8(i8:-128, i8:-1), (mn %? n1)$)
}
"#;

run!(rem_by_neg_one_is_zero, REM_BY_NEG_ONE_IS_ZERO, |v: Result<&Value>| match v {
    Ok(Value::Array(a)) => {
        matches!(&a[..], [Value::I64(0), Value::I64(0), Value::I8(0), Value::I64(0)])
    }
    _ => false,
}; FuseExpect::Jit);

// Checked float arithmetic follows IEEE and never fails: an infinity,
// a NaN, never an error.
run!(
    checked_float_follows_ieee,
    r#"{
    let f = |x: f64, y: f64| (x +? y, x -? y, x *? y, x /? y, x %? y);
    let g = |x: f32, y: f32| (x +? y, x *? y, x /? y, x %? y);
    (#[native] f(1.0, 0.0), #[native] f(1e308, 1e308), #[native] f(7.5, -2.0), #[native] g(f32:1.0, f32:0.0))
}"#,
    prints(
        "[[f64:1., f64:1., f64:0., f64:inf, f64:NaN], [f64:inf, f64:0., f64:inf, f64:1., f64:0.], \
         [f64:5.5, f64:9.5, f64:-15., f64:-3.75, f64:1.5], [f32:1., f32:0., f32:inf, f32:NaN]]"
    );
    FuseExpect::Jit
);

// Each checked failure names its cause.
const CHECKED_FAILURES_NAME_THEIR_CAUSE: &str = r#"
{
    let mx = 9223372036854775807;
    let mn = -9223372036854775807 - 1;
    let z = 0;
    [mx +? 1, mn -? 1, mx *? 2, 1 /? z, mn /? -1, 1 %? z]
}
"#;

run!(
    checked_failures_name_their_cause,
    CHECKED_FAILURES_NAME_THEIR_CAUSE,
    |v: Result<&Value>| {
        let cause = |c: &str| format!(r#"error:["ArithError", "attempt to {c}"]"#);
        let want = [
            "add with overflow",
            "subtract with overflow",
            "multiply with overflow",
            "divide by zero",
            "divide with overflow",
            "calculate the remainder with a divisor of zero",
        ]
        .map(cause)
        .join(", ");
        format!("{}", v.unwrap()) == format!("[{want}]")
    }
);

// A handler-ful `?` in a fused region raises its error onto the
// invocation's queue and the handler counts it.
const CATCH_ARRAY_INDEX_FUSED: &str = r#"
{
    let mut caught = never();
    catch(e) caught <- e ~ 1;
    let a = [10, 20, 30];
    let v = #[native] (a[5]? * 2);
    caught
}
"#;

run!(catch_array_index_fused, CATCH_ARRAY_INDEX_FUSED, |v: Result<&Value>| {
    matches!(v, Ok(Value::I64(1)))
});

const CATCH1: &str = r#"
{
    catch(e) select (e.0).error {
        `ArrayIndexError(s) => { println("array index error [s]"); -1 }
    };
    let a = [1, 2, 3];
    a[0]? + a[1]?
}
"#;

run!(catch1, CATCH1, is(Value::I64(3)); FuseExpect::Jit);

// Nested catches in one block: the second covers the ?s below it; its
// handler's rethrow resolves to the first, seen the same cycle.
const CATCH4: &str = r#"
{
    let a = [0, 1, 2, 3, 4, 5];
    let mut err0: Error<ErrChain<[`ArithError(string), `ArrayIndexError(string)]>> = never();
    let mut err1: Error<ErrChain<[`ArithError(string), `ArrayIndexError(string)]>> = never();
    catch(e) err0 <- e;
    catch(e) select (e.0).error {
       `ArithError(_) => err1 <- e,
       _ => e?
    };
    (a[5]? /? a[0]?)?;
    a[6]?;
    ((err0.0).error, (err1.0).error, count(err0), count(err1))
}
"#;

run!(catch4, CATCH4, prints(r#"[["ArrayIndexError", "array index out of bounds"], ["ArithError", "attempt to divide by zero"], i64:1, i64:1]"#); FuseExpect::Jit);

const CHECKED_DOLLAR: &str = r#"
{
    let x = (0 /? 0)$;
    any(x, 2 + 2)
}
"#;

run!(checked_dollar, CHECKED_DOLLAR, is(Value::I64(4)); FuseExpect::Jit);

run!(
    strip_with_nothing_to_take_gives_the_union_its_type_is,
    r#"{
        let h = {g: |y: [i64, null, bool]| y$, r: |y: [string, f32, null, f64]| y$};
        (h.g(true), h.g(3), h.r(1.5), h.r(f32:2.5))
    }"#,
    prints("[true, i64:3, f64:1.5, f32:2.5]");
    FuseExpect::None
);

// Composite-success `$`.
const COMPOSITE_DOLLAR: &str = r#"
{
    let a = [1, 2, 3];
    a[1..]$
}
"#;

run!(composite_dollar, COMPOSITE_DOLLAR, |v: Result<&Value>| match v {
    Ok(Value::Array(a)) => &**a == &[Value::I64(2), Value::I64(3)],
    _ => false,
}; FuseExpect::Jit);

// The borrowed-inner variant: the qop inner is a read of a nullable
// local.
const COMPOSITE_DOLLAR_BORROWED: &str = r#"
{
    let a = [1, 2, 3];
    let x = a[1..];
    x$
}
"#;

run!(
    composite_dollar_borrowed,
    COMPOSITE_DOLLAR_BORROWED,
    |v: Result<&Value>| match v {
        Ok(Value::Array(a)) => &**a == &[Value::I64(2), Value::I64(3)],
        _ => false,
    };
    FuseExpect::Jit
);

// A `$` over a nested fallible union strips every error member; the
// timer delays the element so the init cycle sees no value.
const QOP_NESTED_UNION_STRING: &str = r#"
{
  let s: [string, Error<`E(string)>] = {
    let tm = sys::time::timer(duration:0.05s, false);
    tm ~ "hello"
  };
  let t = [s];
  t[i64:0]$
}
"#;

run!(qop_nested_union_string, QOP_NESTED_UNION_STRING, |v: Result<&Value>| {
    matches!(v, Ok(Value::String(s)) if &**s == "hello")
}; FuseExpect::Jit);

// A Sync builtin that produces no value bound to an unconsumed local:
// the block's unrelated result still emits. (The logged error each fire
// is expected.)
const DYNCALL_PENDING_UNCONSUMED: &str = r#"
{
  let b = buffer::encode([`Pad(u64:18446744073709551615)]);
  f64:0.
}
"#;

run!(dyncall_pending_unconsumed, DYNCALL_PENDING_UNCONSUMED, |v: Result<&Value>| {
    matches!(v, Ok(Value::F64(f)) if *f == 0.)
}; FuseExpect::Jit);

// The same in statement position: the statement's bottom is discarded.
const DYNCALL_PENDING_STATEMENT: &str = r#"
{
  buffer::encode([`Pad(u64:18446744073709551615)]);
  7
}
"#;

run!(dyncall_pending_statement, DYNCALL_PENDING_STATEMENT, |v: Result<&Value>| {
    matches!(v, Ok(Value::I64(7)))
}; FuseExpect::Jit);

// The bottom value consumed by `buffer::len`, whose result is itself
// unconsumed: the tuple still emits.
const DYNCALL_PENDING_CONSUMED_LOCAL: &str = r#"
{
  let b = buffer::encode([`Pad(u64:18446744073709551615)]);
  let n = buffer::len(b);
  (1, 2).0
}
"#;

run!(
    dyncall_pending_consumed_local,
    DYNCALL_PENDING_CONSUMED_LOCAL,
    is(Value::I64(1));
    FuseExpect::Jit
);

// The bottom inside a cross-kernel callee: the caller still emits 5.
const DYNCALL_PENDING_CALLEE: &str = r#"
{
  let f = |n: u64| buffer::len(buffer::encode([`Pad(n)]));
  let x = f(u64:18446744073709551615);
  5
}
"#;

run!(dyncall_pending_callee, DYNCALL_PENDING_CALLEE, |v: Result<&Value>| {
    matches!(v, Ok(Value::I64(5)))
}; FuseExpect::Jit);

// The bottom inside a HOF callback slot: the map local bottoms while the
// block's unrelated output still emits.
const DYNCALL_PENDING_HOF_SLOT: &str = r#"
{
  let m = array::map([u64:18446744073709551615], |n| buffer::encode([`Pad(n)]));
  9
}
"#;

run!(dyncall_pending_hof_slot, DYNCALL_PENDING_HOF_SLOT, |v: Result<&Value>| {
    matches!(v, Ok(Value::I64(9)))
}; FuseExpect::Jit);

// A handler-ful `?` that succeeds inside a fusable region fuses.
const QOP_HANDLER_DELIVER: &str = r#"
{
  let mut caught = i64:0;
  catch(e) caught <- e ~ i64:1;
  let a = [i64:10, i64:20];
  #[native] (a[i64:0]? + i64:100)
}
"#;

run!(qop_handler_deliver, QOP_HANDLER_DELIVER, |v: Result<&Value>| {
    matches!(v, Ok(Value::I64(110)))
}; FuseExpect::Jit);

// A lambda whose select merges a scalar arm with an error arm, called so
// the error arm is taken: the return is the union [i64, Error<f64>].
const ERROR_ARM_LAMBDA_RETURN: &str = r#"
{
  let f = |n: i64| select n {i64:0 => i64:0, _ => error(f64:0.)};
  f(i64:1)
}
"#;

run!(error_arm_lambda_return, ERROR_ARM_LAMBDA_RETURN, |v: Result<&Value>| {
    matches!(v, Ok(Value::Error(e)) if matches!(&**e, Value::F64(f) if *f == 0.0))
}; FuseExpect::Jit);

// A catch covers only the statements below it in its block. The
// handler's index-only select proves it by exhaustiveness.
const CATCH_POSITIONAL: &str = r#"
{
    let a = [1, 2, 3];
    let mut tag = "";
    let above = (i64:0 /? i64:0)?;
    catch(e) tag <- select (e.0).error { `ArrayIndexError(_) => "index" };
    let below = a[10]?;
    select tag { "" => never(""), t => t }
}
"#;

run!(catch_positional, CATCH_POSITIONAL, |v: Result<&Value>| matches!(
    v,
    Ok(Value::String(s)) if &**s == "index"
); FuseExpect::Jit);

// A catch inside a nested block covers only that block.
const CATCH_BLOCK_SCOPE: &str = r#"
{
    let a = [1];
    let mut tag = "";
    let inner = {
        catch(e) tag <- select (e.0).error { `ArrayIndexError(_) => "index" };
        any(a[5]?, 0)
    };
    let outer = (i64:0 /? i64:0)?;
    select tag { "" => never(""), t => t }
}
"#;

run!(catch_block_scope, CATCH_BLOCK_SCOPE, |v: Result<&Value>| matches!(
    v,
    Ok(Value::String(s)) if &**s == "index"
); FuseExpect::Jit);

// A catch covering a lambda body's `?` keeps those errors out of the
// lambda's inferred throws.
const CATCH_IN_LAMBDA_THROWS: &str = r#"
{
    let mut err0: Error<Any> = never();
    let f = |i: i64| {
        catch(e) err0 <- e;
        let a = [1, 2, 3];
        any(a[i]?, 0 - 1)
    };
    let g: fn(i: i64) -> i64 = f;
    (g(0), g(9)).0
}
"#;

run!(catch_in_lambda_throws, CATCH_IN_LAMBDA_THROWS, is(Value::I64(1)); FuseExpect::Jit);

// Without the catch the lambda throws, and the ascription refuses it.
const UNCAUGHT_IN_LAMBDA_THROWS: &str = r#"
{
    let f = |i: i64| {
        let a = [1, 2, 3];
        any(a[i]?, 0 - 1)
    };
    let g: fn(i: i64) -> i64 = f;
    (g(0), g(9)).0
}
"#;

run!(
    uncaught_in_lambda_throws,
    UNCAUGHT_IN_LAMBDA_THROWS,
    refused("type mismatch _ does not contain Error<ErrChain<`ArrayIndexError(string)>>");
    FuseExpect::None
);

/// A catch installed by one `GXHandle::compile` input covers later
/// inputs; the `?`'s delivery crosses tops via `set_var`.
async fn catch_repl_cross_input(mode: Mode) -> Result<()> {
    let got = super::delivery::input_updates(
        &[],
        &[
            "let mut tag = \"\"",
            "catch(e: Error<ErrChain<`ArrayIndexError(string)>>) tag <- e ~ \"caught\"",
            "let a = [1]",
            "a[9]?",
            "select tag { \"\" => never(\"\"), t => t }",
        ],
        4,
        mode,
    )
    .await?;
    assert_eq!(got, ["\"caught\""], "{mode:?}");
    Ok(())
}

modes!(catch_repl_cross_input);

/// A raise is stored, in its handler's root or another's: a reader
/// the handler enters after the raise reads it.
const CATCH_READER_ENTERED_AFTER_THE_RAISE: &str = r#"{
    let mut seen = false;
    let mut out = "";
    let r = {
        catch(e) {
            seen <- e ~ true;
            out <- select seen { true => seen ~ "[e.0.error]", false => never() }
        };
        error(`Boom)?
    };
    select out { "" => never(), s => s }
}"#;

run!(
    catch_reader_entered_after_the_raise,
    CATCH_READER_ENTERED_AFTER_THE_RAISE,
    is(Value::String("`Boom".into()));
    FuseExpect::Jit
);

async fn catch_repl_reader_entered_after_the_raise(mode: Mode) -> Result<()> {
    let got = super::delivery::input_updates(
        &[],
        &[
            "let mut seen = false",
            "let mut out = \"\"",
            "catch(e: Error<ErrChain<`Boom>>) { \
               seen <- e ~ true; \
               out <- select seen { true => seen ~ \"[e.0.error]\", false => never() } \
             }",
            "error(`Boom)?",
            "select out { \"\" => never(\"\"), s => s }",
        ],
        4,
        mode,
    )
    .await?;
    assert_eq!(got, ["\"`Boom\""], "{mode:?}");
    Ok(())
}

modes!(catch_repl_reader_entered_after_the_raise);

// A handler reads its annotated binder by the written type, a raise or
// none: nothing raised leaves the binder bottom, and its reads stand.
run!(
    catch_annotated_binder_read_with_nothing_raised,
    "{ let mut out = \"\"; catch(e: Error<ErrChain<`Boom>>) out <- \"[e.0.error]\"; 1 }",
    is(Value::I64(1));
    FuseExpect::None
);

/// The written type read through a typedef's name, by an input checked
/// before anything is raised.
async fn catch_repl_reader_through_a_typedef(mode: Mode) -> Result<()> {
    let got = super::delivery::input_updates(
        &[],
        &[
            "type E = Error<ErrChain<`Boom>>",
            "let mut out = \"\"",
            "catch(e: E) out <- e ~ \"[e.0.error]\"",
            "error(`Boom)?",
            "select out { \"\" => never(\"\"), s => s }",
        ],
        4,
        mode,
    )
    .await?;
    assert_eq!(got, ["\"`Boom\""], "{mode:?}");
    Ok(())
}

modes!(catch_repl_reader_through_a_typedef);

// A handler installed inside a recursive body belongs to its
// activation.
const CATCH_PER_ACTIVATION: &str = r#"
{
    let rec f = |n: i64| -> i64 select n {
        0 => 0,
        _ => {
            let mut hit = never();
            catch(e) hit <- e ~ n;
            error(`Boom)?;
            hit + f(n - 1)
        }
    };
    f(3)
}
"#;

run!(catch_per_activation, CATCH_PER_ACTIVATION, is(Value::I64(6)); FuseExpect::None);

// A callee's handler covers the callee's body only.
const CATCH_IN_CALLEE_STAYS_IN_CALLEE: &str = r#"
{
    let mut outer = never();
    catch(e) outer <- e ~ 1;
    let g = || {
        let mut inner = never();
        catch(e) inner <- e ~ 10;
        error(`A)?;
        inner
    };
    let v = g();
    error(`B)?;
    v + outer
}
"#;

run!(catch_in_callee_stays_in_callee, CATCH_IN_CALLEE_STAYS_IN_CALLEE, is(Value::I64(11)); FuseExpect::Jit);

// A `?` in a body that installs no handler reaches the caller's.
const CATCH_THROUGH_CALL: &str = r#"
{
    let mut caught = never();
    catch(e) caught <- e ~ 1;
    let f = |x: i64| -> i64 {
        error(`A)?;
        x
    };
    let v = f(5);
    v + caught
}
"#;

run!(catch_through_call, CATCH_THROUGH_CALL, is(Value::I64(6)); FuseExpect::Jit);

// A `?` in an inline collection callback is baked into the calling
// kernel, so two instances of `g` under different catches are two kernels.
const CATCH_IN_INLINE_CALLBACK_PER_INSTANCE: &str = r#"
{
    let h = |x: [i64, Error<`E(string)>]| -> i64 x?;
    let g = |a: Array<[i64, Error<`E(string)>]>| -> Array<i64> #[native] array::map(a, h);
    let a1: Array<[i64, Error<`E(string)>]> = [1, error(`E("one"))];
    let a2: Array<[i64, Error<`E(string)>]> = [2, error(`E("two"))];
    let mut got1 = never();
    let mut got2 = never();
    { catch(e) got1 <- e ~ "h1"; g(a1) };
    { catch(e) got2 <- e ~ "h2"; g(a2) };
    (got1, got2)
}
"#;

run!(
    catch_in_inline_callback_per_instance,
    CATCH_IN_INLINE_CALLBACK_PER_INSTANCE,
    prints(r#"["h1", "h2"]"#)
);

// A connect of the catch variable into a binding over a different
// error union is a type mismatch; the hang guard turns a hang into a
// failure.
#[tokio::test]
async fn catch_connect_union_mismatch_is_an_error() -> Result<()> {
    let src = "{let mut err1: Error<ErrChain<[`ArithError(string)]>> = never(); \
               catch(e) err1 <- e; error(`B)?; 1}";
    let r = tokio::time::timeout(
        graphix_package_core::testing::HANG_GUARD,
        graphix_package_core::testing::eval(src, crate::TEST_REGISTER),
    )
    .await
    .map_err(|_| anyhow::anyhow!("the mismatch check did not terminate"))?;
    let e = match r {
        Ok((v, _)) => anyhow::bail!("expected a type mismatch, got {v}"),
        Err(e) => format!("{e:#}"),
    };
    assert!(e.contains("type mismatch `ArithError(string) does not contain `B"), "{e}");
    Ok(())
}

// `catch(e: T)` ascribes `T` to `e`, whatever is raised under it: a handler
// selects over every member written.
run!(
    annotated_catch_binder_is_the_type_written,
    r#"{
  let a = [1, 2, 3];
  let mut out = "";
  catch(e: Error<ErrChain<[`ArrayIndexError(string), `Other]>>)
    out <- select e.0.error { `Other => "other", `ArrayIndexError(s) => s };
  a[15]?;
  out
}"#,
    |v: Result<&Value>| matches!(v, Ok(Value::String(s)) if s.is_empty())
);

// `catch(e: T)` ascribes `T` to `e`; a `?`-rethrowing handler typechecks
// even when the covered region throws nothing.
const CATCH_ASCRIPTION_RETHROW_NO_THROW: &str = r#"
{
  catch(e: Error<Any>) e?;
  7
}
"#;

run!(catch_ascription_rethrow_no_throw, CATCH_ASCRIPTION_RETHROW_NO_THROW, |v: Result<&Value>| {
    matches!(v, Ok(Value::I64(7)))
}; FuseExpect::None);

// An ascribed rethrow still delivers to the enclosing catch.
const CATCH_ASCRIPTION_RETHROW: &str = r#"
{
  let mut caught = never();
  catch(e) caught <- e ~ 1;
  {
    catch(e: Error<Any>) e?;
    [0][1]?;
    99
  };
  caught
}
"#;

run!(catch_ascription_rethrow, CATCH_ASCRIPTION_RETHROW, |v: Result<&Value>| {
    matches!(v, Ok(Value::I64(1)))
}; FuseExpect::Jit);

// T must still contain every thrown error.
#[tokio::test]
async fn catch_ascription_too_narrow_is_an_error() -> Result<()> {
    let src = r#"{
        let a = [1, 2, 3];
        catch(e: Error<ErrChain<`ArithError(string)>>) never(e);
        a[10]?
    }"#;
    let e = graphix_package_core::testing::refusal(src, crate::TEST_REGISTER).await?;
    assert!(
        e.contains("`ArithError(string) does not contain `ArrayIndexError(string)"),
        "{e}"
    );
    Ok(())
}

// A bottom-typed arm's handler-ful `?` over an input delivers each
// raise once, in the node-walk and fused: the #[native] twin's select is
// a kernel that raises on the fire of its operand.
const ARM_INPUT_RAISE_DELIVERS: &str = r#"
{
  let x = array::iter([1, 2, 3, 4]);
  let mut n = 0;
  let v = { catch(e) n <- e ~ n + 1; select x { 2 => error(`E(x))?, _ => x } };
  select count(x) { 4 => n, _ => never() }
}
"#;

run!(arm_input_raise_delivers, ARM_INPUT_RAISE_DELIVERS, is(Value::I64(1)); FuseExpect::Jit);

const ARM_INPUT_RAISE_NATIVE: &str = r#"
{
  let x = array::iter([1, 2, 3, 4]);
  let mut n = 0;
  let v: i64 = { catch(e) n <- e ~ n + 1; #[native] select x { 2 => error(`E(x))?, _ => x } };
  select count(x) { 4 => n, _ => never() }
}
"#;

run!(arm_input_raise_fuses, ARM_INPUT_RAISE_NATIVE, is(Value::I64(1)); FuseExpect::Jit);

// The same select in a function body fuses in the instance.
const ARM_INPUT_RAISE_IN_A_BODY: &str = r#"
{
  let mut n = 0;
  let f = |x: i64| { catch(e) n <- e ~ n + 1; #[native] select x { 2 => error(`E(x))?, _ => x } };
  let x = array::iter([1, 2, 3, 4]);
  let v = f(x);
  select count(x) { 4 => n, _ => never() }
}
"#;

run!(arm_input_raise_in_a_body_fuses, ARM_INPUT_RAISE_IN_A_BODY, is(Value::I64(1)); FuseExpect::Jit);

// `$` over a nullable waits out the null, and says nothing about it.
const OR_NEVER_NULL: &str = r#"
{
    let a: Array<[i64, null]> = [null, 42];
    array::iter(a)$
}
"#;

run!(or_never_null, OR_NEVER_NULL, |v: Result<&Value>| {
    matches!(v, Ok(Value::I64(42)))
}; FuseExpect::Jit);

// `?` over a nullable raises `NullError` naming its operand; the
// handler's one arm select proves that is the whole error type.
const QOP_NULL_RAISES: &str = r#"
{
    let mut res = never();
    catch(e) select (e.0).error {
        `NullError(s) => res <- s
    };
    let a: Array<[i64, null]> = [null];
    let x = array::iter(a);
    x?;
    res
}
"#;

run!(qop_null_raises, QOP_NULL_RAISES, |v: Result<&Value>| {
    matches!(v, Ok(Value::String(s)) if &**s == "x")
});

const QOP_NULL_PASSES: &str = r#"
{
    let mut caught = never();
    catch(e) caught <- e ~ 1;
    let x: [i64, null] = 41;
    x? + 1
}
"#;

run!(qop_null_passes, QOP_NULL_PASSES, |v: Result<&Value>| {
    matches!(v, Ok(Value::I64(42)))
}; FuseExpect::Jit);

// Errors come off first: one `$` leaves a Result's null success in
// place, a second takes it.
const QOP_ERROR_BEFORE_NULL: &str = r#"
{
    let a: Array<[i64, null, Error<`E>]> = [error(`E), null, 7];
    array::iter(a)$$
}
"#;

run!(qop_error_before_null, QOP_ERROR_BEFORE_NULL, |v: Result<&Value>| {
    matches!(v, Ok(Value::I64(7)))
});

const QOP_NULL_SUCCESS_SURVIVES: &str = r#"
{
    let r: [null, Error<`E>] = null;
    select r$ {
        null as _ => 1
    }
}
"#;

run!(qop_null_success_survives, QOP_NULL_SUCCESS_SURVIVES, |v: Result<&Value>| {
    matches!(v, Ok(Value::I64(1)))
}; FuseExpect::Jit);

// `?`/`$` sit inside a postfix chain, and chain with each other.
const QOP_IN_POSTFIX_CHAIN: &str = r#"
{
    let s: [{cfg: [i64, null]}, null] = {cfg: 42};
    let t = sys::time::timer(duration:0.05s, false);
    (t ~ s)$.cfg$
}
"#;

run!(qop_in_postfix_chain, QOP_IN_POSTFIX_CHAIN, |v: Result<&Value>| {
    matches!(v, Ok(Value::I64(42)))
});

// A builtin's callback raises to the caller's handler, as a Graphix
// HOF's does. The error samples the callback's argument, which fires in
// the arm that raises.
const BUILTIN_CALLBACK_RAISES_TO_CALLER: &str = r#"
{
  let c = array::iter([1, 2, 3]);
  let mut r: [`Caught, null] = null;
  { catch(e) r <- e ~ `Caught; filter(c, |v| select v { 2 => error(v ~ `Boom)?, _ => true }) };
  any(r$, sys::time::timer(duration:0.2s, false) ~ `Timeout)
}
"#;

run!(builtin_callback_raises_to_caller, BUILTIN_CALLBACK_RAISES_TO_CALLER, prints("\"Caught\""); FuseExpect::None);

// Two raises to one handler in one cycle: the first is delivered that
// cycle, the second the next, from forked siblings as from serial ones.
const TWO_RAISES_ONE_HANDLER: &str = r#"
{
  let mut n = 0;
  let r = { catch(e) n <- e ~ n + 1; (error(`A)?, error(`B)?) };
  select n { 2 => true, _ => never() }
}
"#;

run!(two_raises_one_handler, TWO_RAISES_ONE_HANDLER, |v: Result<&Value>| {
    matches!(v, Ok(Value::Bool(true)))
});

// A `?` extends a chain only where its type says it raises chains: a
// struct with a chain's field names and other types is wrapped, as is an
// array of a chain's runtime form, and a generic raise of either; a
// struct that fits `ErrChain`, and a union of chains, are extended.
run!(raise_wraps_a_chain_lookalike, r#"
{
    let f = |x: i64| x * 2 + 1;
    let mut r = never();
    {
        catch(e) r <- (f((e.0).error.cause) + f((e.0).error.pos), (e.0).cause);
        error({cause: 1, error: 20, ori: 3, pos: 4})?
    };
    r
}
"#, |v: Result<&Value>| {
    matches!(v, Ok(v) if v.to_string() == "[i64:12, null]")
}; FuseExpect::Jit);

run!(
    raise_wraps_a_struct_that_fits_a_chain,
    r#"
{
    let mut o = never();
    let ori = {parent: null, source: `Vfs("x"), text: "t"};
    let pos = {line: i32:7, column: i32:9};
    {
        catch(e) o <- (
            (e.0).error.error,
            (e.0).cause,
            (e.0).error.pos.line
        );
        error({cause: null, error: 20, ori, pos})?
    };
    o
}
"#,
    |v: Result<&Value>| {
        matches!(v, Ok(v) if v.to_string() == "[i64:20, null, i32:7]")
    }
);

run!(
    raise_extends_an_annotated_errchain,
    r#"
{
    let mut o = never();
    let ori = {parent: null, source: `Vfs("x"), text: "t"};
    let pos = {line: i32:7, column: i32:9};
    let c: ErrChain<i64> = {cause: null, error: 20, ori, pos};
    {
        catch(e) o <- (
            (e.0).error,
            select (e.0).cause { null => i32:0, c => c.pos.line },
            (e.0).pos.line != i32:7
        );
        error(c)?
    };
    o
}
"#,
    |v: Result<&Value>| {
        matches!(v, Ok(v) if v.to_string() == "[i64:20, i32:7, true]")
    }
);

run!(
    generic_raise_wraps_a_chain_lookalike,
    r#"
{
    let h = |r: Result<i64, 'e>| r?;
    let mut g = never();
    let x: Result<i64, {cause: i64, error: string, ori: bool, pos: null}> =
        error({cause: 5, error: "e", ori: true, pos: null});
    {
        catch(e) g <- (e.0).error.cause + 1;
        h(x)
    };
    g
}
"#,
    is(Value::I64(6))
);

run!(
    raise_extends_a_union_of_chains,
    r#"
{
    let mut m = never();
    let mut a: [ErrChain<`A>, null] = never();
    let mut b: [ErrChain<`B>, null] = never();
    { catch(e) a <- e.0; error(`A)? };
    { catch(e) b <- e.0; error(`B)? };
    let mut n = 0;
    n <- a ~ 1;
    {
        catch(e) m <- select (e.0).error { `A => "a", `B => "b" };
        error(select n { 1 => a$, 2 => b$, _ => never() })?
    };
    m
}
"#,
    |v: Result<&Value>| matches!(v, Ok(Value::String(s)) if &**s == "a")
);

run!(
    raise_wraps_an_array_of_a_chains_form,
    r#"
{
    let mut out = never();
    {
        catch(e) out <- select (e.0).error {
            [] => "empty",
            [a, ..] => "first [a]"
        };
        error([["cause", "w"], ["error", "x"], ["ori", "y"], ["pos", "z"]])?
    };
    out
}
"#,
    |v: Result<&Value>| {
        matches!(v, Ok(Value::String(s)) if &**s == r#"first ["cause", "w"]"#)
    }
);

// An `error:` literal is an error of its payload's type.
run!(error_literal_has_its_payload_type, r#"{
    let f = |e: Error<string>| e.0;
    f(error:"boom")
}"#, |v: Result<&Value>| matches!(v, Ok(Value::String(s)) if &**s == "boom"); FuseExpect::Jit);

// A call through a `throws 'e` parameter raises 'e: the definition
// infers `throws 'e`, so the caller's catch is checked against what the
// callback throws.
const CALLBACK_THROWS_REACH_THE_CALLERS_CATCH: &str = r#"
{
    let h = |f: fn(x: i64) -> i64 throws 'e, x: i64| f(x);
    let g = |x: i64| -> i64 select x { 0 => error(`Boom)?, x => x };
    let mut c: i64 = never();
    catch(e) c <- e;
    h(g, 0);
    c
}
"#;

run!(
    callback_throws_reach_the_callers_catch,
    CALLBACK_THROWS_REACH_THE_CALLERS_CATCH,
    refused("type mismatch i64 does not contain Error<ErrChain<`Boom>>");
    FuseExpect::None
);

// A catch inside the definition takes the callback's 'e.
const CALLBACK_THROWS_REACH_AN_INNER_CATCH: &str = r#"
{
    let h = |f: fn(x: i64) -> i64 throws 'e, x: i64| {
        let mut caught: bool = never();
        catch(e) caught <- e;
        f(x);
        caught
    };
    h(|x| x, 0)
}
"#;

run!(
    callback_throws_reach_an_inner_catch,
    CALLBACK_THROWS_REACH_AN_INNER_CATCH,
    refused("type mismatch bool does not contain 'e");
    FuseExpect::None
);

// A `?` over a generic error raises it wrapped in a chain.
const GENERIC_ERROR_RAISES: &str = r#"
{
    let must = |r: Result<i64, 'e>| -> i64 r?;
    let mut caught: Error<ErrChain<`Neg>> = never();
    catch(e) caught <- e;
    must(error(`Neg));
    caught
}
"#;

run!(generic_error_raises, GENERIC_ERROR_RAISES, |v: Result<&Value>| {
    format!("{}", v.unwrap()).contains(r#"["error", "Neg"]"#)
});

// A chain raised again through a visibly ErrChain-typed `?` extends the chain
// rather than nesting it: the first raise is the new link's cause.
const GENERIC_RERAISE_KEEPS_THE_CHAIN: &str = r#"
{
    let must = |r: Result<i64, ErrChain<'e>>| -> i64 r?;
    let inner = |x: i64| -> i64 select x { 0 => error(`Zero)?, x => x };
    let relay = |x: i64| -> [i64, Error<ErrChain<`Zero>>] {
        let mut r: [i64, Error<ErrChain<`Zero>>] = never();
        catch(e) r <- e;
        r <- inner(x);
        r
    };
    let mut caught: Error<ErrChain<`Zero>> = never();
    catch(e) caught <- e;
    must(relay(0));
    caught
}
"#;

run!(generic_reraise_keeps_the_chain, GENERIC_RERAISE_KEEPS_THE_CHAIN, |v: Result<
    &Value,
>| {
    let s = format!("{}", v.unwrap());
    s.starts_with(r#"error:[["cause", [["cause", null], ["error", "Zero"]"#)
});

// A re-raise visibly typed ErrChain<'e> extends the chain: its error is the
// first raise's.
run!(
    generic_reraise_reads_the_first_error,
    r#"{
    let must = |r: Result<i64, ErrChain<'e>>| -> i64 r?;
    let inner = |x: i64| -> i64 select x { 0 => error(`Zero)?, x => x };
    let relay = |x: i64| -> [i64, Error<ErrChain<`Zero>>] {
        let mut r: [i64, Error<ErrChain<`Zero>>] = never();
        catch(e) r <- e;
        r <- inner(x);
        r
    };
    let mut out = never();
    catch(e) out <- select e.0.error { `Zero => "zero" };
    must(relay(0));
    out
}"#,
    prints(r#""zero""#)
);

// Raising through an opaque error variable `'e` wraps `'e` into a new ErrChain
// layer without flattening, matching its static type `ErrChain<ErrChain<`Zero>>`.
run!(
    generic_reraise_over_opaque_var_wraps_chain,
    r#"{
    let must = |r: Result<i64, 'e>| -> i64 r?;
    let inner = |x: i64| -> i64 select x { 0 => error(`Zero)?, x => x };
    let relay = |x: i64| -> [i64, Error<ErrChain<`Zero>>] {
        let mut r: [i64, Error<ErrChain<`Zero>>] = never();
        catch(e) r <- e;
        r <- inner(x);
        r
    };
    let mut out: ErrChain<`Zero> = never();
    catch(e) out <- e.0.error;
    must(relay(0));
    select out.error { `Zero => "zero" }
}"#,
    prints(r#""zero""#);
    FuseExpect::Jit
);

// Raising an unconstrained declared variable is parametric: it always wraps.
run!(
    chain_error_over_a_declared_variable_is_parametric,
    r#"{
    let f = |x: 'a| -> 'a { let mut r: 'a = never(); catch(e) r <- e ~ e.0.error; error(x)?; r };
    f(1)
}"#,
    prints("i64:1");
    FuseExpect::None
);
run!(
    chain_error_over_a_variable_no_chain_meets,
    r#"{
    let f = 'a: Number |x: 'a| -> 'a { let mut r: 'a = never(); catch(e) r <- e ~ e.0.error; error(x)?; r };
    f(1)
}"#,
    prints("i64:1");
    FuseExpect::None
);

// A structural lookalike struct over variables wraps rather than extending.
run!(
    raise_of_a_chain_shaped_struct_over_variables_wraps,
    r#"{
    let relay = |x: {cause: 'c, error: 'a, ori: 'o, pos: 'p}| -> ['c, null] {
        let mut r: ['c, null] = never();
        catch(e) r <- e ~ e.0.error.cause;
        error(x)?;
        r
    };
    relay({cause: 5, error: {cause: 1, error: 2, ori: 3, pos: 4}, ori: true, pos: null})
}"#,
    is(Value::I64(5));
    FuseExpect::None
);

// A chain written in a block joins the chain a fresh `?` raises: two
// references to ErrChain are one definition whatever scope wrote them.
run!(
    block_local_chain_joins_a_fresh_raise,
    |v: Result<&Value>| matches!(v, Ok(Value::String(s)) if s == "B"),
    "/test.gx" => r#"
        let result = {
          let mut out = never();
          let saved: Error<ErrChain<`A>> = never();
          let r = { catch(e) out <- select (e.0).error { `A => "A", `B => "B" }; saved?; error(`B)? };
          out
        }
    "#
; FuseExpect::Jit);

run!(
    module_returned_chain_joins_a_fresh_raise,
    |v: Result<&Value>| matches!(v, Ok(Value::String(s)) if s == "B"),
    "/test.gx" => r#"
        mod m;
        let result = {
          let mut out = never();
          let saved = m::g(1);
          let r = { catch(e) out <- select (e.0).error { `A => "A", `B => "B" }; saved?; error(`B)? };
          out
        }
    "#,
    "/test/m.gx" => "let g = |x: i64| -> Error<ErrChain<`A>> { catch(e) e; error(`A)? }"
; FuseExpect::Jit);

// An open member beside a null cannot be split from the errors it may
// hold: `?` and `$` take the null, and every instance strips what its
// definition does, an error passing through.
run!(
    open_member_beside_null_strips_the_null,
    prints(r#"[[i64:3, error:"E", i64:4], ["NullError", "x"]]"#),
    "/test.gx" => r#"
        let f = |x: ['a, null]| x$;
        let g = |x: ['a, null]| x?;
        let mut out = never();
        let r = { catch(e) out <- e ~ ((f(3), f(error(`E)), g(4)), (e.0).error); g(null) };
        let result = out
    "#
; FuseExpect::Jit);

// A raise whose payload may be a chain or a value is not chains: it
// starts a new chain over both, and its handler reads the payload.
run!(
    mixed_chain_payload_is_one_error,
    |v: Result<&Value>| matches!(v, Ok(Value::String(s)) if s == "`A null"),
    "/test.gx" => r#"
        type MyChain = ErrChain<`A>;
        let mut saved: Error<MyChain> = never();
        let r = { catch(e) saved <- e; error(`A)? };
        let p: [`B, MyChain] = saved.0;
        let mut out = never();
        let u = { catch(e) out <- e.0; error(p)? };
        let result = select out.error {
            `B => "B",
            MyChain as c => "[c.error] [select out.cause { null => "null", _ => "chain" }]"
        }
    "#
; FuseExpect::Jit);

// A comment is not syntax: the text of a `?`'s NullError is the same with
// one above the operand.
run!(
    a_comment_does_not_reach_an_error_value,
    is(Value::Bool(true)),
    "/test.gx" => r#"
        let x: [i64, null] = null;
        let s = { a: 1, b: x };
        let mut out = never();
        let r = {
          catch(e) out <- (e.0).error == `NullError("(s.b)");
          let v = (
            // why
            s.b
          )?;
          v
        };
        let result = out
    "#
; FuseExpect::Jit);

// The name of core's error chain is core's alone.
run!(a_shadowing_type_named_errchain_is_refused, r#"{
  type ErrChain<'a> = {cause: i64, error: 'a, ori: i64, pos: string};
  let mut r = never();
  { catch(e) r <- e.0; error(`A(1))? };
  r.ori + 1
}"#, refused("ErrChain is the name of core's error chain: no other type may take it"); FuseExpect::None);

// `?` raises its operand's error part, which an Any operand does not say.
run!(
    qop_on_any_refused,
    refused("the operand of ? has type Any, so the error it raises is not known"),
    "/test.gx" => r#"
        let x: Any = 3;
        let result = { catch(e) println("[e]"); x? }
    "#
);

// A union member that names Any through a typedef is Any as written out.
run!(
    qop_on_a_typedef_of_any_refused,
    refused("so the error it raises is not known"),
    "/test.gx" => r#"
        type A = Any;
        let a: Any = error(`Other);
        let x: [A, Error<`E>] = a;
        let result = { catch(e) println("[e]"); x? }
    "#
);

async fn catch_without_binder_warns(mode: Mode) -> Result<()> {
    use arcstr::literal;
    use graphix_compiler::{CFlag, expr::Load};
    use graphix_package_core::testing::{TestCtx, config};
    use poolshark::local::LPooled;
    use std::fmt::Write;
    let (tx, _rx) = tokio::sync::mpsc::channel(100);
    let ctx = TestCtx::start(
        config(tx, &crate::TEST_REGISTER, vec![], |ctx| {
            ctx.control.set_par_mode(mode.par())
        })?
        .flags(mode.flags() | CFlag::WarningsAreErrors),
    )
    .await?;
    let mut message: LPooled<String> = LPooled::take();
    for source in [
        literal!("{ let mut failed = false; catch(e) failed <- true; 1 }"),
        literal!(
            "{ let mut failed = false; catch(e) { let f = |e| e; failed <- f(true) }; 1 }"
        ),
    ] {
        for result in [
            ctx.rt.check(Load::Text(source.clone()), None).await.map(|_| ()),
            ctx.rt.compile(source.clone()).await.map(|_| ()),
        ] {
            let error = match result {
                Ok(()) => anyhow::bail!("a handler ignoring its binder must warn"),
                Err(error) => error,
            };
            message.clear();
            write!(message, "{error:#}")?;
            assert!(message.contains("catch handler never reads its error"), "{message}");
        }
    }
    for source in [
        literal!("{ let mut failed = false; catch(e) failed <- e ~ true; 1 }"),
        literal!(
            "{ let mut failed = false; catch(e) { let f = |v| e ~ v; failed <- f(true) }; 1 }"
        ),
    ] {
        ctx.rt.check(Load::Text(source.clone()), None).await?;
        ctx.rt.compile(source).await?;
    }
    ctx.shutdown().await;
    Ok(())
}

modes!(catch_without_binder_warns);

run!(
    catch_ascription_refuses_open_raise,
    r#"{
        let run = |r: Result<i64, 'e>| {
            catch(e: Error<ErrChain<`A>>) never(e);
            r? + 1
        };
        run(error(`A))
    }"#,
    refused(
        "the body needs 'e within `A, which the signature does not declare: write 'e: `A"
    )
);

run!(
    catch_ascription_refuses_open_callback,
    r#"{
        let run = |g: fn() -> i64 throws 'e| {
            catch(e: Error<ErrChain<`A>>) never(e);
            g() + 1
        };
        run(|| 1)
    }"#,
    refused(
        "the body needs 'e within Error<ErrChain<`A>>, \
         which the signature does not declare: write 'e: Error<ErrChain<`A>>"
    )
);

run!(
    catch_ascription_refuses_rigid_union_raise,
    r#"{
        let run = 'e: [`A, `B] |r: Result<i64, 'e>| {
            catch(e: Error<ErrChain<`A>>) never(e);
            r? + 1
        };
        run(error(`A))
    }"#,
    refused("type mismatch `A does not contain 'e")
);

run!(
    catch_ascription_accepts_bounded_raise,
    r#"{
        let run = 'e: `A |r: Result<i64, 'e>| {
            catch(e: Error<ErrChain<`A>>) never(e);
            r? + 1
        };
        run(2)
    }"#,
    is(Value::I64(3))
);

// A function handed to a collection runs at the slot's element type, which
// holds no error: its `?` raises nothing there.
run!(
    callback_narrower_than_its_raise,
    r#"{
        let h = |x: [i64, Error<`E>]| -> i64 x?;
        catch(e) never(e);
        array::fold(array::map([1, 2], h), 0, |acc, v| acc + v)
    }"#,
    is(Value::I64(3))
);

// A catch that sleeps with raises in flight gives them up, and at its wake
// counts as arrived those whose deliveries landed while it slept: the seq
// step that called into it passes once its later raises are handled, and
// the handler hears no given-up error: six of the eight raises before the
// step passes, the two given up at the sleeps passed over.
run!(
    a_catch_asleep_with_raises_in_flight_lets_its_step_pass,
    r#"{
        let mut t = 0;
        let mut n = 0;
        t <- select t { t if t < 14 => t + 1, _ => never() };
        let g = |k: i64| -> i64 select t {
            t if (t % 3 == 1) || (t >= 7) => {
                catch(e) n <- e ~ n + 1;
                let a = select t % 3 { 1 => error(`A(t))?, _ => 0 };
                let b = select t % 3 { 1 => error(`B(t))?, _ => 0 };
                select t { 12 => t, _ => never() }
            },
            _ => never()
        };
        let mut done = 0;
        let s = seq { let v = g(0); done <- v };
        select done { 12 => n, _ => never() }
    }"#,
    is(Value::I64(6))
);

// The handler hears exactly the raises its catch takes: 1 to 5 are raised
// at t=1 and land one a cycle, 1 at once, and it is heard; 2 to 5 are given
// up when the arm sleeps at t=2, one lands while it sleeps and the rest
// after its wake, and none is heard; 6, raised at t=8, is. `heard` holds
// the payloads heard, a digit each.
run!(
    a_handler_never_hears_a_raise_given_up,
    r#"{
        let mut t = 0;
        let mut heard = 0;
        t <- select t { t if t < 14 => t + 1, _ => never() };
        let g = |k: i64| -> i64 select t {
            t if t != 2 => {
                catch(e) heard <- e ~ heard * 10 + select e.0.error { `R(k) => k };
                let a = select t { 1 => error(`R(t))?, 8 => error(`R(t - 2))?, _ => 0 };
                let b = select t { 1 => error(`R(2 * t))?, _ => 0 };
                let c = select t { 1 => error(`R(3 * t))?, _ => 0 };
                let d = select t { 1 => error(`R(4 * t))?, _ => 0 };
                let f = select t { 1 => error(`R(5 * t))?, _ => 0 };
                select t { 12 => t, _ => never() }
            },
            _ => never()
        };
        let mut done = 0;
        let s = seq { let v = g(0); done <- v };
        select done { 12 => heard, _ => never() }
    }"#,
    is(Value::I64(16))
);

// A raise given up is an event its handler missed, and its error stands in
// the binder as a value that changed while a body slept does: 1 to 4 are
// raised at t=1 and land one a cycle; 1 is heard; the arm sleeps at t=2,
// where 2 lands; 3 lands at the wake and 4 the cycle after, each passed
// over. `seen` holds what a select over the binder reads at each run of the
// arm, a digit each: every reader computes from the error that stands.
run!(
    a_raise_given_up_stands_in_the_binder,
    r#"{
        let mut t = 0;
        t <- select t { t if t < 8 => t + 1, _ => never() };
        let mut heard = 0;
        let mut seen = 0;
        select t {
            t if t != 2 => {
                catch(e) {
                    heard <- e ~ heard * 10 + select e.0.error { `R(k) => k };
                    seen <- t ~ seen * 10 + select e.0.error { `R(k) => k }
                };
                let a = select t { 1 => error(`R(t))?, _ => 0 };
                let b = select t { 1 => error(`R(2 * t))?, _ => 0 };
                let c = select t { 1 => error(`R(3 * t))?, _ => 0 };
                let d = select t { 1 => error(`R(4 * t))?, _ => 0 };
                a + b + c + d
            },
            _ => never()
        };
        select t { 8 => t ~ heard * 1000000 + seen, _ => never() }
    }"#,
    is(Value::I64(1134444))
);

// The error a given-up raise leaves standing is an event to no reader: a
// builtin that keeps its result while its arguments are stale computes from
// it (`seen`, the sort's second element at each run of the arm), and a
// count over it stays at the one raise heard (the last digit).
run!(
    a_raise_given_up_is_an_event_to_no_reader,
    r#"{
        let mut t = 0;
        t <- select t { t if t < 8 => t + 1, _ => never() };
        let mut seen = 0;
        let mut events = 0;
        select t {
            t if t != 2 => {
                catch(e) {
                    let n = select e.0.error { `R(k) => k };
                    let sorted = array::sort([n, 0]);
                    seen <- t ~ seen * 10 + sorted[1]$;
                    events <- count(n)
                };
                let a = select t { 1 => error(`R(t))?, _ => 0 };
                let b = select t { 1 => error(`R(2 * t))?, _ => 0 };
                let c = select t { 1 => error(`R(3 * t))?, _ => 0 };
                let d = select t { 1 => error(`R(4 * t))?, _ => 0 };
                a + b + c + d
            },
            _ => never()
        };
        select t { 8 => t ~ seen * 10 + events, _ => never() }
    }"#,
    is(Value::I64(1344441))
);

// A kernel computes a select over the binder at every run, and the
// node-walk when the binder fires or moves: both read the error a given-up
// raise leaves standing.
run!(
    a_raise_given_up_reads_alike_fused,
    r#"{
        let mut t = 0;
        t <- select t { t if t < 8 => t + 1, _ => never() };
        let mut seen = 0;
        select t {
            t if t != 2 => {
                catch(e) {
                    let cur = #[native] (t * 0 + select e.0.error { `R(k) => k });
                    seen <- t ~ seen * 10 + cur
                };
                let a = select t { 1 => error(`R(t))?, _ => 0 };
                let b = select t { 1 => error(`R(2 * t))?, _ => 0 };
                let c = select t { 1 => error(`R(3 * t))?, _ => 0 };
                let d = select t { 1 => error(`R(4 * t))?, _ => 0 };
                a + b + c + d
            },
            _ => never()
        };
        select t { 8 => t ~ seen, _ => never() }
    }"#,
    is(Value::I64(134444));
    FuseExpect::Jit
);

// The handler's own `?` and a `<-` from its binder act on the raises heard
// alone: `outer` hears the one rethrow, `w` keeps the one write made, and a
// plain read beside it shows the last error to land (`n`).
run!(
    a_raise_given_up_rethrows_and_writes_nothing,
    r#"{
        let mut t = 0;
        t <- select t { t if t < 8 => t + 1, _ => never() };
        let mut outer = 0;
        let mut last = 0;
        catch(o) outer <- o ~ outer * 10 + select o.0.error { `R(k) => k };
        select t {
            t if t != 2 => {
                catch(e) {
                    let n = select e.0.error { `R(k) => k };
                    let mut w = 0;
                    w <- n;
                    last <- t ~ w * 10 + n;
                    e?
                };
                let a = select t { 1 => error(`R(t))?, _ => 0 };
                let b = select t { 1 => error(`R(2 * t))?, _ => 0 };
                let c = select t { 1 => error(`R(3 * t))?, _ => 0 };
                let d = select t { 1 => error(`R(4 * t))?, _ => 0 };
                a + b + c + d
            },
            _ => never()
        };
        select t { 8 => t ~ outer * 100 + last, _ => never() }
    }"#,
    is(Value::I64(114))
);

// A write a declaration would admit names the type to declare as one the
// program can write: a constructed value's open parameter shows as what
// its payload put below it, and two payloads as the parameter's union.
run!(
    a_write_hint_names_a_writable_type,
    r#"{
    type Box<'a> = Abstract<'a>;
    let mut b: Box<i64> = Box(1);
    b <- Box("s");
    0
}"#,
    refused("type mismatch Box<i64> does not contain Box<string>")
);

run!(
    a_write_hint_names_a_writable_type_declared,
    r#"{
    type Box<'a> = Abstract<'a>;
    let t = sys::time::timer(duration:10.ms, false);
    let mut b: Box<[i64, string]> = Box(1);
    b <- t ~ Box("s");
    select b.0 { string as s => s, _ => never() }
}"#,
    prints(r#""s""#)
);

// A large named operand takes its error out exactly: `$` strips the
// error, so null passes, and a raise of the error joins the handler, which
// must cover it.
run!(
    a_large_named_operand_strips_its_error,
    r#"{
    type W<'a> = [Error<`E>, `V(('a, 'a, 'a, 'a, 'a, 'a, 'a, 'a, 'a, 'a, 'a, 'a, 'a, 'a, 'a, 'a, 'a, 'a, 'a, 'a, 'a, 'a, 'a, 'a, 'a, 'a))];
    let f = |x: [W<[`K0, `K1, `K2, `K3, `K4, `K5, `K6, `K7, `K8, `K9, `K10, `K11, `K12, `K13, `K14, `K15, `K16, `K17, `K18, `K19, `K20, `K21, `K22, `K23, `K24, `K25, `K26, `K27, `K28, `K29, `K30, `K31, `K32, `K33, `K34, `K35, `K36, `K37, `K38, `K39]>, null]| select x$ { null => 1, `V(_) => 2 };
    f(null)
}"#,
    is(Value::I64(1));
    FuseExpect::Jit
);

run!(
    a_large_named_operand_raises_its_error,
    r#"{
    type W<'a> = [Error<`E>, i64, ('a, 'a, 'a, 'a, 'a, 'a, 'a, 'a, 'a, 'a, 'a, 'a, 'a, 'a, 'a, 'a, 'a, 'a, 'a, 'a, 'a, 'a, 'a, 'a, 'a, 'a)];
    let go = |v: [W<[`K0, `K1, `K2, `K3, `K4, `K5, `K6, `K7, `K8, `K9, `K10, `K11, `K12, `K13, `K14, `K15, `K16, `K17, `K18, `K19, `K20, `K21, `K22, `K23, `K24, `K25, `K26, `K27, `K28, `K29, `K30, `K31, `K32, `K33, `K34, `K35, `K36, `K37, `K38, `K39]>, string], z: [i64, Error<`Other>]| -> i64 {
        catch(e) println(select e.0.error { `Other => "other" });
        let a = v?;
        let b = z?;
        0
    };
    go(1, 1)
}"#,
    refused("missing match cases: nothing matches `E");
    FuseExpect::None
);

run!(
    a_large_named_operand_raises_to_a_covering_handler,
    r#"{
    type W<'a> = [Error<`E>, i64, ('a, 'a, 'a, 'a, 'a, 'a, 'a, 'a, 'a, 'a, 'a, 'a, 'a, 'a, 'a, 'a, 'a, 'a, 'a, 'a, 'a, 'a, 'a, 'a, 'a, 'a)];
    let go = |v: [W<[`K0, `K1, `K2, `K3, `K4, `K5, `K6, `K7, `K8, `K9, `K10, `K11, `K12, `K13, `K14, `K15, `K16, `K17, `K18, `K19, `K20, `K21, `K22, `K23, `K24, `K25, `K26, `K27, `K28, `K29, `K30, `K31, `K32, `K33, `K34, `K35, `K36, `K37, `K38, `K39]>, string], z: [i64, Error<`Other>]| -> i64 {
        catch(e) println(select e.0.error { `Other => "other", `E => "e" });
        let a = v?;
        let b = z?;
        0
    };
    go(1, 1)
}"#,
    is(Value::I64(0));
    FuseExpect::Jit
);

/// A block declaring `n` named tags `N0`, .., then `decls` with `{names}`
/// listing them, then `body`.
fn with_named_tags(n: usize, decls: &str, body: &str) -> String {
    let names: Vec<String> = (0..n).map(|i| format!("N{i}")).collect();
    let mut code = String::from("{\n");
    for n in &names {
        code.push_str(&format!("type {n} = `{n};\n"))
    }
    code.push_str(&decls.replace("{names}", &names.join(", ")));
    code.push_str(&format!("\n{body}\n}}"));
    code
}

/// A block over an operand of more named members than diff's pair budget,
/// beside an error and null: `x` is that operand, `kept` the type holding
/// its members but the error, and `body` reads both.
fn past_the_pair_budget(body: &str) -> String {
    with_named_tags(
        1100,
        "type Zerr = Error<`E>;\ntype Kept = [{names}, null];\ntype X = [{names}, Zerr, null];",
        body,
    )
}

// Past the pair budget a `?` or `$` result type is still the operand less
// its error.
run!(
    an_operand_past_the_pair_budget_strips_its_error_with_q,
    past_the_pair_budget(
        "let f = |x: X| -> i64 { catch(e) println(\"[e]\"); let v = x?; let w: Kept = v; select v { null as _ => 1, _ => 2 } }; f(null)"
    ),
    is(Value::I64(1));
    FuseExpect::Jit
);

run!(
    an_operand_past_the_pair_budget_strips_its_error_with_dollar,
    past_the_pair_budget(
        "let f = |x: X| { let v = x$; let w: Kept = v; select v { null as _ => 1, _ => 2 } }; f(null)"
    ),
    is(Value::I64(1));
    FuseExpect::Jit
);

/// `n` named tags beside null (`X`) and alone (`Tags`), and a function over
/// an open member beside `X` whose body is `strip`, which takes the null.
fn open_beside_named_tags(n: usize, strip: &str) -> String {
    with_named_tags(
        n,
        "type Tags = [{names}];\ntype X = [{names}, null];",
        &format!(
            "let f = 'a: Any |x: ['a, X]| -> ['a, Tags] {strip};\n\
             let s: [X, i64] = `N1;\n\
             select f(s) {{ `N1 => 1, _ => 2 }}"
        ),
    )
}

// Past the pair budget an operand with no error member still takes the
// null strip: the strip is chosen by the operand's members.
run!(
    an_open_operand_past_the_pair_budget_takes_its_null_with_dollar,
    open_beside_named_tags(1100, "x$"),
    is(Value::I64(1));
    FuseExpect::Jit
);

run!(
    an_open_operand_past_the_pair_budget_takes_its_null_with_q,
    open_beside_named_tags(
        1100,
        "{ catch(e) println(select e.0.error { `NullError(s) => s }); x? }"
    ),
    is(Value::I64(1));
    FuseExpect::Jit
);

run!(
    an_open_operand_inside_the_pair_budget_takes_its_null_with_dollar,
    open_beside_named_tags(900, "x$"),
    is(Value::I64(1));
    FuseExpect::Jit
);

run!(
    an_open_operand_inside_the_pair_budget_takes_its_null_with_q,
    open_beside_named_tags(
        900,
        "{ catch(e) println(select e.0.error { `NullError(s) => s }); x? }"
    ),
    is(Value::I64(1));
    FuseExpect::Jit
);

/// `n` named tags (`Tags`) beside one name applied to two types holding an
/// open cell each, `F<Array<'a>>` and `F<List<'b>>` with `F<'t> = ['t,
/// null]`, reached through the wrapper `P<'x, 'y> = [Tags, F<Array<'x>>,
/// F<List<'y>>]`; `strip` takes the null from the parameter, and the call
/// decides `'b` as string, which `ann` must hold.
fn two_cells_beside_named_tags(n: usize, strip: &str, ann: &str) -> String {
    with_named_tags(
        n,
        "type Tags = [{names}];\ntype F<'t> = ['t, null];\n\
         type P<'x, 'y> = [Tags, F<Array<'x>>, F<List<'y>>];",
        &format!(
            "let f = 'a: Any, 'b: Any |p: P<'a, 'b>| {strip};\n\
             let s: P<i64, string> = [<\"hello\">];\n\
             let r: {ann} = f(s);\n\
             select r {{\n\
               List<string> as v => select v {{ [<h, ..>] => h, _ => \"none\" }},\n\
               _ => \"other\"\n\
             }}"
        ),
    )
}

// Past the pair budget a `?` or `$` result keeps every cell its operand's
// names are applied to.
run!(
    one_name_behind_a_wrapper_past_the_pair_budget_keeps_both_cells_with_dollar_refused,
    two_cells_beside_named_tags(1100, "p$", "[Tags, Array<i64>]"),
    refused("type mismatch [N0, N1, N10, N100, N1000, N1001, N1002, N1003, N1004, N1005, N1006, N1007, N1008, N1009, N101, N1010, N1011, N1012, N1013, N1014, N1015, N1016, N1017, N1018, N1019, N102, N1020, N1021, N1022, N1023, N1024, N1025, N1026, N1027, N1028, N1029, N103, N1030, N1031, N1032, N1033, N1034, N1035, N1036, N1037, N1038, N1039, N104, N1040, N1041, N1042, N1043, N1044, N1045, N1046, N1047, N1048, N1049, N105, N1050, N1051, N1052, N1053, N1054, N1055, N1056, N1057, N1058, N1059, N106, N1060, N1061, N1062, N1063, N1064, N… does not contain List<'b: unbound within Any above string>");
    FuseExpect::None
);

run!(
    one_name_behind_a_wrapper_past_the_pair_budget_keeps_both_cells_with_q_refused,
    two_cells_beside_named_tags(1100, "p?", "[Tags, Array<i64>]"),
    refused("type mismatch [N0, N1, N10, N100, N1000, N1001, N1002, N1003, N1004, N1005, N1006, N1007, N1008, N1009, N101, N1010, N1011, N1012, N1013, N1014, N1015, N1016, N1017, N1018, N1019, N102, N1020, N1021, N1022, N1023, N1024, N1025, N1026, N1027, N1028, N1029, N103, N1030, N1031, N1032, N1033, N1034, N1035, N1036, N1037, N1038, N1039, N104, N1040, N1041, N1042, N1043, N1044, N1045, N1046, N1047, N1048, N1049, N105, N1050, N1051, N1052, N1053, N1054, N1055, N1056, N1057, N1058, N1059, N106, N1060, N1061, N1062, N1063, N1064, N… does not contain List<'b: unbound within Any above string>");
    FuseExpect::None
);

run!(
    one_name_behind_a_wrapper_past_the_pair_budget_holds_both_cells_with_dollar,
    two_cells_beside_named_tags(1100, "p$", "[Tags, Array<i64>, List<string>]"),
    is(Value::String("hello".into()));
    FuseExpect::Jit
);

run!(
    one_name_behind_a_wrapper_past_the_pair_budget_holds_both_cells_with_q,
    two_cells_beside_named_tags(
        1100,
        "{ catch(e) println(\"[e]\"); p? }",
        "[Tags, Array<i64>, List<string>]"
    ),
    is(Value::String("hello".into()));
    FuseExpect::Jit
);

/// `n` named tags (`Tags`) beside one name applied to two types holding an
/// open cell each, `G<`L('a)>` and `G<`R('b)>` with `G<'t> = Error<'t>`,
/// reached through the wrapper `Q<'x, 'y> = [Tags, G<`L('x)>, G<`R('y)>]`;
/// `?` raises the parameter to a handler with `arms`, and the call decides
/// the cells as `A and `B.
fn two_raised_cells_beside_named_tags(n: usize, arms: &str) -> String {
    with_named_tags(
        n,
        "type Tags = [{names}];\ntype G<'t> = Error<'t>;\n\
         type Q<'x, 'y> = [Tags, G<`L('x)>, G<`R('y)>];",
        &format!(
            "let f = 'a: Any, 'b: Any |p: Q<'a, 'b>| p?;\n\
             let s: Q<`A, `B> = error(`R(`B));\n\
             let mut caught = never();\n\
             let r = {{ catch(e) caught <- select e.0.error {{ {arms} }}; f(s) }};\n\
             caught"
        ),
    )
}

// Past the pair budget `?` raises every cell its operand's names are
// applied to.
run!(
    one_name_behind_a_wrapper_past_the_pair_budget_raises_both_cells_missing_arm_refused,
    two_raised_cells_beside_named_tags(1100, "`L(`A) => 1"),
    refused("missing match cases: nothing matches `R('b)");
    FuseExpect::None
);

run!(
    one_name_behind_a_wrapper_past_the_pair_budget_raises_both_cells_caught_by_both_arms,
    two_raised_cells_beside_named_tags(1100, "`L(`A) => 1, `R(`B) => 2"),
    is(Value::I64(2));
    FuseExpect::Jit
);

/// Past the pair budget, `$` over names that each name the two before
/// them: the paths to the first double at every level.
fn named_dag_past_the_pair_budget(depth: usize) -> String {
    let mut decls =
        String::from("type L0 = [`A, null, Error<`E>];\ntype M0 = [`B, null];\n");
    for i in 1..=depth {
        decls.push_str(&format!(
            "type L{i} = [L{p}, M{p}];\ntype M{i} = [M{p}, L{p}];\n",
            p = i - 1
        ));
    }
    decls.push_str(&format!("type W = [{{names}}, L{depth}];"));
    with_named_tags(1100, &decls, "let x: W = `A;\nlet y = x$;\ny ~ 1")
}

run!(
    a_dag_of_names_past_the_pair_budget_strips_once_per_name,
    named_dag_past_the_pair_budget(24),
    is(Value::I64(1));
    FuseExpect::Jit
);

// A `$` whose operand has had only `null` flow in so far, the field read
// that brings the struct still waiting, strips nothing before it arrives.
run!(
    a_strip_waits_for_what_its_operand_has_yet_to_take,
    r#"{
  let selected = |xs, i| select xs[i] { error as _ => null, x => x };
  type Row = { install: { local_ca: [{ cfg: [i64, null] }, null] } };
  let f = |rows: Array<Row>, sel: i64, run: [`A, `B]| {
    let current = opt::map(selected(rows, sel), |r| r.install);
    let lca = select current { null as _ => null, d => d.local_ca };
    let mut req = never();
    req <- select run { x@ `A => { cfg: (x ~ lca)$.cfg$, k: 1 }, _ => never() };
    req
  };
  f([{ install: { local_ca: { cfg: 3 } } }], 0, `A)
}"#,
    prints(r#"[["cfg", i64:3], ["k", i64:1]]"#)
);

// `$` takes the error off a name that stands for another name of a union
// holding one: what it lets through is the value alone.
run!(
    strip_through_a_typedef_naming_a_typedef_types_the_value,
    r#"{ type R = Result<string, `E>; let o: R = "ok"; let s = o$; str::len(s) }"#,
    prints("i64:2")
);

run!(
    strip_through_a_typedef_naming_a_typedef_passes_no_error,
    r#"{ type R = Result<string, `E>; let r: R = error(`E); r$ }"#,
    settles();
    FuseExpect::Jit
);

// `?` over a declared variable beside an error raises whatever error the
// variable holds, past the handler it was checked against: the variable
// must hold none.
run!(
    question_over_a_declared_variable_beside_an_error_needs_no_error,
    r#"{ let f = |x: ['a, Error<`A>]| x?; let r = { catch(e) e ~ 0; f(error(`B)) }; r }"#,
    refused("declare 'a: NoError");
    FuseExpect::None
);

run!(
    question_over_a_no_error_variable_beside_an_error_takes_the_value,
    r#"{ let f = 'a: NoError |x: ['a, Error<`A>]| x?; f(1) }"#,
    prints("i64:1")
);

// `?` and `$` take an error or a null off their operand: one that holds
// neither is refused, where its type is known at the operator and where
// it is decided after.
macro_rules! nothing_to_strip {
    ($($name:ident => $test:expr, $says:expr,)*) => {$(
        run!($name, $test, refused($says); FuseExpect::None);
    )*};
}

nothing_to_strip! {
    or_never_over_a_value_with_nothing_to_take =>
        "{ let x = 1; x$ }",
        "cannot use the $ operator on i64, it has no error and no null",
    question_over_a_value_decided_after_it =>
        "{ let x = [1, 2, 3]; let d = x?; 1 }",
        "cannot use the ? operator on Array<i64>, it has no error and no null",
    or_never_over_what_an_or_never_left =>
        "{ let a = [1, 2]; a[0]$$ }",
        "cannot use the $ operator on i64, it has no error and no null",
    or_never_over_a_declared_variable_beside_a_value =>
        "{ let f = |x: ['a, i64]| x$; f(1) }",
        "it has no error and no null",
}

// `Any` holds errors, which are what `$` takes off it: a null stays.
run!(
    or_never_over_any_keeps_a_null,
    r#"{ let y: Any = null; y$ }"#,
    is(Value::Null);
    FuseExpect::None
);

// A select over a value a `$` still owes its type waits for the `$`.
run!(
    select_over_what_a_held_or_never_gives,
    r#"{ let v = [{"a" => { let t = cast<i64>(u32:7); t }$}]; select v { [m] => m{"a"}$, _ => 0 } }"#,
    is(Value::I64(7))
);

// A call with a labeled argument of a function read out of data raises
// what that function raises.
// A `?` over an operand no value reaches takes nothing off and raises
// nothing: a handler nothing raises to rethrows no `NullError`, whatever
// stands between its binder and the `?`.
run!(
    a_rethrow_in_a_handler_nothing_raises_to_raises_nothing,
    "{ let mut err0: Error<ErrChain<`A(string)>> = never(); \
       catch(e) err0 <- e; catch(e) e?; 10 }",
    is(Value::I64(10));
    FuseExpect::None
);

run!(
    a_rethrow_in_a_handler_nothing_raises_to_read_through_a_block_raises_nothing,
    "{ let mut err0: Error<ErrChain<[`ArithError(string), `ArrayIndexError(string)]>> = never(); \
       let mut err1: Error<ErrChain<[`ArithError(string), `ArrayIndexError(string)]>> = never(); \
       catch(e) err0 <- e; \
       catch(e) select ({ let t = e; t }).0.error { `ArithError(_) => err1 <- e, _ => e? }; \
       10 }",
    is(Value::I64(10));
    FuseExpect::None
);

run!(
    labeled_call_through_a_field_raises_to_its_catch,
    r#"{
    let s = {f: |#a = 1, x: Result<i64, `E>| x? + a};
    let mut seen = never();
    catch(e) seen <- e.0.error;
    s.f(#a: 2, error(`E));
    seen
}"#,
    prints(r#""E""#);
    FuseExpect::None
);

// A handler nothing raises to takes its type from what it is used as, which
// need hold no error. A seq's own handler in a function called under one
// rethrows nothing then, and the function builds.
run!(
    a_seq_in_a_function_called_under_a_handler_nothing_raises_to_builds,
    "{ let inner = |x: i64| -> i64 seq let a = x { a + 1 }; \
       let relay = |x: i64| { let mut r = 0; catch(e) r <- e; inner(x) }; relay(1) }",
    is(Value::I64(2))
);

// A second `?` or `$` over an operand that is always an error has nothing
// to take, and gives a bottom of its own type's shape, which its consumer
// reads.
run!(
    a_second_strip_over_an_operand_that_is_always_an_error_is_a_bottom_of_its_type,
    "{ let g = |c: bool| error(`Boom)$$ == 0.0; let n = g(true); \
       let h = |c: bool| str::len(error(`Boom)$$); let m = h(true); 7 }",
    is(Value::I64(7));
    FuseExpect::None
);

// What a generic function raises of its own parameter is part of its
// scheme when it closes, though a select over that parameter is each
// instance's to decide: a use made before the input's end, here through a
// function parameter that throws `'e`, takes the payload with the rest.
run!(
    a_raise_of_a_generic_parameter_is_in_the_scheme_a_use_copies,
    "{ let h = |f: fn(x: i64) -> i64 throws 'e, x: i64| f(x); \
       let g = |x| -> i64 select x { 0 => error(x)?, x => x }; \
       let mut n = 0; catch(e) n <- e ~ n + 1; \
       let a = h(g, 5); h(g, 0); select n { 1 => (a, n), _ => never() } }",
    prints("[i64:5, i64:1]")
);

run!(
    errchain_rethrow_inside_catch_is_order_independent,
    r#"{
    let a = [0, 1, 2, 3, 4, 5];
    let r1 = {
        let mut err0: Error<ErrChain<[`ArithError(string), `ArrayIndexError(string)]>> = never();
        catch(e) err0 <- e;
        catch(e) select (|p: i64| (|q: i64| e.0.error)(0))(0) {
            `ArithError(_) => 1,
            _ => e?
        };
        a[6]?;
        ((|p: i64| (|q: i64| (|z: i64| a)(0)[5]?)(0))(0) /? a[0]?)?;
        count(err0)
    };
    let r2 = {
        let mut err0: Error<ErrChain<[`ArithError(string), `ArrayIndexError(string)]>> = never();
        catch(e) err0 <- e;
        catch(e) select (|p: i64| (|q: i64| e.0.error)(0))(0) {
            `ArithError(_) => 1,
            _ => e?
        };
        ((|p: i64| (|q: i64| (|z: i64| a)(0)[5]?)(0))(0) /? a[0]?)?;
        a[6]?;
        count(err0)
    };
    (r1, r2)
}"#,
    prints("[i64:1, i64:1]");
    FuseExpect::Jit
);

run!(
    qop_open_tvar_callback_in_error_union_joins_later_error_payload,
    r#"{
        let mk = |y: 'a, f: fn(v: ['a, Error<`A>]) -> i64 throws 'e| f(y);
        let mut x = never();
        let r = {
            catch(e) select e.0.error { `A => 0 };
            mk(x, |v| { v?; 1 })
        };
        x <- error(`B);
        r
    }"#,
    refused("missing match cases");
    FuseExpect::None
);

run!(
    qop_open_tvar_in_error_union_joins_later_error_payload,
    r#"{
        let mk = |y: 'a| -> ['a, Error<`A>] y;
        let mut x = never();
        let v = mk(x);
        let r = {
            catch(e) select e.0.error { `A => 0 };
            v?
        };
        x <- error(`B);
        r
    }"#,
    refused("missing match cases");
    FuseExpect::None
);

run!(
    qop_deferred_strip_on_rigid_tvar_in_error_union_needs_no_error,
    r#"{
        let f = |x: 'a| {
            let mut v = never();
            v <- error(`A);
            v <- x;
            v?
        };
        let r = {
            catch(e) select e.0.error { `A => 0 };
            f(error(`B))
        };
        r
    }"#,
    refused("declare 'a: NoError");
    FuseExpect::None
);

run!(
    qop_deferred_alias_to_rigid_tvar_in_error_union_needs_no_error,
    r#"{
        type Id<'a> = 'a;
        let f = |x: Id<'a>| {
            let mut v = never();
            v <- error(`A);
            v <- x;
            v?
        };
        let r = {
            catch(e) select e.0.error { `A => 0 };
            f(error(`B))
        };
        r
    }"#,
    refused("declare 'a: NoError");
    FuseExpect::None
);

run!(
    qop_open_tvar_in_error_union_catches_later_error_when_handled,
    r#"{
        let mk = |y: 'a| -> ['a, Error<`A>] y;
        let mut x = never();
        let v = mk(x);
        let mut out = never();
        let r = {
            catch(e) out <- select e.0.error { `A => 1, `B => 2 };
            v?
        };
        x <- error(`B);
        out
    }"#,
    is(Value::I64(2))
);

run!(
    qop_deferred_strip_on_no_error_rigid_tvar_passes,
    r#"{
        let f = 'a: NoError |x: 'a| {
            let mut v = never();
            v <- error(`A);
            v <- x;
            v?
        };
        let mut seen = 0;
        catch(e) seen <- select e.0.error { `A => 1 };
        let r = f(42);
        select seen { 1 => r, _ => never() }
    }"#,
    is(Value::I64(42))
);

// An uncalled inline lambda with a destructuring parameter whose scrutinee
// fixes to bottom leaves no open scrutinee for its select, so a pending `?`
// strip over it finishes before its enclosing definition generalizes.
run!(
    dead_select_in_raised_lambda_finishes_strip_before_generalize,
    r#"{
        let f_body = |x| {
            ({ let g = |_: i64| error; g(0) })(|(k, v)| select true { true => `Keep(v), false => null })?;
            x + 1
        };
        let f_def = |#d = ({ let g = |_: i64| error; g(0) })(|(k, v)| select true { true => `Keep(v), false => null })?, x| d + x;
        let app = |g: fn(x: i64) -> i64 throws 'e, y: i64| g(y);
        let mut hits = 0;
        {
            catch(e) hits <- e ~ (hits + 1);
            let a = app(f_body, 3);
            let b = f_def(3);
            a + b
        };
        select hits { 2 => hits, _ => never() }
    }"#,
    is(Value::I64(2))
);
