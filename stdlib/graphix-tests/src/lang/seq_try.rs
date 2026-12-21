//! `try … with`: an error-triggered branch inside a seq. The outer
//! `catch` around each program is what an aborted run's rethrow reaches.

use super::{dense_deltas::run_delta, refused_everywhere};
use anyhow::Result;
use graphix_package_core::{
    run,
    testing::{FuseExpect, Mode, as_i64s, eval, is, refused},
};
use netidx_value::Value;

const CLOCK: &str = r#"
    let mut step = 0;
    step <- select step { n if n < 60 => n + 1, _ => never() };
"#;

/// Requests 1, 2 and 3, spaced so a `seq` run completes between them.
const SPACED: &str =
    "let request = select step { 1 => 1, 20 => 2, 40 => 3, _ => never() };";
/// Requests 1, 2 and 3 on consecutive cycles: `seqq` queues them.
const BURST: &str = "let request = select step { 1 | 2 | 3 => step, _ => never() };";
/// Returns an error VALUE for 1; the caller's `?` raises it.
const BAD_RESULT: &str =
    "let bad = |v| -> [i64, Error<`Oops>] select v { 1 => error(`Oops), _ => v };";
/// THROWS for 1 through its own `?`: the caller has no `?` to match.
const BAD_THROWS: &str =
    "let bad = |v| { select v { 1 => error(`Oops)?, _ => null }; v };";

fn requests(form: &str) -> &'static str {
    if form == "seq" { SPACED } else { BURST }
}

async fn recovers_value(mode: Mode) -> Result<()> {
    for form in ["seq", "seqq"] {
        let code = format!(
            r#"{{
                {CLOCK}
                {requests}
                {BAD_RESULT}
                catch(e) println(e ~ "outer");
                {form} request {{
                    let x = try {{ bad(request)? }} with(e) {{ println("toast [request]"); 0 }};
                    x * 10
                }}
            }}"#,
            requests = requests(form)
        );
        let (values, out) = run_delta(&code, mode).await?;
        assert_eq!(as_i64s(&values), [0, 20, 30], "{form}\n{out}");
        assert_eq!(out.trim(), "toast 1", "{form}");
    }
    Ok(())
}

// The try body has no `?`: the error arrives through the callee's
// dynamic scope, which is why the lowering installs a handler.
async fn callee_throw(mode: Mode) -> Result<()> {
    for form in ["seq", "seqq"] {
        let code = format!(
            r#"{{
                {CLOCK}
                {requests}
                {BAD_THROWS}
                catch(e) println(e ~ "outer");
                {form} request {{
                    let x = try {{ bad(request) }} with(e) {{ println("toast"); -1 }};
                    x
                }}
            }}"#,
            requests = requests(form)
        );
        let (values, out) = run_delta(&code, mode).await?;
        assert_eq!(as_i64s(&values), [-1, 2, 3], "{form}\n{out}");
        assert_eq!(out.trim(), "toast", "{form}");
    }
    Ok(())
}

// Cleanup then abort: the with body rethrows once, the machine resets,
// the next request runs.
async fn cleanup_rethrow(mode: Mode) -> Result<()> {
    for form in ["seq", "seqq"] {
        for cleanup in [
            "println(\"cleanup [request]\")",
            "println(\"cleanup [request] [(e.0).error]\")",
        ] {
            let code = format!(
                r#"{{
                    {CLOCK}
                    {requests}
                    {BAD_RESULT}
                    catch(e) println("caught [(e.0).error]");
                    {form} request {{ try {{ bad(request)? }} with(e) {{ {cleanup}; e? }} }}
                }}"#,
                requests = requests(form)
            );
            let (values, out) = run_delta(&code, mode).await?;
            assert_eq!(as_i64s(&values), [2, 3], "{form}: {cleanup}\n{out}");
            let expected = if cleanup.contains("error") {
                "cleanup 1 `Oops\ncaught `Oops"
            } else {
                "cleanup 1\ncaught `Oops"
            };
            assert_eq!(out.trim(), expected, "{form}: {cleanup}");
        }
    }
    Ok(())
}

async fn nested(mode: Mode) -> Result<()> {
    for form in ["seq", "seqq"] {
        let code = format!(
            r#"{{
                {CLOCK}
                {requests}
                {BAD_RESULT}
                catch(e) println(e ~ "caught");
                {form} request {{
                    let x = try {{
                        try {{ bad(request)? }} with(e) {{ println("inner"); e? }}
                    }} with(e) {{ println("outer"); -1 }};
                    x
                }}
            }}"#,
            requests = requests(form)
        );
        let (values, out) = run_delta(&code, mode).await?;
        assert_eq!(as_i64s(&values), [-1, 2, 3], "{form}\n{out}");
        assert_eq!(out.trim(), "inner\nouter", "{form}");
    }
    Ok(())
}

// Two `?` in one step both raise in the same cycle: the with body runs
// once, `e` is the first, the rest are consumed.
async fn multiple_errors(mode: Mode) -> Result<()> {
    for form in ["seq", "seqq"] {
        let code = format!(
            r#"{{
                {CLOCK}
                {requests}
                catch(e) println(e ~ "caught");
                {form} request {{
                    try {{
                        select request {{
                            1 => {{ error(`First)?; error(`Second)?; error(`Third)?; request }},
                            _ => request
                        }}
                    }} with(e) {{ println("with [request] [(e.0).error]"); -1 }}
                }}
            }}"#,
            requests = requests(form)
        );
        let (values, out) = run_delta(&code, mode).await?;
        assert_eq!(as_i64s(&values), [-1, 2, 3], "{form}\n{out}");
        assert_eq!(out.trim(), "with 1 `First", "{form}");
    }
    Ok(())
}

// The failing step follows an async one. `seqq` only: the wait is an
// idle wait, which the clock defers past every spaced `seq` request.
async fn async_step(mode: Mode) -> Result<()> {
    let code = format!(
        r#"{{
            {CLOCK}
            {BURST}
            {BAD_RESULT}
            catch(e) println(e ~ "caught");
            seqq request {{
                let x = try {{
                    let d = sys::time::after_idle(duration:2.ms, request);
                    bad(d)?
                }} with(e) {{ println("toast"); -1 }};
                x
            }}
        }}"#
    );
    let (values, out) = run_delta(&code, mode).await?;
    assert_eq!(as_i64s(&values), [-1, 2, 3], "{out}");
    assert_eq!(out.trim(), "toast");
    Ok(())
}

// A let before the try is visible in both bodies; the with body's
// `e` and a try-body let are scoped to their bodies (see `refusals`).
async fn value_forms(mode: Mode) -> Result<()> {
    for (body, expected) in [
        (
            "let before = request * 2; let x = try { bad(request)? } with(e) { before }; x",
            vec![2, 2, 3],
        ),
        (
            "let mut out = 0; out <- try { bad(request)? } with(_) { -1 }; out",
            vec![-1, 2, 3],
        ),
        (
            "println(\"start [request]\"); try { bad(request)? } with(e) { println(\"toast\") }; request * 3",
            vec![3, 6, 9],
        ),
        ("try { bad(request)? } with(e) { -1 }", vec![-1, 2, 3]),
    ] {
        let code = format!(
            r#"{{
                {CLOCK}
                {SPACED}
                {BAD_RESULT}
                catch(e) println(e ~ "caught");
                seq request {{ {body} }}
            }}"#
        );
        let (values, out) = run_delta(&code, mode).await?;
        assert_eq!(as_i64s(&values), expected, "{body}\n{out}");
        assert!(!out.contains("caught"), "{body}\n{out}");
    }
    Ok(())
}

// A recovered request returns its credit at completion; a with body
// that rethrows returns it at the reset.
async fn seqq_credit(mode: Mode) -> Result<()> {
    for (handler, values, expected_out) in [
        ("println(\"toast\"); 0", vec![0, 2, 3], "toast"),
        ("println(\"cleanup\"); e?", vec![2, 3], "cleanup\ncaught"),
    ] {
        let code = format!(
            r#"{{
                {CLOCK}
                {BURST}
                {BAD_RESULT}
                catch(e) println(e ~ "caught");
                seqq request {{
                    let x = try {{ bad(request)? }} with(e) {{ {handler} }};
                    sys::time::after_idle(duration:2.ms, x)
                }}
            }}"#
        );
        let (got, out) = run_delta(&code, mode).await?;
        assert_eq!(as_i64s(&got), values, "{handler}\n{out}");
        assert_eq!(out.trim(), expected_out, "{handler}");
    }
    Ok(())
}

#[tokio::test(flavor = "current_thread")]
async fn refusals() -> Result<()> {
    for (src, needle) in [
        (
            "seq { { try { 1 } with(e) { 2 }; 0 } }",
            "try is a seq statement; write it at the seq level",
        ),
        (
            "seq { { let x = try { 1 } with(e) { 2 }; x } }",
            "try is a seq statement; write it at the seq level",
        ),
        (
            "seq { { until true; 1 } }",
            "until is a seq statement; write it at the seq level",
        ),
        ("{ until true; 1 }", "`until` is only legal in a seq block"),
        (
            "{ let bad = |v| -> [i64, Error<`Oops>] error(`Oops); seq { { catch(e) println(e); bad(1)? } } }",
            "catch is not allowed inside a seq",
        ),
        ("try { 1 } with(e) { 2 }", "`try … with` is only legal as a seq statement"),
        (
            "{ let f = |x| x; seq { f(try { 1 } with(e) { 2 }) } }",
            "`try … with` is only legal as a seq statement",
        ),
        ("seq { try { let y = 1; y } with(e) { 0 }; y }", "y not defined"),
        ("seq { try { 1 } with(e) { 0 }; e }", "e not defined"),
        ("seq { let x: string = try { 1 } with(e) { 2 }; x }", "string does not contain"),
        (
            "{ let bad = |v| -> [i64, Error<`Oops>] error(`Oops); seq { try { bad(1)? } with(e: Error<`Wrong>) { 0 } } }",
            "`Wrong does not contain ErrChain<",
        ),
        (
            "{ let bad = |v| -> [i64, Error<`Oops>] error(`Oops); seq { try { bad(1)? } with(e: Error<`Oops>) { 0 } } }",
            "`Oops does not contain ErrChain<",
        ),
        ("seq { let a = 1; let b = a + 1 }", "a let has no value"),
        ("seqq 1 { let a = 1; let b = a + 1 }", "a let has no value"),
        ("seq { let d = try { 1 } with(e) { 0 } }", "a let has no value"),
        (
            "seq { let d = try { let q = 1; let z = q + 1 } with(e) { 0 }; d }",
            "a let has no value",
        ),
        ("seq { let d = try { 1 } with(e) { let z = 2 }; d }", "a let has no value"),
        ("seq { try { let q = 1 } with(e) { 0 } }", "a let has no value"),
        ("seq { try { 1 } with(e) { let z = 2 } }", "a let has no value"),
        (
            "seq { { let a = 1; let b = a + 1 } }",
            "a block's value is its last statement, and a let has none",
        ),
    ] {
        refused_everywhere(src, needle).await?;
    }
    Ok(())
}

// A statement-position try/with whose value is unused may end in a let.
run!(
    unused_try_and_with_may_end_in_let,
    r#"{
  let bad = |v: i64| -> [i64, Error<`Oops>] error(`Oops);
  seq {
    try { let q = 1 } with(e) { let z = 2 };
    try { bad(1)? } with(e) { let z = 2 };
    42
  }
}"#,
    |v: Result<&Value>| matches!(v, Ok(Value::I64(42)))
);

// A lambda literal is its own dynamic scope: a catch inside it is
// ordinary Graphix, not a seq statement, wherever the lambda sits.
#[tokio::test(flavor = "current_thread")]
async fn lambda_catch_is_ordinary() -> Result<()> {
    for src in [
        "seq { let f = |x| { catch(e) null; x }; f(1) }",
        "seq { let f = |x| { let g = |y| { catch(e) null; y }; g(x) }; f(1) }",
    ] {
        let (v, _) = eval(src, crate::TEST_REGISTER).await?;
        assert_eq!(v, Value::I64(1), "{src}");
    }
    Ok(())
}

modes!(
    recovers_value,
    callee_throw,
    cleanup_rethrow,
    nested,
    multiple_errors,
    async_step,
    value_forms,
    seqq_credit,
);

// A seq nested in a try is lowered once per definition, so a recursion
// through it reuses its instances instead of building new ones forever.
async fn seq_in_try_lowers_once(mode: Mode) -> Result<()> {
    let (values, _) = run_delta(
        r#"{
            let rec g = |f: fn(x: i64) -> i64, n: i64| -> i64 seq {
                try {
                    seq { select n { 0 => f(0), _ => g(|x| f(x) + 1, n - 1) } }
                } with(e) { 0 }
            };
            g(|x| x + 10, 3)
        }"#,
        mode,
    )
    .await?;
    assert_eq!(as_i64s(&values), vec![13]);
    Ok(())
}

modes!(seq_in_try_lowers_once);

// A run aborted while its try body's errors are still arriving takes no
// jump: the next run's result is its own.
async fn abort_while_errors_drain(mode: Mode) -> Result<()> {
    let (values, _) = run_delta(
        r#"{
            let mut step = 0;
            step <- select step { n if n < 30 => n + 1, _ => never() };
            let go = select step { 1 | 5 => step, _ => never() };
            seq let c = go; abort(select step { 3 => true, _ => never() }) {
                let v = try {
                    {
                        let a = (select c { 1 => error(`A), n => n })?;
                        let b = (select c { 1 => error(`B), n => n })?;
                        a + b
                    }
                } with(e) { -1 };
                v
            }
        }"#,
        mode,
    )
    .await?;
    assert_eq!(as_i64s(&values), vec![10]);
    Ok(())
}

modes!(abort_while_errors_drain);

// A try nested as the value of an annotated let's try takes the let's
// type: its with body may write the other member.
run!(
    nested_try_join_takes_the_let_type,
    r#"{
  let t = 1;
  let bad = |x: i64| -> [i64, Error<`E>] error(`E);
  seq t {
    let v: [i64, string] = try {
      try { bad(1)? } with(e) { "inner" }
    } with(e) {
      5
    };
    v
  }
}"#,
    |v: Result<&Value>| matches!(v, Ok(Value::String(s)) if s == "inner")
);

// A try whose value is written to a variable has each body write it, at
// its declared type.
run!(
    connected_try_writes_the_target_type,
    r#"{
  let t = 1;
  let bad = |x: i64| -> [i64, Error<`E>] error(`E);
  let mut x: [i64, string] = 0;
  seq t {
    x <- try { bad(1)? } with(e) { "fallback" };
    x
  }
}"#,
    |v: Result<&Value>| matches!(v, Ok(Value::String(s)) if s == "fallback")
);

// A try whose value is written to a variable writes the variable the
// statement names, though a body binds its name: the try body's `let x`
// and the with body's error `e` take nothing.
run!(
    connected_try_writes_past_a_shadowing_name,
    r#"{
  let t = 1;
  let mut x = 0;
  let mut e = 0;
  seq t {
    x <- try { let x = 1; x + 4 } with(e) { 0 };
    e <- try { error(`Boom)?; 5 } with(e) { 7 };
    x * 10 + e
  }
}"#,
    |v: Result<&Value>| matches!(v, Ok(Value::I64(57)))
);

// A covering `Error<ErrChain<..>>` annotation on `with` checks and lets
// the handler read `(e.0).error`.
run!(
    typed_with_binder_covers_and_runs,
    r#"{
  let bad = |v: i64| -> [i64, Error<`Oops>] error(`Oops);
  seq { try { bad(1)? } with(e: Error<ErrChain<`Oops>>) { select (e.0).error { `Oops => 7 } } }
}"#,
    |v: Result<&Value>| matches!(v, Ok(Value::I64(7)))
);

// An annotated `with(e: T)` seals `e` at `T` (so a wider error raised in
// `try` is refused), while an unannotated or generic-lambda-hosted
// `try ... with` instantiates cleanly.
run!(
    typed_with_binder_seals_error_cell,
    r#"seq {
  try { error(`A)?; error(`B)?; 1 }
  with(e: Error<ErrChain<`A>>) { 2 }
}"#,
    refused("`A does not contain `B");
    FuseExpect::None
);

run!(
    with_binder_is_immutable,
    r#"seq {
  try { error(`A)?; 1 }
  with(e: Error<ErrChain<`A>>) { e <- "bad"; 2 }
}"#,
    refused("catch bindings are immutable");
    FuseExpect::None
);

run!(
    typed_with_binder_inside_generic_lambda_instantiates,
    r#"{
  let f = |x| seq {
    try { select x { 0 => error(`A)?, _ => x } }
    with(e: Error<ErrChain<`A>>) { select (e.0).error { `A => 99 } }
  };
  (f(0), f(5))
}"#,
    |v: Result<&Value>| matches!(v, Ok(Value::Array(a)) if a[..] == [Value::I64(99), Value::I64(5)])
);

// A shadowing `let` inside `try` must not mask an outer `&mut` write on the
// enclosing seq's binding (`c-select-seq-02`), and an outer write must not mark
// an inner polymorphic `let` inside `try` as written.
run!(
    try_shadowing_let_does_not_mask_outer_mut_write,
    r#"{
  let mut ptr = never();
  *ptr <- { g: |x: i64| x + 1 };
  seq {
    let mut f = { g: |x| x };
    let a = str::len(f.g("hello"));
    let _ = try { let f = 1; f } with(_) { 0 };
    ptr <- &mut f;
    a
  }
}"#,
    refused("i64 does not contain string");
    FuseExpect::None
);

run!(
    outer_write_does_not_taint_inner_try_polymorphic_let,
    r#"{
  let mut f = 1;
  let res = seq {
    try {
      let f = |x| x;
      let a = f(1);
      let b = f("ok");
      a + str::len(b)
    } with(_) { 0 }
  };
  f <- 2;
  res + f
}"#,
    is(Value::I64(5))
);
