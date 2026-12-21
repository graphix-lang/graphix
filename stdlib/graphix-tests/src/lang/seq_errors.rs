use super::{dense_deltas::run_delta, refused_everywhere};
use anyhow::Result;
use graphix_package_core::testing::{Mode, as_i64s};
use netidx_value::{ValArray, Value};

const CLOCK: &str = r#"
    let mut step = 0;
    step <- select step { n if n < 60 => n + 1, _ => never() };
"#;

async fn continuations(mode: Mode) -> Result<()> {
    for form in ["seq", "seqq"] {
        for (body, written) in [
            ("{ error(`Oops)?; 1 }; n <- n + 1", 0),
            ("let x = { error(`Oops)?; 1 }; n <- x", 0),
            ("n <- { error(`Oops)?; 1 }", 0),
            ("until { error(`Oops)?; true }; n <- n + 1", 0),
            ("{ let x = { error(`Oops)?; 1 }; n <- x }", 0),
            ("{ let x = 1; n <- { error(`Oops)?; x } }", 0),
            ("bad(1); n <- n + 1", 0),
            ("delayed(1); n <- n + 1", 0),
            // a block issues its statements together: the sibling's write
            // is already issued when the error aborts the run
            ("{ { error(`Oops)?; 1 }; n <- n + 1 }", 1),
            ("{ bad(1); n <- n + 1 }", 1),
            ("{ n <- n + 1; bad(1) }", 1),
        ] {
            // the result stands 30 cycles after the first error, and a
            // later write or error moves it again
            let code = format!(
                r#"{{
                    let mut n = 0;
                    let mut errors = 0;
                    let bad = |v| {{ error(`Oops)?; v }};
                    let delayed = |v| {{
                        let t = sys::time::after_idle(duration:5.ms, v);
                        error(t ~ `Oops)?;
                        t
                    }};
                    catch(e) errors <- e ~ errors + 1;
                    {form} {{ {body} }};
                    let mut after = 0;
                    after <- select (errors, after) {{
                        (0, _) => never(),
                        (_, a) if a < 30 => a + 1,
                        _ => never()
                    }};
                    select after {{ 30 => (n, errors), _ => never() }}
                }}"#
            );
            let (values, _) = run_delta(&code, mode).await?;
            assert_eq!(
                values,
                [Value::Array(ValArray::from([Value::I64(written), Value::I64(1)]))],
                "{form} {{ {body} }}"
            );
        }
    }
    Ok(())
}

async fn final_output(mode: Mode) -> Result<()> {
    for form in ["seq", "seqq"] {
        for body in [
            "{ error(`Oops)?; 42 }",
            "let x = { error(`Oops)?; 42 }; x",
            "n <- { error(`Oops)?; 42 }",
            "{ let x = 42; { error(`Oops)?; x } }",
            "bad(42)",
        ] {
            let code = format!(
                r#"{{
                    let mut n = 0;
                    let bad = |v| {{ error(`Oops)?; v }};
                    catch(e) println(e ~ "caught");
                    {form} {{ {body} }}
                }}"#
            );
            let (values, out) = run_delta(&code, mode).await?;
            assert!(values.is_empty(), "{form} {{ {body} }}: {values:?}");
            assert_eq!(out.trim(), "caught", "{form} {{ {body} }}");
        }
    }
    Ok(())
}

async fn queue_credit(mode: Mode) -> Result<()> {
    for body in [
        "select request { 1 | 3 => error(`Oops)?, _ => request }",
        "bad(request)",
        "let r = bad(request); sys::time::after_idle(duration:5.ms, r)",
        "{ let r = bad(request); r }",
    ] {
        let code = format!(
            r#"{{
                {CLOCK}
                let request = select step {{ 1 | 2 | 3 | 4 | 5 => step, _ => never() }};
                let bad = |v| {{
                    select v {{ 1 | 3 => error(`Oops)?, _ => never() }};
                    v
                }};
                catch(e) println(e ~ "caught");
                seqq request {{ {body} }}
            }}"#
        );
        let (values, out) = run_delta(&code, mode).await?;
        assert_eq!(as_i64s(&values), [2, 4, 5], "{body}");
        assert_eq!(out.lines().collect::<Vec<_>>(), ["caught", "caught"], "{body}");
    }
    Ok(())
}

async fn restart(mode: Mode) -> Result<()> {
    for form in ["seq", "seqq"] {
        for (body, expected) in [
            ("bad(request)", "caught"),
            (
                r#"try { bad(request) } with(e) { println("cleanup"); e? }"#,
                "cleanup\ncaught",
            ),
        ] {
            let code = format!(
                r#"{{
                    {CLOCK}
                    let request = select step {{
                        1 => 1, 20 => 2, 40 => 3, _ => never()
                    }};
                    let bad = |v| {{
                        select v {{ 1 => error(`Oops)?, _ => never() }};
                        v
                    }};
                    catch(e) println(e ~ "caught");
                    {form} request {{ {body} }}
                }}"#
            );
            let (values, out) = run_delta(&code, mode).await?;
            assert_eq!(as_i64s(&values), [2, 3], "{form}, {body}");
            assert_eq!(out.trim(), expected, "{form}, {body}");
        }
    }
    Ok(())
}

async fn scoped_errors(mode: Mode) -> Result<()> {
    for code in [
        r#"{ catch(e) println(e ~ "caught"); error(`Oops)?; 42 }"#,
        r#"seq { try { error(`Oops)?; 42 } with(e) { println("caught"); 42 } }"#,
        r#"seqq { try { error(`Oops)?; 42 } with(e) { println("caught"); 42 } }"#,
        r#"{
            catch(e) println(e ~ "caught");
            seq { { error(`Oops)?; 0 } };
            seq { 42 }
        }"#,
        r#"{
            let f = |v| { select v { 0 => error(`Oops)?, _ => never() }; v };
            catch(e) println(e ~ "caught");
            seq { f(0) };
            seq { f(42) }
        }"#,
    ] {
        let (values, out) = run_delta(code, mode).await?;
        assert_eq!(as_i64s(&values), [42], "{code}");
        assert_eq!(out.trim(), "caught", "{code}");
    }
    Ok(())
}

async fn recursive_errors(mode: Mode) -> Result<()> {
    for form in ["seq", "seqq"] {
        let code = format!(
            r#"{{
                #[sync]
                let rec bad = |n: i64| select n {{
                    0 => {{ error(`Oops)?; 42 }}, n => bad(n - 1)
                }};
                catch(e) println(e ~ "caught");
                {form} {{ bad(1000) }}
            }}"#
        );
        let (values, out) = run_delta(&code, mode).await?;
        assert!(values.is_empty(), "{form}: {values:?}");
        assert_eq!(out.trim(), "caught", "{form}");
    }
    Ok(())
}

// An inner seq's error inside a try takes the with branch; the outer
// run recovers, and the next run's inner seq starts afresh.
async fn nested_sequence_in_try(mode: Mode) -> Result<()> {
    for inner in ["seq", "seqq"] {
        let code = format!(
            r#"{{
                let mut step = 0;
                step <- select step {{ s if s < 20 => s + 1, _ => never() }};
                let go = select step {{ 1 | 10 => step, _ => never() }};
                seq go {{
                    let r = try {{
                        {inner} {{ select go {{ 1 => error(`Oops)?, _ => go }} }}
                    }} with(e) {{ -1 }};
                    r * 100 + go
                }}
            }}"#
        );
        let (values, _) = run_delta(&code, mode).await?;
        assert_eq!(as_i64s(&values), [-99, 1010], "{inner}");
    }
    Ok(())
}

async fn nested_sequences(mode: Mode) -> Result<()> {
    for inner in ["seq", "seqq"] {
        let code = format!(
            r#"{{
                catch(e) println(e ~ "caught");
                seq {{ {inner} {{ {{ error(`Oops)?; 1 }} }}; 42 }}
            }}"#
        );
        let (values, out) = run_delta(&code, mode).await?;
        assert!(values.is_empty(), "{inner}: {values:?}");
        assert_eq!(out.trim(), "caught", "{inner}");
    }
    Ok(())
}

async fn multiple_errors(mode: Mode) -> Result<()> {
    for form in ["seq", "seqq"] {
        for body in ["bad(request)", "{ let r = bad(request); r }"] {
            let requests = if form == "seq" {
                "1 => 1, 15 => 2, 30 => 3, 45 => 4, 55 => 5"
            } else {
                "1 | 2 | 3 | 4 | 5 => step"
            };
            let success = if form == "seq" {
                "v"
            } else {
                "sys::time::after_idle(duration:5.ms, v)"
            };
            let code = format!(
                r#"{{
                    {CLOCK}
                    let request = select step {{ {requests}, _ => never() }};
                    let bad = |v| select v {{
                        1 | 3 => {{
                            error(`First)?;
                            error(`Second)?;
                            error(`Third)?;
                            v
                        }},
                        _ => {success}
                    }};
                    catch(e) println("caught [(e.0).error]");
                    {form} request {{
                        try {{ {body} }} with(e) {{
                            println("cleanup [request] [(e.0).error]");
                            e?
                        }}
                    }}
                }}"#
            );
            let (values, out) = run_delta(&code, mode).await?;
            assert_eq!(as_i64s(&values), [2, 4, 5], "{form}: {body}\n{out}");
            // three `?` raise in one cycle; the with body sees the first
            // and rethrows it once
            let expected = [1, 3]
                .into_iter()
                .map(|v| format!("cleanup {v} `First\ncaught `First"))
                .collect::<Vec<_>>()
                .join("\n");
            assert_eq!(out.trim(), expected, "{form}: {body}");
        }
    }
    Ok(())
}

async fn nested_multiple_errors(mode: Mode) -> Result<()> {
    for inner in ["seq", "seqq"] {
        let code = format!(
            r#"{{
                {CLOCK}
                let request = select step {{ 1 | 2 | 3 => step, _ => never() }};
                catch(e) println("caught [(e.0).error]");
                seqq request {{
                    try {{
                        {inner} {{
                            try {{
                                select request {{
                                    1 => {{ error(`First)?; error(`Second)?; 1 }},
                                    _ => request
                                }}
                            }} with(e) {{ println("inner [request] [(e.0).error]"); e? }}
                        }}
                    }} with(e) {{ println("outer [request] [(e.0).error]"); e? }};
                    request
                }}
            }}"#
        );
        let (values, out) = run_delta(&code, mode).await?;
        assert_eq!(as_i64s(&values), [2, 3], "{inner}\n{out}");
        assert_eq!(
            out.trim(),
            "inner 1 `First\nouter 1 `First\ncaught `First",
            "{inner}"
        );
    }
    Ok(())
}

async fn recursive_multiple_errors(mode: Mode) -> Result<()> {
    for (body, expected) in [
        ("select request { 1 => bad(1000), _ => request }", "caught `Same\ncaught `Same"),
        (
            r#"try {
                    select request { 1 => bad(1000), _ => request }
                } with(e) { println("cleanup [request]"); e? }"#,
            "cleanup 1\ncaught `Same",
        ),
    ] {
        let code = format!(
            r#"{{
                {CLOCK}
                let request = select step {{ 1 | 2 | 3 => step, _ => never() }};
                #[sync]
                let rec bad = |n: i64| select n {{
                    0 => {{ error(`Same)?; error(`Same)?; 1 }},
                    n => bad(n - 1)
                }};
                catch(e) println("caught [(e.0).error]");
                seqq request {{ {body} }}
            }}"#
        );
        let (values, out) = run_delta(&code, mode).await?;
        assert_eq!(as_i64s(&values), [2, 3], "{body}\n{out}");
        assert_eq!(out.trim(), expected, "{body}");
    }
    Ok(())
}

async fn multiple_errors_after_sleep(mode: Mode) -> Result<()> {
    for form in ["seq", "seqq"] {
        let code = format!(
            r#"{{
                let request = count(sys::time::timer(duration:80.ms, 5)?);
                let mut done = never<i64>();
                catch(e) println("caught [(e.0).error]");
                select request {{
                    1 | 3 | 5 => {{
                        let r = {form} request {{
                            try {{
                                select request {{
                                    1 | 3 => {{ error(`First)?; error(`Second)?; request }},
                                    _ => request
                                }}
                            }} with(e) {{ println("cleanup [request]"); e? }}
                        }};
                        done <- r
                    }},
                    _ => never()
                }};
                done
            }}"#
        );
        let (values, out) = run_delta(&code, mode).await?;
        assert_eq!(as_i64s(&values), [5], "{form}\n{out}");
        assert_eq!(
            out.trim(),
            "cleanup 1\ncaught `First\ncleanup 3\ncaught `First",
            "{form}"
        );
    }
    Ok(())
}

async fn error_payloads(mode: Mode) -> Result<()> {
    let code = format!(
        r#"{{
            {CLOCK}
            let request = select step {{ 1 | 2 | 3 => step, _ => never() }};
            let bad = |v: i64| select v {{
                1 => {{ error(`Oops(v))?; error(`Oops(v + 10))?; v }},
                _ => v
            }};
            catch(e) select (e.0).error {{ `Oops(n) => println("caught [n]") }};
            seqq request {{
                try {{ bad(request) }} with(e) {{
                    select (e.0).error {{ `Oops(n) => println("cleanup [request] [n]") }};
                    e?
                }}
            }}
        }}"#
    );
    let (values, out) = run_delta(&code, mode).await?;
    assert_eq!(as_i64s(&values), [2, 3], "{out}");
    assert_eq!(out.trim(), "cleanup 1 1\ncaught 1");
    Ok(())
}

async fn nested_handler_choices(mode: Mode) -> Result<()> {
    for rethrow in [false, true] {
        let handler = if rethrow {
            "select (e.0).error { `First => e?, `Second => request }"
        } else {
            "request"
        };
        let outer =
            if rethrow { "catch(e) println(\"caught [(e.0).error]\");" } else { "" };
        let code = format!(
            r#"{{
                {CLOCK}
                let request = select step {{ 1 | 2 | 3 => step, _ => never() }};
                {outer}
                seqq request {{
                    try {{
                        select request {{
                            1 => {{ error(`First)?; error(`Second)?; request }},
                            _ => request
                        }}
                    }} with(e) {{ println("local [(e.0).error]"); {handler} }}
                }}
            }}"#
        );
        let (values, out) = run_delta(&code, mode).await?;
        let expected_values: &[i64] = if rethrow { &[2, 3] } else { &[1, 2, 3] };
        assert_eq!(as_i64s(&values), expected_values, "{handler}\n{out}");
        let expected =
            if rethrow { "local `First\ncaught `First" } else { "local `First" };
        assert_eq!(out.trim(), expected, "{handler}");
    }
    Ok(())
}

// A callee's own catch consumes both of its errors; the second arrives
// a cycle late, and the call's value, fired while it was in flight,
// still completes the step.
async fn nested_catch_drains(mode: Mode) -> Result<()> {
    for form in ["seq", "seqq"] {
        let code = format!(
            r#"{{
                let f = |k: i64| {{
                    catch(e) println("caught [(e.0).error]");
                    let a = error(`A(k))?;
                    let b = error(`B(k))?;
                    k ~ k + 1
                }};
                {form} let k = 1 {{ f(k) }}
            }}"#
        );
        let (values, out) = run_delta(&code, mode).await?;
        assert_eq!(as_i64s(&values), [2], "{form}\n{out}");
        assert_eq!(out.trim(), "caught `A(1)\ncaught `B(1)", "{form}");
    }
    Ok(())
}

// Each slot's callback catches its own overflow, and the map's value
// completes the step.
async fn slot_catches_complete_the_step(mode: Mode) -> Result<()> {
    for form in ["seq", "seqq"] {
        let code = format!(
            r#"{{
                let go = 1;
                {form} go {{
                    array::map([1, 2, 3], |x| {{
                        catch(e) e ~ 1;
                        (x +? 9223372036854775806)?;
                        x
                    }})
                }}
            }}"#
        );
        let (values, out) = run_delta(&code, mode).await?;
        assert_eq!(values.len(), 1, "{form}\n{out}");
        assert_eq!(format!("{}", values[0]), "[i64:1, i64:2, i64:3]", "{form}\n{out}");
    }
    Ok(())
}

// An error still in flight when its catch sleeps is given up, so the
// step waiting on the callee is not held by it.
async fn slept_catch_in_flight(mode: Mode) -> Result<()> {
    for form in ["seq", "seqq"] {
        let code = format!(
            r#"{{
                let mut x = 0;
                let f = |k: i64| select x {{
                    0 => {{
                        catch(e) println("caught [(e.0).error]");
                        let a = error(`A(k))?;
                        let b = error(`B(k))?;
                        x <- 1;
                        never()
                    }},
                    _ => x ~ k + 100
                }};
                {form} {{ f(1) }}
            }}"#
        );
        let (values, out) = run_delta(&code, mode).await?;
        assert_eq!(as_i64s(&values), [101], "{form}\n{out}");
        assert_eq!(out, "caught `A(1)\n", "{form}");
    }
    Ok(())
}

// A sibling SeqGuard that already passed must stay resident (not emit
// FRESH_BOTTOM) while a later sibling's nested catch drains across cycles.
async fn passed_sibling_survives_nested_catch_drain(mode: Mode) -> Result<()> {
    let code = r#"{
        let mut step = 0;
        step <- select step { n if n < 12 => n + 1, _ => never() };
        let t = select step { 1 => 1, _ => never() };
        let mut x = 0;
        x <- select step { 3 => 10, _ => never() };
        seqq t {
            until live(step) > 5;
            {
                let f = |_: i64| {
                    let mut log: Array<i64> = [];
                    let out = {
                        catch(err) log <- err ~ array::push(log, select (err.0).error { `Bad(n) => n });
                        array::map([1, 2, 3, 4, 5, 6, 7, 8, 9], |v| {
                            let r: [i64, Error<`Bad(i64)>] = select v % 3 { 0 => error(`Bad(v)), _ => v };
                            r? * 10
                        })
                    };
                    select array::len(log) { 3 => log, _ => never() }
                };
                f(0)
            };
            x
        }
    }"#;
    let (values, out) = run_delta(code, mode).await?;
    assert_eq!(as_i64s(&values), [0], "{out}");
    Ok(())
}

// An earlier sibling SeqGuard that owed a fire while a later sibling's nested
// catch drained wakes via late_pollers once the last nested error is handled.
async fn owed_earlier_sibling_wakes_when_nested_catch_drains(mode: Mode) -> Result<()> {
    let code = r#"{
        let mut step = 0;
        step <- select step { 0 => 1, _ => never() };
        let go = select step { 0 => 1, _ => never() };
        seq go {
            {
                let a = select step { 1 => 42, _ => never() };
                let b = {
                    let f = |_: i64| {
                        catch(err) err ~ 0;
                        let r: [i64, Error<i64>] = error(1);
                        let s: [i64, Error<i64>] = error(2);
                        let _ = r? + s?;
                        10
                    };
                    f(0)
                };
                a + b
            }
        }
    }"#;
    let (values, out) = run_delta(code, mode).await?;
    assert_eq!(as_i64s(&values), [52], "{out}");
    Ok(())
}

#[tokio::test(flavor = "current_thread")]
async fn seq_statement_refusals() -> Result<()> {
    for (src, needle) in [
        ("seq { catch(e) e; 1 }", "catch is not allowed inside a seq"),
        ("seqq { catch(e) e; 1 }", "catch is not allowed inside a seq"),
        ("seq { 1; catch(e) e }", "catch is not allowed inside a seq"),
        ("seq { { catch(e) e; 1 } }", "catch is not allowed inside a seq"),
        ("seq { { 1; catch(e) e } }", "catch is not allowed inside a seq"),
        ("seq { let x = { catch(e) null; 1 }; x }", "catch is not allowed inside a seq"),
    ] {
        refused_everywhere(src, needle).await?;
    }
    Ok(())
}

modes!(
    continuations,
    final_output,
    queue_credit,
    restart,
    scoped_errors,
    recursive_errors,
    nested_sequences,
    nested_sequence_in_try,
    multiple_errors,
    nested_multiple_errors,
    recursive_multiple_errors,
    multiple_errors_after_sleep,
    error_payloads,
    nested_handler_choices,
    nested_catch_drains,
    slot_catches_complete_the_step,
    slept_catch_in_flight,
    passed_sibling_survives_nested_catch_drain,
    owed_earlier_sibling_wakes_when_nested_catch_drains
);

/// A type error in a seq step is told at the step as written, under no
/// frame of the machine its lowering built and with none of the names that
/// lowering bound.
#[tokio::test(flavor = "current_thread")]
async fn a_step_error_names_nothing_lowered() -> Result<()> {
    for (src, step) in [
        (
            r#"{ let go = 1; seq go { let a = go + 1; let x = a + "s"; x } }"#,
            r#"in: a + "s""#,
        ),
        (
            "{ let go = true; seq go { until 5; 1 } }",
            "type mismatch bool does not contain i64",
        ),
    ] {
        match graphix_package_core::testing::eval_modes(src, crate::TEST_REGISTER).await?
        {
            Err(msg) => assert!(
                msg.contains(step) && !msg.contains("#seq") && !msg.contains("machine"),
                "{src}: {msg}"
            ),
            Ok(v) => panic!("must be refused: {src} => {v:?}"),
        }
    }
    Ok(())
}
