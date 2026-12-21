use anyhow::{Context, Result};
use arcstr::format;
use enumflags2::BitFlags;
use graphix_compiler::{
    BindId, CFlag, Event, ExecCtx, Node, Scope, Tag, TagValue, View, compile,
    expr::{Expr, ModPath, parser::parse_one},
};
use graphix_package_core::testing::{Collect, Mode, TestCtx, collect, config};
use netidx_value::Value;
use tokio::sync::mpsc;

async fn with_runtime(
    mode: Mode,
    f: impl FnOnce(&mut ExecCtx<'_>, BitFlags<CFlag>) -> Result<()> + Send + 'static,
) -> Result<()> {
    let (tx, _rx) = mpsc::channel(10);
    let flags = mode.flags();
    let ctx = TestCtx::start(
        config(tx, crate::TEST_REGISTER, vec![], |ctx| {
            ctx.control.set_par_mode(mode.par())
        })?
        .flags(flags),
    )
    .await?;
    let result = ctx.rt.with_ctx(move |ctx| f(&mut ctx.view(), flags)).await?;
    ctx.shutdown().await;
    result
}

fn never_binding(
    ctx: &mut ExecCtx<'_>,
    flags: BitFlags<CFlag>,
    scope: &Scope,
    decl: &str,
    name: &str,
) -> Result<(Node, BindId)> {
    let node = compile(ctx, flags, scope, parse_one(decl)?)?;
    let id = ctx
        .env
        .lookup_bind(&scope.lexical, &ModPath::from([name]))?
        .with_context(|| format!("{name} binding"))?
        .1
        .id;
    Ok((node, id))
}

fn spec(mode: Mode, code: &str) -> Result<Expr> {
    if mode.node_walk() {
        parse_one(code)
    } else {
        parse_one(&format!("#[native]\n{code}"))
    }
}

async fn strict_bottom(mode: Mode) -> Result<()> {
    with_runtime(mode, move |ctx, flags| {
        let scope = Scope::root().append("strict_bottom");
        let (mut input, id) = never_binding(
            ctx,
            flags,
            &scope,
            "let input: (i64, i64) = never()",
            "input",
        )?;
        let value = graphix_compiler::rep::tuple([Value::I64(17), Value::I64(3)]);
        for (code, expected) in [
            ("input.0", Value::I64(17)),
            ("({x: input.0}).x", Value::I64(17)),
            ("(input.0 + 1) * 2", Value::I64(36)),
            ("input.0 > 0", Value::Bool(true)),
            ("input.0 == 17 && input.1 != 0", Value::Bool(true)),
            ("-input.0", Value::I64(-17)),
            ("!(input.0 == 0)", Value::Bool(true)),
            ("cast<i64>(input.0)?", Value::I64(17)),
            (r#""[input.0]""#, Value::from("17")),
            ("[input.0, input.1][0]?", Value::I64(17)),
            ("{17 => 17}{input.0}?", Value::I64(17)),
        ] {
            let mut node =
                compile(ctx, flags, &scope, spec(mode, code)?).with_context(|| code)?;
            for sleep in [false, true] {
                for (i, tag) in [
                    Tag::FIRED,
                    Tag::STALE_BOTTOM,
                    Tag::STALE_BOTTOM,
                    Tag::STALE,
                    Tag::STALE,
                    Tag::FRESH_BOTTOM,
                    Tag::STALE_BOTTOM,
                    Tag::FIRED,
                ]
                .into_iter()
                .enumerate()
                {
                    if sleep && i == 1 {
                        node.sleep(ctx);
                    }
                    let mut event = Event::new();
                    event.view = if i == 0 { View::Birth } else { View::Cycle };
                    let payload =
                        if tag.is_bottom() { Value::Null } else { value.clone() };
                    event.variables.insert(id, TagValue::tagged(payload, tag));
                    let actual = node.update(&mut ctx.with_event(&mut event));
                    assert_eq!(
                        actual.tag(),
                        tag,
                        "{code}, sleep={sleep}, step={i}: {actual:?}"
                    );
                    if !tag.is_bottom() {
                        assert_eq!(
                            actual.value_cloned(),
                            expected,
                            "{code}, sleep={sleep}, step={i}"
                        );
                    }
                }
            }
            node.delete(ctx);
        }
        let (mut unused, unused_id) =
            never_binding(ctx, flags, &scope, "let unused: i64 = never()", "unused")?;
        let code = "select input.1 { 3 => input.0, _ => unused }";
        let mut node = compile(ctx, flags, &scope, spec(mode, code)?)?;
        for (i, tag) in [
            Tag::FIRED,
            Tag::STALE_BOTTOM,
            Tag::FRESH_BOTTOM,
            Tag::STALE_BOTTOM,
            Tag::STALE,
        ]
        .into_iter()
        .enumerate()
        {
            let mut event = Event::new();
            event.view = if i == 0 { View::Birth } else { View::Cycle };
            let expected = if i == 0 { Tag::FIRED } else { Tag::STALE };
            event.variables.insert(id, TagValue::tagged(value.clone(), expected));
            let payload = if tag.is_bottom() { Value::Null } else { Value::I64(9) };
            event.variables.insert(unused_id, TagValue::tagged(payload, tag));
            let actual = node.update(&mut ctx.with_event(&mut event));
            assert_eq!(actual.tag(), expected, "unused bottom, step={i}: {actual:?}");
            assert_eq!(actual.value_cloned(), Value::I64(17));
        }
        node.delete(ctx);
        unused.delete(ctx);
        input.delete(ctx);
        Ok(())
    })
    .await
}

async fn strict_sample(mode: Mode) -> Result<()> {
    with_runtime(mode, move |ctx, flags| {
        let scope = Scope::root().append("strict_sample");
        let mut bindings = Vec::new();
        for name in ["clock", "input", "sampled"] {
            let decl = format!("let {name}: i64 = never()");
            bindings.push(never_binding(ctx, flags, &scope, &decl, name)?);
        }
        let mut sample = compile(ctx, flags, &scope, parse_one("clock ~! input")?)?;
        let mut consumer = compile(ctx, flags, &scope, spec(mode, "sampled + 1")?)?;
        for (i, (clock_tag, input_tag, value, expected_tag, expected_value)) in [
            (Tag::FIRED, Tag::STALE_BOTTOM, 0, Tag::FRESH_BOTTOM, 0),
            (Tag::STALE, Tag::FIRED, 7, Tag::STALE_BOTTOM, 0),
            (Tag::FIRED, Tag::STALE, 7, Tag::FIRED, 7),
            (Tag::STALE, Tag::STALE_BOTTOM, 0, Tag::STALE, 7),
            (Tag::FIRED, Tag::STALE_BOTTOM, 0, Tag::FRESH_BOTTOM, 0),
            (Tag::STALE, Tag::FIRED, 11, Tag::STALE_BOTTOM, 0),
            (Tag::STALE, Tag::STALE, 11, Tag::STALE_BOTTOM, 0),
            (Tag::FIRED, Tag::STALE, 11, Tag::FIRED, 11),
            (Tag::FRESH_BOTTOM, Tag::FIRED, 13, Tag::STALE, 11),
            (Tag::FIRED, Tag::STALE, 13, Tag::FIRED, 13),
        ]
        .into_iter()
        .enumerate()
        {
            let mut event = Event::new();
            event.view = if i == 0 { View::Birth } else { View::Cycle };
            event
                .variables
                .insert(bindings[0].1, TagValue::tagged(Value::I64(i as i64), clock_tag));
            event
                .variables
                .insert(bindings[1].1, TagValue::tagged(Value::I64(value), input_tag));
            let actual = sample.update(&mut ctx.with_event(&mut event)).clone();
            assert_eq!(actual.tag(), expected_tag, "sample step {i}: {actual:?}");
            if !expected_tag.is_bottom() {
                assert_eq!(actual.value_cloned(), Value::I64(expected_value));
            }
            event.variables.insert(bindings[2].1, actual);
            let actual = consumer.update(&mut ctx.with_event(&mut event));
            assert_eq!(actual.tag(), expected_tag, "consumer step {i}: {actual:?}");
            if !expected_tag.is_bottom() {
                assert_eq!(actual.value_cloned(), Value::I64(expected_value + 1));
            }
        }
        consumer.delete(ctx);
        sample.delete(ctx);
        for (mut node, _) in bindings {
            node.delete(ctx);
        }
        Ok(())
    })
    .await
}

/// A bottom scrutinee makes no selection and consults no guard: the
/// select is the scrutinee's bottom, fresh only when the scrutinee
/// fired, whatever a guard's channel does.
async fn bottom_scrutinee_consults_no_guard(mode: Mode) -> Result<()> {
    with_runtime(mode, move |ctx, flags| {
        let scope = Scope::root().append("bottom_scrutinee");
        let mut bindings = Vec::new();
        for name in ["x", "g"] {
            let decl = format!("let {name}: i64 = never()");
            bindings.push(never_binding(ctx, flags, &scope, &decl, name)?);
        }
        let code = "select x { v if g > 0 => v, _ => 0 }";
        let mut node = compile(ctx, flags, &scope, spec(mode, code)?)?;
        for (i, (x_tag, g_tag, expected)) in [
            (Tag::FRESH_BOTTOM, Tag::FRESH_BOTTOM, Tag::FRESH_BOTTOM),
            (Tag::STALE_BOTTOM, Tag::FRESH_BOTTOM, Tag::STALE_BOTTOM),
            (Tag::STALE_BOTTOM, Tag::FIRED, Tag::STALE_BOTTOM),
            (Tag::STALE_BOTTOM, Tag::FRESH_BOTTOM, Tag::STALE_BOTTOM),
            (Tag::FRESH_BOTTOM, Tag::STALE, Tag::FRESH_BOTTOM),
            (Tag::STALE_BOTTOM, Tag::STALE_BOTTOM, Tag::STALE_BOTTOM),
        ]
        .into_iter()
        .enumerate()
        {
            let mut event = Event::new();
            event.view = if i == 0 { View::Birth } else { View::Cycle };
            event.variables.insert(bindings[0].1, TagValue::tagged(Value::Null, x_tag));
            let g = if g_tag.is_bottom() { Value::Null } else { Value::I64(1) };
            event.variables.insert(bindings[1].1, TagValue::tagged(g, g_tag));
            let actual = node.update(&mut ctx.with_event(&mut event));
            assert_eq!(actual.tag(), expected, "step {i}: {actual:?}");
        }
        node.delete(ctx);
        for (mut node, _) in bindings {
            node.delete(ctx);
        }
        Ok(())
    })
    .await
}

modes!(strict_bottom, strict_sample, bottom_scrutinee_consults_no_guard);

/// `x` and `xs` stand until 20ms and then go bottom; `y` turns 1 the
/// cycle after, from `t`: two timers' fires reach the runtime in no set
/// order under load.
const GOES_AT_20MS: &str = r#"
  let mut t = 0;
  t <- sys::time::timer(duration:20.ms, false) ~ 1;
  let x = select t { 0 => 7, _ => never() };
  let xs: Array<i64> = select t { 0 => [7], _ => never() };
  let mut y = 0;
  y <- select t { 0 => never(), n => n };
"#;

/// Every value `(y, expr)` delivers, in each mode, over [`GOES_AT_20MS`].
async fn beside_y(expr: &str) -> Result<Vec<(Mode, Vec<Value>)>> {
    let mut runs = tokio::task::JoinSet::new();
    for mode in Mode::ALL {
        let code = format!("{{ {GOES_AT_20MS} (y, {expr}) }}");
        runs.spawn(async move {
            let got = collect(&code, crate::TEST_REGISTER, mode, Collect::Settled).await;
            (mode, got)
        });
    }
    let mut out = Vec::new();
    while let Some(run) = runs.join_next().await {
        let (mode, got) = run?;
        out.push((mode, got.with_context(|| format!("{expr} in {mode:?}"))?));
    }
    Ok(out)
}

/// rand::pick and rand::shuffle go bottom with their input: beside `y`
/// each gives its value once, before `x` goes, and never again.
#[tokio::test(flavor = "multi_thread")]
async fn rand_picks_go_bottom_with_their_input() -> Result<()> {
    for (expr, want) in
        [("rand::pick(xs)", "[i64:0, i64:7]"), ("rand::shuffle(xs)", "[i64:0, [i64:7]]")]
    {
        for (mode, got) in beside_y(expr).await? {
            let got: Vec<String> = got.iter().map(|v| v.to_string()).collect();
            assert_eq!(got, [want], "{expr} in {mode:?}");
        }
    }
    Ok(())
}

/// The restart and iteration builtins go bottom with their input instead
/// of re-delivering their last value: once `x` is gone each, beside `y`,
/// delivers nothing, so no value carries `y`'s later 1.
#[tokio::test(flavor = "multi_thread")]
async fn restart_builtins_go_bottom_with_their_input() -> Result<()> {
    for expr in [
        "count(x)",
        "take(#n: 5, x)",
        "skip(#n: 0, x)",
        "queue(#clock: x, x)",
        "throttle(x)",
        "filter(x, |v| v > 0)",
        "filter_err(select x { 7 => error(`E), _ => 0 })",
        "array::group(x, |n, _| n >= 1)",
        "array::iter(xs)",
        "array::iterq(#clock: x, xs)",
    ] {
        for (mode, got) in beside_y(expr).await? {
            assert!(!got.is_empty(), "{expr} in {mode:?}: nothing before x went");
            for v in &got {
                let Value::Array(a) = v else { panic!("{expr} in {mode:?}: {v}") };
                assert_eq!(
                    a[0],
                    Value::I64(0),
                    "{expr} in {mode:?}: delivered after x went: {v}"
                );
            }
        }
    }
    Ok(())
}

/// Spent `once` and `take` latch their value and do not go bottom when their
/// input later goes bottom: beside `y`, both deliver `(0, 7)` and `(1, 7)`.
#[tokio::test(flavor = "multi_thread")]
async fn spent_once_and_take_latch_through_input_bottom() -> Result<()> {
    for expr in ["once(x)", "take(#n: 1, x)"] {
        for (mode, got) in beside_y(expr).await? {
            let got: Vec<String> = got.iter().map(|v| v.to_string()).collect();
            assert_eq!(got, ["[i64:0, i64:7]", "[i64:1, i64:7]"], "{expr} in {mode:?}");
        }
    }
    Ok(())
}

/// An element owed to a collection that fired before its source went
/// bottom still delivers: the bottom stands only where a ride would.
#[tokio::test(flavor = "multi_thread")]
async fn owed_elements_deliver_through_a_bottom_source() -> Result<()> {
    const CODE: &str = r#"{
  let mut t = 0;
  let xs = select t { 0 => [1, 2, 3], _ => never() };
  t <- xs ~ 1;
  let e = array::iter(xs);
  let mut log: Array<i64> = [];
  log <- e ~ array::push(log, e);
  log
}"#;
    for mode in Mode::ALL {
        let got = collect(CODE, crate::TEST_REGISTER, mode, Collect::Settled).await?;
        assert_eq!(
            got.last().map(|v| v.to_string()).as_deref(),
            Some("[i64:1, i64:2, i64:3]"),
            "{mode:?}: {got:?}"
        );
    }
    Ok(())
}
