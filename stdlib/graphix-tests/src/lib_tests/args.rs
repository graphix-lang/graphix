use super::struct_field;
use anyhow::{Result, bail};
use arcstr::ArcStr;
use graphix_package_core::{ProgramArgs, testing};
use immutable_chunkmap::map::Map as CMap;
use netidx::subscriber::Value;

fn get_command(v: &Value) -> Result<&[Value]> {
    match struct_field(v, "command") {
        Some(Value::Array(a)) => Ok(a),
        other => bail!("expected command array, got {other:?}"),
    }
}

fn get_values(v: &Value) -> Result<&CMap<Value, Value, 32>> {
    match struct_field(v, "values") {
        Some(Value::Map(m)) => Ok(m),
        other => bail!("expected values map, got {other:?}"),
    }
}

fn map_get<'a>(m: &'a CMap<Value, Value, 32>, key: &str) -> Option<&'a Value> {
    m.get(&Value::String(ArcStr::from(key)))
}

const PARSE_DEFAULTS: &str = r#"
args::parse(
    args::command(
        #name: "test",
        [
            args::option(#name: "count", #default: "1"),
            args::flag(#name: "verbose"),
        ]
    )
)
"#;

#[tokio::test(flavor = "current_thread")]
async fn parse_defaults() -> Result<()> {
    let (v, ctx) =
        testing::eval_with_setup(PARSE_DEFAULTS, &crate::TEST_REGISTER, |ctx| {
            ctx.libstate.set(ProgramArgs(vec![ArcStr::from("script.gx")]));
        })
        .await?;
    assert!(!matches!(&v, Value::Error(_)), "unexpected error: {v:?}");
    let cmd = get_command(&v)?;
    assert!(cmd.is_empty(), "expected no subcommand, got {cmd:?}");
    let vals = get_values(&v)?;
    assert_eq!(
        map_get(vals, "count"),
        Some(&Value::String(ArcStr::from("1"))),
        "default not applied"
    );
    assert_eq!(
        map_get(vals, "verbose"),
        Some(&Value::String(ArcStr::from("false"))),
        "flag should default to false"
    );
    ctx.shutdown().await;
    Ok(())
}

const PARSE_FLAGS: &str = r#"
args::parse(
    args::command(
        #name: "test",
        [
            args::flag(#name: "verbose", #short: "v"),
        ]
    )
)
"#;

#[tokio::test(flavor = "current_thread")]
async fn parse_flags() -> Result<()> {
    let (v, ctx) = testing::eval_with_setup(PARSE_FLAGS, &crate::TEST_REGISTER, |ctx| {
        ctx.libstate
            .set(ProgramArgs(vec![ArcStr::from("script.gx"), ArcStr::from("-v")]));
    })
    .await?;
    assert!(!matches!(&v, Value::Error(_)), "unexpected error: {v:?}");
    let vals = get_values(&v)?;
    assert_eq!(
        map_get(vals, "verbose"),
        Some(&Value::String(ArcStr::from("true"))),
        "flag should be true when passed"
    );
    ctx.shutdown().await;
    Ok(())
}

const PARSE_OPTIONS: &str = r#"
args::parse(
    args::command(
        #name: "test",
        [
            args::option(#name: "port", #short: "p", #default: "8080"),
        ]
    )
)
"#;

#[tokio::test(flavor = "current_thread")]
async fn parse_options() -> Result<()> {
    let (v, ctx) =
        testing::eval_with_setup(PARSE_OPTIONS, &crate::TEST_REGISTER, |ctx| {
            ctx.libstate.set(ProgramArgs(vec![
                ArcStr::from("script.gx"),
                ArcStr::from("--port"),
                ArcStr::from("3000"),
            ]));
        })
        .await?;
    assert!(!matches!(&v, Value::Error(_)), "unexpected error: {v:?}");
    let vals = get_values(&v)?;
    assert_eq!(
        map_get(vals, "port"),
        Some(&Value::String(ArcStr::from("3000"))),
        "option value not extracted"
    );
    ctx.shutdown().await;
    Ok(())
}

#[tokio::test(flavor = "current_thread")]
async fn parse_option_default() -> Result<()> {
    let (v, ctx) =
        testing::eval_with_setup(PARSE_OPTIONS, &crate::TEST_REGISTER, |ctx| {
            ctx.libstate.set(ProgramArgs(vec![ArcStr::from("script.gx")]));
        })
        .await?;
    assert!(!matches!(&v, Value::Error(_)), "unexpected error: {v:?}");
    let vals = get_values(&v)?;
    assert_eq!(
        map_get(vals, "port"),
        Some(&Value::String(ArcStr::from("8080"))),
        "default not applied when option omitted"
    );
    ctx.shutdown().await;
    Ok(())
}

const PARSE_SUBCOMMANDS: &str = r#"
args::parse(
    args::command(
        #name: "test",
        #subcommands: [
            args::command(
                #name: "serve",
                [args::option(#name: "port", #default: "8080")]
            )
        ],
        []
    )
)
"#;

#[tokio::test(flavor = "current_thread")]
async fn parse_subcommands() -> Result<()> {
    let (v, ctx) =
        testing::eval_with_setup(PARSE_SUBCOMMANDS, &crate::TEST_REGISTER, |ctx| {
            ctx.libstate.set(ProgramArgs(vec![
                ArcStr::from("script.gx"),
                ArcStr::from("serve"),
                ArcStr::from("--port"),
                ArcStr::from("9090"),
            ]));
        })
        .await?;
    assert!(!matches!(&v, Value::Error(_)), "unexpected error: {v:?}");
    let cmd = get_command(&v)?;
    assert_eq!(cmd, &[Value::String(ArcStr::from("serve"))]);
    let vals = get_values(&v)?;
    assert_eq!(
        map_get(vals, "port"),
        Some(&Value::String(ArcStr::from("9090"))),
        "subcommand option not extracted"
    );
    ctx.shutdown().await;
    Ok(())
}

const PARSE_ERROR: &str = r#"
args::parse(
    args::command(
        #name: "test",
        [
            args::positional(#name: "file", #required: true),
        ]
    )
)
"#;

#[tokio::test(flavor = "current_thread")]
async fn parse_error_missing_required() -> Result<()> {
    let (v, ctx) = testing::eval_with_setup(PARSE_ERROR, &crate::TEST_REGISTER, |ctx| {
        ctx.libstate.set(ProgramArgs(vec![ArcStr::from("script.gx")]));
    })
    .await?;
    assert!(matches!(&v, Value::Error(_)), "expected error, got: {v:?}");
    ctx.shutdown().await;
    Ok(())
}

fn error_tag(v: &Value) -> Option<&str> {
    match v {
        Value::Error(e) => match &**e {
            Value::Array(a) => match a.first() {
                Some(Value::String(tag)) => Some(&**tag),
                _ => None,
            },
            _ => None,
        },
        _ => None,
    }
}

const PARSE_VERSIONED: &str = r#"
args::parse(
    args::command(
        #name: "test",
        #version: "1.2.3",
        [args::flag(#name: "verbose")]
    )
)
"#;

async fn parse_versioned(args: &[&str]) -> Result<Value> {
    let argv: Vec<ArcStr> =
        ["script.gx"].iter().chain(args).map(|a| ArcStr::from(*a)).collect();
    let (v, ctx) =
        testing::eval_with_setup(PARSE_VERSIONED, &crate::TEST_REGISTER, |ctx| {
            ctx.libstate.set(ProgramArgs(argv));
        })
        .await?;
    ctx.shutdown().await;
    Ok(v)
}

#[tokio::test(flavor = "current_thread")]
async fn parse_help_is_arg_help() -> Result<()> {
    for flag in ["--help", "--version"] {
        let v = parse_versioned(&[flag]).await?;
        assert_eq!(error_tag(&v), Some("ArgHelp"), "{flag}: {v:?}");
    }
    Ok(())
}

#[tokio::test(flavor = "current_thread")]
async fn parse_usage_error() -> Result<()> {
    let v = parse_versioned(&["--bogus"]).await?;
    assert_eq!(error_tag(&v), Some("ArgError"), "{v:?}");
    Ok(())
}

/// `spec` is refused before parsing, with an ArgError saying `why`.
async fn spec_refused(spec: &str, why: &str) -> Result<()> {
    let (v, ctx) = testing::eval_with_setup(
        &format!("args::parse({spec})"),
        &crate::TEST_REGISTER,
        |ctx| {
            ctx.libstate.set(ProgramArgs(vec![ArcStr::from("script.gx")]));
        },
    )
    .await?;
    ctx.shutdown().await;
    assert_eq!(error_tag(&v), Some("ArgError"), "{spec}: {v:?}");
    assert!(v.to_string().contains(why), "{spec}: {v}");
    Ok(())
}

#[tokio::test(flavor = "current_thread")]
async fn spec_refusals() -> Result<()> {
    for (spec, why) in [
        (
            r#"args::command(#name: "t", [args::flag(#name: "a", #short: "ab")])"#,
            r#"a: #short \"ab\" is not one character"#,
        ),
        (
            r#"args::command(#name: "t", [args::flag(#name: "a", #short: "x"), args::flag(#name: "b", #short: "x")])"#,
            "b: -x is taken",
        ),
        (
            r#"args::command(#name: "t", [args::flag(#name: "a"), args::option(#name: "a")])"#,
            "a is taken",
        ),
        (
            r#"args::command(#name: "t", [args::flag(#name: "quiet", #short: "h")])"#,
            "quiet: -h is taken",
        ),
        (r#"args::command(#name: "t", [args::flag(#name: "help")])"#, "help is taken"),
        (
            r#"args::command(#name: "t", [args::positional(#name: "x"), args::flag(#name: "x")])"#,
            "x is taken",
        ),
        (
            r#"args::command(#name: "t", [args::positional(#name: "x"), args::positional(#name: "x")])"#,
            "x is taken",
        ),
        (
            r#"args::command(#name: "t", [args::positional(#name: "help")])"#,
            "help is taken",
        ),
        (
            r#"args::command(#name: "t", #version: "1", [args::positional(#name: "version")])"#,
            "version is taken",
        ),
        (
            r#"args::command(#name: "t", [args::flag(#name: "")])"#,
            r#"\"\" is not an argument name"#,
        ),
        (
            r#"args::command(#name: "t", [args::flag(#name: "-x")])"#,
            r#"\"-x\" is not an argument name"#,
        ),
        (
            r#"args::command(#name: "t", [args::positional(#name: "a"), args::positional(#name: "b", #required: true)])"#,
            "b: a required positional follows an optional one",
        ),
        (
            r#"args::command(#name: "t", #subcommands: [args::command(#name: "s", []), args::command(#name: "s", [])], [])"#,
            "subcommand s is named twice",
        ),
        (
            r#"args::command(#name: "t", #subcommands: [args::command(#name: "s", [args::option(#name: "level")])], [args::option(#name: "level")])"#,
            "level is taken by an enclosing command",
        ),
        (
            r#"args::command(#name: "t", #subcommands: [args::command(#name: "help", [])], [])"#,
            "help is clap's own subcommand",
        ),
    ] {
        spec_refused(spec, why).await?;
    }
    Ok(())
}

/// Every spec a call site receives is parsed: here the second, written
/// after the first answered, names a flag the first does not have.
const PARSE_EACH_SPEC: &str = r#"
{
    let mut name = "a";
    let r = args::parse(args::command(#name: "test", [args::flag(#name: name)]));
    name <- uniq(r ~ "b");
    select map::get((r$).values, "b") { null => never(), s => s }
}
"#;

#[tokio::test(flavor = "current_thread")]
async fn parse_each_spec() -> Result<()> {
    let (v, ctx) =
        testing::eval_with_setup(PARSE_EACH_SPEC, &crate::TEST_REGISTER, |ctx| {
            ctx.libstate.set(ProgramArgs(vec![ArcStr::from("script.gx")]));
        })
        .await?;
    ctx.shutdown().await;
    assert_eq!(v, Value::String(ArcStr::from("false")));
    Ok(())
}
