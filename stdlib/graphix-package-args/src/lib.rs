#![doc(
    html_logo_url = "https://graphix-lang.github.io/graphix/graphix-icon.svg",
    html_favicon_url = "https://graphix-lang.github.io/graphix/graphix-icon.svg"
)]
use arcstr::ArcStr;
use clap::error::ErrorKind;
use compact_str::{CompactString, format_compact};
use graphix_compiler::{ExecCtx, effects::Effect, errf, rep};
use graphix_package_core::{CachedArgs, CachedVals, EvalCached, ProgramArgs};
use immutable_chunkmap::map::Map as CMap;
use netidx::subscriber::Value;
use netidx_derive::{FromValue, IntoValue};
use netidx_value::ValArray;
use poolshark::local::LPooled;

const MAX_SUBCOMMAND_DEPTH: usize = 64;

#[derive(FromValue)]
#[value(shape = "graphix_compiler::rep::GraphixShape")]
enum Kind {
    Positional,
    Option,
    Flag,
}

#[derive(FromValue)]
#[value(shape = "graphix_compiler::rep::GraphixShape")]
struct Arg {
    name: ArcStr,
    kind: Kind,
    short: Option<ArcStr>,
    help: Option<ArcStr>,
    default: Option<ArcStr>,
    required: Option<bool>,
}

#[derive(FromValue)]
#[value(shape = "graphix_compiler::rep::GraphixShape")]
struct Command {
    name: ArcStr,
    version: Option<ArcStr>,
    about: Option<ArcStr>,
    args: LPooled<Vec<Arg>>,
    subcommands: LPooled<Vec<Command>>,
}

fn build_clap_arg(spec: &Arg) -> clap::Arg {
    let name_owned: String = spec.name.to_string();
    let mut arg = clap::Arg::new(name_owned.clone());

    if let Some(h) = &spec.help {
        arg = arg.help(h.to_string());
    }

    match spec.kind {
        Kind::Positional => {
            if let Some(true) = spec.required {
                arg = arg.required(true);
            }
        }
        Kind::Option => {
            arg = arg.long(name_owned);
            if let Some(s) = &spec.short {
                if let Some(c) = s.chars().next() {
                    arg = arg.short(c);
                }
            }
            if let Some(true) = spec.required {
                arg = arg.required(true);
            }
        }
        Kind::Flag => {
            arg = arg.long(name_owned).action(clap::ArgAction::SetTrue);
            if let Some(s) = &spec.short {
                if let Some(c) = s.chars().next() {
                    arg = arg.short(c);
                }
            }
        }
    }

    if let Some(d) = &spec.default {
        arg = arg.default_value(d.to_string());
    }

    arg
}

/// What clap would refuse with a panic (debug builds) or take wrongly (a
/// later match unreachable, a value misread): a name empty, starting with
/// `-`, or used twice, whatever the kinds, clap's own help/version
/// included; a short of more than one char or claimed twice; a required
/// positional after an optional one; a subcommand named help or twice.
/// A subcommand may not reuse a name an enclosing command uses: every
/// level's values land in one map (`ParseResult.values`).
fn check_spec(spec: &Command) -> Result<(), CompactString> {
    check_level(spec, &mut LPooled::take())
}

/// `spec`, under enclosing commands whose arg names are `enclosing`.
fn check_level<'a>(
    spec: &'a Command,
    enclosing: &mut LPooled<Vec<&'a str>>,
) -> Result<(), CompactString> {
    let mut names: LPooled<Vec<&str>> = LPooled::take();
    let mut shorts: LPooled<Vec<char>> = LPooled::take();
    names.push("help");
    shorts.push('h');
    if spec.version.is_some() {
        names.push("version");
        shorts.push('V');
    }
    let mut optional_positional = false;
    for a in spec.args.iter() {
        let name = &*a.name;
        if name.is_empty() || name.starts_with('-') {
            return Err(format_compact!("{name:?} is not an argument name"));
        }
        if enclosing.contains(&name) {
            return Err(format_compact!("{name} is taken by an enclosing command"));
        }
        if names.contains(&name) {
            return Err(format_compact!("{name} is taken"));
        }
        names.push(name);
        if let Some(s) = &a.short {
            let mut cs = s.chars();
            let c = match (cs.next(), cs.next()) {
                (Some(c), None) if c != '-' => c,
                _ => {
                    return Err(format_compact!(
                        "{name}: #short {s:?} is not one character"
                    ));
                }
            };
            if shorts.contains(&c) {
                return Err(format_compact!("{name}: -{c} is taken"));
            }
            shorts.push(c);
        }
        if let Kind::Positional = a.kind {
            match a.required {
                Some(true) if optional_positional => {
                    return Err(format_compact!(
                        "{name}: a required positional follows an optional one"
                    ));
                }
                Some(true) => (),
                _ => optional_positional = true,
            }
        }
    }
    let depth = enclosing.len();
    enclosing.extend(spec.args.iter().map(|a| &*a.name));
    for (i, sub) in spec.subcommands.iter().enumerate() {
        if sub.name == "help" {
            return Err(format_compact!("help is clap's own subcommand"));
        }
        if spec.subcommands[..i].iter().any(|s| s.name == sub.name) {
            return Err(format_compact!("subcommand {} is named twice", sub.name));
        }
        check_level(sub, enclosing)?;
    }
    enclosing.truncate(depth);
    Ok(())
}

fn build_clap_command(spec: &Command) -> clap::Command {
    let mut cmd = clap::Command::new(spec.name.to_string());

    if let Some(v) = &spec.version {
        cmd = cmd.version(v.to_string());
    }
    if let Some(a) = &spec.about {
        cmd = cmd.about(a.to_string());
    }

    for arg_spec in spec.args.iter() {
        cmd = cmd.arg(build_clap_arg(arg_spec));
    }

    for sub_spec in spec.subcommands.iter() {
        cmd = cmd.subcommand(build_clap_command(sub_spec));
    }

    cmd
}

fn extract_matches(
    matches: &clap::ArgMatches,
    spec: &Command,
    command_chain: &mut Vec<Value>,
    values: &mut CMap<Value, Value, 32>,
) {
    for arg_spec in spec.args.iter() {
        let name = &arg_spec.name;
        let key = Value::String(name.clone());
        let val = match arg_spec.kind {
            Kind::Flag => {
                let set = matches.get_flag(&**name);
                Value::String(ArcStr::from(if set { "true" } else { "false" }))
            }
            Kind::Positional | Kind::Option => match matches.get_one::<String>(&**name) {
                Some(s) => Value::String(ArcStr::from(s.as_str())),
                None => Value::Null,
            },
        };
        *values = values.insert(key, val).0;
    }

    if let Some((sub_name, sub_matches)) = matches.subcommand() {
        command_chain.push(Value::String(ArcStr::from(sub_name)));
        if let Some(sub_spec) = spec.subcommands.iter().find(|s| &*s.name == sub_name) {
            extract_matches(sub_matches, sub_spec, command_chain, values);
        }
    }
}

fn check_subcommand_depth(root: &Value) -> Result<(), CompactString> {
    let mut stack: LPooled<Vec<(&Value, usize)>> = LPooled::take();
    stack.push((root, 0));
    while let Some((cur, depth)) = stack.pop() {
        if depth > MAX_SUBCOMMAND_DEPTH {
            return Err(format_compact!(
                "subcommands nest deeper than {MAX_SUBCOMMAND_DEPTH} levels"
            ));
        }
        let Some(parts) = rep::read_struct(cur) else { continue };
        for field in parts.elems() {
            if let Some((name, val)) = rep::field(field)
                && &**name == "subcommands"
                && let Some(subs) = rep::array_elems(val)
            {
                let next = depth + 1;
                stack.extend(subs.iter().map(|sub| (sub, next)));
            }
        }
    }
    Ok(())
}

#[derive(Debug, Default)]
struct ParseEv;

graphix_package_core::unit_image_state!(ParseEv);

impl EvalCached for ParseEv {
    const EFFECT: Effect = Effect::Stateless(None);
    const NAME: &str = crate::sig::args_parse::NAME;

    fn eval(&mut self, ctx: &mut ExecCtx<'_>, cached: &CachedVals) -> Option<Value> {
        let spec = cached.value(crate::sig::args_parse::index::cmd)?;
        if let Err(e) = check_subcommand_depth(spec) {
            return Some(errf!("ArgError", "{e}"));
        }
        let spec = match spec.clone().cast_to::<Command>() {
            Ok(spec) => spec,
            Err(e) => return Some(errf!("ArgError", "{e}")),
        };
        if let Err(e) = check_spec(&spec) {
            return Some(errf!("ArgError", "{e}"));
        }
        let cmd = build_clap_command(&spec);

        let pargs = ctx.libstate.get_or_default::<ProgramArgs>();
        // argv[0] is the script filename — clap consumes it as the binary name
        let raw: LPooled<Vec<&str>> = pargs.0.iter().map(|s| s.as_str()).collect();

        let res = match cmd.try_get_matches_from(raw.iter().copied()) {
            Ok(matches) => {
                let mut command_chain: LPooled<Vec<Value>> = LPooled::take();
                let mut values = CMap::new();
                extract_matches(&matches, &spec, &mut command_chain, &mut values);
                #[derive(IntoValue)]
                #[value(shape = "graphix_compiler::rep::GraphixShape")]
                struct Fields {
                    command: ValArray,
                    values: Value,
                }
                let command = ValArray::from_iter_exact(command_chain.drain(..));
                Fields { command, values: Value::Map(values) }.into()
            }
            Err(e) => match e.kind() {
                ErrorKind::DisplayHelp | ErrorKind::DisplayVersion => {
                    errf!("ArgHelp", "{e}")
                }
                _ => errf!("ArgError", "{e}"),
            },
        };
        Some(res)
    }
}

type Parse = CachedArgs<ParseEv>;

graphix_derive::defpackage! {
    builtins => [
        Parse,
    ],
}

#[cfg(test)]
mod test {
    use super::*;
    use arcstr::literal;
    use graphix_package_core::run;

    fn nested_command(depth: usize) -> Value {
        let mk = |subs: ValArray| {
            rep::structure([
                (literal!("about"), Value::Null),
                (literal!("args"), Value::Array(ValArray::from([]))),
                (literal!("name"), Value::String(literal!("c"))),
                (literal!("subcommands"), Value::Array(subs)),
                (literal!("version"), Value::Null),
            ])
        };
        let mut cur = mk(ValArray::from([]));
        for _ in 0..depth {
            cur = mk(ValArray::from([cur]));
        }
        cur
    }

    #[test]
    fn subcommand_depth_bound() {
        assert!(check_subcommand_depth(&nested_command(MAX_SUBCOMMAND_DEPTH)).is_ok());
        assert!(
            check_subcommand_depth(&nested_command(MAX_SUBCOMMAND_DEPTH + 1)).is_err()
        );
        // Deeply nested specs fail cleanly without stack overflow.
        assert!(check_subcommand_depth(&nested_command(10_000)).is_err());
    }

    run!(
        parse_bottoms_when_spec_goes_bottom,
        r#"{
            let n = 0;
            n <- select n { 0 => 1, 1 => 2, _ => never() };
            let c = select n { 0 => args::command(#name: "t", []), _ => never() };
            let r = args::parse(c);
            let hits = 0;
            hits <- (n, is_err(r)) ~ hits + 1;
            select n { 2 => hits, _ => never() }
        }"#,
        graphix_package_core::testing::is(Value::I64(1))
    );
}
