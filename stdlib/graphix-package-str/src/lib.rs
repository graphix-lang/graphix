#![doc(
    html_logo_url = "https://graphix-lang.github.io/graphix/graphix-icon.svg",
    html_favicon_url = "https://graphix-lang.github.io/graphix/graphix-icon.svg"
)]
use anyhow::{Context, Result, bail};
use arcstr::{ArcStr, literal};
use compact_str::{CompactString, format_compact};
use escaping::Escape;
use graphix_compiler::{
    env::Env,
    errf,
    expr::{parser::parse_literal_value, split_escaped},
    rep,
    typ::{FnType, TVal, Type},
};
use graphix_derive::{builtin, defpackage};
use graphix_package_core::{ErrorText, FastMemo, cast_target, spread};
use netidx::{path::Path, subscriber::Value};
use netidx_derive::{FromValue, IntoValue};
use netidx_value::{Num, Typ, ValArray};
use poolshark::local::LPooled;
use smallvec::SmallVec;
use std::cell::RefCell;
use triomphe::Arc;

#[derive(Debug, IntoValue)]
#[value(shape = "graphix_compiler::rep::GraphixShape")]
enum StrError {
    StrError(ArcStr),
}

impl StrError {
    fn new(msg: impl Into<ArcStr>) -> Self {
        Self::StrError(msg.into())
    }
}

/// A string, or null for none.
fn some_str(s: Option<&str>) -> Value {
    s.map_or(Value::Null, |s| Value::String(s.into()))
}

/// The pair of strings as a tuple, or null for none.
fn some_pair(p: Option<(&str, &str)>) -> Value {
    match p {
        None => Value::Null,
        Some((a, b)) => rep::tuple([Value::String(a.into()), Value::String(b.into())]),
    }
}

fn strings<'a>(it: impl Iterator<Item = &'a str>) -> ValArray {
    ValArray::from_iter(it.map(|s| Value::String(ArcStr::from(s))))
}

#[builtin]
fn str_starts_with(pfx: &str, s: &str) -> bool {
    s.starts_with(pfx)
}

#[builtin]
fn str_ends_with(sfx: &str, s: &str) -> bool {
    s.ends_with(sfx)
}

#[builtin]
fn str_contains(part: &str, s: &str) -> bool {
    s.contains(part)
}

#[builtin]
fn str_strip_prefix(pfx: &str, s: &str) -> Value {
    some_str(s.strip_prefix(pfx))
}

#[builtin]
fn str_strip_suffix(sfx: &str, s: &str) -> Value {
    some_str(s.strip_suffix(sfx))
}

#[builtin]
fn str_split_once(pat: &str, s: &str) -> Value {
    some_pair(s.split_once(pat))
}

#[builtin]
fn str_rsplit_once(pat: &str, s: &str) -> Value {
    some_pair(s.rsplit_once(pat))
}

#[builtin]
fn str_split(pat: &str, s: &str) -> ValArray {
    strings(s.split(pat))
}

#[builtin]
fn str_rsplit(pat: &str, s: &str) -> ValArray {
    strings(s.rsplit(pat))
}

#[builtin]
fn str_trim(s: &str) -> ArcStr {
    s.trim().into()
}

#[builtin]
fn str_trim_start(s: &str) -> ArcStr {
    s.trim_start().into()
}

#[builtin]
fn str_trim_end(s: &str) -> ArcStr {
    s.trim_end().into()
}

#[builtin]
fn str_to_lower(s: &str) -> ArcStr {
    s.to_lowercase().into()
}

#[builtin]
fn str_to_upper(s: &str) -> ArcStr {
    s.to_uppercase().into()
}

#[builtin]
fn str_replace(pat: &str, rep: &str, s: &str) -> ArcStr {
    s.replace(pat, rep).into()
}

#[builtin]
fn str_dirname(path: &str) -> Value {
    match Path::dirname(path) {
        // only an absolute path one level below the root has it as parent
        None if path.starts_with('/') && path.len() > 1 => Value::String(literal!("/")),
        None => Value::Null,
        Some(dn) => Value::String(dn.into()),
    }
}

#[builtin]
fn str_basename(path: &str) -> Value {
    some_str(Path::basename(path))
}

#[builtin]
fn str_row_col(path: &str) -> Value {
    let row_col = || {
        let col = Path::basename(path)?;
        let row = Path::basename(Path::dirname(path)?)?;
        Some((row, col))
    };
    some_pair(row_col())
}

/// `f` over each string of `parts`, a collection's strings in its order;
/// `None` where a part holds anything else.
fn each_part(parts: &[Value], mut f: impl FnMut(&str)) -> Option<()> {
    for p in spread(parts) {
        match p {
            Value::String(c) => f(c),
            _ => return None,
        }
    }
    Some(())
}

#[builtin]
fn str_join(sep: &str, args: &[Value]) -> Option<Value> {
    if args.is_empty() {
        return None;
    }
    let mut buf: LPooled<String> = LPooled::take();
    let mut first = true;
    each_part(args, |c| {
        if !first {
            buf.push_str(sep);
        }
        first = false;
        buf.push_str(c);
    })?;
    Some(Value::String(ArcStr::from(buf.as_str())))
}

#[builtin]
fn str_concat(args: &[Value]) -> Option<Value> {
    let mut buf: LPooled<String> = LPooled::take();
    each_part(args, |c| buf.push_str(c))?;
    Some(Value::String(ArcStr::from(buf.as_str())))
}

/// The one char a string holds.
fn one_char(s: &str) -> Option<char> {
    let mut cs = s.chars();
    match (cs.next(), cs.next()) {
        (Some(c), None) => Some(c),
        _ => None,
    }
}

fn build_escape(esc: Value) -> Result<Escape> {
    fn escape_non_printing(c: char) -> bool {
        c.is_control()
    }
    #[derive(FromValue)]
    #[value(shape = "graphix_compiler::rep::GraphixShape")]
    struct Fields {
        escape: ArcStr,
        escape_char: ArcStr,
        tr: SmallVec<[Value; 8]>,
    }
    let Fields { escape, escape_char, tr } = esc.cast_to().context("parse escape")?;
    let Some(escape_char) = one_char(&escape_char) else {
        bail!("expected a single escape char")
    };
    let to_escape = escape.chars().collect::<SmallVec<[char; 32]>>();
    let tr = tr
        .iter()
        .map(|kv| match rep::read_tuple(kv).map(rep::Parts::elems) {
            Some([Value::String(k), Value::String(v)]) => match one_char(k) {
                Some(c) => Ok((c, v.as_str())),
                None => bail!("escape: tr key {k} is invalid, expected 1 character"),
            },
            _ => bail!("escape: tr entry {kv} is not a pair of strings"),
        })
        .collect::<Result<SmallVec<[_; 8]>>>()?;
    Escape::new(escape_char, &to_escape, &tr, Some(escape_non_printing))
}

thread_local! {
    static ESCAPES: RefCell<FastMemo<Value, Escape>> = RefCell::new(FastMemo::new(16));
}

/// Run `f` over the escape table `esc` configures; an invalid
/// configuration is the `StrError` value.
fn with_escape<T>(esc: &Value, f: impl FnOnce(&Escape) -> T) -> Result<T, StrError> {
    ESCAPES.with(|c| {
        c.borrow_mut().with(esc, || build_escape(esc.clone()), f).map_err(|e| {
            StrError::new(format_compact!("escape: invalid argument {e:#}").as_str())
        })
    })
}

#[builtin]
fn str_escape(esc: &Value, s: &str) -> Result<ArcStr, StrError> {
    with_escape(esc, |esc| ArcStr::from(esc.escape(s)))
}

#[builtin]
fn str_unescape(esc: &Value, s: &str) -> Result<ArcStr, StrError> {
    with_escape(esc, |esc| ArcStr::from(esc.unescape(s)))
}

/// What `parts` gives for a positive `n`, or the error.
fn at_most<'a, I: Iterator<Item = &'a str>>(
    n: i64,
    parts: impl FnOnce(usize) -> I,
) -> Result<ValArray, StrError> {
    match n > 0 {
        true => Ok(strings(parts(n as usize))),
        false => Err(StrError::new(format_compact!("#n must be > 0, got {n}").as_str())),
    }
}

#[builtin]
fn str_splitn(pat: &str, n: i64, s: &str) -> Result<ValArray, StrError> {
    at_most(n, |n| s.splitn(n, pat))
}

#[builtin]
fn str_rsplitn(pat: &str, n: i64, s: &str) -> Result<ValArray, StrError> {
    at_most(n, |n| s.rsplitn(n, pat))
}

/// `s` split into at most `n` parts at `sep` where `esc` does not escape
/// it. Each is one char and not the other: an escape that is the
/// separator would escape every separator.
fn split_esc(n: usize, esc: &str, sep: &str, s: &str) -> Result<ValArray, StrError> {
    let Some(esc) = one_char(esc) else {
        return Err(StrError::new(literal!("invalid escape char")));
    };
    let Some(sep) = one_char(sep) else {
        return Err(StrError::new(literal!("invalid separator")));
    };
    match esc == sep {
        true => Err(StrError::new(literal!("escape and separator must differ"))),
        false => Ok(strings(split_escaped(s, esc, sep, n))),
    }
}

#[builtin]
fn str_split_escaped(esc: &str, sep: &str, s: &str) -> Result<ValArray, StrError> {
    split_esc(usize::MAX, esc, sep, s)
}

#[builtin]
fn str_splitn_escaped(
    n: i64,
    esc: &str,
    sep: &str,
    s: &str,
) -> Result<ValArray, StrError> {
    match n > 0 {
        true => split_esc(n as usize, esc, sep, s),
        false => Err(StrError::new(format_compact!("#n must be > 0, got {n}").as_str())),
    }
}

/// The most text sprintf writes, as much as `buffer::encode` pads: a
/// width or precision from data allocates no further.
const MAX_SPRINTF: usize = 64 * 1024 * 1024;

/// A writer that refuses to grow past [`MAX_SPRINTF`].
struct Capped<'a> {
    buf: &'a mut String,
    over: bool,
}

impl std::fmt::Write for Capped<'_> {
    fn write_str(&mut self, s: &str) -> std::fmt::Result {
        if self.buf.len() + s.len() > MAX_SPRINTF {
            self.over = true;
            return Err(std::fmt::Error);
        }
        self.buf.push_str(s);
        Ok(())
    }
}

#[builtin(typed)]
fn str_sprintf(
    env: &Env,
    _ft: &FnType,
    fmt: &str,
    args: &[Value],
) -> Result<ArcStr, StrError> {
    let composite = |v: &Value| {
        matches!(
            v,
            Value::Array(_) | Value::Map(_) | Value::Abstract(_) | Value::Error(_)
        )
    };
    let mut printed: LPooled<Vec<Value>> = LPooled::take();
    if args.iter().any(composite) {
        printed.extend(args.iter().map(|v| match v {
            v if composite(v) => {
                let v = TVal { env, typ: &Type::Any, v };
                Value::String(format_compact!("{v}").as_str().into())
            }
            v => v.clone(),
        }));
    }
    let args = if printed.is_empty() { args } else { &printed[..] };
    let mut buf: LPooled<String> = LPooled::take();
    let mut out = Capped { buf: &mut buf, over: false };
    match netidx_value::printf(&mut out, fmt, args) {
        Ok(_) => Ok(ArcStr::from(buf.as_str())),
        Err(_) if out.over => Err(StrError::new(
            format_compact!("the result exceeds the {MAX_SPRINTF} byte limit").as_str(),
        )),
        Err(e) => Err(StrError::new(format_compact!("{e}").as_str())),
    }
}

#[builtin]
fn str_len(s: &str) -> i64 {
    s.len() as i64
}

#[builtin]
fn str_char_len(s: &str) -> i64 {
    s.chars().count() as i64
}

#[builtin]
fn str_sub(start: i64, len: i64, s: &ArcStr) -> Result<ArcStr, StrError> {
    if start < 0 || len < 0 {
        let (arg, n) = if start < 0 { ("#start", start) } else { ("#len", len) };
        return Err(StrError::new(
            format_compact!("{arg} must be non negative, got {n}").as_str(),
        ));
    }
    // the byte bounds of chars [start, start + len), cut at the end
    let a = s.char_indices().nth(start as usize).map_or(s.len(), |(i, _)| i);
    let b = s[a..].char_indices().nth(len as usize).map_or(s.len(), |(i, _)| a + i);
    Ok(match (a, b) {
        (0, b) if b == s.len() => s.clone(),
        (a, b) => ArcStr::from(&s[a..b]),
    })
}

/// Nothing, logged: `name`'s result is larger than can be allocated.
fn too_large(name: &str) -> Option<Value> {
    log::error!(
        target: graphix_compiler::FAILURE_TARGET,
        "{name}: the result is too large to allocate"
    );
    None
}

#[builtin]
fn str_repeat(s: &str, n: i64) -> Option<Value> {
    match ArcStr::try_repeat(s, usize::try_from(n).unwrap_or(0)) {
        Some(s) => Some(Value::String(s)),
        None => too_large("str::repeat"),
    }
}

/// `s` made `width` characters long by `fill`, repeated before it
/// (`start`) or after it; `s` itself where it is that long already or
/// `fill` is empty.
fn pad(name: &str, fill: &str, s: &ArcStr, width: i64, start: bool) -> Option<Value> {
    let missing = usize::try_from(width).unwrap_or(0).saturating_sub(s.chars().count());
    if missing == 0 || fill.is_empty() {
        return Some(Value::String(s.clone()));
    }
    let chars = fill.chars().count();
    let rest: usize = fill.chars().take(missing % chars).map(char::len_utf8).sum();
    let bytes = (missing / chars)
        .checked_mul(fill.len())
        .and_then(|n| n.checked_add(rest + s.len()));
    let mut out: LPooled<String> = LPooled::take();
    if bytes.is_none_or(|n| out.try_reserve(n).is_err()) {
        return too_large(name);
    }
    if !start {
        out.push_str(s)
    }
    out.extend(fill.chars().cycle().take(missing));
    if start {
        out.push_str(s)
    }
    Some(Value::String(ArcStr::from(out.as_str())))
}

#[builtin]
fn str_pad_start(fill: &str, s: &ArcStr, width: i64) -> Option<Value> {
    pad("str::pad_start", fill, s, width, true)
}

#[builtin]
fn str_pad_end(fill: &str, s: &ArcStr, width: i64) -> Option<Value> {
    pad("str::pad_end", fill, s, width, false)
}

#[builtin]
fn str_find(pat: &str, s: &str) -> Value {
    match s.find(pat) {
        None => Value::Null,
        Some(at) => Value::I64(s[..at].chars().count() as i64),
    }
}

fn exact_number(s: &str, f: f64) -> Value {
    let trimmed = s.trim();
    let clean: CompactString;
    let text = match trimmed.contains('_') {
        true => {
            clean = trimmed.chars().filter(|&c| c != '_').collect();
            clean.as_str()
        }
        false => trimmed,
    };
    let reads_back = |n: Num| {
        Num::parse(&format_compact!("{f}")).is_some_and(|back| back.cmp(&n).is_eq())
    };
    match Num::parse(text) {
        Some(Num::Int(n)) => {
            if let Ok(i) = i64::try_from(n) {
                Value::I64(i)
            } else if let Ok(u) = u64::try_from(n) {
                Value::U64(u)
            } else if let Some(Num::Dec(d)) = Num::parse(&format_compact!("{text}.0"))
                && !reads_back(Num::Dec(d))
            {
                Value::Decimal(Arc::new(d))
            } else {
                Value::F64(f)
            }
        }
        Some(Num::Dec(d)) if !reads_back(Num::Dec(d)) => Value::Decimal(Arc::new(d)),
        _ => Value::F64(f),
    }
}

#[builtin(typed, cached)]
fn str_parse(env: &Env, ft: &FnType, s: &ArcStr) -> Option<Value> {
    static TAG: ArcStr = literal!("ParseError");
    // every failure is the declared ParseError
    let Some(typ) = cast_target(&ft.rtype) else {
        return Some(errf!(TAG, "parse requires a concrete type annotation"));
    };
    // a string prints as its text, and a number as text the cast reads
    let parsed = match &typ {
        Type::Primitive(p) if *p == Typ::String => return Some(Value::String(s.clone())),
        Type::Primitive(p) if !p.is_empty() && p.iter().all(|t| t.is_number()) => None,
        _ => parse_literal_value(s).map(|v| match v {
            Value::F64(f) if !s.contains(':') && typ.holds_exact_number(env) => {
                exact_number(s, f)
            }
            v => v,
        }),
    };
    Some(match parsed {
        Some(v) => match typ.cast_marked_value(env, v) {
            Value::Error(e) => errf!(TAG, "{}", ErrorText(&e)),
            v => v,
        },
        None => match typ.cast_value(env, Value::String(s.clone())) {
            Value::Error(_) => errf!(TAG, "cannot parse {s:?} as {typ}"),
            v => v,
        },
    })
}

defpackage! {
    builtins => [
        str_starts_with,
        str_ends_with,
        str_contains,
        str_strip_prefix,
        str_strip_suffix,
        str_trim,
        str_trim_start,
        str_trim_end,
        str_replace,
        str_dirname,
        str_basename,
        str_row_col,
        str_join,
        str_concat,
        str_escape,
        str_unescape,
        str_split,
        str_rsplit,
        str_splitn,
        str_rsplitn,
        str_split_once,
        str_rsplit_once,
        str_split_escaped,
        str_splitn_escaped,
        str_to_lower,
        str_to_upper,
        str_sprintf,
        str_len,
        str_char_len,
        str_sub,
        str_repeat,
        str_pad_start,
        str_pad_end,
        str_find,
        str_parse,
    ],
}

#[cfg(test)]
mod test {
    use graphix_package_core::{run, testing::prints};

    run!(
        parse_union_exact_numbers,
        r#"{
            let x: [decimal, null] = decimal:12345678901234567890.123456789;
            let s = "[x]";
            let back: Result<[decimal, null], `ParseError(string)> = str::parse(s);
            let u: [u64, null] = u64:18446744073709551615;
            let backu: Result<[u64, null], `ParseError(string)> = str::parse("[u]");
            let backs: Result<[decimal, string], `ParseError(string)> = str::parse(s);
            let bare: Result<decimal, `ParseError(string)> = str::parse(s);
            (back$, backu$, backs$, bare$)
        }"#,
        prints(
            "[decimal:12345678901234567890.123456789, u64:18446744073709551615, decimal:12345678901234567890.123456789, decimal:12345678901234567890.123456789]"
        )
    );

    run!(
        parse_unmarked_array_in_union,
        r#"{
            let x: [Array<i64>, (i64, i64)] = [1, 2];
            let y: [Array<i64>, (i64, i64)] = str::parse("[x]")$;
            let t: [Array<i64>, (i64, i64)] = str::parse("(1, 2)")$;
            let x4: [Array<Array<[string, i64]>>, {x: i64}] = [["x", 1]];
            let y4: [Array<Array<[string, i64]>>, {x: i64}] = str::parse("[x4]")$;
            let lone: (i64, i64) = str::parse("\[1, 2\]")$;
            (x == y, t == (1, 2), x4 == y4, lone == (1, 2))
        }"#,
        prints("[true, true, true, true]")
    );
}
