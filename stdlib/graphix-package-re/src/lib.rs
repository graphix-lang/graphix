#![doc(
    html_logo_url = "https://graphix-lang.github.io/graphix/graphix-icon.svg",
    html_favicon_url = "https://graphix-lang.github.io/graphix/graphix-icon.svg"
)]
use arcstr::{ArcStr, literal};
use graphix_compiler::errf;
use graphix_derive::builtin;
use graphix_package_core::FastMemo;
use netidx::subscriber::Value;
use netidx_value::ValArray;
use regex::Regex;
use std::{borrow::Cow, cell::RefCell};

static TAG: ArcStr = literal!("ReError");

thread_local! {
    static PATTERNS: RefCell<FastMemo<ArcStr, Regex>> = RefCell::new(FastMemo::new(64));
}

/// Run `f` over the compiled `pat`; an invalid pattern is the `ReError`
/// value.
fn with_regex<T>(pat: &ArcStr, f: impl FnOnce(&Regex) -> T) -> Result<T, Value> {
    PATTERNS.with(|c| {
        c.borrow_mut()
            .with(pat, || Ok(Regex::new(pat)?), f)
            .map_err(|e| errf!(TAG, "{e:#}"))
    })
}

fn strings<'a>(it: impl Iterator<Item = &'a str>) -> ValArray {
    ValArray::from_iter(it.map(|s| Value::String(s.into())))
}

#[builtin(cached)]
fn re_is_match(pat: &ArcStr, s: &str) -> Result<bool, Value> {
    with_regex(pat, |re| re.is_match(s))
}

#[builtin(cached)]
fn re_find(pat: &ArcStr, s: &str) -> Result<ValArray, Value> {
    with_regex(pat, |re| strings(re.find_iter(s).map(|m| m.as_str())))
}

#[builtin(cached)]
fn re_captures(pat: &ArcStr, s: &str) -> Result<ValArray, Value> {
    with_regex(pat, |re| {
        ValArray::from_iter(re.captures_iter(s).map(|c| {
            Value::Array(ValArray::from_iter(c.iter().map(|m| match m {
                None => Value::Null,
                Some(m) => Value::String(m.as_str().into()),
            })))
        }))
    })
}

#[builtin(cached)]
fn re_split(pat: &ArcStr, s: &str) -> Result<ValArray, Value> {
    with_regex(pat, |re| strings(re.split(s)))
}

#[builtin(cached)]
fn re_splitn(pat: &ArcStr, limit: i64, s: &str) -> Result<ValArray, Value> {
    match usize::try_from(limit) {
        Ok(lim) if lim > 0 => with_regex(pat, |re| strings(re.splitn(s, lim))),
        _ => Err(errf!(TAG, "splitn: #limit must be positive, not {limit}")),
    }
}

#[builtin(cached)]
fn re_replace(pat: &ArcStr, rep: &str, s: &ArcStr) -> Result<ArcStr, Value> {
    with_regex(pat, |re| match re.replace_all(s, rep) {
        Cow::Borrowed(_) => s.clone(),
        Cow::Owned(r) => r.into(),
    })
}

#[cfg(test)]
mod test;

graphix_derive::defpackage! {
    builtins => [
        re_is_match,
        re_find,
        re_replace,
        re_captures,
        re_split,
        re_splitn,
    ],
}
