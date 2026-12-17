#![doc(
    html_logo_url = "https://graphix-lang.github.io/graphix/graphix-icon.svg",
    html_favicon_url = "https://graphix-lang.github.io/graphix/graphix-icon.svg"
)]
use graphix_compiler::{
    env::Env,
    rep,
    typ::{Type, bounds},
};
use graphix_derive::builtin;
use netidx::subscriber::Value;
use netidx_value::{Map, ValArray};
use std::fmt::Debug;

/// A lookup's key is held to the comparison rule against the map's keys,
/// as `m{k}` holds it: a key of a type the map's keys never are finds
/// nothing.
fn key_compared(env: &Env, args: &[Type]) -> anyhow::Result<()> {
    match args {
        [map, key, ..] => bounds::lookup_key_compared(env, map, key),
        _ => Ok(()),
    }
}

#[builtin(ordered(k), check = key_compared)]
fn map_get(m: &Map, k: &Value) -> Value {
    m.get(k).cloned().unwrap_or(Value::Null)
}

#[builtin(ordered(k), check = key_compared)]
fn map_get_or(m: &Map, k: &Value, default: &Value) -> Value {
    m.get(k).cloned().unwrap_or_else(|| default.clone())
}

#[builtin(ordered(k))]
fn map_insert(m: &Map, k: &Value, v: &Value) -> Map {
    m.insert(k.clone(), v.clone()).0
}

#[builtin(ordered(k), check = key_compared)]
fn map_remove(m: &Map, k: &Value) -> Map {
    m.remove(k).0
}

#[builtin(ordered(k), check = key_compared)]
fn map_contains_key(m: &Map, k: &Value) -> bool {
    m.get(k).is_some()
}

#[builtin]
fn map_keys(m: &Map) -> ValArray {
    graphix_compiler::valarray_of(m.len(), m.into_iter().map(|(k, _)| k.clone()))
}

/// A map's `(key, value)` pairs in key order. The cursor copies the pairs
/// when the map arrives and walks them by position: finding the next key
/// by a search would compare keys outside the core-trait hooks, in an
/// order other than the one a user `Ord` built the map in.
#[derive(Debug)]
struct MapElems;

impl graphix_package_core::Elements for MapElems {
    const ITER: &str = crate::sig::map_iter::NAME;
    const ITERQ: &str = crate::sig::map_iterq::NAME;
    const ITER_SOURCE: usize = crate::sig::map_iter::index::m;
    const ITERQ_CLOCK: usize = crate::sig::map_iterq::index::clock;
    const ITERQ_SOURCE: usize = crate::sig::map_iterq::index::m;
    type Cursor = (usize, ValArray);

    fn cursor(v: Value) -> Option<Self::Cursor> {
        match v {
            Value::Map(m) if m.len() > 0 => {
                let pair = |(k, v): (&Value, &Value)| rep::tuple([k.clone(), v.clone()]);
                Some((0, graphix_compiler::valarray_of(m.len(), m.into_iter().map(pair))))
            }
            _ => None,
        }
    }

    fn next((i, pairs): &mut Self::Cursor) -> Option<Value> {
        let pair = pairs.get(*i)?.clone();
        *i += 1;
        Some(pair)
    }
}

type Iter = graphix_package_core::Iter<MapElems>;
type IterQ = graphix_package_core::IterQ<MapElems>;

/// On a key in both, `b`'s value.
#[builtin]
fn map_union(a: &Map, b: &Map) -> Map {
    if graphix_compiler::abstract_value::value_hooks_loaned() {
        b.into_iter().fold(a.clone(), |mut acc, (k, v)| {
            acc.insert_cow(k.clone(), v.clone());
            acc
        })
    } else {
        a.insert_many(b.into_iter().map(|(k, v)| (k.clone(), v.clone())))
    }
}

graphix_derive::defpackage! {
    builtins => [
        map_union,
        map_get,
        map_get_or,
        map_insert,
        map_remove,
        map_contains_key,
        map_keys,
        Iter,
        IterQ,
    ],
}

#[cfg(test)]
mod test;
