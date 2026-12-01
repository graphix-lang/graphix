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

fn fc_get(args: &[Value]) -> Option<Value> {
    match (&args[0], &args[1]) {
        (Value::Map(m), key) => Some(m.get(key).cloned().unwrap_or(Value::Null)),
        _ => None,
    }
}

graphix_package_core::fast_builtin!(Get, GetEv, "map_get", fc_get; ordered(1..2); check(key_compared));

fn fc_get_or(args: &[Value]) -> Option<Value> {
    match (&args[0], &args[1], &args[2]) {
        (Value::Map(m), key, default) => {
            Some(m.get(key).cloned().unwrap_or_else(|| default.clone()))
        }
        _ => None,
    }
}

graphix_package_core::fast_builtin!(GetOr, GetOrEv, "map_get_or", fc_get_or; ordered(1..2); check(key_compared));

fn fc_insert(args: &[Value]) -> Option<Value> {
    match (&args[0], &args[1], &args[2]) {
        (Value::Map(m), key, value) => {
            Some(Value::Map(m.insert(key.clone(), value.clone()).0))
        }
        _ => None,
    }
}

graphix_package_core::fast_builtin!(Insert, InsertEv, "map_insert", fc_insert; ordered(1..2));

fn fc_remove(args: &[Value]) -> Option<Value> {
    match (&args[0], &args[1]) {
        (Value::Map(m), key) => Some(Value::Map(m.remove(key).0)),
        _ => None,
    }
}

graphix_package_core::fast_builtin!(Remove, RemoveEv, "map_remove", fc_remove; ordered(1..2); check(key_compared));

fn fc_contains_key(args: &[Value]) -> Option<Value> {
    match (&args[0], &args[1]) {
        (Value::Map(m), key) => Some(Value::Bool(m.get(key).is_some())),
        _ => None,
    }
}

graphix_package_core::fast_builtin!(ContainsKey, ContainsKeyEv, "map_contains_key", fc_contains_key; ordered(1..2); check(key_compared));

fn fc_keys(args: &[Value]) -> Option<Value> {
    match &args[0] {
        Value::Map(m) => {
            let keys = m.into_iter().map(|(k, _)| k.clone());
            Some(Value::Array(graphix_compiler::valarray_of(m.len(), keys)))
        }
        _ => None,
    }
}

graphix_package_core::fast_builtin!(Keys, KeysEv, "map_keys", fc_keys);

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
    a.insert_many(b.into_iter().map(|(k, v)| (k.clone(), v.clone())))
}

graphix_derive::defpackage! {
    builtins => [
        map_union,
        Get,
        GetOr,
        Insert,
        Remove,
        ContainsKey,
        Keys,
        Iter,
        IterQ,
    ],
}
