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
mod test {
    graphix_package_core::run!(
        map_union_non_total_ord_does_not_panic,
        r#"{
            type Bad = Abstract<i64>;
            impl Eq for Bad {
                let eq = |a, b| a.0 == b.0
            };
            impl Ord for Bad {
                let cmp = |a, b| select ((a.0 * 2654435761 + b.0 * 40503 + a.0 * b.0 * 977) / 13) % 3 {
                    0 => `Less,
                    1 => `Greater,
                    -1 => `Greater,
                    _ => `Equal
                }
            };
            let i = range(0, 200)$;
            let m = { Bad(100000) => 0 };
            let n = { Bad(100000) => 0 };
            m <- i ~ map::insert(m, Bad(i), i);
            n <- i ~ map::insert(n, Bad(i * 31 + 7), i);
            let done = select i { 199 => true, _ => never() };
            let u = map::union(done ~ m, done ~ n);
            map::len(u) > 0
        }"#,
        graphix_package_core::testing::prints("true")
    );

    graphix_package_core::run!(
        iter_queues_back_to_back_collections_and_clears_on_sleep,
        r#"{
            let m: Map<i64, i64> = { 1 => 10, 2 => 20 };
            m <- once(m) ~ { 3 => 30, 4 => 40, 5 => 50 };
            let active = true;
            let e = select active {
                k@ true => map::iter(any(m, once(k) ~ m)),
                false => never()
            };
            let sum = 0;
            let seen = 0;
            sum <- e ~ sum + e.1;
            seen <- e ~ seen + 1;
            active <- select e { (3, _) => false, _ => never() };
            let resumed = select active { false => true, _ => never() };
            active <- resumed ~ true;
            let tick = resumed ~ 1;
            tick <- select tick { n if n < 4 => n + 1, _ => never() };
            select tick { 4 => (seen, sum), _ => never() }
        }"#,
        graphix_package_core::testing::prints("[i64:3, i64:60]")
    );
}
