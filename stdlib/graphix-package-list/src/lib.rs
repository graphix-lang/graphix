#![doc(
    html_logo_url = "https://graphix-lang.github.io/graphix/graphix-icon.svg",
    html_favicon_url = "https://graphix-lang.github.io/graphix/graphix-icon.svg"
)]
use ahash::AHashSet;
use graphix_compiler::{
    node::list::{
        Iter as ListIter, cons as make_cons, cons_all, from_iter as from_iter_back,
        heads, is_list, is_nil, nil as make_nil, split as get_cons,
    },
    rep,
};
use graphix_derive::builtin;
use graphix_package_core::sort_by_key;
use netidx::subscriber::Value;
use netidx_value::ValArray;
use poolshark::local::LPooled;
use std::fmt::Debug;

#[builtin]
fn list_nil(trig: &Value) -> Value {
    let _ = trig;
    make_nil()
}

#[builtin]
fn list_singleton(x: &Value) -> Value {
    make_cons(x.clone(), make_nil())
}

#[builtin]
fn list_head(l: &Value) -> Value {
    match get_cons(l) {
        Some((head, _)) => head.clone(),
        None => Value::Null,
    }
}

#[builtin]
fn list_tail(l: &Value) -> Value {
    match get_cons(l) {
        Some((_, tail)) => tail.clone(),
        None => Value::Null,
    }
}

#[builtin]
fn list_uncons(l: &Value) -> Value {
    match get_cons(l) {
        Some((head, tail)) => rep::tuple([head.clone(), tail.clone()]),
        None => Value::Null,
    }
}

#[builtin]
fn list_is_empty(l: &Value) -> bool {
    is_nil(l)
}

// CR claude for claude: [perf/low] fc_nth and fc_drop clone every tail they pass, an
// atomic refcount increment and decrement per cell, and repeat the same loop. Every
// other walk in this file goes through ListIter, which clones each tail too.
// graphix_types::list::heads walks by reference: nth is heads(&args[0]).nth(n as
// usize).cloned(), drop is a borrowed walk that clones once at the end, and reverse,
// take, to_array_rev, concat, flatten, sort, enumerate, zip and unzip can take
// heads(list).cloned() in place of ListIter::new(list.clone()). Found by reading; not
// run. (collections-str-03)
#[builtin]
fn list_nth(l: &Value, n: i64) -> Value {
    if n < 0 {
        return Value::Null;
    }
    let mut cur = l.clone();
    for _ in 0..n {
        match get_cons(&cur) {
            Some((_, tail)) => cur = tail.clone(),
            None => return Value::Null,
        }
    }
    match get_cons(&cur) {
        Some((head, _)) => head.clone(),
        None => Value::Null,
    }
}

#[builtin]
fn list_reverse(l: &Value) -> Option<Value> {
    if !is_list(l) {
        return None;
    }
    let mut result = make_nil();
    for v in ListIter::new(l.clone()) {
        result = make_cons(v, result);
    }
    Some(result)
}

#[builtin]
fn list_take(l: &Value, n: i64) -> Option<Value> {
    let n = n.max(0) as usize;
    if !is_list(l) {
        return None;
    }
    Some(from_iter_back(ListIter::new(l.clone()).take(n)))
}

#[builtin]
fn list_drop(l: &Value, n: i64) -> Option<Value> {
    let n = n.max(0) as usize;
    if !is_list(l) {
        return None;
    }
    let mut cur = l.clone();
    for _ in 0..n {
        match get_cons(&cur) {
            Some((_, tail)) => cur = tail.clone(),
            None => return Some(make_nil()),
        }
    }
    Some(cur)
}

#[builtin]
fn list_from_array(a: &ValArray) -> Value {
    from_iter_back(a.iter().cloned())
}

/// The lists in order; the last is shared, the others' elements consed
/// onto it from the back, so the cost is the size of all but the last.
#[builtin]
fn list_concat(l: &Value, args: &[Value]) -> Option<Value> {
    if !is_list(l) || !args.iter().all(is_list) {
        return None;
    }
    let mut buf: LPooled<Vec<Value>> = LPooled::take();
    let mut last = l;
    for next in args {
        buf.extend(ListIter::new(last.clone()));
        last = next;
    }
    Some(cons_all(&mut buf, last.clone()))
}

#[builtin]
fn list_flatten(l: &Value) -> Option<Value> {
    if !is_list(l) {
        return None;
    }
    let mut buf: LPooled<Vec<Value>> =
        ListIter::new(l.clone()).flat_map(ListIter::new).collect();
    Some(cons_all(&mut buf, make_nil()))
}

#[builtin(cached, ordered(l))]
fn list_sort(dir: &Value, numeric: bool, l: &Value) -> Option<Value> {
    if !is_list(l) {
        return None;
    }
    let mut sorted = sort_by_key(dir, numeric, ListIter::new(l.clone()), |v| v)?;
    Some(cons_all(&mut sorted, make_nil()))
}

#[builtin(cached, ordered(l))]
fn list_dedup(l: &Value) -> Option<Value> {
    if !is_list(l) {
        return None;
    }
    let mut seen: LPooled<AHashSet<Value>> = LPooled::take();
    let mut kept: LPooled<Vec<Value>> = LPooled::take();
    for v in heads(l) {
        if seen.insert(v.clone()) {
            kept.push(v.clone())
        }
    }
    Some(cons_all(&mut kept, make_nil()))
}

#[builtin]
fn list_enumerate(l: &Value) -> Option<Value> {
    if !is_list(l) {
        return None;
    }
    Some(from_iter_back(
        ListIter::new(l.clone())
            .enumerate()
            .map(|(i, v)| rep::tuple([Value::I64(i as i64), v])),
    ))
}

#[builtin]
fn list_zip(l0: &Value, l1: &Value) -> Option<Value> {
    if !is_list(l0) || !is_list(l1) {
        return None;
    }
    Some(from_iter_back(
        ListIter::new(l0.clone())
            .zip(ListIter::new(l1.clone()))
            .map(|(v0, v1)| rep::tuple([v0, v1])),
    ))
}

#[builtin]
fn list_unzip(l: &Value) -> Option<Value> {
    if !is_list(l) {
        return None;
    }
    let mut t0: LPooled<Vec<Value>> = LPooled::take();
    let mut t1: LPooled<Vec<Value>> = LPooled::take();
    for v in ListIter::new(l.clone()) {
        if let Some([v0, v1]) = rep::tuple_elems(&v) {
            t0.push(v0.clone());
            t1.push(v1.clone());
        }
    }
    let v0 = cons_all(&mut t0, make_nil());
    let v1 = cons_all(&mut t1, make_nil());
    Some(rep::tuple([v0, v1]))
}

/// A list's elements, front to back; the cursor is the rest of the
/// list, so a queued list is never copied.
#[derive(Debug)]
struct ListElems;

impl graphix_package_core::Elements for ListElems {
    const ITER: &str = crate::sig::list_iter::NAME;
    const ITERQ: &str = crate::sig::list_iterq::NAME;
    const ITER_SOURCE: usize = crate::sig::list_iter::index::l;
    const ITERQ_CLOCK: usize = crate::sig::list_iterq::index::clock;
    const ITERQ_SOURCE: usize = crate::sig::list_iterq::index::l;
    type Cursor = Value;

    fn cursor(v: Value) -> Option<Value> {
        (is_list(&v) && !is_nil(&v)).then_some(v)
    }

    fn next(rest: &mut Value) -> Option<Value> {
        let (head, tail) = get_cons(rest).map(|(h, t)| (h.clone(), t.clone()))?;
        *rest = tail;
        Some(head)
    }
}

type ListIterBI = graphix_package_core::Iter<ListElems>;
type ListIterQ = graphix_package_core::IterQ<ListElems>;

graphix_derive::defpackage! {
    builtins => [
        list_concat,
        list_drop,
        list_enumerate,
        list_flatten,
        list_from_array,
        list_head,
        list_is_empty,
        ListIterBI,
        ListIterQ,
        list_nil,
        list_nth,
        list_reverse,
        list_singleton,
        list_sort,
        list_dedup,
        list_tail,
        list_take,
        list_uncons,
        list_unzip,
        list_zip,
    ],
}
