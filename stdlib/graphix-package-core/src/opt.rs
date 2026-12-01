use graphix_compiler::rep;
use graphix_derive::builtin;
use netidx_value::Value;

#[builtin]
pub(crate) fn core_opt_is_some(v: &Value) -> bool {
    !matches!(v, Value::Null)
}

#[builtin]
pub(crate) fn core_opt_is_none(v: &Value) -> bool {
    matches!(v, Value::Null)
}

/// `a`, or `b` when `a` is null: `or` and `or_default` alike.
fn or(a: &Value, b: &Value) -> Value {
    match a {
        Value::Null => b.clone(),
        a => a.clone(),
    }
}

#[builtin]
pub(crate) fn core_opt_or_default(v: &Value, d: &Value) -> Value {
    or(v, d)
}

#[builtin]
pub(crate) fn core_opt_or(a: &Value, b: &Value) -> Value {
    or(a, b)
}

#[builtin]
pub(crate) fn core_opt_and(a: &Value, b: &Value) -> Value {
    match a {
        Value::Null => Value::Null,
        _ => b.clone(),
    }
}

#[builtin]
pub(crate) fn core_opt_xor(a: &Value, b: &Value) -> Value {
    let a_some = !matches!(a, Value::Null);
    let b_some = !matches!(b, Value::Null);
    if a_some && !b_some {
        a.clone()
    } else if !a_some && b_some {
        b.clone()
    } else {
        Value::Null
    }
}

#[builtin]
pub(crate) fn core_opt_zip(a: &Value, b: &Value) -> Value {
    match (a, b) {
        (Value::Null, _) | (_, Value::Null) => Value::Null,
        (a, b) => rep::tuple([a.clone(), b.clone()]),
    }
}

#[builtin]
pub(crate) fn core_opt_unzip(p: &Value) -> Option<Value> {
    match p {
        Value::Null => Some(rep::tuple([Value::Null, Value::Null])),
        p if rep::tuple_elems(p).is_some_and(|e| e.len() == 2) => Some(p.clone()),
        _ => None,
    }
}

#[builtin]
pub(crate) fn core_opt_ok_or(v: &Value, e: &Value) -> Value {
    match v {
        Value::Null => Value::Error(e.clone().into()),
        v => v.clone(),
    }
}
