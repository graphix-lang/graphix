use arcstr::ArcStr;
use compact_str::format_compact;
use graphix_compiler::{FAILURE_TARGET, env::Env, typ::FnType};
use graphix_derive::builtin;
use netidx_derive::IntoValue;
use netidx_value::{Num, Value};
use rust_decimal::{MathematicalOps, prelude::Signed};
use std::cmp::Ordering;
use triomphe::Arc;

#[derive(Debug, IntoValue)]
#[value(shape = "graphix_compiler::rep::GraphixShape")]
pub(crate) enum ClampError {
    ClampError(ArcStr),
}

#[builtin]
pub(crate) fn core_math_sin(x: f64) -> f64 {
    x.sin()
}

#[builtin]
pub(crate) fn core_math_cos(x: f64) -> f64 {
    x.cos()
}

#[builtin]
pub(crate) fn core_math_tan(x: f64) -> f64 {
    x.tan()
}

#[builtin]
pub(crate) fn core_math_asin(x: f64) -> f64 {
    x.asin()
}

#[builtin]
pub(crate) fn core_math_acos(x: f64) -> f64 {
    x.acos()
}

#[builtin]
pub(crate) fn core_math_atan(x: f64) -> f64 {
    x.atan()
}

#[builtin]
pub(crate) fn core_math_sinh(x: f64) -> f64 {
    x.sinh()
}

#[builtin]
pub(crate) fn core_math_cosh(x: f64) -> f64 {
    x.cosh()
}

#[builtin]
pub(crate) fn core_math_tanh(x: f64) -> f64 {
    x.tanh()
}

#[builtin]
pub(crate) fn core_math_asinh(x: f64) -> f64 {
    x.asinh()
}

#[builtin]
pub(crate) fn core_math_acosh(x: f64) -> f64 {
    x.acosh()
}

#[builtin]
pub(crate) fn core_math_atanh(x: f64) -> f64 {
    x.atanh()
}

#[builtin]
pub(crate) fn core_math_exp(x: f64) -> f64 {
    x.exp()
}

#[builtin]
pub(crate) fn core_math_exp2(x: f64) -> f64 {
    x.exp2()
}

#[builtin]
pub(crate) fn core_math_exp_m1(x: f64) -> f64 {
    x.exp_m1()
}

#[builtin]
pub(crate) fn core_math_ln(x: f64) -> f64 {
    x.ln()
}

#[builtin]
pub(crate) fn core_math_ln_1p(x: f64) -> f64 {
    x.ln_1p()
}

#[builtin]
pub(crate) fn core_math_log2(x: f64) -> f64 {
    x.log2()
}

#[builtin]
pub(crate) fn core_math_log10(x: f64) -> f64 {
    x.log10()
}

#[builtin]
pub(crate) fn core_math_sqrt(x: f64) -> f64 {
    x.sqrt()
}

#[builtin]
pub(crate) fn core_math_cbrt(x: f64) -> f64 {
    x.cbrt()
}

#[builtin]
pub(crate) fn core_math_floor(x: f64) -> f64 {
    x.floor()
}

#[builtin]
pub(crate) fn core_math_ceil(x: f64) -> f64 {
    x.ceil()
}

#[builtin]
pub(crate) fn core_math_round(x: f64) -> f64 {
    x.round()
}

#[builtin]
pub(crate) fn core_math_trunc(x: f64) -> f64 {
    x.trunc()
}

#[builtin]
pub(crate) fn core_math_fract(x: f64) -> f64 {
    x.fract()
}

#[builtin]
pub(crate) fn core_math_to_degrees(x: f64) -> f64 {
    x.to_degrees()
}

#[builtin]
pub(crate) fn core_math_to_radians(x: f64) -> f64 {
    x.to_radians()
}

#[builtin]
pub(crate) fn core_math_is_nan(x: f64) -> bool {
    x.is_nan()
}

#[builtin]
pub(crate) fn core_math_is_finite(x: f64) -> bool {
    x.is_finite()
}

#[builtin]
pub(crate) fn core_math_is_infinite(x: f64) -> bool {
    x.is_infinite()
}

#[builtin]
pub(crate) fn core_math_atan2(y: f64, x: f64) -> f64 {
    y.atan2(x)
}

#[builtin]
pub(crate) fn core_math_log(x: f64, base: f64) -> f64 {
    x.log(base)
}

#[builtin]
pub(crate) fn core_math_hypot(x: f64, y: f64) -> f64 {
    x.hypot(y)
}

#[builtin]
pub(crate) fn core_math_copysign(x: f64, y: f64) -> f64 {
    x.copysign(y)
}

// IEEE-754 NaN semantics: the non-NaN operand is returned.
/// `$v` where it is an integer, its payload `$x` in `$s` (signed) or
/// `$u` (unsigned), rebuilt as the variant it came in; `$other` where it
/// is none.
macro_rules! by_int {
    ($v:expr, |$x:ident| signed $s:expr, unsigned $u:expr, _ => $other:expr) => {
        by_int!(@ $v, $x, [I8 I16 I32 Z32 I64 Z64] $s, [U8 U16 U32 V32 U64 V64] $u, $other)
    };
    (@ $v:expr, $x:ident, [$($sv:ident)+] $s:expr, [$($uv:ident)+] $u:expr, $other:expr) => {
        match $v {
            $(Value::$sv($x) => Value::$sv($s),)+
            $(Value::$uv($x) => Value::$uv($u),)+
            _ => $other,
        }
    };
}

#[builtin]
pub(crate) fn core_math_abs(x: &Value) -> Option<Value> {
    Some(by_int!(x, |n| signed n.wrapping_abs(), unsigned *n, _ => match x {
        Value::F32(x) => Value::F32(x.abs()),
        Value::F64(x) => Value::F64(x.abs()),
        Value::Decimal(x) => Value::Decimal(Arc::new(x.abs())),
        _ => return None,
    }))
}

#[builtin]
pub(crate) fn core_math_signum(x: &Value) -> Option<Value> {
    Some(by_int!(x, |n| signed n.signum(), unsigned (*n).min(1), _ => match x {
        Value::F32(x) => Value::F32(x.signum()),
        Value::F64(x) => Value::F64(x.signum()),
        Value::Decimal(x) => Value::Decimal(Arc::new(x.signum())),
        _ => return None,
    }))
}

/// `base` to the `exp`, wrapping as `*` does. The product is taken in 64
/// bits, whose low bits are any narrower width's own wrapped product.
fn wrapping_pow(mut base: u64, mut exp: u64) -> u64 {
    let mut acc: u64 = 1;
    while exp > 0 {
        if exp & 1 == 1 {
            acc = acc.wrapping_mul(base)
        }
        base = base.wrapping_mul(base);
        exp >>= 1;
    }
    acc
}

#[builtin]
pub(crate) fn core_math_pow(x: &Value, y: &Value) -> Option<Value> {
    let failed = |why: &str| {
        log::error!(target: FAILURE_TARGET, "math::pow: {why}");
        None
    };
    Some(match (x, y) {
        (Value::F32(x), Value::F32(y)) => Value::F32(x.powf(*y)),
        (Value::F64(x), Value::F64(y)) => Value::F64(x.powf(*y)),
        (Value::Decimal(x), Value::Decimal(y)) => match x.checked_powd(**y) {
            Some(d) => Value::Decimal(Arc::new(d)),
            None => return failed("a decimal out of range"),
        },
        (x, y) => {
            let Num::Int(exp) = Num::of(y)? else { return None };
            let Ok(exp) = u64::try_from(exp) else {
                return failed("an integer to a negative power");
            };
            by_int!(
                x,
                |b| signed wrapping_pow(*b as u64, exp) as _,
                unsigned wrapping_pow(*b as u64, exp) as _,
                _ => return None
            )
        }
    })
}

/// The lesser (`keep` = Less) or greater of two numbers of one type; of
/// two floats, the one that is no NaN where one is.
fn extremum(x: &Value, y: &Value, keep: Ordering) -> Value {
    match (x, y, keep) {
        (Value::F32(x), Value::F32(y), Ordering::Less) => Value::F32(x.min(*y)),
        (Value::F32(x), Value::F32(y), _) => Value::F32(x.max(*y)),
        (Value::F64(x), Value::F64(y), Ordering::Less) => Value::F64(x.min(*y)),
        (Value::F64(x), Value::F64(y), _) => Value::F64(x.max(*y)),
        (x, y, keep) if y.partial_cmp(x) == Some(keep) => y.clone(),
        (x, _, _) => x.clone(),
    }
}

#[builtin]
pub(crate) fn core_math_min(x: &Value, y: &Value) -> Value {
    extremum(x, y, Ordering::Less)
}

#[builtin]
pub(crate) fn core_math_max(x: &Value, y: &Value) -> Value {
    extremum(x, y, Ordering::Greater)
}

#[builtin]
pub(crate) fn core_math_clamp(
    x: &Value,
    lo: &Value,
    hi: &Value,
) -> Result<Value, ClampError> {
    // a float's `lo <= hi` is false for a NaN bound too, and `clamp`
    // panics on either
    let valid = match (lo, hi) {
        (Value::F32(lo), Value::F32(hi)) => lo <= hi,
        (Value::F64(lo), Value::F64(hi)) => lo <= hi,
        (lo, hi) => lo <= hi,
    };
    if !valid {
        return Err(ClampError::ClampError(
            format_compact!(
                "math::clamp: invalid range lo={lo}, hi={hi} (lo > hi or NaN)"
            )
            .as_str()
            .into(),
        ));
    }
    Ok(match (x, lo, hi) {
        (Value::F32(x), Value::F32(lo), Value::F32(hi)) => Value::F32(x.clamp(*lo, *hi)),
        (Value::F64(x), Value::F64(lo), Value::F64(hi)) => Value::F64(x.clamp(*lo, *hi)),
        _ if x < lo => lo.clone(),
        _ if x > hi => hi.clone(),
        _ => x.clone(),
    })
}

/// `n` as the one numeric type the call's result is: generic code has no
/// literal of its element's type.
fn of_result(env: &Env, typ: &FnType, n: i64) -> Option<Value> {
    let target = typ.rtype.with_deref(|t| t.cloned())?;
    match target.cast_value(env, Value::I64(n)) {
        Value::Error(_) => None,
        v => Some(v),
    }
}

#[builtin(typed)]
pub(crate) fn core_math_zero(env: &Env, typ: &FnType) -> Option<Value> {
    of_result(env, typ, 0)
}

#[builtin(typed)]
pub(crate) fn core_math_one(env: &Env, typ: &FnType) -> Option<Value> {
    of_result(env, typ, 1)
}
