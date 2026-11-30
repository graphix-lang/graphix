use arcstr::ArcStr;
use graphix_compiler::{FAILURE_TARGET, env::Env, errf, typ::FnType};
use netidx_value::{Num, Value};
use rust_decimal::{MathematicalOps, prelude::Signed};
use std::cmp::Ordering;
use triomphe::Arc;

/// Variant tag for the catchable error `math::clamp` returns on an
/// invalid range (`Error<`ClampError(string)>`).
static CLAMP_ERR_TAG: ArcStr = arcstr::literal!("ClampError");

/// A math builtin over f64 arguments: each `$x` read in order, `$body`
/// the result.
macro_rules! f64_fn {
    ($ev:ident, $ty:ident, $name:literal, |$($x:ident),+| $body:expr) => {
        crate::fast_builtin!(pub(crate) $ty, $ev, $name, $ev::fast);

        impl $ev {
            fn fast(args: &[Value]) -> Option<Value> {
                let mut args = args.iter();
                $(let $x = args.next()?.clone().cast_to::<f64>().ok()?;)+
                Some($body)
            }
        }
    };
}

macro_rules! unary_f64 {
    ($ev:ident, $ty:ident, $name:literal, $op:ident) => {
        f64_fn!($ev, $ty, $name, |x| Value::F64(x.$op()));
    };
}

macro_rules! binary_f64 {
    ($ev:ident, $ty:ident, $name:literal, $op:ident) => {
        f64_fn!($ev, $ty, $name, |x, y| Value::F64(x.$op(y)));
    };
}

macro_rules! unary_f64_pred {
    ($ev:ident, $ty:ident, $name:literal, $op:ident) => {
        f64_fn!($ev, $ty, $name, |x| Value::Bool(x.$op()));
    };
}

unary_f64!(MathSinEv, MathSin, "core_math_sin", sin);
unary_f64!(MathCosEv, MathCos, "core_math_cos", cos);
unary_f64!(MathTanEv, MathTan, "core_math_tan", tan);
unary_f64!(MathAsinEv, MathAsin, "core_math_asin", asin);
unary_f64!(MathAcosEv, MathAcos, "core_math_acos", acos);
unary_f64!(MathAtanEv, MathAtan, "core_math_atan", atan);
binary_f64!(MathAtan2Ev, MathAtan2, "core_math_atan2", atan2);

unary_f64!(MathSinhEv, MathSinh, "core_math_sinh", sinh);
unary_f64!(MathCoshEv, MathCosh, "core_math_cosh", cosh);
unary_f64!(MathTanhEv, MathTanh, "core_math_tanh", tanh);
unary_f64!(MathAsinhEv, MathAsinh, "core_math_asinh", asinh);
unary_f64!(MathAcoshEv, MathAcosh, "core_math_acosh", acosh);
unary_f64!(MathAtanhEv, MathAtanh, "core_math_atanh", atanh);

unary_f64!(MathExpEv, MathExp, "core_math_exp", exp);
unary_f64!(MathExp2Ev, MathExp2, "core_math_exp2", exp2);
unary_f64!(MathExpM1Ev, MathExpM1, "core_math_exp_m1", exp_m1);
unary_f64!(MathLnEv, MathLn, "core_math_ln", ln);
unary_f64!(MathLn1pEv, MathLn1p, "core_math_ln_1p", ln_1p);
unary_f64!(MathLog2Ev, MathLog2, "core_math_log2", log2);
unary_f64!(MathLog10Ev, MathLog10, "core_math_log10", log10);
binary_f64!(MathLogEv, MathLog, "core_math_log", log);

unary_f64!(MathSqrtEv, MathSqrt, "core_math_sqrt", sqrt);
unary_f64!(MathCbrtEv, MathCbrt, "core_math_cbrt", cbrt);
binary_f64!(MathHypotEv, MathHypot, "core_math_hypot", hypot);

unary_f64!(MathFloorEv, MathFloor, "core_math_floor", floor);
unary_f64!(MathCeilEv, MathCeil, "core_math_ceil", ceil);
unary_f64!(MathRoundEv, MathRound, "core_math_round", round);
unary_f64!(MathTruncEv, MathTrunc, "core_math_trunc", trunc);
unary_f64!(MathFractEv, MathFract, "core_math_fract", fract);
binary_f64!(MathCopysignEv, MathCopysign, "core_math_copysign", copysign);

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

fn fc_abs(args: &[Value]) -> Option<Value> {
    let [v] = args else { return None };
    Some(by_int!(v, |x| signed x.wrapping_abs(), unsigned *x, _ => match v {
        Value::F32(x) => Value::F32(x.abs()),
        Value::F64(x) => Value::F64(x.abs()),
        Value::Decimal(x) => Value::Decimal(Arc::new(x.abs())),
        _ => return None,
    }))
}

fn fc_signum(args: &[Value]) -> Option<Value> {
    let [v] = args else { return None };
    Some(by_int!(v, |x| signed x.signum(), unsigned (*x).min(1), _ => match v {
        Value::F32(x) => Value::F32(x.signum()),
        Value::F64(x) => Value::F64(x.signum()),
        Value::Decimal(x) => Value::Decimal(Arc::new(x.signum())),
        _ => return None,
    }))
}

crate::fast_builtin!(pub(crate) MathAbs, MathAbsEv, "core_math_abs", fc_abs);
crate::fast_builtin!(pub(crate) MathSignum, MathSignumEv, "core_math_signum", fc_signum);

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

fn fc_pow(args: &[Value]) -> Option<Value> {
    let [x, y] = args else { return None };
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

crate::fast_builtin!(pub(crate) MathPow, MathPowEv, "core_math_pow", fc_pow);

/// The lesser (`keep` = Less) or greater of two numbers of one type; of
/// two floats, the one that is no NaN where one is.
fn extremum(args: &[Value], keep: Ordering) -> Option<Value> {
    Some(match (args, keep) {
        ([Value::F32(x), Value::F32(y)], Ordering::Less) => Value::F32(x.min(*y)),
        ([Value::F32(x), Value::F32(y)], _) => Value::F32(x.max(*y)),
        ([Value::F64(x), Value::F64(y)], Ordering::Less) => Value::F64(x.min(*y)),
        ([Value::F64(x), Value::F64(y)], _) => Value::F64(x.max(*y)),
        ([x, y], keep) if y.partial_cmp(x) == Some(keep) => y.clone(),
        ([x, _], _) => x.clone(),
        _ => return None,
    })
}

fn fc_min(args: &[Value]) -> Option<Value> {
    extremum(args, Ordering::Less)
}

fn fc_max(args: &[Value]) -> Option<Value> {
    extremum(args, Ordering::Greater)
}

crate::fast_builtin!(pub(crate) MathMin, MathMinEv, "core_math_min", fc_min);
crate::fast_builtin!(pub(crate) MathMax, MathMaxEv, "core_math_max", fc_max);

fn fc_clamp(args: &[Value]) -> Option<Value> {
    let [x, lo, hi] = args else { return None };
    // a float's `lo <= hi` is false for a NaN bound too, and `clamp`
    // panics on either
    let valid = match (lo, hi) {
        (Value::F32(lo), Value::F32(hi)) => lo <= hi,
        (Value::F64(lo), Value::F64(hi)) => lo <= hi,
        (lo, hi) => lo <= hi,
    };
    if !valid {
        return Some(errf!(
            CLAMP_ERR_TAG,
            "math::clamp: invalid range lo={lo}, hi={hi} (lo > hi or NaN)"
        ));
    }
    Some(match (x, lo, hi) {
        (Value::F32(x), Value::F32(lo), Value::F32(hi)) => Value::F32(x.clamp(*lo, *hi)),
        (Value::F64(x), Value::F64(lo), Value::F64(hi)) => Value::F64(x.clamp(*lo, *hi)),
        _ if x < lo => lo.clone(),
        _ if x > hi => hi.clone(),
        _ => x.clone(),
    })
}

crate::fast_builtin!(pub(crate) MathClamp, MathClampEv, "core_math_clamp", fc_clamp);

unary_f64_pred!(MathIsNanEv, MathIsNan, "core_math_is_nan", is_nan);
unary_f64_pred!(MathIsFiniteEv, MathIsFinite, "core_math_is_finite", is_finite);
unary_f64_pred!(MathIsInfiniteEv, MathIsInfinite, "core_math_is_infinite", is_infinite);

unary_f64!(MathToDegreesEv, MathToDegrees, "core_math_to_degrees", to_degrees);
unary_f64!(MathToRadiansEv, MathToRadians, "core_math_to_radians", to_radians);

/// `n` as the one numeric type the call's result is: generic code has no
/// literal of its element's type.
fn of_result(env: &Env, typ: &FnType, n: i64) -> Option<Value> {
    let target = typ.rtype.with_deref(|t| t.cloned())?;
    match target.cast_value(env, Value::I64(n)) {
        Value::Error(_) => None,
        v => Some(v),
    }
}

fn fc_zero(env: &Env, typ: &FnType, _: &[Value]) -> Option<Value> {
    of_result(env, typ, 0)
}

fn fc_one(env: &Env, typ: &FnType, _: &[Value]) -> Option<Value> {
    of_result(env, typ, 1)
}

crate::typed_fast_builtin!(pub(crate) MathZero, MathZeroEv, "core_math_zero", fc_zero);
crate::typed_fast_builtin!(pub(crate) MathOne, MathOneEv, "core_math_one", fc_one);
