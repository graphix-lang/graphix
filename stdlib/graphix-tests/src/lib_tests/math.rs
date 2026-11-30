use anyhow::Result;
use graphix_package_core::{
    run,
    testing::{FuseExpect, prints, refused},
};
use netidx::subscriber::Value;

const SIN_ZERO: &str = "math::sin(f64:0.0)";
run!(math_sin_zero, SIN_ZERO, |v: Result<&Value>| {
    matches!(v, Ok(Value::F64(f)) if *f == 0.0)
});

const SIN_HALF_PI: &str =
    "math::abs(math::sin(math::pi / f64:2.0) - f64:1.0) < f64:1e-12";
run!(math_sin_half_pi, SIN_HALF_PI, |v: Result<&Value>| {
    matches!(v, Ok(Value::Bool(true)))
});

const COS_ZERO: &str = "math::cos(f64:0.0)";
run!(math_cos_zero, COS_ZERO, |v: Result<&Value>| {
    matches!(v, Ok(Value::F64(f)) if *f == 1.0)
});

// sin(pi) is near zero, not exactly.
const SIN_PI: &str = "math::abs(math::sin(math::pi)) < f64:1e-12";
run!(math_sin_pi, SIN_PI, |v: Result<&Value>| { matches!(v, Ok(Value::Bool(true))) });

const SQRT_FOUR: &str = "math::sqrt(f64:4.0)";
run!(math_sqrt_four, SQRT_FOUR, |v: Result<&Value>| {
    matches!(v, Ok(Value::F64(f)) if *f == 2.0)
});

const POW_2_10: &str = "math::pow(f64:2.0, f64:10.0)";
run!(math_pow_2_10, POW_2_10, |v: Result<&Value>| {
    matches!(v, Ok(Value::F64(f)) if *f == 1024.0)
});

const HYPOT_3_4: &str = "math::hypot(f64:3.0, f64:4.0)";
run!(math_hypot_3_4, HYPOT_3_4, |v: Result<&Value>| {
    matches!(v, Ok(Value::F64(f)) if *f == 5.0)
});

const ROUNDING: &str = "math::floor(f64:1.7) == f64:1.0 \
      && math::ceil(f64:1.2) == f64:2.0 \
      && math::round(f64:0.5) == f64:1.0 \
      && math::trunc(f64:-1.7) == f64:-1.0";
run!(math_rounding, ROUNDING, |v: Result<&Value>| { matches!(v, Ok(Value::Bool(true))) });

const ABS: &str = "math::abs(f64:-3.5) == f64:3.5 && math::abs(f64:2.0) == f64:2.0";
run!(math_abs, ABS, |v: Result<&Value>| { matches!(v, Ok(Value::Bool(true))) });

const LN_E: &str = "math::abs(math::ln(math::e) - f64:1.0) < f64:1e-12";
run!(math_ln_e, LN_E, |v: Result<&Value>| { matches!(v, Ok(Value::Bool(true))) });

const LOGS: &str = "math::log2(f64:8.0) == f64:3.0 \
      && math::abs(math::log(f64:100.0, f64:10.0) - f64:2.0) < f64:1e-12";
run!(math_logs, LOGS, |v: Result<&Value>| { matches!(v, Ok(Value::Bool(true))) });

const ATAN2: &str =
    "math::abs(math::atan2(f64:1.0, f64:1.0) - math::pi / f64:4.0) < f64:1e-12";
run!(math_atan2, ATAN2, |v: Result<&Value>| { matches!(v, Ok(Value::Bool(true))) });

// clamp on an invalid range (lo > hi) returns a catchable `ClampError`.
const CLAMP_INVALID: &str = "is_err(math::clamp(f64:42.0, f64:0.0, f64:-1.0))";
run!(math_clamp_invalid_errors, CLAMP_INVALID, |v: Result<&Value>| {
    matches!(v, Ok(Value::Bool(true)))
}; FuseExpect::Jit);

const CONSTANT_SANITY: &str = "math::tau > math::pi \
      && math::pi > f64:3.14 \
      && math::pi < f64:3.15 \
      && math::e > f64:2.71 \
      && math::e < f64:2.72 \
      && math::sqrt_2 > f64:1.41 \
      && math::sqrt_2 < f64:1.42";
run!(math_constant_sanity, CONSTANT_SANITY, |v: Result<&Value>| {
    matches!(v, Ok(Value::Bool(true)))
});

const PREDICATES: &str = "math::is_nan(math::nan) \
      && !math::is_nan(math::pi) \
      && math::is_infinite(math::infinity) \
      && !math::is_infinite(math::pi) \
      && math::is_finite(math::pi) \
      && !math::is_finite(math::nan) \
      && !math::is_finite(math::infinity)";
run!(math_predicates, PREDICATES, |v: Result<&Value>| {
    matches!(v, Ok(Value::Bool(true)))
});

// clamp on a valid range; `$` unwraps the `[f64, Error]` union.
const CLAMP: &str = "math::clamp(f64:5.0, f64:0.0, f64:10.0)$ == f64:5.0 \
      && math::clamp(f64:-3.0, f64:0.0, f64:10.0)$ == f64:0.0 \
      && math::clamp(f64:42.0, f64:0.0, f64:10.0)$ == f64:10.0";
run!(math_clamp, CLAMP, |v: Result<&Value>| { matches!(v, Ok(Value::Bool(true))) });

const DEG_RAD: &str =
    "math::abs(math::to_degrees(math::to_radians(f64:45.0)) - f64:45.0) < f64:1e-12";
run!(math_deg_rad, DEG_RAD, |v: Result<&Value>| { matches!(v, Ok(Value::Bool(true))) });

// abs, signum, pow, min, max and clamp take any one numeric type and
// answer in it; an integer wraps as its operators do.
run!(
    math_over_one_numeric_type,
    r#"{
  let lo: i8 = i8:-128;
  (
    (math::abs(-3), math::abs(u8:3), math::abs(f32:-1.5), math::abs(decimal:-2.5), math::abs(lo)),
    (math::signum(-7), math::signum(0), math::signum(u16:9), math::signum(-0.0), math::signum(decimal:-2.5)),
    (math::pow(2, 10), math::pow(u8:2, u8:9), math::pow(-3, 3), math::pow(decimal:1.5, decimal:2.0), math::pow(i8:2, i8:7)),
    (math::min(3, -4), math::max(u8:3, u8:9), math::min(math::nan, 1.0), math::max(decimal:1.5, decimal:2.5)),
    (math::clamp(15, 0, 10)$, math::clamp(u8:1, u8:3, u8:5)$, is_err(math::clamp(1, 5, 0)), is_err(math::clamp(1.0, math::nan, 2.0)))
  )
}"#,
    prints(
        "[[i64:3, u8:3, f32:1.5, decimal:2.5, i8:-128], [i64:-1, i64:0, u16:1, f64:-1., decimal:-1.], [i64:1024, u8:0, i64:-27, decimal:2.25, i8:-128], [i64:-4, u8:9, f64:1., decimal:2.5], [i64:10, u8:3, true, true]]"
    )
);

run!(
    math_refuses_two_numeric_types,
    "math::max(1, 2.5)",
    refused("cannot compute with [i64, f64]: both operands must be one numeric type")
);

// An integer has no negative power: nothing, as a division by zero.
run!(
    math_pow_integer_to_a_negative_power_is_bottom,
    "any(math::pow(2, -1), 99)",
    prints("i64:99");
    FuseExpect::None
);

// A function over them is generic in its number, as one over `+` is.
run!(
    math_functions_keep_a_caller_generic,
    r#"{
  let f = |x| math::abs(x) + math::max(x, x);
  (f(-2), f(-2.5), f(u8:3))
}"#,
    prints("[i64:0, f64:0., u8:6]")
);
