use super::*;
use graphix_package_core::{run, testing::prints};

#[test]
fn fires_rejects_negative_and_non_finite_floats() {
    assert_eq!(fires(&Value::F64(-1.0)), None);
    assert_eq!(fires(&Value::F64(f64::NAN)), None);
    assert_eq!(fires(&Value::F64(f64::INFINITY)), None);
    assert_eq!(fires(&Value::F64(f64::NEG_INFINITY)), None);
    assert_eq!(fires(&Value::F32(-0.5)), None);
    assert_eq!(fires(&Value::F32(f32::NAN)), None);
    assert_eq!(fires(&Value::F64(3.0)), Some(Some(3)));
    assert_eq!(fires(&Value::F64(-0.0)), Some(Some(0)));
}

run!(
    timer_rejects_negative_and_nan_float_repeat,
    r#"{
            let a = is_err(sys::time::timer(duration:1.ms, -1.0));
            let b = is_err(sys::time::timer(duration:1.ms, f32:-1.0));
            let c = is_err(sys::time::timer(duration:1.ms, f64:0.0 / 0.0));
            let d = is_err(sys::time::timer(duration:1.ms, decimal:-1.0));
            (a, b, c, d)
        }"#,
    prints("[true, true, true, true]")
);

run!(
    now_bottoms_when_trigger_is_bottom,
    r#"{
            let mut n = 1;
            n <- select n { k if k < 4 => k + 1, _ => never() };
            let t = sys::time::now(10 / (n % 2));
            let mut seen: Array<i64> = [];
            seen <- (n, t) ~ array::push(seen, n);
            select n { 4 => seen, _ => never() }
        }"#,
    prints("[i64:1, i64:3]")
);
