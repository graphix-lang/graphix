use super::*;

fn of<T: FromValue>(v: Value) -> T {
    T::from_value(v).unwrap()
}

#[test]
fn sizes_clamp_to_the_cap() {
    assert_eq!(of::<Dim>(Value::I64(100)), Dim(100));
    assert_eq!(of::<Dim>(Value::I64(-1)), Dim(0));
    assert_eq!(of::<Dim>(Value::I64(1_000_000)), Dim(VISUAL_DIMENSION_CAP as u16));
}

#[test]
fn offsets_reach_u16_max() {
    assert_eq!(of::<Offset>(Value::I64(1500)), Offset(1500));
    assert_eq!(of::<Offset>(Value::I64(-3)), Offset(0));
    assert_eq!(of::<Offset>(Value::I64(1 << 40)), Offset(u16::MAX));
}

#[test]
fn indexes_are_not_negative() {
    assert_eq!(of::<Index>(Value::I64(-1)), Index(0));
    assert_eq!(of::<Index>(Value::I64(7)), Index(7));
}

#[test]
fn percentages_and_bytes_clamp() {
    assert_eq!(of::<Percent>(Value::I64(101)), Percent(100));
    assert_eq!(of::<Percent>(Value::I64(-1)), Percent(0));
    assert_eq!(of::<Byte>(Value::I64(300)), Byte(255));
}

#[test]
fn ratios_clamp_and_nan_is_zero() {
    for (raw, want) in [(0.5, 0.5), (1.5, 1.0), (-0.3, 0.0), (f64::INFINITY, 1.0)] {
        assert_eq!(of::<Ratio>(Value::F64(raw)), Ratio(want));
    }
    assert_eq!(of::<Ratio>(Value::F64(f64::NAN)), Ratio(0.0));
}
