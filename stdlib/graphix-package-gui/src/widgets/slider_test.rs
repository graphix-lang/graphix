use super::*;

#[test]
fn slider_bounds_keep_endpoints_and_finite_interiors() {
    for (min, max) in
        [(-f64::MAX, f64::MAX), (1e308, f64::MAX), (-f64::MAX, -1e308), (5.0, 5.0)]
    {
        let bounds = Bounds::new(min, max).unwrap();
        assert_eq!(bounds.value(0.0), min);
        assert_eq!(bounds.value(1.0), max);
        for t in [0.0, 0.25, 0.5, 0.75, 1.0] {
            let value = bounds.value(t);
            assert!(value.is_finite() && (min..=max).contains(&value));
            let fraction = bounds.fraction(value);
            assert!(fraction.is_finite());
            if min != max {
                assert!((fraction - t).abs() < 1e-14);
            }
        }
    }
    for (min, max) in
        [(f64::NEG_INFINITY, 1.0), (0.0, f64::INFINITY), (f64::NAN, 1.0), (1.0, 0.0)]
    {
        assert!(Bounds::new(min, max).is_none());
    }
}
