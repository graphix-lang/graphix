use super::*;

#[test]
fn ticks_tell_their_values_apart() {
    for (range, n) in [((0.0, 2e-6), 10), ((1000.0, 1000.00001), 10), ((0.0, 10.0), 5)] {
        let fmt = TickFormat::new(range, n);
        let step = (range.1 - range.0) / n as f64;
        let labels: Vec<String> =
            (0..=n).map(|k| fmt.format(range.0 + k as f64 * step)).collect();
        let mut unique = labels.clone();
        unique.dedup();
        assert_eq!(unique, labels, "{range:?}");
    }
    let fmt = TickFormat::new((0.0, 5e20), 10);
    assert!(fmt.format(4.5e20).len() <= 8, "{}", fmt.format(4.5e20));
    assert_eq!(TickFormat::new((0.0, 10.0), 10).format(2.0), "2.0");
}

#[test]
fn padding_extreme_values_keeps_an_ordered_bounded_range() {
    let limit = f64::MAX / 4.0;
    for (min, max) in [
        (1e308, 1e308),
        (1e308, f64::MAX),
        (-f64::MAX, -1e308),
        (-1e308, -1e308),
        (-f64::MAX, f64::MAX),
        (0.0, 0.0),
        (f64::NAN, f64::NAN),
        (f64::NEG_INFINITY, f64::INFINITY),
    ] {
        let r = pad_range(min, max);
        assert_eq!(checked_range(r), Some(r), "{min}..{max}: {r:?}");
        assert!(r.0 >= -limit && r.1 <= limit, "{r:?}");
        if min > limit {
            assert!(r.0 > limit / 2.0);
        }
        if max < -limit {
            assert!(r.1 < -limit / 2.0);
        }
    }
}
