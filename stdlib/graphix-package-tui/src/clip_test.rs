use super::*;

#[test]
fn lines_along_a_constant_coordinate_clip_exactly() {
    let (b, padded) = ([0.0, 10.0], [-10.0, 20.0]);
    for k in 0..100 {
        let lo = -20.0 - 0.3071 * k as f64;
        for j in 0..100 {
            let hi = 25.0 + 0.2903 * j as f64;
            for (a, z, bx, by, expected) in [
                ((lo, 10.0), (hi, 10.0), b, b, [(0.0, 10.0), (10.0, 10.0)]),
                ((10.0, 5.0), (10.0, hi), padded, padded, [(10.0, 5.0), (10.0, 20.0)]),
                ((5.0, lo), (5.0, hi), padded, padded, [(5.0, -10.0), (5.0, 20.0)]),
            ] {
                assert_eq!(clip_line(a, z, bx, by), Some(expected), "{a:?} {z:?}");
            }
        }
    }
}

#[test]
fn huge_segments_clip_to_their_visible_part() {
    for (a, b, expected) in [
        ((-1e300, 1e300), (5.0, 5.0), [(0.0, 10.0), (5.0, 5.0)]),
        ((-1e308, -1e308), (1e308, 1e308), [(0.0, 0.0), (10.0, 10.0)]),
        ((-1e308, 5.0), (1e308, 5.0), [(0.0, 5.0), (10.0, 5.0)]),
        ((5.0, -1e308), (5.0, 1e308), [(5.0, 0.0), (5.0, 10.0)]),
        ((-1e308, -3e307), (1e308, 3e307), [(0.0, 0.0), (10.0, 3.0)]),
        ((-20.0, 8.0), (20.0, 8.0), [(0.0, 8.0), (10.0, 8.0)]),
    ] {
        let forward = clip_line(a, b, [0.0, 10.0], [0.0, 10.0]).unwrap();
        let backward = clip_line(b, a, [0.0, 10.0], [0.0, 10.0]).unwrap();
        for (actual, expected) in forward
            .into_iter()
            .zip(expected)
            .chain(backward.into_iter().zip(expected.into_iter().rev()))
        {
            assert!(
                (actual.0 - expected.0).abs() < 1e-12
                    && (actual.1 - expected.1).abs() < 1e-12,
                "{a:?} {b:?}: {actual:?} != {expected:?}"
            );
        }
    }
}

#[test]
fn asymmetric_segments_keep_their_slope() {
    for scale in [1e16, 1e300] {
        let a = (-scale, -0.7 * scale);
        let b = (3.0 * scale, 2.1 * scale);
        for (a, b, expected) in
            [(a, b, [(0.0, 0.0), (10.0, 7.0)]), (b, a, [(10.0, 7.0), (0.0, 0.0)])]
        {
            let got = clip_line(a, b, [0.0, 10.0], [0.0, 10.0]);
            let got = got.unwrap_or_else(|| panic!("{a:?} -> {b:?} disappeared"));
            for (got, expected) in got.into_iter().zip(expected) {
                assert!(
                    (got.0 - expected.0).abs() < 1e-12
                        && (got.1 - expected.1).abs() < 1e-12,
                    "{got:?} != {expected:?}"
                );
            }
        }
    }
}

#[test]
fn outside_and_nonfinite_segments_are_empty() {
    for (a, b) in [
        ((-10.0, 1.0), (1.0, -10.0)),
        ((0.0, 11.0), (10.0, 11.0)),
        ((f64::NAN, 0.0), (5.0, 5.0)),
        ((0.0, 0.0), (f64::INFINITY, 5.0)),
    ] {
        assert_eq!(clip_line(a, b, [0.0, 10.0], [0.0, 10.0]), None);
    }
    assert_eq!(
        clip_line((5.0, 5.0), (5.0, 5.0), [0.0, 10.0], [0.0, 10.0]),
        Some([(5.0, 5.0); 2])
    );
}
