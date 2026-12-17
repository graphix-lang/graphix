use super::*;

const V: View = View { x: (0.0, 10.0), y: (0.0, 10.0) };

#[test]
fn a_line_through_the_view_is_cut_at_its_edges() {
    let runs = clip_polyline(&[(-10.0, 5.0), (20.0, 5.0)], V);
    assert_eq!(runs.len(), 1);
    assert_eq!(&runs[0][..], &[(0.0, 5.0), (10.0, 5.0)]);
}

#[test]
fn a_line_leaving_and_coming_back_is_two_runs() {
    let pts = [(1.0, 1.0), (5.0, 1e12), (9.0, 1.0)];
    let runs = clip_polyline(&pts, V);
    assert_eq!(runs.len(), 2);
    assert!(runs.iter().flat_map(|r| r.iter()).all(|p| V.contains(*p)));
}

#[test]
fn non_finite_points_break_the_line() {
    let pts = [(1.0, 1.0), (2.0, f64::NAN), (3.0, 1.0), (4.0, 2.0)];
    let runs = clip_polyline(&pts, V);
    assert_eq!(runs.len(), 1);
    assert_eq!(&runs[0][..], &[(3.0, 1.0), (4.0, 2.0)]);
}

#[test]
fn an_area_is_cut_to_x_and_clamped_in_y() {
    let runs = clip_area(&[(-5.0, 20.0), (5.0, 20.0), (15.0, -5.0)], V);
    assert_eq!(runs.len(), 1);
    let out = &runs[0];
    assert_eq!(out.first(), Some(&(0.0, 10.0)));
    assert_eq!(out.last(), Some(&(10.0, 7.5)));
    assert!(out.iter().all(|p| V.contains(*p)));
    // the outline follows the line down from where it crosses the top
    assert!(out.contains(&(9.0, 10.0)), "{out:?}");
}

/// Finite points so far apart that their difference overflows.
const FAR: [[(f64, f64); 2]; 2] =
    [[(0.0, -1e308), (2.0, 1e308)], [(-1e308, 0.5), (1e308, 0.5)]];
const NEAR: View = View { x: (0.0, 2.0), y: (0.0, 1.0) };

#[test]
fn a_line_between_far_points_is_cut_at_its_edges() {
    let runs = clip_polyline(&FAR[0], NEAR);
    assert_eq!(runs.len(), 1);
    assert!(runs[0].iter().all(|p| NEAR.contains(*p)), "{:?}", &runs[0][..]);
    assert!(runs[0].iter().all(|p| (p.0 - 1.0).abs() < 1e-9), "{:?}", &runs[0][..]);
    let runs = clip_polyline(&FAR[1], NEAR);
    assert_eq!(runs.len(), 1);
    assert_eq!(&runs[0][..], &[(0.0, 0.5), (2.0, 0.5)]);
}

#[test]
fn an_area_between_far_points_is_cut_where_it_crosses() {
    let runs = clip_area(&FAR[0], NEAR);
    assert_eq!(runs.len(), 1);
    let out = &runs[0];
    assert_eq!(out.len(), 4, "{out:?}");
    assert_eq!((out[0], out[3]), ((0.0, 0.0), (2.0, 1.0)));
    assert!(out[1..3].iter().all(|p| (p.0 - 1.0).abs() < 1e-9), "{out:?}");
}

#[test]
fn non_finite_points_break_the_area() {
    let pts = [(1.0, 1.0), (2.0, 2.0), (3.0, f64::NAN), (4.0, 1.0), (5.0, 2.0)];
    let runs = clip_area(&pts, V);
    assert_eq!(runs.len(), 2);
    assert_eq!(&runs[0][..], &[(1.0, 1.0), (2.0, 2.0)]);
    assert_eq!(&runs[1][..], &[(4.0, 1.0), (5.0, 2.0)]);
}
