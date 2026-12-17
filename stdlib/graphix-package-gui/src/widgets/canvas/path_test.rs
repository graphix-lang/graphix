use super::*;

#[test]
fn huge_finite_line_is_rejected() {
    assert!(
        CheckedPath::build(|b| {
            b.move_to(Point::new(-1e30, 10.0));
            b.line_to(Point::new(1e30, 20.0));
        })
        .is_none()
    );
}

#[test]
fn turns_curve_and_reversals_fall_back_to_a_line() {
    let turn = CheckedPath::build(|b| {
        b.move_to(Point::ORIGIN);
        b.arc_to(Point::new(100.0, 0.0), Point::new(100.0, 100.0), 10.0);
    })
    .unwrap();
    assert!(turn.raw().iter().any(|e| matches!(e, Event::Quadratic { .. })));
    let reversal = CheckedPath::build(|b| {
        b.move_to(Point::ORIGIN);
        b.arc_to(Point::new(100.0, 0.0), Point::new(0.0, 0.00001), 10.0);
    })
    .unwrap();
    assert!(reversal.raw().iter().any(
        |e| matches!(e, Event::Line { to, .. } if to == geom::Point::new(100.0, 0.0))
    ));
    assert!(!reversal.raw().iter().any(|e| matches!(e, Event::Quadratic { .. })));
}

#[test]
fn overflowing_rectangles_and_ellipses_are_rejected() {
    assert!(
        CheckedPath::build(|b| b.rectangle(Point::new(3e38, 0.0), Size::new(3e38, 10.0)))
            .is_none()
    );
    assert!(
        CheckedPath::build(|b| b.rounded_rectangle(
            Point::new(3e38, 0.0),
            Size::new(3e38, 10.0),
            2.0
        ))
        .is_none()
    );
    assert!(
        CheckedPath::build(|b| b.ellipse(iced_widget::canvas::path::arc::Elliptical {
            center: Point::new(3e38, 0.0),
            radii: iced_core::Vector::new(3e38, 1.0),
            rotation: iced_core::Radians(0.0),
            start_angle: iced_core::Radians(0.0),
            end_angle: iced_core::Radians(1.0),
        }))
        .is_none()
    );
}
