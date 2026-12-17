use super::*;
use iced_core::{Color, Size};

#[test]
fn every_shape_has_a_bounded_extent() {
    for (x, fits) in [(100.0, true), (1e30, false)] {
        let p = PointV(Point::new(x, x));
        let origin = PointV(Point::ORIGIN);
        let color = ColorV(Color::WHITE);
        let width = Finite(2.0);
        let radius = Finite(x);
        let stroke = StrokeV { color, width };
        let size = SizeV(Size::new(x, x));
        for shape in [
            CanvasShape::Line { from: p, to: origin, color, width },
            CanvasShape::Circle {
                center: origin,
                radius,
                fill: Some(color),
                stroke: None,
            },
            CanvasShape::Rect { top_left: origin, size, fill: Some(color), stroke: None },
            CanvasShape::RoundedRect {
                top_left: origin,
                size,
                radius: Finite(10.0),
                fill: Some(color),
                stroke: None,
            },
            CanvasShape::Arc {
                center: origin,
                radius,
                start_angle: Finite(0.0),
                end_angle: Finite(1.0),
                stroke,
            },
            CanvasShape::Ellipse {
                center: origin,
                radii: p,
                rotation: Finite(1.0),
                start_angle: Finite(0.0),
                end_angle: Finite(1.0),
                fill: Some(color),
                stroke: None,
            },
            CanvasShape::BezierCurve {
                from: origin,
                control_a: p,
                control_b: origin,
                to: origin,
                color,
                width,
            },
            CanvasShape::QuadraticCurve {
                from: origin,
                control: p,
                to: origin,
                color,
                width,
            },
            CanvasShape::Text {
                content: "text".into(),
                position: p,
                color,
                size: TextSizeV(16.0),
            },
            CanvasShape::Path {
                segments: vec![
                    PathSegment::MoveTo(origin),
                    PathSegment::ArcTo { a: p, b: origin, radius },
                ],
                fill: Some(color),
                stroke: None,
            },
            CanvasShape::Line { from: origin, to: origin, color, width: radius },
            CanvasShape::Text {
                content: "text".into(),
                position: origin,
                color,
                size: TextSizeV(x),
            },
        ] {
            assert_eq!(shape.fits(), fits, "{shape:?}");
        }
    }
}
