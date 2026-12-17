use super::*;
use ratatui::style::Color;

#[test]
fn enormous_canvas_lines_match_their_visible_segments() {
    use ratatui::{buffer::Buffer, symbols::Marker, widgets::Widget};
    let render = |a: (f64, f64), b: (f64, f64)| {
        let shape = ShapeV::Line(CanvasLineV(Line {
            x1: a.0,
            y1: a.1,
            x2: b.0,
            y2: b.1,
            color: Color::Red,
        }));
        let rect = Rect::new(0, 0, 11, 11);
        let mut buffer = Buffer::empty(rect);
        Canvas::default()
            .marker(Marker::Braille)
            .x_bounds([0.0, 10.0])
            .y_bounds([0.0, 10.0])
            .paint(|ctx| shape.draw(ctx, [0.0, 10.0], [0.0, 10.0]))
            .render(rect, &mut buffer);
        buffer
    };
    for (a, b, c, d) in [
        ((-1e300, 1e300), (5.0, 5.0), (0.0, 10.0), (5.0, 5.0)),
        ((-1e308, 5.0), (1e308, 5.0), (0.0, 5.0), (10.0, 5.0)),
        ((-1e300, -0.7e300), (3e300, 2.1e300), (0.0, 0.0), (10.0, 7.0)),
    ] {
        assert_eq!(render(a, b), render(c, d), "{a:?} -> {b:?}");
    }
}

#[test]
fn canvas_line_render_cost() {
    use poolshark::local::LPooled;
    use ratatui::{buffer::Buffer, symbols::Marker, widgets::Widget};
    use std::{hint::black_box, time::Instant};
    let point = |i| {
        let x = i as f64 / 200.0;
        (x, 5.0 + 8.0 * (150.0 * x).sin())
    };
    let shapes: LPooled<Vec<_>> = (0..1999)
        .map(|i| {
            let (x1, y1) = point(i);
            let (x2, y2) = point(i + 1);
            ShapeV::Line(CanvasLineV(Line { x1, y1, x2, y2, color: Color::Red }))
        })
        .collect();
    let rect = Rect::new(0, 0, 200, 50);
    let start = Instant::now();
    for _ in 0..100 {
        let mut buffer = Buffer::empty(rect);
        Canvas::default()
            .marker(Marker::Braille)
            .x_bounds([0.0, 10.0])
            .y_bounds([0.0, 10.0])
            .paint(|ctx| {
                for shape in shapes.iter() {
                    shape.draw(ctx, [0.0, 10.0], [0.0, 10.0]);
                }
            })
            .render(rect, &mut buffer);
        black_box(buffer);
    }
    eprintln!(
        "canvas k=150, 1999 segments, 200x50 Braille, 100 renders: {:?}",
        start.elapsed() / 100
    );
}

#[test]
fn finite_shapes_require_finite_extents() {
    let circle = |x, radius| {
        ShapeV::Circle(CanvasCircleV(Circle { x, y: 0.0, radius, color: Color::Red }))
    };
    let rectangle = |x, width| {
        ShapeV::Rectangle(CanvasRectangleV(Rectangle {
            x,
            y: 0.0,
            width,
            height: 1.0,
            color: Color::Red,
        }))
    };
    assert!(circle(0.0, 1.0).finite());
    assert!(!circle(1e308, 1e308).finite());
    assert!(!circle(-1e308, 1e308).finite());
    assert!(rectangle(0.0, 1.0).finite());
    assert!(!rectangle(1e308, 1e308).finite());
}

#[tokio::test]
async fn unchanged_shapes_delivery_skips_reconcile() -> Result<()> {
    use crate::testing::DEFAULT_REGISTER;
    use graphix_package_core::testing::Fixture;
    let (f, value) = Fixture::new(
        r#"use tui::canvas::canvas;
let s = `Circle({ color: `Red, radius: 1.0, x: 2.0, y: 2.0 });
let shapes = [&s];
let result = canvas(#x_bounds: &{ min: 0.0, max: 10.0 }, #y_bounds: &{ min: 0.0, max: 10.0 }, &shapes)"#,
        DEFAULT_REGISTER,
        |_| {},
    )
    .await?;
    let (_, [inner]) = graphix_compiler::rep::variant(&value).unwrap() else {
        unreachable!()
    };
    let p = Props::compile(&f.gx, inner).await?;
    let shapes_ref = f.gx.compile_field(inner, "shapes").await?;
    let mut w = CanvasW { gx: f.gx.clone(), p, shapes_ref, shapes: Vec::new() };
    let same = w.shapes_ref.last.clone().unwrap();
    w.set_shapes(same.clone()).await?;
    let id = w.shapes_ref.id;
    assert!(w.handle_update(id, &same)?.is_none());
    let empty = Value::Array(netidx::protocol::valarray::ValArray::default());
    assert!(w.handle_update(id, &empty)?.is_some());
    Ok(())
}
