use super::*;
use ratatui::{buffer::Buffer, text::Line, widgets::Widget};

fn render_lines<'a>(runs: impl Iterator<Item = &'a [(f64, f64)]>, rect: Rect) -> Buffer {
    use ratatui::symbols::Marker;
    let datasets = runs
        .map(|data| {
            Dataset::default()
                .data(data)
                .graph_type(GraphType::Line)
                .marker(Marker::Braille)
        })
        .collect();
    let mut buffer = Buffer::empty(rect);
    Chart::new(datasets)
        .x_axis(Axis::default().bounds([0.0, 10.0]))
        .y_axis(Axis::default().bounds([0.0, 10.0]))
        .render(rect, &mut buffer);
    buffer
}

#[test]
fn connected_braille_segments_share_a_layer() {
    let data = [(2.0, 1.0), (2.3, 9.0), (2.6, 1.0), (8.0, 5.0), (2.0, 5.2)];
    let mut clipped = LineData::default();
    clipped.clip(&data, PlotBounds::new([0.0, 10.0], [0.0, 10.0]));
    let rect = Rect::new(0, 0, 11, 11);
    let expected = render_lines(std::iter::once(data.as_slice()), rect);
    assert_eq!(render_lines(std::iter::once(clipped.drawn(&data)), rect), expected);
}

#[test]
fn disconnected_runs_join_outside_the_window() {
    let data = [(-1e308, 5.0), (5.0, 5.0), (30.0, 5.0), (30.0, 8.0), (5.0, 8.0)];
    let mut clipped = LineData::default();
    clipped.clip(&data, PlotBounds::new([0.0, 10.0], [0.0, 10.0]));
    let expected = [(-10.0, 5.0), (5.0, 5.0), (20.0, 5.0), (20.0, 8.0), (5.0, 8.0)];
    assert_eq!(&*clipped.points, &expected);
    let rect = Rect::new(0, 0, 11, 11);
    assert_eq!(
        render_lines(std::iter::once(clipped.points.as_slice()), rect),
        render_lines(std::iter::once(expected.as_slice()), rect)
    );
}

#[test]
fn large_line_uses_one_layer() {
    use std::{hint::black_box, time::Instant};
    let points: LPooled<Vec<_>> = (0..2000)
        .map(|i| {
            let x = i as f64 / 200.0;
            (x, 5.0 + x.sin() * 4.0)
        })
        .collect();
    let mut clipped = LineData::default();
    clipped.clip(&points, PlotBounds::new([0.0, 10.0], [0.0, 10.0]));
    assert_eq!(clipped.drawn(&points).len(), points.len());
    let rect = Rect::new(0, 0, 200, 50);
    let start = Instant::now();
    for _ in 0..100 {
        black_box(render_lines(std::iter::once(points.as_slice()), rect));
    }
    let baseline = start.elapsed() / 100;
    let start = Instant::now();
    for _ in 0..100 {
        clipped.clip(&points, PlotBounds::new([0.0, 10.0], [0.0, 10.0]));
        black_box(render_lines(std::iter::once(clipped.drawn(&points)), rect));
    }
    eprintln!(
        "2000 points, 200x50: raw {baseline:?}, clipped {:?}",
        start.elapsed() / 100
    );
}

async fn line_series() -> Result<(graphix_package_core::testing::Fixture, DatasetW)> {
    use graphix_package_core::testing::Fixture;
    let (f, value) = Fixture::new(
        "use tui::chart::dataset; let result = dataset(#graph_type: &`Line, #marker: &`Braille, &[(0.75, 9.6), (1.05, 30.0), (1.35, 9.6)])",
        &[&graphix_package_core::P, &graphix_package_array::P, &graphix_package_str::P, &graphix_package_sys::P, &crate::P],
        |_| {},
    )
    .await?;
    let series = f.gx.with_batch(move |b| DatasetW::compile_in(b, value)).await??;
    Ok((f, series))
}

#[tokio::test]
async fn reentering_line_preserves_braille_dots() -> Result<()> {
    let (_f, mut series) = line_series().await?;
    let bounds = PlotBounds::new([0.0, 10.0], [0.0, 10.0]);
    series.line.clip(&series.data, bounds);
    let rect = Rect::new(0, 0, 11, 11);
    let expected = render_lines(std::iter::once(series.data.as_slice()), rect);
    let mut actual = Buffer::empty(rect);
    let dataset: Dataset<'_> = series.build(rect.width, bounds);
    Chart::new(vec![dataset])
        .x_axis(Axis::default().bounds(bounds.x))
        .y_axis(Axis::default().bounds(bounds.y))
        .render(rect, &mut actual);
    assert_eq!(actual[(1, 0)], expected[(1, 0)]);
    assert_eq!(actual, expected);
    Ok(())
}

#[tokio::test]
async fn reentering_line_uses_one_layer() -> Result<()> {
    use std::{hint::black_box, time::Instant};
    let (_f, mut series) = line_series().await?;
    series.data = (0..2000)
        .map(|i| {
            let x = i as f64 / 200.0;
            (x, 5.0 + (150.0 * x).sin() * 8.0)
        })
        .collect();
    let bounds = PlotBounds::new([0.0, 10.0], [0.0, 10.0]);
    let rect = Rect::new(0, 0, 200, 50);
    let start = Instant::now();
    for _ in 0..100 {
        black_box(render_lines(std::iter::once(series.data.as_slice()), rect));
    }
    let raw = start.elapsed() / 100;
    let start = Instant::now();
    for _ in 0..100 {
        series.line.clip(&series.data, bounds);
        let dataset: Dataset<'_> = series.build(rect.width, bounds);
        let mut buffer = Buffer::empty(rect);
        Chart::new(vec![dataset])
            .x_axis(Axis::default().bounds(bounds.x))
            .y_axis(Axis::default().bounds(bounds.y))
            .render(rect, &mut buffer);
        black_box(buffer);
    }
    eprintln!(
        "k=150, 2000 points, 200x50 Braille, 100 renders: raw {raw:?}, clipped {:?}",
        start.elapsed() / 100
    );
    assert!(
        series
            .line
            .points
            .iter()
            .all(|&(x, y)| (-10.0..=20.0).contains(&x) && (-10.0..=20.0).contains(&y))
    );
    Ok(())
}

#[test]
fn perimeter_joins_never_enter_the_window() {
    let outside = [(5.0, -40.0), (40.0, 5.0), (5.0, 40.0), (-40.0, 5.0)];
    let rect = Rect::new(0, 0, 11, 11);
    for a in outside {
        for b in outside {
            let data = [(5.0, 5.0), a, b, (5.0, 5.0)];
            let mut clipped = LineData::default();
            clipped.clip(&data, PlotBounds::new([0.0, 10.0], [0.0, 10.0]));
            assert_eq!(
                render_lines(std::iter::once(clipped.drawn(&data)), rect),
                render_lines(std::iter::once(data.as_slice()), rect),
                "{a:?} -> {b:?}"
            );
        }
    }
}

#[test]
fn enormous_axes_keep_clipper_products_finite() {
    let bounds = PlotBounds::new([0.0, 1e300], [0.0, 1e300]);
    let data = [(1e299, 1e299), (2e299, 1e308), (1e308, 1e308), (9e299, 9e299)];
    let mut clipped = LineData::default();
    clipped.clip(&data, bounds);
    assert!(!clipped.points.is_empty());
    for p in clipped.points.windows(2) {
        let dx = p[1].0 - p[0].0;
        let dy = p[1].1 - p[0].1;
        for x in bounds.x {
            assert!(((x - p[0].0) * dy).is_finite());
        }
        for y in bounds.y {
            assert!(((y - p[0].1) * dx).is_finite());
        }
    }
}

#[test]
fn x_labels_do_not_truncate_their_count() {
    let mut labels = vec![LineV(Line::from("m")); 65_538];
    labels[0] = LineV(Line::from("f"));
    labels[65_537] = LineV(Line::from("z"));
    let axis = AxisV { axis: Axis::default(), bounds: [0.0, 1.0], labels, title: None };
    let rect = Rect::new(0, 0, 80, 10);
    let mut buffer = Buffer::empty(rect);
    Chart::default().x_axis(axis.build(rect.width, rect.width)).render(rect, &mut buffer);
    assert_eq!(buffer[(0, 9)].symbol(), "f");
    Chart::default().x_axis(axis.build(2, rect.width)).render(rect, &mut buffer);
    assert_eq!(buffer[(79, 9)].symbol(), "z");
}

#[tokio::test]
async fn unchanged_dataset_and_datasets_deliveries_skip_work() -> Result<()> {
    use crate::testing::DEFAULT_REGISTER;
    use graphix_package_core::testing::Fixture;
    let (_f, mut series) = line_series().await?;
    let id = series.data_ref.id;
    let same = series.data_ref.last.clone().unwrap();
    assert_eq!(series.data.len(), 3);
    series.data.clear();
    series.update(id, &same)?;
    assert!(series.data.is_empty());
    let empty = Value::Array(netidx::protocol::valarray::ValArray::default());
    series.update(id, &empty)?;
    series.update(id, &same)?;
    assert_eq!(series.data.len(), 3);

    let (f, value) = Fixture::new(
        r#"use tui::chart::{chart, dataset};
let ds = [dataset(&[(0.0, 1.0)])];
let result = chart(&ds)"#,
        DEFAULT_REGISTER,
        |_| {},
    )
    .await?;
    let (_, [inner]) = graphix_compiler::rep::variant(&value).unwrap() else {
        unreachable!()
    };
    let p = Props::compile(&f.gx, inner).await?;
    let datasets_ref = f.gx.compile_field(inner, "datasets").await?;
    let mut w = ChartW { gx: f.gx.clone(), p, datasets_ref, datasets: vec![] };
    let same_ds = w.datasets_ref.last.clone().unwrap();
    w.set_datasets(same_ds.clone()).await?;
    let ds_id = w.datasets_ref.id;
    assert!(w.handle_update(ds_id, &same_ds)?.is_none());
    assert!(w.handle_update(ds_id, &empty)?.is_some());
    Ok(())
}
