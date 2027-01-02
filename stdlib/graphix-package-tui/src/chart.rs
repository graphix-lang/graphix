use super::{
    AlignmentV, BoundsV, LineV, MarkerV, PointV, StyleV, TuiW, TuiWidget,
    clip::clip_line, compile_list_in, into_borrowed_line_within, layout::ConstraintV,
    reconcile_batch, tag_newtype,
};
use anyhow::{Context, Result, anyhow};
use async_trait::async_trait;
use graphix_compiler::{
    expr::ExprId,
    rep,
    rt::{GXBatch, GXHandle, Ref},
};
use netidx::publisher::{FromValue, Value};
use netidx_derive::FromValue;
use poolshark::local::LPooled;
use ratatui::{
    Frame,
    layout::Rect,
    widgets::{Axis, Chart, Dataset, GraphType, LegendPosition},
};

tag_newtype!(#[derive(Clone, Copy)] GraphTypeV(GraphType), "graph type", {
    "Scatter" => GraphType::Scatter,
    "Line" => GraphType::Line,
    "Bar" => GraphType::Bar,
});

tag_newtype!(#[derive(Clone, Copy)] LegendPositionV(LegendPosition), "legend position", {
    "Top" => LegendPosition::Top,
    "TopRight" => LegendPosition::TopRight,
    "TopLeft" => LegendPosition::TopLeft,
    "Left" => LegendPosition::Left,
    "Right" => LegendPosition::Right,
    "Bottom" => LegendPosition::Bottom,
    "BottomRight" => LegendPosition::BottomRight,
    "BottomLeft" => LegendPosition::BottomLeft,
});

#[derive(Clone)]
struct AxisV {
    axis: Axis<'static>,
    bounds: [f64; 2],
    labels: Vec<LineV>,
    title: Option<LineV>,
}

impl FromValue for AxisV {
    fn from_value(v: Value) -> Result<Self> {
        #[derive(FromValue)]
        #[value(shape = "graphix_compiler::rep::GraphixShape")]
        struct Fields {
            bounds: BoundsV,
            labels: Option<Vec<LineV>>,
            labels_alignment: Option<AlignmentV>,
            style: Option<StyleV>,
            title: Option<LineV>,
        }
        let Fields { bounds, labels, labels_alignment, style, title } = v.cast_to()?;
        let mut axis = Axis::default();
        if let Some(al) = labels_alignment {
            axis = axis.labels_alignment(al.0);
        }
        if let Some(st) = style {
            axis = axis.style(st.0);
        }
        Ok(Self {
            axis,
            bounds: [bounds.min, bounds.max],
            labels: labels.unwrap_or_default(),
            title,
        })
    }
}

impl AxisV {
    /// The axis with at most `room` of its labels, its text cut to `width`.
    fn build(&self, room: u16, width: u16) -> Axis<'_> {
        let count = self.labels.len().min(room as usize);
        let labels = (0..count)
            .map(|i| {
                let index =
                    if count < 2 { 0 } else { i * (self.labels.len() - 1) / (count - 1) };
                into_borrowed_line_within(&self.labels[index].0, width)
            })
            .collect::<Vec<_>>();
        let axis = self.axis.clone().bounds(self.bounds).labels(labels);
        match &self.title {
            Some(LineV(t)) => axis.title(into_borrowed_line_within(t, width)),
            None => axis,
        }
    }
}

#[derive(Clone, Copy, FromValue)]
#[value(shape = "graphix_compiler::rep::GraphixShape")]
struct HLConstraintsV {
    height: ConstraintV,
    width: ConstraintV,
}

graphix_compiler::rt::props! {
    struct DatasetProps {
        graph_type: Option<GraphTypeV>,
        marker: Option<MarkerV>,
        name: Option<LineV>,
        style: Option<StyleV>,
    }
}

#[derive(Clone, Copy)]
struct PlotBounds {
    x: [f64; 2],
    y: [f64; 2],
    scale: (f64, f64),
}

impl PlotBounds {
    fn new(x: [f64; 2], y: [f64; 2]) -> Self {
        let scale = |bounds: [f64; 2]| {
            let max = bounds[0].abs().max(bounds[1].abs());
            if max > 1e100 { f64::from_bits(max.to_bits() & (0x7ff << 52)) } else { 1.0 }
        };
        let scale = (scale(x), scale(y));
        Self { x: x.map(|v| v / scale.0), y: y.map(|v| v / scale.1), scale }
    }

    fn point(&self, p: (f64, f64)) -> (f64, f64) {
        (p.0 / self.scale.0, p.1 / self.scale.1)
    }
}

#[derive(Default)]
struct LineData {
    points: LPooled<Vec<(f64, f64)>>,
    /// The series needs no clipping: it is drawn from its own data.
    raw: bool,
}

impl LineData {
    fn clip(&mut self, data: &[(f64, f64)], bounds: PlotBounds) {
        self.points.clear();
        let pad = |[min, max]: [f64; 2]| [min - (max - min), max + (max - min)];
        let (x, y) = (pad(bounds.x), pad(bounds.y));
        self.raw = bounds.scale == (1.0, 1.0)
            && data
                .iter()
                .all(|p| p.0 >= x[0] && p.0 <= x[1] && p.1 >= y[0] && p.1 <= y[1]);
        if self.raw {
            return;
        }
        for pair in data.windows(2) {
            let Some([a, b]) =
                clip_line(bounds.point(pair[0]), bounds.point(pair[1]), x, y)
            else {
                continue;
            };
            if let Some(&last) = self.points.last() {
                if last != a {
                    self.join(last, a, x, y);
                    self.points.push(a);
                }
            } else {
                self.points.push(a);
            }
            self.points.push(b);
        }
        if let [p] = data {
            let p = bounds.point(*p);
            if p.0 >= bounds.x[0]
                && p.0 <= bounds.x[1]
                && p.1 >= bounds.y[0]
                && p.1 <= bounds.y[1]
            {
                self.points.push(p);
            }
        }
    }

    /// What the series draws: its own data, or the clipped points.
    fn drawn<'a>(&'a self, data: &'a [(f64, f64)]) -> &'a [(f64, f64)] {
        if self.raw { data } else { self.points.as_slice() }
    }

    // Disconnected endpoints lie on this box; each join stays on its perimeter,
    // strictly outside the axis bounds, so ratatui discards every join segment.
    fn join(&mut self, from: (f64, f64), to: (f64, f64), x: [f64; 2], y: [f64; 2]) {
        let edge = |p: (f64, f64)| {
            if p.1 == y[0] {
                0
            } else if p.0 == x[1] {
                1
            } else if p.1 == y[1] {
                2
            } else {
                debug_assert_eq!(p.0, x[0]);
                3
            }
        };
        let corners = [(x[1], y[0]), (x[1], y[1]), (x[0], y[1]), (x[0], y[0])];
        let mut side = edge(from);
        let end = edge(to);
        while side != end {
            self.points.push(corners[side]);
            side = (side + 1) % 4;
        }
    }
}

struct DatasetW {
    p: DatasetProps,
    data_ref: Ref,
    data: Vec<(f64, f64)>,
    line: LineData,
}

impl DatasetW {
    fn compile_in(b: &mut GXBatch<'_>, v: Value) -> Result<Self> {
        let p = DatasetProps::compile_in(b, &v).context("dataset")?;
        let mut t = Self {
            p,
            data_ref: b.compile_field(&v, "data")?,
            data: vec![],
            line: LineData::default(),
        };
        if let Some(v) = t.data_ref.last.clone() {
            t.set_data(&v)?;
        }
        Ok(t)
    }

    /// The finite points: ratatui paints a NaN at the canvas edge.
    fn set_data(&mut self, v: &Value) -> Result<()> {
        self.data.clear();
        let points = rep::array_elems(v).ok_or_else(|| {
            anyhow!("invalid dataset {}", graphix_compiler::typ::Naked(v))
        })?;
        for p in points.iter() {
            let PointV(x, y) = p.clone().cast_to().context("invalid dataset pair")?;
            if x.is_finite() && y.is_finite() {
                self.data.push((x, y));
            }
        }
        Ok(())
    }

    fn update(&mut self, id: ExprId, v: &Value) -> Result<()> {
        self.p.update_changed(id, v).context("dataset")?;
        if id == self.data_ref.id && self.data_ref.last.as_ref() != Some(v) {
            self.data_ref.last = None;
            self.set_data(v)?;
            self.data_ref.last = Some(v.clone());
        }
        Ok(())
    }

    fn is_line(&self) -> bool {
        matches!(self.p.graph_type.t.flatten(), Some(GraphTypeV(GraphType::Line)))
    }

    /// One dataset per series; its name is cut to `width`.
    fn build(&self, width: u16, bounds: PlotBounds) -> Dataset<'_> {
        let data = if self.is_line() {
            self.line.drawn(&self.data)
        } else if bounds.scale != (1.0, 1.0) {
            self.line.points.as_slice()
        } else {
            self.data.as_slice()
        };
        let p = &self.p;
        let mut ds = Dataset::default().data(data);
        if let Some(Some(LineV(l))) = &p.name.t {
            ds = ds.name(into_borrowed_line_within(l, width));
        }
        if let Some(Some(m)) = p.marker.t {
            ds = ds.marker(m.0);
        }
        if let Some(Some(g)) = p.graph_type.t {
            ds = ds.graph_type(g.0);
        }
        if let Some(Some(s)) = p.style.t {
            ds = ds.style(s.0);
        }
        ds
    }
}

graphix_compiler::rt::props! {
    struct Props {
        hidden_legend_constraints: Option<HLConstraintsV>,
        legend_position: Option<LegendPositionV>,
        style: Option<StyleV>,
        x_axis: Option<AxisV>,
        y_axis: Option<AxisV>,
    }
}

pub(super) struct ChartW {
    gx: GXHandle,
    p: Props,
    datasets_ref: Ref,
    datasets: Vec<(Value, DatasetW)>,
}

impl ChartW {
    pub(super) fn compile_in(b: &mut GXBatch<'_>, v: Value) -> Result<TuiW> {
        let p = Props::compile_in(b, &v).context("chart")?;
        let datasets_ref = b.compile_field(&v, "datasets")?;
        let mut t = Self { gx: b.handle().clone(), p, datasets_ref, datasets: vec![] };
        if let Some(v) = t.datasets_ref.last.clone() {
            compile_list_in(b, v, &mut t.datasets, DatasetW::compile_in)?;
        }
        Ok(TuiW::new(t))
    }

    async fn set_datasets(&mut self, v: Value) -> Result<()> {
        self.datasets_ref.last = None;
        reconcile_batch(
            &self.gx,
            &mut self.datasets,
            v.clone().cast_to()?,
            DatasetW::compile_in,
        )
        .await?;
        self.datasets_ref.last = Some(v);
        Ok(())
    }
}

#[async_trait]
impl TuiWidget for ChartW {
    fn handle_update<'a>(
        &'a mut self,
        id: ExprId,
        v: &'a Value,
    ) -> Result<crate::PendingUpdate<'a>> {
        self.p.update_changed(id, v).context("chart")?;
        if self.datasets_ref.id == id {
            if self.datasets_ref.last.as_ref() == Some(v) {
                return Ok(None);
            }
            return Ok(Some(Box::pin(self.set_datasets(v.clone()))));
        }
        for (_, d) in &mut self.datasets {
            d.update(id, v)?;
        }
        Ok(None)
    }

    fn draw(&mut self, frame: &mut Frame, rect: Rect) -> Result<()> {
        let p = &self.p;
        let bounds = |axis: &Option<Option<AxisV>>| {
            axis.as_ref().and_then(|a| a.as_ref()).map_or([0.0, 0.0], |a| a.bounds)
        };
        let bounds = PlotBounds::new(bounds(&p.x_axis.t), bounds(&p.y_axis.t));
        for (_, d) in &mut self.datasets {
            if d.is_line() {
                d.line.clip(&d.data, bounds);
            } else if bounds.scale != (1.0, 1.0) {
                d.line.points.clear();
                d.line.points.extend(d.data.iter().map(|&p| bounds.point(p)));
            }
        }
        // the legend adds its border to its widest name
        let text_room = rect.width.saturating_sub(2);
        let mut chart = Chart::new(
            self.datasets.iter().map(|(_, d)| d.build(text_room, bounds)).collect(),
        );
        if let Some(Some(h)) = &p.hidden_legend_constraints.t {
            chart = chart.hidden_legend_constraints((h.width.0, h.height.0));
        }
        chart = chart.legend_position(p.legend_position.t.flatten().map(|lp| lp.0));
        if let Some(Some(s)) = &p.style.t {
            chart = chart.style(s.0);
        }
        if let Some(Some(a)) = &p.x_axis.t {
            chart = chart.x_axis(a.build(rect.width, text_room).bounds(bounds.x));
        }
        if let Some(Some(a)) = &p.y_axis.t {
            chart = chart.y_axis(
                a.build(
                    (rect.height as u32).min(
                        u16::MAX as u32 / rect.height.saturating_sub(1).max(1) as u32 + 1,
                    ) as u16,
                    text_room,
                )
                .bounds(bounds.y),
            );
        }
        frame.render_widget(chart, rect);
        Ok(())
    }
}

#[cfg(test)]
#[path = "chart_test.rs"]
mod tests;
