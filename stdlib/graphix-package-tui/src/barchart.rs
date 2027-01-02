use super::{
    DirectionV, LineV, StyleV, TuiW, TuiWidget, compile_list_in, into_borrowed_line,
    into_borrowed_line_within, reconcile_batch,
    validate::{Dim, Index},
};
use anyhow::{Context, Result};
use arcstr::ArcStr;
use async_trait::async_trait;
use graphix_compiler::{
    expr::ExprId,
    rt::{GXBatch, GXHandle, Ref},
};
use netidx::publisher::{FromValue, Value};
use netidx_derive::FromValue;
use ratatui::{
    Frame,
    layout::{Direction, Rect},
    widgets::{Bar, BarChart, BarGroup},
};
use smallvec::SmallVec;

graphix_compiler::rt::props! {
    struct BarProps {
        label: Option<LineV>,
        style: Option<StyleV>,
        text_value: Option<ArcStr>,
        value: Index,
        value_style: Option<StyleV>,
    }
}

impl BarProps {
    /// The bar, its label cut to `label_room` columns and its text value
    /// to `value_room` bytes: ratatui places what does not fit inside the
    /// bar by byte length.
    fn build(&self, label_room: u16, value_room: u16) -> Bar<'_> {
        let mut bar = Bar::default().value(self.value.t.map_or(0, |v| v.0 as u64));
        if let Some(Some(LineV(l))) = &self.label.t {
            bar = bar.label(into_borrowed_line_within(l, label_room));
        }
        if let Some(Some(s)) = &self.style.t {
            bar = bar.style(s.0);
        }
        if let Some(Some(s)) = &self.value_style.t {
            bar = bar.value_style(s.0);
        }
        if let Some(Some(tv)) = &self.text_value.t {
            bar = bar.text_value(&tv[..tv.floor_char_boundary(value_room as usize)]);
        }
        bar
    }
}

struct BarGroupW {
    label: Option<LineV>,
    bars: Vec<(Value, BarProps)>,
}

impl BarGroupW {
    fn compile_in(b: &mut GXBatch<'_>, v: Value) -> Result<Self> {
        #[derive(FromValue)]
        #[value(shape = "graphix_compiler::rep::GraphixShape")]
        struct Fields {
            bars: Value,
            label: Option<LineV>,
        }
        let Fields { bars: bars_v, label } = v.cast_to().context("bargroup fields")?;
        let mut bars = Vec::new();
        compile_list_in(b, bars_v, &mut bars, |b, bar| BarProps::compile_in(b, &bar))?;
        Ok(Self { label, bars })
    }
}

/// The scale's top: positive, else the data's maximum.
#[derive(Clone, Copy)]
struct MaxV(Option<u64>);

impl FromValue for MaxV {
    fn from_value(v: Value) -> Result<Self> {
        match v.cast_to::<Option<i64>>()? {
            Some(m) if m <= 0 => {
                log::warn!("bar_chart max {m} is not positive; scaling to the data");
                Ok(Self(None))
            }
            Some(m) => Ok(Self(Some(m as u64))),
            None => Ok(Self(None)),
        }
    }
}

graphix_compiler::rt::props! {
    struct Props {
        bar_gap: Option<Dim>,
        bar_style: Option<StyleV>,
        bar_width: Option<Dim>,
        direction: Option<DirectionV>,
        group_gap: Option<Dim>,
        label_style: Option<StyleV>,
        max: MaxV,
        style: Option<StyleV>,
        value_style: Option<StyleV>,
    }
}

pub(super) struct BarChartW {
    gx: GXHandle,
    p: Props,
    data_ref: Ref,
    data: Vec<(Value, BarGroupW)>,
}

impl BarChartW {
    pub(super) fn compile_in(b: &mut GXBatch<'_>, v: Value) -> Result<TuiW> {
        let p = Props::compile_in(b, &v).context("bar_chart")?;
        let data_ref = b.compile_field(&v, "data")?;
        let mut t = Self { gx: b.handle().clone(), p, data_ref, data: vec![] };
        if let Some(v) = t.data_ref.last.clone() {
            compile_list_in(b, v, &mut t.data, BarGroupW::compile_in)?;
        }
        Ok(TuiW::new(t))
    }

    async fn set_data(&mut self, v: Value) -> Result<()> {
        self.data_ref.last = None;
        reconcile_batch(
            &self.gx,
            &mut self.data,
            v.clone().cast_to()?,
            BarGroupW::compile_in,
        )
        .await?;
        self.data_ref.last = Some(v);
        Ok(())
    }
}

#[async_trait]
impl TuiWidget for BarChartW {
    fn handle_update<'a>(
        &'a mut self,
        id: ExprId,
        v: &'a Value,
    ) -> Result<crate::PendingUpdate<'a>> {
        self.p.update_changed(id, v).context("bar_chart")?;
        if self.data_ref.id == id {
            if self.data_ref.last.as_ref() == Some(v) {
                return Ok(None);
            }
            return Ok(Some(Box::pin(self.set_data(v.clone()))));
        }
        for (_, g) in self.data.iter_mut() {
            for (_, b) in &mut g.bars {
                b.update_changed(id, v).context("bar")?;
            }
        }
        Ok(None)
    }

    fn draw(&mut self, frame: &mut Frame, rect: Rect) -> Result<()> {
        let p = &self.p;
        let dim = |r: &crate::TRef<Option<Dim>>, default| {
            r.t.flatten().map_or(default, |d| d.0)
        };
        let (bar_width, bar_gap, group_gap) =
            (dim(&p.bar_width, 1), dim(&p.bar_gap, 1), dim(&p.group_gap, 0));
        let mut chart = BarChart::default()
            .bar_width(bar_width)
            .bar_gap(bar_gap)
            .group_gap(group_gap);
        if let Some(Some(s)) = &p.bar_style.t {
            chart = chart.bar_style(s.0);
        }
        if let Some(Some(s)) = &p.value_style.t {
            chart = chart.value_style(s.0);
        }
        if let Some(Some(s)) = &p.label_style.t {
            chart = chart.label_style(s.0);
        }
        if let Some(Some(s)) = &p.style.t {
            chart = chart.style(s.0);
        }
        let max = p.max.t.and_then(|m| m.0).or_else(|| {
            self.data
                .iter()
                .flat_map(|(_, g)| &g.bars)
                .filter_map(|(_, b)| b.value.t.map(|v| v.0 as u64))
                .max()
        });
        if let Some(m) = max.filter(|&m| m > 0) {
            chart = chart.max(m);
        }
        let direction = p.direction.t.flatten().map_or(Direction::Vertical, |d| d.0);
        chart = chart.direction(direction);
        // only the bars the rect shows: ratatui sums a group's widths in u16
        let room = match direction {
            Direction::Vertical => rect.width,
            Direction::Horizontal => rect.height,
        } as u32;
        // a horizontal chart puts its bars a margin past the widest label
        let label_room = rect.width.saturating_sub(1);
        let value_room = match direction {
            Direction::Vertical => u16::MAX,
            Direction::Horizontal => {
                let label = (self.data.iter().flat_map(|(_, g)| &g.bars))
                    .filter_map(|(_, b)| {
                        b.label.t.as_ref()?.as_ref().map(|l| l.0.width())
                    })
                    .max()
                    .map_or(0, |w| w.min(label_room as usize) as u16);
                rect.width.saturating_sub(label).saturating_sub((label != 0) as u16)
            }
        };
        let mut used = 0u32;
        'groups: for (_, group) in &self.data {
            let mut bars: SmallVec<[Bar; 8]> = SmallVec::new();
            for (_, bar) in &group.bars {
                let gap = if !bars.is_empty() {
                    bar_gap
                } else if used > 0 {
                    group_gap
                } else {
                    0
                };
                let need = gap as u32 + bar_width as u32;
                if used + need > room {
                    if !bars.is_empty() {
                        chart = chart.data(Self::group(group, &bars));
                    }
                    break 'groups;
                }
                used += need;
                bars.push(bar.build(label_room, value_room));
            }
            chart = chart.data(Self::group(group, &bars));
        }
        frame.render_widget(chart, rect);
        Ok(())
    }
}

impl BarChartW {
    fn group<'a>(group: &'a BarGroupW, bars: &[Bar<'a>]) -> BarGroup<'a> {
        let g = BarGroup::default().bars(bars);
        match &group.label {
            Some(LineV(l)) => g.label(into_borrowed_line(l)),
            None => g,
        }
    }
}

#[cfg(test)]
#[path = "barchart_test.rs"]
mod tests;
