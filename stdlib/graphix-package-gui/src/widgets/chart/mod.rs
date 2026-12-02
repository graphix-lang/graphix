mod clip;
pub mod dataset;
mod draw;
pub mod interact;
mod plotters_backend;
pub mod ranges;
pub mod types;

use crate::{
    types::LengthV,
    widgets::{ChartId, GuiW, GuiWidget, IcedElement, Renderer},
};
use anyhow::{Context, Result};
use arcstr::ArcStr;
use futures::try_join;
use graphix_compiler::expr::ExprId;
use graphix_compiler::rt::{GXHandle, Ref};
use iced_widget::canvas as iced_canvas;
use interact::ViewState;
use log::error;
use netidx::publisher::Value;
use poolshark::local::LPooled;
use std::cell::Cell;

pub use dataset::*;
#[cfg(test)]
pub(crate) use draw::marker_size;
pub use interact::{ChartState, PlotInfo, SnapPoint};
pub use ranges::*;
pub use types::*;

graphix_compiler::rt::props! {
    struct Drawn {
        projection: OptProjection3D,
        style: OptChartStyle,
        title: Option<ArcStr>,
        x_label: Option<ArcStr>,
        x_range: OptXAxisRange,
        y_label: Option<ArcStr>,
        y_range: OptAxisRange,
        z_label: Option<ArcStr>,
        z_range: OptAxisRange,
    }
}

graphix_compiler::rt::props! {
    struct Size {
        height: LengthV,
        width: LengthV,
    }
}

impl Drawn {
    fn update_changed(&mut self, id: ExprId, v: &Value) -> Result<bool> {
        let mut changed = false;
        changed |= self.projection.update_changed(id, v).context("projection")?.is_some();
        changed |= self.style.update_changed(id, v).context("style")?.is_some();
        changed |= self.title.update_changed(id, v).context("title")?.is_some();
        changed |= self.x_label.update_changed(id, v).context("x_label")?.is_some();
        changed |= self.x_range.update_changed(id, v).context("x_range")?.is_some();
        changed |= self.y_label.update_changed(id, v).context("y_label")?.is_some();
        changed |= self.y_range.update_changed(id, v).context("y_range")?.is_some();
        changed |= self.z_label.update_changed(id, v).context("z_label")?.is_some();
        changed |= self.z_range.update_changed(id, v).context("z_range")?.is_some();
        Ok(changed)
    }
}

impl Size {
    fn update_changed(&mut self, id: ExprId, v: &Value) -> Result<bool> {
        let mut changed = false;
        changed |= self.height.update_changed(id, v).context("height")?.is_some();
        changed |= self.width.update_changed(id, v).context("width")?.is_some();
        Ok(changed)
    }
}

pub(crate) struct ChartW {
    gx: GXHandle,
    datasets_ref: Ref,
    datasets: LPooled<Vec<DatasetEntry>>,
    bars: BarSlots,
    /// What the plot is drawn from: a change redraws it.
    drawn: Drawn,
    size: Size,
    /// Which chart a `ChartState`'s view was taken on.
    id: ChartId,
    /// The mode the data asks for, `Empty` when datasets disagree.
    mode: ChartMode,
    /// The disagreement last reported, so it is reported once.
    conflict: Option<(ChartMode, ChartMode)>,
    cache: iced_canvas::Cache<Renderer>,
    plot_info: Cell<Option<PlotInfo>>,
    cached_view: Cell<Option<ViewState>>,
}

impl ChartW {
    pub(crate) async fn compile(gx: GXHandle, source: Value) -> Result<GuiW> {
        let (datasets_ref, drawn, size) = try_join!(
            gx.compile_field(&source, "datasets"),
            Drawn::compile(&gx, &source),
            Size::compile(&gx, &source),
        )
        .context("chart")?;
        let entries = match datasets_ref.last.as_ref() {
            Some(v) => compile_datasets(&gx, v.clone()).await?,
            None => LPooled::take(),
        };
        let mut chart = Self {
            gx: gx.clone(),
            datasets_ref,
            datasets: entries,
            bars: BarSlots::default(),
            drawn,
            size,
            id: ChartId::new(),
            mode: ChartMode::Empty,
            conflict: None,
            cache: iced_canvas::Cache::new(),
            plot_info: Cell::new(None),
            cached_view: Cell::new(None),
        };
        chart.refresh_data();
        Ok(GuiW::new(chart))
    }

    pub(crate) fn bar_categories(&self) -> &[ArcStr] {
        &self.bars.categories
    }

    #[cfg(test)]
    pub(crate) fn plot_info(&self) -> Option<PlotInfo> {
        self.plot_info.get()
    }

    #[cfg(test)]
    pub(crate) fn bar_value(&self, series: usize, slot: usize) -> Option<f64> {
        self.bars.value(series, slot)
    }

    #[cfg(test)]
    pub(crate) fn datasets_ref(&self) -> &Ref {
        &self.datasets_ref
    }

    #[cfg(test)]
    pub(crate) fn datasets(&self) -> &[DatasetEntry] {
        &self.datasets
    }

    #[cfg(test)]
    pub(crate) fn mode(&self) -> ChartMode {
        self.mode
    }

    /// Rebuild derived data, reporting a new mode disagreement.
    fn refresh_data(&mut self) {
        self.bars.rebuild(&self.datasets);
        match ChartMode::of(&self.datasets) {
            Ok(mode) => {
                self.mode = mode;
                self.conflict = None;
            }
            Err(pair) => {
                if self.conflict != Some(pair) {
                    error!("chart: cannot mix {:?} and {:?} datasets", pair.0, pair.1);
                }
                self.mode = ChartMode::Empty;
                self.conflict = Some(pair);
            }
        }
    }
}

impl GuiWidget for ChartW {
    #[cfg(test)]
    fn as_any(&self) -> &dyn std::any::Any {
        self
    }

    fn handle_update(
        &mut self,
        rt: &tokio::runtime::Handle,
        id: ExprId,
        v: &Value,
    ) -> Result<bool> {
        let mut changed = false;
        if id == self.datasets_ref.id && self.datasets_ref.last.as_ref() != Some(v) {
            self.datasets = rt
                .block_on(compile_datasets(&self.gx, v.clone()))
                .context("chart datasets recompile")?;
            self.datasets_ref.last = Some(v.clone());
            self.cache.clear();
            changed = true;
        }
        for ds in self.datasets.iter_mut() {
            let updated = match ds {
                DatasetEntry::XY { data, .. } => data.update_changed(id, v)?.is_some(),
                DatasetEntry::Bar { data, .. } | DatasetEntry::Pie { data, .. } => {
                    data.update_changed(id, v)?.is_some()
                }
                DatasetEntry::Candlestick { data, .. } => {
                    data.update_changed(id, v)?.is_some()
                }
                DatasetEntry::ErrorBar { data, .. } => {
                    data.update_changed(id, v)?.is_some()
                }
                DatasetEntry::Scatter3D { data, .. }
                | DatasetEntry::Line3D { data, .. } => {
                    data.update_changed(id, v)?.is_some()
                }
                DatasetEntry::Surface { data, .. } => {
                    data.update_changed(id, v)?.is_some()
                }
            };
            if updated {
                self.cache.clear();
                changed = true;
            }
        }
        if changed {
            self.refresh_data();
        }
        if self.drawn.update_changed(id, v).context("chart")? {
            self.cache.clear();
            changed = true;
        }
        changed |= self.size.update_changed(id, v).context("chart size")?;
        Ok(changed)
    }

    fn view(&self) -> IcedElement<'_> {
        let mut c = iced_canvas::Canvas::new(self);
        if let Some(w) = self.size.width.t.as_ref() {
            c = c.width(w.0);
        }
        if let Some(h) = self.size.height.t.as_ref() {
            c = c.height(h.0);
        }
        c.into()
    }
}
