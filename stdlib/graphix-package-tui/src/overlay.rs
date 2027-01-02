use super::{
    SizeReport, TuiW, TuiWidget, compile_in, compile_list_in, layout::ConstraintV,
    reconcile_batch, update_children,
};
use anyhow::{Context, Result};
use async_trait::async_trait;
use graphix_compiler::{
    expr::ExprId,
    rt::{GXBatch, GXHandle, Ref},
};
use netidx::publisher::Value;
use netidx_derive::FromValue;
use ratatui::{
    Frame,
    layout::{Constraint, Flex, Layout, Rect},
    widgets::Clear,
};

graphix_compiler::rt::props! {
    struct LayerProps {
        height: ConstraintV,
        width: ConstraintV,
    }
}

struct LayerW {
    p: LayerProps,
    child: TuiW,
    size: SizeReport,
}

impl LayerW {
    fn compile_in(b: &mut GXBatch<'_>, v: Value) -> Result<Self> {
        let p = LayerProps::compile_in(b, &v).context("layer")?;
        let size = SizeReport::compile_in(b, &v)?;
        #[derive(FromValue)]
        #[value(shape = "graphix_compiler::rep::GraphixShape")]
        struct Fields {
            child: Value,
        }
        let Fields { child } = v.cast_to().context("layer fields")?;
        let child = compile_in(b, child).context("compiling layer child")?;
        Ok(Self { p, child, size })
    }

    /// The layer's rectangle: centered in `rect`, sized by the
    /// constraints (60% until the refs deliver).
    fn rect(&self, rect: Rect) -> Rect {
        let width = self.p.width.t.map_or(Constraint::Percentage(60), |c| c.0);
        let height = self.p.height.t.map_or(Constraint::Percentage(60), |c| c.0);
        let [rect] = Layout::horizontal([width]).flex(Flex::Center).areas(rect);
        let [rect] = Layout::vertical([height]).flex(Flex::Center).areas(rect);
        rect
    }
}

pub(super) struct OverlayW {
    gx: GXHandle,
    base: TuiW,
    layers: Vec<(Value, LayerW)>,
    layers_ref: Ref,
}

impl OverlayW {
    pub(super) fn compile_in(b: &mut GXBatch<'_>, v: Value) -> Result<TuiW> {
        #[derive(FromValue)]
        #[value(shape = "graphix_compiler::rep::GraphixShape")]
        struct Fields {
            base: Value,
        }
        let Fields { base } = v.clone().cast_to().context("overlay fields")?;
        let base = compile_in(b, base).context("compiling overlay base")?;
        let layers_ref = b.compile_field(&v, "layers").context("compiling layers ref")?;
        let mut t = Self { gx: b.handle().clone(), base, layers: vec![], layers_ref };
        if let Some(v) = t.layers_ref.last.clone() {
            compile_list_in(b, v, &mut t.layers, LayerW::compile_in)?;
        }
        Ok(TuiW::new(t))
    }

    async fn set_layers(&mut self, v: Value) -> Result<()> {
        self.layers_ref.last = None;
        reconcile_batch(
            &self.gx,
            &mut self.layers,
            v.clone().cast_to()?,
            LayerW::compile_in,
        )
        .await?;
        self.layers_ref.last = Some(v);
        Ok(())
    }
}

#[async_trait]
impl TuiWidget for OverlayW {
    async fn handle_event(&mut self, v: Value) -> Result<()> {
        match self.layers.last_mut() {
            Some((_, l)) => l.child.handle_event(v).await,
            None => self.base.handle_event(v).await,
        }
    }

    fn event_in_flight(&self) -> bool {
        self.layers.iter().any(|(_, l)| l.child.event_in_flight())
            || self.base.event_in_flight()
    }

    fn handle_update<'a>(
        &'a mut self,
        id: ExprId,
        v: &'a Value,
    ) -> Result<crate::PendingUpdate<'a>> {
        if self.layers_ref.id == id {
            if self.layers_ref.last.as_ref() == Some(v) {
                return Ok(None);
            }
            return Ok(Some(Box::pin(self.set_layers(v.clone()))));
        }
        for (_, l) in &mut self.layers {
            l.p.update_changed(id, v).context("layer")?;
        }
        update_children(
            std::iter::once(&mut self.base)
                .chain(self.layers.iter_mut().map(|(_, l)| &mut l.child)),
            id,
            v,
        )
    }

    fn draw(&mut self, frame: &mut Frame, rect: Rect) -> Result<()> {
        self.base.draw(frame, rect)?;
        for (_, l) in &mut self.layers {
            let lrect = l.rect(rect);
            l.size.report(lrect)?;
            frame.render_widget(Clear, lrect);
            l.child.draw(frame, lrect)?;
        }
        Ok(())
    }
}
