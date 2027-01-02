use super::{Child, GuiW, GuiWidget, IcedElement};
use crate::types::TooltipPositionV;
use anyhow::{Context, Result};
use graphix_compiler::{
    expr::ExprId,
    rt::{GXBatch, GXHandle},
};
use iced_widget as widget;
use netidx::publisher::Value;

graphix_compiler::rt::props! {
    struct Props {
        gap: Option<f64>,
        position: TooltipPositionV,
    }
}

pub(crate) struct TooltipW {
    gx: GXHandle,
    p: Props,
    child: Child,
    tip: Child,
}

impl TooltipW {
    pub(crate) fn compile_in(b: &mut GXBatch<'_>, source: Value) -> Result<GuiW> {
        let p = Props::compile_in(b, &source).context("tooltip")?;
        let child = Child::field_in(b, &source, "child").context("tooltip")?;
        let tip = Child::field_in(b, &source, "tip").context("tooltip")?;
        Ok(GuiW::new(Self { gx: b.handle().clone(), p, child, tip }))
    }
}

impl GuiWidget for TooltipW {
    fn for_each_child_mut(&mut self, f: &mut dyn FnMut(&mut GuiW)) {
        f(&mut self.child.w);
        f(&mut self.tip.w);
    }

    fn handle_update(
        &mut self,
        rt: &tokio::runtime::Handle,
        id: ExprId,
        v: &Value,
    ) -> Result<bool> {
        let mut changed = self.p.update(id, v).context("tooltip")?;
        changed |=
            self.child.update(rt, &self.gx, id, v).context("tooltip child recompile")?;
        changed |=
            self.tip.update(rt, &self.gx, id, v).context("tooltip tip recompile")?;
        Ok(changed)
    }

    fn view(&self) -> IcedElement<'_> {
        let pos = self
            .p
            .position
            .t
            .as_ref()
            .map(|p| p.0)
            .unwrap_or(widget::tooltip::Position::Bottom);
        let mut tt = widget::Tooltip::new(self.child.w.view(), self.tip.w.view(), pos);
        if let Some(Some(g)) = self.p.gap.t {
            tt = tt.gap(g as f32);
        }
        tt.into()
    }
}
