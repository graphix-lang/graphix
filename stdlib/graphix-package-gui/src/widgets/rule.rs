use super::{GuiW, GuiWidget, IcedElement};
use anyhow::{Context, Result};
use graphix_compiler::{expr::ExprId, rt::GXBatch};
use iced_widget::rule;
use netidx::publisher::Value;

graphix_compiler::rt::props! {
    struct HorizontalProps {
        height: f64,
    }
}

pub(crate) struct HorizontalRuleW(HorizontalProps);

impl HorizontalRuleW {
    pub(crate) fn compile_in(b: &mut GXBatch<'_>, source: Value) -> Result<GuiW> {
        let p = HorizontalProps::compile_in(b, &source).context("horizontal_rule")?;
        Ok(GuiW::new(Self(p)))
    }
}

impl GuiWidget for HorizontalRuleW {
    fn handle_update(
        &mut self,
        _rt: &tokio::runtime::Handle,
        id: ExprId,
        v: &Value,
    ) -> Result<bool> {
        self.0.update(id, v).context("horizontal_rule")
    }

    fn view(&self) -> IcedElement<'_> {
        rule::horizontal(self.0.height.t.unwrap_or(1.0) as f32).into()
    }
}

graphix_compiler::rt::props! {
    struct VerticalProps {
        width: f64,
    }
}

pub(crate) struct VerticalRuleW(VerticalProps);

impl VerticalRuleW {
    pub(crate) fn compile_in(b: &mut GXBatch<'_>, source: Value) -> Result<GuiW> {
        let p = VerticalProps::compile_in(b, &source).context("vertical_rule")?;
        Ok(GuiW::new(Self(p)))
    }
}

impl GuiWidget for VerticalRuleW {
    fn handle_update(
        &mut self,
        _rt: &tokio::runtime::Handle,
        id: ExprId,
        v: &Value,
    ) -> Result<bool> {
        self.0.update(id, v).context("vertical_rule")
    }

    fn view(&self) -> IcedElement<'_> {
        rule::vertical(self.0.width.t.unwrap_or(1.0) as f32).into()
    }
}
