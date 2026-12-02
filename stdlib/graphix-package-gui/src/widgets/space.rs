use super::{GuiW, GuiWidget, IcedElement};
use crate::types::LengthV;
use anyhow::{Context, Result};
use graphix_compiler::expr::ExprId;
use graphix_compiler::rt::GXHandle;
use iced_widget as widget;
use netidx::publisher::Value;

graphix_compiler::rt::props! {
    struct Props {
        height: LengthV,
        width: LengthV,
    }
}

pub(crate) struct SpaceW(Props);

impl SpaceW {
    pub(crate) async fn compile(gx: GXHandle, source: Value) -> Result<GuiW> {
        Ok(GuiW::new(Self(Props::compile(&gx, &source).await.context("space")?)))
    }
}

impl GuiWidget for SpaceW {
    fn handle_update(
        &mut self,
        _rt: &tokio::runtime::Handle,
        id: ExprId,
        v: &Value,
    ) -> Result<bool> {
        self.0.update(id, v).context("space")
    }

    fn view(&self) -> IcedElement<'_> {
        let mut s = widget::Space::new();
        if let Some(w) = self.0.width.t.as_ref() {
            s = s.width(w.0);
        }
        if let Some(h) = self.0.height.t.as_ref() {
            s = s.height(h.0);
        }
        s.into()
    }
}
