use super::{Child, GuiW, GuiWidget, Handler, IcedElement, Message};
use crate::types::{LengthV, PaddingV};
use anyhow::{Context, Result};
use graphix_compiler::{
    expr::ExprId,
    rt::{GXBatch, GXHandle},
};
use iced_widget as widget;
use netidx::{protocol::valarray::ValArray, publisher::Value};

graphix_compiler::rt::props! {
    struct Props {
        disabled: bool,
        height: LengthV,
        padding: PaddingV,
        width: LengthV,
    }
}

pub(crate) struct ButtonW {
    gx: GXHandle,
    p: Props,
    on_press: Handler,
    child: Child,
}

impl ButtonW {
    pub(crate) fn compile_in(b: &mut GXBatch<'_>, source: Value) -> Result<GuiW> {
        let p = Props::compile_in(b, &source).context("button")?;
        let on_press = Handler::field_in(b, &source, "on_press").context("button")?;
        let child = Child::field_in(b, &source, "child").context("button")?;
        Ok(GuiW::new(Self { gx: b.handle().clone(), p, on_press, child }))
    }
}

impl GuiWidget for ButtonW {
    fn for_each_child_mut(&mut self, f: &mut dyn FnMut(&mut GuiW)) {
        f(&mut self.child.w);
    }

    fn handle_update(
        &mut self,
        rt: &tokio::runtime::Handle,
        id: ExprId,
        v: &Value,
    ) -> Result<bool> {
        let mut changed = self.p.update(id, v).context("button")?;
        self.on_press
            .update(rt, &self.gx, id, v, &mut changed)
            .context("button on_press")?;
        changed |= self.child.update(rt, &self.gx, id, v).context("button child")?;
        Ok(changed)
    }

    fn view(&self) -> IcedElement<'_> {
        let mut btn = widget::Button::new(self.child.w.view());
        if !self.p.disabled.t.unwrap_or(false) {
            if let Some(callable) = &self.on_press.f {
                btn = btn.on_press(Message::Call(
                    callable.id(),
                    ValArray::from_iter([Value::Null]),
                ));
            }
        }
        if let Some(w) = self.p.width.t.as_ref() {
            btn = btn.width(w.0);
        }
        if let Some(h) = self.p.height.t.as_ref() {
            btn = btn.height(h.0);
        }
        if let Some(p) = self.p.padding.t.as_ref() {
            btn = btn.padding(p.0);
        }
        btn.into()
    }
}
