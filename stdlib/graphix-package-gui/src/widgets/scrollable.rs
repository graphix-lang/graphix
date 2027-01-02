use super::{Child, GuiW, GuiWidget, Handler, IcedElement, Message};
use crate::types::{LengthV, ScrollDirectionV};
use anyhow::{Context, Result};
use graphix_compiler::{
    expr::ExprId,
    rep,
    rt::{GXBatch, GXHandle},
};
use iced_widget as widget;
use netidx::{protocol::valarray::ValArray, publisher::Value};

graphix_compiler::rt::props! {
    struct Props {
        direction: ScrollDirectionV,
        height: LengthV,
        width: LengthV,
    }
}

pub(crate) struct ScrollableW {
    gx: GXHandle,
    p: Props,
    child: Child,
    on_scroll: Handler,
}

impl ScrollableW {
    pub(crate) fn compile_in(b: &mut GXBatch<'_>, source: Value) -> Result<GuiW> {
        let p = Props::compile_in(b, &source).context("scrollable")?;
        let child = Child::field_in(b, &source, "child").context("scrollable")?;
        let on_scroll =
            Handler::field_in(b, &source, "on_scroll").context("scrollable")?;
        Ok(GuiW::new(Self { gx: b.handle().clone(), p, child, on_scroll }))
    }
}

impl GuiWidget for ScrollableW {
    fn for_each_child_mut(&mut self, f: &mut dyn FnMut(&mut GuiW)) {
        f(&mut self.child.w);
    }

    fn handle_update(
        &mut self,
        rt: &tokio::runtime::Handle,
        id: ExprId,
        v: &Value,
    ) -> Result<bool> {
        let mut changed = self.p.update(id, v).context("scrollable")?;
        changed |= self
            .child
            .update(rt, &self.gx, id, v)
            .context("scrollable child recompile")?;
        self.on_scroll
            .update(rt, &self.gx, id, v, &mut changed)
            .context("scrollable on_scroll recompile")?;
        Ok(changed)
    }

    fn view(&self) -> IcedElement<'_> {
        let mut sc = widget::Scrollable::new(self.child.w.view());
        if let Some(dir) = self.p.direction.t.as_ref() {
            sc = sc.direction(dir.0);
        }
        if let Some(w) = self.p.width.t.as_ref() {
            sc = sc.width(w.0);
        }
        if let Some(h) = self.p.height.t.as_ref() {
            sc = sc.height(h.0);
        }
        if let Some(c) = &self.on_scroll.f {
            let id = c.id();
            sc = sc.on_scroll(move |viewport| {
                let off = viewport.absolute_offset();
                let offset_val = rep::structure([
                    (arcstr::literal!("x"), Value::F64(off.x as f64)),
                    (arcstr::literal!("y"), Value::F64(off.y as f64)),
                ]);
                Message::Call(id, ValArray::from_iter([offset_val]))
            });
        }
        sc.into()
    }
}
