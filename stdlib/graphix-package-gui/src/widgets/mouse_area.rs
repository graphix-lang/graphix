use super::{Child, GuiW, GuiWidget, Handler, IcedElement, Message};
use anyhow::{Context, Result};
use arcstr::{ArcStr, literal};
use graphix_compiler::{
    expr::ExprId,
    rep,
    rt::{CallableId, GXBatch, GXHandle},
};
use iced_widget as widget;
use netidx::{protocol::valarray::ValArray, publisher::Value};

/// The call of `id` with the `MouseButton` `tag`.
fn button_call(id: CallableId, tag: ArcStr) -> Message {
    Message::Call(id, ValArray::from_iter([rep::make_variant(tag, [])]))
}

pub(crate) struct MouseAreaW {
    gx: GXHandle,
    child: Child,
    on_press: Handler,
    on_release: Handler,
    on_enter: Handler,
    on_exit: Handler,
    on_move: Handler,
}

impl MouseAreaW {
    pub(crate) fn compile_in(b: &mut GXBatch<'_>, source: Value) -> Result<GuiW> {
        let child = Child::field_in(b, &source, "child").context("mouse_area")?;
        let on_press = Handler::field_in(b, &source, "on_press").context("mouse_area")?;
        let on_release =
            Handler::field_in(b, &source, "on_release").context("mouse_area")?;
        let on_enter = Handler::field_in(b, &source, "on_enter").context("mouse_area")?;
        let on_exit = Handler::field_in(b, &source, "on_exit").context("mouse_area")?;
        let on_move = Handler::field_in(b, &source, "on_move").context("mouse_area")?;
        Ok(GuiW::new(Self {
            gx: b.handle().clone(),
            child,
            on_press,
            on_release,
            on_enter,
            on_exit,
            on_move,
        }))
    }
}

impl GuiWidget for MouseAreaW {
    fn for_each_child_mut(&mut self, f: &mut dyn FnMut(&mut GuiW)) {
        f(&mut self.child.w);
    }

    fn handle_update(
        &mut self,
        rt: &tokio::runtime::Handle,
        id: ExprId,
        v: &Value,
    ) -> Result<bool> {
        let mut changed = false;
        changed |= self
            .child
            .update(rt, &self.gx, id, v)
            .context("mouse_area child recompile")?;
        self.on_press
            .update(rt, &self.gx, id, v, &mut changed)
            .context("mouse_area on_press recompile")?;
        self.on_release
            .update(rt, &self.gx, id, v, &mut changed)
            .context("mouse_area on_release recompile")?;
        self.on_enter
            .update(rt, &self.gx, id, v, &mut changed)
            .context("mouse_area on_enter recompile")?;
        self.on_exit
            .update(rt, &self.gx, id, v, &mut changed)
            .context("mouse_area on_exit recompile")?;
        self.on_move
            .update(rt, &self.gx, id, v, &mut changed)
            .context("mouse_area on_move recompile")?;
        Ok(changed)
    }

    fn view(&self) -> IcedElement<'_> {
        let mut ma = widget::MouseArea::new(self.child.w.view());
        if let Some(c) = &self.on_press.f {
            let id = c.id();
            ma = ma.on_press(button_call(id, literal!("Left")));
            ma = ma.on_right_press(button_call(id, literal!("Right")));
            ma = ma.on_middle_press(button_call(id, literal!("Middle")));
        }
        if let Some(c) = &self.on_release.f {
            let id = c.id();
            ma = ma.on_release(button_call(id, literal!("Left")));
            ma = ma.on_right_release(button_call(id, literal!("Right")));
            ma = ma.on_middle_release(button_call(id, literal!("Middle")));
        }
        if let Some(c) = &self.on_enter.f {
            ma = ma.on_enter(Message::Call(c.id(), ValArray::from_iter([Value::Null])));
        }
        if let Some(c) = &self.on_exit.f {
            ma = ma.on_exit(Message::Call(c.id(), ValArray::from_iter([Value::Null])));
        }
        if let Some(c) = &self.on_move.f {
            let id = c.id();
            ma = ma.on_move(move |point| {
                let point_val = rep::structure([
                    (literal!("x"), Value::F64(point.x as f64)),
                    (literal!("y"), Value::F64(point.y as f64)),
                ]);
                Message::Call(id, ValArray::from_iter([point_val]))
            });
        }
        ma.into()
    }
}
