use super::{
    Child, GuiW, GuiWidget, Handler, IcedElement, Message,
    iced_keyboard_area::KeyboardArea,
};
use anyhow::{Context, Result};
use arcstr::literal;
use compact_str::format_compact;
use graphix_compiler::{
    expr::ExprId,
    rep,
    rt::{GXBatch, GXHandle},
};
use iced_core::keyboard;
use netidx::{protocol::valarray::ValArray, publisher::Value};

pub(crate) struct KeyboardAreaW {
    gx: GXHandle,
    child: Child,
    on_key_press: Handler,
    on_key_release: Handler,
}

impl KeyboardAreaW {
    pub(crate) fn compile_in(b: &mut GXBatch<'_>, source: Value) -> Result<GuiW> {
        let child = Child::field_in(b, &source, "child").context("keyboard_area")?;
        let on_key_press =
            Handler::field_in(b, &source, "on_key_press").context("keyboard_area")?;
        let on_key_release =
            Handler::field_in(b, &source, "on_key_release").context("keyboard_area")?;
        Ok(GuiW::new(Self {
            gx: b.handle().clone(),
            child,
            on_key_press,
            on_key_release,
        }))
    }
}

/// The `KeyEvent` a key's callback is called with. A named key is spelled
/// as iced names it (`Enter`, `ArrowUp`): keyboard_area.md documents those.
pub(crate) fn key_event_to_value(
    key: &keyboard::Key,
    modifiers: keyboard::Modifiers,
    text: Option<&str>,
    repeat: bool,
) -> Value {
    let key = match key.as_ref() {
        keyboard::Key::Character(c) => Value::String(c.into()),
        keyboard::Key::Named(named) => {
            Value::String(format_compact!("{named:?}").as_str().into())
        }
        keyboard::Key::Unidentified => Value::String(literal!("Unidentified")),
    };
    // winit gives the control character a key types ("\r" for Enter)
    let printable = text.filter(|t| !t.chars().any(char::is_control));
    let mods = rep::structure([
        (literal!("alt"), Value::Bool(modifiers.alt())),
        (literal!("ctrl"), Value::Bool(modifiers.control())),
        (literal!("logo"), Value::Bool(modifiers.logo())),
        (literal!("shift"), Value::Bool(modifiers.shift())),
    ]);
    rep::structure([
        (literal!("key"), key),
        (literal!("modifiers"), mods),
        (literal!("repeat"), Value::Bool(repeat)),
        (literal!("text"), Value::String(printable.unwrap_or("").into())),
    ])
}

impl GuiWidget for KeyboardAreaW {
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
            .context("keyboard_area child recompile")?;
        self.on_key_press
            .update(rt, &self.gx, id, v, &mut changed)
            .context("keyboard_area on_key_press recompile")?;
        self.on_key_release
            .update(rt, &self.gx, id, v, &mut changed)
            .context("keyboard_area on_key_release recompile")?;
        Ok(changed)
    }

    fn view(&self) -> IcedElement<'_> {
        let mut ka = KeyboardArea::new(self.child.w.view());
        if let Some(c) = &self.on_key_press.f {
            let id = c.id();
            ka = ka.on_key_press(move |key, mods, text, repeat| {
                let ev = key_event_to_value(key, mods, text, repeat);
                Some(Message::Call(id, ValArray::from_iter([ev])))
            });
        }
        if let Some(c) = &self.on_key_release.f {
            let id = c.id();
            ka = ka.on_key_release(move |key, mods, text, repeat| {
                let ev = key_event_to_value(key, mods, text, repeat);
                Some(Message::Call(id, ValArray::from_iter([ev])))
            });
        }
        ka.into()
    }
}
