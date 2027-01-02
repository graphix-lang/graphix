use super::{Echoes, GuiW, GuiWidget, Handler, IcedElement, Message, MessageShell};
use crate::types::{FontV, LengthV, PaddingV, TextSizeV};
use anyhow::{Context, Result};
use arcstr::ArcStr;
use graphix_compiler::{
    expr::ExprId,
    rt::{GXBatch, GXHandle, TRef},
};
use iced_widget as widget;
use netidx::{protocol::valarray::ValArray, publisher::Value};

graphix_compiler::rt::props! {
    struct Props {
        disabled: bool,
        font: Option<FontV>,
        is_secure: bool,
        padding: PaddingV,
        placeholder: ArcStr,
        size: Option<TextSizeV>,
        width: LengthV,
    }
}

pub(crate) struct TextInputW {
    gx: GXHandle,
    p: Props,
    value: TRef<ArcStr>,
    on_input: Handler,
    on_submit: Handler,
    /// What on_input sent that the value has not echoed yet.
    echoes: Echoes<ArcStr>,
}

impl TextInputW {
    pub(crate) fn compile_in(b: &mut GXBatch<'_>, source: Value) -> Result<GuiW> {
        let p = Props::compile_in(b, &source).context("text_input")?;
        let value = b.compile_field(&source, "value").context("text_input")?;
        let on_input = Handler::field_in(b, &source, "on_input").context("text_input")?;
        let on_submit =
            Handler::field_in(b, &source, "on_submit").context("text_input")?;
        let value = TRef::new(value).context("text_input value")?;
        Ok(GuiW::new(Self {
            gx: b.handle().clone(),
            p,
            value,
            on_input,
            on_submit,
            echoes: Echoes::new(),
        }))
    }
}

impl GuiWidget for TextInputW {
    fn handle_update(
        &mut self,
        rt: &tokio::runtime::Handle,
        id: ExprId,
        v: &Value,
    ) -> Result<bool> {
        let mut changed = self.p.update(id, v).context("text_input")?;
        if let Some(value) =
            self.value.update_changed(id, v).context("text_input value")?
        {
            self.echoes.delivered(value);
            changed = true;
        }
        self.on_input
            .update(rt, &self.gx, id, v, &mut changed)
            .context("text_input on_input recompile")?;
        self.on_submit
            .update(rt, &self.gx, id, v, &mut changed)
            .context("text_input on_submit recompile")?;
        Ok(self.echoes.update(&self.gx, id, &self.on_input) || changed)
    }

    fn idle(&mut self) -> bool {
        self.echoes.idle()
    }

    fn view(&self) -> IcedElement<'_> {
        let val = self.echoes.shown(self.value.t.as_ref()).map_or("", |v| v.as_str());
        let placeholder = self.p.placeholder.t.as_deref().unwrap_or("");
        let mut ti = widget::TextInput::new(placeholder, val);
        if !self.p.disabled.t.unwrap_or(false) {
            if let Some(callable) = &self.on_input.f {
                let id = callable.id();
                ti = ti.on_input(move |s| {
                    Message::Call(id, ValArray::from_iter([Value::String(s.into())]))
                });
            }
            if let Some(callable) = &self.on_submit.f {
                ti = ti.on_submit(Message::Call(
                    callable.id(),
                    ValArray::from_iter([Value::Null]),
                ));
            }
        }
        if self.p.is_secure.t == Some(true) {
            ti = ti.secure(true);
        }
        if let Some(w) = self.p.width.t.as_ref() {
            ti = ti.width(w.0);
        }
        if let Some(p) = self.p.padding.t.as_ref() {
            ti = ti.padding(p.0);
        }
        if let Some(Some(TextSizeV(sz))) = self.p.size.t {
            ti = ti.size(sz);
        }
        if let Some(Some(f)) = self.p.font.t.as_ref() {
            ti = ti.font(f.0);
        }
        ti.into()
    }

    fn on_message(&mut self, msg: &Message, shell: &mut MessageShell) -> bool {
        self.echoes.on_call(msg, &self.on_input, shell, |v| match v {
            Value::String(s) => Some(s.clone()),
            _ => None,
        })
    }
}
