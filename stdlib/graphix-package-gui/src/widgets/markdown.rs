use super::{GuiW, Handler, IcedElement, Message};
use crate::types::{LengthV, TextSizeV};
use anyhow::{Context, Result};
use arcstr::ArcStr;
use futures::try_join;
use graphix_compiler::expr::ExprId;
use graphix_compiler::rt::GXHandle;
use iced_widget as widget;
use netidx::{protocol::valarray::ValArray, publisher::Value};

graphix_compiler::rt::props! {
    struct Props {
        content: ArcStr,
        spacing: Option<f64>,
        text_size: Option<TextSizeV>,
        width: LengthV,
    }
}

pub(crate) struct MarkdownW {
    gx: GXHandle,
    p: Props,
    on_link: Handler,
    items: Vec<widget::markdown::Item>,
}

impl MarkdownW {
    pub(crate) async fn compile(gx: GXHandle, source: Value) -> Result<GuiW> {
        let (p, on_link) = try_join!(
            Props::compile(&gx, &source),
            Handler::field(&gx, &source, "on_link"),
        )
        .context("markdown")?;
        let items = Self::parse(&p);
        Ok(GuiW::new(Self { gx, p, on_link, items }))
    }
}

impl MarkdownW {
    fn parse(p: &Props) -> Vec<widget::markdown::Item> {
        match p.content.t.as_deref() {
            Some(s) => widget::markdown::parse(s).collect(),
            None => vec![],
        }
    }
}

impl super::GuiWidget for MarkdownW {
    fn handle_update(
        &mut self,
        rt: &tokio::runtime::Handle,
        id: ExprId,
        v: &Value,
    ) -> Result<bool> {
        let content_changed =
            self.p.content.update_changed(id, v).context("markdown content")?.is_some();
        let mut changed = content_changed
            | self.p.spacing.update_changed(id, v).context("markdown spacing")?.is_some()
            | self
                .p
                .text_size
                .update_changed(id, v)
                .context("markdown text_size")?
                .is_some()
            | self.p.width.update_changed(id, v).context("markdown width")?.is_some();
        if content_changed {
            self.items = Self::parse(&self.p);
        }
        self.on_link
            .update(rt, &self.gx, id, v, &mut changed)
            .context("markdown on_link recompile")?;
        Ok(changed)
    }

    fn view(&self) -> IcedElement<'_> {
        let text_size = self.p.text_size.t.flatten().map_or(16.0, |s| s.0);
        let palette = crate::theme::view_theme().palette();
        let mut settings = widget::markdown::Settings::with_text_size(
            text_size,
            widget::markdown::Style::from_palette(palette),
        );
        if let Some(Some(sp)) = self.p.spacing.t.filter(|s| s.is_some_and(f64::is_finite))
        {
            settings.spacing = (sp as f32).into();
        }
        let on_link_id = self.on_link.id();
        let md: iced_core::Element<'_, widget::markdown::Uri, _, _> =
            widget::markdown::view(&self.items, settings);
        let element = md.map(move |uri| match on_link_id {
            Some(id) => {
                Message::Call(id, ValArray::from_iter([Value::String(uri.into())]))
            }
            None => Message::Nop,
        });
        let mut container = iced_widget::Container::new(element);
        if let Some(w) = self.p.width.t.as_ref() {
            container = container.width(w.0);
        }
        container.into()
    }
}
