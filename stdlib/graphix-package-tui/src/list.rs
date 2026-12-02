use super::{
    HighlightSpacingV, LineV, StyleV, TuiW, TuiWidget, into_borrowed_line,
    validate::Index,
};
use anyhow::{Context, Result};
use arcstr::ArcStr;
use async_trait::async_trait;
use graphix_compiler::expr::ExprId;
use graphix_compiler::rt::GXHandle;
use netidx::publisher::Value;
use ratatui::{
    Frame,
    layout::Rect,
    widgets::{List, ListState},
};
use unicode_truncate::UnicodeTruncateStr;

graphix_compiler::rt::props! {
    struct Props {
        highlight_spacing: Option<HighlightSpacingV>,
        highlight_style: Option<StyleV>,
        highlight_symbol: Option<ArcStr>,
        items: Vec<LineV>,
        repeat_highlight_symbol: Option<bool>,
        scroll: Option<Index>,
        selected: Option<Index>,
        style: Option<StyleV>,
    }
}

pub(super) struct ListW {
    p: Props,
    /// ratatui's offset when no scroll is set, which follows the selection
    state: ListState,
}

impl ListW {
    pub(super) async fn compile(gx: GXHandle, v: Value) -> Result<TuiW> {
        let p = Props::compile(&gx, &v).await.context("list")?;
        Ok(TuiW::new(Self { p, state: ListState::default() }))
    }
}

#[async_trait]
impl TuiWidget for ListW {
    fn handle_update<'a>(
        &'a mut self,
        id: ExprId,
        v: &'a Value,
    ) -> Result<crate::PendingUpdate<'a>> {
        self.p.update_changed(id, v).context("list")?;
        Ok(None)
    }

    fn draw(&mut self, frame: &mut Frame, rect: Rect) -> Result<()> {
        let p = &self.p;
        let items = p.items.t.as_deref().unwrap_or(&[]);
        let selected = p.selected.t.flatten().map(|i| i.0);
        let offset = p.scroll.t.flatten().map_or(self.state.offset(), |s| s.0);
        let (slice, local_offset, local_selected, base) =
            if items.is_empty() || rect.height == 0 {
                (&items[..0], 0, selected, 0)
            } else {
                let len = items.len();
                let h = rect.height as usize;
                let off = offset.min(len - 1);
                let sel = selected.map(|i| i.min(len - 1));
                let start = match sel {
                    Some(s) if s < off => s,
                    Some(s) if s >= off.saturating_add(h) => s + 1 - h,
                    _ => off,
                };
                let end = start.saturating_add(h).min(len);
                (&items[start..end], 0, sel.map(|s| s - start), start)
            };
        let mut list = List::new(slice.iter().map(|l| into_borrowed_line(&l.0)));
        if let Some(Some(hs)) = &p.highlight_spacing.t {
            list = list.highlight_spacing(hs.0.clone());
        }
        if let Some(Some(s)) = &p.highlight_style.t {
            list = list.highlight_style(s.0);
        }
        if let Some(Some(sym)) = &p.highlight_symbol.t {
            list = list.highlight_symbol(sym.unicode_truncate(rect.width as usize).0);
        }
        if let Some(Some(r)) = p.repeat_highlight_symbol.t {
            list = list.repeat_highlight_symbol(r);
        }
        if let Some(Some(s)) = &p.style.t {
            list = list.style(s.0);
        }
        self.state.select(local_selected);
        *self.state.offset_mut() = local_offset;
        frame.render_stateful_widget(list, rect, &mut self.state);
        if !slice.is_empty() {
            *self.state.offset_mut() = self.state.offset().saturating_add(base);
            if let Some(s) = self.state.selected() {
                self.state.select(Some(s.saturating_add(base)));
            }
        }
        Ok(())
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::testing::DEFAULT_REGISTER;
    use graphix_package_core::testing::Fixture;

    #[tokio::test]
    async fn unchanged_items_delivery_skips_reconversion() -> Result<()> {
        let (f, value) = Fixture::new(
            r#"use tui::{line, list::list};
let items = [line("a"), line("b")];
let result = list(&items)"#,
            DEFAULT_REGISTER,
            |_| {},
        )
        .await?;
        let (_, [inner]) = graphix_compiler::rep::variant(&value).unwrap() else {
            unreachable!()
        };
        let mut w =
            ListW { p: Props::compile(&f.gx, inner).await?, state: ListState::default() };
        let id = w.p.items.r.id;
        let same = w.p.items.r.last.clone().unwrap();
        assert_eq!(w.p.items.t.as_ref().unwrap().len(), 2);
        w.p.items.t.as_mut().unwrap().clear();
        w.handle_update(id, &same)?;
        assert!(w.p.items.t.as_ref().unwrap().is_empty());
        let empty = Value::Array(netidx::protocol::valarray::ValArray::default());
        w.handle_update(id, &empty)?;
        w.handle_update(id, &same)?;
        assert_eq!(w.p.items.t.as_ref().unwrap().len(), 2);
        Ok(())
    }
}
