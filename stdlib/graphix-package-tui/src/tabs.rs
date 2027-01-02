use super::{
    LineV, SizeReport, SpanV, StyleV, TuiW, TuiWidget, compile_in, into_borrowed_line,
    reconcile_batch, update_children, validate::Index,
};
use anyhow::{Context, Result, bail};
use async_trait::async_trait;
use graphix_compiler::{
    expr::ExprId,
    rep,
    rt::{GXBatch, GXHandle, Ref},
};
use netidx::{protocol::valarray::ValArray, publisher::Value};
use poolshark::local::LPooled;
use ratatui::{Frame, layout::Rect, widgets::Tabs};

graphix_compiler::rt::props! {
    struct Props {
        divider: Option<SpanV>,
        highlight_style: Option<StyleV>,
        padding_left: Option<LineV>,
        padding_right: Option<LineV>,
        selected: Option<Index>,
        style: Option<StyleV>,
    }
}

pub(super) struct TabsW {
    gx: GXHandle,
    p: Props,
    titles: Vec<LineV>,
    tabs: Vec<(Value, TuiW)>,
    tabs_ref: Ref,
    size: SizeReport,
}

impl TabsW {
    fn parse_tabs(v: &Value) -> Result<(LPooled<Vec<LineV>>, LPooled<Vec<Value>>)> {
        let mut titles: LPooled<Vec<LineV>> = LPooled::take();
        let mut sources: LPooled<Vec<Value>> = LPooled::take();
        for tab in v.clone().cast_to::<ValArray>()?.iter() {
            let Some([title, source]) = rep::tuple_elems(tab) else {
                bail!("invalid tab {tab}")
            };
            titles.push(title.clone().cast_to()?);
            sources.push(source.clone());
        }
        Ok((titles, sources))
    }

    pub(super) fn compile_in(b: &mut GXBatch<'_>, v: Value) -> Result<TuiW> {
        let p = Props::compile_in(b, &v).context("tabs")?;
        let size = SizeReport::compile_in(b, &v)?;
        let tabs_ref = b.compile_field(&v, "tabs")?;
        let mut t = Self {
            gx: b.handle().clone(),
            p,
            titles: vec![],
            tabs: vec![],
            tabs_ref,
            size,
        };
        if let Some(v) = t.tabs_ref.last.as_ref() {
            let (mut titles, mut sources) = Self::parse_tabs(v)?;
            t.tabs.reserve(sources.len());
            for source in sources.drain(..) {
                let compiled = compile_in(b, source.clone())?;
                t.tabs.push((source, compiled));
            }
            t.titles.extend(titles.drain(..));
        }
        Ok(TuiW::new(t))
    }

    async fn set_tabs(&mut self, v: Value) -> Result<()> {
        self.tabs_ref.last = None;
        let (mut titles, sources) = Self::parse_tabs(&v)?;
        reconcile_batch(&self.gx, &mut self.tabs, sources, compile_in).await?;
        self.titles.clear();
        self.titles.extend(titles.drain(..));
        self.tabs_ref.last = Some(v);
        Ok(())
    }

    /// The tab shown: `selected`, at most the last tab.
    fn selected(&self) -> usize {
        let s = self.p.selected.t.flatten().map_or(0, |i| i.0);
        s.min(self.tabs.len().saturating_sub(1))
    }
}

#[async_trait]
impl TuiWidget for TabsW {
    async fn handle_event(&mut self, v: Value) -> Result<()> {
        let idx = self.selected();
        if let Some((_, child)) = self.tabs.get_mut(idx) {
            child.handle_event(v).await?;
        }
        Ok(())
    }

    fn event_in_flight(&self) -> bool {
        self.tabs.iter().any(|(_, child)| child.event_in_flight())
    }

    fn handle_update<'a>(
        &'a mut self,
        id: ExprId,
        v: &'a Value,
    ) -> Result<crate::PendingUpdate<'a>> {
        self.p.update_changed(id, v).context("tabs")?;
        if self.tabs_ref.id == id {
            if self.tabs_ref.last.as_ref() == Some(v) {
                return Ok(None);
            }
            return Ok(Some(Box::pin(self.set_tabs(v.clone()))));
        }
        update_children(self.tabs.iter_mut().map(|(_, c)| c), id, v)
    }

    fn draw(&mut self, frame: &mut Frame, rect: Rect) -> Result<()> {
        let idx = self.selected();
        let p = &self.p;
        let titles = self.titles.iter().map(|l| into_borrowed_line(&l.0));
        let mut t = Tabs::new(titles).select(idx);
        if let Some(Some(s)) = &p.style.t {
            t = t.style(s.0);
        }
        if let Some(Some(s)) = &p.highlight_style.t {
            t = t.highlight_style(s.0);
        }
        if let Some(Some(s)) = &p.divider.t {
            t = t.divider(s.0.clone());
        }
        if let Some(Some(l)) = &p.padding_left.t {
            t = t.padding_left(into_borrowed_line(&l.0));
        }
        if let Some(Some(r)) = &p.padding_right.t {
            t = t.padding_right(into_borrowed_line(&r.0));
        }
        let mut bar_rect = rect;
        bar_rect.height = bar_rect.height.min(1);
        frame.render_widget(t, bar_rect);
        let mut child_rect = rect;
        if child_rect.height > 0 {
            child_rect.y = child_rect.y.saturating_add(1);
            child_rect.height -= 1;
        }
        self.size.report(child_rect)?;
        if let Some((_, child)) = self.tabs.get_mut(idx) {
            child.draw(frame, child_rect)?;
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
    async fn set_tabs_preserves_titles_and_tabs_on_error_and_recovers() -> Result<()> {
        let (f, value) = Fixture::new(
            r#"
use tui::{line, tabs::tabs, text::text};
let result = tabs(&[(line("One"), text(&"alpha"))])
"#,
            DEFAULT_REGISTER,
            |_| {},
        )
        .await?;
        let (_, [inner]) = graphix_compiler::rep::variant(&value).unwrap() else {
            unreachable!()
        };
        let p = Props::compile(&f.gx, inner).await?;
        let tabs_ref = f.gx.compile_field(inner, "tabs").await?;
        let mut w = TabsW {
            gx: f.gx.clone(),
            p,
            titles: vec![],
            tabs: vec![],
            tabs_ref,
            size: SizeReport::none(),
        };
        let good = w.tabs_ref.last.clone().unwrap();
        w.set_tabs(good.clone()).await?;
        assert_eq!(w.titles.len(), 1);
        assert_eq!(w.tabs.len(), 1);

        let Value::Array(arr) = &good else { unreachable!() };
        let [title_v, _] = rep::tuple_elems(&arr[0]).unwrap() else { unreachable!() };
        let bad_tab = rep::tuple([
            title_v.clone(),
            Value::String(arcstr::literal!("not-a-widget")),
        ]);
        let bad = Value::Array(ValArray::from_iter([bad_tab]));
        let err = w.set_tabs(bad).await.unwrap_err();
        assert!(format!("{err:#}").contains("invalid widget"), "{err:#}");
        assert_eq!(w.titles.len(), 1);
        assert_eq!(w.tabs.len(), 1);
        assert!(w.tabs_ref.last.is_none());

        w.set_tabs(good).await?;
        assert_eq!(w.titles.len(), 1);
        assert_eq!(w.tabs.len(), 1);
        assert!(w.tabs_ref.last.is_some());
        Ok(())
    }
}
