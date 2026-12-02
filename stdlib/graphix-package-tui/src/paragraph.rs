use super::{
    AlignmentV, LinesV, ScrollV, StyleV, TuiW, TuiWidget, into_borrowed_line,
    into_borrowed_lines,
};
use anyhow::{Context, Result};
use async_trait::async_trait;
use graphix_compiler::expr::ExprId;
use graphix_compiler::rt::GXHandle;
use netidx::publisher::Value;
use ratatui::{
    Frame,
    layout::Rect,
    widgets::{Paragraph, Wrap},
};

graphix_compiler::rt::props! {
    struct Props {
        alignment: Option<AlignmentV>,
        lines: LinesV,
        scroll: ScrollV,
        style: StyleV,
        trim: bool,
        wrap: bool,
    }
}

struct WrapCache {
    width: u16,
    trim: bool,
    prefix: Vec<usize>,
}

pub(super) struct ParagraphW {
    p: Props,
    wrap_cache: Option<WrapCache>,
}

impl ParagraphW {
    pub(super) async fn compile(gx: GXHandle, source: Value) -> Result<TuiW> {
        Ok(TuiW::new(Self {
            p: Props::compile(&gx, &source).await.context("paragraph")?,
            wrap_cache: None,
        }))
    }
}

#[async_trait]
impl TuiWidget for ParagraphW {
    fn draw(&mut self, frame: &mut Frame, rect: Rect) -> Result<()> {
        let p = &self.p;
        let mut lines = p.lines.t.as_ref().map(|l| &l.0[..]).unwrap_or(&[]);
        let wrap =
            p.wrap.t.unwrap_or(true).then(|| Wrap { trim: p.trim.t.unwrap_or(true) });
        let (x, mut y) = p.scroll.t.map(|s| (s.x.0, s.y.0)).unwrap_or_default();
        let height = rect.height as usize;
        match wrap {
            None => {
                lines = lines.get(y..).unwrap_or(&[]);
                lines = &lines[..lines.len().min(height)];
                y = 0;
            }
            Some(wrap) => {
                let width = rect.intersection(frame.area()).width;
                if width == 0 || height == 0 {
                    lines = &[];
                    y = 0;
                } else {
                    let needs_rebuild = match &self.wrap_cache {
                        Some(c) => c.width != width || c.trim != wrap.trim,
                        None => true,
                    };
                    if needs_rebuild {
                        let mut prefix = Vec::with_capacity(lines.len() + 1);
                        prefix.push(0);
                        let mut total = 0usize;
                        for l in lines {
                            let rows = Paragraph::new(into_borrowed_line(l))
                                .wrap(wrap)
                                .line_count(width);
                            total = total.saturating_add(rows);
                            prefix.push(total);
                        }
                        self.wrap_cache =
                            Some(WrapCache { width, trim: wrap.trim, prefix });
                    }
                    let prefix = &self.wrap_cache.as_ref().unwrap().prefix;
                    let k = prefix.partition_point(|&sum| sum <= y);
                    if k >= prefix.len() {
                        lines = &[];
                        y = 0;
                    } else {
                        let start = k - 1;
                        let end_row = y.saturating_add(height);
                        let end = prefix
                            .partition_point(|&sum| sum < end_row)
                            .clamp(start, lines.len());
                        y -= prefix[start];
                        lines = &lines[start..end];
                    }
                }
            }
        }
        let mut para = Paragraph::new(into_borrowed_lines(lines))
            .scroll((y.min(u16::MAX as usize) as u16, x));
        if let Some(wrap) = wrap {
            para = para.wrap(wrap);
        }
        if let Some(Some(a)) = p.alignment.t {
            para = para.alignment(a.0);
        }
        if let Some(s) = p.style.t {
            para = para.style(s.0);
        }
        frame.render_widget(para, rect);
        Ok(())
    }

    fn handle_update<'a>(
        &'a mut self,
        id: ExprId,
        v: &'a Value,
    ) -> Result<crate::PendingUpdate<'a>> {
        let changed = self.p.update_changed(id, v).context("paragraph")?;
        if changed && (id == self.p.lines.r.id || id == self.p.trim.r.id) {
            self.wrap_cache = None;
        }
        Ok(None)
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::testing::DEFAULT_REGISTER;
    use graphix_package_core::testing::Fixture;
    use ratatui::{Terminal, backend::TestBackend};

    #[tokio::test]
    async fn unchanged_lines_delivery_preserves_wrap_cache() -> Result<()> {
        let (f, value) = Fixture::new(
            r#"use tui::{line, paragraph::paragraph};
let lines = [line("hello world"), line("second line")];
let result = paragraph(&lines)"#,
            DEFAULT_REGISTER,
            |_| {},
        )
        .await?;
        let (_, [inner]) = graphix_compiler::rep::variant(&value).unwrap() else {
            unreachable!()
        };
        let mut w =
            ParagraphW { p: Props::compile(&f.gx, inner).await?, wrap_cache: None };
        let mut term = Terminal::new(TestBackend::new(6, 4))?;
        term.draw(|frame| w.draw(frame, frame.area()).unwrap())?;
        assert!(w.wrap_cache.is_some());
        let id = w.p.lines.r.id;
        let same = w.p.lines.r.last.clone().unwrap();
        w.handle_update(id, &same)?;
        assert!(w.wrap_cache.is_some());
        let changed = Value::Array(netidx::protocol::valarray::ValArray::default());
        w.handle_update(id, &changed)?;
        assert!(w.wrap_cache.is_none());
        Ok(())
    }
}
