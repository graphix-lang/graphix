use super::{
    FlexV, HighlightSpacingV, LineV, StyleV, TRef, TuiW, TuiWidget, into_borrowed_line,
    layout::ConstraintV,
    reconcile,
    validate::{Dim, Index},
};
use anyhow::{Context, Result};
use arcstr::ArcStr;
use async_trait::async_trait;
use graphix_compiler::rt::{GXHandle, Ref};
use graphix_compiler::{BindId, expr::ExprId};
use netidx::publisher::Value;
use netidx_derive::FromValue;
use ratatui::{
    Frame,
    layout::{Constraint, Rect},
    widgets::{Cell, Row, Table, TableState},
};
use unicode_truncate::UnicodeTruncateStr;

#[derive(Debug, Clone, Copy, FromValue)]
#[value(shape = "graphix_compiler::rep::GraphixShape")]
struct SelectedV {
    x: Index,
    y: Index,
}

#[derive(FromValue)]
#[value(shape = "graphix_compiler::rep::GraphixShape")]
struct CellV {
    content: LineV,
    style: Option<StyleV>,
}

#[derive(FromValue)]
#[value(shape = "graphix_compiler::rep::GraphixShape")]
struct RowV {
    cells: Vec<CellV>,
    height: Option<Dim>,
    style: Option<StyleV>,
    top_margin: Option<Dim>,
    bottom_margin: Option<Dim>,
}

impl RowV {
    fn total_height(&self) -> usize {
        self.height
            .map_or(1, |d| d.0 as usize)
            .saturating_add(self.top_margin.map_or(0, |d| d.0 as usize))
            .saturating_add(self.bottom_margin.map_or(0, |d| d.0 as usize))
    }

    fn build(&self, max_cols: usize) -> Row<'_> {
        let mut r = Row::new(self.cells.iter().take(max_cols).map(|cell| {
            let c = Cell::new(into_borrowed_line(&cell.content.0));
            match &cell.style {
                Some(s) => c.style(s.0),
                None => c,
            }
        }));
        if let Some(v) = self.height {
            r = r.height(v.0);
        }
        if let Some(s) = self.style {
            r = r.style(s.0);
        }
        if let Some(v) = self.top_margin {
            r = r.top_margin(v.0);
        }
        if let Some(v) = self.bottom_margin {
            r = r.bottom_margin(v.0);
        }
        r
    }
}

fn row_height(r: &TRef<RowV>) -> usize {
    r.t.as_ref().map_or(1, RowV::total_height)
}

fn row_window(
    rows: &[(Value, TRef<RowV>)],
    offset: usize,
    selected: Option<usize>,
    height: usize,
) -> (usize, usize) {
    let len = rows.len();
    if len == 0 || height == 0 {
        return (0, 0);
    }
    let off = offset.min(len - 1);
    let sel = selected.map(|i| i.min(len - 1));
    let forward = |start: usize| {
        let mut sum = 0usize;
        let mut end = start;
        while end < len && sum < height {
            sum = sum.saturating_add(row_height(&rows[end].1));
            end += 1;
        }
        end
    };
    match sel {
        Some(s) if s < off => (s, forward(s)),
        Some(s) => {
            let end = forward(off);
            if s < end {
                (off, end)
            } else {
                let mut sum = row_height(&rows[s].1);
                let mut start = s;
                while start > off && sum < height {
                    start -= 1;
                    sum = sum.saturating_add(row_height(&rows[start].1));
                }
                (start, s + 1)
            }
        }
        None => (off, forward(off)),
    }
}

graphix_compiler::rt::props! {
    struct Props {
        cell_highlight_style: Option<StyleV>,
        column_highlight_style: Option<StyleV>,
        column_spacing: Option<Dim>,
        flex: Option<FlexV>,
        footer: Option<RowV>,
        header: Option<RowV>,
        highlight_spacing: Option<HighlightSpacingV>,
        highlight_symbol: Option<ArcStr>,
        row_highlight_style: Option<StyleV>,
        style: Option<StyleV>,
        widths: Option<Vec<ConstraintV>>,
    }
}

graphix_compiler::rt::props! {
    struct Selection {
        selected: Option<Index>,
        selected_cell: Option<SelectedV>,
        selected_column: Option<Index>,
    }
}

pub(super) struct TableW {
    gx: GXHandle,
    p: Props,
    sel: Selection,
    /// The selected (row, column): what the selection ref that fired last
    /// says, null included. A render rewrites the state, so it is applied
    /// every frame.
    row: Option<usize>,
    column: Option<usize>,
    rows: Vec<(Value, TRef<RowV>)>,
    rows_ref: Ref,
    state: TableState,
}

impl TableW {
    pub(super) async fn compile(gx: GXHandle, v: Value) -> Result<TuiW> {
        let p = Props::compile(&gx, &v).await.context("table")?;
        let sel = Selection::compile(&gx, &v).await.context("table")?;
        let rows_ref = gx.compile_field(&v, "rows").await?;
        let mut t = Self {
            gx,
            p,
            sel,
            row: None,
            column: None,
            rows: vec![],
            rows_ref,
            state: TableState::default(),
        };
        let index = |r: &TRef<Option<Index>>| r.t.flatten().map(|i| i.0);
        t.column = index(&t.sel.selected_column);
        t.row = index(&t.sel.selected);
        if let Some(Some(c)) = t.sel.selected_cell.t {
            (t.row, t.column) = (Some(c.y.0), Some(c.x.0));
        }
        if let Some(v) = t.rows_ref.last.clone() {
            t.set_rows(v).await?;
        }
        Ok(TuiW::new(t))
    }

    async fn set_rows(&mut self, v: Value) -> Result<()> {
        self.rows_ref.last = None;
        reconcile(&mut self.rows, v.clone().cast_to()?, |id| {
            let gx = self.gx.clone();
            async move { TRef::new(gx.compile_ref(id.cast_to::<BindId>()?).await?) }
        })
        .await
        .context("rows")?;
        self.rows_ref.last = Some(v);
        Ok(())
    }
}

#[async_trait]
impl TuiWidget for TableW {
    fn handle_update<'a>(
        &'a mut self,
        id: ExprId,
        v: &'a Value,
    ) -> Result<crate::PendingUpdate<'a>> {
        self.p.update_changed(id, v).context("table")?;
        let sel = &mut self.sel;
        if let Some(r) = sel.selected.update_changed(id, v).context("table selected")? {
            self.row = r.map(|i| i.0);
        }
        if let Some(c) =
            sel.selected_column.update_changed(id, v).context("table column")?
        {
            self.column = c.map(|i| i.0);
        }
        if let Some(c) = sel.selected_cell.update_changed(id, v).context("table cell")? {
            (self.row, self.column) = match c {
                Some(c) => (Some(c.y.0), Some(c.x.0)),
                None => (None, None),
            };
        }
        if self.rows_ref.id == id {
            if self.rows_ref.last.as_ref() == Some(v) {
                return Ok(None);
            }
            return Ok(Some(Box::pin(self.set_rows(v.clone()))));
        }
        for (_, r) in self.rows.iter_mut() {
            r.update_changed(id, v)?;
        }
        Ok(None)
    }

    fn draw(&mut self, frame: &mut Frame, rect: Rect) -> Result<()> {
        let p = &self.p;
        let max_cols = rect.width as usize;
        let (start, end) =
            row_window(&self.rows, self.state.offset(), self.row, rect.height as usize);
        let visible = &self.rows[start..end];
        let mut table = Table::default().rows(visible.iter().map(|(_, r)| {
            r.t.as_ref().map_or_else(|| Row::default().height(1), |r| r.build(max_cols))
        }));
        if let Some(Some(s)) = p.cell_highlight_style.t {
            table = table.cell_highlight_style(s.0);
        }
        if let Some(Some(s)) = p.column_highlight_style.t {
            table = table.column_highlight_style(s.0);
        }
        if let Some(Some(f)) = p.flex.t {
            table = table.flex(f.0);
        }
        if let Some(Some(widths)) = &p.widths.t
            && !widths.is_empty()
        {
            table = table.widths(widths.iter().take(max_cols).map(|c| c.0));
        } else {
            let mut col_count = 0usize;
            if let Some(Some(h)) = &p.header.t {
                col_count = col_count.max(h.cells.len());
            }
            if let Some(Some(f)) = &p.footer.t {
                col_count = col_count.max(f.cells.len());
            }
            for (_, r) in visible {
                if let Some(r) = &r.t {
                    col_count = col_count.max(r.cells.len());
                }
            }
            let shown = col_count.min(max_cols);
            let default_w =
                if col_count > 0 { (rect.width as usize / col_count) as u16 } else { 0 };
            table =
                table.widths(std::iter::repeat_n(Constraint::Length(default_w), shown));
        }
        if let Some(Some(s)) = p.column_spacing.t {
            table = table.column_spacing(s.0);
        }
        if let Some(Some(h)) = &p.header.t {
            table = table.header(h.build(max_cols));
        }
        if let Some(Some(h)) = &p.footer.t {
            table = table.footer(h.build(max_cols));
        }
        if let Some(Some(hs)) = &p.highlight_spacing.t {
            table = table.highlight_spacing(hs.0.clone());
        }
        if let Some(Some(s)) = &p.row_highlight_style.t {
            table = table.row_highlight_style(s.0);
        }
        if let Some(Some(sym)) = &p.highlight_symbol.t {
            table = table.highlight_symbol(sym.unicode_truncate(max_cols).0);
        }
        if let Some(Some(s)) = &p.style.t {
            table = table.style(s.0);
        }
        let local_sel = if start < end {
            self.row.map(|r| r.min(self.rows.len() - 1) - start)
        } else {
            self.row
        };
        self.state.select(local_sel);
        *self.state.offset_mut() = 0;
        self.state.select_column(self.column);
        frame.render_stateful_widget(table, rect, &mut self.state);
        if start < end {
            *self.state.offset_mut() = self.state.offset().saturating_add(start);
            if let Some(s) = self.state.selected() {
                self.state.select(Some(s.saturating_add(start)));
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
    async fn unchanged_rows_and_selection_deliveries_skip_work() -> Result<()> {
        let (f, value) = Fixture::new(
            r#"use tui::{line, table::{cell, row, table}};
let r0 = row([cell(line("a"))]);
let rows = [&r0];
let s = { row: 0, cell: null };
let result = table(#selected: &s.row, #selected_cell: &s.cell, &rows)"#,
            DEFAULT_REGISTER,
            |_| {},
        )
        .await?;
        let (_, [inner]) = graphix_compiler::rep::variant(&value).unwrap() else {
            unreachable!()
        };
        let p = Props::compile(&f.gx, inner).await?;
        let sel = Selection::compile(&f.gx, inner).await?;
        let rows_ref = f.gx.compile_field(inner, "rows").await?;
        let mut w = TableW {
            gx: f.gx.clone(),
            p,
            sel,
            row: Some(0),
            column: None,
            rows: vec![],
            rows_ref,
            state: TableState::default(),
        };
        let same_rows = w.rows_ref.last.clone().unwrap();
        w.set_rows(same_rows.clone()).await?;
        let rows_id = w.rows_ref.id;
        assert!(w.handle_update(rows_id, &same_rows)?.is_none());
        let empty = Value::Array(netidx::protocol::valarray::ValArray::default());
        assert!(w.handle_update(rows_id, &empty)?.is_some());
        w.set_rows(empty).await?;
        assert!(w.handle_update(rows_id, &same_rows)?.is_some());

        w.row = Some(2);
        let sel_id = w.sel.selected.r.id;
        let same_sel = w.sel.selected.r.last.clone().unwrap();
        assert!(w.handle_update(sel_id, &same_sel)?.is_none());
        assert_eq!(w.row, Some(2));
        Ok(())
    }
}
