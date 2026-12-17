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
