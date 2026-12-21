//! Tests for the data_table widget, mostly over virtual tables
//! (non-absolute paths, no subscriptions) via `DataTableSnapshot`.

use super::*;
use crate::widgets::TableKeyAction;
use anyhow::Result;
use arcstr::literal;
use compact_str::{CompactString, format_compact};
use poolshark::local::LPooled;
use std::fmt::Write;

fn table_code(code: &str) -> CompactString {
    format_compact!(
        "use gui::data_table::{{SortBy, SortDirection, data_table, text_column}};\n{code}"
    )
}

fn rows_iter(prefix: &str, indices: impl IntoIterator<Item = usize>) -> LPooled<String> {
    let mut out: LPooled<String> = LPooled::take();
    for (k, i) in indices.into_iter().enumerate() {
        if k > 0 {
            out.push_str(", ");
        }
        write!(out, "\"{prefix}r{i}\"").unwrap();
    }
    out
}

fn rows(prefix: &str, n: usize) -> LPooled<String> {
    rows_iter(prefix, 0..n)
}

fn publishes(
    prefix: &str,
    n: usize,
    col: &str,
    value: impl Fn(usize) -> i64,
) -> LPooled<String> {
    let mut out: LPooled<String> = LPooled::take();
    for i in 0..n {
        writeln!(out, "sys::net::publish(\"{prefix}r{i}/{col}\", v64:{});", value(i))
            .unwrap();
    }
    out
}

/// Harness drained to idle.
async fn dt(code: &str) -> Result<GuiTestHarness> {
    let mut h = GuiTestHarness::new(&table_code(code)).await?;
    h.drain().await?;
    Ok(h)
}

#[tokio::test(flavor = "current_thread")]
async fn basic_structure() -> Result<()> {
    let code = r#"

let tbl = { rows: ["r0", "r1", "r2"], columns: ["c0", "c1"] };
let result = data_table(#table: &tbl)
"#;
    let h = dt(code).await?;
    let snap = h.dt_snapshot();
    assert_eq!(snap.col_names, vec!["c0", "c1"]);
    assert_eq!(snap.row_basenames, vec!["r0", "r1", "r2"]);
    assert!(!snap.is_value_mode);
    assert_eq!(snap.grid.len(), 3); // 3 rows
    assert_eq!(snap.grid[0].len(), 2); // 2 cols per row
    Ok(())
}

#[tokio::test(flavor = "current_thread")]
async fn empty_table() -> Result<()> {
    let code = r#"

let tbl = { rows: [], columns: [] };
let result = data_table(#table: &tbl)
"#;
    let h = dt(code).await?;
    let snap = h.dt_snapshot();
    assert!(snap.col_names.is_empty());
    assert!(snap.row_basenames.is_empty());
    assert!(snap.grid.is_empty());
    Ok(())
}

#[tokio::test(flavor = "current_thread")]
async fn value_mode() -> Result<()> {
    let code = r#"

let tbl = { rows: ["a", "b"], columns: [] };
let result = data_table(#table: &tbl)
"#;
    let h = dt(code).await?;
    let snap = h.dt_snapshot();
    assert!(snap.is_value_mode);
    assert!(snap.col_names.is_empty());
    assert_eq!(snap.row_basenames, vec!["a", "b"]);
    assert_eq!(snap.grid.len(), 2);
    assert_eq!(snap.grid[0].len(), 1); // value mode: 1 col per row
    Ok(())
}

#[tokio::test(flavor = "current_thread")]
async fn default_preserves_table_order() -> Result<()> {
    let code = r#"

let tbl = { rows: ["z", "a", "m"], columns: ["c", "a"] };
let result = data_table(#table: &tbl)
"#;
    let h = dt(code).await?;
    let snap = h.dt_snapshot();
    assert_eq!(snap.row_basenames, vec!["z", "a", "m"]);
    assert_eq!(snap.col_names, vec!["c", "a"]);
    Ok(())
}

/// A constant source fills the column's cell in every row.
#[tokio::test(flavor = "current_thread")]
async fn a_constant_source_fills_every_row() -> Result<()> {
    let code = r#"

let tbl = { rows: ["r0", "r1"], columns: [
        text_column(#name: "c0", #source: &"DEF")
    ] };
let result = data_table(
#table: &tbl
)
"#;
    let h = dt(code).await?;
    let snap = h.dt_snapshot();
    assert_eq!(snap.grid[0][0], "DEF");
    assert_eq!(snap.grid[1][0], "DEF");
    Ok(())
}

/// `` `Netidx(placeholder) `` shows the placeholder while a cell has no
/// subscription value; a null placeholder shows blank.
#[tokio::test(flavor = "current_thread")]
async fn netidx_source_placeholder() -> Result<()> {
    let code = r#"

let tbl = { rows: ["r0", "r1"], columns: [
        text_column(#name: "loading", #source: &`Netidx("…")),
        text_column(#name: "blank", #source: &`Netidx(null))
    ] };
let result = data_table(#table: &tbl)
"#;
    let h = dt(code).await?;
    let snap = h.dt_snapshot();
    let loading_idx = snap.col_names.iter().position(|n| n == "loading").unwrap();
    let blank_idx = snap.col_names.iter().position(|n| n == "blank").unwrap();
    assert_eq!(snap.grid[0][loading_idx], "…");
    assert_eq!(snap.grid[1][loading_idx], "…");
    assert_eq!(snap.grid[0][blank_idx], "");
    assert_eq!(snap.grid[1][blank_idx], "");
    Ok(())
}

/// `` `Netidx(map) `` is a per-row fallback; with no absolute rows every
/// cell renders from the map.
#[tokio::test(flavor = "current_thread")]
async fn netidx_source_map_fallback() -> Result<()> {
    let code = r#"

let m = {"r0" => "alpha", "r1" => "beta"};
let tbl = { rows: ["r0", "r1"], columns: [
        text_column(#name: "score", #source: &`Netidx(m))
    ] };
let result = data_table(#table: &tbl)
"#;
    let h = dt(code).await?;
    let snap = h.dt_snapshot();
    let i = snap.col_names.iter().position(|n| n == "score").unwrap();
    assert_eq!(snap.grid[0][i], "alpha");
    assert_eq!(snap.grid[1][i], "beta");
    Ok(())
}

/// A Map source fills each row's cell from its entry, beside a
/// subscribed column.
#[tokio::test(flavor = "current_thread")]
async fn a_map_source_fills_rows_by_name() -> Result<()> {
    let code = r#"

let a = "calc_a";
let b = "calc_b";
let tbl = { rows: ["r0", "r1"], columns: [
        "real",
        text_column(#name: "virtual", #source: &{"r0" => a, "r1" => b })
    ] };
let result = data_table(
#table: &tbl
)
"#;
    let h = dt(code).await?;
    let snap = h.dt_snapshot();
    assert!(snap.col_names.contains(&"real".to_string()));
    assert!(snap.col_names.contains(&"virtual".to_string()));
    let vi = snap.col_names.iter().position(|n| n == "virtual").unwrap();
    assert_eq!(snap.grid[0][vi], "calc_a");
    assert_eq!(snap.grid[1][vi], "calc_b");
    Ok(())
}

#[tokio::test(flavor = "current_thread")]
async fn selection_initial_empty() -> Result<()> {
    let code = r#"

let sel = [];
let tbl = { rows: ["r0", "r1"], columns: ["c0"] };
let result = data_table(#selection: &sel, #table: &tbl)
"#;
    let h = dt(code).await?;
    let snap = h.dt_snapshot();
    assert!(snap.selection.is_empty());
    Ok(())
}

#[tokio::test(flavor = "current_thread")]
async fn selection_from_graphix() -> Result<()> {
    let code = r#"

let sel = ["r0/c0"];
let tbl = { rows: ["r0", "r1"], columns: ["c0"] };
let result = data_table(#selection: &sel, #table: &tbl)
"#;
    let h = dt(code).await?;
    let snap = h.dt_snapshot();
    assert_eq!(snap.selection, vec!["r0/c0"]);
    Ok(())
}

/// on_select via `handle_cell_click`, bypassing pixel layout.
#[tokio::test(flavor = "current_thread")]
async fn on_select_fires_on_click() -> Result<()> {
    let code = r#"

let mut sel = [];
let mut last_clicked = "";
let tbl = { rows: ["r0", "r1"], columns: ["c0"] };
let result = data_table(
    #selection: &sel,
    #on_select: |#path: string| {
        sel <- [path];
        last_clicked <- path
    },
    #table: &tbl
)
"#;
    let mut h = dt(code).await?;
    let _ = h.watch("test::last_clicked").await?;
    h.drain().await?;

    h.dt_mut().handle_cell_click(0, "c0".into());
    h.drain().await?;

    let clicked = h.get_watched("test::last_clicked");
    assert_eq!(
        clicked,
        Some(&Value::String(arcstr::literal!("r0/c0"))),
        "on_select should have fired with the cell path",
    );
    Ok(())
}

#[tokio::test(flavor = "current_thread")]
async fn on_header_click_fires() -> Result<()> {
    let code = r#"

let mut clicked_col = "";
let tbl = { rows: ["r0"], columns: ["c0", "c1"] };
let result = data_table(
    #on_header_click: |#column: string| clicked_col <- column,
    #table: &tbl
)
"#;
    let mut h = GuiTestHarness::with_viewport(
        &table_code(code),
        iced_core::Size::new(400.0, 200.0),
    )
    .await?;
    let _ = h.watch("test::clicked_col").await?;
    h.drain().await?;
    h.layout();
    let bounds = h.dt().dt_cell_bounds(0, "c1").expect("c1 visible");
    let p = iced_core::Point::new(bounds.x + 15.0, 10.0);
    let msgs = h.click(p);
    h.dispatch_calls(&msgs).await?;

    let col = h.get_watched("test::clicked_col");
    assert_eq!(
        col,
        Some(&Value::String(arcstr::literal!("c1"))),
        "on_header_click should have fired with the column name",
    );
    Ok(())
}

/// A header click rewrites `sort_by` and the header indicator follows
/// the cycle absent → Ascending → Descending → absent.
#[tokio::test(flavor = "current_thread")]
async fn header_click_cycles_sort_state() -> Result<()> {
    let code = r#"

let tbl = { rows: ["r0"], columns: ["c0", "c1"] };
let mut sort_by: Array<SortBy> = [];
let result = data_table(
    #sort_by: &sort_by,
    #on_header_click: |#column: string|
        sort_by <- column ~ {
            let matches = array::filter(sort_by, |sb: SortBy| sb.column == column);
            let n = array::len(matches);
            let m0 = matches[0]$;
            let dir: SortDirection = m0.direction;
            select n {
                0 => array::push(sort_by, { column: column, direction: `Ascending }),
                _ => select dir {
                    `Ascending => array::map(sort_by, |s: SortBy| -> SortBy
                        select s.column == column {
                            true => { s with direction: `Descending },
                            false => s
                        }),
                    `Descending => array::filter(sort_by, |s: SortBy| s.column != column)
                }
            }
        },
    #table: &tbl
)
"#;
    let mut h = GuiTestHarness::with_viewport(
        &table_code(code),
        iced_core::Size::new(400.0, 200.0),
    )
    .await?;
    h.drain().await?;
    h.layout();
    let bounds = h.dt().dt_cell_bounds(0, "c1").expect("c1 visible");
    let click = iced_core::Point::new(bounds.x + 15.0, 10.0);

    // Click 1: absent → Ascending.
    let msgs = h.click(click);
    h.dispatch_calls(&msgs).await?;
    h.drain().await?;
    h.layout();
    assert_eq!(
        h.dt().dt_sort_indicator("c1").as_deref(),
        Some(" ▲"),
        "first click should leave c1 sorted ascending",
    );

    // Click 2: Ascending → Descending.
    let msgs = h.click(click);
    h.dispatch_calls(&msgs).await?;
    h.drain().await?;
    h.layout();
    assert_eq!(
        h.dt().dt_sort_indicator("c1").as_deref(),
        Some(" ▼"),
        "second click should flip c1 to descending",
    );

    // Click 3: Descending → absent.
    let msgs = h.click(click);
    h.dispatch_calls(&msgs).await?;
    h.drain().await?;
    h.layout();
    assert_eq!(
        h.dt().dt_sort_indicator("c1"),
        None,
        "third click should remove c1 from sort_by",
    );
    Ok(())
}

#[tokio::test(flavor = "current_thread")]
async fn sort_by_virtual_column_ascending() -> Result<()> {
    let code = r#"

let p0 = "3";
let p1 = "1";
let p2 = "2";
let tbl = { rows: ["r0", "r1", "r2"], columns: [
        "real",
        text_column(#name: "priority", #source: &{"r0" => p0, "r1" => p1, "r2" => p2 }, #display_name: "Priority")
    ] };
let result = data_table(
    #sort_by: &[{ column: "priority", direction: `Ascending }],
#table: &tbl
)
"#;
    let h = dt(code).await?;
    let snap = h.dt_snapshot();
    assert_eq!(snap.row_basenames, vec!["r1", "r2", "r0"]);
    Ok(())
}

#[tokio::test(flavor = "current_thread")]
async fn sort_by_virtual_column_descending() -> Result<()> {
    let code = r#"

let s0 = "10";
let s1 = "30";
let s2 = "20";
let tbl = { rows: ["r0", "r1", "r2"], columns: [
        "real",
        text_column(#name: "score", #source: &{"r0" => s0, "r1" => s1, "r2" => s2 })
    ] };
let result = data_table(
    #sort_by: &[{ column: "score", direction: `Descending }],
#table: &tbl
)
"#;
    let h = dt(code).await?;
    let snap = h.dt_snapshot();
    assert_eq!(snap.row_basenames, vec!["r1", "r2", "r0"]);
    Ok(())
}

#[tokio::test(flavor = "current_thread")]
async fn sort_by_virtual_column_lexicographic() -> Result<()> {
    let code = r#"

let l0 = "cherry";
let l1 = "apple";
let l2 = "banana";
let tbl = { rows: ["r0", "r1", "r2"], columns: [
        "data",
        text_column(#name: "label", #source: &{"r0" => l0, "r1" => l1, "r2" => l2 })
    ] };
let result = data_table(
    #sort_by: &[{ column: "label", direction: `Ascending }],
#table: &tbl
)
"#;
    let h = dt(code).await?;
    let snap = h.dt_snapshot();
    assert_eq!(snap.row_basenames, vec!["r1", "r2", "r0"]);
    Ok(())
}

/// No sort_by means no indicator on any header.
#[tokio::test(flavor = "current_thread")]
async fn sort_indicator_absent_by_default() -> Result<()> {
    let code = r#"

let tbl = { rows: ["r0", "r1"], columns: ["name", "env"] };
let result = data_table(#table: &tbl)
"#;
    let h = dt(code).await?;
    assert_eq!(h.dt().dt_sort_indicator("name"), None);
    assert_eq!(h.dt().dt_sort_indicator("env"), None);
    Ok(())
}

/// A single-column sort renders the arrow with no priority digit.
#[tokio::test(flavor = "current_thread")]
async fn sort_indicator_single_column() -> Result<()> {
    let ascending = r#"

let tbl = { rows: ["r0", "r1"], columns: ["name", "env"] };
let result = data_table(
    #sort_by: &[{ column: "name", direction: `Ascending }],
    #table: &tbl
)
"#;
    let h = dt(ascending).await?;
    assert_eq!(h.dt().dt_sort_indicator("name").as_deref(), Some(" ▲"));
    assert_eq!(h.dt().dt_sort_indicator("env"), None);

    let descending = r#"

let tbl = { rows: ["r0", "r1"], columns: ["name", "env"] };
let result = data_table(
    #sort_by: &[{ column: "env", direction: `Descending }],
    #table: &tbl
)
"#;
    let h = dt(descending).await?;
    assert_eq!(h.dt().dt_sort_indicator("name"), None);
    assert_eq!(h.dt().dt_sort_indicator("env").as_deref(), Some(" ▼"));
    Ok(())
}

/// A multi-column sort adds a 1-based subscript priority digit.
#[tokio::test(flavor = "current_thread")]
async fn sort_indicator_multi_column_shows_priority() -> Result<()> {
    let code = r#"

let tbl = { rows: ["r0", "r1"], columns: ["name", "env", "score"] };
let result = data_table(
    #sort_by: &[
        { column: "env", direction: `Ascending },
        { column: "name", direction: `Descending },
        { column: "score", direction: `Ascending }
    ],
    #table: &tbl
)
"#;
    let h = dt(code).await?;
    assert_eq!(h.dt().dt_sort_indicator("env").as_deref(), Some(" ▲₁"));
    assert_eq!(h.dt().dt_sort_indicator("name").as_deref(), Some(" ▼₂"));
    assert_eq!(h.dt().dt_sort_indicator("score").as_deref(), Some(" ▲₃"));
    Ok(())
}

/// An update to a subscribed sort column re-sorts the rows on the next
/// `before_view`.
#[tokio::test(flavor = "current_thread")]
async fn sort_by_subscribed_column_reorders_on_update() -> Result<()> {
    let code = r#"

let v0 = f64:30.0;
let v1 = f64:10.0;
let v2 = f64:20.0;
sys::net::publish("/local/dt_sort_live/r0/cpu", v0);
sys::net::publish("/local/dt_sort_live/r1/cpu", v1);
sys::net::publish("/local/dt_sort_live/r2/cpu", v2);
let tbl = {
    rows: ["/local/dt_sort_live/r0", "/local/dt_sort_live/r1", "/local/dt_sort_live/r2"],
    columns: ["cpu"]
};
let result = data_table(
    #sort_by: &[{ column: "cpu", direction: `Ascending }],
    #table: &tbl
)
"#;
    let mut h = dt(code).await?;
    h.wait_until(
        |h| {
            let snap = h.dt_snapshot();
            snap.row_basenames == vec!["r1", "r2", "r0"]
        },
        "the initial sort",
    )
    .await?;
    let snap = h.dt_snapshot();
    assert_eq!(
        snap.row_basenames,
        vec!["r1", "r2", "r0"],
        "initial ascending sort: r1(10) < r2(20) < r0(30)"
    );

    h.set_var("test::v1", Value::F64(100.0))?;
    h.wait_until(
        |h| {
            let snap = h.dt_snapshot();
            snap.row_basenames == vec!["r2", "r0", "r1"]
        },
        "the resort",
    )
    .await?;
    let snap = h.dt_snapshot();
    assert_eq!(
        snap.row_basenames,
        vec!["r2", "r0", "r1"],
        "after bumping r1's cpu to 100: r2(20) < r0(30) < r1(100)"
    );
    Ok(())
}

/// Rows that scroll into view through a resort get live subscriptions:
/// the sort column is subscribed for every row, the other columns only
/// in the window, which starts as the first 80 rows of 120.
#[tokio::test(flavor = "current_thread")]
async fn sort_subscribes_newly_visible_rows() -> Result<()> {
    let p = "/local/dt_sub_resort/";
    let n_rows: usize = 120;
    let cpu = publishes(p, n_rows, "cpu", |i| i as i64);
    let mem = publishes(p, n_rows, "mem", |i| (i * 10) as i64);
    let rows = rows(p, n_rows);
    let code = format!(
        r#"

{cpu}{mem}
let tbl = {{ rows: [{rows}], columns: ["cpu", "mem"] }};
let result = data_table(
    #sort_by: &[{{ column: "cpu", direction: `Descending }}],
    #table: &tbl
)
"#
    );
    let mut h = dt(&code).await?;
    let mem_ok = |snap: &crate::widgets::DataTableSnapshot| {
        (0..30).all(|vi| {
            let i: usize = snap.row_basenames[vi][1..].parse().unwrap();
            snap.grid[vi][1].parse::<usize>().ok() == Some(i * 10)
        })
    };
    h.wait_until(
        |h| {
            let snap = h.dt_snapshot();
            snap.row_basenames.first().map(|s| s.as_str()) == Some("r119")
                && mem_ok(&snap)
        },
        "the sorted window's mem cells",
    )
    .await?;
    let snap = h.dt_snapshot();
    assert_eq!(snap.row_basenames[0], "r119", "top row after desc sort");
    assert!(mem_ok(&snap), "the visible rows' mem cells: {:?}", &snap.grid[..30]);
    let (s, e) = h.dt().dt_subscription_rows();
    assert_eq!((s, e), (0, 80), "the window is the first 80 rows");
    let window: Vec<_> = (s..e).map(Some).collect();
    assert_eq!(h.dt().dt_subscribed_rows("mem"), window, "mem in the window alone");
    let all: Vec<_> = (0..n_rows).map(Some).collect();
    assert_eq!(h.dt().dt_subscribed_rows("cpu"), all, "the sort column in every row");
    Ok(())
}

/// Scrolling absolute rows subscribes the rows that come into the
/// window and drops those that leave it, both ways.
#[tokio::test(flavor = "current_thread")]
async fn scrolling_moves_the_subscription_window() -> Result<()> {
    let p = "/local/dt_scroll_window/";
    let n_rows: usize = 300;
    let pubs = publishes(p, n_rows, "c0", |i| i as i64);
    let rows = rows(p, n_rows);
    let code = format!(
        r#"

{pubs}
let tbl = {{ rows: [{rows}], columns: ["c0"] }};
let result = data_table(#table: &tbl)
"#
    );
    let mut h = dt(&code).await?;
    let window_is_live = |h: &mut GuiTestHarness| {
        let (s, e) = h.dt().dt_subscription_rows();
        let grid = h.dt_snapshot().grid;
        h.dt().dt_subscription_count() == e - s
            && grid.iter().enumerate().all(|(i, row)| {
                let live = (s..e).contains(&i).then(|| format_compact!("{i}"));
                row[0] == live.as_deref().unwrap_or("")
            })
    };
    h.wait_until(window_is_live, "the first window").await?;
    // a layout that changes the rows in view, then a scroll that does not
    h.render();
    h.dt_mut().handle_scroll(0.0, 0.0, 800.0, 600.0);
    h.wait_until(window_is_live, "the window of the laid out view").await?;
    h.dt_mut().handle_scroll(0.0, 200.0 * 22.0, 800.0, 600.0);
    assert_eq!(h.dt().dt_first_cell().0, 200);
    h.wait_until(window_is_live, "the window around row 200").await?;
    assert_eq!(h.dt().dt_subscription_rows().0, 150);
    h.dt_mut().handle_scroll(0.0, 0.0, 800.0, 600.0);
    h.wait_until(window_is_live, "the window back at the top").await?;
    assert_eq!(h.dt().dt_subscription_rows().0, 0);
    Ok(())
}

/// A row a resort brings into view, whose sort cell was already
/// subscribed off-screen, gets its current value through on_update. The
/// rows are listed in descending order, so r0 shows only once the sort
/// is ascending.
#[tokio::test(flavor = "current_thread")]
async fn a_resort_delivers_the_cells_it_shows() -> Result<()> {
    let p = "/local/dt_role/";
    let n_rows: usize = 120;
    let pubs = publishes(p, n_rows, "cpu", |i| i as i64);
    let rows = rows_iter(p, (0..n_rows).rev());
    let code = format!(
        r#"

{pubs}
let tbl = {{ rows: [{rows}], columns: ["cpu"] }};
let flip = 0;
let mut sort: Array<SortBy> = [{{ column: "cpu", direction: `Descending }}];
sort <- select flip {{
    0 => never(),
    _ => [{{ column: "cpu", direction: `Ascending }}]
}};
let mut heard = false;
let result = data_table(
    #sort_by: &sort,
    #on_update: |#path: string, #value: Primitive| select path {{
        "/local/dt_role/r0/cpu" => heard <- path ~ true,
        _ => never()
    }},
    #table: &tbl
)
"#
    );
    let mut h = dt(&code).await?;
    let _ = h.watch("test::heard").await?;
    h.wait_until(
        |h| {
            let snap = h.dt_snapshot();
            snap.row_basenames.first().map(|s| s.as_str()) == Some("r119")
                && snap.grid.last().is_some_and(|r| r == &["0"])
        },
        "the descending sort and r0's sort value",
    )
    .await?;
    h.drain().await?;
    assert_eq!(h.get_watched("test::heard"), Some(&Value::Bool(false)), "r0 off-screen");
    h.set_var("test::flip", Value::I64(1))?;
    h.wait_until(
        |h| h.get_watched("test::heard") == Some(&Value::Bool(true)),
        "on_update for r0 once it shows",
    )
    .await?;
    Ok(())
}

/// With more rows than fit the window, off-screen rows still sort
/// correctly through column and direction changes (alpha asc → alpha
/// desc → beta desc → beta asc → alpha asc; `beta[i] = (i*7+13) % n`
/// makes every ordering distinct).
#[tokio::test(flavor = "current_thread")]
async fn sort_by_change_resorts_offscreen_rows() -> Result<()> {
    let p = "/local/dt_sort_chg/";
    let n_rows: usize = 100;
    let beta_of = |i: usize| (i * 7 + 13) % n_rows;
    let alpha = publishes(p, n_rows, "alpha", |i| i as i64);
    let beta = publishes(p, n_rows, "beta", |i| beta_of(i) as i64);
    let rows = rows(p, n_rows);
    let code = format!(
        r#"

{alpha}{beta}
let sort_col = "alpha";
let sort_dir: SortDirection = `Ascending;
let sort_by: Array<SortBy> = [{{ column: sort_col, direction: sort_dir }}];
let tbl = {{ rows: [{rows}], columns: ["alpha", "beta"] }};
let result = data_table(
    #sort_by: &sort_by,
    #table: &tbl
)
"#
    );
    let mut h = dt(&code).await?;

    let alpha_asc: Vec<String> = (0..n_rows).map(|i| format!("r{i}")).collect();
    let alpha_desc: Vec<String> = alpha_asc.iter().rev().cloned().collect();
    let mut beta_pairs: Vec<(usize, usize)> =
        (0..n_rows).map(|i| (i, beta_of(i))).collect();
    beta_pairs.sort_by_key(|(_, b)| *b);
    let beta_asc: Vec<String> = beta_pairs.iter().map(|(i, _)| format!("r{i}")).collect();
    let beta_desc: Vec<String> = beta_asc.iter().rev().cloned().collect();

    async fn await_order(
        h: &mut GuiTestHarness,
        expected: &[String],
        why: &str,
    ) -> Result<()> {
        let converged =
            h.wait_until(|h| h.dt_snapshot().row_basenames == expected, why).await;
        if converged.is_ok() {
            return Ok(());
        }
        let got = h.dt_snapshot().row_basenames;
        anyhow::bail!(
            "{why}: row order didn't converge\n  expected first 10: {:?}\n  got first 10:      {:?}",
            &expected[..10.min(expected.len())],
            &got[..10.min(got.len())],
        )
    }

    await_order(&mut h, &alpha_asc, "initial alpha asc").await?;

    h.set_var(
        "test::sort_dir",
        graphix_compiler::rep::make_variant(literal!("Descending"), []),
    )?;
    await_order(&mut h, &alpha_desc, "alpha desc after direction flip").await?;

    h.set_var("test::sort_col", Value::String(arcstr::literal!("beta")))?;
    await_order(&mut h, &beta_desc, "beta desc after column switch").await?;

    h.set_var(
        "test::sort_dir",
        graphix_compiler::rep::make_variant(literal!("Ascending"), []),
    )?;
    await_order(&mut h, &beta_asc, "beta asc after direction flip").await?;

    h.set_var("test::sort_col", Value::String(arcstr::literal!("alpha")))?;
    await_order(&mut h, &alpha_asc, "alpha asc after returning to alpha").await?;

    Ok(())
}

#[test]
fn sparkline_decimation() {
    use crate::widgets::data_table::decimate_sparkline;
    use std::{
        collections::VecDeque,
        time::{Duration, Instant},
    };

    let base = Instant::now();
    let mut history: VecDeque<(Instant, f64)> = (0..100)
        .map(|i| {
            let t = base + Duration::from_millis(i * 10);
            let v = (i as f64 * 0.1).sin() * 100.0;
            (t, v)
        })
        .collect();

    assert_eq!(history.len(), 100);
    decimate_sparkline(&mut history);
    assert_eq!(history.len(), 50);

    // each run of four keeps two; a tail shorter than four stays whole
    decimate_sparkline(&mut history);
    assert_eq!(history.len(), 26);

    let times: Vec<_> = history.iter().map(|(t, _)| *t).collect();
    for w in times.windows(2) {
        assert!(w[1] >= w[0], "times not monotonic");
    }
}

/// Text column on_edit fires through begin → input → submit; an
/// unparseable buffer commits as a string.
#[tokio::test(flavor = "current_thread")]
async fn on_edit_text_column() -> Result<()> {
    let code = r#"

let mut log = "";
let edit = |#path: string, #value: Any| log <- "[path]=[value]";
let tbl = { rows: ["r0"], columns: [
        text_column(#name: "c0", #source: &"old", #on_edit: edit)
    ] };
let result = data_table(
#table: &tbl
)
"#;
    let mut h = dt(code).await?;
    let _ = h.watch("test::log").await?;
    h.drain().await?;
    h.dt_mut().handle_cell_edit(0, "c0".into());
    h.dt_mut().handle_cell_edit_input("new".into());
    h.dt_mut().handle_cell_edit_submit();
    h.drain().await?;
    let log = h.get_watched("test::log");
    assert_eq!(
        log,
        Some(&Value::String(arcstr::literal!("r0/c0=new"))),
        "on_edit text submit should have fired with the new value",
    );
    Ok(())
}

/// A numeric edit buffer commits as an i64, not a string.
#[tokio::test(flavor = "current_thread")]
async fn on_edit_text_column_parses_number() -> Result<()> {
    let code = r#"

let mut got: Any = null;
let edit = |#path: string, #value: Any| got <- value;
let tbl = { rows: ["r0"], columns: [
        text_column(#name: "c0", #source: &"1", #on_edit: edit)
    ] };
let result = data_table(
#table: &tbl
)
"#;
    let mut h = dt(code).await?;
    let _ = h.watch("test::got").await?;
    h.drain().await?;
    h.dt_mut().handle_cell_edit(0, "c0".into());
    h.dt_mut().handle_cell_edit_input("42".into());
    h.dt_mut().handle_cell_edit_submit();
    h.drain().await?;
    assert_eq!(h.get_watched("test::got"), Some(&Value::I64(42)));
    Ok(())
}

/// Cancelling a text edit does not fire on_edit.
#[tokio::test(flavor = "current_thread")]
async fn on_edit_text_cancel() -> Result<()> {
    let code = r#"

let mut log = "";
let edit = |#path: string, #value: Any| log <- "[path]=[value]";
let tbl = { rows: ["r0"], columns: [
        text_column(#name: "c0", #source: &"x", #on_edit: edit)
    ] };
let result = data_table(
#table: &tbl
)
"#;
    let mut h = dt(code).await?;
    let _ = h.watch("test::log").await?;
    h.drain().await?;
    h.dt_mut().handle_cell_edit(0, "c0".into());
    h.dt_mut().handle_cell_edit_input("never-applied".into());
    h.dt_mut().handle_cell_edit_cancel();
    h.drain().await?;
    let log = h.get_watched("test::log");
    assert_eq!(
        log,
        Some(&Value::String(arcstr::literal!(""))),
        "cancel must not invoke on_edit, got: {log:?}",
    );
    Ok(())
}

/// Clicking a Toggle cell fires on_edit through the full pixel path.
#[tokio::test(flavor = "current_thread")]
async fn on_edit_toggle_column() -> Result<()> {
    let code = r#"

let mut log = "";
let toggled = |#path: string, #value: bool| log <- "[path]=[value]";
let tbl = { rows: ["r0"], columns: [
        { name: "c0", typ: `Toggle({ on_edit: toggled }),
            display_name: null,
            source: &"false",
            on_resize: &null, width: &null }
    ] };
let result = data_table(
#table: &tbl
)
"#;
    let mut h = GuiTestHarness::with_viewport(
        &table_code(code),
        iced_core::Size::new(500.0, 200.0),
    )
    .await?;
    let _ = h.watch("test::log").await?;
    h.drain().await?;
    h.layout();
    let bounds = h.dt().dt_cell_bounds(0, "c0").expect("c0 visible");
    let p = iced_core::Point::new(bounds.x + 15.0, bounds.center().y);
    let msgs = h.click(p);
    expect_call_with_args(&msgs, |args| {
        let v: Vec<_> = args.iter().collect();
        matches!(v.as_slice(),
            [Value::String(p), Value::Bool(true)]
            if p == &arcstr::literal!("r0/c0"))
    });
    h.dispatch_calls(&msgs).await?;
    assert_eq!(
        h.get_watched("test::log"),
        Some(&Value::String(arcstr::literal!("r0/c0=true"))),
    );
    Ok(())
}

/// Selecting a Combo option fires on_edit with the choice id, not its
/// label.
#[tokio::test(flavor = "current_thread")]
async fn on_edit_combo_column() -> Result<()> {
    let code = r#"

let mut log = "";
let pick = |#path: string, #value: string| log <- "[path]=[value]";
let tbl = { rows: ["r0"], columns: [
        { name: "c0", typ: `Combo({
                choices: [{id: "a", label: "Alpha"}, {id: "b", label: "Bravo"}],
                on_edit: pick
            }),
            display_name: null,
            source: &"a",
            on_resize: &null, width: &null }
    ] };
let result = data_table(
#table: &tbl
)
"#;
    let mut h = GuiTestHarness::with_viewport(
        &table_code(code),
        iced_core::Size::new(500.0, 300.0),
    )
    .await?;
    let _ = h.watch("test::log").await?;
    h.drain().await?;
    h.layout();
    let bounds = h.dt().dt_cell_bounds(0, "c0").expect("c0 visible");
    let open_msgs = h.click(bounds.center());
    assert!(
        !open_msgs.iter().any(|m| matches!(m, Message::Call(_, _))),
        "opening the pick list should not fire on_edit; got {open_msgs:?}",
    );
    // The overlay opens below the cell; each option is ~22px tall.
    let option_h = 22.0_f32;
    let p = iced_core::Point::new(
        bounds.center().x,
        bounds.y + bounds.height + option_h * 1.5,
    );
    let pick_msgs = h.click(p);
    expect_call_with_args(&pick_msgs, |args| {
        let v: Vec<_> = args.iter().collect();
        matches!(v.as_slice(),
            [Value::String(p), Value::String(id)]
            if p == &arcstr::literal!("r0/c0") && id == &arcstr::literal!("b"))
    });
    h.dispatch_calls(&pick_msgs).await?;
    assert_eq!(
        h.get_watched("test::log"),
        Some(&Value::String(arcstr::literal!("r0/c0=b"))),
    );
    Ok(())
}

/// Clicking a Spin cell's + button fires on_edit with the incremented
/// value.
#[tokio::test(flavor = "current_thread")]
async fn on_edit_spin_column() -> Result<()> {
    let code = r#"

let mut log = "";
let bumped = |#path: string, #value: f64| log <- "[path]=[value]";
let tbl = { rows: ["r0"], columns: [
        { name: "c0", typ: `Spin({ min: 0.0, max: 10.0, increment: 1.0, on_edit: bumped }),
            display_name: null,
            source: &"5.0",
            on_resize: &null, width: &null }
    ] };
let result = data_table(
#table: &tbl
)
"#;
    let mut h = GuiTestHarness::with_viewport(
        &table_code(code),
        iced_core::Size::new(500.0, 200.0),
    )
    .await?;
    let _ = h.watch("test::log").await?;
    h.drain().await?;
    h.layout();
    let bounds = h.dt().dt_cell_bounds(0, "c0").expect("c0 visible");
    // The cell is a Row [−, label, +]; scanning from the right, the
    // first Call is the + button.
    let only_call = |msgs: &[Message]| -> Option<ValArray> {
        msgs.iter().find_map(|m| match m {
            Message::Call(_, args) => Some(args.clone()),
            _ => None,
        })
    };
    let mut hit_args: Option<ValArray> = None;
    for offset in (10..=70).rev().step_by(2) {
        let p = iced_core::Point::new(bounds.x + offset as f32, bounds.center().y);
        let msgs = h.click(p);
        if let Some(args) = only_call(&msgs) {
            hit_args = Some(args);
            h.dispatch_calls(&msgs).await?;
            break;
        }
    }
    let args = hit_args.expect("no click position produced a Call on the spin cell");
    let v: Vec<_> = args.iter().collect();
    assert!(
        matches!(v.as_slice(),
            [Value::String(p), Value::F64(x)]
            if p == &arcstr::literal!("r0/c0") && (*x - 6.0).abs() < 1e-9),
        "rightmost spin button should be + (val 6.0), got args: {:?}",
        args,
    );
    assert_eq!(
        h.get_watched("test::log"),
        Some(&Value::String(arcstr::literal!("r0/c0=6.0"))),
    );
    Ok(())
}

/// A Spin cell holding a value past its range edits to a value inside it,
/// from either button.
#[tokio::test(flavor = "current_thread")]
async fn spin_edits_stay_in_range() -> Result<()> {
    let code = r#"

let bumped = |#path: string, #value: f64| null;
let tbl = { rows: ["r0"], columns: [
        { name: "c0", typ: `Spin({ min: 0.0, max: 10.0, increment: 1.0, on_edit: bumped }),
            display_name: null,
            source: &"100.0",
            on_resize: &null, width: &null }
    ] };
let result = data_table(#table: &tbl)
"#;
    let mut h = GuiTestHarness::with_viewport(
        &table_code(code),
        iced_core::Size::new(500.0, 200.0),
    )
    .await?;
    h.drain().await?;
    h.layout();
    let bounds = h.dt().dt_cell_bounds(0, "c0").expect("c0 visible");
    let mut edits = Vec::new();
    for offset in (2..=90).step_by(2) {
        let p = iced_core::Point::new(bounds.x + offset as f32, bounds.center().y);
        edits.extend(h.click(p).into_iter().filter_map(|m| match m {
            Message::Call(_, args) => match args.get(1) {
                Some(Value::F64(x)) => Some(*x),
                _ => None,
            },
            _ => None,
        }));
    }
    assert!(!edits.is_empty(), "no click reached a spin button");
    assert!(edits.iter().all(|x| *x == 10.0), "{edits:?}");
    Ok(())
}

/// Clicking a Button cell fires on_click with (path, label).
#[tokio::test(flavor = "current_thread")]
async fn on_click_button_column() -> Result<()> {
    let code = r#"

let mut log = "";
let pressed = |#path: string, #value: Any| log <- "[path]=[value]";
let tbl = { rows: ["r0"], columns: [
        { name: "c0", typ: `Button({ on_click: pressed }),
            display_name: null,
            source: &"Run",
            on_resize: &null, width: &null }
    ] };
let result = data_table(
#table: &tbl
)
"#;
    let mut h = GuiTestHarness::with_viewport(
        &table_code(code),
        iced_core::Size::new(500.0, 200.0),
    )
    .await?;
    let _ = h.watch("test::log").await?;
    h.drain().await?;
    h.layout();
    let bounds = h.dt().dt_cell_bounds(0, "c0").expect("c0 visible");
    let p = iced_core::Point::new(bounds.x + 15.0, bounds.center().y);
    let msgs = h.click(p);
    expect_call_with_args(&msgs, |args| {
        let v: Vec<_> = args.iter().collect();
        matches!(v.as_slice(),
            [Value::String(p), Value::String(label)]
            if p == &arcstr::literal!("r0/c0") && label == &arcstr::literal!("Run"))
    });
    h.dispatch_calls(&msgs).await?;
    assert_eq!(
        h.get_watched("test::log"),
        Some(&Value::String(arcstr::literal!("r0/c0=Run"))),
    );
    Ok(())
}

/// on_update fires when a subscribed cell receives a netidx value.
#[tokio::test(flavor = "current_thread")]
async fn on_update_fires_for_subscribed_cell() -> Result<()> {
    let code = r#"

let mut log = "";
sys::net::publish("/local/dt7/r0/c0", v64:42);
let tbl = { rows: ["/local/dt7/r0"], columns: ["c0"] };
let result = data_table(
    #on_update: |#path: string, #value: Primitive| log <- "[path]=[value]",
    #table: &tbl
)
"#;
    let mut h = dt(code).await?;
    let _ = h.watch("test::log").await?;
    h.wait_until(
        |h| matches!(h.get_watched("test::log"), Some(Value::String(s)) if !s.is_empty()),
        "on_update's log",
    )
    .await?;
    let log = h.get_watched("test::log");
    assert!(
        matches!(log, Some(Value::String(s))
            if s.contains("/local/dt7/r0/c0") && s.contains("42")),
        "on_update should have received published value, got: {log:?}",
    );
    Ok(())
}

/// on_update takes a Primitive, so its call refuses a map published at a
/// cell; the number beside it is delivered.
#[tokio::test(flavor = "current_thread")]
async fn on_update_skips_a_map() -> Result<()> {
    let code = r#"

let mut log: Array<string> = [];
sys::net::publish("/local/dt_map/r0/c0", {"a" => 1});
sys::net::publish("/local/dt_map/r0/c1", v64:42);
let tbl = { rows: ["/local/dt_map/r0"], columns: ["c0", "c1"] };
let result = data_table(
    #on_update: |#path: string, #value: Primitive| log <- path ~ array::push(log, path),
    #table: &tbl
)
"#;
    let mut h = dt(code).await?;
    let _ = h.watch("test::log").await?;
    let heard = |h: &GuiTestHarness, path: &str| {
        matches!(h.get_watched("test::log"), Some(Value::Array(a))
            if a.iter().any(|p| p == &Value::String(path.into())))
    };
    h.wait_until(|h| heard(h, "/local/dt_map/r0/c1"), "c1").await?;
    h.drain().await?;
    assert!(!heard(&h, "/local/dt_map/r0/c0"), "{:?}", h.get_watched("test::log"));
    Ok(())
}

/// A Map source entry backed by a graphix variable follows the variable.
#[tokio::test(flavor = "current_thread")]
async fn a_map_source_follows_its_variables() -> Result<()> {
    let code = r#"

let a = "v1";
let tbl = { rows: ["r0"], columns: [
        text_column(#name: "c0", #source: &{"r0" => a})
    ] };
let result = data_table(
#table: &tbl
)
"#;
    let mut h = dt(code).await?;
    assert_eq!(h.dt_snapshot().grid[0][0], "v1");
    h.set_var("test::a", Value::String(arcstr::literal!("v1b")))?;
    h.wait_until(|h| h.dt_snapshot().grid[0][0] == "v1b", "the new value").await?;
    assert_eq!(h.dt_snapshot().grid[0][0], "v1b");
    Ok(())
}

/// A table whose only column has a stored source renders in Table mode,
/// not Value mode.
#[tokio::test(flavor = "current_thread")]
async fn a_stored_source_column_keeps_table_mode() -> Result<()> {
    let code = r#"

let tbl = { rows: ["r0", "r1"], columns: [
        text_column(#name: "region", #source: &"prod", #display_name: "Region")
    ] };
let result = data_table(
#table: &tbl
)
"#;
    let h = dt(code).await?;
    let snap = h.dt_snapshot();
    assert!(!snap.is_value_mode, "should render as Table, not Value");
    assert_eq!(
        snap.col_names.iter().map(|s| s.as_str()).collect::<Vec<_>>(),
        vec!["region"]
    );
    Ok(())
}

/// A source over a Map that a connect rewrites shows every update, not
/// only the first, in subscribed rows (the data_table_calculated example).
#[tokio::test(flavor = "current_thread")]
async fn a_connected_map_source_shows_every_update() -> Result<()> {
    let code = r#"

sys::net::publish("/local/dt8b/r0/c0", v64:0);
sys::net::publish("/local/dt8b/r1/c0", v64:0);
let mut data: Map<string, Map<string, i64>> = {};
let push = |row: string, sum: i64| {
    let sums = opt::or_default(map::get(data, "sum"), {});
    data <- sum ~ map::insert(data, "sum", map::insert(sums, row, sum))
};
let tbl = {
    rows: ["/local/dt8b/r0", "/local/dt8b/r1"],
    columns: [
        "c0",
        text_column(#name: "sum", #source: &opt::or_default(map::get(data, "sum"), {}), #display_name: "A + B")
    ]
};
let result = data_table(
#table: &tbl
)
"#;
    let mut h = dt(code).await?;
    let snap = h.dt_snapshot();
    let sum_col =
        snap.col_names.iter().position(|n| n == "sum").expect("sum column present");
    let r0 = snap.row_basenames.iter().position(|n| n == "r0").unwrap();
    let r1 = snap.row_basenames.iter().position(|n| n == "r1").unwrap();
    assert_eq!(snap.grid[r0][sum_col], "");
    let push_id = h.compile_named_callable("test::push").await?;
    h.call_callback(
        push_id,
        ValArray::from_iter([Value::String(arcstr::literal!("r0")), Value::I64(5)]),
    )
    .await?;
    h.drain().await?;
    assert_eq!(h.dt_snapshot().grid[r0][sum_col], "5", "first update");
    h.call_callback(
        push_id,
        ValArray::from_iter([Value::String(arcstr::literal!("r0")), Value::I64(9)]),
    )
    .await?;
    h.drain().await?;
    assert_eq!(h.dt_snapshot().grid[r0][sum_col], "9", "second update");
    h.call_callback(
        push_id,
        ValArray::from_iter([Value::String(arcstr::literal!("r1")), Value::I64(3)]),
    )
    .await?;
    h.drain().await?;
    assert_eq!(h.dt_snapshot().grid[r0][sum_col], "9", "r0 preserved");
    assert_eq!(h.dt_snapshot().grid[r1][sum_col], "3", "r1 update");
    // Several pushes between drains must land the latest value.
    for v in [10i64, 20, 30, 40] {
        h.f.gx.call(
            push_id,
            ValArray::from_iter([Value::String(arcstr::literal!("r0")), Value::I64(v)]),
        )?;
    }
    h.drain().await?;
    assert_eq!(h.dt_snapshot().grid[r0][sum_col], "40", "rapid updates");
    Ok(())
}

/// A column-width ref controls `dt_ref_width` for that column.
#[tokio::test(flavor = "current_thread")]
async fn column_width_ref_controlled() -> Result<()> {
    let code = r#"

let w = 120.0;
let tbl = { rows: ["r0"], columns: [
        text_column(#name: "c0", #source: &`Netidx(null), #width: &w)
    ] };
let result = data_table(
#table: &tbl
)
"#;
    let h = dt(code).await?;
    assert_eq!(h.dt().dt_ref_width("c0"), Some(120.0));
    Ok(())
}

/// A drag of the header's resize handle calls `on_resize` with the width
/// the drag reached.
#[tokio::test(flavor = "current_thread")]
async fn on_resize_fires_on_drag() -> Result<()> {
    let code = r#"

let mut log = 0.0;
let on_w = |new_w: f64| log <- new_w;
let w = 100.0;
let tbl = { rows: ["r0"], columns: [
        text_column(#name: "c0", #source: &"x", #width: &w, #on_resize: on_w)
    ] };
let result = data_table(
#table: &tbl
)
"#;
    let mut h =
        GuiTestHarness::with_viewport(&table_code(code), Size::new(600.0, 200.0)).await?;
    let _ = h.watch("test::log").await?;
    h.drain().await?;
    h.layout();
    let b = h.dt().dt_cell_bounds(0, "c0").expect("c0 visible");
    let handle = Point::new(b.x + b.width - 7.5, 14.0);
    h.drag_live(handle, Point::new(handle.x + 80.0, 14.0), 4).await?;
    h.drain().await?;
    assert_eq!(h.get_watched("test::log"), Some(&Value::F64(180.0)));
    assert!(!h.dt().dt_is_resizing());
    Ok(())
}

/// A Sparkline column accumulates values published over netidx.
#[tokio::test(flavor = "current_thread")]
async fn sparkline_accumulates() -> Result<()> {
    let code = r#"

let c = 0;
sys::net::publish("/local/dt17/r0/load", c);
let tbl = { rows: ["/local/dt17/r0"], columns: [
        { name: "load", typ: `Sparkline({ history_seconds: 60.0, min: null, max: null }),
            display_name: null,
            source: &`Netidx(null),
            on_resize: &null, width: &null }
    ] };
let result = data_table(
#table: &tbl
)
"#;
    let mut h = dt(code).await?;
    for v in [1, 2, 3] {
        h.set_var("test::c", Value::I64(v))?;
        h.wait_until(
            |h| {
                let vs = h.dt().dt_sparkline_values("r0", "load").unwrap_or_default();
                vs.contains(&(v as f64))
            },
            "the sparkline to receive the value",
        )
        .await?;
    }
    assert!(
        h.dt()
            .dt_sparkline_values("r0", "load")
            .expect("sparkline history")
            .ends_with(&[1.0, 2.0, 3.0])
    );
    Ok(())
}

/// A Sparkline column's source that parses as f64 seeds the history.
#[tokio::test(flavor = "current_thread")]
async fn a_sparkline_source_seeds_history() -> Result<()> {
    let code = r#"

let tbl = { rows: ["r0"], columns: [
        "anchor",
        { name: "spark", typ: `Sparkline({ history_seconds: 60.0, min: null, max: null }),
            display_name: null,
            source: &"7.5",
            on_resize: &null, width: &null }
    ] };
let result = data_table(
#table: &tbl
)
"#;
    let h = dt(code).await?;
    assert_eq!(h.dt().dt_sparkline_values("r0", "spark").as_deref(), Some(&[7.5][..]));
    Ok(())
}

/// A sparkline takes a point from its own source only: another column's
/// source and a sort change add none.
#[tokio::test(flavor = "current_thread")]
async fn sparkline_defaults_ignore_other_columns() -> Result<()> {
    let code = r#"

let other = "a";
let mut sort: Array<SortBy> = [];
let resort = |t: Any| sort <- t ~ [{ column: "other", direction: `Descending }];
let tbl = { rows: ["r0"], columns: [
        text_column(#name: "other", #source: &other),
        { name: "spark", typ: `Sparkline({ history_seconds: 60.0, min: null, max: null }),
            display_name: null,
            source: &"7.5",
            on_resize: &null, width: &null }
    ] };
let result = data_table(#sort_by: &sort, #table: &tbl)
"#;
    let mut h = dt(code).await?;
    h.set_var("test::other", Value::from("b"))?;
    h.drain().await?;
    let resort = h.compile_named_callable("test::resort").await?;
    h.call_callback(resort, ValArray::from_iter([Value::Null])).await?;
    assert_eq!(h.dt().dt_sort_indicator("other").as_deref(), Some(" ▼"), "the resort");
    assert_eq!(h.dt().dt_sparkline_values("r0", "spark").as_deref(), Some(&[7.5][..]));
    Ok(())
}

/// Arrow keys move the selection and Enter fires on_activate.
/// on_select must feed `#selection` back or every key restarts from
/// the default cell.
#[tokio::test(flavor = "current_thread")]
async fn keyboard_nav_arrows_and_enter() -> Result<()> {
    let code = r#"

let mut sel = [];
let mut selected = "";
let mut activated = "";
let tbl = { rows: ["r0", "r1"], columns: ["c0", "c1"] };
let result = data_table(
    #selection: &sel,
    #on_select: |#path: string| {
        sel <- [path];
        selected <- path
    },
    #on_activate: |#path: string| activated <- path,
    #table: &tbl
)
"#;
    let mut h = GuiTestHarness::with_viewport(
        &table_code(code),
        iced_core::Size::new(500.0, 200.0),
    )
    .await?;
    let _ = h.watch("test::selected").await?;
    let _ = h.watch("test::activated").await?;
    h.drain().await?;
    h.layout();
    // A click focuses the KeyboardArea.
    let msgs = h.click(iced_core::Point::new(100.0, 40.0));
    h.dispatch_calls(&msgs).await?;

    let msgs = h.press_key(iced_core::keyboard::key::Named::ArrowRight);
    h.dispatch_calls(&msgs).await?;
    assert_eq!(
        h.get_watched("test::selected"),
        Some(&Value::String(arcstr::literal!("r0/c1")))
    );

    let msgs = h.press_key(iced_core::keyboard::key::Named::ArrowDown);
    h.dispatch_calls(&msgs).await?;
    assert_eq!(
        h.get_watched("test::selected"),
        Some(&Value::String(arcstr::literal!("r1/c1")))
    );

    let msgs = h.press_key(iced_core::keyboard::key::Named::Enter);
    h.dispatch_calls(&msgs).await?;
    assert_eq!(
        h.get_watched("test::activated"),
        Some(&Value::String(arcstr::literal!("r1")))
    );
    Ok(())
}

/// Clicking the name column fires on_activate but not on_select.
#[tokio::test(flavor = "current_thread")]
async fn name_click_activate_only() -> Result<()> {
    let code = r#"

let mut sel_log = "";
let mut act_log = "";
let tbl = { rows: ["r0"], columns: ["c0"] };
let result = data_table(
    #on_select: |#path: string| sel_log <- path,
    #on_activate: |#path: string| act_log <- path,
    #table: &tbl
)
"#;
    let mut h = dt(code).await?;
    let _ = h.watch("test::sel_log").await?;
    let _ = h.watch("test::act_log").await?;
    h.drain().await?;
    h.dt_mut().handle_cell_click(0, crate::widgets::data_table::ROW_NAME_KEY);
    h.drain().await?;
    assert_eq!(
        h.get_watched("test::act_log"),
        Some(&Value::String(arcstr::literal!("r0")))
    );
    assert_eq!(
        h.get_watched("test::sel_log"),
        Some(&Value::String(arcstr::literal!(""))),
        "on_select must not fire for the name column"
    );
    Ok(())
}

/// A second click on a resize handle within 400ms auto-fits, writing
/// `user_widths`.
#[tokio::test(flavor = "current_thread")]
async fn resize_handle_double_click_autofits() -> Result<()> {
    let code = r#"

let long = "wider than MIN_COL_WIDTH default";
let tbl = { rows: ["r0"], columns: [
        text_column(#name: "c0", #source: &long)
    ] };
let result = data_table(
#table: &tbl
)
"#;
    let mut h = dt(code).await?;
    h.layout();
    assert_eq!(h.dt().dt_user_width("c0"), None);
    h.dt_mut().handle_column_resize_start(literal!("c0"));
    h.dt_mut().handle_column_resize_start(literal!("c0"));
    let w = h.dt().dt_user_width("c0").expect("auto-fit writes user_widths");
    assert!(w > 80.0, "auto-fit width must exceed MIN_COL_WIDTH, got {w}");
    Ok(())
}

/// An auto-fit asks `on_resize` of a column without a width ref, as a
/// drag does, and the column takes the fit width itself.
#[tokio::test(flavor = "current_thread")]
async fn auto_fit_asks_on_resize_without_a_width_ref() -> Result<()> {
    let code = r#"

let mut log = 0.0;
let long = "wider than MIN_COL_WIDTH default";
let tbl = { rows: ["r0"], columns: [
        text_column(#name: "c0", #source: &long, #on_resize: |w: f64| log <- w)
    ] };
let result = data_table(#table: &tbl)
"#;
    let mut h = dt(code).await?;
    let _ = h.watch("test::log").await?;
    h.layout();
    h.dt_mut().handle_column_resize_start(literal!("c0"));
    h.dt_mut().handle_column_resize_start(literal!("c0"));
    let w = h.dt().dt_user_width("c0").expect("auto-fit writes user_widths");
    h.drain().await?;
    assert_eq!(h.get_watched("test::log"), Some(&Value::F64(w as f64)));
    Ok(())
}

/// Quick presses on two columns' handles, as after a scroll brings
/// another column under the cursor, start a drag of the second.
#[tokio::test(flavor = "current_thread")]
async fn resize_presses_on_two_columns_drag_the_second() -> Result<()> {
    let code = r#"

let tbl = { rows: ["r0"], columns: ["c0", "c1"] };
let result = data_table(#table: &tbl)
"#;
    let mut h = dt(code).await?;
    h.layout();
    h.dt_mut().handle_column_resize_start(literal!("c0"));
    h.dt_mut().handle_column_resize_start(literal!("c1"));
    assert_eq!(h.dt().dt_user_width("c0"), None);
    assert!(h.dt_mut().handle_mouse_move_resize(100.0).is_none());
    assert!(h.dt_mut().handle_mouse_move_resize(150.0).is_none());
    assert_eq!(h.dt().dt_user_width("c0"), None);
    assert!(h.dt().dt_user_width("c1").is_some());
    Ok(())
}

/// Viewport metrics update on every layout pass, including a pure
/// window resize.
#[tokio::test(flavor = "current_thread")]
async fn viewport_metrics_update_on_resize() -> Result<()> {
    let code = r#"

let tbl = { rows: ["r0", "r1", "r2", "r3", "r4"], columns: ["c0", "c1", "c2"] };
let result = data_table(#table: &tbl)
"#;
    use iced_core::Size;
    let mut h =
        GuiTestHarness::with_viewport(&table_code(code), Size::new(800.0, 400.0)).await?;
    h.drain().await?;
    h.layout();
    let (w0, h0, rows0) = h.dt().dt_viewport_metrics();
    assert!((w0 - 800.0).abs() < 0.5, "initial viewport_width ~800, got {w0}");
    assert!((h0 - 400.0).abs() < 0.5, "initial viewport_height ~400, got {h0}");
    assert!(rows0 > 1, "rows_in_view > 1 at 400px tall, got {rows0}");

    h.resize(Size::new(200.0, 80.0));
    let (w1, h1, rows1) = h.dt().dt_viewport_metrics();
    assert!((w1 - 200.0).abs() < 0.5, "post-shrink viewport_width ~200, got {w1}");
    assert!((h1 - 80.0).abs() < 0.5, "post-shrink viewport_height ~80, got {h1}");
    assert!(rows1 < rows0, "rows_in_view shrank: before {rows0}, after {rows1}");

    h.resize(Size::new(1200.0, 600.0));
    let (w2, h2, _rows2) = h.dt().dt_viewport_metrics();
    assert!((w2 - 1200.0).abs() < 0.5, "post-grow viewport_width ~1200, got {w2}");
    assert!((h2 - 600.0).abs() < 0.5, "post-grow viewport_height ~600, got {h2}");
    Ok(())
}

/// `col_at_offset` maps a scroll offset through the prefix sum of the
/// actual column widths.
#[tokio::test(flavor = "current_thread")]
async fn horizontal_scroll_variable_width() -> Result<()> {
    let code = r#"

let tbl = { rows: ["r"], columns: [
        text_column(#name: "a", #source: &"a"),
        text_column(#name: "b", #source: &"b"),
        text_column(#name: "c", #source: &"c")
    ] };
let result = data_table(
#table: &tbl
)
"#;
    let h = dt(code).await?;
    let w = h.dt();
    w.dt_set_cached_width("\0__rowname__", 80.0);
    w.dt_set_cached_width("a", 60.0);
    w.dt_set_cached_width("b", 200.0);
    w.dt_set_cached_width("c", 140.0);
    // The name column is pinned, so offsets count data columns only:
    // midpoint boundaries at 30 (a | b) and 60 + 100 = 160 (b | c).
    assert_eq!(w.col_at_offset_for_test(0.0), 0, "ox=0 → first_col=0");
    assert_eq!(w.col_at_offset_for_test(29.0), 0, "ox=29 still in col a");
    assert_eq!(w.col_at_offset_for_test(31.0), 1, "ox=31 lands on col b");
    assert_eq!(w.col_at_offset_for_test(159.0), 1, "ox=159 still in col b");
    assert_eq!(w.col_at_offset_for_test(161.0), 2, "ox=161 lands on col c");
    Ok(())
}
/// A negative sparkline window accepts live updates.
#[tokio::test(flavor = "current_thread")]
async fn sparkline_negative_history_accepts_updates() -> Result<()> {
    let code = r#"

let mut c = 0;
c <- sys::time::timer(duration:100.ms, false) ~ 5;
sys::net::publish("/local/dt_hs/r0/load", c);
let tbl = { rows: ["/local/dt_hs/r0"], columns: [
        { name: "load", typ: `Sparkline({ history_seconds: -1.0, min: null, max: null }),
            display_name: null,
            source: &`Netidx(null),
            on_resize: &null, width: &null }
    ] };
let result = data_table(
#table: &tbl
)
"#;
    let mut h = dt(code).await?;
    h.wait_until(
        |h| {
            let vs = h.dt().dt_sparkline_values("r0", "load").unwrap_or_default();
            vs.contains(&5.0)
        },
        "sparkline update to land without panicking on invalid history_seconds",
    )
    .await?;
    Ok(())
}

/// A Button column passes the raw `Value` to on_click, not its display
/// string.
#[tokio::test(flavor = "current_thread")]
async fn button_column_passes_typed_raw_value() -> Result<()> {
    let code = r#"

let mut pressed_val: Any = null;
let pressed = |#path: string, #value: Any| {
    pressed_val <- value;
    null
};
let tbl = { rows: ["r0"], columns: [
        { name: "go", typ: `Button({ on_click: pressed }),
            display_name: null,
            source: &{"r0" => i64:7},
            on_resize: &null, width: &null }
    ] };
let result = data_table(
#table: &tbl
)
"#;
    let mut h = GuiTestHarness::with_viewport(
        &table_code(code),
        iced_core::Size::new(500.0, 200.0),
    )
    .await?;
    let _ = h.watch("test::pressed_val").await?;
    h.drain().await?;
    h.layout();
    let bounds = h.dt().dt_cell_bounds(0, "go").expect("go col visible");
    let p = iced_core::Point::new(bounds.x + 15.0, bounds.center().y);
    let msgs = h.click(p);
    expect_call_with_args(&msgs, |args| {
        let v: Vec<_> = args.iter().collect();
        matches!(
            v.as_slice(),
            [Value::String(p), Value::I64(7)]
            if p == &arcstr::literal!("r0/go"),
        )
    });
    h.dispatch_calls(&msgs).await?;
    assert_eq!(
        h.get_watched("test::pressed_val"),
        Some(&Value::I64(7)),
        "callback must receive the typed Value, not a string",
    );
    Ok(())
}
/// A virtual column never subscribes to `row_path/virtual_col`.
#[tokio::test(flavor = "current_thread")]
async fn virtual_col_does_not_create_subscription() -> Result<()> {
    // A publication at the virtual column's would-be path must not
    // shadow its default.
    let code = r#"

sys::net::publish("/local/dt_virt/r0/real", "real-val");
sys::net::publish("/local/dt_virt/r0/ghost", "from-publisher");
let tbl = { rows: ["/local/dt_virt/r0"], columns: [
        "real",
        text_column(#name: "ghost", #source: &"from-default")
    ] };
let result = data_table(
#table: &tbl
)
"#;
    let mut h = dt(code).await?;
    h.wait_until(
        |h| {
            let snap = h.dt_snapshot();
            let real_i = snap.col_names.iter().position(|n| n == "real");
            real_i.map(|i| snap.grid[0][i] == "real-val").unwrap_or(false)
        },
        "real column value to arrive",
    )
    .await?;
    let snap = h.dt_snapshot();
    let ghost_i =
        snap.col_names.iter().position(|n| n == "ghost").expect("ghost column present");
    assert_eq!(
        snap.grid[0][ghost_i], "from-default",
        "virtual column must use its default, not a coincident publication",
    );
    assert!(h.dt().dt_subscribed_rows("ghost").is_empty());
    assert_eq!(h.dt().dt_subscription_count(), 1);
    Ok(())
}

/// A column whose `source` ref is still bottom stays blank with no
/// subscriptions (even when named in `sort_by`) until its value arrives;
/// arriving as static keeps zero subscriptions, and arriving as `null`
/// (Netidx) subscribes and delivers the live value.
#[tokio::test(flavor = "current_thread")]
async fn pending_source_stays_blank_with_no_subscription_until_value_arrives()
-> Result<()> {
    let code = r#"
sys::net::publish("/local/dt_pend/r0/real", "real-val");
sys::net::publish("/local/dt_pend/r0/late", "from-publisher");
let src: gui::data_table::Source = never();
let mut seen: Array<string> = [];
let on_update = |#path: string, #value: Primitive| on path {
    seen <- array::push(seen, path)
};
let tbl = { rows: ["/local/dt_pend/r0"], columns: [
    "real",
    text_column(#name: "late", #source: &src)
] };
let sort_by: Array<SortBy> = [{ column: "late", direction: `Ascending }];
let result = data_table(
    #table: &tbl,
    #sort_by: &sort_by,
    #on_update: on_update
)
"#;
    let mut h = dt(code).await?;
    h.watch("test::seen").await?;
    h.wait_until(
        |h| {
            let snap = h.dt_snapshot();
            let real_i = snap.col_names.iter().position(|n| n == "real");
            real_i.map(|i| snap.grid[0][i] == "real-val").unwrap_or(false)
        },
        "real column value to arrive",
    )
    .await?;
    let snap = h.dt_snapshot();
    let late_i =
        snap.col_names.iter().position(|n| n == "late").expect("late column present");
    assert_eq!(snap.grid[0][late_i], "", "pending source must render blank");
    assert!(
        h.dt().dt_subscribed_rows("late").is_empty(),
        "pending source must not subscribe"
    );
    assert_eq!(h.dt().dt_subscription_count(), 1);
    if let Some(Value::Array(paths)) = h.get_watched("test::seen") {
        assert!(
            !paths.iter().any(|p| p == &Value::from("r0/late")),
            "on_update must not fire for a pending source: {paths:?}"
        );
    }

    // Delivering a static source shows its value without subscribing.
    h.set_var("test::src", Value::from("from-static"))?;
    h.drain().await?;
    h.before_view();
    let snap = h.dt_snapshot();
    assert_eq!(snap.grid[0][late_i], "from-static");
    assert!(h.dt().dt_subscribed_rows("late").is_empty());
    assert_eq!(h.dt().dt_subscription_count(), 1);

    // Switching to `` `Netidx(null) `` subscribes and delivers the published value.
    h.set_var(
        "test::src",
        graphix_compiler::rep::make_variant(arcstr::literal!("Netidx"), [Value::Null]),
    )?;
    h.wait_until(
        |h| {
            let snap = h.dt_snapshot();
            snap.grid[0][late_i] == "from-publisher"
        },
        "late Netidx source to subscribe and deliver",
    )
    .await?;
    assert_eq!(h.dt().dt_subscribed_rows("late").len(), 1);
    assert_eq!(h.dt().dt_subscription_count(), 2);
    Ok(())
}

/// A table whose one column `k` holds the stored values `vals` per row.
fn stored_column_table(vals: &[(&str, &str)]) -> CompactString {
    let mut rows: LPooled<String> = LPooled::take();
    let mut entries: LPooled<String> = LPooled::take();
    for (i, (row, value)) in vals.iter().enumerate() {
        if i > 0 {
            rows.push_str(", ");
            entries.push_str(", ");
        }
        write!(rows, "\"{row}\"").unwrap();
        write!(entries, "\"{row}\" => \"{value}\"").unwrap();
    }
    format_compact!(
        r#"{{ rows: [{rows}], columns: [text_column(#name: "k", #source: &{{{entries}}})] }}"#
    )
}

/// Sorting is a total order whatever the cells hold: numbers before text,
/// text by its bytes. More than 20 rows, where a
/// comparator that is not a total order makes the sort panic.
#[tokio::test(flavor = "current_thread")]
async fn sort_is_a_total_order() -> Result<()> {
    let mut vals: Vec<(String, String)> = vec![
        ("r0".into(), "NaN".into()),
        ("r1".into(), "5 KB".into()),
        ("r2".into(), "10.0.1".into()),
    ];
    vals.extend((3..30).map(|i| (format!("r{i}"), format!("{}", (i * 37) % 101))));
    let pairs: Vec<(&str, &str)> =
        vals.iter().map(|(r, v)| (r.as_str(), v.as_str())).collect();
    let code = format!(
        r#"

let tbl = {};
let result = data_table(
    #sort_by: &[{{ column: "k", direction: `Ascending }}],
    #table: &tbl
)
"#,
        stored_column_table(&pairs)
    );
    let h = dt(&code).await?;
    let mut numbers: Vec<(f64, &str)> =
        vals[3..].iter().map(|(r, v)| (v.parse::<f64>().unwrap(), r.as_str())).collect();
    numbers.sort_by(|a, b| a.0.total_cmp(&b.0));
    let mut expected: Vec<_> = numbers.iter().map(|(_, r)| *r).collect();
    expected.extend(["r2", "r1", "r0"]);
    assert_eq!(h.dt_snapshot().row_basenames, expected);
    Ok(())
}

/// An empty `sort_by` shows the table's own row order again.
#[tokio::test(flavor = "current_thread")]
async fn empty_sort_by_restores_table_order() -> Result<()> {
    let code = format!(
        r#"

let sort_by: Array<SortBy> = [{{ column: "k", direction: `Descending }}];
let tbl = {};
let result = data_table(#sort_by: &sort_by, #table: &tbl)
"#,
        stored_column_table(&[("r0", "b"), ("r1", "c"), ("r2", "a")])
    );
    let mut h = dt(&code).await?;
    assert_eq!(h.dt_snapshot().row_basenames, ["r1", "r0", "r2"]);
    h.set_var("test::sort_by", Value::Array(ValArray::from_iter([])))?;
    h.wait_until(
        |h| h.dt_snapshot().row_basenames == ["r0", "r1", "r2"],
        "the table's order",
    )
    .await
}

/// A sort column with a stored source sorts by the stored values and
/// subscribes nothing, though netidx has values at its paths.
#[tokio::test(flavor = "current_thread")]
async fn stored_sort_column_subscribes_nothing() -> Result<()> {
    let p = "/local/dt_stored_sort";
    let code = format!(
        r#"

sys::net::publish("{p}/r0/k", "raw0");
sys::net::publish("{p}/r1/k", "raw1");
sys::net::publish("{p}/r2/k", "raw2");
let tbl = {{ rows: ["{p}/r0", "{p}/r1", "{p}/r2"], columns: [
        text_column(#name: "k", #source: &{{"r0" => "c", "r1" => "a", "r2" => "b"}})
    ] }};
let result = data_table(
    #sort_by: &[{{ column: "k", direction: `Ascending }}],
    #table: &tbl
)
"#
    );
    let mut h = dt(&code).await?;
    h.drain().await?;
    h.before_view();
    let snap = h.dt_snapshot();
    assert_eq!(snap.row_basenames, ["r1", "r2", "r0"]);
    assert_eq!(snap.grid, [["a"], ["b"], ["c"]]);
    assert_eq!(h.dt().dt_subscription_count(), 0);
    Ok(())
}

/// A table update reconciles: the subscriptions of rows and columns that
/// stay are kept, those gone are dropped, a new column's source and
/// on_edit compile, and a swapped on_edit is the one called.
#[tokio::test(flavor = "multi_thread")]
async fn table_update_reconciles() -> Result<()> {
    let p = "/local/dt_upd";
    let col1 =
        |e: &str| format!(r#"text_column(#name: "c1", #source: &"x", #on_edit: {e})"#);
    let code = format!(
        r#"

let mut got1: Any = null;
let mut got2: Any = null;
let e1 = |#path: string, #value: Any| got1 <- value;
let e2 = |#path: string, #value: Any| got2 <- value;
let phase = 0;
let tbl = select phase {{
    0 => {{ rows: ["{p}/r0", "{p}/r1", "{p}/r2"], columns: ["c0"] }},
    1 => {{ rows: ["{p}/r0", "{p}/r1", "{p}/r2", "{p}/r3"], columns: ["c0", {c1a}] }},
    _ => {{ rows: ["{p}/r0", "{p}/r1"], columns: ["c0", {c1b}] }}
}};
let result = data_table(#table: &tbl)
"#,
        c1a = col1("e1"),
        c1b = col1("e2"),
    );
    let mut h = dt(&code).await?;
    let _ = h.watch("test::got1").await?;
    let _ = h.watch("test::got2").await?;
    assert_eq!(h.dt().dt_subscription_count(), 3);
    h.set_var("test::phase", Value::I64(1))?;
    h.wait_until(|h| h.dt_snapshot().row_basenames.len() == 4, "the fourth row").await?;
    assert_eq!(h.dt().dt_subscription_count(), 4, "c1 is stored: c0 of four rows");
    h.dt_mut().handle_cell_edit(0, "c1".into());
    h.dt_mut().handle_cell_edit_input("v1".into());
    h.dt_mut().handle_cell_edit_submit();
    h.wait_until(
        |h| h.get_watched("test::got1") == Some(&Value::String("v1".into())),
        "e1's commit",
    )
    .await?;
    h.set_var("test::phase", Value::I64(2))?;
    h.wait_until(|h| h.dt_snapshot().row_basenames.len() == 2, "two rows").await?;
    assert_eq!(h.dt().dt_subscription_count(), 2, "the removed rows' subscriptions drop");
    h.dt_mut().handle_cell_edit(0, "c1".into());
    h.dt_mut().handle_cell_edit_input("v2".into());
    h.dt_mut().handle_cell_edit_submit();
    h.wait_until(
        |h| h.get_watched("test::got2") == Some(&Value::String("v2".into())),
        "e2's commit",
    )
    .await?;
    assert_eq!(h.get_watched("test::got1"), Some(&Value::String("v1".into())));
    Ok(())
}

/// A table update keeps the view where it was and an open edit open while
/// its cell exists.
#[tokio::test(flavor = "multi_thread")]
async fn table_update_keeps_view_and_edit() -> Result<()> {
    let code = format!(
        r#"

let e = |#path: string, #value: Any| null;
let col = text_column(#name: "c0", #source: &"x", #on_edit: e);
let phase = 0;
let tbl = select phase {{
    0 => {{ rows: [{r100}], columns: [col] }},
    _ => {{ rows: [{r101}], columns: [col] }}
}};
let result = data_table(#table: &tbl)
"#,
        r100 = rows("", 100),
        r101 = rows("", 101),
    );
    let mut h = dt(&code).await?;
    h.dt_mut().handle_scroll(0.0, 220.0, 400.0, 300.0);
    assert_eq!(h.dt().dt_first_cell().0, 10);
    h.dt_mut().handle_cell_edit(12, "c0".into());
    h.set_var("test::phase", Value::I64(1))?;
    h.wait_until(|h| h.dt_snapshot().row_basenames.len() == 101, "the new row").await?;
    assert_eq!(h.dt().dt_first_cell().0, 10);
    assert_eq!(h.dt().dt_editing(), Some(("r12".into(), "c0".into())));
    Ok(())
}

/// Keyboard navigation moves the scroll overlay with the view, so the next
/// wheel notch scrolls on from where the keys left it.
#[tokio::test(flavor = "current_thread")]
async fn keyboard_scroll_moves_the_overlay() -> Result<()> {
    use iced_core::keyboard::key::Named;
    let rows = rows("", 100);
    let code = format!(
        r#"

let mut sel: Array<string> = [];
let tbl = {{ rows: [{rows}], columns: ["c0"] }};
let result = data_table(
    #selection: &sel,
    #on_select: |#path: string| sel <- [path],
    #table: &tbl
)
"#
    );
    let mut h =
        GuiTestHarness::with_viewport(&table_code(&code), Size::new(400.0, 300.0))
            .await?;
    h.layout();
    let b = h.dt().dt_cell_bounds(0, "c0").expect("c0 visible");
    h.live(&left_click(Point::new(b.x + 10.0, b.y + 10.0))).await?;
    for _ in 0..40 {
        h.live(&[named_key(Named::ArrowDown)]).await?;
        h.drain().await?;
    }
    let (keyed, _) = h.dt().dt_first_cell();
    assert!(keyed > 20, "the keys scrolled the view: first row {keyed}");
    h.live(&[Event::Mouse(mouse::Event::WheelScrolled {
        delta: mouse::ScrollDelta::Lines { x: 0.0, y: -1.0 },
    })])
    .await?;
    let (wheeled, _) = h.dt().dt_first_cell();
    assert!(wheeled > keyed, "a notch down from row {keyed} went to row {wheeled}");
    Ok(())
}

/// A resize drag ends at a left release anywhere, outside the window
/// included, and a later hover resizes nothing.
#[tokio::test(flavor = "current_thread")]
async fn resize_ends_on_a_release_outside() -> Result<()> {
    let code = r#"

let tbl = { rows: ["r0"], columns: ["c0", "c1"] };
let result = data_table(#table: &tbl)
"#;
    let mut h =
        GuiTestHarness::with_viewport(&table_code(code), Size::new(600.0, 200.0)).await?;
    h.layout();
    let b = h.dt().dt_cell_bounds(0, "c0").expect("c0 visible");
    let handle = Point::new(b.x + b.width - 7.5, 14.0);
    h.drag_live(handle, Point::new(-50.0, 14.0), 4).await?;
    assert!(!h.dt().dt_is_resizing());
    let w = h.dt().dt_user_width("c0");
    assert_eq!(w, Some(80.0), "the drag left c0 at its minimum width");
    h.live(&[
        Event::Mouse(mouse::Event::CursorMoved { position: Point::new(100.0, 100.0) }),
        Event::Mouse(mouse::Event::CursorMoved { position: Point::new(300.0, 100.0) }),
    ])
    .await?;
    assert_eq!(h.dt().dt_user_width("c0"), w);
    Ok(())
}

/// Sparkline histories follow the table: a removed row's goes, points
/// older than the window age out at a frame, and a column's fallback
/// feeds only a row that never subscribes.
#[tokio::test(flavor = "multi_thread")]
async fn sparkline_histories_follow_the_table() -> Result<()> {
    let p = "/local/dt_spark_prune";
    let code = format!(
        r#"

sys::net::publish("{p}/live/load", 1.0);
let col = {{ name: "load",
    typ: `Sparkline({{ history_seconds: 60.0, min: null, max: null }}),
    display_name: null, source: &`Netidx("5.0"), on_resize: &null, width: &null }};
let phase = 0;
let tbl = select phase {{
    0 => {{ rows: ["{p}/live", "virtual"], columns: [col] }},
    _ => {{ rows: ["{p}/live"], columns: [col] }}
}};
let result = data_table(#table: &tbl)
"#
    );
    let mut h =
        GuiTestHarness::with_viewport(&table_code(&code), Size::new(400.0, 200.0))
            .await?;
    h.wait_until(
        |h| h.dt().dt_sparkline_values("live", "load").unwrap_or_default().contains(&1.0),
        "the live value",
    )
    .await?;
    assert_eq!(h.dt().dt_sparkline_count(), 2);
    h.set_var("test::phase", Value::I64(1))?;
    h.wait_until(|h| h.dt_snapshot().row_basenames.len() == 1, "one row").await?;
    assert_eq!(h.dt().dt_sparkline_count(), 1, "the removed row's history goes");
    let live = h.dt().dt_sparkline_values("live", "load").unwrap_or_default();
    assert!(!live.contains(&5.0), "no fallback in a live row: {live:?}");
    h.dt().dt_push_sparkline("live", "load", std::time::Instant::now(), 2.0);
    assert_eq!(h.dt().dt_sparkline_len("live", "load"), Some(2));
    let old = std::time::Instant::now() - std::time::Duration::from_secs(120);
    h.dt().dt_restamp_sparklines(old);
    h.layout();
    assert_eq!(h.dt().dt_sparkline_values("live", "load"), Some(vec![2.0]));
    Ok(())
}

/// A column named "name" is a column like any other: a click on it
/// selects the cell and does not activate the row.
#[tokio::test(flavor = "current_thread")]
async fn a_column_named_name_is_not_the_row_name() -> Result<()> {
    let code = r#"

let mut sel = "";
let mut act = "";
let tbl = { rows: ["r0"], columns: ["name"] };
let result = data_table(
    #show_row_name: &false,
    #on_select: |#path: string| sel <- path,
    #on_activate: |#path: string| act <- path,
    #table: &tbl
)
"#;
    let mut h = dt(code).await?;
    let _ = h.watch("test::sel").await?;
    let _ = h.watch("test::act").await?;
    h.dt_mut().handle_cell_click(0, "name".into());
    h.drain().await?;
    assert_eq!(h.get_watched("test::sel"), Some(&Value::String("r0/name".into())));
    assert_eq!(h.get_watched("test::act"), Some(&Value::String("".into())));
    Ok(())
}

/// A selection scrolls to its own row, matched exactly, and not at all
/// when a selected cell is already on screen.
#[tokio::test(flavor = "current_thread")]
async fn selection_scrolls_to_its_exact_row() -> Result<()> {
    let rows: Vec<String> = (0..60)
        .map(|i| match i {
            0 => "\"/l/t/a\"".into(),
            50 => "\"/l/t/a/b\"".into(),
            i => format!("\"/l/t/x{i}\""),
        })
        .collect();
    let code = format!(
        r#"

let sel: Array<string> = [];
let tbl = {{ rows: [{}], columns: ["c0"] }};
let result = data_table(#selection: &sel, #table: &tbl)
"#,
        rows.join(", ")
    );
    let mut h = dt(&code).await?;
    let sel = |paths: &[&str]| {
        Value::Array(ValArray::from_iter(
            paths.iter().map(|p| Value::String((*p).into())),
        ))
    };
    h.set_var("test::sel", sel(&["/l/t/a/b/c0"]))?;
    h.wait_until(|h| h.dt().dt_first_cell().0 == 21, "the scroll to /l/t/a/b").await?;
    for k in 1..9 {
        let other = format!("/l/t/x{k}/c0");
        h.set_var("test::sel", sel(&[&other, "/l/t/a/b/c0"]))?;
        h.drain().await?;
        let first = h.dt().dt_first_cell().0;
        assert_eq!(first, 21, "a visible selected cell keeps the view (with {other})");
    }
    Ok(())
}

/// Decimation keeps a one-sample spike or dip wherever it falls in its
/// run.
#[test]
fn sparkline_decimation_keeps_spikes() {
    use crate::widgets::data_table::decimate_sparkline;
    use std::{
        collections::VecDeque,
        time::{Duration, Instant},
    };
    let base = Instant::now();
    for spike in [100.0, -100.0] {
        for at in 0..8 {
            let mut h: VecDeque<(Instant, f64)> = (0..64)
                .map(|i| {
                    (
                        base + Duration::from_millis(i),
                        if i == 20 + at { spike } else { 1.0 },
                    )
                })
                .collect();
            decimate_sparkline(&mut h);
            decimate_sparkline(&mut h);
            assert!(h.iter().any(|(_, v)| *v == spike), "{spike} at {} lost", 20 + at);
        }
    }
}

/// Keys the table does not use go on to an enclosing keyboard area, and
/// Space, typing and Enter edit a cell through its focused editor.
#[tokio::test(flavor = "current_thread")]
async fn table_keys_and_the_cell_editor() -> Result<()> {
    use iced_core::keyboard::key::Named;
    let code = r#"
  use gui::keyboard_area::{KeyEvent, keyboard_area};
let mut key = "";
let mut got: Any = null;
let mut sel: Array<string> = [];
let edit = |#path: string, #value: Any| got <- value;
let tbl = { rows: ["r0"], columns: [
        text_column(#name: "c0", #source: &`Netidx(null), #on_edit: edit)
    ] };
let result = keyboard_area(
    #on_key_press: |e: KeyEvent| key <- e.key,
    &data_table(
        #selection: &sel,
        #on_select: |#path: string| sel <- [path],
        #table: &tbl
    )
)
"#;
    let mut h =
        GuiTestHarness::with_viewport(&table_code(code), Size::new(400.0, 200.0)).await?;
    let _ = h.watch("test::key").await?;
    let _ = h.watch("test::got").await?;
    let _ = h.process_events(&[]);
    h.live(&left_click(Point::new(150.0, 38.0))).await?;
    h.drain().await?;
    h.live(&[char_key("d")]).await?;
    h.drain().await?;
    assert_eq!(h.get_watched("test::key"), Some(&Value::String("d".into())));
    h.live(&[named_key(Named::Space)]).await?;
    h.live(&[char_key("4"), char_key("2"), named_key(Named::Enter)]).await?;
    h.drain().await?;
    assert_eq!(h.get_watched("test::got"), Some(&Value::I64(42)));
    Ok(())
}

/// Scrolling right onto a wide column draws it whole, and narrow columns
/// past `MIN_COL_WIDTH`'s guess all draw.
#[tokio::test(flavor = "current_thread")]
async fn columns_draw_by_their_widths() -> Result<()> {
    let col = |n: usize, w: f64| {
        format!(r#"text_column(#name: "c{n}", #source: &"x", #width: &{w:.1})"#)
    };
    let wide: Vec<String> =
        (0..11).map(|n| col(n, if n >= 9 { 300.0 } else { 80.0 })).collect();
    let code = format!(
        r#"

let sel = ["r0/c9"];
let tbl = {{ rows: ["r0"], columns: [{}] }};
let result = data_table(#selection: &sel, #table: &tbl)
"#,
        wide.join(", ")
    );
    let mut h =
        GuiTestHarness::with_viewport(&table_code(&code), Size::new(800.0, 200.0))
            .await?;
    h.layout();
    h.dt_mut().handle_table_key(&crate::widgets::TableKeyAction::Right);
    h.layout();
    let b = h.dt().dt_cell_bounds(0, "c10").expect("c10 drawn");
    assert!(b.x + b.width <= 800.0, "c10 at {}..{}", b.x, b.x + b.width);
    let narrow: Vec<String> = (0..10).map(|n| col(n, 40.0)).collect();
    let code = format!(
        r#"

let tbl = {{ rows: ["r0"], columns: [{}] }};
let result = data_table(#show_row_name: &false, #table: &tbl)
"#,
        narrow.join(", ")
    );
    let mut h =
        GuiTestHarness::with_viewport(&table_code(&code), Size::new(800.0, 200.0))
            .await?;
    h.layout();
    assert_eq!(h.dt().dt_ref_width("c0"), Some(80.0), "widths below minimum clamp");
    assert!(h.dt().dt_cell_bounds(0, "c9").is_some(), "ten 80 px columns fit in 800 px");
    Ok(())
}

/// A history window too long for `Instant` keeps every point.
#[tokio::test(flavor = "current_thread")]
async fn a_huge_sparkline_window_keeps_everything() -> Result<()> {
    let code = r#"

let tbl = { rows: ["r0"], columns: [
        { name: "load", typ: `Sparkline({ history_seconds: 1e19, min: null, max: null }),
            display_name: null, source: &"2.0", on_resize: &null, width: &null }
    ] };
let result = data_table(#table: &tbl)
"#;
    let h = dt(code).await?;
    h.dt().dt_push_sparkline("r0", "load", std::time::Instant::now(), 3.0);
    assert_eq!(h.dt().dt_sparkline_values("r0", "load"), Some(vec![2.0, 3.0]));
    Ok(())
}

/// A column with a width ref takes its width from the program: a drag
/// asks `on_resize`, and what the program writes is what shows.
#[tokio::test(flavor = "current_thread")]
async fn a_width_ref_wins_over_a_drag() -> Result<()> {
    let code = r#"

let mut w = 100.0;
let clamp = |x: f64| w <- select x > 150.0 { true => 150.0, false => x };
let tbl = { rows: ["r0"], columns: [
        text_column(#name: "c0", #source: &"x", #width: &w, #on_resize: clamp)
    ] };
let result = data_table(#table: &tbl)
"#;
    let mut h = dt(code).await?;
    h.dt_mut().handle_column_resize_start(literal!("c0"));
    assert!(h.dt_mut().handle_mouse_move_resize(100.0).is_none());
    let (cb, nw) = h.dt_mut().handle_mouse_move_resize(400.0).expect("on_resize");
    h.dt_mut().handle_column_resize_end();
    h.call_callback(cb, ValArray::from_iter([Value::F64(nw)])).await?;
    h.wait_until(|h| h.dt().dt_ref_width("c0") == Some(150.0), "the clamped width")
        .await?;
    assert_eq!(h.dt().dt_user_width("c0"), None);
    h.set_var("test::w", Value::F64(90.0))?;
    h.wait_until(|h| h.dt().dt_ref_width("c0") == Some(90.0), "the reset").await
}

/// A pinned column's resize handle comes and goes with its `on_resize`,
/// so a change of that callback's presence redraws, and only that.
#[tokio::test(flavor = "multi_thread")]
async fn an_on_resize_change_redraws() -> Result<()> {
    let code = r#"

let w = 100.0;
let resize = |x: f64| null;
let on_w: [fn(width: f64) -> Any, null] = null;
let tbl = { rows: ["r0"], columns: [
        text_column(#name: "c0", #source: &"x", #width: &w, #on_resize: on_w)
    ] };
let result = data_table(#table: &tbl)
"#;
    let mut h = dt(code).await?;
    let resize = h.watch("test::resize").await?;
    let id = h.dt().dt_on_resize_ref("c0").expect("an on_resize ref");
    let rt = h.rt_handle.clone();
    for (v, redraws) in [(resize, true), (Value::Null, true), (Value::Null, false)] {
        let changed = update_widget(&mut h.root, &h.f.gx, &rt, id, &v)?;
        assert_eq!(changed, redraws, "on_resize <- {v}");
    }
    Ok(())
}

/// Truncation ends on a character boundary at every width.
#[test]
fn truncation_respects_characters() {
    use crate::widgets::data_table::truncate_to_width;
    for text in
        ["Zürich-Österreich", "東京都新宿区西新宿二丁目八番一号", "αβγδεζηθικλμνξοπρ"]
    {
        for w in 20..320 {
            let t = truncate_to_width(text, w as f32);
            if let Some(prefix) = t.strip_suffix("...") {
                assert!(text.starts_with(prefix), "{text:?} at {w}: {t:?}");
            } else {
                assert!(t.is_empty() || t == text, "{text:?} at {w}: {t:?}");
            }
        }
    }
}

/// A Value-mode cell is its row's path, for `on_select` as for
/// `on_update`.
#[tokio::test(flavor = "current_thread")]
async fn a_value_cell_selects_its_row_path() -> Result<()> {
    let code = r#"

let mut sel = "";
let tbl = { rows: ["r0"], columns: [] };
let result = data_table(#on_select: |#path: string| sel <- path, #table: &tbl)
"#;
    let mut h = dt(code).await?;
    let _ = h.watch("test::sel").await?;
    assert!(h.dt_snapshot().is_value_mode);
    h.dt_mut().handle_cell_click(0, crate::widgets::data_table::VALUE_COL_KEY);
    h.drain().await?;
    assert_eq!(h.get_watched("test::sel"), Some(&Value::String("r0".into())));
    Ok(())
}

/// A data table inside a table cell gets its frame's work: a live sort
/// value re-sorts it.
#[tokio::test(flavor = "current_thread")]
async fn a_data_table_in_a_table_cell_sorts_live() -> Result<()> {
    let p = "/local/dt_in_table";
    let code = format!(
        r#"
  use gui::table::{{table, table_column}};
use gui::text::text;
let v0 = f64:30.0;
let v1 = f64:10.0;
sys::net::publish("{p}/r0/cpu", v0);
sys::net::publish("{p}/r1/cpu", v1);
let tbl = {{ rows: ["{p}/r0", "{p}/r1"], columns: ["cpu"] }};
let dt = data_table(
    #sort_by: &[{{ column: "cpu", direction: `Ascending }}],
    #table: &tbl
);
let result = table(&[table_column(&text(&"t"))], &[[dt]])
"#
    );
    let mut h = GuiTestHarness::new(&table_code(&code)).await?;
    fn order(w: &mut crate::widgets::GuiW) -> Option<Vec<String>> {
        if let Some(s) = w.data_table_snapshot() {
            return Some(s.row_basenames);
        }
        let mut found = None;
        w.for_each_child_mut(&mut |c| {
            if found.is_none() {
                found = order(c)
            }
        });
        found
    }
    let wait = |want: [&'static str; 2]| {
        move |h: &mut GuiTestHarness| {
            h.before_view();
            order(&mut h.root.w).is_some_and(|o| o == want)
        }
    };
    h.wait_until(wait(["r1", "r0"]), "first sort").await?;
    h.set_var("test::v1", Value::F64(100.0))?;
    h.wait_until(wait(["r0", "r1"]), "re-sort").await
}

#[tokio::test(flavor = "current_thread")]
async fn table_updates_preserve_surviving_column_widths() -> Result<()> {
    let mut h = dt(r#"
        let mut tbl = { rows: ["r0"], columns: ["a", "b", "c", "d", "e", "f", "gone"] };
        let change = |t: Any| tbl <- t ~ { rows: ["r1"], columns: ["a", "b", "c", "d", "e", "f"] };
        let result = data_table(#show_row_name: &false, #table: &tbl)
    "#).await?;
    for col in ["a", "b", "c", "d", "e", "f", "gone"] {
        h.dt().dt_set_cached_width(col, 200.0);
    }
    assert_eq!(h.dt().col_at_offset_for_test(800.0), 4);
    let change = h.compile_named_callable("test::change").await?;
    h.call_callback(change, ValArray::from_iter([Value::Null])).await?;
    assert_eq!(h.dt().col_at_offset_for_test(800.0), 4);
    assert_eq!(h.dt().dt_set_cached_width("gone", 200.0), None);
    Ok(())
}

#[tokio::test(flavor = "current_thread")]
async fn changed_stored_sort_sources_reorder_rows() -> Result<()> {
    for source in ["m", "`Netidx(m)"] {
        let code = format_compact!(
            r#"
            let mut m = {{"r0" => 3, "r1" => 1, "r2" => 2}};
            let change = |t: Any| m <- t ~ {{"r0" => 0, "r1" => 1, "r2" => 2}};
            let tbl = {{ rows: ["r0", "r1", "r2"], columns: [text_column(#name: "score", #source: &{source})] }};
            let result = data_table(#sort_by: &[{{column: "score", direction: `Ascending}}], #table: &tbl)
        "#
        );
        let mut h = dt(&code).await?;
        assert_eq!(h.dt_snapshot().row_basenames, ["r1", "r2", "r0"]);
        let change = h.compile_named_callable("test::change").await?;
        h.call_callback(change, ValArray::from_iter([Value::Null])).await?;
        let snap = h.dt_snapshot();
        assert_eq!(snap.row_basenames, ["r0", "r1", "r2"]);
        assert_eq!(snap.grid, [["0"], ["1"], ["2"]]);
    }
    Ok(())
}

#[tokio::test(flavor = "current_thread")]
async fn switching_a_live_column_to_sparkline_records_updates() -> Result<()> {
    let mut h = dt(r#"
        use gui::data_table::ColumnType;
        let mut typ: ColumnType = `Text({on_edit: null});
        let change = |t: Any| typ <- t ~ `Sparkline({history_seconds: 60.0, min: null, max: null});
        let c = 0;
        sys::net::publish("/local/dt_review06/r0/load", c);
        let tbl = {rows: ["/local/dt_review06/r0"], columns: [{name: "load", typ: typ, display_name: null, source: &`Netidx(null), width: &null, on_resize: &null}]};
        let result = data_table(#table: &tbl)
    "#).await?;
    h.wait_until(|h| h.dt_snapshot().grid[0][0] == "0", "initial live value").await?;
    let change = h.compile_named_callable("test::change").await?;
    h.call_callback(change, ValArray::from_iter([Value::Null])).await?;
    for v in [1, 2] {
        h.set_var("test::c", Value::I64(v))?;
        h.wait_until(
            |h| {
                h.dt()
                    .dt_sparkline_values("r0", "load")
                    .is_some_and(|vs| vs.last() == Some(&(v as f64)))
            },
            "sparkline point after type change",
        )
        .await?;
    }
    assert!(h.dt().dt_sparkline_values("r0", "load").unwrap().ends_with(&[1.0, 2.0]));
    Ok(())
}

/// A live column whose type flips keeps its cell's subscription, so each
/// type shows the value it holds: one made again for its path while the
/// dropped one's subscribe is in flight hears nothing under its own id
/// (UPSTREAM.md).
#[tokio::test(flavor = "current_thread")]
async fn a_live_column_flipping_types_keeps_its_subscription() -> Result<()> {
    let mut h = dt(r#"
        use gui::data_table::ColumnType;
        let mut typ: ColumnType = `Text({on_edit: null});
        let spark = |t: Any| typ <- t ~ `Sparkline({history_seconds: 60.0, min: null, max: null});
        let text = |t: Any| typ <- t ~ `Text({on_edit: null});
        let c = 0;
        sys::net::publish("/local/dt_flip/r0/load", c);
        let tbl = {rows: ["/local/dt_flip/r0"], columns: [{name: "load", typ: typ, display_name: null, source: &`Netidx(null), width: &null, on_resize: &null}]};
        let result = data_table(#table: &tbl)
    "#).await?;
    h.wait_until(|h| h.dt_snapshot().grid[0][0] == "0", "initial live value").await?;
    let sub = h.dt().dt_cell_subscription("r0", "load");
    let spark = h.compile_named_callable("test::spark").await?;
    let text = h.compile_named_callable("test::text").await?;
    for k in 1..=10i64 {
        let to_spark = k % 2 == 1;
        let flip = if to_spark { spark } else { text };
        h.call_callback(flip, ValArray::from_iter([Value::Null])).await?;
        h.set_var("test::c", Value::I64(k))?;
        h.wait_until(
            |h| match to_spark {
                true => h
                    .dt()
                    .dt_sparkline_values("r0", "load")
                    .is_some_and(|vs| vs.last() == Some(&(k as f64))),
                false => h.dt_snapshot().grid[0][0] == format!("{k}"),
            },
            "the flipped column's value",
        )
        .await?;
        assert_eq!(h.dt().dt_cell_subscription("r0", "load"), sub, "flip {k}");
    }
    Ok(())
}

#[tokio::test(flavor = "current_thread")]
async fn only_declared_column_headers_call_the_program() -> Result<()> {
    for (columns, clickable) in [(r#"["value"]"#, true), ("[]", false)] {
        let code = table_code(&format_compact!(
            r#"
            let tbl = {{rows: ["r0"], columns: {columns}}};
            let result = data_table(#show_row_name: &false, #on_header_click: |#column: string| null, #table: &tbl)
        "#
        ));
        let mut h =
            GuiTestHarness::with_viewport(&code, iced_core::Size::new(300.0, 100.0))
                .await?;
        h.drain().await?;
        let msgs = h.click(iced_core::Point::new(10.0, 14.0));
        if clickable {
            expect_call_with_args(&msgs, |args| {
                args.first() == Some(&Value::from("value"))
            });
        } else {
            assert!(!msgs.iter().any(|m| matches!(m, Message::Call(..))));
        }
    }
    Ok(())
}

#[tokio::test(flavor = "current_thread")]
async fn space_on_toggle_keeps_table_navigation() -> Result<()> {
    use iced_core::keyboard::key::Named;
    let code = table_code(
        r#"
        use gui::data_table::toggle_column;
        let mut sel = ["r0/on"];
        let tbl = {rows: ["r0", "r1"], columns: [toggle_column(#name: "on", #source: &"false", #on_edit: |#path: string, #value: bool| null)]};
        let result = data_table(#show_row_name: &false, #selection: &sel, #on_select: |#path: string| sel <- [path], #table: &tbl)
    "#,
    );
    let mut h = GuiTestHarness::with_viewport(&code, Size::new(300.0, 150.0)).await?;
    h.drain().await?;
    h.live(&left_click(Point::new(10.0, 14.0))).await?;
    h.live(&[named_key(Named::Space)]).await?;
    assert_eq!(h.dt().dt_editing(), None);
    h.live(&[named_key(Named::ArrowDown)]).await?;
    assert_eq!(h.dt_snapshot().selection, ["r1/on"]);
    Ok(())
}

#[tokio::test(flavor = "current_thread")]
async fn clicking_another_cell_cancels_text_edit() -> Result<()> {
    use iced_core::keyboard::key::Named;
    let code = table_code(
        r#"
        let mut sel = ["r0/a"];
        let edit = |#path: string, #value: Any| null;
        let tbl = {rows: ["r0", "r1"], columns: [text_column(#name: "a", #source: &"a", #on_edit: edit), text_column(#name: "b", #source: &"b", #on_edit: edit)]};
        let result = data_table(#show_row_name: &false, #selection: &sel, #on_select: |#path: string| sel <- [path], #table: &tbl)
    "#,
    );
    let mut h = GuiTestHarness::with_viewport(&code, Size::new(400.0, 150.0)).await?;
    h.drain().await?;
    h.live(&left_click(Point::new(10.0, 14.0))).await?;
    h.live(&[named_key(Named::Space)]).await?;
    assert_eq!(h.dt().dt_editing(), Some(("r0".into(), "a".into())));
    h.layout();
    let target = h.dt().dt_cell_bounds(0, "b").unwrap().center();
    h.live(&left_click(target)).await?;
    assert_eq!(h.dt().dt_editing(), None);
    h.live(&[named_key(Named::ArrowDown)]).await?;
    assert_eq!(h.dt_snapshot().selection, ["r1/b"]);
    Ok(())
}

#[tokio::test(flavor = "current_thread")]
async fn multiple_selections_use_program_order() -> Result<()> {
    let rows = rows("", 100);
    let code = format_compact!(
        r#"
let mut sel: Array<string> = [];
let tbl = {{ rows: [{rows}], columns: [text_column(#name: "c", #source: &"x")] }};
let result = data_table(#table: &tbl, #selection: &sel,
    #on_select: |#path: string| sel <- [path])
"#
    );
    let mut h = dt(&code).await?;
    h.set_var(
        "test::sel",
        Value::Array(ValArray::from_iter([Value::from("r90/c"), Value::from("r70/c")])),
    )?;
    h.wait_until(|h| h.dt().dt_first_cell().0 == 61, "first selection in view").await?;
    h.dt_mut().handle_table_key(&TableKeyAction::Down);
    h.wait_until(
        |h| h.dt_snapshot().selection == ["r91/c"],
        "navigation from first selection",
    )
    .await?;
    Ok(())
}

#[tokio::test(flavor = "current_thread")]
async fn visible_grid_contains_only_drawn_columns() -> Result<()> {
    let columns: LPooled<Vec<CompactString>> = (0..100)
        .map(|i| {
            format_compact!(
                "text_column(#name: \"c{i}\", #source: &\"v{i}\", #width: &100.0)"
            )
        })
        .collect();
    let mut h = dt(&format_compact!(
        "let tbl = {{ rows: [\"r0\", \"r1\"], columns: [{}] }}; let result = data_table(#show_row_name: &false, #table: &tbl)", columns.join(", ")
    )).await?;
    h.dt_mut().handle_scroll(700.0, 0.0, 200.0, 300.0);
    let grid = h.dt().dt_visible_grid();
    assert_eq!(grid.len(), 2);
    for row in grid.iter() {
        assert_eq!(row.as_slice(), [literal!("v7"), literal!("v8")]);
    }
    Ok(())
}

#[tokio::test(flavor = "current_thread")]
async fn horizontal_subscription_window_follows_scroll_and_resize() -> Result<()> {
    let mut code: LPooled<String> = LPooled::take();
    code.push_str("let tbl = { rows: [\"/local/window/r\"], columns: [");
    for i in 0..500 {
        if i > 0 {
            code.push(',');
        }
        write!(code, "text_column(#width: &100.0, #name: \"c{i}\")")?;
    }
    code.push_str("] }; let result = data_table(#show_row_name: &false, #table: &tbl)");
    let mut h = GuiTestHarness::new(&table_code(&code)).await?;
    h.dt_mut().handle_scroll(0.0, 0.0, 300.0, 200.0);
    assert_eq!(h.dt().dt_subscription_count(), 5);
    assert_eq!(h.dt().dt_subscribed_rows("c0"), [Some(0)]);
    assert!(h.dt().dt_subscribed_rows("c250").is_empty());
    h.dt_mut().handle_scroll(25000.0, 0.0, 300.0, 200.0);
    assert_eq!(h.dt().dt_subscription_count(), 7);
    assert!(h.dt().dt_subscribed_rows("c0").is_empty());
    assert_eq!(h.dt().dt_subscribed_rows("c250"), [Some(0)]);
    h.dt_mut().handle_scroll(25000.0, 0.0, 500.0, 200.0);
    assert_eq!(h.dt().dt_subscription_count(), 9);
    Ok(())
}

/// Pressing Right from the row-name column lands on the first data column
/// whether the table has one data column or several.
#[tokio::test(flavor = "current_thread")]
async fn arrow_right_from_row_name_lands_on_first_data_column() -> Result<()> {
    let code_two = r#"
let mut sel = ["r0"];
let tbl = { rows: ["r0", "r1"], columns: ["c0", "c1"] };
let result = data_table(
    #selection: &sel,
    #on_select: |#path: string| sel <- [path],
    #table: &tbl
)
"#;
    let mut h = dt(code_two).await?;
    h.dt_mut().handle_table_key(&TableKeyAction::Right);
    h.drain().await?;
    assert_eq!(h.dt_snapshot().selection, ["r0/c0"]);

    let code_one = r#"
let mut sel = ["r0"];
let tbl = { rows: ["r0", "r1"], columns: ["c0"] };
let result = data_table(
    #selection: &sel,
    #on_select: |#path: string| sel <- [path],
    #table: &tbl
)
"#;
    let mut h = dt(code_one).await?;
    h.dt_mut().handle_table_key(&TableKeyAction::Right);
    h.drain().await?;
    assert_eq!(h.dt_snapshot().selection, ["r0/c0"]);
    Ok(())
}

/// An unchanged selection redelivered by a place reference leaves the scroll
/// position alone.
#[tokio::test(flavor = "current_thread")]
async fn unchanged_selection_redelivery_preserves_scroll() -> Result<()> {
    let rows = rows("", 100);
    let code = format!(
        r#"
let tick = 0;
let mut app = {{ sel: ["r0/c0"], other: 0 }};
app <- tick ~ {{ sel: app.sel, other: tick }};
let tbl = {{ rows: [{rows}], columns: ["c0"] }};
let result = data_table(#selection: &app.sel, #table: &tbl)
"#
    );
    let mut h = dt(&code).await?;
    h.dt_mut().handle_scroll(0.0, 50.0 * 22.0, 400.0, 300.0);
    assert_eq!(h.dt().dt_first_cell().0, 50);
    h.set_var("test::tick", Value::I64(1))?;
    h.drain().await?;
    assert_eq!(h.dt().dt_first_cell().0, 50);
    Ok(())
}

/// Auto-fit, width-ref updates, and table updates that change row height all
/// schedule a scroll-overlay sync so the overlay matches the logical view.
#[tokio::test(flavor = "multi_thread")]
async fn width_and_table_changes_sync_the_scroll_overlay() -> Result<()> {
    use crate::widgets::WidgetOp;
    let rows = rows("", 60);
    let code = format!(
        r#"
let w0 = 100.0;
let phase = 0;
let base_cols = [
    text_column(#name: "c0", #source: &"short", #width: &w0),
    text_column(#name: "c1", #source: &"a much wider column cell value"),
    text_column(#name: "c2", #source: &"x"),
    text_column(#name: "c3", #source: &"x")
];
let cols_with_toggle = [
    text_column(#name: "c0", #source: &"short", #width: &w0),
    text_column(#name: "c1", #source: &"a much wider column cell value"),
    gui::data_table::toggle_column(#name: "flag", #source: &"false")
];
let tbl = select phase {{
    0 => {{ rows: [{rows}], columns: base_cols }},
    _ => {{ rows: [{rows}], columns: cols_with_toggle }}
}};
let result = data_table(#show_row_name: &false, #table: &tbl)
"#
    );
    let mut h = dt(&code).await?;
    let mut ops = Vec::new();
    h.root.w.take_ops(&mut ops);
    ops.clear();

    // Auto-fit sets scroll_dirty.
    h.dt_mut().handle_scroll(200.0, 0.0, 300.0, 200.0);
    h.dt_mut().handle_column_resize_start(literal!("c1"));
    h.dt_mut().handle_column_resize_start(literal!("c1"));
    h.root.w.take_ops(&mut ops);
    assert!(
        ops.iter().any(|op| matches!(op, WidgetOp::ScrollTo(_, _))),
        "auto-fit must schedule ScrollTo"
    );
    ops.clear();

    // Width-ref change sets scroll_dirty.
    h.set_var("test::w0", Value::F64(180.0))?;
    h.drain().await?;
    h.root.w.take_ops(&mut ops);
    assert!(
        ops.iter().any(|op| matches!(op, WidgetOp::ScrollTo(_, _))),
        "width ref change must schedule ScrollTo"
    );
    ops.clear();

    // Adding a control column changes row_height() and schedules ScrollTo at the new y.
    h.dt_mut().handle_scroll(0.0, 20.0 * 22.0, 300.0, 200.0);
    assert_eq!(h.dt().dt_first_cell().0, 20);
    h.set_var("test::phase", Value::I64(1))?;
    h.wait_until(|h| h.dt_snapshot().col_names.len() == 3, "toggle column added").await?;
    h.root.w.take_ops(&mut ops);
    assert!(
        ops.iter().any(|op| matches!(
            op,
            WidgetOp::ScrollTo(_, off) if off.y == Some(20.0 * 30.0)
        )),
        "row-height change must reschedule ScrollTo for row 20 at 30px height"
    );
    Ok(())
}

/// Escape without an open edit, Enter without an activation handler, and Space
/// on a read-only cell pass through to an enclosing keyboard area.
#[tokio::test(flavor = "current_thread")]
async fn unhandled_table_keys_reach_enclosing_keyboard_area() -> Result<()> {
    use iced_core::keyboard::key::Named;
    let code = r#"
use gui::keyboard_area::{KeyEvent, keyboard_area};
let mut keys: Array<string> = [];
let mut sel: Array<string> = [];
let tbl = { rows: ["r0"], columns: [text_column(#name: "c0", #source: &"x")] };
let result = keyboard_area(
    #on_key_press: |e: KeyEvent| keys <- e ~ array::push(keys, e.key),
    &data_table(
        #selection: &sel,
        #on_select: |#path: string| sel <- [path],
        #table: &tbl
    )
)
"#;
    let mut h =
        GuiTestHarness::with_viewport(&table_code(code), Size::new(400.0, 200.0)).await?;
    let _ = h.watch("test::keys").await?;
    let _ = h.process_events(&[]);
    h.live(&left_click(Point::new(150.0, 38.0))).await?;
    h.drain().await?;
    for k in [Named::Escape, Named::Enter, Named::Space] {
        h.live(&[named_key(k)]).await?;
        h.drain().await?;
    }
    assert_eq!(
        h.get_watched("test::keys"),
        Some(&Value::Array(ValArray::from_iter([
            Value::from("Escape"),
            Value::from("Enter"),
            Value::from("Space"),
        ])))
    );
    Ok(())
}

/// Program-supplied column widths reject non-finite or non-positive values and
/// clamp positive widths below the minimum.
#[tokio::test(flavor = "current_thread")]
async fn invalid_ref_widths_are_ignored_and_narrow_widths_clamp() -> Result<()> {
    let code = r#"
let w: [f64, null] = 100.0;
let tbl = { rows: ["r0"], columns: [
    text_column(#name: "c0", #source: &"x", #width: &w),
    text_column(#name: "c1", #source: &"x")
] };
let result = data_table(#show_row_name: &false, #table: &tbl)
"#;
    let mut h = dt(code).await?;
    assert_eq!(h.dt().dt_ref_width("c0"), Some(100.0));
    h.set_var("test::w", Value::F64(20.0))?;
    h.drain().await?;
    assert_eq!(h.dt().dt_ref_width("c0"), Some(80.0));
    for bad in [0.0, -50.0, f64::NAN, f64::INFINITY] {
        h.set_var("test::w", Value::F64(bad))?;
        h.drain().await?;
        assert_eq!(h.dt().dt_ref_width("c0"), None, "width {bad} must be ignored");
        assert_eq!(h.dt().col_at_offset_for_test(0.0), 0);
    }
    Ok(())
}
