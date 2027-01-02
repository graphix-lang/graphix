//! What widgets draw as their inputs change: values that arrive late,
//! go away or come back, and the display's own inputs.

use super::ch;
use crate::testing::TuiTestHarness;
use anyhow::Result;
use crossterm::event::{Event, KeyCode, KeyEvent, KeyModifiers};
use graphix_package::Ended;
use netidx::{protocol::valarray::ValArray, publisher::Value};

fn null() -> ValArray {
    ValArray::from_iter([Value::Null])
}

/// The selection shows once the items arrive, and follows them as they
/// shrink and grow back.
#[tokio::test]
async fn a_list_selects_items_that_arrive_late() -> Result<()> {
    let mut h = TuiTestHarness::new(
        r#"
use tui::*;
use tui::list::list;
let mut items: Array<Line> = [];
let fill = |x: Any| { items <- x ~ [line("A"), line("B"), line("C")]; null };
let shrink = |x: Any| { items <- x ~ [line("A")]; null };
let result = list(#highlight_symbol: &">>", #selected: &1, &items)
"#,
    )
    .await?;
    h.assert_lines(&[])?;
    let fill = h.compile_named_callable("test::fill").await?;
    let shrink = h.compile_named_callable("test::shrink").await?;
    h.call_callback(fill, null()).await?;
    h.assert_lines(&["  A", ">>B", "  C"])?;
    h.call_callback(shrink, null()).await?;
    h.assert_lines(&[">>A"])?;
    h.call_callback(fill, null()).await?;
    h.assert_lines(&["  A", ">>B", "  C"])
}

#[tokio::test]
async fn a_table_selection_set_to_null_deselects() -> Result<()> {
    let mut h = TuiTestHarness::new(
        r#"
use tui::*;
use tui::table::{self, *};
let mut sel: [i64, null] = 0;
let clear = |x: Any| { sel <- x ~ null; null };
let r1 = row([cell(line("a"))]);
let r2 = row([cell(line("b"))]);
let result = table(#highlight_symbol: &">>", #selected: &sel, &[&r1, &r2])
"#,
    )
    .await?;
    h.assert_lines(&[">>a", "  b"])?;
    let clear = h.compile_named_callable("test::clear").await?;
    h.call_callback(clear, null()).await?;
    h.assert_lines(&["a", "b"])
}

/// A row that has not arrived holds its slot, so the selection, an index
/// into the program's rows, names the same row before and after.
#[tokio::test]
async fn a_table_keeps_the_slot_of_a_row_that_arrives_late() -> Result<()> {
    let mut h = TuiTestHarness::new(
        r#"
use tui::*;
use tui::table::{self, *};
let mut r0 = never();
let fill = |x: Any| { r0 <- x ~ row([cell(line("zero"))]); null };
let r1 = row([cell(line("one"))]);
let r2 = row([cell(line("two"))]);
let result = table(#highlight_symbol: &">>", #selected: &1, &[&r0, &r1, &r2])
"#,
    )
    .await?;
    h.assert_lines(&["", ">>one", "  two"])?;
    let fill = h.compile_named_callable("test::fill").await?;
    h.call_callback(fill, null()).await?;
    h.assert_lines(&["  zero", ">>one", "  two"])
}

/// Values below one draw, and are scaled against each other.
#[tokio::test]
async fn a_sparkline_draws_fractions() -> Result<()> {
    let mut h = TuiTestHarness::with_viewport(
        r#"
use tui::sparkline::sparkline;
let result = sparkline(&[0.2, 0.5, 1.0, 0.4, 0.0 / 0.0])
"#,
        5,
        2,
    )
    .await?;
    h.assert_lines(&["  █  ", "▃██▆ "])
}

/// More bars than the chart has room for draw what fits, scaled against the
/// full dataset's maximum rather than only the visible prefix.
#[tokio::test]
async fn a_bar_chart_draws_the_bars_that_fit() -> Result<()> {
    let mut h = TuiTestHarness::with_viewport(
        r#"
use tui::*;
use tui::barchart::{self, *};
let bars = array::init(40000, |i| bar(&(40000 - i)));
let result = bar_chart(#bar_gap: &0, &[bar_group(bars), bar_group([bar(&1)])])
"#,
        8,
        2,
    )
    .await?;
    h.assert_lines(&["█▇▇▇▇▇▇▇", "████████"])?;

    let mut h = TuiTestHarness::with_viewport(
        r#"
use tui::*;
use tui::barchart::{self, *};
let bars = array::concat(array::init(20, |_| bar(&1)), [bar(&1000)]);
let result = bar_chart(#bar_gap: &0, &[bar_group(bars)])
"#,
        8,
        3,
    )
    .await?;
    let lines = h.render_lines()?;
    assert!(
        lines.iter().all(|l| !l.contains('█')),
        "offscreen max 1000 must keep 1-bars from drawing full height: {lines:?}"
    );
    Ok(())
}

#[tokio::test]
async fn a_bar_chart_scales_the_largest_values() -> Result<()> {
    let mut h = TuiTestHarness::with_viewport(
        r#"
use tui::*;
use tui::barchart::{self, *};
let big = 9223372036854775807;
let result = bar_chart(#bar_gap: &1, &[bar_group([bar(&1), bar(&big)])])
"#,
        3,
        3,
    )
    .await?;
    h.assert_lines(&["  █", "  █", "  █"])
}

#[tokio::test]
async fn a_paragraph_scrolls_unwrapped_text_sideways() -> Result<()> {
    let mut h = TuiTestHarness::with_viewport(
        r#"
use tui::paragraph::paragraph;
let result = paragraph(#wrap: &false, #scroll: &{x: 2, y: 0}, &"abcdefgh")
"#,
        4,
        1,
    )
    .await?;
    h.assert_lines(&["cdef"])
}

/// An offset counts content lines, past any screen size.
#[tokio::test]
async fn a_paragraph_scrolls_past_a_thousand_lines() -> Result<()> {
    let mut h = TuiTestHarness::with_viewport(
        r#"
use tui::*;
use tui::paragraph::paragraph;
let lines = array::init(2000, |i| line("L[i]"));
let result = paragraph(#scroll: &{x: 0, y: 1500}, &lines)
"#,
        6,
        2,
    )
    .await?;
    h.assert_lines(&["L1500", "L1501"])
}

#[tokio::test]
async fn a_paragraph_scrolls_past_u16_lines() -> Result<()> {
    let mut h = TuiTestHarness::with_viewport(
        r#"
use tui::paragraph::paragraph;
let text = str::join(#sep: "\n", array::init(70000, |i| "L[i]"));
let result = paragraph(#wrap: &false, #scroll: &{x: 0, y: 69998}, &text)
"#,
        8,
        3,
    )
    .await?;
    h.assert_lines(&["L69998", "L69999"])
}

/// Wrapped, an offset counts the rows the lines wrap to.
#[tokio::test]
async fn a_wrapped_paragraph_scrolls_past_u16_rows() -> Result<()> {
    let mut h = TuiTestHarness::with_viewport(
        r#"
use tui::paragraph::paragraph;
let text = str::join(#sep: "\n", array::init(40000, |i| "[i + 100000] x"));
let result = paragraph(#scroll: &{x: 0, y: 70001}, &text)
"#,
        6,
        2,
    )
    .await?;
    h.assert_lines(&["x", "135001"])
}

/// The per-axis margins win over `#margin`, whichever is written.
#[tokio::test]
async fn layout_margins_apply_per_axis_last() -> Result<()> {
    let mut h = TuiTestHarness::with_viewport(
        r#"
use tui::layout::{child, layout};
use tui::text::text;
let result = layout(
  #horizontal_margin: &3,
  #margin: &1,
  #vertical_margin: &2,
  &[child(#constraint: `Min(1), text(&"x"))]
)
"#,
        8,
        5,
    )
    .await?;
    h.assert_lines(&["", "", "   x"])
}

/// A scrollbar with no content length draws no bar.
#[tokio::test]
async fn a_scrollbar_without_a_length_draws_no_bar() -> Result<()> {
    let mut h = TuiTestHarness::with_viewport(
        r#"
use tui::scrollbar::scrollbar;
use tui::text::text;
let result = scrollbar(#position: &0, &text(&"body"))
"#,
        6,
        2,
    )
    .await?;
    h.assert_lines(&["body"])
}

/// A calendar draws nothing until it has a date.
#[tokio::test]
async fn a_calendar_waits_for_its_date() -> Result<()> {
    let mut h = TuiTestHarness::new(
        r#"
use tui::calendar::{self, *};
let d: calendar::Date = never();
let result = calendar(&d)
"#,
    )
    .await?;
    h.assert_lines(&[])
}

/// One y label is drawn by nothing, not a division by zero.
#[tokio::test]
async fn a_chart_with_one_y_label_draws() -> Result<()> {
    let mut h = TuiTestHarness::with_viewport(
        r#"
use tui::*;
use tui::chart::{self, *};
let ds = dataset(&[(0.0, 0.0), (1.0, 1.0)]);
let result = chart(
  #x_axis: &axis({min: 0.0, max: 1.0}),
  #y_axis: &axis(#labels: [line("y")], {min: 0.0, max: 1.0}),
  &[ds]
)
"#,
        4,
        2,
    )
    .await?;
    h.assert_lines(&[" │ •", " │• "])
}

/// The root re-firing builds a new tree.
#[tokio::test]
async fn a_new_root_rebuilds_the_tree() -> Result<()> {
    let mut h = TuiTestHarness::new(
        r#"
use tui::text::text;
let mut screen = 0;
let next = |x: Any| { screen <- x ~ 1; null };
let result = select screen { 0 => text(&"zero"), _ => text(&"one") }
"#,
    )
    .await?;
    h.assert_lines(&["zero"])?;
    let next = h.compile_named_callable("test::next").await?;
    h.call_callback(next, null()).await?;
    h.assert_lines(&["one"])
}

/// The program sees the display's size and every event, and a stop key
/// stops the display instead of reaching it: Ctrl-C leaves it, Ctrl-\
/// (Ctrl-4 as a terminal reports its control code) interrupts.
#[tokio::test]
async fn the_program_sees_size_and_events() -> Result<()> {
    for (key, stop) in
        [('c', Ended::Left), ('\\', Ended::Interrupted), ('4', Ended::Interrupted)]
    {
        let mut h = TuiTestHarness::with_viewport(
            r#"
use tui::text::text;
let mut n = 0;
n <- tui::event ~ n + 1;
let result = text(&"[tui::size.width]x[tui::size.height] [n]")
"#,
            12,
            1,
        )
        .await?;
        h.drain().await?;
        h.assert_lines(&["12x1 0"])?;
        h.dispatch_events([ch('a'), ch('b')]).await?;
        h.assert_lines(&["12x1 2"])?;
        h.dispatch_event(Event::Key(KeyEvent::new(
            KeyCode::Char(key),
            KeyModifiers::CONTROL,
        )))
        .await?;
        h.assert_lines(&["12x1 2"])?;
        assert_eq!(h.stopped(), Some(stop), "{key:?}");
    }
    Ok(())
}

#[tokio::test]
async fn size_outputs_require_writable_references() -> Result<()> {
    use compact_str::format_compact;
    for body in [
        "tui::block::block(#size: OUTPUT, &w)",
        "tui::scrollbar::scrollbar(#size: OUTPUT, &w)",
        "tui::tabs::tabs(#size: OUTPUT, &[(tui::line(\"tab\"), w)])",
        "tui::layout::layout(&[tui::layout::child(#size: OUTPUT, #constraint: `Fill(1), w)])",
        "tui::overlay::overlay(#layers: &[tui::overlay::layer(#size: OUTPUT, w)], w)",
    ] {
        for (n, output) in [
            ("null = null", "&n"),
            ("null = null", "&mut n"),
            ("tui::Size = never()", "&n"),
        ] {
            let code = format_compact!(
                "let mut n: {n}; let w = tui::text::text(&\"hello\"); let result = {}",
                body.replace("OUTPUT", output)
            );
            match TuiTestHarness::new(&code).await {
                Ok(_) => panic!("invalid size output accepted: {code}"),
                Err(e) => {
                    assert!(format_compact!("{e:#}").contains("&mut Size"), "{e:#}")
                }
            }
        }
        let code = format_compact!(
            "let mut n: tui::Size = never(); let w = tui::text::text(&\"hello\"); let result = {}",
            body.replace("OUTPUT", "&mut n")
        );
        let mut h = TuiTestHarness::new(&code).await?;
        h.watch("test::n").await?;
        h.render()?;
        h.drain().await?;
        assert!(matches!(h.get_watched("test::n"), Some(Value::Array(_))));
    }
    Ok(())
}

#[tokio::test]
async fn a_zero_area_is_reported_on_the_first_draw() -> Result<()> {
    let mut h = TuiTestHarness::with_viewport(
        r#"
use tui::{Size, block::block, text::text};
let mut size: Size = never();
let result = block(#border: &`All, #size: &mut size, &text(&"body"))
"#,
        2,
        2,
    )
    .await?;
    h.watch("test::size").await?;
    h.render()?;
    h.drain().await?;
    assert_eq!(h.get_watched("test::size"), Some(&crate::SizeV::new(0, 0).into()));
    Ok(())
}

#[tokio::test]
async fn unchanged_widgets_keep_their_size_reports() -> Result<()> {
    use compact_str::format_compact;
    for body in [
        "refired",
        "block(&refired)",
        "tui::layout::layout(&(tick ~ [tui::layout::child(#constraint: `Fill(1), stable)]))",
        "tui::overlay::overlay(#layers: &(tick ~ [tui::overlay::layer(stable)]), text(&\"base\"))",
        "tui::tabs::tabs(&[(tui::line(\"[tick]\"), stable)])",
    ] {
        let code = format_compact!(
            r#"
use tui::{{Size, block::block, text::text}};
let mut tick = 0;
let pulse = |n: i64| {{ tick <- n; null }};
let mut size: Size = never();
let reports = count(size);
let stable = block(#size: &mut size, &text(&"body"));
let refired = tick ~ stable;
let result = {body}
"#
        );
        let mut h = TuiTestHarness::new(&code).await?;
        h.watch("test::reports").await?;
        let pulse = h.compile_named_callable("test::pulse").await?;
        h.render()?;
        h.drain().await?;
        assert_eq!(h.get_watched("test::reports"), Some(&Value::I64(1)), "{body}");
        for n in 1..=3 {
            h.call_callback(pulse, ValArray::from_iter([Value::I64(n)])).await?;
            h.render()?;
            h.drain().await?;
            assert_eq!(h.get_watched("test::reports"), Some(&Value::I64(1)), "{body}");
        }
    }
    Ok(())
}

#[tokio::test]
async fn resizing_updates_the_backend_and_widget_layout() -> Result<()> {
    use ratatui::layout::Rect;
    let mut h = TuiTestHarness::new(
        r#"
use tui::{block::block, text::text};
let result = block(#border: &`All, &text(&"[tui::size.width]x[tui::size.height]"))
"#,
    )
    .await?;
    for (width, height) in [(80, 20), (12, 4)] {
        h.dispatch_event(Event::Resize(width, height)).await?;
        let buffer = h.render()?;
        assert_eq!(buffer.area, Rect::new(0, 0, width, height));
        assert_eq!(buffer[(width - 1, height - 1)].symbol(), "┘");
        let expected = compact_str::format_compact!("{width}x{height}");
        for (x, c) in expected.char_indices() {
            assert_eq!(
                buffer[(x as u16 + 1, 1)].symbol(),
                &expected[x..x + c.len_utf8()]
            );
        }
    }
    Ok(())
}

/// Long lists and tables window around their scroll/selection while preserving
/// exact scroll-following behavior across jumps up, down, and past the end.
#[tokio::test]
async fn long_list_and_table_window_around_selection() -> Result<()> {
    let mut h = TuiTestHarness::with_viewport(
        r#"
use tui::{line, list::list};
let items = array::init(5000, |i| line("item-[i]"));
let sel: [i64, null] = 0;
let result = list(#highlight_symbol: &">", #selected: &sel, &items)
"#,
        16,
        3,
    )
    .await?;
    h.assert_lines(&[">item-0", " item-1", " item-2"])?;
    h.set_var("test::sel", Value::I64(4999))?;
    h.drain().await?;
    h.assert_lines(&[" item-4997", " item-4998", ">item-4999"])?;
    h.set_var("test::sel", Value::I64(4998))?;
    h.drain().await?;
    h.assert_lines(&[" item-4997", ">item-4998", " item-4999"])?;
    h.set_var("test::sel", Value::I64(10))?;
    h.drain().await?;
    h.assert_lines(&[">item-10", " item-11", " item-12"])?;

    let mut h = TuiTestHarness::with_viewport(
        r#"
use tui::{line, table::{cell, row, table}};
let hdr = row([cell(line("H"))]);
let rows = array::init(5000, |i| &row([cell(line("r-[i]"))]));
let sel: [i64, null] = 0;
let result = table(
    #header: &hdr,
    #highlight_symbol: &">",
    #widths: &[`Length(12)],
    #selected: &sel,
    &rows
)
"#,
        16,
        4,
    )
    .await?;
    h.assert_lines(&[" H", ">r-0", " r-1", " r-2"])?;
    h.set_var("test::sel", Value::I64(4999))?;
    h.drain().await?;
    h.assert_lines(&[" H", " r-4997", " r-4998", ">r-4999"])?;
    h.set_var("test::sel", Value::I64(4998))?;
    h.drain().await?;
    h.assert_lines(&[" H", " r-4997", ">r-4998", " r-4999"])?;
    h.set_var("test::sel", Value::I64(5))?;
    h.drain().await?;
    h.assert_lines(&[" H", ">r-5", " r-6", " r-7"])
}

/// A wrapped paragraph's cached row offsets follow scroll changes, text updates,
/// trim toggles, and viewport resizes.
#[tokio::test]
async fn wrapped_paragraph_scrolls_and_invalidates_cache() -> Result<()> {
    let mut h = TuiTestHarness::with_viewport(
        r#"
use tui::{line, paragraph::paragraph};
let second = "cccc dddd";
let lines = [line("aaaa bbbb"), line(second), line("eeee")];
let y = 0;
let trim = true;
let result = paragraph(#wrap: &true, #trim: &trim, #scroll: &{x: 0, y}, &lines)
"#,
        5,
        2,
    )
    .await?;
    h.assert_lines(&["aaaa", "bbbb"])?;
    h.set_var("test::y", Value::I64(1))?;
    h.drain().await?;
    h.assert_lines(&["bbbb", "cccc"])?;
    h.set_var("test::y", Value::I64(3))?;
    h.drain().await?;
    h.assert_lines(&["dddd", "eeee"])?;
    // Updating line text shrinks the second line from 2 wrapped rows to 1.
    h.set_var("test::second", Value::from("cc"))?;
    h.set_var("test::y", Value::I64(2))?;
    h.drain().await?;
    h.assert_lines(&["cc", "eeee"])?;
    // Toggling trim off keeps leading spaces so "  ab cd" expands from 1 row to 2.
    h.set_var("test::second", Value::from("  ab cd"))?;
    h.set_var("test::y", Value::I64(2))?;
    h.drain().await?;
    h.assert_lines(&["ab cd", "eeee"])?;
    h.set_var("test::trim", Value::Bool(false))?;
    h.drain().await?;
    h.assert_lines(&["  ab", "cd"])?;
    h.set_var("test::y", Value::I64(3))?;
    h.drain().await?;
    h.assert_lines(&["cd", "eeee"])?;
    // Resizing changes wrapped row counts and invalidates the cache.
    h.set_var("test::second", Value::from("cccc dddd"))?;
    h.set_var("test::trim", Value::Bool(true))?;
    h.dispatch_event(Event::Resize(12, 2)).await?;
    h.set_var("test::y", Value::I64(1))?;
    h.drain().await?;
    h.assert_lines(&["cccc dddd", "eeee"])?;
    h.set_var("test::y", Value::I64(100))?;
    h.drain().await?;
    h.assert_lines(&[])
}

#[tokio::test]
async fn nested_tree_compiles_in_a_single_batch() -> Result<()> {
    use crate::testing::DEFAULT_REGISTER;
    use graphix_package_core::testing::Fixture;
    use ratatui::{Terminal, backend::TestBackend};

    let (f, value) = Fixture::new(
        r#"
use tui::{
  Size, line,
  barchart::{bar, bar_chart, bar_group},
  block::block,
  calendar::{calendar, date},
  canvas::canvas,
  chart::{axis, chart, dataset},
  gauge::gauge,
  layout::{child, layout},
  line_gauge::line_gauge,
  list::list,
  overlay::{layer, overlay},
  paragraph::paragraph,
  scrollbar::scrollbar,
  sparkline::sparkline,
  table::{cell, row, table},
  tabs::tabs,
  text::text,
};
let mut s1: Size = never();
let mut s2: Size = never();
let mut s3: Size = never();
let mut s4: Size = never();
let mut s5: Size = never();
let r1 = row([cell(line("r1"))]);
let r2 = row([cell(line("r2"))]);
let shape = `Line({color: `Red, x1: 0.0, y1: 0.0, x2: 1.0, y2: 1.0});
let body = tabs(#size: &mut s4, &[
  (line("A"), table(&[&r1, &r2])),
  (line("B"), bar_chart(&[bar_group([bar(&1), bar(&2)])])),
  (line("C"), chart(
    #x_axis: &axis({min: 0.0, max: 1.0}),
    #y_axis: &axis({min: 0.0, max: 1.0}),
    &[dataset(&[(0.0, 0.0), (1.0, 1.0)])]
  )),
  (line("D"), canvas(
    #x_bounds: &{min: 0.0, max: 1.0},
    #y_bounds: &{min: 0.0, max: 1.0},
    &[&shape]
  )),
  (line("E"), list(&[line("l1"), line("l2")])),
  (line("F"), paragraph(&"para")),
  (line("G"), gauge(&0.5)),
  (line("H"), line_gauge(&0.5)),
  (line("I"), sparkline(&[1.0, 2.0])),
  (line("J"), calendar(&date(2024, 5, 15))),
]);
let base = layout(&[
  child(#constraint: `Length(1), #size: &mut s1, text(&"hdr")),
  child(#constraint: `Fill(1), block(#size: &mut s2, &scrollbar(#size: &mut s3, &body))),
]);
let result = overlay(#layers: &[layer(#size: &mut s5, text(&"pop"))], base)
"#,
        DEFAULT_REGISTER,
        |_| {},
    )
    .await?;

    let before = f.gx.control().rebuilds();
    let mut w = crate::compile(f.gx.clone(), value).await?;
    let after = f.gx.control().rebuilds();
    assert_eq!(after - before, 1, "whole widget tree must compile in one batch");

    let mut term = Terminal::new(TestBackend::new(40, 12))?;
    let mut draw_err = None;
    term.draw(|frame| {
        if let Err(e) = w.draw(frame, frame.area()) {
            draw_err = Some(e);
        }
    })?;
    if let Some(e) = draw_err {
        return Err(e);
    }
    Ok(())
}

#[tokio::test]
async fn layout_reconcile_batches_retargets() -> Result<()> {
    use crate::testing::DEFAULT_REGISTER;
    use graphix_package_core::testing::Fixture;
    use ratatui::{Terminal, backend::TestBackend};

    let (mut f, value) = Fixture::new(
        r#"
use tui::{Size, layout::{child, layout}, text::text};
let mut s1: Size = never();
let mut s2: Size = never();
let mut s3: Size = never();
let mut s4: Size = never();
let r1 = &mut s1;
let r2 = &mut s2;
let r3 = &mut s3;
let r4 = &mut s4;
let a = text(&"A");
let b = text(&"B");
let c = text(&"C");
let mut mode = 0;
let set_mode = |m: i64| { mode <- m; null };
let c0 = [
  child(#constraint: `Length(2), #size: r1, a),
  child(#constraint: `Fill(1), #size: r2, b),
];
let c1 = [
  child(#constraint: `Length(3), #size: r1, a),
  child(#constraint: `Fill(1), #size: r2, b),
];
let c2 = [
  child(#constraint: `Length(2), #size: r3, a),
  child(#constraint: `Length(2), b),
  child(#constraint: `Fill(1), #size: r4, c),
];
let children = select mode { 0 => c0, 1 => c1, _ => c2 };
let result = layout(#direction: &`Vertical, &children)
"#,
        DEFAULT_REGISTER,
        |_| {},
    )
    .await?;

    let mut screen = crate::Screen::new(f.gx.clone(), &f.compiled.env, f.result_id())?;
    screen.update(f.result_id(), value).await?;
    f.watch("test::s1").await?;
    f.watch("test::s2").await?;
    f.watch("test::s3").await?;
    f.watch("test::s4").await?;
    let set_mode = f.compile_named_callable("test::set_mode").await?;

    let mut term = Terminal::new(TestBackend::new(10, 8))?;
    let draw =
        |term: &mut Terminal<TestBackend>, screen: &mut crate::Screen| -> Result<()> {
            let mut draw_err = None;
            term.draw(|frame| {
                if let Err(e) = screen.draw(frame) {
                    draw_err = Some(e);
                }
            })?;
            match draw_err {
                Some(e) => Err(e),
                None => Ok(()),
            }
        };
    async fn drain(f: &mut Fixture, screen: &mut crate::Screen) -> Result<()> {
        let Fixture { gx, rx, watches, .. } = f;
        graphix_package_core::testing::drain_idle(gx, rx, async |id, v| {
            watches.note(id, &v);
            screen.update(id, v).await?;
            Ok(true)
        })
        .await?;
        Ok(())
    }

    draw(&mut term, &mut screen)?;
    drain(&mut f, &mut screen).await?;
    assert_eq!(f.watches.get("test::s1"), Some(&crate::SizeV::new(10, 2).into()));
    assert_eq!(f.watches.get("test::s2"), Some(&crate::SizeV::new(10, 6).into()));

    let before = f.gx.control().rebuilds();
    f.gx.call(set_mode, ValArray::from_iter([Value::I64(1)]))?;
    drain(&mut f, &mut screen).await?;
    assert_eq!(f.gx.control().rebuilds() - before, 0);
    draw(&mut term, &mut screen)?;
    drain(&mut f, &mut screen).await?;
    assert_eq!(f.watches.get("test::s1"), Some(&crate::SizeV::new(10, 3).into()));
    assert_eq!(f.watches.get("test::s2"), Some(&crate::SizeV::new(10, 5).into()));

    let before = f.gx.control().rebuilds();
    f.gx.call(set_mode, ValArray::from_iter([Value::I64(2)]))?;
    drain(&mut f, &mut screen).await?;
    assert_eq!(f.gx.control().rebuilds() - before, 1);
    draw(&mut term, &mut screen)?;
    drain(&mut f, &mut screen).await?;
    assert_eq!(f.watches.get("test::s3"), Some(&crate::SizeV::new(10, 2).into()));
    assert_eq!(f.watches.get("test::s4"), Some(&crate::SizeV::new(10, 4).into()));
    assert_eq!(f.watches.get("test::s2"), Some(&crate::SizeV::new(10, 5).into()));
    Ok(())
}

#[tokio::test]
async fn reconcile_batch_preserves_old_items_on_error_and_recovers() -> Result<()> {
    use crate::testing::DEFAULT_REGISTER;
    use graphix_package_core::testing::Fixture;

    let (f, _) = Fixture::new(
        r#"use tui::text::text; let result = text(&"ok")"#,
        DEFAULT_REGISTER,
        |_| {},
    )
    .await?;

    let mut items = vec![(Value::I64(1), 10usize), (Value::I64(2), 20usize)];
    let bad: poolshark::local::LPooled<Vec<Value>> =
        [Value::I64(1), Value::I64(99)].into_iter().collect();
    let err = crate::reconcile_batch(&f.gx, &mut items, bad, |_b, v| match v {
        Value::I64(99) => anyhow::bail!("boom"),
        Value::I64(n) => Ok(n as usize * 10),
        _ => unreachable!(),
    })
    .await;
    assert!(err.is_err());
    assert_eq!(items, vec![(Value::I64(1), 10), (Value::I64(2), 20)]);

    let good: poolshark::local::LPooled<Vec<Value>> =
        [Value::I64(2), Value::I64(3)].into_iter().collect();
    crate::reconcile_batch(&f.gx, &mut items, good, |_b, v| match v {
        Value::I64(n) => Ok(n as usize * 10),
        _ => unreachable!(),
    })
    .await?;
    assert_eq!(items, vec![(Value::I64(2), 20), (Value::I64(3), 30)]);
    Ok(())
}
