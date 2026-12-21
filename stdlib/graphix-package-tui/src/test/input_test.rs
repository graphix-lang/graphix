//! Input routing: the input handler's one-event-at-a-time protocol under
//! bursts, handler swaps and unanswered events, and the form, line editor
//! and browser built on it.

use super::{ch, key};
use crate::testing::TuiTestHarness;
use anyhow::{Context, Result, bail};
use crossterm::event::{Event, KeyCode, KeyEvent, KeyModifiers};
use netidx::{protocol::valarray::ValArray, publisher::Value};

fn strings(v: &[&str]) -> Value {
    Value::Array(ValArray::from_iter(v.iter().map(|s| Value::from(s.to_string()))))
}

/// A handler whose guard reads state its own arm writes answers again
/// when that state lands; the second answer must not be taken for the
/// next event's.
#[tokio::test]
async fn a_guard_refire_answers_nothing() -> Result<()> {
    let mut h = TuiTestHarness::new(
        r#"
use tui::input_handler::{self, *};
use tui::text::text;
let mut sel = 1;
let mut inner_hits = 0;
let inner = |e: Event| -> [`Stop, `Continue] on_press(e, |k| {
  inner_hits <- (k ~ inner_hits) + 1;
  `Stop
});
let outer = |e: Event| -> [`Stop, `Continue] on_press(e, |k| select k.code {
  kk@ `Up if sel > 0 => { sel <- (kk ~ sel) - 1; `Stop },
  `Char("x") => `Stop,
  _ => `Continue
});
let result = input_handler(#handle: &outer, &input_handler(#handle: &inner, &text(&"x")))
"#,
    )
    .await?;
    h.watch("test::sel").await?;
    h.watch("test::inner_hits").await?;
    h.dispatch_events([key(KeyCode::Up), ch('x')]).await?;
    assert_eq!(h.get_watched("test::sel"), Some(&Value::I64(0)));
    assert_eq!(h.get_watched("test::inner_hits"), Some(&Value::I64(0)));
    h.dispatch_event(ch('y')).await?;
    assert_eq!(h.get_watched("test::inner_hits"), Some(&Value::I64(1)));
    Ok(())
}

/// A layout child whose constraint changes keeps its widgets, so an
/// event an outer handler passes on still reaches the inner one.
#[tokio::test]
async fn a_layout_child_keeps_its_handlers_when_its_constraint_changes() -> Result<()> {
    let mut h = TuiTestHarness::new(
        r#"
use tui::input_handler::{self, *};
use tui::layout::{child, layout};
use tui::text::text;
let mut n = 0;
let mut seen = 0;
let outer = |e: Event| -> [`Stop, `Continue] on_press(e, |k| select k.code {
  c@ `Char("w") => { n <- (c ~ n) + 1; `Continue },
  _ => `Continue
});
let inner = |e: Event| -> [`Stop, `Continue] on_press(e, |k| {
  seen <- (k ~ seen) + 1;
  `Stop
});
let result = layout(&[child(
  #constraint: `Length(n + 3),
  input_handler(#handle: &outer, &input_handler(#handle: &inner, &text(&"x")))
)])
"#,
    )
    .await?;
    h.watch("test::n").await?;
    h.watch("test::seen").await?;
    for c in ['a', 'w', 'a', 'w'] {
        h.dispatch_event(ch(c)).await?;
    }
    assert_eq!(h.get_watched("test::n"), Some(&Value::I64(2)));
    assert_eq!(h.get_watched("test::seen"), Some(&Value::I64(4)));
    Ok(())
}

/// A disabled handler steps aside: its child, nested handlers included,
/// gets every event until it is enabled again.
#[tokio::test]
async fn a_disabled_handler_steps_aside() -> Result<()> {
    let mut h = TuiTestHarness::new(
        r#"
use tui::input_handler::{self, *};
use tui::text::text;
let mut is_on = true;
let mut outer_hits = 0;
let mut inner_hits = 0;
let outer = |e: Event| -> [`Stop, `Continue] on_press(e, |k| select k.code {
  kk@ `Char("d") => { is_on <- kk ~ false; `Stop },
  kk => { outer_hits <- (kk ~ outer_hits) + 1; `Stop }
});
let inner = |e: Event| -> [`Stop, `Continue] on_press(e, |k| select k.code {
  kk@ `Char("e") => { is_on <- kk ~ true; `Stop },
  kk => { inner_hits <- (kk ~ inner_hits) + 1; `Stop }
});
let result = input_handler(
  #enabled: &is_on,
  #handle: &outer,
  &input_handler(#handle: &inner, &text(&"x"))
)
"#,
    )
    .await?;
    h.watch("test::outer_hits").await?;
    h.watch("test::inner_hits").await?;
    h.watch("test::is_on").await?;
    h.dispatch_event(ch('a')).await?;
    assert_eq!(h.get_watched("test::outer_hits"), Some(&Value::I64(1)));
    h.dispatch_event(ch('d')).await?;
    assert_eq!(h.get_watched("test::is_on"), Some(&Value::Bool(false)));
    h.dispatch_event(ch('b')).await?;
    assert_eq!(h.get_watched("test::inner_hits"), Some(&Value::I64(1)));
    assert_eq!(h.get_watched("test::outer_hits"), Some(&Value::I64(1)));
    h.dispatch_event(ch('e')).await?;
    assert_eq!(h.get_watched("test::is_on"), Some(&Value::Bool(true)));
    h.dispatch_event(ch('z')).await?;
    assert_eq!(h.get_watched("test::outer_hits"), Some(&Value::I64(2)));
    assert_eq!(h.get_watched("test::inner_hits"), Some(&Value::I64(1)));
    Ok(())
}

/// A handler replaced while a call is out goes on taking events.
#[tokio::test]
async fn a_handler_swapped_mid_call_keeps_working() -> Result<()> {
    let mut h = TuiTestHarness::new(
        r#"
use tui::input_handler::{self, *};
use tui::text::text;
let mut mode: [`A, `B] = `A;
let mut count = 0;
let fa = |e: Event| -> [`Stop, `Continue] on_press(e, |k| select k.code {
  kk@ `Char("m") => { mode <- kk ~ `B; `Stop },
  kk => { count <- (kk ~ count) + 1; `Stop }
});
let fb = |e: Event| -> [`Stop, `Continue] on_press(e, |k| {
  count <- (k ~ count) + 10;
  `Stop
});
let handle = select mode { `A => fa, `B => fb };
let result = input_handler(#handle: &handle, &text(&"x"))
"#,
    )
    .await?;
    h.watch("test::count").await?;
    h.dispatch_events([ch('m'), ch('a')]).await?;
    assert_eq!(h.get_watched("test::count"), Some(&Value::I64(10)));
    h.dispatch_event(ch('b')).await?;
    assert_eq!(h.get_watched("test::count"), Some(&Value::I64(20)));
    Ok(())
}

/// An event the handler does not answer is dropped, and the next one is
/// handled.
#[tokio::test]
async fn an_unanswered_event_costs_one_event() -> Result<()> {
    let mut h = TuiTestHarness::new(
        r#"
use tui::input_handler::{self, *};
use tui::text::text;
let mut count = 0;
let handle = |e: Event| -> [`Stop, `Continue] on_press(e, |k| select k.code {
  `Char("x") => never(),
  kk => { count <- (kk ~ count) + 1; `Stop }
});
let result = input_handler(#handle: &handle, &text(&"x"))
"#,
    )
    .await?;
    h.watch("test::count").await?;
    h.dispatch_events([ch('x'), ch('a'), ch('b')]).await?;
    assert_eq!(h.get_watched("test::count"), Some(&Value::I64(2)));
    Ok(())
}

/// Keys typed ahead in a burst survive a root widget tree rebuild on each key.
#[tokio::test]
async fn typeahead_survives_root_widget_tree_rebuild() -> Result<()> {
    let mut h = TuiTestHarness::new(
        r#"
use tui::{input_handler::{Event, input_handler, on_press}, text::text};
let mut mode: [`A, `B] = `A;
let mut n = 0;
let ha = |e: Event| on_press(e, |k| { n <- k ~ n + 1; mode <- k ~ `B; `Stop });
let hb = |e: Event| on_press(e, |k| { n <- k ~ n + 1; mode <- k ~ `A; `Stop });
let result = select mode {
  `A => input_handler(#handle: &ha, &text(&"A [n]")),
  `B => input_handler(#handle: &hb, &text(&"B [n]"))
}
"#,
    )
    .await?;
    h.watch("test::n").await?;
    h.dispatch_events("abcdefghij".chars().map(ch)).await?;
    assert_eq!(h.get_watched("test::n"), Some(&Value::I64(10)));
    h.assert_lines(&["A 10"])?;
    Ok(())
}

/// Keys typed ahead in a burst survive replacing an inner child subtree.
#[tokio::test]
async fn typeahead_survives_subtree_rebuild() -> Result<()> {
    let mut h = TuiTestHarness::new(
        r#"
use tui::{block::block, input_handler::{Event, input_handler, on_press}, text::text};
let mut mode: [`A, `B] = `A;
let mut n = 0;
let ha = |e: Event| on_press(e, |k| { n <- k ~ n + 1; mode <- k ~ `B; `Stop });
let hb = |e: Event| on_press(e, |k| { n <- k ~ n + 1; mode <- k ~ `A; `Stop });
let body = select mode {
  `A => input_handler(#handle: &ha, &text(&"A [n]")),
  `B => input_handler(#handle: &hb, &text(&"B [n]"))
};
let result = block(&body)
"#,
    )
    .await?;
    h.watch("test::n").await?;
    h.dispatch_events("abcdef".chars().map(ch)).await?;
    assert_eq!(h.get_watched("test::n"), Some(&Value::I64(6)));
    Ok(())
}

const FORM: &str = r#"
use tui::input_handler::{self, *};
use tui::form::{self, *};
let mut fields: Array<form::Field> = [
  { label: "one", value: "" },
  { label: "two", value: "" }
];
let mut submitted: Array<string> = [];
let mut cancelled = false;
let f = form(
  #title: "f",
  #on_submit: |vs| { submitted <- vs; null },
  #on_cancel: |e| { cancelled <- e ~ true; null },
  fields
);
let reseed = |x: Any| { fields <- x ~ [
  { label: "one", value: "" },
  { label: "two", value: "" }
]; null };
let result = input_handler(#handle: &f.handle, &f.view)
"#;

#[tokio::test]
async fn a_form_edits_moves_submits_and_cancels() -> Result<()> {
    let mut h = TuiTestHarness::new(FORM).await?;
    h.watch("test::submitted").await?;
    h.watch("test::cancelled").await?;
    h.dispatch_events([
        ch('a'),
        ch('b'),
        key(KeyCode::Tab),
        ch('c'),
        key(KeyCode::Enter),
    ])
    .await?;
    assert_eq!(h.get_watched("test::submitted"), Some(&strings(&["ab", "c"])));
    h.dispatch_events([key(KeyCode::BackTab), ch('d'), key(KeyCode::Enter)]).await?;
    assert_eq!(h.get_watched("test::submitted"), Some(&strings(&["abd", "c"])));
    h.dispatch_event(key(KeyCode::Esc)).await?;
    assert_eq!(h.get_watched("test::cancelled"), Some(&Value::Bool(true)));
    Ok(())
}

/// A new `fields` delivery starts the form over on its first field, even
/// after a key moved the focus.
#[tokio::test]
async fn a_reseeded_form_starts_on_the_first_field() -> Result<()> {
    let mut h = TuiTestHarness::new(FORM).await?;
    h.watch("test::submitted").await?;
    let reseed = h.compile_named_callable("test::reseed").await?;
    h.dispatch_event(key(KeyCode::Tab)).await?;
    h.call_callback(reseed, ValArray::from_iter([Value::Null])).await?;
    h.dispatch_events([ch('x'), key(KeyCode::Enter)]).await?;
    assert_eq!(h.get_watched("test::submitted"), Some(&strings(&["x", ""])));
    Ok(())
}

/// A form with no fields answers every key: its handler never stalls.
#[tokio::test]
async fn an_empty_form_answers_keys() -> Result<()> {
    let mut h = TuiTestHarness::new(
        r#"
use tui::input_handler::{self, *};
use tui::form::{self, *};
let fields: Array<form::Field> = [];
let mut cancelled = false;
let f = form(
  #title: "f",
  #on_submit: |vs| null,
  #on_cancel: |e| { cancelled <- e ~ true; null },
  fields
);
let mut continued = 0;
let handle = |e: Event| select f.handle(e) {
    r@ `Continue => { continued <- (r ~ continued) + 1; r },
    r => r
};
let result = input_handler(#handle: &handle, &f.view)
"#,
    )
    .await?;
    h.watch("test::cancelled").await?;
    h.watch("test::continued").await?;
    h.dispatch_events([ch('a'), key(KeyCode::Tab)]).await?;
    assert_eq!(h.get_watched("test::continued"), Some(&Value::I64(2)));
    h.dispatch_event(key(KeyCode::Esc)).await?;
    assert_eq!(h.get_watched("test::cancelled"), Some(&Value::Bool(true)));
    Ok(())
}

const EDITOR: &str = r#"
use tui::input_handler::{self, *};
use tui::line_edit::{self, *};
use tui::text::text;
let mut ed = line_edit::state("héé");
let v = ed.value;
let cur = ed.cursor;
let mut continued = 0;
let handle = |e: Event| -> [`Stop, `Continue] select line_edit::handle(&mut ed, e) {
  r@ `Continue => { continued <- (r ~ continued) + 1; r },
  r => r
};
let result = input_handler(#handle: &handle, &text(&[line_edit::view(&ed)]))
"#;

/// The cursor counts characters, not bytes.
#[tokio::test]
async fn line_edit_counts_characters() -> Result<()> {
    let mut h = TuiTestHarness::new(EDITOR).await?;
    h.watch("test::v").await?;
    h.watch("test::cur").await?;
    assert_eq!(h.get_watched("test::cur"), Some(&Value::I64(3)));
    h.dispatch_event(key(KeyCode::Backspace)).await?;
    assert_eq!(h.get_watched("test::v"), Some(&Value::from("hé")));
    assert_eq!(h.get_watched("test::cur"), Some(&Value::I64(2)));
    h.dispatch_events([key(KeyCode::Left), ch('ü')]).await?;
    assert_eq!(h.get_watched("test::v"), Some(&Value::from("hüé")));
    h.assert_lines(&["hüé "])?;
    Ok(())
}

/// A chord is not typing: Ctrl+U and Alt+B leave the text alone and
/// continue, Shift and AltGr (Control+Alt) type.
#[tokio::test]
async fn line_edit_leaves_chords_to_the_caller() -> Result<()> {
    let mut h = TuiTestHarness::new(EDITOR).await?;
    h.watch("test::v").await?;
    h.watch("test::continued").await?;
    let chord = |c, m| Event::Key(KeyEvent::new(KeyCode::Char(c), m));
    h.dispatch_events([
        chord('u', KeyModifiers::CONTROL),
        chord('b', KeyModifiers::ALT),
        chord('X', KeyModifiers::SHIFT),
        chord('@', KeyModifiers::CONTROL | KeyModifiers::ALT),
    ])
    .await?;
    assert_eq!(h.get_watched("test::v"), Some(&Value::from("hééX@")));
    assert_eq!(h.get_watched("test::continued"), Some(&Value::I64(2)));
    Ok(())
}

/// A paste inserts its text at the cursor, line breaks as spaces.
#[tokio::test]
async fn line_edit_takes_a_paste() -> Result<()> {
    for pasted in ["a\nb", "a\r\nb", "a\rb"] {
        let mut h = TuiTestHarness::new(EDITOR).await?;
        h.watch("test::v").await?;
        h.watch("test::cur").await?;
        h.dispatch_event(Event::Paste(pasted.into())).await?;
        assert_eq!(h.get_watched("test::v"), Some(&Value::from("hééa b")));
        assert_eq!(h.get_watched("test::cur"), Some(&Value::I64(6)));
    }
    Ok(())
}

#[tokio::test]
async fn line_edit_masks_each_character_once() -> Result<()> {
    let mut h = TuiTestHarness::new(
        r#"
use tui::line_edit::{self, *};
use tui::text::text;
let ed = line_edit::state("héé");
let result = text(&[line_edit::view(#mask: "*", #focused: false, &ed)])
"#,
    )
    .await?;
    h.assert_lines(&["***"])
}

/// The browser reports the selected path whether or not the caller
/// asks for the selected row.
#[tokio::test(flavor = "multi_thread")]
async fn a_browser_reports_its_selected_path() -> Result<()> {
    let mut h = TuiTestHarness::with_viewport(
        r#"
use tui::browser::browser;
let p0 = sys::net::publish("/local/browse/r0", 0);
let p1 = sys::net::publish("/local/browse/r1", 1);
let path = sys::time::after_idle(duration:200.ms, "/local/browse");
let mut selected_path: [string, null] = never();
let result = browser(
  #size: {width: 40, height: 10},
  #selected_path: &mut selected_path,
  path
)
"#,
        40,
        10,
    )
    .await?;
    h.watch("test::selected_path").await?;
    h.wait_for(|h| {
        Ok(h.get_watched("test::selected_path") == Some(&Value::from("/local/browse/r0")))
    })
    .await
    .with_context(|| {
        format!("selected_path is {:?}", h.get_watched("test::selected_path"))
    })
}

/// Navigation never reports a row of the listing it leaves: the selection
/// starts over when the new listing arrives, and an empty listing reports
/// null.
#[tokio::test(flavor = "multi_thread")]
async fn a_browser_selection_follows_the_listing() -> Result<()> {
    let mut h = TuiTestHarness::with_viewport(
        r#"
use tui::browser::{MoveCursor, browser};
let pa = array::map([0, 1, 2, 3], |i| sys::net::publish("/local/nav/a/a[i]", i));
let pb = array::map([0, 1], |i| sys::net::publish("/local/nav/b/b[i]", i));
let la = sys::net::list("/local/nav/a")$;
let lb = sys::net::list("/local/nav/b")$;
let mut path: string = never();
path <- select (array::len(la), array::len(lb)) { l@ (4, 2) => l ~ "/local/nav/a", _ => never() };
let mut sel: [string, null] = never();
let want: Array<[string, null]> = ["/local/nav/a/a0", "/local/nav/a/a2", "/local/nav/b/b0"];
let mut step = 0;
step <- select (step, sel) { (s, r) if s < 3 && r == want[s]$ => s + 1, _ => never() };
let mut cursor: MoveCursor = never();
cursor <- select step { 1 => step ~ `Down(2), _ => never() };
path <- select step { 2 => step ~ "/local/nav/b", 3 => step ~ "/local/nav/a/a3", _ => never() };
let mut seen: Array<[string, null]> = [];
seen <- sel ~ array::push(seen, sel);
let result = browser(#cursor, #selected_row: &mut sel, #size: {width: 40, height: 8}, path)
"#,
        40,
        8,
    )
    .await?;
    h.watch("test::seen").await?;
    h.wait_for(|h| {
        Ok(matches!(h.get_watched("test::seen"),
            Some(Value::Array(a)) if a.last() == Some(&Value::Null)))
    })
    .await
    .with_context(|| format!("seen {:?}", h.get_watched("test::seen")))?;
    let Some(Value::Array(a)) = h.get_watched("test::seen") else { unreachable!() };
    let mut seen: Vec<Value> = a.iter().cloned().collect();
    seen.dedup();
    let want = ["/local/nav/a/a0", "/local/nav/a/a2", "/local/nav/b/b0"]
        .map(Value::from)
        .into_iter()
        .chain([Value::Null])
        .collect::<Vec<_>>();
    assert_eq!(seen, want);
    Ok(())
}

/// A scroll by one row resubscribes only the row that enters: no row that
/// stays on screen blanks to #SUB, so a move made on the frame that shows
/// the last one done, its row selected and no row subscribing, never
/// shows more than one.
#[tokio::test(flavor = "multi_thread")]
async fn a_browser_scroll_keeps_the_rows_that_stay() -> Result<()> {
    let mut h = TuiTestHarness::with_viewport(
        r##"
use tui::{Tui, browser::{MoveCursor, browser}};
// names of one width list in the order of their numbers
let pubs = array::init(12, |k| sys::net::publish("/local/ring/r[k + 10]", k));
let listed = sys::net::list("/local/ring")$;
let mut path: string = never();
path <- select array::len(listed) { l if l == 12 => l ~ "/local/ring", _ => never() };
let mut cur: MoveCursor = never();
let mut sel: [string, null] = never();
let b: Tui = browser(
  #rate: duration:10.ms,
  #size: {width: 40, height: 4},
  #cursor: cur,
  #selected_row: &mut sel,
  path
);
let pending = select b {
  `Table(t) => {
    let rows = *t.rows;
    array::len(array::filter(rows, |r| str::contains(#part: "#SUB", "[(*r).cells]")))
  },
  _ => never()
};
let mut step = 0;
step <- select (step, sel$, pending) {
  (s, r, 0) if s < 6 && r == "/local/ring/r[s + 10]" => s + 1,
  _ => never()
};
cur <- select step { 0 => never(), _ => step ~ `Down(1) };
let mut worst = 0;
worst <- select step { 0 => never(), _ => pending ~ max(worst, pending) };
let answer = select (step, sel$, pending) {
  (6, "/local/ring/r16", 0) => worst,
  _ => never()
};
let result = b
"##,
        40,
        4,
    )
    .await?;
    h.watch("test::answer").await?;
    h.wait_for(|h| Ok(matches!(h.get_watched("test::answer"), Some(Value::I64(_)))))
        .await?;
    assert_eq!(h.get_watched("test::answer"), Some(&Value::I64(1)));
    Ok(())
}

/// The values a browser fixture's `seen` took, run to its end, without
/// repeats.
async fn seen_by_the_end(h: &mut TuiTestHarness) -> Result<Vec<Value>> {
    h.watch("test::done").await?;
    h.wait_for(|h| Ok(matches!(h.get_watched("test::done"), Some(Value::Array(_)))))
        .await?;
    let Some(Value::Array(a)) = h.get_watched("test::done") else { unreachable!() };
    let mut seen: Vec<Value> = a.iter().cloned().collect();
    seen.dedup();
    Ok(seen)
}

/// A scroll back to where the window was before goes back there, however
/// the window got away from it.
#[tokio::test(flavor = "multi_thread")]
async fn a_browser_scrolls_back_down_then_up() -> Result<()> {
    let mut h = TuiTestHarness::with_viewport(
        r##"
use tui::{Tui, browser::{MoveCursor, browser}};
let pubs = array::init(12, |k| sys::net::publish("/local/back/r[k]", k));
let listed = sys::net::list("/local/back")$;
let mut path: string = never();
path <- select array::len(listed) { l if l == 12 => l ~ "/local/back", _ => never() };
let mut cur: MoveCursor = never();
let mut sel: [string, null] = never();
let b: Tui = browser(
  #rate: duration:10.ms,
  #size: {width: 40, height: 4},
  #cursor: cur,
  #selected_row: &mut sel,
  path
);
let first = select b {
  `Table(t) => {
    let rows = *t.rows;
    "[(*(rows[0]$)).cells[0]$.content.spans]"
  },
  _ => never()
};
let script: Array<MoveCursor> = [`Up(1), `Down(1), `Down(1), `Down(1), `Up(1), `Up(1), `Up(1), `Down(1)];
// the row selected before each move and after the last: an Up at the top
// selects what it did, so the move after it follows at once
let want = array::map([0, 0, 1, 10, 11, 10, 1, 0, 1], |k| "/local/back/r[k]");
let mut step = 0;
step <- select (step, sel$) { (s, r) if s < 9 && r == want[s]$ => s + 1, _ => never() };
cur <- select step { 0 => never(), s => (s ~ script[s - 1])$ };
let mut seen: Array<string> = [];
seen <- first ~ array::push(seen, first);
let done = select step { 9 => step ~ seen, _ => never() };
let result = b
"##,
        40,
        4,
    )
    .await?;
    let seen = seen_by_the_end(&mut h).await?;
    assert!(seen.len() == 3 && seen[0] == seen[2] && seen[0] != seen[1], "{seen:?}");
    Ok(())
}

/// A window that shrinks under the selection takes the selection with it:
/// the selected row is the last one still shown, and Up moves from there.
#[tokio::test(flavor = "multi_thread")]
async fn a_browser_selection_stays_in_a_shrunk_window() -> Result<()> {
    let mut h = TuiTestHarness::with_viewport(
        r##"
use tui::{Tui, browser::{MoveCursor, browser}};
let pubs = array::init(12, |k| sys::net::publish("/local/shrink/r[k]", k));
let listed = sys::net::list("/local/shrink")$;
let mut path: string = never();
path <- select array::len(listed) { l if l == 12 => l ~ "/local/shrink", _ => never() };
let mut cur: MoveCursor = never();
let mut size = {width: 40, height: 8};
let mut sel: [string, null] = never();
let b: Tui = browser(#size: size, #cursor: cur, #selected_row: &mut sel, path);
let want = array::map([0, 1, 10, 11, 2, 3, 4, 10, 1], |k| "/local/shrink/r[k]");
let mut step = 0;
step <- select (step, sel$) { (s, r) if s < 9 && r == want[s]$ => s + 1, _ => never() };
cur <- select step { 0 => never(), x if x <= 6 => step ~ `Down(1), 8 => step ~ `Up(1), _ => never() };
size <- select step { 7 => step ~ {width: 40, height: 4}, _ => never() };
let mut seen: Array<[string, null]> = [];
seen <- sel ~ array::push(seen, sel);
let done = select step { 9 => step ~ seen, _ => never() };
let result = b
"##,
        40,
        8,
    )
    .await?;
    let seen = seen_by_the_end(&mut h).await?;
    let want: Vec<Value> = [0, 1, 10, 11, 2, 3, 4, 10, 1]
        .map(|k| Value::from(format!("/local/shrink/r{k}")))
        .into();
    assert_eq!(seen, want);
    Ok(())
}

/// Wait for `test::done` to read `expected`. A report that follows the
/// browser reaches it once netidx's listing has caught up, however late
/// that is; a browser that never gets there fails when the runtime settles, or at the hang guard.
async fn done_reaches(h: &mut TuiTestHarness, expected: &'static str) -> Result<()> {
    h.watch("test::done").await?;
    let want = Value::from(expected);
    let reached = h.wait_for(|h| Ok(h.get_watched("test::done") == Some(&want))).await;
    match reached {
        Ok(()) => Ok(()),
        Err(e) => {
            bail!("test::done is {:?}, not {expected}: {e}", h.get_watched("test::done"))
        }
    }
}

/// A listing that shrinks under a window scrolled to its end shows every
/// row that fits, and Up moves from the window that shows.
#[tokio::test(flavor = "multi_thread")]
async fn a_browser_window_fills_from_a_shrunk_listing() -> Result<()> {
    let mut h = TuiTestHarness::with_viewport(
        r##"
use tui::{Tui, browser::{MoveCursor, browser}};
let mut n = 12;
let pubs = array::init(n, |k| sys::net::publish("/local/refill/r[k]", k));
let listed = sys::net::list("/local/refill")$;
let mut path: string = never();
path <- select array::len(listed) { l if l == 12 => l ~ "/local/refill", _ => never() };
let mut cur: MoveCursor = never();
let mut sel: [string, null] = never();
let b: Tui = browser(#size: {width: 40, height: 6}, #cursor: cur, #selected_row: &mut sel, path);
let shown = select b {
  `Table(t) => array::len(*t.rows),
  _ => never()
};
// the rows shown and the row selected before each step and after the last
let want = array::map([(5, 0), (5, 2), (5, 9), (3, 2), (3, 1), (3, 0)], |(m, k)| (m, "/local/refill/r[k]"));
let mut step = 0;
step <- select (step, shown, sel$) {
  (s, m, r) if s < 6 && (m, r) == want[s]$ => s + 1,
  _ => never()
};
cur <- select step { 1 => step ~ `Down(20), 2 => step ~ `Down(20), 4 => step ~ `Up(1), 5 => step ~ `Up(1), _ => never() };
n <- select step { 3 => step ~ 3, _ => never() };
let done = select step { 6 => "[shown] [sel]", _ => never() };
let result = b
"##,
        40,
        6,
    )
    .await?;
    done_reaches(&mut h, "3 /local/refill/r0").await
}

/// A listing whose columns shrink under a window scrolled past them shows
/// every column that fits, not only the one the stale offset names.
#[tokio::test(flavor = "multi_thread")]
async fn a_browser_window_fills_from_shrunk_columns() -> Result<()> {
    let mut h = TuiTestHarness::with_viewport(
        r##"
use tui::{Tui, browser::{MoveCursor, browser}};
let mut n = 8;
let pubs = array::init(n, |k| [
  sys::net::publish("/local/refill_cols/row0/col[k]", k),
  sys::net::publish("/local/refill_cols/row1/col[k]", k)
]);
let listed = sys::net::list_table("/local/refill_cols")$;
let mut path: string = never();
path <- select (array::len(listed.rows), array::len(listed.columns)) {
  l@ (2, 8) => l ~ "/local/refill_cols",
  _ => never()
};
let mut cur: MoveCursor = never();
let mut sel: [string, null] = never();
let b: Tui = browser(#size: {width: 24, height: 6}, #cursor: cur, #selected_path: &mut sel, path);
let shown = select b {
  `Table(t) => array::len((*t.widths)$) - 1,
  _ => never()
};
let mut step = 0;
step <- select (step, sel$) {
  (s, r) if s < 8 && r == "/local/refill_cols/row0/col[s]" => s + 1,
  _ => never()
};
cur <- select step { 0 => never(), x if x < 8 => step ~ `Right(1), _ => never() };
n <- select step { 8 => step ~ 3, _ => never() };
let done = select step { 8 => "[shown] [sel]", _ => never() };
let result = b
"##,
        24,
        6,
    )
    .await?;
    done_reaches(&mut h, "3 /local/refill_cols/row0/col2").await
}

/// A listing whose columns shrink under a window scrolled past them keeps
/// drawing and selects a column it still has.
#[tokio::test(flavor = "multi_thread")]
async fn a_browser_selection_survives_shrunk_columns() -> Result<()> {
    let mut h = TuiTestHarness::with_viewport(
        r##"
use tui::{Tui, browser::{MoveCursor, browser}};
let mut n = 8;
let pubs = array::init(n, |k| [
  sys::net::publish("/local/fewer/row0/col[k]", k),
  sys::net::publish("/local/fewer/row1/col[k]", k)
]);
let listed = sys::net::list_table("/local/fewer")$;
let mut path: string = never();
path <- select (array::len(listed.rows), array::len(listed.columns)) {
  l@ (2, 8) => l ~ "/local/fewer",
  _ => never()
};
let mut cur: MoveCursor = never();
let mut sel: [string, null] = never();
let b: Tui = browser(#size: {width: 24, height: 6}, #cursor: cur, #selected_path: &mut sel, path);
let mut step = 0;
step <- select (step, sel$) {
  (s, r) if s < 8 && r == "/local/fewer/row0/col[s]" => s + 1,
  _ => never()
};
cur <- select step { 0 => never(), x if x < 8 => step ~ `Right(1), _ => never() };
n <- select step { 8 => step ~ 2, _ => never() };
let done = select step { 8 => sel, _ => never() };
let result = b
"##,
        24,
        6,
    )
    .await?;
    done_reaches(&mut h, "/local/fewer/row0/col1").await
}

#[tokio::test]
async fn a_form_without_cancel_continues_escape() -> Result<()> {
    let mut h = TuiTestHarness::new(
        r#"
use tui::{form::form, input_handler::{Event, input_handler}};
let mut continued = 0;
let f = form(#title: "form", #on_submit: |_| null, []);
let handle = |e: Event| select f.handle(e) {
    r@ `Continue => { continued <- (r ~ continued) + 1; r },
    r => r
};
let result = input_handler(#handle: &handle, &f.view)
"#,
    )
    .await?;
    h.watch("test::continued").await?;
    h.dispatch_events([key(KeyCode::Esc), key(KeyCode::Esc)]).await?;
    assert_eq!(h.get_watched("test::continued"), Some(&Value::I64(2)));
    Ok(())
}

#[tokio::test]
async fn a_form_takes_a_paste_into_the_focused_field() -> Result<()> {
    let mut h = TuiTestHarness::new(
        r#"
use tui::{form::form, input_handler::input_handler};
let mut out: Array<string> = [];
let f = form(#title: "t", #on_submit: |v| { out <- v; null }, [{label: "url", value: ""}]);
let result = input_handler(#handle: &f.handle, &f.view)
"#,
    )
    .await?;
    h.watch("test::out").await?;
    h.dispatch_events([Event::Paste("https://example.com".into()), key(KeyCode::Enter)])
        .await?;
    assert_eq!(h.get_watched("test::out"), Some(&strings(&["https://example.com"])));
    Ok(())
}

#[tokio::test]
async fn line_edit_clamps_external_cursors() -> Result<()> {
    use compact_str::format_compact;
    for (cursor, event, want, pos) in [
        (-1, ch('x'), "xé", 1),
        (i64::MAX, ch('x'), "éx", 2),
        (-1, Event::Paste("x".into()), "xé", 1),
        (i64::MAX, Event::Paste("x".into()), "éx", 2),
        (-1, key(KeyCode::Backspace), "é", 0),
        (i64::MAX, key(KeyCode::Backspace), "", 0),
    ] {
        let code = format_compact!(
            r#"
use tui::{{line_edit, input_handler::{{Event, input_handler}}, text::text}};
let mut ed: line_edit::State = {{value: "é", cursor: {cursor}}};
let value = ed.value;
let cursor = ed.cursor;
let handle = |e: Event| line_edit::handle(&mut ed, e);
let result = input_handler(#handle: &handle, &text(&[line_edit::view(&ed)]))
"#
        );
        let mut h = TuiTestHarness::new(&code).await?;
        h.watch("test::value").await?;
        h.watch("test::cursor").await?;
        h.dispatch_event(event).await?;
        assert_eq!(h.get_watched("test::value"), Some(&Value::from(want)));
        assert_eq!(h.get_watched("test::cursor"), Some(&Value::I64(pos)));
    }
    Ok(())
}

#[tokio::test]
async fn line_edit_highlights_the_whole_mask_at_the_cursor() -> Result<()> {
    use ratatui::style::Modifier;
    let mut h = TuiTestHarness::new(
        r#"
use tui::{line_edit, text::text};
let ed: line_edit::State = {value: "abc", cursor: 1};
let result = text(&[line_edit::view(#mask: "**", &ed)])
"#,
    )
    .await?;
    h.assert_lines(&["******"])?;
    let buffer = h.render()?;
    for x in 0..6 {
        assert_eq!(
            buffer[(x, 0)].modifier.contains(Modifier::REVERSED),
            (2..4).contains(&x),
            "cell {x}"
        );
    }
    Ok(())
}

#[tokio::test]
async fn line_edit_types_moves_and_deletes() -> Result<()> {
    let mut h = TuiTestHarness::new(EDITOR).await?;
    h.watch("test::v").await?;
    h.watch("test::cur").await?;
    h.dispatch_events((0..3).map(|_| key(KeyCode::Backspace))).await?;
    for c in ['h', 'i', '!'] {
        h.dispatch_event(ch(c)).await?;
    }
    assert_eq!(h.get_watched("test::v"), Some(&Value::from("hi!")));
    assert_eq!(h.get_watched("test::cur"), Some(&Value::I64(3)));
    h.dispatch_events([key(KeyCode::Left), key(KeyCode::Backspace)]).await?;
    assert_eq!(h.get_watched("test::v"), Some(&Value::from("h!")));
    assert_eq!(h.get_watched("test::cur"), Some(&Value::I64(1)));
    h.dispatch_events([key(KeyCode::Home), ch('X')]).await?;
    assert_eq!(h.get_watched("test::v"), Some(&Value::from("Xh!")));
    assert_eq!(h.get_watched("test::cur"), Some(&Value::I64(1)));
    h.dispatch_events([key(KeyCode::End), key(KeyCode::Delete)]).await?;
    assert_eq!(h.get_watched("test::v"), Some(&Value::from("Xh!")));
    assert_eq!(h.get_watched("test::cur"), Some(&Value::I64(3)));
    h.assert_lines(&["Xh!"])
}

/// Scrolling across columns of unequal width settles on one window and
/// selected path instead of oscillating as widths are measured.
#[tokio::test(flavor = "multi_thread")]
async fn a_browser_column_window_settles_across_unequal_widths() -> Result<()> {
    let mut h = TuiTestHarness::with_viewport(
        r##"
use tui::{Tui, browser::{MoveCursor, browser}};
let long = "abcdefghijklmnopqrstuvwxyz0123";
let names = ["a", "b", "c", "d", "e", "f", "g", "h"];
let pubs = array::map(names, |c| {
  let v = select c { "a" => long, _ => "x" };
  [sys::net::publish("/local/osc/row0/[c]", v), sys::net::publish("/local/osc/row1/[c]", v)]
});
let listed = sys::net::list_table("/local/osc")$;
let mut path: string = never();
path <- select (array::len(listed.rows), array::len(listed.columns)) {
  l@ (2, 8) => l ~ "/local/osc",
  _ => never()
};
let mut cur: MoveCursor = never();
let mut sel: [string, null] = never();
let b: Tui = browser(
  #rate: duration:10.ms,
  #size: {width: 40, height: 6},
  #cursor: cur,
  #selected_path: &mut sel,
  path
);
let shown = select b { `Table(t) => array::len((*t.widths)$) - 1, _ => never() };
let want = array::map(["a", "b", "c", "d", "e"], |c| "/local/osc/row0/[c]");
let mut step = 0;
step <- select (step, shown, sel$) {
  (0, 4, "/local/osc/row0/a") => 1,
  (s, _, r) if s >= 1 && s < 5 && r == want[s]$ => s + 1,
  _ => never()
};
cur <- select step { s if s >= 1 && s <= 4 => s ~ `Right(1), _ => never() };
let settled = select step { s@ 5 => s ~ true, _ => never() };
let settle_wait = sys::time::timer(settled ~ duration:1300.ms, false)$;
let check_wait = sys::time::timer(settle_wait ~ duration:2300.ms, false)$;
let mut monitoring = false;
monitoring <- settle_wait ~ true;
let mut changes = 0;
changes <- select (sel, shown) {
  ev if monitoring => (ev ~ changes) + 1,
  _ => never()
};
let done = check_wait ~ "[changes] [shown] [sel]";
let result = b
"##,
        40,
        6,
    )
    .await?;
    h.watch("test::done").await?;
    h.wait_for(|h| Ok(matches!(h.get_watched("test::done"), Some(Value::String(_)))))
        .await?;
    assert_eq!(h.get_watched("test::done"), Some(&Value::from("0 7 /local/osc/row0/e")));
    Ok(())
}

/// When row names leave no room for any column in Table mode,
/// `#selected_path` clears to null instead of staying on the old row.
#[tokio::test(flavor = "multi_thread")]
async fn a_browser_clears_selected_path_when_no_column_fits() -> Result<()> {
    let mut h = TuiTestHarness::with_viewport(
        r##"
use tui::{Tui, browser::{MoveCursor, browser}};
let rows = ["aaaaaaaaaaaaaaaaaaaaaaaaaaaaaa0", "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaa1"];
let pubs = array::map(rows, |r| sys::net::publish("/local/nocol/[r]/x", 1));
let listed = sys::net::list_table("/local/nocol")$;
let mut path: string = never();
path <- select (array::len(listed.rows), array::len(listed.columns)) {
  l@ (2, 1) => l ~ "/local/nocol",
  _ => never()
};
let mut cur: MoveCursor = never();
let mut srow: [string, null] = never();
let mut spath: [string, null] = never();
let mut size = {width: 60, height: 6};
let b: Tui = browser(
  #rate: duration:10.ms,
  #size: size,
  #cursor: cur,
  #selected_row: &mut srow,
  #selected_path: &mut spath,
  path
);
let mut step = 0;
step <- select (step, srow, spath) {
  (0, _, p) if p == "/local/nocol/aaaaaaaaaaaaaaaaaaaaaaaaaaaaaa0/x" => 1,
  (1, _, null) => 2,
  (2, r, null) if r == "/local/nocol/aaaaaaaaaaaaaaaaaaaaaaaaaaaaaa1" => 3,
  _ => never()
};
size <- select step { s@ 1 => s ~ {width: 30, height: 6}, _ => never() };
cur <- select step { s@ 2 => s ~ `Down(1), _ => never() };
let done = select step { s@ 3 => s ~ "[srow] [spath]", _ => never() };
let result = b
"##,
        60,
        6,
    )
    .await?;
    done_reaches(&mut h, "/local/nocol/aaaaaaaaaaaaaaaaaaaaaaaaaaaaaa1 null").await
}

/// Scrolling a row slot onto an unpublished cell does not display the
/// previous cell's throttled value.
#[tokio::test(flavor = "multi_thread")]
async fn a_browser_does_not_leak_throttled_value_across_scroll() -> Result<()> {
    let mut h = TuiTestHarness::with_viewport(
        r##"
use tui::{Tui, browser::{MoveCursor, browser}};
let clock = sys::time::timer(duration:20.ms, true)$;
let mut step = 0;
let mut n = 0;
n <- select step { 0 => clock ~ n + 1, _ => never() };
let pa = sys::net::publish("/local/thr/a/x", n);
let pb = sys::net::publish("/local/thr/b/x", 7);
let pc = sys::net::publish("/local/thr/c/y", 1);
let listed = sys::net::list_table("/local/thr")$;
let mut path: string = never();
path <- select (array::len(listed.rows), array::len(listed.columns)) {
  l@ (3, 2) => l ~ "/local/thr",
  _ => never()
};
let mut cur: MoveCursor = never();
let mut sel: [string, null] = never();
let b: Tui = browser(
  #rate: duration:250.ms,
  #size: {width: 40, height: 3},
  #cursor: cur,
  #selected_row: &mut sel,
  path
);
let row_c = select b {
  `Table(t) => {
    let rows = *t.rows;
    let r = (*(rows[1]$)).cells;
    "[r[0]$.content.spans]:[r[1]$.content.spans]:[r[2]$.content.spans]"
  },
  _ => never()
};
let row0_x = select b {
  `Table(t) => {
    let rows = *t.rows;
    "[(*(rows[0]$)).cells[1]$.content.spans]"
  },
  _ => never()
};
step <- select (step, sel$, row0_x, n) {
  (0, "/local/thr/a", v, m) if v != "#SUB" && m >= 2 => 1,
  (1, "/local/thr/b", _, _) => 2,
  (2, "/local/thr/c", _, _) => 3,
  _ => never()
};
cur <- select step { s@ 1 | s@ 2 => s ~ `Down(1), _ => never() };
let c_ready = uniq(select (step, row_c) {
  t@ (3, s) if str::ends_with(#sfx: ":1", s) => t ~ true,
  _ => never()
});
let wait = sys::time::timer(select c_ready { r@ true => r ~ duration:400.ms, _ => never() }, false)$;
let done = wait ~ row_c;
let result = b
"##,
        40,
        3,
    )
    .await?;
    h.watch("test::done").await?;
    h.wait_for(|h| Ok(matches!(h.get_watched("test::done"), Some(Value::String(_)))))
        .await?;
    assert_eq!(h.get_watched("test::done"), Some(&Value::from("c:#SUB:1")));
    Ok(())
}

/// An idle browser in Table mode stops re-emitting widths once measured.
#[tokio::test(flavor = "multi_thread")]
async fn an_idle_table_browser_settles_its_widths() -> Result<()> {
    let mut h = TuiTestHarness::with_viewport(
        r##"
use tui::{Tui, browser::browser};
let names = ["a", "b", "c"];
let pubs = array::map(names, |c| [
  sys::net::publish("/local/idle/row0/[c]", 1),
  sys::net::publish("/local/idle/row1/[c]", 2)
]);
let listed = sys::net::list_table("/local/idle")$;
let mut path: string = never();
path <- select (array::len(listed.rows), array::len(listed.columns)) {
  l@ (2, 3) => l ~ "/local/idle",
  _ => never()
};
let b: Tui = browser(#rate: duration:10.ms, #size: {width: 60, height: 6}, path);
let mut wf = 0;
wf <- select b { `Table(t) => (*t.widths) ~ wf + 1, _ => never() };
let t1 = sys::time::timer(path ~ duration:1300.ms, false)$;
let t2 = sys::time::timer(t1 ~ duration:2300.ms, false)$;
let before = t1 ~ wf;
let done = t2 ~ "[wf - before]";
let result = b
"##,
        60,
        6,
    )
    .await?;
    done_reaches(&mut h, "0").await
}

/// `form.handle` answers once per editing event instead of firing a second
/// time when the edited field's state update lands.
#[tokio::test]
async fn a_form_handle_answers_once_per_edited_key() -> Result<()> {
    let mut h = TuiTestHarness::new(
        r#"
use tui::{form::form, input_handler::{Event, input_handler}};
let mut out: Array<string> = [];
let mut answers = 0;
let f = form(#title: "t", #on_submit: |v| { out <- v; null }, [{label: "a", value: ""}]);
let handle = |e: Event| {
    let r = f.handle(e);
    answers <- (r ~ answers) + 1;
    r
};
let result = input_handler(#handle: &handle, &f.view)
"#,
    )
    .await?;
    h.watch("test::answers").await?;
    h.watch("test::out").await?;
    h.dispatch_events([ch('x'), ch('y'), key(KeyCode::Tab), key(KeyCode::Enter)]).await?;
    assert_eq!(h.get_watched("test::answers"), Some(&Value::I64(4)));
    assert_eq!(h.get_watched("test::out"), Some(&strings(&["xy"])));
    Ok(())
}
