//! The book's TUI examples run: each renders through a few cycles, and
//! the interactive ones answer a scripted key sequence.

use super::{ch, key};
use crate::testing::TuiTestHarness;
use anyhow::{Context, Result, bail};
use crossterm::event::{Event, KeyCode};
use futures::{StreamExt, stream};
use ratatui::style::Color;
use std::{fs, path::PathBuf};

const VIEWPORT: (u16, u16) = (80, 24);

fn examples_dir() -> PathBuf {
    PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("../../book/src/examples/tui")
}

async fn harness_with_prefix(name: &str, prefix: &str) -> Result<TuiTestHarness> {
    let path = examples_dir().join(format!("{name}.gx"));
    let src = fs::read_to_string(&path).with_context(|| path.display().to_string())?;
    let code = format!("{prefix}\nlet result = {{\n{src}\n}}");
    TuiTestHarness::with_register(&code, crate::TEST_REGISTER, VIEWPORT.0, VIEWPORT.1)
        .await
        .with_context(|| format!("example {name}"))
}

async fn harness(name: &str) -> Result<TuiTestHarness> {
    harness_with_prefix(name, "").await
}

fn shows(h: &mut TuiTestHarness, text: &str) -> Result<bool> {
    Ok(h.render_lines()?.iter().any(|l| l.contains(text)))
}

/// `name` draws a first frame: some examples wait on a timer or a netidx
/// listing, and one whose program settles without drawing one fails at once.
async fn renders(name: &str) -> Result<()> {
    let mut h = harness(name).await?;
    h.drain().await?;
    h.render()?;
    while h.render_lines()?.iter().all(|l| l.trim().is_empty()) {
        h.await_update().await.context("draws nothing")?;
        h.render()?;
    }
    Ok(())
}

/// Every example renders, several at once: each runtime runs on a thread of
/// its own.
#[tokio::test(flavor = "multi_thread")]
async fn every_example_renders() -> Result<()> {
    let mut names = vec![];
    for e in fs::read_dir(examples_dir())? {
        let p = e?.path();
        if p.extension().is_some_and(|x| x == "gx") {
            names.push(p.file_stem().unwrap().to_string_lossy().into_owned())
        }
    }
    assert!(names.len() >= 60, "examples dir looks wrong: {} files", names.len());
    let mut failures: Vec<String> = stream::iter(names)
        .map(|name| async move {
            renders(&name).await.err().map(|e| format!("{name}: {e:#}"))
        })
        .buffer_unordered(8)
        .filter_map(|failed| async move { failed })
        .collect()
        .await;
    failures.sort();
    if !failures.is_empty() {
        bail!("{} example(s) failed:\n{}", failures.len(), failures.join("\n"))
    }
    Ok(())
}

#[tokio::test(flavor = "multi_thread")]
async fn scroll_paragraph_pages() -> Result<()> {
    let mut h = harness("scroll_paragraph").await?;
    h.drain().await?;
    assert!(shows(&mut h, "Line 1")?);
    h.dispatch_event(key(KeyCode::Down)).await?;
    assert!(!shows(&mut h, "Line 1 ")? && shows(&mut h, "Line 2")?);
    h.dispatch_event(key(KeyCode::End)).await?;
    assert!(shows(&mut h, "Line 100")?);
    h.dispatch_event(key(KeyCode::PageUp)).await?;
    assert!(shows(&mut h, "Line 90")?);
    h.dispatch_event(key(KeyCode::PageDown)).await?;
    assert!(shows(&mut h, "Line 100")? && !shows(&mut h, "Line 90")?);
    Ok(())
}

#[tokio::test(flavor = "multi_thread")]
async fn scroll_list_follows_the_selection() -> Result<()> {
    let mut h = harness("scroll_list").await?;
    h.drain().await?;
    h.dispatch_events((0..23).map(|_| key(KeyCode::Down))).await?;
    assert!(shows(&mut h, "Item 1 ")? && shows(&mut h, "Item 24")?);
    h.dispatch_event(key(KeyCode::Down)).await?;
    assert!(!shows(&mut h, "Item 1 ")? && shows(&mut h, "Item 25")?);
    assert_eq!(h.render()?[(0, VIEWPORT.1 - 1)].bg, Color::Yellow);
    Ok(())
}

#[tokio::test(flavor = "multi_thread")]
async fn list_interactive_selects() -> Result<()> {
    let mut h = harness("list_interactive").await?;
    h.drain().await?;
    h.dispatch_events([key(KeyCode::Down), key(KeyCode::Down)]).await?;
    assert!(shows(&mut h, "▶ Cherry")?);
    h.dispatch_event(key(KeyCode::End)).await?;
    assert!(shows(&mut h, "▶ Grape")?);
    Ok(())
}

#[tokio::test(flavor = "multi_thread")]
async fn overlay_modal_opens_and_closes() -> Result<()> {
    let mut h = harness("overlay_modal").await?;
    h.drain().await?;
    assert!(!shows(&mut h, "modal, Esc closes")?);
    h.dispatch_event(ch('o')).await?;
    assert!(shows(&mut h, "modal, Esc closes")?);
    h.dispatch_event(key(KeyCode::Esc)).await?;
    assert!(!shows(&mut h, "modal, Esc closes")?);
    Ok(())
}

#[tokio::test(flavor = "multi_thread")]
async fn input_basic_counts() -> Result<()> {
    let mut h = harness("input_basic").await?;
    h.drain().await?;
    h.dispatch_events([key(KeyCode::Up), key(KeyCode::Up), key(KeyCode::Up)]).await?;
    h.dispatch_event(key(KeyCode::Down)).await?;
    assert_eq!(h.render_lines()?[0].trim(), "2");
    Ok(())
}

#[tokio::test(flavor = "multi_thread")]
async fn input_conditional_gates_the_editor() -> Result<()> {
    let mut h = harness("input_conditional").await?;
    h.drain().await?;
    h.dispatch_event(ch('x')).await?;
    assert!(shows(&mut h, "press e to edit: ")?);
    h.dispatch_events([ch('e'), ch('h'), ch('e')]).await?;
    assert!(shows(&mut h, "editing: he")?);
    h.dispatch_event(key(KeyCode::Esc)).await?;
    assert!(shows(&mut h, "press e to edit: he")?);
    Ok(())
}

#[tokio::test(flavor = "multi_thread")]
async fn input_line_edit_saves() -> Result<()> {
    let mut h = harness("input_line_edit").await?;
    h.drain().await?;
    h.dispatch_events("hi".chars().map(|c| ch(c))).await?;
    h.dispatch_event(key(KeyCode::Enter)).await?;
    assert!(shows(&mut h, "saved: hi")?);
    h.dispatch_event(Event::Paste("pasted".into())).await?;
    h.dispatch_event(key(KeyCode::Enter)).await?;
    assert!(shows(&mut h, "saved: pasted")?);
    Ok(())
}

#[tokio::test(flavor = "multi_thread")]
async fn input_form_submits() -> Result<()> {
    let mut h = harness("input_form").await?;
    h.drain().await?;
    h.dispatch_event(ch('f')).await?;
    assert!(shows(&mut h, "Your name")?);
    h.dispatch_events("Ada".chars().map(|c| ch(c))).await?;
    h.dispatch_event(key(KeyCode::Tab)).await?;
    h.dispatch_events("Lovelace".chars().map(|c| ch(c))).await?;
    h.dispatch_event(key(KeyCode::Enter)).await?;
    assert!(shows(&mut h, "hello Ada Lovelace")?);
    assert!(!shows(&mut h, "Your name")?);
    Ok(())
}

#[tokio::test(flavor = "multi_thread")]
async fn tabs_navigation_moves() -> Result<()> {
    let mut h = harness("tabs_navigation").await?;
    h.drain().await?;
    assert!(h.render_lines()?[2].starts_with("│Overview"));
    h.dispatch_event(key(KeyCode::Right)).await?;
    assert!(h.render_lines()?[2].starts_with("│Items"));
    Ok(())
}

#[tokio::test(flavor = "multi_thread")]
async fn block_focus_tabs() -> Result<()> {
    let mut h = harness("block_focus").await?;
    h.drain().await?;
    let borders = |h: &mut TuiTestHarness| -> Result<(Color, Color)> {
        let buf = h.render()?;
        Ok((buf[(0, 0)].fg, buf[(VIEWPORT.0 / 2, 0)].fg))
    };
    assert_eq!(borders(&mut h)?, (Color::Red, Color::Yellow));
    h.dispatch_event(key(KeyCode::Tab)).await?;
    assert_eq!(borders(&mut h)?, (Color::Yellow, Color::Red));
    h.dispatch_event(key(KeyCode::Tab)).await?;
    assert_eq!(borders(&mut h)?, (Color::Red, Color::Yellow));
    Ok(())
}

#[tokio::test(flavor = "multi_thread")]
async fn layout_nested_focus_scrolls_to_the_last_line() -> Result<()> {
    let mut h = harness("layout_nested_focus").await?;
    h.drain().await?;
    assert!(shows(&mut h, "1 I've got")?);
    h.dispatch_event(key(KeyCode::Tab)).await?;
    h.dispatch_events((0..60).map(|_| key(KeyCode::Down))).await?;
    let lines = h.render_lines()?;
    let at = |n: usize| lines.iter().position(|l| l.contains(&format!("│{n} I've got")));
    assert!(at(50).is_some() && at(49).is_none(), "{lines:#?}");
    Ok(())
}

#[tokio::test(flavor = "multi_thread")]
async fn input_vim_edits_and_leaves_insert_mode() -> Result<()> {
    let mut h = harness("input_vim").await?;
    h.drain().await?;
    assert!(shows(&mut h, "`Normal: ")?);
    h.dispatch_events([ch('i'), ch('h'), ch('i'), key(KeyCode::Esc)]).await?;
    assert!(shows(&mut h, "`Normal: hi")?);
    Ok(())
}

#[tokio::test(flavor = "multi_thread")]
async fn input_focus_cycles_panes() -> Result<()> {
    let mut h = harness("input_focus").await?;
    h.drain().await?;
    assert_eq!(h.render()?[(0, 0)].symbol(), "┌");
    h.dispatch_event(key(KeyCode::Tab)).await?;
    assert_ne!(h.render()?[(0, 0)].symbol(), "┌");
    assert!(h.render_lines()?[0].contains('┌'));
    h.dispatch_event(key(KeyCode::BackTab)).await?;
    assert_eq!(h.render()?[(0, 0)].symbol(), "┌");
    Ok(())
}

#[tokio::test(flavor = "multi_thread")]
async fn input_propagation_routes_outer_then_inner() -> Result<()> {
    let mut h = harness("input_propagation").await?;
    h.drain().await?;
    assert!(shows(&mut h, "nothing yet")?);
    h.dispatch_event(ch('a')).await?;
    assert!(shows(&mut h, "outer took a")?);
    h.dispatch_event(ch('b')).await?;
    assert!(shows(&mut h, "inner took b")?);
    Ok(())
}

#[tokio::test(flavor = "multi_thread")]
async fn input_raw_shows_key_codes() -> Result<()> {
    let mut h = harness("input_raw").await?;
    h.drain().await?;
    assert!(shows(&mut h, "no key yet")?);
    h.dispatch_event(ch('x')).await?;
    assert!(shows(&mut h, "`Char(\"x\")")?);
    Ok(())
}

#[tokio::test(flavor = "multi_thread")]
async fn layout_focus_cycles_borders() -> Result<()> {
    let mut h = harness("layout_focus").await?;
    h.drain().await?;
    assert_eq!(h.render()?[(0, 1)].symbol(), "│");
    h.dispatch_event(key(KeyCode::Tab)).await?;
    assert_ne!(h.render()?[(0, 1)].symbol(), "│");
    assert_eq!(h.render()?[(20, 1)].symbol(), "│");
    h.dispatch_events([key(KeyCode::Tab), key(KeyCode::Tab)]).await?;
    assert_eq!(h.render()?[(0, 1)].symbol(), "│");
    Ok(())
}

#[tokio::test(flavor = "multi_thread")]
async fn overview_state_cycles_selection() -> Result<()> {
    let mut h = harness("overview_state").await?;
    h.drain().await?;
    assert!(shows(&mut h, "> Item 1")?);
    h.dispatch_event(key(KeyCode::Down)).await?;
    assert!(shows(&mut h, "> Item 2")?);
    h.dispatch_events([key(KeyCode::Down), key(KeyCode::Down)]).await?;
    assert!(shows(&mut h, "> Item 1")?);
    Ok(())
}

#[tokio::test(flavor = "multi_thread")]
async fn paragraph_scrollable_scrolls_down_and_up() -> Result<()> {
    let mut h = harness("paragraph_scrollable").await?;
    h.drain().await?;
    assert!(shows(&mut h, "│1: I have got")?);
    h.dispatch_event(key(KeyCode::Down)).await?;
    assert!(!shows(&mut h, "│1: I have got")? && shows(&mut h, "│2: I have got")?);
    h.dispatch_event(key(KeyCode::Up)).await?;
    assert!(shows(&mut h, "│1: I have got")?);
    Ok(())
}

#[tokio::test(flavor = "multi_thread")]
async fn table_interactive_moves_selection() -> Result<()> {
    let mut h = harness("table_interactive").await?;
    h.drain().await?;
    assert_eq!(h.render()?[(1, 2)].bg, Color::Yellow);
    assert_ne!(h.render()?[(1, 3)].bg, Color::Yellow);
    h.dispatch_event(key(KeyCode::Down)).await?;
    assert_ne!(h.render()?[(1, 2)].bg, Color::Yellow);
    assert_eq!(h.render()?[(1, 3)].bg, Color::Yellow);
    h.dispatch_event(key(KeyCode::Up)).await?;
    assert_eq!(h.render()?[(1, 2)].bg, Color::Yellow);
    Ok(())
}

#[tokio::test(flavor = "multi_thread")]
async fn browser_navigation_drills_into_listing() -> Result<()> {
    let mut h = harness_with_prefix(
        "browser_navigation",
        r#"
let p1 = sys::net::publish("/local/ex_nav/alpha", 1);
let p2 = sys::net::publish("/local/ex_nav/beta", 2);
"#,
    )
    .await?;
    h.wait_for(|h| shows(h, "local")).await?;
    h.dispatch_event(key(KeyCode::Enter)).await?;
    h.wait_for(|h| shows(h, "ex_nav")).await?;
    h.dispatch_event(key(KeyCode::Enter)).await?;
    h.wait_for(|h| Ok(shows(h, "alpha")? && shows(h, "beta")?)).await?;
    h.dispatch_event(key(KeyCode::Down)).await?;
    assert!(shows(&mut h, "beta")?);
    Ok(())
}

#[tokio::test(flavor = "multi_thread")]
async fn browser_commands_runs_command_and_navigates_back() -> Result<()> {
    let mut h = harness_with_prefix(
        "browser_commands",
        r#"
let p1 = sys::net::publish("/local/ex_cmd/alpha", 1);
"#,
    )
    .await?;
    h.wait_for(|h| shows(h, "local")).await?;
    h.dispatch_event(key(KeyCode::Enter)).await?;
    h.wait_for(|h| shows(h, "ex_cmd")).await?;
    h.dispatch_event(key(KeyCode::Enter)).await?;
    h.wait_for(|h| shows(h, "alpha")).await?;
    h.dispatch_events([
        ch(':'),
        ch('b'),
        ch('a'),
        ch('d'),
        ch('x'),
        key(KeyCode::Backspace),
    ])
    .await?;
    assert!(shows(&mut h, ":bad")?);
    h.dispatch_event(key(KeyCode::Enter)).await?;
    h.wait_for(|h| shows(h, "invalid command bad")).await?;
    h.dispatch_event(key(KeyCode::Backspace)).await?;
    h.wait_for(|h| shows(h, "ex_cmd")).await?;
    Ok(())
}
