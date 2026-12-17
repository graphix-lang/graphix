use super::*;
use graphix_compiler::expr::ExprId;

#[tokio::test]
async fn ordinary_updates_complete_synchronously() -> Result<()> {
    let mut h = TuiTestHarness::new(
        r#"
use tui::{block::block, input_handler::input_handler, layout::{child, layout},
    overlay::{layer, overlay}, scrollbar::scrollbar, tabs::tabs, text::text};
let leaf = text(&"body");
let handle = |e: tui::input_handler::Event| e ~ `Continue;
let result = layout(&[
    child(#constraint: `Fill(1), overlay(#layers: &[layer(
        tabs(&[(tui::line("tab"), input_handler(#handle: &handle, &scrollbar(&block(&leaf))))])
    )], leaf)),
    child(#constraint: `Fill(1), tui::gauge::gauge(&0.5))
])
"#,
    )
    .await?;
    let value = Value::Null;
    assert!(h.screen.root.handle_update(ExprId::new(), &value)?.is_none());
    h.render()?;
    Ok(())
}
#[tokio::test]
async fn an_initial_exit_reaches_a_later_display() -> Result<()> {
    let h =
        TuiTestHarness::new("tui::exit(null); let result = tui::text::text(&\"hello\")")
            .await?;
    let (stop, stopped) = tokio::sync::oneshot::channel();
    h.f.gx
        .with_ctx(move |ctx| {
            ctx.libstate.get_or_default::<TuiControl>().install_stop(None, stop);
        })
        .await?;
    tokio::time::timeout(testing::HANG_GUARD, stopped).await???;
    Ok(())
}

#[tokio::test]
async fn exit_never_returns_a_value() -> Result<()> {
    TuiTestHarness::new(
        "let n: i64 = tui::exit(never()); let result = tui::text::text(&\"[n]\")",
    )
    .await?;
    Ok(())
}
