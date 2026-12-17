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
    let mut w = ParagraphW { p: Props::compile(&f.gx, inner).await?, wrap_cache: None };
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
