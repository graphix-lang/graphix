use super::*;
use crate::testing::DEFAULT_REGISTER;
use graphix_package_core::testing::Fixture;

#[tokio::test]
async fn unchanged_items_delivery_skips_reconversion() -> Result<()> {
    let (f, value) = Fixture::new(
        r#"use tui::{line, list::list};
let items = [line("a"), line("b")];
let result = list(&items)"#,
        DEFAULT_REGISTER,
        |_| {},
    )
    .await?;
    let (_, [inner]) = graphix_compiler::rep::variant(&value).unwrap() else {
        unreachable!()
    };
    let mut w =
        ListW { p: Props::compile(&f.gx, inner).await?, state: ListState::default() };
    let id = w.p.items.r.id;
    let same = w.p.items.r.last.clone().unwrap();
    assert_eq!(w.p.items.t.as_ref().unwrap().len(), 2);
    w.p.items.t.as_mut().unwrap().clear();
    w.handle_update(id, &same)?;
    assert!(w.p.items.t.as_ref().unwrap().is_empty());
    let empty = Value::Array(netidx::protocol::valarray::ValArray::default());
    w.handle_update(id, &empty)?;
    w.handle_update(id, &same)?;
    assert_eq!(w.p.items.t.as_ref().unwrap().len(), 2);
    Ok(())
}
