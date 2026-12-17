use super::*;
use crate::testing::DEFAULT_REGISTER;
use graphix_package_core::testing::Fixture;

#[tokio::test]
async fn unchanged_data_delivery_skips_reconcile() -> Result<()> {
    let (f, value) = Fixture::new(
        r#"use tui::barchart::{bar, bar_chart, bar_group};
let g = bar_group([bar(&1)]);
let data = [g];
let result = bar_chart(&data)"#,
        DEFAULT_REGISTER,
        |_| {},
    )
    .await?;
    let (_, [inner]) = graphix_compiler::rep::variant(&value).unwrap() else {
        unreachable!()
    };
    let p = Props::compile(&f.gx, inner).await?;
    let data_ref = f.gx.compile_field(inner, "data").await?;
    let mut w = BarChartW { gx: f.gx.clone(), p, data_ref, data: vec![] };
    let same = w.data_ref.last.clone().unwrap();
    w.set_data(same.clone()).await?;
    let id = w.data_ref.id;
    assert!(w.handle_update(id, &same)?.is_none());
    let empty = Value::Array(netidx::protocol::valarray::ValArray::default());
    assert!(w.handle_update(id, &empty)?.is_some());
    Ok(())
}
