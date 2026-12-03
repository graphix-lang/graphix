//! A check asked for types records every checked node's span and type,
//! including lambda definition-check bodies, defaults, and nested lambdas.

use anyhow::Result;
use arcstr::literal;
use graphix_compiler::{CFlag, expr::Load};
use graphix_package_core::testing::{TestCtx, config};
use tokio::sync::mpsc;

const PROGRAM: &str = "\
let f = |#d: i64 = 10, x: i64| -> i64 { let g = |y: i64| y + d; g(x) + 100 };
let s = \"a\";
(f(2), s)";

#[tokio::test(flavor = "multi_thread")]
async fn a_check_records_the_types_it_decided() -> Result<()> {
    let (tx, mut rx) = mpsc::channel(1000);
    let drain = tokio::spawn(async move { while rx.recv().await.is_some() {} });
    let ctx = TestCtx::start(
        config(tx, crate::TEST_REGISTER, vec![], |_| {})?
            .flags(CFlag::FusionDisabled.into()),
    )
    .await?;
    let r = ctx.rt.check_with_types(Load::Text(literal!(PROGRAM)), vec![], None).await?;
    let at = |line: i32, column: i32| {
        r.ide
            .expr_types
            .iter()
            .filter(|s| s.pos.line == line && s.pos.column == column)
            .map(|s| s.typ.to_string())
            .collect::<Vec<_>>()
    };
    assert!(at(3, 1).contains(&"(i64, string)".to_string()), "{:?}", at(3, 1));
    assert!(at(3, 2).contains(&"i64".to_string()), "the call: {:?}", at(3, 2));
    assert!(at(2, 9).contains(&"string".to_string()), "{:?}", at(2, 9));
    // labeled default `10`, nested lambda body `y + d`, and outer lambda body `g(x) + 100`
    assert!(at(1, 20).contains(&"i64".to_string()), "default: {:?}", at(1, 20));
    assert!(at(1, 58).contains(&"i64".to_string()), "nested body: {:?}", at(1, 58));
    assert!(at(1, 65).contains(&"i64".to_string()), "outer body: {:?}", at(1, 65));
    ctx.shutdown().await;
    drain.abort();
    Ok(())
}
