//! A call's answer comes after the writes its handler made: a control
//! that waits on the answer sees the handler's write first.

use anyhow::{Context, Result};
use compact_str::{CompactString, format_compact};
use graphix_compiler::rt::{GXConfig, GXEvent, GXHandle, GXRt};
use graphix_compiler::{Scope, expr::ModPath};
use netidx_value::{ValArray, Value};
use poolshark::global::GPooled;
use tokio::sync::mpsc;

type Batch = GPooled<Vec<GXEvent>>;

/// The updates of `v` and of the call's answer, in the order they
/// arrive, after one answered call of `h` with "a".
async fn heard(code: &'static str) -> Result<Vec<CompactString>> {
    let ctx = GXRt::new_state()?;
    let (tx, mut rx) = mpsc::channel::<Batch>(100);
    let gx: GXHandle = GXConfig::builder(ctx, tx).build()?.start().await?;
    let m = gx.compile(arcstr::ArcStr::from(code)).await?;
    let vid = m.exprs.last().context("no result expression")?.id;
    gx.wait_idle().await?;
    let env = gx.get_env().await?;
    let h = gx.compile_ref_by_name(&env, &Scope::root(), &ModPath::from(["h"])).await?;
    let h = gx.compile_callable(h.last.clone().context("h has no value")?).await?;
    gx.wait_idle().await?;
    while rx.try_recv().is_ok() {}
    h.call_answered(ValArray::from_iter([Value::from("a")]))?;
    gx.wait_idle().await?;
    let mut order = vec![];
    while let Ok(mut b) = rx.try_recv() {
        for e in b.drain(..) {
            match e {
                GXEvent::Updated(i, v) if i == vid => {
                    order.push(format_compact!("write {v}"))
                }
                GXEvent::Updated(i, v) if i == h.answer => {
                    order.push(format_compact!("answer {v}"))
                }
                _ => (),
            }
        }
    }
    Ok(order)
}

#[tokio::test]
async fn a_handlers_write_comes_before_its_answer() -> Result<()> {
    let order = heard("let mut v = \"\"; let h = |s: string| v <- s; v").await?;
    assert_eq!(order, ["write \"a\"", "answer null"]);
    Ok(())
}

#[tokio::test]
async fn a_handlers_multiple_writes_to_one_variable_come_before_its_answer() -> Result<()>
{
    let order =
        heard("let mut v = \"\"; let h = |s: string| { v <- s; v <- \"[s]!\"; s }; v")
            .await?;
    assert_eq!(order, ["write \"a\"", "write \"a!\"", "answer \"a\""]);
    Ok(())
}

#[tokio::test]
async fn a_handler_that_writes_nothing_answers() -> Result<()> {
    let order = heard("let v = \"\"; let h = |s: string| s; v").await?;
    assert_eq!(order, ["answer \"a\""]);
    Ok(())
}
