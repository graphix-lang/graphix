use super::*;
use crate::rt::{GXConfig, GXEvent, GXRt};
use anyhow::{Result, bail};
use arcstr::ArcStr;
use compact_str::format_compact;
use netidx_value::Value;
use poolshark::global::GPooled;
use std::sync::atomic::Ordering;
use tokio::sync::mpsc;

/// The values searched for a function while a panel over `rows` rows, whose
/// callee is `callee` and whose ids are `id`, is drawn inside itself at `events` events.
async fn searched(callee: &str, id: &str, rows: usize, events: i64) -> Result<usize> {
    let table = |f: &str| {
        (1..rows).fold(format_compact!("[{{act: {f}, by: &{f}, id: {id}}}"), |s, _| {
            format_compact!("{s}, {{act: |x| x + 1, by: &leaf, id: {id}}}")
        }) + "]"
    };
    let code = format_compact!(
        r#"{{
            let k = 0;
            let ks = [0];
            let leaf = |x: i64| -> i64 x;
            let mut own: fn(x: i64) -> i64 = leaf;
            let fs = [leaf];
            let inner_rows = {};
            let panel = |rows, x: i64| -> i64 {{ let f = {callee}; f(x) }};
            let inner = |x: i64| -> i64 panel(inner_rows, x);
            let table = {};
            let mut n = 0;
            n <- select n {{ k if k < {events} => k + 1, _ => never() }};
            panel(table, n)
        }}"#,
        table("|x| x + 1"),
        table("inner"),
    );
    let before = SEARCHED.load(Ordering::Relaxed);
    let (tx, mut rx) = mpsc::channel::<GPooled<Vec<GXEvent>>>(100);
    let gx = GXConfig::builder(GXRt::new_state()?, tx).build()?.start().await?;
    let out = gx.compile(ArcStr::from(code.as_str())).await?.exprs.last().unwrap().id;
    loop {
        let Some(batch) = rx.recv().await else { bail!("the runtime stopped") };
        for e in batch.iter() {
            if let GXEvent::Updated(id, Value::I64(v)) = e
                && *id == out
                && *v == events + 1
            {
                return Ok(SEARCHED.load(Ordering::Relaxed) - before);
            }
        }
    }
}

/// A callee that may be the panel's own function or a row's is looked for in
/// the rows once, however many events there are.
#[tokio::test]
async fn an_event_does_not_search_the_arguments_again() -> Result<()> {
    const ROWS: usize = 50;
    for (callee, id) in [
        ("select rows[0] { error as _ => own, r => r.act }", "k"),
        ("select x < 0 { true => own, false => rows[0]$.act }", "k"),
        ("select x < 0 { true => inner_rows[0]$.act, false => rows[0]$.act }", "k"),
        ("select rows[0] { error as _ => own, r => r.act }", "&k"),
        ("select x < 0 { true => own, false => rows[0]$.act }", "&ks[0]"),
        ("select x < 0 { true => own, false => rows[0]$.act }", "&leaf"),
        ("select x < 0 { true => inner_rows[0]$.act, false => rows[0]$.act }", "&ks[0]"),
        ("select x < 0 { true => inner_rows[0]$.act, false => rows[0]$.act }", "&leaf"),
        ("select x < 0 { true => inner_rows[0]$.act, false => rows[0]$.act }", "&fs[0]"),
        ("select x < 0 { true => own, false => *(rows[0]$.by) }", "k"),
    ] {
        let few = searched(callee, id, ROWS, 5).await?;
        let many = searched(callee, id, ROWS, 50).await?;
        assert!(few >= ROWS, "{callee} over {id}: only {few} searched");
        assert_eq!(few, many, "{callee} over {id}");
    }
    Ok(())
}
