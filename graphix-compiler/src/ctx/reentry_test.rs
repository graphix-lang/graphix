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
    let state = GXRt::new_state()?;
    let searched = state.reentry_searched();
    let (tx, mut rx) = mpsc::channel::<GPooled<Vec<GXEvent>>>(100);
    let gx = GXConfig::builder(state, tx).build()?.start().await?;
    let out = gx.compile(ArcStr::from(code.as_str())).await?.exprs.last().unwrap().id;
    loop {
        let Some(batch) = rx.recv().await else { bail!("the runtime stopped") };
        for e in batch.iter() {
            if let GXEvent::Updated(id, Value::I64(v)) = e
                && *id == out
                && *v == events + 1
            {
                return Ok(searched.load(Ordering::Relaxed));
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

#[test]
fn open_uses_union_merges_facts() -> Result<()> {
    use crate::{OpenUses, effects::LambdaFacts};

    let none = OpenUses::default();
    let pure = OpenUses { facts: Some(LambdaFacts::PURE), ..Default::default() };
    let stateful = OpenUses { facts: Some(LambdaFacts::STATEFUL), ..Default::default() };
    let io = OpenUses { facts: Some(LambdaFacts::IO), ..Default::default() };

    assert_eq!(none.union(&none).facts, None);
    assert_eq!(none.union(&pure).facts, Some(LambdaFacts::PURE));
    assert_eq!(pure.union(&none).facts, Some(LambdaFacts::PURE));
    assert_eq!(
        stateful.union(&io).facts,
        Some(LambdaFacts::STATEFUL.join(LambdaFacts::IO))
    );

    // Forked compile tasks that attach or refine `OpenUses::facts` preserve
    // those facts across `CompileCtx::join`.
    let mut state = GXRt::new_state()?;
    let lid = LambdaId::new();
    state.cx.open_uses.lock().insert(lid, OpenUses::default());
    let fork1 = state.cx.fork();
    let fork2 = state.cx.fork();
    fork1.open_uses.lock().insert(lid, stateful.clone());
    fork2.open_uses.lock().insert(lid, io.clone());
    state.cx.join(fork1);
    state.cx.join(fork2);
    assert_eq!(
        state.cx.open_uses.lock().get(&lid).and_then(|u| u.facts),
        Some(LambdaFacts::STATEFUL.join(LambdaFacts::IO))
    );

    let lid2 = LambdaId::new();
    let fork_a = state.cx.fork();
    let fork_b = state.cx.fork();
    fork_a.open_uses.lock().insert(lid2, OpenUses::default());
    fork_b.open_uses.lock().insert(lid2, stateful);
    state.cx.join(fork_a);
    state.cx.join(fork_b);
    assert_eq!(
        state.cx.open_uses.lock().get(&lid2).and_then(|u| u.facts),
        Some(LambdaFacts::STATEFUL)
    );
    Ok(())
}

/// A call whose own branch returns a direct callee (`own`, not `own()`) does
/// not walk or depend on the functions `own` captures.
#[tokio::test]
async fn direct_callee_does_not_search_captured_chain() -> Result<()> {
    let run_chain = |n: usize| async move {
        let mut s =
            String::from("{ type F = fn(x: i64) -> i64; let c0 = |x: i64| -> i64 x; ");
        for i in 1..n {
            s.push_str(&format!("let c{i} = |x: i64| -> i64 c{}(x) + 1; ", i - 1));
        }
        s.push_str(&format!(
            "let own: F = |x| select x > 1000000 {{ true => c{}(x), false => x }}; \
             let h = |open: bool, body: F, x: i64| -> i64 {{ \
                 let f = select x < 0 {{ true => own, false => body }}; \
                 select open {{ true => f(x), false => -1 }} \
             }}; \
             let mut n = 0; \
             n <- select n {{ k if k < 20 => k + 1, _ => never() }}; \
             h(true, |x| h(true, |x| x + 1, x), n) }}",
            n - 1
        ));
        let state = GXRt::new_state()?;
        let searched = state.reentry_searched();
        let (tx, mut rx) = mpsc::channel::<GPooled<Vec<GXEvent>>>(100);
        let gx = GXConfig::builder(state, tx).build()?.start().await?;
        let out = gx.compile(ArcStr::from(s.as_str())).await?.exprs.last().unwrap().id;
        loop {
            let Some(batch) = rx.recv().await else { bail!("the runtime stopped") };
            for e in batch.iter() {
                if let GXEvent::Updated(id, Value::I64(v)) = e
                    && *id == out
                    && *v == 21
                {
                    return Ok::<_, anyhow::Error>(searched.load(Ordering::Relaxed));
                }
            }
        }
    };

    let small = run_chain(10).await?;
    let large = run_chain(200).await?;
    assert!(small < 10, "expected direct callee not to walk captures, searched {small}");
    assert_eq!(small, large, "search grew with captured chain: {small} vs {large}");
    Ok(())
}
