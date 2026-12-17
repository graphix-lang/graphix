use super::*;
use crate::rt::{
    GXRt,
    debug::{
        Client, Debugger,
        proto::{Command, Reply},
    },
};
use arcstr::literal;
use tokio::time::timeout;

/// Pins `c-debug-05`: while held (`pause`), `GX::run` stops polling bounded
/// `var_watches` channels so backpressure holds until `continue`.
#[tokio::test(flavor = "multi_thread", worker_threads = 2)]
async fn held_runtime_does_not_poll_watch_channel() -> Result<()> {
    static VAR_BATCH: std::sync::LazyLock<Pool<Vec<(BindId, Value)>>> =
        std::sync::LazyLock::new(|| Pool::new(8, 64));

    let ctx = GXRt::new_state()?;
    let (tx, mut rx) = tmpsc::channel(64);
    let gx = GXConfig::builder(ctx, tx).build()?.start().await?;
    let comp = gx.compile(literal!("let n = 0;\nn")).await?;
    let out = comp.exprs.last().unwrap().id;
    let n_id =
        comp.env.lookup_bind(&ModPath::root(), &ModPath::from_iter(["n"]))?.unwrap().1.id;

    // Wait for initial 0 delivery
    loop {
        let batch = timeout(Duration::from_secs(5), rx.recv()).await?.unwrap();
        if batch
            .iter()
            .any(|e| matches!(e, GXEvent::Updated(id, Value::I64(0)) if *id == out))
        {
            break;
        }
    }

    let (mut wtx, wrx) = futures::channel::mpsc::channel(2);
    gx.with_ctx(move |ctx| ctx.rt.watch_var(wrx)).await?;

    let debugger = Debugger::new(gx.clone());
    let (ours, theirs) = tokio::io::duplex(1 << 16);
    let served = tokio::spawn(async move { debugger.serve(theirs).await });
    let mut client = Client::connect(ours).await?;
    assert!(matches!(client.request(Command::Pause).await?, Reply::Paused { .. }));

    let mut filled = 0usize;
    for i in 1..=16i64 {
        let mut batch = VAR_BATCH.take();
        batch.push((n_id, Value::I64(i)));
        match wtx.try_send(batch) {
            Ok(()) => filled += 1,
            Err(e) if e.is_full() => break,
            Err(e) => bail!("unexpected watch error: {e}"),
        }
    }
    assert!(filled <= 4, "bounded watch channel should saturate, filled {filled}");

    // Round-trip a debugger command while paused; channel must remain full
    assert!(
        matches!(client.request(Command::Info).await?, Reply::Info { info } if info.held)
    );
    let mut probe = VAR_BATCH.take();
    probe.push((n_id, Value::I64(999)));
    assert!(
        wtx.try_send(probe).is_err_and(|e| e.is_full()),
        "held runtime must not drain watch channels"
    );

    assert!(matches!(client.request(Command::Continue).await?, Reply::Running));
    loop {
        let batch = timeout(Duration::from_secs(5), rx.recv()).await?.unwrap();
        if batch.iter().any(
            |e| matches!(e, GXEvent::Updated(id, Value::I64(v)) if *id == out && *v >= 1),
        ) {
            break;
        }
    }

    drop(wtx);
    drop(client);
    let _ = served.await?;
    drop(comp);
    gx.shutdown().await;
    Ok(())
}
