//! A cycle whose batch the subscriber has not taken waits in its send
//! loop, servicing input there: a compile answered in that loop still
//! runs its init in the next cycle, and a set or a call received there
//! lands as soon as the subscriber takes the batch, unprompted.

use anyhow::{Context, Result};
use arcstr::literal;
use graphix_compiler::rt::{CompRes, GXConfig, GXEvent, GXHandle, GXRt};
use graphix_compiler::{
    Scope,
    expr::{ExprId, ModPath},
};
use netidx_value::{ValArray, Value};
use poolshark::global::GPooled;
use std::time::Duration;
use tokio::sync::mpsc;

type Batch = GPooled<Vec<GXEvent>>;

fn drain(mut rx: mpsc::Receiver<Batch>, out: mpsc::UnboundedSender<GXEvent>) {
    tokio::spawn(async move {
        while let Some(mut b) = rx.recv().await {
            for e in b.drain(..) {
                let _ = out.send(e);
            }
        }
    });
}

/// `40 + 2`, `k` and `40 + 3`, the first two (`let k = 7` with it)
/// compiled while the subscriber is drained or, under `stall`, while a
/// one-slot channel holds the last cycle's batch.
async fn values(stall: bool) -> Result<(Option<Value>, Option<Value>, Option<Value>)> {
    let ctx = GXRt::new_state()?;
    let (tx, rx) = mpsc::channel::<Batch>(1);
    let gx = GXConfig::builder(ctx, tx).build()?.start().await?;
    let (out_tx, mut out_rx) = mpsc::unbounded_channel();
    let mut rx = Some(rx);
    if !stall {
        drain(rx.take().unwrap(), out_tx.clone());
    }
    // the first fills the one-slot channel; the second parks in send_batch
    let _s1 = gx.compile(literal!("1")).await?;
    gx.wait_idle().await?;
    if let Some(rx) = &rx {
        assert_eq!(rx.len(), 1, "first batch did not fill the channel");
    }
    let before = gx.control().cycles();
    let _s2 = gx.compile(literal!("2")).await?;
    gx.get_env().await?;
    if let Some(rx) = &rx {
        assert_eq!(rx.len(), 1, "channel did not stay full");
        assert_eq!(
            gx.control().cycles(),
            before + 1,
            "second cycle did not enter send_batch"
        );
    }
    let k = gx.compile(literal!("let k = 7")).await?;
    let c = gx.compile(literal!("40 + 2")).await?;
    if let Some(rx) = rx.take() {
        drain(rx, out_tx.clone());
    }
    gx.wait_idle().await?;
    let r = gx.compile(literal!("k")).await?;
    let d = gx.compile(literal!("40 + 3")).await?;
    let (cid, rid, did) = (c.exprs[0].id, r.exprs[0].id, d.exprs[0].id);
    gx.wait_idle().await?;
    let (mut cv, mut rv, mut dv) = (None, None, None);
    let deadline = tokio::time::sleep(Duration::from_secs(3));
    tokio::pin!(deadline);
    while cv.is_none() || rv.is_none() || dv.is_none() {
        tokio::select! {
            _ = &mut deadline => break,
            e = out_rx.recv() => match e {
                Some(GXEvent::Updated(id, v)) if id == cid => cv = Some(v),
                Some(GXEvent::Updated(id, v)) if id == rid => rv = Some(v),
                Some(GXEvent::Updated(id, v)) if id == did => dv = Some(v),
                Some(_) => (),
                None => break,
            }
        }
    }
    drop((k, c, r, d, _s1, _s2));
    Ok((cv, rv, dv))
}

#[tokio::test(flavor = "multi_thread", worker_threads = 2)]
async fn a_compile_in_the_send_loop_keeps_its_init() -> Result<()> {
    let want = (Some(Value::I64(42)), Some(Value::I64(7)), Some(Value::I64(43)));
    assert_eq!(values(false).await?, want);
    assert_eq!(values(true).await?, want);
    Ok(())
}

/// A runtime with a one-slot subscriber channel that can be left full so
/// the runtime parks inside `send_batch`.
struct Rig {
    gx: GXHandle,
    rx: mpsc::Receiver<Batch>,
    _held: Vec<CompRes>,
}

impl Rig {
    async fn new() -> Result<Self> {
        let ctx = GXRt::new_state()?;
        let (tx, rx) = mpsc::channel::<Batch>(1);
        let gx = GXConfig::builder(ctx, tx).build()?.start().await?;
        Ok(Self { gx, rx, _held: Vec::new() })
    }

    /// Wait for the runtime to become idle while draining its channel.
    async fn settle(&mut self) -> Result<()> {
        let idle = self.gx.wait_idle();
        tokio::pin!(idle);
        loop {
            tokio::select! {
                r = &mut idle => {
                    r?;
                    break;
                }
                _ = self.rx.recv() => (),
            }
        }
        while self.rx.try_recv().is_ok() {}
        Ok(())
    }

    async fn bind(&self, name: &str) -> Result<graphix_compiler::rt::Ref> {
        let env = self.gx.get_env().await?;
        self.gx.compile_ref_by_name(&env, &Scope::root(), &ModPath::from([name])).await
    }

    /// Fill the one-slot channel and confirm a second cycle is parked in
    /// `send_batch`.
    async fn stall(&mut self) -> Result<()> {
        self._held.push(self.gx.compile(literal!("1")).await?);
        self.gx.wait_idle().await?;
        assert_eq!(self.rx.len(), 1, "channel is not full after first batch");
        let before = self.gx.control().cycles();
        self._held.push(self.gx.compile(literal!("2")).await?);
        self.gx.get_env().await?;
        assert_eq!(self.rx.len(), 1, "channel did not remain full");
        assert_eq!(
            self.gx.control().cycles(),
            before + 1,
            "runtime did not enter send_batch"
        );
        Ok(())
    }

    /// Drain batches with nothing else sent to the runtime until `id`
    /// produces a value.
    async fn next_for(&mut self, id: ExprId) -> Result<Value> {
        tokio::time::timeout(Duration::from_secs(5), async {
            while let Some(mut b) = self.rx.recv().await {
                for e in b.drain(..) {
                    if let GXEvent::Updated(i, v) = e
                        && i == id
                    {
                        return Ok(v);
                    }
                }
            }
            anyhow::bail!("subscriber channel closed before {id:?} updated")
        })
        .await
        .context("timed out waiting for unprompted update")?
    }
}

#[tokio::test]
async fn a_set_in_the_send_loop_lands_unprompted() -> Result<()> {
    let mut rig = Rig::new().await?;
    let _m = rig.gx.compile(literal!("let x = 0")).await?;
    let m2 = rig.gx.compile(literal!("x")).await?;
    let xid = m2.exprs[0].id;
    rig.settle().await?;
    let r = rig.bind("x").await?;
    rig.stall().await?;
    rig.gx.set(r.bid, Value::I64(5))?;
    rig.gx.get_env().await?;
    assert_eq!(rig.rx.len(), 1, "channel drained before resume");
    assert_eq!(rig.next_for(xid).await?, Value::I64(5));
    Ok(())
}

#[tokio::test]
async fn a_call_in_the_send_loop_lands_unprompted() -> Result<()> {
    let mut rig = Rig::new().await?;
    let _m = rig.gx.compile(literal!("let h = |x: i64| -> i64 x + 1")).await?;
    rig.settle().await?;
    let r = rig.bind("h").await?;
    let c = rig.gx.compile_callable(r.last.clone().context("h has no value")?).await?;
    rig.settle().await?;
    rig.stall().await?;
    c.call(ValArray::from_iter_exact([Value::I64(5)].into_iter())).await?;
    rig.gx.get_env().await?;
    assert_eq!(rig.rx.len(), 1, "channel drained before resume");
    assert_eq!(rig.next_for(c.expr).await?, Value::I64(6));
    Ok(())
}

/// A `NotifyIdle` whose verdict finds the subscriber's channel full is
/// answered once the subscriber makes room, with nothing else to wake
/// the runtime.
#[tokio::test(flavor = "multi_thread", worker_threads = 2)]
async fn an_idle_owed_to_a_full_channel_arrives_when_it_drains() -> Result<()> {
    let ctx = GXRt::new_state()?;
    let (tx, mut rx) = mpsc::channel::<Batch>(1);
    let gx = GXConfig::builder(ctx, tx).build()?.start().await?;
    let _c = gx.compile(literal!("1")).await?;
    gx.wait_idle().await?;
    assert_eq!(rx.len(), 1, "batch did not fill the channel");
    gx.notify_idle()?;
    assert!(
        tokio::time::timeout(Duration::from_millis(50), gx.wait_idle()).await.is_err(),
        "wait_idle resolved while GXEvent::Idle was owed to a full channel"
    );
    assert_eq!(rx.len(), 1);
    let idle = tokio::time::timeout(Duration::from_secs(3), async {
        while let Some(mut b) = rx.recv().await {
            if b.drain(..).any(|e| matches!(e, GXEvent::Idle)) {
                return true;
            }
        }
        false
    })
    .await;
    assert_eq!(idle.ok(), Some(true), "GXEvent::Idle never arrived");
    Ok(())
}
