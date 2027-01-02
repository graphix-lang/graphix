//! The watched run of [`crate::Pair::Watched`]: the program with a
//! debugger session attached that watches every binding its author wrote
//! (`design/debugger.md`). A debugger that changes what a program
//! computes is a bug, so the run's trace is held to the plain run's.

use anyhow::{Result, bail};
use compact_str::format_compact;
use graphix_compiler::rt::{
    GXHandle,
    debug::{
        Client, Debugger,
        proto::{Command, Outcome, Reply},
    },
};
use poolshark::local::LPooled;
use std::{collections::HashSet, time::Duration};
use tokio::{io::DuplexStream, sync::oneshot, task::JoinHandle};

type DebugClient = Client<DuplexStream>;

/// A debugger session paused ahead of a load on a persistent runtime.
pub(crate) struct PausedWatcher {
    served: JoinHandle<Result<()>>,
    client: DebugClient,
}

impl Drop for PausedWatcher {
    fn drop(&mut self) {
        self.served.abort();
    }
}

impl PausedWatcher {
    /// Connect a debugger session to `rt` and pause it before the next load.
    pub(crate) async fn connect(rt: &GXHandle) -> Result<Self> {
        let (ours, theirs) = tokio::io::duplex(1 << 16);
        let debugger = Debugger::new(rt.clone());
        let served = tokio::spawn(async move { debugger.serve(theirs).await });
        let mut client = Client::connect(ours).await?;
        client.request(Command::Pause).await?;
        Ok(Self { served, client })
    }

    /// Watch every binding the loaded program wrote and resume the runtime.
    pub(crate) async fn watch_all(self) -> Result<Watcher> {
        let (served, client) = self.into_parts();
        install_watches(served, client).await
    }

    /// Advance the paused runtime by one cycle and wait for it to pause again.
    pub(crate) async fn step_one(&mut self) -> Result<()> {
        self.client.request(Command::Step { cycles: None }).await?;
        self.client.request(Command::Wait).await?;
        Ok(())
    }

    /// Resume the runtime without watching (when a load failed) and detach.
    pub(crate) async fn resume(self) -> bool {
        let (served, mut client) = self.into_parts();
        let ok = client.request(Command::Continue).await.is_ok();
        drop(client);
        let detached = matches!(
            tokio::time::timeout(Duration::from_secs(1), served).await,
            Ok(Ok(Ok(())))
        );
        ok && detached
    }

    fn into_parts(self) -> (JoinHandle<Result<()>>, DebugClient) {
        let this = std::mem::ManuallyDrop::new(self);
        // SAFETY: `this` is not dropped, so moving both fields out once is sound.
        unsafe { (std::ptr::read(&this.served), std::ptr::read(&this.client)) }
    }
}

/// A session watching a program, ended when this is dropped.
pub(crate) struct Watcher {
    served: JoinHandle<Result<()>>,
    heard: JoinHandle<Result<DebugClient>>,
    stop: Option<oneshot::Sender<()>>,
    watch_ids: Vec<u64>,
    /// The session found a binding of the program's to watch.
    watching: bool,
}

impl Drop for Watcher {
    fn drop(&mut self) {
        self.served.abort();
        self.heard.abort()
    }
}

impl Watcher {
    /// What went wrong in the session while the program ran, where
    /// something did: the service or its client ended by an error or a
    /// panic, or the program `ran` and the session had found nothing of
    /// it to watch (a subject that compiles binds its result, fused or
    /// not). A session still open, or one the program's end closed, is
    /// well.
    pub(crate) async fn failed(mut self, ran: bool) -> Option<String> {
        if ran && !self.watching {
            return Some("the session listed none of the program's bindings".into());
        }
        if self.served.is_finished() {
            match (&mut self.served).await {
                Ok(Ok(())) => (),
                Ok(Err(e)) => return Some(format!("the session's service: {e:#}")),
                Err(e) => return Some(format!("the session's service died: {e}")),
            }
        }
        if self.heard.is_finished() {
            match (&mut self.heard).await {
                Ok(Ok(_)) => (),
                Ok(Err(e)) => return Some(format!("the session's client: {e:#}")),
                Err(e) => return Some(format!("the session's client died: {e}")),
            }
        }
        None
    }

    /// Stop draining events, remove every watch installed by this session so
    /// a persistent runtime starts clean for the next program, and check for
    /// session failures. Returns `(failure, clean_detach)`.
    pub(crate) async fn finish_unwatching(mut self, ran: bool) -> (Option<String>, bool) {
        if ran && !self.watching {
            return (
                Some("the session listed none of the program's bindings".into()),
                false,
            );
        }
        if self.served.is_finished() {
            let err = match (&mut self.served).await {
                Ok(Ok(())) => None,
                Ok(Err(e)) => Some(format!("the session's service: {e:#}")),
                Err(e) => Some(format!("the session's service died: {e}")),
            };
            return (err, false);
        }
        if let Some(tx) = self.stop.take() {
            let _ = tx.send(());
        }
        let mut client =
            match tokio::time::timeout(Duration::from_secs(1), &mut self.heard).await {
                Ok(Ok(Ok(c))) => c,
                Ok(Ok(Err(e))) => {
                    return (Some(format!("the session's client: {e:#}")), false);
                }
                Ok(Err(e)) => {
                    return (Some(format!("the session's client died: {e}")), false);
                }
                Err(_) => return (None, false),
            };
        let mut clean = true;
        for watch in self.watch_ids.drain(..) {
            if client.request(Command::Unwatch { watch }).await.is_err() {
                clean = false;
                break;
            }
        }
        drop(client);
        let detached = matches!(
            tokio::time::timeout(Duration::from_secs(1), &mut self.served).await,
            Ok(Ok(Ok(())))
        );
        (None, clean && detached)
    }
}

/// Attach a session to `rt`, whose program is held before its first
/// cycle, watch every binding the program wrote, and let it run: each
/// cycle then looks at every watch, tells the session what fired, and
/// keeps its log, and the session prints each event for its client.
pub(crate) async fn watch_all(rt: &GXHandle) -> Result<Watcher> {
    let (ours, theirs) = tokio::io::duplex(1 << 16);
    let debugger = Debugger::new(rt.clone());
    let served = tokio::spawn(async move { debugger.serve(theirs).await });
    let client = Client::connect(ours).await?;
    install_watches(served, client).await
}

async fn install_watches(
    served: JoinHandle<Result<()>>,
    mut client: DebugClient,
) -> Result<Watcher> {
    let Reply::Bindings { bindings, .. } =
        client.request(Command::List { scope: None }).await?
    else {
        bail!("the debugger answered a list with something else")
    };
    let mut names: LPooled<HashSet<&str>> = LPooled::take();
    let mut watch_ids = Vec::new();
    for b in bindings.iter() {
        // a name covers every instance of it, where a watch takes that
        // many: else the one listed
        let named = match names.insert(b.name.as_str()) {
            true => client.ask(Command::Watch { target: b.name.clone() }).await?,
            false => continue,
        };
        let reply = match named {
            Outcome::Ok(r) => r,
            Outcome::Err(_) => {
                let target = format_compact!("#{}", b.id);
                client.request(Command::Watch { target }).await?
            }
        };
        if let Reply::Watching { watch, .. } = reply {
            watch_ids.push(watch);
        }
    }
    client.request(Command::Continue).await?;
    let (stop_tx, mut stop_rx) = oneshot::channel();
    let heard = tokio::spawn(async move {
        loop {
            tokio::select! {
                biased;
                _ = &mut stop_rx => break Ok(client),
                ev = client.event() => match ev? {
                    Some(_) => (),
                    None => break Ok(client),
                },
            }
        }
    });
    Ok(Watcher {
        served,
        heard,
        stop: Some(stop_tx),
        watch_ids,
        watching: !bindings.is_empty(),
    })
}
