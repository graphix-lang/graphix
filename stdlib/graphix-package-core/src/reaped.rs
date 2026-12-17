use arcstr::ArcStr;
use std::{
    fmt::Debug,
    sync::atomic::{AtomicUsize, Ordering as SyncOrdering},
    time::Duration,
};
use tokio::sync::Notify;

/// How long a TLS handshake may take before the stream is dropped: the
/// standard TCP timeout. rustls has no clock of its own, so a peer that
/// goes quiet mid-handshake would otherwise hold its socket and task until
/// it hung up.
pub const TLS_HANDSHAKE_TIMEOUT: Duration = Duration::from_secs(120);

/// Program arguments stored in LibState. Index 0 is the script filename.
#[derive(Default, Clone)]
pub struct ProgramArgs(pub Vec<ArcStr>);

/// How `sys::exit` ends a program, seeded into `ctx.libstate` by an
/// embedder that ends in order (a display cleared, its runtime stopped)
/// and then exits with the code. Without one the runtime ends the process
/// after the program's last cycle. The request is made inside the
/// program's last cycle (`Control::exit`), which may still be running when
/// it arrives: the runtime is idle (`GXHandle::wait_idle`) once that
/// cycle's batch is sent.
#[derive(Clone)]
pub struct ExitRequest(
    triomphe::Arc<parking_lot::Mutex<Option<tokio::sync::oneshot::Sender<i32>>>>,
);

impl ExitRequest {
    pub fn new() -> (Self, tokio::sync::oneshot::Receiver<i32>) {
        let (tx, rx) = tokio::sync::oneshot::channel();
        (Self(triomphe::Arc::new(parking_lot::Mutex::new(Some(tx)))), rx)
    }

    /// Ask to exit with `code`. A program already exiting keeps its first
    /// code, and one whose embedder no longer listens has been dropped by
    /// it: the process is the embedder's to end.
    pub fn request(&self, code: i32) {
        if let Some(tx) = self.0.lock().take() {
            let _ = tx.send(code);
        }
    }
}

/// Embedder-provided netidx configuration for `sys::net` (and any
/// other library that wants netidx), seeded into `ctx.libstate` before
/// package registration. Absent → `Internal`.
#[derive(Clone)]
pub enum NetConfig {
    /// Use these pre-built handles.
    Ready {
        publisher: netidx::publisher::Publisher,
        subscriber: netidx::subscriber::Subscriber,
    },
    /// Build from a netidx config + auth on first use.
    Config {
        config: netidx::config::Config,
        auth: netidx::publisher::DesiredAuth,
        bind: Option<netidx::publisher::BindCfg>,
    },
    /// Load a config + auth on first use, then build as `Config` does. A
    /// load that fails fails that use; the next one loads again.
    Load {
        load: std::sync::Arc<
            dyn Fn() -> anyhow::Result<(
                    netidx::config::Config,
                    netidx::publisher::DesiredAuth,
                )> + Send
                + Sync,
        >,
        bind: Option<netidx::publisher::BindCfg>,
    },
    /// Process-internal netidx (resolver + pub/sub) built on demand.
    Internal,
}

impl std::fmt::Debug for NetConfig {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            Self::Ready { .. } => write!(f, "Ready"),
            Self::Config { config, auth, bind } => f
                .debug_struct("Config")
                .field("config", config)
                .field("auth", auth)
                .field("bind", bind)
                .finish(),
            Self::Load { bind, .. } => {
                f.debug_struct("Load").field("bind", bind).finish()
            }
            Self::Internal => write!(f, "Internal"),
        }
    }
}

/// Optional embedder-seeded netidx tuning. `publish` bounds the publish
/// flusher's batch commit: a subscriber that doesn't consume updates
/// within the timeout is dropped; `None` uses `sys::net`'s finite default.
#[derive(Debug, Clone)]
pub struct NetTimeouts {
    pub publish: Option<Duration>,
}

/// A value whose drop runs on a blocking thread, when there is a runtime:
/// dropping the last handle to a database flushes and syncs (sled's log,
/// a WAL checkpoint), which must never stall a cycle.
///
/// The exit waits for the reaps still in flight ([`await_reaps`]) so that
/// what a value does as it dies is done before the process is gone.
pub struct Reaped<T: Send + 'static>(std::mem::ManuallyDrop<T>);

impl<T: Send + 'static> Reaped<T> {
    pub fn new(t: T) -> Self {
        Self(std::mem::ManuallyDrop::new(t))
    }
}

impl<T: Send + 'static> std::ops::Deref for Reaped<T> {
    type Target = T;

    fn deref(&self) -> &T {
        &self.0
    }
}

thread_local! {
    /// Set while this thread reaps, or spawns a reap: a reap the value
    /// holds drops in place. A spawn on a pool shutting down drops its
    /// closure under the pool's lock, where a second spawn would deadlock.
    static REAPING: std::cell::Cell<bool> = const { std::cell::Cell::new(false) };
}

/// Runs `f` with [`REAPING`] set, restoring it after.
fn reaping<U>(f: impl FnOnce() -> U) -> U {
    let outer = REAPING.replace(true);
    let r = f();
    REAPING.set(outer);
    r
}

impl<T: Send + 'static> Drop for Reaped<T> {
    fn drop(&mut self) {
        // SAFETY: the value is not touched again
        let t = unsafe { std::mem::ManuallyDrop::take(&mut self.0) };
        match tokio::runtime::Handle::try_current() {
            Ok(rt) if !REAPING.get() => {
                let reap = REAPS.count(t);
                reaping(|| drop(rt.spawn_blocking(move || reaping(|| drop(reap)))))
            }
            _ => drop(t),
        }
    }
}

/// The reaps this process has spawned that have not finished, and the wake
/// for the count reaching zero. Process-wide on purpose: the process is what
/// is exiting, and what a value does as it dies belongs to that exit.
struct Reaps {
    outstanding: AtomicUsize,
    drained: Notify,
}

static REAPS: Reaps =
    Reaps { outstanding: AtomicUsize::new(0), drained: Notify::const_new() };

impl Reaps {
    /// Count `t` as a reap that has been spawned but has not finished.
    fn count<T>(&'static self, t: T) -> Reap<T> {
        self.outstanding.fetch_add(1, SyncOrdering::AcqRel);
        (t, Outstanding(self))
    }
}

/// One reap counted as outstanding until it drops.
struct Outstanding(&'static Reaps);

impl Drop for Outstanding {
    fn drop(&mut self) {
        if self.0.outstanding.fetch_sub(1, SyncOrdering::AcqRel) == 1 {
            self.0.drained.notify_waiters();
        }
    }
}

/// A spawned reap: its value and its count of itself. The value drops first
/// and the count after, whether the pool ran the spawn or cancelled it with
/// the pool — a cancelled spawn drops its value all the same, and a reap that
/// never answered would otherwise hold the exit to its bound.
type Reap<T> = (T, Outstanding);

/// Wait for every reap this process has spawned to finish. What a blocking
/// thread is otherwise stuck in — a read that never returns — is not part of
/// this and the exit does not wait for it.
pub async fn await_reaps() {
    loop {
        if REAPS.outstanding.load(SyncOrdering::Acquire) == 0 {
            return;
        }
        let drained = REAPS.drained.notified();
        tokio::pin!(drained);
        // the waiter is registered before the count is read again, so a reap
        // answering between the two cannot pass without waking us
        drained.as_mut().enable();
        if REAPS.outstanding.load(SyncOrdering::Acquire) == 0 {
            return;
        }
        drained.await;
    }
}

impl<T: Send + 'static> Debug for Reaped<T> {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "Reaped<{}>", std::any::type_name::<T>())
    }
}
