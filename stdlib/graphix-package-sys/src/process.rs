use ahash::AHashMap;
use anyhow::Result;
use arcstr::ArcStr;
use compact_str::format_compact;
use graphix_derive::builtin;
use graphix_package_core::Calls;
use netidx_activation::process::{Job, Spawned, spawn as os_spawn, stop_proc};
use netidx_derive::{FromValue, IntoValue};
use netidx_value::{FromValue as _, Value};
use poolshark::local::LPooled;
use std::{
    process::{ExitStatus as StdExitStatus, Stdio as ProcessStdio},
    sync::OnceLock,
    time::Duration,
};
use tokio::{
    process::Command,
    sync::{mpsc, oneshot, watch},
};
use triomphe::Arc;

use crate::{StreamKind, wrap_child_stderr, wrap_child_stdin, wrap_child_stdout};

type Status = Option<Result<ExitStatusValue, ArcStr>>;

struct KillReq {
    grace: Duration,
    done: oneshot::Sender<()>,
}

/// Handle to a supervised child. The child itself is owned by a spawned
/// task ([`own_child`]) — kill requests travel over `ctl`, the exit
/// status arrives on the watch. Dropping the last handle closes `ctl`,
/// which is the kill-on-drop signal.
struct ManagedProc {
    pid: i64,
    ctl: mpsc::UnboundedSender<KillReq>,
    status_rx: watch::Receiver<Status>,
}

impl std::fmt::Debug for ManagedProc {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("ManagedProc").field("pid", &self.pid).finish()
    }
}

impl ManagedProc {
    /// Stop the child: graceful signal, `grace` to comply, hard kill as
    /// the backstop (`stop_proc`). Resolves after the child is dead. A
    /// closed channel or dropped ack means the child already exited —
    /// a no-op, matching "kill if still running".
    async fn kill(&self, grace: Duration) {
        let (done, ack) = oneshot::channel();
        if self.ctl.send(KillReq { grace, done }).is_ok() {
            let _ = ack.await;
        }
    }
}

/// The task that owns the child. All mutable access lives here: `wait`
/// and kill requests are serialized by the select loop, so there is no
/// lock and no polling. Biased: an exited child wins a race with a kill
/// request (the kill acks as a no-op from the drain loop).
async fn own_child(
    mut spawned: Spawned,
    kill_on_drop: bool,
    status_tx: watch::Sender<Status>,
    mut ctl: mpsc::UnboundedReceiver<KillReq>,
) {
    let publish = |status: Result<std::process::ExitStatus>| {
        let status = match status {
            Ok(s) => Ok(s.into()),
            Err(e) => Err(ArcStr::from(format_compact!("{e}").as_str())),
        };
        let _ = status_tx.send(Some(status));
    };
    loop {
        tokio::select! {
            biased;
            status = spawned.wait() => {
                publish(status);
                break;
            }
            req = ctl.recv() => match req {
                Some(KillReq { grace, done }) => {
                    stop_proc(&mut spawned, grace).await;
                    let _ = done.send(());
                }
                None => {
                    // Every handle dropped; a wait still pending gets the
                    // status once the child has gone.
                    if kill_on_drop {
                        stop_proc(&mut spawned, Duration::ZERO).await;
                    }
                    publish(spawned.wait().await);
                    return;
                }
            },
        }
    }
    while let Some(KillReq { done, .. }) = ctl.recv().await {
        let _ = done.send(());
    }
}

#[derive(Debug, Clone)]
pub(crate) struct ProcValue {
    inner: Arc<ManagedProc>,
}

graphix_package_core::impl_abstract_arc!(
    ProcValue,
    static PROC_WRAPPER = "sys::process::Proc"
);

#[derive(Debug, Clone, IntoValue)]
#[value(shape = "graphix_compiler::rep::GraphixShape")]
pub(crate) struct ExitStatusValue {
    code: Option<i64>,
    success: bool,
}

impl From<StdExitStatus> for ExitStatusValue {
    fn from(status: StdExitStatus) -> Self {
        Self { code: status.code().map(i64::from), success: status.success() }
    }
}

#[derive(Debug, Clone, Copy, FromValue)]
#[value(shape = "graphix_compiler::rep::GraphixShape")]
enum Stdio {
    Pipe,
    Inherit,
    Null,
}

#[derive(Debug, FromValue)]
#[value(shape = "graphix_compiler::rep::GraphixShape")]
struct StdioConfig {
    stdin: Stdio,
    stdout: Stdio,
    stderr: Stdio,
}

#[derive(Debug, FromValue)]
#[value(shape = "graphix_compiler::rep::GraphixShape")]
pub(crate) struct SpawnOptions {
    command: ArcStr,
    args: Vec<ArcStr>,
    cwd: Option<ArcStr>,
    clear_env: bool,
    env: LPooled<AHashMap<ArcStr, Option<ArcStr>>>,
    stdio: StdioConfig,
    kill_on_drop: bool,
}

#[derive(Debug, IntoValue)]
#[value(shape = "graphix_compiler::rep::GraphixShape")]
pub(crate) struct ChildBundle {
    proc: ProcValue,
    pid: i64,
    stdin: Option<Value>,
    stdout: Option<Value>,
    stderr: Option<Value>,
}

fn stdio_to_process(stdio: Stdio) -> ProcessStdio {
    match stdio {
        Stdio::Pipe => ProcessStdio::piped(),
        Stdio::Inherit => ProcessStdio::inherit(),
        Stdio::Null => ProcessStdio::null(),
    }
}

fn apply_env(cmd: &mut Command, mut env: LPooled<AHashMap<ArcStr, Option<ArcStr>>>) {
    for (key, val) in env.drain() {
        match val {
            Some(val) => {
                cmd.env(&*key, &*val);
            }
            None => {
                cmd.env_remove(&*key);
            }
        }
    }
}

/// The one [`Job`] `kill_on_drop` children are assigned to. On Windows
/// this is a `KILL_ON_JOB_CLOSE` job object, so those children die with
/// the graphix process even if it crashes; a no-op handle on unix.
/// `kill_on_drop: false` children are spawned OUTSIDE the job so they
/// may outlive the graphix process on every platform. A raced double
/// init drops the loser's empty job harmlessly.
static JOB: OnceLock<Job> = OnceLock::new();

fn job() -> Result<&'static Job> {
    if let Some(job) = JOB.get() {
        return Ok(job);
    }
    let job = Job::new()?;
    Ok(JOB.get_or_init(|| job))
}

fn spawn_child(opts: SpawnOptions) -> Result<ChildBundle> {
    let mut cmd = Command::new(&*opts.command);
    // the runtime's end drops the child with the task that owns it
    cmd.kill_on_drop(opts.kill_on_drop);
    cmd.args(opts.args.iter().map(|s| &**s));
    if let Some(cwd) = opts.cwd {
        cmd.current_dir(&*cwd);
    }
    if opts.clear_env {
        cmd.env_clear();
    }
    apply_env(&mut cmd, opts.env);
    cmd.stdin(stdio_to_process(opts.stdio.stdin));
    cmd.stdout(stdio_to_process(opts.stdio.stdout));
    cmd.stderr(stdio_to_process(opts.stdio.stderr));

    let job = if opts.kill_on_drop { Some(job()?) } else { None };
    let mut spawned = os_spawn(cmd, job)?;
    let pid =
        spawned.id().ok_or_else(|| anyhow::anyhow!("child process has no OS pid"))?
            as i64;
    let stdin = spawned.take_stdin().map(|s| wrap_child_stdin(StreamKind::writer(s)));
    let stdout = spawned.take_stdout().map(|s| wrap_child_stdout(StreamKind::reader(s)));
    let stderr = spawned.take_stderr().map(|s| wrap_child_stderr(StreamKind::reader(s)));
    let (status_tx, status_rx) = watch::channel(None);
    let (ctl, ctl_rx) = mpsc::unbounded_channel();
    tokio::spawn(own_child(spawned, opts.kill_on_drop, status_tx, ctl_rx));
    let proc = ProcValue { inner: Arc::new(ManagedProc { pid, ctl, status_rx }) };

    Ok(ChildBundle { proc, pid, stdin, stdout, stderr })
}

#[derive(IntoValue)]
#[value(shape = "graphix_compiler::rep::GraphixShape")]
pub(crate) enum ProcessError {
    ProcessError(ArcStr),
}

impl ProcessError {
    fn msg(s: impl AsRef<str>) -> Self {
        Self::ProcessError(ArcStr::from(s.as_ref()))
    }
}

#[builtin(cancel_safe = false)]
pub(crate) async fn sys_process_spawn(
    options: Value,
) -> std::result::Result<ChildBundle, ProcessError> {
    let opts = SpawnOptions::from_value(options)
        .map_err(|e| ProcessError::msg(format_compact!("{e}")))?;
    spawn_child(opts).map_err(|e| ProcessError::msg(format_compact!("spawn failed: {e}")))
}

#[builtin(calls = Calls::Latest)]
pub(crate) async fn sys_process_wait(
    proc: ProcValue,
) -> std::result::Result<ExitStatusValue, ProcessError> {
    // the status alone: a pending wait does not keep a dropped child alive
    let mut status = proc.inner.status_rx.clone();
    drop(proc);
    let result = status
        .wait_for(|status| status.is_some())
        .await
        .map_err(|e| ProcessError::msg(format_compact!("status channel closed: {e}")))?
        .clone()
        .expect("wait_for predicate guarantees status");
    result.map_err(ProcessError::ProcessError)
}

#[builtin]
pub(crate) async fn sys_process_kill(grace: Duration, proc: ProcValue) -> () {
    proc.inner.kill(grace).await;
}

#[builtin]
pub(crate) fn sys_process_pid(proc: &ProcValue) -> i64 {
    proc.inner.pid
}
