#![doc(
    html_logo_url = "https://graphix-lang.github.io/graphix/graphix-icon.svg",
    html_favicon_url = "https://graphix-lang.github.io/graphix/graphix-icon.svg"
)]
use ahash::AHashMap;
use anyhow::{Context, Result, anyhow, bail};
use arcstr::ArcStr;
use bytes::Bytes;
use derive_builder::Builder;
use enumflags2::BitFlags;
use graphix_compiler::rt::{
    CompExp, GXConfig, GXEvent, GXHandle, GXRt, ProgramImage, RegistrationImage,
};
use graphix_compiler::{
    CFlag, ExecState, FusionStats, StopCause,
    env::Env,
    expr::{
        CouldNotResolve, ExprId, ExprKind, FilesResolver, Load, ModPath, Origin,
        ResolverFactory, ResolverRef, Source, parser,
    },
    typ::TVal,
};
use graphix_package::{
    Cdc, CustomResult, MainThreadHandle, Package, SourcePackage,
    register_packages_with_source,
};
use graphix_package_core::{ProgramArgs, await_reaps};
use input::{InputReader, Read};
use netidx::publisher::Value;
use poolshark::{global::GPooled, local::LPooled};
use reedline::Signal;
use std::{
    future::Future,
    io::{self, IsTerminal, Write},
    ops::ControlFlow,
    pin::pin,
    time::Duration,
};
use tokio::{
    select,
    sync::{mpsc, oneshot},
};

mod cache;
use cache::Entry;
mod completion;
pub mod debug;
pub mod fmt;
mod input;
pub mod lsp_backend;

/// The shell's built-in package set: the stdlib packages this binary was
/// compiled with — and any external packages the package manager added to the
/// shell's `Cargo.toml` — auto-discovered by `graphix_package::packages!()`.
/// This is the default for `ShellBuilder::packages`; embedders append their own
/// with `ShellBuilder::add_packages`.
pub fn stdlib_packages() -> Vec<Box<dyn Package>> {
    graphix_package::packages!()
}

/// Print the script's fusion profile: the stats delta between `base`
/// (after the stdlib root loaded) and `after` (after the script compiled).
fn print_fusion_stats(base: &FusionStats, after: &FusionStats) {
    let attempted = after.attempted - base.attempted;
    let fused = after.fused - base.fused;
    let failed = &after.failed[base.failed.len()..];
    eprintln!("fusion: {fused} of {attempted} attempted regions fused");
    if !failed.is_empty() {
        eprintln!("blockers ({}):", failed.len());
    }
    let mut by_reason: LPooled<AHashMap<&str, usize>> = LPooled::take();
    for failure in failed {
        let reason = failure.reason.lines().next().unwrap_or("").trim_end();
        *by_reason.entry(reason).or_insert(0) += 1;
    }
    let mut sorted: LPooled<Vec<(&str, usize)>> =
        by_reason.iter().map(|(r, n)| (*r, *n)).collect();
    sorted.sort_by(|a, b| b.1.cmp(&a.1).then_with(|| a.0.cmp(b.0)));
    for (reason, n) in sorted.iter() {
        eprintln!("  {n}x {reason}");
    }
}

/// The argv[0] a program loaded from `source` names itself by: the script's
/// canonical path, or `netidx:` and the path.
fn argv0(source: &Load) -> Option<ArcStr> {
    match source {
        Load::File(p) => Some(arcstr::format!("{}", p.display())),
        Load::Netidx(p) => Some(arcstr::format!("netidx:{p}")),
        Load::Text(_) => None,
    }
}

/// Whether `line` parses to something other than empty/comment no-ops.
fn has_statements(line: &ArcStr) -> bool {
    let ori = Origin::new(None, Source::Unspecified, line.clone());
    !matches!(
        parser::parse(ori),
        Ok(exprs) if exprs.iter().all(|e| matches!(e.kind, ExprKind::NoOp))
    )
}

fn reset_message(cause: StopCause) -> &'static str {
    match cause {
        StopCause::Interrupt => "interrupted: the session was reset",
        StopCause::Stack => {
            "stack budget exceeded (GRAPHIX_STACK_BUDGET): the session was reset"
        }
        StopCause::Activations => {
            "activation budget exceeded (GRAPHIX_ACTIVATION_BUDGET): the session was reset"
        }
    }
}

enum Output {
    None,
    EmptyScript,
    Custom(Cdc),
    Text(CompExp),
}

impl Output {
    async fn from_expr(
        gx: &GXHandle,
        env: &Env,
        e: CompExp,
        run_on_main: &MainThreadHandle,
        packages: &[Box<dyn Package>],
    ) -> Result<Self> {
        let mut e = e;
        for (i, pkg) in packages.iter().enumerate() {
            let r = pkg.maybe_init_custom(gx, env, e, run_on_main).await;
            match r.context("initializing custom display")? {
                CustomResult::Custom(cdc) => {
                    Self::chosen(gx, packages, Some(i)).await;
                    return Ok(Self::Custom(cdc));
                }
                CustomResult::NotCustom(ret) => e = ret,
            }
        }
        Self::chosen(gx, packages, None).await;
        Ok(Self::Text(e))
    }

    /// Tell every package whose display, if any, shows the output.
    async fn chosen(gx: &GXHandle, packages: &[Box<dyn Package>], by: Option<usize>) {
        for (i, pkg) in packages.iter().enumerate() {
            pkg.output_chosen(gx, by == Some(i)).await
        }
    }

    async fn clear(&mut self) {
        if let Self::Custom(cdc) = self {
            cdc.custom.clear().await;
        }
        *self = Self::None;
    }

    /// Show an update; an error is the text output's, whose reader may
    /// have gone.
    async fn process_update(
        &mut self,
        env: &Env,
        id: ExprId,
        v: Value,
    ) -> io::Result<()> {
        match self {
            Self::None | Output::EmptyScript => Ok(()),
            Self::Custom(cdc) => Ok(cdc.custom.process_update(env, id, v).await),
            Self::Text(e) if e.id == id => {
                writeln!(
                    io::stdout().lock(),
                    "{}",
                    TVal { env: &env, typ: &e.typ, v: &v }
                )
            }
            Self::Text(_) => Ok(()),
        }
    }

    async fn batch_done(&mut self) {
        if let Self::Custom(cdc) = self {
            cdc.custom.batch_done().await
        }
    }

    /// Show every batch the runtime has sent, once `gx` has answered a
    /// request: every batch of the cycles before it is in the stream.
    async fn process_sent(
        &mut self,
        gx: &GXHandle,
        from_gx: &mut mpsc::Receiver<GPooled<Vec<GXEvent>>>,
        env: &mut Env,
        newenv: &mut Option<Env>,
    ) -> ControlFlow<Result<Option<i32>>> {
        let _ = gx.get_env().await;
        while let Ok(mut batch) = from_gx.try_recv() {
            self.process_batch(env, newenv, &mut batch).await?;
        }
        ControlFlow::Continue(())
    }

    /// Show every batch of a runtime whose program asked to exit, through
    /// the cycle that asked: it runs no cycle after that one and is idle
    /// once that cycle's batch is sent, which waits for the room made
    /// here. `Continue(false)` when the runtime stopped before that cycle
    /// ended.
    async fn process_exited(
        &mut self,
        gx: &GXHandle,
        from_gx: &mut mpsc::Receiver<GPooled<Vec<GXEvent>>>,
        env: &mut Env,
        newenv: &mut Option<Env>,
    ) -> ControlFlow<Result<Option<i32>>, bool> {
        let idle = gx.wait_idle();
        tokio::pin!(idle);
        let whole = loop {
            select! {
                biased;
                idle = &mut idle => break idle.is_ok(),
                batch = from_gx.recv() => match batch {
                    Some(mut batch) => self.process_batch(env, newenv, &mut batch).await?,
                    None => break false,
                },
            }
        };
        self.process_sent(gx, from_gx, env, newenv).await?;
        ControlFlow::Continue(whole)
    }

    /// Show what a piped session's runtime sends once the input has ended,
    /// until it is idle or `TEARDOWN_BOUND` has passed. The runtime is held
    /// in a send while the channel is full, so the room is made here as the
    /// idle answer is waited for. `Continue(Some(code))` when the program
    /// asked to exit, shown through the cycle that asked.
    // CR claude for claude: [bug/medium] A piped REPL ends at the first idle verdict
    // (`GXHandle::wait_idle`), and wait_idle reads a pending timer as idle. So a line's
    // timer-gated `sys::exit` never runs. `printf
    // 'sys::exit(sys::time::after_idle(duration:100.ms, 3))\n' | graphix` exits 0, and
    // so does `sys::exit(t ~ 4)` over a 300 ms timer. The same program run as a script
    // exits 3. book/src/shell.md promises that the end of piped input waits until "what
    // its lines started has run" and keeps the status a `sys::exit` among them asked
    // for. Decide whether a pending timer holds the end (bounded by TEARDOWN_BOUND,
    // e.g. a settle that counts timers), or say in the book that piped input ends at
    // idle. probe: design/review-2026-11-16/repro/shell-piped-timer-exit-lost.sh
    // (shell-01)
    // 2026-12-02 claude: Eric ruled (2026-12-02, D85 Q16.3a): keep piped REPL ending at
    // `wait_idle` and clarify `book/src/shell.md` that piped input ends at idle (does
    // not wait on pending timers).
    async fn process_ended(
        &mut self,
        gx: &GXHandle,
        from_gx: &mut mpsc::Receiver<GPooled<Vec<GXEvent>>>,
        exit: &mut Option<oneshot::Receiver<i32>>,
        env: &mut Env,
        newenv: &mut Option<Env>,
    ) -> ControlFlow<Result<Option<i32>>, Option<i32>> {
        let bound = tokio::time::sleep(TEARDOWN_BOUND);
        tokio::pin!(bound);
        let idle = gx.wait_idle();
        tokio::pin!(idle);
        loop {
            select! {
                biased;
                code = exit_requested(exit) => {
                    let Some(code) = code else { break };
                    let shown = tokio::time::timeout(
                        TEARDOWN_BOUND,
                        self.process_exited(gx, from_gx, env, newenv),
                    );
                    return match shown.await {
                        Ok(ControlFlow::Break(r)) => ControlFlow::Break(r),
                        Ok(ControlFlow::Continue(false)) => ControlFlow::Break(
                            Err(gx.stopped("graphix runtime is dead")),
                        ),
                        Ok(ControlFlow::Continue(true)) | Err(_) => {
                            ControlFlow::Continue(Some(code))
                        }
                    };
                }
                _ = &mut idle => break,
                _ = &mut bound => break,
                batch = from_gx.recv() => match batch {
                    Some(mut batch) => self.process_batch(env, newenv, &mut batch).await?,
                    None => break,
                },
            }
        }
        self.process_sent(gx, from_gx, env, newenv).await?;
        ControlFlow::Continue(exit.as_mut().and_then(|rx| rx.try_recv().ok()))
    }

    /// Show a batch of the runtime's events, following its env: `Break`
    /// ends the run, `Ok(None)` when stdout's reader has gone.
    async fn process_batch(
        &mut self,
        env: &mut Env,
        newenv: &mut Option<Env>,
        batch: &mut GPooled<Vec<GXEvent>>,
    ) -> ControlFlow<Result<Option<i32>>> {
        for e in batch.drain(..) {
            match e {
                GXEvent::Updated(id, v) => match self.process_update(env, id, v).await {
                    Ok(()) => (),
                    // the reader is done with the output
                    Err(e) if e.kind() == io::ErrorKind::BrokenPipe => {
                        return ControlFlow::Break(Ok(None));
                    }
                    Err(e) => return ControlFlow::Break(Err(e.into())),
                },
                GXEvent::Env(e) => {
                    *env = *e;
                    *newenv = Some(env.clone());
                }
                GXEvent::Idle => {
                    if let Self::Custom(cdc) = self {
                        cdc.custom.idle().await
                    }
                }
            }
        }
        self.batch_done().await;
        ControlFlow::Continue(())
    }
}

/// How long the end of the process waits for a runtime that is stopping,
/// shared by the two waits that make it up: for its task to end, and for the
/// blocking reaps that ending started (a value that finishes its work as it
/// drops, like a database's flush). Past this the process ends regardless.
/// Nothing else a blocking thread may be stuck in belongs to the teardown: a
/// read that never returns does not hold the exit.
pub const TEARDOWN_BOUND: Duration = Duration::from_secs(5);

/// The status a script ends with at either key: what a shell reports for
/// SIGINT.
const INTERRUPTED: i32 = 128 + 2;

/// The key that interrupts the runtime.
#[cfg(unix)]
const INTERRUPT_KEY: &str = "ctrl-\\";
#[cfg(windows)]
const INTERRUPT_KEY: &str = "ctrl-break";

/// A key the user pressed to stop something.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum Key {
    /// Ctrl-C: a REPL leaves the value display and gives the prompt
    /// back, keeping the session.
    Leave,
    /// The interrupt, Ctrl-\ (Ctrl-Break on Windows): a REPL replaces
    /// the runtime with a fresh one.
    Interrupt,
}

/// The keys a terminal in its usual mode sends as signals: Ctrl-C as
/// SIGINT and the interrupt as SIGQUIT, or on Windows as Ctrl-Break. A
/// raw reader (the line editor, a TUI) reads them as keys instead.
struct KeySignals {
    #[cfg(unix)]
    leave: tokio::signal::unix::Signal,
    #[cfg(unix)]
    interrupt: tokio::signal::unix::Signal,
    #[cfg(windows)]
    leave: tokio::signal::windows::CtrlC,
    #[cfg(windows)]
    interrupt: tokio::signal::windows::CtrlBreak,
}

impl KeySignals {
    fn new() -> Result<Self> {
        #[cfg(unix)]
        {
            use tokio::signal::unix::{SignalKind, signal};
            Ok(Self {
                leave: signal(SignalKind::interrupt())?,
                interrupt: signal(SignalKind::quit())?,
            })
        }
        #[cfg(windows)]
        {
            use tokio::signal::windows::{ctrl_break, ctrl_c};
            Ok(Self { leave: ctrl_c()?, interrupt: ctrl_break()? })
        }
    }

    async fn recv(&mut self) -> Option<Key> {
        tokio::select! {
            k = self.leave.recv() => k.map(|()| Key::Leave),
            k = self.interrupt.recv() => k.map(|()| Key::Interrupt),
        }
    }
}

/// Run `work`, which may wait on a busy runtime, telling each Ctrl-C
/// meanwhile that it stops nothing: the work's result, and the interrupt
/// if it came, once the work is done, which its stopped runtime makes soon.
async fn busy<T>(
    work: impl Future<Output = T>,
    keys: &mut mpsc::UnboundedReceiver<Key>,
) -> (T, Option<Key>) {
    let mut work = pin!(work);
    loop {
        select! {
            r = &mut work => break (r, None),
            key = keys.recv() => match key {
                Some(Key::Leave) => eprintln!(
                    "ctrl-c stops nothing while the runtime is busy; \
                     {INTERRUPT_KEY} interrupts it and resets the session"
                ),
                key => break ((&mut work).await, key),
            },
        }
    }
}

/// A runtime the shell runs and what the shell holds of it, the task
/// that hears its keys among them: a REPL's interrupt replaces it with a
/// fresh one. Its end stops the runtime and the key task, whichever way
/// the run ends: the key task holds a handle, so the runtime would
/// outlive the run. `abort()` breaks a cycle still spinning before
/// stopping the runtime; the tokio runtime's drop would block on it.
struct Session {
    gx: GXHandle,
    from_gx: mpsc::Receiver<GPooled<Vec<GXEvent>>>,
    /// Where `sys::exit` asks the shell to end; `None` once it asked or
    /// the runtime stopped.
    exit: Option<oneshot::Receiver<i32>>,
    keys: tokio::task::JoinHandle<()>,
    /// The debugger's socket, offered once the program has loaded: a
    /// session that attached before would ask a program that is not
    /// there yet.
    debug: Option<debug::Offered>,
}

impl Session {
    fn new(
        gx: GXHandle,
        from_gx: mpsc::Receiver<GPooled<Vec<GXEvent>>>,
        exit: oneshot::Receiver<i32>,
        mut signals: KeySignals,
        keys: &mpsc::UnboundedSender<Key>,
        script: bool,
    ) -> Self {
        // Armed before the first cycle: a program may wedge inside
        // `load_env`, before the input loop exists.
        let keys = {
            let (gx, keys) = (gx.clone(), keys.clone());
            tokio::spawn(async move {
                while let Some(key) = signals.recv().await {
                    if script || key == Key::Interrupt {
                        gx.interrupt();
                    }
                    if keys.send(key).is_err() {
                        break;
                    }
                }
            })
        };
        Self { gx, from_gx, exit: Some(exit), keys, debug: None }
    }

    fn stopped_by(&self) -> Option<StopCause> {
        self.gx.control().stopped_by()
    }

    /// Whether the interrupt stopped the runtime.
    fn interrupted(&self) -> bool {
        self.stopped_by() == Some(StopCause::Interrupt)
    }

    /// End the session. A custom display holds the terminal (or a window)
    /// until it is cleared, which needs nothing of the stopped runtime.
    /// The session gives up what it held as the runtime's task ends, and
    /// the work a last drop starts runs on this runtime, so it must stay up
    /// while that task is awaited. The two waits share the bound, so what
    /// is still blocked when it runs out (a read that never answers) is
    /// abandoned with the runtime.
    async fn finish(&mut self, output: &mut Output) {
        self.gx.abort();
        self.keys.abort();
        output.clear().await;
        let deadline = tokio::time::Instant::now() + TEARDOWN_BOUND;
        let _ = tokio::time::timeout_at(deadline, self.gx.ended()).await;
        let _ = tokio::time::timeout_at(deadline, await_reaps()).await;
    }
}

impl Drop for Session {
    fn drop(&mut self) {
        self.gx.abort();
        self.keys.abort();
    }
}

/// The code `sys::exit` asked for, or `None` when the runtime stopped
/// without asking; then never again.
async fn exit_requested(exit: &mut Option<oneshot::Receiver<i32>>) -> Option<i32> {
    let Some(rx) = exit else { return std::future::pending().await };
    let code = rx.await.ok();
    *exit = None;
    code
}

/// The signals that ask the process to end (SIGTERM, SIGHUP): the shell
/// stops as it would at Ctrl-D, so a display gives the terminal back.
/// The answer is the exit code a shell reports for the signal.
struct Terminated {
    #[cfg(unix)]
    term: tokio::signal::unix::Signal,
    #[cfg(unix)]
    hup: tokio::signal::unix::Signal,
}

impl Terminated {
    fn new() -> Result<Self> {
        #[cfg(unix)]
        {
            use tokio::signal::unix::{SignalKind, signal};
            Ok(Self {
                term: signal(SignalKind::terminate())?,
                hup: signal(SignalKind::hangup())?,
            })
        }
        #[cfg(not(unix))]
        Ok(Self {})
    }

    async fn recv(&mut self) -> Option<i32> {
        #[cfg(unix)]
        {
            tokio::select! {
                _ = self.term.recv() => Some(128 + 15),
                _ = self.hup.recv() => Some(128 + 1),
            }
        }
        #[cfg(not(unix))]
        futures::future::pending().await
    }
}

#[derive(Debug, Clone)]
pub enum Mode {
    /// Read input line by line from the user and compile/execute it.
    /// provide completion and print the value of the last expression
    /// as it executes. Ctrl-C gives the prompt back and keeps the
    /// session; the interrupt, Ctrl-\ (Ctrl-Break on Windows), idle or
    /// busy, replaces the runtime with a fresh one; Ctrl-D exits the shell.
    Repl,
    /// Load compile and execute a file. Print the value
    /// of the last expression in the file to stdout. Ctrl-C or the
    /// interrupt stops the program and exits the shell with status 130.
    Script(Load),
    /// Check that the specified file compiles but do not run it
    Check(Load),
}

impl Mode {
    /// What a debugger calls the program: the file it runs, by its real
    /// path, or where it was loaded from.
    fn program(&self) -> Option<ArcStr> {
        match self {
            Mode::Repl => None,
            Mode::Script(load) | Mode::Check(load) => match load {
                Load::File(file) => {
                    let real = std::fs::canonicalize(file);
                    let real = real.as_deref().unwrap_or(file);
                    Some(arcstr::format!("{}", real.display()))
                }
                Load::Netidx(path) => Some(arcstr::format!("netidx:{path}")),
                Load::Text(_) => None,
            },
        }
    }

    fn file_mode(&self) -> bool {
        match self {
            Self::Repl => false,
            Self::Script(_) | Self::Check(_) => true,
        }
    }
}

/// The embedder's context-setup hook — runs against each freshly
/// created [`ExecState`] before anything compiles: the first runtime's
/// and each one a REPL's interrupt starts. The place to seed package
/// libstate entries (the CLI seeds sys::net's `NetConfig` and
/// `NetTimeouts` here); embedders can do whatever they need.
pub type SetupContext = Box<dyn FnMut(&mut ExecState) + Send + 'static>;

/// What a run does with the session image cache.
#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
pub enum CacheMode {
    /// neither read nor write it
    Off,
    /// start from it, and write the entries it lacks
    #[default]
    On,
    /// write it and exit, for an installer that wants the first real
    /// run to be warm: an entry that cannot be written fails the run
    Warm,
}

#[derive(Builder)]
#[builder(pattern = "owned")]
pub struct Shell {
    /// do not run the users init module
    #[builder(default = "false")]
    no_init: bool,
    /// What the run does with the image cache.
    #[builder(default)]
    cache: CacheMode,
    /// Module resolvers searched after a script file's own directory and
    /// before the search path. The image cache cannot vouch for what they
    /// serve, so a shell given any writes and restores no program entry.
    #[builder(default)]
    module_resolvers: Vec<ResolverRef>,
    /// GRAPHIX_MODPATH `scheme:` -> resolver factory registrations
    /// (the CLI registers the sys package's `netidx:` factory)
    #[builder(default)]
    resolver_factories: ahash::AHashMap<ArcStr, ResolverFactory>,
    /// run against the freshly created context before compilation —
    /// see [`SetupContext`]
    #[builder(setter(strip_option), default)]
    setup_context: Option<SetupContext>,
    /// set the shell's mode
    #[builder(default = "Mode::Repl")]
    mode: Mode,
    /// Enable compiler flags, these will be ORed with the default set of flags
    /// for the mode.
    #[builder(default)]
    enable_flags: BitFlags<CFlag>,
    /// Disable compiler flags, these will be subtracted from the final set.
    /// (default_flags | enable_flags) - disable_flags
    #[builder(default)]
    disable_flags: BitFlags<CFlag>,
    /// after compiling a script, print its fusion profile (regions
    /// attempted/fused and the per-region blocker reasons) to stderr.
    /// The stdlib baseline is subtracted, so the profile covers the
    /// script alone.
    #[builder(default = "false")]
    fusion_stats: bool,
    /// program arguments to pass to the graphix script
    #[builder(default)]
    program_args: Vec<ArcStr>,
    /// Offer the program's debugger on this socket (a named pipe on
    /// Windows), which `graphix debug` attaches to
    /// ([`debug::socket_of`] is where it looks for a process).
    #[builder(setter(strip_option), default)]
    debug: Option<std::path::PathBuf>,
    /// Start the program held, to run when a debugger session continues
    /// or steps it. Set `debug` with it.
    #[builder(default = "false")]
    debug_wait: bool,
    /// The packages registered into the shell, in registration order. Each
    /// package is asked, at init, to register its builtins/modules, to supply a
    /// `main_program`, and (per displayed value) whether it has a custom
    /// display. Defaults to the built-in `stdlib_packages()`; replace with
    /// `packages` or extend with `add_packages`.
    #[builder(setter(custom), default = "stdlib_packages()")]
    packages: Vec<Box<dyn Package>>,
    /// On-disk Graphix packages (`--package [NAME=]DIR`): pure-Graphix
    /// packages loaded after compiled packages, or overrides of compiled-in
    /// packages' Graphix source.
    #[builder(default)]
    source_packages: Vec<SourcePackage>,
}

impl ShellBuilder {
    /// Replace the shell's package set entirely.
    pub fn packages(mut self, packages: Vec<Box<dyn Package>>) -> Self {
        self.packages = Some(packages);
        self
    }

    /// Append packages onto the default stdlib set — e.g.
    /// `graphix_package::packages!()` for an embedder's own `graphix-package-*`
    /// dependencies.
    pub fn add_packages(mut self, packages: Vec<Box<dyn Package>>) -> Self {
        self.packages.get_or_insert_with(stdlib_packages).extend(packages);
        self
    }
}

/// The cache a runtime's images go to, and the images it will send.
struct PendingImages {
    cache: cache::RegistrationCache,
    registration: Option<oneshot::Receiver<Result<Bytes>>>,
    program: Option<oneshot::Receiver<Result<ProgramImage>>>,
}

impl Shell {
    fn is_script(&self) -> bool {
        self.mode.file_mode() || self.packages.iter().any(|p| p.main_program().is_some())
    }

    async fn init(
        &mut self,
        sub: mpsc::Sender<GPooled<Vec<GXEvent>>>,
    ) -> Result<(GXHandle, oneshot::Receiver<i32>)> {
        let (config, exit, pending) = self.configure(sub)?;
        let handle = config.start().await.context("loading initial modules")?;
        self.store(pending).await?;
        Ok((handle, exit))
    }

    /// `--warm`: compile, write the cache's entries and run nothing.
    async fn warm(&mut self) -> Result<()> {
        let (sub, _) = mpsc::channel(1);
        let (config, _exit, pending) = self.configure(sub)?;
        let compiled = config.compile().await.context("loading initial modules");
        self.store(pending).await?;
        compiled
    }

    async fn store(&self, pending: Option<PendingImages>) -> Result<()> {
        let Some(PendingImages { cache, registration, program }) = pending else {
            return Ok(());
        };
        if let Some(rx) = registration {
            self.stored(Entry::Registration, rx.await, |i| cache.store_registration(&i))?;
        }
        if let Some(rx) = program {
            self.stored(Entry::Program, rx.await, |p| cache.store_program(&p))?;
        }
        Ok(())
    }

    fn configure(
        &mut self,
        sub: mpsc::Sender<GPooled<Vec<GXEvent>>>,
    ) -> Result<(GXConfig, oneshot::Receiver<i32>, Option<PendingImages>)> {
        if let Mode::Script(Load::File(p)) | Mode::Check(Load::File(p)) = &mut self.mode {
            *p = p.canonicalize().with_context(|| p.display().to_string())?;
        }
        let mut ctx = GXRt::new_state().context("creating graphix context")?;
        if let Some(setup) = &mut self.setup_context {
            setup(&mut ctx);
        }
        let (exit, exit_rx) = graphix_package_core::ExitRequest::new();
        ctx.libstate.set(exit);
        // argv[0] names the program: its file, or the binary a package's
        // embedded program is; an embedder's internal source gets exactly
        // the arguments it passes
        let mut args = vec![];
        match self.packages.iter().find_map(|p| p.main_program()) {
            Some(main) if matches!(self.mode, Mode::Repl) => {
                self.mode = Mode::Script(Load::Text(ArcStr::from(main)));
                if let Some(bin) = std::env::args_os().next() {
                    args.push(ArcStr::from(bin.to_string_lossy().as_ref()));
                }
            }
            _ => (),
        }
        if let Mode::Script(source) | Mode::Check(source) = &self.mode
            && let Some(name) = argv0(source)
        {
            args.push(name)
        }
        args.extend(self.program_args.iter().cloned());
        if !args.is_empty() {
            ctx.libstate.set(ProgramArgs(args));
        }
        let reg = register_packages_with_source(
            &mut ctx,
            self.packages.iter().map(|p| &**p),
            &self.source_packages,
            None,
        )
        .context("register package modules")?;
        let program = match &self.mode {
            Mode::Script(source) => Some(source.clone()),
            Mode::Check(_) | Mode::Repl => None,
        };
        let uncached = match &program {
            Some(Load::Netidx(_)) => Some("nothing keys a netidx script's source"),
            Some(_) if !self.module_resolvers.is_empty() => {
                Some("the cache cannot vouch for an embedder's resolvers")
            }
            Some(Load::File(_) | Load::Text(_)) | None => None,
        };
        let cached_program = match uncached {
            Some(why) if self.cache == CacheMode::Warm => {
                bail!("--warm: the program cannot be cached: {why}")
            }
            Some(why) => {
                log::info!("no program entry: {why}");
                None
            }
            None => program.as_ref(),
        };
        if self.cache == CacheMode::Warm && reg.has_overrides && cached_program.is_none()
        {
            bail!("--warm with an overridden compiled package requires a program file")
        }
        let mut flags: BitFlags<CFlag> = match self.mode {
            Mode::Script(_) | Mode::Check(_) => CFlag::WarnUnhandled.into(),
            Mode::Repl => CFlag::ReplaceImports.into(),
        };
        flags.insert(self.enable_flags);
        flags.remove(self.disable_flags);
        // The compile flags shape the program's graph (fusion on or off).
        let cache = match self.cache {
            CacheMode::Off => None,
            CacheMode::On | CacheMode::Warm => match cache::RegistrationCache::new(
                &reg.root,
                cached_program,
                flags.bits() as u64,
                &self.source_packages,
            ) {
                Ok(c) => Some(c),
                Err(e) if self.cache == CacheMode::Warm => {
                    return Err(e.context("image cache unavailable"));
                }
                Err(e) => {
                    log::warn!("image cache unavailable: {e}");
                    None
                }
            },
        };
        let mut pending_registration = None;
        let mut pending_program = None;
        let mut program_image = None;
        let registration = cache.as_ref().map(|c| {
            let mut image = RegistrationImage::default();
            // a fusion profile is of this process's compile, so it never
            // starts from the program's entry
            if !self.fusion_stats
                && let Some(entry) = c.load(Entry::Program)
            {
                image.restore.push(entry);
            }
            if !reg.has_overrides {
                image.restore.extend(c.load(Entry::Registration));
            }
            // What does not restore is compiled and written. The
            // registration entry serves a later run of a different
            // program under these packages; a program built into the
            // binary is the only one it runs, so it never writes one.
            // When a compiled-in package is overridden from disk, the
            // root reads files that `Entry::Registration` does not probe.
            if !reg.has_overrides && !matches!(self.mode, Mode::Script(Load::Text(_))) {
                let (tx, rx) = oneshot::channel();
                pending_registration = Some(rx);
                image.save = Some(tx);
            }
            if c.has_program() {
                let (tx, rx) = oneshot::channel();
                program_image = Some(tx);
                pending_program = Some(rx);
            }
            image
        });
        let mut mods = Vec::new();
        if let Some(src) = reg.source_resolver {
            mods.push(src);
        }
        mods.push(reg.vfs);
        if let Mode::Script(Load::File(p)) | Mode::Check(Load::File(p)) = &self.mode
            && let Some(dir) = p.parent()
        {
            mods.push(FilesResolver::new(dir.to_path_buf(), None));
        }
        mods.extend(self.module_resolvers.iter().cloned());
        let mut gx = GXConfig::builder(ctx, sub);
        if let Some(r) = registration {
            gx = gx.registration(r);
        }
        if let Some(extra_root) = reg.extra_root {
            gx = gx.extra_packages((reg.extra_names, extra_root));
        }
        if let Some(p) = program {
            gx = gx.program(p);
        }
        if let Some(tx) = program_image {
            gx = gx.program_image(tx);
        }
        if !self.resolver_factories.is_empty() {
            gx = gx.resolver_factories(self.resolver_factories.clone());
        }
        gx = gx.flags(flags).paused(self.debug_wait);
        let config =
            gx.root(reg.root).resolvers(mods).build().context("building rt config")?;
        let pending = cache.map(|cache| PendingImages {
            cache,
            registration: pending_registration,
            program: pending_program,
        });
        Ok((config, exit_rx, pending))
    }

    /// Write the image the runtime sent, if it sent one: it sends none
    /// for what it restored, or for a program that failed to compile,
    /// which the run reports. A failure fails a warm run.
    fn stored<T>(
        &self,
        entry: Entry,
        image: Result<Result<T>, oneshot::error::RecvError>,
        store: impl FnOnce(T) -> Result<()>,
    ) -> Result<()> {
        let stored = match image {
            Err(_) => return Ok(()),
            Ok(Ok(image)) => {
                store(image).with_context(|| format!("{entry:?} image not written"))
            }
            Ok(Err(e)) => Err(e.context(format!("{entry:?} image not taken"))),
        };
        match stored {
            Ok(()) => Ok(()),
            Err(e) if self.cache == CacheMode::Warm => Err(e),
            Err(e) => {
                cache::report(&e);
                Ok(())
            }
        }
    }

    async fn load_env(
        &mut self,
        gx: &GXHandle,
        newenv: &mut Option<Env>,
        output: &mut Output,
        exprs: &mut Vec<CompExp>,
        run_on_main: &MainThreadHandle,
    ) -> Result<Env> {
        let env;
        match &self.mode {
            Mode::Check(_) => bail!("run checks Mode::Check without loading"),
            Mode::Script(_) => {
                let r = gx
                    .program()
                    .await?
                    .ok_or_else(|| anyhow!("the runtime has no program"))?;
                if self.fusion_stats {
                    print_fusion_stats(
                        &FusionStats::default(),
                        &gx.fusion_stats().await?,
                    );
                }
                exprs.extend(r.exprs);
                env = gx.get_env().await?;
                match exprs.pop() {
                    Some(e) => {
                        *output =
                            Output::from_expr(&gx, &env, e, run_on_main, &self.packages)
                                .await?
                    }
                    None => Output::chosen(&gx, &self.packages, None).await,
                }
                *newenv = None
            }
            Mode::Repl if !self.no_init => match gx.compile("mod init".into()).await {
                Ok(res) => {
                    env = res.env;
                    exprs.extend(res.exprs);
                    *newenv = Some(env.clone())
                }
                // no init module is no error; anything wrong inside one is
                Err(e)
                    if e.chain().any(|c| {
                        c.downcast_ref::<CouldNotResolve>()
                            .is_some_and(|c| c.path == ModPath::from(["init"]))
                    }) =>
                {
                    env = gx.get_env().await?;
                    *newenv = Some(env.clone())
                }
                Err(e) => {
                    eprintln!("error in init module: {e:?}");
                    env = gx.get_env().await?;
                    *newenv = Some(env.clone())
                }
            },
            Mode::Repl => {
                env = gx.get_env().await?;
                *newenv = Some(env.clone());
            }
        }
        Ok(env)
    }

    async fn check_with(&self, gx: &GXHandle) -> Result<()> {
        let Mode::Check(source) = &self.mode else { bail!("check requires Mode::Check") };
        let initial_scope = match source {
            Load::File(p) => SourcePackage::scope_for_root(&self.source_packages, p)
                .or_else(|| graphix_lsp::workspace::detect_package_scope(p)),
            _ => None,
        };
        let baseline =
            if self.fusion_stats { Some(gx.fusion_stats().await?) } else { None };
        gx.check(source.clone(), initial_scope).await?;
        if let Some(baseline) = baseline {
            print_fusion_stats(&baseline, &gx.fusion_stats().await?);
        }
        Ok(())
    }

    /// Compile and typecheck the `Mode::Check` source.
    pub async fn check(mut self) -> Result<()> {
        let (tx, _from_gx) = mpsc::channel(100);
        let (gx, _exit) = self.init(tx).await?;
        self.check_with(&gx).await
    }

    /// Run the shell; `Some(code)` when the program asked to exit with it,
    /// or 130 when a script was interrupted, after the display is cleared
    /// and the runtime stopped.
    /// `Mode::Check` checks, and is `Some(0)` when the check passes.
    pub async fn run(mut self, run_on_main: MainThreadHandle) -> Result<Option<i32>> {
        if let Mode::Check(_) = self.mode {
            return self.check().await.map(|()| Some(0));
        }
        if self.cache == CacheMode::Warm {
            return self.warm().await.map(|()| None);
        }
        let (keys_tx, mut keys) = mpsc::unbounded_channel();
        // heard from before the program compiles, which can take a while: one
        // that arrives meanwhile ends the shell with its code, not the
        // process with its default action
        let mut terminated = Terminated::new()?;
        let mut signals = KeySignals::new()?;
        let script = self.is_script();
        let (tx, from_gx) = mpsc::channel(100);
        let (gx, exit) = tokio::select! {
            res = self.init(tx) => res?,
            code = terminated.recv() => return Ok(code),
            _ = signals.recv(), if script => return Ok(Some(INTERRUPTED)),
        };
        let mut session = Session::new(gx, from_gx, exit, signals, &keys_tx, script);
        let script = self.mode.file_mode();
        let mut input = InputReader::new();
        let mut output = if script { Output::EmptyScript } else { Output::None };
        let mut newenv = None;
        let mut exprs = vec![];
        let mut greeted = script;
        // what stopped the previous REPL session's runtime: start a fresh one
        let mut reset: Option<StopCause> = None;
        // a piped line read before discovering the previous runtime stopped on a budget
        let mut pending_line: Option<String> = None;
        let exit = 'session: loop {
            if reset.is_some() {
                session.finish(&mut output).await;
                exprs.clear();
                session = self.start(&keys_tx).await?;
            }
            // a program whose first cycle does not end holds the env load, so a
            // termination signal must be heard there too
            let loaded = tokio::select! {
                env = self.load_env(&session.gx, &mut newenv, &mut output, &mut exprs, &run_on_main) => Ok(env),
                code = terminated.recv() => Err(code),
                _ = keys.recv(), if script => Err(Some(INTERRUPTED)),
            };
            let mut env = match loaded {
                Ok(Ok(env)) => env,
                Ok(Err(e)) if !session.interrupted() => break Err(e),
                Ok(Err(_)) if script => break Ok(Some(INTERRUPTED)),
                // interrupted again before the fresh runtime served the load
                Ok(Err(_)) => {
                    reset = Some(StopCause::Interrupt);
                    continue;
                }
                Err(code) => break Ok(code),
            };
            if let (Some(path), None) = (&self.debug, &session.debug) {
                match debug::offer(&session.gx, path, self.mode.program()) {
                    Ok(offered) => session.debug = Some(offered),
                    Err(e) => break Err(e),
                }
            }
            if !std::mem::replace(&mut greeted, true) {
                println!("Welcome to the graphix shell");
                println!(
                    "Press ctrl-c to get the prompt back, {INTERRUPT_KEY} to reset the \
                     session, ctrl-d to exit, and tab for help"
                )
            }
            if let Some(cause) = reset.take() {
                // a key pressed while the runtime was replaced is that replacement's
                while keys.try_recv().is_ok() {}
                eprintln!("{}", reset_message(cause));
            }
            loop {
                if !script
                    && let Some(cause @ (StopCause::Stack | StopCause::Activations)) =
                        session.stopped_by()
                {
                    reset = Some(cause);
                    continue 'session;
                }
                let mut key = None;
                let mut ready_line = pending_line.take();
                if ready_line.is_none() {
                    select! {
                        code = exit_requested(&mut session.exit) => if let Some(code) = code {
                            // the cycle that asked may never end: a signal still
                            // ends the shell, and what stopped a runtime inside
                            // that cycle decides below, not the program's code
                            let shown = select! {
                                shown = output.process_exited(
                                    &session.gx, &mut session.from_gx, &mut env, &mut newenv,
                                ) => shown,
                                code = terminated.recv() => break 'session Ok(code),
                            };
                            match shown {
                                ControlFlow::Break(r) => break 'session r,
                                ControlFlow::Continue(true) => break 'session Ok(Some(code)),
                                ControlFlow::Continue(false) => (),
                            }
                        },
                        batch = session.from_gx.recv() => match batch {
                            None => match session.stopped_by() {
                                Some(StopCause::Interrupt) => key = Some(Key::Interrupt),
                                Some(cause @ (StopCause::Stack | StopCause::Activations))
                                    if !script =>
                                {
                                    reset = Some(cause);
                                    continue 'session;
                                }
                                _ => break 'session Err(session.gx.stopped("graphix runtime is dead")),
                            },
                            Some(mut batch) => {
                                let shown =
                                    output.process_batch(&mut env, &mut newenv, &mut batch).await;
                                if let ControlFlow::Break(r) = shown {
                                    break 'session r
                                }
                            }
                        },
                        code = terminated.recv() => break 'session Ok(code),
                        k = keys.recv() => key = k,
                        input = input.read_line(&mut output, &mut newenv, script) => {
                            match input {
                                // with no display up the error is the input's own
                                Err(e) if script || matches!(output, Output::None) => break 'session Err(e),
                                Err(e) => {
                                    eprintln!("error: {e:?}");
                                    // A display that failed is still the output.
                                    output.clear().await;
                                }
                                Ok(Read::BadLine(e)) => {
                                    let shown = output
                                        .process_sent(&session.gx, &mut session.from_gx, &mut env, &mut newenv)
                                        .await;
                                    if let ControlFlow::Break(r) = shown {
                                        break 'session r;
                                    }
                                    eprintln!("error: {e:?}");
                                }
                                // a program that ended its display ended successfully
                                Ok(Read::Ended) if script => break 'session Ok(None),
                                Ok(Read::Ended) => output.clear().await,
                                Ok(Read::Key(k)) => key = Some(k),
                                // piped input ended: what its lines started runs
                                // first, a program that never idles for at most the
                                // teardown's bound, and may end the shell with its
                                // own status
                                Ok(Read::Signal(Signal::CtrlD)) if !io::stdin().is_terminal() => {
                                    let shown = output
                                        .process_ended(
                                            &session.gx, &mut session.from_gx,
                                            &mut session.exit, &mut env, &mut newenv,
                                        )
                                        .await;
                                    if !script
                                        && let Some(cause @ (StopCause::Stack | StopCause::Activations)) =
                                            session.stopped_by()
                                    {
                                        eprintln!("{}", reset_message(cause));
                                        break 'session Ok(None);
                                    }
                                    match shown {
                                        ControlFlow::Break(r) => break 'session r,
                                        ControlFlow::Continue(code) => break 'session Ok(code),
                                    }
                                }
                                Ok(Read::Signal(Signal::CtrlD | Signal::ExternalBreak(_))) => {
                                    break 'session Ok(None)
                                }
                                Ok(Read::Signal(Signal::Success(line))) => {
                                    ready_line = Some(line);
                                }
                                // the line editor's Ctrl-C abandoned the line
                                Ok(Read::Signal(_)) => (),
                            }
                        },
                    }
                }
                if let Some(line) = ready_line {
                    let mut carry: Option<(StopCause, String)> = None;
                    let shown = async {
                        // what shows is shown as it stands, its
                        // first cycle's values at least, before
                        // the line replaces it
                        output
                            .process_sent(
                                &session.gx,
                                &mut session.from_gx,
                                &mut env,
                                &mut newenv,
                            )
                            .await?;
                        // If the previous line's execution stopped this runtime on a
                        // budget, reset first and run this line on the fresh session.
                        if !script
                            && let Some(
                                cause @ (StopCause::Stack | StopCause::Activations),
                            ) = session.stopped_by()
                        {
                            carry = Some((cause, line));
                            return ControlFlow::Continue(());
                        }
                        let line = ArcStr::from(line);
                        if has_statements(&line) {
                            output.clear().await;
                        }
                        match session.gx.compile(line).await {
                            // the reset says why
                            Err(_)
                                if session.interrupted()
                                    || (!script && session.stopped_by().is_some()) => {}
                            Err(e) => eprintln!("error: {e:?}"),
                            Ok(res) => {
                                env = res.env;
                                newenv = Some(env.clone());
                                if !res.exprs.is_empty() {
                                    exprs.extend(res.exprs);
                                    if exprs.last().map(|e| e.output).unwrap_or(false) {
                                        let e = exprs.pop().unwrap();
                                        println!(
                                            "-: {}",
                                            graphix_lsp::display_type(&e.typ)
                                        );
                                        output.clear().await;
                                        let o = Output::from_expr(
                                            &session.gx,
                                            &env,
                                            e,
                                            &run_on_main,
                                            &self.packages,
                                        )
                                        .await;
                                        output = o.unwrap_or_else(|e| {
                                            eprintln!("error: {e:?}");
                                            Output::None
                                        });
                                    } else {
                                        output.clear().await;
                                        Output::chosen(&session.gx, &self.packages, None)
                                            .await;
                                    }
                                }
                            }
                        }
                        ControlFlow::Continue(())
                    };
                    let (shown, k) = busy(shown, &mut keys).await;
                    if let ControlFlow::Break(r) = shown {
                        break 'session r;
                    }
                    if let Some((cause, line)) = carry {
                        pending_line = Some(line);
                        reset = Some(cause);
                        continue 'session;
                    }
                    if !script
                        && let Some(cause @ (StopCause::Stack | StopCause::Activations)) =
                            session.stopped_by()
                    {
                        reset = Some(cause);
                        continue 'session;
                    }
                    key = k;
                }
                match key {
                    None => (),
                    Some(_) if script => break 'session Ok(Some(INTERRUPTED)),
                    Some(Key::Leave) => output.clear().await,
                    Some(Key::Interrupt) => {
                        reset = Some(StopCause::Interrupt);
                        continue 'session;
                    }
                }
            }
        };
        session.finish(&mut output).await;
        exit
    }

    /// Start a runtime and the task that hears the keys the terminal sends
    /// as signals: it stops the runtime at the interrupt, and at Ctrl-C in
    /// a script, and tells `keys`.
    async fn start(&mut self, keys: &mpsc::UnboundedSender<Key>) -> Result<Session> {
        // heard from before the runtime starts: a process that does not
        // catch the interrupt's SIGQUIT dies of it
        let signals = KeySignals::new()?;
        let (tx, from_gx) = mpsc::channel(100);
        let (gx, exit) = self.init(tx).await?;
        let script = self.mode.file_mode();
        Ok(Session::new(gx, from_gx, exit, signals, keys, script))
    }
}

#[cfg(test)]
mod test {
    use super::*;

    #[test]
    fn argv0_names_the_program_as_asked_for() {
        let file = Load::File(std::path::PathBuf::from("/apps/p.gx"));
        assert_eq!(argv0(&file).as_deref(), Some("/apps/p.gx"));
        let net = Load::Netidx(netidx_core::path::Path::from("/apps/p.gx"));
        assert_eq!(argv0(&net).as_deref(), Some("netidx:/apps/p.gx"));
        assert_eq!(argv0(&Load::Text(arcstr::literal!("1"))), None);
    }

    #[test]
    fn has_statements_ignores_empty_and_comment_lines() {
        assert!(!has_statements(&arcstr::literal!("")));
        assert!(!has_statements(&arcstr::literal!("   \n")));
        assert!(!has_statements(&arcstr::literal!("// only a comment\n")));
        assert!(has_statements(&arcstr::literal!("let x = 1;")));
        assert!(has_statements(&arcstr::literal!("g <- |x: i64| -> i64 x + 1")));
    }

    #[test]
    fn reset_message_names_the_exceeded_budget() {
        assert_eq!(
            reset_message(StopCause::Interrupt),
            "interrupted: the session was reset"
        );
        assert!(reset_message(StopCause::Stack).contains("GRAPHIX_STACK_BUDGET"));
        assert!(
            reset_message(StopCause::Activations).contains("GRAPHIX_ACTIVATION_BUDGET")
        );
    }

    /// Clearing the displayed output before compiling the next line releases
    /// static calls held by that output so its callee can be rebound.
    #[tokio::test(flavor = "multi_thread")]
    async fn dropping_displayed_output_before_compile_releases_fixed_callee() {
        let mut shell = ShellBuilder::default()
            .mode(Mode::Repl)
            .no_init(true)
            .cache(CacheMode::Off)
            .build()
            .unwrap();
        let (tx, _rx) = mpsc::channel(100);
        let (gx, _exit) = shell.init(tx).await.unwrap();
        let _def = gx.compile("let g = |x: i64| -> i64 x + 1".into()).await.unwrap();
        let mut display = gx.compile("g(5)".into()).await.unwrap();
        let mut output = Output::Text(display.exprs.pop().unwrap());
        let refused = gx
            .compile("g <- |x: i64| -> i64 x + 100".into())
            .await
            .expect_err("rebind must be refused while static call display is live");
        assert!(format!("{refused:#}").contains("fixed function"), "{refused:#}");
        output.clear().await;
        let _rebind = gx
            .compile("g <- |x: i64| -> i64 x + 100".into())
            .await
            .expect("clearing displayed output must release its fixed callee");
    }

    /// `--warm` of a program the cache keeps no entry for fails, before
    /// compiling anything.
    #[tokio::test(flavor = "multi_thread")]
    async fn warm_refuses_a_netidx_script() {
        let net = Load::Netidx(netidx_core::path::Path::from("/apps/p.gx"));
        let mut shell = ShellBuilder::default()
            .mode(Mode::Script(net))
            .cache(CacheMode::Warm)
            .build()
            .unwrap();
        let e = shell.warm().await.expect_err("warmed a netidx script");
        assert!(
            format!("{e:#}").contains("nothing keys a netidx script's source"),
            "{e:#}"
        );
    }

    /// The cache key and the program both name the file the program
    /// entry's record verifies, whatever directory asked for it.
    #[tokio::test(flavor = "multi_thread")]
    async fn a_script_file_is_configured_by_its_canonical_path() {
        let relative = std::path::PathBuf::from("Cargo.toml");
        let mut shell = ShellBuilder::default()
            .mode(Mode::Script(Load::File(relative.clone())))
            .cache(CacheMode::Off)
            .build()
            .unwrap();
        let (tx, _rx) = mpsc::channel(1);
        let (_, _exit, _) = shell.configure(tx).unwrap();
        let Mode::Script(Load::File(p)) = &shell.mode else { panic!("not a script") };
        assert_eq!(p, &relative.canonicalize().unwrap());
    }
}
