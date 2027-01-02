use crate::{
    Mode, REGISTER, callable, files, fuzz_par,
    oracle::{Run, log_run, serial_runs},
    outcome::{Containment, OracleTier, Outcome, Route, oracle_tier},
    schedule,
    tm::tm_runtime,
    trace, watched,
    worker::ACTIVATION_BUDGET,
};
use ahash::AHashMap;
use arcstr::ArcStr;
use bytes::Bytes;
use graphix_compiler::{
    FusionStats, PrintFlag, Scope,
    env::Env,
    expr::{ExprId, Origin, VfsEntry, VfsResolver, parser},
    format_with_flags,
    rt::{
        CompRes, GXConfigBuilder, GXEvent, RegistrationImage, TraceEvent, TraceSegment,
    },
    typ::{Naked, Type},
};
use graphix_package_core::testing::{TestCtx, TestState, config};
use netidx_core::path::Path;
use netidx_value::{ValArray, Value};
use std::{future, time::Duration};
use tokio::sync::{mpsc, oneshot};

/// Run `code` (a wrapper: optional headers + expression body, see
/// [`Subject`]) under `mode`, returning the per-cycle trace of
/// everything `result` emitted across every epoch, or why nothing ran.
/// A fresh `ExecState` is created per call so fusion state and the
/// per-context JIT never leak between runs.
pub async fn run_program(code: &str, mode: Mode, timeout: Duration) -> Outcome {
    run_program_routed(code, mode, Route::InLanguage, timeout).await
}

/// [`run_program`], also returning the runtime's [`Control::compile_forks`] count
/// after driving the program (used by `detcheck-one`).
pub async fn run_program_detcheck(
    code: &str,
    mode: Mode,
    timeout: Duration,
) -> (Outcome, u64) {
    let run = run_subject(
        code,
        mode,
        Route::InLanguage,
        SessionImage::None,
        timeout,
        RunOpts::default(),
    )
    .await;
    (run.outcome, run.compile_forks)
}

/// [`run_program`] on a chosen dispatch [`Route`] (identical for
/// programs with no `callable-v1` header).
pub async fn run_program_routed(
    code: &str,
    mode: Mode,
    route: Route,
    timeout: Duration,
) -> Outcome {
    run_subject(code, mode, route, SessionImage::None, timeout, RunOpts::default())
        .await
        .outcome
}

/// Everything needed to compile and drive one subject, derived from its
/// source text in one place so the individual and batch paths cannot
/// drift (a CompileErr agrees with a CompileErr, so drift there is
/// invisible to the oracle).
pub struct Subject {
    pub sched: schedule::Schedule,
    pub spec: Option<callable::CallSpec>,
    pub tier: OracleTier,
    /// `mod <stem>;` per aux `.gx` section, for the compile text's top
    /// level.
    pub mods: String,
    /// The module VFS: the wrapped body under `modname`, plus aux files.
    pub table: AHashMap<Path, VfsEntry>,
    /// The module the body is installed as.
    pub modname: String,
}

impl Subject {
    /// `Err` is the message for a `CompileErr` outcome: a malformed
    /// header is a compile-class reject in every mode, so it agrees
    /// everywhere and surfaces in `gen-check`.
    pub fn parse(code: &str, modname: &str) -> Result<Subject, String> {
        let (sched, body) = schedule::Schedule::parse(code)
            .map_err(|e| format!("schedule header: {e}"))?;
        let (spec, body) = callable::CallSpec::parse(&body)
            .map_err(|e| format!("callable header: {e}"))?;
        let (body, files) =
            files::split(&body).map_err(|e| format!("file section: {e}"))?;
        // a submodule sees nothing of its parent implicitly; `use
        // super::*` brings in the aux `mod`s, and the injected inputs and
        // callable declarations live in their own module so a program
        // compiled as one block (the program route) still publishes them
        // by name
        let decls = format!(
            "{}{}",
            sched.decls(),
            spec.as_ref().map(|c| c.decls()).unwrap_or_default()
        );
        let inputs = if decls.is_empty() { "" } else { "use super::inputs::*; " };
        // a body of several statements is one block, its last the result
        let statements =
            parser::parse(Origin::unspecified(body)).map_or(1, |items| items.len());
        let (open, close) = if statements > 1 { ("{", "\n}") } else { ("", "") };
        let wrapped = ArcStr::from(format!(
            "use super::*; {inputs}let result = {open}\n{body}{close}"
        ));
        let mut table = AHashMap::from_iter([(
            Path::from(format!("/{modname}.gx")),
            VfsEntry::from(wrapped),
        )]);
        if !decls.is_empty() {
            let text = ArcStr::from(format!("use super::*;\n{decls}"));
            table.insert(Path::from("/inputs.gx"), VfsEntry::from(text));
        }
        for (name, text) in &files {
            table.insert(
                Path::from(format!("/{name}")),
                VfsEntry::from(ArcStr::from(text.as_str())),
            );
        }
        Ok(Subject {
            sched,
            spec,
            tier: oracle_tier(code),
            mods: files::mod_decls(&files),
            table,
            modname: modname.to_string(),
        })
    }

    /// The text handed to the compiler. The injected inputs and the
    /// callable declarations are the `inputs` module ([`input_scope`]
    /// finds it wherever the text is compiled), declared after the aux
    /// `mod`s the callable driver references into.
    pub fn compile_text(&self) -> String {
        let Subject { sched, spec, mods, modname, .. } = self;
        let inputs = if sched.inputs().is_empty() && spec.is_none() {
            ""
        } else {
            "mod inputs;\n"
        };
        format!("{mods}{inputs}{{ mod {modname}; {modname}::result }}")
    }

    /// [`Self::compile_text`] as the program a session compiles.
    pub fn program(&self) -> graphix_compiler::expr::Load {
        graphix_compiler::expr::Load::Text(ArcStr::from(self.compile_text()))
    }
}

/// Compile `code` under `mode` without driving it: `None` = compiled
/// clean, `Some(error)` = reject (or the runtime failed to init).
/// `gen-check`'s primitive.
pub async fn compile_program(code: &str, mode: Mode) -> Option<String> {
    match compile_with_stats(code, mode, Duration::from_secs(60)).await {
        CompileOutcome::Compiled(_) => None,
        CompileOutcome::Rejected(e, _) | CompileOutcome::Failed(e) => Some(e),
    }
}

/// Compile `code` the way `--check` does under [`graphix_compiler::CFlag::CheckOnly`]: the
/// check alone, no elaboration, never run. `Err` is the refusal, or a
/// runtime that failed to start.
pub async fn check_only(code: &str, timeout: Duration) -> Result<(), String> {
    let subj = Subject::parse(code, "test")?;
    let (tx, _rx) = mpsc::channel(64);
    let resolver = VfsResolver::new(subj.table.clone());
    let registration = registration_image_source().await;
    let flags = Mode::Interp.flags();
    let ctx = async {
        TestCtx::start(
            config(tx, REGISTER, vec![resolver], |_| {})?
                .flags(flags)
                .registration(registration),
        )
        .await
    }
    .await
    .map_err(|e| format!("runtime init failed: {e:?}"))?;
    let src = graphix_compiler::expr::Load::Text(ArcStr::from(subj.compile_text()));
    let res = match tokio::time::timeout(timeout, ctx.rt.check(src, None)).await {
        Ok(Ok(_)) => Ok(()),
        Ok(Err(e)) => Err(format!("{e:?}")),
        Err(_) => Err("check timed out".to_string()),
    };
    ctx.shutdown().await;
    res
}

/// Outcome of a `--check`-only probe on a reusable runtime.
pub(crate) enum CheckOnly {
    Accept,
    Refused,
    Panicked,
    Timeout,
}

/// [`check_only`] on a reusable runtime: starts `rt` lazily and recycles it
/// only if a check times out.
pub(crate) async fn check_only_with(
    rt: &mut Option<TestCtx>,
    code: &str,
    timeout: Duration,
) -> Result<CheckOnly, String> {
    let subj = match Subject::parse(code, "test") {
        Ok(s) => s,
        Err(_) => return Ok(CheckOnly::Refused),
    };
    if rt.is_none() {
        *rt = Some(tm_runtime().await?);
    }
    let ctx = rt.as_ref().unwrap();
    let resolver = VfsResolver::new(subj.table.clone());
    let text = graphix_compiler::expr::Load::Text(ArcStr::from(subj.compile_text()));
    match tokio::time::timeout(
        timeout,
        ctx.rt.check_with_resolvers(text, vec![resolver.into()], None),
    )
    .await
    {
        Ok(Ok(_)) => Ok(CheckOnly::Accept),
        Ok(Err(e)) => {
            if format!("{e:?}").contains("the check panicked:") {
                Ok(CheckOnly::Panicked)
            } else {
                Ok(CheckOnly::Refused)
            }
        }
        Err(_) => {
            if let Some(old) = rt.take() {
                old.rt.abort();
                let _ =
                    tokio::time::timeout(Duration::from_secs(5), old.shutdown()).await;
            }
            Ok(CheckOnly::Timeout)
        }
    }
}

/// A compile-only measurement. `Rejected` is the compiler's verdict on
/// the program, still carrying the stats of whatever did compile;
/// `Failed` is the measurement failing (init, wedged compile), from
/// which nothing about the program follows.
pub(crate) enum CompileOutcome {
    Compiled(FusionStats),
    Rejected(String, FusionStats),
    Failed(String),
}

/// A subject's runtime, started.
struct Started {
    ctx: TestCtx,
    rx: mpsc::Receiver<poolshark::global::GPooled<Vec<GXEvent>>>,
    /// The program's print output, kept off the process streams.
    sink: graphix_package_core::PrintSink,
    /// The code the program asked `sys::exit` for.
    exit: oneshot::Receiver<i32>,
}

/// What a session's runtime may hold: its trace's events and cycles, its
/// live activations where they differ from the process's budget, and whether
/// dropped callables are parked for reuse.
#[derive(Debug, Clone, Copy)]
pub(crate) struct Limits {
    pub(crate) trace: Option<(usize, u64)>,
    pub(crate) activations: Option<u64>,
    pub(crate) callable_reuse: bool,
}

impl Default for Limits {
    fn default() -> Self {
        Self { trace: None, activations: None, callable_reuse: true }
    }
}

/// Runtime configuration under `mode` with `resolvers`, the fuzzer's fork
/// and prune policy, `limits`, and `seed` run over the context.
pub(crate) fn runtime_config(
    resolvers: Vec<graphix_compiler::expr::ResolverRef>,
    mode: Mode,
    registration: RegistrationImage,
    limits: Limits,
    sub: mpsc::Sender<poolshark::global::GPooled<Vec<GXEvent>>>,
    seed: impl FnOnce(&mut TestState),
) -> anyhow::Result<GXConfigBuilder> {
    let cfg = config(sub, REGISTER, resolvers, move |ctx| {
        seed(ctx);
        let par = fuzz_par(mode);
        ctx.control.set_par_mode(par);
        if par == graphix_compiler::ParMode::Force {
            ctx.control.set_par_audit(true);
        }
        ctx.control.set_prune_mode(mode.prune());
        ctx.control.set_callable_reuse(limits.callable_reuse);
        if let Some(n) = limits.activations {
            ctx.control.set_activation_budget(n);
        }
    })?
    .flags(mode.flags())
    .registration(registration);
    Ok(match limits.trace {
        Some(trace) => cfg.trace(trace),
        None => cfg,
    })
}

/// `subj`'s runtime under `mode`: its VFS, the fuzzer's fork and prune
/// policy, `limits` and `seed` run over the context.
fn session_config(
    subj: &Subject,
    mode: Mode,
    registration: RegistrationImage,
    limits: Limits,
    sub: mpsc::Sender<poolshark::global::GPooled<Vec<GXEvent>>>,
    seed: impl FnOnce(&mut TestState),
) -> anyhow::Result<GXConfigBuilder> {
    let resolver = VfsResolver::new(subj.table.clone());
    runtime_config(vec![resolver], mode, registration, limits, sub, seed)
}

/// Start `subj` under `mode` over its VFS, with a print sink, an exit
/// request and the fuzzer's fork policy. The program compiles (or
/// restores) at construction under `timeout`; a construction abandoned
/// at the deadline ends on its own thread, its handle gone.
/// Whether `e` is the OS refusing a thread or memory during runtime startup
/// (as opposed to an in-runtime failure such as warm image restore).
pub(crate) fn is_os_start_error(e: &anyhow::Error) -> bool {
    e.chain().any(|c| {
        if c.is::<graphix_compiler::rt::JitUnavailable>() {
            return true;
        }
        if let Some(io) = c.downcast_ref::<std::io::Error>() {
            return matches!(
                io.kind(),
                std::io::ErrorKind::OutOfMemory | std::io::ErrorKind::WouldBlock
            ) || matches!(io.raw_os_error(), Some(libc::ENOMEM | libc::EAGAIN));
        }
        c.to_string().contains("starting the runtime's thread")
    })
}

async fn start_session(
    subj: &Subject,
    mode: Mode,
    registration: RegistrationImage,
    program: Option<graphix_compiler::expr::Load>,
    program_image: Option<
        oneshot::Sender<anyhow::Result<graphix_compiler::rt::ProgramImage>>,
    >,
    limits: Limits,
    held: bool,
    timeout: Duration,
) -> Result<Started, Outcome> {
    let (tx, rx) = mpsc::channel(64);
    let sink = graphix_package_core::PrintSink::default();
    let (exit_req, exit) = graphix_package_core::ExitRequest::new();
    let seeded = sink.clone();
    let cfg = session_config(subj, mode, registration, limits, tx, move |ctx| {
        ctx.libstate.set(seeded);
        ctx.libstate.set(exit_req);
    });
    let init = async move {
        let mut cfg = cfg?.paused(held);
        if let Some(p) = program {
            cfg = cfg.program(p);
        }
        if let Some(tx) = program_image {
            cfg = cfg.program_image(tx);
        }
        async { TestCtx::start(cfg).await }.await
    };
    match tokio::time::timeout(timeout, init).await {
        Ok(Ok(ctx)) => Ok(Started { ctx, rx, sink, exit }),
        Ok(Err(e)) if is_os_start_error(&e) => {
            Err(Outcome::HarnessErr(format!("runtime init failed: {e:?}")))
        }
        Ok(Err(e)) => Err(Outcome::RuntimeErr(format!("runtime init failed: {e:?}"))),
        Err(_) => Err(Outcome::Timeout(Containment::Compile)),
    }
}

/// Compile-only core behind [`compile_program`] and [`run_fusecheck`]:
/// compile the full drive text as a session's construction does and run
/// no cycle, so what the program does when it runs (a budget abort
/// included) cannot reach the verdict or the program's compile-time
/// [`FusionStats`]. The compile has a thread of its own, abandoned at
/// `timeout`. A stats value is never synthesized from a failure.
pub(crate) async fn compile_with_stats(
    code: &str,
    mode: Mode,
    timeout: Duration,
) -> CompileOutcome {
    let subj = match Subject::parse(code, "test") {
        Ok(s) => s,
        Err(e) => return CompileOutcome::Rejected(e, FusionStats::default()),
    };
    let registration = registration_image_source().await;
    let (tx, _rx) = mpsc::channel(64);
    let limits = Limits { activations: Some(ACTIVATION_BUDGET), ..Limits::default() };
    let cfg = session_config(&subj, mode, registration, limits, tx, |_| {})
        .and_then(|cfg| Ok(cfg.program(subj.program()).build()?));
    let cfg = match cfg {
        Ok(cfg) => cfg,
        Err(e) => return CompileOutcome::Failed(format!("runtime init failed: {e:?}")),
    };
    let (res_tx, res) = oneshot::channel();
    let handle = tokio::runtime::Handle::current();
    let spawned = std::thread::Builder::new()
        .name("graphix-fuzz-compile".into())
        .stack_size(graphix_compiler::WORKER_STACK)
        .spawn(move || {
            let _ = res_tx.send(handle.block_on(cfg.compile_counted()));
        });
    if let Err(e) = spawned {
        return CompileOutcome::Failed(format!("spawning the compile: {e}"));
    }
    match tokio::time::timeout(timeout, res).await {
        // Debug format is the anyhow chain; gen-check buckets on the
        // last line, the innermost cause.
        Ok(Ok(Ok((Ok(()), s)))) => CompileOutcome::Compiled(s),
        Ok(Ok(Ok((Err(e), s)))) => CompileOutcome::Rejected(format!("{e:?}"), s),
        Ok(Ok(Err(e))) => CompileOutcome::Failed(format!("runtime init failed: {e:?}")),
        Ok(Err(_)) => CompileOutcome::Failed("the compile panicked".to_string()),
        Err(_) => CompileOutcome::Failed("compile timed out".to_string()),
    }
}

/// The program a runtime compiled or restored at construction, as a
/// compile verdict.
async fn program_result(ctx: &TestCtx) -> anyhow::Result<CompRes> {
    ctx.rt.program().await.and_then(|p| p.ok_or_else(|| anyhow::anyhow!("no program")))
}

/// [`run_program`], also returning the program's [`FusionStats`] read
/// after the drive (the counts are the program's own because the
/// registration compiles unfused or is restored, and include run-time
/// binds its cycles fused); `None` when the runtime did not answer.
pub async fn run_program_with_stats(
    code: &str,
    mode: Mode,
    timeout: Duration,
) -> (Outcome, Option<FusionStats>) {
    run_program_with_stats_routed(code, mode, Route::InLanguage, timeout).await
}

pub async fn run_program_with_stats_routed(
    code: &str,
    mode: Mode,
    route: Route,
    timeout: Duration,
) -> (Outcome, Option<FusionStats>) {
    let opts = RunOpts { stats: true, ..RunOpts::default() };
    let run = run_subject(code, mode, route, SessionImage::None, timeout, opts).await;
    (run.outcome, run.stats)
}

async fn drive(
    ctx: &TestCtx,
    rx: &mut mpsc::Receiver<poolshark::global::GPooled<Vec<GXEvent>>>,
    exit: &mut oneshot::Receiver<i32>,
    subj: &Subject,
    route: Route,
    timeout: Duration,
    sink: &graphix_package_core::PrintSink,
) -> (Outcome, Option<u64>) {
    let (outcome, cycles_at_deadline) =
        drive_inner(ctx, Some(rx), subj, route, timeout, sink, None).await;
    (finish_drive(ctx, exit, outcome), cycles_at_deadline)
}

pub(crate) async fn drive_loaded(
    ctx: &TestCtx,
    exit: &mut oneshot::Receiver<i32>,
    subj: &Subject,
    route: Route,
    timeout: Duration,
    sink: &graphix_package_core::PrintSink,
    compiled: CompRes,
) -> Outcome {
    let (outcome, _) =
        drive_inner(ctx, None, subj, route, timeout, sink, Some(compiled)).await;
    finish_drive(ctx, exit, outcome)
}

fn finish_drive(
    ctx: &TestCtx,
    exit: &mut oneshot::Receiver<i32>,
    mut outcome: Outcome,
) -> Outcome {
    if let Outcome::Trace(t) = &mut outcome {
        t.exit = exit.try_recv().ok();
    }
    // A runtime the stack budget aborted answers nothing more: whichever
    // request that failed, the outcome is the containment.
    if matches!(outcome, Outcome::RuntimeErr(_) | Outcome::CompileErr(_))
        && ctx.rt.budget_aborted()
    {
        return budget_containment(ctx);
    }
    outcome
}

pub(crate) fn budget_containment(ctx: &TestCtx) -> Outcome {
    let control = ctx.rt.control();
    Outcome::Timeout(match control.stopped_by() {
        Some(graphix_compiler::StopCause::Activations) => Containment::ActivationBudget,
        _ => Containment::StackBudget,
    })
}

/// Upper cap on one FinalValues epoch's reply-settle wait; the actual bound is
/// a share of what remains of the drive's deadline so a standing async call
/// ends the settle round instead of timing out the whole run.
const MAX_EPOCH_REPLY_WAIT: Duration = Duration::from_secs(2);

async fn drive_inner(
    ctx: &TestCtx,
    mut rx: Option<&mut mpsc::Receiver<poolshark::global::GPooled<Vec<GXEvent>>>>,
    subj: &Subject,
    route: Route,
    timeout: Duration,
    sink: &graphix_package_core::PrintSink,
    preloaded: Option<CompRes>,
) -> (Outcome, Option<u64>) {
    let Subject { sched, spec, tier, .. } = subj;
    let (spec, tier) = (spec.as_ref(), *tier);
    // one wall-clock deadline for the whole drive (a backstop for a
    // wedged evaluator) and concurrent draining of the event channel
    let deadline_at = tokio::time::Instant::now() + timeout;
    let deadline = tokio::time::sleep_until(deadline_at);
    tokio::pin!(deadline);
    let total_epochs = 1
        + sched.epochs.len()
        + spec.map_or(0, |c| c.epochs.len())
        + match (spec.is_some(), route) {
            (true, Route::Dispatch) => 1,
            (true, Route::DispatchRecycle) => 12,
            _ => 0,
        };
    let mut epochs_left = total_epochs;
    let mut tracked_answers: Vec<ExprId> = Vec::new();
    let mut pending_answers: Vec<(usize, Value)> = Vec::new();
    macro_rules! record_batch {
        ($b:expr) => {{
            if !tracked_answers.is_empty() {
                let mut b = $b;
                for e in b.drain(..) {
                    if let GXEvent::Updated(id, v) = e
                        && let Some(idx) = tracked_answers.iter().position(|a| *a == id)
                    {
                        pending_answers.push((idx, v));
                    }
                }
            }
        }};
    }
    // A deadline breach is `Timeout` on every step. The interrupt stops
    // the runtime, so a step that completes after it cannot be trusted;
    // reclassifying is a race. `check()` retries one-sided timeouts at a
    // bigger budget.
    macro_rules! step_or_timeout {
        ($fut:expr, $on_ok:pat => $ok:expr, $on_err:pat => $err:expr) => {{
            let f = $fut;
            tokio::pin!(f);
            loop {
                tokio::select! {
                    biased;
                    r = &mut f => {
                        if let Some(ch) = rx.as_deref_mut() {
                            while let Ok(b) = ch.try_recv() {
                                record_batch!(b);
                            }
                        }
                        break match r { $on_ok => $ok, $on_err => $err };
                    }
                    ev = async {
                        match rx.as_deref_mut() {
                            Some(ch) => ch.recv().await,
                            None => future::pending().await,
                        }
                    } => match ev {
                        Some(b) => record_batch!(b),
                        None => rx = None,
                    },
                    _ = &mut deadline => {
                        let cycles = ctx.rt.control().cycles();
                        ctx.rt.interrupt();
                        let _ =
                            tokio::time::timeout(Duration::from_millis(750), &mut f).await;
                        return (Outcome::Timeout(Containment::Deadline), Some(cycles));
                    }
                }
            }
        }};
    }
    // One epoch's segment, settled. `trace_wait_idle` sees an in-flight
    // async IO task as idle, so the FinalValues tier waits out the replies
    // in flight (bounded by a share of the remaining drive budget so a
    // standing request ends the settle round instead of the run) and
    // re-waits after a grace sleep, for what timers and watches start,
    // until a round is quiet; Exact-tier programs have no in-flight IO and
    // skip the settle.
    macro_rules! wait_settled {
        () => {{
            let remaining_epochs = epochs_left.max(1) as u32;
            epochs_left = epochs_left.saturating_sub(1);
            let mut seg = step_or_timeout!(
                ctx.rt.trace_wait_idle(),
                Ok(s) => s,
                Err(e) => return (Outcome::RuntimeErr(format!("trace_wait_idle: {e}")), None)
            );
            if tier == OracleTier::FinalValues
                && !seg.capped_cycles
                && !seg.capped_events
            {
                let now = tokio::time::Instant::now();
                let rem = deadline_at.saturating_duration_since(now);
                let epoch_budget = (rem / (2 * remaining_epochs))
                    .min(MAX_EPOCH_REPLY_WAIT);
                let settle_end = now + epoch_budget;
                for _ in 0..8 {
                    let wait = settle_end
                        .saturating_duration_since(tokio::time::Instant::now());
                    if wait.is_zero() {
                        break;
                    }
                    let timed_out = step_or_timeout!(
                        tokio::time::timeout(wait, ctx.rt.wait_replies()),
                        Ok(r) => match r {
                            Ok(()) => false,
                            Err(e) => {
                                return (
                                    Outcome::RuntimeErr(format!("wait_replies: {e}")),
                                    None,
                                );
                            }
                        },
                        Err(_) => true
                    );
                    if !timed_out {
                        let grace = Duration::from_millis(150).min(
                            settle_end
                                .saturating_duration_since(tokio::time::Instant::now()),
                        );
                        if !grace.is_zero() {
                            tokio::time::sleep(grace).await;
                        }
                    }
                    let more = step_or_timeout!(
                        ctx.rt.trace_wait_idle(),
                        Ok(s) => s,
                        Err(e) => {
                            return (
                                Outcome::RuntimeErr(format!("trace_wait_idle: {e}")),
                                None,
                            )
                        }
                    );
                    seg.end_cycle = more.end_cycle;
                    if !more.events.is_empty() {
                        seg.events.extend(more.events.iter().cloned());
                        seg.capped_cycles |= more.capped_cycles;
                        seg.capped_events |= more.capped_events;
                    }
                    if timed_out || more.events.is_empty() {
                        break;
                    }
                }
            }
            seg
        }};
    }
    // Tracing was armed before the compile/load (ToGX messages are FIFO),
    // so a value emitted during the compile cycle is in the trace.
    let compiled = match preloaded {
        Some(c) => c,
        None => step_or_timeout!(
            program_result(ctx),
            Ok(c) => c,
            Err(e) => return (Outcome::CompileErr(crate::outcome::CompileErr::from_error(&e)), None)
        ),
    };
    // dropping it deletes the program's node
    let compiled = &compiled;
    let last = compiled.exprs.last().expect("compile returned no exprs");
    let eid = last.id;
    let mut segs = Vec::with_capacity(1 + sched.epochs.len());
    let mut seg_answers: Vec<Vec<(usize, Value)>> = Vec::new();
    let mut cb_exprs: Vec<ExprId> = Vec::new();
    let mut dispatch_gap: Option<(usize, u64)> = None;
    macro_rules! push_settled {
        () => {{
            let seg = wait_settled!();
            let stop =
                seg.capped_cycles || seg.capped_events || ctx.rt.control().exited();
            segs.push(seg);
            seg_answers.push(std::mem::take(&mut pending_answers));
            stop
        }};
    }
    let mut stopped = push_settled!();
    // Every input's ref is created up front and each epoch's injections
    // go through one `set_many`: separate `set` calls can land in
    // different cycles depending on scheduler timing. On `Route::InLanguage`,
    // the callable's arguments and epochs follow the schedule's in one loop.
    let in_lang = matches!(route, Route::InLanguage).then_some(spec).flatten();
    let mut refs: AHashMap<String, graphix_compiler::rt::Ref> = AHashMap::new();
    let input_names = sched.inputs().into_iter().map(|(n, _)| ("input", n)).chain(
        in_lang.into_iter().flat_map(|c| c.args()).map(|(n, _)| ("callable arg", n)),
    );
    for (kind, name) in input_names {
        let scope = input_scope(&compiled.env, &name);
        let path = graphix_compiler::expr::ModPath::from([name.as_str()]);
        let r = step_or_timeout!(
            ctx.rt.compile_ref_by_name(&compiled.env, &scope, &path),
            Ok(r) => r,
            Err(e) => return (Outcome::RuntimeErr(format!("{kind} {name}: {e}")), None)
        );
        refs.insert(name, r);
    }
    if !(spec.is_some() && route == Route::DispatchRecycle) {
        let inject_epochs =
            sched.epochs.iter().chain(in_lang.into_iter().flat_map(|c| c.epochs.iter()));
        for ep in inject_epochs {
            let sets: Vec<(graphix_compiler::BindId, Value)> =
                ep.iter().map(|(name, v)| (refs[name.as_str()].bid, v.value())).collect();
            if let Err(e) = ctx.rt.set_many(sets) {
                return (Outcome::RuntimeErr(format!("set_many: {e}")), None);
            }
            push_settled!();
        }
    }
    // Both routes append one traced epoch per dispatch after the
    // schedule's own, so the routes' traces align epoch-for-epoch.
    if let Some(c) = spec
        && route == Route::Dispatch
    {
        let scope = program_scope(&compiled.env);
        let path = graphix_compiler::expr::ModPath::from(c.handler.split("::"));
        let r = step_or_timeout!(
            ctx.rt.compile_ref_by_name(&compiled.env, &scope, &path),
            Ok(r) => r,
            Err(e) => {
                return (Outcome::RuntimeErr(format!("handler {}: {e}", c.handler)), None);
            }
        );
        let lambda = match r.last.clone() {
            Some(v) => v,
            None => {
                return (
                    Outcome::RuntimeErr(format!("handler {} has no value", c.handler)),
                    None,
                );
            }
        };
        let cb = step_or_timeout!(
            ctx.rt.compile_callable(lambda),
            Ok(cb) => cb,
            Err(e) => {
                return (Outcome::RuntimeErr(format!("compile_callable: {e}")), None);
            }
        );
        // The embedder timeline has cycles between building the
        // callable and the first dispatch; back-to-back dispatch
        // would let a reference delivered at init reach the instance.
        // Their segment is set aside, so the first dispatch epoch
        // anchors at its own dispatch as the later ones do.
        for _ in 0..3 {
            step_or_timeout!(
                ctx.rt.compile(ArcStr::from("i64:0")),
                Ok(_) => (),
                Err(e) => {
                    return (Outcome::RuntimeErr(format!("gap compile: {e}")), None);
                }
            );
        }
        let gap = wait_settled!();
        dispatch_gap = Some((segs.len(), gap.end_cycle));
        for ep in &c.epochs {
            let args = ValArray::from_iter_exact(ep.iter().map(|(_, v)| v.value()));
            step_or_timeout!(
                cb.call(args),
                Ok(()) => (),
                Err(e) => {
                    return (Outcome::RuntimeErr(format!("dispatch: {e}")), None);
                }
            );
            push_settled!();
        }
    } else if let Some(c) = spec
        && route == Route::DispatchRecycle
        && !stopped
    {
        let scope = program_scope(&compiled.env);
        let path = graphix_compiler::expr::ModPath::from(c.handler.split("::"));
        let r = step_or_timeout!(
            ctx.rt.compile_ref_by_name(&compiled.env, &scope, &path),
            Ok(r) => r,
            Err(e) => {
                return (Outcome::RuntimeErr(format!("handler {}: {e}", c.handler)), None);
            }
        );
        let lambda = match r.last.clone() {
            Some(v) => v,
            None => {
                return (
                    Outcome::RuntimeErr(format!("handler {} has no value", c.handler)),
                    None,
                );
            }
        };
        let ep_args = |ep: &[(String, schedule::Lit)]| {
            ValArray::from_iter_exact(ep.iter().map(|(_, v)| v.value()))
        };
        let mut sched_iter = sched.epochs.iter();
        // Mount 0: compile, settle birth, dispatch up to 2 epochs to build state, drop.
        let c0 = step_or_timeout!(
            ctx.rt.compile_callable(lambda.clone()),
            Ok(cb) => cb,
            Err(e) => {
                return (Outcome::RuntimeErr(format!("compile_callable: {e}")), None);
            }
        );
        cb_exprs.push(c0.expr);
        stopped = push_settled!();
        if !stopped {
            for ep in c.epochs.iter().take(2) {
                step_or_timeout!(
                    c0.call(ep_args(ep)),
                    Ok(()) => (),
                    Err(e) => {
                        return (Outcome::RuntimeErr(format!("dispatch: {e}")), None);
                    }
                );
                stopped = push_settled!();
                if stopped {
                    break;
                }
            }
        }
        drop(c0);
        if !stopped {
            stopped = push_settled!();
        }
        // Mutate standing captures while parked.
        if !stopped && let Some(ep) = sched_iter.next() {
            let sets: Vec<(graphix_compiler::BindId, Value)> =
                ep.iter().map(|(name, v)| (refs[name.as_str()].bid, v.value())).collect();
            if let Err(e) = ctx.rt.set_many(sets) {
                return (Outcome::RuntimeErr(format!("set_many: {e}")), None);
            }
            stopped = push_settled!();
        }
        // Mount 1: revive, settle birth, run all epochs with optional live capture update.
        let mut c1_opt = None;
        if !stopped {
            let c1 = step_or_timeout!(
                ctx.rt.compile_callable(lambda.clone()),
                Ok(cb) => cb,
                Err(e) => {
                    return (
                        Outcome::RuntimeErr(format!("compile_callable revive: {e}")),
                        None,
                    );
                }
            );
            cb_exprs.push(c1.expr);
            stopped = push_settled!();
            if !stopped {
                for (i, ep) in c.epochs.iter().enumerate() {
                    step_or_timeout!(
                        c1.call(ep_args(ep)),
                        Ok(()) => (),
                        Err(e) => {
                            return (Outcome::RuntimeErr(format!("dispatch: {e}")), None);
                        }
                    );
                    stopped = push_settled!();
                    if stopped {
                        break;
                    }
                    if i == 0
                        && let Some(sep) = sched_iter.next()
                    {
                        let sets: Vec<(graphix_compiler::BindId, Value)> = sep
                            .iter()
                            .map(|(name, v)| (refs[name.as_str()].bid, v.value()))
                            .collect();
                        if let Err(e) = ctx.rt.set_many(sets) {
                            return (Outcome::RuntimeErr(format!("set_many: {e}")), None);
                        }
                        stopped = push_settled!();
                        if stopped {
                            break;
                        }
                    }
                }
            }
            c1_opt = Some(c1);
        }
        // Mount 2: deterministic same-batch mid-flight answered-call drop + recompile
        // under debugger pause so no cycle can run between call, drop, and compile.
        if let Some(c1) = c1_opt {
            if !stopped {
                let (c1_expr, c1_ans) = (c1.expr, c1.answer);
                tracked_answers.push(c1_ans);
                let paused = step_or_timeout!(
                    watched::PausedWatcher::connect(&ctx.rt),
                    Ok(p) => p,
                    Err(e) => {
                        drop(c1);
                        return (
                            Outcome::RuntimeErr(format!("recycle pause c1: {e:#}")),
                            None,
                        );
                    }
                );
                if let Err(e) = c1.call_answered(ep_args(&c.epochs[0])) {
                    drop(c1);
                    let _ = paused.resume().await;
                    return (Outcome::RuntimeErr(format!("call_answered: {e}")), None);
                }
                drop(c1);
                let c2 = step_or_timeout!(
                    ctx.rt.compile_callable(lambda.clone()),
                    Ok(cb) => cb,
                    Err(e) => {
                        let _ = paused.resume().await;
                        return (
                            Outcome::RuntimeErr(format!("same-batch compile: {e}")),
                            None,
                        );
                    }
                );
                if c2.expr == c1_expr || c2.answer == c1_ans {
                    let _ = paused.resume().await;
                    return (
                        Outcome::RuntimeErr(
                            "revived callable reused dropped mount ExprId or answer id"
                                .to_string(),
                        ),
                        None,
                    );
                }
                cb_exprs.push(c2.expr);
                tracked_answers.push(c2.answer);
                let resumed = step_or_timeout!(
                    async { Ok::<bool, ()>(paused.resume().await) },
                    Ok(ok) => ok,
                    Err(_) => false
                );
                if !resumed {
                    return (
                        Outcome::RuntimeErr("recycle resume c1 failed".into()),
                        None,
                    );
                }
                stopped = push_settled!();
                if !stopped {
                    let next_ep = c.epochs.get(1).unwrap_or(&c.epochs[0]);
                    if let Err(e) = c2.call_answered(ep_args(next_ep)) {
                        return (
                            Outcome::RuntimeErr(format!("call_answered c2: {e}")),
                            None,
                        );
                    }
                    stopped = push_settled!();
                }
                drop(c2);
                if !stopped {
                    stopped = push_settled!();
                }
            } else {
                drop(c1);
            }
        }
        // Mount 3: deterministic same-batch compile + call under debugger pause.
        if !stopped {
            let paused = step_or_timeout!(
                watched::PausedWatcher::connect(&ctx.rt),
                Ok(p) => p,
                Err(e) => {
                    return (
                        Outcome::RuntimeErr(format!("recycle pause: {e:#}")),
                        None,
                    );
                }
            );
            let c3 = step_or_timeout!(
                ctx.rt.compile_callable(lambda.clone()),
                Ok(cb) => cb,
                Err(e) => {
                    let _ = paused.resume().await;
                    return (
                        Outcome::RuntimeErr(format!("paused compile_callable: {e}")),
                        None,
                    );
                }
            );
            cb_exprs.push(c3.expr);
            tracked_answers.push(c3.answer);
            let last_ep = c.epochs.last().unwrap_or(&c.epochs[0]);
            if let Err(e) = c3.call_answered(ep_args(last_ep)) {
                let _ = paused.resume().await;
                return (Outcome::RuntimeErr(format!("paused call_answered: {e}")), None);
            }
            let resumed = step_or_timeout!(
                async { Ok::<bool, ()>(paused.resume().await) },
                Ok(ok) => ok,
                Err(_) => false
            );
            if !resumed {
                return (Outcome::RuntimeErr("recycle resume failed".into()), None);
            }
            stopped = push_settled!();
            // Mount 4: step 1 cycle between call and drop+recompile so queued
            // writes to callable-local `let mut` bindings (and back-to-back
            // calls) are still sitting in `var_updates` at park/revive time.
            if !stopped {
                let (c3_expr, c3_ans) = (c3.expr, c3.answer);
                let mut paused = step_or_timeout!(
                    watched::PausedWatcher::connect(&ctx.rt),
                    Ok(p) => p,
                    Err(e) => {
                        drop(c3);
                        return (
                            Outcome::RuntimeErr(format!("recycle step pause: {e:#}")),
                            None,
                        );
                    }
                );
                if let Err(e) = c3.call_answered(ep_args(&c.epochs[0])) {
                    drop(c3);
                    let _ = paused.resume().await;
                    return (
                        Outcome::RuntimeErr(format!("step call_answered 1: {e}")),
                        None,
                    );
                }
                if let Some(ep1) = c.epochs.get(1)
                    && let Err(e) = c3.call_answered(ep_args(ep1))
                {
                    drop(c3);
                    let _ = paused.resume().await;
                    return (
                        Outcome::RuntimeErr(format!("step call_answered 2: {e}")),
                        None,
                    );
                }
                let stepped = step_or_timeout!(
                    paused.step_one(),
                    Ok(()) => Ok(()),
                    Err(e) => Err(e)
                );
                if let Err(e) = stepped {
                    drop(c3);
                    let _ = paused.resume().await;
                    return (
                        Outcome::RuntimeErr(format!("recycle step_one: {e:#}")),
                        None,
                    );
                }
                drop(c3);
                let c4 = step_or_timeout!(
                    ctx.rt.compile_callable(lambda.clone()),
                    Ok(cb) => cb,
                    Err(e) => {
                        let _ = paused.resume().await;
                        return (
                            Outcome::RuntimeErr(format!("post-step compile: {e}")),
                            None,
                        );
                    }
                );
                if c4.expr == c3_expr || c4.answer == c3_ans {
                    let _ = paused.resume().await;
                    return (
                        Outcome::RuntimeErr(
                            "revived callable reused stepped mount ExprId or answer id"
                                .to_string(),
                        ),
                        None,
                    );
                }
                cb_exprs.push(c4.expr);
                tracked_answers.push(c4.answer);
                let resumed = step_or_timeout!(
                    async { Ok::<bool, ()>(paused.resume().await) },
                    Ok(ok) => ok,
                    Err(_) => false
                );
                if !resumed {
                    return (
                        Outcome::RuntimeErr("recycle step resume failed".into()),
                        None,
                    );
                }
                stopped = push_settled!();
                drop(c4);
                if !stopped {
                    stopped = push_settled!();
                }
            } else {
                drop(c3);
            }
        }
        // Drain any remaining schedule epochs while parked.
        if !stopped {
            for ep in sched_iter {
                let sets: Vec<(graphix_compiler::BindId, Value)> = ep
                    .iter()
                    .map(|(name, v)| (refs[name.as_str()].bid, v.value()))
                    .collect();
                if let Err(e) = ctx.rt.set_many(sets) {
                    return (Outcome::RuntimeErr(format!("set_many: {e}")), None);
                }
                if push_settled!() {
                    break;
                }
            }
        }
    }
    if let Some(err) = check_traced_types(&segs, eid, &last.typ, &compiled.env) {
        return (Outcome::TypeViolation(err), None);
    }
    let mut run_ids = trace::RunIds::default();
    let mut trace = if route == Route::DispatchRecycle && spec.is_some() {
        trace::Trace::from_recycle_segments(
            &segs,
            eid,
            &cb_exprs,
            &seg_answers,
            &mut run_ids,
        )
    } else {
        trace::Trace::from_segments_with_ids(&segs, eid, &mut run_ids)
    };
    // Every tier that compares (FinalValues as a per-epoch set). The
    // runtime runs on past a capped trace, so the capture stops at the last
    // segment's cycle.
    if tier != OracleTier::Excluded {
        let mut lines = Vec::new();
        for (epoch, seg) in segs.iter().enumerate() {
            if let Some((first_dispatch, gap_end)) = dispatch_gap
                && epoch == first_dispatch
            {
                let _ = sink.take_through(gap_end);
            }
            let cycles = sink.take_through(seg.end_cycle);
            let Some(base) =
                trace::Epoch::anchor(seg).or(cycles.first().map(|(c, _)| *c))
            else {
                continue;
            };
            for (cycle, text) in cycles {
                lines.push(trace::Printed {
                    epoch: epoch as u32,
                    offset: cycle as i64 - base as i64,
                    text: trace::normalize_text(&text, &mut run_ids).unwrap_or(text),
                });
            }
        }
        lines.sort_unstable();
        trace.stdout = lines;
    }
    (Outcome::Trace(trace), None)
}

/// Check every raw traced value of `eid` against its static type `typ`
/// before trace normalization rewrites run identities and callables.
pub(crate) fn check_traced_types(
    segs: &[TraceSegment],
    eid: ExprId,
    typ: &Type,
    env: &Env,
) -> Option<String> {
    for (epoch, seg) in segs.iter().enumerate() {
        let anchor = trace::Epoch::anchor(seg).unwrap_or(0);
        for ev in seg.events.iter() {
            if let TraceEvent::Updated { cycle, id, value } = ev
                && *id == eid
                && !typ.is_a(env, value)
            {
                let offset = cycle.saturating_sub(anchor);
                let ty = format_with_flags(PrintFlag::DerefTVars, || typ.to_string());
                return Some(format!(
                    "epoch {epoch} offset {offset}: value {} is not of its type {ty}",
                    Naked(value),
                ));
            }
        }
    }
    None
}
/// How a subject's session reaches the runtime, on the program route
/// (`GXConfig::program`, the shell's script path): compiled with no
/// image machinery, compiled cold and written to a program image, or
/// restored warm from the image the cold run wrote.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Session {
    NoCache,
    Cold,
    Warm,
    /// No cache, with a debugger session attached that watches every
    /// binding the program wrote ([`watched`]).
    Watched,
}

impl Session {
    pub fn name(self) -> &'static str {
        match self {
            Session::NoCache => "nocache",
            Session::Cold => "cold",
            Session::Warm => "warm",
            Session::Watched => "watched",
        }
    }
}

/// `GRAPHIX_FUZZ_SESSIONS`: `0` disables the session runs; `N` runs
/// them on every Nth batched subject (default 4). The individual path
/// runs them whenever they are enabled.
fn sessions_every() -> usize {
    std::env::var("GRAPHIX_FUZZ_SESSIONS").ok().and_then(|v| v.parse().ok()).unwrap_or(4)
}

pub(crate) fn sessions_enabled() -> bool {
    sessions_every() > 0
}

pub(crate) fn sessions_sampled(i: usize) -> bool {
    let n = sessions_every();
    n > 0 && i % n == 0
}

/// The registration image every session run restores, built once per
/// process by a throwaway runtime; `None` when the image cannot be
/// built, in which case every session compiles its registration.
pub(crate) async fn registration_image() -> Option<Bytes> {
    static IMAGE: tokio::sync::OnceCell<Option<Bytes>> =
        tokio::sync::OnceCell::const_new();
    IMAGE
        .get_or_init(|| async {
            let (tx, _rx) = mpsc::channel(8);
            let (reg_tx, reg_rx) = oneshot::channel();
            let ctx = async {
                TestCtx::start(
                    config(tx, REGISTER, vec![], |_| {})?
                        .registration(RegistrationImage::save(reg_tx)),
                )
                .await
            }
            .await
            .ok()?;
            let image = reg_rx.await.ok().and_then(|r| r.ok());
            let _ = tokio::time::timeout(Duration::from_secs(2), ctx.shutdown()).await;
            image
        })
        .await
        .clone()
}

/// Every runtime restores the registration image built once per
/// process; without one it compiles its registration.
pub(crate) async fn registration_image_source() -> RegistrationImage {
    match registration_image().await {
        Some(bytes) => RegistrationImage::load(bytes),
        None => RegistrationImage::save(oneshot::channel().0),
    }
}

/// What a run does about the program image.
pub(crate) enum SessionImage {
    None,
    Write,
    Read(Bytes),
}

/// One run of a subject.
pub(crate) struct SubjectRun {
    pub(crate) outcome: Outcome,
    /// The program image a `Write` produced.
    pub(crate) image: Result<Bytes, NoImage>,
    /// The program's own fusion stats: the registration compiles with
    /// fusion off (or is restored), so nothing else contributes. `None`
    /// when the runtime did not answer.
    pub(crate) stats: Option<FusionStats>,
    /// It timed out inside one cycle: none started from the middle of its
    /// budget through the deadline ([`RunOpts::watch_progress`]).
    pub(crate) stalled: bool,
    /// Compile task forks recorded on the runtime's [`Control::compile_forks`].
    pub(crate) compile_forks: u64,
}

/// Why a `Write` run left no program image.
#[derive(Debug, Clone, PartialEq, Eq)]
pub(crate) enum NoImage {
    /// The runtime sent none: it did not get as far as writing one.
    Unwritten,
    /// The runtime tried and the write failed.
    Failed(String),
    /// The JIT could not be built, so the run was unfused and the program
    /// has no kernels to image: the environment, not the program.
    NoJit,
}

pub(crate) fn no_image() -> Result<Bytes, NoImage> {
    Err(NoImage::Unwritten)
}

impl SubjectRun {
    fn failed(outcome: Outcome) -> Self {
        SubjectRun {
            outcome,
            image: no_image(),
            stats: None,
            stalled: false,
            compile_forks: 0,
        }
    }
}

/// Run `code` under `mode` on the program route (`GXConfig::program`,
/// the shell's script path): the subject's module table behind a
/// resolver, the registration image restored, the program compiled or
/// restored at the runtime's construction, then driven. With `stats`,
/// the run also asks the runtime for its fusion stats.
pub(crate) async fn run_subject(
    code: &str,
    mode: Mode,
    route: Route,
    image: SessionImage,
    timeout: Duration,
    opts: RunOpts,
) -> SubjectRun {
    let RunOpts { stats, activations, watch_progress, watched, callable_reuse } = opts;
    let subj = match Subject::parse(code, "test") {
        Ok(s) => s,
        Err(e) => return SubjectRun::failed(Outcome::CompileErr(e.into())),
    };
    let program = Some(subj.program());
    let (registration, program, program_image, image_rx) = match image {
        SessionImage::Read(bytes) => (RegistrationImage::load(bytes), None, None, None),
        SessionImage::Write => {
            let (itx, irx) = oneshot::channel();
            (registration_image_source().await, program, Some(itx), Some(irx))
        }
        SessionImage::None => (registration_image_source().await, program, None, None),
    };
    let limits = Limits {
        trace: Some((subj.sched.max_events, subj.sched.max_cycles)),
        activations,
        callable_reuse,
    };
    let Started { ctx, mut rx, sink, mut exit } = match start_session(
        &subj,
        mode,
        registration,
        program,
        program_image,
        limits,
        watched,
        timeout,
    )
    .await
    {
        Ok(s) => s,
        Err(o) => return SubjectRun::failed(o),
    };
    // held before its first cycle where watched, and let run once the
    // session watches it
    let watcher = match watched {
        false => None,
        true => match watched::watch_all(&ctx.rt).await {
            Ok(w) => Some(w),
            Err(e) => {
                return SubjectRun::failed(Outcome::RuntimeErr(format!(
                    "debugger: {e:#}"
                )));
            }
        },
    };
    let drive = drive(&ctx, &mut rx, &mut exit, &subj, route, timeout, &sink);
    let (outcome, still) = match watch_progress {
        false => (drive.await.0, false),
        true => {
            let mut half = None;
            let watch = async {
                tokio::time::sleep(timeout / 2).await;
                half = Some(ctx.rt.control().cycles());
                future::pending::<()>().await
            };
            let (o, end) = tokio::select! {
                o = drive => o,
                _ = watch => unreachable!(),
            };
            let still = matches!((half, end), (Some(h), Some(e)) if h == e);
            (o, still)
        }
    };
    let outcome = match watcher {
        None => outcome,
        Some(w) => match w.failed(matches!(outcome, Outcome::Trace(_))).await {
            None => outcome,
            Some(e) => Outcome::RuntimeErr(format!("debugger: {e}")),
        },
    };
    let stalled = still && matches!(outcome, Outcome::Timeout(Containment::Deadline));
    // A wedged runtime never answers another request: abort first, then
    // never await it without a deadline.
    if matches!(outcome, Outcome::Timeout(_)) {
        ctx.rt.abort();
    }
    let grace = Duration::from_secs(2);
    let image = match image_rx {
        None => no_image(),
        Some(irx) => match tokio::time::timeout(grace, irx).await {
            Ok(Ok(Ok(p))) => Ok(p.image),
            Ok(Ok(Err(e))) if e.is::<graphix_compiler::rt::JitUnavailable>() => {
                Err(NoImage::NoJit)
            }
            Ok(Ok(Err(e))) => Err(NoImage::Failed(format!("{e:#}"))),
            Ok(Err(_)) | Err(_) => no_image(),
        },
    };
    let stats = match outcome {
        _ if !stats => None,
        Outcome::Timeout(_) => None,
        _ => tokio::time::timeout(timeout, ctx.fusion_stats())
            .await
            .ok()
            .and_then(Result::ok),
    };
    let compile_forks = ctx.rt.control().compile_forks();
    let _ = tokio::time::timeout(grace, ctx.shutdown()).await;
    SubjectRun { outcome, image, stats, stalled, compile_forks }
}

/// What a [`run_subject`] measures besides its outcome.
#[derive(Debug, Clone, Copy)]
pub(crate) struct RunOpts {
    /// Ask the runtime for the program's fusion stats.
    pub(crate) stats: bool,
    /// The live activations the runtime may hold, where they differ from
    /// the process's budget.
    pub(crate) activations: Option<u64>,
    /// Note whether a run that timed out started no cycle over the second
    /// half of its budget ([`SubjectRun::stalled`]).
    pub(crate) watch_progress: bool,
    /// Attach a debugger session that watches every binding the program
    /// wrote ([`Session::Watched`]).
    pub(crate) watched: bool,
    /// Whether dropped callables are parked for reuse (`Control::set_callable_reuse`).
    pub(crate) callable_reuse: bool,
}

impl Default for RunOpts {
    fn default() -> Self {
        Self {
            stats: false,
            activations: None,
            watch_progress: false,
            watched: false,
            callable_reuse: true,
        }
    }
}

/// [`run_subject`] for the image axis: the outcome and the image a
/// `Write` produced.
pub(crate) async fn run_session(
    code: &str,
    mode: Mode,
    route: Route,
    image: SessionImage,
    timeout: Duration,
    opts: RunOpts,
) -> (Outcome, Result<Bytes, NoImage>) {
    let run = run_subject(code, mode, route, image, timeout, opts).await;
    (run.outcome, run.image)
}

/// `code` under `mode` cold (writing the program image) and warm
/// (restored from it). A program that does not compile, or times out
/// before writing its image, has nothing to restore, so its warm outcome
/// is its cold one; a cold run that compiled but wrote no image makes the
/// warm outcome the write's failure, which the cold/warm pair reports.
pub async fn cold_warm(
    code: &str,
    mode: Mode,
    route: Route,
    timeout: Duration,
) -> (Outcome, Outcome) {
    cold_warm_with(code, mode, route, timeout, RunOpts::default()).await
}

async fn cold_warm_with(
    code: &str,
    mode: Mode,
    route: Route,
    timeout: Duration,
    opts: RunOpts,
) -> (Outcome, Outcome) {
    let (cold, image) =
        run_session(code, mode, route, SessionImage::Write, timeout, opts).await;
    let warm = match restorable(&cold, image) {
        Ok(image) => {
            let image = SessionImage::Read(image);
            run_session(code, mode, route, image, timeout, opts).await.0
        }
        Err(warm) => warm,
    };
    (cold, warm)
}

/// Write a program image once under `mode` and restore it for `mode` (when
/// `warm`) and/or `Mode::JitPar` (when `par_warm`).
pub(crate) async fn cold_warm_sessions(
    code: &str,
    mode: Mode,
    route: Route,
    warm: bool,
    par_warm: bool,
    timeout: Duration,
    opts: RunOpts,
) -> Vec<(Run, Outcome)> {
    let c = Run { mode, route, session: Session::Cold, callable_reuse: true };
    log_run("RUN", c);
    let (cold, image) =
        run_session(code, mode, route, SessionImage::Write, timeout, opts).await;
    log_run("DONE", c);
    let no_jit = matches!(image, Err(NoImage::NoJit));
    let restorable = restorable(&cold, image);
    let w = Run { mode, route, session: Session::Warm, callable_reuse: true };
    let pw =
        Run { mode: Mode::JitPar, route, session: Session::Warm, callable_reuse: true };
    let run_warm = |r: Run, img: SessionImage| async move {
        log_run("RUN", r);
        let o = run_session(code, r.mode, r.route, img, timeout, opts).await.0;
        log_run("DONE", r);
        o
    };
    let mut out = Vec::with_capacity(3);
    let needs_retry = |o: &Outcome| {
        matches!(o, Outcome::HarnessErr(_))
            || (matches!(o, Outcome::CompileErr(_) | Outcome::RuntimeErr(_))
                && !cold.agrees_with(o))
    };
    match restorable {
        Ok(bytes) => match (warm, par_warm) {
            (true, true) if serial_runs() => {
                let wo = run_warm(w, SessionImage::Read(bytes.clone())).await;
                let pwo = run_warm(pw, SessionImage::Read(bytes)).await;
                out.push((c, cold));
                out.push((w, wo));
                out.push((pw, pwo));
            }
            (true, true) => {
                let (wo, pwo) = tokio::join!(
                    run_warm(w, SessionImage::Read(bytes.clone())),
                    run_warm(pw, SessionImage::Read(bytes.clone())),
                );
                let wo = match needs_retry(&wo) {
                    true => run_warm(w, SessionImage::Read(bytes.clone())).await,
                    false => wo,
                };
                let pwo = match needs_retry(&pwo) {
                    true => run_warm(pw, SessionImage::Read(bytes)).await,
                    false => pwo,
                };
                out.push((c, cold));
                out.push((w, wo));
                out.push((pw, pwo));
            }
            (true, false) => {
                out.push((c, cold));
                out.push((w, run_warm(w, SessionImage::Read(bytes)).await));
            }
            (false, true) => {
                out.push((pw, run_warm(pw, SessionImage::Read(bytes)).await));
            }
            (false, false) => {}
        },
        Err(fallback) => {
            if warm {
                out.push((c, cold));
                out.push((w, fallback.clone()));
            }
            if par_warm {
                let pwo = if no_jit {
                    run_warm(pw, SessionImage::None).await
                } else {
                    fallback
                };
                out.push((pw, pwo));
            }
        }
    }
    out
}

/// The image a cold run leaves its warm run, else the warm outcome. The
/// runtime writes the image at its construction, so only a program whose
/// compile failed or outlived the deadline has none to restore; any other
/// run's missing image is the write's failure. A run whose JIT could not
/// be built ran unfused, as a warm run restored from nothing would, so
/// its warm outcome is its own.
pub(crate) fn restorable(
    cold: &Outcome,
    image: Result<Bytes, NoImage>,
) -> Result<Bytes, Outcome> {
    match (cold, image) {
        (
            Outcome::CompileErr(_)
            | Outcome::Timeout(Containment::Compile)
            | Outcome::HarnessErr(_),
            _,
        ) => Err(cold.clone()),
        (_, Ok(image)) => Ok(image),
        (_, Err(NoImage::NoJit)) => Err(cold.clone()),
        (_, Err(NoImage::Failed(e))) => {
            Err(Outcome::RuntimeErr(format!("the program image write failed: {e}")))
        }
        (_, Err(NoImage::Unwritten)) => {
            Err(Outcome::RuntimeErr("no program image was written".to_string()))
        }
    }
}
/// The scope of the subject's `inputs` module: under the program's own
/// `do` block (a restored image keeps the block's name from the cold
/// run).
fn input_scope(env: &Env, name: &str) -> Scope {
    let mut scope = Scope::root();
    for (path, names) in &env.lexical.binds {
        if Path::basename(&path.0) == Some("inputs") && names.get(name).is_some() {
            scope.lexical = path.clone();
            break;
        }
    }
    scope
}

/// The scope the subject's top level compiled in: the `inputs` module's
/// parent, where the aux modules (a callable's handler among them) are.
fn program_scope(env: &Env) -> Scope {
    let mut scope = Scope::root();
    for (path, _) in &env.lexical.binds {
        if Path::basename(&path.0) == Some("inputs") {
            let dir = Path::dirname(&path.0).unwrap_or("/");
            scope.lexical = graphix_compiler::expr::ModPath::from(
                dir.split('/').filter(|s| !s.is_empty()),
            );
            break;
        }
    }
    scope
}
