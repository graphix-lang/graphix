//! Differential oracle for the graphix fusion/JIT backend.
//!
//! A program runs under two configurations of the same front-end:
//! **interp** (`CFlag::FusionDisabled`, the node-walk reference) and
//! **jit** (fusion + cranelift, the system under test). For any
//! deterministic program they must produce the same observable result:
//! a per-cycle trace ([`trace::Trace`]) of every value `result` emits,
//! so extra fires, missing fires and wrong pacing are divergences too.
//! A program that never emits is an instant empty-trace agreement.
//! See `design/graphix_fuzz.md`.

pub mod callable;
pub mod corpus;
pub mod files;
pub mod generate;
pub mod image_fuzz;
pub mod mustreject;
pub mod mutate;
pub mod repl_fuzz;
pub mod schedule;
pub mod trace;
pub mod typemorph;
mod watched;

use ahash::AHashMap;
use arcstr::ArcStr;
use bytes::Bytes;
use compact_str::{CompactString, format_compact};
use graphix_compiler::rt::{
    CompRes, GXConfigBuilder, GXEvent, RegistrationImage, TraceEvent, TraceSegment,
};
use graphix_compiler::{
    FusionStats, ParMode, PrintFlag, Scope,
    env::Env,
    expr::{Expr, ExprId, Origin, VfsEntry, VfsResolver, parser},
    format_with_flags,
    typ::{Naked, Type},
};
use graphix_package::Package;
use graphix_package_core::testing::{TestCtx, TestState, config};
use netidx_core::path::Path;
use netidx_value::{ValArray, Value};
use parking_lot::Mutex;
use poolshark::local::LPooled;
use std::{
    collections::{BTreeMap, VecDeque},
    fmt, future,
    str::FromStr,
    time::Duration,
};
use tokio::sync::{mpsc, oneshot};

/// Every stdlib package, so generated programs can use the whole
/// language surface. Mirrors `graphix-tests`'s `TEST_REGISTER` (which is
/// `#[cfg(test)]`-gated and so not importable).
pub const REGISTER: &[&dyn Package] = graphix_package::package_refs!();

pub use graphix_package_core::testing::Mode;

/// The fork mode the fuzzer runs `mode` in: the node-walk's parallel runs
/// fork every fork point; the JIT's run the default mode over a tiny
/// base wake threshold ([`AUTO_T`]), exercising `Auto`'s probes, shapes
/// and feedback; the serial modes fork nothing, whatever
/// `GRAPHIX_PAR` says.
pub fn fuzz_par(mode: Mode) -> ParMode {
    match mode {
        Mode::Par => ParMode::Force,
        Mode::JitPar => ParMode::Auto,
        Mode::Interp | Mode::Jit | Mode::Unpruned => ParMode::Off,
    }
}

/// The base wake threshold, in ticks, fixed for the fuzzer's `Auto` runs.
/// Sites still account for observed overhead and unprofitable forks.
pub const AUTO_T: u64 = 4;

/// `GRAPHIX_FUZZ_FORK=0` disables the forced-fork runs (default on).
fn par_enabled() -> bool {
    std::env::var("GRAPHIX_FUZZ_FORK").map_or(true, |v| v != "0")
}

/// `GRAPHIX_FUZZ_CLEANUP=0` disables the post-delete cleanup/leak oracle
/// (default on).
fn cleanup_enabled() -> bool {
    std::env::var("GRAPHIX_FUZZ_CLEANUP").map_or(true, |v| v != "0")
}

/// How a `callable-v1` program's dispatch epochs are delivered (see
/// [`callable::CallSpec`]). Programs with no callable header behave
/// identically on both routes.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Route {
    /// Injections on the driver's argument bindings — the in-language
    /// call, driven by the schedule machinery verbatim.
    InLanguage,
    /// `GXHandle::compile_callable` + `Callable::call` — the embedder
    /// path every GUI/TUI handler dispatch takes.
    Dispatch,
}

/// The result of running one program under one mode.
#[derive(Debug, Clone)]
pub enum Outcome {
    /// Ran to quiescence (or the trace budget): the per-cycle history
    /// of everything `result` emitted. A bottom program is an empty
    /// trace — agreement, resolved instantly at quiescence.
    Trace(trace::Trace),
    /// Did not compile (parse / typecheck error).
    CompileErr(String),
    /// Runtime error / the runtime died before producing a result.
    RuntimeErr(String),
    /// The runtime could not start because the OS refused a thread or memory:
    /// a harness failure, never an agreement with itself or another run.
    HarnessErr(String),
    /// Contained outside the language: neither quiesced nor hit the
    /// trace budget within the wall-clock backstop, or the stack budget
    /// aborted it first.
    Timeout(Containment),
    /// Accepted by the check alone ([`check_only`]): only the check side
    /// of a [`Pair::Check`] holds it.
    Checked,
    /// A traced value of the last expression failed `Type::is_a` against
    /// that expression's static type: a type soundness bug.
    TypeViolation(String),
}

/// `o` for a person: values by their Display, at most 2048 bytes (a
/// clipped render ends in `…clipped`), so a huge value costs neither
/// stack nor time.
pub fn render(o: &Outcome) -> String {
    const LIMIT: usize = 2048;
    struct Clip(String);
    impl fmt::Write for Clip {
        fn write_str(&mut self, s: &str) -> fmt::Result {
            let room = LIMIT - self.0.len();
            if s.len() <= room {
                self.0.push_str(s);
                return Ok(());
            }
            let mut i = room;
            while !s.is_char_boundary(i) {
                i -= 1;
            }
            self.0.push_str(&s[..i]);
            Err(fmt::Error)
        }
    }
    let mut c = Clip(String::new());
    if fmt::write(&mut c, format_args!("{}", Rendered(o))).is_err() {
        c.0.push_str(" …clipped");
    }
    c.0
}

struct Rendered<'a>(&'a Outcome);

impl fmt::Display for Rendered<'_> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self.0 {
            Outcome::Trace(t) => {
                f.write_str("Trace(")?;
                for (i, e) in t.epochs.iter().enumerate() {
                    f.write_str(if i == 0 { "[" } else { "; [" })?;
                    for (j, (o, v)) in e.events.iter().enumerate() {
                        if j > 0 {
                            f.write_str(" ")?;
                        }
                        write!(f, "{o}:{}", Naked(v))?;
                    }
                    f.write_str(if e.capped { " …capped]" } else { "]" })?;
                }
                for (i, l) in t.stdout.iter().enumerate() {
                    f.write_str(if i == 0 { "; stdout=[" } else { " | " })?;
                    write!(f, "{l}")?;
                }
                if !t.stdout.is_empty() {
                    f.write_str("]")?;
                }
                if let Some(code) = t.exit {
                    write!(f, "; exit={code}")?;
                }
                f.write_str(")")
            }
            Outcome::CompileErr(e) => {
                f.write_str("CompileErr(")?;
                for (i, l) in e.split('\n').enumerate() {
                    if i > 0 {
                        f.write_str(" | ")?;
                    }
                    f.write_str(l)?;
                }
                f.write_str(")")
            }
            Outcome::RuntimeErr(e) => {
                write!(f, "RuntimeErr({})", e.lines().next().unwrap_or(""))
            }
            Outcome::HarnessErr(e) => {
                write!(f, "HarnessErr({})", e.lines().next().unwrap_or(""))
            }
            Outcome::Timeout(c) => write!(f, "Timeout({c:?})"),
            Outcome::Checked => f.write_str("Checked"),
            Outcome::TypeViolation(e) => write!(f, "TypeViolation({e})"),
        }
    }
}

/// What stopped a run. Runtime limits agree with one another because
/// the first one reached depends on descent speed; construction agrees
/// only with construction.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Containment {
    Deadline,
    StackBudget,
    ActivationBudget,
    /// Runtime construction (compilation, linking or image restore)
    /// outlived the deadline. A confirmed node-walk construction timeout
    /// is a finding of its own (`Pair::Construction`).
    Compile,
}

impl Containment {
    fn agrees_with(self, other: Self) -> bool {
        matches!(self, Self::Compile) == matches!(other, Self::Compile)
    }

    pub(crate) fn from_control(control: &graphix_compiler::Control) -> Option<Self> {
        control.budget_aborted().then(|| match control.stopped_by() {
            Some(graphix_compiler::StopCause::Activations) => {
                Containment::ActivationBudget
            }
            _ => Containment::StackBudget,
        })
    }
}

/// Strip the counters fresh names carry, so drift between two independent
/// compiles neither hides nor fakes a diagnostic difference: tvar numbers
/// (`'_6070` -> `'_N`) and ids after a `#` (`<abstract#12>`, the block
/// scopes `#do123`, `#fn45`, the names a lowering binds, `#seqv4611_1` ->
/// `#seqvN_1`), a place-named scope's whole place (`#do3.5.1~9fa2` ->
/// `#doN`).
fn normalize_diag(s: &str) -> String {
    let mut out = String::with_capacity(s.len());
    let mut flushed = 0;
    for (_, head, end) in trace::scan_run_ids(s, true) {
        out.push_str(&s[flushed..head]);
        out.push('N');
        flushed = end;
    }
    out.push_str(&s[flushed..]);
    out
}

impl Outcome {
    /// The trace of a pure synchronous program producing `v` once at
    /// init — offset 0, single epoch. Test convenience.
    pub fn single(v: Value) -> Outcome {
        Outcome::Trace(trace::Trace {
            epochs: vec![trace::Epoch { events: vec![(0, v)], capped: false }],
            stdout: Vec::new(),
            exit: None,
        })
    }

    /// Whether two outcomes are observably equivalent. Traces compare
    /// structurally; different outcome kinds always disagree; two
    /// rejections agree on the same diagnostics (counters aside); other
    /// same-kind outcomes agree without comparing mode-dependent messages.
    pub fn agrees_with(&self, other: &Outcome) -> bool {
        use Outcome::*;
        match (self, other) {
            (Trace(a), Trace(b)) => a.agrees_with(b),
            // both-reject agrees only on identical diagnostics (modulo
            // counter drift); RuntimeErr messages are mode-dependent
            (CompileErr(a), CompileErr(b)) => normalize_diag(a) == normalize_diag(b),
            (RuntimeErr(_), RuntimeErr(_)) => true,
            (TypeViolation(_), TypeViolation(_)) => true,
            // a node-walk budget beside a JIT deadline is settled by
            // `Oracle::settle`, which knows the engines
            (Timeout(a), Timeout(b)) => a.agrees_with(*b),
            _ => false,
        }
    }

    fn needs_slow_retry(&self, other: &Self) -> bool {
        use Outcome::Timeout;
        match (self, other) {
            (Timeout(Containment::Compile), Timeout(c)) => *c != Containment::Compile,
            (Timeout(_), Timeout(_)) => false,
            (Timeout(_), _) => true,
            _ => false,
        }
    }

    /// A trace that shows anything: an event or a printed line.
    pub fn has_events(&self) -> bool {
        matches!(self, Outcome::Trace(t)
            if !t.stdout.is_empty() || t.epochs.iter().any(|e| !e.events.is_empty()))
    }

    /// [`Self::agrees_with`] at a [`Strength`].
    pub fn agrees_at(&self, other: &Outcome, s: Strength) -> bool {
        use Outcome::*;
        match (s, self, other) {
            (Strength::Final, Trace(a), Trace(b)) => a.agrees_final(b),
            // a Timeout beside a trace goes through the ladder's slow retry
            (Strength::Kind, Trace(_), Trace(_)) => true,
            _ => self.agrees_with(other),
        }
    }

    /// Coarse variant discriminant, for the "same bug" bucket key.
    pub fn kind(&self) -> u8 {
        match self {
            Outcome::Trace(_) => 0,
            Outcome::CompileErr(_) => 1,
            Outcome::RuntimeErr(_) => 2,
            Outcome::Timeout(_) => 3,
            Outcome::Checked => 4,
            Outcome::TypeViolation(_) => 5,
            Outcome::HarnessErr(_) => 6,
        }
    }
}

/// Run `code` (a wrapper: optional headers + expression body, see
/// [`Subject`]) under `mode`, returning the per-cycle trace of
/// everything `result` emitted across every epoch, or why nothing ran.
/// A fresh `ExecState` is created per call so fusion state and the
/// per-context JIT never leak between runs.
pub async fn run_program(code: &str, mode: Mode, timeout: Duration) -> Outcome {
    run_program_routed(code, mode, Route::InLanguage, timeout).await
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
enum CheckOnly {
    Accept,
    Refused,
    Panicked,
    Timeout,
}

/// [`check_only`] on a reusable runtime: starts `rt` lazily and recycles it
/// only if a check times out.
async fn check_only_with(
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
enum CompileOutcome {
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

/// What a session's runtime may hold: its trace's events and cycles, and
/// its live activations where they differ from the process's budget.
#[derive(Debug, Default, Clone, Copy)]
struct Limits {
    trace: Option<(usize, u64)>,
    activations: Option<u64>,
}

/// Runtime configuration under `mode` with `resolvers`, the fuzzer's fork
/// and prune policy, `limits`, and `seed` run over the context.
fn runtime_config(
    resolvers: Vec<graphix_compiler::expr::ResolverRef>,
    mode: Mode,
    registration: RegistrationImage,
    limits: Limits,
    sub: mpsc::Sender<poolshark::global::GPooled<Vec<GXEvent>>>,
    seed: impl FnOnce(&mut TestState),
) -> anyhow::Result<GXConfigBuilder> {
    let cfg = config(sub, REGISTER, resolvers, move |ctx| {
        seed(ctx);
        ctx.control.set_par_mode(fuzz_par(mode));
        ctx.control.set_prune_mode(mode.prune());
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
fn is_os_start_error(e: &anyhow::Error) -> bool {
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
async fn compile_with_stats(code: &str, mode: Mode, timeout: Duration) -> CompileOutcome {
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
) -> Outcome {
    let outcome = drive_inner(ctx, Some(rx), subj, route, timeout, sink, None).await;
    finish_drive(ctx, exit, outcome)
}

async fn drive_loaded(
    ctx: &TestCtx,
    exit: &mut oneshot::Receiver<i32>,
    subj: &Subject,
    route: Route,
    timeout: Duration,
    sink: &graphix_package_core::PrintSink,
    compiled: CompRes,
) -> Outcome {
    let outcome =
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

fn budget_containment(ctx: &TestCtx) -> Outcome {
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
    rx: Option<&mut mpsc::Receiver<poolshark::global::GPooled<Vec<GXEvent>>>>,
    subj: &Subject,
    route: Route,
    timeout: Duration,
    sink: &graphix_package_core::PrintSink,
    preloaded: Option<CompRes>,
) -> Outcome {
    let Subject { sched, spec, tier, .. } = subj;
    let (spec, tier) = (spec.as_ref(), *tier);
    // one wall-clock deadline for the whole drive (a backstop for a
    // wedged evaluator) and one concurrent drain of the event channel
    let deadline_at = tokio::time::Instant::now() + timeout;
    let deadline = tokio::time::sleep_until(deadline_at);
    tokio::pin!(deadline);
    let total_epochs = 1
        + sched.epochs.len()
        + spec.map_or(0, |c| c.epochs.len())
        + usize::from(spec.is_some() && route == Route::Dispatch);
    let mut epochs_left = total_epochs;
    let drain = async {
        if let Some(rx) = rx {
            while rx.recv().await.is_some() {}
        }
        future::pending::<()>().await
    };
    tokio::pin!(drain);
    // A deadline breach is `Timeout` on every step. The interrupt stops
    // the runtime, so a step that completes after it cannot be trusted;
    // reclassifying is a race. `check()` retries one-sided timeouts at a
    // bigger budget.
    macro_rules! step_or_timeout {
        ($fut:expr, $on_ok:pat => $ok:expr, $on_err:pat => $err:expr) => {{
            let f = $fut;
            tokio::pin!(f);
            tokio::select! {
                biased;
                r = &mut f => match r { $on_ok => $ok, $on_err => $err },
                _ = &mut drain => unreachable!(),
                _ = &mut deadline => {
                    ctx.rt.interrupt();
                    let _ =
                        tokio::time::timeout(Duration::from_millis(750), &mut f).await;
                    return Outcome::Timeout(Containment::Deadline);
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
                Err(e) => return Outcome::RuntimeErr(format!("trace_wait_idle: {e}"))
            );
            if tier == OracleTier::FinalValues {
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
                                return Outcome::RuntimeErr(format!("wait_replies: {e}"));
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
                            return Outcome::RuntimeErr(format!("trace_wait_idle: {e}"))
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
            Err(e) => return Outcome::CompileErr(format!("{e:?}"))
        ),
    };
    // dropping it deletes the program's node
    let compiled = &compiled;
    let last = compiled.exprs.last().expect("compile returned no exprs");
    let eid = last.id;
    let mut segs = Vec::with_capacity(1 + sched.epochs.len());
    let mut dispatch_gap: Option<(usize, u64)> = None;
    segs.push(wait_settled!());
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
            Err(e) => return Outcome::RuntimeErr(format!("{kind} {name}: {e}"))
        );
        refs.insert(name, r);
    }
    let inject_epochs =
        sched.epochs.iter().chain(in_lang.into_iter().flat_map(|c| c.epochs.iter()));
    for ep in inject_epochs {
        let sets: Vec<(graphix_compiler::BindId, Value)> =
            ep.iter().map(|(name, v)| (refs[name.as_str()].bid, v.value())).collect();
        if let Err(e) = ctx.rt.set_many(sets) {
            return Outcome::RuntimeErr(format!("set_many: {e}"));
        }
        segs.push(wait_settled!());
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
                return Outcome::RuntimeErr(format!("handler {}: {e}", c.handler));
            }
        );
        let lambda = match r.last.clone() {
            Some(v) => v,
            None => {
                return Outcome::RuntimeErr(format!(
                    "handler {} has no value",
                    c.handler
                ));
            }
        };
        let cb = step_or_timeout!(
            ctx.rt.compile_callable(lambda),
            Ok(cb) => cb,
            Err(e) => {
                return Outcome::RuntimeErr(format!("compile_callable: {e}"));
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
                    return Outcome::RuntimeErr(format!("gap compile: {e}"));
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
                    return Outcome::RuntimeErr(format!("dispatch: {e}"));
                }
            );
            segs.push(wait_settled!());
        }
    }
    if let Some(err) = check_traced_types(&segs, eid, &last.typ, &compiled.env) {
        return Outcome::TypeViolation(err);
    }
    let mut run_ids = trace::RunIds::default();
    let mut trace = trace::Trace::from_segments_with_ids(&segs, eid, &mut run_ids);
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
    Outcome::Trace(trace)
}

/// Check every raw traced value of `eid` against its static type `typ`
/// before trace normalization rewrites run identities and callables.
fn check_traced_types(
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

/// The reserved metamorphic-twin poison tag: a generated twin program
/// settles an epoch on a `` `TwinDiverged `` value when its own invariant
/// fails: its equivalent write routes disagree, or its `seqq` lost a request.
/// Scanned on each epoch's final value, through composites. No other program
/// may produce it.
pub const TWIN_TAG: &str = "TwinDiverged";

fn value_has_tag(v: &Value, tag: &str) -> bool {
    let mut stack: LPooled<Vec<Value>> = LPooled::take();
    stack.push(v.clone());
    while let Some(v) = stack.pop() {
        match v {
            Value::String(s) if &*s == tag => return true,
            Value::Array(a) => stack.extend(a.iter().cloned()),
            Value::Error(e) => stack.push((*e).clone()),
            Value::Map(m) => {
                for (k, v) in m.into_iter() {
                    stack.push(k.clone());
                    stack.push(v.clone());
                }
            }
            _ => (),
        }
    }
    false
}

/// Scan an outcome for a settled twin violation.
fn twin_violation(o: &Outcome) -> bool {
    match o {
        Outcome::Trace(t) => {
            t.final_values().iter().any(|v| v.is_some_and(|v| value_has_tag(v, TWIN_TAG)))
        }
        _ => false,
    }
}

/// Which comparison strength a program's oracle runs at, decided from
/// its text so every protocol recomputes the same tier.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum OracleTier {
    /// Pure/deterministic programs: exact per-cycle trace agreement.
    Exact,
    /// Value-deterministic async: IO pacing races trace quiescence, but
    /// each epoch's settled value is deterministic, so per-epoch finals
    /// are compared.
    FinalValues,
    /// Value-nondeterministic (rand, wall time, tempdir paths): no value
    /// comparison is sound. The shapes still run for crash coverage.
    Excluded,
}

/// How strongly a comparison holds two outcomes to each other.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Strength {
    /// Whole traces: every epoch's offsets and values, and the output.
    Exact,
    /// Each epoch's settled value.
    Final,
    /// Only what does not depend on values: two traces, compatible
    /// containments, or matching rejections; runtime `Trace`/`Timeout`/
    /// `RuntimeErr` disagreements drop in [`Oracle::settle`], so only
    /// compile verdicts, type soundness, and crashes record.
    Kind,
}

impl Strength {
    /// The program's tier on its own route; settled values where the
    /// dispatch route's cycle offsets enter, which are not contractual;
    /// the outcome's kind for a program whose values are not comparable.
    pub fn of(pair: Pair, tier: OracleTier) -> Self {
        match tier {
            OracleTier::Excluded => Strength::Kind,
            OracleTier::FinalValues => Strength::Final,
            // the routes pace a program differently
            OracleTier::Exact if pair == Pair::Route => Strength::Final,
            OracleTier::Exact => Strength::Exact,
        }
    }
}

/// Whether `code` names `marker` as a whole name: not as the tail of a
/// longer identifier (`error(` does not name `or(`); a `::member` marker
/// is a path's member wherever it stands.
fn mentions(code: &str, marker: &str) -> bool {
    code.match_indices(marker).any(|(i, _)| {
        marker.starts_with("::")
            || !code[..i]
                .chars()
                .next_back()
                .is_some_and(|c| c.is_alphanumeric() || c == '_')
    })
}

/// `code` with every comment and string literal's text blanked, so a
/// marker in a comment or text is not a call; what a string interpolates
/// is code and stays.
fn code_only(code: &str) -> String {
    graphix_compiler::expr::parser::blank_strings_and_comments(code)
}

/// A program's code lines with the pure time arithmetic, which reads no
/// clock, renamed out of `sys::time`.
fn clock_free(code: &str) -> String {
    let mut code = code_only(code);
    for f in ["add_dur", "sub_dur", "add", "sub", "diff", "scale"] {
        code = code.replace(&format!("sys::time::{f}("), "pure_time(");
    }
    code
}

/// Whether a hang of `prog` may be the environment's: it reads the
/// clock, the network, a process or randomness.
fn environmental_hang(prog: &str) -> bool {
    let code = clock_free(prog);
    ["rand::", "sys::time", "sys::net", "sys::process", "http::"]
        .iter()
        .any(|m| mentions(&code, m))
}

/// Whether one run of `prog` did nothing where the other did not finish:
/// a program on the environment reaches its runaway only if a subscribe, a
/// timer or a process answers in time.
fn environment_stopped_it(prog: &str, a: &Outcome, b: &Outcome) -> bool {
    let idle = |t: &Outcome| matches!(t, Outcome::Trace(_)) && !t.has_events();
    let running =
        |t: &Outcome| matches!(t, Outcome::Timeout(c) if *c != Containment::Compile);
    ((idle(a) && running(b)) || (running(a) && idle(b))) && environmental_hang(prog)
}

/// Classify a program. Markers are matched on code lines only. The
/// Excluded list is empirical; selfcheck polices it — a marker missing
/// from it shows up as a final-strength flake.
pub fn oracle_tier(code: &str) -> OracleTier {
    let code = clock_free(code);
    let code = code.as_str();
    // Value-nondeterministic sources: random values, wall-clock time
    // (`throttle` reads it outside sys::), a create-new open racing the
    // sibling engine in the shared sandbox, generated temp paths, netidx
    // registration timing, OS-assigned ports, and child processes: a
    // child's lifetime is program data (`sleep 0.2; exit 3`), so the
    // epoch its exit or output lands in is the wall clock's, not the
    // settle grace's.
    let excluded = [
        "rand::",
        "throttle",
        "`CreateNew",
        "sys::time",
        "sys::net",
        "sys::process::spawn",
        "::tempdir",
        "tempdir::",
        "::server_addr",
        "::local_addr",
        "::peer_addr",
    ];
    if excluded.iter().any(|m| mentions(code, m)) {
        return OracleTier::Excluded;
    }
    // Functions have no order, and under `Any` a closure orders by the id
    // its compile minted, which a forked compile mints in any order: a
    // program that orders `Any` values beside a lambda is nondeterministic
    let orders = ["Map<Any", "sort", "dedup", "min(", "max("];
    if mentions(code, "Any")
        && code.contains('|')
        && orders.iter().any(|m| code.contains(m))
    {
        return OracleTier::Excluded;
    }
    // An fs mutation racing an fs observation: nothing orders two async
    // IO builtins unless the program threads a data edge between them.
    // One-sided fs programs keep their value comparison.
    let fs_mutators = [
        "sys::fs::write_all",
        "sys::fs::create_dir",
        "sys::fs::remove_dir",
        "sys::fs::remove_file",
    ];
    let fs_observers = [
        "sys::fs::read_all",
        "sys::fs::readdir",
        "sys::fs::metadata",
        "sys::fs::is_file",
        "sys::fs::is_dir",
        "sys::fs::watch",
    ];
    if fs_mutators.iter().any(|m| mentions(code, m))
        && fs_observers.iter().any(|m| mentions(code, m))
    {
        return OracleTier::Excluded;
    }
    // the async readers land their reply in whichever cycle the scheduler
    // allows, like sys:: and http::
    let async_markers = [
        "sys::",
        "http::",
        "json::read",
        "toml::read",
        "pack::read",
        "xls::",
        "db::",
        "sqlite::",
    ];
    if async_markers.iter().any(|m| mentions(code, m)) {
        // FinalValues assumes the async values themselves settle
        // deterministically; a `<-` weaves arrival order into state, and
        // the fire-count/arrival-order-sensitive builtins leak it too.
        // `iter(` and `range(` are self-clocked sequences: one element per
        // cycle, so anything async landing beside one samples whichever
        // element that cycle held.
        let fire_count_sensitive = [
            "count(", "mean(", "min(", "max(", "all(", "and(", "or(", "any(", "queue(",
            "queuefn(", "take(", "skip(", "window(", "iterq", "iter(", "range(",
            "group(", "hold(",
        ];
        if code.contains("<-") || fire_count_sensitive.iter().any(|m| mentions(code, m)) {
            return OracleTier::Excluded;
        }

        // Handles order by identity, a run's (book/src/stdlib/sys.md): a
        // sort of them, or a fold, search or print of a map they key,
        // differs between two runs by the language's own rule. A map's
        // `Collection` traversal visits it in key order
        let handles = [
            "stdin", "stdout", "stderr", "::open", "tcp::", "tls::", "watch::", "db::",
            "sqlite::", "http::",
        ];
        let orders = ["sort", "dedup", "map::fold_kv", "Collection::", "print", "dbg("];
        if handles.iter().any(|m| mentions(code, m))
            && orders.iter().any(|m| mentions(code, m))
        {
            return OracleTier::Excluded;
        }
        return OracleTier::FinalValues;
    }
    OracleTier::Exact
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

fn sessions_enabled() -> bool {
    sessions_every() > 0
}

fn sessions_sampled(i: usize) -> bool {
    let n = sessions_every();
    n > 0 && i % n == 0
}

/// The registration image every session run restores, built once per
/// process by a throwaway runtime; `None` when the image cannot be
/// built, in which case every session compiles its registration.
async fn registration_image() -> Option<Bytes> {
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
async fn registration_image_source() -> RegistrationImage {
    match registration_image().await {
        Some(bytes) => RegistrationImage::load(bytes),
        None => RegistrationImage::save(oneshot::channel().0),
    }
}

/// What a run does about the program image.
enum SessionImage {
    None,
    Write,
    Read(Bytes),
}

/// One run of a subject.
struct SubjectRun {
    outcome: Outcome,
    /// The program image a `Write` produced.
    image: Result<Bytes, NoImage>,
    /// The program's own fusion stats: the registration compiles with
    /// fusion off (or is restored), so nothing else contributes. `None`
    /// when the runtime did not answer.
    stats: Option<FusionStats>,
    /// It timed out inside one cycle: none started from the middle of its
    /// budget to its last twentieth ([`RunOpts::watch_progress`]).
    stalled: bool,
}

/// Why a `Write` run left no program image.
#[derive(Debug, Clone, PartialEq, Eq)]
enum NoImage {
    /// The runtime sent none: it did not get as far as writing one.
    Unwritten,
    /// The runtime tried and the write failed.
    Failed(String),
    /// The JIT could not be built, so the run was unfused and the program
    /// has no kernels to image: the environment, not the program.
    NoJit,
}

fn no_image() -> Result<Bytes, NoImage> {
    Err(NoImage::Unwritten)
}

impl SubjectRun {
    fn failed(outcome: Outcome) -> Self {
        SubjectRun { outcome, image: no_image(), stats: None, stalled: false }
    }
}

/// Run `code` under `mode` on the program route (`GXConfig::program`,
/// the shell's script path): the subject's module table behind a
/// resolver, the registration image restored, the program compiled or
/// restored at the runtime's construction, then driven. With `stats`,
/// the run also asks the runtime for its fusion stats.
async fn run_subject(
    code: &str,
    mode: Mode,
    route: Route,
    image: SessionImage,
    timeout: Duration,
    opts: RunOpts,
) -> SubjectRun {
    let RunOpts { stats, activations, watch_progress, watched } = opts;
    let subj = match Subject::parse(code, "test") {
        Ok(s) => s,
        Err(e) => return SubjectRun::failed(Outcome::CompileErr(e)),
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
        false => (drive.await, false),
        true => {
            // sampled before the deadline: its interrupt lets the runtime
            // start cycles again
            let mut still = false;
            let watch = async {
                tokio::time::sleep(timeout / 2).await;
                let half = ctx.rt.control().cycles();
                tokio::time::sleep(timeout / 2 - timeout / 20).await;
                still = half == ctx.rt.control().cycles();
                future::pending::<()>().await
            };
            let o = tokio::select! {
                o = drive => o,
                _ = watch => unreachable!(),
            };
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
    let _ = tokio::time::timeout(grace, ctx.shutdown()).await;
    SubjectRun { outcome, image, stats, stalled }
}

/// What a [`run_subject`] measures besides its outcome.
#[derive(Debug, Default, Clone, Copy)]
struct RunOpts {
    /// Ask the runtime for the program's fusion stats.
    stats: bool,
    /// The live activations the runtime may hold, where they differ from
    /// the process's budget.
    activations: Option<u64>,
    /// Note whether a run that timed out started no cycle over the second
    /// half of its budget, its last twentieth aside ([`SubjectRun::stalled`]).
    watch_progress: bool,
    /// Attach a debugger session that watches every binding the program
    /// wrote ([`Session::Watched`]).
    watched: bool,
}

/// [`run_subject`] for the image axis: the outcome and the image a
/// `Write` produced.
async fn run_session(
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
async fn cold_warm_sessions(
    code: &str,
    mode: Mode,
    route: Route,
    warm: bool,
    par_warm: bool,
    timeout: Duration,
    opts: RunOpts,
) -> Vec<(Run, Outcome)> {
    let c = Run { mode, route, session: Session::Cold };
    log_run("RUN", c);
    let (cold, image) =
        run_session(code, mode, route, SessionImage::Write, timeout, opts).await;
    log_run("DONE", c);
    let no_jit = matches!(image, Err(NoImage::NoJit));
    let restorable = restorable(&cold, image);
    let w = Run { mode, route, session: Session::Warm };
    let pw = Run { mode: Mode::JitPar, route, session: Session::Warm };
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
fn restorable(cold: &Outcome, image: Result<Bytes, NoImage>) -> Result<Bytes, Outcome> {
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

/// Compiler/runtime resource counts checked after deleting a loaded program.
/// Monotonic growth across repeated load → run → delete cycles is a leak.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
struct Held {
    store_len: usize,
    aliases_len: usize,
    ref_var_keys: usize,
    ref_var_total: usize,
    by_id_len: usize,
    lambda_defs_len: usize,
    lowerings_len: usize,
    nodes_len: usize,
    outstanding: usize,
    trait_methods: usize,
    trait_defs: usize,
    impls: usize,
    kept_traits: usize,
    poly_binds: usize,
    lexical_binds: usize,
    lexical_typedefs: usize,
    lexical_traits: usize,
    lexical_modules: usize,
    names: usize,
    kept_impls: usize,
    abstract_reps: usize,
}

impl Held {
    async fn snapshot(ctx: &TestCtx) -> anyhow::Result<Self> {
        let s = ctx.rt.env_stats().await?;
        let env = ctx.rt.get_env().await?;
        macro_rules! names {
            ($m:expr) => {
                (&$m).into_iter().map(|(_, names)| names.len()).sum::<usize>()
            };
        }
        Ok(Held {
            store_len: s.store_len,
            aliases_len: s.aliases_len,
            ref_var_keys: s.ref_var_keys,
            ref_var_total: s.ref_var_total,
            by_id_len: s.by_id_len,
            lambda_defs_len: s.lambda_defs_len,
            lowerings_len: s.lowerings_len,
            nodes_len: s.nodes_len,
            outstanding: s.outstanding,
            trait_methods: env.trait_methods.len(),
            trait_defs: env.trait_defs.len(),
            impls: names!(*env.impls),
            kept_traits: env.kept_traits.len(),
            poly_binds: env.poly_binds.len(),
            lexical_binds: names!(env.lexical.binds),
            lexical_typedefs: names!(env.lexical.typedefs),
            lexical_traits: names!(env.lexical.traits),
            lexical_modules: env.lexical.modules.len(),
            names: env.names.len(),
            kept_impls: env.kept_impls.len(),
            abstract_reps: env.abstract_reps.len(),
        })
    }

    fn fields(&self) -> [(&'static str, usize); 21] {
        [
            ("store_len", self.store_len),
            ("aliases_len", self.aliases_len),
            ("ref_var_keys", self.ref_var_keys),
            ("ref_var_total", self.ref_var_total),
            ("by_id_len", self.by_id_len),
            ("lambda_defs_len", self.lambda_defs_len),
            ("lowerings_len", self.lowerings_len),
            ("nodes_len", self.nodes_len),
            ("outstanding", self.outstanding),
            ("trait_methods", self.trait_methods),
            ("trait_defs", self.trait_defs),
            ("impls", self.impls),
            ("kept_traits", self.kept_traits),
            ("poly_binds", self.poly_binds),
            ("lexical_binds", self.lexical_binds),
            ("lexical_typedefs", self.lexical_typedefs),
            ("lexical_traits", self.lexical_traits),
            ("lexical_modules", self.lexical_modules),
            ("names", self.names),
            ("kept_impls", self.kept_impls),
            ("abstract_reps", self.abstract_reps),
        ]
    }

    fn grew_over(&self, base: &Self) -> bool {
        self.fields().iter().zip(base.fields()).any(|((_, a), (_, b))| *a > b)
    }

    /// Fields that grew strictly monotonically across `base -> mid -> self`.
    fn grew_same(
        &self,
        mid: &Self,
        base: &Self,
    ) -> Vec<(&'static str, usize, usize, usize)> {
        self.fields()
            .into_iter()
            .zip(mid.fields())
            .zip(base.fields())
            .filter_map(|(((name, c), (_, b)), (_, a))| {
                (b > a && c > b).then_some((name, a, b, c))
            })
            .collect()
    }
}

/// A long-lived runtime reused sequentially across subjects in a batch child
/// (or across confirmation rounds in [`cleanup_check`]).
struct PersistentRt {
    watched: bool,
    check_cleanup: bool,
    ctx: TestCtx,
    sink: graphix_package_core::PrintSink,
    exit: oneshot::Receiver<i32>,
    drainer: tokio::task::JoinHandle<()>,
    flush_drainer: mpsc::Sender<oneshot::Sender<()>>,
    last_held: Held,
}

impl PersistentRt {
    async fn start(
        mode: Mode,
        watched: bool,
        activations: Option<u64>,
        timeout: Duration,
    ) -> Result<Self, Outcome> {
        let (tx, mut rx) = mpsc::channel(64);
        let (flush_drainer, mut flush_rx) = mpsc::channel::<oneshot::Sender<()>>(1);
        let sink = graphix_package_core::PrintSink::default();
        let (exit_req, exit) = graphix_package_core::ExitRequest::new();
        let seeded = sink.clone();
        let registration = registration_image_source().await;
        let limits = Limits { trace: None, activations };
        let cfg = runtime_config(vec![], mode, registration, limits, tx, move |ctx| {
            ctx.libstate.set(seeded);
            ctx.libstate.set(exit_req);
        });
        let drainer = tokio::spawn(async move {
            loop {
                tokio::select! {
                    biased;
                    ev = rx.recv() => {
                        if ev.is_none() {
                            break;
                        }
                    }
                    ack = flush_rx.recv() => {
                        let Some(ack) = ack else { break };
                        while rx.try_recv().is_ok() {}
                        let _ = ack.send(());
                    }
                }
            }
        });
        let init = async move { TestCtx::start(cfg?).await };
        let ctx = match tokio::time::timeout(timeout, init).await {
            Ok(Ok(ctx)) => ctx,
            Ok(Err(e)) if is_os_start_error(&e) => {
                drainer.abort();
                return Err(Outcome::HarnessErr(format!("runtime init failed: {e:?}")));
            }
            Ok(Err(e)) => {
                drainer.abort();
                return Err(Outcome::RuntimeErr(format!("runtime init failed: {e:?}")));
            }
            Err(_) => {
                drainer.abort();
                return Err(Outcome::Timeout(Containment::Compile));
            }
        };
        if tokio::time::timeout(timeout, ctx.rt.wait_idle()).await.is_err() {
            ctx.rt.abort();
            let _ = tokio::time::timeout(Duration::from_secs(2), ctx.shutdown()).await;
            drainer.abort();
            return Err(Outcome::Timeout(Containment::Compile));
        }
        let last_held = match tokio::time::timeout(timeout, Held::snapshot(&ctx)).await {
            Ok(Ok(h)) => h,
            Ok(Err(e)) => {
                ctx.rt.abort();
                let _ =
                    tokio::time::timeout(Duration::from_secs(2), ctx.shutdown()).await;
                drainer.abort();
                return Err(Outcome::RuntimeErr(format!("env_stats failed: {e:?}")));
            }
            Err(_) => {
                ctx.rt.abort();
                let _ =
                    tokio::time::timeout(Duration::from_secs(2), ctx.shutdown()).await;
                drainer.abort();
                return Err(Outcome::Timeout(Containment::Compile));
            }
        };
        let check_cleanup =
            cleanup_enabled() && !watched && matches!(mode, Mode::Interp | Mode::Jit);
        Ok(Self {
            watched,
            check_cleanup,
            ctx,
            sink,
            exit,
            drainer,
            flush_drainer,
            last_held,
        })
    }

    async fn drain_events(&self) -> bool {
        let (tx, rx) = oneshot::channel();
        if self.flush_drainer.send(tx).await.is_err() {
            return false;
        }
        tokio::time::timeout(Duration::from_secs(2), rx).await.is_ok()
    }

    async fn shutdown(self) {
        self.ctx.rt.abort();
        let _ = tokio::time::timeout(Duration::from_secs(2), self.ctx.shutdown()).await;
        self.drainer.abort();
    }

    /// Load, run, and delete `subj` once, returning `(outcome, post_delete_held, reusable)`.
    async fn run_once(
        &mut self,
        subj: &Subject,
        route: Route,
        timeout: Duration,
    ) -> (Outcome, Option<Held>, bool) {
        self.sink.take();
        let paused = match self.watched {
            false => None,
            true => match tokio::time::timeout(
                timeout,
                watched::PausedWatcher::connect(&self.ctx.rt),
            )
            .await
            {
                Ok(Ok(p)) => Some(p),
                Ok(Err(e)) => {
                    return (
                        Outcome::RuntimeErr(format!("debugger: {e:#}")),
                        None,
                        false,
                    );
                }
                Err(_) => return (Outcome::Timeout(Containment::Compile), None, false),
            },
        };
        if let Err(e) =
            self.ctx.rt.trace_start(subj.sched.max_events, subj.sched.max_cycles)
        {
            return (Outcome::RuntimeErr(format!("trace_start: {e}")), None, false);
        }
        let vfs: graphix_compiler::expr::ResolverRef =
            VfsResolver::new(subj.table.clone()).into();
        let loaded = tokio::time::timeout(
            timeout,
            self.ctx.rt.load_with_resolvers(subj.program(), vec![vfs]),
        )
        .await;
        let compiled = match loaded {
            Ok(Ok(c)) => c,
            Ok(Err(e)) => {
                if self.ctx.rt.budget_aborted() {
                    return (budget_containment(&self.ctx), None, false);
                }
                let resumed = match paused {
                    Some(p) => p.resume().await,
                    None => true,
                };
                let _ = self.ctx.rt.trace_stop();
                let (after, settled) = self.settle_after_delete(false).await;
                return (
                    Outcome::CompileErr(format!("{e:?}")),
                    after,
                    resumed && settled,
                );
            }
            Err(_) => {
                self.ctx.rt.abort();
                return (Outcome::Timeout(Containment::Compile), None, false);
            }
        };
        let watcher = match paused {
            None => None,
            Some(p) => match tokio::time::timeout(timeout, p.watch_all()).await {
                Ok(Ok(w)) => Some(w),
                Ok(Err(e)) => {
                    drop(compiled);
                    return (
                        Outcome::RuntimeErr(format!("debugger: {e:#}")),
                        None,
                        false,
                    );
                }
                Err(_) => {
                    drop(compiled);
                    self.ctx.rt.abort();
                    return (Outcome::Timeout(Containment::Deadline), None, false);
                }
            },
        };
        let mut outcome = drive_loaded(
            &self.ctx,
            &mut self.exit,
            subj,
            route,
            timeout,
            &self.sink,
            compiled,
        )
        .await;
        let clean_detach = match watcher {
            None => true,
            Some(w) => {
                let (err, ok) =
                    w.finish_unwatching(matches!(outcome, Outcome::Trace(_))).await;
                if let Some(e) = err {
                    outcome = Outcome::RuntimeErr(format!("debugger: {e}"));
                }
                ok
            }
        };
        let exited = matches!(&outcome, Outcome::Trace(t) if t.exit.is_some());
        if exited
            || !clean_detach
            || matches!(
                outcome,
                Outcome::Timeout(_) | Outcome::RuntimeErr(_) | Outcome::HarnessErr(_)
            )
            || self.ctx.rt.budget_aborted()
        {
            if matches!(outcome, Outcome::Timeout(_)) {
                self.ctx.rt.abort();
            }
            return (outcome, None, false);
        }
        if self.ctx.rt.trace_stop().is_err() {
            return (outcome, None, false);
        }
        let (after, settled) = self.settle_after_delete(true).await;
        (outcome, after, settled)
    }

    async fn settle_after_delete(
        &mut self,
        allow_cancel_grace: bool,
    ) -> (Option<Held>, bool) {
        if tokio::time::timeout(Duration::from_secs(2), self.ctx.rt.wait_idle())
            .await
            .is_err()
        {
            self.ctx.rt.abort();
            return (None, false);
        }
        if !self.drain_events().await {
            self.ctx.rt.abort();
            return (None, false);
        }
        self.sink.take();
        // Only plain `Interp` and `Jit` slots run full `Held` leak checks
        // (matching `Pair::Cleanup` in `judged()`). Watched runtimes keep a
        // bounded LOG_CYCLES ring buffer of logged values across detaches.
        // Still recycle any slot that registered a permanent AbstractRep.
        if !self.check_cleanup {
            let reps = match tokio::time::timeout(
                Duration::from_secs(2),
                self.ctx.rt.with_ctx(|ctx| ctx.env.abstract_reps.len()),
            )
            .await
            {
                Ok(Ok(n)) => n,
                _ => return (None, false),
            };
            return (None, reps <= self.last_held.abstract_reps);
        }
        let mut after =
            match tokio::time::timeout(Duration::from_secs(2), Held::snapshot(&self.ctx))
                .await
            {
                Ok(Ok(h)) => h,
                _ => return (None, false),
            };
        // Cancelled tokio tasks from deleted async builtins may need one poll
        // tick to finish dropping after `ToGX::Delete`.
        if allow_cancel_grace && after.outstanding > self.last_held.outstanding {
            tokio::time::sleep(Duration::from_millis(50)).await;
            if tokio::time::timeout(Duration::from_secs(2), self.ctx.rt.wait_idle())
                .await
                .is_err()
            {
                self.ctx.rt.abort();
                return (None, false);
            }
            if !self.drain_events().await {
                self.ctx.rt.abort();
                return (None, false);
            }
            self.sink.take();
            after = match tokio::time::timeout(
                Duration::from_secs(2),
                Held::snapshot(&self.ctx),
            )
            .await
            {
                Ok(Ok(h)) => h,
                _ => return (None, false),
            };
        }
        (Some(after), true)
    }

    /// Run `subj` on this persistent runtime, checking whether cleanup grew
    /// `Held`. On first-time growth, runs a 2nd cycle in place to distinguish
    /// one-time stdlib lazy init from a genuine leak.
    async fn run_subject(
        &mut self,
        subj: &Subject,
        route: Route,
        timeout: Duration,
    ) -> (Outcome, bool /* leaked */, bool /* healthy */) {
        let before = self.last_held;
        let (outcome, after, reusable) = self.run_once(subj, route, timeout).await;
        if !reusable {
            return (outcome, false, false);
        }
        let Some(h1) = after else {
            return (outcome, false, true);
        };
        if !h1.grew_over(&before) {
            self.last_held = h1;
            return (outcome, false, true);
        }
        // Re-run once in place: one-time lazy stdlib init stabilizes on round 2,
        // while a genuine leak keeps growing.
        self.last_held = h1;
        let (_, after2, reusable2) = self.run_once(subj, route, timeout).await;
        if !reusable2 {
            return (outcome, false, false);
        }
        let Some(h2) = after2 else {
            return (outcome, false, false);
        };
        if h2.grew_over(&h1) {
            (outcome, true, false)
        } else if h2.abstract_reps > before.abstract_reps {
            // Top-level/static-module `Abstract<...>` definitions intentionally
            // remain in `env.abstract_reps` across delete to guard any held
            // `Any` values; recycle the slot so unrelated later subjects
            // reusing the same module/type name start clean.
            (outcome, false, false)
        } else {
            self.last_held = h2;
            (outcome, false, true)
        }
    }
}

/// Confirm whether `code` leaks runtime/compiler state monotonically across
/// load → run → delete cycles under `mode`.
async fn cleanup_check(
    code: &str,
    mode: Mode,
    tier: OracleTier,
    timeout: Duration,
    activations: Option<u64>,
) -> Option<Divergence> {
    let subj = Subject::parse(code, "test").ok()?;
    let mut rt = PersistentRt::start(mode, false, activations, timeout).await.ok()?;
    let mut rounds = Vec::with_capacity(3);
    for round in 0..3 {
        let (o, after, ok) = rt.run_once(&subj, Route::InLanguage, timeout).await;
        if !ok || !matches!(o, Outcome::Trace(_) | Outcome::CompileErr(_)) {
            rt.shutdown().await;
            return None;
        }
        let h = after?;
        rt.last_held = h;
        rounds.push(h);
        if round == 1 && !rounds[1].grew_over(&rounds[0]) {
            rt.shutdown().await;
            return None;
        }
    }
    rt.shutdown().await;
    let grew = rounds[2].grew_same(&rounds[1], &rounds[0]);
    if grew.is_empty() {
        return None;
    }
    let key: String = grew.iter().map(|(k, ..)| *k).collect::<Vec<_>>().join("+");
    let detail: String = grew
        .iter()
        .map(|(k, a, b, c)| format!("{k}: {a}->{b}->{c}"))
        .collect::<Vec<_>>()
        .join(", ");
    Some(Divergence {
        code: code.to_string(),
        reference: Outcome::RuntimeErr(key),
        tested: Outcome::RuntimeErr(detail),
        tier,
        pair: Pair::Cleanup(mode),
    })
}

/// Resident memory of this process, when the OS reports it.
fn resident_bytes() -> Option<u64> {
    #[cfg(target_os = "linux")]
    {
        let s = std::fs::read_to_string("/proc/self/statm").ok()?;
        let pages: u64 = s.split_whitespace().nth(1)?.parse().ok()?;
        // SAFETY: sysconf(_SC_PAGESIZE) is a pure read-only query.
        let page = unsafe { libc::sysconf(libc::_SC_PAGESIZE) }.max(0) as u64;
        Some(pages.saturating_mul(page))
    }
    #[cfg(not(target_os = "linux"))]
    {
        None
    }
}

/// Resident-set soft cap at which a persistent batch worker recycles its
/// runtimes so accumulated JIT arenas or allocations stay well under the
/// process address-space limit.
const PERSISTENT_RSS_CAP: u64 = 2 << 30;
const RECENT_CAP: usize = 16;

fn slot_idx(mode: Mode, watched: bool) -> Option<usize> {
    match (mode, watched) {
        (Mode::Interp, false) => Some(0),
        (Mode::Jit, false) => Some(1),
        (Mode::Par, false) => Some(2),
        (Mode::JitPar, false) => Some(3),
        (Mode::Unpruned, false) => Some(4),
        (Mode::Interp, true) => Some(5),
        (Mode::Jit, true) => Some(6),
        _ => None,
    }
}

/// Pool of reusable runtimes owned by one batch child: one slot per
/// non-session `(Mode, watched)` pair plus the persistent `--check` runtime.
struct PersistentPool {
    slots: [Option<PersistentRt>; 7],
    check_rt: Option<TestCtx>,
    recent: std::collections::VecDeque<String>,
}

impl PersistentPool {
    fn new() -> Self {
        Self {
            slots: [None, None, None, None, None, None, None],
            check_rt: None,
            recent: std::collections::VecDeque::with_capacity(RECENT_CAP),
        }
    }

    fn note_recent(&mut self, code: &str) {
        if self.recent.len() >= RECENT_CAP {
            self.recent.pop_front();
        }
        self.recent.push_back(code.to_string());
    }

    async fn recycle_slots(&mut self) {
        for slot in &mut self.slots {
            if let Some(rt) = slot.take() {
                rt.shutdown().await;
            }
        }
        self.recent.clear();
    }

    async fn maybe_recycle_on_rss(&mut self) {
        if resident_bytes().is_some_and(|b| b > PERSISTENT_RSS_CAP) {
            self.recycle_slots().await;
        }
    }

    async fn shutdown(mut self) {
        self.recycle_slots().await;
        if let Some(ctx) = self.check_rt.take() {
            let _ = tokio::time::timeout(Duration::from_secs(5), ctx.shutdown()).await;
        }
    }

    /// Execute one non-session run on its persistent slot (starting lazily if
    /// absent), returning `(outcome, leaked)`.
    async fn run_one_persistent(
        &mut self,
        subj: &Subject,
        r: Run,
        timeout: Duration,
    ) -> (Outcome, bool) {
        let watched = r.session == Session::Watched;
        let Some(idx) = slot_idx(r.mode, watched) else {
            let opts = RunOpts { watched, ..RunOpts::default() };
            let o = run_subject(
                &subj.compile_text(),
                r.mode,
                r.route,
                SessionImage::None,
                timeout,
                opts,
            )
            .await
            .outcome;
            return (o, false);
        };
        let mut rt = match self.slots[idx].take() {
            Some(rt) => rt,
            None => match PersistentRt::start(r.mode, watched, None, timeout).await {
                Ok(rt) => rt,
                Err(o) => return (o, false),
            },
        };
        let (outcome, leaked, healthy) = rt.run_subject(subj, r.route, timeout).await;
        if healthy {
            self.slots[idx] = Some(rt);
        } else {
            rt.shutdown().await;
        }
        (outcome, leaked)
    }

    /// Execute a group of jobs: non-session runs execute on persistent slots
    /// (concurrently across distinct slots unless `serial_runs()`), while
    /// session jobs (`Cold`/`Warm`) still use fresh runtimes.
    async fn run_jobs(
        &mut self,
        code: &str,
        subj: &Subject,
        jobs: Vec<Job>,
        timeout: Duration,
        opts: RunOpts,
    ) -> (Vec<(Run, Outcome)>, bool /* any_leaked */) {
        if serial_runs() {
            let mut out = Vec::new();
            let mut leaked = false;
            for j in jobs {
                match j {
                    Job::Plain(r) => {
                        let (o, l) = self.run_one_persistent(subj, r, timeout).await;
                        leaked |= l;
                        out.push((r, o));
                    }
                    Job::Sessions { .. } => {
                        out.extend(do_job(code, j, timeout, opts).await);
                    }
                }
            }
            return (out, leaked);
        }
        // Extract distinct persistent slots so all jobs in the group can run
        // concurrently via join_all, then put healthy runtimes back.
        let mut taken: Vec<(usize, Option<PersistentRt>, Run)> = Vec::new();
        let mut overflow_plain: Vec<Run> = Vec::new();
        let mut session_jobs: Vec<Job> = Vec::new();
        let mut used = [false; 7];
        for j in jobs {
            match j {
                Job::Plain(r) => {
                    let watched = r.session == Session::Watched;
                    match slot_idx(r.mode, watched) {
                        Some(idx) if !used[idx] => {
                            used[idx] = true;
                            taken.push((idx, self.slots[idx].take(), r));
                        }
                        _ => overflow_plain.push(r),
                    }
                }
                Job::Sessions { .. } => session_jobs.push(j),
            }
        }
        let persistent_futs = taken.into_iter().map(|(idx, rt_opt, r)| {
            let watched = r.session == Session::Watched;
            async move {
                let mut rt = match rt_opt {
                    Some(rt) => rt,
                    None => {
                        match PersistentRt::start(r.mode, watched, None, timeout).await {
                            Ok(rt) => rt,
                            Err(o) => return (idx, r, o, false, None),
                        }
                    }
                };
                let (o, l, healthy) = rt.run_subject(subj, r.route, timeout).await;
                if healthy {
                    (idx, r, o, l, Some(rt))
                } else {
                    rt.shutdown().await;
                    (idx, r, o, l, None)
                }
            }
        });
        let session_futs =
            session_jobs.into_iter().map(|j| do_job(code, j, timeout, opts));
        let (p_done, s_done) = tokio::join!(
            futures::future::join_all(persistent_futs),
            futures::future::join_all(session_futs),
        );
        let mut out = Vec::new();
        let mut leaked = false;
        for (idx, r, o, l, rt_back) in p_done {
            if let Some(rt) = rt_back {
                self.slots[idx] = Some(rt);
            }
            leaked |= l;
            out.push((r, o));
        }
        out.extend(s_done.into_iter().flatten());
        for r in overflow_plain {
            let (o, l) = self.run_one_persistent(subj, r, timeout).await;
            leaked |= l;
            out.push((r, o));
        }
        (out, leaked)
    }
}

/// Replay `priors` then `subject` on a fresh persistent pair `(ra, rb)` to
/// verify cross-program state contamination.
async fn reproduces_after_priors(
    priors: &[&str],
    subject: &str,
    ra: Run,
    rb: Run,
    strength: Strength,
    timeout: Duration,
) -> Option<(Outcome, Outcome)> {
    let subj = Subject::parse(subject, "test").ok()?;
    let mut pa =
        PersistentRt::start(ra.mode, ra.session == Session::Watched, None, timeout)
            .await
            .ok()?;
    let mut pb =
        PersistentRt::start(rb.mode, rb.session == Session::Watched, None, timeout)
            .await
            .ok()?;
    for &p in priors {
        let Ok(ps) = Subject::parse(p, "test") else {
            pa.shutdown().await;
            pb.shutdown().await;
            return None;
        };
        let ((_, _, oka), (_, _, okb)) = tokio::join!(
            pa.run_subject(&ps, Route::InLanguage, timeout),
            pb.run_subject(&ps, Route::InLanguage, timeout),
        );
        if !oka || !okb {
            pa.shutdown().await;
            pb.shutdown().await;
            return None;
        }
    }
    let ((oa, _, _), (ob, _, _)) = tokio::join!(
        pa.run_subject(&subj, ra.route, timeout),
        pb.run_subject(&subj, rb.route, timeout),
    );
    pa.shutdown().await;
    pb.shutdown().await;
    let comparable =
        |o: &Outcome| matches!(o, Outcome::Trace(_) | Outcome::CompileErr(_));
    if comparable(&oa) && comparable(&ob) && !oa.agrees_at(&ob, strength) {
        Some((oa, ob))
    } else {
        None
    }
}

/// If `(ra, rb)` diverged on a persistent pool for an `Exact` subject, check
/// whether fresh runtimes agree and whether one of `recent` reproduces the
/// contamination.
async fn check_contamination(
    recent: &[String],
    code: &str,
    pair: Pair,
    strength: Strength,
    timeout: Duration,
) -> Option<String> {
    if recent.is_empty() {
        return None;
    }
    let (ra, rb) = pair.runs()?;
    let (fa, fb) =
        tokio::join!(run_one_inner(code, ra, timeout), run_one_inner(code, rb, timeout),);
    if !fa.agrees_at(&fb, strength) {
        return None;
    }
    let deadline = tokio::time::Instant::now() + Duration::from_secs(12);
    let (la, lb) = pair.labels();
    let format_report = |priors: &[&str], oa: &Outcome, ob: &Outcome| {
        let mut s = format!(
            "// contamination: {pair:?} ({la}: {} vs {lb}: {})\n",
            render(oa),
            render(ob),
        );
        for (idx, p) in priors.iter().enumerate() {
            s.push_str(&format!("// prior-{idx}:\n{p}\n"));
        }
        s.push_str(&format!("// subject:\n{code}\n"));
        s
    };
    for p in recent.iter().rev().take(8) {
        if tokio::time::Instant::now() >= deadline {
            return None;
        }
        if let Some((oa, ob)) =
            reproduces_after_priors(&[p.as_str()], code, ra, rb, strength, timeout).await
        {
            return Some(format_report(&[p.as_str()], &oa, &ob));
        }
    }
    if recent.len() > 1 && tokio::time::Instant::now() < deadline {
        let refs: Vec<&str> = recent.iter().map(String::as_str).collect();
        if let Some((oa, ob)) =
            reproduces_after_priors(&refs, code, ra, rb, strength, timeout).await
        {
            return Some(format_report(&refs, &oa, &ob));
        }
    }
    None
}

/// The routes a subject's sessions run on.
pub fn session_routes(code: &str) -> &'static [Route] {
    if callable::has_header(code) {
        &[Route::InLanguage, Route::Dispatch]
    } else {
        &[Route::InLanguage]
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

/// A detected disagreement between the two runs `pair` compares; their
/// names are [`Divergence::labels`].
#[derive(Debug, Clone)]
pub struct Divergence {
    pub code: String,
    /// The run the other is judged against: the node-walk, the uncached
    /// session, the cold one, the check, the serial run, the in-language
    /// route.
    pub reference: Outcome,
    /// The run under test.
    pub tested: Outcome,
    pub tier: OracleTier,
    pub pair: Pair,
}

/// Which two runs a [`Divergence`] compares. `Engine` is the classic
/// node-walk-vs-JIT check; `EngineDispatch` and `Route` exist only for
/// `callable-v1` programs (see [`callable`]).
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Pair {
    /// node-walk (`reference`) vs fused+JIT (`tested`), in-language
    /// route.
    Engine,
    /// node-walk vs fused+JIT, embedder-dispatch route.
    EngineDispatch,
    /// in-language route (`reference`) vs embedder-dispatch route
    /// (`tested`), node-walk engine. Compared at final-values strength — route pacing is
    /// not contractual, the per-epoch settled value is.
    Route,
    /// A metamorphic twin program violated its own invariant. Detected
    /// within a single run (`reference` and `tested` both hold it), so
    /// it catches bugs that break every engine and route identically.
    Twin,
    /// No cache (`reference`) vs cold (`tested`): writing the program
    /// image changed the program.
    Cold(Mode, Route),
    /// Cold (`reference`) vs warm (`tested`): restoring the program
    /// image changed the program.
    Warm(Mode, Route),
    /// A corpus pin both engines reject (`reference` and `tested` both
    /// hold the rejection) without saying `// expect: reject`: a rejection agrees
    /// with itself, so a pin that stopped compiling would otherwise pass.
    Rejected,
    /// A corpus pin marked `// expect: reject` that both engines accept
    /// (`reference` and `tested` both hold the node-walk's outcome).
    Accepted,
    /// The check alone accepted (`reference` holds [`Outcome::Checked`])
    /// a program both engines' builds refused (`tested` holds the refusal):
    /// elaboration refused what the check accepted, a type-system bug.
    Check,
    /// Serial node-walk (`reference`) vs a forked run (`tested`): the
    /// node-walk with every fork forced (`Mode::Par`), or the fused JIT,
    /// kernel loops included, at `Auto` over [`AUTO_T`], exercising its
    /// probes and fork feedback (`Mode::JitPar`).
    Par(Mode),
    /// Serial fused/JIT (`reference`) vs forked fused/JIT (`tested`),
    /// compared when the serial node-walk is contained or dropped beside
    /// the JIT runs.
    JitPar,
    /// The node-walk walking every boundary (`reference`) vs the pruned
    /// node-walk (`tested`): skipping a boundary changed the program
    /// (`design/walk_pruning.md`).
    Prune,
    /// A run alone (`reference`) vs the same with a debugger session
    /// attached that watches every binding the program wrote (`tested`):
    /// the debugger changed the program (`design/debugger.md`).
    Watched(Mode),
    /// A corpus pin that no longer parses (`reference` and `tested` both
    /// hold the parse error): it pins nothing.
    Unparsed,
    /// A run whose construction, the program's compile and check, did not
    /// finish at the slow budget either (`reference` and `tested` both hold
    /// it): the checker or the compiler hung or went superlinear.
    Construction,
    /// A run of an `Exact`-tier program (`reference`) vs its rerun in the
    /// same engine (`tested`): a program with no source of nondeterminism
    /// answered twice differently, a determinism bug in the engine or a
    /// normalization gap in the oracle.
    Rerun(Run),
    /// A traced value of the last expression failed `Type::is_a` against
    /// its checked type: detected within a run (`reference` and `tested`
    /// both hold it), catching soundness bugs both engines agree on.
    TypeSoundness,
    /// Deleting a loaded program left compiler/runtime state growing
    /// monotonically across repeated load → run → delete cycles under `Mode`.
    Cleanup(Mode),
}

/// The label of one session run, for a finding's outcome fields.
fn session_label(mode: Mode, route: Route, session: Session) -> CompactString {
    let route = match route {
        Route::InLanguage => "",
        Route::Dispatch => "/dispatch",
    };
    format_compact!("{}{route}/{}", mode_label(mode), session.name())
}

fn mode_label(mode: Mode) -> &'static str {
    match mode {
        Mode::Interp => "interp",
        Mode::Jit => "jit",
        Mode::Par => "interp/par",
        Mode::JitPar => "jit/par",
        Mode::Unpruned => "interp/unpruned",
    }
}

impl Divergence {
    /// A one-line classification.
    pub fn bisect(&self) -> &'static str {
        let engines = matches!(self.pair, Pair::Engine | Pair::EngineDispatch);
        if engines
            && matches!(self.reference, Outcome::Timeout(_))
            && self.tested.has_events()
        {
            return "asymmetric timeout (the node-walk did not finish at 8x the budget, \
                    wedged near 0% CPU or looping inside one cycle, while the JIT produced a \
                    value: a node-walk hang, or a JIT that skipped work the node-walk does)";
        }
        match (self.pair, self.tier) {
            (Pair::Twin, _) => {
                "twin invariant violated (a program's own check failed: equivalent \
                     write routes diverged, or a seqq lost a request — a single-run \
                     finding, no cross-run comparison)"
            }
            (Pair::TypeSoundness, _) => {
                "type soundness bug (a traced value is not of the last expression's \
                     static type — a single-run finding)"
            }
            (Pair::Cleanup(Mode::Interp | Mode::Par | Mode::Unpruned), _) => {
                "cleanup leak: deleting the program left runtime/env state growing (interp)"
            }
            (Pair::Cleanup(Mode::Jit | Mode::JitPar), _) => {
                "cleanup leak: deleting the program left runtime/env state growing (jit)"
            }
            (Pair::Rejected, _) => {
                "corpus pin rejected by both engines without `// expect: reject` \
                     (it no longer compiles or runs, so it pins nothing)"
            }
            (Pair::Accepted, _) => {
                "corpus pin marked `// expect: reject` that both engines accept \
                     (the refusal it pins regressed)"
            }
            (Pair::Check, _) => {
                "the check accepted what the build refused (elaboration refused \
                     a program the definition and call-site checks passed: a \
                     type-system bug)"
            }
            (Pair::Prune, _) => {
                "walk pruning bug (pruned node-walk != unpruned node-walk)"
            }
            (Pair::Watched(_), _) => {
                "the debugger changed the program (a run a session watches != the run \
                     alone)"
            }
            (Pair::Unparsed, _) => {
                "corpus pin does not parse (whatever it was refused for once, it pins \
                     nothing now)"
            }
            (Pair::Construction, _) => {
                "the compile or check did not finish at the slow budget (a hang or a \
                     superlinear checker: the typechecker must stay instant)"
            }
            (Pair::Rerun(_), _) => {
                "nondeterminism: a deterministic program answered differently on a \
                     rerun in the same engine (an engine bug or an oracle normalization gap)"
            }
            (Pair::Par(Mode::Par), _) => {
                "parallel evaluation bug (forked node-walk != serial node-walk)"
            }
            (Pair::Par(_), _) => {
                "parallel evaluation bug (forked fused/JIT != serial node-walk)"
            }
            (Pair::JitPar, _) => {
                "parallel evaluation bug (forked fused/JIT != serial fused/JIT)"
            }
            (Pair::Route, _) => {
                "route bug (in-language call != embedder-callable dispatch, interp)"
            }
            (Pair::EngineDispatch, OracleTier::FinalValues) => {
                "fusion/JIT bug on the dispatch route (final values, interp != jit)"
            }
            (Pair::EngineDispatch, _) => {
                "fusion/JIT bug on the dispatch route (interp != jit)"
            }
            (Pair::Engine, OracleTier::FinalValues) => {
                "fusion/JIT bug (final values, interp != jit)"
            }
            (Pair::Engine, _) => "fusion/JIT bug (interp != jit)",
            (Pair::Cold(Mode::Interp | Mode::Par | Mode::Unpruned, _), _) => {
                "image bug: writing the program image changed the program (interp)"
            }
            (Pair::Cold(Mode::Jit | Mode::JitPar, _), _) => {
                "image bug: writing the program image changed the program (jit)"
            }
            (Pair::Warm(Mode::Interp | Mode::Par | Mode::Unpruned, _), _) => {
                "image bug: the restored program differs from the cold one (interp)"
            }
            (Pair::Warm(Mode::Jit | Mode::JitPar, _), _) => {
                "image bug: the restored program differs from the cold one (jit)"
            }
        }
    }
}

/// Run `code` under interp (node-walk) and jit (fusion + cranelift); if
/// they disagree AT THE PROGRAM'S ORACLE TIER, return the `Divergence`.
/// `None` means they agree (or the program is tier-Excluded — it still
/// ran, for shape exercise and crash coverage, but no value comparison
/// is sound for it).
pub async fn check(code: &str, timeout: Duration) -> Option<Divergence> {
    check_classified(code, timeout).await.0
}

/// [`check`] plus the ring-admission classification: `true` iff the
/// programs AGREED with both outcomes being runtime traces — the bar
/// for using an agreeing mutant as a mutation ancestor (a
/// CompileErr/Timeout agreement is a fine oracle subject but a bad
/// seed, and a nondeterminism-cleared agreement is worse). Callable
/// programs stay out of the ring.
pub async fn check_classified(
    code: &str,
    timeout: Duration,
) -> (Option<Divergence>, bool) {
    let (d, v) = check_verdict(code, timeout).await;
    (d, v == Verdict::Ran && !callable::has_header(code))
}

/// How a check that found no divergence concluded: both engines ran to
/// traces, both were contained, both rejected, the oracle excludes the
/// program, or it agreed some other way (a retry, a slowness or
/// nondeterminism drop) that says nothing stable about the program.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Verdict {
    Ran,
    Contained,
    Rejected,
    Excluded,
    Unsure,
}

impl Verdict {
    fn of(a: &Outcome, b: &Outcome) -> Self {
        use Outcome::*;
        match (a, b) {
            (Trace(_), Trace(_)) => Verdict::Ran,
            (Timeout(a), Timeout(b)) if a.agrees_with(*b) => Verdict::Contained,
            (CompileErr(_) | RuntimeErr(_), CompileErr(_) | RuntimeErr(_)) => {
                Verdict::Rejected
            }
            _ => Verdict::Unsure,
        }
    }
}

impl fmt::Display for Verdict {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.write_str(match self {
            Verdict::Ran => "trace",
            Verdict::Contained => "contained",
            Verdict::Rejected => "reject",
            Verdict::Excluded => "excluded",
            Verdict::Unsure => "unsure",
        })
    }
}

impl FromStr for Verdict {
    type Err = ();

    fn from_str(s: &str) -> Result<Self, ()> {
        Ok(match s {
            "trace" => Verdict::Ran,
            "contained" => Verdict::Contained,
            "reject" => Verdict::Rejected,
            "excluded" => Verdict::Excluded,
            "unsure" => Verdict::Unsure,
            _ => return Err(()),
        })
    }
}

/// What an oracle check concluded about a program.
#[derive(Debug)]
pub enum CheckOutcome {
    Agree(Recorded),
    Diverge(Divergence),
    /// A runtime could not start because the OS refused a thread or memory.
    Harness(String),
}

/// [`check_judged`], keeping OS start failures as [`CheckOutcome::Harness`]
/// rather than a verdict.
pub async fn check_outcome(code: &str, timeout: Duration) -> CheckOutcome {
    judged(code, timeout, None).await
}

/// [`check`] with the [`Verdict`] of an agreement: every comparison the
/// subject owes, judged through the confirm ladder, stopping at the first
/// divergence. A dropped comparison says nothing of the others, so they
/// still run, and the check ends unsure if none diverged.
pub async fn check_verdict(
    code: &str,
    timeout: Duration,
) -> (Option<Divergence>, Verdict) {
    let (d, r) = check_judged(code, timeout).await;
    (d, r.verdict)
}

/// [`check_verdict`] with what a refusal said ([`Recorded`]).
pub async fn check_judged(
    code: &str,
    timeout: Duration,
) -> (Option<Divergence>, Recorded) {
    match judged(code, timeout, None).await {
        CheckOutcome::Agree(r) => (None, r),
        CheckOutcome::Diverge(d) => {
            (Some(d), Recorded { verdict: Verdict::Unsure, why: None })
        }
        CheckOutcome::Harness(_) => {
            (None, Recorded { verdict: Verdict::Unsure, why: None })
        }
    }
}

/// [`check_outcome`] with each run holding at most `activations` live
/// activations, else the process's budget.
async fn judged(code: &str, timeout: Duration, activations: Option<u64>) -> CheckOutcome {
    let unsure = || Recorded { verdict: Verdict::Unsure, why: None };
    let tier = oracle_tier(code);
    let pairs = comparisons(code, sessions_enabled());
    let mut o = Oracle::new(code, tier, timeout, activations);
    o.make(&[Pair::Engine]).await;
    if let Some(e) = o.harness_err() {
        return CheckOutcome::Harness(e);
    }
    if let Some(d) = o.construction().await {
        return CheckOutcome::Diverge(d);
    }
    if let Some(e) = o.harness_err() {
        return CheckOutcome::Harness(e);
    }
    if let Some(d) = o.check_pair().await {
        return CheckOutcome::Diverge(d);
    }
    let mut dropped = false;
    let mut engine_dropped = false;
    for &pair in &pairs {
        o.make_group(&pairs, pair).await;
        if let Some(e) = o.harness_err() {
            return CheckOutcome::Harness(e);
        }
        if let Some(d) = o.twin().await {
            return CheckOutcome::Diverge(d);
        }
        let res = o.settle(pair).await;
        let was_dropped = matches!(res, Settled::Drop);
        if pair == Pair::Engine && was_dropped {
            engine_dropped = true;
        }
        if let Some(done) = o.step_settle(res, &mut dropped) {
            return done;
        }
        if o.needs_jit_par_fallback(pair, engine_dropped, was_dropped) {
            let res = o.settle(Pair::JitPar).await;
            if let Some(done) = o.step_settle(res, &mut dropped) {
                return done;
            }
        }
    }
    if let Some(d) = o.type_violation() {
        return CheckOutcome::Diverge(d);
    }
    if let Some(d) = o.twin().await {
        return CheckOutcome::Diverge(d);
    }
    if let Some(e) = o.harness_err() {
        return CheckOutcome::Harness(e);
    }
    if cleanup_enabled() {
        let (ea, eb) = Pair::Engine.runs().expect("Engine runs");
        let eligible = match (o.get(ea), o.get(eb)) {
            (Outcome::Trace(a), Outcome::Trace(b)) => {
                a.exit.is_none() && b.exit.is_none()
            }
            (Outcome::CompileErr(_), Outcome::CompileErr(_)) => true,
            _ => false,
        };
        if eligible {
            let (di, dj) = if serial_runs() {
                let di =
                    cleanup_check(code, Mode::Interp, tier, timeout, activations).await;
                let dj = if di.is_none() {
                    cleanup_check(code, Mode::Jit, tier, timeout, activations).await
                } else {
                    None
                };
                (di, dj)
            } else {
                tokio::join!(
                    cleanup_check(code, Mode::Interp, tier, timeout, activations),
                    cleanup_check(code, Mode::Jit, tier, timeout, activations),
                )
            };
            if let Some(d) = di.or(dj) {
                return CheckOutcome::Diverge(d);
            }
        }
    }
    CheckOutcome::Agree(match dropped {
        true => unsure(),
        false => o.recorded(),
    })
}

/// A pin's verdict as the outcome manifest records it: a refusal's with
/// the innermost cause it gave, normalized ([`tm_error_head`]), since one
/// refusal agrees with any other.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Recorded {
    pub verdict: Verdict,
    pub why: Option<String>,
}

impl fmt::Display for Recorded {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match &self.why {
            None => write!(f, "{}", self.verdict),
            Some(why) => write!(f, "{}\t{why}", self.verdict),
        }
    }
}

impl FromStr for Recorded {
    type Err = ();

    fn from_str(s: &str) -> Result<Self, ()> {
        let (verdict, why) = match s.split_once('\t') {
            None => (s.parse()?, None),
            Some((v, why)) => (v.parse()?, Some(why.to_string())),
        };
        Ok(Recorded { verdict, why })
    }
}

/// One run the oracle makes of a subject: an engine on a route, in a
/// session.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct Run {
    mode: Mode,
    route: Route,
    session: Session,
}

impl Run {
    /// `mode route session`, as [`Self::parse`] reads it.
    fn token(self) -> String {
        format!("{:?} {:?} {:?}", self.mode, self.route, self.session)
    }

    fn parse(s: &str) -> Option<Self> {
        let mut w = s.split_whitespace();
        let mode = match w.next()? {
            "Interp" => Mode::Interp,
            "Jit" => Mode::Jit,
            "Par" => Mode::Par,
            "JitPar" => Mode::JitPar,
            "Unpruned" => Mode::Unpruned,
            _ => return None,
        };
        let route = match w.next()? {
            "InLanguage" => Route::InLanguage,
            "Dispatch" => Route::Dispatch,
            _ => return None,
        };
        let session = match w.next()? {
            "NoCache" => Session::NoCache,
            "Cold" => Session::Cold,
            "Warm" => Session::Warm,
            "Watched" => Session::Watched,
            _ => return None,
        };
        Some(Run { mode, route, session })
    }

    /// The node-walk's run of the same path.
    fn node_walk(self) -> Self {
        let mode = match self.mode {
            Mode::Jit => Mode::Interp,
            Mode::JitPar => Mode::Par,
            m => m,
        };
        Run { mode, ..self }
    }

    /// The reference run of the pair that tests `self` (`Pair::runs`), or
    /// `None` for the root unpruned serial node-walk.
    fn reference(self) -> Option<Self> {
        Some(match self.session {
            Session::Warm if self.mode == Mode::JitPar => {
                Run::plain(self.mode, self.route)
            }
            Session::Warm => Run { session: Session::Cold, ..self },
            Session::Cold | Session::Watched => Run { session: Session::NoCache, ..self },
            Session::NoCache => match (self.mode, self.route) {
                (Mode::Jit | Mode::Par | Mode::JitPar, route) => {
                    Run::plain(Mode::Interp, route)
                }
                (Mode::Interp, Route::Dispatch) => {
                    Run::plain(Mode::Interp, Route::InLanguage)
                }
                (Mode::Interp, Route::InLanguage) => {
                    Run::plain(Mode::Unpruned, Route::InLanguage)
                }
                (Mode::Unpruned, _) => return None,
            },
        })
    }

    const fn plain(mode: Mode, route: Route) -> Self {
        Run { mode, route, session: Session::NoCache }
    }
}

impl Pair {
    /// Human labels for `reference` and `tested`.
    pub fn labels(self) -> (CompactString, CompactString) {
        let (reference, tested) = match self {
            Pair::Engine => ("interp", "jit"),
            Pair::EngineDispatch => ("interp/dispatch", "jit/dispatch"),
            Pair::Route => ("in-language", "dispatch"),
            Pair::Twin | Pair::TypeSoundness => ("trace", "trace"),
            Pair::Cleanup(m) => {
                return ("leaked".into(), format_compact!("{}/cleanup", mode_label(m)));
            }
            Pair::Rejected | Pair::Accepted => ("interp", "jit"),
            Pair::Check => ("check", "build"),
            Pair::Prune => (mode_label(Mode::Unpruned), mode_label(Mode::Interp)),
            Pair::Rerun(_) => ("first run", "rerun"),
            Pair::Construction => ("construction", "construction"),
            Pair::Unparsed => ("parse", "parse"),
            Pair::Par(m) => (mode_label(Mode::Interp), mode_label(m)),
            Pair::JitPar => (mode_label(Mode::Jit), mode_label(Mode::JitPar)),
            Pair::Watched(m) => {
                let watched = session_label(m, Route::InLanguage, Session::Watched);
                return (mode_label(m).into(), watched);
            }
            Pair::Cold(m, r) => {
                return (
                    session_label(m, r, Session::NoCache),
                    session_label(m, r, Session::Cold),
                );
            }
            Pair::Warm(Mode::JitPar, r) => {
                return (
                    session_label(Mode::JitPar, r, Session::NoCache),
                    session_label(Mode::JitPar, r, Session::Warm),
                );
            }
            Pair::Warm(m, r) => {
                return (
                    session_label(m, r, Session::Cold),
                    session_label(m, r, Session::Warm),
                );
            }
        };
        (reference.into(), tested.into())
    }

    /// The reference and tested runs of a comparison; `None` for the
    /// findings that are not one.
    fn runs(self) -> Option<(Run, Run)> {
        let (i, j) = (Route::InLanguage, Route::Dispatch);
        let session = |mode, route, session| Run { mode, route, session };
        Some(match self {
            Pair::Engine => (Run::plain(Mode::Interp, i), Run::plain(Mode::Jit, i)),
            Pair::EngineDispatch => {
                (Run::plain(Mode::Interp, j), Run::plain(Mode::Jit, j))
            }
            Pair::Route => (Run::plain(Mode::Interp, i), Run::plain(Mode::Interp, j)),
            Pair::Par(m) => (Run::plain(Mode::Interp, i), Run::plain(m, i)),
            Pair::JitPar => (Run::plain(Mode::Jit, i), Run::plain(Mode::JitPar, i)),
            Pair::Prune => (Run::plain(Mode::Unpruned, i), Run::plain(Mode::Interp, i)),
            Pair::Watched(m) => (Run::plain(m, i), session(m, i, Session::Watched)),
            Pair::Cold(m, r) => (Run::plain(m, r), session(m, r, Session::Cold)),
            Pair::Warm(Mode::JitPar, r) => {
                (Run::plain(Mode::JitPar, r), session(Mode::JitPar, r, Session::Warm))
            }
            Pair::Warm(m, r) => {
                (session(m, r, Session::Cold), session(m, r, Session::Warm))
            }
            Pair::Twin
            | Pair::TypeSoundness
            | Pair::Cleanup(_)
            | Pair::Rejected
            | Pair::Accepted
            | Pair::Check
            | Pair::Rerun(_)
            | Pair::Construction
            | Pair::Unparsed => {
                return None;
            }
        })
    }

    /// Comparisons whose runs are made together.
    fn group(self) -> u8 {
        match self {
            Pair::Cold(_, Route::InLanguage) | Pair::Warm(_, Route::InLanguage) => 1,
            Pair::Cold(_, Route::Dispatch) | Pair::Warm(_, Route::Dispatch) => 2,
            Pair::Par(_) | Pair::JitPar => 3,
            Pair::Watched(_) => 4,
            _ => 0,
        }
    }
}

/// Every comparison a subject owes, in the order they are judged: the
/// engines, then (a callable) the dispatch route's engines and the route
/// pair, then each engine's image sessions (the forked JIT's included),
/// then the forked runs, the unpruned walk and each engine's watched
/// run. A program whose values are not comparable owes them all at kind
/// strength.
fn comparisons(code: &str, sessions: bool) -> Vec<Pair> {
    // an Excluded program still owes every comparison of outcome kinds
    let mut out = vec![Pair::Engine];
    if callable::has_header(code) {
        out.extend([Pair::EngineDispatch, Pair::Route]);
    }
    if sessions {
        // the forked JIT too: a warm start under forked evaluation is the
        // shell's default; it restores from the serial JIT's image, since
        // JIT and JitPar encode identical images, and its Par pair ties it
        // to the serial runs
        for &route in session_routes(code) {
            for mode in [Mode::Interp, Mode::Jit] {
                out.extend([Pair::Cold(mode, route), Pair::Warm(mode, route)]);
            }
            if par_enabled() {
                out.push(Pair::Warm(Mode::JitPar, route));
            }
        }
    }
    if par_enabled() {
        out.extend([Pair::Par(Mode::Par), Pair::Par(Mode::JitPar)]);
    }
    out.push(Pair::Prune);
    out.extend([Pair::Watched(Mode::Interp), Pair::Watched(Mode::Jit)]);
    out
}

/// A run of `code`, or a session's cold and warm runs, which are one
/// job since the warm runs restore what the cold one wrote.
#[derive(Clone, Copy)]
enum Job {
    Plain(Run),
    Sessions { mode: Mode, route: Route, warm: bool, par_warm: bool },
}

async fn do_job(
    code: &str,
    job: Job,
    timeout: Duration,
    opts: RunOpts,
) -> Vec<(Run, Outcome)> {
    match job {
        Job::Plain(r) => {
            log_run("RUN", r);
            let opts = RunOpts { watched: r.session == Session::Watched, ..opts };
            let o = run_subject(code, r.mode, r.route, SessionImage::None, timeout, opts)
                .await
                .outcome;
            log_run("DONE", r);
            vec![(r, o)]
        }
        Job::Sessions { mode, route, warm, par_warm } => {
            cold_warm_sessions(code, mode, route, warm, par_warm, timeout, opts).await
        }
    }
}

/// Whether this process logs each run it makes on stderr
/// (`GRAPHIX_FUZZ_RUN_LOG`), so the parent of a check child that died
/// knows which runs were in flight.
fn run_log() -> bool {
    static ON: std::sync::LazyLock<bool> =
        std::sync::LazyLock::new(|| std::env::var_os("GRAPHIX_FUZZ_RUN_LOG").is_some());
    *ON
}

/// Whether this process makes its runs one at a time
/// (`GRAPHIX_FUZZ_SERIAL_RUNS`): concurrent runs share one address-space
/// cap, so a death beside another run says nothing about either.
fn serial_runs() -> bool {
    static ON: std::sync::LazyLock<bool> = std::sync::LazyLock::new(|| {
        std::env::var_os("GRAPHIX_FUZZ_SERIAL_RUNS").is_some()
    });
    *ON
}

fn log_run(what: &str, r: Run) {
    if run_log() {
        eprintln!("{what} {}", r.token());
    }
}

/// The run `token` (`mode route session`, as a check child logs it) of
/// `code`.
pub async fn run_named(
    code: &str,
    token: &str,
    budget: Duration,
) -> anyhow::Result<Outcome> {
    let run = Run::parse(token).ok_or_else(|| {
        anyhow::anyhow!("run-one requires `mode route session`, not {token:?}")
    })?;
    Ok(run_one(code, run, budget).await)
}

/// `run` again at `budget`.
async fn run_one(code: &str, run: Run, budget: Duration) -> Outcome {
    log_run("RUN", run);
    let o = run_one_inner(code, run, budget).await;
    log_run("DONE", run);
    o
}

async fn run_one_inner(code: &str, run: Run, budget: Duration) -> Outcome {
    match run.session {
        Session::NoCache => run_program_routed(code, run.mode, run.route, budget).await,
        Session::Watched => {
            let opts = RunOpts { watched: true, ..RunOpts::default() };
            run_subject(code, run.mode, run.route, SessionImage::None, budget, opts)
                .await
                .outcome
        }
        Session::Cold => {
            let opts = RunOpts::default();
            run_session(code, run.mode, run.route, SessionImage::Write, budget, opts)
                .await
                .0
        }
        Session::Warm if run.mode == Mode::JitPar => {
            let opts = RunOpts::default();
            let (cold, image) = run_session(
                code,
                Mode::Jit,
                run.route,
                SessionImage::Write,
                budget,
                opts,
            )
            .await;
            let no_jit = matches!(image, Err(NoImage::NoJit));
            match restorable(&cold, image) {
                Ok(bytes) => {
                    run_session(
                        code,
                        Mode::JitPar,
                        run.route,
                        SessionImage::Read(bytes),
                        budget,
                        opts,
                    )
                    .await
                    .0
                }
                Err(_) if no_jit => {
                    run_session(
                        code,
                        Mode::JitPar,
                        run.route,
                        SessionImage::None,
                        budget,
                        opts,
                    )
                    .await
                    .0
                }
                Err(warm) => warm,
            }
        }
        Session::Warm => cold_warm(code, run.mode, run.route, budget).await.1,
    }
}

/// How one comparison came out.
#[derive(Debug)]
enum Settled {
    Agree,
    /// The ladder found nothing stable to say: containment, slowness or
    /// the nondeterminism a non-`Exact` tier allows.
    Drop,
    Diverge(Pair, Outcome, Outcome),
    /// A runtime failed to start due to OS resource limits.
    Harness(String),
}

/// A subject's runs, made as its comparisons ask for them.
struct Oracle<'a> {
    code: &'a str,
    tier: OracleTier,
    timeout: Duration,
    /// The live activations each run may hold, where they differ from the
    /// process's budget.
    activations: Option<u64>,
    runs: Vec<(Run, Outcome)>,
    /// Runs before this index have been scanned for a twin violation.
    scanned: usize,
    /// A confirm step decided a comparison, so the agreement says nothing
    /// stable about the program.
    confirmed: bool,
}

impl<'a> Oracle<'a> {
    fn new(
        code: &'a str,
        tier: OracleTier,
        timeout: Duration,
        activations: Option<u64>,
    ) -> Self {
        Oracle {
            code,
            tier,
            timeout,
            activations,
            runs: Vec::new(),
            scanned: 0,
            confirmed: false,
        }
    }

    fn opts(&self) -> RunOpts {
        RunOpts { activations: self.activations, ..RunOpts::default() }
    }

    fn get(&self, run: Run) -> &Outcome {
        &self.runs.iter().find(|(r, _)| *r == run).expect("a made run").1
    }

    fn harness_err(&self) -> Option<String> {
        self.runs.iter().find_map(|(_, o)| match o {
            Outcome::HarnessErr(e) => Some(e.clone()),
            _ => None,
        })
    }

    /// Make `run` again at `budget`, and with a session run its sibling,
    /// since the warm run restores what the cold one wrote.
    async fn remake(&mut self, run: Run, budget: Duration) {
        let job = match run.session {
            Session::NoCache | Session::Watched => Job::Plain(run),
            Session::Warm if run.mode == Mode::JitPar => Job::Sessions {
                mode: Mode::Jit,
                route: run.route,
                warm: false,
                par_warm: true,
            },
            Session::Cold | Session::Warm => Job::Sessions {
                mode: run.mode,
                route: run.route,
                warm: true,
                par_warm: false,
            },
        };
        for (r, o) in do_job(self.code, job, budget, self.opts()).await {
            if let Some((_, x)) = self.runs.iter_mut().find(|(x, _)| *x == r) {
                *x = o;
            }
        }
    }

    /// `run` again at `budget`, watching its progress: its outcome when it
    /// timed out inside one cycle, else `None`.
    async fn stalled(&self, run: Run, budget: Duration) -> Option<Outcome> {
        log_run("RUN", run);
        let res = self.stalled_inner(run, budget).await;
        log_run("DONE", run);
        res
    }

    async fn stalled_inner(&self, run: Run, budget: Duration) -> Option<Outcome> {
        let image = match run.session {
            Session::NoCache | Session::Watched => SessionImage::None,
            Session::Cold => SessionImage::Write,
            Session::Warm => {
                let opts = self.opts();
                let cold_mode =
                    if run.mode == Mode::JitPar { Mode::Jit } else { run.mode };
                let (cold, image) = run_session(
                    self.code,
                    cold_mode,
                    run.route,
                    SessionImage::Write,
                    budget,
                    opts,
                )
                .await;
                SessionImage::Read(restorable(&cold, image).ok()?)
            }
        };
        let watched = run.session == Session::Watched;
        let opts = RunOpts { watch_progress: true, watched, ..self.opts() };
        let probe =
            run_subject(self.code, run.mode, run.route, image, budget, opts).await;
        probe.stalled.then_some(probe.outcome)
    }

    /// Jobs needed to produce every run of `pairs` not made yet.
    fn plan_jobs(&self, pairs: &[Pair]) -> Vec<Job> {
        let mut jobs: Vec<Job> = Vec::new();
        for (a, b) in pairs.iter().filter_map(|p| p.runs()) {
            for r in [a, b] {
                if self.runs.iter().any(|(x, _)| *x == r) {
                    continue;
                }
                match r.session {
                    Session::NoCache | Session::Watched => {
                        if !jobs.iter().any(|j| matches!(j, Job::Plain(x) if *x == r)) {
                            jobs.push(Job::Plain(r));
                        }
                    }
                    Session::Warm if r.mode == Mode::JitPar => {
                        if let Some(Job::Sessions { par_warm, .. }) =
                            jobs.iter_mut().find(|j| {
                                matches!(
                                    j,
                                    Job::Sessions { mode: Mode::Jit, route, .. }
                                        if *route == r.route
                                )
                            })
                        {
                            *par_warm = true;
                        } else {
                            jobs.push(Job::Sessions {
                                mode: Mode::Jit,
                                route: r.route,
                                warm: false,
                                par_warm: true,
                            });
                        }
                    }
                    Session::Cold | Session::Warm => {
                        if let Some(Job::Sessions { warm, .. }) =
                            jobs.iter_mut().find(|j| {
                                matches!(
                                    j,
                                    Job::Sessions { mode, route, .. }
                                        if *mode == r.mode && *route == r.route
                                )
                            })
                        {
                            *warm = true;
                        } else {
                            jobs.push(Job::Sessions {
                                mode: r.mode,
                                route: r.route,
                                warm: true,
                                par_warm: false,
                            });
                        }
                    }
                }
            }
        }
        jobs
    }

    /// Retry runs that failed transiently while sharing one address-space cap
    /// with concurrent siblings, now that every sibling in the batch has exited.
    async fn retry_concurrent_failures(&mut self, from: usize) {
        let candidates: Vec<Run> = self.runs[from..].iter().map(|(r, _)| *r).collect();
        for r in candidates {
            let o = self.get(r);
            let retry = match o {
                Outcome::HarnessErr(_) => true,
                Outcome::CompileErr(_) | Outcome::RuntimeErr(_)
                    if r.session == Session::Warm =>
                {
                    let cold_mode =
                        if r.mode == Mode::JitPar { Mode::Jit } else { r.mode };
                    let cold =
                        Run { mode: cold_mode, route: r.route, session: Session::Cold };
                    !self
                        .runs
                        .iter()
                        .find(|(x, _)| *x == cold)
                        .is_some_and(|(_, c)| c.agrees_with(o))
                }
                _ => false,
            };
            if retry {
                self.remake(r, self.timeout).await;
            }
        }
    }

    /// Make every run of `pairs` not made yet, concurrently.
    async fn make(&mut self, pairs: &[Pair]) {
        let jobs = self.plan_jobs(pairs);
        let (code, timeout, opts) = (self.code, self.timeout, self.opts());
        if serial_runs() || jobs.len() <= 1 {
            for j in jobs {
                self.runs.extend(do_job(code, j, timeout, opts).await);
            }
        } else {
            let from = self.runs.len();
            let done = futures::future::join_all(
                jobs.into_iter().map(|j| do_job(code, j, timeout, opts)),
            )
            .await;
            self.runs.extend(done.into_iter().flatten());
            self.retry_concurrent_failures(from).await;
        }
    }

    /// Make every run of `pairs` not made yet, reusing `pool` for non-session
    /// runs. Returns `true` if any persistent run detected a cleanup leak.
    async fn make_persistent(
        &mut self,
        pairs: &[Pair],
        subj: &Subject,
        pool: &mut PersistentPool,
    ) -> bool {
        let jobs = self.plan_jobs(pairs);
        if jobs.is_empty() {
            return false;
        }
        let concurrent = !serial_runs() && jobs.len() > 1;
        let from = self.runs.len();
        let (done, leaked) =
            pool.run_jobs(self.code, subj, jobs, self.timeout, self.opts()).await;
        self.runs.extend(done);
        if concurrent {
            self.retry_concurrent_failures(from).await;
        }
        leaked
    }

    /// Make the runs of every comparison in `pair`'s group.
    async fn make_group(&mut self, pairs: &[Pair], pair: Pair) {
        let group: Vec<Pair> =
            pairs.iter().copied().filter(|p| p.group() == pair.group()).collect();
        self.make(&group).await;
    }

    /// Make the runs of every comparison in `pair`'s group on `pool`.
    async fn make_group_persistent(
        &mut self,
        pairs: &[Pair],
        pair: Pair,
        subj: &Subject,
        pool: &mut PersistentPool,
    ) -> bool {
        let group: Vec<Pair> =
            pairs.iter().copied().filter(|p| p.group() == pair.group()).collect();
        self.make_persistent(&group, subj, pool).await
    }

    /// The node-walk's construction outlived the deadline, and again at
    /// the slow budget: a single-run finding, since every run shares the
    /// checker. When the slow rerun completes, store it so the Engine pair
    /// compares against it (and retries the JIT side at the slow budget).
    async fn construction(&mut self) -> Option<Divergence> {
        let (a, _) = Pair::Engine.runs()?;
        let o @ Outcome::Timeout(Containment::Compile) = self.get(a).clone() else {
            return None;
        };
        let again = run_one(self.code, a, slow_budget(self.timeout)).await;
        if matches!(again, Outcome::Timeout(Containment::Compile)) {
            return Some(Divergence {
                code: self.code.to_string(),
                reference: o,
                tested: again,
                tier: self.tier,
                pair: Pair::Construction,
            });
        }
        if let Some((_, x)) = self.runs.iter_mut().find(|(r, _)| *r == a) {
            *x = again;
        }
        self.confirmed = true;
        None
    }

    /// Both engines refused the program, but the check alone accepts it:
    /// elaboration refused what the check passed. A compile verdict owes
    /// nothing to values, so an excluded program is checked too.
    async fn check_pair(&self) -> Option<Divergence> {
        self.check_pair_with(None).await
    }

    async fn check_pair_with(
        &self,
        check_rt: Option<&mut Option<TestCtx>>,
    ) -> Option<Divergence> {
        let (a, b) = Pair::Engine.runs()?;
        let (Outcome::CompileErr(_), jit @ Outcome::CompileErr(e)) =
            (self.get(a), self.get(b))
        else {
            return None;
        };
        if graphix_compiler::analysis::build_only_refusal(e) {
            return None;
        }
        if run_log() {
            eprintln!("RUN CHECK");
        }
        let accepted = match check_rt {
            Some(rt) => matches!(
                check_only_with(rt, self.code, self.timeout).await,
                Ok(CheckOnly::Accept)
            ),
            None => check_only(self.code, self.timeout).await.is_ok(),
        };
        if run_log() {
            eprintln!("DONE CHECK");
        }
        if !accepted {
            return None;
        }
        Some(Divergence {
            code: self.code.to_string(),
            reference: Outcome::Checked,
            tested: jit.clone(),
            tier: self.tier,
            pair: Pair::Check,
        })
    }

    /// A traced value that failed `Type::is_a` against the last
    /// expression's static type is a single-run soundness finding,
    /// checked across every tier (even Excluded).
    fn type_violation(&self) -> Option<Divergence> {
        let (_, o) =
            self.runs.iter().find(|(_, o)| matches!(o, Outcome::TypeViolation(_)))?;
        Some(Divergence {
            code: self.code.to_string(),
            reference: o.clone(),
            tested: o.clone(),
            tier: self.tier,
            pair: Pair::TypeSoundness,
        })
    }

    /// A twin violation is a single-run finding: a bug breaking every run
    /// identically agrees on the wrong answer. Confirmed by one rerun.
    async fn twin(&mut self) -> Option<Divergence> {
        if self.tier == OracleTier::Excluded {
            return None;
        }
        while self.scanned < self.runs.len() {
            let (run, o) = self.runs[self.scanned].clone();
            self.scanned += 1;
            if twin_violation(&o)
                && twin_violation(&run_one(self.code, run, self.timeout).await)
            {
                return Some(Divergence {
                    code: self.code.to_string(),
                    reference: o.clone(),
                    tested: o,
                    tier: self.tier,
                    pair: Pair::Twin,
                });
            }
        }
        None
    }

    fn step_settle(&self, settled: Settled, dropped: &mut bool) -> Option<CheckOutcome> {
        match settled {
            Settled::Agree => self.type_violation().map(CheckOutcome::Diverge),
            Settled::Drop => {
                if let Some(d) = self.type_violation() {
                    return Some(CheckOutcome::Diverge(d));
                }
                *dropped = true;
                None
            }
            Settled::Diverge(pair, reference, tested) => {
                Some(CheckOutcome::Diverge(Divergence {
                    code: self.code.to_string(),
                    reference,
                    tested,
                    tier: self.tier,
                    pair,
                }))
            }
            Settled::Harness(e) => Some(CheckOutcome::Harness(e)),
        }
    }

    /// Whether the serial node-walk was contained or dropped beside the
    /// JIT runs, leaving `Mode::JitPar` unrefuted until compared against
    /// serial `Mode::Jit`.
    fn needs_jit_par_fallback(
        &self,
        pair: Pair,
        engine_dropped: bool,
        par_dropped: bool,
    ) -> bool {
        pair == Pair::Par(Mode::JitPar)
            && (engine_dropped || par_dropped)
            && matches!(
                self.get(Run::plain(Mode::Interp, Route::InLanguage)),
                Outcome::Timeout(_)
            )
    }

    fn runtime_contained(&self, pair: Pair, a: &Outcome, b: &Outcome) -> bool {
        let (ra, rb) = pair.runs().expect("a comparison");
        let is_runtime = |o: &Outcome| {
            matches!(
                o,
                Outcome::Trace(_)
                    | Outcome::RuntimeErr(_)
                    | Outcome::Timeout(
                        Containment::Deadline
                            | Containment::StackBudget
                            | Containment::ActivationBudget
                    )
            )
        };
        let reason = if Strength::of(pair, self.tier) == Strength::Kind
            && is_runtime(a)
            && is_runtime(b)
        {
            "an excluded program's runtime outcome depends on its values"
        } else if ra.mode.node_walk()
            && !rb.mode.node_walk()
            && matches!(
                a,
                Outcome::Timeout(
                    Containment::StackBudget | Containment::ActivationBudget
                )
            )
            && matches!(b, Outcome::Trace(_))
        {
            "the node-walk exceeded its stack or activation budget; the kernel's value stands unrefuted"
        } else if matches!(pair, Pair::Par(_) | Pair::JitPar)
            && matches!(
                (a, b),
                (Outcome::Timeout(Containment::StackBudget), Outcome::Trace(_))
                    | (Outcome::Trace(_), Outcome::Timeout(Containment::StackBudget))
            )
        {
            "the stack budget stopped one schedule and not the other"
        } else if environment_stopped_it(self.code, a, b) {
            "the environment decided whether it ran at all: one run did nothing"
        } else {
            return false;
        };
        eprintln!("CONTAINED — {reason}; not recorded");
        eprintln!("    program: {}", self.code.replace('\n', "\\n"));
        true
    }

    /// One comparison through the confirm ladder.
    async fn settle(&mut self, pair: Pair) -> Settled {
        let (ra, rb) = pair.runs().expect("a comparison");
        let s = Strength::of(pair, self.tier);
        let (mut a, mut b) = (self.get(ra).clone(), self.get(rb).clone());
        // A node-walk budget beside a JIT deadline is no race between two
        // descents: the JIT's native loop counts no activations, so the
        // node-walk aborts any recursion deeper than its budget, ending or
        // not. The node-walk again with the room to finish refutes a JIT
        // that, given the same room, does not finish too; another abort
        // says nothing.
        if s != Strength::Kind
            && ra.mode.node_walk()
            && !rb.mode.node_walk()
            && ra.session == Session::NoCache
            && matches!(
                a,
                Outcome::Timeout(
                    Containment::StackBudget | Containment::ActivationBudget
                )
            )
            && matches!(b, Outcome::Timeout(Containment::Deadline))
        {
            self.confirmed = true;
            let budget = slow_budget(self.timeout);
            let opts = RunOpts {
                activations: Some(self.activations.unwrap_or(ACTIVATION_BUDGET) * 4),
                ..RunOpts::default()
            };
            let roomy = async |run: Run| {
                let image = SessionImage::None;
                log_run("RUN", run);
                let o = run_subject(self.code, run.mode, run.route, image, budget, opts)
                    .await
                    .outcome;
                log_run("DONE", run);
                o
            };
            let again = roomy(ra).await;
            if let Outcome::HarnessErr(e) = again {
                return Settled::Harness(e);
            }
            if matches!(again, Outcome::Trace(_)) {
                let tested = roomy(rb).await;
                if let Outcome::HarnessErr(e) = tested {
                    return Settled::Harness(e);
                }
                if again.agrees_at(&tested, s) {
                    return Settled::Agree;
                }
                return Settled::Diverge(pair, again, tested);
            }
            eprintln!(
                "CONTAINED — the node-walk exceeded its budget beside a JIT deadline, \
                 and again with four times the activations; not recorded"
            );
            eprintln!("    program: {}", self.code.replace('\n', "\\n"));
            return Settled::Drop;
        }
        if a.agrees_at(&b, s) {
            return Settled::Agree;
        }
        self.confirmed = true;
        if self.runtime_contained(pair, &a, &b) {
            return Settled::Drop;
        }
        // `#[tail_recursive]`'s loop is the JIT's assertion: the node-walk
        // checks only its shape, so a body that does not fuse runs there,
        // to a trace or a containment, and is refused by the JIT
        if ra.mode.node_walk()
            && !rb.mode.node_walk()
            && !matches!(a, Outcome::CompileErr(_))
            && let Outcome::CompileErr(e) = &b
            && e.contains("#[tail_recursive]: no loop is built")
        {
            eprintln!("JIT ASSERTION — #[tail_recursive] built no loop; not recorded");
            eprintln!("    program: {}", self.code.replace('\n', "\\n"));
            return Settled::Drop;
        }
        let retry = if a.needs_slow_retry(&b) {
            Some(ra)
        } else if b.needs_slow_retry(&a) {
            Some(rb)
        } else {
            None
        };
        let budget =
            if retry.is_some() { slow_budget(self.timeout) } else { self.timeout };
        if let Some(run) = retry {
            let cpu = self_cpu();
            self.remake(run, budget).await;
            let mut burned = self_cpu().saturating_sub(cpu);
            let mut slow_run = run;
            if let Some(e) = self.harness_err() {
                return Settled::Harness(e);
            }
            (a, b) = (self.get(ra).clone(), self.get(rb).clone());
            if a.agrees_at(&b, s) {
                return Settled::Agree;
            }
            if self.runtime_contained(pair, &a, &b) {
                return Settled::Drop;
            }
            // When a construction timeout was remade beside a normal-budget
            // Deadline, give the Deadline side the slow budget too.
            let other = if run == ra { rb } else { ra };
            let (this_o, other_o) = if run == ra { (&a, &b) } else { (&b, &a) };
            if matches!(other_o, Outcome::Timeout(Containment::Deadline))
                && !matches!(this_o, Outcome::Timeout(_))
            {
                let other_cpu = self_cpu();
                self.remake(other, budget).await;
                burned = self_cpu().saturating_sub(other_cpu);
                slow_run = other;
                if let Some(e) = self.harness_err() {
                    return Settled::Harness(e);
                }
                (a, b) = (self.get(ra).clone(), self.get(rb).clone());
                if a.agrees_at(&b, s) {
                    return Settled::Agree;
                }
                if self.runtime_contained(pair, &a, &b) {
                    return Settled::Drop;
                }
            }
            // A wedge sits at ~0% CPU; seconds of burn are an honestly slow
            // reference, which refutes nothing, unless it burns them inside
            // one cycle: a run that starts no cycle over the second half of
            // the slow budget loops there, which the tested side's answer
            // refutes
            if slow_run == ra
                && matches!(a, Outcome::Timeout(_))
                && burned >= Duration::from_secs(5)
            {
                if let Some(stalled) = self.stalled(ra, budget).await {
                    if let Outcome::HarnessErr(e) = stalled {
                        return Settled::Harness(e);
                    }
                    return Settled::Diverge(pair, stalled, b);
                }
                eprintln!(
                    "SLOW — the reference burned {:.1}s CPU over a {:.0}s budget \
                     without finishing; not recorded",
                    burned.as_secs_f64(),
                    budget.as_secs_f64()
                );
                eprintln!("    program: {}", self.code.replace('\n', "\\n"));
                return Settled::Drop;
            }
        }
        // a reference that disagrees with itself is nondeterminism, a
        // finding where the program has no source of it; a rerun that
        // differs only by a Timeout under load retries at slow_budget and
        // stays inconclusive if it still times out
        let slow = slow_budget(self.timeout);
        let mut again = run_one(self.code, ra, budget).await;
        if let Outcome::HarnessErr(e) = again {
            return Settled::Harness(e);
        }
        if !again.agrees_at(&a, s)
            && matches!(again, Outcome::Timeout(_)) != matches!(a, Outcome::Timeout(_))
            && budget < slow
        {
            again = run_one(self.code, ra, slow).await;
            if let Outcome::HarnessErr(e) = again {
                return Settled::Harness(e);
            }
        }
        if !again.agrees_at(&a, s) {
            if matches!(again, Outcome::Timeout(_)) != matches!(a, Outcome::Timeout(_)) {
                return Settled::Diverge(pair, a, b);
            }
            if self.tier == OracleTier::Exact {
                return Settled::Diverge(Pair::Rerun(ra), a, again);
            }
            return self.varied("reference", &a, &again);
        }
        // a program with a source of nondeterminism may take its values
        // from the order its replies land in: the tested run's answer is
        // one only if it repeats
        if self.tier != OracleTier::Exact {
            let mut again = run_one(self.code, rb, budget).await;
            if let Outcome::HarnessErr(e) = again {
                return Settled::Harness(e);
            }
            if !again.agrees_at(&b, s)
                && matches!(again, Outcome::Timeout(_))
                    != matches!(b, Outcome::Timeout(_))
                && budget < slow
            {
                again = run_one(self.code, rb, slow).await;
                if let Outcome::HarnessErr(e) = again {
                    return Settled::Harness(e);
                }
            }
            if !again.agrees_at(&b, s)
                && matches!(again, Outcome::Timeout(_))
                    == matches!(b, Outcome::Timeout(_))
            {
                return self.varied("tested run", &b, &again);
            }
        }
        Settled::Diverge(pair, a, b)
    }

    /// A run of a program with a source of nondeterminism disagreed with
    /// its rerun: its comparison says nothing.
    fn varied(&self, who: &str, first: &Outcome, rerun: &Outcome) -> Settled {
        eprintln!("NONDETERMINISTIC — the {who} disagreed with its rerun; not recorded");
        eprintln!("    program: {}", self.code.replace('\n', "\\n"));
        eprintln!("    first: {}", render(first));
        eprintln!("    rerun: {}", render(rerun));
        Settled::Drop
    }

    /// How an agreement concluded: the engines' kind, unless the ladder
    /// decided something or the program is excluded. A contained callable
    /// is unsure: its runs are four, the budget's race decides it.
    /// [`Self::verdict`], a refusal's with the node-walk's innermost cause
    /// and a containment's with both engines' containment kinds.
    fn recorded(&self) -> Recorded {
        let verdict = self.verdict();
        let (a, b) = Pair::Engine.runs().expect("a comparison");
        let why = match (verdict, self.get(a), self.get(b)) {
            (Verdict::Rejected, Outcome::CompileErr(e) | Outcome::RuntimeErr(e), _) => {
                Some(tm_error_head(e).replace('\t', " "))
            }
            (Verdict::Contained, Outcome::Timeout(ca), Outcome::Timeout(cb)) => {
                Some(format!("{ca:?}/{cb:?}"))
            }
            _ => None,
        };
        Recorded { verdict, why }
    }

    fn verdict(&self) -> Verdict {
        let Some((a, b)) = Pair::Engine.runs() else { unreachable!() };
        let v = Verdict::of(self.get(a), self.get(b));
        // a rejection is a compile verdict, owed at every tier
        if self.tier == OracleTier::Excluded {
            return if v == Verdict::Rejected { v } else { Verdict::Excluded };
        }
        if self.confirmed {
            return Verdict::Unsure;
        }
        match v {
            Verdict::Contained if callable::has_header(self.code) => Verdict::Unsure,
            v => v,
        }
    }
}

/// The budget that tells a starved child from a hang: 8x, with an
/// absolute floor, since the scale gap is unbounded and load stretches
/// CPU seconds into wall minutes.
fn slow_budget(timeout: Duration) -> Duration {
    (timeout * 8).max(Duration::from_secs(60))
}

/// The longest a healthy `check-one` of `code` takes: its first runs (the
/// engine group, two cold-then-warm sessions per route, the forked pair,
/// the check, a twin's rerun) and every run its comparisons' ladders may
/// remake at the slow budget (a session's cold and warm runs are one job,
/// so either remakes both), each run with its shutdown grace.
fn check_deadline(code: &str, timeout: Duration) -> Duration {
    let grace = Duration::from_secs(5);
    let mut runs: Vec<Run> = Vec::new();
    for (a, b) in comparisons(code, sessions_enabled()).into_iter().filter_map(Pair::runs)
    {
        for r in [a, b] {
            if !runs.contains(&r) {
                runs.push(r);
            }
        }
    }
    let slow =
        runs.iter().map(|r| if r.session == Session::NoCache { 1 } else { 2 }).sum();
    (timeout + grace) * 12
        + (slow_budget(timeout) + grace) * slow
        + Duration::from_secs(60)
}

/// Per-subject verdict from a batch child. Only agreement is trusted
/// from a batch; anything else re-runs through `check_isolated`, so
/// every finding still derives from a fresh single-subject process.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum BatchVerdict {
    /// Both outcomes were runtime traces: the ring-admission bar.
    Ran,
    /// Both builds refused it.
    Refused,
    /// Any other agreement.
    Agree,
    /// Not a clean agreement (divergence-shaped, timeout, ineligible
    /// subject) — the parent re-runs individually.
    Other,
}

/// Internal outcome of one subject in a persistent batch worker.
enum BatchOutcome {
    Verdict(BatchVerdict),
    /// Confirmed cross-program state contamination: an `Exact` divergence
    /// that agreed on fresh runtimes and reproduced after a deleted prior
    /// program from the batch.
    Contaminated(String),
}

pub async fn run_batch(
    progs: &[String],
    timeout: Duration,
    mut report: impl FnMut(usize, BatchVerdict),
) {
    let mut pool = PersistentPool::new();
    for (i, code) in progs.iter().enumerate() {
        let verdict = match Subject::parse(code, "test") {
            Ok(s) => match first_pass_persistent(
                code,
                &s,
                sessions_sampled(i),
                timeout,
                &mut pool,
            )
            .await
            {
                BatchOutcome::Verdict(v) => v,
                BatchOutcome::Contaminated(_) => BatchVerdict::Other,
            },
            Err(_) => BatchVerdict::Other,
        };
        report(i, verdict);
    }
    pool.shutdown().await;
}

/// [`check_verdict`] without its ladder, running non-session comparisons on
/// `pool`'s reusable runtimes: an agreement only when every comparison agrees
/// at once, no run timed out or failed, and no runtime grew state across
/// load → delete; anything else goes back through the individual path, except
/// a confirmed cross-program contamination which comes back directly.
async fn first_pass_persistent(
    code: &str,
    subj: &Subject,
    sessions: bool,
    timeout: Duration,
    pool: &mut PersistentPool,
) -> BatchOutcome {
    pool.maybe_recycle_on_rss().await;
    let tier = subj.tier;
    let pairs = comparisons(code, sessions);
    let mut o = Oracle::new(code, tier, timeout, None);
    let mut leaked = o.make_persistent(&[Pair::Engine], subj, pool).await;
    if leaked {
        return BatchOutcome::Verdict(BatchVerdict::Other);
    }
    if o.check_pair_with(Some(&mut pool.check_rt)).await.is_some() {
        return BatchOutcome::Verdict(BatchVerdict::Other);
    }
    let (a, b) = Pair::Engine.runs().expect("a comparison");
    if matches!((o.get(a), o.get(b)), (Outcome::CompileErr(_), Outcome::CompileErr(_))) {
        pool.note_recent(code);
        return BatchOutcome::Verdict(BatchVerdict::Refused);
    }
    let suspect = |o: &Outcome| {
        matches!(
            o,
            Outcome::Timeout(_)
                | Outcome::RuntimeErr(_)
                | Outcome::HarnessErr(_)
                | Outcome::TypeViolation(_)
        ) || (tier != OracleTier::Excluded && twin_violation(o))
    };
    for &pair in &pairs {
        leaked |= o.make_group_persistent(&pairs, pair, subj, pool).await;
        if leaked || o.runs.iter().any(|(_, x)| suspect(x)) {
            return BatchOutcome::Verdict(BatchVerdict::Other);
        }
        let (pa, pb) = pair.runs().expect("a comparison");
        let strength = Strength::of(pair, tier);
        if !o.get(pa).agrees_at(o.get(pb), strength) {
            let recent: Vec<String> = pool.recent.iter().cloned().collect();
            // Recycle poisoned slots before probing contamination or continuing.
            pool.recycle_slots().await;
            if tier == OracleTier::Exact
                && let Some(report) =
                    check_contamination(&recent, code, pair, strength, timeout).await
            {
                return BatchOutcome::Contaminated(report);
            }
            return BatchOutcome::Verdict(BatchVerdict::Other);
        }
    }
    if o.runs.iter().any(|(_, x)| suspect(x)) {
        return BatchOutcome::Verdict(BatchVerdict::Other);
    }
    pool.note_recent(code);
    let verdict = match (o.get(a), o.get(b)) {
        // the ring-admission bar, as the individual path's
        (Outcome::Trace(_), Outcome::Trace(_))
            if tier != OracleTier::Excluded && !callable::has_header(code) =>
        {
            BatchVerdict::Ran
        }
        (Outcome::CompileErr(_), Outcome::CompileErr(_)) => BatchVerdict::Refused,
        _ => BatchVerdict::Agree,
    };
    BatchOutcome::Verdict(verdict)
}

/// Batch size for the campaign pool's batch children. 1 disables
/// batching. Larger than the default starves the mutation ring's
/// agreement feedback and coarsens pool granularity in finite gates.
fn batch_size() -> usize {
    std::env::var("GRAPHIX_FUZZ_BATCH")
        .ok()
        .and_then(|s| s.parse().ok())
        .unwrap_or(64)
        .max(1)
}

/// The soak pool's sources, in mix order.
pub const SOURCES: usize = 5;

pub const SOURCE_KINDS: [SourceKind; SOURCES] = [
    SourceKind::Fuzz,
    SourceKind::Generate,
    SourceKind::Reactive,
    SourceKind::Typemorph,
    SourceKind::Repl,
];

/// Which generator a work order asks the child to run.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum SourceKind {
    Fuzz,
    Generate,
    Reactive,
    /// Acceptance probes (`typemorph`): the corpus pins once, then
    /// generated programs and mutants; a flip is the finding.
    Typemorph,
    /// Multi-input REPL sessions (`repl_fuzz`): 2–3 sequential top-level
    /// inputs under `CFlag::ReplaceImports`.
    Repl,
}

impl SourceKind {
    pub fn tag(&self) -> &'static str {
        match self {
            SourceKind::Fuzz => "fuzz",
            SourceKind::Generate => "generate",
            SourceKind::Reactive => "reactive",
            SourceKind::Typemorph => "typemorph",
            SourceKind::Repl => "repl",
        }
    }

    /// What this source's findings are called in its progress line.
    pub fn findings(&self) -> &'static str {
        match self {
            SourceKind::Typemorph => "flips",
            _ => "divergences",
        }
    }

    pub fn parse(s: &str) -> Option<Self> {
        match s {
            "fuzz" => Some(SourceKind::Fuzz),
            "generate" => Some(SourceKind::Generate),
            "reactive" => Some(SourceKind::Reactive),
            "typemorph" => Some(SourceKind::Typemorph),
            "repl" => Some(SourceKind::Repl),
            _ => None,
        }
    }
}

/// What the parent asks a child to do, instead of what to run, so the
/// parent's cost is per batch and per finding rather than per subject.
/// `ring` is a small sample of the mutation ring for the child to breed
/// from, not a snapshot. `pins` are regression corpus indices checked
/// before anything is drawn.
#[derive(Debug, Clone)]
pub struct WorkOrder {
    pub kind: SourceKind,
    pub seed: u64,
    pub count: usize,
    pub ring: Vec<String>,
    pub pins: std::ops::Range<usize>,
}

impl WorkOrder {
    pub fn encode(&self) -> String {
        let mut out = format!(
            "{} {} {} {} {} {}\n",
            self.kind.tag(),
            self.seed,
            self.count,
            self.ring.len(),
            self.pins.start,
            self.pins.end,
        );
        for p in &self.ring {
            out.push_str(&format!("{}\n", p.len()));
            out.push_str(p);
        }
        out
    }

    pub fn decode(input: &str) -> anyhow::Result<Self> {
        let (head, mut rest) =
            input.split_once('\n').ok_or_else(|| anyhow::anyhow!("work order: empty"))?;
        let mut it = head.split_whitespace();
        let kind = it
            .next()
            .and_then(SourceKind::parse)
            .ok_or_else(|| anyhow::anyhow!("work order: bad source"))?;
        let seed: u64 = it.next().unwrap_or("0").parse()?;
        let count: usize = it.next().unwrap_or("0").parse()?;
        let nring: usize = it.next().unwrap_or("0").parse()?;
        let pins: usize = it.next().unwrap_or("0").parse()?;
        let pins = pins..it.next().unwrap_or("0").parse()?;
        let mut ring = Vec::with_capacity(nring);
        for _ in 0..nring {
            let (len, tail) = rest
                .split_once('\n')
                .ok_or_else(|| anyhow::anyhow!("work order: truncated ring header"))?;
            let len: usize = len.trim().parse()?;
            if tail.len() < len {
                anyhow::bail!("work order: truncated ring body");
            }
            ring.push(tail[..len].to_string());
            rest = &tail[len..];
        }
        Ok(WorkOrder { kind, seed, count, ring, pins })
    }

    /// Build the generator this order describes. Seeded from the order,
    /// so a subject stays reproducible as (kind, seed, index).
    pub fn generator(&self) -> Box<dyn FnMut() -> String + Send> {
        let mut rng = mutate::Rng::new(self.seed);
        match self.kind {
            SourceKind::Generate => Box::new(move || generate::gen_program(&mut rng)),
            SourceKind::Reactive => {
                Box::new(move || generate::reactive::gen_reactive_program(&mut rng))
            }
            SourceKind::Fuzz => {
                let seeds = corpus::all_seeds();
                let donors = mutate::donor_pool(&seeds);
                let ring = self.ring.clone();
                Box::new(move || mutant(&mut rng, &seeds, &donors, &ring))
            }
            SourceKind::Typemorph => {
                let seeds = corpus::all_seeds();
                let donors = mutate::donor_pool(&seeds);
                let ring = self.ring.clone();
                let mut pins = self.pins.clone();
                Box::new(move || match pins.next() {
                    Some(i) => corpus::REGRESSION_CORPUS[i].1.to_string(),
                    None => match rng.below(3) {
                        0 => generate::gen_program(&mut rng),
                        1 => generate::reactive::gen_reactive_program(&mut rng),
                        _ => mutant(&mut rng, &seeds, &donors, &ring),
                    },
                })
            }
            SourceKind::Repl => {
                Box::new(move || repl_fuzz::gen_repl_session(&mut rng).render())
            }
        }
    }
}

/// A mutant of a ring sample or a corpus seed, half each while the ring
/// has anything; the seed itself when eight mutation tries fail.
fn mutant(
    rng: &mut mutate::Rng,
    seeds: &[&'static str],
    donors: &[Expr],
    ring: &[String],
) -> String {
    for _ in 0..8 {
        let s = if !ring.is_empty() && rng.below(2) == 0 {
            ring[rng.below(ring.len())].clone()
        } else {
            seeds[rng.below(seeds.len())].to_string()
        };
        if let Some(p) = mutate::mutate_wrapper(&s, donors, rng, 5) {
            return p;
        }
    }
    seeds[rng.below(seeds.len())].to_string()
}

/// Cap on mutant attempts per accepted subject in a `SourceKind::Fuzz` batch,
/// so a batch fills with typechecking subjects without spinning unboundedly
/// if acceptance drops.
const FUZZ_ATTEMPT_MULTIPLIER: usize = 16;

fn fuzz_max_attempts(count: usize) -> usize {
    count.saturating_mul(FUZZ_ATTEMPT_MULTIPLIER).max(count)
}

/// The `gen-batch` child body: generate the order's subjects, run them
/// against a persistent runtime pool, and report back only what the
/// parent cannot compute for itself: a verdict line per subject, and
/// the program text only for a divergence, contamination, or ring-novel shape.
pub async fn run_work_order<W: std::io::Write>(
    order: &WorkOrder,
    timeout: Duration,
    out: &mut W,
) {
    let mut next = order.generator();
    if order.kind == SourceKind::Typemorph {
        let progs: Vec<String> = (0..order.count).map(|_| next()).collect();
        return typemorph_work_order(&progs, timeout, out).await;
    }
    if order.kind == SourceKind::Repl {
        let progs: Vec<String> = (0..order.count).map(|_| next()).collect();
        return repl_fuzz::repl_work_order(&progs, timeout, out).await;
    }
    let mut pool = PersistentPool::new();
    let emit = |out: &mut W, idx: usize, prog: &str, res: BatchOutcome, breed: bool| {
        match res {
            BatchOutcome::Contaminated(report) => {
                let _ = writeln!(out, "V {idx} C");
                write_program(out, "P", idx, &report);
            }
            BatchOutcome::Verdict(v) => {
                let tag = match v {
                    BatchVerdict::Ran => "R",
                    BatchVerdict::Refused => "J",
                    BatchVerdict::Agree => "A",
                    BatchVerdict::Other => "O",
                };
                let _ = writeln!(out, "V {idx} {tag}");
                if v == BatchVerdict::Other {
                    write_program(out, "P", idx, prog);
                } else if breed
                    && v == BatchVerdict::Ran
                    && prog.len() <= RING_PROG_BYTES_CAP
                    && let Some((sig, nodes, ok)) = mutate::shape_stats(prog)
                    && ok
                    && (8..=600).contains(&nodes)
                {
                    write_program(out, "N", sig, prog);
                }
            }
        }
        let _ = out.flush();
    };
    if order.kind == SourceKind::Fuzz {
        let max_attempts = fuzz_max_attempts(order.count);
        let mut accepted = 0usize;
        for attempt in 0..max_attempts {
            if accepted >= order.count {
                break;
            }
            let prog = next();
            let res = match check_only_with(&mut pool.check_rt, &prog, timeout).await {
                Ok(CheckOnly::Refused) => BatchOutcome::Verdict(BatchVerdict::Refused),
                Ok(CheckOnly::Panicked | CheckOnly::Timeout) | Err(_) => {
                    accepted += 1;
                    BatchOutcome::Verdict(BatchVerdict::Other)
                }
                Ok(CheckOnly::Accept) => {
                    let i = accepted;
                    accepted += 1;
                    match Subject::parse(&prog, "test") {
                        Ok(s) => {
                            first_pass_persistent(
                                &prog,
                                &s,
                                sessions_sampled(i),
                                timeout,
                                &mut pool,
                            )
                            .await
                        }
                        Err(_) => BatchOutcome::Verdict(BatchVerdict::Other),
                    }
                }
            };
            emit(out, attempt, &prog, res, true);
        }
    } else {
        for i in 0..order.count {
            let prog = next();
            let res = match Subject::parse(&prog, "test") {
                Ok(s) => {
                    first_pass_persistent(
                        &prog,
                        &s,
                        sessions_sampled(i),
                        timeout,
                        &mut pool,
                    )
                    .await
                }
                Err(_) => BatchOutcome::Verdict(BatchVerdict::Other),
            };
            emit(out, i, &prog, res, false);
        }
    }
    pool.shutdown().await;
    let _ = writeln!(out, "CPU {}", self_cpu().as_micros());
    let _ = out.flush();
}

/// The typemorph body of a work order: every subject's probes, a line
/// per subject, and the program text of each that flipped for the
/// parent to confirm in a fresh process.
async fn typemorph_work_order(
    progs: &[String],
    timeout: Duration,
    out: &mut impl std::io::Write,
) {
    let mut rt = None;
    for (i, p) in progs.iter().enumerate() {
        let suspect = match typemorph_subject_with(&mut rt, p, timeout, TM_CAP).await {
            Ok(rep) => match rep.flipped().collect::<Vec<_>>().join(" ") {
                ids if ids.is_empty() => None,
                ids => Some(format!("O {ids}")),
            },
            Err(_) => Some("U".to_string()),
        };
        match suspect {
            None => {
                let _ = writeln!(out, "V {i} A");
            }
            Some(v) => {
                let _ = writeln!(out, "V {i} {v}");
                write_program(out, "P", i, p);
            }
        }
        let _ = out.flush();
    }
    if let Some(ctx) = rt {
        let _ = tokio::time::timeout(Duration::from_secs(5), ctx.shutdown()).await;
    }
    let _ = writeln!(out, "CPU {}", self_cpu().as_micros());
    let _ = out.flush();
}

/// A program text after its `<tag> <n> <length>` line.
fn write_program(
    out: &mut impl std::io::Write,
    tag: &str,
    n: impl fmt::Display,
    p: &str,
) {
    let _ = writeln!(out, "{tag} {n} {}", p.len());
    let _ = out.write_all(p.as_bytes());
    let _ = writeln!(out);
}

/// A program a work order hands back for the individual path.
#[derive(Debug, Clone, PartialEq)]
pub(crate) enum Suspect {
    /// The child could not resolve it (a `P` line after `V i O`), and for
    /// a typemorph child the probes that flipped there.
    Flagged(String, Vec<String>),
    /// The child died before its verdict, or could not judge it (a `P`
    /// line after `V i U`).
    Unjudged(String),
    /// Confirmed cross-program state contamination from a persistent batch
    /// worker (a `P` line after `V i C`), carrying the reproducing report.
    Contaminated(String),
}

impl Suspect {
    fn prog(&self) -> &str {
        match self {
            Suspect::Flagged(p, _) | Suspect::Unjudged(p) | Suspect::Contaminated(p) => p,
        }
    }
}

/// What one work order came back with. Everything here is per-BATCH or
/// per-FINDING; nothing scales with the number of agreeing subjects.
pub(crate) struct OrderResult {
    /// Subjects the child agreed on.
    pub agreed: usize,
    /// Of those, the subjects both builds refused.
    pub refused: usize,
    /// Programs the child could not resolve, and on a child that died
    /// every subject it left without a verdict; the parent re-derives
    /// them through the individual path, which records the one that
    /// killed it.
    pub suspect: Vec<Suspect>,
    /// (signature, program) the child judged ring-worthy.
    pub novel: Vec<(u64, String)>,
    pub cpu: Duration,
    pub clean: bool,
}

/// Issue ONE work order to a child and collect its summary.
async fn run_order_child(order: &WorkOrder, timeout: Duration) -> OrderResult {
    // progress-based deadline: a healthy child flushes a line per
    // subject, and a typemorph subject is its base and every probe
    let per_subject = match order.kind {
        SourceKind::Typemorph => tm_checks(TM_CAP),
        SourceKind::Repl => 8,
        _ => 4,
    };
    let stall = timeout * per_subject + Duration::from_secs(90);
    let c = run_child(
        "gen-batch",
        &[],
        &[],
        &order.encode(),
        StderrCapture::None,
        Deadline::Stall(stall),
    )
    .await;
    let exited_zero = c.status.is_some_and(|s| s.success());
    let mut res = order_result(order, c.verdict.as_deref().unwrap_or(""), exited_zero);
    res.cpu += c.cpu;
    res
}

/// What a work order's output says, from a child that exited 0 or not.
fn order_result(order: &WorkOrder, text: &str, exited_zero: bool) -> OrderResult {
    let mut res = OrderResult {
        agreed: 0,
        refused: 0,
        suspect: Vec::new(),
        novel: Vec::new(),
        cpu: Duration::ZERO,
        clean: false,
    };
    // a subject's verdict: agreed, or its program came back as a suspect
    let mut resolved = vec![false; order.count];
    let mark = |resolved: &mut Vec<bool>, i: usize| {
        if i >= resolved.len() {
            resolved.resize(i + 1, false);
        }
        resolved[i] = true;
    };
    let mut last_seen: Option<usize> = None;
    let note_seen = |last_seen: &mut Option<usize>, i: Option<usize>| {
        if let Some(i) = i {
            *last_seen = Some(last_seen.map_or(i, |m| m.max(i)));
        }
    };
    // the last `V i O|U|C` line: the subject its `P` line hands back
    let mut handed: Option<(Option<usize>, &str, Vec<String>)> = None;
    let mut finished = false;
    let mut rest = text;
    while let Some((line, tail)) = rest.split_once('\n') {
        rest = tail;
        let mut it = line.split_whitespace();
        match it.next() {
            Some("V") => {
                let i: Option<usize> = it.next().and_then(|v| v.parse().ok());
                note_seen(&mut last_seen, i);
                match it.next() {
                    Some(v @ ("O" | "U" | "C")) => {
                        handed = Some((i, v, it.map(String::from).collect()));
                    }
                    v => {
                        res.agreed += 1;
                        res.refused += (v == Some("J")) as usize;
                        if let Some(i) = i {
                            mark(&mut resolved, i);
                        }
                    }
                }
            }
            Some(kind @ ("N" | "P")) => {
                let id: u64 = it.next().and_then(|v| v.parse().ok()).unwrap_or(0);
                let len: usize = match it.next().and_then(|v| v.parse().ok()) {
                    Some(n) => n,
                    None => break,
                };
                if rest.len() < len {
                    break;
                }
                let prog = rest[..len].to_string();
                rest = rest[len..].strip_prefix('\n').unwrap_or(&rest[len..]);
                if kind == "N" {
                    res.novel.push((id, prog));
                } else {
                    let i = id as usize;
                    note_seen(&mut last_seen, Some(i));
                    mark(&mut resolved, i);
                    res.suspect.push(match handed.take() {
                        Some((Some(j), "U", _)) if j == i => Suspect::Unjudged(prog),
                        Some((Some(j), "C", _)) if j == i => Suspect::Contaminated(prog),
                        Some((Some(j), _, flips)) if j == i => {
                            Suspect::Flagged(prog, flips)
                        }
                        _ => Suspect::Flagged(prog, Vec::new()),
                    });
                }
            }
            Some("CPU") => {
                finished = true;
                if let Some(us) = it.next().and_then(|v| v.parse::<u64>().ok()) {
                    res.cpu = Duration::from_micros(us);
                }
            }
            _ => (),
        }
    }
    res.clean = exited_zero && finished;
    if !res.clean {
        let mut next = order.generator();
        match order.kind {
            SourceKind::Fuzz => {
                let max_attempts = fuzz_max_attempts(order.count);
                if max_attempts > 0 {
                    let stop = last_seen.map_or(0, |m| m + 1).min(max_attempts - 1);
                    for i in 0..=stop {
                        let p = next();
                        if !resolved.get(i).copied().unwrap_or(false) {
                            res.suspect.push(Suspect::Unjudged(p));
                        }
                    }
                }
            }
            _ => {
                for done in resolved.into_iter().take(order.count) {
                    let p = next();
                    if !done {
                        res.suspect.push(Suspect::Unjudged(p));
                    }
                }
            }
        }
    }
    res
}

/// Coarse "same bug" key: the bisection class, the outcome kinds and
/// the trace-difference class (final-strength for final-tier and route
/// divergences). The minimizer requires a reduction to keep the bucket.
fn bucket(d: &Divergence) -> (&'static str, u8, u8, Option<trace::TraceDiff>) {
    let td = match (&d.reference, &d.tested) {
        (Outcome::Trace(a), Outcome::Trace(b)) => match Strength::of(d.pair, d.tier) {
            Strength::Exact => a.first_difference(b),
            Strength::Final => a.first_final_difference(b).map(|d| match d {
                trace::TraceDiff::FinalValue(_) => trace::TraceDiff::FinalValue(0),
                other => other,
            }),
            Strength::Kind => None,
        },
        _ => None,
    };
    (d.bisect(), d.reference.kind(), d.tested.kind(), td)
}

/// A divergence's [`Finding::key`]: its pair and [`bucket`], and for a
/// build that refused what the check accepted, what it refused
/// ([`refusal_class`]): two refusals are two bugs.
fn finding_key(d: &Divergence) -> String {
    match (d.pair, &d.reference, &d.tested) {
        (Pair::Check, _, Outcome::CompileErr(e)) => {
            format!("{:?} {:?} {}", d.pair, bucket(d), refusal_class(e))
        }
        (Pair::Cleanup(_), Outcome::RuntimeErr(fields), _) => {
            format!("{:?} {fields}", d.pair)
        }
        _ => format!("{:?} {:?}", d.pair, bucket(d)),
    }
}

/// The root cause of the compile error `e`, the last numbered line of its
/// chain and what follows it (the lines above quote the program), every
/// number collapsed: one refusal met with other variable ids is one class.
fn refusal_class(e: &str) -> String {
    let cause = |l: &str| {
        let l = l.trim_start();
        let digits = l.bytes().take_while(u8::is_ascii_digit).count();
        (digits > 0 && l[digits..].starts_with(": ")).then(|| digits + 2)
    };
    let mut root = e.trim();
    let mut at = 0;
    for l in e.split_inclusive('\n') {
        if let Some(skip) = cause(l) {
            let lead = l.len() - l.trim_start().len();
            root = e[at + lead + skip..].trim();
        }
        at += l.len();
    }
    collapse_numbers(root)
}

/// The minimizations a campaign spends on one [`Finding::key`]; later
/// findings with the key are counted, not minimized.
const MINIMIZE_PER_KEY: usize = 3;

/// What a campaign records about a divergence: its record's text and the
/// coarse key it dedups on before minimizing. A check child computes it
/// and the parent reads it back, so the parent never runs the subject.
#[derive(Debug, Clone, PartialEq)]
pub struct Finding {
    /// The pair and [`bucket`]: what the minimizer must preserve.
    pub key: String,
    pub bisect: String,
    pub labels: (String, String),
    pub reference: String,
    pub tested: String,
}

impl Finding {
    pub fn of(d: &Divergence) -> Self {
        let (la, lb) = d.pair.labels();
        Finding {
            key: finding_key(d),
            bisect: d.bisect().to_string(),
            labels: (la.to_string(), lb.to_string()),
            reference: render(&d.reference),
            tested: render(&d.tested),
        }
    }

    /// One escaped line per field.
    pub fn encode(&self) -> String {
        [
            &self.key,
            &self.bisect,
            &self.labels.0,
            &self.labels.1,
            &self.reference,
            &self.tested,
        ]
        .map(|f| escape_line(f) + "\n")
        .concat()
    }

    pub fn decode(s: &str) -> Option<Self> {
        let mut l = s.lines().map(unescape_line);
        let f = Finding {
            key: l.next()?,
            bisect: l.next()?,
            labels: (l.next()?, l.next()?),
            reference: l.next()?,
            tested: l.next()?,
        };
        Some(f)
    }
}

/// How the minimizer judges a candidate: in this process, or each in a
/// `check-one` child, which a candidate that kills the evaluator kills
/// alone.
#[derive(Clone, Copy)]
pub enum Judge {
    InProcess(Duration),
    Isolated(Duration),
}

impl Judge {
    /// The judge for minimizing a finding of key `want`: a crash's in
    /// children, else in this process.
    pub fn for_key(want: Option<&str>, timeout: Duration) -> Self {
        match want {
            Some(k) if k.starts_with(CRASH_CLASS) => Judge::Isolated(timeout),
            _ => Judge::InProcess(timeout),
        }
    }

    /// The key of what `prog` shows, `None` when it agrees: a
    /// divergence's [`Finding::key`] or a crash's [`crash_class`].
    async fn key(self, prog: &str) -> Option<String> {
        match self {
            Judge::InProcess(t) => check(prog, t).await.map(|d| finding_key(&d)),
            Judge::Isolated(t) => match check_isolated(prog, t).await.0 {
                PoolResult::Agree | PoolResult::Harness(_) => None,
                PoolResult::Diverge(f) => Some(f.key),
                PoolResult::Crash(status) => Some(crash_class(&status)),
            },
        }
    }
}

const CRASH_CLASS: &str = "CRASH ";

/// The part of a crash status naming a panic's site, kept verbatim in
/// its class.
const PANIC_SITE: &str = "panicked at ";

/// A crash's key: the child's status, its panic site and last words, with
/// every number outside the site collapsed, so one panic site reached
/// with other values is one class.
fn crash_class(status: &str) -> String {
    let words = status
        .replace(" (core dumped)", "")
        .split(" | ")
        .filter(|w| !w.starts_with("note: "))
        .map(|w| match w.starts_with(PANIC_SITE) {
            true => w.to_string(),
            false => collapse_numbers(w),
        })
        .collect::<Vec<_>>()
        .join(" | ");
    format!("{CRASH_CLASS}{words}")
}

/// The key a crash of `prog` claims a minimization under: its class, or,
/// for a status with no words to tell causes apart (a hang, a silent
/// signal), its class and its program's [`crash_key`].
fn crash_claim(status: &str, prog: &str) -> String {
    let class = crash_class(status);
    match status.contains(" | ") {
        true => class,
        false => format!("{class} | {}", crash_key(prog)),
    }
}

/// Minimize a diverging or crashing wrapper: schedule reductions first
/// (drop the schedule, epochs, injections; simplify literals; caps stay
/// fixed), then the body and each `.gx` section by [`shrink`], keeping
/// any reduction that still parses and shows the same key under
/// `judge` (a divergence's bucket, a crash's class). The headers are
/// split off before parsing and reattached around every candidate.
/// Returns the minimized wrapper and the number of oracle checks spent
/// (capped by `budget`).
///
/// With `want`, a [`Finding::key`] or a crash class, a program whose
/// finding has another key comes back unchanged. `progress` sees each smaller
/// program the minimizer settles on.
pub async fn minimize(
    code: &str,
    judge: Judge,
    budget: usize,
    want: Option<&str>,
    progress: &(dyn Fn(&str) + Sync),
) -> (String, usize) {
    let Some(target) = judge.key(code).await else {
        return (code.to_string(), 1);
    };
    if want.is_some_and(|w| w != target) {
        return (code.to_string(), 1);
    }
    let Ok((mut sched, body)) = schedule::Schedule::parse(code) else {
        return (code.to_string(), 1);
    };
    let Ok((cspec, body_owned)) = callable::CallSpec::parse(&body) else {
        return (code.to_string(), 1);
    };
    let Ok((body, mut files)) = files::split(&body_owned) else {
        return (code.to_string(), 1);
    };
    let mut current = match mutate::parse_body(body) {
        Some(e) => e,
        None => return (code.to_string(), 1),
    };
    // the callable header rides every candidate verbatim
    let reattach = |text: String| match &cspec {
        Some(c) => c.render(&text),
        None => text,
    };
    // the result is a text a check judged: a reprint from the ASTs may
    // differ from every candidate (comments dropped)
    let last_hit = Mutex::new(code.to_string());
    let progress = &|text: &str| {
        *last_hit.lock() = text.to_string();
        progress(text)
    };
    let mut calls = 1;
    'sched: while calls < budget {
        let body_text = files::render(&current.to_string(), &files);
        for cand in schedule_reductions(&sched) {
            if calls >= budget {
                break 'sched;
            }
            calls += 1;
            let text = reattach(cand.render(&body_text));
            if judge.key(&text).await.as_deref() == Some(target.as_str()) {
                progress(&text);
                sched = cand;
                continue 'sched; // restart from the smaller schedule
            }
        }
        break;
    }
    // Whole-section drops, the body AST and each `.gx` section's item
    // sequence, lapped until nothing moves: the three feed each other.
    // Each subject gets an equal slice of the remaining budget per lap
    // so the body cannot starve the sections.
    while calls < budget {
        let before = reattach(sched.render(&files::render(&current.to_string(), &files)));
        // each module's section pair, then each interface alone
        'files: while calls < budget && !files.is_empty() {
            let body_text = current.to_string();
            for cand in file_reductions(&files) {
                if calls >= budget {
                    break 'files;
                }
                calls += 1;
                let text = reattach(sched.render(&files::render(&body_text, &cand)));
                if judge.key(&text).await.as_deref() == Some(target.as_str()) {
                    progress(&text);
                    files = cand;
                    continue 'files; // restart from the smaller file set
                }
            }
            break;
        }
        let sections: Vec<usize> =
            (0..files.len()).filter(|&i| files[i].0.ends_with(".gx")).collect();
        let lap = ((budget - calls) / (1 + sections.len())).max(1);
        let cap = budget.min(calls + lap);
        current = {
            let files = &files;
            let sched = &sched;
            shrink(
                current,
                &|e| {
                    let body = e.to_string();
                    mutate::parse(&body)?;
                    Some(reattach(sched.render(&files::render(&body, files))))
                },
                &target,
                judge,
                &mut calls,
                cap,
                progress,
            )
            .await
        };
        for &i in &sections {
            let Some(items) = mutate::parse_items(&files[i].1) else {
                continue;
            };
            let cap = budget.min(calls + lap);
            let reduced = {
                let sched = &sched;
                let files = &files;
                let body = current.to_string();
                shrink(
                    items,
                    &|e| {
                        let text = mutate::render_items(e);
                        mutate::parse_items(&text)?;
                        let mut fs = files.to_vec();
                        fs[i].1 = text;
                        Some(reattach(sched.render(&files::render(&body, &fs))))
                    },
                    &target,
                    judge,
                    &mut calls,
                    cap,
                    progress,
                )
                .await
            };
            files[i].1 = mutate::render_items(&reduced);
        }
        if reattach(sched.render(&files::render(&current.to_string(), &files))) == before
        {
            break; // every subject is at a fixpoint
        }
    }
    (last_hit.into_inner(), calls)
}

/// One reduction of an AST: either replace a node, or drop a statement
/// from a block. `at`/`pos` say where to apply it; `start`/`end` are the
/// preorder extent it consumes, which is how independent reductions are
/// told apart — for a drop that is the STATEMENT's extent, not the
/// block's, so the drops found in one scan are disjoint and compose.
struct Op {
    start: usize,
    end: usize,
    at: usize,
    pos: usize,
    repl: Option<Expr>,
}

impl Op {
    fn apply(&self, prog: &Expr) -> Expr {
        match &self.repl {
            Some(r) => mutate::replace(prog, self.at, r),
            None => mutate::drop_statement(prog, self.at, self.pos),
        }
    }
}

/// Apply a round's reductions. Descending `(at, pos)`, so each one acts
/// at a coordinate no earlier one has shifted: the ops are pairwise
/// disjoint, and dropping a later statement leaves earlier positions in
/// the same block untouched.
fn apply_ops(prog: &Expr, ops: &[Op]) -> Expr {
    let mut order: Vec<&Op> = ops.iter().collect();
    order.sort_by_key(|o| std::cmp::Reverse((o.at, o.pos)));
    let mut out = prog.clone();
    for o in order {
        out = o.apply(&out);
    }
    out
}

/// Every reduction to try against `prog`, widest extent first: each
/// block statement dropped, and each node replaced by a child or a
/// constant.
fn ops(prog: &Expr) -> Vec<Op> {
    let sizes = mutate::sizes(prog);
    let mut out: Vec<Op> = mutate::statements(prog)
        .into_iter()
        .map(|(at, pos, stmt)| Op {
            start: stmt,
            end: stmt + sizes[stmt],
            at,
            pos,
            repl: None,
        })
        .collect();
    for (at, repls) in mutate::reductions_all(prog).into_iter().enumerate() {
        for repl in repls {
            out.push(Op { start: at, end: at + sizes[at], at, pos: 0, repl: Some(repl) });
        }
    }
    // Drops before replacements, each widest-first: dropping a statement
    // is where the yield is, and the campaign budget only stretches to
    // the head of this list.
    out.sort_by_key(|o| (o.repl.is_some(), std::cmp::Reverse(o.end - o.start)));
    out
}

/// Hierarchical delta-debugging on one AST, to a fixpoint or the
/// budget. `build` renders a candidate to the full program text it must
/// be checked as (`None` if malformed). A round keeps every reduction
/// that works alone and applies them all at once (they are pairwise
/// disjoint by construction); if the composite fails, halving recovers
/// a prefix, so a round that found anything always makes progress.
async fn shrink(
    mut current: Expr,
    build: &impl Fn(&Expr) -> Option<String>,
    target: &str,
    judge: Judge,
    calls: &mut usize,
    budget: usize,
    progress: &(dyn Fn(&str) + Sync),
) -> Expr {
    // A candidate must render strictly shorter: several reductions are
    // identities on some nodes, and an identity reproduces the
    // divergence by definition.
    let hits = async |e: &Expr, cur: usize, calls: &mut usize| match build(e) {
        Some(text) if text.len() < cur => {
            *calls += 1;
            judge.key(&text).await.as_deref() == Some(target)
        }
        _ => false,
    };
    while *calls < budget {
        let Some(cur) = build(&current).map(|t| t.len()) else { break };
        let mut kept: Vec<Op> = Vec::new();
        for op in ops(&current) {
            if *calls >= budget {
                break;
            }
            if kept.iter().any(|k| op.start < k.end && k.start < op.end) {
                continue; // overlaps an accepted reduction
            }
            if hits(&op.apply(&current), cur, calls).await {
                kept.push(op);
            }
        }
        if kept.is_empty() {
            break;
        }
        while kept.len() > 1 && !hits(&apply_ops(&current, &kept), cur, calls).await {
            kept.truncate(kept.len() / 2);
        }
        current = apply_ops(&current, &kept);
        if let Some(t) = build(&current) {
            progress(&t);
        }
        // interactive progress only: `minimize-one` runs with stderr null
        eprintln!(
            "  minimize: {} checks, {} bytes",
            calls,
            build(&current).map_or(0, |t| t.len())
        );
    }
    current
}

/// The file-section shrink candidates for one round, most aggressive
/// first: no sections, each module's section pair dropped, each
/// interface dropped alone.
fn file_reductions(files: &[(String, String)]) -> Vec<Vec<(String, String)>> {
    let mut out = Vec::new();
    out.push(Vec::new());
    let stems: Vec<&str> =
        files.iter().filter_map(|(n, _)| n.strip_suffix(".gx")).collect();
    for stem in &stems {
        if stems.len() > 1 {
            out.push(
                files
                    .iter()
                    .filter(|(n, _)| {
                        n != &format!("{stem}.gx") && n != &format!("{stem}.gxi")
                    })
                    .cloned()
                    .collect(),
            );
        }
        let no_intf: Vec<_> =
            files.iter().filter(|(n, _)| n != &format!("{stem}.gxi")).cloned().collect();
        if no_intf.len() != files.len() {
            out.push(no_intf);
        }
    }
    out
}

/// The schedule-shrink candidates for one greedy round, most
/// aggressive first. Caps are never touched.
fn schedule_reductions(s: &schedule::Schedule) -> Vec<schedule::Schedule> {
    let mut out = Vec::new();
    if !s.epochs.is_empty() {
        // the whole header disappears if the body alone reproduces
        out.push(schedule::Schedule::default());
        let mut t = s.clone();
        t.epochs.pop();
        out.push(t);
        if s.epochs.len() > 1 {
            for i in 0..s.epochs.len() - 1 {
                let mut t = s.clone();
                t.epochs.remove(i);
                out.push(t);
            }
        }
        for (i, ep) in s.epochs.iter().enumerate() {
            if ep.len() > 1 {
                for j in 0..ep.len() {
                    let mut t = s.clone();
                    t.epochs[i].remove(j);
                    out.push(t);
                }
            }
        }
        for (i, ep) in s.epochs.iter().enumerate() {
            for (j, (_, v)) in ep.iter().enumerate() {
                let simpler: &[schedule::Lit] = match v {
                    schedule::Lit::I64(_) => {
                        &[schedule::Lit::I64(0), schedule::Lit::I64(1)]
                    }
                    schedule::Lit::F64(_) => {
                        &[schedule::Lit::F64(0.0), schedule::Lit::F64(1.0)]
                    }
                    schedule::Lit::Bool(_) => &[schedule::Lit::Bool(false)],
                };
                for sv in simpler {
                    if sv != v {
                        let mut t = s.clone();
                        t.epochs[i][j].1 = *sv;
                        out.push(t);
                    }
                }
            }
        }
    }
    out
}

/// Verdict of one acceptance check (`--check` semantics: compile +
/// typecheck + analyze, never execute).
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum TmVerdict {
    Accept,
    Reject(String),
    /// A let-extract mutant refused that checks once the hoisted lambda's
    /// unannotated parameters carry the types its call gave them: the `let`
    /// decides them from the body alone, where the call pushed its
    /// arguments' types first. Expected, never a flip.
    AcceptTyped,
    /// The check didn't finish inside its budget: a measurement failure,
    /// never a flip ([`TmReport::hang`] is the confirmed one).
    Hung,
}

/// One subject's typemorph report: the base verdict, each probe's
/// verdict (probes run only when the base accepts), and the count of
/// candidates the printer failed to round-trip.
pub struct TmReport {
    pub base: TmVerdict,
    pub probes: Vec<Probed<TmVerdict>>,
    pub noparse: usize,
    /// Each must-reject mutant (`mustreject`) and its finding, `None`
    /// when it was refused where its rule says.
    pub rejects: Vec<Probed<Option<String>>>,
    /// The check that hung, when it hung again at the slow budget on a
    /// runtime of its own: the typechecker must stay instant.
    pub hang: Option<Probed<()>>,
}

/// One mutant of a subject and what checking it said.
#[derive(Debug)]
pub struct Probed<V> {
    pub id: String,
    pub mutant: String,
    pub verdict: V,
}

impl TmReport {
    /// The line protocol the `typemorph-one` child writes to its
    /// verdict file.
    pub fn render(&self) -> String {
        use std::fmt::Write;
        let mut s = String::new();
        match &self.base {
            TmVerdict::Accept | TmVerdict::AcceptTyped => s.push_str("BASE accept\n"),
            TmVerdict::Reject(e) => {
                let _ = writeln!(s, "BASE reject {e}");
            }
            TmVerdict::Hung => s.push_str("BASE hung\n"),
        }
        let _ = writeln!(s, "NOPARSE {}", self.noparse);
        let mut flip = |id: &str, head: &str, mutant: &str| {
            let _ = writeln!(s, "FLIP {id} {head}");
            let _ = writeln!(s, "MUTANT {}", escape_line(mutant));
        };
        for p in &self.probes {
            if let TmVerdict::Reject(e) = &p.verdict {
                flip(&p.id, e, &p.mutant);
            }
        }
        for p in &self.rejects {
            if let Some(head) = &p.verdict {
                flip(&p.id, head, &p.mutant);
            }
        }
        if let Some(p) = &self.hang {
            flip(&p.id, "HUNG: the check outlived the slow budget", &p.mutant);
        }
        for p in &self.probes {
            match p.verdict {
                TmVerdict::Accept => {
                    let _ = writeln!(s, "PROBE {} accept", p.id);
                }
                TmVerdict::AcceptTyped => {
                    let _ = writeln!(s, "PROBE {} accept-typed", p.id);
                }
                TmVerdict::Hung => {
                    let _ = writeln!(s, "PROBE {} hung", p.id);
                }
                TmVerdict::Reject(_) => (),
            }
        }
        for p in self.rejects.iter().filter(|p| p.verdict.is_none()) {
            let _ = writeln!(s, "REJECT {} ok", p.id);
        }
        s
    }

    /// The probes that, either way, came back a finding.
    pub fn flipped(&self) -> impl Iterator<Item = &str> {
        let probes =
            self.probes.iter().filter(|p| matches!(p.verdict, TmVerdict::Reject(_)));
        let rejects = self.rejects.iter().filter(|p| p.verdict.is_some());
        probes
            .map(|p| p.id.as_str())
            .chain(rejects.map(|p| p.id.as_str()))
            .chain(self.hang.iter().map(|p| p.id.as_str()))
    }
}

/// The normalized head of a rejection: the innermost cause with digit
/// runs collapsed, so positions and fresh-counter ids don't split
/// dedup buckets.
fn tm_error_head(e: &str) -> String {
    let line = e.lines().rev().find(|l| !l.trim().is_empty()).unwrap_or("").trim();
    let mut out = String::new();
    let mut in_digits = false;
    for c in line.chars() {
        if c.is_ascii_digit() {
            if !in_digits {
                out.push('N');
                in_digits = true;
            }
        } else {
            in_digits = false;
            out.push(c);
        }
    }
    out
}

/// Candidates per transform kind a subject's typemorph probes draw.
pub const TM_CAP: usize = 3;

/// The most checks one typemorph subject runs: its base, every
/// transform kind's probes, the typed base for a refused let-extract and
/// that probe again with its parameters typed, the typed base for the
/// must-reject families, and every family's.
pub fn tm_checks(cap: usize) -> u32 {
    let kinds = typemorph::TmKind::ALL.len() + mustreject::Family::ALL.len();
    (3 + (kinds + 1) * cap) as u32
}

/// One check of a subject's full text.
enum TmCheck {
    /// The text is not a subject.
    Unparsed(String),
    /// The check outlived its budget; the runtime is still busy with it.
    Hung,
    /// The check's answer.
    Done(anyhow::Result<graphix_compiler::rt::CheckResult>),
}

/// Check `full` on `ctx`, recording its types when `types`.
async fn tm_check(
    ctx: &TestCtx,
    full: &str,
    types: bool,
    per_check: Duration,
) -> TmCheck {
    let subj = match Subject::parse(full, "test") {
        Ok(s) => s,
        Err(e) => return TmCheck::Unparsed(e),
    };
    let resolver = VfsResolver::new(subj.table.clone());
    let text = graphix_compiler::expr::Load::Text(ArcStr::from(subj.compile_text()));
    let resolvers = vec![resolver.into()];
    let r = match types {
        true => {
            tokio::time::timeout(
                per_check,
                ctx.rt.check_with_types(text, resolvers, None),
            )
            .await
        }
        false => {
            let fut = ctx.rt.check_with_resolvers(text, resolvers, None);
            tokio::time::timeout(per_check, fut).await
        }
    };
    match r {
        Ok(r) => TmCheck::Done(r),
        Err(_) => TmCheck::Hung,
    }
}

/// Run one subject's metamorphic probes, then its must-reject probes,
/// on one warmed runtime (`GXHandle::check_with_resolvers` never
/// executes and restores the env per call; a check never fuses). Probes
/// run only when the base accepts: accept→reject is the finding. A hung
/// check leaves the runtime busy, so nothing after it is measured.
pub async fn typemorph_subject(
    code: &str,
    per_check: Duration,
    cap: usize,
) -> Result<TmReport, String> {
    let mut rt = None;
    let res = typemorph_subject_with(&mut rt, code, per_check, cap).await;
    if let Some(ctx) = rt {
        let _ = tokio::time::timeout(Duration::from_secs(5), ctx.shutdown()).await;
    }
    res
}

async fn typemorph_subject_with(
    rt: &mut Option<TestCtx>,
    code: &str,
    per_check: Duration,
    cap: usize,
) -> Result<TmReport, String> {
    let (sched, body) = schedule::Schedule::parse(code)?;
    let (cspec, body) = callable::CallSpec::parse(&body)?;
    let (body, files) = files::split(&body)?;
    let compose = |body_text: &str| {
        let t = sched.render(&files::render(body_text, &files));
        match &cspec {
            Some(c) => c.render(&t),
            None => t,
        }
    };
    if rt.is_none() {
        *rt = Some(tm_runtime().await?);
    }
    let ctx = rt.as_ref().unwrap();
    let accept = |c: TmCheck| match c {
        TmCheck::Unparsed(e) => TmVerdict::Reject(tm_error_head(&e)),
        TmCheck::Hung => TmVerdict::Hung,
        TmCheck::Done(Ok(_)) => TmVerdict::Accept,
        TmCheck::Done(Err(e)) => TmVerdict::Reject(tm_error_head(&format!("{e:?}"))),
    };
    let checked = tm_check(ctx, &compose(body), true, per_check).await;
    let (base, checked) = match checked {
        TmCheck::Done(Ok(c)) => (TmVerdict::Accept, Some(c)),
        other => (accept(other), None),
    };
    // Keep `checked` alive while `types` is borrowed: its arena owns the cells.
    let types = checked
        .as_ref()
        .map(|c| mustreject::TypeMap::new(&c.ide.expr_types, &c.env, "test"));
    let (probes, noparse) = typemorph::probes_with_types(body, cap, types.as_ref());
    let mut results = Vec::new();
    let mut rejects = Vec::new();
    let mut hung = match base {
        TmVerdict::Hung => Some(("base".to_string(), body.to_string())),
        _ => None,
    };
    if let (TmVerdict::Accept, Some(types)) = (&base, types.as_ref()) {
        for p in &probes {
            let mut verdict =
                accept(tm_check(ctx, &compose(&p.body), false, per_check).await);
            if verdict == TmVerdict::Hung {
                hung = Some((p.id(), p.body.clone()));
            }
            if p.kind == typemorph::TmKind::LetExtract
                && let TmVerdict::Reject(_) = verdict
            {
                let typed = typemorph::extract_typed(body, p.site, |l| {
                    types.of(l).first().cloned()
                });
                if let Some(typed) = typed {
                    match tm_check(ctx, &compose(&typed), false, per_check).await {
                        TmCheck::Done(Ok(_)) => verdict = TmVerdict::AcceptTyped,
                        TmCheck::Hung => hung = Some((p.id(), typed)),
                        _ => (),
                    }
                }
            }
            results.push(Probed { id: p.id(), mutant: p.body.clone(), verdict });
            if hung.is_some() {
                break;
            }
        }
        if hung.is_none() {
            let modules: Vec<&str> =
                files.iter().filter_map(|(n, _)| n.strip_suffix(".gx")).collect();
            (rejects, hung) =
                must_reject(ctx, body, types, &modules, &compose, per_check, cap).await;
        }
    }
    if hung.is_some() {
        if let Some(old) = rt.take() {
            old.rt.abort();
            let _ = tokio::time::timeout(Duration::from_secs(5), old.shutdown()).await;
        }
    }
    let hang = match hung {
        None => None,
        Some((id, mutant)) => {
            let ctx = tm_runtime().await?;
            let full = compose(&mutant);
            let again = tm_check(&ctx, &full, false, slow_budget(per_check)).await;
            let hung = matches!(again, TmCheck::Hung);
            if hung {
                ctx.rt.abort();
            }
            let _ = tokio::time::timeout(Duration::from_secs(5), ctx.shutdown()).await;
            hung.then_some(Probed { id, mutant, verdict: () })
        }
    };
    Ok(TmReport { base, probes: results, noparse, rejects, hang })
}

/// A runtime for typemorph's checks, warmed by its registration image.
async fn tm_runtime() -> Result<TestCtx, String> {
    let (tx, _rx) = mpsc::channel(64);
    let sink = graphix_package_core::PrintSink::default();
    let registration = registration_image_source().await;
    TestCtx::start(
        config(tx, REGISTER, vec![], move |ctx| {
            ctx.libstate.set(sink);
        })
        .map_err(|e| format!("runtime init failed: {e:?}"))?
        .flags(Mode::Interp.flags())
        .registration(registration),
    )
    .await
    .map_err(|e| format!("runtime init failed: {e:?}"))
}

/// The must-reject half of a subject (`mustreject`): the base checked
/// again with its types, and each mutant its families build. A mutant
/// accepted is a `LEAK`; one refused away from the mutation and its rigid
/// consumer is `MISPLACED`. A mutant whose check hangs ends the families,
/// and comes back (its id and text) beside what they found before it.
async fn must_reject(
    ctx: &TestCtx,
    body: &str,
    types: &mustreject::TypeMap,
    modules: &[&str],
    compose: &impl Fn(&str) -> String,
    per_check: Duration,
    cap: usize,
) -> (Vec<Probed<Option<String>>>, Option<(String, String)>) {
    use graphix_compiler::expr::{ErrorSite, ParserContext};
    let mut out = Vec::new();
    for p in mustreject::probes(body, types, modules, cap) {
        let verdict = match tm_check(ctx, &compose(&p.body), false, per_check).await {
            TmCheck::Unparsed(_) => continue,
            TmCheck::Hung => return (out, Some((p.id(), p.body))),
            TmCheck::Done(Ok(_)) => Some(format!("LEAK: accepted at {}", p.reached)),
            TmCheck::Done(Err(e)) => {
                // an expression's, or a place alone where the refusal was
                // found with no use at hand
                let site = match e.downcast_ref::<ErrorSite>().map(|s| s.expr()) {
                    Some(x) => Some((&x.ori, x.pos)),
                    None => e.downcast_ref::<ParserContext>().map(|p| (&p.ori, p.pos)),
                };
                // a refusal found while a right site is checked is the
                // mutation's, wherever a cell it reaches places it
                let right = site.is_some_and(|(ori, pos)| {
                    mustreject::in_module(ori, "test")
                        && p.right_site(mustreject::to_body(pos))
                }) || mustreject::passed(&e, "test")
                    .into_iter()
                    .any(|pos| p.right_site(mustreject::to_body(pos)));
                let head = tm_error_head(&format!("{e:?}"));
                // triage: where the refusal was placed
                let head = match std::env::var_os("GRAPHIX_TM_SITES") {
                    None => head,
                    Some(_) => {
                        let at = e.downcast_ref::<ErrorSite>().map(|s| {
                            let x = s.expr();
                            let text: String = x.to_string().chars().take(140).collect();
                            format!("{} `{text}`", x.pos)
                        });
                        let passed: Vec<String> = mustreject::passed(&e, "test")
                            .into_iter()
                            .map(|pos| mustreject::to_body(pos).to_string())
                            .collect();
                        format!(
                            "{head} @ {} passed {passed:?} reached {}",
                            at.unwrap_or_default(),
                            p.reached
                        )
                    }
                };
                match right {
                    true if p.family.refuses_with(&head) => None,
                    true => Some(format!("WRONG REFUSAL: {head}")),
                    false => Some(format!("MISPLACED: {head}")),
                }
            }
        };
        out.push(Probed { id: p.id(), mutant: p.body, verdict });
    }
    (out, None)
}

/// Run the `typemorph-one` child on one subject: its verdict-file text,
/// and the CPU it burned.
pub async fn typemorph_child(
    prog: &str,
    per_check: Duration,
) -> (Result<String, String>, Duration) {
    // every check the subject may run, a hang's confirmation, one warmed
    // init, plus slack
    let deadline =
        per_check * tm_checks(TM_CAP) + slow_budget(per_check) + Duration::from_secs(60);
    let ms = per_check.as_millis().to_string();
    let c = run_child(
        "typemorph-one",
        &[&ms],
        &[],
        prog,
        StderrCapture::None,
        Deadline::Fixed(deadline),
    )
    .await;
    let r = match (c.status, c.verdict) {
        (None, _) => Err("child deadline".to_string()),
        (_, Some(v)) => tm_report(v),
        (Some(s), None) => Err(format!("no verdict ({s})")),
    };
    (r, c.cpu)
}

/// A `typemorph-one` verdict file: its report, or the `HARNESS` error of a
/// subject the child could not run.
fn tm_report(v: String) -> Result<String, String> {
    match v.strip_prefix("HARNESS ") {
        Some(e) => Err(e.trim_end().to_string()),
        None => Ok(v),
    }
}

/// A flip a verdict file reports: the probe, the normalized rejection
/// head (or `LEAK`/`MISPLACED`), and the mutant's source.
struct Flip {
    id: String,
    head: String,
    mutant: Option<String>,
}

impl Flip {
    fn harness(id: &str, head: String) -> Self {
        Flip { id: id.to_string(), head, mutant: None }
    }
}

/// `s` on one line: `\\` and `\n` escaped; `unescape_line` inverts it.
fn escape_line(s: &str) -> String {
    s.replace('\\', "\\\\").replace('\n', "\\n")
}

fn unescape_line(l: &str) -> String {
    let mut out = String::with_capacity(l.len());
    let mut chars = l.chars();
    while let Some(c) = chars.next() {
        if c != '\\' {
            out.push(c);
            continue;
        }
        match chars.next() {
            Some('n') => out.push('\n'),
            Some(c) => out.push(c),
            None => out.push('\\'),
        }
    }
    out
}

fn tm_flips(report: &str) -> Vec<Flip> {
    let mut out: Vec<Flip> = Vec::new();
    for l in report.lines() {
        if let Some((id, head)) = l.strip_prefix("FLIP ").and_then(|l| l.split_once(' '))
        {
            out.push(Flip { id: id.to_string(), head: head.to_string(), mutant: None });
        } else if let Some(m) = l.strip_prefix("MUTANT ")
            && let Some(f) = out.last_mut()
        {
            f.mutant = Some(unescape_line(m));
        }
    }
    out
}

/// One child per program; a subject reporting flips is confirmed by a
/// second fresh child (transforms are deterministic, so the same probe
/// id must flip again). An unconfirmed flip is reported as its own class.
pub async fn typemorph_scan(
    programs: Vec<(String, String)>,
    per_check: Duration,
) -> Vec<(String, String)> {
    let mut out = Vec::new();
    let mut noparse_total = 0usize;
    let mut per_kind: BTreeMap<CompactString, [usize; 3]> = BTreeMap::new();
    let job = |i: usize| {
        let prog = programs[i].1.clone();
        async move {
            let r = typemorph_child(&prog, per_check).await.0;
            let confirm = match &r {
                Ok(rep) if !tm_flips(rep).is_empty() => {
                    Some(typemorph_child(&prog, per_check).await.0)
                }
                _ => None,
            };
            (r, confirm)
        }
    };
    windowed(programs.len(), (parallelism() / 2).max(1), job, |i, res| {
        let name = &programs[i].0;
        let (rep, confirm) = match res {
            Err(e) => return out.push((name.clone(), format!("harness: {e}"))),
            Ok((Err(e), _)) => return out.push((name.clone(), format!("harness: {e}"))),
            Ok((Ok(rep), confirm)) => (rep, confirm),
        };
        noparse_total += rep
            .lines()
            .find_map(|l| l.strip_prefix("NOPARSE "))
            .and_then(|n| n.parse::<usize>().ok())
            .unwrap_or(0);
        for l in rep.lines() {
            let (flip, rest) = match l.split_once(' ') {
                Some(("FLIP", r)) => (true, r),
                Some(("PROBE" | "REJECT", r)) => (false, r),
                _ => continue,
            };
            let kind = rest.split(['#', ' ']).next().unwrap_or(rest);
            let n = per_kind.entry(kind.into()).or_default();
            n[0] += 1;
            n[1] += flip as usize;
            n[2] += l.ends_with(" accept-typed") as usize;
        }
        let rep2 = match confirm {
            None => return,
            Some(Err(e)) => {
                return out.push((name.clone(), format!("harness (confirm): {e}")));
            }
            Some(Ok(rep2)) => rep2,
        };
        let again: std::collections::HashSet<String> =
            tm_flips(&rep2).into_iter().map(|f| f.id).collect();
        for Flip { id, head, mutant } in tm_flips(&rep) {
            let line = if again.contains(&id) {
                let mutant = escape_line(&mutant.unwrap_or_default());
                format!("{id}: {head}\n    mutant: {mutant}")
            } else {
                format!("{id}: UNCONFIRMED (fresh-process flap)")
            };
            out.push((name.clone(), line));
        }
    })
    .await;
    if noparse_total > 0 {
        eprintln!("typemorph: {noparse_total} candidates failed print->parse round trip");
    }
    eprint!("typemorph: probes/flips per transform:");
    for (k, [n, f, typed]) in &per_kind {
        match typed {
            0 => eprint!(" {k} {n}/{f}"),
            t => eprint!(" {k} {n}/{f} ({t} accept-typed)"),
        }
    }
    eprintln!();
    out
}

/// The regression pins being checked now, so a panic that aborts the
/// process can say which pins it may be.
static PINS_IN_FLIGHT: std::sync::Mutex<BTreeMap<&'static str, usize>> =
    std::sync::Mutex::new(BTreeMap::new());

/// The regression pins being checked now.
pub fn pins_in_flight() -> Vec<&'static str> {
    PINS_IN_FLIGHT.lock().map(|m| m.keys().copied().collect()).unwrap_or_default()
}

/// A pin in [`pins_in_flight`] while this lives.
struct InFlight(&'static str);

impl InFlight {
    fn enter(pin: &'static str) -> Self {
        if let Ok(mut m) = PINS_IN_FLIGHT.lock() {
            *m.entry(pin).or_default() += 1;
        }
        InFlight(pin)
    }
}

impl Drop for InFlight {
    fn drop(&mut self) {
        if let Ok(mut m) = PINS_IN_FLIGHT.lock()
            && let Some(n) = m.get_mut(self.0)
        {
            *n -= 1;
            if *n == 0 {
                m.remove(self.0);
            }
        }
    }
}

/// What `regress` concluded: the pins that now diverge, and every pin's
/// verdict for the outcome manifest.
pub struct Regression {
    pub regressions: Vec<(String, Divergence)>,
    pub verdicts: Vec<(String, Recorded)>,
}

/// Run the embedded regression corpus (every finding under `findings/`)
/// through the oracle, in parallel. An agreement a loaded run cannot vouch
/// for (both contained or both rejected, unless the outcome manifest
/// records that class for the pin, or unsure) is retried alone at 4x,
/// where a still-quiet pin passes on its own character. `bless` retries
/// every one of them, so the verdicts it records are the unloaded ones.
pub async fn run_regression(timeout: Duration, bless: bool) -> Regression {
    let entries = corpus::REGRESSION_CORPUS;
    let recorded = manifest_rows::<Recorded>(OUTCOME_MANIFEST);
    let mut regressions = Vec::new();
    let mut verdicts: Vec<Option<Recorded>> = vec![None; entries.len()];
    let mut suspect: Vec<usize> = Vec::new();
    let job = |i: usize| async move {
        let _pin = InFlight::enter(entries[i].0);
        check_outcome(entries[i].1, timeout).await
    };
    windowed(entries.len(), regress_parallelism(), job, |i, res| {
        let (d, r) = match res {
            Ok(CheckOutcome::Agree(r)) => (None, r),
            Ok(CheckOutcome::Diverge(d)) => {
                (Some(d), Recorded { verdict: Verdict::Unsure, why: None })
            }
            Ok(CheckOutcome::Harness(e)) => {
                panic!("regress {}: harness failure: {e}", entries[i].0)
            }
            Err(e) => panic!("regress {}: {e}", entries[i].0),
        };
        let trusted = match r.verdict {
            Verdict::Ran | Verdict::Excluded => true,
            Verdict::Contained | Verdict::Rejected => {
                !bless && recorded.get(entries[i].0) == Some(&r)
            }
            Verdict::Unsure => false,
        };
        match d {
            Some(d) => regressions.push((entries[i].0.to_string(), d)),
            None if trusted => verdicts[i] = Some(r),
            None => suspect.push(i),
        }
    })
    .await;
    if !suspect.is_empty() {
        eprintln!(
            "regress: retrying {} untrusted agreement(s) sequentially at full budget",
            suspect.len()
        );
        for i in suspect {
            match check_outcome(entries[i].1, timeout * 4).await {
                CheckOutcome::Diverge(d) => {
                    regressions.push((entries[i].0.to_string(), d))
                }
                CheckOutcome::Agree(r) => verdicts[i] = Some(r),
                CheckOutcome::Harness(e) => {
                    panic!("regress {}: harness failure: {e}", entries[i].0)
                }
            }
        }
    }
    for (i, r) in verdicts.iter_mut().enumerate() {
        let Some(rec) = r else { continue };
        let d = match unparsed(entries[i].1, rec, timeout * 4).await {
            Some(d) => Some(d),
            None => misdeclared(entries[i].1, rec.verdict, timeout * 4).await,
        };
        if let Some(d) = d {
            regressions.push((entries[i].0.to_string(), d));
            *r = None;
        }
    }
    let verdicts = entries
        .iter()
        .zip(verdicts)
        .filter_map(|((name, _), v)| v.map(|v| (name.to_string(), v)))
        .collect();
    Regression { regressions, verdicts }
}

/// A pin both engines refuse because it does not parse: it pins nothing,
/// whatever it was refused for once.
async fn unparsed(prog: &str, rec: &Recorded, timeout: Duration) -> Option<Divergence> {
    let Recorded { verdict: Verdict::Rejected, .. } = rec else { return None };
    let e =
        check_only(prog, timeout).await.err().filter(|e| e.contains("Parse error"))?;
    let o = Outcome::CompileErr(e);
    Some(Divergence {
        code: prog.to_string(),
        reference: o.clone(),
        tested: o,
        tier: oracle_tier(prog),
        pair: Pair::Unparsed,
    })
}

/// The checked-in outcome manifest: one `verdict<TAB>name` line per
/// corpus program, written by `regress --bless` (then rebuild to embed).
pub static OUTCOME_MANIFEST: &str =
    include_str!(concat!(env!("CARGO_MANIFEST_DIR"), "/outcome.manifest"));

/// The rows of a `value<TAB>name` manifest, the name the last field.
fn manifest_rows<V: FromStr>(manifest: &str) -> BTreeMap<&str, V> {
    manifest
        .lines()
        .filter_map(|l| l.rsplit_once('\t'))
        .filter_map(|(v, n)| v.parse().ok().map(|v| (n, v)))
        .collect()
}

/// What one run measured for a pin.
pub enum Measured<'a, V> {
    Value(&'a V),
    /// The measurement failed, with this reason.
    Unreadable(&'a str),
    /// Reported elsewhere (a regression): no line here, and its row is
    /// not stale.
    Elsewhere,
}

/// `live` against a `value<TAB>name` manifest, one line per
/// disagreement: in live order, then the rows whose pin is gone.
/// `changed` words a recorded value the live one disagrees with.
fn manifest_diff<'a, V: FromStr + fmt::Display + 'a>(
    manifest: &str,
    live: impl IntoIterator<Item = (&'a str, Measured<'a, V>)>,
    changed: impl Fn(&str, &V, &V) -> Option<String>,
) -> Vec<String> {
    let mut recorded = manifest_rows::<V>(manifest);
    let mut out = Vec::new();
    for (n, m) in live {
        let rec = recorded.remove(n);
        match (m, rec) {
            (Measured::Elsewhere, _) => (),
            (Measured::Unreadable(e), _) => {
                let last = e.lines().rev().find(|l| !l.trim().is_empty()).unwrap_or(e);
                out.push(format!("unreadable: {n}: {last}"));
            }
            (Measured::Value(v), Some(r)) => out.extend(changed(n, &r, v)),
            (Measured::Value(v), None) => {
                out.push(format!("unrecorded: {n} ({v}) — bless to record"))
            }
        }
    }
    for (n, r) in recorded {
        out.push(format!("stale manifest row: {n} ({r}) — bless to drop"));
    }
    out
}

/// The live verdicts against the manifest. A recorded `unsure` row
/// compares equal to anything; a confident recorded verdict that went
/// `unsure` (after `run_regression`'s alone retry) is a mismatch.
pub fn outcome_mismatches(manifest: &str, r: &Regression) -> Vec<String> {
    let live = r.verdicts.iter().map(|(n, v)| (n.as_str(), Measured::Value(v)));
    let regressed = r.regressions.iter().map(|(n, _)| (n.as_str(), Measured::Elsewhere));
    manifest_diff(manifest, live.chain(regressed), |n, r: &Recorded, v| {
        (r.verdict != Verdict::Unsure && r != v)
            .then(|| format!("changed outcome: {n}: {r} -> {v}"))
    })
}

/// The marker a corpus pin carries when both engines are meant to
/// reject it (a typechecker refusal pinned as a refusal).
pub const EXPECT_REJECT: &str = "// expect: reject";

/// A pin whose verdict contradicts its `// expect: reject` marker: both
/// engines reject a pin without it, or do not both reject one with it. A rejection
/// agrees with itself, so the marker is what tells the two apart.
async fn misdeclared(
    prog: &str,
    verdict: Verdict,
    timeout: Duration,
) -> Option<Divergence> {
    let marked = prog.lines().any(|l| l.trim() == EXPECT_REJECT);
    let pair = match (marked, verdict) {
        (false, Verdict::Rejected) => Pair::Rejected,
        (true, v) if v != Verdict::Rejected => Pair::Accepted,
        _ => return None,
    };
    let outcome = run_program(prog, Mode::Interp, timeout).await;
    let rejected = matches!(outcome, Outcome::CompileErr(_) | Outcome::RuntimeErr(_));
    if rejected != (pair == Pair::Rejected) {
        return None;
    }
    Some(Divergence {
        code: prog.to_string(),
        reference: outcome.clone(),
        tested: outcome,
        tier: oracle_tier(prog),
        pair,
    })
}

/// Number of programs in the embedded regression corpus.
pub fn regression_corpus_len() -> usize {
    corpus::REGRESSION_CORPUS.len()
}

/// The checked-in fusion-coverage manifest: one `count<TAB>name` line
/// per corpus program, `count` its fused regions. `regress` diffs live
/// counts against it so a silent de-fusion regression fails loud;
/// `fusecheck --bless` rewrites the file (then rebuild to embed).
pub static FUSECHECK_MANIFEST: &str =
    include_str!(concat!(env!("CARGO_MANIFEST_DIR"), "/fusecheck.manifest"));

/// Fused-region count per corpus program, in corpus order. Jit mode,
/// compile only, so the count cannot depend on run-time pacing. A count
/// that could not be measured is `Err` and must be treated as a gate
/// failure, never as 0.
pub async fn run_fusecheck(timeout: Duration) -> Vec<(String, Result<u64, String>)> {
    let entries = corpus::REGRESSION_CORPUS;
    let mut counts: Vec<Result<u64, String>> =
        vec![Err("never measured".to_string()); entries.len()];
    let job = |i: usize| async move {
        match compile_with_stats(entries[i].1, Mode::Jit, timeout).await {
            CompileOutcome::Compiled(s) | CompileOutcome::Rejected(_, s) => {
                Ok(s.fused as u64)
            }
            CompileOutcome::Failed(e) => Err(e),
        }
    };
    windowed(entries.len(), regress_parallelism(), job, |i, r| {
        counts[i] = r.and_then(|r| r)
    })
    .await;
    entries.iter().zip(counts).map(|((name, _), c)| (name.to_string(), c)).collect()
}

/// Every way the live counts disagree with the `manifest`, one line
/// each: an unreadable count, a program that lost or gained fusion, one
/// the manifest does not record, or a row whose program is gone. Empty
/// means the manifest holds.
pub fn fusecheck_mismatches(
    manifest: &str,
    counts: &[(String, Result<u64, String>)],
) -> Vec<String> {
    use std::cmp::Ordering;
    let live = counts.iter().map(|(n, c)| {
        let m = match c {
            Ok(c) => Measured::Value(c),
            Err(e) => Measured::Unreadable(e.as_str()),
        };
        (n.as_str(), m)
    });
    manifest_diff(manifest, live, |n, r: &u64, c| match r.cmp(c) {
        Ordering::Equal => None,
        Ordering::Greater => Some(format!("LOST fusion: {n}: {r} -> {c}")),
        Ordering::Less => Some(format!("changed fusion: {n}: {r} -> {c}")),
    })
}

/// The oracle-soundness gate: same program, same mode, twice → identical
/// traces, over every corpus seed plus `iters` generated programs.
/// Returns the programs whose traces disagreed with themselves, tagged
/// with the mode that flaked. Must be empty.
pub async fn selfcheck(
    iters: usize,
    seed: u64,
    timeout: Duration,
) -> Vec<(String, &'static str)> {
    // Subjects are everything with a sound comparison at some tier;
    // tier-Excluded programs are non-subjects. The 100% bar also
    // polices the tier list: a missing marker shows up as a flake.
    let deterministic = |p: &str| oracle_tier(p) != OracleTier::Excluded;
    let mut rng = mutate::Rng::new(seed);
    let mut progs: Vec<String> = corpus::all_seeds()
        .iter()
        .filter(|s| deterministic(s))
        .map(|s| s.to_string())
        .collect();
    // half single-burst, half scheduled reactive: the injection driver
    // is part of the oracle
    for i in 0..iters {
        if i % 2 == 0 {
            progs.push(generate::gen_program(&mut rng));
        } else {
            progs.push(generate::reactive::gen_reactive_program(&mut rng));
        }
    }
    let mut flaky = Vec::new();
    let mut done = 0usize;
    let mut inconclusive = 0usize;
    let job = |i: usize| {
        let prog = progs[i].clone();
        async move { selfcheck_isolated(&prog, timeout).await }
    };
    windowed(progs.len(), parallelism(), job, |i, res| {
        let modes = res.unwrap_or_else(|e| {
            eprintln!("selfcheck worker panicked: {e}");
            vec!["panicked"]
        });
        // budget-limited subjects are counted, never failed on
        for mode in modes {
            if mode == "inconclusive" {
                inconclusive += 1;
            } else {
                // streamed as they land: a killed run must not take the list
                eprintln!("FLAKY under {mode}: {}", progs[i].replace('\n', "\\n"));
                flaky.push((progs[i].clone(), mode));
            }
        }
        done += 1;
        if done % 200 == 0 {
            eprintln!(
                "  …{done}/{} selfchecked, {} flaky, {inconclusive} inconclusive",
                progs.len(),
                flaky.len()
            );
        }
    })
    .await;
    if inconclusive > 0 {
        eprintln!(
            "selfcheck: {inconclusive}/{} subject(s) inconclusive — timed out at 4x \
             the budget on the confirm pair, so determinism was not measured for them",
            progs.len()
        );
    }
    flaky
}

/// What a fuzz campaign found.
#[derive(Debug, Default, Clone)]
pub struct FuzzStats {
    /// Mutants that were generated and run through the oracle.
    pub run: usize,
    /// Of those, the ones both builds refused: what a generator template
    /// that turned ill-typed wastes.
    pub refused: usize,
    /// Confirmed divergences (including duplicates of already-saved bugs).
    pub divergences: usize,
    /// Mutants that KILLED their (isolated) evaluator process — signal
    /// death, abort, or a wedged child (including duplicates).
    pub crashes: usize,
    /// Ring admissions: agreeing, both-modes-ran mutants whose AST shape
    /// was novel this campaign (0 in generate lanes).
    pub novel: usize,
}

/// A persistent, deduplicated divergence corpus on disk. Loaded once at
/// startup, then grown live: each new divergence is minimized, deduped
/// by its minimized text and written to its own `.gx` immediately.
/// Thread-safe.
pub struct Corpus {
    dir: std::path::PathBuf,
    seen: std::sync::Mutex<std::collections::HashSet<String>>,
    /// Findings claimed per [`Finding::key`], this campaign's and those on
    /// disk.
    keys: std::sync::Mutex<AHashMap<String, usize>>,
    counter: std::sync::atomic::AtomicUsize,
}

const KEY_LINE: &str = "// key: ";

impl Corpus {
    /// Load every `*.gx` already in `dir`, keying the dedup set on each
    /// file's minimized program. Creates `dir` if absent.
    pub fn load(dir: &std::path::Path) -> Self {
        let _ = std::fs::create_dir_all(dir);
        let mut seen = std::collections::HashSet::new();
        let mut keys: AHashMap<String, usize> = AHashMap::new();
        let mut max_idx = 0usize;
        if let Ok(rd) = std::fs::read_dir(dir) {
            for ent in rd.flatten() {
                let path = ent.path();
                if path.extension().and_then(|e| e.to_str()) != Some("gx") {
                    continue;
                }
                let stem = path.file_stem().and_then(|s| s.to_str());
                let kind = stem.and_then(|s| {
                    s.strip_prefix("divergence_")
                        .map(|n| ("divergence", n))
                        .or_else(|| s.strip_prefix("crash_").map(|n| ("crash", n)))
                        .or_else(|| s.strip_prefix("typeflip_").map(|n| ("typeflip", n)))
                });
                if let Ok(body) = std::fs::read_to_string(&path) {
                    if let Some(k) = body.lines().find_map(|l| l.strip_prefix(KEY_LINE)) {
                        *keys.entry(unescape_line(k)).or_default() += 1;
                    }
                    let dedup = match kind.map(|(k, _)| k) {
                        Some("typeflip") => typeflip_class_of(&body),
                        Some("crash") => {
                            body.split_once("// mutant:\n").map(|(_, p)| crash_key(p))
                        }
                        Some("divergence") => extract_minimized(&body),
                        _ => extract_minimized(&body)
                            .or_else(|| typeflip_class_of(&body))
                            .or_else(|| {
                                body.split_once("// mutant:\n").map(|(_, p)| crash_key(p))
                            }),
                    };
                    if let Some(d) = dedup {
                        seen.insert(d);
                    }
                }
                if let Some(n) = kind.and_then(|(_, s)| s.parse::<usize>().ok()) {
                    max_idx = max_idx.max(n + 1);
                }
            }
        }
        Corpus {
            dir: dir.to_path_buf(),
            seen: std::sync::Mutex::new(seen),
            keys: std::sync::Mutex::new(keys),
            counter: std::sync::atomic::AtomicUsize::new(max_idx),
        }
    }

    /// Number of distinct findings in the corpus.
    pub fn len(&self) -> usize {
        self.seen.lock().unwrap().len()
    }

    pub fn is_empty(&self) -> bool {
        self.len() == 0
    }

    /// Claim a minimization for `key`: false once [`MINIMIZE_PER_KEY`]
    /// findings have it.
    pub fn claim(&self, key: &str) -> bool {
        let mut keys = self.keys.lock().unwrap();
        let n = keys.entry(key.to_string()).or_default();
        *n += 1;
        *n <= MINIMIZE_PER_KEY
    }

    /// Record a divergence if its minimized form is new. Returns `true`
    /// when newly written (caller prints it), `false` for a duplicate.
    /// The dedup key is the minimized text, so distinct root causes get
    /// distinct files while many raw mutants that reduce to the same
    /// canonical repro collapse to one.
    pub fn record(&self, f: &Finding, mutant: &str, minimized: &str) -> bool {
        let key = minimized.trim().to_string();
        {
            let mut seen = self.seen.lock().unwrap();
            if !seen.insert(key) {
                return false;
            }
        }
        let n = self.counter.fetch_add(1, std::sync::atomic::Ordering::Relaxed);
        // The mutant is comment data: its newlines are escaped so a
        // multi-line mutant cannot land a bare program line mid-header.
        // The outcome lines are clipped by render; the traces are
        // reproducible from the program text below.
        let (la, lb) = &f.labels;
        let body = format!(
            "// bisect: {}\n{KEY_LINE}{}\n// {la}: {}\n// {lb}: {}\n\
             // mutant: {}\n// minimized:\n{}\n",
            f.bisect,
            escape_line(&f.key),
            f.reference,
            f.tested,
            mutant.replace('\n', "\\n"),
            minimized,
        );
        // a write failure is a broken harness: die loudly
        if let Err(e) =
            std::fs::write(self.dir.join(format!("divergence_{n:06}.gx")), body)
        {
            eprintln!("FATAL fuzz harness: cannot write finding: {e}");
            std::process::exit(2);
        }
        true
    }

    /// Record a process-killing program under its claim key (its
    /// [`crash_claim`]), dedup'd by its minimized form when it has one,
    /// else by its normalized text. Crash findings must not be promoted to
    /// `findings/` until fixed: regress runs in-process.
    pub fn record_crash(
        &self,
        prog: &str,
        status: &str,
        claim: &str,
        minimized: Option<&str>,
    ) -> bool {
        let key = minimized.map_or_else(|| crash_key(prog), |m| m.trim().to_string());
        {
            let mut seen = self.seen.lock().unwrap();
            if !seen.insert(key) {
                return false;
            }
        }
        let n = self.counter.fetch_add(1, std::sync::atomic::Ordering::Relaxed);
        let program = match minimized {
            Some(m) => {
                format!("// mutant: {}\n// minimized:\n{m}", prog.replace('\n', "\\n"))
            }
            None => format!("// mutant:\n{prog}"),
        };
        let body = format!(
            "// CRASH: child {status}\n{KEY_LINE}{}\n\
             // do not promote to findings/ until fixed (regress runs in-process)\n\
             {program}\n",
            escape_line(claim),
        );
        if let Err(e) = std::fs::write(self.dir.join(format!("crash_{n:06}.gx")), body) {
            eprintln!("FATAL fuzz harness: cannot write finding: {e}");
            std::process::exit(2);
        }
        true
    }

    /// Record a confirmed acceptance flip if its class is new. The file
    /// is the subject under a comment header, so `graphix-fuzz typemorph
    /// <file>` reproduces it as it stands.
    pub fn record_typeflip(
        &self,
        prog: &str,
        id: &str,
        head: &str,
        mutant: Option<&str>,
    ) -> bool {
        let class = typeflip_class(id, head);
        {
            let mut seen = self.seen.lock().unwrap();
            if !seen.insert(class.clone()) {
                return false;
            }
        }
        let n = self.counter.fetch_add(1, std::sync::atomic::Ordering::Relaxed);
        let mutant = mutant
            .map(|m| format!("// mutant: {}\n", escape_line(m)))
            .unwrap_or_default();
        let body = format!(
            "// typeflip {id}: {head}\n{TYPEFLIP_CLASS}{class}\n{mutant}{prog}\n"
        );
        if let Err(e) = std::fs::write(self.dir.join(format!("typeflip_{n:06}.gx")), body)
        {
            eprintln!("FATAL fuzz harness: cannot write finding: {e}");
            std::process::exit(2);
        }
        true
    }
}

/// The typeflip dedup key: the transform kind (the probe id without its
/// site) and the normalized rejection head. Shared by `record_typeflip`
/// and `Corpus::load`.
fn typeflip_class(id: &str, head: &str) -> String {
    let kind = id.split_once('#').map_or(id, |(k, _)| k);
    format!("TYPEFLIP:{kind}: {head}")
}

const TYPEFLIP_CLASS: &str = "// class: ";

fn typeflip_class_of(body: &str) -> Option<String> {
    body.lines().find_map(|l| l.strip_prefix(TYPEFLIP_CLASS)).map(str::to_string)
}

/// Extract the minimized program (the text after the `// minimized:`
/// marker) from a recorded divergence file, trimmed — the dedup key.
fn extract_minimized(body: &str) -> Option<String> {
    body.split_once("// minimized:\n").map(|(_, m)| m.trim().to_string())
}

/// The crash-dedup key: the program with every digit run collapsed to
/// one `N`, so literal variants of one crash shape share a slot. Shared
/// by `record_crash` and `Corpus::load`.
fn crash_key(prog: &str) -> String {
    format!("CRASH:{}", collapse_numbers(prog.trim()))
}

/// `s` with every digit run collapsed to one `N`.
fn collapse_numbers(s: &str) -> String {
    let mut key = String::with_capacity(s.len());
    let mut in_digits = false;
    let mut chars = s.chars().peekable();
    while let Some(c) = chars.next() {
        if c.is_ascii_digit()
            || (c == '-' && chars.peek().is_some_and(|n| n.is_ascii_digit()))
        {
            // a leading `-` folds into the digit run; a `-` not followed
            // by a digit keys literally
            if !in_digits {
                key.push('N');
                in_digits = true;
            }
        } else {
            in_digits = false;
            key.push(c);
        }
    }
    key
}

/// Source-A campaign: mutate corpus seeds and run each mutant through the
/// oracle, recording new divergences into `corpus` as they're found.
/// Deterministic in `seed`. `iters = None` runs forever.
pub async fn fuzz(
    iters: Option<usize>,
    seed: u64,
    timeout: Duration,
    corpus: &std::sync::Arc<Corpus>,
) -> FuzzStats {
    one_source(SourceKind::Fuzz, iters, seed, timeout, corpus).await
}

/// A campaign of one source through [`run_aggregator`].
async fn one_source(
    kind: SourceKind,
    iters: Option<usize>,
    seed: u64,
    timeout: Duration,
    corpus: &std::sync::Arc<Corpus>,
) -> FuzzStats {
    let weights = SOURCE_KINDS.map(|k| if k == kind { 1.0 } else { 0.0 });
    let mut stats = run_aggregator(corpus, seed, iters, timeout, weights).await;
    let i = SOURCE_KINDS.iter().position(|k| *k == kind).expect("a source kind");
    stats.swap_remove(i).1
}

/// Run `job(i)` for every `i` in `0..count`, at most `par` at a time,
/// and hand each result to `on_result` as it lands. A job that panicked
/// arrives as `Err` with the panic.
pub async fn windowed<T, Fut>(
    count: usize,
    par: usize,
    mut job: impl FnMut(usize) -> Fut,
    mut on_result: impl FnMut(usize, Result<T, String>),
) where
    T: Send + 'static,
    Fut: future::Future<Output = T> + Send + 'static,
{
    let mut set = tokio::task::JoinSet::new();
    let mut index: AHashMap<tokio::task::Id, usize> = AHashMap::new();
    let mut next = 0usize;
    loop {
        while next < count && set.len() < par.max(1) {
            index.insert(set.spawn(job(next)).id(), next);
            next += 1;
        }
        let (id, r) = match set.join_next_with_id().await {
            None => break,
            Some(Ok((id, v))) => (id, Ok(v)),
            Some(Err(e)) => (e.id(), Err(e.to_string())),
        };
        on_result(index.remove(&id).expect("a spawned job's id"), r);
    }
}

/// Per-worker peak memory allowance for default pool sizing (~375 MB
/// average, ~575 MB peak in fleet runs).
const WORKER_MEM_BYTES: u64 = 575 << 20;

fn default_parallelism(ncpus: usize, mem_bytes: Option<u64>) -> usize {
    let by_cpu = ncpus.saturating_mul(8);
    let by_mem = (mem_bytes.unwrap_or(16 << 30) / WORKER_MEM_BYTES) as usize;
    by_cpu.min(by_mem).max(2)
}

/// How many checks to keep in flight. The oracle is mostly wait
/// (runtime spin-up, quiescence), so the cores are oversubscribed 8x,
/// bounded by memory against [`WORKER_MEM_BYTES`] per worker.
fn parallelism() -> usize {
    // `GRAPHIX_FUZZ_PAR` sets the checks in flight, so concurrent
    // campaigns can share a box
    if let Some(n) = std::env::var("GRAPHIX_FUZZ_PAR")
        .ok()
        .and_then(|s| s.parse::<usize>().ok())
        .filter(|n| *n > 0)
    {
        return n;
    }
    let ncpus = std::thread::available_parallelism().map(|n| n.get()).unwrap_or(2);
    default_parallelism(ncpus, total_memory_bytes())
}

/// Physical memory, best effort. `None` on an unreadable platform —
/// callers fall back conservatively.
fn total_memory_bytes() -> Option<u64> {
    #[cfg(target_os = "linux")]
    {
        let s = std::fs::read_to_string("/proc/meminfo").ok()?;
        let kb = s
            .lines()
            .find(|l| l.starts_with("MemTotal:"))?
            .split_whitespace()
            .nth(1)?
            .parse::<u64>()
            .ok()?;
        Some(kb * 1024)
    }
    #[cfg(target_os = "macos")]
    {
        let out = std::process::Command::new("sysctl")
            .args(["-n", "hw.memsize"])
            .output()
            .ok()?;
        String::from_utf8(out.stdout).ok()?.trim().parse::<u64>().ok()
    }
    #[cfg(not(any(target_os = "linux", target_os = "macos")))]
    {
        None
    }
}

/// [`parallelism`] bounded by memory and cores for the in-process regress
/// gate: each slot runs several runtimes concurrently in this process and
/// runaway pins grow toward the activation/stack budget, so cap at 3 GB per
/// slot against half of RAM and a quarter of cores.
fn regress_parallelism() -> usize {
    let mem = total_memory_bytes().unwrap_or(16 << 30);
    let ncpus = std::thread::available_parallelism().map_or(2, |n| n.get());
    let by_mem = (((mem / 2) / (3 << 30)) as usize).max(2);
    let by_cpu = (ncpus / 4).max(2);
    parallelism().min(by_mem).min(by_cpu)
}

/// Generate valid programs from scratch (type-directed) and run each
/// through the oracle. Deterministic in `seed`.
pub async fn generate_campaign(
    iters: Option<usize>,
    seed: u64,
    timeout: Duration,
    corpus: &std::sync::Arc<Corpus>,
    reactive: bool,
) -> FuzzStats {
    let kind = if reactive { SourceKind::Reactive } else { SourceKind::Generate };
    one_source(kind, iters, seed, timeout, corpus).await
}

/// What one pool slot concluded about a program.
enum PoolResult {
    Agree,
    Diverge(Finding),
    /// The isolated child died (signal / abort / hang). String = wait
    /// status + stderr tail.
    Crash(String),
    /// A runtime inside the child failed to start because the OS refused a
    /// thread or memory.
    Harness(String),
}

/// Path used to re-exec ourselves for child processes. On Linux
/// /proc/self/exe resolves to the running binary even after the file on
/// disk is replaced mid-campaign; `current_exe()` returns a "(deleted)"
/// path then and every spawn ENOENTs.
fn child_exe() -> std::path::PathBuf {
    #[cfg(target_os = "linux")]
    return std::path::PathBuf::from("/proc/self/exe");
    #[cfg(not(target_os = "linux"))]
    return std::env::current_exe().expect("current_exe");
}

/// Compile threads and evaluation workers per runtime: both campaign
/// children and in-process gates run many runtimes concurrently, so two
/// workers keep forks concurrent without oversubscribing cores or stacks.
const CHILD_EVAL_THREADS: usize = 2;

/// glibc arena cap for campaign children and in-process gates: glibc
/// reserves 64 MB per arena and retains dirty arenas across ephemeral
/// runtime threads.
const MALLOC_ARENA_CAP: i32 = 8;

/// Spawn a harness child. A spawn failure (fd or process exhaustion)
/// is a broken harness, not a program's doing: recording it would flood
/// the corpus at instant-fail speed, so the campaign dies.
fn spawn_child(cmd: &mut tokio::process::Command) -> tokio::process::Child {
    cmd.spawn().unwrap_or_else(|e| {
        eprintln!("FATAL fuzz harness: child spawn failed: {e}");
        std::process::exit(2)
    })
}

/// What a harness child left behind.
struct ChildRun {
    /// `None` when it outlived its deadline (and was killed) or was lost.
    status: Option<std::process::ExitStatus>,
    stderr: String,
    /// Its verdict file, if it wrote one.
    verdict: Option<String>,
    cpu: Duration,
}

/// How long a harness child may run.
enum Deadline {
    Fixed(Duration),
    /// As long as its verdict file keeps growing within the window.
    Stall(Duration),
}

const LOG_MARKERS_CAP: usize = 64 * 1024;
const LOG_HEAD_CAP: usize = 64 * 1024;
const LOG_TAIL_CAP: usize = 64 * 1024;
const LOG_MAX_LINE_BYTES: usize = 16 * 1024;
const CLIF_STDERR_CAP: usize = 16 * 1024 * 1024;
const RING_PROG_BYTES_CAP: usize = 64 * 1024;

#[derive(Clone, Copy)]
enum StderrCapture {
    None,
    /// Keep `RUN ` / `DONE ` markers plus bounded head and tail of other lines,
    /// draining the rest to EOF so a noisy child never blocks or bloats the parent.
    Log,
    /// Keep up to `CLIF_STDERR_CAP` bytes (CLIF dump for `detcheck-one`),
    /// draining any overflow to EOF.
    Clif,
}

#[derive(Default)]
struct BoundedLogStderr {
    markers: Vec<u8>,
    head: Vec<u8>,
    head_full: bool,
    tail: VecDeque<Vec<u8>>,
    tail_bytes: usize,
    line: Vec<u8>,
    mid_line: bool,
}

impl BoundedLogStderr {
    fn push_bytes(&mut self, mut bytes: &[u8]) {
        while !bytes.is_empty() {
            if let Some(nl) = bytes.iter().position(|&b| b == b'\n') {
                self.append_part(&bytes[..nl]);
                self.flush_line(true);
                bytes = &bytes[nl + 1..];
            } else {
                self.append_part(bytes);
                break;
            }
        }
    }

    fn append_part(&mut self, mut part: &[u8]) {
        while !part.is_empty() {
            let room = LOG_MAX_LINE_BYTES.saturating_sub(self.line.len());
            if room == 0 {
                self.flush_line(false);
                continue;
            }
            let take = part.len().min(room);
            self.line.extend_from_slice(&part[..take]);
            part = &part[take..];
        }
    }

    fn flush_line(&mut self, newline: bool) {
        if newline && self.line.ends_with(b"\r") {
            self.line.pop();
        }
        let is_marker = !self.mid_line
            && (self.line.starts_with(b"RUN ") || self.line.starts_with(b"DONE "));
        if is_marker {
            if self.markers.len() + self.line.len() + 1 <= LOG_MARKERS_CAP {
                self.markers.extend_from_slice(&self.line);
                self.markers.push(b'\n');
            }
        } else if !self.head_full && self.head.len() + self.line.len() + 1 <= LOG_HEAD_CAP
        {
            self.head.extend_from_slice(&self.line);
            self.head.push(b'\n');
        } else {
            self.head_full = true;
            let need = self.line.len() + 1;
            while self.tail_bytes + need > LOG_TAIL_CAP {
                let Some(old) = self.tail.pop_front() else { break };
                self.tail_bytes -= old.len() + 1;
            }
            if self.tail_bytes + need <= LOG_TAIL_CAP {
                self.tail_bytes += need;
                self.tail.push_back(std::mem::take(&mut self.line));
            }
        }
        self.line.clear();
        self.mid_line = !newline;
    }

    fn finish(mut self) -> String {
        if !self.line.is_empty() {
            self.flush_line(true);
        }
        let mut out =
            Vec::with_capacity(self.markers.len() + self.head.len() + self.tail_bytes);
        out.extend_from_slice(&self.markers);
        out.extend_from_slice(&self.head);
        for l in self.tail {
            out.extend_from_slice(&l);
            out.push(b'\n');
        }
        String::from_utf8_lossy(&out).into_owned()
    }
}

async fn read_bounded_stderr(
    mut e: tokio::process::ChildStderr,
    mode: StderrCapture,
) -> String {
    use tokio::io::AsyncReadExt;
    let mut chunk = [0u8; 8192];
    match mode {
        StderrCapture::None => String::new(),
        StderrCapture::Log => {
            let mut acc = BoundedLogStderr::default();
            while let Ok(n) = e.read(&mut chunk).await {
                if n == 0 {
                    break;
                }
                acc.push_bytes(&chunk[..n]);
            }
            acc.finish()
        }
        StderrCapture::Clif => {
            let mut out = Vec::new();
            while let Ok(n) = e.read(&mut chunk).await {
                if n == 0 {
                    break;
                }
                let room = CLIF_STDERR_CAP.saturating_sub(out.len());
                if room > 0 {
                    out.extend_from_slice(&chunk[..n.min(room)]);
                }
            }
            String::from_utf8_lossy(&out).into_owned()
        }
    }
}

/// Run `graphix-fuzz <sub> <verdict file> <args>` in a sandbox of its own
/// with `input` on its stdin. The verdict comes back in the file, never
/// the exit status, which a subject can set (`sys::exit`).
async fn run_child(
    sub: &str,
    args: &[&str],
    env: &[(&str, &str)],
    input: &str,
    stderr: StderrCapture,
    deadline: Deadline,
) -> ChildRun {
    use std::process::Stdio;
    use tokio::io::AsyncWriteExt;
    let mut cmd = child_command();
    let sandbox = sandbox(&mut cmd);
    let verdict = sandbox.path().join("verdict");
    let piped = !matches!(stderr, StderrCapture::None);
    cmd.arg(sub)
        .arg(&verdict)
        .args(args)
        .envs(env.iter().copied())
        .stdin(Stdio::piped())
        .stdout(Stdio::null())
        .stderr(if piped { Stdio::piped() } else { Stdio::null() })
        .kill_on_drop(true);
    let mut child = spawn_child(&mut cmd);
    if let Some(mut stdin) = child.stdin.take() {
        // a write error means the child died instantly; the wait sees it
        let _ = stdin.write_all(input.as_bytes()).await;
    }
    let reader =
        child.stderr.take().map(|e| tokio::spawn(read_bounded_stderr(e, stderr)));
    let status = match deadline {
        Deadline::Fixed(d) => match tokio::time::timeout(d, child.wait()).await {
            Ok(r) => r.ok(),
            Err(_) => {
                let _ = child.kill().await;
                None
            }
        },
        Deadline::Stall(window) => {
            let mut last = 0u64;
            loop {
                tokio::select! {
                    r = child.wait() => break r.ok(),
                    _ = tokio::time::sleep(window) => {
                        let len = std::fs::metadata(&verdict).map(|m| m.len()).unwrap_or(0);
                        if len == last {
                            let _ = child.kill().await;
                            break None;
                        }
                        last = len;
                    }
                }
            }
        }
    };
    // a grandchild may hold the pipe open past the child's exit
    let stderr = match reader {
        Some(mut r) => match tokio::time::timeout(Duration::from_secs(2), &mut r).await {
            Ok(Ok(s)) => s,
            _ => {
                r.abort();
                String::new()
            }
        },
        None => String::new(),
    };
    ChildRun {
        status,
        stderr,
        verdict: std::fs::read_to_string(&verdict).ok(),
        cpu: child_cpu(sandbox.path()),
    }
}

/// A child of this binary, its compile and evaluation threads capped
/// unless the caller set them.
fn child_command() -> tokio::process::Command {
    let mut cmd = tokio::process::Command::new(child_exe());
    // a select no arm matches is a hole in the check: a crash, a finding
    cmd.env("GRAPHIX_ABORT_ON_NO_MATCH", "1");
    if std::env::var_os("GRAPHIX_QUIET").is_none() {
        cmd.env("GRAPHIX_QUIET", "audit");
    }
    if std::env::var_os("GRAPHIX_EVAL_THREADS").is_none() {
        cmd.env("GRAPHIX_EVAL_THREADS", CHILD_EVAL_THREADS.to_string());
    }
    if let Some(o) = std::env::var_os("GRAPHIX_FUZZ_CHILD_ASAN_OPTIONS") {
        cmd.env("ASAN_OPTIONS", o);
    }
    if std::env::var_os("MALLOC_ARENA_MAX").is_none() {
        cmd.env("MALLOC_ARENA_MAX", MALLOC_ARENA_CAP.to_string());
    }
    cmd
}

/// CPU (user + system) this process has burned so far: the soak
/// scheduler's currency. A slot is not a core, and the CPU a slot draws
/// differs per source, so CPU shares are allocated on measured burn.
pub fn self_cpu() -> Duration {
    // SAFETY: zeroed is a valid rusage; getrusage cannot fail for RUSAGE_SELF.
    let mut ru: libc::rusage = unsafe { std::mem::zeroed() };
    if unsafe { libc::getrusage(libc::RUSAGE_SELF, &mut ru) } != 0 {
        return Duration::ZERO;
    }
    let tv = |t: libc::timeval| {
        Duration::new(
            t.tv_sec.max(0) as u64,
            (t.tv_usec.max(0) as u32).min(999_999) * 1000,
        )
    };
    tv(ru.ru_utime) + tv(ru.ru_stime)
}

/// The file a worker child drops its own [`self_cpu`] in, beside its
/// verdict file. Tokio reaps asynchronously and `RUSAGE_CHILDREN` is
/// process-wide, so neither attributes CPU to a source.
const CPU_REPORT: &str = "cpu-usage";

/// Called by every worker child arm on its way out, with the verdict
/// file the parent named.
pub fn report_self_cpu(verdict: &std::path::Path) {
    let report = verdict.with_file_name(CPU_REPORT);
    let _ = std::fs::write(report, self_cpu().as_micros().to_string());
}

/// Read back what a child reported. Absent reads as zero, which the
/// scheduler self-corrects on the next completion.
fn child_cpu(sandbox: &std::path::Path) -> Duration {
    std::fs::read_to_string(sandbox.join(CPU_REPORT))
        .ok()
        .and_then(|s| s.trim().parse::<u64>().ok())
        .map(Duration::from_micros)
        .unwrap_or_default()
}

/// A child's address-space cap (`GRAPHIX_FUZZ_MEM_LIMIT`, 0 = none).
fn mem_limit() -> u64 {
    std::env::var("GRAPHIX_FUZZ_MEM_LIMIT")
        .ok()
        .and_then(|s| s.parse().ok())
        .unwrap_or(8 << 30)
}

/// What a darwin child prints before it ends itself past the cap
/// ([`watch_resident`]).
const RESIDENT_DEATH: &str = "memory limit: ";

/// What a child the memory cap ends prints where no allocation failed: the
/// cap refused a new thread's stack (glibc) or its signal stack (std), or
/// a darwin child passed its resident cap.
const ADDRESS_SPACE_DEATHS: [&str; 3] = [
    "mmap failed to allocate stack",
    "failed to allocate an alternative stack",
    RESIDENT_DEATH,
];

/// The sizes of the allocations a line reports failed. Threads failing
/// at once share a line (`memory allocation of memory allocation of 80
/// bytes failed`), so each size is the number just before its own
/// ` bytes failed`.
fn failed_requests(l: &str) -> impl Iterator<Item = u64> + '_ {
    l.match_indices(" bytes failed").filter_map(|(at, _)| {
        l[..at].rsplit_once("memory allocation of ")?.1.parse().ok()
    })
}

/// How the memory cap ended a child, by what it printed: `None` when it
/// did not, else whether a failed request was no smaller than `cap`, which
/// is a corrupt length (a runaway fails on a request below it).
fn cap_death(stderr: &str, cap: u64) -> Option<bool> {
    let (mut died, mut over) = (false, false);
    for l in stderr.lines() {
        for n in failed_requests(l) {
            died = true;
            over |= cap > 0 && n >= cap;
        }
        died |= ADDRESS_SPACE_DEATHS.iter().any(|d| l.contains(d));
    }
    died.then_some(over)
}

/// Cap this process like the children, unless the environment says
/// otherwise, so in-process runs contain runaway recursions, evaluation
/// thread pools, and glibc arena retention.
pub fn set_budgets() {
    if std::env::var_os("GRAPHIX_STACK_BUDGET").is_none() {
        graphix_compiler::set_stack_budget(1 << 30);
    }
    if std::env::var_os("GRAPHIX_ACTIVATION_BUDGET").is_none() {
        graphix_compiler::set_activation_budget(ACTIVATION_BUDGET);
    }
    if std::env::var_os("GRAPHIX_EVAL_THREADS").is_none() {
        graphix_compiler::set_eval_threads(CHILD_EVAL_THREADS);
    }
    #[cfg(all(target_os = "linux", target_env = "gnu"))]
    if std::env::var_os("MALLOC_ARENA_MAX").is_none() {
        // SAFETY: `mallopt` configures glibc's maximum arena count.
        unsafe {
            libc::mallopt(libc::M_ARENA_MAX, MALLOC_ARENA_CAP);
        }
    }
}

/// Disable core dumps for this process and its children while keeping
/// `/proc/<pid>/exe` readable to `soak.sh`.
pub fn disable_core_dumps() {
    #[cfg(unix)]
    {
        let rl = libc::rlimit { rlim_cur: 0, rlim_max: 0 };
        // SAFETY: `setrlimit` reads the `rlimit` struct it is passed.
        unsafe { libc::setrlimit(libc::RLIMIT_CORE, &rl) };
    }
}

/// The child's own address-space limit, applied by the child itself
/// rather than through a `pre_exec` hook so the parent keeps
/// posix_spawn's vfork fast path. Called once at startup by every
/// process the harness spawns; a no-op when `GRAPHIX_FUZZ_MEM_LIMIT` is 0.
pub fn apply_mem_limit() {
    #[cfg(unix)]
    {
        // Children only: the driver's address space is far larger than
        // any child's, so the child's ceiling would kill it outright.
        if std::env::var_os("GRAPHIX_FUZZ_SANDBOXED").is_none() {
            return;
        }
        #[cfg(target_os = "linux")]
        {
            // Prefer OOM-killing a runaway child over the parent soak driver.
            let _ = std::fs::write("/proc/self/oom_score_adj", "500");
        }
        let limit = mem_limit();
        if limit > 0 {
            #[cfg(target_os = "macos")]
            watch_resident(limit);
            #[cfg(not(target_os = "macos"))]
            {
                let rl = libc::rlimit { rlim_cur: limit, rlim_max: limit };
                // best effort: a hard limit already below `limit` makes
                // this EPERM, and the subject timeout is the real guard
                unsafe { libc::setrlimit(libc::RLIMIT_AS, &rl) };
            }
        }
    }
}

/// macOS enforces no address-space limit (`RLIMIT_AS` aliases the
/// unenforced `RLIMIT_RSS`), so a darwin child watches its own resident
/// size and aborts past `limit`, as an allocation past the cap aborts
/// elsewhere.
#[cfg(target_os = "macos")]
#[allow(deprecated)]
fn watch_resident(limit: u64) {
    std::thread::spawn(move || {
        loop {
            std::thread::sleep(Duration::from_millis(100));
            // SAFETY: zeroed is a valid mach_task_basic_info, and task_info
            // writes at most `count` words into it.
            let mut info: libc::mach_task_basic_info = unsafe { std::mem::zeroed() };
            let mut count = libc::MACH_TASK_BASIC_INFO_COUNT;
            let r = unsafe {
                libc::task_info(
                    libc::mach_task_self(),
                    libc::MACH_TASK_BASIC_INFO,
                    &mut info as *mut libc::mach_task_basic_info as libc::task_info_t,
                    &mut count,
                )
            };
            let resident = info.resident_size;
            if r == libc::KERN_SUCCESS && resident > limit {
                eprintln!(
                    "{RESIDENT_DEATH}{resident} bytes resident, past the {limit}-byte cap"
                );
                std::process::abort();
            }
        }
    });
}

/// The stack budget aborts a runaway recursion (a Timeout, like the
/// deadline) before a box of workers runs out of memory; the address
/// space limit is applied by the child itself ([`apply_mem_limit`]).
fn child_resource_env(cmd: &mut tokio::process::Command) {
    cmd.env("GRAPHIX_FUZZ_SANDBOXED", "1");
    if std::env::var_os("GRAPHIX_STACK_BUDGET").is_none() {
        cmd.env("GRAPHIX_STACK_BUDGET", (1u64 << 30).to_string());
    }
    if std::env::var_os("GRAPHIX_ACTIVATION_BUDGET").is_none() {
        cmd.env("GRAPHIX_ACTIVATION_BUDGET", ACTIVATION_BUDGET.to_string());
    }
}

/// The live activations a fuzzed program may hold: a node-walked
/// activation holds about 20 KB of heap, so this bounds a runaway
/// recursion's near 1 GB, and it trips well before the 1 GiB stack budget
/// would (a recursion's frames reach that between 100k and 300k), so
/// containment follows the program, never the thread or the fork.
pub const ACTIVATION_BUDGET: u64 = 50_000;

/// Give a worker child a parent-owned sandbox (generated programs write
/// files at arbitrary relative paths, and the worker arms exit via
/// `process::exit`, so a child-owned tempdir would leak). The child runs
/// in its `work` directory, so the files the parent reads back (the
/// verdict, the CPU report) sit one level up, where no relative path a
/// subject writes lands. The guard removes the dir on drop; declare it
/// before the child handle so `kill_on_drop` reaps the child first. A
/// tempdir failure is a broken harness and exits the process.
fn sandbox(cmd: &mut tokio::process::Command) -> tempfile::TempDir {
    let made = tempfile::tempdir().and_then(|d| {
        let work = d.path().join("work");
        std::fs::create_dir(&work)?;
        cmd.current_dir(work);
        Ok(d)
    });
    match made {
        Ok(d) => {
            child_resource_env(cmd);
            d
        }
        Err(e) => {
            eprintln!("FATAL fuzz harness: sandbox tempdir failed: {e}");
            std::process::exit(2)
        }
    }
}

/// The per-subject determinism check, the `selfcheck-one` child body:
/// each mode run twice concurrently at the program's oracle tier, with
/// a sequential confirm-retry at 4x before flagging. Returns the modes
/// that stayed flaky.
pub async fn selfcheck_one(prog: &str, timeout: Duration) -> Vec<&'static str> {
    let tier = oracle_tier(prog);
    let mut bad = Vec::new();
    for (&(mode, labels), &route) in SELFCHECK_ENGINES
        .iter()
        .flat_map(|e| session_routes(prog).iter().map(move |r| (e, r)))
    {
        // the strength an engine pair on this route compares at, and the
        // engine's label there
        let (pair, label) = match route {
            Route::InLanguage => (Pair::Engine, labels[0]),
            Route::Dispatch => (Pair::EngineDispatch, labels[1]),
        };
        let strength = Strength::of(pair, tier);
        let (a, b) = tokio::join!(
            run_program_routed(prog, mode, route, timeout),
            run_program_routed(prog, mode, route, timeout),
        );
        if a.agrees_at(&b, strength) {
            continue;
        }
        // Two runs that finished and differ prove nondeterminism. A Timeout
        // or a RuntimeErr may be the budget under load: confirm at 4x.
        let budget_bound =
            |o: &Outcome| matches!(o, Outcome::Timeout(_) | Outcome::RuntimeErr(_));
        if budget_bound(&a) || budget_bound(&b) {
            let big = timeout * 4;
            let a2 = run_program_routed(prog, mode, route, big).await;
            let b2 = run_program_routed(prog, mode, route, big).await;
            if a2.agrees_at(&b2, strength) {
                continue;
            }
            if matches!(a2, Outcome::Timeout(_)) || matches!(b2, Outcome::Timeout(_)) {
                // inconclusive at this budget, not flaky
                bad.push("inconclusive");
                continue;
            }
        }
        bad.push(label);
    }
    bad
}

/// The engines a selfcheck child runs, each with its label on the
/// in-language route and on the dispatch route.
const SELFCHECK_ENGINES: [(Mode, [&str; 2]); 2] =
    [(Mode::Interp, ["interp", "interp-dispatch"]), (Mode::Jit, ["jit", "jit-dispatch"])];

/// What a selfcheck child reports, one per line of its verdict file.
fn selfcheck_label(line: &str) -> Option<&'static str> {
    SELFCHECK_ENGINES
        .iter()
        .flat_map(|(_, labels)| labels)
        .chain(&["inconclusive"])
        .find(|l| **l == line)
        .copied()
}

/// Run one selfcheck subject in a child process. Isolation is for
/// memory as much as crash containment: every in-process `run_program`
/// keeps its context's JIT pages, so the child pays the leak and exits.
async fn selfcheck_isolated(prog: &str, timeout: Duration) -> Vec<&'static str> {
    // each engine on each route: a concurrent pair, then two confirms at
    // 4x, in sequence
    let combos = 2 * session_routes(prog).len() as u32;
    let deadline = Deadline::Fixed(timeout * 9 * combos + Duration::from_secs(30));
    // a dead or wedged child left no verdict: nondeterminism by definition
    match run_child("selfcheck-one", &[], &[], prog, StderrCapture::None, deadline)
        .await
        .verdict
    {
        Some(v) => v.lines().map(|l| selfcheck_label(l).unwrap_or("crash")).collect(),
        None => vec!["crash"],
    }
}

/// Normalize a CLIF dump for structural comparison across processes:
/// drop log lines, blind pointer-magnitude constants (ASLR), and
/// canonicalize per-process counters (ExprIds, FuncIds, wrapper and
/// lambda ids, abstract and tvar ids) to first-seen order. What remains
/// is the structural shape.
pub fn normalize_clif(s: &str) -> String {
    let mut ids: AHashMap<String, usize> = AHashMap::new();
    let mut out = String::with_capacity(s.len());
    for line in s.lines() {
        // env_logger lines
        if line.starts_with('[') {
            continue;
        }
        let line = &{
            let mut r = String::with_capacity(line.len());
            let mut rest = line;
            'outer: loop {
                let mut best: Option<(usize, &str)> = None;
                for pat in ["ExprId(", "u0:", "kir_", "lambda#", "<abstract#", "'_"] {
                    if let Some(pos) = rest.find(pat) {
                        if best.map_or(true, |(b, _)| pos < b) {
                            best = Some((pos, pat));
                        }
                    }
                }
                let Some((pos, pat)) = best else {
                    r.push_str(rest);
                    break 'outer;
                };
                let (pre, tail) = rest.split_at(pos + pat.len());
                r.push_str(pre);
                let end = tail
                    .char_indices()
                    .find(|(_, c)| !c.is_ascii_digit())
                    .map(|(i, _)| i)
                    .unwrap_or(tail.len());
                if end == 0 {
                    // pattern not followed by digits
                    rest = tail;
                    continue;
                }
                let key = format!("{pat}{}", &tail[..end]);
                let next = ids.len();
                let k = *ids.entry(key).or_insert(next);
                r.push_str(&format!("#{k}"));
                rest = &tail[end..];
            }
            r
        };
        let mut chars = line.char_indices().peekable();
        while let Some((i, c)) = chars.next() {
            if c == '0' && matches!(chars.peek(), Some((_, 'x'))) {
                chars.next();
                let mut n = 0;
                while let Some(&(_, h)) = chars.peek() {
                    if h.is_ascii_hexdigit() || h == '_' {
                        chars.next();
                        n += 1;
                    } else {
                        break;
                    }
                }
                if n >= 8 {
                    out.push_str("PTR");
                } else {
                    let end = chars.peek().map(|&(j, _)| j).unwrap_or(line.len());
                    out.push_str(&line[i..end]);
                }
            } else if c.is_ascii_digit() {
                let mut n = 1;
                while let Some(&(_, d)) = chars.peek() {
                    if d.is_ascii_digit() {
                        chars.next();
                        n += 1;
                    } else {
                        break;
                    }
                }
                if n >= 9 {
                    out.push_str("BIGNUM");
                } else {
                    let end = chars.peek().map(|&(j, _)| j).unwrap_or(line.len());
                    out.push_str(&line[i..end]);
                }
            } else {
                out.push(c);
            }
        }
        out.push('\n');
    }
    out
}

/// The first line where two normalized dumps disagree, for the flap
/// report.
fn first_clif_difference(a: &str, b: &str) -> String {
    for (i, (la, lb)) in a.lines().zip(b.lines()).enumerate() {
        if la != lb {
            return format!("line {}: `{la}` vs `{lb}`", i + 1);
        }
    }
    format!("length: {} vs {} lines", a.lines().count(), b.lines().count())
}

/// The determinism gate: run `prog` to quiescence in two fresh child
/// processes with GRAPHIX_DUMP_CLIF=1 and compare the normalized dumps
/// and verdicts. Fusion shape must be a pure function of the program
/// text. A `timeout` verdict on either side skips the pair.
/// `Some(detail)` = flap.
pub async fn detcheck_one_pair(prog: &str, timeout: Duration) -> Option<String> {
    async fn compile_child(
        prog: &str,
        timeout: Duration,
    ) -> std::result::Result<(Option<String>, String), String> {
        let deadline = Deadline::Fixed(timeout * 2 + Duration::from_secs(30));
        let env = [("GRAPHIX_DUMP_CLIF", "1")];
        let c = run_child("detcheck-one", &[], &env, prog, StderrCapture::Clif, deadline)
            .await;
        match c.status {
            None => Err("HANG (compile)".to_string()),
            Some(_) => Ok((c.verdict, normalize_clif(&c.stderr))),
        }
    }
    let (a, b) = tokio::join!(compile_child(prog, timeout), compile_child(prog, timeout));
    match (a, b) {
        (Ok((ca, da)), Ok((cb, db))) => {
            let timeout = Some("timeout".to_string());
            if ca == timeout || cb == timeout {
                return None;
            }
            if ca != cb {
                return Some(format!("verdicts differ: {ca:?} vs {cb:?}"));
            }
            if da != db {
                return Some(first_clif_difference(&da, &db));
            }
            None
        }
        (Err(e), _) | (_, Err(e)) => Some(format!("harness: {e}")),
    }
}

/// Run [`detcheck_one_pair`] over `programs`, `parallelism()/2` pairs
/// in flight (each pair is two children). Returns the flaps.
pub async fn detcheck(
    programs: Vec<(String, String)>,
    timeout: Duration,
) -> Vec<(String, String)> {
    let mut flaps = Vec::new();
    let job = |i: usize| {
        let prog = programs[i].1.clone();
        async move { detcheck_one_pair(&prog, timeout).await }
    };
    windowed(programs.len(), (parallelism() / 2).max(1), job, |i, r| match r {
        Ok(None) => (),
        Ok(Some(detail)) => flaps.push((programs[i].0.clone(), detail)),
        Err(e) => flaps.push((programs[i].0.clone(), format!("panicked: {e}"))),
    })
    .await;
    flaps
}

/// Run one oracle check in a child process (`graphix-fuzz check-one`). A
/// program that kills the evaluator kills only the child; the campaign
/// records a crash finding and keeps running.
async fn check_isolated(prog: &str, timeout: Duration) -> (PoolResult, Duration) {
    check_child(prog, timeout, false).await
}

/// [`check_isolated`], its runs made one at a time when `serial`.
async fn check_child(
    prog: &str,
    timeout: Duration,
    serial: bool,
) -> (PoolResult, Duration) {
    // every run in the child has its own deadline; this one catches a
    // wedged child
    let deadline = Deadline::Fixed(check_deadline(prog, timeout));
    let mut env = vec![("GRAPHIX_FUZZ_RUN_LOG", "1")];
    if serial {
        env.push(("GRAPHIX_FUZZ_SERIAL_RUNS", "1"));
        if std::env::var_os("MALLOC_ARENA_MAX").is_none() {
            env.push(("MALLOC_ARENA_MAX", "2"));
        }
    }
    let ms = timeout.as_millis().to_string();
    let c =
        run_child("check-one", &[&ms], &env, prog, StderrCapture::Log, deadline).await;
    let res = match (c.status, c.verdict) {
        (None, _) => PoolResult::Crash("HANG (outer deadline)".into()),
        (_, Some(v)) => match v.split_once('\n') {
            Some(("agree", _)) => PoolResult::Agree,
            Some(("diverge", f)) => match Finding::decode(f) {
                Some(f) => PoolResult::Diverge(f),
                None => PoolResult::Crash(format!("unreadable verdict: {v}")),
            },
            Some(("harness", e)) => PoolResult::Harness(e.trim().to_string()),
            _ => PoolResult::Crash(format!("unreadable verdict: {v}")),
        },
        (Some(status), None) => died(prog, timeout, status, &c.stderr, serial).await,
    };
    (res, c.cpu)
}

/// [`check_isolated`]'s conclusion, for a person: how a campaign reads
/// `prog`.
pub async fn check_isolated_report(prog: &str, timeout: Duration) -> String {
    match check_isolated(prog, timeout).await.0 {
        PoolResult::Agree => "AGREE".to_string(),
        PoolResult::Crash(status) => format!("CRASH — {status}"),
        PoolResult::Harness(e) => format!("HARNESS — {e}"),
        PoolResult::Diverge(f) => format!(
            "DIVERGENCE — {}\n  {}: {}\n  {}: {}",
            f.bisect, f.labels.0, f.reference, f.labels.1, f.tested
        ),
    }
}

/// Lines from `stderr` that belong to a crash itself: the panic's own lines
/// (after `panicked at`) or memory-cap / abort diagnostics. A silent signal
/// (e.g. SIGSEGV in JIT frames after oracle or failure logs) returns empty so
/// `crash_claim` keys it per program.
fn crash_words(stderr: &str) -> Vec<&str> {
    let lines: Vec<&str> = stderr
        .lines()
        .filter(|l| !l.starts_with("RUN ") && !l.starts_with("DONE "))
        .collect();
    if let Some(i) = lines.iter().position(|l| l.contains(PANIC_SITE)) {
        return lines[i + 1..]
            .iter()
            .copied()
            .filter(|l| !l.trim_start().starts_with("note: ") && !l.trim().is_empty())
            .take(2)
            .collect();
    }
    lines
        .into_iter()
        .filter(|l| {
            failed_requests(l).next().is_some()
                || ADDRESS_SPACE_DEATHS.iter().any(|d| l.contains(d))
                || l.contains("fatal runtime error:")
                || l.contains("has overflowed its stack")
                || l.contains("a coverage hole in the check")
                || l.contains("ERROR: AddressSanitizer")
        })
        .rev()
        .take(2)
        .collect::<Vec<_>>()
        .into_iter()
        .rev()
        .collect()
}

/// What a check child that left no verdict means.
async fn died(
    prog: &str,
    timeout: Duration,
    status: std::process::ExitStatus,
    stderr: &str,
    serial: bool,
) -> PoolResult {
    // a SIGTERM death is the campaign stop's own kill signal reaching a
    // mid-flight child, not a finding
    #[cfg(unix)]
    {
        use std::os::unix::process::ExitStatusExt;
        if status.signal() == Some(15) {
            return PoolResult::Agree;
        }
    }
    let output =
        || stderr.lines().filter(|l| !l.starts_with("RUN ") && !l.starts_with("DONE "));
    let crash = |what: &str| {
        let mut status = format!("{what}{status}");
        let site = output().find_map(|l| l.split_once(PANIC_SITE)).map(|(_, at)| at);
        if let Some(at) = site {
            status.push_str(" | ");
            status.push_str(PANIC_SITE);
            status.push_str(at.trim_end_matches(':'));
        }
        for l in crash_words(stderr) {
            status.push_str(" | ");
            status.push_str(l);
        }
        PoolResult::Crash(status)
    };
    match cap_death(stderr, mem_limit()) {
        None => return crash(""),
        Some(true) => return crash("allocation over the address-space cap: "),
        Some(false) => (),
    }
    // The address-space cap stopped a runaway: containment only when a
    // node-walk twin run-one child dies under the cap after logging its RUN
    // line. Every other cap death names the runs in flight (or re-checks
    // serially when crowded runs survived alone).
    let mut flight: Vec<Run> = Vec::new();
    let mut check_in_flight = false;
    for l in stderr.lines() {
        if l == "RUN CHECK" {
            check_in_flight = true;
        } else if l == "DONE CHECK" {
            check_in_flight = false;
        } else if let Some(r) = l.strip_prefix("RUN ").and_then(Run::parse) {
            flight.push(r);
        } else if let Some(r) = l.strip_prefix("DONE ").and_then(Run::parse)
            && let Some(i) = flight.iter().position(|x| *x == r)
        {
            flight.remove(i);
        }
    }
    let in_flight_desc = || {
        let mut parts: Vec<String> = flight.iter().map(|r| r.token()).collect();
        if check_in_flight {
            parts.push("check_only".to_string());
        }
        if parts.is_empty() { "<none logged>".to_string() } else { parts.join(", ") }
    };
    if flight.is_empty() {
        return crash(&format!("address-space cap death ({}): ", in_flight_desc()));
    }
    let crowded = flight.len() > 1 || check_in_flight;
    let mut node_walk_contained = false;
    for &r in &flight {
        if let Some(ref_run) = r.reference() {
            let tested = run_isolated(prog, r, timeout).await;
            if tested != IsolatedRun::Trace {
                let reference = run_isolated(prog, ref_run, timeout).await;
                if reference == IsolatedRun::Trace {
                    return crash(&format!(
                        "{} failed under the address-space cap beside {} tracing: ",
                        r.token(),
                        ref_run.token()
                    ));
                }
                if matches!(reference, IsolatedRun::CapDied | IsolatedRun::Contained)
                    && ref_run.mode.node_walk()
                {
                    node_walk_contained = true;
                } else if !ref_run.mode.node_walk() {
                    let nw = r.node_walk();
                    match run_isolated(prog, nw, timeout).await {
                        IsolatedRun::Trace => {
                            return crash(&format!(
                                "{} failed under the address-space cap beside {} tracing: ",
                                r.token(),
                                nw.token()
                            ));
                        }
                        IsolatedRun::CapDied | IsolatedRun::Contained => {
                            node_walk_contained = true
                        }
                        IsolatedRun::Other | IsolatedRun::Failed => (),
                    }
                }
            }
        } else if matches!(
            run_isolated(prog, r, timeout).await,
            IsolatedRun::CapDied | IsolatedRun::Contained
        ) {
            node_walk_contained = true;
        }
    }
    if node_walk_contained && !check_in_flight {
        return PoolResult::Agree;
    }
    // runs that die only together shared the cap: check again one at a
    // time, so every comparison is made and a death names its run
    if crowded && !serial {
        return Box::pin(check_child(prog, timeout, true)).await.0;
    }
    crash(&format!("address-space cap death ({}): ", in_flight_desc()))
}

/// Outcome of running one `Run` in an isolated `run-one` child.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum IsolatedRun {
    /// Produced a trace.
    Trace,
    /// Contained by a runtime budget (deadline, stack or activation cap).
    Contained,
    /// Finished with another non-trace verdict (compile error, compile timeout, etc.).
    Other,
    /// Died from the address-space cap after logging its `RUN` line.
    CapDied,
    /// Died before logging `RUN`, hung, or died for another reason.
    Failed,
}

/// Make `run` in a child (`graphix-fuzz run-one`).
async fn run_isolated(prog: &str, run: Run, timeout: Duration) -> IsolatedRun {
    let deadline = Deadline::Fixed(slow_budget(timeout) * 2 + Duration::from_secs(30));
    let (ms, token) = (timeout.as_millis().to_string(), run.token());
    let args: Vec<&str> = [ms.as_str()].into_iter().chain(token.split(' ')).collect();
    let env = [("GRAPHIX_FUZZ_RUN_LOG", "1")];
    let c = run_child("run-one", &args, &env, prog, StderrCapture::Log, deadline).await;
    match c.verdict {
        Some(v) if v.trim() == "trace" => IsolatedRun::Trace,
        Some(v) if v.trim() == "contained" => IsolatedRun::Contained,
        Some(_) => IsolatedRun::Other,
        None => {
            let started = c
                .stderr
                .lines()
                .any(|l| l.strip_prefix("RUN ").and_then(Run::parse) == Some(run));
            if started
                && c.status.is_some()
                && cap_death(&c.stderr, mem_limit()) == Some(false)
            {
                IsolatedRun::CapDied
            } else {
                IsolatedRun::Failed
            }
        }
    }
}

/// Oracle-check budget for the campaign's minimizer: a soak pays this
/// per finding, so it buys a legible reproducer, not a minimal one.
pub const CAMPAIGN_MINIMIZE_BUDGET: usize = 80;

/// Minimize a diverging program in a child process. A reduction may
/// itself be a crasher and the minimizer checks candidates in-process.
/// The child writes each verified reduction as it goes, so one that died
/// or wedged answers its last; `None` = it verified none, and the caller
/// records the unminimized mutant instead.
async fn minimize_isolated(
    prog: &str,
    key: &str,
    timeout: Duration,
) -> (Option<String>, Duration) {
    // A time cap, not a count: a killed child answers its best so far.
    // The budget's checks at twice the per-mode timeout, or the first
    // check and one candidate at this program's worst case (a one-sided
    // timeout's slow remakes, a wedged child), whichever is longer.
    let deadline = Deadline::Fixed(
        (timeout * 2 * CAMPAIGN_MINIMIZE_BUDGET as u32 + Duration::from_secs(60))
            .max(check_deadline(prog, timeout) * 2),
    );
    let c =
        run_child("minimize-one", &[key], &[], prog, StderrCapture::None, deadline).await;
    let min = c.verdict.map(|m| m.trim().to_string()).filter(|m| !m.is_empty());
    (min, c.cpu)
}

/// Environment-broken backstop for the campaign pool: when a majority
/// of a recent window of subjects produce findings, the problem is the
/// environment (ENOSPC, fd exhaustion) or a broken build, not the
/// programs. Real bug classes hit well under 0.1% of subjects.
struct BreakageWindow {
    window: std::collections::VecDeque<bool>,
    findings: usize,
}

impl BreakageWindow {
    const LEN: usize = 200;

    fn new() -> Self {
        BreakageWindow {
            window: std::collections::VecDeque::with_capacity(Self::LEN),
            findings: 0,
        }
    }

    /// Record one subject outcome. `true` = abort the campaign: the
    /// window is full and most of it is findings. Never trips before
    /// a full window, so short finite runs are unaffected.
    fn note(&mut self, finding: bool) -> bool {
        self.window.push_back(finding);
        self.findings += finding as usize;
        if self.window.len() > Self::LEN {
            self.findings -= self.window.pop_front().unwrap() as usize;
        }
        self.window.len() == Self::LEN && self.findings * 2 > Self::LEN
    }
}

/// The aggregator: issue work orders and aggregate what comes back. The
/// parent never generates, classifies or ships program text; its cost
/// is per batch (issue an order, charge its CPU) and per finding
/// (derive a divergence, admit a ring shape).
pub async fn run_aggregator(
    corpus: &std::sync::Arc<Corpus>,
    seed: u64,
    iters: Option<usize>,
    timeout: Duration,
    weights: [f64; SOURCES],
) -> Vec<(&'static str, FuzzStats, Duration)> {
    use std::sync::atomic::Ordering::Relaxed;
    use tokio::task::JoinSet;
    const KINDS: [SourceKind; SOURCES] = SOURCE_KINDS;
    // findings are confirmed in `derive` tasks, so the tally crosses tasks
    let found: std::sync::Arc<[Tally; SOURCES]> =
        std::sync::Arc::new(std::array::from_fn(|_| Tally::default()));
    /// Ring ancestors per order — a sample, not a snapshot.
    const RING_SAMPLE: usize = 16;
    const RING_CAP: usize = 256;
    // orders and derivations share the slots: each is one child at a time
    let par = parallelism();
    let bsize = batch_size().max(1);
    let mut stats: [FuzzStats; SOURCES] = std::array::from_fn(|_| FuzzStats::default());
    let mut cpu = [Duration::ZERO; SOURCES];
    let mut inflight = [0usize; SOURCES];
    let mut done = [0usize; SOURCES];
    // subjects a batch child could not resolve, re-derived one process
    // each; batching everything is only right while this stays small
    let mut suspect = [0usize; SOURCES];
    let mut to_derive: std::collections::VecDeque<(usize, Suspect)> =
        std::collections::VecDeque::new();
    let mut seed_ctr = [0u64; SOURCES];
    // the regression corpus goes through typemorph once, first
    let mut pins_next = 0usize;
    let mut launched = 0usize;
    let mut ring: std::collections::VecDeque<String> = std::collections::VecDeque::new();
    let mut ring_sigs: ahash::AHashSet<u64> = ahash::AHashSet::default();
    let mut rng = mutate::Rng::new(seed ^ 0xC0FFEE);
    let mut orders: JoinSet<(usize, usize, OrderResult)> = JoinSet::new();
    let mut derive: JoinSet<(usize, bool, Duration)> = JoinSet::new();
    let mut breakage = BreakageWindow::new();
    // a source's counter line: every 1000 subjects, and at least this often
    const LINE_EVERY: Duration = Duration::from_secs(30);
    let mut last_line = [std::time::Instant::now(); SOURCES];
    let wsum = weights.iter().map(|w| w.max(0.0)).sum::<f64>().max(f64::MIN_POSITIVE);
    let want = |launched: usize| iters.map_or(true, |n| launched < n);
    loop {
        // suspects first: a finding waiting on a slot is worth more than
        // a fresh order
        while orders.len() + derive.len() < par
            && let Some((si, suspect)) = to_derive.pop_front()
        {
            let corpus = corpus.clone();
            let found = found.clone();
            derive.spawn(async move {
                let (finding, cpu) =
                    derive_suspect(KINDS[si], &suspect, &corpus, &found[si], timeout)
                        .await;
                (si, finding, cpu)
            });
        }
        // then orders, choosing the source furthest below its target
        // share of measured CPU
        while want(launched) && orders.len() + derive.len() < par {
            let total_done: usize = done.iter().sum();
            let total_cpu: f64 = cpu.iter().map(|c| c.as_secs_f64()).sum();
            let mean = if total_done > 0 { total_cpu / total_done as f64 } else { 1.0 };
            let proj: Vec<f64> = (0..SOURCES)
                .map(|i| {
                    let m = if done[i] > 0 {
                        cpu[i].as_secs_f64() / done[i] as f64
                    } else {
                        mean
                    };
                    cpu[i].as_secs_f64() + inflight[i] as f64 * m
                })
                .collect();
            let tot: f64 = proj.iter().sum();
            let mut si = 0;
            let mut best = f64::NEG_INFINITY;
            for i in (0..SOURCES).filter(|&i| weights[i] > 0.0) {
                let target = weights[i] / wsum;
                let actual = if tot > 0.0 { proj[i] / tot } else { 0.0 };
                if target - actual > best {
                    best = target - actual;
                    si = i;
                }
            }
            let count = match iters {
                Some(n) => bsize.min(n.saturating_sub(launched)),
                None => bsize,
            };
            if count == 0 {
                break;
            }
            let breeds = matches!(KINDS[si], SourceKind::Fuzz | SourceKind::Typemorph);
            let sample: Vec<String> = if breeds && !ring.is_empty() {
                (0..RING_SAMPLE.min(ring.len()))
                    .map(|_| ring[rng.below(ring.len())].clone())
                    .collect()
            } else {
                Vec::new()
            };
            seed_ctr[si] += 1;
            let pins = match KINDS[si] {
                SourceKind::Typemorph => {
                    let start = pins_next;
                    pins_next = (start + count).min(corpus::REGRESSION_CORPUS.len());
                    start..pins_next
                }
                _ => 0..0,
            };
            let order = WorkOrder {
                kind: KINDS[si],
                // distinct per (source, order) without a shared counter
                seed: seed
                    .wrapping_mul(0xD6E8_FEB8_6659_FD93)
                    .wrapping_add((si as u64 + 1).wrapping_mul(0x9E37_79B9_7F4A_7C15))
                    .wrapping_add(seed_ctr[si]),
                count,
                ring: sample,
                pins,
            };
            launched += count;
            inflight[si] += count;
            orders.spawn(
                async move { (si, count, run_order_child(&order, timeout).await) },
            );
        }
        tokio::select! {
            biased;
            Some(res) = orders.join_next() => {
                let Ok((si, count, r)) = res else { continue };
                cpu[si] += r.cpu;
                inflight[si] -= count;
                done[si] += count;
                let judged = (r.agreed + r.suspect.len()).max(count);
                stats[si].run += judged;
                stats[si].refused += r.refused;
                for (sig, prog) in r.novel {
                    if prog.len() <= RING_PROG_BYTES_CAP && ring_sigs.insert(sig) {
                        ring.push_back(prog);
                        stats[si].novel += 1;
                        if ring.len() > RING_CAP {
                            ring.pop_front();
                        }
                    }
                }
                let ok_for_window = match KINDS[si] {
                    SourceKind::Fuzz => r.agreed.saturating_sub(r.refused),
                    _ => r.agreed,
                };
                for _ in 0..ok_for_window {
                    breakage_note(&mut breakage, false);
                }
                if stats[si].run % 1000 < judged || last_line[si].elapsed() >= LINE_EVERY {
                    last_line[si] = std::time::Instant::now();
                    stats[si].divergences = found[si].divergences.load(Relaxed);
                    stats[si].crashes = found[si].crashes.load(Relaxed);
                    let tot: f64 = cpu.iter().map(|c| c.as_secs_f64()).sum();
                    let pct = if tot > 0.0 {
                        (cpu[si].as_secs_f64() * 100.0 / tot).round() as u64
                    } else {
                        0
                    };
                    let ipct = if stats[si].run > 0 {
                        suspect[si] * 100 / stats[si].run
                    } else {
                        0
                    };
                    eprintln!(
                        "  {}…{} run, {} {}, {} crashes ({} known), {} in corpus, \
                         {} novel shapes, {}% cpu, {}% individual, {} refused",
                        KINDS[si].tag(), stats[si].run, stats[si].divergences,
                        KINDS[si].findings(), stats[si].crashes,
                        found[si].known.load(Relaxed), corpus.len(), stats[si].novel,
                        pct, ipct, stats[si].refused
                    );
                }
                suspect[si] += r.suspect.len();
                to_derive.extend(r.suspect.into_iter().map(|p| (si, p)));
            }
            Some(res) = derive.join_next() => {
                // a derivation's children are its source's CPU too
                let finding = match res {
                    Ok((si, finding, c)) => {
                        cpu[si] += c;
                        finding
                    }
                    Err(_) => true,
                };
                breakage_note(&mut breakage, finding);
            }
            else => {
                if to_derive.is_empty() {
                    break;
                }
            }
        }
    }
    for i in 0..SOURCES {
        stats[i].divergences = found[i].divergences.load(Relaxed);
        stats[i].crashes = found[i].crashes.load(Relaxed);
    }
    (0..SOURCES).map(|i| (KINDS[i].tag(), stats[i].clone(), cpu[i])).collect()
}

/// Note one subject in the breakage window; a tripped window ends the
/// campaign.
fn breakage_note(w: &mut BreakageWindow, finding: bool) {
    if w.note(finding) {
        eprintln!(
            "FATAL fuzz harness: {} of the last {} subjects were findings — the \
             environment (or the build) is broken",
            w.findings,
            BreakageWindow::LEN,
        );
        std::process::exit(2);
    }
}

/// One source's findings.
#[derive(Default)]
struct Tally {
    divergences: std::sync::atomic::AtomicUsize,
    crashes: std::sync::atomic::AtomicUsize,
    /// Divergences whose key had its minimizations: counted, not recorded.
    known: std::sync::atomic::AtomicUsize,
}

/// Derive one suspect in a fresh process and record what it is: a flip
/// for typemorph, else a crash or a divergence, minimized while its key
/// has minimizations left. Whether it is a finding, and the CPU its
/// children burned.
async fn derive_suspect(
    kind: SourceKind,
    suspect: &Suspect,
    corpus: &Corpus,
    tally: &Tally,
    timeout: Duration,
) -> (bool, Duration) {
    use std::sync::atomic::Ordering::Relaxed;
    let prog = suspect.prog();
    if let Suspect::Contaminated(report) = suspect {
        tally.divergences.fetch_add(1, Relaxed);
        let head = report.lines().next().unwrap_or("contamination");
        let key = format!("Contamination {}", collapse_numbers(head));
        if !corpus.claim(&key) {
            tally.known.fetch_add(1, Relaxed);
            return (true, Duration::ZERO);
        }
        let f = Finding {
            key,
            bisect: "cross-program contamination (a deleted program altered a later program on the same runtime)".into(),
            labels: ("fresh".into(), "reused".into()),
            reference: "agree (fresh runtime)".into(),
            tested: head.into(),
        };
        if corpus.record(&f, report, report) {
            println!("DIVERGENCE — {}", f.bisect);
            println!("    detail: {head}");
        }
        return (true, Duration::ZERO);
    }
    if kind == SourceKind::Typemorph {
        return confirm_typeflip(corpus, tally, suspect, timeout).await;
    }
    if kind == SourceKind::Repl {
        return confirm_repl(corpus, tally, suspect, timeout).await;
    }
    let (res, cpu) = check_isolated(prog, timeout).await;
    let finding = match res {
        PoolResult::Agree => false,
        PoolResult::Harness(e) => {
            eprintln!("HARNESS — {e}");
            return (true, cpu);
        }
        // a hang of a program on the clock, the network or a process is
        // the environment's
        PoolResult::Crash(status)
            if status.contains("HANG") && environmental_hang(prog) =>
        {
            println!("HANG (environment) — not recorded");
            println!("    program: {}", prog.replace('\n', "\\n"));
            false
        }
        PoolResult::Crash(status) => {
            tally.crashes.fetch_add(1, Relaxed);
            let class = crash_class(&status);
            let claim = crash_claim(&status, prog);
            if !corpus.claim(&claim) {
                tally.known.fetch_add(1, Relaxed);
                return (true, cpu);
            }
            // a hang's candidates would each wait out their deadline
            let (min, min_cpu) = if status.contains("HANG") {
                (None, Duration::ZERO)
            } else {
                minimize_isolated(prog, &class, timeout).await
            };
            if corpus.record_crash(prog, &status, &claim, min.as_deref()) {
                println!("CRASH — child {status}");
                println!(
                    "    program: {}",
                    min.as_deref().unwrap_or(prog).replace('\n', "\\n")
                );
            }
            return (true, cpu + min_cpu);
        }
        PoolResult::Diverge(f) => {
            tally.divergences.fetch_add(1, Relaxed);
            if !corpus.claim(&f.key) {
                tally.known.fetch_add(1, Relaxed);
                return (true, cpu);
            }
            let (min, min_cpu) = minimize_isolated(prog, &f.key, timeout).await;
            let min = min.unwrap_or_else(|| prog.to_string());
            if corpus.record(&f, prog, &min) {
                println!("DIVERGENCE — {}", f.bisect);
                println!("    minimized: {min}");
                let (a, b) = &f.labels;
                println!("    {a}={} {b}={}", f.reference, f.tested);
            }
            return (true, cpu + min_cpu);
        }
    };
    (finding, cpu)
}

/// Confirm a suspect multi-input REPL session in a fresh `repl-one` child and
/// record any confirmed divergence or crash in `corpus`.
async fn confirm_repl(
    corpus: &Corpus,
    tally: &Tally,
    suspect: &Suspect,
    timeout: Duration,
) -> (bool, Duration) {
    use std::sync::atomic::Ordering::Relaxed;
    let prog = suspect.prog();
    let deadline = timeout * 12 + Duration::from_secs(60);
    let ms = timeout.as_millis().to_string();
    let c = run_child(
        "repl-one",
        &[&ms],
        &[],
        prog,
        StderrCapture::None,
        Deadline::Fixed(deadline),
    )
    .await;
    let cpu = c.cpu;
    let verdict = match (c.status, c.verdict) {
        (None, _) => {
            let status = "HANG (repl child deadline)".to_string();
            tally.crashes.fetch_add(1, Relaxed);
            let claim = crash_claim(&status, prog);
            if corpus.claim(&claim) && corpus.record_crash(prog, &status, &claim, None) {
                println!("CRASH — repl child {status}");
            }
            return (true, cpu);
        }
        (Some(s), None) => {
            let status = format!("no verdict ({s})");
            tally.crashes.fetch_add(1, Relaxed);
            let claim = crash_claim(&status, prog);
            if corpus.claim(&claim) && corpus.record_crash(prog, &status, &claim, None) {
                println!("CRASH — repl child {status}");
            }
            return (true, cpu);
        }
        (_, Some(v)) => v,
    };
    let mut lines = verdict.lines();
    match lines.next() {
        Some("agree") => (false, cpu),
        Some("harness") => {
            eprintln!("HARNESS — repl: {}", lines.next().unwrap_or("unknown"));
            (true, cpu)
        }
        Some("finding") => {
            let key = lines.next().unwrap_or("Repl finding").to_string();
            let detail = lines.next().unwrap_or("").to_string();
            tally.divergences.fetch_add(1, Relaxed);
            if !corpus.claim(&key) {
                tally.known.fetch_add(1, Relaxed);
                return (true, cpu);
            }
            let f = Finding {
                key,
                bisect: format!("multi-input REPL divergence: {detail}"),
                labels: ("ref".into(), "tested".into()),
                reference: "agree".into(),
                tested: detail.clone(),
            };
            if corpus.record(&f, prog, prog) {
                println!("DIVERGENCE — {}", f.bisect);
            }
            (true, cpu)
        }
        other => {
            eprintln!("HARNESS — repl-one bad verdict: {other:?}");
            (true, cpu)
        }
    }
}

/// Re-probe a subject a batch child flipped, or died before judging, in
/// a fresh process and record each flip class it shows there; a flip
/// only one of the two processes shows is an acceptance flap, its own
/// class. A fresh process that died or wedged is a crash, recorded per
/// program. True when the subject produced a finding (confirmed flip or
/// crash), updating `tally` for the kind it found.
async fn confirm_typeflip(
    corpus: &Corpus,
    tally: &Tally,
    suspect: &Suspect,
    timeout: Duration,
) -> (bool, Duration) {
    use std::sync::atomic::Ordering::Relaxed;
    let prog = suspect.prog();
    let (r, mut cpu) = typemorph_child(prog, timeout).await;
    let record_crash = |e: &str| {
        tally.crashes.fetch_add(1, Relaxed);
        if corpus.record_crash(prog, e, &crash_claim(e, prog), None) {
            println!("CRASH — typemorph child {e}");
            println!("    program: {}", prog.replace('\n', "\\n"));
        }
    };
    let (flips, confirmed) = match (r, suspect) {
        (Ok(rep), Suspect::Unjudged(_) | Suspect::Contaminated(_)) => {
            let first = tm_flips(&rep);
            if first.is_empty() {
                (Vec::new(), false)
            } else {
                let ids: Vec<String> = first.iter().map(|f| f.id.clone()).collect();
                let (r2, cpu2) = typemorph_child(prog, timeout).await;
                cpu += cpu2;
                match r2 {
                    Ok(rep2) => confirmed_flips(tm_flips(&rep2), &ids),
                    Err(e) => {
                        record_crash(&e);
                        return (true, cpu);
                    }
                }
            }
        }
        (Ok(rep), Suspect::Flagged(_, batch)) => confirmed_flips(tm_flips(&rep), batch),
        // a confirm that measured nothing confirms nothing
        (Err(e), _) => {
            record_crash(&e);
            return (true, cpu);
        }
    };
    if confirmed {
        tally.divergences.fetch_add(1, Relaxed);
    }
    for Flip { id, head, mutant } in flips {
        if corpus.record_typeflip(prog, &id, &head, mutant.as_deref()) {
            println!("TYPEFLIP — {id}: {head}");
            println!("    program: {}", prog.replace('\n', "\\n"));
        }
    }
    (confirmed, cpu)
}

/// The flips a fresh process shows that the batch child showed too, and
/// whether there are any; a flip only one of them showed is the
/// unconfirmed class.
fn confirmed_flips(fresh: Vec<Flip>, batch: &[String]) -> (Vec<Flip>, bool) {
    let shown = fresh.len();
    let mut kept: Vec<Flip> =
        fresh.into_iter().filter(|f| batch.contains(&f.id)).collect();
    let confirmed = !kept.is_empty();
    if kept.len() != shown || kept.len() != batch.len() {
        kept.push(Flip::harness("unconfirmed", "fresh-process flap".to_string()));
    }
    (kept, confirmed)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn construction_timeouts_only_agree_with_construction() {
        use Containment::{ActivationBudget, Compile, Deadline, StackBudget};
        let kinds = [Compile, Deadline, StackBudget, ActivationBudget];
        let agrees = [
            [true, false, false, false],
            [false, true, true, true],
            [false, true, true, true],
            [false, true, true, true],
        ];
        for (i, a) in kinds.iter().copied().enumerate() {
            for (j, b) in kinds.iter().copied().enumerate() {
                let (left, right) = (Outcome::Timeout(a), Outcome::Timeout(b));
                for strength in [Strength::Exact, Strength::Final, Strength::Kind] {
                    assert_eq!(
                        left.agrees_at(&right, strength),
                        agrees[i][j],
                        "{a:?} beside {b:?} at {strength:?}"
                    );
                }
                assert_eq!(
                    Verdict::of(&left, &right),
                    if agrees[i][j] { Verdict::Contained } else { Verdict::Unsure }
                );
            }
        }
    }

    #[tokio::test]
    async fn mixed_construction_timeouts_retry_the_construction_side() {
        for runtime in [
            Containment::Deadline,
            Containment::StackBudget,
            Containment::ActivationBudget,
        ] {
            for compile_left in [false, true] {
                let pair = Pair::Engine;
                let (ra, rb) = pair.runs().unwrap();
                let mut oracle =
                    Oracle::new("1", OracleTier::Exact, Duration::from_secs(2), None);
                let (compile, running) =
                    (Outcome::Timeout(Containment::Compile), Outcome::Timeout(runtime));
                let (a, b) =
                    if compile_left { (compile, running) } else { (running, compile) };
                oracle.runs.extend([(ra, a), (rb, b)]);
                let settled = oracle.settle(pair).await;
                if runtime == Containment::Deadline {
                    assert!(
                        matches!(settled, Settled::Agree),
                        "compile_left={compile_left}: Deadline beside Compile should settle Agree"
                    );
                } else {
                    assert!(!matches!(settled, Settled::Agree));
                    if !compile_left {
                        assert!(
                            matches!(settled, Settled::Drop),
                            "a recovered JIT beside a node-walk budget is still containment"
                        );
                    }
                }
                assert!(oracle.confirmed);
                assert!(
                    matches!(
                        oracle.get(if compile_left { ra } else { rb }),
                        Outcome::Trace(_)
                    ),
                    "the construction side must be remade"
                );
                assert_eq!(oracle.verdict(), Verdict::Unsure);
            }
        }
    }

    /// A tested run that met the deadline before its own budget, as a
    /// loaded box makes one, is run again with the room the node-walk
    /// takes to finish: both finish and agree.
    #[tokio::test(flavor = "multi_thread")]
    async fn a_deadline_beside_a_node_walk_budget_gets_the_same_room() {
        let code = "array::init(300, |i| i + count(i))";
        let budget = 100;
        let opts = RunOpts { activations: Some(budget), ..RunOpts::default() };
        let hang_guard = Duration::from_secs(300);
        let (mode, route, image) = (Mode::Interp, Route::InLanguage, SessionImage::None);
        let tight = run_subject(code, mode, route, image, hang_guard, opts).await.outcome;
        assert!(
            matches!(tight, Outcome::Timeout(Containment::ActivationBudget)),
            "{tight:?}"
        );
        let pair = Pair::Engine;
        let (ra, rb) = pair.runs().unwrap();
        let mut oracle =
            Oracle::new(code, OracleTier::Exact, Duration::from_secs(40), Some(budget));
        oracle.runs.extend([(ra, tight), (rb, Outcome::Timeout(Containment::Deadline))]);
        let settled = oracle.settle(pair).await;
        assert!(matches!(settled, Settled::Agree), "the engines agree given the room");
        assert_eq!(oracle.verdict(), Verdict::Unsure);
    }

    /// Where a program's values may ride the order its replies land in, a
    /// tested run that does not repeat its answer says nothing, and the
    /// comparison is dropped. A pure program's is a finding either way.
    #[tokio::test(flavor = "multi_thread")]
    async fn a_tested_run_that_does_not_repeat_is_dropped_where_replies_race() {
        let pair = Pair::Engine;
        let (ra, rb) = pair.runs().unwrap();
        let budget = Duration::from_secs(60);
        let other = Outcome::single(Value::I64(8));
        for (code, tier) in [
            (
                "{ let r: i64 = json::read(json::write_str(7)$)$; r }",
                OracleTier::FinalValues,
            ),
            ("7", OracleTier::Exact),
        ] {
            assert_eq!(oracle_tier(code), tier);
            let first = run_one(code, ra, budget).await;
            assert!(matches!(first, Outcome::Trace(_)), "{first:?}");
            let mut oracle = Oracle::new(code, tier, budget, None);
            oracle.runs.extend([(ra, first), (rb, other.clone())]);
            let settled = oracle.settle(pair).await;
            match tier {
                OracleTier::Exact => {
                    assert!(
                        matches!(settled, Settled::Diverge(Pair::Engine, ..)),
                        "{code}"
                    )
                }
                _ => assert!(matches!(settled, Settled::Drop), "{code}"),
            }
        }
    }

    #[test]
    fn render_prints_composites_in_graphix_syntax() {
        let pair =
            graphix_compiler::rep::tuple([Value::I64(1), Value::I64(2)].into_iter());
        assert_eq!(render(&Outcome::single(pair)), "Trace([0:(1, 2)])");
    }

    /// With forking on, a subject's sessions include a warm start under
    /// the forked JIT (restoring the serial JIT's image), which its Par
    /// pair ties to the serial runs.
    #[test]
    fn sessions_include_the_forked_jit() {
        if !par_enabled() {
            return;
        }
        let pairs = comparisons("1", true);
        for p in [
            Pair::Cold(Mode::Jit, Route::InLanguage),
            Pair::Warm(Mode::Jit, Route::InLanguage),
            Pair::Warm(Mode::JitPar, Route::InLanguage),
            Pair::Par(Mode::JitPar),
        ] {
            assert!(pairs.contains(&p), "{p:?} missing from {pairs:?}");
        }
        assert!(
            !pairs.contains(&Pair::Cold(Mode::JitPar, Route::InLanguage)),
            "JitPar shares Jit's cold image: {pairs:?}"
        );
    }

    #[test]
    fn normalize_diag_strips_fresh_counters() {
        let n = normalize_diag;
        assert_eq!(
            n("`let [h, ..] = #seqv4611686018427390_1` in #seqpc12"),
            "`let [h, ..] = #seqvN_1` in #seqpcN"
        );
        assert_eq!(n("'_6070 <abstract#12> #do123 #fn45"), "'_N <abstract#N> #doN #fnN");
        assert_eq!(n("`#do3.5~9fa2::#sel7.1.2~9fa2` x"), "`#doN::#selN` x");
        assert_eq!(n("myseqv12 seq x2 'a1 s3"), "myseqv12 seq x2 'a1 s3");
    }

    #[test]
    fn default_parallelism_bounds_by_memory() {
        // 16-thread, 16 GB box: memory caps well below 16*8 = 128
        assert_eq!(default_parallelism(16, Some(16 << 30)), 28);
        // 4-thread, 64 GB box: CPU 8x caps below memory
        assert_eq!(default_parallelism(4, Some(64 << 30)), 32);
        // tiny memory still floors at 2
        assert_eq!(default_parallelism(8, Some(512 << 20)), 2);
    }

    #[test]
    fn breakage_window_trips_only_on_sustained_majority() {
        let mut w = BreakageWindow::new();
        for _ in 0..10_000 {
            assert!(!w.note(false));
        }
        // a sub-majority burst of real findings does not trip
        for _ in 0..BreakageWindow::LEN / 2 {
            assert!(!w.note(true));
        }
        for _ in 0..BreakageWindow::LEN {
            assert!(!w.note(false));
        }
        // every subject a finding: trips within one window
        assert!((0..BreakageWindow::LEN).any(|_| w.note(true)));
        // never trips before the window fills
        let mut w = BreakageWindow::new();
        for _ in 0..BreakageWindow::LEN - 1 {
            assert!(!w.note(true));
        }
        assert!(w.note(true));
    }

    #[test]
    fn addr_getters_are_excluded_tier() {
        // OS-assigned ephemeral ports leak into values through the addr
        // getters
        for getter in ["server_addr", "local_addr", "peer_addr"] {
            let prog = format!("{{let a = sys::tcp::{getter}(s)?; a}}");
            assert_eq!(oracle_tier(&prog), OracleTier::Excluded);
        }
        assert_eq!(
            oracle_tier("sys::tcp::connect(\"127.0.0.1:5000\")"),
            OracleTier::FinalValues
        );
    }

    #[test]
    fn a_program_reading_handle_order_is_excluded_tier() {
        // handles order by identity, a run's: a sort of them, or a fold,
        // search or print of a map they key, differs between two runs of
        // one program
        let hm = "let hm = map::map_kv(m, |k, v| (sys::io::stdout(null), v))";
        for prog in [
            "array::map(array::sort(array::map(m, |v| (sys::io::stdout(null), v))), |(h, v)| v)"
                .to_string(),
            format!("{{ {hm}; map::fold_kv(hm, [], |acc, k, v| array::push(acc, v)) }}"),
            format!("{{ {hm}; Collection::fold(hm, [], |acc, v| array::push(acc, v)) }}"),
            format!("{{ use Collection::*; {hm}; fold(hm, [], |acc, v| array::push(acc, v)) }}"),
            format!("{{ {hm}; Collection::find(hm, |v| v > 2) }}"),
            format!("{{ {hm}; println(hm) }}"),
            format!("{{ {hm}; dbg(hm) }}"),
            "{ let t = sys::tcp::connect(a)?; let u = sys::tcp::connect(b)?; array::dedup([t, u]) }"
                .into(),
            "{ use sys::io; let a = io::stdout(null); array::sort([a, io::stderr(null)]) }".into(),
        ] {
            assert_eq!(oracle_tier(&prog), OracleTier::Excluded, "{prog}");
        }
        // the trace names a handle-keyed map's entries in an order no run
        // decides; a reader named in a string, or a sort with no handle,
        // reads no handle's order
        for prog in [
            format!("{{ {hm}; hm }}"),
            "{ let out = sys::io::stdout(null); Write::write_exact(out, \"sort, print\") }".into(),
            "array::sort(array::map(sys::fs::readdir(p)$, |e| e.path))".into(),
        ] {
            assert_eq!(oracle_tier(&prog), OracleTier::FinalValues, "{prog}");
        }
    }

    #[test]
    fn child_processes_are_excluded_tier() {
        // a child's lifetime is program data: `wait` and its stdout land
        // in whichever epoch the wall clock reaches
        assert_eq!(
            oracle_tier(
                "{let c = sys::process::spawn(o)?; let w = sys::process::wait(c.proc)?; w.code}"
            ),
            OracleTier::Excluded
        );
        assert_eq!(
            oracle_tier("// spawn in a comment\nsys::fs::metadata(p)"),
            OracleTier::FinalValues
        );
    }

    #[test]
    fn throttle_is_excluded_tier() {
        // `throttle` reads the wall clock and must exclude on its own,
        // with no sys:: in the program
        assert_eq!(
            oracle_tier("count(throttle(#rate: duration:0.001s, x))"),
            OracleTier::Excluded
        );
        // the other fire-count-sensitive builtins stay Exact
        assert_eq!(oracle_tier("count(x)"), OracleTier::Exact);
        assert_eq!(oracle_tier("array::iter([1, 2, 100]) > 3"), OracleTier::Exact);
    }

    #[test]
    fn a_self_clocked_sequence_beside_an_async_value_is_excluded() {
        // `iter` emits one element per cycle; the cycle an async
        // handle lands in decides which element a group's predicate
        // answers over: `[]` or `[Stderr]` by load
        assert_eq!(
            oracle_tier(
                "array::group(sys::io::stderr(null), |n, _| array::iter([1, 2, 100]) > 3)"
            ),
            OracleTier::Excluded
        );
        assert_eq!(
            oracle_tier("sys::io::stderr(null) ~ array::iter([1, 2, 3])"),
            OracleTier::Excluded
        );
        assert_eq!(
            oracle_tier("array::len(sys::fs::readdir(p))"),
            OracleTier::FinalValues
        );
        // a comment naming the builtin must not un-gate the program
        assert_eq!(
            oracle_tier("// a header naming throttle\ncount(x)"),
            OracleTier::Exact
        );
    }

    /// Every queue twin holds, and settles inside its trace budget: inverted, its
    /// check fails where `check` sees it.
    #[tokio::test(flavor = "multi_thread")]
    async fn queue_twins_hold_and_settle() {
        let t = Duration::from_secs(120);
        let mut rng = mutate::Rng::new(31);
        for _ in 0..8 {
            let prog = generate::twin::gen_queue_twin(&mut rng);
            let d = check(&prog, t).await;
            assert!(d.is_none(), "{prog}: {d:?}");
            let broken = prog.replace("seen.1 != prev.1 + 1", "seen.1 == prev.1 + 1");
            let d = check(&broken, t).await;
            assert!(matches!(&d, Some(d) if d.pair == Pair::Twin), "{broken}: {d:?}");
        }
    }

    /// An on twin holds, and settles on the tag where the hand-written
    /// form is made wrong the way a bug in the lowering would make the
    /// block wrong: a read left live, a constant the event does not fire,
    /// a constant argument left bare beside one that fires, a constant
    /// fired where it is written.
    #[tokio::test(flavor = "multi_thread")]
    async fn on_twins_hold_and_settle() {
        use generate::on_twin::{Fault, gen_on_twin, gen_on_twin_faulty};
        const N: usize = 24;
        let t = Duration::from_secs(120);
        let mut rng = mutate::Rng::new(47);
        for _ in 0..N {
            let prog = gen_on_twin(&mut rng);
            let d = check(&prog, t).await;
            assert!(d.is_none(), "{prog}: {d:?}");
        }
        for (fault, least) in [
            (Fault::LiveOuter, 16),
            (Fault::NoRoot, 18),
            (Fault::BareArg, 10),
            (Fault::InPlace, 6),
        ] {
            let mut rng = mutate::Rng::new(47);
            let mut seen = 0;
            for _ in 0..N {
                let prog = gen_on_twin_faulty(&mut rng, fault);
                let d = check(&prog, t).await;
                seen += matches!(&d, Some(d) if d.pair == Pair::Twin) as usize;
            }
            assert!(seen >= least, "{fault:?} seen in only {seen} of {N} twins");
        }
    }

    /// An await twin holds, and settles on the tag where the model is
    /// made wrong the way a bug in the machine would make the seq wrong:
    /// a fire from before the run taken, one fire taken by two awaits.
    #[tokio::test(flavor = "multi_thread")]
    async fn await_twins_hold_and_settle() {
        use generate::await_twin::{Fault, gen_await_twin, gen_await_twin_faulty};
        const N: usize = 24;
        let t = Duration::from_secs(120);
        let mut rng = mutate::Rng::new(53);
        for _ in 0..N {
            let prog = gen_await_twin(&mut rng);
            let d = check(&prog, t).await;
            assert!(d.is_none(), "{prog}: {d:?}");
        }
        for (fault, least) in [(Fault::Leftover, 6), (Fault::Shared, 6)] {
            let mut rng = mutate::Rng::new(53);
            let mut seen = 0;
            for _ in 0..N {
                let prog = gen_await_twin_faulty(&mut rng, fault);
                let d = check(&prog, t).await;
                seen += matches!(&d, Some(d) if d.pair == Pair::Twin) as usize;
            }
            assert!(seen >= least, "{fault:?} seen in only {seen} of {N} twins");
        }
    }

    #[tokio::test(flavor = "multi_thread")]
    async fn must_reject_families_are_refused_where_their_rules_say() {
        let per = Duration::from_secs(60);
        for (prog, family) in [
            (
                "{ let f = |x| x; let a = array::map([1], f); let b = array::map([\"s\"], f); (a, b) }",
                "mono-reuse#",
            ),
            ("{ let v: [`A, `B] = `A; select v { `A => 1, `B => 2 } }", "variant-widen#"),
            ("{ let a = 1; let b = a + 2; b }", "widen-consumer#"),
            ("{ let s = {x: 1}; s.x }", "widen-consumer#"),
            ("{ let f = |x: i64| -> i64 x; f(3) }", "widen-consumer#"),
            ("{ let v = 1; let w = v + 1; w }", "retype#"),
            // a call's return is no cell its uses decide
            ("{ let f = |x: i64| -> i64 x; let v = f(1); let w = v + 1; w }", "retype#"),
            // nor is an operator's, a negation's or a `$`'s over concrete operands
            ("{ let v = 2 + 1; v + 1 }", "retype#"),
            ("{ let v = -(2 + 1); v + 1 }", "retype#"),
            ("{ let v = cast<i64>(2.5)$; v + 1 }", "retype#"),
            // a callee whose declared return every argument decides
            ("{ let v = str::len(\"a\"); let w = v + 1; w }", "retype#"),
            // the hop: the widened `a` reaches `+` through `w`'s let
            ("{ let a = 1; let w = a; let z = w + 2; z }", "widen-hop#"),
            (
                "{ let f = 'a: Number + Singleton |x: 'a| -> 'a x + x; f(1) }",
                "rigid-var#",
            ),
            // a body asks no more of a declared variable than its bound says
            ("{ let f = 'a: Any |x: 'a| -> i64 1; f(1) }", "rigid-var#"),
            (
                "{ let g = 'a: Number + Singleton |x: 'a, y: 'a| -> 'a x + y; g(1, 2) }",
                "shared-var#",
            ),
            // a bounded variable one parameter holds is within its bound too
            ("{ let g = 'a: Number |x: 'a| -> 'a x; g(1) }", "shared-var#"),
            // an alias's value uses share the wrapped binding's cells
            (
                "{ let f = |x| x; let g = f; let a = array::map([1], f); \
                 let c = array::map([\"s\"], g); let b = array::map([\"s\"], f); (a, b, c) }",
                "mono-reuse#",
            ),
            // a labeled default reads the binding outside its lambda, even
            // where a parameter shadows it in the body: a use, refused first
            (
                "{ let f = |x| x; let a = f(1); \
                 let g = |#f: string = f(\"s\"), y: i64| -> i64 y; \
                 let b = f(2.5); (a, g(2), b) }",
                "mono-reuse#",
            ),
            // a declared variable the narrowed copy no longer holds goes with it
            (
                "{ let f = 'x: NoError |a: 'x| -> i64 { 2; -100 }; f(f(true)) }",
                "mono-reuse#",
            ),
            ("{ let f = |#a: i64, x: i64| -> i64 a + x; f(#a: 1, 3) }", "label-unknown#"),
            ("{ let f = |#a: i64, x: i64| -> i64 a + x; f(#a: 1, 3) }", "label-missing#"),
            (
                "{ let qf = queuefn(#clock: 0, |x: i64| -> i64 x); qf(7) }",
                "function-bound#",
            ),
            (
                "{ let f = |#a: i64 = 1, x: i64| -> i64 a + x; \
                 let w = |h: fn(?#a: i64, x: i64) -> i64| -> i64 h(2); w(f) }",
                "label-default#",
            ),
            (
                "{ let f = |#a: i64 = 1, x: i64| -> i64 a + x; \
                 let w = |h: fn(?#a: i64, x: i64) -> i64| -> i64 h(2); \
                 let g = f; let p = w(g); let q = w(f); p + q }",
                "label-default#",
            ),
            // the retyped `m` reaches the writer of `src` through `src`'s let
            (
                "{ let m = 1; let src = [m]; src <- [2]; let w = m + 1; (src, w) }",
                "retype#",
            ),
            // retyping `y` makes the reference union collide on runtime form at `==`
            ("{ let x = 1; let y = 2; [&x, y < 5] == [&x, &y] }", "retype#"),
            ("{ let x = 1; let r = &mut x; let y = 2; *r <- 5; x + y }", "ref-write#"),
            // a use before the write that needs `r` writable refuses first
            (
                "{ let x = 1; let f = |p: &mut i64| -> i64 *p; let r = &mut x; \
                 let y = f(r); *r <- 5; x + y }",
                "ref-write#",
            ),
            ("{ let x = 1; let r = &mut x; let y = 2; *r <- 5; x + y }", "ref-widen#"),
            (
                "{ let s: [string, null] = \"a\"; select s { null as _ => 0, string as v => 1 } }",
                "same-form#",
            ),
            (
                "{ let v = m0::mkb(1); m0::unb(v) }\n// file-v1: m0.gx\n\
                 type B<'a> = Abstract<'a>;\nlet mkb = |x| B(x);\nlet unb = |b: B<'a>| b.0\n",
                "abstract-param#",
            ),
            // an operator argument is no open cell
            (
                "{ let x = i64:2; let v = m0::mkb(x + i64:1); m0::unb(v) }\n// file-v1: m0.gx\n\
                 type B<'a> = Abstract<'a>;\nlet mkb = |x| B(x);\nlet unb = |b: B<'a>| b.0\n",
                "abstract-param#",
            ),
        ] {
            let rep = typemorph_subject(prog, per, TM_CAP).await.unwrap();
            assert!(rep.base == TmVerdict::Accept, "{prog}");
            assert!(
                rep.rejects
                    .iter()
                    .any(|p| p.id.starts_with(family) && p.verdict.is_none()),
                "{prog}: {:?}",
                rep.rejects
            );
        }
        // family 2 asks more of a variable bounded `Any`, or written bare, than
        // that says, in the third of its sites: refused, naming the bound to
        // write
        for header in ["'a: Any ", ""] {
            let prog = format!(
                "{{ let f = {header}|x: 'a| -> i64 1; let g = {header}|x: 'a| -> i64 2; \
                 let h = {header}|x: 'a| -> i64 3; (f(1), g(1), h(1)) }}"
            );
            let rep = typemorph_subject(&prog, per, TM_CAP).await.unwrap();
            let rigid: Vec<_> =
                rep.rejects.iter().filter(|p| p.id.starts_with("rigid-var#")).collect();
            assert!(
                rigid.len() == 3 && rigid.iter().all(|p| p.verdict.is_none()),
                "{prog}: {:?}",
                rep.rejects
            );
        }
        // family 1 leaves a declared variable beside an unannotated parameter
        // or return, whose escape a written binding refuses first, and one
        // the first parameter shares, which its narrowed copy no longer is
        for declared in [
            "{ let f = 'a: Number |a: 'a, b| -> bool a == b; [f(3, 4), f(2.5, 1.5)] }",
            "{ let f = 'a: Number + Singleton |a: 'a, b: 'a| a + b; [f(3, 4), f(2.5, 1.5)] }",
            "{ let f = 'a: Number + Singleton |a: 'a, b: 'a| -> 'a a - b; \
             [f(3, 4), f(2.5, 1.5)] }",
        ] {
            let rep = typemorph_subject(declared, per, TM_CAP).await.unwrap();
            assert!(
                !rep.rejects.iter().any(|p| p.id.starts_with("mono-reuse#")),
                "{:?}",
                rep.rejects
            );
        }
        // a use of a wider type may be the one the others fit
        let rep = typemorph_subject(
            "{ let f = 'a: [null, Number] + OneNumber |x: 'a| -> 'a x; \
             let a: [i64, null] = 3; let b = null; (f(a), f(b), f(2)) }",
            per,
            TM_CAP,
        )
        .await
        .unwrap();
        assert!(
            !rep.rejects.iter().any(|p| p.id.starts_with("mono-reuse#")),
            "{:?}",
            rep.rejects
        );
        // a value use's first parameter is its first positional, not a label
        let labeled = "{ let f = |#s = \"a\", x| \"[s]:[x]\"; \
                       (array::map([1, 100], f), f(#s: \"top\", 1)) }";
        let rep = typemorph_subject(labeled, per, TM_CAP).await.unwrap();
        assert!(
            !rep.rejects.iter().any(|p| p.id.starts_with("mono-reuse#")),
            "{:?}",
            rep.rejects
        );
        // a writer's refusal meets what a let's uses decided, and a widening
        // what a connect decides: both are right sites
        for (prog, family) in [
            (
                "{ let m = map::filter_map_kv({1 => 2}, |k, v| select v > 0 { true => `Keep((k, v)), false => null }); let v = m{1}$; v + 1 }",
                "retype#",
            ),
            (
                "{ let v = u8:1; let w = select 0 { 0 => v, _ => error(`E) }; \
                 let z = select w { error as _ => u8:0, u8 as n => n }; v - u8:2 + z }",
                "retype#",
            ),
            (
                "{ let s = never(); let n = 0; n <- s ~ s; let last = 0; last <- s; \
                 n * 1000 + last }",
                "widen-hop#",
            ),
            // the widened `v` reaches a select through an abstract's
            // parameter, which the arms' literal cannot decide to hold it
            (
                "{ type W<'a> = Abstract<'a>; let v = 3; \
                 let s = select W(v).0 { 0 => 1, _ => 2 }; v + s }",
                "widen-hop#",
            ),
        ] {
            let rep = typemorph_subject(prog, per, TM_CAP).await.unwrap();
            let up: Vec<_> =
                rep.rejects.iter().filter(|p| p.id.starts_with(family)).collect();
            assert!(
                !up.is_empty() && up.iter().all(|p| p.verdict.is_none()),
                "{prog}: {up:?}"
            );
        }
        // family 8 refuses a literal and a function with a defaulted label
        let qf = "{ let qf = queuefn(#clock: 0, |x: i64| -> i64 x); qf(7) }";
        let rep = typemorph_subject(qf, per, TM_CAP).await.unwrap();
        let fb: Vec<_> =
            rep.rejects.iter().filter(|p| p.id.starts_with("function-bound#")).collect();
        assert!(fb.len() >= 2 && fb.iter().all(|p| p.verdict.is_none()), "{fb:?}");
        // a call through a binding no let generalizes shares its cells: a site
        let calls = "{ let f = |x| x + x; let a = f(1); let b = f(1.5); (a, b) }";
        let rep = typemorph_subject(calls, per, TM_CAP).await.unwrap();
        assert!(
            rep.rejects
                .iter()
                .any(|p| p.id.starts_with("mono-reuse#") && p.verdict.is_none()),
            "{:?}",
            rep.rejects
        );
        // a let over ⊥ takes its first writer's type: no retype site
        let bottom = "{ let v = { catch(e) 7; (error(true))? }; let w = v + 1; w }";
        let rep = typemorph_subject(bottom, per, TM_CAP).await.unwrap();
        assert!(
            !rep.rejects.iter().any(|p| p.id.starts_with("retype#")),
            "{:?}",
            rep.rejects
        );
        // no family's mutant was accepted or refused elsewhere
        assert!(rep.rejects.iter().all(|p| p.verdict.is_none()), "{:?}", rep.rejects);
        // a parameter wider than its argument, a binding that a seq step
        // shadows, a widening that splits a writable field's struct: every
        // mutant is refused in place
        for prog in [
            "{ let f = |a: [string, null]| -> i64 1; f(null) }",
            "{ let a = 0; let s = 0; seq true { let a = 7; s <- a + 1 }; (a, s) }",
            "{ let a = 1; let w = a; let s = select 1 == 1 { true => {c: w, d: 1}, \
             false => {c: 2, d: w} }; let r = &mut s.c; let z = w + 2; (z, *r) }",
        ] {
            let rep = typemorph_subject(prog, per, TM_CAP).await.unwrap();
            assert!(
                rep.rejects.iter().all(|p| p.verdict.is_none()),
                "{prog}: {:?}",
                rep.rejects
            );
        }
    }

    /// A rewrite that changes which statement first reads an open cell
    /// (`let z = never()`) changes its type: the cell is reached through a
    /// lambda capturing it or an alias as well as by name.
    #[tokio::test(flavor = "multi_thread", worker_threads = 2)]
    async fn typemorph_keeps_the_first_reader_of_an_open_cell() {
        let per = Duration::from_secs(60);
        for prog in [
            "{ let z = never(); let f = |x: i64| z; let b: i64 = f(2); let a: [i64, string] = f(1); (a, b) }",
            "{ let z = never(); let v = z; let b: i64 = z; let a: [i64, string] = v; (a, b) }",
            "{ let z = never(); let f = |x: i64| z; let v = { let q: i64 = f(1); q }; \
             let a: [i64, string] = f(2); let b = v; (a, b) }",
            "{ let v = str::parse(\"1\")$; let a: i64 = v; let b: [i64, string] = v; (a, b) }",
            "{ let v = list::nil(null); let a: List<i64> = v; let b: [List<i64>, string] = v; (a, b) }",
        ] {
            let rep = typemorph_subject(prog, per, TM_CAP).await.unwrap();
            assert!(rep.base == TmVerdict::Accept, "{prog}");
            let flips = tm_flips(&rep.render());
            assert!(
                flips.is_empty(),
                "{prog}: {:?}",
                flips.iter().map(|f| &f.id).collect::<Vec<_>>()
            );
        }
    }

    /// Must-reject families follow aliases/holders for RefWrite, LabelDefault
    /// and MonoReuse, skip shadowed bindings in open_init, and skip open-arg
    /// calls in MonoReuse so no valid refusal is filed as MISPLACED.
    #[tokio::test(flavor = "multi_thread", worker_threads = 2)]
    async fn must_reject_alias_and_shadowing_sites_stay_placed() {
        let per = Duration::from_secs(60);
        for prog in [
            "{ let x = i64:1; let r = &mut x; let p = r; let f = |u: &mut i64| *u; let y = f(p); *r <- i64:2; y }",
            "{ let x = i64:1; let n = never(); let v = select n { x => x }; let r = n + i64:1; (v, r) }",
            "{ let f = |#a = i64:1, x: i64| a + x; let h = |g: fn(x: i64) -> i64| g(i64:2); let s = { g: f }; let p = s.g(i64:2); h(f) + p }",
            "{ let f = |x| x; let n = never(); let a = f(n); let b = f(\"s\"); let c = n + i64:1; (a, b, c) }",
            "{ let f = |x| x; let s = { g: f }; let a = f(i64:1); let b = s.g(\"s\"); (a, b) }",
            // Retype must not delete an initializer that pins an earlier open binding
            "{ let x = array::iter([1, 2, 3, sys::net::subscribe(\"/local/dimpl0\")?]); let m = { let h = |a: i64| x / 3; h(0) }; select 0 { 0 if m == 0 => 1, _ => 2 } }",
            // Let-inline must not inline a literal holding a generic-named field into a destructuring let
            "{ let x = { bar: never(), baz: args::parse, foo: \"bar\" }; let { bar, baz, foo: _ } = x; bar + baz }",
        ] {
            let rep = typemorph_subject(prog, per, TM_CAP).await.unwrap();
            assert!(rep.base == TmVerdict::Accept, "{prog}");
            let flips = tm_flips(&rep.render());
            assert!(
                flips.is_empty(),
                "{prog}: {:?}",
                flips.iter().map(|f| (&f.id, &f.head)).collect::<Vec<_>>()
            );
        }
    }

    /// A `let` of a callback decides its unannotated parameters from its
    /// body alone, where the call pushed its arguments' types first: a
    /// refusal the call's types explain is expected, never filed.
    #[tokio::test(flavor = "multi_thread", worker_threads = 2)]
    async fn let_extract_files_no_flip_the_call_types_explain() {
        let per = Duration::from_secs(60);
        for prog in [
            // the select's literal arm decides `v`
            "{ let x = array::iter([1, 1.0 / 0.0, 3, 4, 5, 6]); \
             filter(x, |v| v == select 5 { 2 => v, _ => 6 }) ~ count(once(x)) }",
            // the default decides `'a`, and the widening gives it to `j`
            "{ let f = |#x: Array<'a> = [1], y: 'a| -> 'a y; \
             array::map([((1, 2), (0, 100)), 2], |j| f(j)) }",
            // a default reading an open type is refused in a generic factory
            "{ let f = |c| cast<Array<i64>>(c); \
             f(|k| { let mul = |#by = k, x| array::group; mul(0) }) }",
        ] {
            let rep = typemorph_subject(prog, per, TM_CAP).await.unwrap();
            assert!(rep.base == TmVerdict::Accept, "{prog}");
            let extract: Vec<_> =
                rep.probes.iter().filter(|p| p.id.starts_with("let-extract#")).collect();
            assert!(
                !extract.is_empty()
                    && extract.iter().all(|p| matches!(
                        p.verdict,
                        TmVerdict::Accept | TmVerdict::AcceptTyped
                    )),
                "{prog}: {extract:?}"
            );
        }
    }

    #[tokio::test(flavor = "multi_thread", worker_threads = 2)]
    async fn must_reject_mutates_inside_lambda_bodies() {
        let per = Duration::from_secs(60);
        for (prog, family) in [
            (
                "{ let f = |k: i64| -> i64 { let v: [`A, `B] = `A; select v { `A => 1, `B => 2 } + k }; f(1) }",
                "variant-widen#",
            ),
            (
                "{ let f = |k: i64| -> i64 { let a = 1; let s = {x: a}; s.x + a + k }; f }",
                "widen-consumer#",
            ),
            (
                "{ let g = 'a: Number + Singleton |x: 'a, y: 'a| -> 'a x + y; let f = |k: i64| -> i64 g(1, k); f }",
                "shared-var#",
            ),
            (
                "{ let f = || { let qf = queuefn(#clock: 0, |x: i64| -> i64 x); qf(7) }; f }",
                "function-bound#",
            ),
            (
                "{ let f = || { let s: [string, null] = \"a\"; select s { null as _ => 0, string as v => 1 } }; f }",
                "same-form#",
            ),
            (
                "{ let f = |k: i64| -> i64 { let a = 1; let s = {x: a}; let v: [`A, `B] = `A; let t = select v { `A => 1, `B => 2 }; s.x + a + t + k }; f(1) }",
                "variant-widen#",
            ),
            (
                "{ let f = |k: i64| -> i64 { let g = |m: i64| -> i64 { let s = {x: m}; s.x + k }; g(1) }; f }",
                "widen-consumer#",
            ),
            (
                "{ let rec f = 'a: Number |n: 'a, x: i64| -> i64 select x { 0 => 0, _ => f(n, x - 1) }; f(3, 2) }",
                "shared-var#",
            ),
        ] {
            let rep = typemorph_subject(prog, per, TM_CAP).await.unwrap();
            assert_eq!(rep.base, TmVerdict::Accept, "{prog}");
            assert!(
                rep.rejects
                    .iter()
                    .any(|p| p.id.starts_with(family) && p.verdict.is_none()),
                "{prog}: expected passing {family} probe, got {:?}",
                rep.rejects
            );
            assert!(
                rep.rejects.iter().all(|p| p.verdict.is_none()),
                "{prog}: unexpected leak/wrong-site in {:?}",
                rep.rejects
            );
        }
    }

    /// Where a family's rule does not apply it makes no mutant there, or
    /// its mutant is refused for the rule's reason: a site the rule cannot
    /// refuse would read as a leak, and a refusal for another reason
    /// would hide the rule's regression.
    #[tokio::test(flavor = "multi_thread", worker_threads = 2)]
    async fn must_reject_families_skip_what_their_rules_allow() {
        let per = Duration::from_secs(60);
        for (prog, family) in [
            // `Any` has no runtime form to collide with
            (
                "{ let s: Any = \"a\"; select s { string as x => 1, _ => 2 } }",
                "same-form#",
            ),
            // a bind catches all: no dead `_ => never()` arm to refuse
            (
                "{ let s: [string, i64] = \"a\"; let r = select s { string as x => 1, y => 2 }; r }",
                "same-form#",
            ),
            // a callee with an unannotated parameter widens the cell it
            // shares with the environment, however the call reaches it
            (
                "{ let z = never(); let f = |y| z <- y; let r = f(1); (r, z) }",
                "widen-consumer#",
            ),
            (
                "{ let z = never(); let s = {f: |y| z <- y}; let r = s.f(1); (r, z) }",
                "widen-consumer#",
            ),
            ("{ let z = never(); let r = (|y| z <- y)(1); (r, z) }", "widen-consumer#"),
            // nor through the subject's own module
            (
                "{ let r = m0::f(1); r }\n// file-v1: m0.gx\nlet z = never();\nlet f = |y| z <- y;\n",
                "widen-consumer#",
            ),
            (
                "{ let z = never(); let f = |y| z <- y; let g = f; let r = g(1); (r, z) }",
                "widen-consumer#",
            ),
            (
                "{ let z = never(); let f = { let k = 0; |y| z <- y }; let r = f(1); (r, z) }",
                "widen-consumer#",
            ),
            // a callee a destructuring let or a `use` binds
            (
                "{ let z = never(); let (f, k) = (|y| z <- y, 0); let r = f(1); (r, z, k) }",
                "widen-consumer#",
            ),
            (
                "{ use m0::f; let r = f(1); r }\n// file-v1: m0.gx\nlet z = never();\nlet f = |y| z <- y;\n",
                "widen-consumer#",
            ),
            (
                "{ use m0::f as g; let r = g(1); r }\n// file-v1: m0.gx\nlet z = never();\nlet f = |y| z <- y;\n",
                "widen-consumer#",
            ),
            // a call's result is the open cell its callee's body captures
            (
                "{ let z = never(); let mk = |u: i64| z; let v = mk(1); let w = v + 1; w }",
                "retype#",
            ),
            // a callee's declared return holds a type-directed variable no parameter
            // holds: the first use decides it, a writer's or the reader's
            (
                "{ let s = str::parse(\"1\"); \
                 select s { error as e => 1, i64 as n => n } }",
                "retype#",
            ),
            ("{ let v = str::parse(\"1\")$; let w = v + 1; w }", "retype#"),
            (
                "{ let mk = |t| str::parse(t); let s = mk(\"1\"); \
                 select s { error as e => 1, i64 as n => n } }",
                "retype#",
            ),
            // a seq gathers a call's arguments into one value, which a
            // `never()` among them makes none: nothing reaches the callee
            (
                "{ let step = seq { 1; { let qf = queuefn(#clock: never(), \
                 |x: i64| -> i64 x); qf(7) } }; 0 }",
                "function-bound#",
            ),
            // the annotation would decide the open referent
            ("{ let x = never(); let r = &mut x; *r <- 2; x }", "ref-widen#"),
            (
                "{ let x = str::parse(\"1\")$; let r = &mut x; let y = x + 1; y }",
                "ref-widen#",
            ),
            // the call decides the open first argument's type
            (
                "{ let g = |x: 'a, y: 'a| -> 'a x; let z = never(); let r = g(z, 1); [r, z] }",
                "shared-var#",
            ),
            // a third argument of the variable holds both
            (
                "{ let g = |x: 'a, y: 'a, z: 'a| -> 'a x; let u: [i64, string] = 1; \
                 let r = g(1, 2, u); r }",
                "shared-var#",
            ),
            // a variable a select tests is refused by the select
            (
                "{ let g = |c, a, b| { let s = select c { true => a, false => b }; \
                 let t = select c { true => b, false => a }; s + t }; g(false, 1, 1) }",
                "shared-var#",
            ),
            // the only arithmetic over the referent's name is a parameter's
            (
                "{ let x = 1; let r = &mut x; let f = |x: i64| -> i64 x + 1; *r <- 2; \
                 println(\"[x]\"); f(3) }",
                "ref-widen#",
            ),
            // a write widens the binding, and a comparison takes it wider
            ("{ let step = 0; step <- step ~ 2; step == 3 }", "retype#"),
            // a select over the operand's binding places the refusal the
            // consumer's check finds
            (
                "{ let v = 3; let w = select v { n if n > 2 => n - n, _ => 0 }; (v - v) - w }",
                "widen-consumer#",
            ),
            // an inferred parameter bound on a recursive self-call inside the
            // callee's own `let rec` may be deleted by the replacement or
            // refused at the body's return annotation
            (
                "{ let rec f = |n, acc| select n { 0 => acc, _ => f(n - 1, acc) }; f(3, 0) }",
                "shared-var#",
            ),
            (
                "{ let rec h = |x: i64, a| -> i64 select x { 0 => a, _ => { \
                 let k = |y: i64| -> i64 y + 2; h(x - 1, k(a)) } }; h(3, 0) }",
                "shared-var#",
            ),
        ] {
            let rep = typemorph_subject(prog, per, TM_CAP).await.unwrap();
            assert!(rep.base == TmVerdict::Accept, "{prog}");
            let bad: Vec<_> = rep
                .rejects
                .iter()
                .filter(|p| p.id.starts_with(family) && p.verdict.is_some())
                .map(|p| (&p.id, &p.mutant, &p.verdict))
                .collect();
            assert!(bad.is_empty(), "{prog}: {bad:?}");
        }
    }

    #[tokio::test(flavor = "multi_thread", worker_threads = 2)]
    async fn new_must_reject_families_are_refused_at_right_site() {
        let per = Duration::from_secs(60);
        for (prog, family) in [
            // Family 13: escaping `&mut` and contravariant typedef
            ("{ let f = |x: 'a| x; let g = |y: 'a| y; (f(1), g(\"s\")) }", "escape-mut#"),
            (
                "{ let f = 'a: Number |x: 'a| -> 'a x; let g = 'a: Number |y: 'a| -> 'a y; \
                 (f(1), g(2.5)) }",
                "escape-mut#",
            ),
            // Family 14: invariant/covariant/contravariant typedef coercion
            ("{ type F<'a> = fn(?#x: 'a) -> i64; 0 }", "variance-coerce#"),
            (
                "{ type G<'a> = fn(?#x: [i64, string] = 'a) -> i64; 0 }",
                "variance-coerce#",
            ),
            ("{ type C<'a> = fn('a) -> i64; 0 }", "variance-coerce#"),
            ("{ type M<'a> = &mut 'a; 0 }", "variance-coerce#"),
            (
                "{ let a = 1; let b = \"s\"; let c = {x: 1}; (a, b, c) }",
                "variance-coerce#",
            ),
            // Family 15: `?` over unguarded rigid type variable without `NoError`
            (
                "{ let f = |x: 'a| x; let g = |y: 'a| y; let h = 'a: Any |z: 'a| z; \
                 (f(1), g(2), h(3)) }",
                "qop-no-error#",
            ),
            // Family 16: trait bound with unexpected type arguments
            (
                "{ trait Sh { val sh: fn(self) -> i64 }; \
                 let f = 'a: Sh |x: 'a| -> i64 Sh::sh(x); f }",
                "trait-bound-args#",
            ),
            (
                "{ type Bag<'a: Eq> = Array<'a>; let xs: Bag<i64> = [1]; xs }",
                "trait-bound-args#",
            ),
            (
                "{ trait Sh { val sh: fn(self) -> i64 }; \
                 impl<'a: Eq> Sh for Array<'a> { let sh = |s| array::len(s) }; Sh::sh([1]) }",
                "trait-bound-args#",
            ),
            (
                "{ let f = |x: 'a| x; let g = |y: 'a| y; (f(1), g(2)) }",
                "trait-bound-args#",
            ),
            // Family 17: alias orphan and coherence bypass
            (
                "{ trait T { val m: fn(self) -> i64 }; \
                 impl T for i64 { let m = |s| s }; T::m(1) }",
                "alias-orphan#",
            ),
            (
                "{ trait Fun { val fm: fn(self<'a>, f: fn('a) -> 'b) -> self<'b> }; \
                 impl Fun for Array<'_> { let fm = |xs, f| array::map(xs, f) }; \
                 Fun::fm([1], |x| x + 1) }",
                "alias-orphan#",
            ),
            ("{ type Local = i64; let x: Local = 1; x }", "alias-orphan#"),
            // Family 18: non-contractive and expansive forward typedefs
            (
                "{ type L<'a> = [`Nil, `Cons('a, L<'a>)]; let x: L<i64> = `Nil; x }",
                "non-contractive#",
            ),
            (
                "{ let st = mod m dynamic { sig { use core; val x: i64 }; source \"let x = 1\" }; st }",
                "non-contractive#",
            ),
            ("{ type Alias = i64; let x: Alias = 1; x }", "non-contractive#"),
            // Family 19: abstract `Cast` violations
            (
                "{ type Vault<'a> = Abstract<'a>; let v = Vault(1); v.0 }",
                "abstract-cast#",
            ),
            ("{ let a = 1; let b = 2; let c = 3; cast<string>(a)$ }", "abstract-cast#"),
        ] {
            let rep = typemorph_subject(prog, per, TM_CAP).await.unwrap();
            assert_eq!(rep.base, TmVerdict::Accept, "{prog}");
            assert!(
                rep.rejects
                    .iter()
                    .any(|p| p.id.starts_with(family) && p.verdict.is_none()),
                "{prog}: expected passing {family} probe, got {:?}",
                rep.rejects
            );
            assert!(
                rep.rejects.iter().all(|p| p.verdict.is_none()),
                "{prog}: unexpected finding in {:?}",
                rep.rejects
            );
        }
        // `qop-no-error` must skip lambdas whose variable gets `NoError` (directly or via `Result`)
        for prog in [
            "{ let f = 'a: NoError |x: 'a| x; f(1) }",
            "{ let f = |x: 'a, r: Result<'a, `E>| x; f(1, 1) }",
            "{ let f = 'a: Number |x: 'a| x; f(1) }",
        ] {
            let rep = typemorph_subject(prog, per, TM_CAP).await.unwrap();
            assert_eq!(rep.base, TmVerdict::Accept, "{prog}");
            assert!(
                !rep.rejects.iter().any(|p| p.id.starts_with("qop-no-error#")),
                "{prog}: expected qop-no-error skip, got {:?}",
                rep.rejects
            );
            assert!(
                rep.rejects.iter().all(|p| p.verdict.is_none()),
                "{prog}: {:?}",
                rep.rejects
            );
        }
    }

    #[test]
    fn work_order_round_trips_its_pins() {
        let order = WorkOrder {
            kind: SourceKind::Typemorph,
            seed: 7,
            count: 3,
            ring: vec!["1 + 2".into(), "{ let x = 1; x }".into()],
            pins: 4..6,
        };
        let back = WorkOrder::decode(&order.encode()).unwrap();
        assert_eq!(back.kind, SourceKind::Typemorph);
        assert_eq!((back.seed, back.count, back.pins.clone()), (7, 3, 4..6));
        assert_eq!(back.ring, order.ring);
        let mut next = back.generator();
        for i in 4..6 {
            assert_eq!(next(), corpus::REGRESSION_CORPUS[i].1, "pins come first");
        }
        let repl = WorkOrder {
            kind: SourceKind::Repl,
            seed: 9,
            count: 2,
            ring: Vec::new(),
            pins: 0..0,
        };
        let back = WorkOrder::decode(&repl.encode()).unwrap();
        assert_eq!(back.kind, SourceKind::Repl);
        let mut rgen = back.generator();
        let sess =
            repl_fuzz::ReplSession::parse(&rgen()).expect("repl order emits repl-v1");
        assert!(sess.inputs.len() >= 2);
    }

    #[test]
    fn a_typeflip_class_is_recorded_once_across_loads() {
        let dir = tempfile::tempdir().unwrap();
        let corpus = Corpus::load(dir.path());
        let head = "N: unreachable arm";
        assert!(corpus.record_typeflip("f(1)", "let-extract#3", head, None));
        assert!(
            !corpus.record_typeflip("g(2)", "let-extract#9", head, None),
            "same class"
        );
        assert!(
            corpus.record_typeflip("g(2)", "block-wrap#0", head, Some("g(3)")),
            "another kind"
        );
        let reloaded = Corpus::load(dir.path());
        assert!(!reloaded.record_typeflip("h(3)", "let-extract#1", head, None));
        assert!(reloaded.record_typeflip(
            "h(3)",
            "let-extract#1",
            "N: type mismatch",
            None
        ));
        let files = std::fs::read_dir(dir.path()).unwrap().count();
        assert_eq!(files, 3);
    }

    #[test]
    fn crash_key_sign_fold() {
        // a leading minus folds into the digit run
        assert_eq!(crash_key("range(-9223372036854775808, 4)"), crash_key("range(0, 4)"));
        assert_ne!(crash_key("n <= 1"), crash_key("n == 1"));
        // a minus not followed by a digit keys literally
        assert_ne!(crash_key("a - b"), crash_key("a b"));
        assert_eq!(crash_key("x -> y"), crash_key("x -> y"));
    }

    #[test]
    fn failed_requests_read_interleaved_lines() {
        let sizes = |l| failed_requests(l).collect::<Vec<_>>();
        assert_eq!(sizes("memory allocation of 80 bytes failed"), [80]);
        assert_eq!(
            sizes("memory allocation of memory allocation of 80 bytes failed"),
            [80]
        );
        assert_eq!(
            sizes(
                "memory allocation of 96memory allocation of 80 bytes failed bytes failed"
            ),
            [80]
        );
        assert!(sizes("skipping backtrace printing").is_empty());
    }

    #[test]
    fn cap_death_reads_every_way_the_cap_ends_a_child() {
        let cap = 8 << 30;
        assert_eq!(cap_death("memory allocation of 80 bytes failed", cap), Some(false));
        assert_eq!(
            cap_death("memory allocation of 9000000000 bytes failed", cap),
            Some(true)
        );
        assert_eq!(
            cap_death("thread 'x': mmap failed to allocate stack", cap),
            Some(false)
        );
        // a darwin child's own stop
        let resident = "RUN jit in-language\nmemory limit: 8610136064 bytes resident, past the \
             8589934592-byte cap";
        assert_eq!(cap_death(resident, cap), Some(false));
        assert_eq!(cap_death("thread 'main' panicked at src/lib.rs:1:1:", cap), None);
    }

    #[cfg(unix)]
    #[test]
    fn disable_core_dumps_zeroes_rlimit_core() {
        disable_core_dumps();
        let mut rl = libc::rlimit { rlim_cur: 1, rlim_max: 1 };
        // SAFETY: `getrlimit` initializes `rl` on success.
        assert_eq!(unsafe { libc::getrlimit(libc::RLIMIT_CORE, &mut rl) }, 0);
        assert_eq!(rl.rlim_cur, 0);
        assert_eq!(rl.rlim_max, 0);
    }

    #[test]
    fn harness_err_never_agrees() {
        let h1 = Outcome::HarnessErr("starting the runtime's thread".into());
        let h2 = Outcome::HarnessErr("starting the runtime's thread".into());
        let rt = Outcome::RuntimeErr("image restore failed".into());
        assert!(!h1.agrees_with(&h2));
        assert!(!h1.agrees_with(&rt));
        assert_eq!(Verdict::of(&h1, &h2), Verdict::Unsure);
        let io_err: anyhow::Error =
            std::io::Error::from_raw_os_error(libc::ENOMEM).into();
        assert!(is_os_start_error(&io_err.context("starting the runtime's thread")));
        assert!(is_os_start_error(&anyhow::Error::new(
            graphix_compiler::rt::JitUnavailable
        )));
        let restore_err = anyhow::anyhow!("program image version mismatch");
        assert!(!is_os_start_error(&restore_err));
    }

    #[test]
    fn crash_words_filters_silent_signals_and_keeps_panics_and_aborts() {
        let silent = "RUN Jit InLanguage NoCache\n\
                      CONTAINED — stack budget\n\
                          program: let x = 1; x / 0\n\
                      [ERROR graphix::failure] division by zero";
        assert!(crash_words(silent).is_empty());

        let panic = "CONTAINED — earlier\n\
                     thread 'graphix-runtime' panicked at graphix-compiler/src/x.rs:10:5:\n\
                     index out of bounds\n\
                     note: run with `RUST_BACKTRACE=1`";
        assert_eq!(crash_words(panic), vec!["index out of bounds"]);

        let cap = "RUN Interp InLanguage NoCache\n\
                   memory allocation of 80 bytes failed";
        assert_eq!(crash_words(cap), vec!["memory allocation of 80 bytes failed"]);

        let hole = "RUN Jit InLanguage NoCache\n\
                    [ERROR graphix::failure] select: a coverage hole in the check";
        assert_eq!(
            crash_words(hole),
            vec!["[ERROR graphix::failure] select: a coverage hole in the check"]
        );
    }

    #[test]
    fn run_reference_covers_every_tested_run() {
        let plain = Run::plain;
        assert_eq!(
            plain(Mode::Jit, Route::InLanguage).reference(),
            Some(plain(Mode::Interp, Route::InLanguage))
        );
        assert_eq!(
            plain(Mode::Par, Route::InLanguage).reference(),
            Some(plain(Mode::Interp, Route::InLanguage))
        );
        assert_eq!(
            plain(Mode::JitPar, Route::InLanguage).reference(),
            Some(plain(Mode::Interp, Route::InLanguage))
        );
        assert_eq!(
            plain(Mode::Interp, Route::InLanguage).reference(),
            Some(plain(Mode::Unpruned, Route::InLanguage))
        );
        assert_eq!(
            plain(Mode::Interp, Route::Dispatch).reference(),
            Some(plain(Mode::Interp, Route::InLanguage))
        );
        assert_eq!(plain(Mode::Unpruned, Route::InLanguage).reference(), None);
        let cold =
            Run { mode: Mode::Interp, route: Route::InLanguage, session: Session::Cold };
        let warm = Run { session: Session::Warm, ..cold };
        assert_eq!(cold.reference(), Some(plain(Mode::Interp, Route::InLanguage)));
        assert_eq!(warm.reference(), Some(cold));
    }

    #[test]
    fn bucket_collapses_final_value_epoch() {
        let mk = |ep: usize| {
            let mut a_eps =
                vec![
                    trace::Epoch { events: vec![(0, Value::I64(1))], capped: false };
                    ep + 1
                ];
            let mut b_eps = a_eps.clone();
            b_eps[ep].events[0].1 = Value::I64(2);
            let a = Outcome::Trace(trace::Trace {
                epochs: a_eps.drain(..).collect(),
                stdout: vec![],
                exit: None,
            });
            let b = Outcome::Trace(trace::Trace {
                epochs: b_eps.drain(..).collect(),
                stdout: vec![],
                exit: None,
            });
            Divergence {
                code: String::new(),
                reference: a,
                tested: b,
                tier: OracleTier::FinalValues,
                pair: Pair::Engine,
            }
        };
        assert_eq!(bucket(&mk(0)), bucket(&mk(3)));
    }

    #[tokio::test(flavor = "multi_thread", worker_threads = 2)]
    async fn standing_reply_finishes_within_budget() {
        let listener = std::net::TcpListener::bind("127.0.0.1:0").expect("bind");
        let addr = listener.local_addr().expect("local_addr");
        let code = format!(
            "let c = sys::tcp::connect(\"{addr}\")$;\n\
             let r = sys::io::Read::read(c, u64:1);\n\
             str::len(\"abc\") * 7"
        );
        assert_eq!(oracle_tier(&code), OracleTier::FinalValues);
        let o = run_program(&code, Mode::Interp, Duration::from_secs(3)).await;
        drop(listener);
        assert!(
            matches!(o, Outcome::Trace(_)),
            "standing read must end settle round, not time out the run: {o:?}"
        );
        assert!(o.agrees_at(&Outcome::single(Value::I64(21)), Strength::Final));
    }

    #[tokio::test(flavor = "multi_thread", worker_threads = 2)]
    async fn dispatch_gap_prints_discarded_before_first_epoch() {
        let code = r#"// callable-v1: handler=m0::handler; cx0=i64:7; cx0=i64:9
{ let o = m0::observe; o }
// file-v1: m0.gx
let observe = i64:0;
let handler = |x: i64| -> null { println("born"); println("got [x]"); null };"#;
        let d = check(code, Duration::from_secs(10)).await;
        assert!(d.is_none(), "dispatch gap prints caused false divergence: {d:?}");
    }

    #[tokio::test(flavor = "multi_thread", worker_threads = 2)]
    async fn construction_stores_slow_rerun_outcome() {
        let (ra, rb) = Pair::Engine.runs().unwrap();
        let mut oracle =
            Oracle::new("1", OracleTier::Exact, Duration::from_secs(2), None);
        oracle.runs.extend([
            (ra, Outcome::Timeout(Containment::Compile)),
            (rb, Outcome::Timeout(Containment::Compile)),
        ]);
        assert!(oracle.construction().await.is_none());
        assert!(oracle.confirmed);
        assert!(
            matches!(oracle.get(ra), Outcome::Trace(_)),
            "construction must store slow rerun in runs: {:?}",
            oracle.get(ra)
        );
        let settled = oracle.settle(Pair::Engine).await;
        assert!(matches!(settled, Settled::Agree));
        assert!(matches!(oracle.get(rb), Outcome::Trace(_)));
    }

    #[tokio::test(flavor = "multi_thread", worker_threads = 2)]
    async fn minimize_shrinks_twin_finding_preserving_key() {
        let orig = r#"{ let a = i64:1; let b = a + i64:2; let c = "TwinDiverged"; let d = b * i64:3; (d, c) }"#;
        let t = Duration::from_secs(10);
        let d0 = check(orig, t).await.expect("orig must diverge as Pair::Twin");
        let key0 = finding_key(&d0);
        let (shrunk, _) =
            minimize(orig, Judge::InProcess(t), 40, Some(&key0), &|_| ()).await;
        assert!(
            shrunk.len() < orig.len(),
            "minimize did not shrink `{orig}` -> `{shrunk}`"
        );
        let d1 = check(&shrunk, t).await.expect("minimized must still diverge");
        assert_eq!(finding_key(&d1), key0, "minimized changed key: `{shrunk}`");
    }

    #[test]
    fn corpus_load_keys_by_filename_prefix() {
        let dir = tempfile::tempdir().expect("tempdir");
        let pin = "// minimized:\ni64:1\n";
        let corpus = Corpus::load(dir.path());
        assert!(corpus.record_typeflip(pin, "retype#1", "mismatch", None));
        let reloaded = Corpus::load(dir.path());
        assert!(!reloaded.record_typeflip(pin, "retype#1", "mismatch", None));
        assert!(reloaded.record_typeflip(pin, "widen#2", "other", None));
    }

    #[test]
    fn recorded_contained_records_both_containment_kinds() {
        let (ra, rb) = Pair::Engine.runs().unwrap();
        let make = |ca, cb| {
            let mut o =
                Oracle::new("i64:1", OracleTier::Exact, Duration::from_secs(1), None);
            o.runs = vec![(ra, Outcome::Timeout(ca)), (rb, Outcome::Timeout(cb))];
            o.recorded()
        };
        let budget = make(Containment::ActivationBudget, Containment::ActivationBudget);
        let deadline = make(Containment::Deadline, Containment::Deadline);
        assert_eq!(budget.verdict, Verdict::Contained);
        assert_eq!(budget.why.as_deref(), Some("ActivationBudget/ActivationBudget"));
        assert_eq!(deadline.why.as_deref(), Some("Deadline/Deadline"));
        assert_eq!(budget.to_string().parse::<Recorded>().ok(), Some(budget.clone()));
        assert_ne!(budget, deadline);
        let manifest = format!("{budget}\tpin.gx\n");
        let r = Regression {
            regressions: Vec::new(),
            verdicts: vec![("pin.gx".to_string(), deadline)],
        };
        assert_eq!(
            outcome_mismatches(&manifest, &r),
            [
                "changed outcome: pin.gx: contained\tActivationBudget/ActivationBudget -> contained\tDeadline/Deadline"
            ]
        );
    }

    /// How much fusion a probe demands under the JIT, beyond value
    /// agreement. Value agreement alone cannot distinguish "fused
    /// correctly" from "silently never fused".
    #[derive(Clone, Copy, PartialEq)]
    enum Fuse {
        /// No fusion assertion: value agreement only.
        No,
        /// At least one region fused. An auxiliary region can satisfy
        /// this while the construct under test node-walks; use `Clean`
        /// when the whole program is expected to fuse.
        Some,
        /// `fused > 0` and no real blocker: the only tolerated failed
        /// entries are the ancestor noise ("the node-walk computes" for
        /// the Module/Bind wrappers above the fused region).
        Clean,
    }

    async fn check_jit(code: &str, fuse: Fuse) {
        let t = Duration::from_secs(10);
        let (interp, (jit, stats)) = tokio::join!(
            run_program(code, Mode::Interp, t),
            run_program_with_stats(code, Mode::Jit, t),
        );
        assert!(
            matches!(interp, Outcome::Trace(_)),
            "probe `{code}` did not run: {}",
            render(&interp)
        );
        assert!(
            interp.agrees_with(&jit),
            "Interp vs Jit disagree for `{code}`: {interp:?} vs {jit:?}"
        );
        if fuse == Fuse::No {
            return;
        }
        let stats =
            stats.unwrap_or_else(|| panic!("the runtime answered no stats: {jit:?}"));
        let why: String = stats
            .failed
            .iter()
            .map(|failure| format!("\n  {:?}: {}", failure.id, failure.reason))
            .collect();
        assert!(
            stats.fused > 0,
            "expected `{code}` to fuse under the JIT but no region \
             compiled (attempted={}); failures:{why}",
            stats.attempted,
        );
        if fuse == Fuse::Clean {
            for failure in &stats.failed {
                let id = failure.id;
                let reason = &failure.reason;
                // Structural noise, not coverage gaps: the ancestor
                // wrappers, a `mod` statement, a function-valued let, and
                // a fn-typed call site whose instance body fuses.
                assert!(
                    reason.contains("the node-walk computes")
                        || reason.contains("module statement is structure")
                        || reason.contains("function-valued let")
                        || reason.contains("not discovered")
                        || reason.contains("no static callee"),
                    "expected `{code}` to fuse cleanly under the JIT \
                     but {id:?} hit a real blocker: {reason}"
                );
            }
        }
    }

    async fn agree(code: &str) {
        check_jit(code, Fuse::No).await
    }

    /// [`agree`] + at least one region fused.
    async fn agree_fused(code: &str) {
        check_jit(code, Fuse::Some).await
    }

    /// [`agree_fused`] + nothing but ancestor noise refused. Prefer this
    /// for new probes.
    async fn agree_fused_clean(code: &str) {
        check_jit(code, Fuse::Clean).await
    }

    /// `#[tail_recursive]` over a body that does not fuse runs on the
    /// node-walk and is refused by the JIT, which alone builds the loop:
    /// the oracle records nothing.
    #[tokio::test(flavor = "multi_thread")]
    async fn tail_recursive_loop_is_the_jits() {
        // any budget stops the runaway; a small one stops it soon
        let budget = Some(2_000);
        let hang_guard = Duration::from_secs(300);
        for code in [
            "{ #[tail_recursive] let rec f = |n: i64, acc: i64| -> i64 \
             select n { 0 => acc, _ => f(n - 1, *(&acc) + 1) }; f(10, 0) }",
            // the node-walk's run is a runaway the activation budget stops
            "{ #[tail_recursive] let rec f = |n: i64, acc: i64| -> i64 \
             select n { -1 => acc, _ => f(n, *(&acc)) }; f(0, 0) }",
        ] {
            let r = judged(code, hang_guard, budget).await;
            assert!(matches!(r, CheckOutcome::Agree(_)), "{code}: {r:?}");
        }
        let runaway = "{ #[tail_recursive] let rec f = |n: i64, acc: i64| -> i64 \
                       select n { -1 => acc, _ => f(n, *(&acc)) }; f(0, 0) }";
        let opts = RunOpts { activations: budget, ..RunOpts::default() };
        let o = run_subject(
            runaway,
            Mode::Interp,
            Route::InLanguage,
            SessionImage::None,
            hang_guard,
            opts,
        )
        .await
        .outcome;
        assert!(matches!(o, Outcome::Timeout(Containment::ActivationBudget)), "{o:?}");
    }

    /// Each engine's watched run is owed, runs to a trace (a session that
    /// found no binding to watch fails a run that traced), and agrees
    /// with the run alone.
    #[tokio::test(flavor = "multi_thread", worker_threads = 2)]
    async fn a_watched_run_agrees_with_the_run_alone() {
        let code = "{ let x = i64:41; let y = x + i64:1; y }";
        let budget = Duration::from_secs(60);
        let opts = RunOpts { watched: true, ..RunOpts::default() };
        let (i, none) = (Route::InLanguage, SessionImage::None);
        let watched = run_subject(code, Mode::Interp, i, none, budget, opts).await;
        assert!(matches!(watched.outcome, Outcome::Trace(_)), "{:?}", watched.outcome);
        let pairs = comparisons(code, false);
        for mode in [Mode::Interp, Mode::Jit] {
            assert!(pairs.contains(&Pair::Watched(mode)), "{pairs:?}")
        }
        let r = judged(code, budget, None).await;
        assert!(matches!(r, CheckOutcome::Agree(_)), "{r:?}");
    }

    #[tokio::test(flavor = "multi_thread", worker_threads = 2)]
    async fn jit_scalar_probes() {
        agree_fused("{ let x = i64:5; x * i64:3 }").await;
        agree_fused("{ let x = i64:5; let y = i64:2; (x + y) * (x - y) }").await;
        // div-by-zero bottoms at runtime inside the compiled kernel
        agree_fused("i64:10 / i64:0").await;
        agree_fused("{ let a = i64:7; a > i64:3 && a < i64:10 }").await;
        agree_fused("f64:3.0 + f64:1.0").await;
        // a cast
        agree_fused_clean("cast<f64>(i64:7)$ + f64:1.0").await;
        // the inner block reads `outer`, a scalar kernel param
        agree_fused("{ let outer = i64:100; { let t = outer - i64:1; t * i64:2 } }")
            .await;
        agree_fused("{ let a = i64:9; { let b = a * i64:2; b + a } }").await;
    }

    /// `?`/`$` unwrap and builtin call emission. The generated sweep
    /// produces neither construct.
    #[tokio::test(flavor = "multi_thread", worker_threads = 2)]
    async fn jit_qop_dyncall_probes() {
        // scalar-success `$`
        agree_fused("{ let a = [i64:1, i64:2, i64:3]; a[0]$ + a[1]$ }").await;
        // out-of-bounds bottoms at runtime
        agree_fused("{ let a = [i64:1]; a[5]$ }").await;
        agree_fused(r#"{ let m = {"a" => i64:7}; m{"a"}$ + i64:1 }"#).await;
        // value-shape success `$`
        agree_fused("{ let a = [duration:1.s]; a[0]$ }").await;
        agree_fused(r#"{ let s = "hello"; str::len(s) }"#).await;
        agree_fused(r#"{ let s = "hello"; str::len(s) + i64:1 }"#).await;
        // string return
        agree_fused(r#"{ let s = "abc"; str::to_upper(s) }"#).await;
        // composite-success `$`
        agree_fused("{ let a = [i64:1, i64:2, i64:3]; a[1..]$ }").await;
        agree_fused("{ let a = [i64:1, i64:2, i64:3]; let x = a[1..]; x$ }").await;
        agree_fused("{ let t = [(i64:1, i64:2)]; t[0]$ }").await;
    }

    /// `select` emission: literal arms, scrutinee binds, guards (one
    /// bottoming at runtime), null/Nullable type predicates in both arm
    /// orders, variant payload binds, a computed scrutinee, nested select.
    #[tokio::test(flavor = "multi_thread", worker_threads = 2)]
    async fn jit_select_probes() {
        agree_fused(
            "{ let x = i64:7; select x { i64:0 => i64:100, \
             i64:7 => i64:200, _ => i64:1 } }",
        )
        .await;
        agree_fused("{ let x = i64:5; select x { i64:0 => i64:100, n => n * i64:2 } }")
            .await;
        agree_fused(
            "{ let x = i64:3; select x { n if n > i64:10 => n, \
             n => n + i64:1 } }",
        )
        .await;
        agree_fused(
            "{ let x = i64:42; select x { n if n > i64:10 => n * i64:2, \
             n => n } }",
        )
        .await;
        // a guard that bottoms at runtime does not match
        agree_fused(
            "{ let x = i64:9; select x { n if n / i64:0 == i64:1 => i64:1, \
             m => m } }",
        )
        .await;
        // nullable scrutinee, both arm orders, both runtime values
        agree_fused(
            "{ let v: [i64, null] = null; select v { i64 as _ => i64:1, \
             null as _ => i64:0 } }",
        )
        .await;
        agree_fused(
            "{ let v: [i64, null] = null; select v { null as _ => i64:0, \
             i64 as _ => i64:1 } }",
        )
        .await;
        agree_fused(
            "{ let v: [i64, null] = i64:42; select v { i64 as _ => i64:1, \
             null as _ => i64:0 } }",
        )
        .await;
        agree_fused(
            "{ let v: [i64, null] = i64:42; select v { null as _ => i64:0, \
             i64 as _ => i64:1 } }",
        )
        .await;
        // nullable result
        agree_fused(
            "{ let v: [i64, null] = i64:42; select v { i64 as _ => i64:1, \
             null as _ => null } }",
        )
        .await;
        agree_fused(
            "{ let v: [`Add(i64), `Neg] = `Add(i64:3); \
             select v { `Add(n) => n + i64:1, `Neg => i64:0 } }",
        )
        .await;
        agree_fused(
            "{ let v: [`Add(i64), `Neg] = `Neg; \
             select v { `Add(n) => n + i64:1, `Neg => i64:0 } }",
        )
        .await;
        // computed scrutinee, evaluated once
        agree_fused(
            "{ let x = i64:5; select (x * i64:2) { i64:10 => i64:1, \
             _ => i64:0 } }",
        )
        .await;
        // bottom scrutinee with an irrefutable final arm
        agree_fused("{ let x = i64:0; select (i64:10 / x) { n => n + i64:1 } }").await;
        // bool-literal pair
        agree_fused("{ let b = true; select b { true => i64:1, false => i64:0 } }").await;
        agree_fused("{ let b = false; select b { true => i64:1, false => i64:0 } }")
            .await;
        agree_fused(r#"{ let x = i64:1; select x { i64:0 => "zero", _ => "other" } }"#)
            .await;
        agree_fused(
            "{ let x = i64:5; select (select x { i64:0 => i64:1, \
             n => n + i64:1 }) { i64:6 => i64:100, m => m } }",
        )
        .await;
    }

    /// String interpolation and checked arithmetic. Checked overflow /
    /// div-by-zero is a catchable error value, never bottom.
    #[tokio::test(flavor = "multi_thread", worker_threads = 2)]
    async fn jit_string_checked_probes() {
        agree_fused(r#"{ let x = i64:7; "x is [x]" }"#).await;
        agree_fused(r#"{ let a = "foo"; let b = i64:2; "[a]-[b]!" }"#).await;
        agree_fused(r#"{ let a = "foo"; let b = "bar"; "[a][b]" }"#).await;
        agree_fused(r#"{ let f = f64:1.5; let b = true; "f=[f] b=[b]" }"#).await;
        agree_fused(r#""n=[i64:42]""#).await;
        // a non-scalar part: the interpolation node-walks
        agree(r#"{ let a = [i64:1, i64:2]; "e=[a[0]]" }"#).await;
        agree_fused("{ let x = i64:5; (x +? i64:3)$ }").await;
        agree_fused("{ let x = i64:10; (x -? i64:3)$ * (i64:2 *? i64:3)$ }").await;
        agree_fused("{ let x = i64:10; (x %? i64:3)$ }").await;
        // overflow yields the ArithError value
        agree_fused("i64:9223372036854775807 +? i64:1").await;
        agree_fused("is_err(i64:9223372036854775807 +? i64:1)").await;
        // checked div0 flows as an error value
        agree_fused("is_err(i64:0 /? i64:0)").await;
        // overflow through `$` drops: bottom
        agree_fused("(i64:9223372036854775807 +? i64:1)$").await;
        // checked arith inside a select
        agree_fused(
            "{ let x = i64:6; select (x +? i64:1) { i64 as n => n * i64:2, \
             _ => i64:0 } }",
        )
        .await;
        // a may-bottom interpolated part
        agree_fused_clean(r#"{ let x = i64:5; "v=[(x +? i64:1)$]" }"#).await;
    }

    /// Composite lets and accessors fuse as one region.
    #[tokio::test(flavor = "multi_thread", worker_threads = 2)]
    async fn jit_composite_probes() {
        agree_fused("{ let t = (i64:1, i64:2); t.0 + t.1 }").await;
        agree_fused("{ let s = { a: i64:4, b: i64:5 }; s.a + s.b }").await;
    }

    /// Inline `array::map` emission.
    #[tokio::test(flavor = "multi_thread", worker_threads = 2)]
    async fn jit_map_probes() {
        agree_fused_clean(
            "{ let a = [i64:1, i64:2, i64:3]; array::map(a, |x| x * i64:2) }",
        )
        .await;
        // composite out
        agree_fused_clean(
            "{ let a = [i64:1, i64:2]; array::map(a, |x| (x, x * i64:2)) }",
        )
        .await;
        // composite element
        agree_fused_clean(
            "{ let a = [(i64:1, i64:2), (i64:3, i64:4)]; \
             array::map(a, |p| p.0 + p.1) }",
        )
        .await;
        // nullable out
        agree_fused_clean(
            "{ let a = [i64:1, i64:2]; \
             array::map(a, |x| select x { i64:1 => i64:10, _ => null }) }",
        )
        .await;
        // capture
        agree_fused_clean(
            "{ let k = i64:10; let a = [i64:1, i64:2]; \
             array::map(a, |x| x * k) }",
        )
        .await;
        // nested map-in-map
        agree_fused_clean(
            "{ let a = [[i64:1, i64:2], [i64:3]]; \
             array::map(a, |row| array::map(row, |x| x + i64:1)) }",
        )
        .await;
        agree_fused_clean(r#"{ let a = [i64:1, i64:2]; array::map(a, |x| "v[x]") }"#)
            .await;
        // qop in the body
        agree_fused_clean("{ let a = [i64:1, i64:2]; array::map(a, |x| (x +? i64:1)$) }")
            .await;
        // owned input array
        agree_fused_clean(
            "{ let a = [i64:1, i64:2, i64:3]; array::map((a[1..])$, |x| x) }",
        )
        .await;
        // destructured callback
        agree_fused_clean("{ let a = [(i64:1, i64:2)]; array::map(a, |(k, v)| k + v) }")
            .await;
    }

    /// Inline `array::filter` emission. A may-bottom predicate de-fuses
    /// at build time: there is no runtime keep-vs-drop answer for it.
    #[tokio::test(flavor = "multi_thread", worker_threads = 2)]
    async fn jit_filter_probes() {
        agree_fused_clean(
            "{ let a = [i64:1, i64:2, i64:3, i64:4]; \
             array::filter(a, |x| x > i64:2) }",
        )
        .await;
        agree_fused_clean("{ let a = [true, false, true]; array::filter(a, |x| x) }")
            .await;
        // composite element
        agree_fused_clean(
            "{ let a = [(i64:1, i64:2), (i64:3, i64:1)]; \
             array::filter(a, |p| p.0 > p.1) }",
        )
        .await;
        agree_fused_clean(
            "{ let k = i64:2; let a = [i64:1, i64:2, i64:3]; \
             array::filter(a, |x| x > k) }",
        )
        .await;
        agree_fused_clean(
            "{ let a = [i64:1, i64:2, i64:3]; \
             array::filter(a, |x| select x { i64:2 => false, _ => true }) }",
        )
        .await;
        // statically may-bottom predicate with no zero present
        agree_fused_clean(
            "{ let a = [i64:1, i64:5, i64:20]; \
             array::filter(a, |x| i64:10 / x > i64:1) }",
        )
        .await;
        // with an actual 0 the output never fires in any mode
        agree_fused_clean(
            "{ let a = [i64:0, i64:1, i64:5]; \
             array::filter(a, |x| i64:10 / x > i64:1) }",
        )
        .await;
        // string element
        agree_fused_clean(r#"{ let a = ["aa", "b"]; array::filter(a, |s| s == "aa") }"#)
            .await;
        // owned input array
        agree_fused_clean(
            "{ let a = [i64:1, i64:2, i64:3]; \
             array::filter((a[1..])$, |x| x > i64:1) }",
        )
        .await;
        // destructured predicate
        agree_fused_clean(
            "{ let a = [(i64:1, i64:2)]; array::filter(a, |(k, v)| k < v) }",
        )
        .await;
    }

    /// Inline `array::fold` emission. A may-bottom init or body
    /// de-fuses at build time.
    #[tokio::test(flavor = "multi_thread", worker_threads = 2)]
    async fn jit_fold_probes() {
        agree_fused_clean(
            "{ let a = [i64:1, i64:2, i64:3, i64:4]; \
             array::fold(a, i64:0, |acc, x| acc + x) }",
        )
        .await;
        agree_fused_clean(
            "{ let k = i64:2; let a = [i64:1, i64:2, i64:3]; \
             array::fold(a, k * i64:10, |acc, x| acc + x * k) }",
        )
        .await;
        // composite element
        agree_fused_clean(
            "{ let a = [(i64:1, i64:2), (i64:3, i64:4)]; \
             array::fold(a, i64:0, |acc, p| acc + p.0 * p.1) }",
        )
        .await;
        agree_fused_clean(
            "{ let a = [i64:1, i64:2, i64:3]; \
             array::fold(a, i64:0, |acc, x| \
               select x { i64:2 => acc, _ => acc + x }) }",
        )
        .await;
        // outer binding with the same name as the acc, used as the init
        agree_fused_clean(
            "{ let acc = i64:100; let a = [i64:1, i64:2]; \
             array::fold(a, acc, |acc, x| acc + x) }",
        )
        .await;
        // HOF call in operand position
        agree_fused_clean(
            "{ let k = i64:100; let a = [i64:1, i64:2]; \
             k + array::fold(a, i64:0, |acc, x| acc + x) }",
        )
        .await;
        // HOF in a select arm
        agree_fused_clean(
            "{ let a = [i64:1, i64:2]; let x = i64:1; \
             select x { \
               i64:1 => array::fold(a, i64:0, |acc, y| acc + y), \
               _ => i64:0 } }",
        )
        .await;
        // HOF as an array-literal element
        agree_fused_clean(
            "{ let a = [i64:1, i64:2]; \
             [array::fold(a, i64:0, |acc, x| acc + x), i64:5] }",
        )
        .await;
        // statically may-bottom body: de-fuses
        agree_fused_clean(
            "{ let a = [i64:1, i64:2]; \
             array::fold(a, i64:100, |acc, x| acc / x) }",
        )
        .await;
        // statically may-bottom init
        agree_fused_clean(
            "{ let n = i64:2; let a = [i64:1, i64:2]; \
             array::fold(a, i64:10 / n, |acc, x| acc + x) }",
        )
        .await;
        // string accumulator
        agree_fused_clean(
            r#"{ let a = [i64:1, i64:2]; array::fold(a, "", |acc, x| "[acc][x]") }"#,
        )
        .await;
        // owned input array
        agree_fused_clean(
            "{ let a = [i64:1, i64:2, i64:3]; \
             array::fold((a[1..])$, i64:0, |acc, x| acc + x) }",
        )
        .await;
        // destructured callback
        agree_fused_clean(
            "{ let a = [(i64:1, i64:2)]; \
             array::fold(a, i64:0, |acc, (k, v)| acc + k * v) }",
        )
        .await;
    }

    /// Inline `array::flat_map` emission.
    #[tokio::test(flavor = "multi_thread", worker_threads = 2)]
    async fn jit_flat_map_probes() {
        // scalar element, fresh array body
        agree_fused_clean(
            "{ let a = [i64:1, i64:2]; \
             array::flat_map(a, |x| [x, x * i64:10]) }",
        )
        .await;
        // composite element flattened to its fields
        agree_fused_clean(
            "{ let a = [(i64:1, i64:2), (i64:3, i64:4)]; \
             array::flat_map(a, |p| [p.0, p.1]) }",
        )
        .await;
        // capture
        agree_fused_clean(
            "{ let k = i64:2; let a = [i64:1, i64:2]; \
             array::flat_map(a, |x| [x * k]) }",
        )
        .await;
        // borrowed body source, cloned per iteration
        agree_fused_clean(
            "{ let b = [i64:9]; let a = [i64:1, i64:2]; \
             array::flat_map(a, |x| b) }",
        )
        .await;
        // owned input array
        agree_fused_clean(
            "{ let a = [i64:1, i64:2, i64:3]; \
             array::flat_map((a[1..])$, |x| [x]) }",
        )
        .await;
        // destructured callback
        agree_fused_clean(
            "{ let a = [(i64:1, i64:2)]; \
             array::flat_map(a, |(k, v)| [k, v]) }",
        )
        .await;
    }

    /// Cross-kernel lambda calls: callee kernels, closure-converted
    /// captures, self-recursion and the tail rebind-and-jump.
    #[tokio::test(flavor = "multi_thread", worker_threads = 2)]
    async fn jit_lambda_call_probes() {
        agree_fused_clean("{ let f = |x: i64| x * i64:2; f(i64:21) }").await;
        agree_fused_clean("{ let f = |x: i64| x + i64:1; f(i64:1) + f(i64:2) }").await;
        // scalar capture, closure-converted
        agree_fused_clean("{ let k = i64:10; let f = |x: i64| x * k; f(i64:4) }").await;
        agree_fused_clean("{ let f = |x: f64| x * f64:2.5; f(f64:4.0) }").await;
        // composite arg, owned caller-side
        agree_fused_clean(
            "{ let f = |a: Array<i64>| a[i64:0]$ + a[i64:1]$; \
             f([i64:1, i64:2, i64:3]) }",
        )
        .await;
        // HOF inside the callee body
        agree_fused_clean(
            "{ let f = |a: Array<i64>| \
               array::fold(a, i64:0, |acc, x| acc + x); \
             f([i64:1, i64:2, i64:3]) }",
        )
        .await;
        // labeled arg, explicit and defaulted
        agree_fused_clean(
            "{ let f = |#k: i64 = i64:5, x: i64| x + k; \
             f(#k: i64:3, i64:2) + f(i64:2) }",
        )
        .await;
        // nullable return from a select body
        agree_fused_clean(
            "{ let f = |x: i64| -> [i64, null] \
               select x { i64:0 => null, _ => x }; \
             f(i64:5) }",
        )
        .await;
        // self-recursion: native recursion
        agree_fused_clean(
            "{ let rec f = |n: i64| -> i64 \
               select n { i64:0 => i64:0, _ => n + f(n - i64:1) }; \
             f(i64:10) }",
        )
        .await;
        // double recursion
        agree_fused_clean(
            "{ let rec fib = |n: i64| -> i64 \
               select n { i64:0 => i64:0, i64:1 => i64:1, \
               _ => fib(n - i64:1) + fib(n - i64:2) }; \
             fib(i64:15) }",
        )
        .await;
        // tail recursion: a native loop; depth kept stack-safe for the
        // node-walk (the fused-only probe below runs it at 5M)
        agree_fused_clean(
            "{ let rec lp = |n: i64, acc: i64| -> i64 \
               select n { i64:0 => acc, _ => lp(n - i64:1, acc + n) }; \
             lp(i64:500, i64:0) }",
        )
        .await;
        // tail recursion with a capture: the capture slot is loop-invariant
        agree_fused_clean(
            "{ let k = i64:3; let rec f = |n: i64| -> i64 \
               select n { i64:0 => k, _ => f(n - i64:1) }; \
             f(i64:4) }",
        )
        .await;
        // shadowed lambda name: f2's body calls the outer f; de-fuses
        agree_fused_clean(
            "{ let f = |x: i64| -> i64 x + i64:1; \
             let f = |n: i64| -> i64 f(n) * i64:2; f(i64:3) }",
        )
        .await;
        // lambda call inside a HOF callback body
        agree_fused_clean(
            "{ let f = |x: i64| x * i64:2; let a = [i64:1, i64:2]; \
             array::map(a, |x| f(x)) }",
        )
        .await;
    }

    /// `code` under the JIT with its fusion stats, holding as many
    /// activations as it reaches whatever budget the process set.
    async fn run_deep(code: &str, timeout: Duration) -> (Outcome, Option<FusionStats>) {
        let opts =
            RunOpts { stats: true, activations: Some(u64::MAX), ..RunOpts::default() };
        let run = run_subject(
            code,
            Mode::Jit,
            Route::InLanguage,
            SessionImage::None,
            timeout,
            opts,
        )
        .await;
        (run.outcome, run.stats)
    }

    /// A 5M-deep tail recursion is only runnable as the compiled
    /// rebind-and-jump loop (the node-walk overflows around ~50k), so
    /// only Jit runs; `fused > 0` pins that the loop compiled.
    #[tokio::test(flavor = "multi_thread", worker_threads = 2)]
    async fn jit_deep_tail_probe() {
        let code = "{ let rec lp = |n: i64, acc: i64| -> i64 \
                     select n { i64:0 => acc, _ => lp(n - i64:1, acc + n) }; \
                     lp(i64:5000000, i64:0) }";
        let (out, stats) = run_deep(code, Duration::from_secs(30)).await;
        let stats =
            stats.unwrap_or_else(|| panic!("the runtime answered no stats: {out:?}"));
        assert!(
            stats.fused > 0,
            "deep tail probe did not fuse (attempted={}): {:?}",
            stats.attempted,
            stats.failed,
        );
        let expected = Outcome::single(Value::I64(12_500_002_500_000));
        assert!(
            out.agrees_with(&expected),
            "deep tail loop produced {out:?}, expected {expected:?}"
        );
    }

    /// Depth is bounded by memory, not a counter: a 2M-deep non-tail
    /// recursion re-enters through the spill thunk inside the red zone.
    #[tokio::test(flavor = "multi_thread", worker_threads = 2)]
    async fn jit_deep_nontail_probe() {
        let code = "{ let rec f = |n: i64| -> i64 \
                     select n { i64:0 => i64:0, _ => n + f(n - i64:1) }; \
                     f(i64:2000000) }";
        let (out, stats) = run_deep(code, Duration::from_secs(60)).await;
        let stats =
            stats.unwrap_or_else(|| panic!("the runtime answered no stats: {out:?}"));
        assert!(
            stats.fused > 0,
            "deep non-tail probe did not fuse (attempted={}): {:?}",
            stats.attempted,
            stats.failed,
        );
        let expected = Outcome::single(Value::I64(2_000_001_000_000));
        assert!(
            out.agrees_with(&expected),
            "deep non-tail recursion produced {out:?}, expected {expected:?}"
        );
    }

    /// Destructured `|(k, v)|` callbacks.
    #[tokio::test(flavor = "multi_thread", worker_threads = 2)]
    async fn jit_destructure_probes() {
        // mixed-prim leaves
        agree_fused_clean(
            "{ let a = [(i64:1, f64:2.5), (i64:3, f64:0.5)]; \
             array::map(a, |(k, v)| v) }",
        )
        .await;
        // sparse leaves: `_` positions get no bind
        agree_fused_clean(
            "{ let a = [(i64:1, i64:2), (i64:3, i64:4)]; \
             array::map(a, |(k, _)| k * i64:10) }",
        )
        .await;
        // find with a destructured predicate yields the whole tuple
        agree_fused_clean(
            "{ let a = [(i64:1, i64:2), (i64:3, i64:1)]; \
             array::find(a, |(k, v)| k > v) }",
        )
        .await;
        // 3-leaf tuple through fold
        agree_fused_clean(
            "{ let a = [(i64:1, i64:2, i64:3), (i64:4, i64:5, i64:6)]; \
             array::fold(a, i64:0, |acc, (x, y, z)| acc + x * y + z) }",
        )
        .await;
        // composite leaf
        agree_fused_clean(
            "{ let a = [((i64:1, i64:2), i64:3)]; \
             array::map(a, |(p, x)| x) }",
        )
        .await;
    }

    /// Inline `array::filter_map` emission.
    #[tokio::test(flavor = "multi_thread", worker_threads = 2)]
    async fn jit_filter_map_probes() {
        // keep evens doubled
        agree_fused_clean(
            "{ let a = [i64:1, i64:2, i64:3, i64:4]; \
             array::filter_map(a, |x| \
               select x % i64:2 { i64:0 => `Keep(x * i64:10), _ => null }) }",
        )
        .await;
        // capture
        agree_fused_clean(
            "{ let k = i64:2; let a = [i64:1, i64:2, i64:3]; \
             array::filter_map(a, |x| \
               select x { i64:2 => `Keep(x * k), _ => null }) }",
        )
        .await;
        // composite element
        agree_fused_clean(
            "{ let a = [(i64:1, i64:2)]; \
             array::filter_map(a, |p| \
               select p.0 { i64:1 => `Keep(p.1), _ => null }) }",
        )
        .await;
        // owned input array
        agree_fused_clean(
            "{ let a = [i64:1, i64:2, i64:3]; \
             array::filter_map((a[1..])$, |x| \
               select x { i64:2 => `Keep(x), _ => null }) }",
        )
        .await;
    }

    /// Inline `array::find` emission: early exit, `Nullable<elem>`
    /// result; a may-bottom predicate de-fuses at build.
    #[tokio::test(flavor = "multi_thread", worker_threads = 2)]
    async fn jit_find_probes() {
        // found
        agree_fused_clean(
            "{ let a = [i64:1, i64:5, i64:3]; \
             array::find(a, |x| x > i64:2) }",
        )
        .await;
        // not found
        agree_fused_clean("{ let a = [i64:1, i64:2]; array::find(a, |x| x > i64:9) }")
            .await;
        // composite element
        agree_fused_clean(
            "{ let a = [(i64:1, i64:2), (i64:3, i64:1)]; \
             array::find(a, |p| p.0 > p.1) }",
        )
        .await;
        // may-bottom predicate: de-fuses
        agree_fused_clean(
            "{ let a = [i64:1, i64:5]; \
             array::find(a, |x| i64:10 / x > i64:4) }",
        )
        .await;
        // owned input array
        agree_fused_clean(
            "{ let a = [i64:1, i64:2, i64:3]; \
             array::find((a[1..])$, |x| x > i64:1) }",
        )
        .await;
    }

    /// Inline `array::find_map` emission.
    #[tokio::test(flavor = "multi_thread", worker_threads = 2)]
    async fn jit_find_map_probes() {
        // found: first even, doubled
        agree_fused_clean(
            "{ let a = [i64:1, i64:2, i64:3]; \
             array::find_map(a, |x| \
               select x % i64:2 { i64:0 => x * i64:10, _ => null }) }",
        )
        .await;
        // not found
        agree_fused_clean(
            "{ let a = [i64:1, i64:3]; \
             array::find_map(a, |x| \
               select x % i64:2 { i64:0 => x, _ => null }) }",
        )
        .await;
        // owned input array
        agree_fused_clean(
            "{ let a = [i64:1, i64:2, i64:3]; \
             array::find_map((a[1..])$, |x| \
               select x { i64:2 => x, _ => null }) }",
        )
        .await;
    }

    /// Fresh-producer arrays (literals, slices, inlined-HOF results)
    /// feed the loop scaffolds directly; HOF-of-HOF args fuse as
    /// multi-loop single kernels.
    #[tokio::test(flavor = "multi_thread", worker_threads = 2)]
    async fn jit_owned_input_probes() {
        // array literal as the direct argument
        agree_fused_clean("array::map([i64:1, i64:2, i64:3], |x| x * i64:2)").await;
        // filter over an inlined map: two loops, one kernel
        agree_fused_clean(
            "{ let a = [i64:1, i64:2, i64:3]; \
             array::filter(array::map(a, |x| x * i64:2), |x| x > i64:2) }",
        )
        .await;
        // fold over an inlined map
        agree_fused_clean(
            "{ let a = [i64:1, i64:2, i64:3]; \
             array::fold(array::map(a, |x| x * x), i64:0, |acc, x| acc + x) }",
        )
        .await;
        // find over an inlined filter
        agree_fused_clean(
            "{ let a = [i64:1, i64:2, i64:3, i64:4]; \
             array::find(array::filter(a, |x| x % i64:2 == i64:0), \
               |x| x > i64:2) }",
        )
        .await;
        // init's output into flat_map
        agree_fused_clean("array::flat_map(array::init(i64:3, |i| i), |x| [x, x])").await;
        // the outer map's body bottom-aborts mid-loop while the inner
        // map's result is adopted: the pending cleanup must free it
        agree_fused_clean(
            "{ let a = [i64:9223372036854775807, i64:1]; \
             array::map(array::map(a, |x| x), |x| (x +? i64:1)$) }",
        )
        .await;
    }

    /// Inline `array::init` emission.
    #[tokio::test(flavor = "multi_thread", worker_threads = 2)]
    async fn jit_init_probes() {
        agree_fused_clean("array::init(i64:4, |i| i * i)").await;
        agree_fused_clean("array::init(i64:3, |i| (i, i + i64:1))").await;
        agree_fused_clean("{ let k = i64:10; array::init(i64:3, |i| i * k) }").await;
        agree_fused_clean("{ let n = i64:2; array::init(n + i64:1, |i| i) }").await;
        // negative n clamps to the empty array
        agree_fused_clean("array::init(i64:0 - i64:2, |i| i)").await;
        // may-bottom n: de-fuses
        agree_fused_clean("{ let d = i64:2; array::init(i64:4 / d, |i| i) }").await;
    }

    /// Broad differential sweep over generated programs: Interp and Jit
    /// must agree on every one. Deterministic seed.
    #[tokio::test(flavor = "multi_thread", worker_threads = 4)]
    async fn jit_generated_sweep() {
        use crate::{generate::gen_program, mutate::Rng};
        let t = Duration::from_secs(10);
        let mut rng = Rng::new(0xD17EC7);
        let mut fused = 0usize;
        let mut dropped = 0usize;
        for _ in 0..120 {
            let code = gen_program(&mut rng);
            let tier = oracle_tier(&code);
            let mut oracle = Oracle::new(&code, tier, t, None);
            let ((), (_, stats)) = tokio::join!(
                oracle.make(&[Pair::Engine]),
                run_program_with_stats(&code, Mode::Jit, t),
            );
            fused += stats.map_or(0, |s| s.fused);
            match oracle.settle(Pair::Engine).await {
                Settled::Agree => (),
                Settled::Drop => dropped += 1,
                Settled::Harness(e) => panic!("harness failure for `{code}`: {e}"),
                Settled::Diverge(pair, a, b) => {
                    panic!("{pair:?} diverge for `{code}`: {a:?} vs {b:?}")
                }
            }
        }
        eprintln!("sweep: {fused} regions fused across 120 programs ({dropped} dropped)");
    }

    /// Every hand seed passes the check: a refused seed only ever seeds
    /// compile errors.
    #[tokio::test(flavor = "multi_thread", worker_threads = 4)]
    async fn hand_seeds_check() {
        let t = Duration::from_secs(30);
        let mut refused = Vec::new();
        for seed in corpus::SEEDS {
            if let Err(e) = check_only(seed, t).await {
                refused.push(format!("{seed}\n{e}"));
            }
        }
        assert!(refused.is_empty(), "hand seeds refused:\n{}", refused.join("\n\n"));
    }

    /// A generated filter_map callback that keeps a payload as
    /// `` `Keep(..) `` passes the check.
    #[tokio::test(flavor = "multi_thread", worker_threads = 4)]
    async fn generated_keep_bodies_check() {
        let mut rng = mutate::Rng::new(0x4ee9);
        let keeps: Vec<String> =
            std::iter::repeat_with(|| generate::gen_program(&mut rng))
                .take(20_000)
                .filter(|p| p.contains("=> `Keep("))
                .take(8)
                .collect();
        assert_eq!(keeps.len(), 8);
        let mut refused = Vec::new();
        for p in &keeps {
            if let Err(e) = check_only(p, Duration::from_secs(30)).await {
                refused.push(format!("{p}\n{e}"));
            }
        }
        assert!(refused.is_empty(), "refused:\n{}", refused.join("\n\n"));
    }

    /// Generated programs that mint a reference in a select arm or a
    /// callback slot pass the check and agree across modes.
    #[tokio::test(flavor = "multi_thread", worker_threads = 4)]
    async fn generated_minted_refs_agree() {
        let mut rng = mutate::Rng::new(0x3ef5);
        let cfg = generate::GenCfg::default();
        let (mut arm, mut slot) = (Vec::new(), Vec::new());
        for _ in 0..20_000 {
            if arm.len() == 4 && slot.len() == 4 {
                break;
            }
            let (p, s) = generate::gen_program_stats(&cfg, &mut rng);
            if s.ref_in_arm && arm.len() < 4 {
                arm.push(p);
            } else if s.ref_in_slot && slot.len() < 4 {
                slot.push(p);
            }
        }
        assert_eq!((arm.len(), slot.len()), (4, 4));
        let minted = arm.iter().chain(&slot);
        let t = Duration::from_secs(30);
        let mut failed = Vec::new();
        for p in minted {
            if let Err(e) = check_only(p, t).await {
                failed.push(format!("{p}\nrefused: {e}"));
            } else if let Some(d) = check(p, t).await {
                failed.push(format!("{p}\ndiverged: {d:?}"));
            }
        }
        assert!(failed.is_empty(), "{}", failed.join("\n\n"));
    }

    /// Every scheduled hand seed agrees across modes at trace strength:
    /// the injection driver's permanent gate.
    #[tokio::test(flavor = "multi_thread", worker_threads = 4)]
    async fn scheduled_seed_sweep() {
        let t = Duration::from_secs(10);
        for seed in corpus::all_seeds() {
            if !seed.starts_with(schedule::HEADER_PREFIX) {
                continue;
            }
            if let Some(d) = check(seed, t).await {
                panic!(
                    "scheduled seed diverges:\n{seed}\n  interp={:?}\n  jit={:?}",
                    d.reference, d.tested
                );
            }
        }
    }
}

/// Probes for the runtime trace primitives (`GXHandle::{trace_start,
/// trace_wait_idle}`): a value emitted during the compile cycle is in
/// the trace, a bottom program resolves instantly, the injection
/// contract fuses and traces identically under both modes, a runaway is
/// cut deterministically by the cycle cap, and segments drain.
#[cfg(test)]
mod trace_probes {
    use super::*;
    use graphix_compiler::rt::{TraceEvent, TraceSegment};
    use graphix_compiler::{Scope, expr::ModPath};

    /// Drive one traced run: `trace_start`, compile (`prelude` top-level
    /// decls, then the `{ mod test; test::result }` wrap over `program`),
    /// wait for epoch 0, then per epoch set every named root input and
    /// wait again. Returns one segment per epoch and the program's own
    /// [`FusionStats`] delta. Input decls go in `prelude`, where they are
    /// reachable by name from root.
    async fn drive_traced(
        mode: Mode,
        prelude: &str,
        program: &str,
        max_events: usize,
        max_cycles: u64,
        epochs: &[&[(&str, i64)]],
    ) -> (Vec<TraceSegment>, FusionStats) {
        let (tx, rx) = mpsc::channel(1024);
        let tbl = AHashMap::from_iter([(
            Path::from("/test.gx"),
            graphix_compiler::expr::VfsEntry::from(ArcStr::from(format!(
                "use super::*; {program}"
            ))),
        )]);
        let resolver = VfsResolver::new(tbl);
        let ctx = async {
            TestCtx::start(
                config(tx, REGISTER, vec![resolver], move |ctx| {
                    ctx.control.set_par_mode(fuzz_par(mode));
                    ctx.control.set_prune_mode(mode.prune())
                })?
                .flags(mode.flags()),
            )
            .await
        }
        .await
        .expect("runtime init");
        let base = ctx.fusion_stats().await.expect("base stats");
        ctx.rt.trace_start(max_events, max_cycles).expect("trace_start");
        let text = format!("{prelude}\n{{ mod test; test::result }}");
        let comp = ctx.rt.compile(ArcStr::from(text)).await.expect("compile");
        let mut stats = ctx.fusion_stats().await.expect("stats");
        stats.attempted -= base.attempted;
        stats.fused -= base.fused;
        stats.failed.drain(..base.failed.len());
        let mut segs = vec![ctx.rt.trace_wait_idle().await.expect("epoch 0")];
        let mut refs = AHashMap::new();
        for sets in epochs {
            for (name, v) in sets.iter() {
                if !refs.contains_key(name) {
                    let r = ctx
                        .rt
                        .compile_ref_by_name(
                            &comp.env,
                            &Scope::root(),
                            &ModPath::from([*name]),
                        )
                        .await
                        .unwrap_or_else(|e| panic!("no input {name}: {e}"));
                    refs.insert(*name, r);
                }
                refs.get_mut(name).unwrap().set(*v).expect("set");
            }
            segs.push(ctx.rt.trace_wait_idle().await.expect("epoch segment"));
        }
        // `comp` and the refs hold GXHandle clones and must drop before
        // the channel receiver
        drop(refs);
        drop(comp);
        ctx.shutdown().await;
        drop(rx);
        (segs, stats)
    }

    /// Project a segment onto mode-comparable data: (cycle relative to
    /// the segment's first event, value), `None` for the `Compiled`
    /// anchor. ExprIds are process-local and dropped.
    fn shape(seg: &TraceSegment) -> Vec<(u64, Option<Value>)> {
        let base = match seg.events.first() {
            None => 0,
            Some(
                TraceEvent::Compiled { cycle, .. } | TraceEvent::Updated { cycle, .. },
            ) => *cycle,
        };
        seg.events
            .iter()
            .map(|e| match e {
                TraceEvent::Compiled { cycle, .. } => (*cycle - base, None),
                TraceEvent::Updated { cycle, value, .. } => {
                    (*cycle - base, Some(value.clone()))
                }
            })
            .collect()
    }

    fn shapes(segs: &[TraceSegment]) -> Vec<Vec<(u64, Option<Value>)>> {
        segs.iter().map(shape).collect()
    }

    /// A synchronous program's value, emitted during the compile cycle,
    /// is in the trace at offset 0 under both modes.
    #[tokio::test(flavor = "multi_thread", worker_threads = 2)]
    async fn trace_captures_sync_result() {
        let prog = "let result = i64:2 + i64:3";
        let (i, _) = drive_traced(Mode::Interp, "", prog, 512, 64, &[]).await;
        let (j, _) = drive_traced(Mode::Jit, "", prog, 512, 64, &[]).await;
        let want = vec![vec![(0, None), (0, Some(Value::I64(5)))]];
        assert_eq!(shapes(&i), want, "interp trace");
        assert_eq!(shapes(&j), want, "jit trace");
        for s in i.iter().chain(j.iter()) {
            assert!(!s.capped_cycles && !s.capped_events, "no caps: {s:?}");
        }
    }

    /// One panic site reached with other values, dumped or not, is one
    /// crash class, and a crash's key minimizes in children.
    #[test]
    fn crash_classes_ignore_values() {
        let a = crash_class(
            "signal: 6 (SIGABRT) (core dumped) | range start index 1 out of range for \
             slice of length 0 | note: run with `RUST_BACKTRACE=1` environment variable",
        );
        let b = crash_class(
            "signal: 6 (SIGABRT) | range start index 2 out of range for slice of length 1 \
             | note: run with `RUST_BACKTRACE=1` environment variable",
        );
        assert_eq!(a, b);
        assert_eq!(
            a,
            "CRASH signal: N (SIGABRT) | range start index N out of range for slice of length N"
        );
        let t = Duration::from_secs(1);
        assert!(matches!(Judge::for_key(Some(&a), t), Judge::Isolated(_)));
        assert!(matches!(Judge::for_key(Some("Engine (..)"), t), Judge::InProcess(_)));
    }

    /// Two panic sites with one message are two classes; a crash with no
    /// words claims per program, and a recorded crash's claim counts on
    /// reload.
    #[test]
    fn crash_claims_tell_causes_apart() {
        let at = |site: &str| {
            format!(
                "signal: 6 (SIGABRT) | panicked at {site} | called `Option::unwrap()` on a \
                 `None` value | note: run with `RUST_BACKTRACE=1` environment variable"
            )
        };
        let (a, b) = (at("src/a.rs:12:5"), at("src/a.rs:40:5"));
        assert_ne!(crash_class(&a), crash_class(&b));
        assert!(
            crash_class(&a).contains("panicked at src/a.rs:12:5 | "),
            "{}",
            crash_class(&a)
        );
        assert_eq!(crash_claim(&a, "1"), crash_class(&a));
        let hang = "HANG (outer deadline)";
        assert_eq!(crash_claim(hang, "f(1)"), crash_claim(hang, "f(2)"));
        assert_ne!(crash_claim(hang, "f(1)"), crash_claim(hang, "g(1)"));
        let dir = tempfile::tempdir().unwrap();
        let corpus = Corpus::load(dir.path());
        let claim = crash_claim(hang, "f(1)");
        assert!(corpus.claim(&claim));
        assert!(corpus.record_crash("f(1)", hang, &claim, None));
        let reloaded = Corpus::load(dir.path());
        assert_eq!(reloaded.keys.lock().unwrap().get(&claim), Some(&1));
    }

    /// Two builds that refuse what the check accepted for two reasons are
    /// two keys; one reason met with other variable ids, at another place
    /// in another program, is one.
    #[test]
    fn check_findings_key_on_what_the_build_refused() {
        let refused = |code: &str, cause: &str| Divergence {
            code: code.to_string(),
            reference: Outcome::Checked,
            tested: Outcome::CompileErr(format!(
                "in program\n\nCaused by:\n    0: at: line: 1, column: 3, in: {code}\n    \
                 1: {cause}"
            )),
            tier: OracleTier::Exact,
            pair: Pair::Check,
        };
        let instance =
            "an instance at fn(a: '_8360: unbound) -> _ of a definition typed X";
        let a = finding_key(&refused("f(1)", instance));
        let b = finding_key(&refused("{ g(2) }", &instance.replace("8360", "9117")));
        let c =
            finding_key(&refused("f(1)", "type mismatch i64 does not contain string"));
        assert_eq!(a, b);
        assert_ne!(a, c);
        assert!(a.ends_with(
            "an instance at fn(a: '_N: unbound) -> _ of a definition typed X"
        ));
        assert_eq!(refusal_class("no chain at all 12"), "no chain at all N");
    }

    /// A marker names a builtin, not the tail of a longer name, a string's
    /// text or a binding's name; what a string interpolates is code.
    #[test]
    fn oracle_markers_are_whole_names() {
        assert_eq!(oracle_tier("{ let s = \"throttle\"; s }"), OracleTier::Exact);
        assert_eq!(oracle_tier("{ let s = r#\"rand::\"#; s }"), OracleTier::Exact);
        assert_eq!(oracle_tier("{ let local_addr = 1; local_addr }"), OracleTier::Exact);
        assert_eq!(oracle_tier("{ let s = \"\\\"rand::\"; s }"), OracleTier::Exact);
        assert_eq!(oracle_tier("rand::rand()"), OracleTier::Excluded);
        let interp = "\"[a[0]]-[json::read(\"1\")$]\"";
        assert_eq!(oracle_tier(interp), OracleTier::FinalValues);
        let template = "\"\"\"[x] \\[pack::read(b)$]\"\"\"";
        assert_eq!(oracle_tier(template), OracleTier::FinalValues);
        assert_eq!(oracle_tier("\"\\[json::read(b)]\""), OracleTier::Exact);
        assert_eq!(oracle_tier("r\"[json::read(b)]\""), OracleTier::Exact);
        let read = "sys::fs::read_all(\"/x\")";
        assert_eq!(oracle_tier(read), OracleTier::FinalValues);
        let err = "{ let e = error(`X); sys::fs::read_all(\"/x\") }";
        assert_eq!(oracle_tier(err), OracleTier::FinalValues);
        let pure = "sys::time::add(datetime:\"2020-01-01T00:00:00Z\", duration:1.s)";
        assert_eq!(oracle_tier(pure), OracleTier::Exact);
        let summed = "{ let t = m0::tsum(i64:1); sys::fs::read_all(\"/x\") }";
        assert_eq!(oracle_tier(summed), OracleTier::FinalValues);
        let counted = "{ let c = count(i64:1); sys::fs::read_all(\"/x\") }";
        assert_eq!(oracle_tier(counted), OracleTier::Excluded);
        let ranged = "(range(i64:0, i64:4), sys::fs::read_all(\"/x\"))";
        assert_eq!(oracle_tier(ranged), OracleTier::Excluded);
        let queued = "{ let qf = queuefn(#clock: 1, |x: i64| x); qf(json::read(b)$) }";
        assert_eq!(oracle_tier(queued), OracleTier::Excluded);
        let comment_quote =
            "let a = 1; // a \"quote\nrand::rand(#start: 0, #end: 10, #clock: a)";
        assert_eq!(oracle_tier(comment_quote), OracleTier::Excluded);
        assert_eq!(oracle_tier("let a = 1; // rand::rand()\na"), OracleTier::Exact);
    }

    /// A session pair's labels name its mode, route and session, the
    /// forked modes' included.
    #[test]
    fn session_labels_name_the_route_and_session() {
        let labels = |p: Pair| {
            let (a, b) = p.labels();
            (a.to_string(), b.to_string())
        };
        let cold = labels(Pair::Cold(Mode::JitPar, Route::Dispatch));
        assert_eq!(
            cold,
            ("jit/par/dispatch/nocache".into(), "jit/par/dispatch/cold".into())
        );
        let warm = labels(Pair::Warm(Mode::Par, Route::InLanguage));
        assert_eq!(warm, ("interp/par/cold".into(), "interp/par/warm".into()));
        let jpw = labels(Pair::Warm(Mode::JitPar, Route::InLanguage));
        assert_eq!(jpw, ("jit/par/nocache".into(), "jit/par/warm".into()));
        assert_eq!(labels(Pair::Par(Mode::JitPar)), ("interp".into(), "jit/par".into()));
        let jit = labels(Pair::Cold(Mode::Jit, Route::InLanguage));
        assert_eq!(jit, ("jit/nocache".into(), "jit/cold".into()));
    }

    /// A net program that did nothing beside one that ran away says nothing;
    /// a run that showed anything, a program off the environment and a
    /// construction timeout all still do.
    #[test]
    fn the_environment_decides_whether_a_program_runs_at_all() {
        let net = "sys::net::subscribe(\"/a\")";
        let idle = Outcome::Trace(trace::Trace {
            epochs: Vec::new(),
            stdout: Vec::new(),
            exit: None,
        });
        let stuck = Outcome::Timeout(Containment::ActivationBudget);
        assert!(environment_stopped_it(net, &idle, &stuck));
        assert!(environment_stopped_it(net, &stuck, &idle));
        assert!(!environment_stopped_it("1 + 1", &idle, &stuck));
        let compile = Outcome::Timeout(Containment::Compile);
        assert!(!environment_stopped_it(net, &idle, &compile));
        assert!(!environment_stopped_it(net, &stuck, &stuck));
        let shown = Outcome::single(Value::I64(1));
        assert!(!environment_stopped_it(net, &shown, &stuck));
    }

    /// A run contained after the runtime's construction wrote its image
    /// there, so a failed write is the warm outcome, never the cold one;
    /// a JIT that could not be built is the environment's failure, which
    /// leaves the warm outcome the cold one.
    #[test]
    fn contained_runs_report_a_failed_image_write() {
        let failed = || Err(NoImage::Failed("x".to_string()));
        for c in [
            Containment::Deadline,
            Containment::StackBudget,
            Containment::ActivationBudget,
        ] {
            let warm = restorable(&Outcome::Timeout(c), failed());
            assert!(matches!(warm, Err(Outcome::RuntimeErr(_))), "{c:?}: {warm:?}");
        }
        let unfused = Outcome::Timeout(Containment::Deadline);
        let warm = restorable(&unfused, Err(NoImage::NoJit));
        assert!(matches!(warm, Err(Outcome::Timeout(Containment::Deadline))), "{warm:?}");
        let shown = Outcome::single(Value::I64(1));
        let warm = restorable(&shown, Err(NoImage::NoJit));
        assert!(matches!(warm, Err(Outcome::Trace(_))), "{warm:?}");
        let compile = Outcome::Timeout(Containment::Compile);
        let warm = restorable(&compile, no_image());
        assert!(matches!(warm, Err(Outcome::Timeout(Containment::Compile))), "{warm:?}");
        let rejected = Outcome::CompileErr("e".into());
        assert!(matches!(restorable(&rejected, no_image()), Err(Outcome::CompileErr(_))));
    }

    /// A FinalValues epoch spans every settle round, so a print that
    /// follows an async reply landing after the first idle is captured in
    /// the epoch it happened in.
    #[tokio::test(flavor = "multi_thread", worker_threads = 2)]
    async fn settle_rounds_capture_late_prints() {
        let dir = tempfile::tempdir().unwrap();
        let path = dir.path().join("big.txt");
        std::fs::write(&path, format!("{}\n", "x".repeat(99)).repeat(200_000)).unwrap();
        let prog = format!(
            "{{ let n = str::len(sys::fs::read_all(\"{}\")$); println(\"got [n]\"); n }}",
            path.display()
        );
        assert_eq!(oracle_tier(&prog), OracleTier::FinalValues);
        let Outcome::Trace(t) =
            run_program(&prog, Mode::Interp, std::time::Duration::from_secs(60)).await
        else {
            panic!("{prog}: no trace");
        };
        let printed: Vec<_> =
            t.stdout.iter().map(|l| (l.epoch, l.text.as_str())).collect();
        assert_eq!(printed, [(0, "got 20000000\n")], "{prog}");
    }

    /// A subject's `sys::exit` ends it in the cycle that asks, on both
    /// engines: the trace stops at that cycle's value, short of its cap,
    /// and holds the code. A counter that ran on would fill the trace.
    #[tokio::test(flavor = "multi_thread", worker_threads = 2)]
    async fn exit_ends_the_trace_in_its_cycle() {
        let prog = "{ let n = 0; n <- n + 1; \
                    sys::exit(select n { m if m == 20 => m - 17, _ => never() }); n }";
        let counted: Vec<Value> = (0..=20).map(Value::I64).collect();
        for mode in [Mode::Interp, Mode::Jit] {
            let o = run_program(prog, mode, std::time::Duration::from_secs(60)).await;
            let Outcome::Trace(t) = o else { panic!("{mode:?}: {o:?}") };
            assert_eq!(t.exit, Some(3), "{mode:?}");
            assert!(!t.epochs.iter().any(|e| e.capped), "{mode:?}: {t:?}");
            let values: Vec<Value> = t
                .epochs
                .iter()
                .flat_map(|e| e.events.iter().map(|(_, v)| v.clone()))
                .collect();
            assert_eq!(values, counted, "{mode:?}");
        }
    }

    /// A comment above the body is legal, the reject marker included: a
    /// well-typed program under `// expect: reject` runs, so a pin whose
    /// refusal regressed to acceptance fails the gate.
    #[tokio::test(flavor = "multi_thread", worker_threads = 2)]
    async fn leading_comments_do_not_reject() {
        for prog in [
            "// expect: reject\ni64:2 + i64:3",
            "// a note\n{ let x = i64:1; x + i64:1 }",
        ] {
            let (d, v) = check_verdict(prog, std::time::Duration::from_secs(60)).await;
            assert!(d.is_none(), "{prog}: {d:?}");
            assert!(matches!(v, Verdict::Ran), "{prog}: {v:?}");
        }
    }

    /// A reference's bind id and a lambda's minted id differ between runs;
    /// the trace shows neither, so such a program compares like any other.
    #[tokio::test(flavor = "multi_thread", worker_threads = 2)]
    async fn references_and_abstract_fns_compare() {
        for prog in [
            "{ let x = i64:5; (&x, &x, &i64:1, x + i64:1) }",
            "type F = Abstract<fn(x: i64) -> i64>;\n{ let f = F(|x: i64| x + i64:1); (f, i64:2) }",
        ] {
            let (d, v) = check_verdict(prog, std::time::Duration::from_secs(60)).await;
            assert!(d.is_none(), "{prog}: {d:?}");
            assert!(matches!(v, Verdict::Ran), "{prog}: {v:?}");
        }
    }

    /// A trace whose observable is a first-class function value is
    /// compile-stable (fn values normalize to their source).
    #[tokio::test(flavor = "multi_thread", worker_threads = 2)]
    async fn selfcheck_fn_valued_trace_is_stable() {
        let prog = r#"
{
  let rec sum_to = |n, acc| select n {
    i64:0 => acc,
    _ => sum_to(n - i64:1, acc)
  };
  sum_to(i64:3, buffer::to_string)
}
"#;
        let flaky = selfcheck_one(prog, std::time::Duration::from_secs(60)).await;
        assert_eq!(flaky, Vec::<&'static str>::new());
    }

    /// A bottom program resolves instantly with an anchor-only trace.
    #[tokio::test(flavor = "multi_thread", worker_threads = 2)]
    async fn trace_bottom_is_instant_and_empty() {
        let prog = "let result = i64:1 / i64:0";
        let (i, _) = drive_traced(Mode::Interp, "", prog, 512, 64, &[]).await;
        let (j, _) = drive_traced(Mode::Jit, "", prog, 512, 64, &[]).await;
        let want = vec![vec![(0, None)]];
        assert_eq!(shapes(&i), want, "interp trace");
        assert_eq!(shapes(&j), want, "jit trace");
    }

    /// The injection contract: a root-level `let in0: T = default; in0
    /// <- never(default)` is a settable input that fuses under Jit, each
    /// epoch's set flows through, traces agree across modes, and
    /// segments drain.
    #[tokio::test(flavor = "multi_thread", worker_threads = 2)]
    async fn trace_d4_injection_contract() {
        let prelude = "let in0: i64 = 0;\nin0 <- never(0);";
        let prog = "let result = in0 * i64:2";
        let epochs: &[&[(&str, i64)]] = &[&[("in0", 21)], &[("in0", 5)]];
        let (i, _) = drive_traced(Mode::Interp, prelude, prog, 512, 64, epochs).await;
        let (j, jstats) = drive_traced(Mode::Jit, prelude, prog, 512, 64, epochs).await;
        let si = shapes(&i);
        let sj = shapes(&j);
        assert_eq!(si, sj, "interp vs jit traces");
        assert_eq!(si.len(), 3, "epoch 0 + 2 injection epochs");
        // epoch 0: one `Compiled` anchor per top-level expr plus the
        // default flowing through
        assert_eq!(
            si[0],
            vec![(0, None), (0, None), (0, None), (0, Some(Value::I64(0)))]
        );
        // injection epochs: result and the input-ref's own echo, same
        // cycle, nothing carried over
        for (seg, (r, in0)) in si[1..].iter().zip([(42, 21), (10, 5)]) {
            let vals: Vec<_> = seg.iter().filter_map(|(_, v)| v.clone()).collect();
            assert_eq!(
                vals,
                vec![Value::I64(r), Value::I64(in0)],
                "epoch events: {seg:?}"
            );
            assert!(seg.iter().all(|(c, _)| *c == seg[0].0), "single-cycle epoch");
        }
        assert!(
            jstats.fused > 0,
            "the never-gated input region must fuse; failures: {:?}",
            jstats.failed
        );
    }

    /// A runaway `x <- x + 1` is cut by the cycle cap at a point that is
    /// a pure function of the program's own event stream, in both modes.
    #[tokio::test(flavor = "multi_thread", worker_threads = 2)]
    async fn trace_runaway_cap_determinism() {
        let prog = "let x = i64:0;\nx <- x + i64:1;\nlet result = x";
        let (i1, _) = drive_traced(Mode::Interp, "", prog, 512, 24, &[]).await;
        let (i2, _) = drive_traced(Mode::Interp, "", prog, 512, 24, &[]).await;
        let (j1, _) = drive_traced(Mode::Jit, "", prog, 512, 24, &[]).await;
        let (j2, _) = drive_traced(Mode::Jit, "", prog, 512, 24, &[]).await;
        assert_eq!(shapes(&i1), shapes(&i2), "interp self-determinism");
        assert_eq!(shapes(&j1), shapes(&j2), "jit self-determinism");
        assert_eq!(shapes(&i1), shapes(&j1), "interp vs jit");
        let seg = &i1[0];
        assert!(seg.capped_cycles, "runaway must hit the cycle cap: {seg:?}");
        let vals: Vec<_> = shape(seg).into_iter().filter_map(|(_, v)| v).collect();
        assert_eq!(vals.len(), 24, "one value per active cycle up to the cap");
        assert_eq!(vals[0], Value::I64(0));
        assert_eq!(vals[23], Value::I64(23));
    }

    /// An eventless spinner (a self-connect loop whose only traced
    /// output is permanently bottom) hits the worked-cycle cap in both
    /// modes with identical traces.
    #[tokio::test(flavor = "multi_thread", worker_threads = 2)]
    async fn trace_eventless_spinner_caps() {
        let prog = "let x = i64:0;\nx <- x + i64:1;\nlet result = x + (x % i64:0)";
        let (i1, _) = drive_traced(Mode::Interp, "", prog, 512, 24, &[]).await;
        let (i2, _) = drive_traced(Mode::Interp, "", prog, 512, 24, &[]).await;
        let (j1, _) = drive_traced(Mode::Jit, "", prog, 512, 24, &[]).await;
        assert_eq!(shapes(&i1), shapes(&i2), "interp self-determinism");
        assert_eq!(shapes(&i1), shapes(&j1), "interp vs jit");
        let seg = &i1[0];
        assert!(seg.capped_cycles, "spinner must hit the cycle cap: {seg:?}");
        let jseg = &j1[0];
        assert!(jseg.capped_cycles, "jit spinner must cap too: {jseg:?}");
    }

    /// A reference that loops inside one cycle is probed for the stall
    /// whatever its session: a cold run's too, the warm pair's reference.
    #[tokio::test(flavor = "multi_thread", worker_threads = 2)]
    async fn a_cold_reference_that_loops_in_a_cycle_stalls() {
        let code = "{ let rec lp = |n: i64| -> i64 \
                    select n { i64:0 => i64:0, _ => lp(n - i64:1) }; \
                    lp(i64:9000000000000000000) }";
        // the loop never ends: any budget past the cold compile shows the stall
        let budget = Duration::from_secs(4);
        let o = Oracle::new(code, OracleTier::Exact, budget, None);
        let cold =
            Run { mode: Mode::Jit, route: Route::InLanguage, session: Session::Cold };
        let stalled = o.stalled(cold, budget).await;
        assert!(
            matches!(stalled, Some(Outcome::Timeout(Containment::Deadline))),
            "{stalled:?}"
        );
    }

    /// A subject typemorph cannot run comes back unjudged, for the
    /// fresh-process path to record, never as an agreement.
    #[tokio::test(flavor = "multi_thread", worker_threads = 2)]
    async fn a_typemorph_subject_that_cannot_run_is_handed_back() {
        let bad = "// schedule-v1: cap=x events=64; in0=i64:1\n{ let a = in0; a + 1 }";
        let mut out = Vec::new();
        typemorph_work_order(&[bad.to_string()], Duration::from_secs(10), &mut out).await;
        let text = String::from_utf8(out).unwrap();
        assert!(
            text.starts_with(&format!("V 0 U\nP 0 {}\n{bad}\n", bad.len())),
            "{text}"
        );
        assert_eq!(tm_report("HARNESS no runtime\n".into()), Err("no runtime".into()));
        assert_eq!(tm_report("BASE accept\n".into()), Ok("BASE accept\n".into()));
    }

    /// Only a flip both the batch child and the fresh process showed is
    /// confirmed; one only either showed is the unconfirmed class.
    #[test]
    fn a_typeflip_is_confirmed_only_by_the_probe_the_batch_flipped() {
        let flip = |id: &str| Flip { id: id.into(), head: "h".into(), mutant: None };
        let ids = |f: &[Flip]| f.iter().map(|f| f.id.clone()).collect::<Vec<_>>();
        let batch = ["a#1".to_string()];
        let (f, ok) = confirmed_flips(vec![flip("a#1"), flip("b#2")], &batch);
        assert_eq!((ids(&f), ok), (vec!["a#1".into(), "unconfirmed".into()], true));
        let (f, ok) = confirmed_flips(vec![flip("b#2")], &batch);
        assert_eq!((ids(&f), ok), (vec!["unconfirmed".into()], false));
        let (f, ok) = confirmed_flips(vec![flip("a#1")], &batch);
        assert_eq!((ids(&f), ok), (vec!["a#1".into()], true));
        let (f, ok) = confirmed_flips(vec![], &batch);
        assert_eq!((ids(&f), ok), (vec!["unconfirmed".into()], false));
    }

    /// A marked pin that compiles is misdeclared whatever its verdict
    /// says, an unsure or excluded one included.
    #[tokio::test(flavor = "multi_thread", worker_threads = 2)]
    async fn a_marked_pin_that_compiles_is_misdeclared() {
        let prog = format!("{EXPECT_REJECT}\ni64:1");
        for v in [Verdict::Ran, Verdict::Contained, Verdict::Unsure, Verdict::Excluded] {
            let d = misdeclared(&prog, v, Duration::from_secs(10)).await;
            assert!(d.is_some_and(|d| d.pair == Pair::Accepted), "{v}");
        }
        assert!(
            misdeclared(&prog, Verdict::Rejected, Duration::from_secs(10))
                .await
                .is_none()
        );
    }

    /// Both builds refusing a subject is its own batch verdict, which a
    /// campaign counts.
    #[tokio::test(flavor = "multi_thread", worker_threads = 2)]
    async fn a_subject_both_builds_refuse_is_counted() {
        let mut got = None;
        let prog = ["i64:1 + \"x\"".to_string()];
        run_batch(&prog, Duration::from_secs(10), |_, v| got = Some(v)).await;
        assert_eq!(got, Some(BatchVerdict::Refused));
    }

    /// A worker child runs below the directory of the files its parent
    /// reads back, so no relative path a subject writes reaches them.
    #[test]
    fn a_subject_cannot_write_its_own_verdict() {
        let mut cmd = child_command();
        let sb = sandbox(&mut cmd);
        let cwd = cmd.as_std().get_current_dir().expect("a cwd").to_path_buf();
        assert!(cwd.is_dir() && cwd.starts_with(sb.path()) && cwd != sb.path());
        report_self_cpu(&sb.path().join("verdict"));
        assert!(child_cpu(sb.path()) > Duration::ZERO);
        assert!(!cwd.join(CPU_REPORT).exists());
    }

    #[test]
    fn selfcheck_labels_are_what_its_children_write() {
        for l in ["interp", "jit", "interp-dispatch", "jit-dispatch", "inconclusive"] {
            assert_eq!(selfcheck_label(l), Some(l));
        }
        assert_eq!(selfcheck_label("par"), None);
    }

    /// The pure time arithmetic reads no clock, so its hang is no
    /// environment's.
    #[test]
    fn pure_time_arithmetic_hangs_are_findings() {
        assert!(!environmental_hang("sys::time::add_dur(d, duration:1.s)"));
        assert!(!environmental_hang("sys::time::diff(a, b)"));
        assert!(environmental_hang("sys::time::timer(duration:1.s, false)"));
        assert!(environmental_hang("rand::rand(#clock: x)"));
    }

    /// `trace_wait_idle` without `trace_start` is an error, not a hang.
    #[tokio::test(flavor = "multi_thread", worker_threads = 2)]
    async fn trace_wait_without_start_errors() {
        let (tx, _rx) = mpsc::channel(64);
        let ctx = async {
            TestCtx::start(
                config(tx, REGISTER, vec![], |_| {})?.flags(Mode::Interp.flags()),
            )
            .await
        }
        .await
        .expect("runtime init");
        let r = ctx.rt.trace_wait_idle().await;
        assert!(r.is_err(), "expected an error, got {r:?}");
        ctx.shutdown().await;
    }
}

#[cfg(test)]
mod batch_files_test {
    use super::*;

    /// Two subjects with the same module name and incompatible contents
    /// both agree in one batch: files do not alias across a child's
    /// subjects. The differential oracle cannot see aliasing (both
    /// engines inherit the same wrong module), so the verdict is the
    /// observable.
    #[tokio::test(flavor = "multi_thread", worker_threads = 2)]
    async fn batched_files_do_not_alias() {
        let a = "m0::k0\n// file-v1: m0.gx\nlet k0 = i64:1\n";
        let b = "str::len(m0::k0)\n// file-v1: m0.gx\nlet k0 = \"xy\"\n";
        for progs in
            [vec![a.to_string(), b.to_string()], vec![b.to_string(), a.to_string()]]
        {
            let mut verdicts: Vec<(usize, BatchVerdict)> = Vec::new();
            run_batch(&progs, Duration::from_secs(10), |i, v| {
                verdicts.push((i, v));
            })
            .await;
            assert_eq!(verdicts.len(), 2, "both subjects must report");
            for (i, v) in verdicts {
                assert_eq!(
                    v,
                    BatchVerdict::Ran,
                    "subject {i} verdict was {v:?}, not Ran — files aliased across the batch"
                );
            }
        }
    }

    /// A batched subject reaches the same verdict as the individual
    /// path, including `ran`: a CompileErr agrees with a CompileErr, so
    /// a batch child that never compiled the subject would still report
    /// agreement. Not covered: that the batch child drives both callable
    /// routes (a contract-satisfying program agrees across routes by
    /// construction; the fuzzer covers it).
    #[tokio::test]
    async fn batch_verdict_matches_individual() {
        let cases: [(&str, &str, bool); 4] = [
            ("plain", "i64:1 + i64:2", true),
            (
                "injected inputs",
                "// schedule-v1: cap=8 events=64; in0=i64:5; in0=i64:7\n                 { let acc = i64:0; acc <- in0; acc }",
                true,
            ),
            (
                "aux module",
                "m0::bump(i64:1)\n// file-v1: m0.gx\nlet bump = |x: i64| -> i64 x + i64:41",
                true,
            ),
            (
                "callable dispatch",
                "// callable-v1: handler=m0::handler; cx0=i64:7; cx0=i64:9\n\
                 { let o = m0::observe; o }\n\
                 // file-v1: m0.gx\n\
                 let state = { v: 0 };\n\
                 let put = |st: &mut { v: i64 }, x: i64| -> null { *st <- x ~ { v: x }; null };\n\
                 let handler = |x: i64| -> null put(&mut state, x);\n\
                 let observe = state",
                false,
            ),
        ];
        let timeout = Duration::from_secs(20);
        for (name, prog, want_ran) in cases {
            let (diverged, ran) = check_classified(prog, timeout).await;
            assert!(diverged.is_none(), "{name}: individual path diverged");
            // absolute, not just pairwise: both paths share one derivation
            assert_eq!(want_ran, ran, "{name}: individual path `ran`");
            let want = if want_ran { BatchVerdict::Ran } else { BatchVerdict::Agree };
            let mut got = None;
            run_batch(&[prog.to_string()], timeout, |_, v| got = Some(v)).await;
            assert_eq!(
                Some(want),
                got,
                "{name}: batch verdict differs from the individual path \
                 (a `ran: false` agreement means the batch child never \
                 compiled the subject)"
            );
        }
    }
}

#[cfg(test)]
mod order_test {
    use super::*;

    #[test]
    fn a_dead_order_child_hands_back_every_subject_without_a_verdict() {
        let order = WorkOrder {
            kind: SourceKind::Generate,
            seed: 5,
            count: 6,
            ring: vec![],
            pins: 0..0,
        };
        let mut next = order.generator();
        let progs: Vec<String> = (0..order.count).map(|_| next()).collect();
        let p1 = &progs[1];
        let head = format!("V 0 A\nV 1 O\nP 1 {}\n{p1}\nV 2 R\n", p1.len());
        let r = order_result(&order, &head, false);
        assert!(!r.clean);
        assert_eq!(r.agreed, 2);
        let unjudged = |i: usize| Suspect::Unjudged(progs[i].clone());
        assert_eq!(
            r.suspect,
            [Suspect::Flagged(p1.clone(), vec![]), unjudged(3), unjudged(4), unjudged(5)]
        );
        // a subject's `sys::exit(0)` is not a clean order
        assert!(!order_result(&order, &head, true).clean);
        let tail: String = (3..6).map(|i| format!("V {i} A\n")).collect();
        let r = order_result(&order, &format!("{head}{tail}CPU 7\n"), true);
        assert!(r.clean);
        assert_eq!(r.agreed, 5);
        assert_eq!(r.suspect, [Suspect::Flagged(p1.clone(), vec![])]);
    }

    /// A `V` line says how its `P` line hands the subject back: flagged
    /// with the probes that flipped, or unjudged; `J` is an agreement both
    /// builds refused.
    #[test]
    fn an_order_line_says_how_a_subject_comes_back() {
        let order = WorkOrder {
            kind: SourceKind::Typemorph,
            seed: 5,
            count: 4,
            ring: vec![],
            pins: 0..0,
        };
        let (p1, p2) = ("one", "two");
        let text = format!(
            "V 0 J\nV 1 O a#1 b#2\nP 1 3\n{p1}\nV 2 U\nP 2 3\n{p2}\nV 3 A\nCPU 1\n"
        );
        let r = order_result(&order, &text, true);
        assert!(r.clean);
        assert_eq!((r.agreed, r.refused), (2, 1));
        assert_eq!(
            r.suspect,
            [
                Suspect::Flagged(p1.into(), vec!["a#1".into(), "b#2".into()]),
                Suspect::Unjudged(p2.into())
            ]
        );
    }

    #[test]
    fn a_dead_fuzz_order_child_replays_the_attempt_it_died_on() {
        let order = WorkOrder {
            kind: SourceKind::Fuzz,
            seed: 9,
            count: 3,
            ring: vec![],
            pins: 0..0,
        };
        let mut next = order.generator();
        let progs: Vec<String> = (0..8).map(|_| next()).collect();
        // attempts 0..=4 resolved (past order.count = 3), died while running attempt 5
        let head = "V 0 J\nV 1 J\nV 2 R\nV 3 J\nV 4 R\n";
        let r = order_result(&order, head, false);
        assert!(!r.clean);
        assert_eq!((r.agreed, r.refused), (5, 3));
        assert_eq!(r.suspect, [Suspect::Unjudged(progs[5].clone())]);
        // dying before any output replays attempt 0
        let r0 = order_result(&order, "", false);
        assert!(!r0.clean);
        assert_eq!(r0.suspect, [Suspect::Unjudged(progs[0].clone())]);
    }

    #[test]
    fn order_result_parses_contamination_verdict() {
        let order = WorkOrder {
            kind: SourceKind::Generate,
            seed: 1,
            count: 2,
            ring: vec![],
            pins: 0..0,
        };
        let rep = "// contamination: Engine\n// prior-0:\n1\n// subject:\n2\n";
        let text = format!("V 0 R\nV 1 C\nP 1 {}\n{rep}\nCPU 5\n", rep.len());
        let r = order_result(&order, &text, true);
        assert!(r.clean);
        assert_eq!(r.agreed, 1);
        assert_eq!(r.suspect, [Suspect::Contaminated(rep.to_string())]);
    }

    #[test]
    fn held_grew_same_requires_monotonic_growth() {
        let base = Held {
            store_len: 10,
            aliases_len: 0,
            ref_var_keys: 5,
            ref_var_total: 5,
            by_id_len: 20,
            lambda_defs_len: 3,
            lowerings_len: 1,
            nodes_len: 1,
            outstanding: 0,
            trait_methods: 0,
            trait_defs: 0,
            impls: 0,
            kept_traits: 0,
            poly_binds: 0,
            lexical_binds: 10,
            lexical_typedefs: 0,
            lexical_traits: 0,
            lexical_modules: 0,
            names: 0,
            kept_impls: 0,
            abstract_reps: 0,
        };
        // one-time cache warm on round 1 -> 2, stable on round 2 -> 3
        let mut warm = base;
        warm.lowerings_len = 2;
        assert!(warm.grew_over(&base));
        assert!(warm.grew_same(&warm, &base).is_empty());
        // monotonic leak across all three rounds
        let mut r2 = base;
        r2.store_len = 12;
        r2.lambda_defs_len = 4;
        let mut r3 = r2;
        r3.store_len = 14;
        assert_eq!(r3.grew_same(&r2, &base), vec![("store_len", 10, 12, 14)]);
    }

    #[tokio::test(flavor = "multi_thread", worker_threads = 2)]
    async fn persistent_pool_reuses_and_recycles_cleanly() {
        let progs = [
            "i64:1 + i64:2".to_string(),
            "m0::k0\n// file-v1: m0.gx\nlet k0 = i64:7\n".to_string(),
            "i64:1 + \"bad\"".to_string(),
            "{ let n = 0; sys::exit(0); n }".to_string(),
            "m0::k0\n// file-v1: m0.gx\nlet k0 = \"after_exit\"\n".to_string(),
        ];
        let mut got = Vec::new();
        run_batch(&progs, Duration::from_secs(20), |i, v| got.push((i, v))).await;
        assert_eq!(
            got,
            vec![
                (0, BatchVerdict::Ran),
                (1, BatchVerdict::Ran),
                (2, BatchVerdict::Refused),
                (3, BatchVerdict::Ran),
                (4, BatchVerdict::Ran),
            ]
        );
    }

    #[tokio::test(flavor = "multi_thread", worker_threads = 2)]
    async fn persistent_pool_recycles_after_static_abstract_types() {
        let progs = [
            // First subject defines public `/m0::T = Abstract<i64>`
            "m0::un(m0::mk(i64:7))\n// file-v1: m0.gx\n\
             type T = Abstract<i64>;\nlet mk = |x: i64| -> T T(x);\nlet un = |t: T| -> i64 t.0;\n"
                .to_string(),
            // Second subject reuses `/m0::T` with a different representation
            "m0::un(m0::mk(i64:7))\n// file-v1: m0.gx\n\
             type T = Abstract<(i64, i64)>;\nlet mk = |x: i64| -> T T((x, x + i64:1));\n\
             let un = |t: T| -> i64 { let T((a, _)) = t; a };\n"
                .to_string(),
            // Third subject hides `/m0::T` behind `.gxi` and attempts external construction (must refuse)
            "m0::T(i64:1)\n// file-v1: m0.gxi\ntype T;\n// file-v1: m0.gx\ntype T = Abstract<i64>;\n"
                .to_string(),
        ];
        let mut got = Vec::new();
        run_batch(&progs, Duration::from_secs(20), |i, v| got.push((i, v))).await;
        assert_eq!(
            got,
            vec![
                (0, BatchVerdict::Ran),
                (1, BatchVerdict::Ran),
                (2, BatchVerdict::Refused),
            ]
        );
    }

    #[test]
    fn a_finding_round_trips_its_file() {
        let f = Finding {
            key: "Engine (\"x\\y\", 1, 2, None)".into(),
            bisect: "b".into(),
            labels: ("interp".into(), "jit".into()),
            reference: "Trace([0:i64:1])".into(),
            tested: "line\nbreak".into(),
        };
        assert_eq!(Finding::decode(&f.encode()), Some(f));
    }
}

#[cfg(test)]
mod fusecheck_test {
    use super::*;

    #[test]
    fn mismatches_name_every_way_the_manifest_can_be_wrong() {
        let manifest = "3\tholds\n2\tlost\n1\tgained\n0\tgone\n";
        let live = [
            ("holds", Ok(3)),
            ("lost", Ok(1)),
            ("gained", Ok(2)),
            ("unrecorded", Ok(5)),
            ("wedged", Err("runtime init failed\ncompile timed out".to_string())),
        ]
        .map(|(n, c)| (n.to_string(), c));
        assert_eq!(
            fusecheck_mismatches(manifest, &live),
            [
                "LOST fusion: lost: 2 -> 1",
                "changed fusion: gained: 1 -> 2",
                "unrecorded: unrecorded (5) — bless to record",
                "unreadable: wedged: compile timed out",
                "stale manifest row: gone (0) — bless to drop",
            ]
        );
    }

    /// A program whose run a budget stops, at its birth or at the cycle
    /// its first input arrives, has its count: the measurement runs no
    /// cycle, so no abort can land before the count is read.
    #[tokio::test(flavor = "multi_thread", worker_threads = 2)]
    async fn a_budget_abort_leaves_the_count() {
        let at_birth = "{let rec f = |n: i64| -> i64 select n { i64:-1 => i64:0, \
                        _ => n + f(n + {let s = i64:0; s <- i64:0}) }; f(i64:0)}";
        let at_first_input = "{let x = array::iter([i64:0, i64:2, i64:0, i64:4]); \
                              let rec f = |n: i64| -> i64 select n {i64:0 => i64:0, \
                              _ => i64:4 - f(n - i64:1)}; f(x - i64:1)}";
        for (code, fused) in [(at_birth, 0), (at_first_input, 1)] {
            for _ in 0..8 {
                match compile_with_stats(code, Mode::Jit, Duration::from_secs(60)).await {
                    CompileOutcome::Compiled(s) => assert_eq!(s.fused, fused, "{code}"),
                    CompileOutcome::Rejected(e, _) | CompileOutcome::Failed(e) => {
                        panic!("{code}: {e}")
                    }
                }
            }
        }
    }

    #[test]
    fn outcome_mismatches_skip_regressed_pins() {
        let manifest = "trace\tholds\ncontained\tchanged\nunsure\tvouched\ntrace\tregressed\ntrace\tgone\n";
        let o = Outcome::RuntimeErr("stub".to_string());
        let regressed = Divergence {
            code: "regressed".to_string(),
            reference: o.clone(),
            tested: o,
            tier: OracleTier::Exact,
            pair: Pair::Engine,
        };
        let r = Regression {
            regressions: vec![("regressed".to_string(), regressed)],
            verdicts: [
                ("holds", Verdict::Ran),
                ("changed", Verdict::Ran),
                ("vouched", Verdict::Rejected),
                ("new", Verdict::Excluded),
            ]
            .map(|(n, verdict)| (n.to_string(), Recorded { verdict, why: None }))
            .into(),
        };
        assert_eq!(
            outcome_mismatches(manifest, &r),
            [
                "changed outcome: changed: contained -> trace",
                "unrecorded: new (excluded) — bless to record",
                "stale manifest row: gone (trace) — bless to drop",
            ]
        );
    }

    #[test]
    fn type_violation_oracle_catches_ill_typed_trace() {
        let env = Env::default();
        let eid = ExprId::new();
        let other = ExprId::new();
        let int = Type::Primitive(netidx_value::Typ::I64.into());
        let segs = [TraceSegment {
            events: poolshark::global::GPooled::orphan(vec![
                TraceEvent::Updated {
                    cycle: 1,
                    id: other,
                    value: Value::String(ArcStr::from("ignored")),
                },
                TraceEvent::Updated { cycle: 1, id: eid, value: Value::I64(42) },
            ]),
            end_cycle: 1,
            capped_events: false,
            capped_cycles: false,
        }];
        assert_eq!(check_traced_types(&segs, eid, &int, &env), None);

        let bad_segs = [TraceSegment {
            events: poolshark::global::GPooled::orphan(vec![TraceEvent::Updated {
                cycle: 3,
                id: eid,
                value: Value::String(ArcStr::from("oops")),
            }]),
            end_cycle: 3,
            capped_events: false,
            capped_cycles: false,
        }];
        let err = check_traced_types(&bad_segs, eid, &int, &env)
            .expect("string must fail i64 is_a");
        assert!(err.contains("epoch 0 offset 0"), "{err}");
        assert!(err.contains("i64"), "{err}");

        let tv = Outcome::TypeViolation(err);
        let tr = Outcome::single(Value::I64(42));
        assert!(!tr.agrees_at(&tv, Strength::Kind));
        assert!(tv.agrees_at(&tv, Strength::Exact));

        let mut oracle =
            Oracle::new("test", OracleTier::Excluded, Duration::from_secs(1), None);
        let (ra, rb) = Pair::Engine.runs().unwrap();
        oracle.runs.extend([(ra, tv.clone()), (rb, tv)]);
        let div = oracle.type_violation().expect("excluded tier still flags soundness");
        assert_eq!(div.pair, Pair::TypeSoundness);
    }

    #[tokio::test(flavor = "multi_thread", worker_threads = 2)]
    async fn strength_kind_drops_runtime_disagreements_and_keeps_compile_verdicts() {
        let pair = Pair::Cold(Mode::Interp, Route::InLanguage);
        let (ra, rb) = pair.runs().unwrap();
        let tr = Outcome::single(Value::I64(1));
        let re = Outcome::RuntimeErr("err".to_string());
        for other in [
            Outcome::Timeout(Containment::ActivationBudget),
            Outcome::Timeout(Containment::StackBudget),
            Outcome::Timeout(Containment::Deadline),
            re.clone(),
        ] {
            for (a, b) in [(tr.clone(), other.clone()), (other.clone(), tr.clone())] {
                let mut oracle = Oracle::new(
                    "rand::pick([1, 2])",
                    OracleTier::Excluded,
                    Duration::from_secs(2),
                    None,
                );
                oracle.runs.extend([(ra, a.clone()), (rb, b.clone())]);
                let settled = oracle.settle(pair).await;
                assert!(
                    matches!(settled, Settled::Drop),
                    "Strength::Kind must drop {a:?} beside {b:?}, got {settled:?}"
                );
            }
        }
        // Timeout(runtime) beside RuntimeErr also drops at Strength::Kind.
        let mut oracle = Oracle::new(
            "rand::pick([1, 2])",
            OracleTier::Excluded,
            Duration::from_secs(2),
            None,
        );
        oracle
            .runs
            .extend([(ra, Outcome::Timeout(Containment::ActivationBudget)), (rb, re)]);
        assert!(matches!(oracle.settle(pair).await, Settled::Drop));

        // Engine node-walk ActivationBudget beside JIT Deadline agrees at
        // Strength::Kind without entering the 4x-activation rerun ladder.
        let (ea, eb) = Pair::Engine.runs().unwrap();
        let mut oracle = Oracle::new(
            "rand::pick([1, 2])",
            OracleTier::Excluded,
            Duration::from_secs(2),
            None,
        );
        oracle.runs.extend([
            (ea, Outcome::Timeout(Containment::ActivationBudget)),
            (eb, Outcome::Timeout(Containment::Deadline)),
        ]);
        assert!(matches!(oracle.settle(Pair::Engine).await, Settled::Agree));

        // Compile verdicts and construction timeouts are NOT dropped at
        // Strength::Kind; only runtime outcomes drop beside each other.
        let ce_a = Outcome::CompileErr("a".to_string());
        let ce_b = Outcome::CompileErr("b".to_string());
        let tc = Outcome::Timeout(Containment::Compile);
        assert!(!oracle.runtime_contained(Pair::Engine, &ce_a, &tr));
        assert!(!oracle.runtime_contained(Pair::Engine, &tr, &ce_a));
        assert!(!oracle.runtime_contained(Pair::Engine, &ce_a, &ce_b));
        assert!(!oracle.runtime_contained(Pair::Engine, &tc, &tr));
        assert!(!oracle.runtime_contained(Pair::Engine, &tr, &tc));

        // Real Excluded program where `Interp` runs to a trace and `Jit`
        // refuses at compile (`#[native]`): still diverges at Strength::Kind.
        let native_excluded = "#[native] rand::pick([1, 2])";
        assert_eq!(oracle_tier(native_excluded), OracleTier::Excluded);
        let interp_o = run_one(native_excluded, ea, Duration::from_secs(10)).await;
        let jit_o = run_one(native_excluded, eb, Duration::from_secs(10)).await;
        assert!(matches!(interp_o, Outcome::Trace(_)), "{interp_o:?}");
        assert!(matches!(jit_o, Outcome::CompileErr(_)), "{jit_o:?}");
        let mut oracle = Oracle::new(
            native_excluded,
            OracleTier::Excluded,
            Duration::from_secs(10),
            None,
        );
        oracle.runs.extend([(ea, interp_o), (eb, jit_o)]);
        assert!(matches!(
            oracle.settle(Pair::Engine).await,
            Settled::Diverge(Pair::Engine, ..)
        ));

        // Probe: random runaway vs trace never records a divergence.
        let runaway = "\
let rec spin = |n: i64| -> i64 1 + spin(n + 1);
let r = rand::pick([true, false]);
select r { true => spin(0), false => 1 }";
        assert_eq!(oracle_tier(runaway), OracleTier::Excluded);
        for _ in 0..4 {
            match judged(runaway, Duration::from_secs(10), Some(100)).await {
                CheckOutcome::Agree(_) => (),
                other => panic!("Excluded runaway/trace must never diverge: {other:?}"),
            }
        }
    }

    #[tokio::test(flavor = "multi_thread", worker_threads = 2)]
    async fn jit_par_fallback_compares_against_serial_jit_when_node_walk_contained() {
        assert_eq!(Pair::JitPar.labels(), ("jit".into(), "jit/par".into()));
        let (ra, rb) = Pair::JitPar.runs().unwrap();
        let interp = Run::plain(Mode::Interp, Route::InLanguage);

        // Fallback trigger check.
        let mut oracle =
            Oracle::new("1", OracleTier::Exact, Duration::from_secs(5), None);
        oracle.runs.extend([
            (interp, Outcome::Timeout(Containment::ActivationBudget)),
            (ra, Outcome::single(Value::I64(1))),
            (rb, Outcome::single(Value::I64(1))),
        ]);
        assert!(oracle.needs_jit_par_fallback(Pair::Par(Mode::JitPar), true, true));
        assert!(oracle.needs_jit_par_fallback(Pair::Par(Mode::JitPar), true, false));
        assert!(oracle.needs_jit_par_fallback(Pair::Par(Mode::JitPar), false, true));
        assert!(!oracle.needs_jit_par_fallback(Pair::Par(Mode::JitPar), false, false));
        assert!(!oracle.needs_jit_par_fallback(Pair::Par(Mode::Par), true, true));
        assert!(matches!(oracle.settle(Pair::JitPar).await, Settled::Agree));

        // When serial node-walk ran cleanly, no fallback is needed.
        let mut clean = Oracle::new("1", OracleTier::Exact, Duration::from_secs(5), None);
        clean.runs.push((interp, Outcome::single(Value::I64(1))));
        assert!(!clean.needs_jit_par_fallback(Pair::Par(Mode::JitPar), false, true));

        // Forked JIT disagreement against serial JIT diverges as Pair::JitPar.
        let mut diverge =
            Oracle::new("1", OracleTier::Exact, Duration::from_secs(5), None);
        diverge.runs.extend([
            (interp, Outcome::Timeout(Containment::ActivationBudget)),
            (ra, Outcome::single(Value::I64(1))),
            (rb, Outcome::single(Value::I64(2))),
        ]);
        let settled = diverge.settle(Pair::JitPar).await;
        match settled {
            Settled::Diverge(pair, reference, tested) => {
                assert_eq!(pair, Pair::JitPar);
                let d = Divergence {
                    code: "1".to_string(),
                    reference,
                    tested,
                    tier: OracleTier::Exact,
                    pair,
                };
                assert!(d.bisect().contains("serial fused/JIT"), "{}", d.bisect());
            }
            other => panic!("expected Pair::JitPar divergence, got {other:?}"),
        }

        // Par StackBudget containment still holds on Pair::JitPar.
        for (a, b) in [
            (Outcome::single(Value::I64(1)), Outcome::Timeout(Containment::StackBudget)),
            (Outcome::Timeout(Containment::StackBudget), Outcome::single(Value::I64(1))),
        ] {
            let mut sb =
                Oracle::new("1", OracleTier::Exact, Duration::from_secs(5), None);
            sb.runs.extend([(ra, a), (rb, b)]);
            assert!(matches!(sb.settle(Pair::JitPar).await, Settled::Drop));
        }
    }

    #[test]
    fn outcome_mismatches_flags_confident_verdict_going_unsure() {
        let manifest = "\
trace\tp_trace
contained\tActivationBudget/ActivationBudget\tp_contained
reject\ttype error\tp_reject
excluded\tp_excluded
unsure\tp_wild_trace
unsure\tp_wild_unsure
";
        let unsure = Recorded { verdict: Verdict::Unsure, why: None };
        let r = Regression {
            regressions: Vec::new(),
            verdicts: vec![
                ("p_trace".to_string(), unsure.clone()),
                ("p_contained".to_string(), unsure.clone()),
                ("p_reject".to_string(), unsure.clone()),
                ("p_excluded".to_string(), unsure.clone()),
                (
                    "p_wild_trace".to_string(),
                    Recorded { verdict: Verdict::Ran, why: None },
                ),
                ("p_wild_unsure".to_string(), unsure),
            ],
        };
        assert_eq!(
            outcome_mismatches(manifest, &r),
            [
                "changed outcome: p_trace: trace -> unsure",
                "changed outcome: p_contained: contained\tActivationBudget/ActivationBudget -> unsure",
                "changed outcome: p_reject: reject\ttype error -> unsure",
                "changed outcome: p_excluded: excluded -> unsure",
            ]
        );
    }

    #[test]
    fn bounded_log_stderr_caps_noise_and_keeps_markers_head_and_tail() {
        let mut acc = BoundedLogStderr::default();
        acc.push_bytes(b"RUN interp in-lang\n");
        acc.push_bytes(b"first diagnostic line\n");
        let noise = "ERROR graphix::failure repeated noisy failure message\n";
        for _ in 0..10_000 {
            acc.push_bytes(noise.as_bytes());
        }
        acc.push_bytes(b"DONE interp in-lang\nRUN jit in-lang\n");
        // Single giant line with no newlines must stay bounded too.
        acc.push_bytes(&vec![b'x'; 50_000]);
        acc.push_bytes(b"\nmemory allocation of 80 bytes failed\n");
        acc.push_bytes(b"DONE jit in-lang\n");
        let out = acc.finish();
        assert!(
            out.len() <= LOG_MARKERS_CAP + LOG_HEAD_CAP + LOG_TAIL_CAP,
            "unexpected size {}",
            out.len()
        );
        let markers: Vec<&str> = out
            .lines()
            .filter(|l| l.starts_with("RUN ") || l.starts_with("DONE "))
            .collect();
        assert_eq!(
            markers,
            [
                "RUN interp in-lang",
                "DONE interp in-lang",
                "RUN jit in-lang",
                "DONE jit in-lang",
            ]
        );
        assert!(out.contains("first diagnostic line"));
        assert!(out.contains("memory allocation of 80 bytes failed"));
        assert_eq!(cap_death(&out, 1 << 30), Some(false));
    }
}
