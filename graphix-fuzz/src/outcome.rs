use crate::{callable, oracle::Pair, trace};
use graphix_compiler::typ::Naked;
use netidx_value::Value;
use poolshark::local::LPooled;
use std::{fmt, ops::Deref};

/// A compile failure captured for oracle comparison, preserving whether the
/// compiler marked it as a build-only refusal (`BuildOnlyRefusal`).
#[derive(Debug, Clone)]
pub struct CompileErr {
    pub msg: String,
    pub build_only: bool,
}

impl CompileErr {
    pub fn from_error(err: &anyhow::Error) -> Self {
        Self {
            msg: format!("{err:?}"),
            build_only: graphix_compiler::analysis::is_build_only_refusal(err),
        }
    }
}

impl From<String> for CompileErr {
    fn from(msg: String) -> Self {
        Self { msg, build_only: false }
    }
}

impl From<&str> for CompileErr {
    fn from(msg: &str) -> Self {
        Self { msg: msg.to_string(), build_only: false }
    }
}

impl Deref for CompileErr {
    type Target = str;

    fn deref(&self) -> &str {
        &self.msg
    }
}

impl fmt::Display for CompileErr {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.write_str(&self.msg)
    }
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
    /// Embedder dispatch with drop, capture mutation, revival, same-batch
    /// compile+call, and mid-flight answered-call drop.
    DispatchRecycle,
}

/// The result of running one program under one mode.
#[derive(Debug, Clone)]
pub enum Outcome {
    /// Ran to quiescence (or the trace budget): the per-cycle history
    /// of everything `result` emitted. A bottom program is an empty
    /// trace — agreement, resolved instantly at quiescence.
    Trace(trace::Trace),
    /// Did not compile (parse / typecheck error).
    CompileErr(CompileErr),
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
    pub(crate) fn agrees_with(self, other: Self) -> bool {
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
pub(crate) fn normalize_diag(s: &str) -> String {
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

    pub(crate) fn needs_slow_retry(&self, other: &Self) -> bool {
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
pub(crate) fn twin_violation(o: &Outcome) -> bool {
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
pub(crate) fn environmental_hang(prog: &str) -> bool {
    let code = clock_free(prog);
    ["rand::", "sys::time", "sys::net", "sys::process", "http::"]
        .iter()
        .any(|m| mentions(&code, m))
}

/// Whether one run of `prog` did nothing where the other did not finish:
/// a program on the environment reaches its runaway only if a subscribe, a
/// timer or a process answers in time.
pub(crate) fn environment_stopped_it(prog: &str, a: &Outcome, b: &Outcome) -> bool {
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
        "effect::custom",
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
        "audio::",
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
            "sqlite::", "http::", "audio::",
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
/// The routes a subject's sessions run on.
pub fn session_routes(code: &str) -> &'static [Route] {
    if callable::has_header(code) {
        &[Route::InLanguage, Route::Dispatch]
    } else {
        &[Route::InLanguage]
    }
}
