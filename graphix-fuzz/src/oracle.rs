use crate::{
    Mode, callable, cleanup_enabled,
    outcome::{
        Containment, OracleTier, Outcome, Route, Strength, environment_stopped_it,
        oracle_tier, render, session_routes, twin_violation,
    },
    par_enabled,
    persistent::{PersistentPool, check_contamination, cleanup_check},
    subject::{
        CheckOnly, NoImage, RunOpts, Session, SessionImage, Subject, check_only,
        check_only_with, cold_warm, cold_warm_sessions, restorable, run_session,
        run_subject, sessions_enabled, sessions_sampled,
    },
    tm::tm_error_head,
    worker::{ACTIVATION_BUDGET, self_cpu},
};
use compact_str::{CompactString, format_compact};
use graphix_package_core::testing::TestCtx;
use std::{fmt, str::FromStr, time::Duration};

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
    /// Embedder callable recycle with reuse off (`reference`) vs on (`tested`)
    /// under `Mode`.
    CallableReuse(Mode),
    /// A multi-input REPL session (`// repl-v1:`) diverged across check,
    /// interp, jit, or forced-par.
    Repl,
}

/// The label of one session run, for a finding's outcome fields.
fn session_label(mode: Mode, route: Route, session: Session) -> CompactString {
    let route = match route {
        Route::InLanguage => "",
        Route::Dispatch => "/dispatch",
        Route::DispatchRecycle => "/recycle",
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
            (Pair::CallableReuse(Mode::Interp | Mode::Par | Mode::Unpruned), _) => {
                "callable reuse bug (revived callable != freshly compiled callable, interp)"
            }
            (Pair::CallableReuse(Mode::Jit | Mode::JitPar), _) => {
                "callable reuse bug (revived callable != freshly compiled callable, jit)"
            }
            (Pair::Repl, _) => {
                "REPL session bug (multi-input check/interp/jit/par divergence)"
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
    pub(crate) fn of(a: &Outcome, b: &Outcome) -> Self {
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
pub(crate) async fn judged(
    code: &str,
    timeout: Duration,
    activations: Option<u64>,
) -> CheckOutcome {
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
    pub(crate) mode: Mode,
    pub(crate) route: Route,
    pub(crate) session: Session,
    pub(crate) callable_reuse: bool,
}

impl Run {
    /// `mode route session [no-reuse]`, as [`Self::parse`] reads it.
    pub(crate) fn token(self) -> String {
        if self.callable_reuse {
            format!("{:?} {:?} {:?}", self.mode, self.route, self.session)
        } else {
            format!("{:?} {:?} {:?} no-reuse", self.mode, self.route, self.session)
        }
    }

    pub(crate) fn parse(s: &str) -> Option<Self> {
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
            "DispatchRecycle" => Route::DispatchRecycle,
            _ => return None,
        };
        let session = match w.next()? {
            "NoCache" => Session::NoCache,
            "Cold" => Session::Cold,
            "Warm" => Session::Warm,
            "Watched" => Session::Watched,
            _ => return None,
        };
        let callable_reuse = match w.next() {
            None => true,
            Some("no-reuse") if w.next().is_none() => false,
            Some(_) => return None,
        };
        Some(Run { mode, route, session, callable_reuse })
    }

    /// The node-walk's run of the same path.
    pub(crate) fn node_walk(self) -> Self {
        let mode = match self.mode {
            Mode::Jit => Mode::Interp,
            Mode::JitPar => Mode::Par,
            m => m,
        };
        Run { mode, ..self }
    }

    /// The reference run of the pair that tests `self` (`Pair::runs`), or
    /// `None` for the root unpruned serial node-walk.
    pub(crate) fn reference(self) -> Option<Self> {
        Some(match self.session {
            Session::Warm if self.mode == Mode::JitPar => {
                Run::plain(self.mode, self.route)
            }
            Session::Warm => Run { session: Session::Cold, ..self },
            Session::Cold | Session::Watched => Run { session: Session::NoCache, ..self },
            Session::NoCache => match (self.mode, self.route, self.callable_reuse) {
                (_, Route::DispatchRecycle, true) => {
                    Run { callable_reuse: false, ..self }
                }
                (Mode::Jit | Mode::Par | Mode::JitPar, Route::DispatchRecycle, false) => {
                    Run::no_reuse(Mode::Interp, Route::DispatchRecycle)
                }
                (Mode::Interp, Route::DispatchRecycle, false) => {
                    Run::plain(Mode::Interp, Route::InLanguage)
                }
                (Mode::Jit | Mode::Par | Mode::JitPar, route, _) => {
                    Run::plain(Mode::Interp, route)
                }
                (Mode::Interp, Route::Dispatch, _) => {
                    Run::plain(Mode::Interp, Route::InLanguage)
                }
                (Mode::Interp, Route::InLanguage, _) => {
                    Run::plain(Mode::Unpruned, Route::InLanguage)
                }
                (Mode::Unpruned, _, _) => return None,
            },
        })
    }

    pub(crate) const fn plain(mode: Mode, route: Route) -> Self {
        Run { mode, route, session: Session::NoCache, callable_reuse: true }
    }

    pub(crate) const fn no_reuse(mode: Mode, route: Route) -> Self {
        Run { mode, route, session: Session::NoCache, callable_reuse: false }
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
            Pair::Repl => ("repl/interp", "repl/tested"),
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
            Pair::CallableReuse(m) => {
                return (
                    format_compact!("{}/recycle/fresh", mode_label(m)),
                    format_compact!("{}/recycle/reuse", mode_label(m)),
                );
            }
        };
        (reference.into(), tested.into())
    }

    /// The reference and tested runs of a comparison; `None` for the
    /// findings that are not one.
    pub(crate) fn runs(self) -> Option<(Run, Run)> {
        let (i, j) = (Route::InLanguage, Route::Dispatch);
        let session =
            |mode, route, session| Run { mode, route, session, callable_reuse: true };
        Some(match self {
            Pair::Engine => (Run::plain(Mode::Interp, i), Run::plain(Mode::Jit, i)),
            Pair::EngineDispatch => {
                (Run::plain(Mode::Interp, j), Run::plain(Mode::Jit, j))
            }
            Pair::Route => (Run::plain(Mode::Interp, i), Run::plain(Mode::Interp, j)),
            Pair::CallableReuse(m) => (
                Run::no_reuse(m, Route::DispatchRecycle),
                Run::plain(m, Route::DispatchRecycle),
            ),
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
            | Pair::Unparsed
            | Pair::Repl => {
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
            Pair::CallableReuse(_) => 5,
            _ => 0,
        }
    }
}

/// Every comparison a subject owes, in the order they are judged: the
/// engines, then (a callable) the dispatch route's engines, the route pair
/// and callable reuse on both engines, then each engine's image sessions
/// (the forked JIT's included), then the forked runs, the unpruned walk
/// and each engine's watched run. A program whose values are not comparable
/// owes them all at kind strength.
pub(crate) fn comparisons(code: &str, sessions: bool) -> Vec<Pair> {
    // an Excluded program still owes every comparison of outcome kinds
    let mut out = vec![Pair::Engine];
    if callable::has_header(code) {
        out.extend([
            Pair::EngineDispatch,
            Pair::Route,
            Pair::CallableReuse(Mode::Interp),
            Pair::CallableReuse(Mode::Jit),
        ]);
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
pub(crate) enum Job {
    Plain(Run),
    Sessions { mode: Mode, route: Route, warm: bool, par_warm: bool },
}

pub(crate) async fn do_job(
    code: &str,
    job: Job,
    timeout: Duration,
    opts: RunOpts,
) -> Vec<(Run, Outcome)> {
    match job {
        Job::Plain(r) => {
            log_run("RUN", r);
            let opts = RunOpts {
                watched: r.session == Session::Watched,
                callable_reuse: r.callable_reuse,
                ..opts
            };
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
pub(crate) fn serial_runs() -> bool {
    static ON: std::sync::LazyLock<bool> = std::sync::LazyLock::new(|| {
        std::env::var_os("GRAPHIX_FUZZ_SERIAL_RUNS").is_some()
    });
    *ON
}

pub(crate) fn log_run(what: &str, r: Run) {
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
pub(crate) async fn run_one(code: &str, run: Run, budget: Duration) -> Outcome {
    log_run("RUN", run);
    let o = run_one_inner(code, run, budget).await;
    log_run("DONE", run);
    o
}

pub(crate) async fn run_one_inner(code: &str, run: Run, budget: Duration) -> Outcome {
    match run.session {
        Session::NoCache => {
            let opts =
                RunOpts { callable_reuse: run.callable_reuse, ..RunOpts::default() };
            run_subject(code, run.mode, run.route, SessionImage::None, budget, opts)
                .await
                .outcome
        }
        Session::Watched => {
            let opts = RunOpts {
                watched: true,
                callable_reuse: run.callable_reuse,
                ..RunOpts::default()
            };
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
pub(crate) enum Settled {
    Agree,
    /// The ladder found nothing stable to say: containment, slowness or
    /// the nondeterminism a non-`Exact` tier allows.
    Drop,
    Diverge(Pair, Outcome, Outcome),
    /// A runtime failed to start due to OS resource limits.
    Harness(String),
}

/// A subject's runs, made as its comparisons ask for them.
pub(crate) struct Oracle<'a> {
    code: &'a str,
    tier: OracleTier,
    timeout: Duration,
    /// The live activations each run may hold, where they differ from the
    /// process's budget.
    activations: Option<u64>,
    pub(crate) runs: Vec<(Run, Outcome)>,
    /// Runs before this index have been scanned for a twin violation.
    scanned: usize,
    /// A confirm step decided a comparison, so the agreement says nothing
    /// stable about the program.
    pub(crate) confirmed: bool,
}

impl<'a> Oracle<'a> {
    pub(crate) fn new(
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

    pub(crate) fn get(&self, run: Run) -> &Outcome {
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
    pub(crate) async fn stalled(&self, run: Run, budget: Duration) -> Option<Outcome> {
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
        let opts = RunOpts {
            watch_progress: true,
            watched,
            callable_reuse: run.callable_reuse,
            ..self.opts()
        };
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
                    let cold = Run {
                        mode: cold_mode,
                        route: r.route,
                        session: Session::Cold,
                        callable_reuse: true,
                    };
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
    pub(crate) async fn make(&mut self, pairs: &[Pair]) {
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
    pub(crate) async fn construction(&mut self) -> Option<Divergence> {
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
        if e.build_only {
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
    pub(crate) fn type_violation(&self) -> Option<Divergence> {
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
    pub(crate) fn needs_jit_par_fallback(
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

    pub(crate) fn runtime_contained(&self, pair: Pair, a: &Outcome, b: &Outcome) -> bool {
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
    pub(crate) async fn settle(&mut self, pair: Pair) -> Settled {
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
                let opts = RunOpts { callable_reuse: run.callable_reuse, ..opts };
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
    pub(crate) fn recorded(&self) -> Recorded {
        let verdict = self.verdict();
        let (a, b) = Pair::Engine.runs().expect("a comparison");
        let why = match (verdict, self.get(a), self.get(b)) {
            (
                Verdict::Rejected,
                Outcome::CompileErr(crate::outcome::CompileErr { msg: e, .. })
                | Outcome::RuntimeErr(e),
                _,
            ) => Some(tm_error_head(e).replace('\t', " ")),
            (Verdict::Contained, Outcome::Timeout(ca), Outcome::Timeout(cb)) => {
                Some(format!("{ca:?}/{cb:?}"))
            }
            _ => None,
        };
        Recorded { verdict, why }
    }

    pub(crate) fn verdict(&self) -> Verdict {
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
pub(crate) fn slow_budget(timeout: Duration) -> Duration {
    (timeout * 8).max(Duration::from_secs(60))
}

/// The longest a healthy `check-one` of `code` takes: its first runs (the
/// engine group, two cold-then-warm sessions per route, the forked pair,
/// the check, a twin's rerun) and every run its comparisons' ladders may
/// remake at the slow budget (a session's cold and warm runs are one job,
/// so either remakes both), each run with its shutdown grace.
pub(crate) fn check_deadline(code: &str, timeout: Duration) -> Duration {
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
pub(crate) enum BatchOutcome {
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
pub(crate) async fn first_pass_persistent(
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
