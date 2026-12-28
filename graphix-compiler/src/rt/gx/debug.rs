//! The runtime's side of the debugger (`design/debugger.md`): the
//! sessions attached, what each watches, and the questions only the
//! runtime's thread can answer. Typed data in and out; the service
//! (`crate::rt::debug`) owns the wire.

use super::{EmbedderWrite, GX, SETS};
use crate::rt::{CompRes, GXEvent, GXHandle, debug::SessionId};
use crate::{
    BindId, ExecState, Refs, SourcePosition,
    env::{Bind, Env},
    explain::{self, Because},
    expr::{ExprId, ModPath, Origin},
    is_lowered,
    seek::{BindSource, covering, in_file},
    typ::{Naked, Type},
};
use anyhow::{Result, anyhow};
use arcstr::ArcStr;
use compact_str::CompactString;
use netidx_core::path::Path as NPath;
use netidx_value::Value;
use nohash::{IntMap, IntSet};
use poolshark::{global::GPooled, local::LPooled};
use smallvec::SmallVec;
use std::{
    collections::VecDeque,
    fmt, mem,
    path::{Path, PathBuf},
};
use tokio::sync::{
    mpsc::{self, error::TrySendError},
    oneshot,
};
use triomphe::Arc;

/// How deep [`GX::why`] follows reads with no value.
const WHY_DEPTH: usize = 32;
/// Maximum total nodes [`GX::why`] visits in a single query.
const WHY_MAX_NODES: usize = 256;
/// The cycles the log keeps.
const LOG_CYCLES: usize = 256;
/// The deliveries the log keeps of one cycle.
const LOG_WIDTH: usize = 128;
/// The bindings [`Sessions::known`] holds before it first looks for the
/// ones the program deleted.
const KNOWN: usize = 1024;
/// Maximum byte length of a pre-formatted value retained in the cycle log.
const LOG_VALUE_MAX_BYTES: usize = 256;

/// A binding as the debugger tells of it: its record, and its type as a
/// snapshot that shares no live inference cell with the program. Type
/// cells are cycle-collected and stay alive while referenced, while a
/// session prints on its own thread; taking the snapshot on the runtime's
/// thread keeps session threads off live compiler cells.
#[derive(Debug, Clone)]
pub(crate) struct Named {
    bind: Arc<Bind>,
    pub(crate) typ: Type,
}

impl Named {
    pub(crate) fn of(bind: &Arc<Bind>) -> Self {
        Named { bind: bind.clone(), typ: bind.typ.snapshot() }
    }

    pub(crate) fn id(&self) -> BindId {
        self.bind.id
    }

    pub(crate) fn name(&self) -> &CompactString {
        &self.bind.name
    }

    pub(crate) fn scope(&self) -> &ModPath {
        &self.bind.scope
    }

    pub(crate) fn pos(&self) -> SourcePosition {
        self.bind.pos
    }

    pub(crate) fn ori(&self) -> &Origin {
        &self.bind.ori
    }
}

/// Why a debugger [`Op::Write`] was refused before queuing.
pub(crate) enum WriteErr {
    Exited,
    Missing,
    Mismatch(Type),
}

/// What a session asks of the runtime's thread.
pub(crate) enum Op {
    Attach {
        session: SessionId,
        events: mpsc::Sender<Fired>,
    },
    Detach {
        session: SessionId,
    },
    /// Compile `text` as a REPL input; what its expressions produce goes
    /// to the session, never to the embedder. An [`Op::Cycle`] sent after
    /// it waits out their first cycle.
    Eval {
        session: SessionId,
        text: ArcStr,
        rt: GXHandle,
        res: oneshot::Sender<Result<CompRes>>,
    },
    /// Send [`Fired::Cycled`] with `token` once the next cycle has run:
    /// after everything that cycle produced for the session, and after
    /// every write and compile asked before this.
    Cycle {
        session: SessionId,
        token: u64,
    },
    /// Write `v` to `id` as an embedder does, and [`Op::Cycle`] in one:
    /// the cycle that answers `token` is the one that delivers the write,
    /// unless the program is held, when the write waits.
    Write {
        session: SessionId,
        id: BindId,
        v: Value,
        src_typ: Option<Type>,
        token: u64,
        res: oneshot::Sender<std::result::Result<(), WriteErr>>,
    },
    /// Send [`Fired::Held`] with `token` once the program is held: at
    /// once if it is.
    WhenHeld {
        session: SessionId,
        token: u64,
    },
    /// Tell every session each delivery to `ids`, from now until an
    /// [`Op::Unwatch`] of the number this answers; with `stop`, hold the
    /// program after the cycle of one that meets it.
    Watch {
        ids: SmallVec<[BindId; 1]>,
        stop: Option<Stop>,
        res: oneshot::Sender<u64>,
    },
    /// Hold the program: no cycle of its own starts until a session
    /// continues or steps it. Answers the cycle the next one would be.
    Pause {
        session: SessionId,
        res: oneshot::Sender<u64>,
    },
    Continue {
        session: SessionId,
    },
    /// Run until `cycles` more cycles have done the program's work, then
    /// hold it.
    Step {
        session: SessionId,
        cycles: u64,
    },
    /// The last `last` cycles that delivered something to a binding the
    /// program's author wrote, oldest first.
    Cycles {
        last: usize,
        res: oneshot::Sender<Vec<Logged>>,
    },
    Unwatch {
        watch: u64,
        res: oneshot::Sender<bool>,
    },
    Why {
        id: BindId,
        res: oneshot::Sender<Option<Why>>,
    },
    /// The fused blocks that compute a place in a file whose path ends in
    /// `file`: one for each instance fused.
    FusedAt {
        file: PathBuf,
        line: i32,
        column: Option<i32>,
        res: oneshot::Sender<Vec<Fused>>,
    },
    State {
        res: oneshot::Sender<State>,
    },
}

/// What the runtime tells a session, as it happens.
#[derive(Clone)]
pub(crate) enum Fired {
    Value {
        expr: ExprId,
        value: Value,
    },
    /// The cycle an [`Op::Cycle`] waited for has run; `held` where the
    /// program was held, so that cycle delivered nothing of its own.
    Cycled {
        token: u64,
        held: bool,
    },
    Watch {
        watch: u64,
        bind: Named,
        cycle: u64,
        value: Option<Value>,
    },
    /// The program is held, as of `cycle`.
    Paused {
        cycle: u64,
        by: Paused,
        delivered: Option<Logged>,
    },
    /// The answer to an [`Op::WhenHeld`], after the [`Fired::Paused`] of
    /// the hold it waited for.
    Held {
        token: u64,
        cycle: u64,
    },
    /// A pending [`Op::Cycle`], [`Op::Write`], or [`Op::WhenHeld`] failed
    /// because the program exited (`Control::exit`).
    Exited {
        token: u64,
    },
    Running,
}

/// Why the program is held.
#[derive(Clone, Copy)]
pub(crate) enum Paused {
    Asked,
    Stepped,
    Break { watch: u64 },
}

/// When a watch holds the program.
#[derive(Clone)]
pub(crate) enum Stop {
    Fires,
    NoValue,
    Equals {
        /// Target value for equality; normalized via `ExecCtx::ref_targets`
        /// when `out.typ.compares_refs(&env)` held at break installation.
        want: Value,
        /// Printed representation captured before normalization so `info`
        /// never exposes internal reference-target arrays.
        shown: ArcStr,
    },
}

impl Stop {
    fn met(
        &self,
        ctx: &mut ExecState,
        bind_typ: &Type,
        delivered: Option<&Value>,
    ) -> bool {
        match (self, delivered) {
            (Stop::Fires, Some(_)) | (Stop::NoValue, None) => true,
            (Stop::Equals { want, .. }, Some(v)) => {
                let control = ctx.control.clone();
                crate::with_control(&control, || {
                    let norm = if bind_typ.compares_refs(&ctx.env) {
                        Some(ctx.view().ref_targets(bind_typ, v))
                    } else {
                        None
                    };
                    if ctx.control.interrupted() {
                        return false;
                    }
                    let actual = norm.as_ref().unwrap_or(v);
                    crate::node::coretraits::with_value_hooks(&mut ctx.view(), || {
                        want == actual
                    })
                })
            }
            (Stop::Fires, None)
            | (Stop::NoValue, Some(_))
            | (Stop::Equals { .. }, None) => false,
        }
    }
}

#[cfg(test)]
thread_local! {
    /// The bytes this thread's formatters have handed a [`CappedWrite`].
    static OFFERED: std::cell::Cell<usize> = const { std::cell::Cell::new(0) };
}

struct CappedWrite {
    buf: LPooled<String>,
    cap: usize,
    truncated: bool,
}

impl CappedWrite {
    fn new(cap: usize) -> Self {
        Self { buf: LPooled::take(), cap, truncated: false }
    }

    fn finish(mut self) -> ArcStr {
        if self.truncated {
            self.buf.push('…');
        }
        ArcStr::from(self.buf.as_str())
    }
}

impl fmt::Write for CappedWrite {
    fn write_str(&mut self, s: &str) -> fmt::Result {
        #[cfg(test)]
        OFFERED.with(|n| n.set(n.get() + s.len()));
        if self.truncated {
            return Err(fmt::Error);
        }
        let rem = self.cap.saturating_sub(self.buf.len());
        if s.len() <= rem {
            self.buf.push_str(s);
            Ok(())
        } else {
            let mut end = rem;
            while end > 0 && !s.is_char_boundary(end) {
                end -= 1;
            }
            self.buf.push_str(&s[..end]);
            self.truncated = true;
            Err(fmt::Error)
        }
    }
}

fn format_logged_value(v: &Value) -> ArcStr {
    let mut w = CappedWrite::new(LOG_VALUE_MAX_BYTES);
    let _ = Naked(v).fmt_capped(&mut w, LOG_VALUE_MAX_BYTES);
    w.finish()
}

/// A delivered value retained in the debugger's cycle log: either a small,
/// resource-free scalar kept as a [`Value`] (formatted only if requested), or
/// a bounded pre-formatted string so handles drop immediately and large
/// collections are never pinned.
#[derive(Clone)]
pub(crate) enum LoggedValue {
    Scalar(Value),
    Text(ArcStr),
}

impl LoggedValue {
    pub(crate) fn of(v: &Value) -> Self {
        match v {
            Value::Null
            | Value::Bool(_)
            | Value::U8(_)
            | Value::I8(_)
            | Value::U16(_)
            | Value::I16(_)
            | Value::U32(_)
            | Value::V32(_)
            | Value::I32(_)
            | Value::Z32(_)
            | Value::U64(_)
            | Value::V64(_)
            | Value::I64(_)
            | Value::Z64(_)
            | Value::F32(_)
            | Value::F64(_)
            | Value::Decimal(_)
            | Value::DateTime(_)
            | Value::Duration(_) => Self::Scalar(v.clone()),
            Value::String(s) if s.len() <= LOG_VALUE_MAX_BYTES => Self::Scalar(v.clone()),
            _ => Self::Text(format_logged_value(v)),
        }
    }
}

/// What one cycle delivered to the bindings the program's author wrote:
/// each with its value, or none where it went to no value. `more` counts
/// those past [`LOG_WIDTH`].
#[derive(Clone)]
pub(crate) struct Logged {
    pub(crate) cycle: u64,
    pub(crate) delivered: Vec<(Named, Option<LoggedValue>)>,
    pub(crate) more: usize,
}

/// A binding as the store holds it: its value, if it has one, and the
/// cycle of its last delivery, if it had any.
#[derive(Debug, Clone)]
pub(crate) struct Held {
    pub(crate) bind: Named,
    pub(crate) value: Option<Value>,
    pub(crate) written: Option<u64>,
}

pub(crate) struct Why {
    pub(crate) held: Held,
    pub(crate) source: Option<BindSource>,
    pub(crate) reads: Vec<Why>,
    pub(crate) again: bool,
}

/// A fused block as a box: its text, type and last output
/// ([`BindSource::fused`]), and the bindings it reads as they stand.
pub(crate) struct Fused {
    pub(crate) source: BindSource,
    pub(crate) inputs: Vec<Held>,
}

/// How the debugger stands.
pub(crate) struct State {
    pub(crate) sessions: usize,
    pub(crate) held: bool,
    /// The cycles of work a step still owes.
    pub(crate) stepping: u64,
    pub(crate) watches: Vec<Watching>,
}

/// One binding a watch covers: the watch's number, and what holds the
/// program where it is a break.
pub(crate) struct Watching {
    pub(crate) n: u64,
    pub(crate) bind: Named,
    pub(crate) stop: Option<Stop>,
}

/// `bind` as it stands; `None` once its instance has been deleted.
pub(crate) fn held(ctx: &ExecState, bind: &Arc<Bind>) -> Option<Held> {
    if ctx.control.lives().is_deleted(bind.id) {
        return None;
    }
    let bind = Named::of(bind);
    let var = ctx.rt.var_of(bind.id());
    let entry = ctx.rt.store.get(&var.id());
    Some(Held {
        bind,
        value: entry.filter(|(tv, _)| !tv.is_bottom()).map(|(tv, _)| tv.value_cloned()),
        written: entry.and_then(|(_, at)| at.cycle()),
    })
}

struct Watch {
    n: u64,
    bind: Named,
    stop: Option<Stop>,
}

/// One connection: where it is told things, and what it waits on.
struct Session {
    events: mpsc::Sender<Fired>,
    /// The tokens of the [`Op::Cycle`]s the next cycle answers.
    awaited: SmallVec<[u64; 2]>,
    /// The tokens of the [`Op::WhenHeld`]s the next hold answers.
    waiting: SmallVec<[u64; 1]>,
}

fn send_to(events: &mpsc::Sender<Fired>, droppable: bool, fired: Fired) -> bool {
    match events.try_send(fired) {
        Ok(()) => true,
        // CR claude for claude: [bug/medium] A queue full of `Fired::Watch` events,
        // which are meant to be dropped, evicts the session as soon as a reply or a
        // `Paused` comes, because those are not droppable. So a session that watches a
        // busy program and waits for a break is disconnected at the moment the break is
        // met: the client prints "the debugger closed the connection" and exits 1, and
        // the program is left held. It happened in 5 of 6 runs of the probe. Keep the
        // watch events out of the last slots (send one only while the channel has
        // capacity in reserve), or give replies and control events their own channel.
        // probe: design/review-2026-12-26/repro/x-debugger-busy-session-dropped.sh Also
        // reported as (c-debug-01) with c-debug-busy-session-evicted.sh.
        // (x-debugger-02)
        Err(TrySendError::Full(_)) => droppable,
        Err(TrySendError::Closed(_)) => false,
    }
}

/// Enqueue `fired` on `s` without blocking. Returns `false` when the session
/// is closed or stalled on a non-droppable control/reply event and should be evicted.
fn send_event(s: &Session, fired: Fired) -> bool {
    let droppable = match fired {
        Fired::Watch { .. } => true,
        Fired::Value { .. } => s.awaited.is_empty(),
        Fired::Cycled { .. }
        | Fired::Paused { .. }
        | Fired::Held { .. }
        | Fired::Exited { .. }
        | Fired::Running => false,
    };
    send_to(&s.events, droppable, fired)
}

fn tell_sessions(
    by_id: &mut IntMap<SessionId, Session>,
    except: Option<SessionId>,
    fired: Fired,
) {
    by_id.retain(|id, s| {
        if Some(*id) == except {
            return true;
        }
        send_event(s, fired.clone())
    });
}

/// The debugger's state. It is the program's, not a session's: a hold, a
/// watch, a break and the cycle log outlive the session that made them,
/// so asking one thing at a time, each from a session of its own, builds
/// on what was asked before. Until a session first attaches a cycle pays
/// one branch for all of it.
#[derive(Default)]
pub(super) struct Sessions {
    by_id: IntMap<SessionId, Session>,
    /// A session has attached: from then on the log is kept and the
    /// watches looked at.
    used: bool,
    /// No cycle of the program's starts, unless `steps` are owed.
    held: bool,
    /// The cycles that do the program's work still to run before it is
    /// held again.
    steps: u64,
    /// The last cycles that delivered something.
    log: VecDeque<Logged>,
    /// Each binding a cycle delivered to, as the log tells of it: `None`
    /// for one it leaves out ([`logs`]). The ones the program has
    /// deleted are dropped each time this outgrows `known_cap`.
    known: IntMap<BindId, Option<Named>>,
    known_cap: usize,
    watches: Vec<Watch>,
    /// The watches numbered so far.
    watched: u64,
    /// What sessions compiled, each by the session shown its values: none
    /// of it is the embedder's to see, that session gone or not.
    exprs: IntMap<ExprId, SessionId>,
}

impl Sessions {
    /// No session, the program held from its start where `held`.
    pub(super) fn starting(held: bool) -> Self {
        Self { held, ..Self::default() }
    }

    /// Whether a session has ever attached.
    pub(super) fn used(&self) -> bool {
        self.used
    }

    /// Whether the program is held now.
    pub(super) fn held(&self) -> bool {
        self.held && self.steps == 0
    }

    /// Whether a session waits for a cycle to end.
    pub(super) fn awaited(&self) -> bool {
        self.by_id.values().any(|s| !s.awaited.is_empty())
    }

    pub(super) fn owns(&self, id: &ExprId) -> bool {
        self.exprs.contains_key(id)
    }

    /// `id` was deleted: no session's any more.
    pub(super) fn forget(&mut self, id: &ExprId) {
        self.exprs.remove(id);
    }

    /// Fail every pending cycle or hold wait once the program has exited so
    /// attached debugger sessions do not block forever.
    pub(super) fn fail_pending_exited(&mut self) {
        self.by_id.retain(|_, s| {
            let Session { events, awaited, waiting } = s;
            for token in awaited.drain(..).chain(waiting.drain(..)) {
                if !send_to(events, false, Fired::Exited { token }) {
                    return false;
                }
            }
            true
        });
    }

    /// Take out of `updated` the roots no session compiled: a held
    /// cycle runs none of the program's.
    pub(super) fn park(
        &self,
        updated: &mut IntMap<ExprId, bool>,
    ) -> LPooled<Vec<(ExprId, bool)>> {
        let mut parked: LPooled<Vec<(ExprId, bool)>> = LPooled::take();
        updated.retain(|id, init| {
            let ours = self.owns(id);
            if !ours {
                parked.push((*id, *init))
            }
            ours
        });
        parked
    }

    /// Tell every session but `except`.
    fn tell(&mut self, except: Option<SessionId>, fired: Fired) {
        tell_sessions(&mut self.by_id, except, fired);
    }

    /// Hold the program as of `cycle`, telling every session but
    /// `except`, then answering those that wait for a hold.
    fn hold(
        &mut self,
        cycle: u64,
        by: Paused,
        delivered: Option<Logged>,
        except: Option<SessionId>,
    ) {
        self.held = true;
        self.steps = 0;
        self.tell(except, Fired::Paused { cycle, by, delivered });
        self.by_id.retain(|_, s| {
            let Session { events, waiting, .. } = s;
            for token in waiting.drain(..) {
                if !send_to(events, false, Fired::Held { token, cycle }) {
                    return false;
                }
            }
            true
        });
    }
}

/// The bindings a source reads that bear on its value: those its nodes'
/// account names, where the binding has no value and its nodes gave an
/// account; else every one it reads.
fn relevant(source: &BindSource, valued: bool) -> Vec<BindId> {
    match valued || source.because.is_empty() {
        true => source.reads.clone(),
        false => {
            let mut ids = Vec::new();
            explain::reads(&source.because, &mut ids);
            ids
        }
    }
}

fn is_fn(typ: &Type) -> bool {
    typ.with_deref(|t| matches!(t, Some(Type::Fn(_))))
}

/// `id` as the log tells of it: a binding the program's author wrote, no
/// function.
fn logs(env: &Env, id: BindId) -> Option<Named> {
    let bind = env.by_id.get(&id).filter(|b| authored(env, b))?;
    (!is_fn(&bind.typ)).then(|| Named::of(bind))
}

/// Whether the program's author wrote `b`: no lowering made its name,
/// and it is none of a package's own, an instance of one of its
/// functions included.
pub(crate) fn authored(env: &Env, b: &Bind) -> bool {
    let package = NPath::parts(&b.scope.0).next();
    !is_lowered(&b.name) && !package.is_some_and(|p| env.package_roots.contains(p))
}

impl GX {
    pub(super) async fn debug_op(&mut self, op: Op, sets: &mut Vec<EmbedderWrite>) {
        let exited = self.ctx.control.exited();
        match op {
            Op::Attach { session, events } => {
                let s = Session {
                    events,
                    awaited: SmallVec::new(),
                    waiting: SmallVec::new(),
                };
                self.debug.by_id.insert(session, s);
                self.debug.used = true
            }
            Op::Detach { session } => {
                self.debug.by_id.remove(&session);
            }
            Op::Pause { session, res } => {
                let cycle = self.ctx.rt.cycle;
                if !self.debug.held() {
                    self.debug.hold(cycle, Paused::Asked, None, Some(session))
                }
                let _ = res.send(cycle);
            }
            Op::Write { session, id, v, src_typ, token, res } => {
                if exited {
                    let _ = res.send(Err(WriteErr::Exited));
                    return;
                }
                match self.check_admits(id, &v, src_typ.as_ref()) {
                    Err(None) => {
                        let _ = res.send(Err(WriteErr::Missing));
                        return;
                    }
                    Err(Some(b)) => {
                        let _ = res.send(Err(WriteErr::Mismatch(b.typ.snapshot())));
                        return;
                    }
                    Ok(()) => (),
                }
                let mut one = SETS.take();
                one.push((id, v));
                // CR claude for claude: [bug/low] While the program is held this write
                // waits in `sets`, but a `<-` in an eval waits in the runtime's
                // `var_updates`, and `GX::deliver_pending` delivers `var_updates`
                // first. So `pause`, `set x = 1`, `x <- 2`, `continue` delivers 2 and
                // then 1 and leaves x at 1, where the same commands without the pause
                // leave it at 2. Before a quiet cycle runs, move what waits in `sets`
                // into `var_updates`, so that one queue keeps the order the writes were
                // made in. Move the embedder's writes too, which wait in `sets` during
                // a hold: queueing the session's `set` alone would put it ahead of an
                // earlier write of the embedder's. probe:
                // design/review-2026-12-26/repro/x-debugger-held-writes-out-of-order.sh
                // (x-debugger-04)
                sets.push(EmbedderWrite::Set(one));
                if let Some(s) = self.debug.by_id.get_mut(&session) {
                    s.awaited.push(token)
                }
                let _ = res.send(Ok(()));
            }
            Op::WhenHeld { session, token } => {
                if exited {
                    let keep = self
                        .debug
                        .by_id
                        .get(&session)
                        .is_some_and(|s| send_event(s, Fired::Exited { token }));
                    if !keep {
                        self.debug.by_id.remove(&session);
                    }
                    return;
                }
                let (held, cycle) = (self.debug.held(), self.ctx.rt.cycle);
                let mut evict = false;
                if let Some(s) = self.debug.by_id.get_mut(&session) {
                    match held {
                        true => evict = !send_event(s, Fired::Held { token, cycle }),
                        false => s.waiting.push(token),
                    }
                }
                if evict {
                    self.debug.by_id.remove(&session);
                }
            }
            Op::Continue { session } => {
                if self.debug.held {
                    self.debug.held = false;
                    self.debug.steps = 0;
                    self.debug.tell(Some(session), Fired::Running)
                }
            }
            Op::Step { session, cycles } => {
                if self.debug.held() {
                    self.debug.tell(Some(session), Fired::Running)
                }
                self.debug.held = true;
                self.debug.steps = cycles.max(1)
            }
            Op::Cycles { last, res } => {
                let from = self.debug.log.len().saturating_sub(last);
                let _ = res.send(self.debug.log.iter().skip(from).cloned().collect());
            }
            Op::Eval { session, text, rt, res } => {
                if exited {
                    let _ = res.send(Err(anyhow!("the program has exited")));
                    return;
                }
                // CR claude for claude: [bug/low] An eval is meant to be a REPL input
                // (design/debugger.md), but it compiles with the program's own flags,
                // and a script's lack `CFlag::ReplaceImports`. What an eval binds
                // outlives its session, so the second time a `use` is given to a
                // running program it is refused, "`len` is already imported here:
                // remove the repeated import", and `use str::len` cannot replace it; a
                // `let` given twice is fine. Compile an eval with `ReplaceImports`
                // added to the flags. probe:
                // design/review-2026-12-26/repro/t-env-a-debugger-use-refused.sh
                // (t-env-a-06)
                let r = self.compile(rt, text).await;
                self.record_compiled(&r);
                if let Ok(r) = &r {
                    self.debug.exprs.extend(r.exprs.iter().map(|e| (e.id, session)))
                }
                let _ = res.send(r);
            }
            Op::Cycle { session, token } => {
                let mut evict = false;
                if let Some(s) = self.debug.by_id.get_mut(&session) {
                    match exited {
                        true => evict = !send_event(s, Fired::Exited { token }),
                        false => s.awaited.push(token),
                    }
                }
                if evict {
                    self.debug.by_id.remove(&session);
                }
            }
            Op::Watch { ids, stop, res } => {
                self.debug.watched += 1;
                let n = self.debug.watched;
                let env = &self.ctx.env;
                let lives = self.ctx.control.lives();
                let named = ids
                    .iter()
                    .filter(|id| !lives.is_deleted(**id))
                    .filter_map(|id| env.by_id.get(id).map(Named::of));
                let watches = named.map(|bind| Watch { n, bind, stop: stop.clone() });
                self.debug.watches.extend(watches);
                let _ = res.send(n);
            }
            Op::Unwatch { watch, res } => {
                let n = self.debug.watches.len();
                self.debug.watches.retain(|w| w.n != watch);
                let _ = res.send(self.debug.watches.len() != n);
            }
            Op::Why { id, res } => {
                let mut above: LPooled<IntSet<BindId>> = LPooled::take();
                let mut visited: LPooled<IntSet<BindId>> = LPooled::take();
                let mut budget = WHY_MAX_NODES;
                let _ = res.send(self.why(id, 0, &mut above, &mut visited, &mut budget));
            }
            Op::FusedAt { file, line, column, res } => {
                let _ = res.send(self.fused_at(&file, line, column));
            }
            Op::State { res } => {
                let watching = |w: &Watch| {
                    let had = self.ctx.env.by_id.contains_key(&w.bind.id());
                    had.then(|| Watching {
                        n: w.n,
                        bind: w.bind.clone(),
                        stop: w.stop.clone(),
                    })
                };
                let _ = res.send(State {
                    sessions: self.debug.by_id.len(),
                    held: self.debug.held(),
                    stepping: self.debug.steps,
                    watches: self.debug.watches.iter().filter_map(watching).collect(),
                });
            }
        }
    }

    /// Tell each session what the cycle that just ran produced for it,
    /// take its expressions' values out of the embedder's `batch`, and
    /// hold the program where a break or the last step owed says so.
    /// `quiet` is a held cycle, which ran nothing of the program's;
    /// `stepped` a cycle that did the program's work.
    pub(super) fn debug_cycle(
        &mut self,
        batch: &mut GPooled<Vec<GXEvent>>,
        quiet: bool,
        stepped: bool,
    ) {
        let cycle = self.ctx.rt.cycle;
        let logged = (!quiet).then(|| self.delivered(cycle)).flatten();
        for e in batch.iter() {
            let GXEvent::Updated(id, v) = e else { continue };
            let Some(&sid) = self.debug.exprs.get(id) else { continue };
            let keep = self.debug.by_id.get(&sid).is_some_and(|s| {
                send_event(s, Fired::Value { expr: *id, value: v.clone() })
            });
            if !keep {
                self.debug.by_id.remove(&sid);
            }
        }
        batch.retain(|e| !matches!(e, GXEvent::Updated(id, _) if self.debug.owns(id)));
        let mut stop = None;
        {
            let Self { ctx, debug, .. } = self;
            let Sessions { by_id, watches, .. } = debug;
            for w in watches.iter() {
                let var = ctx.rt.var_of(w.bind.id());
                let Some((tv, at)) = ctx.rt.store.get(&var.id()) else { continue };
                // CR claude for claude: [bug/low] The stamp is this cycle's for a value
                // a wake recomputed too, which carries `Tag::MOVED` and is an event to
                // no reader. So a watch sends `Fired` and `break y` holds at a wake
                // where y did not fire (count(y) stays 1), and the list of what that
                // cycle delivered, which `GX::delivered` makes from the tags that
                // trigger, does not have y. Use one test for both. Reporting it in
                // both, marked as moved and not fired, loses less than skipping it: y
                // did take a new value there, which `break y == 10` should still see,
                // while a plain `break y` should hold only at a fire. probe:
                // design/review-2026-12-26/repro/c-debug-watch-counts-a-wake.sh
                // (c-debug-11)
                if at.delivered_in(cycle) {
                    let value = (!tv.is_bottom()).then(|| tv.value_cloned());
                    if !quiet
                        && stop.is_none()
                        && w.stop
                            .as_ref()
                            .is_some_and(|s| s.met(ctx, &w.bind.typ, value.as_ref()))
                    {
                        stop = Some(Paused::Break { watch: w.n });
                    }
                    if ctx.control.interrupted() {
                        return;
                    }
                    let fired =
                        Fired::Watch { watch: w.n, bind: w.bind.clone(), cycle, value };
                    tell_sessions(by_id, None, fired);
                }
            }
        }
        self.debug.by_id.retain(|_, s| {
            let Session { events, awaited, .. } = s;
            for token in awaited.drain(..) {
                if !send_to(events, false, Fired::Cycled { token, held: quiet }) {
                    return false;
                }
            }
            !events.is_closed()
        });
        if quiet {
            return;
        }
        if let Some(l) = &logged {
            if self.debug.log.len() == LOG_CYCLES {
                self.debug.log.pop_front();
            }
            self.debug.log.push_back(l.clone())
        }
        if self.debug.steps > 0 && stepped {
            self.debug.steps -= 1;
            if self.debug.steps == 0 {
                stop = stop.or(Some(Paused::Stepped))
            }
        }
        if let Some(by) = stop {
            self.debug.hold(cycle, by, logged, None)
        }
    }

    /// What this cycle delivered to the bindings the program's author
    /// wrote, functions aside, in the order they were introduced; `None`
    /// where nothing.
    fn delivered(&mut self, cycle: u64) -> Option<Logged> {
        let mut delivered = Vec::new();
        let mut more = 0;
        let env = &self.ctx.env;
        let lives = self.ctx.control.lives();
        let known = &mut self.debug.known;
        for (id, tv) in self.ctx.event.variables.own() {
            let tag = tv.tag();
            if !tag.triggers() || lives.is_deleted(id) {
                continue;
            }
            let Some(bind) = known.entry(id).or_insert_with(|| logs(env, id)) else {
                continue;
            };
            match delivered.len() < LOG_WIDTH {
                true => {
                    let value =
                        (!tag.is_bottom()).then(|| tv.with_value(LoggedValue::of));
                    delivered.push((bind.clone(), value))
                }
                false => more += 1,
            }
        }
        if known.len() > self.debug.known_cap {
            known.retain(|id, _| env.by_id.contains_key(id) && !lives.is_deleted(*id));
            self.debug.known_cap = (2 * known.len()).max(KNOWN)
        }
        delivered.sort_by_key(|(b, _)| b.id());
        (!delivered.is_empty()).then_some(Logged { cycle, delivered, more })
    }

    /// The fused blocks that compute a place ([`Op::FusedAt`]).
    fn fused_at(&self, file: &Path, line: i32, column: Option<i32>) -> Vec<Fused> {
        let mut blocks = Vec::new();
        let binds = self.ctx.env.by_id.iter().map(|(_, b)| b);
        let Some(ori) = binds.map(|b| &b.ori).find(|o| in_file(o, file)) else {
            return blocks;
        };
        let Ok(covering) = covering(ori, line, column) else { return blocks };
        let mut defs = Vec::new();
        for (_, n) in self.nodes.iter() {
            let mut refs = Refs::seeking_place(covering.clone(), defs);
            n.refs(&mut refs);
            defs = refs.take_defs();
        }
        for (_, n) in self.nodes.iter() {
            let mut refs = Refs::seeking_place(covering.clone(), defs.clone());
            n.refs(&mut refs);
            for source in refs.take_sources() {
                let inputs = self.written_reads(&source.reads);
                let held = |id: &BindId| held(&self.ctx, self.ctx.env.by_id.get(id)?);
                let inputs = inputs.iter().filter_map(held).collect();
                blocks.push(Fused { source, inputs })
            }
        }
        blocks
    }

    /// The `let` that binds `id`, and what its value reads.
    fn source_of(&self, id: BindId) -> Option<BindSource> {
        // CR claude for claude: [bug/medium] This finds the `let` alone. For a variable
        // that starts as `never()` and is given its value by a `<-`, `why` answers
        // "`never()` never has a value" and says nothing of the `<-` or of what it
        // waits for, which is what was asked. For a mutable binding also seek the
        // connects that write it, and give the text and the account of each one's right
        // side. probe: design/review-2026-12-26/repro/x-debugger-why-false-leads.sh
        // (written) Also reported as (c-debug-05) with c-debug-why-ignores-connects.sh.
        // (x-debugger-10)
        self.nodes.iter().find_map(|(_, n)| {
            let mut refs = Refs::seeking(id);
            n.refs(&mut refs);
            refs.take_sources().pop()
        })
    }

    /// `because` with each read of a name a lowering made replaced by the
    /// account of that name's own value, so what a seq's step or an on
    /// block's body says reaches the binding asked about.
    fn inline_lowered(
        &self,
        because: Vec<Because>,
        inlined: &mut LPooled<IntSet<BindId>>,
    ) -> Vec<Because> {
        let mut out = Vec::with_capacity(because.len());
        for b in because {
            match b {
                Because::Of { spec, note, parts } => {
                    let parts = self.inline_lowered(parts, inlined);
                    out.push(Because::Of { spec, note, parts })
                }
                Because::Reads(id) => {
                    let lowered =
                        self.ctx.env.by_id.get(&id).is_some_and(|b| is_lowered(&b.name));
                    match lowered.then(|| self.source_of(id)).flatten() {
                        Some(s) if !s.because.is_empty() && inlined.insert(id) => {
                            out.extend(self.inline_lowered(s.because, inlined))
                        }
                        Some(_) | None => out.push(Because::Reads(id)),
                    }
                }
            }
        }
        out
    }

    /// The bindings among `reads` an author wrote and would ask about: no
    /// function, and for a name a lowering made, what it reads in turn.
    fn written_reads(&self, reads: &[BindId]) -> LPooled<Vec<BindId>> {
        let mut out: LPooled<Vec<BindId>> = LPooled::take();
        let mut lowered: LPooled<IntSet<BindId>> = LPooled::take();
        let mut todo: LPooled<Vec<BindId>> = reads.iter().rev().copied().collect();
        while let Some(id) = todo.pop() {
            let Some(bind) = self.ctx.env.by_id.get(&id) else { continue };
            if is_lowered(&bind.name) {
                if lowered.insert(id)
                    && let Some(s) = self.source_of(id)
                {
                    todo.extend(relevant(&s, false).iter().rev().copied())
                }
            } else if authored(&self.ctx.env, bind)
                && !self.ctx.control.lives().is_deleted(id)
                && !is_fn(&bind.typ)
                && !out.contains(&id)
            {
                out.push(id)
            }
        }
        out
    }

    /// Why `id` stands as it does: its source and what that reads, each
    /// read with no value followed to its own source.
    fn why(
        &self,
        id: BindId,
        depth: usize,
        above: &mut LPooled<IntSet<BindId>>,
        visited: &mut LPooled<IntSet<BindId>>,
        budget: &mut usize,
    ) -> Option<Why> {
        let held = held(&self.ctx, self.ctx.env.by_id.get(&id)?)?;
        if *budget == 0 {
            return None;
        }
        *budget -= 1;
        if depth > WHY_DEPTH || above.contains(&id) {
            return Some(Why { held, source: None, reads: Vec::new(), again: true });
        }
        let expand = depth == 0 || held.value.is_none();
        // CR claude for claude: [bug/medium] A binding already accounted for elsewhere
        // in the answer comes back with `source: None`, which `proto::Why` defines as
        // bound by nothing in the program, and the client says so: in `let now = e ~ 1;
        // let a = now + 1; let b = now + 2; let both = a + b`, `why both` explains now
        // under a and says under b that nothing binds it. The depth cap just above has
        // the same trouble: it sets `again`, defined as a binding that feeds itself,
        // for a chain with no loop. Make the outcome one field of `Why` that names the
        // case (accounted for, shown above, feeds itself, cut at a cap, bound by
        // nothing). probe:
        // design/review-2026-12-26/repro/c-debug-why-revisited-binding.sh (c-debug-03)
        if expand && !visited.insert(id) {
            return Some(Why { held, source: None, reads: Vec::new(), again: false });
        }
        let source = expand.then(|| self.source_of(id)).flatten();
        let mut reads = Vec::new();
        let mut source = source;
        if let Some(s) = source.as_mut() {
            above.insert(id);
            let mut inlined: LPooled<IntSet<BindId>> = LPooled::take();
            s.because = self.inline_lowered(mem::take(&mut s.because), &mut inlined);
            let mut ids = self.written_reads(&relevant(s, held.value.is_some()));
            for r in ids.drain(..) {
                if *budget == 0 {
                    break;
                }
                if let Some(w) = self.why(r, depth + 1, above, visited, budget) {
                    reads.push(w);
                }
            }
            above.remove(&id);
        }
        Some(Why { held, source, reads, again: false })
    }
}

#[cfg(test)]
mod test {
    use super::{OFFERED, format_logged_value};
    use arcstr::ArcStr;
    use netidx_value::{ValArray, Value};

    /// A logged value formats a prefix of a large leaf, not the whole leaf.
    #[test]
    fn logged_value_formats_a_prefix_of_large_leaves() {
        let bytes = Value::Bytes(bytes::Bytes::from(vec![0x5au8; 1 << 20]).into());
        let quoted = Value::String(ArcStr::from(r#"x"y[z]"#.repeat(1 << 16)));
        for leaf in [bytes, quoted] {
            let v = Value::Array(ValArray::from_iter([Value::I64(7), leaf]));
            OFFERED.set(0);
            let text = format_logged_value(&v);
            let offered = OFFERED.get();
            assert!(offered <= 1024, "{offered} bytes formatted for {text}");
        }
    }
}
