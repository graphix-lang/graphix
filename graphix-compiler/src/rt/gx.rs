use crate::rt::{JitUnavailable, ProgramImage, RegistrationImage};
use crate::{
    BindId, CFlag, CustomBuiltinType, ExecState, FAILURE_TARGET, FusionStats, Late, Node,
    PrintFlag, Saved, Scope, TagValue, View, WriteTarget, diagnostic_site,
    env::Bind,
    expr::{
        self, Expr, ExprId, ExprKind, Load, ModPath, Origin, Probes, ResolverRef,
        Resolvers, RootFile, Sig, Source, join_in_order,
    },
    format_with_flags, fusion_on,
    ide::{Ide, IdeMode},
    image::{JIT_ARENA_OOM, ProgramRoot},
    node::{
        coretraits, genn,
        lambda::LambdaDef,
        place::{self, VarUpdate},
    },
    shown_type,
    typ::{
        FnType, TVar, Type, bounds,
        tvar::{AtLevel, Level, current_level},
    },
};
use ahash::AHashSet;
use anyhow::{Context, Result, anyhow, bail};
use arcstr::ArcStr;
use bytes::Bytes;
use compact_str::format_compact;
use enumflags2::BitFlags;
use futures::{FutureExt, Stream, StreamExt, stream::SelectAll};
use log::{debug, error, info, warn};
use netidx_core::pack::PackError;
use netidx_value::{ValArray, Value};
use nohash::IntMap;
use poolshark::{
    global::{GPooled, Pool},
    local::LPooled,
};
use smallvec::{SmallVec, smallvec};
use std::{
    cell::RefCell,
    collections::{BTreeMap, VecDeque, hash_map::Entry},
    future, mem,
    panic::AssertUnwindSafe,
    result,
    task::Poll,
    time::Duration,
};
use tokio::{
    select,
    sync::{
        Notify,
        mpsc::{self as tmpsc, UnboundedReceiver},
        oneshot,
    },
    task::{JoinError, JoinSet},
    time::{self, Instant},
};
use triomphe::Arc;

use crate::rt::{
    Callable, CallableId, CompExp, CompRes, GXConfig, GXEvent, GXHandle, Ref, Settle,
    ToGX, TraceEvent, TraceSegment, admit, gxrt::Via,
};

static TRACE_EVENTS: std::sync::LazyLock<Pool<Vec<TraceEvent>>> =
    std::sync::LazyLock::new(|| Pool::new(4, 8192));

/// The sets an embedder's writes and a callable's arguments travel in.
pub(crate) static SETS: std::sync::LazyLock<Pool<Vec<(BindId, Value)>>> =
    std::sync::LazyLock::new(|| Pool::new(64, 1024));

/// Whether `t` reaches an open type variable with no concrete lower bound
/// before `bounds::end` settles unconstrained cells to bottom or upper bounds.
fn arg_has_undecided_cell(t: &Type) -> bool {
    fn go(t: &Type, seen: &RefCell<LPooled<AHashSet<usize>>>) -> bool {
        t.first_open(&|tv| {
            if !seen.borrow_mut().insert(tv.cell_addr()) {
                return false;
            }
            let mut reach: LPooled<AHashSet<usize>> = LPooled::take();
            let mut work: SmallVec<[TVar; 4]> = smallvec![tv.clone()];
            let mut concrete: SmallVec<[Type; 4]> = SmallVec::new();
            reach.insert(tv.cell_addr());
            while let Some(v) = work.pop() {
                for l in v.cell_lower() {
                    match &l {
                        Type::Bottom => (),
                        Type::TVar(u) => match u.binding() {
                            Some(b) => concrete.push(b),
                            None if reach.insert(u.cell_addr()) => work.push(u.clone()),
                            None => (),
                        },
                        _ => concrete.push(l),
                    }
                }
            }
            if concrete.is_empty() {
                return true;
            }
            seen.borrow_mut().extend(reach.iter().copied());
            concrete.iter().any(|l| go(l, seen))
        })
        .is_some()
    }
    go(t, &RefCell::new(LPooled::take()))
}

/// If argument `arg_idx` is an inferred contravariant parameter whose only
/// constraint is a unique concrete upper bound `T` (e.g. `let f = |v| { x <- v; null }`
/// where `x: bool`, or `let f = |x| select x { `A => 1, `B => 2 }`), return `T`
/// so the callable checks arguments against `T`. Any declared variable,
/// predicate/trait bound, or cell shared elsewhere in `ftype` returns `None`.
fn sole_contravariant_bound(ftype: &FnType, arg_idx: usize) -> Option<Type> {
    let Type::TVar(root) = &ftype.args[arg_idx].typ else { return None };
    if root.is_bound() {
        return None;
    }
    let mut reach: LPooled<AHashSet<usize>> = LPooled::take();
    let mut work: SmallVec<[TVar; 4]> = smallvec![root.clone()];
    let mut upper: SmallVec<[Type; 2]> = SmallVec::new();
    reach.insert(root.cell_addr());
    while let Some(v) = work.pop() {
        if !v.generated() || !v.cell_declared().is_empty() {
            return None;
        }
        for c in v.cell_above() {
            let mut cur = c;
            loop {
                match &cur {
                    Type::Bound(_) | Type::Any | Type::Bottom | Type::Hole => {
                        return None;
                    }
                    Type::TVar(u) => match u.binding() {
                        Some(b) => cur = b,
                        None => {
                            if reach.insert(u.cell_addr()) {
                                work.push(u.clone());
                            }
                            break;
                        }
                    },
                    _ => {
                        upper.push(cur);
                        break;
                    }
                }
            }
        }
    }
    let first = upper.first()?;
    if !upper[1..].iter().all(|u| u == first) || arg_has_undecided_cell(first) {
        return None;
    }
    let occurs = |t: &Type| t.first_open(&|u| reach.contains(&u.cell_addr())).is_some();
    for (j, a) in ftype.args.iter().enumerate() {
        if j != arg_idx && occurs(&a.typ) {
            return None;
        }
    }
    if ftype.vargs.as_ref().is_some_and(occurs)
        || occurs(&ftype.rtype)
        || occurs(&ftype.throws)
    {
        return None;
    }
    Some(first.clone())
}

/// Every argument an embedder passes to a callable must have a concrete
/// type so `check_args` can validate calls at runtime.
fn check_callable_args(
    env: &crate::env::Env,
    ftype: &FnType,
    before_end: bool,
) -> Result<()> {
    for (i, arg) in ftype.args.iter().enumerate() {
        if before_end && arg_has_undecided_cell(&arg.typ) {
            if let Some(bound) = sole_contravariant_bound(ftype, i) {
                arg.typ.check_contains(env, &bound)?;
                continue;
            }
        }
        let undecided = match before_end {
            true => arg_has_undecided_cell(&arg.typ),
            false => arg.typ.has_unbound(),
        };
        if undecided {
            let typ = format_with_flags(
                PrintFlag::DerefTVars | PrintFlag::ReplacePrims,
                || format_compact!("{}", arg.typ),
            );
            match arg.label() {
                Some(name) => bail!(
                    "callable parameter `#{name}` has undecided type `{typ}`: annotate it"
                ),
                None => match arg.name() {
                    Some(name) => bail!(
                        "callable parameter `{name}` has undecided type `{typ}`: annotate it"
                    ),
                    None => bail!(
                        "callable parameter {i} has undecided type `{typ}`: annotate it"
                    ),
                },
            }
        }
    }
    Ok(())
}

/// An embedder's write, landed in arrival order with the others of its
/// cycle: a set of bindings, a callable invocation, or a patch through a
/// place reference.
enum EmbedderWrite {
    Set(GPooled<Vec<(BindId, Value)>>),
    Call(GPooled<Vec<(BindId, Value)>>),
    Patch(BindId, place::Path, Value),
}

/// Runtime-side trace recording (see [`GXHandle::trace_start`]).
/// What gets recorded is a function of the traced program's own event
/// stream, never of when control messages arrived: both budgets are
/// fixed at `trace_start`, only WORKED cycles (cycles that handed the
/// graph program events) count against `max_cycles`, and tripping
/// either cap silences the trace permanently.
struct TraceState {
    events: GPooled<Vec<TraceEvent>>,
    max_events: usize,
    max_cycles: u64,
    /// worked cycles since the last segment boundary
    worked_cycles: u64,
    capped_cycles: bool,
    capped_events: bool,
    /// The cycle a cap tripped in: a segment resolved later still ends
    /// there, so what the trace saw does not depend on when the waiter
    /// arrived.
    capped_at: Option<u64>,
    waiter: Option<oneshot::Sender<Option<TraceSegment>>>,
}

impl TraceState {
    fn new(max_events: usize, max_cycles: u64) -> Self {
        Self {
            events: TRACE_EVENTS.take(),
            max_events,
            max_cycles,
            worked_cycles: 0,
            capped_cycles: false,
            capped_events: false,
            capped_at: None,
            waiter: None,
        }
    }

    fn capped(&self) -> bool {
        self.capped_cycles || self.capped_events
    }

    fn record(&mut self, cycle: u64, id: ExprId, v: &Value) {
        if self.capped() {
            return;
        }
        if self.events.len() >= self.max_events {
            self.capped_events = true;
            self.capped_at = Some(cycle);
        } else {
            self.events.push(TraceEvent::Updated { cycle, id, value: v.clone() });
        }
    }

    /// A compile anchor trips neither cap, though it takes a place among
    /// the segment's events.
    fn record_compiled(&mut self, cycle: u64, id: ExprId) {
        if !self.capped() {
            self.events.push(TraceEvent::Compiled { cycle, id });
        }
    }

    /// Bookkeeping at the end of `do_cycle` for the cycle that just
    /// ran; `worked` = the cycle delivered program events to the graph.
    fn cycle_end(&mut self, cycle: u64, worked: bool) {
        if worked {
            self.worked_cycles += 1;
            if self.worked_cycles >= self.max_cycles {
                self.capped_cycles = true;
                self.capped_at.get_or_insert(cycle);
            }
        }
        if let Some(at) = self.capped_at {
            self.resolve(at)
        }
    }

    fn wait(&mut self, res: oneshot::Sender<Option<TraceSegment>>, cycle: u64) {
        self.waiter = Some(res);
        match self.capped_at {
            Some(at) => self.resolve(at),
            None if self.capped() => self.resolve(cycle.saturating_sub(1)),
            None => (),
        }
    }

    fn resolve(&mut self, end_cycle: u64) {
        if let Some(tx) = self.waiter.take() {
            let seg = TraceSegment {
                events: mem::replace(&mut self.events, TRACE_EVENTS.take()),
                end_cycle,
                capped_cycles: self.capped_cycles,
                capped_events: self.capped_events,
            };
            self.worked_cycles = 0;
            let _ = tx.send(Some(seg));
        }
    }
}

fn is_output_kind(kind: &ExprKind) -> bool {
    match kind {
        ExprKind::Bind { .. }
        | ExprKind::Lambda { .. }
        | ExprKind::Use { .. }
        | ExprKind::Connect { .. }
        | ExprKind::Module { .. }
        | ExprKind::Catch { .. }
        | ExprKind::TypeDef { .. }
        | ExprKind::Trait(_)
        | ExprKind::Impl(_)
        | ExprKind::NoOp => false,
        _ => true,
    }
}

/// Wrap a file's top-level Exprs in one synthetic `ExprKind::Block` so the
/// compiler produces one Node and fusion sees the whole file at once. A
/// block rather than a module, because the last expression's value must
/// propagate out as the runtime output.
fn wrap_file_in_block(exprs: Arc<[Expr]>, ori: Arc<Origin>) -> Expr {
    Expr {
        id: ExprId::new(),
        ori,
        pos: Default::default(),
        kind: ExprKind::Block { exprs },
        dec: None,
        str_form: Default::default(),
        radix: Default::default(),
        end: Default::default(),
    }
}

async fn or_never(b: bool) {
    if b { tokio::task::coop::consume_budget().await } else { future::pending().await }
}

/// The idle-grace re-poll: when armed, wake the main loop after a
/// short delay so an idle verdict is confirmed on a second pass. A
/// spawned task mid-flight is invisible to every drainable queue, so
/// a single-pass idle test races it. Long-running tasks (timers, IO)
/// still read as idle.
async fn idle_grace(armed: bool) {
    if armed {
        time::sleep(Duration::from_millis(2)).await
    } else {
        future::pending().await
    }
}

/// Room in the subscriber's channel, when `armed`.
async fn reserve_or_never<T>(
    sub: &tmpsc::Sender<T>,
    armed: bool,
) -> result::Result<tmpsc::Permit<'_, T>, tmpsc::error::SendError<()>> {
    match armed {
        true => sub.reserve().await,
        false => future::pending().await,
    }
}

async fn join_or_wait<T: 'static>(
    js: &mut JoinSet<(BindId, T)>,
) -> result::Result<(BindId, T), JoinError> {
    match js.join_next().await {
        None => future::pending().await,
        Some(r) => r,
    }
}

/// The next item of `s`, or `None` when a stream of it ended: `SelectAll`
/// drops an ended stream inside its poll and stays pending, and the end
/// of a watch may be the end of what was outstanding.
fn next_or_ended<S: Stream + Unpin>(
    s: &mut SelectAll<S>,
) -> impl Future<Output = Option<S::Item>> + '_ {
    future::poll_fn(move |cx| {
        let len = s.len();
        match s.poll_next_unpin(cx) {
            Poll::Pending if s.len() < len => Poll::Ready(None),
            p => p,
        }
    })
}

/// Every update `s` has ready now, polling only the streams woken since
/// the last poll and dropping those that ended.
fn drain_ready<T, S>(s: &mut SelectAll<S>, out: &mut Vec<T>)
where
    S: Stream<Item = GPooled<Vec<T>>> + Unpin,
{
    while let Some(Some(mut up)) = s.next().now_or_never() {
        out.extend(up.drain(..))
    }
}

/// The most input messages the runtime takes at once.
const INPUT_BATCH: usize = 100_000;

/// How many cycles in a row started by writes alone are a report
/// ([`GX::spinning`]): past any loop a test or a bench runs on purpose,
/// and about a second of a program that spins.
const SPIN_CYCLES: u32 = 1 << 20;

/// A finished task's reply, or nothing when the task was cancelled or
/// died; a death is logged, its reply never comes.
fn joined<T>(r: result::Result<(BindId, T), JoinError>) -> Option<(BindId, T)> {
    // the runtime cancels its own tasks (a timer's re-arm, a superseded
    // call, an abort at delete or sleep): only a panic is news
    r.map_err(|e| {
        if e.is_panic() {
            error!("a runtime task ended without replying: {e}")
        }
    })
    .ok()
}

struct CallInFlight {
    arg: Option<BindId>,
    expr: ExprId,
    answer: Option<ExprId>,
}

struct CallableInt {
    expr: ExprId,
    answer: ExprId,
    args: Box<[BindId]>,
    /// The signature a call's arguments are checked against.
    typ: FnType,
}

/// The roots in compile order, each under the sequence number its first
/// insert drew, so removing one moves no other.
struct Roots<N> {
    by_seq: BTreeMap<u64, (ExprId, N)>,
    seq: IntMap<ExprId, u64>,
    next: u64,
}

impl<N> Default for Roots<N> {
    fn default() -> Self {
        Self { by_seq: BTreeMap::new(), seq: IntMap::default(), next: 0 }
    }
}

impl<N> Roots<N> {
    /// Add `id` last, or replace its node where it stands.
    fn insert(&mut self, id: ExprId, n: N) {
        match self.seq.entry(id) {
            Entry::Occupied(e) => {
                self.by_seq.get_mut(e.get()).expect("a sequenced root").1 = n
            }
            Entry::Vacant(e) => {
                e.insert(self.next);
                self.by_seq.insert(self.next, (id, n));
                self.next += 1;
            }
        }
    }

    fn remove(&mut self, id: &ExprId) -> Option<N> {
        let seq = self.seq.remove(id)?;
        self.by_seq.remove(&seq).map(|(_, n)| n)
    }

    fn get(&self, id: &ExprId) -> Option<&N> {
        self.by_seq.get(self.seq.get(id)?).map(|(_, n)| n)
    }

    /// `id`'s place in compile order.
    fn seq(&self, id: &ExprId) -> Option<u64> {
        self.seq.get(id).copied()
    }

    fn at_mut(&mut self, seq: u64) -> Option<(ExprId, &mut N)> {
        self.by_seq.get_mut(&seq).map(|(id, n)| (*id, n))
    }

    fn iter(&self) -> impl Iterator<Item = (ExprId, &N)> {
        self.by_seq.values().map(|(id, n)| (*id, n))
    }

    fn len(&self) -> usize {
        self.by_seq.len()
    }
}

pub(crate) mod debug;

pub(super) struct GX {
    ctx: ExecState,
    nodes: Roots<Node>,
    callables: IntMap<CallableId, CallableInt>,
    /// Calls whose arguments have not landed, oldest first: a call is
    /// made in the cycle its first argument is delivered, which a write
    /// already waiting on that variable puts off.
    calls: VecDeque<CallInFlight>,
    /// Answers whose call's cycle queued writes: each goes out at the end
    /// of the first cycle where no write queued at or before its barrier
    /// sequence number is still waiting.
    held_answers: Vec<(ExprId, Value, u64)>,
    /// Cycles in a row that only queued variable writes started
    /// ([`Self::spinning`]).
    spin: u32,
    sub: tmpsc::Sender<GPooled<Vec<GXEvent>>>,
    resolvers: Resolvers,
    batch_pool: Pool<Vec<GXEvent>>,
    flags: BitFlags<CFlag>,
    /// Pending `WaitIdle` requests, answered at the next idle verdict.
    idle_waiters: Vec<oneshot::Sender<()>>,
    /// A `NotifyIdle` is pending: the next idle verdict sends
    /// [`GXEvent::Idle`].
    notify_idle: bool,
    /// Pending `WaitSettled` requests, each answered at the first idle
    /// verdict with nothing its [`Settle`] names outstanding.
    settle_waiters: Vec<(Settle, oneshot::Sender<()>)>,
    /// The program compiled or restored at construction; a compile
    /// failure is kept for the embedder to report, the runtime starts.
    program: Option<Result<ProgramRoot, String>>,
    /// The regions fused when the program's compile or restore ended.
    program_fused: usize,
    /// The registration was restored from an image, not compiled.
    restored: bool,
    /// Active trace recording, if any. See [`GXHandle::trace_start`].
    trace: Option<TraceState>,
    /// The session scope for statement-at-a-time compiles: a top-level
    /// `catch(e) expr` advances it so later inputs compile under its
    /// coverage. File loads do not touch it.
    scope: Scope,
    /// The debugger sessions attached.
    debug: debug::Sessions,
}

impl GX {
    /// Start a compile batch: drop the outgoing batch's `<-` targets from
    /// the static-resolution index so a later batch's call through one
    /// dispatches dynamically, and clear the batch target set.
    fn prune_static_resolution(&mut self) {
        for id in self.ctx.cx.batch_connect_targets.iter() {
            self.ctx.cx.bind_to_lambda.remove(id);
        }
        self.ctx.cx.batch_connect_targets.clear();
    }

    /// The construction-time program's compile error, if it had one.
    pub(super) fn program_compiled(&self) -> Result<()> {
        match &self.program {
            Some(Err(e)) => Err(anyhow!("{e}")),
            Some(Ok(_)) | None => Ok(()),
        }
    }

    pub(super) fn fusion_stats(&self) -> FusionStats {
        self.ctx.fusion.stats()
    }

    pub(super) async fn new(mut cfg: GXConfig) -> Result<Self> {
        let st_new = Instant::now();
        cfg.resolvers.extend(crate::rt::search_path(
            &cfg.resolver_factories,
            &mut cfg.ctx.libstate,
            None,
        )?);
        let mut ctx = cfg.ctx;
        if cfg.lsp_mode {
            ctx.env.ide = IdeMode::Lsp(None);
        }
        if !fusion_on(cfg.flags) {
            ctx.fusion.disable();
        }
        let mut t = Self {
            ctx,
            nodes: Roots::default(),
            callables: IntMap::default(),
            calls: VecDeque::new(),
            held_answers: Vec::new(),
            spin: 0,
            sub: cfg.sub,
            resolvers: std::sync::Arc::from(cfg.resolvers),
            batch_pool: Pool::new(10, 1000000),
            flags: cfg.flags,
            idle_waiters: Vec::new(),
            notify_idle: false,
            settle_waiters: Vec::new(),
            trace: None,
            scope: Scope::root(),
            debug: debug::Sessions::starting(cfg.paused),
            program: None,
            program_fused: 0,
            restored: false,
        };
        info!("runtime construction before the root: {:?}", st_new.elapsed());
        t.trace = cfg
            .trace
            .map(|(max_events, max_cycles)| TraceState::new(max_events, max_cycles));
        let st = Instant::now();
        let probes = cfg.program_image.as_ref().map(|_| Probes::default());
        let RegistrationImage { restore, save } = cfg.registration.unwrap_or_default();
        let mut jit_unavailable = None;
        for (what, bytes) in restore {
            match t.restore_registration(bytes) {
                Ok(()) => {
                    t.restored = true;
                    break;
                }
                Err(e) => {
                    warn!("{what}: {e}");
                    if e.is::<JitUnavailable>() {
                        jit_unavailable = Some(e);
                    }
                }
            }
        }
        if !t.restored
            && cfg.program.is_none()
            && let Some(e) = jit_unavailable
        {
            return Err(e);
        }
        let mut recording_warnings = false;
        if !t.restored {
            if let Some(root) = cfg.root {
                // The root declares packages; fusing their constants
                // buys nothing and would put kernels in the image. Its
                // flags are fixed, so an image is a function of its root.
                // When `save` is `None`, the registration is not cached
                // separately (e.g. a compiled package was overridden from
                // disk), so record any file probes into `probes`.
                let root_probes = save.is_none().then_some(probes.as_ref()).flatten();
                if root_probes.is_some() {
                    t.ctx.env.record_warnings();
                    recording_warnings = true;
                }
                t.compile_root(CFlag::FusionDisabled.into(), root, root_probes).await?;
            }
            if let Some(tx) = save {
                let _ = tx.send(t.registration_image());
            }
        }
        info!("root init time: {:?}", st.elapsed());
        let st_after = Instant::now();
        if t.program.is_none()
            && let Some((names, extra)) = cfg.extra_packages
        {
            if probes.is_some() && !recording_warnings {
                t.ctx.env.record_warnings();
                recording_warnings = true;
            }
            for name in names {
                t.ctx.env.package_roots.insert(name);
            }
            t.compile_root(CFlag::FusionDisabled.into(), extra, probes.as_ref()).await?;
        }
        if t.program.is_none()
            && let Some(source) = cfg.program
        {
            let st = Instant::now();
            if probes.is_some() && !recording_warnings {
                t.ctx.env.record_warnings();
            }
            let loaded = t.load_program(&source, None, probes.as_ref(), 0).await;
            let warnings = t.ctx.env.recorded_warnings();
            match loaded {
                Ok(root) => {
                    t.program = Some(Ok(ProgramRoot { warnings, ..root }));
                    info!("program init time: {:?}", st.elapsed());
                    if let (Some(tx), Some(probes)) = (cfg.program_image, probes) {
                        let image = if fusion_on(t.flags) && !t.ctx.fusion.available() {
                            Err(anyhow::Error::new(JitUnavailable))
                        } else {
                            t.registration_image()
                        };
                        let sources = probes.take();
                        let _ =
                            tx.send(image.map(|image| ProgramImage { image, sources }));
                    }
                }
                Err(e) => t.program = Some(Err(format!("{e:?}"))),
            }
        }
        t.program_fused = t.ctx.fusion.fused();
        if let (Some(Ok(root)), Some(tr)) = (&t.program, t.trace.as_mut()) {
            tr.record_compiled(t.ctx.rt.cycle, root.id);
        }
        info!("runtime construction after the root: {:?}", st_after.elapsed());
        Ok(t)
    }

    fn registration_image(&self) -> Result<Bytes> {
        let nodes: Vec<(ExprId, &Node)> = self.nodes.iter().collect();
        self.ctx
            .write_registration(
                &nodes,
                &self.scope,
                self.program.as_ref().and_then(|p| p.as_ref().ok()),
            )
            .map_err(|e| anyhow!("writing the registration image: {e:?}"))
    }

    fn restore_registration(&mut self, bytes: Bytes) -> Result<()> {
        let overrides = self.ctx.env.package_overrides.clone();
        let reg = self.ctx.view().read_registration(bytes).map_err(|e| match e {
            PackError::Application(JIT_ARENA_OOM) => anyhow::Error::new(JitUnavailable),
            e => anyhow!("reading the registration image: {e:?}"),
        })?;
        self.ctx.env.package_overrides = overrides;
        for (id, n) in reg.nodes {
            self.ctx.rt.updated.insert(id, true);
            self.nodes.insert(id, n);
        }
        self.scope = reg.scope;
        if let Some(p) = &reg.program {
            self.ctx.env.replay_warnings(&p.warnings);
        }
        self.program = reg.program.map(Ok);
        Ok(())
    }

    // XCR gemini for gemini: [bug/medium] Held (`quiet`) debugger cycles can execute
    // program roots or drop newly queued program wakeups. `GX::do_cycle` parks
    // pre-existing program roots from `ctx.rt.updated` via `Sessions::park`, runs
    // `GX::update_nodes` without filtering by `Sessions::owns`, and then clears
    // `ctx.rt.updated` and restores only the pre-cycle `parked` list. If a debugger
    // root triggers `RtView::notify_marked_var` or `GX::readers_in_other_roots` for a
    // program root during a held cycle, a program root ordered after the current root
    // is rescheduled and executed while paused, while one ordered at or before it has
    // its new wakeup silently discarded when `ctx.rt.updated.clear()` runs. Pass
    // `quiet` into `GX::update_nodes` so `scheduled` filters to `Sessions::owns` when
    // held, and retain any non-debugger entries added to `ctx.rt.updated` during the
    // held cycle alongside `parked`. (rt-07)
    // 2026-12-10 gemini: Threaded quiet into GX::update_nodes and
    // GX::readers_in_other_roots so held cycles only schedule Sessions::owns roots,
    // route held non-debugger readers' fires to rt.late, and retain non-debugger
    // entries added to ctx.rt.updated alongside parked (merging init flags) at cycle
    // end. Regression test: graphix-compiler tests/rt
    // runtime_api::held_debugger_cycle_neither_runs_program_roots_nor_drops_wakeups.
    // 2026-12-12 gemini: Reopened in 2026-12-12 review: [high/bug] The `rt-07` fix
    // retains non-debugger program roots in `ctx.rt.updated` across held (`quiet`)
    // debugger cycles and then increments `ctx.rt.cycle` at cycle end without
    // re-marking their walk-pruning boundaries when the program resumes. Any `Prune`
    // boundary marked before or during a held cycle (via `Sessions::park`,
    // `RtView::notify_set`, `deliver` with `Notify::Roots`, or
    // `GX::readers_in_other_roots` on a `!r.late` reader such as `Callee::Imaged`)
    // keeps the older cycle stamp, so on resume `Prune::can_skip` sees a stale stamp
    // under `View::Cycle` and silently skips the woken subtree (or panics under
    // `GRAPHIX_PRUNE=audit`, while `ctx.event.clear()` also drops the fire for `s > i
    // && held_program && !r.late`). Independently, `GXRt::notify_set` inserts
    // `r.root` into `self.updated` without calling `r.mark(self.cycle)`, so direct
    // embedder calls via `GXHandle::with_ctx` fail to mark `Prune`-wrapped subtrees
    // even when unpaused. Mark readers in `GXRt::notify_set` (keeping an internal
    // `notify_marked` helper for `RtView::notify_marked_var`), and route deferred
    // non-debugger boundary wakeups across held cycles through `GXRt::late_pollers`
    // (or record and re-mark parked boundaries in `GX::deliver_late` on resume).
    // Found by reading; not run.
    // 2026-12-13 gemini: Marked reader boundaries in GXRt::notify_set, recorded
    // parked_boundaries outside non-quiet program cycles (re-marking them in
    // GX::deliver_late on resume while pruning debugger-owned entries after quiet
    // cycles), and routed held non-debugger readers ordered after a debugger root
    // through rt.late even when !r.late. Pins: graphix-compiler
    // rt::gxrt::tests::notify_set_marks_boundary_and_parks_outside_program_cycle,
    // graphix-tests shared
    // cr_w2e::notify_set_and_held_cycle_preserve_prune_boundary_marks.
    /// One cycle's updates of the scheduled roots; what fired goes into
    /// `batch`.
    fn update_nodes(&mut self, quiet: bool, batch: &mut GPooled<Vec<GXEvent>>) {
        // the scheduled roots past `after`, the next last; a root's update
        // may schedule a later one this cycle (`GXRt::notify_set`)
        let scheduled = |gx: &Self, after: Option<u64>| {
            let mut due: LPooled<Vec<(u64, bool)>> = gx
                .ctx
                .rt
                .updated
                .iter()
                .filter(|(id, _)| !quiet || gx.debug.owns(id))
                .filter_map(|(id, init)| Some((gx.nodes.seq(id)?, *init)))
                .filter(|(i, _)| after.is_none_or(|a| *i > a))
                .collect();
            due.sort_unstable_by(|a, b| b.cmp(a));
            due
        };
        let mut due = scheduled(self, None);
        let mut known = self.ctx.rt.updated.len();
        self.ctx.rt.running = true;
        while let Some((i, init)) = due.pop() {
            if self.ctx.control.interrupted() {
                break;
            }
            let (id, n) = self.nodes.at_mut(i).expect("scheduled root");
            self.ctx.event.view = if init { View::Birth } else { View::Cycle };
            self.ctx.event.root = Some(id);
            // Only a FIRED production becomes an event.
            let tv = n.update(&mut self.ctx.view());
            if self.ctx.control.interrupted() {
                self.ctx.rt.produced.clear();
                break;
            }
            if tv.is_fired() {
                let v = tv.value_cloned();
                if let Some(tr) = self.trace.as_mut() {
                    tr.record(self.ctx.rt.cycle, id, &v);
                }
                batch.push(GXEvent::Updated(id, v))
            }
            self.readers_in_other_roots(i, quiet);
            if self.ctx.rt.updated.len() != known {
                known = self.ctx.rt.updated.len();
                due = scheduled(self, Some(i));
            }
        }
        self.ctx.rt.running = false;
        self.ctx.event.root = None;
    }

    /// The readers in other roots of what root `i` fired: one in a root
    /// before it, which the cycle passed, reads the fire next cycle; one
    /// in a root after it runs this cycle (unless the program is held and
    /// the reader belongs to a program root).
    fn readers_in_other_roots(&mut self, i: u64, quiet: bool) {
        let rt = &mut self.ctx.rt;
        for id in rt.produced.drain(..) {
            let (Some(readers), Some((tv, _))) = (rt.by_ref.get(&id), rt.store.get(&id))
            else {
                continue;
            };
            for (r, _) in readers.iter() {
                let held_program = quiet && !self.debug.owns(&r.root);
                match self.nodes.seq(&r.root) {
                    Some(s) if (s < i && r.late) || (s != i && held_program) => {
                        rt.late.push((id, tv.clone(), r.clone()))
                    }
                    Some(s) if s > i => {
                        rt.updated.entry(r.root).or_default();
                    }
                    _ => (),
                }
            }
        }
    }

    /// Deliver last cycle's late fires ([`GXRt::late`]) and late poller
    /// wakeups ([`GXRt::late_pollers`]): each root runs and its boundary is
    /// marked, unless a write delivered a late fire's variable already this cycle.
    fn deliver_late(&mut self) {
        let cycle = self.ctx.rt.cycle;
        for (root, b) in self.ctx.rt.late_pollers.drain(..) {
            self.ctx.rt.updated.entry(root).or_insert(false);
            b.mark(cycle);
        }
        for (root, b) in self.ctx.rt.parked_boundaries.drain(..) {
            if self.nodes.seq(&root).is_some() {
                self.ctx.rt.updated.entry(root).or_insert(false);
                b.mark(cycle);
            }
        }
        if self.ctx.rt.late.is_empty() {
            return;
        }
        let mut late = Late::default();
        for (id, tv, r) in self.ctx.rt.late.drain(..) {
            if self.ctx.event.variables.contains_key(&id) {
                continue;
            }
            let fires = late.entry(id).or_default();
            fires.insert_new(r, tv, |r| {
                self.ctx.rt.updated.entry(r.root).or_insert(false);
                r.mark(cycle);
            });
        }
        if !late.is_empty() {
            self.ctx.event.late = Some(Arc::new(late));
        }
    }

    /// Deliver what waits for this cycle: the writes queued for it, what
    /// tasks and the embedder sent, the calls made, and last cycle's late
    /// fires. `answering` takes each call made that is owed an answer.
    fn deliver_pending(
        &mut self,
        tasks: &mut Vec<(BindId, Value)>,
        timer_fires: &mut Vec<(BindId, (u64, Value))>,
        sets: &mut Vec<EmbedderWrite>,
        custom_tasks: &mut Vec<(BindId, Box<dyn CustomBuiltinType>)>,
        answering: &mut LPooled<Vec<(ExprId, ExprId)>>,
    ) {
        // A variable takes one delivery a cycle: what waited lands first,
        // each variable's oldest write, then this cycle's input, which waits
        // behind anything its variable has waiting or was given.
        self.prune_stale_timers(timer_fires);
        let mut due: LPooled<Vec<(BindId, VarUpdate, Via)>> = LPooled::take();
        self.ctx.rt.var_updates.take(&mut due);
        let by_writes = tasks.is_empty()
            && timer_fires.is_empty()
            && sets.is_empty()
            && custom_tasks.is_empty()
            && self.ctx.rt.custom_updates.is_empty()
            && !due.is_empty()
            && due.iter().all(|(_, _, via)| !matches!(via, Via::Reply));
        self.spinning(by_writes, &due);
        for (id, u, via) in due.drain(..) {
            self.deliver(id, u, via);
            if self.ctx.control.interrupted() {
                return;
            }
        }
        for (id, v) in tasks.drain(..) {
            self.write(id, VarUpdate::Set(v), Via::Reply);
            if self.ctx.control.interrupted() {
                return;
            }
        }
        for (id, (seq, v)) in timer_fires.drain(..) {
            if self.ctx.rt.take_timer(id, seq) {
                self.write(id, VarUpdate::Set(v), Via::Reply);
                if self.ctx.control.interrupted() {
                    return;
                }
            }
        }
        for w in sets.drain(..) {
            match w {
                EmbedderWrite::Set(set) | EmbedderWrite::Call(set) => self.write_set(set),
                EmbedderWrite::Patch(root, path, v) => {
                    self.write(root, VarUpdate::Patch(path, v, None), Via::Write)
                }
            }
            if self.ctx.control.interrupted() {
                return;
            }
        }
        self.calls_made(answering);
        let mut due: LPooled<Vec<(BindId, Box<dyn CustomBuiltinType>, Via)>> =
            LPooled::take();
        self.ctx.rt.custom_updates.take(&mut due);
        for (id, u, via) in due.drain(..) {
            self.deliver_custom(id, u, via);
        }
        for (id, u) in custom_tasks.drain(..) {
            if self.ctx.event.custom.lock().contains_key(&id)
                || self.ctx.rt.custom_updates.has(&id)
            {
                self.ctx.rt.custom_updates.push(id, u, Via::Reply);
            } else {
                self.deliver_custom(id, u, Via::Reply);
            }
        }
        self.deliver_late();
    }

    #[allow(clippy::too_many_arguments)]
    async fn do_cycle(
        &mut self,
        quiet: bool,
        tasks: &mut Vec<(BindId, Value)>,
        timer_fires: &mut Vec<(BindId, (u64, Value))>,
        sets: &mut Vec<EmbedderWrite>,
        custom_tasks: &mut Vec<(BindId, Box<dyn CustomBuiltinType>)>,
        to_rt: &mut UnboundedReceiver<ToGX>,
        input: &mut Vec<ToGX>,
        aborted: &Notify,
        mut batch: GPooled<Vec<GXEvent>>,
    ) {
        debug_assert!(
            !self.ctx.view().deferred_pending(),
            "compiled references left unreplayed"
        );
        self.ctx.control.cycle_started();
        // no kernel runs between cycles
        self.ctx.fusion.relocate_kernels();
        self.ctx.view().apply_deferred();
        self.ctx.view().release_references();
        self.scrub_dead_writes(sets);
        let control = self.ctx.control.clone();
        let mut answering: LPooled<Vec<(ExprId, ExprId)>> = LPooled::take();
        let parked = match quiet {
            false => {
                self.ctx.rt.in_program_cycle = true;
                crate::with_control(&control, || {
                    self.deliver_pending(
                        tasks,
                        timer_fires,
                        sets,
                        custom_tasks,
                        &mut answering,
                    );
                });
                None
            }
            true => Some(self.debug.park(&mut self.ctx.rt.updated)),
        };
        let stepped = !quiet
            && (!self.ctx.event.variables.is_empty()
                || !self.ctx.event.custom.lock().is_empty()
                || self.ctx.rt.updated.keys().any(|id| !self.debug.owns(id)));
        let worked = !self.ctx.rt.updated.is_empty()
            || !self.ctx.event.variables.is_empty()
            || !self.ctx.event.custom.lock().is_empty();
        if !self.ctx.control.interrupted() {
            crate::with_control(&control, || {
                self.update_nodes(quiet, &mut batch);
                if self.ctx.control.interrupted() {
                    return;
                }
                if !quiet {
                    let waiting = &self.ctx.rt.var_updates;
                    for (answer, v, _) in self
                        .held_answers
                        .extract_if(.., |(_, _, seq)| !waiting.has_at_or_before(*seq))
                    {
                        batch.push(GXEvent::Updated(answer, v))
                    }
                }
                let seq = self.ctx.rt.var_updates.seq();
                let writes_queued = !self.ctx.rt.var_updates.is_empty();
                for (expr, answer) in answering.drain(..) {
                    let v = batch
                        .iter()
                        .find_map(|e| match e {
                            GXEvent::Updated(id, v) if *id == expr => Some(v.clone()),
                            _ => None,
                        })
                        .unwrap_or(Value::Null);
                    match writes_queued {
                        true => self.held_answers.push((answer, v, seq)),
                        false => batch.push(GXEvent::Updated(answer, v)),
                    }
                }
            });
        }
        self.ctx.rt.in_program_cycle = false;
        if !self.ctx.control.interrupted() && self.debug.used() {
            self.debug_cycle(&mut batch, quiet, stepped)
        }
        let interrupted = self.ctx.control.interrupted();
        // before the send loop, which may compile roots for the next cycle
        self.ctx.event.clear();
        if let Some(mut parked) = parked {
            self.ctx.rt.updated.retain(|id, _| !self.debug.owns(id));
            self.ctx.rt.parked_boundaries.retain(|(id, _)| !self.debug.owns(id));
            for (id, init) in parked.drain(..) {
                self.ctx
                    .rt
                    .updated
                    .entry(id)
                    .and_modify(|was| *was |= init)
                    .or_insert(init);
            }
        } else {
            self.ctx.rt.updated.clear();
        }
        if let Some(tr) = self.trace.as_mut() {
            tr.cycle_end(self.ctx.rt.cycle, worked);
        }
        // XCR gemini for gemini: [bug/high] `GX::do_cycle` increments `ctx.rt.cycle`
        // even on quiet debugger cycles (`eval`, `set`, or `break ... == ...` while
        // held). When a `seq` block's trigger and awaited event fire in cycle `C`, its
        // reset queues `pc <- 0` for the next program cycle, where
        // `SeqMachine::update_serial` calls `TrackedFires::forget_before` with
        // `ctx.rt.cycle().saturating_sub(1)` assuming the trigger ran in `cycle - 1`.
        // Any quiet cycle during the hold advances `ctx.rt.cycle` past `C + 1`, wiping
        // the pending fire from `C` so `await` drops events and changes program output
        // in both engines. Track the last non-quiet program cycle on `GXRt` (or record
        // the trigger's cycle in `SeqMachine`) and pass that to
        // `TrackedFires::forget_before` instead of `ctx.rt.cycle().saturating_sub(1)`;
        // probe: design/review-2026-12-12/repro/x-debugger-quiet-cycle-await.sh
        // (x-debugger-03)
        // 2026-12-13 gemini: Updated GXRt::last_program_cycle only when stepped is
        // true in GX::do_cycle and wired SeqMachine::update_serial to pass
        // ctx.rt.last_program_cycle() to TrackedFires::forget_before so quiet debugger
        // cycles never drop awaited events. Pin: graphix-tests shared
        // cr_w2e::quiet_debugger_cycles_do_not_drop_seq_await_events.
        if stepped {
            self.ctx.rt.last_program_cycle = self.ctx.rt.cycle;
        }
        self.ctx.rt.cycle += 1;
        if !interrupted {
            if !batch.is_empty() {
                self.send_batch(batch, sets, to_rt, input, aborted).await
            } else {
                tokio::task::coop::consume_budget().await
            }
        }
    }

    /// Send `batch` to the subscriber. Input is served while it waits for
    /// room: a display's rebuild compiles through it while the shell waits
    /// on the display.
    async fn send_batch(
        &mut self,
        mut batch: GPooled<Vec<GXEvent>>,
        sets: &mut Vec<EmbedderWrite>,
        to_rt: &mut UnboundedReceiver<ToGX>,
        input: &mut Vec<ToGX>,
        aborted: &Notify,
    ) {
        let sub = self.sub.clone();
        let mut open = true;
        loop {
            // a stopped runtime sends what has room and waits for nothing
            if self.ctx.control.interrupted() {
                if let Ok(permit) = sub.try_reserve() {
                    permit.send(batch)
                }
                break;
            }
            select! {
                biased;
                permit = sub.reserve() => {
                    match permit {
                        Ok(permit) => permit.send(batch),
                        // a subscriber gone after a stop is the stop
                        Err(_) if self.ctx.control.interrupted() => (),
                        Err(_) => error!("could not send batch"),
                    }
                    break;
                }
                n = to_rt.recv_many(input, INPUT_BATCH), if open => match n {
                    0 => open = false,
                    // a stopped runtime answers nothing more
                    _ if self.ctx.control.interrupted() => (),
                    _ => self.process_input_batch(sets, input, &mut batch).await,
                },
                _ = aborted.notified() => (),
            }
        }
    }

    /// Check that `v` (with optional static `src_typ` from a debugger expression)
    /// is soundly admitted by every live binding sharing the runtime variable of `id`.
    pub(super) fn check_admits(
        &self,
        id: BindId,
        v: &Value,
        src_typ: Option<&Type>,
    ) -> result::Result<(), Option<Arc<Bind>>> {
        // XCR gemini for gemini: [bug/critical] `GX::admits` and debugger `Command::Set`
        // check `env.by_id` only for the single target `BindId`, ignoring narrower
        // bindings joined to the same runtime variable via `StaticCallees::join` (such
        // as an implementation `let x: i64` exported under a widened interface `val x:
        // [i64, string]`). Writing a value that fits the widened outer `val` delivers
        // it directly into the shared runtime variable read by internal nodes and fused
        // kernels compiled for the narrower inner type, panicking the runtime thread in
        // `FusedKernel` on scalar inputs or silently corrupting results in composite
        // fused kernels. Check every `BindId` returned by `StaticCallees::variable` in
        // `GX::admits` (and route `Command::Set` through the same check) so a write is
        // admitted only if every live binding sharing the variable accepts it; probe:
        // design/review-2026-12-12/repro/c-rt-admits-widened-val.sh (c-rt-02)
        // 2026-12-13 gemini: Updated GX::check_admits/GX::admits and debugger Op::Write
        // to validate writes against every live binding sharing the runtime variable
        // via StaticCallees::variable(id) and routed Command::Set admission through
        // Op::Write. Pin: graphix-tests shared
        // cr_w2e::admits_rejects_write_violating_narrower_joined_module_binding.
        if !self.ctx.env.by_id.contains_key(&id) {
            return Err(None);
        }
        for bid in self.ctx.cx.static_callees.variable(id) {
            // XCR gemini for gemini: [bug/critical] `GX::admits`, `check_args`, and
            // debugger `Command::Set` (which also discards `out.typ` returned by
            // `Session::value_of`) validate untyped external values with `Type::is_a`
            // using empty `IsAFlags`. In `Type::is_a_int`, `Type::Bottom` and unbound
            // `Type::TVar` admit every value (including in nested positions like
            // `Array<_>`), `Type::ByRef` admits any reference regardless of referent
            // type or `&` vs `&mut` mutability, and `Type::Fn` admits any lambda
            // regardless of signature. Injecting ill-typed values into `_` or
            // `Array<_>` bindings, swapping `&mut string`/`&i64` into `&mut i64`, or
            // setting a mismatched lambda panics the runtime thread in `FusedKernel`,
            // silently computes wrong results in composite fused kernels, or mutates
            // immutable bindings. Replace `Type::is_a` at all external boundaries with
            // a dedicated admission check (not bare `IsAFlags::Strict`, which rejects
            // `Type::Any`) that keeps `Type::Any` open, rejects `Type::Bottom` and
            // unbound `TVar`s, checks `LambdaDef::typ` for `Type::Fn`, and verifies
            // reference mutability and referent type (including static compatibility
            // against `out.typ` in `Command::Set`); probe:
            // design/review-2026-12-12/repro/c-rt-admits-is-a-unsound.sh (c-rt-01)
            // 2026-12-13 gemini: Added dedicated rt::admit::admits_type replacing
            // Type::is_a at GX::admits, check_args, and debugger
            // Command::Set/Op::Write; keeps Type::Any open, rejects Bottom/unbound
            // TVar, checks LambdaDef::typ via bounds::Check with rigid expected cells,
            // checks GxAbstract params and Rust UUIDs, and validates ByRef
            // mutability/referent via Keep::typ (reference::ref_type) plus static
            // src_typ in Command::Set. Pins: graphix-compiler
            // rt::admit::tests::keep_typed_exposes_mutability_and_referent_type,
            // graphix-tests shared
            // cr_w2e::admits_rejects_bottom_unbound_bad_byref_and_bad_fn.
            if let Some(b) = self.ctx.env.by_id.get(&bid)
                && !admit::admits_type(&self.ctx.env, &b.typ, v, src_typ)
            {
                return Err(Some(b.clone()));
            }
        }
        Ok(())
    }

    /// Whether an embedder's write of `v` to `id` fits its binding's type,
    /// logging one that does not: the nodes and kernels that read `id` were
    /// compiled for that type.
    fn admits(&self, id: BindId, v: &Value) -> bool {
        match self.check_admits(id, v, None) {
            Ok(()) => true,
            Err(Some(b)) => {
                error!("a write of {v} to {} was refused: it is not a {}", b.name, b.typ);
                false
            }
            Err(None) => false,
        }
    }

    /// Drop queued writes whose target bindings are no longer live in
    /// `env.by_id`. Callable writes are scrubbed by [`Self::delete_callable`].
    fn scrub_dead_writes(&self, sets: &mut Vec<EmbedderWrite>) {
        let by_id = &self.ctx.env.by_id;
        for w in sets.iter_mut() {
            if let EmbedderWrite::Set(set) = w {
                set.retain(|(id, _)| by_id.contains_key(id));
            }
        }
        sets.retain(|w| match w {
            EmbedderWrite::Set(set) | EmbedderWrite::Call(set) => !set.is_empty(),
            EmbedderWrite::Patch(root, _, _) => by_id.contains_key(root),
        });
    }

    fn patch_value(
        &mut self,
        cur: &Value,
        path: &place::Path,
        v: Value,
    ) -> Result<Value> {
        let control = self.ctx.control.clone();
        crate::with_control(&control, || {
            coretraits::with_hooks(&mut self.ctx.view(), || {
                place::write_path(cur, path, v)
            })
        })
    }

    /// A write through the reference `cell` (`ExecCtx::ref_target`): a
    /// place patches its root, else the referent or the cell is set. A
    /// patch is checked by the root it would make now.
    fn set_deref(&mut self, cell: BindId, v: Value, sets: &mut Vec<EmbedderWrite>) {
        if self.ctx.control.interrupted() {
            return;
        }
        let (id, path) = match self.ctx.view().write_target(cell) {
            None => return,
            Some(WriteTarget::Bind(id)) => (id, None),
            Some(WriteTarget::Place(id, path)) => {
                (id, (!path.is_empty()).then_some(path))
            }
        };
        match path {
            Some(path) => {
                // XCR gemini for gemini: [bug/critical] `GX::set_deref` validates
                // untyped embedder place patches (`EmbedderWrite::Patch`) eagerly
                // against the pre-batch stored root and fails open via
                // `patched.is_none_or(...)`, while `GX::deliver` computes and delivers
                // `VarUpdate::Patch` with no `GX::admits` check. If the root currently
                // has no stored value (e.g., a bottom struct initialized by a queued
                // `set`), if `patch_value` fails against a stale pre-batch root (e.g.,
                // an empty array resized by a queued `set`), or if a queued write
                // changes a union root's variant before delivery, an ill-typed value
                // bypasses `GX::admits` and is delivered into the typed root, crashing
                // fused kernels or corrupting typed state. Remove the racy eager
                // `patch_value` check from `GX::set_deref` and validate the produced
                // root with `GX::admits` inside `GX::deliver` for untyped embedder
                // patches (`writer.is_none()`). Found by reading; not run. (c-rt-03)
                // 2026-12-13 gemini: Removed the racy eager patch_value check in
                // GX::set_deref and validated the produced root in GX::deliver via
                // GX::admits for untyped embedder patches (writer.is_none()), also
                // treating empty path as direct root replacement. Pin: graphix-tests
                // shared
                // cr_w2e::set_deref_place_patch_validated_at_delivery_against_queued_root.
                if self.ctx.env.by_id.contains_key(&id) {
                    sets.push(EmbedderWrite::Patch(id, path, v))
                }
            }
            None => {
                if self.admits(id, &v) {
                    let mut one = SETS.take();
                    one.push((id, v));
                    sets.push(EmbedderWrite::Set(one))
                }
            }
        }
    }

    /// Readers of `id` update this cycle.
    fn wake_readers(&mut self, id: &BindId) {
        let cycle = self.ctx.rt.cycle;
        if let Some(readers) = self.ctx.rt.by_ref.get(id) {
            for (r, _) in readers.iter() {
                self.ctx.rt.updated.entry(r.root).or_insert(false);
                r.mark(cycle);
            }
        }
    }

    /// Report a tight self-feeding write loop once it runs [`SPIN_CYCLES`]
    /// consecutive cycles with no external event between them.
    ///
    /// Any cycle woken by something other than queued variable writes (a timer,
    /// task, watch, or embedder input) intentionally resets the counter.
    /// Continuous `n <- n + 1` loops are legal in Graphix and may drive real
    /// logic alongside timers or I/O, so the runtime cannot distinguish intent
    /// once external events are interleaved and stays conservative by reporting
    /// only uninterrupted write-only runs.
    fn spinning(&mut self, by_writes: bool, due: &[(BindId, VarUpdate, Via)]) {
        if !by_writes {
            self.spin = 0;
            return;
        }
        self.spin = self.spin.saturating_add(1);
        if self.spin != SPIN_CYCLES {
            return;
        }
        use std::fmt::Write;
        let mut written: LPooled<String> = LPooled::take();
        for (id, _, _) in due.iter().take(4) {
            let sep = if written.is_empty() { "" } else { ", " };
            let _ = match self.ctx.env.by_id.get(id) {
                Some(b) => write!(written, "{sep}`{}` (at {})", b.name, b.pos),
                None => write!(written, "{sep}a binding with no name"),
            };
        }
        error!(
            target: FAILURE_TARGET,
            "{SPIN_CYCLES} cycles in a row were started by writes alone, with no event \
             between them; this one writes {written}. A `<-` whose right side reads its \
             own target runs a cycle a write: clock it to an event (`on e {{ .. }}`, or \
             `x <- e ~ ..`)"
        )
    }

    /// Deliver `u` to `id` this cycle: into the store, which advances here
    /// for a written variable as at a let's publication (a patch resolves
    /// against it now, so patches to one root land in order on each
    /// other's result), and the event as FIRED. A reply
    /// nothing references any more goes nowhere.
    fn deliver(&mut self, id: BindId, u: VarUpdate, via: Via) {
        if self.ctx.control.interrupted() {
            return;
        }
        if matches!(via, Via::Reply) && !self.ctx.rt.by_ref.contains_key(&id) {
            return;
        }
        let v = match u {
            VarUpdate::Set(v) => v,
            VarUpdate::Patch(path, v, writer) => {
                let nv = if path.is_empty() {
                    v
                } else {
                    let dropped = |why: &dyn std::fmt::Display| match &writer {
                        Some(w) => error!(
                            target: FAILURE_TARGET,
                            "a write through a reference {} was dropped: {why}",
                            diagnostic_site(w)
                        ),
                        None => error!(
                            target: FAILURE_TARGET,
                            "a write through a reference was dropped: {why}"
                        ),
                    };
                    let Some(cur) = self.ctx.rt.store_value(self.ctx.rt.var_of(id))
                    else {
                        return dropped(&"its root has no value");
                    };
                    let written = self.patch_value(&cur, &path, v);
                    if self.ctx.control.interrupted() {
                        return;
                    }
                    match written {
                        Ok(nv) => nv,
                        Err(err) => return dropped(&err),
                    }
                };
                if writer.is_none() && !self.admits(id, &nv) {
                    return;
                }
                nv
            }
        };
        self.ctx.view().deliver(id, TagValue::fired(v), crate::Notify::Roots)
    }

    /// `id`'s delivery this cycle, or its wait behind what `id` has waiting
    /// or was given.
    fn busy(&self, id: &BindId) -> bool {
        self.ctx.event.variables.contains_key(id) || self.ctx.rt.var_updates.has(id)
    }

    fn write(&mut self, id: BindId, u: VarUpdate, via: Via) {
        let id = self.ctx.rt.aliases.var(id);
        if self.busy(&id) {
            self.ctx.rt.var_updates.push(id, u, via);
        } else {
            self.deliver(id, u, via);
        }
    }

    /// Writes that land in one cycle: now, or together in the first cycle
    /// where each is first for its variable. A set naming a variable twice
    /// cannot, and lands write by write.
    fn write_set(&mut self, mut set: GPooled<Vec<(BindId, Value)>>) {
        for (id, _) in set.iter_mut() {
            *id = self.ctx.rt.aliases.var(*id)
        }
        let distinct = set
            .iter()
            .enumerate()
            .all(|(i, (a, _))| set[..i].iter().all(|(b, _)| a != b));
        if !distinct || set.len() == 1 {
            for (id, v) in set.drain(..) {
                self.write(id, VarUpdate::Set(v), Via::Write);
            }
        } else if set.iter().any(|(id, _)| self.busy(id)) {
            let members: Arc<[BindId]> = Arc::from_iter(set.iter().map(|(id, _)| *id));
            for (id, v) in set.drain(..) {
                self.ctx.rt.var_updates.push(
                    id,
                    VarUpdate::Set(v),
                    Via::Set(members.clone()),
                );
            }
        } else {
            for (id, v) in set.drain(..) {
                self.deliver(id, VarUpdate::Set(v), Via::Write);
            }
        }
    }

    fn deliver_custom(&mut self, id: BindId, u: Box<dyn CustomBuiltinType>, via: Via) {
        if matches!(via, Via::Reply) && !self.ctx.rt.by_ref.contains_key(&id) {
            return;
        }
        self.ctx.event.custom.lock().insert(id, u);
        self.wake_readers(&id);
    }

    async fn process_input_batch(
        &mut self,
        sets: &mut Vec<EmbedderWrite>,
        input: &mut Vec<ToGX>,
        batch: &mut GPooled<Vec<GXEvent>>,
    ) {
        let mut deleted = false;
        for m in input.drain(..) {
            if self.ctx.control.interrupted() {
                break;
            }
            match m {
                ToGX::WithCtx { f } => f(&mut self.ctx),
                ToGX::GetEnv { res } => {
                    let _ = res.send(self.ctx.env.clone());
                }
                ToGX::Check { path, resolvers, initial_scope, expr_types, res } => {
                    let r = self.check(&path, resolvers, initial_scope, expr_types).await;
                    let _ = res.send(r);
                }
                ToGX::Compile { text, rt, res } => {
                    let r = self.compile(rt, text).await;
                    self.record_compiled(&r);
                    let _ = res.send(r);
                }
                ToGX::Load { path, resolvers, rt, res } => {
                    let r = self.load(rt, &path, resolvers).await;
                    self.record_compiled(&r);
                    let _ = res.send(r);
                }
                ToGX::Debug(op) => self.debug_op(op, sets).await,
                ToGX::Delete { id } => {
                    if let Some(mut n) = self.nodes.remove(&id) {
                        n.delete(&mut self.ctx.view());
                        deleted = true;
                    }
                    self.debug.forget(&id);
                    debug!("delete {id:?}");
                    batch.push(GXEvent::Env(Box::new(self.ctx.env.clone())));
                }
                ToGX::CompileCallable { id, rt, res } => {
                    let _ = res.send(self.compile_callable(id, rt));
                }
                ToGX::CompileRef { id, rt, res } => {
                    let _ = res.send(self.compile_ref(rt, id));
                }
                ToGX::Set { id, v } => {
                    if self.admits(id, &v) {
                        let mut one = SETS.take();
                        one.push((id, v));
                        sets.push(EmbedderWrite::Set(one))
                    }
                }
                // one message, one set, one cycle (GXHandle::set_many)
                ToGX::SetMany { sets: set } => {
                    if set.iter().all(|(id, v)| self.admits(*id, v)) {
                        sets.push(EmbedderWrite::Set(set))
                    }
                }
                ToGX::DeleteCallable { id } => {
                    self.delete_callable(id, sets);
                    deleted = true;
                }
                ToGX::Call { id, args, answered } => {
                    if let Err(e) = self.call_callable(id, args, answered, sets) {
                        error!("calling callable {id:?} failed with {e:?}")
                    }
                }
                ToGX::MatchShape { id, spec, res } => {
                    let outcome = self
                        .nodes
                        .get(&id)
                        .map(|n| crate::node_shape::match_node(n, &spec));
                    let _ = res.send(outcome);
                }
                ToGX::DescribeShape { id, res } => {
                    let desc = self.nodes.get(&id).map(crate::node_shape::describe_node);
                    let _ = res.send(desc);
                }
                // the root's owner deletes the program: it is handed out once
                ToGX::Program { res } => {
                    let root = match self.program.take() {
                        Some(Ok(root)) => {
                            self.program =
                                Some(Err("the program was handed out already".into()));
                            Some(Ok(root))
                        }
                        other => {
                            self.program = other.clone();
                            other
                        }
                    };
                    let _ = res.send((root, self.ctx.env.clone(), self.program_fused));
                }
                ToGX::SetDeref { cell, v } => self.set_deref(cell, v, sets),
                ToGX::EnvStats { res } => {
                    if deleted {
                        self.ctx.view().release_references();
                        self.ctx.env.sweep_names();
                        self.scrub_dead_writes(sets);
                        deleted = false;
                    }
                    let by_id_len = self.ctx.env.by_id.len();
                    let ref_var_keys = self.ctx.rt.by_ref.len();
                    let ref_var_total = self
                        .ctx
                        .rt
                        .by_ref
                        .values()
                        .map(|m| m.iter().map(|(_, n)| n as usize).sum::<usize>())
                        .sum();
                    let outstanding = self.ctx.rt.tasks.len()
                        + self.ctx.rt.timer_tasks.len()
                        + self.ctx.rt.custom_tasks.len()
                        + self.ctx.rt.watches.len()
                        + self.ctx.rt.var_watches.len();
                    let _ = res.send(crate::rt::EnvStats {
                        by_id_len,
                        ref_var_keys,
                        ref_var_total,
                        store_len: self.ctx.rt.store.len(),
                        aliases_len: self.ctx.rt.aliases.len()
                            + self.ctx.rt.alias_reads.len(),
                        lambda_defs_len: self.ctx.lambda_defs.len(),
                        lowerings_len: self.ctx.lowerings_len(),
                        nodes_len: self.nodes.len(),
                        outstanding,
                        restored: self.restored,
                    });
                }
                ToGX::FusionStats { res } => {
                    let _ = res.send(self.ctx.fusion.stats());
                }
                ToGX::WaitIdle { res } => self.idle_waiters.push(res),
                ToGX::NotifyIdle => self.notify_idle = true,
                ToGX::WaitSettled { until, res } => {
                    self.settle_waiters.retain(|(_, tx)| !tx.is_closed());
                    self.settle_waiters.push((until, res))
                }
                ToGX::TraceStart { max_events, max_cycles } => {
                    // Replacing an active trace drops its pending waiter and events.
                    self.trace = Some(TraceState::new(max_events, max_cycles));
                }
                ToGX::TraceStop => {
                    self.trace = None;
                }
                ToGX::TraceWaitIdle { res } => match self.trace.as_mut() {
                    None => {
                        let _ = res.send(None);
                    }
                    // A capped trace resolves here; otherwise at the idle check or
                    // when a cap trips.
                    Some(tr) => tr.wait(res, self.ctx.rt.cycle),
                },
            }
        }
        if deleted {
            self.ctx.view().release_references();
            self.ctx.env.sweep_names();
            self.scrub_dead_writes(sets);
        }
    }

    /// Record a [`TraceEvent::Compiled`] anchor for each expression of a
    /// successful `compile`/`load`; their init cycle is the next to run.
    fn record_compiled(&mut self, r: &Result<CompRes>) {
        if let (Ok(cr), Some(tr)) = (r, self.trace.as_mut()) {
            for e in cr.exprs.iter() {
                tr.record_compiled(self.ctx.rt.cycle, e.id);
            }
        }
    }

    fn cycle_ready(&self) -> bool {
        !self.held_answers.is_empty()
            || !self.ctx.rt.updated.is_empty()
            || !self.ctx.rt.var_updates.is_empty()
            || !self.ctx.rt.custom_updates.is_empty()
            || !self.ctx.rt.late.is_empty()
            || !self.ctx.rt.late_pollers.is_empty()
            || !self.ctx.rt.parked_boundaries.is_empty()
            || self.calls.iter().any(|c| c.arg.is_none())
    }

    fn prune_stale_timers(&self, timer_fires: &mut Vec<(BindId, (u64, Value))>) {
        timer_fires.retain(|(id, (seq, _))| self.ctx.rt.is_timer_live(id, *seq));
    }

    fn work_ready(
        &self,
        tasks: &[(BindId, Value)],
        timer_fires: &[(BindId, (u64, Value))],
        custom_tasks: &[(BindId, Box<dyn CustomBuiltinType>)],
        sets: &[EmbedderWrite],
    ) -> bool {
        self.cycle_ready()
            || !tasks.is_empty()
            || !timer_fires.is_empty()
            || !custom_tasks.is_empty()
            || !sets.is_empty()
            || self.debug.awaited()
    }

    async fn compile_root(
        &mut self,
        flags: BitFlags<CFlag>,
        text: ArcStr,
        probes: Option<&Probes>,
    ) -> Result<()> {
        let ori = Origin::new(None, Source::Unspecified, text);
        let exprs = expr::parser::parse(ori.clone())
            .with_context(|| format!("parsing the root module {ori}"))?;
        let exprs = join_in_order(
            exprs.iter().map(|e| e.resolve_modules(&self.resolvers, probes)),
        )
        .await?;
        self.prune_static_resolution();
        let mut nodes: LPooled<Vec<_>> = LPooled::take();
        for e in exprs.iter() {
            let (n, advanced) =
                crate::compile_stmt(&mut self.ctx.view(), flags, &self.scope, e.clone())
                    .with_context(|| format!("compiling root expression {e}"))
                    .with_context(|| ori.clone())?;
            self.scope = advanced;
            nodes.push(n);
        }
        for (e, n) in exprs.iter().zip(nodes.drain(..)) {
            self.ctx.rt.updated.insert(e.id, true);
            self.nodes.insert(e.id, n);
        }
        Ok(())
    }

    /// Compile and install the statements of `text`, all or none: a
    /// failure leaves the session as it was.
    async fn compile(&mut self, rt: GXHandle, text: ArcStr) -> Result<CompRes> {
        let load = self.ctx.env.block_types.next_load();
        let ori = Origin::new(None, Source::Unspecified, text).loaded(load);
        let exprs = expr::parser::parse(ori.clone())?;
        if exprs.iter().all(|e| matches!(e.kind, ExprKind::NoOp)) {
            return Ok(CompRes {
                exprs: SmallVec::new(),
                env: self.ctx.env.clone(),
                fused: self.ctx.fusion.fused(),
            });
        }
        let exprs = join_in_order(
            exprs
                .iter()
                .filter(|e| !matches!(e.kind, ExprKind::NoOp))
                .map(|e| e.resolve_modules(&self.resolvers, None)),
        )
        .await?;
        self.prune_static_resolution();
        self.ctx.view().release_references();
        self.ctx.env.sweep_names();
        let scope = self.scope.clone();
        let saved = Saved::take(&mut self.ctx.cx);
        let mut nodes: LPooled<Vec<_>> = LPooled::take();
        let mut failed = None;
        for e in exprs.iter() {
            let stmt = crate::compile_stmt(
                &mut self.ctx.view(),
                self.flags,
                &self.scope,
                e.clone(),
            );
            match stmt.with_context(|| ori.clone()) {
                Ok((n, advanced)) => {
                    self.scope = advanced;
                    nodes.push(n);
                }
                Err(e) => {
                    failed = Some(e);
                    break;
                }
            }
        }
        if let Some(e) = failed {
            saved.rollback(&mut self.ctx.view(), |ctx| {
                for mut n in nodes.drain(..) {
                    n.delete(ctx);
                }
            });
            self.scope = scope;
            return Err(e);
        }
        let comp_exprs = exprs
            .iter()
            .zip(nodes.drain(..))
            .map(|(e, n)| {
                let output = is_output_kind(&e.kind);
                let typ = shown_type(&self.ctx.env, &self.scope, &n);
                self.ctx.rt.updated.insert(e.id, true);
                self.nodes.insert(e.id, n);
                CompExp { id: e.id, output, typ, rt: rt.clone() }
            })
            .collect::<SmallVec<[_; 1]>>();
        let fused = self.ctx.fusion.fused();
        Ok(CompRes { exprs: comp_exprs, env: self.ctx.env.clone(), fused })
    }

    async fn load_exprs(
        &self,
        source: &Load,
        resolvers: &Resolvers,
        probes: Option<&Probes>,
        load: u32,
    ) -> Result<(Origin, Arc<[Expr]>, Option<Sig>)> {
        let (ori, exprs, sig) = match source {
            Load::File(file) => {
                let overrides = resolvers.iter().find_map(|r| r.overrides());
                let root = RootFile::load(file, overrides.as_ref(), probes, load).await?;
                (root.ori, root.exprs, root.sig)
            }
            Load::Netidx(path) => {
                let root = RootFile::load_netidx(path, resolvers, probes, load).await?;
                (root.ori, root.exprs, root.sig)
            }
            Load::Text(src) => {
                let ori = Origin::new(None, Source::Program, src.clone()).loaded(load);
                (ori.clone(), expr::parser::parse(ori)?, None)
            }
        };
        Ok((ori, exprs, sig))
    }

    async fn check(
        &mut self,
        source: &Load,
        resolver_override: Option<Vec<ResolverRef>>,
        initial_scope: Option<ArcStr>,
        expr_types: bool,
    ) -> std::result::Result<crate::rt::CheckResult, crate::rt::CheckFailure> {
        self.ctx.view().release_references();
        self.ctx.env.sweep_names();
        let env = self.ctx.env.clone();
        let load = self.ctx.env.block_types.next_load();
        // a check runs nothing: everything it compiled is rolled back
        let saved = Saved::take(&mut self.ctx.cx);
        self.ctx.cx.partial_env = None;
        if let IdeMode::Lsp(sink) = &mut self.ctx.cx.env.ide {
            *sink = Some(Arc::new(parking_lot::Mutex::new(Ide::new())));
        }
        let resolvers_for_call: Resolvers = match resolver_override {
            Some(v) => std::sync::Arc::from(v),
            None => self.resolvers.clone(),
        };
        let mut nodes: LPooled<Vec<Node>> = LPooled::take();
        let go = async {
            let st = Instant::now();
            // A package root is the body of `mod <package>`, recompiled
            // over the copy registered at startup.
            let overrides = resolvers_for_call.iter().find_map(|r| r.overrides());
            // a package root is the body of a module under its name; a lone
            // root is a script, its interface checked over its names
            let (ori, exprs, modules_at, as_module, sig) = match (&initial_scope, source)
            {
                (Some(name), Load::File(file)) => {
                    let path =
                        ModPath(netidx_core::path::Path::root().append(name.as_str()));
                    self.ctx.env.unbind_scope_subtree(&path);
                    // a package this binary was not built with is still
                    // the root `package::` names
                    self.ctx.env.package_roots.insert(name.clone());
                    let root =
                        RootFile::load(file, overrides.as_ref(), None, load).await?;
                    let ori = root.ori.clone();
                    (
                        ori,
                        Arc::from_iter([root.into_module(name.clone())]),
                        path,
                        true,
                        None,
                    )
                }
                (Some(_), _) => {
                    return Err(
                        anyhow!("only a file can be checked as a package root").into()
                    );
                }
                (None, _) => {
                    let (ori, exprs, sig) =
                        self.load_exprs(source, &resolvers_for_call, None, load).await?;
                    (ori, exprs, ModPath::root(), false, sig)
                }
            };
            let exprs = join_in_order(exprs.iter().map(|e| {
                e.resolve_modules_in_scope(&modules_at, &resolvers_for_call, None)
            }))
            .await?;
            info!("parse and resolve time: {:?}", st.elapsed());
            self.prune_static_resolution();
            // the check alone: definitions and call sites, no elaboration;
            // `--expand` prints each instance's step boundaries, so it builds
            let flags = if self.flags.contains(CFlag::ExpandSeq) {
                self.flags
            } else {
                self.flags | CFlag::CheckOnly
            };
            let res = match as_module {
                true => exprs
                    .iter()
                    .try_for_each(|e| {
                        let (n, _) = crate::compile_stmt(
                            &mut self.ctx.view(),
                            flags,
                            &Scope::root(),
                            e.clone(),
                        )?;
                        nodes.push(n);
                        Ok(())
                    })
                    .and_then(|()| self.warn_unused_imports(&env, flags))
                    .with_context(|| ori.clone()),
                // A script checks as it runs: its file is one block.
                false => {
                    let stmts = Arc::from_iter(exprs.iter().cloned());
                    self.compile_script_root(flags, &ori, stmts, sig.as_ref(), &env)
                        .map(|(_, n)| nodes.push(n))
                }
            };
            if let Err(e) = res {
                let partial_env = self
                    .ctx
                    .cx
                    .partial_env
                    .take()
                    .unwrap_or_else(|| self.ctx.env.clone());
                let partial = self.ctx.env.ide.sink().and_then(|sink| {
                    let ide = mem::replace(&mut *sink.lock(), Ide::new());
                    ide.has_records()
                        .then_some(crate::rt::CheckResult { env: partial_env, ide })
                });
                return Err(crate::rt::CheckFailure { error: e, partial });
            }
            let env = self.ctx.env.clone();
            let mut ide = match self.ctx.env.ide.sink() {
                None => Ide::new(),
                Some(ide) => mem::replace(&mut *ide.lock(), Ide::new()),
            };
            if expr_types {
                crate::record_expr_types(&nodes, &mut ide.expr_types);
            }
            Ok(crate::rt::CheckResult { env, ide })
        };
        // a checker bug in one buffer must not end the runtime: the check
        // answers the panic and the session is put back
        let mut panicked = false;
        let res = match AssertUnwindSafe(go).catch_unwind().await {
            Ok(res) => res,
            Err(panic) => {
                panicked = true;
                let what = panic
                    .downcast_ref::<&str>()
                    .copied()
                    .or_else(|| panic.downcast_ref::<String>().map(|s| s.as_str()))
                    .unwrap_or("a panic");
                Err(crate::rt::CheckFailure {
                    error: anyhow!("the check panicked: {what}"),
                    partial: None,
                })
            }
        };
        self.ctx.cx.partial_env = None;
        saved.rollback(&mut self.ctx.view(), |ctx| {
            for mut n in nodes.drain(..) {
                n.delete(ctx);
            }
            if panicked {
                ctx.drop_deferred();
                ctx.clear_resolution_scratch();
            }
        });
        res
    }

    async fn load(
        &mut self,
        rt: GXHandle,
        source: &Load,
        resolvers: Option<Vec<ResolverRef>>,
    ) -> Result<CompRes> {
        let load = self.ctx.env.block_types.next_load();
        let ProgramRoot { id, output, typ, .. } =
            self.load_program(source, resolvers, None, load).await?;
        let res = smallvec![CompExp { id, output, typ, rt: rt.clone() }];
        let fused = self.ctx.fusion.fused();
        Ok(CompRes { exprs: res, env: self.ctx.env.clone(), fused })
    }

    /// Warn of each import a compile since `since` added that no lookup
    /// went through, the check and the run alike.
    fn warn_unused_imports(
        &self,
        since: &crate::env::Env,
        flags: BitFlags<CFlag>,
    ) -> Result<()> {
        self.ctx.env.unused_imports_since(since).try_for_each(|(key, e)| {
            let mut end = e.name_at;
            end.column += key.chars().count() as i32;
            self.ctx.env.warn_at(
                flags,
                &e.ori,
                e.name_at,
                end,
                format_args!("unused import `{key}`"),
            )
        })
    }

    /// Compile a resolved script's statements as one block, checking
    /// `sig` and warning of unused imports added since `before`.
    fn compile_script_root(
        &mut self,
        flags: BitFlags<CFlag>,
        ori: &Origin,
        exprs: Arc<[Expr]>,
        sig: Option<&Sig>,
        before: &crate::env::Env,
    ) -> Result<(ExprId, Node)> {
        let saved = Saved::take(&mut self.ctx.cx);
        let wrapped = wrap_file_in_block(exprs.clone(), Arc::new(ori.clone()));
        let id = wrapped.id;
        let mut n = crate::compile_script(
            &mut self.ctx.view(),
            flags,
            &Scope::root(),
            wrapped,
            &exprs,
            sig,
        )
        .with_context(|| ori.clone())?;
        if let Err(e) = self.warn_unused_imports(before, flags) {
            if self.ctx.env.ide.is_lsp() {
                self.ctx.cx.partial_env = Some(self.ctx.env.clone());
            }
            saved.rollback(&mut self.ctx.view(), |ctx| {
                n.delete(ctx);
                ctx.drop_deferred();
            });
            return Err(e.context(ori.clone()));
        }
        Ok((id, n))
    }

    /// Compile the program in `source`, adding every place its module
    /// resolution looked to `probes`.
    async fn load_program(
        &mut self,
        source: &Load,
        extra_resolvers: Option<Vec<ResolverRef>>,
        probes: Option<&Probes>,
        load: u32,
    ) -> Result<ProgramRoot> {
        let resolvers: Resolvers = match extra_resolvers {
            Some(extra) => {
                std::sync::Arc::from_iter(self.resolvers.iter().cloned().chain(extra))
            }
            None => self.resolvers.clone(),
        };
        let st = Instant::now();
        let (ori, exprs, sig) = self.load_exprs(source, &resolvers, probes, load).await?;
        info!("parse time: {:?}", st.elapsed());
        let st = Instant::now();
        let exprs =
            join_in_order(exprs.iter().map(|e| e.resolve_modules(&resolvers, probes)))
                .await?;
        info!("resolve time: {:?}", st.elapsed());
        let output = exprs.last().map(|e| is_output_kind(&e.kind)).unwrap_or(false);
        let stmts = Arc::from_iter(exprs.into_iter());
        self.prune_static_resolution();
        self.ctx.view().release_references();
        self.ctx.env.sweep_names();
        let before = self.ctx.env.clone();
        let (id, n) =
            self.compile_script_root(self.flags, &ori, stmts, sig.as_ref(), &before)?;
        let typ = n.typ().clone();
        self.nodes.insert(id, n);
        self.ctx.rt.updated.insert(id, true);
        Ok(ProgramRoot { id, output, typ, warnings: vec![] })
    }

    fn compile_callable(&mut self, v: Value, rt: GXHandle) -> Result<Callable> {
        let lb =
            v.downcast_ref::<LambdaDef>().ok_or_else(|| anyhow!("invalid lambda {v}"))?;
        let eid = ExprId::new();
        // the call's own instance: typing the argument references with the
        // definition's cells would merge this site's copy into them. A
        // defaulted label is left out, and the bind fills its default.
        let _level = AtLevel::enter(Level::TOP);
        let _bounds = bounds::Check::begin();
        let callee = lb.typ.instantiate(current_level());
        let ftype = FnType {
            args: callee.args.iter().filter(|a| !a.has_default()).cloned().collect(),
            ..callee.clone()
        };
        // a call is the delivery of its arguments: with none it would run
        // once, now, and never when called
        if ftype.args.is_empty() {
            bail!(
                "a callable needs an argument without a default to call it with \
                 (`|_: null| ..`)"
            )
        }
        let saved = Saved::take(&mut self.ctx.cx);
        let args: Box<[BindId]> = ftype.args.iter().map(|_| BindId::new()).collect();
        let argn = ftype.args.iter().zip(args.iter());
        let argn = argn
            .map(|(arg, id)| {
                genn::reference(&mut self.ctx.view(), *id, arg.typ.clone(), eid)
            })
            .collect::<smallvec::SmallVec<[_; 2]>>();
        let fnode = genn::constant(v.clone(), Type::Fn(crate::Gc::new(callee)));
        let mut n = match genn::apply(fnode, Scope::root(), argn, &ftype, eid) {
            Ok(n) => n,
            Err(e) => {
                saved.rollback(&mut self.ctx.view(), |ctx| ctx.drop_deferred());
                return Err(e);
            }
        };
        self.ctx.view().open_compile_frame(eid);
        if let Err(e) = crate::check_and_fuse_with(
            &mut self.ctx.view(),
            self.flags,
            &mut n,
            &|ctx| check_callable_args(&ctx.env, &ftype, true),
            &|ctx, _| check_callable_args(&ctx.env, &ftype, false),
        ) {
            saved.rollback(&mut self.ctx.view(), |ctx| {
                n.delete(ctx);
                ctx.drop_deferred();
            });
            return Err(e);
        }
        // its init runs in the next cycle, as a compiled root's does
        self.ctx.rt.updated.insert(eid, true);
        let cid = CallableId::new();
        let answer = ExprId::new();
        self.callables
            .insert(cid, CallableInt { expr: eid, answer, args, typ: ftype.clone() });
        self.nodes.insert(eid, n);
        let env = self.ctx.env.clone();
        Ok(Callable { expr: eid, answer, rt, env, id: cid, lambda: lb.id, typ: ftype })
    }

    fn compile_ref(&mut self, rt: GXHandle, id: BindId) -> Result<Ref> {
        let eid = ExprId::new();
        let typ = self
            .ctx
            .env
            .by_id
            .get(&id)
            .map(|b| b.typ.clone())
            .unwrap_or_else(|| Type::Any);
        let n = genn::reference(&mut self.ctx.view(), id, typ.clone(), eid);
        self.ctx.view().apply_deferred();
        self.nodes.insert(eid, n);
        Ok(Ref {
            id: eid,
            bid: id,
            typ,
            last: self.ctx.rt.store_value(self.ctx.rt.var_of(id)),
            rt,
        })
    }

    fn call_callable(
        &mut self,
        id: CallableId,
        args: ValArray,
        answered: bool,
        sets: &mut Vec<EmbedderWrite>,
    ) -> Result<()> {
        let c =
            self.callables.get(&id).ok_or_else(|| anyhow!("unknown callable {id:?}"))?;
        crate::rt::check_args(&c.typ, &self.ctx.env, &args)?;
        self.calls.push_back(CallInFlight {
            arg: c.args.first().copied(),
            expr: c.expr,
            answer: answered.then_some(c.answer),
        });
        let mut set = SETS.take();
        set.extend(c.args.iter().zip(args.iter()).map(|(id, v)| (*id, v.clone())));
        sets.push(EmbedderWrite::Call(set));
        Ok(())
    }

    /// The calls whose arguments this cycle delivered, leaving the rest:
    /// (call site, answer id) for each answered one. A variable takes one
    /// delivery a cycle, so its oldest call is the one made.
    fn calls_made(&mut self, answering: &mut Vec<(ExprId, ExprId)>) {
        let mut seen: LPooled<Vec<BindId>> = LPooled::take();
        let variables = &self.ctx.event.variables;
        self.calls.retain(|c| {
            let now = match c.arg {
                None => true,
                Some(arg) if seen.contains(&arg) => false,
                Some(arg) => {
                    seen.push(arg);
                    variables.contains_key(&arg)
                }
            };
            if now && let Some(answer) = c.answer {
                answering.push((c.expr, answer))
            }
            !now
        });
    }

    /// Delete a callable: its calls are made, with nothing to answer,
    /// next cycle, and its arguments' stored and pending values go.
    fn delete_callable(&mut self, id: CallableId, sets: &mut Vec<EmbedderWrite>) {
        if let Some(c) = self.callables.remove(&id) {
            for call in self.calls.iter_mut().filter(|call| call.expr == c.expr) {
                call.arg = None
            }
            for w in sets.iter_mut() {
                if let EmbedderWrite::Call(set) = w {
                    set.retain(|(id, _)| !c.args.contains(id));
                }
            }
            sets.retain(|w| !matches!(w, EmbedderWrite::Call(set) if set.is_empty()));
            for a in c.args.iter() {
                self.ctx.rt.forget_writes(*a);
                self.ctx.rt.store_remove(self.ctx.rt.var_of(*a));
            }
            if let Some(mut n) = self.nodes.remove(&c.expr) {
                n.delete(&mut self.ctx.view())
            }
        }
    }

    /// The idle verdict: `Idle` to a subscriber that asked for it, then
    /// the answers of the idle waiters, of the settle waiters `quiet`
    /// holds for and of the trace's. True when the `Idle` is owed, the
    /// subscriber's channel being full: the idle waiters are answered at
    /// the verdict after its send, so it precedes their answers.
    fn answer_idle(&mut self, quiet: impl Fn(&Settle) -> bool) -> bool {
        let mut idle_owed = false;
        if self.notify_idle {
            match self.sub.try_reserve() {
                Ok(permit) => {
                    let mut batch = self.batch_pool.take();
                    batch.push(GXEvent::Idle);
                    permit.send(batch);
                    self.notify_idle = false;
                }
                Err(tmpsc::error::TrySendError::Full(())) => idle_owed = true,
                Err(tmpsc::error::TrySendError::Closed(())) => self.notify_idle = false,
            }
        }
        if !idle_owed {
            for tx in self.idle_waiters.drain(..) {
                let _ = tx.send(());
            }
        }
        for (_, tx) in self.settle_waiters.extract_if(.., |(until, _)| quiet(until)) {
            let _ = tx.send(());
        }
        if let Some(tr) = self.trace.as_mut() {
            tr.resolve(self.ctx.rt.cycle.saturating_sub(1));
        }
        idle_owed
    }

    /// What is left of a runtime whose program ended itself
    /// (`Control::exit`): it runs no cycle, so nothing the program left
    /// queued or in flight is delivered and no write of its embedder's
    /// lands, and it answers its embedder as an idle runtime does until
    /// the embedder stops it.
    async fn run_exited(
        &mut self,
        to_rt: &mut UnboundedReceiver<ToGX>,
        aborted: &Notify,
        sets: &mut Vec<EmbedderWrite>,
        input: &mut Vec<ToGX>,
    ) {
        if self.ctx.control.interrupted() {
            return;
        }
        self.debug.fail_pending_exited();
        while !self.ctx.control.interrupted() {
            sets.clear();
            self.calls.clear();
            let idle_owed = self.answer_idle(|_| true);
            select! {
                permit = reserve_or_never(&self.sub, idle_owed) => {
                    if let Ok(permit) = permit {
                        let mut batch = self.batch_pool.take();
                        batch.push(GXEvent::Idle);
                        permit.send(batch);
                    }
                    self.notify_idle = false;
                    continue
                },
                _ = aborted.notified() => continue,
                n = to_rt.recv_many(input, INPUT_BATCH) => if n == 0 {
                    break
                },
            }
            if self.ctx.control.interrupted() {
                break;
            }
            let mut batch = self.batch_pool.take();
            self.process_input_batch(sets, input, &mut batch).await;
            if !batch.is_empty() {
                self.send_batch(batch, sets, to_rt, input, aborted).await
            }
        }
    }

    pub(super) async fn run(
        mut self,
        to_rt: &mut tmpsc::UnboundedReceiver<ToGX>,
        aborted: &Notify,
    ) -> Result<()> {
        let mut tasks: Vec<(BindId, Value)> = vec![];
        let mut timer_fires: Vec<(BindId, (u64, Value))> = vec![];
        let mut sets: Vec<EmbedderWrite> = vec![];
        let mut custom_tasks: Vec<(BindId, Box<dyn CustomBuiltinType>)> = vec![];
        let mut input = vec![];
        // Consecutive apparently-idle passes; reset by any ready work.
        let mut idle_passes: u32 = 0;
        let mut first_cycle = true;
        'main: loop {
            // Pending commands' response channels drop on return, so blocked
            // callers get an error instead of hanging.
            if self.ctx.control.interrupted() {
                return Ok(());
            }
            macro_rules! peek {
                (tasks) => {
                    while let Some(r) = self.ctx.rt.tasks.try_join_next() {
                        tasks.extend(joined(r));
                    }
                };
                (timer_tasks) => {
                    while let Some(r) = self.ctx.rt.timer_tasks.try_join_next() {
                        timer_fires.extend(joined(r));
                    }
                };
                (custom_tasks) => {
                    while let Some(r) = self.ctx.rt.custom_tasks.try_join_next() {
                        custom_tasks.extend(joined(r));
                    }
                };
                (watches) => {
                    drain_ready(&mut self.ctx.rt.watches, &mut custom_tasks)
                };
                (var_watches) => {
                    drain_ready(&mut self.ctx.rt.var_watches, &mut tasks)
                };
                (input) => {
                    while let Ok(m) = to_rt.try_recv() {
                        input.push(m);
                    }
                };
                ($($item:tt),+) => {{
                    $(peek!($item));+
                }};
            }
            // Drain every non-blocking source before the idle test: an
            // undelivered update in a watch channel is pending work that
            // `cycle_ready` cannot see until it is drained.

            // A held runtime starts no cycle of the program's: what waits
            // for one keeps waiting, and only what a debugger asks wakes it.
            let held = self.debug.held();
            // XCR gemini for gemini: [bug/high] While the runtime is held
            // (`Sessions::held`), `GX::run` still drains `watches`, `tasks`,
            // `timer_tasks`, `var_watches`, and `custom_tasks` unconditionally in
            // `peek!` and polls all five arms in its `select!` loop without gating on
            // `!held`, contrary to `design/debugger.md` ("stops polling the embedder's
            // sources"). Any active watch source backed by a bounded `mpsc::channel`
            // (such as `sys::fs::watch`, `sys::tcp::serve`, or `sys::net`) is
            // continuously drained into unbounded local `Vec` buffers while paused,
            // breaking backpressure, waking `GX::run` on every event, growing memory
            // without bound while held, and underreporting `rt.tasks.len()` in `info`.
            // Compute `held` before draining sources and gate both the `peek!` drains
            // of program sources and those five `select!` arms on `!held`; probe:
            // design/review-2026-12-12/repro/c-debug-held-polls-sources.py (c-debug-05)
            // 2026-12-13 gemini: Computed held before source drains in GX::run, gated
            // peek! drains and all five select! program-source arms on !held, and
            // drained waiting sources immediately on resume (held && !quiet). Pins:
            // graphix-compiler rt::gx::tests::held_runtime_does_not_poll_watch_channel,
            // graphix-tests shared cr_w2e::held_runtime_does_not_poll_spawned_tasks.
            if held {
                peek!(input);
            } else {
                peek!(watches, tasks, timer_tasks, var_watches, custom_tasks, input);
                self.prune_stale_timers(&mut timer_fires);
            }
            // the send loop parks the input it serves in `sets`
            let ready = match held {
                true => !input.is_empty() || self.debug.awaited(),
                false => {
                    !input.is_empty()
                        || self.work_ready(&tasks, &timer_fires, &custom_tasks, &sets)
                }
            };
            // An idle waiter resolves once the runtime is idle, confirmed on
            // a second consecutive pass: the first may race an in-flight
            // spawned task.
            let mut idle_owed = false;
            if !ready && !held {
                // a settle waiter waits out what is outstanding without
                // the grace loop: a finished task or a fire wakes it
                let replies = self.ctx.rt.replies_pending();
                let sources = self.ctx.rt.outstanding();
                let quiet = |until: &Settle| match until {
                    Settle::Replies => !replies,
                    Settle::Sources => !sources,
                };
                let settled = self.settle_waiters.iter().any(|(until, _)| quiet(until));
                let waiter = self.trace.is_some()
                    || !self.idle_waiters.is_empty()
                    || self.notify_idle
                    || settled;
                if waiter && idle_passes == 0 {
                    idle_passes = 1;
                } else {
                    idle_owed = self.answer_idle(quiet);
                    idle_passes = 0;
                }
            } else {
                idle_passes = 0;
            }
            let mut woke = true;
            select! {
                _ = idle_grace(idle_passes > 0 && !ready) => {
                    woke = false;
                    peek!(watches, tasks, timer_tasks, var_watches, custom_tasks, input)
                },
                up = join_or_wait(&mut self.ctx.rt.tasks), if !held => {
                    tasks.extend(joined(up));
                    peek!(watches, tasks, timer_tasks, var_watches, custom_tasks, input)
                },
                up = join_or_wait(&mut self.ctx.rt.timer_tasks), if !held => {
                    timer_fires.extend(joined(up));
                    peek!(watches, tasks, timer_tasks, var_watches, custom_tasks, input)
                },
                up = join_or_wait(&mut self.ctx.rt.custom_tasks), if !held => {
                    custom_tasks.extend(joined(up));
                    peek!(watches, tasks, timer_tasks, var_watches, custom_tasks, input)
                },
                up = next_or_ended(&mut self.ctx.rt.watches), if !held => {
                    if let Some(mut up) = up {
                        for v in up.drain(..) {
                            custom_tasks.push(v);
                        }
                    }
                    peek!(watches, tasks, timer_tasks, var_watches, custom_tasks, input)
                },
                up = next_or_ended(&mut self.ctx.rt.var_watches), if !held => {
                    if let Some(mut up) = up {
                        for v in up.drain(..) {
                            tasks.push(v);
                        }
                    }
                    peek!(watches, tasks, timer_tasks, var_watches, custom_tasks, input)
                },
                _ = or_never(ready) => {
                    peek!(input);
                    if !held {
                        peek!(watches, tasks, timer_tasks, var_watches, custom_tasks);
                    }
                },
                permit = reserve_or_never(&self.sub, idle_owed) => {
                    if let Ok(permit) = permit {
                        let mut batch = self.batch_pool.take();
                        batch.push(GXEvent::Idle);
                        permit.send(batch);
                    }
                    self.notify_idle = false;
                    continue 'main
                },
                _ = aborted.notified() => (),
                n = to_rt.recv_many(&mut input, INPUT_BATCH) => {
                    if n == 0 {
                        break 'main Ok(())
                    }
                    if !held {
                        peek!(watches, tasks, timer_tasks, var_watches, custom_tasks);
                    }
                },
            }
            // the grace confirms idleness only across two quiet passes in a row
            if woke {
                idle_passes = 0;
            }
            // an abort that landed while waiting ends the loop before the
            // next cycle
            if self.ctx.control.interrupted() {
                return Ok(());
            }
            let mut batch = self.batch_pool.take();
            self.process_input_batch(&mut sets, &mut input, &mut batch).await;
            if self.ctx.control.interrupted() {
                return Ok(());
            }
            if self.ctx.control.exited() {
                if !batch.is_empty() {
                    self.send_batch(batch, &mut sets, to_rt, &mut input, aborted).await;
                }
                if self.ctx.control.interrupted() {
                    return Ok(());
                }
                self.run_exited(to_rt, aborted, &mut sets, &mut input).await;
                return Ok(());
            }
            // a held runtime runs a cycle only for what a session waits on,
            // and an idle wake with nothing ready skips the cycle altogether
            let quiet = self.debug.held();
            if held && !quiet {
                peek!(watches, tasks, timer_tasks, var_watches, custom_tasks);
            }
            if !quiet {
                self.prune_stale_timers(&mut timer_fires);
            }
            let run_cycle = match quiet {
                true => self.debug.awaited(),
                false => self.work_ready(&tasks, &timer_fires, &custom_tasks, &sets),
            };
            if !run_cycle {
                if !batch.is_empty() {
                    self.send_batch(batch, &mut sets, to_rt, &mut input, aborted).await
                }
                continue 'main;
            }
            let st = Instant::now();
            self.do_cycle(
                quiet,
                &mut tasks,
                &mut timer_fires,
                &mut sets,
                &mut custom_tasks,
                to_rt,
                &mut input,
                aborted,
                batch,
            )
            .await;
            if first_cycle {
                first_cycle = false;
                info!("first cycle time: {:?}", st.elapsed());
            }
            // XCR gemini for gemini: [bug/high] `GX::run` checks
            // `control.process_exit()` and `control.exited()` after `do_cycle` without
            // first checking `control.interrupted()`, and enters `GX::run_exited` after
            // `send_batch` without rechecking `control.interrupted()`, where
            // `run_exited` calls `debug.fail_pending_exited()` before its loop guard.
            // If a cycle calls `sys::exit(code)` and then aborts on
            // `GRAPHIX_ACTIVATION_BUDGET`, stack depth, or `GXHandle::interrupt()`, an
            // embedder without `ExitRequest` immediately kills the host process via
            // `std::process::exit(code)` instead of stopping the runtime with the abort
            // error, and an embedder with `ExitRequest` enters `run_exited` and falsely
            // sends `Fired::Exited` ("the program has exited") to waiting debugger
            // sessions. Return `Ok(())` whenever `self.ctx.control.interrupted()` is
            // set immediately after `do_cycle` (before `process_exit` and `exited`) and
            // guard `GX::run_exited` against calling `fail_pending_exited` when already
            // interrupted; probe:
            // design/review-2026-12-12/repro/c-rt-run-exit-after-interrupt.sh (c-rt-04)
            // 2026-12-13 gemini: Checked control.interrupted() immediately after
            // do_cycle (before process_exit and run_exited), after send_batch in the
            // pre-cycle exited branch, and at the entry of GX::run_exited before
            // fail_pending_exited. Pin: graphix-tests shared
            // cr_w2e::interrupt_takes_precedence_over_exit_in_same_cycle.
            if self.ctx.control.interrupted() {
                return Ok(());
            }
            if let Some(code) = self.ctx.control.process_exit() {
                use std::io::Write;
                let _ = std::io::stdout().flush();
                let _ = std::io::stderr().flush();
                std::process::exit(code)
            }
            if self.ctx.control.exited() {
                self.run_exited(to_rt, aborted, &mut sets, &mut input).await;
                return Ok(());
            }
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::rt::{
        GXRt,
        debug::{
            Client, Debugger,
            proto::{Command, Reply},
        },
    };
    use arcstr::literal;
    use tokio::time::timeout;

    /// Pins `c-debug-05`: while held (`pause`), `GX::run` stops polling bounded
    /// `var_watches` channels so backpressure holds until `continue`.
    #[tokio::test(flavor = "multi_thread", worker_threads = 2)]
    async fn held_runtime_does_not_poll_watch_channel() -> Result<()> {
        static VAR_BATCH: std::sync::LazyLock<Pool<Vec<(BindId, Value)>>> =
            std::sync::LazyLock::new(|| Pool::new(8, 64));

        let ctx = GXRt::new_state()?;
        let (tx, mut rx) = tmpsc::channel(64);
        let gx = GXConfig::builder(ctx, tx).build()?.start().await?;
        let comp = gx.compile(literal!("let n = 0;\nn")).await?;
        let out = comp.exprs.last().unwrap().id;
        let n_id = comp
            .env
            .lookup_bind(&ModPath::root(), &ModPath::from_iter(["n"]))?
            .unwrap()
            .1
            .id;

        // Wait for initial 0 delivery
        loop {
            let batch = timeout(Duration::from_secs(5), rx.recv()).await?.unwrap();
            if batch
                .iter()
                .any(|e| matches!(e, GXEvent::Updated(id, Value::I64(0)) if *id == out))
            {
                break;
            }
        }

        let (mut wtx, wrx) = futures::channel::mpsc::channel(2);
        gx.with_ctx(move |ctx| ctx.rt.watch_var(wrx)).await?;

        let debugger = Debugger::new(gx.clone());
        let (ours, theirs) = tokio::io::duplex(1 << 16);
        let served = tokio::spawn(async move { debugger.serve(theirs).await });
        let mut client = Client::connect(ours).await?;
        assert!(matches!(client.request(Command::Pause).await?, Reply::Paused { .. }));

        let mut filled = 0usize;
        for i in 1..=16i64 {
            let mut batch = VAR_BATCH.take();
            batch.push((n_id, Value::I64(i)));
            match wtx.try_send(batch) {
                Ok(()) => filled += 1,
                Err(e) if e.is_full() => break,
                Err(e) => bail!("unexpected watch error: {e}"),
            }
        }
        assert!(filled <= 4, "bounded watch channel should saturate, filled {filled}");

        // Round-trip a debugger command while paused; channel must remain full
        assert!(
            matches!(client.request(Command::Info).await?, Reply::Info { info } if info.held)
        );
        let mut probe = VAR_BATCH.take();
        probe.push((n_id, Value::I64(999)));
        assert!(
            wtx.try_send(probe).is_err_and(|e| e.is_full()),
            "held runtime must not drain watch channels"
        );

        assert!(matches!(client.request(Command::Continue).await?, Reply::Running));
        loop {
            let batch = timeout(Duration::from_secs(5), rx.recv()).await?.unwrap();
            if batch.iter().any(|e| matches!(e, GXEvent::Updated(id, Value::I64(v)) if *id == out && *v >= 1)) {
                break;
            }
        }

        drop(wtx);
        drop(client);
        let _ = served.await?;
        drop(comp);
        gx.shutdown().await;
        Ok(())
    }
}
