use crate::{
    BindId, ExecCtx, block_component,
    env::{self, ActiveLoads, Lexical},
    expr::{self, Expr, ExprId, ModPath},
    place_component, prune,
};
use parking_lot::Mutex;
use poolshark::local::LPooled;
use smallvec::SmallVec;
use std::{
    fmt::Debug,
    sync::{
        OnceLock,
        atomic::{AtomicBool, AtomicU8, AtomicU64, Ordering},
    },
};
use triomphe::Arc;

/// A deferred import-existence check; see [`CompileCtx::pending_imports`].
#[derive(Debug)]
pub(crate) struct PendingImport {
    pub(crate) scope: ModPath,
    pub(crate) key: compact_str::CompactString,
    pub(crate) entry: env::ImportEntry,
    pub(crate) pos: crate::SourcePosition,
    pub(crate) ori: triomphe::Arc<expr::Origin>,
}

/// The lexical scope (module and block nesting path) and dynamic scope
/// (the error handlers visible to a `?`, following the call chain) of
/// a point in a program, and the load it is in.
#[derive(Debug, Clone)]
pub struct Scope {
    pub lexical: ModPath,
    pub dynamic: DynScope,
    /// The active dynamic module loads at this point, the [`Lexical::load`]
    /// of the view it compiled under. A call made here, in whatever cycle,
    /// is a call in them ([`Lexical::called_in`]).
    pub load: ActiveLoads,
}

impl Scope {
    pub fn append<S: AsRef<str> + ?Sized>(&self, s: &S) -> Self {
        Self { lexical: ModPath(self.lexical.append(s)), ..self.clone() }
    }

    /// This scope for what compiles under `view`.
    pub fn in_view(&self, view: &Lexical) -> Self {
        Self { load: view.load.clone(), ..self.clone() }
    }

    /// Append a generated block-scope component a scope Rust builds at
    /// run time names by a fresh id.
    pub fn append_block(&self, kind: &str, id: u64) -> Self {
        self.append(block_component(kind, id).as_str())
    }

    /// Append the component of the scope `spec` opens (do/fn/sel/ca
    /// level), named by where it is written; `ordinal` tells apart the
    /// scopes one expression opens.
    pub fn append_place(&self, kind: &str, spec: &Expr, ordinal: Option<usize>) -> Self {
        self.append(place_component(kind, &spec.ori, spec.pos, ordinal).as_str())
    }

    /// The scope covered by a handler of `kind` installed here.
    pub fn with_catch(&self, catch: (BindId, ExprId), kind: HandlerKind) -> Self {
        Self { dynamic: self.dynamic.with_catch(catch, kind), ..self.clone() }
    }

    /// The scope inside an `on` block compiled here.
    pub(crate) fn with_on(&self) -> Self {
        Self { dynamic: self.dynamic.with_on(), ..self.clone() }
    }

    /// The scope of an `on` block's event, which the blocks around it clock.
    pub(crate) fn outside_on(&self) -> Self {
        Self { dynamic: self.dynamic.outside_on(), ..self.clone() }
    }

    /// The scope inside a seq machine compiled here: in an `on` block, a
    /// scope with no pulse, since the block's event does not run a step again.
    pub(crate) fn with_steps(&self) -> Self {
        match self.dynamic.on_scope() {
            Some(_) => self.with_on(),
            None => self.clone(),
        }
    }

    /// The scope inside a lambda instance's body, carrying its call clock when
    /// it is called inside the `on` block that wrote it.
    pub(crate) fn with_on_call(&self, on_call: Option<BindId>) -> Self {
        Self { dynamic: self.dynamic.with_on_call(on_call), ..self.clone() }
    }

    /// Carry the pulse of the `on` block that wrote the lambda or default
    /// being compiled.
    pub(crate) fn with_on_def_pulse(&self, on_def_pulse: Option<BindId>) -> Self {
        Self { dynamic: self.dynamic.with_on_def_pulse(on_def_pulse), ..self.clone() }
    }

    /// This scope detached from any enclosing `on` block or call clock, keeping
    /// its error handlers.
    pub(crate) fn without_on(&self) -> Self {
        Self { dynamic: self.dynamic.without_on(), ..self.clone() }
    }

    pub fn root() -> Self {
        Self {
            lexical: ModPath::root(),
            dynamic: DynScope::root(),
            load: ActiveLoads::default(),
        }
    }
}

/// One compiled `on` block's dynamic scope identity, chained to any
/// enclosing `on` block so nested `on` blocks match outer definitions too,
/// together with its latched event pulse binding (`#onh`) when present and the
/// enclosing call clock and defining pulse saved across the block's trigger.
struct OnNode {
    parent: Option<OnScope>,
    clock: OnceLock<BindId>,
    outer_call: Option<BindId>,
    outer_def_pulse: Option<BindId>,
}

impl Drop for OnNode {
    fn drop(&mut self) {
        let mut cur = self.parent.take();
        while let Some(on) = cur {
            match Arc::try_unwrap(on.0) {
                Ok(mut node) => cur = node.parent.take(),
                Err(_) => break,
            }
        }
    }
}

#[derive(Clone)]
pub(crate) struct OnScope(Arc<OnNode>);

impl OnScope {
    pub(crate) fn new(
        parent: Option<OnScope>,
        outer_call: Option<BindId>,
        outer_def_pulse: Option<BindId>,
    ) -> Self {
        Self(Arc::new(OnNode {
            parent,
            clock: OnceLock::new(),
            outer_call,
            outer_def_pulse,
        }))
    }

    pub(crate) fn with_clock(parent: Option<OnScope>, clock: Option<BindId>) -> Self {
        let cell = OnceLock::new();
        if let Some(id) = clock {
            let _ = cell.set(id);
        }
        Self(Arc::new(OnNode {
            parent,
            clock: cell,
            outer_call: None,
            outer_def_pulse: None,
        }))
    }

    pub(crate) fn set_clock(&self, id: BindId) {
        let _ = self.0.clock.set(id);
    }

    pub(crate) fn clock(&self) -> Option<BindId> {
        self.0.clock.get().copied()
    }

    pub(crate) fn outer_call(&self) -> Option<BindId> {
        self.0.outer_call
    }

    pub(crate) fn outer_def_pulse(&self) -> Option<BindId> {
        self.0.outer_def_pulse
    }

    pub(crate) fn identity(&self) -> usize {
        Arc::as_ptr(&self.0) as *const () as usize
    }

    pub(crate) fn same(&self, other: &Self) -> bool {
        Arc::ptr_eq(&self.0, &other.0)
    }

    pub(crate) fn parent(&self) -> Option<OnScope> {
        self.0.parent.clone()
    }
}

/// The dynamic scope visible at a point: the chain of installed error
/// handlers (innermost first), the chain of enclosing `on` blocks, the
/// call clock inside a lambda called within the `on` block that wrote it,
/// and the pulse of the `on` block that wrote the enclosing lambda/default.
#[derive(Clone, Default)]
pub struct DynScope {
    handler: Option<ErrorHandler>,
    on: Option<OnScope>,
    on_call: Option<BindId>,
    on_def_pulse: Option<BindId>,
}

/// What installed a handler. A seq machine's and a `try`'s count the
/// errors raised to the handlers under them, which their steps wait on.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum HandlerKind {
    Catch,
    Try,
    Machine,
}

#[repr(u8)]
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum PollerState {
    Idle = 0,
    Running = 1,
    Owed = 2,
}

#[derive(Clone)]
struct Poller {
    root: ExprId,
    boundary: prune::BoundaryRef,
    /// Shared activity state of a `SeqGuard` poller (`None` for a `Catch`).
    state: Option<Arc<AtomicU8>>,
    /// Shared read stamp of a `SeqGuard` poller (`None` for a `Catch`).
    read: Option<prune::ReadStamp>,
}

#[derive(Clone, Copy)]
pub(crate) enum PollerWake {
    Generation,
    Drained,
    None,
}

struct DynNode {
    catch: (BindId, ExprId),
    kind: HandlerKind,
    /// The innermost seq machine's handler above this one.
    machine: Option<ErrorHandler>,
    /// The innermost `Try` or `Machine` handler above this one.
    counter: Option<ErrorHandler>,
    /// One past the cycle of the last `abort(..)`; zero before any.
    aborted: AtomicU64,
    /// Raises to this handler.
    raised: AtomicU64,
    /// `abort(..)`s of this (seq machine's) handler.
    aborts: AtomicU64,
    /// Raised to descendant handlers and not yet processed by them.
    nested: AtomicU64,
    /// The boundaries of the nodes that poll this handler's state, which a
    /// raise, a handling or an abort marks (`design/walk_pruning.md`).
    pollers: Mutex<SmallVec<[Poller; 2]>>,
    /// The handler that reads the error was checked: a raise compiled
    /// later must fit the type it was checked at.
    sealed: AtomicBool,
    parent: Option<ErrorHandler>,
}

#[derive(Clone)]
pub(crate) struct ErrorHandler(Arc<DynNode>);

impl ErrorHandler {
    pub(crate) fn id(&self) -> (BindId, ExprId) {
        self.0.catch
    }

    pub(crate) fn same(&self, other: &Self) -> bool {
        Arc::ptr_eq(&self.0, &other.0)
    }

    pub(crate) fn raise(&self, ctx: &mut ExecCtx<'_>) {
        self.0.raised.fetch_add(1, Ordering::Relaxed);
        self.mark_pollers(ctx, PollerWake::Generation);
        let mut counter = self.0.counter.as_ref();
        while let Some(handler) = counter {
            handler.0.nested.fetch_add(1, Ordering::Relaxed);
            handler.mark_pollers(ctx, PollerWake::None);
            counter = handler.0.counter.as_ref();
        }
    }

    pub(crate) fn handled(&self, ctx: &mut ExecCtx<'_>) {
        let mut counter = self.0.counter.as_ref();
        while let Some(handler) = counter {
            let pending = handler.0.nested.fetch_sub(1, Ordering::Relaxed);
            debug_assert!(pending > 0, "unraised nested error");
            let wake = if pending == 1 { PollerWake::Drained } else { PollerWake::None };
            handler.mark_pollers(ctx, wake);
            counter = handler.0.counter.as_ref();
        }
    }

    /// A seq's `abort(..)` fired: the run fails with no error in flight.
    pub(crate) fn abort(&self, ctx: &mut ExecCtx<'_>) {
        let cycle = ctx.rt.cycle();
        self.0.aborts.fetch_add(1, Ordering::Relaxed);
        self.0.aborted.store(cycle.wrapping_add(1), Ordering::Relaxed);
        self.mark_pollers(ctx, PollerWake::Generation);
    }

    /// A node inside `boundary` polls this handler's state.
    pub(crate) fn poll_from(&self, boundary: &Option<prune::BoundaryRef>) {
        if let Some(b) = boundary {
            self.0.pollers.lock().push(Poller {
                root: self.0.catch.1,
                boundary: b.clone(),
                state: None,
                read: None,
            })
        }
    }

    /// Undo one [`Self::poll_from`].
    pub(crate) fn unpoll(&self, boundary: &Option<prune::BoundaryRef>) {
        if let Some(b) = boundary {
            let mut pollers = self.0.pollers.lock();
            if let Some(i) =
                pollers.iter().position(|p| p.state.is_none() && p.boundary == *b)
            {
                pollers.swap_remove(i);
            }
        }
    }

    /// A node inside `boundary` polls this handler and the machine
    /// covering it.
    pub(crate) fn polled_by(&self, boundary: &Option<prune::BoundaryRef>) {
        self.poll_from(boundary);
        if let Some(m) = self.machine().filter(|m| !m.same(self)) {
            m.poll_from(boundary)
        }
    }

    /// Undo one [`Self::polled_by`].
    pub(crate) fn unpolled_by(&self, boundary: &Option<prune::BoundaryRef>) {
        self.unpoll(boundary);
        if let Some(m) = self.machine().filter(|m| !m.same(self)) {
            m.unpoll(boundary)
        }
    }

    fn poll_guard_on(
        &self,
        root: ExprId,
        boundary: &Option<prune::BoundaryRef>,
        state: &Arc<AtomicU8>,
        read: Option<&prune::ReadStamp>,
    ) {
        if let Some(b) = boundary {
            self.0.pollers.lock().push(Poller {
                root,
                boundary: b.clone(),
                state: Some(state.clone()),
                read: read.cloned(),
            })
        }
    }

    fn unpoll_guard_on(
        &self,
        boundary: &Option<prune::BoundaryRef>,
        state: &Arc<AtomicU8>,
    ) {
        if boundary.is_some() {
            let mut pollers = self.0.pollers.lock();
            if let Some(i) = pollers
                .iter()
                .position(|p| p.state.as_ref().is_some_and(|s| Arc::ptr_eq(s, state)))
            {
                pollers.swap_remove(i);
            }
        }
    }

    /// A `SeqGuard` at `root` inside `boundary` with live `state` and read
    /// stamp `read` polls this handler and the machine covering it.
    pub(crate) fn polled_by_guard_at(
        &self,
        root: ExprId,
        boundary: &Option<prune::BoundaryRef>,
        state: &Arc<AtomicU8>,
        read: Option<&prune::ReadStamp>,
    ) {
        self.poll_guard_on(root, boundary, state, read);
        if let Some(m) = self.machine().filter(|m| !m.same(self)) {
            m.poll_guard_on(root, boundary, state, read)
        }
    }

    /// Undo one [`Self::polled_by_guard_at`].
    pub(crate) fn unpolled_by_guard(
        &self,
        boundary: &Option<prune::BoundaryRef>,
        state: &Arc<AtomicU8>,
    ) {
        self.unpoll_guard_on(boundary, state);
        if let Some(m) = self.machine().filter(|m| !m.same(self)) {
            m.unpoll_guard_on(boundary, state)
        }
    }

    // CR claude for claude: [perf/low] Every raise under a seq visits every catch the
    // seq's step runs. `polled_by` puts each nested `Catch` in its covering machine's
    // `pollers`, and `raise` and `handled` both call this on the machine, which clones
    // the whole list and visits each entry. A step that maps N elements through a
    // function with a `catch` of its own does about 2N^2 visits when they all fail: 21
    // s for 32000 elements in a debug build, against 6.6 s for the same map outside a
    // seq and 7 s in the seq when 1 in 100 fails. It is small below a few thousand
    // failures. The visits do nothing: a user `catch` (`action: None`) uses no state of
    // the machine in `Catch::update`; only a `try`'s handler reads the machine's
    // `aborted_in` and `abort_stamp`, and the program text fixes how many of those a
    // machine has. Register a user catch with its own handler alone (`poll_from`, and
    // `unpoll` in `delete`; both `Catch::compile` and `image_decode` register), and
    // keep `polled_by` for a `try`. The machine's list then holds only its own catch,
    // its `SeqGuard`s and its `try`s. probe:
    // design/review-2026-12-26/repro/x-prune-raise-marks-every-catch.py (x-prune-01)
    pub(crate) fn mark_pollers(&self, ctx: &mut ExecCtx<'_>, wake: PollerWake) {
        let cycle = ctx.rt.cycle();
        let pollers: SmallVec<[Poller; 2]> = self.0.pollers.lock().clone();
        for p in pollers {
            let passed = ctx.event.root != Some(p.root)
                || p.read.as_ref().is_some_and(|r| r.read_in(cycle))
                || p.boundary
                    .innermost_visited(cycle)
                    .is_some_and(|x| !x.holds(ctx.boundary.as_ref()));
            if !passed {
                p.boundary.mark(cycle);
            } else if let Some(state) = &p.state {
                let s = state.load(Ordering::Relaxed);
                let needs_wake = match wake {
                    PollerWake::Generation => s >= PollerState::Running as u8,
                    PollerWake::Drained => s == PollerState::Owed as u8,
                    PollerWake::None => false,
                };
                if needs_wake {
                    ctx.rt.late_poller(p.root, p.boundary);
                }
            }
        }
    }

    /// Whether an `abort(..)` fired in `cycle`: a step entered in that
    /// cycle is entered into a failed run.
    pub(crate) fn aborted_in(&self, cycle: u64) -> bool {
        self.0.aborted.load(Ordering::Relaxed) == cycle.wrapping_add(1)
    }

    /// Changes at every `abort(..)`: a run that began under one stamp
    /// and sees another was aborted.
    pub(crate) fn abort_stamp(&self) -> u64 {
        self.0.aborted.load(Ordering::Relaxed)
    }

    /// Changes at every raise and every `abort(..)`: a run that began
    /// under one generation and sees another failed.
    pub(crate) fn generation(&self) -> u64 {
        self.raised().wrapping_add(self.0.aborts.load(Ordering::Relaxed))
    }

    /// The raises to this handler.
    pub(crate) fn raised(&self) -> u64 {
        self.0.raised.load(Ordering::Relaxed)
    }

    pub(crate) fn kind(&self) -> HandlerKind {
        self.0.kind
    }

    /// The handler of the innermost seq machine covering this one,
    /// itself included.
    pub(crate) fn machine(&self) -> Option<ErrorHandler> {
        match self.0.kind {
            HandlerKind::Machine => Some(self.clone()),
            HandlerKind::Catch | HandlerKind::Try => self.0.machine.clone(),
        }
    }

    /// The handler's allocation address: equal for every scope under
    /// one catch.
    pub(crate) fn identity(&self) -> usize {
        Arc::as_ptr(&self.0) as *const () as usize
    }

    pub(crate) fn parent(&self) -> DynScope {
        DynScope::from_parts(self.0.parent.clone(), None, None, None)
    }

    pub(crate) fn parent_handler(&self) -> Option<ErrorHandler> {
        self.0.parent.clone()
    }

    pub(crate) fn seal(&self) {
        self.0.sealed.store(true, Ordering::Relaxed)
    }

    pub(crate) fn sealed(&self) -> bool {
        self.0.sealed.load(Ordering::Relaxed)
    }

    pub(crate) fn has_nested_errors(&self) -> bool {
        self.0.nested.load(Ordering::Relaxed) != 0
    }
}

impl Debug for ErrorHandler {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        self.id().fmt(f)
    }
}

impl DynScope {
    pub fn root() -> Self {
        Self { handler: None, on: None, on_call: None, on_def_pulse: None }
    }

    pub(crate) fn from_parts(
        handler: Option<ErrorHandler>,
        on: Option<OnScope>,
        on_call: Option<BindId>,
        on_def_pulse: Option<BindId>,
    ) -> Self {
        Self { handler, on, on_call, on_def_pulse }
    }

    pub fn with_catch(&self, catch: (BindId, ExprId), kind: HandlerKind) -> Self {
        let parent = self.handler.as_ref();
        Self {
            handler: Some(ErrorHandler(Arc::new(DynNode {
                catch,
                kind,
                machine: parent.and_then(ErrorHandler::machine),
                counter: parent.and_then(|p| match p.0.kind {
                    HandlerKind::Catch => p.0.counter.clone(),
                    HandlerKind::Try | HandlerKind::Machine => Some(p.clone()),
                }),
                aborted: AtomicU64::new(0),
                raised: AtomicU64::new(0),
                aborts: AtomicU64::new(0),
                nested: AtomicU64::new(0),
                pollers: Mutex::new(SmallVec::new()),
                sealed: AtomicBool::new(false),
                parent: self.handler.clone(),
            }))),
            on: self.on.clone(),
            on_call: self.on_call,
            on_def_pulse: self.on_def_pulse,
        }
    }

    pub(crate) fn with_on(&self) -> Self {
        Self {
            handler: self.handler.clone(),
            on: Some(OnScope::new(self.on.clone(), self.on_call, self.on_def_pulse)),
            on_call: None,
            on_def_pulse: None,
        }
    }

    pub(crate) fn outside_on(&self) -> Self {
        let (on, on_call, on_def_pulse) = match &self.on {
            Some(cur) => (cur.parent(), cur.outer_call(), cur.outer_def_pulse()),
            None => (None, self.on_call, self.on_def_pulse),
        };
        Self::from_parts(self.handler.clone(), on, on_call, on_def_pulse)
    }

    pub(crate) fn without_on(&self) -> Self {
        Self::from_parts(self.handler.clone(), None, None, None)
    }

    pub(crate) fn with_on_call(&self, on_call: Option<BindId>) -> Self {
        Self {
            handler: self.handler.clone(),
            on: self.on.clone(),
            on_call,
            on_def_pulse: self.on_def_pulse,
        }
    }

    pub(crate) fn with_on_def_pulse(&self, on_def_pulse: Option<BindId>) -> Self {
        Self {
            handler: self.handler.clone(),
            on: self.on.clone(),
            on_call: self.on_call,
            on_def_pulse,
        }
    }

    /// The innermost visible handler, if any.
    pub fn catch(&self) -> Option<(BindId, ExprId)> {
        self.handler.as_ref().map(ErrorHandler::id)
    }

    pub(crate) fn handler(&self) -> Option<ErrorHandler> {
        self.handler.clone()
    }

    pub(crate) fn on_scope(&self) -> Option<&OnScope> {
        self.on.as_ref()
    }

    /// Whether `target` is on this scope's chain of active `on` blocks.
    pub(crate) fn has_on_scope(&self, target: &OnScope) -> bool {
        let mut cur = self.on.as_ref();
        while let Some(on) = cur {
            if on.same(target) {
                return true;
            }
            cur = on.0.parent.as_ref();
        }
        false
    }

    /// The pulse of the innermost `on` block around this point.
    pub(crate) fn on_pulse(&self) -> Option<BindId> {
        self.on.as_ref().and_then(OnScope::clock)
    }

    pub(crate) fn on_call(&self) -> Option<BindId> {
        self.on_call
    }

    pub(crate) fn on_def_pulse(&self) -> Option<BindId> {
        self.on_def_pulse
    }

    /// The number of handlers visible from here.
    pub fn depth(&self) -> usize {
        let mut n = 0;
        let mut cur = self.handler.as_ref();
        while let Some(node) = cur {
            n += 1;
            cur = node.0.parent.as_ref();
        }
        n
    }
}

impl std::fmt::Debug for DynScope {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "DynScope(depth: {}, catch: {:?})", self.depth(), self.catch())
    }
}

/// The chain can be as deep as a recursion, so the drop drains `machine`,
/// `counter`, and `parent` iteratively instead of recursing through `Arc`
/// drops.
impl Drop for DynNode {
    fn drop(&mut self) {
        let mut work: LPooled<Vec<ErrorHandler>> = LPooled::take();
        let push = |work: &mut Vec<ErrorHandler>, node: &mut DynNode| {
            if let Some(m) = node.machine.take() {
                work.push(m);
            }
            if let Some(c) = node.counter.take() {
                work.push(c);
            }
            if let Some(p) = node.parent.take() {
                work.push(p);
            }
        };
        push(&mut work, self);
        while let Some(handler) = work.pop() {
            if let Ok(mut node) = Arc::try_unwrap(handler.0) {
                push(&mut work, &mut node);
            }
        }
    }
}
