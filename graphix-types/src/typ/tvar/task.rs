#[cfg(test)]
use super::CHAIN_STEPS;
use super::{
    CellFact, Level, TCell, TVar,
    decl::{DECLARED, Declared},
};
use crate::{
    gc::{GcRwLock, GcRwLockReadGuard, GcRwLockWriteGuard, Trace},
    stack::ensure_sufficient,
    typ::{
        Type, node_addr,
        setops::{strictly_identical, union_identical},
    },
};
use ahash::{AHashMap, AHashSet};
use poolshark::local::LPooled;
use smallvec::SmallVec;
use std::{
    cell::RefCell,
    mem,
    ops::{Deref, DerefMut},
    sync::atomic::{self, AtomicU8, AtomicU64, AtomicUsize},
};

thread_local! {
    pub(super) static LEVEL: std::cell::Cell<Level> = const { std::cell::Cell::new(Level::GENERIC) };
    pub(super) static TASK: std::cell::Cell<TaskId> = const { std::cell::Cell::new(TaskId::OUTSIDE) };
    /// The compile task whose foreign writes this thread records
    /// ([`OwnWrites`]).
    static OWN_WRITES: RefCell<Option<Record>> = const { RefCell::new(None) };
    static CELL_WRITES: std::cell::Cell<u64> = const { std::cell::Cell::new(0) };
}

/// How many writes this thread has made to cells and to vars' links: a
/// verdict this thread read from cells stands while the count does (a
/// compile task on another thread writes only cells it owns).
#[inline]
pub(in crate::typ) fn cell_writes() -> u64 {
    CELL_WRITES.with(|n| n.get())
}

#[inline]
pub(super) fn count_write() -> u64 {
    CELL_WRITES.with(|n| {
        n.set(n.get() + 1);
        n.get()
    })
}

// Low 3 bits are 0b111: disjoint from aligned pointers (0b000) and
// `node_addr` tags (0..=4), so cell ids never collide in mixed `AddrSet`s
// and never suffer ABA reuse after a cell is freed.
static CELL_IDS: AtomicUsize = AtomicUsize::new(7);

#[inline]
pub(crate) fn next_cell_id() -> usize {
    CELL_IDS.fetch_add(8, atomic::Ordering::Relaxed)
}

const STATE_BOUND: u8 = 1 << 0;
const STATE_RIGID: u8 = 1 << 1;
const STATE_CLOSED: u8 = 1 << 2;
const STATE_SETTLED: u8 = 1 << 3;
const STATE_DEMANDED: u8 = 1 << 4;
const STATE_BOTTOM_FED: u8 = 1 << 5;
const STATE_LEVEL_GENERIC: u8 = 1 << 6;
const STATE_LEVEL_TOP: u8 = 1 << 7;

#[inline]
fn encode_state(c: &TCell) -> u8 {
    let mut s = 0u8;
    if c.binding.is_some() {
        s |= STATE_BOUND;
    }
    if c.rigid_gates > 0 {
        s |= STATE_RIGID;
    }
    if c.facts.contains(CellFact::Closed) {
        s |= STATE_CLOSED;
    }
    if c.facts.contains(CellFact::Settled) {
        s |= STATE_SETTLED;
    }
    if c.facts.contains(CellFact::Demanded) {
        s |= STATE_DEMANDED;
    }
    if c.facts.contains(CellFact::BottomFed) {
        s |= STATE_BOTTOM_FED;
    }
    match c.level {
        Level::Generic => s |= STATE_LEVEL_GENERIC,
        Level::Top => s |= STATE_LEVEL_TOP,
        Level::Def { .. } | Level::Written => (),
    }
    s
}

/// A cell's lock: each write counts toward [`cell_writes`] and takes the
/// cell's [`Place`], whatever it changes. Lock-free mirrors (`task`,
/// `ground`, `state`) answer common queries without acquiring the rwlock.
#[derive(Debug, Trace)]
#[trace(cyclic)]
pub struct CellLock {
    id: usize,
    #[trace(ignore)]
    task: TaskId,
    #[trace(ignore)]
    ground: AtomicU64,
    #[trace(ignore)]
    state: AtomicU8,
    pub(super) lock: GcRwLock<TCell>,
}

impl Default for CellLock {
    fn default() -> Self {
        Self::new(TCell::default())
    }
}

pub(crate) struct CellWriteGuard<'a> {
    lock: &'a CellLock,
    guard: GcRwLockWriteGuard<'a, TCell>,
}

impl Drop for CellWriteGuard<'_> {
    #[inline]
    fn drop(&mut self) {
        // Runs before `self.guard` drops and releases the write lock.
        self.lock.sync_state(&self.guard);
    }
}

impl Deref for CellWriteGuard<'_> {
    type Target = TCell;

    #[inline]
    fn deref(&self) -> &TCell {
        &self.guard
    }
}

impl DerefMut for CellWriteGuard<'_> {
    #[inline]
    fn deref_mut(&mut self) -> &mut TCell {
        &mut self.guard
    }
}

impl CellLock {
    pub(crate) fn new(cell: TCell) -> Self {
        let task = cell.task;
        let ground = if cell.binding.is_some() { cell.ground } else { 0 };
        let state = encode_state(&cell);
        Self {
            id: next_cell_id(),
            task,
            ground: AtomicU64::new(ground),
            state: AtomicU8::new(state),
            lock: GcRwLock::new(cell),
        }
    }

    #[inline]
    fn sync_state(&self, c: &TCell) {
        self.state.store(encode_state(c), atomic::Ordering::Release);
        self.ground.store(
            if c.binding.is_some() { c.ground } else { 0 },
            atomic::Ordering::Release,
        );
    }

    #[inline]
    pub(super) fn set_ground(&self, epoch: u64) {
        self.ground.store(epoch, atomic::Ordering::Release);
    }

    #[inline]
    pub(super) fn ground_at(&self, epoch: u64) -> bool {
        self.ground.load(atomic::Ordering::Acquire) == epoch
    }

    #[inline]
    pub(super) fn is_bound(&self) -> bool {
        (self.state.load(atomic::Ordering::Acquire) & STATE_BOUND) != 0
    }

    #[inline]
    pub(super) fn is_open(&self) -> bool {
        (self.state.load(atomic::Ordering::Acquire) & (STATE_BOUND | STATE_RIGID)) == 0
    }

    #[inline]
    pub(super) fn is_rigid_cell(&self) -> bool {
        (self.state.load(atomic::Ordering::Acquire) & STATE_RIGID) != 0
    }

    #[inline]
    pub(super) fn is_closed(&self) -> bool {
        (self.state.load(atomic::Ordering::Acquire) & (STATE_CLOSED | STATE_SETTLED)) != 0
    }

    #[inline]
    pub(super) fn is_settled(&self) -> bool {
        (self.state.load(atomic::Ordering::Acquire) & STATE_SETTLED) != 0
    }

    #[inline]
    pub(super) fn is_demanded(&self) -> bool {
        (self.state.load(atomic::Ordering::Acquire) & STATE_DEMANDED) != 0
    }

    #[inline]
    pub(super) fn bottom_fed(&self) -> bool {
        (self.state.load(atomic::Ordering::Acquire) & STATE_BOTTOM_FED) != 0
    }

    #[inline]
    pub(super) fn earlier_task(&self) -> bool {
        self.task < TASK.get()
    }

    #[inline]
    pub(super) fn level(&self) -> Level {
        let s = self.state.load(atomic::Ordering::Acquire);
        if (s & STATE_LEVEL_GENERIC) != 0 {
            Level::Generic
        } else if (s & STATE_LEVEL_TOP) != 0 {
            Level::Top
        } else {
            self.lock.read().level
        }
    }

    #[inline]
    pub(crate) fn read(&self) -> GcRwLockReadGuard<'_, TCell> {
        self.lock.read()
    }

    #[inline]
    pub(crate) fn write(&self) -> CellWriteGuard<'_> {
        let writes = count_write();
        let mut cell = self.lock.write();
        cell.written = writes;
        if let Some(place) = cell.place.take() {
            place.by.wrote(place.n)
        }
        CellWriteGuard { lock: self, guard: cell }
    }

    #[inline]
    pub(crate) fn addr(&self) -> usize {
        self.id
    }
}

/// A concurrent compile task: one started later is greater.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
#[doc(hidden)]
pub struct TaskId(u64);

impl TaskId {
    /// Outside every task.
    pub const OUTSIDE: Self = Self(0);
}

impl std::fmt::Display for TaskId {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "{}", self.0)
    }
}

static TASKS: std::sync::atomic::AtomicU64 = std::sync::atomic::AtomicU64::new(1);

/// A fresh concurrent compile task's id.
#[doc(hidden)]
pub fn new_task() -> TaskId {
    TaskId(TASKS.fetch_add(1, std::sync::atomic::Ordering::Relaxed))
}

/// Cells created while this lives belong to compile task `id`; dropping
/// it restores the enclosing task.
#[must_use]
#[doc(hidden)]
pub struct InTask(TaskId);

impl InTask {
    #[doc(hidden)]
    pub fn enter(id: TaskId) -> Self {
        Self(TASK.replace(id))
    }
}

/// The compile task this thread runs.
#[doc(hidden)]
pub fn current_task() -> TaskId {
    TASK.get()
}

impl Drop for InTask {
    fn drop(&mut self) {
        TASK.set(self.0)
    }
}

/// A compile's context on its thread: the task its cells belong to and
/// the level they take. A job on a shared pool runs under its spawner's
/// ([`Self::enter`]), never under the thread's: a worker blocked in a
/// join runs jobs stolen from any compile of its runtime, and a job that
/// ran under the waiting task's context would create cells as that
/// task's and have its decisions recorded as that task's foreign writes.
#[derive(Debug, Clone)]
#[doc(hidden)]
pub struct TaskContext {
    task: TaskId,
    level: Level,
    abstracts: Option<crate::env::EphemeralKeep>,
}

impl TaskContext {
    /// The context this thread runs.
    #[doc(hidden)]
    pub fn current() -> Self {
        Self {
            task: TASK.get(),
            level: LEVEL.get(),
            abstracts: crate::env::current_abstracts_slot(),
        }
    }

    /// This context as compile task `task`'s.
    #[doc(hidden)]
    pub fn with_task(self, task: TaskId) -> Self {
        Self { task, ..self }
    }

    /// Run as this context until the guard drops. The thread's record of
    /// foreign writes ([`OwnWrites`]) and the variables of the definitions
    /// it checks ([`Declared`]) are its waiting task's and are set aside
    /// meanwhile: a task's record is kept on the thread it runs whole on.
    #[doc(hidden)]
    pub fn enter(self) -> InContext {
        InContext {
            task: TASK.replace(self.task),
            level: LEVEL.replace(self.level),
            own: OWN_WRITES.take(),
            declared: DECLARED.take(),
            _abstracts: crate::env::InAbstracts::enter_opt(self.abstracts),
        }
    }
}

/// The context a thread ran before [`TaskContext::enter`], restored when
/// this drops.
#[must_use]
#[doc(hidden)]
pub struct InContext {
    task: TaskId,
    level: Level,
    own: Option<Record>,
    declared: Declared,
    _abstracts: crate::env::InAbstracts,
}

impl Drop for InContext {
    fn drop(&mut self) {
        TASK.set(self.task);
        LEVEL.set(self.level);
        OWN_WRITES.set(self.own.take());
        DECLARED.set(mem::take(&mut self.declared));
    }
}

/// Whether an earlier compile task created `cell`: what such a task left
/// open, it decided open, and no settle of this one binds it.
pub(in crate::typ) fn earlier_task(cell: &TCell) -> bool {
    cell.task < TASK.get()
}

/// A change to `cell` by the running compile task. A task changes only
/// cells it or a later task created: what an earlier one created (the
/// enclosing body's, a sibling's) the check settled, and a concurrent
/// sibling may be reading it.
pub(in crate::typ) fn written(cell: &CellWriteGuard<'_>) {
    written_of(cell.task, "cell", Some(cell.lock.id))
}

/// A rigid gate opened or closed on `cell` by the running task, reported
/// as [`written`] is, except by a top-level input's own check: inputs run
/// one at a time, so its hold of an earlier input's cell for one
/// comparison is seen by no other task.
pub(super) fn gated(cell: &CellWriteGuard<'_>) {
    if !in_input() {
        written(cell)
    }
}

/// A decision about a type (a binding, a conjunct, a merge, a mark) by
/// the running compile task, reported as [`written`] is. Under
/// [`OwnWrites`] a decision about what an earlier task created is
/// recorded and not made: every module of a run that would make it is
/// refused, whatever order they ran in, and none sees another's.
pub(in crate::typ) fn decided(cell: &CellWriteGuard<'_>) -> bool {
    decided_of(cell.task, "cell", Some(cell.lock.id), || None)
}

/// Whether `u` is a union that holds `t` as one of its members.
pub(super) fn union_member(u: &Type, t: &Type) -> bool {
    matches!(u, Type::Set(s) if s.iter().any(|m| union_identical(m, t)))
}

/// [`decided`], where the decision would make the cell `would`.
pub(in crate::typ) fn decided_as(cell: &CellWriteGuard<'_>, would: &Type) -> bool {
    decided_of(cell.task, "cell", Some(cell.lock.id), || Some(would.clone()))
}

/// [`decided`] for a frozen template cell that carries no mutable lock.
pub(in crate::typ) fn decided_frozen(
    owner: TaskId,
    cell_id: usize,
    would: Option<&Type>,
) -> bool {
    decided_of(owner, "cell", Some(cell_id), || would.cloned())
}

fn decided_of(
    owner: TaskId,
    what: &str,
    cell: Option<usize>,
    would: impl FnOnce() -> Option<Type>,
) -> bool {
    if owner >= TASK.get() {
        return true;
    }
    foreign_write(owner, what, cell, would);
    !OWN_WRITES.with_borrow(|r| r.as_ref().is_some_and(|r| r.task == TASK.get()))
}

fn written_of(owner: TaskId, what: &str, cell: Option<usize>) {
    if owner < TASK.get() {
        foreign_write(owner, what, cell, || None)
    }
}

/// The most cells a refusal names.
const MAX_FOREIGN: usize = 16;

/// A compile task's record of its writes outside itself ([`OwnWrites`]).
struct Record {
    task: TaskId,
    /// The task is a top-level input's ([`OwnWrites::enter_input`]).
    input: bool,
    /// The statement of the task's body being checked ([`AtStatement`]).
    statement: Option<usize>,
    /// The cells it wrote outside itself, in the order it first wrote
    /// them, or the one write that was no cell's.
    foreign: SmallVec<[ForeignWrite; 4]>,
}

/// While this lives, record whether the running compile task changes a
/// cell or var an earlier task created. A task runs whole on one
/// thread, and a task run while it waits keeps its own record.
#[must_use]
#[doc(hidden)]
pub struct OwnWrites(Option<Record>);

impl OwnWrites {
    #[doc(hidden)]
    pub fn enter(task: TaskId) -> Self {
        Self(OWN_WRITES.replace(Some(Record {
            task,
            input: false,
            statement: None,
            foreign: SmallVec::new(),
        })))
    }

    /// [`Self::enter`] for a top-level input's task (a REPL input, a
    /// script, a dynamic load): see [`in_input`].
    #[doc(hidden)]
    pub fn enter_input(task: TaskId) -> Self {
        Self(OWN_WRITES.replace(Some(Record {
            task,
            input: true,
            statement: None,
            foreign: SmallVec::new(),
        })))
    }

    /// The first write the task made outside itself.
    #[doc(hidden)]
    pub fn foreign(&self) -> Option<ForeignWrite> {
        OWN_WRITES.with_borrow(|r| r.as_ref().and_then(|r| r.foreign.first().cloned()))
    }

    /// The cells the task wrote outside itself, at most [`MAX_FOREIGN`],
    /// in the order it first wrote them.
    #[doc(hidden)]
    pub fn foreigns(&self) -> SmallVec<[ForeignWrite; 4]> {
        OWN_WRITES
            .with_borrow(|r| r.as_ref().map(|r| r.foreign.clone()).unwrap_or_default())
    }
}

/// Whether the running task is a top-level input's own check. There what
/// an earlier input left open, a function type's own quantifier included,
/// is one type, compared as itself and never as a fresh copy, so a
/// decision about it is recorded and not made.
pub(in crate::typ) fn in_input() -> bool {
    OWN_WRITES
        .with_borrow(|r| r.as_ref().is_some_and(|r| r.input && r.task == TASK.get()))
}

/// A compile task's write to what an earlier task created: the cell, when
/// it was one.
#[derive(Clone)]
#[doc(hidden)]
pub struct ForeignWrite {
    cell: Option<usize>,
    /// What the write would have made the cell, where the write said.
    would: Option<Type>,
    statement: Option<usize>,
}

/// While this lives, the running task's writes outside itself are those
/// of the statement `at` of its body. A statement inside that one (a
/// block's) leaves it standing.
#[must_use]
#[doc(hidden)]
pub struct AtStatement(bool);

impl AtStatement {
    #[doc(hidden)]
    pub fn enter(at: usize) -> Self {
        Self(OWN_WRITES.with_borrow_mut(|r| {
            match r.as_mut().filter(|r| r.task == TASK.get() && r.statement.is_none()) {
                Some(r) => {
                    r.statement = Some(at);
                    true
                }
                None => false,
            }
        }))
    }
}

impl Drop for AtStatement {
    fn drop(&mut self) {
        if self.0 {
            OWN_WRITES.with_borrow_mut(|r| {
                if let Some(r) = r.as_mut() {
                    r.statement = None
                }
            })
        }
    }
}

impl ForeignWrite {
    /// The statement of the task's body whose check made the write.
    #[doc(hidden)]
    pub fn statement(&self) -> Option<usize> {
        self.statement
    }

    /// Whether `t` reaches the cell written.
    #[doc(hidden)]
    pub fn held_by(&self, t: &Type) -> bool {
        self.cell.is_some_and(|c| t.reaches_cell(c))
    }

    /// `t` with the cell written made what the write would have made it:
    /// the type to declare for a binding holding it. `None` where the
    /// write did not say, or what it would have made is itself open.
    #[doc(hidden)]
    pub fn declared(&self, t: &Type) -> Option<Type> {
        let (cell, would) = (self.cell?, self.would.as_ref()?);
        let would = would.deref_cloned()?;
        t.with_cell_as(cell, &would)
    }
}

impl Drop for OwnWrites {
    fn drop(&mut self) {
        OWN_WRITES.set(self.0.take());
    }
}

#[cold]
fn foreign_write(
    owner: TaskId,
    what: &str,
    cell: Option<usize>,
    would: impl FnOnce() -> Option<Type>,
) {
    OWN_WRITES.with_borrow_mut(|r| {
        let Some(r) = r.as_mut().filter(|r| r.task == TASK.get()) else {
            return;
        };
        match r.foreign.iter_mut().find(|f| cell.is_some() && f.cell == cell) {
            Some(f) => {
                if f.would.is_none() {
                    f.would = would()
                }
            }
            None => {
                if r.foreign.len() == 1 && r.foreign[0].cell.is_none() && cell.is_some() {
                    r.foreign.clear()
                }
                if r.foreign.len() < MAX_FOREIGN
                    && (cell.is_some() || r.foreign.is_empty())
                {
                    let statement = r.statement;
                    r.foreign.push(ForeignWrite { cell, would: would(), statement })
                }
            }
        }
    });
    if crate::dbgenv::graphix_task_audit() {
        eprintln!(
            "FOREIGN-WRITE by task {} to a {what} of task {owner}\n{}",
            TASK.get(),
            std::backtrace::Backtrace::force_capture()
        );
    }
}

/// The level a cell created now takes.
#[doc(hidden)]
pub fn current_level() -> Level {
    LEVEL.get()
}

/// Cells created while this lives take `level`; dropping it restores
/// the enclosing level.
#[must_use]
#[doc(hidden)]
pub struct AtLevel(Level);

impl AtLevel {
    #[doc(hidden)]
    pub fn enter(level: Level) -> Self {
        Self(LEVEL.replace(level))
    }
}

impl Drop for AtLevel {
    fn drop(&mut self) {
        LEVEL.set(self.0)
    }
}

/// Where each forwarding cell's chain of links ends, by cell address: the
/// address of [`TVar::open_cell`]'s answer, kept for chains longer than
/// [`ChainEnds::SHORT`]. Valid while no binding the chains pass changes,
/// so one copy's walk at most.
#[derive(Default)]
pub(in crate::typ) struct ChainEnds(Option<LPooled<AHashMap<usize, Option<usize>>>>);

impl ChainEnds {
    pub(in crate::typ) const SHORT: usize = 8;

    /// The address of `tv.open_cell()`.
    pub(super) fn open_cell(&mut self, tv: &TVar) -> Option<usize> {
        let mut at = tv.clone();
        let mut walked = 0;
        let end = loop {
            let addr = at.cell_addr();
            if let Some(end) = self.0.as_ref().and_then(|m| m.get(&addr)) {
                break *end;
            }
            walked += 1;
            #[cfg(test)]
            CHAIN_STEPS.with(|n| n.set(n.get() + 1));
            let next = at.peek(|c| match &c.binding {
                None => Ok(None),
                Some(Type::TVar(next)) => Ok(Some(next.clone())),
                Some(_) => Err(()),
            });
            at = match next {
                Ok(None) => break Some(addr),
                Ok(Some(next)) => next,
                Err(()) => break None,
            };
        };
        if walked > Self::SHORT {
            let memo = self.0.get_or_insert_with(LPooled::take);
            let mut at = tv.clone();
            for _ in 0..walked {
                memo.insert(at.cell_addr(), end);
                let next = at.peek(|c| match &c.binding {
                    Some(Type::TVar(next)) => Some(next.clone()),
                    _ => None,
                });
                match next {
                    Some(next) => at = next,
                    None => break,
                }
            }
        }
        end
    }
}

/// Where each chain of forwarding links longer than [`ChainEnds::SHORT`]
/// ends, by the address of its first cell, for walks one owner makes while
/// this thread writes no cell: forgotten at the next.
#[derive(Default)]
pub struct StandingEnds {
    at: u64,
    ends: Option<LPooled<AHashMap<usize, Option<usize>>>>,
}

impl StandingEnds {
    /// The address of `tv.open_cell()`.
    pub(in crate::typ) fn open_cell(&mut self, tv: &TVar) -> Option<usize> {
        let writes = cell_writes();
        if self.at != writes {
            if let Some(ends) = &mut self.ends {
                ends.clear()
            }
            self.at = writes;
        }
        let addr = tv.cell_addr();
        if !tv.is_bound() {
            #[cfg(test)]
            CHAIN_STEPS.with(|n| n.set(n.get() + 1));
            return Some(addr);
        }
        if let Some(&end) = self.ends.as_ref().and_then(|e| e.get(&addr)) {
            return end;
        }
        let mut walked = 1usize;
        #[cfg(test)]
        CHAIN_STEPS.with(|n| n.set(n.get() + 1));
        let first = tv.peek(|c| match &c.binding {
            None => Ok(Some(addr)),
            Some(Type::TVar(next)) => Err(next.clone()),
            Some(_) => Ok(None),
        });
        let mut cur = match first {
            Ok(end) => return end,
            Err(next) => next,
        };
        let end = loop {
            walked += 1;
            #[cfg(test)]
            CHAIN_STEPS.with(|n| n.set(n.get() + 1));
            let cur_addr = cur.cell_addr();
            if !cur.is_bound() {
                break Some(cur_addr);
            }
            let step = cur.peek(|c| match &c.binding {
                None => Ok(Some(cur_addr)),
                Some(Type::TVar(next)) => Err(next.clone()),
                Some(_) => Ok(None),
            });
            match step {
                Ok(end) => break end,
                Err(next) => cur = next,
            }
        };
        if walked > ChainEnds::SHORT {
            self.ends.get_or_insert_with(LPooled::take).insert(addr, end);
        }
        end
    }
}

/// A copy's walk state beside its images: where forwarding chains end.
pub(in crate::typ) trait Forwards {
    fn ends(&mut self) -> &mut ChainEnds;

    /// The composites a copy's bindings have lowered ([`lower_in`]).
    fn lowered(&mut self) -> &mut Lowered;

    /// Enter (`true`) or leave the copy of a cell's binding, the one part
    /// of a copy whose composites many cells' bindings share.
    fn in_binding(&mut self, _entered: bool) {}
}

/// The composites of a type already lowered ([`lower_in`]), each with the
/// depth it was lowered to.
pub(in crate::typ) type Lowered = LPooled<AHashSet<(usize, u32)>>;

/// What a walk rebuilds once, by address: each shared composite and each
/// bound cell's binding (a cell's address is another allocation, so the
/// two share the map); and the chain ends of its forwarding cells.
#[derive(Default)]
pub(in crate::typ) struct CopyMemo {
    pub(super) built: LPooled<AHashMap<usize, Option<Type>>>,
    ends: ChainEnds,
    lowered: Option<Lowered>,
}

impl Forwards for CopyMemo {
    fn ends(&mut self) -> &mut ChainEnds {
        &mut self.ends
    }

    fn lowered(&mut self) -> &mut Lowered {
        self.lowered.get_or_insert_with(LPooled::take)
    }
}

/// `rebuild` of `t`, made once per shared composite (`memo.built`).
pub(super) fn once(
    t: &Type,
    memo: &mut CopyMemo,
    rebuild: impl FnOnce(&mut CopyMemo) -> Option<Type>,
) -> Option<Type> {
    let Some(n) = node_addr(t) else { return rebuild(memo) };
    if let Some(r) = memo.built.get(&n) {
        return r.clone();
    }
    let r = rebuild(memo);
    memo.built.insert(n, r.clone());
    r
}

/// Lower every cell `t` reaches to at most `level`: what a cell at
/// `level` is bound to, or constrained by, belongs where the cell does.
/// A scheme's generic cell stays generic (a scheme bound into a cell is
/// still a scheme), and a cell already at or above `level`'s depth
/// reaches nothing deeper.
pub(in crate::typ) fn lower(t: &Type, level: Level) {
    if t.is_tvar_free() || level.is_generic() {
        return;
    }
    lower_in(t, level, &mut LPooled::take())
}

/// [`lower`], skipping the composites `seen` holds lowered to `level`'s
/// depth already: a walk that made them, and cells under them since, stand
/// lowered.
pub(super) fn lower_in(t: &Type, level: Level, seen: &mut Lowered) {
    fn go(t: &Type, level: Level, seen: &mut Lowered) {
        if t.is_tvar_free() {
            return;
        }
        ensure_sufficient(|| match t {
            Type::TVar(tv) if tv.level() != Level::Generic => tv.claim(level),
            Type::TVar(_) => (),
            t if node_addr(t).is_some_and(|n| !seen.insert((n, level.depth()))) => (),
            t => t.for_each_child(&mut |c| go(c, level, seen)),
        })
    }
    if !t.is_tvar_free() && !level.is_generic() {
        go(t, level, seen)
    }
}

/// How a copy of a type treats its cells: `Copy` makes a fresh cell per
/// cell at the source's level; `Generic` copies the generic cells alone, a
/// stored scheme's, and shares every live one.
#[derive(Clone, Copy)]
pub(crate) enum Fresh {
    Copy,
    Generic,
}

/// What a cell's binding must fit: first what the program declared of
/// it (a signature's bound and predicates, what a body needs of a variable
/// its definition writes without declaring), then the upper bounds the
/// check learned it flows to.
#[derive(Debug, Clone, Default, Trace)]
pub(crate) struct Above {
    all: SmallVec<[Type; 1]>,
    declared: u16,
}

impl Above {
    /// What the program wrote of the cell.
    pub(crate) fn declared(&self) -> &[Type] {
        &self.all[..self.declared as usize]
    }

    /// What the check learned the cell flows to.
    pub(crate) fn upper(&self) -> &[Type] {
        &self.all[self.declared as usize..]
    }

    /// Everything the cell's binding must fit, declared first.
    pub(crate) fn all(&self) -> &[Type] {
        &self.all
    }

    pub(crate) fn is_empty(&self) -> bool {
        self.all.is_empty()
    }

    /// Add `c` to what the cell declares unless an identical member is
    /// present. The identity walk can reach this very cell, so this must
    /// not run under a held tvar/cell guard.
    pub(crate) fn add_declared(&mut self, c: Type) {
        if !self.declared().iter().any(|e| strictly_identical(e, &c)) {
            self.push_declared(c)
        }
    }

    pub(crate) fn push_declared(&mut self, c: Type) {
        self.all.insert(self.declared as usize, c);
        self.declared += 1
    }

    pub(crate) fn push_upper(&mut self, c: Type) {
        self.all.push(c)
    }

    /// Take back the latest upper bound, an attempt's.
    pub(crate) fn pop_upper(&mut self) {
        if self.all.len() > self.declared as usize {
            self.all.pop();
        }
    }

    /// Keep only bounds matching `f`, updating the declared prefix count.
    pub(crate) fn retain_all(&mut self, mut f: impl FnMut(&Type) -> bool) {
        let mut i = 0;
        while i < self.all.len() {
            if f(&self.all[i]) {
                i += 1;
            } else {
                self.all.remove(i);
                if i < self.declared as usize {
                    self.declared -= 1;
                }
            }
        }
    }

    /// `declared`, then `upper`, in place of what the cell had.
    pub(crate) fn set(
        &mut self,
        declared: impl IntoIterator<Item = Type>,
        upper: impl IntoIterator<Item = Type>,
    ) {
        self.all.clear();
        self.all.extend(declared);
        self.declared = self.all.len() as u16;
        self.all.extend(upper)
    }
}
