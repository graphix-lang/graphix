//! Heap-owned inference cells ([`CellSlot`]) with scope-based mutable
//! ownership ([`CellScope`]).
//!
//! Every [`CellId`] is an owning `triomphe::Arc<CellSlot>`: reads always
//! succeed and can never dangle, regardless of AST, LSP, error, or builtin
//! lifetimes. Mutable writes are gated by [`ScopeStack`] ownership so parallel
//! static module checks read enclosing cells lock-free (shared `RwLock::read`)
//! while refusing and recording foreign writes. Dropping a [`CellScope`] clears
//! all solver scratch (`above`, `lower`, `solving`, `of_binding`, `kept`,
//! `place`), zonks/breaks any cycle in `binding`, and marks every owned slot
//! permanently `CLOSED`, guaranteeing zero reference cycles without a GC.

use super::{CellFact, Kept, Level, OfBinding, task::Above};
use crate::typ::Type;
use parking_lot::{RwLock, RwLockWriteGuard};
use poolshark::local::LPooled;
use smallvec::SmallVec;
use std::{
    cell::{Cell, RefCell},
    cmp::Ordering as CmpOrdering,
    fmt,
    hash::{Hash, Hasher},
    mem,
    ops::{Deref, DerefMut},
    sync::atomic::{AtomicU64, Ordering},
};
use triomphe::Arc;

static NEXT_SCOPE: AtomicU64 = AtomicU64::new(1);
static NEXT_CELL_ID: AtomicU64 = AtomicU64::new(1);
static GROUND_EPOCH: AtomicU64 = AtomicU64::new(1);
static BIND_EPOCH: AtomicU64 = AtomicU64::new(1);

const UNOWNED: u64 = 0;
const CLOSED: u64 = u64::MAX;

thread_local! {
    static WRITES: Cell<u64> = const { Cell::new(0) };
    static SCOPES: RefCell<ScopeStack> = RefCell::new(ScopeStack::default());
}

fn fresh_scope_id() -> u64 {
    let id = NEXT_SCOPE.fetch_add(1, Ordering::Relaxed);
    debug_assert!(id != UNOWNED && id != CLOSED, "scope id counter exhausted");
    id
}

fn fresh_cell_addr() -> usize {
    let id = NEXT_CELL_ID.fetch_add(1, Ordering::Relaxed) as usize;
    (id << 3) | 7
}

pub(crate) struct CellSlot {
    /// Monotonic address-like tag with low 3 bits `0b111` (never reused after drop).
    addr: usize,
    /// Scope id holding mutable rights (`UNOWNED` = 0, `CLOSED` = `u64::MAX`).
    owner: AtomicU64,
    state: RwLock<InferCell>,
}

/// An owning handle to a heap-allocated inference cell.
#[derive(Clone)]
pub struct CellId(Arc<CellSlot>);

impl CellId {
    /// Unique monotonic address-like tag for mixed `AddrSet` / `AddrMap` tables.
    /// Low 3 bits are `0b111`, disjoint from aligned pointers (`0b000`),
    /// `node_addr` tags (`1..=4`), `RigidRef` (`0b101`), and `SchemeRef` (`0b110`).
    #[inline]
    pub(crate) fn addr(&self) -> usize {
        self.0.addr
    }

    #[inline]
    pub(crate) fn read<R>(&self, f: impl FnOnce(&InferCell) -> R) -> R {
        f(&self.0.state.read())
    }
}

impl PartialEq for CellId {
    #[inline]
    fn eq(&self, other: &Self) -> bool {
        Arc::ptr_eq(&self.0, &other.0)
    }
}

impl Eq for CellId {}

impl PartialOrd for CellId {
    #[inline]
    fn partial_cmp(&self, other: &Self) -> Option<CmpOrdering> {
        Some(self.cmp(other))
    }
}

impl Ord for CellId {
    #[inline]
    fn cmp(&self, other: &Self) -> CmpOrdering {
        self.addr().cmp(&other.addr())
    }
}

impl Hash for CellId {
    #[inline]
    fn hash<H: Hasher>(&self, state: &mut H) {
        self.addr().hash(state);
    }
}

impl fmt::Debug for CellId {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "CellId({})", self.0.addr >> 3)
    }
}

/// Single-threaded reachability numbering for cycle checks (`order.rs`).
#[derive(Debug, Default, Clone)]
pub(crate) struct Numbers {
    next: u64,
    written: SmallVec<[Written; 2]>,
}

#[derive(Debug, Clone, Copy)]
struct Written {
    from: u64,
    to: u64,
    writes: u32,
}

impl Numbers {
    pub(crate) const MIN_NUMBERED: usize = 32;

    #[inline]
    pub(crate) fn stands(&self, n: u64) -> bool {
        n != 0 && !self.written.iter().rev().take_while(|w| n < w.to).any(|w| w.from <= n)
    }

    pub(crate) fn take(&mut self, len: u64) -> u64 {
        let first = self.next.max(1);
        self.next = first + len;
        first
    }

    pub(crate) fn wrote(&mut self, n: u64) {
        if n == 0 {
            return;
        }
        let next = self.next.max(1);
        while self.written.last().is_some_and(|w| w.from >= n) {
            self.written.pop();
        }
        match self.written.last_mut() {
            Some(w) if w.to >= n => {
                w.to = next;
                w.writes += 1;
            }
            _ => self.written.push(Written { from: n, to: next, writes: 1 }),
        }
        while let [.., before, last] = &mut self.written[..]
            && before.writes <= last.writes
        {
            before.to = next;
            before.writes += last.writes;
            self.written.pop();
        }
    }
}

/// One open inference cell stored in a [`CellSlot`].
#[derive(Debug, Clone)]
pub struct InferCell {
    pub(crate) binding: Option<Type>,
    pub(crate) above: Above,
    pub(crate) lower: SmallVec<[Type; 1]>,
    pub(crate) facts: enumflags2::BitFlags<CellFact>,
    pub(crate) level: Level,
    pub(crate) ground: u64,
    pub(crate) kept: Kept,
    pub(crate) of_binding: Option<Box<OfBinding>>,
    pub(crate) place: u64,
    pub(crate) solving: Option<Box<crate::typ::bounds::Known>>,
}

impl Default for InferCell {
    fn default() -> Self {
        Self {
            binding: None,
            above: Above::default(),
            lower: SmallVec::new(),
            facts: enumflags2::BitFlags::empty(),
            level: super::current_level(),
            ground: 0,
            kept: Kept::default(),
            of_binding: None,
            place: 0,
            solving: None,
        }
    }
}

impl InferCell {
    pub(crate) fn bound(typ: Type) -> Self {
        Self { binding: Some(typ), ..Self::default() }
    }
}

/// Mutable view of an [`InferCell`].
pub(crate) struct CellMut<'a> {
    cell: RwLockWriteGuard<'a, InferCell>,
}

impl Deref for CellMut<'_> {
    type Target = InferCell;

    #[inline]
    fn deref(&self) -> &InferCell {
        &self.cell
    }
}

impl DerefMut for CellMut<'_> {
    #[inline]
    fn deref_mut(&mut self) -> &mut InferCell {
        &mut self.cell
    }
}

impl CellMut<'_> {
    pub(crate) fn set_binding(&mut self, binding: Option<Type>) {
        if self.cell.binding.is_some() {
            GROUND_EPOCH.fetch_add(1, Ordering::Relaxed);
        }
        BIND_EPOCH.fetch_add(1, Ordering::Relaxed);
        self.cell.binding = binding;
        self.cell.ground = 0;
        self.cell.kept = Kept::default();
        self.cell.of_binding = None;
    }

    #[inline]
    pub(crate) fn bound_cell_changes(&mut self) {
        GROUND_EPOCH.fetch_add(1, Ordering::Relaxed);
    }
}

/// A scope owning a set of mutable inference cells (e.g., a check, a nested
/// `bounds::scoped`, or a static module body between `compile_static` and
/// `typecheck0`). Dropping a [`CellScope`] closes all owned cells and breaks
/// any cycles.
pub struct CellScope {
    id: u64,
    cells: LPooled<Vec<Arc<CellSlot>>>,
}

impl fmt::Debug for CellScope {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.debug_struct("CellScope")
            .field("id", &self.id)
            .field("len", &self.cells.len())
            .finish()
    }
}

impl CellScope {
    pub(crate) fn new() -> Self {
        Self { id: fresh_scope_id(), cells: LPooled::take() }
    }

    fn clear_places(&self) {
        for slot in self.cells.iter() {
            if slot.owner.load(Ordering::Acquire) == self.id {
                slot.state.write().place = 0;
            }
        }
    }

    /// Clear temporary solver scratch on every owned cell, collapse/break any
    /// TVar chain or cycle in `binding`, and mark every cell permanently
    /// `CLOSED` so no reference cycle can outlive this scope.
    fn close(&mut self) {
        if self.cells.is_empty() {
            return;
        }
        let panicking = std::thread::panicking();
        let mut need_zonk: LPooled<Vec<Arc<CellSlot>>> = LPooled::take();
        for slot in self.cells.iter() {
            if slot.owner.load(Ordering::Acquire) != self.id {
                continue;
            }
            let mut c = slot.state.write();
            c.above = Above::default();
            c.lower.clear();
            c.solving = None;
            c.of_binding = None;
            c.kept = Kept::default();
            c.place = 0;
            if let Some(b) = &c.binding
                && b.has_tvar()
            {
                if panicking {
                    c.binding = None;
                } else {
                    need_zonk.push(slot.clone());
                }
            }
        }
        if !need_zonk.is_empty() {
            let mut memo = crate::typ::ZonkMemo::for_close();
            let mut resolved: LPooled<Vec<(Arc<CellSlot>, Option<Type>)>> =
                LPooled::take();
            for slot in need_zonk.iter() {
                let b = slot.state.read().binding.clone();
                if let Some(b) = b {
                    let z = memo.zonk_for_close(slot.addr, &b);
                    resolved.push((slot.clone(), z));
                }
            }
            for (slot, z) in resolved.drain(..) {
                slot.state.write().binding = z;
            }
        }
        for slot in self.cells.drain(..) {
            let _ = slot.owner.compare_exchange(
                self.id,
                CLOSED,
                Ordering::Release,
                Ordering::Relaxed,
            );
        }
    }
}

impl Drop for CellScope {
    fn drop(&mut self) {
        self.close();
    }
}

const MAX_FOREIGN: usize = 16;

/// A static module check's attempted decision on a cell owned by an enclosing scope.
#[derive(Clone, Debug)]
#[doc(hidden)]
pub struct ForeignWrite {
    cell: CellId,
    would: Option<Type>,
    statement: Option<usize>,
}

impl ForeignWrite {
    #[doc(hidden)]
    pub fn statement(&self) -> Option<usize> {
        self.statement
    }

    #[doc(hidden)]
    pub fn held_by(&self, t: &Type) -> bool {
        t.reaches_cell(self.cell.addr())
    }
}

#[derive(Default)]
pub(crate) struct ScopeStack {
    owned: SmallVec<[CellScope; 2]>,
    mutable_from: usize,
    /// True inside `bounds::scoped` or `in_store`: enclosing cells — including
    /// `UNOWNED` cells created outside any scope — are read-only.
    isolated: bool,
    recording_foreign: bool,
    statement: Option<usize>,
    foreign: SmallVec<[ForeignWrite; 4]>,
    numbers: Numbers,
}

impl ScopeStack {
    #[inline]
    pub(crate) fn is_empty(&self) -> bool {
        self.owned.is_empty()
    }

    #[inline]
    fn is_owned(&self, id: &CellId) -> bool {
        let owner = id.0.owner.load(Ordering::Acquire);
        if owner == CLOSED {
            return false;
        }
        if owner == UNOWNED {
            return !self.isolated && !self.recording_foreign && self.mutable_from == 0;
        }
        let mut_slice = &self.owned[self.mutable_from..];
        if let Some(last) = mut_slice.last()
            && last.id == owner
        {
            return true;
        }
        mut_slice.iter().rev().skip(1).any(|a| a.id == owner)
    }

    /// Check mutable ownership, claiming an `UNOWNED` cell into the active top
    /// scope when no isolation is active.
    fn claim_if_owned(&mut self, id: &CellId) -> bool {
        let owner = id.0.owner.load(Ordering::Acquire);
        if owner == CLOSED {
            return false;
        }
        if owner == UNOWNED {
            if self.isolated || self.recording_foreign || self.mutable_from != 0 {
                return false;
            }
            if let Some(top) = self.owned.last_mut() {
                if id
                    .0
                    .owner
                    .compare_exchange(
                        UNOWNED,
                        top.id,
                        Ordering::AcqRel,
                        Ordering::Acquire,
                    )
                    .is_ok()
                {
                    top.cells.push(id.0.clone());
                    return true;
                }
                return self.is_owned(id);
            }
            return true;
        }
        let mut_slice = &self.owned[self.mutable_from..];
        if let Some(last) = mut_slice.last()
            && last.id == owner
        {
            return true;
        }
        mut_slice.iter().rev().skip(1).any(|a| a.id == owner)
    }

    fn record_foreign(&mut self, cell: &CellId, would: Option<Type>) {
        if !self.recording_foreign {
            return;
        }
        if let Some(f) = self.foreign.iter_mut().find(|f| f.cell == *cell) {
            if f.would.is_none() {
                f.would = would;
            }
            return;
        }
        if self.foreign.len() < MAX_FOREIGN {
            self.foreign.push(ForeignWrite {
                cell: cell.clone(),
                would,
                statement: self.statement,
            });
        }
    }
}

#[inline]
pub(crate) fn active() -> bool {
    SCOPES.with_borrow(|s| !s.owned.is_empty())
}

#[inline]
pub(crate) fn ground_epoch() -> u64 {
    GROUND_EPOCH.load(Ordering::Relaxed)
}

#[inline]
pub(crate) fn bump_ground_epoch() {
    GROUND_EPOCH.fetch_add(1, Ordering::Relaxed);
}

#[inline]
pub(crate) fn bind_epoch() -> u64 {
    BIND_EPOCH.load(Ordering::Relaxed)
}

#[inline]
pub(crate) fn cell_writes() -> u64 {
    WRITES.get()
}

pub(crate) fn alloc(cell: InferCell) -> CellId {
    let addr = fresh_cell_addr();
    SCOPES.with_borrow_mut(|s| match s.owned.last_mut() {
        Some(top) => {
            let slot = Arc::new(CellSlot {
                addr,
                owner: AtomicU64::new(top.id),
                state: RwLock::new(cell),
            });
            top.cells.push(slot.clone());
            CellId(slot)
        }
        None => CellId(Arc::new(CellSlot {
            addr,
            owner: AtomicU64::new(UNOWNED),
            state: RwLock::new(cell),
        })),
    })
}

#[inline]
pub(crate) fn read<R>(id: &CellId, f: impl FnOnce(&InferCell) -> R) -> R {
    id.read(f)
}

#[inline]
pub(crate) fn is_owned(id: &CellId) -> bool {
    SCOPES.with_borrow(|s| s.is_owned(id))
}

#[inline]
pub(crate) fn try_write<R>(
    id: &CellId,
    f: impl FnOnce(&mut CellMut<'_>) -> R,
) -> Option<R> {
    if !SCOPES.with_borrow_mut(|s| s.claim_if_owned(id)) {
        return None;
    }
    let mut guard = id.0.state.write();
    WRITES.set(WRITES.get() + 1);
    let old_place = mem::replace(&mut guard.place, 0);
    if old_place != 0 {
        SCOPES.with_borrow_mut(|s| s.numbers.wrote(old_place));
    }
    Some(f(&mut CellMut { cell: guard }))
}

/// Write to `id` if it is owned by the active scope; otherwise record a foreign
/// write (if recording in a static module check) and return `None`.
pub(crate) fn try_decide_write<R>(
    id: &CellId,
    would: impl FnOnce() -> Option<Type>,
    f: impl FnOnce(&mut CellMut<'_>) -> R,
) -> Option<R> {
    if is_owned(id) {
        return try_write(id, f);
    }
    let would = if SCOPES.with_borrow(|s| s.recording_foreign) { would() } else { None };
    SCOPES.with_borrow_mut(|s| s.record_foreign(id, would));
    None
}

/// Record a foreign decision attempt on `id` if it is not owned.
pub(crate) fn decide(id: &CellId, would: impl FnOnce() -> Option<Type>) -> bool {
    if is_owned(id) {
        return true;
    }
    let would = if SCOPES.with_borrow(|s| s.recording_foreign) { would() } else { None };
    SCOPES.with_borrow_mut(|s| s.record_foreign(id, would));
    false
}

/// Mark `cells` ground at `epoch` if the epoch still stands and each cell is owned and bound.
pub(crate) fn mark_ground(cells: &[CellId], epoch: u64) {
    if ground_epoch() != epoch {
        return;
    }
    for id in cells {
        if !is_owned(id) {
            continue;
        }
        let mut c = id.0.state.write();
        if ground_epoch() != epoch {
            return;
        }
        if c.binding.is_some() && c.ground < epoch {
            c.ground = epoch;
            c.kept = Kept::default();
            c.of_binding = None;
        }
    }
}

/// Keep a ground judgment on `id` if `epoch` still stands.
pub(crate) fn keep_judgment(id: &CellId, epoch: u64, j: super::Judgment, found: bool) {
    if ground_epoch() != epoch || !is_owned(id) {
        return;
    }
    let mut c = id.0.state.write();
    if ground_epoch() == epoch && c.ground == epoch {
        match found {
            true => c.kept.found |= j,
            false => c.kept.clear |= j,
        }
    }
}

/// Store a cached resolved form or open-below list on a bound cell without bumping write counters.
pub(crate) fn cache_of_binding(
    id: &CellId,
    epoch: u64,
    val: OfBinding,
    require_ground: bool,
) {
    if ground_epoch() != epoch || !is_owned(id) {
        return;
    }
    let mut c = id.0.state.write();
    if ground_epoch() == epoch
        && c.binding.is_some()
        && (!require_ground || c.ground == epoch)
    {
        c.of_binding = Some(Box::new(val));
    }
}

/// Whether `id`'s reachability number stands in this stack's `Numbers`,
/// returning `Some(n)` when standing.
#[inline]
pub(crate) fn standing_place(id: &CellId) -> Option<u64> {
    SCOPES.with_borrow(|s| {
        if !s.is_owned(id) {
            return None;
        }
        let n = id.0.state.read().place;
        s.numbers.stands(n).then_some(n)
    })
}

/// Assign ascending reachability numbers to unnumbered owned cells in `walked`.
pub(crate) fn number_walked(walked: &[CellId], met_standing: bool) {
    if walked.is_empty() || (!met_standing && walked.len() < Numbers::MIN_NUMBERED) {
        return;
    }
    SCOPES.with_borrow_mut(|s| {
        let mut to_number: LPooled<Vec<CellId>> = LPooled::take();
        for id in walked {
            if s.is_owned(id) && !s.numbers.stands(id.0.state.read().place) {
                to_number.push(id.clone());
            }
        }
        if to_number.is_empty()
            || (!met_standing && to_number.len() < Numbers::MIN_NUMBERED)
        {
            return;
        }
        let mut n = s.numbers.take(to_number.len() as u64);
        for id in to_number.drain(..) {
            id.0.state.write().place = n;
            n += 1;
        }
    });
}

/// RAII guard for a pushed cell scope (`Check::begin` or `bounds::scoped`).
pub(crate) struct FrameGuard {
    saved_len: usize,
    saved_mutable_from: usize,
    saved_isolated: bool,
    saved_recording_foreign: bool,
    saved_statement: Option<usize>,
}

impl FrameGuard {
    pub(crate) fn enter(read_only_outer: bool) -> Self {
        SCOPES.with_borrow_mut(|s| {
            let saved_len = s.owned.len();
            let saved_mutable_from = s.mutable_from;
            let saved_isolated = s.isolated;
            let saved_recording_foreign = s.recording_foreign;
            let saved_statement = s.statement;
            s.owned.push(CellScope::new());
            if read_only_outer {
                s.mutable_from = saved_len;
                s.isolated = true;
                s.recording_foreign = false;
                s.statement = None;
            }
            Self {
                saved_len,
                saved_mutable_from,
                saved_isolated,
                saved_recording_foreign,
                saved_statement,
            }
        })
    }
}

impl Drop for FrameGuard {
    fn drop(&mut self) {
        let popped: SmallVec<[CellScope; 2]> = SCOPES.with_borrow_mut(|s| {
            s.mutable_from = self.saved_mutable_from;
            s.isolated = self.saved_isolated;
            s.recording_foreign = self.saved_recording_foreign;
            s.statement = self.saved_statement;
            s.owned.drain(self.saved_len..).collect()
        });
        drop(popped);
    }
}

/// Run `f` with a fresh scope on top of `owned`, detaching and returning that
/// scope on exit (used by `Module::compile_static`).
pub fn detached<T>(f: impl FnOnce() -> T) -> (T, CellScope) {
    struct DetachGuard {
        saved_len: usize,
        taken: Option<CellScope>,
    }
    impl Drop for DetachGuard {
        fn drop(&mut self) {
            if self.taken.is_none() {
                let popped: SmallVec<[CellScope; 2]> =
                    SCOPES.with_borrow_mut(|s| s.owned.drain(self.saved_len..).collect());
                drop(popped);
            }
        }
    }
    let saved_len = SCOPES.with_borrow_mut(|s| {
        let len = s.owned.len();
        s.owned.push(CellScope::new());
        len
    });
    let mut guard = DetachGuard { saved_len, taken: None };
    let res = f();
    let scope = SCOPES.with_borrow_mut(|s| {
        debug_assert_eq!(s.owned.len(), saved_len + 1);
        s.owned.pop().unwrap()
    });
    guard.taken = Some(scope);
    (res, guard.taken.take().unwrap())
}

/// Attach a detached cell scope to the active scope stack (e.g. `Module::typecheck0_instance`).
pub fn attach(scope: CellScope) {
    scope.clear_places();
    SCOPES.with_borrow_mut(|s| s.owned.push(scope));
}

/// Absorb child scopes returned from a parallel/module task into this thread's stack.
pub(crate) fn absorb(scopes: SmallVec<[CellScope; 1]>) {
    if scopes.is_empty() {
        return;
    }
    for sc in &scopes {
        sc.clear_places();
    }
    SCOPES.with_borrow_mut(|s| {
        s.owned.extend(scopes);
    });
}

/// Set aside the thread's `ScopeStack` while running a stolen/child task.
pub(crate) struct StashedArenas(Option<ScopeStack>);

impl StashedArenas {
    pub(crate) fn take() -> Self {
        let prev = SCOPES.with_borrow_mut(|s| {
            if s.is_empty() && !s.recording_foreign && s.statement.is_none() {
                None
            } else {
                Some(mem::take(s))
            }
        });
        Self(prev)
    }
}

impl Drop for StashedArenas {
    fn drop(&mut self) {
        if let Some(prev) = self.0.take() {
            let discarded = SCOPES.with_borrow_mut(|s| mem::replace(s, prev));
            drop(discarded);
        }
    }
}

/// Run `f` inside an isolated scope stack owning `owned` scopes (creating a
/// fresh one when `owned` is empty), optionally recording foreign writes to
/// cells owned by enclosing scopes. Returns the result, the updated owned
/// scopes (including any nested absorbed scopes), and any recorded foreign writes.
pub(crate) fn in_store<T>(
    mut owned: SmallVec<[CellScope; 1]>,
    record_foreign: bool,
    f: impl FnOnce() -> T,
) -> (T, SmallVec<[CellScope; 1]>, SmallVec<[ForeignWrite; 4]>) {
    struct Restore(Option<ScopeStack>);
    impl Drop for Restore {
        fn drop(&mut self) {
            if let Some(prev) = self.0.take() {
                let discarded = SCOPES.with_borrow_mut(|s| mem::replace(s, prev));
                drop(discarded);
            }
        }
    }
    if owned.is_empty() {
        owned.push(CellScope::new());
    }
    for sc in &owned {
        sc.clear_places();
    }
    let prev = SCOPES.with_borrow_mut(|s| {
        mem::replace(
            s,
            ScopeStack {
                owned: owned.into_iter().collect(),
                mutable_from: 0,
                isolated: true,
                recording_foreign: record_foreign,
                statement: None,
                foreign: SmallVec::new(),
                numbers: Numbers::default(),
            },
        )
    });
    let mut restore = Restore(Some(prev));
    let res = f();
    let (out_owned, out_foreign) = SCOPES.with_borrow_mut(|s| {
        let out_owned = s.owned.drain(..).collect();
        let out_foreign = mem::take(&mut s.foreign);
        if let Some(prev) = restore.0.take() {
            *s = prev;
        }
        (out_owned, out_foreign)
    });
    (res, out_owned, out_foreign)
}

/// While this lives, foreign writes recorded by the running static module check
/// are attributed to statement `at`.
#[must_use]
#[doc(hidden)]
pub struct AtStatement(bool);

impl AtStatement {
    #[doc(hidden)]
    pub fn enter(at: usize) -> Self {
        Self(SCOPES.with_borrow_mut(|s| {
            if s.recording_foreign && s.statement.is_none() {
                s.statement = Some(at);
                true
            } else {
                false
            }
        }))
    }
}

impl Drop for AtStatement {
    fn drop(&mut self) {
        if self.0 {
            SCOPES.with_borrow_mut(|s| s.statement = None);
        }
    }
}
