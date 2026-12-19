//! Thread-local solver cell arena and read-only parent snapshots.
//!
//! Open inference cells ([`InferCell`]) live in plain mutable vectors owned by
//! the active check's arena on this thread — zero locks, zero atomics per cell,
//! zero GC cycles. Parallel static module checks receive an immutable
//! `Arc<ArenaSnapshot>` of enclosing arenas, so mutating a parent cell is
//! unrepresentable in Rust's type system.

use super::{CellFact, Kept, Level, OfBinding, task::Above};
use crate::typ::Type;
use poolshark::local::LPooled;
use smallvec::SmallVec;
use std::{
    cell::RefCell,
    mem,
    ops::{Deref, DerefMut},
    sync::atomic::{AtomicU32, Ordering},
};
use triomphe::Arc;

static NEXT_ARENA: AtomicU32 = AtomicU32::new(1);

/// Unique identifier for one cell arena.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub(crate) struct ArenaId(u32);

impl ArenaId {
    pub(crate) fn fresh() -> Self {
        let id = NEXT_ARENA.fetch_add(1, Ordering::Relaxed);
        debug_assert!(id != 0, "arena id counter wrapped");
        Self(id)
    }
}

/// An 8-byte copyable handle to an inference cell in a thread-local arena.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct CellId {
    pub(crate) arena: ArenaId,
    pub(crate) idx: u32,
}

impl CellId {
    /// Unique address-like tag for mixed `AddrSet` / `AddrMap` tables.
    /// Low 3 bits are `0b111`, disjoint from aligned pointers (`0b000`),
    /// `node_addr` tags (`1..=4`), `RigidRef` (`0b101`), and `SchemeRef` (`0b110`).
    #[inline]
    pub(crate) fn addr(self) -> usize {
        ((self.arena.0 as usize) << 35) | ((self.idx as usize) << 3) | 7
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

/// One open inference cell stored in a check's arena.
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
    pub(crate) written: u64,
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
            written: 0,
            solving: None,
        }
    }
}

impl InferCell {
    pub(crate) fn bound(typ: Type) -> Self {
        Self { binding: Some(typ), ..Self::default() }
    }
}

/// Mutable view of an [`InferCell`] with direct access to its store's epochs,
/// avoiding re-entrant borrows of the thread-local arena store.
pub(crate) struct CellMut<'a> {
    cell: &'a mut InferCell,
    ground_epoch: &'a mut u64,
    bind_epoch: &'a mut u64,
}

impl Deref for CellMut<'_> {
    type Target = InferCell;

    #[inline]
    fn deref(&self) -> &InferCell {
        self.cell
    }
}

impl DerefMut for CellMut<'_> {
    #[inline]
    fn deref_mut(&mut self) -> &mut InferCell {
        self.cell
    }
}

impl CellMut<'_> {
    pub(crate) fn set_binding(&mut self, binding: Option<Type>) {
        if self.cell.binding.is_some() {
            *self.ground_epoch += 1;
        }
        *self.bind_epoch += 1;
        self.cell.binding = binding;
        self.cell.ground = 0;
        self.cell.kept = Kept::default();
        self.cell.of_binding = None;
    }

    #[inline]
    pub(crate) fn bound_cell_changes(&mut self) {
        *self.ground_epoch += 1;
    }
}

/// An arena detached from the thread-local store (e.g., a static module body
/// between `compile_static` and `typecheck0`, or returned in `Tasked`).
#[derive(Debug)]
pub struct DetachedArena {
    pub(crate) id: ArenaId,
    pub(crate) cells: LPooled<Vec<InferCell>>,
}

impl DetachedArena {
    pub(crate) fn new() -> Self {
        Self { id: ArenaId::fresh(), cells: LPooled::take() }
    }

    fn clear_places(&mut self) {
        for c in self.cells.iter_mut() {
            c.place = 0;
        }
    }
}

/// Immutable snapshot of enclosing arenas passed to parallel static module tasks.
#[derive(Debug)]
pub struct ArenaSnapshot {
    arenas: SmallVec<[(ArenaId, Arc<[InferCell]>); 2]>,
    parent: Option<Arc<ArenaSnapshot>>,
}

impl ArenaSnapshot {
    fn get(&self, id: CellId) -> Option<&InferCell> {
        for (aid, cells) in self.arenas.iter().rev() {
            if *aid == id.arena {
                return cells.get(id.idx as usize);
            }
        }
        self.parent.as_deref().and_then(|p| p.get(id))
    }
}

const MAX_FOREIGN: usize = 16;

/// A static module check's attempted decision on a cell owned by an enclosing arena.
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

pub(crate) struct ArenaStore {
    owned: SmallVec<[DetachedArena; 2]>,
    mutable_from: usize,
    parents: Option<Arc<ArenaSnapshot>>,
    recording_foreign: bool,
    statement: Option<usize>,
    foreign: SmallVec<[ForeignWrite; 4]>,
    numbers: Numbers,
    ground_epoch: u64,
    bind_epoch: u64,
    writes: u64,
}

impl Default for ArenaStore {
    fn default() -> Self {
        Self {
            owned: SmallVec::new(),
            mutable_from: 0,
            parents: None,
            recording_foreign: false,
            statement: None,
            foreign: SmallVec::new(),
            numbers: Numbers::default(),
            ground_epoch: 1,
            bind_epoch: 1,
            writes: 0,
        }
    }
}

impl ArenaStore {
    #[inline]
    pub(crate) fn is_empty(&self) -> bool {
        self.owned.is_empty() && self.parents.is_none()
    }

    #[inline]
    fn get(&self, id: CellId) -> Option<&InferCell> {
        if let Some(last) = self.owned.last()
            && last.id == id.arena
        {
            return last.cells.get(id.idx as usize);
        }
        for a in self.owned.iter().rev().skip(1) {
            if a.id == id.arena {
                return a.cells.get(id.idx as usize);
            }
        }
        self.parents.as_deref().and_then(|p| p.get(id))
    }

    #[inline]
    fn is_owned(&self, id: CellId) -> bool {
        let mut_slice = &self.owned[self.mutable_from..];
        if let Some(last) = mut_slice.last()
            && last.id == id.arena
        {
            return true;
        }
        mut_slice.iter().rev().skip(1).any(|a| a.id == id.arena)
    }

    fn get_mut(&mut self, id: CellId) -> Option<CellMut<'_>> {
        let pos = self.owned[self.mutable_from..]
            .iter()
            .rposition(|a| a.id == id.arena)
            .map(|i| self.mutable_from + i)?;
        let cell = self.owned[pos].cells.get_mut(id.idx as usize)?;
        self.writes += 1;
        cell.written = self.writes;
        if cell.place != 0 {
            self.numbers.wrote(cell.place);
            cell.place = 0;
        }
        Some(CellMut {
            cell,
            ground_epoch: &mut self.ground_epoch,
            bind_epoch: &mut self.bind_epoch,
        })
    }

    fn record_foreign(&mut self, cell: CellId, would: Option<Type>) {
        if !self.recording_foreign {
            return;
        }
        if let Some(f) = self.foreign.iter_mut().find(|f| f.cell == cell) {
            if f.would.is_none() {
                f.would = would;
            }
            return;
        }
        if self.foreign.len() < MAX_FOREIGN {
            self.foreign.push(ForeignWrite { cell, would, statement: self.statement });
        }
    }

    fn snapshot(&self) -> Arc<ArenaSnapshot> {
        if self.owned.is_empty()
            && let Some(parent) = &self.parents
        {
            return parent.clone();
        }
        let arenas = self
            .owned
            .iter()
            .map(|a| (a.id, Arc::from_iter(a.cells.iter().cloned())))
            .collect();
        Arc::new(ArenaSnapshot { arenas, parent: self.parents.clone() })
    }
}

thread_local! {
    static ARENAS: RefCell<ArenaStore> = RefCell::new(ArenaStore::default());
}

#[inline]
pub(crate) fn active() -> bool {
    ARENAS.with_borrow(|s| !s.owned.is_empty())
}

#[inline]
pub(crate) fn ground_epoch() -> u64 {
    ARENAS.with_borrow(|s| s.ground_epoch)
}

#[inline]
pub(crate) fn bump_ground_epoch() {
    ARENAS.with_borrow_mut(|s| s.ground_epoch += 1);
}

#[inline]
pub(crate) fn bind_epoch() -> u64 {
    ARENAS.with_borrow(|s| s.bind_epoch)
}

#[inline]
pub(crate) fn cell_writes() -> u64 {
    ARENAS.with_borrow(|s| s.writes)
}

pub(crate) fn alloc(cell: InferCell) -> CellId {
    ARENAS.with_borrow_mut(|s| {
        #[cfg(test)]
        if s.owned.is_empty() {
            s.owned.push(DetachedArena::new());
            s.mutable_from = 0;
        }
        let arena = s
            .owned
            .last_mut()
            .expect("BUG: TVar cell created outside active bounds arena");
        let idx = arena.cells.len() as u32;
        arena.cells.push(cell);
        CellId { arena: arena.id, idx }
    })
}

#[inline]
pub(crate) fn read<R>(id: CellId, f: impl FnOnce(&InferCell) -> R) -> R {
    ARENAS.with_borrow(|s| {
        let cell = s.get(id).unwrap_or_else(|| {
            panic!("BUG: read of dangling CellId({:?}, {})", id.arena, id.idx)
        });
        f(cell)
    })
}

#[inline]
pub(crate) fn is_owned(id: CellId) -> bool {
    ARENAS.with_borrow(|s| s.is_owned(id))
}

#[inline]
pub(crate) fn try_write<R>(
    id: CellId,
    f: impl FnOnce(&mut CellMut<'_>) -> R,
) -> Option<R> {
    ARENAS.with_borrow_mut(|s| s.get_mut(id).map(|mut c| f(&mut c)))
}

/// Write to `id` if it is owned by the active arena; otherwise record a foreign
/// write (if recording in a static module check) and return `None`.
pub(crate) fn try_decide_write<R>(
    id: CellId,
    would: impl FnOnce() -> Option<Type>,
    f: impl FnOnce(&mut CellMut<'_>) -> R,
) -> Option<R> {
    if is_owned(id) {
        return try_write(id, f);
    }
    let would = if ARENAS.with_borrow(|s| s.recording_foreign) { would() } else { None };
    ARENAS.with_borrow_mut(|s| s.record_foreign(id, would));
    None
}

/// Record a foreign decision attempt on `id` if it is not owned.
pub(crate) fn decide(id: CellId, would: impl FnOnce() -> Option<Type>) -> bool {
    if is_owned(id) {
        return true;
    }
    let would = if ARENAS.with_borrow(|s| s.recording_foreign) { would() } else { None };
    ARENAS.with_borrow_mut(|s| s.record_foreign(id, would));
    false
}

/// Mark `cells` ground at `epoch` if the epoch still stands and each cell is owned and bound.
pub(crate) fn mark_ground(cells: &[CellId], epoch: u64) {
    ARENAS.with_borrow_mut(|s| {
        if s.ground_epoch != epoch {
            return;
        }
        let mut_from = s.mutable_from;
        for &id in cells {
            if let Some(arena) =
                s.owned[mut_from..].iter_mut().rev().find(|a| a.id == id.arena)
                && let Some(c) = arena.cells.get_mut(id.idx as usize)
                && c.binding.is_some()
                && c.ground < epoch
            {
                c.ground = epoch;
                c.kept = Kept::default();
                c.of_binding = None;
            }
        }
    });
}

/// Keep a ground judgment on `id` if `epoch` still stands.
pub(crate) fn keep_judgment(id: CellId, epoch: u64, j: super::Judgment, found: bool) {
    ARENAS.with_borrow_mut(|s| {
        if s.ground_epoch != epoch {
            return;
        }
        let mut_from = s.mutable_from;
        if let Some(arena) =
            s.owned[mut_from..].iter_mut().rev().find(|a| a.id == id.arena)
            && let Some(c) = arena.cells.get_mut(id.idx as usize)
            && c.ground == epoch
        {
            match found {
                true => c.kept.found |= j,
                false => c.kept.clear |= j,
            }
        }
    });
}

/// Store a cached resolved form or open-below list on a bound cell without bumping write counters.
pub(crate) fn cache_of_binding(
    id: CellId,
    epoch: u64,
    val: OfBinding,
    require_ground: bool,
) {
    ARENAS.with_borrow_mut(|s| {
        if s.ground_epoch != epoch {
            return;
        }
        let mut_from = s.mutable_from;
        if let Some(arena) =
            s.owned[mut_from..].iter_mut().rev().find(|a| a.id == id.arena)
            && let Some(c) = arena.cells.get_mut(id.idx as usize)
            && c.binding.is_some()
            && (!require_ground || c.ground == epoch)
        {
            c.of_binding = Some(Box::new(val));
        }
    });
}

/// Whether `id`'s reachability number stands in this store's `Numbers`,
/// returning `Some(n)` when standing.
#[inline]
pub(crate) fn standing_place(id: CellId) -> Option<u64> {
    ARENAS.with_borrow(|s| {
        let n = s.owned[s.mutable_from..]
            .iter()
            .rev()
            .find(|a| a.id == id.arena)?
            .cells
            .get(id.idx as usize)?
            .place;
        s.numbers.stands(n).then_some(n)
    })
}

/// Assign ascending reachability numbers to unnumbered owned cells in `walked`.
pub(crate) fn number_walked(walked: &[CellId], met_standing: bool) {
    if walked.is_empty() || (!met_standing && walked.len() < Numbers::MIN_NUMBERED) {
        return;
    }
    ARENAS.with_borrow_mut(|s| {
        let mut_from = s.mutable_from;
        let mut to_number: LPooled<Vec<CellId>> = LPooled::take();
        for &id in walked {
            if let Some(arena) =
                s.owned[mut_from..].iter().rev().find(|a| a.id == id.arena)
                && let Some(c) = arena.cells.get(id.idx as usize)
                && !s.numbers.stands(c.place)
            {
                to_number.push(id);
            }
        }
        if to_number.is_empty()
            || (!met_standing && to_number.len() < Numbers::MIN_NUMBERED)
        {
            return;
        }
        let mut n = s.numbers.take(to_number.len() as u64);
        for id in to_number.drain(..) {
            if let Some(arena) =
                s.owned[mut_from..].iter_mut().rev().find(|a| a.id == id.arena)
                && let Some(c) = arena.cells.get_mut(id.idx as usize)
            {
                c.place = n;
                n += 1;
            }
        }
    });
}

/// RAII guard for a pushed arena frame (`Check::begin` or `bounds::scoped`).
pub(crate) struct FrameGuard {
    saved_len: usize,
    saved_mutable_from: usize,
}

impl FrameGuard {
    pub(crate) fn enter(read_only_outer: bool) -> Self {
        ARENAS.with_borrow_mut(|s| {
            let saved_len = s.owned.len();
            let saved_mutable_from = s.mutable_from;
            s.owned.push(DetachedArena::new());
            if read_only_outer {
                s.mutable_from = saved_len;
            }
            Self { saved_len, saved_mutable_from }
        })
    }
}

impl Drop for FrameGuard {
    fn drop(&mut self) {
        ARENAS.with_borrow_mut(|s| {
            s.owned.truncate(self.saved_len);
            s.mutable_from = self.saved_mutable_from;
        });
    }
}

/// Run `f` with a fresh arena on top of `owned`, detaching and returning that
/// arena on exit (used by `Module::compile_static`).
pub fn detached<T>(f: impl FnOnce() -> T) -> (T, DetachedArena) {
    struct DetachGuard {
        saved_len: usize,
        taken: Option<DetachedArena>,
    }
    impl Drop for DetachGuard {
        fn drop(&mut self) {
            if self.taken.is_none() {
                ARENAS.with_borrow_mut(|s| {
                    s.owned.truncate(self.saved_len);
                });
            }
        }
    }
    let saved_len = ARENAS.with_borrow_mut(|s| {
        let len = s.owned.len();
        s.owned.push(DetachedArena::new());
        len
    });
    let mut guard = DetachGuard { saved_len, taken: None };
    let res = f();
    let arena = ARENAS.with_borrow_mut(|s| {
        debug_assert_eq!(s.owned.len(), saved_len + 1);
        s.owned.pop().unwrap()
    });
    guard.taken = Some(arena);
    (res, guard.taken.take().unwrap())
}

/// Attach a detached arena to the active arena store (e.g. `Module::typecheck0_instance`).
pub fn attach(mut arena: DetachedArena) {
    arena.clear_places();
    ARENAS.with_borrow_mut(|s| s.owned.push(arena));
}

/// Snapshot all currently visible arenas into an immutable `Arc<ArenaSnapshot>`.
pub fn snapshot() -> Arc<ArenaSnapshot> {
    ARENAS.with_borrow(ArenaStore::snapshot)
}

/// Absorb child arenas returned from a parallel/module task into this thread's store.
pub(crate) fn absorb(mut arenas: SmallVec<[DetachedArena; 1]>) {
    if arenas.is_empty() {
        return;
    }
    for a in &mut arenas {
        a.clear_places();
    }
    ARENAS.with_borrow_mut(|s| {
        s.owned.extend(arenas);
    });
}

/// Set aside the thread's `ArenaStore` while running a stolen/child task.
pub(crate) struct StashedArenas(Option<ArenaStore>);

impl StashedArenas {
    pub(crate) fn take() -> Self {
        let prev = ARENAS.with_borrow_mut(|s| {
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
            ARENAS.with_borrow_mut(|s| *s = prev);
        }
    }
}

/// Run `f` inside an isolated arena store owning `owned` arenas with read-only
/// `parents` snapshot, optionally recording foreign writes. Returns the result,
/// the updated owned arenas (including any nested absorbed arenas), and any
/// recorded foreign writes.
pub(crate) fn in_store<T>(
    mut owned: SmallVec<[DetachedArena; 1]>,
    parents: Option<Arc<ArenaSnapshot>>,
    record_foreign: bool,
    f: impl FnOnce() -> T,
) -> (T, SmallVec<[DetachedArena; 1]>, SmallVec<[ForeignWrite; 4]>) {
    struct Restore(Option<ArenaStore>);
    impl Drop for Restore {
        fn drop(&mut self) {
            if let Some(prev) = self.0.take() {
                ARENAS.with_borrow_mut(|s| *s = prev);
            }
        }
    }
    for a in &mut owned {
        a.clear_places();
    }
    let prev = ARENAS.with_borrow_mut(|s| {
        mem::replace(
            s,
            ArenaStore {
                owned: owned.into_iter().collect(),
                mutable_from: 0,
                parents,
                recording_foreign: record_foreign,
                statement: None,
                foreign: SmallVec::new(),
                numbers: Numbers::default(),
                ground_epoch: 1,
                bind_epoch: 1,
                writes: 0,
            },
        )
    });
    let mut restore = Restore(Some(prev));
    let res = f();
    let (out_owned, out_foreign) = ARENAS.with_borrow_mut(|s| {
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
        Self(ARENAS.with_borrow_mut(|s| {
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
            ARENAS.with_borrow_mut(|s| s.statement = None);
        }
    }
}
