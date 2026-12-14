//! A reference's runtime form: an abstract value holding its cell, which
//! no number and no other type's value can pass for, and what keeps the
//! cell and the place it names alive while the reference does.

use crate::{
    AddrMap, AddrSet, BindId, LambdaId, abstract_value, list,
    stack::ensure_sufficient,
    typ::{Mutability, Type},
};
use anyhow::anyhow;
use bytes::{Buf, BufMut};
use netidx_core::pack::{Pack, PackError};
use netidx_value::{
    Abstract, FromValue, Value, abstract_type::AbstractWrapper, trace::Edge,
};
use nohash::{IntMap, IntSet};
use parking_lot::Mutex;
use poolshark::local::LPooled;
use smallvec::SmallVec;
use std::{
    cmp::Ordering,
    fmt,
    hash::{Hash, Hasher},
    mem,
    sync::LazyLock,
};
use triomphe::Arc;

/// The references alive in a runtime: a reference keeps its cell, and the
/// binding it names, until its last copy drops ([`Keep`]).
#[derive(Debug, Default)]
pub struct Lives(Mutex<LivesState>);

#[derive(Debug, Default)]
struct LivesState {
    /// Per binding a reference names, how many keeps name it.
    pins: IntMap<BindId, u32>,
    /// Per cell whose keep names a binding, that binding.
    targets: IntMap<BindId, BindId>,
    /// Bindings deleted while pinned: their values go with the last pin.
    orphaned: IntSet<BindId>,
    /// Per binding, the bindings it pins until it is released
    /// ([`Lives::hold`]).
    holds: IntMap<BindId, SmallVec<[BindId; 4]>>,
    /// Cells, and orphans unpinned, whose values may go.
    released: Vec<BindId>,
    /// Lambdas whose last live `Captures` dropped and whose JIT defs can be forgotten.
    dead_lambdas: Vec<LambdaId>,
    /// Orphans made or unpinned since the last collection.
    dirty: IntSet<BindId>,
    /// Cycles until an orphan a collection kept is looked at again, and
    /// the wait after that one, doubled at each collection that keeps
    /// one with nothing changed.
    countdown: u32,
    wait: u32,
}

impl LivesState {
    fn unpin(&mut self, t: BindId) {
        if let Some(n) = self.pins.get_mut(&t) {
            *n -= 1;
            if *n == 0 {
                self.pins.remove(&t);
                self.dirty.remove(&t);
                if self.orphaned.remove(&t) {
                    self.released.push(t);
                }
            } else if self.orphaned.contains(&t) {
                self.dirty.insert(t);
            }
        }
    }

    /// `holder` is gone: what it held is pinned by it no more.
    fn unhold(&mut self, holder: BindId) {
        if let Some(held) = self.holds.remove(&holder) {
            for id in held {
                self.unpin(id)
            }
        }
    }

    /// The keep of `cell` names `target`, in place of what it named.
    fn name(&mut self, cell: BindId, target: BindId) {
        let old = self.targets.insert(cell, target);
        if old != Some(target) {
            *self.pins.entry(target).or_default() += 1;
            if let Some(o) = old {
                self.unpin(o)
            }
        }
    }
}

impl Lives {
    /// What every reference value of the cell `cell`, naming `target`,
    /// shares: the last one to drop releases them.
    pub fn keep(lives: &Arc<Self>, cell: BindId, target: Option<BindId>) -> Arc<Keep> {
        Self::keep_typed(lives, cell, target, None)
    }

    /// Like [`Lives::keep`], also attaching the reference's static `(Mutability, Type)`
    /// so external admission checks can validate reference values without fail-open casts.
    pub fn keep_typed(
        lives: &Arc<Self>,
        cell: BindId,
        target: Option<BindId>,
        typ: Option<(Mutability, Type)>,
    ) -> Arc<Keep> {
        {
            let mut st = lives.0.lock();
            *st.pins.entry(cell).or_default() += 1;
            if let Some(t) = target {
                st.name(cell, t);
            }
        }
        Arc::new(Keep { cell, typ, lives: lives.clone() })
    }

    pub fn capture(lives: &Arc<Self>, ids: impl Iterator<Item = BindId>) -> Captures {
        Self::capture_inner(lives, None, ids)
    }

    /// Pin `ids` for closure `lambda`, recording `lambda` in [`Lives::dead_lambdas`]
    /// when the last reference to this `Captures` drops.
    pub fn capture_lambda(
        lives: &Arc<Self>,
        lambda: LambdaId,
        ids: impl Iterator<Item = BindId>,
    ) -> Captures {
        Self::capture_inner(lives, Some(lambda), ids)
    }

    fn capture_inner(
        lives: &Arc<Self>,
        lambda: Option<LambdaId>,
        ids: impl Iterator<Item = BindId>,
    ) -> Captures {
        let ids: Box<[BindId]> = ids.collect();
        let mut st = lives.0.lock();
        for id in &ids {
            *st.pins.entry(*id).or_default() += 1;
        }
        Captures { ids, lambda, lives: lives.clone() }
    }

    /// Drain every `LambdaId` whose last `Captures` dropped since the last call.
    pub fn dead_lambdas(&self, mut f: impl FnMut(LambdaId)) {
        let dead = {
            let mut st = self.0.lock();
            if st.dead_lambdas.is_empty() {
                return;
            }
            mem::take(&mut st.dead_lambdas)
        };
        for id in dead {
            f(id);
        }
    }

    /// `holder` pins `ids` as a function value pins its captures, until
    /// it is deleted with nothing naming it or released as an orphan: what
    /// a call through `holder` reaches that no value names.
    pub fn hold(&self, holder: BindId, ids: impl Iterator<Item = BindId>) {
        let mut st = self.0.lock();
        let st = &mut *st;
        let held = st.holds.entry(holder).or_default();
        for id in ids {
            *st.pins.entry(id).or_default() += 1;
            held.push(id)
        }
    }

    /// Whether the next [`Lives::collect`] looks at the orphans because
    /// one was made or lost a pin since the last.
    pub fn changed(&self) -> bool {
        let st = self.0.lock();
        !st.dirty.is_empty() && !st.orphaned.is_empty()
    }

    /// Whether a reference, a function value or a holder names `id`.
    pub fn pinned(&self, id: BindId) -> bool {
        self.0.lock().pins.contains_key(&id)
    }

    /// Whether `id` was deleted while still pinned (either still orphaned or
    /// awaiting its next-cycle release from `env.by_id`).
    pub fn is_deleted(&self, id: BindId) -> bool {
        let st = self.0.lock();
        st.orphaned.contains(&id) || st.released.contains(&id)
    }

    /// The binding `id` is deleted: true when a reference still names it,
    /// whose value then goes with the last such reference.
    pub fn orphan_if_pinned(&self, id: BindId) -> bool {
        let mut st = self.0.lock();
        let pinned = st.pins.contains_key(&id);
        if pinned {
            st.orphaned.insert(id);
            st.dirty.insert(id);
        } else {
            st.unhold(id)
        }
        pinned
    }

    /// Release the orphans nothing outside the orphans keeps: every pin
    /// of each is held by a reference or a function value that only
    /// orphans' values, and the cells such references own, hold. Run at a
    /// cycle's start, before [`Lives::released`]. `stored` hands its
    /// callback a binding's stored value, and `captures` the captures of a
    /// function value. An allocation whose owners are not all counted, a
    /// pin not found and anything an abstract this walk cannot read holds
    /// keep what they reach, so a collection only ever releases too little.
    /// What an orphan holds ([`Lives::hold`]) is pinned by that orphan.
    pub fn collect(
        &self,
        mut stored: impl FnMut(BindId, &mut dyn FnMut(&Value)),
        captures: impl Fn(&Abstract) -> Option<&Captures>,
    ) {
        let (dirty_sweep, seeds): (bool, LPooled<Vec<BindId>>) = {
            let mut st = self.0.lock();
            let st = &mut *st;
            // XCR claude for gemini: [bug/high] A reference cycle rooted in a deleted
            // `ByRef` cell's own stored value is never collected, leaking memory
            // without bound. `Lives::collect` returns immediately when `st.orphaned` is
            // empty and only seeds collection from orphaned bindings, while
            // `Lives::keep` never pins `cell` itself and `ByRef::delete` leaves a cell
            // with a live `Keep` unregistered when deleting the `&`. Two shapes leak
            // permanently: a chainless `&mut <expr>` cell holding a reference to itself
            // (`*r <- {next: r}`), and the mirror cell of `&x` (or `&a[i]`) over an
            // outliving outer binding `x` that temporarily held `{me: &x, ...}` and was
            // later overwritten. Pin `cell` in `Lives::keep` (unpinning in `Keep::drop`
            // and accounting for it in `Graph::keep`) and register `self.id` via
            // `Lives::orphan_if_pinned` in `ByRef::delete` after dropping `self.keep`
            // and `self.resident` so deleted cells become collection roots just like
            // orphaned bindings; probe:
            // design/review-2026-12-12/repro/t-rep-byref-cell-cycle-leak.py (x-refs-02)
            // 2026-12-13 gemini: Pinned cell in Lives::keep (unpinning in Keep::drop
            // and counting in Graph::keep), registered self.id via orphan_if_pinned in
            // ByRef::delete, and reset sweep backoff when a full sweep releases dead
            // orphans. Pin: graphix-types
            // reference::test::{deleted_chainless_cell_self_cycle_is_collected,deleted_mirror_cell_self_cycle_over_live_target_is_collected}
            // and graphix-tests
            // lang::orphans::{chainless_mut_cell_cycles_in_deleted_slots_are_collected,mirror_cell_cycles_over_live_binding_are_collected}.
            if st.orphaned.is_empty() {
                return;
            }
            if st.countdown == 0 {
                st.dirty.clear();
                (false, st.orphaned.iter().copied().collect())
            } else {
                st.countdown -= 1;
                if !st.dirty.is_empty() {
                    let mut seeds: LPooled<Vec<BindId>> = LPooled::take();
                    for id in st.dirty.drain() {
                        if st.orphaned.contains(&id) {
                            seeds.push(id);
                        }
                    }
                    if seeds.is_empty() {
                        return;
                    }
                    (true, seeds)
                } else {
                    return;
                }
            }
        };
        let mut g = Graph::default();
        let mut pending: LPooled<Vec<BindId>> = LPooled::take();
        let mut orphans: LPooled<Vec<(BindId, u32)>> = LPooled::take();
        let mut orphan_seen: IntSet<BindId> = IntSet::default();
        {
            let st = self.0.lock();
            for id in seeds.iter() {
                if st.orphaned.contains(id) && orphan_seen.insert(*id) {
                    orphans.push((*id, st.pins.get(id).copied().unwrap_or(0)));
                    pending.push(*id);
                }
            }
        }
        while let Some(id) = pending.pop() {
            g.walk_bind(
                id,
                &mut stored,
                &captures,
                self,
                &mut pending,
                &mut orphans,
                &mut orphan_seen,
            );
        }
        let live = g.live(&orphans);
        let mut st = self.0.lock();
        let mut released_any = false;
        for (id, _) in orphans.iter() {
            if !live.binds.contains(id) && st.orphaned.remove(id) {
                st.dirty.remove(id);
                st.released.push(*id);
                released_any = true;
            }
        }
        // the cells of the references collected: their values may hold the
        // references themselves, and go before the keeps do
        for (&id, &pins) in g.cells.iter() {
            if !live.binds.contains(&id)
                && !orphan_seen.contains(&id)
                && pins <= g.found.get(&id).copied().unwrap_or(0)
            {
                st.released.push(id);
                released_any = true;
            }
        }
        if st.orphaned.is_empty() {
            st.wait = 0;
            st.countdown = 0;
        } else if !dirty_sweep {
            st.wait = if released_any { 1 } else { (st.wait * 2).clamp(1, 1024) };
            st.countdown = st.wait;
        }
    }

    /// How many reference cells are alive: what a leak of them shows.
    #[doc(hidden)]
    pub fn cells(&self) -> usize {
        self.0.lock().targets.len()
    }

    /// The cells and orphaned bindings released since the last call, whose
    /// stored values may go; the lock is not held while `f` runs.
    pub fn released(&self, mut f: impl FnMut(BindId)) {
        loop {
            let released = {
                let mut st = self.0.lock();
                let released = mem::take(&mut st.released);
                released.iter().for_each(|id| st.unhold(*id));
                released
            };
            if released.is_empty() {
                break;
            }
            for id in released {
                f(id)
            }
        }
    }
}

/// The allocations under the orphans' values, for [`Lives::collect`].
#[derive(Default)]
struct Graph {
    allocs: AddrMap<Alloc>,
    /// Per binding walked (an orphan, or a cell a reference owns), the
    /// allocations its value holds.
    binds: IntMap<BindId, SmallVec<[usize; 2]>>,
    /// Per binding, how many distinct allocations and holders found pin
    /// it.
    found: IntMap<BindId, u32>,
    /// Per binding walked, the bindings it holds.
    holds: IntMap<BindId, SmallVec<[BindId; 4]>>,
    /// The cells of the keeps walked, with each cell's total pin count.
    cells: IntMap<BindId, u32>,
}

#[derive(Default)]
struct Alloc {
    strong: usize,
    /// Edges to it from what this walk reached.
    internal: usize,
    children: SmallVec<[usize; 2]>,
    /// The cells it owns (a keep's).
    owns: SmallVec<[BindId; 1]>,
    pins: SmallVec<[BindId; 1]>,
}

#[derive(Default)]
struct Live {
    allocs: AddrSet,
    binds: IntSet<BindId>,
}

fn follow_orphan(
    t: BindId,
    st: &LivesState,
    pending: &mut Vec<BindId>,
    orphans: &mut Vec<(BindId, u32)>,
    orphan_seen: &mut IntSet<BindId>,
) {
    if st.orphaned.contains(&t) && orphan_seen.insert(t) {
        orphans.push((t, st.pins.get(&t).copied().unwrap_or(0)));
        pending.push(t);
    }
}

impl Graph {
    fn walk_bind(
        &mut self,
        id: BindId,
        stored: &mut impl FnMut(BindId, &mut dyn FnMut(&Value)),
        captures: &impl Fn(&Abstract) -> Option<&Captures>,
        lives: &Lives,
        pending: &mut Vec<BindId>,
        orphans: &mut Vec<(BindId, u32)>,
        orphan_seen: &mut IntSet<BindId>,
    ) {
        if self.binds.contains_key(&id) {
            return;
        }
        self.binds.insert(id, SmallVec::new());
        {
            let st = lives.0.lock();
            if let Some(held) = st.holds.get(&id) {
                for t in held.iter() {
                    *self.found.entry(*t).or_default() += 1;
                    follow_orphan(*t, &st, pending, orphans, orphan_seen);
                }
                self.holds.insert(id, held.clone());
            }
        }
        stored(id, &mut |v| {
            let mut stack: LPooled<Vec<(Option<usize>, Edge<'_>)>> = LPooled::take();
            v.edges(|e| stack.push((None, e)));
            while let Some((parent, e)) = stack.pop() {
                let a = e.id();
                match parent {
                    None => self.binds.get_mut(&id).unwrap().push(a),
                    Some(p) => self.allocs.get_mut(&p).unwrap().children.push(a),
                }
                if let Some(n) = self.allocs.get_mut(&a) {
                    n.internal += 1;
                    continue;
                }
                let mut n = Alloc { strong: e.strong(), internal: 1, ..Alloc::default() };
                match e.as_abstract() {
                    None => e.children(|c| stack.push((Some(a), c))),
                    Some(abs) => {
                        if let Some(r) = abs.downcast_ref::<Reference>() {
                            if let Some(k) = &r._keep {
                                let kid = Arc::as_ptr(k) as usize;
                                n.children.push(kid);
                                self.keep(kid, k, lives, pending, orphans, orphan_seen);
                            }
                        } else if let Some(x) =
                            abs.downcast_ref::<abstract_value::GxAbstract>()
                        {
                            x.payload.edges(|c| stack.push((Some(a), c)));
                        } else if let Some(c) = captures(abs) {
                            n.pins.extend(c.ids.iter().copied());
                            let st = lives.0.lock();
                            for t in c.ids.iter() {
                                *self.found.entry(*t).or_default() += 1;
                                follow_orphan(*t, &st, pending, orphans, orphan_seen);
                            }
                        }
                    }
                }
                self.allocs.insert(a, n);
            }
        });
    }

    /// The keep `k` at address `kid`, reached once more.
    fn keep(
        &mut self,
        kid: usize,
        k: &Arc<Keep>,
        lives: &Lives,
        pending: &mut Vec<BindId>,
        orphans: &mut Vec<(BindId, u32)>,
        orphan_seen: &mut IntSet<BindId>,
    ) {
        if let Some(n) = self.allocs.get_mut(&kid) {
            n.internal += 1;
            return;
        }
        let mut n = Alloc { strong: Arc::count(k), internal: 1, ..Alloc::default() };
        n.owns.push(k.cell);
        n.pins.push(k.cell);
        *self.found.entry(k.cell).or_default() += 1;
        pending.push(k.cell);
        let st = lives.0.lock();
        self.cells.insert(k.cell, st.pins.get(&k.cell).copied().unwrap_or(0));
        follow_orphan(k.cell, &st, pending, orphans, orphan_seen);
        if let Some(t) = st.targets.get(&k.cell).copied() {
            n.pins.push(t);
            *self.found.entry(t).or_default() += 1;
            follow_orphan(t, &st, pending, orphans, orphan_seen);
        }
        self.allocs.insert(kid, n);
    }

    /// What something outside the walk keeps: an allocation with an
    /// uncounted owner, an orphan with an uncounted pin, and all they
    /// reach.
    fn live(&self, orphans: &[(BindId, u32)]) -> Live {
        enum Item {
            Alloc(usize),
            Bind(BindId),
        }
        let mut live = Live::default();
        let mut work: LPooled<Vec<Item>> = LPooled::take();
        for (a, n) in self.allocs.iter() {
            if n.strong > n.internal {
                work.push(Item::Alloc(*a))
            }
        }
        for (id, pins) in orphans
            .iter()
            .copied()
            .chain(self.cells.iter().map(|(&id, &pins)| (id, pins)))
        {
            if pins > self.found.get(&id).copied().unwrap_or(0) {
                work.push(Item::Bind(id))
            }
        }
        while let Some(i) = work.pop() {
            match i {
                Item::Alloc(a) => {
                    if live.allocs.insert(a)
                        && let Some(n) = self.allocs.get(&a)
                    {
                        work.extend(n.children.iter().map(|c| Item::Alloc(*c)));
                        work.extend(n.owns.iter().chain(&n.pins).map(|b| Item::Bind(*b)));
                    }
                }
                Item::Bind(b) => {
                    if live.binds.insert(b) {
                        let allocs = self.binds.get(&b).into_iter().flatten();
                        work.extend(allocs.map(|c| Item::Alloc(*c)));
                        let held = self.holds.get(&b).into_iter().flatten();
                        work.extend(held.map(|t| Item::Bind(*t)));
                    }
                }
            }
        }
        live
    }
}

#[derive(Debug)]
pub struct Captures {
    ids: Box<[BindId]>,
    lambda: Option<LambdaId>,
    lives: Arc<Lives>,
}

impl Drop for Captures {
    fn drop(&mut self) {
        let mut st = self.lives.0.lock();
        for id in &self.ids {
            st.unpin(*id);
        }
        if let Some(id) = self.lambda {
            st.dead_lambdas.push(id);
        }
    }
}

/// Shared by every reference value of one cell.
pub struct Keep {
    cell: BindId,
    typ: Option<(Mutability, Type)>,
    lives: Arc<Lives>,
}

impl Keep {
    /// The cell names `target` now, a place whose root moved: the keep
    /// pins it in place of the binding it named.
    pub fn retarget(&self, target: BindId) {
        self.lives.0.lock().name(self.cell, target)
    }
}

impl fmt::Debug for Keep {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.debug_struct("Keep").field("cell", &self.cell).finish()
    }
}

impl Drop for Keep {
    fn drop(&mut self) {
        let mut st = self.lives.0.lock();
        // XCR claude for gemini: [bug/high] `Keep::drop` unconditionally pushes
        // `self.cell` to `st.released` without checking `st.pins` (and the `g.cells`
        // release loop in `Lives::collect` has the same omission). When a chainless
        // `&<expr>` or `&mut <expr>` cell is deleted (e.g., by `fresh` restart or a
        // deleted collection slot) while a subplace reference derived from it (`&mut
        // (*r).x`, `&(*r).x`, `&*r`) has escaped and pins `r.id` via `RefPath::At` and
        // `LivesState::name`, `ExecCtx::release_references` frees the cell's
        // `env.by_id` and `rt.store` entries while the subplace reference is still
        // live. Subsequent writes through the escaped place reference are dropped ("its
        // root has no value"), reads return bottom or stay stuck on the stale value,
        // and debugger runs diverge from standalone runs because the debugger log keeps
        // `r`'s `Keep` alive. Unpin `st.targets.remove(&self.cell)` first, push
        // `self.cell` to `st.released` only when `!st.pins.contains_key(&self.cell)`
        // (otherwise insert it into `st.orphaned` and `st.dirty`), and apply the same
        // pin guard to `g.cells` in `Lives::collect`; probe:
        // design/review-2026-12-12/repro/x-refs-place-in-cell-released.gx (x-refs-01)
        // 2026-12-13 gemini: Guarded cell release in Keep::drop and Lives::collect
        // g.cells on remaining pins so a deleted chainless cell stays orphaned while
        // derived subplace references still pin it. Pin: graphix-types
        // reference::test::keep_drop_orphans_cell_while_derived_subplace_pins_it and
        // graphix-tests
        // lang::byref::escaped_subplace_of_deleted_chainless_mut_cell_stays_live.
        let target = st.targets.remove(&self.cell);
        if target == Some(self.cell) {
            st.unpin(self.cell);
        }
        let was_orphaned = st.orphaned.contains(&self.cell);
        st.unpin(self.cell);
        if !was_orphaned {
            if st.pins.contains_key(&self.cell) {
                st.orphaned.insert(self.cell);
                st.dirty.insert(self.cell);
            } else {
                st.released.push(self.cell);
            }
        }
        if let Some(t) = target
            && t != self.cell
        {
            st.unpin(t);
        }
    }
}

/// A reference, known by its cell; one minted by a `&` keeps the cell and
/// what it names alive.
#[derive(Clone)]
struct Reference {
    cell: BindId,
    _keep: Option<Arc<Keep>>,
}

impl Reference {
    fn new(cell: BindId, keep: Option<Arc<Keep>>) -> Self {
        Self { cell, _keep: keep }
    }
}

impl PartialEq for Reference {
    fn eq(&self, other: &Self) -> bool {
        self.cell == other.cell
    }
}

impl Eq for Reference {}

impl PartialOrd for Reference {
    fn partial_cmp(&self, other: &Self) -> Option<Ordering> {
        Some(self.cmp(other))
    }
}

impl Ord for Reference {
    fn cmp(&self, other: &Self) -> Ordering {
        self.cell.cmp(&other.cell)
    }
}

impl Hash for Reference {
    fn hash<H: Hasher>(&self, state: &mut H) {
        self.cell.hash(state)
    }
}

impl fmt::Debug for Reference {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "&ref")
    }
}

impl Pack for Reference {
    fn encoded_len(&self) -> usize {
        self.cell.encoded_len()
    }

    fn encode(&self, buf: &mut impl BufMut) -> Result<(), PackError> {
        self.cell.encode(buf)
    }

    /// Data never carries a reference, so bytes holding one are forged or
    /// stale: only an image session reads them.
    fn decode(buf: &mut impl Buf) -> Result<Self, PackError> {
        if !crate::ids::in_session() {
            return Err(PackError::InvalidFormat);
        }
        Ok(Reference::new(BindId::decode(buf)?, None))
    }
}

static WRAPPER: LazyLock<AbstractWrapper<Reference>> = LazyLock::new(|| {
    let id = uuid::Uuid::from_bytes([
        0x3e, 0x71, 0x0a, 0xd4, 0x5c, 0x28, 0x4f, 0x9b, 0x86, 0x1e, 0xb2, 0x47, 0x0d,
        0x93, 0xe6, 0x5a,
    ]);
    Abstract::register::<Reference>(id).expect("failed to register Reference")
});

/// Register the wrapper with netidx before any value decodes: a value
/// read before the first reference is made must still downcast.
#[doc(hidden)]
pub fn register() {
    LazyLock::force(&WRAPPER);
}

/// The reference whose cell is `cell`, kept alive by `keep`.
pub fn reference(cell: BindId, keep: Option<Arc<Keep>>) -> Value {
    WRAPPER.wrap(Reference::new(cell, keep))
}

/// The cell of `v`, if `v` is a reference.
pub fn cell(v: &Value) -> Option<BindId> {
    match v {
        Value::Abstract(a) => a.downcast_ref::<Reference>().map(|r| r.cell),
        _ => None,
    }
}

/// The static `(Mutability, &Type)` carried by `v`'s `Keep`, if `v` is a live
/// reference minted with type metadata.
pub fn ref_type(v: &Value) -> Option<(Mutability, &Type)> {
    match v {
        Value::Abstract(a) => a
            .downcast_ref::<Reference>()
            .and_then(|r| r._keep.as_ref())
            .and_then(|k| k.typ.as_ref())
            .map(|(m, t)| (*m, t)),
        _ => None,
    }
}

#[cfg(test)]
mod test {
    use super::*;

    #[test]
    fn captures_release_orphans_after_the_last_owner() {
        let lives = Arc::new(Lives::default());
        let id = BindId::new();
        let first = Lives::capture(&lives, [id].into_iter());
        let last = Lives::capture(&lives, [id].into_iter());
        assert!(lives.orphan_if_pinned(id));
        drop(first);
        lives.released(|_| panic!("a capture still owns the binding"));
        drop(last);
        let mut released = 0;
        lives.released(|got| {
            assert_eq!(got, id);
            released += 1;
        });
        assert_eq!(released, 1);
    }

    #[test]
    fn a_holder_pins_what_it_holds_until_it_goes() {
        let lives = Arc::new(Lives::default());
        let (holder, held) = (BindId::new(), BindId::new());
        let named = Lives::capture(&lives, [holder].into_iter());
        lives.hold(holder, [held].into_iter());
        assert!(lives.orphan_if_pinned(holder));
        assert!(lives.orphan_if_pinned(held));
        lives.collect(|_, _| (), |_| None);
        lives.released(|_| panic!("a function still names the holder"));
        drop(named);
        let mut released = Vec::new();
        lives.released(|id| released.push(id));
        assert_eq!(released, [holder, held]);
        assert!(!lives.pinned(held));
    }

    #[test]
    fn orphans_that_hold_each_other_are_collected() {
        let lives = Arc::new(Lives::default());
        let (holder, held, other) = (BindId::new(), BindId::new(), BindId::new());
        // `held` holds `holder` back, as a default that calls its own
        // trait's dispatcher does
        lives.hold(holder, [held, other].into_iter());
        lives.hold(held, [holder].into_iter());
        assert!(lives.orphan_if_pinned(holder));
        assert!(lives.orphan_if_pinned(held));
        lives.collect(|_, _| (), |_| None);
        let mut released = Vec::new();
        lives.released(|id| released.push(id));
        released.sort();
        let mut want = [holder, held];
        want.sort();
        assert_eq!(released, want);
        assert!(!lives.pinned(other));
    }

    #[test]
    fn a_holder_deleted_with_nothing_naming_it_holds_nothing() {
        let lives = Arc::new(Lives::default());
        let (holder, held) = (BindId::new(), BindId::new());
        let named = Lives::capture(&lives, [holder].into_iter());
        lives.hold(holder, [held].into_iter());
        drop(named);
        assert!(!lives.orphan_if_pinned(holder));
        assert!(!lives.pinned(held));
    }

    #[test]
    fn reference_decodes_only_under_an_image() {
        let mut buf = Vec::new();
        Reference::new(BindId::new(), None).encode(&mut buf).unwrap();
        assert!(matches!(
            Reference::decode(&mut &buf[..]),
            Err(PackError::InvalidFormat)
        ));
    }

    #[test]
    fn a_retargeted_keep_pins_its_new_binding_alone() {
        let lives = Arc::new(Lives::default());
        let (cell, a, b) = (BindId::new(), BindId::new(), BindId::new());
        let keep = Lives::keep(&lives, cell, Some(a));
        keep.retarget(b);
        let mut released = Vec::new();
        assert!(!lives.orphan_if_pinned(a));
        assert!(lives.orphan_if_pinned(b));
        lives.released(|id| released.push(id));
        assert!(released.is_empty());
        drop(keep);
        lives.released(|id| released.push(id));
        assert_eq!(released, [cell, b]);
    }

    #[test]
    fn dirty_collect_skips_unrelated_standing_orphan_and_follows_cycles() {
        let lives = Arc::new(Lives::default());
        // standing orphan `s` kept alive by an external keep
        let (s_cell, s_bind) = (BindId::new(), BindId::new());
        let s_ext = Lives::keep(&lives, s_cell, Some(s_bind));
        assert!(lives.orphan_if_pinned(s_bind));
        let mut walked = Vec::new();
        lives.collect(|id, _| walked.push(id), |_| None);
        assert_eq!(walked, [s_bind]);
        // now make an unrelated self-referencing dead orphan `a`: collect must
        // walk `a` (and its cell) without touching `s_bind`
        let (a_cell, a_bind) = (BindId::new(), BindId::new());
        let a_ref = reference(a_cell, Some(Lives::keep(&lives, a_cell, Some(a_bind))));
        assert!(lives.orphan_if_pinned(a_bind));
        walked.clear();
        lives.collect(
            |id, f| {
                walked.push(id);
                if id == a_bind {
                    f(&a_ref);
                }
            },
            |_| None,
        );
        assert!(
            !walked.contains(&s_bind),
            "unrelated standing orphan walked: {walked:?}"
        );
        assert!(walked.contains(&a_bind));
        let mut released = Vec::new();
        lives.released(|id| released.push(id));
        assert!(released.contains(&a_bind));
        assert!(!released.contains(&s_bind));
        // a dirty orphan `b` pointing into standing orphan `c` (cycle b <-> c)
        // follows the pin into `c` and collects both
        let (b_cell, b_bind, c_cell, c_bind) =
            (BindId::new(), BindId::new(), BindId::new(), BindId::new());
        let b_to_c = reference(c_cell, Some(Lives::keep(&lives, c_cell, Some(c_bind))));
        let c_to_b = reference(b_cell, Some(Lives::keep(&lives, b_cell, Some(b_bind))));
        let ext_b = Lives::keep(&lives, BindId::new(), Some(b_bind));
        assert!(lives.orphan_if_pinned(c_bind));
        assert!(lives.orphan_if_pinned(b_bind));
        lives.collect(
            |id, f| {
                if id == b_bind {
                    f(&b_to_c);
                } else if id == c_bind {
                    f(&c_to_b);
                }
            },
            |_| None,
        );
        // both kept while ext_b lives; dropping ext_b marks only b_bind dirty
        drop(ext_b);
        walked.clear();
        lives.collect(
            |id, f| {
                walked.push(id);
                if id == b_bind {
                    f(&b_to_c);
                } else if id == c_bind {
                    f(&c_to_b);
                }
            },
            |_| None,
        );
        assert!(!walked.contains(&s_bind), "standing orphan walked: {walked:?}");
        released.clear();
        lives.released(|id| released.push(id));
        assert!(released.contains(&b_bind) && released.contains(&c_bind));
        drop(s_ext);
    }

    #[test]
    fn steady_dirty_orphans_do_not_starve_full_sweep() {
        let lives = Arc::new(Lives::default());
        // Standing orphan so wait backs off above 1.
        let (s_cell, s_bind) = (BindId::new(), BindId::new());
        let s_ext = Lives::keep(&lives, s_cell, Some(s_bind));
        assert!(lives.orphan_if_pinned(s_bind));
        for _ in 0..8 {
            lives.collect(|_, _| (), |_| None);
        }
        // Self-referencing orphan cycle whose external Arc<Keep> will drop
        // (strong count 2 -> 1) without running Keep::drop / unpin.
        let (c_cell, c_bind) = (BindId::new(), BindId::new());
        let c_keep = Lives::keep(&lives, c_cell, Some(c_bind));
        let c_ref = reference(c_cell, Some(c_keep.clone()));
        assert!(lives.orphan_if_pinned(c_bind));
        lives.collect(
            |id, f| {
                if id == c_bind {
                    f(&c_ref);
                }
            },
            |_| None,
        );
        // Drop external keep: c_bind is now dead but not marked dirty.
        drop(c_keep);
        let mut collected = false;
        for _ in 0..2048 {
            // Steady unrelated live dirty orphan every cycle.
            let (t_cell, t_bind) = (BindId::new(), BindId::new());
            let t_ext = Lives::keep(&lives, t_cell, Some(t_bind));
            assert!(lives.orphan_if_pinned(t_bind));
            lives.collect(
                |id, f| {
                    if id == c_bind {
                        f(&c_ref);
                    }
                },
                |_| None,
            );
            drop(t_ext);
            lives.released(|id| {
                if id == c_bind {
                    collected = true;
                }
            });
            if collected {
                break;
            }
        }
        assert!(collected, "dead orphan cycle was starved by steady dirty orphans");
        drop(s_ext);
    }

    #[test]
    fn keep_drop_orphans_cell_while_derived_subplace_pins_it() {
        let lives = Arc::new(Lives::default());
        let (root_cell, sub_cell) = (BindId::new(), BindId::new());
        let root_keep = Lives::keep(&lives, root_cell, None);
        let sub_keep = Lives::keep(&lives, sub_cell, Some(root_cell));
        drop(root_keep);
        assert!(lives.pinned(root_cell));
        assert!(lives.is_deleted(root_cell));
        let mut released = Vec::new();
        lives.released(|id| released.push(id));
        assert!(
            released.is_empty(),
            "root_cell released while sub_cell pinned it: {released:?}"
        );
        drop(sub_keep);
        lives.released(|id| released.push(id));
        assert!(released.contains(&sub_cell));
        assert!(released.contains(&root_cell));
    }

    #[test]
    fn deleted_chainless_cell_self_cycle_is_collected() {
        let lives = Arc::new(Lives::default());
        let cell = BindId::new();
        let keep = Lives::keep(&lives, cell, None);
        let stored = reference(cell, Some(keep));
        assert!(lives.orphan_if_pinned(cell));
        lives.collect(
            |id, f| {
                if id == cell {
                    f(&stored);
                }
            },
            |_| None,
        );
        let mut released = Vec::new();
        lives.released(|id| released.push(id));
        assert_eq!(released, [cell]);
        drop(stored);
    }

    #[test]
    fn deleted_mirror_cell_self_cycle_over_live_target_is_collected() {
        let lives = Arc::new(Lives::default());
        let (cell, target) = (BindId::new(), BindId::new());
        let keep = Lives::keep(&lives, cell, Some(target));
        let stored = reference(cell, Some(keep));
        assert!(lives.orphan_if_pinned(cell));
        lives.collect(
            |id, f| {
                if id == cell {
                    f(&stored);
                }
            },
            |_| None,
        );
        let mut released = Vec::new();
        lives.released(|id| released.push(id));
        assert_eq!(released, [cell]);
        assert!(!released.contains(&target));
        drop(stored);
        assert!(!lives.pinned(target));
    }
}

/// A reference read as its cell.
impl FromValue for BindId {
    fn from_value(v: Value) -> anyhow::Result<Self> {
        cell(&v)
            .ok_or_else(|| anyhow!("expected a reference, got {}", crate::typ::Naked(&v)))
    }
}

#[cfg(test)]
thread_local! {
    pub(crate) static ORDER_CHECKS: std::cell::Cell<usize> = const { std::cell::Cell::new(0) };
}

/// Whether ordering this value can reach a reference outside an `Ord` implementation.
/// The caller lends its core-trait hooks.
pub fn orderable(v: &Value) -> bool {
    #[cfg(test)]
    ORDER_CHECKS.set(ORDER_CHECKS.get() + 1);
    ensure_sufficient(|| {
        if cell(v).is_some() {
            return false;
        }
        if let Some(g) = abstract_value::get(v) {
            return g.has_order_impl() || orderable(&g.payload);
        }
        if list::split(v).is_some() {
            return list::Iter::new(v.clone()).all(|v| orderable(&v));
        }
        match v {
            Value::Array(a) => a.iter().all(orderable),
            Value::Map(m) => m.into_iter().all(|(k, v)| orderable(k) && orderable(v)),
            Value::Error(e) => orderable(e),
            _ => true,
        }
    })
}

#[cfg(test)]
mod order_check_test {
    use super::*;
    use crate::{env::Env, typ::Type};

    #[test]
    fn typed_map_cast_skips_reference_walk() {
        let env = Env::default();
        let target = Type::map(
            Type::Primitive(netidx_value::Typ::I64.into()),
            Type::Primitive(netidx_value::Typ::I64.into()),
        );
        let value = Value::Map([(Value::I64(1), Value::I64(2))].into_iter().collect());
        ORDER_CHECKS.set(0);
        assert_eq!(target.cast_value(&env, value.clone()), value);
        assert_eq!(ORDER_CHECKS.get(), 0);
    }
}
