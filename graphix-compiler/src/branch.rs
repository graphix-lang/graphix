//! What a branch of a cycle's update pass sees of the shared state, and
//! how a forked branch's view merges back (`design/parallel_eval.md` §4).
//!
//! A forked branch reads its parent's state frozen and writes deltas
//! and logs of its own; its parent links are raw pointers, valid because
//! a parent is suspended in the join until both of its branches return.

use crate::{
    BindId, CompileCtx, CustomBuiltinType, Event, ExecCtx, Node, TagValue,
    cost::{self, ForkSite, Meter, Parts, Plan, SlotPlan, SlotSite},
    env::{self, Map},
    expr::{Expr, ExprId},
    node::{
        callsite::CallNode,
        coretraits::{self, BranchSites, CoreHookSites},
        place::{Path, RefPath},
    },
    prune::{BoundaryRef, Reader},
    typ::tvar::TaskContext,
};
use futures::channel::mpsc;
use graphix_types::{
    eval_pool::EvalPool,
    stack::{
        Control, ParMode, PruneMode, eval_threads, with_control, with_current_control,
    },
};
use netidx_value::Value;
use nohash::{IntMap, IntSet};
use parking_lot::Mutex;
use poolshark::{global::GPooled, local::LPooled};
use smallvec::SmallVec;
use std::{
    future::Future,
    mem,
    ops::{Deref, DerefMut},
    pin::Pin,
    sync::atomic::{AtomicUsize, Ordering},
    time::Duration,
};
use triomphe::Arc;

type BoxFuture<T> = Pin<Box<dyn Future<Output = T> + Send + 'static>>;

/// The cycle a store entry was last delivered (fired or moved), or
/// [`Self::NEVER`] for a quiet standing entry that has never been delivered.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct Stamp(u64);

impl Stamp {
    pub const NEVER: Self = Self(u64::MAX);

    #[inline]
    pub const fn at(cycle: u64) -> Self {
        Self(cycle)
    }

    #[inline]
    pub const fn cycle(self) -> Option<u64> {
        if self.0 == u64::MAX { None } else { Some(self.0) }
    }

    #[inline]
    pub const fn delivered_in(self, cycle: u64) -> bool {
        self.0 == cycle
    }

    #[inline]
    pub const fn delivered_since(self, cycle: u64) -> bool {
        self.0 != u64::MAX && self.0 >= cycle
    }

    #[inline]
    pub const fn delivered_after(self, cycle: u64) -> bool {
        self.0 != u64::MAX && self.0 > cycle
    }
}

/// The value of a store entry; `None` for a bottom or no entry.
pub(crate) fn stored_value(e: Option<&(TagValue, Stamp)>) -> Option<Value> {
    e.and_then(
        |(tv, _)| if tv.tag().is_bottom() { None } else { Some(tv.value_cloned()) },
    )
}

/// The stamp of a standing entry replacing `e` in `cycle`: a standing
/// entry is no delivery, so it keeps the stamp of the last one from an
/// earlier cycle, else [`Stamp::NEVER`], which no same-cycle reader sees
/// as delivered and no catch-up scope takes for a fire.
pub(crate) fn standing_stamp(e: Option<&(TagValue, Stamp)>, cycle: u64) -> Stamp {
    match e {
        Some((_, stamp)) if !stamp.delivered_in(cycle) => *stamp,
        _ => Stamp::NEVER,
    }
}

/// The bindings that are another binding's variable at run time: from
/// its interface's join, the binding implementing a `val` is the val's
/// ([`crate::StaticCallees::join`]). Every read, delivery, store entry,
/// registration and waiting write of either is the val's.
#[derive(Clone)]
pub struct VarAliases {
    /// The smallest and the largest alias, so most ids are none by two
    /// compares; with no aliases `lo > hi`.
    lo: u64,
    hi: u64,
    /// The filter of `aliases`, shared across tables that set no new bit, so
    /// an id between `lo` and `hi` that is none is answered without probing
    /// the map.
    filter: Option<Arc<Filter>>,
    aliases: Option<Arc<Aliases>>,
    /// The count of the compile's joins and unjoins these hold
    /// ([`crate::StaticCallees::aliases_after`]): each view of the
    /// runtime asks for what changed since its own table's.
    read_at: u64,
    /// The map of a table these took in whole, every pair of which these
    /// hold: the next table of the same lineage differs from it only by
    /// what its steps changed.
    took: Option<Map<BindId, BindId>>,
}

impl Default for VarAliases {
    fn default() -> Self {
        Self { lo: u64::MAX, hi: 0, filter: None, aliases: None, read_at: 0, took: None }
    }
}

impl std::fmt::Debug for VarAliases {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_map().entries(self.aliases.iter().flat_map(|a| a.map.iter())).finish()
    }
}

/// The variable a binding names at run time ([`VarAliases::var_of`]):
/// the runtime's store, readers and event are keyed by it.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct Var(BindId);

impl nohash::IsEnabled for Var {}

impl Var {
    pub fn id(self) -> BindId {
        self.0
    }
}

/// The aliases and the table they were made from.
struct Aliases {
    /// How many ids the filter has whose aliases went; past the map's
    /// size the filter is built again.
    stale: usize,
    /// Never empty: a table with no aliases has no `Aliases`.
    map: Map<BindId, BindId>,
    made_from: Option<MadeFrom>,
}

/// The map of the table a table was made from, and the pairs of it the
/// table lacks.
struct MadeFrom {
    map: Map<BindId, BindId>,
    lacked: Box<[(BindId, BindId)]>,
}

const FILTER_WORDS: usize = 1024;

type Filter = [u64; FILTER_WORDS];

#[inline]
fn filter_bit(id: BindId) -> (usize, u64) {
    let h = id.inner() as usize % (FILTER_WORDS * 64);
    (h / 64, 1 << (h % 64))
}

impl VarAliases {
    #[doc(hidden)]
    pub fn new(map: IntMap<BindId, BindId>, read_at: u64) -> Self {
        Self::built(map.into_iter().collect(), None, read_at)
    }

    /// The table of `map`, its filter built for it.
    fn built(
        map: Map<BindId, BindId>,
        made_from: Option<MadeFrom>,
        read_at: u64,
    ) -> Self {
        if map.is_empty() {
            return Self { read_at, ..Self::default() };
        }
        let (mut lo, mut hi) = (u64::MAX, 0);
        let mut filter = Arc::new([0u64; FILTER_WORDS]);
        let words = Arc::get_mut(&mut filter).expect("a new filter");
        for (id, _) in map.iter() {
            lo = lo.min(id.inner());
            hi = hi.max(id.inner());
            let (w, b) = filter_bit(*id);
            words[w] |= b
        }
        Self::of(filter, Aliases { stale: 0, map, made_from }, lo, hi, read_at)
    }

    fn of(filter: Arc<Filter>, aliases: Aliases, lo: u64, hi: u64, read_at: u64) -> Self {
        Self {
            lo,
            hi,
            filter: Some(filter),
            aliases: Some(Arc::new(aliases)),
            read_at,
            took: None,
        }
    }

    pub(crate) fn read_at(&self) -> u64 {
        self.read_at
    }

    /// The variable `id` names.
    #[inline(always)]
    pub fn var_of(&self, id: BindId) -> Var {
        let n = id.inner();
        if n < self.lo || n > self.hi {
            return Var(id);
        }
        let Some(filter) = &self.filter else {
            return Var(id);
        };
        let (w, b) = filter_bit(id);
        if filter[w] & b == 0 { Var(id) } else { self.var_listed(id) }
    }

    /// The id of the variable `id` names.
    #[inline(always)]
    pub fn var(&self, id: BindId) -> BindId {
        self.var_of(id).0
    }

    #[inline(never)]
    fn var_listed(&self, id: BindId) -> Var {
        Var(self.listed(id).unwrap_or(id))
    }

    /// The variable `id` names, where it is another's.
    fn listed(&self, id: BindId) -> Option<BindId> {
        self.aliases.as_ref().and_then(|a| a.map.get(&id).copied())
    }

    /// These with each id of `changes` another's variable or, given
    /// `None`, none, read at `read_at`. An id comes once, unless each of
    /// its changes is to none.
    pub(crate) fn updated(
        &self,
        changes: impl IntoIterator<Item = (BindId, Option<BindId>)>,
        read_at: u64,
    ) -> Self {
        let from = self.aliases.as_deref();
        let prev = from.map_or_else(Map::default, |a| a.map.clone());
        let mut map = prev.clone();
        let mut added: LPooled<Vec<BindId>> = LPooled::take();
        let mut left: LPooled<Vec<(BindId, BindId)>> = LPooled::take();
        for (id, to) in changes {
            match to {
                Some(to) if map.get(&id) != Some(&to) => {
                    map.insert_cow(id, to);
                    added.push(id)
                }
                Some(_) => (),
                None => left.extend(map.remove_cow(&id).map(|was| (id, was))),
            }
        }
        if added.is_empty() && left.is_empty() {
            return Self { read_at, ..self.clone() };
        }
        let stale = from.map_or(0, |a| a.stale) + left.len();
        let made_from = Some(MadeFrom { map: prev, lacked: Box::from(&left[..]) });
        let Some((_, prev_filter)) =
            from.zip(self.filter.as_ref()).filter(|_| stale <= map.len())
        else {
            return Self::built(map, made_from, read_at);
        };
        let (mut lo, mut hi) = (self.lo, self.hi);
        let mut filter = prev_filter.clone();
        for id in added.iter() {
            lo = lo.min(id.inner());
            hi = hi.max(id.inner());
            let (w, b) = filter_bit(*id);
            if filter[w] & b == 0 {
                Arc::make_mut(&mut filter)[w] |= b
            }
        }
        Self::of(filter, Aliases { stale, map, made_from }, lo, hi, read_at)
    }

    /// How `later` was made from these, where it was.
    fn step_to<'a>(&self, later: &'a Self) -> Option<&'a MadeFrom> {
        let mine = self.aliases.as_deref()?;
        let from = later.aliases.as_deref()?.made_from.as_ref()?;
        from.map.ptr_eq(&mine.map).then_some(from)
    }

    /// Each pair of these outside the subtrees their map shares with
    /// `other`'s that `other` does not hold in its place
    /// ([`env::each_unshared`]): among them is every pair `other` lacks or
    /// names another variable for.
    fn each_unshared(&self, other: &Self, f: impl FnMut(BindId, BindId)) {
        let none = Map::default();
        let theirs = other.aliases.as_deref().map_or(&none, |a| &a.map);
        self.each_unshared_of(theirs, f)
    }

    /// [`Self::each_unshared`] against the map `theirs`.
    fn each_unshared_of(
        &self,
        theirs: &Map<BindId, BindId>,
        mut f: impl FnMut(BindId, BindId),
    ) {
        let Some(mine) = self.aliases.as_deref() else { return };
        env::each_unshared(&mine.map, theirs, |inner, outer| f(*inner, *outer))
    }

    /// Each pair of these that `later` may lack: where `later` was made
    /// from these, the pairs it lacks of them, else
    /// [`Self::each_unshared`]'s.
    pub(crate) fn maybe_lacked(&self, later: &Self, mut f: impl FnMut(BindId, BindId)) {
        match self.step_to(later) {
            Some(from) => from.lacked.iter().for_each(|(inner, outer)| f(*inner, *outer)),
            None => self.each_unshared(later, f),
        }
    }

    /// These with every alias of `kept` they lack: these over `kept`,
    /// built on whichever of the two has the fewer pairs to visit. Where
    /// `kept` took in an earlier table of these' lineage in whole, only
    /// the pairs these differ from it by can be ones `kept` lacks.
    fn with_kept(&self, kept: &Self) -> Self {
        self.with_kept_counting(kept).0
    }

    /// [`Self::with_kept`], and how many pairs it visited.
    fn with_kept_counting(&self, kept: &Self) -> (Self, usize) {
        if self.same(kept) {
            return (self.clone(), 0);
        }
        let mut add: LPooled<Vec<(BindId, BindId)>> = LPooled::take();
        let mut visited = 0;
        let base = if kept.step_to(self).is_none() && self.len() < kept.len() {
            let none = Map::default();
            let against = kept.took.as_ref().unwrap_or(match kept.aliases.as_deref() {
                Some(a) => &a.map,
                None => &none,
            });
            self.each_unshared_of(against, |inner, outer| {
                visited += 1;
                if kept.listed(inner) != Some(outer) {
                    add.push((inner, outer))
                }
            });
            kept
        } else {
            kept.maybe_lacked(self, |inner, outer| {
                visited += 1;
                if self.listed(inner).is_none() {
                    add.push((inner, outer))
                }
            });
            self
        };
        let mut taken = base.updated(
            add.iter().map(|(inner, outer)| (*inner, Some(*outer))),
            self.read_at,
        );
        if let Some(mine) = self.aliases.as_deref() {
            taken.took = Some(mine.map.clone())
        }
        (taken, visited)
    }

    /// Take in the table of a branch forked from these: its aliases, and
    /// every one of these it lacks, read at the later of the two.
    pub(crate) fn absorb(&mut self, child: &Self) {
        let read_at = self.read_at.max(child.read_at);
        if !self.same(child) {
            *self = child.with_kept(self)
        }
        self.read_at = read_at
    }

    /// These without `ids`.
    fn without(&self, ids: &[BindId]) -> Self {
        self.updated(ids.iter().map(|id| (*id, None)), self.read_at)
    }

    /// Whether these were read before `other` was: the runtime keeps the
    /// later reading of two.
    pub fn older_than(&self, other: &Self) -> bool {
        self.read_at < other.read_at
    }

    /// Each binding these name another's variable that `later` does not,
    /// with that variable: its join went.
    pub fn each_left(&self, later: &Self, mut f: impl FnMut(BindId, BindId)) {
        if self.same(later) {
            return;
        }
        self.maybe_lacked(later, |inner, outer| {
            if later.var(inner) == inner {
                f(inner, outer)
            }
        })
    }

    /// How many bindings are another's variable.
    #[doc(hidden)]
    pub fn len(&self) -> usize {
        self.aliases.as_ref().map_or(0, |a| a.map.len())
    }

    pub(crate) fn same(&self, other: &Self) -> bool {
        match (&self.aliases, &other.aliases) {
            (None, None) => true,
            (Some(a), Some(b)) => Arc::ptr_eq(a, b),
            _ => false,
        }
    }
}

/// A runtime call a forked branch made, replayed into its parent at the
/// merge in the order the branch made it.
enum RtOp {
    RefVar(BindId, Reader),
    UnrefVar(BindId, Reader),
    SetVar(BindId, Value),
    SetLevel(BindId, Value),
    PatchVar(BindId, Path, Value, Option<Arc<Expr>>),
    PatchLevel(BindId, Path, Value),
    NotifySet(Var),
    Late(Var, TagValue, Reader),
    LatePoller(ExprId, BoundaryRef),
    Produced(Var),
    ForgetWrites(BindId),
    SetTimer(BindId, Duration),
    CancelTimer(BindId),
    Spawn(BoxFuture<(BindId, Box<dyn CustomBuiltinType>)>),
    SpawnVar(BoxFuture<(BindId, Value)>),
    Watch(mpsc::Receiver<GPooled<Vec<(BindId, Box<dyn CustomBuiltinType>)>>>),
    WatchVar(mpsc::Receiver<GPooled<Vec<(BindId, Value)>>>),
    SetAliases(VarAliases),
}

impl RtOp {
    /// The runtime call this op makes, unless it only registers or
    /// drops a reader.
    fn effect(&self) -> Option<&'static str> {
        Some(match self {
            RtOp::RefVar(..) | RtOp::UnrefVar(..) | RtOp::SetAliases(_) => return None,
            RtOp::SetVar(..) => "set_var",
            RtOp::SetLevel(..) => "set_level",
            RtOp::PatchVar(..) => "patch_var",
            RtOp::PatchLevel(..) => "patch_level",
            RtOp::NotifySet(..) => "notify_set",
            RtOp::Late(..) => "late",
            RtOp::LatePoller(..) => "late_poller",
            RtOp::Produced(..) => "produced",
            RtOp::ForgetWrites(..) => "forget_writes",
            RtOp::SetTimer(..) => "set_timer",
            RtOp::CancelTimer(..) => "cancel_timer",
            RtOp::Spawn(..) => "spawn",
            RtOp::SpawnVar(..) => "spawn_var",
            RtOp::Watch(..) => "watch",
            RtOp::WatchVar(..) => "watch_var",
        })
    }
}

type ReaderDeltas = IntMap<BindId, SmallVec<[(Reader, i32); 2]>>;

fn add_reader_delta(map: &mut ReaderDeltas, key: BindId, r: Reader, delta: i32) {
    if delta == 0 {
        return;
    }
    let list = map.entry(key).or_default();
    if let Some(pos) = list.iter().position(|(x, _)| *x == r) {
        list[pos].1 += delta;
        if list[pos].1 == 0 {
            list.swap_remove(pos);
        }
    } else {
        list.push((r, delta));
    }
    if list.is_empty() {
        map.remove(&key);
    }
}

fn accumulate_reader_counts(
    out: &mut LPooled<Vec<(Reader, i32)>>,
    r: &Reader,
    delta: i32,
) {
    if delta == 0 {
        return;
    }
    if let Some(pos) = out.iter().position(|(x, _)| x == r) {
        out[pos].1 += delta;
    } else {
        out.push((r.clone(), delta));
    }
}

fn migrate_left_alias(f: &mut ForkRt, inner: BindId, outer: BindId) {
    let mut counts: LPooled<Vec<(Reader, i32)>> = LPooled::take();
    let mut view: &RtView<'_> = f.parent();
    loop {
        match view {
            RtView::Root(r) => {
                r.alias_readers_with_counts(inner, &mut |rd, n| {
                    accumulate_reader_counts(&mut counts, rd, n as i32)
                });
                break;
            }
            RtView::Fork(fk) => {
                if let Some(ds) = fk.alias_reader_deltas.get(&inner) {
                    for (rd, d) in ds.iter() {
                        accumulate_reader_counts(&mut counts, rd, *d);
                    }
                }
                view = fk.parent();
            }
        }
    }
    if let Some(ds) = f.alias_reader_deltas.get(&inner) {
        for (rd, d) in ds.iter() {
            accumulate_reader_counts(&mut counts, rd, *d);
        }
    }
    counts.retain(|(_, n)| *n > 0);
    if counts.is_empty() {
        return;
    }
    for (rd, n) in counts.iter() {
        add_reader_delta(&mut f.reader_deltas, outer, rd.clone(), -*n);
        add_reader_delta(&mut f.reader_deltas, inner, rd.clone(), *n);
        add_reader_delta(&mut f.alias_reader_deltas, inner, rd.clone(), -*n);
    }
    for op in f.log.iter_mut() {
        if let RtOp::Late(var, _, rd) = op
            && *var == Var(outer)
            && counts.iter().any(|(m, _)| m == rd)
        {
            *var = Var(inner);
        }
    }
}

/// A forked branch's runtime: deltas over its parent's store and
/// reference paths (`None` = removed), and the log of everything else.
pub struct ForkRt {
    parent: *const RtView<'static>,
    cycle: u64,
    last_program_cycle: u64,
    /// Under `GRAPHIX_PAR_AUDIT`, every variable this branch read.
    reads: Option<Mutex<IntSet<BindId>>>,
    store: IntMap<BindId, Option<(TagValue, Stamp)>>,
    ref_paths: IntMap<BindId, Option<RefPath>>,
    /// Signed reader count deltas per canonical variable id, tracking both
    /// registrations and unregistrations inside this branch.
    reader_deltas: ReaderDeltas,
    /// Signed alias-scoped reader count deltas per inner `BindId`, mirroring
    /// `GXRt::alias_reads` so alias departures migrate readers off the outer
    /// variable.
    alias_reader_deltas: ReaderDeltas,
    /// The writes this branch queued, per canonical variable id, so
    /// [`RtView::waiting_writes`] reads them without touching `log`.
    queued_writes: IntMap<BindId, usize>,
    log: Vec<RtOp>,
    aliases: VarAliases,
    /// The bindings that left their variables in this branch
    /// ([`RtView::store_own`]): no table it takes in names them again.
    left: SmallVec<[BindId; 2]>,
    /// The core-trait hook sites this branch ran, returned to the parent
    /// by [`merge_in_order`] once it holds their readers.
    pub(crate) hook_sites: BranchSites,
}

// SAFETY: `parent` is only read, and only while the parent is suspended
// in the join that forked this branch. Its children read a `ForkRt`
// through `&` (`store`, `ref_paths`, `readers`, `queued_writes`,
// `aliases`, and `cycle`); `reads` is a `Mutex`, and `log`, `left`, and
// `hook_sites` are only reached through `&mut`.
unsafe impl Send for ForkRt {}
unsafe impl Sync for ForkRt {}

impl ForkRt {
    /// Under `GRAPHIX_PAR_AUDIT`, note that this branch read the
    /// variable `id` names.
    pub(crate) fn note_read(&self, id: BindId) {
        if let Some(reads) = &self.reads {
            reads.lock().insert(self.aliases.var(id));
        }
    }

    fn note_write(&mut self, id: BindId) {
        *self.queued_writes.entry(self.aliases.var(id)).or_default() += 1;
    }

    /// Make this branch's delivery of `v` to `id`, which an earlier
    /// sibling delivered first, a write queued before everything this
    /// branch did, as serial evaluation queues it: the store keeps what
    /// the earlier sibling delivered.
    pub(crate) fn queue_first(&mut self, id: BindId, v: Value) {
        self.store.remove(&id);
        self.note_write(id);
        self.log.insert(0, RtOp::SetVar(id, v));
    }

    /// A branch forked from `parent`.
    ///
    /// # Safety
    ///
    /// The parent is read through a pointer whose lifetime is erased: it
    /// must outlive this branch and must not be used, by its owner or
    /// another branch's merge, until this branch has merged back.
    pub(crate) unsafe fn new(parent: &RtView<'_>) -> Self {
        Self {
            parent: parent as *const RtView<'_> as *const RtView<'static>,
            cycle: parent.cycle(),
            last_program_cycle: parent.last_program_cycle(),
            reads: crate::dbgenv::graphix_par_audit()
                .then(|| Mutex::new(IntSet::default())),
            store: IntMap::default(),
            ref_paths: IntMap::default(),
            reader_deltas: IntMap::default(),
            alias_reader_deltas: IntMap::default(),
            queued_writes: IntMap::default(),
            log: Vec::new(),
            aliases: parent.var_aliases().clone(),
            left: SmallVec::new(),
            hook_sites: Default::default(),
        }
    }

    fn parent(&self) -> &RtView<'_> {
        // SAFETY: see the type.
        unsafe { &*(self.parent as *const RtView<'_>) }
    }
}

/// The runtime as a branch sees it: the runtime itself at the root, a
/// [`ForkRt`] in a forked branch. Its methods are the [`crate::rt::GXRt`] calls a
/// node makes.
pub enum RtView<'a> {
    Root(&'a mut crate::rt::GXRt),
    Fork(&'a mut ForkRt),
}

macro_rules! logged {
    ($self:ident, $call:ident($($arg:expr),*), $op:expr) => {
        match $self {
            RtView::Root(r) => r.$call($($arg),*),
            RtView::Fork(f) => f.log.push($op),
        }
    };
}

impl<'a> RtView<'a> {
    /// The same view, borrowed for a shorter time.
    pub fn reborrow(&mut self) -> RtView<'_> {
        match self {
            Self::Root(r) => RtView::Root(r),
            Self::Fork(f) => RtView::Fork(f),
        }
    }

    /// The bindings that are another's variable at run time.
    pub fn var_aliases(&self) -> &VarAliases {
        match self {
            Self::Root(r) => r.var_aliases(),
            Self::Fork(f) => &f.aliases,
        }
    }

    /// The variable `id` names ([`VarAliases`]).
    #[inline]
    pub fn var_of(&self, id: BindId) -> Var {
        self.var_aliases().var_of(id)
    }

    /// The id of the variable `id` names.
    #[inline]
    pub fn var(&self, id: BindId) -> BindId {
        self.var_of(id).0
    }

    /// The variable `id` names in a forked branch, whose aliases are its
    /// parents' and the joins it made; the runtime finds its own.
    #[inline]
    fn fork_var(&self, id: BindId) -> BindId {
        match self {
            Self::Root(_) => id,
            Self::Fork(f) => f.aliases.var(id),
        }
    }

    pub(crate) fn set_var_aliases(&mut self, aliases: VarAliases) {
        match self {
            Self::Root(r) => r.set_var_aliases(aliases),
            Self::Fork(f) => {
                if !aliases.older_than(&f.aliases) {
                    let next = if f.left.is_empty() {
                        aliases.clone()
                    } else {
                        aliases.without(&f.left)
                    };
                    let mut left: LPooled<Vec<(BindId, BindId)>> = LPooled::take();
                    f.aliases.each_left(&next, |inner, outer| left.push((inner, outer)));
                    for (inner, outer) in left.drain(..) {
                        migrate_left_alias(f, inner, outer);
                        if !f.left.contains(&inner) {
                            f.left.push(inner);
                        }
                    }
                    f.aliases = next;
                }
                if !f.queued_writes.is_empty() {
                    let prev = mem::take(&mut f.queued_writes);
                    for (id, count) in prev {
                        *f.queued_writes.entry(f.aliases.var(id)).or_default() += count;
                    }
                }
                f.log.push(RtOp::SetAliases(aliases))
            }
        }
    }

    #[inline]
    pub fn ref_var(&mut self, id: BindId, by: Reader) {
        if let Self::Fork(f) = self {
            let var = f.aliases.var(id);
            if var != id {
                add_reader_delta(&mut f.alias_reader_deltas, id, by.clone(), 1);
            }
            add_reader_delta(&mut f.reader_deltas, var, by.clone(), 1);
        }
        logged!(self, ref_var(id, by), RtOp::RefVar(id, by))
    }

    // XCR gemini for gemini: [bug/high] `RtView::each_reader` does not account for
    // readers migrating off an outer variable when an aliased binding leaves it inside
    // a forked branch (`RtView::store_own` / `RtView::set_var_aliases`), unlike
    // `GXRt::set_var_aliases` which moves `alias_reads[inner]` from `by_ref[outer]` to
    // `by_ref[inner]`. When a dynamic module reloads inside a forked branch after a
    // reader of `&inner1` already ran in that branch, `inner1` leaves `outer` and the
    // new body fires `outer`; `each_reader(Var(outer))` still visits `inner1`'s reader
    // in `GXRt::by_ref[outer]`, emitting a spurious `RtOp::Late(Var(outer), tv, r)`
    // after `RtOp::SetAliases` and diverging from serial evaluation if that reader
    // later switches quietly onto `outer`. Track alias-scoped reader deltas in `ForkRt`
    // (mirroring `GXRt::alias_reads`) and apply alias-departure migrations from
    // `store_own`/`set_var_aliases` in `RtView::each_reader`. probe:
    // design/review-2026-12-12/repro/c-branch-fork-alias-left-late.gx (c-branch-04)
    // 2026-12-13 gemini: Tracked alias-scoped reader deltas in ForkRt and migrated
    // departing aliases in RtView::store_own, set_var_aliases, and each_reader;
    // unit-tested in
    // branch::tests::fork_rt_set_var_aliases_migrates_left_alias_and_rewrites_late.
    /// Each reader of `id`: the runtime's and those the branches above
    /// registered this cycle, with unregistrations and alias migrations applied.
    pub(crate) fn each_reader(&self, var: Var, f: &mut dyn FnMut(&Reader)) {
        if let RtView::Root(r) = self {
            return r.readers(var, f);
        }
        let mut counts: LPooled<Vec<(Reader, i32)>> = LPooled::take();
        let mut view: &RtView<'_> = self;
        loop {
            match view {
                RtView::Root(r) => {
                    r.readers_with_counts(var, &mut |rd, n| {
                        accumulate_reader_counts(&mut counts, rd, n as i32)
                    });
                    break;
                }
                RtView::Fork(fk) => {
                    if let Some(ds) = fk.reader_deltas.get(&var.0) {
                        for (rd, d) in ds.iter() {
                            accumulate_reader_counts(&mut counts, rd, *d);
                        }
                    }
                    view = fk.parent();
                }
            }
        }
        for (rd, n) in counts.iter() {
            if *n > 0 {
                f(rd);
            }
        }
    }

    // XCR gemini for gemini: [bug/high] `RtView::unref_var` only pushes `RtOp::UnrefVar`
    // onto `ForkRt::log` without updating `ForkRt::readers` or masking readers
    // inherited from ancestor `ForkRt`s and `GXRt::by_ref`. When a node in a forked
    // branch unregisters its reader of a variable (such as `Deref` switching targets)
    // and that variable fires later in the same branch, `RtView::store_fire` walks
    // `each_reader`, still visits the unregistered reader, and logs a spurious
    // `RtOp::Late` fire that serial evaluation does not produce, diverging on cycle
    // count and reactive fires when the reader later returns quietly to that variable.
    // Track signed per-`(var, Reader)` refcount deltas in `ForkRt` (incremented in
    // `ref_var`, decremented in `unref_var`, summed on `Fork`-into-`Fork` merge) and
    // emit only readers with net positive count in `RtView::each_reader`. probe:
    // design/review-2026-12-12/repro/c-branch-fork-unref-late.gx (c-branch-03)
    // 2026-12-13 gemini: Replaced additive reader sets in ForkRt with signed per-(var,
    // Reader) refcount deltas so unref_var masks ancestor and GXRt readers in
    // each_reader; unit-tested in branch::tests::fork_rt_unref_masks_parent_readers.
    pub fn unref_var(&mut self, id: BindId, by: Reader) {
        if let Self::Fork(f) = self {
            let var = f.aliases.var(id);
            if var != id {
                add_reader_delta(&mut f.alias_reader_deltas, id, by.clone(), -1);
            }
            add_reader_delta(&mut f.reader_deltas, var, by.clone(), -1);
        }
        logged!(self, unref_var(id, by), RtOp::UnrefVar(id, by))
    }

    /// Mark every boundary that reads `id`: it was delivered this cycle.
    pub fn mark_readers(&mut self, id: BindId) {
        self.mark_readers_var(self.var_of(id))
    }

    fn mark_readers_var(&mut self, var: Var) {
        let cycle = self.cycle();
        self.each_reader(var, &mut |r| r.mark(cycle))
    }

    /// Whether `b` was marked this cycle.
    pub fn dirty(&self, b: &BoundaryRef) -> bool {
        b.marked(self.cycle())
    }

    /// The writes to `id` queued and not delivered yet: the runtime's,
    /// and those the branches above made this cycle.
    pub fn waiting_writes(&self, id: &BindId) -> usize {
        let id = &self.fork_var(*id);
        let mut n = 0;
        let mut view: &RtView<'_> = self;
        loop {
            match view {
                RtView::Root(r) => return n + r.waiting_writes(id),
                RtView::Fork(f) => {
                    n += f.queued_writes.get(id).copied().unwrap_or(0);
                    view = f.parent();
                }
            }
        }
    }

    #[inline]
    pub fn set_var(&mut self, id: BindId, value: Value) {
        if let Self::Fork(f) = self {
            f.note_write(id);
        }
        logged!(self, set_var(id, value), RtOp::SetVar(id, value))
    }

    pub fn set_level(&mut self, id: BindId, value: Value) {
        if let Self::Fork(f) = self {
            f.note_write(id);
        }
        logged!(self, set_level(id, value), RtOp::SetLevel(id, value))
    }

    pub fn patch_var(
        &mut self,
        id: BindId,
        path: Path,
        value: Value,
        w: Option<Arc<Expr>>,
    ) {
        if let Self::Fork(f) = self {
            f.note_write(id);
        }
        logged!(self, patch_var(id, path, value, w), RtOp::PatchVar(id, path, value, w))
    }

    pub fn patch_level(&mut self, id: BindId, path: Path, value: Value) {
        if let Self::Fork(f) = self {
            f.note_write(id);
        }
        logged!(self, patch_level(id, path, value), RtOp::PatchLevel(id, path, value))
    }

    #[inline]
    pub fn notify_set(&mut self, id: BindId) {
        let var = self.var_of(id);
        self.mark_readers_var(var);
        self.notify_marked_var(var)
    }

    /// [`Self::notify_set`] of a `var` whose readers are marked already.
    #[inline]
    pub fn notify_marked_var(&mut self, var: Var) {
        logged!(self, notify_set(var), RtOp::NotifySet(var))
    }

    pub fn late_var(&mut self, var: Var, tv: TagValue, by: Reader) {
        logged!(self, late(var, tv, by), RtOp::Late(var, tv, by))
    }

    pub fn late_poller(&mut self, root: ExprId, boundary: BoundaryRef) {
        logged!(self, late_poller(root, boundary), RtOp::LatePoller(root, boundary))
    }

    pub fn produced_var(&mut self, var: Var) {
        logged!(self, produced(var), RtOp::Produced(var))
    }

    pub fn set_timer(&mut self, id: BindId, timeout: Duration) {
        logged!(self, set_timer(id, timeout), RtOp::SetTimer(id, timeout))
    }

    pub fn cancel_timer(&mut self, id: BindId) {
        logged!(self, cancel_timer(id), RtOp::CancelTimer(id))
    }

    pub fn spawn<F>(&mut self, f: F)
    where
        F: Future<Output = (BindId, Box<dyn CustomBuiltinType>)> + Send + 'static,
    {
        logged!(self, spawn(f), RtOp::Spawn(Box::pin(f)))
    }

    pub fn spawn_var<F>(&mut self, f: F)
    where
        F: Future<Output = (BindId, Value)> + Send + 'static,
    {
        logged!(self, spawn_var(f), RtOp::SpawnVar(Box::pin(f)))
    }

    pub fn watch(
        &mut self,
        s: mpsc::Receiver<GPooled<Vec<(BindId, Box<dyn CustomBuiltinType>)>>>,
    ) {
        logged!(self, watch(s), RtOp::Watch(s))
    }

    pub fn watch_var(&mut self, s: mpsc::Receiver<GPooled<Vec<(BindId, Value)>>>) {
        logged!(self, watch_var(s), RtOp::WatchVar(s))
    }

    #[inline]
    pub fn cycle(&self) -> u64 {
        match self {
            Self::Root(r) => r.cycle(),
            Self::Fork(f) => f.cycle,
        }
    }

    #[inline]
    pub fn last_program_cycle(&self) -> u64 {
        match self {
            Self::Root(r) => r.last_program_cycle(),
            Self::Fork(f) => f.last_program_cycle,
        }
    }

    /// The (production, cycle stamp) of `id`'s last delivery; see
    /// [`crate::rt::GXRt::store_get`].
    #[inline]
    pub fn store_get(&self, id: &BindId) -> Option<&(TagValue, Stamp)> {
        self.store_get_var(self.var_of(*id))
    }

    #[inline]
    pub fn store_get_var(&self, var: Var) -> Option<&(TagValue, Stamp)> {
        let mut view: &RtView<'_> = self;
        loop {
            match view {
                RtView::Root(r) => return r.store_get(var),
                RtView::Fork(f) => match f.store.get(&var.0) {
                    Some(e) => return e.as_ref(),
                    None => view = f.parent(),
                },
            }
        }
    }

    /// See [`crate::rt::GXRt::store_value`].
    #[inline]
    pub fn store_value(&self, id: &BindId) -> Option<Value> {
        stored_value(self.store_get(id))
    }

    #[inline]
    pub fn store_insert(&mut self, id: BindId, tv: TagValue) {
        self.store_insert_var(self.var_of(id), tv)
    }

    pub fn store_insert_var(&mut self, var: Var, tv: TagValue) {
        self.store_insert_unmarked(var, tv);
        self.mark_readers_var(var)
    }

    #[inline]
    fn store_insert_unmarked(&mut self, var: Var, tv: TagValue) {
        match self {
            Self::Root(r) => r.store_insert(var, tv),
            Self::Fork(f) => {
                f.store.insert(var.0, Some((tv, Stamp::at(f.cycle))));
            }
        }
    }

    /// [`Self::store_insert`] of a fire made in the root `root` by a walk
    /// now inside `at`: each reader of `var` in `root` the walk has passed
    /// goes into `passed`, unless it is inside `took`, whose readers read
    /// the fire already; whether a reader is in another root.
    pub fn store_fire(
        &mut self,
        var: Var,
        tv: TagValue,
        root: ExprId,
        at: Option<&BoundaryRef>,
        took: Option<&BoundaryRef>,
        passed: &mut Option<SmallVec<[Reader; 2]>>,
    ) -> bool {
        self.store_insert_unmarked(var, tv);
        let cycle = self.cycle();
        let mut elsewhere = false;
        self.each_reader(var, &mut |r| {
            r.mark(cycle);
            if r.root != root {
                elsewhere = true
            } else if r.late
                && r.passed_by(at, cycle)
                && !BoundaryRef::held_by(took, r.boundary.as_ref())
            {
                passed.get_or_insert_default().push(r.clone())
            }
        });
        elsewhere
    }

    pub fn store_insert_standing_var(&mut self, var: Var, tv: TagValue) {
        self.store_restand_var(var, tv);
        self.mark_readers_var(var)
    }

    /// [`Self::store_insert_standing_var`] of the value every reader of
    /// `var` that can read the entry took at its last walk: none is marked.
    /// A standing entry over what a wake stood moved keeps that mark with
    /// the stamp it keeps, which is the stand's ([`crate::node::wake::owed`]).
    pub fn store_restand_var(&mut self, var: Var, mut tv: TagValue) {
        let last = self.store_get_var(var);
        let stamp = standing_stamp(last, self.cycle());
        if last.is_some_and(|(e, s)| e.tag().moved() && *s == stamp) {
            let tag = tv.tag().moved_if(true);
            tv.retag(tag);
        }
        self.store_put_var(var, Some((tv, stamp)));
    }

    /// See [`crate::rt::GXRt::store_put`].
    pub fn store_put(&mut self, id: BindId, entry: Option<(TagValue, Stamp)>) {
        self.store_put_var(self.var_of(id), entry)
    }

    fn store_put_var(&mut self, var: Var, entry: Option<(TagValue, Stamp)>) {
        match self {
            Self::Root(r) => r.store_put(var, entry),
            Self::Fork(f) => {
                f.store.insert(var.0, entry);
            }
        }
    }

    #[inline]
    pub fn store_remove(&mut self, id: &BindId) {
        self.store_remove_var(self.var_of(*id))
    }

    fn store_remove_var(&mut self, var: Var) {
        match self {
            Self::Root(r) => r.store_remove(var),
            Self::Fork(f) => {
                f.store.insert(var.0, None);
            }
        }
    }

    /// A binding released or deleted: its stored value and the writes
    /// still waiting for it go. A binding that is another's variable
    /// takes only the writes made through it, and what it kept as its
    /// own ([`Self::store_own`]): the variable stays.
    pub fn store_release(&mut self, id: &BindId) {
        self.forget_writes(*id);
        self.store_remove_var(Var(*id))
    }

    /// See [`crate::rt::GXRt::forget_writes`].
    pub fn forget_writes(&mut self, id: BindId) {
        if let Self::Fork(f) = self
            && f.aliases.var(id) == id
        {
            f.queued_writes.remove(&id);
        }
        logged!(self, forget_writes(id), RtOp::ForgetWrites(id))
    }

    /// `id`, a binding that is another's variable, leaves it while a
    /// function value or a reference names it, keeping what the variable
    /// holds as its own until [`Self::store_release`]: what it reads from
    /// here on in a forked branch, and in the runtime once its join has
    /// gone ([`VarAliases::each_left`]).
    pub fn store_own(&mut self, id: BindId) {
        let var = self.var_of(id);
        if var.0 == id {
            return;
        }
        let entry = self.store_get_var(var).cloned();
        self.store_put_var(Var(id), entry);
        if let Self::Fork(f) = self {
            migrate_left_alias(f, id, var.0);
            f.left.push(id);
            f.aliases = f.aliases.without(&[id])
        }
    }

    pub fn ref_path(&self, cell: &BindId) -> Option<&RefPath> {
        if let RtView::Fork(f) = self {
            f.note_read(*cell)
        }
        let mut view: &RtView<'_> = self;
        loop {
            match view {
                RtView::Root(r) => return r.ref_path(cell),
                RtView::Fork(f) => match f.ref_paths.get(cell) {
                    Some(e) => return e.as_ref(),
                    None => view = f.parent(),
                },
            }
        }
    }

    pub fn set_ref_path(&mut self, cell: BindId, to: RefPath) {
        match self {
            Self::Root(r) => r.set_ref_path(cell, to),
            Self::Fork(f) => {
                f.ref_paths.insert(cell, Some(to));
            }
        }
    }

    pub fn clear_ref_path(&mut self, cell: &BindId) {
        match self {
            Self::Root(r) => r.clear_ref_path(cell),
            Self::Fork(f) => {
                f.ref_paths.insert(*cell, None);
            }
        }
    }

    /// Apply what the forked branch `child` did, after everything this
    /// view did before the fork and before anything it does after.
    pub(crate) fn merge(&mut self, child: ForkRt, interrupted: bool) {
        let ForkRt {
            parent: _,
            cycle: _,
            last_program_cycle: _,
            reads,
            store,
            ref_paths,
            reader_deltas,
            alias_reader_deltas,
            queued_writes,
            log,
            aliases,
            left,
            hook_sites: _,
        } = child;
        match self {
            Self::Fork(f) => {
                f.left.extend(left);
                f.aliases.absorb(&aliases);
                if !f.left.is_empty() {
                    f.aliases = f.aliases.without(&f.left)
                }
                if let (Some(mine), Some(theirs)) = (&f.reads, reads) {
                    mine.lock().extend(theirs.into_inner());
                }
                f.store.extend(store);
                f.ref_paths.extend(ref_paths);
                for (id, ds) in reader_deltas {
                    for (rd, d) in ds {
                        add_reader_delta(&mut f.reader_deltas, id, rd, d);
                    }
                }
                for (id, ds) in alias_reader_deltas {
                    for (rd, d) in ds {
                        add_reader_delta(&mut f.alias_reader_deltas, id, rd, d);
                    }
                }
                if !interrupted {
                    for (id, count) in queued_writes {
                        *f.queued_writes.entry(f.aliases.var(id)).or_default() += count;
                    }
                    f.log.extend(log);
                } else {
                    f.log.extend(log.into_iter().filter(|op| op.effect().is_none()));
                }
            }
            Self::Root(r) => {
                for (id, e) in store {
                    r.store_put(Var(id), e);
                }
                for (cell, e) in ref_paths {
                    match e {
                        None => r.clear_ref_path(&cell),
                        Some(to) => r.set_ref_path(cell, to),
                    }
                }
                for op in log {
                    if interrupted && op.effect().is_some() {
                        continue;
                    }
                    match op {
                        RtOp::RefVar(id, by) => r.ref_var(id, by),
                        RtOp::UnrefVar(id, by) => r.unref_var(id, by),
                        RtOp::SetVar(id, v) => r.set_var(id, v),
                        RtOp::SetLevel(id, v) => r.set_level(id, v),
                        RtOp::PatchVar(id, p, v, w) => r.patch_var(id, p, v, w),
                        RtOp::PatchLevel(id, p, v) => r.patch_level(id, p, v),
                        RtOp::NotifySet(id) => r.notify_set(id),
                        RtOp::Late(id, tv, by) => r.late(id, tv, by),
                        RtOp::LatePoller(root, b) => r.late_poller(root, b),
                        RtOp::Produced(id) => r.produced(id),
                        RtOp::ForgetWrites(id) => r.forget_writes(id),
                        RtOp::SetTimer(id, d) => r.set_timer(id, d),
                        RtOp::CancelTimer(id) => r.cancel_timer(id),
                        RtOp::Spawn(f) => r.spawn(f),
                        RtOp::SpawnVar(f) => r.spawn_var(f),
                        RtOp::Watch(s) => r.watch(s),
                        RtOp::WatchVar(s) => r.watch_var(s),
                        RtOp::SetAliases(a) => r.set_var_aliases(a),
                    }
                }
            }
        }
    }
}

/// A layer's capacity worth keeping whatever a cycle used.
const SHRINK_FLOOR: usize = 1024;

/// What a layer held for an id before a [`Layered::put`].
pub(crate) enum Prior<V> {
    /// Its own entry.
    Own(V),
    /// Its parent's, which it sees through.
    Inherited,
    /// Nothing it sees.
    Absent,
}

/// A map a branch writes over its parent's: the parent's entries show
/// through unless the branch wrote them or removed them (`removed`). A
/// root map has no parent and no removals. Keyed by variable: an id
/// another's variable ([`VarAliases`]) reads and writes that one.
pub struct Layered<V> {
    map: IntMap<BindId, V>,
    removed: IntSet<BindId>,
    parent: *const Layered<V>,
    aliases: VarAliases,
}

// SAFETY: `parent` is only read, and only while the parent is suspended
// in the join that forked this branch.
unsafe impl<V: Send + Sync> Send for Layered<V> {}
unsafe impl<V: Send + Sync> Sync for Layered<V> {}

impl<V> Default for Layered<V> {
    fn default() -> Self {
        Self {
            map: IntMap::default(),
            removed: IntSet::default(),
            parent: std::ptr::null(),
            aliases: VarAliases::default(),
        }
    }
}

impl<V: std::fmt::Debug> std::fmt::Debug for Layered<V> {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_map().entries(self.map.iter()).finish()
    }
}

impl<V: Clone> Layered<V> {
    #[inline]
    fn parent(&self) -> Option<&Layered<V>> {
        // SAFETY: see the type.
        unsafe { self.parent.as_ref() }
    }

    /// The variable `id` names ([`VarAliases`]).
    #[inline]
    pub fn var(&self, id: BindId) -> BindId {
        self.aliases.var(id)
    }

    #[inline]
    pub fn var_of(&self, id: BindId) -> Var {
        self.aliases.var_of(id)
    }

    pub fn aliases(&self) -> &VarAliases {
        &self.aliases
    }

    pub(crate) fn set_aliases(&mut self, aliases: VarAliases) {
        self.aliases = aliases
    }

    #[inline]
    pub fn get(&self, id: &BindId) -> Option<&V> {
        self.get_var(self.aliases.var_of(*id))
    }

    #[inline]
    pub fn get_var(&self, var: Var) -> Option<&V> {
        let id = &var.0;
        let mut layer = self;
        loop {
            if let Some(v) = layer.map.get(id) {
                return Some(v);
            }
            let parent = layer.parent()?;
            if layer.removed.contains(id) {
                return None;
            }
            layer = parent;
        }
    }

    #[inline]
    pub fn contains_key(&self, id: &BindId) -> bool {
        self.get(id).is_some()
    }

    /// Set `id`, returning this layer's own entry for it.
    #[inline]
    pub fn insert(&mut self, id: BindId, v: V) -> Option<V> {
        self.insert_var(self.aliases.var_of(id), v)
    }

    #[inline]
    pub fn insert_var(&mut self, var: Var, v: V) -> Option<V> {
        let id = var.0;
        let prev = self.map.insert(id, v);
        if prev.is_none() && !self.parent.is_null() {
            self.removed.remove(&id);
        }
        prev
    }

    /// Set `id` if it holds nothing, else hand `v` back.
    #[inline]
    pub fn try_insert(&mut self, id: BindId, v: V) -> Result<(), V> {
        let var = self.aliases.var_of(id);
        if self.get_var(var).is_some() {
            return Err(v);
        }
        self.insert_var(var, v);
        Ok(())
    }

    /// Set `id` for a while: what [`Self::put_back`] needs to leave the
    /// layer as it was.
    pub(crate) fn put(&mut self, id: BindId, v: V) -> Prior<V> {
        let var = self.aliases.var_of(id);
        let id = var.0;
        let inherited = !self.map.contains_key(&id)
            && !self.removed.contains(&id)
            && self.parent().is_some_and(|p| p.get_var(var).is_some());
        match self.insert_var(var, v) {
            Some(prev) => Prior::Own(prev),
            None if inherited => Prior::Inherited,
            None => Prior::Absent,
        }
    }

    /// Undo a [`Self::put`].
    pub(crate) fn put_back(&mut self, id: BindId, prior: Prior<V>) {
        let id = self.aliases.var(id);
        match prior {
            Prior::Own(v) => {
                self.map.insert(id, v);
            }
            Prior::Inherited => {
                self.map.remove(&id);
            }
            Prior::Absent => {
                self.remove(&id);
            }
        }
    }

    /// Remove `id`, returning what it held.
    #[inline]
    pub fn remove(&mut self, id: &BindId) -> Option<V> {
        let var = self.aliases.var_of(*id);
        let id = &var.0;
        let own = self.map.remove(id);
        if self.parent.is_null() || self.removed.contains(id) {
            return own;
        }
        let from_parent = self.parent().and_then(|p| p.get_var(var).cloned());
        if from_parent.is_some() {
            self.removed.insert(*id);
        }
        own.or(from_parent)
    }

    /// What this map itself holds: for a cycle's root event, every
    /// delivery the cycle made.
    pub fn own(&self) -> impl Iterator<Item = (BindId, &V)> + '_ {
        self.map.iter().map(|(id, v)| (*id, v))
    }

    /// The ids this layer delivered itself.
    pub(crate) fn own_ids(&self) -> impl Iterator<Item = BindId> + '_ {
        self.map.keys().copied()
    }

    /// Take this layer's own entry for `id`, leaving what its parent
    /// holds visible.
    pub(crate) fn take_own(&mut self, id: &BindId) -> Option<V> {
        self.map.remove(&self.aliases.var(*id))
    }

    /// The entries this layer holds.
    pub fn len(&self) -> usize {
        self.map.len()
    }

    /// Whether this layer holds nothing.
    pub fn is_empty(&self) -> bool {
        self.map.is_empty() && self.removed.is_empty()
    }

    /// Empty this layer. A table whose capacity far exceeds what this
    /// cycle held shrinks: a clear scans every bucket, so one big cycle
    /// would otherwise tax every later one.
    pub fn clear(&mut self) {
        let used = self.map.len();
        self.map.clear();
        if self.map.capacity() > SHRINK_FLOOR.max(used * 4) {
            self.map.shrink_to(used * 2);
        }
        self.removed.clear();
    }

    /// A layer over this one.
    ///
    /// # Safety
    ///
    /// The parent is read through a pointer whose lifetime is erased: it
    /// must outlive this branch and must not be used, by its owner or
    /// another branch's merge, until this branch has merged back.
    pub(crate) unsafe fn fork(&self) -> Self {
        Self {
            map: IntMap::default(),
            removed: IntSet::default(),
            parent: self,
            aliases: self.aliases.clone(),
        }
    }

    /// Apply the forked layer `child` over this one.
    pub(crate) fn merge(&mut self, child: Self) {
        self.aliases.absorb(&child.aliases);
        for id in child.removed {
            self.remove(&id);
        }
        for (id, v) in child.map {
            self.insert(id, v);
        }
    }
}

/// A forked branch's compile state: its parent's, read through, until
/// the branch first writes; then a compile fork of its own
/// ([`CompileCtx::fork`]) that joins its parent's at the merge.
pub struct ForkCx {
    parent: *const CxView<'static>,
    own: Option<Box<CompileCtx>>,
}

// SAFETY: `parent` is only read, and only while the parent is suspended
// in the join that forked this branch.
unsafe impl Send for ForkCx {}

impl ForkCx {
    /// A branch forked from `parent`.
    ///
    /// # Safety
    ///
    /// The parent is read through a pointer whose lifetime is erased: it
    /// must outlive this branch and must not be used, by its owner or
    /// another branch's merge, until this branch has merged back.
    pub(crate) unsafe fn new(parent: &CxView<'_>) -> Self {
        Self { parent: parent as *const CxView<'_> as *const CxView<'static>, own: None }
    }

    fn parent(&self) -> &CxView<'_> {
        // SAFETY: see the type.
        unsafe { &*(self.parent as *const CxView<'_>) }
    }
}

/// The compile state as a branch sees it.
pub enum CxView<'a> {
    Root(&'a mut CompileCtx),
    Fork(&'a mut ForkCx),
}

impl<'a> CxView<'a> {
    /// The same view, borrowed for a shorter time.
    pub fn reborrow(&mut self) -> CxView<'_> {
        match self {
            Self::Root(c) => CxView::Root(c),
            Self::Fork(f) => CxView::Fork(f),
        }
    }

    /// Take back what the forked branch `child` compiled.
    pub(crate) fn merge(&mut self, child: ForkCx) {
        if let Some(cx) = child.own {
            self.join(*cx)
        }
    }
}

impl<'a> Deref for CxView<'a> {
    type Target = CompileCtx;

    #[inline]
    fn deref(&self) -> &CompileCtx {
        let mut view: &CxView<'_> = self;
        loop {
            match view {
                CxView::Root(c) => return c,
                CxView::Fork(f) => match &f.own {
                    Some(c) => return c,
                    None => view = f.parent(),
                },
            }
        }
    }
}

impl<'a> DerefMut for CxView<'a> {
    #[inline]
    fn deref_mut(&mut self) -> &mut CompileCtx {
        match self {
            Self::Root(c) => c,
            Self::Fork(f) => {
                if f.own.is_none() {
                    let parent: &CompileCtx = f.parent();
                    f.own = Some(Box::new(parent.fork()));
                }
                f.own.as_mut().unwrap()
            }
        }
    }
}

/// `xs` cut at `ranges`, which cover it in order.
pub(crate) fn cut<S: Run>(xs: S, ranges: &[(usize, usize)]) -> SmallVec<[S; 16]> {
    let mut rest = Some(xs);
    ranges
        .iter()
        .map(|&(lo, hi)| {
            let (part, r) = rest.take().expect("a range past the end").split_at(hi - lo);
            rest = Some(r);
            part
        })
        .collect()
}

/// A run of siblings a fork point may cut into parts.
pub(crate) trait Run: Sized + Send {
    fn len(&self) -> usize;
    fn split_at(self, i: usize) -> (Self, Self);
}

impl<T: Send> Run for &mut [T] {
    fn len(&self) -> usize {
        <[T]>::len(self)
    }

    fn split_at(self, i: usize) -> (Self, Self) {
        self.split_at_mut(i)
    }
}

impl<K: Send, V: Send> Run for &mut indexmap::map::Slice<K, V> {
    fn len(&self) -> usize {
        indexmap::map::Slice::len(self)
    }

    fn split_at(self, i: usize) -> (Self, Self) {
        self.split_at_mut(i)
    }
}

/// Update `items`, the children of the fork point `site`, as its plan
/// says: in order, timed when it measures, or cut into the ranges it
/// forks, each updated in order on a branch of its own, their results
/// folded in order by `merge`.
pub(crate) fn fork_point<S, T>(
    ctx: &mut ExecCtx<'_>,
    items: S,
    site: &mut ForkSite,
    in_order: impl Fn(&mut ExecCtx<'_>, S, Option<&mut Meter<'_>>) -> T + Sync,
    merge: impl FnMut(T, T) -> T,
) -> T
where
    S: Run,
    T: Send,
{
    let n = items.len();
    match site.plan(ctx, n) {
        Plan::Serial => in_order(ctx, items, None),
        Plan::Measure(mut m) => {
            let r = in_order(ctx, items, Some(&mut m));
            m.done(n);
            r
        }
        Plan::Fork(s) => {
            let mut ranges: LPooled<Vec<(usize, usize)>> = LPooled::take();
            s.ranges(0, n, &mut ranges);
            if ranges.len() < 2 {
                return in_order(ctx, items, None);
            }
            let parts = cut(items, &ranges);
            fork_each(ctx, parts, |c, p| in_order(c, p, None))
                .into_iter()
                .reduce(merge)
                .expect("a part")
        }
    }
}

/// What the code around a node says about forking it.
#[derive(Debug, Clone, Copy, Default)]
pub(crate) struct ForkFlags {
    /// Inside a seq machine, outside any callee body. Its guards and
    /// raises meet through handler state no branch view isolates, in
    /// the order serial evaluation gives them.
    pub(crate) seq: bool,
    /// Under `#[serial]`, callees included.
    pub(crate) inhibit: bool,
    /// Under `#[parallel]`, outside any callee body: every fork point
    /// forks, a collection in ranges of this many slots (0: one range
    /// per worker).
    pub(crate) forced: Option<u32>,
}

impl ForkFlags {
    /// What a callee's body runs under: only `#[serial]` reaches it.
    pub(crate) fn body(self) -> Self {
        Self { seq: false, inhibit: self.inhibit, forced: None }
    }
}

/// A forked branch: its views of the compile state and the runtime, and
/// its event.
struct Branch {
    cx: ForkCx,
    rt: ForkRt,
    event: Event,
}

impl Branch {
    /// A branch forked from `ctx`.
    ///
    /// # Safety
    ///
    /// The parent is read through a pointer whose lifetime is erased: it
    /// must outlive this branch and must not be used, by its owner or
    /// another branch's merge, until this branch has merged back.
    unsafe fn new(ctx: &ExecCtx<'_>) -> Self {
        // SAFETY: the caller's contract is each view's
        unsafe {
            Branch {
                cx: ForkCx::new(&ctx.cx),
                rt: ForkRt::new(&ctx.rt),
                event: ctx.event.fork(),
            }
        }
    }
}

/// What every branch of one fork shares with the view it forked from.
struct Shared<'a> {
    image_decoder: &'a std::sync::OnceLock<crate::image::SharedDecoder>,
    libstate: &'a crate::LibState,
    core_hook_sites: &'a Mutex<CoreHookSites>,
    fork_depth: u8,
    par: ParMode,
    fork: ForkFlags,
    boundary: Option<BoundaryRef>,
    prune: PruneMode,
    catch_up: Option<Arc<crate::node::wake::CatchUp>>,
}

impl<'a> Shared<'a> {
    /// What `ctx`'s branches share, one fork level down.
    fn of(ctx: &ExecCtx<'a>) -> Self {
        Shared {
            image_decoder: ctx.image_decoder,
            libstate: ctx.libstate,
            core_hook_sites: ctx.core_hook_sites,
            fork_depth: ctx.fork_depth + 1,
            par: ctx.par,
            fork: ctx.fork,
            boundary: ctx.boundary.clone(),
            prune: ctx.prune,
            catch_up: ctx.catch_up.clone(),
        }
    }

    /// The view the branch `b` runs under.
    fn ctx<'b>(&self, b: &'b mut Branch) -> ExecCtx<'b>
    where
        'a: 'b,
    {
        ExecCtx {
            cx: CxView::Fork(&mut b.cx),
            image_decoder: self.image_decoder,
            libstate: self.libstate,
            rt: RtView::Fork(&mut b.rt),
            core_hook_sites: self.core_hook_sites,
            event: &mut b.event,
            fork_depth: self.fork_depth,
            par: self.par,
            fork: self.fork,
            boundary: self.boundary.clone(),
            prune: self.prune,
            catch_up: self.catch_up.clone(),
        }
    }
}

/// `GRAPHIX_PAR_AUDIT`: no branch read what another sibling published in
/// the same cycle — neither an earlier sibling (which serial evaluation
/// would have shown it) nor a later one (whose fire serial evaluation
/// would have deferred to the next cycle).
fn audit_in_order(branches: &[&Branch]) {
    for (i, b) in branches.iter().enumerate() {
        let Some(reads) = b.rt.reads.as_ref() else { continue };
        let reads = reads.lock();
        for a in &branches[..i] {
            audit(&reads, &a.event, &a.rt, &b.event, &b.rt, "left");
        }
        for c in &branches[i + 1..] {
            audit(&reads, &c.event, &c.rt, &b.event, &b.rt, "right");
        }
    }
}

/// Merge `branches`, forked from `ctx`, back in order: `ctx` ends as the
/// serial evaluation of the branches would leave it. What an earlier
/// branch delivered first, a later one's delivery waits a cycle for,
/// queued where serial evaluation would queue it.
fn merge_in_order(ctx: &mut ExecCtx<'_>, branches: impl IntoIterator<Item = Branch>) {
    let mut delivered: LPooled<IntSet<BindId>> = LPooled::take();
    for Branch { cx, mut rt, mut event } in branches {
        let interrupted = ctx.control.interrupted();
        if !interrupted {
            let again: LPooled<Vec<BindId>> =
                event.variables.own_ids().filter(|id| delivered.contains(id)).collect();
            for id in again.iter() {
                let tv = event.variables.take_own(id).expect("delivered");
                rt.queue_first(*id, tv.value());
            }
            delivered.extend(event.variables.own_ids());
        }
        let sites = mem::take(&mut rt.hook_sites);
        ctx.cx.merge(cx);
        // XCR gemini for gemini: [bug/high] `merge_in_order` unconditionally calls
        // `ctx.rt.merge(rt)`, which replays every queued `RtOp` (`Spawn`, `SpawnVar`,
        // `SetTimer`, `Watch`, `WatchVar`, `SetVar`, `SetLevel`, `PatchVar`,
        // `PatchLevel`, `NotifySet`) into `RtView::Root` even when
        // `ctx.control.interrupted()` is already `true`. When an earlier forked sibling
        // trips `GRAPHIX_ACTIVATION_BUDGET` or an interrupt while a later sibling
        // queues an async effect such as `sys::fs::write_all`, `merge_in_order` still
        // launches that async task onto Tokio after the runtime has already stopped,
        // diverging from serial execution (`GRAPHIX_PAR=off`) which never runs the
        // later sibling in the cut cycle. Guard `RtView::merge` / `merge_in_order` on
        // `ctx.control.interrupted()` so side-effecting `RtOp`s are dropped instead of
        // executed once the runtime has stopped. probe:
        // design/review-2026-12-12/repro/x-rerun-1-par-merge-spawns-after-stop.sh
        // (x-rerun-1-04)
        // 2026-12-13 gemini: Guarded RtView::merge and merge_in_order on
        // ctx.control.interrupted() so side-effecting RtOps and queued_writes drop
        // while structural refcount/alias ops stay consistent; unit-tested in
        // branch::tests::fork_rt_interrupted_merge_drops_side_effects_keeps_structural_ops.
        ctx.rt.merge(rt, interrupted);
        ctx.event.merge(event);
        coretraits::adopt(ctx, sites);
    }
    // a branch's table was read when its sync ran, in no order with its
    // siblings' joins: the runtime ends with the joins as they stand, and
    // the event with its view's, less the bindings that left
    if let RtView::Root(_) = &ctx.rt {
        ctx.sync_var_aliases()
    }
    let aliases = ctx.rt.var_aliases().clone();
    ctx.event.variables.set_aliases(aliases)
}

/// What an [`alone_audited`] branch changed against the parent view it
/// forked from, captured before the merge.
pub(crate) struct AloneAudit {
    pub(crate) effects: SmallVec<[&'static str; 4]>,
    pub(crate) own: LPooled<Vec<(BindId, TagValue, Option<TagValue>)>>,
    pub(crate) store_deltas:
        LPooled<Vec<(BindId, Option<(TagValue, Stamp)>, Option<(TagValue, Stamp)>)>>,
    pub(crate) paths_changed: LPooled<Vec<BindId>>,
}

/// Run `f` on a branch of its own forked from `ctx`, on this thread, and
/// merge it back: the event `f` sees holds as its own entries only what
/// `f` published. Captures every runtime effect, publication, store delta,
/// and reference-path change against the parent view before the merge.
pub(crate) fn alone_audited<T>(
    ctx: &mut ExecCtx<'_>,
    f: impl FnOnce(&mut ExecCtx<'_>) -> T,
) -> (T, AloneAudit) {
    // SAFETY: `ctx` is borrowed for this call and used again only after
    // the branch finishes running, below
    let mut b = unsafe { Branch::new(ctx) };
    // a branch alone is no fork level
    let shared = Shared { fork_depth: ctx.fork_depth, ..Shared::of(ctx) };
    let t = f(&mut shared.ctx(&mut b));
    let effects = b.rt.log.iter().filter_map(RtOp::effect).collect();
    let own = b
        .event
        .variables
        .map
        .iter()
        .map(|(&id, tv)| {
            let pre = ctx.rt.store_get(&id).map(|(s, _)| s.clone());
            (id, tv.clone(), pre)
        })
        .collect();
    let store_deltas =
        b.rt.store
            .iter()
            .map(|(&var, post)| {
                let pre = ctx.rt.store_get_var(Var(var)).cloned();
                (var, pre, post.clone())
            })
            .collect();
    let paths_changed =
        b.rt.ref_paths
            .iter()
            .filter(|(id, post)| ctx.rt.ref_path(id) != post.as_ref())
            .map(|(&id, _)| id)
            .collect();
    merge_in_order(ctx, [b]);
    (t, AloneAudit { effects, own, store_deltas, paths_changed })
}

#[inline]
fn maybe_with_control<T>(in_cycle: bool, control: &Control, f: impl FnOnce() -> T) -> T {
    if in_cycle { with_control(control, f) } else { f() }
}

/// Run `f`, one part of a fork, on a thread of the pool: under the
/// runtime's control (when the caller was inside a cycle), the caller's
/// tokio runtime and the forking thread's compile context, its share of
/// `live` given back when it ends, or unwinds. Clears any kernel
/// environment and parallel loan inherited from an enclosing kernel
/// worker frame.
pub(crate) fn as_part<T>(
    control: &Control,
    tokio: Option<&tokio::runtime::Handle>,
    live: &Live,
    f: impl FnOnce() -> T,
) -> T {
    maybe_with_control(live.in_cycle, control, || {
        let _env = crate::Restore::replace(
            &crate::fusion::emit_helpers::KERNEL_ENV,
            std::ptr::null(),
        );
        let _total = crate::Restore::replace(
            &crate::fusion::emit_helpers::DEFERRED_TOTAL,
            std::ptr::null(),
        );
        crate::fusion::par_loop::with_par_loan(None, || {
            let _tokio = tokio.map(|h| h.enter());
            let _cx = live.cx.clone().enter();
            let _part = live.part();
            f()
        })
    })
}

/// One part of a [`fork_each`]: its branch and its result.
struct Part<P, T> {
    branch: Branch,
    part: Option<P>,
    out: Option<T>,
}

/// Run `f` over each of `parts` on a branch of its own, every branch
/// forked from `ctx` (siblings, one level down), and merge them back in
/// order: no part sees what another did, and `ctx` ends as the serial
/// evaluation of the parts in order would leave it. The results, in
/// order.
pub fn fork_each<P, T, F>(
    ctx: &mut ExecCtx<'_>,
    parts: impl IntoIterator<Item = P>,
    f: F,
) -> Vec<T>
where
    P: Send,
    T: Send,
    F: Fn(&mut ExecCtx<'_>, P) -> T + Sync,
{
    if ctx.control.eval_pool().is_none() {
        return parts.into_iter().map(|p| f(ctx, p)).collect();
    }
    debug_assert!(!ctx.deferred_pending(), "a fork over unapplied compile work");
    let mut branches: Vec<Part<P, T>> = parts
        .into_iter()
        // SAFETY: `ctx` is borrowed for this call and used again only after
        // every branch merged, in order, below
        .map(|p| Part { branch: unsafe { Branch::new(ctx) }, part: Some(p), out: None })
        .collect();
    let shared = Shared::of(ctx);
    let control = ctx.control.clone();
    let control = &*control;
    control.forked();
    let tokio = tokio::runtime::Handle::try_current().ok();
    let live = Live::start(control, branches.len());
    on_pool(control, |pool| {
        pool.for_each(&mut branches, |b| {
            // a part may run on any thread of the pool
            as_part(control, tokio.as_ref(), &live, || {
                let part = b.part.take().expect("a part");
                b.out = Some(f(&mut shared.ctx(&mut b.branch), part));
            })
        })
    });
    if branches.first().is_some_and(|b| b.branch.rt.reads.is_some()) {
        let all: SmallVec<[&Branch; 16]> = branches.iter().map(|b| &b.branch).collect();
        audit_in_order(&all);
    }
    let mut out = Vec::with_capacity(branches.len());
    let parts = branches.drain(..).map(|Part { branch, part: _, out: o }| {
        out.push(o.expect("every part ran"));
        branch
    });
    merge_in_order(ctx, parts);
    out
}

/// Update `items`, instances of functions the runtime started (a
/// server's requests), `old_len` of them standing and the rest fresh:
/// in order or forked in ranges where `site` says it pays, as a
/// collection's slots are. `site` decides whether the instances are
/// independent once ([`SlotSite::decide_siblings`]) and keeps the
/// decision until the caller redecides it, as instances of one function
/// stand for each other. A fresh instance's call binds here first, so no
/// branch compiles; `call` is an item's call. The results, in item
/// order.
pub fn fork_instances<T, O, F>(
    ctx: &mut ExecCtx<'_>,
    site: &mut SlotSite,
    items: &mut [T],
    old_len: usize,
    call: for<'a> fn(&'a mut T) -> &'a mut Node,
    f: F,
) -> Vec<O>
where
    T: Send,
    O: Send,
    F: Fn(&mut ExecCtx<'_>, &mut T) -> O + Sync,
{
    for item in items.iter_mut() {
        if let Some(cs) =
            call(item).downcast_mut::<CallNode>().and_then(CallNode::call_mut)
        {
            cs.prebind(ctx)
        }
    }
    if ctx.deferred_pending() {
        ctx.apply_deferred();
    }
    {
        let calls: LPooled<Vec<&Node>> = items.iter_mut().map(|i| &*call(i)).collect();
        site.decide_siblings(ctx, calls.len(), calls.iter().copied());
    }
    let in_order = |ctx: &mut ExecCtx<'_>, items: &mut [T]| -> Vec<O> {
        items.iter_mut().map(|item| f(ctx, item)).collect()
    };
    let in_ranges =
        |ctx: &mut ExecCtx<'_>, items: &mut [T], grain: usize, timed: &mut Parts| {
            let grain = grain.max(1);
            if items.len() < 2 * grain {
                return in_order(ctx, items);
            }
            let ranges = fork_each(ctx, items.chunks_mut(grain), |c, part| {
                let t0 = cost::ticks();
                let out = in_order(c, part);
                (out, cost::ticks_since(t0))
            });
            let mut out = Vec::with_capacity(items.len());
            for (mut part, ticks) in ranges {
                timed.add(ticks);
                out.append(&mut part);
            }
            out
        };
    if site.in_order() {
        return in_order(ctx, items);
    }
    let (standing, fresh) = items.split_at_mut(old_len.min(items.len()));
    let n = standing.len();
    let out = match site.plan(ctx, n) {
        SlotPlan::Serial => in_order(ctx, standing),
        SlotPlan::Measure(t0) => {
            let out = in_order(ctx, standing);
            site.measured(t0, n);
            out
        }
        SlotPlan::Fork { grain } => {
            let (t0, mut parts) = (cost::ticks(), Parts::default());
            let out = in_ranges(ctx, standing, grain, &mut parts);
            site.forked(t0, n, &parts);
            out
        }
    };
    site.fresh
        .run(
            ctx,
            fresh,
            n,
            out,
            |ctx, item, _| Some(vec![f(ctx, item)]),
            |ctx, items, _, grain| {
                Some(match grain {
                    None => in_order(ctx, items),
                    Some(grain) => in_ranges(ctx, items, grain, &mut Parts::default()),
                })
            },
            |mut a, mut b| {
                a.append(&mut b);
                a
            },
        )
        .expect("an instance update is not interrupted")
}

/// Run `f` over each of `parts` in a compile task of its own, every task
/// forked from `ctx`'s compile state, on the evaluation pool, and join
/// the tasks back in order. A task compiles; it evaluates nothing.
pub(crate) fn compile_each<P, F>(
    ctx: &mut ExecCtx<'_>,
    parts: impl IntoIterator<Item = P>,
    f: F,
) where
    P: Send,
    F: Fn(&mut CompileCtx, P) + Sync,
{
    let mut tasks: Vec<(CompileCtx, Option<P>)> = {
        let cx: &mut CompileCtx = ctx;
        parts.into_iter().map(|p| (cx.fork(), Some(p))).collect()
    };
    let control = ctx.control.clone();
    let control = &*control;
    control.build_forked();
    let tokio = tokio::runtime::Handle::try_current().ok();
    let live = Live::start(control, tasks.len());
    let run = |(task, p): &mut (CompileCtx, Option<P>)| {
        as_part(control, tokio.as_ref(), &live, || {
            task.run_task(|task| f(task, p.take().expect("a part")));
        })
    };
    match control.eval_pool() {
        Some(_) => on_pool(control, |pool| pool.for_each(&mut tasks, run)),
        None => tasks.iter_mut().for_each(run),
    }
    for (task, _) in tasks.drain(..) {
        ctx.cx.join(task)
    }
}

/// Run `a` and `b` as two branches forked from `ctx` and merge them back,
/// `a`'s first: neither sees what the other did, and `ctx` ends as the
/// serial evaluation of `a` then `b` would leave it.
pub fn fork_join<A, B, RA, RB>(ctx: &mut ExecCtx<'_>, a: A, b: B) -> (RA, RB)
where
    A: FnOnce(&mut ExecCtx<'_>) -> RA + Send,
    B: FnOnce(&mut ExecCtx<'_>) -> RB + Send,
    RA: Send,
    RB: Send,
{
    if ctx.control.eval_pool().is_none() {
        return (a(ctx), b(ctx));
    }
    debug_assert!(!ctx.deferred_pending(), "a fork over unapplied compile work");
    // SAFETY: `ctx` is borrowed for this call and used again only after
    // both branches merged, in order, below
    let (mut left, mut right) = unsafe { (Branch::new(ctx), Branch::new(ctx)) };
    let shared = Shared::of(ctx);
    let control = ctx.control.clone();
    let control = &*control;
    control.forked();
    let tokio = tokio::runtime::Handle::try_current().ok();
    let live = Live::start(control, 2);
    let (ra, rb) = on_pool(control, |pool| {
        pool.join(
            || {
                let _part = live.part();
                a(&mut shared.ctx(&mut left))
            },
            // the stolen side runs on a thread of its own
            || as_part(control, tokio.as_ref(), &live, || b(&mut shared.ctx(&mut right))),
        )
    });
    if right.rt.reads.is_some() {
        audit_in_order(&[&left, &right]);
    }
    merge_in_order(ctx, [left, right]);
    (ra, rb)
}

/// `GRAPHIX_PAR_AUDIT`: `reader` read nothing `sibling` (on its `side`)
/// published this cycle.
fn audit(
    reads: &IntSet<BindId>,
    sibling: &Event,
    sibling_rt: &ForkRt,
    reader: &Event,
    reader_rt: &ForkRt,
    side: &str,
) {
    let own = |ev: &Event, rt: &ForkRt, id: &BindId| {
        ev.variables.map.contains_key(id)
            || rt.store.contains_key(id)
            || rt.ref_paths.contains_key(id)
    };
    for id in reads {
        if own(sibling, sibling_rt, id) && !own(reader, reader_rt, id) {
            panic!(
                "GRAPHIX_PAR_AUDIT: a forked branch read {id:?}, which its \
                 {side} sibling published in the same cycle"
            )
        }
    }
}

/// Whether every worker of the running cycle's evaluation pool has a
/// part to run. A fork made then only queues behind them, and a fork
/// costs its branches and merge whether or not another worker takes a
/// part.
pub(crate) fn saturated() -> bool {
    with_current_control(|c| c.is_some_and(Control::eval_saturated))
}

/// The workers of the running cycle's evaluation pool, else those a
/// pool is built with.
pub(crate) fn eval_workers() -> usize {
    with_current_control(|c| c.map_or_else(eval_threads, Control::eval_workers))
}

/// `n` parts forked: each gives its share back when it finishes. Made
/// on the forking thread, it carries that thread's compile context to
/// the parts.
pub(crate) struct Live<'a> {
    control: &'a Control,
    n: AtomicUsize,
    cx: TaskContext,
    in_cycle: bool,
}

impl<'a> Live<'a> {
    pub(crate) fn start(control: &'a Control, n: usize) -> Self {
        control.add_live_parts(n as isize);
        Live {
            control,
            n: AtomicUsize::new(n),
            cx: TaskContext::current(),
            in_cycle: with_current_control(|c| c.is_some()),
        }
    }

    /// One part's share, given back when it drops.
    pub(crate) fn part(&self) -> LivePart<'_, 'a> {
        LivePart(self)
    }
}

/// A part's share of a [`Live`].
pub(crate) struct LivePart<'b, 'a>(&'b Live<'a>);

impl Drop for LivePart<'_, '_> {
    fn drop(&mut self) {
        self.0.n.fetch_sub(1, Ordering::Relaxed);
        self.0.control.add_live_parts(-1);
    }
}

/// A part that unwound, or never ran, gives its count back here.
impl Drop for Live<'_> {
    fn drop(&mut self) {
        self.control.add_live_parts(-(*self.n.get_mut() as isize));
    }
}

/// Run `f`, a fork's parallel part, on the evaluation pool: entered here
/// from the runtime's own thread, so a cycle's serial work stays there,
/// and joined in place by a fork already on the pool.
pub(crate) fn on_pool<T: Send>(
    control: &Control,
    f: impl FnOnce(&EvalPool) -> T + Send,
) -> T {
    let pool = control.eval_pool().expect("a pool before forking");
    if pool.on_worker() {
        return f(pool);
    }
    let in_cycle = with_current_control(|c| c.is_some());
    let tokio = tokio::runtime::Handle::try_current().ok();
    let cx = TaskContext::current();
    pool.install(|| {
        maybe_with_control(in_cycle, control, || {
            let _tokio = tokio.as_ref().map(|h| h.enter());
            let _cx = cx.enter();
            f(pool)
        })
    })
}

/// Forks nest at most this deep: a branch this deep runs its fork
/// points serially. Every lookup a branch makes walks at most this many
/// layers, and binary splits this deep already outnumber any machine's
/// cores many times over.
pub const MAX_FORK_DEPTH: u8 = 16;

/// Run `a` then `b`, the two children of `site`, or fork them where the
/// site's plan says.
#[inline]
pub fn join2<A, B, RA, RB>(
    site: &mut ForkSite,
    ctx: &mut ExecCtx<'_>,
    a: A,
    b: B,
) -> (RA, RB)
where
    A: FnOnce(&mut ExecCtx<'_>) -> RA + Send,
    B: FnOnce(&mut ExecCtx<'_>) -> RB + Send,
    RA: Send,
    RB: Send,
{
    match site.plan(ctx, 2) {
        Plan::Serial => (a(ctx), b(ctx)),
        Plan::Measure(mut m) => {
            let ra = m.time(0, || a(ctx));
            let rb = m.time(1, || b(ctx));
            m.done(2);
            (ra, rb)
        }
        Plan::Fork(_) => fork_join(ctx, a, b),
    }
}

/// Run `f` timed as child `i` when measuring.
#[inline]
pub fn timed<T>(
    meter: &mut Option<&mut Meter<'_>>,
    i: usize,
    f: impl FnOnce() -> T,
) -> T {
    match meter {
        Some(m) => m.time(i, f),
        None => f(),
    }
}

/// What forked branches share through their parent links is safe to read
/// from several threads at once: the raw links bypass the compiler's own
/// check, so it is made here.
#[allow(dead_code)]
fn shared_across_branches() {
    fn sync<T: Sync>() {}
    sync::<CompileCtx>();
    sync::<Layered<TagValue>>();
    sync::<RtView<'static>>();
    sync::<Event>();
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn var_aliases_name_their_variables_only() {
        let ids: Vec<BindId> =
            (0..FILTER_WORDS * 64 + 8).map(|_| BindId::new()).collect();
        let outer = ids[0];
        // ids[2] and ids[FILTER_WORDS * 64 + 2] share a filter bit
        let inner = [ids[2], ids[6], ids[FILTER_WORDS * 64 + 5]];
        let aliases = VarAliases::new(inner.iter().map(|id| (*id, outer)).collect(), 0);
        for id in inner {
            assert_eq!(aliases.var(id), outer)
        }
        for id in [
            ids[0],
            ids[1],
            ids[3],
            ids[FILTER_WORDS * 64 + 2],
            ids[FILTER_WORDS * 64 + 7],
        ] {
            assert_eq!(aliases.var(id), id)
        }
        let none = VarAliases::default();
        for id in inner.iter().chain([&outer]) {
            assert_eq!(none.var(*id), *id)
        }
    }

    #[test]
    fn sibling_merges_keep_every_join() {
        let (a, b, x, y) = (BindId::new(), BindId::new(), BindId::new(), BindId::new());
        let mut parent = Layered::<u32>::default();
        let mut first = unsafe { parent.fork() };
        let mut second = unsafe { parent.fork() };
        first.aliases = VarAliases::new([(a, x)].into_iter().collect(), 0);
        second.aliases = VarAliases::new([(b, y)].into_iter().collect(), 0);
        parent.merge(first);
        parent.merge(second);
        assert_eq!(parent.aliases.var(a), x);
        assert_eq!(parent.aliases.var(b), y);
    }

    #[test]
    fn a_table_absorbed_out_of_order_keeps_the_later_reading() {
        let (a, b, x, y) = (BindId::new(), BindId::new(), BindId::new(), BindId::new());
        let mut parent = VarAliases::default();
        parent.absorb(&VarAliases::new([(a, x), (b, y)].into_iter().collect(), 5));
        parent.absorb(&VarAliases::new([(a, x)].into_iter().collect(), 3));
        assert_eq!((parent.var(a), parent.var(b), parent.read_at()), (x, y, 5));
        parent.absorb(&VarAliases::new(IntMap::default(), 7));
        assert_eq!((parent.var(a), parent.var(b), parent.read_at()), (x, y, 7));
        let mut empty = VarAliases::default();
        empty.absorb(&VarAliases::new(IntMap::default(), 2));
        assert_eq!(empty.read_at(), 2);
    }

    /// `n` bindings, each another's variable, joined one at a time.
    fn grown(n: usize) -> (VarAliases, Vec<(BindId, BindId)>) {
        let pairs: Vec<_> = (0..n).map(|_| (BindId::new(), BindId::new())).collect();
        let mut table = VarAliases::default();
        for (i, (inner, outer)) in pairs.iter().enumerate() {
            table = table.updated([(*inner, Some(*outer))], i as u64 + 1)
        }
        (table, pairs)
    }

    /// How many pairs of `of` a comparison with `with` names.
    fn visited(of: &VarAliases, with: &VarAliases) -> usize {
        let mut n = 0;
        of.maybe_lacked(with, |_, _| n += 1);
        n
    }

    /// The most pairs a comparison of two tables that share subtrees names
    /// for one changed binding: at most those of the leaf and the inner
    /// nodes on its path.
    const PER_CHANGE: usize = 64;

    #[test]
    fn a_table_made_from_another_is_compared_by_what_changed() {
        for n in [64, 4096] {
            let (old, pairs) = grown(n);
            let (gone, outer) = pairs[n / 2];
            let (joined, to) = (BindId::new(), BindId::new());
            let later = old.updated([(gone, None), (joined, Some(to))], n as u64 + 1);
            assert_eq!(visited(&old, &later), 1);
            assert!(visited(&later, &old) <= 2 * PER_CHANGE);
            let mut left = vec![];
            old.each_left(&later, |inner, outer| left.push((inner, outer)));
            assert_eq!(left, [(gone, outer)]);
            let kept = later.with_kept(&old);
            assert_eq!(
                (kept.var(gone), kept.var(joined), kept.len()),
                (outer, to, n + 1)
            );
            let rebuilt = VarAliases::new(pairs.iter().copied().collect(), 0);
            left.clear();
            rebuilt.each_left(&later, |inner, outer| left.push((inner, outer)));
            assert_eq!(left, [(gone, outer)]);
        }
    }

    #[test]
    fn sibling_tables_are_compared_by_what_changed() {
        let n = 4096;
        let (base, pairs) = grown(n);
        let (gone, outer) = pairs[n / 2];
        let [a, x, b, y, c, z] = [(); 6].map(|_| BindId::new());
        let first = base.updated([(a, Some(x)), (gone, None)], n as u64 + 1);
        let second = base.updated([(b, Some(y))], n as u64 + 2);
        let third = second.updated([(c, Some(z))], n as u64 + 3);
        for (of, with, changes) in [
            (&first, &second, 3),
            (&second, &first, 3),
            (&base, &third, 2),
            (&third, &first, 4),
        ] {
            assert!(visited(of, with) <= changes * PER_CHANGE);
        }
        let mut left = vec![];
        first.each_left(&third, |inner, outer| left.push((inner, outer)));
        assert_eq!(left, [(a, x)]);
        left.clear();
        third.each_left(&first, |inner, outer| left.push((inner, outer)));
        left.sort_unstable();
        let mut want = [(gone, outer), (b, y), (c, z)];
        want.sort_unstable();
        assert_eq!(left, want);
        for (top, under) in [(&first, &third), (&third, &first)] {
            let kept = top.with_kept(under);
            assert_eq!(
                (kept.var(a), kept.var(b), kept.var(c), kept.var(gone), kept.len()),
                (x, y, z, outer, n + 3)
            );
            assert!(visited(&kept, top) <= 4 * PER_CHANGE);
        }
    }

    #[test]
    fn a_table_that_lacks_pairs_of_the_kept_one_is_built_on_it() {
        for n in [64, 4096] {
            let (kept, pairs) = grown(n);
            let few: IntMap<BindId, BindId> = pairs[..4].iter().copied().collect();
            let fewer = VarAliases::new(few.clone(), n as u64 + 1);
            assert!(fewer.with_kept(&kept).same(&kept));
            let (joined, to) = (BindId::new(), BindId::new());
            let more = VarAliases::new(
                few.into_iter().chain([(joined, to)]).collect(),
                n as u64 + 2,
            );
            let taken = more.with_kept(&kept);
            assert_eq!(visited(&kept, &taken), 0);
            let (inner, outer) = pairs[n - 1];
            assert_eq!(
                (taken.var(joined), taken.var(inner), taken.len(), taken.read_at()),
                (to, outer, n + 1, n as u64 + 2)
            );
        }
    }

    /// How many pairs of `of` a comparison with the whole of `with` names.
    fn visited_against(of: &VarAliases, with: &VarAliases) -> usize {
        let mut n = 0;
        of.each_unshared(with, |_, _| n += 1);
        n
    }

    #[test]
    fn a_table_of_a_lineage_the_kept_one_took_in_is_compared_by_its_steps() {
        let n = 4096;
        let (mut child, pairs) = grown(n);
        let mut parent = child.clone();
        let (mut most, mut whole) = (0, 0);
        for step in 0..16u64 {
            let retired: Vec<_> = pairs
                .iter()
                .skip(step as usize)
                .step_by(32)
                .map(|(id, _)| (*id, None))
                .collect();
            child = child.updated(retired, n as u64 + 2 * step);
            let (to, outer) = (BindId::new(), BindId::new());
            child = child.updated([(to, Some(outer))], n as u64 + 2 * step + 1);
            let (taken, visited) = child.with_kept_counting(&parent);
            assert_eq!((taken.var(to), taken.len()), (outer, n + step as usize + 1));
            if step > 0 {
                most = most.max(visited);
                whole = visited_against(&child, &parent)
            }
            parent = taken;
        }
        assert!(most <= 2 * PER_CHANGE, "{most}");
        assert!(whole > 4 * PER_CHANGE, "{whole}");
    }

    #[test]
    fn absorbing_a_lineage_keeps_the_union_of_its_readings() {
        let ids: Vec<BindId> = (0..300).map(|_| BindId::new()).collect();
        let outers: Vec<BindId> = (0..8).map(|_| BindId::new()).collect();
        let mut seed = 0x9e37_79b9_7f4a_7c15u64;
        let mut below = move |n: usize| {
            seed ^= seed << 13;
            seed ^= seed >> 7;
            seed ^= seed << 17;
            (seed % n as u64) as usize
        };
        let mut child = VarAliases::default();
        let mut parent = VarAliases::default();
        for step in 1..800u64 {
            let changes: Vec<_> = (0..=below(5))
                .map(|_| {
                    let id = ids[below(ids.len())];
                    (id, (below(3) != 0).then(|| outers[below(outers.len())]))
                })
                .collect();
            child = child.updated(changes, step);
            if below(7) == 0 {
                let gone: Vec<_> = (0..4).map(|_| ids[below(ids.len())]).collect();
                parent = parent.without(&gone)
            }
            let before = parent.clone();
            parent.absorb(&child);
            for id in ids.iter() {
                let want = child.listed(*id).or(before.listed(*id));
                assert_eq!(parent.listed(*id), want, "step {step}");
            }
            assert_eq!(parent.read_at(), step.max(before.read_at()));
        }
    }

    #[test]
    fn a_table_changed_in_steps_names_what_its_model_does() {
        let ids: Vec<BindId> = (0..300).map(|_| BindId::new()).collect();
        let outers: Vec<BindId> = (0..8).map(|_| BindId::new()).collect();
        let mut seed = 0x2545_f491_4f6c_dd1du64;
        let mut below = move |n: usize| {
            seed ^= seed << 13;
            seed ^= seed >> 7;
            seed ^= seed << 17;
            (seed % n as u64) as usize
        };
        let mut model: IntMap<BindId, BindId> = IntMap::default();
        let mut table = VarAliases::default();
        let mut rebuilt = 0;
        for step in 1..600u64 {
            let mut changes: IntMap<BindId, Option<BindId>> = IntMap::default();
            for _ in 0..=below(6) {
                let id = ids[below(ids.len())];
                let removal = below(3) == 0 || (step > 300 && below(2) == 0);
                changes.insert(id, (!removal).then(|| outers[below(outers.len())]));
            }
            let later = table.updated(changes.iter().map(|(id, to)| (*id, *to)), step);
            let mut want: Vec<(BindId, BindId)> = changes
                .iter()
                .filter_map(|(id, to)| match (model.get(id), to) {
                    (Some(outer), None) => Some((*id, *outer)),
                    _ => None,
                })
                .collect();
            for (id, to) in changes.iter() {
                match to {
                    Some(outer) => model.insert(*id, *outer),
                    None => model.remove(id),
                };
            }
            let mut left = vec![];
            table.each_left(&later, |inner, outer| left.push((inner, outer)));
            left.sort_unstable();
            want.sort_unstable();
            assert_eq!(left, want);
            for id in ids.iter().chain(outers.iter()) {
                assert_eq!(later.var(*id), model.get(id).copied().unwrap_or(*id));
            }
            assert_eq!(later.len(), model.len());
            let fresh = VarAliases::new(model.clone(), step);
            for (top, under) in [(&later, &table), (&table, &later), (&fresh, &table)] {
                let kept = top.with_kept(under);
                let mut len = 0;
                for id in ids.iter().chain(outers.iter()) {
                    let want = top.listed(*id).or(under.listed(*id));
                    len += want.is_some() as usize;
                    assert_eq!(kept.var(*id), want.unwrap_or(*id));
                }
                assert_eq!(kept.len(), len);
            }
            if !left.is_empty() && later.aliases.as_ref().is_some_and(|a| a.stale == 0) {
                rebuilt += 1
            }
            table = later
        }
        assert!(rebuilt > 0, "no filter was built again");
    }

    #[test]
    #[should_panic(expected = "right sibling published")]
    fn audit_in_order_catches_earlier_branch_reading_later_siblings_publication() {
        let mut state = crate::rt::GXRt::new_state().expect("new_state");
        let ctx = state.view();
        let x = BindId::new();
        // SAFETY: `ctx` outlives both branches and is not mutated while they exist.
        let mut left = unsafe { Branch::new(&ctx) };
        let mut right = unsafe { Branch::new(&ctx) };
        left.rt.reads = Some(Mutex::new(IntSet::from_iter([x])));
        right.rt.reads = Some(Mutex::new(IntSet::default()));
        right.rt.store.insert(x, Some((TagValue::fired(Value::I64(1)), Stamp::at(0))));
        audit_in_order(&[&left, &right]);
    }

    #[test]
    fn queued_writes_tracks_branch_writes_patches_and_merges() {
        let mut state = crate::rt::GXRt::new_state().expect("new_state");
        let x = BindId::new();
        let y = BindId::new();
        let mut ctx = state.view();
        // SAFETY: `ctx` is only read while `parent` exists and merged after.
        let mut parent = unsafe { Branch::new(&ctx) };
        let shared = Shared::of(&ctx);
        {
            let mut pctx = shared.ctx(&mut parent);
            pctx.rt.set_var(x, Value::I64(1));
            pctx.rt.patch_var(x, Path::default(), Value::I64(2), None);
            assert_eq!(pctx.rt.waiting_writes(&x), 2);
            // SAFETY: `pctx` is only read while `child` exists.
            let mut child = unsafe { Branch::new(&pctx) };
            let cshared = Shared::of(&pctx);
            {
                let mut cctx = cshared.ctx(&mut child);
                assert_eq!(cctx.rt.waiting_writes(&x), 2);
                cctx.rt.set_level(x, Value::I64(3));
                cctx.rt.patch_level(y, Path::default(), Value::I64(4));
                assert_eq!(cctx.rt.waiting_writes(&x), 3);
                assert_eq!(cctx.rt.waiting_writes(&y), 1);
            }
            pctx.rt.merge(child.rt, false);
            assert_eq!(pctx.rt.waiting_writes(&x), 3);
            assert_eq!(pctx.rt.waiting_writes(&y), 1);
            pctx.rt.forget_writes(y);
            assert_eq!(pctx.rt.waiting_writes(&y), 0);
        }
        ctx.rt.merge(parent.rt, false);
        assert_eq!(ctx.rt.waiting_writes(&x), 3);
        assert_eq!(ctx.rt.waiting_writes(&y), 0);
    }

    #[test]
    fn as_part_clears_kernel_env_and_par_loan() {
        let state = crate::rt::GXRt::new_state().expect("new_state");
        let control = state.control.clone();
        let live = Live::start(&control, 1);
        let env_ptr = &state.env as *const crate::env::Env;
        let total = std::sync::atomic::AtomicU64::new(0);
        let total_ptr = &total as *const std::sync::atomic::AtomicU64;
        let _env =
            crate::Restore::replace(&crate::fusion::emit_helpers::KERNEL_ENV, env_ptr);
        let _total = crate::Restore::replace(
            &crate::fusion::emit_helpers::DEFERRED_TOTAL,
            total_ptr,
        );
        assert!(!crate::fusion::emit_helpers::KERNEL_ENV.with(|c| c.get()).is_null());
        assert!(!crate::fusion::emit_helpers::DEFERRED_TOTAL.with(|c| c.get()).is_null());
        as_part(&control, None, &live, || {
            assert!(crate::fusion::emit_helpers::KERNEL_ENV.with(|c| c.get()).is_null());
            assert!(
                crate::fusion::emit_helpers::DEFERRED_TOTAL.with(|c| c.get()).is_null()
            );
        });
        assert_eq!(crate::fusion::emit_helpers::KERNEL_ENV.with(|c| c.get()), env_ptr);
        assert_eq!(
            crate::fusion::emit_helpers::DEFERRED_TOTAL.with(|c| c.get()),
            total_ptr
        );
    }

    #[test]
    fn alone_audited_captures_pre_branch_store_and_paths() {
        let mut state = crate::rt::GXRt::new_state().expect("new_state");
        let x = BindId::new();
        let y = BindId::new();
        let z = BindId::new();
        let same_cell = BindId::new();
        let new_cell = BindId::new();
        let mut ctx = state.view();
        ctx.rt.store_insert(x, TagValue::stale(Value::I64(1)));
        ctx.rt.set_ref_path(same_cell, RefPath::At(x, Path::default()));

        let (ret, audit) = alone_audited(&mut ctx, |ctx| {
            ctx.rt.store_insert(x, TagValue::stale(Value::I64(2)));
            ctx.event.variables.insert(x, TagValue::stale(Value::I64(2)));
            ctx.rt.store_insert(y, TagValue::stale(Value::I64(10)));
            ctx.rt.set_ref_path(same_cell, RefPath::At(x, Path::default()));
            ctx.rt.set_ref_path(new_cell, RefPath::At(y, Path::default()));
            ctx.rt.set_var(z, Value::I64(99));
            42
        });

        assert_eq!(ret, 42);
        assert_eq!(audit.effects.as_slice(), &["set_var"]);
        assert_eq!(audit.own.len(), 1);
        assert_eq!(audit.own[0].0, x);
        assert_eq!(audit.own[0].1.clone().value(), Value::I64(2));
        assert_eq!(
            audit.own[0].2.as_ref().map(|t| t.clone().value()),
            Some(Value::I64(1))
        );
        let dx = audit.store_deltas.iter().find(|(id, _, _)| *id == x).expect("x delta");
        assert_eq!(dx.1.as_ref().map(|(t, _)| t.clone().value()), Some(Value::I64(1)));
        assert_eq!(dx.2.as_ref().map(|(t, _)| t.clone().value()), Some(Value::I64(2)));
        let dy = audit.store_deltas.iter().find(|(id, _, _)| *id == y).expect("y delta");
        assert!(dy.1.is_none());
        assert_eq!(dy.2.as_ref().map(|(t, _)| t.clone().value()), Some(Value::I64(10)));
        assert_eq!(audit.paths_changed.as_slice(), &[new_cell]);
        assert_eq!(ctx.rt.store_value(&x), Some(Value::I64(2)));
        assert_eq!(ctx.rt.store_value(&y), Some(Value::I64(10)));
        assert_eq!(ctx.rt.ref_path(&new_cell), Some(&RefPath::At(y, Path::default())));
    }

    #[test]
    fn on_pool_and_as_part_preserve_cycle_control_state() {
        let state = crate::rt::GXRt::new_state().expect("new_state");
        let control = state.control.clone();
        assert!(with_current_control(|c| c.is_none()));

        let live = Live::start(&control, 1);
        as_part(&control, None, &live, || {
            assert!(with_current_control(|c| c.is_none()));
        });
        if control.eval_pool().is_some() {
            let seen_pool = on_pool(&control, |pool| {
                let live = Live::start(&control, 2);
                let mut items = [0u8, 1];
                let mut parts = Vec::new();
                pool.map(&mut items, &mut parts, |_| {
                    as_part(&control, None, &live, || {
                        with_current_control(|c| c.is_some())
                    })
                });
                (with_current_control(|c| c.is_some()), parts)
            });
            assert_eq!(seen_pool, (false, vec![false, false]));
        }

        with_control(&control, || {
            let live = Live::start(&control, 1);
            as_part(&control, None, &live, || {
                assert!(with_current_control(|c| c.is_some()));
            });
            if control.eval_pool().is_some() {
                let seen_pool = on_pool(&control, |pool| {
                    let live = Live::start(&control, 2);
                    let mut items = [0u8, 1];
                    let mut parts = Vec::new();
                    pool.map(&mut items, &mut parts, |_| {
                        as_part(&control, None, &live, || {
                            with_current_control(|c| c.is_some())
                        })
                    });
                    (with_current_control(|c| c.is_some()), parts)
                });
                assert_eq!(seen_pool, (true, vec![true, true]));
            }
        });
    }

    #[test]
    fn var_aliases_by_value_drop_and_filter_sharing() {
        let [a, b, x, y] = [(); 4].map(|_| BindId::new());
        let mut rt = crate::rt::GXRt::new();
        rt.set_var_aliases(VarAliases::new([(a, x)].into_iter().collect(), 2));
        // Uniquely-owned VarAliases passed by value and dropped on early return.
        rt.set_var_aliases(VarAliases::new([(b, y)].into_iter().collect(), 1));
        assert_eq!(rt.var_of(a).id(), x);
        assert_eq!(rt.var_of(b).id(), b);

        let mut layered = Layered::<i64>::default();
        layered.set_aliases(VarAliases::new([(a, x)].into_iter().collect(), 1));
        layered.set_aliases(VarAliases::new([(b, y)].into_iter().collect(), 2));
        assert_eq!(layered.aliases().var(b), y);

        let base = VarAliases::new([(a, x)].into_iter().collect(), 1);
        let same_bit = base.updated([(a, Some(y))], 2);
        assert!(Arc::ptr_eq(
            base.filter.as_ref().unwrap(),
            same_bit.filter.as_ref().unwrap()
        ));
        assert_eq!(base.var(a), x);
        assert_eq!(same_bit.var(a), y);

        let new_bit = same_bit.updated([(b, Some(x))], 3);
        assert_eq!(new_bit.var(a), y);
        assert_eq!(new_bit.var(b), x);
        assert_eq!(same_bit.var(b), b);
    }

    #[test]
    fn fork_rt_unref_masks_parent_readers() {
        let [x, y] = [(); 2].map(|_| BindId::new());
        let mk =
            || Reader { root: ExprId::new(), boundary: None, late: true, read: None };
        let (r1, r2) = (mk(), mk());
        let mut state = crate::rt::GXRt::new_state().expect("new_state");
        state.rt.ref_var(x, r1.clone());
        state.rt.ref_var(y, r1.clone());
        state.rt.ref_var(y, r1.clone());

        let ctx = state.view();
        let mut fork_rt = unsafe { ForkRt::new(&ctx.rt) };
        let mut fork = RtView::Fork(&mut fork_rt);
        fork.unref_var(x, r1.clone());
        fork.ref_var(x, r2.clone());
        fork.unref_var(y, r1.clone());

        let mut xs = Vec::new();
        fork.each_reader(Var(x), &mut |r: &Reader| xs.push(r.clone()));
        assert_eq!(xs, vec![r2]);

        let mut ys = Vec::new();
        fork.each_reader(Var(y), &mut |r: &Reader| ys.push(r.clone()));
        assert_eq!(ys, vec![r1]);
    }

    #[test]
    fn fork_rt_set_var_aliases_migrates_left_alias_and_rewrites_late() {
        let [inner, outer] = [(); 2].map(|_| BindId::new());
        let r1 = Reader { root: ExprId::new(), boundary: None, late: true, read: None };
        let mut state = crate::rt::GXRt::new_state().expect("new_state");
        state
            .rt
            .set_var_aliases(VarAliases::new([(inner, outer)].into_iter().collect(), 1));
        state.rt.ref_var(inner, r1.clone());

        let ctx = state.view();
        let mut fork_rt = unsafe { ForkRt::new(&ctx.rt) };
        let mut fork = RtView::Fork(&mut fork_rt);
        fork.late_var(Var(outer), TagValue::fired(Value::I64(7)), r1.clone());
        fork.set_var_aliases(VarAliases::new(IntMap::default(), 2));

        let mut outer_readers = Vec::new();
        fork.each_reader(Var(outer), &mut |r: &Reader| outer_readers.push(r.clone()));
        assert!(outer_readers.is_empty());

        let mut inner_readers = Vec::new();
        fork.each_reader(Var(inner), &mut |r: &Reader| inner_readers.push(r.clone()));
        assert_eq!(inner_readers, vec![r1.clone()]);

        assert!(matches!(
            fork_rt.log.first(),
            Some(RtOp::Late(id, _, reader)) if id.id() == inner && *reader == r1
        ));
    }

    #[test]
    fn fork_rt_interrupted_merge_drops_side_effects_keeps_structural_ops() {
        let [x, y] = [(); 2].map(|_| BindId::new());
        let r1 = Reader { root: ExprId::new(), boundary: None, late: true, read: None };
        let mut state = crate::rt::GXRt::new_state().expect("new_state");
        let mut ctx = state.view();
        let mut fork_rt = unsafe { ForkRt::new(&ctx.rt) };
        {
            let mut fork = RtView::Fork(&mut fork_rt);
            fork.ref_var(x, r1.clone());
            fork.set_var(y, Value::I64(42));
            fork.set_timer(y, std::time::Duration::from_millis(10));
            assert!(fork.waiting_writes(&y) > 0);
        }

        ctx.rt.merge(fork_rt, true);
        let mut xs = Vec::new();
        ctx.rt.each_reader(Var(x), &mut |r: &Reader| xs.push(r.clone()));
        assert_eq!(xs, vec![r1]);
        assert_eq!(ctx.rt.waiting_writes(&y), 0);
    }
}
