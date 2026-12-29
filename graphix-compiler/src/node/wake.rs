//! The seq machine's fire tracking (`design/seq_blocks.md`): what a step,
//! a step's select and a call a step issues are owed of the fires they
//! did not see. A body owes and is owed nothing
//! (`design/bind_driven_bodies.md`, [`in_body`]).

use super::{VarRead, read_var};
use crate::{
    BindId, Event, ExecCtx, Refs, TagValue,
    branch::{Prior, Stamp, VarAliases},
    env::Env,
    event::EntryReads,
    expr::seq::is_step_entry,
    prune::BoundaryRef,
};
use netidx_value::Value;
use nohash::{IntMap, IntSet};
use parking_lot::Mutex;
use poolshark::local::LPooled;
use smallvec::SmallVec;
use std::{cell::Cell, iter::successors, mem};
use triomphe::Arc;

thread_local! {
    static STOPPED: Cell<Option<u64>> = const { Cell::new(None) };
    static EXTERNAL_REFS: Cell<bool> = const { Cell::new(false) };
}

/// Run `f` collecting only each subtree's free external refs, letting
/// bound `CallSite`s answer from their cached callee-ref sets.
pub(crate) fn with_external_refs<T>(f: impl FnOnce() -> T) -> T {
    let _restore = crate::Restore::replace(&EXTERNAL_REFS, true);
    f()
}

/// Whether the active `Refs` walk reads only external (`refed - bound`)
/// refs and may reuse a `CallSite`'s cached callee refs.
#[inline]
pub(crate) fn external_refs() -> bool {
    EXTERNAL_REFS.get()
}

/// Run `sleep`, the sleep of a body that stopped running in `cycle`: an
/// arm with nothing to pause is not slept at its deselect but when it is
/// next entered, or when the select around it sleeps.
pub(crate) fn asleep_since(cycle: u64, sleep: impl FnOnce()) {
    let _restore = crate::Restore::replace(&STOPPED, Some(cycle));
    sleep()
}

/// The cycle the body being put to sleep stopped running in: this one,
/// unless it is slept late ([`asleep_since`]).
pub(crate) fn stopped(ctx: &ExecCtx<'_>) -> u64 {
    STOPPED.get().unwrap_or_else(|| ctx.rt.cycle())
}

/// Recorded read cycles of one input across consumers/entries: stores the
/// latest read `(cycle, token)` and the latest cycle of any read by a
/// different token, exact for `exists (c, t) with t != cur && c >= fired`.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
struct LastRead {
    latest_cycle: u64,
    latest_token: u64,
    prev_other_cycle: Option<u64>,
}

impl LastRead {
    fn new(cycle: u64, token: u64) -> Self {
        Self { latest_cycle: cycle, latest_token: token, prev_other_cycle: None }
    }

    fn record(&mut self, cycle: u64, token: u64) {
        if token == self.latest_token {
            self.latest_cycle = self.latest_cycle.max(cycle);
        } else if cycle >= self.latest_cycle {
            self.prev_other_cycle = Some(self.latest_cycle);
            self.latest_cycle = cycle;
            self.latest_token = token;
        } else {
            self.prev_other_cycle =
                Some(self.prev_other_cycle.map_or(cycle, |p| p.max(cycle)));
        }
    }

    fn merge(&mut self, other: Self) {
        self.record(other.latest_cycle, other.latest_token);
        if let Some(c) = other.prev_other_cycle
            && self.latest_token == other.latest_token
        {
            self.prev_other_cycle = Some(self.prev_other_cycle.map_or(c, |p| p.max(c)));
        }
    }

    fn read_by_other_since(self, fired_at: u64, cur_token: u64) -> bool {
        if cur_token != self.latest_token {
            self.latest_cycle >= fired_at
        } else {
            self.prev_other_cycle.is_some_and(|c| c >= fired_at)
        }
    }
}

fn record_last_read(
    map: &mut IntMap<BindId, LastRead>,
    id: BindId,
    cycle: u64,
    token: u64,
) {
    match map.get_mut(&id) {
        Some(lr) => lr.record(cycle, token),
        None => {
            map.insert(id, LastRead::new(cycle, token));
        }
    }
}

fn remap_last_reads(
    aliases: &VarAliases,
    map: &mut Arc<IntMap<BindId, LastRead>>,
) -> bool {
    if !map.keys().any(|id| aliases.var(*id) != *id) {
        return false;
    }
    let m = Arc::make_mut(map);
    for (id, lr) in mem::take(m) {
        let var = aliases.var(id);
        match m.get_mut(&var) {
            Some(cur) => cur.merge(lr),
            None => {
                m.insert(var, lr);
            }
        }
    }
    true
}

/// Snapshot of an enclosing tracker's read history for [`CatchUp::read_after`].
#[derive(Debug, Clone)]
enum ReadHistory {
    /// A `SeqMachine` (or non-step-select) tracker: any read by a different
    /// step or an earlier entry of this step counts.
    Steps { last_read: Arc<IntMap<BindId, LastRead>>, cur_token: u64 },
    /// A `CFlag::SeqStep` select tracker: any read from an earlier run of the
    /// select (by any arm or guard), or an earlier entry of this same consumer
    /// in this run, counts; another arm's read in this same run does not.
    StepSelect {
        prev_run_read: Arc<IntMap<BindId, u64>>,
        consumer_reads: Arc<IntMap<BindId, LastRead>>,
        cur_token: u64,
    },
}

impl ReadHistory {
    fn read_after(&self, id: &BindId, cycle: u64) -> bool {
        match self {
            Self::Steps { last_read, cur_token } => last_read
                .get(id)
                .is_some_and(|lr| lr.read_by_other_since(cycle, *cur_token)),
            Self::StepSelect { prev_run_read, consumer_reads, cur_token } => {
                prev_run_read.get(id).is_some_and(|&at| at >= cycle)
                    || consumer_reads
                        .get(id)
                        .is_some_and(|lr| lr.read_by_other_since(cycle, *cur_token))
            }
        }
    }

    fn same_as(&self, other: &Self) -> bool {
        match (self, other) {
            (
                Self::Steps { last_read: a, cur_token: ta },
                Self::Steps { last_read: b, cur_token: tb },
            ) => Arc::ptr_eq(a, b) && ta == tb,
            (
                Self::StepSelect { prev_run_read: pa, consumer_reads: ca, cur_token: ta },
                Self::StepSelect { prev_run_read: pb, consumer_reads: cb, cur_token: tb },
            ) => Arc::ptr_eq(pa, pb) && Arc::ptr_eq(ca, cb) && ta == tb,
            _ => false,
        }
    }
}

/// What an evaluation catching up owes the inputs it learns only as it
/// runs (a callee bound at its dispatch, a reference's new target): the
/// fire of one written from `unseen` on, while the evaluating arm slept,
/// unless the innermost enclosing select that tracks it has no fire bit
/// for it.
#[derive(Debug)]
enum CatchUpKind {
    Tracker {
        /// The inputs the arms of this scope's select read.
        tracked: Arc<IntSet<BindId>>,
        /// Their fires no arm evaluation has read.
        pending: Arc<IntSet<BindId>>,
        /// Step-entry fires this consumer has not yet spent.
        entry_owed: Option<Arc<IntSet<BindId>>>,
        /// The pending fires this evaluation was owed: it read them, so it
        /// consumes their bits when it ends.
        taken: Mutex<IntSet<BindId>>,
        /// Enclosing read history relative to the currently running consumer entry.
        read: ReadHistory,
    },
    /// A call issued as a fresh frame ([`FreshFrame`]): every input that
    /// stands is owed, unless a select inside it tracks the input.
    Fresh,
    /// The scope of a body (a select's arm or guard, a paused
    /// collection's slots, an absent call's instance): it owes nothing.
    Body,
    /// An ordinary-cycle enclosing tracker (`!ctx.event.init()`): it owes
    /// nothing of its own, carrying only its read history so a nested seq
    /// starting its run or a select reborn inside it drops fires already read
    /// by another step/run or an earlier entry.
    History { read: ReadHistory },
}

#[derive(Debug)]
pub(crate) struct CatchUp {
    /// The first cycle whose writes the evaluating arm did not see.
    unseen: u64,
    /// Whether this scope or any enclosing scope is a [`CatchUpKind::Fresh`] frame.
    fresh: bool,
    kind: CatchUpKind,
    outer: Option<Arc<CatchUp>>,
}

impl CatchUp {
    #[inline]
    fn is_history(&self) -> bool {
        matches!(self.kind, CatchUpKind::History { .. })
    }

    /// Whether a store entry with `stamp` reaches this catch-up scope: a
    /// fresh frame takes any standing value, while a tracker scope takes
    /// only values actually delivered from `unseen` on.
    fn reached_by(&self, stamp: Stamp) -> bool {
        matches!(self.kind, CatchUpKind::Fresh)
            || (!self.is_history() && stamp.delivered_since(self.unseen))
    }

    /// Whether a fire of `id` no reader saw is this evaluation's: by the
    /// bit of the innermost select that tracks `id`, which it takes.
    fn owes(&self, id: &BindId) -> bool {
        if matches!(self.kind, CatchUpKind::Body | CatchUpKind::History { .. }) {
            return false;
        }
        let mut scope = Some(self);
        while let Some(s) = scope {
            match &s.kind {
                CatchUpKind::Body | CatchUpKind::History { .. } => (),
                CatchUpKind::Tracker { tracked, pending, entry_owed, taken, .. } => {
                    if tracked.contains(id) {
                        let owed = pending.contains(id)
                            || entry_owed.as_ref().is_some_and(|e| e.contains(id));
                        if owed {
                            taken.lock().insert(*id);
                        }
                        return owed;
                    }
                }
                CatchUpKind::Fresh => return true,
            }
            scope = s.outer.as_deref();
        }
        true
    }

    /// Whether another consumer or an earlier entry/run under a tracker around
    /// this one read a fire of `id` in or after `cycle`.
    fn read_after(&self, id: &BindId, cycle: u64) -> bool {
        successors(Some(self), |s| s.outer.as_deref()).any(|s| match &s.kind {
            CatchUpKind::Tracker { read, .. } | CatchUpKind::History { read } => {
                read.read_after(id, cycle)
            }
            CatchUpKind::Fresh | CatchUpKind::Body => false,
        })
    }
}

#[cold]
#[inline(never)]
fn in_body_slow<T>(
    ctx: &mut ExecCtx<'_>,
    outer: Arc<CatchUp>,
    f: impl FnOnce(&mut ExecCtx<'_>) -> T,
) -> T {
    let scope = CatchUp {
        unseen: outer.unseen,
        fresh: outer.fresh,
        kind: CatchUpKind::Body,
        outer: Some(outer.clone()),
    };
    ctx.catch_up = Some(Arc::new(scope));
    let r = f(ctx);
    ctx.catch_up = Some(outer);
    r
}

/// Run `f`, the evaluation of a body: a body is driven by its binds, so
/// the catch-up scope around it owes what it learns as it runs nothing.
#[inline]
pub(crate) fn in_body<T>(
    ctx: &mut ExecCtx<'_>,
    f: impl FnOnce(&mut ExecCtx<'_>) -> T,
) -> T {
    let outer = match &ctx.catch_up {
        Some(outer)
            if ctx.event.init()
                && !ctx.event.born()
                && !matches!(
                    outer.kind,
                    CatchUpKind::Body | CatchUpKind::History { .. }
                ) =>
        {
            outer.clone()
        }
        _ => return f(ctx),
    };
    in_body_slow(ctx, outer, f)
}

/// A call a seq step issues, run as a fresh frame: everything it reads
/// that stands is delivered, fired, whether it reads it now (its
/// arguments, its callee's captures) or learns it as it runs (a callee
/// bound at its dispatch).
pub(crate) struct FreshFrame {
    outer: Option<Arc<CatchUp>>,
    injected: Injected,
    prev_caught_up_birth: bool,
}

impl FreshFrame {
    /// Open the frame around the update of the call `fill` collects.
    pub(crate) fn open(ctx: &mut ExecCtx<'_>, fill: impl FnOnce(&mut Refs)) -> Self {
        let prev_caught_up_birth = mem::replace(&mut ctx.event.caught_up_birth, true);
        let scope = CatchUp {
            unseen: 0,
            fresh: true,
            kind: CatchUpKind::Fresh,
            outer: ctx.catch_up.clone(),
        };
        let outer = mem::replace(&mut ctx.catch_up, Some(Arc::new(scope)));
        let injected = deliver_owed(ctx, fill);
        Self { outer, injected, prev_caught_up_birth }
    }

    /// Close the frame once the call has updated.
    pub(crate) fn close(self, ctx: &mut ExecCtx<'_>) {
        TrackedFires::restore(ctx.event, self.injected);
        ctx.catch_up = self.outer;
        ctx.event.caught_up_birth = self.prev_caught_up_birth;
    }
}

/// Whether the evaluation runs inside a call a seq step issues.
#[inline]
pub(crate) fn in_fresh_frame(ctx: &ExecCtx<'_>) -> bool {
    ctx.catch_up.as_deref().is_some_and(|s| s.fresh)
}

/// Whether the catch-up scope owes `id` a fire: it was written while the
/// step slept, is not delivered this cycle, and no reader saw its fire.
/// What a wake stood again ([`crate::Tag::moved`]) is stamped as a write
/// is, and is one to a step: the stand replaced the entry of whatever
/// fire the step missed.
pub(crate) fn owed(ctx: &ExecCtx<'_>, id: &BindId) -> bool {
    let Some(scope) = &ctx.catch_up else { return false };
    if scope.is_history() {
        return false;
    }
    let var = ctx.rt.var(*id);
    ctx.event
        .variables
        .get(&var)
        .is_none_or(|tv| tv.tag().moved() || stands_since(ctx, &var, tv).is_some())
        && ctx
            .rt
            .store_get(&var)
            .is_some_and(|(tv, stamp)| scope.reached_by(*stamp) && !tv.tag().is_bottom())
        && scope.owes(&var)
}

/// Whether the evaluation resumes or enters a body: what it reads that
/// stands may have changed since the body last ran, so what it computes
/// from it moved ([`crate::Tag::moved`]).
#[inline]
pub(crate) fn resumes(ctx: &ExecCtx<'_>) -> bool {
    ctx.event.wake()
}

/// The stamp `id`'s store entry keeps beside `delivered`, its quiet
/// delivery this cycle, read by a resume or a step: an entry that stands
/// again (a `let` republished at its wake) is no write, so the stamp of
/// its last one says whether the reader slept through it or is owed it.
#[inline]
pub(crate) fn stands_since(
    ctx: &ExecCtx<'_>,
    id: &BindId,
    delivered: &TagValue,
) -> Option<Stamp> {
    let tag = delivered.tag();
    if !ctx.event.wake() || tag.triggers() || tag.moved() {
        return None;
    }
    let (_, stamp) = ctx.rt.store_get_var(ctx.rt.var_of(*id))?;
    (!stamp.delivered_in(ctx.rt.cycle())).then_some(*stamp)
}

/// Deliver, fired at its standing value, each input `fill` names that the
/// catch-up scope owes; the deliveries are for [`TrackedFires::restore`].
pub(crate) fn deliver_owed(
    ctx: &mut ExecCtx<'_>,
    fill: impl FnOnce(&mut Refs),
) -> Injected {
    let mut injected = Injected::new();
    if ctx.catch_up.as_deref().is_none_or(CatchUp::is_history) {
        return injected;
    }
    let mut r = Refs::default();
    with_external_refs(|| fill(&mut r));
    for id in r.refed.difference(&r.bound) {
        if owed(ctx, id) {
            inject(ctx, ctx.rt.var(*id), &mut injected);
        }
    }
    injected
}

/// Deliver one catch-up fire of `id` at its current value into
/// `injected`, unless it fires live this cycle (a live fire delivers
/// itself), is bottom (a bottom input is bottom at the wake) or never
/// delivered.
pub(crate) fn inject(ctx: &mut ExecCtx<'_>, id: BindId, injected: &mut Injected) {
    let v = match read_var(ctx, &id) {
        Some(VarRead::Delivered(tv)) if tv.tag().triggers() => return,
        Some(VarRead::Delivered(tv) | VarRead::Standing((tv, _)))
            if !tv.tag().is_bottom() =>
        {
            tv.value_cloned()
        }
        _ => return,
    };
    inject_fired(ctx, id, v, injected);
}

fn inject_fired(ctx: &mut ExecCtx<'_>, id: BindId, v: Value, injected: &mut Injected) {
    let canon = ctx.rt.var(id);
    if !ctx.event.init() {
        ctx.rt.mark_readers(canon);
    }
    injected.push((canon, ctx.event.variables.put(canon, TagValue::caught_up(v))));
}

/// Deliver an awaited input's catch-up fire: a live non-bottom fire this cycle
/// wins; otherwise `saved` (captured when the stream genuinely fired before it
/// went bottom) is delivered fired, falling back to the current standing value.
fn inject_awaited(
    ctx: &mut ExecCtx<'_>,
    id: BindId,
    saved: Option<Value>,
    injected: &mut Injected,
) {
    if matches!(read_var(ctx, &id), Some(VarRead::Delivered(tv)) if tv.is_fired()) {
        return;
    }
    match saved {
        Some(v) => inject_fired(ctx, id, v, injected),
        None => inject(ctx, id, injected),
    }
}

fn is_step_entry_id(env: &Env, id: BindId) -> bool {
    env.by_id.get(&id).is_some_and(|b| is_step_entry(&b.name))
}

/// Per-consumer fire tracking for a `CFlag::SeqStep` select (arms and
/// guards alike): step-entry inputs (`#seqpc` and `#seqs...`) are one-shot
/// per run, and `live` inputs keep an independent pending set per consumer,
/// so within a run one arm reading a change does not spend it for another
/// arm or guard. A new run owes them all what none of them read
/// ([`TrackedFires::reborn`]).
#[derive(Debug)]
struct StepSelectFires {
    entry_ids: IntSet<BindId>,
    entry_fired: IntSet<BindId>,
    entry_spent: Vec<IntSet<BindId>>,
    live_pending: Vec<Arc<IntSet<BindId>>>,
    /// Last cycle any arm or guard of an earlier run of this select read an input.
    prev_run_read: Arc<IntMap<BindId, u64>>,
    /// Last cycle any arm or guard of the current run of this select read an input.
    cur_run_read: IntMap<BindId, u64>,
    /// Per consumer: reads made in the current run (tracks earlier entries of the
    /// same consumer).
    consumer_reads: Vec<Arc<IntMap<BindId, LastRead>>>,
}

/// The seq machine's fire tracking (`design/seq_blocks.md`): one fire
/// bit per input of an arm (a step, or an arm of a step's select), set
/// when the input fires and consumed by the arm evaluation that reads it,
/// so an entered arm receives exactly the fires no reader saw, once, at
/// the current standing value. A select gives each guard a consumer slot
/// in the same tracker, and tracks step-entry inputs per consumer.
/// Pattern binds of an enclosing select are tracked as ordinary inputs;
/// the select's own pattern binds are bound. Survives sleep.
#[derive(Debug, Default)]
pub(crate) struct TrackedFires {
    /// Per arm: the body's free refs. Refreshed at each deselect, when
    /// the arm's subtree is fully materialized; an evaluation that
    /// changed what the arm reads takes out what it reads no more.
    per_arm: Vec<IntSet<BindId>>,
    /// The union of `per_arm`'s keys.
    all: Inputs,
    /// Sound fires no consumer's evaluation has read yet.
    pending: Arc<IntSet<BindId>>,
    /// The cycle each `pending` entry last genuinely fired (excluding quiet
    /// `Tag::MOVED` stands that advance `store_get`'s `Stamp` without firing).
    fired_at: IntMap<BindId, u64>,
    /// The last cycle an evaluation read a fire of an input in (by consumer
    /// entry token), for the step's selects and nested machines inside to know
    /// it from one nobody read.
    last_read: Arc<IntMap<BindId, LastRead>>,
    /// Per consumer: monotonic entry token assigned when the consumer wakes from
    /// asleep; stays constant across cycles of the same entry.
    active_token: Vec<u64>,
    /// Next non-zero entry token to hand out.
    next_token: u64,
    /// Cached ordinary-cycle history scope wrapping the read history.
    history: Option<Arc<CatchUp>>,
    /// Inputs read by `await(e)` steps in a `SeqMachine`.
    awaited: IntSet<BindId>,
    /// Consumer indices that hold an `await(e)` step.
    await_consumers: ArmMask,
    /// Last genuinely-fired value for each pending `awaited` input, so an
    /// awaited stream that went bottom before `await` entry still delivers.
    awaited_values: IntMap<BindId, Value>,
    /// Per-consumer step-entry and `live` tracking for a `CFlag::SeqStep` select.
    step_select: Option<StepSelectFires>,
    /// A seq step's `let` fires, the entry of the first later step to
    /// read them: only an entered step takes them.
    carried: IntSet<BindId>,
    /// Per arm: its refs were collected again after its first
    /// evaluation, which names what a node knows only once it ran (a
    /// `Deref`'s target).
    ran: ArmMask,
    /// Per arm: where it stands in time.
    clock: Vec<ArmClock>,
    /// Per arm: the inputs it reads that `per_arm` does not name yet,
    /// what it learned as it ran since its refs were collected (a callee
    /// it bound captures them, a reference took one as its target). It
    /// reads them live, and is delivered none of their owed fires.
    learned: Vec<IntSet<BindId>>,
    /// Per arm: what it has stopped reading since it woke. A fire of one
    /// is not the arm's, though its refs name it again once it sleeps.
    passed: Vec<IntSet<BindId>>,
    /// The `VarAliases::read_at` generation this tracker's keys were last
    /// canonicalized against (`u64::MAX` before the first sync).
    aliases_read_at: u64,
}

/// What [`TrackedFires::open`] put aside, for [`TrackedFires::ran`].
struct Opened {
    scope: Option<Option<Arc<CatchUp>>>,
    learned: bool,
    entry_reads: Option<EntryReads>,
}

/// Whether `id` is delivered fired this cycle.
fn fires(ctx: &ExecCtx<'_>, id: &BindId) -> bool {
    matches!(
        read_var(ctx, id),
        Some(VarRead::Delivered(tv)) if super::delivered_view(ctx.event, tv).is_fired()
    )
}

/// The cycle in which `id`'s delivery in this cycle genuinely fired:
/// `ctx.rt.cycle()` for a live fire, or the store's delivery stamp when
/// this delivery is a `Tag::CAUGHT_UP` replay of an older value.
fn fire_cycle(ctx: &ExecCtx<'_>, id: &BindId) -> u64 {
    let cycle = ctx.rt.cycle();
    match read_var(ctx, id) {
        Some(VarRead::Delivered(tv)) if tv.tag().is_caught_up() => {
            ctx.rt.store_get(id).and_then(|(_, s)| s.cycle()).unwrap_or(cycle)
        }
        _ => cycle,
    }
}

/// What is in both sets, walked by the smaller.
fn common<'a>(
    a: &'a IntSet<BindId>,
    b: &'a IntSet<BindId>,
) -> impl Iterator<Item = BindId> + 'a {
    let (few, many) = if a.len() <= b.len() { (a, b) } else { (b, a) };
    few.iter().filter(|id| many.contains(id)).copied()
}

/// A genuine non-bottom fire of `id` in this cycle, excluding catch-up
/// deliveries (`Tag::CAUGHT_UP`) and anything derived solely from them.
fn genuine_fire(ctx: &ExecCtx<'_>, id: &BindId) -> Option<Value> {
    match read_var(ctx, id) {
        Some(VarRead::Delivered(tv)) if tv.is_fired() && !tv.tag().is_caught_up() => {
            Some(tv.value_cloned())
        }
        _ => None,
    }
}

/// One bit per arm; inline up to 64 arms.
#[derive(Debug, Default, Clone)]
pub(crate) struct ArmMask(SmallVec<[u64; 1]>);

impl ArmMask {
    pub(super) fn same(&self, other: &Self) -> bool {
        let n = self.0.len().max(other.0.len());
        (0..n).all(|i| {
            self.0.get(i).copied().unwrap_or(0) == other.0.get(i).copied().unwrap_or(0)
        })
    }
    pub(super) fn new(arms: usize) -> Self {
        let mut mask = Self::default();
        mask.clear(arms);
        mask
    }

    pub(super) fn clear(&mut self, arms: usize) {
        self.0.clear();
        self.0.resize(arms.div_ceil(64), 0);
    }

    /// Bit i = the i-th of `bits`.
    pub(super) fn of(bits: impl ExactSizeIterator<Item = bool>) -> Self {
        let mut mask = Self::new(bits.len());
        for (i, b) in bits.enumerate() {
            if b {
                mask.set(i)
            }
        }
        mask
    }

    pub(super) fn set(&mut self, i: usize) {
        self.0[i / 64] |= 1 << (i % 64);
    }

    /// Set bit `i`, saying whether it was set.
    pub(super) fn replace(&mut self, i: usize) -> bool {
        let was = self.get(i);
        self.set(i);
        was
    }

    pub(super) fn unset(&mut self, i: usize) {
        self.0[i / 64] &= !(1 << (i % 64));
    }

    pub(super) fn set_all(&mut self, arms: usize) {
        self.clear(arms);
        let full = arms / 64;
        for w in &mut self.0[..full] {
            *w = u64::MAX;
        }
        let rem = arms % 64;
        if rem > 0 {
            self.0[full] = (1u64 << rem) - 1;
        }
    }

    pub(super) fn take(&mut self, i: usize) -> bool {
        let was = self.get(i);
        if was {
            self.unset(i);
        }
        was
    }

    pub(super) fn get(&self, i: usize) -> bool {
        self.0.get(i / 64).is_some_and(|w| w & (1 << (i % 64)) != 0)
    }
}

/// The inputs a tracker's arms read, each with how many arms read it,
/// and the set of them a catch-up scope shares.
#[derive(Debug, Default)]
struct Inputs {
    counts: IntMap<BindId, u32>,
    keys: Arc<IntSet<BindId>>,
}

impl Inputs {
    /// One more arm reads `id`.
    fn add(&mut self, id: BindId) {
        let n = self.counts.entry(id).or_default();
        *n += 1;
        if *n == 1 {
            Arc::make_mut(&mut self.keys).insert(id);
        }
    }

    /// One arm fewer reads `id`: whether no arm reads it now.
    fn drop_one(&mut self, id: &BindId) -> bool {
        let Some(n) = self.counts.get_mut(id) else { return false };
        *n -= 1;
        if *n > 0 {
            return false;
        }
        self.counts.remove(id);
        Arc::make_mut(&mut self.keys).remove(id);
        true
    }
}

/// An arm's place in time, as the arm stands.
#[derive(Debug, Clone, Copy)]
enum ArmClock {
    /// It woke in `since`, last ran in `ran` and has not fallen asleep.
    Awake { since: u64, ran: u64 },
    /// Asleep, it saw no write from this cycle on: the tracker's build
    /// cycle if it never ran.
    Asleep(u64),
}

impl ArmClock {
    /// The first cycle whose writes the arm did not see.
    fn unseen(self) -> u64 {
        match self {
            ArmClock::Awake { ran, .. } => ran + 1,
            ArmClock::Asleep(c) => c,
        }
    }

    fn ran_in(self, cycle: u64) -> bool {
        matches!(self, ArmClock::Awake { ran, .. } if ran == cycle)
    }

    /// Ran in `cycle`, which wakes it if it was asleep.
    fn ran(&mut self, cycle: u64) {
        *self = match *self {
            ArmClock::Awake { since, .. } => ArmClock::Awake { since, ran: cycle },
            ArmClock::Asleep(_) => ArmClock::Awake { since: cycle, ran: cycle },
        }
    }

    /// Stopped running in `cycle`: it stood selected, walked or not,
    /// until the cycle before.
    fn fell_asleep(&mut self, cycle: u64) {
        if let ArmClock::Awake { ran, .. } = *self {
            *self = ArmClock::Asleep((ran + 1).max(cycle))
        }
    }
}

/// The catch-up deliveries made for one evaluation, with what each
/// overwrote, for [`TrackedFires::restore`].
pub(crate) type Injected = SmallVec<[(BindId, Prior<TagValue>); 4]>;

type Scratch = LPooled<IntSet<BindId>>;

impl TrackedFires {
    /// An arm's tracked inputs into `inputs`, cleared first, from `r`:
    /// the arm's refs with its own binds in `bound`.
    fn arm_refs(aliases: Option<&VarAliases>, r: &Refs, inputs: &mut IntSet<BindId>) {
        inputs.clear();
        let canon = |id: BindId| aliases.map_or(id, |a| a.var(id));
        for id in r.refed.difference(&r.bound).copied() {
            inputs.insert(canon(id));
        }
    }

    fn sync_aliases(&mut self, aliases: &VarAliases) {
        let read_at = aliases.read_at();
        if self.aliases_read_at == read_at {
            return;
        }
        self.aliases_read_at = read_at;
        let remap_set = |set: &mut IntSet<BindId>| {
            if set.iter().all(|id| aliases.var(*id) == *id) {
                return;
            }
            let old = mem::take(set);
            for id in old {
                set.insert(aliases.var(id));
            }
        };
        let mut rebuilt_all = false;
        for set in self.per_arm.iter_mut() {
            if set.iter().any(|id| aliases.var(*id) != *id) {
                remap_set(set);
                rebuilt_all = true;
            }
        }
        for set in self.learned.iter_mut().chain(self.passed.iter_mut()) {
            remap_set(set);
        }
        remap_set(&mut self.carried);
        remap_set(&mut self.awaited);
        if let Some(ss) = &mut self.step_select {
            remap_set(&mut ss.entry_ids);
            remap_set(&mut ss.entry_fired);
            for s in ss.entry_spent.iter_mut() {
                remap_set(s);
            }
            for lp in ss.live_pending.iter_mut() {
                if lp.iter().any(|id| aliases.var(*id) != *id) {
                    remap_set(Arc::make_mut(lp));
                }
            }
            if ss.prev_run_read.keys().any(|id| aliases.var(*id) != *id) {
                self.history = None;
                let prev = Arc::make_mut(&mut ss.prev_run_read);
                for (id, c) in mem::take(prev) {
                    let at = prev.entry(aliases.var(id)).or_default();
                    *at = c.max(*at);
                }
            }
            if ss.cur_run_read.keys().any(|id| aliases.var(*id) != *id) {
                for (id, c) in mem::take(&mut ss.cur_run_read) {
                    let at = ss.cur_run_read.entry(aliases.var(id)).or_default();
                    *at = c.max(*at);
                }
            }
            for cr in ss.consumer_reads.iter_mut() {
                if remap_last_reads(aliases, cr) {
                    self.history = None;
                }
            }
        }
        if remap_last_reads(aliases, &mut self.last_read) {
            self.history = None;
        }
        if self.pending.iter().any(|id| aliases.var(*id) != *id) {
            let pending = Arc::make_mut(&mut self.pending);
            remap_set(pending);
        }
        if self.fired_at.keys().any(|id| aliases.var(*id) != *id)
            || self.awaited_values.keys().any(|id| aliases.var(*id) != *id)
        {
            let old_at = mem::take(&mut self.fired_at);
            let mut old_vals = mem::take(&mut self.awaited_values);
            for (id, c) in old_at {
                let var = aliases.var(id);
                let val = old_vals.remove(&id);
                if self.fired_at.get(&var).is_none_or(|prev| c >= *prev) {
                    self.fired_at.insert(var, c);
                    if let Some(v) = val {
                        self.awaited_values.insert(var, v);
                    }
                }
            }
            for (id, v) in old_vals {
                self.awaited_values.entry(aliases.var(id)).or_insert(v);
            }
        }
        if rebuilt_all || self.all.counts.keys().any(|id| aliases.var(*id) != *id) {
            self.all = Inputs::default();
            for id in self.per_arm.iter().flatten() {
                self.all.add(*id);
            }
        }
    }

    /// A tracker over `n` arms, built in `cycle`; `fill(i, r)` collects
    /// arm `i`'s refs.
    pub(crate) fn new(
        cycle: u64,
        n: usize,
        mut fill: impl FnMut(usize, &mut Refs),
    ) -> Self {
        let mut t = TrackedFires {
            per_arm: (0..n).map(|_| IntSet::default()).collect(),
            all: Inputs::default(),
            pending: Arc::default(),
            fired_at: IntMap::default(),
            last_read: Arc::default(),
            active_token: vec![0; n],
            next_token: 0,
            history: None,
            awaited: IntSet::default(),
            await_consumers: ArmMask::default(),
            awaited_values: IntMap::default(),
            step_select: None,
            carried: IntSet::default(),
            ran: ArmMask::new(n),
            clock: vec![ArmClock::Asleep(cycle); n],
            learned: (0..n).map(|_| IntSet::default()).collect(),
            passed: (0..n).map(|_| IntSet::default()).collect(),
            aliases_read_at: u64::MAX,
        };
        for i in 0..n {
            let mut r = Refs::default();
            with_external_refs(|| fill(i, &mut r));
            Self::arm_refs(None, &r, &mut t.per_arm[i]);
        }
        for id in t.per_arm.iter().flatten() {
            t.all.add(*id);
        }
        t
    }

    /// A tracker for a `CFlag::SeqStep` select, tracking step-entry inputs
    /// (`#seqpc` and `#seqs...`) and `live` inputs per consumer (arms and
    /// guards alike).
    pub(crate) fn new_step_select(
        env: &Env,
        cycle: u64,
        n: usize,
        fill: impl FnMut(usize, &mut Refs),
    ) -> Self {
        let mut t = Self::new(cycle, n, fill);
        let entry_ids: IntSet<BindId> =
            t.all.keys.iter().copied().filter(|id| is_step_entry_id(env, *id)).collect();
        t.step_select = Some(StepSelectFires {
            entry_ids,
            entry_fired: IntSet::default(),
            entry_spent: (0..n).map(|_| IntSet::default()).collect(),
            live_pending: (0..n).map(|_| Arc::default()).collect(),
            prev_run_read: Arc::default(),
            cur_run_read: IntMap::default(),
            consumer_reads: (0..n).map(|_| Arc::default()).collect(),
        });
        t
    }

    /// Record the inputs awaited by `await(e)` steps and which consumer slots
    /// are await steps.
    pub(crate) fn set_awaited(&mut self, awaited: IntSet<BindId>, consumers: ArmMask) {
        self.awaited = awaited;
        self.await_consumers = consumers;
        self.aliases_read_at = u64::MAX;
    }

    // XCR claude for claude: [bug/high] A `seq` inside a step loses events nobody took,
    // among them its own trigger. `seq ev { let r = seq y { until live(count(y)) > 0; y
    // }; r }` answers its first round and never again; 381c57248 answers all three.
    // `select go { 1 => seq { let v = live(once(ev)); v }, _ => ev }` skips the event
    // that stands and takes the next, or waits for ever where there is none. So do a
    // helper with a `seq` in it called from a step, a scrutinee, a sibling arm and an
    // `&ev` argument that names the event. This drops a fire any tracker around the
    // machine has read in or after its cycle, and the step the machine is in reads
    // everything it names, the inner trigger included. (rev1229-20) asked for exactly
    // this rule in its text, which was wrong. A read counts only where another step or
    // arm made it, or this one in an earlier entry: keep the consumer and its entry
    // beside `last_read`, or hand the nested machine the ids its step is still owed. A
    // read by an earlier step in the same cycle must still count, or (rev1229-22) is
    // back. No test has a nested `seq` that reads its own trigger or an event its step
    // names. probe:
    // design/review-2026-12-26/repro/rev1230-05-nested-seq-answers-once.gx,
    // rev1230-05-nested-seq-loses-own-trigger.gx,
    // rev1230-05-nested-seq-drops-its-steps-event.gx (rev1230-05)
    // 2026-12-29 gemini: Tracked read history by consumer entry token (LastRead +
    // ReadHistory in node/wake.rs; record_live_reads in node/seq_machine.rs) so
    // TrackedFires::drop_read only drops fires read by another step or an earlier entry
    // of this step (and for enclosing step selects, by an earlier run or an earlier
    // entry of this arm, never a sibling arm in the same run). Preserves rev1229-20 and
    // same-cycle rev1229-22 while keeping nested seq triggers and events named by their
    // step. Pinned by
    // lang::seq_await::rev1230_05_nested_seq_keeps_own_trigger_and_steps_event (all 4
    // modes) and rev1230_05_nested_seq_warm_image.
    /// Drop each pending fire whose input an enclosing tracker read in or
    /// after the fire's cycle.
    pub(crate) fn drop_read(&mut self, ctx: &ExecCtx<'_>) {
        self.sync_aliases(ctx.rt.var_aliases());
        let Some(scope) = ctx.catch_up.as_deref() else { return };
        let Self { pending, fired_at, awaited_values, .. } = self;
        let taken = |id: &BindId| {
            fired_at.get(id).is_some_and(|fired| scope.read_after(id, *fired))
        };
        if pending.iter().any(taken) {
            Arc::make_mut(pending).retain(|id| !taken(id));
            fired_at.retain(|id, _| pending.contains(id));
            awaited_values.retain(|id, _| pending.contains(id));
        }
    }

    /// The select is reborn for a new run of its step: every consumer is
    /// owed the run's entry, and the `live` fires no consumer has read,
    /// nor another arm or step around the select since.
    pub(crate) fn reborn(&mut self, ctx: &ExecCtx<'_>) {
        self.drop_read(ctx);
        let Some(ss) = &mut self.step_select else { return };
        if !ss.cur_run_read.is_empty() {
            self.history = None;
            let prev = Arc::make_mut(&mut ss.prev_run_read);
            for (id, c) in ss.cur_run_read.drain() {
                let at = prev.entry(id).or_default();
                *at = (*at).max(c);
            }
        }
        for cr in &mut ss.consumer_reads {
            if !cr.is_empty() {
                self.history = None;
                *cr = Arc::default();
            }
        }
        ss.entry_fired.clear();
        for s in &mut ss.entry_spent {
            s.clear();
        }
        for lp in &mut ss.live_pending {
            *lp = self.pending.clone();
        }
    }

    fn alloc_token(&mut self) -> u64 {
        self.next_token += 1;
        self.next_token
    }

    fn record_read(&mut self, cycle: u64, i: usize, id: BindId) {
        let token = self.active_token[i];
        self.history = None;
        if let Some(ss) = &mut self.step_select {
            let at = ss.cur_run_read.entry(id).or_default();
            *at = (*at).max(cycle);
            record_last_read(Arc::make_mut(&mut ss.consumer_reads[i]), id, cycle, token);
        } else {
            record_last_read(Arc::make_mut(&mut self.last_read), id, cycle, token);
        }
    }

    /// Record live fires consumed by step `i` right as it finishes, so a
    /// same-cycle successor sees them immediately even before `deselect` or
    /// `observe_except`.
    pub(crate) fn record_live_reads(
        &mut self,
        ctx: &ExecCtx<'_>,
        i: usize,
        carried: &IntSet<BindId>,
    ) {
        self.sync_aliases(ctx.rt.var_aliases());
        let cycle = ctx.rt.cycle();
        let carry_vars: Scratch = carried.iter().map(|id| ctx.rt.var(*id)).collect();
        let tok = self.active_token[i];
        let Self { per_arm, learned, passed, last_read, history, .. } = self;
        for id in per_arm[i]
            .iter()
            .chain(learned[i].iter())
            .filter(|id| !passed[i].contains(id))
        {
            if !carry_vars.contains(id) && fires(ctx, id) {
                *history = None;
                record_last_read(Arc::make_mut(last_read), *id, cycle, tok);
            }
        }
    }

    /// Consumer `i` read, in `cycle`, the fire of `id` it was owed.
    /// Returns whether a non-entry fire was spent.
    fn spend(&mut self, cycle: u64, i: usize, id: &BindId) -> bool {
        let mut owed = false;
        if let Some(ss) = &mut self.step_select {
            if ss.entry_ids.contains(id) {
                ss.entry_spent[i].insert(*id);
                return false;
            }
            if ss.live_pending[i].contains(id) {
                Arc::make_mut(&mut ss.live_pending[i]).remove(id);
                owed = true;
            }
        }
        if self.pending.contains(id) {
            Arc::make_mut(&mut self.pending).remove(id);
            self.fired_at.remove(id);
            self.awaited_values.remove(id);
            owed = true;
        }
        if owed {
            self.record_read(cycle, i, *id);
        }
        owed
    }

    /// No consumer has read the fire of `id` made in `cycle`.
    fn owe(&mut self, cycle: u64, id: BindId) {
        if !self.pending.contains(&id) {
            Arc::make_mut(&mut self.pending).insert(id);
        }
        self.fired_at.insert(id, cycle);
    }

    /// What consumer `i` reads, or read until it slept.
    pub(crate) fn with_reads(&self, i: usize, mut f: impl FnMut(BindId)) {
        let read = self.per_arm[i].iter().chain(self.learned[i].iter());
        read.filter(|id| !self.passed[i].contains(id)).for_each(|id| f(*id))
    }

    /// Snapshot of currently pending inputs (shared `Arc`, zero allocation).
    pub(crate) fn pending_clone(&self) -> Arc<IntSet<BindId>> {
        self.pending.clone()
    }

    /// Step `i` was entered: tell the tracker around this one what it actively
    /// reads, and of what it awaits the fires that were owed on entry.
    pub(crate) fn tell_entry(
        &self,
        event: &mut Event,
        i: usize,
        was_pending: &IntSet<BindId>,
    ) {
        let Some(reads) = &mut event.entry_reads else { return };
        let awaits = self.await_consumers.get(i);
        self.with_reads(i, |id| {
            if !awaits || !self.awaited.contains(&id) || was_pending.contains(&id) {
                reads.push(id);
            }
        });
    }

    /// Whether consumer `i`, which ran this cycle, reads `id`.
    fn reads(&self, i: usize, id: &BindId) -> bool {
        (self.per_arm[i].contains(id) || self.learned[i].contains(id))
            && !self.passed[i].contains(id)
    }

    /// The consumers that read `id` as they ran in `cycle`.
    fn read_in(&self, cycle: u64, id: &BindId) -> SmallVec<[usize; 4]> {
        (0..self.clock.len())
            .filter(|&i| self.clock[i].ran_in(cycle) && self.reads(i, id))
            .collect()
    }

    /// The node holding the arms slept, without a deselect: collect again
    /// what an arm that had stopped reading some of its inputs reads.
    pub(crate) fn recollect(
        &mut self,
        ctx: &ExecCtx<'_>,
        fill: impl Fn(usize, &mut Refs),
    ) {
        for i in 0..self.passed.len() {
            if !self.passed[i].is_empty() {
                self.deselect(ctx, i, true, |r| fill(i, r));
                self.passed[i].clear()
            }
        }
    }

    /// Arm `i` is deselected: it falls asleep this cycle, and its refs
    /// are collected again, its subtree being fully materialized. What
    /// it learned as it ran joins them as it stands. Any other input
    /// that joins them, written since the arm woke, the arm read as it
    /// ran: it consumes its fire.
    pub(crate) fn deselect(
        &mut self,
        ctx: &ExecCtx<'_>,
        i: usize,
        slept: bool,
        fill: impl FnOnce(&mut Refs),
    ) {
        self.sync_aliases(ctx.rt.var_aliases());
        let woke = match self.clock[i] {
            ArmClock::Awake { since, .. } => Some(since),
            ArmClock::Asleep(_) => None,
        };
        self.clock[i].fell_asleep(ctx.rt.cycle());
        let mut r = Refs::default();
        if slept {
            with_external_refs(|| fill(&mut r));
        } else {
            fill(&mut r);
        }
        let old = mem::take(&mut self.per_arm[i]);
        Self::arm_refs(Some(ctx.rt.var_aliases()), &r, &mut self.per_arm[i]);
        let joined: Scratch = self.per_arm[i].difference(&old).copied().collect();
        for id in joined.iter() {
            self.all.add(*id);
            let owed = match &mut self.step_select {
                Some(ss) if is_step_entry_id(&ctx.env, *id) => {
                    ss.entry_ids.insert(*id);
                    ss.entry_fired.contains(id)
                }
                _ => true,
            };
            if owed
                && !self.learned[i].contains(id)
                && !self.passed[i].contains(id)
                && let Some(woke) = woke
                && ctx
                    .rt
                    .store_get(id)
                    .is_some_and(|(_, stamp)| stamp.delivered_since(woke))
            {
                self.spend(ctx.rt.cycle(), i, id);
            }
        }
        let Self {
            per_arm,
            all,
            pending,
            fired_at,
            last_read,
            history,
            awaited_values,
            step_select,
            carried,
            learned,
            ..
        } = self;
        learned[i].clear();
        for id in old.iter() {
            if !per_arm[i].contains(id) {
                Self::unread(
                    all,
                    pending,
                    fired_at,
                    last_read,
                    history,
                    awaited_values,
                    carried,
                    step_select.as_mut(),
                    id,
                )
            }
        }
    }

    /// One arm fewer reads `id`: where none reads it now, its fire is
    /// nobody's.
    fn unread(
        all: &mut Inputs,
        pending: &mut Arc<IntSet<BindId>>,
        fired_at: &mut IntMap<BindId, u64>,
        last_read: &mut Arc<IntMap<BindId, LastRead>>,
        history: &mut Option<Arc<CatchUp>>,
        awaited_values: &mut IntMap<BindId, Value>,
        carried: &mut IntSet<BindId>,
        step_select: Option<&mut StepSelectFires>,
        id: &BindId,
    ) {
        if all.drop_one(id) {
            if pending.contains(id) {
                Arc::make_mut(pending).remove(id);
                fired_at.remove(id);
                awaited_values.remove(id);
            }
            if last_read.contains_key(id) {
                *history = None;
                Arc::make_mut(last_read).remove(id);
            }
            carried.remove(id);
            if let Some(ss) = step_select {
                if ss.entry_ids.remove(id) {
                    ss.entry_fired.remove(id);
                    for s in &mut ss.entry_spent {
                        s.remove(id);
                    }
                }
                for lp in &mut ss.live_pending {
                    if lp.contains(id) {
                        Arc::make_mut(lp).remove(id);
                    }
                }
                if ss.prev_run_read.contains_key(id) {
                    *history = None;
                    Arc::make_mut(&mut ss.prev_run_read).remove(id);
                }
                ss.cur_run_read.remove(id);
                for cr in &mut ss.consumer_reads {
                    if cr.contains_key(id) {
                        *history = None;
                        Arc::make_mut(cr).remove(id);
                    }
                }
            }
        }
    }

    /// Arm `i` was evaluated: the first time, add what its own nodes
    /// name only once they ran (a `Deref`'s target), callees left out.
    /// The arm read such an input live as it ran, so it consumes its fire.
    /// Where the evaluation `changed` what the arm reads
    /// ([`TrackedFires::ran`]), collect what it reads now: an input it
    /// learns it read as it stood, so a fire of it from before stays
    /// owed, and one delivered this cycle it read; an input it reads no
    /// more is not its own from this cycle on.
    fn evaluated(
        &mut self,
        ctx: &mut ExecCtx<'_>,
        i: usize,
        changed: bool,
        fill: impl Fn(&mut Refs),
    ) {
        self.sync_aliases(ctx.rt.var_aliases());
        let first = !self.ran.replace(i);
        if !first && !changed {
            return;
        }
        let aliases = ctx.rt.var_aliases();
        let mut inputs: Scratch = LPooled::take();
        if first {
            let mut r = Refs::without_callees();
            fill(&mut r);
            Self::arm_refs(Some(aliases), &r, &mut inputs);
            for id in inputs.drain() {
                if self.per_arm[i].insert(id) {
                    self.all.add(id);
                    if let Some(ss) = &mut self.step_select
                        && is_step_entry_id(&ctx.env, id)
                    {
                        ss.entry_ids.insert(id);
                    }
                    if self.spend(ctx.rt.cycle(), i, &id)
                        && let Some(around) = &mut ctx.event.entry_reads
                    {
                        around.push(id);
                    }
                }
            }
        }
        if !changed {
            return;
        }
        let mut r = Refs::default();
        with_external_refs(|| fill(&mut r));
        Self::arm_refs(Some(aliases), &r, &mut inputs);
        let Self { per_arm, learned, passed, .. } = self;
        let (learned, passed) = (&mut learned[i], &mut passed[i]);
        passed.extend(learned.extract_if(|id| !inputs.contains(id)));
        for id in per_arm[i].iter() {
            if !inputs.contains(id) {
                passed.insert(*id);
            }
        }
        for id in inputs.drain() {
            let reentered = self.passed[i].remove(&id);
            let added = !self.per_arm[i].contains(&id) && self.learned[i].insert(id);
            if (reentered || added)
                && fires(ctx, &id)
                && self.spend(ctx.rt.cycle(), i, &id)
                && let Some(around) = &mut ctx.event.entry_reads
            {
                around.push(id);
            }
        }
    }

    /// Record this cycle's sound fires of tracked inputs. Runs before
    /// routing, so the taken arm consumes same-cycle fires immediately
    /// and no-arm cycles accumulate them for a future waker. A consumer
    /// of a step's select that has run this cycle saw the fires it reads.
    pub(crate) fn observe(&mut self, ctx: &ExecCtx<'_>) {
        if self.step_select.is_none() {
            return self.observe_except(ctx, &[], None);
        }
        self.sync_aliases(ctx.rt.var_aliases());
        let cycle = ctx.rt.cycle();
        let fired: Scratch =
            self.all.keys.iter().filter(|id| fires(ctx, id)).copied().collect();
        for id in fired.iter() {
            let read = self.read_in(cycle, id);
            let Some(ss) = &mut self.step_select else { return };
            if ss.entry_ids.contains(id) {
                ss.entry_fired.insert(*id);
                continue;
            }
            for (i, lp) in ss.live_pending.iter_mut().enumerate() {
                if !read.contains(&i) && !lp.contains(id) {
                    Arc::make_mut(lp).insert(*id);
                }
            }
            if read.is_empty() {
                let at = fire_cycle(ctx, id);
                self.owe(at, *id);
            }
        }
    }

    /// [`Self::observe`] after the arms `evaluated` ran this cycle: the
    /// fires their evaluation made are recorded for the arms that did not
    /// run; what an evaluated arm reads it saw, except the `carried`
    /// inputs (a seq step's `let`s), whose fire is also the entry of the
    /// first arm to read them in a later cycle.
    pub(crate) fn observe_except(
        &mut self,
        ctx: &ExecCtx<'_>,
        evaluated: &[usize],
        carried: Option<&IntSet<BindId>>,
    ) {
        self.sync_aliases(ctx.rt.var_aliases());
        let cycle = ctx.rt.cycle();
        let carry_vars: Option<Scratch> =
            carried.map(|c| c.iter().map(|id| ctx.rt.var(*id)).collect());
        let mut seen: Scratch = LPooled::take();
        let Self {
            per_arm,
            learned,
            passed,
            all,
            pending,
            fired_at,
            last_read,
            active_token,
            history,
            awaited,
            awaited_values,
            carried: carried_bits,
            ..
        } = self;
        for &i in evaluated {
            let tok = active_token[i];
            for id in per_arm[i]
                .iter()
                .chain(learned[i].iter())
                .filter(|id| !passed[i].contains(id))
            {
                seen.insert(*id);
                let carry = carry_vars.as_ref().is_some_and(|c| c.contains(id));
                if !carry && fires(ctx, id) {
                    *history = None;
                    record_last_read(Arc::make_mut(last_read), *id, cycle, tok);
                }
            }
        }
        for id in all.keys.iter() {
            let carry = carry_vars.as_ref().is_some_and(|c| c.contains(id));
            if !carry && seen.contains(id) {
                continue;
            }
            if !carry && awaited.contains(id) {
                if let Some(v) = genuine_fire(ctx, id) {
                    if !pending.contains(id) {
                        Arc::make_mut(pending).insert(*id);
                    }
                    fired_at.insert(*id, cycle);
                    awaited_values.insert(*id, v);
                }
            } else if fires(ctx, id) {
                if carry {
                    carried_bits.insert(*id);
                } else {
                    if !pending.contains(id) {
                        Arc::make_mut(pending).insert(*id);
                    }
                    fired_at.insert(*id, fire_cycle(ctx, id));
                }
            }
        }
    }

    /// Record each late fire ([`crate::Event::late`]) to a reader in a
    /// boundary `holds(i, b)` says arm `i` holds: the walk passed the arm
    /// when the fire was made, so the arm owes it if it does not run this
    /// cycle. `holds` answers false for an arm awake this cycle.
    #[inline(never)]
    pub(crate) fn observe_late(
        &mut self,
        ctx: &ExecCtx<'_>,
        mut holds: impl FnMut(usize, Option<&BoundaryRef>) -> bool,
    ) {
        let (Some(late), Some(root)) = (&ctx.event.late, ctx.event.root) else {
            return;
        };
        self.sync_aliases(ctx.rt.var_aliases());
        let cycle = ctx.rt.cycle();
        let mut unread: Scratch = LPooled::take();
        let Self {
            all,
            pending,
            fired_at,
            awaited,
            awaited_values,
            step_select,
            per_arm,
            ..
        } = self;
        for id in all.keys.iter() {
            let recorded = step_select.is_none() && fired_at.get(id) == Some(&cycle);
            if recorded || ctx.event.variables.contains_key(id) {
                continue;
            }
            let Some(fires) = late.get(&ctx.event.variables.var(*id)) else {
                continue;
            };
            if let Some(ss) = step_select.as_mut() {
                if ss.entry_ids.contains(id) {
                    let matched = fires.iter().any(|(r, tv)| {
                        tv.is_fired()
                            && r.root == root
                            && per_arm.iter().enumerate().any(|(i, ids)| {
                                ids.contains(id) && holds(i, r.boundary.as_ref())
                            })
                    });
                    if matched {
                        if let crate::branch::RtView::Fork(f) = &ctx.rt {
                            f.note_read(*id);
                        }
                        ss.entry_fired.insert(*id);
                    }
                } else {
                    let mut noted = false;
                    for (i, ids) in per_arm.iter().enumerate() {
                        if !ids.contains(id) {
                            continue;
                        }
                        let matched = fires.iter().any(|(r, tv)| {
                            tv.tag().triggers()
                                && r.root == root
                                && holds(i, r.boundary.as_ref())
                        });
                        if matched {
                            if !noted {
                                if let crate::branch::RtView::Fork(f) = &ctx.rt {
                                    f.note_read(*id);
                                }
                                noted = true;
                            }
                            if !ss.live_pending[i].contains(id) {
                                Arc::make_mut(&mut ss.live_pending[i]).insert(*id);
                            }
                        }
                    }
                    if noted {
                        unread.insert(*id);
                    }
                }
                continue;
            }
            let is_awaited = awaited.contains(id);
            let matched = fires.iter().find_map(|(r, tv)| {
                let ok = if is_awaited {
                    tv.is_fired() && !tv.tag().is_caught_up()
                } else {
                    tv.tag().triggers()
                };
                (ok && r.root == root
                    && per_arm.iter().enumerate().any(|(i, ids)| {
                        ids.contains(id) && holds(i, r.boundary.as_ref())
                    }))
                .then_some(tv)
            });
            if let Some(tv) = matched {
                if let crate::branch::RtView::Fork(f) = &ctx.rt {
                    f.note_read(*id);
                }
                if !pending.contains(id) {
                    Arc::make_mut(pending).insert(*id);
                }
                fired_at.insert(*id, cycle);
                if is_awaited {
                    awaited_values.insert(*id, tv.value_cloned());
                }
            }
        }
        for id in unread.drain() {
            if self.read_in(cycle, &id).is_empty() {
                self.owe(cycle, id);
            }
        }
    }

    fn run_inner<T>(
        &mut self,
        ctx: &mut ExecCtx<'_>,
        i: usize,
        update: impl FnOnce(&mut ExecCtx<'_>) -> T,
    ) -> (T, bool, SmallVec<[BindId; 8]>) {
        let (injected, candidates) = self.deliver(ctx, i);
        let scope = self.open(ctx, i);
        let r = update(ctx);
        let changed = self.ran(ctx, i, scope);
        Self::restore(ctx.event, injected);
        (r, changed, candidates)
    }

    /// Deliver arm `i`'s pending fires, run `update` under its catch-up
    /// scope, close the scope and restore the deliveries; returns the
    /// result and whether the evaluation changed what the arm reads.
    pub(crate) fn run<T>(
        &mut self,
        ctx: &mut ExecCtx<'_>,
        i: usize,
        update: impl FnOnce(&mut ExecCtx<'_>) -> T,
    ) -> (T, bool) {
        let (r, changed, candidates) = self.run_inner(ctx, i, update);
        let cycle = ctx.rt.cycle();
        for id in candidates {
            let canon = ctx.rt.var(id);
            if self.spend(cycle, i, &canon)
                && let Some(around) = &mut ctx.event.entry_reads
            {
                around.push(canon);
            }
        }
        (r, changed)
    }

    /// Evaluate consumer `i` (`target`) with its catch-up deliveries and scope,
    /// restore the event, refresh what the arm reads when its first run or a
    /// bind changed it, and spend only the pending fires the consumer still
    /// reads.
    pub(crate) fn evaluate<S: ?Sized, T>(
        &mut self,
        ctx: &mut ExecCtx<'_>,
        i: usize,
        target: &mut S,
        update: impl FnOnce(&mut ExecCtx<'_>, &mut S) -> T,
        refs: impl Fn(&S, &mut Refs),
    ) -> T {
        let (r, changed, candidates) = self.run_inner(ctx, i, |ctx| update(ctx, target));
        self.evaluated(ctx, i, changed, |r| refs(target, r));
        let cycle = ctx.rt.cycle();
        for id in candidates {
            let canon = ctx.rt.var(id);
            if self.reads(i, &canon)
                && self.spend(cycle, i, &canon)
                && let Some(around) = &mut ctx.event.entry_reads
            {
                around.push(canon);
            }
        }
        r
    }

    fn read_history(&self, i: usize) -> ReadHistory {
        let cur_token = self.active_token[i];
        match &self.step_select {
            Some(ss) => ReadHistory::StepSelect {
                prev_run_read: ss.prev_run_read.clone(),
                consumer_reads: ss.consumer_reads[i].clone(),
                cur_token,
            },
            None => ReadHistory::Steps { last_read: self.last_read.clone(), cur_token },
        }
    }

    fn has_read_history(&self, i: usize) -> bool {
        match &self.step_select {
            Some(ss) => !ss.prev_run_read.is_empty() || !ss.consumer_reads[i].is_empty(),
            None => !self.last_read.is_empty(),
        }
    }

    fn history_scope(
        &mut self,
        read: ReadHistory,
        outer: Option<&Arc<CatchUp>>,
    ) -> Arc<CatchUp> {
        let same_outer =
            match (self.history.as_ref().and_then(|c| c.outer.as_ref()), outer) {
                (None, None) => true,
                (Some(x), Some(y)) => Arc::ptr_eq(x, y),
                _ => false,
            };
        if let Some(cached) = &self.history
            && let CatchUpKind::History { read: cached_read } = &cached.kind
            && cached_read.same_as(&read)
            && same_outer
        {
            return cached.clone();
        }
        let scope = Arc::new(CatchUp {
            unseen: u64::MAX,
            fresh: false,
            kind: CatchUpKind::History { read },
            outer: outer.cloned(),
        });
        self.history = Some(scope.clone());
        scope
    }

    /// Arm `i` runs: under a wake or step view, open the catch-up scope
    /// for what it learns as it runs; in an ordinary cycle, carry only
    /// its read history so nested machines starting inside can drop fires
    /// already read by another step/run or an earlier entry. What to put
    /// back, for [`Self::ran`].
    fn open(&mut self, ctx: &mut ExecCtx<'_>, i: usize) -> Opened {
        self.sync_aliases(ctx.rt.var_aliases());
        if matches!(self.clock[i], ArmClock::Asleep(_)) {
            self.active_token[i] = self.alloc_token();
        }
        let learned = mem::take(&mut ctx.event.learned);
        let entry_reads = ctx.event.entry_reads.replace(EntryReads::new());
        if !ctx.event.init() {
            if !self.has_read_history(i) {
                return Opened { scope: None, learned, entry_reads };
            }
            let read = self.read_history(i);
            let scope = self.history_scope(read, ctx.catch_up.as_ref());
            let outer = mem::replace(&mut ctx.catch_up, Some(scope));
            return Opened { scope: Some(outer), learned, entry_reads };
        }
        // an arm sleeps whenever the arm around it does
        let unseen = match &ctx.catch_up {
            Some(outer) if !outer.is_history() => {
                self.clock[i].unseen().min(outer.unseen)
            }
            _ => self.clock[i].unseen(),
        };
        let (pending, entry_owed) = match &self.step_select {
            Some(ss) => {
                let entry_owed = (!ss.entry_fired.is_empty())
                    .then(|| {
                        let spent = &ss.entry_spent[i];
                        let owed: IntSet<BindId> = ss
                            .entry_fired
                            .iter()
                            .filter(|id| !spent.contains(id))
                            .copied()
                            .collect();
                        Arc::new(owed)
                    })
                    .filter(|s| !s.is_empty());
                (ss.live_pending[i].clone(), entry_owed)
            }
            None => (self.pending.clone(), None),
        };
        let scope = CatchUp {
            unseen,
            fresh: ctx.catch_up.as_deref().is_some_and(|o| o.fresh),
            kind: CatchUpKind::Tracker {
                tracked: self.all.keys.clone(),
                pending,
                entry_owed,
                taken: Mutex::default(),
                read: self.read_history(i),
            },
            outer: ctx.catch_up.clone(),
        };
        let scope = Some(mem::replace(&mut ctx.catch_up, Some(Arc::new(scope))));
        Opened { scope, learned, entry_reads }
    }

    /// Arm `i` ran this cycle: close the scope [`Self::open`] opened.
    /// Whether the evaluation changed what the arm reads
    /// ([`Event::learned`]).
    fn ran(&mut self, ctx: &mut ExecCtx<'_>, i: usize, opened: Opened) -> bool {
        let changed = ctx.event.learned;
        ctx.event.learned |= opened.learned;
        let cycle = ctx.rt.cycle();
        let mut taken_spent: SmallVec<[BindId; 4]> = SmallVec::new();
        if let Some(outer) = opened.scope
            && let Some(scope) = mem::replace(&mut ctx.catch_up, outer)
        {
            let taken = match &scope.kind {
                CatchUpKind::Tracker { taken, .. } => mem::take(&mut *taken.lock()),
                CatchUpKind::Fresh | CatchUpKind::Body | CatchUpKind::History { .. } => {
                    IntSet::default()
                }
            };
            drop(scope);
            for id in taken.iter() {
                if self.spend(cycle, i, id) {
                    taken_spent.push(*id);
                }
            }
        }
        let read = mem::replace(&mut ctx.event.entry_reads, opened.entry_reads);
        for id in taken_spent {
            if let Some(around) = &mut ctx.event.entry_reads {
                around.push(id);
            }
        }
        for id in read.into_iter().flatten() {
            let canon = ctx.rt.var(id);
            let is_entry =
                self.step_select.as_ref().is_some_and(|ss| ss.entry_ids.contains(&canon));
            if !self.spend(cycle, i, &canon)
                && !is_entry
                && self.passed[i].contains(&canon)
                && ctx.rt.store_get(&canon).is_some_and(|(tv, _)| !tv.is_bottom())
            {
                self.record_read(cycle, i, canon);
            }
            if let Some(around) = &mut ctx.event.entry_reads {
                around.push(id)
            }
        }
        if let ArmClock::Asleep(_) = self.clock[i] {
            self.passed[i].clear()
        }
        self.clock[i].ran(cycle);
        changed
    }

    /// The first cycle whose writes arm `i` did not see.
    pub(crate) fn unseen(&self, i: usize) -> u64 {
        self.clock[i].unseen()
    }

    /// Arm `i` stops running in `cycle` (a guard its select no longer
    /// reaches): it was awake until the cycle before. An arm already
    /// asleep stays asleep since it fell.
    pub(crate) fn fell_asleep(&mut self, i: usize, cycle: u64) {
        self.clock[i].fell_asleep(cycle)
    }

    /// Every awake arm falls asleep in `cycle`: the node holding them sleeps.
    pub(crate) fn all_fell_asleep(&mut self, cycle: u64) {
        for c in self.clock.iter_mut() {
            c.fell_asleep(cycle)
        }
    }

    /// Arm `i` is entered: the carried fires it reads are its entry's.
    pub(crate) fn enter(&mut self, ctx: &ExecCtx<'_>, i: usize) {
        self.sync_aliases(ctx.rt.var_aliases());
        let Some(set) = self.per_arm.get(i) else { return };
        let Self { carried, pending, .. } = self;
        if carried.is_empty() || set.is_empty() {
            return;
        }
        if set.len() <= carried.len() {
            for id in set.iter() {
                if carried.remove(id) {
                    Arc::make_mut(pending).insert(*id);
                }
            }
        } else {
            carried.retain(|id| {
                let read = set.contains(id);
                if read {
                    Arc::make_mut(pending).insert(*id);
                }
                !read
            });
        }
    }

    /// Inject one catch-up FIRED delivery at the current standing value for
    /// each pending input consumer `i` may read that is not delivered live
    /// this cycle (or the last genuinely-fired value for an awaited stream
    /// that went bottom before entry). Returns the injected entries for
    /// [`Self::restore`] and the pending inputs to spend once consumer `i`'s
    /// active reads are known; step-entry inputs are spent immediately.
    fn deliver(
        &mut self,
        ctx: &mut ExecCtx<'_>,
        i: usize,
    ) -> (Injected, SmallVec<[BindId; 8]>) {
        self.sync_aliases(ctx.rt.var_aliases());
        let mut injected = Injected::new();
        let mut candidates: SmallVec<[BindId; 8]> = SmallVec::new();
        let awake = matches!(self.clock[i], ArmClock::Awake { .. }) && !ctx.event.init();
        if let Some(ss) = &mut self.step_select {
            if !ss.entry_fired.is_empty()
                && let Some(set) = self.per_arm.get(i)
            {
                let spent = &mut ss.entry_spent[i];
                let passed = &self.passed[i];
                let read: SmallVec<[BindId; 8]> = ss
                    .entry_fired
                    .iter()
                    .filter(|id| {
                        set.contains(id)
                            && !spent.contains(id)
                            && (!awake || (!passed.contains(id) && fires(ctx, id)))
                    })
                    .copied()
                    .collect();
                for id in read {
                    spent.insert(id);
                    if !awake {
                        inject(ctx, id, &mut injected);
                    }
                }
            }
        }
        let quiet = match &self.step_select {
            Some(ss) => ss.live_pending[i].is_empty(),
            None => true,
        };
        if quiet && self.pending.is_empty() {
            return (injected, candidates);
        }
        candidates.extend(self.learned[i].iter().filter(|id| fires(ctx, id)).copied());
        let set = &self.per_arm[i];
        let passed = &self.passed[i];
        let active = |id: &BindId| !awake || (!passed.contains(id) && fires(ctx, id));
        let unread: SmallVec<[BindId; 8]> =
            common(&self.pending, set).filter(active).collect();
        let read = match &self.step_select {
            Some(ss) => common(&ss.live_pending[i], set).filter(active).collect(),
            None => unread.clone(),
        };
        if self.step_select.is_some() {
            candidates.extend(unread);
        }
        let is_await = self.await_consumers.get(i);
        for id in read {
            candidates.push(id);
            if !awake {
                let saved = self.awaited_values.get(&id).cloned();
                if is_await && self.awaited.contains(&id) {
                    inject_awaited(ctx, id, saved, &mut injected);
                } else {
                    inject(ctx, id, &mut injected);
                }
            }
        }
        (injected, candidates)
    }

    pub(crate) fn restore(event: &mut Event, injected: Injected) {
        for (id, prior) in injected.into_iter().rev() {
            event.variables.put_back(id, prior);
        }
    }

    /// Forget the fires of `inputs` made before the cycle `since`: a run
    /// that starts owes what it awaits nothing from before it.
    pub(crate) fn forget_before(
        &mut self,
        ctx: &ExecCtx<'_>,
        inputs: &IntSet<BindId>,
        since: u64,
    ) {
        self.sync_aliases(ctx.rt.var_aliases());
        if self.pending.is_empty() || inputs.is_empty() {
            return;
        }
        let canon: Scratch = inputs.iter().map(|id| ctx.rt.var(*id)).collect();
        let stale = |id: &BindId| self.fired_at.get(id).is_none_or(|c| *c < since);
        if canon.iter().any(|id| self.pending.contains(id) && stale(id)) {
            let fired_at = &mut self.fired_at;
            let awaited_values = &mut self.awaited_values;
            Arc::make_mut(&mut self.pending).retain(|id| {
                let drop =
                    canon.contains(id) && fired_at.get(id).is_none_or(|c| *c < since);
                if drop {
                    fired_at.remove(id);
                    awaited_values.remove(id);
                }
                !drop
            });
        }
    }
}
