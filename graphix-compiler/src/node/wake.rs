//! The seq machine's fire tracking (`design/seq_blocks.md`): what a step,
//! a step's select and a call a step issues are owed of the fires they
//! did not see. A body owes and is owed nothing
//! (`design/bind_driven_bodies.md`, [`in_body`]).

use super::{VarRead, read_var};
use crate::{
    BindId, Event, ExecCtx, Refs, TagValue,
    branch::{Prior, Stamp, VarAliases},
    env::Env,
    prune::BoundaryRef,
};
use nohash::{IntMap, IntSet};
use parking_lot::Mutex;
use poolshark::local::LPooled;
use smallvec::SmallVec;
use std::{cell::Cell, mem};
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
        /// The pending fires this evaluation was owed: it read them, so it
        /// consumes their bits when it ends.
        taken: Mutex<IntSet<BindId>>,
    },
    /// A call issued as a fresh frame ([`FreshFrame`]): every input that
    /// stands is owed, unless a select inside it tracks the input.
    Fresh,
    /// The scope of a body (a select's arm or guard, a paused
    /// collection's slots, an absent call's instance): it owes nothing.
    Body,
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
    /// Whether a store entry with `stamp` reaches this catch-up scope: a
    /// fresh frame takes any standing value, while a tracker scope takes
    /// only values actually delivered from `unseen` on.
    fn reached_by(&self, stamp: Stamp) -> bool {
        matches!(self.kind, CatchUpKind::Fresh) || stamp.delivered_since(self.unseen)
    }

    /// Whether a fire of `id` no reader saw is this evaluation's: by the
    /// bit of the innermost select that tracks `id`, which it takes.
    fn owes(&self, id: &BindId) -> bool {
        if matches!(self.kind, CatchUpKind::Body) {
            return false;
        }
        let mut scope = Some(self);
        while let Some(s) = scope {
            match &s.kind {
                CatchUpKind::Body => (),
                CatchUpKind::Tracker { tracked, pending, taken } => {
                    if tracked.contains(id) {
                        let owed = pending.contains(id);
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
}

/// Run `f`, the evaluation of a body: a body is driven by its binds, so
/// the catch-up scope around it owes what it learns as it runs nothing.
pub(crate) fn in_body<T>(
    ctx: &mut ExecCtx<'_>,
    f: impl FnOnce(&mut ExecCtx<'_>) -> T,
) -> T {
    // CR claude for eric: [bug/high] This opens a scope that owes nothing even when the
    // body is entered in the update of a seq step's birth, inside the call's
    // `FreshFrame`. A callee resolved statically in that arm or guard reads its
    // captures as delivered, since the frame's refs name them; one bound at its
    // dispatch asks `deliver_owed` here and gets nothing, though its constants fire. So
    // a step whose callee calls a function value from a select arm or a guard stalls in
    // its first run, for good, when that function consumes a standing capture. A
    // handler in a struct is enough: with `let h = { load: |_| read_all(path) }`, a
    // function whose arm is `` `Load(n) => (h.load)(n) `` never answers the step that
    // calls it, and answers without the select or when the callee resolves statically.
    // bind_driven_bodies.md section 4 says a body entered in the update of a step's
    // birth is part of that birth, and seq_blocks.md 6.3 says every input of a callee
    // bound as it runs is delivered; the end of seq_blocks.md 6.4 ("a callee bound
    // inside an arm in a step's callee is delivered nothing") describes the behaviour
    // here. Proposed: keep the enclosing scope when `ctx.event.born()`, so that only a
    // body entered later owes nothing, limit the 6.4 sentence to such a body, and pin
    // an arm and a guard with a static and a run-time-bound callee. The fix is not
    // built or tested. probe:
    // design/review-2026-12-26/repro/c-callsite-step-dynamic-callee-in-arm.gx The
    // choice is D94 in cr-discuss.md. (c-callsite-03)
    let outer = match &ctx.catch_up {
        Some(outer) if ctx.event.init() && !matches!(outer.kind, CatchUpKind::Body) => {
            outer.clone()
        }
        _ => return f(ctx),
    };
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

/// A call a seq step issues, run as a fresh frame: everything it reads
/// that stands is delivered, fired, whether it reads it now (its
/// arguments, its callee's captures) or learns it as it runs (a callee
/// bound at its dispatch).
pub(crate) struct FreshFrame {
    outer: Option<Arc<CatchUp>>,
    injected: Injected,
}

impl FreshFrame {
    /// Open the frame around the update of the call `fill` collects.
    pub(crate) fn open(ctx: &mut ExecCtx<'_>, fill: impl FnOnce(&mut Refs)) -> Self {
        let scope = CatchUp {
            unseen: 0,
            fresh: true,
            kind: CatchUpKind::Fresh,
            outer: ctx.catch_up.clone(),
        };
        let outer = mem::replace(&mut ctx.catch_up, Some(Arc::new(scope)));
        let injected = deliver_owed(ctx, fill);
        Self { outer, injected }
    }

    /// Close the frame once the call has updated.
    pub(crate) fn close(self, ctx: &mut ExecCtx<'_>) {
        TrackedFires::restore(ctx.event, self.injected);
        ctx.catch_up = self.outer;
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
    if ctx.catch_up.is_none() {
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
    if !ctx.event.init() {
        ctx.rt.mark_readers(id);
    }
    injected.push((id, ctx.event.variables.put(id, TagValue::fired(v))));
}

/// The seq machine's fire tracking (`design/seq_blocks.md`): one fire
/// bit per input of an arm (a step, or an arm of a step's select), set
/// when the input fires and consumed by the arm evaluation that reads it,
/// so an entered arm receives exactly the fires no reader saw, once, at
/// the current standing value. A select gives each guard a consumer slot
/// in the same tracker. The scrutinee and pattern binds (of any enclosing
/// select) are not delivered by it. Survives sleep.
#[derive(Debug, Default)]
pub(crate) struct TrackedFires {
    /// Per arm: the body's free refs. Refreshed at each deselect, when
    /// the arm's subtree is fully materialized; an evaluation that
    /// changed what the arm reads takes out what it reads no more.
    per_arm: Vec<IntSet<BindId>>,
    /// Per arm: the inputs the pattern binds the body reads are facets
    /// of. Reading a facet consumes the input's fire; the facet itself
    /// is never delivered.
    consumes: Vec<IntSet<BindId>>,
    /// The union of `per_arm`'s keys.
    all: Inputs,
    /// Sound fires no arm evaluation has consumed yet.
    pending: Arc<IntSet<BindId>>,
    /// The cycle each `pending` entry last genuinely fired (excluding quiet
    /// `Tag::MOVED` stands that advance `store_get`'s `Stamp` without firing).
    fired_at: IntMap<BindId, u64>,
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
    /// The `VarAliases::read_at` generation this tracker's keys were last
    /// canonicalized against (`u64::MAX` before the first sync).
    aliases_read_at: u64,
}

/// What [`TrackedFires::open`] put aside, for [`TrackedFires::ran`].
struct Opened {
    scope: Option<Option<Arc<CatchUp>>>,
    learned: bool,
}

/// Whether `id` is delivered fired this cycle.
fn fires(ctx: &ExecCtx<'_>, id: &BindId) -> bool {
    matches!(
        read_var(ctx, id),
        Some(VarRead::Delivered(tv)) if super::delivered_view(ctx.event, tv).is_fired()
    )
}

/// One bit per arm; inline up to 64 arms.
#[derive(Debug, Default)]
pub(crate) struct ArmMask(SmallVec<[u64; 1]>);

impl ArmMask {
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
    /// An arm's tracked inputs into `inputs` and the pattern-bind inputs
    /// it consumes into `consumes`, both cleared first, from `r`: the
    /// arm's refs with its own binds in `bound`.
    fn arm_refs(
        env: &Env,
        aliases: Option<&VarAliases>,
        r: &Refs,
        inputs: &mut IntSet<BindId>,
        consumes: &mut IntSet<BindId>,
    ) {
        inputs.clear();
        consumes.clear();
        let canon = |id: BindId| aliases.map_or(id, |a| a.var(id));
        // CR claude for claude: [bug/high] A pattern bind of an enclosing select is not
        // tracked here; a read of it counts as a read of every input of that select's
        // scrutinee instead. A seq in the arm loses events both ways. In `select ev { x
        // => seq go { until live(ready); let v = await(x); v } }` a fire of `ev` while
        // the `until` waits is never recorded for `x`, so the `await` takes the next
        // event, or hangs if there is none; `await(ev)`, or a `let y = x` and
        // `await(y)`, takes the right one. In `select (a, ev) { (x, _) => .. }` a step
        // that reads `x` spends the pending fire of `ev` too, and a later `await(ev)`
        // misses an event no step read; `let (x, _) = (a, ev)` does not.
        // design/seq_blocks.md says `await` takes a fire made while an earlier step was
        // under way. Track the bind as an input of its own (`bind_event` delivers it
        // like any variable), so a read of it spends its own fire and `consumes` can
        // go. That changes a rule the same doc states (the `per_arm` and `consumes`
        // bullets, and `Binder::SelectPattern`'s comment): a step that reads `x` and
        // then awaits `ev` will take the same event, as it does today after `let x =
        // ev`. Update them together. `guard_refs` must then list the pattern's own
        // binds as bound. probe:
        // design/review-2026-12-26/repro/c-select-wake-await-pattern-bind.gx
        // (c-select-wake-03)
        for id in r.refed.difference(&r.bound).copied() {
            match env.pattern_inputs(id) {
                None => {
                    inputs.insert(canon(id));
                }
                Some(ids) => consumes.extend(ids.iter().map(|pid| canon(*pid))),
            }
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
        for set in self.consumes.iter_mut() {
            remap_set(set);
        }
        for set in self.learned.iter_mut() {
            remap_set(set);
        }
        remap_set(&mut self.carried);
        if self.pending.iter().any(|id| aliases.var(*id) != *id) {
            let pending = Arc::make_mut(&mut self.pending);
            remap_set(pending);
        }
        if self.fired_at.keys().any(|id| aliases.var(*id) != *id) {
            let old = mem::take(&mut self.fired_at);
            for (id, c) in old {
                let var = aliases.var(id);
                self.fired_at
                    .entry(var)
                    .and_modify(|prev| *prev = (*prev).max(c))
                    .or_insert(c);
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
        env: &Env,
        cycle: u64,
        n: usize,
        mut fill: impl FnMut(usize, &mut Refs),
    ) -> Self {
        let mut t = TrackedFires {
            per_arm: (0..n).map(|_| IntSet::default()).collect(),
            consumes: (0..n).map(|_| IntSet::default()).collect(),
            all: Inputs::default(),
            pending: Arc::default(),
            fired_at: IntMap::default(),
            carried: IntSet::default(),
            ran: ArmMask::new(n),
            clock: vec![ArmClock::Asleep(cycle); n],
            learned: (0..n).map(|_| IntSet::default()).collect(),
            aliases_read_at: u64::MAX,
        };
        for i in 0..n {
            let mut r = Refs::default();
            with_external_refs(|| fill(i, &mut r));
            Self::arm_refs(env, None, &r, &mut t.per_arm[i], &mut t.consumes[i]);
        }
        for id in t.per_arm.iter().flatten() {
            t.all.add(*id);
        }
        t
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
        let Self {
            per_arm,
            consumes,
            all,
            pending,
            fired_at,
            carried,
            clock,
            learned,
            ..
        } = self;
        let woke = match clock[i] {
            ArmClock::Awake { since, .. } => Some(since),
            ArmClock::Asleep(_) => None,
        };
        clock[i].fell_asleep(ctx.rt.cycle());
        let mut r = Refs::default();
        if slept {
            with_external_refs(|| fill(&mut r));
        } else {
            fill(&mut r);
        }
        let old = mem::take(&mut per_arm[i]);
        Self::arm_refs(
            &ctx.env,
            Some(ctx.rt.var_aliases()),
            &r,
            &mut per_arm[i],
            &mut consumes[i],
        );
        for id in per_arm[i].iter() {
            if !old.contains(id) {
                all.add(*id);
                if !learned[i].contains(id)
                    && pending.contains(id)
                    && let Some(woke) = woke
                    && ctx
                        .rt
                        .store_get(id)
                        .is_some_and(|(_, stamp)| stamp.delivered_since(woke))
                {
                    Arc::make_mut(pending).remove(id);
                    fired_at.remove(id);
                }
            }
        }
        learned[i].clear();
        for id in old.iter() {
            if !per_arm[i].contains(id) {
                Self::unread(all, pending, fired_at, carried, id)
            }
        }
    }

    /// One arm fewer reads `id`: where none reads it now, its fire is
    /// nobody's.
    fn unread(
        all: &mut Inputs,
        pending: &mut Arc<IntSet<BindId>>,
        fired_at: &mut IntMap<BindId, u64>,
        carried: &mut IntSet<BindId>,
        id: &BindId,
    ) {
        if all.drop_one(id) {
            if pending.contains(id) {
                Arc::make_mut(pending).remove(id);
                fired_at.remove(id);
            }
            carried.remove(id);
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
        ctx: &ExecCtx<'_>,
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
        let (mut inputs, mut consumed): (Scratch, Scratch) =
            (LPooled::take(), LPooled::take());
        if first {
            let mut r = Refs::without_callees();
            fill(&mut r);
            Self::arm_refs(&ctx.env, Some(aliases), &r, &mut inputs, &mut consumed);
            let Self { per_arm, consumes, all, pending, fired_at, .. } = self;
            for id in inputs.drain() {
                if per_arm[i].insert(id) {
                    all.add(id);
                    if pending.contains(&id) {
                        Arc::make_mut(pending).remove(&id);
                        fired_at.remove(&id);
                    }
                }
            }
            consumes[i].extend(consumed.drain());
        }
        if !changed {
            return;
        }
        let mut r = Refs::default();
        with_external_refs(|| fill(&mut r));
        Self::arm_refs(&ctx.env, Some(aliases), &r, &mut inputs, &mut consumed);
        let Self { per_arm, all, pending, fired_at, carried, learned, .. } = self;
        let learned = &mut learned[i];
        learned.retain(|id| inputs.contains(id));
        per_arm[i].retain(|id| {
            let read = inputs.contains(id);
            if !read {
                Self::unread(all, pending, fired_at, carried, id)
            }
            read
        });
        for id in inputs.drain() {
            if !per_arm[i].contains(&id)
                && learned.insert(id)
                && pending.contains(&id)
                && fires(ctx, &id)
            {
                Arc::make_mut(pending).remove(&id);
                fired_at.remove(&id);
            }
        }
    }

    /// Record this cycle's sound fires of tracked inputs. Runs before
    /// routing, so the taken arm consumes same-cycle fires immediately
    /// and no-arm cycles accumulate them for a future waker.
    pub(crate) fn observe(&mut self, ctx: &ExecCtx<'_>) {
        self.observe_except(ctx, &[], None)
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
        let Self {
            all, pending, fired_at, carried: carried_bits, per_arm, learned, ..
        } = self;
        // CR claude for claude: [bug/medium] A seq step that names `ev` in plain text
        // reads it once, through its entry snapshot, but `ev` is in the step's
        // `per_arm` set, so every fire of it while the step is under way counts as seen
        // and is owed to no later step. In `seq t { let a = slow(ev); let b =
        // await(ev); (a, b) }` an event that arrives while `slow` works is lost: the
        // `await` takes the one after it, or the run stalls for good if there is none.
        // With `let p = ev; let a = slow(p);` the same event is taken. seq_blocks.md
        // says the step's `ev` does not change while it runs, and that `await` takes
        // the first fire no earlier step read. A variable read only by the entry
        // snapshot should not count as seen once the entry sample is taken. probe:
        // design/review-2026-12-26/repro/x-engine-seq-errors-await-loses-event-named-by-earlier-step.gx
        // (x-engine-seq-errors-03)
        let seen: Scratch = evaluated
            .iter()
            .flat_map(|i| per_arm[*i].iter().chain(learned[*i].iter()).copied())
            .collect();
        for id in all.keys.iter() {
            let carry = carry_vars.as_ref().is_some_and(|c| c.contains(id));
            if (carry || !seen.contains(id)) && fires(ctx, id) {
                if carry {
                    carried_bits.insert(*id);
                } else {
                    if !pending.contains(id) {
                        Arc::make_mut(pending).insert(*id);
                    }
                    fired_at.insert(*id, cycle);
                }
            }
        }
    }

    /// Record each late fire ([`crate::Event::late`]) to a reader in a
    /// boundary `holds(i, b)` says arm `i` holds: the walk passed the arm
    /// when the fire was made, so the arm owes it if it does not run this
    /// cycle. `holds` answers false for an arm awake this cycle.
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
        let Self { all, pending, fired_at, per_arm, .. } = self;
        for id in all.keys.iter() {
            if fired_at.get(id) == Some(&cycle) || ctx.event.variables.contains_key(id) {
                continue;
            }
            let Some(fires) = late.get(&ctx.event.variables.var(*id)) else {
                continue;
            };
            let inside = fires.iter().any(|(r, tv)| {
                tv.tag().triggers()
                    && r.root == root
                    && per_arm
                        .iter()
                        .enumerate()
                        .any(|(i, ids)| ids.contains(id) && holds(i, r.boundary.as_ref()))
            });
            if inside {
                if let crate::branch::RtView::Fork(f) = &ctx.rt {
                    f.note_read(*id);
                }
                if !pending.contains(id) {
                    Arc::make_mut(pending).insert(*id);
                }
                fired_at.insert(*id, cycle);
            }
        }
    }

    /// Run `update` under arm `i`'s catch-up scope, without delivering
    /// tracked fires (a select guard, which reads only its pattern binds).
    pub(crate) fn in_scope<T>(
        &mut self,
        ctx: &mut ExecCtx<'_>,
        i: usize,
        update: impl FnOnce(&mut ExecCtx<'_>) -> T,
    ) -> T {
        let scope = self.open(ctx, i);
        let r = update(ctx);
        self.ran(ctx, i, scope);
        r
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
        let injected = self.deliver(ctx, i);
        let scope = self.open(ctx, i);
        let r = update(ctx);
        let changed = self.ran(ctx, i, scope);
        Self::restore(ctx.event, injected);
        (r, changed)
    }

    /// Evaluate arm `i` (`target`) with its catch-up deliveries and scope,
    /// restore the event, and refresh what the arm reads when its first
    /// run or a bind changed it.
    pub(crate) fn evaluate<S: ?Sized, T>(
        &mut self,
        ctx: &mut ExecCtx<'_>,
        i: usize,
        target: &mut S,
        update: impl FnOnce(&mut ExecCtx<'_>, &mut S) -> T,
        refs: impl Fn(&S, &mut Refs),
    ) -> T {
        let (r, changed) = self.run(ctx, i, |ctx| update(ctx, target));
        self.evaluated(ctx, i, changed, |r| refs(target, r));
        r
    }

    /// Arm `i` runs: under a wake or step view, open the catch-up scope
    /// for what it learns as it runs; what to put back, for [`Self::ran`].
    fn open(&mut self, ctx: &mut ExecCtx<'_>, i: usize) -> Opened {
        self.sync_aliases(ctx.rt.var_aliases());
        let learned = mem::take(&mut ctx.event.learned);
        if !ctx.event.init() {
            return Opened { scope: None, learned };
        }
        // an arm sleeps whenever the arm around it does
        let unseen = match &ctx.catch_up {
            Some(outer) => self.clock[i].unseen().min(outer.unseen),
            None => self.clock[i].unseen(),
        };
        let scope = CatchUp {
            unseen,
            fresh: ctx.catch_up.as_deref().is_some_and(|o| o.fresh),
            kind: CatchUpKind::Tracker {
                tracked: self.all.keys.clone(),
                pending: self.pending.clone(),
                taken: Mutex::default(),
            },
            outer: ctx.catch_up.clone(),
        };
        let scope = Some(mem::replace(&mut ctx.catch_up, Some(Arc::new(scope))));
        Opened { scope, learned }
    }

    /// Arm `i` ran this cycle: close the scope [`Self::open`] opened.
    /// Whether the evaluation changed what the arm reads
    /// ([`Event::learned`]).
    fn ran(&mut self, ctx: &mut ExecCtx<'_>, i: usize, opened: Opened) -> bool {
        let changed = ctx.event.learned;
        ctx.event.learned |= opened.learned;
        if let Some(outer) = opened.scope
            && let Some(scope) = mem::replace(&mut ctx.catch_up, outer)
        {
            let taken = match &scope.kind {
                CatchUpKind::Tracker { taken, .. } => mem::take(&mut *taken.lock()),
                CatchUpKind::Fresh | CatchUpKind::Body => IntSet::default(),
            };
            drop(scope);
            if !taken.is_empty() {
                let pending = Arc::make_mut(&mut self.pending);
                for id in taken.iter() {
                    pending.remove(id);
                    self.fired_at.remove(id);
                }
            }
        }
        self.clock[i].ran(ctx.rt.cycle());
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

    /// Consume the bits arm `i` reads, injecting one catch-up FIRED
    /// delivery at the current standing value for each input not
    /// delivered live this cycle. Returns the injected entries for
    /// [`Self::restore`]; a bottomed or vanished input spends its bit
    /// and injects nothing. An input the arm learned as it ran spends
    /// its bit where it fires this cycle, and is delivered nothing.
    fn deliver(&mut self, ctx: &mut ExecCtx<'_>, i: usize) -> Injected {
        self.sync_aliases(ctx.rt.var_aliases());
        let mut injected = Injected::new();
        if self.pending.is_empty() {
            return injected;
        }
        let Self { per_arm, consumes, pending, fired_at, learned, .. } = self;
        let pending = Arc::make_mut(pending);
        if let Some(consumed) = consumes.get(i) {
            for id in consumed.iter() {
                pending.remove(id);
                fired_at.remove(id);
            }
        }
        if let Some(learned) = learned.get(i) {
            for id in learned.iter() {
                if pending.contains(id) && fires(ctx, id) {
                    pending.remove(id);
                    fired_at.remove(id);
                }
            }
        }
        let Some(set) = per_arm.get(i) else { return injected };
        let read: SmallVec<[BindId; 8]> = if pending.len() <= set.len() {
            pending.iter().filter(|id| set.contains(id)).copied().collect()
        } else {
            set.iter().filter(|id| pending.contains(id)).copied().collect()
        };
        // CR claude for claude: [bug/high] A call in a later arm of a step's select is
        // never issued, and the seq hangs. A step's call is issued when `pc` or one of
        // its argument snapshots is delivered fired, and an arm taken after the step's
        // entry gets that delivery from here. `pending` holds one bit per input for the
        // whole select, so the first arm that reads an input spends it for every other
        // arm. `seq start { select live(ready) { false => slow(msg), true => slow(msg)
        // } }` never completes if `ready` turns true while the first call is in flight,
        // and the seq drops every later start; with another argument in the first arm
        // it completes. A write is lost the same way, with no hang: in `{ false => {
        // println("[msg]"); never() }, true => { o <- msg; 1 } }` the seq completes and
        // `o` is never written. Keep the step's entry (`pc` and the step's snapshots)
        // as a bit per consumer, spent by that consumer's first evaluation in the run,
        // so each arm's calls and writes happen once per entry whichever arms ran
        // before it. probe:
        // design/review-2026-12-26/repro/t-seq-second-arm-call-never-issued.gx Also
        // reported as (c-select-wake-01) with
        // c-select-wake-later-arm-call-never-issued.gx. (t-seq-01)
        for id in read {
            pending.remove(&id);
            fired_at.remove(&id);
            inject(ctx, id, &mut injected);
        }
        injected
    }

    pub(crate) fn restore(event: &mut Event, injected: Injected) {
        for (id, prior) in injected {
            event.variables.put_back(id, prior)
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
            Arc::make_mut(&mut self.pending).retain(|id| {
                let drop =
                    canon.contains(id) && fired_at.get(id).is_none_or(|c| *c < since);
                if drop {
                    fired_at.remove(id);
                }
                !drop
            });
        }
    }
}
