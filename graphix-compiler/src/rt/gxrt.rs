use crate::{
    BindId, CustomBuiltinType, ExecState, TagValue,
    branch::{Stamp, Var, VarAliases},
    expr::{Expr, ExprId},
    node::place::{Path, RefPath, VarUpdate},
    prune::{BoundaryRef, Reader},
};
use ahash::AHashMap;
use chrono::prelude::*;
use futures::{FutureExt, channel::mpsc, stream::SelectAll};
use netidx_value::Value;
use nohash::{IntMap, IntSet};
use poolshark::global::GPooled;
use smallvec::SmallVec;
use std::{collections::VecDeque, fmt::Debug, time::Duration};
use tokio::{
    task::{AbortHandle, JoinSet},
    time,
};
use triomphe::Arc;

crate::dbg_flag!(
    /// `GRAPHIX_DBG_VARS=1` prints every runtime variable event:
    /// `REF_VAR`/`UNREF_VAR` (wake-interest refcounts), `SET_VAR` (queued
    /// cross-cycle writes) and `NOTIFY_SET` (same-cycle bind delivery).
    dbg_vars,
    "GRAPHIX_DBG_VARS"
);

/// How a waiting write came.
#[derive(Debug, Clone)]
pub(super) enum Via {
    /// The program's or the embedder's write.
    Write,
    /// A task's or a watch's reply, dropped when nothing references its
    /// variable any more.
    Reply,
    /// A level's write ([`GXRt::set_level`]): a later one replaces it while
    /// it waits.
    Level,
    /// A member of a set that lands in one cycle (`set_many`, a
    /// callable's arguments): the set's variables.
    Set(Arc<[BindId]>),
}

/// Writes waiting for a cycle. A variable takes one delivery a cycle, so
/// each variable's writes wait in a FIFO of their own and land in order,
/// and a cycle costs the variables waiting, not the writes. A set's
/// writes land in the one cycle where each is first in its variable's
/// FIFO.
#[derive(Debug)]
pub(super) struct Waiting<T> {
    by_id: IntMap<BindId, Fifo<T>>,
    /// The variables with writes waiting, in the order they began to.
    ids: VecDeque<BindId>,
    taken: IntSet<BindId>,
    /// Monotonic counter numbering each waiting write; 0 before any write.
    seq: u64,
}

/// One variable's writes, oldest first, each with the binding it was
/// made through and its sequence number; nearly always one, inline.
#[derive(Debug)]
struct Fifo<T> {
    /// The waiting writes are `q[head..]`, every one `Some` in ascending
    /// sequence order; the taken ones before them are `None` until they
    /// are half of `q`.
    q: SmallVec<[Option<(T, Via, BindId, u64)>; 1]>,
    head: usize,
}

impl<T> Default for Fifo<T> {
    fn default() -> Self {
        Self { q: SmallVec::new(), head: 0 }
    }
}

impl<T> Fifo<T> {
    fn is_empty(&self) -> bool {
        self.head == self.q.len()
    }

    fn push(&mut self, w: (T, Via, BindId, u64)) {
        self.q.push(Some(w))
    }

    fn front(&self) -> Option<&(T, Via, BindId, u64)> {
        self.q.get(self.head).and_then(Option::as_ref)
    }

    fn back_mut(&mut self) -> Option<&mut (T, Via, BindId, u64)> {
        match self.is_empty() {
            true => None,
            false => self.q.last_mut().and_then(Option::as_mut),
        }
    }

    fn pop_front(&mut self) -> Option<(T, Via, BindId, u64)> {
        let w = self.q.get_mut(self.head)?.take();
        self.head += 1;
        if self.head * 2 >= self.q.len() {
            self.q.drain(..self.head);
            self.head = 0;
        }
        w
    }
}

impl<T> Default for Waiting<T> {
    fn default() -> Self {
        Self {
            by_id: IntMap::default(),
            ids: VecDeque::new(),
            taken: IntSet::default(),
            seq: 0,
        }
    }
}

impl<T> Waiting<T> {
    pub(super) fn push(&mut self, id: BindId, t: T, via: Via) {
        self.push_from(id, id, t, via)
    }

    fn push_with_seq(&mut self, id: BindId, from: BindId, t: T, via: Via, seq: u64) {
        let q = self.by_id.entry(id).or_default();
        if q.is_empty() {
            self.ids.push_back(id);
        }
        q.push((t, via, from, seq));
    }

    /// Push a write to the variable `id` made through the binding `from`.
    pub(super) fn push_from(&mut self, id: BindId, from: BindId, t: T, via: Via) {
        self.seq += 1;
        let seq = self.seq;
        self.push_with_seq(id, from, t, via, seq);
    }

    /// Push a level's write, replacing the variable's last waiting write
    /// when that is a level's too and `replaces` it.
    pub(super) fn push_level(
        &mut self,
        id: BindId,
        from: BindId,
        t: T,
        replaces: impl FnOnce(&T) -> bool,
    ) {
        match self.by_id.get_mut(&id).and_then(|q| q.back_mut()) {
            Some((last, Via::Level, by, _)) if replaces(last) => {
                *last = t;
                *by = from
            }
            _ => self.push_from(id, from, t, Via::Level),
        }
    }

    /// The sequence number of the latest write pushed, or 0 before any.
    pub(super) fn seq(&self) -> u64 {
        self.seq
    }

    /// Whether any waiting write was queued at or before `seq`.
    pub(super) fn has_at_or_before(&self, seq: u64) -> bool {
        self.by_id.values().any(|q| q.front().is_some_and(|(_, _, _, s)| *s <= seq))
    }

    /// Drop every write waiting for `id`; `take` passes over its place
    /// in line.
    pub(super) fn forget(&mut self, id: &BindId) {
        self.by_id.remove(id);
    }

    /// Drop the writes waiting for the variable `id` that were made
    /// through the binding `from`.
    pub(super) fn forget_from(&mut self, id: &BindId, from: &BindId) {
        let Some(q) = self.by_id.get_mut(id) else { return };
        let mut kept: SmallVec<[Option<(T, Via, BindId, u64)>; 1]> =
            q.q.drain(q.head..)
                .filter(|w| w.as_ref().is_some_and(|(_, _, by, _)| by != from))
                .collect();
        q.q.clear();
        q.q.append(&mut kept);
        q.head = 0;
        if q.is_empty() {
            self.by_id.remove(id);
        }
    }

    /// The writes waiting for the variable `id` that were made through
    /// the binding `from` wait for `from`, a variable of its own again,
    /// each alone.
    pub(super) fn move_from(&mut self, id: &BindId, from: &BindId) {
        let Some(q) = self.by_id.get_mut(id) else { return };
        let (mut moved, mut kept): (SmallVec<[_; 1]>, SmallVec<[_; 1]>) =
            q.q.drain(q.head..)
                .partition(|w| w.as_ref().is_some_and(|(_, _, by, _)| by == from));
        q.q.clear();
        q.q.append(&mut kept);
        q.head = 0;
        if q.is_empty() {
            self.by_id.remove(id);
        }
        for (t, via, _, seq) in moved.drain(..).flatten() {
            let via = match via {
                Via::Set(_) => Via::Write,
                via => via,
            };
            self.push_with_seq(*from, *from, t, via, seq)
        }
    }

    /// The writes waiting for `id`.
    pub(super) fn waiting(&self, id: &BindId) -> usize {
        self.by_id.get(id).map_or(0, |q| q.q.len() - q.head)
    }

    pub(super) fn has(&self, id: &BindId) -> bool {
        self.by_id.contains_key(id)
    }

    pub(super) fn is_empty(&self) -> bool {
        self.by_id.is_empty()
    }

    fn pop(&mut self, id: &BindId) -> (T, Via) {
        let q = self.by_id.get_mut(id).expect("a waiting variable");
        let (t, via, _, _) = q.pop_front().expect("a waiting write");
        if q.is_empty() {
            self.by_id.remove(id);
        }
        (t, via)
    }

    /// This cycle's deliveries into `out`: each waiting variable's first
    /// write, a set's only when it is first for every member.
    pub(super) fn take(&mut self, out: &mut Vec<(BindId, T, Via)>) {
        for _ in 0..self.ids.len() {
            let id = self.ids.pop_front().expect("a waiting variable");
            let Some((_, via, _, _)) = self.by_id.get(&id).and_then(|q| q.front()) else {
                continue;
            };
            if !self.taken.contains(&id) {
                match via {
                    Via::Set(members) => {
                        let members = members.clone();
                        // a member whose writes were forgotten is not waited for
                        let first = |m: &BindId| {
                            !self.taken.contains(m)
                                && self.by_id.get(m).and_then(|q| q.front()).is_none_or(
                                    |(_, v, _, _)| matches!(v, Via::Set(s) if Arc::ptr_eq(s, &members)),
                                )
                        };
                        if members.iter().all(first) {
                            for m in members.iter() {
                                if !self.by_id.contains_key(m) {
                                    continue;
                                }
                                let (t, via) = self.pop(m);
                                self.taken.insert(*m);
                                out.push((*m, t, via));
                            }
                        }
                    }
                    Via::Write | Via::Reply | Via::Level => {
                        let (t, via) = self.pop(&id);
                        self.taken.insert(id);
                        out.push((id, t, via));
                    }
                }
            }
            if self.by_id.contains_key(&id) {
                self.ids.push_back(id);
            }
        }
        self.taken.clear();
    }
}

/// The most readers a variable keeps in a list before it hashes them.
const FEW_READERS: usize = 8;

/// A variable's readers and how many times each reads it: a list while
/// few, hashed past that, so a variable every slot of a collection reads
/// registers each in O(1).
#[derive(Debug)]
pub(super) enum Readers {
    Few(SmallVec<[(Reader, u32); 1]>),
    Many(AHashMap<Reader, u32>),
}

impl Default for Readers {
    fn default() -> Self {
        Self::Few(SmallVec::new())
    }
}

impl Readers {
    /// Add `n` reads by `r`.
    fn add(&mut self, r: Reader, n: u32) {
        match self {
            Self::Few(few) => match few.iter().position(|(e, _)| *e == r) {
                Some(i) => few[i].1 += n,
                None if few.len() < FEW_READERS => few.push((r, n)),
                None => {
                    let mut many: AHashMap<Reader, u32> = few.drain(..).collect();
                    many.insert(r, n);
                    *self = Self::Many(many)
                }
            },
            Self::Many(many) => *many.entry(r).or_insert(0) += n,
        }
    }

    /// Drop `n` reads by `r`; false when `r` reads nothing here.
    fn remove(&mut self, r: &Reader, n: u32) -> bool {
        match self {
            Self::Few(few) => {
                let Some(i) = few.iter().position(|(e, _)| e == r) else { return false };
                few[i].1 = few[i].1.saturating_sub(n);
                if few[i].1 == 0 {
                    few.swap_remove(i);
                }
            }
            Self::Many(many) => {
                let Some(left) = many.get_mut(r) else { return false };
                *left = left.saturating_sub(n);
                if *left == 0 {
                    many.remove(r);
                }
            }
        }
        true
    }

    fn reads(&self, r: &Reader) -> bool {
        match self {
            Self::Few(few) => few.iter().any(|(e, _)| e == r),
            Self::Many(many) => many.contains_key(r),
        }
    }

    fn is_empty(&self) -> bool {
        match self {
            Self::Few(few) => few.is_empty(),
            Self::Many(many) => many.is_empty(),
        }
    }

    pub(super) fn iter(&self) -> impl Iterator<Item = (&Reader, u32)> {
        let (few, many) = match self {
            Self::Few(few) => (Some(few.iter().map(|(r, n)| (r, *n))), None),
            Self::Many(many) => (None, Some(many.iter().map(|(r, n)| (r, *n)))),
        };
        few.into_iter().flatten().chain(many.into_iter().flatten())
    }
}

#[derive(Debug)]
pub struct GXRt {
    /// The (production, cycle-stamp) of every bound variable's last
    /// delivery; the cross-cycle read is [`GXRt::store`].
    pub(super) store: IntMap<BindId, (TagValue, Stamp)>,
    /// Bumped after each cycle's nodes ran; also the trace
    /// recorder's cycle number.
    pub(super) cycle: u64,
    /// Cycle number of the most recent non-quiet program cycle (unchanged across
    /// held debugger `eval` cycles so `SeqMachine` awaits stay intact).
    pub(super) last_program_cycle: u64,
    /// Each variable's readers (the root expression and the boundary
    /// around the read) and how many times each reads it.
    pub(super) by_ref: IntMap<BindId, Readers>,
    pub(super) var_updates: Waiting<VarUpdate>,
    /// The place each place-reference cell stands for (`GXRt::set_ref_path`).
    pub(super) ref_paths: IntMap<BindId, RefPath>,
    pub(super) custom_updates: Waiting<Box<dyn CustomBuiltinType>>,
    pub(super) tasks: JoinSet<(BindId, Value)>,
    pub(super) timer_tasks: JoinSet<(BindId, (u64, Value))>,
    /// The timers not fired yet, tagged by monotonic generation so a stale
    /// completion cannot evict a re-armed handle or deliver after cancel.
    pub(super) timers: IntMap<BindId, (u64, AbortHandle)>,
    timer_seq: u64,
    pub(super) custom_tasks: JoinSet<(BindId, Box<dyn CustomBuiltinType>)>,
    pub(super) watches:
        SelectAll<mpsc::Receiver<GPooled<Vec<(BindId, Box<dyn CustomBuiltinType>)>>>>,
    pub(super) var_watches: SelectAll<mpsc::Receiver<GPooled<Vec<(BindId, Value)>>>>,
    // held so the watch streams never end
    _keepalive_watch_tx: mpsc::Sender<GPooled<Vec<(BindId, Box<dyn CustomBuiltinType>)>>>,
    _keepalive_var_watch_tx: mpsc::Sender<GPooled<Vec<(BindId, Value)>>>,
    pub(super) updated: IntMap<ExprId, bool>,
    /// Whether a root is being updated: what it fires goes in `produced`.
    pub(super) running: bool,
    /// The variables the root being updated fired that a reader in
    /// another root reads ([`GXRt::produced`]).
    pub(super) produced: Vec<BindId>,
    /// The fires to deliver next cycle to readers that met them late.
    pub(super) late: Vec<(BindId, TagValue, Reader)>,
    /// Error-handler pollers passed in this cycle that need a wakeup next cycle.
    pub(super) late_pollers: Vec<(ExprId, BoundaryRef)>,
    /// True only while executing a non-quiet program cycle (`deliver_pending` + `update_nodes`).
    pub(super) in_program_cycle: bool,
    /// Boundaries marked outside a program cycle (e.g. via `with_ctx` or during a
    /// held quiet debugger cycle), re-marked in `deliver_late` on the next program cycle.
    pub(super) parked_boundaries: Vec<(ExprId, BoundaryRef)>,
    /// The bindings that are another's variable ([`GXRt::var_aliases`]): the
    /// compile's joins.
    pub(super) aliases: VarAliases,
    /// The readers registered through each binding in `aliases`, which
    /// become its own when its join goes.
    pub(super) alias_reads: IntMap<BindId, Readers>,
}

impl GXRt {
    /// The whole store.
    pub fn store(&self) -> &IntMap<BindId, (TagValue, Stamp)> {
        &self.store
    }

    /// Whether something may still deliver without new input: a spawned
    /// or custom task, an armed timer, or a watch besides the two the
    /// runtime holds open.
    pub(super) fn outstanding(&self) -> bool {
        self.replies_pending()
            || !self.timers.is_empty()
            || self.watches.len() > 1
            || self.var_watches.len() > 1
    }

    /// Whether a spawned or custom task may still reply.
    pub(super) fn replies_pending(&self) -> bool {
        !self.tasks.is_empty() || !self.custom_tasks.is_empty()
    }

    /// An execution state over a new runtime.
    pub fn new_state() -> anyhow::Result<ExecState> {
        ExecState::new(Self::new())
    }

    /// A runtime with no network; packages deliver external events
    /// through `watch`/`watch_var`/`spawn_var`.
    pub fn new() -> Self {
        let tasks = JoinSet::new();
        let timer_tasks = JoinSet::new();
        let custom_tasks = JoinSet::new();
        let (keepalive_watch_tx, dummy_rx) = mpsc::channel(1);
        let mut watches = SelectAll::new();
        watches.push(dummy_rx);
        let (keepalive_var_watch_tx, dummy_rx) = mpsc::channel(1);
        let mut var_watches = SelectAll::new();
        var_watches.push(dummy_rx);
        Self {
            store: IntMap::default(),
            cycle: 0,
            last_program_cycle: 0,
            by_ref: IntMap::default(),
            var_updates: Waiting::default(),
            ref_paths: IntMap::default(),
            custom_updates: Waiting::default(),
            updated: IntMap::default(),
            running: false,
            produced: Vec::new(),
            late: Vec::new(),
            late_pollers: Vec::new(),
            in_program_cycle: false,
            parked_boundaries: Vec::new(),
            aliases: VarAliases::default(),
            alias_reads: IntMap::default(),
            tasks,
            timer_tasks,
            timers: IntMap::default(),
            timer_seq: 0,
            custom_tasks,
            watches,
            var_watches,
            _keepalive_watch_tx: keepalive_watch_tx,
            _keepalive_var_watch_tx: keepalive_var_watch_tx,
        }
    }
}

impl Default for GXRt {
    fn default() -> Self {
        Self::new()
    }
}

impl GXRt {
    pub fn store_get(&self, var: Var) -> Option<&(TagValue, Stamp)> {
        self.store.get(&var.id())
    }

    pub fn store_value(&self, var: Var) -> Option<Value> {
        crate::branch::stored_value(self.store_get(var))
    }

    pub fn var_aliases(&self) -> &VarAliases {
        &self.aliases
    }

    pub fn var_of(&self, id: BindId) -> Var {
        self.var_aliases().var_of(id)
    }

    pub fn set_var_aliases(&mut self, aliases: VarAliases) {
        let Self { aliases: held, alias_reads, by_ref, late, var_updates, .. } = self;
        if aliases.older_than(held) {
            return;
        }
        held.each_left(&aliases, |inner, outer| {
            var_updates.move_from(&outer, &inner);
            let Some(moved) = alias_reads.remove(&inner) else { return };
            if let Some(readers) = by_ref.get_mut(&outer) {
                for (r, n) in moved.iter() {
                    readers.remove(r, n);
                }
                if readers.is_empty() {
                    by_ref.remove(&outer);
                }
            }
            for (var, _, r) in late.iter_mut() {
                if *var == outer && moved.reads(r) {
                    *var = inner
                }
            }
            let own = by_ref.entry(inner).or_default();
            for (r, n) in moved.iter() {
                own.add(r.clone(), n)
            }
        });
        *held = aliases
    }

    pub fn store_insert(&mut self, var: Var, tv: TagValue) {
        self.store.insert(var.id(), (tv, Stamp::at(self.cycle)));
    }

    pub fn store_remove(&mut self, var: Var) {
        self.store.remove(&var.id());
    }

    pub fn forget_writes(&mut self, id: BindId) {
        match self.aliases.var(id) {
            var if var == id => {
                self.var_updates.forget(&id);
                self.custom_updates.forget(&id);
            }
            var => self.var_updates.forget_from(&var, &id),
        }
    }

    pub fn store_put(&mut self, var: Var, entry: Option<(TagValue, Stamp)>) {
        let id = var.id();
        match entry {
            None => self.store.remove(&id),
            Some(e) => self.store.insert(id, e),
        };
    }

    pub fn cycle(&self) -> u64 {
        self.cycle
    }

    pub fn last_program_cycle(&self) -> u64 {
        self.last_program_cycle
    }

    pub fn set_timer(&mut self, id: BindId, timeout: Duration) {
        self.timer_seq = self.timer_seq.wrapping_add(1);
        let seq = self.timer_seq;
        let h = self.timer_tasks.spawn(
            time::sleep(timeout)
                .map(move |()| (id, (seq, Value::DateTime(Arc::new(Utc::now()))))),
        );
        if let Some((_, old)) = self.timers.insert(id, (seq, h)) {
            old.abort();
        }
    }

    pub fn cancel_timer(&mut self, id: BindId) {
        if let Some((_, h)) = self.timers.remove(&id) {
            h.abort();
        }
    }

    pub(super) fn is_timer_live(&self, id: &BindId, seq: u64) -> bool {
        self.timers.get(id).is_some_and(|(armed, _)| *armed == seq)
    }

    pub(super) fn take_timer(&mut self, id: BindId, seq: u64) -> bool {
        if self.is_timer_live(&id, seq) {
            self.timers.remove(&id);
            true
        } else {
            false
        }
    }

    pub fn ref_var(&mut self, id: BindId, ref_by: Reader) {
        if dbg_vars() {
            eprintln!("REF_VAR {id:?} by {ref_by:?}");
        }
        let var = self.aliases.var(id);
        if var != id {
            self.alias_reads.entry(id).or_default().add(ref_by.clone(), 1)
        }
        self.by_ref.entry(var).or_default().add(ref_by, 1)
    }

    pub fn readers(&self, var: Var, f: &mut dyn FnMut(&Reader)) {
        if let Some(readers) = self.by_ref.get(&var.id()) {
            readers.iter().for_each(|(r, _)| f(r))
        }
    }

    pub(crate) fn readers_with_counts(&self, var: Var, f: &mut dyn FnMut(&Reader, u32)) {
        if let Some(readers) = self.by_ref.get(&var.id()) {
            readers.iter().for_each(|(r, n)| f(r, n))
        }
    }

    pub(crate) fn alias_readers_with_counts(
        &self,
        inner: BindId,
        f: &mut dyn FnMut(&Reader, u32),
    ) {
        if let Some(readers) = self.alias_reads.get(&inner) {
            readers.iter().for_each(|(r, n)| f(r, n))
        }
    }

    pub fn unref_var(&mut self, id: BindId, ref_by: Reader) {
        if dbg_vars() {
            eprintln!("UNREF_VAR {id:?} by {ref_by:?}");
        }
        let var = self.aliases.var(id);
        if var != id
            && let Some(through) = self.alias_reads.get_mut(&id)
        {
            through.remove(&ref_by, 1);
            if through.is_empty() {
                self.alias_reads.remove(&id);
            }
        }
        let id = var;
        let Some(readers) = self.by_ref.get_mut(&id) else {
            debug_assert!(false, "unref_var of an unregistered {id:?} by {ref_by:?}");
            return;
        };
        let removed = readers.remove(&ref_by, 1);
        debug_assert!(
            removed,
            "unref_var of an unregistered {id:?} by {ref_by:?}, registered by {readers:?}"
        );
        if readers.is_empty() {
            self.by_ref.remove(&id);
        }
    }

    pub fn set_var(&mut self, id: BindId, value: Value) {
        if dbg_vars() {
            eprintln!("SET_VAR {id:?} = {value}");
        }
        let var = self.aliases.var(id);
        self.var_updates.push_from(var, id, VarUpdate::Set(value), Via::Write);
    }

    pub fn waiting_writes(&self, id: &BindId) -> usize {
        self.var_updates.waiting(&self.aliases.var(*id))
    }

    pub fn set_level(&mut self, id: BindId, value: Value) {
        if dbg_vars() {
            eprintln!("SET_LEVEL {id:?} = {value}");
        }
        let var = self.aliases.var(id);
        self.var_updates.push_level(var, id, VarUpdate::Set(value), |_| true);
    }

    pub fn patch_var(
        &mut self,
        id: BindId,
        path: Path,
        value: Value,
        w: Option<Arc<Expr>>,
    ) {
        if dbg_vars() {
            eprintln!("PATCH_VAR {id:?} {path:?} = {value}");
        }
        let var = self.aliases.var(id);
        self.var_updates.push_from(var, id, VarUpdate::Patch(path, value, w), Via::Write);
    }

    pub fn patch_level(&mut self, id: BindId, path: Path, value: Value) {
        if dbg_vars() {
            eprintln!("PATCH_LEVEL {id:?} {path:?} = {value}");
        }
        let same =
            |last: &VarUpdate| matches!(last, VarUpdate::Patch(p, ..) if *p == path);
        let update = VarUpdate::Patch(path.clone(), value, None);
        let var = self.aliases.var(id);
        self.var_updates.push_level(var, id, update, same);
    }

    pub fn set_ref_path(&mut self, cell: BindId, to: RefPath) {
        self.ref_paths.insert(cell, to);
    }

    pub fn ref_path(&self, cell: &BindId) -> Option<&RefPath> {
        self.ref_paths.get(cell)
    }

    pub fn clear_ref_path(&mut self, cell: &BindId) {
        self.ref_paths.remove(cell);
    }

    fn notify_inner(&mut self, var: Var, mark: bool) {
        let id = var.id();
        let cycle = self.cycle;
        if dbg_vars() {
            eprintln!("NOTIFY_SET {id:?} -> {:?}", self.by_ref.get(&id));
        }
        if let Some(refed) = self.by_ref.get(&id) {
            for (r, _) in refed.iter() {
                self.updated.entry(r.root).or_default();
                if mark {
                    r.mark(cycle);
                }
                if !self.in_program_cycle
                    && let Some(b) = &r.boundary
                {
                    self.parked_boundaries.push((r.root, b.clone()));
                }
            }
        }
    }

    pub fn notify_set(&mut self, var: Var) {
        self.notify_inner(var, true);
    }

    #[allow(dead_code)]
    pub(crate) fn notify_marked(&mut self, var: Var) {
        self.notify_inner(var, false);
    }

    pub fn late(&mut self, var: Var, tv: TagValue, reader: Reader) {
        self.late.push((var.id(), tv, reader))
    }

    pub fn late_poller(&mut self, root: ExprId, boundary: BoundaryRef) {
        self.late_pollers.push((root, boundary))
    }

    pub fn produced(&mut self, var: Var) {
        if self.running {
            self.produced.push(var.id())
        }
    }

    pub fn spawn<
        F: Future<Output = (BindId, Box<dyn CustomBuiltinType>)> + Send + 'static,
    >(
        &mut self,
        f: F,
    ) {
        self.custom_tasks.spawn(f);
    }

    pub fn spawn_var<F: Future<Output = (BindId, Value)> + Send + 'static>(
        &mut self,
        f: F,
    ) {
        self.tasks.spawn(f);
    }

    pub fn watch(
        &mut self,
        s: mpsc::Receiver<GPooled<Vec<(BindId, Box<dyn CustomBuiltinType>)>>>,
    ) {
        self.watches.push(s)
    }

    pub fn watch_var(&mut self, s: mpsc::Receiver<GPooled<Vec<(BindId, Value)>>>) {
        self.var_watches.push(s)
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn reader() -> Reader {
        Reader { root: ExprId::new(), boundary: None, late: true, read: None }
    }

    fn joined(pairs: &[(BindId, BindId)], read_at: u64) -> VarAliases {
        VarAliases::new(pairs.iter().copied().collect(), read_at)
    }

    fn reads(rt: &GXRt, id: BindId) -> Vec<(Reader, u32)> {
        rt.by_ref
            .get(&id)
            .into_iter()
            .flat_map(Readers::iter)
            .map(|(r, n)| (r.clone(), n))
            .collect()
    }

    #[test]
    fn readers_follow_a_binding_out_of_its_variable() {
        let mut rt = GXRt::new();
        let (inner, outer) = (BindId::new(), BindId::new());
        let (through, direct) = (reader(), reader());
        rt.set_var_aliases(joined(&[(inner, outer)], 1));
        rt.ref_var(inner, through.clone());
        rt.ref_var(inner, through.clone());
        rt.ref_var(outer, direct.clone());
        assert_eq!(reads(&rt, inner), []);
        let var = rt.var_of(outer);
        for r in [&through, &direct] {
            rt.late(var, TagValue::fired(Value::I64(1)), r.clone())
        }
        rt.set_var(inner, Value::I64(2));
        rt.set_var(outer, Value::I64(3));
        // a table read before the runtime's own names nothing anew
        rt.set_var_aliases(joined(&[], 0));
        assert_eq!(rt.var_of(inner), var);
        assert_eq!(rt.waiting_writes(&outer), 2);
        rt.set_var_aliases(joined(&[], 2));
        assert_eq!(rt.var_of(inner).id(), inner);
        assert_eq!((rt.waiting_writes(&outer), rt.waiting_writes(&inner)), (1, 1));
        rt.forget_writes(inner);
        assert_eq!((rt.waiting_writes(&outer), rt.waiting_writes(&inner)), (1, 0));
        assert_eq!(reads(&rt, inner), [(through.clone(), 2)]);
        assert_eq!(reads(&rt, outer), [(direct.clone(), 1)]);
        assert!(rt.alias_reads.is_empty());
        let owed: Vec<_> = rt.late.iter().map(|(id, _, r)| (*id, r.clone())).collect();
        assert_eq!(owed, [(inner, through.clone()), (outer, direct.clone())]);
        rt.unref_var(inner, through.clone());
        rt.unref_var(inner, through);
        rt.unref_var(outer, direct);
        assert!(rt.by_ref.is_empty());
    }

    #[test]
    fn waiting_seq_tracks_barriers_across_levels_and_moves() {
        let mut w = Waiting::<i64>::default();
        let (a, b, alias) = (BindId::new(), BindId::new(), BindId::new());
        assert!(!w.has_at_or_before(0));
        w.push(a, 1, Via::Write);
        w.push(a, 2, Via::Write);
        w.push_level(b, b, 10, |_| true);
        let barrier = w.seq();
        assert!(w.has_at_or_before(barrier));
        // replacing a level keeps its sequence number under the barrier
        w.push_level(b, b, 20, |_| true);
        let mut out = Vec::new();
        w.take(&mut out);
        // second write to `a` is still waiting under `barrier`
        assert!(w.has_at_or_before(barrier));
        // a later write after the barrier does not block it once `a`'s second write lands
        w.push_from(a, alias, 3, Via::Write);
        let later = w.seq();
        assert!(later > barrier);
        w.take(&mut out);
        assert!(!w.has_at_or_before(barrier));
        assert!(w.has_at_or_before(later));
        // moving a write out of an alias keeps its sequence number
        w.move_from(&a, &alias);
        assert!(!w.has_at_or_before(barrier));
        assert!(w.has_at_or_before(later));
        w.take(&mut out);
        assert!(!w.has_at_or_before(later));
    }

    #[test]
    fn notify_set_marks_boundary_and_parks_outside_program_cycle() {
        let mut rt = GXRt::new();
        rt.cycle = 7;
        let id = BindId::new();
        let root = ExprId::new();
        let boundary = BoundaryRef::new(None);
        let reader =
            Reader { root, boundary: Some(boundary.clone()), read: None, late: true };
        rt.ref_var(id, reader);
        assert!(!boundary.marked(7));

        // Outside a program cycle (`in_program_cycle == false`): marks immediately AND parks.
        rt.notify_set(rt.var_of(id));
        assert!(boundary.marked(7));
        assert!(rt.updated.contains_key(&root));
        assert_eq!(rt.parked_boundaries.len(), 1);
        assert_eq!(rt.parked_boundaries[0].0, root);

        // Inside a program cycle (`in_program_cycle == true`): marks without parking.
        rt.parked_boundaries.clear();
        rt.cycle = 8;
        rt.in_program_cycle = true;
        rt.notify_set(rt.var_of(id));
        assert!(boundary.marked(8));
        assert!(rt.parked_boundaries.is_empty());
    }
}
