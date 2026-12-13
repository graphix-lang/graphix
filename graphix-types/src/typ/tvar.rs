use crate::{
    AddrMap, AddrSet, Gc, GcSlice, LambdaId,
    env::{Bind, Env},
    expr::{ModPath, Origin, TypeDefBody},
    gc::{GcRwLock, GcRwLockReadGuard, GcRwLockWriteGuard, Trace},
    image,
    stack::ensure_sufficient,
    typ::{
        Bound, DefaultType, FnArgKind, FnType, Mutability, NodeKey, NodePairs,
        PRINT_FLAGS, PrintFlag, RefKey, TVarsSeen, Type, TypeDefId,
        contains::{cell_admits, find_open_cell},
        node_addr,
        setops::{strictly_identical, union_identical, written_identical},
    },
};
use ahash::{AHashMap, AHashSet};
use anyhow::{Result, bail};
use arcstr::ArcStr;
use bytes::{Buf, BufMut};
use compact_str::{CompactString, format_compact};
use enumflags2::{BitFlags, bitflags};
use netidx_core::pack::{self, Pack, PackError};
use parking_lot::Mutex;
use poolshark::local::LPooled;
use smallvec::SmallVec;
use std::{
    cell::{Cell, RefCell},
    cmp::Ordering,
    collections::hash_map::Entry,
    fmt::{self, Debug},
    hash::Hash,
    mem::{self, ManuallyDrop},
    ops::{ControlFlow, Deref, DerefMut},
    sync::atomic::{self, AtomicU64, AtomicUsize},
};
use triomphe::Arc;

image_id!(TVarId);

#[cfg(test)]
thread_local! {
    pub(crate) static MAY_BE_ERROR_NAMES: std::cell::Cell<usize> =
        const { std::cell::Cell::new(0) };
    pub(super) static SPLIT_STEPS: std::cell::Cell<usize> =
        const { std::cell::Cell::new(0) };
    static ANY_STEPS: std::cell::Cell<usize> = const { std::cell::Cell::new(0) };
    pub(super) static NARROW_STEPS: std::cell::Cell<usize> =
        const { std::cell::Cell::new(0) };
    pub(super) static CHAIN_STEPS: std::cell::Cell<usize> =
        const { std::cell::Cell::new(0) };
    static CYCLE_CELLS: std::cell::Cell<usize> = const { std::cell::Cell::new(0) };
}

/// Advanced by every change to a bound cell that can make it reach a cell
/// it did not (a binding replaced, a constraint or lower bound added, an
/// unbind): only such a change can make a type that reached no open cell
/// reach one, so a cell's [`TCell::ground`] holds while the epoch that
/// proved it stands. A normal form's write-back reaches only its source's
/// cells and leaves it.
static GROUND_EPOCH: AtomicU64 = AtomicU64::new(1);

pub(crate) fn ground_epoch() -> u64 {
    GROUND_EPOCH.load(atomic::Ordering::SeqCst)
}

/// A bound cell is about to change.
fn bound_cell_changes() {
    GROUND_EPOCH.fetch_add(1, atomic::Ordering::SeqCst);
}

/// Advanced by every write of a binding: which cells are open, and what
/// the others are bound to, holds while the epoch it was read in stands.
static BIND_EPOCH: AtomicU64 = AtomicU64::new(1);

pub(crate) fn bind_epoch() -> u64 {
    BIND_EPOCH.load(atomic::Ordering::SeqCst)
}

/// A garbage-collected shared handle to a binding cell: cycles formed by
/// bounds, lower bounds and solver edges are collected automatically.
#[doc(hidden)]
pub type CellRef = Gc<CellLock>;

/// Whether no open cell is reachable from `t` through the bindings,
/// constraints and lower bounds [`would_cycle_inner`] walks: then `t`
/// reaches no open cell's address. A cell proved ground at `epoch` is not
/// walked again; each bound cell walked is pushed to `walked`, and when
/// the answer is true every one of them reaches no open cell either.
fn reaches_no_open_cell(
    t: &Type,
    epoch: u64,
    seen: &mut AddrSet,
    walked: &mut Vec<CellRef>,
) -> bool {
    ensure_sufficient(|| {
        if let Some(node) = node_addr(t)
            && !seen.insert(node)
        {
            return true;
        }
        match t {
            Type::Ref(r) => {
                r.params.iter().all(|p| reaches_no_open_cell(p, epoch, seen, walked))
            }
            Type::TVar(tv) => {
                let cell = tv.cell();
                if !seen.insert(cell.addr()) {
                    return true;
                }
                let (binding, cons, below) = {
                    let c = cell.read();
                    match &c.binding {
                        None => return false,
                        Some(_) if c.ground == epoch => return true,
                        Some(b) => (
                            b.clone(),
                            SmallVec::<[Type; 1]>::from(c.above.all()),
                            c.lower.clone(),
                        ),
                    }
                };
                walked.push(cell);
                reaches_no_open_cell(&binding, epoch, seen, walked)
                    && cons
                        .iter()
                        .chain(below.iter())
                        .all(|c| reaches_no_open_cell(c, epoch, seen, walked))
            }
            t => t
                .try_for_each_child(&mut |c| match reaches_no_open_cell(
                    c, epoch, seen, walked,
                ) {
                    true => ControlFlow::Continue(()),
                    false => ControlFlow::Break(()),
                })
                .is_continue(),
        }
    })
}

/// Mark each of `cells`, if bound, as reaching no open cell at `epoch`,
/// unless the epoch moved since the walk that proved them read it.
fn mark_ground(cells: &mut Vec<CellRef>, epoch: u64) {
    if ground_epoch() != epoch {
        return;
    }
    for cell in cells.drain(..) {
        mark_one_ground(&cell, epoch)
    }
}

fn mark_one_ground(cell: &CellRef, epoch: u64) {
    let mut c = cell.lock.write();
    if c.binding.is_some() && c.ground < epoch {
        c.ground = epoch;
        c.kept = Kept::default();
        c.of_binding = None;
    }
}

/// What [`TVar::ground_judgment`] found of a cell.
enum Ground {
    /// Not proved ground now.
    Unproved,
    /// Ground, and judged: whether the judgment found something. A
    /// [`TVar::ground_verdict`] keeps only what found nothing.
    Kept(bool),
    /// Ground, its binding not judged so.
    Unjudged { cell: CellRef, binding: Type, epoch: u64 },
}

/// Keep judgment `j` of `cell`'s ground binding, made at `epoch`, while
/// that proof stands.
fn keep_judgment(cell: &CellLock, epoch: u64, j: Judgment, found: bool) {
    if ground_epoch() != epoch {
        return;
    }
    let mut c = cell.lock.write();
    if c.ground == epoch {
        match found {
            true => c.kept.found |= j,
            false => c.kept.clear |= j,
        }
    }
}

/// One numbering of cells by what they reach through the edges
/// [`would_cycle_inner`] walks (bindings, conjuncts, lower bounds). While
/// a cell's number stands, every cell it reaches holds a lower number of
/// the same numbering, standing too, and none of them has been written
/// since: a walk passes by such a cell unless the cell it looks for holds
/// a lower number of that numbering. So a chain of open cells is walked
/// once however many of its links ask, and a write to a link leaves the
/// links below it standing. Walks on several threads may number the same
/// cells: [`CycleWalk::number`], [`ReachOrder::take`] and
/// [`Numbering::met`] keep the invariant then.
#[derive(Debug, Default)]
pub(crate) struct ReachOrder(Mutex<Numbers>);

#[derive(Debug, Default)]
struct Numbers {
    next: u64,
    /// How many writes took a number.
    writes: u64,
    /// The numbers that stand no more, ascending and apart: from a
    /// written cell's number to the next number at a write, which every
    /// cell that reached it then lies in. Each range counts the writes
    /// joined in it, fewer in each range than in the one before: a range
    /// joins the one before it, and takes the numbers above it, once it
    /// counts as many, so a number given once falls to few such joins.
    written: SmallVec<[Written; 2]>,
}

#[derive(Debug, Clone, Copy)]
struct Written {
    from: u64,
    to: u64,
    writes: u32,
}

/// A cell's number in a [`ReachOrder`], taken from it by its next write
/// ([`CellLock::write`]).
#[derive(Debug, Clone)]
pub(crate) struct Place {
    by: Arc<ReachOrder>,
    n: u64,
}

impl Numbers {
    fn stands(&self, n: u64) -> bool {
        !self.written.iter().rev().take_while(|w| n < w.to).any(|w| w.from <= n)
    }
}

impl Place {
    /// Whether a cell that held `was` holds it still.
    fn same(was: Option<&Self>, now: Option<&Self>) -> bool {
        match (was, now) {
            (None, None) => true,
            (Some(w), Some(n)) => Arc::ptr_eq(&w.by, &n.by) && w.n == n.n,
            (None, Some(_)) | (Some(_), None) => false,
        }
    }
}

impl ReachOrder {
    /// The fewest cells a walk that met no numbering numbers.
    const MIN_NUMBERED: usize = 32;

    /// The first of `len` fresh numbers, each above every number given;
    /// none once a write took a number since `met` writes had
    /// ([`Self::standing`]): a cell the walk found standing may not be.
    fn take(&self, len: u64, met: Option<u64>) -> Option<u64> {
        let mut numbers = self.0.lock();
        if met.is_some_and(|writes| writes != numbers.writes) {
            return None;
        }
        let first = numbers.next;
        numbers.next += len;
        Some(first)
    }

    /// The cell numbered `n` was written.
    fn wrote(&self, n: u64) {
        let mut numbers = self.0.lock();
        let Numbers { next, writes, written } = &mut *numbers;
        *writes += 1;
        while written.last().is_some_and(|w| w.from >= n) {
            written.pop();
        }
        match written.last_mut() {
            Some(w) if w.to >= n => {
                w.to = *next;
                w.writes += 1
            }
            _ => written.push(Written { from: n, to: *next, writes: 1 }),
        }
        while let [.., before, last] = &mut written[..]
            && before.writes <= last.writes
        {
            before.to = *next;
            before.writes += last.writes;
            written.pop();
        }
    }

    /// How many writes have taken a number, where `n` stands.
    fn standing(&self, n: u64) -> Option<u64> {
        let numbers = self.0.lock();
        numbers.stands(n).then_some(numbers.writes)
    }
}

pub(super) fn would_cycle_inner(cell: &CellLock, t: &Type) -> bool {
    let mut walk = CycleWalk::new(cell, false);
    let found = walk.go(t, Toward::Any, false).is_break();
    if !found {
        walk.number()
    }
    found
}

/// Whether every cell `t` holds, read through its structure but not into
/// a cell, is bound and proved ground at `epoch`; a node in `seen` was
/// read already.
fn parts_ground(t: &Type, epoch: u64, seen: &mut AddrSet) -> bool {
    if let Some(node) = node_addr(t)
        && !seen.insert(node)
    {
        return true;
    }
    ensure_sufficient(|| match t {
        Type::TVar(tv) => {
            let c = tv.cell();
            let c = c.read();
            c.binding.is_some() && c.ground == epoch
        }
        Type::Ref(r) => r.params.iter().all(|p| parts_ground(p, epoch, seen)),
        t => t
            .try_for_each_child(&mut |c| match parts_ground(c, epoch, seen) {
                true => ControlFlow::Continue(()),
                false => ControlFlow::Break(()),
            })
            .is_continue(),
    })
}

/// Prove the bound cell `v` ground where every cell its binding,
/// constraints and lower bounds hold is: a chain of cells bound from
/// the bottom up is proved one link at a time, never walked again.
pub(crate) fn prove_ground_by_parts(v: &TVar) {
    let epoch = ground_epoch();
    let cell = v.cell();
    let (binding, cons, below) = {
        let c = cell.read();
        match &c.binding {
            None => return,
            Some(_) if c.ground == epoch => return,
            Some(b) => {
                (b.clone(), SmallVec::<[Type; 1]>::from(c.above.all()), c.lower.clone())
            }
        }
    };
    let mut seen = LPooled::take();
    let ground = parts_ground(&binding, epoch, &mut seen)
        && cons.iter().chain(below.iter()).all(|t| parts_ground(t, epoch, &mut seen));
    if ground && ground_epoch() == epoch {
        mark_one_ground(&cell, epoch)
    }
}

/// [`would_cycle_inner`] toward the open cell `cell`: false at once
/// for a type that reaches no open cell, which its bound cells remember,
/// so a chain of bound cells is walked once however many cells ask.
pub(super) fn would_cycle_open(cell: &CellLock, t: &Type) -> bool {
    let epoch = ground_epoch();
    let mut walked: LPooled<Vec<CellRef>> = LPooled::take();
    if reaches_no_open_cell(t, epoch, &mut LPooled::take(), &mut walked) {
        mark_ground(&mut walked, epoch);
        return false;
    }
    would_cycle_inner(cell, t)
}

/// How a type reaches a cell ([`cycle_toward`]).
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
pub(super) enum Cycle {
    /// Through cells and unions alone: the cells are one type.
    Bare,
    /// Through a constructor's part (an element, a field, a payload, an
    /// argument, a referent, a parameter its typedef holds under one): no
    /// finite type holds itself there.
    Constructor,
}

/// The edges a walk takes from a cell, by the relation it checks. A
/// bind or a merge makes the cells one type, so it takes every edge. A
/// lower bound `t0 ⊇ t1` closes a cycle only down from `t1` (its binding
/// and lower bounds) or up from `t0` (its binding and conjuncts): a
/// contravariant part turns the walk round, and a part of unknown or no
/// variance (invariant, a typedef's parameter) takes every edge.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(super) enum Toward {
    Any,
    Below,
    Above,
}

impl Toward {
    fn flip(self) -> Self {
        match self {
            Self::Any => Self::Any,
            Self::Below => Self::Above,
            Self::Above => Self::Below,
        }
    }

    /// The edges a walk this way takes from `cell`.
    fn edges(self, cell: &TCell) -> SmallVec<[Type; 4]> {
        let (up, down) = match self {
            Self::Any => (true, true),
            Self::Above => (true, false),
            Self::Below => (false, true),
        };
        let mut edges: SmallVec<[Type; 4]> = cell.binding.iter().cloned().collect();
        if up {
            edges.extend(cell.above.all().iter().cloned());
        }
        if down {
            edges.extend(cell.lower.iter().cloned());
        }
        edges
    }
}

/// What [`Type::open_over_any`] has done: the node pairs it walked whole
/// since it last bound a cell, and the cells it bound. `inside`: every
/// cell open inside a part that is `Any` is bound too
/// ([`Type::close_over_any`]); with `abstracts`, only the parameters of
/// the abstract types there ([`Type::widen_abstracts_over_any`]); with
/// `fns`, a part holding a function type there is refused.
#[derive(Default)]
struct AnyWalk {
    walked: NodePairs,
    binds: usize,
    inside: bool,
    abstracts: bool,
    fns: bool,
}

/// A cell a select arm's test holds inside an `Any` part, open once the
/// arm is checked, that cannot be `Any` ([`Type::close_over_any`]).
#[derive(Debug)]
pub struct OpenOverAny(pub TVar);

impl fmt::Display for OpenOverAny {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "the type '{} is not decided over Any", ShortName(&self.0.name))
    }
}

impl std::error::Error for OpenOverAny {}

/// How `t` reaches the cell at `addr` by the edges `toward` takes, a
/// constructor path over a bare one.
pub(super) fn cycle_toward(cell: &CellLock, t: &Type, toward: Toward) -> Option<Cycle> {
    if !would_cycle_inner(cell, t) {
        return None;
    }
    let mut walk = CycleWalk::new(cell, true);
    match walk.go(t, toward, false) {
        ControlFlow::Break(()) => Some(Cycle::Constructor),
        ControlFlow::Continue(()) => walk.bare.then_some(Cycle::Bare),
    }
}

enum Visits<'a> {
    /// Each node and cell once, by its place on the walk's path, numbering
    /// the cells the walk leaves.
    Once(LPooled<AddrMap<u32>>, Numbering<'a>),
    /// Each node and cell once per direction and per being under a
    /// constructor: a visit in one state may reach the cell only in
    /// another.
    PerState(LPooled<AHashSet<(usize, u8)>>),
}

/// What a walk that ends without finding its cell numbers ([`ReachOrder`]).
struct Numbering<'a> {
    /// The cell the walk looks for, and the number it held when the walk
    /// began.
    target: Option<(&'a CellLock, Option<Place>)>,
    /// The nodes and cells the walk is inside, outermost first.
    path: SmallVec<[usize; 16]>,
    /// Each cell walked whose number did not stand, after every cell it
    /// reaches, with the number the walk read there.
    walked: SmallVec<[(CellRef, Option<Place>); 8]>,
    /// The numbering of the standing cells the walk met, and how many
    /// writes had taken a number of it at the first.
    met: Option<(Arc<ReachOrder>, u64)>,
    /// Whether the cells walked take numbers above those met: false once
    /// the walk meets a node or cell on its own path, or cells standing
    /// in two numberings.
    ordered: bool,
}

impl<'a> Numbering<'a> {
    fn toward(target: Option<&'a CellLock>) -> Self {
        Self {
            target: target.map(|cell| (cell, cell.read().place())),
            path: SmallVec::new(),
            walked: SmallVec::new(),
            met: None,
            ordered: true,
        }
    }

    /// The walk met a cell whose number `place` stands, at `writes` of
    /// its numbering; whether it may reach the target: the target holds a
    /// lower number of that numbering, or another thread's walk numbered
    /// it since this walk began.
    fn met(&mut self, place: &Place, writes: u64) -> bool {
        match &self.met {
            None => self.met = Some((place.by.clone(), writes)),
            Some((by, _)) if Arc::ptr_eq(by, &place.by) => (),
            Some(_) => self.ordered = false,
        }
        let Some((cell, was)) = &self.target else { return false };
        let below = |t: &Place| Arc::ptr_eq(&t.by, &place.by) && t.n < place.n;
        was.as_ref().is_some_and(below)
            || !Place::same(was.as_ref(), cell.read().place.as_deref())
    }
}

/// A walk from a type to a cell through bindings, conjuncts and lower
/// bounds. Untracked, it breaks at the first path and passes by a cell
/// whose number says it reaches no such path; tracking, it breaks at the
/// first path under a constructor, and it records a bare one.
struct CycleWalk<'a> {
    addr: usize,
    visits: Visits<'a>,
    bare: bool,
}

impl<'a> CycleWalk<'a> {
    fn new(cell: &'a CellLock, track: bool) -> Self {
        let visits = match track {
            false => Visits::Once(LPooled::take(), Numbering::toward(Some(cell))),
            true => Visits::PerState(LPooled::take()),
        };
        Self { addr: cell.addr(), visits, bare: false }
    }

    fn tracking(&self) -> bool {
        matches!(self.visits, Visits::PerState(_))
    }

    fn visit(&mut self, key: usize, toward: Toward, under: bool) -> bool {
        match &mut self.visits {
            Visits::Once(seen, numbering) => match seen.entry(key) {
                Entry::Vacant(e) => {
                    e.insert(numbering.path.len() as u32);
                    numbering.path.push(key);
                    true
                }
                Entry::Occupied(e) => {
                    if numbering.path.get(*e.get() as usize) == Some(&key) {
                        numbering.ordered = false
                    }
                    false
                }
            },
            Visits::PerState(seen) => seen.insert((key, toward as u8 * 2 + under as u8)),
        }
    }

    /// The walk leaves the node or cell it last visited.
    fn leave(&mut self) {
        if let Visits::Once(_, numbering) = &mut self.visits {
            numbering.path.pop();
        }
    }

    fn go(&mut self, t: &Type, toward: Toward, under: bool) -> ControlFlow<()> {
        ensure_sufficient(|| {
            let node = node_addr(t);
            if let Some(node) = node
                && !self.visit(node, toward, under)
            {
                return ControlFlow::Continue(());
            }
            self.parts(t, toward, under)?;
            if node.is_some() {
                self.leave()
            }
            ControlFlow::Continue(())
        })
    }

    fn parts(&mut self, t: &Type, toward: Toward, under: bool) -> ControlFlow<()> {
        // tracking, a constructor's parts are under it
        let parts_under = self.tracking();
        match t {
            Type::Set(ms) => ms.iter().try_for_each(|m| self.go(m, toward, under)),
            // a typedef body's free tvars are its params, so the params
            // reach every cell its expansion does
            Type::Ref(r) => {
                let def = parts_under.then(|| r.resolved()).flatten();
                r.params.iter().enumerate().try_for_each(|(i, p)| {
                    let guarded =
                        under || def.as_ref().is_some_and(|d| d.param_guarded(i));
                    self.go(p, Toward::Any, guarded)
                })
            }
            Type::TVar(tv) => self.cell(tv, toward, under),
            // XCR gemini for gemini: [bug/high] `CycleWalk::parts` walks each `Type::Fn`
            // argument's `a.typ` contravariantly (`toward.flip()`) while omitting
            // `a.kind.own_default()` (`DefaultType::Of`, covariant like `rtype`) and
            // failing to walk `a.typ` invariantly (`Toward::Any`) when `a.kind` carries
            // `DefaultType::Param`. As a result, `TVar::check_finite_conjunct`,
            // `would_cycle_open`, and `would_cycle` miss occurs-check cycles through
            // labeled defaults, admitting self-cyclic and multi-hop cyclic declared
            // cell bounds (such as `'c: fn(?#x: Any = 'c) -> i64`) that violate the
            // finite-type invariant, break non-image `Pack::encode` on `TVar`
            // (`PackError::InvalidFormat`), and compound the `Type::take_row_inner`
            // cyclic-default crash. Walk `a.kind.own_default()` with `toward` and walk
            // `a.typ` with `Toward::Any` when `a.kind` is `FnArgKind::Labeled` with
            // `DefaultType::Param`. probe:
            // design/review-2026-12-12/repro/t-tvar-a-cyclewalk-default-type.gx
            // (t-tvar-a-04)
            // 2026-12-13 gemini: Included DefaultType::Of and invariant
            // DefaultType::Param in CycleWalk::parts; pinned in
            // lang::cr_types::cyclewalk_refuses_cyclic_default_type_bound
            Type::Fn(ft) => {
                for a in ft.args.iter() {
                    let p_toward = match a.kind {
                        FnArgKind::Labeled {
                            default: Some(DefaultType::Param), ..
                        } => Toward::Any,
                        _ => toward.flip(),
                    };
                    self.go(&a.typ, p_toward, parts_under)?;
                    if let Some(d) = a.kind.own_default() {
                        self.go(d, toward, parts_under)?;
                    }
                }
                if let Some(v) = &ft.vargs {
                    self.go(v, toward.flip(), parts_under)?;
                }
                self.go(&ft.rtype, toward, parts_under)?;
                self.go(&ft.throws, toward, parts_under)
            }
            Type::Abstract { .. } | Type::App(..) | Type::ByRef(Mutability::Mut, _) => {
                t.try_for_each_child(&mut |c| self.go(c, Toward::Any, parts_under))
            }
            t => t.try_for_each_child(&mut |c| self.go(c, toward, parts_under)),
        }
    }

    fn cell(&mut self, tv: &TVar, toward: Toward, under: bool) -> ControlFlow<()> {
        let cell = tv.cell();
        let cell_addr = cell.addr();
        if cell_addr == self.addr {
            if under || !self.tracking() {
                return ControlFlow::Break(());
            }
            self.bare = true;
            return ControlFlow::Continue(());
        }
        if !self.visit(cell_addr, toward, under) {
            return ControlFlow::Continue(());
        }
        #[cfg(test)]
        CYCLE_CELLS.with(|n| n.set(n.get() + 1));
        let (edges, place) = {
            let c = cell.read();
            (toward.edges(&c), c.place())
        };
        // whether the cell's number stands, and it may then reach the target
        let stands = match (&mut self.visits, &place) {
            (Visits::Once(_, numbering), Some(place)) => {
                place.by.standing(place.n).map(|writes| numbering.met(place, writes))
            }
            _ => None,
        };
        if stands != Some(false) {
            edges.iter().try_for_each(|c| self.go(c, toward, under))?;
        }
        self.leave();
        if stands.is_none()
            && let Visits::Once(_, numbering) = &mut self.visits
        {
            numbering.walked.push((cell, place))
        }
        ControlFlow::Continue(())
    }

    /// Number the cells of a walk that reached its end: above the
    /// numbering it met, or anew where it met none and walked enough
    /// cells to be worth one. The thread wrote no cell since it read
    /// them, and no other thread writes a cell this one reads
    /// ([`cell_writes`]), but one may number it: a cell takes its number,
    /// the cells it reaches first, only while it holds the place the walk
    /// read there.
    fn number(&mut self) {
        let Visits::Once(_, numbering) = &mut self.visits else { return };
        if !numbering.ordered || numbering.walked.is_empty() {
            return;
        }
        let (by, met) = match numbering.met.take() {
            Some((by, writes)) => (by, Some(writes)),
            None if numbering.walked.len() >= ReachOrder::MIN_NUMBERED => {
                (Arc::new(ReachOrder::default()), None)
            }
            None => return,
        };
        let Some(mut n) = by.take(numbering.walked.len() as u64, met) else { return };
        for (cell, was) in numbering.walked.drain(..) {
            let mut cell = cell.lock.write();
            if !Place::same(was.as_ref(), cell.place.as_deref()) {
                return;
            }
            let place = Place { by: by.clone(), n };
            match &mut cell.place {
                Some(held) => **held = place,
                None => cell.place = Some(Box::new(place)),
            }
            n += 1;
        }
    }
}

/// Where a cell belongs (`design/tvar_constraints.md`,
/// Generalization).
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
#[doc(hidden)]
pub enum Level {
    /// The top level: shared by every use.
    Top,
    /// Owned by the definition `owner`, at its nesting depth (1 and up).
    Def { depth: u32, owner: LambdaId },
    /// A scheme's variable no definition owns; deepest of all.
    Generic,
    /// A variable a body's written type owns: generic until a cell of a
    /// definition or the top level merges into it, which claims it there.
    Written,
}

impl Level {
    #[doc(hidden)]
    pub const GENERIC: Self = Self::Generic;
    #[doc(hidden)]
    pub const TOP: Self = Self::Top;

    /// The nesting depth, deepest for [`Self::Generic`]: a cell claimed
    /// for a shallower level moves up.
    #[doc(hidden)]
    pub fn depth(&self) -> u32 {
        match self {
            Self::Top => 0,
            Self::Def { depth, .. } => *depth,
            Self::Generic | Self::Written => u32::MAX,
        }
    }

    /// Does no definition own the cell yet: a scheme's or a written one.
    #[doc(hidden)]
    pub fn is_generic(&self) -> bool {
        matches!(self, Self::Generic | Self::Written)
    }

    /// The level of the definition `id` compiled now: one below the
    /// enclosing definition's.
    #[doc(hidden)]
    pub fn definition(id: LambdaId) -> Self {
        let depth = match current_level() {
            l if l.is_generic() => 1,
            l => l.depth() + 1,
        };
        Self::Def { depth, owner: id }
    }
}

impl Pack for Level {
    fn encoded_len(&self) -> usize {
        1 + match self {
            Self::Def { depth, owner } => depth.encoded_len() + owner.encoded_len(),
            Self::Top | Self::Generic | Self::Written => 0,
        }
    }

    fn encode(&self, buf: &mut impl BufMut) -> Result<(), PackError> {
        match self {
            Self::Top => Ok(buf.put_u8(0)),
            Self::Def { depth, owner } => {
                buf.put_u8(1);
                depth.encode(buf)?;
                owner.encode(buf)
            }
            Self::Generic => Ok(buf.put_u8(2)),
            Self::Written => Ok(buf.put_u8(3)),
        }
    }

    fn decode(buf: &mut impl Buf) -> Result<Self, PackError> {
        if !buf.has_remaining() {
            return Err(PackError::BufferShort);
        }
        match buf.get_u8() {
            0 => Ok(Self::Top),
            1 => Ok(Self::Def { depth: u32::decode(buf)?, owner: Pack::decode(buf)? }),
            2 => Ok(Self::Generic),
            3 => Ok(Self::Written),
            _ => Err(PackError::UnknownTag),
        }
    }
}

thread_local! {
    static LEVEL: std::cell::Cell<Level> = const { std::cell::Cell::new(Level::GENERIC) };
    static TASK: std::cell::Cell<TaskId> = const { std::cell::Cell::new(TaskId::OUTSIDE) };
    /// The compile task whose foreign writes this thread records
    /// ([`OwnWrites`]).
    static OWN_WRITES: RefCell<Option<Record>> = const { RefCell::new(None) };
    static CELL_WRITES: std::cell::Cell<u64> = const { std::cell::Cell::new(0) };
}

/// How many writes this thread has made to cells and to vars' links: a
/// verdict this thread read from cells stands while the count does (a
/// compile task on another thread writes only cells it owns).
#[inline]
pub(super) fn cell_writes() -> u64 {
    CELL_WRITES.with(|n| n.get())
}

#[inline]
fn count_write() -> u64 {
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
fn next_cell_id() -> usize {
    CELL_IDS.fetch_add(8, atomic::Ordering::Relaxed)
}

/// A cell's lock: each write counts toward [`cell_writes`] and takes the
/// cell's [`Place`], whatever it changes.
#[derive(Debug, Trace)]
#[trace(cyclic)]
pub struct CellLock {
    id: usize,
    lock: GcRwLock<TCell>,
}

impl Default for CellLock {
    fn default() -> Self {
        Self::new(TCell::default())
    }
}

pub(crate) struct CellWriteGuard<'a> {
    id: usize,
    guard: GcRwLockWriteGuard<'a, TCell>,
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
        Self { id: next_cell_id(), lock: GcRwLock::new(cell) }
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
        CellWriteGuard { id: self.id, guard: cell }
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
pub(super) fn earlier_task(cell: &TCell) -> bool {
    cell.task < TASK.get()
}

/// A change to `cell` by the running compile task. A task changes only
/// cells it or a later task created: what an earlier one created (the
/// enclosing body's, a sibling's) the check settled, and a concurrent
/// sibling may be reading it.
pub(super) fn written(cell: &CellWriteGuard<'_>) {
    written_of(cell.task, "cell", Some(cell.id))
}

/// A rigid gate opened or closed on `cell` by the running task, reported
/// as [`written`] is, except by a top-level input's own check: inputs run
/// one at a time, so its hold of an earlier input's cell for one
/// comparison is seen by no other task.
fn gated(cell: &CellWriteGuard<'_>) {
    if !in_input() {
        written(cell)
    }
}

/// A decision about a type (a binding, a conjunct, a merge, a mark) by
/// the running compile task, reported as [`written`] is. Under
/// [`OwnWrites`] a decision about what an earlier task created is
/// recorded and not made: every module of a run that would make it is
/// refused, whatever order they ran in, and none sees another's.
pub(super) fn decided(cell: &CellWriteGuard<'_>) -> bool {
    decided_of(cell.task, "cell", Some(cell.id), || None)
}

/// Whether `u` is a union that holds `t` as one of its members.
fn union_member(u: &Type, t: &Type) -> bool {
    matches!(u, Type::Set(s) if s.iter().any(|m| union_identical(m, t)))
}

/// [`decided`], where the decision would make the cell `would`.
pub(super) fn decided_as(cell: &CellWriteGuard<'_>, would: &Type) -> bool {
    decided_of(cell.task, "cell", Some(cell.id), || Some(would.clone()))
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
pub(super) fn in_input() -> bool {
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
pub(super) struct ChainEnds(Option<LPooled<AHashMap<usize, Option<usize>>>>);

impl ChainEnds {
    pub(super) const SHORT: usize = 8;

    /// The address of `tv.open_cell()`.
    fn open_cell(&mut self, tv: &TVar) -> Option<usize> {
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
            let next = match &at.cell().read().binding {
                None => break Some(addr),
                Some(Type::TVar(next)) => next.clone(),
                Some(_) => break None,
            };
            at = next;
        };
        if walked > Self::SHORT {
            let memo = self.0.get_or_insert_with(LPooled::take);
            let mut at = tv.clone();
            for _ in 0..walked {
                memo.insert(at.cell_addr(), end);
                let next = match &at.cell().read().binding {
                    Some(Type::TVar(next)) => next.clone(),
                    _ => break,
                };
                at = next;
            }
        }
        end
    }
}

/// Where each chain of forwarding links longer than [`ChainEnds::SHORT`]
/// ends, by the address of its first cell, which it keeps alive, for walks
/// one owner makes while this thread writes no cell: forgotten at the next.
#[derive(Default)]
pub struct StandingEnds {
    at: u64,
    ends: Option<LPooled<AHashMap<usize, (CellRef, Option<usize>)>>>,
}

impl StandingEnds {
    /// The address of `tv.open_cell()`.
    pub(super) fn open_cell(&mut self, tv: &TVar) -> Option<usize> {
        let writes = cell_writes();
        if self.at != writes {
            if let Some(ends) = &mut self.ends {
                ends.clear()
            }
            self.at = writes;
        }
        let start = tv.cell();
        let addr = start.addr();
        if let Some((_, end)) = self.ends.as_ref().and_then(|e| e.get(&addr)) {
            return *end;
        }
        let mut walked = 0;
        let mut cell = start.clone();
        let end = loop {
            walked += 1;
            #[cfg(test)]
            CHAIN_STEPS.with(|n| n.set(n.get() + 1));
            let next = match &cell.read().binding {
                None => break Some(cell.addr()),
                Some(Type::TVar(next)) => next.cell(),
                Some(_) => break None,
            };
            cell = next;
        };
        if walked > ChainEnds::SHORT {
            self.ends.get_or_insert_with(LPooled::take).insert(addr, (start, end));
        }
        end
    }
}

/// A copy's walk state beside its images: where forwarding chains end.
pub(super) trait Forwards {
    fn ends(&mut self) -> &mut ChainEnds;

    /// The composites a copy's bindings have lowered ([`lower_in`]).
    fn lowered(&mut self) -> &mut Lowered;

    /// Enter (`true`) or leave the copy of a cell's binding, the one part
    /// of a copy whose composites many cells' bindings share.
    fn in_binding(&mut self, _entered: bool) {}
}

/// The composites of a type already lowered ([`lower_in`]), each with the
/// depth it was lowered to.
pub(super) type Lowered = LPooled<AHashSet<(usize, u32)>>;

/// What a walk rebuilds once, by address: each shared composite and each
/// bound cell's binding (a cell's address is another allocation, so the
/// two share the map); and the chain ends of its forwarding cells.
#[derive(Default)]
pub(super) struct CopyMemo {
    built: LPooled<AHashMap<usize, Option<Type>>>,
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
fn once(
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
pub(super) fn lower(t: &Type, level: Level) {
    lower_in(t, level, &mut LPooled::take())
}

/// [`lower`], skipping the composites `seen` holds lowered to `level`'s
/// depth already: a walk that made them, and cells under them since, stand
/// lowered.
fn lower_in(t: &Type, level: Level, seen: &mut Lowered) {
    fn go(t: &Type, level: Level, seen: &mut Lowered) {
        ensure_sufficient(|| match t {
            Type::TVar(tv) if tv.level() != Level::Generic => tv.claim(level),
            Type::TVar(_) => (),
            t if node_addr(t).is_some_and(|n| !seen.insert((n, level.depth()))) => (),
            t => t.for_each_child(&mut |c| go(c, level, seen)),
        })
    }
    if !level.is_generic() {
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

/// The shared binding cell: aliased `TVar`s hold one `Gc` of this.
/// `constraints` is a conjunction — everything the cell is ever bound
/// to must be contained by every member (empty = unconstrained); each
/// bind site checks it where an `Env` exists.
#[derive(Debug, Trace)]
pub struct TCell {
    /// Written through [`Self::set_binding`] while a walk may watch.
    pub(crate) binding: Option<Type>,
    /// Everything the cell's binding must fit ([`Above`]).
    pub(crate) above: Above,
    /// What the cell is bounded by from below: everything it is ever
    /// bound to must contain every member, and a cell still open when it
    /// settles binds to their union ([`TVar::add_lower`]).
    pub(crate) lower: SmallVec<[Type; 1]>,
    /// What the checks learned of the cell ([`CellFact`]): every copy, merge
    /// and image carries the whole set.
    #[trace(ignore)]
    pub(crate) facts: BitFlags<CellFact>,
    /// Nonzero while a declared (named) lambda tvar is inside its def's
    /// body check: a rigid unbound cell never binds, so the body must
    /// be well-typed for arbitrary 'a.
    pub(crate) rigid_gates: u32,
    /// Where the cell belongs ([`Level`]); everything it reaches is at
    /// its depth or shallower.
    #[trace(ignore)]
    pub(crate) level: Level,
    /// The compile task that created the cell ([`written`]).
    #[trace(ignore)]
    pub(crate) task: TaskId,
    /// The latest [`GROUND_EPOCH`] at which the cell, bound, was proved to
    /// reach no open cell; 0, never.
    pub(crate) ground: u64,
    /// The judgments of the ground binding the cell keeps while the proof
    /// at `ground` stands.
    #[trace(ignore)]
    pub(crate) kept: Kept,
    /// What is kept of the binding until it is written ([`OfBinding`]).
    pub(crate) of_binding: Option<Box<OfBinding>>,
    /// The cell's number by what it reaches, until its next write: boxed,
    /// so a cell no walk numbers pays one word for it.
    #[trace(ignore)]
    pub(crate) place: Option<Box<Place>>,
    /// The [`cell_writes`] count of the thread that last wrote the cell.
    pub(crate) written: u64,
    /// What the bounds solver keeps of the cell beside its bounds
    /// ([`super::bounds::Known`]), once it has something to keep.
    pub(crate) solving: Option<Box<super::bounds::Known>>,
}

/// What a bound cell keeps of its binding until the binding is written.
#[derive(Debug, Trace)]
pub(crate) enum OfBinding {
    /// Its resolved form ([`TVar::ground_resolved`]), while the proof at
    /// [`TCell::ground`] stands.
    Resolved(Type),
    /// The open cells it reaches, for a cell not proved ground.
    OpenBelow(OpenBelow),
}

/// The open cells a bound cell's binding reaches, each once in the order
/// a walk meets them, found at a [`GROUND_EPOCH`]: they hold while that
/// epoch stands and each is still open, as only a change to a bound cell
/// or the binding of an open one changes what a binding reaches.
#[derive(Debug, Trace)]
pub(crate) struct OpenBelow {
    epoch: u64,
    cells: SmallVec<[TVar; 4]>,
}

// Every node-walked activation holds a cell.
#[cfg(target_pointer_width = "64")]
const _: () = assert!(size_of::<TCell>() <= 216);

/// A judgment of a ground cell's binding the cell keeps
/// ([`TVar::ground_verdict`], [`TVar::ground_holds`]).
#[doc(hidden)]
#[bitflags]
#[repr(u8)]
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Judgment {
    /// Whether a comparison of a value of it is ambiguous.
    Compared,
    /// Whether an ordering of a value of it is ambiguous.
    Ordered,
    /// [`Type::holds_fn`].
    HoldsFn,
    /// [`Type::holds_unknown`].
    HoldsUnknown,
    /// [`Type::holds_abstract`].
    HoldsAbstract,
    /// Whether a function or a type reference stands in it.
    MayHoldFn,
}

/// What a ground cell keeps of the judgments of its binding: those that
/// found nothing and those that found something.
#[derive(Debug, Default, Clone, Copy)]
pub(crate) struct Kept {
    clear: BitFlags<Judgment>,
    found: BitFlags<Judgment>,
}

/// A fact about a cell, beside its binding and constraints.
#[bitflags]
#[repr(u8)]
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum CellFact {
    /// A ⊥ was produced into the cell while it was unbound. Every other
    /// production binds a cell or bounds it from below, so one still open
    /// once its writers are checked, with no lower bound but ⊥, had only ⊥
    /// produced into it (`TVar::settle`).
    BottomFed,
    /// The cell is bound to ⊥ because something required it (`⊥ ⊇ 'x`:
    /// a `_` annotation, a `-> _` return): a fact the gate keeps, where a
    /// ⊥ nothing required is vacuous and reopens.
    BottomRequired,
    /// The end of the input that made the cell settled it
    /// ([`settle_input`](super::settle::settle_input)): what it holds is
    /// decided, so a ⊥ it holds is required of whatever a later input sends
    /// into it, and a dynamic load reopens nothing of it.
    Settled,
    /// The cell was fixed to a non-bottom type solely from its upper bounds
    /// with nothing flowing into it (`bounds::fix_cell`).
    Demanded,
    /// The cell was closed over by its definition's generalization (`TVar::generalize`):
    /// later written-type application checks must verify rather than mutate its bounds.
    Closed,
}

impl Default for TCell {
    fn default() -> Self {
        TCell {
            binding: None,
            above: Above::default(),
            lower: SmallVec::new(),
            facts: BitFlags::empty(),
            rigid_gates: 0,
            level: current_level(),
            task: TASK.get(),
            ground: 0,
            kept: Kept::default(),
            of_binding: None,
            place: None,
            written: 0,
            solving: None,
        }
    }
}

thread_local! {
    static LOCAL_RIGID_COUNT: Cell<usize> = const { Cell::new(0) };
    static LOCAL_RIGID: RefCell<SmallVec<[usize; 8]>> =
        const { RefCell::new(SmallVec::new_const()) };
}

enum RigidKind {
    Cell(CellRef),
    Local(usize),
}

/// An open rigid gate, holding the cell it counted on (or a thread-local
/// skolem cell address for read-only walks across earlier-task cells);
/// dropping it closes the gate.
pub struct RigidGate {
    kind: RigidKind,
}

impl Drop for RigidGate {
    fn drop(&mut self) {
        match &self.kind {
            RigidKind::Cell(cell) => {
                let mut cell = cell.write();
                gated(&cell);
                cell.rigid_gates = cell.rigid_gates.saturating_sub(1);
            }
            RigidKind::Local(addr) => {
                LOCAL_RIGID.with_borrow_mut(|v| {
                    if let Some(i) = v.iter().rposition(|a| *a == *addr) {
                        v.swap_remove(i);
                    }
                });
                LOCAL_RIGID_COUNT.set(LOCAL_RIGID_COUNT.get().saturating_sub(1));
            }
        }
    }
}

/// Which unbound rigid variables predicate helpers enforce bounds on.
#[derive(Clone, Copy, PartialEq, Eq)]
pub(crate) enum RigidCheck {
    None,
    Skolems,
    All,
}

impl RigidCheck {
    pub(crate) fn is_fixed(self, tv: &TVar) -> bool {
        match self {
            Self::None => false,
            Self::Skolems => tv.is_local_rigid(),
            Self::All => tv.is_rigid(),
        }
    }
}

/// `incoming` minus what `existing` (or an earlier incoming conjunct)
/// already holds, by strict identity: two conjuncts over distinct open
/// cells are different facts.
fn new_conjuncts(
    existing: &[Type],
    incoming: impl IntoIterator<Item = Type>,
) -> LPooled<Vec<Type>> {
    let mut out: LPooled<Vec<Type>> = LPooled::take();
    for c in incoming {
        if !existing.iter().chain(out.iter()).any(|e| strictly_identical(e, &c)) {
            out.push(c)
        }
    }
    out
}

impl TCell {
    fn bound(typ: Type) -> Self {
        TCell { binding: Some(typ), ..TCell::default() }
    }

    /// Bind the cell, or clear its binding with `None`.
    pub(crate) fn set_binding(&mut self, binding: Option<Type>) {
        BIND_EPOCH.fetch_add(1, atomic::Ordering::SeqCst);
        if binding.is_none() {
            self.facts.remove(CellFact::Demanded);
        }
        self.binding = binding;
        self.of_binding = None
    }

    fn place(&self) -> Option<Place> {
        self.place.as_deref().cloned()
    }
}

/// The note a refusal over `types` ends with where they reach a cell an
/// input's end settled to ⊥: the binding a later input can name that
/// holds the cell, made first, to declare.
pub fn settled_note(env: &Env, types: &[&Type]) -> Option<CompactString> {
    let mut cells: LPooled<AHashMap<usize, TVar>> = LPooled::take();
    for t in types {
        t.reached_cells(&mut cells);
    }
    let settled: SmallVec<[usize; 4]> = cells
        .values()
        .filter(|tv| tv.settled_bottom())
        .map(|tv| tv.cell_addr())
        .collect();
    settled_note_for(env, &settled)
}

fn settled_note_for(env: &Env, settled: &[usize]) -> Option<CompactString> {
    if settled.is_empty() {
        return None;
    }
    let b = binding_holding(env, settled)?;
    Some(format_compact!(
        "it holds the type of `{}` ({}), settled when its input ended; declare {}'s \
         type where it is bound",
        b.name,
        BoundAt(b, None),
        b.name
    ))
}

/// The binding a program can name, made first, whose type reaches one of
/// the cells at `cells`.
pub fn binding_holding<'a>(env: &'a Env, cells: &[usize]) -> Option<&'a Arc<Bind>> {
    (&env.lexical.binds)
        .into_iter()
        .flat_map(|(_, names)| names.into_iter().map(|(_, id)| *id))
        .filter_map(|id| env.by_id.get(&id))
        .filter(|b| {
            !crate::is_lowered(&b.name) && cells.iter().any(|c| b.typ.reaches_cell(*c))
        })
        .min_by_key(|b| b.id)
}

/// [`settled_note`] for a refusal of `container` to hold `contained`,
/// where a settled ⊥ or bound-settled cell is its cause ([`settled_cause`]);
/// `exact` where the two must be one type.
pub fn settled_cause_note(
    env: &Env,
    container: &Type,
    contained: &Type,
    exact: bool,
) -> Option<CompactString> {
    let settled = settled_cause(env, container, contained, exact);
    settled_note_for(env, &settled)
}

/// The settled-⊥ or bound-settled cells whose settling is why `container`
/// fails to hold `contained`: the relation fails on copies as they stand, and
/// passes on copies with those cells opened (preserving their upper bounds).
/// A refusal another part or union member causes still fails with them open,
/// so declaring the binding would not lift it.
fn settled_cause(
    env: &Env,
    container: &Type,
    contained: &Type,
    exact: bool,
) -> SmallVec<[usize; 4]> {
    thread_local! {
        static PROBING: Cell<bool> = const { Cell::new(false) };
    }
    if PROBING.get() {
        return SmallVec::new();
    }
    let mut cells: LPooled<AHashMap<usize, TVar>> = LPooled::take();
    container.reached_cells(&mut cells);
    contained.reached_cells(&mut cells);
    let settled: SmallVec<[(usize, TVar); 4]> = cells
        .iter()
        .filter(|(_, tv)| tv.settled_undecided())
        .map(|(&addr, tv)| (addr, tv.clone()))
        .collect();
    if settled.is_empty() {
        return SmallVec::new();
    }
    let probe_copies = |open_settled: bool| {
        let mut known: LPooled<AHashMap<usize, TVar>> = LPooled::take();
        let mut opened_cells: SmallVec<[TVar; 4]> = SmallVec::new();
        if open_settled {
            let opened: SmallVec<[(TVar, TVar); 4]> = settled
                .iter()
                .map(|(addr, tv)| {
                    let open = TVar::empty_named(tv.name.clone());
                    known.insert(*addr, open.clone());
                    (tv.clone(), open)
                })
                .collect();
            for (orig, open) in &opened {
                for c in orig.cell_above() {
                    let c = c.reset_tvars_int(&mut known, Fresh::Copy).unwrap_or(c);
                    open.add_cell_constraint(c);
                }
                opened_cells.push(open.clone());
            }
        }
        let container = container
            .reset_tvars_int(&mut known, Fresh::Copy)
            .unwrap_or_else(|| container.clone());
        let contained = contained
            .reset_tvars_int(&mut known, Fresh::Copy)
            .unwrap_or_else(|| contained.clone());
        let mut gates: LPooled<Vec<RigidGate>> = LPooled::take();
        for (&addr, orig) in cells.iter() {
            if orig.is_rigid()
                && (!open_settled || !orig.settled_undecided())
                && let Some(copy) = known.get(&addr)
            {
                gates.push(copy.open_rigid());
            }
        }
        match exact {
            true => super::bounds::unifies(env, &[(&container, &contained)]),
            false => super::bounds::Solving::default().probe_opened(
                env,
                &contained,
                &container,
                &opened_cells,
            ),
        }
    };
    let _probing = crate::Restore::replace(&PROBING, true);
    match probe_copies(true) && !probe_copies(false) {
        true => settled.into_iter().map(|(addr, _)| addr).collect(),
        false => SmallVec::new(),
    }
}

/// Where a binding is declared, for a refusal that names it: the line and
/// column, and, unless it is the origin given, where they are: a file, a
/// module or the text of a REPL input.
pub struct BoundAt<'a>(pub &'a Bind, pub Option<&'a Origin>);

impl fmt::Display for BoundAt<'_> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        use crate::expr::Source;
        let Bind { pos, ori, .. } = self.0;
        write!(f, "line {}, column {}", pos.line, pos.column)?;
        if self.1.is_some_and(|at| *at == **ori) {
            return Ok(());
        }
        match &ori.source {
            Source::Unspecified => {
                let line = usize::try_from(pos.line - 1).ok();
                match line.and_then(|i| ori.text.lines().nth(i)).map(str::trim) {
                    Some(l) if l.chars().count() > 40 => {
                        let l: String = l.chars().take(40).collect();
                        write!(f, " in `{l}..`")
                    }
                    Some(l) => write!(f, " in `{l}`"),
                    None => Ok(()),
                }
            }
            s => write!(f, " in {s}"),
        }
    }
}

/// A var's link to its binding cell, which other vars may share.
#[derive(Debug, Trace)]
pub struct TVarLink {
    #[trace(ignore)]
    pub(crate) id: TVarId,
    pub(crate) cell: CellRef,
    /// The [`cell_writes`] count of the thread that last wrote the link.
    written: u64,
}

#[derive(Debug, Trace)]
pub struct TVarInner {
    pub name: ArcStr,
    pub(crate) link: GcRwLock<TVarLink>,
}

#[derive(Clone, Trace)]
pub struct TVar(ManuallyDrop<Gc<TVarInner>>);

/// A cell's constraints hold types that hold cells, so teardown
/// recurses and must run inside the stack guard.
impl Drop for TVar {
    fn drop(&mut self) {
        ensure_sufficient(|| unsafe { ManuallyDrop::drop(&mut self.0) })
    }
}

// Cycle-guarded: a cell's conjuncts can reach the cell itself.
impl fmt::Debug for TVar {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        thread_local! {
            static DEBUGGING: RefCell<AddrSet> = RefCell::new(AddrSet::default());
        }
        let addr = self.cell_addr();
        if !DEBUGGING.with_borrow_mut(|s| s.insert(addr)) {
            return f
                .debug_tuple("TVar")
                .field(&format_args!("'{}: …", self.name))
                .finish();
        }
        let r = ensure_sufficient(|| f.debug_tuple("TVar").field(&**self.0).finish());
        DEBUGGING.with_borrow_mut(|s| s.remove(&addr));
        r
    }
}

/// A generated cell's name: `_<id>`, the id short when it was minted
/// (counted from [`crate::ids::MINT_BASE`]) rather than its full width.
pub(crate) struct ShortName<'a>(pub(crate) &'a str);

impl fmt::Display for ShortName<'_> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self.0.strip_prefix('_').and_then(|n| n.parse::<u64>().ok()) {
            Some(n) if n >= crate::ids::MINT_BASE => {
                write!(f, "_{}", n - crate::ids::MINT_BASE)
            }
            _ => write!(f, "{}", self.0),
        }
    }
}

/// Whether `name` is one the checker makes up: `_<id>`.
fn generated(name: &str) -> bool {
    name.strip_prefix('_').is_some_and(|n| n.bytes().all(|b| b.is_ascii_digit()))
}

impl TVar {
    /// Whether the checker made this variable up (an inferred cell), as
    /// opposed to one a program wrote.
    pub fn generated(&self) -> bool {
        generated(&self.name)
    }

    /// Whether the name is one no program writes as a variable: the
    /// receiver `self`, and the `#arg` of a trait written in argument
    /// position.
    pub(super) fn unwritten(&self) -> bool {
        &*self.name == "self" || self.name.starts_with('#')
    }

    /// Whether a signature printing cells as they stand
    /// ([`crate::print_standing`]) lists this quantifier in its header: a
    /// call still picks it, so it is open and generic, as it was where the
    /// message being printed was made ([`HeldQuantifiers`]).
    pub(super) fn heads_a_printed_signature(&self) -> bool {
        self.open_cell().is_some_and(|c| {
            c.level().is_generic() && !HELD.with_borrow(|h| h.contains(&c.cell_addr()))
        })
    }

    /// An open cell nothing names as a program writes it: the variable
    /// it wrote; a cell the checker made up has no name a program can
    /// write.
    pub fn written_open(&self) -> Option<Type> {
        match self.generated() || crate::is_lowered(&self.name) {
            true => None,
            false => Some(Type::TVar(TVar::empty_named(self.name.clone()))),
        }
    }

    /// The standing binding or lower bounds a generated cell prints as
    /// under `PrintFlag::DerefTVars`, if it is not already on the print
    /// stack.
    pub(super) fn standing_parts(&self) -> Option<(Option<Type>, SmallVec<[Type; 1]>)> {
        if !prints_held(self)
            || PRINTING_CELLS.with_borrow(|s| s.contains(&self.cell_addr()))
        {
            return None;
        }
        let cell = self.cell();
        let c = cell.read();
        (c.binding.is_some() || !c.lower.is_empty())
            .then(|| (c.binding.clone(), c.lower.clone()))
    }
}

thread_local! {
    static PRINTING_CELLS: RefCell<AddrSet> = RefCell::new(AddrSet::default());
}

impl fmt::Display for TVar {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        if !PRINT_FLAGS.get().contains(PrintFlag::DerefTVars) {
            if &*self.name == "self" {
                return write!(f, "self");
            }
            if self.name.starts_with('#') {
                // A trait in argument position (`fn(s: Read)`) is a
                // quantifier whose one conjunct is the trait.
                let cons = self.cell_above();
                if let [c] = &cons[..] {
                    return write!(f, "{c}");
                }
            }
            write!(f, "'{}", ShortName(&printed_name(self)))
        } else {
            // A cell can be reachable from its own constraints; a
            // revisit on the print stack elides. Contents are cloned
            // out before recursing (never recurse under the cell guard).
            let _printing = Printing::enter(|| Type::TVar(self.clone()));
            let addr = self.cell_addr();
            if !PRINTING_CELLS.with_borrow_mut(|s| s.insert(addr)) {
                return write!(f, "'{}: …", ShortName(&printed_name(self)));
            }
            let r = (|| {
                let (typ, cons, below) = {
                    let cell = self.cell();
                    let cell = cell.read();
                    (
                        cell.binding.clone(),
                        SmallVec::<[Type; 1]>::from(cell.above.all()),
                        cell.lower.clone(),
                    )
                };
                // a generated cell's binding, or else what it settles to,
                // is all a reader needs of it
                let held = (typ.is_some() || !below.is_empty()) && prints_held(self);
                match (&typ, held, &below[..]) {
                    (Some(t), true, _) => return write!(f, "{t}"),
                    (None, true, [l]) => return write!(f, "{l}"),
                    (None, true, [_, ..]) => {
                        return super::print::write_deref_set(f, &below);
                    }
                    _ => {
                        let name = printed_name(self);
                        if let Some(Type::TVar(next)) = &typ
                            && printed_name(next) == name
                        {
                            return write!(f, "{next}");
                        }
                        // the cell of a trait-typed parameter has a name no
                        // program writes: it reads as the trait it was written as
                        if crate::is_lowered(&name)
                            && typ.is_none()
                            && below.is_empty()
                            && !cons.is_empty()
                        {
                            for (n, c) in cons.iter().enumerate() {
                                write!(f, "{}{c}", if n == 0 { "" } else { " + " })?
                            }
                            return Ok(());
                        }
                        write!(f, "'{}: ", ShortName(&name))?
                    }
                }
                let Some(t) = typ else {
                    write!(f, "unbound")?;
                    // a bound that differs from one printed by its cells'
                    // identity alone reads as that one written again
                    let once = cons.iter().enumerate().filter(|(i, c)| {
                        !cons[..*i].iter().any(|p| written_identical(p, c))
                    });
                    for (n, (_, c)) in once.enumerate() {
                        write!(f, "{}{c}", if n == 0 { " within " } else { " & " })?
                    }
                    for (i, t) in below.iter().enumerate() {
                        write!(f, "{}{t}", if i == 0 { " above " } else { " | " })?
                    }
                    return Ok(());
                };
                write!(f, "{t}")
            })();
            PRINTING_CELLS.with_borrow_mut(|s| s.remove(&addr));
            r
        }
    }
}

impl Default for TVar {
    fn default() -> Self {
        let id = TVarId::new();
        let name = ArcStr::from(format_compact!("_{}", id.0).as_str());
        Self::from_parts(name, id, CellRef::new(CellLock::default()))
    }
}

impl Deref for TVar {
    type Target = TVarInner;

    fn deref(&self) -> &Self::Target {
        &*self.0
    }
}

impl TVar {
    pub(crate) fn eq_with<R: super::RefCmp>(&self, other: &Self, rc: R) -> bool {
        self.eq_with_memo(other, rc, &mut super::CmpMemo::new())
    }

    pub(crate) fn eq_with_memo<R: super::RefCmp>(
        &self,
        other: &Self,
        rc: R,
        memo: &mut super::CmpMemo,
    ) -> bool {
        let (c0, c1) = (self.end_cell(), other.end_cell());
        if CellRef::ptr_eq(&c0, &c1) {
            return true;
        }
        let (a0, a1) = (c0.addr(), c1.addr());
        if memo.hit(a0, a1) {
            return true;
        }
        let b0 = c0.read().binding.clone();
        let eq = match b0 {
            None => c1.read().binding.is_none(),
            Some(b0) => {
                let b1 = c1.read().binding.clone();
                b1.is_some_and(|b1| b0.eq_with_memo(&b1, rc, memo))
            }
        };
        if eq {
            memo.mark(a0, a1);
        }
        eq
    }

    pub(crate) fn cmp_with<R: super::RefCmp>(&self, other: &Self, rc: R) -> Ordering {
        self.cmp_with_memo(other, rc, &mut super::CmpMemo::new())
    }

    pub(crate) fn cmp_with_memo<R: super::RefCmp>(
        &self,
        other: &Self,
        rc: R,
        memo: &mut super::CmpMemo,
    ) -> Ordering {
        let (c0, c1) = (self.end_cell(), other.end_cell());
        if CellRef::ptr_eq(&c0, &c1) {
            return Ordering::Equal;
        }
        let (a0, a1) = (c0.addr(), c1.addr());
        if memo.hit(a0, a1) {
            return Ordering::Equal;
        }
        let b0 = c0.read().binding.clone();
        let ord = match b0 {
            None => match c1.read().binding.is_none() {
                true => Ordering::Equal,
                false => Ordering::Less,
            },
            Some(b0) => {
                let b1 = c1.read().binding.clone();
                match b1 {
                    None => Ordering::Greater,
                    Some(b1) => b0.cmp_with_memo(&b1, rc, memo),
                }
            }
        };
        if ord == Ordering::Equal {
            memo.mark(a0, a1);
        }
        ord
    }

    pub(crate) fn structural_hash<R: super::RefCmp>(
        &self,
        rc: R,
        memo: &mut super::HashMemo,
    ) -> u64 {
        use std::hash::Hasher;
        let c = self.end_cell();
        let addr = c.addr();
        if let Some(h) = memo.get_type(addr) {
            return h;
        }
        let b = c.read().binding.clone();
        let mut h = super::HashMemo::hasher();
        match b {
            None => 0u8.hash(&mut h),
            Some(t) => {
                1u8.hash(&mut h);
                t.structural_hash(rc, memo).hash(&mut h);
            }
        }
        let out = h.finish();
        memo.insert_type(addr, out);
        out
    }

    pub(crate) fn hash_with<H: std::hash::Hasher, R: super::RefCmp>(
        &self,
        state: &mut H,
        rc: R,
    ) {
        let mut memo = super::HashMemo::new();
        self.structural_hash(rc, &mut memo).hash(state);
    }
}

/// Binding equality: two vars are equal when they stand for one cell
/// ([`TVar::end_cell`]) or those cells' bindings are equal, so two
/// distinct unbound cells compare equal. Use [`union_identical`] where
/// identity is meant.
impl PartialEq for TVar {
    fn eq(&self, other: &Self) -> bool {
        self.eq_with(other, super::LexicalRef)
    }
}

impl Eq for TVar {}

impl PartialOrd for TVar {
    fn partial_cmp(&self, other: &Self) -> Option<Ordering> {
        Some(self.cmp(other))
    }
}

impl Ord for TVar {
    fn cmp(&self, other: &Self) -> Ordering {
        self.cmp_with(other, super::LexicalRef)
    }
}

impl Hash for TVar {
    fn hash<H: std::hash::Hasher>(&self, state: &mut H) {
        self.hash_with(state, super::LexicalRef)
    }
}

impl TVar {
    pub fn scope_refs(&self, scope: &ModPath) -> Self {
        match &Type::TVar(self.clone()).scope_refs(scope) {
            Type::TVar(tv) => tv.clone(),
            _ => unreachable!(),
        }
    }

    pub fn empty_named(name: ArcStr) -> Self {
        Self::from_parts(name, TVarId::new(), CellRef::new(CellLock::default()))
    }

    /// A fresh variable no definition owns yet, as written in source.
    pub fn empty_generic(name: ArcStr) -> Self {
        let tv = Self::empty_named(name);
        tv.set_level(Level::GENERIC);
        tv
    }

    /// The cell's level ([`TCell::level`]).
    #[doc(hidden)]
    pub fn level(&self) -> Level {
        self.cell().read().level
    }

    /// An empty cell of the same name and level.
    pub(crate) fn fresh_copy(&self) -> Self {
        let f = Self::empty_named(self.name.clone());
        f.set_level(self.level());
        f
    }

    /// Mark a generic cell a written type's own ([`Level::Written`]).
    #[doc(hidden)]
    pub fn own_written(&self) {
        if self.level() == Level::Generic {
            self.set_level(Level::Written)
        }
    }

    /// Mark the cell generic: its definition closed over it.
    pub(crate) fn generalize(&self) {
        self.set_level(Level::GENERIC);
        self.mark(CellFact::Closed);
    }

    pub(crate) fn is_closed(&self) -> bool {
        self.cell().read().facts.intersects(CellFact::Closed | CellFact::Settled)
    }

    pub(crate) fn set_level(&self, level: Level) {
        let cell = self.cell();
        let mut c = cell.write();
        if c.level != level {
            written(&c);
        }
        c.level = level
    }

    /// Claim the cell, generic or not, for `level` unless it is held rigid
    /// or already belongs at that depth or shallower.
    pub(crate) fn claim(&self, level: Level) {
        ensure_sufficient(|| {
            let mut work: LPooled<Vec<TVar>> = LPooled::take();
            work.push(self.clone());
            while let Some(tv) = work.pop() {
                let cell = tv.cell();
                {
                    let c = cell.read();
                    if c.rigid_gates > 0
                        || c.level.depth() <= level.depth()
                        || earlier_task(&c)
                    {
                        continue;
                    }
                }
                let lowered = {
                    let mut c = cell.write();
                    (c.rigid_gates == 0
                        && c.level.depth() > level.depth()
                        && !earlier_task(&c))
                    .then(|| {
                        // XCR claude for gemini: [bug/high] `TVar::claim` reports a level
                        // lowering on an earlier input's unbound cell via `written(&c)` as a
                        // decision about that input's type and mutates `c.level` without
                        // rollback, even though a definition's first instance lowers every cell
                        // its body left open (`Catch::typecheck0_instance`,
                        // `InstanceTypes::settle`, `Type::take_row`). In the REPL, the first
                        // call from a later input to any function whose body holds a
                        // `seq`/`seqq` (the machine's internal catch), an undecided `catch`
                        // binder, or an unused `never()` local is refused with `"this input
                        // would decide a type of an earlier input: annotate the binding it
                        // decides"` (naming no binding); the lowered level persists so retrying
                        // the same call succeeds, while defining and calling on one line (`let
                        // v = ...; v(1)`) fails every time and rolls back the definition (and
                        // debugger eval hits the same refusal). Do not count a non-binding
                        // level claim as an earlier-input decision (matching `gated`), or fix
                        // cells held by `DefTable` rows at the definition's input end, and
                        // ensure a refused input leaves no cell mutated. probe:
                        // design/review-2026-12-12/repro/x-repl-seq-fn-first-call-refused.sh
                        // (x-repl-02)
                        // 2026-12-13 gemini: Skipped all earlier_task cells in TVar::claim;
                        // pinned in
                        // lang::cr_types::repl_app_filled_temp_not_aliased_and_seq_fn_first_call_succeeds
                        written(&c);
                        c.level = level;
                        (
                            c.binding.clone(),
                            SmallVec::<[Type; 1]>::from(c.above.all()),
                            c.lower.clone(),
                            c.solving
                                .as_ref()
                                .map(|k| k.feeders.clone())
                                .unwrap_or_default(),
                        )
                    })
                };
                if let Some((binding, cons, below, feeders)) = lowered {
                    for t in binding.iter().chain(cons.iter()).chain(below.iter()) {
                        lower(t, level)
                    }
                    // XCR gemini for gemini: [risk/high] `TVar::claim` lowers
                    // `binding`/`cons`/`below` through guarded `lower`, but recurses directly
                    // into `f.claim(level)` for every feeder cell without
                    // `stack::ensure_sufficient` (even though its callers `lower_in` and
                    // `Type::claim_free` guard their own walks). A long flat feeder chain (`a_i
                    // <- a_{i-1}` inside a lambda, claimed in `Solving::quantify_in` via
                    // `produced_from_outside`/`late_targets` or via `lower`) can overflow the
                    // stack—currently masked on `quantify_in` only because unguarded
                    // `Solving::reach_above` overflows first on the same chain. Wrap
                    // `TVar::claim` in `stack::ensure_sufficient` or make its feeder traversal
                    // iterative. Found by reading; not run. (x-stack-08)
                    // 2026-12-13 gemini: Replaced recursive feeder walk in TVar::claim with an
                    // iterative worklist and ensure_sufficient; pinned in
                    // typ::tests::tvar_claim_handles_deep_feeder_chain_without_overflow
                    for f in feeders.iter() {
                        if f.level() != Level::Generic {
                            work.push(f.clone());
                        }
                    }
                }
            }
        })
    }

    pub fn named(name: ArcStr, typ: Type) -> Self {
        lower(&typ, current_level());
        Self::from_parts(
            name,
            TVarId::new(),
            CellRef::new(CellLock::new(TCell::bound(typ))),
        )
    }

    /// A wrapper over an existing cell, as an image restores it.
    pub(crate) fn from_parts(name: ArcStr, id: TVarId, cell: CellRef) -> Self {
        Self(ManuallyDrop::new(Gc::new(TVarInner {
            name,
            link: GcRwLock::new(TVarLink { id, cell, written: 0 }),
        })))
    }

    /// A wrapper entered before its cell decodes; caller installs the real
    /// cell before anything inspects it.
    pub(crate) fn from_parts_placeholder(name: ArcStr, id: TVarId) -> Self {
        Self(ManuallyDrop::new(Gc::new(TVarInner {
            name,
            link: GcRwLock::new(TVarLink {
                id,
                cell: CellRef::new(CellLock::default()),
                written: 0,
            }),
        })))
    }

    /// The same cell under another name.
    pub fn renamed(&self, name: ArcStr) -> Self {
        let (_, cell) = self.parts();
        Self::from_parts(name, TVarId::new(), cell)
    }

    /// Point this handle at `other`'s cell: a variable a parse wrote by a
    /// name before it knew which variable the name is, whose own cell
    /// holds nothing yet ([`super::fntyp::ParseDepth::quantifiers_end`]).
    pub(crate) fn point_at(&self, other: &TVar) {
        let (id, cell) = other.parts();
        let old = {
            let mut l = self.write();
            l.id = id;
            mem::replace(&mut l.cell, cell)
        };
        drop(old);
    }

    /// The wrapper's id and its cell.
    pub(crate) fn parts(&self) -> (TVarId, CellRef) {
        let link = self.read();
        (link.id, link.cell.clone())
    }

    /// Identity of the wrapper: equal for clones of one `TVar`.
    pub(crate) fn wrapper_addr(&self) -> usize {
        Gc::as_ptr(&*self.0) as *const () as usize
    }

    /// The cell this var reads now.
    pub(crate) fn cell(&self) -> CellRef {
        self.read().cell.clone()
    }

    /// The cell's binding, cloned out (never recurse under the guard).
    pub fn binding(&self) -> Option<Type> {
        self.read().cell.read().binding.clone()
    }

    /// Read the cell's identity and contents.
    pub(crate) fn peek_if_alive<R>(
        &self,
        f: impl FnOnce(usize, &TCell) -> R,
    ) -> Option<R> {
        let cell = self.cell();
        Some(f(cell.addr(), &cell.read()))
    }

    pub fn is_bound(&self) -> bool {
        self.read().cell.read().binding.is_some()
    }

    /// `f` of the cell, read once (never recurse under the guard).
    pub(crate) fn peek<R>(&self, f: impl FnOnce(&TCell) -> R) -> R {
        f(&self.read().cell.read())
    }

    /// The open cells this bound cell's binding reaches, as kept
    /// ([`OpenBelow`]), where that still holds.
    pub(crate) fn open_below(&self) -> Option<SmallVec<[TVar; 4]>> {
        let cells = self.peek(|c| match c.of_binding.as_deref() {
            Some(OfBinding::OpenBelow(o))
                if o.epoch == ground_epoch() && c.binding.is_some() =>
            {
                Some(o.cells.clone())
            }
            _ => None,
        })?;
        cells.iter().all(|v| !v.is_bound()).then_some(cells)
    }

    /// Keep `cells`, found by a walk begun at `epoch`, as the open cells
    /// this bound cell's binding reaches.
    pub(crate) fn keep_open_below(&self, epoch: u64, cells: &[TVar]) {
        let cell = self.cell();
        let mut c = cell.write();
        if c.binding.is_some() && c.ground != epoch {
            let below = OpenBelow { epoch, cells: cells.into() };
            c.of_binding = Some(Box::new(OfBinding::OpenBelow(below)))
        }
    }

    /// Whether the cell is neither bound nor rigid.
    pub(crate) fn is_open(&self) -> bool {
        self.peek(|c| c.binding.is_none() && c.rigid_gates == 0)
    }

    fn ground_judgment(&self, j: Judgment) -> Ground {
        let epoch = ground_epoch();
        let link = self.read();
        let c = link.cell.read();
        match &c.binding {
            Some(_) if c.ground == epoch && c.kept.clear.contains(j) => {
                Ground::Kept(false)
            }
            Some(_) if c.ground == epoch && c.kept.found.contains(j) => {
                Ground::Kept(true)
            }
            Some(b) if c.ground == epoch => {
                Ground::Unjudged { cell: link.cell.clone(), binding: b.clone(), epoch }
            }
            _ => Ground::Unproved,
        }
    }

    /// `judge` of the cell's binding when it reaches no open cell
    /// ([`Self::ground_now`]), else `None`. A judgment that found nothing,
    /// and says it rests on the binding alone (`judge`'s flag), finds
    /// nothing again while the proof stands, so the cell keeps it and is
    /// not judged `j` again.
    pub(super) fn ground_verdict<R>(
        &self,
        j: Judgment,
        judge: impl FnOnce(&Type) -> (Option<R>, bool),
    ) -> Option<Option<R>> {
        match self.ground_judgment(j) {
            Ground::Kept(false) => Some(None),
            Ground::Unproved | Ground::Kept(true) => None,
            Ground::Unjudged { cell, binding, epoch } => {
                let (r, keep) = judge(&binding);
                if keep && r.is_none() {
                    keep_judgment(&cell, epoch, j, false)
                }
                Some(r)
            }
        }
    }

    /// [`Self::ground_verdict`] of a judgment that finds a yes or a no:
    /// the cell keeps either.
    #[doc(hidden)]
    pub fn ground_holds(
        &self,
        j: Judgment,
        judge: impl FnOnce(&Type) -> (bool, bool),
    ) -> Option<bool> {
        match self.ground_judgment(j) {
            Ground::Unproved => None,
            Ground::Kept(found) => Some(found),
            Ground::Unjudged { cell, binding, epoch } => {
                let (found, keep) = judge(&binding);
                if keep {
                    keep_judgment(&cell, epoch, j, found)
                }
                Some(found)
            }
        }
    }

    /// The cell's binding resolved ([`Type::resolve_tvars`]) when it
    /// reaches no open cell ([`Self::ground_now`]), else `None`: the form
    /// the cell keeps, or `resolve`'s of the binding, which the cell keeps
    /// while the proof stands when `resolve` says it holds no cell.
    pub(super) fn ground_resolved(
        &self,
        resolve: impl FnOnce(&Type) -> (Type, bool),
    ) -> Option<Type> {
        let epoch = ground_epoch();
        let (cell, binding) = {
            let link = self.read();
            let c = link.cell.read();
            match (&c.binding, c.of_binding.as_deref()) {
                (Some(_), Some(OfBinding::Resolved(r))) if c.ground == epoch => {
                    return Some(r.clone());
                }
                (Some(b), _) if c.ground == epoch => (link.cell.clone(), b.clone()),
                _ => return None,
            }
        };
        let (r, keep) = resolve(&binding);
        if keep && ground_epoch() == epoch {
            let mut c = cell.lock.write();
            let written = c.binding.as_ref().map(Type::shared_identity);
            if c.ground == epoch && written == Some(binding.shared_identity()) {
                c.of_binding = Some(Box::new(OfBinding::Resolved(r.clone())))
            }
        }
        Some(r)
    }

    /// Whether the cell is bound and proved, at the current
    /// [`GROUND_EPOCH`], to reach no open cell. Reads the proof, walks
    /// nothing.
    pub(crate) fn ground_now(&self) -> bool {
        let link = self.read();
        let c = link.cell.read();
        c.binding.is_some() && c.ground == ground_epoch()
    }

    /// The name a definition whose body this thread checks declares the
    /// open cell this var stands for by ([`Declared`]).
    pub fn declared_name(&self) -> Option<ArcStr> {
        DECLARED.with_borrow(|d| d.name_of(self))
    }

    /// Whether the open cell this var stands for is a variable a definition
    /// whose body this thread checks writes: its bound is the signature's,
    /// `Any` where it writes none, which the body may not add to.
    pub(super) fn declared_here(&self) -> bool {
        DECLARED.with_borrow(|d| d.each_of(self, |_| true))
    }

    /// Whether this thread is checking the body of a definition that
    /// declares variables.
    pub(super) fn checking_a_body() -> bool {
        DECLARED.with_borrow(|d| d.0.is_some())
    }

    /// The open cell this var stands for: its own, or the end of a chain
    /// of bindings to vars (a merged cell's forward link); `None` when
    /// the chain ends bound.
    pub fn open_cell(&self) -> Option<TVar> {
        let mut tv = self.clone();
        loop {
            #[cfg(test)]
            CHAIN_STEPS.with(|n| n.set(n.get() + 1));
            let next = match &tv.cell().read().binding {
                None => None,
                Some(Type::TVar(next)) => Some(next.clone()),
                Some(_) => return None,
            };
            match next {
                None => return Some(tv),
                Some(next) => tv = next,
            }
        }
    }

    /// Bind the cell, replacing any binding.
    #[doc(hidden)]
    pub fn bind(&self, t: Type) {
        self.write_binding(t, true)
    }

    /// Bind the cell; `reaching` when `t` may reach an open cell a
    /// binding it replaces did not.
    fn write_binding(&self, t: Type, reaching: bool) {
        self.write_binding_in(t, reaching, &mut LPooled::take())
    }

    /// [`Self::write_binding`], lowering through `seen` ([`lower_in`]).
    fn write_binding_in(&self, t: Type, reaching: bool, seen: &mut Lowered) {
        super::bounds::old_binding(self, &t);
        lower_in(&t, self.level(), seen);
        let cell = self.cell();
        let mut c = cell.write();
        if decided_as(&c, &t) {
            if reaching && c.binding.is_some() {
                bound_cell_changes();
            }
            c.set_binding(Some(t))
        }
    }

    /// Add a conjunct to this var's cell constraints (deduped).
    pub fn add_cell_constraint(&self, c: Type) {
        let cell = self.cell();
        let existing: SmallVec<[Type; 1]> = cell.read().above.declared().into();
        let new = new_conjuncts(&existing, [c]);
        let level = cell.read().level;
        for c in new.iter() {
            lower(c, level)
        }
        if new.is_empty() {
            return;
        }
        let mut c = cell.write();
        if !decided(&c) {
            return;
        }
        if c.binding.is_some() {
            bound_cell_changes();
        }
        new.iter().for_each(|t| c.above.push_declared(t.clone()))
    }

    /// The refusal of the bounds `needs` a body needs of the variable of its
    /// definition this cell is, which the variable's own bound does not
    /// imply, with the bound to write in the signature: its own conjuncts
    /// that none of `needs` implies, and `needs`.
    pub(super) fn undeclared_bound(&self, env: &Env, needs: &[&Type]) -> CompactString {
        format_compact!("{}", UndeclaredBound::new(self, env, needs))
    }

    /// The refusal naming every bound of `needs` the signature of a
    /// definition being checked does not declare for this, its variable.
    pub fn undeclared_needs(
        &self,
        env: &Env,
        needs: &[Type],
    ) -> Result<Option<CompactString>> {
        let Some(v) = self.open_cell().filter(|v| v.is_rigid() && v.declared_here())
        else {
            return Ok(None);
        };
        let target = v.stands_for();
        let mut lacking: SmallVec<[&Type; 2]> = SmallVec::new();
        for c in needs {
            if !c.reaches_cell(target) && !v.conjunct_implies(env, c)? {
                lacking.push(c)
            }
        }
        Ok((!lacking.is_empty()).then(|| v.undeclared_bound(env, &lacking)))
    }

    /// Refuse a conjunct that reaches this cell under a constructor: no
    /// finite type satisfies `self ⊆ C<..self..>`.
    pub(super) fn check_finite_conjunct(&self, env: &Env, c: &Type) -> Result<()> {
        c.seed_refs(env);
        if cycle_toward(&self.cell(), c, Toward::Above) == Some(Cycle::Constructor) {
            return Err(super::contains::InfiniteType.into());
        }
        Ok(())
    }

    /// Add the conjunct `c` a body needs of the cell: the variable of a
    /// definition being checked takes none its signature does not declare.
    pub fn add_body_bound(&self, env: &Env, c: Type) -> Result<()> {
        if matches!(&c, Type::TVar(u) if u.same_cell(self)) {
            return Ok(());
        }
        self.check_finite_conjunct(env, &c)?;
        if !self.declared_here()
            && !self.is_rigid()
            && !self.is_closed()
            && !self.earlier_task()
        {
            self.add_cell_constraint(c);
            return Ok(());
        }
        match self.conjunct_implies(env, &c)? {
            true => Ok(()),
            false => bail!("{}", self.undeclared_bound(env, &[&c])),
        }
    }

    /// What the program wrote of the cell ([`TCell::declared`]).
    pub fn cell_declared(&self) -> SmallVec<[Type; 1]> {
        self.read().cell.read().above.declared().into()
    }

    /// What the check learned the cell flows to ([`TCell::upper`]).
    pub fn cell_upper(&self) -> SmallVec<[Type; 1]> {
        self.read().cell.read().above.upper().into()
    }

    /// Everything the cell's binding must fit ([`TCell::above`]).
    pub fn cell_above(&self) -> SmallVec<[Type; 1]> {
        self.read().cell.read().above.all().into()
    }

    /// Whether one of the cell's conjuncts implies the bound `c`
    /// ([`Type::implies`]).
    pub(crate) fn conjunct_implies(&self, env: &Env, c: &Type) -> Result<bool> {
        for own in self.cell_above().iter() {
            if own.implies(env, c)? {
                return Ok(true);
            }
        }
        Ok(false)
    }

    /// Whether an open cell may be bound to a type that holds an error: no
    /// conjunct of its own says `NoError`.
    pub fn may_hold_error(&self, env: &Env) -> Result<bool> {
        Ok(!self.conjunct_implies(env, &Type::Bound(Bound::NoError))?)
    }

    /// The cell's lower bounds (cloned out).
    pub fn cell_lower(&self) -> SmallVec<[Type; 1]> {
        self.read().cell.read().lower.clone()
    }

    /// Bound the open cell from below by `t` (deduped, and a bound that a
    /// union bound holds as a member is not kept beside it): whatever it
    /// binds to must contain `t`. The caller has checked the cell's
    /// conjuncts admit `t`; they are handed to `t`'s open cells as a
    /// binding's are.
    pub(crate) fn add_lower(&self, t: Type) {
        let cell = self.cell();
        let (existing, level) = {
            let c = cell.read();
            let existing = if c.lower.is_empty() {
                None
            } else {
                let mut out: LPooled<Vec<Type>> = LPooled::take();
                out.extend(c.lower.iter().cloned());
                Some(out)
            };
            (existing, c.level)
        };
        if let Some(existing) = &existing {
            let held = |m: &Type| {
                existing.iter().any(|e| union_identical(e, m) || union_member(e, m))
            };
            if held(&t) || matches!(&t, Type::Set(ms) if ms.iter().all(held)) {
                return;
            }
        }
        lower(&t, level);
        let mut drop_from: Option<LPooled<Vec<bool>>> = None;
        if let Some(existing) = &existing
            && matches!(&t, Type::Set(_))
        {
            let mut flags: LPooled<Vec<bool>> = LPooled::take();
            let mut any = false;
            for e in existing.iter() {
                let m = union_member(&t, e);
                any |= m;
                flags.push(m);
            }
            if any {
                drop_from = Some(flags);
            }
        }
        drop(existing);
        let mut c = cell.write();
        if decided_as(&c, &t) {
            if c.binding.is_some() {
                bound_cell_changes();
            }
            if let Some(drop_from) = &drop_from
                && c.lower.len() == drop_from.len()
            {
                let mut drop_iter = drop_from.iter();
                c.lower.retain(|_| !*drop_iter.next().unwrap());
            }
            c.lower.push(t)
        }
    }

    pub fn read<'a>(&'a self) -> GcRwLockReadGuard<'a, TVarLink> {
        self.link.read()
    }

    pub fn write<'a>(&'a self) -> GcRwLockWriteGuard<'a, TVarLink> {
        let writes = count_write();
        let mut link = self.link.write();
        link.written = writes;
        link
    }

    /// Whether the cell holds the bound conjunct `b`.
    pub(crate) fn requires(&self, b: Bound) -> bool {
        self.cell()
            .read()
            .above
            .all()
            .iter()
            .any(|c| matches!(c, Type::Bound(x) if *x == b))
    }

    /// Whether the cell holds the `Concrete` conjunct.
    #[doc(hidden)]
    pub fn requires_concrete(&self) -> bool {
        self.requires(Bound::Concrete)
    }

    /// Whether the cell holds the `Data` conjunct.
    pub(crate) fn requires_data(&self) -> bool {
        self.requires(Bound::Data)
    }

    pub(super) fn normalize_int(&self, cx: &mut super::normalize::NormCx) -> Self {
        // First visit only. Clone the binding out, normalize unlocked,
        // write back: the lock is non-reentrant.
        // A cell an earlier task owns keeps its binding as it stands: the
        // normal form means the same, and writing it would be a decision.
        // The normal form reaches only cells its source reached.
        if cx.visited.cells.insert(self.cell_addr())
            && !self.earlier_task()
            && let Some(t) = self.binding()
            && let Some(n) = t.normalize_int(cx)
        {
            self.write_binding(n, false);
        }
        self.clone()
    }

    /// Clear the binding, and the requirement a ⊥ binding carried; the
    /// constraints stay.
    pub fn unbind(&self) {
        let cell = self.cell();
        let mut c = cell.write();
        if c.binding.is_some() && !decided(&c) {
            return;
        }
        if c.binding.is_some() {
            bound_cell_changes();
        }
        c.set_binding(None);
        c.facts.remove(CellFact::BottomRequired);
    }

    /// Open a rigid gate on the open cell this var stands for
    /// ([`Self::open_cell`]: a merge re-points one var and leaves the
    /// others reading a cell that forwards), else on the cell it reads;
    /// see [`TCell::rigid_gates`].
    pub fn open_rigid(&self) -> RigidGate {
        let cell = match self.open_cell() {
            Some(open) => open.cell(),
            None => self.cell(),
        };
        {
            let mut c = cell.write();
            gated(&c);
            c.rigid_gates += 1;
        }
        RigidGate { kind: RigidKind::Cell(cell) }
    }

    /// Open a thread-local rigid gate without mutating the shared `TCell`,
    /// for read-only walks (`Holds::function`) over earlier-task cells.
    pub(crate) fn open_local_rigid(&self) -> RigidGate {
        let addr = match self.open_cell() {
            Some(open) => open.cell_addr(),
            None => self.cell_addr(),
        };
        LOCAL_RIGID.with_borrow_mut(|v| v.push(addr));
        LOCAL_RIGID_COUNT.set(LOCAL_RIGID_COUNT.get() + 1);
        RigidGate { kind: RigidKind::Local(addr) }
    }

    pub(crate) fn is_local_rigid(&self) -> bool {
        LOCAL_RIGID_COUNT.get() > 0 && {
            let addr = self.cell_addr();
            LOCAL_RIGID.with_borrow(|v| v.contains(&addr))
        }
    }

    /// Whether a compile task started before the running one created the
    /// cell.
    #[doc(hidden)]
    pub fn earlier_task(&self) -> bool {
        earlier_task(&self.cell().read())
    }

    #[doc(hidden)]
    pub fn is_rigid(&self) -> bool {
        self.read().cell.read().rigid_gates > 0 || self.is_local_rigid()
    }

    /// Whether the cell holds ⊥ as its input's end settled it.
    pub(super) fn settled_bottom(&self) -> bool {
        let cell = self.cell();
        let c = cell.read();
        matches!(c.binding, Some(Type::Bottom)) && c.facts.contains(CellFact::Settled)
    }

    /// Whether the cell holds a non-bottom type settled solely from its upper
    /// bounds when its input ended (nothing flowed into it).
    pub(super) fn settled_at_bound(&self) -> bool {
        let cell = self.cell();
        let c = cell.read();
        c.facts.contains(CellFact::Settled | CellFact::Demanded)
            && c.binding.as_ref().is_some_and(|b| !matches!(b, Type::Bottom))
    }

    /// Whether the cell was settled by its input's end with nothing flowing in
    /// (to ⊥ or to its upper bound).
    pub(super) fn settled_undecided(&self) -> bool {
        self.settled_bottom() || self.settled_at_bound()
    }

    fn mark(&self, fact: CellFact) {
        let cell = self.cell();
        let mut c = cell.write();
        if !c.facts.contains(fact) && decided(&c) {
            c.facts |= fact;
        }
    }

    /// Mark the cell settled by its input's end; see [`CellFact::Settled`].
    pub(super) fn mark_settled(&self) {
        self.mark(CellFact::Settled)
    }

    /// Mark the cell as fixed solely from its upper bounds; see [`CellFact::Demanded`].
    pub(super) fn mark_demanded(&self) {
        self.mark(CellFact::Demanded)
    }

    /// Whether the cell was fixed solely from its upper bounds; see
    /// [`CellFact::Demanded`].
    #[doc(hidden)]
    pub fn is_demanded(&self) -> bool {
        self.cell().read().facts.contains(CellFact::Demanded)
    }

    /// Whether a ⊥ was produced into the cell while it was open: a
    /// binding over ⊥ that took its type from its first use.
    #[doc(hidden)]
    pub fn bottom_fed(&self) -> bool {
        self.cell().read().facts.contains(CellFact::BottomFed)
    }

    pub(super) fn would_cycle(&self, t: &Type) -> bool {
        would_cycle_inner(&self.cell(), t)
    }

    /// True iff both vars share one binding cell (aliases of each other).
    pub fn same_cell(&self, other: &Self) -> bool {
        self.cell_addr() == other.cell_addr()
    }

    /// The cell this var stands for: its own, or the end of the forward
    /// links merges left ([`Self::open_cell`], bound or not).
    fn end_cell(&self) -> CellRef {
        let mut cell = self.cell();
        loop {
            let next = match &cell.read().binding {
                Some(Type::TVar(next)) => Some(next.cell()),
                _ => None,
            };
            match next {
                Some(next) => cell = next,
                None => return cell,
            }
        }
    }

    /// The address of [`Self::end_cell`].
    pub fn stands_for(&self) -> usize {
        self.end_cell().addr()
    }

    /// Identity of the shared binding cell, for set membership tests.
    #[doc(hidden)]
    pub fn cell_addr(&self) -> usize {
        self.read().cell.addr()
    }

    /// `self`'s cell under `like`'s name when a program wrote that name: a
    /// parameter's cell merged into a declared quantifier's keeps the
    /// quantifier's name in a copy, since a signature finds its
    /// quantifiers by name. Inferred names of one cell collapse to one.
    pub(crate) fn named_as(&self, like: &Self) -> Self {
        match self.name == like.name || like.name.starts_with('_') {
            true => self.clone(),
            false => self.renamed(like.name.clone()),
        }
    }

    /// A copy's image `r` of this var's binding, under this var's name
    /// ([`Self::named_as`]) when `r` is a var: the binding is a merge's
    /// forward link, and the var a second name for the cell it reaches.
    pub(crate) fn forwarded_as(&self, r: Type) -> Type {
        match &r {
            Type::TVar(v) => Type::TVar(v.named_as(self)),
            _ => r,
        }
    }

    /// A fresh cell standing for this one in a copy: the name, and the
    /// conjuncts, refusal and binding rebuilt through `walk`; memoized
    /// by cell in `fresh`, so a copy keeps the source's alias topology. A
    /// var whose cell a merge forwarded to a cell the copy holds an image
    /// of names that image, whether or not its own cell is copied.
    fn freshen<M: Forwards>(
        &self,
        fresh: &mut AHashMap<usize, TVar>,
        memo: &mut M,
        how: Fresh,
        walk: impl Fn(&Type, &mut AHashMap<usize, TVar>, &mut M) -> Option<Type>,
    ) -> TVar {
        let addr = self.cell_addr();
        if let Some(f) = fresh.get(&addr) {
            return f.named_as(self);
        }
        if !fresh.is_empty()
            && matches!(self.read().cell.read().binding, Some(Type::TVar(_)))
            && let Some(end) = memo.ends().open_cell(self)
            && let Some(f) = fresh.get(&end)
        {
            return f.named_as(self);
        }
        let f = match how {
            Fresh::Copy => self.fresh_copy(),
            Fresh::Generic if self.level().is_generic() => {
                TVar::empty_named(self.name.clone())
            }
            Fresh::Generic => return self.clone(),
        };
        self.copy_into(&f, fresh, memo, walk);
        f
    }

    /// Make the empty cell `f` this var's copy in `fresh`: the conjuncts,
    /// lower bounds and binding rebuilt through `walk`, the facts and
    /// [`TCell::naming`] kept.
    fn copy_into<M: Forwards>(
        &self,
        f: &TVar,
        fresh: &mut AHashMap<usize, TVar>,
        memo: &mut M,
        walk: impl Fn(&Type, &mut AHashMap<usize, TVar>, &mut M) -> Option<Type>,
    ) {
        fresh.insert(self.cell_addr(), f.clone());
        for c in self.cell_above() {
            let c = walk(&c, fresh, memo).unwrap_or(c);
            f.add_cell_constraint(c);
        }
        for t in self.cell_lower() {
            f.add_lower(walk(&t, fresh, memo).unwrap_or(t));
        }
        // what the source's checks learned holds of every copy
        let facts = self.cell().read().facts;
        f.cell().write().facts |= facts;
        if let Some(t) = self.binding() {
            memo.in_binding(true);
            let t = walk(&t, fresh, memo).unwrap_or(t);
            memo.in_binding(false);
            f.write_binding_in(t, true, memo.lowered());
        }
    }
}

/// A by-name substitution: the map, every name its types hold, read once,
/// when a quantified function type first asks, and the copy of each shared
/// composite, made once.
pub(super) struct Subst<'a> {
    known: &'a AHashMap<ArcStr, Type>,
    held: Option<LPooled<AHashSet<ArcStr>>>,
    ends: ChainEnds,
    built: Option<LPooled<AHashMap<usize, Option<Type>>>>,
    bindings: u32,
    lowered: Option<Lowered>,
}

impl Forwards for Subst<'_> {
    fn ends(&mut self) -> &mut ChainEnds {
        &mut self.ends
    }

    fn lowered(&mut self) -> &mut Lowered {
        self.lowered.get_or_insert_with(LPooled::take)
    }

    fn in_binding(&mut self, entered: bool) {
        match entered {
            true => self.bindings += 1,
            false => self.bindings -= 1,
        }
    }
}

impl<'a> Subst<'a> {
    pub(super) fn new(known: &'a AHashMap<ArcStr, Type>) -> Self {
        Self {
            known,
            held: None,
            ends: ChainEnds::default(),
            built: None,
            bindings: 0,
            lowered: None,
        }
    }

    fn held(&mut self) -> &AHashSet<ArcStr> {
        let known = self.known;
        self.held.get_or_insert_with(|| {
            let mut held: LPooled<AHashSet<ArcStr>> = LPooled::take();
            let mut seen: LPooled<AHashSet<usize>> = LPooled::take();
            for t in known.values() {
                t.names_held(&mut held, &mut seen)
            }
            held
        })
    }
}

/// The cells of `ft`'s quantifiers `names`, where a position names them
/// (a nested function type quantifying a name hides it), else as
/// [`FnType::each_quantifier`] finds them.
fn quantifier_cells(ft: &FnType, names: &[ArcStr], out: &mut AHashMap<ArcStr, TVar>) {
    fn go(
        t: &Type,
        names: &[ArcStr],
        hidden: &mut SmallVec<[ArcStr; 4]>,
        out: &mut AHashMap<ArcStr, TVar>,
        seen: &mut AHashSet<usize>,
    ) -> ControlFlow<()> {
        ensure_sufficient(|| match t {
            Type::TVar(tv) => {
                if names.contains(&tv.name) && !hidden.contains(&tv.name) {
                    out.entry(tv.name.clone()).or_insert_with(|| tv.clone());
                }
                match out.len() == names.len() {
                    true => ControlFlow::Break(()),
                    false => ControlFlow::Continue(()),
                }
            }
            t if node_addr(t).is_some_and(|n| !seen.insert(n)) => {
                ControlFlow::Continue(())
            }
            Type::Fn(ft) => {
                let depth = hidden.len();
                hidden.extend(ft.quantifiers.iter().cloned());
                let r = ft.try_for_each_type(&mut |c| go(c, names, hidden, out, seen));
                hidden.truncate(depth);
                r
            }
            t => t.try_for_each_child(&mut |c| go(c, names, hidden, out, seen)),
        })
    }
    if names.is_empty() {
        return;
    }
    let mut seen: LPooled<AHashSet<usize>> = LPooled::take();
    let _ =
        ft.try_for_each_type(&mut |t| go(t, names, &mut SmallVec::new(), out, &mut seen));
    if out.len() < names.len() {
        ft.each_quantifier(|q, tv| {
            if names.contains(q) {
                out.entry(q.clone()).or_insert_with(|| tv.clone());
            }
        })
    }
}

/// A by-name substitution `s` as it reads under the function type `ft`:
/// `ft`'s quantifiers shadow the names it gives, and each one a type
/// substituted under `ft` holds is renamed, to a name nothing there holds,
/// through a copy of its cell that `fresh` and the map give; with the
/// renames, `(old, new)`. `None` when `s` reads as it is.
fn under_quantifiers(
    ft: &FnType,
    s: &mut Subst,
    fresh: &mut AHashMap<usize, TVar>,
) -> Option<(LPooled<AHashMap<ArcStr, Type>>, SmallVec<[(ArcStr, ArcStr); 2]>)> {
    let known = s.known;
    if ft.quantifiers.is_empty() || known.is_empty() {
        return None;
    }
    let bound = |n: &ArcStr| ft.quantifiers.contains(n);
    let shadowed = ft.quantifiers.iter().any(|q| known.contains_key(q));
    if !shadowed && !ft.quantifiers.iter().any(|q| s.held().contains(q)) {
        return None;
    }
    let mut avoid: LPooled<AHashSet<ArcStr>> = LPooled::take();
    avoid.extend(ft.quantifiers.iter().cloned());
    let mut seen: LPooled<AHashSet<usize>> = LPooled::take();
    ft.for_each_type(&mut |t| t.names_held(&mut avoid, &mut seen));
    let mut held: LPooled<AHashSet<ArcStr>> = LPooled::take();
    seen.clear();
    for (n, t) in known.iter() {
        if avoid.contains(n) && !bound(n) {
            t.names_held(&mut held, &mut seen)
        }
    }
    let captured: SmallVec<[ArcStr; 2]> =
        ft.quantifiers.iter().filter(|q| held.contains(*q)).cloned().collect();
    if captured.is_empty() && !shadowed {
        return None;
    }
    let mut inner: LPooled<AHashMap<ArcStr, Type>> = LPooled::take();
    inner.extend(
        known.iter().filter(|(n, _)| !bound(n)).map(|(n, t)| (n.clone(), t.clone())),
    );
    avoid.extend(held.drain());
    let mut cells: LPooled<AHashMap<ArcStr, TVar>> = LPooled::take();
    quantifier_cells(ft, &captured, &mut cells);
    let mut renames: SmallVec<[(ArcStr, ArcStr); 2]> = SmallVec::new();
    let mut copies: SmallVec<[(TVar, TVar); 2]> = SmallVec::new();
    for q in captured {
        let name = name_apart(&q, |n| avoid.contains(n));
        avoid.insert(name.clone());
        if let Some(tv) = cells.get(&q) {
            let copy = match fresh.get(&tv.cell_addr()) {
                Some(f) => f.renamed(name.clone()),
                None => {
                    let f = tv.fresh_copy().renamed(name.clone());
                    fresh.insert(tv.cell_addr(), f.clone());
                    copies.push((tv.clone(), f.clone()));
                    f
                }
            };
            inner.insert(q.clone(), Type::TVar(copy));
        }
        renames.push((q, name));
    }
    let mut scoped = Subst::new(&inner);
    for (tv, copy) in copies {
        tv.copy_into(&copy, fresh, &mut scoped, |t, f, s| t.replace_tvars_int(s, f));
    }
    Some((inner, renames))
}

/// `q` numbered to a name not `taken`.
fn name_apart(q: &str, taken: impl Fn(&ArcStr) -> bool) -> ArcStr {
    (1u64..)
        .map(|i| ArcStr::from(format_compact!("{q}{i}").as_str()))
        .find(|n| !taken(n))
        .unwrap()
}

/// `copy`, a walk's image of `ft` that inlined bindings, with each of
/// `ft`'s quantifiers renamed apart where a cell of its name that an
/// inlined binding brought would stand for it by name, as
/// [`under_quantifiers`] renames one a substituted type holds; where the
/// quantifier's image stands in no position (it is held through a bound),
/// the cells that would stand for it are renamed instead. `image` is the
/// walk's image of a cell of `ft`, `None` where it keeps the cell.
pub(super) fn keep_quantifiers(
    ft: &FnType,
    mut copy: FnType,
    mut image: impl FnMut(&TVar) -> Option<Type>,
) -> FnType {
    if ft.quantifiers.is_empty() {
        return copy;
    }
    let mut own: SmallVec<[(ArcStr, TVar); 2]> = SmallVec::new();
    ft.each_quantifier(|q, tv| own.push((q.clone(), tv.clone())));
    let mut picked: LPooled<AHashMap<ArcStr, TVar>> = LPooled::take();
    copy.collect_tvars(&mut picked);
    for (q, tv) in own {
        let addr = match &image(&tv) {
            None => tv.cell_addr(),
            Some(Type::TVar(img)) => img.cell_addr(),
            Some(_) => continue,
        };
        if picked.get(&q).is_none_or(|p| p.cell_addr() == addr) {
            continue;
        }
        let mut avoid: LPooled<AHashSet<ArcStr>> = LPooled::take();
        let mut seen: LPooled<AHashSet<usize>> = LPooled::take();
        copy.for_each_type(&mut |t| t.names_held(&mut avoid, &mut seen));
        avoid.extend(copy.quantifiers.iter().cloned());
        let name = name_apart(&q, |n| avoid.contains(n));
        let rename = |copy: &FnType, pick: &dyn Fn(&TVar) -> bool| {
            let mut memo = CopyMemo::default();
            copy.cow_walk(|t| t.renamed_cells(pick, &name, &mut memo))
        };
        copy = match rename(&copy, &|c| c.cell_addr() == addr) {
            Some(mut renamed) => {
                renamed.quantifiers = Arc::from_iter(
                    copy.quantifiers
                        .iter()
                        .map(|n| if *n == q { name.clone() } else { n.clone() }),
                );
                renamed
            }
            None => {
                rename(&copy, &|c| c.name == q && c.cell_addr() != addr).unwrap_or(copy)
            }
        };
    }
    copy
}

thread_local! {
    static PRINT_DEPTH: Cell<u32> = const { Cell::new(0) };
    static MESSAGE_DEPTH: Cell<u32> = const { Cell::new(0) };
    static SHOWN: RefCell<Shown> = RefCell::new(Shown::default());
    /// The cells of the [`HeldQuantifiers`] being printed.
    static HELD: RefCell<SmallVec<[usize; 4]>> = RefCell::new(SmallVec::new());
    /// The variables of the definitions whose bodies this thread checks.
    static DECLARED: RefCell<Declared> = RefCell::new(Declared::default());
}

/// The variables the definitions whose bodies a thread checks declare,
/// innermost first, each holding its cell rigid meanwhile: a cell merged
/// into one (a call's result, an inferred argument) is that variable,
/// whatever handle a message reaches it by, and prints under its name
/// ([`printed_name`]).
#[derive(Debug, Clone, Default)]
pub(crate) struct Declared(Option<Arc<DeclaredFrame>>);

#[derive(Debug)]
struct DeclaredFrame {
    vars: SmallVec<[TVar; 2]>,
    outer: Declared,
}

impl Declared {
    /// The variables of the definitions whose bodies this thread checks.
    pub(crate) fn current() -> Self {
        DECLARED.with_borrow(Self::clone)
    }

    /// `f`, naming the cells these variables declare by their names.
    pub(crate) fn printing<R>(&self, f: impl FnOnce() -> R) -> R {
        let _declared = Declaring::replace(self.clone());
        f()
    }

    /// Each variable of these whose cell is the open cell `tv` stands for,
    /// until `f` answers true; whether it did.
    fn each_of(&self, tv: &TVar, mut f: impl FnMut(&TVar) -> bool) -> bool {
        let Some(mut frame) = self.0.as_deref() else { return false };
        let Some(end) = tv.open_cell() else { return false };
        loop {
            for v in frame.vars.iter() {
                if v.open_cell().is_some_and(|c| c.same_cell(&end)) && f(v) {
                    return true;
                }
            }
            match frame.outer.0.as_deref() {
                Some(outer) => frame = outer,
                None => return false,
            }
        }
    }

    /// Each variable of these, innermost frame first.
    fn for_each(&self, mut f: impl FnMut(&TVar)) {
        let Some(mut frame) = self.0.as_deref() else { return };
        loop {
            for v in frame.vars.iter() {
                f(v)
            }
            match frame.outer.0.as_deref() {
                Some(outer) => frame = outer,
                None => return,
            }
        }
    }

    /// The name a variable of these declares the open cell `tv` stands for
    /// by, the least where two do.
    fn name_of(&self, tv: &TVar) -> Option<ArcStr> {
        let mut found: Option<ArcStr> = None;
        self.each_of(tv, |v| {
            if found.as_ref().is_none_or(|f| v.name < *f) {
                found = Some(v.name.clone())
            }
            false
        });
        found
    }
}

/// The variables a definition whose body this thread checks declares
/// ([`Declared`]) until this drops, which restores the enclosing ones.
#[must_use]
#[doc(hidden)]
pub struct Declaring(Declared);

impl Declaring {
    #[doc(hidden)]
    pub fn enter(vars: impl IntoIterator<Item = TVar>) -> Self {
        let vars: SmallVec<[TVar; 2]> = vars.into_iter().collect();
        let outer = Declared::current();
        match vars.is_empty() {
            true => Self(outer),
            false => {
                Self::replace(Declared(Some(Arc::new(DeclaredFrame { vars, outer }))))
            }
        }
    }

    fn replace(declared: Declared) -> Self {
        Self(DECLARED.replace(declared))
    }
}

impl Drop for Declaring {
    fn drop(&mut self) {
        DECLARED.set(mem::take(&mut self.0))
    }
}

/// What a refusal formatted after its check prints by as it stood when the
/// refusal was made: the quantifiers of its types no call picked (a
/// definition's own, read in its body, a `let rec`'s self-read, and one
/// instance's), which print where they occur though the definition's close
/// generalizes them, and the variables of the definitions being checked
/// ([`Declared`]), whose gates have closed by then. A type a tool shows
/// after the check holds the quantifiers of the definitions whose text it
/// is shown in ([`Self::resolving`]).
#[derive(Debug)]
pub struct HeldQuantifiers {
    held: SmallVec<[TVar; 2]>,
    declared: Declared,
}

impl HeldQuantifiers {
    pub(crate) fn of(types: [&Type; 2]) -> Self {
        let mut held = SmallVec::new();
        for t in types {
            t.each_quantifier(&mut |_, tv| {
                if let Some(c) = tv.open_cell()
                    && !c.level().is_generic()
                {
                    held.push(c)
                }
            })
        }
        Self { held, declared: Declared::current() }
    }

    /// `typ` resolved ([`Type::resolve_tvars`]), and what it prints by: the
    /// copies of the open cells of `held` it holds, each named by the name
    /// its handle in `held` carries when that is a declared name.
    pub fn resolving(typ: &Type, held: &[TVar]) -> (Type, Self) {
        let (typ, held) = typ.resolve_tvars_copying(held);
        let vars: SmallVec<[TVar; 2]> =
            held.iter().filter(|c| !c.name.starts_with('_')).cloned().collect();
        let declared = match vars.is_empty() {
            true => Declared::default(),
            false => Declared(Some(Arc::new(DeclaredFrame {
                vars,
                outer: Declared::default(),
            }))),
        };
        (typ, Self { held, declared })
    }

    /// The copies of the held cells the resolved type holds.
    pub fn cells(&self) -> &[TVar] {
        &self.held
    }

    /// `f`, printing as the types stood where they were made.
    pub fn printing<R>(&self, f: impl FnOnce() -> R) -> R {
        struct Truncate(usize);
        impl Drop for Truncate {
            fn drop(&mut self) {
                HELD.with_borrow_mut(|h| h.truncate(self.0))
            }
        }
        self.declared.printing(|| {
            if self.held.is_empty() {
                return f();
            }
            let _truncate = Truncate(HELD.with_borrow_mut(|h| {
                let len = h.len();
                h.extend(self.held.iter().map(TVar::cell_addr));
                len
            }));
            f()
        })
    }
}

/// The names one message gave its named cells where cells print as they
/// stand ([`crate::print_standing`]), from its outermost
/// [`crate::format_with_flags`] to that one's end ([`Message`]): a cell a
/// printing signature's header lists until that signature ends
/// ([`quantifiers_apart`]), any other until the message does
/// ([`printed_name`]).
#[derive(Default)]
struct Shown {
    names: AHashMap<usize, ArcStr>,
    /// The cells the message printed as what they hold ([`prints_held`]).
    held: AHashSet<usize>,
    /// The names of `names`, each one cell's.
    taken: AHashSet<ArcStr>,
    /// The name a declared variable's open cell printed under, by the
    /// cell's end: each handle a copy made of it prints under that one.
    declared: AHashMap<usize, ArcStr>,
    /// Every name the message showed a cell under, and every name a type
    /// it printed holds once `unwalked` is walked: a name numbered apart
    /// is none of them.
    used: AHashSet<ArcStr>,
    /// The types the message printed whose names `used` lacks.
    unwalked: SmallVec<[Type; 2]>,
    /// Whether the active [`Declared`] variables have reserved their names
    /// for their own cells in this message.
    reserved: bool,
    /// Counter for per-message numbering of generated cells (`_1`, `_2`, ...).
    gen_next: u32,
}

impl Shown {
    /// The capacity the tables keep from one message to the next.
    const KEPT: usize = 64;

    fn show(&mut self, addr: usize, name: ArcStr) {
        self.taken.insert(name.clone());
        self.used.insert(name.clone());
        self.names.insert(addr, name);
    }

    /// Reserve the names of [`Declared::current()`] for their own cells so
    /// a callee's copy numbers apart rather than the program's own variable.
    /// Under `StandingHeaders` alone (hover), only variables actually reached
    /// by `top` reserve their names so unrelated generic types keep theirs.
    fn reserve_declared(&mut self, top: &Type) {
        if self.reserved {
            return;
        }
        let deref = PRINT_FLAGS.get().contains(PrintFlag::DerefTVars);
        DECLARED.with_borrow(|d| {
            if d.0.is_none() {
                return;
            }
            self.reserved = true;
            let mut vars: SmallVec<[(TVar, usize); 4]> = SmallVec::new();
            d.for_each(|v| {
                if v.unwritten() || v.generated() {
                    return;
                }
                let Some(open) = v.open_cell() else { return };
                let end = open.cell_addr();
                if deref || top.reaches_cell(end) {
                    vars.push((v.clone(), end));
                }
            });
            for (v, _) in &vars {
                self.used.insert(v.name.clone());
            }
            for (v, end) in vars {
                let name = match self.declared.get(&end) {
                    Some(name) => name.clone(),
                    None => {
                        let raw = d.name_of(&v).unwrap_or_else(|| v.name.clone());
                        let name = self.free_name(&raw);
                        self.declared.insert(end, name.clone());
                        self.show(end, name.clone());
                        name
                    }
                };
                self.show(v.cell_addr(), name);
            }
        });
    }

    fn hide(&mut self, addr: usize) {
        if let Some(name) = self.names.remove(&addr) {
            self.taken.remove(&name);
        }
    }

    /// Next per-message generated name (`_1`, `_2`, ...), skipping any taken.
    fn next_generated(&mut self) -> ArcStr {
        loop {
            self.gen_next += 1;
            let name = ArcStr::from(format_compact!("_{}", self.gen_next).as_str());
            if !self.taken.contains(&name) && !self.used.contains(&name) {
                return name;
            }
        }
    }

    /// `name` unless a cell prints under it, then numbered apart.
    fn free_name(&mut self, name: &ArcStr) -> ArcStr {
        match self.taken.contains(name) {
            false => name.clone(),
            true => self.numbered_apart(name),
        }
    }

    /// `name` numbered apart from every name the message uses; a
    /// generated name as its short form, `_` and a number, which no
    /// generated name prints as.
    fn numbered_apart(&mut self, name: &ArcStr) -> ArcStr {
        let mut seen: LPooled<AHashSet<usize>> = LPooled::take();
        for t in self.unwalked.drain(..) {
            t.names_held(&mut self.used, &mut seen)
        }
        let taken = |n: &ArcStr| self.used.contains(n);
        match generated(name) {
            false => name_apart(name, taken),
            true => name_apart(&format_compact!("{}_", ShortName(name)), taken),
        }
    }

    fn clear(&mut self) {
        if self.names.capacity() > Self::KEPT
            || self.held.capacity() > Self::KEPT
            || self.used.capacity() > Self::KEPT
            || self.declared.capacity() > Self::KEPT
            || self.unwalked.capacity() > Self::KEPT
        {
            *self = Self::default()
        } else {
            self.names.clear();
            self.held.clear();
            self.taken.clear();
            self.declared.clear();
            self.used.clear();
            self.unwalked.clear();
            self.reserved = false;
            self.gen_next = 0;
        }
    }
}

/// A message being formatted ([`crate::format_with_flags`]). Until the
/// outermost one ends, each named cell its types show that no header
/// lists keeps one name ([`printed_name`]).
pub(crate) struct Message;

impl Message {
    pub(crate) fn enter() -> Self {
        MESSAGE_DEPTH.set(MESSAGE_DEPTH.get() + 1);
        Message
    }
}

impl Drop for Message {
    fn drop(&mut self) {
        let depth = MESSAGE_DEPTH.get() - 1;
        MESSAGE_DEPTH.set(depth);
        if depth == 0 {
            SHOWN.with_borrow_mut(|s| s.clear())
        }
    }
}

/// A type being printed as its cells stand ([`crate::print_standing`]).
pub(super) struct Printing;

impl Printing {
    /// `top` is the type being printed where no print encloses this one,
    /// walked for the names it holds only when a name numbers apart.
    pub(super) fn enter(top: impl FnOnce() -> Type) -> Option<Self> {
        if !crate::print_standing() {
            return None;
        }
        let depth = PRINT_DEPTH.get();
        if depth == 0 {
            let top = top();
            SHOWN.with_borrow_mut(|s| {
                s.reserve_declared(&top);
                s.unwalked.push(top);
            })
        }
        PRINT_DEPTH.set(depth + 1);
        Some(Printing)
    }
}

impl Drop for Printing {
    fn drop(&mut self) {
        PRINT_DEPTH.set(PRINT_DEPTH.get() - 1)
    }
}

/// The refusal note of a definition's declared variable needing bounds its
/// signature does not declare, formatted lazily inside the enclosing
/// refusal's message so cell names agree across the whole message.
pub(super) struct UndeclaredBound {
    var: TVar,
    own: SmallVec<[Type; 2]>,
    needs: SmallVec<[Type; 2]>,
}

impl UndeclaredBound {
    pub(super) fn new(var: &TVar, env: &Env, needs: &[&Type]) -> Self {
        let own: SmallVec<[Type; 2]> = var
            .cell_above()
            .into_iter()
            .filter(|own| {
                !matches!(own, Type::Any)
                    && !needs.iter().any(|c| c.implies(env, own).unwrap_or(false))
            })
            .collect();
        let needs = needs.iter().map(|c| (*c).clone()).collect();
        Self { var: var.clone(), own, needs }
    }
}

impl fmt::Display for UndeclaredBound {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        let raw_name = self.var.declared_name().unwrap_or_else(|| self.var.name.clone());
        let mut written_part = |t: &Type| {
            t.written_form(&mut |tv| {
                let n = tv.declared_name()?;
                (!crate::is_lowered(&n)).then(|| Type::TVar(TVar::empty_named(n)))
            })
        };
        let own_written: SmallVec<[Option<Type>; 2]> =
            self.own.iter().map(&mut written_part).collect();
        let needs_written: SmallVec<[Option<Type>; 2]> =
            self.needs.iter().map(&mut written_part).collect();
        let writable = own_written.iter().chain(&needs_written).all(Option::is_some);
        let fmt_written = |t: &Type| {
            let _flags =
                crate::Restore::replace(&PRINT_FLAGS, PrintFlag::ReplacePrims.into());
            format_compact!("{t}")
        };
        let fmt_fallback = |t: &Type| {
            crate::format_with_flags(
                PrintFlag::DerefTVars | PrintFlag::ReplacePrims,
                || format_compact!("{t}"),
            )
        };
        let mut within = CompactString::default();
        for (i, (orig, w)) in self.needs.iter().zip(&needs_written).enumerate() {
            if i > 0 {
                within.push_str(" + ");
            }
            let part = match w {
                Some(w) => fmt_written(w),
                None => fmt_fallback(orig),
            };
            within.push_str(&part);
        }
        let mut bound = CompactString::default();
        if writable {
            for w in own_written.iter().flatten() {
                bound.push_str(&fmt_written(w));
                bound.push_str(" + ");
            }
            bound.push_str(&within);
        }
        if crate::is_lowered(&raw_name) {
            let param = raw_name.strip_prefix('#').unwrap_or(&raw_name);
            write!(
                f,
                "the body needs `{param}` within {within}, which the signature does not \
                 declare"
            )?;
            if writable {
                let mut avoid: LPooled<AHashSet<ArcStr>> = LPooled::take();
                DECLARED.with_borrow(|d| {
                    d.for_each(|v| {
                        if !v.unwritten() {
                            avoid.insert(v.name.clone());
                        }
                    })
                });
                let mut seen: LPooled<AHashSet<usize>> = LPooled::take();
                for t in own_written.iter().chain(&needs_written).flatten() {
                    t.names_held(&mut avoid, &mut seen);
                }
                let a = arcstr::literal!("a");
                let var = match avoid.contains(&a) {
                    false => a,
                    true => name_apart("a", |n| avoid.contains(n)),
                };
                write!(f, ": write '{var}: {bound} |{param}: '{var}|")?;
            }
            return Ok(());
        }
        let shown = match crate::print_standing() {
            true => {
                let _printing = Printing::enter(|| Type::TVar(self.var.clone()));
                printed_name(&self.var)
            }
            false => raw_name,
        };
        write!(
            f,
            "the body needs '{} within {within}, which the signature does not declare",
            ShortName(&shown)
        )?;
        if writable {
            write!(f, ": write '{}: {bound}", ShortName(&shown))?;
        }
        Ok(())
    }
}

/// The name `tv` prints under where cells print as they stand
/// ([`crate::print_standing`]), else its own: the one a printing signature
/// gave the cell its header lists ([`quantifiers_apart`]), and for any
/// other named cell, the one a definition being checked declares it by
/// ([`TVar::declared_name`]), else its own, unless the message being
/// printed showed another cell under it, then numbered apart, so two
/// instances' cells of one declared or inferred variable read as two. The
/// handles of one declared variable's open cell share its name.
pub(super) fn printed_name(tv: &TVar) -> ArcStr {
    if !crate::print_standing() || PRINT_DEPTH.get() == 0 {
        return tv.name.clone();
    }
    let addr = tv.cell_addr();
    SHOWN.with_borrow_mut(|s| match s.names.get(&addr) {
        Some(name) => name.clone(),
        None if tv.unwritten() => tv.name.clone(),
        None => {
            let declared = tv.declared_name();
            let end = declared.as_ref().map(|_| tv.stands_for());
            let name = match end.and_then(|e| s.declared.get(&e)) {
                Some(name) => name.clone(),
                None => {
                    let name = match &declared {
                        None if tv.generated() => s.next_generated(),
                        _ => s.free_name(&declared.unwrap_or_else(|| tv.name.clone())),
                    };
                    if let Some(end) = end {
                        s.declared.insert(end, name.clone());
                    }
                    name
                }
            };
            s.show(addr, name.clone());
            name
        }
    })
}

/// Whether `tv`, whose cell holds a binding or lower bounds, prints as
/// what it holds rather than under a name: a generated variable does.
/// Where cells print as they stand ([`crate::print_standing`]) the first
/// handle of a cell the message prints decides for every other, so a
/// cell that a copy named after a callee's variable ([`TVar::named_as`])
/// never prints both bare and under that name.
fn prints_held(tv: &TVar) -> bool {
    if !crate::print_standing() || PRINT_DEPTH.get() == 0 {
        return tv.generated();
    }
    let addr = tv.cell_addr();
    SHOWN.with_borrow_mut(|s| {
        if s.held.contains(&addr) {
            return true;
        }
        if s.names.contains_key(&addr) {
            return false;
        }
        let held = tv.generated();
        if held {
            s.held.insert(addr);
        }
        held
    })
}

/// The cells a printing signature's header lists, hidden as it ends.
struct Listed(LPooled<Vec<usize>>);

impl Drop for Listed {
    fn drop(&mut self) {
        SHOWN.with_borrow_mut(|s| self.0.drain(..).for_each(|addr| s.hide(addr)))
    }
}

/// `f`, printing `ft`, with each quantifier `ft`'s header lists
/// ([`TVar::heads_a_printed_signature`]) printing under a name apart from
/// the other cells of its name `ft` holds and from every name the message
/// being printed shows another cell under, where cells print as they
/// stand ([`crate::print_standing`]).
pub(super) fn quantifiers_apart<R>(ft: &FnType, f: impl FnOnce() -> R) -> R {
    let Some(_printing) = Printing::enter(|| Type::Fn(Gc::new(ft.clone()))) else {
        return f();
    };
    if ft.quantifiers.is_empty() {
        return f();
    }
    let mut own: SmallVec<[(ArcStr, TVar); 2]> = SmallVec::new();
    ft.each_quantifier(|q, tv| {
        if tv.heads_a_printed_signature() {
            own.push((q.clone(), tv.clone()))
        }
    });
    if own.is_empty() {
        return f();
    }
    let mut listed = Listed(LPooled::take());
    for (q, tv) in own {
        let addr = tv.cell_addr();
        let mut seen: LPooled<AHashSet<usize>> = LPooled::take();
        let alone = ft
            .try_for_each_type(&mut |t| t.holds_other_cell(&q, addr, &mut seen))
            .is_continue();
        SHOWN.with_borrow_mut(|s| {
            if s.names.contains_key(&addr) {
                return;
            }
            let name = match alone && !s.taken.contains(&q) {
                true => q,
                false => s.numbered_apart(&q),
            };
            s.show(addr, name);
            listed.0.push(addr)
        })
    }
    f()
}

// Each walk below spells out only the arms whose policy differs from
// plain recursion (chiefly whether `Ref` params are walked); the rest
// routes through `Type::try_for_each_child` / `Type::cow_children`.
impl Type {
    // XCR gemini for gemini: [bug/critical] `Type::function_holds` returns `Ok(true)`
    // for any unbound `TVar` reached through a `Type::Ref` alias or forwarding chain
    // without checking sealed/rigid/skolem status or
    // `TVar::conjunct_implies(Bound::Function)`, and `Solving::relate_in` routes
    // `Bound::Function` via `!a.has_free()` straight to `self.hold` before
    // `Solving::of_declared`. Likewise, `Type::singleton_holds` omits
    // `conjunct_implies(Bound::Singleton)` for a single rigid/skolem variable (and
    // `UnionParts::same_member` still pushes into the dead, never-read
    // `UnionParts::same` field via `open_pairs`, collapsing `[Array<'a>, Array<'b>]`
    // for non-rigid/skolem variables), while `Type::one_number_holds`
    // (`UnionParts::count_rigid_numbers`), `UnionParts::rigid_apart`, and
    // `Type::may_be_error_past` check `TVar::is_rigid` only and ignore `Holds::skolems`
    // added in ti-18. This causes check-vs-build divergence on traits/interfaces/bodies
    // using `type Id<'x> = 'x` and lets `Holds::function` skolems bypass `Function`,
    // `Singleton`, `OneNumber`, and `NoError`. Thread a fixed-variable (`(sealed &&
    // tv.is_rigid()) || skolems.contains(..)`) check from `Holds::predicate` into all
    // four helpers (checking `conjunct_implies` on fixed open cells), delete dead
    // `UnionParts::same`/`open_pairs` collapsing, and guard `Solving::relate_in`'s
    // `Bound::Function` fast-path on `!a.has_unbound()` so rigid-bearing types fall
    // through to `of_declared`. probe:
    // design/review-2026-12-12/repro/t-tvar-a-function-holds-divergence.gx
    // (t-tvar-a-02)
    // 2026-12-13 gemini: Added RigidCheck to
    // function_holds/singleton_holds/one_number_holds/may_be_error and deleted dead
    // open_pairs/UnionParts::same; pinned in
    // lang::cr_types::function_holds_refuses_rigid_var_under_alias
    /// Whether `Function ⊇ self` holds as the type stands: a function
    /// type a generated call passes every argument of (no variadic, no
    /// defaulted label), through bindings and type references; an open
    /// cell is admitted, the terminal settle refuses it open.
    pub(crate) fn function_holds(
        &self,
        env: &Env,
        commit: bool,
        rigid: RigidCheck,
    ) -> Result<bool> {
        fn go(
            t: &Type,
            env: &Env,
            commit: bool,
            rigid: RigidCheck,
            seen: &mut SmallVec<[TypeDefId; 4]>,
        ) -> Result<bool> {
            ensure_sufficient(|| match t {
                Type::Fn(ft) => {
                    Ok(ft.vargs.is_none() && !ft.args.iter().any(|a| a.has_default()))
                }
                Type::TVar(tv) => match tv.binding() {
                    None if rigid.is_fixed(tv) => {
                        tv.conjunct_implies(env, &Type::Bound(Bound::Function))
                    }
                    None => Ok(true),
                    Some(b) => go(&b, env, commit, rigid, seen),
                },
                Type::App(c, x) => match Type::app_filled(c, x) {
                    Some(filled) => go(&filled, env, commit, rigid, seen),
                    None => Ok(false),
                },
                Type::Ref(tr) => {
                    if let Some(r) = tr.resolve_peek(env) {
                        let key = r.def_key();
                        if seen.contains(&key) {
                            return Ok(false);
                        }
                        seen.push(key);
                        let res = match t.lookup_ref_with(env, commit)? {
                            Some(e) => go(&e, env, commit, rigid, seen),
                            None => Ok(false),
                        };
                        seen.pop();
                        res
                    } else {
                        match t.lookup_ref_with(env, commit)? {
                            Some(e) => go(&e, env, commit, rigid, seen),
                            None => Ok(false),
                        }
                    }
                }
                _ => Ok(false),
            })
        }
        go(self, env, commit, rigid, &mut SmallVec::new())
    }

    /// Whether `Singleton ⊇ self` holds as the type stands: one type, not
    /// a union of several, a primitive set of several included; bound
    /// cells judged by their bindings, type references by their
    /// expansions. An open cell, alone or a member of a union, is
    /// admitted: a bind of a `Singleton` cell narrows the open members of
    /// its binding ([`Self::require_singleton`]); two rigid ones are not,
    /// since they can't be made one.
    pub(crate) fn singleton_holds(
        &self,
        env: &Env,
        commit: bool,
        rigid: RigidCheck,
    ) -> Result<bool> {
        let mut parts = UnionParts::new(Measure::Members);
        self.union_parts(Some((env, commit)), &mut parts)?;
        if parts.known > 1 || parts.rigid_apart().is_some() {
            return Ok(false);
        }
        if rigid != RigidCheck::None {
            let singleton = Type::Bound(Bound::Singleton);
            for (i, tv) in parts.open.iter().enumerate() {
                if !rigid.is_fixed(tv) || parts.open[..i].iter().any(|o| o.same_cell(tv))
                {
                    continue;
                }
                if !tv.conjunct_implies(env, &singleton)? {
                    return Ok(false);
                }
            }
        }
        Ok(true)
    }

    /// Whether `OneNumber ⊇ self` holds as the type stands: at most one
    /// numeric type among its members, read as [`Self::singleton_holds`]
    /// reads them. Against a fixed signature (`rigid`) a rigid open
    /// member counts as the numeric types its caller may pick
    /// ([`UnionParts::count_rigid_numbers`]).
    pub(crate) fn one_number_holds(
        &self,
        env: &Env,
        commit: bool,
        rigid: RigidCheck,
    ) -> Result<bool> {
        let mut parts = UnionParts::new(Measure::Numbers);
        self.union_parts(Some((env, commit)), &mut parts)?;
        if rigid != RigidCheck::None {
            parts.count_rigid_numbers(env, rigid)?
        }
        Ok(parts.known <= 1)
    }

    /// Whether a value of `self` may be an error as the type stands: a
    /// member is an `Error`, holds the primitive `error` or is `Any`.
    /// `NoError ⊇ self` is its negation; an open member may be anything
    /// its own conjuncts admit and is not counted, but against a fixed
    /// signature (`rigid`) a rigid one is its caller's pick: an error
    /// unless one of its conjuncts implies `NoError`.
    pub(crate) fn may_be_error(
        &self,
        env: &Env,
        commit: bool,
        rigid: RigidCheck,
    ) -> Result<bool> {
        self.may_be_error_past(env, (commit, rigid), &mut LPooled::take())
    }

    /// [`Self::may_be_error`], each name expanded once a walk: one met
    /// again was found to hold no error, or the walk would have ended.
    fn may_be_error_past(
        &self,
        env: &Env,
        (commit, rigid): (bool, RigidCheck),
        named: &mut LPooled<Vec<RefKey>>,
    ) -> Result<bool> {
        ensure_sufficient(|| match self {
            Type::Error(_) | Type::Any => Ok(true),
            Type::Primitive(p) => Ok(p.contains(netidx_value::Typ::Error)),
            Type::Set(ts) => {
                for t in ts.iter() {
                    if t.may_be_error_past(env, (commit, rigid), named)? {
                        return Ok(true);
                    }
                }
                Ok(false)
            }
            Type::TVar(tv) => match tv.binding() {
                Some(b) => b.may_be_error_past(env, (commit, rigid), named),
                None if rigid.is_fixed(tv) => {
                    Ok(!tv.conjunct_implies(env, &Type::Bound(Bound::NoError))?)
                }
                None => Ok(false),
            },
            Type::App(c, x) => match Type::app_filled(c, x) {
                Some(filled) => filled.may_be_error_past(env, (commit, rigid), named),
                None => Ok(false),
            },
            Type::Ref(tr) => {
                if let Some(r) = tr.resolve_peek(env) {
                    let k = (r.def_key(), tr.params.clone());
                    if named.contains(&k) {
                        return Ok(false);
                    }
                    named.push(k)
                }
                #[cfg(test)]
                MAY_BE_ERROR_NAMES.with(|n| n.set(n.get() + 1));
                match self.lookup_ref_with(env, commit)? {
                    Some(t) => t.may_be_error_past(env, (commit, rigid), named),
                    None => Ok(true),
                }
            }
            _ => Ok(false),
        })
    }

    /// The members of `self` read as a union into `parts`; a type
    /// reference counts as one member without `env`.
    fn union_parts(
        &self,
        env: Option<(&Env, bool)>,
        parts: &mut UnionParts,
    ) -> Result<()> {
        ensure_sufficient(|| match self {
            Type::Bottom => Ok(()),
            Type::Set(ts) => ts.iter().try_for_each(|t| t.union_parts(env, parts)),
            Type::TVar(tv) => match tv.binding() {
                None => Ok(parts.open.push(tv.clone())),
                Some(b) => b.union_parts(env, parts),
            },
            Type::App(c, x) => match Type::app_filled(c, x) {
                Some(filled) => filled.union_parts(env, parts),
                None => Ok(parts.member(self)),
            },
            Type::Ref(_) if let Some((env, commit)) = env => {
                match self.lookup_ref_with(env, commit)? {
                    Some(t) => t.union_parts(Some((env, commit)), parts),
                    None => Ok(parts.member(self)),
                }
            }
            t => Ok(parts.member(t)),
        })
    }

    /// Bind each open cell of `self` to the part of `row` at its
    /// position: `self` an expression's type as an instance compiled it,
    /// `row` the same expression's type as its definition's check left
    /// it, read through the instance's cell map. Where the two differ in
    /// shape the instance's own knowledge stands. False when an open cell
    /// of `self` found no part of `row` to take.
    pub fn take_row(&self, row: &Type) -> bool {
        self.take_row_with(row, true)
    }

    /// Shared walk behind [`Self::take_row`] (`lenient: true`, letting the
    /// instance's own knowledge stand on shape/length mismatch and reading an
    /// open row cell through its single lower bound) and [`super::bounds::take`]
    /// (`lenient: false`, requiring matching structure lengths).
    pub(super) fn take_row_with(&self, row: &Type, lenient: bool) -> bool {
        let mut seen: LPooled<AHashMap<(usize, usize), bool>> = LPooled::take();
        self.take_row_at(row, lenient, &mut seen)
    }

    /// A shared pair of nodes is taken once: what its first visit bound
    /// stands, so the walk is linear in a DAG, not in its paths.
    fn take_row_at(
        &self,
        row: &Type,
        lenient: bool,
        seen: &mut AHashMap<(usize, usize), bool>,
    ) -> bool {
        ensure_sufficient(|| {
            let key = super::node_addr(self).zip(super::node_addr(row));
            if let Some(r) = key.and_then(|k| seen.get(&k)) {
                return *r;
            }
            let r = self.take_row_inner(row, lenient, seen);
            if let Some(k) = key {
                seen.insert(k, r);
            }
            r
        })
    }

    fn take_row_inner(
        &self,
        row: &Type,
        lenient: bool,
        seen: &mut AHashMap<(usize, usize), bool>,
    ) -> bool {
        let each =
            |a: &[Type], b: &[Type], seen: &mut AHashMap<(usize, usize), bool>| match a
                .len()
                == b.len()
            {
                true => a
                    .iter()
                    .zip(b)
                    .fold(true, |ok, (a, b)| a.take_row_at(b, lenient, seen) & ok),
                false => lenient && !self.has_unbound(),
            };
        match (self, row) {
            (Type::TVar(tv), row) => match tv.binding() {
                Some(b) => b.take_row_at(row, lenient, seen),
                None => match row {
                    Type::TVar(r) if r.cell_addr() == tv.cell_addr() => true,
                    // XCR gemini for gemini: [bug/critical] `Type::take_row_inner` gates
                    // its occurs check `would_cycle_inner(&tv.cell(), row)` on
                    // `lenient`, so `bounds::take` (`lenient = false`) blindly installs
                    // cyclic `TCell::binding` links, while `judge_default`
                    // (`node::lambda`) discards the `bool` returned by `bounds::take`.
                    // Together with `CycleWalk::parts` omitting `a.kind.own_default()`,
                    // a self-referential labeled default such as `let rec f = |#d = f,
                    // x| x; f(1)` binds the default cell directly to `f`'s own
                    // `FnType`, causing infinite recursion and a `stacker` mmap OOM
                    // panic during `--check` and `--expand`. Run
                    // `would_cycle_inner(&tv.cell(), row)` unconditionally in
                    // `Type::take_row_inner` (alongside fixing `CycleWalk::parts` to
                    // walk `own_default()`), and have `judge_default` return an
                    // infinite-type error when `bounds::take` returns `false`. probe:
                    // design/review-2026-12-12/repro/t-tvar-b-cyclic-default-crash.gx
                    // (t-tvar-b-01)
                    // 2026-12-13 gemini: Ran occurs check unconditionally in
                    // take_row_inner and returned InfiniteType in judge_default when
                    // bounds::take returns false; pinned in
                    // typ::tests::take_row_refuses_cyclic_binding_unconditionally and
                    // lang::cr_types::cyclic_labeled_default_refused_without_crash
                    row if would_cycle_inner(&tv.cell(), row) => false,
                    row => {
                        if lenient {
                            tv.bind(row.clone());
                        } else {
                            tv.cell().write().set_binding(Some(row.clone()));
                        }
                        true
                    }
                },
            },
            (t, Type::TVar(r)) => match r.binding() {
                Some(b) => t.take_row_at(&b, lenient, seen),
                None if lenient => match &r.cell_lower()[..] {
                    [lower] => t.take_row_at(lower, lenient, seen),
                    _ => !t.has_unbound(),
                },
                None => !t.has_unbound(),
            },
            (Type::App(c, x), Type::App(d, y)) => {
                c.take_row_at(d, lenient, seen) & x.take_row_at(y, lenient, seen)
            }
            (Type::App(c, x), row) => match Type::app_filled(c, x) {
                Some(filled) => filled.take_row_at(row, lenient, seen),
                None => {
                    let parts = row.decompose().or_else(|| match row {
                        Type::Ref(tr) if tr.params.is_empty() => {
                            tr.resolved().and_then(|def| def.typ.decompose())
                        }
                        _ => None,
                    });
                    match parts {
                        Some((d, y)) => {
                            c.take_row_at(&d, lenient, seen)
                                & x.take_row_at(&y, lenient, seen)
                        }
                        None => !self.has_unbound(),
                    }
                }
            },
            (t, Type::App(d, y)) => match Type::app_filled(d, y) {
                Some(filled) => t.take_row_at(&filled, lenient, seen),
                None => match t.decompose() {
                    Some((c, x)) => {
                        c.take_row_at(d, lenient, seen) & x.take_row_at(y, lenient, seen)
                    }
                    None => !t.has_unbound(),
                },
            },
            (Type::Set(a), Type::Set(b)) | (Type::Tuple(a), Type::Tuple(b)) => {
                each(a, b, seen)
            }
            (Type::Variant(ta, a, _), Type::Variant(tb, b, _))
                if !lenient || ta == tb =>
            {
                each(a, b, seen)
            }
            (Type::Array(a), Type::Array(b))
            | (Type::List(a), Type::List(b))
            | (Type::Error(a), Type::Error(b)) => a.take_row_at(b, lenient, seen),
            (Type::ByRef(m0, a), Type::ByRef(m1, b)) if !lenient || m0 == m1 => {
                a.take_row_at(b, lenient, seen)
            }
            (Type::Struct(a), Type::Struct(b))
                if !lenient
                    || (a.len() == b.len()
                        && a.iter().zip(b.iter()).all(|(a, b)| a.0 == b.0)) =>
            {
                if a.len() != b.len() {
                    return false;
                }
                a.iter().zip(b.iter()).fold(true, |ok, ((_, a, _), (_, b, _))| {
                    a.take_row_at(b, lenient, seen) & ok
                })
            }
            (Type::Map(a), Type::Map(b)) => {
                a.key.take_row_at(&b.key, lenient, seen)
                    & a.value.take_row_at(&b.value, lenient, seen)
            }
            (
                Type::Abstract { id: ia, params: a },
                Type::Abstract { id: ib, params: b },
            ) if !lenient || ia == ib => each(a, b, seen),
            (Type::Ref(a), Type::Ref(b)) if !lenient || a.name == b.name => {
                a.fill_as(b);
                each(&a.params, &b.params, seen)
            }
            (Type::Fn(f), Type::Fn(g))
                if !lenient
                    || (f.args.len() == g.args.len()
                        && f.vargs.is_some() == g.vargs.is_some()) =>
            {
                if f.args.len() != g.args.len() || f.vargs.is_some() != g.vargs.is_some()
                {
                    return false;
                }
                let args = f.args.iter().zip(g.args.iter());
                let ok = args.fold(true, |ok, (a, b)| {
                    let default = match (a.kind.own_default(), b.kind.own_default()) {
                        (Some(x), Some(y)) => x.take_row_at(y, lenient, seen),
                        _ => true,
                    };
                    a.typ.take_row_at(&b.typ, lenient, seen) & default & ok
                });
                let vargs = match (&f.vargs, &g.vargs) {
                    (Some(a), Some(b)) => a.take_row_at(b, lenient, seen),
                    _ => true,
                };
                ok & vargs
                    & f.rtype.take_row_at(&g.rtype, lenient, seen)
                    & f.throws.take_row_at(&g.throws, lenient, seen)
            }
            (t, _) => !t.has_unbound(),
        }
    }

    /// The non-union members `self` expands to: bound tvars dereferenced,
    /// typedef references expanded once each, unions flattened. An unbound
    /// tvar contributes none.
    pub fn union_members(&self, env: &Env, out: &mut SmallVec<[Type; 8]>) -> Result<()> {
        self.union_members_open(env, out).map(|_| ())
    }

    /// [`Self::union_members`], and whether an unbound tvar was among them.
    pub fn union_members_open(
        &self,
        env: &Env,
        out: &mut SmallVec<[Type; 8]>,
    ) -> Result<bool> {
        let mut open = false;
        self.union_members_with(env, out, &mut |_| open = true)?;
        Ok(open)
    }

    /// [`Self::union_members`], handing each unbound tvar among them to `open`.
    pub fn union_members_with(
        &self,
        env: &Env,
        out: &mut SmallVec<[Type; 8]>,
        open: &mut dyn FnMut(&TVar),
    ) -> Result<()> {
        self.union_members_stopping(env, out, &|_| false, &|_| None, open)
    }

    /// [`Self::union_members_with`], where a tvar `stop` takes is handed to
    /// `open` as it stands, bound or not, and one `held` reads is that binding.
    pub(crate) fn union_members_stopping(
        &self,
        env: &Env,
        out: &mut SmallVec<[Type; 8]>,
        stop: &dyn Fn(&TVar) -> bool,
        held: &dyn Fn(&TVar) -> Option<Type>,
        open: &mut dyn FnMut(&TVar),
    ) -> Result<()> {
        fn go(
            env: &Env,
            t: &Type,
            out: &mut SmallVec<[Type; 8]>,
            unfolded: &mut super::Unfolded,
            stop: &dyn Fn(&TVar) -> bool,
            held: &dyn Fn(&TVar) -> Option<Type>,
            open: &mut dyn FnMut(&TVar),
        ) -> Result<()> {
            if let Type::TVar(tv) = t {
                if stop(tv) {
                    open(tv);
                    return Ok(());
                }
                if let Some(b) = held(tv) {
                    return go(env, &b, out, unfolded, stop, held, open);
                }
            }
            ensure_sufficient(|| match t.deref_cloned() {
                None => {
                    if let Type::TVar(tv) = t {
                        open(tv)
                    }
                    Ok(())
                }
                Some(t) => match &t {
                    Type::Set(ts) => ts
                        .iter()
                        .try_for_each(|t| go(env, t, out, unfolded, stop, held, open)),
                    Type::Ref(tr) => {
                        tr.resolve_in(env);
                        match unfolded.first(&t) {
                            true => go(
                                env,
                                &t.lookup_ref(env)?,
                                out,
                                unfolded,
                                stop,
                                held,
                                open,
                            ),
                            false => Ok(()),
                        }
                    }
                    _ => {
                        out.push(t);
                        Ok(())
                    }
                },
            })
        }
        go(env, self, out, &mut super::Unfolded::default(), stop, held, open)
    }

    /// Whether `self` is concrete now: no open cell, and `Concrete ⊇ self`
    /// holds. The type a run-time read may cast to.
    pub fn is_concrete(&self, env: &Env) -> bool {
        !self.has_unbound() && self.concrete_holds(env)
    }

    /// Drop the conjuncts of every open cell the type reaches: for a
    /// copy the caller owns ([`Self::reset_tvars`]), whose heads unify
    /// whatever their bounds say.
    pub(crate) fn drop_bounds(&self) {
        ensure_sufficient(|| match self {
            Type::TVar(tv) => match tv.binding() {
                Some(b) => b.drop_bounds(),
                None => {
                    let cell = tv.cell();
                    cell.write().above.set([], []);
                }
            },
            Type::Fn(ft) => ft.for_each_part(&mut |t, _| t.drop_bounds()),
            t => t.for_each_child(&mut |c| c.drop_bounds()),
        })
    }

    /// Claim every cell `self` reaches, through bindings, for `level`
    /// ([`TVar::claim`]), a generic one included, but a nested fn type's
    /// own quantifiers: the type of a binding something writes, whose
    /// writers share its one instance.
    #[doc(hidden)]
    pub fn claim_free(&self, level: Level) {
        fn go(
            t: &Type,
            level: Level,
            quantified: &mut SmallVec<[ArcStr; 4]>,
            seen: &mut AHashSet<usize>,
        ) {
            ensure_sufficient(|| match t {
                Type::TVar(tv) => {
                    if !quantified.contains(&tv.name) && seen.insert(tv.cell_addr()) {
                        tv.claim(level);
                        if let Some(b) = tv.binding() {
                            go(&b, level, quantified, seen)
                        }
                    }
                }
                t if node_addr(t).is_some_and(|n| !seen.insert(n)) => (),
                Type::Fn(ft) => {
                    let outer = quantified.len();
                    quantified.extend(ft.quantifiers.iter().cloned());
                    ft.for_each_type(&mut |t| go(t, level, quantified, seen));
                    quantified.truncate(outer);
                }
                t => t.for_each_child(&mut |c| go(c, level, quantified, seen)),
            })
        }
        go(self, level, &mut SmallVec::new(), &mut LPooled::take())
    }

    /// This type with the cell at `addr` replaced by `with`, bound cells
    /// looked through; `None` where it holds none such.
    fn with_cell_as(&self, addr: usize, with: &Type) -> Option<Type> {
        fn go(t: &Type, addr: usize, with: &Type) -> Option<Type> {
            ensure_sufficient(|| match t {
                Type::TVar(tv) if tv.cell_addr() == addr => Some(with.clone()),
                Type::TVar(tv) => tv.binding().and_then(|b| go(&b, addr, with)),
                t => t.cow_children(&mut |c| go(c, addr, with)),
            })
        }
        go(self, addr, with)
    }

    /// Whether the cell at `addr` ([`ForeignWrite`]) is one of this type's,
    /// or one a cell it holds is bound to reaches.
    pub(super) fn reaches_cell(&self, addr: usize) -> bool {
        fn go(t: &Type, addr: usize, seen: &mut AHashSet<usize>) -> bool {
            ensure_sufficient(|| match t {
                // an open cell reaches what flows into it
                Type::TVar(tv) => {
                    let cell = tv.cell_addr();
                    cell == addr
                        || (seen.insert(cell)
                            && match tv.binding() {
                                Some(b) => go(&b, addr, seen),
                                None => tv.cell_lower().iter().any(|l| go(l, addr, seen)),
                            })
                }
                t if node_addr(t).is_some_and(|n| !seen.insert(n)) => false,
                t => t
                    .try_for_each_child(&mut |c| match go(c, addr, seen) {
                        true => ControlFlow::Break(()),
                        false => ControlFlow::Continue(()),
                    })
                    .is_break(),
            })
        }
        go(self, addr, &mut LPooled::take())
    }

    pub fn collect_tvars(&self, known: &mut AHashMap<ArcStr, TVar>) {
        self.collect_tvars_seen(known, &mut TVarsSeen::take())
    }

    /// [`Self::collect_tvars`], each shared node (`seen`) walked once.
    pub(super) fn collect_tvars_seen(
        &self,
        known: &mut AHashMap<ArcStr, TVar>,
        seen: &mut TVarsSeen,
    ) {
        #[cfg(test)]
        super::fntyp::TVAR_WALK_STEPS.with(|c| c.set(c.get() + 1));
        if let Some(n) = node_addr(self)
            && seen.nodes.insert(n, self.clone()).is_some()
        {
            return;
        }
        ensure_sufficient(|| match self {
            Type::TVar(tv) => {
                known.entry(tv.name.clone()).or_insert_with(|| tv.clone());
            }
            // a nested fn type's own quantifiers are its own, whatever an
            // enclosing signature names alike; a node it shares with the
            // outside names them there, so it is walked apart
            Type::Fn(ft) if !ft.quantifiers.is_empty() => {
                super::fntyp::free_cells(ft, known)
            }
            Type::Fn(ft) => ft.collect_tvars_seen(known, seen),
            t => t.for_each_child(&mut |c| c.collect_tvars_seen(known, seen)),
        })
    }

    /// Every variable name `self` holds, bound or free: its cells', their
    /// conjuncts', lower bounds' and bindings', and its function types'
    /// quantifiers. Each cell and shared node (`seen`) is walked once.
    fn names_held(&self, out: &mut AHashSet<ArcStr>, seen: &mut AHashSet<usize>) {
        ensure_sufficient(|| match self {
            Type::TVar(tv) => {
                out.insert(tv.name.clone());
                if seen.insert(tv.cell_addr()) {
                    for t in tv.cell_above().iter().chain(tv.cell_lower().iter()) {
                        t.names_held(out, seen)
                    }
                    if let Some(b) = tv.binding() {
                        b.names_held(out, seen)
                    }
                }
            }
            t if node_addr(t).is_some_and(|n| !seen.insert(n)) => (),
            Type::Fn(ft) => {
                out.extend(ft.quantifiers.iter().cloned());
                ft.for_each_type(&mut |t| t.names_held(out, seen))
            }
            t => t.for_each_child(&mut |c| c.names_held(out, seen)),
        })
    }

    /// Whether a cell named `q` other than the one at `addr` is held,
    /// through bindings and bounds.
    fn holds_other_cell(
        &self,
        q: &ArcStr,
        addr: usize,
        seen: &mut AHashSet<usize>,
    ) -> ControlFlow<()> {
        ensure_sufficient(|| match self {
            Type::TVar(tv) => {
                if tv.name == *q && tv.cell_addr() != addr {
                    return ControlFlow::Break(());
                }
                if seen.insert(tv.cell_addr()) {
                    for t in tv.cell_above().iter().chain(tv.cell_lower().iter()) {
                        t.holds_other_cell(q, addr, seen)?
                    }
                    if let Some(b) = tv.binding() {
                        b.holds_other_cell(q, addr, seen)?
                    }
                }
                ControlFlow::Continue(())
            }
            t if node_addr(t).is_some_and(|n| !seen.insert(n)) => {
                ControlFlow::Continue(())
            }
            Type::Fn(ft) if ft.quantifiers.contains(q) => ControlFlow::Continue(()),
            t => t.try_for_each_child(&mut |c| c.holds_other_cell(q, addr, seen)),
        })
    }

    /// Self with each occurrence of a cell `pick` takes named `name`, its
    /// function types' included; `None` where none occurs. Each shared
    /// node (`memo`) is rebuilt once.
    pub(super) fn renamed_cells(
        &self,
        pick: &dyn Fn(&TVar) -> bool,
        name: &ArcStr,
        memo: &mut CopyMemo,
    ) -> Option<Type> {
        ensure_sufficient(|| match self {
            Type::TVar(tv) => pick(tv).then(|| Type::TVar(tv.renamed(name.clone()))),
            Type::Fn(ft) => once(self, memo, |memo| {
                ft.cow_walk(|t| t.renamed_cells(pick, name, memo))
                    .map(|f| Type::Fn(Gc::new(f)))
            }),
            t => once(t, memo, |memo| {
                t.cow_children(&mut |c| c.renamed_cells(pick, name, memo))
            }),
        })
    }

    /// [`Self::collect_tvars`] over positions alone: a nested signature's
    /// cells by its own positions, never its conjuncts, each shared node
    /// (`seen`) walked once, so the walk is linear in the type.
    pub(crate) fn collect_position_tvars(
        &self,
        known: &mut AHashMap<ArcStr, TVar>,
        seen: &mut AHashSet<usize>,
    ) {
        #[cfg(test)]
        super::fntyp::TVAR_WALK_STEPS.with(|c| c.set(c.get() + 1));
        if let Some(n) = node_addr(self)
            && !seen.insert(n)
        {
            return;
        }
        ensure_sufficient(|| match self {
            Type::TVar(tv) => {
                known.entry(tv.name.clone()).or_insert_with(|| tv.clone());
            }
            Type::Fn(ft) => {
                let mut inner: LPooled<AHashMap<ArcStr, TVar>> = LPooled::take();
                super::fntyp::position_cells(ft, &mut inner);
                for (name, tv) in inner.drain() {
                    if !ft.quantifiers.contains(&name) {
                        known.entry(name).or_insert(tv);
                    }
                }
            }
            t => t.for_each_child(&mut |c| c.collect_position_tvars(known, seen)),
        })
    }

    fn check_parts_declared(&self, declared: &AHashSet<ArcStr>) -> Result<()> {
        match self.try_for_each_child(&mut |c| match c.check_tvars_declared(declared) {
            Ok(()) => ControlFlow::Continue(()),
            Err(e) => ControlFlow::Break(e),
        }) {
            ControlFlow::Continue(()) => Ok(()),
            ControlFlow::Break(e) => Err(e),
        }
    }

    pub fn check_tvars_declared(&self, declared: &AHashSet<ArcStr>) -> Result<()> {
        ensure_sufficient(|| match self {
            Type::TVar(tv) => {
                if !declared.contains(&tv.name) {
                    bail!("undeclared type variable '{}'", tv.name)
                } else {
                    Ok(())
                }
            }
            // a fn type's own quantifiers are declared within it
            Type::Fn(ft) if !ft.quantifiers.is_empty() => {
                let mut inner: LPooled<AHashSet<ArcStr>> = LPooled::take();
                inner.extend(declared.iter().cloned());
                inner.extend(ft.quantifiers.iter().cloned());
                Type::Fn(ft.clone()).check_parts_declared(&inner)
            }
            t => t.check_parts_declared(declared),
        })
    }

    /// An open cell anywhere beneath, through bindings: a cell bound to
    /// an open cell is open. `Ref` params are walked (`Alias<'b>` with
    /// 'b open is open), expansions are not.
    pub fn has_unbound(&self) -> bool {
        self.open_beneath(&|_| true)
    }

    /// The lower bounds of the open cell `self` ends in, if it is one.
    pub fn open_lower(&self) -> SmallVec<[Type; 1]> {
        match self {
            Type::TVar(tv) => tv.open_cell().map(|c| c.cell_lower()).unwrap_or_default(),
            _ => SmallVec::new(),
        }
    }

    /// [`Self::has_unbound`] less the rigid cells: a declared variable in
    /// its own body never binds, so it stands as a constant.
    pub fn has_free(&self) -> bool {
        self.open_beneath(&|tv| !tv.is_rigid())
    }

    /// [`Self::has_free`] outside every function type.
    pub fn has_free_in_data(&self) -> bool {
        self.open_beneath_in(true, &|tv| !tv.is_rigid())
    }

    /// [`Self::has_unbound`] outside every function type.
    pub(crate) fn has_unbound_in_data(&self) -> bool {
        self.open_beneath_in(true, &|_| true)
    }

    /// The first open cell `counts` beneath, through bindings.
    pub fn first_open(&self, counts: &dyn Fn(&TVar) -> bool) -> Option<TVar> {
        let found = std::cell::RefCell::new(None);
        self.open_beneath(&|tv| match counts(tv) {
            false => false,
            true => {
                *found.borrow_mut() = Some(tv.clone());
                true
            }
        });
        found.into_inner()
    }

    /// An open cell held rigid anywhere beneath, through bindings.
    pub fn has_rigid(&self) -> bool {
        self.open_beneath(&|tv| tv.is_rigid())
    }

    /// An open cell `counts` anywhere beneath, through bindings.
    fn open_beneath(&self, counts: &dyn Fn(&TVar) -> bool) -> bool {
        self.open_beneath_in(false, counts)
    }

    /// An open cell `counts` beneath, through bindings, outside every
    /// function type where `data`.
    fn open_beneath_in(&self, data: bool, counts: &dyn Fn(&TVar) -> bool) -> bool {
        fn go(
            t: &Type,
            data: bool,
            counts: &dyn Fn(&TVar) -> bool,
            seen: &mut AHashSet<usize>,
        ) -> bool {
            ensure_sufficient(|| match t {
                Type::TVar(tv) => {
                    seen.insert(tv.cell_addr())
                        && !tv.ground_now()
                        && match tv.binding() {
                            Some(b) => go(&b, data, counts, seen),
                            None => counts(tv),
                        }
                }
                Type::Fn(_) if data => false,
                t if node_addr(t).is_some_and(|n| !seen.insert(n)) => false,
                t => t
                    .try_for_each_child(&mut |c| {
                        if go(c, data, counts, seen) {
                            ControlFlow::Break(())
                        } else {
                            ControlFlow::Continue(())
                        }
                    })
                    .is_break(),
            })
        }
        go(self, data, counts, &mut LPooled::take())
    }

    /// `self ⊇ pred` for a pattern's predicate over what reaches it: over
    /// a union, by member ([`Self::narrow_per_member`]). Whether some
    /// member, or `self`, contains it.
    pub fn narrow_pattern(&self, env: &Env, pred: &Type) -> Result<bool> {
        self.narrow_pattern_in(env, pred, pred, &mut Narrowing::new())
    }

    fn narrow_pattern_in(
        &self,
        env: &Env,
        pred: &Type,
        orig: &Type,
        walk: &mut Narrowing,
    ) -> Result<bool> {
        ensure_sufficient(|| {
            if let Some(k) = walk.key(self, pred) {
                if walk.held.contains(k) {
                    return Ok(true);
                }
                if walk.failed.contains(k) {
                    return Ok(false);
                }
                let pair = walk.pair(env, self, pred);
                let depth = walk.open.len();
                if let Some(&at) = walk.open.get(&pair) {
                    walk.assumed = walk.assumed.min(at);
                    return Ok(true);
                }
                walk.open.insert(pair, depth);
                let outer = mem::replace(&mut walk.assumed, usize::MAX);
                let r = self.narrow_pattern_inner(env, pred, orig, walk);
                walk.open.remove(&pair);
                let assumed = mem::replace(&mut walk.assumed, outer);
                if assumed < depth {
                    walk.assumed = walk.assumed.min(assumed)
                }
                let r = r?;
                match r {
                    true if assumed < depth => (),
                    true => walk.held.insert(k, self, pred),
                    false => walk.failed.insert(k, self, pred),
                }
                return Ok(r);
            }
            let Some(ok) = orig.node_key().filter(|_| !walk.open(self)) else {
                return self.narrow_pattern_inner(env, pred, orig, walk);
            };
            let scrut_id = walk.refs.param_id(self, env);
            let okey = (scrut_id, ok);
            if walk.outcomes_open.get().is_some_and(|s| s.contains(&okey)) {
                return self.narrow_pattern_inner(env, pred, orig, walk);
            }
            let mut orig_cells: SmallVec<[usize; 4]> = SmallVec::new();
            let mut pred_cells: SmallVec<[TVar; 4]> = SmallVec::new();
            let fresh = fresh_image(orig, pred, walk, &mut orig_cells, &mut pred_cells);
            if fresh
                && let Some(hit) = walk.outcomes.get().and_then(|m| m.get(&okey))
                && hit.orig_cells == orig_cells
            {
                let held = hit.held;
                let bindings = hit.bindings.clone();
                for (cell, (bound, facts)) in pred_cells.iter().zip(bindings) {
                    if let Some(b) = bound {
                        cell.bind(b);
                    }
                    if !facts.is_empty() {
                        let cell_ref = cell.cell();
                        let mut c = cell_ref.write();
                        if decided(&c) {
                            c.facts |= facts;
                        }
                    }
                }
                return Ok(held);
            }
            if !fresh {
                return self.narrow_pattern_inner(env, pred, orig, walk);
            }
            let pre: SmallVec<[(usize, BitFlags<CellFact>); 4]> = pred_cells
                .iter()
                .map(|c| {
                    let cell = c.cell();
                    let r = cell.read();
                    (r.above.all().len(), r.facts)
                })
                .collect();
            walk.outcomes_open.get_mut().insert(okey);
            let r = self.narrow_pattern_inner(env, pred, orig, walk);
            walk.outcomes_open.get_mut().remove(&okey);
            let r = r?;
            let mut bindings: SmallVec<[(Option<Type>, BitFlags<CellFact>); 4]> =
                SmallVec::with_capacity(pred_cells.len());
            let mut cacheable = true;
            for (cell, &(above_len, pre_facts)) in pred_cells.iter().zip(pre.iter()) {
                let (binding, lower_empty, cur_above, cur_facts) = {
                    let c = cell.cell();
                    let r = c.read();
                    (r.binding.clone(), r.lower.is_empty(), r.above.all().len(), r.facts)
                };
                match binding {
                    Some(b) if !walk.open(&b) => {
                        bindings.push((Some(b), cur_facts & !pre_facts))
                    }
                    None if lower_empty
                        && cur_above == above_len
                        && cur_facts == pre_facts =>
                    {
                        bindings.push((None, BitFlags::empty()))
                    }
                    _ => {
                        cacheable = false;
                        break;
                    }
                }
            }
            if cacheable {
                walk.outcomes.get_mut().insert(
                    okey,
                    NarrowOutcome { _pin: orig.clone(), held: r, orig_cells, bindings },
                );
            }
            Ok(r)
        })
    }

    fn narrow_pattern_inner(
        &self,
        env: &Env,
        pred: &Type,
        orig: &Type,
        walk: &mut Narrowing,
    ) -> Result<bool> {
        #[cfg(test)]
        NARROW_STEPS.with(|n| n.set(n.get() + 1));
        let mut members: SmallVec<[Type; 8]> = SmallVec::new();
        self.union_members(env, &mut members)?;
        members.retain(|m| pred.could_match(env, m).unwrap_or(true));
        match members.len() {
            1 if members[0].needs_split(env, pred)? => {
                members[0].narrow_member(env, pred, orig, walk)
            }
            0 | 1 => self.narrow_member(env, pred, orig, walk),
            _ => pred.narrow_per_member_in(env, orig, &members, walk).map(|()| true),
        }
    }

    /// `self ⊇ pred` for one member of what reaches a pattern: by
    /// [`Self::narrow_parts`] where a union stands under a constructor
    /// `pred` has, else by containment; then a cell of `pred` left open
    /// over an `Any` part is `Any` ([`Self::open_over_any`]).
    fn narrow_member(
        &self,
        env: &Env,
        pred: &Type,
        orig: &Type,
        walk: &mut Narrowing,
    ) -> Result<bool> {
        let narrowed = if self.needs_split(env, pred)? {
            self.narrow_parts(env, pred, orig, walk)?
        } else {
            walk.contains(env, self, pred)?
        };
        if narrowed && pred.has_unbound() {
            self.open_over_any(env, pred)?
        }
        Ok(narrowed)
    }

    /// Bind each cell of `pred` still open where `self`'s part is `Any`,
    /// written or named, to `Any`: `Any ⊇ 'a` binds nothing, but a pattern
    /// bind receives the scrutinee's value, whatever the arm body does
    /// with it.
    fn open_over_any(&self, env: &Env, pred: &Type) -> Result<()> {
        self.open_over_any_int(env, pred, &mut AnyWalk::default())
    }

    /// The parameters of each abstract type `self` holds as a part a
    /// pattern takes, at the widest instance's.
    fn widest_abstracts(&self, env: &Env, walk: &mut AnyWalk) -> Result<()> {
        ensure_sufficient(|| match &self.deref_cloned() {
            Some(Type::Abstract { id, params }) => {
                let widest = env.abstract_reps.get(id).map(|r| r.widest(env));
                for (i, p) in params.iter().enumerate() {
                    match widest.as_ref().and_then(|w| w.get(i)) {
                        Some(w) if !matches!(w, Type::Any) => {
                            w.decided_holds(env, p)?;
                        }
                        _ => p.any_beneath(env, walk)?,
                    }
                }
                Ok(())
            }
            Some(
                t @ (Type::Tuple(_)
                | Type::Struct(_)
                | Type::Variant(..)
                | Type::Array(_)
                | Type::List(_)
                | Type::Set(_)),
            ) => {
                let mut r = Ok(());
                let _ =
                    t.try_for_each_child(&mut |c| match c.widest_abstracts(env, walk) {
                        Ok(()) => ControlFlow::Continue(()),
                        Err(e) => {
                            r = Err(e);
                            ControlFlow::Break(())
                        }
                    });
                r
            }
            Some(_) | None => Ok(()),
        })
    }

    /// Bind each free cell `self` holds as data to `Any`; a declared
    /// variable is only asked whether its bound admits `Any`. A cell
    /// another compile task owns is left to that task's refusal of the
    /// write.
    fn any_beneath(&self, env: &Env, walk: &mut AnyWalk) -> Result<()> {
        if walk.fns && self.holds_fn(env) {
            bail!(
                "can't match on a type holding a function: a test tells a function from a \
                 value, not one signature from another"
            )
        }
        let mut left: LPooled<AddrSet> = LPooled::take();
        loop {
            let mut unseen = |tv: &TVar| !left.contains(&tv.cell_addr());
            let Some(tv) = find_open_cell(self, false, &mut unseen) else { break };
            let any = match tv.is_rigid() {
                true => cell_admits(&tv, env, &Type::Any),
                false => Type::TVar(tv.clone()).decided_holds(env, &Type::Any),
            };
            if !any.unwrap_or(false) {
                bail!(OpenOverAny(tv))
            }
            match tv.is_bound() {
                true => {
                    walk.binds += 1;
                    walk.walked.clear()
                }
                false => {
                    left.insert(tv.cell_addr());
                }
            }
        }
        Ok(())
    }

    /// [`Self::open_over_any`], each pair of shared nodes walked once
    /// while no cell is bound: a pair walked whole under the cells as they
    /// stand binds nothing when met again. A bound cell is the node it
    /// holds, so parts shared through cells are walked once too.
    fn open_over_any_int(
        &self,
        env: &Env,
        pred: &Type,
        walk: &mut AnyWalk,
    ) -> Result<()> {
        ensure_sufficient(|| {
            if walk.inside && matches!(self.head(env)?, Some(Type::Any)) {
                return match walk.abstracts {
                    true => pred.widest_abstracts(env, walk),
                    false => pred.any_beneath(env, walk),
                };
            }
            let Some(p) = pred.deref_cloned() else {
                if matches!(self.head(env)?, Some(Type::Any)) {
                    pred.decided_holds(env, &Type::Any)?;
                    walk.binds += 1;
                    walk.walked.clear()
                }
                return Ok(());
            };
            let Some(t) = self.deref_cloned() else { return Ok(()) };
            let key = walk.walked.key(&t, &p);
            if key.is_some_and(|k| walk.walked.contains(k)) {
                return Ok(());
            }
            let binds = walk.binds;
            t.open_over_any_inner(env, &p, walk)?;
            if let Some(k) = key.filter(|_| walk.binds == binds) {
                walk.walked.insert(k, &t, &p)
            }
            Ok(())
        })
    }

    fn open_over_any_inner(&self, env: &Env, p: &Type, walk: &mut AnyWalk) -> Result<()> {
        #[cfg(test)]
        ANY_STEPS.with(|n| n.set(n.get() + 1));
        if let Type::Set(qs) = p {
            return qs.iter().try_for_each(|q| self.open_over_any_int(env, q, walk));
        }
        let Some(shape) = self.shape_under(env, p)? else { return Ok(()) };
        match shape {
            Shape::Union(t) => {
                let mut members: SmallVec<[Type; 8]> = SmallVec::new();
                t.union_members(env, &mut members)?;
                for m in members.iter() {
                    if p.could_match(env, m)? {
                        m.open_over_any_int(env, p, walk)?
                    }
                }
                Ok(())
            }
            Shape::Parts(parts) => {
                for (t, p) in parts {
                    t.open_over_any_int(env, p, walk)?
                }
                Ok(())
            }
            Shape::Elem(e, pe) => e.open_over_any_int(env, pe, walk),
        }
    }

    /// Whether a union of `self` stands where `pred` has a constructor
    /// (a tuple position, a struct field, a variant payload, an array or
    /// list element), which containment would commit to its first member
    /// that holds the constructor, or at a part of a tuple, struct or
    /// variant where `pred` has an open cell that is one of the union's
    /// cells ([`Self::binds_beside`]), which containment would leave apart
    /// from the others.
    fn needs_split(&self, env: &Env, pred: &Type) -> Result<bool> {
        self.needs_split_int(env, pred, &mut NodePairs::default())
    }

    /// [`Self::needs_split`], each pair of shared nodes that needs none
    /// (`apart`) walked once, a bound cell as the node it holds. Exact:
    /// the walk assumes no pair in progress, so a pair's false holds
    /// wherever it is met, and a true ends it.
    fn needs_split_int(
        &self,
        env: &Env,
        pred: &Type,
        apart: &mut NodePairs,
    ) -> Result<bool> {
        ensure_sufficient(|| {
            let (Some(t), Some(p)) = (self.deref_cloned(), pred.deref_cloned()) else {
                return Ok(false);
            };
            let key = apart.key(&t, &p);
            if key.is_some_and(|k| apart.contains(k)) {
                return Ok(false);
            }
            let split = t.needs_split_inner(env, &p, apart)?;
            if let Some(k) = key.filter(|_| !split) {
                apart.insert(k, &t, &p)
            }
            Ok(split)
        })
    }

    fn needs_split_inner(
        &self,
        env: &Env,
        p: &Type,
        apart: &mut NodePairs,
    ) -> Result<bool> {
        #[cfg(test)]
        SPLIT_STEPS.with(|n| n.set(n.get() + 1));
        if let Type::Set(qs) = p {
            for q in qs.iter() {
                if self.needs_split_int(env, q, apart)? {
                    return Ok(true);
                }
            }
            return Ok(false);
        }
        let Some(shape) = self.shape_under(env, p)? else { return Ok(false) };
        match shape {
            Shape::Union(_) => Ok(true),
            Shape::Parts(parts) => {
                for (t, p) in parts {
                    if t.binds_beside(p).is_some() || t.needs_split_int(env, p, apart)? {
                        return Ok(true);
                    }
                }
                Ok(false)
            }
            // each of a slice's elements stands over the whole of a union
            // element type, where containment would pair it with a member
            Shape::Elem(e, pe) => {
                let union = matches!(e.head(env)?, Some(Type::Set(_)));
                match pe.deref_cloned() {
                    Some(Type::Set(_)) if union => Ok(true),
                    _ => e.needs_split_int(env, pe, apart),
                }
            }
        }
    }

    /// The members of the union `self` stands for, where the open cell
    /// `pred` is one of them and not the only member: an open cell as it
    /// stands, a bound one as what it holds. The arms' predicates joined
    /// into that union typed the scrutinee, so each cell there is one
    /// arm's bind of this part, and receives what the others do; a member
    /// that is no cell is another arm's test, whose values reach `pred`'s
    /// arm unless an earlier arm takes them, which the select leaves out
    /// of what reaches it.
    fn binds_beside(&self, pred: &Type) -> Option<SmallVec<[Type; 8]>> {
        fn cells(
            t: &Type,
            c: &TVar,
            seen: &mut AddrSet,
            own: &mut bool,
            out: &mut SmallVec<[Type; 8]>,
        ) {
            ensure_sufficient(|| match t {
                Type::TVar(tv) => match tv.open_cell() {
                    Some(o) => {
                        if seen.insert(o.cell_addr()) {
                            *own |= o.same_cell(c);
                            out.push(Type::TVar(o))
                        }
                    }
                    None => {
                        if seen.insert(tv.cell_addr()) {
                            out.push(t.clone())
                        }
                    }
                },
                Type::Set(ms) => ms.iter().for_each(|m| cells(m, c, seen, own, out)),
                t => {
                    if !out.contains(t) {
                        out.push(t.clone())
                    }
                }
            })
        }
        let Type::TVar(c) = pred else { return None };
        let c = c.open_cell()?;
        let t @ Type::Set(_) = self.deref_cloned()? else { return None };
        let mut own = false;
        let mut out: SmallVec<[Type; 8]> = SmallVec::new();
        cells(&t, &c, &mut LPooled::take(), &mut own, &mut out);
        (own && out.len() > 1).then_some(out)
    }

    /// `self` looked through its bindings and typedef names to what they
    /// stand for; `None` for an open cell. A chain of names ends: a
    /// typedef naming itself through names alone is refused.
    fn head(&self, env: &Env) -> Result<Option<Type>> {
        let mut t = self.deref_cloned();
        while let Some(named @ Type::Ref(_)) = &t {
            t = named.lookup_ref(env)?.deref_cloned()
        }
        Ok(t)
    }

    /// `self` looked through ([`Self::head`]) paired with `p` where both are
    /// the same constructor with the same parts (arity, tag, field names), or
    /// the union as it stands where `p` is a constructor; `None` anywhere else.
    fn shape_under<'a>(&self, env: &Env, p: &'a Type) -> Result<Option<Shape<'a>>> {
        let Some(t) = self.head(env)? else { return Ok(None) };
        Ok(match (&t, p) {
            (Type::Set(_), p)
                if matches!(
                    p,
                    Type::Tuple(_)
                        | Type::Struct(_)
                        | Type::Variant(..)
                        | Type::Array(_)
                        | Type::List(_)
                ) =>
            {
                Some(Shape::Union(t))
            }
            (Type::Tuple(ts), Type::Tuple(ps)) if ts.len() == ps.len() => {
                Some(Shape::Parts(ts.iter().cloned().zip(ps.iter()).collect()))
            }
            (Type::Variant(tag, ts, _), Type::Variant(ptag, ps, _))
                if tag == ptag && ts.len() == ps.len() =>
            {
                Some(Shape::Parts(ts.iter().cloned().zip(ps.iter()).collect()))
            }
            (Type::Struct(fs), Type::Struct(pfs))
                if fs.len() == pfs.len()
                    && fs.iter().zip(pfs.iter()).all(|((n, ..), (pn, ..))| n == pn) =>
            {
                Some(Shape::Parts(
                    fs.iter()
                        .zip(pfs.iter())
                        .map(|((_, t, _), (_, p, _))| (t.clone(), p))
                        .collect(),
                ))
            }
            (Type::Array(e), Type::Array(pe)) | (Type::List(e), Type::List(pe)) => {
                Some(Shape::Elem((**e).clone(), pe))
            }
            _ => None,
        })
    }

    /// `self ⊇ pred` part by part, where [`Self::needs_split`] holds: each
    /// part of `pred` narrows against its part of `self` as a pattern does
    /// against what reaches it ([`Self::narrow_pattern`]), so a union under
    /// a constructor gives a bind the union of its parts over every member
    /// its pattern can match. An open cell of `pred` that is one of the
    /// cells of the union at its part of a tuple, struct or variant
    /// narrows over that union's members ([`Self::binds_beside`],
    /// [`Self::narrow_per_member`]): the open ones are one cell, which
    /// takes what the others hold. An element's set (a slice's
    /// elements and rest) narrows member by member, as containment of a
    /// set does.
    fn narrow_parts(
        &self,
        env: &Env,
        pred: &Type,
        orig: &Type,
        walk: &mut Narrowing,
    ) -> Result<bool> {
        ensure_sufficient(|| {
            let Some(p) = pred.deref_cloned() else {
                return walk.contains(env, self, pred);
            };
            let Some(shape) = self.shape_under(env, &p)? else {
                return walk.contains(env, self, pred);
            };
            let o = orig.deref_cloned();
            match shape {
                Shape::Parts(parts) => {
                    for (i, (t, pp)) in parts.into_iter().enumerate() {
                        let op = match (&o, &p) {
                            (Some(Type::Tuple(os)), Type::Tuple(ps))
                            | (Some(Type::Variant(_, os, _)), Type::Variant(_, ps, _))
                                if os.len() == ps.len() =>
                            {
                                &os[i]
                            }
                            (Some(Type::Struct(ofs)), Type::Struct(pfs))
                                if ofs.len() == pfs.len() =>
                            {
                                &ofs[i].1
                            }
                            _ => pp,
                        };
                        let held = match t.binds_beside(pp) {
                            Some(cells) => {
                                pp.narrow_per_member_in(env, op, &cells, walk)?;
                                t.decided_holds(env, pp)?
                            }
                            None => t.narrow_pattern_in(env, pp, op, walk)?,
                        };
                        if !held {
                            return Ok(false);
                        }
                    }
                    Ok(true)
                }
                Shape::Elem(e, pe) => {
                    let oe = match (&o, &p) {
                        (Some(Type::Array(oe)), Type::Array(_))
                        | (Some(Type::List(oe)), Type::List(_)) => &**oe,
                        _ => pe,
                    };
                    match pe.deref_cloned() {
                        Some(Type::Set(ref qs)) => {
                            let oqs = match &oe.deref_cloned() {
                                Some(Type::Set(oqs)) if oqs.len() == qs.len() => {
                                    Some(oqs.clone())
                                }
                                _ => None,
                            };
                            for (i, q) in qs.iter().enumerate() {
                                let oq = oqs.as_ref().map_or(q, |oqs| &oqs[i]);
                                if !e.narrow_pattern_in(env, q, oq, walk)? {
                                    return Ok(false);
                                }
                            }
                            Ok(true)
                        }
                        _ => e.narrow_pattern_in(env, pe, oe, walk),
                    }
                }
                Shape::Union(_) => walk.contains(env, self, pred),
            }
        })
    }

    fn narrow_per_member_in(
        &self,
        env: &Env,
        orig: &Type,
        members: &[Type],
        walk: &mut Narrowing,
    ) -> Result<()> {
        fn open(t: &Type, seen: &mut AddrSet, out: &mut SmallVec<[TVar; 8]>) {
            ensure_sufficient(|| match t {
                Type::TVar(tv) => {
                    if seen.insert(tv.cell_addr()) {
                        match tv.binding() {
                            Some(b) => open(&b, seen, out),
                            None => out.push(tv.clone()),
                        }
                    }
                }
                t if node_addr(t).is_some_and(|n| !seen.insert(n)) => (),
                t => t.for_each_child(&mut |c| open(c, seen, out)),
            })
        }
        // the members of the union `t`, through its bindings and nested
        // unions, less the open cell `c`, the open cells among them apart:
        // whether `c` stood among them
        fn members_beside(
            c: &TVar,
            t: &Type,
            seen: &mut AddrSet,
            (open, rest): (&mut SmallVec<[TVar; 4]>, &mut SmallVec<[Type; 4]>),
        ) -> bool {
            ensure_sufficient(|| {
                if let Type::TVar(tv) = t {
                    if let Some(o) = tv.open_cell() {
                        let own = o.same_cell(c);
                        if !own && seen.insert(o.cell_addr()) {
                            open.push(o)
                        }
                        return own;
                    }
                    if !seen.insert(tv.cell_addr()) {
                        return false;
                    }
                }
                match &t.deref_cloned() {
                    Some(Type::Set(ms)) => ms.iter().fold(false, |own, m| {
                        members_beside(c, m, seen, (&mut *open, &mut *rest)) | own
                    }),
                    _ => {
                        rest.push(t.clone());
                        false
                    }
                }
            })
        }
        // whether `t` is one open cell and nothing else, `of`: that cell, or
        // a union of it alone, through its bindings and nested unions
        fn one_cell(t: &Type, seen: &mut AddrSet, of: &mut Option<TVar>) -> bool {
            ensure_sufficient(|| {
                if let Type::TVar(tv) = t {
                    if let Some(o) = tv.open_cell() {
                        return of.get_or_insert_with(|| o.clone()).same_cell(&o);
                    }
                    if !seen.insert(tv.cell_addr()) {
                        return true;
                    }
                }
                match &t.deref_cloned() {
                    Some(Type::Set(ms)) => ms.iter().all(|m| one_cell(m, seen, of)),
                    _ => false,
                }
            })
        }
        // maps to itself each open cell of `alt` that `m` holds at the same
        // part, alone there: it is its own part of `m`, where a copy would
        // merge back into it and leave it its lower bounds twice. A slice's
        // elements and rest that are one cell are that cell alone.
        fn own_parts(
            env: &Env,
            m: &Type,
            alt: &Type,
            seen: &mut AddrSet,
            known: &mut AHashMap<usize, TVar>,
        ) -> Result<()> {
            ensure_sufficient(|| {
                let mut a = None;
                if one_cell(alt, &mut LPooled::take(), &mut a)
                    && let Some(a) = a
                {
                    let mut held = None;
                    if one_cell(m, &mut LPooled::take(), &mut held)
                        && held.is_some_and(|h| h.same_cell(&a))
                    {
                        known.insert(a.cell_addr(), a);
                    }
                    return Ok(());
                }
                let Some(p) = alt.deref_cloned() else { return Ok(()) };
                if node_addr(&p).is_some_and(|n| !seen.insert(n)) {
                    return Ok(());
                }
                let Some(shape) = m.shape_under(env, &p)? else { return Ok(()) };
                match shape {
                    Shape::Parts(parts) => {
                        for (t, p) in parts {
                            own_parts(env, &t, p, seen, known)?
                        }
                        Ok(())
                    }
                    Shape::Elem(e, pe) => own_parts(env, &e, pe, seen, known),
                    Shape::Union(_) => Ok(()),
                }
            })
        }
        let mut cells: SmallVec<[TVar; 8]> = SmallVec::new();
        open(self, &mut LPooled::take(), &mut cells);
        let mut parts: SmallVec<[Option<SmallVec<[(usize, Type); 4]>>; 8]> =
            cells.iter().map(|_| Some(SmallVec::new())).collect();
        let mut ends: SmallVec<[TVar; 8]> = SmallVec::new();
        let mut alts: SmallVec<[Type; 8]> = SmallVec::new();
        self.union_members(env, &mut alts)?;
        if alts.is_empty() {
            alts.push(self.clone())
        }
        let mut orig_alts: SmallVec<[Type; 8]> = SmallVec::new();
        if orig.node_key() != self.node_key() {
            orig.union_members(env, &mut orig_alts)?;
            if orig_alts.is_empty() {
                orig_alts.push(orig.clone())
            }
        }
        // a member walked as one before it gives no part that one did not
        let mut walked: SmallVec<[Type; 8]> = SmallVec::new();
        let mut chain_ends = StandingEnds::default();
        for m in members {
            if m.walks_as_one_of(&walked, &mut chain_ends) {
                continue;
            }
            let mut met = false;
            for (alt_at, alt) in alts.iter().enumerate() {
                if !alt.could_match(env, m)? {
                    continue;
                }
                met = true;
                let orig_alt =
                    if orig_alts.len() == alts.len() { &orig_alts[alt_at] } else { alt };
                let mut known: LPooled<AHashMap<usize, TVar>> = LPooled::take();
                own_parts(env, m, alt, &mut LPooled::take(), &mut known)?;
                // an open cell is copied before the vars that forward to it,
                // which then name its copy: no chain of links is copied
                open(alt, &mut LPooled::take(), &mut ends);
                for e in ends.drain(..) {
                    let _ = Type::TVar(e).reset_tvars_int(&mut known, Fresh::Copy);
                }
                let copy = alt
                    .reset_tvars_int(&mut known, Fresh::Copy)
                    .unwrap_or_else(|| alt.clone());
                // read before the narrowing, which may move a cell of self the
                // member holds into its copy's; a cell of self an earlier
                // member's copy took forwards to that copy's, and its copy to
                // the copy of that
                let copies: SmallVec<[Option<TVar>; 8]> = cells
                    .iter()
                    .map(|c| match known.get(&c.cell_addr()) {
                        Some(f) => Some(f.clone()),
                        None => {
                            let end = c.open_cell()?;
                            let f = known.get(&end.cell_addr())?;
                            (!f.same_cell(&end)).then(|| {
                                let link = c.fresh_copy();
                                link.bind(Type::TVar(f.clone()));
                                link
                            })
                        }
                    })
                    .collect();
                if !m.narrow_member(env, &copy, orig_alt, walk)? {
                    continue;
                }
                // a copy left open took an open cell of the member's part,
                // whose values reach the arm as the member's others do
                let mut taken: LPooled<AHashMap<usize, TVar>> = LPooled::take();
                super::settle::position_cells(m, &mut taken);
                for (f, p) in copies.iter().zip(parts.iter_mut()) {
                    let Some(f) = f else { continue };
                    match (f.binding(), p.as_mut()) {
                        (Some(t), Some(p)) => p.push((alt_at, t)),
                        (None, Some(p)) if taken.contains_key(&f.cell_addr()) => {
                            p.push((alt_at, Type::TVar(f.clone())))
                        }
                        (None, _) => *p = None,
                        (Some(_), None) => (),
                    }
                }
            }
            if met {
                walked.push(m.clone())
            }
        }
        for (c, p) in cells.iter().zip(parts.iter()) {
            if let Some(p) = p
                && !p.is_empty()
            {
                let cell = Type::TVar(c.clone());
                // a part that is the cell itself is a member's own part, which
                // holds the others as the arm's bind does: the open cells among
                // them are the cell, and what is left binds it
                let mut open: SmallVec<[TVar; 4]> = SmallVec::new();
                let mut rest: SmallVec<[Type; 4]> = SmallVec::new();
                let mut rest_alts: SmallVec<[usize; 4]> = SmallVec::new();
                let own = c.open_cell().is_some_and(|c| {
                    let mut seen: LPooled<AddrSet> = LPooled::take();
                    p.iter().fold(false, |own, (alt_at, t)| {
                        let own =
                            members_beside(&c, t, &mut seen, (&mut open, &mut rest))
                                | own;
                        rest_alts.resize(rest.len(), *alt_at);
                        own
                    })
                });
                let held: SmallVec<[(usize, &Type); 4]> = match own {
                    true => {
                        for o in open.drain(..) {
                            cell.decided_holds(env, &Type::TVar(o))?;
                        }
                        rest_alts.iter().copied().zip(rest.iter()).collect()
                    }
                    false => p.iter().map(|(a, t)| (*a, t)).collect(),
                };
                if held.is_empty() {
                    continue;
                }
                let tags: SmallVec<[u32; 4]> =
                    held.iter().map(|(a, _)| *a as u32).collect();
                let p: SmallVec<[&Type; 4]> = held.iter().map(|(_, t)| *t).collect();
                let joined = Type::union_exact_of_parts(env, &p, &tags)?;
                if joined.decided_holds(env, &cell)? && c.binding().is_none() {
                    joined.open_over_any(env, &cell)?
                }
            }
        }
        Ok(())
    }

    /// A copy of self with fresh type variable cells: unbound cells
    /// freshen unbound, a bound cell freshens to a fresh cell bound to
    /// the reset of its binding. self is not modified.
    pub fn reset_tvars(&self) -> Type {
        self.reset_tvars_int(&mut LPooled::take(), Fresh::Copy)
            .unwrap_or_else(|| self.clone())
    }

    /// A typedef's params and body over fresh cells outside any epoch,
    /// with their alias topology: what [`crate::env::Env::deftype`] aliases
    /// and freezes in place, shared across epochs through [`crate::env::BlockTypes`].
    pub fn reset_typedef_tvars(
        params: &[(TVar, Option<Type>)],
        body: &TypeDefBody,
    ) -> (Arc<[(TVar, Option<Type>)]>, TypeDefBody) {
        let mut known: LPooled<AHashMap<usize, TVar>> = LPooled::take();
        let mut copy = |t: &Type| {
            t.reset_tvars_int(&mut known, Fresh::Copy).unwrap_or_else(|| t.clone())
        };
        let params = Arc::from_iter(params.iter().map(|(tv, bound)| {
            let tv = match &copy(&Type::TVar(tv.clone())) {
                Type::TVar(tv) => tv.clone(),
                _ => unreachable!("a variable copies to a variable"),
            };
            (tv, bound.as_ref().map(&mut copy))
        }));
        let body = match body {
            TypeDefBody::Alias(t) => TypeDefBody::Alias(copy(t)),
            TypeDefBody::Abstract(rep) => TypeDefBody::Abstract(rep.as_ref().map(copy)),
        };
        (params, body)
    }

    /// The freshening map is keyed by cell identity, not name, so an
    /// instance preserves the source's alias topology. `None` when no
    /// TVar is beneath.
    pub(super) fn reset_tvars_int(
        &self,
        known: &mut AHashMap<usize, TVar>,
        how: Fresh,
    ) -> Option<Type> {
        self.reset_memo(known, &mut CopyMemo::default(), how)
    }

    /// [`Self::reset_tvars_int`], each shared composite copied once
    /// (`nodes`, by address), so a shared node stays shared.
    fn reset_memo(
        &self,
        known: &mut AHashMap<usize, TVar>,
        nodes: &mut CopyMemo,
        how: Fresh,
    ) -> Option<Type> {
        ensure_sufficient(|| match self {
            Type::TVar(tv) => {
                Some(Type::TVar(
                    tv.freshen(known, nodes, how, |t, k, n| t.reset_memo(k, n, how)),
                ))
            }
            // `cow_children` rebuilds a Ref through `with_params`, which
            // shares the resolution cell; commit copies rely on that.
            // A nested fn type is always fresh: its `lambda_ids` cell
            // must be the instance's own.
            Type::Fn(ft) => Some(Type::Fn(Gc::new(ft.reset_tvars_int(known, how)))),
            t => once(t, nodes, |nodes| {
                t.cow_children(&mut |c| c.reset_memo(known, nodes, how))
            }),
        })
    }

    /// Self with every open cell `known` maps replaced by its image and
    /// every bound cell by its binding; any other cell is kept.
    #[doc(hidden)]
    pub fn rename_with(&self, known: &AHashMap<usize, TVar>) -> Type {
        self.rename_int(known).unwrap_or_else(|| self.clone())
    }

    /// Self with each open cell `image` maps, by its address, replaced by
    /// its image; every other cell, bound or open, is kept.
    pub(crate) fn swap_cells(&self, image: &dyn Fn(usize) -> Option<Type>) -> Type {
        self.swap_int(image).unwrap_or_else(|| self.clone())
    }

    fn swap_int(&self, image: &dyn Fn(usize) -> Option<Type>) -> Option<Type> {
        ensure_sufficient(|| match self {
            Type::TVar(tv) => tv.open_cell().and_then(|o| image(o.cell_addr())),
            Type::Fn(ft) => {
                ft.cow_walk(|t| t.swap_int(image)).map(|f| Type::Fn(Gc::new(f)))
            }
            t => t.cow_children(&mut |c| c.swap_int(image)),
        })
    }

    pub(super) fn rename_int(&self, known: &AHashMap<usize, TVar>) -> Option<Type> {
        self.rename_memo(known, &mut CopyMemo::default())
    }

    /// [`Self::rename_int`], each bound cell's binding rebuilt once
    /// (`memo`, by cell), so a shared binding stays shared.
    fn rename_memo(
        &self,
        known: &AHashMap<usize, TVar>,
        memo: &mut CopyMemo,
    ) -> Option<Type> {
        ensure_sufficient(|| match self {
            Type::TVar(tv) => match tv.binding() {
                Some(t) => Some(tv.forwarded_as(match memo.built.get(&tv.cell_addr()) {
                    Some(r) => r.clone().unwrap_or(t),
                    None => {
                        let r = t.rename_memo(known, memo).unwrap_or(t);
                        memo.built.insert(tv.cell_addr(), Some(r.clone()));
                        r
                    }
                })),
                None => known.get(&tv.cell_addr()).map(|f| Type::TVar(f.named_as(tv))),
            },
            Type::Fn(ft) => ft.cow_walk(|t| t.rename_memo(known, memo)).map(|f| {
                let image = |tv: &TVar| Type::TVar(tv.clone()).rename_memo(known, memo);
                Type::Fn(Gc::new(keep_quantifiers(ft, f, image)))
            }),
            t => {
                once(t, memo, |memo| t.cow_children(&mut |c| c.rename_memo(known, memo)))
            }
        })
    }

    /// `None` when no TVar is beneath.
    /// The bindings resolved, each open cell freshened as `how` says.
    pub(super) fn instantiate_int(
        &self,
        known: &mut AHashMap<usize, TVar>,
        how: Fresh,
    ) -> Option<Type> {
        self.instantiate_memo(known, &mut CopyMemo::default(), how)
    }

    /// [`Self::instantiate_int`], each bound cell's binding rebuilt once
    /// (`memo`, by cell), so a shared binding stays shared.
    fn instantiate_memo(
        &self,
        known: &mut AHashMap<usize, TVar>,
        memo: &mut CopyMemo,
        how: Fresh,
    ) -> Option<Type> {
        ensure_sufficient(|| match self {
            Type::TVar(tv) => {
                Some(match tv.binding() {
                    Some(t) => tv.forwarded_as(match memo.built.get(&tv.cell_addr()) {
                        Some(r) => r.clone().unwrap_or(t),
                        None => {
                            let r = t.instantiate_memo(known, memo, how).unwrap_or(t);
                            memo.built.insert(tv.cell_addr(), Some(r.clone()));
                            r
                        }
                    }),
                    None => Type::TVar(tv.freshen(known, memo, how, |t, k, m| {
                        t.instantiate_memo(k, m, how)
                    })),
                })
            }
            Type::Fn(ft) => Some(Type::Fn(Gc::new(ft.instantiate_how(known, how)))),
            t => once(t, memo, |memo| {
                t.cow_children(&mut |c| c.instantiate_memo(known, memo, how))
            }),
        })
    }

    /// This type as a program can write it: a cell `name` names is the
    /// type it gives, a bound cell its binding, an open cell the union of
    /// its lower bounds, and any other open cell [`TVar::written_open`].
    /// `None` where a cell has no such form, or holds itself.
    pub fn written_form(
        &self,
        name: &mut impl FnMut(&TVar) -> Option<Type>,
    ) -> Option<Type> {
        struct Walk {
            walking: LPooled<AHashSet<usize>>,
            written: LPooled<AHashMap<NodeKey, Option<Type>>>,
            unwritable: bool,
        }
        fn go(
            t: &Type,
            name: &mut impl FnMut(&TVar) -> Option<Type>,
            w: &mut Walk,
        ) -> Option<Type> {
            let key = t.node_key();
            if let Some(r) = key.and_then(|k| w.written.get(&k)) {
                return r.clone();
            }
            let r = ensure_sufficient(|| match t {
                Type::TVar(tv) => Some(match name(tv) {
                    Some(t) => t,
                    None if !w.walking.insert(tv.cell_addr()) => {
                        w.unwritable = true;
                        Type::Bottom
                    }
                    None => {
                        let r = match tv.binding() {
                            Some(b) => go(&b, name, w).unwrap_or(b),
                            None => {
                                let lower: SmallVec<[Type; 4]> = tv
                                    .cell_lower()
                                    .iter()
                                    .map(|l| go(l, name, w).unwrap_or_else(|| l.clone()))
                                    .collect();
                                match (lower.is_empty(), tv.written_open()) {
                                    (false, _) => Type::Set(GcSlice::from_iter(lower)),
                                    (true, Some(t)) => t,
                                    (true, None) => {
                                        w.unwritable = true;
                                        Type::Bottom
                                    }
                                }
                            }
                        };
                        w.walking.remove(&tv.cell_addr());
                        r
                    }
                }),
                t => t.cow_children(&mut |c| go(c, name, w)),
            });
            if let Some(k) = key {
                w.written.insert(k, r.clone());
            }
            r
        }
        let mut w = Walk {
            walking: LPooled::take(),
            written: LPooled::take(),
            unwritable: false,
        };
        let t = go(self, name, &mut w).unwrap_or_else(|| self.clone());
        (!w.unwritable).then(|| t.normalize())
    }

    /// A copy of self with every TVar named in `known` replaced by the
    /// corresponding type; any other TVar is freshened as
    /// [`Self::reset_tvars`] does, its conjuncts and binding rewritten
    /// the same way. TVar-free structure is returned shared. Capture
    /// avoiding under each function type it holds ([`under_quantifiers`]).
    pub fn replace_tvars(&self, known: &AHashMap<ArcStr, Self>) -> Type {
        self.replace_tvars_copied(known, &mut LPooled::take())
    }

    /// [`Self::replace_tvars`], and in `copies` each cell it freshened by
    /// the address of the cell it copies.
    #[doc(hidden)]
    pub fn replace_tvars_copied(
        &self,
        known: &AHashMap<ArcStr, Self>,
        copies: &mut AHashMap<usize, TVar>,
    ) -> Type {
        self.replace_tvars_int(&mut Subst::new(known), copies)
            .unwrap_or_else(|| self.clone())
    }

    /// `None` when no TVar is beneath.
    pub(super) fn replace_tvars_int(
        &self,
        s: &mut Subst,
        fresh: &mut AHashMap<usize, TVar>,
    ) -> Option<Type> {
        ensure_sufficient(|| match self {
            Type::TVar(tv) => {
                Some(match s.known.get(&tv.name) {
                    Some(t) => t.clone(),
                    None => Type::TVar(tv.freshen(fresh, s, Fresh::Copy, |t, f, s| {
                        t.replace_tvars_int(s, f)
                    })),
                })
            }
            // a nested fn type's lambda_ids is the copy's own
            Type::Fn(ft) => {
                let scoped = under_quantifiers(ft, s, fresh);
                let mut f = match &scoped {
                    Some((inner, _)) => {
                        ft.replace_tvars_int(&mut Subst::new(inner), fresh)
                    }
                    None => ft.replace_tvars_int(s, fresh),
                }
                .unwrap_or_else(|| (**ft).clone());
                if let Some((_, renames)) = &scoped
                    && !renames.is_empty()
                {
                    let renamed =
                        |q: &ArcStr| match renames.iter().find(|(old, _)| old == q) {
                            Some((_, new)) => new.clone(),
                            None => q.clone(),
                        };
                    f.quantifiers = f.quantifiers.iter().map(renamed).collect();
                }
                f.lambda_ids = ft.lambda_ids.instantiate();
                Some(Type::Fn(Gc::new(f)))
            }
            // a union substituted into a union is one union: unflattened, a
            // non-regular typedef's unfoldings nest without end
            t => {
                let node = node_addr(t).filter(|_| s.bindings > 0);
                if let Some(r) = node.and_then(|n| s.built.as_ref()?.get(&n)) {
                    return r.clone();
                }
                let r = match t {
                    Type::Set(set) => Type::cow_slice::<_, LPooled<Vec<_>>>(set, |c| {
                        c.replace_tvars_int(s, fresh)
                    })
                    .map(|mut set| Type::flatten_set(set.drain(..))),
                    t => t.cow_children(&mut |c| c.replace_tvars_int(s, fresh)),
                };
                if let Some(n) = node.filter(|_| r.is_some()) {
                    s.built.get_or_insert_with(LPooled::take).insert(n, r.clone());
                }
                r
            }
        })
    }

    /// Unbind any bound tvars, but do not unalias them. A cell its input's
    /// end settled stays as it was decided.
    #[doc(hidden)]
    pub fn unbind_tvars(&self) {
        ensure_sufficient(|| match self {
            Type::TVar(tv) if tv.cell().read().facts.contains(CellFact::Settled) => (),
            Type::TVar(tv) => tv.unbind(),
            // Sig-level Ref params are concrete or rigid: nothing to unbind.
            Type::Ref(_) => (),
            t => t.for_each_child(&mut |c| c.unbind_tvars()),
        })
    }

    /// This type with each ⊥ its input's end settled ([`CellFact::Settled`])
    /// replaced by the part of `written` at its place, children paired in
    /// order; `None` where it holds no such ⊥ or the two differ in arity on
    /// the way to one.
    #[doc(hidden)]
    pub fn fill_settled(&self, written: &Type) -> Option<Type> {
        ensure_sufficient(|| match self {
            Type::TVar(tv) => {
                let (binding, settled) = {
                    let cell = tv.cell();
                    let c = cell.read();
                    (c.binding.clone(), c.facts.contains(CellFact::Settled))
                };
                match binding? {
                    Type::Bottom if settled => Some(written.clone()),
                    b => b.fill_settled(written),
                }
            }
            held => {
                let written = written.deref_cloned()?;
                let mut parts: SmallVec<[Type; 4]> = SmallVec::new();
                written.for_each_child(&mut |c| parts.push(c.clone()));
                let mut n = 0;
                held.for_each_child(&mut |_| n += 1);
                if n != parts.len() {
                    return None;
                }
                let mut parts = parts.iter();
                held.cow_children(&mut |c| c.fill_settled(parts.next()?))
            }
        })
    }
}

/// What [`Type::shape_under`] pairs a type with against a pattern `p`.
enum Shape<'a> {
    /// A union looked through against a constructor pattern.
    Union(Type),
    /// Paired parts of a matching tuple, variant or struct constructor.
    Parts(SmallVec<[(Type, &'a Type); 4]>),
    /// The element pair of a matching array or list constructor.
    Elem(Type, &'a Type),
}

/// The cached outcome of narrowing a closed scrutinee against a fresh copy
/// of an original predicate node: whether it held, the original open cells
/// in pre-order, and the ground binding and added facts each took.
struct NarrowOutcome {
    _pin: Type,
    held: bool,
    orig_cells: SmallVec<[usize; 4]>,
    bindings: SmallVec<[(Option<Type>, BitFlags<CellFact>); 4]>,
}

/// Verify that `pred` is a fresh structural image of `orig` (preserving
/// open-cell alias topology, with every open cell of both sides unbound,
/// non-rigid, without lower bounds, and with identical ground upper
/// bounds), collecting `(orig_cell_addr, pred_cell)` in pre-order.
fn fresh_image(
    orig: &Type,
    pred: &Type,
    walk: &mut Narrowing,
    orig_cells: &mut SmallVec<[usize; 4]>,
    pred_cells: &mut SmallVec<[TVar; 4]>,
) -> bool {
    struct Match<'a> {
        walk: &'a mut Narrowing,
        cell_map: LPooled<AHashMap<usize, usize>>,
        pred_seen: LPooled<AddrSet>,
        visited: LPooled<AHashSet<(NodeKey, NodeKey)>>,
        orig_cells: &'a mut SmallVec<[usize; 4]>,
        pred_cells: &'a mut SmallVec<[TVar; 4]>,
    }
    fn go(o: &Type, p: &Type, m: &mut Match<'_>) -> bool {
        ensure_sufficient(|| {
            if let (Some(ok), Some(pk)) = (o.node_key(), p.node_key()) {
                if ok == pk && !m.walk.open(o) {
                    return true;
                }
                if !m.visited.insert((ok, pk)) {
                    return true;
                }
            }
            match (o, p) {
                (Type::TVar(ov), Type::TVar(pv)) => {
                    match (ov.open_cell(), pv.open_cell()) {
                        (Some(oo), Some(po)) => {
                            let (oa, pa) = (oo.cell_addr(), po.cell_addr());
                            if let Some(&mapped) = m.cell_map.get(&oa) {
                                return mapped == pa;
                            }
                            if !m.pred_seen.insert(pa)
                                || oo.is_rigid()
                                || po.is_rigid()
                                || oo.earlier_task()
                                || po.earlier_task()
                                || !oo.cell_lower().is_empty()
                                || !po.cell_lower().is_empty()
                            {
                                return false;
                            }
                            let (o_above, p_above) = (oo.cell_above(), po.cell_above());
                            if o_above.len() != p_above.len()
                                || !o_above.iter().zip(p_above.iter()).all(|(a, b)| {
                                    !m.walk.open(a)
                                        && !m.walk.open(b)
                                        && super::strictly_identical(a, b)
                                })
                            {
                                return false;
                            }
                            m.cell_map.insert(oa, pa);
                            m.orig_cells.push(oa);
                            m.pred_cells.push(po);
                            true
                        }
                        (None, None) => {
                            let (Some(ob), Some(pb)) = (ov.binding(), pv.binding())
                            else {
                                return false;
                            };
                            go(&ob, &pb, m)
                        }
                        _ => false,
                    }
                }
                (Type::Tuple(a), Type::Tuple(b)) | (Type::Set(a), Type::Set(b)) => {
                    a.len() == b.len() && a.iter().zip(b.iter()).all(|(a, b)| go(a, b, m))
                }
                (Type::Variant(ta, a, _), Type::Variant(tb, b, _)) => {
                    ta == tb
                        && a.len() == b.len()
                        && a.iter().zip(b.iter()).all(|(a, b)| go(a, b, m))
                }
                (Type::Struct(a), Type::Struct(b)) => {
                    a.len() == b.len()
                        && a.iter()
                            .zip(b.iter())
                            .all(|((na, a, _), (nb, b, _))| na == nb && go(a, b, m))
                }
                (Type::Array(a), Type::Array(b))
                | (Type::List(a), Type::List(b))
                | (Type::Error(a), Type::Error(b)) => go(a, b, m),
                (Type::ByRef(ma, a), Type::ByRef(mb, b)) => ma == mb && go(a, b, m),
                (Type::Map(a), Type::Map(b)) => {
                    go(&a.key, &b.key, m) && go(&a.value, &b.value, m)
                }
                (Type::App(ca, aa), Type::App(cb, ab)) => go(ca, cb, m) && go(aa, ab, m),
                (
                    Type::Abstract { id: ia, params: a },
                    Type::Abstract { id: ib, params: b },
                ) => {
                    ia == ib
                        && a.len() == b.len()
                        && a.iter().zip(b.iter()).all(|(a, b)| go(a, b, m))
                }
                (Type::Ref(a), Type::Ref(b)) => {
                    a.name == b.name
                        && a.same_filled_definition(b)
                        && a.params.len() == b.params.len()
                        && a.params.iter().zip(b.params.iter()).all(|(a, b)| go(a, b, m))
                }
                (Type::Primitive(a), Type::Primitive(b)) => a == b,
                (Type::Bound(a), Type::Bound(b)) => a == b,
                (Type::Bottom, Type::Bottom)
                | (Type::Any, Type::Any)
                | (Type::Hole, Type::Hole) => true,
                _ => false,
            }
        })
    }
    let mut m = Match {
        walk,
        cell_map: LPooled::take(),
        pred_seen: LPooled::take(),
        visited: LPooled::take(),
        orig_cells,
        pred_cells,
    };
    go(orig, pred, &mut m)
}

/// A narrowing's walk: the verdicts of the pairs of shared nodes it
/// narrowed where neither side reaches an open cell, and the outcomes of
/// closed scrutinees narrowed against copies of an original predicate
/// node.
struct Narrowing {
    /// The names the narrowing met ([`Self::pair`]).
    refs: super::RefHist<AHashMap<super::RefPair, usize>>,
    /// Whether each shared node reaches an open cell ([`Self::open`]), the
    /// node held so its address is not recycled under its key.
    open_nodes: super::Lazy<AddrMap<bool>>,
    open_pins: super::Lazy<Vec<super::Held>>,
    held: NodePairs,
    failed: NodePairs,
    /// Outcomes of closed scrutinees narrowed against copies of an original
    /// predicate node, keyed by `(param_id(scrutinee), orig.node_key())`.
    outcomes: super::Lazy<AHashMap<(usize, NodeKey), NarrowOutcome>>,
    outcomes_open: super::Lazy<AHashSet<(usize, NodeKey)>>,
    /// The pairs of shared nodes being narrowed ([`Self::pair`]), each
    /// with how many were open when it was: one met again inside itself
    /// holds, as a containment's does, so a narrowing over two recursive
    /// types ends.
    open: LPooled<AHashMap<(usize, usize), usize>>,
    /// The outermost open pair the narrowing at hand took to hold: a
    /// pair held on the word of one still open is not remembered.
    assumed: usize,
}

impl Narrowing {
    fn new() -> Self {
        Narrowing {
            refs: super::RefHist::new(),
            open_nodes: super::Lazy::new(),
            open_pins: super::Lazy::new(),
            held: NodePairs::default(),
            failed: NodePairs::default(),
            outcomes: super::Lazy::new(),
            outcomes_open: super::Lazy::new(),
            open: LPooled::take(),
            assumed: usize::MAX,
        }
    }

    fn key(&mut self, t: &Type, pred: &Type) -> Option<(NodeKey, NodeKey)> {
        let k = self.held.key(t, pred)?;
        (!self.open(t) && !self.open(pred)).then_some(k)
    }

    /// A pair [`Self::key`] keys, by its sides' structure
    /// ([`super::RefHist::param_id`]): a named type's unfolding is built
    /// anew at each visit, and is the pair the narrowing left.
    fn pair(&mut self, env: &Env, t: &Type, pred: &Type) -> (usize, usize) {
        (self.refs.param_id(t, env), self.refs.param_id(pred, env))
    }

    /// Whether `t` reaches an open cell through bindings. Within a
    /// narrowing a node that reaches none stays so (cells only bind).
    fn open(&mut self, t: &Type) -> bool {
        ensure_sufficient(|| {
            let key = t.shared_identity();
            if let Some(k) = key {
                if let Some(o) = self.open_nodes.get().and_then(|m| m.get(&k)) {
                    return *o;
                }
                self.open_pins.get_mut().push(super::Held::of(t));
                // a binding that reaches its own cell is open
                self.open_nodes.get_mut().insert(k, true);
            }
            let open = match t {
                Type::TVar(tv) if tv.ground_now() => false,
                Type::TVar(tv) => match tv.binding() {
                    Some(b) => self.open(&b),
                    None => true,
                },
                t => {
                    t.try_for_each_child(&mut |p| match self.open(p) {
                        true => ControlFlow::Break(()),
                        false => ControlFlow::Continue(()),
                    }) == ControlFlow::Break(())
                }
            };
            if let Some(k) = key {
                self.open_nodes.get_mut().insert(k, open);
            }
            open
        })
    }

    /// `t ⊇ pred` over decided types ([`Type::decided_holds`]).
    fn contains(&mut self, env: &Env, t: &Type, pred: &Type) -> Result<bool> {
        t.decided_holds(env, pred)
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use arcstr::literal;

    fn array_of(tv: &TVar) -> Type {
        Type::Array(Gc::new(Type::TVar(tv.clone())))
    }

    /// `n` open cells, each bounded by an array of the next.
    fn chain_of_bounds(name: &str, n: usize) -> Vec<TVar> {
        let cells: Vec<TVar> =
            (0..n).map(|i| TVar::empty_named(arcstr::format!("{name}{i}"))).collect();
        for w in cells.windows(2) {
            w[0].add_cell_constraint(array_of(&w[1]))
        }
        cells
    }

    #[test]
    fn add_body_bound_refuses_constructor_cycle() {
        let env = Env::default();
        let x = TVar::empty_named(literal!("x"));
        let err = x.add_body_bound(&env, array_of(&x)).unwrap_err();
        assert!(err.is::<super::super::contains::InfiniteType>(), "{err}");
        let y = TVar::empty_named(literal!("y"));
        x.add_body_bound(&env, array_of(&y)).unwrap();
        let err = y.add_body_bound(&env, array_of(&x)).unwrap_err();
        assert!(err.is::<super::super::contains::InfiniteType>(), "{err}");
        // a bare reflexive bound is finite and skipped
        let z = TVar::empty_named(literal!("z"));
        z.add_body_bound(&env, Type::TVar(z.clone())).unwrap();
        assert!(z.cell_above().is_empty());
    }

    #[test]
    fn tvar_cycles_collect_and_deep_chains_drop() {
        let a = TVar::empty_named(literal!("a"));
        let b = TVar::empty_named(literal!("b"));
        a.add_cell_constraint(array_of(&b));
        b.add_cell_constraint(array_of(&a));
        drop((a, b));
        crate::gc::collect();

        let chain = chain_of_bounds("deep", 20_000);
        drop(chain);
        crate::gc::collect();
    }

    /// A var a merge left forwarding to another cell is that cell to an
    /// ordering, an equality and a hash, open or bound, so the two sort
    /// alike among the members of a union.
    #[test]
    fn a_forwarded_var_orders_as_the_cell_it_stands_for() {
        use netidx_value::Typ;
        use std::hash::{BuildHasher, RandomState};
        let cell = |n: &str| TVar::empty_named(ArcStr::from(n));
        let (a, b, c) = (cell("a"), cell("b"), cell("c"));
        a.bind(Type::TVar(b.clone()));
        let hasher = RandomState::new();
        for (x, y) in [(&a, &b), (&a, &c), (&c, &a)] {
            assert_eq!(x.cmp(y), Ordering::Equal);
            assert!(x == y);
            assert_eq!(hasher.hash_one(x), hasher.hash_one(y));
        }
        for members in [[&a, &c], [&c, &a], [&b, &a]] {
            assert!(members.map(array_of).is_sorted());
        }
        b.bind(Type::Primitive(Typ::I64.into()));
        let d = cell("d");
        d.bind(Type::Primitive(Typ::I64.into()));
        assert_eq!(a.cmp(&d), Ordering::Equal);
        assert!(a == d);
        assert_eq!(hasher.hash_one(&a), hasher.hash_one(&d));
        assert_eq!(c.cmp(&a), Ordering::Less);
        assert_eq!(a.cmp(&c), Ordering::Greater);
    }

    /// Two threads that read one chain of open cells, as two compile tasks
    /// read an earlier task's, each number what they walked: every link
    /// still answers for the links it reaches.
    #[test]
    fn two_threads_walking_one_chain_keep_one_order() {
        for round in 0..300 {
            let chain = chain_of_bounds("s", 200);
            let barrier = std::sync::Barrier::new(2);
            std::thread::scope(|s| {
                for _ in 0..2 {
                    let (chain, barrier) = (&chain, &barrier);
                    s.spawn(move || {
                        let own = TVar::empty_named(literal!("own"));
                        barrier.wait();
                        let from = Type::TVar(chain[0].clone());
                        assert!(!would_cycle_inner(&own.cell(), &from));
                    });
                }
            });
            for w in chain.windows(2) {
                let from = Type::TVar(w[0].clone());
                assert!(would_cycle_inner(&w[1].cell(), &from), "round {round}");
            }
        }
    }

    /// A cell another thread's walk numbered after this walk read its
    /// number may be reached by the numbered cells this walk meets: none
    /// is passed by.
    #[test]
    fn a_target_numbered_since_the_walk_began_is_not_passed_by() {
        let by = Arc::new(ReachOrder::default());
        let first = by.take(2, None).unwrap();
        let above = Place { by: by.clone(), n: first + 1 };
        let target = TVar::empty_named(literal!("t")).cell();
        let mut walk = Numbering::toward(Some(&target));
        assert!(!walk.met(&above, 0));
        target.lock.write().place = Some(Box::new(Place { by, n: first }));
        assert!(walk.met(&above, 0));
        assert!(Numbering::toward(Some(&target)).met(&above, 0));
    }

    /// Threads that read one chain of open cells and write cells of their
    /// own above it, as compile tasks do over an earlier task's cells,
    /// each numbering what it walks: every occurs check answers as a walk
    /// that trusts no number does.
    #[test]
    fn threads_numbering_shared_cells_answer_as_a_fresh_walk_does() {
        let reaches = |from: &TVar, to: &TVar| {
            let mut seen: LPooled<AddrSet> = LPooled::take();
            reached_afresh(&Type::TVar(from.clone()), &mut seen);
            seen.contains(&to.cell_addr())
        };
        for round in 0..24u64 {
            let shared = chain_of_bounds("s", 64);
            let barrier = std::sync::Barrier::new(4);
            std::thread::scope(|s| {
                for thread in 0..4u64 {
                    let (shared, barrier) = (&shared, &barrier);
                    s.spawn(move || {
                        let mut seed = 0x9E3779B97F4A7C15u64 ^ (round * 4 + thread);
                        let mut rand = |n: usize| {
                            seed = seed
                                .wrapping_mul(6364136223846793005)
                                .wrapping_add(1442695040888963407);
                            (seed >> 33) as usize % n
                        };
                        let own = chain_of_bounds("o", 40);
                        let (o, n) = (own.len(), own.len() + shared.len());
                        let any = |i: usize| if i < o { &own[i] } else { &shared[i - o] };
                        barrier.wait();
                        for _ in 0..300 {
                            let (a, b) = (&own[rand(o)], any(rand(n)));
                            match rand(10) {
                                0 => a.add_cell_constraint(array_of(b)),
                                1 if !reaches(b, a) => a.add_lower(Type::TVar(b.clone())),
                                2 if !a.is_bound() && !reaches(b, a) => {
                                    a.bind(array_of(b))
                                }
                                4 => a.unbind(),
                                _ => (),
                            }
                            for _ in 0..4 {
                                let (from, to) = (any(rand(n)), any(rand(n)));
                                let found = would_cycle_inner(
                                    &to.cell(),
                                    &Type::TVar(from.clone()),
                                );
                                assert_eq!(found, reaches(from, to), "round {round}");
                            }
                        }
                    });
                }
            });
        }
    }

    /// The cells `t` reaches by the edges an occurs check walks, each
    /// walked afresh.
    fn reached_afresh(t: &Type, seen: &mut AddrSet) {
        ensure_sufficient(|| match t {
            Type::TVar(tv) => {
                if seen.insert(tv.cell_addr()) {
                    let edges = Toward::Any.edges(&tv.cell().read());
                    edges.iter().for_each(|e| reached_afresh(e, seen))
                }
            }
            t => t.for_each_child(&mut |c| reached_afresh(c, seen)),
        })
    }

    /// A copy of a chain of cells bound each to the next walks each link
    /// once to find where the chain ends, not once per cell that asks.
    #[test]
    fn a_copy_walks_a_forwarding_chain_once() {
        let n = 2000;
        let cells: Vec<TVar> =
            (0..n).map(|i| TVar::empty_named(arcstr::format!("a{i}"))).collect();
        for w in cells.windows(2) {
            w[0].bind(Type::TVar(w[1].clone()))
        }
        let head = Type::TVar(cells[0].clone());
        let end = |t: &Type| match t {
            Type::TVar(tv) => tv.open_cell().expect("open").cell_addr(),
            _ => panic!("a var"),
        };
        let copies = [(|t: &Type| t.reset_tvars()) as fn(&Type) -> Type, |t| {
            t.replace_tvars(&AHashMap::new())
        }];
        for copy in copies {
            CHAIN_STEPS.with(|s| s.set(0));
            let c = copy(&head);
            let steps = CHAIN_STEPS.with(|s| s.get());
            assert!(steps <= 2 * n, "{steps} links walked for a chain of {n}");
            assert_ne!(end(&c), cells[n - 1].cell_addr());
            assert!(matches!(&c, Type::TVar(tv) if tv.name == "a0"));
        }
    }

    /// The end of a long chain is read once while no cell is written, and
    /// again once one is: a bound end is none.
    #[test]
    fn the_end_of_a_long_chain_is_read_once_while_no_cell_is_written() {
        let n = 2000;
        let cells: Vec<TVar> =
            (0..n).map(|i| TVar::empty_named(arcstr::format!("a{i}"))).collect();
        for c in &cells {
            c.set_level(Level::TOP)
        }
        for w in cells.windows(2) {
            w[0].bind(Type::TVar(w[1].clone()))
        }
        let end = cells[n - 1].cell_addr();
        assert_eq!(cells[0].open_cell().unwrap().cell_addr(), end);
        let mut ends = StandingEnds::default();
        CHAIN_STEPS.with(|s| s.set(0));
        for _ in 0..100 {
            assert_eq!(ends.open_cell(&cells[0]), Some(end));
        }
        let steps = CHAIN_STEPS.with(|s| s.get());
        assert!(steps <= n + 8, "{steps} links walked for 100 reads of {n}");
        cells[n - 1].bind(Type::Primitive(netidx_value::Typ::I64.into()));
        assert_eq!(ends.open_cell(&cells[0]), None);
        assert_eq!(cells[0].open_cell(), None);
    }

    /// A copy from each cell of a chain, none of which it copies (a
    /// settle's witnesses, each its own copy), walks no link: a copy that
    /// holds no image yet has no image of the chain's end to name.
    #[test]
    fn copies_from_each_cell_of_a_chain_walk_no_link() {
        let n = 2000;
        let cells: Vec<TVar> =
            (0..n).map(|i| TVar::empty_named(arcstr::format!("a{i}"))).collect();
        for c in &cells {
            c.set_level(Level::TOP)
        }
        for w in cells.windows(2) {
            w[0].bind(Type::TVar(w[1].clone()))
        }
        CHAIN_STEPS.with(|s| s.set(0));
        for c in &cells {
            let t = Type::TVar(c.clone());
            let r = t.reset_tvars_int(&mut LPooled::take(), Fresh::Generic);
            assert!(matches!(&r, Some(Type::TVar(r)) if r.same_cell(c)));
        }
        let steps = CHAIN_STEPS.with(|s| s.get());
        assert!(steps <= 2 * n, "{steps} links walked for {n} copies");
    }

    /// `n` pairs, each of one bound cell twice, the cell holding the pair
    /// below it and the last one `leaf`.
    fn pairs_through_cells(n: usize, leaf: Type) -> Type {
        (0..n).fold(leaf, |t, i| {
            let part = TVar::empty_named(arcstr::format!("p{i}"));
            part.bind(t);
            Type::Tuple(GcSlice::from_iter([Type::TVar(part.clone()), Type::TVar(part)]))
        })
    }

    /// Whether a union stands under a constructor of a pair DAG that
    /// shares its parts through bound cells is asked once per pair of the
    /// nodes the cells hold.
    #[test]
    fn a_split_is_asked_of_a_pair_through_cells_once() {
        let n = 24;
        let leaf = Type::Primitive(netidx_value::Typ::I64.into());
        let t = pairs_through_cells(n, leaf.clone());
        let pred = pairs_through_cells(n, leaf);
        SPLIT_STEPS.with(|s| s.set(0));
        assert!(!t.needs_split(&Env::default(), &pred).unwrap());
        let steps = SPLIT_STEPS.with(|s| s.get());
        assert!(steps <= 4 * n + 128, "{steps} steps over a DAG of depth {n}");
    }

    /// A job a worker runs while its module task waits in a join (stolen
    /// work, possibly another compile's) runs under its spawner's context:
    /// its cells are its spawner's and its decisions are not the waiting
    /// module's. Under the waiting task's context the same decision is
    /// recorded as the module's foreign write and refuses it.
    #[test]
    fn a_stolen_job_runs_under_its_spawners_context() {
        let spawner = TaskContext::current();
        let old = TVar::empty_named(literal!("a"));
        let older = TVar::empty_named(literal!("c"));
        let module = new_task();
        let _task = InTask::enter(module);
        let writes = OwnWrites::enter(module);
        {
            let _cx = spawner.enter();
            assert_eq!(current_task(), TaskId::OUTSIDE);
            old.bind(Type::Bottom);
            assert!(old.is_bound());
        }
        assert_eq!(current_task(), module);
        assert!(writes.foreign().is_none());
        let writes = OwnWrites::enter(module);
        TVar::empty_named(literal!("b")).bind(Type::Bottom);
        assert!(writes.foreign().is_none(), "a cell of the module's own");
        let writes = OwnWrites::enter(module);
        older.bind(Type::Bottom);
        let w = writes.foreign().expect("an earlier task's cell, decided by the module");
        assert!(!older.is_bound(), "a decision about an earlier task's cell is not made");
        assert!(w.held_by(&Type::Tuple(GcSlice::from_iter([Type::TVar(older.clone())]))));
        assert!(!w.held_by(&Type::TVar(old.clone())), "the write names its own cell");
    }

    /// A task's decisions about earlier cells are recorded, each once with
    /// what it would have made the cell, and the type holding a cell is
    /// declared with that.
    #[test]
    fn foreign_decisions_record_what_they_would_make() {
        let i64 = Type::Primitive(netidx_value::Typ::I64.into());
        let string = Type::Primitive(netidx_value::Typ::String.into());
        let (a, b) = (TVar::empty_named(literal!("a")), TVar::empty_named(literal!("b")));
        let module = new_task();
        let _task = InTask::enter(module);
        let writes = OwnWrites::enter_input(module);
        a.bind(i64.clone());
        a.bind(string.clone());
        b.add_lower(string.clone());
        assert!(!a.is_bound() && !b.is_bound());
        let all = writes.foreigns();
        assert_eq!(all.len(), 2, "one record per cell");
        let held = Type::Tuple(GcSlice::from_iter([
            Type::TVar(a.clone()),
            Type::TVar(b.clone()),
        ]));
        let declared = all[0].declared(&held).expect("a's write said what it would make");
        let Type::Tuple(parts) = &declared else { panic!() };
        assert_eq!(parts[0], i64, "the first decision about a cell is the one kept");
        assert!(matches!(&parts[1], Type::TVar(v) if v.same_cell(&b)));
        assert!(
            all[1].declared(&Type::TVar(a.clone())).is_none(),
            "b's cell is not held"
        );
    }

    /// A copy knows what the source's checks learned of each cell.
    #[test]
    fn a_copy_keeps_its_cells_facts() {
        let tv = TVar::empty_named(literal!("a"));
        tv.bind(Type::Bottom);
        let all = CellFact::BottomRequired | CellFact::BottomFed;
        tv.cell().write().facts = all;
        let copy = Type::TVar(tv.clone()).reset_tvars();
        let Type::TVar(copy) = &copy else { panic!() };
        assert!(!copy.same_cell(&tv));
        assert_eq!(copy.cell().read().facts, all);
    }

    /// A load's reopening of its signature's cells leaves what an
    /// input's end settled as it was decided.
    #[test]
    fn unbinding_leaves_a_settled_cell() {
        let i64 = Type::Primitive(netidx_value::Typ::I64.into());
        let [settled, open] = ["s", "o"].map(|n| TVar::empty_named(n.into()));
        settled.bind(i64.clone());
        settled.mark_settled();
        open.bind(i64.clone());
        let t = Type::Tuple(GcSlice::from_iter([
            Type::TVar(settled.clone()),
            Type::TVar(open.clone()),
        ]));
        t.unbind_tvars();
        assert_eq!(settled.binding(), Some(i64));
        assert!(!open.is_bound());
    }

    /// A union's cells print as what they hold, so two cells bound to one
    /// type, or two names of one cell, print once.
    #[test]
    fn cells_bound_alike_print_once() {
        let i64 = Type::Primitive(netidx_value::Typ::I64.into());
        let string = Type::Primitive(netidx_value::Typ::String.into());
        let (a, b) =
            (TVar::empty_named(literal!("_1")), TVar::empty_named(literal!("_2")));
        a.bind(Type::Array(Gc::new(i64.clone())));
        b.bind(Type::Array(Gc::new(i64.clone())));
        let c = TVar::empty_named(literal!("_3"));
        let d = c.renamed(literal!("_4"));
        let shown = |members: Vec<Type>| {
            crate::format_with_flags(PrintFlag::DerefTVars, || {
                Type::Set(GcSlice::from_iter(members)).to_string()
            })
        };
        assert_eq!(
            shown(vec![Type::TVar(a.clone()), Type::TVar(b.clone())]),
            "Array<i64>"
        );
        assert_eq!(
            shown(vec![Type::TVar(a), string.clone(), Type::TVar(b)]),
            "[Array<i64>, string]"
        );
        assert_eq!(shown(vec![Type::TVar(c), Type::TVar(d)]), "'_1: unbound");
        assert_eq!(shown(vec![i64, string]), "[i64, string]");
    }

    /// A type as a program writes it: a bound cell its binding, an open one
    /// the union of its lower bounds, a named one its name, one the program
    /// wrote its variable; one the checker made up has no written form.
    #[test]
    fn written_form_writes_each_cell() {
        let i64 = Type::Primitive(netidx_value::Typ::I64.into());
        let (bound, below, named, open) = (
            TVar::empty_named(literal!("_1")),
            TVar::empty_named(literal!("_2")),
            TVar::empty_named(literal!("_3")),
            TVar::empty_named(literal!("_4")),
        );
        bound.bind(Type::Array(Gc::new(Type::TVar(named.clone()))));
        below.add_lower(i64.clone());
        below.add_lower(Type::Array(Gc::new(i64.clone())));
        let t = Type::Tuple(GcSlice::from_iter(
            [&bound, &below, &open].map(|tv| Type::TVar(tv.clone())),
        ));
        let x = Type::TVar(TVar::empty_named(literal!("x")));
        let mut name = |tv: &TVar| tv.same_cell(&named).then(|| x.clone());
        assert_eq!(t.written_form(&mut name), None);
        let t = Type::Tuple(GcSlice::from_iter(
            [&bound, &below].map(|tv| Type::TVar(tv.clone())),
        ));
        let written = t.written_form(&mut name).unwrap();
        assert_eq!(written.to_string(), "(Array<'x>, [i64, Array<i64>])");
        let a = Type::TVar(TVar::empty_named(literal!("a")));
        assert_eq!(a.written_form(&mut |_| None).unwrap().to_string(), "'a");
        let i64_null = Type::Primitive(netidx_value::Typ::I64 | netidx_value::Typ::Null);
        let both = Type::Set(GcSlice::from_iter([i64, i64_null]));
        assert_eq!(both.written_form(&mut |_| None).unwrap().to_string(), "[i64, null]");
    }

    /// A copy's nested fn type collects the lambdas checked against the
    /// copy alone.
    #[test]
    fn replaced_nested_fn_has_its_own_lambda_ids() {
        let t = crate::expr::parser::parse_type("{f: fn(x: i64) -> i64, g: 'a}").unwrap();
        let mut known: AHashMap<ArcStr, Type> = AHashMap::default();
        known.insert(literal!("a"), Type::Any);
        let copy = t.replace_tvars(&known);
        let ids = |t: &Type| match t {
            Type::Struct(fs) => match &fs[0].1 {
                Type::Fn(ft) => ft.lambda_ids.addr(),
                t => panic!("{t:?}"),
            },
            t => panic!("{t:?}"),
        };
        assert_ne!(ids(&t), ids(&copy));
    }

    /// Each scoping of a written type, a function type or one nested in a
    /// struct, has a node of its own, tvars or not.
    #[test]
    fn scoped_fn_types_have_their_own_lambda_ids() {
        let root = ModPath::root();
        let addr = |t: &Type| match t {
            Type::Fn(ft) => ft.lambda_ids.addr(),
            Type::Struct(fs) => match &fs[0].1 {
                Type::Fn(ft) => ft.lambda_ids.addr(),
                t => panic!("{t:?}"),
            },
            t => panic!("{t:?}"),
        };
        for src in [
            "fn(?#d: 'q, x: i64) -> string",
            "fn(x: i64) -> string",
            "{f: fn(?#d: 'q, x: i64) -> string}",
            "{f: fn(x: i64) -> string}",
        ] {
            let t = crate::expr::parser::parse_type(src).unwrap();
            let (a, b) = (t.scope_refs(&root), t.scope_refs(&root));
            assert_ne!(addr(&a), addr(&b), "{src}");
            assert_ne!(addr(&a), addr(&t), "{src}");
        }
    }

    #[test]
    fn settled_cause_blames_only_when_opening_settled_lifts_refusal() {
        use netidx_value::Typ;
        let mut env = Env::default();
        let settled = TVar::empty_named(literal!("_1"));
        settled.bind(Type::Bottom);
        settled.mark_settled();
        let arr_settled = Type::Array(Gc::new(Type::TVar(settled)));
        let ori = Arc::new(Origin::unspecified("let e = []"));
        env.bind_variable(
            &ModPath::root(),
            "e",
            arr_settled.clone(),
            crate::SourcePosition { line: 1, column: 5 },
            ori,
        );
        let prim = |t: Typ| Type::Primitive(t.into());
        let set = |ts: Vec<Type>| Type::Set(GcSlice::from_iter(ts));
        let tuple = |ts: Vec<Type>| Type::Tuple(GcSlice::from_iter(ts));
        let arr_i64 = Type::Array(Gc::new(prim(Typ::I64)));
        let arr_str = Type::Array(Gc::new(prim(Typ::String)));

        // Unrelated union member (f64) fails [string, i64]: opening e does not lift it.
        let v = set(vec![arr_settled.clone(), prim(Typ::F64)]);
        let s = set(vec![prim(Typ::String), prim(Typ::I64)]);
        assert!(settled_cause_note(&env, &s, &v, false).is_none());

        // Unrelated tuple element (string vs i64) fails even with settled container part.
        let tc = tuple(vec![prim(Typ::I64), arr_settled.clone()]);
        let tv = tuple(vec![prim(Typ::String), arr_i64.clone()]);
        assert!(settled_cause_note(&env, &tc, &tv, false).is_none());

        // Union where settled-⊥ container member is the sole cause attaches the note.
        let uc = set(vec![prim(Typ::I64), arr_settled.clone()]);
        let uv = set(vec![prim(Typ::I64), arr_str.clone()]);
        let note = settled_cause_note(&env, &uc, &uv, false).expect("settled cause");
        assert!(note.contains("`e`"), "{note}");

        // Invariant &mut over a union blames settled-⊥ when other members match, not otherwise.
        let mr_ok = Type::ByRef(
            Mutability::Mut,
            Gc::new(set(vec![prim(Typ::F64), arr_i64.clone()])),
        );
        let mr_v = Type::ByRef(Mutability::Mut, Gc::new(v.clone()));
        let note = settled_cause_note(&env, &mr_ok, &mr_v, false).expect("mut union");
        assert!(note.contains("`e`"), "{note}");
        let mr_bad = Type::ByRef(
            Mutability::Mut,
            Gc::new(set(vec![prim(Typ::String), arr_i64.clone()])),
        );
        assert!(settled_cause_note(&env, &mr_bad, &mr_v, false).is_none());

        // Exact mode blames settled-⊥ on contained side; covariant mode does not.
        assert!(settled_cause_note(&env, &arr_i64, &arr_settled, false).is_none());
        assert!(settled_cause_note(&env, &arr_i64, &arr_settled, true).is_some());

        // A cell settled at its upper bound (`Number`) is blamed when a narrower
        // type (`i64`) fits its bound, and not blamed when an incompatible type
        // (`string`) would fail even with the cell open.
        let num = Type::Primitive(Typ::number());
        let q = TVar::empty_named(literal!("q"));
        q.add_cell_constraint(num.clone());
        q.bind(num);
        q.mark_demanded();
        q.mark_settled();
        let fn_of = |a: Type, r: Type| {
            Type::Fn(Gc::new(FnType {
                args: GcSlice::from_iter([crate::typ::FnArgType {
                    kind: crate::typ::FnArgKind::Positional { name: None },
                    typ: a,
                }]),
                vargs: None,
                rtype: r,
                throws: Type::Bottom,
                explicit_throws: false,
                quantifiers: Arc::from_iter([]),
                lambda_ids: Default::default(),
            }))
        };
        let fn_q = fn_of(Type::TVar(q.clone()), Type::TVar(q));
        let arr_fn_q = Type::Array(Gc::new(fn_q.clone()));
        env.bind_variable(
            &ModPath::root(),
            "a",
            arr_fn_q,
            crate::SourcePosition { line: 1, column: 20 },
            Arc::new(Origin::unspecified("let (k, w) = { let a = [g, g]; ... }")),
        );
        let fn_i64 = fn_of(prim(Typ::I64), prim(Typ::I64));
        let note =
            settled_cause_note(&env, &fn_i64, &fn_q, false).expect("settled at bound");
        assert!(note.contains("`a`"), "{note}");
        let fn_str = fn_of(prim(Typ::String), prim(Typ::String));
        assert!(settled_cause_note(&env, &fn_str, &fn_q, false).is_none());
    }

    #[test]
    fn cell_addr_is_monotonic_and_disjoint_from_node_tags() {
        let mut seen = ahash::AHashSet::default();
        for _ in 0..64 {
            let tv = TVar::default();
            let addr = tv.cell_addr();
            assert_eq!(addr & 0b111, 0b111);
            assert!(seen.insert(addr), "cell_addr reused after cell drop: {addr}");
        }
    }

    #[test]
    fn generated_cells_number_per_message_from_one() {
        let a = TVar::empty_named(literal!("_8144"));
        let b = TVar::empty_named(literal!("_9999"));
        let c = TVar::empty_named(literal!("_8144"));
        let t = Type::Tuple(GcSlice::from_iter([
            Type::TVar(a.clone()),
            Type::TVar(b),
            Type::TVar(a),
            Type::TVar(c),
        ]));
        let flags = PrintFlag::DerefTVars | PrintFlag::ReplacePrims;
        let first = crate::format_with_flags(flags, || format!("{t}"));
        assert_eq!(first, "('_1: unbound, '_2: unbound, '_1: unbound, '_3: unbound)");
        let second = crate::format_with_flags(flags, || format!("{t}"));
        assert_eq!(second, first);
    }

    #[test]
    fn claim_at_same_or_deeper_level_avoids_write_lock() {
        let top = TVar::empty_named(literal!("top"));
        top.set_level(Level::TOP);
        let by = Arc::new(ReachOrder::default());
        let n = by.take(1, None).unwrap();
        top.cell().lock.write().place = Some(Box::new(Place { by, n }));
        assert!(top.cell().read().place.is_some());
        let before = cell_writes();
        let deeper = Level::Def { depth: 1, owner: LambdaId::new() };
        top.claim(Level::TOP);
        top.claim(deeper);
        assert_eq!(cell_writes(), before);
        assert!(top.cell().read().place.is_some());

        let deep = TVar::empty_named(literal!("deep"));
        deep.set_level(deeper);
        let before = cell_writes();
        deep.claim(Level::TOP);
        assert_eq!(deep.level(), Level::TOP);
        assert!(cell_writes() > before);
    }

    #[test]
    fn undeclared_bound_uses_written_form_and_skips_self_reaching_conjunct() {
        let env = Env::default();
        let a = TVar::empty_named(literal!("a"));
        let d = TVar::empty_named(literal!("d"));
        a.add_cell_constraint(Type::Any);
        d.add_cell_constraint(Type::Any);
        let _ga = a.open_rigid();
        let _gd = d.open_rigid();
        let _decl = Declaring::enter([a.clone(), d.clone()]);

        let b = TVar::empty_named(literal!("b"));
        b.add_cell_constraint(array_of(&d));
        let err = Type::TVar(b).check_contains(&env, &Type::TVar(a.clone())).unwrap_err();
        let msg = format!("{err}");
        let note = msg.split_once(": the body needs").expect("note present").1;
        assert_eq!(
            note,
            " 'a within Array<'d>, which the signature does not declare: write 'a: \
             Array<'d>"
        );

        let b_self = TVar::empty_named(literal!("b"));
        b_self.add_cell_constraint(array_of(&a));
        let err = Type::TVar(b_self).check_contains(&env, &Type::TVar(a)).unwrap_err();
        let msg = format!("{err}");
        assert!(!msg.contains("the body needs"), "{msg}");
        assert!(!msg.contains("write 'a: Array<'a>"), "{msg}");
    }

    #[test]
    fn undeclared_bound_for_lowered_trait_param_names_parameter() {
        let env = Env::default();
        let s = TVar::empty_named(literal!("#s"));
        let show = Type::Primitive(netidx_value::Typ::number());
        s.add_cell_constraint(show);
        let _gs = s.open_rigid();
        let _decl = Declaring::enter([s.clone()]);
        let tag_j =
            Type::Variant(literal!("J"), GcSlice::from_iter([]), Default::default());
        let note = s.undeclared_bound(&env, &[&tag_j]);
        assert_eq!(
            note,
            "the body needs `s` within `J, which the signature does not declare: write \
             'a: Number + `J |s: 'a|"
        );

        let existing_a = TVar::empty_named(literal!("a"));
        let _decl2 = Declaring::enter([existing_a]);
        let note2 = s.undeclared_bound(&env, &[&tag_j]);
        assert_eq!(
            note2,
            "the body needs `s` within `J, which the signature does not declare: write \
             'a1: Number + `J |s: 'a1|"
        );
    }

    #[test]
    fn declared_variable_keeps_its_name_while_callees_copy_numbers_apart() {
        let env = Env::default();
        let prog_a = TVar::empty_named(literal!("a"));
        prog_a.add_cell_constraint(Type::Any);
        let _gp = prog_a.open_rigid();
        let _decl = Declaring::enter([prog_a.clone()]);

        let callee_a = TVar::empty_named(literal!("a"));
        callee_a.add_cell_constraint(Type::Primitive(netidx_value::Typ::number()));
        let err = Type::TVar(callee_a)
            .check_contains(&env, &Type::TVar(prog_a.clone()))
            .unwrap_err();
        assert_eq!(
            format!("{err}"),
            "type mismatch 'a1: unbound within Number does not contain 'a: unbound \
             within Any: the body needs 'a within Number, which the signature does not \
             declare: write 'a: Number"
        );

        let _check = crate::typ::bounds::Check::begin();
        let disc_a = TVar::empty_named(literal!("a"));
        disc_a.add_cell_constraint(Type::Bound(Bound::Discernible));
        let err =
            Type::TVar(disc_a).check_contains(&env, &Type::TVar(prog_a)).unwrap_err();
        let msg = format!("{err}");
        assert!(msg.contains("the body needs 'a within Discernible"), "{msg}");
        assert!(!msg.contains("'a1: unbound within Any"), "{msg}");
    }

    #[test]
    fn add_lower_and_tvar_comparisons_handle_nested_cells_and_unions() {
        use netidx_value::Typ;
        use std::hash::{BuildHasher, RandomState};
        let i64 = Type::Primitive(Typ::I64.into());
        let string = Type::Primitive(Typ::String.into());
        let x = TVar::empty_named(literal!("x"));
        x.add_lower(i64.clone());
        x.add_lower(i64.clone());
        assert_eq!(x.cell_lower().len(), 1);
        let union = Type::Set(GcSlice::from_iter([i64.clone(), string.clone()]));
        x.add_lower(union.clone());
        assert_eq!(x.cell_lower().len(), 1);
        assert_eq!(x.cell_lower()[0], union);
        x.add_lower(string.clone());
        assert_eq!(x.cell_lower().len(), 1);

        let a = TVar::empty_named(literal!("a"));
        let b = TVar::empty_named(literal!("b"));
        let inner = TVar::empty_named(literal!("in"));
        inner.bind(i64.clone());
        a.bind(array_of(&inner));
        b.bind(array_of(&inner));
        assert_eq!(a, b);
        assert_eq!(a.cmp(&b), Ordering::Equal);
        let hasher = RandomState::new();
        assert_eq!(hasher.hash_one(&a), hasher.hash_one(&b));
    }

    #[test]
    fn requires_and_mark_settled_respect_bounds_and_task_ownership() {
        let tv = TVar::empty_named(literal!("v"));
        assert!(!tv.requires(Bound::Concrete));
        assert!(!tv.requires_concrete());
        assert!(!tv.requires_data());
        tv.add_cell_constraint(Type::Bound(Bound::Concrete));
        assert!(tv.requires_concrete());
        assert!(!tv.requires_data());
        tv.add_cell_constraint(Type::Bound(Bound::Data));
        assert!(tv.requires_data());

        let old = TVar::empty_named(literal!("old"));
        old.bind(Type::Bottom);
        let task = new_task();
        let _in_task = InTask::enter(task);
        let _writes = OwnWrites::enter(task);
        old.mark_settled();
        assert!(!old.settled_bottom());

        let own = TVar::empty_named(literal!("own"));
        own.bind(Type::Bottom);
        own.mark_settled();
        assert!(own.settled_bottom());
    }

    #[test]
    fn reaches_cell_and_check_tvars_declared_cover_composite_shapes() {
        let a = TVar::empty_named(literal!("a"));
        let b = TVar::empty_named(literal!("b"));
        let bound = TVar::empty_named(literal!("c"));
        bound.bind(array_of(&a));
        let t = Type::Tuple(GcSlice::from_iter([Type::TVar(bound)]));
        assert!(t.reaches_cell(a.cell_addr()));
        assert!(!t.reaches_cell(b.cell_addr()));

        let mut decl = AHashSet::default();
        decl.insert(literal!("a"));
        let ok = crate::expr::parser::parse_type("([Array<'a>, i64], {k: 'a})").unwrap();
        assert!(ok.check_tvars_declared(&decl).is_ok());
        let bad = crate::expr::parser::parse_type("([Array<'a>, i64], {k: 'b})").unwrap();
        assert!(bad.check_tvars_declared(&decl).is_err());
    }

    #[test]
    fn narrow_pattern_over_nested_recursive_union_scales_linearly() {
        let depth = 20;
        let build_nested = |d: usize, leaf: Type| {
            (0..d).fold(leaf, |acc, _| {
                let w = TVar::default();
                Type::Tuple(GcSlice::from_iter([acc, Type::TVar(w)]))
            })
        };

        let (env1, t1) =
            Env::typed_at_root(&[("T", "[(T, i64), ([T, null], string), null]")], "T")
                .unwrap();
        let pred1 = build_nested(depth, Type::TVar(TVar::empty_named(literal!("v"))));
        NARROW_STEPS.with(|n| n.set(0));
        assert!(t1.narrow_pattern(&env1, &pred1).unwrap());
        let steps1 = NARROW_STEPS.with(|n| n.get());
        assert!(steps1 <= 20 * depth, "{steps1} steps for depth {depth}");

        let miss1 = build_nested(depth, Type::Primitive(netidx_value::Typ::Bool.into()));
        NARROW_STEPS.with(|n| n.set(0));
        assert!(!t1.narrow_pattern(&env1, &miss1).unwrap());
        let miss_steps = NARROW_STEPS.with(|n| n.get());
        assert!(miss_steps <= 20 * depth, "{miss_steps} steps for depth {depth}");

        let (env2, t2) = Env::typed_at_root(
            &[("T", "[(T, i64), (U, string)]"), ("U", "[(T, bool), (U, f64)]")],
            "T",
        )
        .unwrap();
        let pred2 = build_nested(depth, Type::TVar(TVar::empty_named(literal!("v"))));
        NARROW_STEPS.with(|n| n.set(0));
        assert!(t2.narrow_pattern(&env2, &pred2).unwrap());
        let steps2 = NARROW_STEPS.with(|n| n.get());
        assert!(steps2 <= 20 * depth, "{steps2} steps for depth {depth}");
    }

    #[test]
    fn narrow_pattern_memo_preserves_open_cell_identity_and_correlated_parts() {
        use netidx_value::Typ;
        let env = Env::default();
        let prim = |t: Typ| Type::Primitive(t.into());
        let i64_or_str =
            Type::Set(GcSlice::from_iter([prim(Typ::I64), prim(Typ::String)]));

        // Distinct unbound cells in an open scrutinee must not collide under the
        // memo even when both parts narrow against the same shared sub-predicate.
        let a = TVar::empty_named(literal!("a"));
        a.add_cell_constraint(prim(Typ::I64));
        let b = TVar::empty_named(literal!("b"));
        b.add_cell_constraint(prim(Typ::String));
        let sub = Type::Tuple(GcSlice::from_iter([
            Type::Array(Gc::new(prim(Typ::I64))),
            Type::TVar(TVar::default()),
        ]));
        let pair_pred = Type::Tuple(GcSlice::from_iter([sub.clone(), sub]));
        let scrut_bad = Type::Tuple(GcSlice::from_iter([
            Type::Tuple(GcSlice::from_iter([array_of(&a), i64_or_str.clone()])),
            Type::Tuple(GcSlice::from_iter([array_of(&b), i64_or_str.clone()])),
        ]));
        let scrut_ok = Type::Tuple(GcSlice::from_iter([
            Type::Tuple(GcSlice::from_iter([array_of(&a), i64_or_str.clone()])),
            Type::Tuple(GcSlice::from_iter([array_of(&a), i64_or_str.clone()])),
        ]));
        assert!(!scrut_bad.narrow_pattern(&env, &pair_pred).unwrap());
        assert!(scrut_ok.narrow_pattern(&env, &pair_pred).unwrap());

        // Correlated member parts: (i64, f64) matches neither ([i64, f64], string)
        // nor (bool, f64).
        let corr = Type::Set(GcSlice::from_iter([
            Type::Tuple(GcSlice::from_iter([
                Type::Set(GcSlice::from_iter([prim(Typ::I64), prim(Typ::F64)])),
                prim(Typ::String),
            ])),
            Type::Tuple(GcSlice::from_iter([prim(Typ::Bool), prim(Typ::F64)])),
        ]));
        let bad_corr = Type::Tuple(GcSlice::from_iter([prim(Typ::I64), prim(Typ::F64)]));
        let good_corr =
            Type::Tuple(GcSlice::from_iter([prim(Typ::I64), prim(Typ::String)]));
        assert!(!corr.narrow_pattern(&env, &bad_corr).unwrap());
        assert!(corr.narrow_pattern(&env, &good_corr).unwrap());

        // Closed scrutinee with a shared open sub-predicate across distinct siblings.
        let sub_open = Type::Tuple(GcSlice::from_iter([
            prim(Typ::I64),
            Type::TVar(TVar::default()),
        ]));
        let closed_pred = Type::Tuple(GcSlice::from_iter([sub_open.clone(), sub_open]));
        let bool_or_str =
            Type::Set(GcSlice::from_iter([prim(Typ::Bool), prim(Typ::String)]));
        let i64_or_bool =
            Type::Set(GcSlice::from_iter([prim(Typ::I64), prim(Typ::Bool)]));
        let closed_bad = Type::Tuple(GcSlice::from_iter([
            Type::Tuple(GcSlice::from_iter([i64_or_str.clone(), prim(Typ::I64)])),
            Type::Tuple(GcSlice::from_iter([bool_or_str, prim(Typ::I64)])),
        ]));
        let closed_ok = Type::Tuple(GcSlice::from_iter([
            Type::Tuple(GcSlice::from_iter([i64_or_str, prim(Typ::I64)])),
            Type::Tuple(GcSlice::from_iter([i64_or_bool, prim(Typ::I64)])),
        ]));
        assert!(!closed_bad.narrow_pattern(&env, &closed_pred).unwrap());
        assert!(closed_ok.narrow_pattern(&env, &closed_pred).unwrap());

        // fresh_image preserves open-cell alias topology.
        let (x, y, z) = (TVar::default(), TVar::default(), TVar::default());
        let aliased =
            Type::Tuple(GcSlice::from_iter([Type::TVar(x.clone()), Type::TVar(x)]));
        let aliased_copy = Type::Tuple(GcSlice::from_iter([
            Type::TVar(y.clone()),
            Type::TVar(y.clone()),
        ]));
        let unaliased = Type::Tuple(GcSlice::from_iter([Type::TVar(y), Type::TVar(z)]));
        let mut walk = Narrowing::new();
        assert!(fresh_image(
            &aliased,
            &aliased_copy,
            &mut walk,
            &mut SmallVec::new(),
            &mut SmallVec::new(),
        ));
        assert!(!fresh_image(
            &aliased,
            &unaliased,
            &mut walk,
            &mut SmallVec::new(),
            &mut SmallVec::new(),
        ));
        assert!(!fresh_image(
            &unaliased,
            &aliased_copy,
            &mut walk,
            &mut SmallVec::new(),
            &mut SmallVec::new(),
        ));
    }
}

thread_local! {
    /// The cells whose contents the syntax codec is writing, innermost
    /// last.
    static WRITING: RefCell<SmallVec<[usize; 8]>> = RefCell::new(SmallVec::new());
}

/// What the syntax codec writes of `tv`'s cell, its bound and what it declares;
/// `None` for a cell met inside its own contents, which has no syntax: the
/// parser refuses a bound that reaches its own variable.
fn cell_contents<R>(tv: &TVar, f: impl FnOnce(Option<&Type>, &[Type]) -> R) -> Option<R> {
    struct Writing;
    impl Drop for Writing {
        fn drop(&mut self) {
            WRITING.with_borrow_mut(|w| w.pop());
        }
    }
    let cell = tv.cell();
    let key = cell.addr();
    if WRITING.with_borrow(|w| w.contains(&key)) {
        return None;
    }
    WRITING.with_borrow_mut(|w| w.push(key));
    let _writing = Writing;
    let cell = cell.read();
    Some(f(cell.binding.as_ref(), cell.above.declared()))
}

/// Under an image session the wrapper and its cell are shared objects
/// ([`image::tvar_encode`]); the syntax codec writes the cell's
/// contents (`Option<Type>`, then `Vec<Type>`) and mints a fresh variable.
impl Pack for TVar {
    fn encoded_len(&self) -> usize {
        if image::is_encoding() {
            return image::tvar_len(self);
        }
        self.name.encoded_len()
            + cell_contents(self, |bound, constraints| {
                1 + bound.map_or(0, |t| t.encoded_len())
                    + constraints
                        .iter()
                        .fold(pack::varint_len(constraints.len() as u64), |n, t| {
                            n + t.encoded_len()
                        })
            })
            .unwrap_or(0)
    }

    fn encode(&self, buf: &mut impl BufMut) -> Result<(), PackError> {
        if image::is_encoding() {
            return image::tvar_encode(self, buf);
        }
        self.name.encode(buf)?;
        cell_contents(self, |bound, constraints| {
            match bound {
                None => buf.put_u8(0),
                Some(t) => {
                    buf.put_u8(1);
                    t.encode(buf)?
                }
            }
            pack::encode_varint(constraints.len() as u64, buf);
            constraints.iter().try_for_each(|t| t.encode(buf))
        })
        .unwrap_or(Err(PackError::InvalidFormat))
    }

    fn decode(buf: &mut impl Buf) -> Result<Self, PackError> {
        if image::is_decoding() {
            return image::tvar_decode(buf);
        }
        let name = <ArcStr as Pack>::decode(buf)?;
        let bound = <Option<Type> as Pack>::decode(buf)?;
        let constraints = <Vec<Type> as Pack>::decode(buf)?;
        // A fresh id is sound: the typechecker re-aliases same-named tvars
        // within a scope.
        let tv = TVar::empty_generic(name);
        if let Some(t) = bound {
            tv.bind(t)
        }
        {
            let cell = tv.cell();
            let mut cell = cell.write();
            for c in constraints {
                cell.above.add_declared(c);
            }
        }
        Ok(tv)
    }
}

/// What a type read as a union counts of its members.
#[derive(Clone, Copy)]
enum Measure {
    /// Every member; a primitive set by its flags, `Any` as several.
    Members,
    /// The numeric members; a primitive set by its numeric flags, `Any`
    /// as several.
    Numbers,
}

/// Why a union's rigid member keeps it from being one type.
enum Apart {
    BesideKnown,
    TwoRigid,
}

/// A type read as a union ([`Type::union_parts`]): how many known members
/// it has by its measure, the first of them, and its open cells.
struct UnionParts {
    measure: Measure,
    known: usize,
    first: Option<Type>,
    open: SmallVec<[TVar; 2]>,
    /// The primitives and the other members counted so far: a member
    /// met twice is one.
    prims: BitFlags<netidx_value::Typ>,
    others: SmallVec<[Type; 2]>,
}

impl UnionParts {
    fn new(measure: Measure) -> Self {
        Self {
            measure,
            known: 0,
            first: None,
            open: SmallVec::new(),
            prims: BitFlags::empty(),
            others: SmallVec::new(),
        }
    }

    /// A rigid open member that cannot be made one type with the rest:
    /// beside a known member, or beside another rigid cell.
    fn rigid_apart(&self) -> Option<Apart> {
        let mut rigid = self.open.iter().filter(|tv| tv.is_rigid());
        let a = rigid.next()?;
        match self.known > 0 {
            true => Some(Apart::BesideKnown),
            false => {
                rigid.any(|b| b.cell_addr() != a.cell_addr()).then_some(Apart::TwoRigid)
            }
        }
    }

    /// Count each rigid open member, a fixed signature's variable, as the
    /// numeric types its caller may pick: those every type among its
    /// conjuncts holds as a member (any, where a member of the conjunct
    /// is `Any` or open), or one more where a conjunct implies
    /// `OneNumber` and several of them are new.
    fn count_rigid_numbers(&mut self, env: &Env, rigid: RigidCheck) -> Result<()> {
        let one_number = Type::Bound(Bound::OneNumber);
        let open = mem::take(&mut self.open);
        for (i, tv) in open.iter().enumerate() {
            if !rigid.is_fixed(tv) || open[..i].iter().any(|o| o.same_cell(tv)) {
                continue;
            }
            let mut numbers = netidx_value::Typ::number();
            for c in tv.cell_above().iter() {
                if !(c.is_predicate() || c.is_trait_ref(env)) {
                    let mut own = UnionParts::new(Measure::Numbers);
                    c.union_parts(Some((env, false)), &mut own)?;
                    // `known` beyond the numeric primitives is an `Any` member
                    let named = (own.prims & netidx_value::Typ::number()).len();
                    if own.open.is_empty() && own.known == named {
                        numbers &= own.prims
                    }
                }
            }
            let new = (numbers & !self.prims).len();
            if new > 1 && tv.conjunct_implies(env, &one_number)? {
                self.known += 1
            } else {
                self.prims |= numbers;
                self.known += new
            }
        }
        self.open = open;
        Ok(())
    }

    /// Whether `t` is a member counted already.
    fn same_member(&mut self, t: &Type) -> bool {
        self.others.iter().any(|o| union_identical(o, t))
    }

    fn member(&mut self, t: &Type) {
        let n = match (self.measure, t) {
            (measure, Type::Primitive(p)) => {
                let new = *p & !self.prims;
                self.prims |= *p;
                match measure {
                    Measure::Members => new.len(),
                    Measure::Numbers => (new & netidx_value::Typ::number()).len(),
                }
            }
            (_, Type::Any) => 2,
            (_, t) if self.same_member(t) => 0,
            (measure, t) => {
                self.others.push(t.clone());
                match measure {
                    Measure::Members => 1,
                    Measure::Numbers => 0,
                }
            }
        };
        self.known += n;
        if n > 0 && self.first.is_none() {
            self.first = Some(t.clone())
        }
    }
}
