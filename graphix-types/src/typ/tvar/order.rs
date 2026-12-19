#[cfg(test)]
use super::CYCLE_CELLS;
use super::{CellRef, Judgment, Kept, TCell, TVar, ground_epoch, task::CellLock};
use crate::{
    AddrMap, AddrSet,
    stack::ensure_sufficient,
    typ::{DefaultType, FnArgKind, Mutability, Type, node_addr},
};
use ahash::AHashSet;
use parking_lot::Mutex;
use poolshark::local::LPooled;
use smallvec::SmallVec;
use std::{collections::hash_map::Entry, ops::ControlFlow};
use triomphe::Arc;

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
    if t.is_tvar_free() {
        return true;
    }
    ensure_sufficient(|| {
        if let Some(node) = node_addr(t)
            && !seen.insert(node)
        {
            return true;
        }
        match t {
            Type::Rigid(_) => false,
            Type::Scheme(sr) => {
                if !sr.has_external_vars() {
                    return true;
                }
                let mut ok = true;
                sr.graph.for_each_external(&mut |ext| {
                    ok = ok && reaches_no_open_cell(ext, epoch, seen, walked);
                });
                ok
            }
            Type::Ref(r) => {
                r.params.iter().all(|p| reaches_no_open_cell(p, epoch, seen, walked))
            }
            Type::TVar(tv) => {
                let addr = tv.cell_addr();
                if !seen.insert(addr) {
                    return true;
                }
                if !tv.is_bound() {
                    return false;
                }
                if tv.ground_now() {
                    return true;
                }
                let (binding, cons, below) = match tv.peek(|c| match &c.binding {
                    None => Err(false),
                    Some(_) if c.ground == epoch => Err(true),
                    Some(b) => Ok((
                        b.clone(),
                        SmallVec::<[Type; 1]>::from(c.above.all()),
                        c.lower.clone(),
                    )),
                }) {
                    Ok(v) => v,
                    Err(done) => return done,
                };
                walked.push(tv.cell());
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

fn mark_one_ground(cell: &CellLock, epoch: u64) {
    let mut c = cell.lock.write();
    if c.binding.is_some() && c.ground < epoch {
        c.ground = epoch;
        c.kept = Kept::default();
        c.of_binding = None;
        cell.set_ground(epoch);
    }
}

/// What [`TVar::ground_judgment`] found of a cell.
pub(super) enum Ground {
    /// Not proved ground now.
    Unproved,
    /// Ground, and judged: whether the judgment found something. A
    /// [`TVar::ground_verdict`] keeps only what found nothing.
    Kept(bool),
    /// Ground, its binding not judged so.
    Unjudged { binding: Type, epoch: u64 },
}

/// Keep judgment `j` of `cell`'s ground binding, made at `epoch`, while
/// that proof stands.
pub(super) fn keep_judgment(cell: &CellLock, epoch: u64, j: Judgment, found: bool) {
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
    pub(super) by: Arc<ReachOrder>,
    pub(super) n: u64,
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
    pub(super) fn take(&self, len: u64, met: Option<u64>) -> Option<u64> {
        let mut numbers = self.0.lock();
        if met.is_some_and(|writes| writes != numbers.writes) {
            return None;
        }
        let first = numbers.next;
        numbers.next += len;
        Some(first)
    }

    /// The cell numbered `n` was written.
    pub(super) fn wrote(&self, n: u64) {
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

pub(in crate::typ) fn would_cycle_inner(cell: &CellLock, t: &Type) -> bool {
    if t.is_tvar_free() {
        return false;
    }
    let mut walk = CycleWalk::new(cell.addr(), Some(cell), false);
    let found = walk.go(t, Toward::Any, false).is_break();
    if !found {
        walk.number()
    }
    found
}

pub(in crate::typ) fn would_cycle_tv(tv: &TVar, t: &Type) -> bool {
    if t.is_tvar_free() {
        return false;
    }
    tv.with_cell(|c| would_cycle_inner(c, t))
}

/// Whether every cell `t` holds, read through its structure but not into
/// a cell, is bound and proved ground at `epoch`; a node in `seen` was
/// read already.
fn parts_ground(t: &Type, epoch: u64, seen: &mut AddrSet) -> bool {
    if t.is_tvar_free() {
        return true;
    }
    if let Some(node) = node_addr(t)
        && !seen.insert(node)
    {
        return true;
    }
    ensure_sufficient(|| match t {
        Type::Rigid(_) => false,
        Type::TVar(tv) => tv.ground_at(epoch),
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
    if !v.is_bound() || v.ground_at(epoch) {
        return;
    }
    let Some((binding, cons, below)) = v.peek(|c| match &c.binding {
        None => None,
        Some(_) if c.ground == epoch => None,
        Some(b) => {
            Some((b.clone(), SmallVec::<[Type; 1]>::from(c.above.all()), c.lower.clone()))
        }
    }) else {
        return;
    };
    let mut seen = LPooled::take();
    let ground = parts_ground(&binding, epoch, &mut seen)
        && cons.iter().chain(below.iter()).all(|t| parts_ground(t, epoch, &mut seen));
    if ground && ground_epoch() == epoch {
        v.with_cell(|cell| mark_one_ground(cell, epoch));
    }
}

/// [`would_cycle_inner`] toward the open cell `cell`: false at once
/// for a type that reaches no open cell, which its bound cells remember,
/// so a chain of bound cells is walked once however many cells ask.
#[cfg(test)]
pub(in crate::typ) fn would_cycle_open(cell: &CellLock, t: &Type) -> bool {
    if t.is_tvar_free() {
        return false;
    }
    let epoch = ground_epoch();
    let mut walked: LPooled<Vec<CellRef>> = LPooled::take();
    if reaches_no_open_cell(t, epoch, &mut LPooled::take(), &mut walked) {
        mark_ground(&mut walked, epoch);
        return false;
    }
    would_cycle_inner(cell, t)
}

pub(in crate::typ) fn would_cycle_open_tv(tv: &TVar, t: &Type) -> bool {
    if t.is_tvar_free() {
        return false;
    }
    let epoch = ground_epoch();
    let mut walked: LPooled<Vec<CellRef>> = LPooled::take();
    if reaches_no_open_cell(t, epoch, &mut LPooled::take(), &mut walked) {
        mark_ground(&mut walked, epoch);
        return false;
    }
    would_cycle_tv(tv, t)
}

/// How a type reaches a cell ([`cycle_toward`]).
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
pub(in crate::typ) enum Cycle {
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
pub(in crate::typ) enum Toward {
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
    pub(super) fn edges(self, cell: &TCell) -> SmallVec<[Type; 4]> {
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

/// How `t` reaches the cell at `addr` by the edges `toward` takes, a
/// constructor path over a bare one.
pub(in crate::typ) fn cycle_toward_tv(
    tv: &TVar,
    t: &Type,
    toward: Toward,
) -> Option<Cycle> {
    if !would_cycle_tv(tv, t) {
        return None;
    }
    let mut walk = CycleWalk::new(tv.cell_addr(), None, true);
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
pub(super) struct Numbering<'a> {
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
    pub(super) fn toward(target: Option<&'a CellLock>) -> Self {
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
    pub(super) fn met(&mut self, place: &Place, writes: u64) -> bool {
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
    fn new(addr: usize, cell: Option<&'a CellLock>, track: bool) -> Self {
        let visits = match track {
            false => Visits::Once(LPooled::take(), Numbering::toward(cell)),
            true => Visits::PerState(LPooled::take()),
        };
        Self { addr, visits, bare: false }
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
        if t.is_tvar_free() {
            return ControlFlow::Continue(());
        }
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
            Type::Scheme(sr) => {
                let addr = sr.slot_addr();
                if !self.visit(addr, toward, under) {
                    return ControlFlow::Continue(());
                }
                if sr.has_external_vars() {
                    if matches!(toward, Toward::Any | Toward::Above) {
                        for c in sr.bounds().iter() {
                            self.go(c, toward, under)?;
                        }
                    }
                    if matches!(toward, Toward::Any | Toward::Below) {
                        for l in sr.lower().iter() {
                            self.go(l, toward, under)?;
                        }
                    }
                }
                self.leave();
                ControlFlow::Continue(())
            }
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
        let cell_addr = tv.cell_addr();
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
        let (edges, place) = tv.peek(|c| (toward.edges(c), c.place()));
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
            numbering.walked.push((tv.cell(), place))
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
