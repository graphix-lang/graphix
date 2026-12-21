#[cfg(test)]
use super::CYCLE_CELLS;
use super::{
    TVar,
    arena::{self, CellId, InferCell},
};
use crate::{
    stack::ensure_sufficient,
    typ::{
        DefaultType, FnArgKind, Mutability, NodeKey, PinnedKeySet, PinnedNodeMap,
        PinnedNodeSet, Type,
    },
};
use poolshark::local::LPooled;
use smallvec::SmallVec;
use std::ops::ControlFlow;

/// Whether no open cell is reachable from `t` through the bindings,
/// constraints and lower bounds [`would_cycle_tv`] walks: then `t`
/// reaches no open cell's address. A cell proved ground at `epoch` is not
/// walked again; each bound cell walked is pushed to `walked`, and when
/// the answer is true every one of them reaches no open cell either.
fn reaches_no_open_cell(
    t: &Type,
    epoch: u64,
    seen: &mut PinnedNodeSet,
    walked: &mut Vec<CellId>,
) -> bool {
    if t.is_tvar_free() {
        return true;
    }
    ensure_sufficient(|| {
        if !seen.visit_part(t) {
            return true;
        }
        match t {
            Type::Rigid(_) | Type::Scheme(_) => false,
            Type::Settled(s) => {
                reaches_no_open_cell(&s.typ, epoch, seen, walked)
                    && s.above
                        .iter()
                        .all(|a| reaches_no_open_cell(a, epoch, seen, walked))
            }
            Type::Ref(r) => {
                r.params.iter().all(|p| reaches_no_open_cell(p, epoch, seen, walked))
            }
            Type::TVar(tv) => {
                let addr = tv.cell_addr();
                if !seen.insert_id(addr) {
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
                walked.push(tv.cell.clone());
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

pub(in crate::typ) fn would_cycle_tv(tv: &TVar, t: &Type) -> bool {
    if t.is_tvar_free() {
        return false;
    }
    let mut walk = CycleWalk::new(&tv.cell, false);
    let found = walk.go(t, Toward::Any, false).is_break();
    if !found {
        walk.number()
    }
    found
}

/// Whether every cell `t` holds, read through its structure but not into
/// a cell, is bound and proved ground at `epoch`; a node in `seen` was
/// read already.
fn parts_ground(t: &Type, epoch: u64, seen: &mut PinnedNodeSet) -> bool {
    if t.is_tvar_free() {
        return true;
    }
    if !seen.visit_part(t) {
        return true;
    }
    ensure_sufficient(|| match t {
        Type::Rigid(_) | Type::Scheme(_) => false,
        Type::Settled(s) => {
            parts_ground(&s.typ, epoch, seen)
                && s.above.iter().all(|a| parts_ground(a, epoch, seen))
        }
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
    let epoch = arena::ground_epoch();
    let Some((binding, cons, below)) = v.peek(|c| match &c.binding {
        None => None,
        Some(_) if c.ground == epoch => None,
        Some(b) => {
            Some((b.clone(), SmallVec::<[Type; 1]>::from(c.above.all()), c.lower.clone()))
        }
    }) else {
        return;
    };
    let mut seen = PinnedNodeSet::new();
    let ground = parts_ground(&binding, epoch, &mut seen)
        && cons.iter().chain(below.iter()).all(|t| parts_ground(t, epoch, &mut seen));
    if ground {
        arena::mark_ground(std::slice::from_ref(&v.cell), epoch);
    }
}

pub(in crate::typ) fn would_cycle_open_tv(tv: &TVar, t: &Type) -> bool {
    if t.is_tvar_free() {
        return false;
    }
    let epoch = arena::ground_epoch();
    let mut walked: LPooled<Vec<CellId>> = LPooled::take();
    if reaches_no_open_cell(t, epoch, &mut PinnedNodeSet::new(), &mut walked) {
        arena::mark_ground(&walked, epoch);
        return false;
    }
    would_cycle_tv(tv, t)
}

/// How a type reaches a cell ([`cycle_toward_tv`]).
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
    pub(super) fn edges(self, cell: &InferCell) -> SmallVec<[Type; 4]> {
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

/// How `t` reaches `tv` by the edges `toward` takes, a constructor path
/// over a bare one.
pub(in crate::typ) fn cycle_toward_tv(
    tv: &TVar,
    t: &Type,
    toward: Toward,
) -> Option<Cycle> {
    if !would_cycle_tv(tv, t) {
        return None;
    }
    let mut walk = CycleWalk::new(&tv.cell, true);
    match walk.go(t, toward, false) {
        ControlFlow::Break(()) => Some(Cycle::Constructor),
        ControlFlow::Continue(()) => walk.bare.then_some(Cycle::Bare),
    }
}

enum Visits {
    /// Each node and cell once, by its place on the walk's path, numbering
    /// the cells the walk leaves.
    Once(PinnedNodeMap<u32>, Numbering),
    /// Each node and cell once per direction and per being under a
    /// constructor: a visit in one state may reach the cell only in
    /// another.
    PerState(PinnedKeySet<u8>),
}

/// Single-threaded reachability numbering state for one untracked cycle walk.
struct Numbering {
    target_n: Option<u64>,
    path: SmallVec<[NodeKey; 16]>,
    walked: SmallVec<[CellId; 8]>,
    met_standing: bool,
    ordered: bool,
}

impl Numbering {
    fn toward(target: &CellId) -> Self {
        Self {
            target_n: arena::standing_place(target),
            path: SmallVec::new(),
            walked: SmallVec::new(),
            met_standing: false,
            ordered: true,
        }
    }

    /// Whether a cell with standing number `n` may reach the target cell.
    fn may_reach_target(&mut self, n: u64) -> bool {
        self.met_standing = true;
        self.target_n.is_some_and(|t| t < n)
    }
}

/// A walk from a type to a cell through bindings, conjuncts and lower
/// bounds. Untracked, it breaks at the first path and passes by a cell
/// whose number says it reaches no such path; tracking, it breaks at the
/// first path under a constructor, and it records a bare one.
struct CycleWalk {
    addr: usize,
    visits: Visits,
    bare: bool,
}

impl CycleWalk {
    fn new(target: &CellId, track: bool) -> Self {
        let visits = match track {
            false => Visits::Once(PinnedNodeMap::new(), Numbering::toward(target)),
            true => Visits::PerState(PinnedKeySet::new()),
        };
        Self { addr: target.addr(), visits, bare: false }
    }

    fn tracking(&self) -> bool {
        matches!(self.visits, Visits::PerState(_))
    }

    fn visit_id(&mut self, key: usize, toward: Toward, under: bool) -> bool {
        match &mut self.visits {
            Visits::Once(seen, numbering) => {
                match seen.try_insert_id(key, numbering.path.len() as u32) {
                    None => {
                        numbering.path.push((key, 0));
                        true
                    }
                    Some(&idx) => {
                        if numbering.path.get(idx as usize) == Some(&(key, 0)) {
                            numbering.ordered = false
                        }
                        false
                    }
                }
            }
            Visits::PerState(seen) => seen.insert_id(key, toward as u8 * 2 + under as u8),
        }
    }

    fn visit_part_key(
        &mut self,
        k: NodeKey,
        t: &Type,
        toward: Toward,
        under: bool,
    ) -> bool {
        match &mut self.visits {
            Visits::Once(seen, numbering) => {
                match seen.try_insert_part_key(k, t, numbering.path.len() as u32) {
                    None => {
                        numbering.path.push(k);
                        true
                    }
                    Some(&idx) => {
                        if numbering.path.get(idx as usize) == Some(&k) {
                            numbering.ordered = false
                        }
                        false
                    }
                }
            }
            Visits::PerState(seen) => {
                seen.visit_part_key(k, t, toward as u8 * 2 + under as u8)
            }
        }
    }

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
            let key = t.part_key();
            if let Some(k) = key
                && !self.visit_part_key(k, t, toward, under)
            {
                return ControlFlow::Continue(());
            }
            self.parts(t, toward, under)?;
            if key.is_some() {
                self.leave()
            }
            ControlFlow::Continue(())
        })
    }

    fn parts(&mut self, t: &Type, toward: Toward, under: bool) -> ControlFlow<()> {
        let parts_under = self.tracking();
        match t {
            Type::Set(ms) => ms.iter().try_for_each(|m| self.go(m, toward, under)),
            Type::Ref(r) => {
                let def = parts_under.then(|| r.resolved()).flatten();
                r.params.iter().enumerate().try_for_each(|(i, p)| {
                    let guarded =
                        under || def.as_ref().is_some_and(|d| d.param_guarded(i));
                    self.go(p, Toward::Any, guarded)
                })
            }
            Type::TVar(tv) => self.cell(tv, toward, under),
            Type::Settled(s) => {
                self.go(&s.typ, toward, under)?;
                if matches!(toward, Toward::Any | Toward::Above) {
                    for a in s.above.iter() {
                        self.go(a, toward, under)?;
                    }
                }
                ControlFlow::Continue(())
            }
            Type::Scheme(sr) => {
                let addr = sr.slot_addr();
                if !self.visit_id(addr, toward, under) {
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
                    if matches!(toward, Toward::Any) {
                        if self.visit_id(sr.graph.graph_addr(), Toward::Any, under) {
                            let mut hit = ControlFlow::Continue(());
                            sr.graph.for_each_external(&mut |ext| {
                                if hit.is_continue() {
                                    hit = self.go(ext, Toward::Any, under);
                                }
                            });
                            self.leave();
                            hit?;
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
        if !self.visit_id(cell_addr, toward, under) {
            return ControlFlow::Continue(());
        }
        #[cfg(test)]
        CYCLE_CELLS.with(|n| n.set(n.get() + 1));
        let edges = tv.peek(|c| toward.edges(c));
        let standing = match &mut self.visits {
            Visits::Once(_, numbering) => {
                if !tv.is_owned() {
                    numbering.ordered = false;
                    None
                } else {
                    arena::standing_place(&tv.cell).map(|n| numbering.may_reach_target(n))
                }
            }
            Visits::PerState(_) => None,
        };
        if standing != Some(false) {
            edges.iter().try_for_each(|c| self.go(c, toward, under))?;
        }
        self.leave();
        if standing.is_none()
            && tv.is_owned()
            && let Visits::Once(_, numbering) = &mut self.visits
        {
            numbering.walked.push(tv.cell.clone());
        }
        ControlFlow::Continue(())
    }

    fn number(&mut self) {
        let Visits::Once(_, numbering) = &mut self.visits else { return };
        if numbering.ordered {
            arena::number_walked(&numbering.walked, numbering.met_standing);
        }
    }
}
