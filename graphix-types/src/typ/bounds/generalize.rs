use super::{
    Asked, Cells, Comparison, HeldBack, Kept, Left, ScopeMark, Solving, Use, cells_of,
    copy::holds_unowned,
    debug, deep, feeders,
    fix::{finite_all, incomparable, kinds_apart, not_one, one_type},
    is_predicate, known, known_mut, later, map_cells, open, open_own, placed, quantified,
    relate::join,
    scheme, shallow, singleton, union_of, use_outs, uses,
};
use crate::{
    env::Env,
    expr::Told,
    stack::ensure_sufficient,
    typ::{
        Bound, DefaultType, Mutability, PinnedKeySet, RigidGroupId, RigidId, RigidRef,
        TVar, Type, setops::strictly_identical, tvar::ShortName,
    },
};
use ahash::{AHashMap, AHashSet};
use anyhow::{Result, anyhow};
use poolshark::local::LPooled;
use smallvec::SmallVec;
use triomphe::Arc;

/// Visit every type and referenced cell on `v` that `SchemeGraph::seal` copies
/// into a `SchemeSlot` (`lower`, `declared`, `upper`, `feeders`, `sinks`,
/// optionally `from`, `uses`, `left`).
pub(in crate::typ) fn for_each_seal_edge<C>(
    v: &TVar,
    include_from: bool,
    cx: &mut C,
    mut f_ty: impl FnMut(&mut C, &Type),
    mut f_var: impl FnMut(&mut C, &TVar),
) {
    let (lower, declared, upper, feeders, sinks, from, uses, left) = v.peek(|c| {
        let lower = c.lower.clone();
        let declared: SmallVec<[Type; 1]> = c.above.declared().into();
        let upper: SmallVec<[Type; 1]> = c.above.upper().into();
        match &c.solving {
            Some(k) => (
                lower,
                declared,
                upper,
                k.feeders.clone(),
                k.sinks.clone(),
                if include_from { k.from.clone() } else { SmallVec::new() },
                k.uses.clone(),
                k.left.clone(),
            ),
            None => (
                lower,
                declared,
                upper,
                SmallVec::new(),
                SmallVec::new(),
                SmallVec::new(),
                SmallVec::new(),
                SmallVec::new(),
            ),
        }
    });
    for t in lower.iter().chain(declared.iter()).chain(upper.iter()) {
        f_ty(cx, t);
    }
    for u in feeders.iter().chain(sinks.iter()).chain(from.iter()) {
        f_var(cx, u);
    }
    for (u, _, _) in uses.iter() {
        u.each(&mut |t| f_ty(cx, t));
        if let Use::Routed(_, of) = u {
            let mut rcx = (&mut *cx, &mut f_ty, &mut f_var);
            of.for_each_type_and_var(
                &mut rcx,
                &mut |(cx, ft, _), t| ft(cx, t),
                &mut |(cx, _, fv), c| fv(cx, c),
            );
        }
    }
    for l in left.iter() {
        match l {
            Left::Held(p) => {
                f_ty(cx, &p.0);
                f_ty(cx, &p.1);
            }
            Left::Compared(p) => {
                f_ty(cx, &p.0);
                f_ty(cx, &p.1);
            }
            Left::Asked(a) => {
                f_ty(cx, &a.0);
                for p in a.1.iter() {
                    f_ty(cx, p);
                }
            }
            Left::Single(u) => f_var(cx, u),
            Left::Waiting(of, w) => {
                let mut rcx = (&mut *cx, &mut f_ty, &mut f_var);
                of.for_each_type_and_var(
                    &mut rcx,
                    &mut |(cx, ft, _), t| ft(cx, t),
                    &mut |(cx, _, fv), c| fv(cx, c),
                );
                f_ty(cx, w);
            }
        }
    }
}

/// The open cells of `t` where it takes a value (a function's argument, a
/// writable reference, a parameter of an abstract or named type, which are
/// read both ways), `positive` where `t` itself gives one.
pub(in crate::typ) fn negative_cells(
    t: &Type,
    positive: bool,
    out: &mut SmallVec<[TVar; 8]>,
) {
    negative_cells_seen(t, positive, out, &mut PinnedKeySet::new())
}

pub(in crate::typ) fn negative_cells_seen(
    t: &Type,
    positive: bool,
    out: &mut SmallVec<[TVar; 8]>,
    seen: &mut PinnedKeySet<bool>,
) {
    // a part many places share is walked once each way: a type is a
    // graph, and its paths are exponentially many
    fn go(
        t: &Type,
        positive: bool,
        out: &mut SmallVec<[TVar; 8]>,
        seen: &mut PinnedKeySet<bool>,
    ) {
        if !seen.visit_node(t, positive) {
            return;
        }
        ensure_sufficient(|| match t {
            Type::TVar(v) => match v.binding() {
                Some(b) => go(&b, positive, out, seen),
                None if !positive => out.push(v.clone()),
                None => (),
            },
            Type::Fn(f) => {
                // a default's type is passed out of the function, as its result
                // is: a parameter whose own type is its default's goes both ways
                for a in f.args.iter() {
                    go(&a.typ, !positive, out, seen);
                    match a.kind.default() {
                        Some(DefaultType::Of(d)) => go(d, positive, out, seen),
                        Some(DefaultType::Param) => go(&a.typ, positive, out, seen),
                        None => (),
                    }
                }
                if let Some(v) = &f.vargs {
                    go(v, !positive, out, seen)
                }
                go(&f.rtype, positive, out, seen);
                go(&f.throws, positive, out, seen)
            }
            Type::ByRef(Mutability::Mut, x) => {
                go(x, false, out, seen);
                go(x, true, out, seen)
            }
            Type::Abstract { params, .. } => params.iter().for_each(|p| {
                go(p, false, out, seen);
                go(p, true, out, seen)
            }),
            Type::Ref(r) => r.params.iter().for_each(|p| {
                go(p, false, out, seen);
                go(p, true, out, seen)
            }),
            Type::App(c, x) => [c, x].into_iter().for_each(|p| {
                go(p, false, out, seen);
                go(p, true, out, seen)
            }),
            t => t.for_each_child(&mut |c| go(c, positive, out, seen)),
        })
    }
    go(t, positive, out, seen)
}

/// For [`Solving::copy_frozen`]: the value of the scheme's variable `v`,
/// one of `set`, the variables nothing outside reaches: the union of what
/// flows into it, each of them inside it at its own value (⊥ where nothing
/// flows in). A type holding itself through them has none.
pub(super) fn frozen(
    v: &TVar,
    set: &AHashMap<usize, TVar>,
    memo: &mut AHashMap<usize, Option<Type>>,
) -> Option<Type> {
    ensure_sufficient(|| {
        if let Some(t) = v.binding() {
            return Some(deep(&t));
        }
        if !set.contains_key(&v.cell_addr()) {
            return None;
        }
        if let Some(r) = memo.get(&v.cell_addr()) {
            return r.clone();
        }
        memo.insert(v.cell_addr(), None);
        let mut parts: SmallVec<[Type; 2]> = SmallVec::new();
        let mut settled = true;
        // a cell of the set flowing straight in adds what flows into it:
        // one the cell holds as a bound was given nothing it took later
        let mut straight: SmallVec<[TVar; 4]> = SmallVec::from_iter([v.clone()]);
        let mut seen: SmallVec<[usize; 8]> = SmallVec::from_iter([v.cell_addr()]);
        while let Some(w) = straight.pop() {
            let (lower, fed) = w.peek(|c| {
                let fed = c
                    .solving
                    .as_ref()
                    .filter(|k| !k.feeders.is_empty())
                    .map(|k| k.feeders.clone());
                (c.lower.clone(), fed)
            });
            for l in lower.into_iter().chain(fed.into_iter().flatten().map(Type::TVar)) {
                let s = shallow(&l);
                if matches!(s, Type::Bottom) {
                    continue;
                }
                if let Type::TVar(u) = &s
                    && set.contains_key(&u.cell_addr())
                {
                    if !seen.contains(&u.cell_addr()) {
                        seen.push(u.cell_addr());
                        straight.push(u.clone())
                    }
                    continue;
                }
                let l = map_cells(&l, &mut |c| match frozen(c, set, memo) {
                    Some(t) => Some(t),
                    None => {
                        settled = false;
                        None
                    }
                });
                parts.push(deep(&l))
            }
        }
        let r = settled.then(|| match &parts[..] {
            [] => Type::Bottom,
            _ => union_of(parts.drain(..)),
        });
        memo.insert(v.cell_addr(), r.clone());
        r
    })
}

/// `e`, a refusal of a value passed to a parameter of the type `formal`,
/// told why where that is no type: the function was read out of an
/// abstract value whose instance is not known.
pub(super) fn takes_nothing(formal: &Type, e: anyhow::Error) -> anyhow::Error {
    // a cell an input's end settled says so itself
    let settled = formal.is_settled_bottom();
    match shallow(formal) {
        Type::Bottom if !settled => Told::over(
            e,
            "this function's parameter is of no type, so no argument fits it: a \
             function read out of an abstract value whose instance is not known is \
             callable only where a type test names the instance, `W<T> as W(f)`",
        ),
        _ => e,
    }
}

/// Whether `t` mentions any rigid variable in `declared`.
fn has_declared(t: &Type, declared: &AHashSet<RigidId>) -> bool {
    if declared.is_empty() {
        return false;
    }
    t.first_rigid(&|r| declared.contains(&r.id())).is_some()
}

impl Solving {
    pub(super) fn reach_filtered(
        &self,
        t: &Type,
        seen: &mut Cells,
        admit: impl Fn(&TVar) -> bool,
    ) {
        let mut initial = SmallVec::new();
        cells_of(t, false, &mut initial);
        let mut work: LPooled<Vec<TVar>> = LPooled::take();
        for v in initial {
            if admit(&v) && seen.insert(&v) {
                work.push(v);
            }
        }
        let mut next: SmallVec<[TVar; 4]> = SmallVec::new();
        while let Some(v) = work.pop() {
            next.clear();
            self.next(&v, &mut next);
            for u in next.drain(..) {
                if admit(&u) && seen.insert(&u) {
                    work.push(u);
                }
            }
        }
    }

    /// Every open cell reachable from `t` through bounds. A declared
    /// variable inside its definition is a constant: it is not one, and
    /// nothing is reached through it.
    pub(super) fn reach(&self, t: &Type, seen: &mut Cells) {
        self.reach_filtered(t, seen, |_| true)
    }

    /// Every open cell deeper than `depth` reachable from `t` without crossing
    /// any cell at `depth` or shallower (or in `excluded`), matching the cells
    /// [`Self::copy`] reaches when instantiating `t` above `depth`.
    pub(super) fn reach_above(
        &self,
        t: &Type,
        depth: u32,
        excluded: Option<&AHashSet<usize>>,
        seen: &mut Cells,
    ) {
        self.reach_filtered(t, seen, |v| {
            v.level().depth() > depth
                && !excluded.is_some_and(|ex| ex.contains(&v.cell_addr()))
        })
    }

    /// What the cell `v` reaches in one step: the open cells of its
    /// bounds, the cells that feed it, its sinks, and those its uses produce.
    pub(super) fn next(&self, v: &TVar, out: &mut SmallVec<[TVar; 4]>) {
        let (lower, upper, feeders, sinks, uses) = v.peek(|c| {
            let lower = c.lower.clone();
            let upper: SmallVec<[Type; 1]> = c.above.all().into();
            match &c.solving {
                Some(k) => {
                    (lower, upper, k.feeders.clone(), k.sinks.clone(), k.uses.clone())
                }
                None => (lower, upper, SmallVec::new(), SmallVec::new(), SmallVec::new()),
            }
        });
        lower.iter().chain(upper.iter()).for_each(|b| cells_of(b, false, out));
        out.extend(feeders.into_iter().chain(sinks).filter(|u| u.is_open()));
        uses.iter().for_each(|(u, _, _)| out.extend(use_outs(u)))
    }

    /// Of the cells reachable from `from`, those a definition closing at
    /// `min` may not fix: each that reaches a cell decided later
    /// ([`later`]).
    pub(super) fn held_back(
        &self,
        from: impl IntoIterator<Item = TVar>,
        min: u32,
    ) -> HeldBack {
        let stops = |v: &TVar| later(v, min);
        let mut held = HeldBack { met: LPooled::take(), back: LPooled::take() };
        let mut under: LPooled<AHashMap<usize, SmallVec<[usize; 2]>>> = LPooled::take();
        let mut work: LPooled<Vec<TVar>> = LPooled::take();
        for v in from {
            if v.is_open() && held.met.insert(v.cell_addr()) {
                work.push(v)
            }
        }
        while let Some(v) = work.pop() {
            if stops(&v) {
                held.back.insert(v.cell_addr());
                continue;
            }
            let mut next = SmallVec::new();
            let (lower, upper, feeders, uses) = v.peek(|c| {
                let lower = c.lower.clone();
                let upper: SmallVec<[Type; 1]> = c.above.all().into();
                match &c.solving {
                    Some(k) => (lower, upper, k.feeders.clone(), k.uses.clone()),
                    None => (lower, upper, SmallVec::new(), SmallVec::new()),
                }
            });
            lower.iter().chain(upper.iter()).for_each(|b| cells_of(b, false, &mut next));
            next.extend(feeders.into_iter().filter(|u| u.is_open()));
            for (u, met, _) in uses.iter() {
                if *met
                    && matches!(
                        u,
                        Use::Field { write: false, .. }
                            | Use::Index { write: false, .. }
                            | Use::Element { .. }
                    )
                {
                    continue;
                }
                next.extend(use_outs(u));
            }
            for u in next {
                under.entry(u.cell_addr()).or_default().push(v.cell_addr());
                if held.met.insert(u.cell_addr()) {
                    work.push(u)
                }
            }
        }
        let mut work: LPooled<Vec<usize>> = held.back.iter().copied().collect();
        while let Some(stop) = work.pop() {
            for v in under.get(&stop).into_iter().flatten() {
                if held.back.insert(*v) {
                    work.push(*v)
                }
            }
        }
        held
    }

    /// Whether `t` reaches a scheme's variable.
    pub(super) fn reaches_scheme(&self, t: &Type) -> bool {
        if t.has_scheme() {
            return true;
        }
        let mut all = Cells::new();
        self.reach(t, &mut all);
        all.iter().any(|v| {
            quantified(v)
                || v.cell_lower().iter().any(Type::has_scheme)
                || v.cell_above().iter().any(Type::has_scheme)
        })
    }

    /// Whether `v` may be fixed by a definition closing at `min`: nothing
    /// it reaches is decided later ([`later`]).
    pub(super) fn fixable(&self, held: &HeldBack, v: &TVar, min: u32) -> bool {
        if v.level().depth() < min || quantified(v) {
            return false;
        }
        match held.met.contains(&v.cell_addr()) {
            true => !held.back.contains(&v.cell_addr()),
            false => {
                let mut all = Cells::new();
                self.reach(&Type::TVar(v.clone()), &mut all);
                !all.iter().any(|u| later(u, min))
            }
        }
    }

    /// Mark the variables of a declared scheme `t` as its own: those
    /// deeper than `depth`. They leave the level of the definition that
    /// made them ([`Level::GENERIC`]), so a use of the scheme copies them
    /// wherever it stands.
    pub fn quantify(&mut self, t: &Type, depth: u32) {
        let mut kept = Cells::new();
        let _ = self.quantify_in(t, depth, &mut kept, None);
    }

    fn quantify_in(
        &mut self,
        t: &Type,
        depth: u32,
        kept: &mut Cells,
        mut newly: Option<&mut AHashSet<usize>>,
    ) -> Cells {
        let start = kept.met.len();
        self.reach_above(t, depth, None, kept);
        let mut out = Cells::new();
        for v in &kept.met[start..] {
            if quantified(v) {
                out.insert(v);
            } else if v.is_owned() && v.level().depth() > depth {
                debug(|| format!("quantify '{}", ShortName(&v.name)));
                known_mut(v, |k| k.quantified = true);
                v.generalize();
                if let Some(newly) = &mut newly {
                    newly.insert(v.cell_addr());
                } else if let Some(active) = &mut self.closing {
                    active.insert(v.cell_addr());
                    self.closing_touched = true;
                }
                out.insert(v);
            }
        }
        out
    }

    /// A use of `v` that met no value: it needs a shape nothing gave it.
    pub(super) fn unread(&self, v: &TVar) -> Result<()> {
        let waits = |u: &Use| {
            !matches!(
                u,
                Use::Select(_)
                    | Use::Routed(..)
                    | Use::Method { .. }
                    | Use::Element { .. }
            )
        };
        match uses(v).iter().find(|(u, met, _)| !met && waits(u)) {
            None => Ok(()),
            Some((u, _, made)) => Err(placed(
                made,
                anyhow!("{} needs its type known here: annotate the binding", u.needs()),
            )),
        }
    }

    fn check_scheme_own(
        &mut self,
        env: &Env,
        own: &[TVar],
        declared: &AHashSet<RigidId>,
    ) -> Result<()> {
        finite_all(own.iter())?;
        for v in own.iter() {
            for l in v.cell_lower().iter() {
                self.hold_shape(env, v, l)?
            }
            if !declared.is_empty() && !self.sealed {
                let predicates: SmallVec<[Type; 1]> =
                    v.cell_above().into_iter().filter(|c| is_predicate(env, c)).collect();
                if !predicates.is_empty() {
                    for l in v.cell_lower().iter() {
                        for p in predicates.iter() {
                            self.hold_declared_in(env, l, p, Some(declared))
                                .map_err(|e| self.placed_at(v, e))?;
                        }
                    }
                }
            }
            // what the definition alone gives a variable that must be one
            // type is part of it at every instance
            if singleton(v) {
                let given: SmallVec<[Type; 2]> = v
                    .cell_lower()
                    .iter()
                    .map(deep)
                    .filter(|l| !l.has_unbound())
                    .collect();
                if !given.is_empty() {
                    let t = join(env, &given)?;
                    if !one_type(env, &t)? {
                        not_one(env, &t)?
                    }
                }
            }
        }
        Ok(())
    }

    /// Close the definition of a generic binding of type `t`, checked one
    /// level deeper than `depth`: what `t` reaches stays, as the scheme's
    /// variables; every other cell the check has met since `mark` is
    /// fixed.
    pub fn generalize(
        &mut self,
        env: &Env,
        t: &Type,
        depth: u32,
        mark: ScopeMark,
    ) -> Result<()> {
        self.generalize_closing(env, t, depth, mark, None)
    }

    /// Close a generic definition of type `t`, optionally unskolemizing its
    /// rigid group `(group_id, declared_tvars)` after running declared-variable
    /// body checks and before attaching `Left::*` instance checks.
    pub fn generalize_closing(
        &mut self,
        env: &Env,
        t: &Type,
        depth: u32,
        mark: ScopeMark,
        unskolem: Option<(RigidGroupId, &[TVar], Option<&Type>)>,
    ) -> Result<()> {
        self.generalize_closing_with_graphs(env, t, depth, mark, unskolem, None)
    }

    pub fn generalize_closing_with_graphs(
        &mut self,
        env: &Env,
        t: &Type,
        depth: u32,
        mark: ScopeMark,
        unskolem: Option<(RigidGroupId, &[TVar], Option<&Type>)>,
        graphs: Option<&mut crate::typ::SchemeRemapMap>,
    ) -> Result<()> {
        let mut declared: LPooled<AHashSet<RigidId>> = LPooled::take();
        let mut declared_work: LPooled<Vec<RigidRef>> = LPooled::take();
        let mut extra: LPooled<Vec<RigidRef>> = LPooled::take();
        let mut seen_nodes = crate::typ::PinnedNodeSet::new();
        let mut seen_rigids: LPooled<AHashSet<RigidId>> = LPooled::take();
        t.collect_rigids_seen(&mut seen_nodes, &mut seen_rigids, &mut extra);
        for r in extra.drain(..) {
            if r.level().depth() > depth
                && !r.level().is_generic()
                && declared.insert(r.id())
            {
                declared_work.push(r);
            }
        }
        let mut next = 0;
        while let Some(r) = declared_work.get(next).cloned() {
            for bound in r.bounds().iter() {
                extra.clear();
                bound.collect_rigids_seen(&mut seen_nodes, &mut seen_rigids, &mut extra);
                for u in extra.drain(..) {
                    if u.level().depth() > depth
                        && !u.level().is_generic()
                        && declared.insert(u.id())
                    {
                        declared_work.push(u);
                    }
                }
            }
            next += 1;
        }
        debug(|| format!("generalize {t} over depth {depth}"));
        let mut kept = Cells::new();
        let mut newly: LPooled<AHashSet<usize>> = LPooled::take();
        let mut scheme_vars = self.quantify_in(t, depth, &mut kept, Some(&mut newly));
        if let Some((_, declared_tvars, _)) = unskolem {
            for tv in declared_tvars {
                if tv.level().depth() > depth {
                    self.own(tv);
                    scheme_vars.insert(tv);
                    newly.insert(tv.cell_addr());
                }
            }
        }
        if !scheme_vars.is_empty() {
            self.quantify_fed(
                depth,
                mark.cells,
                &mut scheme_vars,
                &mut kept,
                Some(&mut newly),
            );
        }
        let mut own: SmallVec<[TVar; 8]> = kept
            .iter()
            .filter(|v| v.level().depth() > depth && !v.is_bound())
            .cloned()
            .collect();
        self.check_scheme_own(env, &own, &declared)?;
        let prev_closing = match newly.is_empty() {
            true => self.closing.take(),
            false => self.closing.replace(newly),
        };
        let prev_touched = std::mem::replace(&mut self.closing_touched, false);
        let res = self.fix_scope(env, depth + 1, false, mark);
        let touched = std::mem::replace(&mut self.closing_touched, prev_touched);
        let mut newly = std::mem::replace(&mut self.closing, prev_closing)
            .unwrap_or_else(LPooled::take);
        res?;
        if touched {
            let mut after_kept = Cells::new();
            let mut after_newly: LPooled<AHashSet<usize>> = LPooled::take();
            let after_scheme =
                self.quantify_in(t, depth, &mut after_kept, Some(&mut after_newly));
            for v in after_scheme.iter() {
                scheme_vars.insert(v);
            }
            if !scheme_vars.is_empty() {
                self.quantify_fed(
                    depth,
                    mark.cells,
                    &mut scheme_vars,
                    &mut after_kept,
                    Some(&mut after_newly),
                );
            }
            let own_addrs: LPooled<AHashSet<usize>> =
                own.iter().map(|o| o.cell_addr()).collect();
            let after_own: SmallVec<[TVar; 8]> = after_kept
                .iter()
                .filter(|v| {
                    v.level().depth() > depth
                        && !v.is_bound()
                        && !own_addrs.contains(&v.cell_addr())
                })
                .cloned()
                .collect();
            self.check_scheme_own(env, &after_own, &declared)?;
            own.extend(after_own);
            newly.extend(after_newly.iter().copied());
        }
        // Cells bound by waiting selects whose waiting values depend on the
        // scheme are also each instance's to decide.
        let select_ids = self.selects_since(mark);
        if !scheme_vars.is_empty() {
            loop {
                let before = scheme_vars.met.len();
                for &id in select_ids.iter() {
                    if self.selects[id].waiting.is_empty() {
                        continue;
                    }
                    let feeds = self.selects[id].waiting.iter().any(|w| {
                        let mut cs = SmallVec::new();
                        cells_of(w, true, &mut cs);
                        cs.iter().any(|c| {
                            scheme_vars.has(c)
                                || (open_own(c, depth)
                                    && self.reaches_variable(c, &scheme_vars))
                        })
                    });
                    if feeds {
                        for cell in self.select_cells(id) {
                            if open_own(&cell, depth) {
                                scheme_vars.insert(&cell);
                            }
                        }
                    }
                }
                if scheme_vars.met.len() == before {
                    break;
                }
            }
        }
        let cells_start = mark.cells.min(self.cells.len());
        for v in self.cells[cells_start..].iter() {
            let pending = open_own(v, depth)
                && v.cell_above()
                    .iter()
                    .any(|c| matches!(c, Type::Bound(_) | Type::Ref(_)));
            if !pending {
                continue;
            }
            // one that reaches no variable of this scheme waits on a cell
            // of the code around, which leaves it when it closes
            if !self.reaches_variable(v, &scheme_vars) {
                continue;
            }
            self.singles.push(v.clone());
            // each instance whose variables it reaches checks a copy
            let reached = self.instances_own(v, depth);
            for u in reached.iter().filter(|u| !u.same_cell(v)) {
                self.leave(&Type::TVar(u.clone()), |ls| {
                    let same = |l: &Left| matches!(l, Left::Single(w) if w.same_cell(v));
                    (!ls.iter().any(same)).then(|| Left::Single(v.clone()))
                })
            }
        }
        // a predicate on a fixed cell that holds a declared variable of this
        // definition must already be declared by the signature
        let judged_start = mark.judged.min(self.judged.len());
        let asked_start = mark.asked.min(self.asked.len());
        if !declared.is_empty() && !self.sealed {
            for v in self.judged[judged_start..].iter() {
                let Some(t) = v.binding() else { continue };
                let predicates: SmallVec<[Type; 1]> =
                    v.cell_above().into_iter().filter(|c| is_predicate(env, c)).collect();
                if predicates.is_empty() {
                    continue;
                }
                let dt = deep(&t);
                if dt.has_rigid() {
                    for p in predicates.iter() {
                        self.hold_declared_in(env, &dt, p, Some(&declared))
                            .map_err(|e| self.placed_at(v, e))?;
                    }
                    if predicates.contains(&Type::Bound(Bound::Data))
                        && predicates.contains(&Type::Bound(Bound::TomlData))
                        && let Some(why) = dt.toml_write_refusal(env)
                    {
                        let named = match v.name.starts_with('_') {
                            true => compact_str::format_compact!("TomlData"),
                            false => {
                                compact_str::format_compact!("'{}: TomlData", v.name)
                            }
                        };
                        return Err(
                            self.placed_at(v, anyhow!("{named} refuses {dt}: {why}"))
                        );
                    }
                }
            }
            for asked in self.asked[asked_start..].iter() {
                let dt = deep(&asked.0);
                if dt.has_rigid() {
                    for p in asked.1.iter() {
                        self.hold_declared_in(env, &dt, p, Some(&declared))?;
                    }
                }
            }
        }
        self.judge_declared(env, mark)?;
        let t_final: std::borrow::Cow<'_, Type> = match unskolem {
            Some((group_id, declared_tvars, orig)) => {
                self.flush_rigid_sinks(group_id, declared_tvars);
                let mut local_graphs: LPooled<crate::typ::SchemeRemapMap> =
                    LPooled::take();
                let gmap = match graphs {
                    Some(g) => g,
                    None => &mut local_graphs,
                };
                self.unskolemize_since_with_graphs(
                    mark,
                    group_id,
                    declared_tvars,
                    &[t],
                    gmap,
                );
                declared.retain(|id| id.0 != group_id);
                for tv in declared_tvars {
                    if open_own(tv, depth) && tv.is_owned() {
                        known_mut(tv, |k| k.quantified = true);
                        tv.generalize();
                    }
                }
                match orig {
                    Some(o) => std::borrow::Cow::Borrowed(o),
                    None => std::borrow::Cow::Owned(
                        t.unskolemize_memo(
                            group_id,
                            declared_tvars,
                            gmap,
                            &mut crate::typ::RewriteMemo::new(),
                        )
                        .unwrap_or_else(|| t.clone()),
                    ),
                }
            }
            None => std::borrow::Cow::Borrowed(t),
        };
        // a predicate of a type a variable of the scheme is part of is
        // each instance's to judge
        let sealed = self.sealed;
        let own_declared = |t: &Type| !sealed && has_declared(t, &declared);
        let judged_tail = self.judged.split_off(mark.judged.min(self.judged.len()));
        let mut left_judged: LPooled<Vec<TVar>> = LPooled::take();
        for v in judged_tail {
            if v.binding().is_some_and(|t| scheme(&t) || own_declared(&t)) {
                left_judged.push(v);
            } else {
                self.judged.push(v);
            }
        }
        for v in left_judged.drain(..) {
            let Some(t) = v.binding() else { continue };
            let predicates: SmallVec<[Type; 1]> =
                v.cell_above().into_iter().filter(|c| is_predicate(env, c)).collect();
            self.hold_shape(env, &v, &t)?;
            self.generalize_left_cells(&t, depth);
            for p in predicates.iter() {
                self.generalize_left_cells(p, depth);
            }
            let asked = Arc::new(Asked(t, predicates, v.name.clone()));
            self.leave(&asked.0, |ls| {
                let same =
                    |l: &Left| matches!(l, Left::Asked(a) if Arc::ptr_eq(a, &asked));
                (!ls.iter().any(same)).then(|| Left::Asked(asked.clone()))
            })
        }
        // CR claude for claude: [perf/medium] The clause this gained for generic cells
        // that are not quantified makes the check of wrappers over comparisons several
        // times slower, with no trait in the program: `|x| x < x` under three layers of
        // 12 calls each goes from 0.7 s of CPU to 4.7 s, two layers of 40 from 1.4 s to
        // 9.8 s, three of 16 from 4.2 s to over 30 s. Every question now waits on the
        // cells `instances_own` made generic for the one before, and `leave` copies and
        // scans the whole `left` list for each. Without the clause the times are the
        // old ones, every graphix-types and graphix-tests test passes, and 500 random
        // generic programs get the same verdicts: `judge_cell`'s change to
        // `is_tvar_free` already refuses the program I found that needs one of the two
        // (rev1221g-03). probe: design/review-2026-12-21/repro/rev1221g-01.gx
        // (rev1221g-01)
        let waits = |s: &Self, operand: &Type| -> SmallVec<[TVar; 4]> {
            let mut cells = SmallVec::new();
            cells_of(operand, true, &mut cells);
            cells.retain(|c: &mut TVar| {
                (open_own(c, depth)
                    || (c.is_open() && c.level().is_generic() && !quantified(c)))
                    && s.reaches_variable(c, &scheme_vars)
            });
            cells
        };
        // CR claude for claude: [test-gap/medium] No test fails with any of these
        // turned off, nor with all of them off at once: this loop, its `trait_may_hold`
        // and shape checks, the `waiting` cells of `held` below, the check of `asked`
        // against the declared variables above, and generalizing `declared_tvars` right
        // after `unskolemize_since_with_graphs`. All 33,077 graphix-types and
        // graphix-tests tests still pass, and 1,000 random generic programs get the
        // right verdict from an evaluator that reads only the impls. `trait_may_hold`
        // in `hold_inner` and `has_scheme` in `fix_scope` do what rev1221f-01 asked.
        // Find a program each of these is needed for and pin it, or take it out. One
        // change is needed and has no pin either: with `is_tvar_free` in `judge_cell`
        // back to `!has_free` and the clause of rev1221g-01 gone, `f(|q: i64| q)` over
        // `let f = |x| g([&x])` and `impl<'e: Concrete> Show for &'e` passes the check
        // and the build refuses it. Pin that one, refused. probe:
        // design/review-2026-12-21/repro/rev1221g-03.gx (rev1221g-03)
        let asked_tail = self.asked.split_off(mark.asked.min(self.asked.len()));
        for asked in asked_tail {
            let waiting = waits(self, &asked.0);
            if scheme(&asked.0) || own_declared(&asked.0) || !waiting.is_empty() {
                let dt = deep(&asked.0);
                let shape: SmallVec<[Type; 1]> = asked
                    .1
                    .iter()
                    .filter(|p| {
                        matches!(p, Type::Bound(Bound::Ordered | Bound::Discernible))
                    })
                    .cloned()
                    .collect();
                if !shape.is_empty() {
                    self.hold(env, &asked.2, &shape, &dt)?;
                }
                for p in asked.1.iter() {
                    if let Type::Ref(tr) = p
                        && let Some(tid) = env.trait_of_ref(tr)
                        && !Type::trait_may_hold(tid, env, &dt)?
                    {
                        return Err(Type::bound_refusal(env, p, &dt, &mut Vec::new())
                            .unwrap_or_else(|| anyhow!("{dt} does not implement {p}")));
                    }
                }
                let leave_asked = |ls: &[Left]| {
                    let same =
                        |l: &Left| matches!(l, Left::Asked(a) if Arc::ptr_eq(a, &asked));
                    (!ls.iter().any(same)).then(|| Left::Asked(asked.clone()))
                };
                for c in waiting.iter() {
                    for u in self.instances_own(c, depth).iter() {
                        self.leave(&Type::TVar(u.clone()), &leave_asked);
                    }
                }
                self.generalize_left_cells(&asked.0, depth);
                for p in asked.1.iter() {
                    self.generalize_left_cells(p, depth);
                }
                self.leave(&asked.0, &leave_asked);
            } else {
                self.asked.push(asked);
            }
        }
        let held_start = mark.held.min(self.held.len());
        for i in held_start..self.held.len() {
            if self.held[i].2 {
                continue;
            }
            let (a, b) = (self.held[i].0.clone(), self.held[i].1.clone());
            let mut waiting = waits(self, &a);
            waiting.extend(waits(self, &b));
            let mentions = |t: &Type| {
                let mut cs = SmallVec::new();
                cells_of(t, true, &mut cs);
                cs.iter().any(|c| quantified(c) || scheme_vars.has(c)) || own_declared(t)
            };
            if mentions(&a) || mentions(&b) || !waiting.is_empty() {
                self.held[i].2 = true;
                let pair = Arc::new((a, b));
                let leave_held = |ls: &[Left]| {
                    let same = |l: &Left| match l {
                        Left::Held(p) => {
                            strictly_identical(&p.0, &pair.0)
                                && strictly_identical(&p.1, &pair.1)
                        }
                        _ => false,
                    };
                    (!ls.iter().any(same)).then(|| Left::Held(pair.clone()))
                };
                for c in waiting.iter() {
                    for u in self.instances_own(c, depth).iter() {
                        self.leave(&Type::TVar(u.clone()), &leave_held);
                    }
                }
                self.generalize_left_cells(&pair.0, depth);
                self.generalize_left_cells(&pair.1, depth);
                self.leave(&pair.0, &leave_held);
                self.leave(&pair.1, &leave_held);
            }
        }
        // a comparison whose operands a variable of the scheme decides is
        // each instance's to judge: an operand that holds a cell each
        // instance copies, or a cell of the definition that waits on one
        let compared = self.compared.split_off(mark.compared.min(self.compared.len()));
        let mut left: Vec<(Comparison, SmallVec<[TVar; 4]>)> = Vec::new();
        for c in compared {
            let mut waiting = waits(self, &c.a);
            waiting.extend(waits(self, &c.b));
            match holds_unowned(&c.a)
                || holds_unowned(&c.b)
                || own_declared(&c.a)
                || own_declared(&c.b)
                || !waiting.is_empty()
            {
                true => left.push((c, waiting)),
                false => self.compared.push(c),
            }
        }
        let outer = |t: &Type| {
            open(t).is_some_and(|v| !quantified(v) && v.level().depth() <= depth)
        };
        let compared_kinds_tail = self
            .compared_kinds
            .split_off(mark.compared_kinds.min(self.compared_kinds.len()));
        for c in compared_kinds_tail {
            let (da, db) = (deep(&c.a), deep(&c.b));
            if kinds_apart(env, &da, &db)? {
                return Err(placed(&c.made, incomparable(&da, &db, c.ordered)));
            }
            if outer(&da) || outer(&db) {
                self.compared_kinds.push(c);
            }
        }
        for (Comparison { a, b, ordered, made }, waiting) in left {
            // two constructors of different kinds hold one another at no
            // instance, whatever the cells under them become
            let (da, db) = (deep(&a), deep(&b));
            if kinds_apart(env, &da, &db)? {
                return Err(placed(&made, incomparable(&da, &db, ordered)));
            }
            if outer(&da) || outer(&db) {
                self.compared_kinds.push(Comparison {
                    a: a.clone(),
                    b: b.clone(),
                    ordered,
                    made: made.clone(),
                });
            }
            let pair = Arc::new((a, b, ordered));
            let judges = |ls: &[Left]| {
                let same =
                    |l: &Left| matches!(l, Left::Compared(p) if Arc::ptr_eq(p, &pair));
                (!ls.iter().any(same)).then(|| Left::Compared(pair.clone()))
            };
            // the variables a waiting cell reaches carry it to each copy
            for c in waiting.iter() {
                for u in self.instances_own(c, depth).iter() {
                    self.leave(&Type::TVar(u.clone()), &judges)
                }
            }
            self.generalize_left_cells(&pair.0, depth);
            self.generalize_left_cells(&pair.1, depth);
            for t in [&pair.0, &pair.1] {
                self.leave(t, &judges)
            }
        }
        // a select still waiting waits for an instance's types
        let mut left_selects: SmallVec<[usize; 4]> = SmallVec::new();
        for &id in select_ids.iter() {
            let of = self.selects[id].template.clone();
            let mut left_here = false;
            for w in self.selects[id].waiting.clone() {
                let waits = |ls: &[Left]| {
                    let same = |l: &Left| match l {
                        Left::Waiting(t, u) => {
                            Arc::ptr_eq(t, &of) && strictly_identical(u, &w)
                        }
                        _ => false,
                    };
                    (!ls.iter().any(same)).then(|| Left::Waiting(of.clone(), w.clone()))
                };
                // a value waiting on a cell of the definition it left
                // undecided is each instance's, as its type is made of the
                // scheme's variables: those variables carry it
                let mut cells = SmallVec::new();
                cells_of(&w, true, &mut cells);
                if cells.iter().any(|c| {
                    quantified(c)
                        || scheme_vars.has(c)
                        || (open_own(c, depth) && self.reaches_variable(c, &scheme_vars))
                }) || own_declared(&w)
                {
                    left_here = true;
                }
                for c in cells.iter().filter(|c| {
                    open_own(c, depth) && self.reaches_variable(c, &scheme_vars)
                }) {
                    for u in self.instances_own(c, depth).iter() {
                        self.leave(&Type::TVar(u.clone()), &waits)
                    }
                }
                self.leave(&w, &waits)
            }
            if left_here {
                left_selects.push(id);
            }
        }
        // Pattern-binding cells of a waiting select left to instances must be
        // quantified and generalized so each instance copies its own bindings
        // and `fix_scope(0)` does not prematurely freeze the scheme's cells.
        let quantifiable = |u: &TVar| {
            u.is_owned()
                && u.peek(|c| {
                    c.binding.is_none()
                        && !c.solving.as_ref().is_some_and(|k| k.quantified)
                        && (c.level.is_generic() || c.level.depth() > depth)
                })
        };
        for id in left_selects {
            for cell in self.select_cells(id) {
                if quantifiable(&cell) {
                    let mut reached = Cells::new();
                    self.reach(&Type::TVar(cell.clone()), &mut reached);
                    for u in std::iter::once(&cell)
                        .chain(reached.iter().filter(|u| quantifiable(u)))
                    {
                        known_mut(u, |k| k.quantified = true);
                        u.generalize();
                    }
                }
            }
            let of = self.selects[id].template.clone();
            of.for_each_type_and_var(
                &mut (),
                &mut |_, ty| self.generalize_left_cells(ty, depth),
                &mut |_, c| self.generalize_left_cells(&Type::TVar(c.clone()), depth),
            );
            for w in self.selects[id].waiting.clone() {
                self.generalize_left_cells(&w, depth);
            }
        }
        self.close_reachable_above(env, &t_final, depth, &declared)?;
        self.contract_passthrough(&t_final, &own, &newly, depth, mark);
        Ok(())
    }

    /// Close any remaining owned cells deeper than `depth` still reachable
    /// from `root` through the exact edges `SchemeGraph::seal` follows
    /// (`lower`, `above`, `feeders`, `sinks`, `from`, `uses`, `left`, and
    /// external-var `SchemeGraph`s), after `fix_scope` has already fixed
    /// every fixable local cell.
    fn close_reachable_above(
        &mut self,
        env: &Env,
        root: &Type,
        depth: u32,
        declared: &AHashSet<RigidId>,
    ) -> Result<()> {
        let mut seen_cells: LPooled<AHashSet<usize>> = LPooled::take();
        let mut seen_nodes = crate::typ::PinnedNodeSet::new();
        let mut seen_graphs: LPooled<AHashSet<crate::typ::SchemeGraphId>> =
            LPooled::take();
        let mut work: LPooled<Vec<TVar>> = LPooled::take();
        let mut extra: SmallVec<[TVar; 4]> = SmallVec::new();
        fn visit(
            t: &Type,
            depth: u32,
            seen_cells: &mut AHashSet<usize>,
            seen_nodes: &mut crate::typ::PinnedNodeSet,
            seen_graphs: &mut AHashSet<crate::typ::SchemeGraphId>,
            work: &mut Vec<TVar>,
            extra: &mut SmallVec<[TVar; 4]>,
        ) {
            if t.is_tvar_free() {
                return;
            }
            ensure_sufficient(|| match t {
                Type::TVar(tv) => {
                    if let Some(b) = tv.binding() {
                        if seen_nodes.insert_id(tv.cell_addr()) {
                            visit(
                                &b,
                                depth,
                                seen_cells,
                                seen_nodes,
                                seen_graphs,
                                work,
                                extra,
                            );
                        }
                        return;
                    }
                    if tv.level().is_generic() {
                        if seen_cells.insert(tv.cell_addr()) {
                            work.push(tv.clone());
                        }
                        return;
                    }
                    if tv.is_owned() && open_own(tv, depth) {
                        known_mut(tv, |k| k.quantified = true);
                        tv.generalize();
                        extra.push(tv.clone());
                        if seen_cells.insert(tv.cell_addr()) {
                            work.push(tv.clone());
                        }
                    }
                }
                Type::Scheme(sr) => {
                    if sr.has_external_vars() && seen_graphs.insert(sr.graph().id()) {
                        sr.graph().for_each_external(&mut |ext| {
                            visit(
                                ext,
                                depth,
                                seen_cells,
                                seen_nodes,
                                seen_graphs,
                                work,
                                extra,
                            )
                        });
                    }
                }
                Type::Settled(s) => {
                    if seen_nodes.visit_node(t) {
                        visit(
                            &s.typ,
                            depth,
                            seen_cells,
                            seen_nodes,
                            seen_graphs,
                            work,
                            extra,
                        );
                        for a in s.above.iter() {
                            visit(
                                a,
                                depth,
                                seen_cells,
                                seen_nodes,
                                seen_graphs,
                                work,
                                extra,
                            );
                        }
                    }
                }
                Type::Rigid(_) | Type::Param(_) | Type::Local(_) => (),
                t if !seen_nodes.visit_part(t) => (),
                t => t.for_each_child(&mut |c| {
                    visit(c, depth, seen_cells, seen_nodes, seen_graphs, work, extra)
                }),
            })
        }
        visit(
            root,
            depth,
            &mut seen_cells,
            &mut seen_nodes,
            &mut seen_graphs,
            &mut work,
            &mut extra,
        );
        while let Some(v) = work.pop() {
            let mut vcx = (
                &mut seen_cells,
                &mut seen_nodes,
                &mut seen_graphs,
                &mut work,
                &mut extra,
            );
            for_each_seal_edge(
                &v,
                false,
                &mut vcx,
                |(sc, sn, sg, w, ex), t| visit(t, depth, sc, sn, sg, w, ex),
                |(sc, sn, sg, w, ex), u| {
                    visit(&Type::TVar(u.clone()), depth, sc, sn, sg, w, ex)
                },
            );
        }
        if !extra.is_empty() {
            self.check_scheme_own(env, &extra, declared)?;
        }
        Ok(())
    }

    fn collect_pending_cells(&self, mark: ScopeMark, pending: &mut AHashSet<usize>) {
        let add_cells = |ty: &Type, pending: &mut AHashSet<usize>| {
            let mut cs: SmallVec<[TVar; 4]> = SmallVec::new();
            cells_of(ty, true, &mut cs);
            for v in cs {
                pending.insert(v.cell_addr());
            }
        };
        let judged_start = mark.judged.min(self.judged.len());
        let singles_start = mark.singles.min(self.singles.len());
        let compared_start = mark.compared.min(self.compared.len());
        let compared_kinds_start = mark.compared_kinds.min(self.compared_kinds.len());
        let asked_start = mark.asked.min(self.asked.len());
        let held_start = mark.held.min(self.held.len());
        let strip_start = mark.strips.min(self.strips.len());
        for v in
            self.judged[judged_start..].iter().chain(self.singles[singles_start..].iter())
        {
            pending.insert(v.cell_addr());
        }
        for c in self.compared[compared_start..]
            .iter()
            .chain(self.compared_kinds[compared_kinds_start..].iter())
        {
            add_cells(&c.a, pending);
            add_cells(&c.b, pending);
        }
        for a in self.asked[asked_start..].iter() {
            add_cells(&a.0, pending);
        }
        for (a, b, _) in self.held[held_start..].iter() {
            add_cells(a, pending);
            add_cells(b, pending);
        }
        for (op, out, raised, _, _) in self.strips[strip_start..].iter() {
            add_cells(op, pending);
            add_cells(out, pending);
            if let Some(r) = raised {
                add_cells(r, pending);
            }
        }
        for &id in self.selects_since(mark).iter() {
            for w in self.selects[id].waiting.iter() {
                add_cells(w, pending);
            }
        }
    }

    /// Contract internal pass-through cells `a <= m <= b` newly quantified by
    /// this closing scheme into direct `a <= b` edges with `m := a`, so chained
    /// polymorphic wrappers keep O(1) scheme cells instead of growing per hop.
    fn contract_passthrough(
        &self,
        t: &Type,
        own: &[TVar],
        newly: &AHashSet<usize>,
        depth: u32,
        mark: ScopeMark,
    ) {
        if self.attempts > 0 || newly.len() < 2 {
            return;
        }
        let can_mutate = |v: &TVar| v.is_owned();
        let mut sig_cells: LPooled<AHashSet<usize>> = LPooled::take();
        {
            let mut cs: SmallVec<[TVar; 4]> = SmallVec::new();
            cells_of(t, true, &mut cs);
            for v in cs {
                sig_cells.insert(v.cell_addr());
            }
        }
        let own_set: LPooled<AHashSet<usize>> =
            own.iter().map(|v| v.cell_addr()).collect();
        let relay_ends = |m: &TVar| -> Option<(TVar, TVar)> {
            let ma = m.cell_addr();
            if !newly.contains(&ma)
                || sig_cells.contains(&ma)
                || !m.name.starts_with('_')
                || !m.is_owned()
            {
                return None;
            }
            let (a, b, from) = m.peek(|c| {
                if c.binding.is_some()
                    || (c.facts.bits() & !(crate::typ::tvar::CellFact::Closed as u8)) != 0
                    || !c.above.declared().is_empty()
                    || c.above.upper().len() != 1
                {
                    return None;
                }
                let b = match &c.above.upper()[0] {
                    Type::TVar(b) => b.clone(),
                    _ => return None,
                };
                let (a, from) = match &c.solving {
                    Some(k) => {
                        if !k.uses.is_empty()
                            || !k.left.is_empty()
                            || k.demanded
                            || k.made
                            || !k.sinks.is_empty()
                            || k.from.len() > 1
                        {
                            return None;
                        }
                        let a = match (c.lower.as_slice(), k.feeders.as_slice()) {
                            ([Type::TVar(a)], []) => a.clone(),
                            ([], [a]) => a.clone(),
                            _ => return None,
                        };
                        (a, k.from.first().cloned())
                    }
                    None => match c.lower.as_slice() {
                        [Type::TVar(a)] => (a.clone(), None),
                        _ => return None,
                    },
                };
                Some((a, b, from))
            })?;
            if from.as_ref().is_some_and(|f| !f.same_cell(&a)) {
                return None;
            }
            let (aa, ba) = (a.cell_addr(), b.cell_addr());
            if aa == ma
                || ba == ma
                || !newly.contains(&aa)
                || !newly.contains(&ba)
                || !own_set.contains(&aa)
                || !own_set.contains(&ba)
                || a.is_bound()
                || b.is_bound()
                || !can_mutate(&a)
                || !can_mutate(&b)
            {
                return None;
            }
            Some((a, b))
        };
        let mut cands: LPooled<AHashMap<usize, (usize, usize)>> = LPooled::take();
        let mut cand_order: LPooled<Vec<TVar>> = LPooled::take();
        for m in own.iter() {
            if let Some((a, b)) = relay_ends(m) {
                cands.insert(m.cell_addr(), (a.cell_addr(), b.cell_addr()));
                cand_order.push(m.clone());
            }
        }
        if cands.is_empty() {
            return;
        }
        let mut pinned: LPooled<AHashSet<usize>> = LPooled::take();
        self.collect_pending_cells(mark, &mut pinned);
        let add_cells = |ty: &Type, pinned: &mut AHashSet<usize>| {
            let mut cs: SmallVec<[TVar; 4]> = SmallVec::new();
            cells_of(ty, true, &mut cs);
            for v in cs {
                pinned.insert(v.cell_addr());
            }
        };
        for &id in self.selects_since(mark).iter() {
            for v in self.select_ins(id) {
                pinned.insert(v.cell_addr());
            }
            for v in self.select_cells(id) {
                pinned.insert(v.cell_addr());
            }
        }
        for (a, b) in self.after.iter().chain(self.cycles.iter()) {
            pinned.insert(a.cell_addr());
            pinned.insert(b.cell_addr());
        }
        for (&(k, _, _), (v1, _, v2)) in self.twins.iter() {
            pinned.insert(k);
            pinned.insert(v1.cell_addr());
            pinned.insert(v2.cell_addr());
        }
        if let Some(closing) = &self.closing {
            pinned.extend(closing.iter().copied());
        }
        let pin_left = |l: &Left, pinned: &mut AHashSet<usize>| {
            let mut cs: SmallVec<[TVar; 4]> = SmallVec::new();
            l.cells(&mut cs);
            for v in cs {
                pinned.insert(v.cell_addr());
            }
            if let Left::Asked(a) = l {
                for p in a.1.iter() {
                    add_cells(p, pinned);
                }
            }
        };
        for v in own.iter() {
            let va = v.cell_addr();
            for l in v.cell_lower().iter() {
                match l {
                    Type::TVar(u)
                        if !u.is_bound()
                            && cands
                                .get(&u.cell_addr())
                                .is_some_and(|&(_, b)| b == va) => {}
                    _ => add_cells(l, &mut pinned),
                }
            }
            for d in v.cell_declared().iter() {
                add_cells(d, &mut pinned);
            }
            for u_ty in v.cell_upper().iter() {
                match u_ty {
                    Type::TVar(u)
                        if !u.is_bound()
                            && cands
                                .get(&u.cell_addr())
                                .is_some_and(|&(a, _)| a == va) => {}
                    _ => add_cells(u_ty, &mut pinned),
                }
            }
            for (u, _, _) in uses(v).iter() {
                u.each(&mut |ut| add_cells(ut, &mut pinned));
            }
            for l in known(v, |k| k.left.clone()).iter() {
                pin_left(l, &mut pinned);
            }
            let (feds, from, sinks) = v.peek(|c| match &c.solving {
                Some(k) => (k.feeders.clone(), k.from.clone(), k.sinks.clone()),
                None => (SmallVec::new(), SmallVec::new(), SmallVec::new()),
            });
            for f in feds.iter().chain(from.iter()) {
                if !cands.get(&f.cell_addr()).is_some_and(|&(_, b)| b == va) {
                    pinned.insert(f.cell_addr());
                }
            }
            for f in sinks.iter() {
                pinned.insert(f.cell_addr());
            }
        }
        // Any non-scheme open cell created in this scope that has demands, uses,
        // lefts, or was claimed to `<= depth` pins the cells it mentions; a pure
        // dead-end observer cell (only `lower`, no upper/uses/lefts, deeper than
        // `depth`) safely follows `m := a`.
        for v in self.cells[mark.cells.min(self.cells.len())..].iter() {
            let va = v.cell_addr();
            if own_set.contains(&va) || v.is_bound() {
                continue;
            }
            let active = v.level().depth() <= depth
                || v.peek(|c| {
                    !c.above.is_empty()
                        || c.solving.as_ref().is_some_and(|k| {
                            !k.uses.is_empty()
                                || !k.left.is_empty()
                                || k.demanded
                                || !k.sinks.is_empty()
                        })
                });
            if !active {
                continue;
            }
            for l in v.cell_lower().iter() {
                add_cells(l, &mut pinned);
            }
            for u_ty in v.cell_above().iter() {
                add_cells(u_ty, &mut pinned);
            }
            for (u, _, _) in uses(v).iter() {
                u.each(&mut |ut| add_cells(ut, &mut pinned));
            }
            for l in known(v, |k| k.left.clone()).iter() {
                pin_left(l, &mut pinned);
            }
            for f in feeders(v).iter() {
                pinned.insert(f.cell_addr());
            }
        }
        let mut contracted: LPooled<Vec<TVar>> = LPooled::take();
        for m in cand_order.iter() {
            let ma = m.cell_addr();
            if pinned.contains(&ma) {
                continue;
            }
            let Some((a, b)) = relay_ends(m) else {
                continue;
            };
            let (aa, ba) = (a.cell_addr(), b.cell_addr());
            let a_declared = a.cell_declared();
            let a_upper = a.cell_upper();
            let b_lower = b.cell_lower();
            let b_feeders = feeders(&b);
            let has_a_edge = a_upper.iter().any(
                |u| matches!(u, Type::TVar(tv) if !tv.is_bound() && tv.cell_addr() == ma),
            );
            let has_b_lower = b_lower.iter().any(
                |l| matches!(l, Type::TVar(tv) if !tv.is_bound() && tv.cell_addr() == ma),
            );
            let has_b_feeder = b_feeders.iter().any(|f| f.cell_addr() == ma);
            if !has_a_edge || (!has_b_lower && !has_b_feeder) {
                continue;
            }
            let mut new_upper: SmallVec<[Type; 2]> =
                SmallVec::with_capacity(a_upper.len());
            let mut pushed_b = aa == ba
                || a_upper.iter().any(|u| {
                    matches!(u, Type::TVar(tv) if !tv.is_bound() && tv.cell_addr() == ba)
                });
            for u in a_upper {
                if matches!(&u, Type::TVar(tv) if !tv.is_bound() && tv.cell_addr() == ma)
                {
                    if !pushed_b {
                        new_upper.push(Type::TVar(b.clone()));
                        pushed_b = true;
                    }
                } else {
                    new_upper.push(u);
                }
            }
            let new_lower = has_b_lower.then(|| {
                let mut out: SmallVec<[Type; 1]> = SmallVec::with_capacity(b_lower.len());
                let mut pushed_a = aa == ba
                    || b_lower.iter().any(|l| {
                        matches!(l, Type::TVar(tv) if !tv.is_bound() && tv.cell_addr() == aa)
                    });
                for l in b_lower {
                    if matches!(&l, Type::TVar(tv) if !tv.is_bound() && tv.cell_addr() == ma) {
                        if !pushed_a {
                            out.push(Type::TVar(a.clone()));
                            pushed_a = true;
                        }
                    } else {
                        out.push(l);
                    }
                }
                out
            });
            let new_feeders = has_b_feeder.then(|| {
                let mut out: SmallVec<[TVar; 1]> =
                    SmallVec::with_capacity(b_feeders.len());
                let mut pushed_a =
                    aa == ba || b_feeders.iter().any(|f| f.cell_addr() == aa);
                for f in b_feeders {
                    if f.cell_addr() == ma {
                        if !pushed_a {
                            out.push(a.clone());
                            pushed_a = true;
                        }
                    } else {
                        out.push(f);
                    }
                }
                out
            });
            a.write_cell(|c| c.above.set(a_declared, new_upper));
            {
                let new_from = (aa != ba).then(|| a.clone());
                b.write_cell(|w| {
                    if let Some(nl) = new_lower {
                        w.lower = nl;
                    }
                    if let Some(k) = w.solving.as_mut() {
                        if let Some(nf) = new_feeders {
                            k.feeders = nf;
                        }
                        k.replace_from(ma, new_from);
                    }
                });
            }
            m.write_cell(|w| {
                w.lower.clear();
                w.above.set(std::iter::empty(), std::iter::empty());
                if let Some(k) = w.solving.as_mut() {
                    k.feeders.clear();
                    k.from.clear();
                    k.from_addrs = None;
                }
                w.set_binding(Some(Type::TVar(a.clone())));
            });
            contracted.push(m.clone());
        }
        if !contracted.is_empty() {
            debug(|| format!("contracted {} pass-through cells", contracted.len()));
        }
        // Path-compress contracted bindings to 1 hop so DefTable lookups never
        // chase chains of contracted cells.
        for m in contracted.iter() {
            let mut cur = match &m.binding() {
                Some(Type::TVar(t)) => t.clone(),
                _ => continue,
            };
            let first_addr = cur.cell_addr();
            loop {
                match &cur.binding() {
                    Some(Type::TVar(next)) if !next.same_cell(&cur) => cur = next.clone(),
                    _ => break,
                }
            }
            if cur.cell_addr() != first_addr {
                m.write_cell(|c| c.set_binding(Some(Type::TVar(cur))));
            }
        }
    }

    /// Whether the cell `v` reaches a variable of this scheme (`scheme_vars`).
    fn reaches_variable(&self, v: &TVar, scheme_vars: &Cells) -> bool {
        if scheme_vars.is_empty() {
            return false;
        }
        let mut reached = Cells::new();
        self.reach(&Type::TVar(v.clone()), &mut reached);
        reached.iter().any(|u| scheme_vars.has(u))
    }

    /// The order and the comparison asked of the cell `v` hold of `t`, a
    /// type of the closing definition's that `v` holds, read with its open
    /// parts as no type yet: what no instance's types change is judged
    /// here, since a function has no order at any of them.
    fn hold_shape(&self, env: &Env, v: &TVar, t: &Type) -> Result<()> {
        let shape: SmallVec<[Type; 1]> = v
            .cell_above()
            .into_iter()
            .filter(|p| matches!(p, Type::Bound(Bound::Ordered | Bound::Discernible)))
            .collect();
        if shape.is_empty() {
            return Ok(());
        }
        self.hold(env, &v.name, &shape, &deep(t)).map_err(|e| self.placed_at(v, e))
    }

    /// A cell of the definition closing over `depth` that one of its
    /// scheme's variables flows into is each instance's too: a cell of a
    /// definition inside it, whose bound a deeper cell keeps, so the
    /// variable does not reach it. It is the scheme's, and the variable
    /// holds it from above, so a copy of the variable has a copy of it.
    fn quantify_fed(
        &mut self,
        depth: u32,
        mark: usize,
        scheme: &mut Cells,
        kept: &mut Cells,
        mut newly: Option<&mut AHashSet<usize>>,
    ) {
        let mut found = true;
        while found {
            found = false;
            for i in mark..self.cells.len() {
                let v = self.cells[i].clone();
                if !v.is_owned() || !open_own(&v, depth) {
                    continue;
                }
                let (lower, feds) = v.peek(|c| {
                    let feds =
                        c.solving.as_ref().map(|k| k.feeders.clone()).unwrap_or_default();
                    (c.lower.clone(), feds)
                });
                let mut vars: SmallVec<[TVar; 2]> = SmallVec::new();
                for l in lower.iter() {
                    if let Type::TVar(w) = &shallow(l)
                        && scheme.has(w)
                        && !vars.iter().any(|x| x.same_cell(w))
                    {
                        vars.push(w.clone());
                    }
                }
                for w in feds.iter() {
                    if !w.is_bound()
                        && scheme.has(w)
                        && !vars.iter().any(|x| x.same_cell(w))
                    {
                        vars.push(w.clone());
                    }
                }
                if vars.is_empty() {
                    continue;
                }
                for w in vars.iter() {
                    self.write(w, Kept::Upper(Type::TVar(v.clone())));
                }
                let added =
                    self.quantify_in(&Type::TVar(v), depth, kept, newly.as_deref_mut());
                for u in added.iter() {
                    scheme.insert(u);
                }
                found = true
            }
        }
    }

    fn generalize_left_cells(&self, t: &Type, depth: u32) {
        let mut cs = SmallVec::new();
        cells_of(t, false, &mut cs);
        for c in cs {
            if open_own(&c, depth) {
                let mut reached = Cells::new();
                self.reach(&Type::TVar(c.clone()), &mut reached);
                for u in std::iter::once(&c)
                    .chain(reached.iter().filter(|u| open_own(u, depth)))
                {
                    if u.is_owned() {
                        known_mut(u, |k| k.quantified = true);
                        u.generalize();
                    }
                }
            }
        }
    }

    /// Make the closing definition's cell `v` each instance's, with what
    /// stands between it and the scheme's variables it reaches, so a copy
    /// reads no cell of the definition; the cells it reaches.
    fn instances_own(&self, v: &TVar, depth: u32) -> Cells {
        v.generalize();
        let mut reached = Cells::new();
        self.reach(&Type::TVar(v.clone()), &mut reached);
        for u in reached.iter().filter(|u| open_own(u, depth)) {
            u.generalize();
        }
        reached
    }

    /// Leave a check to the instances of the scheme whose variables `t`
    /// holds: each of those variables keeps what `left` gives for it.
    pub(super) fn leave(&self, t: &Type, left: impl Fn(&[Left]) -> Option<Left>) {
        let mut cells = SmallVec::new();
        cells_of(t, true, &mut cells);
        for v in cells.iter().filter(|v| v.level().is_generic() && v.is_owned()) {
            // `left` reads cells, `v` among them, so not under its lock
            let ls = known(v, |k| k.left.clone());
            if let Some(l) = left(&ls) {
                known_mut(v, |k| k.left.push(l))
            }
        }
    }
}
