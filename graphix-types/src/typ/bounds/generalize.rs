use super::{
    Asked, Cells, Chained, Comparison, HeldBack, Instantiated, Keeps, Kept, Left, Made,
    SealedSink, Solving, Use, cells_of,
    copy::holds_unowned,
    debug, deep, feeders,
    fix::{
        CellGraph, finite_all, incomparable, kinds_apart, not_one, one_type, tarjan_scc,
    },
    fixes, is_predicate, known, known_mut, later, map_cells, open, open_cells, open_own,
    placed, produced_outs, quantified,
    relate::join,
    scheme, shallow, singleton, union_of, use_outs, uses,
};
use crate::{
    Gc,
    env::Env,
    expr::Told,
    stack::ensure_sufficient,
    typ::{
        Bound, DefaultType, Mutability, TVar, Type, node_addr,
        setops::strictly_identical,
        tvar::{AtLevel, Level, ShortName},
    },
};
use ahash::{AHashMap, AHashSet};
use anyhow::{Result, anyhow, bail};
use compact_str::format_compact;
use poolshark::local::LPooled;
use smallvec::SmallVec;

fn rewrite_collapsed(
    t: &Type,
    collapse: &AHashMap<usize, Type>,
    memo: &mut AHashMap<usize, Option<Type>>,
) -> Option<Type> {
    ensure_sufficient(|| {
        if let Some(addr) = node_addr(t) {
            if let Some(scheme) = collapse.get(&addr) {
                return Some(scheme.clone());
            }
            if let Some(cached) = memo.get(&addr) {
                return cached.clone();
            }
            memo.insert(addr, None);
            let out = t.cow_children(&mut |c| rewrite_collapsed(c, collapse, memo));
            memo.insert(addr, out.clone());
            out
        } else {
            match t {
                Type::App(..) => {
                    t.cow_children(&mut |ch| rewrite_collapsed(ch, collapse, memo))
                }
                _ => None,
            }
        }
    })
}

/// The deepest enclosing level (at most `depth`, and at least `w`'s depth)
/// reachable from `p` through the edges [`TVar::claim`] traverses, so claiming
/// `p` never lowers an enclosing scope's cell below its own level.
fn claim_level_for(p: &TVar, w: &TVar, depth: u32) -> Level {
    fn push_tvars(
        t: &Type,
        seen_nodes: &mut AHashSet<usize>,
        out: &mut SmallVec<[TVar; 8]>,
    ) {
        ensure_sufficient(|| match t {
            Type::TVar(tv) => {
                if !tv.level().is_generic() {
                    out.push(tv.clone());
                }
            }
            t if node_addr(t).is_some_and(|n| !seen_nodes.insert(n)) => (),
            t => t.for_each_child(&mut |c| push_tvars(c, seen_nodes, out)),
        })
    }
    let mut target = w.level();
    if target.depth() >= depth {
        return target;
    }
    let mut seen: LPooled<AHashSet<usize>> = LPooled::take();
    let mut seen_nodes: LPooled<AHashSet<usize>> = LPooled::take();
    let mut work: SmallVec<[TVar; 8]> = SmallVec::from_iter([p.clone()]);
    while let Some(v) = work.pop() {
        if !seen.insert(v.cell_addr()) {
            continue;
        }
        let (rigid, level, binding, above, lower, feeders) = v.peek(|c| {
            let feeders =
                c.solving.as_ref().map(|k| k.feeders.clone()).unwrap_or_default();
            (
                c.rigid_gates > 0,
                c.level,
                c.binding.clone(),
                SmallVec::<[Type; 1]>::from(c.above.all()),
                c.lower.clone(),
                feeders,
            )
        });
        if rigid || level.is_generic() || level.depth() <= target.depth() {
            continue;
        }
        if level.depth() <= depth {
            target = level;
            if target.depth() >= depth {
                break;
            }
            continue;
        }
        for t in binding.iter().chain(above.iter()).chain(lower.iter()) {
            push_tvars(t, &mut seen_nodes, &mut work);
        }
        for u in feeders {
            if !u.level().is_generic() {
                work.push(u);
            }
        }
    }
    target
}

/// An open cell at `depth` or shallower that `v` is produced into by a use
/// of (directly, or through intermediate local cells for projections): a
/// field, an element or a payload read of a value still undecided.
pub(super) fn produced_from_outside(v: &TVar, depth: u32) -> Option<TVar> {
    let sources = known(v, |k| k.from.clone());
    let mut work: SmallVec<[TVar; 4]> = SmallVec::new();
    let mut seen: LPooled<AHashSet<usize>> = LPooled::take();
    for w in sources {
        if w.is_bound() {
            continue;
        }
        if w.level().depth() <= depth {
            if uses(&w).iter().any(|(u, _, _)| use_outs(u).iter().any(|p| p.same_cell(v)))
            {
                return Some(w);
            }
        } else if !w.level().is_generic()
            && uses(&w)
                .iter()
                .any(|(u, _, _)| produced_outs(u).iter().any(|p| p.same_cell(v)))
            && seen.insert(w.cell_addr())
        {
            work.push(w);
        }
    }
    while let Some(cur) = work.pop() {
        let from = known(&cur, |k| k.from.clone());
        let lower = cur.cell_lower();
        for next in
            from.into_iter().chain(lower.into_iter().filter_map(|l| match &shallow(&l) {
                Type::TVar(u) => Some(u.clone()),
                _ => None,
            }))
        {
            if next.is_bound() || next.level().is_generic() || quantified(&next) {
                continue;
            }
            if next.level().depth() <= depth {
                return Some(next);
            }
            if seen.insert(next.cell_addr()) {
                work.push(next);
            }
        }
    }
    None
}

/// The open cells of `t` where it takes a value (a function's argument, a
/// writable reference, a parameter of an abstract or named type, which are
/// read both ways), `positive` where `t` itself gives one.
pub(super) fn negative_cells(t: &Type, positive: bool, out: &mut SmallVec<[TVar; 8]>) {
    // a part many places share is walked once each way: a type is a
    // graph, and its paths are exponentially many
    fn go(
        t: &Type,
        positive: bool,
        out: &mut SmallVec<[TVar; 8]>,
        seen: &mut AHashSet<(usize, bool)>,
    ) {
        let node = match t {
            Type::TVar(v) => Some(v.cell_addr()),
            t => node_addr(t),
        };
        if node.is_some_and(|n| !seen.insert((n, positive))) {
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
                        Some(DefaultType::Each) | None => (),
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
    go(t, positive, out, &mut LPooled::take())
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
    let settled = matches!(formal, Type::TVar(tv) if tv.settled_bottom());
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

/// Whether `t` mentions any variable in `declared`.
fn has_declared(t: &Type, declared: &Cells) -> bool {
    if declared.is_empty() {
        return false;
    }
    let mut cells: SmallVec<[TVar; 4]> = SmallVec::new();
    cells_of(t, true, &mut cells);
    cells.iter().any(|u| declared.has(u))
}

impl Solving {
    fn reach_filtered(&self, t: &Type, seen: &mut Cells, admit: impl Fn(&TVar) -> bool) {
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
    /// bounds, the cells that feed it, and those its uses produce.
    pub(super) fn next(&self, v: &TVar, out: &mut SmallVec<[TVar; 4]>) {
        let (lower, upper, feeders, uses) = v.peek(|c| {
            let lower = c.lower.clone();
            let upper: SmallVec<[Type; 1]> = c.above.all().into();
            match &c.solving {
                Some(k) => (lower, upper, k.feeders.clone(), k.uses.clone()),
                None => (lower, upper, SmallVec::new(), SmallVec::new()),
            }
        });
        lower.iter().chain(upper.iter()).for_each(|b| cells_of(b, false, out));
        out.extend(feeders.into_iter().filter(|u| u.is_open()));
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
        let mut all = Cells::new();
        self.reach(t, &mut all);
        all.iter().any(quantified)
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
        let _ = self.quantify_in(t, depth, &mut kept, false, None);
    }

    fn quantify_in(
        &mut self,
        t: &Type,
        depth: u32,
        kept: &mut Cells,
        closing: bool,
        mut newly: Option<&mut AHashSet<usize>>,
    ) -> Cells {
        self.reach_above(t, depth, None, kept);
        let mut out = Cells::new();
        for v in kept.iter().filter(|v| quantified(v) || v.is_frozen()) {
            out.insert(v);
        }
        let has_deep_kept = kept
            .iter()
            .any(|v| !quantified(v) && !v.is_frozen() && v.level().depth() > depth);
        if !has_deep_kept && !closing {
            return out;
        }
        let late = self.given_late(depth, kept);
        if !has_deep_kept && late.is_empty() {
            return out;
        }
        let late_targets: SmallVec<[(TVar, Level); 4]> =
            late.iter().map(|(p, w)| (p.clone(), claim_level_for(p, w, depth))).collect();
        let mut claiming: LPooled<AHashSet<usize>> = LPooled::take();
        for (p, target) in &late_targets {
            if !p.is_bound()
                && !quantified(p)
                && !p.level().is_generic()
                && p.level().depth() > target.depth()
            {
                claiming.insert(p.cell_addr());
            }
        }
        let mut live_without_late = Cells::new();
        if !claiming.is_empty() {
            self.reach_above(t, depth, Some(&claiming), &mut live_without_late);
        }
        // Detach bare `p <= x` edges (declared or upper) from `late` cells
        // into deeper non-rigid scheme cells reachable without `late` before
        // claiming `p`, so `p.claim` does not lower scheme cells out of the
        // scheme; re-attach as `shallow_flow` and a feeder on `x`.
        let mut detached: SmallVec<[(TVar, TVar); 4]> = SmallVec::new();
        for (p, target) in &late_targets {
            if !claiming.contains(&p.cell_addr()) {
                continue;
            }
            let mut drop_idx: SmallVec<[usize; 2]> = SmallVec::new();
            for (i, u) in p.cell_above().iter().enumerate() {
                if let Type::TVar(x) = &shallow(u)
                    && !x.is_rigid()
                    && !claiming.contains(&x.cell_addr())
                    && live_without_late.has(x)
                    && !x.is_bound()
                    && !quantified(x)
                    && !x.level().is_generic()
                    && x.level().depth() > target.depth()
                {
                    drop_idx.push(i);
                    detached.push((p.clone(), x.clone()));
                }
            }
            if !drop_idx.is_empty() {
                let mut cur = 0usize;
                p.with_cell(|cell| {
                    cell.write().above.retain_all(|_| {
                        let keep = !drop_idx.contains(&cur);
                        cur += 1;
                        keep
                    });
                });
            }
        }
        for (p, target) in &late_targets {
            if !p.is_bound()
                && !quantified(p)
                && !p.level().is_generic()
                && p.level().depth() > target.depth()
            {
                self.track(p);
                p.claim(*target);
            }
        }
        for v in kept
            .iter()
            .filter(|v| !quantified(v) && !v.is_frozen() && v.level().depth() > depth)
        {
            if let Some(w) = produced_from_outside(v, depth) {
                self.track(v);
                v.claim(claim_level_for(v, &w, depth));
            }
        }
        for (p, x) in detached {
            if x.level().depth() <= p.level().depth() {
                self.write(&p, Kept::Upper(Type::TVar(x)));
            } else {
                self.record_shallow_flow(&p, &x);
                if !known(&x, |k| k.feeders.iter().any(|f| f.same_cell(&p))) {
                    self.write(&x, Kept::Feeder(p));
                }
            }
        }
        if !late.is_empty() && !self.shallow_flow.is_empty() {
            let mut promote: SmallVec<[(TVar, TVar); 4]> = SmallVec::new();
            for (addr, (w, _)) in &self.shallow_to_deep {
                if !w.is_open()
                    || quantified(w)
                    || w.level().is_generic()
                    || w.level().depth() > depth
                {
                    continue;
                }
                if let Some(tos) = self.shallow_flow.get(addr) {
                    for to in tos {
                        if !to.is_bound()
                            && !quantified(to)
                            && !to.level().is_generic()
                            && to.level().depth() <= w.level().depth()
                        {
                            promote.push((w.clone(), to.clone()));
                        }
                    }
                }
            }
            for (w, to) in promote {
                let has = w
                    .cell_upper()
                    .iter()
                    .any(|b| matches!(&shallow(b), Type::TVar(t) if t.same_cell(&to)));
                if !has {
                    self.write(&w, Kept::Upper(Type::TVar(to.clone())));
                }
                if self.attempts == 0
                    && let Some(tos) = self.shallow_flow.get_mut(&w.cell_addr())
                {
                    let wa = w.cell_addr();
                    let ta = to.cell_addr();
                    self.shallow_flow_edges.remove(&(wa, ta));
                    tos.retain(|t| !t.same_cell(&to));
                    if tos.is_empty() {
                        self.shallow_flow.remove(&wa);
                    }
                }
            }
        }
        *kept = Cells::new();
        self.reach_above(t, depth, None, kept);
        let mut out = Cells::new();
        for v in kept.iter() {
            if quantified(v) || v.is_frozen() {
                out.insert(v);
            } else if v.level().depth() > depth {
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

    /// Whether `v` reaches an un-claimed `kept` cell deeper than `depth`
    /// through its lower bounds or feeders: claiming `v` would lower that
    /// scheme cell out of the scheme.
    fn reaches_kept_below(
        v: &TVar,
        kept: &Cells,
        late_idx: &AHashMap<usize, usize>,
        depth: u32,
    ) -> bool {
        if kept.met.is_empty() {
            return false;
        }
        let mut seen: LPooled<AHashSet<usize>> = LPooled::take();
        seen.insert(v.cell_addr());
        let mut work: SmallVec<[TVar; 4]> = SmallVec::from_iter([v.clone()]);
        while let Some(cur) = work.pop() {
            let mut next: SmallVec<[TVar; 4]> = SmallVec::new();
            cur.cell_lower().iter().for_each(|l| cells_of(l, false, &mut next));
            next.extend(known(&cur, |k| k.feeders.clone()));
            for u in next {
                if u.is_bound()
                    || quantified(&u)
                    || u.level().is_generic()
                    || u.level().depth() <= depth
                    || late_idx.contains_key(&u.cell_addr())
                {
                    continue;
                }
                if kept.has(&u) && produced_from_outside(&u, depth).is_none() {
                    return true;
                }
                if seen.insert(u.cell_addr()) {
                    work.push(u);
                }
            }
        }
        false
    }

    /// The cells a `?`, a `$`, a chain, a select, a held relation, or an outer
    /// open cell's uses / non-`kept` cross-depth flows give a type after the
    /// definition closing over `depth` has closed, each with a cell at `depth`
    /// or shallower that decides it. What such a cell gives in turn is given
    /// as late, except where it flows directly into a bare variable of the
    /// scheme (`kept`) or a cell fed by one, which stays at its own depth.
    fn given_late(&mut self, depth: u32, kept: &Cells) -> SmallVec<[(TVar, TVar); 4]> {
        let mut late: SmallVec<[(TVar, TVar); 4]> = SmallVec::new();
        let mut late_idx: LPooled<AHashMap<usize, usize>> = LPooled::take();
        let push_late = |late: &mut SmallVec<[(TVar, TVar); 4]>,
                         late_idx: &mut AHashMap<usize, usize>,
                         c: TVar,
                         w: &TVar| {
            if c.is_bound() || c.level().is_generic() || c.level().depth() <= depth {
                return;
            }
            let addr = c.cell_addr();
            if let Some(&i) = late_idx.get(&addr) {
                if w.level().depth() > late[i].1.level().depth() {
                    late[i].1 = w.clone();
                }
            } else {
                let i = late.len();
                late_idx.insert(addr, i);
                late.push((c, w.clone()));
            }
        };
        for (_, (w, _)) in &self.shallow_to_deep {
            if !w.is_open()
                || quantified(w)
                || w.level().is_generic()
                || w.level().depth() > depth
            {
                continue;
            }
            for (u, _, _) in uses(w) {
                for p in use_outs(&u) {
                    push_late(&mut late, &mut late_idx, p, w);
                }
            }
        }
        if let Some(buckets) = self.with_uses.get(depth as usize..) {
            let mut seen_w: LPooled<AHashSet<usize>> = LPooled::take();
            for bucket in buckets {
                for w in bucket {
                    let wa = w.cell_addr();
                    if !seen_w.insert(wa)
                        || !w.is_open()
                        || quantified(w)
                        || w.level().is_generic()
                        || w.level().depth() > depth
                        || self.shallow_to_deep.contains_key(&wa)
                    {
                        continue;
                    }
                    for (u, _, _) in uses(w) {
                        for p in use_outs(&u) {
                            push_late(&mut late, &mut late_idx, p, w);
                        }
                    }
                }
            }
        }
        for (addr, (w, _)) in &self.shallow_to_deep {
            if !w.is_open()
                || quantified(w)
                || w.level().is_generic()
                || w.level().depth() > depth
            {
                continue;
            }
            if let Some(tos) = self.shallow_flow.get(addr) {
                for to in tos {
                    if !to.is_bound()
                        && !quantified(to)
                        && !to.level().is_generic()
                        && to.level().depth() > depth
                        && !kept.has(to)
                        && !Self::reaches_kept_below(to, kept, &late_idx, depth)
                    {
                        push_late(&mut late, &mut late_idx, to.clone(), w);
                    }
                }
            }
        }
        if late.is_empty()
            && self.strips.is_empty()
            && self.chains.is_empty()
            && self.late_selects.is_empty()
            && self.held.is_empty()
        {
            return late;
        }
        type Ends = (SmallVec<[TVar; 4]>, SmallVec<[TVar; 4]>);
        let mut held: SmallVec<[Ends; 4]> = SmallVec::new();
        for (operand, out, raised, _) in self.strips.iter() {
            let mut outs = open_cells(out);
            raised.iter().for_each(|r| outs.extend(open_cells(r)));
            held.push((open_cells(operand), outs))
        }
        for (c, _) in self.chains.iter() {
            let ins = match c {
                Chained::Read(_, chain) => open_cells(chain),
                Chained::Relation(a, b) => {
                    let mut ins = open_cells(a);
                    ins.extend(open_cells(b));
                    ins
                }
            };
            held.push((ins, c.outs(self)))
        }
        let mut i = 0;
        while i < self.late_selects.len() {
            let id = self.late_selects[i];
            let mut outs = self.select_cells(id);
            outs.retain(|v| {
                !v.is_bound()
                    && !quantified(v)
                    && !v.level().is_generic()
                    && v.level().depth() > 0
            });
            if outs.is_empty() {
                self.late_selects.swap_remove(i);
                continue;
            }
            outs.retain(|v| v.level().depth() > depth);
            if !outs.is_empty() {
                let ins = self.select_ins(id);
                if !ins.is_empty() {
                    held.push((ins, outs));
                }
            }
            i += 1;
        }
        for (a, b, scheme) in self.held.iter() {
            if !scheme {
                let mut outs = open_cells(b);
                outs.retain(|v| {
                    !quantified(v) && !v.level().is_generic() && v.level().depth() > depth
                });
                if !outs.is_empty() {
                    let ins = open_cells(a);
                    if !ins.is_empty() {
                        held.push((ins, outs));
                    }
                }
            }
        }
        if late.is_empty() && held.is_empty() {
            return late;
        }
        let mut spread = 0;
        loop {
            while spread < late.len() {
                let (p, w) = late[spread].clone();
                spread += 1;
                let mut given: SmallVec<[TVar; 4]> = SmallVec::new();
                for u in p.cell_above().iter() {
                    match &shallow(u) {
                        // a variable of the scheme (or a cell fed by one) takes
                        // it at each copy, which keeps that edge
                        Type::TVar(x)
                            if kept.has(x)
                                || Self::reaches_kept_below(
                                    x, kept, &late_idx, depth,
                                ) =>
                        {
                            ()
                        }
                        u => cells_of(u, false, &mut given),
                    }
                }
                if let Some(tos) = self.shallow_flow.get(&p.cell_addr()) {
                    for x in tos {
                        if !x.is_bound()
                            && !quantified(x)
                            && !x.level().is_generic()
                            && !kept.has(x)
                            && !Self::reaches_kept_below(x, kept, &late_idx, depth)
                        {
                            given.push(x.clone());
                        }
                    }
                }
                uses(&p).iter().for_each(|(u, _, _)| given.extend(use_outs(u)));
                for c in given {
                    push_late(&mut late, &mut late_idx, c, &w);
                }
            }
            let before = late.len();
            held.retain(|(ins, outs)| {
                let mut read = Cells::new();
                ins.iter().for_each(|v| self.reach(&Type::TVar(v.clone()), &mut read));
                let outer = read
                    .iter()
                    .filter(|w| w.level().depth() <= depth)
                    .max_by_key(|w| w.level().depth())
                    .cloned();
                let given = || {
                    late.iter()
                        .filter(|(p, _)| read.has(p))
                        .map(|(_, w)| w)
                        .max_by_key(|w| w.level().depth())
                };
                match outer.or_else(|| given().cloned()) {
                    None => true,
                    Some(w) => {
                        for p in outs {
                            if kept.has(p)
                                || !Self::reaches_kept_below(p, kept, &late_idx, depth)
                            {
                                push_late(&mut late, &mut late_idx, p.clone(), &w);
                            }
                        }
                        false
                    }
                }
            });
            if late.len() == before {
                break;
            }
        }
        late
    }

    /// What the definition closing over `depth` asks of its scheme's
    /// variable `v` can be met: some value is of every type it is used as.
    /// One that cannot is a parameter no call can pass.
    fn meetable(&self, env: &Env, v: &TVar, depth: u32) -> Result<()> {
        // what is asked of the cells it is wanted as is asked of it
        let mut asked: SmallVec<[Type; 4]> = SmallVec::new();
        let mut seen: LPooled<AHashSet<usize>> = LPooled::take();
        seen.insert(v.cell_addr());
        let mut work: SmallVec<[TVar; 4]> = SmallVec::from_iter([v.clone()]);
        while let Some(w) = work.pop() {
            for u in w.cell_above().iter() {
                match &shallow(u) {
                    // a cell outside the definition is asked more after it
                    // closes: each call's flow into it is judged there
                    Type::TVar(c) if c.level().depth() <= depth => (),
                    Type::TVar(c) if seen.insert(c.cell_addr()) => work.push(c.clone()),
                    // nothing is asked of a cell wanted as nothing but
                    // that nothing flows into it, which its flows are
                    // held to
                    Type::TVar(_) | Type::Bound(_) | Type::Bottom => (),
                    s if s.is_trait_ref(env) => (),
                    s => asked.push(deep(s)),
                }
            }
        }
        self.meet_compatible(env, &asked)
            .map(|_| ())
            .map_err(|e| anyhow!("{e}: nothing can be passed for it"))
    }

    /// Check [`Self::meetable`] for every cell of `own` in one pass over the
    /// upper-bound graph above `depth`.
    fn meetable_all(&self, env: &Env, own: &[TVar], depth: u32) -> Result<()> {
        if own.is_empty() {
            return Ok(());
        }
        if own.len() == 1 {
            return self.meetable(env, &own[0], depth);
        }
        let mut g = CellGraph::new();
        for v in own.iter() {
            g.add(v);
        }
        let mut edges: LPooled<Vec<SmallVec<[usize; 4]>>> = LPooled::take();
        let mut direct: LPooled<Vec<SmallVec<[Type; 2]>>> = LPooled::take();
        let mut any_direct = false;
        while let Some(i) = g.work.pop() {
            let w = g.nodes[i].clone();
            let mut out: SmallVec<[usize; 4]> = SmallVec::new();
            let mut dir: SmallVec<[Type; 2]> = SmallVec::new();
            for u in w.cell_above().iter() {
                match &shallow(u) {
                    Type::TVar(c) if c.level().depth() <= depth => (),
                    Type::TVar(c) => out.push(g.add(c)),
                    Type::Bound(_) | Type::Bottom | Type::Any => (),
                    s if s.is_trait_ref(env) => (),
                    s => {
                        let d = deep(s);
                        if !matches!(d, Type::Bottom | Type::Any) {
                            dir.push(d);
                            any_direct = true;
                        }
                    }
                }
            }
            if edges.len() <= i {
                edges.resize_with(i + 1, SmallVec::new);
                direct.resize_with(i + 1, SmallVec::new);
            }
            edges[i] = out;
            direct[i] = dir;
        }
        if !any_direct {
            return Ok(());
        }
        edges.resize_with(g.nodes.len(), SmallVec::new);
        direct.resize_with(g.nodes.len(), SmallVec::new);
        let (comp, members, ranges) =
            tarjan_scc(g.nodes.len(), |v, e| edges[v].get(e).copied());
        const EMPTY: usize = usize::MAX;
        let num_scc = ranges.len();
        let mut source: LPooled<Vec<usize>> = LPooled::take();
        source.resize(num_scc, EMPTY);
        // If every demand reachable from SCC `s` is structurally identical to a
        // single type `T`, record `(T, pair_checked)`.
        let mut single: LPooled<Vec<Option<(Type, bool)>>> = LPooled::take();
        single.resize_with(num_scc, || None);
        for (s, &(start, end)) in ranges.iter().enumerate() {
            let scc = &members[start..end];
            let mut direct_count = 0usize;
            let mut common_ty: Option<Type> = None;
            let mut uniform = true;
            for &u in scc {
                for t in direct[u].iter() {
                    direct_count += 1;
                    match &common_ty {
                        None => common_ty = Some(t.clone()),
                        Some(cur) if !strictly_identical(cur, t) => uniform = false,
                        _ => (),
                    }
                }
            }
            let mut child_src = EMPTY;
            let mut multi_src = false;
            let mut child_count = 0usize;
            let mut child_pair_checked = false;
            for &u in scc {
                for &v in edges[u].iter() {
                    let c = comp[v];
                    if c == s || source[c] == EMPTY {
                        continue;
                    }
                    let cs = source[c];
                    if child_src == EMPTY {
                        child_src = cs;
                    } else if child_src != cs {
                        multi_src = true;
                    }
                    child_count += 1;
                    if uniform {
                        match (&common_ty, &single[c]) {
                            (_, None) => uniform = false,
                            (None, Some((ct, checked))) => {
                                common_ty = Some(ct.clone());
                                child_pair_checked |= *checked;
                            }
                            (Some(cur), Some((ct, checked))) => {
                                if strictly_identical(cur, ct) {
                                    child_pair_checked |= *checked;
                                } else {
                                    uniform = false;
                                }
                            }
                        }
                    }
                }
            }
            if direct_count == 0 && child_src == EMPTY {
                continue;
            }
            if direct_count == 0 && !multi_src {
                source[s] = child_src;
                single[s] = single[child_src].clone();
                continue;
            }
            if uniform && let Some(t) = common_ty {
                let total = direct_count + child_count;
                let pair_checked = if total <= 1 {
                    false
                } else if child_pair_checked {
                    true
                } else {
                    if self.meet_compatible(env, &[t.clone(), t.clone()]).is_err() {
                        self.meetable(env, &g.nodes[scc[0]], depth)?;
                    }
                    true
                };
                source[s] = s;
                single[s] = Some((t, pair_checked));
                continue;
            }
            self.meetable(env, &g.nodes[scc[0]], depth)?;
            source[s] = s;
        }
        Ok(())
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

    /// When a `Singleton` cell in a closing scheme meets multiple enclosing-scope
    /// lower bounds and at least one is still open, keep a witness `Singleton`
    /// cell at their deepest enclosing level so later flows into those outer
    /// cells are still checked to be one type even if the scheme is never called.
    fn preserve_outer_singleton(
        &mut self,
        env: &Env,
        v: &TVar,
        declared: &Cells,
        depth: u32,
    ) -> Result<()> {
        if !singleton(v) {
            return Ok(());
        }
        let mut outer_lowers: SmallVec<[Type; 4]> = SmallVec::new();
        let mut target_level: Option<Level> = None;
        for l in v.cell_lower().iter().map(deep) {
            if matches!(l, Type::Bottom) {
                continue;
            }
            let mut cs: SmallVec<[TVar; 4]> = SmallVec::new();
            cells_of(&l, true, &mut cs);
            let outer_only = cs.iter().all(|c| {
                !quantified(c)
                    && !c.level().is_generic()
                    && c.level().depth() <= depth
                    && !declared.has(c)
            });
            if !outer_only {
                continue;
            }
            for c in cs.iter().filter(|c| c.is_open()) {
                let lv = c.level();
                if target_level.is_none_or(|cur| lv.depth() > cur.depth()) {
                    target_level = Some(lv);
                }
            }
            outer_lowers.push(l);
        }
        let Some(target) = target_level else {
            return Ok(());
        };
        if outer_lowers.len() < 2
            && !outer_lowers.iter().any(|l| matches!(l, Type::Set(_)))
        {
            return Ok(());
        }
        let made = self
            .cells
            .iter()
            .position(|c| c.same_cell(v))
            .and_then(|i| self.made_at[i].clone());
        let w = {
            let _at = AtLevel::enter(target);
            TVar::default()
        };
        self.declare(&w, Type::Bound(Bound::Singleton));
        if let Some(m) = made
            && let Some(i) = self.cells.iter().position(|c| c.same_cell(&w))
        {
            self.made_at[i] = Some(m);
        }
        let wt = Type::TVar(w);
        for l in outer_lowers {
            self.constrain(env, &l, &wt)?;
        }
        Ok(())
    }

    fn check_scheme_own(
        &mut self,
        env: &Env,
        own: &[TVar],
        newly: &AHashSet<usize>,
        declared: &Cells,
        depth: u32,
    ) -> Result<()> {
        finite_all(own.iter())?;
        self.meetable_all(env, own, depth)?;
        for v in own.iter() {
            for l in v.cell_lower().iter() {
                self.hold_shape(env, v, l)?
            }
            if !declared.is_empty() && !self.sealed && !v.is_rigid() {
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
                if newly.contains(&v.cell_addr()) {
                    self.preserve_outer_singleton(env, v, declared, depth)?;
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
        mark: usize,
    ) -> Result<()> {
        self.generalize_in(env, t, depth, mark, None).map(|_| ())
    }

    /// [`Self::generalize`], recording every cell transitioned to
    /// `Level::GENERIC` by this close in `generalized`.
    pub fn generalize_collecting(
        &mut self,
        env: &Env,
        t: &Type,
        depth: u32,
        mark: usize,
        generalized: &mut Vec<TVar>,
    ) -> Result<()> {
        self.generalize_in(env, t, depth, mark, Some(generalized)).map(|_| ())
    }

    pub fn generalize_rewriting(
        &mut self,
        env: &Env,
        t: &Type,
        depth: u32,
        mark: usize,
    ) -> Result<Option<Type>> {
        self.generalize_in(env, t, depth, mark, None)
    }

    fn generalize_in(
        &mut self,
        env: &Env,
        t: &Type,
        depth: u32,
        mark: usize,
        mut generalized: Option<&mut Vec<TVar>>,
    ) -> Result<Option<Type>> {
        let mut declared = Cells::new();
        let mut extra: SmallVec<[TVar; 4]> = SmallVec::new();
        cells_of(t, true, &mut extra);
        for v in extra.drain(..) {
            if v.is_rigid() && v.level().depth() > depth && !v.level().is_generic() {
                declared.insert(&v);
            }
        }
        let mut next = 0;
        while let Some(v) = declared.met.get(next).cloned() {
            for bound in v.cell_above().iter() {
                extra.clear();
                cells_of(bound, true, &mut extra);
                for u in extra.drain(..) {
                    if u.is_rigid()
                        && u.level().depth() > depth
                        && !u.level().is_generic()
                    {
                        declared.insert(&u);
                    }
                }
            }
            next += 1;
        }
        debug(|| format!("generalize {t} over depth {depth}"));
        let mut kept = Cells::new();
        let mut newly: LPooled<AHashSet<usize>> = LPooled::take();
        let mut scheme_vars =
            self.quantify_in(t, depth, &mut kept, true, Some(&mut newly));
        if !scheme_vars.is_empty() {
            self.quantify_fed(depth, mark, &mut scheme_vars, &mut kept, Some(&mut newly));
        }
        let mut own: SmallVec<[TVar; 8]> = kept
            .iter()
            .filter(|v| !v.is_frozen() && v.level().depth() > depth && !v.is_bound())
            .cloned()
            .collect();
        self.check_scheme_own(env, &own, &newly, &declared, depth)?;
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
                self.quantify_in(t, depth, &mut after_kept, true, Some(&mut after_newly));
            for v in after_scheme.iter() {
                scheme_vars.insert(v);
            }
            if !scheme_vars.is_empty() {
                self.quantify_fed(
                    depth,
                    mark,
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
                    !v.is_frozen()
                        && v.level().depth() > depth
                        && !v.is_bound()
                        && !own_addrs.contains(&v.cell_addr())
                })
                .cloned()
                .collect();
            self.check_scheme_own(env, &after_own, &after_newly, &declared, depth)?;
            own.extend(after_own);
            newly.extend(after_newly.iter().copied());
        }
        if !declared.is_empty() {
            self.normalize_claimed_uses(env, &declared, depth)?;
        }
        self.outlived(env, &declared, depth, mark)?;
        // Cells bound by waiting selects whose waiting values depend on the
        // scheme are also each instance's to decide.
        if !scheme_vars.is_empty() {
            loop {
                let before = scheme_vars.met.len();
                for id in 0..self.selects.len() {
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
        let mut pending_singles: SmallVec<[TVar; 4]> = SmallVec::new();
        for v in self.cells[mark..].iter() {
            let pending = open_own(v, depth)
                && v.cell_above().iter().any(|c| matches!(c, Type::Bound(_)));
            if !pending {
                continue;
            }
            // one that reaches no variable of this scheme waits on a cell
            // of the code around, which leaves it when it closes
            if !self.reaches_variable(v, &scheme_vars) {
                continue;
            }
            pending_singles.push(v.clone());
            self.singles.push(v.clone());
            // each instance whose variables it reaches checks a copy
            let reached = self.instances_own(v, depth, generalized.as_deref_mut());
            for u in reached.iter().filter(|u| !u.same_cell(v)) {
                self.leave(&Type::TVar(u.clone()), |ls| {
                    let same = |l: &Left| matches!(l, Left::Single(w) if w.same_cell(v));
                    (!ls.iter().any(same)).then(|| Left::Single(v.clone()))
                })
            }
        }
        for v in pending_singles {
            self.preserve_outer_singleton(env, &v, &declared, depth)?;
        }
        // a predicate on a fixed cell that holds a declared variable of this
        // definition must already be declared by the signature

        if !declared.is_empty() && !self.sealed {
            for v in self.judged.iter() {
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
                }
            }
        }
        // a predicate of a type a variable of the scheme is part of is
        // each instance's to judge

        let sealed = self.sealed;
        let own_declared = |t: &Type| !sealed && has_declared(t, &declared);
        let (left, mine): (Vec<_>, Vec<_>) = std::mem::take(&mut self.judged)
            .into_iter()
            .partition(|v| v.binding().is_some_and(|t| scheme(&t) || own_declared(&t)));
        self.judged = mine;
        for v in left {
            let Some(t) = v.binding() else { continue };
            let predicates: SmallVec<[Type; 1]> =
                v.cell_above().into_iter().filter(|c| is_predicate(env, c)).collect();
            self.hold_shape(env, &v, &t)?;
            let asked = Gc::new(Asked(t, predicates, v.name.clone()));
            self.leave(&asked.0, |ls| {
                let same =
                    |l: &Left| matches!(l, Left::Asked(a) if Gc::ptr_eq(a, &asked));
                (!ls.iter().any(same)).then(|| Left::Asked(asked.clone()))
            })
        }
        self.judge_declared(env)?;
        // a comparison whose operands a variable of the scheme decides is
        // each instance's to judge: an operand that holds a cell each
        // instance copies, or a cell of the definition that waits on one
        let compared = std::mem::take(&mut self.compared);
        let waits = |s: &Self, operand: &Type| -> SmallVec<[TVar; 4]> {
            let mut cells = SmallVec::new();
            cells_of(operand, true, &mut cells);
            cells.retain(|c: &mut TVar| {
                open_own(c, depth) && s.reaches_variable(c, &scheme_vars)
            });
            cells
        };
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
        for c in std::mem::take(&mut self.compared_kinds) {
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
            let pair = Gc::new((a, b, ordered));
            let judges = |ls: &[Left]| {
                let same =
                    |l: &Left| matches!(l, Left::Compared(p) if Gc::ptr_eq(p, &pair));
                (!ls.iter().any(same)).then(|| Left::Compared(pair.clone()))
            };
            // the variables a waiting cell reaches carry it to each copy
            for c in waiting.iter() {
                for u in self.instances_own(c, depth, generalized.as_deref_mut()).iter() {
                    self.leave(&Type::TVar(u.clone()), &judges)
                }
            }
            for t in [&pair.0, &pair.1] {
                self.leave(t, &judges)
            }
        }
        // a select still waiting waits for an instance's types
        let mut left_selects: SmallVec<[usize; 4]> = SmallVec::new();
        for id in 0..self.selects.len() {
            let of = self.selects[id].template.clone();
            let mut left_here = false;
            for w in self.selects[id].waiting.clone() {
                let waits = |ls: &[Left]| {
                    let same = |l: &Left| match l {
                        Left::Waiting(t, u) => {
                            Gc::ptr_eq(t, &of) && strictly_identical(u, &w)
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
                        || (!self.sealed && declared.has(c))
                        || (open_own(c, depth) && self.reaches_variable(c, &scheme_vars))
                }) {
                    left_here = true;
                }
                for c in cells.iter().filter(|c| {
                    open_own(c, depth) && self.reaches_variable(c, &scheme_vars)
                }) {
                    for u in
                        self.instances_own(c, depth, generalized.as_deref_mut()).iter()
                    {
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
            !u.is_rigid()
                && !u.is_frozen()
                && u.peek(|c| {
                    c.binding.is_none()
                        && c.rigid_gates == 0
                        && !crate::typ::tvar::earlier_task(c)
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
                        let was_generic = u.level().is_generic();
                        known_mut(u, |k| k.quantified = true);
                        u.generalize();
                        if !was_generic && let Some(out) = generalized.as_deref_mut() {
                            out.push(u.clone());
                        }
                    }
                }
            }
        }
        let collapsed = self.collapse_untouched(t, depth, mark);
        self.contract_passthrough(
            collapsed.as_ref().unwrap_or(t),
            &own,
            &newly,
            depth,
            mark,
        );
        if let Some(out) = generalized {
            for v in own.iter() {
                if newly.contains(&v.cell_addr()) && !v.is_bound() {
                    out.push(v.clone());
                }
            }
        }
        if self.attempts == 0 && (depth as usize) < self.with_uses.len() {
            let drained: SmallVec<[Vec<TVar>; 2]> =
                self.with_uses.drain(depth as usize..).collect();
            let mut seen: LPooled<AHashSet<usize>> = LPooled::take();
            for bucket in drained {
                for v in bucket {
                    if !seen.insert(v.cell_addr())
                        || !v.is_open()
                        || quantified(&v)
                        || v.level().is_generic()
                    {
                        continue;
                    }
                    let d = uses(&v)
                        .iter()
                        .map(|(u, _, _)| super::use_max_depth(u))
                        .max()
                        .unwrap_or(0);
                    self.record_deep_use(&v, d);
                }
            }
        }
        Ok(collapsed)
    }

    fn collect_pending_cells(&self, pending: &mut AHashSet<usize>) {
        let add_cells = |ty: &Type, pending: &mut AHashSet<usize>| {
            let mut cs: SmallVec<[TVar; 4]> = SmallVec::new();
            cells_of(ty, true, &mut cs);
            for v in cs {
                pending.insert(v.cell_addr());
            }
        };
        for v in self
            .judged
            .iter()
            .chain(self.singles.iter())
            .chain(self.pending_demanded.iter())
        {
            pending.insert(v.cell_addr());
        }
        for (ty, u, _) in self.pending_defaults.iter() {
            add_cells(ty, pending);
            u.each(&mut |ut| add_cells(ut, pending));
        }
        for c in self.compared.iter().chain(self.compared_kinds.iter()) {
            add_cells(&c.a, pending);
            add_cells(&c.b, pending);
        }
        for a in self.asked.iter() {
            add_cells(&a.0, pending);
        }
        for (a, b, _) in self.held.iter() {
            add_cells(a, pending);
            add_cells(b, pending);
        }
        for (op, out, raised, _) in self.strips.iter() {
            add_cells(op, pending);
            add_cells(out, pending);
            if let Some(r) = raised {
                add_cells(r, pending);
            }
        }
        for (ch, _) in self.chains.iter() {
            match ch {
                Chained::Read(u, ty) => {
                    u.each(&mut |ut| add_cells(ut, pending));
                    add_cells(ty, pending);
                }
                Chained::Relation(a, b) => {
                    add_cells(a, pending);
                    add_cells(b, pending);
                }
            }
        }
        for s in self.selects.iter() {
            for w in s.waiting.iter() {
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
        mark: usize,
    ) {
        if self.attempts > 0 || newly.len() < 2 {
            return;
        }
        let keeps = self.keeps;
        let can_mutate = |v: &TVar| {
            v.peek(|c| {
                !crate::typ::tvar::earlier_task(c)
                    && !match keeps {
                        Keeps::Nothing => false,
                        Keeps::Before(t) => c.task < t,
                        Keeps::All => true,
                    }
            })
        };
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
                || m.is_local_rigid()
            {
                return None;
            }
            let (a, b, from) = m.peek(|c| {
                if c.binding.is_some()
                    || c.rigid_gates > 0
                    || (c.facts.bits() & !(crate::typ::tvar::CellFact::Closed as u8)) != 0
                    || !c.above.declared().is_empty()
                    || c.above.upper().len() != 1
                    || crate::typ::tvar::earlier_task(c)
                    || match keeps {
                        Keeps::Nothing => false,
                        Keeps::Before(t) => c.task < t,
                        Keeps::All => true,
                    }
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
                || a.is_rigid()
                || b.is_rigid()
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
        self.collect_pending_cells(&mut pinned);
        let add_cells = |ty: &Type, pinned: &mut AHashSet<usize>| {
            let mut cs: SmallVec<[TVar; 4]> = SmallVec::new();
            cells_of(ty, true, &mut cs);
            for v in cs {
                pinned.insert(v.cell_addr());
            }
        };
        for id in 0..self.selects.len() {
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
        for (ty, v) in self.pending_replay.iter() {
            add_cells(ty, &mut pinned);
            pinned.insert(v.cell_addr());
        }
        for inst in self.instantiated.iter() {
            add_cells(&inst.copy, &mut pinned);
            for snap in inst.cells.iter() {
                pinned.insert(snap.cell.cell_addr());
            }
        }
        for (&k, vs) in self.shallow_flow.iter() {
            pinned.insert(k);
            for v in vs {
                pinned.insert(v.cell_addr());
            }
        }
        for (&k, (w, vs)) in self.shallow_to_deep.iter() {
            pinned.insert(k);
            pinned.insert(w.cell_addr());
            for v in vs {
                pinned.insert(v.cell_addr());
            }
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
        for v in self.cells[mark..].iter() {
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
            a.with_cell(|cell| cell.write().above.set(a_declared, new_upper));
            {
                let new_from = (aa != ba).then(|| a.clone());
                b.with_cell(|cell| {
                    let mut w = cell.write();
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
            m.with_cell(|cell| {
                let mut w = cell.write();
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
                m.with_cell(|cell| cell.write().set_binding(Some(Type::TVar(cur))));
            }
        }
    }

    fn collapse_untouched(&mut self, t: &Type, depth: u32, mark: usize) -> Option<Type> {
        let first = self
            .instantiated
            .iter()
            .rposition(|e| e.cell_mark < mark || e.at_depth <= depth)
            .map_or(0, |i| i + 1);
        if first >= self.instantiated.len() {
            return None;
        }
        let entries: SmallVec<[Instantiated; 4]> =
            self.instantiated.drain(first..).collect();
        let mut pending: LPooled<AHashSet<usize>> = LPooled::take();
        self.collect_pending_cells(&mut pending);
        let mut untouched_entries: SmallVec<[(usize, Instantiated); 4]> = SmallVec::new();
        for inst in entries {
            let Some(addr) = node_addr(&inst.copy) else { continue };
            let untouched = inst.cells.iter().all(|snap| {
                !pending.contains(&snap.cell.cell_addr())
                    && (snap.was_bound || snap.cell.level().is_generic())
                    && snap.unchanged()
            });
            if untouched {
                untouched_entries.push((addr, inst));
            }
        }
        if untouched_entries.is_empty() {
            return None;
        }
        let mut reachable: LPooled<AHashSet<usize>> = LPooled::take();
        {
            let mut work: LPooled<Vec<Type>> = LPooled::take();
            let mut seen_cells: LPooled<AHashSet<usize>> = LPooled::take();
            work.push(t.clone());
            while let Some(cur) = work.pop() {
                if let Some(addr) = node_addr(&cur)
                    && !reachable.insert(addr)
                {
                    continue;
                }
                match &cur {
                    Type::TVar(u) => {
                        if seen_cells.insert(u.cell_addr()) {
                            if let Some(b) = u.binding() {
                                work.push(b);
                            }
                            for l in u.cell_lower() {
                                work.push(l);
                            }
                            for d in u.cell_declared() {
                                work.push(d);
                            }
                            for ub in u.cell_upper() {
                                work.push(ub);
                            }
                            for f in feeders(u) {
                                work.push(Type::TVar(f));
                            }
                            for (us, _, _) in uses(u) {
                                us.each(&mut |ut| work.push(ut.clone()));
                            }
                        }
                    }
                    _ => cur.for_each_child(&mut |ch| work.push(ch.clone())),
                }
            }
        }
        let mut groups: LPooled<AHashMap<usize, SmallVec<[(usize, Instantiated); 2]>>> =
            LPooled::take();
        for (addr, inst) in untouched_entries {
            if !reachable.contains(&addr) {
                continue;
            }
            let g = groups.entry(inst.scheme_addr).or_default();
            if g.iter().all(|(a, _)| *a != addr) {
                g.push((addr, inst));
            }
        }
        let mut defer: SmallVec<[Instantiated; 4]> = SmallVec::new();
        let can_defer = depth > 0 && self.attempts == 0;
        let mut multi: LPooled<AHashMap<usize, SmallVec<[(usize, Instantiated); 2]>>> =
            LPooled::take();
        for (scheme_addr, mut g) in groups.drain() {
            if g.len() >= 2 {
                multi.insert(scheme_addr, g);
            } else if can_defer && let Some((_, mut inst)) = g.pop() {
                inst.at_depth = depth;
                inst.cell_mark = mark;
                defer.push(inst);
            }
        }
        if multi.is_empty() {
            self.instantiated.extend(defer);
            return None;
        }
        // Only collapse a duplicate untouched copy into its group's kept copy
        // if none of its copied cells is reachable outside its own copy node.
        let mut candidates: LPooled<AHashMap<usize, (Type, SmallVec<[TVar; 4]>)>> =
            LPooled::take();
        let mut cell_owner: LPooled<AHashMap<usize, usize>> = LPooled::take();
        for g in multi.values() {
            for (addr, inst) in g.iter() {
                let mut cells: SmallVec<[TVar; 4]> = SmallVec::new();
                for snap in inst.cells.iter() {
                    cell_owner.insert(snap.cell.cell_addr(), *addr);
                    cells.push(snap.cell.clone());
                }
                candidates.insert(*addr, (inst.copy.clone(), cells));
            }
        }
        let mut leaked: LPooled<AHashSet<usize>> = LPooled::take();
        let mut work: LPooled<Vec<Type>> = LPooled::take();
        let mut seen_nodes: LPooled<AHashSet<usize>> = LPooled::take();
        let mut seen_cells: LPooled<AHashSet<usize>> = LPooled::take();
        let push_cell_edges = |v: &TVar, work: &mut Vec<Type>| {
            if let Some(b) = v.binding() {
                work.push(b);
            }
            for l in v.cell_lower() {
                work.push(l);
            }
            for d in v.cell_declared() {
                work.push(d);
            }
            for u in v.cell_upper() {
                work.push(u);
            }
            for f in feeders(v) {
                work.push(Type::TVar(f));
            }
            for (u, _, _) in uses(v) {
                u.each(&mut |ut| work.push(ut.clone()));
            }
        };
        work.push(t.clone());
        for v in self.cells[mark..].iter() {
            if !cell_owner.contains_key(&v.cell_addr())
                && seen_cells.insert(v.cell_addr())
            {
                push_cell_edges(v, &mut work);
            }
        }
        while let Some(cur) = work.pop() {
            if let Some(addr) = node_addr(&cur)
                && candidates.contains_key(&addr)
            {
                continue;
            }
            match &cur {
                Type::TVar(u) => {
                    let ua = u.cell_addr();
                    if let Some(&owner) = cell_owner.get(&ua)
                        && let Some((copy, cells)) = candidates.remove(&owner)
                    {
                        leaked.insert(owner);
                        work.push(copy);
                        for c in cells {
                            if seen_cells.insert(c.cell_addr()) {
                                push_cell_edges(&c, &mut work);
                            }
                        }
                    }
                    if seen_cells.insert(ua) {
                        push_cell_edges(u, &mut work);
                    }
                }
                _ => {
                    if node_addr(&cur).is_none_or(|a| seen_nodes.insert(a)) {
                        cur.for_each_child(&mut |ch| work.push(ch.clone()));
                    }
                }
            }
        }
        let mut collapse: LPooled<AHashMap<usize, Type>> = LPooled::take();
        let mut abandoned: LPooled<AHashSet<usize>> = LPooled::take();
        for (_, g) in multi.drain() {
            let keep_idx =
                g.iter().position(|(addr, _)| leaked.contains(addr)).unwrap_or(0);
            let keep_copy = g[keep_idx].1.copy.clone();
            for (i, (addr, mut inst)) in g.into_iter().enumerate() {
                if i == keep_idx || leaked.contains(&addr) {
                    if i == keep_idx && can_defer {
                        inst.at_depth = depth;
                        inst.cell_mark = mark;
                        defer.push(inst);
                    }
                    continue;
                }
                for snap in inst.cells {
                    abandoned.insert(snap.cell.cell_addr());
                }
                collapse.insert(addr, keep_copy.clone());
            }
        }
        self.instantiated.extend(defer);
        if collapse.is_empty() {
            return None;
        }
        let mut memo: LPooled<AHashMap<usize, Option<Type>>> = LPooled::take();
        let mut target_cells: LPooled<Vec<TVar>> = LPooled::take();
        let mut seen: LPooled<AHashSet<usize>> = LPooled::take();
        let keeps = self.keeps;
        let can_rewrite = |v: &TVar| {
            !v.is_frozen()
                && (v.level().is_generic() || v.level().depth() > depth)
                && !abandoned.contains(&v.cell_addr())
                && v.peek(|c| {
                    !crate::typ::tvar::earlier_task(c)
                        && !match keeps {
                            Keeps::Nothing => false,
                            Keeps::Before(t) => c.task < t,
                            Keeps::All => true,
                        }
                })
        };
        let mut consider = |v: &TVar| {
            if can_rewrite(v) && seen.insert(v.cell_addr()) {
                target_cells.push(v.clone());
            }
        };
        for v in self.cells[mark..].iter() {
            consider(v);
        }
        let mut in_t: SmallVec<[TVar; 4]> = SmallVec::new();
        cells_of(t, true, &mut in_t);
        for v in in_t.iter() {
            consider(v);
        }
        for v in target_cells.drain(..) {
            let binding = v.binding();
            let new_binding =
                binding.as_ref().and_then(|b| rewrite_collapsed(b, &collapse, &mut memo));
            let lower = v.cell_lower();
            let mut new_lower: Option<SmallVec<[Type; 1]>> = None;
            for (i, l) in lower.iter().enumerate() {
                if let Some(nl) = rewrite_collapsed(l, &collapse, &mut memo) {
                    let vec = new_lower.get_or_insert_with(|| lower.clone());
                    vec[i] = nl;
                }
            }
            let declared = v.cell_declared();
            let upper = v.cell_upper();
            let mut new_decl: Option<SmallVec<[Type; 1]>> = None;
            for (i, d) in declared.iter().enumerate() {
                if let Some(nd) = rewrite_collapsed(d, &collapse, &mut memo) {
                    let vec = new_decl.get_or_insert_with(|| declared.clone());
                    vec[i] = nd;
                }
            }
            let mut new_upper: Option<SmallVec<[Type; 1]>> = None;
            for (i, u) in upper.iter().enumerate() {
                if let Some(nu) = rewrite_collapsed(u, &collapse, &mut memo) {
                    let vec = new_upper.get_or_insert_with(|| upper.clone());
                    vec[i] = nu;
                }
            }
            if new_binding.is_some()
                || new_lower.is_some()
                || new_decl.is_some()
                || new_upper.is_some()
            {
                v.with_cell(|cell| {
                    let mut w = cell.write();
                    if let Some(nb) = new_binding {
                        w.set_binding(Some(nb));
                    }
                    if let Some(nl) = new_lower {
                        w.lower = nl;
                    }
                    if new_decl.is_some() || new_upper.is_some() {
                        w.above.set(
                            new_decl.unwrap_or(declared),
                            new_upper.unwrap_or(upper),
                        );
                    }
                });
            }
        }
        rewrite_collapsed(t, &collapse, &mut memo)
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

    /// Re-normalize `Use` entries on cells that were lowered to `<= depth`
    /// after the `Use` was attached, so covariant rigid declared variables
    /// extrude to sinks at the cell's new level while contravariant/invariant
    /// escapes are refused.
    fn normalize_claimed_uses(
        &mut self,
        env: &Env,
        declared: &Cells,
        depth: u32,
    ) -> Result<()> {
        let mut targets: SmallVec<[TVar; 4]> = SmallVec::new();
        if let Some(buckets) = self.with_uses.get(depth as usize..) {
            let mut seen: LPooled<AHashSet<usize>> = LPooled::take();
            for bucket in buckets {
                for v in bucket {
                    if seen.insert(v.cell_addr())
                        && fixes(v, 0)
                        && v.level().depth() <= depth
                    {
                        let mut used_cells: SmallVec<[TVar; 4]> = SmallVec::new();
                        for (u, _, _) in uses(v).iter() {
                            u.each(&mut |t| cells_of(t, true, &mut used_cells));
                        }
                        if used_cells.iter().any(|u| declared.has(u)) {
                            targets.push(v.clone());
                        }
                    }
                }
            }
        }
        for v in targets {
            let current = uses(&v);
            let mut normalized: SmallVec<[(Use, bool, Option<Made>); 1]> =
                SmallVec::with_capacity(current.len());
            for (u, met, made) in current {
                let nu = self.normalize_use_for_cell(env, &v, u)?;
                normalized.push((nu, met, made));
            }
            v.with_cell(|cell| {
                if let Some(k) = cell.write().solving.as_mut() {
                    k.uses = normalized;
                }
            });
        }
        Ok(())
    }

    /// Whether an unfixed cell `v` deeper than `depth` with a single composite
    /// lower bound is an inert wrapper (no outer feeders/sources, no unmet uses,
    /// no predicates or open upper bounds, and not referenced by any pending
    /// constraint or other cell).
    fn is_inert_wrapper(&self, env: &Env, v: &TVar, depth: u32, mark: usize) -> bool {
        if v.level().depth() <= depth {
            return false;
        }
        let lowers = v.cell_lower();
        if lowers.len() != 1
            || open(&shallow(&lowers[0])).is_some()
            || matches!(shallow(&lowers[0]), Type::Set(_))
        {
            return false;
        }
        if feeders(v)
            .into_iter()
            .chain(known(v, |k| k.from.clone()))
            .any(|u| u.is_open() && u.level().depth() <= depth)
        {
            return false;
        }
        if !uses(v).iter().all(|(_, met, _)| *met) {
            return false;
        }
        if v.cell_above().iter().any(|u| {
            matches!(u, Type::Bound(_))
                || u.is_trait_ref(env)
                || open(&shallow(u)).is_some()
        }) {
            return false;
        }
        let mentions_v = |t: &Type| {
            let mut cs: SmallVec<[TVar; 4]> = SmallVec::new();
            cells_of(t, true, &mut cs);
            cs.iter().any(|u| u.same_cell(v))
        };
        if self.strips.iter().any(|(op, out, r, _)| {
            mentions_v(op) || mentions_v(out) || r.as_ref().is_some_and(&mentions_v)
        }) || self.chains.iter().any(|(c, _)| match c {
            Chained::Read(u, t) => {
                let mut hit = mentions_v(t);
                u.each(&mut |x| hit |= mentions_v(x));
                hit
            }
            Chained::Relation(a, b) => mentions_v(a) || mentions_v(b),
        }) || self.selects.iter().enumerate().any(|(id, s)| {
            (!s.waiting.is_empty() || !self.select_ins(id).is_empty())
                && (s.waiting.iter().any(&mentions_v)
                    || self.select_cells(id).iter().any(|c| c.same_cell(v)))
        }) || self.held.iter().any(|(a, b, _)| mentions_v(a) || mentions_v(b))
            || self.compared.iter().any(|c| mentions_v(&c.a) || mentions_v(&c.b))
            || self.compared_kinds.iter().any(|c| mentions_v(&c.a) || mentions_v(&c.b))
            || self.judged.iter().any(|c| c.same_cell(v))
            || self.asked.iter().any(|a| mentions_v(&a.0))
            || self.pending_defaults.iter().any(|(t, u, _)| {
                let mut hit = mentions_v(t);
                u.each(&mut |x| hit |= mentions_v(x));
                hit
            })
        {
            return false;
        }
        !self.cells[mark..].iter().any(|w| {
            !w.same_cell(v)
                && (w.cell_lower().iter().any(&mentions_v)
                    || w.cell_above().iter().any(&mentions_v))
        })
    }

    /// A cell of the definition closing at `depth` that an open cell outside
    /// it flows into is decided outside, where the variables the definition
    /// `declared` stand for nothing: none of them may flow into it too.
    fn outlived(
        &self,
        env: &Env,
        declared: &Cells,
        depth: u32,
        mark: usize,
    ) -> Result<()> {
        if declared.is_empty() {
            return Ok(());
        }
        let variable = |u: &TVar| declared.has(u);
        for v in self.cells[mark..].iter().filter(|v| fixes(v, 0)) {
            if v.level().depth() <= depth {
                let mut upper = SmallVec::new();
                v.cell_above().iter().for_each(|u| cells_of(u, true, &mut upper));
                if let Some(var) = upper.iter().find(|u| variable(u)) {
                    if let Some(sink) = known(var, |k| k.sinks.first().cloned()) {
                        return Err(anyhow::Error::new(SealedSink {
                            var: var.clone(),
                            receiver: sink,
                        }));
                    }
                    let name = var.declared_name().unwrap_or_else(|| var.name.clone());
                    bail!(
                        "a declared type variable meets a value from outside the \
                         definition that declares it ('{})",
                        ShortName(&name)
                    )
                }
                let mut lower = SmallVec::new();
                v.cell_lower().iter().for_each(|l| cells_of(l, true, &mut lower));
                let mut used_cells = SmallVec::new();
                for (u, _, _) in uses(v).iter() {
                    u.each(&mut |t| cells_of(t, true, &mut used_cells));
                }
                if let Some(var) =
                    lower.iter().chain(used_cells.iter()).find(|u| variable(u))
                {
                    let mut outside: SmallVec<[usize; 2]> =
                        SmallVec::from_iter([v.cell_addr()]);
                    for u in lower
                        .iter()
                        .chain(feeders(v).iter())
                        .chain(known(v, |k| k.from.clone()).iter())
                    {
                        if u.is_open()
                            && u.level().depth() <= depth
                            && !outside.contains(&u.cell_addr())
                        {
                            outside.push(u.cell_addr());
                        }
                    }
                    let name = var.declared_name().unwrap_or_else(|| var.name.clone());
                    let annotate = match crate::typ::tvar::binding_holding(env, &outside)
                    {
                        Some(b) => format_compact!(
                            "declare `{}`'s type where it is bound ({})",
                            b.name,
                            crate::typ::tvar::BoundAt(b, None)
                        ),
                        None => {
                            format_compact!("declare the type of the value it meets")
                        }
                    };
                    bail!(
                        "the declared type variable '{} meets a value from outside the \
                         definition that declares it, whose type the code around \
                         decides: {annotate}",
                        ShortName(&name)
                    )
                }
            }
            let mut lower = SmallVec::new();
            v.cell_lower().iter().for_each(|l| cells_of(l, true, &mut lower));
            let Some(var) = lower.iter().find(|u| variable(u)) else { continue };
            let mut outside: SmallVec<[usize; 2]> = lower
                .iter()
                .filter(|u| u.is_open() && u.level().depth() <= depth)
                .map(|u| u.cell_addr())
                .collect();
            for u in feeders(v).into_iter().chain(known(v, |k| k.from.clone())) {
                if u.is_open()
                    && u.level().depth() <= depth
                    && !outside.contains(&u.cell_addr())
                {
                    outside.push(u.cell_addr());
                }
            }
            if outside.is_empty() || self.is_inert_wrapper(env, v, depth, mark) {
                continue;
            }
            let name = var.declared_name().unwrap_or_else(|| var.name.clone());
            let annotate = match crate::typ::tvar::binding_holding(env, &outside) {
                Some(b) => format_compact!(
                    "declare `{}`'s type where it is bound ({})",
                    b.name,
                    crate::typ::tvar::BoundAt(b, None)
                ),
                None => format_compact!("declare the type of the value it meets"),
            };
            bail!(
                "the declared type variable '{} meets a value from outside the \
                 definition that declares it, whose type the code around decides: \
                 {annotate}",
                ShortName(&name)
            )
        }
        Ok(())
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
                if !open_own(&v, depth) {
                    continue;
                }
                let lower = v.cell_lower();
                let feeding = |l: &Type| match &shallow(l) {
                    Type::TVar(w) if scheme.has(w) => Some(w.clone()),
                    _ => None,
                };
                let vars: SmallVec<[TVar; 2]> =
                    lower.iter().filter_map(feeding).collect();
                if vars.is_empty() {
                    continue;
                }
                known_mut(&v, |k| k.quantified = true);
                v.generalize();
                if let Some(newly) = &mut newly {
                    newly.insert(v.cell_addr());
                } else if let Some(active) = &mut self.closing {
                    active.insert(v.cell_addr());
                    self.closing_touched = true;
                }
                scheme.insert(&v);
                for w in vars.iter() {
                    self.write(w, Kept::Upper(Type::TVar(v.clone())));
                }
                self.reach_above(&Type::TVar(v), depth, None, kept);
                found = true
            }
        }
    }

    /// Make the closing definition's cell `v` each instance's, with what
    /// stands between it and the scheme's variables it reaches, so a copy
    /// reads no cell of the definition; the cells it reaches.
    fn instances_own(
        &self,
        v: &TVar,
        depth: u32,
        mut generalized: Option<&mut Vec<TVar>>,
    ) -> Cells {
        let was_generic = v.level().is_generic();
        v.generalize();
        if !was_generic && let Some(out) = generalized.as_deref_mut() {
            out.push(v.clone());
        }
        let mut reached = Cells::new();
        self.reach(&Type::TVar(v.clone()), &mut reached);
        for u in reached.iter().filter(|u| open_own(u, depth)) {
            u.generalize();
            if let Some(out) = generalized.as_deref_mut() {
                out.push(u.clone());
            }
        }
        reached
    }

    /// Leave a check to the instances of the scheme whose variables `t`
    /// holds: each of those variables keeps what `left` gives for it.
    pub(super) fn leave(&self, t: &Type, left: impl Fn(&[Left]) -> Option<Left>) {
        let mut cells = SmallVec::new();
        cells_of(t, true, &mut cells);
        for v in cells.iter().filter(|v| {
            (v.is_rigid() || v.level().is_generic())
                && !v.earlier_task()
                && !v.is_frozen()
        }) {
            // `left` reads cells, `v` among them, so not under its lock
            let ls = known(v, |k| k.left.clone());
            if let Some(l) = left(&ls) {
                known_mut(v, |k| k.left.push(l))
            }
        }
    }
}
