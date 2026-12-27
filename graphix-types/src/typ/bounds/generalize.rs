use super::{
    Asked, Cells, Comparison, HeldBack, Kept, Left, Polarity, ScopeMark, Solving, Use,
    cells_of,
    copy::holds_unowned,
    debug, deep, feeders,
    fix::{finite_all, incomparable, kinds_apart, not_one, one_type, tarjan_scc},
    is_predicate, known, known_mut, later, map_cells, open, open_own, placed, quantified,
    reads_type,
    relate::join,
    scheme, shallow, singleton, union_of, use_outs, uses,
};
use crate::{
    TypSlice,
    env::Env,
    expr::Told,
    stack::ensure_sufficient,
    typ::{
        Bound, DefaultType, Mutability, PinnedKeySet, PinnedNodeMap, PinnedNodeSet,
        RigidGroupId, RigidId, RigidRef, TVar, Type,
        setops::strictly_identical,
        tvar::{Level, ShortName},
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

// CR claude for claude: [bug/high] t-bounds-fix-02 is still open where the parameter is
// an alias. For `|x: Option<'a>, y: 'a|` or `|p: Page<'a>, xs: Array<'a>|` a read that
// is annotated `[i64, null]` is made at the type of the argument beside it, so
// `or2(json::read("[1, null]")$, [1])` fails at run time with InvalidCast after passing
// the check. Written out, `['a, null]`, it reads `[1, null]`. Every parameter of a
// `Type::Ref` is taken as read both ways here. Use the alias's real variance
// (`variance::meets`). probe:
// design/review-2026-12-26/repro/rev1227-19-read-at-sibling-type-through-alias.gx
// (rev1227-19)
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
        let mut gen_here: LPooled<AHashSet<usize>> = newly.iter().copied().collect();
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
            let reached = self.instances_own(v, depth, &mut gen_here);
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
                    {
                        if let Type::Rigid(r) = &dt {
                            super::fix::check_toml_write_rigid(
                                env,
                                self.sealed,
                                &v.name,
                                &dt,
                                r,
                            )
                            .map_err(|e| self.placed_at(v, e))?;
                        } else if let Some(why) = dt.toml_write_refusal(env) {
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
        fn has_free_scheme(t: &Type) -> bool {
            fn go(t: &Type, seen: &mut PinnedNodeSet) -> bool {
                if !t.has_scheme() {
                    return false;
                }
                ensure_sufficient(|| match t {
                    Type::Scheme(_) => true,
                    Type::Fn(_) => false,
                    Type::TVar(v) => match v.binding() {
                        Some(b) if seen.insert_id(v.cell_addr()) => go(&b, seen),
                        _ => false,
                    },
                    other => {
                        if !seen.visit_part(other) {
                            return false;
                        }
                        let mut found = false;
                        other.for_each_child(&mut |c| {
                            if !found && go(c, seen) {
                                found = true;
                            }
                        });
                        found
                    }
                })
            }
            t.has_scheme() && go(t, &mut PinnedNodeSet::new())
        }
        let inner_generic = |t: &Type, gen_here: &AHashSet<usize>| {
            if has_free_scheme(t) {
                return true;
            }
            let mut cs: SmallVec<[TVar; 4]> = SmallVec::new();
            cells_of(t, true, &mut cs);
            cs.iter().any(|c| {
                c.level() == Level::Generic && !gen_here.contains(&c.cell_addr())
            })
        };
        let judged_tail = self.judged.split_off(mark.judged.min(self.judged.len()));
        let mut left_judged: LPooled<Vec<TVar>> = LPooled::take();
        for v in judged_tail {
            if v.binding().is_some_and(|t| inner_generic(&t, &gen_here)) {
                continue;
            }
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
            self.generalize_left_cells(&t, depth, &mut gen_here);
            for p in predicates.iter() {
                self.generalize_left_cells(p, depth, &mut gen_here);
            }
            let asked = Arc::new(Asked(t, predicates, v.name.clone()));
            self.leave(&asked.0, |ls| {
                let same =
                    |l: &Left| matches!(l, Left::Asked(a) if Arc::ptr_eq(a, &asked));
                (!ls.iter().any(same)).then(|| Left::Asked(asked.clone()))
            })
        }
        let held_start = mark.held.min(self.held.len());
        for i in held_start..self.held.len() {
            if self.held[i].2 {
                continue;
            }
            let (a, b) = (self.held[i].0.clone(), self.held[i].1.clone());
            if inner_generic(&a, &gen_here) || inner_generic(&b, &gen_here) {
                continue;
            }
            let mentions = |t: &Type| {
                let mut cs = SmallVec::new();
                cells_of(t, true, &mut cs);
                cs.iter().any(|c| quantified(c) || scheme_vars.has(c)) || own_declared(t)
            };
            if mentions(&a) || mentions(&b) {
                self.held[i].2 = true;
                self.generalize_left_cells(&a, depth, &mut gen_here);
                self.generalize_left_cells(&b, depth, &mut gen_here);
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
                self.leave(&pair.0, &leave_held);
                self.leave(&pair.1, &leave_held);
            }
        }
        // a comparison whose operands a variable of the scheme decides is
        // each instance's to judge: an operand that holds a cell each
        // instance copies, or a cell of the definition that waits on one
        let compared = self.compared.split_off(mark.compared.min(self.compared.len()));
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
            if inner_generic(&c.a, &gen_here) || inner_generic(&c.b, &gen_here) {
                continue;
            }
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
            if strictly_identical(&da, &db) {
                continue;
            }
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
                let same = |l: &Left| match l {
                    Left::Compared(p) => {
                        Arc::ptr_eq(p, &pair)
                            || (p.2 == pair.2
                                && strictly_identical(&p.0, &pair.0)
                                && strictly_identical(&p.1, &pair.1))
                    }
                    _ => false,
                };
                (!ls.iter().any(same)).then(|| Left::Compared(pair.clone()))
            };
            // the variables a waiting cell reaches carry it to each copy
            for c in waiting.iter() {
                for u in self.instances_own(c, depth, &mut gen_here).iter() {
                    self.leave(&Type::TVar(u.clone()), &judges)
                }
            }
            self.generalize_left_cells(&pair.0, depth, &mut gen_here);
            self.generalize_left_cells(&pair.1, depth, &mut gen_here);
            for t in [&pair.0, &pair.1] {
                self.leave(t, &judges)
            }
        }
        // a select still waiting waits for an instance's types
        let mut left_selects: SmallVec<[usize; 4]> = SmallVec::new();
        for &id in select_ids.iter() {
            let of = self.selects[id].template.clone();
            let waiting = self.selects[id].waiting.clone();
            if waiting.iter().any(|w| inner_generic(w, &gen_here))
                || self.select_cells(id).iter().any(|c| {
                    c.level() == Level::Generic && !gen_here.contains(&c.cell_addr())
                })
            {
                continue;
            }
            let mut left_here = false;
            for w in waiting {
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
                    for u in self.instances_own(c, depth, &mut gen_here).iter() {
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
                        gen_here.insert(u.cell_addr());
                    }
                }
            }
            let of = self.selects[id].template.clone();
            of.for_each_type_and_var(
                &mut gen_here,
                &mut |gh, ty| self.generalize_left_cells(ty, depth, gh),
                &mut |gh, c| {
                    self.generalize_left_cells(&Type::TVar(c.clone()), depth, gh)
                },
            );
            for w in self.selects[id].waiting.clone() {
                self.generalize_left_cells(&w, depth, &mut gen_here);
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

    // CR claude for claude: [perf/high] x-perf-compile-01 is fixed for the two bodies
    // it named, `x + x` and `x == x`, and in nearly every other the check still doubles
    // for each untyped helper that calls the one below it twice. `x == y` takes 0.27 s
    // at 11 layers, 2.6 s at 13 and about a minute at 15. `x == 1`, `s.a`, a select on
    // a literal, `max(x, y)`, `array::map` and `array::sort` grow the same way, all as
    // on b30e3195f. The cells of a called function's declared variables and those with
    // a waiting check are pinned (`hard_pinned`), so each call keeps its copy. Two
    // calls with the same argument cells and equal waiting checks could share one copy.
    // probe: design/review-2026-12-26/repro/rev1227-25-layered-helpers-double.py
    // (rev1227-25)
    /// Contract internal scheme cells newly quantified by this closing scheme:
    /// collapse mutually-bounded SCCs into one cell, bypass single-in/single-out
    /// relays (moving declared bounds onto the lower end), and bind dead-end or
    /// covariant-only single-lower cells to their lower bound, deduplicating
    /// compound bounds so chained inferred helpers stay O(1).
    fn contract_passthrough(
        &self,
        t: &Type,
        own: &[TVar],
        newly: &AHashSet<usize>,
        depth: u32,
        mark: ScopeMark,
    ) {
        if self.attempts > 0 || newly.is_empty() {
            return;
        }
        let mut own_cells: LPooled<Vec<TVar>> = LPooled::take();
        let mut addr_to_idx: LPooled<AHashMap<usize, usize>> = LPooled::take();
        for v in own.iter() {
            let va = v.cell_addr();
            if newly.contains(&va)
                && v.is_owned()
                && !v.is_bound()
                && !addr_to_idx.contains_key(&va)
            {
                addr_to_idx.insert(va, own_cells.len());
                own_cells.push(v.clone());
            }
        }
        if own_cells.is_empty() {
            return;
        }
        let add_cells = |ty: &Type, dst: &mut AHashSet<usize>| {
            let mut cs: SmallVec<[TVar; 4]> = SmallVec::new();
            cells_of(ty, true, &mut cs);
            for v in cs {
                dst.insert(v.cell_addr());
            }
        };
        let pin_left = |l: &Left, dst: &mut AHashSet<usize>| {
            let mut cs: SmallVec<[TVar; 4]> = SmallVec::new();
            l.cells(&mut cs);
            for v in cs {
                dst.insert(v.cell_addr());
            }
            if let Left::Asked(a) = l {
                for p in a.1.iter() {
                    add_cells(p, dst);
                }
            }
        };
        let mut hard_pinned: LPooled<AHashSet<usize>> = LPooled::take();
        // CR claude for claude: [bug/low] A dead arm over an untyped parameter is
        // refused or not by how the helper beside it is written. In `|x| { let a =
        // select x { null as _ => 0, v => 1 }; let d = dbl(x); a }` the null arm is
        // refused when `dbl` is `|x| x + x` and accepted when it is `'a: Number +
        // Singleton |x: 'a| -> 'a x + x`, the same function. b30e3195f accepts both.
        // Refusing follows the rule for dead arms in design/tvar_constraints.md, so the
        // declared one should be refused as well. probe:
        // design/review-2026-12-26/repro/rev1227-27-dead-arm-by-contraction.gx
        // (rev1227-27)
        self.collect_pending_cells(mark, &mut hard_pinned);
        for &id in self.selects_since(mark).iter() {
            for v in self.select_ins(id) {
                hard_pinned.insert(v.cell_addr());
            }
            for v in self.select_cells(id) {
                hard_pinned.insert(v.cell_addr());
            }
        }
        for (a, b) in self.after.iter().chain(self.cycles.iter()) {
            hard_pinned.insert(a.cell_addr());
            hard_pinned.insert(b.cell_addr());
        }
        for (&(k, _, _), (v1, _, v2)) in self.twins.iter() {
            hard_pinned.insert(k);
            hard_pinned.insert(v1.cell_addr());
            hard_pinned.insert(v2.cell_addr());
        }
        if let Some(closing) = &self.closing {
            hard_pinned.extend(closing.iter().copied());
        }
        if let Type::Fn(ft) = t
            && !ft.explicit_throws
            && let Type::TVar(tv) = &ft.throws
            && tv.name.starts_with('_')
            && !tv.is_bound()
        {
            hard_pinned.insert(tv.cell_addr());
        }
        let pin_uses = |v: &TVar, dst: &mut AHashSet<usize>| {
            for (u, _, _) in uses(v).iter() {
                u.each(&mut |ut| add_cells(ut, dst));
                if let Use::Routed(_, of) = u {
                    of.for_each_type_and_var(
                        dst,
                        &mut |dst, ut| add_cells(ut, dst),
                        &mut |dst, c| {
                            dst.insert(c.cell_addr());
                        },
                    );
                }
            }
        };
        for v in own_cells.iter() {
            let va = v.cell_addr();
            let pin_self = !v.name.starts_with('_')
                || reads_type(v)
                || v.peek(|c| {
                    (c.facts.bits() & !(crate::typ::tvar::CellFact::Closed as u8)) != 0
                        || c.solving.as_ref().is_some_and(|k| {
                            !k.uses.is_empty()
                                || !k.left.is_empty()
                                || !k.sinks.is_empty()
                                || k.demanded
                                || k.made
                        })
                });
            if pin_self {
                hard_pinned.insert(va);
            }
            for d in v.cell_declared().iter() {
                add_cells(d, &mut hard_pinned);
            }
            pin_uses(v, &mut hard_pinned);
            for l in known(v, |k| k.left.clone()).iter() {
                pin_left(l, &mut hard_pinned);
            }
            for s in known(v, |k| k.sinks.clone()).iter() {
                hard_pinned.insert(s.cell_addr());
            }
        }
        // Any non-scheme open cell created in this scope that has demands, uses,
        // lefts, or was claimed to `<= depth` pins the cells it mentions; a pure
        // dead-end observer cell (only `lower`, no upper/uses/lefts, deeper than
        // `depth`) safely follows contractions.
        for v in self.cells[mark.cells.min(self.cells.len())..].iter() {
            let va = v.cell_addr();
            if addr_to_idx.contains_key(&va) || v.is_bound() {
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
                add_cells(l, &mut hard_pinned);
            }
            for u_ty in v.cell_above().iter() {
                add_cells(u_ty, &mut hard_pinned);
            }
            pin_uses(v, &mut hard_pinned);
            for l in known(v, |k| k.left.clone()).iter() {
                pin_left(l, &mut hard_pinned);
            }
            for f in feeders(v).iter() {
                hard_pinned.insert(f.cell_addr());
            }
        }

        fn walk_polarity(
            t: &Type,
            pol: Polarity,
            sig: &mut Option<&mut AHashSet<usize>>,
            non_pos: &mut AHashSet<usize>,
            seen: &mut PinnedKeySet<Polarity>,
        ) {
            let cur = shallow(t);
            ensure_sufficient(|| match &cur {
                Type::TVar(v) => {
                    let a = v.cell_addr();
                    if let Some(s) = sig.as_deref_mut() {
                        s.insert(a);
                    }
                    if pol != Polarity::Pos {
                        non_pos.insert(a);
                    }
                }
                Type::Fn(ft) => {
                    if !seen.visit_part(&cur, pol) {
                        return;
                    }
                    let neg = pol.flip();
                    for a in ft.args.iter() {
                        walk_polarity(&a.typ, neg, sig, non_pos, seen);
                        if let Some(d) = a.kind.own_default() {
                            walk_polarity(d, Polarity::Inv, sig, non_pos, seen);
                        }
                    }
                    if let Some(va) = &ft.vargs {
                        walk_polarity(va, neg, sig, non_pos, seen);
                    }
                    walk_polarity(&ft.rtype, pol, sig, non_pos, seen);
                    walk_polarity(&ft.throws, pol, sig, non_pos, seen);
                }
                Type::ByRef(Mutability::Mut, inner) => {
                    if !seen.visit_part(&cur, Polarity::Inv) {
                        return;
                    }
                    walk_polarity(inner, Polarity::Inv, sig, non_pos, seen);
                }
                Type::Abstract { params, .. } => {
                    if !seen.visit_part(&cur, Polarity::Inv) {
                        return;
                    }
                    for p in params.iter() {
                        walk_polarity(p, Polarity::Inv, sig, non_pos, seen);
                    }
                }
                Type::Ref(tr) => {
                    if !seen.visit_part(&cur, Polarity::Inv) {
                        return;
                    }
                    for p in tr.params.iter() {
                        walk_polarity(p, Polarity::Inv, sig, non_pos, seen);
                    }
                }
                Type::App(c, x) => {
                    if !seen.visit_part(&cur, Polarity::Inv) {
                        return;
                    }
                    walk_polarity(c, Polarity::Inv, sig, non_pos, seen);
                    walk_polarity(x, Polarity::Inv, sig, non_pos, seen);
                }
                Type::Settled(s) => {
                    if !seen.visit_node(&cur, Polarity::Inv) {
                        return;
                    }
                    walk_polarity(&s.typ, Polarity::Inv, sig, non_pos, seen);
                    for a in s.above.iter() {
                        walk_polarity(a, Polarity::Inv, sig, non_pos, seen);
                    }
                }
                other => {
                    if !seen.visit_part(other, pol) {
                        return;
                    }
                    other.for_each_child(&mut |c| {
                        walk_polarity(c, pol, sig, non_pos, seen)
                    });
                }
            })
        }

        let mut sig_cells: LPooled<AHashSet<usize>> = LPooled::take();
        let mut non_pos_cells: LPooled<AHashSet<usize>> = LPooled::take();
        {
            let mut seen = PinnedKeySet::new();
            let mut sig_opt = Some(&mut *sig_cells);
            walk_polarity(t, Polarity::Pos, &mut sig_opt, &mut non_pos_cells, &mut seen);
        }
        {
            let mut seen_sig = PinnedNodeSet::new();
            let mut work: LPooled<Vec<usize>> = LPooled::take();
            work.extend(sig_cells.iter().copied());
            while let Some(va) = work.pop() {
                let Some(&idx) = addr_to_idx.get(&va) else { continue };
                for l in own_cells[idx].cell_lower().iter() {
                    if !matches!(l, Type::TVar(u) if !u.is_bound())
                        && seen_sig.visit_node(l)
                    {
                        let mut cs: SmallVec<[TVar; 4]> = SmallVec::new();
                        cells_of(l, true, &mut cs);
                        for c in cs {
                            let ca = c.cell_addr();
                            if sig_cells.insert(ca) {
                                work.push(ca);
                            }
                        }
                    }
                }
            }
        }
        {
            let mut seen = PinnedKeySet::new();
            let mut no_sig: Option<&mut AHashSet<usize>> = None;
            for v in own_cells.iter() {
                for u_ty in v.cell_upper().iter() {
                    if !matches!(u_ty, Type::TVar(u) if !u.is_bound()) {
                        walk_polarity(
                            u_ty,
                            Polarity::Inv,
                            &mut no_sig,
                            &mut non_pos_cells,
                            &mut seen,
                        );
                    }
                }
            }
            loop {
                let before = non_pos_cells.len();
                for v in own_cells.iter() {
                    let pol = match non_pos_cells.contains(&v.cell_addr()) {
                        true => Polarity::Inv,
                        false => Polarity::Pos,
                    };
                    for l in v.cell_lower().iter() {
                        if !matches!(l, Type::TVar(u) if !u.is_bound()) {
                            walk_polarity(
                                l,
                                pol,
                                &mut no_sig,
                                &mut non_pos_cells,
                                &mut seen,
                            );
                        }
                    }
                }
                if non_pos_cells.len() == before {
                    break;
                }
            }
        }

        // CR claude for claude: [perf/medium] A function that hands one untyped
        // parameter to n helper calls now checks in the cube of n. `let g = |x| x; let
        // f = |x| [g(x), g(x), ..]` takes 0.15 s at 200 calls, 1.1 s at 400 and 8.5 s
        // at 800; b30e3195f takes 0.08 s at 800. For each call `contract_passthrough`
        // rebuilds the parameter's whole list of bounds, comparing every two. Gather
        // the changes for a cell and rebuild it once, with bare cells compared by
        // address. probe:
        // design/review-2026-12-26/repro/rev1227-26-one-parameter-many-calls-cubic.py
        // (rev1227-26)
        fn push_unique_ty(dst: &mut SmallVec<[Type; 2]>, t: Type) {
            if !dst.iter().any(|x| strictly_identical(x, &t)) {
                dst.push(t);
            }
        }
        fn push_unique_ty1(dst: &mut SmallVec<[Type; 1]>, t: Type) {
            if !dst.iter().any(|x| strictly_identical(x, &t)) {
                dst.push(t);
            }
        }
        fn push_unique_var(dst: &mut SmallVec<[TVar; 1]>, v: TVar) {
            let va = v.cell_addr();
            if !dst.iter().any(|x| x.cell_addr() == va) {
                dst.push(v);
            }
        }
        fn occurs_in_ty(t: &Type, target: usize) -> bool {
            let mut cs: SmallVec<[TVar; 4]> = SmallVec::new();
            cells_of(t, true, &mut cs);
            cs.iter().any(|c| c.cell_addr() == target)
        }
        fn occurs_in_compound_bounds(v: &TVar, target: usize) -> bool {
            v.cell_lower().iter().any(|l| {
                !matches!(l, Type::TVar(u) if !u.is_bound()) && occurs_in_ty(l, target)
            }) || v.cell_upper().iter().any(|u| {
                !matches!(u, Type::TVar(w) if !w.is_bound()) && occurs_in_ty(u, target)
            }) || v.cell_declared().iter().any(|d| occurs_in_ty(d, target))
        }
        fn resolve_bound_ty(
            t: &Type,
            memo: &mut PinnedNodeMap<Option<Type>>,
            visiting: &mut SmallVec<[usize; 8]>,
        ) -> Option<Type> {
            fn go(
                t: &Type,
                memo: &mut PinnedNodeMap<Option<Type>>,
                visiting: &mut SmallVec<[usize; 8]>,
                hit_cycle: &mut bool,
            ) -> Option<Type> {
                if t.is_tvar_free() {
                    return None;
                }
                ensure_sufficient(|| match t {
                    Type::TVar(tv) => {
                        let b = tv.binding()?;
                        let addr = tv.cell_addr();
                        if visiting.contains(&addr) {
                            *hit_cycle = true;
                            return None;
                        }
                        if let Some(cached) = memo.get_id(addr) {
                            return cached.clone();
                        }
                        let mut sub_cycle = false;
                        visiting.push(addr);
                        let out = go(&b, memo, visiting, &mut sub_cycle).unwrap_or(b);
                        visiting.pop();
                        if sub_cycle {
                            *hit_cycle = true;
                        } else {
                            memo.insert_id(addr, Some(out.clone()));
                        }
                        Some(out)
                    }
                    Type::Set(ms) => {
                        if let Some(cached) = memo.get_part(t) {
                            return cached.clone();
                        }
                        let mut sub_cycle = false;
                        let mut changed = false;
                        let mut flat: SmallVec<[Type; 4]> =
                            SmallVec::with_capacity(ms.len());
                        let mut push_flat = |item: Type, changed: &mut bool| match item {
                            Type::Set(ref inner) => {
                                *changed = true;
                                for x in inner.iter() {
                                    if !flat.iter().any(|p| strictly_identical(p, x)) {
                                        flat.push(x.clone());
                                    }
                                }
                            }
                            other => {
                                if flat.iter().any(|p| strictly_identical(p, &other)) {
                                    *changed = true;
                                } else {
                                    flat.push(other);
                                }
                            }
                        };
                        for m in ms.iter() {
                            match go(m, memo, visiting, &mut sub_cycle) {
                                Some(nm) => {
                                    changed = true;
                                    push_flat(nm, &mut changed);
                                }
                                None => push_flat(m.clone(), &mut changed),
                            }
                        }
                        let out = if changed || flat.len() <= 1 {
                            Some(match flat.len() {
                                0 => Type::Bottom,
                                1 => flat.pop().unwrap(),
                                _ => Type::Set(TypSlice::from_iter(flat)),
                            })
                        } else {
                            None
                        };
                        if sub_cycle {
                            *hit_cycle = true;
                        } else {
                            memo.insert_part(t, out.clone());
                        }
                        out
                    }
                    _ => {
                        if let Some(cached) = memo.get_part(t) {
                            return cached.clone();
                        }
                        let mut sub_cycle = false;
                        let out = t
                            .cow_children(&mut |c| go(c, memo, visiting, &mut sub_cycle));
                        if sub_cycle {
                            *hit_cycle = true;
                        } else {
                            memo.insert_part(t, out.clone());
                        }
                        out
                    }
                })
            }
            go(t, memo, visiting, &mut false)
        }
        let clear_and_bind = |m: &TVar, target: Type| {
            m.write_cell(|w| {
                w.lower.clear();
                w.above.set(std::iter::empty(), std::iter::empty());
                if let Some(k) = w.solving.as_mut() {
                    k.feeders.clear();
                    k.from.clear();
                    k.from_addrs = None;
                }
                w.set_binding(Some(target));
            });
        };
        let lowers_covered_by = |m: &TVar, a: &TVar| -> bool {
            let aa = a.cell_addr();
            if !feeders(m).iter().all(|f| f.is_bound() || f.cell_addr() == aa) {
                return false;
            }
            let a_lower = a.cell_lower();
            m.cell_lower().iter().all(|l| match l {
                Type::TVar(u) if !u.is_bound() => u.cell_addr() == aa,
                other => a_lower.iter().any(|al| strictly_identical(al, other)),
            })
        };

        let n = own_cells.len();
        let mut contracted: LPooled<Vec<TVar>> = LPooled::take();
        let mut adj: LPooled<Vec<SmallVec<[usize; 4]>>> = LPooled::take();
        let mut rev: LPooled<Vec<SmallVec<[usize; 4]>>> = LPooled::take();
        let mut active: LPooled<Vec<bool>> = LPooled::take();
        let mut has_non_var_lower: LPooled<Vec<bool>> = LPooled::take();
        let mut has_non_var_upper: LPooled<Vec<bool>> = LPooled::take();

        let rebuild_graph =
            |own_cells: &[TVar],
             addr_to_idx: &AHashMap<usize, usize>,
             active: &mut Vec<bool>,
             adj: &mut Vec<SmallVec<[usize; 4]>>,
             rev: &mut Vec<SmallVec<[usize; 4]>>,
             has_non_var_lower: &mut Vec<bool>,
             has_non_var_upper: &mut Vec<bool>| {
                active.clear();
                active.extend(own_cells.iter().map(|v| !v.is_bound()));
                adj.clear();
                adj.resize_with(own_cells.len(), SmallVec::new);
                rev.clear();
                rev.resize_with(own_cells.len(), SmallVec::new);
                has_non_var_lower.clear();
                has_non_var_lower.resize(own_cells.len(), false);
                has_non_var_upper.clear();
                has_non_var_upper.resize(own_cells.len(), false);
                let add_edge =
                    |u: usize,
                     w: usize,
                     adj: &mut [SmallVec<[usize; 4]>],
                     rev: &mut [SmallVec<[usize; 4]>]| {
                        if u != w {
                            if !adj[u].contains(&w) {
                                adj[u].push(w);
                            }
                            if !rev[w].contains(&u) {
                                rev[w].push(u);
                            }
                        }
                    };
                for (i, v) in own_cells.iter().enumerate() {
                    if !active[i] {
                        continue;
                    }
                    for u_ty in v.cell_upper().iter() {
                        match u_ty {
                            Type::TVar(w) if !w.is_bound() => {
                                if let Some(&wi) = addr_to_idx.get(&w.cell_addr())
                                    && active[wi]
                                {
                                    add_edge(i, wi, adj, rev);
                                } else {
                                    has_non_var_upper[i] = true;
                                }
                            }
                            // Cell-free upper constraints (Number, Singleton, Discernible,
                            // traits, ground types) move onto the lower end just like
                            // declared bounds; only bounds holding open cells block.
                            t if t.is_tvar_free()
                                && !matches!(
                                    t,
                                    Type::Bound(Bound::Concrete | Bound::Function)
                                ) => {}
                            _ => has_non_var_upper[i] = true,
                        }
                    }
                    for l in v.cell_lower().iter() {
                        match l {
                            Type::TVar(u) if !u.is_bound() => {
                                if let Some(&ui) = addr_to_idx.get(&u.cell_addr())
                                    && active[ui]
                                {
                                    add_edge(ui, i, adj, rev);
                                } else {
                                    has_non_var_lower[i] = true;
                                }
                            }
                            _ => has_non_var_lower[i] = true,
                        }
                    }
                    for f in feeders(v).iter() {
                        if !f.is_bound() {
                            if let Some(&ui) = addr_to_idx.get(&f.cell_addr())
                                && active[ui]
                            {
                                add_edge(ui, i, adj, rev);
                            } else {
                                has_non_var_lower[i] = true;
                            }
                        }
                    }
                }
            };

        let mut pass_changed = true;
        while pass_changed {
            pass_changed = false;

            // Pass 1: Collapse strongly connected components of mutually-bounded cells.
            rebuild_graph(
                &own_cells,
                &addr_to_idx,
                &mut active,
                &mut adj,
                &mut rev,
                &mut has_non_var_lower,
                &mut has_non_var_upper,
            );
            let (_, scc_members, scc_ranges) =
                tarjan_scc(n, |v, e| adj[v].get(e).copied());
            if scc_ranges.iter().any(|&(s, e)| e - s >= 2) {
                let mut elim_to_rep: LPooled<AHashMap<usize, usize>> = LPooled::take();
                let mut rep_members: LPooled<AHashMap<usize, SmallVec<[usize; 4]>>> =
                    LPooled::take();
                for &(start, end) in scc_ranges.iter() {
                    if end - start < 2 {
                        continue;
                    }
                    let comp = &scc_members[start..end];
                    let rep_idx = comp
                        .iter()
                        .copied()
                        .find(|&i| hard_pinned.contains(&own_cells[i].cell_addr()))
                        .or_else(|| {
                            comp.iter()
                                .copied()
                                .find(|&i| sig_cells.contains(&own_cells[i].cell_addr()))
                        })
                        .unwrap_or(comp[0]);
                    let mut elims: SmallVec<[usize; 4]> = SmallVec::new();
                    for &i in comp.iter() {
                        if i != rep_idx
                            && !hard_pinned.contains(&own_cells[i].cell_addr())
                        {
                            elims.push(i);
                            elim_to_rep.insert(own_cells[i].cell_addr(), rep_idx);
                        }
                    }
                    if !elims.is_empty() {
                        rep_members.insert(rep_idx, elims);
                    }
                }
                if !elim_to_rep.is_empty() {
                    pass_changed = true;
                    // Collect merged bounds for each representative before mutating.
                    for (&rep_idx, elims) in rep_members.iter() {
                        let rep = &own_cells[rep_idx];
                        let rep_addr = rep.cell_addr();
                        let mut decl: SmallVec<[Type; 2]> =
                            rep.cell_declared().into_iter().collect();
                        let mut upper: SmallVec<[Type; 2]> = SmallVec::new();
                        let mut lower: SmallVec<[Type; 1]> = SmallVec::new();
                        let mut feds: SmallVec<[TVar; 1]> = SmallVec::new();
                        let mut froms: SmallVec<[TVar; 1]> = SmallVec::new();
                        let remap_ty = |t: Type| -> Option<Type> {
                            match &t {
                                Type::TVar(u) if !u.is_bound() => {
                                    let ua = u.cell_addr();
                                    let target = elim_to_rep
                                        .get(&ua)
                                        .map(|&ri| own_cells[ri].clone())
                                        .unwrap_or_else(|| u.clone());
                                    (target.cell_addr() != rep_addr)
                                        .then(|| Type::TVar(target))
                                }
                                _ => Some(t),
                            }
                        };
                        let remap_var = |u: TVar| -> Option<TVar> {
                            let target = elim_to_rep
                                .get(&u.cell_addr())
                                .map(|&ri| own_cells[ri].clone())
                                .unwrap_or(u);
                            (target.cell_addr() != rep_addr).then_some(target)
                        };
                        for idx in std::iter::once(rep_idx).chain(elims.iter().copied()) {
                            let v = &own_cells[idx];
                            if idx != rep_idx {
                                for d in v.cell_declared() {
                                    push_unique_ty(&mut decl, d);
                                }
                            }
                            for u_ty in v.cell_upper() {
                                if let Some(nt) = remap_ty(u_ty) {
                                    push_unique_ty(&mut upper, nt);
                                }
                            }
                            for l in v.cell_lower() {
                                if let Some(nt) = remap_ty(l) {
                                    push_unique_ty1(&mut lower, nt);
                                }
                            }
                            let (vf, vfr) = v.peek(|c| match &c.solving {
                                Some(k) => (k.feeders.clone(), k.from.clone()),
                                None => (SmallVec::new(), SmallVec::new()),
                            });
                            for f in vf {
                                if let Some(nf) = remap_var(f) {
                                    push_unique_var(&mut feds, nf);
                                }
                            }
                            for fr in vfr {
                                if let Some(nfr) = remap_var(fr) {
                                    push_unique_var(&mut froms, nfr);
                                }
                            }
                        }
                        rep.write_cell(|c| {
                            c.lower = lower;
                            c.above.set(decl, upper);
                            if !feds.is_empty()
                                || !froms.is_empty()
                                || c.solving.is_some()
                            {
                                let k = c.solving.get_or_insert_default();
                                k.feeders = feds;
                                k.from.clear();
                                k.from_addrs = None;
                                for fr in froms {
                                    k.push_from(fr);
                                }
                            }
                        });
                    }
                    // Rewrite bare references to eliminated cells in all remaining cells.
                    for (i, w) in own_cells.iter().enumerate() {
                        if !active[i]
                            || elim_to_rep.contains_key(&w.cell_addr())
                            || rep_members.contains_key(&i)
                        {
                            continue;
                        }
                        let wa = w.cell_addr();
                        let w_upper = w.cell_upper();
                        let w_lower = w.cell_lower();
                        let (w_feds, w_from) = w.peek(|c| match &c.solving {
                            Some(k) => (k.feeders.clone(), k.from.clone()),
                            None => (SmallVec::new(), SmallVec::new()),
                        });
                        let touches_u = w_upper.iter().any(|u| {
                            matches!(u, Type::TVar(tv) if !tv.is_bound() && elim_to_rep.contains_key(&tv.cell_addr()))
                        });
                        let touches_l = w_lower.iter().any(|l| {
                            matches!(l, Type::TVar(tv) if !tv.is_bound() && elim_to_rep.contains_key(&tv.cell_addr()))
                        });
                        let touches_f = w_feds
                            .iter()
                            .any(|f| elim_to_rep.contains_key(&f.cell_addr()));
                        let touches_fr = w_from
                            .iter()
                            .any(|f| elim_to_rep.contains_key(&f.cell_addr()));
                        if !touches_u && !touches_l && !touches_f && !touches_fr {
                            continue;
                        }
                        let new_upper = touches_u.then(|| {
                            let mut out: SmallVec<[Type; 2]> = SmallVec::new();
                            for u in w_upper {
                                match &u {
                                    Type::TVar(tv) if !tv.is_bound() => {
                                        if let Some(&ri) =
                                            elim_to_rep.get(&tv.cell_addr())
                                        {
                                            let r = &own_cells[ri];
                                            if r.cell_addr() != wa {
                                                push_unique_ty(
                                                    &mut out,
                                                    Type::TVar(r.clone()),
                                                );
                                            }
                                        } else {
                                            push_unique_ty(&mut out, u);
                                        }
                                    }
                                    _ => push_unique_ty(&mut out, u),
                                }
                            }
                            out
                        });
                        let new_lower = touches_l.then(|| {
                            let mut out: SmallVec<[Type; 1]> = SmallVec::new();
                            for l in w_lower {
                                match &l {
                                    Type::TVar(tv) if !tv.is_bound() => {
                                        if let Some(&ri) =
                                            elim_to_rep.get(&tv.cell_addr())
                                        {
                                            let r = &own_cells[ri];
                                            if r.cell_addr() != wa {
                                                push_unique_ty1(
                                                    &mut out,
                                                    Type::TVar(r.clone()),
                                                );
                                            }
                                        } else {
                                            push_unique_ty1(&mut out, l);
                                        }
                                    }
                                    _ => push_unique_ty1(&mut out, l),
                                }
                            }
                            out
                        });
                        let new_feds = touches_f.then(|| {
                            let mut out: SmallVec<[TVar; 1]> = SmallVec::new();
                            for f in w_feds {
                                if let Some(&ri) = elim_to_rep.get(&f.cell_addr()) {
                                    let r = &own_cells[ri];
                                    if r.cell_addr() != wa {
                                        push_unique_var(&mut out, r.clone());
                                    }
                                } else {
                                    push_unique_var(&mut out, f);
                                }
                            }
                            out
                        });
                        let new_from = touches_fr.then(|| {
                            let mut out: SmallVec<[TVar; 1]> = SmallVec::new();
                            for f in w_from {
                                if let Some(&ri) = elim_to_rep.get(&f.cell_addr()) {
                                    let r = &own_cells[ri];
                                    if r.cell_addr() != wa {
                                        push_unique_var(&mut out, r.clone());
                                    }
                                } else {
                                    push_unique_var(&mut out, f);
                                }
                            }
                            out
                        });
                        let w_decl = touches_u.then(|| w.cell_declared());
                        w.write_cell(|c| {
                            if let (Some(d), Some(nu)) = (w_decl, new_upper) {
                                c.above.set(d, nu);
                            }
                            if let Some(nl) = new_lower {
                                c.lower = nl;
                            }
                            if let Some(k) = c.solving.as_mut() {
                                if let Some(nf) = new_feds {
                                    k.feeders = nf;
                                }
                                if let Some(nfr) = new_from {
                                    k.from.clear();
                                    k.from_addrs = None;
                                    for fr in nfr {
                                        k.push_from(fr);
                                    }
                                }
                            }
                        });
                    }
                    // Clear and bind every eliminated cell to its representative.
                    for (&rep_idx, elims) in rep_members.iter() {
                        let rep = &own_cells[rep_idx];
                        for &ei in elims.iter() {
                            let m = &own_cells[ei];
                            clear_and_bind(m, Type::TVar(rep.clone()));
                            contracted.push(m.clone());
                        }
                    }
                }
            }

            // Pass 1b: Bind isolated connected components driven by source cells
            // squeezed to the same single primitive (`G <= s <= G`), where every
            // downstream cell in the component also collapses to `G`.
            rebuild_graph(
                &own_cells,
                &addr_to_idx,
                &mut active,
                &mut adj,
                &mut rev,
                &mut has_non_var_lower,
                &mut has_non_var_upper,
            );
            let mut squeezed_by_prim: SmallVec<
                [(netidx_value::Typ, SmallVec<[usize; 4]>); 2],
            > = SmallVec::new();
            for i in 0..n {
                if !active[i] || has_non_var_upper[i] || !rev[i].is_empty() {
                    continue;
                }
                let v = &own_cells[i];
                let va = v.cell_addr();
                if v.is_bound() || hard_pinned.contains(&va) || !feeders(v).is_empty() {
                    continue;
                }
                if !v.cell_declared().iter().all(|d| d.is_tvar_free()) {
                    continue;
                }
                let lower = v.cell_lower();
                let upper = v.cell_upper();
                let squeezed = lower.iter().find_map(|l| match l {
                    Type::Primitive(p)
                        if p.len() == 1
                            && !p.contains(netidx_value::Typ::Error)
                            && upper.iter().any(|u| strictly_identical(u, l)) =>
                    {
                        p.iter().next()
                    }
                    _ => None,
                });
                let Some(prim) = squeezed else { continue };
                let lowers_ok = lower.iter().all(|l| l.is_tvar_free());
                let from_ok = v.peek(|c| match &c.solving {
                    Some(k) => k.from.iter().all(|f| f.is_bound()),
                    None => true,
                });
                if !lowers_ok || !from_ok {
                    continue;
                }
                if let Some((_, list)) =
                    squeezed_by_prim.iter_mut().find(|(p, _)| *p == prim)
                {
                    list.push(i);
                } else {
                    let mut list = SmallVec::new();
                    list.push(i);
                    squeezed_by_prim.push((prim, list));
                }
            }
            for (prim, sources) in squeezed_by_prim {
                let g = Type::Primitive(prim.into());
                let mut is_source: LPooled<Vec<bool>> = LPooled::take();
                is_source.resize(n, false);
                let mut in_reach: LPooled<Vec<bool>> = LPooled::take();
                in_reach.resize(n, false);
                let mut bfs: LPooled<Vec<usize>> = LPooled::take();
                for &s in sources.iter() {
                    if active[s] && !own_cells[s].is_bound() {
                        is_source[s] = true;
                        in_reach[s] = true;
                        bfs.push(s);
                    }
                }
                let mut head = 0;
                while head < bfs.len() {
                    let u = bfs[head];
                    head += 1;
                    for &w in adj[u].iter() {
                        if active[w] && !in_reach[w] {
                            in_reach[w] = true;
                            bfs.push(w);
                        }
                    }
                }
                let mut bad: LPooled<Vec<bool>> = LPooled::take();
                bad.resize(n, false);
                let mut bad_q: LPooled<Vec<usize>> = LPooled::take();
                let mut from_rev: LPooled<AHashMap<usize, SmallVec<[usize; 2]>>> =
                    LPooled::take();
                for &w in bfs.iter() {
                    if is_source[w] {
                        continue;
                    }
                    let cell = &own_cells[w];
                    let wa = cell.cell_addr();
                    let from_in_reach = cell.peek(|c| match &c.solving {
                        Some(k) => {
                            let mut ok = true;
                            for f in k.from.iter() {
                                if f.is_bound() {
                                    continue;
                                }
                                if let Some(&ui) = addr_to_idx.get(&f.cell_addr())
                                    && in_reach[ui]
                                {
                                    from_rev.entry(ui).or_default().push(w);
                                } else {
                                    ok = false;
                                }
                            }
                            ok
                        }
                        None => true,
                    });
                    let ok = from_in_reach
                        && !cell.is_bound()
                        && !hard_pinned.contains(&wa)
                        && !non_pos_cells.contains(&wa)
                        && !has_non_var_upper[w]
                        && cell.cell_declared().iter().all(|d| d.is_tvar_free())
                        && rev[w].iter().all(|&p| in_reach[p])
                        && cell.cell_lower().iter().all(|l| match l {
                            Type::TVar(u) if !u.is_bound() => addr_to_idx
                                .get(&u.cell_addr())
                                .is_some_and(|&ui| in_reach[ui]),
                            Type::Bottom => true,
                            other => strictly_identical(other, &g),
                        })
                        && feeders(cell).iter().all(|f| {
                            f.is_bound()
                                || addr_to_idx
                                    .get(&f.cell_addr())
                                    .is_some_and(|&ui| in_reach[ui])
                        });
                    if !ok {
                        bad[w] = true;
                        bad_q.push(w);
                    }
                }
                let mut bhead = 0;
                while bhead < bad_q.len() {
                    let u = bad_q[bhead];
                    bhead += 1;
                    for &p in rev[u]
                        .iter()
                        .chain(adj[u].iter())
                        .chain(from_rev.get(&u).into_iter().flat_map(|v| v.iter()))
                    {
                        if in_reach[p] && !bad[p] {
                            bad[p] = true;
                            bad_q.push(p);
                        }
                    }
                }
                let mut good_addrs: LPooled<AHashSet<usize>> = LPooled::take();
                for &w in bfs.iter() {
                    if !bad[w] {
                        let cell = &own_cells[w];
                        good_addrs.insert(cell.cell_addr());
                        clear_and_bind(cell, g.clone());
                        contracted.push(cell.clone());
                        active[w] = false;
                        pass_changed = true;
                    }
                }
                if !good_addrs.is_empty() {
                    for (wi, w) in own_cells.iter().enumerate() {
                        if active[wi] && !w.is_bound() {
                            w.write_cell(|c| {
                                if let Some(k) = c.solving.as_mut() {
                                    for &ga in good_addrs.iter() {
                                        k.replace_from(ga, None);
                                    }
                                }
                            });
                        }
                    }
                }
            }

            // Pass 2: Contract single-in / single-out relays `a <= m <= b`,
            // moving any declared bounds onto `a` (deduplicated).
            rebuild_graph(
                &own_cells,
                &addr_to_idx,
                &mut active,
                &mut adj,
                &mut rev,
                &mut has_non_var_lower,
                &mut has_non_var_upper,
            );
            for i in 0..n {
                if !active[i] || has_non_var_upper[i] {
                    continue;
                }
                if rev[i].len() != 1 || adj[i].len() != 1 {
                    continue;
                }
                let m = &own_cells[i];
                let ma = m.cell_addr();
                if m.is_bound()
                    || hard_pinned.contains(&ma)
                    || sig_cells.contains(&ma)
                    || non_pos_cells.contains(&ma)
                {
                    continue;
                }
                let (ai, bi) = (rev[i][0], adj[i][0]);
                if ai == bi {
                    continue;
                }
                let (a, b) = (&own_cells[ai], &own_cells[bi]);
                if a.is_bound() || b.is_bound() {
                    continue;
                }
                if has_non_var_lower[i] && !lowers_covered_by(m, a) {
                    continue;
                }
                let (aa, ba) = (a.cell_addr(), b.cell_addr());
                let from_ok = m.peek(|c| match &c.solving {
                    Some(k) => k.from.iter().all(|f| f.is_bound() || f.cell_addr() == aa),
                    None => true,
                });
                if !from_ok || occurs_in_compound_bounds(a, ma) {
                    continue;
                }
                let m_decl = m.cell_declared();
                let mut a_decl: SmallVec<[Type; 2]> =
                    a.cell_declared().into_iter().collect();
                for d in m_decl {
                    push_unique_ty(&mut a_decl, d);
                }
                let m_extra_upper: SmallVec<[Type; 2]> = m
                    .cell_upper()
                    .into_iter()
                    .filter(|u| {
                        !matches!(u, Type::TVar(tv) if !tv.is_bound() && tv.cell_addr() == ba)
                    })
                    .collect();
                let a_upper = a.cell_upper();
                let b_lower = b.cell_lower();
                let b_feeders = feeders(b);
                let has_a_edge = a_upper.iter().any(
                    |u| matches!(u, Type::TVar(tv) if !tv.is_bound() && tv.cell_addr() == ma),
                );
                let has_b_lower = b_lower.iter().any(
                    |l| matches!(l, Type::TVar(tv) if !tv.is_bound() && tv.cell_addr() == ma),
                );
                let has_b_feeder = b_feeders.iter().any(|f| f.cell_addr() == ma);
                let mut new_upper: SmallVec<[Type; 2]> =
                    SmallVec::with_capacity(a_upper.len() + m_extra_upper.len() + 1);
                for u in a_upper {
                    if matches!(&u, Type::TVar(tv) if !tv.is_bound() && tv.cell_addr() == ma)
                    {
                        push_unique_ty(&mut new_upper, Type::TVar(b.clone()));
                    } else {
                        push_unique_ty(&mut new_upper, u);
                    }
                }
                for u in m_extra_upper {
                    push_unique_ty(&mut new_upper, u);
                }
                if !has_a_edge && !has_b_lower && !has_b_feeder {
                    push_unique_ty(&mut new_upper, Type::TVar(b.clone()));
                }
                let new_lower = if has_b_lower {
                    let mut out: SmallVec<[Type; 1]> =
                        SmallVec::with_capacity(b_lower.len());
                    for l in b_lower {
                        if matches!(&l, Type::TVar(tv) if !tv.is_bound() && tv.cell_addr() == ma)
                        {
                            push_unique_ty1(&mut out, Type::TVar(a.clone()));
                        } else {
                            push_unique_ty1(&mut out, l);
                        }
                    }
                    Some(out)
                } else {
                    None
                };
                let new_feeders = if has_b_feeder {
                    let mut out: SmallVec<[TVar; 1]> =
                        SmallVec::with_capacity(b_feeders.len());
                    for f in b_feeders {
                        if f.cell_addr() == ma {
                            push_unique_var(&mut out, a.clone());
                        } else {
                            push_unique_var(&mut out, f);
                        }
                    }
                    Some(out)
                } else if !has_a_edge && !has_b_lower {
                    let mut out = b_feeders;
                    push_unique_var(&mut out, a.clone());
                    Some(out)
                } else {
                    None
                };
                a.write_cell(|c| c.above.set(a_decl, new_upper));
                b.write_cell(|w| {
                    if let Some(nl) = new_lower {
                        w.lower = nl;
                    }
                    if let Some(k) = w.solving.as_mut() {
                        if let Some(nf) = new_feeders {
                            k.feeders = nf;
                        }
                        k.replace_from(ma, (aa != ba).then(|| a.clone()));
                    }
                });
                clear_and_bind(m, Type::TVar(a.clone()));
                contracted.push(m.clone());
                active[i] = false;
                pass_changed = true;
            }

            // Pass 3: Bind dead-end / covariant-only cells with a single lower
            // bound to that lower bound, rewiring outgoing edges when binding
            // an internal single-non-var-lower cell whose targets stay
            // backward-reachable from `t`.
            rebuild_graph(
                &own_cells,
                &addr_to_idx,
                &mut active,
                &mut adj,
                &mut rev,
                &mut has_non_var_lower,
                &mut has_non_var_upper,
            );
            let mut backward_from_sig: LPooled<Vec<bool>> = LPooled::take();
            backward_from_sig.resize(n, false);
            {
                let mut work: LPooled<Vec<usize>> = LPooled::take();
                let mut cs: SmallVec<[TVar; 4]> = SmallVec::new();
                cells_of(t, true, &mut cs);
                for c in cs.iter() {
                    if let Some(&idx) = addr_to_idx.get(&c.cell_addr())
                        && active[idx]
                        && !backward_from_sig[idx]
                    {
                        backward_from_sig[idx] = true;
                        work.push(idx);
                    }
                }
                while let Some(idx) = work.pop() {
                    let v = &own_cells[idx];
                    for l in v.cell_lower().iter() {
                        cs.clear();
                        cells_of(l, true, &mut cs);
                        for c in cs.iter() {
                            if let Some(&ui) = addr_to_idx.get(&c.cell_addr())
                                && active[ui]
                                && !backward_from_sig[ui]
                            {
                                backward_from_sig[ui] = true;
                                work.push(ui);
                            }
                        }
                    }
                    for f in feeders(v).iter() {
                        if !f.is_bound()
                            && let Some(&ui) = addr_to_idx.get(&f.cell_addr())
                            && active[ui]
                            && !backward_from_sig[ui]
                        {
                            backward_from_sig[ui] = true;
                            work.push(ui);
                        }
                    }
                }
            }
            for i in 0..n {
                if !active[i] || has_non_var_upper[i] {
                    continue;
                }
                let m = &own_cells[i];
                let ma = m.cell_addr();
                if m.is_bound()
                    || hard_pinned.contains(&ma)
                    || non_pos_cells.contains(&ma)
                {
                    continue;
                }
                if adj[i].is_empty()
                    && rev[i].len() == 1
                    && (!sig_cells.contains(&ma) || known(m, |k| k.copied))
                {
                    let ai = rev[i][0];
                    let a = &own_cells[ai];
                    if a.is_bound() {
                        continue;
                    }
                    if has_non_var_lower[i] && !lowers_covered_by(m, a) {
                        continue;
                    }
                    let aa = a.cell_addr();
                    let from_ok = m.peek(|c| match &c.solving {
                        Some(k) => {
                            k.from.iter().all(|f| f.is_bound() || f.cell_addr() == aa)
                        }
                        None => true,
                    });
                    if !from_ok || occurs_in_compound_bounds(a, ma) {
                        continue;
                    }
                    let m_decl = m.cell_declared();
                    let mut a_decl: SmallVec<[Type; 2]> =
                        a.cell_declared().into_iter().collect();
                    for d in m_decl {
                        push_unique_ty(&mut a_decl, d);
                    }
                    let m_extra_upper = m.cell_upper();
                    let mut a_upper: SmallVec<[Type; 2]> = a
                        .cell_upper()
                        .into_iter()
                        .filter(|u| {
                            !matches!(u, Type::TVar(tv) if !tv.is_bound() && tv.cell_addr() == ma)
                        })
                        .collect();
                    for u in m_extra_upper {
                        push_unique_ty(&mut a_upper, u);
                    }
                    a.write_cell(|c| c.above.set(a_decl, a_upper));
                    for (wi, w) in own_cells.iter().enumerate() {
                        if wi != i && active[wi] {
                            w.write_cell(|c| {
                                if let Some(k) = c.solving.as_mut() {
                                    k.replace_from(
                                        ma,
                                        (w.cell_addr() != aa).then(|| a.clone()),
                                    );
                                }
                            });
                        }
                    }
                    clear_and_bind(m, Type::TVar(a.clone()));
                    contracted.push(m.clone());
                    active[i] = false;
                    pass_changed = true;
                } else if has_non_var_lower[i]
                    && rev[i].is_empty()
                    && feeders(m).is_empty()
                    && (adj[i].is_empty() || !sig_cells.contains(&ma))
                    && adj[i].iter().all(|&bi| backward_from_sig[bi])
                {
                    let lower = m.cell_lower();
                    if lower.len() != 1 {
                        continue;
                    }
                    let l = &lower[0];
                    if matches!(shallow(l), Type::Bottom | Type::TVar(_))
                        || occurs_in_ty(l, ma)
                    {
                        continue;
                    }
                    let from_ok = m.peek(|c| match &c.solving {
                        Some(k) => k
                            .from
                            .iter()
                            .all(|f| f.is_bound() || occurs_in_ty(l, f.cell_addr())),
                        None => true,
                    });
                    if !from_ok {
                        continue;
                    }
                    let mut memo = PinnedNodeMap::new();
                    let mut visiting: SmallVec<[usize; 8]> = SmallVec::new();
                    let bound_ty = resolve_bound_ty(l, &mut memo, &mut visiting)
                        .unwrap_or_else(|| l.clone());
                    if matches!(shallow(&bound_ty), Type::Bottom | Type::TVar(_))
                        || occurs_in_ty(&bound_ty, ma)
                    {
                        continue;
                    }
                    let upper_ok = if bound_ty.is_tvar_free() {
                        m.cell_declared().iter().all(|d| d.is_tvar_free())
                    } else {
                        m.cell_declared().is_empty()
                            && m.cell_upper().iter().all(|u| match u {
                                Type::TVar(tv) if !tv.is_bound() => addr_to_idx
                                    .get(&tv.cell_addr())
                                    .is_some_and(|&wi| active[wi]),
                                _ => false,
                            })
                    };
                    if !upper_ok {
                        continue;
                    }
                    let targets_ok = adj[i].iter().all(|&bi| {
                        let b = &own_cells[bi];
                        !b.is_bound() && !occurs_in_ty(&bound_ty, b.cell_addr())
                    });
                    if !targets_ok {
                        continue;
                    }
                    for &bi in adj[i].iter() {
                        let b = &own_cells[bi];
                        let b_lower = b.cell_lower();
                        let mut nl: SmallVec<[Type; 1]> =
                            SmallVec::with_capacity(b_lower.len() + 1);
                        for bl in b_lower {
                            if !matches!(&bl, Type::TVar(tv) if !tv.is_bound() && tv.cell_addr() == ma)
                            {
                                push_unique_ty1(&mut nl, bl);
                            }
                        }
                        push_unique_ty1(&mut nl, bound_ty.clone());
                        b.write_cell(|w| {
                            w.lower = nl;
                            if let Some(k) = w.solving.as_mut() {
                                k.feeders.retain(|f| f.cell_addr() != ma);
                                k.replace_from(ma, None);
                            }
                        });
                    }
                    let mut bound_cells: SmallVec<[TVar; 4]> = SmallVec::new();
                    if !bound_ty.is_tvar_free() {
                        cells_of(&bound_ty, true, &mut bound_cells);
                    }
                    for (wi, w) in own_cells.iter().enumerate() {
                        if wi != i && active[wi] && !w.is_bound() && !adj[i].contains(&wi)
                        {
                            let wa = w.cell_addr();
                            w.write_cell(|c| {
                                if let Some(k) = c.solving.as_mut()
                                    && k.has_from(ma)
                                {
                                    k.replace_from(ma, None);
                                    for bc in bound_cells.iter() {
                                        let bca = bc.cell_addr();
                                        if bca != wa && !k.has_from(bca) {
                                            k.push_from(bc.clone());
                                        }
                                    }
                                }
                            });
                        }
                    }
                    clear_and_bind(m, bound_ty);
                    contracted.push(m.clone());
                    active[i] = false;
                    pass_changed = true;
                }
            }

            // Pass 4: Path-compress contracted bindings and deduplicate
            // compound bounds on remaining active cells.
            if pass_changed {
                let mut memo = PinnedNodeMap::new();
                let mut visiting: SmallVec<[usize; 8]> = SmallVec::new();
                for m in contracted.iter() {
                    let Some(b) = m.binding() else { continue };
                    match &b {
                        Type::TVar(t) => {
                            let mut cur = t.clone();
                            let first_addr = cur.cell_addr();
                            loop {
                                match &cur.binding() {
                                    Some(Type::TVar(next)) if !next.same_cell(&cur) => {
                                        cur = next.clone()
                                    }
                                    _ => break,
                                }
                            }
                            if let Some(final_ty) = cur.binding() {
                                let norm =
                                    resolve_bound_ty(&final_ty, &mut memo, &mut visiting)
                                        .unwrap_or(final_ty);
                                m.write_cell(|c| c.set_binding(Some(norm)));
                            } else if cur.cell_addr() != first_addr {
                                m.write_cell(|c| c.set_binding(Some(Type::TVar(cur))));
                            }
                        }
                        other => {
                            if let Some(norm) =
                                resolve_bound_ty(other, &mut memo, &mut visiting)
                            {
                                m.write_cell(|c| c.set_binding(Some(norm)));
                            }
                        }
                    }
                }
                for v in own_cells.iter() {
                    if v.is_bound() {
                        continue;
                    }
                    let va = v.cell_addr();
                    let lower = v.cell_lower();
                    let mut new_lower: Option<SmallVec<[Type; 1]>> = None;
                    for (idx, l) in lower.iter().enumerate() {
                        let resolved = resolve_bound_ty(l, &mut memo, &mut visiting);
                        if resolved.is_some() || new_lower.is_some() {
                            let out = new_lower.get_or_insert_with(|| {
                                lower[..idx].iter().cloned().collect()
                            });
                            let item = resolved.unwrap_or_else(|| l.clone());
                            if !matches!(&item, Type::TVar(u) if !u.is_bound() && u.cell_addr() == va)
                            {
                                push_unique_ty1(out, item);
                            }
                        }
                    }
                    if new_lower.is_none() && lower.len() > 1 {
                        let mut dedup: SmallVec<[Type; 1]> = SmallVec::new();
                        for l in lower.iter() {
                            if !matches!(l, Type::TVar(u) if !u.is_bound() && u.cell_addr() == va)
                            {
                                push_unique_ty1(&mut dedup, l.clone());
                            }
                        }
                        if dedup.len() < lower.len() {
                            new_lower = Some(dedup);
                        }
                    }
                    let upper = v.cell_upper();
                    let mut new_upper: Option<SmallVec<[Type; 2]>> = None;
                    for (idx, u) in upper.iter().enumerate() {
                        let resolved = resolve_bound_ty(u, &mut memo, &mut visiting);
                        if resolved.is_some() || new_upper.is_some() {
                            let out = new_upper.get_or_insert_with(|| {
                                upper[..idx].iter().cloned().collect()
                            });
                            let item = resolved.unwrap_or_else(|| u.clone());
                            if !matches!(&item, Type::TVar(w) if !w.is_bound() && w.cell_addr() == va)
                            {
                                push_unique_ty(out, item);
                            }
                        }
                    }
                    if new_lower.is_some() || new_upper.is_some() {
                        let decl = new_upper.as_ref().map(|_| v.cell_declared());
                        v.write_cell(|c| {
                            if let Some(nl) = new_lower {
                                c.lower = nl;
                            }
                            if let (Some(d), Some(nu)) = (decl, new_upper) {
                                c.above.set(d, nu);
                            }
                        });
                    }
                }
            }
        }
        if !contracted.is_empty() {
            debug(|| format!("contracted {} scheme cells", contracted.len()));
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

    fn generalize_left_cells(
        &self,
        t: &Type,
        depth: u32,
        gen_here: &mut AHashSet<usize>,
    ) {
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
                        gen_here.insert(u.cell_addr());
                    }
                }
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
        gen_here: &mut AHashSet<usize>,
    ) -> Cells {
        v.generalize();
        gen_here.insert(v.cell_addr());
        let mut reached = Cells::new();
        self.reach(&Type::TVar(v.clone()), &mut reached);
        for u in reached.iter().filter(|u| open_own(u, depth)) {
            u.generalize();
            gen_here.insert(u.cell_addr());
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
