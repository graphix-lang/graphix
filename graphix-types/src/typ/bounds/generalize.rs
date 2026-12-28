use super::{
    Asked, Cells, Comparison, HeldBack, Kept, Left, Polarity, ScopeMark, Solving, Use,
    cells_of, copied,
    copy::holds_unowned,
    debug, deep, feeders,
    fix::{finite_all, incomparable, kinds_apart, not_one, one_type, tarjan_scc},
    is_predicate, known, known_mut, later, map_cells, open, open_own, placed, quantified,
    reads_type,
    relate::join,
    scheme,
    select::{Pat, Template},
    shallow, singleton, union_of, use_outs, uses,
};
use crate::{
    TypSlice,
    env::Env,
    expr::Told,
    stack::ensure_sufficient,
    typ::{
        Bound, DefaultType, Mutability, PinnedKeySet, PinnedNodeMap, PinnedNodeSet,
        ResolvedRef, RigidGroupId, RigidId, RigidRef, TVar, Type, TypeDefId,
        setops::strictly_identical,
        tvar::{Level, ShortName},
        variance,
    },
};
use ahash::{AHashMap, AHashSet};
use anyhow::{Result, anyhow};
use arcstr::ArcStr;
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

const POL_CO: u8 = 1;
const POL_CONTRA: u8 = 2;
const POL_INV: u8 = POL_CO | POL_CONTRA;

#[inline]
fn flip_pol(p: u8) -> u8 {
    ((p & POL_CO) << 1) | ((p & POL_CONTRA) >> 1)
}

#[inline]
fn combine_pol(outer: u8, inner: u8) -> u8 {
    let mut out = 0;
    if inner & POL_CO != 0 {
        out |= outer;
    }
    if inner & POL_CONTRA != 0 {
        out |= flip_pol(outer);
    }
    out
}

#[inline]
fn meets_to_pol(m: variance::Meets) -> Option<u8> {
    if m.walk() {
        return None;
    }
    let mut p = 0;
    if m.holds() || m.holds_swapped() {
        p |= POL_CO;
    }
    if m.held() || m.held_swapped() {
        p |= POL_CONTRA;
    }
    Some(p)
}

/// Per-parameter polarity (`POL_CO`, `POL_CONTRA`, `POL_INV`, or `0`) of a
/// resolved typedef, reading cached [`variance::meets`] when decisive and
/// falling back to a bounded fixed-point scan over resolved bodies otherwise.
fn ref_param_polarity(def: &std::sync::Arc<ResolvedRef>) -> SmallVec<[u8; 4]> {
    let nparams = def.params().len();
    if let Some(ms) = def.meets.get()
        && ms.len() == nparams
        && ms.iter().all(|m| !m.walk())
    {
        return ms.iter().map(|m| meets_to_pol(*m).unwrap_or(POL_INV)).collect();
    }
    const BUDGET: usize = 1 << 16;
    struct PolDef {
        def: std::sync::Arc<ResolvedRef>,
        formals: SmallVec<[ArcStr; 4]>,
        pols: SmallVec<[u8; 4]>,
    }
    struct PolScan {
        index: LPooled<AHashMap<TypeDefId, usize>>,
        defs: LPooled<Vec<PolDef>>,
        changed: bool,
        steps: usize,
    }
    impl PolScan {
        fn intern(&mut self, def: &std::sync::Arc<ResolvedRef>) -> usize {
            let key = def.def_key();
            if let Some(&i) = self.index.get(&key) {
                return i;
            }
            let i = self.defs.len();
            let formals: SmallVec<[ArcStr; 4]> =
                def.params().iter().map(|(n, _)| n.clone()).collect();
            let mut pols: SmallVec<[u8; 4]> = SmallVec::from_elem(0, formals.len());
            // A parameter bound that names another formal couples those parameters.
            for (_, b) in def.params().iter() {
                if let Some(b) = b
                    && b.has_param()
                {
                    let mut used: LPooled<AHashSet<ArcStr>> = LPooled::take();
                    b.collect_param_names(&mut used);
                    for (j, f) in formals.iter().enumerate() {
                        if used.contains(f) {
                            pols[j] = POL_INV;
                        }
                    }
                }
            }
            self.defs.push(PolDef { def: def.clone(), formals, pols });
            self.index.insert(key, i);
            self.changed = true;
            i
        }

        fn record(&mut self, d: usize, name: &ArcStr, at: u8) {
            let entry = &mut self.defs[d];
            if let Some(i) = entry.formals.iter().position(|f| f == name) {
                let joined = entry.pols[i] | at;
                if joined != entry.pols[i] {
                    entry.pols[i] = joined;
                    self.changed = true;
                }
            }
        }

        fn walk(&mut self, d: usize, t: &Type, at: u8) {
            self.steps += 1;
            if self.steps > BUDGET || at == 0 {
                return;
            }
            ensure_sufficient(|| match t {
                Type::Bottom
                | Type::Any
                | Type::Primitive(_)
                | Type::Hole
                | Type::Bound(_)
                | Type::Rigid(_)
                | Type::Scheme(_)
                | Type::Local(_) => (),
                Type::Param(name) => self.record(d, name, at),
                Type::Settled(s) => self.walk(d, &s.typ, at),
                Type::TVar(tv) => match tv.binding() {
                    Some(b) => self.walk(d, &b, at),
                    None => self.record(d, &tv.name, at),
                },
                Type::Fn(f) => {
                    if !f.quantifiers.is_empty() {
                        f.for_each_type(&mut |c| self.walk(d, c, POL_INV));
                        return;
                    }
                    let neg = flip_pol(at);
                    for a in f.args.iter() {
                        self.walk(d, &a.typ, neg);
                        match a.kind.default() {
                            Some(DefaultType::Of(dt)) => self.walk(d, dt, at),
                            Some(DefaultType::Param) => self.walk(d, &a.typ, at),
                            None => (),
                        }
                    }
                    if let Some(v) = &f.vargs {
                        self.walk(d, v, neg);
                    }
                    self.walk(d, &f.rtype, at);
                    self.walk(d, &f.throws, at);
                }
                Type::ByRef(Mutability::Mut, inner) => self.walk(d, inner, POL_INV),
                Type::Abstract { params, .. } => {
                    for p in params.iter() {
                        self.walk(d, p, POL_INV);
                    }
                }
                Type::App(c, x) => {
                    self.walk(d, c, POL_INV);
                    self.walk(d, x, POL_INV);
                }
                Type::Ref(tr) if !tr.params.is_empty() => match tr.resolved() {
                    Some(c) if c.params().len() == tr.params.len() => {
                        if let Some(ms) = c.meets.get()
                            && ms.len() == tr.params.len()
                            && ms.iter().all(|m| !m.walk())
                        {
                            for (arg, m) in tr.params.iter().zip(ms.iter()) {
                                let p =
                                    combine_pol(at, meets_to_pol(*m).unwrap_or(POL_INV));
                                self.walk(d, arg, p);
                            }
                        } else {
                            let ci = self.intern(&c);
                            let inner = self.defs[ci].pols.clone();
                            for (arg, ip) in tr.params.iter().zip(inner.into_iter()) {
                                let p = combine_pol(at, ip);
                                self.walk(d, arg, p);
                            }
                        }
                    }
                    _ => {
                        for arg in tr.params.iter() {
                            self.walk(d, arg, POL_INV);
                        }
                    }
                },
                Type::Ref(_) => (),
                other => other.for_each_child(&mut |c| self.walk(d, c, at)),
            })
        }
    }
    let mut scan = PolScan {
        index: LPooled::take(),
        defs: LPooled::take(),
        changed: false,
        steps: 0,
    };
    scan.intern(def);
    while scan.changed && scan.steps <= BUDGET {
        scan.changed = false;
        let mut d = 0;
        while d < scan.defs.len() {
            let body = scan.defs[d].def.typ().clone();
            scan.walk(d, &body, POL_CO);
            d += 1;
        }
    }
    if scan.steps > BUDGET {
        SmallVec::from_elem(POL_INV, nparams)
    } else {
        scan.defs[0].pols.clone()
    }
}

/// Seed any unseeded `Type::Ref`s reachable from `t` and populate their
/// [`variance::meets`] cache so polarity queries see each alias's real variance.
fn seed_ref_variances(env: &Env, t: &Type) {
    fn go(
        env: &Env,
        t: &Type,
        seen: &mut PinnedNodeSet,
        seen_defs: &mut AHashSet<TypeDefId>,
    ) {
        if !seen.visit_part(t) {
            return;
        }
        ensure_sufficient(|| match t {
            Type::Ref(tr) => {
                if tr.resolved().is_none() {
                    let _ = t.seed_refs(env);
                }
                if let Some(def) = tr.resolved()
                    && !def.params().is_empty()
                {
                    if def.meets.get().is_none() {
                        let _ = variance::meets(env, &def);
                    }
                    if def.meets.get().is_none_or(|ms| ms.iter().any(|m| m.walk()))
                        && seen_defs.insert(def.def_key())
                    {
                        let _ = def.typ().seed_refs(env);
                    }
                }
                for p in tr.params.iter() {
                    go(env, p, seen, seen_defs);
                }
            }
            Type::Fn(ft) => ft.for_each_type(&mut |c| go(env, c, seen, seen_defs)),
            Type::TVar(tv) => {
                if let Some(b) = tv.binding()
                    && seen.insert_id(tv.cell_addr())
                {
                    go(env, &b, seen, seen_defs);
                }
            }
            Type::Scheme(_) | Type::Rigid(_) | Type::Param(_) | Type::Local(_) => (),
            other => other.for_each_child(&mut |c| go(env, c, seen, seen_defs)),
        })
    }
    let mut seen_defs: LPooled<AHashSet<TypeDefId>> = LPooled::take();
    go(env, t, &mut PinnedNodeSet::new(), &mut seen_defs);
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
            Type::Ref(r) if !r.params.is_empty() => match r.resolved() {
                Some(def) if def.params().len() == r.params.len() => {
                    let pols = ref_param_polarity(&def);
                    for (p, pol) in r.params.iter().zip(pols.into_iter()) {
                        if pol & POL_CO != 0 {
                            go(p, positive, out, seen);
                        }
                        if pol & POL_CONTRA != 0 {
                            go(p, !positive, out, seen);
                        }
                    }
                }
                _ => r.params.iter().for_each(|p| {
                    go(p, false, out, seen);
                    go(p, true, out, seen)
                }),
            },
            Type::Ref(_) => (),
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
        let select_ids = self.selects_since(mark);
        let mut after_kept = Cells::new();
        let mut after_newly: LPooled<AHashSet<usize>> = LPooled::take();
        if touched {
            let after_scheme =
                self.quantify_in(t, depth, &mut after_kept, Some(&mut after_newly));
            for v in after_scheme.iter() {
                scheme_vars.insert(v);
            }
        }
        if !scheme_vars.is_empty() {
            if touched {
                self.quantify_fed(
                    depth,
                    mark.cells,
                    &mut scheme_vars,
                    &mut after_kept,
                    Some(&mut after_newly),
                );
            }
            while self.quantify_selected(
                depth,
                &select_ids,
                &declared,
                &mut scheme_vars,
                &mut after_kept,
                &mut after_newly,
            ) {
                self.quantify_fed(
                    depth,
                    mark.cells,
                    &mut scheme_vars,
                    &mut after_kept,
                    Some(&mut after_newly),
                );
            }
        }
        if !after_newly.is_empty() {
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
                    after_newly.contains(&c.cell_addr())
                        || open_own(c, depth) && self.reaches_variable(c, &scheme_vars)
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
        for id in left_selects {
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
        seed_ref_variances(env, &t_final);
        let extra = self.close_reachable_above(env, &t_final, depth, &declared)?;
        for u in extra {
            if newly.insert(u.cell_addr()) {
                own.push(u);
            }
        }
        self.contract_passthrough(env, &t_final, &own, &newly, depth, mark);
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
    ) -> Result<SmallVec<[TVar; 4]>> {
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
        Ok(extra)
    }

    fn collect_pending_cells(
        &self,
        mark: ScopeMark,
        dead_inst_selects: &AHashSet<usize>,
        pending: &mut AHashSet<usize>,
    ) {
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
        for (a, b, scheme) in self.held[held_start..].iter() {
            if !*scheme {
                add_cells(a, pending);
                add_cells(b, pending);
            }
        }
        for (op, out, raised, _, _) in self.strips[strip_start..].iter() {
            add_cells(op, pending);
            add_cells(out, pending);
            if let Some(r) = raised {
                add_cells(r, pending);
            }
        }
        for &id in self.selects_since(mark).iter() {
            if !dead_inst_selects.contains(&id) {
                for w in self.selects[id].waiting.iter() {
                    add_cells(w, pending);
                }
            }
        }
    }

    // CR claude for claude: [structure/medium] This one function is 3,541 lines, up
    // from 1,475 on 02006be5a and 372 on b30e3195f, in nine passes that share about
    // twenty tables and rebuild the graph between them. It is an optimization: with it
    // off, the repros of (rev1228-20) are right. Two of its passes each cause that bug
    // alone, and finding which took a switch in every pass, since none can be run or
    // tested by itself. Give the graph a type of its own, with the merge of two cells
    // written once and the condition for it (what a select, a use or a waiting check
    // still reads) checked there; make each pass a method on it; and give each pass a
    // test that fails without it, or delete it. (rev1228-35)
    /// Contract internal scheme cells newly quantified by this closing scheme:
    /// collapse mutually-bounded SCCs into one cell, bypass single-in relays
    /// (forwarding bounds, movable uses and waiting checks onto the lower end),
    /// bind dead-end or covariant-only single-lower cells to their lower bound,
    /// and deduplicate identical uses, covariant compound uppers, and
    /// identical-inflow cells so layered inferred helpers stay O(1)/O(k).
    fn contract_passthrough(
        &mut self,
        env: &Env,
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
        // An instance select whose scrutinees and binders are all newly
        // quantified by this closing scheme is dead in `self.selects` (skipped
        // by `dead_arms` and unfixable at outer levels); its live routing lives
        // solely in `Use::Routed` / `Left::Waiting` on scheme cells.
        let select_ids = self.selects_since(mark);
        let mut dead_inst_selects: LPooled<AHashSet<usize>> = LPooled::take();
        let mut non_inst_scrutinees: LPooled<Vec<usize>> = LPooled::take();
        for &id in select_ids.iter() {
            if self.selects[id].instance {
                let all_own =
                    self.select_ins(id).iter().all(|v| newly.contains(&v.cell_addr()))
                        && self
                            .select_cells(id)
                            .iter()
                            .all(|v| newly.contains(&v.cell_addr()));
                if all_own {
                    dead_inst_selects.insert(id);
                }
            } else {
                let mut cs: SmallVec<[TVar; 4]> = SmallVec::new();
                for scr in self.selects[id].scrutinees.iter() {
                    cs.clear();
                    cells_of(scr, false, &mut cs);
                    for v in cs.iter() {
                        if let Some(&idx) = addr_to_idx.get(&v.cell_addr()) {
                            non_inst_scrutinees.push(idx);
                        }
                    }
                }
            }
        }
        let use_is_movable = |u: &Use, met: bool| -> bool {
            match u {
                Use::Routed(id, _) => dead_inst_selects.contains(id),
                Use::Select(_) | Use::Method { .. } => false,
                _ if met => false,
                Use::Field { .. }
                | Use::Index { .. }
                | Use::Element { .. }
                | Use::With { .. }
                | Use::Call { .. }
                | Use::Write { .. } => true,
            }
        };
        let pin_use_cells = |u: &Use, dst: &mut AHashSet<usize>| {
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
        };
        let pin_left_cells = |l: &Left, dst: &mut AHashSet<usize>| {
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
        // Cells that cannot even act as a merge representative for another
        // identical-inflow cell (`reads_type`, own declared variables, sinks,
        // twins, implicit throws, non-Closed facts).
        let mut no_merge_rep: LPooled<AHashSet<usize>> = LPooled::take();
        self.collect_pending_cells(mark, &dead_inst_selects, &mut hard_pinned);
        for &id in select_ids.iter() {
            if !dead_inst_selects.contains(&id) {
                for v in self.select_ins(id) {
                    hard_pinned.insert(v.cell_addr());
                }
                for v in self.select_cells(id) {
                    hard_pinned.insert(v.cell_addr());
                    no_merge_rep.insert(v.cell_addr());
                }
            }
        }
        for (a, b) in self.after.iter().chain(self.cycles.iter()) {
            hard_pinned.insert(a.cell_addr());
            hard_pinned.insert(b.cell_addr());
            no_merge_rep.insert(a.cell_addr());
            no_merge_rep.insert(b.cell_addr());
        }
        for (&(k, _, _), (v1, _, v2)) in self.twins.iter() {
            hard_pinned.insert(k);
            hard_pinned.insert(v1.cell_addr());
            hard_pinned.insert(v2.cell_addr());
            no_merge_rep.insert(k);
            no_merge_rep.insert(v1.cell_addr());
            no_merge_rep.insert(v2.cell_addr());
        }
        if let Some(closing) = &self.closing {
            hard_pinned.extend(closing.iter().copied());
            no_merge_rep.extend(closing.iter().copied());
        }
        if let Type::Fn(ft) = t
            && !ft.explicit_throws
            && let Type::TVar(tv) = &ft.throws
            && tv.name.starts_with('_')
            && !tv.is_bound()
        {
            hard_pinned.insert(tv.cell_addr());
            no_merge_rep.insert(tv.cell_addr());
        }
        for v in own_cells.iter() {
            let va = v.cell_addr();
            let pin_self = (!v.name.starts_with('_') && !copied(v))
                || reads_type(v)
                || v.peek(|c| {
                    (c.facts.bits() & !(crate::typ::tvar::CellFact::Closed as u8)) != 0
                        || c.solving
                            .as_ref()
                            .is_some_and(|k| !k.sinks.is_empty() || k.demanded || k.made)
                });
            if pin_self {
                hard_pinned.insert(va);
                no_merge_rep.insert(va);
            }
            for d in v.cell_declared().iter() {
                add_cells(d, &mut hard_pinned);
                add_cells(d, &mut no_merge_rep);
            }
            for (u, met, _) in uses(v).iter() {
                if !use_is_movable(u, *met) {
                    hard_pinned.insert(va);
                    pin_use_cells(u, &mut hard_pinned);
                    pin_use_cells(u, &mut no_merge_rep);
                }
            }
            for l in known(v, |k| k.left.clone()).iter() {
                match l {
                    Left::Held(_) => {
                        hard_pinned.insert(va);
                        no_merge_rep.insert(va);
                        pin_left_cells(l, &mut hard_pinned);
                        pin_left_cells(l, &mut no_merge_rep);
                    }
                    Left::Single(u) => {
                        hard_pinned.insert(u.cell_addr());
                        no_merge_rep.insert(u.cell_addr());
                    }
                    Left::Asked(a) => {
                        for p in a.1.iter() {
                            add_cells(p, &mut hard_pinned);
                            add_cells(p, &mut no_merge_rep);
                        }
                    }
                    Left::Compared(_) | Left::Waiting(..) => (),
                }
            }
            for s in known(v, |k| k.sinks.clone()).iter() {
                hard_pinned.insert(s.cell_addr());
                no_merge_rep.insert(s.cell_addr());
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
                add_cells(l, &mut no_merge_rep);
            }
            for u_ty in v.cell_above().iter() {
                add_cells(u_ty, &mut hard_pinned);
                add_cells(u_ty, &mut no_merge_rep);
            }
            for (u, _, _) in uses(v).iter() {
                pin_use_cells(u, &mut hard_pinned);
                pin_use_cells(u, &mut no_merge_rep);
            }
            for l in known(v, |k| k.left.clone()).iter() {
                pin_left_cells(l, &mut hard_pinned);
                pin_left_cells(l, &mut no_merge_rep);
            }
            for f in feeders(v).iter() {
                hard_pinned.insert(f.cell_addr());
                no_merge_rep.insert(f.cell_addr());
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
                Type::Ref(tr) if !tr.params.is_empty() => {
                    if !seen.visit_part(&cur, pol) {
                        return;
                    }
                    match tr.resolved() {
                        Some(def) if def.params().len() == tr.params.len() => {
                            let pols = ref_param_polarity(&def);
                            for (p, rp) in tr.params.iter().zip(pols.into_iter()) {
                                let pp = match (rp & POL_CO != 0, rp & POL_CONTRA != 0) {
                                    (true, true) => Polarity::Inv,
                                    (true, false) | (false, false) => pol,
                                    (false, true) => pol.flip(),
                                };
                                walk_polarity(p, pp, sig, non_pos, seen);
                            }
                        }
                        _ => {
                            for p in tr.params.iter() {
                                walk_polarity(p, Polarity::Inv, sig, non_pos, seen);
                            }
                        }
                    }
                }
                Type::Ref(_) => (),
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
        let mut seen_pol = PinnedKeySet::new();
        {
            let mut sig_opt = Some(&mut *sig_cells);
            walk_polarity(
                t,
                Polarity::Pos,
                &mut sig_opt,
                &mut non_pos_cells,
                &mut seen_pol,
            );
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
        let walk_lowers = |non_pos_cells: &mut AHashSet<usize>,
                           seen: &mut PinnedKeySet<Polarity>,
                           follow_bare_inv: bool| {
            let mut no_sig: Option<&mut AHashSet<usize>> = None;
            loop {
                let before = non_pos_cells.len();
                for v in own_cells.iter() {
                    let pol = match non_pos_cells.contains(&v.cell_addr()) {
                        true => Polarity::Inv,
                        false => Polarity::Pos,
                    };
                    for l in v.cell_lower().iter() {
                        if (follow_bare_inv && pol != Polarity::Pos)
                            || !matches!(l, Type::TVar(u) if !u.is_bound())
                        {
                            walk_polarity(l, pol, &mut no_sig, non_pos_cells, seen);
                        }
                    }
                }
                if non_pos_cells.len() == before {
                    break;
                }
            }
        };
        walk_lowers(&mut non_pos_cells, &mut seen_pol, true);
        // Snapshot cells occurring in negative/invariant positions of `t` or
        // any `cell_lower()` before compound upper bounds widen `non_pos_cells`.
        let mut sig_neg_cells: LPooled<AHashSet<usize>> =
            non_pos_cells.iter().copied().collect();
        {
            let mut no_sig: Option<&mut AHashSet<usize>> = None;
            for v in own_cells.iter() {
                for u_ty in v.cell_upper().iter() {
                    if !matches!(u_ty, Type::TVar(u) if !u.is_bound()) {
                        walk_polarity(
                            u_ty,
                            Polarity::Inv,
                            &mut no_sig,
                            &mut non_pos_cells,
                            &mut seen_pol,
                        );
                    }
                }
            }
            walk_lowers(&mut non_pos_cells, &mut seen_pol, false);
        }

        struct TyDedup<const N: usize> {
            items: SmallVec<[Type; N]>,
            bare: Option<LPooled<AHashSet<usize>>>,
            non_bare: SmallVec<[usize; 4]>,
        }
        impl<const N: usize> TyDedup<N> {
            fn with_capacity(cap: usize) -> Self {
                Self {
                    items: SmallVec::with_capacity(cap),
                    bare: None,
                    non_bare: SmallVec::new(),
                }
            }
            fn push(&mut self, t: Type) {
                if let Type::TVar(u) = &t
                    && !u.is_bound()
                {
                    let addr = u.cell_addr();
                    if let Some(set) = self.bare.as_mut() {
                        if set.insert(addr) {
                            self.items.push(t);
                        }
                    } else if self.items.len() >= 8 {
                        let mut set: LPooled<AHashSet<usize>> = LPooled::take();
                        for x in self.items.iter() {
                            if let Type::TVar(w) = x
                                && !w.is_bound()
                            {
                                set.insert(w.cell_addr());
                            }
                        }
                        if set.insert(addr) {
                            self.items.push(t);
                        }
                        self.bare = Some(set);
                    } else if !self.items.iter().any(
                        |x| matches!(x, Type::TVar(w) if !w.is_bound() && w.cell_addr() == addr),
                    ) {
                        self.items.push(t);
                    }
                } else if !self
                    .non_bare
                    .iter()
                    .any(|&idx| strictly_identical(&self.items[idx], &t))
                {
                    self.non_bare.push(self.items.len());
                    self.items.push(t);
                }
            }
            fn into_vec(self) -> SmallVec<[Type; N]> {
                self.items
            }
        }
        struct VarDedup {
            items: SmallVec<[TVar; 1]>,
            addrs: Option<LPooled<AHashSet<usize>>>,
        }
        impl VarDedup {
            fn with_capacity(cap: usize) -> Self {
                Self { items: SmallVec::with_capacity(cap), addrs: None }
            }
            fn push(&mut self, v: TVar) {
                let va = v.cell_addr();
                if let Some(set) = self.addrs.as_mut() {
                    if set.insert(va) {
                        self.items.push(v);
                    }
                } else if self.items.len() >= 8 {
                    let mut set: LPooled<AHashSet<usize>> = LPooled::take();
                    for x in self.items.iter() {
                        set.insert(x.cell_addr());
                    }
                    if set.insert(va) {
                        self.items.push(v);
                    }
                    self.addrs = Some(set);
                } else if !self.items.iter().any(|x| x.cell_addr() == va) {
                    self.items.push(v);
                }
            }
            fn into_vec(self) -> SmallVec<[TVar; 1]> {
                self.items
            }
        }
        fn occurs_in_ty(t: &Type, target: usize) -> bool {
            let mut cs: SmallVec<[TVar; 4]> = SmallVec::new();
            cells_of(t, true, &mut cs);
            cs.iter().any(|c| c.cell_addr() == target)
        }
        fn resolve_var(v: &TVar) -> Option<TVar> {
            let mut cur = v.clone();
            let mut changed = false;
            let mut steps = 0;
            while steps < 64 {
                match cur.binding() {
                    Some(Type::TVar(ref next)) if !next.same_cell(&cur) => {
                        cur = next.clone();
                        changed = true;
                        steps += 1;
                    }
                    _ => break,
                }
            }
            changed.then_some(cur)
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
        fn match_pats(
            p1: &Pat,
            p2: &Pat,
            pairs: &mut SmallVec<[(TVar, TVar); 4]>,
        ) -> bool {
            let bind_opt =
                |v1: &Option<TVar>,
                 v2: &Option<TVar>,
                 pairs: &mut SmallVec<[(TVar, TVar); 4]>| match (v1, v2) {
                    (None, None) => true,
                    (Some(a), Some(b)) => {
                        pairs.push((a.clone(), b.clone()));
                        true
                    }
                    _ => false,
                };
            ensure_sufficient(|| match (p1, p2) {
                (Pat::Any(a), Pat::Any(b)) => bind_opt(a, b, pairs),
                (Pat::Bool(a, x), Pat::Bool(b, y)) => x == y && bind_opt(a, b, pairs),
                (Pat::Test(t1, s1), Pat::Test(t2, s2)) => {
                    strictly_identical(t1, t2) && match_pats(s1, s2, pairs)
                }
                (Pat::Lit(t1, w1), Pat::Lit(t2, w2)) => {
                    w1 == w2 && strictly_identical(t1, t2)
                }
                (Pat::LitVal(t1, v1), Pat::LitVal(t2, v2)) => {
                    v1 == v2 && strictly_identical(t1, t2)
                }
                (Pat::Tuple(a, ps1), Pat::Tuple(b, ps2)) => {
                    ps1.len() == ps2.len()
                        && bind_opt(a, b, pairs)
                        && ps1
                            .iter()
                            .zip(ps2.iter())
                            .all(|(x, y)| match_pats(x, y, pairs))
                }
                (Pat::Variant(a, t1, ps1), Pat::Variant(b, t2, ps2)) => {
                    t1 == t2
                        && ps1.len() == ps2.len()
                        && bind_opt(a, b, pairs)
                        && ps1
                            .iter()
                            .zip(ps2.iter())
                            .all(|(x, y)| match_pats(x, y, pairs))
                }
                (Pat::Struct(a, fs1, e1), Pat::Struct(b, fs2, e2)) => {
                    e1 == e2
                        && fs1.len() == fs2.len()
                        && bind_opt(a, b, pairs)
                        && fs1
                            .iter()
                            .zip(fs2.iter())
                            .all(|((n1, x), (n2, y))| n1 == n2 && match_pats(x, y, pairs))
                }
                (
                    Pat::Elems { all: a1, list: l1, elems: e1, open: o1 },
                    Pat::Elems { all: a2, list: l2, elems: e2, open: o2 },
                ) => {
                    l1 == l2
                        && e1.len() == e2.len()
                        && bind_opt(a1, a2, pairs)
                        && match (o1, o2) {
                            (None, None) => true,
                            (Some(x), Some(y)) => bind_opt(x, y, pairs),
                            _ => false,
                        }
                        && e1.iter().zip(e2.iter()).all(|(x, y)| match_pats(x, y, pairs))
                }
                (
                    Pat::ElemsPrefix { all: a1, list: l1, elems: e1, tail: t1 },
                    Pat::ElemsPrefix { all: a2, list: l2, elems: e2, tail: t2 },
                ) => {
                    l1 == l2
                        && e1.len() == e2.len()
                        && bind_opt(a1, a2, pairs)
                        && bind_opt(t1, t2, pairs)
                        && e1.iter().zip(e2.iter()).all(|(x, y)| match_pats(x, y, pairs))
                }
                (
                    Pat::ElemsSuffix { all: a1, list: l1, head: h1, elems: e1 },
                    Pat::ElemsSuffix { all: a2, list: l2, head: h2, elems: e2 },
                ) => {
                    l1 == l2
                        && e1.len() == e2.len()
                        && bind_opt(a1, a2, pairs)
                        && bind_opt(h1, h2, pairs)
                        && e1.iter().zip(e2.iter()).all(|(x, y)| match_pats(x, y, pairs))
                }
                (Pat::Or(ps1), Pat::Or(ps2)) => {
                    ps1.len() == ps2.len()
                        && ps1
                            .iter()
                            .zip(ps2.iter())
                            .all(|(x, y)| match_pats(x, y, pairs))
                }
                (Pat::Abs(a, id1, s1), Pat::Abs(b, id2, s2)) => {
                    id1 == id2 && bind_opt(a, b, pairs) && match_pats(s1, s2, pairs)
                }
                (Pat::Whole(a, s1), Pat::Whole(b, s2)) => {
                    pairs.push((a.clone(), b.clone()));
                    match_pats(s1, s2, pairs)
                }
                _ => false,
            })
        }
        fn match_templates(
            t1: &Template,
            t2: &Template,
            pairs: &mut SmallVec<[(TVar, TVar); 4]>,
        ) -> bool {
            let (a1, at1, lp1) = t1.parts();
            let (a2, at2, lp2) = t2.parts();
            at1 == at2
                && lp1 == lp2
                && a1.len() == a2.len()
                && a1.iter().zip(a2.iter()).all(|(x, y)| {
                    x.guarded == y.guarded && match_pats(&x.pat, &y.pat, pairs)
                })
        }
        fn same_template_exact(t1: &Template, t2: &Template) -> bool {
            let mut pairs: SmallVec<[(TVar, TVar); 4]> = SmallVec::new();
            match_templates(t1, t2, &mut pairs)
                && pairs.iter().all(|(a, b)| a.same_cell(b))
        }
        fn same_use_scheme(
            a: &Use,
            ma: bool,
            b: &Use,
            mb: bool,
            dead_inst: &AHashSet<usize>,
        ) -> bool {
            if ma != mb {
                return false;
            }
            match (a, b) {
                (
                    Use::Field { field: f0, out: o0, write: w0 },
                    Use::Field { field: f1, out: o1, write: w1 },
                ) => f0 == f1 && w0 == w1 && strictly_identical(o0, o1),
                (
                    Use::Index { i: i0, out: o0, write: w0, from: m0 },
                    Use::Index { i: i1, out: o1, write: w1, from: m1 },
                ) => i0 == i1 && w0 == w1 && m0 == m1 && strictly_identical(o0, o1),
                (Use::Element { out: o0 }, Use::Element { out: o1 }) => {
                    strictly_identical(o0, o1)
                }
                (
                    Use::Call { args: a0, out: o0, throws: t0 },
                    Use::Call { args: a1, out: o1, throws: t1 },
                ) => {
                    strictly_identical(o0, o1)
                        && strictly_identical(t0, t1)
                        && a0.len() == a1.len()
                        && a0.iter().zip(a1.iter()).all(|((l0, x0), (l1, x1))| {
                            l0 == l1 && strictly_identical(x0, x1)
                        })
                }
                (
                    Use::With { fields: f0, out: o0 },
                    Use::With { fields: f1, out: o1 },
                ) => {
                    strictly_identical(o0, o1)
                        && f0.len() == f1.len()
                        && f0.iter().zip(f1.iter()).all(|((n0, x0), (n1, x1))| {
                            n0 == n1 && strictly_identical(x0, x1)
                        })
                }
                (Use::Write { value: v0 }, Use::Write { value: v1 }) => {
                    strictly_identical(v0, v1)
                }
                (Use::Select(i0), Use::Select(i1)) => i0 == i1,
                (Use::Routed(i0, t0), Use::Routed(i1, t1)) => {
                    i0 == i1
                        || ((dead_inst.contains(i0) || dead_inst.contains(i1))
                            && same_template_exact(t0, t1))
                }
                (
                    Use::Method {
                        method: m0,
                        typings: tps0,
                        receiver: r0,
                        at: at0,
                        args: a0,
                        out: o0,
                        throws: t0,
                        ..
                    },
                    Use::Method {
                        method: m1,
                        typings: tps1,
                        receiver: r1,
                        at: at1,
                        args: a1,
                        out: o1,
                        throws: t1,
                        ..
                    },
                ) => {
                    m0 == m1
                        && r0 == r1
                        && at0 == at1
                        && tps0.len() == tps1.len()
                        && tps0
                            .iter()
                            .zip(tps1.iter())
                            .all(|(x, y)| strictly_identical(x, y))
                        && strictly_identical(o0, o1)
                        && strictly_identical(t0, t1)
                        && a0.len() == a1.len()
                        && a0.iter().zip(a1.iter()).all(|((l0, x0), (l1, x1))| {
                            l0 == l1 && strictly_identical(x0, x1)
                        })
                }
                _ => false,
            }
        }
        fn same_left_scheme(a: &Left, b: &Left) -> bool {
            match (a, b) {
                (Left::Held(p), Left::Held(q)) => {
                    Arc::ptr_eq(p, q)
                        || (strictly_identical(&p.0, &q.0)
                            && strictly_identical(&p.1, &q.1))
                }
                (Left::Compared(p), Left::Compared(q)) => {
                    Arc::ptr_eq(p, q)
                        || (p.2 == q.2
                            && ((strictly_identical(&p.0, &q.0)
                                && strictly_identical(&p.1, &q.1))
                                || (strictly_identical(&p.0, &q.1)
                                    && strictly_identical(&p.1, &q.0))))
                }
                (Left::Asked(p), Left::Asked(q)) => {
                    Arc::ptr_eq(p, q)
                        || (strictly_identical(&p.0, &q.0)
                            && p.1.len() == q.1.len()
                            && p.1
                                .iter()
                                .zip(q.1.iter())
                                .all(|(x, y)| strictly_identical(x, y)))
                }
                (Left::Single(u), Left::Single(w)) => u.same_cell(w),
                (Left::Waiting(t1, w1), Left::Waiting(t2, w2)) => {
                    strictly_identical(w1, w2)
                        && (Arc::ptr_eq(t1, t2) || same_template_exact(t1, t2))
                }
                _ => false,
            }
        }
        fn resolve_use(
            u: &Use,
            memo: &mut PinnedNodeMap<Option<Type>>,
            visiting: &mut SmallVec<[usize; 8]>,
        ) -> Option<Use> {
            match u {
                Use::Field { field, out, write } => {
                    let no = resolve_bound_ty(out, memo, visiting)?;
                    Some(Use::Field { field: field.clone(), out: no, write: *write })
                }
                Use::Index { i, out, write, from } => {
                    let no = resolve_bound_ty(out, memo, visiting)?;
                    Some(Use::Index { i: *i, out: no, write: *write, from: from.clone() })
                }
                Use::Element { out } => {
                    let no = resolve_bound_ty(out, memo, visiting)?;
                    Some(Use::Element { out: no })
                }
                Use::Write { value } => {
                    let nv = resolve_bound_ty(value, memo, visiting)?;
                    Some(Use::Write { value: nv })
                }
                Use::With { fields, out } => {
                    let no = resolve_bound_ty(out, memo, visiting);
                    let mut changed = no.is_some();
                    let mut nf: SmallVec<[(ArcStr, Type); 2]> =
                        SmallVec::with_capacity(fields.len());
                    for (n, t) in fields.iter() {
                        match resolve_bound_ty(t, memo, visiting) {
                            Some(nt) => {
                                changed = true;
                                nf.push((n.clone(), nt));
                            }
                            None => nf.push((n.clone(), t.clone())),
                        }
                    }
                    changed.then(|| Use::With {
                        fields: nf,
                        out: no.unwrap_or_else(|| out.clone()),
                    })
                }
                Use::Call { args, out, throws } => {
                    let no = resolve_bound_ty(out, memo, visiting);
                    let nt = resolve_bound_ty(throws, memo, visiting);
                    let mut changed = no.is_some() || nt.is_some();
                    let mut na: SmallVec<[super::Arg; 4]> =
                        SmallVec::with_capacity(args.len());
                    for (l, t) in args.iter() {
                        match resolve_bound_ty(t, memo, visiting) {
                            Some(nt) => {
                                changed = true;
                                na.push((l.clone(), nt));
                            }
                            None => na.push((l.clone(), t.clone())),
                        }
                    }
                    changed.then(|| Use::Call {
                        args: na,
                        out: no.unwrap_or_else(|| out.clone()),
                        throws: nt.unwrap_or_else(|| throws.clone()),
                    })
                }
                Use::Routed(id, of) => {
                    let nt = of.map_vars_cow(
                        &mut (memo, visiting),
                        &mut |(m, v), ty| resolve_bound_ty(ty, m, v),
                        &mut |_, v| resolve_var(v),
                    )?;
                    Some(Use::Routed(*id, Arc::new(nt)))
                }
                Use::Select(_) | Use::Method { .. } => None,
            }
        }
        fn resolve_left(
            l: &Left,
            memo: &mut PinnedNodeMap<Option<Type>>,
            visiting: &mut SmallVec<[usize; 8]>,
        ) -> Option<Left> {
            match l {
                Left::Held(p) => {
                    let na = resolve_bound_ty(&p.0, memo, visiting);
                    let nb = resolve_bound_ty(&p.1, memo, visiting);
                    (na.is_some() || nb.is_some()).then(|| {
                        Left::Held(Arc::new((
                            na.unwrap_or_else(|| p.0.clone()),
                            nb.unwrap_or_else(|| p.1.clone()),
                        )))
                    })
                }
                Left::Compared(p) => {
                    let na = resolve_bound_ty(&p.0, memo, visiting);
                    let nb = resolve_bound_ty(&p.1, memo, visiting);
                    (na.is_some() || nb.is_some()).then(|| {
                        Left::Compared(Arc::new((
                            na.unwrap_or_else(|| p.0.clone()),
                            nb.unwrap_or_else(|| p.1.clone()),
                            p.2,
                        )))
                    })
                }
                Left::Asked(a) => {
                    let nt = resolve_bound_ty(&a.0, memo, visiting);
                    let mut changed = nt.is_some();
                    let mut nps: SmallVec<[Type; 1]> = SmallVec::with_capacity(a.1.len());
                    for p in a.1.iter() {
                        match resolve_bound_ty(p, memo, visiting) {
                            Some(np) => {
                                changed = true;
                                nps.push(np);
                            }
                            None => nps.push(p.clone()),
                        }
                    }
                    changed.then(|| {
                        Left::Asked(Arc::new(Asked(
                            nt.unwrap_or_else(|| a.0.clone()),
                            nps,
                            a.2.clone(),
                        )))
                    })
                }
                Left::Single(u) => resolve_var(u).map(Left::Single),
                Left::Waiting(of, w) => {
                    let nt = of.map_vars_cow(
                        &mut (&mut *memo, &mut *visiting),
                        &mut |(m, v), ty| resolve_bound_ty(ty, m, v),
                        &mut |_, v| resolve_var(v),
                    );
                    let nw = resolve_bound_ty(w, memo, visiting);
                    (nt.is_some() || nw.is_some()).then(|| {
                        Left::Waiting(
                            nt.map(Arc::new).unwrap_or_else(|| of.clone()),
                            nw.unwrap_or_else(|| w.clone()),
                        )
                    })
                }
            }
        }
        fn match_covariant_upper(
            u1: &Type,
            u2: &Type,
            pairs: &mut SmallVec<[(TVar, TVar); 4]>,
        ) -> bool {
            ensure_sufficient(|| match (u1, u2) {
                (Type::TVar(a), Type::TVar(b)) if !a.is_bound() && !b.is_bound() => {
                    if !a.same_cell(b) {
                        pairs.push((a.clone(), b.clone()));
                    }
                    true
                }
                (Type::Array(a), Type::Array(b))
                | (Type::List(a), Type::List(b))
                | (Type::Error(a), Type::Error(b))
                | (
                    Type::ByRef(Mutability::Shared, a),
                    Type::ByRef(Mutability::Shared, b),
                ) => match_covariant_upper(a, b, pairs),
                (Type::Map(m1), Type::Map(m2)) => {
                    match_covariant_upper(&m1.key, &m2.key, pairs)
                        && match_covariant_upper(&m1.value, &m2.value, pairs)
                }
                (Type::Tuple(a), Type::Tuple(b)) => {
                    a.len() == b.len()
                        && a.iter()
                            .zip(b.iter())
                            .all(|(x, y)| match_covariant_upper(x, y, pairs))
                }
                (Type::Struct(a), Type::Struct(b)) => {
                    a.len() == b.len()
                        && a.iter().zip(b.iter()).all(|((n1, x, _), (n2, y, _))| {
                            n1 == n2 && match_covariant_upper(x, y, pairs)
                        })
                }
                (Type::Variant(t1, a, _), Type::Variant(t2, b, _)) => {
                    t1 == t2
                        && a.len() == b.len()
                        && a.iter()
                            .zip(b.iter())
                            .all(|(x, y)| match_covariant_upper(x, y, pairs))
                }
                (Type::Ref(r1), Type::Ref(r2))
                    if r1.params.len() == r2.params.len()
                        && r1.def_key().is_some()
                        && r1.def_key() == r2.def_key() =>
                {
                    let Some(def) = r1.resolved() else { return false };
                    if def.params().len() != r1.params.len() {
                        return false;
                    }
                    let pols = ref_param_polarity(&def);
                    r1.params.iter().zip(r2.params.iter()).zip(pols.into_iter()).all(
                        |((p1, p2), pol)| {
                            strictly_identical(p1, p2)
                                || (pol == POL_CO && match_covariant_upper(p1, p2, pairs))
                        },
                    )
                }
                (a, b) => strictly_identical(a, b),
            })
        }
        fn upper_shape_key(t: &Type) -> Option<(u8, usize)> {
            match t {
                Type::Array(_) => Some((1, 1)),
                Type::List(_) => Some((2, 1)),
                Type::Error(_) => Some((3, 1)),
                Type::ByRef(Mutability::Shared, _) => Some((4, 1)),
                Type::Map(_) => Some((5, 2)),
                Type::Tuple(ts) => Some((6, ts.len())),
                Type::Struct(fs) => Some((7, fs.len())),
                Type::Variant(_, ts, _) => Some((8, ts.len())),
                Type::Ref(r) if !r.params.is_empty() => Some((9, r.params.len())),
                _ => None,
            }
        }
        let clear_and_bind = |m: &TVar, target: Type| {
            m.write_cell(|w| {
                w.lower.clear();
                w.above.set(std::iter::empty(), std::iter::empty());
                if let Some(k) = w.solving.as_mut() {
                    k.feeders.clear();
                    k.from.clear();
                    k.from_addrs = None;
                    k.uses.clear();
                    k.left.clear();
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
        let rewrite_from_map =
            |own_cells: &[TVar], active: &[bool], elim_to_a: &AHashMap<usize, usize>| {
                if elim_to_a.len() == 1 {
                    let (&ma, &ai) = elim_to_a.iter().next().unwrap();
                    let a = &own_cells[ai];
                    for (wi, w) in own_cells.iter().enumerate() {
                        if !active[wi] || w.cell_addr() == ma {
                            continue;
                        }
                        let wa = w.cell_addr();
                        w.write_cell(|c| {
                            if let Some(k) = c.solving.as_mut() {
                                k.replace_from(
                                    ma,
                                    (wa != a.cell_addr()).then(|| a.clone()),
                                );
                            }
                        });
                    }
                    return;
                }
                for (wi, w) in own_cells.iter().enumerate() {
                    if !active[wi] || elim_to_a.contains_key(&w.cell_addr()) {
                        continue;
                    }
                    let wa = w.cell_addr();
                    let touches = w.peek(|c| {
                        c.solving.as_ref().is_some_and(|k| {
                            k.from.iter().any(|f| elim_to_a.contains_key(&f.cell_addr()))
                        })
                    });
                    if !touches {
                        continue;
                    }
                    let old_from = known(w, |k| k.from.clone());
                    let mut nf = VarDedup::with_capacity(old_from.len());
                    for f in old_from {
                        if let Some(&ai) = elim_to_a.get(&f.cell_addr()) {
                            let a = &own_cells[ai];
                            if a.cell_addr() != wa {
                                nf.push(a.clone());
                            }
                        } else {
                            nf.push(f);
                        }
                    }
                    let nf = nf.into_vec();
                    w.write_cell(|c| {
                        if let Some(k) = c.solving.as_mut() {
                            k.from.clear();
                            k.from_addrs = None;
                            for f in nf {
                                k.push_from(f);
                            }
                        }
                    });
                }
            };

        let n = own_cells.len();
        let mut contracted: LPooled<Vec<TVar>> = LPooled::take();
        let mut adj: LPooled<Vec<SmallVec<[usize; 4]>>> = LPooled::take();
        let mut rev: LPooled<Vec<SmallVec<[usize; 4]>>> = LPooled::take();
        let mut active: LPooled<Vec<bool>> = LPooled::take();
        let mut has_non_var_lower: LPooled<Vec<bool>> = LPooled::take();
        let mut has_non_var_upper: LPooled<Vec<bool>> = LPooled::take();
        let mut in_compound: LPooled<AHashSet<(usize, usize)>> = LPooled::take();
        let mut implicit_inflow: LPooled<Vec<u32>> = LPooled::take();

        let rebuild_graph = |own_cells: &[TVar],
                             addr_to_idx: &AHashMap<usize, usize>,
                             active: &mut Vec<bool>,
                             adj: &mut Vec<SmallVec<[usize; 4]>>,
                             rev: &mut Vec<SmallVec<[usize; 4]>>,
                             has_non_var_lower: &mut Vec<bool>,
                             has_non_var_upper: &mut Vec<bool>,
                             in_compound: &mut AHashSet<(usize, usize)>,
                             implicit_inflow: &mut Vec<u32>| {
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
            in_compound.clear();
            implicit_inflow.clear();
            implicit_inflow.resize(own_cells.len(), 0);
            let mut seen_tmpls: LPooled<AHashSet<usize>> = LPooled::take();
            let mut cs: SmallVec<[TVar; 4]> = SmallVec::new();
            let mark_inflow =
                |ty: &Type, implicit_inflow: &mut [u32], cs: &mut SmallVec<[TVar; 4]>| {
                    cs.clear();
                    cells_of(ty, true, cs);
                    let mut local_seen: SmallVec<[usize; 4]> = SmallVec::new();
                    for c in cs.iter() {
                        if let Some(&ci) = addr_to_idx.get(&c.cell_addr())
                            && active[ci]
                            && !local_seen.contains(&ci)
                        {
                            local_seen.push(ci);
                            implicit_inflow[ci] = implicit_inflow[ci].saturating_add(1);
                        }
                    }
                };
            let mark_tmpl_binders =
                |of: &Arc<Template>,
                 seen_tmpls: &mut AHashSet<usize>,
                 implicit_inflow: &mut [u32],
                 cs: &mut SmallVec<[TVar; 4]>| {
                    if !seen_tmpls.insert(Arc::as_ptr(of) as usize) {
                        return;
                    }
                    cs.clear();
                    of.cells(cs);
                    let mut local_seen: SmallVec<[usize; 4]> = SmallVec::new();
                    for c in cs.iter() {
                        if let Some(&ci) = addr_to_idx.get(&c.cell_addr())
                            && active[ci]
                            && !local_seen.contains(&ci)
                        {
                            local_seen.push(ci);
                            implicit_inflow[ci] = implicit_inflow[ci].saturating_add(1);
                        }
                    }
                };
            for (i, v) in own_cells.iter().enumerate() {
                if !active[i] {
                    continue;
                }
                let va = v.cell_addr();
                for d in v.cell_declared().iter() {
                    if !d.is_tvar_free() {
                        cs.clear();
                        cells_of(d, true, &mut cs);
                        for c in cs.iter() {
                            in_compound.insert((va, c.cell_addr()));
                        }
                    }
                }
                for u_ty in v.cell_upper().iter() {
                    match u_ty {
                        Type::TVar(w) if !w.is_bound() => {
                            if let Some(&wi) = addr_to_idx.get(&w.cell_addr())
                                && active[wi]
                            {
                                if i != wi {
                                    adj[i].push(wi);
                                    rev[wi].push(i);
                                }
                            } else {
                                has_non_var_upper[i] = true;
                            }
                        }
                        t if t.is_tvar_free()
                            && !matches!(
                                t,
                                Type::Bound(Bound::Concrete | Bound::Function)
                            ) => {}
                        other => {
                            has_non_var_upper[i] = true;
                            cs.clear();
                            cells_of(other, true, &mut cs);
                            for c in cs.iter() {
                                in_compound.insert((va, c.cell_addr()));
                            }
                            mark_inflow(other, implicit_inflow, &mut cs);
                        }
                    }
                }
                for l in v.cell_lower().iter() {
                    match l {
                        Type::TVar(u) if !u.is_bound() => {
                            if let Some(&ui) = addr_to_idx.get(&u.cell_addr())
                                && active[ui]
                            {
                                if ui != i {
                                    adj[ui].push(i);
                                    rev[i].push(ui);
                                }
                            } else {
                                has_non_var_lower[i] = true;
                            }
                        }
                        other => {
                            has_non_var_lower[i] = true;
                            if !other.is_tvar_free() {
                                cs.clear();
                                cells_of(other, true, &mut cs);
                                for c in cs.iter() {
                                    in_compound.insert((va, c.cell_addr()));
                                }
                            }
                        }
                    }
                }
                for f in feeders(v).iter() {
                    if !f.is_bound() {
                        if let Some(&ui) = addr_to_idx.get(&f.cell_addr())
                            && active[ui]
                        {
                            if ui != i {
                                adj[ui].push(i);
                                rev[i].push(ui);
                            }
                        } else {
                            has_non_var_lower[i] = true;
                        }
                    }
                }
                let (v_uses, v_left) = known(v, |k| (k.uses.clone(), k.left.clone()));
                for (u, _, _) in v_uses.iter() {
                    match u {
                        Use::Field { out, .. }
                        | Use::Index { out, .. }
                        | Use::Element { out } => {
                            mark_inflow(out, implicit_inflow, &mut cs);
                        }
                        Use::With { fields, out } => {
                            mark_inflow(out, implicit_inflow, &mut cs);
                            for (_, ft) in fields.iter() {
                                let mut neg: SmallVec<[TVar; 8]> = SmallVec::new();
                                negative_cells(ft, true, &mut neg);
                                for c in neg {
                                    if let Some(&ci) = addr_to_idx.get(&c.cell_addr())
                                        && active[ci]
                                    {
                                        implicit_inflow[ci] =
                                            implicit_inflow[ci].saturating_add(2);
                                    }
                                }
                            }
                        }
                        Use::Call { args, out, throws }
                        | Use::Method { args, out, throws, .. } => {
                            mark_inflow(out, implicit_inflow, &mut cs);
                            mark_inflow(throws, implicit_inflow, &mut cs);
                            for (_, at) in args.iter() {
                                let mut neg: SmallVec<[TVar; 8]> = SmallVec::new();
                                negative_cells(at, true, &mut neg);
                                for c in neg {
                                    if let Some(&ci) = addr_to_idx.get(&c.cell_addr())
                                        && active[ci]
                                    {
                                        implicit_inflow[ci] =
                                            implicit_inflow[ci].saturating_add(2);
                                    }
                                }
                            }
                        }
                        Use::Write { value } => {
                            let mut neg: SmallVec<[TVar; 8]> = SmallVec::new();
                            negative_cells(value, true, &mut neg);
                            for c in neg {
                                if let Some(&ci) = addr_to_idx.get(&c.cell_addr())
                                    && active[ci]
                                {
                                    implicit_inflow[ci] =
                                        implicit_inflow[ci].saturating_add(2);
                                }
                            }
                        }
                        Use::Routed(_, of) => {
                            mark_tmpl_binders(
                                of,
                                &mut seen_tmpls,
                                implicit_inflow,
                                &mut cs,
                            );
                        }
                        Use::Select(_) => (),
                    }
                }
                for l in v_left.iter() {
                    match l {
                        Left::Waiting(of, _) => {
                            mark_tmpl_binders(
                                of,
                                &mut seen_tmpls,
                                implicit_inflow,
                                &mut cs,
                            );
                        }
                        Left::Held(p) => {
                            mark_inflow(&p.0, implicit_inflow, &mut cs);
                            mark_inflow(&p.1, implicit_inflow, &mut cs);
                        }
                        _ => (),
                    }
                }
            }
            for list in adj.iter_mut().chain(rev.iter_mut()) {
                if list.len() > 1 {
                    list.sort_unstable();
                    list.dedup();
                }
            }
        };

        let merge_cell_groups = |own_cells: &[TVar],
                                 active: &mut [bool],
                                 rep_members: &AHashMap<usize, SmallVec<[usize; 4]>>,
                                 elim_to_rep: &AHashMap<usize, usize>,
                                 sig_cells: &mut AHashSet<usize>,
                                 non_pos_cells: &mut AHashSet<usize>,
                                 sig_neg_cells: &mut AHashSet<usize>,
                                 dead_inst_selects: &AHashSet<usize>,
                                 contracted: &mut Vec<TVar>,
                                 merge_lowers: bool| {
            for (&rep_idx, elims) in rep_members.iter() {
                let rep = &own_cells[rep_idx];
                let rep_addr = rep.cell_addr();
                let mut decl = TyDedup::<2>::with_capacity(rep.cell_declared().len());
                for d in rep.cell_declared() {
                    decl.push(d);
                }
                let mut upper = TyDedup::<2>::with_capacity(rep.cell_upper().len());
                let mut lower = TyDedup::<1>::with_capacity(rep.cell_lower().len());
                let mut feds = VarDedup::with_capacity(feeders(rep).len());
                let mut froms = VarDedup::with_capacity(4);
                let mut m_uses: SmallVec<[(Use, bool, Option<super::Made>); 1]> =
                    SmallVec::new();
                let mut m_left: SmallVec<[Left; 0]> = SmallVec::new();
                let remap_ty = |t: Type| -> Option<Type> {
                    match &t {
                        Type::TVar(u) if !u.is_bound() => {
                            let target = elim_to_rep
                                .get(&u.cell_addr())
                                .map(|&ri| own_cells[ri].clone())
                                .unwrap_or_else(|| u.clone());
                            (target.cell_addr() != rep_addr).then(|| Type::TVar(target))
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
                    let va = v.cell_addr();
                    if idx != rep_idx {
                        if sig_cells.contains(&va) {
                            sig_cells.insert(rep_addr);
                        }
                        if non_pos_cells.contains(&va) {
                            non_pos_cells.insert(rep_addr);
                        }
                        if sig_neg_cells.contains(&va) {
                            sig_neg_cells.insert(rep_addr);
                        }
                        for d in v.cell_declared() {
                            decl.push(d);
                        }
                    }
                    for u_ty in v.cell_upper() {
                        if let Some(nt) = remap_ty(u_ty) {
                            upper.push(nt);
                        }
                    }
                    if idx == rep_idx || merge_lowers {
                        for l in v.cell_lower() {
                            if let Some(nt) = remap_ty(l) {
                                lower.push(nt);
                            }
                        }
                    }
                    let (vf, vfr, vu, vl) = v.peek(|c| match &c.solving {
                        Some(k) => (
                            k.feeders.clone(),
                            k.from.clone(),
                            k.uses.clone(),
                            k.left.clone(),
                        ),
                        None => (
                            SmallVec::new(),
                            SmallVec::new(),
                            SmallVec::new(),
                            SmallVec::new(),
                        ),
                    });
                    if idx == rep_idx || merge_lowers {
                        for f in vf {
                            if let Some(nf) = remap_var(f) {
                                feds.push(nf);
                            }
                        }
                    }
                    for fr in vfr {
                        if let Some(nfr) = remap_var(fr) {
                            froms.push(nfr);
                        }
                    }
                    for (u, met, made) in vu {
                        if !m_uses.iter().any(|(eu, em, _)| {
                            same_use_scheme(eu, *em, &u, met, dead_inst_selects)
                        }) {
                            m_uses.push((u, met, made));
                        }
                    }
                    for l in vl {
                        if !m_left.iter().any(|el| same_left_scheme(el, &l)) {
                            m_left.push(l);
                        }
                    }
                }
                let decl = decl.into_vec();
                let upper = upper.into_vec();
                let lower = lower.into_vec();
                let feds = feds.into_vec();
                let froms = froms.into_vec();
                rep.write_cell(|c| {
                    c.lower = lower;
                    c.above.set(decl, upper);
                    if !feds.is_empty()
                        || !froms.is_empty()
                        || !m_uses.is_empty()
                        || !m_left.is_empty()
                        || c.solving.is_some()
                    {
                        let k = c.solving.get_or_insert_default();
                        k.feeders = feds;
                        k.from.clear();
                        k.from_addrs = None;
                        for fr in froms {
                            k.push_from(fr);
                        }
                        k.uses = m_uses;
                        k.left = m_left;
                    }
                });
            }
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
                let touches_f =
                    w_feds.iter().any(|f| elim_to_rep.contains_key(&f.cell_addr()));
                let touches_fr =
                    w_from.iter().any(|f| elim_to_rep.contains_key(&f.cell_addr()));
                if !touches_u && !touches_l && !touches_f && !touches_fr {
                    continue;
                }
                let new_upper = touches_u.then(|| {
                    let mut out = TyDedup::<2>::with_capacity(w_upper.len());
                    for u in w_upper {
                        match &u {
                            Type::TVar(tv) if !tv.is_bound() => {
                                if let Some(&ri) = elim_to_rep.get(&tv.cell_addr()) {
                                    let r = &own_cells[ri];
                                    if r.cell_addr() != wa {
                                        out.push(Type::TVar(r.clone()));
                                    }
                                } else {
                                    out.push(u);
                                }
                            }
                            _ => out.push(u),
                        }
                    }
                    out.into_vec()
                });
                let new_lower = touches_l.then(|| {
                    let mut out = TyDedup::<1>::with_capacity(w_lower.len());
                    for l in w_lower {
                        match &l {
                            Type::TVar(tv) if !tv.is_bound() => {
                                if let Some(&ri) = elim_to_rep.get(&tv.cell_addr()) {
                                    let r = &own_cells[ri];
                                    if r.cell_addr() != wa {
                                        out.push(Type::TVar(r.clone()));
                                    }
                                } else {
                                    out.push(l);
                                }
                            }
                            _ => out.push(l),
                        }
                    }
                    out.into_vec()
                });
                let new_feds = touches_f.then(|| {
                    let mut out = VarDedup::with_capacity(w_feds.len());
                    for f in w_feds {
                        if let Some(&ri) = elim_to_rep.get(&f.cell_addr()) {
                            let r = &own_cells[ri];
                            if r.cell_addr() != wa {
                                out.push(r.clone());
                            }
                        } else {
                            out.push(f);
                        }
                    }
                    out.into_vec()
                });
                let new_from = touches_fr.then(|| {
                    let mut out = VarDedup::with_capacity(w_from.len());
                    for f in w_from {
                        if let Some(&ri) = elim_to_rep.get(&f.cell_addr()) {
                            let r = &own_cells[ri];
                            if r.cell_addr() != wa {
                                out.push(r.clone());
                            }
                        } else {
                            out.push(f);
                        }
                    }
                    out.into_vec()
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
            for (&rep_idx, elims) in rep_members.iter() {
                let rep = &own_cells[rep_idx];
                for &ei in elims.iter() {
                    let m = &own_cells[ei];
                    clear_and_bind(m, Type::TVar(rep.clone()));
                    contracted.push(m.clone());
                    active[ei] = false;
                }
            }
        };

        let mut pass_changed = true;
        let mut did_pass4_once = false;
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
                &mut in_compound,
                &mut implicit_inflow,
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
                    merge_cell_groups(
                        &own_cells,
                        &mut active,
                        &rep_members,
                        &elim_to_rep,
                        &mut sig_cells,
                        &mut non_pos_cells,
                        &mut sig_neg_cells,
                        &dead_inst_selects,
                        &mut contracted,
                        true,
                    );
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
                &mut in_compound,
                &mut implicit_inflow,
            );
            let mut squeezed_by_prim: SmallVec<
                [(netidx_value::Typ, SmallVec<[usize; 4]>); 2],
            > = SmallVec::new();
            for i in 0..n {
                if !active[i]
                    || has_non_var_upper[i]
                    || !rev[i].is_empty()
                    || implicit_inflow[i] > 0
                {
                    continue;
                }
                let v = &own_cells[i];
                let va = v.cell_addr();
                if v.is_bound()
                    || !v.name.starts_with('_')
                    || hard_pinned.contains(&va)
                    || !feeders(v).is_empty()
                    || known(v, |k| !k.uses.is_empty() || !k.left.is_empty())
                {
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
                        && implicit_inflow[w] == 0
                        && !cell.is_bound()
                        && !hard_pinned.contains(&wa)
                        && !non_pos_cells.contains(&wa)
                        && !has_non_var_upper[w]
                        && known(cell, |k| k.uses.is_empty() && k.left.is_empty())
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
                                if let Some(k) = c.solving.as_mut()
                                    && !k.from.is_empty()
                                {
                                    let any = k
                                        .from
                                        .iter()
                                        .any(|f| good_addrs.contains(&f.cell_addr()));
                                    if any {
                                        k.from.retain(|f| {
                                            !good_addrs.contains(&f.cell_addr())
                                        });
                                        k.from_addrs = None;
                                    }
                                }
                            });
                        }
                    }
                }
            }

            // Pass 2: Batched contraction of single-in relays / pure forward
            // cells `a <= m`, moving declared bounds, upper bounds, movable
            // uses, and waiting checks onto `a` while rebuilding each touched
            // endpoint at most once per pass (O(n + E)).
            rebuild_graph(
                &own_cells,
                &addr_to_idx,
                &mut active,
                &mut adj,
                &mut rev,
                &mut has_non_var_lower,
                &mut has_non_var_upper,
                &mut in_compound,
                &mut implicit_inflow,
            );
            {
                let mut batch: LPooled<Vec<(usize, usize)>> = LPooled::take();
                let mut batch_elim: LPooled<AHashSet<usize>> = LPooled::take();
                let mut batch_endpoint: LPooled<AHashSet<usize>> = LPooled::take();
                for i in 0..n {
                    if !active[i] || rev[i].len() != 1 || implicit_inflow[i] > 0 {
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
                    let ai = rev[i][0];
                    if ai == i || !active[ai] || own_cells[ai].is_bound() {
                        continue;
                    }
                    if batch_endpoint.contains(&i)
                        || batch_elim.contains(&ai)
                        || adj[i].iter().any(|&bi| {
                            bi == ai
                                || !active[bi]
                                || own_cells[bi].is_bound()
                                || batch_elim.contains(&bi)
                        })
                    {
                        continue;
                    }
                    let a = &own_cells[ai];
                    if (!m.name.starts_with('_') && a.name.starts_with('_'))
                        || (reads_type(a) && !m.cell_declared().is_empty())
                    {
                        continue;
                    }
                    let aa = a.cell_addr();
                    let from_ok = m.peek(|c| match &c.solving {
                        Some(k) => {
                            k.from.iter().all(|f| f.is_bound() || f.cell_addr() == aa)
                        }
                        None => true,
                    });
                    if !from_ok || in_compound.contains(&(aa, ma)) {
                        continue;
                    }
                    let (m_uses, m_left) = known(m, |k| (k.uses.clone(), k.left.clone()));
                    let has_extra =
                        has_non_var_upper[i] || !m_uses.is_empty() || !m_left.is_empty();
                    let eligible = if !has_extra {
                        adj[i].len() <= 1
                            && (!has_non_var_lower[i] || lowers_covered_by(m, a))
                    } else {
                        !has_non_var_lower[i]
                            && !in_compound.contains(&(ma, ma))
                            && m_uses.iter().all(|(u, met, _)| use_is_movable(u, *met))
                            && m_left.iter().all(|l| !matches!(l, Left::Held(_)))
                            && m.cell_upper().iter().all(|u| {
                                matches!(u, Type::TVar(tv) if !tv.is_bound())
                                    || !occurs_in_ty(u, ma)
                            })
                    };
                    if !eligible {
                        continue;
                    }
                    batch.push((i, ai));
                    batch_elim.insert(i);
                    batch_endpoint.insert(ai);
                    for &bi in adj[i].iter() {
                        batch_endpoint.insert(bi);
                    }
                }
                if !batch.is_empty() {
                    let mut elim_by_a: LPooled<AHashMap<usize, SmallVec<[usize; 4]>>> =
                        LPooled::take();
                    let mut elim_to_idx: LPooled<AHashMap<usize, usize>> =
                        LPooled::take();
                    let mut elim_to_a: LPooled<AHashMap<usize, usize>> = LPooled::take();
                    let mut touched_b: LPooled<AHashSet<usize>> = LPooled::take();
                    for &(mi, ai) in batch.iter() {
                        let ma = own_cells[mi].cell_addr();
                        elim_by_a.entry(ai).or_default().push(mi);
                        elim_to_idx.insert(ma, mi);
                        elim_to_a.insert(ma, ai);
                        for &bi in adj[mi].iter() {
                            touched_b.insert(bi);
                        }
                    }
                    let mut a_had_edge: LPooled<AHashSet<usize>> = LPooled::take();
                    let mut b_had_edge: LPooled<AHashSet<(usize, usize)>> =
                        LPooled::take();
                    for (&ai, mis) in elim_by_a.iter() {
                        let a = &own_cells[ai];
                        let a_decl_orig = a.cell_declared();
                        let a_upper_orig = a.cell_upper();
                        let mut a_decl = TyDedup::<2>::with_capacity(a_decl_orig.len());
                        for d in a_decl_orig {
                            a_decl.push(d);
                        }
                        let mut new_upper =
                            TyDedup::<2>::with_capacity(a_upper_orig.len() + mis.len());
                        for u in a_upper_orig {
                            if let Type::TVar(tv) = &u
                                && !tv.is_bound()
                                && let Some(&mi) = elim_to_idx.get(&tv.cell_addr())
                            {
                                a_had_edge.insert(tv.cell_addr());
                                for &bi in adj[mi].iter() {
                                    new_upper.push(Type::TVar(own_cells[bi].clone()));
                                }
                            } else {
                                new_upper.push(u);
                            }
                        }
                        let (mut a_uses, mut a_left) =
                            known(a, |k| (k.uses.clone(), k.left.clone()));
                        let mut pushed_ul = false;
                        for &mi in mis.iter() {
                            let m = &own_cells[mi];
                            for d in m.cell_declared() {
                                a_decl.push(d);
                            }
                            for u in m.cell_upper() {
                                let is_adj_var = match &u {
                                    Type::TVar(tv) if !tv.is_bound() => addr_to_idx
                                        .get(&tv.cell_addr())
                                        .is_some_and(|bi| adj[mi].contains(bi)),
                                    _ => false,
                                };
                                if !is_adj_var {
                                    new_upper.push(u);
                                }
                            }
                            let (mu, ml) = known(m, |k| (k.uses.clone(), k.left.clone()));
                            for (u, met, made) in mu {
                                if !a_uses.iter().any(|(eu, em, _)| {
                                    same_use_scheme(eu, *em, &u, met, &dead_inst_selects)
                                }) {
                                    a_uses.push((u, met, made));
                                    pushed_ul = true;
                                }
                            }
                            for l in ml {
                                if !a_left.iter().any(|el| same_left_scheme(el, &l)) {
                                    a_left.push(l);
                                    pushed_ul = true;
                                }
                            }
                        }
                        let a_decl = a_decl.into_vec();
                        let new_upper = new_upper.into_vec();
                        a.write_cell(|c| {
                            c.above.set(a_decl, new_upper);
                            if pushed_ul {
                                let k = c.solving.get_or_insert_default();
                                k.uses = a_uses;
                                k.left = a_left;
                            }
                        });
                    }
                    for &bi in touched_b.iter() {
                        let b = &own_cells[bi];
                        let b_lower = b.cell_lower();
                        let b_feeders = feeders(b);
                        let touches_l = b_lower.iter().any(|l| {
                            matches!(l, Type::TVar(tv) if !tv.is_bound() && elim_to_a.contains_key(&tv.cell_addr()))
                        });
                        let touches_f = b_feeders
                            .iter()
                            .any(|f| elim_to_a.contains_key(&f.cell_addr()));
                        let new_lower = touches_l.then(|| {
                            let mut out = TyDedup::<1>::with_capacity(b_lower.len());
                            for l in b_lower {
                                if let Type::TVar(tv) = &l
                                    && !tv.is_bound()
                                    && let Some(&ai) = elim_to_a.get(&tv.cell_addr())
                                {
                                    b_had_edge.insert((tv.cell_addr(), bi));
                                    out.push(Type::TVar(own_cells[ai].clone()));
                                } else {
                                    out.push(l);
                                }
                            }
                            out.into_vec()
                        });
                        let new_feeders = touches_f.then(|| {
                            let mut out = VarDedup::with_capacity(b_feeders.len());
                            for f in b_feeders {
                                if let Some(&ai) = elim_to_a.get(&f.cell_addr()) {
                                    b_had_edge.insert((f.cell_addr(), bi));
                                    out.push(own_cells[ai].clone());
                                } else {
                                    out.push(f);
                                }
                            }
                            out.into_vec()
                        });
                        if new_lower.is_some() || new_feeders.is_some() {
                            b.write_cell(|w| {
                                if let Some(nl) = new_lower {
                                    w.lower = nl;
                                }
                                if let Some(nf) = new_feeders {
                                    let k = w.solving.get_or_insert_default();
                                    k.feeders = nf;
                                }
                            });
                        }
                    }
                    // Restore any edge `a -> b` that lived solely on `m`
                    // (neither in `a.upper` nor in `b.lower`/`b.feeders`).
                    let mut missing_a: LPooled<AHashMap<usize, SmallVec<[usize; 2]>>> =
                        LPooled::take();
                    let mut missing_b: LPooled<AHashMap<usize, SmallVec<[usize; 2]>>> =
                        LPooled::take();
                    for &(mi, ai) in batch.iter() {
                        let ma = own_cells[mi].cell_addr();
                        if a_had_edge.contains(&ma) {
                            continue;
                        }
                        for &bi in adj[mi].iter() {
                            if !b_had_edge.contains(&(ma, bi)) {
                                missing_a.entry(ai).or_default().push(bi);
                                missing_b.entry(bi).or_default().push(ai);
                            }
                        }
                    }
                    for (ai, bis) in missing_a.drain() {
                        let a = &own_cells[ai];
                        let d = a.cell_declared();
                        let u0 = a.cell_upper();
                        let mut out = TyDedup::<2>::with_capacity(u0.len() + bis.len());
                        for u in u0 {
                            out.push(u);
                        }
                        for bi in bis {
                            out.push(Type::TVar(own_cells[bi].clone()));
                        }
                        let nu = out.into_vec();
                        a.write_cell(|c| c.above.set(d, nu));
                    }
                    for (bi, ais) in missing_b.drain() {
                        let b = &own_cells[bi];
                        let f0 = feeders(b);
                        let mut out = VarDedup::with_capacity(f0.len() + ais.len());
                        for f in f0 {
                            out.push(f);
                        }
                        for ai in ais {
                            out.push(own_cells[ai].clone());
                        }
                        let nf = out.into_vec();
                        b.write_cell(|w| {
                            let k = w.solving.get_or_insert_default();
                            k.feeders = nf;
                        });
                    }
                    // Update `from` across all active cells in one linear pass.
                    rewrite_from_map(&own_cells, &active, &elim_to_a);
                    for &(mi, ai) in batch.iter() {
                        let m = &own_cells[mi];
                        clear_and_bind(m, Type::TVar(own_cells[ai].clone()));
                        contracted.push(m.clone());
                        active[mi] = false;
                    }
                    pass_changed = true;
                }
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
                &mut in_compound,
                &mut implicit_inflow,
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
            // Pass 3a: batched dead-end single-in contractions (including copied
            // covariant sig_cells).
            {
                let mut p3a_batch: LPooled<Vec<(usize, usize)>> = LPooled::take();
                let mut p3a_elim_to_a: LPooled<AHashMap<usize, usize>> = LPooled::take();
                let mut p3a_by_a: LPooled<AHashMap<usize, SmallVec<[usize; 4]>>> =
                    LPooled::take();
                for i in 0..n {
                    if !active[i]
                        || has_non_var_upper[i]
                        || implicit_inflow[i] > 0
                        || !adj[i].is_empty()
                        || rev[i].len() != 1
                    {
                        continue;
                    }
                    let m = &own_cells[i];
                    let ma = m.cell_addr();
                    if m.is_bound()
                        || hard_pinned.contains(&ma)
                        || non_pos_cells.contains(&ma)
                        || known(m, |k| !k.uses.is_empty() || !k.left.is_empty())
                        || (sig_cells.contains(&ma)
                            && (!known(m, |k| k.copied) || !m.name.starts_with('_')))
                    {
                        continue;
                    }
                    let ai = rev[i][0];
                    let a = &own_cells[ai];
                    if !active[ai]
                        || a.is_bound()
                        || (!m.name.starts_with('_') && a.name.starts_with('_'))
                        || (reads_type(a) && !m.cell_declared().is_empty())
                    {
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
                    if !from_ok || in_compound.contains(&(aa, ma)) {
                        continue;
                    }
                    p3a_batch.push((i, ai));
                    p3a_elim_to_a.insert(ma, ai);
                    p3a_by_a.entry(ai).or_default().push(i);
                }
                if !p3a_batch.is_empty() {
                    for (&ai, mis) in p3a_by_a.iter() {
                        let a = &own_cells[ai];
                        let a_decl_orig = a.cell_declared();
                        let a_upper_orig = a.cell_upper();
                        let mut a_decl = TyDedup::<2>::with_capacity(a_decl_orig.len());
                        for d in a_decl_orig {
                            a_decl.push(d);
                        }
                        let mut a_upper = TyDedup::<2>::with_capacity(a_upper_orig.len());
                        for u in a_upper_orig {
                            if !matches!(&u, Type::TVar(tv) if !tv.is_bound() && p3a_elim_to_a.contains_key(&tv.cell_addr()))
                            {
                                a_upper.push(u);
                            }
                        }
                        for &mi in mis.iter() {
                            let m = &own_cells[mi];
                            for d in m.cell_declared() {
                                a_decl.push(d);
                            }
                            for u in m.cell_upper() {
                                a_upper.push(u);
                            }
                        }
                        let a_decl = a_decl.into_vec();
                        let a_upper = a_upper.into_vec();
                        a.write_cell(|c| c.above.set(a_decl, a_upper));
                    }
                    rewrite_from_map(&own_cells, &active, &p3a_elim_to_a);
                    for &(mi, ai) in p3a_batch.iter() {
                        let m = &own_cells[mi];
                        let ma = m.cell_addr();
                        if sig_cells.contains(&ma) {
                            sig_cells.insert(own_cells[ai].cell_addr());
                        }
                        clear_and_bind(m, Type::TVar(own_cells[ai].clone()));
                        contracted.push(m.clone());
                        active[mi] = false;
                    }
                    pass_changed = true;
                }
            }
            // Pass 3b: single non-var lower bound whose outgoing targets stay
            // backward-reachable from `t` (preserving dead-end constraint sinks).
            {
                let mut p3b_batch: LPooled<Vec<(usize, Type, SmallVec<[TVar; 4]>)>> =
                    LPooled::take();
                let mut p3b_by_b: LPooled<AHashMap<usize, SmallVec<[usize; 2]>>> =
                    LPooled::take();
                let mut p3b_addrs: LPooled<AHashMap<usize, usize>> = LPooled::take();
                let mut memo = PinnedNodeMap::new();
                let mut visiting: SmallVec<[usize; 8]> = SmallVec::new();
                for i in 0..n {
                    if !active[i]
                        || has_non_var_upper[i]
                        || implicit_inflow[i] > 0
                        || !has_non_var_lower[i]
                        || !rev[i].is_empty()
                    {
                        continue;
                    }
                    let m = &own_cells[i];
                    let ma = m.cell_addr();
                    if m.is_bound()
                        || !m.name.starts_with('_')
                        || hard_pinned.contains(&ma)
                        || non_pos_cells.contains(&ma)
                        || !feeders(m).is_empty()
                        || known(m, |k| !k.uses.is_empty() || !k.left.is_empty())
                        || (!adj[i].is_empty() && sig_cells.contains(&ma))
                        || !adj[i].iter().all(|&bi| backward_from_sig[bi])
                    {
                        continue;
                    }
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
                    let mut bound_cells: SmallVec<[TVar; 4]> = SmallVec::new();
                    if !bound_ty.is_tvar_free() {
                        cells_of(&bound_ty, true, &mut bound_cells);
                    }
                    let slot = p3b_batch.len();
                    p3b_addrs.insert(ma, slot);
                    for &bi in adj[i].iter() {
                        p3b_by_b.entry(bi).or_default().push(slot);
                    }
                    p3b_batch.push((i, bound_ty, bound_cells));
                }
                if !p3b_batch.is_empty() {
                    for (&bi, slots) in p3b_by_b.iter() {
                        let b = &own_cells[bi];
                        let b_lower = b.cell_lower();
                        let mut nl =
                            TyDedup::<1>::with_capacity(b_lower.len() + slots.len());
                        for bl in b_lower {
                            if !matches!(&bl, Type::TVar(tv) if !tv.is_bound() && p3b_addrs.contains_key(&tv.cell_addr()))
                            {
                                nl.push(bl);
                            }
                        }
                        for &slot in slots.iter() {
                            nl.push(p3b_batch[slot].1.clone());
                        }
                        let nl = nl.into_vec();
                        b.write_cell(|w| {
                            w.lower = nl;
                            if let Some(k) = w.solving.as_mut() {
                                k.feeders
                                    .retain(|f| !p3b_addrs.contains_key(&f.cell_addr()));
                                if k.from
                                    .iter()
                                    .any(|f| p3b_addrs.contains_key(&f.cell_addr()))
                                {
                                    k.from.retain(|f| {
                                        !p3b_addrs.contains_key(&f.cell_addr())
                                    });
                                    k.from_addrs = None;
                                }
                            }
                        });
                    }
                    for (wi, w) in own_cells.iter().enumerate() {
                        if !active[wi]
                            || p3b_addrs.contains_key(&w.cell_addr())
                            || p3b_by_b.contains_key(&wi)
                        {
                            continue;
                        }
                        let wa = w.cell_addr();
                        let touches = w.peek(|c| {
                            c.solving.as_ref().is_some_and(|k| {
                                k.from
                                    .iter()
                                    .any(|f| p3b_addrs.contains_key(&f.cell_addr()))
                            })
                        });
                        if !touches {
                            continue;
                        }
                        let old_from = known(w, |k| k.from.clone());
                        let mut nf = VarDedup::with_capacity(old_from.len());
                        for f in old_from {
                            if let Some(&slot) = p3b_addrs.get(&f.cell_addr()) {
                                for bc in p3b_batch[slot].2.iter() {
                                    if bc.cell_addr() != wa {
                                        nf.push(bc.clone());
                                    }
                                }
                            } else {
                                nf.push(f);
                            }
                        }
                        let nf = nf.into_vec();
                        w.write_cell(|c| {
                            if let Some(k) = c.solving.as_mut() {
                                k.from.clear();
                                k.from_addrs = None;
                                for f in nf {
                                    k.push_from(f);
                                }
                            }
                        });
                    }
                    for (mi, bound_ty, _) in p3b_batch.drain(..) {
                        let m = &own_cells[mi];
                        clear_and_bind(m, bound_ty);
                        contracted.push(m.clone());
                        active[mi] = false;
                    }
                    pass_changed = true;
                }
            }

            // Pass 5 (when Passes 1-3 reached a local fixpoint): deduplicate
            // identical uses / waiting selects on the same cell, identical
            // covariant compound upper bounds on the same cell, and cells with
            // identical inflows.
            if !pass_changed {
                rebuild_graph(
                    &own_cells,
                    &addr_to_idx,
                    &mut active,
                    &mut adj,
                    &mut rev,
                    &mut has_non_var_lower,
                    &mut has_non_var_upper,
                    &mut in_compound,
                    &mut implicit_inflow,
                );
                let mut elim_to_rep: LPooled<AHashMap<usize, usize>> = LPooled::take();
                let mut rep_members: LPooled<AHashMap<usize, SmallVec<[usize; 4]>>> =
                    LPooled::take();
                let mut used_as_rep: LPooled<AHashSet<usize>> = LPooled::take();
                let mut retired_selects: SmallVec<[usize; 4]> = SmallVec::new();
                let mut drop_changed = false;

                // Validate and schedule a candidate pair `(a_idx, b_idx)` from a
                // duplicate use/select/covariant-upper match. Both cells must
                // have `implicit_inflow == 1` (solely this matched site), no
                // negative signature occurrences, and identical direct inflows
                // (`rev` and non-var lowers, e.g. both `[]` or both `[null]`
                // from an already-routed literal arm). `rep` may sit in
                // `hard_pinned` (e.g. a non-instance select scrutinee) as long
                // as it is not in `no_merge_rep` and `elim` is unpinned.
                let collect_nvl = |v: &TVar,
                                   va: usize,
                                   active: &[bool]|
                 -> Option<SmallVec<[Type; 2]>> {
                    for f in feeders(v).iter() {
                        if !f.is_bound()
                            && !addr_to_idx
                                .get(&f.cell_addr())
                                .is_some_and(|&fi| active[fi])
                        {
                            return None;
                        }
                    }
                    let mut nvl: SmallVec<[Type; 2]> = SmallVec::new();
                    for l in v.cell_lower().iter() {
                        match l {
                            Type::TVar(u) if !u.is_bound() => {
                                if !addr_to_idx
                                    .get(&u.cell_addr())
                                    .is_some_and(|&ui| active[ui])
                                    && !nvl.iter().any(|x| strictly_identical(x, l))
                                {
                                    nvl.push(l.clone());
                                }
                            }
                            Type::Bottom => (),
                            other => {
                                if occurs_in_ty(other, va) {
                                    return None;
                                }
                                if !nvl.iter().any(|x| strictly_identical(x, other)) {
                                    nvl.push(other.clone());
                                }
                            }
                        }
                    }
                    Some(nvl)
                };
                let same_types = |a: &[Type], b: &[Type]| -> bool {
                    a.len() == b.len()
                        && a.iter().all(|x| b.iter().any(|y| strictly_identical(x, y)))
                };
                // Two selects are one only where all that either takes is the
                // same: a value one of them takes alone never reaches what the
                // other binds.
                let mut taken: LPooled<AHashMap<usize, SmallVec<[Type; 1]>>> =
                    LPooled::take();
                let mut take = |of: &Arc<Template>, t: &Type| {
                    let ts = taken.entry(Arc::as_ptr(of) as usize).or_default();
                    if !ts.iter().any(|x| strictly_identical(x, t)) {
                        ts.push(t.clone())
                    }
                };
                for v in own_cells.iter().filter(|v| !v.is_bound()) {
                    let (v_uses, v_left) = known(v, |k| (k.uses.clone(), k.left.clone()));
                    for (u, _, _) in v_uses.iter() {
                        if let Use::Routed(_, of) = u {
                            take(of, &Type::TVar(v.clone()))
                        }
                    }
                    for l in v_left.iter() {
                        if let Left::Waiting(of, w) = l {
                            take(of, w)
                        }
                    }
                }
                let take_same = |a: &Arc<Template>, b: &Arc<Template>| -> bool {
                    let of = |t: &Arc<Template>| taken.get(&(Arc::as_ptr(t) as usize));
                    match (of(a), of(b)) {
                        (Some(a), Some(b)) => same_types(a, b),
                        _ => false,
                    }
                };
                // CR claude for claude: [perf/medium] (rev1227-25) is fixed for the
                // shapes it names, and for others layered helpers are now far slower
                // than on 02006be5a. Each layer calling the one below twice, 12 layers
                // take 2.7 s to check for a leaf of `x.a + x.b` (0.18 s before), 2.7 s
                // for `x[0]$` (0.14), 3.4 s for `array::concat(x, y)` (0.21), 1.3 s for
                // `x(1)` (0.20) and 1.1 s for `{x with a: x.b}` (0.15), and each layer
                // more costs 4 times as much where it cost 2. The scheme still doubles
                // for these: this pairs only cells with one implicit inflow, and in
                // `x.a + x.b` one cell takes both reads; `Use::Call` and `Use::With`
                // are never deduplicated. Pass 5a then compares every pair of the uses
                // that are left. Many calls on one parameter with a field read stay
                // quadratic too, 2,000 in 0.4 s and 8,000 in 5 s. Letting two calls of
                // one scheme with the same argument cells share one instance inside a
                // closing definition, as (rev1227-25) proposed, does not depend on the
                // leaf's shape. At the least bucket the uses by key. probe:
                // design/review-2026-12-26/repro/rev1228-37-layered-helper-cost.py
                // (rev1228-37)
                let pure_implicit_pair = |a_idx: usize,
                                          b_idx: usize,
                                          own_cells: &[TVar],
                                          active: &[bool],
                                          rev: &[SmallVec<[usize; 4]>],
                                          implicit_inflow: &[u32],
                                          hard_pinned: &AHashSet<usize>,
                                          no_merge_rep: &AHashSet<usize>,
                                          sig_neg_cells: &AHashSet<usize>,
                                          elim_to_rep: &AHashMap<usize, usize>,
                                          used_as_rep: &AHashSet<usize>,
                                          allow_swap: bool|
                 -> Option<(usize, usize)> {
                    if a_idx == b_idx || !active[a_idx] || !active[b_idx] {
                        return None;
                    }
                    let (ca, cb) = (&own_cells[a_idx], &own_cells[b_idx]);
                    let (aa, ba) = (ca.cell_addr(), cb.cell_addr());
                    if implicit_inflow[a_idx] != 1
                        || implicit_inflow[b_idx] != 1
                        || sig_neg_cells.contains(&aa)
                        || sig_neg_cells.contains(&ba)
                        || rev[a_idx] != rev[b_idx]
                    {
                        return None;
                    }
                    let (Some(na), Some(nb)) =
                        (collect_nvl(ca, aa, active), collect_nvl(cb, ba, active))
                    else {
                        return None;
                    };
                    if !same_types(&na, &nb) {
                        return None;
                    }
                    let can_ab = !hard_pinned.contains(&ba)
                        && !no_merge_rep.contains(&aa)
                        && !elim_to_rep.contains_key(&aa)
                        && !elim_to_rep.contains_key(&ba)
                        && !used_as_rep.contains(&b_idx)
                        && (!ca.name.starts_with('_') || cb.name.starts_with('_'));
                    if can_ab {
                        return Some((a_idx, b_idx));
                    }
                    if allow_swap {
                        let can_ba = !hard_pinned.contains(&aa)
                            && !no_merge_rep.contains(&ba)
                            && !elim_to_rep.contains_key(&aa)
                            && !elim_to_rep.contains_key(&ba)
                            && !used_as_rep.contains(&a_idx)
                            && (!cb.name.starts_with('_') || ca.name.starts_with('_'));
                        if can_ba {
                            return Some((b_idx, a_idx));
                        }
                    }
                    None
                };
                let plan_implicit_pairs =
                    |pairs: &[(TVar, TVar)],
                     swap_input: bool,
                     allow_swap: bool,
                     elim_to_rep: &AHashMap<usize, usize>,
                     used_as_rep: &AHashSet<usize>|
                     -> Option<SmallVec<[(usize, usize); 4]>> {
                        let mut planned: SmallVec<[(usize, usize); 4]> = SmallVec::new();
                        let mut map_b: SmallVec<[(usize, usize); 4]> = SmallVec::new();
                        for (b0, b1) in pairs.iter() {
                            if b0.same_cell(b1) {
                                continue;
                            }
                            let (rep_v, elim_v) =
                                if swap_input { (b1, b0) } else { (b0, b1) };
                            if rep_v.is_bound() || elim_v.is_bound() {
                                return None;
                            }
                            let (&ri, &ei) = (
                                addr_to_idx.get(&rep_v.cell_addr())?,
                                addr_to_idx.get(&elim_v.cell_addr())?,
                            );
                            if let Some(&(_, prev_e)) =
                                map_b.iter().find(|&&(r, _)| r == ri)
                            {
                                if prev_e == ei {
                                    continue;
                                }
                                return None;
                            }
                            if map_b.iter().any(|&(_, e)| e == ei) {
                                return None;
                            }
                            let (r, e) = pure_implicit_pair(
                                ri,
                                ei,
                                &own_cells,
                                &active,
                                &rev,
                                &implicit_inflow,
                                &hard_pinned,
                                &no_merge_rep,
                                &sig_neg_cells,
                                elim_to_rep,
                                used_as_rep,
                                allow_swap,
                            )?;
                            if map_b.iter().any(|&(pr, pe)| pr == e || pe == r) {
                                return None;
                            }
                            map_b.push((r, e));
                            planned.push((r, e));
                        }
                        Some(planned)
                    };

                // XCR claude for claude: [bug/critical] Calling an unannotated helper
                // twice with the same arguments gives it no answer. `let f = |a, b|
                // select (a, b) { (0, y) => y, (x, y) => x + y }; let g = |a, b| (f(a,
                // b), f(a, b)); g(2, 5)` prints nothing, "no arm matches .. a coverage
                // hole in the check", in both engines, where 02006be5a gives (7, 7).
                // With `{ let q = f(a, b); f(a, b) }` for the body, `let n: string =
                // g(2, 5)` is accepted over an i64. `f(a, b) * f(a, b)` and `select
                // f(a, b) > 3 { true => f(a, b), .. }` fail too; annotating a parameter
                // hides it. The cause is in `contract_passthrough`: with the function
                // off the answer is right, and so it is with passes 2 and 5 both off,
                // while either one alone breaks it. Dropping duplicate `Use::Routed` is
                // not the step: with that off everywhere it still fails. By reading,
                // both passes merge the cells the two calls copied from the helper's
                // scrutinee, one cell of the tuple at a time, which leaves the second
                // call's routed select on cells nothing feeds, and they are fixed to
                // `_`. Do not contract a cell that a routed select reads unless every
                // cell of that select goes with it. New since 02006be5a; no test calls
                // a selecting helper twice. probe:
                // design/review-2026-12-26/repro/rev1228-20-repeat-call-select-dead.gx,
                // rev1228-20-repeat-call-wrong-type.gx (rev1228-20)
                // 2026-12-27 claude: The second cause of (rev1228-36) was in this too:
                // Left::same dropped the second of two calls of a helper on the same
                // values. With that fixed both repros here are right ((7, 7), and the
                // string line refused) with contract_passthrough on. The two passes
                // named here were not looked at, so whether they lose a call of some
                // other shape is still to be checked.
                // 2026-12-27 claude: Reviewing (rev1228-36) with a generator of random
                // helpers (~/ptmp/fix27/scratch/a/rev-gen.py, about 7,500 programs):
                // contract_passthrough also makes the check refuse programs that are
                // right, about 1 of 200, with and without 7ea2353bf. With the function
                // off every one of them checks. f0(f0(f0(x))) over a helper with an arm
                // that gives its parameter is enough. The refusals read 'type mismatch
                // _ does not contain ..', 'type inference cycle', and 'will never match
                // .. the value is '_1' (some of the last kind are arms that are dead by
                // the demand on the parameter, so check each). No accepted wrong type
                // was found. probe:
                // design/review-2026-12-26/repro/rev1228-20-three-calls-refused.gx,
                // rev1228-20-repeated-argument-refused.gx,
                // rev1228-20-inference-cycle.gx. rev-gen.py lists them as
                // NEWREFUSE-GOOD: bring that count to the arms that are dead.
                // 2026-12-28 claude: What was left was in pass 5, in the step for
                // Left::Waiting: it made two selects one where they wait on one common
                // value, though one of them takes another value besides. In f0(f0(x)),
                // where an arm of f0 gives x, both take x and the outer one alone takes
                // what the inner one gives, so as one the inner one's bindings got its
                // own result ('type inference cycle', '_ does not contain'). Two selects
                // are now one only where all that either takes is the same (take_same).
                // The step for Use::Routed has the same condition; I found no program
                // that needs it there. I found no loss in the other passes: 8,900 random
                // programs of repeated and nested calls get the same verdict and type
                // with contract_passthrough as without (cp-diff.py, cp-calls.py), and
                // 3,900 print the computed value and are refused at three wrong types a
                // call (cp-wrong.py), all in ~/ptmp/fix27/scratch/a; cp-switch.py there
                // adds a switch for each pass. What still differs is arms dead by a
                // demand on the parameter, 51 of 5,473 calls in the mix with arithmetic,
                // all 'will never match': I read eleven, all dead, and for four of them
                // called with such a value, which is refused with the function off too.
                // Fail without take_same:
                // lang::select_undecided::calls_that_take_one_value_and_another and its
                // _through_a_helper, _refused and _are_no_cycle.
                // select_of_two_parameters_called_twice and its _refused pin the two
                // programs of this text, which 7ea2353bf fixed.

                // Pass 5a: duplicate `!met` uses (`Field`, `Index`, `Element`,
                // dead-instance `Routed`) and `Left::Waiting` on the same cell.
                for (vi, v) in own_cells.iter().enumerate() {
                    if !active[vi] {
                        continue;
                    }
                    let (mut v_uses, mut v_left) =
                        known(v, |k| (k.uses.clone(), k.left.clone()));
                    let mut uses_dirty = false;
                    if v_uses.len() >= 2 {
                        let mut keep =
                            SmallVec::<[bool; 8]>::from_elem(true, v_uses.len());
                        for j in 1..v_uses.len() {
                            if !keep[j]
                                || (v_uses[j].1
                                    && !matches!(v_uses[j].0, Use::Routed(..)))
                            {
                                continue;
                            }
                            for k in 0..j {
                                if !keep[k] || v_uses[k].1 != v_uses[j].1 {
                                    continue;
                                }
                                let mut matched_drop: Option<(
                                    usize,
                                    SmallVec<[(usize, usize); 4]>,
                                    Option<usize>,
                                )> = None;
                                let simple_outs = match (&v_uses[k].0, &v_uses[j].0) {
                                    (
                                        Use::Field { field: f0, out: o0, write: false },
                                        Use::Field { field: f1, out: o1, write: false },
                                    ) if f0 == f1 => Some((o0, o1)),
                                    (
                                        Use::Index {
                                            i: p0,
                                            out: o0,
                                            write: false,
                                            from: m0,
                                        },
                                        Use::Index {
                                            i: p1,
                                            out: o1,
                                            write: false,
                                            from: m1,
                                        },
                                    ) if p0 == p1 && m0 == m1 => Some((o0, o1)),
                                    (
                                        Use::Element { out: o0 },
                                        Use::Element { out: o1 },
                                    ) => Some((o0, o1)),
                                    _ => None,
                                };
                                if let Some((o0, o1)) = simple_outs {
                                    if strictly_identical(o0, o1) {
                                        matched_drop = Some((j, SmallVec::new(), None));
                                    } else if let (Type::TVar(c0), Type::TVar(c1)) =
                                        (o0, o1)
                                        && !c0.is_bound()
                                        && !c1.is_bound()
                                        && let (Some(&i0), Some(&i1)) = (
                                            addr_to_idx.get(&c0.cell_addr()),
                                            addr_to_idx.get(&c1.cell_addr()),
                                        )
                                        && let Some((rep, elim)) = pure_implicit_pair(
                                            i0,
                                            i1,
                                            &own_cells,
                                            &active,
                                            &rev,
                                            &implicit_inflow,
                                            &hard_pinned,
                                            &no_merge_rep,
                                            &sig_neg_cells,
                                            &elim_to_rep,
                                            &used_as_rep,
                                            true,
                                        )
                                    {
                                        let drop_slot = if rep == i0 { j } else { k };
                                        matched_drop = Some((
                                            drop_slot,
                                            SmallVec::from_iter([(rep, elim)]),
                                            None,
                                        ));
                                    }
                                } else if let (
                                    Use::Routed(id0, t0),
                                    Use::Routed(id1, t1),
                                ) = (&v_uses[k].0, &v_uses[j].0)
                                {
                                    let d0 = dead_inst_selects.contains(id0);
                                    let d1 = dead_inst_selects.contains(id1);
                                    if d0 || d1 {
                                        let mut pairs: SmallVec<[(TVar, TVar); 4]> =
                                            SmallVec::new();
                                        if take_same(t0, t1)
                                            && match_templates(t0, t1, &mut pairs)
                                        {
                                            if d1
                                                && let Some(planned) = plan_implicit_pairs(
                                                    &pairs,
                                                    false,
                                                    false,
                                                    &elim_to_rep,
                                                    &used_as_rep,
                                                )
                                            {
                                                matched_drop =
                                                    Some((j, planned, Some(*id1)));
                                            } else if d0
                                                && let Some(planned) = plan_implicit_pairs(
                                                    &pairs,
                                                    true,
                                                    false,
                                                    &elim_to_rep,
                                                    &used_as_rep,
                                                )
                                            {
                                                matched_drop =
                                                    Some((k, planned, Some(*id0)));
                                            }
                                        }
                                    }
                                }
                                if let Some((drop_slot, planned, retire_id)) =
                                    matched_drop
                                {
                                    keep[drop_slot] = false;
                                    uses_dirty = true;
                                    if let Some(rid) = retire_id {
                                        retired_selects.push(rid);
                                    }
                                    for (rep, elim) in planned {
                                        elim_to_rep
                                            .insert(own_cells[elim].cell_addr(), rep);
                                        rep_members.entry(rep).or_default().push(elim);
                                        used_as_rep.insert(rep);
                                    }
                                    if drop_slot == j {
                                        break;
                                    }
                                }
                            }
                        }
                        if uses_dirty {
                            let mut idx = 0;
                            v_uses.retain(|_| {
                                let k = keep[idx];
                                idx += 1;
                                k
                            });
                            drop_changed = true;
                        }
                    }
                    let mut left_dirty = false;
                    if v_left.len() >= 2 {
                        let mut keep =
                            SmallVec::<[bool; 8]>::from_elem(true, v_left.len());
                        for j in 1..v_left.len() {
                            if !keep[j] {
                                continue;
                            }
                            for k in 0..j {
                                if !keep[k] {
                                    continue;
                                }
                                if same_left_scheme(&v_left[k], &v_left[j]) {
                                    keep[j] = false;
                                    left_dirty = true;
                                    break;
                                }
                                if let (Left::Waiting(t0, w0), Left::Waiting(t1, w1)) =
                                    (&v_left[k], &v_left[j])
                                    && strictly_identical(w0, w1)
                                {
                                    let mut pairs: SmallVec<[(TVar, TVar); 4]> =
                                        SmallVec::new();
                                    if take_same(t0, t1)
                                        && match_templates(t0, t1, &mut pairs)
                                        && let Some(planned) = plan_implicit_pairs(
                                            &pairs,
                                            false,
                                            false,
                                            &elim_to_rep,
                                            &used_as_rep,
                                        )
                                    {
                                        keep[j] = false;
                                        left_dirty = true;
                                        for (rep, elim) in planned {
                                            elim_to_rep
                                                .insert(own_cells[elim].cell_addr(), rep);
                                            rep_members
                                                .entry(rep)
                                                .or_default()
                                                .push(elim);
                                            used_as_rep.insert(rep);
                                        }
                                        break;
                                    }
                                }
                            }
                        }
                        if left_dirty {
                            let mut idx = 0;
                            v_left.retain(|_| {
                                let k = keep[idx];
                                idx += 1;
                                k
                            });
                            drop_changed = true;
                        }
                    }
                    if uses_dirty || left_dirty {
                        v.write_cell(|c| {
                            if let Some(k) = c.solving.as_mut() {
                                if uses_dirty {
                                    k.uses = v_uses;
                                }
                                if left_dirty {
                                    k.left = v_left;
                                }
                            }
                        });
                    }
                }

                // Pass 5b: duplicate covariant compound upper bounds on the
                // same cell (e.g. `Array<'a1>` and `Array<'a2>` from two calls
                // to `array::sort` or `array::map`).
                for (vi, v) in own_cells.iter().enumerate() {
                    if !active[vi] || !has_non_var_upper[vi] {
                        continue;
                    }
                    let upper = v.cell_upper();
                    let mut by_shape: LPooled<
                        AHashMap<(u8, usize), SmallVec<[usize; 4]>>,
                    > = LPooled::take();
                    for (ui, u) in upper.iter().enumerate() {
                        if !u.is_tvar_free()
                            && let Some(key) = upper_shape_key(u)
                        {
                            by_shape.entry(key).or_default().push(ui);
                        }
                    }
                    for bucket in by_shape.values() {
                        if bucket.len() < 2 {
                            continue;
                        }
                        let mut alive =
                            SmallVec::<[bool; 8]>::from_elem(true, bucket.len());
                        for j in 1..bucket.len() {
                            if !alive[j] {
                                continue;
                            }
                            for k in 0..j {
                                if !alive[k] {
                                    continue;
                                }
                                let mut pairs: SmallVec<[(TVar, TVar); 4]> =
                                    SmallVec::new();
                                if !match_covariant_upper(
                                    &upper[bucket[k]],
                                    &upper[bucket[j]],
                                    &mut pairs,
                                ) || pairs.is_empty()
                                {
                                    continue;
                                }
                                if let Some(planned) = plan_implicit_pairs(
                                    &pairs,
                                    false,
                                    true,
                                    &elim_to_rep,
                                    &used_as_rep,
                                ) && !planned.is_empty()
                                {
                                    alive[j] = false;
                                    for (rep, elim) in planned {
                                        elim_to_rep
                                            .insert(own_cells[elim].cell_addr(), rep);
                                        rep_members.entry(rep).or_default().push(elim);
                                        used_as_rep.insert(rep);
                                    }
                                    break;
                                }
                            }
                        }
                    }
                }

                // Pass 5c: merge cells with identical inflows (`rev` + non-var
                // lower bounds) and zero implicit/negative external inflows.
                if elim_to_rep.is_empty() {
                    let mut by_rev: LPooled<
                        AHashMap<(SmallVec<[usize; 4]>, usize), SmallVec<[usize; 4]>>,
                    > = LPooled::take();
                    let mut non_var_lowers: LPooled<Vec<SmallVec<[Type; 2]>>> =
                        LPooled::take();
                    non_var_lowers.resize_with(n, SmallVec::new);
                    for i in 0..n {
                        if !active[i] || implicit_inflow[i] > 0 {
                            continue;
                        }
                        let v = &own_cells[i];
                        let va = v.cell_addr();
                        if v.is_bound()
                            || non_pos_cells.contains(&va)
                            || no_merge_rep.contains(&va)
                        {
                            continue;
                        }
                        let Some(nvl) = collect_nvl(v, va, &active) else {
                            continue;
                        };
                        if rev[i].is_empty() && nvl.is_empty() {
                            continue;
                        }
                        let nvl_len = nvl.len();
                        non_var_lowers[i] = nvl;
                        by_rev.entry((rev[i].clone(), nvl_len)).or_default().push(i);
                    }
                    for bucket in by_rev.values() {
                        if bucket.len() < 2 {
                            continue;
                        }
                        let mut grouped: SmallVec<[SmallVec<[usize; 4]>; 2]> =
                            SmallVec::new();
                        for &idx in bucket.iter() {
                            if let Some(g) = grouped.iter_mut().find(|g| {
                                same_types(&non_var_lowers[g[0]], &non_var_lowers[idx])
                            }) {
                                g.push(idx);
                            } else {
                                grouped.push(SmallVec::from_iter([idx]));
                            }
                        }
                        for g in grouped {
                            if g.len() < 2 {
                                continue;
                            }
                            // Keep named and generated cells separated when a
                            // generated cell would otherwise erase a named cell's
                            // diagnostic name.
                            let mut schedule_group = |members: &[usize]| {
                                if members.len() < 2 {
                                    return;
                                }
                                let rep_idx = members
                                    .iter()
                                    .copied()
                                    .find(|&i| {
                                        hard_pinned.contains(&own_cells[i].cell_addr())
                                    })
                                    .or_else(|| {
                                        members.iter().copied().find(|&i| {
                                            sig_cells.contains(&own_cells[i].cell_addr())
                                        })
                                    })
                                    .or_else(|| {
                                        members.iter().copied().find(|&i| {
                                            !own_cells[i].name.starts_with('_')
                                        })
                                    })
                                    .unwrap_or(members[0]);
                                let mut elims: SmallVec<[usize; 4]> = SmallVec::new();
                                for &i in members.iter() {
                                    if i != rep_idx
                                        && !hard_pinned
                                            .contains(&own_cells[i].cell_addr())
                                    {
                                        elims.push(i);
                                        elim_to_rep
                                            .insert(own_cells[i].cell_addr(), rep_idx);
                                    }
                                }
                                if !elims.is_empty() {
                                    rep_members.insert(rep_idx, elims);
                                }
                            };
                            let has_named =
                                g.iter().any(|&i| !own_cells[i].name.starts_with('_'));
                            let has_gen =
                                g.iter().any(|&i| own_cells[i].name.starts_with('_'));
                            if has_named && has_gen {
                                let named: SmallVec<[usize; 4]> = g
                                    .iter()
                                    .copied()
                                    .filter(|&i| !own_cells[i].name.starts_with('_'))
                                    .collect();
                                let gens: SmallVec<[usize; 4]> = g
                                    .iter()
                                    .copied()
                                    .filter(|&i| own_cells[i].name.starts_with('_'))
                                    .collect();
                                schedule_group(&named);
                                schedule_group(&gens);
                            } else {
                                schedule_group(&g);
                            }
                        }
                    }
                }

                for rid in retired_selects {
                    self.selects[rid].waiting.clear();
                    self.selects[rid].scrutinees.clear();
                    self.selects[rid].routed = true;
                }
                if !elim_to_rep.is_empty() {
                    merge_cell_groups(
                        &own_cells,
                        &mut active,
                        &rep_members,
                        &elim_to_rep,
                        &mut sig_cells,
                        &mut non_pos_cells,
                        &mut sig_neg_cells,
                        &dead_inst_selects,
                        &mut contracted,
                        false,
                    );
                    pass_changed = true;
                } else if drop_changed {
                    pass_changed = true;
                }
            }

            // Pass 4: Path-compress contracted bindings and resolve/deduplicate
            // bounds, uses, and waiting checks on remaining active cells.
            if pass_changed || !did_pass4_once {
                did_pass4_once = true;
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
                let mut retired_p4: SmallVec<[usize; 4]> = SmallVec::new();
                for v in own_cells.iter() {
                    if v.is_bound() {
                        continue;
                    }
                    let va = v.cell_addr();
                    let lower = v.cell_lower();
                    let mut new_lower: Option<TyDedup<1>> = None;
                    for (idx, l) in lower.iter().enumerate() {
                        let resolved = resolve_bound_ty(l, &mut memo, &mut visiting);
                        if resolved.is_some() || new_lower.is_some() {
                            let out = new_lower.get_or_insert_with(|| {
                                let mut d = TyDedup::<1>::with_capacity(lower.len());
                                for prev in &lower[..idx] {
                                    if !matches!(prev, Type::TVar(u) if !u.is_bound() && u.cell_addr() == va)
                                    {
                                        d.push(prev.clone());
                                    }
                                }
                                d
                            });
                            let item = resolved.unwrap_or_else(|| l.clone());
                            if !matches!(&item, Type::TVar(u) if !u.is_bound() && u.cell_addr() == va)
                            {
                                out.push(item);
                            }
                        }
                    }
                    let mut new_lower = new_lower.map(TyDedup::into_vec);
                    if new_lower.is_none() && lower.len() > 1 {
                        let mut dedup = TyDedup::<1>::with_capacity(lower.len());
                        for l in lower.iter() {
                            if !matches!(l, Type::TVar(u) if !u.is_bound() && u.cell_addr() == va)
                            {
                                dedup.push(l.clone());
                            }
                        }
                        let dedup = dedup.into_vec();
                        if dedup.len() < lower.len() {
                            new_lower = Some(dedup);
                        }
                    }
                    let upper = v.cell_upper();
                    let mut new_upper: Option<TyDedup<2>> = None;
                    for (idx, u) in upper.iter().enumerate() {
                        let resolved = resolve_bound_ty(u, &mut memo, &mut visiting);
                        if resolved.is_some() || new_upper.is_some() {
                            let out = new_upper.get_or_insert_with(|| {
                                let mut d = TyDedup::<2>::with_capacity(upper.len());
                                for prev in &upper[..idx] {
                                    if !matches!(prev, Type::TVar(w) if !w.is_bound() && w.cell_addr() == va)
                                    {
                                        d.push(prev.clone());
                                    }
                                }
                                d
                            });
                            let item = resolved.unwrap_or_else(|| u.clone());
                            if !matches!(&item, Type::TVar(w) if !w.is_bound() && w.cell_addr() == va)
                            {
                                out.push(item);
                            }
                        }
                    }
                    let mut new_upper = new_upper.map(TyDedup::into_vec);
                    if new_upper.is_none() && upper.len() > 1 {
                        let mut dedup = TyDedup::<2>::with_capacity(upper.len());
                        for u in upper.iter() {
                            if !matches!(u, Type::TVar(w) if !w.is_bound() && w.cell_addr() == va)
                            {
                                dedup.push(u.clone());
                            }
                        }
                        let dedup = dedup.into_vec();
                        if dedup.len() < upper.len() {
                            new_upper = Some(dedup);
                        }
                    }
                    let (v_uses, v_left) = known(v, |k| (k.uses.clone(), k.left.clone()));
                    let mut new_uses: Option<
                        SmallVec<[(Use, bool, Option<super::Made>); 1]>,
                    > = None;
                    if !v_uses.is_empty() {
                        let mut changed = false;
                        let mut out: SmallVec<[(Use, bool, Option<super::Made>); 1]> =
                            SmallVec::with_capacity(v_uses.len());
                        for (u, met, made) in v_uses.iter() {
                            let nu = match resolve_use(u, &mut memo, &mut visiting) {
                                Some(nu) => {
                                    changed = true;
                                    nu
                                }
                                None => u.clone(),
                            };
                            if let Some((eu, _, _)) = out.iter().find(|(eu, em, _)| {
                                same_use_scheme(eu, *em, &nu, *met, &dead_inst_selects)
                            }) {
                                changed = true;
                                if let (Use::Routed(id0, _), Use::Routed(id1, _)) =
                                    (eu, &nu)
                                    && id0 != id1
                                    && dead_inst_selects.contains(id1)
                                {
                                    retired_p4.push(*id1);
                                }
                            } else {
                                out.push((nu, *met, made.clone()));
                            }
                        }
                        if changed {
                            new_uses = Some(out);
                        }
                    }
                    let mut new_left: Option<SmallVec<[Left; 0]>> = None;
                    if !v_left.is_empty() {
                        let mut changed = false;
                        let mut out: SmallVec<[Left; 0]> =
                            SmallVec::with_capacity(v_left.len());
                        for l in v_left.iter() {
                            let nl = match resolve_left(l, &mut memo, &mut visiting) {
                                Some(nl) => {
                                    changed = true;
                                    nl
                                }
                                None => l.clone(),
                            };
                            if out.iter().any(|el| same_left_scheme(el, &nl)) {
                                changed = true;
                            } else {
                                out.push(nl);
                            }
                        }
                        if changed {
                            new_left = Some(out);
                        }
                    }
                    if new_lower.is_some()
                        || new_upper.is_some()
                        || new_uses.is_some()
                        || new_left.is_some()
                    {
                        let decl = new_upper.as_ref().map(|_| v.cell_declared());
                        v.write_cell(|c| {
                            if let Some(nl) = new_lower {
                                c.lower = nl;
                            }
                            if let (Some(d), Some(nu)) = (decl, new_upper) {
                                c.above.set(d, nu);
                            }
                            if new_uses.is_some() || new_left.is_some() {
                                let k = c.solving.get_or_insert_default();
                                if let Some(nu) = new_uses {
                                    k.uses = nu;
                                }
                                if let Some(nl) = new_left {
                                    k.left = nl;
                                }
                            }
                        });
                    }
                }
                for rid in retired_p4 {
                    self.selects[rid].waiting.clear();
                    self.selects[rid].scrutinees.clear();
                    self.selects[rid].routed = true;
                }
            }
        }

        // Propagate transitive cell-free non-predicate upper bounds onto open
        // untyped select scrutinees so `dead_arms` (`bound_of`) judges dead
        // arms uniformly whether downstream helpers are inferred or declared,
        // unary or multi-argument.
        if !non_inst_scrutinees.is_empty() {
            rebuild_graph(
                &own_cells,
                &addr_to_idx,
                &mut active,
                &mut adj,
                &mut rev,
                &mut has_non_var_lower,
                &mut has_non_var_upper,
                &mut in_compound,
                &mut implicit_inflow,
            );
            non_inst_scrutinees.sort_unstable();
            non_inst_scrutinees.dedup();
            let mut visited: LPooled<AHashSet<usize>> = LPooled::take();
            let mut visited_rigids: LPooled<AHashSet<usize>> = LPooled::take();
            let mut bfs: LPooled<Vec<TVar>> = LPooled::take();
            let mut rigid_q: SmallVec<[RigidRef; 4]> = SmallVec::new();
            for &si in non_inst_scrutinees.iter() {
                if !active[si] {
                    continue;
                }
                let s = &own_cells[si];
                if s.is_bound() || !s.name.starts_with('_') || reads_type(s) {
                    continue;
                }
                let sa = s.cell_addr();
                visited.clear();
                visited_rigids.clear();
                bfs.clear();
                rigid_q.clear();
                visited.insert(sa);
                bfs.push(s.clone());
                let mut head = 0;
                let mut extra_decl: SmallVec<[Type; 2]> = SmallVec::new();
                let mut extra_upper: SmallVec<[Type; 2]> = SmallVec::new();
                let record_bound = |ty: &Type, dst: &mut SmallVec<[Type; 2]>| {
                    if ty.is_tvar_free()
                        && !matches!(ty, Type::Bound(_) | Type::Any)
                        && !ty.is_trait_ref(env)
                        && !dst.iter().any(|e| strictly_identical(e, ty))
                    {
                        dst.push(ty.clone());
                    }
                };
                let enqueue_ty =
                    |ty: &Type,
                     visited: &mut AHashSet<usize>,
                     visited_rigids: &mut AHashSet<usize>,
                     bfs: &mut Vec<TVar>,
                     rigid_q: &mut SmallVec<[RigidRef; 4]>| {
                        match &shallow(ty) {
                            Type::TVar(w) if !w.is_bound() => {
                                if visited.insert(w.cell_addr()) {
                                    bfs.push(w.clone());
                                }
                            }
                            Type::Rigid(r) => {
                                if visited_rigids.insert(r.slot_addr()) {
                                    rigid_q.push(r.clone());
                                }
                            }
                            _ => (),
                        }
                    };
                while head < bfs.len() || !rigid_q.is_empty() {
                    while head < bfs.len() {
                        let cur = bfs[head].clone();
                        head += 1;
                        let ca = cur.cell_addr();
                        let decls = cur.cell_declared();
                        let uppers = cur.cell_upper();
                        if ca != sa {
                            for d in decls.iter() {
                                record_bound(d, &mut extra_decl);
                            }
                            for u in uppers.iter() {
                                record_bound(u, &mut extra_upper);
                            }
                        }
                        for b in decls.iter().chain(uppers.iter()) {
                            enqueue_ty(
                                b,
                                &mut visited,
                                &mut visited_rigids,
                                &mut bfs,
                                &mut rigid_q,
                            );
                        }
                        if let Some(&ci) = addr_to_idx.get(&ca)
                            && active[ci]
                        {
                            for &nxt in adj[ci].iter() {
                                if active[nxt] {
                                    let w = &own_cells[nxt];
                                    if visited.insert(w.cell_addr()) {
                                        bfs.push(w.clone());
                                    }
                                }
                            }
                        }
                    }
                    while let Some(r) = rigid_q.pop() {
                        for b in r.bounds().iter() {
                            record_bound(b, &mut extra_decl);
                            enqueue_ty(
                                b,
                                &mut visited,
                                &mut visited_rigids,
                                &mut bfs,
                                &mut rigid_q,
                            );
                        }
                    }
                }
                if !extra_decl.is_empty() || !extra_upper.is_empty() {
                    let decl = s.cell_declared();
                    let upper = s.cell_upper();
                    let orig_d = decl.len();
                    let orig_u = upper.len();
                    let mut out_d =
                        TyDedup::<2>::with_capacity(orig_d + extra_decl.len());
                    for d in decl {
                        out_d.push(d);
                    }
                    for e in extra_decl {
                        out_d.push(e);
                    }
                    let nd = out_d.into_vec();
                    let mut out_u =
                        TyDedup::<2>::with_capacity(orig_u + extra_upper.len());
                    for u in upper {
                        out_u.push(u);
                    }
                    for e in extra_upper {
                        if !nd.iter().any(|d| strictly_identical(d, &e)) {
                            out_u.push(e);
                        }
                    }
                    let nu = out_u.into_vec();
                    if nd.len() > orig_d || nu.len() > orig_u {
                        s.write_cell(|c| c.above.set(nd, nu));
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

    // CR claude for claude: [bug/low] The check refuses a right program that chains
    // calls of two selecting helpers: `let id = |x| select x { `N => x, w => w };
    // let h = |x, y| select (x, y) { (null, a) => id(a), w => w }; let g0 = |x|
    // h(h(x, x), x); let g1 = |x| { let t = g0(x); h(h(t, t), t) }; g1(1)` reads
    // "type mismatch _ does not contain (((i64, i64), i64), ((i64, i64), i64))".
    // The program it was reduced from is refused with `contract_passthrough` off
    // too, and eaf5f7108 and 02006be5a refuse this one. By the message a cell was
    // fixed at `_` though a value reaches it. The cause was not looked for: this is
    // where a chain of waiting selects is followed. About 1 of 800 random programs
    // of such chains (~/ptmp/fix27/scratch/a/cp-wrong.py). probe:
    // design/review-2026-12-26/repro/fix27-a-02-chained-selects-refused.gx
    // (fix27-a-02)
    /// Where a select waits on a value the scheme's variables decide, what
    /// it binds is each instance's too: a value passes through a select as
    /// it does through a bound. True if one was found.
    fn quantify_selected(
        &mut self,
        depth: u32,
        select_ids: &[usize],
        declared: &AHashSet<RigidId>,
        scheme: &mut Cells,
        kept: &mut Cells,
        newly: &mut AHashSet<usize>,
    ) -> bool {
        let mut found = false;
        for &id in select_ids {
            if self.selects[id].waiting.is_empty() {
                continue;
            }
            let mut binds = self.select_cells(id);
            binds.retain(|c| open_own(c, depth) && c.is_owned());
            if binds.is_empty() {
                continue;
            }
            let decided_by = |w: &Type| {
                let mut cs = SmallVec::new();
                cells_of(w, true, &mut cs);
                cs.iter().any(|c| {
                    scheme.has(c)
                        || (open_own(c, depth) && self.reaches_variable(c, scheme))
                }) || (!self.sealed && has_declared(w, declared))
            };
            if !self.selects[id].waiting.iter().any(decided_by) {
                continue;
            }
            for c in binds {
                let added = self.quantify_in(&Type::TVar(c), depth, kept, Some(newly));
                added.iter().for_each(|u| {
                    scheme.insert(u);
                });
                found = true;
            }
        }
        found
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
