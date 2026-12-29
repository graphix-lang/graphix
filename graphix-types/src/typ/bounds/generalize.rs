use super::{
    Asked, Cells, Comparison, HeldBack, Kept, Left, ScopeMark, Solving, Use, cells_of,
    copy::holds_unowned,
    debug, deep,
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
        Bound, DefaultType, Mutability, PinnedKeySet, PinnedNodeSet, ResolvedRef,
        RigidGroupId, RigidId, RigidRef, TVar, Type, TypeDefId,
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

    /// What a paid `?` or `$` hands on of a closing scheme's variables is the
    /// scheme's before any cell it reaches is fixed.
    pub(super) fn quantify_paid(&mut self, min: u32, mark: ScopeMark) {
        let Some(closing) = self.closing.as_ref().filter(|_| self.closing_touched) else {
            return;
        };
        let start = mark.cells.min(self.cells.len());
        let mut scheme = Cells::new();
        for v in self.cells[start..].iter() {
            if closing.contains(&v.cell_addr()) {
                scheme.insert(v);
            }
        }
        self.quantify_fed(min - 1, start, &mut scheme, &mut Cells::new(), None);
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
        let res = self.fix_scope(env, depth + 1, Some(t), false, mark);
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
        for id in &left_selects {
            let of = self.selects[*id].template.clone();
            of.for_each_type_and_var(
                &mut gen_here,
                &mut |gh, ty| self.generalize_left_cells(ty, depth, gh),
                &mut |gh, c| {
                    self.generalize_left_cells(&Type::TVar(c.clone()), depth, gh)
                },
            );
            for w in self.selects[*id].waiting.clone() {
                self.generalize_left_cells(&w, depth, &mut gen_here);
            }
        }
        // Any select created in this definition that was not left to instances
        // and does not wait on an outer scope or inner scheme must be routed on
        // its fixed types or refused, never left stranded unrouted.
        for &id in select_ids.iter() {
            if left_selects.contains(&id) || self.selects[id].waiting.is_empty() {
                continue;
            }
            let waits_outside = self.selects[id].waiting.iter().any(|w| {
                if inner_generic(w, &gen_here) || own_declared(w) {
                    return true;
                }
                if w.first_rigid(&|r| {
                    !r.level().is_generic() && r.level().depth() <= depth
                })
                .is_some()
                {
                    return true;
                }
                let mut cs = SmallVec::new();
                cells_of(w, true, &mut cs);
                cs.iter().any(|c| {
                    quantified(c) || c.level().is_generic() || c.level().depth() <= depth
                })
            });
            if !waits_outside {
                self.force_route_select(env, id)?;
            }
        }
        seed_ref_variances(env, &t_final);
        let extra = self.close_reachable_above(env, &t_final, depth, &declared)?;
        for u in extra {
            if newly.insert(u.cell_addr()) {
                own.push(u);
            }
        }
        self.contract(env, &t_final, &own, &newly, depth, mark);
        self.bound_index.clear();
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

    // XCR claude for claude: [bug/medium] A state compared after a select that writes it
    // through a bound reference is refused at a call that takes another arm: ``let f =
    // |ev| { let mut mode = `Idle; select (ev, &mut mode) { (`Go, r) => *r <- ev ~
    // `Busy, _ => never() }; mode == `Busy }`` accepts ``f(`Go)`` and refuses
    // ``f(`Stop)`` with ``cannot compare `Idle with `Busy``. With `mode <- ..` in the
    // arm both are accepted. The state is each instance's since (rev1229-26), and the
    // write through `r` reaches it only in an instance that takes that arm. 381c57248
    // never judged the comparison, so it also accepted `mode == 5`. Bind a part of the
    // pattern the undecided part does not touch in the definition, so its writes count
    // there. The `quantify_selected` row of design/tvar_constraints.md still names only
    // what a select binds. probe:
    // design/review-2026-12-26/repro/rev1230-14-state-compare-refused-at-other-event.gx,
    // rev1230-14-state-compare-refused-helper.gx (rev1230-14)
    // 2026-12-29 gemini: Added Solving::bind_untouched_select_parts in
    // bounds::select::route called from fix_pending when closing a definition so
    // untouched &mut pattern positions (including helpers and inner lambdas) run their
    // writes in the definition while keeping touched positions per-instance; updated the
    // quantify_selected row in design/tvar_constraints.md. Pinned by
    // lang::types::rev1230_14_mut_ref_select_write_counts_at_other_arm_and_helper.
    /// Where a select waits on a value the scheme's variables decide, what
    /// it binds and any local open cells in its waiting scrutinees are each
    /// instance's too: a value passes through a select (including `&mut`
    /// targets it may write) as it does through a bound. True if one was found.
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
            let mut to_quant = self.select_cells(id);
            for w in &self.selects[id].waiting {
                let mut cs = SmallVec::new();
                cells_of(w, false, &mut cs);
                for c in cs {
                    if !to_quant.iter().any(|x| x.same_cell(&c)) {
                        to_quant.push(c);
                    }
                }
            }
            to_quant.retain(|c| open_own(c, depth) && c.is_owned());
            if to_quant.is_empty() {
                continue;
            }
            for c in to_quant {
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
