//! What an input's end settles: the open cells of what it made that a later
//! input can reach, decided as the check decides a cell and marked settled.

use crate::{
    AddrSet, GcSlice,
    env::Env,
    typ::{
        Bound, FnType, TVar, Type,
        setops::strictly_identical,
        tvar::{Fresh, Level, would_cycle_open},
    },
};
use ahash::{AHashMap, AHashSet};
use anyhow::Result;
use poolshark::local::LPooled;
use smallvec::SmallVec;

/// `below` less each decided bound holding ⊥ in a part that another decided
/// bound contains: it adds no value to a witness (`Array<_>` beside
/// `Array<i64>`). Of two that contain each other the first stays.
fn joined_lower<'a>(env: &Env, below: &'a [Type]) -> Result<LPooled<Vec<&'a Type>>> {
    let holds_bottom = |l: &Type| {
        l.has_bottom()
            && !l.with_deref(|l| matches!(l, Some(Type::Bottom)))
            && !l.has_unbound()
    };
    let mut kept: LPooled<Vec<&Type>> = LPooled::take();
    for (i, l) in below.iter().enumerate() {
        let mut contained = false;
        if below.len() > 1 && holds_bottom(l) {
            for (j, k) in below.iter().enumerate() {
                if j != i
                    && !k.has_unbound()
                    && k.decided_holds(env, l)?
                    && (j < i || !l.decided_holds(env, k)?)
                {
                    contained = true;
                    break;
                }
            }
        }
        if !contained {
            kept.push(l)
        }
    }
    Ok(kept)
}

/// What an open cell settles to ([`TVar::own_witness`]).
enum Witness {
    /// The union of its lower bounds.
    Lower(Type),
    /// A conjunct every other conjunct contains.
    Conjunct(Type),
}

impl Witness {
    /// The witness with a conjunct's generic cells copied and its live
    /// cells shared.
    fn shared(self) -> Type {
        match self {
            Witness::Lower(w) => w,
            Witness::Conjunct(c) => {
                c.reset_tvars_int(&mut LPooled::take(), Fresh::Generic).unwrap_or(c)
            }
        }
    }
}

impl TVar {
    /// [`Self::own_witness`], a conjunct's generic cells copied (a stored
    /// scheme's cells must not join live inference) and its live cells
    /// shared, so it keeps its relations.
    pub(crate) fn witness(&self, env: &Env) -> Result<std::result::Result<Type, bool>> {
        Ok(self.own_witness(env)?.map(Witness::shared))
    }

    /// The union of the cell's lower bounds, else the narrowest conjunct
    /// every other conjunct contains, its cells its own. `Err(true)` when
    /// there is none, `Err(false)` when no conjunct could be one (all
    /// traits or self-referential, or a set only `Singleton` refuses: a
    /// member would do, and no walk here can choose it). Bound and
    /// unbounded cells have none.
    fn own_witness(&self, env: &Env) -> Result<std::result::Result<Witness, bool>> {
        let (cons, below) = {
            let cell = self.cell();
            let cell = cell.read();
            if cell.binding.is_some() || (cell.above.is_empty() && cell.lower.is_empty())
            {
                return Ok(Err(false));
            }
            (SmallVec::<[Type; 1]>::from(cell.above.all()), cell.lower.clone())
        };
        let cell = self.cell();
        if !below.is_empty() {
            if below.iter().any(|l| would_cycle_open(&cell, l)) {
                return Ok(Err(false));
            }
            let below = joined_lower(env, &below)?;
            let w = Type::union(env, &below)?;
            for c in cons.iter() {
                if !c.decided_holds(env, &w)? {
                    return Ok(Err(true));
                }
            }
            return Ok(Ok(Witness::Lower(w)));
        }
        let mut candidates = false;
        'cand: for c in cons.iter() {
            // A trait conjunct is a predicate, not a binding, and a
            // conjunct reaching this cell has no finite witness.
            if c.is_predicate() || c.is_trait_ref(env) || would_cycle_open(&cell, c) {
                continue;
            }
            for o in cons.iter() {
                if !o.decided_holds(env, c)? {
                    // `Singleton` refuses the set, not its members: one of
                    // them may still fit
                    candidates |= !matches!(o, Type::Bound(Bound::Singleton));
                    continue 'cand;
                }
            }
            return Ok(Ok(Witness::Conjunct(c.clone())));
        }
        let type_cons: SmallVec<[Type; 4]> = cons
            .iter()
            .filter(|c| {
                !c.is_predicate() && !c.is_trait_ref(env) && !would_cycle_open(&cell, c)
            })
            .cloned()
            .collect();
        if type_cons.len() > 1
            && let Some(m) = super::bounds::meet_types(env, &type_cons)
            && !would_cycle_open(&cell, &m)
        {
            let mut fits = true;
            for o in cons.iter() {
                if !o.decided_holds(env, &m)? {
                    fits = false;
                    break;
                }
            }
            if fits {
                return Ok(Ok(Witness::Conjunct(m)));
            }
        }
        Ok(Err(candidates))
    }
}

impl FnType {
    /// Every cell the signature reaches, through bindings and conjuncts,
    /// by address.
    /// [`FnType::reached_cells`] for a type.
    #[doc(hidden)]
    pub fn reached_cells(&self, out: &mut AHashMap<usize, TVar>) {
        let mut nodes: LPooled<AddrSet> = LPooled::take();
        self.for_each_type(&mut |t| reached(t, out, &mut nodes))
    }
}

/// The end of the check of an input (a REPL input, a script, a dynamic
/// load), over `types`, each paired with whether a later input can reach
/// it: every open top-level cell of the input's own they reach settles as
/// a terminal settle does, to ⊥ where nothing bounds it, and is
/// [`CellFact::Settled`], and surviving monomorphic functions are refused
/// when a return holds a type-directed cell settled to ⊥. A scheme's cells
/// stay open, as do a quantifier of a function type they hold and what its
/// bound reaches: each use copies them. Each part is walked once, whichever
/// type reaches it first; a refusal comes with the index of that type.
pub fn settle_input(
    env: &Env,
    types: &[(&Type, bool)],
) -> std::result::Result<(), (usize, anyhow::Error)> {
    let mut seen: LPooled<AddrSet> = LPooled::take();
    let mut nodes: LPooled<AddrSet> = LPooled::take();
    let mut reached: LPooled<Vec<(usize, TVar)>> = LPooled::take();
    let mut walked: LPooled<AHashSet<usize>> = LPooled::take();
    let mut quantifiers: LPooled<AHashMap<usize, TVar>> = LPooled::take();
    let collect_quantifiers =
        |t: &Type,
         walked: &mut AHashSet<usize>,
         quantifiers: &mut AHashMap<usize, TVar>| {
            let mut added: LPooled<Vec<TVar>> = LPooled::take();
            t.quantifiers_seen(true, walked, &mut |_, tv| {
                if let Some(open) = tv.open_cell()
                    && quantifiers.insert(open.cell_addr(), open.clone()).is_none()
                {
                    added.push(open);
                }
            });
            for tv in added.iter() {
                for c in tv.cell_above().iter() {
                    reached_cells(c, quantifiers)
                }
            }
        };
    for (i, (t, _)) in types.iter().enumerate() {
        reach_new(t, i, &mut seen, &mut nodes, &mut reached);
        collect_quantifiers(t, &mut walked, &mut quantifiers);
    }
    let mut k = 0;
    while k < reached.len() {
        let (i, tv) = reached[k].clone();
        k += 1;
        if tv.level() != Level::Top
            || tv.earlier_task()
            || quantifiers.contains_key(&tv.cell_addr())
        {
            continue;
        }
        if !tv.is_bound() && !tv.is_rigid() {
            super::bounds::settle_left(env, &tv).map_err(|e| (i, e))?
        }
        if let Some(b) = tv.binding() {
            collect_quantifiers(&b, &mut walked, &mut quantifiers);
            reach_new(&b, i, &mut seen, &mut nodes, &mut reached);
        }
    }
    let mut bottom_td: LPooled<AddrSet> = LPooled::take();
    for (_, tv) in reached.iter() {
        if tv.level() == Level::Top
            && !tv.earlier_task()
            && !quantifiers.contains_key(&tv.cell_addr())
            && tv
                .cell_above()
                .iter()
                .any(|p| matches!(p, Type::Bound(Bound::Concrete | Bound::Function)))
            && tv
                .binding()
                .is_some_and(|b| b.with_deref(|t| matches!(t, Some(Type::Bottom))))
        {
            bottom_td.insert(tv.cell_addr());
        }
    }
    if !bottom_td.is_empty() {
        let mut seen: LPooled<AddrSet> = LPooled::take();
        for (i, (t, survives)) in types.iter().enumerate() {
            if *survives && let Some(tv) = first_bottom_td(t, &bottom_td, &mut seen) {
                return super::bounds::refuse_bottom_type_directed(&tv, true)
                    .map_err(|e| (i, e));
            }
        }
    }
    for (_, tv) in reached.iter() {
        if tv.level() == Level::Top
            && !tv.earlier_task()
            && !quantifiers.contains_key(&tv.cell_addr())
        {
            tv.mark_settled();
        }
    }
    Ok(())
}

/// Mark every already-bound non-generic cell from this task reached from
/// the types visited by `walk` (outside function-type quantifiers and
/// function `throws` cells) as [`CellFact::Settled`].
pub fn mark_decided_settled(walk: impl FnOnce(&mut dyn FnMut(&Type))) {
    let mut seen: LPooled<AddrSet> = LPooled::take();
    let mut nodes: LPooled<AddrSet> = LPooled::take();
    let mut reached: LPooled<Vec<(usize, TVar)>> = LPooled::take();
    let mut walked: LPooled<AHashSet<usize>> = LPooled::take();
    let mut quantifiers: LPooled<AHashMap<usize, TVar>> = LPooled::take();
    walk(&mut |t| {
        walk_reached_inner(t, &mut nodes, false, &mut |tv| {
            let new = seen.insert(tv.cell_addr());
            if new {
                reached.push((0, tv.clone()));
            }
            new
        });
        let mut added: LPooled<Vec<TVar>> = LPooled::take();
        t.quantifiers_seen(true, &mut walked, &mut |_, tv| {
            if let Some(open) = tv.open_cell()
                && quantifiers.insert(open.cell_addr(), open.clone()).is_none()
            {
                added.push(open);
            }
        });
        for tv in added.iter() {
            for c in tv.cell_above().iter() {
                reached_cells(c, &mut quantifiers)
            }
        }
    });
    for (_, tv) in reached.iter() {
        if !tv.level().is_generic()
            && tv.is_bound()
            && !tv.earlier_task()
            && !quantifiers.contains_key(&tv.cell_addr())
        {
            tv.mark_settled();
        }
    }
}

/// The first cell in `bottom_td` reachable from a surviving binding's type `t`.
fn first_bottom_td(t: &Type, bottom_td: &AddrSet, seen: &mut AddrSet) -> Option<TVar> {
    crate::stack::ensure_sufficient(|| match t {
        Type::TVar(tv) => {
            let addr = tv.cell_addr();
            if bottom_td.contains(&addr) {
                return Some(tv.clone());
            }
            if !seen.insert(addr) {
                return None;
            }
            tv.binding().and_then(|b| first_bottom_td(&b, bottom_td, seen))
        }
        Type::Fn(ft) => {
            if let Some(n) = t.shared_identity()
                && !seen.insert(n)
            {
                return None;
            }
            let mut found = None;
            ft.for_each_type(&mut |c| {
                if found.is_none() {
                    found = first_bottom_td(c, bottom_td, seen);
                }
            });
            found
        }
        other => {
            if let Some(n) = other.shared_identity()
                && !seen.insert(n)
            {
                return None;
            }
            let mut found = None;
            other.for_each_child(&mut |c| {
                if found.is_none() {
                    found = first_bottom_td(c, bottom_td, seen);
                }
            });
            found
        }
    })
}

/// Visits every cell `t` reaches, through bindings, conjuncts and lower
/// bounds, entering a cell only when `first` says it is met for the first
/// time; `nodes` holds the shared nodes already walked.
fn walk_reached(t: &Type, nodes: &mut AddrSet, first: &mut dyn FnMut(&TVar) -> bool) {
    walk_reached_inner(t, nodes, true, first)
}

fn walk_reached_inner(
    t: &Type,
    nodes: &mut AddrSet,
    include_throws: bool,
    first: &mut dyn FnMut(&TVar) -> bool,
) {
    crate::stack::ensure_sufficient(|| match t {
        Type::TVar(tv) => {
            if first(tv) {
                let (bound, cons, below) = {
                    let cell = tv.cell();
                    let cell = cell.read();
                    (
                        cell.binding.clone(),
                        SmallVec::<[Type; 1]>::from(cell.above.all()),
                        cell.lower.clone(),
                    )
                };
                for t in bound.iter().chain(cons.iter()).chain(below.iter()) {
                    walk_reached_inner(t, nodes, include_throws, first)
                }
            }
        }
        t if t.shared_identity().is_some_and(|n| !nodes.insert(n)) => (),
        Type::Fn(ft) if include_throws => {
            ft.for_each_type(&mut |t| walk_reached_inner(t, nodes, true, first))
        }
        Type::Fn(ft) => {
            for a in ft.args.iter() {
                walk_reached_inner(&a.typ, nodes, false, first);
                if let Some(d) = a.kind.own_default() {
                    walk_reached_inner(d, nodes, false, first);
                }
            }
            if let Some(v) = &ft.vargs {
                walk_reached_inner(v, nodes, false, first);
            }
            walk_reached_inner(&ft.rtype, nodes, false, first);
        }
        t => {
            t.for_each_child(&mut |c| walk_reached_inner(c, nodes, include_throws, first))
        }
    })
}

/// [`reached`], each cell met for the first time pushed with `owner`.
fn reach_new(
    t: &Type,
    owner: usize,
    seen: &mut AddrSet,
    nodes: &mut AddrSet,
    out: &mut Vec<(usize, TVar)>,
) {
    walk_reached(t, nodes, &mut |tv| {
        let new = seen.insert(tv.cell_addr());
        if new {
            out.push((owner, tv.clone()));
        }
        new
    })
}

impl Type {
    /// [`FnType::reached_cells`] for a type.
    #[doc(hidden)]
    pub fn reached_cells(&self, out: &mut AHashMap<usize, TVar>) {
        reached_cells(self, out)
    }

    /// The type variable, first by name, that stands in this type outside
    /// every function type, bound or not (a declaration's variable, whatever
    /// a use has bound it to): a typedef as its expansion, an abstract
    /// type's parameters included. A typedef met again inside itself over
    /// other parameters, or one that does not resolve, stands its
    /// parameters there.
    #[doc(hidden)]
    pub fn variable_outside_functions(&self, env: &Env) -> Option<TVar> {
        let mut out: LPooled<AHashMap<usize, TVar>> = LPooled::take();
        self.variables_outside_functions(env, &mut out);
        out.values().min_by(|a, b| a.name.cmp(&b.name)).cloned()
    }

    /// Every type variable [`Self::variable_outside_functions`] finds,
    /// keyed by its cell.
    #[doc(hidden)]
    pub(crate) fn variables_outside_functions(
        &self,
        env: &Env,
        out: &mut AHashMap<usize, TVar>,
    ) {
        OutsideFunctions { env, expanding: Expanding::default(), nodes: LPooled::take() }
            .walk(self, out);
    }
}

/// The typedefs a walk is expanding, by key, with their parameters.
#[derive(Default)]
struct Expanding(SmallVec<[(super::TypeDefId, GcSlice<Type>); 4]>);

/// How a walk meets a reference to a typedef ([`Expanding::meets`]).
enum Meeting {
    /// Not being expanded.
    Fresh,
    /// Inside its own expansion over its own parameters.
    Again,
    /// Inside its own expansion over other parameters.
    Grown,
}

impl Expanding {
    fn meets(&self, key: super::TypeDefId, params: &[Type]) -> Meeting {
        match self.0.iter().find(|(k, _)| *k == key) {
            None => Meeting::Fresh,
            Some((_, p))
                if p.len() == params.len()
                    && p.iter()
                        .zip(params.iter())
                        .all(|(p, q)| strictly_identical(p, q)) =>
            {
                Meeting::Again
            }
            Some(_) => Meeting::Grown,
        }
    }
}

/// [`Type::variable_outside_functions`]' walk: each shared composite once.
struct OutsideFunctions<'a> {
    env: &'a Env,
    expanding: Expanding,
    nodes: LPooled<AddrSet>,
}

impl OutsideFunctions<'_> {
    fn walk(&mut self, t: &Type, out: &mut AHashMap<usize, TVar>) {
        crate::stack::ensure_sufficient(|| match t {
            Type::TVar(tv) => {
                out.insert(tv.cell_addr(), tv.clone());
            }
            t if t.shared_identity().is_some_and(|n| !self.nodes.insert(n)) => (),
            Type::Fn(_) => (),
            Type::Ref(tr) => match t.lookup_ref_probe(self.env) {
                Some((key, whole)) => match self.expanding.meets(key, &tr.params) {
                    Meeting::Again => (),
                    Meeting::Grown => tr.params.iter().for_each(|p| self.walk(p, out)),
                    Meeting::Fresh => {
                        self.expanding.0.push((key, tr.params.clone()));
                        self.walk(&whole, out);
                        self.expanding.0.pop();
                    }
                },
                None => tr.params.iter().for_each(|p| self.walk(p, out)),
            },
            t => t.for_each_child(&mut |c| self.walk(c, out)),
        })
    }
}

fn reached_cells(t: &Type, out: &mut AHashMap<usize, TVar>) {
    reached(t, out, &mut LPooled::take())
}

/// `reached_cells`, each shared composite walked once (`nodes`).
fn reached(t: &Type, out: &mut AHashMap<usize, TVar>, nodes: &mut AddrSet) {
    walk_reached(t, nodes, &mut |tv| out.insert(tv.cell_addr(), tv.clone()).is_none())
}

/// The cells `t` holds as positions, through bindings, never through
/// conjuncts.
#[doc(hidden)]
pub fn position_cells(t: &Type, out: &mut AHashMap<usize, TVar>) {
    walk_positions(t, &mut LPooled::take(), &mut |tv| {
        out.insert(tv.cell_addr(), tv.clone()).is_none()
    })
}

/// Visits the cells `t` holds as positions, entering a cell's binding
/// only when `first` says the cell is met for the first time; `nodes`
/// holds the shared nodes already walked.
fn walk_positions(
    t: &Type,
    nodes: &mut AHashSet<usize>,
    first: &mut dyn FnMut(&TVar) -> bool,
) {
    crate::stack::ensure_sufficient(|| match t {
        Type::TVar(tv) => {
            if first(tv)
                && let Some(b) = tv.binding()
            {
                walk_positions(&b, nodes, first)
            }
        }
        t if t.shared_identity().is_some_and(|n| !nodes.insert(n)) => (),
        Type::Fn(ft) => ft.for_each_part(&mut |t, constraint| {
            if !constraint {
                walk_positions(t, nodes, first)
            }
        }),
        t => t.for_each_child(&mut |c| walk_positions(c, nodes, first)),
    })
}

impl Type {
    /// This type fixed for a value to carry: every cell resolved, an open
    /// one to its bounds' witness, else ⊥ (a value minted where the check
    /// left a parameter undecided carries no cell a later check could
    /// still decide).
    pub fn frozen(&self, env: &Env) -> Type {
        if self.tvar_free() {
            return self.clone();
        }
        struct State<'e> {
            env: &'e Env,
            /// Each cell's fixed type, by address, with the cell held so a
            /// witness's fresh cell keeps its address for the walk.
            cells: LPooled<AHashMap<usize, (TVar, Type)>>,
            /// Memoized composite results keyed by `node_addr` when no active
            /// cyclic cell was hit beneath them.
            nodes: LPooled<AHashMap<usize, (Type, Option<Type>)>>,
            active_cells: SmallVec<[usize; 4]>,
            hit_active: bool,
        }
        impl State<'_> {
            /// `None` where nothing beneath holds a cell.
            fn go(&mut self, t: &Type) -> Option<Type> {
                if t.tvar_free() {
                    return None;
                }
                crate::stack::ensure_sufficient(|| match t {
                    Type::TVar(tv) => {
                        let addr = tv.cell_addr();
                        if self.active_cells.contains(&addr) {
                            self.hit_active = true;
                            return Some(Type::Bottom);
                        }
                        if let Some((_, fixed)) = self.cells.get(&addr) {
                            return Some(fixed.clone());
                        }
                        self.active_cells.push(addr);
                        let prev_hit = std::mem::replace(&mut self.hit_active, false);
                        let r = match tv.binding() {
                            Some(b) => self.go(&b).unwrap_or(b),
                            None => match tv.witness(self.env) {
                                Ok(Ok(w)) => self.go(&w).unwrap_or(w),
                                _ => Type::Bottom,
                            },
                        };
                        let inner_hit = self.hit_active;
                        self.hit_active = prev_hit || inner_hit;
                        self.active_cells.pop();
                        if !inner_hit {
                            self.cells.insert(addr, (tv.clone(), r.clone()));
                        }
                        Some(r)
                    }
                    t => {
                        let key = super::node_addr(t);
                        if let Some(k) = key
                            && let Some((_, cached)) = self.nodes.get(&k)
                        {
                            return cached.clone();
                        }
                        let prev_hit = std::mem::replace(&mut self.hit_active, false);
                        let r = t.cow_children(&mut |c| self.go(c));
                        let inner_hit = self.hit_active;
                        self.hit_active = prev_hit || inner_hit;
                        if !inner_hit && let Some(k) = key {
                            self.nodes.insert(k, (t.clone(), r.clone()));
                        }
                        r
                    }
                })
            }
        }
        let mut st = State {
            env,
            cells: LPooled::take(),
            nodes: LPooled::take(),
            active_cells: SmallVec::new(),
            hit_active: false,
        };
        st.go(self).unwrap_or_else(|| self.clone())
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::Gc;
    use arcstr::literal;
    use triomphe::Arc;

    #[test]
    fn settle_input_settles_and_marks_reached_cells() {
        let env = Env::default();
        let inner = TVar::empty_named(literal!("a1"));
        inner.set_level(Level::Top);
        let leaf = TVar::empty_named(literal!("a2"));
        leaf.set_level(Level::Top);
        inner.cell().write().lower.push(Type::Array(Gc::new(Type::TVar(leaf.clone()))));

        let top = TVar::empty_named(literal!("w"));
        top.set_level(Level::Top);
        top.cell().write().lower.push(Type::Array(Gc::new(Type::TVar(inner.clone()))));

        let t = Type::TVar(top.clone());
        settle_input(&env, &[(&t, true)]).unwrap();

        let Some(Type::Array(ref outer)) = top.binding() else {
            panic!("expected Array binding on top cell, got {:?}", top.binding());
        };
        let Type::TVar(c1) = &**outer else {
            panic!("expected TVar in Array binding, got {outer}");
        };
        let Some(Type::Array(ref nested)) = c1.binding() else {
            panic!("expected inner cell to be settled to Array, got {:?}", c1.binding());
        };
        let Type::TVar(c2) = &**nested else {
            panic!("expected nested TVar in Array binding, got {nested}");
        };
        assert!(c2.settled_bottom());
    }

    #[test]
    fn witness_copies_generic_cells_leaving_scheme_open() {
        let env = Env::default();
        let gen1 = TVar::empty_named(literal!("a1"));
        gen1.set_level(Level::Generic);
        let top = TVar::empty_named(literal!("w"));
        top.set_level(Level::Top);
        top.add_cell_constraint(Type::Array(Gc::new(Type::TVar(gen1.clone()))));

        let w = top.witness(&env).unwrap().unwrap();
        let Type::Array(ref elem) = w else {
            panic!("expected Array witness, got {w}");
        };
        let Type::TVar(copy1) = &**elem else {
            panic!("expected fresh TVar in witness, got {elem}");
        };
        assert!(!copy1.same_cell(&gen1));
        assert!(!gen1.is_bound());
    }

    #[test]
    fn settled_fn_return_shared_across_param_and_top_level_is_refused() {
        use crate::typ::{Bound, FnArgKind, FnArgType, FnType};
        let env = Env::default();
        let a = TVar::empty_named(literal!("a"));
        a.set_level(Level::Top);
        a.add_cell_constraint(Type::Bound(Bound::Concrete));
        let b = TVar::empty_named(literal!("b"));
        b.set_level(Level::Top);
        b.add_cell_constraint(Type::Bound(Bound::Concrete));

        let shared_g = Type::Fn(Gc::new(FnType {
            args: GcSlice::from_iter([]),
            vargs: None,
            rtype: Type::TVar(a.clone()),
            quantifiers: Arc::from_iter([]),
            throws: Type::Bottom,
            explicit_throws: false,
            lambda_ids: Default::default(),
        }));
        let wrapper = Type::Fn(Gc::new(FnType {
            args: GcSlice::from_iter([FnArgType {
                kind: FnArgKind::Positional { name: Some(literal!("y")) },
                typ: Type::TVar(a.clone()),
            }]),
            vargs: None,
            rtype: shared_g.clone(),
            quantifiers: Arc::from_iter([]),
            throws: Type::Bottom,
            explicit_throws: false,
            lambda_ids: Default::default(),
        }));
        let keep_b = Type::Fn(Gc::new(FnType {
            args: GcSlice::from_iter([FnArgType {
                kind: FnArgKind::Positional { name: Some(literal!("z")) },
                typ: Type::TVar(b.clone()),
            }]),
            vargs: None,
            rtype: Type::TVar(b.clone()),
            quantifiers: Arc::from_iter([]),
            throws: Type::Bottom,
            explicit_throws: false,
            lambda_ids: Default::default(),
        }));
        let pair = Type::Tuple(GcSlice::from_iter([wrapper, shared_g, keep_b]));
        assert!(settle_input(&env, &[(&pair, true)]).is_err());
    }

    #[test]
    fn witness_meets_overlapping_type_conjuncts() {
        use crate::typ::{Bound, cast::tests::parsed};
        let (env, _) = crate::typ::cast::tests::typed(
            &[
                ("Int", "[i32, i64, u32, u64, v32, v64, z32, z64]"),
                ("Real", "[f32, f64, decimal]"),
                ("Number", "[Int, Real]"),
            ],
            "null",
        );
        let tv = TVar::empty_named(literal!("v"));
        tv.set_level(Level::Top);
        tv.add_cell_constraint(Type::Bound(Bound::Concrete));
        tv.add_cell_constraint(Type::Bound(Bound::NoError));
        tv.add_cell_constraint(parsed(&env, "Number"));
        tv.add_cell_constraint(parsed(&env, "[i64, string]"));
        let w = tv.witness(&env).unwrap().unwrap();
        assert_eq!(w, Type::Primitive(netidx_value::Typ::I64.into()));
    }

    #[test]
    fn settled_fn_return_only_exempts_uninhabited_required_params() {
        use crate::typ::{Bound, DefaultType, FnArgKind, FnArgType, FnType};
        use netidx_value::Typ;
        let env = Env::default();
        let make_fn = |args: Vec<FnArgType>, vargs: Option<Type>, ret: Type| {
            Type::Fn(Gc::new(FnType {
                args: GcSlice::from_iter(args),
                vargs,
                rtype: ret,
                quantifiers: Arc::from_iter([]),
                throws: Type::Bottom,
                explicit_throws: false,
                lambda_ids: Default::default(),
            }))
        };
        let fresh_td = || {
            let a = TVar::empty_named(literal!("a"));
            a.set_level(Level::Top);
            a.add_cell_constraint(Type::Bound(Bound::Concrete));
            a
        };
        let i64_ty = Type::Primitive(Typ::I64.into());
        // Inhabited parameter shapes containing `'a` must NOT exempt `'a`.
        let mk_union =
            |a: &Type| Type::Set(GcSlice::from_iter([i64_ty.clone(), a.clone()]));
        let mk_array = |a: &Type| Type::Array(Gc::new(a.clone()));
        let mk_fn = |a: &Type| {
            make_fn(
                vec![FnArgType {
                    kind: FnArgKind::Positional { name: None },
                    typ: a.clone(),
                }],
                None,
                i64_ty.clone(),
            )
        };
        let builders: [&dyn Fn(&Type) -> Type; 3] = [&mk_union, &mk_array, &mk_fn];
        for mk_param in builders {
            let a = fresh_td();
            let ta = Type::TVar(a);
            let f = make_fn(
                vec![FnArgType {
                    kind: FnArgKind::Positional { name: Some(literal!("x")) },
                    typ: mk_param(&ta),
                }],
                None,
                ta.clone(),
            );
            assert!(
                settle_input(&env, &[(&f, true)]).is_err(),
                "expected refusal for inhabited param in {f}"
            );
        }
        // Optional labeled param and vargs must NOT exempt `'a`.
        {
            let a = fresh_td();
            let ta = Type::TVar(a);
            let f = make_fn(
                vec![FnArgType {
                    kind: FnArgKind::Labeled {
                        name: literal!("x"),
                        default: Some(DefaultType::Param),
                    },
                    typ: ta.clone(),
                }],
                None,
                ta.clone(),
            );
            assert!(settle_input(&env, &[(&f, true)]).is_err());
        }
        {
            let a = fresh_td();
            let ta = Type::TVar(a);
            let f = make_fn(vec![], Some(ta.clone()), ta.clone());
            assert!(settle_input(&env, &[(&f, true)]).is_err());
        }
        // Unrelated `Bottom` param must NOT exempt `'a`.
        {
            let a = fresh_td();
            let ta = Type::TVar(a);
            let f = make_fn(
                vec![FnArgType {
                    kind: FnArgKind::Positional { name: Some(literal!("x")) },
                    typ: Type::Bottom,
                }],
                None,
                ta.clone(),
            );
            assert!(settle_input(&env, &[(&f, true)]).is_err());
        }
        // Product containing `'a` is also refused (Simplification 1: any surviving
        // binding holding an undecided Concrete/Function cell requires annotation).
        {
            let a = fresh_td();
            let ta = Type::TVar(a);
            let f = make_fn(
                vec![FnArgType {
                    kind: FnArgKind::Positional { name: Some(literal!("x")) },
                    typ: Type::Tuple(GcSlice::from_iter([ta.clone(), i64_ty.clone()])),
                }],
                None,
                ta.clone(),
            );
            assert!(settle_input(&env, &[(&f, true)]).is_err());
        }
    }
}
