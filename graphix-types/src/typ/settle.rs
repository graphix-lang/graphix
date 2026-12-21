//! What an input's end settles: the open cells of what it made that a later
//! input can reach, decided as the check decides a cell and marked settled.

use crate::{
    AddrSet, TypSlice,
    env::Env,
    typ::{
        Bound, FnType, PinnedNodeSet, TVar, Type,
        setops::strictly_identical,
        tvar::{Fresh, Level, would_cycle_open_tv},
    },
};
use ahash::{AHashMap, AHashSet};
use anyhow::Result;
use arcstr::ArcStr;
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
        let Some((cons, below)) = self.peek(|cell| {
            if cell.binding.is_some() || (cell.above.is_empty() && cell.lower.is_empty())
            {
                None
            } else {
                Some((SmallVec::<[Type; 1]>::from(cell.above.all()), cell.lower.clone()))
            }
        }) else {
            return Ok(Err(false));
        };
        if !below.is_empty() {
            if below.iter().any(|l| would_cycle_open_tv(self, l)) {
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
            if c.is_predicate() || c.is_trait_ref(env) || would_cycle_open_tv(self, c) {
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
        Ok(Err(candidates))
    }
}

impl FnType {
    /// Every cell the signature reaches, through bindings and conjuncts,
    /// by address.
    /// [`FnType::reached_cells`] for a type.
    #[doc(hidden)]
    pub fn reached_cells(&self, out: &mut AHashMap<usize, TVar>) {
        if self.is_tvar_free() {
            return;
        }
        let mut nodes = PinnedNodeSet::new();
        self.for_each_type(&mut |t| reached(t, out, &mut nodes))
    }
}

/// The end of the check of an input (a REPL input, a script, a dynamic
/// load), over `types`: every open top-level cell of the input's own they
/// reach settles as a terminal settle does, to ⊥ where nothing bounds it,
/// and is [`CellFact::Settled`]. A scheme's cells stay open, as do a
/// quantifier of a function type they hold and what its bound reaches: each
/// use copies them. Each part is walked once, whichever type reaches it
/// first; a refusal comes with the index of that type.
pub fn settle_input(
    env: &Env,
    types: &[&Type],
) -> std::result::Result<(), (usize, anyhow::Error)> {
    let mut seen: LPooled<AddrSet> = LPooled::take();
    let mut nodes = PinnedNodeSet::new();
    let mut reached: LPooled<Vec<(usize, TVar)>> = LPooled::take();
    let mut walked = PinnedNodeSet::new();
    let mut conjuncts: LPooled<AddrSet> = LPooled::take();
    let mut quantifiers: LPooled<AHashMap<usize, TVar>> = LPooled::take();
    let collect_quantifiers =
        |t: &Type,
         walked: &mut PinnedNodeSet,
         conjuncts: &mut AddrSet,
         quantifiers: &mut AHashMap<usize, TVar>| {
            let mut added: LPooled<Vec<TVar>> = LPooled::take();
            t.quantifiers_seen(true, walked, conjuncts, &mut |_, tv| {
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
    for (i, t) in types.iter().enumerate() {
        reach_new(t, i, &mut seen, &mut nodes, &mut reached);
        collect_quantifiers(t, &mut walked, &mut conjuncts, &mut quantifiers);
    }
    let mut k = 0;
    while k < reached.len() {
        let (i, tv) = reached[k].clone();
        k += 1;
        if tv.level() != Level::Top
            || !tv.is_owned()
            || quantifiers.contains_key(&tv.cell_addr())
        {
            continue;
        }
        if !tv.is_bound() {
            super::bounds::settle_left(env, &tv).map_err(|e| (i, e))?
        }
        if let Some(b) = tv.binding() {
            collect_quantifiers(&b, &mut walked, &mut conjuncts, &mut quantifiers);
            reach_new(&b, i, &mut seen, &mut nodes, &mut reached);
        }
    }
    for (_, tv) in reached.iter() {
        if tv.level() == Level::Top
            && tv.is_owned()
            && !quantifiers.contains_key(&tv.cell_addr())
        {
            tv.settle_at_input_end();
        }
    }
    Ok(())
}

/// Visits every cell `t` reaches, through bindings, conjuncts and lower
/// bounds, entering a cell only when `first` says it is met for the first
/// time; `nodes` holds the shared nodes already walked.
fn walk_reached(
    t: &Type,
    nodes: &mut PinnedNodeSet,
    first: &mut dyn FnMut(&TVar) -> bool,
) {
    walk_reached_inner(t, nodes, true, first)
}

fn walk_reached_inner(
    t: &Type,
    nodes: &mut PinnedNodeSet,
    include_throws: bool,
    first: &mut dyn FnMut(&TVar) -> bool,
) {
    if t.is_tvar_free() {
        return;
    }
    crate::stack::ensure_sufficient(|| match t {
        Type::Scheme(sr) => {
            if nodes.insert_id(sr.slot_addr()) {
                for t in sr.bounds().iter().chain(sr.lower().iter()) {
                    walk_reached_inner(t, nodes, include_throws, first)
                }
                if sr.has_external_vars() && nodes.insert_id(sr.graph().graph_addr()) {
                    sr.graph().for_each_external(&mut |ext| {
                        walk_reached_inner(ext, nodes, include_throws, first)
                    });
                }
            }
        }
        Type::TVar(tv) => {
            if first(tv) {
                let (bound, cons, below) = tv.peek(|cell| {
                    (
                        cell.binding.clone(),
                        SmallVec::<[Type; 1]>::from(cell.above.all()),
                        cell.lower.clone(),
                    )
                });
                for t in bound.iter().chain(cons.iter()).chain(below.iter()) {
                    walk_reached_inner(t, nodes, include_throws, first)
                }
            }
        }
        t if !nodes.visit_node(t) => (),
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
    nodes: &mut PinnedNodeSet,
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
    /// The first type variable occurring outside every `Type::Fn` in `self`
    /// (sorted by name): `val` declarations forbid open variables outside a
    /// function type.
    pub fn variable_outside_functions(&self, env: &Env) -> Option<ArcStr> {
        let mut out: LPooled<AHashSet<ArcStr>> = LPooled::take();
        OutsideFunctions {
            env,
            expanding: Expanding::default(),
            seen_refs: LPooled::take(),
            nodes: PinnedNodeSet::new(),
        }
        .walk(self, &mut out);
        out.drain().min()
    }
}

/// The typedefs a walk is expanding, by key, with their parameters.
#[derive(Default)]
struct Expanding(SmallVec<[(super::TypeDefId, TypSlice<Type>); 4]>);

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

/// [`Type::variable_outside_functions`]' walk: each shared composite and each
/// applied typedef expanded once.
struct OutsideFunctions<'a> {
    env: &'a Env,
    expanding: Expanding,
    seen_refs: LPooled<super::trait_dispatch::Expanded>,
    nodes: PinnedNodeSet,
}

impl OutsideFunctions<'_> {
    fn walk(&mut self, t: &Type, out: &mut AHashSet<ArcStr>) {
        crate::stack::ensure_sufficient(|| match t {
            Type::TVar(tv) => {
                out.insert(tv.name.clone());
            }
            Type::Scheme(sr) => {
                out.insert(sr.name().clone());
            }
            Type::Param(name) => {
                out.insert(name.clone());
            }
            t if !self.nodes.visit_node(t) => (),
            Type::Fn(_) => (),
            Type::Ref(tr) => match tr.resolve_peek(self.env).map(|d| d.def_key()) {
                Some(key) => match self.expanding.meets(key, &tr.params) {
                    Meeting::Again => (),
                    Meeting::Grown => tr.params.iter().for_each(|p| self.walk(p, out)),
                    Meeting::Fresh => {
                        if !super::trait_dispatch::first_expansion(
                            &mut self.seen_refs,
                            key,
                            &tr.params,
                        ) {
                            return;
                        }
                        if let Some((_, whole)) = t.lookup_ref_probe(self.env) {
                            self.expanding.0.push((key, tr.params.clone()));
                            self.walk(&whole, out);
                            self.expanding.0.pop();
                        } else {
                            tr.params.iter().for_each(|p| self.walk(p, out));
                        }
                    }
                },
                None => tr.params.iter().for_each(|p| self.walk(p, out)),
            },
            t => t.for_each_child(&mut |c| self.walk(c, out)),
        })
    }
}

fn reached_cells(t: &Type, out: &mut AHashMap<usize, TVar>) {
    if t.is_tvar_free() {
        return;
    }
    reached(t, out, &mut PinnedNodeSet::new())
}

/// `reached_cells`, each shared composite walked once (`nodes`).
fn reached(t: &Type, out: &mut AHashMap<usize, TVar>, nodes: &mut PinnedNodeSet) {
    walk_reached(t, nodes, &mut |tv| out.insert(tv.cell_addr(), tv.clone()).is_none())
}

/// The cells `t` holds as positions, through bindings, never through
/// conjuncts.
#[doc(hidden)]
pub fn position_cells(t: &Type, out: &mut AHashMap<usize, TVar>) {
    if t.is_tvar_free() {
        return;
    }
    walk_positions(t, &mut PinnedNodeSet::new(), &mut |tv| {
        out.insert(tv.cell_addr(), tv.clone()).is_none()
    })
}

/// Visits the cells `t` holds as positions, entering a cell's binding
/// only when `first` says the cell is met for the first time; `nodes`
/// holds the shared nodes already walked.
fn walk_positions(
    t: &Type,
    nodes: &mut PinnedNodeSet,
    first: &mut dyn FnMut(&TVar) -> bool,
) {
    if t.is_tvar_free() {
        return;
    }
    crate::stack::ensure_sufficient(|| match t {
        Type::TVar(tv) => {
            if first(tv)
                && let Some(b) = tv.binding()
            {
                walk_positions(&b, nodes, first)
            }
        }
        t if !nodes.visit_node(t) => (),
        Type::Fn(ft) => ft.for_each_type(&mut |t| walk_positions(t, nodes, first)),
        t => t.for_each_child(&mut |c| walk_positions(c, nodes, first)),
    })
}

impl Type {
    /// This type fixed for a value to carry: every cell resolved, an open
    /// one to its bounds' witness, else ⊥ (a value minted where the check
    /// left a parameter undecided carries no cell a later check could
    /// still decide).
    pub fn frozen(&self, env: &Env) -> Type {
        if self.is_tvar_free() {
            return self.clone();
        }
        struct State<'e> {
            env: &'e Env,
            /// Each cell's fixed type, by address, with the cell held so a
            /// witness's fresh cell keeps its address for the walk.
            cells: LPooled<AHashMap<usize, (TVar, Type)>>,
            /// Memoized composite results keyed by `part_key` when no active
            /// cyclic cell was hit beneath them.
            nodes: LPooled<AHashMap<super::NodeKey, (Type, Option<Type>)>>,
            active_cells: SmallVec<[usize; 4]>,
            hit_active: bool,
        }
        impl State<'_> {
            /// `None` where nothing beneath holds a cell.
            fn go(
                &mut self,
                t: &Type,
                graphs: &mut super::SchemeRemapMap,
            ) -> Option<Type> {
                if t.is_tvar_free() {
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
                            Some(b) => self.go(&b, graphs).unwrap_or(b),
                            None => match tv.witness(self.env) {
                                Ok(Ok(w)) => self.go(&w, graphs).unwrap_or(w),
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
                    Type::Scheme(sr) => {
                        if !sr.graph.has_external_vars() {
                            return None;
                        }
                        let mapped = super::SchemeGraph::map_types(
                            &sr.graph,
                            &mut |sub, g| self.go(sub, g),
                            graphs,
                        );
                        if let Some(remap) = graphs.get(&sr.graph.id())
                            && let Some(next) = remap.try_map_ref(sr)
                        {
                            return Some(Type::Scheme(next));
                        }
                        mapped.map(|g| {
                            let mut next = super::SchemeRef::of(&g, sr.slot);
                            next.name = sr.name.clone();
                            Type::Scheme(next)
                        })
                    }
                    t => {
                        let key = t.part_key();
                        if let Some(k) = key
                            && let Some((_, cached)) = self.nodes.get(&k)
                        {
                            return cached.clone();
                        }
                        let prev_hit = std::mem::replace(&mut self.hit_active, false);
                        let r = t.cow_children(&mut |c| self.go(c, graphs));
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
        let mut graphs: LPooled<super::SchemeRemapMap> = LPooled::take();
        st.go(self, &mut graphs).unwrap_or_else(|| self.clone())
    }
}

#[cfg(test)]
#[path = "settle_test.rs"]
mod test;
