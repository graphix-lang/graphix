//! A binding's type as its cells' bounds read: what a hover, an outline or
//! a completion shows of a type the check left open.
//!
//! The check keeps each open cell with the types it must contain (lower
//! bounds) and the types it must fit (upper bounds, a cell among them where
//! one cell flows into another), and a scheme's cells are never decided.
//! [`Type::read_off`] reads a cell by where it stands in the type:
//!
//! - cells that flow into each other are one cell;
//! - one that only produces (it stands in a result) is what flows into it:
//!   the union of its lower bounds and of the variables flowing in, or
//!   nothing (bottom) where nothing does;
//! - one that only consumes (it stands in an argument) is the variable it
//!   flows into where that stands in a result, else the one type it must
//!   fit, else a variable;
//! - the rest are variables, each with the bounds of its cell and of the
//!   cells it flows into. Cells flowing into one `Singleton` cell are one
//!   variable.
//!
//! A `Singleton` cell with a lower bound is that bound, since it stands for
//! one type. A variable the program declared, or the definition the type is
//! shown in holds, stands for itself.

use crate::{
    TypArc, TypSlice,
    expr::WrittenAt,
    stack::ensure_sufficient,
    typ::{
        Bound, FnArgKind, FnArgType, FnType, Mutability, PinnedKeySet, PinnedNodeMap,
        PinnedNodeSet, TVar, Type,
        bounds::{self, Pat, Template, Use},
        tvar::Level,
    },
};
use ahash::{AHashMap, AHashSet};
use arcstr::ArcStr;
use netidx_value::Typ;
use poolshark::local::LPooled;
use smallvec::SmallVec;

/// How many times the reading rewrites the type before it takes what it has.
const ROUNDS: usize = 32;

/// Which ways a cell stands in a type.
#[derive(Clone, Copy, Default)]
struct Stands {
    produces: bool,
    consumes: bool,
}

#[derive(Clone, Copy, PartialEq, Eq)]
enum Pol {
    Produces,
    Consumes,
    Both,
}

impl Pol {
    fn flip(self) -> Self {
        match self {
            Pol::Produces => Pol::Consumes,
            Pol::Consumes => Pol::Produces,
            Pol::Both => Pol::Both,
        }
    }
}

/// An open cell's bounds, with the cells that flow into it and out of it.
struct Node {
    cell: TVar,
    lower: SmallVec<[Type; 1]>,
    upper: SmallVec<[Type; 2]>,
    flows_to: SmallVec<[usize; 2]>,
    flows_from: SmallVec<[usize; 2]>,
    singleton: bool,
}

/// What a bound or a binding is: an open cell, or a type.
enum Peeled {
    Cell(TVar),
    Type(Type),
}

fn bound_of(t: &Type) -> Type {
    let mut t = t.clone();
    while let Type::TVar(tv) = &t
        && let Some(b) = tv.binding()
    {
        t = b
    }
    t
}

fn is_singleton(tv: &TVar) -> bool {
    tv.cell_above().iter().any(|c| matches!(c, Type::Bound(Bound::Singleton)))
}

/// The one type a `Singleton` cell stands for where a lower bound decides
/// it.
fn collapsed(tv: &TVar) -> Option<Type> {
    if !is_singleton(tv) {
        return None;
    }
    let mut lows: SmallVec<[Type; 1]> = SmallVec::new();
    for l in tv.cell_lower() {
        match bound_of(&l) {
            Type::TVar(_) => return None,
            Type::Bottom => (),
            l => lows.push(l),
        }
    }
    if lows.is_empty() {
        return None;
    }
    match Type::flatten_set(lows) {
        Type::Set(_) | Type::Bottom => None,
        t => Some(t),
    }
}

fn peel(t: &Type) -> Peeled {
    let t = bound_of(t);
    match &t {
        Type::TVar(tv) => match collapsed(tv) {
            Some(c) => Peeled::Type(c),
            None => Peeled::Cell(tv.clone()),
        },
        _ => Peeled::Type(t),
    }
}

fn open_cells(t: &Type, f: &mut impl FnMut(&TVar)) {
    fn go(t: &Type, f: &mut impl FnMut(&TVar), seen: &mut PinnedNodeSet) {
        ensure_sufficient(|| match t {
            Type::TVar(tv) => {
                if !seen.insert_id(tv.cell_addr()) {
                    return;
                }
                match tv.binding() {
                    Some(b) => go(&b, f, seen),
                    None => f(tv),
                }
            }
            t => {
                if !seen.visit_part(t) {
                    return;
                }
                t.for_each_child(&mut |c| go(c, f, seen))
            }
        })
    }
    go(t, f, &mut PinnedNodeSet::new())
}

/// The cells the type reaches through their bounds, with how they flow.
#[derive(Default)]
struct Graph {
    nodes: AHashMap<usize, Node>,
    /// The `Singleton` cells a lower bound decides, with their types.
    collapsed: AHashMap<usize, Type>,
}

impl Graph {
    fn explore(&mut self, t: &Type) {
        let mut todo: LPooled<Vec<TVar>> = LPooled::take();
        open_cells(t, &mut |c| todo.push(c.clone()));
        while let Some(tv) = todo.pop() {
            let addr = tv.cell_addr();
            if self.nodes.contains_key(&addr) {
                continue;
            }
            if let Some(t) = collapsed(&tv) {
                open_cells(&t, &mut |c| todo.push(c.clone()));
                self.collapsed.insert(addr, t);
                continue;
            }
            let mut node = Node {
                singleton: is_singleton(&tv),
                cell: tv.clone(),
                lower: SmallVec::new(),
                upper: SmallVec::new(),
                flows_to: SmallVec::new(),
                flows_from: SmallVec::new(),
            };
            for l in tv.cell_lower() {
                match peel(&l) {
                    Peeled::Cell(u) => {
                        node.flows_from.push(u.cell_addr());
                        todo.push(u)
                    }
                    Peeled::Type(Type::Bottom) => (),
                    Peeled::Type(t) => {
                        open_cells(&t, &mut |c| todo.push(c.clone()));
                        node.lower.push(t)
                    }
                }
            }
            for u in tv.cell_above() {
                match peel(&u) {
                    Peeled::Cell(u) => {
                        node.flows_to.push(u.cell_addr());
                        todo.push(u)
                    }
                    Peeled::Type(t) => {
                        open_cells(&t, &mut |c| todo.push(c.clone()));
                        node.upper.push(t)
                    }
                }
            }
            self.nodes.insert(addr, node);
        }
        // CR claude for claude: [bug/low] The keys of this AHashMap come in a different
        // order in each process, and `flows_from` is filled in that order, so
        // `flows_in` lists the members of an inferred union differently from run to
        // run. `let ch = |c, a, b| select c { true => a, false => b }` is shown as `->
        // ['a, 'b]` in half of the runs and `-> ['b, 'a]` in the rest. Keep `nodes` in
        // the order they are explored (an `IndexMap`, already a dependency) and iterate
        // that. `merge_cycles` needs the same in all three places it depends on order:
        // the `keys()` it reads, the `nodes.drain()` that fills the merged nodes'
        // lists, and the choice of a cycle's representative, which sorts by cell
        // address. probe:
        // design/review-2026-12-26/repro/t-scheme-readoff-union-order.sh Also reported
        // as (t-keys-05) with t-keys-hover-order.gx. (t-scheme-06)
        let addrs: LPooled<Vec<usize>> = self.nodes.keys().copied().collect();
        for a in addrs.iter() {
            let tos: SmallVec<[usize; 2]> = self.nodes[a].flows_to.clone();
            for b in tos {
                if let Some(n) = self.nodes.get_mut(&b)
                    && !n.flows_from.contains(a)
                {
                    n.flows_from.push(*a)
                }
            }
            let froms: SmallVec<[usize; 2]> = self.nodes[a].flows_from.clone();
            for b in froms {
                if let Some(n) = self.nodes.get_mut(&b)
                    && !n.flows_to.contains(a)
                {
                    n.flows_to.push(*a)
                }
            }
        }
    }

    /// The cells that flow into each other are one: each cycle's cells are
    /// mapped to the cell that stands for it, the one the program declared
    /// where the cycle holds one, and its node holds what theirs did.
    fn merge_cycles(&mut self, prefer: &AHashSet<usize>) -> AHashMap<usize, Type> {
        let addrs: LPooled<Vec<usize>> = self.nodes.keys().copied().collect();
        let mut closures: AHashMap<usize, LPooled<AHashSet<usize>>> = AHashMap::default();
        for a in addrs.iter() {
            let c: LPooled<AHashSet<usize>> = self.above(*a).iter().copied().collect();
            closures.insert(*a, c);
        }
        let mut rep_of: AHashMap<usize, usize> = AHashMap::default();
        for a in addrs.iter() {
            if rep_of.contains_key(a) {
                continue;
            }
            let mut group: SmallVec<[usize; 4]> = addrs
                .iter()
                .copied()
                .filter(|b| closures[a].contains(b) && closures[b].contains(a))
                .collect();
            group.sort_by_key(|b| (!prefer.contains(b), *b));
            for b in group.iter() {
                rep_of.insert(*b, group[0]);
            }
        }
        let mut alias = self.collapsed.clone();
        let cycles = rep_of.iter().filter(|(a, r)| a != r).count();
        for (a, r) in rep_of.iter() {
            if a != r {
                alias.insert(*a, Type::TVar(self.nodes[r].cell.clone()));
            }
        }
        if cycles == 0 {
            return alias;
        }
        let mut merged: AHashMap<usize, Node> = AHashMap::default();
        for (a, n) in self.nodes.drain() {
            let r = rep_of[&a];
            let target = merged.entry(r).or_insert_with(|| Node {
                cell: n.cell.clone(),
                lower: SmallVec::new(),
                upper: SmallVec::new(),
                flows_to: SmallVec::new(),
                flows_from: SmallVec::new(),
                singleton: false,
            });
            if a == r {
                target.cell = n.cell.clone();
            }
            target.singleton |= n.singleton;
            for t in n.lower.iter() {
                let t = substitute(t, &alias);
                if !target.lower.contains(&t) {
                    target.lower.push(t)
                }
            }
            for t in n.upper.iter() {
                let t = substitute(t, &alias);
                if !target.upper.contains(&t) {
                    target.upper.push(t)
                }
            }
            for b in n.flows_to.iter().map(|b| rep_of[b]).filter(|b| *b != r) {
                if !target.flows_to.contains(&b) {
                    target.flows_to.push(b)
                }
            }
            for b in n.flows_from.iter().map(|b| rep_of[b]).filter(|b| *b != r) {
                if !target.flows_from.contains(&b) {
                    target.flows_from.push(b)
                }
            }
        }
        self.nodes = merged;
        alias
    }

    /// `start` and every cell reached by `step`, in the order met.
    fn closure(
        &self,
        start: usize,
        step: impl Fn(&Node) -> &[usize],
    ) -> LPooled<Vec<usize>> {
        let mut seen: LPooled<AHashSet<usize>> = LPooled::take();
        let mut order: LPooled<Vec<usize>> = LPooled::take();
        let mut todo: LPooled<Vec<usize>> = LPooled::take();
        todo.push(start);
        while let Some(a) = todo.pop() {
            if !seen.insert(a) {
                continue;
            }
            order.push(a);
            if let Some(n) = self.nodes.get(&a) {
                todo.extend(step(n).iter().copied())
            }
        }
        order
    }

    /// The cells flowing into `a`, itself included.
    fn below(&self, a: usize) -> LPooled<Vec<usize>> {
        self.closure(a, |n| &n.flows_from)
    }

    /// The cells `a` flows into, itself included.
    fn above(&self, a: usize) -> LPooled<Vec<usize>> {
        self.closure(a, |n| &n.flows_to)
    }

    fn ensure_node(&mut self, tv: &TVar) -> Option<usize> {
        match peel(&Type::TVar(tv.clone())) {
            Peeled::Cell(c) => {
                let addr = c.cell_addr();
                if !self.nodes.contains_key(&addr) {
                    self.explore(&Type::TVar(c));
                }
                self.nodes.contains_key(&addr).then_some(addr)
            }
            Peeled::Type(_) => None,
        }
    }

    fn add_edge(&mut self, from: usize, to: usize) {
        if from == to {
            return;
        }
        if let Some(n) = self.nodes.get_mut(&from)
            && !n.flows_to.contains(&to)
        {
            n.flows_to.push(to);
        }
        if let Some(n) = self.nodes.get_mut(&to)
            && !n.flows_from.contains(&from)
        {
            n.flows_from.push(from);
        }
    }

    fn add_lower(&mut self, addr: usize, t: Type) {
        match peel(&t) {
            Peeled::Cell(u) => {
                if let Some(ua) = self.ensure_node(&u) {
                    self.add_edge(ua, addr);
                }
            }
            Peeled::Type(Type::Bottom) => (),
            Peeled::Type(t) => {
                self.explore(&t);
                if let Some(n) = self.nodes.get_mut(&addr)
                    && !n.lower.contains(&t)
                {
                    n.lower.push(t);
                }
            }
        }
    }

    fn add_upper(&mut self, addr: usize, t: Type) {
        match peel(&t) {
            Peeled::Cell(u) => {
                if let Some(ua) = self.ensure_node(&u) {
                    self.add_edge(addr, ua);
                }
            }
            Peeled::Type(t) => {
                self.explore(&t);
                if let Some(n) = self.nodes.get_mut(&addr)
                    && !n.upper.contains(&t)
                {
                    n.upper.push(t);
                }
            }
        }
    }

    fn replace_upper(&mut self, addr: usize, old: Option<&Type>, new: Type) {
        self.explore(&new);
        if let Some(n) = self.nodes.get_mut(&addr) {
            if let Some(old) = old {
                n.upper.retain(|u| u != old);
            }
            if !n.upper.contains(&new) {
                n.upper.push(new);
            }
        }
    }

    fn rewrite_types(&mut self, subst: &AHashMap<usize, Type>) {
        if subst.is_empty() {
            return;
        }
        for n in self.nodes.values_mut() {
            for t in n.lower.iter_mut() {
                *t = substitute(t, subst);
            }
            for t in n.upper.iter_mut() {
                *t = substitute(t, subst);
            }
        }
    }
}

/// How the cells of `t` stand, and the cells that name a variable the
/// program declared.
fn stands(
    t: &Type,
    pol: Pol,
    out: &mut AHashMap<usize, (TVar, Stands)>,
    declared: &mut AHashSet<usize>,
    seen: &mut PinnedKeySet<u8>,
) {
    let tag = pol as u8;
    ensure_sufficient(|| match t {
        Type::TVar(tv) => {
            let addr = tv.cell_addr();
            if !seen.insert_id(addr, tag) {
                return;
            }
            match tv.binding() {
                Some(b) => stands(&b, pol, out, declared, seen),
                None => {
                    let e = out
                        .entry(addr)
                        .or_insert_with(|| (tv.clone(), Stands::default()));
                    e.1.produces |= pol != Pol::Consumes;
                    e.1.consumes |= pol != Pol::Produces;
                }
            }
        }
        t => {
            if !seen.visit_part(t, tag) {
                return;
            }
            match t {
                Type::Fn(ft) => {
                    ft.each_quantifier(|_, tv| {
                        declared.extend(tv.open_cell().map(|c| c.cell_addr()))
                    });
                    let _ = ft.try_for_each_polarized::<()>(|c, p| {
                        let p = match p {
                            super::fntyp::Polarity::Covariant => pol,
                            super::fntyp::Polarity::Contravariant => pol.flip(),
                        };
                        stands(c, p, out, declared, seen);
                        std::ops::ControlFlow::Continue(())
                    });
                }
                Type::ByRef(Mutability::Mut, t) => {
                    stands(t, Pol::Both, out, declared, seen)
                }
                Type::Abstract { params, .. } => {
                    for p in params.iter() {
                        stands(p, Pol::Both, out, declared, seen)
                    }
                }
                t => t.for_each_child(&mut |c| stands(c, pol, out, declared, seen)),
            }
        }
    })
}

/// Flatten a union for display, dropping `Array<_>` beside another `Array<T>`
/// and `List<_>` beside another `List<T>` (an empty collection is already a
/// value of every collection of the same kind).
fn flatten_display(members: impl IntoIterator<Item = Type>) -> Type {
    let flat = Type::flatten_set(members);
    let Type::Set(ms) = &flat else { return flat };
    let has_non_empty_arr =
        ms.iter().any(|m| matches!(m, Type::Array(e) if !matches!(&**e, Type::Bottom)));
    let has_non_empty_list =
        ms.iter().any(|m| matches!(m, Type::List(e) if !matches!(&**e, Type::Bottom)));
    if !has_non_empty_arr && !has_non_empty_list {
        return flat;
    }
    let kept: SmallVec<[Type; 4]> = ms
        .iter()
        .filter(|m| {
            !(has_non_empty_arr
                && matches!(m, Type::Array(e) if matches!(&**e, Type::Bottom)))
                && !(has_non_empty_list
                    && matches!(m, Type::List(e) if matches!(&**e, Type::Bottom)))
        })
        .cloned()
        .collect();
    Type::flatten_set(kept)
}

/// `t` with each cell of `subst` replaced by its type, and what that holds
/// replaced in turn.
fn substitute(t: &Type, subst: &AHashMap<usize, Type>) -> Type {
    if subst.is_empty() {
        return t.clone();
    }
    fn go(
        t: &Type,
        subst: &AHashMap<usize, Type>,
        active: &mut AHashSet<usize>,
        memo: &mut PinnedNodeMap<Option<Type>>,
    ) -> Option<Type> {
        ensure_sufficient(|| match t {
            Type::TVar(tv) => {
                let addr = tv.cell_addr();
                if active.is_empty()
                    && let Some(cached) = memo.get_id(addr)
                {
                    return cached.clone();
                }
                let res = match tv.binding() {
                    Some(b) => go(&b, subst, active, memo),
                    None => {
                        let r = subst.get(&addr)?;
                        if !active.insert(addr) {
                            return None;
                        }
                        let r = go(r, subst, active, memo).unwrap_or_else(|| r.clone());
                        active.remove(&addr);
                        Some(r)
                    }
                };
                if active.is_empty() {
                    memo.insert_id(addr, res.clone());
                }
                res
            }
            t => {
                if active.is_empty()
                    && let Some(cached) = memo.get_part(t)
                {
                    return cached.clone();
                }
                let res = match t {
                    Type::Set(ms) => {
                        let mut ms: LPooled<Vec<_>> =
                            Type::cow_slice(ms, |m| go(m, subst, active, memo))?;
                        Some(flatten_display(ms.drain(..)))
                    }
                    t => t.cow_children(&mut |c| go(c, subst, active, memo)),
                };
                if active.is_empty() {
                    memo.insert_part(t, res.clone());
                }
                res
            }
        })
    }
    go(t, subst, &mut LPooled::take(), &mut PinnedNodeMap::new())
        .unwrap_or_else(|| t.clone())
}

/// Translate a kept upper bound `u` for a standing variable: cells in
/// `lookup` map to their final variables, implicit `throws` slots not in
/// `lookup` become `Bottom`, unconstrained covariant-only open cells not
/// in `lookup` become `Any`, and any remaining non-standing open cell
/// drops the bound.
fn translate_bound(
    u: &Type,
    lookup: &AHashMap<usize, Type>,
    aliases: &AHashMap<usize, Type>,
) -> Option<Type> {
    fn go(
        t: &Type,
        pol: Pol,
        lookup: &AHashMap<usize, Type>,
        aliases: &AHashMap<usize, Type>,
        active: &mut AHashSet<usize>,
    ) -> Option<Type> {
        ensure_sufficient(|| match t {
            Type::TVar(tv) => {
                let addr = tv.cell_addr();
                if let Some(b) = tv.binding() {
                    return go(&b, pol, lookup, aliases, active);
                }
                if let Some(mapped) = lookup.get(&addr) {
                    return Some(mapped.clone());
                }
                if let Some(aliased) = aliases.get(&addr) {
                    if !active.insert(addr) {
                        return None;
                    }
                    let r = go(aliased, pol, lookup, aliases, active);
                    active.remove(&addr);
                    return r;
                }
                match pol {
                    Pol::Produces => Some(Type::Any),
                    Pol::Consumes | Pol::Both => None,
                }
            }
            Type::Fn(ft) => {
                let mut args: LPooled<Vec<FnArgType>> = LPooled::take();
                for a in ft.args.iter() {
                    let typ = go(&a.typ, pol.flip(), lookup, aliases, active)?;
                    let kind = match &a.kind {
                        FnArgKind::Labeled {
                            name,
                            default: Some(crate::typ::DefaultType::Of(d)),
                        } => {
                            let d = go(d, pol, lookup, aliases, active)?;
                            FnArgKind::Labeled {
                                name: name.clone(),
                                default: Some(crate::typ::DefaultType::Of(d)),
                            }
                        }
                        k => k.clone(),
                    };
                    args.push(FnArgType { kind, typ });
                }
                let vargs = match &ft.vargs {
                    Some(v) => Some(go(v, pol.flip(), lookup, aliases, active)?),
                    None => None,
                };
                let rtype = go(&ft.rtype, pol, lookup, aliases, active)?;
                let throws = match &ft.throws {
                    Type::TVar(tv)
                        if !ft.explicit_throws
                            && tv.binding().is_none()
                            && !lookup.contains_key(&tv.cell_addr())
                            && !aliases.contains_key(&tv.cell_addr()) =>
                    {
                        Type::Bottom
                    }
                    th => go(th, pol, lookup, aliases, active)?,
                };
                Some(Type::Fn(TypArc::new(FnType {
                    args: TypSlice::from_iter(args.drain(..)),
                    vargs,
                    rtype,
                    throws,
                    explicit_throws: ft.explicit_throws,
                    quantifiers: ft.quantifiers.clone(),
                    bounds: ft.bounds.clone(),
                    lambda_ids: ft.lambda_ids.clone(),
                })))
            }
            Type::ByRef(Mutability::Mut, inner) => {
                let inner = go(inner, Pol::Both, lookup, aliases, active)?;
                Some(Type::ByRef(Mutability::Mut, TypArc::new(inner)))
            }
            Type::Abstract { id, params } => {
                let mut ps: LPooled<Vec<Type>> = LPooled::take();
                for p in params.iter() {
                    ps.push(go(p, Pol::Both, lookup, aliases, active)?);
                }
                Some(Type::Abstract {
                    id: *id,
                    params: TypSlice::from_iter(ps.drain(..)),
                })
            }
            Type::Set(ms) => {
                let mut out: LPooled<Vec<Type>> = LPooled::take();
                for m in ms.iter() {
                    out.push(go(m, pol, lookup, aliases, active)?);
                }
                Some(Type::flatten_set(out.drain(..)))
            }
            t => {
                let mut ok = true;
                let rebuilt =
                    t.cow_children(&mut |c| match go(c, pol, lookup, aliases, active) {
                        Some(r) => Some(r),
                        None => {
                            ok = false;
                            None
                        }
                    });
                ok.then(|| rebuilt.unwrap_or_else(|| t.clone()))
            }
        })
    }
    let translated = go(u, Pol::Produces, lookup, aliases, &mut LPooled::take())?;
    match &translated {
        Type::Any | Type::TVar(_) => None,
        _ => Some(translated),
    }
}

fn call_use_type(u: &Use) -> Option<Type> {
    let Use::Call { args, out, throws } = u else { return None };
    let fn_args = TypSlice::from_iter(args.iter().map(|(label, typ)| FnArgType {
        kind: match label {
            Some(name) => FnArgKind::Labeled { name: name.clone(), default: None },
            None => FnArgKind::Positional { name: None },
        },
        typ: typ.clone(),
    }));
    Some(Type::Fn(TypArc::new(FnType {
        args: fn_args,
        rtype: out.clone(),
        throws: throws.clone(),
        ..FnType::default()
    })))
}

type Standing = AHashMap<usize, (TVar, Stands)>;

/// What each round of the reading knows.
struct Reading {
    graph: Graph,
    /// The cells that stand in a type: those it holds, and the declared
    /// variables it names.
    standing: Standing,
    /// Cells consumed through a kept upper bound of a standing variable.
    bound_consumes: AHashSet<usize>,
    declared: AHashSet<usize>,
    /// The cells merged into a cell, by the cell.
    merged: AHashMap<usize, SmallVec<[usize; 2]>>,
    /// Input cells replaced by a variable or concrete type (for `flows_in`).
    aliases: AHashMap<usize, Type>,
    /// The cells already read as a type.
    read: AHashSet<usize>,
    /// Cells whose `Use`s have already been incorporated into the reading.
    expanded_uses: AHashSet<usize>,
}

impl Reading {
    fn stands(&mut self, t: &Type) {
        self.standing.clear();
        stands(
            t,
            Pol::Produces,
            &mut self.standing,
            &mut self.declared,
            &mut PinnedKeySet::new(),
        );
        self.refresh_bound_consumes();
    }

    fn refresh_bound_consumes(&mut self) {
        self.bound_consumes.clear();
        let standing: LPooled<Vec<(usize, Stands)>> =
            self.standing.iter().map(|(a, (_, s))| (*a, *s)).collect();
        let mut bound_stands: Standing = Standing::default();
        let mut dummy_decl: AHashSet<usize> = AHashSet::default();
        for (addr, s) in standing.iter() {
            if !s.consumes {
                continue;
            }
            let kept = s.produces
                || self.declared.contains(addr)
                || self.flows_into_variable(*addr).is_some()
                || self.has_cyclic_upper(*addr);
            if !kept {
                continue;
            }
            for u in self.raw_bounds(*addr) {
                bound_stands.clear();
                stands(
                    &u,
                    Pol::Consumes,
                    &mut bound_stands,
                    &mut dummy_decl,
                    &mut PinnedKeySet::new(),
                );
                for (b, (_, bs)) in bound_stands.iter() {
                    if bs.consumes && *b != *addr {
                        self.bound_consumes.insert(*b);
                    }
                }
            }
        }
    }

    fn record_aliases(&mut self, subst: &AHashMap<usize, Type>) {
        if subst.is_empty() {
            return;
        }
        for v in self.aliases.values_mut() {
            *v = substitute(v, subst);
        }
        for (k, v) in subst.iter() {
            self.aliases.insert(*k, substitute(v, subst));
        }
    }

    fn upper_reaches_self(&self, addr: usize, u: &Type) -> bool {
        let mut reaches = false;
        open_cells(u, &mut |c| {
            let ca = c.cell_addr();
            if ca == addr || self.graph.above(ca).contains(&addr) {
                reaches = true;
            }
        });
        reaches
    }

    fn has_cyclic_upper(&self, addr: usize) -> bool {
        self.raw_bounds(addr).iter().any(|u| self.upper_reaches_self(addr, u))
    }

    /// Whether the cell is a variable of the type: a cell that has its own
    /// meaning where it stands, which what flows into it does not decide.
    fn is_variable(&self, addr: usize) -> bool {
        self.declared.contains(&addr)
            || self.standing.get(&addr).is_some_and(|(_, s)| s.consumes)
            || self.bound_consumes.contains(&addr)
    }

    /// What flows into the cell: the lower bounds, and the variables
    /// flowing in.
    fn flows_in(&self, addr: usize) -> Option<Type> {
        let mut members: SmallVec<[Type; 4]> = SmallVec::new();
        let mut seen: LPooled<AHashSet<usize>> = LPooled::take();
        let mut todo: LPooled<Vec<usize>> = LPooled::take();
        todo.push(addr);
        while let Some(a) = todo.pop() {
            if !seen.insert(a) {
                continue;
            }
            if a != addr
                && let Some(aliased) = self.aliases.get(&a)
            {
                members.push(aliased.clone());
                continue;
            }
            let Some(n) = self.graph.nodes.get(&a) else { continue };
            if a != addr && self.is_variable(a) {
                members.push(Type::TVar(n.cell.clone()));
                continue;
            }
            members.extend(n.lower.iter().cloned());
            todo.extend(n.flows_from.iter().copied())
        }
        match members.is_empty() {
            true => None,
            false => Some(flatten_display(members)),
        }
    }

    /// The first cell the cell flows into that is a variable of the type
    /// the cell's values reach.
    fn flows_into_variable(&self, addr: usize) -> Option<usize> {
        let mut seen: LPooled<AHashSet<usize>> = LPooled::take();
        let mut todo: LPooled<Vec<usize>> = LPooled::take();
        todo.push(addr);
        while let Some(a) = todo.pop() {
            if !seen.insert(a) {
                continue;
            }
            let Some(n) = self.graph.nodes.get(&a) else { continue };
            let reached = self.standing.get(&a).is_some_and(|(_, s)| s.produces)
                || self.declared.contains(&a);
            if a != addr && reached {
                return Some(a);
            }
            todo.extend(n.flows_to.iter().copied())
        }
        None
    }

    /// The one non-cyclic type the cell must fit, where the types of its
    /// upper bounds and the upper bounds of the cells it flows into agree.
    fn fits(&self, addr: usize) -> Option<Type> {
        let mut found: SmallVec<[Type; 2]> = SmallVec::new();
        for a in self.graph.above(addr).iter() {
            let Some(n) = self.graph.nodes.get(a) else { continue };
            for u in n.upper.iter() {
                // CR claude for claude: [bug/medium] `==` on types takes any two open
                // cells as equal, so two bounds that differ only in their cells
                // (`Array<'a>` and `Array<'b>`, one from each use of a parameter) count
                // as one here, in `raw_bounds`, in `Graph::add_lower` and `add_upper`,
                // and in `merge_cycles`. The dropped bound was the second cell's only
                // source, so that cell reads as `_`: `|xs| (xs[0]$, xs[1]$)` shows `->
                // ('a, _)` and `|f| (f(1), f(2))` shows `-> ('a, _)`, though the check
                // gives both elements a type and the program returns both. Compare with
                // `strictly_identical`, and where two bounds of one cell have one
                // shape, make their cells one variable. probe:
                // design/review-2026-12-26/repro/t-keys-open-cells-equal.gx (driver
                // t-keys-hover.py) (t-keys-03)
                if !matches!(u, Type::Bound(_)) && !found.contains(u) {
                    found.push(u.clone())
                }
            }
        }
        match &found[..] {
            [one] if !self.upper_reaches_self(addr, one) => Some(one.clone()),
            _ => None,
        }
    }

    /// All non-TVar upper bounds of the cell and of the cells merged into it.
    fn raw_bounds(&self, addr: usize) -> SmallVec<[Type; 2]> {
        let mut found: SmallVec<[Type; 2]> = SmallVec::new();
        let own = self.merged.get(&addr).map(|m| &m[..]).unwrap_or(&[]);
        for start in std::iter::once(addr).chain(own.iter().copied()) {
            for a in self.graph.above(start).iter() {
                let Some(n) = self.graph.nodes.get(a) else { continue };
                for u in n.upper.iter() {
                    if !found.contains(u) {
                        found.push(u.clone())
                    }
                }
            }
        }
        found
    }

    fn pat_type(&mut self, p: &Pat, level: Level) -> Option<Type> {
        ensure_sufficient(|| match p {
            Pat::Whole(_, sub) => self.pat_type(sub, level),
            Pat::Any(Some(v)) => match peel(&Type::TVar(v.clone())) {
                Peeled::Cell(c) => {
                    self.graph.ensure_node(&c);
                    Some(Type::TVar(c))
                }
                Peeled::Type(t) => Some(t),
            },
            Pat::Any(None) => None,
            Pat::Bool(all, _) => {
                let btyp = Type::Primitive(Typ::Bool.into());
                if let Some(v) = all
                    && let Some(addr) = self.graph.ensure_node(v)
                {
                    self.graph.add_lower(addr, btyp.clone());
                }
                Some(btyp)
            }
            Pat::Lit(t, _) | Pat::LitVal(t, _) => Some(t.clone()),
            Pat::Test(test_t, sub) => {
                let inner = match sub.as_ref() {
                    Pat::Whole(_, inner) => inner.as_ref(),
                    other => other,
                };
                match inner {
                    Pat::Any(None) => Some(test_t.clone()),
                    Pat::Any(Some(v)) => {
                        let atomic_prim =
                            matches!(test_t, Type::Primitive(p) if p.len() == 1);
                        if atomic_prim {
                            if let Some(addr) = self.graph.ensure_node(v) {
                                self.graph.add_lower(addr, test_t.clone());
                            }
                            Some(test_t.clone())
                        } else {
                            match peel(&Type::TVar(v.clone())) {
                                Peeled::Cell(c) => {
                                    if let Some(addr) = self.graph.ensure_node(&c) {
                                        self.graph.add_upper(addr, test_t.clone());
                                    }
                                    Some(Type::TVar(c))
                                }
                                Peeled::Type(t) => Some(t),
                            }
                        }
                    }
                    _ => self.pat_type(inner, level).or_else(|| Some(test_t.clone())),
                }
            }
            Pat::Tuple(all, ps) => {
                let parts: TypSlice<Type> = TypSlice::from_iter(
                    ps.iter().map(|p| self.pat_type(p, level).unwrap_or(Type::Any)),
                );
                let tup = Type::Tuple(parts);
                if let Some(v) = all
                    && let Some(addr) = self.graph.ensure_node(v)
                {
                    self.graph.add_lower(addr, tup.clone());
                }
                Some(tup)
            }
            Pat::Variant(all, tag, ps) => {
                let parts: TypSlice<Type> = TypSlice::from_iter(
                    ps.iter().map(|p| self.pat_type(p, level).unwrap_or(Type::Any)),
                );
                let vtyp = Type::Variant(tag.clone(), parts, WrittenAt::default());
                if let Some(v) = all
                    && let Some(addr) = self.graph.ensure_node(v)
                {
                    self.graph.add_lower(addr, vtyp.clone());
                }
                Some(vtyp)
            }
            Pat::Struct(all, fs, true) => {
                let parts: TypSlice<(ArcStr, Type, WrittenAt)> =
                    TypSlice::from_iter(fs.iter().map(|(n, p)| {
                        (
                            n.clone(),
                            self.pat_type(p, level).unwrap_or(Type::Any),
                            WrittenAt::default(),
                        )
                    }));
                let styp = Type::Struct(parts);
                if let Some(v) = all
                    && let Some(addr) = self.graph.ensure_node(v)
                {
                    self.graph.add_lower(addr, styp.clone());
                }
                Some(styp)
            }
            Pat::Struct(_, _, false) | Pat::Abs(..) => None,
            Pat::Or(ps) => {
                let ts: Option<SmallVec<[Type; 4]>> =
                    ps.iter().map(|p| self.pat_type(p, level)).collect();
                ts.map(Type::flatten_set)
            }
            Pat::Elems { all, list, elems, open } => {
                let slice = open.as_ref().and_then(|o| o.as_ref());
                Some(self.elems_pat_type(all.as_ref(), *list, elems, slice, level))
            }
            Pat::ElemsPrefix { all, list, elems, tail } => Some(self.elems_pat_type(
                all.as_ref(),
                *list,
                elems,
                tail.as_ref(),
                level,
            )),
            Pat::ElemsSuffix { all, list, head, elems } => Some(self.elems_pat_type(
                all.as_ref(),
                *list,
                elems,
                head.as_ref(),
                level,
            )),
        })
    }

    fn elems_pat_type(
        &mut self,
        all: Option<&TVar>,
        list: bool,
        elems: &[Pat],
        slice: Option<&TVar>,
        level: Level,
    ) -> Type {
        let wrap = |elem: Type| match list {
            true => Type::List(TypArc::new(elem)),
            false => Type::Array(TypArc::new(elem)),
        };
        if elems.is_empty() && all.is_none() && slice.is_none() {
            return wrap(Type::Bottom);
        }
        let mut elem_types: SmallVec<[Type; 2]> = SmallVec::new();
        let mut elem_cells: SmallVec<[TVar; 2]> = SmallVec::new();
        let mut has_wildcard = false;
        for p in elems {
            match p {
                Pat::Any(Some(v)) => match peel(&Type::TVar(v.clone())) {
                    Peeled::Cell(c) => elem_cells.push(c),
                    Peeled::Type(t) => elem_types.push(t),
                },
                Pat::Any(None) => has_wildcard = true,
                _ => elem_types.push(self.pat_type(p, level).unwrap_or(Type::Any)),
            }
        }
        let elem = if !elem_types.is_empty() {
            let mut all_elems = elem_types;
            for c in elem_cells.iter() {
                self.graph.ensure_node(c);
                all_elems.push(Type::TVar(c.clone()));
            }
            if has_wildcard {
                all_elems.push(Type::Any);
            }
            Type::flatten_set(all_elems)
        } else if !elem_cells.is_empty() || all.is_some() || slice.is_some() {
            let e = match elem_cells.first() {
                Some(first) => first.clone(),
                None => {
                    let tv = TVar::default();
                    tv.set_level(level);
                    tv
                }
            };
            if let Some(ea) = self.graph.ensure_node(&e) {
                for c in elem_cells.iter().skip(1) {
                    if let Some(ca) = self.graph.ensure_node(c) {
                        self.graph.add_edge(ea, ca);
                    }
                }
            }
            Type::TVar(e)
        } else {
            Type::Any
        };
        let whole = wrap(elem.clone());
        for holder in [slice, all].into_iter().flatten() {
            if let Some(ha) = self.graph.ensure_node(holder) {
                self.graph.add_lower(ha, whole.clone());
                if let Type::TVar(e) = &elem
                    && let Some(ea) = self.graph.ensure_node(e)
                {
                    let mut inner_uppers: SmallVec<[Type; 2]> = SmallVec::new();
                    for a in self.graph.above(ha).iter() {
                        if let Some(n) = self.graph.nodes.get(a) {
                            for u in n.upper.iter() {
                                match (list, u) {
                                    (false, Type::Array(t)) | (true, Type::List(t)) => {
                                        inner_uppers.push((**t).clone());
                                    }
                                    _ => {}
                                }
                            }
                        }
                    }
                    for u in inner_uppers {
                        self.graph.add_upper(ea, u);
                    }
                }
            }
        }
        whole
    }

    fn template_type(&mut self, tmpl: &Template, level: Level) -> Option<Type> {
        let mut arm_types: SmallVec<[Type; 4]> = SmallVec::new();
        for arm in tmpl.arms() {
            arm_types.push(self.pat_type(&arm.pat, level)?);
        }
        if arm_types.is_empty() {
            return None;
        }
        // Merge bare element variable arrays/lists from separate arms of the
        // same select into one element variable (`[a, b] => .., [a] => ..`).
        let mut arr_rep: Option<usize> = None;
        let mut list_rep: Option<usize> = None;
        let mut merged: SmallVec<[Type; 4]> = SmallVec::new();
        for t in arm_types {
            match &t {
                Type::Array(inner) => match peel(inner) {
                    Peeled::Cell(c) => match arr_rep {
                        Some(rep) => {
                            if let Some(ca) = self.graph.ensure_node(&c) {
                                self.graph.add_edge(rep, ca);
                            }
                        }
                        None => {
                            arr_rep = self.graph.ensure_node(&c);
                            merged.push(t);
                        }
                    },
                    Peeled::Type(_) => merged.push(t),
                },
                Type::List(inner) => match peel(inner) {
                    Peeled::Cell(c) => match list_rep {
                        Some(rep) => {
                            if let Some(ca) = self.graph.ensure_node(&c) {
                                self.graph.add_edge(rep, ca);
                            }
                        }
                        None => {
                            list_rep = self.graph.ensure_node(&c);
                            merged.push(t);
                        }
                    },
                    Peeled::Type(_) => merged.push(t),
                },
                _ => merged.push(t),
            }
        }
        Some(flatten_display(merged))
    }

    fn connect_pat_from_type(&mut self, p: &Pat, t: &Type) {
        ensure_sufficient(|| match (p, t) {
            (Pat::Whole(_, sub), t) => self.connect_pat_from_type(sub, t),
            (Pat::Any(Some(v)), t) => {
                if let Some(va) = self.graph.ensure_node(v) {
                    self.graph.add_lower(va, t.clone());
                }
            }
            (Pat::Bool(Some(v), _), Type::Primitive(p)) if p.contains(Typ::Bool) => {
                if let Some(va) = self.graph.ensure_node(v) {
                    self.graph.add_lower(va, Type::Primitive(Typ::Bool.into()));
                }
            }
            (Pat::Test(_, sub), t) => self.connect_pat_from_type(sub, t),
            (Pat::Or(ps), t) => {
                for sub in ps {
                    self.connect_pat_from_type(sub, t);
                }
            }
            (p, Type::Set(ms)) => {
                for m in ms.iter() {
                    self.connect_pat_from_type(p, m);
                }
            }
            (Pat::Tuple(all, ps), Type::Tuple(ts)) if ps.len() == ts.len() => {
                if let Some(v) = all
                    && let Some(va) = self.graph.ensure_node(v)
                {
                    self.graph.add_lower(va, t.clone());
                }
                for (sub, mt) in ps.iter().zip(ts.iter()) {
                    self.connect_pat_from_type(sub, mt);
                }
            }
            (Pat::Variant(all, tag, ps), Type::Variant(ttag, ts, _))
                if tag == ttag && ps.len() == ts.len() =>
            {
                if let Some(v) = all
                    && let Some(va) = self.graph.ensure_node(v)
                {
                    self.graph.add_lower(va, t.clone());
                }
                for (sub, mt) in ps.iter().zip(ts.iter()) {
                    self.connect_pat_from_type(sub, mt);
                }
            }
            (Pat::Struct(all, fs, _), Type::Struct(ts)) => {
                if let Some(v) = all
                    && let Some(va) = self.graph.ensure_node(v)
                {
                    self.graph.add_lower(va, t.clone());
                }
                for (name, sub) in fs {
                    if let Some((_, mt, _)) = ts.iter().find(|(n, _, _)| n == name) {
                        self.connect_pat_from_type(sub, mt);
                    }
                }
            }
            (Pat::Elems { all, list: false, elems, open }, Type::Array(elem)) => {
                for h in [all.as_ref(), open.as_ref().and_then(|o| o.as_ref())]
                    .into_iter()
                    .flatten()
                {
                    if let Some(ha) = self.graph.ensure_node(h) {
                        self.graph.add_lower(ha, t.clone());
                    }
                }
                for sub in elems {
                    self.connect_pat_from_type(sub, elem);
                }
            }
            (Pat::ElemsPrefix { all, list: false, elems, tail }, Type::Array(elem))
            | (
                Pat::ElemsSuffix { all, list: false, head: tail, elems },
                Type::Array(elem),
            ) => {
                for h in [all.as_ref(), tail.as_ref()].into_iter().flatten() {
                    if let Some(ha) = self.graph.ensure_node(h) {
                        self.graph.add_lower(ha, t.clone());
                    }
                }
                for sub in elems {
                    self.connect_pat_from_type(sub, elem);
                }
            }
            (Pat::Elems { all, list: true, elems, open }, Type::List(elem)) => {
                for h in [all.as_ref(), open.as_ref().and_then(|o| o.as_ref())]
                    .into_iter()
                    .flatten()
                {
                    if let Some(ha) = self.graph.ensure_node(h) {
                        self.graph.add_lower(ha, t.clone());
                    }
                }
                for sub in elems {
                    self.connect_pat_from_type(sub, elem);
                }
            }
            (Pat::ElemsPrefix { all, list: true, elems, tail }, Type::List(elem))
            | (
                Pat::ElemsSuffix { all, list: true, head: tail, elems },
                Type::List(elem),
            ) => {
                for h in [all.as_ref(), tail.as_ref()].into_iter().flatten() {
                    if let Some(ha) = self.graph.ensure_node(h) {
                        self.graph.add_lower(ha, t.clone());
                    }
                }
                for sub in elems {
                    self.connect_pat_from_type(sub, elem);
                }
            }
            _ => {}
        })
    }

    /// Expand standing consuming cells that carry `Use::Routed` or `Use::Call`
    /// before producers are read so pattern binders and call returns stand in
    /// the signature.
    // CR claude for claude: [bug/medium] Only `Use::Routed` and `Use::Call` are read
    // here, so the result cell of a pending field read, tuple index or struct update
    // has nothing flowing into it and `empty_producers` reads it as bottom. The type
    // shown for `let h = |r| r.a` is then `fn(r: 'a) -> _`, which says that h never
    // returns a value, while `h({a: 1})` is an i64; copied into an annotation it makes
    // that call refused. `|r| r.0`, `|r| { r with a: 1 }` and `|x| array::map(x, |y|
    // y.a)` are shown wrong the same way (`|r| r[0]` is shown right). Treat the result
    // cell of every such use (`Field`, `Index`, `With`, and by reading `Method`) as a
    // cell that stands for a variable, so it prints as one. probe:
    // design/review-2026-12-26/repro/t-scheme-readoff-projection-bottom.sh
    // (t-scheme-05)
    fn expand_uses(&mut self, subst: &mut AHashMap<usize, Type>) -> bool {
        let mut changed = false;
        let candidates: LPooled<Vec<(usize, TVar, Stands)>> = self
            .standing
            .iter()
            .filter(|(a, (_, s))| {
                s.consumes && !self.read.contains(*a) && !self.expanded_uses.contains(*a)
            })
            .map(|(a, (c, s))| (*a, c.clone(), *s))
            .collect();
        for (addr, cell, s) in candidates.iter() {
            let uses = bounds::cell_uses(cell);
            if uses.is_empty() {
                continue;
            }
            let level = cell.level();
            let mut routed: SmallVec<[&Template; 2]> = SmallVec::new();
            let mut calls: SmallVec<[Type; 1]> = SmallVec::new();
            // CR claude for claude: [bug/medium] Only the `Routed` and `Call` uses of
            // the standing cell itself are read: a field, index, `with` or write use is
            // dropped, and so is any use on a cell the parameter flows into (`let y =
            // x; select y {..}`, `let (a, b) = p`). `template_type` also gives up on a
            // whole select when one arm is `_` or a partial struct. What those uses
            // produce then has no source and reads as nothing, so the shown type is one
            // the check does not honour: ``|x| select x { `A(v) => v, _ => 0 }`` shows
            // `fn(x: 'a) -> i64` though it returns a string for ``A("s")``, and `|p|
            // p.name` shows `fn(p: 'a) -> _`. Read the uses of every cell above the
            // parameter, read the other kinds, and leave as a variable whatever cannot
            // be traced. probe: design/review-2026-12-26/repro/t-keys-unread-uses.gx
            // (driver t-keys-hover.py) (t-keys-02)
            for u in uses.iter() {
                match u {
                    Use::Routed(_, tmpl) => routed.push(tmpl),
                    u => {
                        if let Some(ft) = call_use_type(u) {
                            calls.push(ft);
                        }
                    }
                }
            }
            if routed.is_empty() && calls.is_empty() {
                continue;
            }
            self.expanded_uses.insert(*addr);
            let consumer_only = !s.produces
                && !self.declared.contains(addr)
                && self.flows_into_variable(*addr).is_none();
            if let Some((first, rest)) = routed.split_first() {
                if let Some(pt) = self.template_type(first, level) {
                    for extra in rest {
                        for arm in extra.arms() {
                            self.connect_pat_from_type(&arm.pat, &pt);
                        }
                    }
                    let erased = bounds::admitted(first.arms());
                    if consumer_only && !self.upper_reaches_self(*addr, &pt) {
                        subst.insert(*addr, pt);
                        self.read.insert(*addr);
                    } else {
                        self.graph.replace_upper(*addr, erased.as_ref(), pt);
                    }
                    changed = true;
                    continue;
                }
            }
            if !calls.is_empty() {
                if calls.len() == 1
                    && consumer_only
                    && !self.upper_reaches_self(*addr, &calls[0])
                {
                    subst.insert(*addr, calls[0].clone());
                    self.read.insert(*addr);
                } else {
                    for ft in &calls {
                        self.graph.add_upper(*addr, ft.clone());
                    }
                }
                changed = true;
            }
        }
        changed
    }

    /// Expand consumer-only cells whose upper bound introduces open cells
    /// (e.g. `f: fn('a) -> 'b`) before producers are read.
    fn expand_open_consumers(&mut self, subst: &mut AHashMap<usize, Type>) {
        let consumers: LPooled<Vec<usize>> = self
            .standing
            .iter()
            .filter(|(a, (_, s))| {
                !s.produces
                    && !self.declared.contains(*a)
                    && !self.read.contains(*a)
                    && self.flows_into_variable(**a).is_none()
            })
            .map(|(a, _)| *a)
            .collect();
        for a in consumers.iter() {
            if let Some(fit) = self.fits(*a) {
                let mut has_open = false;
                open_cells(&fit, &mut |_| has_open = true);
                if has_open {
                    subst.insert(*a, fit);
                    self.read.insert(*a);
                }
            }
        }
    }

    /// The cells of the type that flow into one `Singleton` cell are one
    /// variable, or its one concrete type where one flows in.
    fn merge_singletons(&mut self, subst: &mut AHashMap<usize, Type>) {
        let singles: LPooled<Vec<usize>> = self
            .graph
            .nodes
            .iter()
            .filter(|(_, n)| n.singleton)
            .map(|(a, _)| *a)
            .collect();
        for s in singles.iter() {
            let below = self.graph.below(*s);
            let mut concrete: SmallVec<[Type; 2]> = SmallVec::new();
            for a in below.iter() {
                if let Some(n) = self.graph.nodes.get(a) {
                    for l in n.lower.iter() {
                        if !matches!(l, Type::Bottom) && !concrete.contains(l) {
                            concrete.push(l.clone());
                        }
                    }
                }
            }
            if !concrete.is_empty() {
                let flat = Type::flatten_set(concrete);
                if !matches!(flat, Type::Set(_) | Type::Bottom) {
                    for a in below.iter() {
                        if self.declared.contains(a)
                            || subst.contains_key(a)
                            || self.aliases.contains_key(a)
                            || self.upper_reaches_self(*a, &flat)
                        {
                            continue;
                        }
                        subst.insert(*a, flat.clone());
                    }
                    continue;
                }
            }
            let mut into: SmallVec<[usize; 4]> = below
                .iter()
                .copied()
                .filter(|a| {
                    (self.standing.contains_key(a) || self.bound_consumes.contains(a))
                        && !subst.contains_key(a)
                })
                .collect();
            into.sort_by_key(|a| (!self.declared.contains(a), *a));
            if let [rep, rest @ ..] = &into[..] {
                let Some(cell) = self.graph.nodes.get(rep).map(|n| n.cell.clone()) else {
                    continue;
                };
                for m in rest {
                    if !self.declared.contains(m) {
                        subst.insert(*m, Type::TVar(cell.clone()));
                        self.merged.entry(*rep).or_default().push(*m);
                    }
                }
            }
        }
    }

    /// The cells that only produce and are not read yet.
    fn producers(&self, subst: &AHashMap<usize, Type>) -> LPooled<Vec<usize>> {
        self.standing
            .iter()
            .filter(|(a, (_, s))| {
                !s.consumes
                    && !self.declared.contains(*a)
                    && !subst.contains_key(*a)
                    && !self.read.contains(*a)
            })
            .map(|(a, _)| *a)
            .collect()
    }

    /// The type each cell that only produces is, by what flows into it.
    fn read_producers(&mut self, subst: &mut AHashMap<usize, Type>) {
        for a in self.producers(subst).iter() {
            if let Some(r) = self.flows_in(*a) {
                subst.insert(*a, r);
                self.read.insert(*a);
            }
        }
    }

    /// A cell that only produces and that nothing flows into is nothing,
    /// once no consumer's reading can bring a variable that does.
    fn empty_producers(&mut self, top: Option<usize>, subst: &mut AHashMap<usize, Type>) {
        for a in self.producers(subst).iter() {
            if self.bound_consumes.contains(a) {
                continue;
            }
            // CR claude for claude: [bug/medium] A cell with no lower bound is not
            // always nothing. The result of `str::parse` has only the bounds `Concrete
            // + NoError` and is picked by the caller, and a result produced through a
            // parameter with two different upper bounds is live, but
            // `refresh_bound_consumes` does not count that parameter as kept. Both read
            // as `_`, the type with no values: `|s| str::parse(s)$` shows `fn(s:
            // string) -> _` though `let n: i64 = parsed("1")` checks and gives 1, and
            // `|f| (f(1), f("s"))` shows `-> (_, _)`. Read a cell as nothing only when
            // no bound and no use says otherwise, and leave the rest as variables with
            // their bounds. probe:
            // design/review-2026-12-26/repro/t-keys-open-read-as-nothing.gx (driver
            // t-keys-hover.py) (t-keys-04)
            let r = match top == Some(*a) {
                true => self.fits(*a).unwrap_or(Type::Bottom),
                false => Type::Bottom,
            };
            subst.insert(*a, r);
            self.read.insert(*a);
        }
    }

    /// The type each cell that only consumes is: the variable it flows
    /// into, or what it must fit.
    fn read_consumers(&mut self, subst: &mut AHashMap<usize, Type>) {
        let consumers: LPooled<Vec<usize>> = self
            .standing
            .iter()
            .filter(|(a, (_, s))| {
                !s.produces && !self.declared.contains(*a) && !self.read.contains(*a)
            })
            .map(|(a, _)| *a)
            .collect();
        for a in consumers.iter() {
            let into = self
                .flows_into_variable(*a)
                .and_then(|u| Some((u, self.graph.nodes.get(&u)?.cell.clone())));
            let r = match into {
                Some((u, cell)) => {
                    self.merged.entry(u).or_default().push(*a);
                    Some(Type::TVar(cell))
                }
                None => self.fits(*a),
            };
            if let Some(r) = r {
                subst.insert(*a, r);
                self.read.insert(*a);
            }
        }
    }
}

impl Type {
    /// This type with its open cells read by the bounds they hold
    /// ([the module](self)); `held` are the cells of the definition the
    /// type is shown in, which stand for themselves.
    pub fn read_off(&self, held: &[TVar]) -> Type {
        let opened;
        let this = if self.has_scheme() {
            opened = self.open_schemes_for_display(&[]).0;
            &opened
        } else {
            self
        };
        let mut reading = Reading {
            graph: Graph::default(),
            standing: Standing::default(),
            bound_consumes: AHashSet::default(),
            declared: held
                .iter()
                .filter_map(TVar::open_cell)
                .map(|c| c.cell_addr())
                .collect(),
            merged: AHashMap::default(),
            aliases: AHashMap::default(),
            read: AHashSet::default(),
            expanded_uses: AHashSet::default(),
        };
        reading.stands(this);
        if reading.standing.is_empty() {
            return this.clone();
        }
        reading.graph.explore(this);
        let alias = reading.graph.merge_cycles(&reading.declared);
        reading.record_aliases(&alias);
        let mut cur = substitute(this, &alias);
        reading.graph.rewrite_types(&alias);
        let top = match &bound_of(&cur) {
            Type::TVar(tv) => Some(tv.cell_addr()),
            _ => None,
        };
        for _ in 0..ROUNDS {
            reading.stands(&cur);
            let mut subst: AHashMap<usize, Type> = AHashMap::default();
            let mut record_as_alias = false;
            let uses_changed = reading.expand_uses(&mut subst);
            if subst.is_empty() && !uses_changed {
                reading.expand_open_consumers(&mut subst);
            }
            if subst.is_empty() && !uses_changed {
                reading.merge_singletons(&mut subst);
                record_as_alias = !subst.is_empty();
            }
            if subst.is_empty() && !uses_changed {
                reading.read_producers(&mut subst);
            }
            if subst.is_empty() && !uses_changed {
                reading.read_consumers(&mut subst);
                record_as_alias = !subst.is_empty();
            }
            if subst.is_empty() && !uses_changed {
                reading.empty_producers(top, &mut subst);
            }
            if subst.is_empty() && !uses_changed {
                break;
            }
            if record_as_alias {
                reading.record_aliases(&subst);
            }
            cur = substitute(&cur, &subst);
            reading.graph.rewrite_types(&subst);
            reading.graph.explore(&cur);
            let alias = reading.graph.merge_cycles(&reading.declared);
            reading.record_aliases(&alias);
            cur = substitute(&cur, &alias);
            reading.graph.rewrite_types(&alias);
        }
        reading.stands(&cur);
        let mut variables: AHashMap<usize, Type> = AHashMap::default();
        let mut lookup: AHashMap<usize, Type> = AHashMap::default();
        let mut created: LPooled<Vec<(usize, TVar)>> = LPooled::take();
        for (addr, (cell, _)) in reading.standing.iter() {
            if reading.declared.contains(addr) {
                lookup.insert(*addr, Type::TVar(cell.clone()));
                continue;
            }
            if !cell.is_open() {
                continue;
            }
            let var = TVar::default();
            var.set_level(cell.level());
            variables.insert(*addr, Type::TVar(var.clone()));
            lookup.insert(*addr, Type::TVar(var.clone()));
            created.push((*addr, var));
        }
        for (addr, var) in created.drain(..) {
            for u in reading.raw_bounds(addr) {
                if let Some(b) = translate_bound(&u, &lookup, &reading.aliases) {
                    var.add_cell_constraint(b)
                }
            }
        }
        substitute(&cur, &variables)
    }
}
