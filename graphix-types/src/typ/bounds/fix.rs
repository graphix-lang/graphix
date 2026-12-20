use super::generalize::negative_cells;
use super::uses::{shaped, strippable};
use super::{
    Asked, CallRole, Cells, Comparison, HeldBack, Kept, Left, Pending, Polarity, Solving,
    Use, cells_of, copied_formal, debug, decided, deep, demanded, feeders, fixes,
    flowing, is_predicate, known, made_by_type, open, open_cells, placed, quantified,
    reads_type,
    relate::{join_flows, stands_for, within_no_error},
    shallow, singleton, takes, traced_cells, use_outs, uses, with,
};
use crate::{
    TypSlice,
    env::Env,
    expr::Told,
    stack::ensure_sufficient,
    typ::{
        Bound, CoreTrait, Open, RigidGroup, RigidId, RigidRef, TVar, Type, TypeDefId,
        node_addr,
        setops::strictly_identical,
        tvar::{Level, ShortName},
    },
};
use ahash::{AHashMap, AHashSet};
use anyhow::{Result, anyhow, bail};
use arcstr::ArcStr;
use compact_str::format_compact;
use netidx_value::Typ;
use poolshark::local::LPooled;
use smallvec::SmallVec;
use std::{fmt::Write, ops::ControlFlow};
use triomphe::Arc;

/// Whether any cell of `ins` is reached forward from a pending use other than
/// `key`: `fed` maps each reached open cell to the pending uses that reach it.
fn fed_by(
    fed: &AHashMap<usize, SmallVec<[(Pending, usize); 1]>>,
    key: (Pending, usize),
    ins: &[TVar],
) -> bool {
    !fed.is_empty()
        && ins.iter().any(|v| {
            v.is_open()
                && fed.get(&v.cell_addr()).is_some_and(|ks| ks.iter().any(|&k| k != key))
        })
}

/// The declared variables of `t` that a predicate (`Ordered`, `Discernible`,
/// `Data`, or `Concrete`) reaches, unfolding abstract types that compare by
/// their representation (or whose parameters carry data).
pub(super) fn compared_vars(
    env: &Env,
    t: &Type,
    bound: Bound,
    follow_lowers: bool,
    out: &mut SmallVec<[RigidRef; 4]>,
) {
    fn go(
        env: &Env,
        t: &Type,
        bound: Bound,
        follow_lowers: bool,
        out: &mut SmallVec<[RigidRef; 4]>,
        seen: &mut SmallVec<[Type; 4]>,
        seen_addrs: &mut AHashSet<usize>,
        keep: &mut Vec<Type>,
    ) {
        ensure_sufficient(|| {
            let s = shallow(t);
            if let Some(addr) = node_addr(&s) {
                if !seen_addrs.insert(addr) {
                    return;
                }
                keep.push(s.clone());
            }
            match &s {
                Type::Rigid(v) => {
                    if !out.iter().any(|u| u.same_rigid(v)) {
                        out.push(v.clone())
                    }
                }
                Type::TVar(v) if follow_lowers => {
                    if seen_addrs.insert(v.cell_addr()) {
                        for l in v.cell_lower().iter() {
                            go(env, l, bound, follow_lowers, out, seen, seen_addrs, keep)
                        }
                    }
                }
                Type::Scheme(sr) if follow_lowers => {
                    if seen_addrs.insert(sr.slot_addr()) {
                        for l in sr.lower().iter() {
                            go(env, l, bound, follow_lowers, out, seen, seen_addrs, keep)
                        }
                    }
                }
                Type::TVar(_)
                | Type::Scheme(_)
                | Type::Param(_)
                | Type::Local(_)
                | Type::Fn(_)
                | Type::ByRef(..) => (),
                Type::App(c, x) => {
                    if let Some(filled) = Type::app_filled(c, x) {
                        go(
                            env,
                            &filled,
                            bound,
                            follow_lowers,
                            out,
                            seen,
                            seen_addrs,
                            keep,
                        )
                    }
                }
                Type::Abstract { id, params } => match bound {
                    Bound::Ordered | Bound::Discernible => {
                        let kind = match bound {
                            Bound::Ordered => CoreTrait::Ord,
                            _ => CoreTrait::Eq,
                        };
                        if !env.implements_type(kind, *id, params)
                            && !seen.iter().any(|x| strictly_identical(x, &s))
                            && let Some(made) = env.abstract_reps.get(id)
                        {
                            seen.push(s.clone());
                            let rep = made.instantiate_with(params);
                            go(
                                env,
                                &rep,
                                bound,
                                follow_lowers,
                                out,
                                seen,
                                seen_addrs,
                                keep,
                            );
                        }
                    }
                    Bound::Data | Bound::Concrete => {
                        for p in params.iter() {
                            go(env, p, bound, follow_lowers, out, seen, seen_addrs, keep);
                        }
                    }
                    _ => (),
                },
                named @ Type::Ref(_) => {
                    if !seen.iter().any(|x| strictly_identical(x, named)) {
                        seen.push(named.clone());
                        if let Ok(body) = named.lookup_ref(env) {
                            go(
                                env,
                                &body,
                                bound,
                                follow_lowers,
                                out,
                                seen,
                                seen_addrs,
                                keep,
                            )
                        }
                    }
                }
                t => {
                    let _ = t.try_for_each_child::<()>(&mut |c| {
                        go(env, c, bound, follow_lowers, out, seen, seen_addrs, keep);
                        ControlFlow::Continue(())
                    });
                }
            }
        })
    }
    let mut seen = SmallVec::new();
    let mut seen_addrs: LPooled<AHashSet<usize>> = LPooled::take();
    let mut keep: LPooled<Vec<Type>> = LPooled::take();
    go(env, t, bound, follow_lowers, out, &mut seen, &mut seen_addrs, &mut keep);
}

/// Refuse a `Concrete` or `Function` cell decided as ⊥ where an operation
/// reads its type (`made` when a call's result is made of it).
pub(super) fn refuse_bottom_type_directed_with_role(
    v: &TVar,
    made: bool,
    role: Option<&CallRole>,
) -> Result<()> {
    for p in v.cell_above().iter() {
        match p {
            Type::Bound(Bound::Concrete) if made => match role {
                Some(CallRole::UserResult) => bail!(
                    "the type '{} must be known here, an operation reads it to \
                     know what to make: annotate where its result goes (the binding \
                     taking this call's result or the function's return type)",
                    ShortName(&v.name)
                ),
                _ => bail!(
                    "the type '{} must be known here, an operation reads it to \
                     know what to make: annotate where its result goes",
                    ShortName(&v.name)
                ),
            },
            Type::Bound(Bound::Concrete) => match role {
                Some(CallRole::Param(param)) => bail!(
                    "the type '{} must be known here, a type-directed operation \
                     reads it: annotate it (parameter {param})",
                    ShortName(&v.name)
                ),
                _ => bail!(
                    "the type '{} must be known here, a type-directed operation \
                     reads it: annotate it",
                    ShortName(&v.name)
                ),
            },
            Type::Bound(Bound::Function) => match role {
                Some(CallRole::Param(param)) => bail!(
                    "the type '{} must be a function here, an operation reads \
                     its signature: annotate it (parameter {param})",
                    ShortName(&v.name)
                ),
                _ => bail!(
                    "the type '{} must be a function here, an operation reads \
                     its signature: annotate it",
                    ShortName(&v.name)
                ),
            },
            _ => (),
        }
    }
    Ok(())
}

fn infinite() -> anyhow::Error {
    anyhow!(
        "infinite type: a value here would hold a value of its own type (a function \
         passed or returning itself, a collection holding itself); declare a named \
         recursive type and annotate the binding"
    )
}

/// Iterative Tarjan SCC over `0..n`, returning `(comp, members, ranges)` with
/// components ordered sinks-first (reverse topological order).
pub(super) fn tarjan_scc(
    n: usize,
    mut edge: impl FnMut(usize, usize) -> Option<usize>,
) -> (LPooled<Vec<usize>>, LPooled<Vec<usize>>, LPooled<Vec<(usize, usize)>>) {
    const NONE: usize = usize::MAX;
    let mut order: LPooled<Vec<usize>> = LPooled::take();
    order.resize(n, NONE);
    let mut low: LPooled<Vec<usize>> = LPooled::take();
    low.resize(n, 0);
    let mut comp: LPooled<Vec<usize>> = LPooled::take();
    comp.resize(n, NONE);
    let mut on: LPooled<Vec<bool>> = LPooled::take();
    on.resize(n, false);
    let mut stack: LPooled<Vec<usize>> = LPooled::take();
    let mut calls: LPooled<Vec<(usize, usize)>> = LPooled::take();
    let mut members: LPooled<Vec<usize>> = LPooled::take();
    let mut ranges: LPooled<Vec<(usize, usize)>> = LPooled::take();
    let mut next = 0;
    for s in 0..n {
        if order[s] != NONE {
            continue;
        }
        order[s] = next;
        low[s] = next;
        next += 1;
        stack.push(s);
        on[s] = true;
        calls.push((s, 0));
        while let Some(&(v, e)) = calls.last() {
            if let Some(w) = edge(v, e) {
                calls.last_mut().unwrap().1 += 1;
                if order[w] == NONE {
                    order[w] = next;
                    low[w] = next;
                    next += 1;
                    stack.push(w);
                    on[w] = true;
                    calls.push((w, 0))
                } else if on[w] {
                    low[v] = low[v].min(order[w])
                }
                continue;
            }
            calls.pop();
            if let Some(&(p, _)) = calls.last() {
                low[p] = low[p].min(low[v])
            }
            if low[v] == order[v] {
                let cid = ranges.len();
                let start = members.len();
                while let Some(w) = stack.pop() {
                    on[w] = false;
                    comp[w] = cid;
                    members.push(w);
                    if w == v {
                        break;
                    }
                }
                ranges.push((start, members.len()));
            }
        }
    }
    (comp, members, ranges)
}

pub(super) struct CellGraph {
    pub(super) index: LPooled<AHashMap<usize, usize>>,
    pub(super) nodes: LPooled<Vec<TVar>>,
    pub(super) work: LPooled<Vec<usize>>,
}

impl CellGraph {
    pub(super) fn new() -> Self {
        Self { index: LPooled::take(), nodes: LPooled::take(), work: LPooled::take() }
    }

    pub(super) fn add(&mut self, v: &TVar) -> usize {
        let n = self.nodes.len();
        match self.index.entry(v.cell_addr()) {
            std::collections::hash_map::Entry::Occupied(e) => *e.get(),
            std::collections::hash_map::Entry::Vacant(e) => {
                e.insert(n);
                self.nodes.push(v.clone());
                self.work.push(n);
                n
            }
        }
    }
}

/// The cells of `roots` are of finite types: nothing that flows into one
/// holds it inside a type, directly or through the cells that flow in. One
/// pass over the cells they reach: a cell holds itself inside a type where
/// a cycle through it passes inside a type, so where its strongly connected
/// component (by what flows into what) holds such an edge between two of
/// its own cells.
pub(super) fn finite_all<'a>(roots: impl IntoIterator<Item = &'a TVar>) -> Result<()> {
    let mut g = CellGraph::new();
    let roots: SmallVec<[usize; 8]> = roots.into_iter().map(|v| g.add(v)).collect();
    // each cell's edges: to what flows into it, `true` where inside a type
    let mut edges: LPooled<Vec<SmallVec<[(usize, bool); 4]>>> = LPooled::take();
    while let Some(i) = g.work.pop() {
        let u = g.nodes[i].clone();
        let mut out: SmallVec<[(usize, bool); 4]> = SmallVec::new();
        let fed = feeders(&u).into_iter().map(Type::TVar);
        for l in u.cell_lower().into_iter().chain(fed) {
            match &shallow(&l) {
                Type::TVar(w) => out.push((g.add(w), false)),
                t => {
                    let mut cells = SmallVec::new();
                    cells_of(t, true, &mut cells);
                    out.extend(cells.iter().map(|c| (g.add(c), true)))
                }
            }
        }
        if edges.len() <= i {
            edges.resize_with(i + 1, SmallVec::new)
        }
        edges[i] = out;
    }
    edges.resize_with(g.nodes.len(), SmallVec::new);
    let (comp, _, ranges) =
        tarjan_scc(g.nodes.len(), |v, e| edges[v].get(e).map(|&(w, _)| w));
    let mut infinite_comp: LPooled<Vec<bool>> = LPooled::take();
    infinite_comp.resize(ranges.len(), false);
    for (i, out) in edges.iter().enumerate() {
        for &(j, inside) in out.iter() {
            if inside && comp[i] == comp[j] {
                infinite_comp[comp[i]] = true
            }
        }
    }
    match roots.iter().any(|&r| infinite_comp[comp[r]]) {
        true => Err(infinite()),
        false => Ok(()),
    }
}

/// Decide a cell a check left open as the check would have: by what flows
/// into it, else by what is asked of it, else as nothing; and judge its
/// predicates of what it takes. At an input's end, and where a build meets a
/// cell no check decided.
pub fn settle_left(env: &Env, v: &TVar) -> Result<()> {
    let mut s = Solving::default();
    s.fix(env, v)?;
    s.judge(env)
}

/// Hold a lookup's key to the comparison rule against the keys of the map
/// type `map`: one of the two types holds the other, or the lookup finds
/// nothing whatever the map holds. Judged when the check fixes the cells;
/// outside a check (an instance's bind) there is nothing to record.
pub fn lookup_key_compared(env: &Env, map: &Type, key: &Type) -> Result<()> {
    let keys = Type::empty_tvar();
    Type::map(keys.clone(), Type::empty_tvar()).check_contains(env, map)?;
    with(|s| s.compare(keys, key.clone(), false));
    Ok(())
}

/// The refusal of a comparison neither of whose operands holds the other.
pub(super) fn incomparable(a: &Type, b: &Type, ordered: bool) -> anyhow::Error {
    match ordered {
        true => anyhow!(
            "cannot order {a} against {b}: neither type holds the other, so the answer \
             never depends on the values"
        ),
        false => anyhow!(
            "cannot compare {a} with {b}: neither type holds the other, so the two are \
             never equal"
        ),
    }
}

/// Whether `a` and `b` are constructors of different kinds, neither of
/// which holds the other whatever is under them (a reference and a
/// function, a number and an abstract type): a union, an open cell and a
/// primitive that holds a constructor's values are no kind.
pub(super) fn kinds_apart(env: &Env, a: &Type, b: &Type) -> Result<bool> {
    let kind = |t: &Type| {
        let t = match t {
            Type::Ref(_) if !t.is_trait_ref(env) => t.lookup_ref(env)?,
            t => t.clone(),
        };
        Ok::<_, anyhow::Error>(match &t {
            Type::Primitive(p)
                if !p.is_empty()
                    && !p.intersects(
                        Typ::Array | Typ::Map | Typ::Error | Typ::Abstract,
                    ) =>
            {
                Some(0)
            }
            Type::Array(_) => Some(1),
            Type::List(_) => Some(2),
            Type::Map(_) => Some(3),
            Type::Tuple(_) => Some(4),
            Type::Struct(_) => Some(5),
            Type::Variant(..) => Some(6),
            Type::Fn(_) => Some(7),
            Type::ByRef(..) => Some(8),
            Type::Error(_) => Some(9),
            Type::Abstract { .. } => Some(10),
            _ => None,
        })
    };
    Ok(match (kind(a)?, kind(b)?) {
        (Some(0), Some(0)) => false,
        (Some(x), Some(y)) => x != y,
        _ => false,
    })
}

/// Whether `t` is one type: a single primitive, or one constructor (an
/// array, a tuple, a function); a union or an open cell is not.
pub(super) fn one_type(env: &Env, t: &Type) -> Result<bool> {
    Ok(match &stands_for(env, t)? {
        Type::Primitive(p) => p.exactly_one().is_some() || p.is_empty(),
        Type::Set(_) | Type::TVar(_) | Type::Rigid(_) | Type::Scheme(_) | Type::Any => {
            false
        }
        _ => true,
    })
}

/// Refuse `t`, which is more than one type, where `Singleton` asks for one.
pub(super) fn not_one(env: &Env, t: &Type) -> Result<()> {
    let shown = deep(t);
    match Type::Primitive(Typ::number()).contains(env, t)? {
        true => {
            bail!("cannot compute with {shown}: both operands must be one numeric type")
        }
        false => bail!("{shown} is more than one type, where `Singleton` asks for one"),
    }
}

/// `e`, refusing the value `a` that waited on the union `b`, told of the
/// cells of `fixed` that are members of `b` and would have taken `a` open:
/// what reached them first decided them.
fn decided_before(
    env: &Env,
    e: anyhow::Error,
    a: &Type,
    b: &Type,
    fixed: &[TVar],
) -> anyhow::Error {
    let ms: &[Type] = match b {
        Type::Set(ms) => ms,
        _ => &[],
    };
    let takers: SmallVec<[&TVar; 2]> = fixed
        .iter()
        .filter(|v| ms.iter().any(|m| matches!(m, Type::TVar(m) if m.same_cell(v))))
        .filter(|v| crate::typ::mismatch::cell_admits(v, env, a).unwrap_or(false))
        .collect();
    if takers.is_empty() {
        return e;
    }
    let mut was: LPooled<String> = LPooled::take();
    for (i, v) in takers.iter().enumerate() {
        let t = v.binding().map(|t| deep(&t)).unwrap_or(Type::Bottom);
        let sep = match i {
            0 => "",
            _ if i + 1 == takers.len() => " and ",
            _ => ", ",
        };
        let _ = write!(was, "{sep}{v} as {t}");
    }
    let told = format_compact!(
        "{a} goes to no member of {b}: what reached the union before it decided \
         {was}, and a decided member takes no other type"
    );
    Told::over(e, &told)
}

impl Solving {
    /// Fix every cell an input left open.
    pub fn finish(&mut self, env: &Env) -> Result<()> {
        self.fix_scope(env, 0, true, 0)?;
        // a cell only what the check decided holds (an empty literal's
        // element) is one it left open too
        loop {
            let mut held = SmallVec::new();
            for v in self.cells.iter() {
                if let Some(b) = v.binding() {
                    cells_of(&b, false, &mut held)
                }
            }
            held.retain(|v: &mut TVar| fixes(v, 0) && v.level() == Level::TOP);
            let before = self.cells.len();
            held.iter().for_each(|v| self.track(v));
            if self.cells.len() == before {
                break;
            }
            self.fix_scope(env, 0, true, 0)?
        }
        for v in self.cells.iter() {
            if v.is_owned()
                && let Some(Type::Set(ref ms)) = v.binding()
            {
                let n = join_flows(env, ms)?;
                if !matches!(&n, Type::Set(ns) if ns.len() == ms.len()) {
                    v.write_cell(|c| c.set_binding(Some(n)));
                }
            }
        }
        self.judge(env)?;
        self.dead_arms(env)
    }

    /// Fix the cells met since `mark` that are at `min` or deeper and that
    /// no scheme variable reaches; with `last`, every cell left. Stage 1
    /// drains unfed pending uses (`Flow`) and non-waiting cells to a fixed
    /// point; stage 2 (`last`) refuses unblocked ambiguous union choices and
    /// directed cycles of pending uses, then forces any remaining cells.
    pub(super) fn fix_scope(
        &mut self,
        env: &Env,
        min: u32,
        last: bool,
        mark: usize,
    ) -> Result<()> {
        let prev_min = std::mem::replace(&mut self.fixing_min, min);
        let res = (|| {
            loop {
                loop {
                    let p = self.fix_pending(env, min, mark)?;
                    let c = self.fix_cells(env, min, last, mark, false)?;
                    if !p && !c {
                        break;
                    }
                }
                if !last {
                    break;
                }
                if self.resolve_deriving_held(env, min, mark)? {
                    continue;
                }
                self.refuse_pending_cycle(min, mark)?;
                if !self.fix_cells(env, min, last, mark, true)? {
                    break;
                }
            }
            if last && !self.strips.is_empty() {
                let held = self.pending_held_back(min, mark);
                if let Some((_, _, _, _, made)) = self.strips.iter().find(|(op, ..)| {
                    open_cells(op).iter().all(|v| self.fixable(&held, v, min))
                }) {
                    return Err(placed(
                        made,
                        anyhow!(
                            "the type of the operand of ? or $ is not known here: annotate it"
                        ),
                    ));
                }
            }
            Ok(())
        })();
        self.fixing_min = prev_min;
        res
    }

    fn has_pending(&self) -> bool {
        !(self.held.is_empty() && self.strips.is_empty())
            || self.selects.iter().any(|x| !x.waiting.is_empty())
    }

    fn pending_held_back(&self, min: u32, mark: usize) -> HeldBack {
        let own = self.cells[mark..].iter().filter(|v| fixes(v, min)).cloned();
        let pending = self.held.iter().flat_map(|(a, b, _)| [a, b]);
        let pending = pending.chain(self.selects.iter().flat_map(|s| s.waiting.iter()));
        let pending = pending.chain(self.strips.iter().map(|(operand, ..)| operand));
        let pending: SmallVec<[TVar; 4]> = pending.flat_map(open_cells).collect();
        self.held_back(own.chain(pending), min)
    }

    /// Reverse index from an open cell `c` to every open cell `u` whose lower
    /// bounds contain `c` (including inside constructors such as `List<c>`).
    fn lower_into(&self) -> LPooled<AHashMap<usize, SmallVec<[TVar; 2]>>> {
        let mut out: LPooled<AHashMap<usize, SmallVec<[TVar; 2]>>> = LPooled::take();
        for u in self.cells.iter() {
            if !u.is_open() {
                continue;
            }
            for l in u.cell_lower().iter() {
                for c in open_cells(l) {
                    if !c.same_cell(u) {
                        let entry = out.entry(c.cell_addr()).or_default();
                        if !entry.iter().any(|w| w.same_cell(u)) {
                            entry.push(u.clone());
                        }
                    }
                }
            }
        }
        out
    }

    /// Directed forward reach from each pending use's output cells across
    /// covariant upper bounds, sinks, cross-depth flows, and use outputs.
    fn pending_reaches(
        &self,
    ) -> LPooled<AHashMap<usize, SmallVec<[(Pending, usize); 1]>>> {
        let lower_into = self.lower_into();
        let mut fed: LPooled<AHashMap<usize, SmallVec<[(Pending, usize); 1]>>> =
            LPooled::take();
        let mut mark = |key: (Pending, usize), mut work: SmallVec<[TVar; 8]>| {
            let mut seen: LPooled<AHashSet<usize>> = LPooled::take();
            while let Some(v) = work.pop() {
                if !v.is_open() || !seen.insert(v.cell_addr()) {
                    continue;
                }
                fed.entry(v.cell_addr()).or_default().push(key);
                for u in v.cell_upper().iter() {
                    negative_cells(u, false, &mut work);
                }
                work.extend(known(&v, |k| k.sinks.clone()));
                if let Some(targets) = lower_into.get(&v.cell_addr()) {
                    work.extend(targets.iter().cloned());
                }
                for (u, _, _) in uses(&v).iter() {
                    match u {
                        Use::Field { out, write: true, .. }
                        | Use::Index { out, write: true, .. } => {
                            let mut cs = SmallVec::new();
                            cells_of(out, false, &mut cs);
                            work.extend(cs);
                        }
                        Use::Field { out, .. }
                        | Use::Index { out, .. }
                        | Use::Element { out }
                        | Use::With { out, .. } => {
                            negative_cells(out, false, &mut work);
                        }
                        Use::Call { args, out, throws }
                        | Use::Method { args, out, throws, .. } => {
                            for (_, a) in args.iter() {
                                negative_cells(a, true, &mut work);
                            }
                            negative_cells(out, false, &mut work);
                            negative_cells(throws, false, &mut work);
                        }
                        Use::Write { value } => negative_cells(value, true, &mut work),
                        Use::Routed(_, of) => {
                            let mut cs = SmallVec::new();
                            of.cells(&mut cs);
                            work.extend(cs);
                        }
                        Use::Select(_) => (),
                    }
                }
            }
        };
        for (i, (_, b, _)) in self.held.iter().enumerate() {
            mark((Pending::Held, i), open_cells(b).into_iter().collect());
        }
        for id in 0..self.selects.len() {
            if self.select_pending(id) {
                mark((Pending::Select, id), self.select_cells(id).into_iter().collect());
            }
        }
        for (i, (_, out, raised, _, _)) in self.strips.iter().enumerate() {
            let starts = open_cells(out)
                .into_iter()
                .chain(raised.iter().flat_map(open_cells))
                .collect();
            mark((Pending::Strip, i), starts);
        }
        fed
    }

    /// At `last`, refuse any unblocked ambiguous union choice, or any directed
    /// cycle of pending `held`/`select`/`strip` uses blocked by `fed_by`.
    fn refuse_pending_cycle(&self, min: u32, mark: usize) -> Result<()> {
        if !self.has_pending() {
            return Ok(());
        }
        let held = self.pending_held_back(min, mark);
        let fed = self.pending_reaches();
        for (i, (a, b, scheme)) in self.held.iter().enumerate() {
            if *scheme {
                continue;
            }
            let (avs, bvs) = (open_cells(a), open_cells(b));
            if !a.has_scheme()
                && !b.has_scheme()
                && avs.iter().chain(bvs.iter()).all(|v| self.fixable(&held, v, min))
                && !fed_by(&fed, (Pending::Held, i), &avs)
            {
                bail!(
                    "{a} could go to more than one member of the union {b}, and nothing \
                     has decided which"
                );
            }
        }
        let cycle_msg = || {
            anyhow!(
                "type inference cycle: annotate one of the bindings or expressions in \
                 this cycle"
            )
        };
        for (i, (operand, _, _, _, made)) in self.strips.iter().enumerate() {
            if operand.has_scheme() {
                continue;
            }
            let ins = open_cells(operand);
            if ins.iter().all(|v| self.fixable(&held, v, min))
                && fed_by(&fed, (Pending::Strip, i), &ins)
            {
                return Err(placed(made, cycle_msg()));
            }
        }
        for (id, s) in self.selects.iter().enumerate() {
            for t in &s.waiting {
                if t.has_scheme() {
                    continue;
                }
                let ins = open_cells(t);
                if ins.iter().all(|v| self.fixable(&held, v, min))
                    && fed_by(&fed, (Pending::Select, id), &ins)
                {
                    return Err(placed(&s.made, cycle_msg()));
                }
            }
        }
        for (i, (a, b, scheme)) in self.held.iter().enumerate() {
            if *scheme || a.has_scheme() || b.has_scheme() {
                continue;
            }
            let (avs, bvs) = (open_cells(a), open_cells(b));
            if avs.iter().chain(bvs.iter()).all(|v| self.fixable(&held, v, min))
                && fed_by(&fed, (Pending::Held, i), &avs)
            {
                return Err(cycle_msg());
            }
        }
        Ok(())
    }

    /// When deriving an instance for a call site whose external type is
    /// already decided (`self.deriving`), pick a valid witness member for an
    /// unblocked ambiguous union entry left in `self.held`, preferring one
    /// that imposes no new solver writes.
    fn resolve_deriving_held(
        &mut self,
        env: &Env,
        min: u32,
        mark: usize,
    ) -> Result<bool> {
        if !self.deriving || self.held.is_empty() {
            return Ok(false);
        }
        let held = self.pending_held_back(min, mark);
        let fed = self.pending_reaches();
        let Some(idx) = self.held.iter().enumerate().find_map(|(i, (a, b, scheme))| {
            if *scheme || a.has_scheme() || b.has_scheme() {
                return None;
            }
            let (avs, bvs) = (open_cells(a), open_cells(b));
            (avs.iter().chain(bvs.iter()).all(|v| self.fixable(&held, v, min))
                && !fed_by(&fed, (Pending::Held, i), &avs))
            .then_some(i)
        }) else {
            return Ok(false);
        };
        let (a, b, _) = self.held.remove(idx);
        let (a_deep, b_deep) = (deep(&a), deep(&b));
        let mut members: SmallVec<[Type; 8]> = SmallVec::new();
        let mut open_members: SmallVec<[Type; 4]> = SmallVec::new();
        b_deep.union_members_with(env, &mut members, &mut |v| {
            open_members.push(Type::TVar(v.clone()));
        })?;
        members.extend(open_members);
        if !a_deep.has_free()
            && !a_deep.has_rigid()
            && members.iter().any(|m| self.probe_vacuous(env, &a_deep, m))
        {
            return Ok(true);
        }
        let n = self.held.len();
        for require_immediate in [true, false] {
            for m in &members {
                let ok = self.attempting(|s| {
                    s.constrain(env, &a_deep, m)?;
                    if require_immediate {
                        if s.held.len() != n {
                            bail!("still held");
                        }
                    } else if s.held[n..].iter().any(|(ha, hb, _)| {
                        strictly_identical(ha, &a_deep) && strictly_identical(hb, &b_deep)
                    }) {
                        bail!("unchanged held");
                    }
                    Ok(())
                });
                if ok {
                    return Ok(true);
                }
            }
        }
        self.held.insert(idx, (a, b, false));
        Ok(false)
    }

    /// Pay every pending use ready in directed dataflow (`!fed_by`) order.
    fn fix_pending(&mut self, env: &Env, min: u32, mark: usize) -> Result<bool> {
        let mut any = false;
        let mut progress = true;
        while progress && self.has_pending() {
            progress = false;
            let held = self.pending_held_back(min, mark);
            let fed = self.pending_reaches();
            let free = |key: (Pending, usize), ins: &[TVar]| !fed_by(&fed, key, ins);
            let mut ready_held: SmallVec<[bool; 8]> =
                SmallVec::from_elem(false, self.held.len());
            let mut any_ready_held = false;
            for i in 0..self.held.len() {
                let (a, b, scheme) = self.held[i].clone();
                if scheme || a.has_scheme() || b.has_scheme() {
                    continue;
                }
                let (avs, bvs) = (open_cells(&a), open_cells(&b));
                let ready =
                    avs.iter().chain(bvs.iter()).all(|v| self.fixable(&held, v, min));
                if ready && free((Pending::Held, i), &avs) {
                    ready_held[i] = true;
                    any_ready_held = true;
                } else if avs.iter().chain(bvs.iter()).any(quantified) {
                    self.held[i].2 = true;
                    let pair = Type::Tuple(TypSlice::from_iter([a.clone(), b.clone()]));
                    self.leave(&pair, |ls| {
                        let same = |l: &Left| match l {
                            Left::Held(p) => {
                                strictly_identical(&p.0, &a)
                                    && strictly_identical(&p.1, &b)
                            }
                            _ => false,
                        };
                        (!ls.iter().any(same))
                            .then(|| Left::Held(Arc::new((a.clone(), b.clone()))))
                    })
                }
            }
            if any_ready_held {
                let mut groups: SmallVec<[(Type, SmallVec<[Type; 2]>); 2]> =
                    SmallVec::new();
                let prev = std::mem::take(&mut self.held);
                for (entry, is_ready) in prev.into_iter().zip(ready_held) {
                    if !is_ready {
                        self.held.push(entry);
                        continue;
                    }
                    let (a, b, _) = entry;
                    if let Some((_, values)) =
                        groups.iter_mut().find(|(gb, _)| strictly_identical(gb, &b))
                    {
                        values.push(a);
                    } else {
                        let mut values = SmallVec::new();
                        values.push(a);
                        groups.push((b, values));
                    }
                }
                let mut iter = groups.into_iter();
                while let Some((b, values)) = iter.next() {
                    let bvs = open_cells(&b);
                    let mut fixed: SmallVec<[TVar; 2]> = SmallVec::new();
                    for v in bvs.iter().filter(|v| decided(v)) {
                        self.fix(env, v)?;
                        fixed.push(v.clone())
                    }
                    let mut group_progress = false;
                    for a in values {
                        group_progress |= self.place_held(env, &a, &b, &fixed)?
                    }
                    if group_progress {
                        progress = true;
                        for (rb, rvalues) in iter {
                            for ra in rvalues {
                                self.held.push((ra, rb.clone(), false));
                            }
                        }
                        break;
                    }
                }
            }
            let ready = |s: &Self, id: usize, t: &Type| {
                if t.has_scheme() {
                    return false;
                }
                let ins = open_cells(t);
                ins.iter().all(|v| s.fixable(&held, v, min))
                    && free((Pending::Select, id), &ins)
            };
            let awaited = |id: usize, v: &TVar| {
                !free((Pending::Select, id), std::slice::from_ref(v))
            };
            progress |= self.select_waiting(env, &ready, &awaited)?;
            for i in (0..self.strips.len()).rev() {
                let (operand, out, raised, extends, made) = self.strips[i].clone();
                if operand.has_scheme() {
                    continue;
                }
                let ins = open_cells(&operand);
                let unfed = free((Pending::Strip, i), &ins);
                if ins.iter().all(|v| self.fixable(&held, v, min)) && unfed {
                    self.strips.swap_remove(i);
                    ins.iter().try_for_each(|v| self.fix(env, v))?;
                    let raises = raised.is_some();
                    if !strippable(env, &deep(&operand), raises)? {
                        self.fix_in(env, &operand)?;
                        if !strippable(env, &deep(&operand), raises)?
                            && (operand.has_scheme()
                                || open_cells(&operand).iter().any(quantified))
                        {
                            let unknown = anyhow!(
                                "the type of the operand of ? or $ is not known here: annotate it"
                            );
                            return Err(placed(&made, unknown));
                        }
                    }
                    self.stripped(env, &deep(&operand), &out, &raised, &extends, min)
                        .map_err(|e| placed(&made, e))?;
                    progress = true;
                    // `swap_remove` invalidated remaining `Pending::Strip` indices in `fed`.
                    break;
                } else if ins.iter().any(quantified) {
                    let unknown = anyhow!(
                        "the type of the operand of ? or $ is not known here: annotate it"
                    );
                    return Err(placed(&made, unknown));
                } else if unfed
                    && self.reaches_scheme(&operand)
                    && let Some(shape) = shaped(env, &operand, raised.is_some())?
                {
                    self.strips.swap_remove(i);
                    self.stripped(env, &shape, &out, &raised, &extends, min)
                        .map_err(|e| placed(&made, e))?;
                    progress = true;
                    break;
                }
            }
            any |= progress;
        }
        Ok(any)
    }

    /// Open cells reachable from unmet uses, held unions, pending selects, or
    /// pending `?`/`$` strips starting from `mark`.
    fn waiting_cells(&self, env: &Env, mark: usize) -> Cells {
        self.waiting_cells_with(env, mark, false, None)
    }

    /// [`Self::waiting_cells`]; with `all_open_selects`, also includes selects
    /// that already routed once but still have open scrutinee/residue cells
    /// that could receive further flows later in the block; `extra_seeds`
    /// seeds additional open cells that may receive further writes later in
    /// the block (such as `<-` targets or live negative-position cells).
    fn waiting_cells_with(
        &self,
        env: &Env,
        mark: usize,
        all_open_selects: bool,
        extra_seeds: Option<&AHashSet<usize>>,
    ) -> Cells {
        // A `Singleton` cell bounded within `Primitive` that already has a
        // single primitive lower bound can take no other valid type, so
        // downstream pending uses cannot widen it.
        let is_primitive_bound = |u: &Type| {
            let mut cur = shallow(u);
            let mut seen: SmallVec<[TypeDefId; 4]> = SmallVec::new();
            loop {
                match cur {
                    Type::Primitive(_) => return true,
                    Type::Ref(_) => match cur.lookup_ref_probe(env) {
                        Some((key, next)) if !seen.contains(&key) => {
                            seen.push(key);
                            cur = shallow(&next);
                        }
                        _ => return false,
                    },
                    _ => return false,
                }
            }
        };
        let fixed_singleton = |v: &TVar| {
            singleton(v)
                && v.cell_above().iter().any(is_primitive_bound)
                && v.cell_lower()
                    .iter()
                    .any(|l| matches!(shallow(l), Type::Primitive(p) if p.len() == 1))
        };
        let mut waiting = Cells::new();
        for v in self.cells[mark..].iter().filter(|v| !v.is_bound() && !quantified(v)) {
            for (u, _, _) in uses(v).iter().filter(|(_, met, _)| !met) {
                for o in use_outs(u).iter() {
                    self.reach_filtered(&Type::TVar(o.clone()), &mut waiting, |u| {
                        !fixed_singleton(u)
                    })
                }
            }
        }
        for (_, b, _) in self.held.iter() {
            for v in open_cells(b) {
                self.reach_filtered(&Type::TVar(v), &mut waiting, |u| !fixed_singleton(u))
            }
        }
        for id in 0..self.selects.len() {
            let active = match all_open_selects {
                false => self.select_pending(id),
                true => {
                    !self.selects[id].waiting.is_empty()
                        || !self.select_ins(id).is_empty()
                }
            };
            if active {
                for v in self.select_cells(id) {
                    self.reach_filtered(&Type::TVar(v), &mut waiting, |u| {
                        !fixed_singleton(u)
                    })
                }
            }
        }
        for (_, out, raised, _, _) in self.strips.iter() {
            for v in open_cells(out).into_iter().chain(raised.iter().flat_map(open_cells))
            {
                self.reach_filtered(&Type::TVar(v), &mut waiting, |u| !fixed_singleton(u))
            }
        }
        if let Some(seeds) = extra_seeds
            && !seeds.is_empty()
        {
            for v in self.cells[mark..].iter().filter(|v| {
                !v.is_bound()
                    && !quantified(v)
                    && seeds.contains(&v.cell_addr())
                    && !fixed_singleton(v)
            }) {
                waiting.insert(v);
            }
        }
        if !waiting.is_empty() {
            let mut work: LPooled<Vec<TVar>> = LPooled::take();
            work.extend(waiting.iter().cloned());
            let mut next: SmallVec<[TVar; 8]> = SmallVec::new();
            // Direct head-level flow: new top-level values may arrive at `v`,
            // so its upper bounds, sinks, and uses may fire.
            while let Some(v) = work.pop() {
                if !v.is_open() {
                    continue;
                }
                next.clear();
                for u in v.cell_upper().iter() {
                    negative_cells(u, false, &mut next);
                }
                next.extend(known(&v, |k| k.sinks.clone()));
                uses(&v).iter().for_each(|(u, _, _)| next.extend(use_outs(u)));
                for u in next.drain(..) {
                    if u.is_open() && !fixed_singleton(&u) && waiting.insert(&u) {
                        work.push(u);
                    }
                }
            }
            // Interior containment: `v` appears inside a constructor in `u`'s
            // lower bounds (e.g. `List<v>`). `u` must wait so fixing `u` does
            // not prematurely fix `v`, but interior changes cannot re-trigger
            // `u`'s already-met uses.
            let lower_into = self.lower_into();
            work.extend(waiting.iter().cloned());
            while let Some(v) = work.pop() {
                if !v.is_open() {
                    continue;
                }
                next.clear();
                for u in v.cell_upper().iter() {
                    negative_cells(u, false, &mut next);
                }
                next.extend(known(&v, |k| k.sinks.clone()));
                if let Some(targets) = lower_into.get(&v.cell_addr()) {
                    next.extend(targets.iter().cloned());
                }
                for u in next.drain(..) {
                    if u.is_open() && !fixed_singleton(&u) && waiting.insert(&u) {
                        work.push(u);
                    }
                }
            }
        }
        waiting
    }

    /// Settle already-decided, non-written, positive open cells of a captured
    /// outer binding `t` (such as `let n = 1 + 2` or `let xs = [1, 2]`) so a
    /// closure capturing `t` stays polymorphic when `t`'s type is already
    /// determined. Returns `true` if `t` now has no open non-generic cells at
    /// `max_depth` or shallower.
    pub fn try_settle_captured(
        &mut self,
        env: &Env,
        t: &Type,
        max_depth: u32,
        written_cells: &AHashSet<usize>,
    ) -> Result<bool> {
        let roots = open_cells(t);
        if !roots.iter().any(|v| {
            !quantified(v) && !v.level().is_generic() && v.level().depth() <= max_depth
        }) {
            return Ok(true);
        }
        let mut neg: SmallVec<[TVar; 8]> = SmallVec::new();
        negative_cells(t, true, &mut neg);
        if !neg.is_empty() {
            return Ok(false);
        }
        let check_upstream = |starts: &[TVar],
                              waiting: &Cells,
                              allow_routed: bool|
         -> (bool, LPooled<AHashSet<usize>>) {
            let mut seen: LPooled<AHashSet<usize>> = LPooled::take();
            let mut work: SmallVec<[TVar; 8]> = starts.iter().cloned().collect();
            let mut ok = true;
            while let Some(u) = work.pop() {
                if !u.is_open()
                    || quantified(&u)
                    || u.level().is_generic()
                    || !seen.insert(u.cell_addr())
                {
                    continue;
                }
                if u.level().depth() > max_depth
                    || written_cells.contains(&u.cell_addr())
                    || !decided(&u)
                    || waiting.has(&u)
                    || uses(&u).iter().any(|(us, met, _)| {
                        !met && !(allow_routed && matches!(us, Use::Routed(..)))
                    })
                {
                    ok = false;
                }
                let mut below: SmallVec<[TVar; 4]> = SmallVec::new();
                u.cell_lower().iter().for_each(|l| cells_of(l, false, &mut below));
                work.extend(below);
                work.extend(feeders(&u));
                work.extend(known(&u, |k| k.from.clone()));
            }
            (ok, seen)
        };
        loop {
            let waiting = self.waiting_cells_with(env, 0, true, Some(written_cells));
            let (ready, needed) = check_upstream(&roots, &waiting, false);
            if ready {
                break;
            }
            let mut progress = false;
            for id in 0..self.selects.len() {
                if self.selects[id].waiting.is_empty() && self.select_ins(id).is_empty() {
                    continue;
                }
                if !self.select_cells(id).iter().any(|v| needed.contains(&v.cell_addr()))
                {
                    continue;
                }
                let ins = self.select_ins(id);
                if ins.is_empty() {
                    continue;
                }
                let (ins_ok, _) = check_upstream(&ins, &waiting, true);
                if !ins_ok {
                    continue;
                }
                let mut moved = false;
                for v in ins.iter() {
                    if v.is_open() {
                        self.fix(env, v)?;
                        moved |= v.is_bound();
                    }
                }
                let sid = id;
                moved |=
                    self.select_waiting(env, &|_, cur, _| cur == sid, &|_, _| false)?;
                if moved {
                    progress = true;
                    break;
                }
            }
            if progress {
                continue;
            }
            for i in (0..self.strips.len()).rev() {
                let (operand, out, raised, extends, made) = self.strips[i].clone();
                if operand.has_scheme() {
                    continue;
                }
                let blocks = open_cells(&out)
                    .into_iter()
                    .chain(raised.iter().flat_map(open_cells))
                    .any(|v| needed.contains(&v.cell_addr()));
                if !blocks {
                    continue;
                }
                let ins = open_cells(&operand);
                if ins.is_empty() {
                    continue;
                }
                let (ins_ok, _) = check_upstream(&ins, &waiting, false);
                if !ins_ok {
                    continue;
                }
                self.strips.swap_remove(i);
                for v in ins.iter() {
                    self.fix(env, v)?;
                }
                self.stripped(env, &deep(&operand), &out, &raised, &extends, 0)
                    .map_err(|e| placed(&made, e))?;
                progress = true;
                break;
            }
            if !progress {
                return Ok(false);
            }
        }
        for v in roots {
            if v.is_open()
                && !quantified(&v)
                && !v.level().is_generic()
                && v.level().depth() <= max_depth
            {
                self.fix(env, &v)?;
            }
        }
        Ok(!super::has_open_cell_at_or_below(t, max_depth))
    }

    /// Fix open cells from `mark` onward at depth `>= min`; with `force`,
    /// routes remaining waiting selects and fixes cells regardless of `waiting`.
    fn fix_cells(
        &mut self,
        env: &Env,
        min: u32,
        _last: bool,
        mark: usize,
        force: bool,
    ) -> Result<bool> {
        let mine: Vec<TVar> =
            self.cells[mark..].iter().filter(|v| fixes(v, min)).cloned().collect();
        let held = self.held_back(mine.iter().cloned(), min);
        let (flowing, empty): (Vec<TVar>, Vec<TVar>) =
            mine.into_iter().partition(|v| decided(v));
        let (constraining_flowing, rest_flowing): (Vec<TVar>, Vec<TVar>) =
            flowing.into_iter().partition(|v| copied_formal(v) || singleton(v));
        let (reads_type_empty, rest_empty): (Vec<TVar>, Vec<TVar>) =
            empty.into_iter().partition(|v| reads_type(v));
        let waiting = if force { Cells::new() } else { self.waiting_cells(env, mark) };
        let mut fixed = false;
        if force {
            let mine = |s: &Self, id: usize, t: &Type| {
                !t.has_scheme()
                    && s.looked(env, id, &deep(t)).iter().all(|v| fixes(v, min))
            };
            fixed |= self.select_waiting(env, &mine, &|_, _| false)?;
        }
        let fix_pass = |s: &mut Self, cells: Vec<TVar>| -> Result<bool> {
            let mut any = false;
            for v in cells {
                let mine = fixes(&v, min);
                let now = s.fixable(&held, &v, min) && (force || !waiting.has(&v));
                if mine && now {
                    s.fix(env, &v)?;
                    any = true;
                    if !matches!(v.binding(), Some(Type::Bottom)) {
                        s.unread(&v)?
                    }
                }
            }
            Ok(any)
        };
        fixed |= fix_pass(self, constraining_flowing)?;
        fixed |= fix_pass(self, reads_type_empty)?;
        fixed |= fix_pass(self, rest_flowing)?;
        fixed |= fix_pass(self, rest_empty)?;
        if force {
            for (a, b, scheme) in &self.held {
                if !scheme
                    && open_cells(a)
                        .into_iter()
                        .chain(open_cells(b))
                        .all(|v| self.fixable(&held, &v, min))
                {
                    bail!(
                        "{a} could go to more than one member of the union {b}, and \
                         nothing has decided which"
                    )
                }
            }
        }
        Ok(fixed)
    }

    /// Fix every cell of `t`, those nothing has decided included.
    pub(super) fn fix_in(&mut self, env: &Env, t: &Type) -> Result<()> {
        loop {
            let cells = open_cells(t);
            if cells.is_empty() {
                return Ok(());
            }
            cells.iter().try_for_each(|v| self.fix(env, v))?;
            if !cells.iter().any(|v| v.is_bound()) {
                return Ok(());
            }
        }
    }

    /// Place the value `a` that waited on the union `b`. Decided parts of `a`
    /// fix first; if that narrows `b` to a unique member, constrain into it
    /// before fixing remaining open cells of `a`. Otherwise fix all cells of
    /// `a` and resolve against `b`.
    fn place_held(
        &mut self,
        env: &Env,
        a: &Type,
        b: &Type,
        fixed: &[TVar],
    ) -> Result<bool> {
        let avs = open_cells(a);
        for v in avs.iter().filter(|v| decided(v)) {
            self.fix(env, v)?;
        }
        let (a_now, union) = (deep(a), deep(b));
        if a_now.has_free() {
            let n = self.held.len();
            if self.attempting(|s| {
                s.constrain(env, &a_now, &union)?;
                match s.held.len() == n {
                    true => Ok(()),
                    false => bail!("still held"),
                }
            }) {
                return Ok(true);
            }
        }
        for v in &avs {
            self.fix(env, v)?;
        }
        let (a, union) = (deep(a), deep(b));
        let n = self.held.len();
        self.resolving = true;
        let r = self.constrain(env, &a, &union);
        self.resolving = false;
        r.map_err(|e| decided_before(env, e, &a, b, fixed))?;
        Ok(self.held.len() == n)
    }

    /// Leave `w` open to be fixed again once `of`, a cell being fixed, is
    /// ([`Self::after`]).
    fn follow(&mut self, of: TVar, w: &TVar) {
        debug(|| format!("'{} Again '{}", ShortName(&w.name), ShortName(&of.name)));
        if !self.after.iter().any(|(o, x)| o.same_cell(&of) && x.same_cell(w)) {
            self.after.push((of, w.clone()))
        }
    }

    /// Whether `w` was left open to be fixed again once `v` is.
    fn fixed_again_after(&self, w: &TVar, v: &TVar) -> bool {
        self.after.iter().any(|(of, x)| of.same_cell(v) && x.same_cell(w))
    }

    /// Give `v` one type: the union of what flows into it, or, where
    /// nothing does, the narrowest of what its uses demand for a
    /// type-directed (`reads_type`) cell and bottom otherwise.
    pub(super) fn fix(&mut self, env: &Env, v: &TVar) -> Result<()> {
        ensure_sufficient(|| self.fix_cell(env, v)).map_err(|e| self.placed_at(v, e))
    }

    fn fix_cell(&mut self, env: &Env, v: &TVar) -> Result<()> {
        if v.is_bound() || quantified(v) || !self.fixing.insert(v.cell_addr()) {
            return Ok(());
        }
        let mut open_below: SmallVec<[TVar; 2]> = SmallVec::new();
        let r = self.fixed(env, v, &mut open_below);
        self.fixing.remove(&v.cell_addr());
        let Some(r) = r? else { return Ok(()) };
        let routes =
            || uses(v).iter().any(|(u, met, _)| !met && matches!(u, Use::Routed(..)));
        if v.cell_lower().is_empty()
            && !matches!(r, Type::Bottom)
            && routes()
            && reads_type(v)
        {
            self.constrain(env, &r, &Type::TVar(v.clone()))?
        }
        debug(|| {
            let cells = traced_cells(&[&Type::TVar(v.clone()), &r]);
            format!("fix '{} := {r}{cells}", ShortName(&v.name))
        });
        let fixed_from_bound = demanded(v) && !matches!(r, Type::Bottom);
        let bound = match fixed_from_bound {
            true => {
                // Exclude any upper bound reaching `v` itself or a cell currently
                // being fixed so `Settled.above` never forms a cycle.
                let above: SmallVec<[Type; 2]> = v
                    .cell_above()
                    .into_iter()
                    .filter(|a| {
                        !open_cells(a).iter().any(|w| {
                            w.same_cell(v) || self.fixing.contains(&w.cell_addr())
                        })
                    })
                    .collect();
                Type::Settled(crate::typ::Settled::demanded(
                    v.name.clone(),
                    r.clone(),
                    above,
                    false,
                ))
            }
            false => r.clone(),
        };
        v.try_write(|c| c.set_binding(Some(bound)));
        if !matches!(r, Type::Bottom) {
            for i in 0..uses(v).len() {
                let (u, met, made) = uses(v)[i].clone();
                if !met
                    && !matches!(u, Use::Select(_))
                    && self.apply(env, &u, &r).map_err(|e| placed(&made, e))?
                {
                    self.write(v, Kept::Met(i));
                }
            }
        }
        // a cell still open that flows into this one is decided later, by
        // its own scope: whatever decides it must fit what this one now is.
        // At ⊥ nothing decided this one, which asks nothing of the other.
        // The other holds this cell, not its type: a type is asked of it
        // only where one is asked of this one ([`Self::asked_of_above`])
        if !matches!(r, Type::Bottom) {
            let held = Type::TVar(v.clone());
            for u in open_below.iter().filter(|u| !u.is_bound() && !quantified(u)) {
                if u.level().depth() < v.level().depth()
                    && self.effective_depth(&r) > u.level().depth()
                {
                    let extruded = self.extrude(env, &r, Polarity::Neg, u.level())?;
                    self.escapes(&extruded, u.level())?;
                    self.sinks_sealed(u)?;
                }
                let Some(lower) = self.record(u, &held, false) else { continue };
                self.track(u);
                self.one_at_every_call(u, &[])?;
                lower.iter().try_for_each(|l| self.relate(env, l, &r))?
            }
        }
        crate::typ::tvar::prove_ground_by_parts(v);
        let judged = |c: &Type| matches!(c, Type::Bound(_)) || c.is_trait_ref(env);
        let mut again: SmallVec<[TVar; 2]> = SmallVec::new();
        let mut i = 0;
        while i < self.after.len() {
            if !self.after[i].0.same_cell(v) {
                i += 1;
                continue;
            }
            let (_, w) = self.after.swap_remove(i);
            if !w.is_bound() {
                again.push(w);
            }
        }
        again.iter().try_for_each(|w| self.fix(env, w))?;
        // a flow from a cell that was being fixed around this one was
        // left out: what that cell is now fits here, or no finite type
        // holds both
        if self.fixing.is_empty() {
            for (from, to) in std::mem::take(&mut self.cycles) {
                let (from, to) = (Type::TVar(from), Type::TVar(to));
                self.constrain(env, &deep(&from), &deep(&to)).map_err(|_| infinite())?
            }
        }
        if v.cell_above().iter().any(judged) {
            self.judged.push(v.clone())
        }
        Ok(())
    }

    /// Whether something is asked of the type of `v`: it flows into a
    /// type, or into a cell that is not its own twin at a shallower level
    /// ([`Self::extrude`]). A twin is `v` seen from there, asked what `v`
    /// is asked, and a cell wanted as nothing (an instance at ⊥) is asked
    /// nothing.
    pub(super) fn type_asked(&self, v: &TVar) -> bool {
        let mut seen: SmallVec<[usize; 4]> = SmallVec::from_iter([v.cell_addr()]);
        let mut work: SmallVec<[TVar; 2]> = SmallVec::from_iter([v.clone()]);
        while let Some(v) = work.pop() {
            let twin = |u: &TVar| {
                let depth = u.level().depth();
                [Polarity::Pos, Polarity::Inv].into_iter().any(|pol| {
                    self.twins
                        .get(&(v.cell_addr(), pol, depth))
                        .is_some_and(|(_, _, n)| n.same_cell(u))
                })
            };
            for c in v.cell_above().iter() {
                match c {
                    Type::Bound(_) | Type::Bottom => (),
                    Type::TVar(u) if twin(u) => {
                        if !seen.contains(&u.cell_addr()) {
                            seen.push(u.cell_addr());
                            work.push(u.clone());
                        }
                    }
                    _ => return true,
                }
            }
        }
        false
    }

    /// Each predicate the fixed cell `v` carries holds of what it was
    /// fixed to.
    fn judge_cell(&mut self, env: &Env, v: &TVar) -> Result<()> {
        // a ground cell under the binding keeps the verdict it was
        // judged once
        let Some(t) = v.binding().map(|t| shallow(&t)) else { return Ok(()) };
        // an operation that reads a type to know what to make (a parse,
        // a typed read) needs one where its value is made, or where
        // something was asked of the type: nothing decided this
        let made = known(v, |k| k.made);
        if !self.deriving
            && !self.unifying
            && matches!(t, Type::Bottom)
            && (made || self.type_asked(v))
            && reads_type(v)
        {
            let role = self.call_role_of(v);
            refuse_bottom_type_directed_with_role(v, made, role.as_ref())?;
        }
        let above = v.cell_above();
        let check_single_trait = demanded(v)
            || !v
                .cell_lower()
                .iter()
                .any(|l| !matches!(l, Type::TVar(_) | Type::Scheme(_)) && !l.has_free());
        if self.hold_inner(env, &v.name, &above, &t, check_single_trait).is_err() {
            // a refusal names the type copied out of its cells
            self.hold_inner(env, &v.name, &above, &deep(&t), check_single_trait)?
        }
        Ok(())
    }

    /// Each predicate a fixed cell carries holds of what the cell was
    /// fixed to.
    fn judge(&mut self, env: &Env) -> Result<()> {
        for v in std::mem::take(&mut self.judged) {
            self.judge_cell(env, &v).map_err(|e| self.placed_at(&v, e))?
        }
        for asked in std::mem::take(&mut self.asked) {
            let Asked(t, predicates, name) = &*asked;
            self.hold(env, name, predicates, &deep(t))?
        }
        if self.deriving {
            self.compared.clear();
            self.compared_kinds.clear();
        } else {
            let number = Type::Primitive(Typ::number());
            for Comparison { a, b, ordered, made } in std::mem::take(&mut self.compared) {
                let (a, b) = (deep(&a), deep(&b));
                // numbers of two types have an order, and are never equal
                if ordered && number.contains(env, &a)? && number.contains(env, &b)? {
                    continue;
                }
                if !a.contains(env, &b)? && !b.contains(env, &a)? {
                    return Err(placed(&made, incomparable(&a, &b, ordered)));
                }
            }
            for Comparison { a, b, ordered, made } in
                std::mem::take(&mut self.compared_kinds)
            {
                let (da, db) = (deep(&a), deep(&b));
                if kinds_apart(env, &da, &db)? {
                    return Err(placed(&made, incomparable(&da, &db, ordered)));
                }
            }
        }
        Ok(())
    }

    /// Judge the comparisons whose operands are made of a definition's
    /// declared variables and nothing undecided, while its body is
    /// checked: what its signature says of them holds at every instance.
    pub(super) fn judge_declared(&mut self, env: &Env) -> Result<()> {
        let number = Type::Primitive(Typ::number());
        for c in std::mem::take(&mut self.compared) {
            let (a, b) = (deep(&c.a), deep(&c.b));
            if !(a.has_rigid() || b.has_rigid()) || a.has_free() || b.has_free() {
                self.compared.push(c);
                continue;
            }
            let numbers =
                c.ordered && self.probe(env, &a, &number) && self.probe(env, &b, &number);
            if !numbers && !self.probe(env, &a, &b) && !self.probe(env, &b, &a) {
                return Err(placed(&c.made, incomparable(&a, &b, c.ordered)));
            }
        }
        Ok(())
    }

    /// Whether `t` is a type a definition being checked makes of its
    /// declared variables: it holds them under a constructor, and nothing
    /// undecided.
    pub(super) fn of_declared(&self, t: &Type) -> bool {
        !self.sealed
            && self.attempts == 0
            && !matches!(t, Type::TVar(_) | Type::Rigid(_) | Type::Scheme(_))
            && t.has_rigid()
            && !t.has_free()
            && t.first_rigid(&|v| !v.declared_here()).is_none()
    }

    /// The predicate `b` holds of `t` ([`Self::of_declared`]) as the
    /// bounds of the variables in it say: a body asks no more of them than
    /// its signature declares.
    pub(super) fn hold_declared(&self, env: &Env, t: &Type, b: &Type) -> Result<()> {
        self.hold_declared_in(env, t, b, None)
    }

    pub(super) fn hold_declared_in(
        &self,
        env: &Env,
        t: &Type,
        b: &Type,
        only: Option<&AHashSet<RigidId>>,
    ) -> Result<()> {
        let check_var = |v: &RigidRef| -> Result<()> {
            if let Some(declared) = only
                && !declared.contains(&v.id())
            {
                return Ok(());
            }
            if !v.conjunct_implies(env, b)? {
                let name = ShortName(v.name());
                match self.sealed {
                    true => bail!(
                        "the implementation requires '{name}: {b}, which the signature \
                         does not declare"
                    ),
                    false => bail!(
                        "the body needs '{name} within {b}, which the signature does \
                         not declare: add {b} to the bound of '{name}"
                    ),
                }
            }
            Ok(())
        };
        if let Type::Bound(
            bound @ (Bound::Ordered | Bound::Discernible | Bound::Data | Bound::Concrete),
        ) = b
        {
            let mut reached = SmallVec::new();
            compared_vars(env, t, *bound, true, &mut reached);
            for v in reached.iter() {
                check_var(v)?;
            }
        } else if is_predicate(env, b)
            && let Type::Rigid(v) = &stands_for(env, t)?
        {
            check_var(v)?;
        }
        if t.has_free() {
            return Ok(());
        }
        if b.is_trait_ref(env) {
            return match b.contains(env, t)? {
                true => Ok(()),
                false => Err(Type::bound_refusal(env, b, t, &mut Vec::new())
                    .unwrap_or_else(|| {
                        anyhow!(
                            "the body needs {t} to implement {b}, which the bounds of \
                             the signature's variables do not say"
                        )
                    })),
            };
        }
        match self.sealed {
            true => match crate::typ::sub::holds_sealed(env, b, t)? {
                true => Ok(()),
                false => bail!(
                    "the body needs {t} to be {b}, which the bounds of the signature's \
                     variables do not say"
                ),
            },
            false => match crate::typ::sub::holds_sealed_defer_rigid(env, b, t)? {
                true => Ok(()),
                false => bail!(
                    "the body needs {t} to be {b}, which the bounds of the signature's \
                     variables do not say"
                ),
            },
        }
    }

    /// Each predicate among `bounds` holds of the decided type `t`, which
    /// the variable `name` stands for. Nothing is of every kind, and a
    /// variable is of the kinds its own bound says, which the relation
    /// held it to.
    pub(super) fn hold(
        &self,
        env: &Env,
        name: &ArcStr,
        bounds: &[Type],
        t: &Type,
    ) -> Result<()> {
        self.hold_inner(env, name, bounds, t, true)
    }

    fn hold_inner(
        &self,
        env: &Env,
        name: &ArcStr,
        bounds: &[Type],
        t: &Type,
        check_single_trait: bool,
    ) -> Result<()> {
        let t = match t {
            Type::Settled(s) => &s.typ,
            _ => t,
        };
        if matches!(t, Type::Bottom) {
            return Ok(());
        }
        if let Type::Rigid(r) = t {
            let needs: SmallVec<[Type; 2]> =
                bounds.iter().filter(|p| is_predicate(env, p)).cloned().collect();
            if needs.is_empty() {
                return Ok(());
            }
            if let Some(lacks) = r.undeclared_needs(env, &needs)? {
                bail!("{lacks}");
            }
            if !r.declared_here() {
                for p in needs.iter() {
                    if !r.conjunct_implies(env, p)? {
                        let rname = ShortName(r.name());
                        match self.sealed {
                            true => bail!(
                                "the implementation requires '{rname}: {p}, which the \
                                 signature does not declare"
                            ),
                            false => bail!(
                                "the body needs '{rname} within {p}, which the \
                                 signature does not declare: add {p} to the bound of \
                                 '{rname}"
                            ),
                        }
                    }
                }
            }
            if bounds.contains(&Type::Bound(Bound::Data))
                && bounds.contains(&Type::Bound(Bound::TomlData))
                && let Some(why) = t.toml_write_refusal(env)
            {
                let named = match name.starts_with('_') {
                    true => format_compact!("TomlData"),
                    false => format_compact!("'{name}: TomlData"),
                };
                bail!("{named} refuses {t}: {why}")
            }
            return Ok(());
        }
        if matches!(t, Type::TVar(_) | Type::Scheme(_)) {
            return Ok(());
        }
        let named = |what: &Type| match name.starts_with('_') {
            true => format_compact!("{what}"),
            false => format_compact!("'{name}: {what}"),
        };
        let union = match t {
            Type::Set(_) => true,
            Type::Primitive(p) => p.len() > 1,
            _ => false,
        };
        for p in bounds.iter() {
            match p {
                Type::Ref(_) if p.is_trait_ref(env) && (union || check_single_trait) => {
                    if union
                        && let Some(e) = Type::bound_refusal(env, p, t, &mut Vec::new())
                    {
                        return Err(e);
                    }
                    if !p.contains(env, t)? {
                        return Err(Type::bound_refusal(env, p, t, &mut Vec::new())
                            .unwrap_or_else(|| anyhow!("{t} does not implement {p}")));
                    }
                }
                Type::Bound(Bound::Ordered | Bound::Discernible) => {
                    let ordered = matches!(p, Type::Bound(Bound::Ordered));
                    if let Some(why) = t.indiscernible(env, Open::Benign, ordered) {
                        return Err(t.not_discernible(p, name, &why));
                    }
                }
                Type::Bound(Bound::Data) if !p.contains(env, t)? => {
                    return Err(t
                        .not_data(env, &[], [t, t])
                        .unwrap_or_else(|| t.no_data()));
                }
                Type::Bound(b @ (Bound::JsonData | Bound::TomlData)) => {
                    let format = match b {
                        Bound::JsonData => "JSON",
                        _ => "TOML",
                    };
                    if let Some(why) = t.text_refusal(env) {
                        let (what, why) = why.told(format, t);
                        bail!("{} refuses {what}: {why}", named(p))
                    }
                    let written = bounds.contains(&Type::Bound(Bound::Data));
                    if *b == Bound::TomlData
                        && written
                        && let Some(why) = t.toml_write_refusal(env)
                    {
                        bail!("{} refuses {t}: {why}", named(p))
                    }
                }
                Type::Bound(Bound::Concrete) => {
                    if let Some(why) = t.map_key_failure(env, Open::Benign) {
                        return Err(why.as_map_key());
                    }
                    if !t.data_holds(env) {
                        return Err(t
                            .not_data(env, &[], [t, t])
                            .unwrap_or_else(|| t.no_data()));
                    }
                    if !t.concrete_holds(env) {
                        bail!(
                            "the type {t} must be fully known here, an operation reads it \
                             to know what to make, and nothing decides a part of it: \
                             annotate it"
                        )
                    }
                }
                Type::Bound(Bound::Function) if !p.contains(env, t)? => {
                    let why = match t {
                        Type::Fn(ft) if ft.vargs.is_some() => {
                            "it has a variadic argument"
                        }
                        Type::Fn(_) => "it has a defaulted label",
                        _ => bail!("{t} must be {p} here: it is no function"),
                    };
                    bail!(
                        "{t} must be {p} here: {why}, and a function passed here is \
                         called with every argument and no other; wrap it in a lambda \
                         that calls it"
                    )
                }
                Type::Bound(_) if !p.contains(env, t)? => bail!("{t} must be {p} here"),
                _ => (),
            }
        }
        Ok(())
    }

    /// Enforce every predicate on `v` (and walked `predicates`) against the
    /// rigid declared variable `w` that `v` resolved to.
    fn check_rigid_demand(
        &mut self,
        env: &Env,
        v: &TVar,
        w: &RigidRef,
        predicates: &[Type],
    ) -> Result<()> {
        let mut needs: SmallVec<[Type; 2]> =
            v.cell_above().into_iter().filter(|c| is_predicate(env, c)).collect();
        for p in predicates.iter().filter(|c| is_predicate(env, c)) {
            if !needs.iter().any(|n| strictly_identical(n, p)) {
                needs.push(p.clone());
            }
        }
        if needs.is_empty() {
            return Ok(());
        }
        match w.undeclared_needs(env, &needs)? {
            Some(lacks) => bail!("{lacks}"),
            None if w.declared_here() => Ok(()),
            None => {
                for p in needs.iter() {
                    self.constrain(env, &Type::Rigid(w.clone()), p)?;
                }
                Ok(())
            }
        }
    }

    fn fixed(
        &mut self,
        env: &Env,
        v: &TVar,
        open_below: &mut SmallVec<[TVar; 2]>,
    ) -> Result<Option<Type>> {
        let mut flows: SmallVec<[Type; 4]> = SmallVec::new();
        let mut around: Option<TVar> = None;
        let fix_made = !decided(v) && !(copied_formal(v) || singleton(v));
        let fed = feeders(v).into_iter().filter(|u| !quantified(u)).map(Type::TVar);
        for l in v.cell_lower().into_iter().chain(fed) {
            match self.settled(env, &l, fix_made)? {
                Some(Type::Bottom) => (),
                Some(t) => flows.push(t),
                None => {
                    if let Type::TVar(u) = &shallow(&l)
                        && !u.same_cell(v)
                        && self.fixing.contains(&u.cell_addr())
                    {
                        let mut seen = SmallVec::from_iter([v.cell_addr()]);
                        for t in flowing(u, &mut seen) {
                            match self.settled(env, &t, false)? {
                                None | Some(Type::Bottom) => (),
                                Some(t) => flows.push(t),
                            }
                        }
                        self.cycles.push((u.clone(), v.clone()));
                        around.get_or_insert_with(|| u.clone());
                    } else if let Some(u) = open(&shallow(&l)) {
                        open_below.push(u.clone())
                    }
                }
            }
        }
        let single = singleton(v);
        let t = match &flows[..] {
            [] if !reads_type(v) => Type::Bottom,
            [] => {
                let says = |env: &Env, u: &Type| {
                    !matches!(
                        u,
                        Type::TVar(_) | Type::Rigid(_) | Type::Scheme(_) | Type::Bound(_)
                    ) && !u.is_trait_ref(env)
                };
                let mut demands: SmallVec<[Type; 4]> = SmallVec::new();
                let mut variables: SmallVec<[Type; 2]> = SmallVec::new();
                let mut predicates: SmallVec<[Type; 4]> = SmallVec::new();
                let mut seen_above: LPooled<AHashSet<usize>> = LPooled::take();
                seen_above.insert(v.cell_addr());
                let mut above_work: SmallVec<[Type; 4]> =
                    v.cell_above().into_iter().collect();
                let mut idx = 0;
                while idx < above_work.len() {
                    let u = above_work[idx].clone();
                    idx += 1;
                    if let Type::TVar(c) = &u
                        && !c.is_bound()
                        && !quantified(c)
                        && (!(decided(c) && (copied_formal(c) || singleton(c)))
                            || (self.fixing.contains(&c.cell_addr()) && !singleton(c)))
                    {
                        if seen_above.insert(c.cell_addr()) {
                            above_work.extend(c.cell_above());
                        }
                        continue;
                    }
                    let held = matches!(&u, Type::TVar(_));
                    if held {
                        for w in open_cells(&u) {
                            self.fix(env, &w)?
                        }
                    } else {
                        for w in open_cells(&u) {
                            if decided(&w) || reads_type(&w) {
                                self.fix(env, &w)?
                            }
                        }
                    }
                    let u = shallow(&u);
                    let u = match &u {
                        Type::TVar(w) if self.fixed_again_after(w, v) => Type::Bottom,
                        _ => u,
                    };
                    match &u {
                        Type::Rigid(w) => {
                            if !variables
                                .iter()
                                .any(|x| matches!(x, Type::Rigid(r) if r.same_rigid(w)))
                            {
                                variables.push(Type::Rigid(w.clone()));
                            }
                        }
                        Type::Scheme(w) => {
                            if !variables
                                .iter()
                                .any(|x| matches!(x, Type::Scheme(s) if s.same_scheme(w)))
                            {
                                variables.push(Type::Scheme(w.clone()));
                            }
                        }
                        Type::TVar(w) if quantified(w) => {
                            if !variables
                                .iter()
                                .any(|x| matches!(x, Type::TVar(x) if x.same_cell(w)))
                            {
                                variables.push(Type::TVar(w.clone()));
                            }
                        }
                        _ => (),
                    }
                    if is_predicate(env, &u) {
                        if !predicates.iter().any(|p| strictly_identical(p, &u)) {
                            predicates.push(u);
                        }
                    } else if says(env, &u) && !(held && matches!(u, Type::Bottom)) {
                        demands.push(u)
                    }
                }
                self.write(v, Kept::Demanded);
                let mut q_vars: LPooled<Vec<TVar>> = LPooled::take();
                if demands.len() > 1 {
                    let mut seen_q: LPooled<AHashSet<usize>> = LPooled::take();
                    for d in demands.iter() {
                        let mut cells = SmallVec::new();
                        cells_of(d, false, &mut cells);
                        for c in cells {
                            if quantified(&c) && seen_q.insert(c.cell_addr()) {
                                q_vars.push(c);
                            }
                        }
                    }
                }
                let q_group = (!q_vars.is_empty()).then(|| {
                    let built =
                        RigidGroup::from_tvars(&q_vars, Some(v.level()), false, 0);
                    let mut graphs: LPooled<crate::typ::SchemeRemapMap> = LPooled::take();
                    let mut memo: LPooled<AHashMap<crate::typ::NodeKey, Option<Type>>> =
                        LPooled::take();
                    let mut visiting: SmallVec<[usize; 8]> = SmallVec::new();
                    for d in &mut demands {
                        if let Some(r) = d.replace_cells_memo(
                            &built.map,
                            &mut graphs,
                            &mut memo,
                            &mut visiting,
                        ) {
                            *d = r;
                        }
                    }
                    (built.id, built.vars)
                });
                for d in &mut demands {
                    *d = within_no_error(
                        env,
                        std::mem::replace(d, Type::Bottom),
                        &predicates,
                    )?;
                }
                let mark_meet = self.mark();
                let mut t = self.meet(env, &demands)?;
                if let Some((gid, vars)) = q_group {
                    t = t.unskolemize_cloned(gid, &vars);
                    let mut roots: SmallVec<[&Type; 8]> = SmallVec::from_iter([&t]);
                    roots.extend(demands.iter());
                    self.unskolemize_since(mark_meet, gid, &vars, &roots);
                }
                let t = within_no_error(env, t, &predicates)?;
                let unasked = made_by_type(v) && !self.asked_of_above(env, v);
                let t = match unasked {
                    true => Type::Bottom,
                    false => t,
                };
                let as_declared = match &variables[..] {
                    [Type::Rigid(w)] if !matches!(t, Type::Bottom) => {
                        let mut holds = false;
                        for c in w.bounds().iter() {
                            holds = holds || c.implies(env, &t)?
                        }
                        holds
                    }
                    [Type::Scheme(w)] if !matches!(t, Type::Bottom) => {
                        w.conjunct_implies(env, &t)?
                    }
                    _ => false,
                };
                let t = match takes(&t, v) {
                    true => Type::Bottom,
                    false
                        if !unasked
                            && variables.len() == 1
                            && (matches!(t, Type::Bottom) || as_declared) =>
                    {
                        variables.swap_remove(0)
                    }
                    false => {
                        if !matches!(t, Type::Bottom) {
                            for w in &variables {
                                match w {
                                    Type::Rigid(_) | Type::Scheme(_) => {
                                        self.constrain(env, &t, w)?
                                    }
                                    Type::TVar(q) => {
                                        let m = self.mark();
                                        let mut built = RigidGroup::from_tvars(
                                            std::slice::from_ref(q),
                                            Some(v.level()),
                                            false,
                                            0,
                                        );
                                        let r = built.rigids.pop().unwrap();
                                        let res =
                                            self.constrain(env, &t, &Type::Rigid(r));
                                        self.unskolemize_since(
                                            m,
                                            built.id,
                                            &built.vars,
                                            &[&t],
                                        );
                                        res?;
                                    }
                                    _ => (),
                                }
                            }
                        }
                        t
                    }
                };
                if let Type::Rigid(w) = &shallow(&t) {
                    self.check_rigid_demand(env, v, w, &predicates)?;
                }
                let t = if made_by_type(v)
                    && !matches!(t, Type::Bottom)
                    && !matches!(&t, Type::Rigid(_) | Type::Scheme(_))
                    && !one_type(env, &t)?
                    && self.singleton_above(v)
                {
                    Type::Bottom
                } else {
                    t
                };
                let mut newly: SmallVec<[Type; 2]> = SmallVec::new();
                for u in open_below.iter() {
                    if u.is_bound()
                        && let Some(s) =
                            self.settled(env, &Type::TVar(u.clone()), false)?
                        && !matches!(s, Type::Bottom)
                    {
                        newly.push(s);
                    }
                }
                match &newly[..] {
                    [] => t,
                    [one] => one.clone(),
                    many => join_flows(env, many)?,
                }
            }
            [one] => one.clone(),
            many => join_flows(env, many)?,
        };
        if matches!(t, Type::Bottom)
            && let Some(u) = around
        {
            self.follow(u, v);
            return Ok(None);
        }
        if single && !matches!(t, Type::Bottom) && !one_type(env, &t)? {
            match &t {
                Type::Rigid(_) => {
                    self.constrain(env, &t, &Type::Bound(Bound::Singleton))?
                }
                Type::Scheme(sr) => {
                    if !sr.conjunct_implies(env, &Type::Bound(Bound::Singleton))? {
                        not_one(env, &t)?
                    }
                }
                Type::TVar(r) if quantified(r) => {
                    let mut ok = false;
                    for own in r.cell_above().iter() {
                        if own.implies(env, &Type::Bound(Bound::Singleton))? {
                            ok = true;
                            break;
                        }
                    }
                    if !ok {
                        not_one(env, &t)?
                    }
                }
                _ => not_one(env, &t)?,
            }
        }
        Ok(Some(t))
    }

    /// Whether `u` is a `reads_type` cell or transitively fed by one through
    /// open, unfixed lower-bound relays at `min` or deeper.
    fn reaches_reads_type(&self, u: &TVar, min: u32) -> bool {
        let mut seen: SmallVec<[usize; 8]> = SmallVec::new();
        let mut work: SmallVec<[TVar; 8]> = SmallVec::from_iter([u.clone()]);
        while let Some(w) = work.pop() {
            if !w.is_open()
                || quantified(&w)
                || !fixes(&w, min)
                || self.fixing.contains(&w.cell_addr())
                || seen.contains(&w.cell_addr())
            {
                continue;
            }
            seen.push(w.cell_addr());
            if reads_type(&w) {
                return true;
            }
            for l in w.cell_lower().iter() {
                if let Some(prev) = open(&shallow(l)) {
                    work.push(prev.clone());
                }
            }
            for f in feeders(&w) {
                if !quantified(&f) {
                    work.push(f);
                }
            }
        }
        false
    }

    /// What a lower bound `l` says once the cells in it are fixed: nothing
    /// for a cell nothing flows into that is not fixed yet (it is fixed
    /// from above, later); one fixed by what is asked of it holds that.
    fn settled(&mut self, env: &Env, l: &Type, fix_made: bool) -> Result<Option<Type>> {
        if let Type::TVar(u) = l
            && demanded(u)
            && !u.is_bound()
            && !quantified(u)
        {
            return Ok(None);
        }
        let l = shallow(l);
        Ok(match open(&l) {
            Some(u) if quantified(u) => Some(l),
            Some(u)
                if !decided(u)
                    && !(fix_made && self.reaches_reads_type(u, self.fixing_min)) =>
            {
                None
            }
            Some(u) => {
                self.fix(env, u)?;
                u.binding().map(|b| match b {
                    Type::Settled(ref s) => s.typ.clone(),
                    other => other,
                })
            }
            None => {
                for u in open_cells(&l) {
                    if self.fixing.contains(&u.cell_addr()) {
                        bail!("infinite type: a variable holds itself in {l}")
                    }
                    if decided(&u) {
                        self.fix(env, &u)?
                    }
                }
                Some(l)
            }
        })
    }

    /// Whether a type is asked of the cell `v`, read up through the cells
    /// it flows into and never from what else flows into those.
    fn asked_of_above(&self, env: &Env, v: &TVar) -> bool {
        let mut seen: SmallVec<[usize; 8]> = SmallVec::from_iter([v.cell_addr()]);
        let mut work: SmallVec<[TVar; 8]> = SmallVec::from_iter([v.clone()]);
        while let Some(w) = work.pop() {
            for u in w.cell_above() {
                // a cell is read by what is demanded of it, whatever has
                // decided it since
                match &u {
                    // each instance gives a definition's variable its type
                    Type::Rigid(_) | Type::Scheme(_) => return true,
                    Type::TVar(c) if quantified(c) => return true,
                    Type::TVar(c) => {
                        if !seen.contains(&c.cell_addr()) {
                            seen.push(c.cell_addr());
                            work.push(c.clone())
                        }
                    }
                    Type::Bound(_) => (),
                    u if u.is_trait_ref(env) => (),
                    _ => return true,
                }
            }
        }
        false
    }

    /// Whether `v` or any cell it flows into requires a single type (`Singleton`).
    fn singleton_above(&self, v: &TVar) -> bool {
        let mut seen: SmallVec<[usize; 8]> = SmallVec::from_iter([v.cell_addr()]);
        let mut work: SmallVec<[TVar; 8]> = SmallVec::from_iter([v.clone()]);
        while let Some(w) = work.pop() {
            if singleton(&w) {
                return true;
            }
            for u in w.cell_above().iter() {
                if let Type::TVar(c) = u
                    && !seen.contains(&c.cell_addr())
                {
                    seen.push(c.cell_addr());
                    work.push(c.clone());
                }
            }
        }
        // A cell at a deeper level (e.g. a quantified arithmetic cell copied
        // into this instance) keeps `v` in its `lower` / `from` rather than
        // itself in `v.above`.
        let mut expanded = true;
        while expanded {
            expanded = false;
            for c in self.cells.iter() {
                let addr = c.cell_addr();
                if seen.contains(&addr) {
                    continue;
                }
                let holds = c.cell_lower().iter().any(|l| match &shallow(l) {
                    Type::TVar(u) => seen.contains(&u.cell_addr()),
                    _ => false,
                }) || known(c, |k| {
                    k.from.iter().any(|u| seen.contains(&u.cell_addr()))
                });
                if holds {
                    if singleton(c) {
                        return true;
                    }
                    seen.push(addr);
                    expanded = true;
                }
            }
        }
        false
    }
}
