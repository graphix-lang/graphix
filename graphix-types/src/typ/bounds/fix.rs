use super::uses::{chain_payload, shaped, strippable, undecided_member};
use super::{
    Added, Asked, CallRole, Cells, Chained, Comparison, Kept, Left, Made, Order, Pending,
    Polarity, Solving, Use, cells_of, copied, copied_formal, debug, decided, deep,
    demanded, feeders, fixes, flowing, is_predicate, known, made_at, made_by_type, open,
    open_cells, placed, quantified, reads_type,
    relate::{flatten_members, join, join_flows, one_node, stands_for, within_no_error},
    shallow, singleton, standing_head, takes, traced_cells, use_outs, uses, with,
};
use crate::{
    AddrSet, Gc, GcSlice,
    env::Env,
    expr::Told,
    stack::ensure_sufficient,
    typ::{
        Bound, CoreTrait, Open, TVar, Type, TypeDefId, node_addr,
        setops::{strictly_identical, union_identical},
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

/// Visit each pending use other than `key` whose output cells in `outs` can
/// feed a cell of `ins` along lower-bound, feeder, or `from` edges.
fn for_each_feeder(
    outs: &AHashMap<usize, SmallVec<[(Pending, usize); 1]>>,
    key: (Pending, usize),
    ins: &[TVar],
    mut f: impl FnMut((Pending, usize)) -> ControlFlow<()>,
) -> ControlFlow<()> {
    if outs.is_empty() {
        return ControlFlow::Continue(());
    }
    let mut seen: LPooled<AHashSet<usize>> = LPooled::take();
    let mut work: SmallVec<[TVar; 8]> = ins.iter().cloned().collect();
    while let Some(v) = work.pop() {
        if !v.is_open() || !seen.insert(v.cell_addr()) {
            continue;
        }
        if let Some(ks) = outs.get(&v.cell_addr()) {
            for &k in ks.iter() {
                if k != key {
                    f(k)?;
                }
            }
        }
        let mut below: SmallVec<[TVar; 4]> = SmallVec::new();
        v.cell_lower().iter().for_each(|l| cells_of(l, false, &mut below));
        work.extend(below);
        work.extend(feeders(&v));
        work.extend(known(&v, |k| k.from.clone()))
    }
    ControlFlow::Continue(())
}

/// Whether a value of a cell of `ins` may come from a cell a pending use
/// other than `key` gives its value: `outs` holds those cells, each with
/// the uses that give it one.
fn fed_by(
    outs: &AHashMap<usize, SmallVec<[(Pending, usize); 1]>>,
    key: (Pending, usize),
    ins: &[TVar],
) -> bool {
    for_each_feeder(outs, key, ins, |_| ControlFlow::Break(())).is_break()
}

pub(super) struct FreeCandidate {
    pub(super) kind: u8,
    pub(super) pending: Pending,
    pub(super) idx: usize,
    pub(super) pos: (i32, i32),
    pub(super) ins: SmallVec<[TVar; 4]>,
}

/// Pick the earliest ready pending use among the source SCCs of the `fed_by`
/// graph over `candidates`, so breaking a cycle never runs a downstream
/// consumer ahead of an upstream producer.
pub(super) fn pick_free_source_scc(
    outs: &AHashMap<usize, SmallVec<[(Pending, usize); 1]>>,
    candidates: &[FreeCandidate],
) -> Option<(u8, usize)> {
    let n = candidates.len();
    if n == 0 {
        return None;
    }
    if n == 1 {
        return Some((candidates[0].kind, candidates[0].idx));
    }
    let mut key_to_idx: LPooled<AHashMap<(Pending, usize), usize>> = LPooled::take();
    for (i, c) in candidates.iter().enumerate() {
        key_to_idx.insert((c.pending, c.idx), i);
    }
    let mut pred: LPooled<Vec<SmallVec<[usize; 4]>>> = LPooled::take();
    let mut succ: LPooled<Vec<SmallVec<[usize; 4]>>> = LPooled::take();
    pred.resize_with(n, SmallVec::new);
    succ.resize_with(n, SmallVec::new);
    for (u, c) in candidates.iter().enumerate() {
        let _ = for_each_feeder(outs, (c.pending, c.idx), &c.ins, |k| {
            if let Some(&v) = key_to_idx.get(&k)
                && v != u
                && !pred[u].contains(&v)
            {
                pred[u].push(v);
                succ[v].push(u);
            }
            ControlFlow::Continue(())
        });
    }
    let reachable = |start: usize, adj: &[SmallVec<[usize; 4]>]| -> LPooled<Vec<bool>> {
        let mut seen: LPooled<Vec<bool>> = LPooled::take();
        seen.resize(n, false);
        let mut stack: SmallVec<[usize; 8]> = SmallVec::new();
        seen[start] = true;
        stack.push(start);
        while let Some(x) = stack.pop() {
            for &y in &adj[x] {
                if !seen[y] {
                    seen[y] = true;
                    stack.push(y);
                }
            }
        }
        seen
    };
    let mut best: Option<((i32, i32), u8, usize)> = None;
    for (u, c) in candidates.iter().enumerate() {
        let in_source_scc = if pred[u].is_empty() {
            true
        } else {
            let anc = reachable(u, &pred);
            let desc = reachable(u, &succ);
            (0..n).all(|v| !anc[v] || desc[v])
        };
        if in_source_scc && best.is_none_or(|(bp, bk, _)| (c.pos, c.kind) < (bp, bk)) {
            best = Some((c.pos, c.kind, c.idx));
        }
    }
    best.map(|(_, k, idx)| (k, idx))
}

/// The declared variables of `t` that a predicate (`Ordered`, `Discernible`,
/// `Data`, or `Concrete`) reaches, unfolding abstract types that compare by
/// their representation (or whose parameters carry data).
pub(super) fn compared_vars(
    env: &Env,
    t: &Type,
    bound: Bound,
    follow_lowers: bool,
    out: &mut SmallVec<[TVar; 4]>,
) {
    fn go(
        env: &Env,
        t: &Type,
        bound: Bound,
        follow_lowers: bool,
        out: &mut SmallVec<[TVar; 4]>,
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
                Type::TVar(v) if v.is_rigid() => {
                    if !out.iter().any(|u| u.same_cell(v)) {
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
                Type::TVar(_) | Type::Fn(_) | Type::ByRef(..) => (),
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
pub(crate) fn refuse_bottom_type_directed(v: &TVar, made: bool) -> Result<()> {
    refuse_bottom_type_directed_with_role(v, made, None)
}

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

/// Partition every cell reachable backward (through `feeders` and bare open
/// `cell_lower`) from `roots` into `(made, unmade)`: those that reach a
/// `reads_type` cell vs those that do not, in one O(V + E) pass.
fn made_set(roots: &[TVar]) -> (LPooled<AHashSet<usize>>, LPooled<AHashSet<usize>>) {
    let mut g = CellGraph::new();
    for v in roots {
        g.add(v);
    }
    let mut rev: LPooled<Vec<SmallVec<[usize; 2]>>> = LPooled::take();
    let mut seeds: LPooled<Vec<usize>> = LPooled::take();
    while let Some(i) = g.work.pop() {
        let u = g.nodes[i].clone();
        if reads_type(&u) {
            seeds.push(i);
        }
        let mut preds = feeders(&u);
        for l in u.cell_lower() {
            if let Some(w) = open(&shallow(&l)) {
                preds.push(w.clone());
            }
        }
        for p in preds {
            let pi = g.add(&p);
            if rev.len() <= pi {
                rev.resize_with(pi + 1, SmallVec::new);
            }
            rev[pi].push(i);
        }
    }
    let n = g.nodes.len();
    rev.resize_with(n, SmallVec::new);
    let mut is_made: LPooled<Vec<bool>> = LPooled::take();
    is_made.resize(n, false);
    while let Some(i) = seeds.pop() {
        if is_made[i] {
            continue;
        }
        is_made[i] = true;
        for &succ in rev[i].iter() {
            if !is_made[succ] {
                seeds.push(succ);
            }
        }
    }
    let mut made: LPooled<AHashSet<usize>> = LPooled::take();
    let mut unmade: LPooled<AHashSet<usize>> = LPooled::take();
    for (i, v) in g.nodes.iter().enumerate() {
        if is_made[i] {
            made.insert(v.cell_addr());
        } else {
            unmade.insert(v.cell_addr());
        }
    }
    (made, unmade)
}

/// Whether `t` is one type: a single primitive, or one constructor (an
/// array, a tuple, a function); a union or an open cell is not.
pub(super) fn one_type(env: &Env, t: &Type) -> Result<bool> {
    Ok(match &stands_for(env, t)? {
        Type::Primitive(p) => p.exactly_one().is_some() || p.is_empty(),
        Type::Set(_) | Type::TVar(_) | Type::Any => false,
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
        .filter(|v| crate::typ::contains::cell_admits(v, env, a).unwrap_or(false))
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

/// Cell addresses in `flowing` that an undecided cell in `empty` reaches from
/// below, either directly or through another cell in `flowing` that
/// [`Solving::settled`] would fix with it.
fn reaching_undecided(flowing: &[TVar], empty: &[TVar]) -> LPooled<AHashSet<usize>> {
    let mut reaches: LPooled<AHashSet<usize>> = LPooled::take();
    if empty.is_empty() || flowing.is_empty() {
        return reaches;
    }
    let flowing_addrs: LPooled<AHashSet<usize>> =
        flowing.iter().map(|v| v.cell_addr()).collect();
    let mut rev: LPooled<AHashMap<usize, SmallVec<[usize; 2]>>> = LPooled::take();
    for w in flowing {
        let wa = w.cell_addr();
        for l in w.cell_lower().iter() {
            let l = shallow(l);
            if let Some(u) = open(&l) {
                rev.entry(u.cell_addr()).or_default().push(wa);
            } else {
                for u in open_cells(&l) {
                    let ua = u.cell_addr();
                    if flowing_addrs.contains(&ua) {
                        rev.entry(ua).or_default().push(wa);
                    }
                }
            }
        }
        for u in feeders(w) {
            if u.is_open() {
                rev.entry(u.cell_addr()).or_default().push(wa);
            }
        }
    }
    let mut work: LPooled<Vec<usize>> = LPooled::take();
    work.extend(empty.iter().map(|v| v.cell_addr()));
    while let Some(u) = work.pop() {
        if let Some(nexts) = rev.get(&u) {
            for &w in nexts {
                if reaches.insert(w) {
                    work.push(w);
                }
            }
        }
    }
    reaches
}

fn made_pos(made: &Option<Made>) -> (i32, i32) {
    made.as_ref().map_or((i32::MAX, i32::MAX), Made::pos)
}

/// Topologically order `cells` along lower-bound and feeder edges so a
/// type-directed producer fixes before any cell it flows into.
fn topo_order_made(cells: Vec<TVar>) -> Vec<TVar> {
    if cells.len() <= 1 {
        return cells;
    }
    let idx: LPooled<AHashMap<usize, usize>> =
        cells.iter().enumerate().map(|(i, v)| (v.cell_addr(), i)).collect();
    let n = cells.len();
    let mut visited: LPooled<Vec<u8>> = LPooled::take();
    visited.resize(n, 0);
    let mut ordered = Vec::with_capacity(n);
    let mut roots: SmallVec<[usize; 8]> = SmallVec::with_capacity(n);
    for (i, v) in cells.iter().enumerate() {
        if reads_type(v) {
            roots.push(i);
        }
    }
    for (i, v) in cells.iter().enumerate() {
        if !reads_type(v) {
            roots.push(i);
        }
    }
    let mut stack: SmallVec<[(usize, bool); 8]> = SmallVec::new();
    for start in roots {
        if visited[start] != 0 {
            continue;
        }
        stack.push((start, false));
        while let Some((i, done)) = stack.pop() {
            if done {
                if visited[i] == 1 {
                    visited[i] = 2;
                    ordered.push(cells[i].clone());
                }
                continue;
            }
            if visited[i] != 0 {
                continue;
            }
            visited[i] = 1;
            stack.push((i, true));
            let v = &cells[i];
            for f in feeders(v) {
                if let Some(&pi) = idx.get(&f.cell_addr())
                    && visited[pi] == 0
                {
                    stack.push((pi, false));
                }
            }
            for l in v.cell_lower() {
                if let Some(u) = open(&shallow(&l))
                    && let Some(&pi) = idx.get(&u.cell_addr())
                    && visited[pi] == 0
                {
                    stack.push((pi, false));
                }
            }
        }
    }
    ordered
}

/// Whether expanding `t` through bound cells and `Type::Ref` bodies reaches
/// any recursive typedef cycle.
fn has_recursive_ref(env: &Env, t: &Type) -> bool {
    fn go(
        env: &Env,
        t: &Type,
        visiting: &mut SmallVec<[TypeDefId; 8]>,
        clean_defs: &mut AHashSet<TypeDefId>,
        seen_nodes: &mut AddrSet,
    ) -> bool {
        ensure_sufficient(|| match t {
            Type::TVar(tv) => match tv.binding() {
                Some(b) => go(env, &b, visiting, clean_defs, seen_nodes),
                None => false,
            },
            Type::Ref(tr) => {
                if tr.params.iter().any(|p| go(env, p, visiting, clean_defs, seen_nodes))
                {
                    return true;
                }
                let Some(d) = tr.resolve_peek(env) else { return false };
                let id = d.def_key();
                if visiting.contains(&id) {
                    return true;
                }
                if clean_defs.contains(&id) {
                    return false;
                }
                visiting.push(id);
                let rec = go(env, d.typ(), visiting, clean_defs, seen_nodes);
                visiting.pop();
                if !rec {
                    clean_defs.insert(id);
                }
                rec
            }
            t => {
                if let Some(n) = node_addr(t)
                    && !seen_nodes.insert(n)
                {
                    return false;
                }
                let mut found = false;
                t.for_each_child(&mut |c| {
                    if !found {
                        found = go(env, c, visiting, clean_defs, seen_nodes);
                    }
                });
                found
            }
        })
    }
    go(env, t, &mut SmallVec::new(), &mut LPooled::take(), &mut LPooled::take())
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
            if !v.earlier_task()
                && let Some(Type::Set(ref ms)) = v.binding()
            {
                let n = join_flows(env, ms)?;
                if !matches!(&n, Type::Set(ns) if ns.len() == ms.len()) {
                    v.with_cell(|c| c.write().set_binding(Some(n)));
                }
            }
        }
        self.judge(env)?;
        self.dead_arms(env)
    }

    /// Fix the cells met since `mark` that are at `min` or deeper and that
    /// no scheme variable reaches; with `last`, every cell left. A cell
    /// a pending use will still give a value waits for it: the uses are
    /// paid and the cells fixed in rounds, until a round fixes none.
    pub(super) fn fix_scope(
        &mut self,
        env: &Env,
        min: u32,
        last: bool,
        mark: usize,
    ) -> Result<()> {
        self.drain_outer_replay(env)?;
        let prev_min = std::mem::replace(&mut self.fixing_min, min);
        let res = (|| {
            loop {
                loop {
                    let p = self.fix_pending(env, min, mark, Order::Reach)?;
                    let c = self.fix_cells(env, min, last, mark, false)?;
                    if !p && !c {
                        break;
                    }
                }
                if !last {
                    break;
                }
                if self.fix_pending(env, min, mark, Order::Flow)?
                    || self.fix_pending(env, min, mark, Order::Free)?
                    || self.place_multi_held(env)?
                    || self.fix_cells(env, min, last, mark, true)?
                {
                    continue;
                }
                break;
            }
            Ok(())
        })();
        self.fixing_min = prev_min;
        res
    }

    fn has_pending(&self) -> bool {
        !(self.held.is_empty() && self.strips.is_empty() && self.chains.is_empty())
            || self.selects.iter().any(|x| !x.waiting.is_empty())
    }

    fn held_pos(&self, a: &Type) -> (i32, i32) {
        let mut best = (i32::MAX, i32::MAX);
        for v in open_cells(a) {
            if let Some(i) = self.cells.iter().position(|c| c.same_cell(&v)) {
                let p = made_pos(&self.made_at[i]);
                if p < best {
                    best = p;
                }
            }
        }
        best
    }

    /// Pay pending uses that are ready at `order`. Under `Order::Reach`, drains
    /// until no more reach-free uses can run; under `Order::Flow` and
    /// `Order::Free`, makes one step so [`Self::fix_scope`] returns immediately
    /// to strict `Order::Reach` + non-forced cell fixing.
    fn fix_pending(
        &mut self,
        env: &Env,
        min: u32,
        mark: usize,
        order: Order,
    ) -> Result<bool> {
        let mut any = false;
        let mut progress = true;
        while progress && self.has_pending() {
            progress = false;
            let held = {
                let own = self.cells[mark..].iter().filter(|v| fixes(v, min)).cloned();
                let pending = self.held.iter().flat_map(|(a, b, _)| [a, b]);
                let pending =
                    pending.chain(self.selects.iter().flat_map(|s| s.waiting.iter()));
                let pending =
                    pending.chain(self.strips.iter().map(|(operand, ..)| operand));
                let mut pending: SmallVec<[TVar; 4]> =
                    pending.flat_map(open_cells).collect();
                self.chains.iter().for_each(|(c, _)| pending.extend(c.ins(env)));
                self.held_back(own.chain(pending), min)
            };
            // Each pending use's kind, index, and the cells it gives a value.
            let mut results: Vec<((Pending, usize), SmallVec<[TVar; 4]>)> = vec![];
            for (i, (_, b, _)) in self.held.iter().enumerate() {
                results.push(((Pending::Held, i), open_cells(b)))
            }
            // a select nothing has reached yet produces its names too
            // while an open scrutinee or residue can still route to it
            for id in 0..self.selects.len() {
                if self.select_pending(id) {
                    results.push(((Pending::Select, id), self.select_cells(id)))
                }
            }
            for (i, (_, out, raised, _)) in self.strips.iter().enumerate() {
                let mut outs = open_cells(out);
                raised.iter().for_each(|p| outs.extend(open_cells(p)));
                results.push(((Pending::Strip, i), outs))
            }
            for (i, (c, _)) in self.chains.iter().enumerate() {
                results.push(((Pending::Chain, i), c.outs(self)))
            }
            // everything each one's result reaches
            let mut produced: Vec<((Pending, usize), Cells)> = vec![];
            if order == Order::Reach {
                for (key, outs) in results.iter() {
                    let mut all = Cells::new();
                    outs.iter()
                        .for_each(|v| self.reach(&Type::TVar(v.clone()), &mut all));
                    produced.push((*key, all))
                }
            }
            let mut outs: LPooled<AHashMap<usize, SmallVec<[(Pending, usize); 1]>>> =
                LPooled::take();
            for (key, cells) in results.iter() {
                for v in cells.iter() {
                    outs.entry(v.cell_addr()).or_default().push(*key)
                }
            }
            let apart = |key: (Pending, usize), cells: &[TVar]| {
                !produced.iter().any(|(k, c)| *k != key && cells.iter().any(|v| c.has(v)))
            };
            let unfed = |key: (Pending, usize), ins: &[TVar]| {
                order == Order::Free || !fed_by(&outs, key, ins)
            };
            let free =
                |key: (Pending, usize), ins: &[TVar]| apart(key, ins) && unfed(key, ins);
            let free_pick: Option<(u8, usize)> = if order == Order::Free {
                let mut candidates: SmallVec<[FreeCandidate; 8]> = SmallVec::new();
                for (i, (a, b, scheme)) in self.held.iter().enumerate() {
                    if *scheme {
                        continue;
                    }
                    let (avs, bvs) = (open_cells(a), open_cells(b));
                    if avs.iter().chain(bvs.iter()).all(|v| self.fixable(&held, v, min)) {
                        candidates.push(FreeCandidate {
                            kind: 0,
                            pending: Pending::Held,
                            idx: i,
                            pos: self.held_pos(a),
                            ins: avs,
                        });
                    }
                }
                for (id, s) in self.selects.iter().enumerate() {
                    let mut ins: SmallVec<[TVar; 4]> = SmallVec::new();
                    let mut any_ready = false;
                    for t in &s.waiting {
                        let cells = open_cells(t);
                        if cells.iter().all(|v| self.fixable(&held, v, min)) {
                            any_ready = true;
                            ins.extend(cells);
                        }
                    }
                    if any_ready {
                        candidates.push(FreeCandidate {
                            kind: 1,
                            pending: Pending::Select,
                            idx: id,
                            pos: made_pos(&s.made),
                            ins,
                        });
                    }
                }
                for (i, (operand, _, _, made)) in self.strips.iter().enumerate() {
                    let ins = open_cells(operand);
                    if ins.iter().all(|v| self.fixable(&held, v, min)) {
                        candidates.push(FreeCandidate {
                            kind: 2,
                            pending: Pending::Strip,
                            idx: i,
                            pos: made_pos(made),
                            ins,
                        });
                    }
                }
                for (i, (chained, made)) in self.chains.iter().enumerate() {
                    let ins = chained.ins(env);
                    if ins.iter().all(|v| self.fixable(&held, v, min)) {
                        candidates.push(FreeCandidate {
                            kind: 3,
                            pending: Pending::Chain,
                            idx: i,
                            pos: made_pos(made),
                            ins,
                        });
                    }
                }
                let pick = pick_free_source_scc(&outs, &candidates);
                if pick.is_none() {
                    break;
                }
                pick
            } else {
                None
            };
            for i in (0..self.held.len()).rev() {
                if free_pick.is_some_and(|p| p != (0, i)) {
                    continue;
                }
                // a group placed together leaves fewer behind
                let Some((a, b, scheme)) = self.held.get(i).cloned() else { continue };
                if scheme {
                    continue;
                }
                let (avs, bvs) = (open_cells(&a), open_cells(&b));
                let ready =
                    avs.iter().chain(bvs.iter()).all(|v| self.fixable(&held, v, min));
                if ready && free((Pending::Held, i), &avs) {
                    // the values waiting on one union are placed together:
                    // its members are decided once, before any of them
                    // arrives, so no value decides a member another goes to
                    let mut group: SmallVec<[usize; 2]> = SmallVec::new();
                    for (j, (aj, bj, sj)) in self.held.iter().enumerate() {
                        let ins = open_cells(aj);
                        let joins = j == i
                            || (!sj
                                && strictly_identical(bj, &b)
                                && ins.iter().all(|v| self.fixable(&held, v, min))
                                && free((Pending::Held, j), &ins));
                        if joins {
                            group.push(j)
                        }
                    }
                    let mut values: SmallVec<[Type; 2]> = SmallVec::new();
                    for j in group.into_iter().rev() {
                        values.push(self.held.swap_remove(j).0)
                    }
                    // a member something has decided is decided here; one
                    // nothing has stays open, to take what the others do
                    // not. A decided member stands as its lower bounds, whose
                    // own open cells (a literal's element) may still widen:
                    // where every value takes the union as it stands, the
                    // values meet it so before its members are fixed
                    let stands: LPooled<AHashMap<usize, Type>> = bvs
                        .iter()
                        .filter(|v| !v.is_bound() && decided(v))
                        .map(|v| (v.cell_addr(), standing_head(v, &mut LPooled::take())))
                        .collect();
                    let standing =
                        deep(&b).swap_cells(&|addr| stands.get(&addr).cloned());
                    let met = !stands.is_empty()
                        && values.iter().all(|a| !a.has_free())
                        && self.attempting(|s| {
                            let n = s.held.len();
                            s.resolving = true;
                            let r = values
                                .iter()
                                .try_for_each(|a| s.constrain(env, a, &standing));
                            s.resolving = false;
                            match r.is_ok() && s.held.len() == n {
                                true => Ok(()),
                                false => bail!("a value takes no member as it stands"),
                            }
                        });
                    let mut fixed: SmallVec<[TVar; 2]> = SmallVec::new();
                    for v in bvs.iter().filter(|v| decided(v)) {
                        self.fix(env, v)?;
                        fixed.push(v.clone())
                    }
                    if met {
                        progress = true;
                        if order != Order::Reach {
                            return Ok(true);
                        }
                        continue;
                    }
                    for a in values {
                        progress |= self.place_held(env, &a, &b, &fixed)?
                    }
                    if progress && order != Order::Reach {
                        return Ok(true);
                    }
                } else if avs.iter().chain(bvs.iter()).any(quantified) {
                    self.held[i].2 = true;
                    let pair = Type::Tuple(GcSlice::from_iter([a.clone(), b.clone()]));
                    self.leave(&pair, |ls| {
                        let same = |l: &Left| match l {
                            Left::Held(p) => {
                                strictly_identical(&p.0, &a)
                                    && strictly_identical(&p.1, &b)
                            }
                            _ => false,
                        };
                        (!ls.iter().any(same))
                            .then(|| Left::Held(Gc::new((a.clone(), b.clone()))))
                    })
                }
            }
            let ready = |s: &Self, id: usize, t: &Type| {
                if free_pick.is_some_and(|p| p != (1, id)) {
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
            if progress && order != Order::Reach {
                return Ok(true);
            }
            if !self.pending_defaults.is_empty() {
                for i in (0..self.pending_defaults.len()).rev() {
                    let t = deep(&self.pending_defaults[i].0);
                    if !t.has_free() {
                        let (_, u, made) = self.pending_defaults.swap_remove(i);
                        self.apply(env, &u, &t).map_err(|e| placed(&made, e))?;
                        progress = true;
                    }
                }
                if progress && order != Order::Reach {
                    return Ok(true);
                }
            }
            for i in (0..self.strips.len()).rev() {
                if free_pick.is_some_and(|p| p != (2, i)) {
                    continue;
                }
                let (operand, out, raised, made) = self.strips[i].clone();
                let ins = open_cells(&operand);
                // the strip fixes its operand, and with it every cell the
                // operand holds: a chain's payload another raise still pays
                let mut read = Cells::new();
                ins.iter().for_each(|v| self.reach(&Type::TVar(v.clone()), &mut read));
                // what the operand reaches is its to fix
                let free = apart((Pending::Strip, i), &read.met)
                    && unfed((Pending::Strip, i), &ins);
                if ins.iter().all(|v| self.fixable(&held, v, min)) && free {
                    self.strips.swap_remove(i);
                    // the operand's own shape says what goes: what its
                    // parts are is decided only where the shape does not
                    ins.iter().try_for_each(|v| self.fix(env, v))?;
                    let raises = raised.is_some();
                    if !strippable(env, &deep(&operand), raises)? {
                        self.fix_in(env, &operand)?;
                        if !strippable(env, &deep(&operand), raises)?
                            && open_cells(&operand).iter().any(quantified)
                        {
                            let unknown = anyhow!(
                                "the type of the operand of ? or $ is not known here: annotate it"
                            );
                            return Err(placed(&made, unknown));
                        }
                    }
                    self.stripped(env, &deep(&operand), &out, &raised, min)
                        .map_err(|e| placed(&made, e))?;
                    progress = true;
                    if order != Order::Reach {
                        return Ok(true);
                    }
                } else if ins.iter().any(quantified) {
                    let unknown = anyhow!(
                        "the type of the operand of ? or $ is not known here: annotate it"
                    );
                    return Err(placed(&made, unknown));
                } else if unfed((Pending::Strip, i), &ins)
                    && self.reaches_scheme(&operand)
                    && let Some(shape) = shaped(env, &operand, raised.is_some())?
                {
                    // the operand of a closed definition reaching its
                    // scheme's variables: what goes is decided by its
                    // shape, its parts stay what they are, and what is
                    // raised meets them as they do. It fixes nothing, so it
                    // waits for no use that gives a part its value: one each
                    // instance decides would hold it past the scheme's close
                    self.strips.swap_remove(i);
                    self.stripped(env, &shape, &out, &raised, min)
                        .map_err(|e| placed(&made, e))?;
                    progress = true;
                    if order != Order::Reach {
                        return Ok(true);
                    }
                }
            }
            for i in (0..self.chains.len()).rev() {
                if free_pick.is_some_and(|p| p != (3, i)) {
                    continue;
                }
                let (chained, made) = self.chains[i].clone();
                let ins = chained.ins(env);
                if ins.iter().all(|v| self.fixable(&held, v, min))
                    && free((Pending::Chain, i), &ins)
                {
                    self.chains.swap_remove(i);
                    ins.iter().try_for_each(|v| self.fix(env, v))?;
                    let met = match &chained {
                        Chained::Read(u, chain) => self.apply(env, u, chain).map(drop),
                        Chained::Relation(a, b) => {
                            match (chain_payload(env, a), chain_payload(env, b)) {
                                (Some(p), Some(q)) => {
                                    self.relate_chains(env, a, b, &p, &q, false)
                                }
                                _ => self.relate(env, a, b),
                            }
                        }
                    };
                    met.map_err(|e| placed(&made, e))?;
                    progress = true;
                    if order != Order::Reach {
                        return Ok(true);
                    }
                } else if ins.iter().any(quantified) {
                    let unknown = anyhow!(
                        "the error of this chain is not known here: what was raised may \
                         be a chain itself, which the raise extends; annotate it"
                    );
                    return Err(placed(&made, unknown));
                }
            }
            any |= progress;
            if order != Order::Reach {
                break;
            }
        }
        Ok(any)
    }

    /// A decided value nothing has decided between goes to every member of its
    /// union that takes it, before forced fixing fixes undecided member cells.
    fn place_multi_held(&mut self, env: &Env) -> Result<bool> {
        let mut placed_any = false;
        for i in (0..self.held.len()).rev() {
            let (a, b, scheme) = self.held[i].clone();
            let (a, b) = (deep(&a), deep(&b));
            if a.has_free() {
                continue;
            }
            // a union behind a typedef's name is met as what it stands for
            let b = match &b {
                Type::Ref(_) => b.lookup_ref(env)?,
                _ => b,
            };
            let Type::Set(ms) = &b else { continue };
            if scheme {
                continue;
            }
            let fits: SmallVec<[Type; 2]> =
                ms.iter().filter(|m| self.probe(env, &a, m)).cloned().collect();
            let all = |s: &mut Self| {
                let n = s.held.len();
                fits.iter().try_for_each(|m| s.constrain(env, &a, m))?;
                if s.held[n..].iter().any(|(na, nb, _)| {
                    has_recursive_ref(env, na) || has_recursive_ref(env, nb)
                }) {
                    bail!("recursive choice still held")
                }
                Ok(())
            };
            if !fits.is_empty() && self.attempting(all) {
                self.held.swap_remove(i);
                placed_any = true;
            }
        }
        Ok(placed_any)
    }

    /// Fix open cells from `mark` onward at depth `>= min`; with `force`,
    /// routes remaining waiting selects and fixes cells regardless of `waiting`.
    fn fix_cells(
        &mut self,
        env: &Env,
        min: u32,
        last: bool,
        mark: usize,
        force: bool,
    ) -> Result<bool> {
        let mine: Vec<TVar> =
            self.cells[mark..].iter().filter(|v| fixes(v, min)).cloned().collect();
        let held = self.held_back(mine.iter().cloned(), min);
        // a cell something flows into first, except a join cell holding an
        // undecided type-directed feeder at this level: those fix after the
        // feeder is decided by what is asked of it
        let (flowing, empty): (Vec<TVar>, Vec<TVar>) =
            mine.into_iter().partition(|v| decided(v));
        let (made_addrs, unmade_addrs) = made_set(&empty);
        let made_empty: SmallVec<[TVar; 4]> = empty
            .iter()
            .filter(|v| made_addrs.contains(&v.cell_addr()))
            .cloned()
            .collect();
        let reaches = reaching_undecided(&flowing, &made_empty);
        let (ready_flowing, deferred_flowing): (Vec<TVar>, Vec<TVar>) =
            if reaches.is_empty() {
                (flowing, Vec::new())
            } else {
                flowing.into_iter().partition(|v| {
                    !reaches.contains(&v.cell_addr()) || self.constrains_by_siblings(v)
                })
            };
        // what a choice still held will decide is not known yet: it, and
        // whatever it reaches, waits with the choice
        let mut waiting = Cells::new();
        if !force {
            // what a use will give once its cell takes a value: a name a
            // pattern binds, a field read's result
            for v in self.cells[mark..].iter().filter(|v| !v.is_bound() && !quantified(v))
            {
                for (u, _, _) in uses(v).iter().filter(|(_, met, _)| !met) {
                    for o in use_outs(u).iter() {
                        self.reach(&Type::TVar(o.clone()), &mut waiting)
                    }
                }
            }
            for (_, b, _) in self.held.iter() {
                for v in open_cells(b) {
                    self.reach(&Type::TVar(v), &mut waiting)
                }
            }
            // a select nothing has reached yet names nothing so far while
            // an open scrutinee or residue can still route to it
            for id in 0..self.selects.len() {
                if self.select_pending(id) {
                    for v in self.select_cells(id) {
                        self.reach(&Type::TVar(v), &mut waiting)
                    }
                }
            }
            for (_, out, raised, _) in self.strips.iter() {
                for v in
                    open_cells(out).into_iter().chain(raised.iter().flat_map(open_cells))
                {
                    self.reach(&Type::TVar(v), &mut waiting)
                }
            }
            for (c, _) in self.chains.iter() {
                for v in c.outs(self) {
                    self.reach(&Type::TVar(v), &mut waiting)
                }
            }
            for (_, u, _) in self.pending_defaults.iter() {
                for o in use_outs(u).iter() {
                    self.reach(&Type::TVar(o.clone()), &mut waiting)
                }
            }
            // a deeper cell receiving a shallower cell (`from <= to`) records
            // `from` in its lower bounds without `to` in `from.upper`, so reach
            // from `from` does not see `to`: propagate waiting across those edges
            if !self.shallow_to_deep.is_empty() {
                let mut i = 0;
                while i < waiting.met.len() {
                    let addr = waiting.met[i].cell_addr();
                    i += 1;
                    if let Some((_, tos)) = self.shallow_to_deep.get(&addr) {
                        for to in tos.clone() {
                            if !to.is_bound() && !quantified(&to) {
                                self.reach(&Type::TVar(to), &mut waiting);
                            }
                        }
                    }
                }
            }
        }
        let mut fixed = false;
        // a select still waiting at the input's end, on cells it may fix,
        // is routed over what it looks into before the names it binds are
        // fixed: they take what it routes to them
        if force {
            let mine = |s: &Self, id: usize, t: &Type| {
                s.looked(env, id, &deep(t)).iter().all(|v| fixes(v, min))
            };
            fixed |= self.select_waiting(env, &mine, &|_, _| false)?;
        }
        let fix_pass = |s: &mut Self, cells: Vec<TVar>| -> Result<bool> {
            let mut any = false;
            for v in cells {
                let mine = fixes(&v, min);
                let now = force || (s.fixable(&held, &v, min) && !waiting.has(&v));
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
        let prev_deferred = if self.deferred.is_empty() {
            None
        } else {
            Some(std::mem::take(&mut self.deferred))
        };
        if !deferred_flowing.is_empty() {
            self.deferred.extend(deferred_flowing.iter().map(|v| v.cell_addr()));
        }
        let mut above_refs: LPooled<AHashSet<usize>> = LPooled::take();
        for v in &made_empty {
            for u in v.cell_above().iter() {
                for w in open_cells(u) {
                    above_refs.insert(w.cell_addr());
                }
            }
        }
        let (isolated_empty, other_empty): (Vec<TVar>, Vec<TVar>) =
            empty.into_iter().partition(|v| {
                !above_refs.contains(&v.cell_addr())
                    && !self.shallow_to_deep.contains_key(&v.cell_addr())
                    && v.peek(|c| {
                        c.lower.is_empty()
                            && c.above.is_empty()
                            && c.solving.as_ref().is_none_or(|k| {
                                !k.made
                                    && k.feeders.is_empty()
                                    && k.sinks.is_empty()
                                    && k.uses.is_empty()
                            })
                    })
            });
        let (made_other, rest_other): (Vec<TVar>, Vec<TVar>) =
            other_empty.into_iter().partition(|v| made_addrs.contains(&v.cell_addr()));
        let made_other = topo_order_made(made_other);
        let prev_not_made = self.not_made.replace(unmade_addrs);
        let prev_empty_above = self.empty_above.replace(LPooled::take());
        let res = (|| -> Result<()> {
            fixed |= fix_pass(self, isolated_empty)?;
            fixed |= fix_pass(self, ready_flowing)?;
            fixed |= fix_pass(self, made_other)?;
            fixed |= fix_pass(self, rest_other)?;
            Ok(())
        })();
        self.not_made = prev_not_made;
        self.empty_above = prev_empty_above;
        self.deferred.clear();
        if let Some(prev) = prev_deferred {
            self.deferred = prev;
        }
        res?;
        if !fixed && (force || !last) {
            fixed |= fix_pass(self, deferred_flowing)?;
        }
        if !self.pending_defaults.is_empty() {
            for i in (0..self.pending_defaults.len()).rev() {
                let t = deep(&self.pending_defaults[i].0);
                if !t.has_free() {
                    let (_, u, made) = self.pending_defaults.swap_remove(i);
                    self.apply(env, &u, &t).map_err(|e| placed(&made, e))?;
                    fixed = true;
                }
            }
        }
        if force && let Some((a, b, _)) = self.held.iter().find(|h| !h.2) {
            bail!(
                "{a} could go to more than one member of the union {b}, and nothing has decided which"
            )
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

    /// Whether the bounds added since `mark` gave one of `parts`, a cell
    /// nothing flows into, two different upper bounds: members give an
    /// open part values, and two of them never decide one from above two
    /// ways.
    fn decided_two_ways(&self, parts: &[TVar], mark: usize) -> bool {
        parts.iter().any(|u| {
            let added = self.added[mark..]
                .iter()
                .filter(|(v, what)| matches!(what, Added::Upper) && u.same_cell(v));
            let uppers = u.cell_above();
            let uppers = &uppers[uppers.len() - added.count()..];
            !decided(u) && uppers.iter().any(|t| !strictly_identical(t, &uppers[0]))
        })
    }

    /// Place the value `a` that waited on the union `b`. A part something
    /// says the type of, from below or above, is fixed; a value whose other
    /// parts are open goes to a decided member that takes it as it stands,
    /// and the member decides them; with none they are fixed too. Whether
    /// the placement is made. `fixed` are the members decided before it.
    fn place_held(
        &mut self,
        env: &Env,
        a: &Type,
        b: &Type,
        fixed: &[TVar],
    ) -> Result<bool> {
        let avs = open_cells(a);
        let is_said: SmallVec<[bool; 8]> = avs
            .iter()
            .map(|v| {
                decided(v)
                    || (self.is_made(v)
                        && v.cell_above().iter().any(|u| {
                            let u = deep(u);
                            !matches!(u, Type::TVar(_) | Type::Bound(_))
                                && !u.is_trait_ref(env)
                        }))
            })
            .collect();
        let mut waiting = Cells::new();
        for (u, _) in avs.iter().zip(is_said.iter()).filter(|(_, s)| !**s) {
            for (use_, met, _) in uses(u) {
                if !met {
                    for o in use_outs(&use_).iter() {
                        self.reach(&Type::TVar(o.clone()), &mut waiting);
                    }
                    if let Use::Select(id) | Use::Routed(id, _) = &use_
                        && *id < self.selects.len()
                    {
                        for o in self.select_cells(*id) {
                            self.reach(&Type::TVar(o), &mut waiting);
                        }
                    }
                }
            }
            self.reach(&Type::TVar(u.clone()), &mut waiting);
        }
        for (v, _) in
            avs.iter().zip(is_said.iter()).filter(|(v, s)| **s && !waiting.has(v))
        {
            self.fix(env, v)?
        }
        let (a, union) = (deep(a), deep(b));
        (self.resolving, self.placing) = (true, a.has_free());
        let parts = open_cells(&a);
        let placed = self.placing
            && self.attempting(|s| {
                let (n, mark) = (s.held.len(), s.added.len());
                s.constrain(env, &a, &union)?;
                let from_above = s.decided_two_ways(&parts, mark);
                match s.held.len() == n && !from_above {
                    true => Ok(()),
                    false => bail!("no member takes it as it stands"),
                }
            });
        (self.resolving, self.placing) = (false, false);
        avs.iter().try_for_each(|v| self.fix(env, v))?;
        if placed {
            return Ok(true);
        }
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

    /// Whether `u` was left open to follow a cell that is being fixed
    /// ([`Self::after`]), other than `v` and not through it: that cell's
    /// fixing, in progress, gives `u` its type.
    fn follows_one_being_fixed(&self, u: &TVar, v: &TVar) -> bool {
        let mut seen: SmallVec<[usize; 4]> =
            SmallVec::from_iter([u.cell_addr(), v.cell_addr()]);
        let mut work: SmallVec<[TVar; 2]> = SmallVec::from_iter([u.clone()]);
        while let Some(u) = work.pop() {
            for (of, w) in self.after.iter() {
                if !w.same_cell(&u) || seen.contains(&of.cell_addr()) {
                    continue;
                }
                if self.fixing.contains(&of.cell_addr()) {
                    return true;
                }
                seen.push(of.cell_addr());
                work.push(of.clone())
            }
        }
        false
    }

    /// Give `v` one type: the union of what flows into it, or, where
    /// nothing does, the narrowest of what its uses demand for a
    /// type-directed (`is_made`) cell and bottom otherwise.
    pub(super) fn fix(&mut self, env: &Env, v: &TVar) -> Result<()> {
        ensure_sufficient(|| self.fix_cell(env, v)).map_err(|e| self.placed_at(v, e))
    }

    fn fix_cell(&mut self, env: &Env, v: &TVar) -> Result<()> {
        if v.is_bound()
            || v.is_rigid()
            || v.is_frozen()
            || quantified(v)
            || !self.fixing.insert(v.cell_addr())
        {
            return Ok(());
        }
        let mut open_below: SmallVec<[TVar; 2]> = SmallVec::new();
        let mut unmade_meet: Option<Type> = None;
        let r = self.fixed(env, v, &mut open_below, &mut unmade_meet);
        self.fixing.remove(&v.cell_addr());
        // one that holds only a cell being fixed around it is what that
        // cell becomes ([`Self::after`])
        let Some(r) = r? else { return Ok(()) };
        // a cell nothing flows into takes the type its uses demand, and
        // where an operation makes values at it (a builtin's read, a
        // handler's argument) they are of that type: a select waiting on
        // the cell routes it
        let routes =
            || uses(v).iter().any(|(u, met, _)| !met && matches!(u, Use::Routed(..)));
        if v.cell_lower().is_empty()
            && !matches!(r, Type::Bottom)
            && routes()
            && self.is_made(v)
        {
            self.constrain(env, &r, &Type::TVar(v.clone()))?
        }
        debug(|| {
            let cells = traced_cells(&[&Type::TVar(v.clone()), &r]);
            format!("fix '{} := {r}{cells}", ShortName(&v.name))
        });
        v.with_cell(|c| c.write().set_binding(Some(r.clone())));
        if !matches!(r, Type::Bottom) {
            self.empty_above = None;
        }
        if !matches!(r, Type::Bottom) {
            for i in 0..uses(v).len() {
                let (u, met, made) = uses(v)[i].clone();
                if !met
                    && !matches!(u, Use::Select(_) | Use::Routed(..))
                    && self.apply(env, &u, &r).map_err(|e| placed(&made, e))?
                {
                    self.write(v, Kept::Met(i));
                }
            }
        } else if let Some(w) = unmade_meet {
            let ws = shallow(&w);
            if !matches!(ws, Type::Bottom | Type::Any | Type::TVar(_)) && !ws.has_free() {
                for i in 0..uses(v).len() {
                    let (u, met, made) = uses(v)[i].clone();
                    if !met
                        && matches!(
                            u,
                            Use::Field { .. } | Use::Index { .. } | Use::With { .. }
                        )
                        && self.apply(env, &u, &ws).map_err(|e| placed(&made, e))?
                    {
                        self.write(v, Kept::Met(i));
                    }
                }
            }
        }
        let fixed_from_bound = demanded(v) && !matches!(r, Type::Bottom);
        if fixed_from_bound {
            v.mark_demanded();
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
                self.demanded(env, u, &r)?;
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
                    Type::TVar(u) if twin(u) => work.push(u.clone()),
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
                .any(|l| !matches!(l, Type::TVar(_)) && !l.has_free());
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
            && !matches!(t, Type::TVar(_))
            && t.has_rigid()
            && !t.has_free()
            && t.first_open(&|v| v.is_rigid() && !v.declared_here()).is_none()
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
        only: Option<&Cells>,
    ) -> Result<()> {
        let check_var = |v: &TVar| -> Result<()> {
            if let Some(declared) = only
                && !declared.has(v)
            {
                return Ok(());
            }
            if !v.conjunct_implies(env, b)? {
                let name = v.declared_name().unwrap_or_else(|| v.name.clone());
                let name = ShortName(&name);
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
            && let Type::TVar(v) = &stands_for(env, t)?
            && v.is_rigid()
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
        match crate::typ::holds::holds_sealed(env, b, t)? {
            true => Ok(()),
            false => bail!(
                "the body needs {t} to be {b}, which the bounds of the signature's \
                 variables do not say"
            ),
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
        if matches!(t, Type::Bottom) {
            return Ok(());
        }
        if let Type::TVar(r) = t {
            if !r.is_rigid() {
                return Ok(());
            }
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
                        let rname = r.declared_name().unwrap_or_else(|| r.name.clone());
                        let rname = ShortName(&rname);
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

    /// Whether a sibling flowing into `v` constrains another cell flowing into `v`:
    /// a generic call's copied formal (`copied`), a single-type cell (`Singleton`),
    /// or a comparison's join cell (`Ordered` / `Discernible` with both compared
    /// operands in its lower bounds). Any other cell is a join whose sibling lower
    /// bounds never narrow its other feeders.
    fn constrains_by_siblings(&self, v: &TVar) -> bool {
        if copied_formal(v) || singleton(v) {
            return true;
        }
        if !v
            .cell_above()
            .iter()
            .any(|b| matches!(b, Type::Bound(Bound::Ordered | Bound::Discernible)))
        {
            return false;
        }
        let lowers = v.cell_lower();
        let fed = feeders(v);
        let matches_type = |l: &Type, t: &Type| {
            let l = shallow(l);
            one_node(&l, t) || union_identical(&l, t)
        };
        let has = |t: &Type| {
            let t = shallow(t);
            lowers.iter().any(|l| matches_type(l, &t))
                || fed.iter().any(|f| matches_type(&Type::TVar(f.clone()), &t))
        };
        self.compared.iter().any(|c| has(&c.a) && has(&c.b))
    }

    /// Enforce every predicate on `v` (and walked `predicates`) against the
    /// rigid declared variable `w` that `v` resolved to.
    fn check_rigid_demand(
        &mut self,
        env: &Env,
        v: &TVar,
        w: &TVar,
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
                    self.constrain(env, &Type::TVar(w.clone()), p)?;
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
        unmade_meet: &mut Option<Type>,
    ) -> Result<Option<Type>> {
        // a cell nothing has decided may stay open inside a bound: a
        // holder that shares it can still decide it
        let mut flows: SmallVec<[Type; 4]> = SmallVec::new();
        let mut around: Option<TVar> = None;
        let fix_made = !decided(v) && !self.constrains_by_siblings(v);
        let fed = feeders(v).into_iter().filter(|u| !quantified(u)).map(Type::TVar);
        for l in v.cell_lower().into_iter().chain(fed) {
            match self.settled(env, &l, fix_made)? {
                Some(Type::Bottom) => (),
                Some(t) => flows.push(t),
                None => {
                    // a cell being fixed around this one flows into it:
                    // the two are one type, and what flows into that
                    // cell flows on into this one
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
            [] if single && !self.is_made(v) => Type::Bottom,
            [] if !self.is_made(v) => {
                if around.is_none() && !self.deriving {
                    let w = self.check_unmade_empty(env, v)?;
                    if !matches!(w, Type::Bottom) {
                        *unmade_meet = Some(w);
                    }
                }
                Type::Bottom
            }
            [] => {
                let says = |env: &Env, u: &Type| {
                    !matches!(u, Type::TVar(_) | Type::Bound(_)) && !u.is_trait_ref(env)
                };
                let mut demands: SmallVec<[Type; 4]> = SmallVec::new();
                // the variables of a definition it is demanded as
                let mut variables: SmallVec<[TVar; 2]> = SmallVec::new();
                // predicates (`Bound` / trait) on `v` or any downstream cell walked
                // through `above_work`
                let mut predicates: SmallVec<[Type; 4]> = SmallVec::new();
                // walk through downstream join cells rather than forcing them
                // to fix at sibling lower bounds: only their own upper bounds
                // (or constraining cells they flow into) demand a type of `v`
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
                        && !c.is_rigid()
                        && !quantified(c)
                        && (!self.constrains_by_siblings(c)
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
                            if decided(&w) || self.is_made(&w) {
                                self.fix(env, &w)?
                            }
                        }
                    }
                    // the demand's head; the cells under it are fixed, and
                    // stand for their types without being copied out
                    let u = shallow(&u);
                    // one left to be fixed again after this cell holds
                    // nothing else: it asks what a cell fixed at bottom does
                    let u = match &u {
                        Type::TVar(w) if self.fixed_again_after(w, v) => Type::Bottom,
                        _ => u,
                    };
                    if let Type::TVar(w) = &u
                        && (w.is_rigid() || quantified(w))
                        && !variables.iter().any(|x| x.same_cell(w))
                    {
                        variables.push(w.clone())
                    }
                    // a cell fixed at bottom asks nothing of a value an
                    // operation makes: the value is not bottom, and the
                    // cell holds it ([`Self::held_below`])
                    if is_predicate(env, &u) {
                        if !predicates.iter().any(|p| strictly_identical(p, &u)) {
                            predicates.push(u);
                        }
                    } else if says(env, &u) && !(held && matches!(u, Type::Bottom)) {
                        demands.push(u)
                    }
                }
                self.write(v, Kept::Demanded);
                let mut q_gates: SmallVec<[crate::typ::tvar::RigidGate; 2]> =
                    SmallVec::new();
                if demands.len() > 1 {
                    for d in demands.iter() {
                        let mut cells = SmallVec::new();
                        cells_of(d, false, &mut cells);
                        for c in cells {
                            if quantified(&c) {
                                q_gates.push(c.open_rigid());
                            }
                        }
                    }
                }
                let t = match self.meet(env, &demands) {
                    Ok(t) => t,
                    Err(e) => {
                        let mut asked: SmallVec<[Type; 4]> = SmallVec::new();
                        for u in demands.iter() {
                            if !undecided_member(env, u)? {
                                asked.push(u.clone())
                            }
                        }
                        if asked.len() == demands.len() {
                            return Err(e);
                        }
                        self.meet(env, &asked)?
                    }
                };
                drop(q_gates);
                let t = within_no_error(env, t, &predicates)?;
                // a value a type-directed operation makes takes its type
                // from what is asked of it, never from a sibling's: one
                // nothing asks of is decided by nothing
                let unasked = made_by_type(v) && !self.asked_of_above(env, v);
                let t = match unasked {
                    true => Type::Bottom,
                    false => t,
                };
                // a declared variable's own bounds hold what else is asked
                // of the cell: nothing is asked of it but the variable
                let as_declared = match &variables[..] {
                    [w] if w.is_rigid() && !matches!(t, Type::Bottom) => {
                        let mut holds = false;
                        for c in w.cell_above().iter() {
                            holds = holds || c.implies(env, &t)?
                        }
                        holds
                    }
                    _ => false,
                };
                let t = match takes(&t, v) {
                    true => Type::Bottom,
                    // demanded as one variable of a definition and as
                    // nothing else, it is that variable: each instance
                    // gives it its type
                    false
                        if !unasked
                            && variables.len() == 1
                            && (matches!(t, Type::Bottom) || as_declared) =>
                    {
                        let w = variables.swap_remove(0);
                        Type::TVar(w)
                    }
                    // nothing is asked of it: it holds what the cells that
                    // flow into it become
                    false
                        if !unasked
                            && matches!(t, Type::Bottom)
                            && demands.is_empty()
                            && variables.is_empty() =>
                    {
                        self.held_below(env, v)?
                    }
                    false => {
                        if !matches!(t, Type::Bottom) {
                            for w in &variables {
                                let _gate = (!w.is_rigid()).then(|| w.open_rigid());
                                self.constrain(env, &t, &Type::TVar(w.clone()))?;
                            }
                        }
                        t
                    }
                };
                if let Type::TVar(w) = &shallow(&t)
                    && w.is_rigid()
                {
                    self.check_rigid_demand(env, v, w, &predicates)?;
                }
                // where a cell above requires a single type (`Singleton`), a
                // multi-type bound such as `Number` alone does not decide a
                // type-directed read
                let t = if made_by_type(v)
                    && !matches!(t, Type::Bottom)
                    && !matches!(&t, Type::TVar(r) if r.is_rigid())
                    && !one_type(env, &t)?
                    && self.singleton_above(v)
                {
                    Type::Bottom
                } else {
                    t
                };
                // walking upper bounds may have fixed a cell in `open_below`:
                // a newly settled lower bound takes precedence over an empty
                // demand decision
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
        // nothing decided it, and a cell being fixed around it flows into
        // it: it is fixed again once that cell is
        if matches!(t, Type::Bottom)
            && let Some(u) = around
        {
            self.follow(u, v);
            return Ok(None);
        }
        let one = one_type(env, &t)?;
        if single && !matches!(t, Type::Bottom) && !one {
            // a declared variable is one type where its signature says so
            match &t {
                Type::TVar(r) if r.is_rigid() => {
                    self.constrain(env, &t, &Type::Bound(Bound::Singleton))?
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

    pub(super) fn is_made(&self, v: &TVar) -> bool {
        if self.not_made.as_ref().is_some_and(|nm| nm.contains(&v.cell_addr())) {
            return false;
        }
        made_at(v)
    }

    /// Validate that an unmade empty cell's written upper bounds have a
    /// non-empty compatible meet and that at least one member of that meet
    /// satisfies its predicates.
    fn check_unmade_empty(&mut self, env: &Env, v: &TVar) -> Result<Type> {
        let va = v.cell_addr();
        if self.empty_above.as_ref().is_some_and(|ea| ea.contains(&va)) {
            return Ok(Type::Bottom);
        }
        let says = |env: &Env, u: &Type| {
            !matches!(u, Type::TVar(_) | Type::Bound(_) | Type::Bottom | Type::Any)
                && !u.is_trait_ref(env)
        };
        let mut written: SmallVec<[Type; 4]> = SmallVec::new();
        let mut predicates: SmallVec<[Type; 4]> = SmallVec::new();
        let mut seen_above: LPooled<AHashSet<usize>> = LPooled::take();
        seen_above.insert(va);
        let mut above_work: SmallVec<[Type; 4]> = v.cell_above().into_iter().collect();
        let mut idx = 0;
        while idx < above_work.len() {
            let u = above_work[idx].clone();
            idx += 1;
            if is_predicate(env, &u) {
                if !predicates.iter().any(|p| strictly_identical(p, &u)) {
                    predicates.push(u);
                }
            } else if let Type::TVar(c) = &u {
                let ca = c.cell_addr();
                if self.empty_above.as_ref().is_some_and(|ea| ea.contains(&ca)) {
                    continue;
                }
                if !c.is_rigid()
                    && !quantified(c)
                    && !reads_type(c)
                    && !singleton(c)
                    && seen_above.insert(ca)
                {
                    above_work.extend(c.cell_above());
                } else if copied(c) {
                    for b in c.cell_above() {
                        if says(env, &b) && !matches!(b, Type::Bottom | Type::Any) {
                            written.push(b);
                        }
                    }
                }
            } else if says(env, &u) {
                written.push(u);
            }
        }
        if written.is_empty() {
            if predicates.is_empty()
                && let Some(ea) = &mut self.empty_above
            {
                ea.extend(seen_above.iter().copied());
            }
            return Ok(Type::Bottom);
        }
        let mut q_gates: SmallVec<[crate::typ::tvar::RigidGate; 2]> = SmallVec::new();
        if written.len() > 1 {
            for d in written.iter() {
                let mut cells = SmallVec::new();
                cells_of(d, false, &mut cells);
                for c in cells {
                    if quantified(&c) {
                        q_gates.push(c.open_rigid());
                    }
                }
            }
        }
        let has_quantified = |u: &Type| {
            let mut cells = SmallVec::new();
            cells_of(u, true, &mut cells);
            cells.iter().any(quantified)
        };
        let w = match self
            .meet_in(env, &written, false)
            .or_else(|_| self.meet_compatible(env, &written))
        {
            Ok(t) => t,
            Err(_) if copied(v) => Type::Bottom,
            Err(e) => {
                let mut asked: SmallVec<[Type; 4]> = SmallVec::new();
                for u in written.iter() {
                    if !undecided_member(env, u)? && !has_quantified(u) {
                        asked.push(u.clone());
                    }
                }
                if asked.len() == written.len() {
                    return Err(e);
                }
                self.meet_in(env, &asked, false)
                    .or_else(|_| self.meet_compatible(env, &asked))?
            }
        };
        drop(q_gates);
        if matches!(w, Type::Bottom) {
            return Ok(w);
        }
        let is_copied = copied(v);
        predicates.retain(|p| match p {
            Type::Bound(Bound::NoError | Bound::Concrete | Bound::Function) => false,
            p if is_copied && p.is_trait_ref(env) => false,
            _ => true,
        });
        if predicates.is_empty() {
            return Ok(w);
        }
        let w_deep = deep(&w);
        let members = flatten_members(env, &w_deep)?;
        if members.is_empty() {
            return Ok(w);
        }
        for m in members.iter() {
            let mut ok = self.hold(env, &v.name, &predicates, m).is_ok();
            if ok && !m.has_unbound() {
                for tr in predicates.iter().filter(|p| p.is_trait_ref(env)) {
                    if !tr.contains(env, m)? {
                        ok = false;
                        break;
                    }
                }
            }
            if ok {
                return Ok(w);
            }
        }
        self.hold(env, &v.name, &predicates, &w_deep)?;
        for tr in predicates.iter().filter(|p| p.is_trait_ref(env)) {
            if let Some(e) = Type::bound_refusal(env, tr, &w_deep, &mut Vec::new()) {
                return Err(e);
            }
        }
        Ok(w)
    }

    /// The type of the type-directed cell `v`, which nothing has flowed into
    /// and nothing is asked of, from the cells that flow into it: each open
    /// one of its level is fixed by what is asked of that one, and `v` holds
    /// what they became, as it holds one fixed so before it.
    fn held_below(&mut self, env: &Env, v: &TVar) -> Result<Type> {
        let mut below: SmallVec<[TVar; 2]> = SmallVec::new();
        let mut held: SmallVec<[Type; 2]> = SmallVec::new();
        let fed = feeders(v).into_iter().map(Type::TVar);
        for l in v.cell_lower().into_iter().chain(fed) {
            match (&l, &shallow(&l)) {
                (_, Type::TVar(u)) => {
                    if !u.same_cell(v)
                        && !quantified(u)
                        && !u.is_rigid()
                        && (u.level().depth() == v.level().depth()
                            || (!v.level().is_generic()
                                && u.level().depth() >= self.fixing_min
                                && u.level().depth() < v.level().depth()))
                        && !below.iter().any(|b| b.same_cell(u))
                    {
                        below.push(u.clone())
                    }
                }
                (Type::TVar(u), t) if demanded(u) && !matches!(t, Type::Bottom) => {
                    held.push(t.clone())
                }
                _ => (),
            }
        }
        let (around, apart): (SmallVec<[TVar; 2]>, SmallVec<[TVar; 2]>) =
            below.into_iter().partition(|u| self.fixing.contains(&u.cell_addr()));
        if let ([one], []) = (&around[..], &apart[..])
            && held.is_empty()
        {
            return Ok(Type::TVar(one.clone()));
        }
        for u in apart.iter() {
            self.fix(env, u)?;
            let t = shallow(&Type::TVar(u.clone()));
            if !matches!(t, Type::Bottom | Type::TVar(_)) {
                held.push(t)
            }
        }
        // the one cell below it was left open to follow a cell being
        // fixed: no type is known for it yet, and `v` follows it
        if let ([], [one]) = (&around[..], &apart[..])
            && held.is_empty()
            && !one.is_bound()
            && self.follows_one_being_fixed(one, v)
        {
            return Ok(Type::TVar(one.clone()));
        }
        Ok(match &mut held[..] {
            [] => Type::Bottom,
            [one] => std::mem::take(one),
            many => join(env, many)?,
        })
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
                    && !(fix_made
                        && self.is_made(u)
                        && fixes(u, self.fixing_min)
                        && !self.deferred.contains(&u.cell_addr())) =>
            {
                None
            }
            Some(u) => {
                self.fix(env, u)?;
                u.binding()
            }
            None => {
                for u in open_cells(&l) {
                    if self.fixing.contains(&u.cell_addr()) {
                        bail!("infinite type: a variable holds itself in {l}")
                    }
                    if decided(&u) && !self.deferred.contains(&u.cell_addr()) {
                        self.fix(env, &u)?
                    }
                }
                // the cells fixed stand for their types where they are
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
                    Type::TVar(c) if c.is_rigid() || quantified(&c) => return true,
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
