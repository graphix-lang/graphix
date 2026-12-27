//! Immutable skolem / rigid type variables (`Type::Rigid(RigidRef)`).
//!
//! A rigid variable stands for an unknown caller-chosen type (a generic
//! definition's declared variable while checking its body, an impl's head
//! parameter, a higher-rank `sup` quantifier in `Decided::relate_fn`, or a
//! skolemized scheme variable in `bounds::fits` / `Type::implies` / `admits`).
//!
//! Sibling variables skolemized together live in one immutable `Arc<RigidGroup>`
//! and refer to each other by slot index (`Type::Local(u32)`) inside the group's
//! private bound/lower tables, keeping `Type` 100% acyclic even when two
//! skolemized scheme variables mutually reference each other through upper and
//! lower bounds. `Type::Local` never escapes `RigidGroup`'s private tables.

use super::{
    Bound, FnType, PinnedNodeMap, PinnedNodeSet, RIGID_LOCAL_BIT, RewriteMemo,
    SchemeGraph, SchemeGraphId, SchemeRef, SchemeRemapMap, TVar, Type, tvar::Level,
};
use crate::{TypArc, TypeFlags, env::Env, stack::ensure_sufficient};
use ahash::{AHashMap, AHashSet};
use anyhow::Result;
use arcstr::ArcStr;
use compact_str::{CompactString, format_compact};
use poolshark::local::LPooled;
use smallvec::SmallVec;
use std::{
    borrow::Cow,
    cmp::Ordering,
    fmt,
    hash::{Hash, Hasher},
    sync::atomic::{AtomicU64, Ordering as AtomicOrdering},
};
use triomphe::Arc;

netidx_core::atomic_id!(RigidGroupId);

static NEXT_RIGID_SLOT: AtomicU64 = AtomicU64::new(1);

/// Globally unique identity of a rigid variable: `(group, slot)`.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct RigidId(pub RigidGroupId, pub u32);

#[derive(Debug)]
struct RigidSlot {
    orig_slot: u32,
    name: ArcStr,
    bounds: Box<[Type]>,
    bounds_has_local: bool,
    lower: Box<[Type]>,
    lower_has_local: bool,
    level: Level,
    declared_here: bool,
    skolem_depth: u32,
}

const _: () = assert!(std::mem::align_of::<RigidSlot>() >= 8);

#[derive(Debug)]
pub struct RigidGroup {
    id: RigidGroupId,
    slot_base: u64,
    vars: Box<[RigidSlot]>,
}

impl RigidGroup {
    fn alloc(id: RigidGroupId, vars: Box<[RigidSlot]>) -> Arc<Self> {
        let slot_base = NEXT_RIGID_SLOT
            .fetch_add((vars.len() as u64).max(1), AtomicOrdering::Relaxed);
        Arc::new(Self { id, slot_base, vars })
    }
}

/// Handle to one immutable rigid variable inside an `Arc<RigidGroup>`.
#[derive(Clone)]
pub struct RigidRef {
    group: Arc<RigidGroup>,
    idx: u32,
}

/// Either an open `TVar` cell or a sealed `SchemeRef` — the two kinds of
/// variable that can be skolemized into an immutable `RigidGroup` or
/// quantified by a `FnType`.
#[derive(Debug, Clone)]
pub(crate) enum QuantVar {
    Cell(TVar),
    Scheme(SchemeRef),
}

impl QuantVar {
    #[inline]
    pub(crate) fn addr(&self) -> usize {
        match self {
            QuantVar::Cell(tv) => tv.cell_addr(),
            QuantVar::Scheme(sr) => sr.slot_addr(),
        }
    }

    #[inline]
    pub(crate) fn name(&self) -> &ArcStr {
        match self {
            QuantVar::Cell(tv) => &tv.name,
            QuantVar::Scheme(sr) => &sr.name,
        }
    }

    #[inline]
    pub(crate) fn level(&self) -> Level {
        match self {
            QuantVar::Cell(tv) => tv.level(),
            QuantVar::Scheme(_) => Level::GENERIC,
        }
    }

    pub(crate) fn above(&self) -> SmallVec<[Type; 1]> {
        match self {
            QuantVar::Cell(tv) => tv.cell_above(),
            QuantVar::Scheme(sr) => sr.bounds().iter().cloned().collect(),
        }
    }

    pub(crate) fn lower(&self) -> SmallVec<[Type; 1]> {
        match self {
            QuantVar::Cell(tv) => tv.cell_lower(),
            QuantVar::Scheme(sr) => sr.lower().iter().cloned().collect(),
        }
    }

    pub(crate) fn as_type(&self) -> Type {
        match self {
            QuantVar::Cell(tv) => Type::TVar(tv.clone()),
            QuantVar::Scheme(sr) => Type::Scheme(sr.clone()),
        }
    }
}

/// Result of constructing an immutable rigid group from a slice of `TVar`s.
pub struct RigidBuilt {
    pub id: RigidGroupId,
    pub vars: LPooled<Vec<TVar>>,
    pub rigids: LPooled<Vec<RigidRef>>,
    pub map: LPooled<AHashMap<usize, Type>>,
}

/// Result of constructing an immutable rigid group from mixed `QuantVar`s.
pub(crate) struct QuantRigidBuilt {
    pub id: RigidGroupId,
    pub vars: LPooled<Vec<Type>>,
    pub map: LPooled<AHashMap<usize, Type>>,
}

impl RigidGroup {
    pub fn id(&self) -> RigidGroupId {
        self.id
    }

    pub fn len(&self) -> usize {
        self.vars.len()
    }

    pub fn is_empty(&self) -> bool {
        self.vars.is_empty()
    }

    /// Build immutable rigid variables from `vars` under one shared
    /// `RigidGroupId`. Acyclic SCCs (including all declared generic bounds)
    /// reference downstream rigids directly as `Type::Rigid` with zero
    /// `Type::Local` indirection; only genuine mutual-cycle SCCs share a
    /// multi-slot `Arc<RigidGroup>` with `Type::Local` back-references.
    pub fn from_tvars(
        vars: &[TVar],
        level_override: Option<Level>,
        declared_here: bool,
        skolem_depth: u32,
    ) -> RigidBuilt {
        let mut addr_to_idx: LPooled<AHashMap<usize, u32>> = LPooled::take();
        let mut unique: LPooled<Vec<TVar>> = LPooled::take();
        let mut qvars: LPooled<Vec<QuantVar>> = LPooled::take();
        for tv in vars {
            let open = tv.open_cell().unwrap_or_else(|| tv.clone());
            let addr = open.cell_addr();
            if let std::collections::hash_map::Entry::Vacant(e) = addr_to_idx.entry(addr)
            {
                let idx = unique.len() as u32;
                e.insert(idx);
                unique.push(open.clone());
                qvars.push(QuantVar::Cell(open));
            }
        }
        let (group_id, rigids, mut out_map) = Self::build_rigids(
            &qvars,
            &addr_to_idx,
            level_override,
            declared_here,
            skolem_depth,
        );
        // Also map original handles if any pointed through a chain to `open`.
        for tv in vars {
            let addr = tv.cell_addr();
            if !out_map.contains_key(&addr)
                && let Some(open) = tv.open_cell()
                && let Some(r) = out_map.get(&open.cell_addr()).cloned()
            {
                out_map.insert(addr, r);
            }
        }
        RigidBuilt { id: group_id, vars: unique, rigids, map: out_map }
    }

    pub(crate) fn from_quant_vars(
        vars: &[QuantVar],
        level_override: Option<Level>,
        declared_here: bool,
        skolem_depth: u32,
    ) -> QuantRigidBuilt {
        let mut addr_to_idx: LPooled<AHashMap<usize, u32>> = LPooled::take();
        let mut qvars: LPooled<Vec<QuantVar>> = LPooled::take();
        let mut out_vars: LPooled<Vec<Type>> = LPooled::take();
        for v in vars {
            let canon = match v {
                QuantVar::Cell(tv) => {
                    QuantVar::Cell(tv.open_cell().unwrap_or_else(|| tv.clone()))
                }
                QuantVar::Scheme(sr) => QuantVar::Scheme(sr.clone()),
            };
            let addr = canon.addr();
            if let std::collections::hash_map::Entry::Vacant(e) = addr_to_idx.entry(addr)
            {
                let idx = qvars.len() as u32;
                e.insert(idx);
                out_vars.push(canon.as_type());
                qvars.push(canon);
            }
        }
        let (group_id, _rigids, mut out_map) = Self::build_rigids(
            &qvars,
            &addr_to_idx,
            level_override,
            declared_here,
            skolem_depth,
        );
        for v in vars {
            if let QuantVar::Cell(tv) = v {
                let addr = tv.cell_addr();
                if !out_map.contains_key(&addr)
                    && let Some(open) = tv.open_cell()
                    && let Some(r) = out_map.get(&open.cell_addr()).cloned()
                {
                    out_map.insert(addr, r);
                }
            }
        }
        QuantRigidBuilt { id: group_id, vars: out_vars, map: out_map }
    }

    fn build_rigids(
        unique: &[QuantVar],
        addr_to_idx: &AHashMap<usize, u32>,
        level_override: Option<Level>,
        declared_here: bool,
        skolem_depth: u32,
    ) -> (RigidGroupId, LPooled<Vec<RigidRef>>, LPooled<AHashMap<usize, Type>>) {
        let n = unique.len();
        let group_id = RigidGroupId::new();
        if n == 0 {
            return (group_id, LPooled::take(), LPooled::take());
        }
        let mut raw: LPooled<Vec<(SmallVec<[Type; 1]>, SmallVec<[Type; 1]>)>> =
            LPooled::take();
        raw.reserve(n);
        let mut adj_start: LPooled<Vec<usize>> = LPooled::take();
        let mut adj_end: LPooled<Vec<usize>> = LPooled::take();
        let mut adj_edges: LPooled<Vec<u32>> = LPooled::take();
        adj_start.reserve(n);
        adj_end.reserve(n);
        let mut dep_seen: PinnedNodeMap<u32> = PinnedNodeMap::new();
        fn collect_deps(
            t: &Type,
            stamp: u32,
            addr_to_idx: &AHashMap<usize, u32>,
            seen: &mut PinnedNodeMap<u32>,
            edges: &mut Vec<u32>,
        ) {
            if t.is_tvar_free() {
                return;
            }
            ensure_sufficient(|| match t {
                Type::TVar(tv) => {
                    let addr = tv.cell_addr();
                    if let Some(&idx) = addr_to_idx.get(&addr) {
                        edges.push(idx);
                        return;
                    }
                    if let Some(open) = tv.open_cell() {
                        if let Some(&idx) = addr_to_idx.get(&open.cell_addr()) {
                            edges.push(idx);
                        }
                        return;
                    }
                    if seen.insert_id(addr, stamp) == Some(stamp) {
                        return;
                    }
                    if let Some(b) = tv.binding() {
                        collect_deps(&b, stamp, addr_to_idx, seen, edges);
                    }
                }
                Type::Scheme(sr) => {
                    if let Some(&idx) = addr_to_idx.get(&sr.slot_addr()) {
                        edges.push(idx);
                        return;
                    }
                    if sr.has_external_vars() {
                        let gaddr = sr.graph.graph_addr();
                        if seen.insert_id(gaddr, stamp) != Some(stamp) {
                            sr.graph.for_each_external(&mut |ext| {
                                collect_deps(ext, stamp, addr_to_idx, seen, edges)
                            });
                        }
                    }
                }
                Type::Rigid(_) | Type::Param(_) | Type::Local(_) => (),
                t => {
                    if seen.insert_part(t, stamp) == Some(stamp) {
                        return;
                    }
                    t.for_each_child(&mut |c| {
                        collect_deps(c, stamp, addr_to_idx, seen, edges)
                    });
                }
            })
        }
        for (i, qv) in unique.iter().enumerate() {
            let above = qv.above();
            let lower = qv.lower();
            let start = adj_edges.len();
            let stamp = i as u32;
            for b in above.iter() {
                collect_deps(b, stamp, addr_to_idx, &mut dep_seen, &mut adj_edges);
            }
            for l in lower.iter() {
                collect_deps(l, stamp, addr_to_idx, &mut dep_seen, &mut adj_edges);
            }
            adj_start.push(start);
            adj_end.push(adj_edges.len());
            raw.push((above, lower));
        }

        // Iterative Tarjan's SCC emits components in reverse topological order.
        // CR claude for claude: [structure/low] This is a second copy of `tarjan_scc`
        // (bounds/fix.rs): the same iterative algorithm, giving the same members and
        // ranges in the same sinks-first order. `on_cycles` in fntyp.rs and `growing`
        // in expansive.rs are a third and a fourth. Move `tarjan_scc` to where all of
        // typ/ can call it and use it in the three places: here with `|v, e|
        // adj_edges[adj_start[v]..adj_end[v]].get(e).map(|&w| w as usize)`, in
        // `on_cycles` with the ranges and self edges giving the flags, and in `growing`
        // with `comp`. Found by reading; not run. (t-bounds-generalize-02)
        let mut index: LPooled<Vec<u32>> = LPooled::take();
        index.resize(n, u32::MAX);
        let mut lowlink: LPooled<Vec<u32>> = LPooled::take();
        lowlink.resize(n, 0);
        let mut on_stack: LPooled<Vec<bool>> = LPooled::take();
        on_stack.resize(n, false);
        let mut tarjan_stack: LPooled<Vec<u32>> = LPooled::take();
        let mut dfs_stack: LPooled<Vec<(u32, usize)>> = LPooled::take();
        let mut scc_nodes: LPooled<Vec<u32>> = LPooled::take();
        scc_nodes.reserve(n);
        let mut scc_ranges: LPooled<Vec<(usize, usize)>> = LPooled::take();
        let mut cur_idx: u32 = 0;
        for start in 0..n {
            if index[start] != u32::MAX {
                continue;
            }
            index[start] = cur_idx;
            lowlink[start] = cur_idx;
            cur_idx += 1;
            tarjan_stack.push(start as u32);
            on_stack[start] = true;
            dfs_stack.push((start as u32, adj_start[start]));
            while let Some((v, ei)) = dfs_stack.last_mut() {
                let v_usize = *v as usize;
                if *ei < adj_end[v_usize] {
                    let w = adj_edges[*ei] as usize;
                    *ei += 1;
                    if index[w] == u32::MAX {
                        index[w] = cur_idx;
                        lowlink[w] = cur_idx;
                        cur_idx += 1;
                        tarjan_stack.push(w as u32);
                        on_stack[w] = true;
                        dfs_stack.push((w as u32, adj_start[w]));
                    } else if on_stack[w] {
                        lowlink[v_usize] = lowlink[v_usize].min(index[w]);
                    }
                } else {
                    let v_done = v_usize;
                    dfs_stack.pop();
                    if let Some(&(parent, _)) = dfs_stack.last() {
                        lowlink[parent as usize] =
                            lowlink[parent as usize].min(lowlink[v_done]);
                    }
                    if lowlink[v_done] == index[v_done] {
                        let start_off = scc_nodes.len();
                        loop {
                            let w = tarjan_stack.pop().unwrap();
                            on_stack[w as usize] = false;
                            scc_nodes.push(w);
                            if w as usize == v_done {
                                break;
                            }
                        }
                        scc_ranges.push((start_off, scc_nodes.len()));
                    }
                }
            }
        }

        let mut out_map: LPooled<AHashMap<usize, Type>> = LPooled::take();
        let mut built_rigids: LPooled<Vec<Option<RigidRef>>> = LPooled::take();
        built_rigids.resize(n, None);
        let mut acyclic_memo = PinnedNodeMap::new();
        let mut acyclic_graphs: LPooled<SchemeRemapMap> = LPooled::take();
        let mut visiting: SmallVec<[usize; 8]> = SmallVec::new();
        for &(s, e) in scc_ranges.iter() {
            let comp = &scc_nodes[s..e];
            let is_cyclic = comp.len() > 1
                || adj_edges[adj_start[comp[0] as usize]..adj_end[comp[0] as usize]]
                    .contains(&comp[0]);
            if !is_cyclic {
                let idx = comp[0] as usize;
                let qv = &unique[idx];
                let (raw_bounds, raw_lower) = &raw[idx];
                let bounds: Box<[Type]> = raw_bounds
                    .iter()
                    .map(|b| {
                        b.replace_cells_memo(
                            &out_map,
                            &mut acyclic_graphs,
                            &mut acyclic_memo,
                            &mut visiting,
                        )
                        .unwrap_or_else(|| b.clone())
                    })
                    .collect();
                let lower: Box<[Type]> = raw_lower
                    .iter()
                    .map(|l| {
                        l.replace_cells_memo(
                            &out_map,
                            &mut acyclic_graphs,
                            &mut acyclic_memo,
                            &mut visiting,
                        )
                        .unwrap_or_else(|| l.clone())
                    })
                    .collect();
                let level = level_override.unwrap_or_else(|| qv.level());
                let group = RigidGroup::alloc(
                    group_id,
                    Box::new([RigidSlot {
                        orig_slot: idx as u32,
                        name: qv.name().clone(),
                        bounds,
                        bounds_has_local: false,
                        lower,
                        lower_has_local: false,
                        level,
                        declared_here,
                        skolem_depth,
                    }]),
                );
                let r = RigidRef { group, idx: 0 };
                out_map.insert(qv.addr(), Type::Rigid(r.clone()));
                built_rigids[idx] = Some(r);
            } else {
                for (local_idx, &u) in comp.iter().enumerate() {
                    out_map.insert(
                        unique[u as usize].addr(),
                        Type::Local(RIGID_LOCAL_BIT | local_idx as u32),
                    );
                }
                let mut scc_memo = PinnedNodeMap::new();
                let mut scc_graphs: LPooled<SchemeRemapMap> = LPooled::take();
                let mut slots: LPooled<Vec<RigidSlot>> = LPooled::take();
                slots.reserve(comp.len());
                for &u in comp.iter() {
                    let idx = u as usize;
                    let qv = &unique[idx];
                    let (raw_bounds, raw_lower) = &raw[idx];
                    let mut bounds_has_local = false;
                    let bounds: Box<[Type]> = raw_bounds
                        .iter()
                        .map(|b| {
                            let out = b
                                .replace_cells_memo(
                                    &out_map,
                                    &mut scc_graphs,
                                    &mut scc_memo,
                                    &mut visiting,
                                )
                                .unwrap_or_else(|| b.clone());
                            bounds_has_local |= has_local(&out);
                            out
                        })
                        .collect();
                    let mut lower_has_local = false;
                    let lower: Box<[Type]> = raw_lower
                        .iter()
                        .map(|l| {
                            let out = l
                                .replace_cells_memo(
                                    &out_map,
                                    &mut scc_graphs,
                                    &mut scc_memo,
                                    &mut visiting,
                                )
                                .unwrap_or_else(|| l.clone());
                            lower_has_local |= has_local(&out);
                            out
                        })
                        .collect();
                    let level = level_override.unwrap_or_else(|| qv.level());
                    slots.push(RigidSlot {
                        orig_slot: u,
                        name: qv.name().clone(),
                        bounds,
                        bounds_has_local,
                        lower,
                        lower_has_local,
                        level,
                        declared_here,
                        skolem_depth,
                    });
                }
                let group = RigidGroup::alloc(group_id, slots.drain(..).collect());
                for (local_idx, &u) in comp.iter().enumerate() {
                    let r = RigidRef { group: group.clone(), idx: local_idx as u32 };
                    out_map.insert(unique[u as usize].addr(), Type::Rigid(r.clone()));
                    built_rigids[u as usize] = Some(r);
                }
            }
        }
        let rigids: LPooled<Vec<RigidRef>> =
            built_rigids.drain(..).map(Option::unwrap).collect();
        (group_id, rigids, out_map)
    }
}

impl RigidRef {
    pub fn single(
        name: ArcStr,
        bounds: impl IntoIterator<Item = Type>,
        lower: impl IntoIterator<Item = Type>,
        level: Level,
        declared_here: bool,
        skolem_depth: u32,
    ) -> Self {
        let bounds: Box<[Type]> = bounds.into_iter().collect();
        let lower: Box<[Type]> = lower.into_iter().collect();
        let bounds_has_local = bounds.iter().any(has_local);
        let lower_has_local = lower.iter().any(has_local);
        let group = RigidGroup::alloc(
            RigidGroupId::new(),
            Box::new([RigidSlot {
                orig_slot: 0,
                name,
                bounds,
                bounds_has_local,
                lower,
                lower_has_local,
                level,
                declared_here,
                skolem_depth,
            }]),
        );
        RigidRef { group, idx: 0 }
    }

    #[inline]
    fn entry(&self) -> &RigidSlot {
        &self.group.vars[self.idx as usize]
    }

    #[inline]
    pub fn id(&self) -> RigidId {
        RigidId(self.group.id, self.entry().orig_slot)
    }

    #[inline]
    pub fn group_id(&self) -> RigidGroupId {
        self.group.id
    }

    #[inline]
    pub fn slot(&self) -> u32 {
        self.entry().orig_slot
    }

    /// Build a standalone `RigidRef` from a single `TVar`'s snapshot.
    pub fn from_tvar(
        tv: &TVar,
        level_override: Option<Level>,
        declared_here: bool,
        skolem_depth: u32,
    ) -> Self {
        let mut built = RigidGroup::from_tvars(
            std::slice::from_ref(tv),
            level_override,
            declared_here,
            skolem_depth,
        );
        built.rigids.pop().unwrap()
    }

    /// Monotonic tagged identity of this rigid variable (`| 5`, never reused
    /// after drop), disjoint from `node_addr` (`0..=4`), `SchemeRef::slot_addr`
    /// (`| 6`), and `TVar::cell_addr` (`| 7`).
    #[inline]
    pub fn slot_addr(&self) -> usize {
        (((self.group.slot_base + self.idx as u64) as usize) << 3) | 5
    }

    #[inline]
    pub(super) fn is_unique(&self) -> bool {
        Arc::is_unique(&self.group)
    }

    #[inline]
    pub fn same_rigid(&self, other: &Self) -> bool {
        self.group.id == other.group.id
            && self.entry().orig_slot == other.entry().orig_slot
    }

    #[inline]
    pub fn name(&self) -> &ArcStr {
        &self.entry().name
    }

    #[inline]
    pub fn level(&self) -> Level {
        self.entry().level
    }

    #[inline]
    pub fn declared_here(&self) -> bool {
        self.entry().declared_here
    }

    #[inline]
    pub fn skolem_depth(&self) -> u32 {
        self.entry().skolem_depth
    }

    #[inline]
    pub fn generated(&self) -> bool {
        self.entry().name.starts_with('_')
    }

    #[inline]
    pub fn unwritten(&self) -> bool {
        let n = self.entry().name.as_str();
        n == "self" || n.starts_with('#')
    }

    #[inline]
    pub fn has_bounds(&self) -> bool {
        !self.entry().bounds.is_empty()
    }

    #[inline]
    pub fn has_lower(&self) -> bool {
        !self.entry().lower.is_empty()
    }

    /// Declared upper bounds of this rigid variable (zero-alloc borrow when no
    /// sibling back-references exist).
    pub fn bounds(&self) -> Cow<'_, [Type]> {
        let e = self.entry();
        if !e.bounds_has_local {
            return Cow::Borrowed(&e.bounds);
        }
        Cow::Owned(e.bounds.iter().map(|t| hydrate_local(t, &self.group)).collect())
    }

    /// Lower bounds carried from skolemizing a scheme variable (empty for
    /// declared formals; zero-alloc borrow when no sibling back-references exist).
    pub fn lower(&self) -> Cow<'_, [Type]> {
        let e = self.entry();
        if !e.lower_has_local {
            return Cow::Borrowed(&e.lower);
        }
        Cow::Owned(e.lower.iter().map(|t| hydrate_local(t, &self.group)).collect())
    }

    /// Whether any upper bound of this rigid variable implies `target`.
    pub(crate) fn conjunct_implies(&self, env: &Env, target: &Type) -> Result<bool> {
        for own in self.bounds().iter() {
            if own.implies(env, target)? {
                return Ok(true);
            }
        }
        Ok(false)
    }

    pub(crate) fn requires(&self, b: Bound) -> bool {
        self.bounds().iter().any(|c| matches!(c, Type::Bound(x) if *x == b))
    }

    pub fn requires_concrete(&self) -> bool {
        self.requires(Bound::Concrete)
    }

    pub(crate) fn requires_data(&self) -> bool {
        self.requires(Bound::Data)
    }

    pub(crate) fn requires_any_data(&self) -> bool {
        self.bounds().iter().any(|c| {
            matches!(
                c,
                Type::Bound(
                    Bound::Data | Bound::PackData | Bound::JsonData | Bound::TomlData
                )
            )
        })
    }

    pub fn may_hold_error(&self, env: &Env) -> Result<bool> {
        Ok(!self.conjunct_implies(env, &Type::Bound(Bound::NoError))?)
    }

    /// The refusal of the bounds `needs` a body needs of this declared
    /// variable, which its own bound does not imply.
    pub(crate) fn undeclared_bound(&self, env: &Env, needs: &[&Type]) -> CompactString {
        format_compact!("{}", super::tvar::UndeclaredBound::new(self, env, needs))
    }

    /// The refusal naming every bound of `needs` the signature of a definition
    /// being checked does not declare for this rigid variable.
    pub fn undeclared_needs(
        &self,
        env: &Env,
        needs: &[Type],
    ) -> Result<Option<CompactString>> {
        if !self.declared_here() {
            return Ok(None);
        }
        let target = self.slot_addr();
        let mut lacking: SmallVec<[&Type; 2]> = SmallVec::new();
        for c in needs {
            if !c.reaches_cell(target) && !self.conjunct_implies(env, c)? {
                lacking.push(c);
            }
        }
        Ok((!lacking.is_empty()).then(|| self.undeclared_bound(env, &lacking)))
    }
}

impl PartialEq for RigidRef {
    fn eq(&self, other: &Self) -> bool {
        self.same_rigid(other)
    }
}

impl Eq for RigidRef {}

impl PartialOrd for RigidRef {
    fn partial_cmp(&self, other: &Self) -> Option<Ordering> {
        Some(self.cmp(other))
    }
}

impl Ord for RigidRef {
    fn cmp(&self, other: &Self) -> Ordering {
        self.id().cmp(&other.id())
    }
}

impl Hash for RigidRef {
    fn hash<H: Hasher>(&self, state: &mut H) {
        self.id().hash(state);
    }
}

impl fmt::Debug for RigidRef {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        let e = self.entry();
        f.debug_struct("RigidRef")
            .field("id", &self.id())
            .field("name", &e.name)
            .field("level", &e.level)
            .field("declared_here", &e.declared_here)
            .field("skolem_depth", &e.skolem_depth)
            .finish()
    }
}

impl fmt::Display for RigidRef {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        super::tvar::fmt_rigid(self, f)
    }
}

#[inline]
fn has_local(t: &Type) -> bool {
    t.type_flags().contains(TypeFlags::RIGID_LOCAL)
}

fn hydrate_local(t: &Type, group: &Arc<RigidGroup>) -> Type {
    if !t.type_flags().contains(TypeFlags::RIGID_LOCAL) {
        return t.clone();
    }
    if let Type::Local(idx) = t
        && *idx & RIGID_LOCAL_BIT != 0
    {
        return Type::Rigid(RigidRef {
            group: group.clone(),
            idx: *idx & !RIGID_LOCAL_BIT,
        });
    }
    fn go(
        t: &Type,
        group: &Arc<RigidGroup>,
        graphs: &mut SchemeRemapMap,
        memo: &mut PinnedNodeMap<Option<Type>>,
    ) -> Option<Type> {
        if !t.type_flags().contains(TypeFlags::RIGID_LOCAL) {
            return None;
        }
        ensure_sufficient(|| match t {
            Type::Local(idx) if *idx & RIGID_LOCAL_BIT != 0 => {
                Some(Type::Rigid(RigidRef {
                    group: group.clone(),
                    idx: *idx & !RIGID_LOCAL_BIT,
                }))
            }
            Type::Scheme(sr) => {
                if let Some(remap) = graphs.get(&sr.graph.id()) {
                    return (!remap.is_identity(&sr.graph))
                        .then(|| Type::Scheme(remap.map_ref(sr)));
                }
                if !sr.graph.external_flags().contains(TypeFlags::RIGID_LOCAL) {
                    return None;
                }
                let mut inner_memo = PinnedNodeMap::new();
                let ng = SchemeGraph::map_types(
                    &sr.graph,
                    &mut |sub, gmap| go(sub, group, gmap, &mut inner_memo),
                    graphs,
                )?;
                Some(Type::Scheme(SchemeRef {
                    graph: ng,
                    slot: sr.slot,
                    name: sr.name.clone(),
                }))
            }
            Type::TVar(_) | Type::Rigid(_) | Type::Param(_) | Type::Local(_) => None,
            t => {
                if let Some(cached) = memo.get_part(t) {
                    return cached.clone();
                }
                let out = t.cow_children(&mut |c| go(c, group, graphs, memo));
                memo.insert_part(t, out.clone());
                out
            }
        })
    }
    go(t, group, &mut LPooled::take(), &mut PinnedNodeMap::new())
        .unwrap_or_else(|| t.clone())
}

/// Collect every open `TVar` cell reachable from `roots` and transitively
/// through their upper bounds (and lower bounds when `include_lower`).
pub fn collect_open_through_bounds(
    roots: &[&Type],
    include_lower: bool,
    out: &mut Vec<TVar>,
) {
    let mut seen: LPooled<AHashSet<usize>> = LPooled::take();
    let mut visited_nodes = PinnedNodeSet::new();
    fn visit(
        t: &Type,
        seen: &mut AHashSet<usize>,
        visited_nodes: &mut PinnedNodeSet,
        out: &mut Vec<TVar>,
    ) {
        if t.is_tvar_free() {
            return;
        }
        ensure_sufficient(|| match t {
            Type::TVar(tv) => {
                let addr = tv.cell_addr();
                if !seen.insert(addr) {
                    return;
                }
                match tv.open_cell() {
                    Some(open) => {
                        let oaddr = open.cell_addr();
                        if oaddr == addr || seen.insert(oaddr) {
                            out.push(open);
                        }
                    }
                    None => {
                        if let Some(b) = tv.binding() {
                            visit(&b, seen, visited_nodes, out);
                        }
                    }
                }
            }
            Type::Scheme(sr) => {
                if sr.has_external_vars()
                    && visited_nodes.insert_id(sr.graph.graph_addr())
                {
                    sr.graph.for_each_external(&mut |ext| {
                        visit(ext, seen, visited_nodes, out)
                    });
                }
            }
            Type::Rigid(_) | Type::Param(_) | Type::Local(_) => (),
            t if !visited_nodes.visit_part(t) => (),
            t => t.for_each_child(&mut |c| visit(c, seen, visited_nodes, out)),
        })
    }
    for root in roots {
        visit(root, &mut seen, &mut visited_nodes, out);
    }
    let mut i = 0;
    while i < out.len() {
        let tv = out[i].clone();
        i += 1;
        for c in tv.cell_above().iter() {
            visit(c, &mut seen, &mut visited_nodes, out);
        }
        if include_lower {
            for l in tv.cell_lower().iter() {
                visit(l, &mut seen, &mut visited_nodes, out);
            }
        }
    }
}

/// Collect every open `TVar` cell and `SchemeRef` reachable from `roots` and
/// transitively through their upper bounds (and lower bounds when `include_lower`).
pub(crate) fn collect_quant_through_bounds(
    roots: &[&Type],
    include_lower: bool,
    out: &mut Vec<QuantVar>,
) {
    let mut seen: LPooled<AHashSet<usize>> = LPooled::take();
    let mut visited_nodes = PinnedNodeSet::new();
    fn visit(
        t: &Type,
        seen: &mut AHashSet<usize>,
        visited_nodes: &mut PinnedNodeSet,
        out: &mut Vec<QuantVar>,
    ) {
        if t.is_tvar_free() {
            return;
        }
        ensure_sufficient(|| match t {
            Type::TVar(tv) => {
                let addr = tv.cell_addr();
                if !seen.insert(addr) {
                    return;
                }
                match tv.open_cell() {
                    Some(open) => {
                        let oaddr = open.cell_addr();
                        if oaddr == addr || seen.insert(oaddr) {
                            out.push(QuantVar::Cell(open));
                        }
                    }
                    None => {
                        if let Some(b) = tv.binding() {
                            visit(&b, seen, visited_nodes, out);
                        }
                    }
                }
            }
            Type::Scheme(sr) => {
                if seen.insert(sr.slot_addr()) {
                    out.push(QuantVar::Scheme(sr.clone()));
                }
            }
            Type::Rigid(_) | Type::Param(_) | Type::Local(_) => (),
            t if !visited_nodes.visit_part(t) => (),
            t => t.for_each_child(&mut |c| visit(c, seen, visited_nodes, out)),
        })
    }
    for root in roots {
        visit(root, &mut seen, &mut visited_nodes, out);
    }
    let mut i = 0;
    while i < out.len() {
        let qv = out[i].clone();
        i += 1;
        for c in qv.above().iter() {
            visit(c, &mut seen, &mut visited_nodes, out);
        }
        if include_lower {
            for l in qv.lower().iter() {
                visit(l, &mut seen, &mut visited_nodes, out);
            }
        }
    }
}

impl Type {
    /// Replace every `TVar` (or `SchemeRef`) whose addr is in `map` with
    /// `map[addr]`. Follows bound `TVar`s and `has_external_vars` schemes only
    /// when needed. Returns `None` if nothing changed.
    pub fn replace_cells(&self, map: &AHashMap<usize, Type>) -> Option<Type> {
        if map.is_empty() || self.is_tvar_free() {
            return None;
        }
        self.replace_cells_memo(
            map,
            &mut LPooled::take(),
            &mut PinnedNodeMap::new(),
            &mut SmallVec::new(),
        )
    }

    pub(crate) fn replace_cells_memo(
        &self,
        map: &AHashMap<usize, Type>,
        graphs: &mut SchemeRemapMap,
        memo: &mut PinnedNodeMap<Option<Type>>,
        visiting: &mut SmallVec<[usize; 8]>,
    ) -> Option<Type> {
        if map.is_empty() || self.is_tvar_free() {
            return None;
        }
        fn go(
            t: &Type,
            map: &AHashMap<usize, Type>,
            graphs: &mut SchemeRemapMap,
            memo: &mut PinnedNodeMap<Option<Type>>,
            visiting: &mut SmallVec<[usize; 8]>,
        ) -> Option<Type> {
            if t.is_tvar_free() {
                return None;
            }
            ensure_sufficient(|| match t {
                Type::TVar(tv) => {
                    let addr = tv.cell_addr();
                    if let Some(r) = map.get(&addr) {
                        return Some(r.clone());
                    }
                    if let Some(open) = tv.open_cell() {
                        if let Some(r) = map.get(&open.cell_addr()) {
                            return Some(r.clone());
                        }
                        return None;
                    }
                    if visiting.contains(&addr) {
                        return None;
                    }
                    if let Some(cached) = memo.get_id(addr) {
                        return cached.clone();
                    }
                    let b = tv.binding()?;
                    visiting.push(addr);
                    let out = go(&b, map, graphs, memo, visiting);
                    visiting.pop();
                    memo.insert_id(addr, out.clone());
                    out
                }
                Type::Scheme(sr) => {
                    if let Some(r) = map.get(&sr.slot_addr()) {
                        return Some(r.clone());
                    }
                    if let Some(remap) = graphs.get(&sr.graph.id()) {
                        return (!remap.is_identity(&sr.graph))
                            .then(|| Type::Scheme(remap.map_ref(sr)));
                    }
                    if !sr.has_external_vars() {
                        return None;
                    }
                    let mut inner_memo = PinnedNodeMap::new();
                    let mut inner_visiting: SmallVec<[usize; 8]> = SmallVec::new();
                    let ng = SchemeGraph::map_types(
                        &sr.graph,
                        &mut |sub, gmap| {
                            go(sub, map, gmap, &mut inner_memo, &mut inner_visiting)
                        },
                        graphs,
                    )?;
                    Some(Type::Scheme(SchemeRef {
                        graph: ng,
                        slot: sr.slot,
                        name: sr.name.clone(),
                    }))
                }
                Type::Rigid(_) | Type::Param(_) | Type::Local(_) => None,
                Type::Fn(ft) => {
                    if let Some(cached) = memo.get_part(t) {
                        return cached.clone();
                    }
                    let out = ft
                        .cow_walk(|c| go(c, map, graphs, memo, visiting))
                        .map(|f| Type::Fn(TypArc::new(f)));
                    memo.insert_part(t, out.clone());
                    out
                }
                t => {
                    if let Some(cached) = memo.get_part(t) {
                        return cached.clone();
                    }
                    let out = t.cow_children(&mut |c| go(c, map, graphs, memo, visiting));
                    memo.insert_part(t, out.clone());
                    out
                }
            })
        }
        go(self, map, graphs, memo, visiting)
    }

    /// Skolemize every free open cell or scheme variable reachable from `self`
    /// (and transitively through bounds/lowers) into one immutable `RigidGroup`,
    /// leaving any `FnType`'s own quantifiers instantiable by `Decided`.
    pub fn skolemize_free(&self, level: Level) -> Type {
        let mut all: LPooled<Vec<QuantVar>> = LPooled::take();
        collect_quant_through_bounds(&[self], true, &mut all);
        if all.is_empty() {
            return self.clone();
        }
        let mut quant_addrs: LPooled<AHashSet<usize>> = LPooled::take();
        let mut quants: LPooled<Vec<QuantVar>> = LPooled::take();
        let mut seen_nodes = PinnedNodeSet::new();
        fn collect_quants(
            t: &Type,
            seen_nodes: &mut PinnedNodeSet,
            quant_addrs: &mut AHashSet<usize>,
            quants: &mut Vec<QuantVar>,
        ) {
            if t.is_tvar_free() {
                return;
            }
            ensure_sufficient(|| match t {
                Type::TVar(tv) => {
                    if let Some(b) = tv.binding()
                        && seen_nodes.insert_id(tv.cell_addr())
                    {
                        collect_quants(&b, seen_nodes, quant_addrs, quants);
                    }
                }
                Type::Rigid(_) | Type::Scheme(_) | Type::Param(_) | Type::Local(_) => (),
                Type::Fn(ft) => {
                    if !seen_nodes.visit_part(t) {
                        return;
                    }
                    if !ft.quantifiers.is_empty() {
                        ft.each_quantifier_var(|_, qv| {
                            let canon = match qv {
                                QuantVar::Cell(tv) => tv.open_cell().map(QuantVar::Cell),
                                QuantVar::Scheme(sr) => {
                                    Some(QuantVar::Scheme(sr.clone()))
                                }
                            };
                            if let Some(c) = canon
                                && quant_addrs.insert(c.addr())
                            {
                                quants.push(c);
                            }
                        });
                    }
                    ft.for_each_type(&mut |c| {
                        collect_quants(c, seen_nodes, quant_addrs, quants)
                    });
                }
                t if !seen_nodes.visit_part(t) => (),
                t => t.for_each_child(&mut |c| {
                    collect_quants(c, seen_nodes, quant_addrs, quants)
                }),
            })
        }
        collect_quants(self, &mut seen_nodes, &mut quant_addrs, &mut quants);
        for qv in all.iter() {
            for c in qv.above().iter() {
                collect_quants(c, &mut seen_nodes, &mut quant_addrs, &mut quants);
            }
            for l in qv.lower().iter() {
                collect_quants(l, &mut seen_nodes, &mut quant_addrs, &mut quants);
            }
        }
        let free: LPooled<Vec<QuantVar>> =
            all.drain(..).filter(|qv| !quant_addrs.contains(&qv.addr())).collect();
        if free.is_empty() {
            return self.clone();
        }
        let mut map = RigidGroup::from_quant_vars(&free, Some(level), false, 0).map;
        if !quants.is_empty() {
            let needs_copy = quants.iter().any(|q| {
                q.above().iter().any(|c| c.replace_cells(&map).is_some())
                    || q.lower().iter().any(|l| l.replace_cells(&map).is_some())
            });
            if needs_copy {
                let mut clones: LPooled<Vec<(QuantVar, TVar)>> = LPooled::take();
                for q in quants.iter() {
                    let fresh = TVar::empty_named(q.name().clone());
                    fresh.set_level(q.level());
                    map.insert(q.addr(), Type::TVar(fresh.clone()));
                    clones.push((q.clone(), fresh));
                }
                for (orig, fresh) in clones.iter() {
                    for c in orig.above().iter() {
                        fresh.add_cell_constraint(
                            c.replace_cells(&map).unwrap_or_else(|| c.clone()),
                        );
                    }
                    for l in orig.lower().iter() {
                        fresh.add_lower(
                            l.replace_cells(&map).unwrap_or_else(|| l.clone()),
                        );
                    }
                }
            }
        }
        self.replace_cells(&map).unwrap_or_else(|| self.clone())
    }

    /// Skolemize every open cell reachable from `self` (and transitively through
    /// bounds/lowers) into one immutable `RigidGroup`.
    pub fn skolemize_open(
        &self,
        level: Level,
    ) -> (Type, Option<(RigidGroupId, LPooled<Vec<TVar>>)>) {
        let (mut ts, group) = Self::skolemize_open_slice(&[self], level);
        (ts.pop().unwrap(), group)
    }

    /// Skolemize every open cell reachable from `roots` (and transitively
    /// through bounds/lowers) into one shared `RigidGroup`.
    pub fn skolemize_open_slice(
        roots: &[&Type],
        level: Level,
    ) -> (SmallVec<[Type; 2]>, Option<(RigidGroupId, LPooled<Vec<TVar>>)>) {
        let mut vars: LPooled<Vec<TVar>> = LPooled::take();
        collect_open_through_bounds(roots, true, &mut vars);
        if vars.is_empty() {
            return (roots.iter().map(|t| (*t).clone()).collect(), None);
        }
        let built = RigidGroup::from_tvars(&vars, Some(level), false, 0);
        let mut graphs: LPooled<SchemeRemapMap> = LPooled::take();
        let mut memo = PinnedNodeMap::new();
        let mut visiting: SmallVec<[usize; 8]> = SmallVec::new();
        let out: SmallVec<[Type; 2]> = roots
            .iter()
            .map(|t| {
                t.replace_cells_memo(&built.map, &mut graphs, &mut memo, &mut visiting)
                    .unwrap_or_else(|| (*t).clone())
            })
            .collect();
        (out, Some((built.id, built.vars)))
    }

    /// Skolemize every open `TVar` and `Type::Scheme` reachable from `self`
    /// (and transitively through bounds/lowers) into one immutable `RigidGroup`.
    pub fn skolemize_quant(
        &self,
        level: Level,
    ) -> (Type, Option<(RigidGroupId, LPooled<Vec<Type>>)>) {
        let (mut ts, group) = Self::skolemize_quant_slice(&[self], level);
        (ts.pop().unwrap(), group)
    }

    /// Skolemize every open `TVar` and `Type::Scheme` reachable from `roots`
    /// (and transitively through bounds/lowers) into one shared `RigidGroup`.
    pub fn skolemize_quant_slice(
        roots: &[&Type],
        level: Level,
    ) -> (SmallVec<[Type; 2]>, Option<(RigidGroupId, LPooled<Vec<Type>>)>) {
        let mut vars: LPooled<Vec<QuantVar>> = LPooled::take();
        collect_quant_through_bounds(roots, true, &mut vars);
        if vars.is_empty() {
            return (roots.iter().map(|t| (*t).clone()).collect(), None);
        }
        let built = RigidGroup::from_quant_vars(&vars, Some(level), false, 0);
        let mut graphs: LPooled<SchemeRemapMap> = LPooled::take();
        let mut memo = PinnedNodeMap::new();
        let mut visiting: SmallVec<[usize; 8]> = SmallVec::new();
        let out: SmallVec<[Type; 2]> = roots
            .iter()
            .map(|t| {
                t.replace_cells_memo(&built.map, &mut graphs, &mut memo, &mut visiting)
                    .unwrap_or_else(|| (*t).clone())
            })
            .collect();
        (out, Some((built.id, built.vars)))
    }

    /// Whether `self` reaches any `Type::Rigid(r)` belonging to `group_id`.
    pub fn has_rigid_group(&self, group_id: RigidGroupId) -> bool {
        self.first_rigid(&|r| r.group_id() == group_id).is_some()
    }

    /// Collect every `RigidRef` reachable from `self` (following bound `TVar`s).
    pub fn collect_rigids(&self, out: &mut Vec<RigidRef>) {
        self.collect_rigids_seen(&mut PinnedNodeSet::new(), &mut LPooled::take(), out);
    }

    /// Collect every `RigidRef` reachable from `self` (following bound `TVar`s),
    /// reusing caller-owned `seen` and `seen_rigids` across multiple roots.
    pub fn collect_rigids_seen(
        &self,
        seen: &mut PinnedNodeSet,
        seen_rigids: &mut AHashSet<RigidId>,
        out: &mut Vec<RigidRef>,
    ) {
        fn go(
            t: &Type,
            seen: &mut PinnedNodeSet,
            seen_rigids: &mut AHashSet<RigidId>,
            out: &mut Vec<RigidRef>,
        ) {
            if t.is_tvar_free() {
                return;
            }
            ensure_sufficient(|| match t {
                Type::Rigid(r) => {
                    if seen_rigids.insert(r.id()) {
                        out.push(r.clone());
                    }
                }
                Type::TVar(tv) => {
                    if seen.insert_id(tv.cell_addr())
                        && let Some(b) = tv.binding()
                    {
                        go(&b, seen, seen_rigids, out);
                    }
                }
                Type::Scheme(sr) => {
                    if sr.has_external_vars() && seen.insert_id(sr.graph.graph_addr()) {
                        sr.graph.for_each_external(&mut |ext| {
                            go(ext, seen, seen_rigids, out)
                        });
                    }
                }
                Type::Param(_) | Type::Local(_) => (),
                t if !seen.visit_part(t) => (),
                t => t.for_each_child(&mut |c| go(c, seen, seen_rigids, out)),
            })
        }
        go(self, seen, seen_rigids, out);
    }

    /// First `RigidRef` reachable from `self` (following bound `TVar`s) satisfying `pred`.
    pub fn first_rigid(&self, pred: &dyn Fn(&RigidRef) -> bool) -> Option<RigidRef> {
        fn go(
            t: &Type,
            pred: &dyn Fn(&RigidRef) -> bool,
            seen: &mut PinnedNodeSet,
        ) -> Option<RigidRef> {
            if t.is_tvar_free() {
                return None;
            }
            ensure_sufficient(|| match t {
                Type::Rigid(r) => pred(r).then(|| r.clone()),
                Type::TVar(tv) => {
                    if seen.insert_id(tv.cell_addr())
                        && let Some(b) = tv.binding()
                    {
                        return go(&b, pred, seen);
                    }
                    None
                }
                Type::Scheme(sr) => {
                    if sr.has_external_vars() && seen.insert_id(sr.graph.graph_addr()) {
                        let mut found = None;
                        sr.graph.for_each_external(&mut |ext| {
                            if found.is_none() {
                                found = go(ext, pred, seen);
                            }
                        });
                        return found;
                    }
                    None
                }
                Type::Param(_) | Type::Local(_) => None,
                t if !seen.visit_part(t) => None,
                t => {
                    let mut found = None;
                    let _ = t.try_for_each_child(&mut |c| match go(c, pred, seen) {
                        Some(r) => {
                            found = Some(r);
                            std::ops::ControlFlow::Break(())
                        }
                        None => std::ops::ControlFlow::Continue(()),
                    });
                    found
                }
            })
        }
        go(self, pred, &mut PinnedNodeSet::new())
    }

    /// Replace every `Type::Rigid(r)` belonging to `group_id` with
    /// `Type::TVar(replacement[r.slot()])`. Returns `None` if nothing changed.
    pub fn unskolemize(
        &self,
        group_id: RigidGroupId,
        replacement: &[TVar],
    ) -> Option<Type> {
        if self.is_tvar_free() {
            return None;
        }
        self.unskolemize_memo(
            group_id,
            replacement,
            &mut LPooled::take(),
            &mut RewriteMemo::new(),
        )
    }

    pub fn unskolemize_memo(
        &self,
        group_id: RigidGroupId,
        replacement: &[TVar],
        graphs: &mut SchemeRemapMap,
        memo: &mut RewriteMemo,
    ) -> Option<Type> {
        self.unskolemize_with(
            group_id,
            &|slot| Type::TVar(replacement[slot].clone()),
            graphs,
            memo,
        )
    }

    pub fn unskolemize_types_cloned(
        &self,
        group_id: RigidGroupId,
        replacement: &[Type],
    ) -> Type {
        if self.is_tvar_free() {
            return self.clone();
        }
        self.unskolemize_with(
            group_id,
            &|slot| replacement[slot].clone(),
            &mut LPooled::take(),
            &mut RewriteMemo::new(),
        )
        .unwrap_or_else(|| self.clone())
    }

    fn unskolemize_with(
        &self,
        group_id: RigidGroupId,
        replace: &dyn Fn(usize) -> Type,
        graphs: &mut SchemeRemapMap,
        memo: &mut RewriteMemo,
    ) -> Option<Type> {
        if self.is_tvar_free() {
            return None;
        }
        fn go(
            t: &Type,
            group_id: RigidGroupId,
            replace: &dyn Fn(usize) -> Type,
            graphs: &mut SchemeRemapMap,
            memo: &mut RewriteMemo,
        ) -> Option<Type> {
            if t.is_tvar_free() {
                return None;
            }
            ensure_sufficient(|| match t {
                Type::Rigid(r) if r.group_id() == group_id => {
                    Some(replace(r.slot() as usize))
                }
                // CR claude for claude: [structure/low] This arm (find the graph in
                // `graphs` and answer by `map_ref`, stop where it has no external
                // variables, make an inner memo, call `SchemeGraph::map_types`, build a
                // `SchemeRef` with the old slot and name) is copied into
                // `replace_cells_memo`, the hydrating walk, `rewrite_type_with_graphs`,
                // the walk in `tvar::type_ops` that opens rigids and `extrude_in`, with
                // variants in `settle` and `normalize`. Keeping the old slot is right
                // only because the lookup came first: `map_types` answers a graph
                // already in the map with its target and drops the offset, so one
                // merged into another at an offset must go through `map_ref`. No copy
                // says so. `resolve_tvars_seen` in `normalize` already leaves the
                // lookup out, and is right only because nothing but `map_types` fills
                // its map; a rewrite over a seal's or a zonk's map that did the same
                // would name another variable's slot. One
                // `SchemeRef::map_external(graphs, f)` holding the lookup, the guard,
                // the call and the new reference leaves each walk a call with its own
                // memo. Found by reading; not run. (x-dup-07)
                Type::Scheme(sr) => {
                    if let Some(remap) = graphs.get(&sr.graph.id()) {
                        return (!remap.is_identity(&sr.graph))
                            .then(|| Type::Scheme(remap.map_ref(sr)));
                    }
                    if !sr.has_external_vars() {
                        return None;
                    }
                    let mut inner_memo = RewriteMemo::new();
                    let ng = SchemeGraph::map_types(
                        &sr.graph,
                        &mut |sub, gmap| {
                            go(sub, group_id, replace, gmap, &mut inner_memo)
                        },
                        graphs,
                    )?;
                    Some(Type::Scheme(SchemeRef {
                        graph: ng,
                        slot: sr.slot,
                        name: sr.name.clone(),
                    }))
                }
                Type::Rigid(_) | Type::TVar(_) | Type::Param(_) | Type::Local(_) => None,
                t => memo.rewrite_node(t, |memo| {
                    t.cow_children(&mut |c| go(c, group_id, replace, graphs, memo))
                }),
            })
        }
        go(self, group_id, replace, graphs, memo)
    }

    /// Replace every `Type::Rigid(r)` in `self` with its corresponding
    /// `Type::TVar(replacement[r.slot()])`, also following through bound `TVar`s
    /// only when needed (returns a `Type` without mutating cells).
    pub fn unskolemize_cloned(
        &self,
        group_id: RigidGroupId,
        replacement: &[TVar],
    ) -> Type {
        self.unskolemize(group_id, replacement).unwrap_or_else(|| self.clone())
    }
}

impl FnType {
    pub fn replace_cells(&self, map: &AHashMap<usize, Type>) -> Option<FnType> {
        if map.is_empty() {
            return None;
        }
        let mut graphs: LPooled<SchemeRemapMap> = LPooled::take();
        let mut memo = PinnedNodeMap::new();
        let mut visiting: SmallVec<[usize; 8]> = SmallVec::new();
        self.cow_walk(|c| {
            c.replace_cells_memo(map, &mut graphs, &mut memo, &mut visiting)
        })
    }

    pub fn unskolemize(
        &self,
        group_id: RigidGroupId,
        replacement: &[TVar],
    ) -> Option<FnType> {
        let mut graphs: LPooled<SchemeRemapMap> = LPooled::take();
        let mut memo = RewriteMemo::new();
        self.unskolemize_memo(group_id, replacement, &mut graphs, &mut memo)
    }

    pub fn unskolemize_memo(
        &self,
        group_id: RigidGroupId,
        replacement: &[TVar],
        graphs: &mut SchemeRemapMap,
        memo: &mut RewriteMemo,
    ) -> Option<FnType> {
        self.cow_walk(|c| c.unskolemize_memo(group_id, replacement, graphs, memo))
    }
}

/// Replace every `Type::Rigid(r)` with `r.group_id() == group_id` inside the
/// `binding`, `above`, and `lower` of every mutable `TVar` cell reachable from
/// `roots` and `extra_cells`.
pub fn unskolemize_reachable_cells(
    roots: &[&Type],
    extra_cells: &[TVar],
    group_id: RigidGroupId,
    replacement: &[TVar],
) {
    let mut graphs: LPooled<SchemeRemapMap> = LPooled::take();
    let mut memo = RewriteMemo::new();
    unskolemize_reachable_cells_memo(
        roots,
        extra_cells,
        group_id,
        replacement,
        &mut graphs,
        &mut memo,
    );
}

pub fn unskolemize_reachable_cells_memo(
    roots: &[&Type],
    extra_cells: &[TVar],
    group_id: RigidGroupId,
    replacement: &[TVar],
    graphs: &mut SchemeRemapMap,
    memo: &mut RewriteMemo,
) {
    rewrite_reachable_cells(
        roots,
        extra_cells,
        |_| false,
        |t| t.unskolemize_memo(group_id, replacement, graphs, memo),
    );
}

/// Rewrite every unsealed `TVar` cell reachable from `roots` and `extra_cells`
/// (through `binding`, `above`, and `lower`) using a sealed scheme's `(map, graphs)`.
pub fn seal_reachable_cells_memo(
    roots: &[&Type],
    extra_cells: &[TVar],
    map: &AHashMap<usize, Type>,
    graphs: &mut SchemeRemapMap,
    memo: &mut RewriteMemo,
) {
    rewrite_reachable_cells(
        roots,
        extra_cells,
        |a| map.contains_key(&a),
        |t| t.seal_with_memo(map, graphs, memo),
    );
}

fn rewrite_reachable_cells(
    roots: &[&Type],
    extra_cells: &[TVar],
    skip_cell: impl Fn(usize) -> bool,
    mut rewrite: impl FnMut(&Type) -> Option<Type>,
) {
    let mut seen_cells: LPooled<AHashSet<usize>> = LPooled::take();
    let mut seen_nodes = PinnedNodeSet::new();
    let mut seen_graphs: LPooled<AHashSet<SchemeGraphId>> = LPooled::take();
    let mut work: LPooled<Vec<TVar>> = LPooled::take();
    let mut to_rewrite: LPooled<Vec<TVar>> = LPooled::take();
    fn collect(
        t: &Type,
        seen_cells: &mut AHashSet<usize>,
        seen_nodes: &mut PinnedNodeSet,
        seen_graphs: &mut AHashSet<SchemeGraphId>,
        work: &mut Vec<TVar>,
    ) {
        if t.is_tvar_free() {
            return;
        }
        ensure_sufficient(|| match t {
            Type::TVar(tv) => {
                if seen_cells.insert(tv.cell_addr()) {
                    work.push(tv.clone());
                }
            }
            Type::Scheme(sr) => {
                if sr.has_external_vars() && seen_graphs.insert(sr.graph.id()) {
                    sr.graph.for_each_external(&mut |ext| {
                        collect(ext, seen_cells, seen_nodes, seen_graphs, work)
                    });
                }
            }
            Type::Rigid(_) | Type::Param(_) | Type::Local(_) => (),
            t if !seen_nodes.visit_part(t) => (),
            t => t.for_each_child(&mut |c| {
                collect(c, seen_cells, seen_nodes, seen_graphs, work)
            }),
        })
    }
    for r in roots {
        collect(r, &mut seen_cells, &mut seen_nodes, &mut seen_graphs, &mut work);
    }
    for tv in extra_cells {
        if seen_cells.insert(tv.cell_addr()) {
            work.push(tv.clone());
        }
    }
    // Collect every reachable cell before mutating any binding/bound so no
    // `Arc` drops while `seen_nodes` is populated.
    while let Some(tv) = work.pop() {
        if skip_cell(tv.cell_addr()) {
            continue;
        }
        tv.peek(|c| {
            if let Some(b) = &c.binding {
                collect(b, &mut seen_cells, &mut seen_nodes, &mut seen_graphs, &mut work);
            }
            for b in c.above.all().iter() {
                collect(b, &mut seen_cells, &mut seen_nodes, &mut seen_graphs, &mut work);
            }
            for l in c.lower.iter() {
                collect(l, &mut seen_cells, &mut seen_nodes, &mut seen_graphs, &mut work);
            }
        });
        to_rewrite.push(tv);
    }
    let mut bumped_ground = false;
    for tv in to_rewrite.drain(..) {
        let update = tv.peek(|c| {
            let above = c.above.all();
            let new_binding = c.binding.as_ref().and_then(&mut rewrite);
            let mut new_above: Option<SmallVec<[Type; 2]>> = None;
            for (i, b) in above.iter().enumerate() {
                if let Some(u) = rewrite(b) {
                    let v = new_above.get_or_insert_with(|| SmallVec::from(&above[..i]));
                    v.push(u);
                } else if let Some(v) = &mut new_above {
                    v.push(b.clone());
                }
            }
            let mut new_lower: Option<SmallVec<[Type; 1]>> = None;
            for (i, l) in c.lower.iter().enumerate() {
                if let Some(u) = rewrite(l) {
                    let v =
                        new_lower.get_or_insert_with(|| SmallVec::from(&c.lower[..i]));
                    v.push(u);
                } else if let Some(v) = &mut new_lower {
                    v.push(l.clone());
                }
            }
            if new_binding.is_some() || new_above.is_some() || new_lower.is_some() {
                Some((c.binding.is_some(), new_binding, new_above, new_lower))
            } else {
                None
            }
        });
        if let Some((had_binding, new_binding, new_above, new_lower)) = update {
            if had_binding && !bumped_ground {
                super::tvar::bump_ground_epoch();
                bumped_ground = true;
            }
            let _ = tv.try_write(|c| {
                if let Some(b) = new_binding {
                    c.set_binding(Some(b));
                }
                if let Some(a) = new_above {
                    c.above.replace_all(a);
                }
                if let Some(l) = new_lower {
                    c.lower = l;
                }
            });
        }
    }
}
