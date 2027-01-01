//! DAG-memoized zonking: eliminates bound `Type::TVar` cells after `bounds::end`
//! (and input-end settlement), and pure non-mutating row application for
//! `typecheck0_instance`.

use super::{
    DefaultType, FnArgKind, FnArgType, FnType, MapType, NodeKey, PinnedNodeSet,
    PinnedPairMap, SchemeGraph, SchemeGraphId, SchemeRemap, SchemeRemapMap, Settled,
    Type, TypeRef,
};
use crate::{TypArc, TypSlice, TypeFlags, stack::ensure_sufficient};
use ahash::{AHashMap, AHashSet};
use poolshark::local::LPooled;
use smallvec::SmallVec;
use std::{mem, ops::ControlFlow};
use triomphe::Arc;

/// DAG-memoized rewrite state for passes (`seal_with_memo`, `unskolemize_memo`)
/// that may overwrite source bindings or fields in place. Composite entries are
/// keyed by `part_key()` and pin their source `Type` so freed allocations cannot
/// be recycled at the same address (ABA) during a pass.
pub struct RewriteMemo {
    cells: LPooled<AHashMap<usize, Option<Type>>>,
    nodes: LPooled<AHashMap<NodeKey, Option<Type>>>,
    pinned: LPooled<Vec<Type>>,
    visiting: SmallVec<[usize; 8]>,
    cycle_to: usize,
}

impl Default for RewriteMemo {
    fn default() -> Self {
        Self::new()
    }
}

impl RewriteMemo {
    pub fn new() -> Self {
        Self {
            cells: LPooled::take(),
            nodes: LPooled::take(),
            pinned: LPooled::take(),
            visiting: SmallVec::new(),
            cycle_to: usize::MAX,
        }
    }

    pub(super) fn rewrite_cell(
        &mut self,
        addr: usize,
        f: impl FnOnce(&mut Self) -> Option<Type>,
    ) -> Option<Type> {
        if let Some(pos) = self.visiting.iter().position(|&v| v == addr) {
            self.cycle_to = self.cycle_to.min(pos);
            return None;
        }
        if let Some(cached) = self.cells.get(&addr) {
            return cached.clone();
        }
        let my_depth = self.visiting.len();
        let prev = mem::replace(&mut self.cycle_to, usize::MAX);
        self.visiting.push(addr);
        let out = f(self);
        self.visiting.pop();
        let child_cycle = self.cycle_to;
        self.cycle_to = prev.min(child_cycle);
        if child_cycle >= my_depth {
            self.cells.insert(addr, out.clone());
        }
        out
    }

    pub(super) fn rewrite_node(
        &mut self,
        t: &Type,
        f: impl FnOnce(&mut Self) -> Option<Type>,
    ) -> Option<Type> {
        let key = t.part_key();
        if let Some(k) = key
            && let Some(cached) = self.nodes.get(&k)
        {
            return cached.clone();
        }
        let my_depth = self.visiting.len();
        let prev = mem::replace(&mut self.cycle_to, usize::MAX);
        let out = f(self);
        let child_cycle = self.cycle_to;
        self.cycle_to = prev.min(child_cycle);
        if child_cycle >= my_depth
            && let Some(k) = key
        {
            self.pinned.push(t.clone());
            self.nodes.insert(k, out.clone());
        }
        out
    }
}

/// DAG-memoized state shared across a zonk pass over a node tree, env, and
/// definition tables.
pub struct ZonkMemo {
    cells: LPooled<AHashMap<usize, Option<Type>>>,
    nodes: LPooled<AHashMap<NodeKey, (Option<Type>, bool)>>,
    schemes: LPooled<SchemeRemapMap>,
    /// Graphs cached in `schemes` whose zonk walk encountered an unbound cell.
    unbound_schemes: LPooled<AHashSet<SchemeGraphId>>,
    /// Pin source allocations whose raw addresses are keyed in `nodes`/`schemes`
    /// so pointer reuse (ABA) cannot collide within one zonk pass.
    pinned_types: LPooled<Vec<Type>>,
    pinned_graphs: LPooled<Vec<Arc<SchemeGraph>>>,
    /// Graphs whose zonk hit a cycle back to an enclosing graph frame; merged
    /// together into one acyclic `SchemeGraph` when the cycle root returns.
    cyclic_graphs: SmallVec<[Arc<SchemeGraph>; 2]>,
    /// Active recursion frames (cell addrs end in `0b111`, scheme graph ptrs in `0b001`).
    visiting: SmallVec<[usize; 8]>,
    /// Shallowest `visiting` index hit by a cycle during the current frame, or
    /// `usize::MAX` if no cycle was hit. Results tainted by an outer frame are
    /// not cached so later visits see the finalized remap.
    cycle_to: usize,
    unbound_seen: u64,
    at_input_end: bool,
    settled: bool,
    detach_unbound: bool,
    break_cycles: bool,
}

impl Default for ZonkMemo {
    fn default() -> Self {
        Self::new()
    }
}

impl ZonkMemo {
    pub fn new() -> Self {
        Self {
            cells: LPooled::take(),
            nodes: LPooled::take(),
            schemes: LPooled::take(),
            unbound_schemes: LPooled::take(),
            pinned_types: LPooled::take(),
            pinned_graphs: LPooled::take(),
            cyclic_graphs: SmallVec::new(),
            visiting: SmallVec::new(),
            cycle_to: usize::MAX,
            unbound_seen: 0,
            at_input_end: false,
            settled: false,
            detach_unbound: false,
            break_cycles: false,
        }
    }

    /// Zonk while also closing provisional `Settled` / `Bottom` bindings at
    /// the end of a top-level input.
    pub fn input_end() -> Self {
        Self { at_input_end: true, ..Self::new() }
    }

    /// Final zonk after `settle_input` has bound every remaining input-level
    /// variable, so no referenced `SchemeGraph` can be remapped further.
    pub fn settled() -> Self {
        Self { at_input_end: true, settled: true, ..Self::new() }
    }

    /// Zonk for partial/failed environments (e.g. LSP error recovery),
    /// replacing any remaining unbound cells with detached `Settled` values so
    /// no live solver cell escapes past the check.
    pub fn detach() -> Self {
        Self { at_input_end: true, detach_unbound: true, ..Self::new() }
    }

    /// Zonk used when closing a `CellScope`: collapses bound cell chains and
    /// breaks any remaining cycle so closed cells cannot retain reference cycles.
    pub(crate) fn for_close() -> Self {
        Self { break_cycles: true, ..Self::new() }
    }

    /// Whether this memo is an input-end zonk (`input_end()`, not `detach()` or
    /// `for_close()`), so a walk that observes no changes and no unbound cells
    /// leaves the walked structure permanently free of bound cells and
    /// provisional `Settled` values.
    pub fn is_final(&self) -> bool {
        self.at_input_end && !self.detach_unbound && !self.break_cycles
    }

    /// Whether input-end settlement has already completed before this pass.
    pub fn is_settled(&self) -> bool {
        self.settled && self.is_final()
    }

    /// Monotonic count of unbound cells encountered without detaching during
    /// this pass.
    pub fn unbound_seen(&self) -> u64 {
        self.unbound_seen
    }

    /// Zonk `binding` for the cell at `cell_addr` when closing its scope.
    /// Returns `None` if `binding` reaches back into a cycle (clearing the
    /// cell's binding to break the cycle).
    pub(crate) fn zonk_for_close(
        &mut self,
        cell_addr: usize,
        binding: &Type,
    ) -> Option<Type> {
        let prev = mem::replace(&mut self.cycle_to, usize::MAX);
        self.visiting.push(cell_addr);
        let z = self.zonk_type(binding);
        self.visiting.pop();
        let hit_cycle = self.cycle_to != usize::MAX;
        self.cycle_to = prev;
        if hit_cycle { None } else { Some(z.unwrap_or_else(|| binding.clone())) }
    }

    /// Id of the zonked graph if `gid` was remapped by this memo.
    pub fn remapped_graph_id(&self, gid: SchemeGraphId) -> Option<SchemeGraphId> {
        let remap = self.schemes.get(&gid)?;
        (!remap.is_identity_key(gid)).then(|| remap.graph.id())
    }

    /// If `addr` is a `SchemeGraph::slot_addr` from a graph remapped during
    /// this zonk pass, return its remapped `SchemeGraph::slot_addr`.
    pub fn remap_slot_addr(&self, addr: usize) -> Option<usize> {
        super::scheme::remap_slot_addr(&self.schemes, addr)
    }

    /// Forward `types` entries keyed by old `SchemeGraph::slot_addr` to the
    /// corresponding zonked `SchemeGraph::slot_addr` for every graph remapped
    /// during this zonk pass.
    pub fn forward_slot_types(&self, types: &mut AHashMap<usize, Type>) -> bool {
        let mut added = false;
        for old in self.pinned_graphs.iter() {
            let Some(remap) = self.schemes.get(&old.id()) else { continue };
            if remap.is_identity(old) {
                continue;
            }
            for i in 0..old.len() as u32 {
                if let Some(t) = types.get(&old.slot_addr(i)).cloned()
                    && let Some(ns) = remap.try_map_slot(i)
                {
                    types.entry(remap.graph.slot_addr(ns)).or_insert_with(|| {
                        added = true;
                        t
                    });
                }
            }
        }
        added
    }

    /// Copy-on-write counterpart to [`Self::forward_slot_types`]: clones `src`
    /// into `dst` only when a remapped slot address actually needs forwarding.
    pub fn forward_slot_types_cow(
        &self,
        src: &AHashMap<usize, Type>,
        dst: &mut Option<AHashMap<usize, Type>>,
    ) {
        if self.pinned_graphs.is_empty()
            || (src.is_empty() && dst.as_ref().is_none_or(|d| d.is_empty()))
        {
            return;
        }
        for old in self.pinned_graphs.iter() {
            let Some(remap) = self.schemes.get(&old.id()) else { continue };
            if remap.is_identity(old) {
                continue;
            }
            for i in 0..old.len() as u32 {
                let Some(ns) = remap.try_map_slot(i) else { continue };
                let from = old.slot_addr(i);
                let to = remap.graph.slot_addr(ns);
                let cur = dst.as_ref().unwrap_or(src);
                if let Some(t) = cur.get(&from)
                    && !cur.contains_key(&to)
                {
                    let t = t.clone();
                    dst.get_or_insert_with(|| src.clone()).insert(to, t);
                }
            }
        }
    }

    /// Zonk external types inside `graph`, returning its `SchemeRemap` when it
    /// changed (including offset when mutually cyclic graphs are merged).
    pub fn zonk_scheme_remap(&mut self, graph: &Arc<SchemeGraph>) -> Option<SchemeRemap> {
        let wanted = match self.at_input_end {
            true => TypeFlags::TVAR | TypeFlags::SCHEME | TypeFlags::SETTLED,
            false => TypeFlags::TVAR | TypeFlags::SCHEME,
        };
        if !graph.external_flags().intersects(wanted) {
            return None;
        }
        let gid = graph.id();
        if let Some(remap) = self.schemes.get(&gid) {
            self.unbound_seen += u64::from(self.unbound_schemes.contains(&gid));
            return (!remap.is_identity(graph)).then(|| remap.clone());
        }
        let frame = ((gid.inner() as usize) << 3) | 1;
        if let Some(pos) = self.visiting.iter().position(|&f| f == frame) {
            self.cycle_to = self.cycle_to.min(pos);
            return None;
        }
        let prev_visiting = mem::take(&mut self.visiting);
        let mut graph_orig: SmallVec<[usize; 4]> = SmallVec::new();
        for (i, &f) in prev_visiting.iter().enumerate() {
            if f & 7 == 1 || self.break_cycles {
                self.visiting.push(f);
                graph_orig.push(i);
            }
        }
        let my_depth = self.visiting.len();
        let prev = mem::replace(&mut self.cycle_to, usize::MAX);
        let cyclic_mark = self.cyclic_graphs.len();
        let before_unbound = self.unbound_seen;
        self.visiting.push(frame);
        let mut schemes = mem::take(&mut self.schemes);
        let ng = SchemeGraph::map_types(
            graph,
            &mut |ext, s| {
                mem::swap(&mut *self.schemes, s);
                let out = self.zonk_type(ext);
                mem::swap(&mut *self.schemes, s);
                out
            },
            &mut schemes,
        );
        self.schemes = schemes;
        let child_cycle = self.cycle_to;
        if child_cycle < my_depth {
            self.schemes.remove(&gid);
            self.unbound_schemes.remove(&gid);
            if !self.cyclic_graphs[cyclic_mark..].iter().any(|g| g.id() == gid) {
                self.cyclic_graphs.push(graph.clone());
            }
            self.visiting = prev_visiting;
            self.cycle_to = prev.min(graph_orig[child_cycle]);
            return None;
        }
        if self.cyclic_graphs.len() > cyclic_mark {
            let mut members: SmallVec<[Arc<SchemeGraph>; 4]> = SmallVec::new();
            members.push(graph.clone());
            for g in self.cyclic_graphs.drain(cyclic_mark..) {
                if !members.iter().any(|m| m.id() == g.id()) {
                    members.push(g);
                }
            }
            let (combined, group_unbound) = loop {
                for m in members.iter() {
                    self.schemes.remove(&m.id());
                    self.unbound_schemes.remove(&m.id());
                }
                self.visiting.truncate(my_depth);
                for m in members.iter() {
                    self.visiting.push(((m.id().inner() as usize) << 3) | 1);
                }
                self.cycle_to = usize::MAX;
                let loop_before_unbound = self.unbound_seen;
                let mut schemes = mem::take(&mut self.schemes);
                let combined = SchemeGraph::map_group(
                    &members,
                    &mut |ext, s| {
                        mem::swap(&mut *self.schemes, s);
                        let out = self.zonk_type(ext);
                        mem::swap(&mut *self.schemes, s);
                        out
                    },
                    &mut schemes,
                );
                self.schemes = schemes;
                let loop_cycle = self.cycle_to;
                if loop_cycle < my_depth {
                    for m in members.iter() {
                        self.schemes.remove(&m.id());
                        self.unbound_schemes.remove(&m.id());
                        if !self.cyclic_graphs[cyclic_mark..]
                            .iter()
                            .any(|g| g.id() == m.id())
                        {
                            self.cyclic_graphs.push(m.clone());
                        }
                    }
                    self.visiting = prev_visiting;
                    self.cycle_to = prev.min(graph_orig[loop_cycle]);
                    return None;
                }
                let mut grew = false;
                for g in self.cyclic_graphs.drain(cyclic_mark..) {
                    if !members.iter().any(|m| m.id() == g.id()) {
                        members.push(g);
                        grew = true;
                    }
                }
                if !grew {
                    break (combined, self.unbound_seen > loop_before_unbound);
                }
            };
            self.visiting = prev_visiting;
            self.cycle_to = prev;
            let ret = SchemeRemap::from_graph(graph, combined, 0);
            for m in members {
                if group_unbound {
                    self.unbound_schemes.insert(m.id());
                }
                self.pinned_graphs.push(m);
            }
            return Some(ret);
        }
        self.visiting = prev_visiting;
        if self.schemes.contains_key(&gid) {
            if self.unbound_seen > before_unbound {
                self.unbound_schemes.insert(gid);
            }
            self.pinned_graphs.push(graph.clone());
        }
        self.cycle_to = prev;
        ng.map(|g| SchemeRemap::from_graph(graph, g, 0))
    }

    // XCR claude for claude: [perf/medium] A part that holds an unbound cell and does
    // not change is no longer kept in `nodes`, so a shared type over one undecided
    // variable is walked once an occurrence, exponential in its depth: 24 levels of
    // `(t, t)` take 599 ms, where a55678702 takes 0.004 ms. Real types reach this: 440
    // uncached parts in the compiler's lib and rt tests and the TUI's, all small. None
    // of twelve programs written to share a type got slow under `--check` or
    // `--expand`. `zonk_scheme_remap` drops its entry from `schemes` for the same
    // reason, so a graph is walked again at each reference. Fix: keep the part with
    // whether it holds an unbound cell, and count that in `unbound_seen` at a hit, so
    // the clean flags still see it. design/review-2027-01-01/repro/callable-fixes.patch
    // does that for `nodes`, not for `schemes`; the graphix-types tests and the
    // compiler's lib and rt tests pass with it, the full gate was not run. probe:
    // design/review-2027-01-01/repro/callable-02-zonk-shared.rs (callable-02)
    // 2027-01-01 gemini: Cached `(Option<Type>, bool)` in `ZonkMemo::nodes` and added
    // `ZonkMemo::unbound_schemes` alongside `ZonkMemo::schemes` so unchanged parts and
    // `SchemeGraph`s holding unbound cells stay cached while hits still increment
    // `unbound_seen`. Regression tests:
    // `typ::zonk::test::zonk_shared_type_dag_over_unbound_tvar_caches_and_preserves_unbound_seen`
    // and
    // `typ::zonk::test::zonk_shared_scheme_dag_over_unbound_tvar_caches_and_preserves_unbound_seen`.
    pub fn zonk_type(&mut self, t: &Type) -> Option<Type> {
        if t.is_tvar_free() {
            return None;
        }
        ensure_sufficient(|| match t {
            Type::TVar(tv) => {
                let addr = tv.cell_addr();
                if let Some(cached) = self.cells.get(&addr) {
                    return cached.clone();
                }
                let frame = addr;
                if let Some(pos) = self.visiting.iter().position(|&f| f == frame) {
                    self.cycle_to = self.cycle_to.min(pos);
                    return self.break_cycles.then_some(Type::Bottom);
                }
                let b = tv.binding();
                if b.is_none() && !self.detach_unbound {
                    self.unbound_seen += 1;
                    return None;
                }
                let my_depth = self.visiting.len();
                let prev = mem::replace(&mut self.cycle_to, usize::MAX);
                self.visiting.push(frame);
                let out = match b {
                    Some(b) if self.at_input_end && matches!(b, Type::Bottom) => {
                        let above: SmallVec<[Type; 1]> = tv
                            .cell_above()
                            .iter()
                            .map(|a| self.zonk_type(a).unwrap_or_else(|| a.clone()))
                            .collect();
                        Type::Settled(Settled::bottom(tv.name.clone(), above))
                    }
                    Some(b) => self.zonk_type(&b).unwrap_or(b),
                    None => {
                        let above: SmallVec<[Type; 1]> = tv
                            .cell_above()
                            .iter()
                            .map(|a| self.zonk_type(a).unwrap_or_else(|| a.clone()))
                            .collect();
                        Type::Settled(Settled::bottom(tv.name.clone(), above))
                    }
                };
                self.visiting.pop();
                let child_cycle = self.cycle_to;
                self.cycle_to = prev.min(child_cycle);
                if child_cycle >= my_depth {
                    self.cells.insert(addr, Some(out.clone()));
                }
                Some(out)
            }
            Type::Settled(s) => {
                let ntyp = self.zonk_type(&s.typ);
                let mut nabove: Option<SmallVec<[Type; 2]>> = None;
                for (i, a) in s.above.iter().enumerate() {
                    if let Some(na) = self.zonk_type(a) {
                        let v =
                            nabove.get_or_insert_with(|| SmallVec::from(&s.above[..i]));
                        v.push(na);
                    } else if let Some(v) = &mut nabove {
                        v.push(a.clone());
                    }
                }
                let flip_end = self.at_input_end && !s.at_input_end;
                if ntyp.is_some() || nabove.is_some() || flip_end {
                    Some(Type::Settled(Settled::with_parts(
                        s.id,
                        s.name.clone(),
                        ntyp.unwrap_or_else(|| s.typ.clone()),
                        nabove
                            .map(|v| v.into_iter().collect())
                            .unwrap_or_else(|| s.above.clone()),
                        s.demanded,
                        s.at_input_end || self.at_input_end,
                    )))
                } else {
                    None
                }
            }
            Type::Scheme(sr) => self
                .zonk_scheme_remap(sr.graph())
                .map(|remap| Type::Scheme(remap.map_ref(sr))),
            Type::Rigid(_) | Type::Param(_) | Type::Local(_) => None,
            t => {
                if let Some(key) = t.part_key()
                    && let Some((cached, unbound)) = self.nodes.get(&key)
                {
                    self.unbound_seen += u64::from(*unbound);
                    return cached.clone();
                }
                let my_depth = self.visiting.len();
                let prev = mem::replace(&mut self.cycle_to, usize::MAX);
                let before_unbound = self.unbound_seen;
                let out = t.cow_children(&mut |c| self.zonk_type(c));
                let child_cycle = self.cycle_to;
                self.cycle_to = prev.min(child_cycle);
                if child_cycle >= my_depth
                    && let Some(key) = t.part_key()
                {
                    let unbound = self.unbound_seen > before_unbound;
                    self.pinned_types.push(t.clone());
                    self.nodes.insert(key, (out.clone(), unbound));
                }
                out
            }
        })
    }

    pub fn zonk_fntype(&mut self, ft: &FnType) -> Option<FnType> {
        ft.cow_walk(|t| self.zonk_type(t))
    }

    pub fn zonk_in_place(&mut self, t: &mut Type) -> bool {
        if let Some(z) = self.zonk_type(t) {
            *t = z;
            true
        } else {
            false
        }
    }
}

impl Type {
    /// Zonk `self` in place using `memo`, returning whether it changed.
    pub fn zonk(&mut self, memo: &mut ZonkMemo) -> bool {
        memo.zonk_in_place(self)
    }

    /// Return the zonked form of `self`, or `None` if nothing changed.
    pub fn zonk_with(&self, memo: &mut ZonkMemo) -> Option<Type> {
        memo.zonk_type(self)
    }

    /// Whether any `Type::TVar` node is reachable from `self` (including inside
    /// `Type::Scheme` external variables and `Type::Settled`). O(1).
    #[inline]
    pub fn has_tvar(&self) -> bool {
        self.type_flags().contains(TypeFlags::TVAR)
    }

    /// The first `Type::TVar` node reachable from `self` (including inside
    /// `Type::Scheme` external variables and `Type::Settled`), if any.
    pub fn first_tvar(&self) -> Option<Type> {
        if !self.type_flags().contains(TypeFlags::TVAR) {
            return None;
        }
        fn go(t: &Type, seen: &mut PinnedNodeSet) -> Option<Type> {
            if !t.type_flags().contains(TypeFlags::TVAR) {
                return None;
            }
            ensure_sufficient(|| match t {
                Type::TVar(_) => Some(t.clone()),
                Type::Scheme(sr) => {
                    if !sr.has_external_vars() {
                        return None;
                    }
                    if !seen.insert_id(sr.graph().graph_addr()) {
                        return None;
                    }
                    let mut found = None;
                    sr.graph().for_each_external(&mut |ext| {
                        if found.is_none() {
                            found = go(ext, seen);
                        }
                    });
                    found
                }
                Type::Settled(s) => {
                    if !seen.visit_node(t) {
                        return None;
                    }
                    go(&s.typ, seen).or_else(|| s.above.iter().find_map(|a| go(a, seen)))
                }
                Type::Rigid(_) | Type::Param(_) | Type::Local(_) => None,
                t => {
                    if !seen.visit_part(t) {
                        return None;
                    }
                    match t.try_for_each_child(&mut |c| match go(c, seen) {
                        Some(v) => ControlFlow::Break(v),
                        None => ControlFlow::Continue(()),
                    }) {
                        ControlFlow::Break(v) => Some(v),
                        ControlFlow::Continue(()) => None,
                    }
                }
            })
        }
        go(self, &mut PinnedNodeSet::new())
    }

    /// Non-mutating counterpart to `take_row`: fill every unbound `Type::TVar`
    /// slot in `self` with its matching subtree from `row`, preserving concrete
    /// parts of `self` and adopting any resolved `TypeRef` targets from `row`.
    /// Copy-on-write: allocates nothing when no unbound slot is filled.
    /// Returns `None` when an unbound slot in `self` found no matching subtree
    /// in `row`.
    pub fn apply_row(&self, row: &Type) -> Option<Type> {
        let mut seen = PinnedPairMap::new();
        match apply_row_at(self, row, &mut seen) {
            ApplyRow::Fail => None,
            ApplyRow::Same => Some(self.clone()),
            ApplyRow::Changed(t) => Some(t),
        }
    }
}

impl FnType {
    /// Return the zonked form of `self`, or `None` if nothing changed.
    pub fn zonk_with(&self, memo: &mut ZonkMemo) -> Option<FnType> {
        memo.zonk_fntype(self)
    }
}

#[derive(Clone)]
enum ApplyRow {
    Fail,
    Same,
    Changed(Type),
}

fn apply_row_at(this: &Type, row: &Type, seen: &mut PinnedPairMap<ApplyRow>) -> ApplyRow {
    match this {
        Type::Bottom
        | Type::Any
        | Type::Primitive(_)
        | Type::Bound(_)
        | Type::Param(_)
        | Type::Rigid(_)
        | Type::Scheme(_)
        | Type::Local(_)
        | Type::Hole => return ApplyRow::Same,
        Type::Ref(a) if a.params.is_empty() && a.resolved.get().is_some() => {
            return ApplyRow::Same;
        }
        _ => (),
    }
    ensure_sufficient(|| {
        if let Some(cached) = seen.get_parts(this, row) {
            return cached.clone();
        }
        let res = apply_row_inner(this, row, seen);
        seen.insert_parts(this, row, res.clone());
        res
    })
}

enum SliceRow {
    Fail,
    Same,
    Changed(TypSlice<Type>),
}

fn apply_row_slice(
    a: &[Type],
    b: &[Type],
    seen: &mut PinnedPairMap<ApplyRow>,
) -> SliceRow {
    if a.len() != b.len() {
        return match a.iter().all(|t| !t.has_unbound()) {
            true => SliceRow::Same,
            false => SliceRow::Fail,
        };
    }
    let mut out: Option<LPooled<Vec<Type>>> = None;
    for (i, (x, y)) in a.iter().zip(b.iter()).enumerate() {
        match apply_row_at(x, y, seen) {
            ApplyRow::Fail => return SliceRow::Fail,
            ApplyRow::Same => {
                if let Some(v) = &mut out {
                    v.push(x.clone());
                }
            }
            ApplyRow::Changed(nt) => {
                let v = out.get_or_insert_with(|| {
                    let mut v: LPooled<Vec<Type>> = LPooled::take();
                    v.reserve(a.len());
                    v.extend(a[..i].iter().cloned());
                    v
                });
                v.push(nt);
            }
        }
    }
    match out {
        None => SliceRow::Same,
        Some(mut v) => SliceRow::Changed(TypSlice::from_iter(v.drain(..))),
    }
}

fn apply_row_inner(
    this: &Type,
    row: &Type,
    seen: &mut PinnedPairMap<ApplyRow>,
) -> ApplyRow {
    let fallback = |t: &Type| match t.has_unbound() {
        true => ApplyRow::Fail,
        false => ApplyRow::Same,
    };
    match (this, row) {
        (Type::TVar(tv), row) => match tv.binding() {
            Some(b) => match apply_row_at(&b, row, seen) {
                ApplyRow::Fail => ApplyRow::Fail,
                ApplyRow::Same => ApplyRow::Same,
                ApplyRow::Changed(t) => ApplyRow::Changed(t),
            },
            None => ApplyRow::Changed(row.clone()),
        },
        (Type::Settled(s), row) => match apply_row_at(&s.typ, row, seen) {
            ApplyRow::Fail => ApplyRow::Fail,
            ApplyRow::Same => ApplyRow::Same,
            ApplyRow::Changed(t) => ApplyRow::Changed(t),
        },
        (t, Type::Settled(s)) => apply_row_at(t, &s.typ, seen),
        (t, Type::Scheme(sr)) => match &sr.lower()[..] {
            [lower] => apply_row_at(t, lower, seen),
            _ => fallback(t),
        },
        (t, Type::TVar(r)) => match r.binding() {
            Some(b) => apply_row_at(t, &b, seen),
            None => match &r.cell_lower()[..] {
                [lower] => apply_row_at(t, lower, seen),
                _ => fallback(t),
            },
        },
        (Type::App(c, x), Type::App(d, y)) => {
            match (apply_row_at(c, d, seen), apply_row_at(x, y, seen)) {
                (ApplyRow::Fail, _) | (_, ApplyRow::Fail) => ApplyRow::Fail,
                (ApplyRow::Same, ApplyRow::Same) => ApplyRow::Same,
                (nc, nx) => {
                    let c = match nc {
                        ApplyRow::Changed(t) => TypArc::new(t),
                        _ => c.clone(),
                    };
                    let x = match nx {
                        ApplyRow::Changed(t) => TypArc::new(t),
                        _ => x.clone(),
                    };
                    ApplyRow::Changed(Type::App(c, x))
                }
            }
        }
        (Type::App(c, x), row) => match Type::app_filled(c, x) {
            Some(filled) => match apply_row_at(&filled, row, seen) {
                ApplyRow::Fail => ApplyRow::Fail,
                ApplyRow::Same => ApplyRow::Same,
                ApplyRow::Changed(t) => ApplyRow::Changed(t),
            },
            None => {
                let parts = row.decompose().or_else(|| match row {
                    Type::Ref(tr) if tr.params.is_empty() => {
                        tr.resolved().and_then(|def| def.typ.decompose())
                    }
                    _ => None,
                });
                match parts {
                    Some((d, y)) => {
                        match (apply_row_at(c, &d, seen), apply_row_at(x, &y, seen)) {
                            (ApplyRow::Fail, _) | (_, ApplyRow::Fail) => ApplyRow::Fail,
                            (ApplyRow::Same, ApplyRow::Same) => ApplyRow::Same,
                            (nc, nx) => {
                                let c = match nc {
                                    ApplyRow::Changed(t) => TypArc::new(t),
                                    _ => c.clone(),
                                };
                                let x = match nx {
                                    ApplyRow::Changed(t) => TypArc::new(t),
                                    _ => x.clone(),
                                };
                                ApplyRow::Changed(Type::App(c, x))
                            }
                        }
                    }
                    None => fallback(this),
                }
            }
        },
        (t, Type::App(d, y)) => match Type::app_filled(d, y) {
            Some(filled) => apply_row_at(t, &filled, seen),
            None => match t.decompose() {
                Some((c, x)) => {
                    match (apply_row_at(&c, d, seen), apply_row_at(&x, y, seen)) {
                        (ApplyRow::Fail, _) | (_, ApplyRow::Fail) => ApplyRow::Fail,
                        (ApplyRow::Same, ApplyRow::Same) => ApplyRow::Same,
                        (nc, nx) => {
                            let c = match nc {
                                ApplyRow::Changed(t) => t,
                                _ => c,
                            };
                            let x = match nx {
                                ApplyRow::Changed(t) => t,
                                _ => x,
                            };
                            ApplyRow::Changed(Type::App(TypArc::new(c), TypArc::new(x)))
                        }
                    }
                }
                None => fallback(t),
            },
        },
        (Type::Set(a), Type::Set(b)) => match apply_row_slice(a, b, seen) {
            SliceRow::Fail => ApplyRow::Fail,
            SliceRow::Same => ApplyRow::Same,
            SliceRow::Changed(s) => ApplyRow::Changed(Type::Set(s)),
        },
        (Type::Tuple(a), Type::Tuple(b)) => match apply_row_slice(a, b, seen) {
            SliceRow::Fail => ApplyRow::Fail,
            SliceRow::Same => ApplyRow::Same,
            SliceRow::Changed(s) => ApplyRow::Changed(Type::Tuple(s)),
        },
        (Type::Variant(ta, a, at), Type::Variant(tb, b, _)) if ta == tb => {
            match apply_row_slice(a, b, seen) {
                SliceRow::Fail => ApplyRow::Fail,
                SliceRow::Same => ApplyRow::Same,
                SliceRow::Changed(s) => {
                    ApplyRow::Changed(Type::Variant(ta.clone(), s, at.clone()))
                }
            }
        }
        (Type::Array(a), Type::Array(b)) => match apply_row_at(a, b, seen) {
            ApplyRow::Fail => ApplyRow::Fail,
            ApplyRow::Same => ApplyRow::Same,
            ApplyRow::Changed(t) => ApplyRow::Changed(Type::Array(TypArc::new(t))),
        },
        (Type::List(a), Type::List(b)) => match apply_row_at(a, b, seen) {
            ApplyRow::Fail => ApplyRow::Fail,
            ApplyRow::Same => ApplyRow::Same,
            ApplyRow::Changed(t) => ApplyRow::Changed(Type::List(TypArc::new(t))),
        },
        (Type::Error(a), Type::Error(b)) => match apply_row_at(a, b, seen) {
            ApplyRow::Fail => ApplyRow::Fail,
            ApplyRow::Same => ApplyRow::Same,
            ApplyRow::Changed(t) => ApplyRow::Changed(Type::Error(TypArc::new(t))),
        },
        (Type::ByRef(m0, a), Type::ByRef(m1, b)) if m0 == m1 => {
            match apply_row_at(a, b, seen) {
                ApplyRow::Fail => ApplyRow::Fail,
                ApplyRow::Same => ApplyRow::Same,
                ApplyRow::Changed(t) => {
                    ApplyRow::Changed(Type::ByRef(*m0, TypArc::new(t)))
                }
            }
        }
        (Type::Struct(a), Type::Struct(b))
            if a.len() == b.len() && a.iter().zip(b.iter()).all(|(a, b)| a.0 == b.0) =>
        {
            let mut out: Option<LPooled<Vec<_>>> = None;
            for (i, ((n, ta, at), (_, tb, _))) in a.iter().zip(b.iter()).enumerate() {
                match apply_row_at(ta, tb, seen) {
                    ApplyRow::Fail => return ApplyRow::Fail,
                    ApplyRow::Same => {
                        if let Some(v) = &mut out {
                            v.push((n.clone(), ta.clone(), at.clone()));
                        }
                    }
                    ApplyRow::Changed(nt) => {
                        let v = out.get_or_insert_with(|| {
                            let mut v: LPooled<Vec<_>> = LPooled::take();
                            v.reserve(a.len());
                            v.extend(a[..i].iter().cloned());
                            v
                        });
                        v.push((n.clone(), nt, at.clone()));
                    }
                }
            }
            match out {
                None => ApplyRow::Same,
                Some(mut v) => {
                    ApplyRow::Changed(Type::Struct(TypSlice::from_iter(v.drain(..))))
                }
            }
        }
        (Type::Map(a), Type::Map(b)) => {
            match (
                apply_row_at(&a.key, &b.key, seen),
                apply_row_at(&a.value, &b.value, seen),
            ) {
                (ApplyRow::Fail, _) | (_, ApplyRow::Fail) => ApplyRow::Fail,
                (ApplyRow::Same, ApplyRow::Same) => ApplyRow::Same,
                (nk, nv) => {
                    let key = match nk {
                        ApplyRow::Changed(t) => t,
                        _ => a.key.clone(),
                    };
                    let value = match nv {
                        ApplyRow::Changed(t) => t,
                        _ => a.value.clone(),
                    };
                    ApplyRow::Changed(Type::Map(TypArc::new(MapType { key, value })))
                }
            }
        }
        (Type::Abstract { id: ia, params: a }, Type::Abstract { id: ib, params: b })
            if ia == ib =>
        {
            match apply_row_slice(a, b, seen) {
                SliceRow::Fail => ApplyRow::Fail,
                SliceRow::Same => ApplyRow::Same,
                SliceRow::Changed(params) => {
                    ApplyRow::Changed(Type::Abstract { id: *ia, params })
                }
            }
        }
        (Type::Ref(a), Type::Ref(b)) if a.name == b.name => {
            a.fill_as(b);
            match apply_row_slice(&a.params, &b.params, seen) {
                SliceRow::Fail => ApplyRow::Fail,
                SliceRow::Same => ApplyRow::Same,
                SliceRow::Changed(params) => {
                    ApplyRow::Changed(Type::Ref(TypArc::new(TypeRef {
                        scope: a.scope.clone(),
                        name: a.name.clone(),
                        params,
                        resolved: a.resolved.clone(),
                        pos: a.pos,
                        ori: a.ori.clone(),
                    })))
                }
            }
        }
        (Type::Fn(f), Type::Fn(g))
            if f.args.len() == g.args.len() && f.vargs.is_some() == g.vargs.is_some() =>
        {
            let mut changed = false;
            let mut args = LPooled::<Vec<FnArgType>>::take();
            args.reserve(f.args.len());
            for (a, b) in f.args.iter().zip(g.args.iter()) {
                let kind = match (&a.kind, &b.kind) {
                    (
                        FnArgKind::Labeled { name, default: Some(DefaultType::Of(x)) },
                        FnArgKind::Labeled { default: Some(DefaultType::Of(y)), .. },
                    ) => match apply_row_at(x, y, seen) {
                        ApplyRow::Fail => return ApplyRow::Fail,
                        ApplyRow::Same => a.kind.clone(),
                        ApplyRow::Changed(t) => {
                            changed = true;
                            FnArgKind::Labeled {
                                name: name.clone(),
                                default: Some(DefaultType::Of(t)),
                            }
                        }
                    },
                    _ => a.kind.clone(),
                };
                let typ = match apply_row_at(&a.typ, &b.typ, seen) {
                    ApplyRow::Fail => return ApplyRow::Fail,
                    ApplyRow::Same => a.typ.clone(),
                    ApplyRow::Changed(t) => {
                        changed = true;
                        t
                    }
                };
                args.push(FnArgType { kind, typ });
            }
            let vargs = match (&f.vargs, &g.vargs) {
                (Some(a), Some(b)) => match apply_row_at(a, b, seen) {
                    ApplyRow::Fail => return ApplyRow::Fail,
                    ApplyRow::Same => Some(a.clone()),
                    ApplyRow::Changed(t) => {
                        changed = true;
                        Some(t)
                    }
                },
                (None, None) => None,
                _ => return ApplyRow::Fail,
            };
            let rtype = match apply_row_at(&f.rtype, &g.rtype, seen) {
                ApplyRow::Fail => return ApplyRow::Fail,
                ApplyRow::Same => f.rtype.clone(),
                ApplyRow::Changed(t) => {
                    changed = true;
                    t
                }
            };
            let throws = match apply_row_at(&f.throws, &g.throws, seen) {
                ApplyRow::Fail => return ApplyRow::Fail,
                ApplyRow::Same => f.throws.clone(),
                ApplyRow::Changed(t) => {
                    changed = true;
                    t
                }
            };
            if !changed
                && f.quantifiers == g.quantifiers
                && f.bounds.len() == g.bounds.len()
                && f.bounds.is_empty()
            {
                return ApplyRow::Same;
            }
            ApplyRow::Changed(Type::Fn(TypArc::new(FnType {
                args: TypSlice::from_iter(args.drain(..)),
                vargs,
                rtype,
                throws,
                explicit_throws: f.explicit_throws,
                quantifiers: g.quantifiers.clone(),
                bounds: g.bounds.clone(),
                lambda_ids: f.lambda_ids.clone(),
            })))
        }
        _ => fallback(this),
    }
}

#[cfg(test)]
mod test {
    use super::*;
    use crate::typ::{
        TVar,
        tvar::{AtLevel, Level},
    };
    use arcstr::literal;

    #[test]
    fn zonk_shared_type_dag_over_unbound_tvar_caches_and_preserves_unbound_seen() {
        let tv = TVar::empty_named(literal!("a"));
        let mut t = Type::Array(TypArc::new(Type::TVar(tv)));
        for _ in 0..24 {
            t = Type::Tuple(TypSlice::from_iter([t.clone(), t]));
        }

        let mut memo = ZonkMemo::input_end();
        assert!(memo.zonk_type(&t).is_none());
        assert!(memo.unbound_seen() > 0);
        assert_eq!(memo.nodes.len(), 25);

        let before = memo.unbound_seen();
        assert!(memo.zonk_type(&t).is_none());
        assert!(memo.unbound_seen() > before);

        let outer = Type::List(TypArc::new(t));
        let before = memo.unbound_seen();
        assert!(memo.zonk_type(&outer).is_none());
        assert!(memo.unbound_seen() > before);

        let clean =
            Type::Array(TypArc::new(Type::Settled(Settled::bottom(literal!("s"), []))));
        let before = memo.unbound_seen();
        assert!(memo.zonk_type(&clean).is_none());
        assert_eq!(memo.unbound_seen(), before);
        assert!(memo.zonk_type(&clean).is_none());
        assert_eq!(memo.unbound_seen(), before);
    }

    #[test]
    fn zonk_shared_scheme_dag_over_unbound_tvar_caches_and_preserves_unbound_seen() {
        let unbound = {
            let _top = AtLevel::enter(Level::Top);
            TVar::empty_named(literal!("u"))
        };
        let a0 = TVar::empty_generic(literal!("a0"));
        a0.add_cell_constraint(Type::Array(TypArc::new(Type::TVar(unbound))));
        let mut g = SchemeGraph::seal(&Type::TVar(a0)).typ;
        assert!(g.has_tvar());
        for _ in 0..24 {
            let ak = TVar::empty_generic(literal!("a"));
            ak.add_cell_constraint(Type::Array(TypArc::new(g.clone())));
            ak.add_cell_constraint(Type::List(TypArc::new(g)));
            g = SchemeGraph::seal_declared(&Type::TVar(ak));
        }
        let top_graph = match &g {
            Type::Scheme(sr) => sr.graph().clone(),
            other => panic!("expected Scheme, got {other}"),
        };
        assert!(top_graph.external_flags().contains(TypeFlags::TVAR));

        let mut memo = ZonkMemo::input_end();
        assert!(memo.zonk_type(&g).is_none());
        assert!(memo.unbound_seen() > 0);
        assert_eq!(memo.schemes.len(), 25);
        assert_eq!(memo.unbound_schemes.len(), 25);

        let before = memo.unbound_seen();
        assert!(memo.zonk_scheme_remap(&top_graph).is_none());
        assert!(memo.unbound_seen() > before);

        let outer = Type::List(TypArc::new(g));
        let before = memo.unbound_seen();
        assert!(memo.zonk_type(&outer).is_none());
        assert!(memo.unbound_seen() > before);

        let ac = TVar::empty_generic(literal!("c"));
        ac.add_cell_constraint(Type::Settled(Settled::bottom(literal!("s"), [])));
        let clean_g = SchemeGraph::seal_declared(&Type::TVar(ac));
        let clean_id = match &clean_g {
            Type::Scheme(sr) => sr.graph().id(),
            other => panic!("expected Scheme, got {other}"),
        };
        let before = memo.unbound_seen();
        assert!(memo.zonk_type(&clean_g).is_none());
        assert_eq!(memo.unbound_seen(), before);
        assert!(memo.schemes.contains_key(&clean_id));
        assert!(!memo.unbound_schemes.contains(&clean_id));
        assert!(memo.zonk_type(&clean_g).is_none());
        assert_eq!(memo.unbound_seen(), before);
    }
}
