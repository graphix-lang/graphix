use super::{
    def::{BodyShare, LambdaDef},
    gate::capture_names,
};
use crate::{
    BindId, CompileCtx, Node, NodeView, TypArc,
    effects::LambdaFacts,
    env::{Env, Lexical},
    expr::{At, Expr, ExprId, ExprKind, LambdaBody, ModPath},
    fusion,
    ide::ExprTypeSite,
    image::{self, ImageDecoder},
    node::{
        error::{QopTakes, taken_decode, taken_encode},
        pattern::StructPatternNode,
        select::ArmDiscriminants,
    },
    stack::ensure_sufficient,
    typ::{
        FnType, ResolvedRef, RewriteMemo, RigidGroupId, SchemeRemapMap, TVar, Type,
        ZonkMemo,
        bounds::{self, Taken},
        seal_reachable_cells_memo,
        tvar::current_level,
        unskolemize_reachable_cells_memo,
    },
};
use ahash::{AHashMap, AHashSet};
use anyhow::{Result, bail};
use arcstr::ArcStr;
use bytes::{Buf, BufMut};
use compact_str::CompactString;
use netidx_core::{
    pack::{Pack, PackError, encode_varint},
    path::Path,
};
use parking_lot::Mutex;
use poolshark::local::LPooled;
use smallvec::SmallVec;
use std::{
    hash::Hash,
    sync::{
        Arc as SArc, OnceLock, Weak,
        atomic::{AtomicBool, Ordering},
    },
};
use triomphe::Arc;

/// Cached ground substitution of a [`DefTable`] for its last concrete
/// top-level instance signature (zero open cells, no trait bounds in `def`).
#[derive(Debug)]
pub(super) struct GroundInstance {
    signature: TypArc<FnType>,
    own: AHashMap<usize, Type>,
    ftypes: AHashMap<ExprId, TypArc<FnType>>,
}

/// What a definition's check settled, by the expression id of each node
/// of its body: an instance takes its types from here instead of checking
/// again. An id two nodes share has no row.
#[derive(Debug, Default)]
pub struct DefTable {
    /// Only closed rows may share discriminants across substitutions.
    discriminants: Mutex<AHashMap<ExprId, Option<Arc<ArmDiscriminants>>>>,
    ground: Mutex<Option<SArc<GroundInstance>>>,
    pub(super) types: AHashMap<ExprId, Type>,
    pub(super) ftypes: AHashMap<ExprId, TypArc<FnType>>,
    /// What a node derives beside its own type, in the order the node
    /// lists it: a select's arm predicates and pattern binds, a catch's
    /// error binds, what a `?` or `$` strips.
    pub(super) aux: AHashMap<ExprId, Box<[Type]>>,
    /// The types the check gave the names of the formals taken apart, in
    /// the formals' order, each in [`StructPatternNode::ids`] order.
    pub(super) formals: Box<[Type]>,
    /// The table of each lambda literal of the body, by its id.
    pub(super) lambdas: AHashMap<ExprId, SArc<DefTable>>,
    /// The typedefs the rows name, owned here: a block's is in the env
    /// only while the block compiles, and the registry of block types
    /// holds it weakly.
    typedefs: Vec<SArc<ResolvedRef>>,
    /// The body's own effect facts (`analysis::def_body_facts`), which
    /// every definition this table types starts from.
    pub(super) facts: LambdaFacts,
    /// The body's calls through its own parameters, and the enclosing
    /// definitions' parameters it calls, by definition and position, which
    /// an instance resolves to its own formals (`ParamCalls`).
    pub(super) calls_own: Box<[u32]>,
    pub(super) calls_captured: Box<[(ExprId, u32)]>,
    pub(super) captures: Box<[Captured]>,
    /// Under a check by bounds, the copy of a generic binding's scheme
    /// each call site through a read of it took, by the address of the
    /// scheme's cell each copies: an instance's call is an instance of
    /// that copy as the instance has it. Not imaged: a restored
    /// definition's calls find their instances' types again.
    pub(super) copies: AHashMap<ExprId, Box<[(usize, Type)]>>,
    /// What each `?` and `$` in the body takes off its operand.
    qop_takes: AHashMap<ExprId, QopTakes>,
    /// The binding each `Ref` in the definition's check names, recorded
    /// only under `CFlag::CheckOnly` for `record_expr_types`. Not imaged.
    ref_binds: AHashMap<ExprId, BindId>,
}

impl Drop for DefTable {
    fn drop(&mut self) {
        if self.lambdas.is_empty() {
            return;
        }
        let mut work: LPooled<Vec<SArc<DefTable>>> = LPooled::take();
        work.extend(self.lambdas.drain().map(|(_, t)| t));
        while let Some(t) = work.pop() {
            if let Ok(mut inner) = SArc::try_unwrap(t) {
                work.extend(inner.lambdas.drain().map(|(_, child)| child));
            }
        }
    }
}

#[derive(Debug, Clone, netidx_derive::Pack)]
pub(super) struct Captured {
    up: u32,
    path: ModPath,
    name: CompactString,
}

impl Captured {
    pub(super) fn new(scope: &ModPath, binding: ModPath, name: CompactString) -> Self {
        let common = Path::parts(&scope.0)
            .zip(Path::parts(&binding.0))
            .take_while(|(a, b)| a == b)
            .count();
        Self {
            up: (Path::levels(&scope.0) - common) as u32,
            path: ModPath::from_iter(Path::parts(&binding.0).skip(common)),
            name,
        }
    }

    pub(super) fn id(&self, env: &Lexical, scope: &ModPath) -> Option<BindId> {
        let base = Path::dirnames(&scope.0).rev().nth(self.up as usize)?;
        let mut path: LPooled<String> = LPooled::take();
        let scope = if &*self.path.0 == "/" {
            base
        } else {
            path.push_str(base.trim_end_matches('/'));
            path.push_str(&self.path.0);
            path.as_str()
        };
        env.binds.get(scope).and_then(|bs| bs.get(&self.name)).copied()
    }
}

/// One instance's cell and scheme-graph map, shared with the lambdas its body
/// defines: their own instances read the enclosing body's cells and specialized
/// inner schemes through it.
#[derive(Debug, Default, Clone)]
pub(super) struct KnownMap {
    pub(super) cells: AHashMap<usize, TVar>,
    pub(super) schemes: SchemeRemapMap,
}

pub(super) type Known = SArc<Mutex<KnownMap>>;

/// Arena-free snapshot of an enclosing instance's substitution, produced by
/// [`DefTables::zonk`] before the enclosing instance's `bounds::scoped` arena
/// drops.
#[derive(Debug, Default)]
pub(super) struct ZonkedKnown {
    pub(super) types: AHashMap<usize, Type>,
    pub(super) schemes: SchemeRemapMap,
}

#[derive(Debug, Clone)]
pub(super) enum OuterKnown {
    Live(Known),
    Zonked(SArc<ZonkedKnown>),
}

fn cow_map<K: Eq + Hash + Clone, V: Clone>(
    src: &AHashMap<K, V>,
    mut f: impl FnMut(&K, &V) -> Option<V>,
) -> Option<AHashMap<K, V>> {
    let mut out: Option<AHashMap<K, V>> = None;
    for (k, v) in src.iter() {
        if let Some(nv) = f(k, v) {
            out.get_or_insert_with(|| src.clone()).insert(k.clone(), nv);
        }
    }
    out
}

fn cow_slice<T: Clone>(
    src: &[T],
    mut f: impl FnMut(&T) -> Option<T>,
) -> Option<Box<[T]>> {
    let mut out: Option<Vec<T>> = None;
    for (i, item) in src.iter().enumerate() {
        if let Some(ni) = f(item) {
            let v = out.get_or_insert_with(|| src.to_vec());
            v[i] = ni;
        }
    }
    out.map(Vec::into_boxed_slice)
}

impl OuterKnown {
    fn zonk(&self, memo: &mut ZonkMemo) -> Option<Self> {
        match self {
            Self::Zonked(zk) => {
                let mut types: Option<AHashMap<usize, Type>> =
                    cow_map(&zk.types, |_, t| t.zonk_with(memo));
                let mut schemes: Option<SchemeRemapMap> = None;
                for (&k, cur) in zk.schemes.iter() {
                    let nr = match memo.zonk_scheme_remap(&cur.graph) {
                        Some(next) => {
                            for i in 0..cur.graph.len() as u32 {
                                let src_addr = cur.graph.slot_addr(i);
                                let t = types
                                    .as_ref()
                                    .unwrap_or(&zk.types)
                                    .get(&src_addr)
                                    .cloned();
                                if let Some(t) = t
                                    && let Some(ns) = next.try_map_slot(i)
                                {
                                    let dst = next.graph.slot_addr(ns);
                                    let cur_types = types.as_ref().unwrap_or(&zk.types);
                                    if !cur_types.contains_key(&dst) {
                                        types
                                            .get_or_insert_with(|| zk.types.clone())
                                            .insert(dst, t);
                                    }
                                }
                            }
                            let composed = cur.compose(&next);
                            if !composed.is_identity_key(k) {
                                schemes
                                    .get_or_insert_with(|| zk.schemes.clone())
                                    .insert(k, composed.clone());
                            }
                            Some(composed)
                        }
                        None => None,
                    };
                    if let Some(zk_id) = memo.remapped_graph_id(k) {
                        let effective = nr.as_ref().unwrap_or(cur);
                        let cur_schemes = schemes.as_ref().unwrap_or(&zk.schemes);
                        if !effective.is_identity_key(zk_id)
                            && !cur_schemes.contains_key(&zk_id)
                        {
                            schemes
                                .get_or_insert_with(|| zk.schemes.clone())
                                .insert(zk_id, effective.clone());
                        }
                    }
                }
                memo.forward_slot_types_cow(&zk.types, &mut types);
                if types.is_none() && schemes.is_none() {
                    return None;
                }
                Some(Self::Zonked(SArc::new(ZonkedKnown {
                    types: types.unwrap_or_else(|| zk.types.clone()),
                    schemes: schemes.unwrap_or_else(|| zk.schemes.clone()),
                })))
            }
            Self::Live(known) => {
                let known = known.lock();
                let mut types: AHashMap<usize, Type> = known
                    .cells
                    .iter()
                    .filter_map(|(&addr, tv)| {
                        let t = Type::TVar(tv.clone());
                        let z = memo.zonk_type(&t).unwrap_or(t);
                        (!z.has_tvar() || tv.is_bound()).then_some((addr, z))
                    })
                    .collect();
                let mut schemes: SchemeRemapMap =
                    AHashMap::with_capacity(known.schemes.len());
                for (&k, remap) in known.schemes.iter() {
                    let mut cur = remap.clone();
                    let mut hops = 0usize;
                    while hops < known.schemes.len() {
                        let gid = cur.graph.id();
                        let Some(next) = known.schemes.get(&gid) else { break };
                        if next.is_identity(&cur.graph) {
                            break;
                        }
                        // Don't collapse past a hop that drops a slot (`u32::MAX`)
                        // whose intermediate `cur.graph.slot_addr` has a substitution
                        // in `types`; leave `ptr -> next` for hop-by-hop lookup.
                        let drops_known = (0..cur.graph.len() as u32).any(|i| {
                            next.try_map_slot(i).is_none()
                                && types.contains_key(&cur.graph.slot_addr(i))
                        });
                        if drops_known {
                            break;
                        }
                        for i in 0..cur.graph.len() as u32 {
                            if let Some(t) = types.get(&cur.graph.slot_addr(i)).cloned()
                                && let Some(ns) = next.try_map_slot(i)
                            {
                                types.entry(next.graph.slot_addr(ns)).or_insert(t);
                            }
                        }
                        cur = cur.compose(next);
                        hops += 1;
                    }
                    let nr = match memo.zonk_scheme_remap(&cur.graph) {
                        Some(next) => {
                            for i in 0..cur.graph.len() as u32 {
                                if let Some(t) =
                                    types.get(&cur.graph.slot_addr(i)).cloned()
                                    && let Some(ns) = next.try_map_slot(i)
                                {
                                    types.entry(next.graph.slot_addr(ns)).or_insert(t);
                                }
                            }
                            cur.compose(&next)
                        }
                        None => cur,
                    };
                    if !nr.is_identity_key(k) {
                        schemes.insert(k, nr.clone());
                    }
                    if let Some(zk) = memo.remapped_graph_id(k)
                        && !nr.is_identity_key(zk)
                    {
                        schemes.insert(zk, nr);
                    }
                }
                memo.forward_slot_types(&mut types);
                Some(Self::Zonked(SArc::new(ZonkedKnown { types, schemes })))
            }
        }
    }

    fn materialize(&self) -> KnownMap {
        match self {
            Self::Live(known) => known.lock().clone(),
            Self::Zonked(zk) => KnownMap {
                cells: zk
                    .types
                    .iter()
                    .map(|(&addr, t)| (addr, TVar::bound(t.clone())))
                    .collect(),
                schemes: zk.schemes.clone(),
            },
        }
    }
}

/// What a definition's instances substitute: its table and, for a lambda
/// defined in an instance, the enclosing instance's map, through which
/// the table's cells of the enclosing definition are renamed first.
#[derive(Debug, Clone)]
pub struct Tables {
    pub(super) table: SArc<DefTable>,
    pub(super) outer: Option<OuterKnown>,
}

impl Tables {
    fn has_slot_refs(&self) -> bool {
        self.table.has_copies()
            || match &self.outer {
                Some(OuterKnown::Live(_)) => true,
                Some(OuterKnown::Zonked(zk)) => !zk.schemes.is_empty(),
                None => false,
            }
    }

    /// Apply a nested lambda's freshly sealed scheme `(map, graphs)` to both
    /// its own table and its view of the enclosing instance's map, without
    /// mutating the enclosing instance's shared `Known`.
    pub(crate) fn seal(
        &mut self,
        map: &AHashMap<usize, Type>,
        graphs: &mut SchemeRemapMap,
    ) {
        if let Some(t) = self.table.sealed(map, graphs) {
            self.table = SArc::new(t);
        }
        let Some(outer) = &mut self.outer else { return };
        let mut memo = RewriteMemo::new();
        match outer {
            OuterKnown::Live(known) => {
                let src = known.lock();
                let mut cells = AHashMap::with_capacity(src.cells.len());
                for (&addr, tv) in src.cells.iter() {
                    let target = if let Some(st) = map.get(&tv.cell_addr()) {
                        TVar::bound(st.clone())
                    } else if let Some(b) = tv.binding()
                        && let Some(st) = b.seal_with_memo(map, graphs, &mut memo)
                    {
                        TVar::bound(st)
                    } else {
                        tv.clone()
                    };
                    cells.insert(addr, target);
                }
                let mut schemes = src.schemes.clone();
                for remap in schemes.values_mut() {
                    let gid = remap.graph.id();
                    if let Some(next) = graphs.get(&gid)
                        && !next.is_identity(&remap.graph)
                    {
                        *remap = remap.compose(next);
                    }
                }
                for (&k, v) in graphs.iter() {
                    if !v.is_identity_key(k) {
                        schemes.entry(k).or_insert_with(|| v.clone());
                    }
                }
                drop(src);
                *outer =
                    OuterKnown::Live(SArc::new(Mutex::new(KnownMap { cells, schemes })));
            }
            OuterKnown::Zonked(zk) => {
                let mut types = AHashMap::with_capacity(zk.types.len());
                for (&addr, t) in zk.types.iter() {
                    let nt = t
                        .seal_with_memo(map, graphs, &mut memo)
                        .unwrap_or_else(|| t.clone());
                    types.insert(addr, nt);
                }
                let mut schemes = zk.schemes.clone();
                for remap in schemes.values_mut() {
                    let gid = remap.graph.id();
                    if let Some(next) = graphs.get(&gid)
                        && !next.is_identity(&remap.graph)
                    {
                        *remap = remap.compose(next);
                    }
                }
                for (&k, v) in graphs.iter() {
                    if !v.is_identity_key(k) {
                        schemes.entry(k).or_insert_with(|| v.clone());
                    }
                }
                *outer = OuterKnown::Zonked(SArc::new(ZonkedKnown { types, schemes }));
            }
        }
    }
}

/// Which rows of a [`DefTable`] a walk takes.
enum RowsOf<'a> {
    /// Every row, the formals' included.
    All,
    /// The rows of these nodes.
    Nodes(&'a AHashSet<ExprId>),
}

impl RowsOf<'_> {
    fn has(&self, id: &ExprId) -> bool {
        match self {
            Self::All => true,
            Self::Nodes(ids) => ids.contains(id),
        }
    }
}

/// Each name the formals taken apart bind, in [`DefTable::formals`] order:
/// a formal that is one name is the signature's, and has no row.
fn for_taken_apart(formals: &[StructPatternNode], f: &mut impl FnMut(BindId)) {
    for p in formals.iter().filter(|p| p.single_bind_id().is_none()) {
        p.ids(&mut |id| f(id))
    }
}

impl DefTable {
    fn with(
        types: AHashMap<ExprId, Type>,
        ftypes: AHashMap<ExprId, TypArc<FnType>>,
        aux: AHashMap<ExprId, Box<[Type]>>,
        formals: Box<[Type]>,
        lambdas: AHashMap<ExprId, SArc<DefTable>>,
        typedefs: Vec<SArc<ResolvedRef>>,
        facts: LambdaFacts,
        calls_own: Box<[u32]>,
        calls_captured: Box<[(ExprId, u32)]>,
        captures: Box<[Captured]>,
    ) -> Self {
        Self {
            discriminants: Mutex::default(),
            ground: Mutex::default(),
            types,
            ftypes,
            aux,
            formals,
            lambdas,
            typedefs,
            facts,
            calls_own,
            calls_captured,
            captures,
            copies: AHashMap::default(),
            qop_takes: AHashMap::default(),
            ref_binds: AHashMap::default(),
        }
    }

    /// Every type the table's rows hold but the signatures'.
    pub(super) fn rows(&self) -> impl Iterator<Item = &Type> {
        let aux = self.aux.values().flat_map(|ts| ts.iter());
        self.types.values().chain(aux).chain(self.formals.iter())
    }

    /// Every type the table holds: its rows, then each function type's
    /// parts, with whether the part is a constraint.
    fn for_each_type(&self, f: &mut impl FnMut(&Type, bool)) {
        for t in self.rows() {
            f(t, false)
        }
        for ft in self.ftypes.values() {
            ft.for_each_part(&mut |t, constraint| f(t, constraint));
        }
    }

    /// The check of `body`, whose typedefs are in `env`: every type
    /// reference a row holds is resolved there now, so no instance looks
    /// a name up by a scope only this check had (an image relocates the
    /// ids a block's scope is named by, never the names). The body's own
    /// binds are in `checked`, the check's environment.
    pub(super) fn record(
        body: &Node,
        formals: &[StructPatternNode],
        def_env: &Lexical,
        checked: &Env,
        facts: LambdaFacts,
        calls_own: Box<[u32]>,
        calls_captured: Box<[(ExprId, u32)]>,
        captures: &mut AHashSet<(ModPath, CompactString)>,
        record_binds: bool,
    ) -> Self {
        let mut table = Self::default();
        table.facts = facts;
        table.calls_own = calls_own;
        table.calls_captured = calls_captured;
        table.add_rows(body, checked, record_binds, &mut |n| {
            capture_names(n, def_env, checked, captures)
        });
        let mut taken: LPooled<Vec<Type>> = LPooled::take();
        for_taken_apart(formals, &mut |id| {
            taken.push(checked.by_id.get(&id).map_or(Type::Bottom, |b| b.typ.clone()))
        });
        table.formals = Box::from_iter(taken.drain(..));
        table.seed_and_own(def_env, checked, RowsOf::All);
        table
    }

    /// Fill every name the rows `of` hold, in the definition's environment
    /// (a block's own types through the registry of block types), and own
    /// what they name.
    fn seed_and_own(&mut self, def_env: &Lexical, checked: &Env, of: RowsOf) {
        let mut env = checked.clone();
        env.lexical = def_env.clone();
        let mut seen = crate::typ::PinnedNodeSet::new();
        let mut cells = crate::typ::PinnedNodeSet::new();
        let mut defs: LPooled<AHashMap<usize, SArc<ResolvedRef>>> = LPooled::take();
        for r in self.typedefs.drain(..) {
            defs.insert(SArc::as_ptr(&r) as usize, r);
        }
        self.for_each_row(&of, &mut |t| {
            t.seed_refs_seen(&env, &mut seen);
            t.named_defs(&mut cells, &mut defs)
        });
        self.typedefs.extend(defs.drain().map(|(_, r)| r));
    }

    /// Replace every `Type::Rigid(r)` of `group_id` inside `self` (and nested
    /// lambda tables + reachable cells) with `Type::TVar(replacement[r.slot()])`.
    pub(super) fn unskolemize(
        &mut self,
        group_id: RigidGroupId,
        replacement: &[TVar],
        graphs: &mut SchemeRemapMap,
    ) {
        let mut memo = RewriteMemo::new();
        for t in self.types.values_mut() {
            if let Some(u) = t.unskolemize_memo(group_id, replacement, graphs, &mut memo)
            {
                *t = u;
            }
        }
        for ft in self.ftypes.values_mut() {
            if let Some(u) = ft.unskolemize_memo(group_id, replacement, graphs, &mut memo)
            {
                *ft = TypArc::new(u);
            }
        }
        for ts in self.aux.values_mut() {
            for t in ts.iter_mut() {
                if let Some(u) =
                    t.unskolemize_memo(group_id, replacement, graphs, &mut memo)
                {
                    *t = u;
                }
            }
        }
        for t in self.formals.iter_mut() {
            if let Some(u) = t.unskolemize_memo(group_id, replacement, graphs, &mut memo)
            {
                *t = u;
            }
        }
        // CR claude for claude: [perf/low] The keys of `copies` are scheme slot
        // addresses, and unskolemizing gives an inner scheme that holds this
        // definition's variable a new graph with new addresses; this loop and the one
        // in `unskolemized_memo` rewrite the copied types and keep the old keys.
        // `seal`, `sealed_memo` and `zonk_cow` remap them with `remap_slot_addr`. So in
        // an instance of `|x: 'a| { let g = |y: 'b| (y, x); .. }` `call_copies` returns
        // keys `g`'s signature does not hold, `InstanceTypes::copied` returns `None`,
        // and every call to `g` solves its instance's types again: 800 such calls enter
        // the InstanceCheck phase 1606 times (95 ms) against 806 (10 ms) when `g` does
        // not use `x`. Fix: remap each key through `graphs` in both functions, as
        // `sealed_memo` does, after the rows are rewritten. probe:
        // design/review-2026-12-26/repro/c-lambda-a-stale-call-copies.py
        // (c-lambda-a-03)
        for pairs in self.copies.values_mut() {
            for (_, t) in pairs.iter_mut() {
                if let Some(u) =
                    t.unskolemize_memo(group_id, replacement, graphs, &mut memo)
                {
                    *t = u;
                }
            }
        }
        for child in self.lambdas.values_mut() {
            if let Some(u) =
                child.unskolemized_memo(group_id, replacement, graphs, &mut memo)
            {
                *child = SArc::new(u);
            }
        }
        let mut extra_cells: LPooled<Vec<TVar>> = LPooled::take();
        for pairs in self.copies.values() {
            for (_, t) in pairs.iter() {
                if let Type::TVar(tv) = t {
                    extra_cells.push(tv.clone());
                }
            }
        }
        let fn_roots: SmallVec<[Type; 4]> =
            self.ftypes.values().map(|ft| Type::Fn(ft.clone())).collect();
        let mut root_refs: LPooled<Vec<&Type>> = LPooled::take();
        root_refs.extend(self.rows());
        root_refs.extend(fn_roots.iter());
        unskolemize_reachable_cells_memo(
            &root_refs,
            &extra_cells,
            group_id,
            replacement,
            graphs,
            &mut memo,
        );
    }

    /// Copy-on-write unskolemize of an immutable `DefTable`; returns `None` if
    /// no row, signature, or nested lambda table held `group_id`.
    pub(super) fn unskolemized(
        &self,
        group_id: RigidGroupId,
        replacement: &[TVar],
        graphs: &mut SchemeRemapMap,
    ) -> Option<Self> {
        let mut memo = RewriteMemo::new();
        self.unskolemized_memo(group_id, replacement, graphs, &mut memo)
    }

    // CR claude for claude: [structure/medium] The walk over a table's rows (types,
    // ftypes, aux, formals, copies, nested lambdas) is written five times:
    // `unskolemize`, `unskolemized_memo`, `seal`, `zonk_cow` and `sealed_memo`, about
    // 520 lines that should differ only in the rewrite a type gets. They have drifted:
    // `seal`, `sealed_memo` and `zonk_cow` move the slot addresses that key `copies`,
    // and the two unskolemize versions do not, so an instance loses its copies and is
    // solved again (probe:
    // design/review-2026-12-26/repro/c-lambda-a-stale-call-copies.py, 806 instance
    // checks against 1606). The in-place `unskolemize` also rewrites the reachable
    // cells after the rows, the others before them. One `map_rows` taking the type,
    // signature, key and child rewrites, in the shape of `Around::map_types`, serves
    // all of them; `HeldRewrite` in def.rs already holds the type and signature
    // rewrites of an unskolemize and a seal. The in-place `unskolemize` and `seal` can
    // go, since their one caller each, in the gate, can assign what `unskolemized` and
    // `sealed` return. The rewrite of a call site's own `copies` map is likewise
    // written twice, in `CallSite::typecheck0` and in the dispatch's `zonk_types`: one
    // function beside `share_copies` would do. Also reported as (c-lambda-a-04).
    // (x-dup-02)
    fn unskolemized_memo(
        &self,
        group_id: RigidGroupId,
        replacement: &[TVar],
        graphs: &mut SchemeRemapMap,
        memo: &mut RewriteMemo,
    ) -> Option<Self> {
        let mut extra_cells: LPooled<Vec<TVar>> = LPooled::take();
        for pairs in self.copies.values() {
            for (_, t) in pairs.iter() {
                if let Type::TVar(tv) = t {
                    extra_cells.push(tv.clone());
                }
            }
        }
        let fn_roots: SmallVec<[Type; 4]> =
            self.ftypes.values().map(|ft| Type::Fn(ft.clone())).collect();
        let mut root_refs: LPooled<Vec<&Type>> = LPooled::take();
        root_refs.extend(self.rows());
        root_refs.extend(fn_roots.iter());
        unskolemize_reachable_cells_memo(
            &root_refs,
            &extra_cells,
            group_id,
            replacement,
            graphs,
            memo,
        );

        let mut changed = false;
        let types: AHashMap<ExprId, Type> = self
            .types
            .iter()
            .map(|(k, t)| match t.unskolemize_memo(group_id, replacement, graphs, memo) {
                Some(u) => {
                    changed = true;
                    (*k, u)
                }
                None => (*k, t.clone()),
            })
            .collect();
        let ftypes: AHashMap<ExprId, TypArc<FnType>> = self
            .ftypes
            .iter()
            .map(|(k, ft)| {
                match ft.unskolemize_memo(group_id, replacement, graphs, memo) {
                    Some(u) => {
                        changed = true;
                        (*k, TypArc::new(u))
                    }
                    None => (*k, ft.clone()),
                }
            })
            .collect();
        let aux: AHashMap<ExprId, Box<[Type]>> = self
            .aux
            .iter()
            .map(|(k, ts)| {
                let out: Box<[Type]> = ts
                    .iter()
                    .map(|t| {
                        match t.unskolemize_memo(group_id, replacement, graphs, memo) {
                            Some(u) => {
                                changed = true;
                                u
                            }
                            None => t.clone(),
                        }
                    })
                    .collect();
                (*k, out)
            })
            .collect();
        let formals: Box<[Type]> = self
            .formals
            .iter()
            .map(|t| match t.unskolemize_memo(group_id, replacement, graphs, memo) {
                Some(u) => {
                    changed = true;
                    u
                }
                None => t.clone(),
            })
            .collect();
        let copies: AHashMap<ExprId, Box<[(usize, Type)]>> = self
            .copies
            .iter()
            .map(|(k, ps)| {
                let out: Box<[(usize, Type)]> = ps
                    .iter()
                    .map(|(addr, t)| {
                        match t.unskolemize_memo(group_id, replacement, graphs, memo) {
                            Some(u) => {
                                changed = true;
                                (*addr, u)
                            }
                            None => (*addr, t.clone()),
                        }
                    })
                    .collect();
                (*k, out)
            })
            .collect();
        let lambdas: AHashMap<ExprId, SArc<DefTable>> = self
            .lambdas
            .iter()
            .map(|(k, child)| {
                match child.unskolemized_memo(group_id, replacement, graphs, memo) {
                    Some(u) => {
                        changed = true;
                        (*k, SArc::new(u))
                    }
                    None => (*k, child.clone()),
                }
            })
            .collect();
        if !changed {
            return None;
        }
        let mut out = DefTable::with(
            types,
            ftypes,
            aux,
            formals,
            lambdas,
            self.typedefs.clone(),
            self.facts,
            self.calls_own.clone(),
            self.calls_captured.clone(),
            self.captures.clone(),
        );
        out.copies = copies;
        out.qop_takes = self.qop_takes.clone();
        out.ref_binds = self.ref_binds.clone();
        Some(out)
    }

    /// Apply a sealed scheme's `(map, graphs)` to every row, signature, copy,
    /// and nested lambda table in `self`.
    pub(super) fn seal(
        &mut self,
        map: &AHashMap<usize, Type>,
        graphs: &mut SchemeRemapMap,
    ) {
        let mut memo = RewriteMemo::new();
        {
            let mut extra_cells: LPooled<Vec<TVar>> = LPooled::take();
            for pairs in self.copies.values() {
                for (_, t) in pairs.iter() {
                    if let Type::TVar(tv) = t {
                        extra_cells.push(tv.clone());
                    }
                }
            }
            let fn_roots: SmallVec<[Type; 4]> =
                self.ftypes.values().map(|ft| Type::Fn(ft.clone())).collect();
            let mut root_refs: LPooled<Vec<&Type>> = LPooled::take();
            root_refs.extend(self.rows());
            root_refs.extend(fn_roots.iter());
            seal_reachable_cells_memo(&root_refs, &extra_cells, map, graphs, &mut memo);
        }
        for t in self.types.values_mut() {
            if let Some(u) = t.seal_with_memo(map, graphs, &mut memo) {
                *t = u;
            }
        }
        for ft in self.ftypes.values_mut() {
            if let Some(u) = ft.seal_with_memo(map, graphs, &mut memo) {
                *ft = TypArc::new(u);
            }
        }
        for ts in self.aux.values_mut() {
            for t in ts.iter_mut() {
                if let Some(u) = t.seal_with_memo(map, graphs, &mut memo) {
                    *t = u;
                }
            }
        }
        for t in self.formals.iter_mut() {
            if let Some(u) = t.seal_with_memo(map, graphs, &mut memo) {
                *t = u;
            }
        }
        for pairs in self.copies.values_mut() {
            for (addr, t) in pairs.iter_mut() {
                if let Some(Type::Scheme(sr)) = map.get(addr) {
                    *addr = sr.slot_addr();
                } else if let Some(na) =
                    crate::typ::scheme::remap_slot_addr(graphs, *addr)
                {
                    *addr = na;
                }
                if let Some(u) = t.seal_with_memo(map, graphs, &mut memo) {
                    *t = u;
                }
            }
        }
        for child in self.lambdas.values_mut() {
            if let Some(u) = child.sealed_memo(map, graphs, &mut memo) {
                *child = SArc::new(u);
            }
        }
    }

    fn has_copies(&self) -> bool {
        !self.copies.is_empty() || self.lambdas.values().any(|sub| sub.has_copies())
    }

    pub(super) fn zonk_cow(&self, memo: &mut ZonkMemo) -> Option<Self> {
        let types = cow_map(&self.types, |_, t| t.zonk_with(memo));
        let ftypes = cow_map(&self.ftypes, |_, ft| ft.zonk_with(memo).map(TypArc::new));
        let aux = cow_map(&self.aux, |_, ts| cow_slice(ts, |t| t.zonk_with(memo)));
        let formals = cow_slice(&self.formals, |t| t.zonk_with(memo));
        let copies = cow_map(&self.copies, |_, ps| {
            cow_slice(ps, |(addr, t)| {
                let na = memo.remap_slot_addr(*addr);
                let nt = t.zonk_with(memo);
                (na.is_some() || nt.is_some())
                    .then(|| (na.unwrap_or(*addr), nt.unwrap_or_else(|| t.clone())))
            })
        });
        let lambdas = cow_map(&self.lambdas, |_, t| t.zonk_cow(memo).map(SArc::new));
        if types.is_none()
            && ftypes.is_none()
            && aux.is_none()
            && formals.is_none()
            && copies.is_none()
            && lambdas.is_none()
        {
            return None;
        }
        Some(DefTable {
            discriminants: Mutex::new(AHashMap::default()),
            ground: Mutex::new(None),
            types: types.unwrap_or_else(|| self.types.clone()),
            ftypes: ftypes.unwrap_or_else(|| self.ftypes.clone()),
            aux: aux.unwrap_or_else(|| self.aux.clone()),
            formals: formals.unwrap_or_else(|| self.formals.clone()),
            lambdas: lambdas.unwrap_or_else(|| self.lambdas.clone()),
            typedefs: self.typedefs.clone(),
            facts: self.facts,
            calls_own: self.calls_own.clone(),
            calls_captured: self.calls_captured.clone(),
            captures: self.captures.clone(),
            copies: copies.unwrap_or_else(|| self.copies.clone()),
            qop_takes: self.qop_takes.clone(),
            ref_binds: self.ref_binds.clone(),
        })
    }

    pub(super) fn sealed(
        &self,
        map: &AHashMap<usize, Type>,
        graphs: &mut SchemeRemapMap,
    ) -> Option<Self> {
        let mut memo = RewriteMemo::new();
        self.sealed_memo(map, graphs, &mut memo)
    }

    fn sealed_memo(
        &self,
        map: &AHashMap<usize, Type>,
        graphs: &mut SchemeRemapMap,
        memo: &mut RewriteMemo,
    ) -> Option<Self> {
        let mut extra_cells: LPooled<Vec<TVar>> = LPooled::take();
        for pairs in self.copies.values() {
            for (_, t) in pairs.iter() {
                if let Type::TVar(tv) = t {
                    extra_cells.push(tv.clone());
                }
            }
        }
        let fn_roots: SmallVec<[Type; 4]> =
            self.ftypes.values().map(|ft| Type::Fn(ft.clone())).collect();
        let mut root_refs: LPooled<Vec<&Type>> = LPooled::take();
        root_refs.extend(self.rows());
        root_refs.extend(fn_roots.iter());
        seal_reachable_cells_memo(&root_refs, &extra_cells, map, graphs, memo);

        let mut changed = false;
        let types: AHashMap<ExprId, Type> = self
            .types
            .iter()
            .map(|(k, t)| match t.seal_with_memo(map, graphs, memo) {
                Some(u) => {
                    changed = true;
                    (*k, u)
                }
                None => (*k, t.clone()),
            })
            .collect();
        let ftypes: AHashMap<ExprId, TypArc<FnType>> = self
            .ftypes
            .iter()
            .map(|(k, ft)| match ft.seal_with_memo(map, graphs, memo) {
                Some(u) => {
                    changed = true;
                    (*k, TypArc::new(u))
                }
                None => (*k, ft.clone()),
            })
            .collect();
        let aux: AHashMap<ExprId, Box<[Type]>> = self
            .aux
            .iter()
            .map(|(k, ts)| {
                let out: Box<[Type]> = ts
                    .iter()
                    .map(|t| match t.seal_with_memo(map, graphs, memo) {
                        Some(u) => {
                            changed = true;
                            u
                        }
                        None => t.clone(),
                    })
                    .collect();
                (*k, out)
            })
            .collect();
        let formals: Box<[Type]> = self
            .formals
            .iter()
            .map(|t| match t.seal_with_memo(map, graphs, memo) {
                Some(u) => {
                    changed = true;
                    u
                }
                None => t.clone(),
            })
            .collect();
        let copies: AHashMap<ExprId, Box<[(usize, Type)]>> = self
            .copies
            .iter()
            .map(|(k, ps)| {
                let out: Box<[(usize, Type)]> = ps
                    .iter()
                    .map(|(addr, t)| {
                        let new_addr = match map.get(addr) {
                            Some(Type::Scheme(sr)) => {
                                changed = true;
                                sr.slot_addr()
                            }
                            _ => match crate::typ::scheme::remap_slot_addr(graphs, *addr)
                            {
                                Some(na) => {
                                    changed = true;
                                    na
                                }
                                None => *addr,
                            },
                        };
                        match t.seal_with_memo(map, graphs, memo) {
                            Some(u) => {
                                changed = true;
                                (new_addr, u)
                            }
                            None => (new_addr, t.clone()),
                        }
                    })
                    .collect();
                (*k, out)
            })
            .collect();
        let lambdas: AHashMap<ExprId, SArc<DefTable>> = self
            .lambdas
            .iter()
            .map(|(k, child)| match child.sealed_memo(map, graphs, memo) {
                Some(u) => {
                    changed = true;
                    (*k, SArc::new(u))
                }
                None => (*k, child.clone()),
            })
            .collect();
        if !changed {
            return None;
        }
        let mut out = DefTable::with(
            types,
            ftypes,
            aux,
            formals,
            lambdas,
            self.typedefs.clone(),
            self.facts,
            self.calls_own.clone(),
            self.calls_captured.clone(),
            self.captures.clone(),
        );
        out.copies = copies;
        out.qop_takes = self.qop_takes.clone();
        out.ref_binds = self.ref_binds.clone();
        Some(out)
    }

    /// Every type the rows `of` hold, signatures' parts included.
    fn for_each_row(&self, of: &RowsOf, f: &mut impl FnMut(&Type)) {
        for (_, t) in self.types.iter().filter(|(id, _)| of.has(id)) {
            f(t)
        }
        for (_, ts) in self.aux.iter().filter(|(id, _)| of.has(id)) {
            ts.iter().for_each(&mut *f)
        }
        for (_, ft) in self.ftypes.iter().filter(|(id, _)| of.has(id)) {
            ft.for_each_part(&mut |t, _| f(t))
        }
        if let RowsOf::All = of {
            self.formals.iter().for_each(&mut *f)
        }
    }

    /// The rows of the definition's labeled defaults as its check
    /// compiled them: a call's bind types its default from them, as an
    /// instance types its body.
    /// The effect facts of a checked default lambda literal recorded in this table.
    pub(crate) fn default_lambda_facts(&self, id: ExprId) -> Option<LambdaFacts> {
        self.lambdas.get(&id).map(|t| t.facts)
    }

    pub(super) fn record_defaults(
        &mut self,
        defaults: &[Node],
        def_env: &Lexical,
        checked: &Env,
        record_binds: bool,
    ) {
        let mut ids: LPooled<AHashSet<ExprId>> = LPooled::take();
        for n in defaults {
            self.add_rows(n, checked, record_binds, &mut |n| {
                ids.insert(n.spec().id);
            });
        }
        if !ids.is_empty() {
            self.seed_and_own(def_env, checked, RowsOf::Nodes(&ids));
        }
    }

    /// A row for each node of the tree at `root`, `visit`ing each; an id
    /// two nodes share has none.
    fn add_rows(
        &mut self,
        root: &Node,
        checked: &Env,
        record_binds: bool,
        visit: &mut impl FnMut(&Node),
    ) {
        let mut shared: LPooled<AHashSet<ExprId>> = LPooled::take();
        fusion::for_each_node(root, &mut |n| {
            visit(n);
            let id = n.spec().id;
            if self.types.insert(id, n.typ().clone()).is_some() {
                shared.insert(id);
            }
            match n.view() {
                NodeView::Ref(r) if record_binds => {
                    self.ref_binds.insert(id, r.id);
                }
                NodeView::CallSite(cs) => {
                    if let Some(ft) = cs.ftype.as_ref() {
                        self.ftypes.insert(id, ft.clone());
                    }
                    if let Some(copies) = cs.copies() {
                        let pairs = copies.iter().map(|(a, t)| (*a, t.clone()));
                        self.copies.insert(id, pairs.collect());
                    }
                }
                NodeView::Lambda(l) => {
                    let def = l.def_value().downcast_ref::<LambdaDef>();
                    if let Some(t) = def.and_then(|d| d.table.get()) {
                        self.lambdas.insert(id, t.table.clone());
                    }
                }
                NodeView::Select(s) => {
                    self.aux.insert(id, s.aux_types(checked));
                }
                NodeView::Catch(c) => {
                    self.aux.insert(id, c.aux_types(checked));
                }
                NodeView::Bind(b) if b.pattern.single_bind_id().is_none() => {
                    self.aux.insert(id, b.aux_types(checked));
                }
                NodeView::Qop(q) => {
                    self.qop_takes.insert(id, q.takes.clone());
                }
                _ => (),
            }
        });
        for id in shared.drain() {
            self.types.remove(&id);
            self.ftypes.remove(&id);
            self.lambdas.remove(&id);
            self.aux.remove(&id);
            self.copies.remove(&id);
            self.qop_takes.remove(&id);
            self.ref_binds.remove(&id);
        }
    }

    fn own_typedefs(&mut self) {
        let mut cells = crate::typ::PinnedNodeSet::new();
        let mut defs: LPooled<AHashMap<usize, SArc<ResolvedRef>>> = LPooled::take();
        for r in self.typedefs.drain(..) {
            defs.insert(SArc::as_ptr(&r) as usize, r);
        }
        self.for_each_type(&mut |t, _| t.named_defs(&mut cells, &mut defs));
        self.typedefs.extend(defs.drain().map(|(_, r)| r));
    }

    /// Specialize `sig` and `tables.table` together through `tables.outer`
    /// under one `KnownMap` and one `ZonkMemo` so both share the exact same
    /// `SchemeGraph` instances when written to an image.
    pub(crate) fn imaged_with_sig(
        sig: &TypArc<FnType>,
        tables: &Tables,
    ) -> (TypArc<FnType>, SArc<DefTable>) {
        match &tables.outer {
            None => (sig.clone(), tables.table.clone()),
            Some(outer) => bounds::scoped(|| {
                let mut map = outer.materialize();
                let sig_ty = Type::Fn(sig.clone());
                let spec_sig = match &if bounds::scheme(&sig_ty) {
                    bounds::specialize_with(&sig_ty, &mut map.cells, &mut map.schemes)
                } else {
                    sig_ty.rename_with(&map.cells)
                } {
                    Type::Fn(ft) => ft.clone(),
                    _ => unreachable!("specializing a function type"),
                };
                let spec_tbl = tables.table.specialized(&mut map);
                let mut memo = ZonkMemo::input_end();
                let z_sig = match spec_sig.zonk_with(&mut memo) {
                    Some(ft) => TypArc::new(ft),
                    None => spec_sig,
                };
                let z_tbl = SArc::new(spec_tbl.zonk_cow(&mut memo).unwrap_or(spec_tbl));
                (z_sig, z_tbl)
            }),
        }
    }

    /// The table an image carries for `tables`: a lambda an instance
    /// defined has its rows specialized through the enclosing instance's map
    /// already, as its instances read them.
    pub(super) fn imaged(tables: &Tables) -> SArc<DefTable> {
        match &tables.outer {
            None => tables.table.clone(),
            Some(outer) => bounds::scoped(|| {
                let mut map = outer.materialize();
                let spec = tables.table.specialized(&mut map);
                let mut memo = ZonkMemo::input_end();
                SArc::new(spec.zonk_cow(&mut memo).unwrap_or(spec))
            }),
        }
    }

    fn specialized(&self, known: &mut KnownMap) -> DefTable {
        ensure_sufficient(|| {
            let spec_t = |t: &Type, known: &mut KnownMap| {
                if bounds::scheme(t) {
                    bounds::specialize_with(t, &mut known.cells, &mut known.schemes)
                } else {
                    t.rename_with(&known.cells)
                }
            };
            let spec_ft = |ft: &TypArc<FnType>, known: &mut KnownMap| {
                let t = Type::Fn(ft.clone());
                match &spec_t(&t, known) {
                    Type::Fn(ft) => ft.clone(),
                    _ => unreachable!("specializing a function type"),
                }
            };
            let types =
                self.types.iter().map(|(id, t)| (*id, spec_t(t, known))).collect();
            let ftypes =
                self.ftypes.iter().map(|(id, ft)| (*id, spec_ft(ft, known))).collect();
            let aux = self
                .aux
                .iter()
                .map(|(id, ts)| (*id, ts.iter().map(|t| spec_t(t, known)).collect()))
                .collect();
            let formals = self.formals.iter().map(|t| spec_t(t, known)).collect();
            let lambdas = self
                .lambdas
                .iter()
                .map(|(id, t)| (*id, SArc::new(t.specialized(known))))
                .collect();
            let mut table = DefTable::with(
                types,
                ftypes,
                aux,
                formals,
                lambdas,
                self.typedefs.clone(),
                self.facts,
                self.calls_own.clone(),
                self.calls_captured.clone(),
                self.captures.clone(),
            );
            table.qop_takes = self.qop_takes.clone();
            table.ref_binds = self.ref_binds.clone();
            table.own_typedefs();
            table
        })
    }

    pub(super) fn record_expr(
        &self,
        e: &Expr,
        share: Option<&BodyShare>,
        seen: &mut AHashSet<ExprId>,
        out: &mut Vec<ExprTypeSite>,
    ) {
        ensure_sufficient(|| {
            if let Some(t) = self.types.get(&e.id) {
                out.push(ExprTypeSite {
                    ori: e.ori.clone(),
                    pos: e.pos,
                    end: e.end.get(),
                    typ: t.snapshot(),
                    cell: matches!(t, Type::TVar(_) | Type::Scheme(_)),
                    bind: self.ref_binds.get(&e.id).copied(),
                });
            }
            if let ExprKind::Lambda(lam) = &e.kind {
                if let Some(inner_table) = self.lambdas.get(&e.id) {
                    let inner_share =
                        share.and_then(|s| s.lock().literals.get(&e.id).cloned());
                    for a in lam.args.iter() {
                        if let Some(d) = a.kind.default() {
                            inner_table.record_expr(d, inner_share.as_ref(), seen, out);
                        }
                    }
                    if let LambdaBody::Expr(body) = &lam.body {
                        inner_table.record_expr(body, inner_share.as_ref(), seen, out);
                    }
                }
                return;
            }
            if let Some(lowered) =
                share.and_then(|s| s.lock().lowerings.get(&e.id).cloned())
                && seen.insert(e.id)
            {
                self.record_expr(&lowered, share, seen, out);
                return;
            }
            e.for_each_child(&mut |c| self.record_expr(c, share, seen, out));
        })
    }

    fn image_encode(
        table: &SArc<DefTable>,
        buf: &mut impl BufMut,
    ) -> Result<(), PackError> {
        let key = SArc::as_ptr(table) as usize;
        image::object_encode(
            &key,
            |k| (*k, table.clone()),
            |e| &mut e.ext::<image::Compiled>().def_tables,
            buf,
            |buf| {
                encode_varint(table.types.len() as u64, buf);
                for (id, t) in table.types.iter() {
                    id.encode(buf)?;
                    t.encode(buf)?;
                }
                encode_varint(table.ftypes.len() as u64, buf);
                for (id, ft) in table.ftypes.iter() {
                    id.encode(buf)?;
                    (**ft).encode(buf)?;
                }
                encode_varint(table.aux.len() as u64, buf);
                for (id, ts) in table.aux.iter() {
                    id.encode(buf)?;
                    encode_varint(ts.len() as u64, buf);
                    for t in ts.iter() {
                        t.encode(buf)?;
                    }
                }
                encode_varint(table.formals.len() as u64, buf);
                for t in table.formals.iter() {
                    t.encode(buf)?;
                }
                encode_varint(table.lambdas.len() as u64, buf);
                for (id, l) in table.lambdas.iter() {
                    id.encode(buf)?;
                    Self::image_encode(l, buf)?;
                }
                encode_varint(table.typedefs.len() as u64, buf);
                for r in table.typedefs.iter() {
                    image::resolved_encode(r, buf)?;
                }
                encode_varint(table.captures.len() as u64, buf);
                for capture in &table.captures {
                    capture.encode(buf)?;
                }
                table.facts.encode(buf)?;
                encode_varint(table.calls_own.len() as u64, buf);
                for i in table.calls_own.iter() {
                    i.encode(buf)?;
                }
                encode_varint(table.calls_captured.len() as u64, buf);
                for (source, i) in table.calls_captured.iter() {
                    source.encode(buf)?;
                    i.encode(buf)?;
                }
                let taken = |t: &QopTakes| t.taken();
                encode_varint(
                    table.qop_takes.values().filter_map(taken).count() as u64,
                    buf,
                );
                for (id, takes) in table.qop_takes.iter() {
                    if let Some(taken) = takes.taken() {
                        id.encode(buf)?;
                        taken_encode(taken, buf)?;
                    }
                }
                Ok(())
            },
        )
    }

    fn image_decode(buf: &mut impl Buf) -> Result<SArc<DefTable>, PackError> {
        graphix_types::image::with_decode_depth(|| {
            ensure_sufficient(|| {
                image::foreign_decode(
                    buf,
                    |sub| {
                        let n = image::count_decode(sub)?;
                        let mut types = AHashMap::with_capacity(image::prealloc(n));
                        for _ in 0..n {
                            types.insert(ExprId::decode(sub)?, Type::decode(sub)?);
                        }
                        let n = image::count_decode(sub)?;
                        let mut ftypes = AHashMap::with_capacity(image::prealloc(n));
                        for _ in 0..n {
                            ftypes.insert(
                                ExprId::decode(sub)?,
                                TypArc::new(FnType::decode(sub)?),
                            );
                        }
                        let n = image::count_decode(sub)?;
                        let mut aux = AHashMap::with_capacity(image::prealloc(n));
                        for _ in 0..n {
                            let id = ExprId::decode(sub)?;
                            let m = image::count_decode(sub)?;
                            let mut ts = Vec::with_capacity(image::prealloc(m));
                            for _ in 0..m {
                                ts.push(Type::decode(sub)?);
                            }
                            aux.insert(id, ts.into_boxed_slice());
                        }
                        let n = image::count_decode(sub)?;
                        let mut formals = Vec::with_capacity(image::prealloc(n));
                        for _ in 0..n {
                            formals.push(Type::decode(sub)?);
                        }
                        let formals = formals.into_boxed_slice();
                        let n = image::count_decode(sub)?;
                        let mut lambdas = AHashMap::with_capacity(image::prealloc(n));
                        for _ in 0..n {
                            lambdas
                                .insert(ExprId::decode(sub)?, Self::image_decode(sub)?);
                        }
                        let n = image::count_decode(sub)?;
                        let mut typedefs = Vec::with_capacity(image::prealloc(n));
                        for _ in 0..n {
                            typedefs.push(image::resolved_decode(sub)?);
                        }
                        let n = image::count_decode(sub)?;
                        let mut captures = Vec::with_capacity(image::prealloc(n));
                        for _ in 0..n {
                            captures.push(Pack::decode(sub)?);
                        }
                        let captures = captures.into_boxed_slice();
                        let facts = LambdaFacts::decode(sub)?;
                        let n = image::count_decode(sub)?;
                        let mut calls_own = Vec::with_capacity(image::prealloc(n));
                        for _ in 0..n {
                            calls_own.push(u32::decode(sub)?);
                        }
                        let calls_own = calls_own.into_boxed_slice();
                        let n = image::count_decode(sub)?;
                        let mut calls_captured = Vec::with_capacity(image::prealloc(n));
                        for _ in 0..n {
                            calls_captured
                                .push((ExprId::decode(sub)?, u32::decode(sub)?));
                        }
                        let calls_captured = calls_captured.into_boxed_slice();
                        let n = image::count_decode(sub)?;
                        let mut qop_takes = AHashMap::with_capacity(image::prealloc(n));
                        for _ in 0..n {
                            let id = ExprId::decode(sub)?;
                            let taken = taken_decode(sub)?;
                            qop_takes.insert(id, QopTakes::Known(taken));
                        }
                        let mut table = DefTable::with(
                            types,
                            ftypes,
                            aux,
                            formals,
                            lambdas,
                            typedefs,
                            facts,
                            calls_own,
                            calls_captured,
                            captures,
                        );
                        table.qop_takes = qop_takes;
                        Ok(SArc::new(table))
                    },
                    |b| Self::image_decode(b),
                )
            })
        })
    }
}

/// A definition's check tables as an image writes them, `None` for a
/// definition with none. Captures are written eagerly beside the lazy
/// table reference so cycle-0 `Lambda::update` does not force uncalled
/// definitions to decode their `DefTable`.
pub(crate) fn tables_encode(
    tables: Option<(&Tables, &SArc<DefTable>)>,
    buf: &mut impl BufMut,
) -> Result<(), PackError> {
    match tables {
        None => Ok(buf.put_u8(0)),
        Some((t, imaged)) => {
            buf.put_u8(1);
            encode_varint(t.table.captures.len() as u64, buf);
            for capture in &t.table.captures {
                capture.encode(buf)?;
            }
            DefTable::image_encode(imaged, buf)
        }
    }
}

/// A restored definition's tables are read from the image by its first
/// instance; its captures are read eagerly for cycle-0 `Lambda::update`.
pub(crate) fn tables_decode(buf: &mut impl Buf) -> Result<DefTables, PackError> {
    if !buf.has_remaining() {
        return Err(PackError::BufferShort);
    }
    match buf.get_u8() {
        0 => Ok(DefTables::default()),
        1 => {
            let n = image::count_decode(buf)?;
            let mut captures = Vec::with_capacity(image::prealloc(n));
            for _ in 0..n {
                captures.push(Pack::decode(buf)?);
            }
            let ord = image::object_ref(buf)?;
            let decoder =
                image::decoding(|d| d.shared()).ok_or(PackError::InvalidFormat)?;
            Ok(DefTables {
                tables: OnceLock::new(),
                zonked: OnceLock::new(),
                zonked_clean: AtomicBool::new(false),
                imaged: Some((decoder, ord)),
                imaged_captures: Some(captures.into_boxed_slice()),
            })
        }
        _ => Err(PackError::UnknownTag),
    }
}

pub(super) fn decode_lazy<T: Clone + Send + Sync + 'static>(
    imaged: &(Weak<Mutex<ImageDecoder>>, u32),
    full: impl FnOnce(&mut &[u8]) -> Result<T, PackError>,
) -> Result<Option<T>, PackError> {
    let (decoder, ord) = imaged;
    image::decode_lazy_with(decoder, || image::foreign_at(*ord, full))
}

/// A definition's check tables: set by its check, or, for a definition
/// restored from an image, read from it when an instance first asks.
#[derive(Debug, Default)]
pub struct DefTables {
    tables: OnceLock<Tables>,
    zonked: OnceLock<Tables>,
    /// Set once a final input-end zonk saw `tables` loaded with no changes
    /// and no unbound cells, so repeated zonks skip in O(1).
    zonked_clean: AtomicBool,
    imaged: Option<(Weak<Mutex<ImageDecoder>>, u32)>,
    imaged_captures: Option<Box<[Captured]>>,
}

impl DefTables {
    pub(crate) fn zonk(&self, memo: &mut ZonkMemo) {
        if self.zonked.get().is_some() || self.zonked_clean.load(Ordering::Acquire) {
            return;
        }
        let Some(ts) = self.tables.get() else { return };
        let before_unbound = memo.unbound_seen();
        let z_table = ts.table.zonk_cow(memo);
        let z_outer = ts.outer.as_ref().and_then(|o| o.zonk(memo));
        if z_table.is_some() || z_outer.is_some() {
            let _ = self.zonked.set(Tables {
                table: z_table.map(SArc::new).unwrap_or_else(|| ts.table.clone()),
                outer: z_outer.or_else(|| ts.outer.clone()),
            });
        } else if memo.is_final()
            && memo.unbound_seen() == before_unbound
            && (memo.is_settled() || !ts.has_slot_refs())
        {
            self.zonked_clean.store(true, Ordering::Release);
        }
    }

    pub(crate) fn get(&self) -> Option<&Tables> {
        if let Some(t) = self.zonked.get() {
            return Some(t);
        }
        if let Some(t) = self.tables.get() {
            return Some(t);
        }
        let imaged = self.imaged.as_ref()?;
        match decode_lazy(imaged, |b| DefTable::image_decode(b)) {
            Ok(Some(table)) => self.set(Tables { table, outer: None }),
            Ok(None) => (),
            Err(e) => log::error!("a restored definition's tables did not decode: {e:?}"),
        }
        self.tables.get()
    }

    pub(super) fn captures(&self) -> Option<&[Captured]> {
        if let Some(c) = self.imaged_captures.as_deref() {
            return Some(c);
        }
        self.tables.get().map(|t| &*t.table.captures)
    }

    pub(crate) fn set(&self, tables: Tables) {
        let _ = self.tables.set(tables);
    }

    #[cfg(test)]
    pub(crate) fn is_loaded(&self) -> bool {
        self.tables.get().is_some()
    }
}

/// An instance's view of its definition's [`DefTable`]: each row
/// instantiated through one cell map, which starts from the definition's
/// signature unified with the instance's.
#[derive(Debug, Clone)]
pub struct InstanceTypes {
    pub(super) tables: Tables,
    pub(super) known: Known,
    pub(super) ground: Option<SArc<GroundInstance>>,
}

/// The copy the instance at `instance` holds of each open cell of its
/// definition's signature `def`, by the cell's address, fixed by the
/// instance's type: a scheme's cells, or where no check made `def` generic
/// the cells a definition owns ([`bounds::instance_of_owned`]). `None`
/// when the instance's signature does not hold the definition's.
fn instance_cells(
    ctx: &CompileCtx,
    def: &TypArc<FnType>,
    instance: &TypArc<FnType>,
    leaves: &[ArcStr],
) -> Option<AHashMap<usize, TVar>> {
    let def = Type::Fn(def.clone());
    let at = Type::Fn(instance.clone());
    let fit = match bounds::scheme(&def) {
        true => bounds::instance(&ctx.env, &def, &at, leaves),
        false => bounds::instance_of_owned(&ctx.env, &def, &at, leaves),
    };
    fit.inspect_err(|e| bounds::debug(|| format!("instance of {def} at {at}: {e:#}")))
        .ok()
}

/// Debug audit verifying that `bounds::instance` derives the same static
/// call signature `InstanceTypes::copied` accepted from live `typecheck0`
/// copies, without building a `GroundInstance` cache entry.
#[cfg(debug_assertions)]
pub(super) fn audit_derive(
    ctx: &CompileCtx,
    def: &TypArc<FnType>,
    instance: &TypArc<FnType>,
) -> Result<()> {
    match instance_cells(ctx, def, instance, &[]) {
        Some(_) => Ok(()),
        None => crate::format_with_flags(crate::PrintFlag::DerefTVars, || {
            bail!("an instance at {instance} of a definition typed {def}")
        }),
    }
}

/// Resolve `v` through `known`, following `TVar` binding chains (e.g.
/// contracted pass-through cells) so each hop checks `known`.
fn rename_tvar(known: &AHashMap<usize, TVar>, v: &TVar) -> TVar {
    let mut cur = v.clone();
    loop {
        if let Some(hit) = known.get(&cur.cell_addr()) {
            return hit.clone();
        }
        match &cur.binding() {
            Some(Type::TVar(next)) if !next.same_cell(&cur) => cur = next.clone(),
            _ => return cur,
        }
    }
}

/// Compose an enclosing instance's cell and scheme map `outer` with this
/// instance's `own` map so every nested lookup and `specialize` sees both
/// without mutating `outer`.
// CR claude for claude: [perf/medium] This copies every cell and scheme remap of the
// enclosing instance into the map of each nested lambda's instance, and
// `OuterKnown::zonk` builds one more full copy of the same shared `Live` map for each
// nested definition. An instance of a generic function holding L local lambdas
// therefore costs memory quadratic in L: 120 one-line local lambdas and 20 calls take
// 1.8 GB to build against 0.39 GB with `i64` parameters, one call with 400 takes 970 MB
// against 170 MB, and 240 lambdas with 20 calls are killed at a 6 GB limit. At 30
// lambdas the cost is small. Keep the outer map as a shared parent that a lookup falls
// through to, still resolving what it finds there through `own` as this does, and zonk
// a shared `Live` map once per pass, by its Arc. That one zonk has to come after every
// table of the pass is zonked: `forward_slot_types` adds entries only for the graphs
// remapped so far. probe:
// design/review-2026-12-26/repro/t-scheme-nested-known-copies.py (t-scheme-02)
fn compose_known(outer: Option<&OuterKnown>, mut own: AHashMap<usize, TVar>) -> Known {
    let mut schemes = SchemeRemapMap::default();
    if let Some(outer) = outer {
        match outer {
            OuterKnown::Live(outer) => {
                let outer = outer.lock();
                for (&addr, tv) in outer.cells.iter() {
                    let target = own
                        .get(&tv.cell_addr())
                        .cloned()
                        .or_else(|| match tv.binding() {
                            Some(Type::Scheme(ref sr)) => {
                                own.get(&sr.slot_addr()).cloned()
                            }
                            _ => None,
                        })
                        .unwrap_or_else(|| tv.clone());
                    own.entry(addr).or_insert(target);
                }
                schemes.extend(
                    outer
                        .schemes
                        .iter()
                        .filter(|(k, v)| !v.is_identity_key(**k))
                        .map(|(&k, v)| (k, v.clone())),
                );
            }
            OuterKnown::Zonked(zk) => {
                for (&addr, t) in zk.types.iter() {
                    let target = match t {
                        Type::Scheme(sr) => own
                            .get(&sr.slot_addr())
                            .cloned()
                            .unwrap_or_else(|| TVar::bound(t.clone())),
                        _ => TVar::bound(t.clone()),
                    };
                    own.entry(addr).or_insert(target);
                }
                schemes.extend(
                    zk.schemes
                        .iter()
                        .filter(|(k, v)| !v.is_identity_key(**k))
                        .map(|(&k, v)| (k, v.clone())),
                );
            }
        }
    }
    SArc::new(Mutex::new(KnownMap { cells: own, schemes }))
}

/// Whether a concrete top-level signature is safe to memoize across
/// activations: ground, with no nested function provenance (`lambda_ids`) or
/// abstract types whose core-trait impls can change across dynamic loads.
fn cacheable_ground_signature(env: &Env, ft: &FnType) -> bool {
    !ft.has_unbound()
        && ft.args.iter().all(|a| !a.typ.holds_fn(env) && !a.typ.holds_abstract(env))
        && ft.vargs.as_ref().is_none_or(|v| !v.holds_fn(env) && !v.holds_abstract(env))
        && !ft.rtype.holds_fn(env)
        && !ft.rtype.holds_abstract(env)
        && !ft.throws.holds_fn(env)
        && !ft.throws.holds_abstract(env)
}

impl InstanceTypes {
    /// The types of `def`'s default of the label `name`, at `root`, as its
    /// check recorded them, each open cell its definition owns copied.
    /// Where the check was by bounds they are the scheme's, and the
    /// default's are those of the instance `site` calls.
    pub(crate) fn of_default(
        ctx: &CompileCtx,
        def: &LambdaDef,
        name: &ArcStr,
        root: ExprId,
        site: Option<&FnType>,
    ) -> Result<Self> {
        // a default the compile rewrites (a seq, a trait method named as a
        // value) has its rows at the rewrite's root

        let root = {
            let shared = def.shared.get().lock();
            let mut id = root;
            for _ in 0..64 {
                let Some(e) = shared.lowerings.get(&id) else { break };
                let mut cur = e;
                while let ExprKind::Fresh(c) | ExprKind::SeqAwait(c) = &cur.kind {
                    cur = c;
                }
                if cur.id == id {
                    break;
                }
                id = cur.id;
            }
            id
        };
        match def.table.get() {
            Some(tables) if tables.table.types.contains_key(&root) => {
                let own = site
                    .and_then(|site| {
                        let site = TypArc::new(site.clone());
                        instance_cells(ctx, def.sig(), &site, std::slice::from_ref(name))
                    })
                    .unwrap_or_default();
                let known = compose_known(tables.outer.as_ref(), own);
                Ok(Self { tables: tables.clone(), known, ground: None })
            }
            _ => bail!(
                "the default of #{name}, which its definition's check recorded no types of"
            ),
        }
    }

    /// `None` when the instance's signature does not hold the
    /// definition's: a type-system bug, which `instance_types` refuses.
    pub(super) fn new(
        ctx: &CompileCtx,
        tables: Tables,
        def: &TypArc<FnType>,
        instance: &TypArc<FnType>,
    ) -> Option<Self> {
        if tables.outer.is_none() && cacheable_ground_signature(&ctx.env, instance) {
            let hit = tables
                .table
                .ground
                .lock()
                .as_ref()
                .filter(|g| {
                    g.signature.explicit_throws == instance.explicit_throws
                        && g.signature.eq_with_defs_in(instance, &ctx.env)
                })
                .cloned();
            if let Some(ground) = hit {
                let own: AHashMap<usize, TVar> = ground
                    .own
                    .iter()
                    .map(|(&k, t)| (k, TVar::bound(t.clone())))
                    .collect();
                let known = compose_known(None, own);
                return Some(Self { tables, known, ground: Some(ground) });
            }
            let own = instance_cells(ctx, def, instance, &[])?;
            let ground = (!own.is_empty()
                && own.values().all(|v| !Type::TVar(v.clone()).has_unbound())
                && {
                    let mut cells = crate::typ::PinnedNodeSet::new();
                    let mut traits = SmallVec::new();
                    Type::Fn(def.clone()).named_traits(&mut cells, &mut traits);
                    traits.is_empty()
                })
            .then(|| {
                let mut ftypes = AHashMap::with_capacity(tables.table.ftypes.len());
                for (&id, ft) in tables.table.ftypes.iter() {
                    let t = Type::Fn(ft.clone());
                    let all_in_own =
                        bounds::var_addrs_in(&t).iter().all(|a| own.contains_key(a));
                    if !all_in_own {
                        continue;
                    }
                    let mut tmp = own.clone();
                    let mut tmp_schemes = SchemeRemapMap::default();
                    if let Type::Fn(ref inst) = bounds::instantiate_through_with(
                        &t,
                        current_level(),
                        &mut tmp,
                        &mut tmp_schemes,
                    ) {
                        let resolved = match inst.resolve_tvars_opt() {
                            Some(r) => TypArc::new(r),
                            None => inst.clone(),
                        };
                        if !resolved.has_unbound() {
                            ftypes.insert(id, resolved);
                        }
                    }
                }
                let own_types: AHashMap<usize, Type> = own
                    .iter()
                    .map(|(&k, v)| (k, Type::TVar(v.clone()).resolve_tvars()))
                    .collect();
                let g = SArc::new(GroundInstance {
                    signature: TypArc::new(instance.resolve_tvars()),
                    own: own_types,
                    ftypes,
                });
                *tables.table.ground.lock() = Some(g.clone());
                g
            });
            let known = compose_known(None, own);
            return Some(Self { tables, known, ground });
        }
        let own = instance_cells(ctx, def, instance, &[])?;
        let known = compose_known(tables.outer.as_ref(), own);
        Some(Self { tables, known, ground: None })
    }

    /// The types of an instance a call builds through a read of a generic
    /// binding, at the copy of the scheme the read took, which the check
    /// fixed: no second solve need find them again. `None` where the
    /// read's scheme is not the definition's own (a val's declaration is
    /// another).
    pub(super) fn copied(
        table: &SArc<DefTables>,
        def: &TypArc<FnType>,
        copies: &AHashMap<usize, Type>,
    ) -> Option<Self> {
        let tables = table.get()?;
        let sig = Type::Fn(def.clone());
        if !bounds::var_addrs_in(&sig).iter().all(|a| copies.contains_key(a)) {
            return None;
        }
        // a copy the check left open is no instance's types
        if copies.values().any(|t| !bounds::var_addrs_in(t).is_empty()) {
            return None;
        }
        let own: AHashMap<usize, TVar> =
            copies.iter().map(|(&k, t)| (k, TVar::bound(t.clone()))).collect();
        let known = compose_known(tables.outer.as_ref(), own);
        Some(Self { tables: tables.clone(), known, ground: None })
    }

    /// A row read from this definition's check, instantiated through this
    /// instance's composed cell and scheme map.
    pub(super) fn instance_of(&self, t: &Type) -> Type {
        // a row a check by bounds made holds scheme cells: the instance's
        // own, or those of a generic definition inside it
        let mut known = self.known.lock();
        let KnownMap { cells, schemes } = &mut *known;
        if bounds::scheme(t) {
            return bounds::specialize_with(t, cells, schemes);
        }
        bounds::instantiate_through_with(t, current_level(), cells, schemes)
    }

    /// The type of the node at `id` as its definition's check left it,
    /// over the definition's own variables.
    pub(crate) fn definitions(&self, id: ExprId) -> Option<&Type> {
        self.tables.table.types.get(&id)
    }

    /// The type the definition's check settled for the node at `id`.
    pub(crate) fn typ(&mut self, id: ExprId) -> Option<Type> {
        let t = self.tables.table.types.get(&id)?;
        Some(self.instance_of(t))
    }

    /// Bind `typ`, a node's own type, to the row for `id`
    /// ([`Type::take_row`]); false when there is none, or when an open
    /// cell of `typ` found no part of it, and the caller derives the
    /// type. A node of an instance can be born knowing a type its
    /// definition's check widened (`d.domain` born `string` where the
    /// check unified it with a formal's `[Array<i64>, string]`): the
    /// instance's knowledge stands where either holds the other, and the
    /// instance is refused where a closed born type and a closed row are
    /// disjoint.
    pub(crate) fn settle(
        &mut self,
        ctx: &CompileCtx,
        spec: &Expr,
        typ: &mut Type,
    ) -> Result<bool> {
        self.settle_in(&ctx.env, spec.id, typ).at(spec)
    }

    pub(super) fn settle_in(
        &mut self,
        env: &Env,
        id: ExprId,
        typ: &mut Type,
    ) -> Result<bool> {
        let Some(row) = self.typ(id) else { return Ok(false) };
        let born_closed = !typ.has_unbound();
        let Some(applied) = typ.apply_row(&row) else {
            return Ok(false);
        };
        *typ = applied;
        if born_closed
            && !row.has_unbound()
            && !row.contains(env, typ)?
            && !typ.contains(env, &row)?
        {
            return crate::format_with_flags(crate::PrintFlag::DerefTVars, || {
                bail!(
                    "a node of an instance is {typ} where its definition's check settled {row}"
                )
            });
        }
        Ok(true)
    }

    /// What the definition's check found the `?` or `$` at `id` to take off.
    pub(crate) fn qop_taken(&self, id: ExprId) -> Option<Taken> {
        self.tables.table.qop_takes.get(&id)?.taken()
    }

    /// The copy of a generic binding's scheme the definition's call site
    /// at `id` took, as this instance has it: each cell, the scheme's and
    /// the copy's, through the enclosing instance's map, then this one's
    /// (a scheme the body defines is the instance's own copy of it).
    pub(crate) fn call_copies(&mut self, id: ExprId) -> Option<AHashMap<usize, Type>> {
        let pairs = self.tables.table.copies.get(&id)?.clone();
        let mut out = AHashMap::default();
        for (addr, d) in pairs.iter() {
            let inst = self.instance_of(d);
            let known = self.known.lock();
            let key = known
                .cells
                .get(addr)
                .map(|t| t.cell_addr())
                .or_else(|| crate::typ::scheme::remap_slot_addr(&known.schemes, *addr))
                .unwrap_or(*addr);
            let v = match &inst {
                Type::TVar(tv) => Type::TVar(rename_tvar(&known.cells, tv)),
                _ => inst,
            };
            // a copy this instance has not settled is no instance's types
            if !bounds::var_addrs_in(&v).is_empty() {
                return None;
            }
            out.insert(key, v);
        }
        Some(out)
    }

    /// What the node at `id` derived beside its own type, in its order
    /// ([`DefTable::aux`]).
    pub(crate) fn aux(&mut self, id: ExprId) -> Option<SmallVec<[Type; 8]>> {
        let ts = self.tables.table.aux.get(&id)?;
        Some(ts.iter().map(|t| self.instance_of(t)).collect())
    }

    /// Give each name the instance's formals taken apart bind its row
    /// ([`DefTable::formals`]).
    pub(super) fn take_formals(
        &self,
        env: &mut Env,
        formals: &[StructPatternNode],
    ) -> Result<()> {
        let mut rows = self.tables.table.formals.iter();
        let mut updates: LPooled<Vec<(BindId, Type)>> = LPooled::take();
        let mut short = false;
        for_taken_apart(formals, &mut |id| match rows.next() {
            None => short = true,
            Some(row) => {
                if let Some(b) = env.by_id.get(&id) {
                    let inst = self.instance_of(row);
                    let nt = b.typ.apply_row(&inst).unwrap_or(inst);
                    updates.push((id, nt));
                }
            }
        });
        if short || rows.next().is_some() {
            bail!("BUG: an instance's formals and its definition's rows differ")
        }
        for (id, nt) in updates.drain(..) {
            env.retype(id, nt);
        }
        Ok(())
    }

    pub(crate) fn arm_discriminants(
        &self,
        id: ExprId,
        arg: ExprId,
        arms: usize,
    ) -> Option<Arc<ArmDiscriminants>> {
        let table = &self.tables.table;
        table
            .discriminants
            .lock()
            .entry(id)
            .or_insert_with(|| {
                let scrutinee = table.types.get(&arg)?;
                let predicates = table.aux.get(&id)?;
                if scrutinee.has_unbound() || predicates.iter().any(Type::has_unbound) {
                    return None;
                }
                Some(Arc::new(ArmDiscriminants::new(scrutinee.clone(), arms)))
            })
            .clone()
    }

    /// The signature the definition's check settled for the call at `id`.
    pub(crate) fn ftype(&mut self, id: ExprId) -> Option<TypArc<FnType>> {
        if let Some(ft) = self.ground.as_ref().and_then(|g| g.ftypes.get(&id)) {
            return Some(ft.clone());
        }
        let ft = self.tables.table.ftypes.get(&id)?;
        let t = Type::Fn(ft.clone());
        match &self.instance_of(&t) {
            Type::Fn(ft) => Some(match ft.resolve_tvars_opt() {
                Some(r) => TypArc::new(r),
                None => ft.clone(),
            }),
            t => unreachable!("a signature's instance is {t}"),
        }
    }

    /// The tables of the lambda literal at `id` of this instance's body.
    pub(crate) fn lambda(&self, id: ExprId) -> Option<Tables> {
        let table = self.tables.table.lambdas.get(&id)?.clone();
        Some(Tables { table, outer: Some(OuterKnown::Live(self.known.clone())) })
    }
}

#[cfg(test)]
mod zonk_test {
    use super::*;
    use netidx_value::Typ;

    #[test]
    fn def_table_zonk_cow_is_noop_when_clean_and_respects_unbound() {
        let eid = ExprId::new();
        let mut clean = DefTable::default();
        clean.types.insert(eid, Type::Primitive(Typ::I64.into()));
        let mut memo = ZonkMemo::input_end();
        assert!(clean.zonk_cow(&mut memo).is_none());

        let tables = DefTables::default();
        tables.set(Tables { table: SArc::new(clean), outer: None });
        tables.zonk(&mut memo);
        assert!(tables.zonked.get().is_none());
        assert!(tables.zonked_clean.load(Ordering::Relaxed));

        // An unbound TVar must NOT mark `zonked_clean`, so binding it later
        // and re-zonking still replaces it.
        let tv = TVar::empty_named(arcstr::literal!("a"));
        let mut open = DefTable::default();
        open.types.insert(
            eid,
            Type::Tuple(crate::TypSlice::from_iter([
                Type::TVar(tv.clone()),
                Type::Primitive(Typ::I64.into()),
            ])),
        );
        let open_tables = DefTables::default();
        open_tables.set(Tables { table: SArc::new(open), outer: None });
        let mut m1 = ZonkMemo::input_end();
        open_tables.zonk(&mut m1);
        assert!(open_tables.zonked.get().is_none());
        assert!(!open_tables.zonked_clean.load(Ordering::Relaxed));

        tv.bind(Type::Primitive(Typ::Bool.into()));
        let mut m2 = ZonkMemo::input_end();
        open_tables.zonk(&mut m2);
        let z = open_tables.zonked.get().expect("bound TVar must zonk");
        assert!(!z.table.types.get(&eid).unwrap().has_tvar());

        // Tables with external slot refs (`copies`) stay uncached until settled.
        let mut with_copies = DefTable::default();
        with_copies
            .copies
            .insert(eid, Box::from([(42usize, Type::Primitive(Typ::I64.into()))]));
        let copy_tables = DefTables::default();
        copy_tables.set(Tables { table: SArc::new(with_copies), outer: None });
        let mut m3 = ZonkMemo::input_end();
        copy_tables.zonk(&mut m3);
        assert!(!copy_tables.zonked_clean.load(Ordering::Acquire));
        let mut m4 = ZonkMemo::settled();
        copy_tables.zonk(&mut m4);
        assert!(copy_tables.zonked_clean.load(Ordering::Acquire));
    }

    #[test]
    fn outer_known_zonked_is_noop_when_clean() {
        let mut types = AHashMap::default();
        types.insert(1usize, Type::Primitive(Typ::I64.into()));
        let ok = OuterKnown::Zonked(SArc::new(ZonkedKnown {
            types,
            schemes: SchemeRemapMap::default(),
        }));
        let mut memo = ZonkMemo::input_end();
        assert!(ok.zonk(&mut memo).is_none());

        let tv = TVar::empty_named(arcstr::literal!("b"));
        tv.bind(Type::Primitive(Typ::Bool.into()));
        let mut dirty_types = AHashMap::default();
        dirty_types.insert(2usize, Type::TVar(tv));
        let dirty = OuterKnown::Zonked(SArc::new(ZonkedKnown {
            types: dirty_types,
            schemes: SchemeRemapMap::default(),
        }));
        let z = dirty.zonk(&mut memo).expect("bound TVar in OuterKnown must zonk");
        let OuterKnown::Zonked(zk) = z else { panic!("expected Zonked") };
        assert_eq!(zk.types.get(&2usize), Some(&Type::Primitive(Typ::Bool.into())));
    }
}
