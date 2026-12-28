//! Immutable scheme and settled-provenance types:
//! - `Type::Settled(Arc<Settled>)`: provenance tombstone for a cell settled to
//!   `Type::Bottom` or fixed solely from its upper bounds when an earlier input
//!   ended (or fixed from upper bounds during a check so defaulted-label checks
//!   can still see `demanded`).
//! - `Type::Scheme(SchemeRef)`: immutable quantified scheme variable living in a
//!   sealed `Arc<SchemeGraph>` (acyclic via `Type::Local(u32)` back-references
//!   inside its private tables; nested schemes that reference an enclosing
//!   scheme's slots and are reached by it are absorbed as child scopes inside
//!   the enclosing `SchemeGraph` so `Arc<SchemeGraph>` is always a strict DAG).

use super::{
    Bound, DefaultType, FnType, Mutability, NodeKey, PinnedKeySet, PinnedNodeSet,
    RIGID_LOCAL_BIT, RewriteMemo, TVar, Type,
    bounds::{self, Arm, Left, Made, Template, Use},
    setops::strictly_identical,
    tvar::{AtLevel, Level},
};
use crate::{
    TypSlice, TypeFlags,
    env::{Env, TraitMethodRef},
    expr::ModPath,
    image::{PREALLOC_CAP, decode_count, slice_encode},
    stack::ensure_sufficient,
};
use ahash::{AHashMap, AHashSet};
use anyhow::Result;
use arcstr::ArcStr;
use bytes::{Buf, BufMut};
use netidx_core::pack::{Pack, PackError, decode_varint, encode_varint, varint_len};
use poolshark::local::LPooled;
use smallvec::SmallVec;
use std::{
    borrow::Cow,
    cell::RefCell,
    cmp::Ordering,
    fmt,
    hash::{Hash, Hasher},
    ops::ControlFlow,
    sync::atomic::{AtomicU64, Ordering as AtomicOrdering},
};
use triomphe::Arc;

netidx_core::atomic_id!(SettledId);
netidx_core::atomic_id!(SchemeGraphId);

static NEXT_SCHEME_SLOT: AtomicU64 = AtomicU64::new(1);

/// Immutable provenance tombstone for a settled `Bottom` or upper-bound-fixed
/// (`demanded`) cell.
#[derive(Debug, Clone)]
pub struct Settled {
    pub id: SettledId,
    pub name: ArcStr,
    pub typ: Type,
    pub above: Box<[Type]>,
    pub demanded: bool,
    pub at_input_end: bool,
    pub flags: TypeFlags,
}

impl Settled {
    pub fn with_parts(
        id: SettledId,
        name: ArcStr,
        typ: Type,
        above: Box<[Type]>,
        demanded: bool,
        at_input_end: bool,
    ) -> Arc<Self> {
        let mut flags = typ.type_flags();
        for b in above.iter() {
            flags |= b.type_flags();
        }
        Arc::new(Self { id, name, typ, above, demanded, at_input_end, flags })
    }

    pub fn bottom(name: ArcStr, above: impl IntoIterator<Item = Type>) -> Arc<Self> {
        Self::with_parts(
            SettledId::new(),
            name,
            Type::Bottom,
            above.into_iter().collect(),
            false,
            true,
        )
    }

    pub fn demanded(
        name: ArcStr,
        typ: Type,
        above: impl IntoIterator<Item = Type>,
        at_input_end: bool,
    ) -> Arc<Self> {
        Self::with_parts(
            SettledId::new(),
            name,
            typ,
            above.into_iter().collect(),
            true,
            at_input_end,
        )
    }

    /// Same provenance tombstone marked settled at its input's end.
    pub fn with_input_end(&self) -> Arc<Self> {
        Arc::new(Self {
            id: self.id,
            name: self.name.clone(),
            typ: self.typ.clone(),
            above: self.above.clone(),
            demanded: self.demanded,
            at_input_end: true,
            flags: self.flags,
        })
    }

    #[inline]
    pub fn is_bottom(&self) -> bool {
        matches!(self.typ, Type::Bottom)
    }

    #[inline]
    pub fn is_settled_bottom(&self) -> bool {
        self.at_input_end && self.is_bottom()
    }

    #[inline]
    pub fn is_settled_undecided(&self) -> bool {
        self.at_input_end && (self.is_bottom() || self.demanded)
    }

    #[inline]
    pub fn addr(&self) -> usize {
        (self as *const Self).addr()
    }
}

thread_local! {
    static MAP_TYPES_VISITING: RefCell<SmallVec<[SchemeGraphId; 8]>> =
        const { RefCell::new(SmallVec::new_const()) };
}

struct MapTypesVisit;

impl MapTypesVisit {
    fn enter(key: SchemeGraphId) -> Option<Self> {
        MAP_TYPES_VISITING.with_borrow_mut(|v| {
            if v.contains(&key) {
                None
            } else {
                v.push(key);
                Some(Self)
            }
        })
    }
}

impl Drop for MapTypesVisit {
    fn drop(&mut self) {
        MAP_TYPES_VISITING.with_borrow_mut(|v| {
            v.pop();
        });
    }
}

/// Whether `tv` still names a variable cell (unbound, forwarded to an unbound
/// cell, or bound to a scheme/rigid variable) rather than a composite type.
fn is_cell_ref(tv: &TVar) -> bool {
    if !tv.is_bound() {
        return true;
    }
    let mut cur = tv.clone();
    let mut steps = 0u32;
    loop {
        if !cur.is_bound() {
            return true;
        }
        steps += 1;
        if steps > 1024 {
            return false;
        }
        let next = cur.peek(|c| match &c.binding {
            Some(Type::TVar(u)) => Ok(Some(u.clone())),
            Some(Type::Scheme(_)) | None => Ok(None),
            Some(_) => Err(()),
        });
        match next {
            Ok(Some(u)) => cur = u,
            Ok(None) => return true,
            Err(()) => return false,
        }
    }
}

/// Whether `t` is a cell reference that belongs in `feeders`/`sinks`/`from`.
fn is_bind_cell(t: &Type) -> bool {
    match t {
        Type::TVar(tv) => is_cell_ref(tv),
        Type::Scheme(_) => true,
        Type::Local(idx) if *idx & RIGID_LOCAL_BIT == 0 => true,
        _ => false,
    }
}

#[derive(Clone, Copy)]
enum BindRole {
    Feeder,
    Sink,
    From,
}

#[allow(clippy::too_many_arguments)]
fn rewrite_slot_binds<S>(
    bs: &[SchemeBind],
    role: BindRole,
    changed: &mut bool,
    lower_vec: &mut Vec<Type>,
    lower_has_local: &mut bool,
    bounds_vec: &mut Vec<Type>,
    bounds_has_local: &mut bool,
    state: &mut S,
    mut rewrite_bind: impl FnMut(&mut S, &SchemeBind) -> Option<SchemeBind>,
    mut rewrite_ty: impl FnMut(&mut S, &Type) -> Option<Type>,
) -> SmallVec<[SchemeBind; 1]> {
    let mut out = SmallVec::with_capacity(bs.len());
    for b in bs.iter() {
        let (nb, hit) = match rewrite_bind(state, b) {
            Some(nb) => {
                *changed = true;
                (nb, true)
            }
            None => (b.clone(), false),
        };
        match nb {
            SchemeBind::External(t) if !is_bind_cell(&t) => {
                *changed = true;
                let (dest, has_local, skip) = match role {
                    BindRole::From => continue,
                    BindRole::Feeder => (&mut *lower_vec, &mut *lower_has_local, false),
                    BindRole::Sink => (&mut *bounds_vec, &mut *bounds_has_local, true),
                };
                let t = if hit && !matches!(t, Type::TVar(_)) {
                    t
                } else {
                    rewrite_ty(state, &t).unwrap_or(t)
                };
                let trivial = match skip {
                    false => matches!(t, Type::Bottom),
                    true => matches!(t, Type::Any),
                };
                if !trivial && !dest.iter().any(|x| strictly_identical(x, &t)) {
                    *has_local |= type_has_local(&t);
                    dest.push(t);
                }
            }
            nb => out.push(nb),
        }
    }
    out
}

/// Globally unique identity of a sealed scheme variable: `(graph, slot)`.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct SchemeId(pub SchemeGraphId, pub u32);

impl Pack for SchemeRef {
    fn encoded_len(&self) -> usize {
        crate::image::scheme_ref_len(self)
    }

    fn encode(&self, buf: &mut impl BufMut) -> Result<(), PackError> {
        crate::image::scheme_ref_encode(self, buf)
    }

    fn decode(buf: &mut impl Buf) -> Result<Self, PackError> {
        crate::image::scheme_ref_decode(buf)
    }
}

/// A variable binding inside a sealed [`SchemeGraph`]'s private tables: either a
/// sibling slot of this graph (`Local`) or an external variable/type from an
/// enclosing scope (`External`).
#[derive(Debug, Clone)]
pub enum SchemeBind {
    Local(u32),
    External(Type),
}

impl Pack for SchemeBind {
    fn encoded_len(&self) -> usize {
        1 + match self {
            SchemeBind::Local(slot) => varint_len(*slot as u64),
            SchemeBind::External(t) => t.encoded_len(),
        }
    }

    fn encode(&self, buf: &mut impl BufMut) -> Result<(), PackError> {
        match self {
            SchemeBind::Local(slot) => {
                buf.put_u8(0);
                encode_varint(*slot as u64, buf);
                Ok(())
            }
            SchemeBind::External(t) => {
                buf.put_u8(1);
                t.encode(buf)
            }
        }
    }

    fn decode(buf: &mut impl Buf) -> Result<Self, PackError> {
        match u8::decode(buf)? {
            0 => Ok(SchemeBind::Local(
                u32::try_from(decode_varint(buf)?)
                    .map_err(|_| PackError::InvalidFormat)?,
            )),
            1 => Ok(SchemeBind::External(Type::decode(buf)?)),
            _ => Err(PackError::InvalidFormat),
        }
    }
}

/// A deferred use carried by a slot of a sealed [`SchemeGraph`]. Internal
/// references to sibling slots appear as `Type::Local(u32)` /
/// `SchemeBind::Local(u32)`.
#[derive(Debug, Clone)]
pub enum SchemeUse {
    Field {
        field: ArcStr,
        out: Type,
        write: bool,
    },
    Index {
        i: usize,
        out: Type,
        write: bool,
        from: ModPath,
    },
    Element {
        out: Type,
    },
    Call {
        args: SmallVec<[(Option<ArcStr>, Type); 4]>,
        out: Type,
        throws: Type,
    },
    With {
        fields: SmallVec<[(ArcStr, Type); 2]>,
        out: Type,
    },
    Write {
        value: Type,
    },
    Routed(Arc<Template<SchemeBind>>),
    Method {
        method: TraitMethodRef,
        name: ArcStr,
        typings: Box<[Type]>,
        receiver: usize,
        at: usize,
        args: SmallVec<[(Option<ArcStr>, Type); 4]>,
        out: Type,
        throws: Type,
    },
}

/// A deferred instance check carried by a sealed [`SchemeGraph`], stored once
/// on the graph and referenced by slot index from each triggering slot.
#[derive(Debug, Clone)]
pub enum SchemeLeft {
    Held(Type, Type),
    Compared(Type, Type, bool),
    Asked(Type, SmallVec<[Type; 1]>, ArcStr),
    Single(SchemeBind),
    Waiting(Arc<Template<SchemeBind>>, Type),
}

#[derive(Debug, Clone)]
pub(crate) struct SchemeSlot {
    pub(crate) name: ArcStr,
    /// Declared upper bounds followed by inferred upper bounds.
    pub(crate) bounds: Box<[Type]>,
    pub(crate) declared_len: u32,
    pub(crate) bounds_has_local: bool,
    pub(crate) lower: Box<[Type]>,
    pub(crate) lower_has_local: bool,
    pub(crate) feeders: SmallVec<[SchemeBind; 1]>,
    pub(crate) sinks: SmallVec<[SchemeBind; 1]>,
    pub(crate) from: SmallVec<[SchemeBind; 1]>,
    pub(crate) uses: SmallVec<[(SchemeUse, bool, Option<Made>); 1]>,
    /// Indices into [`SchemeGraph::left`].
    pub(crate) left: SmallVec<[u32; 0]>,
    pub(crate) from_solver: bool,
    pub(crate) made: bool,
    pub(crate) demanded: bool,
    pub(crate) copied: bool,
    pub(crate) root_negative: bool,
    /// Precomputed `copy_frozen` decision for this slot, if no instance can
    /// change its value.
    pub(crate) frozen_value: Option<Type>,
}

const _: () = assert!(std::mem::align_of::<SchemeSlot>() >= 8);

const EXTERNAL_VAR_FLAGS: TypeFlags = TypeFlags::TVAR
    .union(TypeFlags::RIGID)
    .union(TypeFlags::SCHEME)
    .union(TypeFlags::SETTLED)
    .union(TypeFlags::RIGID_LOCAL);

/// Immutable constraint graph of a sealed generic scheme. Sibling references
/// use `Type::Local(u32)` / `SchemeBind::Local(u32)`, so a `SchemeGraph` never
/// owns an `Arc` cycle to itself.
#[derive(Debug)]
pub struct SchemeGraph {
    pub(crate) id: SchemeGraphId,
    /// Monotonic base index for [`Self::slot_addr`] (never reused after drop).
    pub(crate) slot_base: u64,
    pub(crate) slots: Box<[SchemeSlot]>,
    pub(crate) left: Box<[SchemeLeft]>,
    /// Union of [`TypeFlags`] (minus `LOCAL`) over every external type stored
    /// in `slots` and `left`.
    pub(crate) external_flags: TypeFlags,
}

/// Handle to one immutable quantified scheme variable inside an
/// `Arc<SchemeGraph>`.
#[derive(Clone)]
pub struct SchemeRef {
    pub(crate) graph: Arc<SchemeGraph>,
    pub(crate) slot: u32,
    pub(crate) name: ArcStr,
}

/// How an old `SchemeGraph` maps onto a rewritten or absorbed `SchemeGraph`:
/// `old_slot` becomes `remap[old_slot]` (or `offset + old_slot` when `remap` is
/// `None`) in `graph`.
#[derive(Debug, Clone)]
pub struct SchemeRemap {
    pub graph: Arc<SchemeGraph>,
    pub offset: u32,
    pub slots: Option<Box<[u32]>>,
    pub(crate) old_slot_base: u64,
    pub(crate) old_slots_len: u32,
}

impl SchemeRemap {
    pub fn whole(graph: Arc<SchemeGraph>, offset: u32) -> Self {
        let old_slot_base = graph.slot_base;
        let old_slots_len = graph.slots.len() as u32;
        Self { graph, offset, slots: None, old_slot_base, old_slots_len }
    }

    pub fn from_graph(old: &SchemeGraph, graph: Arc<SchemeGraph>, offset: u32) -> Self {
        Self {
            graph,
            offset,
            slots: None,
            old_slot_base: old.slot_base,
            old_slots_len: old.slots.len() as u32,
        }
    }

    pub fn from_slots(
        old: &SchemeGraph,
        graph: Arc<SchemeGraph>,
        slots: Box<[u32]>,
    ) -> Self {
        Self {
            graph,
            offset: 0,
            slots: Some(slots),
            old_slot_base: old.slot_base,
            old_slots_len: old.slots.len() as u32,
        }
    }

    #[inline]
    pub fn is_identity(&self, g: &Arc<SchemeGraph>) -> bool {
        self.slots.is_none() && self.offset == 0 && self.graph.id == g.id
    }

    #[inline]
    pub fn is_identity_key(&self, key: SchemeGraphId) -> bool {
        self.slots.is_none() && self.offset == 0 && self.graph.id == key
    }

    /// Compose `self` (`A -> B`) with `next` (`B -> C`) into `A -> C`.
    pub fn compose(&self, next: &Self) -> Self {
        let old_slot_base = self.old_slot_base;
        let old_slots_len = self.old_slots_len;
        match (&self.slots, &next.slots) {
            (None, None) => Self {
                graph: next.graph.clone(),
                offset: self.offset + next.offset,
                slots: None,
                old_slot_base,
                old_slots_len,
            },
            (Some(s), None) => Self {
                graph: next.graph.clone(),
                offset: 0,
                slots: Some(
                    s.iter()
                        .map(|&v| if v == u32::MAX { u32::MAX } else { next.offset + v })
                        .collect(),
                ),
                old_slot_base,
                old_slots_len,
            },
            (Some(s), Some(ns)) => Self {
                graph: next.graph.clone(),
                offset: 0,
                slots: Some(
                    s.iter()
                        .map(|&v| {
                            if v == u32::MAX {
                                u32::MAX
                            } else {
                                ns.get(v as usize).copied().unwrap_or(u32::MAX)
                            }
                        })
                        .collect(),
                ),
                old_slot_base,
                old_slots_len,
            },
            (None, Some(ns)) => {
                let start = (self.offset as usize).min(ns.len());
                Self {
                    graph: next.graph.clone(),
                    offset: 0,
                    slots: Some(ns[start..].iter().copied().collect()),
                    old_slot_base,
                    old_slots_len,
                }
            }
        }
    }

    /// If `addr` is a `SchemeGraph::slot_addr` from this remap's source graph,
    /// return the corresponding remapped slot address in `self.graph`.
    pub fn remap_slot_addr(&self, addr: usize) -> Option<usize> {
        if addr & 7 != 6 || self.old_slots_len == 0 {
            return None;
        }
        let raw = (addr >> 3) as u64;
        if raw < self.old_slot_base {
            return None;
        }
        let idx = raw - self.old_slot_base;
        if idx >= self.old_slots_len as u64 {
            return None;
        }
        let new_slot = self.try_map_slot(idx as u32)?;
        Some(self.graph.slot_addr(new_slot))
    }

    pub fn try_map_slot(&self, old_slot: u32) -> Option<u32> {
        match &self.slots {
            Some(s) => s.get(old_slot as usize).copied().filter(|&v| v != u32::MAX),
            None => Some(self.offset + old_slot),
        }
    }

    pub fn try_map_ref(&self, sr: &SchemeRef) -> Option<SchemeRef> {
        Some(SchemeRef {
            graph: self.graph.clone(),
            slot: self.try_map_slot(sr.slot)?,
            name: sr.name.clone(),
        })
    }

    pub fn map_ref(&self, sr: &SchemeRef) -> SchemeRef {
        self.try_map_ref(sr).unwrap_or_else(|| sr.clone())
    }
}

/// Map from old `SchemeGraphId` to its rewritten/absorbed target.
pub type SchemeRemapMap = AHashMap<SchemeGraphId, SchemeRemap>;

/// If `addr` is a `SchemeGraph::slot_addr` belonging to a source graph remapped
/// in `graphs`, follow remaps and return the final `SchemeGraph::slot_addr`.
pub fn remap_slot_addr(graphs: &SchemeRemapMap, addr: usize) -> Option<usize> {
    if addr & 7 != 6 || graphs.is_empty() {
        return None;
    }
    let mut cur = addr;
    let mut changed = false;
    for _ in 0..graphs.len().min(64) {
        let mut next_addr = None;
        for (&k, remap) in graphs.iter() {
            if remap.is_identity_key(k) {
                continue;
            }
            if let Some(na) = remap.remap_slot_addr(cur)
                && na != cur
            {
                next_addr = Some(na);
                break;
            }
        }
        match next_addr {
            Some(na) => {
                cur = na;
                changed = true;
            }
            None => break,
        }
    }
    changed.then_some(cur)
}

/// Output of sealing a generic scheme: the rewritten type, the cell-address
/// substitution map, and any inner `has_external_vars` scheme graphs rewritten
/// or absorbed alongside it.
pub struct SealedScheme {
    pub typ: Type,
    pub map: AHashMap<usize, Type>,
    pub graphs: SchemeRemapMap,
}

impl SealedScheme {
    /// Verify in debug builds that sealing a definition closing over
    /// `closing_depth` left no unbound external `TVar` deeper than
    /// `closing_depth` (or `Level::Generic`) inside the sealed graph(s).
    #[cfg(debug_assertions)]
    pub fn assert_closed_over(&self, closing_depth: u32) {
        fn check_type(
            t: &Type,
            closing_depth: u32,
            graph_id: SchemeGraphId,
            seen_nodes: &mut PinnedNodeSet,
            seen_graphs: &mut AHashSet<SchemeGraphId>,
        ) {
            if t.is_tvar_free() {
                return;
            }
            ensure_sufficient(|| match t {
                Type::TVar(tv) => {
                    if let Some(b) = tv.binding() {
                        if seen_nodes.insert_id(tv.cell_addr()) {
                            check_type(
                                &b,
                                closing_depth,
                                graph_id,
                                seen_nodes,
                                seen_graphs,
                            );
                        }
                        return;
                    }
                    assert!(
                        !tv.level().is_generic() && tv.level().depth() <= closing_depth,
                        "BUG: sealed SchemeGraph {graph_id:?} leaked unbound external TVar `{}` ({:?}) when closing over depth {closing_depth}",
                        tv.name,
                        tv.level(),
                    );
                }
                Type::Scheme(sr) => {
                    if sr.has_external_vars() && seen_graphs.insert(sr.graph.id()) {
                        let gid = sr.graph.id();
                        sr.graph.for_each_external(&mut |ext| {
                            check_type(ext, closing_depth, gid, seen_nodes, seen_graphs)
                        });
                    }
                }
                Type::Settled(s) => {
                    if seen_nodes.visit_node(t) {
                        check_type(
                            &s.typ,
                            closing_depth,
                            graph_id,
                            seen_nodes,
                            seen_graphs,
                        );
                        for a in s.above.iter() {
                            check_type(
                                a,
                                closing_depth,
                                graph_id,
                                seen_nodes,
                                seen_graphs,
                            );
                        }
                    }
                }
                Type::Rigid(_) | Type::Param(_) | Type::Local(_) => (),
                t if !seen_nodes.visit_part(t) => (),
                t => t.for_each_child(&mut |c| {
                    check_type(c, closing_depth, graph_id, seen_nodes, seen_graphs)
                }),
            })
        }
        let mut seen_nodes = PinnedNodeSet::new();
        let mut seen_graphs: LPooled<AHashSet<SchemeGraphId>> = LPooled::take();
        for remap in self.graphs.values() {
            let gid = remap.graph.id();
            if remap.graph.has_external_vars() && seen_graphs.insert(gid) {
                remap.graph.for_each_external(&mut |ext| {
                    check_type(ext, closing_depth, gid, &mut seen_nodes, &mut seen_graphs)
                });
            }
        }
    }
}

impl SchemeUse {
    fn for_each_type_and_bind<C: ?Sized>(
        &self,
        cx: &mut C,
        ft: &mut impl FnMut(&mut C, &Type),
        fb: &mut impl FnMut(&mut C, &SchemeBind),
    ) {
        match self {
            SchemeUse::Field { out, .. }
            | SchemeUse::Index { out, .. }
            | SchemeUse::Element { out }
            | SchemeUse::Write { value: out } => ft(cx, out),
            SchemeUse::Call { args, out, throws } => {
                ft(cx, out);
                ft(cx, throws);
                for (_, t) in args {
                    ft(cx, t);
                }
            }
            SchemeUse::With { fields, out } => {
                ft(cx, out);
                for (_, t) in fields {
                    ft(cx, t);
                }
            }
            SchemeUse::Routed(t) => t.for_each_type_and_var(cx, ft, fb),
            SchemeUse::Method { args, out, throws, .. } => {
                ft(cx, out);
                ft(cx, throws);
                for (_, t) in args {
                    ft(cx, t);
                }
            }
        }
    }

    fn map_cow<C>(
        &self,
        cx: &mut C,
        ft: &mut impl FnMut(&mut C, &Type) -> Option<Type>,
        fb: &mut impl FnMut(&mut C, &SchemeBind) -> Option<SchemeBind>,
    ) -> Option<Self> {
        macro_rules! map_args {
            ($args:expr) => {{
                let mut out: Option<SmallVec<[(Option<ArcStr>, Type); 4]>> = None;
                for (i, (l, t)) in $args.iter().enumerate() {
                    if let Some(nt) = ft(cx, t) {
                        let v = out
                            .get_or_insert_with(|| $args[..i].iter().cloned().collect());
                        v.push((l.clone(), nt));
                    } else if let Some(v) = &mut out {
                        v.push((l.clone(), t.clone()));
                    }
                }
                out
            }};
        }
        match self {
            SchemeUse::Field { field, out, write } => ft(cx, out)
                .map(|out| SchemeUse::Field { field: field.clone(), out, write: *write }),
            SchemeUse::Index { i, out, write, from } => ft(cx, out).map(|out| {
                SchemeUse::Index { i: *i, out, write: *write, from: from.clone() }
            }),
            SchemeUse::Element { out } => {
                ft(cx, out).map(|out| SchemeUse::Element { out })
            }
            SchemeUse::Call { args, out, throws } => {
                let nargs = map_args!(args);
                let nout = ft(cx, out);
                let nthrows = ft(cx, throws);
                (nargs.is_some() || nout.is_some() || nthrows.is_some()).then(|| {
                    SchemeUse::Call {
                        args: nargs.unwrap_or_else(|| args.clone()),
                        out: nout.unwrap_or_else(|| out.clone()),
                        throws: nthrows.unwrap_or_else(|| throws.clone()),
                    }
                })
            }
            SchemeUse::With { fields, out } => {
                let mut nfields: Option<SmallVec<[(ArcStr, Type); 2]>> = None;
                for (i, (n, t)) in fields.iter().enumerate() {
                    if let Some(nt) = ft(cx, t) {
                        let v = nfields
                            .get_or_insert_with(|| fields[..i].iter().cloned().collect());
                        v.push((n.clone(), nt));
                    } else if let Some(v) = &mut nfields {
                        v.push((n.clone(), t.clone()));
                    }
                }
                let nout = ft(cx, out);
                (nfields.is_some() || nout.is_some()).then(|| SchemeUse::With {
                    fields: nfields.unwrap_or_else(|| fields.clone()),
                    out: nout.unwrap_or_else(|| out.clone()),
                })
            }
            SchemeUse::Write { value } => {
                ft(cx, value).map(|value| SchemeUse::Write { value })
            }
            SchemeUse::Routed(t) => {
                t.map_vars_cow(cx, ft, fb).map(|nt| SchemeUse::Routed(Arc::new(nt)))
            }
            SchemeUse::Method {
                method,
                name,
                typings,
                receiver,
                at,
                args,
                out,
                throws,
            } => {
                let nargs = map_args!(args);
                let nout = ft(cx, out);
                let nthrows = ft(cx, throws);
                (nargs.is_some() || nout.is_some() || nthrows.is_some()).then(|| {
                    SchemeUse::Method {
                        method: *method,
                        name: name.clone(),
                        typings: typings.clone(),
                        receiver: *receiver,
                        at: *at,
                        args: nargs.unwrap_or_else(|| args.clone()),
                        out: nout.unwrap_or_else(|| out.clone()),
                        throws: nthrows.unwrap_or_else(|| throws.clone()),
                    }
                })
            }
        }
    }

    fn image_encode(&self, buf: &mut impl BufMut) -> Result<(), PackError> {
        let put_args =
            |args: &[(Option<ArcStr>, Type)], buf: &mut _| -> Result<(), PackError> {
                encode_varint(args.len() as u64, buf);
                for (l, t) in args {
                    l.encode(buf)?;
                    t.encode(buf)?;
                }
                Ok(())
            };
        match self {
            SchemeUse::Field { field, out, write } => {
                buf.put_u8(0);
                field.encode(buf)?;
                out.encode(buf)?;
                write.encode(buf)
            }
            SchemeUse::Index { i, out, write, from } => {
                buf.put_u8(1);
                encode_varint(*i as u64, buf);
                out.encode(buf)?;
                write.encode(buf)?;
                from.encode(buf)
            }
            SchemeUse::Element { out } => {
                buf.put_u8(2);
                out.encode(buf)
            }
            SchemeUse::Call { args, out, throws } => {
                buf.put_u8(3);
                put_args(args, buf)?;
                out.encode(buf)?;
                throws.encode(buf)
            }
            SchemeUse::With { fields, out } => {
                buf.put_u8(4);
                encode_varint(fields.len() as u64, buf);
                for (n, t) in fields {
                    n.encode(buf)?;
                    t.encode(buf)?;
                }
                out.encode(buf)
            }
            SchemeUse::Routed(of) => {
                buf.put_u8(5);
                of.image_encode(buf)
            }
            SchemeUse::Method {
                method,
                name,
                typings,
                receiver,
                at,
                args,
                out,
                throws,
            } => {
                buf.put_u8(6);
                method.encode(buf)?;
                name.encode(buf)?;
                slice_encode(typings, buf)?;
                encode_varint(*receiver as u64, buf);
                encode_varint(*at as u64, buf);
                put_args(args, buf)?;
                out.encode(buf)?;
                throws.encode(buf)
            }
            SchemeUse::Write { value } => {
                buf.put_u8(7);
                value.encode(buf)
            }
        }
    }

    fn image_decode(buf: &mut impl Buf) -> Result<Self, PackError> {
        let get_usize = |buf: &mut _| -> Result<usize, PackError> {
            usize::try_from(decode_varint(buf)?).map_err(|_| PackError::InvalidFormat)
        };
        let get_args =
            |buf: &mut _| -> Result<SmallVec<[(Option<ArcStr>, Type); 4]>, PackError> {
                let n = decode_count(buf, 1)?;
                let mut out = SmallVec::with_capacity(n.min(PREALLOC_CAP));
                for _ in 0..n {
                    out.push((Pack::decode(buf)?, Type::decode(buf)?));
                }
                Ok(out)
            };
        Ok(match u8::decode(buf)? {
            0 => SchemeUse::Field {
                field: ArcStr::decode(buf)?,
                out: Type::decode(buf)?,
                write: bool::decode(buf)?,
            },
            1 => SchemeUse::Index {
                i: get_usize(buf)?,
                out: Type::decode(buf)?,
                write: bool::decode(buf)?,
                from: ModPath::decode(buf)?,
            },
            2 => SchemeUse::Element { out: Type::decode(buf)? },
            3 => SchemeUse::Call {
                args: get_args(buf)?,
                out: Type::decode(buf)?,
                throws: Type::decode(buf)?,
            },
            4 => {
                let n = decode_count(buf, 1)?;
                let mut fields = SmallVec::with_capacity(n.min(PREALLOC_CAP));
                for _ in 0..n {
                    fields.push((ArcStr::decode(buf)?, Type::decode(buf)?));
                }
                SchemeUse::With { fields, out: Type::decode(buf)? }
            }
            5 => SchemeUse::Routed(Arc::new(Template::<SchemeBind>::image_decode_raw(
                buf,
            )?)),
            6 => {
                let method = TraitMethodRef::decode(buf)?;
                let name = ArcStr::decode(buf)?;
                let typings: Vec<Type> = Pack::decode(buf)?;
                let receiver = get_usize(buf)?;
                let at = get_usize(buf)?;
                let args = get_args(buf)?;
                if at >= args.len() {
                    return Err(PackError::InvalidFormat);
                }
                SchemeUse::Method {
                    method,
                    name,
                    typings: typings.into_boxed_slice(),
                    receiver,
                    at,
                    args,
                    out: Type::decode(buf)?,
                    throws: Type::decode(buf)?,
                }
            }
            7 => SchemeUse::Write { value: Type::decode(buf)? },
            _ => return Err(PackError::InvalidFormat),
        })
    }
}

impl SchemeLeft {
    fn for_each_type_and_bind<C: ?Sized>(
        &self,
        cx: &mut C,
        ft: &mut impl FnMut(&mut C, &Type),
        fb: &mut impl FnMut(&mut C, &SchemeBind),
    ) {
        match self {
            SchemeLeft::Held(a, b) | SchemeLeft::Compared(a, b, _) => {
                ft(cx, a);
                ft(cx, b);
            }
            SchemeLeft::Asked(t, preds, _) => {
                ft(cx, t);
                for p in preds {
                    ft(cx, p);
                }
            }
            SchemeLeft::Single(b) => fb(cx, b),
            SchemeLeft::Waiting(of, w) => {
                of.for_each_type_and_var(cx, ft, fb);
                ft(cx, w);
            }
        }
    }

    fn map_cow<C>(
        &self,
        cx: &mut C,
        ft: &mut impl FnMut(&mut C, &Type) -> Option<Type>,
        fb: &mut impl FnMut(&mut C, &SchemeBind) -> Option<SchemeBind>,
    ) -> Option<Self> {
        match self {
            SchemeLeft::Held(a, b) => {
                let (na, nb) = (ft(cx, a), ft(cx, b));
                (na.is_some() || nb.is_some()).then(|| {
                    SchemeLeft::Held(
                        na.unwrap_or_else(|| a.clone()),
                        nb.unwrap_or_else(|| b.clone()),
                    )
                })
            }
            SchemeLeft::Compared(a, b, ord) => {
                let (na, nb) = (ft(cx, a), ft(cx, b));
                (na.is_some() || nb.is_some()).then(|| {
                    SchemeLeft::Compared(
                        na.unwrap_or_else(|| a.clone()),
                        nb.unwrap_or_else(|| b.clone()),
                        *ord,
                    )
                })
            }
            SchemeLeft::Asked(t, preds, name) => {
                let nt = ft(cx, t);
                let mut npreds: Option<SmallVec<[Type; 1]>> = None;
                for (i, p) in preds.iter().enumerate() {
                    if let Some(np) = ft(cx, p) {
                        let v = npreds
                            .get_or_insert_with(|| preds[..i].iter().cloned().collect());
                        v.push(np);
                    } else if let Some(v) = &mut npreds {
                        v.push(p.clone());
                    }
                }
                (nt.is_some() || npreds.is_some()).then(|| {
                    SchemeLeft::Asked(
                        nt.unwrap_or_else(|| t.clone()),
                        npreds.unwrap_or_else(|| preds.clone()),
                        name.clone(),
                    )
                })
            }
            SchemeLeft::Single(b) => fb(cx, b).map(SchemeLeft::Single),
            SchemeLeft::Waiting(of, w) => {
                let nof = of.map_vars_cow(cx, ft, fb);
                let nw = ft(cx, w);
                (nof.is_some() || nw.is_some()).then(|| {
                    SchemeLeft::Waiting(
                        nof.map(Arc::new).unwrap_or_else(|| of.clone()),
                        nw.unwrap_or_else(|| w.clone()),
                    )
                })
            }
        }
    }

    fn image_encode(&self, buf: &mut impl BufMut) -> Result<(), PackError> {
        match self {
            SchemeLeft::Held(a, b) => {
                buf.put_u8(0);
                a.encode(buf)?;
                b.encode(buf)
            }
            SchemeLeft::Single(b) => {
                buf.put_u8(1);
                b.encode(buf)
            }
            SchemeLeft::Waiting(of, w) => {
                buf.put_u8(2);
                of.image_encode(buf)?;
                w.encode(buf)
            }
            SchemeLeft::Compared(a, b, ord) => {
                buf.put_u8(3);
                a.encode(buf)?;
                b.encode(buf)?;
                ord.encode(buf)
            }
            SchemeLeft::Asked(t, preds, name) => {
                buf.put_u8(4);
                t.encode(buf)?;
                slice_encode(preds, buf)?;
                name.encode(buf)
            }
        }
    }

    fn image_decode(buf: &mut impl Buf) -> Result<Self, PackError> {
        Ok(match u8::decode(buf)? {
            0 => SchemeLeft::Held(Type::decode(buf)?, Type::decode(buf)?),
            1 => SchemeLeft::Single(SchemeBind::decode(buf)?),
            2 => SchemeLeft::Waiting(
                Arc::new(Template::<SchemeBind>::image_decode_raw(buf)?),
                Type::decode(buf)?,
            ),
            3 => SchemeLeft::Compared(
                Type::decode(buf)?,
                Type::decode(buf)?,
                bool::decode(buf)?,
            ),
            4 => {
                let t = Type::decode(buf)?;
                let preds: Vec<Type> = Pack::decode(buf)?;
                let name = ArcStr::decode(buf)?;
                SchemeLeft::Asked(t, preds.into_iter().collect(), name)
            }
            _ => return Err(PackError::InvalidFormat),
        })
    }
}

#[inline]
fn type_has_local(t: &Type) -> bool {
    t.type_flags().contains(TypeFlags::LOCAL)
}

fn for_each_slot_and_left_type(
    slots: &[SchemeSlot],
    left: &[SchemeLeft],
    f: &mut dyn FnMut(&Type),
) {
    for slot in slots.iter() {
        for b in slot.bounds.iter() {
            f(b);
        }
        for l in slot.lower.iter() {
            f(l);
        }
        for b in slot.feeders.iter().chain(slot.sinks.iter()).chain(slot.from.iter()) {
            if let SchemeBind::External(t) = b {
                f(t);
            }
        }
        for (u, _, _) in slot.uses.iter() {
            u.for_each_type_and_bind(f, &mut |f, t| f(t), &mut |f, b| {
                if let SchemeBind::External(t) = b {
                    f(t);
                }
            });
        }
    }
    for l in left.iter() {
        l.for_each_type_and_bind(f, &mut |f, t| f(t), &mut |f, b| {
            if let SchemeBind::External(t) = b {
                f(t);
            }
        });
    }
}

fn graph_external_flags(slots: &[SchemeSlot], left: &[SchemeLeft]) -> TypeFlags {
    let mut flags = TypeFlags::EMPTY;
    for_each_slot_and_left_type(slots, left, &mut |t| {
        flags |= t.type_flags().without(TypeFlags::LOCAL);
    });
    flags
}

/// Collect `Type::Local(idx)` indices in negative (input/invariant) positions of `t`.
fn negative_locals(t: &Type, positive: bool, out: &mut Vec<u32>) {
    fn go(t: &Type, positive: bool, out: &mut Vec<u32>, seen: &mut PinnedKeySet<bool>) {
        if t.is_tvar_free() {
            return;
        }
        if !seen.visit_part(t, positive) {
            return;
        }
        ensure_sufficient(|| match t {
            Type::Local(idx) if *idx & RIGID_LOCAL_BIT == 0 => {
                if !positive {
                    out.push(*idx);
                }
            }
            Type::Local(_) => (),
            Type::Fn(f) => {
                for a in f.args.iter() {
                    go(&a.typ, !positive, out, seen);
                    match a.kind.default() {
                        Some(DefaultType::Of(d)) => go(d, positive, out, seen),
                        Some(DefaultType::Param) => go(&a.typ, positive, out, seen),
                        None => (),
                    }
                }
                if let Some(v) = &f.vargs {
                    go(v, !positive, out, seen);
                }
                go(&f.rtype, positive, out, seen);
                go(&f.throws, positive, out, seen);
            }
            Type::ByRef(Mutability::Mut, x) => {
                go(x, false, out, seen);
                go(x, true, out, seen);
            }
            Type::Abstract { params, .. } => params.iter().for_each(|p| {
                go(p, false, out, seen);
                go(p, true, out, seen);
            }),
            Type::Ref(r) => r.params.iter().for_each(|p| {
                go(p, false, out, seen);
                go(p, true, out, seen);
            }),
            Type::App(c, x) => [c, x].into_iter().for_each(|p| {
                go(p, false, out, seen);
                go(p, true, out, seen);
            }),
            t => t.for_each_child(&mut |c| go(c, positive, out, seen)),
        })
    }
    go(t, positive, out, &mut PinnedKeySet::new())
}

/// Collect all `Type::Local(idx)` indices inside `t` and whether `t` also
/// reaches any external var (`TVar` / `Rigid` / `Scheme`).
fn locals_and_external(t: &Type, out: &mut Vec<u32>) -> bool {
    if t.is_tvar_free() {
        return false;
    }
    fn go(t: &Type, out: &mut Vec<u32>, seen: &mut PinnedNodeSet, ext: &mut bool) {
        if t.is_tvar_free() {
            return;
        }
        ensure_sufficient(|| match t {
            Type::Local(idx) if *idx & RIGID_LOCAL_BIT == 0 => out.push(*idx),
            Type::Local(_) => *ext = true,
            Type::TVar(tv) => {
                if !seen.insert_id(tv.cell_addr()) {
                    return;
                }
                match tv.binding() {
                    Some(b) => go(&b, out, seen, ext),
                    None => *ext = true,
                }
            }
            // CR claude for claude: [perf/medium] A `Type::Rigid` here is a variable an
            // enclosing definition declared (this definition's own are unskolemized
            // before the seal), one type at every instance of this scheme while that
            // body is checked. Yet it counts as external, so `compute_frozen` evicts
            // every slot whose value holds one. `Solving::copy_frozen`, whose decision
            // this is said to repeat exactly, finds outside variables with `cells_of`,
            // which skips a rigid. A helper whose inferred return type holds the outer
            // `'a` is then copied, with everything below it, at each call, and the
            // sharing between calls is lost. Take a chain of helpers that each return a
            // struct of three calls to the one before. With `x: 'a`, ten of them check
            // in 4.5 s; eight build in 26 s and nine do not build in 120 s. With `x:
            // i64` ten check in 0.15 s and eight build in 0.44 s (debug binary). Count
            // a rigid as decided here and in `replace_locals_frozen` (a rigid
            // `Type::Local`, the scheme's own, stays external). Record the predicate
            // check of a frozen value that holds one, which `fv.is_tvar_free()` skips
            // today. Give `replace_locals_frozen` a memo by node: a value holding a
            // rigid is not `is_tvar_free`, so its shared parts would be walked as a
            // tree. The timings were run; that this eviction is the cause is by
            // reading. probe:
            // design/review-2026-12-26/repro/t-tvar-b-rigid-frozen-blowup.gx
            // (t-tvar-b-01)
            Type::Rigid(_) | Type::Scheme(_) => *ext = true,
            Type::Param(_) => (),
            Type::Settled(s) => {
                if seen.visit_node(t) {
                    go(&s.typ, out, seen, ext);
                }
            }
            t if !seen.visit_part(t) => (),
            t => t.for_each_child(&mut |c| go(c, out, seen, ext)),
        })
    }
    let mut ext = false;
    go(t, out, &mut PinnedNodeSet::new(), &mut ext);
    ext
}

// XCR claude for claude: [bug/high] A write through a reference a callback handed
// back does not reach its target's type. In `let r = opt::map(1, |x| &mut st)$; *r
// <- ev ~ `Edti` inside a function that returns `st`, the sealed `st` is `Menu |
// `Edit: at run time a select over it finds no arm ("a coverage hole in the
// check"), a select over a call's result is accepted without `Edti, and dead_arms
// refuses the `Edti arm, which is reached. `opt::flat_map` and a local `fn(x:
// ['a, null], f: fn('a) -> 'b) -> ['b, null]` do the same, 02006be5a does not.
// `array::find_map` fails on every build. The direct `(|x| &mut st)(1)` is right.
// The cause was not looked for. probe:
// design/review-2026-12-26/repro/fix27-g-mut-ref-through-callback.gx
// (fix27-g-05)
// 2026-12-28 claude: Values are lost as references are: in `let a = select (ev,
// `Edti) { (1, b) => b, _ => never() }; let r = opt::map(1, |x| a); select r$ { v
// => st <- v }` with ev = 1 the base reports no arm at run time on that select,
// and so with `opt::or(a, a)`; `st <- a` is right.
// 2026-12-28 claude: Closed by lane b: a union that flows into an open cell is
// each of its members flowing in (the fix of rev1228-19), which covers opt::map,
// opt::flat_map and a function written with ['b, null]; the same for the name of a
// union (open_union in bounds/relate.rs), which covers array::find_map and
// list::find_map, both declared with Option<'b>. The probe, its variants, the
// value case of the note above and both engines answer as expected. Fail without
// it:
// lang::cr_bounds_fix::{write_through_a_reference_a_callback_handed_back_reaches_its_target,
// target_of_a_reference_a_callback_handed_back_has_what_is_written_refused}.
// Nobody has reviewed the part about names.

/// The slots of a graph that nothing outside it gives a value, and the
/// flows joining them.
struct ClosedSlots {
    in_set: LPooled<Vec<bool>>,
    adj: LPooled<Vec<SmallVec<[u32; 4]>>>,
}

/// Whether a select reading a slot opens it. An instance routes the value
/// again, so a copy must not take it as made; the select itself gives the
/// slot no value, only the names it has yet to bind.
#[derive(Clone, Copy, PartialEq)]
enum SelectReads {
    Open,
    Closed,
}

fn closed_slots(
    slots: &[SchemeSlot],
    left: &[SchemeLeft],
    selects: SelectReads,
) -> Option<ClosedSlots> {
    let n = slots.len();
    if !slots.iter().any(|s| s.from_solver) {
        return None;
    }
    let closed_use = |u: &SchemeUse, met: bool| match u {
        SchemeUse::Field { write: false, .. }
        | SchemeUse::Index { write: false, .. }
        | SchemeUse::Element { .. } => met,
        SchemeUse::Routed(_) => selects == SelectReads::Closed,
        _ => false,
    };
    let mut barred: LPooled<Vec<bool>> = LPooled::take();
    barred.resize(n, false);
    let mut tmp: LPooled<Vec<u32>> = LPooled::take();
    // names a waiting select has given nothing: unknown, and taking nothing
    // back to what they are read from
    let mut unbound: LPooled<Vec<bool>> = LPooled::take();
    unbound.resize(n, false);
    for (i, slot) in slots.iter().enumerate() {
        if slot.root_negative {
            barred[i] = true;
        }
        for l in slot.lower.iter() {
            tmp.clear();
            negative_locals(l, true, &mut tmp);
            for &k in tmp.iter() {
                barred[k as usize] = true;
            }
        }
        for u in slot.bounds.iter() {
            if !matches!(u, Type::Local(_) | Type::TVar(_)) {
                tmp.clear();
                locals_and_external(u, &mut tmp);
                for &k in tmp.iter() {
                    barred[k as usize] = true;
                }
            }
        }
        for (u, met, _) in slot.uses.iter() {
            if closed_use(u, *met) {
                continue;
            }
            tmp.clear();
            u.for_each_type_and_bind(
                &mut *tmp,
                &mut |tmp, t| {
                    locals_and_external(t, tmp);
                },
                &mut |tmp, b| {
                    if let SchemeBind::Local(k) = b {
                        tmp.push(*k);
                    }
                },
            );
            for &k in tmp.iter() {
                barred[k as usize] = true;
            }
        }
        for &li in slot.left.iter() {
            let l = &left[li as usize];
            if matches!(l, SchemeLeft::Single(_)) {
                continue;
            }
            if selects == SelectReads::Closed
                && let SchemeLeft::Waiting(of, scrutinee) = l
            {
                // what an arm can write through: the names are not routed yet
                tmp.clear();
                negative_locals(scrutinee, true, &mut tmp);
                for &k in tmp.iter() {
                    barred[k as usize] = true;
                }
                tmp.clear();
                of.for_each_type_and_var(&mut *tmp, &mut |_, _| (), &mut |tmp, b| {
                    if let SchemeBind::Local(k) = b {
                        tmp.push(*k);
                    }
                });
                for k in tmp.drain(..) {
                    barred[k as usize] = true;
                    unbound[k as usize] = true;
                }
                continue;
            }
            if let SchemeLeft::Asked(t, preds, _) = l
                && t.is_tvar_free()
                && preds.iter().all(Type::is_tvar_free)
            {
                continue;
            }
            barred[i] = true;
            tmp.clear();
            l.for_each_type_and_bind(
                &mut *tmp,
                &mut |tmp, t| {
                    locals_and_external(t, tmp);
                },
                &mut |tmp, b| {
                    if let SchemeBind::Local(k) = b {
                        tmp.push(*k);
                    }
                },
            );
            for &k in tmp.iter() {
                barred[k as usize] = true;
            }
        }
    }
    let mut in_set: LPooled<Vec<bool>> = LPooled::take();
    in_set.resize(n, false);
    let mut any_in = false;
    for (i, slot) in slots.iter().enumerate() {
        let reads_type = slot
            .bounds
            .iter()
            .any(|c| matches!(c, Type::Bound(Bound::Concrete | Bound::Function)));
        let open = !slot.from_solver
            || (!slot.name.starts_with('_') && !slot.copied)
            || barred[i]
            || slot.uses.iter().any(|(u, met, _)| !closed_use(u, *met))
            || slot.made
            || slot.demanded
            || (reads_type && slot.lower.is_empty());
        if !open {
            in_set[i] = true;
            any_in = true;
        }
    }
    if !any_in {
        return None;
    }
    // CR claude for claude: [bug/low] A dead arm is still accepted where its scrutinee
    // only shares a flow with a slot a caller can widen. The eviction below is
    // undirected, as a copy needs, so in `let mut t = st; (&mut t, st, select st { `Menu
    // => 1, `Edti => 2, _ => 3 })` `st` is open though only `t` is written. For
    // `SelectReads::Closed` evict from a source to its sink only (`from`, `feeders`, an
    // upper edge). A name a waiting select has yet to bind is open too, so a select
    // nested on it keeps its dead arms. probe:
    // design/review-2026-12-26/repro/fix27-g-dead-arm-state-shared.gx (fix27-g-04)
    // 2026-12-28 claude: The eviction is directed now for `SelectReads::Closed`, and the
    // probe is refused. Left: a name a waiting select has yet to bind.
    let mut adj: LPooled<Vec<SmallVec<[u32; 4]>>> = LPooled::take();
    adj.resize_with(n, SmallVec::new);
    let mut evict: LPooled<Vec<u32>> = LPooled::take();
    // a value goes from its source to its sinks only, but a copy takes what a
    // slot holds as made only where all that shares it is
    let ways = match selects {
        SelectReads::Open => 2,
        SelectReads::Closed => 1,
    };
    let mut flow = |from: u32, to: u32, ways: usize, evict: &mut Vec<u32>| {
        for (of, k) in [(from, to), (to, from)].into_iter().take(ways) {
            if of != k && in_set[k as usize] {
                match in_set[of as usize] {
                    true => adj[of as usize].push(k),
                    false => evict.push(k),
                }
            }
        }
    };
    let mut sinks: LPooled<Vec<u32>> = LPooled::take();
    for (i, slot) in slots.iter().enumerate() {
        let iu = i as u32;
        tmp.clear();
        sinks.clear();
        let mut ext = false;
        for t in slot.lower.iter() {
            ext |= locals_and_external(t, &mut tmp);
        }
        for b in slot.feeders.iter().chain(slot.from.iter()).filter(|_| !unbound[i]) {
            match b {
                SchemeBind::Local(k) => tmp.push(*k),
                SchemeBind::External(t) => ext |= locals_and_external(t, &mut tmp),
            }
        }
        for t in slot.bounds.iter() {
            let bare = matches!(t, Type::Local(_) | Type::TVar(_));
            let to = if bare { &mut sinks } else { &mut tmp };
            ext |= locals_and_external(t, to);
        }
        tmp.iter().for_each(|&k| flow(k, iu, ways, &mut evict));
        sinks.iter().for_each(|&k| flow(iu, k, ways, &mut evict));
        for &li in slot.left.iter() {
            if let SchemeLeft::Single(b) = &left[li as usize] {
                tmp.clear();
                match b {
                    SchemeBind::Local(k) => tmp.push(*k),
                    SchemeBind::External(t) => ext |= locals_and_external(t, &mut tmp),
                }
                tmp.iter().for_each(|&k| flow(k, iu, 2, &mut evict))
            }
        }
        if ext && in_set[i] {
            evict.push(iu);
        }
    }
    while let Some(a) = evict.pop() {
        let au = a as usize;
        if std::mem::replace(&mut in_set[au], false) {
            for &u in adj[au].iter() {
                if in_set[u as usize] {
                    evict.push(u);
                }
            }
        }
    }
    in_set.iter().any(|&b| b).then_some(ClosedSlots { in_set, adj })
}

fn replace_locals_frozen(
    t: &Type,
    slots: &[SchemeSlot],
    in_set: &[bool],
    memo: &mut [Option<Option<Type>>],
    settled: &mut bool,
) -> Option<Type> {
    if t.is_tvar_free() {
        return None;
    }
    ensure_sufficient(|| match t {
        Type::Local(k) if *k & RIGID_LOCAL_BIT == 0 => {
            match frozen_slot(*k as usize, slots, in_set, memo) {
                Some(v) => Some(v),
                None => {
                    *settled = false;
                    None
                }
            }
        }
        Type::Local(_) => {
            *settled = false;
            None
        }
        Type::TVar(tv) => match tv.binding() {
            Some(b) => {
                Some(replace_locals_frozen(&b, slots, in_set, memo, settled).unwrap_or(b))
            }
            None => {
                *settled = false;
                None
            }
        },
        Type::Rigid(_) | Type::Scheme(_) => {
            *settled = false;
            None
        }
        t => t.cow_children(&mut |c| {
            replace_locals_frozen(c, slots, in_set, memo, settled)
        }),
    })
}
fn frozen_slot(
    idx: usize,
    slots: &[SchemeSlot],
    in_set: &[bool],
    memo: &mut [Option<Option<Type>>],
) -> Option<Type> {
    ensure_sufficient(|| {
        if !in_set[idx] {
            return None;
        }
        if let Some(cached) = &memo[idx] {
            return cached.clone();
        }
        memo[idx] = Some(None);
        let mut parts: SmallVec<[Type; 2]> = SmallVec::new();
        let mut settled = true;
        let mut straight: SmallVec<[usize; 4]> = SmallVec::from_iter([idx]);
        let mut seen: SmallVec<[usize; 8]> = SmallVec::from_iter([idx]);
        // CR claude for claude: [perf/medium] This walk visits every slot reachable
        // through straight lower edges for each slot, and never reads `memo` for a
        // slot it reaches, so a chain of N cells is walked N times. `seen.contains`
        // is a linear scan and `union_of` over the gathered parts is quadratic too
        // (`Kept::merge_with` scans merged-away members), so the check is cubic in
        // a chain of unannotated lets inside a function: 0.25 s at 200 lets, 1.7 s
        // at 400, 23.5 s at 1000 (debug binary). A `seq` in a function that writes
        // a `let mut v = 0` takes 1 s at 100 step pairs and 7.6 s at 200. Declaring
        // the return type or the `let mut`'s type makes both linear, and so is the
        // same code at top level. Take a finished slot's memoized value as one part
        // instead of descending, with an in-progress state told apart from a
        // finished None so cycles are still walked, and mark seen slots by index.
        // probe: design/review-2026-12-26/repro/x-perf-compile-frozen-slot-cubic.py
        // Also reported as (f-gate-03) with f-gate-scheme-seal-cubic.py,
        // (x-stack-02) with x-stack-frozen-cubic.sh. (x-perf-compile-02)
        while let Some(w) = straight.pop() {
            let slot = &slots[w];
            for l in slot.lower.iter() {
                let s = bounds::shallow(l);
                if matches!(s, Type::Bottom) {
                    continue;
                }
                if let Type::Local(u) = s
                    && u & RIGID_LOCAL_BIT == 0
                    && in_set[u as usize]
                {
                    if !seen.contains(&(u as usize)) {
                        seen.push(u as usize);
                        straight.push(u as usize);
                    }
                    continue;
                }
                let l = replace_locals_frozen(l, slots, in_set, memo, &mut settled)
                    .unwrap_or_else(|| l.clone());
                parts.push(bounds::deep(&l));
            }
            for f in slot.feeders.iter() {
                if let SchemeBind::Local(u) = f
                    && in_set[*u as usize]
                {
                    if !seen.contains(&(*u as usize)) {
                        seen.push(*u as usize);
                        straight.push(*u as usize);
                    }
                } else {
                    settled = false;
                }
            }
        }
        let r = settled.then(|| match &parts[..] {
            [] => Type::Bottom,
            _ => bounds::union_of(parts.drain(..)),
        });
        memo[idx] = Some(r.clone());
        r
    })
}

/// Precompute `frozen_value` for each slot of a `SchemeGraph` (the exact same
/// fixed-point decision as `Solving::copy_frozen`, computed once at seal/specialize
/// time instead of on every instantiation).
fn compute_frozen(slots: &mut [SchemeSlot], left: &mut Vec<SchemeLeft>) {
    for s in slots.iter_mut() {
        s.frozen_value = None;
    }
    let Some(ClosedSlots { mut in_set, adj }) =
        closed_slots(slots, left, SelectReads::Open)
    else {
        return;
    };
    let n = slots.len();
    let mut memo: LPooled<Vec<Option<Option<Type>>>> = LPooled::take();
    memo.resize(n, None);
    let mut checks: SmallVec<[(usize, Type, SmallVec<[Type; 1]>, ArcStr); 4]> =
        SmallVec::new();
    for i in 0..n {
        if !in_set[i] {
            continue;
        }
        let Some(fv) = frozen_slot(i, slots, &in_set, &mut memo) else {
            continue;
        };
        if slots[i].bounds.iter().any(|c| matches!(c, Type::Bound(_) | Type::Ref(_))) {
            let mut settled = true;
            let mut preds: SmallVec<[Type; 1]> = SmallVec::new();
            for c in slots[i].bounds.iter() {
                if matches!(c, Type::Bound(_) | Type::Ref(_)) {
                    let c =
                        replace_locals_frozen(c, slots, &in_set, &mut memo, &mut settled)
                            .unwrap_or_else(|| c.clone());
                    let c = bounds::deep(&c);
                    if !c.is_tvar_free() {
                        settled = false;
                        break;
                    }
                    preds.push(c);
                }
            }
            if settled && !preds.is_empty() && fv.is_tvar_free() {
                checks.push((i, fv.clone(), preds, slots[i].name.clone()));
            } else if !settled {
                let mut clear_stack: SmallVec<[usize; 8]> = SmallVec::from_iter([i]);
                in_set[i] = false;
                while let Some(u) = clear_stack.pop() {
                    slots[u].frozen_value = None;
                    for &v in adj[u].iter() {
                        let vu = v as usize;
                        if std::mem::replace(&mut in_set[vu], false) {
                            clear_stack.push(vu);
                        }
                    }
                }
                continue;
            }
        }
        slots[i].frozen_value = Some(fv);
    }
    // Attach each frozen slot's predicate/trait check to every frozen slot in
    // its connected component so instantiating any entry point judges it once.
    if !checks.is_empty() {
        let mut comp_seen: LPooled<Vec<u32>> = LPooled::take();
        comp_seen.resize(n, 0);
        let mut stack: SmallVec<[usize; 8]> = SmallVec::new();
        for (gen_idx, (src, fv, preds, name)) in checks.into_iter().enumerate() {
            let mark = (gen_idx + 1) as u32;
            let li = left
                .iter()
                .position(|l| {
                    matches!(
                        l,
                        SchemeLeft::Asked(lt, lpreds, _)
                            if strictly_identical(lt, &fv)
                                && lpreds.len() == preds.len()
                                && lpreds
                                    .iter()
                                    .zip(preds.iter())
                                    .all(|(a, b)| strictly_identical(a, b))
                    )
                })
                .unwrap_or_else(|| {
                    let idx = left.len();
                    left.push(SchemeLeft::Asked(fv, preds, name));
                    idx
                }) as u32;
            comp_seen[src] = mark;
            stack.push(src);
            while let Some(u) = stack.pop() {
                if slots[u].frozen_value.is_some() && !slots[u].left.contains(&li) {
                    slots[u].left.push(li);
                }
                for &v in adj[u].iter() {
                    let vu = v as usize;
                    if in_set[vu] && comp_seen[vu] != mark {
                        comp_seen[vu] = mark;
                        stack.push(vu);
                    }
                }
            }
        }
    }
}

/// The variables of the schemes met that no call of theirs can widen.
#[derive(Default)]
pub(crate) struct ClosedVars {
    graphs: LPooled<AHashMap<SchemeGraphId, Option<ClosedSlots>>>,
}

impl ClosedVars {
    /// Give `opened` each of them that `t` names, at the union of what
    /// flows into it: opened empty it would stand for anything within its
    /// bounds.
    pub(crate) fn hold(&mut self, t: &Type, opened: &mut AHashMap<usize, TVar>) {
        fn refs(t: &Type, out: &mut SmallVec<[SchemeRef; 4]>, seen: &mut PinnedNodeSet) {
            if !t.has_scheme() {
                return;
            }
            ensure_sufficient(|| match t {
                Type::Scheme(sr) => out.push(sr.clone()),
                Type::TVar(tv) => {
                    if seen.insert_id(tv.cell_addr())
                        && let Some(b) = tv.binding()
                    {
                        refs(&b, out, seen)
                    }
                }
                t if !seen.visit_part(t) => (),
                t => t.for_each_child(&mut |c| refs(c, out, seen)),
            })
        }
        let mut named: SmallVec<[SchemeRef; 4]> = SmallVec::new();
        refs(t, &mut named, &mut PinnedNodeSet::new());
        for sr in named {
            let g = &sr.graph;
            let closed = self
                .graphs
                .entry(g.id())
                .or_insert_with(|| closed_slots(&g.slots, &g.left, SelectReads::Closed));
            let Some(ClosedSlots { in_set, .. }) = closed else { continue };
            let mut memo: LPooled<Vec<Option<Option<Type>>>> = LPooled::take();
            memo.resize(g.slots.len(), None);
            let value = frozen_slot(sr.slot as usize, &g.slots, in_set, &mut memo);
            if let Some(value) = value.filter(|v| !matches!(v, Type::Bottom)) {
                let _at = AtLevel::enter(Level::GENERIC);
                opened.insert(sr.slot_addr(), TVar::named(sr.name.clone(), value));
            }
        }
    }
}

/// Replace `TVar`s in `cell_map` and remap/rewrite `Type::Scheme`s using
/// `graphs`. Used both when sealing a `DefTable` and when building `SealedScheme`.
fn rewrite_type_with_graphs(
    t: &Type,
    cell_map: &AHashMap<usize, Type>,
    graphs: &mut SchemeRemapMap,
    memo: &mut RewriteMemo,
) -> Option<Type> {
    if t.is_tvar_free() {
        return None;
    }
    ensure_sufficient(|| match t {
        Type::TVar(tv) => {
            let addr = tv.cell_addr();
            if let Some(rep) = cell_map.get(&addr) {
                return Some(match rep {
                    Type::Scheme(sr) if sr.name != tv.name => {
                        Type::Scheme(sr.renamed(tv.name.clone()))
                    }
                    other => other.clone(),
                });
            }
            let b = tv.binding()?;
            memo.rewrite_cell(addr, |memo| {
                rewrite_type_with_graphs(&b, cell_map, graphs, memo)
            })
        }
        Type::Scheme(sr) => {
            let gid = sr.graph.id();
            if let Some(remap) = graphs.get(&gid) {
                return (!remap.is_identity(&sr.graph))
                    .then(|| Type::Scheme(remap.map_ref(sr)));
            }
            if !sr.graph.has_external_vars() {
                return None;
            }
            let mut inner_memo = RewriteMemo::new();
            let ng = SchemeGraph::map_types(
                &sr.graph,
                &mut |sub, gmap| {
                    rewrite_type_with_graphs(sub, cell_map, gmap, &mut inner_memo)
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
        t => memo.rewrite_node(t, |memo| {
            t.cow_children(&mut |c| rewrite_type_with_graphs(c, cell_map, graphs, memo))
        }),
    })
}

/// Rewrite `t` inside `SchemeGraph::seal`'s internal slot construction: replaces
/// `cell_map` `TVar`s with `Type::Local(idx)`, absorbed inner `SchemeGraph`s
/// with `Type::Local(base + slot)`, and (when inside an absorbed inner graph)
/// shifts its own `Type::Local(k)` by `self_offset`.
fn rewrite_to_local(
    t: &Type,
    cell_map: &AHashMap<usize, u32>,
    absorbed: &AHashMap<SchemeGraphId, u32>,
    self_offset: Option<u32>,
    memo: &mut AHashMap<NodeKey, Option<Type>>,
    visiting: &mut SmallVec<[usize; 8]>,
) -> Option<Type> {
    if t.is_tvar_free() {
        return None;
    }
    ensure_sufficient(|| match t {
        Type::Local(idx) if *idx & RIGID_LOCAL_BIT == 0 => {
            self_offset.map(|off| Type::Local(off + *idx))
        }
        Type::Local(_) => None,
        Type::TVar(tv) => {
            let addr = tv.cell_addr();
            if let Some(&slot) = cell_map.get(&addr) {
                return Some(Type::Local(slot));
            }
            if visiting.contains(&addr) {
                return None;
            }
            let key = (addr, 0);
            if let Some(cached) = memo.get(&key) {
                return cached.clone();
            }
            let b = tv.binding()?;
            visiting.push(addr);
            let out = Some(
                rewrite_to_local(&b, cell_map, absorbed, self_offset, memo, visiting)
                    .unwrap_or(b),
            );
            visiting.pop();
            memo.insert(key, out.clone());
            out
        }
        Type::Scheme(sr) => {
            absorbed.get(&sr.graph.id()).map(|&base| Type::Local(base + sr.slot))
        }
        Type::Settled(s) => {
            let nt =
                rewrite_to_local(&s.typ, cell_map, absorbed, self_offset, memo, visiting);
            let mut nabove: Option<Vec<Type>> = None;
            for (i, b) in s.above.iter().enumerate() {
                if let Some(nb) =
                    rewrite_to_local(b, cell_map, absorbed, self_offset, memo, visiting)
                {
                    let v = nabove.get_or_insert_with(|| s.above[..i].to_vec());
                    v.push(nb);
                } else if let Some(v) = &mut nabove {
                    v.push(b.clone());
                }
            }
            (nt.is_some() || nabove.is_some()).then(|| {
                Type::Settled(Settled::with_parts(
                    s.id,
                    s.name.clone(),
                    nt.unwrap_or_else(|| s.typ.clone()),
                    nabove.map(Vec::into_boxed_slice).unwrap_or_else(|| s.above.clone()),
                    s.demanded,
                    s.at_input_end,
                ))
            })
        }
        Type::Rigid(_) | Type::Param(_) => None,
        t => {
            if let Some(key) = t.part_key()
                && let Some(cached) = memo.get(&key)
            {
                return cached.clone();
            }
            let out = t.cow_children(&mut |c| {
                rewrite_to_local(c, cell_map, absorbed, self_offset, memo, visiting)
            });
            if let Some(key) = t.part_key() {
                memo.insert(key, out.clone());
            }
            out
        }
    })
}

impl SchemeGraph {
    fn alloc(
        slots: Box<[SchemeSlot]>,
        left: Box<[SchemeLeft]>,
        external_flags: TypeFlags,
    ) -> Arc<Self> {
        // Reserve one extra tag after the slots for `graph_addr`.
        let slot_base =
            NEXT_SCHEME_SLOT.fetch_add(slots.len() as u64 + 1, AtomicOrdering::Relaxed);
        Arc::new(Self {
            id: SchemeGraphId::new(),
            slot_base,
            slots,
            left,
            external_flags,
        })
    }

    #[inline]
    pub fn id(&self) -> SchemeGraphId {
        self.id
    }

    #[inline]
    pub fn len(&self) -> usize {
        self.slots.len()
    }

    #[inline]
    pub fn is_empty(&self) -> bool {
        self.slots.is_empty()
    }

    #[inline]
    pub fn external_flags(&self) -> TypeFlags {
        self.external_flags
    }

    #[inline]
    pub fn has_external_vars(&self) -> bool {
        self.external_flags.intersects(EXTERNAL_VAR_FLAGS)
    }

    /// Monotonic tagged slot identity (`| 6`, never reused after drop), disjoint
    /// from `node_addr` (`0..=4`), `RigidRef::slot_addr` (`| 5`), and
    /// `TVar::cell_addr` (`| 7`).
    #[inline]
    pub fn slot_addr(&self, slot: u32) -> usize {
        debug_assert!((slot as usize) < self.slots.len());
        (((self.slot_base + slot as u64) as usize) << 3) | 6
    }

    /// Monotonic tagged graph identity (`| 6`, never reused after drop), disjoint
    /// from every `slot_addr` as well as `node_addr`, `RigidRef`, and `TVar`.
    #[inline]
    pub fn graph_addr(&self) -> usize {
        (((self.slot_base + self.slots.len() as u64) as usize) << 3) | 6
    }

    /// Visit every `Type` stored inside this graph's private tables (excluding
    /// `Type::Local`). Callers only need to call this when `has_external_vars`.
    pub fn for_each_external(&self, f: &mut dyn FnMut(&Type)) {
        if !self.has_external_vars() {
            return;
        }
        for_each_slot_and_left_type(&self.slots, &self.left, f);
    }
}

impl Type {
    /// Collect all `SchemeRef`s directly reachable from `self` by name.
    pub fn collect_schemes(&self, out: &mut AHashMap<ArcStr, SchemeRef>) {
        if self.is_tvar_free() {
            return;
        }
        fn go(t: &Type, out: &mut AHashMap<ArcStr, SchemeRef>, seen: &mut PinnedNodeSet) {
            if t.is_tvar_free() {
                return;
            }
            ensure_sufficient(|| match t {
                Type::Scheme(sr) => {
                    out.entry(sr.name.clone()).or_insert_with(|| sr.clone());
                    if seen.insert_id(sr.slot_addr()) {
                        for b in sr.bounds().iter() {
                            go(b, out, seen);
                        }
                    }
                }
                t if !seen.visit_part(t) => (),
                t => t.for_each_child(&mut |c| go(c, out, seen)),
            })
        }
        go(self, out, &mut PinnedNodeSet::new());
    }
}

impl SchemeGraph {
    /// Seal a declared `.gxi` `val` signature (no solver `Known`, no lower
    /// bounds, all open `TVar`s become slots of one immutable `SchemeGraph`).
    pub fn seal_declared(t: &Type) -> Type {
        if t.is_tvar_free() {
            return t.clone();
        }
        let mut addr_to_slot: LPooled<AHashMap<usize, u32>> = LPooled::take();
        let mut ordered: LPooled<Vec<TVar>> = LPooled::take();
        let mut seen_nodes = PinnedNodeSet::new();
        fn collect(
            t: &Type,
            addr_to_slot: &mut AHashMap<usize, u32>,
            ordered: &mut Vec<TVar>,
            seen_nodes: &mut PinnedNodeSet,
        ) {
            if t.is_tvar_free() {
                return;
            }
            ensure_sufficient(|| match t {
                Type::TVar(tv) => {
                    if let Some(b) = tv.binding() {
                        if seen_nodes.insert_id(tv.cell_addr()) {
                            collect(&b, addr_to_slot, ordered, seen_nodes);
                        }
                        return;
                    }
                    let addr = tv.cell_addr();
                    if let std::collections::hash_map::Entry::Vacant(e) =
                        addr_to_slot.entry(addr)
                    {
                        let idx = ordered.len() as u32;
                        e.insert(idx);
                        ordered.push(tv.clone());
                    }
                }
                Type::Rigid(_) | Type::Scheme(_) | Type::Param(_) | Type::Local(_) => (),
                t if !seen_nodes.visit_part(t) => (),
                t => t.for_each_child(&mut |c| {
                    collect(c, addr_to_slot, ordered, seen_nodes)
                }),
            })
        }
        collect(t, &mut addr_to_slot, &mut ordered, &mut seen_nodes);
        let mut i = 0;
        while i < ordered.len() {
            let above = ordered[i].cell_above();
            for b in above.iter() {
                collect(b, &mut addr_to_slot, &mut ordered, &mut seen_nodes);
            }
            i += 1;
        }
        if ordered.is_empty() {
            return t.clone();
        }
        let empty_abs: AHashMap<SchemeGraphId, u32> = AHashMap::default();
        let mut slots: LPooled<Vec<SchemeSlot>> = LPooled::take();
        slots.reserve(ordered.len());
        let mut local_memo: LPooled<AHashMap<NodeKey, Option<Type>>> = LPooled::take();
        let mut visiting: SmallVec<[usize; 8]> = SmallVec::new();
        for tv in ordered.iter() {
            let declared = tv.cell_declared();
            let upper = tv.cell_upper();
            let declared_len = declared.len() as u32;
            let mut bounds_vec: LPooled<Vec<Type>> = LPooled::take();
            let mut bounds_has_local = false;
            for b in declared.iter().chain(upper.iter()) {
                let nb = rewrite_to_local(
                    b,
                    &addr_to_slot,
                    &empty_abs,
                    None,
                    &mut local_memo,
                    &mut visiting,
                )
                .unwrap_or_else(|| b.clone());
                bounds_has_local |= type_has_local(&nb);
                bounds_vec.push(nb);
            }
            slots.push(SchemeSlot {
                name: tv.name.clone(),
                bounds: bounds_vec.drain(..).collect(),
                declared_len,
                bounds_has_local,
                lower: Box::new([]),
                lower_has_local: false,
                feeders: SmallVec::new(),
                sinks: SmallVec::new(),
                from: SmallVec::new(),
                uses: SmallVec::new(),
                left: SmallVec::new(),
                from_solver: false,
                made: false,
                demanded: false,
                copied: false,
                root_negative: false,
                frozen_value: None,
            });
        }
        let external_flags = graph_external_flags(&slots, &[]);
        let graph = Self::alloc(slots.drain(..).collect(), Box::new([]), external_flags);
        let mut ext_map: LPooled<AHashMap<usize, Type>> = LPooled::take();
        for (idx, tv) in ordered.iter().enumerate() {
            ext_map.insert(
                tv.cell_addr(),
                Type::Scheme(SchemeRef {
                    graph: graph.clone(),
                    slot: idx as u32,
                    name: tv.name.clone(),
                }),
            );
        }
        let mut graphs: SchemeRemapMap = AHashMap::default();
        let mut memo = RewriteMemo::new();
        rewrite_type_with_graphs(t, &ext_map, &mut graphs, &mut memo)
            .unwrap_or_else(|| t.clone())
    }

    /// Seal all open `Level::Generic` `TVar`s reachable from `root` into one
    /// immutable `SchemeGraph`, absorbing any reached inner `has_external_vars`
    /// `SchemeGraph`s so `Arc<SchemeGraph>` stays strictly acyclic.
    pub fn seal(root: &Type) -> SealedScheme {
        Self::seal_closing(root, None)
    }

    /// [`Self::seal`] for a definition closing over `closing_depth`: drops
    /// unquantified local body cells deeper than `closing_depth` from
    /// `SchemeSlot::from` (which `copy` never instantiates) and verifies in
    /// debug builds that no unbound external `TVar` deeper than `closing_depth`
    /// remains inside the sealed graph.
    pub fn seal_closing(root: &Type, closing_depth: Option<u32>) -> SealedScheme {
        if root.is_tvar_free() {
            return SealedScheme {
                typ: root.clone(),
                map: AHashMap::default(),
                graphs: AHashMap::default(),
            };
        }
        let mut addr_to_slot: LPooled<AHashMap<usize, u32>> = LPooled::take();
        let mut ordered: LPooled<Vec<TVar>> = LPooled::take();
        let mut absorbed_list: LPooled<Vec<Arc<SchemeGraph>>> = LPooled::take();
        let mut absorbed_set: LPooled<AHashSet<SchemeGraphId>> = LPooled::take();
        let mut seen_nodes = PinnedNodeSet::new();
        fn discover(
            t: &Type,
            addr_to_slot: &mut AHashMap<usize, u32>,
            ordered: &mut Vec<TVar>,
            absorbed_list: &mut Vec<Arc<SchemeGraph>>,
            absorbed_set: &mut AHashSet<SchemeGraphId>,
            seen_nodes: &mut PinnedNodeSet,
        ) {
            if t.is_tvar_free() {
                return;
            }
            ensure_sufficient(|| match t {
                Type::TVar(tv) => {
                    if let Some(b) = tv.binding() {
                        if seen_nodes.insert_id(tv.cell_addr()) {
                            discover(
                                &b,
                                addr_to_slot,
                                ordered,
                                absorbed_list,
                                absorbed_set,
                                seen_nodes,
                            );
                        }
                        return;
                    }
                    if !tv.level().is_generic() {
                        return;
                    }
                    let addr = tv.cell_addr();
                    if let std::collections::hash_map::Entry::Vacant(e) =
                        addr_to_slot.entry(addr)
                    {
                        let idx = ordered.len() as u32;
                        e.insert(idx);
                        ordered.push(tv.clone());
                    }
                }
                Type::Scheme(sr) => {
                    if sr.graph.has_external_vars() && absorbed_set.insert(sr.graph.id())
                    {
                        absorbed_list.push(sr.graph.clone());
                        sr.graph.for_each_external(&mut |ext| {
                            discover(
                                ext,
                                addr_to_slot,
                                ordered,
                                absorbed_list,
                                absorbed_set,
                                seen_nodes,
                            )
                        });
                    }
                }
                Type::Settled(s) => {
                    if seen_nodes.visit_node(t) {
                        discover(
                            &s.typ,
                            addr_to_slot,
                            ordered,
                            absorbed_list,
                            absorbed_set,
                            seen_nodes,
                        );
                        for a in s.above.iter() {
                            discover(
                                a,
                                addr_to_slot,
                                ordered,
                                absorbed_list,
                                absorbed_set,
                                seen_nodes,
                            );
                        }
                    }
                }
                Type::Rigid(_) | Type::Param(_) | Type::Local(_) => (),
                t if !seen_nodes.visit_part(t) => (),
                t => t.for_each_child(&mut |c| {
                    discover(
                        c,
                        addr_to_slot,
                        ordered,
                        absorbed_list,
                        absorbed_set,
                        seen_nodes,
                    )
                }),
            })
        }
        discover(
            root,
            &mut addr_to_slot,
            &mut ordered,
            &mut absorbed_list,
            &mut absorbed_set,
            &mut seen_nodes,
        );
        let mut i = 0;
        while i < ordered.len() {
            let v = ordered[i].clone();
            let mut dcx = (
                &mut addr_to_slot,
                &mut ordered,
                &mut absorbed_list,
                &mut absorbed_set,
                &mut seen_nodes,
            );
            bounds::for_each_seal_edge(
                &v,
                true,
                &mut dcx,
                |(a, o, al, as_, sn), t| discover(t, a, o, al, as_, sn),
                |(a, o, al, as_, sn), u| {
                    discover(&Type::TVar(u.clone()), a, o, al, as_, sn)
                },
            );
            i += 1;
        }
        if ordered.is_empty() {
            return SealedScheme {
                typ: root.clone(),
                map: AHashMap::default(),
                graphs: AHashMap::default(),
            };
        }
        // Assign contiguous slot offsets to absorbed inner `has_external_vars`
        // graphs so every back-reference stays `Type::Local(u32)` inside one
        // acyclic `Arc<SchemeGraph>`.
        let mut absorbed_offsets: LPooled<AHashMap<SchemeGraphId, u32>> = LPooled::take();
        let mut next_slot = ordered.len() as u32;
        for g in absorbed_list.iter() {
            absorbed_offsets.insert(g.id(), next_slot);
            next_slot += g.slots.len() as u32;
        }
        let mut neg_cells: SmallVec<[TVar; 8]> = SmallVec::new();
        bounds::negative_cells_of(root, true, &mut neg_cells);
        let mut root_neg: LPooled<AHashSet<usize>> = LPooled::take();
        for v in neg_cells.iter() {
            root_neg.insert(v.cell_addr());
        }

        let mut local_memo: LPooled<AHashMap<NodeKey, Option<Type>>> = LPooled::take();
        let mut visiting: SmallVec<[usize; 8]> = SmallVec::new();
        let mut map_ty = |t: &Type| -> Type {
            rewrite_to_local(
                t,
                &addr_to_slot,
                &absorbed_offsets,
                None,
                &mut local_memo,
                &mut visiting,
            )
            .unwrap_or_else(|| t.clone())
        };
        let map_bind = |v: &TVar, map_ty: &mut dyn FnMut(&Type) -> Type| -> SchemeBind {
            let t = Type::TVar(v.clone());
            match map_ty(&t) {
                Type::Local(idx) if idx & RIGID_LOCAL_BIT == 0 => SchemeBind::Local(idx),
                other => SchemeBind::External(other),
            }
        };

        let is_unsealed_local_from = |b: &SchemeBind| -> bool {
            closing_depth.is_some_and(|d| {
                matches!(
                    b,
                    SchemeBind::External(Type::TVar(tv))
                        if !tv.is_bound()
                            && !tv.level().is_generic()
                            && tv.level().depth() > d
                )
            })
        };

        let mut left_raw: LPooled<Vec<Left>> = LPooled::take();
        let mut left_sealed: LPooled<Vec<SchemeLeft>> = LPooled::take();
        let mut slots: LPooled<Vec<SchemeSlot>> = LPooled::take();
        slots.reserve(next_slot as usize);

        for tv in ordered.iter() {
            let (
                lower,
                declared,
                upper,
                feeders,
                sinks,
                from,
                uses,
                left,
                from_solver,
                made,
                demanded,
                copied,
            ) = tv.peek(|c| {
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
                        k.from.clone(),
                        k.uses.clone(),
                        k.left.clone(),
                        !k.only_from(),
                        k.made,
                        k.demanded,
                        k.copied,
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
                        false,
                        false,
                        false,
                        false,
                    ),
                }
            });
            let declared_len = declared.len() as u32;
            let mut bounds_vec: LPooled<Vec<Type>> = LPooled::take();
            let mut bounds_has_local = false;
            for b in declared.iter().chain(upper.iter()) {
                let nb = map_ty(b);
                bounds_has_local |= type_has_local(&nb);
                bounds_vec.push(nb);
            }
            let mut lower_vec: LPooled<Vec<Type>> = LPooled::take();
            let mut lower_has_local = false;
            for l in lower.iter() {
                let nl = map_ty(l);
                lower_has_local |= type_has_local(&nl);
                lower_vec.push(nl);
            }
            let mut feeders_out: SmallVec<[SchemeBind; 1]> =
                SmallVec::with_capacity(feeders.len());
            for u in feeders.iter() {
                if is_cell_ref(u) {
                    feeders_out.push(map_bind(u, &mut map_ty));
                } else {
                    let t = map_ty(&Type::TVar(u.clone()));
                    if !matches!(t, Type::Bottom)
                        && !lower_vec.iter().any(|x| strictly_identical(x, &t))
                    {
                        lower_has_local |= type_has_local(&t);
                        lower_vec.push(t);
                    }
                }
            }
            let mut sinks_out: SmallVec<[SchemeBind; 1]> =
                SmallVec::with_capacity(sinks.len());
            for u in sinks.iter() {
                if is_cell_ref(u) {
                    sinks_out.push(map_bind(u, &mut map_ty));
                } else {
                    let t = map_ty(&Type::TVar(u.clone()));
                    if !matches!(t, Type::Any)
                        && !bounds_vec.iter().any(|x| strictly_identical(x, &t))
                    {
                        bounds_has_local |= type_has_local(&t);
                        bounds_vec.push(t);
                    }
                }
            }
            let feeders = feeders_out;
            let sinks = sinks_out;
            let from = from
                .iter()
                .filter(|u| is_cell_ref(u))
                .map(|u| map_bind(u, &mut map_ty))
                .filter(|b| !is_unsealed_local_from(b))
                .collect();
            let mut sealed_uses = SmallVec::with_capacity(uses.len());
            for (u, met, made_site) in uses.iter() {
                let su = match u {
                    Use::Field { field, out, write } => SchemeUse::Field {
                        field: field.clone(),
                        out: map_ty(out),
                        write: *write,
                    },
                    Use::Index { i, out, write, from } => SchemeUse::Index {
                        i: *i,
                        out: map_ty(out),
                        write: *write,
                        from: from.clone(),
                    },
                    Use::Element { out } => SchemeUse::Element { out: map_ty(out) },
                    Use::Call { args, out, throws } => SchemeUse::Call {
                        args: args.iter().map(|(l, t)| (l.clone(), map_ty(t))).collect(),
                        out: map_ty(out),
                        throws: map_ty(throws),
                    },
                    Use::With { fields, out } => SchemeUse::With {
                        fields: fields
                            .iter()
                            .map(|(n, t)| (n.clone(), map_ty(t)))
                            .collect(),
                        out: map_ty(out),
                    },
                    Use::Write { value } => SchemeUse::Write { value: map_ty(value) },
                    Use::Select(_) => continue,
                    Use::Routed(_, of) => {
                        let t = of.map_vars(
                            &mut map_ty,
                            &mut |mt, ty| mt(ty),
                            &mut |mt, v| map_bind(v, mt),
                        );
                        SchemeUse::Routed(Arc::new(t))
                    }
                    Use::Method {
                        method,
                        name,
                        typings,
                        receiver,
                        at,
                        args,
                        out,
                        throws,
                        ..
                    } => SchemeUse::Method {
                        method: *method,
                        name: name.clone(),
                        typings: typings.iter().cloned().collect(),
                        receiver: *receiver,
                        at: *at,
                        args: args.iter().map(|(l, t)| (l.clone(), map_ty(t))).collect(),
                        out: map_ty(out),
                        throws: map_ty(throws),
                    },
                };
                sealed_uses.push((su, *met, made_site.clone()));
            }
            let mut slot_left: SmallVec<[u32; 0]> = SmallVec::new();
            for l in left.iter() {
                // CR claude for claude: [perf/low] Each leftover check of each cell is
                // compared with every distinct check listed so far, so sealing a
                // definition takes time quadratic in the checks it leaves to its
                // instances. It shows once a scheme holds thousands of them: a chain of
                // functions that each call the one below twice over `x.a < y.a` checks
                // in 3.3 s at 14 levels and 11.9 s at 15, against 0.7 s and 1.5 s for
                // the same chain over `x.a + y.a`, which leaves none. One function with
                // 1000 such comparisons does not show it. Stack samples at 16 levels
                // are all in `Left::same` here. Look the check up in a hash map by a
                // structural hash consistent with `Left::same`, with the Arc address as
                // a first try only: `same` also joins equal pairs in different
                // allocations, and the address alone would list those twice. The `done`
                // scan in copy.rs's instantiation has the same shape. probe:
                // design/review-2026-12-26/repro/t-scheme-seal-left-quadratic.sh
                // (t-scheme-04)
                let idx = if let Some(pos) = left_raw.iter().position(|e| e.same(l)) {
                    pos as u32
                } else {
                    let sl = match l {
                        Left::Held(p) => SchemeLeft::Held(map_ty(&p.0), map_ty(&p.1)),
                        Left::Compared(p) => {
                            SchemeLeft::Compared(map_ty(&p.0), map_ty(&p.1), p.2)
                        }
                        Left::Asked(a) => SchemeLeft::Asked(
                            map_ty(&a.0),
                            a.1.iter().map(&mut map_ty).collect(),
                            a.2.clone(),
                        ),
                        Left::Single(u) => SchemeLeft::Single(map_bind(u, &mut map_ty)),
                        Left::Waiting(of, w) => {
                            let t = of.map_vars(
                                &mut map_ty,
                                &mut |mt, ty| mt(ty),
                                &mut |mt, v| map_bind(v, mt),
                            );
                            SchemeLeft::Waiting(Arc::new(t), map_ty(w))
                        }
                    };
                    let pos = left_sealed.len() as u32;
                    left_raw.push(l.clone());
                    left_sealed.push(sl);
                    pos
                };
                if !slot_left.contains(&idx) {
                    slot_left.push(idx);
                }
            }
            slots.push(SchemeSlot {
                name: tv.name.clone(),
                bounds: bounds_vec.drain(..).collect(),
                declared_len,
                bounds_has_local,
                lower: lower_vec.drain(..).collect(),
                lower_has_local,
                feeders,
                sinks,
                from,
                uses: sealed_uses,
                left: slot_left,
                from_solver,
                made,
                demanded,
                copied,
                root_negative: root_neg.contains(&tv.cell_addr()),
                frozen_value: None,
            });
        }

        // Absorb inner `has_external_vars` graphs into the same `SchemeGraph`.
        for g in absorbed_list.iter() {
            let off = absorbed_offsets[&g.id()];
            let left_off = left_sealed.len() as u32;
            let mut gmemo: LPooled<AHashMap<NodeKey, Option<Type>>> = LPooled::take();
            let mut gvisit: SmallVec<[usize; 8]> = SmallVec::new();
            let map_inner_ty = |t: &Type,
                                gmemo: &mut AHashMap<NodeKey, Option<Type>>,
                                gvisit: &mut SmallVec<[usize; 8]>|
             -> Option<Type> {
                rewrite_to_local(
                    t,
                    &addr_to_slot,
                    &absorbed_offsets,
                    Some(off),
                    gmemo,
                    gvisit,
                )
            };
            let map_inner_bind = |b: &SchemeBind,
                                  gmemo: &mut AHashMap<NodeKey, Option<Type>>,
                                  gvisit: &mut SmallVec<[usize; 8]>|
             -> Option<SchemeBind> {
                match b {
                    SchemeBind::Local(k) => Some(SchemeBind::Local(off + *k)),
                    SchemeBind::External(t) => {
                        map_inner_ty(t, gmemo, gvisit).map(|nt| match nt {
                            Type::Local(idx) if idx & RIGID_LOCAL_BIT == 0 => {
                                SchemeBind::Local(idx)
                            }
                            other => SchemeBind::External(other),
                        })
                    }
                }
            };
            for l in g.left.iter() {
                let nl = l
                    .map_cow(
                        &mut (&mut gmemo, &mut gvisit),
                        &mut |(gmemo, gvisit), t| map_inner_ty(t, gmemo, gvisit),
                        &mut |(gmemo, gvisit), b| map_inner_bind(b, gmemo, gvisit),
                    )
                    .unwrap_or_else(|| l.clone());
                left_sealed.push(nl);
            }
            for slot in g.slots.iter() {
                let mut bounds_vec: LPooled<Vec<Type>> = LPooled::take();
                let mut bounds_has_local = false;
                for b in slot.bounds.iter() {
                    let nb = map_inner_ty(b, &mut gmemo, &mut gvisit)
                        .unwrap_or_else(|| b.clone());
                    bounds_has_local |= type_has_local(&nb);
                    bounds_vec.push(nb);
                }
                let mut lower_vec: LPooled<Vec<Type>> = LPooled::take();
                let mut lower_has_local = false;
                for l in slot.lower.iter() {
                    let nl = map_inner_ty(l, &mut gmemo, &mut gvisit)
                        .unwrap_or_else(|| l.clone());
                    lower_has_local |= type_has_local(&nl);
                    lower_vec.push(nl);
                }
                let mut dummy_changed = false;
                let feeders = rewrite_slot_binds(
                    &slot.feeders,
                    BindRole::Feeder,
                    &mut dummy_changed,
                    &mut lower_vec,
                    &mut lower_has_local,
                    &mut bounds_vec,
                    &mut bounds_has_local,
                    &mut (&mut gmemo, &mut gvisit),
                    |(gmemo, gvisit), b| map_inner_bind(b, gmemo, gvisit),
                    |(gmemo, gvisit), t| map_inner_ty(t, gmemo, gvisit),
                );
                let sinks = rewrite_slot_binds(
                    &slot.sinks,
                    BindRole::Sink,
                    &mut dummy_changed,
                    &mut lower_vec,
                    &mut lower_has_local,
                    &mut bounds_vec,
                    &mut bounds_has_local,
                    &mut (&mut gmemo, &mut gvisit),
                    |(gmemo, gvisit), b| map_inner_bind(b, gmemo, gvisit),
                    |(gmemo, gvisit), t| map_inner_ty(t, gmemo, gvisit),
                );
                let mut from = rewrite_slot_binds(
                    &slot.from,
                    BindRole::From,
                    &mut dummy_changed,
                    &mut lower_vec,
                    &mut lower_has_local,
                    &mut bounds_vec,
                    &mut bounds_has_local,
                    &mut (&mut gmemo, &mut gvisit),
                    |(gmemo, gvisit), b| map_inner_bind(b, gmemo, gvisit),
                    |(gmemo, gvisit), t| map_inner_ty(t, gmemo, gvisit),
                );
                if closing_depth.is_some() {
                    from.retain(|b| !is_unsealed_local_from(b));
                }
                let uses = slot
                    .uses
                    .iter()
                    .map(|(u, met, made)| {
                        let nu = u
                            .map_cow(
                                &mut (&mut gmemo, &mut gvisit),
                                &mut |(gmemo, gvisit), t| map_inner_ty(t, gmemo, gvisit),
                                &mut |(gmemo, gvisit), b| {
                                    map_inner_bind(b, gmemo, gvisit)
                                },
                            )
                            .unwrap_or_else(|| u.clone());
                        (nu, *met, made.clone())
                    })
                    .collect();
                let left = slot.left.iter().map(|&li| left_off + li).collect();
                slots.push(SchemeSlot {
                    name: slot.name.clone(),
                    bounds: bounds_vec.drain(..).collect(),
                    declared_len: slot.declared_len,
                    bounds_has_local,
                    lower: lower_vec.drain(..).collect(),
                    lower_has_local,
                    feeders,
                    sinks,
                    from,
                    uses,
                    left,
                    from_solver: slot.from_solver,
                    made: slot.made,
                    demanded: slot.demanded,
                    copied: slot.copied,
                    root_negative: slot.root_negative,
                    frozen_value: None,
                });
            }
        }

        // Also mark any absorbed slots appearing in negative positions of `root`.
        if !absorbed_offsets.is_empty() {
            let mut neg_locals: LPooled<Vec<u32>> = LPooled::take();
            let root_local = rewrite_to_local(
                root,
                &addr_to_slot,
                &absorbed_offsets,
                None,
                &mut LPooled::take(),
                &mut SmallVec::new(),
            )
            .unwrap_or_else(|| root.clone());
            negative_locals(&root_local, true, &mut neg_locals);
            for &idx in neg_locals.iter() {
                slots[idx as usize].root_negative = true;
            }
        }

        compute_frozen(&mut slots, &mut left_sealed);
        let external_flags = graph_external_flags(&slots, &left_sealed);
        let graph = Self::alloc(
            slots.drain(..).collect(),
            left_sealed.drain(..).collect(),
            external_flags,
        );
        let mut ext_map: AHashMap<usize, Type> = AHashMap::with_capacity(ordered.len());
        for (idx, tv) in ordered.iter().enumerate() {
            ext_map.insert(
                tv.cell_addr(),
                Type::Scheme(SchemeRef {
                    graph: graph.clone(),
                    slot: idx as u32,
                    name: tv.name.clone(),
                }),
            );
        }
        let mut graphs: SchemeRemapMap = AHashMap::default();
        graphs.insert(graph.id(), SchemeRemap::whole(graph.clone(), 0));
        for g in absorbed_list.iter() {
            let gid = g.id();
            let off = absorbed_offsets[&gid];
            graphs.insert(gid, SchemeRemap::from_graph(g, graph.clone(), off));
        }
        let mut memo = RewriteMemo::new();
        let typ = rewrite_type_with_graphs(root, &ext_map, &mut graphs, &mut memo)
            .unwrap_or_else(|| root.clone());
        let sealed = SealedScheme { typ, map: ext_map, graphs };
        #[cfg(debug_assertions)]
        if let Some(d) = closing_depth {
            sealed.assert_closed_over(d);
        }
        sealed
    }

    /// Copy-on-write rewrite of external types inside `this`. Returns `None`
    /// when `this` has no external vars or `f` changed nothing; caches the
    /// result in `graphs` keyed by `this.id()`.
    pub(crate) fn map_types(
        this: &Arc<Self>,
        f: &mut impl FnMut(&Type, &mut SchemeRemapMap) -> Option<Type>,
        graphs: &mut SchemeRemapMap,
    ) -> Option<Arc<Self>> {
        let key = this.id();
        if let Some(existing) = graphs.get(&key) {
            return (!existing.is_identity(this)).then(|| existing.graph.clone());
        }
        if !this.has_external_vars() {
            return None;
        }
        let Some(_guard) = MapTypesVisit::enter(key) else {
            return None;
        };
        // CR claude for claude: [perf/low] This walk has no memo, so a part of the type
        // shared by several parents is rebuilt once per path. A generic function that
        // captures a value built by repeated pairing (`let a1 = (a0, a0)`, ..) inside a
        // definition with a declared variable makes the check take time 2^n in the
        // depth: 1.3 s at 24 levels, 18 s at 28, against 0.15 s at every depth when the
        // parameter is unannotated. Memo by node, as `rewrite_to_local` and
        // `rewrite_type_with_graphs` do. `collapse_group` in `map_group` and
        // `replace_locals_frozen` recurse the same way (found by reading, not
        // triggered): the memo of the first is per member, since its result depends on
        // `off`, and that of the second lasts one walk, since the walk also clears
        // `settled`. probe:
        // design/review-2026-12-26/repro/t-scheme-map-types-dag-exponential.sh
        // (t-scheme-03)
        fn collapse_self(t: &Type, this: &Arc<SchemeGraph>) -> Option<Type> {
            if t.is_tvar_free() {
                return None;
            }
            ensure_sufficient(|| match t {
                Type::Scheme(sr) if Arc::ptr_eq(&sr.graph, this) => {
                    Some(Type::Local(sr.slot))
                }
                Type::Settled(s) => {
                    let nt = collapse_self(&s.typ, this);
                    let mut nabove: Option<Vec<Type>> = None;
                    for (i, a) in s.above.iter().enumerate() {
                        if let Some(na) = collapse_self(a, this) {
                            let v = nabove.get_or_insert_with(|| s.above[..i].to_vec());
                            v.push(na);
                        } else if let Some(v) = &mut nabove {
                            v.push(a.clone());
                        }
                    }
                    (nt.is_some() || nabove.is_some()).then(|| {
                        Type::Settled(Settled::with_parts(
                            s.id,
                            s.name.clone(),
                            nt.unwrap_or_else(|| s.typ.clone()),
                            nabove.map(Into::into).unwrap_or_else(|| s.above.clone()),
                            s.demanded,
                            s.at_input_end,
                        ))
                    })
                }
                Type::TVar(_) | Type::Rigid(_) | Type::Param(_) | Type::Local(_) => None,
                t => t.cow_children(&mut |c| collapse_self(c, this)),
            })
        }
        let mut apply = |t: &Type, graphs: &mut SchemeRemapMap| -> Option<Type> {
            match f(t, graphs) {
                Some(nt) => Some(collapse_self(&nt, this).unwrap_or(nt)),
                None => collapse_self(t, this),
            }
        };
        let mut changed = false;
        let map_bind = |b: &SchemeBind,
                        f: &mut dyn FnMut(&Type, &mut SchemeRemapMap) -> Option<Type>,
                        graphs: &mut SchemeRemapMap|
         -> Option<SchemeBind> {
            match b {
                SchemeBind::Local(_) => None,
                SchemeBind::External(t) => f(t, graphs).map(|nt| match nt {
                    Type::Local(slot) if slot & RIGID_LOCAL_BIT == 0 => {
                        SchemeBind::Local(slot)
                    }
                    other => SchemeBind::External(other),
                }),
            }
        };
        let mut new_slots: LPooled<Vec<SchemeSlot>> = LPooled::take();
        new_slots.reserve(this.slots.len());
        for slot in this.slots.iter() {
            let mut slot_changed = false;
            let mut bounds_vec: LPooled<Vec<Type>> = LPooled::take();
            bounds_vec.reserve(slot.bounds.len());
            let mut bounds_has_local = false;
            for b in slot.bounds.iter() {
                let nb = match apply(b, graphs) {
                    Some(nb) => {
                        slot_changed = true;
                        nb
                    }
                    None => b.clone(),
                };
                bounds_has_local |= type_has_local(&nb);
                bounds_vec.push(nb);
            }
            let mut lower_vec: LPooled<Vec<Type>> = LPooled::take();
            lower_vec.reserve(slot.lower.len());
            let mut lower_has_local = false;
            for l in slot.lower.iter() {
                let nl = match apply(l, graphs) {
                    Some(nl) => {
                        slot_changed = true;
                        nl
                    }
                    None => l.clone(),
                };
                lower_has_local |= type_has_local(&nl);
                lower_vec.push(nl);
            }
            let feeders = rewrite_slot_binds(
                &slot.feeders,
                BindRole::Feeder,
                &mut slot_changed,
                &mut lower_vec,
                &mut lower_has_local,
                &mut bounds_vec,
                &mut bounds_has_local,
                &mut (&mut apply, &mut *graphs),
                |(apply, graphs), b| map_bind(b, *apply, graphs),
                |(apply, graphs), t| apply(t, graphs),
            );
            let sinks = rewrite_slot_binds(
                &slot.sinks,
                BindRole::Sink,
                &mut slot_changed,
                &mut lower_vec,
                &mut lower_has_local,
                &mut bounds_vec,
                &mut bounds_has_local,
                &mut (&mut apply, &mut *graphs),
                |(apply, graphs), b| map_bind(b, *apply, graphs),
                |(apply, graphs), t| apply(t, graphs),
            );
            let from = rewrite_slot_binds(
                &slot.from,
                BindRole::From,
                &mut slot_changed,
                &mut lower_vec,
                &mut lower_has_local,
                &mut bounds_vec,
                &mut bounds_has_local,
                &mut (&mut apply, &mut *graphs),
                |(apply, graphs), b| map_bind(b, *apply, graphs),
                |(apply, graphs), t| apply(t, graphs),
            );
            let mut uses = SmallVec::with_capacity(slot.uses.len());
            for (u, met, made) in slot.uses.iter() {
                let nu = u.map_cow(
                    &mut (&mut apply, &mut *graphs),
                    &mut |(f, graphs), t| f(t, graphs),
                    &mut |(f, graphs), b| map_bind(b, *f, graphs),
                );
                match nu {
                    Some(nu) => {
                        slot_changed = true;
                        uses.push((nu, *met, made.clone()));
                    }
                    None => uses.push((u.clone(), *met, made.clone())),
                }
            }
            changed |= slot_changed;
            new_slots.push(SchemeSlot {
                name: slot.name.clone(),
                bounds: bounds_vec.drain(..).collect(),
                declared_len: slot.declared_len,
                bounds_has_local,
                lower: lower_vec.drain(..).collect(),
                lower_has_local,
                feeders,
                sinks,
                from,
                uses,
                left: slot.left.clone(),
                from_solver: slot.from_solver,
                made: slot.made,
                demanded: slot.demanded,
                copied: slot.copied,
                root_negative: slot.root_negative,
                frozen_value: None,
            });
        }
        let mut new_left: LPooled<Vec<SchemeLeft>> = LPooled::take();
        new_left.reserve(this.left.len());
        for l in this.left.iter() {
            match l.map_cow(
                &mut (&mut apply, &mut *graphs),
                &mut |(f, graphs), t| f(t, graphs),
                &mut |(f, graphs), b| map_bind(b, *f, graphs),
            ) {
                Some(nl) => {
                    changed = true;
                    new_left.push(nl);
                }
                None => new_left.push(l.clone()),
            }
        }
        if !changed {
            graphs.insert(key, SchemeRemap::whole(this.clone(), 0));
            return None;
        }
        compute_frozen(&mut new_slots, &mut new_left);
        let external_flags = graph_external_flags(&new_slots, &new_left);
        let ng = Self::alloc(
            new_slots.drain(..).collect(),
            new_left.drain(..).collect(),
            external_flags,
        );
        graphs.insert(key, SchemeRemap::from_graph(this, ng.clone(), 0));
        Some(ng)
    }

    /// Merge a mutually cyclic group of `SchemeGraph`s into one acyclic
    /// `SchemeGraph`, rewriting every external type via `f` and collapsing any
    /// reference to a member of `members` into a `Type::Local(offset + slot)`.
    // CR claude for claude: [structure/medium] Rebuilding a `SchemeSlot` is written
    // four times: in the seal's loop over absorbed graphs, in `map_types`, here and in
    // `specialize_body`. Each repeats the bounds and lower loops, three ten-argument
    // `rewrite_slot_binds` calls, the uses loop and the whole struct literal, so a new
    // field or a fix has to be made in all four. `map_types` is also this function over
    // one member with both offsets zero (`collapse_self` is `collapse_group` with one
    // member), plus its early exits and a flag that keeps the old graph where nothing
    // changed. Put the slot's rewrite in one `SchemeSlot::rewritten` that takes the
    // type, bind and `left` maps and says whether it changed, call it from the four
    // places, and make `map_types` its early exits over this body; about 300 lines go,
    // `collapse_self` with them. Found by reading; not run. (x-dup-03)
    pub(crate) fn map_group(
        members: &[Arc<Self>],
        f: &mut impl FnMut(&Type, &mut SchemeRemapMap) -> Option<Type>,
        graphs: &mut SchemeRemapMap,
    ) -> Arc<Self> {
        let mut slot_offsets: SmallVec<[u32; 4]> = SmallVec::with_capacity(members.len());
        let mut left_offsets: SmallVec<[u32; 4]> = SmallVec::with_capacity(members.len());
        let mut total_slots = 0u32;
        let mut total_left = 0u32;
        for g in members.iter() {
            slot_offsets.push(total_slots);
            left_offsets.push(total_left);
            total_slots += g.slots.len() as u32;
            total_left += g.left.len() as u32;
        }
        fn collapse_group(
            t: &Type,
            off: u32,
            members: &[Arc<SchemeGraph>],
            slot_offsets: &[u32],
        ) -> Option<Type> {
            if t.is_tvar_free() {
                return None;
            }
            ensure_sufficient(|| match t {
                Type::Local(idx) if *idx & RIGID_LOCAL_BIT == 0 => {
                    (off != 0).then(|| Type::Local(off + *idx))
                }
                Type::Scheme(sr) => members
                    .iter()
                    .position(|m| Arc::ptr_eq(&sr.graph, m))
                    .map(|mi| Type::Local(slot_offsets[mi] + sr.slot)),
                Type::Settled(s) => {
                    let nt = collapse_group(&s.typ, off, members, slot_offsets);
                    let mut nabove: Option<Vec<Type>> = None;
                    for (i, a) in s.above.iter().enumerate() {
                        if let Some(na) = collapse_group(a, off, members, slot_offsets) {
                            let v = nabove.get_or_insert_with(|| s.above[..i].to_vec());
                            v.push(na);
                        } else if let Some(v) = &mut nabove {
                            v.push(a.clone());
                        }
                    }
                    (nt.is_some() || nabove.is_some()).then(|| {
                        Type::Settled(Settled::with_parts(
                            s.id,
                            s.name.clone(),
                            nt.unwrap_or_else(|| s.typ.clone()),
                            nabove.map(Into::into).unwrap_or_else(|| s.above.clone()),
                            s.demanded,
                            s.at_input_end,
                        ))
                    })
                }
                Type::TVar(_) | Type::Rigid(_) | Type::Param(_) | Type::Local(_) => None,
                t => {
                    t.cow_children(&mut |c| collapse_group(c, off, members, slot_offsets))
                }
            })
        }
        let mut new_slots: LPooled<Vec<SchemeSlot>> = LPooled::take();
        new_slots.reserve(total_slots as usize);
        let mut new_left: LPooled<Vec<SchemeLeft>> = LPooled::take();
        new_left.reserve(total_left as usize);
        for (mi, g) in members.iter().enumerate() {
            let off = slot_offsets[mi];
            let loff = left_offsets[mi];
            let mut apply = |t: &Type, graphs: &mut SchemeRemapMap| -> Option<Type> {
                match f(t, graphs) {
                    Some(nt) => Some(
                        collapse_group(&nt, off, members, &slot_offsets).unwrap_or(nt),
                    ),
                    None => collapse_group(t, off, members, &slot_offsets),
                }
            };
            let map_bind =
                |b: &SchemeBind,
                 apply: &mut dyn FnMut(&Type, &mut SchemeRemapMap) -> Option<Type>,
                 graphs: &mut SchemeRemapMap|
                 -> Option<SchemeBind> {
                    match b {
                        SchemeBind::Local(k) => {
                            (off != 0).then(|| SchemeBind::Local(off + *k))
                        }
                        SchemeBind::External(t) => apply(t, graphs).map(|nt| match nt {
                            Type::Local(slot) if slot & RIGID_LOCAL_BIT == 0 => {
                                SchemeBind::Local(slot)
                            }
                            other => SchemeBind::External(other),
                        }),
                    }
                };
            for slot in g.slots.iter() {
                let mut dummy_changed = false;
                let mut bounds_vec: LPooled<Vec<Type>> = LPooled::take();
                bounds_vec.reserve(slot.bounds.len());
                let mut bounds_has_local = false;
                for b in slot.bounds.iter() {
                    let nb = apply(b, graphs).unwrap_or_else(|| b.clone());
                    bounds_has_local |= type_has_local(&nb);
                    bounds_vec.push(nb);
                }
                let mut lower_vec: LPooled<Vec<Type>> = LPooled::take();
                lower_vec.reserve(slot.lower.len());
                let mut lower_has_local = false;
                for l in slot.lower.iter() {
                    let nl = apply(l, graphs).unwrap_or_else(|| l.clone());
                    lower_has_local |= type_has_local(&nl);
                    lower_vec.push(nl);
                }
                let feeders = rewrite_slot_binds(
                    &slot.feeders,
                    BindRole::Feeder,
                    &mut dummy_changed,
                    &mut lower_vec,
                    &mut lower_has_local,
                    &mut bounds_vec,
                    &mut bounds_has_local,
                    &mut (&mut apply, &mut *graphs),
                    |(apply, graphs), b| map_bind(b, *apply, graphs),
                    |(apply, graphs), t| apply(t, graphs),
                );
                let sinks = rewrite_slot_binds(
                    &slot.sinks,
                    BindRole::Sink,
                    &mut dummy_changed,
                    &mut lower_vec,
                    &mut lower_has_local,
                    &mut bounds_vec,
                    &mut bounds_has_local,
                    &mut (&mut apply, &mut *graphs),
                    |(apply, graphs), b| map_bind(b, *apply, graphs),
                    |(apply, graphs), t| apply(t, graphs),
                );
                let from = rewrite_slot_binds(
                    &slot.from,
                    BindRole::From,
                    &mut dummy_changed,
                    &mut lower_vec,
                    &mut lower_has_local,
                    &mut bounds_vec,
                    &mut bounds_has_local,
                    &mut (&mut apply, &mut *graphs),
                    |(apply, graphs), b| map_bind(b, *apply, graphs),
                    |(apply, graphs), t| apply(t, graphs),
                );
                let mut uses = SmallVec::with_capacity(slot.uses.len());
                for (u, met, made) in slot.uses.iter() {
                    let nu = u
                        .map_cow(
                            &mut (&mut apply, &mut *graphs),
                            &mut |(f, graphs), t| f(t, graphs),
                            &mut |(f, graphs), b| map_bind(b, *f, graphs),
                        )
                        .unwrap_or_else(|| u.clone());
                    uses.push((nu, *met, made.clone()));
                }
                let left = slot.left.iter().map(|&li| loff + li).collect();
                new_slots.push(SchemeSlot {
                    name: slot.name.clone(),
                    bounds: bounds_vec.drain(..).collect(),
                    declared_len: slot.declared_len,
                    bounds_has_local,
                    lower: lower_vec.drain(..).collect(),
                    lower_has_local,
                    feeders,
                    sinks,
                    from,
                    uses,
                    left,
                    from_solver: slot.from_solver,
                    made: slot.made,
                    demanded: slot.demanded,
                    copied: slot.copied,
                    root_negative: slot.root_negative,
                    frozen_value: None,
                });
            }
            for l in g.left.iter() {
                let nl = l
                    .map_cow(
                        &mut (&mut apply, &mut *graphs),
                        &mut |(f, graphs), t| f(t, graphs),
                        &mut |(f, graphs), b| map_bind(b, *f, graphs),
                    )
                    .unwrap_or_else(|| l.clone());
                new_left.push(nl);
            }
        }
        compute_frozen(&mut new_slots, &mut new_left);
        let external_flags = graph_external_flags(&new_slots, &new_left);
        let ng = Self::alloc(
            new_slots.drain(..).collect(),
            new_left.drain(..).collect(),
            external_flags,
        );
        for (mi, g) in members.iter().enumerate() {
            graphs
                .insert(g.id(), SchemeRemap::from_graph(g, ng.clone(), slot_offsets[mi]));
        }
        ng
    }

    /// Resolve `sr` through `cells` and `graphs` during specialization,
    /// chasing any chain of remaps and specializing the target graph on demand.
    pub(crate) fn resolve_specialize(
        sr: &SchemeRef,
        cells: &AHashMap<usize, TVar>,
        graphs: &mut SchemeRemapMap,
    ) -> Option<Type> {
        let mut visiting: SmallVec<[SchemeGraphId; 8]> = SmallVec::new();
        Self::resolve_specialize_inner(sr, cells, graphs, &mut visiting)
    }

    fn resolve_specialize_inner(
        sr: &SchemeRef,
        cells: &AHashMap<usize, TVar>,
        graphs: &mut SchemeRemapMap,
        visiting: &mut SmallVec<[SchemeGraphId; 8]>,
    ) -> Option<Type> {
        let mut cur = sr.clone();
        let mut moved = false;
        loop {
            if let Some(tv) = cells.get(&cur.slot_addr()) {
                return Some(Type::TVar(tv.renamed(sr.name.clone())));
            }
            if let Some(val) = cur.frozen_value() {
                return Some(val.clone());
            }
            if let Some(remap) = graphs.get(&cur.graph.id()) {
                if remap.is_identity(&cur.graph) {
                    break;
                }
                if let Some(next) = remap.try_map_ref(&cur) {
                    cur = next;
                    moved = true;
                    continue;
                }
            }
            break;
        }
        if let Some(remap) =
            SchemeGraph::specialize_inner(&cur.graph, cells, graphs, visiting)
            && let Some(next) = remap.try_map_ref(&cur)
        {
            return Some(next.frozen_value().cloned().unwrap_or(Type::Scheme(next)));
        }
        moved.then_some(Type::Scheme(cur))
    }

    /// Specialize `this` for an enclosing instance whose cell map is `cells`
    /// and graph remap is `graphs`: slots of `this` present in `cells` are
    /// substituted with their instance `TVar`s, and the remaining slots stay in
    /// a new immutable `SchemeGraph` (recursively specializing any external
    /// references). Returns `None` when `this` needs no rewriting (no slot in
    /// `cells` and `!this.has_external_vars`).
    fn specialize_inner(
        this: &Arc<Self>,
        cells: &AHashMap<usize, TVar>,
        graphs: &mut SchemeRemapMap,
        visiting: &mut SmallVec<[SchemeGraphId; 8]>,
    ) -> Option<SchemeRemap> {
        let key = this.id();
        if let Some(existing) = graphs.get(&key) {
            return (!existing.is_identity(this)).then(|| existing.clone());
        }
        let n = this.slots.len();
        let any_own_in_cells =
            (0..n).any(|i| cells.contains_key(&this.slot_addr(i as u32)));
        if !any_own_in_cells && !this.has_external_vars() {
            return None;
        }
        if visiting.contains(&key) {
            return None;
        }
        visiting.push(key);
        let res =
            Self::specialize_body(this, key, any_own_in_cells, cells, graphs, visiting);
        visiting.pop();
        res
    }

    fn specialize_body(
        this: &Arc<Self>,
        key: SchemeGraphId,
        any_own_in_cells: bool,
        cells: &AHashMap<usize, TVar>,
        graphs: &mut SchemeRemapMap,
        visiting: &mut SmallVec<[SchemeGraphId; 8]>,
    ) -> Option<SchemeRemap> {
        let n = this.slots.len();
        let mut slot_remap: LPooled<Vec<u32>> = LPooled::take();
        slot_remap.resize(n, u32::MAX);
        let mut kept_old: LPooled<Vec<usize>> = LPooled::take();
        for i in 0..n {
            if !cells.contains_key(&this.slot_addr(i as u32)) {
                slot_remap[i] = kept_old.len() as u32;
                kept_old.push(i);
            }
        }
        let rewrite_sub = |t: &Type,
                           this: &Arc<SchemeGraph>,
                           slot_remap: &[u32],
                           cells: &AHashMap<usize, TVar>,
                           graphs: &mut SchemeRemapMap,
                           visiting: &mut SmallVec<[SchemeGraphId; 8]>,
                           memo: &mut AHashMap<NodeKey, Option<Type>>|
         -> Option<Type> {
            fn go(
                t: &Type,
                this: &Arc<SchemeGraph>,
                slot_remap: &[u32],
                cells: &AHashMap<usize, TVar>,
                graphs: &mut SchemeRemapMap,
                visiting: &mut SmallVec<[SchemeGraphId; 8]>,
                memo: &mut AHashMap<NodeKey, Option<Type>>,
            ) -> Option<Type> {
                if t.is_tvar_free() {
                    return None;
                }
                ensure_sufficient(|| match t {
                    Type::Local(idx) if *idx & RIGID_LOCAL_BIT == 0 => {
                        let iu = *idx as usize;
                        if let Some(tv) = cells.get(&this.slot_addr(*idx)) {
                            Some(Type::TVar(tv.clone()))
                        } else {
                            let mapped = slot_remap[iu];
                            (mapped != *idx).then_some(Type::Local(mapped))
                        }
                    }
                    Type::Local(_) => None,
                    Type::TVar(tv) => match tv.binding() {
                        Some(b) => {
                            let key = (tv.cell_addr(), 0);
                            if let Some(cached) = memo.get(&key) {
                                return cached.clone();
                            }
                            memo.insert(key, None);
                            let r = Some(
                                go(&b, this, slot_remap, cells, graphs, visiting, memo)
                                    .unwrap_or(b),
                            );
                            memo.insert(key, r.clone());
                            r
                        }
                        None => {
                            cells.get(&tv.cell_addr()).map(|f| Type::TVar(f.named_as(tv)))
                        }
                    },
                    Type::Scheme(sr) => {
                        if let Some(tv) = cells.get(&sr.slot_addr()) {
                            return Some(Type::TVar(tv.renamed(sr.name.clone())));
                        }
                        if let Some(val) = sr.frozen_value() {
                            return Some(val.clone());
                        }
                        if Arc::ptr_eq(&sr.graph, this) {
                            return Some(Type::Local(slot_remap[sr.slot as usize]));
                        }
                        SchemeGraph::resolve_specialize_inner(sr, cells, graphs, visiting)
                    }
                    t => {
                        if let Some(key) = t.part_key()
                            && let Some(cached) = memo.get(&key)
                        {
                            return cached.clone();
                        }
                        let out = t.cow_children(&mut |c| {
                            go(c, this, slot_remap, cells, graphs, visiting, memo)
                        });
                        if let Some(key) = t.part_key() {
                            memo.insert(key, out.clone());
                        }
                        out
                    }
                })
            }
            go(t, this, slot_remap, cells, graphs, visiting, memo)
        };
        let rewrite_bind = |b: &SchemeBind,
                            this: &Arc<SchemeGraph>,
                            slot_remap: &[u32],
                            cells: &AHashMap<usize, TVar>,
                            graphs: &mut SchemeRemapMap,
                            visiting: &mut SmallVec<[SchemeGraphId; 8]>,
                            memo: &mut AHashMap<NodeKey, Option<Type>>|
         -> Option<SchemeBind> {
            match b {
                SchemeBind::Local(idx) => {
                    if let Some(tv) = cells.get(&this.slot_addr(*idx)) {
                        Some(SchemeBind::External(Type::TVar(tv.clone())))
                    } else {
                        let mapped = slot_remap[*idx as usize];
                        (mapped != *idx).then_some(SchemeBind::Local(mapped))
                    }
                }
                SchemeBind::External(t) => rewrite_sub(
                    t, this, slot_remap, cells, graphs, visiting, memo,
                )
                .map(|nt| match nt {
                    Type::Local(idx) if idx & RIGID_LOCAL_BIT == 0 => {
                        SchemeBind::Local(idx)
                    }
                    other => SchemeBind::External(other),
                }),
            }
        };

        let mut changed = any_own_in_cells;
        let mut memo: LPooled<AHashMap<NodeKey, Option<Type>>> = LPooled::take();
        // Remap only the `left` entries still referenced by kept slots.
        let mut left_remap: LPooled<Vec<u32>> = LPooled::take();
        left_remap.resize(this.left.len(), u32::MAX);
        let mut new_left: LPooled<Vec<SchemeLeft>> = LPooled::take();
        for &old_i in kept_old.iter() {
            for &li in this.slots[old_i].left.iter() {
                let lu = li as usize;
                if left_remap[lu] == u32::MAX {
                    left_remap[lu] = new_left.len() as u32;
                    let l = &this.left[lu];
                    let nl = match l.map_cow(
                        &mut (&mut *graphs, &mut *visiting, &mut memo),
                        &mut |(graphs, visiting, memo), t| {
                            rewrite_sub(
                                t,
                                this,
                                &slot_remap,
                                cells,
                                graphs,
                                visiting,
                                memo,
                            )
                        },
                        &mut |(graphs, visiting, memo), b| {
                            rewrite_bind(
                                b,
                                this,
                                &slot_remap,
                                cells,
                                graphs,
                                visiting,
                                memo,
                            )
                        },
                    ) {
                        Some(nl) => {
                            changed = true;
                            nl
                        }
                        None => l.clone(),
                    };
                    new_left.push(nl);
                }
            }
        }
        let mut new_slots: LPooled<Vec<SchemeSlot>> = LPooled::take();
        new_slots.reserve(kept_old.len());
        for &old_i in kept_old.iter() {
            let slot = &this.slots[old_i];
            let mut bounds_vec: LPooled<Vec<Type>> = LPooled::take();
            let mut bounds_has_local = false;
            for b in slot.bounds.iter() {
                let nb = match rewrite_sub(
                    b,
                    this,
                    &slot_remap,
                    cells,
                    graphs,
                    visiting,
                    &mut memo,
                ) {
                    Some(nb) => {
                        changed = true;
                        nb
                    }
                    None => b.clone(),
                };
                bounds_has_local |= type_has_local(&nb);
                bounds_vec.push(nb);
            }
            let mut lower_vec: LPooled<Vec<Type>> = LPooled::take();
            let mut lower_has_local = false;
            for l in slot.lower.iter() {
                let nl = match rewrite_sub(
                    l,
                    this,
                    &slot_remap,
                    cells,
                    graphs,
                    visiting,
                    &mut memo,
                ) {
                    Some(nl) => {
                        changed = true;
                        nl
                    }
                    None => l.clone(),
                };
                lower_has_local |= type_has_local(&nl);
                lower_vec.push(nl);
            }
            let feeders = rewrite_slot_binds(
                &slot.feeders,
                BindRole::Feeder,
                &mut changed,
                &mut lower_vec,
                &mut lower_has_local,
                &mut bounds_vec,
                &mut bounds_has_local,
                &mut (&mut *graphs, &mut *visiting, &mut memo),
                |(graphs, visiting, memo), b| {
                    rewrite_bind(b, this, &slot_remap, cells, graphs, visiting, memo)
                },
                |(graphs, visiting, memo), t| {
                    rewrite_sub(t, this, &slot_remap, cells, graphs, visiting, memo)
                },
            );
            let sinks = rewrite_slot_binds(
                &slot.sinks,
                BindRole::Sink,
                &mut changed,
                &mut lower_vec,
                &mut lower_has_local,
                &mut bounds_vec,
                &mut bounds_has_local,
                &mut (&mut *graphs, &mut *visiting, &mut memo),
                |(graphs, visiting, memo), b| {
                    rewrite_bind(b, this, &slot_remap, cells, graphs, visiting, memo)
                },
                |(graphs, visiting, memo), t| {
                    rewrite_sub(t, this, &slot_remap, cells, graphs, visiting, memo)
                },
            );
            let from = rewrite_slot_binds(
                &slot.from,
                BindRole::From,
                &mut changed,
                &mut lower_vec,
                &mut lower_has_local,
                &mut bounds_vec,
                &mut bounds_has_local,
                &mut (&mut *graphs, &mut *visiting, &mut memo),
                |(graphs, visiting, memo), b| {
                    rewrite_bind(b, this, &slot_remap, cells, graphs, visiting, memo)
                },
                |(graphs, visiting, memo), t| {
                    rewrite_sub(t, this, &slot_remap, cells, graphs, visiting, memo)
                },
            );
            let mut uses = SmallVec::with_capacity(slot.uses.len());
            for (u, met, made) in slot.uses.iter() {
                let nu = u.map_cow(
                    &mut (&mut *graphs, &mut *visiting, &mut memo),
                    &mut |(graphs, visiting, memo), t| {
                        rewrite_sub(t, this, &slot_remap, cells, graphs, visiting, memo)
                    },
                    &mut |(graphs, visiting, memo), b| {
                        rewrite_bind(b, this, &slot_remap, cells, graphs, visiting, memo)
                    },
                );
                match nu {
                    Some(nu) => {
                        changed = true;
                        uses.push((nu, *met, made.clone()));
                    }
                    None => uses.push((u.clone(), *met, made.clone())),
                }
            }
            let left = slot.left.iter().map(|&li| left_remap[li as usize]).collect();
            new_slots.push(SchemeSlot {
                name: slot.name.clone(),
                bounds: bounds_vec.drain(..).collect(),
                declared_len: slot.declared_len,
                bounds_has_local,
                lower: lower_vec.drain(..).collect(),
                lower_has_local,
                feeders,
                sinks,
                from,
                uses,
                left,
                from_solver: slot.from_solver,
                made: slot.made,
                demanded: slot.demanded,
                copied: slot.copied,
                root_negative: slot.root_negative,
                frozen_value: None,
            });
        }
        if !changed {
            graphs.insert(key, SchemeRemap::whole(this.clone(), 0));
            return None;
        }
        compute_frozen(&mut new_slots, &mut new_left);
        let external_flags = graph_external_flags(&new_slots, &new_left);
        let ng = Self::alloc(
            new_slots.drain(..).collect(),
            new_left.drain(..).collect(),
            external_flags,
        );
        let remap = if any_own_in_cells {
            SchemeRemap::from_slots(this, ng.clone(), slot_remap.drain(..).collect())
        } else {
            SchemeRemap::from_graph(this, ng.clone(), 0)
        };
        graphs.insert(ng.id(), SchemeRemap::whole(ng, 0));
        graphs.insert(key, remap.clone());
        Some(remap)
    }

    pub(crate) fn image_encode(&self, buf: &mut impl BufMut) -> Result<(), PackError> {
        encode_varint(self.slots.len() as u64, buf);
        for slot in self.slots.iter() {
            slot.name.encode(buf)?;
            slice_encode(&slot.bounds, buf)?;
            encode_varint(slot.declared_len as u64, buf);
            slice_encode(&slot.lower, buf)?;
            slice_encode(&slot.feeders, buf)?;
            slice_encode(&slot.sinks, buf)?;
            slice_encode(&slot.from, buf)?;
            encode_varint(slot.uses.len() as u64, buf);
            for (u, met, _) in slot.uses.iter() {
                u.image_encode(buf)?;
                met.encode(buf)?;
            }
            encode_varint(slot.left.len() as u64, buf);
            for &li in slot.left.iter() {
                encode_varint(li as u64, buf);
            }
            let flags: u8 = (slot.from_solver as u8)
                | ((slot.made as u8) << 1)
                | ((slot.demanded as u8) << 2)
                | ((slot.copied as u8) << 3)
                | ((slot.root_negative as u8) << 4)
                | ((slot.bounds_has_local as u8) << 5)
                | ((slot.lower_has_local as u8) << 6)
                | ((slot.frozen_value.is_some() as u8) << 7);
            flags.encode(buf)?;
            if let Some(fv) = &slot.frozen_value {
                fv.encode(buf)?;
            }
        }
        encode_varint(self.left.len() as u64, buf);
        for l in self.left.iter() {
            l.image_encode(buf)?;
        }
        self.has_external_vars().encode(buf)
    }

    pub(crate) fn image_decode(buf: &mut impl Buf) -> Result<Arc<Self>, PackError> {
        let _allow_local = AllowSchemeLocal::enter();
        let n_slots = decode_count(buf, 1)?;
        let mut slots = Vec::with_capacity(n_slots.min(PREALLOC_CAP));
        for _ in 0..n_slots {
            let name = ArcStr::decode(buf)?;
            let bounds: Vec<Type> = Pack::decode(buf)?;
            let declared_len = u32::try_from(decode_varint(buf)?)
                .map_err(|_| PackError::InvalidFormat)?;
            if declared_len as usize > bounds.len() {
                return Err(PackError::InvalidFormat);
            }
            let lower: Vec<Type> = Pack::decode(buf)?;
            let feeders: Vec<SchemeBind> = Pack::decode(buf)?;
            let sinks: Vec<SchemeBind> = Pack::decode(buf)?;
            let from: Vec<SchemeBind> = Pack::decode(buf)?;
            let n_uses = decode_count(buf, 1)?;
            let mut uses = SmallVec::with_capacity(n_uses.min(PREALLOC_CAP));
            for _ in 0..n_uses {
                uses.push((SchemeUse::image_decode(buf)?, bool::decode(buf)?, None));
            }
            let n_left = decode_count(buf, 1)?;
            let mut left = SmallVec::with_capacity(n_left.min(PREALLOC_CAP));
            for _ in 0..n_left {
                left.push(
                    u32::try_from(decode_varint(buf)?)
                        .map_err(|_| PackError::InvalidFormat)?,
                );
            }
            let flags = u8::decode(buf)?;
            let frozen_value =
                if flags & (1 << 7) != 0 { Some(Type::decode(buf)?) } else { None };
            let bounds_has_local = bounds.iter().any(type_has_local);
            let lower_has_local = lower.iter().any(type_has_local);
            slots.push(SchemeSlot {
                name,
                bounds: bounds.into_boxed_slice(),
                declared_len,
                bounds_has_local,
                lower: lower.into_boxed_slice(),
                lower_has_local,
                feeders: feeders.into_iter().collect(),
                sinks: sinks.into_iter().collect(),
                from: from.into_iter().collect(),
                uses,
                left,
                from_solver: flags & (1 << 0) != 0,
                made: flags & (1 << 1) != 0,
                demanded: flags & (1 << 2) != 0,
                copied: flags & (1 << 3) != 0,
                root_negative: flags & (1 << 4) != 0,
                frozen_value,
            });
        }
        let n_left = decode_count(buf, 1)?;
        let mut left = Vec::with_capacity(n_left.min(PREALLOC_CAP));
        for _ in 0..n_left {
            left.push(SchemeLeft::image_decode(buf)?);
        }
        let slot_count = slots.len();
        fn check_locals(
            t: &Type,
            slot_count: usize,
            allow_local: bool,
            seen: &mut PinnedNodeSet,
        ) -> bool {
            if !t.type_flags().intersects(TypeFlags::LOCAL | TypeFlags::RIGID_LOCAL) {
                return true;
            }
            ensure_sufficient(|| match t {
                Type::Local(idx) => {
                    allow_local
                        && *idx & RIGID_LOCAL_BIT == 0
                        && (*idx as usize) < slot_count
                }
                Type::Scheme(_) | Type::Rigid(_) | Type::Param(_) | Type::TVar(_) => true,
                Type::Settled(s) => {
                    if !seen.visit_node(t) {
                        return true;
                    }
                    check_locals(&s.typ, slot_count, allow_local, seen)
                        && s.above
                            .iter()
                            .all(|a| check_locals(a, slot_count, allow_local, seen))
                }
                t => {
                    if !seen.visit_part(t) {
                        return true;
                    }
                    t.try_for_each_child(&mut |c| {
                        if check_locals(c, slot_count, allow_local, seen) {
                            ControlFlow::Continue(())
                        } else {
                            ControlFlow::Break(())
                        }
                    })
                    .is_continue()
                }
            })
        }
        let mut ok = true;
        let mut seen = PinnedNodeSet::new();
        let check_bind = |b: &SchemeBind, ok: &mut bool, seen: &mut PinnedNodeSet| {
            if !*ok {
                return;
            }
            match b {
                SchemeBind::Local(idx) => {
                    if (*idx as usize) >= slot_count {
                        *ok = false;
                    }
                }
                SchemeBind::External(t) => {
                    if !check_locals(t, slot_count, true, seen) {
                        *ok = false;
                    }
                }
            }
        };
        for slot in slots.iter() {
            if slot.left.iter().any(|&li| li as usize >= left.len()) {
                return Err(PackError::InvalidFormat);
            }
            if let Some(fv) = &slot.frozen_value
                && !check_locals(fv, slot_count, false, &mut seen)
            {
                return Err(PackError::InvalidFormat);
            }
            for b in slot.bounds.iter().chain(slot.lower.iter()) {
                if !check_locals(b, slot_count, true, &mut seen) {
                    return Err(PackError::InvalidFormat);
                }
            }
            for b in slot.feeders.iter().chain(slot.sinks.iter()).chain(slot.from.iter())
            {
                check_bind(b, &mut ok, &mut seen);
            }
            for (u, _, _) in slot.uses.iter() {
                u.for_each_type_and_bind(
                    &mut (&mut ok, &mut seen),
                    &mut |(ok, seen), t| {
                        if **ok && !check_locals(t, slot_count, true, seen) {
                            **ok = false;
                        }
                    },
                    &mut |(ok, seen), b| check_bind(b, ok, seen),
                );
            }
            if !ok {
                return Err(PackError::InvalidFormat);
            }
        }
        for l in left.iter() {
            l.for_each_type_and_bind(
                &mut (&mut ok, &mut seen),
                &mut |(ok, seen), t| {
                    if **ok && !check_locals(t, slot_count, true, seen) {
                        **ok = false;
                    }
                },
                &mut |(ok, seen), b| check_bind(b, ok, seen),
            );
            if !ok {
                return Err(PackError::InvalidFormat);
            }
        }
        let _has_external_vars = bool::decode(buf)?;
        let slots = slots.into_boxed_slice();
        let left = left.into_boxed_slice();
        let external_flags = graph_external_flags(&slots, &left);
        Ok(Self::alloc(slots, left, external_flags))
    }
}

thread_local! {
    static ALLOW_SCHEME_LOCAL: std::cell::Cell<u32> = const { std::cell::Cell::new(0) };
}

pub(super) fn allow_scheme_local() -> bool {
    ALLOW_SCHEME_LOCAL.with(|c| c.get() > 0)
}

struct AllowSchemeLocal;

impl AllowSchemeLocal {
    fn enter() -> Self {
        ALLOW_SCHEME_LOCAL.with(|c| c.set(c.get() + 1));
        Self
    }
}

impl Drop for AllowSchemeLocal {
    fn drop(&mut self) {
        ALLOW_SCHEME_LOCAL.with(|c| c.set(c.get() - 1));
    }
}

fn hydrate_scheme_local(t: &Type, graph: &Arc<SchemeGraph>) -> Type {
    if let Type::Local(idx) = t
        && *idx & RIGID_LOCAL_BIT == 0
    {
        return Type::Scheme(SchemeRef::of(graph, *idx));
    }
    fn go(
        t: &Type,
        graph: &Arc<SchemeGraph>,
        memo: &mut AHashMap<NodeKey, Option<Type>>,
    ) -> Option<Type> {
        if !t.type_flags().contains(TypeFlags::LOCAL) {
            return None;
        }
        ensure_sufficient(|| match t {
            Type::Local(idx) if *idx & RIGID_LOCAL_BIT == 0 => {
                Some(Type::Scheme(SchemeRef::of(graph, *idx)))
            }
            Type::TVar(_)
            | Type::Rigid(_)
            | Type::Scheme(_)
            | Type::Param(_)
            | Type::Local(_) => None,
            t => {
                if let Some(key) = t.part_key()
                    && let Some(cached) = memo.get(&key)
                {
                    return cached.clone();
                }
                let out = t.cow_children(&mut |c| go(c, graph, memo));
                if let Some(key) = t.part_key() {
                    memo.insert(key, out.clone());
                }
                out
            }
        })
    }
    go(t, graph, &mut LPooled::take()).unwrap_or_else(|| t.clone())
}

impl SchemeRef {
    #[inline]
    pub fn of(graph: &Arc<SchemeGraph>, slot: u32) -> Self {
        let name = graph.slots[slot as usize].name.clone();
        Self { graph: graph.clone(), slot, name }
    }

    #[inline]
    pub(crate) fn entry(&self) -> &SchemeSlot {
        &self.graph.slots[self.slot as usize]
    }

    #[inline]
    pub fn id(&self) -> SchemeId {
        SchemeId(self.graph.id, self.slot)
    }

    #[inline]
    pub fn graph_id(&self) -> SchemeGraphId {
        self.graph.id
    }

    #[inline]
    pub fn graph(&self) -> &Arc<SchemeGraph> {
        &self.graph
    }

    #[inline]
    pub fn slot(&self) -> u32 {
        self.slot
    }

    #[inline]
    pub fn name(&self) -> &ArcStr {
        &self.name
    }

    #[inline]
    pub fn renamed(&self, name: ArcStr) -> Self {
        Self { graph: self.graph.clone(), slot: self.slot, name }
    }

    #[inline]
    pub fn same_scheme(&self, other: &Self) -> bool {
        self.graph.id == other.graph.id && self.slot == other.slot
    }

    /// Tagged slot address (`| 6`), disjoint from `node_addr` (`0..=4`),
    /// `RigidRef::slot_addr` (`| 5`), and `TVar::cell_addr` (`| 7`).
    #[inline]
    pub fn slot_addr(&self) -> usize {
        self.graph.slot_addr(self.slot)
    }

    #[inline]
    pub fn generated(&self) -> bool {
        self.name.starts_with('_')
    }

    #[inline]
    pub fn unwritten(&self) -> bool {
        let n = self.name.as_str();
        n == "self" || n.starts_with('#')
    }

    #[inline]
    pub fn has_external_vars(&self) -> bool {
        self.graph.has_external_vars()
    }

    #[inline]
    pub fn is_solver_made(&self) -> bool {
        self.entry().from_solver
    }

    #[inline]
    pub fn is_made(&self) -> bool {
        self.entry().made
    }

    #[inline]
    pub fn is_demanded(&self) -> bool {
        self.entry().demanded
    }

    #[inline]
    pub fn is_copied(&self) -> bool {
        self.entry().copied
    }

    #[inline]
    pub fn frozen_value(&self) -> Option<&Type> {
        self.entry().frozen_value.as_ref()
    }

    #[inline]
    pub fn has_bounds(&self) -> bool {
        !self.entry().bounds.is_empty()
    }

    #[inline]
    pub fn has_lower(&self) -> bool {
        !self.entry().lower.is_empty()
    }

    pub fn may_hold_error(&self, env: &Env) -> Result<bool> {
        let no_err = Type::Bound(Bound::NoError);
        for own in self.bounds().iter() {
            if own.implies(env, &no_err)? {
                return Ok(false);
            }
        }
        Ok(true)
    }

    pub fn bounds(&self) -> Cow<'_, [Type]> {
        let e = self.entry();
        if !e.bounds_has_local {
            return Cow::Borrowed(&e.bounds);
        }
        Cow::Owned(
            e.bounds.iter().map(|t| hydrate_scheme_local(t, &self.graph)).collect(),
        )
    }

    pub fn declared(&self) -> Cow<'_, [Type]> {
        let e = self.entry();
        let slice = &e.bounds[..e.declared_len as usize];
        if !e.bounds_has_local {
            return Cow::Borrowed(slice);
        }
        Cow::Owned(slice.iter().map(|t| hydrate_scheme_local(t, &self.graph)).collect())
    }

    pub fn upper(&self) -> Cow<'_, [Type]> {
        let e = self.entry();
        let slice = &e.bounds[e.declared_len as usize..];
        if !e.bounds_has_local {
            return Cow::Borrowed(slice);
        }
        Cow::Owned(slice.iter().map(|t| hydrate_scheme_local(t, &self.graph)).collect())
    }

    pub fn lower(&self) -> Cow<'_, [Type]> {
        let e = self.entry();
        if !e.lower_has_local {
            return Cow::Borrowed(&e.lower);
        }
        Cow::Owned(e.lower.iter().map(|t| hydrate_scheme_local(t, &self.graph)).collect())
    }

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
}

impl fmt::Debug for SchemeRef {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.debug_struct("SchemeRef")
            .field("id", &self.id())
            .field("name", &self.name)
            .finish()
    }
}

impl PartialEq for SchemeRef {
    fn eq(&self, other: &Self) -> bool {
        self.same_scheme(other) && self.name == other.name
    }
}

impl Eq for SchemeRef {}

impl PartialOrd for SchemeRef {
    fn partial_cmp(&self, other: &Self) -> Option<Ordering> {
        Some(self.cmp(other))
    }
}

impl Ord for SchemeRef {
    fn cmp(&self, other: &Self) -> Ordering {
        self.id().cmp(&other.id()).then_with(|| self.name.cmp(&other.name))
    }
}

impl Hash for SchemeRef {
    fn hash<H: Hasher>(&self, state: &mut H) {
        self.id().hash(state);
        self.name.hash(state);
    }
}

impl fmt::Display for SchemeRef {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        super::tvar::fmt_scheme(self, f)
    }
}

/// Open every `Type::Scheme` reachable in `t` into fresh local `TVar`s at
/// `level`, preserving bounds, lower bounds, uses, and sharing across `opened`.
pub(crate) fn open_schemes_raw(
    t: &Type,
    level: Level,
    include_uses: bool,
    opened: &mut AHashMap<usize, TVar>,
) -> Type {
    fn map_t(
        t: &Type,
        cur_graph: Option<&Arc<SchemeGraph>>,
        level: Level,
        include_uses: bool,
        opened: &mut AHashMap<usize, TVar>,
        memo: &mut AHashMap<NodeKey, Option<Type>>,
    ) -> Option<Type> {
        if t.is_tvar_free() {
            return None;
        }
        ensure_sufficient(|| match t {
            Type::Local(idx) if *idx & RIGID_LOCAL_BIT == 0 => {
                let g = cur_graph?;
                let sr = SchemeRef::of(g, *idx);
                Some(Type::TVar(open_slot(&sr, level, include_uses, opened)))
            }
            Type::Local(_) => None,
            Type::Scheme(sr) => {
                Some(Type::TVar(open_slot(sr, level, include_uses, opened)))
            }
            Type::TVar(tv) => {
                let b = tv.binding()?;
                let key = (tv.cell_addr(), 0);
                if let Some(cached) = memo.get(&key) {
                    return cached.clone();
                }
                memo.insert(key, None);
                let out = map_t(&b, cur_graph, level, include_uses, opened, memo);
                memo.insert(key, out.clone());
                out
            }
            t => {
                if let Some(key) = t.part_key()
                    && let Some(cached) = memo.get(&key)
                {
                    return cached.clone();
                }
                let out = t.cow_children(&mut |c| {
                    map_t(c, cur_graph, level, include_uses, opened, memo)
                });
                if let Some(key) = t.part_key() {
                    memo.insert(key, out.clone());
                }
                out
            }
        })
    }
    fn open_bind(
        b: &SchemeBind,
        graph: &Arc<SchemeGraph>,
        level: Level,
        include_uses: bool,
        opened: &mut AHashMap<usize, TVar>,
    ) -> TVar {
        match b {
            SchemeBind::Local(idx) => {
                open_slot(&SchemeRef::of(graph, *idx), level, include_uses, opened)
            }
            SchemeBind::External(t) => match t {
                Type::TVar(tv) => tv.clone(),
                Type::Scheme(sr) => open_slot(sr, level, include_uses, opened),
                other => {
                    let _at = AtLevel::enter(level);
                    let tv = TVar::default();
                    let mapped = map_t(
                        other,
                        Some(graph),
                        level,
                        include_uses,
                        opened,
                        &mut LPooled::take(),
                    )
                    .unwrap_or_else(|| other.clone());
                    tv.write_cell(|c| c.set_binding(Some(mapped)));
                    tv
                }
            },
        }
    }
    fn open_slot(
        sr: &SchemeRef,
        level: Level,
        include_uses: bool,
        opened: &mut AHashMap<usize, TVar>,
    ) -> TVar {
        let addr = sr.slot_addr();
        if let Some(tv) = opened.get(&addr) {
            return if tv.name == sr.name {
                tv.clone()
            } else {
                tv.renamed(sr.name.clone())
            };
        }
        let tv = {
            let _at = AtLevel::enter(level);
            TVar::empty_named(sr.name.clone())
        };
        opened.insert(addr, tv.clone());
        let slot = sr.entry();
        let g = &sr.graph;
        let mut memo: LPooled<AHashMap<NodeKey, Option<Type>>> = LPooled::take();
        let declared: SmallVec<[Type; 1]> = slot.bounds[..slot.declared_len as usize]
            .iter()
            .map(|ty| {
                map_t(ty, Some(g), level, include_uses, opened, &mut memo)
                    .unwrap_or_else(|| ty.clone())
            })
            .collect();
        let upper: SmallVec<[Type; 1]> = slot.bounds[slot.declared_len as usize..]
            .iter()
            .map(|ty| {
                map_t(ty, Some(g), level, include_uses, opened, &mut memo)
                    .unwrap_or_else(|| ty.clone())
            })
            .collect();
        let lower: SmallVec<[Type; 1]> = slot
            .lower
            .iter()
            .map(|ty| {
                map_t(ty, Some(g), level, include_uses, opened, &mut memo)
                    .unwrap_or_else(|| ty.clone())
            })
            .collect();
        let mut uses: SmallVec<[(Use, bool, Option<Made>); 1]> = SmallVec::new();
        if include_uses {
            uses.reserve(slot.uses.len());
            for (u, met, made) in slot.uses.iter() {
                macro_rules! mt {
                    ($ty:expr) => {
                        map_t($ty, Some(g), level, include_uses, opened, &mut memo)
                            .unwrap_or_else(|| $ty.clone())
                    };
                }
                let u = match u {
                    SchemeUse::Field { field, out, write } => {
                        Use::Field { field: field.clone(), out: mt!(out), write: *write }
                    }
                    SchemeUse::Index { i, out, write, from } => Use::Index {
                        i: *i,
                        out: mt!(out),
                        write: *write,
                        from: from.clone(),
                    },
                    SchemeUse::Element { out } => Use::Element { out: mt!(out) },
                    SchemeUse::Call { args, out, throws } => Use::Call {
                        args: args.iter().map(|(l, t)| (l.clone(), mt!(t))).collect(),
                        out: mt!(out),
                        throws: mt!(throws),
                    },
                    SchemeUse::With { fields, out } => Use::With {
                        fields: fields.iter().map(|(n, t)| (n.clone(), mt!(t))).collect(),
                        out: mt!(out),
                    },
                    SchemeUse::Write { value } => Use::Write { value: mt!(value) },
                    SchemeUse::Routed(of) => {
                        let arms: Vec<Arm<TVar>> = of
                            .arms()
                            .iter()
                            .map(|a| Arm {
                                pat: a.pat.map_vars(
                                    &mut (&mut *opened, &mut memo),
                                    &mut |(opened, memo), ty| {
                                        map_t(
                                            ty,
                                            Some(g),
                                            level,
                                            include_uses,
                                            opened,
                                            memo,
                                        )
                                        .unwrap_or_else(|| ty.clone())
                                    },
                                    &mut |(opened, _), b| {
                                        open_bind(b, g, level, include_uses, opened)
                                    },
                                ),
                                guarded: a.guarded,
                            })
                            .collect();
                        let (_, at, lp) = of.parts();
                        Use::Routed(
                            usize::MAX,
                            Arc::new(Template::of_parts(arms, at.clone(), lp.clone())),
                        )
                    }
                    SchemeUse::Method {
                        method,
                        name,
                        typings,
                        receiver,
                        at,
                        args,
                        out,
                        throws,
                    } => Use::Method {
                        method: *method,
                        name: name.clone(),
                        typings: TypSlice::from_iter(typings.iter().cloned()),
                        receiver: *receiver,
                        at: *at,
                        args: args.iter().map(|(l, t)| (l.clone(), mt!(t))).collect(),
                        out: mt!(out),
                        throws: mt!(throws),
                        level,
                    },
                };
                uses.push((u, *met, made.clone()));
            }
        }
        tv.write_cell(|c| {
            c.lower = lower;
            c.above.set(declared, upper);
            if include_uses && (!uses.is_empty() || slot.from_solver) {
                let k = c.solving.get_or_insert_default();
                k.quantified = slot.from_solver;
                k.made = slot.made;
                k.demanded = slot.demanded;
                k.copied = slot.copied;
                k.uses = uses;
            }
        });
        tv
    }
    let mut memo: LPooled<AHashMap<NodeKey, Option<Type>>> = LPooled::take();
    map_t(t, None, level, include_uses, opened, &mut memo).unwrap_or_else(|| t.clone())
}

impl Type {
    /// Whether `self` (following bound `TVar`s) contains any `Type::Scheme`.
    pub fn has_scheme(&self) -> bool {
        let f = self.type_flags();
        if !f.intersects(TypeFlags::SCHEME | TypeFlags::TVAR) {
            return false;
        }
        if !f.intersects(TypeFlags::TVAR | TypeFlags::SETTLED) {
            return true;
        }
        fn go(t: &Type, seen: &mut PinnedNodeSet) -> bool {
            if t.is_tvar_free() {
                return false;
            }
            ensure_sufficient(|| match t {
                Type::Scheme(_) => true,
                Type::TVar(tv) => {
                    seen.insert_id(tv.cell_addr())
                        && tv.binding().is_some_and(|b| go(&b, seen))
                }
                Type::Settled(s) => seen.visit_node(t) && go(&s.typ, seen),
                Type::Rigid(_) | Type::Param(_) | Type::Local(_) => false,
                t if !seen.visit_part(t) => false,
                t => t
                    .try_for_each_child(&mut |c| {
                        if go(c, seen) {
                            ControlFlow::Break(())
                        } else {
                            ControlFlow::Continue(())
                        }
                    })
                    .is_break(),
            })
        }
        go(self, &mut PinnedNodeSet::new())
    }

    /// Open `Type::Scheme` variables in `self` and `held` into shared scratch
    /// `TVar`s for LSP/REPL display (`read_off` + `HeldQuantifiers`).
    pub fn open_schemes_for_display(&self, held: &[Type]) -> (Type, SmallVec<[TVar; 2]>) {
        let mut opened: LPooled<AHashMap<usize, TVar>> = LPooled::take();
        let typ = if self.has_scheme() {
            open_schemes_raw(self, Level::GENERIC, true, &mut opened)
        } else {
            self.clone()
        };
        let mut out_held: SmallVec<[TVar; 2]> = SmallVec::with_capacity(held.len());
        for h in held {
            match h {
                Type::TVar(tv) => out_held.push(tv.clone()),
                Type::Scheme(sr) => {
                    if let Some(tv) = opened.get(&sr.slot_addr()) {
                        out_held.push(if tv.name == sr.name {
                            tv.clone()
                        } else {
                            tv.renamed(sr.name.clone())
                        });
                    } else {
                        let opened_t =
                            open_schemes_raw(h, Level::GENERIC, true, &mut opened);
                        if let Type::TVar(ref tv) = opened_t {
                            out_held.push(tv.clone());
                        }
                    }
                }
                _ => (),
            }
        }
        (typ, out_held)
    }

    /// Open `Type::Scheme` variables in `self` into fresh `TVar`s at `level`
    /// and reset any remaining `TVar`s, for `bounds::fits` skolemization.
    pub(crate) fn open_schemes_for_fits(&self, level: Level) -> Type {
        if !self.has_scheme() {
            return self.reset_tvars();
        }
        let mut opened: LPooled<AHashMap<usize, TVar>> = LPooled::take();
        let with_cells = open_schemes_raw(self, level, false, &mut opened);
        let mut known: LPooled<AHashMap<usize, TVar>> = LPooled::take();
        for tv in opened.values() {
            known.insert(tv.cell_addr(), tv.clone());
        }
        with_cells
            .reset_tvars_int(&mut known, super::tvar::Fresh::Copy)
            .unwrap_or(with_cells)
    }

    /// Apply a `SealedScheme`'s `(map, graphs)` to `self`, memoized across calls.
    pub fn seal_with_memo(
        &self,
        map: &AHashMap<usize, Type>,
        graphs: &mut SchemeRemapMap,
        memo: &mut RewriteMemo,
    ) -> Option<Type> {
        rewrite_type_with_graphs(self, map, graphs, memo)
    }

    /// If `self` (following bound `TVar`s) resolves directly to a `Type::Settled`,
    /// return its handle.
    pub fn settled_ref(&self) -> Option<Arc<Settled>> {
        match self {
            Type::Settled(s) => Some(s.clone()),
            Type::TVar(tv) => {
                tv.binding().and_then(|b| ensure_sufficient(|| b.settled_ref()))
            }
            _ => None,
        }
    }

    /// Whether `self` (following bound `TVar`s) is a cell settled to `Bottom`
    /// when an earlier input ended.
    #[inline]
    pub fn is_settled_bottom(&self) -> bool {
        self.settled_ref().is_some_and(|s| s.is_settled_bottom())
    }

    /// Whether `self` (following bound `TVar`s) reaches a `Type::Settled` with
    /// `id`.
    pub fn reaches_settled(&self, id: SettledId) -> bool {
        if self.is_tvar_free() {
            return false;
        }
        fn go(t: &Type, id: SettledId, seen: &mut PinnedNodeSet) -> bool {
            if t.is_tvar_free() {
                return false;
            }
            ensure_sufficient(|| match t {
                Type::Settled(s) => {
                    if s.id == id {
                        return true;
                    }
                    if !seen.visit_node(t) {
                        return false;
                    }
                    go(&s.typ, id, seen)
                }
                Type::TVar(tv) => {
                    if !seen.insert_id(tv.cell_addr()) {
                        return false;
                    }
                    if let Some(b) = tv.binding()
                        && go(&b, id, seen)
                    {
                        return true;
                    }
                    for c in tv.cell_above().iter() {
                        if go(c, id, seen) {
                            return true;
                        }
                    }
                    for l in tv.cell_lower().iter() {
                        if go(l, id, seen) {
                            return true;
                        }
                    }
                    false
                }
                Type::Scheme(sr) => {
                    if !seen.insert_id(sr.slot_addr()) {
                        return false;
                    }
                    for c in sr.bounds().iter() {
                        if go(c, id, seen) {
                            return true;
                        }
                    }
                    for l in sr.lower().iter() {
                        if go(l, id, seen) {
                            return true;
                        }
                    }
                    false
                }
                Type::Rigid(_) | Type::Param(_) | Type::Local(_) => false,
                t if !seen.visit_part(t) => false,
                t => {
                    let mut found = false;
                    let _ = t.try_for_each_child(&mut |c| {
                        if go(c, id, seen) {
                            found = true;
                            ControlFlow::Break(())
                        } else {
                            ControlFlow::Continue(())
                        }
                    });
                    found
                }
            })
        }
        go(self, id, &mut PinnedNodeSet::new())
    }

    /// Collect every unique `Arc<Settled>` reachable from `self` (through
    /// bindings, upper/lower bounds, and children).
    pub fn collect_settled(&self, out: &mut Vec<Arc<Settled>>) {
        if self.is_tvar_free() {
            return;
        }
        fn go(
            t: &Type,
            seen: &mut PinnedNodeSet,
            seen_ids: &mut AHashSet<SettledId>,
            out: &mut Vec<Arc<Settled>>,
        ) {
            if t.is_tvar_free() {
                return;
            }
            ensure_sufficient(|| match t {
                Type::Settled(s) => {
                    if seen_ids.insert(s.id) {
                        out.push(s.clone());
                    }
                    if seen.visit_node(t) {
                        go(&s.typ, seen, seen_ids, out);
                    }
                }
                Type::TVar(tv) => {
                    if !seen.insert_id(tv.cell_addr()) {
                        return;
                    }
                    let (b, above, lower) = tv.peek(|c| {
                        (
                            c.binding.clone(),
                            SmallVec::<[Type; 1]>::from(c.above.all()),
                            c.lower.clone(),
                        )
                    });
                    if let Some(b) = &b {
                        go(b, seen, seen_ids, out);
                    }
                    for c in above.iter() {
                        go(c, seen, seen_ids, out);
                    }
                    for l in lower.iter() {
                        go(l, seen, seen_ids, out);
                    }
                }
                Type::Scheme(sr) => {
                    if !seen.insert_id(sr.slot_addr()) {
                        return;
                    }
                    for c in sr.bounds().iter() {
                        go(c, seen, seen_ids, out);
                    }
                    for l in sr.lower().iter() {
                        go(l, seen, seen_ids, out);
                    }
                }
                Type::Rigid(_) | Type::Param(_) | Type::Local(_) => (),
                t if !seen.visit_part(t) => (),
                t => t.for_each_child(&mut |c| go(c, seen, seen_ids, out)),
            })
        }
        let mut seen_ids: LPooled<AHashSet<SettledId>> = LPooled::take();
        for s in out.iter() {
            seen_ids.insert(s.id);
        }
        go(self, &mut PinnedNodeSet::new(), &mut seen_ids, out);
    }

    /// Replace every `Type::Settled(s)` whose `s.id` is in `opened` with
    /// `Type::TVar(opened[&s.id])`, following bound `TVar`s when needed.
    pub(crate) fn open_settled(
        &self,
        opened: &AHashMap<SettledId, TVar>,
    ) -> Option<Type> {
        if opened.is_empty() || self.is_tvar_free() {
            return None;
        }
        fn go(
            t: &Type,
            opened: &AHashMap<SettledId, TVar>,
            memo: &mut RewriteMemo,
        ) -> Option<Type> {
            if t.is_tvar_free() {
                return None;
            }
            ensure_sufficient(|| match t {
                Type::Settled(s) => {
                    if let Some(tv) = opened.get(&s.id) {
                        return Some(Type::TVar(tv.clone()));
                    }
                    go(&s.typ, opened, memo).map(|nt| {
                        Type::Settled(Settled::with_parts(
                            s.id,
                            s.name.clone(),
                            nt,
                            s.above.clone(),
                            s.demanded,
                            s.at_input_end,
                        ))
                    })
                }
                Type::TVar(tv) => {
                    let b = tv.binding()?;
                    memo.rewrite_cell(tv.cell_addr(), |memo| go(&b, opened, memo))
                }
                Type::Rigid(_) | Type::Scheme(_) | Type::Param(_) | Type::Local(_) => {
                    None
                }
                t => memo
                    .rewrite_node(t, |memo| t.cow_children(&mut |c| go(c, opened, memo))),
            })
        }
        go(self, opened, &mut RewriteMemo::new())
    }
}

impl FnType {
    /// Apply a `SealedScheme`'s `(map, graphs)` to `self`.
    pub fn seal_with_memo(
        &self,
        map: &AHashMap<usize, Type>,
        graphs: &mut SchemeRemapMap,
        memo: &mut RewriteMemo,
    ) -> Option<Self> {
        self.cow_walk(|t| rewrite_type_with_graphs(t, map, graphs, memo))
    }
}
