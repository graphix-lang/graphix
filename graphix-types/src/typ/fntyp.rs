use crate::{
    AddrMap, AddrSet, HasTypeFlags, LambdaId, PRINT_FLAGS, PrintFlag, TypArc, TypSlice,
    TypeFlags,
    env::Env,
    expr::{
        ModPath,
        print::{PrettyBuf, PrettyDisplay},
    },
    image,
    typ::{
        Mutability, NodeKey, PinnedNodeSet, PinnedPairSet, TVar, TVarsSeen, Type, bounds,
        key_text,
        matches::MatchHist,
        normalize::NormCx,
        rigid::QuantVar,
        tvar::{self, Fresh, Level},
    },
};
use ahash::{AHashMap, AHashSet};
use anyhow::{Result, anyhow, bail};
use arcstr::ArcStr;
use bytes::{Buf, BufMut};
use compact_str::format_compact;
use netidx_core::pack::{Pack, PackError, encode_varint};
use netidx_derive::Pack;
use parking_lot::RwLock;
use poolshark::local::LPooled;
use smallvec::SmallVec;
use std::{
    cell::{Cell, RefCell},
    cmp::Ordering,
    collections::{VecDeque, hash_map::Entry},
    fmt::{self, Debug, Write},
    hash::{Hash, Hasher},
    ops::ControlFlow,
    sync::Arc as SArc,
    thread::LocalKey,
};
use triomphe::Arc;

/// Positional or labeled function argument. A positional name is
/// documentation only (not part of type identity); a label is the
/// call-site key. A labeled argument a call may leave out has a
/// `default`: the type of the value a call that leaves it out passes in
/// its place, as if the caller had written it. It is part of the type.
#[derive(Debug, Clone, Pack)]
#[pack(unwrapped)]
pub enum FnArgKind {
    Positional { name: Option<ArcStr> },
    Labeled { name: ArcStr, default: Option<DefaultType> },
}

/// Polarity of a type position inside a [`FnType`].
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub(crate) enum Polarity {
    /// Output direction (rtype, throws, labeled default).
    Covariant,
    /// Input direction (argument parameter, variadic parameter).
    Contravariant,
}

/// The type of what a call that leaves a label out passes.
#[derive(Debug, Clone, Pack, PartialEq, Eq, PartialOrd, Ord, Hash)]
#[pack(unwrapped)]
pub enum DefaultType {
    /// The parameter's own: a written `?#d: T`.
    Param,
    /// A type of its own: a definition's default's, or a written
    /// `?#d: T = D`'s.
    Of(Type),
}

impl DefaultType {
    /// The type a call that leaves the label out passes to `param`.
    pub fn of<'a>(&'a self, param: &'a Type) -> &'a Type {
        match self {
            DefaultType::Param => param,
            DefaultType::Of(t) => t,
        }
    }

    /// The type of its own, where it has one.
    pub fn own(&self) -> Option<&Type> {
        match self {
            DefaultType::Param => None,
            DefaultType::Of(t) => Some(t),
        }
    }

    pub(crate) fn eq_with<R: super::RefCmp>(
        &self,
        other: &Self,
        rc: R,
        memo: &mut super::CmpMemo,
    ) -> bool {
        match (self, other) {
            (DefaultType::Param, DefaultType::Param) => true,
            (DefaultType::Of(a), DefaultType::Of(b)) => a.eq_with_memo(b, rc, memo),
            _ => false,
        }
    }

    pub(crate) fn cmp_with<R: super::RefCmp>(
        &self,
        other: &Self,
        rc: R,
        memo: &mut super::CmpMemo,
    ) -> Ordering {
        match (self, other) {
            (DefaultType::Param, DefaultType::Param) => Ordering::Equal,
            (DefaultType::Param, _) => Ordering::Less,
            (_, DefaultType::Param) => Ordering::Greater,
            (DefaultType::Of(a), DefaultType::Of(b)) => a.cmp_with_memo(b, rc, memo),
        }
    }

    pub(crate) fn hash_with_memo<H: Hasher, R: super::RefCmp>(
        &self,
        state: &mut H,
        rc: R,
        memo: &mut super::HashMemo,
    ) {
        match self {
            DefaultType::Param => 0u8.hash(state),
            DefaultType::Of(t) => {
                1u8.hash(state);
                t.structural_hash(rc, memo).hash(state);
            }
        }
    }
}

impl FnArgKind {
    pub fn name(&self) -> Option<&ArcStr> {
        match self {
            FnArgKind::Positional { name } => name.as_ref(),
            FnArgKind::Labeled { name, .. } => Some(name),
        }
    }

    pub fn label(&self) -> Option<&ArcStr> {
        match self {
            FnArgKind::Labeled { name, .. } => Some(name),
            FnArgKind::Positional { .. } => None,
        }
    }

    pub fn is_labeled(&self) -> bool {
        matches!(self, FnArgKind::Labeled { .. })
    }

    pub fn is_positional(&self) -> bool {
        matches!(self, FnArgKind::Positional { .. })
    }

    pub fn has_default(&self) -> bool {
        self.default().is_some()
    }

    /// What a call that leaves the label out passes.
    pub fn default(&self) -> Option<&DefaultType> {
        match self {
            FnArgKind::Labeled { default, .. } => default.as_ref(),
            FnArgKind::Positional { .. } => None,
        }
    }

    /// Whether `other` is the same parameter: positional, or the same
    /// label, which a call may leave out of both or of neither.
    pub fn same_shape(&self, other: &Self) -> bool {
        match (self, other) {
            (FnArgKind::Positional { .. }, FnArgKind::Positional { .. }) => true,
            (
                FnArgKind::Labeled { name: a, default: da },
                FnArgKind::Labeled { name: b, default: db },
            ) => a == b && da.is_some() == db.is_some(),
            _ => false,
        }
    }

    /// The default's type where it is one of its own ([`DefaultType::Of`]).
    pub fn own_default(&self) -> Option<&Type> {
        self.default().and_then(DefaultType::own)
    }

    pub(crate) fn eq_with<R: super::RefCmp>(
        &self,
        other: &Self,
        rc: R,
        memo: &mut super::CmpMemo,
    ) -> bool {
        match (self, other) {
            (FnArgKind::Positional { .. }, FnArgKind::Positional { .. }) => true,
            (
                FnArgKind::Labeled { name: n0, default: d0 },
                FnArgKind::Labeled { name: n1, default: d1 },
            ) => {
                n0 == n1
                    && match (d0, d1) {
                        (None, None) => true,
                        (Some(a), Some(b)) => a.eq_with(b, rc, memo),
                        _ => false,
                    }
            }
            _ => false,
        }
    }

    pub(crate) fn cmp_with<R: super::RefCmp>(
        &self,
        other: &Self,
        rc: R,
        memo: &mut super::CmpMemo,
    ) -> Ordering {
        match (self, other) {
            (FnArgKind::Positional { .. }, FnArgKind::Positional { .. }) => {
                Ordering::Equal
            }
            (FnArgKind::Positional { .. }, FnArgKind::Labeled { .. }) => Ordering::Less,
            (FnArgKind::Labeled { .. }, FnArgKind::Positional { .. }) => {
                Ordering::Greater
            }
            (
                FnArgKind::Labeled { name: n0, default: d0 },
                FnArgKind::Labeled { name: n1, default: d1 },
            ) => n0.cmp(n1).then_with(|| match (d0, d1) {
                (None, None) => Ordering::Equal,
                (None, Some(_)) => Ordering::Less,
                (Some(_), None) => Ordering::Greater,
                (Some(a), Some(b)) => a.cmp_with(b, rc, memo),
            }),
        }
    }

    pub(crate) fn hash_with_memo<H: Hasher, R: super::RefCmp>(
        &self,
        state: &mut H,
        rc: R,
        memo: &mut super::HashMemo,
    ) {
        match self {
            FnArgKind::Positional { .. } => 0u8.hash(state),
            FnArgKind::Labeled { name, default } => {
                1u8.hash(state);
                name.hash(state);
                match default {
                    None => 0u8.hash(state),
                    Some(d) => {
                        1u8.hash(state);
                        d.hash_with_memo(state, rc, memo);
                    }
                }
            }
        }
    }
}

impl PartialEq for FnArgKind {
    fn eq(&self, other: &Self) -> bool {
        self.eq_with(other, super::LexicalRef, &mut super::CmpMemo::new())
    }
}

impl Eq for FnArgKind {}

impl PartialOrd for FnArgKind {
    fn partial_cmp(&self, other: &Self) -> Option<Ordering> {
        Some(self.cmp(other))
    }
}

impl Ord for FnArgKind {
    fn cmp(&self, other: &Self) -> Ordering {
        self.cmp_with(other, super::LexicalRef, &mut super::CmpMemo::new())
    }
}

impl Hash for FnArgKind {
    fn hash<H: Hasher>(&self, state: &mut H) {
        self.hash_with_memo(state, super::LexicalRef, &mut super::HashMemo::new())
    }
}

#[derive(Debug, Clone, Pack, PartialEq, Eq, PartialOrd, Ord, Hash)]
#[pack(unwrapped)]
pub struct FnArgType {
    pub kind: FnArgKind,
    pub typ: Type,
}

impl HasTypeFlags for FnArgType {
    #[inline]
    fn type_flags(&self) -> TypeFlags {
        let mut f = self.typ.type_flags();
        if let Some(DefaultType::Of(d)) = self.kind.default() {
            f |= d.type_flags();
        }
        f
    }
}

impl FnArgType {
    pub fn name(&self) -> Option<&ArcStr> {
        self.kind.name()
    }

    pub fn label(&self) -> Option<&ArcStr> {
        self.kind.label()
    }

    pub fn is_labeled(&self) -> bool {
        self.kind.is_labeled()
    }

    pub fn is_positional(&self) -> bool {
        self.kind.is_positional()
    }

    pub fn has_default(&self) -> bool {
        self.kind.has_default()
    }

    pub(crate) fn eq_with<R: super::RefCmp>(
        &self,
        other: &Self,
        rc: R,
        memo: &mut super::CmpMemo,
    ) -> bool {
        self.kind.eq_with(&other.kind, rc, memo)
            && self.typ.eq_with_memo(&other.typ, rc, memo)
    }

    pub(crate) fn cmp_with<R: super::RefCmp>(
        &self,
        other: &Self,
        rc: R,
        memo: &mut super::CmpMemo,
    ) -> Ordering {
        self.kind
            .cmp_with(&other.kind, rc, memo)
            .then_with(|| self.typ.cmp_with_memo(&other.typ, rc, memo))
    }

    pub(crate) fn hash_with_memo<H: Hasher, R: super::RefCmp>(
        &self,
        state: &mut H,
        rc: R,
        memo: &mut super::HashMemo,
    ) {
        self.kind.hash_with_memo(state, rc, memo);
        self.typ.structural_hash(rc, memo).hash(state);
    }
}

/// The definition a function type is the signature of, where it is one:
/// shared by the type's clones, so a definition naming its signature after
/// building it names it for every holder.
#[derive(Debug, Clone, Default)]
pub struct LambdaIds(SArc<RwLock<Option<LambdaId>>>);

impl LambdaIds {
    pub(crate) fn addr(&self) -> usize {
        SArc::as_ptr(&self.0) as *const () as usize
    }

    pub fn set_id(&self, id: LambdaId) {
        *self.0.write() = Some(id)
    }

    /// The node of a fresh copy of the signature: it names the same
    /// definition, and naming it again reaches only the copy.
    pub(crate) fn instantiate(&self) -> LambdaIds {
        Self(SArc::new(RwLock::new(*self.0.read())))
    }

    #[doc(hidden)]
    pub fn own(&self) -> Option<LambdaId> {
        *self.0.read()
    }
}

/// A function signature. Constraints live only in the tvar cells: a
/// quantifier like `fn<'a: Number>` seeds `'a`'s cell conjunction, and
/// [`FnType::constraint_view`] derives the listing from reachable cells.
#[derive(Debug, Clone)]
pub struct FnType {
    pub args: TypSlice<FnArgType>,
    pub vargs: Option<Type>,
    pub rtype: Type,
    pub throws: Type,
    pub explicit_throws: bool,
    /// The quantifier names the `fn<...>` header declared, in source
    /// order. They decide which variables a call freshens or holds rigid,
    /// and which conjuncts `constraint_view`, and so Eq and Ord, see.
    pub quantifiers: Arc<[ArcStr]>,
    /// Declared bounds `(quantifier_name, bound_type)` carried on syntactic
    /// signatures (parsed AST). Empty on compiled solver signatures where
    /// bounds live in `TVar` cells.
    pub bounds: TypSlice<(ArcStr, Type)>,
    /// Every LambdaId this type might represent.
    pub lambda_ids: LambdaIds,
}

impl HasTypeFlags for FnType {
    #[inline]
    fn type_flags(&self) -> TypeFlags {
        FnType::type_flags(self)
    }
}

/// Signature vars in their deterministic order, by (name, TVarId):
/// recording and settle order land in constraint lists and diagnostics.
pub(super) fn sorted_tvars(
    tvs: impl IntoIterator<Item = (ArcStr, TVar)>,
) -> LPooled<Vec<(ArcStr, TVar)>> {
    let mut v: LPooled<Vec<(ArcStr, TVar)>> = tvs.into_iter().collect();
    v.sort_by(|a, b| a.0.cmp(&b.0).then_with(|| a.1.cell_id().cmp(&b.1.cell_id())));
    v
}

thread_local! {
    static VIEWING: RefCell<AddrSet> = RefCell::new(AddrSet::default());
    static CONSTRAINING: RefCell<AddrSet> = RefCell::new(AddrSet::default());
    /// The cells whose conjuncts a walk is visiting: a normalized copy of a
    /// signature is a new FnType but holds the same cells.
    static CONJUNCTS: RefCell<AddrSet> = RefCell::new(AddrSet::default());
    /// The cells whose bounds `collect_held` is reading, apart from
    /// [`CONJUNCTS`], which the memo heeds. It cuts no walk the parse
    /// built: a walk reaches a cell again through its bounds only where a
    /// bound reaches its own cell, which is refused.
    static HOLDING: RefCell<AddrSet> = RefCell::new(AddrSet::default());
    /// How deep `for_each_part` calls nest on this thread.
    static PARTS_DEPTH: Cell<usize> = const { Cell::new(0) };
    /// For the outermost `for_each_part` call, or a signature's whole
    /// parse: each nested signature's position cells, keyed by the
    /// signature it pins, so a walk collects each signature's once rather
    /// than once per signature above it. A cell's handle follows its
    /// aliases, so an entry stands while the parse aliases.
    static POSITIONS: RefCell<AddrMap<(TypArc<FnType>, Vec<(ArcStr, QuantVar)>)>> =
        RefCell::new(AddrMap::default());
    /// For the outermost `for_each_part` call: what each nested quantified
    /// signature holds from outside itself, as `collect_held` finds it,
    /// while this thread writes no cell.
    static FREE: RefCell<FreeCells> = RefCell::new(FreeCells::default());
    /// The signatures and cells the walks in progress entered
    /// [`CONSTRAINING`] and [`CONJUNCTS`] for, since the outermost
    /// [`free_cells`] read in progress began; empty where none is.
    static TOUCHED: RefCell<Vec<usize>> = const { RefCell::new(Vec::new()) };
    /// How many [`free_cells`] reads are in progress on this thread.
    static TOUCHING: Cell<usize> = const { Cell::new(0) };
    /// How many times a walk's guard has refused a signature or a cell.
    static CUTS: Cell<u64> = const { Cell::new(0) };
}

#[derive(Default)]
struct FreeCells {
    /// [`tvar::cell_writes`] when the entries were read from the cells.
    writes: u64,
    of: AddrMap<FreeEntry>,
}

/// What `collect_held` found of a signature: the signature, the cells, and
/// the guard keys the walk entered, sorted, which it found them under.
type FreeEntry = (TypArc<FnType>, Vec<(ArcStr, QuantVar)>, Vec<usize>);

impl FreeCells {
    /// The entries that still stand: none after a cell write.
    fn current(&mut self) -> &mut AddrMap<FreeEntry> {
        let writes = tvar::cell_writes();
        if self.writes != writes {
            self.writes = writes;
            self.of.clear();
        }
        &mut self.of
    }
}

#[cfg(test)]
thread_local! {
    pub(super) static TVAR_WALK_STEPS: Cell<usize> = const { Cell::new(0) };
}

/// One `for_each_part` call's depth; the outermost forgets the positions
/// memo on its way out, unwind too.
struct PartsDepth;

impl PartsDepth {
    fn enter() -> Self {
        PARTS_DEPTH.with(|d| d.set(d.get() + 1));
        PartsDepth
    }
}

impl Drop for PartsDepth {
    fn drop(&mut self) {
        let outermost = PARTS_DEPTH.with(|d| {
            d.set(d.get() - 1);
            d.get() == 0
        });
        if outermost {
            POSITIONS.with_borrow_mut(|m| {
                if !m.is_empty() {
                    m.clear()
                }
            });
            FREE.with_borrow_mut(|m| {
                if !m.of.is_empty() {
                    m.of.clear()
                }
            });
        }
    }
}

/// The cells `ft` holds into `known`: those its positions name, and,
/// until nothing new arrives, those the bounds of its own quantifiers
/// among them name, so a quantifier held only through a bound of a bound,
/// or through a signature nested in it, is held with every cell its bounds
/// name. A cell declared outside `ft` has its bounds read in its
/// declarer's scope, never in `ft`'s ([`FnType::in_name_scope`]). Each
/// own cell's bounds are read once, under no guard the memo heeds, so the
/// free cells of a signature nested in them are read from the memo
/// ([`free_cells`]); a cell reached again while its bounds are read is cut
/// ([`HOLDING`]).
fn collect_held(ft: &FnType, known: &mut AHashMap<ArcStr, QuantVar>) {
    let _depth = PartsDepth::enter();
    let mut quant_set: LPooled<AHashSet<ArcStr>> = LPooled::take();
    if ft.quantifiers.len() > 8 {
        for q in ft.quantifiers.iter() {
            quant_set.insert(q.clone());
        }
    }
    let is_quant = |name: &ArcStr| {
        if quant_set.is_empty() {
            ft.quantifiers.contains(name)
        } else {
            quant_set.contains(name)
        }
    };
    ft.in_name_scope(&mut TVarsSeen::take(), |seen| {
        ft.for_each_type(&mut |t| t.collect_quant_vars_seen(known, seen));
        let mut todo: LPooled<Vec<QuantVar>> = LPooled::take();
        todo.extend(ft.quantifiers.iter().filter_map(|q| known.get(q).cloned()));
        let mut found: LPooled<AHashMap<ArcStr, QuantVar>> = LPooled::take();
        while let Some(qv) = todo.pop() {
            let Some(_holding) = Walking::enter_key(&HOLDING, qv.addr()) else {
                continue;
            };
            for tc in qv.above() {
                match tc.normalize_int(&mut seen.norm) {
                    Some(n) => n.collect_quant_vars_seen(&mut found, seen),
                    None => tc.collect_quant_vars_seen(&mut found, seen),
                }
            }
            for (name, qv) in found.drain() {
                if let Entry::Vacant(e) = known.entry(name) {
                    if is_quant(e.key()) {
                        todo.push(qv.clone())
                    }
                    e.insert(qv);
                }
            }
        }
    })
}

/// The variables the quantified signature `ft` holds from outside itself
/// ([`collect_held`]), its own quantifiers' left out, into `known`:
/// memoized while a `for_each_part` walk is in progress. A walk no guard
/// cut is the same under every set of guards that holds none of the
/// signatures and cells it entered them for, and one that found nothing
/// finds nothing under any.
pub(super) fn free_quant_vars(
    ft: &TypArc<FnType>,
    known: &mut AHashMap<ArcStr, QuantVar>,
) {
    let key = TypArc::as_ptr(ft) as usize;
    let hit = FREE.with_borrow_mut(|m| match m.current().get(&key) {
        Some((_, vars, entered)) if vars.is_empty() || !Walking::holds_any(entered) => {
            for (name, qv) in vars {
                known.entry(name.clone()).or_insert_with(|| qv.clone());
            }
            if TOUCHING.with(|t| t.get()) > 0 {
                TOUCHED.with_borrow_mut(|t| t.extend_from_slice(entered));
            }
            true
        }
        Some(_) | None => false,
    });
    if hit {
        return;
    }
    let cuts = CUTS.with(|c| c.get());
    let mut inner: LPooled<AHashMap<ArcStr, QuantVar>> = LPooled::take();
    let touching = Touching::begin();
    collect_held(ft, &mut inner);
    for q in ft.quantifiers.iter() {
        inner.remove(q);
    }
    if PARTS_DEPTH.with(|d| d.get()) > 0 && CUTS.with(|c| c.get()) == cuts {
        let vars = inner.iter().map(|(n, qv)| (n.clone(), qv.clone())).collect();
        let entered = touching.keys();
        FREE.with_borrow_mut(|m| m.current().insert(key, (ft.clone(), vars, entered)));
    }
    for (name, qv) in inner.drain() {
        known.entry(name).or_insert(qv);
    }
}

pub(super) fn free_cells(ft: &TypArc<FnType>, known: &mut AHashMap<ArcStr, TVar>) {
    let mut vars: LPooled<AHashMap<ArcStr, QuantVar>> = LPooled::take();
    free_quant_vars(ft, &mut vars);
    for (name, qv) in vars.drain() {
        if let QuantVar::Cell(tv) = qv {
            known.entry(name).or_insert(tv);
        }
    }
}

/// The variables `ft`'s positions name, its own quantifiers' included, into
/// `out`: memoized while a `for_each_part` walk is in progress.
pub(super) fn position_quant_vars(
    ft: &TypArc<FnType>,
    out: &mut AHashMap<ArcStr, QuantVar>,
) {
    let key = TypArc::as_ptr(ft) as usize;
    let hit = POSITIONS.with_borrow(|m| {
        m.get(&key).map(|(_, vars)| {
            for (name, qv) in vars {
                out.entry(name.clone()).or_insert_with(|| qv.clone());
            }
        })
    });
    if hit.is_some() {
        return;
    }
    let mut inner: LPooled<AHashMap<ArcStr, QuantVar>> = LPooled::take();
    let mut seen = PinnedNodeSet::new();
    ft.for_each_type(&mut |t| t.collect_position_quant_vars(&mut inner, &mut seen));
    if PARTS_DEPTH.with(|d| d.get()) > 0 {
        let vars = inner.iter().map(|(n, qv)| (n.clone(), qv.clone())).collect();
        POSITIONS.with_borrow_mut(|m| m.insert(key, (ft.clone(), vars)));
    }
    for (name, qv) in inner.drain() {
        out.entry(name).or_insert(qv);
    }
}

/// One walk's reentrancy guard on a signature: a conjunct can reach the
/// signature it constrains. The key is released on drop, unwind too.
struct Walking {
    set: &'static LocalKey<RefCell<AddrSet>>,
    key: usize,
}

impl Walking {
    fn enter(set: &'static LocalKey<RefCell<AddrSet>>, ft: &FnType) -> Option<Self> {
        Self::enter_key(set, ft as *const FnType as usize)
    }

    fn enter_key(set: &'static LocalKey<RefCell<AddrSet>>, key: usize) -> Option<Self> {
        let entered = set.with_borrow_mut(|s| s.insert(key));
        if !entered {
            CUTS.with(|c| c.set(c.get() + 1));
        }
        entered.then(|| Walking { set, key })
    }

    /// [`Self::enter_key`] on [`CONSTRAINING`] or [`CONJUNCTS`], the keys
    /// entered noted for the [`free_cells`] reads in progress, whether the
    /// guard admits the walk or not.
    fn enter_guard(set: &'static LocalKey<RefCell<AddrSet>>, key: usize) -> Option<Self> {
        if TOUCHING.with(|t| t.get()) > 0 {
            TOUCHED.with_borrow_mut(|t| t.push(key));
        }
        Self::enter_key(set, key)
    }

    /// Whether a guard of `CONSTRAINING` or `CONJUNCTS` holds one of `keys`.
    fn holds_any(keys: &[usize]) -> bool {
        let held = |set: &'static LocalKey<RefCell<AddrSet>>| {
            set.with_borrow(|s| !s.is_empty() && keys.iter().any(|k| s.contains(k)))
        };
        held(&CONSTRAINING) || held(&CONJUNCTS)
    }
}

/// One [`free_cells`] read in progress: the keys the guards were entered
/// for since it began are its walk's, and it forgets them when the
/// outermost read ends, unwind too.
struct Touching {
    start: usize,
}

impl Touching {
    fn begin() -> Self {
        TOUCHING.with(|t| t.set(t.get() + 1));
        Touching { start: TOUCHED.with_borrow(|t| t.len()) }
    }

    /// The keys entered since `begin`, sorted, and into the read around it.
    fn keys(&self) -> Vec<usize> {
        TOUCHED.with_borrow(|t| {
            let mut keys = t[self.start..].to_vec();
            keys.sort_unstable();
            keys.dedup();
            keys
        })
    }
}

impl Drop for Touching {
    fn drop(&mut self) {
        let outermost = TOUCHING.with(|t| {
            t.set(t.get() - 1);
            t.get() == 0
        });
        if outermost {
            TOUCHED.with_borrow_mut(|t| t.clear());
        }
    }
}

impl Drop for Walking {
    fn drop(&mut self) {
        self.set.with_borrow_mut(|s| s.remove(&self.key));
    }
}

/// The refusal of a bound of `'q` that reaches `'q`, as `path` says it does.
fn recursive_bound(q: &ArcStr, path: &str) -> anyhow::Error {
    anyhow!(
        "{path}: a bound may not reach its own variable; a recursive bound is a \
         recursive type (`type T = [i64, Array<T>]`, `'{q}: T`)"
    )
}

/// Refuse a bound that reaches its own variable: directly (`'a: 'a`), under
/// a constructor (`'a: Array<'a>`) or through another declared variable's
/// bound (`'a: 'b, 'b: 'a`). A recursive bound is a recursive type.
pub fn check_param_bounds_acyclic(constraints: &[(ArcStr, Type)]) -> Result<()> {
    // each declared variable's node, numbered in the order first declared
    let mut node: LPooled<AHashMap<&ArcStr, usize>> = LPooled::take();
    let mut names: LPooled<Vec<&ArcStr>> = LPooled::take();
    for (name, _) in constraints.iter() {
        node.entry(name).or_insert_with(|| {
            names.push(name);
            names.len() - 1
        });
    }
    // (variable, a declared variable one of its bounds names): each bound's
    // names sorted, the bounds in the order written, grouped by variable
    let mut edges: LPooled<Vec<(usize, usize)>> = LPooled::take();
    let mut named: LPooled<AHashSet<ArcStr>> = LPooled::take();
    let mut to: LPooled<Vec<ArcStr>> = LPooled::take();
    for (name, tc) in constraints.iter() {
        tc.collect_param_names(&mut named);
        to.extend(named.drain().filter(|n| node.contains_key(n)));
        to.sort_unstable();
        let from = node[name];
        edges.extend(to.drain(..).map(|n| (from, node[&n])));
    }
    edges.sort_by_key(|(from, _)| *from);
    let mut start: LPooled<Vec<usize>> = LPooled::take();
    start.extend((0..=names.len()).map(|v| edges.partition_point(|(f, _)| *f < v)));
    let named_by = |v: usize| edges[start[v]..start[v + 1]].iter().map(|(_, to)| *to);
    let cyclic = on_cycles(&start, &edges);
    let Some(q) = constraints.iter().map(|(name, _)| node[name]).find(|q| cyclic[*q])
    else {
        return Ok(());
    };
    let mut seen: LPooled<Vec<bool>> = LPooled::take();
    seen.resize(names.len(), false);
    // (variable reached, the variable q's own bound named on the way),
    // breadth first: the first path back is the shortest
    let mut todo: LPooled<VecDeque<(usize, usize)>> = LPooled::take();
    todo.extend(named_by(q).map(|n| (n, n)));
    while let Some((n, via)) = todo.pop_front() {
        if n == q {
            let (q, via) = (names[q], names[via]);
            let path = match via == q {
                true => format_compact!("'{q}'s bound names '{q}"),
                false => format_compact!("'{q}'s bound reaches '{q} through '{via}"),
            };
            return Err(recursive_bound(q, &path));
        }
        if !std::mem::replace(&mut seen[n], true) {
            todo.extend(named_by(n).map(|m| (m, via)));
        }
    }
    unreachable!("'{} lies on a cycle of bounds", names[q])
}

/// Which nodes lie on a cycle of `edges`, (source, target) pairs grouped
/// by source, the edges out of node `v` at `start[v]..start[v + 1]`: the
/// members of a strongly connected component of two or more, and a node
/// with an edge to itself (Tarjan's algorithm, iterative).
fn on_cycles(start: &[usize], edges: &[(usize, usize)]) -> LPooled<Vec<bool>> {
    const UNSEEN: usize = usize::MAX;
    let n = start.len() - 1;
    let mut cyclic: LPooled<Vec<bool>> = LPooled::take();
    cyclic.resize(n, false);
    // (visit number, lowest visit number reachable) per node
    let mut num: LPooled<Vec<(usize, usize)>> = LPooled::take();
    num.resize(n, (UNSEEN, UNSEEN));
    let mut on_stack: LPooled<Vec<bool>> = LPooled::take();
    on_stack.resize(n, false);
    let mut stack: LPooled<Vec<usize>> = LPooled::take();
    // (node, its next edge to follow)
    let mut calls: LPooled<Vec<(usize, usize)>> = LPooled::take();
    let mut count = 0;
    for root in 0..n {
        if num[root].0 != UNSEEN {
            continue;
        }
        let mut enter = Some(root);
        loop {
            if let Some(v) = enter.take() {
                num[v] = (count, count);
                count += 1;
                on_stack[v] = true;
                stack.push(v);
                calls.push((v, start[v]));
            }
            let Some((v, e)) = calls.last_mut() else { break };
            let v = *v;
            if *e < start[v + 1] {
                let w = edges[*e].1;
                *e += 1;
                cyclic[v] |= w == v;
                if num[w].0 == UNSEEN {
                    enter = Some(w)
                } else if on_stack[w] {
                    num[v].1 = num[v].1.min(num[w].0)
                }
                continue;
            }
            calls.pop();
            if let Some((u, _)) = calls.last() {
                num[*u].1 = num[*u].1.min(num[v].1)
            }
            if num[v].0 == num[v].1 {
                let at = stack.iter().rposition(|w| *w == v).unwrap();
                let component = &stack[at..];
                for w in component {
                    on_stack[*w] = false;
                    cyclic[*w] |= component.len() > 1;
                }
                stack.truncate(at);
            }
        }
    }
    cyclic
}

/// Seed each conjunct on its quantifier's cell in `known`, whose variables
/// the conjuncts' are already. A conjunct that reaches the cell it would
/// bound is refused: no cell holds itself through its bounds.
pub fn seed_conjuncts<'a>(
    known: &AHashMap<ArcStr, TVar>,
    constraints: impl IntoIterator<Item = (&'a TVar, Type)>,
) -> Result<()> {
    for (tv, tc) in constraints {
        let q = &known[&tv.name];
        let tc = tc.normalize();
        if tvar::would_cycle_tv(q, &tc) {
            let path = format_compact!("'{0}'s bound reaches '{0}", q.name);
            return Err(recursive_bound(&q.name, &path));
        }
        q.add_cell_constraint(tc);
    }
    Ok(())
}

/// `known` and, until nothing new arrives, the cells the bounds of its
/// cells `ft`'s walk passes name ([`FnType::in_name_scope`]).
fn close_through_bounds(
    ft: &FnType,
    known: &mut AHashMap<ArcStr, TVar>,
    seen: &mut TVarsSeen,
) {
    ft.in_name_scope(seen, |seen| {
        let mut todo: LPooled<Vec<TVar>> = LPooled::take();
        todo.extend(known.values().cloned());
        let mut found: LPooled<AHashMap<ArcStr, TVar>> = LPooled::take();
        while let Some(tv) = todo.pop() {
            if !seen.passes(&tv.name) {
                continue;
            }
            for tc in tv.cell_above() {
                tc.collect_tvars_seen(&mut found, seen);
            }
            for (name, tv) in found.drain() {
                if !known.contains_key(&name) {
                    known.insert(name, tv.clone());
                    todo.push(tv);
                }
            }
        }
    })
}

/// The variables `t` names, in order, a signature's conjuncts included.
fn var_names(t: &Type) -> LPooled<Vec<ArcStr>> {
    fn walk(t: &Type, out: &mut Vec<ArcStr>) {
        crate::stack::ensure_sufficient(|| match t {
            Type::Param(name) => out.push(name.clone()),
            Type::TVar(tv) => out.push(tv.name.clone()),
            Type::Scheme(sr) => out.push(sr.name.clone()),
            Type::Rigid(r) => out.push(r.name().clone()),
            Type::Fn(ft) => ft.for_each_part(&mut |t, _| walk(t, out)),
            t => t.for_each_child(&mut |c| walk(c, out)),
        })
    }
    let mut out: LPooled<Vec<ArcStr>> = LPooled::take();
    walk(t, &mut out);
    out
}

impl FnType {
    /// `self` declaring syntactic `constraints` over [`Type::Param`]: its
    /// quantifiers are their names in source order, and its normalized, sorted
    /// conjuncts live directly on [`Self::bounds`] with no mutable cells.
    pub fn declaring_params(
        mut self,
        constraints: &[(ArcStr, Type)],
    ) -> Result<TypArc<Self>> {
        check_param_bounds_acyclic(constraints)?;
        let mut names: LPooled<Vec<ArcStr>> = LPooled::take();
        let mut seen_names: LPooled<AHashSet<ArcStr>> = LPooled::take();
        let mut cx = NormCx::take();
        let mut bounds: LPooled<Vec<(ArcStr, Type)>> = LPooled::take();
        for (name, tc) in constraints.iter() {
            if seen_names.insert(name.clone()) {
                names.push(name.clone());
            }
            let n = tc.normalize_int(&mut cx).unwrap_or_else(|| tc.clone());
            bounds.push((name.clone(), n));
        }
        bounds.sort_by(|(a, x), (b, y)| {
            a.cmp(b)
                .then_with(|| x.cmp(y))
                .then_with(|| var_names(x).as_slice().cmp(var_names(y).as_slice()))
        });
        bounds.dedup_by(|(a, x), (b, y)| {
            a == b && x == y && var_names(x).as_slice() == var_names(y).as_slice()
        });
        self.quantifiers = Arc::from_iter(names.drain(..));
        self.bounds = TypSlice::from_iter(bounds.drain(..));
        Ok(TypArc::new(self))
    }

    /// Declared `(name, bound)` pairs: reads [`Self::bounds`] on syntactic
    /// signatures and [`Self::constraint_view`] on compiled ones.
    pub fn param_bounds(&self) -> LPooled<Vec<(ArcStr, Type)>> {
        if !self.bounds.is_empty() {
            self.bounds.iter().cloned().collect()
        } else {
            self.constraint_view_vars()
                .drain(..)
                .map(|(qv, t)| (qv.name().clone(), t))
                .collect()
        }
    }

    /// `self` declaring `constraints`: its quantifiers are their names
    /// in source order (a `+`-bound variable is one quantifier), whose
    /// cells hold the conjuncts; refused where a conjunct reaches its own
    /// cell ([`seed_conjuncts`]).
    pub fn declaring(mut self, constraints: &[(TVar, Type)]) -> Result<TypArc<Self>> {
        let mut known: LPooled<AHashMap<ArcStr, TVar>> = LPooled::take();
        let mut names: LPooled<Vec<ArcStr>> = LPooled::take();
        for (tv, _) in constraints.iter() {
            if !known.contains_key(&tv.name) {
                names.push(tv.name.clone());
                known.insert(tv.name.clone(), tv.clone());
            }
        }
        self.quantifiers = Arc::from_iter(names.drain(..));
        let ft = TypArc::new(self);
        seed_conjuncts(&known, constraints.iter().map(|(tv, tc)| (tv, tc.clone())))?;
        Ok(ft)
    }

    /// [`Self::collect_tvars`] and then, until nothing new arrives, the
    /// cells the bounds of the cells found name: a quantifier only the
    /// bound of a bound names is reached too.
    pub fn collect_tvars_through_bounds(&self, known: &mut AHashMap<ArcStr, TVar>) {
        let mut seen = TVarsSeen::take();
        self.collect_tvars_seen(known, &mut seen);
        close_through_bounds(self, known, &mut seen)
    }

    /// The variables the signature writes, in their one order: those its
    /// positions name and, through them, those the bounds of its own
    /// quantifiers name. A position left to inference writes none,
    /// whatever the bounds its check gave it name.
    pub fn written_tvars(&self) -> LPooled<Vec<(ArcStr, TVar)>> {
        let mut known: LPooled<AHashMap<ArcStr, TVar>> = LPooled::take();
        let mut seen = TVarsSeen::take();
        self.in_name_scope(&mut seen, |seen| {
            self.for_each_type(&mut |t| t.collect_tvars_seen(&mut known, seen))
        });
        if !self.quantifiers.is_empty() {
            close_through_bounds(self, &mut known, &mut seen);
        }
        sorted_tvars(known.drain().filter(|(name, _)| !name.starts_with('_')))
    }

    /// Like [`Self::written_tvars`], returning `(name, Type)` for every written
    /// `Type::TVar` or `Type::Rigid` in the signature (and through bounds).
    pub fn written_vars(&self) -> LPooled<Vec<(ArcStr, Type)>> {
        let mut known: LPooled<AHashMap<ArcStr, Type>> = LPooled::take();
        let mut seen_nodes = PinnedNodeSet::new();
        let mut hidden: LPooled<AHashMap<ArcStr, u32>> = LPooled::take();
        fn go(
            t: &Type,
            hidden: &mut AHashMap<ArcStr, u32>,
            known: &mut AHashMap<ArcStr, Type>,
            seen_nodes: &mut PinnedNodeSet,
            added: &mut Vec<(ArcStr, Type)>,
        ) {
            if t.is_tvar_free() {
                return;
            }
            crate::stack::ensure_sufficient(|| match t {
                Type::Rigid(r) => {
                    if hidden.is_empty() || !hidden.contains_key(r.name()) {
                        let name = r.name();
                        if !known.contains_key(name) {
                            let ty = Type::Rigid(r.clone());
                            known.insert(name.clone(), ty.clone());
                            added.push((name.clone(), ty));
                        }
                    }
                }
                Type::Scheme(sr) => {
                    if hidden.is_empty() || !hidden.contains_key(&sr.name) {
                        if !known.contains_key(&sr.name) {
                            let ty = Type::Scheme(sr.clone());
                            known.insert(sr.name.clone(), ty.clone());
                            added.push((sr.name.clone(), ty));
                        }
                    }
                }
                Type::TVar(tv) => {
                    if hidden.is_empty() || !hidden.contains_key(&tv.name) {
                        if !known.contains_key(&tv.name) {
                            let ty = Type::TVar(tv.clone());
                            known.insert(tv.name.clone(), ty.clone());
                            added.push((tv.name.clone(), ty));
                        }
                    }
                }
                t if hidden.is_empty() && !seen_nodes.visit_part(t) => (),
                Type::Fn(ft) => {
                    for q in ft.quantifiers.iter() {
                        *hidden.entry(q.clone()).or_insert(0) += 1;
                    }
                    ft.for_each_type(&mut |c| go(c, hidden, known, seen_nodes, added));
                    for q in ft.quantifiers.iter() {
                        if let Some(cnt) = hidden.get_mut(q) {
                            *cnt -= 1;
                            if *cnt == 0 {
                                hidden.remove(q);
                            }
                        }
                    }
                }
                t => t.for_each_child(&mut |c| go(c, hidden, known, seen_nodes, added)),
            })
        }
        let mut added: LPooled<Vec<(ArcStr, Type)>> = LPooled::take();
        self.for_each_type(&mut |t| {
            go(t, &mut hidden, &mut known, &mut seen_nodes, &mut added)
        });
        added.clear();
        if !self.quantifiers.is_empty() {
            let mut quant_set: LPooled<AHashSet<ArcStr>> = LPooled::take();
            let mut work: LPooled<Vec<Type>> = LPooled::take();
            for q in self.quantifiers.iter() {
                quant_set.insert(q.clone());
                if let Some(v) = known.get(q) {
                    work.push(v.clone());
                }
            }
            let mut done: LPooled<AHashSet<usize>> = LPooled::take();
            let mut seen_rigids: LPooled<AHashSet<usize>> = LPooled::take();
            while let Some(v) = work.pop() {
                match &v {
                    Type::TVar(tv) => {
                        if done.insert(tv.cell_addr()) {
                            for b in tv.cell_above().iter() {
                                go(
                                    b,
                                    &mut hidden,
                                    &mut known,
                                    &mut seen_nodes,
                                    &mut added,
                                );
                                for (n, t) in added.drain(..) {
                                    if quant_set.contains(&n) {
                                        work.push(t);
                                    }
                                }
                            }
                        }
                    }
                    Type::Rigid(r) => {
                        if seen_rigids.insert(r.slot_addr()) {
                            for b in r.bounds().iter() {
                                go(
                                    b,
                                    &mut hidden,
                                    &mut known,
                                    &mut seen_nodes,
                                    &mut added,
                                );
                                for (n, t) in added.drain(..) {
                                    if quant_set.contains(&n) {
                                        work.push(t);
                                    }
                                }
                            }
                        }
                    }
                    Type::Scheme(sr) => {
                        if done.insert(sr.slot_addr()) {
                            for b in sr.bounds().iter() {
                                go(
                                    b,
                                    &mut hidden,
                                    &mut known,
                                    &mut seen_nodes,
                                    &mut added,
                                );
                                for (n, t) in added.drain(..) {
                                    if quant_set.contains(&n) {
                                        work.push(t);
                                    }
                                }
                            }
                        }
                    }
                    _ => (),
                }
            }
        }
        let mut out: LPooled<Vec<(ArcStr, Type)>> =
            known.drain().filter(|(n, _)| !n.starts_with('_')).collect();
        out.sort_by(|a, b| a.0.cmp(&b.0));
        out
    }

    /// Whether a trait method's `self` occurs in a bound of a variable the
    /// signature holds, through its bounds.
    pub fn bound_mentions_self(&self) -> bool {
        if self.bounds.iter().any(|(_, t)| t.mentions_self()) {
            return true;
        }
        let mut held: LPooled<AHashMap<ArcStr, QuantVar>> = LPooled::take();
        collect_held(self, &mut held);
        held.values().any(|qv| qv.above().iter().any(Type::mentions_self))
    }

    /// `(var, conjunct)` for every conjunct of every declared quantifier
    /// (`Type::TVar` or `Type::Scheme`), normalized (so equality and display
    /// agree on the canonical form), sorted by name then conjunct: the part of
    /// the constraints that is the signature's identity.
    pub fn constraint_view(&self) -> LPooled<Vec<(Type, Type)>> {
        self.constraint_view_vars().drain(..).map(|(qv, t)| (qv.as_type(), t)).collect()
    }

    fn constraint_view_vars(&self) -> LPooled<Vec<(QuantVar, Type)>> {
        let mut view: LPooled<Vec<(QuantVar, Type)>> = LPooled::take();
        if self.quantifiers.is_empty() {
            return view;
        }
        let Some(_guard) = Walking::enter(&VIEWING, self) else { return view };
        let mut reached: LPooled<AHashMap<ArcStr, QuantVar>> = LPooled::take();
        collect_held(self, &mut reached);
        self.view_of_vars(&mut reached, &mut view);
        view
    }

    /// The part of [`Self::constraint_view`] after the variables are found:
    /// the conjuncts of the quantifiers in `reached`, into `view`.
    fn view_of_vars(
        &self,
        reached: &mut AHashMap<ArcStr, QuantVar>,
        view: &mut Vec<(QuantVar, Type)>,
    ) {
        let mut cx = NormCx::take();
        for q in self.quantifiers.iter() {
            let Some(qv) = reached.remove(q) else { continue };
            for tc in qv.above() {
                let n = tc.normalize_int(&mut cx).unwrap_or_else(|| tc.clone());
                view.push((qv.clone(), n));
            }
        }
        // equality is blind to an open variable's name: `'a: 'b + 'c` holds two
        view.sort_by(|(a, x), (b, y)| {
            a.name()
                .cmp(b.name())
                .then_with(|| x.cmp(y))
                .then_with(|| var_names(x).as_slice().cmp(var_names(y).as_slice()))
        });
        view.dedup_by(|(a, x), (b, y)| {
            a.name() == b.name()
                && x == y
                && var_names(x).as_slice() == var_names(y).as_slice()
        });
    }

    /// [`Self::constraint_view_vars`] for printing.
    fn printed_view(&self) -> LPooled<Vec<(QuantVar, Type)>> {
        self.constraint_view_vars()
    }

    /// The canonical bytes the image keys this type by: the shape with
    /// every variable by identity, and the lambda ids cell by identity.
    pub(crate) fn content_key(&self, out: &mut Vec<u8>) {
        let Self {
            args,
            vargs,
            rtype,
            throws,
            explicit_throws,
            quantifiers,
            bounds,
            lambda_ids,
        } = self;
        encode_varint(quantifiers.len() as u64, out);
        for q in quantifiers.iter() {
            key_text(q, out);
        }
        encode_varint(bounds.len() as u64, out);
        for (q, t) in bounds.iter() {
            key_text(q, out);
            t.content_key(out);
        }
        encode_varint(args.len() as u64, out);
        for a in args.iter() {
            match &a.kind {
                FnArgKind::Positional { name } => {
                    out.put_u8(0);
                    match name {
                        None => out.put_u8(0),
                        Some(n) => {
                            out.put_u8(1);
                            key_text(n, out);
                        }
                    }
                }
                FnArgKind::Labeled { name, default } => {
                    out.put_u8(1);
                    key_text(name, out);
                    match default {
                        None => out.put_u8(0),
                        Some(DefaultType::Param) => out.put_u8(1),
                        Some(DefaultType::Of(d)) => {
                            out.put_u8(2);
                            d.content_key(out)
                        }
                    }
                }
            }
            a.typ.content_key(out);
        }
        match vargs {
            None => out.put_u8(0),
            Some(t) => {
                out.put_u8(1);
                t.content_key(out);
            }
        }
        rtype.content_key(out);
        throws.content_key(out);
        out.put_u8(*explicit_throws as u8);
        out.put_u64_le(lambda_ids.addr() as u64);
    }
}

impl FnType {
    pub(crate) fn eq_with<R: super::RefCmp>(&self, other: &Self, rc: R) -> bool {
        self.eq_with_memo(other, rc, &mut super::CmpMemo::new())
    }

    pub(crate) fn eq_with_memo<R: super::RefCmp>(
        &self,
        other: &Self,
        rc: R,
        memo: &mut super::CmpMemo,
    ) -> bool {
        let _scope = PartsDepth::enter();
        self.args.len() == other.args.len()
            && self
                .args
                .iter()
                .zip(other.args.iter())
                .all(|(a, b)| a.eq_with(b, rc, memo))
            && match (&self.vargs, &other.vargs) {
                (None, None) => true,
                (Some(a), Some(b)) => a.eq_with_memo(b, rc, memo),
                _ => false,
            }
            && self.rtype.eq_with_memo(&other.rtype, rc, memo)
            && self.throws.eq_with_memo(&other.throws, rc, memo)
            && if !self.bounds.is_empty() || !other.bounds.is_empty() {
                self.bounds.len() == other.bounds.len()
                    && self.bounds.iter().zip(other.bounds.iter()).all(
                        |((n0, t0), (n1, t1))| n0 == n1 && t0.eq_with_memo(t1, rc, memo),
                    )
            } else {
                let c0 = self.constraint_view();
                let c1 = other.constraint_view();
                let eq = c0.len() == c1.len()
                    && c0.iter().zip(c1.iter()).all(|((tv0, t0), (tv1, t1))| {
                        tv0.eq_with_memo(tv1, rc, memo) && t0.eq_with_memo(t1, rc, memo)
                    });
                memo.keep_constraints(c0);
                memo.keep_constraints(c1);
                eq
            }
    }

    pub(crate) fn cmp_with<R: super::RefCmp>(&self, other: &Self, rc: R) -> Ordering {
        self.cmp_with_memo(other, rc, &mut super::CmpMemo::new())
    }

    pub(crate) fn cmp_with_memo<R: super::RefCmp>(
        &self,
        other: &Self,
        rc: R,
        memo: &mut super::CmpMemo,
    ) -> Ordering {
        let _scope = PartsDepth::enter();
        for (a, b) in self.args.iter().zip(other.args.iter()) {
            let ord = a.cmp_with(b, rc, memo);
            if ord != Ordering::Equal {
                return ord;
            }
        }
        self.args
            .len()
            .cmp(&other.args.len())
            .then_with(|| match (&self.vargs, &other.vargs) {
                (None, None) => Ordering::Equal,
                (None, Some(_)) => Ordering::Less,
                (Some(_), None) => Ordering::Greater,
                (Some(a), Some(b)) => a.cmp_with_memo(b, rc, memo),
            })
            .then_with(|| self.rtype.cmp_with_memo(&other.rtype, rc, memo))
            .then_with(|| {
                if !self.bounds.is_empty() || !other.bounds.is_empty() {
                    for ((n0, t0), (n1, t1)) in
                        self.bounds.iter().zip(other.bounds.iter())
                    {
                        let ord = n0.cmp(n1).then_with(|| t0.cmp_with_memo(t1, rc, memo));
                        if ord != Ordering::Equal {
                            return ord;
                        }
                    }
                    self.bounds.len().cmp(&other.bounds.len())
                } else {
                    let c0 = self.constraint_view();
                    let c1 = other.constraint_view();
                    let mut ord = Ordering::Equal;
                    for ((tv0, t0), (tv1, t1)) in c0.iter().zip(c1.iter()) {
                        ord = tv0
                            .cmp_with_memo(tv1, rc, memo)
                            .then_with(|| t0.cmp_with_memo(t1, rc, memo));
                        if ord != Ordering::Equal {
                            break;
                        }
                    }
                    if ord == Ordering::Equal {
                        ord = c0.len().cmp(&c1.len());
                    }
                    memo.keep_constraints(c0);
                    memo.keep_constraints(c1);
                    ord
                }
            })
            .then_with(|| self.throws.cmp_with_memo(&other.throws, rc, memo))
    }

    pub(crate) fn structural_hash<R: super::RefCmp>(
        &self,
        rc: R,
        memo: &mut super::HashMemo,
    ) -> u64 {
        let mut h = super::HashMemo::hasher();
        self.args.len().hash(&mut h);
        for a in self.args.iter() {
            a.hash_with_memo(&mut h, rc, memo);
        }
        match &self.vargs {
            None => 0u8.hash(&mut h),
            Some(v) => {
                1u8.hash(&mut h);
                v.structural_hash(rc, memo).hash(&mut h);
            }
        }
        self.rtype.structural_hash(rc, memo).hash(&mut h);
        self.throws.structural_hash(rc, memo).hash(&mut h);
        h.finish()
    }

    pub(crate) fn hash_with<H: Hasher, R: super::RefCmp>(&self, state: &mut H, rc: R) {
        let mut memo = super::HashMemo::new();
        self.structural_hash(rc, &mut memo).hash(state);
    }

    /// Definition-aware equality using filled `TypeRef` cells.
    #[doc(hidden)]
    pub fn eq_with_defs(&self, other: &Self) -> bool {
        self.eq_with(other, super::FilledRef)
    }

    /// Definition-aware equality peeking open cells in `env` without mutating them.
    #[doc(hidden)]
    pub fn eq_with_defs_in(&self, other: &Self, env: &Env) -> bool {
        self.eq_with(other, super::PeekRef(env))
    }

    /// Definition-aware ordering using filled `TypeRef` cells.
    #[doc(hidden)]
    pub fn cmp_with_defs(&self, other: &Self) -> Ordering {
        self.cmp_with(other, super::FilledRef)
    }

    /// Definition-aware hash using filled `TypeRef` cells.
    #[doc(hidden)]
    pub fn hash_with_defs<H: Hasher>(&self, state: &mut H) {
        self.hash_with(state, super::FilledRef)
    }
}

/// Structural: `lambda_ids` is provenance, `explicit_throws` does not
/// survive a print round-trip when throws is Bottom, and the declared
/// constraints compare only once the shape is equal.
impl PartialEq for FnType {
    fn eq(&self, other: &Self) -> bool {
        self.eq_with(other, super::LexicalRef)
    }
}

impl Eq for FnType {}

impl PartialOrd for FnType {
    fn partial_cmp(&self, other: &Self) -> Option<Ordering> {
        Some(self.cmp(other))
    }
}

impl Ord for FnType {
    fn cmp(&self, other: &Self) -> Ordering {
        self.cmp_with(other, super::LexicalRef)
    }
}

/// The shape only: equal signatures have equal shapes.
impl Hash for FnType {
    fn hash<H: Hasher>(&self, state: &mut H) {
        self.hash_with(state, super::LexicalRef)
    }
}

impl Default for FnType {
    fn default() -> Self {
        Self {
            args: TypSlice::from_iter([]),
            vargs: None,
            rtype: Default::default(),
            throws: Default::default(),
            explicit_throws: false,
            quantifiers: Arc::from_iter([]),
            bounds: TypSlice::from_iter([]),
            lambda_ids: LambdaIds::default(),
        }
    }
}

impl FnType {
    /// `None` when already normal.
    pub(super) fn normalize_int(
        &self,
        cx: &mut super::normalize::NormCx,
    ) -> Option<Self> {
        self.cow_walk(|t| t.normalize_int(cx))
    }

    /// See [`Type::resolve_tvars`].
    pub fn resolve_tvars(&self) -> Self {
        self.resolve_tvars_opt().unwrap_or_else(|| self.clone())
    }

    /// Like [`Self::resolve_tvars`], returning `None` when nothing changed.
    pub fn resolve_tvars_opt(&self) -> Option<Self> {
        self.resolve_tvars_seen_int(&mut super::normalize::ResolveTvarsCx::take())
    }

    /// `None` when no TVar is beneath.
    pub(super) fn resolve_tvars_seen_int(
        &self,
        cx: &mut super::normalize::ResolveTvarsCx,
    ) -> Option<Self> {
        if self.is_tvar_free() {
            return None;
        }
        self.open_quantifiers(|_, open| {
            cx.quantifiers.insert(open.cell_addr());
        });
        self.cow_walk(|t| t.resolve_tvars_seen_int(cx)).map(|f| {
            tvar::keep_quantifiers(self, f, |tv| {
                Type::TVar(tv.clone()).resolve_tvars_seen_int(cx)
            })
        })
    }

    /// Rewrite every type position through `f` (`None` means
    /// unchanged), rebuilding only if something changed.
    pub(crate) fn cow_walk(
        &self,
        mut f: impl FnMut(&Type) -> Option<Type>,
    ) -> Option<Self> {
        let Self {
            args,
            vargs,
            rtype,
            throws,
            explicit_throws,
            quantifiers,
            bounds,
            lambda_ids,
        } = self;
        let new_args = Type::cow_slice(args, |a| {
            let typ = f(&a.typ);
            let kind = match &a.kind {
                FnArgKind::Labeled { name, default: Some(DefaultType::Of(d)) } => f(d)
                    .map(|d| FnArgKind::Labeled {
                        name: name.clone(),
                        default: Some(DefaultType::Of(d)),
                    }),
                FnArgKind::Labeled { .. } | FnArgKind::Positional { .. } => None,
            };
            match (typ, kind) {
                (None, None) => None,
                (typ, kind) => Some(FnArgType {
                    kind: kind.unwrap_or_else(|| a.kind.clone()),
                    typ: typ.unwrap_or_else(|| a.typ.clone()),
                }),
            }
        });
        let new_vargs = vargs.as_ref().and_then(&mut f);
        let new_rtype = f(rtype);
        let new_throws = f(throws);
        let new_bounds = Type::cow_slice(bounds, |(n, t)| f(t).map(|t| (n.clone(), t)));
        if new_args.is_none()
            && new_vargs.is_none()
            && new_rtype.is_none()
            && new_throws.is_none()
            && new_bounds.is_none()
        {
            return None;
        }
        Some(FnType {
            args: new_args.unwrap_or_else(|| args.clone()),
            vargs: match new_vargs {
                Some(t) => Some(t),
                None => vargs.clone(),
            },
            rtype: new_rtype.unwrap_or_else(|| rtype.clone()),
            throws: new_throws.unwrap_or_else(|| throws.clone()),
            explicit_throws: *explicit_throws,
            quantifiers: quantifiers.clone(),
            bounds: new_bounds.unwrap_or_else(|| bounds.clone()),
            lambda_ids: lambda_ids.clone(),
        })
    }

    /// Read-only walk over args, vargs, rtype, throws in that order.
    /// Cell constraints are not visited; [`Self::for_each_part`] visits
    /// the signature cells' conjuncts too, and which of the two a walk
    /// takes decides whether it sees quantifier bounds.
    pub(crate) fn try_for_each_type<B>(
        &self,
        f: &mut impl FnMut(&Type) -> ControlFlow<B>,
    ) -> ControlFlow<B> {
        let FnType {
            args,
            vargs,
            rtype,
            throws,
            explicit_throws: _,
            quantifiers: _,
            bounds: _,
            lambda_ids: _,
        } = self;
        for arg in args.iter() {
            f(&arg.typ)?;
            if let Some(d) = arg.kind.own_default() {
                f(d)?;
            }
        }
        if let Some(t) = vargs {
            f(t)?;
        }
        f(rtype)?;
        f(throws)
    }

    /// [`Self::try_for_each_type`] without early exit.
    #[doc(hidden)]
    pub fn for_each_type(&self, f: &mut impl FnMut(&Type)) {
        let _ = self.try_for_each_type::<()>(&mut |t| {
            f(t);
            ControlFlow::Continue(())
        });
    }

    /// Every type position of the signature in its one order: args,
    /// vargs, rtype, each signature cell's conjuncts (flagged `true`),
    /// throws. [`Self::alias_tvars`] makes the first-seen occurrence of a
    /// name the surviving cell, so the order is observable. The
    /// conjuncts are guarded per `FnType` address: one can reach back.
    #[doc(hidden)]
    pub fn for_each_part(&self, f: &mut impl FnMut(&Type, bool)) {
        self.for_each_part_passing(&mut (), |_, _, _| true, &mut |_, t, c| f(t, c))
    }

    /// [`Self::for_each_part`] over the walk state `cx`, passing the
    /// conjuncts only of the cells `pass` admits.
    pub(super) fn for_each_part_passing<C>(
        &self,
        cx: &mut C,
        mut pass: impl FnMut(&mut C, &ArcStr, usize) -> bool,
        f: &mut impl FnMut(&mut C, &Type, bool),
    ) {
        let _depth = PartsDepth::enter();
        let FnType {
            args,
            vargs,
            rtype,
            throws,
            explicit_throws: _,
            quantifiers: _,
            bounds,
            lambda_ids: _,
        } = self;
        for arg in args.iter() {
            f(cx, &arg.typ, false);
            if let Some(d) = arg.kind.own_default() {
                f(cx, d, false)
            }
        }
        if let Some(vargs) = vargs {
            f(cx, vargs, false)
        }
        f(cx, rtype, false);
        if !bounds.is_empty() {
            for (_, tc) in bounds.iter() {
                f(cx, tc, true);
            }
        } else if let Some(_guard) =
            Walking::enter_guard(&CONSTRAINING, self as *const FnType as usize)
        {
            // the variables the positions name, each nested signature's own
            // conjunct pass left to that signature's walk
            let mut vars: LPooled<AHashMap<ArcStr, QuantVar>> = LPooled::take();
            let mut seen = PinnedNodeSet::new();
            self.for_each_type(&mut |t| {
                t.collect_position_quant_vars(&mut vars, &mut seen)
            });
            let mut sorted: LPooled<Vec<(ArcStr, QuantVar)>> = vars.drain().collect();
            sorted.sort_by(|a, b| a.0.cmp(&b.0));
            for (name, qv) in sorted.drain(..) {
                if !pass(cx, &name, qv.addr()) {
                    continue;
                }
                if let Some(_cell) = Walking::enter_guard(&CONJUNCTS, qv.addr()) {
                    for tc in qv.above() {
                        f(cx, &tc, true);
                    }
                }
            }
        }
        f(cx, throws, false);
    }

    pub fn reset_tvars(&self) -> Self {
        self.reset_tvars_int(&mut LPooled::take(), Fresh::Copy)
    }

    /// [`Self::reset_tvars`] through `known`, the cells copied already:
    /// signatures copied through one map share each cell's copy.
    #[doc(hidden)]
    pub fn reset_tvars_with(&self, known: &mut AHashMap<usize, TVar>) -> Self {
        self.reset_tvars_int(known, Fresh::Copy)
    }

    /// [`Type::rename_with`] over the signature.
    #[doc(hidden)]
    pub fn rename_with(&self, known: &AHashMap<usize, TVar>) -> Self {
        match self.cow_walk(|t| t.rename_int(known)) {
            None => self.clone(),
            Some(f) => tvar::keep_quantifiers(self, f, |tv| {
                Type::TVar(tv.clone()).rename_int(known)
            }),
        }
    }

    /// [`Self::instantiate_with`] copying every open cell, whoever owns
    /// it: an instance's own copy of its definition's signature, which its
    /// check then binds without writing a cell outside the instance.
    #[doc(hidden)]
    pub fn instantiate_owned(&self, known: &mut AHashMap<usize, TVar>) -> Self {
        self.instantiate_how(known, Fresh::Copy)
    }

    pub(super) fn instantiate_how(
        &self,
        known: &mut AHashMap<usize, TVar>,
        how: Fresh,
    ) -> Self {
        let fresh = self
            .cow_walk(|t| t.instantiate_int(known, how))
            .unwrap_or_else(|| self.clone());
        let mut fresh = tvar::keep_quantifiers(self, fresh, |tv| {
            Type::TVar(tv.clone()).instantiate_int(known, how)
        });
        fresh.lambda_ids = self.lambda_ids.instantiate();
        fresh
    }

    /// One cell-identity freshening map across the whole signature
    /// (see [`Type::reset_tvars_int`]). Always a fresh signature: an
    /// instantiation's `lambda_ids` is its own.
    pub(super) fn reset_tvars_int(
        &self,
        known: &mut AHashMap<usize, TVar>,
        how: Fresh,
    ) -> Self {
        let mut fresh = self
            .cow_walk(|t| t.reset_tvars_int(known, how))
            .unwrap_or_else(|| self.clone());
        fresh.lambda_ids = self.lambda_ids.instantiate();
        fresh
    }

    /// [`Type::replace_tvars`] over the signature: its own quantifiers are
    /// names like any other here, a function type it holds keeps its own.
    pub fn replace_tvars(&self, known: &AHashMap<ArcStr, Type>) -> Self {
        self.replace_tvars_int(&mut tvar::Subst::new(known), &mut LPooled::take())
            .unwrap_or_else(|| self.clone())
    }

    /// `None` when no TVar is beneath.
    pub(super) fn replace_tvars_int(
        &self,
        s: &mut tvar::Subst,
        fresh: &mut AHashMap<usize, TVar>,
    ) -> Option<Self> {
        self.cow_walk(|t| t.replace_tvars_int(s, fresh))
    }

    /// For display, each open auto variable (`'_23`) of the
    /// signature named a letter no variable of it uses and listed in its
    /// header, which prints it with its bounds: a variable the
    /// signature's positions share stays one variable. A cell of a
    /// declared quantifier, of `held` (a definition's own, which no call
    /// picks) and of an implicit `throws` slot keep their handles. Call on
    /// a resolved type ([`Type::resolve_tvars`]).
    pub fn name_auto_variables(&self, held: &[TVar]) -> Self {
        self.name_auto_variables_cow(held).unwrap_or_else(|| self.clone())
    }

    fn name_auto_variables_cow(&self, held: &[TVar]) -> Option<Self> {
        let mut all: LPooled<AHashMap<ArcStr, TVar>> = LPooled::take();
        self.collect_tvars(&mut all);
        let mut standing: LPooled<AHashSet<usize>> = LPooled::take();
        standing.extend(held.iter().filter_map(TVar::open_cell).map(|c| c.cell_addr()));
        standing_cells(
            &Type::Fn(TypArc::new(self.clone())),
            &mut standing,
            &mut PinnedNodeSet::new(),
        );
        let mut autos: LPooled<Vec<(ArcStr, usize)>> = LPooled::take();
        for (name, tv) in all.iter() {
            if let Some(open) = tv.open_cell()
                && !standing.contains(&open.cell_addr())
                && !autos.iter().any(|(_, a)| *a == open.cell_addr())
            {
                autos.push((name.clone(), open.cell_addr()));
            }
        }
        if autos.is_empty() {
            return None;
        }
        let mut order: LPooled<Vec<usize>> = LPooled::take();
        let mut seen = PinnedNodeSet::new();
        self.for_each_type(&mut |t| occurrences(t, &mut order, &mut seen));
        autos.sort_unstable_by_key(|(name, addr)| {
            (order.iter().position(|o| o == addr), name.clone())
        });
        let mut taken: LPooled<AHashSet<ArcStr>> = LPooled::take();
        taken.extend(
            all.iter()
                .filter(|(_, tv)| {
                    tv.open_cell()
                        .is_none_or(|o| !autos.iter().any(|(_, a)| *a == o.cell_addr()))
                })
                .map(|(name, _)| name.clone()),
        );
        taken.extend(self.quantifiers.iter().cloned());
        let mut ft = self.clone();
        let mut quantifiers: Vec<ArcStr> = self.quantifiers.iter().cloned().collect();
        let mut next = 0usize;
        for (_, addr) in autos.drain(..) {
            let name = loop {
                let letter = char::from(b'a' + (next % 26) as u8);
                let n = match next / 26 {
                    0 => format_compact!("{letter}"),
                    round => format_compact!("{letter}{round}"),
                };
                let n = ArcStr::from(n.as_str());
                next += 1;
                if !taken.contains(&n) {
                    break n;
                }
            };
            taken.insert(name.clone());
            let mut memo = tvar::CopyMemo::default();
            let pick = |tv: &TVar| tv.open_cell().is_some_and(|o| o.cell_addr() == addr);
            if let Some(renamed) =
                ft.cow_walk(|t| t.renamed_cells(&pick, &name, &mut memo))
            {
                ft = renamed;
            }
            quantifiers.push(name);
        }
        ft.quantifiers = Arc::from(quantifiers);
        Some(ft)
    }

    pub fn has_unbound(&self) -> bool {
        self.try_for_each_type(&mut |t| {
            if t.has_unbound() {
                ControlFlow::Break(())
            } else {
                ControlFlow::Continue(())
            }
        })
        .is_break()
    }

    /// Each of the signature's own quantifiers, as the signature names it.
    pub fn each_quantifier(&self, mut f: impl FnMut(&ArcStr, &TVar)) {
        if self.quantifiers.is_empty() {
            return;
        }
        let mut named: LPooled<AHashMap<ArcStr, TVar>> = LPooled::take();
        self.collect_tvars(&mut named);
        if !self.quantifiers.iter().all(|q| named.contains_key(q)) {
            close_through_bounds(self, &mut named, &mut TVarsSeen::take());
        }
        for q in self.quantifiers.iter() {
            if let Some(tv) = named.get(q) {
                f(q, tv)
            }
        }
    }

    /// Each of the signature's own quantifiers (`TVar` or `SchemeRef`), as the
    /// signature names it.
    pub(crate) fn each_quantifier_var(&self, mut f: impl FnMut(&ArcStr, &QuantVar)) {
        if self.quantifiers.is_empty() {
            return;
        }
        let mut named: LPooled<AHashMap<ArcStr, QuantVar>> = LPooled::take();
        collect_held(self, &mut named);
        for q in self.quantifiers.iter() {
            if let Some(qv) = named.get(q) {
                f(q, qv);
            }
        }
    }

    /// Refuse a declared quantifier the signature does not hold: no
    /// position names it, nor a bound of a variable the signature holds.
    /// No call can choose one, so its declaration would decide nothing.
    pub fn check_quantifiers_held(&self) -> Result<()> {
        if self.quantifiers.is_empty() {
            return Ok(());
        }
        if !self.bounds.is_empty() {
            let mut by_name: LPooled<AHashMap<ArcStr, SmallVec<[&Type; 1]>>> =
                LPooled::take();
            for (q, tc) in self.bounds.iter() {
                by_name.entry(q.clone()).or_default().push(tc);
            }
            let mut held: LPooled<AHashSet<ArcStr>> = LPooled::take();
            self.for_each_type(&mut |t| t.collect_param_names(&mut held));
            let mut todo: LPooled<Vec<ArcStr>> = held.iter().cloned().collect();
            let mut found: LPooled<AHashSet<ArcStr>> = LPooled::take();
            let mut cx = NormCx::take();
            while let Some(name) = todo.pop() {
                if let Some(tcs) = by_name.get(&name) {
                    for tc in tcs.iter() {
                        match tc.normalize_int(&mut cx) {
                            Some(n) => n.collect_param_names(&mut found),
                            None => tc.collect_param_names(&mut found),
                        }
                    }
                }
                for next in found.drain() {
                    if held.insert(next.clone()) {
                        todo.push(next);
                    }
                }
            }
            return match self.quantifiers.iter().find(|q| !held.contains(*q)) {
                None => Ok(()),
                Some(q) => bail!(
                    "'{q} is declared but the signature does not hold it: write it on \
                     a parameter, the return type, the throws or the bound of a \
                     quantifier the signature holds, or remove it"
                ),
            };
        }
        let mut held: LPooled<AHashMap<ArcStr, QuantVar>> = LPooled::take();
        collect_held(self, &mut held);
        match self.quantifiers.iter().find(|q| !held.contains_key(*q)) {
            None => Ok(()),
            Some(q) => bail!(
                "'{q} is declared but the signature does not hold it: write it on \
                 a parameter, the return type, the throws or the bound of a \
                 quantifier the signature holds, or remove it"
            ),
        }
    }

    /// O(1) structural summary of variable / provenance nodes inside this
    /// function signature.
    #[inline]
    pub fn type_flags(&self) -> TypeFlags {
        let mut f = self.args.flags()
            | self.rtype.type_flags()
            | self.throws.type_flags()
            | self.bounds.flags();
        if let Some(v) = &self.vargs {
            f |= v.type_flags();
        }
        f
    }

    /// O(1): whether this function signature contains no variable or
    /// provenance node anywhere in its structural tree.
    #[inline]
    pub fn is_tvar_free(&self) -> bool {
        self.type_flags().is_empty()
    }

    fn open_quantifiers(&self, mut f: impl FnMut(&TVar, TVar)) {
        if self.is_tvar_free() {
            return;
        }
        self.each_quantifier(|_, tv| {
            if let Some(open) = tv.open_cell() {
                f(tv, open)
            }
        })
    }

    /// A use of the signature at `at` ([`bounds::instantiate`]).
    pub fn instantiate(&self, at: Level) -> Self {
        if self.is_tvar_free() {
            return self.clone();
        }
        let mut unowned = false;
        self.for_each_type(&mut |t| unowned = unowned || bounds::holds_unowned(t));
        if !unowned {
            return self.clone();
        }
        match &bounds::instantiate(&Type::Fn(TypArc::new(self.clone())), at) {
            Type::Fn(ft) => (**ft).clone(),
            t => unreachable!("a use of a signature is {t}"),
        }
    }

    /// Mark generic every cell the signature reaches at `depth` or
    /// deeper: the definition at `depth` closed over them. A cell a
    /// binding lowered above it is its environment's.
    #[doc(hidden)]
    pub fn generalize(&self, depth: u32) {
        if self.is_tvar_free() {
            return;
        }
        let mut cells: LPooled<AHashMap<usize, TVar>> = LPooled::take();
        self.reached_cells(&mut cells);
        for tv in cells.values() {
            if !tv.is_bound() && tv.level().depth() >= depth {
                tv.generalize()
            }
        }
    }

    /// Claim every cell the signature reaches for `level`
    /// ([`TVar::claim`]).
    #[doc(hidden)]
    pub fn claim(&self, level: Level) {
        if self.is_tvar_free() {
            return;
        }
        let mut cells: LPooled<AHashMap<usize, TVar>> = LPooled::take();
        self.reached_cells(&mut cells);
        for tv in cells.values() {
            tv.claim(level)
        }
    }

    /// Conjuncts are visited in their canonical form: a tvar in a
    /// portion that normalizes away carries no constraint force, and
    /// identity must not depend on the stored form.
    pub fn collect_tvars(&self, known: &mut AHashMap<ArcStr, TVar>) {
        if self.is_tvar_free() {
            return;
        }
        self.collect_tvars_seen(known, &mut TVarsSeen::take())
    }

    pub(super) fn collect_tvars_seen(
        &self,
        known: &mut AHashMap<ArcStr, TVar>,
        seen: &mut TVarsSeen,
    ) {
        if self.is_tvar_free() {
            return;
        }
        self.in_name_scope(seen, |seen| {
            self.for_each_part_passing(
                seen,
                TVarsSeen::pass_conjunct,
                &mut |seen, t, constraint| match constraint {
                    true => match t.normalize_int(&mut seen.norm) {
                        Some(n) => n.collect_tvars_seen(known, seen),
                        None => t.collect_tvars_seen(known, seen),
                    },
                    false => t.collect_tvars_seen(known, seen),
                },
            )
        })
    }

    pub(super) fn collect_quant_vars_seen(
        &self,
        known: &mut AHashMap<ArcStr, QuantVar>,
        seen: &mut TVarsSeen,
    ) {
        if self.is_tvar_free() {
            return;
        }
        self.in_name_scope(seen, |seen| {
            self.for_each_part_passing(
                seen,
                TVarsSeen::pass_conjunct,
                &mut |seen, t, constraint| match constraint {
                    true => match t.normalize_int(&mut seen.norm) {
                        Some(n) => n.collect_quant_vars_seen(known, seen),
                        None => t.collect_quant_vars_seen(known, seen),
                    },
                    false => t.collect_quant_vars_seen(known, seen),
                },
            )
        })
    }

    /// `f` of `seen` in the scope of a name walk over `self`
    /// ([`TVarsSeen::passes`]): its own quantifiers, or, where it declares
    /// none, the scope `seen` is in.
    fn in_name_scope<R>(
        &self,
        seen: &mut TVarsSeen,
        f: impl FnOnce(&mut TVarsSeen) -> R,
    ) -> R {
        if self.quantifiers.is_empty() {
            return f(seen);
        }
        let mut own: LPooled<AHashSet<ArcStr>> = LPooled::take();
        own.extend(self.quantifiers.iter().cloned());
        let enclosing = std::mem::replace(&mut seen.scope, Some(own));
        let r = f(seen);
        seen.scope = enclosing;
        r
    }

    /// Index of the first positional parameter (`args.len()` when all
    /// are labeled); `args[..first_positional()]` is the labeled prefix.
    pub fn first_positional(&self) -> usize {
        self.args.iter().position(|a| a.is_positional()).unwrap_or(self.args.len())
    }

    /// Visit every type position of `self` with its [`Polarity`]: each
    /// argument's parameter contravariantly, its default covariantly
    /// (`DefaultType::Of(d)` as `d`, `DefaultType::Param` as `&arg.typ`),
    /// `vargs` contravariantly, and `rtype` and `throws` covariantly.
    pub(crate) fn try_for_each_polarized<B>(
        &self,
        mut f: impl FnMut(&Type, Polarity) -> ControlFlow<B>,
    ) -> ControlFlow<B> {
        for a in self.args.iter() {
            f(&a.typ, Polarity::Contravariant)?;
            match a.kind.default() {
                Some(DefaultType::Of(d)) => f(d, Polarity::Covariant)?,
                Some(DefaultType::Param) => f(&a.typ, Polarity::Covariant)?,
                None => (),
            }
        }
        if let Some(v) = &self.vargs {
            f(v, Polarity::Contravariant)?;
        }
        f(&self.rtype, Polarity::Covariant)?;
        f(&self.throws, Polarity::Covariant)
    }

    /// Rebuild this function type when `f` returns `Some` for any part,
    /// passing each part's [`Polarity`]. A `DefaultType::Param` default
    /// changed in covariant position becomes `DefaultType::Of(new)`.
    pub(crate) fn cow_polarized(
        &self,
        f: &mut impl FnMut(&Type, Polarity) -> Option<Type>,
    ) -> Option<Self> {
        let mut args_changed = false;
        let mut args: SmallVec<[FnArgType; 4]> = SmallVec::new();
        for a in self.args.iter() {
            let typ = f(&a.typ, Polarity::Contravariant);
            let default = match a.kind.default() {
                Some(DefaultType::Of(d)) => {
                    f(d, Polarity::Covariant).map(DefaultType::Of)
                }
                Some(DefaultType::Param) => f(&a.typ, Polarity::Covariant)
                    .map(DefaultType::Of)
                    .or_else(|| typ.is_some().then(|| DefaultType::Of(a.typ.clone()))),
                None => None,
            };
            args_changed |= typ.is_some() || default.is_some();
            let kind = match (&a.kind, default) {
                (FnArgKind::Labeled { name, .. }, Some(d)) => {
                    FnArgKind::Labeled { name: name.clone(), default: Some(d) }
                }
                _ => a.kind.clone(),
            };
            args.push(FnArgType { kind, typ: typ.unwrap_or_else(|| a.typ.clone()) });
        }
        let vargs = self.vargs.as_ref().and_then(|v| f(v, Polarity::Contravariant));
        let rtype = f(&self.rtype, Polarity::Covariant);
        let throws = f(&self.throws, Polarity::Covariant);
        (args_changed || vargs.is_some() || rtype.is_some() || throws.is_some()).then(
            || FnType {
                args: match args_changed {
                    true => TypSlice::from_iter(args),
                    false => self.args.clone(),
                },
                vargs: vargs.or_else(|| self.vargs.clone()),
                rtype: rtype.unwrap_or_else(|| self.rtype.clone()),
                throws: throws.unwrap_or_else(|| self.throws.clone()),
                explicit_throws: self.explicit_throws,
                quantifiers: self.quantifiers.clone(),
                bounds: self.bounds.clone(),
                lambda_ids: self.lambda_ids.clone(),
            },
        )
    }

    /// Check shape alignment between `self` (wanted/supertype) and `t`
    /// (given/subtype), then visit every directional type obligation
    /// `(sup, sub)` needed for `self` to accept `t`:
    /// - `vargs` contravariantly: `(v1, v0)`
    /// - each aligned parameter `(s, b)` contravariantly: `(b.typ, s.typ)`.
    ///   Defaulted labels are only allowed on direct calls, never omitted or
    ///   kept optional through a function type (passing a defaulted function
    ///   where the label is required is allowed, since every call supplies it).
    /// - `rtype` and `throws` covariantly.
    pub(super) fn try_relate(
        &self,
        t: &Self,
        mut f: impl FnMut(&Type, &Type) -> Result<bool>,
    ) -> Result<bool> {
        let (sul, tul) = (self.first_positional(), t.first_positional());
        if self.args.len() - sul != t.args.len() - tul {
            return Ok(false);
        }
        match (&self.vargs, &t.vargs) {
            (Some(_), Some(_)) | (None, None) => (),
            _ => return Ok(false),
        }
        let mut pairs: SmallVec<[(&FnArgType, &FnArgType); 8]> = SmallVec::new();
        for a in &self.args[..sul] {
            let Some(b) = t.args[..tul].iter().find(|b| b.label() == a.label()) else {
                return Ok(false);
            };
            if a.has_default() && !b.has_default() {
                return Ok(false);
            }
            if let (Some(ad), Some(bd)) = (a.kind.default(), b.kind.default())
                && !f(ad.of(&a.typ), bd.of(&b.typ))?
            {
                return Ok(false);
            }
            pairs.push((a, b));
        }
        for b in &t.args[..tul] {
            if !self.args[..sul].iter().any(|a| a.label() == b.label()) {
                return Ok(false);
            }
        }
        pairs.extend(self.args[sul..].iter().zip(t.args[tul..].iter()));
        if let (Some(v0), Some(v1)) = (&self.vargs, &t.vargs)
            && !f(v1, v0)?
        {
            return Ok(false);
        }
        for (s, b) in pairs {
            if !f(&b.typ, &s.typ)? {
                return Ok(false);
            }
        }
        Ok(f(&self.rtype, &t.rtype)? && f(&self.throws, &t.throws)?)
    }

    /// Whether a value of type `t` could match a pattern typed `self`:
    /// same arity and labels, every component could match; nothing is
    /// unified.
    pub(super) fn could_match_int(
        &self,
        env: &Env,
        hist: &mut MatchHist,
        t: &Self,
    ) -> Result<bool> {
        self.try_relate(t, |sup, sub| sup.could_match_int(env, hist, sub))
    }

    pub fn contains(&self, env: &Env, t: &Self) -> Result<bool> {
        super::sub::holds_fn(env, self, t)
    }

    /// Whether `f` holds of a pair of parts `self` and `other` place alike:
    /// positional arguments by position, labeled arguments by label, then
    /// variadic argument, result, and throws.
    pub(super) fn any_part_pair(
        &self,
        other: &Self,
        f: &mut impl FnMut(&Type, &Type) -> bool,
    ) -> bool {
        self.args
            .iter()
            .filter(|a| a.is_positional())
            .zip(other.args.iter().filter(|a| a.is_positional()))
            .any(|(x, y)| f(&x.typ, &y.typ))
            || self.args.iter().any(|x| {
                let Some(l) = x.label() else { return false };
                other
                    .args
                    .iter()
                    .find(|y| y.label() == Some(l))
                    .is_some_and(|y| f(&x.typ, &y.typ))
            })
            || match (&self.vargs, &other.vargs) {
                (Some(a), Some(b)) => f(a, b),
                _ => false,
            }
            || f(&self.rtype, &other.rtype)
            || f(&self.throws, &other.throws)
    }

    pub fn check_contains(&self, env: &Env, other: &Self) -> Result<()> {
        if !self.contains(env, other)? {
            let _msg = tvar::Message::enter();
            bail!("Fn type mismatch {self} does not contain {other}")
        }
        Ok(())
    }

    pub fn scope_refs(&self, scope: &ModPath) -> Self {
        let mut copies: LPooled<AHashMap<usize, TVar>> = LPooled::take();
        self.scope_refs_in(
            Some(scope),
            &mut super::Copies::Cells(&mut copies, LPooled::take()),
        )
    }

    fn scope_positions_and_seed(
        &self,
        scope: Option<&ModPath>,
        copies: &mut super::Copies,
    ) -> Self {
        let Self {
            args,
            vargs,
            rtype,
            throws,
            explicit_throws,
            quantifiers,
            bounds,
            lambda_ids,
        } = self;
        let scope_one = |t: &Type, copies: &mut super::Copies| {
            t.scope_refs_int(scope, copies).unwrap_or_else(|| t.clone())
        };
        let new_args = Type::cow_slice(args, |a| {
            let typ = a.typ.scope_refs_int(scope, copies);
            let kind = match &a.kind {
                FnArgKind::Labeled { name, default: Some(DefaultType::Of(d)) } => {
                    d.scope_refs_int(scope, copies).map(|d| FnArgKind::Labeled {
                        name: name.clone(),
                        default: Some(DefaultType::Of(d)),
                    })
                }
                FnArgKind::Labeled { .. } | FnArgKind::Positional { .. } => None,
            };
            match (typ, kind) {
                (None, None) => None,
                (typ, kind) => Some(FnArgType {
                    kind: kind.unwrap_or_else(|| a.kind.clone()),
                    typ: typ.unwrap_or_else(|| a.typ.clone()),
                }),
            }
        });
        let new_vargs = vargs.as_ref().and_then(|t| t.scope_refs_int(scope, copies));
        let new_rtype = rtype.scope_refs_int(scope, copies);
        let new_throws = throws.scope_refs_int(scope, copies);
        for (q, tc) in bounds.iter() {
            if let Type::TVar(ref q_tv) = copies.param(q) {
                let tc = scope_one(tc, copies).normalize();
                q_tv.add_cell_constraint(tc);
            }
        }
        FnType {
            args: new_args.unwrap_or_else(|| args.clone()),
            vargs: match new_vargs {
                Some(t) => Some(t),
                None => vargs.clone(),
            },
            rtype: new_rtype.unwrap_or_else(|| rtype.clone()),
            throws: new_throws.unwrap_or_else(|| throws.clone()),
            explicit_throws: *explicit_throws,
            quantifiers: quantifiers.clone(),
            bounds: TypSlice::from_iter([]),
            lambda_ids: lambda_ids.instantiate(),
        }
    }

    /// [`Type::scope_refs_named`] of this signature's parts: its own
    /// quantifiers are names of `names` too, as its other variables are.
    pub fn scope_refs_named(
        &self,
        scope: &ModPath,
        names: &mut AHashMap<ArcStr, TVar>,
    ) -> Self {
        let mut copies = super::Copies::Names(names, LPooled::take());
        self.scope_positions_and_seed(Some(scope), &mut copies)
    }

    /// [`Type::scope_refs_scoped`] of this signature's parts.
    pub fn scope_refs_scoped(
        &self,
        scope: &ModPath,
        names: &mut AHashMap<ArcStr, Type>,
    ) -> Self {
        let mut copies = super::Copies::Scoped(names, LPooled::take());
        self.scope_positions_and_seed(Some(scope), &mut copies)
    }

    /// A signature of its own: each scoping of a written type is one
    /// compile's, and what unifies with it must not name another
    /// compile's definitions.
    pub(super) fn scope_refs_in(
        &self,
        scope: Option<&ModPath>,
        copies: &mut super::Copies,
    ) -> Self {
        copies.within(&self.quantifiers, |copies| {
            self.scope_positions_and_seed(scope, copies)
        })
    }
}

impl Type {
    /// [`FnType::name_auto_variables`] on each outermost function type this
    /// type holds.
    pub fn name_auto_variables(&self, held: &[TVar]) -> Self {
        fn go(
            t: &Type,
            held: &[TVar],
            memo: &mut AHashMap<NodeKey, Option<Type>>,
        ) -> Option<Type> {
            crate::stack::ensure_sufficient(|| match t {
                Type::Fn(ft) => {
                    let key = t.part_key();
                    if let Some(k) = key
                        && let Some(cached) = memo.get(&k)
                    {
                        return cached.clone();
                    }
                    let res = ft
                        .name_auto_variables_cow(held)
                        .map(|ft| Type::Fn(TypArc::new(ft)));
                    if let Some(k) = key {
                        memo.insert(k, res.clone());
                    }
                    res
                }
                t => {
                    let key = t.part_key();
                    if let Some(k) = key
                        && let Some(cached) = memo.get(&k)
                    {
                        return cached.clone();
                    }
                    let res = t.cow_children(&mut |c| go(c, held, memo));
                    if let Some(k) = key {
                        memo.insert(k, res.clone());
                    }
                    res
                }
            })
        }
        go(self, held, &mut LPooled::take()).unwrap_or_else(|| self.clone())
    }
}

/// The open cells `t` holds, in the order it prints them (first occurrence per cell/node).
fn occurrences(t: &Type, cells: &mut Vec<usize>, seen: &mut PinnedNodeSet) {
    crate::stack::ensure_sufficient(|| match t {
        Type::TVar(tv) => {
            if let Some(open) = tv.open_cell() {
                let addr = open.cell_addr();
                if seen.insert_id(addr) {
                    cells.push(addr);
                }
            }
        }
        t => {
            if !seen.visit_part(t) {
                return;
            }
            t.for_each_child(&mut |c| occurrences(c, cells, seen))
        }
    })
}

/// The cells of `t` that a name or a header already stands for: those of
/// the implicit `throws` slots, which print as nothing, and of the
/// quantifiers its function types declare.
fn standing_cells(t: &Type, cells: &mut AHashSet<usize>, seen: &mut PinnedNodeSet) {
    crate::stack::ensure_sufficient(|| {
        if let Type::TVar(tv) = t {
            if !seen.insert_id(tv.cell_addr()) {
                return;
            }
            if let Some(b) = tv.binding() {
                standing_cells(&b, cells, seen);
            }
            return;
        }
        if !seen.visit_part(t) {
            return;
        }
        if let Type::Fn(ft) = t {
            // CR claude for claude: [bug/medium] A cell in an implicit `throws` slot is
            // kept from being named even where the signature prints it elsewhere, in a
            // parameter's own `throws` clause. It keeps its generated name, and
            // `suppress_throws` then drops the outer clause because the name starts
            // with `_`. So `|xs, f| array::map(xs, f)` shows `fn(xs: Array<'a>, f:
            // fn(x: 'a) -> 'b throws '_1) -> Array<'b>`, which hides that it throws
            // what `f` throws, while the check refuses to use it as a function that
            // does not throw. Exclude only a cell that stands nowhere but in implicit
            // slots. probe: design/review-2026-12-26/repro/t-keys-hidden-throws.gx
            // (driver t-keys-hover.py) (t-keys-06)
            if !ft.explicit_throws
                && let Type::TVar(tv) = &ft.throws
                && let Some(open) = tv.open_cell()
            {
                cells.insert(open.cell_addr());
            }
            ft.each_quantifier(|_, tv| {
                cells.extend(tv.open_cell().map(|open| open.cell_addr()))
            });
        }
        t.for_each_child(&mut |c| standing_cells(c, cells, seen))
    })
}

impl FnType {
    /// Suppress the `throws` clause when printing: only for the
    /// implicit no-throw shapes (inferred `Bottom`, a TVar bound to
    /// `Bottom`, an unbound auto cell), never for an explicit clause.
    fn suppress_throws(&self) -> bool {
        !self.explicit_throws
            && match &self.throws {
                Type::Bottom => true,
                Type::Settled(s) => s.is_bottom(),
                Type::Scheme(sr) => sr.generated(),
                Type::TVar(tv) => match tv.binding() {
                    Some(b) => b.with_deref(|t| matches!(t, Some(Type::Bottom))),
                    None => tv.name.starts_with('_'),
                },
                _ => false,
            }
    }
}

/// Is this positional parameter a trait method's receiver (`self`
/// typed by the `self` variable or its application)? It prints as its
/// type alone.
fn is_self_param(a: &FnArgType) -> bool {
    let is_self = |t: &Type| {
        matches!(t, Type::TVar(tv) if &*tv.name == "self")
            || matches!(t, Type::Scheme(sr) if &*sr.name == "self")
            || matches!(t, Type::Param(n) if &**n == "self")
    };
    matches!(&a.kind, FnArgKind::Positional { name: Some(n) } if &**n == "self")
        && match &a.typ {
            Type::App(c, _) => is_self(c),
            t => is_self(t),
        }
}

/// The quantifiers a signature prints: the declared ones, minus the
/// receiver `self` (implied by its trait) and the compiler-minted
/// `#arg` quantifiers of traits written in argument position (those
/// print as the trait at the argument). Where cells print as they stand
/// ([`crate::print_standing`]) a quantifier no call picks any more, bound
/// or one instance's, is left out too: it prints where it occurs, as an
/// inferred variable does. One entry per conjunct, a variable's conjuncts
/// adjacent.
fn printed_quantifiers(ft: &FnType) -> LPooled<Vec<(QuantVar, Type)>> {
    let mut v = ft.printed_view();
    let as_they_stand = crate::print_standing();
    v.retain(|(qv, _)| match qv {
        QuantVar::Cell(tv) => {
            !tv.unwritten() && (!as_they_stand || tv.heads_a_printed_signature())
        }
        QuantVar::Scheme(sr) => !sr.unwritten(),
    });
    v
}

/// The default's type an argument prints after its own: where it is not
/// the argument's type, which a written `?#d: T` means.
/// Structural equality of written types that distinguishes distinct named (or
/// distinct generated) unbound type variables, unlike `Type::PartialEq`.
pub(crate) fn same_written(a: &Type, b: &Type) -> bool {
    fn slice(xs: &[Type], ys: &[Type], seen: &mut PinnedPairSet) -> bool {
        xs.len() == ys.len() && xs.iter().zip(ys).all(|(x, y)| go(x, y, seen))
    }
    fn go(a: &Type, b: &Type, seen: &mut PinnedPairSet) -> bool {
        crate::stack::ensure_sufficient(|| match (a, b) {
            (Type::Scheme(x), Type::Scheme(y)) => {
                x.same_scheme(y) || (!x.generated() && !y.generated() && x.name == y.name)
            }
            (Type::Rigid(x), Type::Rigid(y)) => x.same_rigid(y),
            (Type::TVar(x), Type::TVar(y)) => match (x.binding(), y.binding()) {
                (Some(bx), Some(by)) => go(&bx, &by, seen),
                (Some(bx), None) => go(&bx, b, seen),
                (None, Some(by)) => go(a, &by, seen),
                (None, None) => {
                    x.same_cell(y)
                        || (!x.generated() && !y.generated() && x.name == y.name)
                }
            },
            (Type::TVar(x), _) => x.binding().is_some_and(|bx| go(&bx, b, seen)),
            (_, Type::TVar(y)) => y.binding().is_some_and(|by| go(a, &by, seen)),
            _ => {
                if !seen.visit_parts(a, b) {
                    return true;
                }
                match (a, b) {
                    (Type::Bottom, Type::Bottom)
                    | (Type::Any, Type::Any)
                    | (Type::Hole, Type::Hole) => true,
                    (Type::Primitive(x), Type::Primitive(y)) => x == y,
                    (Type::Param(x), Type::Param(y)) => x == y,
                    (Type::Bound(x), Type::Bound(y)) => x == y,
                    (Type::Ref(x), Type::Ref(y)) => {
                        x.scope == y.scope
                            && x.name == y.name
                            && slice(&x.params, &y.params, seen)
                    }
                    (Type::Array(x), Type::Array(y))
                    | (Type::List(x), Type::List(y))
                    | (Type::Error(x), Type::Error(y)) => go(x, y, seen),
                    (Type::ByRef(m0, x), Type::ByRef(m1, y)) => {
                        m0 == m1 && go(x, y, seen)
                    }
                    (Type::Map(x), Type::Map(y)) => {
                        go(&x.key, &y.key, seen) && go(&x.value, &y.value, seen)
                    }
                    (Type::App(h0, a0), Type::App(h1, a1)) => {
                        go(h0, h1, seen) && go(a0, a1, seen)
                    }
                    (Type::Tuple(x), Type::Tuple(y)) | (Type::Set(x), Type::Set(y)) => {
                        slice(x, y, seen)
                    }
                    (Type::Struct(x), Type::Struct(y)) => {
                        x.len() == y.len()
                            && x.iter().zip(y.iter()).all(|((n0, t0, _), (n1, t1, _))| {
                                n0 == n1 && go(t0, t1, seen)
                            })
                    }
                    (Type::Variant(t0, x, _), Type::Variant(t1, y, _)) => {
                        t0 == t1 && slice(x, y, seen)
                    }
                    (
                        Type::Abstract { id: i0, params: p0 },
                        Type::Abstract { id: i1, params: p1 },
                    ) => i0 == i1 && slice(p0, p1, seen),
                    (Type::Fn(x), Type::Fn(y)) => {
                        let bounds_eq = if !x.bounds.is_empty() || !y.bounds.is_empty() {
                            x.bounds.len() == y.bounds.len()
                                && x.bounds.iter().zip(y.bounds.iter()).all(
                                    |((n0, c0), (n1, c1))| n0 == n1 && go(c0, c1, seen),
                                )
                        } else {
                            let xc = x.constraint_view();
                            let yc = y.constraint_view();
                            xc.len() == yc.len()
                                && xc.iter().zip(yc.iter()).all(|((v0, c0), (v1, c1))| {
                                    go(v0, v1, seen) && go(c0, c1, seen)
                                })
                        };
                        x.explicit_throws == y.explicit_throws
                            && x.quantifiers == y.quantifiers
                            && x.args.len() == y.args.len()
                            && x.args.iter().zip(y.args.iter()).all(|(a0, a1)| {
                                let kind_eq = match (&a0.kind, &a1.kind) {
                                    (
                                        FnArgKind::Positional { name: n0 },
                                        FnArgKind::Positional { name: n1 },
                                    ) => n0 == n1,
                                    (
                                        FnArgKind::Labeled { name: n0, default: d0 },
                                        FnArgKind::Labeled { name: n1, default: d1 },
                                    ) => {
                                        n0 == n1
                                            && match (d0, d1) {
                                                (None, None)
                                                | (
                                                    Some(DefaultType::Param),
                                                    Some(DefaultType::Param),
                                                ) => true,
                                                (
                                                    Some(DefaultType::Of(t0)),
                                                    Some(DefaultType::Of(t1)),
                                                ) => go(t0, t1, seen),
                                                _ => false,
                                            }
                                    }
                                    _ => false,
                                };
                                kind_eq && go(&a0.typ, &a1.typ, seen)
                            })
                            && match (&x.vargs, &y.vargs) {
                                (None, None) => true,
                                (Some(v0), Some(v1)) => go(v0, v1, seen),
                                _ => false,
                            }
                            && go(&x.rtype, &y.rtype, seen)
                            && go(&x.throws, &y.throws, seen)
                            && bounds_eq
                    }
                    _ => false,
                }
            }
        })
    }
    let mut seen = PinnedPairSet::new();
    go(a, b, &mut seen)
}

fn written_default(a: &FnArgType) -> Option<&Type> {
    a.kind
        .own_default()
        .filter(|d| !same_written(&d.resolve_tvars(), &a.typ.resolve_tvars()))
}

/// How an argument's name is written before its type.
struct ArgPrefix<'a>(&'a FnArgKind);

impl fmt::Display for ArgPrefix<'_> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self.0 {
            FnArgKind::Labeled { name, default: Some(_) } => write!(f, "?#{name}: "),
            FnArgKind::Labeled { name, default: None } => write!(f, "#{name}: "),
            FnArgKind::Positional { name: Some(n) } => write!(f, "{n}: "),
            FnArgKind::Positional { name: None } => Ok(()),
        }
    }
}

/// Does `t` print as a function type, a variable printing its binding
/// included?
fn prints_as_fn(t: &Type) -> bool {
    match t {
        Type::Fn(_) => true,
        Type::ByRef(_, t) => prints_as_fn(t),
        Type::TVar(tv) if PRINT_FLAGS.get().contains(PrintFlag::DerefTVars) => {
            tv.binding().is_some_and(|t| prints_as_fn(&t))
        }
        _ => false,
    }
}

/// A return type as written after `->`: a function type (or a variable
/// printing one), bare or behind a reference, is parenthesized where a `throws` follows, which would
/// otherwise read as its own.
pub(crate) struct Ret<'a> {
    pub(crate) open: &'static str,
    pub(crate) typ: &'a dyn PrettyDisplay,
    pub(crate) close: &'static str,
}

impl<'a> Ret<'a> {
    pub(crate) fn of(t: &'a Type, throws_follows: bool) -> Self {
        let (by_ref, typ) = match t {
            Type::ByRef(m, t) => (Some(*m), &**t),
            t => (None, t),
        };
        let (open, close) = match (by_ref, throws_follows && prints_as_fn(typ)) {
            (None, false) => ("", ""),
            (None, true) => ("(", ")"),
            (Some(m), false) => (m.prefix(), ""),
            (Some(Mutability::Shared), true) => ("&(", ")"),
            (Some(Mutability::Mut), true) => ("&mut (", ")"),
        };
        Ret { open, typ, close }
    }

    /// Laid out over lines, a newline after.
    pub(crate) fn fmt_pretty(&self, buf: &mut PrettyBuf) -> fmt::Result {
        write!(buf, "{}", self.open)?;
        self.typ.fmt_pretty(buf)?;
        if !self.close.is_empty() {
            buf.kill_newline();
            writeln!(buf, "{}", self.close)?;
        }
        Ok(())
    }
}

impl fmt::Display for Ret<'_> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "{}{}{}", self.open, self.typ, self.close)
    }
}

/// Bounds as written: a variable's adjacent bounds joined with ` + `.
fn write_bounds(f: &mut impl fmt::Write, bounds: &[(QuantVar, Type)]) -> fmt::Result {
    let name_of = |qv: &QuantVar| -> ArcStr {
        match qv {
            QuantVar::Cell(tv) => tvar::printed_name(tv),
            QuantVar::Scheme(sr) => tvar::printed_scheme_name(sr),
        }
    };
    for (i, (qv, t)) in bounds.iter().enumerate() {
        match i.checked_sub(1).map(|j| &bounds[j].0) {
            Some(prev) if prev.name() == qv.name() => write!(f, " + {t}")?,
            Some(_) => write!(f, ", '{}: {t}", name_of(qv))?,
            None => write!(f, "'{}: {t}", name_of(qv))?,
        }
    }
    Ok(())
}

/// Syntactic bounds as written: a parameter's adjacent bounds joined with ` + `.
pub(crate) fn write_param_bounds(
    f: &mut impl fmt::Write,
    bounds: &[(ArcStr, Type)],
) -> fmt::Result {
    for (i, (name, t)) in bounds.iter().enumerate() {
        match i.checked_sub(1).map(|j| &bounds[j].0) {
            Some(prev) if prev == name => write!(f, " + {t}")?,
            Some(_) => write!(f, ", '{name}: {t}")?,
            None => write!(f, "'{name}: {t}")?,
        }
    }
    Ok(())
}

fn printed_param_bounds(ft: &FnType) -> LPooled<Vec<(ArcStr, Type)>> {
    ft.bounds
        .iter()
        .filter(|(n, _)| &**n != "self" && !n.starts_with('#'))
        .cloned()
        .collect()
}

fn write_pretty_bounds<'a, T>(
    buf: &mut PrettyBuf,
    constraints: &'a [(T, Type)],
    same: impl Fn(&T, &T) -> bool,
    write_name: impl Fn(&mut PrettyBuf, &T) -> fmt::Result,
) -> fmt::Result {
    if constraints.is_empty() {
        return write!(buf, "fn(");
    }
    writeln!(buf, "fn<")?;
    buf.nested(|buf| {
        for (i, (k, t)) in constraints.iter().enumerate() {
            match i.checked_sub(1).map(|j| &constraints[j].0) {
                Some(prev) if same(prev, k) => {
                    buf.kill_newline();
                    write!(buf, " + ")?;
                }
                Some(_) => {
                    buf.kill_newline();
                    writeln!(buf, ",")?;
                    write_name(buf, k)?;
                    write!(buf, ": ")?;
                }
                None => {
                    write_name(buf, k)?;
                    write!(buf, ": ")?;
                }
            }
            buf.nested(|buf| t.fmt_pretty(buf))?;
        }
        Ok(())
    })?;
    write!(buf, ">(")
}

impl fmt::Display for FnType {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        if !self.bounds.is_empty() {
            return self.write_flat(f);
        }
        tvar::quantifiers_apart(self, || self.write_flat(f))
    }
}

impl FnType {
    fn write_flat(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        let _scope = PartsDepth::enter();
        if !self.bounds.is_empty() {
            let constraints = printed_param_bounds(self);
            if constraints.is_empty() {
                write!(f, "fn(")?;
            } else {
                write!(f, "fn<")?;
                write_param_bounds(f, &constraints)?;
                write!(f, ">(")?;
            }
        } else {
            let constraints = printed_quantifiers(self);
            if constraints.len() == 0 {
                write!(f, "fn(")?;
            } else {
                write!(f, "fn<")?;
                write_bounds(f, &constraints)?;
                write!(f, ">(")?;
            }
        }
        for (i, a) in self.args.iter().enumerate() {
            if is_self_param(a) {
                write!(f, "{}", a.typ)?;
            } else {
                write!(f, "{}{}", ArgPrefix(&a.kind), a.typ)?;
                if let Some(d) = written_default(a) {
                    write!(f, " = {d}")?;
                }
            }
            if i < self.args.len() - 1 || self.vargs.is_some() {
                write!(f, ", ")?;
            }
        }
        if let Some(vargs) = &self.vargs {
            write!(f, "@args: {}", vargs)?;
        }
        write!(f, ") -> {}", Ret::of(&self.rtype, !self.suppress_throws()))?;
        if self.suppress_throws() {
            Ok(())
        } else {
            write!(f, " throws {}", &self.throws)
        }
    }
}

impl PrettyDisplay for FnType {
    fn fmt_pretty_inner(&self, buf: &mut PrettyBuf) -> fmt::Result {
        if !self.bounds.is_empty() {
            return self.write_pretty(buf);
        }
        tvar::quantifiers_apart(self, || self.write_pretty(buf))
    }
}

impl FnType {
    fn write_pretty(&self, buf: &mut PrettyBuf) -> fmt::Result {
        let _scope = PartsDepth::enter();
        if !self.bounds.is_empty() {
            let constraints = printed_param_bounds(self);
            write_pretty_bounds(
                buf,
                &constraints,
                |a, b| a == b,
                |b, n| write!(b, "'{n}"),
            )?;
        } else {
            let constraints = printed_quantifiers(self);
            write_pretty_bounds(
                buf,
                &constraints,
                |a, b| a.name() == b.name(),
                |b, qv| match qv {
                    QuantVar::Cell(tv) => write!(b, "'{}", tvar::printed_name(tv)),
                    QuantVar::Scheme(sr) => {
                        write!(b, "'{}", tvar::printed_scheme_name(sr))
                    }
                },
            )?;
        }
        // with no arguments the return type follows `fn(`'s `)` on its line
        if self.args.is_empty() && self.vargs.is_none() {
            write!(buf, ") -> ")?;
            Ret::of(&self.rtype, !self.suppress_throws()).fmt_pretty(buf)?;
            return self.pretty_throws(buf);
        }
        writeln!(buf)?;
        buf.nested(|buf| {
            for (i, a) in self.args.iter().enumerate() {
                if is_self_param(a) {
                    writeln!(buf, "{}", a.typ)?;
                } else {
                    write!(buf, "{}", ArgPrefix(&a.kind))?;
                    a.typ.fmt_pretty(buf)?;
                    if let Some(d) = written_default(a) {
                        buf.kill_newline();
                        write!(buf, " = ")?;
                        d.fmt_pretty(buf)?;
                    }
                }
                if i < self.args.len() - 1 || self.vargs.is_some() {
                    buf.kill_newline();
                    writeln!(buf, ",")?;
                }
            }
            if let Some(vargs) = &self.vargs {
                write!(buf, "@args: ")?;
                vargs.fmt_pretty(buf)?;
            }
            Ok(())
        })?;
        write!(buf, ") -> ")?;
        Ret::of(&self.rtype, !self.suppress_throws()).fmt_pretty(buf)?;
        self.pretty_throws(buf)
    }
}

impl FnType {
    fn pretty_throws(&self, buf: &mut PrettyBuf) -> fmt::Result {
        if self.suppress_throws() {
            Ok(())
        } else {
            buf.kill_newline();
            write!(buf, " throws ")?;
            self.throws.fmt_pretty(buf)
        }
    }
}

impl FnType {
    /// The conjuncts travel with their cells: each TVar writes its own,
    /// or the image's shared cell definition holds them.
    fn shape_len(&self) -> usize {
        self.args.encoded_len()
            + self.vargs.encoded_len()
            + self.rtype.encoded_len()
            + self.throws.encoded_len()
            + self.explicit_throws.encoded_len()
            + self.quantifiers.encoded_len()
            + self.bounds.encoded_len()
    }

    fn shape_encode(&self, buf: &mut impl BufMut) -> Result<(), PackError> {
        self.args.encode(buf)?;
        self.vargs.encode(buf)?;
        self.rtype.encode(buf)?;
        self.throws.encode(buf)?;
        self.explicit_throws.encode(buf)?;
        self.quantifiers.encode(buf)?;
        self.bounds.encode(buf)
    }

    fn shape_decode(
        buf: &mut impl Buf,
        own: Option<LambdaId>,
    ) -> Result<Self, PackError> {
        let args = <TypSlice<FnArgType> as Pack>::decode(buf)?;
        let vargs = <Option<Type> as Pack>::decode(buf)?;
        let rtype = <Type as Pack>::decode(buf)?;
        let throws = <Type as Pack>::decode(buf)?;
        let explicit_throws = <bool as Pack>::decode(buf)?;
        let quantifiers = <Arc<[ArcStr]> as Pack>::decode(buf)?;
        let bounds = <TypSlice<(ArcStr, Type)> as Pack>::decode(buf)?;
        // Provenance only; excluded from FnType identity.
        let lambda_ids = LambdaIds::default();
        if let Some(id) = own {
            lambda_ids.set_id(id);
        }
        Ok(FnType {
            args,
            vargs,
            rtype,
            throws,
            explicit_throws,
            quantifiers,
            bounds,
            lambda_ids,
        })
    }
}

/// Under an image session a function type is an object carrying its
/// own lambda id, written once and referenced afterwards (a binding's
/// type and its definition share one).
impl Pack for FnType {
    fn encoded_len(&self) -> usize {
        if image::is_encoding() { image::fntype_len(self) } else { self.shape_len() }
    }

    fn encode(&self, buf: &mut impl BufMut) -> Result<(), PackError> {
        if image::is_encoding() {
            image::fntype_encode(self, buf, |buf| {
                self.lambda_ids.own().encode(buf)?;
                self.shape_encode(buf)
            })
        } else {
            self.shape_encode(buf)
        }
    }

    fn decode(buf: &mut impl Buf) -> Result<Self, PackError> {
        if image::is_decoding() {
            image::object_decode(
                buf,
                |buf| {
                    let own = <Option<LambdaId> as Pack>::decode(buf)?;
                    Self::shape_decode(buf, own)
                },
                |b| Self::decode(b),
            )
        } else {
            Self::shape_decode(buf, None)
        }
    }
}

#[cfg(test)]
#[path = "fntyp_test.rs"]
mod test;
