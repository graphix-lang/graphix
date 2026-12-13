use crate::{
    AddrMap, AddrSet, Gc, GcSlice, LambdaId, PRINT_FLAGS, PrintFlag,
    env::Env,
    expr::{
        ModPath,
        print::{PrettyBuf, PrettyDisplay},
    },
    gc::Trace,
    image,
    typ::{
        Mutability, TVar, TVarsSeen, Type, bounds, key_text,
        matches::MatchHist,
        normalize::NormCx,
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
#[derive(Debug, Clone, Pack, Trace)]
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
#[derive(Debug, Clone, Pack, PartialEq, Eq, PartialOrd, Ord, Hash, Trace)]
#[pack(unwrapped)]
pub enum DefaultType {
    /// The parameter's own: a written `?#d: T`.
    Param,
    /// A type of its own: a definition's default's, or a written
    /// `?#d: T = D`'s.
    Of(Type),
    /// A trait method's own label: a call that leaves it out passes the
    /// default of the implementation its receiver picks, whatever its type.
    Each,
}

impl DefaultType {
    /// The type a call that leaves the label out passes to `param`.
    pub fn of<'a>(&'a self, param: &'a Type) -> &'a Type {
        match self {
            DefaultType::Param | DefaultType::Each => param,
            DefaultType::Of(t) => t,
        }
    }

    /// The type of its own, where it has one.
    pub fn own(&self) -> Option<&Type> {
        match self {
            DefaultType::Param | DefaultType::Each => None,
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
            (DefaultType::Param, DefaultType::Param)
            | (DefaultType::Each, DefaultType::Each) => true,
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
            (DefaultType::Param, DefaultType::Param)
            | (DefaultType::Each, DefaultType::Each) => Ordering::Equal,
            (DefaultType::Param, _) => Ordering::Less,
            (_, DefaultType::Param) => Ordering::Greater,
            (DefaultType::Of(a), DefaultType::Of(b)) => a.cmp_with_memo(b, rc, memo),
            (DefaultType::Of(_), DefaultType::Each) => Ordering::Less,
            (DefaultType::Each, DefaultType::Of(_)) => Ordering::Greater,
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
            DefaultType::Each => 2u8.hash(state),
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

#[derive(Debug, Clone, Pack, PartialEq, Eq, PartialOrd, Ord, Hash, Trace)]
#[pack(unwrapped)]
pub struct FnArgType {
    pub kind: FnArgKind,
    pub typ: Type,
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
#[derive(Debug, Clone, Trace)]
pub struct FnType {
    pub args: GcSlice<FnArgType>,
    pub vargs: Option<Type>,
    pub rtype: Type,
    pub throws: Type,
    pub explicit_throws: bool,
    /// The quantifier names the `fn<...>` header declared, in source
    /// order (the constraint types live in the cells). They decide which
    /// cells a call freshens or holds rigid, and which conjuncts
    /// `constraint_view`, and so Eq and Ord, see; the image keys them.
    #[trace(ignore)]
    pub quantifiers: Arc<[ArcStr]>,
    /// Every LambdaId this type might represent.
    #[trace(ignore)]
    pub lambda_ids: LambdaIds,
}

/// Signature vars in their deterministic order, by (name, TVarId):
/// recording and settle order land in constraint lists and diagnostics.
pub(super) fn sorted_tvars(
    tvs: impl IntoIterator<Item = (ArcStr, TVar)>,
) -> LPooled<Vec<(ArcStr, TVar)>> {
    let mut v: LPooled<Vec<(ArcStr, TVar)>> = tvs.into_iter().collect();
    v.sort_by(|a, b| a.0.cmp(&b.0).then_with(|| a.1.read().id.cmp(&b.1.read().id)));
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
    static POSITIONS: RefCell<AddrMap<(Gc<FnType>, Vec<(ArcStr, TVar)>)>> =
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
    /// How deep signature parses nest on this thread.
    static PARSE_DEPTH: Cell<usize> = const { Cell::new(0) };
    /// The variables of the outermost signature being parsed.
    static NAMES: RefCell<Option<SigNames>> = const { RefCell::new(None) };
}

#[derive(Default)]
struct FreeCells {
    /// [`tvar::cell_writes`] when the entries were read from the cells.
    writes: u64,
    of: AddrMap<FreeEntry>,
}

/// What `collect_held` found of a signature: the signature, the cells, and
/// the guard keys the walk entered, sorted, which it found them under.
type FreeEntry = (Gc<FnType>, Vec<(ArcStr, TVar)>, Vec<usize>);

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
            // a signature's parse keeps the positions memo to its end
            if PARSE_DEPTH.with(|d| d.get()) == 0 {
                POSITIONS.with_borrow_mut(|m| {
                    if !m.is_empty() {
                        m.clear()
                    }
                });
            }
            FREE.with_borrow_mut(|m| {
                if !m.of.is_empty() {
                    m.of.clear()
                }
            });
        }
    }
}

/// One signature's parse, which the signatures it holds are parsed
/// inside; the outermost forgets its variables and the positions memo on
/// its way out, unwind too.
pub struct ParseDepth;

impl ParseDepth {
    pub fn enter() -> Self {
        let depth = PARSE_DEPTH.with(|d| {
            d.set(d.get() + 1);
            d.get()
        });
        if depth == 1 {
            NAMES.with_borrow_mut(|n| *n = Some(SigNames::default()));
        }
        ParseDepth
    }

    /// Whether this signature is parsed inside another, whose variables
    /// are all it writes.
    pub fn nested(&self) -> bool {
        PARSE_DEPTH.with(|d| d.get()) > 1
    }

    /// The outermost signature's declarations are parsed: each variable
    /// its bounds wrote by a name it had not declared yet is the variable
    /// that name is now.
    pub fn quantifiers_end(&self) {
        if self.nested() {
            return;
        }
        NAMES.with_borrow_mut(|n| {
            let Some(sig) = n else { return };
            for (name, tv) in sig.waiting.take().unwrap_or_default() {
                let named = sig.names.entry(name).or_insert_with(|| tv.clone()).clone();
                if !named.same_cell(&tv) {
                    tv.point_at(&named)
                }
            }
        })
    }
}

impl Drop for ParseDepth {
    fn drop(&mut self) {
        let outermost = PARSE_DEPTH.with(|d| {
            d.set(d.get() - 1);
            d.get() == 0
        });
        if outermost {
            NAMES.with_borrow_mut(|n| *n = None);
            if PARTS_DEPTH.with(|d| d.get()) == 0 {
                POSITIONS.with_borrow_mut(|m| m.clear());
            }
        }
    }
}

/// The outermost signature's variables while it parses, by name: its
/// quantifiers and every other name its parse writes.
struct SigNames {
    names: AHashMap<ArcStr, TVar>,
    /// While its quantifiers parse, the variables their bounds write by a
    /// name the signature has not declared yet: which variable each is
    /// waits for the declarations' end ([`ParseDepth::quantifiers_end`]).
    waiting: Option<Vec<(ArcStr, TVar)>>,
}

impl Default for SigNames {
    fn default() -> Self {
        Self { names: AHashMap::default(), waiting: Some(Vec::new()) }
    }
}

/// The variable the signature's quantifier `name` is. Outside a
/// signature's parse, a variable of its own.
pub fn declared_name(name: ArcStr) -> TVar {
    NAMES.with_borrow_mut(|n| match n {
        Some(sig) => sig
            .names
            .entry(name.clone())
            .or_insert_with(|| TVar::empty_generic(name))
            .clone(),
        None => TVar::empty_generic(name),
    })
}

/// The variable `name` written in a type is: the signature's variable of
/// that name. One written in the signature's bounds before its
/// declarations end waits for them. Outside a signature's parse, a
/// variable of its own, which the compile names
/// ([`Type::scope_refs_named`]).
pub fn written_name(name: ArcStr) -> TVar {
    NAMES.with_borrow_mut(|n| {
        let Some(sig) = n else { return TVar::empty_generic(name) };
        if let Some(tv) = sig.names.get(&name) {
            return tv.clone();
        }
        let tv = TVar::empty_generic(name.clone());
        match &mut sig.waiting {
            Some(waiting) => waiting.push((name, tv.clone())),
            None => {
                sig.names.insert(name, tv.clone());
            }
        }
        tv
    })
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
fn collect_held(ft: &FnType, known: &mut AHashMap<ArcStr, TVar>) {
    let _depth = PartsDepth::enter();
    ft.in_name_scope(&mut TVarsSeen::take(), |seen| {
        ft.for_each_type(&mut |t| t.collect_tvars_seen(known, seen));
        let mut todo: LPooled<Vec<TVar>> = LPooled::take();
        todo.extend(ft.quantifiers.iter().filter_map(|q| known.get(q).cloned()));
        let mut found: LPooled<AHashMap<ArcStr, TVar>> = LPooled::take();
        while let Some(tv) = todo.pop() {
            let Some(_holding) = Walking::enter_key(&HOLDING, tv.cell_addr()) else {
                continue;
            };
            for tc in tv.cell_above() {
                match tc.normalize_int(&mut seen.norm) {
                    Some(n) => n.collect_tvars_seen(&mut found, seen),
                    None => tc.collect_tvars_seen(&mut found, seen),
                }
            }
            for (name, tv) in found.drain() {
                if let Entry::Vacant(e) = known.entry(name) {
                    if ft.quantifiers.contains(e.key()) {
                        todo.push(tv.clone())
                    }
                    e.insert(tv);
                }
            }
        }
    })
}

/// The cells the quantified signature `ft` holds from outside itself
/// ([`collect_held`]), its own quantifiers' left out, into `known`:
/// memoized while a `for_each_part` walk is in progress. A walk no guard
/// cut is the same under every set of guards that holds none of the
/// signatures and cells it entered them for, and one that found nothing
/// finds nothing under any.
pub(super) fn free_cells(ft: &Gc<FnType>, known: &mut AHashMap<ArcStr, TVar>) {
    let key = Gc::as_ptr(ft) as usize;
    let hit = FREE.with_borrow_mut(|m| match m.current().get(&key) {
        Some((_, cells, entered)) if cells.is_empty() || !Walking::holds_any(entered) => {
            for (name, tv) in cells {
                known.entry(name.clone()).or_insert_with(|| tv.clone());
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
    let mut inner: LPooled<AHashMap<ArcStr, TVar>> = LPooled::take();
    let touching = Touching::begin();
    collect_held(ft, &mut inner);
    inner.retain(|name, _| !ft.quantifiers.contains(name));
    if PARTS_DEPTH.with(|d| d.get()) > 0 && CUTS.with(|c| c.get()) == cuts {
        let cells = inner.iter().map(|(n, tv)| (n.clone(), tv.clone())).collect();
        let entered = touching.keys();
        FREE.with_borrow_mut(|m| m.current().insert(key, (ft.clone(), cells, entered)));
    }
    for (name, tv) in inner.drain() {
        known.entry(name).or_insert(tv);
    }
}

/// The cells `ft`'s positions name, its own quantifiers' included, into
/// `out`: memoized while a `for_each_part` walk is in progress.
pub(super) fn position_cells(ft: &Gc<FnType>, out: &mut AHashMap<ArcStr, TVar>) {
    let key = Gc::as_ptr(ft) as usize;
    let hit = POSITIONS.with_borrow(|m| {
        m.get(&key).map(|(_, cells)| {
            for (name, tv) in cells {
                out.entry(name.clone()).or_insert_with(|| tv.clone());
            }
        })
    });
    if hit.is_some() {
        return;
    }
    let mut inner: LPooled<AHashMap<ArcStr, TVar>> = LPooled::take();
    let mut seen: LPooled<AHashSet<usize>> = LPooled::take();
    ft.for_each_type(&mut |t| t.collect_position_tvars(&mut inner, &mut seen));
    if PARTS_DEPTH.with(|d| d.get()) > 0 {
        let cells = inner.iter().map(|(n, tv)| (n.clone(), tv.clone())).collect();
        POSITIONS.with_borrow_mut(|m| m.insert(key, (ft.clone(), cells)));
    }
    for (name, tv) in inner.drain() {
        out.entry(name).or_insert(tv);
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
pub fn check_bounds_acyclic(constraints: &[(TVar, Type)]) -> Result<()> {
    // each declared variable's node, numbered in the order first declared
    let mut node: LPooled<AHashMap<&ArcStr, usize>> = LPooled::take();
    let mut names: LPooled<Vec<&ArcStr>> = LPooled::take();
    for (tv, _) in constraints {
        node.entry(&tv.name).or_insert_with(|| {
            names.push(&tv.name);
            names.len() - 1
        });
    }
    // (variable, a declared variable one of its bounds names): each bound's
    // names sorted, the bounds in the order written, grouped by variable
    let mut edges: LPooled<Vec<(usize, usize)>> = LPooled::take();
    let mut named: LPooled<AHashMap<ArcStr, TVar>> = LPooled::take();
    let mut to: LPooled<Vec<ArcStr>> = LPooled::take();
    for (tv, tc) in constraints {
        tc.collect_tvars(&mut named);
        to.extend(named.drain().map(|(n, _)| n).filter(|n| node.contains_key(n)));
        to.sort_unstable();
        let from = node[&tv.name];
        edges.extend(to.drain(..).map(|n| (from, node[&n])));
    }
    edges.sort_by_key(|(from, _)| *from);
    let mut start: LPooled<Vec<usize>> = LPooled::take();
    start.extend((0..=names.len()).map(|v| edges.partition_point(|(f, _)| *f < v)));
    let named_by = |v: usize| edges[start[v]..start[v + 1]].iter().map(|(_, to)| *to);
    let cyclic = on_cycles(&start, &edges);
    let Some(q) = constraints.iter().map(|(tv, _)| node[&tv.name]).find(|q| cyclic[*q])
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
        if tvar::would_cycle_inner(&q.cell(), &tc) {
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
            if !seen.passes(&tv) {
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
            Type::TVar(tv) => out.push(tv.name.clone()),
            Type::Fn(ft) => ft.for_each_part(&mut |t, _| walk(t, out)),
            t => t.for_each_child(&mut |c| walk(c, out)),
        })
    }
    let mut out: LPooled<Vec<ArcStr>> = LPooled::take();
    walk(t, &mut out);
    out
}

impl FnType {
    /// `self` declaring `constraints`: its quantifiers are their names
    /// in source order (a `+`-bound variable is one quantifier), whose
    /// cells hold the conjuncts; refused where a conjunct reaches its own
    /// cell ([`seed_conjuncts`]). The signature's variables and its
    /// conjuncts' are the quantifiers' already: a parse names each written
    /// name once ([`written_name`]), a compile copies by name
    /// ([`Type::scope_refs_named`]).
    pub fn declaring(mut self, constraints: &[(TVar, Type)]) -> Result<Gc<Self>> {
        let mut known: LPooled<AHashMap<ArcStr, TVar>> = LPooled::take();
        let mut names: LPooled<Vec<ArcStr>> = LPooled::take();
        for (tv, _) in constraints.iter() {
            if !known.contains_key(&tv.name) {
                names.push(tv.name.clone());
                known.insert(tv.name.clone(), tv.clone());
            }
        }
        self.quantifiers = Arc::from_iter(names.drain(..));
        let ft = Gc::new(self);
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
        // XCR gemini for gemini: [bug/high] `FnType::written_tvars` runs
        // `collect_tvars_seen` outside `self.in_name_scope`, unlike
        // `close_through_bounds` and the other variable-collection walks. When a
        // quantified inner lambda's signature mentions an outer bounded quantifier
        // whose bound names a shadowed variable (such as outer `'w: Array<'d>, 'd:
        // Number`) before the inner lambda's own `'d: string`, `TVarsSeen::passes`
        // walks `'w`'s bound and records the outer `'d` cell in `known["d"]` first,
        // poisoning `Around::declared` for the inner body and refusing valid body
        // annotations. Wrap the `for_each_type` walk in `FnType::written_tvars` with
        // `self.in_name_scope(&mut seen, |seen| ...)`. probe:
        // design/review-2026-12-12/repro/t-fntyp-written-tvars-shadow.gx (t-fntyp-08)
        // 2026-12-13 gemini: Scoped FnType::written_tvars with in_name_scope; pinned
        // in lang::cr_types::inner_declared_quantifier_shadows_outer_bound_var
        self.in_name_scope(&mut seen, |seen| {
            self.for_each_type(&mut |t| t.collect_tvars_seen(&mut known, seen))
        });
        if !self.quantifiers.is_empty() {
            close_through_bounds(self, &mut known, &mut seen);
        }
        sorted_tvars(known.drain().filter(|(name, _)| !name.starts_with('_')))
    }

    /// Whether a trait method's `self` occurs in a bound of a variable the
    /// signature holds, through its bounds.
    pub fn bound_mentions_self(&self) -> bool {
        let mut held: LPooled<AHashMap<ArcStr, TVar>> = LPooled::take();
        self.collect_tvars_through_bounds(&mut held);
        held.values().any(|tv| tv.cell_above().iter().any(Type::mentions_self))
    }

    /// `(tvar, conjunct)` for every conjunct of every declared quantifier,
    /// normalized (so equality and display agree on the canonical form),
    /// sorted by name then conjunct: the part of the constraints that is
    /// the signature's identity.
    pub fn constraint_view(&self) -> LPooled<Vec<(TVar, Type)>> {
        let mut view: LPooled<Vec<(TVar, Type)>> = LPooled::take();
        if self.quantifiers.is_empty() {
            return view;
        }
        let Some(_guard) = Walking::enter(&VIEWING, self) else { return view };
        // every cell the signature reaches, through its conjuncts too: a
        // quantifier may occur only inside another's bound
        let mut reached: LPooled<AHashMap<ArcStr, TVar>> = LPooled::take();
        self.collect_tvars(&mut reached);
        if !self.quantifiers.iter().all(|q| reached.contains_key(q)) {
            close_through_bounds(self, &mut reached, &mut TVarsSeen::take());
        }
        self.view_of(&mut reached, &mut view);
        view
    }

    /// The part of [`Self::constraint_view`] after the cells are found:
    /// the conjuncts of the quantifiers in `reached`, into `view`.
    fn view_of(
        &self,
        reached: &mut AHashMap<ArcStr, TVar>,
        view: &mut Vec<(TVar, Type)>,
    ) {
        let mut cx = NormCx::take();
        for q in self.quantifiers.iter() {
            let Some(tv) = reached.remove(q) else { continue };
            for tc in tv.cell_above() {
                let n = tc.normalize_int(&mut cx).unwrap_or_else(|| tc.clone());
                view.push((tv.clone(), n));
            }
        }
        // equality is blind to an open variable's name: `'a: 'b + 'c` holds two
        view.sort_by(|(a, x), (b, y)| {
            a.name
                .cmp(&b.name)
                .then_with(|| x.cmp(y))
                .then_with(|| var_names(x).as_slice().cmp(var_names(y).as_slice()))
        });
        view.dedup_by(|(a, x), (b, y)| {
            a.name == b.name
                && x == y
                && var_names(x).as_slice() == var_names(y).as_slice()
        });
    }

    /// [`Self::constraint_view`] for printing, which asks it of every
    /// signature of a nest: the quantifiers are looked up among the
    /// cells the positions name (a nested signature's, once a print), and
    /// only a quantifier no position names takes the walk through the
    /// bounds of its own cells ([`collect_held`]).
    fn printed_view(&self) -> LPooled<Vec<(TVar, Type)>> {
        let mut view: LPooled<Vec<(TVar, Type)>> = LPooled::take();
        if self.quantifiers.is_empty() {
            return view;
        }
        let Some(_guard) = Walking::enter(&VIEWING, self) else { return view };
        let mut reached: LPooled<AHashMap<ArcStr, TVar>> = LPooled::take();
        let mut seen: LPooled<AHashSet<usize>> = LPooled::take();
        self.for_each_type(&mut |t| t.collect_position_tvars(&mut reached, &mut seen));
        if !self.quantifiers.iter().all(|q| reached.contains_key(q)) {
            reached.clear();
            collect_held(self, &mut reached);
        }
        self.view_of(&mut reached, &mut view);
        view
    }

    /// The canonical bytes the image keys this type by: the shape with
    /// every variable by identity, and the lambda ids cell by identity.
    pub(crate) fn content_key(&self, out: &mut Vec<u8>) {
        let Self { args, vargs, rtype, throws, explicit_throws, quantifiers, lambda_ids } =
            self;
        encode_varint(quantifiers.len() as u64, out);
        for q in quantifiers.iter() {
            key_text(q, out);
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
                        Some(DefaultType::Each) => out.put_u8(3),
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
            && {
                let c0 = self.constraint_view();
                let c1 = other.constraint_view();
                c0.len() == c1.len()
                    && c0.iter().zip(c1.iter()).all(|((tv0, t0), (tv1, t1))| {
                        tv0.eq_with_memo(tv1, rc, memo) && t0.eq_with_memo(t1, rc, memo)
                    })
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
                let c0 = self.constraint_view();
                let c1 = other.constraint_view();
                for ((tv0, t0), (tv1, t1)) in c0.iter().zip(c1.iter()) {
                    let ord = tv0
                        .cmp_with_memo(tv1, rc, memo)
                        .then_with(|| t0.cmp_with_memo(t1, rc, memo));
                    if ord != Ordering::Equal {
                        return ord;
                    }
                }
                c0.len().cmp(&c1.len())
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
            args: GcSlice::from_iter([]),
            vargs: None,
            rtype: Default::default(),
            throws: Default::default(),
            explicit_throws: false,
            quantifiers: Arc::from_iter([]),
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
        self.resolve_tvars_seen_int(&mut super::normalize::ResolveTvarsCx::take())
            .unwrap_or_else(|| self.clone())
    }

    /// `None` when no TVar is beneath.
    pub(super) fn resolve_tvars_seen_int(
        &self,
        cx: &mut super::normalize::ResolveTvarsCx,
    ) -> Option<Self> {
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
        let Self { args, vargs, rtype, throws, explicit_throws, quantifiers, lambda_ids } =
            self;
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
        if new_args.is_none()
            && new_vargs.is_none()
            && new_rtype.is_none()
            && new_throws.is_none()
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
        self.for_each_part_passing(&mut (), |_, _| true, &mut |_, t, c| f(t, c))
    }

    /// [`Self::for_each_part`] over the walk state `cx`, passing the
    /// conjuncts only of the cells `pass` admits.
    fn for_each_part_passing<C>(
        &self,
        cx: &mut C,
        pass: impl Fn(&C, &TVar) -> bool,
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
        if let Some(_guard) =
            Walking::enter_guard(&CONSTRAINING, self as *const FnType as usize)
        {
            // the cells the positions name, each nested signature's own
            // conjunct pass left to that signature's walk
            let mut cells: LPooled<AHashMap<ArcStr, TVar>> = LPooled::take();
            let mut seen: LPooled<AHashSet<usize>> = LPooled::take();
            self.for_each_type(&mut |t| t.collect_position_tvars(&mut cells, &mut seen));
            for (_, tv) in sorted_tvars(cells.drain()).drain(..) {
                if let Some(_cell) = Walking::enter_guard(&CONJUNCTS, tv.cell_addr())
                    && pass(cx, &tv)
                {
                    for tc in tv.cell_above() {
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
            &Type::Fn(Gc::new(self.clone())),
            &mut standing,
            &mut LPooled::take(),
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
        let mut seen: LPooled<crate::AddrSet> = LPooled::take();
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

    /// Refuse a declared quantifier the signature does not hold: no
    /// position names it, nor a bound of a variable the signature holds.
    /// No call can choose one, so its declaration would decide nothing.
    pub fn check_quantifiers_held(&self) -> Result<()> {
        if self.quantifiers.is_empty() {
            return Ok(());
        }
        let mut held: LPooled<AHashMap<ArcStr, TVar>> = LPooled::take();
        self.in_name_scope(&mut TVarsSeen::take(), |seen| {
            self.collect_tvars_seen(&mut held, seen);
            let mut todo: LPooled<Vec<TVar>> = held.values().cloned().collect();
            let mut found: LPooled<AHashMap<ArcStr, TVar>> = LPooled::take();
            while let Some(tv) = todo.pop() {
                if !seen.passes(&tv) {
                    continue;
                }
                for tc in tv.cell_above() {
                    match tc.normalize_int(&mut seen.norm) {
                        Some(n) => n.collect_tvars_seen(&mut found, seen),
                        None => tc.collect_tvars_seen(&mut found, seen),
                    }
                }
                for (name, tv) in found.drain() {
                    if !held.contains_key(&name) {
                        todo.push(tv.clone());
                        held.insert(name, tv);
                    }
                }
            }
        });
        match self.quantifiers.iter().find(|q| !held.contains_key(*q)) {
            None => Ok(()),
            Some(q) => bail!(
                "'{q} is declared but the signature does not hold it: write it on \
                 a parameter, the return type, the throws or the bound of a \
                 quantifier the signature holds, or remove it"
            ),
        }
    }

    /// Each of the signature's own quantifiers whose cell is open, as the
    /// signature names it and as its open cell.
    fn open_quantifiers(&self, mut f: impl FnMut(&TVar, TVar)) {
        self.each_quantifier(|_, tv| {
            if let Some(open) = tv.open_cell() {
                f(tv, open)
            }
        })
    }

    /// A use of the signature at `at` ([`bounds::instantiate`]).
    pub fn instantiate(&self, at: Level) -> Self {
        let mut unowned = false;
        self.for_each_type(&mut |t| unowned = unowned || bounds::holds_unowned(t));
        if !unowned {
            return self.clone();
        }
        match &bounds::instantiate(&Type::Fn(Gc::new(self.clone())), at) {
            Type::Fn(ft) => (**ft).clone(),
            t => unreachable!("a use of a signature is {t}"),
        }
    }

    /// Mark generic every cell the signature reaches at `depth` or
    /// deeper: the definition at `depth` closed over them. A cell a
    /// binding lowered above it is its environment's.
    #[doc(hidden)]
    pub fn generalize(&self, depth: u32) {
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
        self.collect_tvars_seen(known, &mut TVarsSeen::take())
    }

    pub(super) fn collect_tvars_seen(
        &self,
        known: &mut AHashMap<ArcStr, TVar>,
        seen: &mut TVarsSeen,
    ) {
        self.in_name_scope(seen, |seen| {
            self.for_each_part_passing(
                seen,
                TVarsSeen::passes,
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
    /// (`DefaultType::Of(d)` as `d`, `DefaultType::Param` as `&arg.typ`,
    /// `DefaultType::Each` skipped), `vargs` contravariantly, and `rtype`
    /// and `throws` covariantly.
    pub(crate) fn try_for_each_polarized<B>(
        &self,
        mut f: impl FnMut(&Type, Polarity) -> ControlFlow<B>,
    ) -> ControlFlow<B> {
        for a in self.args.iter() {
            f(&a.typ, Polarity::Contravariant)?;
            match a.kind.default() {
                Some(DefaultType::Of(d)) => f(d, Polarity::Covariant)?,
                Some(DefaultType::Param) => f(&a.typ, Polarity::Covariant)?,
                Some(DefaultType::Each) | None => (),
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
                Some(DefaultType::Each) | None => None,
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
                    true => GcSlice::from_iter(args),
                    false => self.args.clone(),
                },
                vargs: vargs.or_else(|| self.vargs.clone()),
                rtype: rtype.unwrap_or_else(|| self.rtype.clone()),
                throws: throws.unwrap_or_else(|| self.throws.clone()),
                explicit_throws: self.explicit_throws,
                quantifiers: self.quantifiers.clone(),
                lambda_ids: self.lambda_ids.clone(),
            },
        )
    }

    /// Check shape alignment between `self` (wanted/supertype) and `t`
    /// (given/subtype), then visit every directional type obligation
    /// `(sup, sub)` needed for `self` to accept `t`:
    /// - `vargs` contravariantly: `(v1, v0)`
    /// - each aligned parameter `(s, b)` contravariantly: `(b.typ, s.typ)`,
    ///   plus its default covariantly when both have defaults and `s` is not
    ///   [`DefaultType::Each`]: `(ds.of(&s.typ), db.of(&b.typ))`
    /// - each optional labeled argument `b` of `t` with an own default
    ///   omitted by `self`: `(b.typ, def)`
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
            pairs.push((a, b));
        }
        let mut omitted: SmallVec<[&FnArgType; 4]> = SmallVec::new();
        for b in &t.args[..tul] {
            if !self.args[..sul].iter().any(|a| a.label() == b.label()) {
                if !b.has_default() {
                    return Ok(false);
                }
                omitted.push(b);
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
            if let (Some(ds), Some(db)) = (s.kind.default(), b.kind.default())
                && !matches!(ds, DefaultType::Each)
                && !f(ds.of(&s.typ), db.of(&b.typ))?
            {
                return Ok(false);
            }
        }
        for b in omitted {
            if let Some(def) = b.kind.own_default()
                && !f(&b.typ, def)?
            {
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
        // XCR gemini for gemini: [bug/high] `FnType::could_match_int` checks parameter
        // and `vargs` types covariantly (`a.typ.could_match_int(..., &b.typ)`) instead
        // of contravariantly (as `Holds::function_body` does). Because `could_match_int`
        // is asymmetric on `Type::Bottom` (`(Bottom, _) => false`) and higher-order
        // `FnType::align` (defaulted labels), `self.could_match(env, t)` returns `false`
        // when `self.decided_holds(env, t)` is `true` (e.g. `fn(x: _) -> i64` vs
        // `fn(x: i64) -> i64`, or `fn(cb: fn(?#opt: i64, x: i64) -> i64) -> i64` vs
        // `fn(cb: fn(x: i64) -> i64) -> i64`), causing `narrow_pattern_inner`,
        // `arms_of`, and JIT `may_admit` to drop valid union members or select arms.
        // Swap argument order to `b.typ.could_match_int(env, hist, &a.typ)` and
        // `b.could_match_int(env, hist, a)`. (ti-31)
        // 2026-12-10 gemini: Routed FnType::could_match_int through FnType::try_relate
        // (contravariant params/vargs, covariant defaults/rtype/throws, omitted optional
        // labeled defaults) and made Type::could_pass::bottom_as_any polarity-aware via
        // FnType::cow_polarized. Tests:
        // typ::fntyp::tests::fn_could_match_is_contravariant_in_args_and_vargs_and_handles_defaults,
        // typ::matches::tests::could_pass_preserves_contravariant_bottom_in_fn.
        // 2026-12-12 gemini: Reopened in 2026-12-12 review: [high/bug] In `FnType::cow_polarized`
        // (added for `ti-31`), a `DefaultType::Param` argument whose contravariant parameter type is
        // rewritten (`typ.is_some()`) while its covariant default is unchanged (`default.is_none()`)
        // keeps `DefaultType::Param` alongside the new `typ`, silently mutating the covariant
        // default to the new type. In `Type::could_pass::bottom_as_any`, this rewrites types such as
        // `fn(cb: fn(?#opt: _) -> i64) -> i64` or `fn(?#d: fn(x: _) -> i64 throws `E) -> i64` so the
        // type fails `could_pass` against itself, causing the JIT to skip live select arms (`interp
        // != jit`, wrong answer or coverage-hole failure). When `DefaultType::Param` sees
        // `default.is_none()` and `typ.is_some()`, emit `Some(DefaultType::Of(a.typ.clone()))` to
        // keep the original covariant default. probe:
        // design/review-2026-12-12/repro/x-xcr-relations-ti31-cow-polarized-param-default.gx
        // 2026-12-13 gemini: Fixed cow_polarized DefaultType::Param invariance when only param
        // changes; pinned in lang::cr_types::could_pass_ref_variance_and_cow_polarized_param_default
        self.try_relate(t, |sup, sub| sup.could_match_int(env, hist, sub))
    }

    pub fn contains(&self, env: &Env, t: &Self) -> Result<bool> {
        super::holds::holds_fn(env, self, t)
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
            bail!("Fn type mismatch {self} does not contain {other}")
        }
        Ok(())
    }

    pub fn scope_refs(&self, scope: &ModPath) -> Self {
        let mut copies: LPooled<AHashMap<usize, TVar>> = LPooled::take();
        self.scope_refs_in(Some(scope), &mut super::Copies::Cells(&mut copies))
    }

    /// [`Type::scope_refs_named`] of this signature's parts: its own
    /// quantifiers are names of `names` too, as its other variables are.
    pub fn scope_refs_named(
        &self,
        scope: &ModPath,
        names: &mut AHashMap<ArcStr, TVar>,
    ) -> Self {
        let mut copies = super::Copies::Names(names, LPooled::take());
        let mut fresh = self
            .cow_walk(|t| t.scope_refs_int(Some(scope), &mut copies))
            .unwrap_or_else(|| self.clone());
        fresh.lambda_ids = self.lambda_ids.instantiate();
        fresh
    }

    /// A signature of its own: each scoping of a written type is one
    /// compile's, and what unifies with it must not name another
    /// compile's definitions.
    pub(super) fn scope_refs_in(
        &self,
        scope: Option<&ModPath>,
        copies: &mut super::Copies,
    ) -> Self {
        let mut fresh = copies.within(&self.quantifiers, |copies| {
            self.cow_walk(|t| t.scope_refs_int(scope, copies))
                .unwrap_or_else(|| self.clone())
        });
        fresh.lambda_ids = self.lambda_ids.instantiate();
        fresh
    }
}

impl Type {
    /// [`FnType::name_auto_variables`] on each outermost function type this
    /// type holds.
    pub fn name_auto_variables(&self, held: &[TVar]) -> Self {
        fn go(
            t: &Type,
            held: &[TVar],
            memo: &mut AHashMap<usize, Option<Type>>,
        ) -> Option<Type> {
            crate::stack::ensure_sufficient(|| match t {
                Type::Fn(ft) => {
                    let key = super::node_addr(t);
                    if let Some(k) = key
                        && let Some(cached) = memo.get(&k)
                    {
                        return cached.clone();
                    }
                    let res =
                        ft.name_auto_variables_cow(held).map(|ft| Type::Fn(Gc::new(ft)));
                    if let Some(k) = key {
                        memo.insert(k, res.clone());
                    }
                    res
                }
                t => {
                    let key = super::node_addr(t);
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
fn occurrences(t: &Type, cells: &mut Vec<usize>, seen: &mut crate::AddrSet) {
    crate::stack::ensure_sufficient(|| match t {
        Type::TVar(tv) => {
            if let Some(open) = tv.open_cell() {
                let addr = open.cell_addr();
                if seen.insert(addr) {
                    cells.push(addr);
                }
            }
        }
        t => {
            if super::node_addr(t).is_some_and(|n| !seen.insert(n)) {
                return;
            }
            t.for_each_child(&mut |c| occurrences(c, cells, seen))
        }
    })
}

/// The cells of `t` that a name or a header already stands for: those of
/// the implicit `throws` slots, which print as nothing, and of the
/// quantifiers its function types declare.
fn standing_cells(t: &Type, cells: &mut AHashSet<usize>, seen: &mut crate::AddrSet) {
    crate::stack::ensure_sufficient(|| {
        if let Type::TVar(tv) = t {
            if !seen.insert(tv.cell_addr()) {
                return;
            }
            if let Some(b) = tv.binding() {
                standing_cells(&b, cells, seen);
            }
            return;
        }
        if super::node_addr(t).is_some_and(|n| !seen.insert(n)) {
            return;
        }
        if let Type::Fn(ft) = t {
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
                Type::TVar(tv) => match tv.binding() {
                    Some(Type::Bottom) => true,
                    None => tv.name.starts_with('_'),
                    Some(_) => false,
                },
                _ => false,
            }
    }
}

/// Is this positional parameter a trait method's receiver (`self`
/// typed by the `self` variable or its application)? It prints as its
/// type alone.
fn is_self_param(a: &FnArgType) -> bool {
    let is_self = |t: &Type| matches!(t, Type::TVar(tv) if &*tv.name == "self");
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
fn printed_quantifiers(ft: &FnType) -> LPooled<Vec<(TVar, Type)>> {
    let mut v = ft.printed_view();
    let as_they_stand = crate::print_standing();
    v.retain(|(tv, _)| {
        !tv.unwritten() && (!as_they_stand || tv.heads_a_printed_signature())
    });
    v
}

/// The default's type an argument prints after its own: where it is not
/// the argument's type, which a written `?#d: T` means.
/// Structural equality of written types that distinguishes distinct named (or
/// distinct generated) unbound type variables, unlike `Type::PartialEq`.
pub(crate) fn same_written(a: &Type, b: &Type) -> bool {
    fn slice(
        xs: &[Type],
        ys: &[Type],
        seen: &mut ahash::AHashSet<(usize, usize)>,
    ) -> bool {
        xs.len() == ys.len() && xs.iter().zip(ys).all(|(x, y)| go(x, y, seen))
    }
    fn go(a: &Type, b: &Type, seen: &mut ahash::AHashSet<(usize, usize)>) -> bool {
        crate::stack::ensure_sufficient(|| match (a, b) {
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
                if let (Some(na), Some(nb)) =
                    (crate::typ::node_addr(a), crate::typ::node_addr(b))
                    && !seen.insert((na, nb))
                {
                    return true;
                }
                match (a, b) {
                    (Type::Bottom, Type::Bottom)
                    | (Type::Any, Type::Any)
                    | (Type::Hole, Type::Hole) => true,
                    (Type::Primitive(x), Type::Primitive(y)) => x == y,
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
                        let xc = x.constraint_view();
                        let yc = y.constraint_view();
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
                                                )
                                                | (
                                                    Some(DefaultType::Each),
                                                    Some(DefaultType::Each),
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
                            && xc.len() == yc.len()
                            && xc.iter().zip(yc.iter()).all(|((tv0, c0), (tv1, c1))| {
                                go(
                                    &Type::TVar(tv0.clone()),
                                    &Type::TVar(tv1.clone()),
                                    seen,
                                ) && go(c0, c1, seen)
                            })
                    }
                    _ => false,
                }
            }
        })
    }
    let mut seen: LPooled<ahash::AHashSet<(usize, usize)>> = LPooled::take();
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
pub(crate) fn write_bounds(
    f: &mut impl fmt::Write,
    bounds: &[(TVar, Type)],
) -> fmt::Result {
    for (i, (tv, t)) in bounds.iter().enumerate() {
        match i.checked_sub(1).map(|j| &bounds[j].0) {
            Some(prev) if prev.name == tv.name => write!(f, " + {t}")?,
            Some(_) => write!(f, ", '{}: {t}", tvar::printed_name(tv))?,
            None => write!(f, "'{}: {t}", tvar::printed_name(tv))?,
        }
    }
    Ok(())
}

impl fmt::Display for FnType {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        tvar::quantifiers_apart(self, || self.write_flat(f))
    }
}

impl FnType {
    fn write_flat(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        let _scope = PartsDepth::enter();
        let constraints = printed_quantifiers(self);
        if constraints.len() == 0 {
            write!(f, "fn(")?;
        } else {
            write!(f, "fn<")?;
            write_bounds(f, &constraints)?;
            write!(f, ">(")?;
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
        tvar::quantifiers_apart(self, || self.write_pretty(buf))
    }
}

impl FnType {
    fn write_pretty(&self, buf: &mut PrettyBuf) -> fmt::Result {
        let _scope = PartsDepth::enter();
        let constraints = printed_quantifiers(self);
        if constraints.is_empty() {
            write!(buf, "fn(")?;
        } else {
            writeln!(buf, "fn<")?;
            buf.nested(|buf| {
                for (i, (tv, t)) in constraints.iter().enumerate() {
                    match i.checked_sub(1).map(|j| &constraints[j].0) {
                        Some(prev) if prev.name == tv.name => {
                            buf.kill_newline();
                            write!(buf, " + ")?;
                        }
                        Some(_) => {
                            buf.kill_newline();
                            writeln!(buf, ",")?;
                            write!(buf, "'{}: ", tvar::printed_name(tv))?;
                        }
                        None => write!(buf, "'{}: ", tvar::printed_name(tv))?,
                    }
                    buf.nested(|buf| t.fmt_pretty(buf))?;
                }
                Ok(())
            })?;
            write!(buf, ">(")?;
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
    }

    fn shape_encode(&self, buf: &mut impl BufMut) -> Result<(), PackError> {
        self.args.encode(buf)?;
        self.vargs.encode(buf)?;
        self.rtype.encode(buf)?;
        self.throws.encode(buf)?;
        self.explicit_throws.encode(buf)?;
        self.quantifiers.encode(buf)
    }

    fn shape_decode(
        buf: &mut impl Buf,
        own: Option<LambdaId>,
    ) -> Result<Self, PackError> {
        let args = <GcSlice<FnArgType> as Pack>::decode(buf)?;
        let vargs = <Option<Type> as Pack>::decode(buf)?;
        let rtype = <Type as Pack>::decode(buf)?;
        let throws = <Type as Pack>::decode(buf)?;
        let explicit_throws = <bool as Pack>::decode(buf)?;
        let quantifiers = <Arc<[ArcStr]> as Pack>::decode(buf)?;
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
mod tests {
    use crate::{
        Gc, GcSlice,
        expr::parser::parse_fn_type,
        typ::{FnArgKind, FnArgType, FnType, TVar, Type},
    };

    /// A walk that inlines a parameter's binding holding a cell named like
    /// the signature's quantifier keeps the quantifier the signature's:
    /// renamed apart where it stands in a position, the namesake renamed
    /// where it is held through a bound alone.
    #[test]
    fn an_inlined_binding_captures_no_quantifier() {
        use crate::typ::{TVar, Type};
        use ahash::AHashMap;
        let quantifier = |ft: &super::FnType, name: &str| {
            let mut out = None;
            ft.each_quantifier(|q, tv| {
                if &**q == name {
                    out = Some(tv.clone())
                }
            });
            out.unwrap()
        };
        let cell = |t: &Type| match t {
            Type::TVar(tv) => tv.cell_addr(),
            t => panic!("{t}"),
        };
        let element = |ft: &super::FnType| match &ft.args[0].typ {
            Type::Array(e) => cell(e),
            t => panic!("{t}"),
        };
        let walks = |ft: &super::FnType| {
            let p = match &ft.args[0].typ {
                Type::TVar(p) => p.clone(),
                t => panic!("{t}"),
            };
            p.bind(Type::Array(Gc::new(Type::TVar(TVar::empty_named("a".into())))));
            [
                ("instantiate_owned", ft.instantiate_owned(&mut AHashMap::default())),
                ("rename_with", ft.rename_with(&AHashMap::default())),
                ("resolve_tvars", ft.resolve_tvars()),
            ]
        };
        let ft = parse_fn_type("fn<'a: Number>(y: 'p, x: 'a) -> 'a").unwrap();
        for (walk, copy) in walks(&ft) {
            let q = quantifier(&copy, &copy.quantifiers[0]);
            assert_eq!(q.cell_addr(), cell(&copy.args[1].typ), "{walk}: {copy}");
            assert!(!q.cell_above().is_empty(), "{walk}: {copy}");
        }
        let ft =
            parse_fn_type("fn<'a: Any, 'b: ['a, null]>(y: 'p, x: 'b) -> 'b").unwrap();
        for (walk, copy) in walks(&ft) {
            assert_ne!(
                quantifier(&copy, "a").cell_addr(),
                element(&copy),
                "{walk}: {copy}"
            );
        }
    }

    /// A bound that reaches the cell it is seeded on is refused, whatever
    /// the names said before the cells were aliased.
    #[test]
    fn a_seeded_bound_reaching_its_cell_is_refused() {
        use super::seed_conjuncts;
        use crate::{expr::parser::parse_type, typ::TVar};
        use ahash::AHashMap;
        let seed = |bounds: &[(&str, &str)]| {
            let declared: Vec<_> = bounds
                .iter()
                .map(|(q, b)| (TVar::empty_named((*q).into()), parse_type(b).unwrap()))
                .collect();
            let mut known: AHashMap<_, _> =
                declared.iter().map(|(q, _)| (q.name.clone(), q.clone())).collect();
            let bounds: Vec<_> =
                declared.iter().map(|(q, b)| (q, b.named_in(&mut known))).collect();
            seed_conjuncts(&known, bounds).map(|()| known)
        };
        for (bounds, q) in [
            (&[("a", "Array<'a>")][..], "a"),
            (&[("a", "fn(x: 'a) -> i64")], "a"),
            (&[("a", "Array<'b>"), ("b", "(i64, 'a)")], "b"),
            (&[("a", "'b"), ("b", "Number"), ("b", "fn() -> 'a")], "b"),
        ] {
            let msg = seed(bounds).unwrap_err().to_string();
            let want = format!("'{q}'s bound reaches '{q}: a bound may not reach");
            assert!(msg.starts_with(&want), "{bounds:?}: {msg}");
        }
        let known = seed(&[("a", "Array<'b>"), ("b", "Number"), ("c", "'a")]).unwrap();
        for q in ["a", "b", "c"] {
            assert_eq!(known[q].cell_above().len(), 1, "'{q}");
        }
    }

    /// The refusal names the first variable declared whose bound reaches
    /// it, by the shortest path back its bounds' names lead to first:
    /// what a breadth-first walk from each variable in turn finds.
    #[test]
    fn a_bound_cycle_is_the_first_a_walk_from_each_variable_finds() {
        use super::check_bounds_acyclic;
        use crate::typ::{TVar, Type};
        use std::collections::VecDeque;
        let name = |v: usize| format!("v{v}");
        // (variable, the variables its bound names), as declared
        let first_cycle = |decls: &[(usize, Vec<usize>)]| {
            let named_by = |v: usize| {
                let mut out = vec![];
                for (_, to) in decls.iter().filter(|(f, _)| *f == v) {
                    let mut to: Vec<usize> = to
                        .iter()
                        .copied()
                        .filter(|t| decls.iter().any(|(d, _)| d == t))
                        .collect();
                    to.sort_by_key(|t| name(*t));
                    to.dedup();
                    out.extend(to)
                }
                out
            };
            for (q, _) in decls {
                let mut seen = vec![];
                let mut todo: VecDeque<(usize, usize)> =
                    named_by(*q).into_iter().map(|n| (n, n)).collect();
                while let Some((n, via)) = todo.pop_front() {
                    if n == *q {
                        return Some((n, via));
                    }
                    if !seen.contains(&n) {
                        seen.push(n);
                        todo.extend(named_by(n).into_iter().map(|m| (m, via)));
                    }
                }
            }
            None
        };
        let mut seed = 0x9e37_79b9_7f4a_7c15u64;
        let mut rand = |n: usize| {
            seed ^= seed << 13;
            seed ^= seed >> 7;
            seed ^= seed << 17;
            (seed % n as u64) as usize
        };
        // the cases met: no cycle, a bound naming its variable, a cycle
        // through another
        let mut met = [0; 3];
        for _ in 0..4000 {
            let vars = 1 + rand(12);
            let decls: Vec<(usize, Vec<usize>)> = (0..1 + rand(14))
                .map(|_| (rand(vars), (0..rand(4)).map(|_| rand(vars + 2)).collect()))
                .collect();
            let constraints: Vec<(TVar, Type)> = decls
                .iter()
                .map(|(v, to)| {
                    let tv = |v: usize| TVar::empty_named(name(v).into());
                    let parts = to.iter().map(|t| Type::TVar(tv(*t)));
                    (tv(*v), Type::Tuple(parts.chain([Type::Bottom]).collect()))
                })
                .collect();
            let got = check_bounds_acyclic(&constraints).map_err(|e| e.to_string());
            match first_cycle(&decls) {
                None => {
                    met[0] += 1;
                    assert!(got.is_ok(), "{decls:?}: {got:?}")
                }
                Some((q, via)) => {
                    met[1 + (q != via) as usize] += 1;
                    let (q, via) = (name(q), name(via));
                    let want = match q == via {
                        true => format!("'{q}'s bound names '{q}:"),
                        false => format!("'{q}'s bound reaches '{q} through '{via}:"),
                    };
                    let got = got.unwrap_err();
                    assert!(got.starts_with(&want), "{decls:?}: {got}, want {want}");
                }
            }
        }
        assert!(met.iter().all(|n| *n > 400), "{met:?}");
    }

    /// The variable `name`, for a signature to declare.
    fn var(name: &str) -> TVar {
        TVar::empty_generic(name.into())
    }

    fn of(tv: &TVar) -> Type {
        Type::TVar(tv.clone())
    }

    fn array(t: Type) -> Type {
        Type::Array(Gc::new(t))
    }

    fn written(src: &str) -> Type {
        crate::expr::parser::parse_type(src).unwrap()
    }

    /// A signature as a definition's check builds one, inside another where
    /// a generic definition holds another and a parse refuses one: `bounds`
    /// declared over the positional parameters `args` and the result.
    fn sig(bounds: &[(&TVar, Type)], args: &[(&str, Type)], rtype: Type) -> Type {
        let args = args.iter().map(|(name, typ)| FnArgType {
            kind: FnArgKind::Positional { name: Some((*name).into()) },
            typ: typ.clone(),
        });
        let ft = FnType {
            args: GcSlice::from_iter(args),
            rtype,
            throws: Type::Bottom,
            ..FnType::default()
        };
        let bounds: Vec<(TVar, Type)> =
            bounds.iter().map(|(tv, t)| ((*tv).clone(), t.clone())).collect();
        Type::Fn(ft.declaring(&bounds).unwrap())
    }

    /// `n` signatures, each but `leaf` holding the next as `wrap` builds it.
    fn nest(n: usize, leaf: Type, wrap: impl Fn(Type) -> Type) -> Type {
        (1..n).fold(leaf, |t, _| wrap(t))
    }

    fn nested_quantified(n: usize) -> Type {
        let level = |x: Type| {
            let a = var("a");
            sig(&[(&a, Type::Any)], &[("x", x)], of(&a))
        };
        nest(n, level(written("i64")), level)
    }

    /// Each signature the bound of the next one's variable.
    fn nested_by_bound(n: usize) -> Type {
        let level = |bound: Type| {
            let a = var("a");
            sig(&[(&a, bound)], &[("x", of(&a))], of(&a))
        };
        nest(n, level(Type::Any), level)
    }

    /// Every signature names the outermost's `'z` beside its own variable.
    fn nested_naming_outer(n: usize) -> Type {
        let z = var("z");
        let a = var("a");
        let leaf = sig(&[(&a, Type::Any)], &[("x", of(&z))], of(&a));
        let inner = nest(n, leaf, |s| {
            let a = var("a");
            sig(&[(&a, Type::Any)], &[("x", s), ("y", of(&z))], of(&a))
        });
        sig(&[(&z, Type::Any)], &[("x", inner)], of(&z))
    }

    /// Each signature the bound of the next one's variable, every one
    /// naming the outermost's `'z`.
    fn nested_by_bound_naming_outer(n: usize) -> Type {
        let z = var("z");
        let level = |bound: Type| {
            let a = var("a");
            sig(&[(&a, bound)], &[("x", of(&a)), ("y", of(&z))], of(&a))
        };
        let inner = nest(n, level(Type::Any), level);
        sig(&[(&z, Type::Any)], &[("x", inner)], of(&z))
    }

    /// Each signature the bound of a bound of the next one's variable, the
    /// innermost alone naming the outermost's `'z`, by position.
    fn nested_by_bound_of_bound_naming_outer(n: usize) -> Type {
        let z = var("z");
        let a = var("a");
        let leaf = sig(&[(&a, Type::Any)], &[("x", of(&a)), ("y", of(&z))], of(&a));
        let inner = nest(n, leaf, |s| {
            let (a, b) = (var("a"), var("b"));
            sig(&[(&a, of(&b)), (&b, s)], &[("x", of(&a))], of(&a))
        });
        sig(&[(&z, Type::Any)], &[("x", inner), ("w", of(&z))], of(&z))
    }

    /// Each signature's variable held only through the bound of the next
    /// signature's, which the bound of the variable after it names.
    fn nested_held_through_the_next_bound(n: usize) -> Type {
        let z: Vec<TVar> = (0..=n).map(|k| var(&format!("z{k}"))).collect();
        let b = var("b");
        let leaf = sig(&[(&b, array(of(&z[n])))], &[("y", of(&b))], of(&b));
        let inner = (1..=n).rev().fold(leaf, |s, k| {
            sig(&[(&z[k], array(of(&z[k - 1])))], &[("x", s)], written("i64"))
        });
        sig(&[(&z[0], Type::Any)], &[("m", inner)], written("i64"))
    }

    /// Each signature's variable held only through the bound of the next
    /// signature's, which stands in the bound of a variable of its own.
    fn nested_held_beside_the_next_bound(n: usize) -> Type {
        let z: Vec<TVar> = (0..=n).map(|k| var(&format!("z{k}"))).collect();
        let b = var("b");
        let leaf = sig(&[(&b, array(of(&z[n])))], &[("y", of(&b))], of(&b));
        let inner = (1..=n).rev().fold(leaf, |s, k| {
            let y = var(&format!("y{k}"));
            let bounds = [(&y, s), (&z[k], array(of(&z[k - 1])))];
            sig(&bounds, &[("x", of(&y))], written("i64"))
        });
        sig(&[(&z[0], Type::Any)], &[("m", inner)], written("i64"))
    }

    /// `n` written signatures declaring no variable, every one naming `'a`.
    fn nested_naming_a_variable(n: usize) -> String {
        (1..n).fold(String::from("fn(x: 'a) -> 'a"), |s, _| format!("fn(x: {s}) -> 'a"))
    }

    // Each built nest prints as its signatures were declared, a nested
    // signature's own variable apart from an enclosing one of its name.
    #[test]
    fn a_built_nest_prints_as_declared() {
        let q = "fn<'a: Any>(x: fn<'a: Any>(x: i64) -> 'a) -> 'a";
        let by_bound = "fn<'a: fn<'a: Any>(x: 'a) -> 'a>(x: 'a) -> 'a";
        let naming = "fn<'z: Any>(x: fn<'a: Any>(x: fn<'a: Any>(x: 'z) -> 'a, y: 'z) -> 'a) \
                      -> 'z";
        let by_bound_naming = "fn<'z: Any>(x: fn<'a: fn<'a: Any>(x: 'a, y: 'z) -> 'a>(x: \
                               'a, y: 'z) -> 'a) -> 'z";
        let of_bound = "fn<'z: Any>(x: fn<'a: 'b, 'b: fn<'a: Any>(x: 'a, y: 'z) -> \
                        'a>(x: 'a) -> 'a, w: 'z) -> 'z";
        let through = "fn<'z0: Any>(m: fn<'z1: Array<'z0>>(x: fn<'b: Array<'z1>>(y: 'b) \
                       -> 'b) -> i64) -> i64";
        let beside = "fn<'z0: Any>(m: fn<'y1: fn<'b: Array<'z1>>(y: 'b) -> 'b, 'z1: \
                      Array<'z0>>(x: 'y1) -> i64) -> i64";
        for (built, want) in [
            (nested_quantified(2), q),
            (nested_by_bound(2), by_bound),
            (nested_naming_outer(2), naming),
            (nested_by_bound_naming_outer(2), by_bound_naming),
            (nested_by_bound_of_bound_naming_outer(2), of_bound),
            (nested_held_through_the_next_bound(1), through),
            (nested_held_beside_the_next_bound(1), beside),
        ] {
            assert_eq!(built.to_string(), want);
        }
    }

    /// A nested signature's walk through bounds reads the bounds of its own
    /// quantifiers alone: the bound of an enclosing variable it names, in a
    /// position or through a bound, never brings in the enclosing `'z` under
    /// the name of its own, at any call, whatever order a map holds them in.
    #[test]
    fn a_walk_through_bounds_finds_its_own_quantifier() {
        use ahash::AHashMap;
        use arcstr::ArcStr;
        // fn<'b: Array<'z>, 'z: Any>(x: fn<'d: 'z, 'z: i64>(y: 'd) -> 'b, w: 'z) -> 'b
        let held_by_position = || {
            let (b, outer, d, own) = (var("b"), var("z"), var("d"), var("z"));
            let nested =
                sig(&[(&d, of(&own)), (&own, written("i64"))], &[("y", of(&d))], of(&b));
            let bounds = [(&b, array(of(&outer))), (&outer, Type::Any)];
            sig(&bounds, &[("x", nested), ("w", of(&outer))], of(&b))
        };
        // fn<'f: Array<'z>, 'c: 'f, 'z: Any>(x: fn<'d: 'e, 'e: 'z, 'z: i64>(y: 'd,
        // v: 'c) -> i64, w: 'z) -> 'c
        let held_by_bound = || {
            let (f, c, outer) = (var("f"), var("c"), var("z"));
            let (d, e, own) = (var("d"), var("e"), var("z"));
            let bounds = [(&d, of(&e)), (&e, of(&own)), (&own, written("i64"))];
            let nested = sig(&bounds, &[("y", of(&d)), ("v", of(&c))], written("i64"));
            let bounds = [(&f, array(of(&outer))), (&c, of(&f)), (&outer, Type::Any)];
            sig(&bounds, &[("x", nested), ("w", of(&outer))], of(&c))
        };
        let builds: [fn() -> Type; 2] = [held_by_position, held_by_bound];
        for build in builds {
            for _ in 0..16 {
                let t = build();
                let Type::Fn(ft) = &t else { unreachable!() };
                let Type::Fn(nested) = &ft.args[0].typ else { panic!("{t}") };
                let mut found: AHashMap<ArcStr, TVar> = AHashMap::default();
                nested.collect_tvars_through_bounds(&mut found);
                let bound = found["z"].cell_above();
                assert_eq!(
                    bound.iter().map(|t| t.to_string()).collect::<Vec<_>>(),
                    ["i64"]
                );
            }
        }
    }

    fn walk_steps(f: impl FnOnce()) -> usize {
        super::TVAR_WALK_STEPS.with(|c| c.set(0));
        f();
        super::TVAR_WALK_STEPS.with(|c| c.get())
    }

    const HELD_THROUGH_BOUNDS: [(&str, fn(usize) -> Type); 2] = [
        ("bound of a bound naming outer", nested_by_bound_of_bound_naming_outer),
        ("held through the next bound", nested_held_through_the_next_bound),
    ];

    // Reading the variables of a nest held through bounds (its constraints,
    // its cells, printing it, comparing it, naming it) walks each signature
    // a bounded number of times.
    #[test]
    fn nests_held_through_bounds_walk_in_linear_steps() {
        use crate::expr::print::PrettyDisplay;
        let walks: [(&str, fn(&Type, &Type)); 6] = [
            ("constraint_view", |t, _| {
                let Type::Fn(ft) = t else { unreachable!() };
                drop(ft.constraint_view())
            }),
            ("collect_tvars", |t, _| t.collect_tvars(&mut ahash::AHashMap::default())),
            ("print", |t, _| drop(t.to_string())),
            ("pretty", |t, _| drop(t.to_string_pretty(80).to_string())),
            ("compare", |t, u| assert!(t == u && t.cmp(u).is_eq())),
            ("name", |t, _| drop(t.named_in(&mut ahash::AHashMap::default()))),
        ];
        for (name, shape) in HELD_THROUGH_BOUNDS {
            for (walk, f) in walks {
                let steps = |n| {
                    let (t, u) = (shape(n), shape(n));
                    walk_steps(|| f(&t, &u))
                };
                let (a, b) = (steps(8), steps(16));
                assert!(b < a * 3, "{name}, {walk}: 8 deep: {a} steps, 16 deep: {b}");
                let (a, b) = (steps(40), steps(160));
                assert!(b < a * 6, "{name}, {walk}: 40 deep: {a} steps, 160 deep: {b}");
            }
        }
    }

    /// `(name, depth, cell)` of every variable `t` holds, by position and
    /// through each cell's conjuncts, a signature's one deeper than the
    /// signature holding it.
    fn cells_by_depth(t: &Type) -> Vec<(String, usize, usize)> {
        fn go(
            t: &Type,
            depth: usize,
            seen: &mut ahash::AHashSet<usize>,
            out: &mut Vec<(String, usize, usize)>,
        ) {
            match t {
                Type::TVar(tv) => {
                    out.push((tv.name.to_string(), depth, tv.cell_addr()));
                    if seen.insert(tv.cell_addr()) {
                        for c in tv.cell_above() {
                            go(&c, depth, seen, out)
                        }
                    }
                }
                Type::Fn(ft) => ft.for_each_type(&mut |t| go(t, depth + 1, seen, out)),
                t => t.for_each_child(&mut |c| go(c, depth, seen, out)),
            }
        }
        let mut out = vec![];
        go(t, 0, &mut ahash::AHashSet::default(), &mut out);
        out
    }

    // A nest of signatures that declare nothing names each written variable
    // one cell, at every depth.
    #[test]
    fn a_nest_names_each_variable_once() {
        let t = Type::Fn(Gc::new(parse_fn_type(&nested_naming_a_variable(6)).unwrap()));
        let mut cells =
            cells_by_depth(&t).into_iter().map(|(_, _, c)| c).collect::<Vec<_>>();
        cells.sort();
        cells.dedup();
        assert_eq!(cells.len(), 1, "{t}");
    }

    // Printing a nest whose variables are held through a signature in the
    // bound of a variable of their own reads each signature's cells a
    // bounded number of times: a variable's bounds are read in its own
    // signature's scope.
    #[test]
    fn nests_held_beside_a_bound_print_in_linear_steps() {
        use crate::expr::print::PrettyDisplay;
        let steps = |n| {
            let t = nested_held_beside_the_next_bound(n);
            walk_steps(|| {
                drop(t.to_string());
                drop(t.to_string_pretty(80).to_string())
            })
        };
        let (a, b) = (steps(40), steps(160));
        assert!(b < a * 6, "40 deep: {a} steps, 160 deep: {b}");
    }

    // Comparing two nests of quantified signatures reads each signature's
    // variables a bounded number of times, the ones it names from outside
    // included, under the guards of the walks around it too.
    #[test]
    fn nested_quantified_types_compare_in_linear_steps() {
        let shapes: [(&str, fn(usize) -> Type); 5] = [
            ("argument", nested_quantified),
            ("bound", nested_by_bound),
            ("naming outer", nested_naming_outer),
            ("bound naming outer", nested_by_bound_naming_outer),
            ("held beside the next bound", nested_held_beside_the_next_bound),
        ];
        for (name, shape) in shapes {
            let compare = |n| {
                let (t, u) = (shape(n), shape(n));
                walk_steps(|| assert!(t == u && t.cmp(&u).is_eq()))
            };
            let (a, b) = (compare(40), compare(160));
            assert!(b < a * 6, "{name}: 40 deep: {a} steps, 160 deep: {b}");
        }
    }

    // A variable the bound of an enclosing signature's quantifier names is
    // the enclosing signature's, where a signature nested in it declares a
    // quantifier of the same name: the nest prints as declared.
    #[test]
    fn a_nested_quantifier_takes_no_enclosing_bounds_variable() {
        let k = var("k");
        let middle = |inner: &dyn Fn(&TVar) -> Type| {
            let (a, z) = (var("a"), var("z"));
            let args = [("x0", inner(&z)), ("x1", of(&z)), ("q1", of(&a)), ("w", of(&k))];
            sig(&[(&a, written("Number")), (&z, array(of(&a)))], &args, of(&a))
        };
        let own_a = |x1: Type| {
            let a = var("a");
            sig(&[(&a, Type::Any)], &[("x1", x1), ("q0", of(&a))], of(&a))
        };
        let around = |m: Type| sig(&[], &[("x", m), ("k", of(&k))], written("i64"));
        let mid = "fn<'a: Number, 'z: Array<'a>>(x0: ";
        let tail = ", x1: 'z, q1: 'a, w: 'k) -> 'a";
        let q = var("q");
        let (b, d, inner_b) = (var("b"), var("d"), var("b"));
        let last = sig(&[(&inner_b, written("Number"))], &[("qb", of(&inner_b))], of(&d));
        let last = sig(&[(&d, array(of(&b)))], &[("x", of(&b)), ("qd", of(&d))], last);
        let cases = [
            (
                around(middle(&|z| own_a(of(z)))),
                format!(
                    "fn(x: {mid}fn<'a: Any>(x1: 'z, q0: 'a) -> 'a{tail}, k: 'k) -> i64"
                ),
            ),
            (
                around(middle(&|z| own_a(sig(&[], &[("y", of(z))], written("i64"))))),
                format!(
                    "fn(x: {mid}fn<'a: Any>(x1: fn(y: 'z) -> i64, q0: 'a) -> 'a{tail}, k: \
                     'k) -> i64"
                ),
            ),
            (
                sig(
                    &[(&q, Type::Any)],
                    &[
                        (
                            "x",
                            middle(&|z| {
                                let b = var("b");
                                let bounds = [(&b, Type::Any)];
                                own_a(sig(
                                    &bounds,
                                    &[("y", of(z)), ("qb", of(&b))],
                                    of(&b),
                                ))
                            }),
                        ),
                        ("k", of(&k)),
                    ],
                    of(&q),
                ),
                format!(
                    "fn<'q: Any>(x: {mid}fn<'a: Any>(x1: fn<'b: Any>(y: 'z, qb: 'b) -> 'b, \
                     q0: 'a) -> 'a{tail}, k: 'k) -> 'q"
                ),
            ),
            (
                sig(&[(&b, Type::Any)], &[("qb", of(&b))], last),
                "fn<'b: Any>(qb: 'b) -> fn<'d: Array<'b>>(x: 'b, qd: 'd) -> fn<'b: \
                 Number>(qb: 'b) -> 'd"
                    .into(),
            ),
        ];
        let rewritten = cases
            .into_iter()
            .filter_map(|(t, want)| {
                let printed = t.to_string();
                (printed != want).then_some((printed, want))
            })
            .collect::<Vec<_>>();
        assert!(rewritten.is_empty(), "{rewritten:#?}");
    }

    // What a nested signature names from outside itself is read again
    // after a cell write: a conjunct added to its quantifier's cell is seen.
    #[test]
    fn a_cell_write_drops_the_free_cells_read_before_it() {
        let (z, b) = (var("z"), var("b"));
        let nested = sig(&[(&b, Type::Any)], &[("y", of(&b)), ("q", of(&z))], of(&b));
        let t = sig(&[], &[("x", nested)], of(&z));
        let Type::Fn(ft) = &t else { unreachable!() };
        let Type::Fn(nested) = &ft.args[0].typ else { panic!("{ft}") };
        let _scope = super::PartsDepth::enter();
        let mut before = ahash::AHashMap::default();
        ft.args[0].typ.collect_tvars(&mut before);
        assert!(before.contains_key("z") && !before.contains_key("w"));
        let mut own = None;
        nested.each_quantifier(|_, tv| own = Some(tv.clone()));
        own.unwrap().add_cell_constraint(Type::TVar(TVar::empty_named("w".into())));
        let mut after = ahash::AHashMap::default();
        ft.args[0].typ.collect_tvars(&mut after);
        assert!(after.contains_key("w"));
    }

    // The held walk reads a signature's positions in its own name scope: an
    // unquantified signature in a position never passes the bound of an
    // enclosing cell it names, so the enclosing `'d` that bound names is
    // never taken for the nested signature's own `'d`.
    #[test]
    fn a_held_walk_reads_its_positions_in_its_own_name_scope() {
        use super::collect_held;
        // fn<'w: Array<'d>, 'd: Array<'u>, 'u: Any, 'v: Any>(x: fn<'d: Array<'v>>(y:
        // fn(q: 'w) -> i64, z: 'd) -> 'd, a: 'w, b: 'v) -> 'd
        let (w, d, u, v, own_d) = (var("w"), var("d"), var("u"), var("v"), var("d"));
        let y = sig(&[], &[("q", of(&w))], written("i64"));
        let nested =
            sig(&[(&own_d, array(of(&v)))], &[("y", y), ("z", of(&own_d))], of(&own_d));
        let bounds =
            [(&w, array(of(&d))), (&d, array(of(&u))), (&u, Type::Any), (&v, Type::Any)];
        let t = sig(&bounds, &[("x", nested), ("a", of(&w)), ("b", of(&v))], of(&d));
        let Type::Fn(ft) = &t else { unreachable!() };
        let Type::Fn(nested) = &ft.args[0].typ else { panic!("{ft}") };
        let mut held = ahash::AHashMap::default();
        collect_held(nested, &mut held);
        let mut names: Vec<_> = held.keys().map(|n| n.as_str()).collect();
        names.sort_unstable();
        assert_eq!(names, ["d", "v", "w"]);
    }

    // Printing a nest of quantified function types walks each node a
    // bounded number of times: the steps grow linearly with the depth.
    #[test]
    fn nested_quantified_types_print_in_linear_steps() {
        use crate::expr::print::PrettyDisplay;
        let steps = |n| {
            let t = nested_quantified(n);
            walk_steps(|| {
                let flat = t.to_string();
                let pretty = t.to_string_pretty(80).to_string();
                assert!(flat.matches("fn<").count() == n);
                assert!(pretty.matches("fn<").count() == n);
            })
        };
        let (a, b) = (steps(40), steps(160));
        assert!(b < a * 6, "40 deep: {a} steps, 160 deep: {b}");
    }

    // A refused entry leaves the walk that holds the key holding it: every
    // later entry is refused until that walk ends.
    #[test]
    fn a_refused_entry_leaves_the_key_held() {
        use super::{CONSTRAINING, Walking};
        let key = 8;
        let held = Walking::enter_key(&CONSTRAINING, key).unwrap();
        assert!(Walking::enter_key(&CONSTRAINING, key).is_none());
        assert!(Walking::enter_key(&CONSTRAINING, key).is_none());
        drop(held);
        assert!(Walking::enter_key(&CONSTRAINING, key).is_some());
    }

    // The held walk reads no bound of a cell whose bounds it is reading
    // already, whichever signature holds the cell: a normalized copy of a
    // signature is another signature holding the same cells.
    #[test]
    fn a_held_walk_cuts_a_cell_whose_bounds_it_is_reading() {
        use super::{FnType, HOLDING, Walking, collect_held};
        use crate::typ::Type;
        let ft = parse_fn_type("fn<'b: 'c, 'c: Array<'q>>(y: 'b) -> 'b").unwrap();
        let Type::TVar(b) = &ft.args[0].typ else { panic!("{ft}") };
        let Type::TVar(c) = &b.cell_above()[0] else { panic!("{ft}") };
        let mut held = ahash::AHashMap::default();
        collect_held(&ft, &mut held);
        assert!(held.contains_key("c") && held.contains_key("q"), "{held:?}");
        let copy: FnType = ft.clone();
        let _reading = Walking::enter_key(&HOLDING, c.cell_addr()).unwrap();
        let mut cut = ahash::AHashMap::default();
        collect_held(&copy, &mut cut);
        assert!(cut.contains_key("c") && !cut.contains_key("q"), "{cut:?}");
    }

    /// The pretty pipeline keeps the user-written `'a` on both
    /// occurrences of a polymorphic sig.
    #[test]
    fn polymorphic_sig_preserves_tvar_names() {
        let ft = parse_fn_type("fn(a: Array<'a>, @args: 'a) -> Array<'a>").unwrap();
        let folded = ft.name_auto_variables(&[]);
        let resolved = folded.resolve_tvars();
        let s = format!("{}", crate::typ::Type::Fn(Gc::new(resolved)));
        assert!(
            s.contains("'a"),
            "named tvar 'a should survive pretty-printing, got: {s}"
        );
        assert!(
            !s.contains("'_"),
            "auto tvars should not leak into pretty output, got: {s}"
        );
    }

    /// An implicit throws slot (an unbound auto TVar) is not printed.
    #[test]
    fn unbound_auto_throws_is_hidden() {
        let ft = parse_fn_type("fn(a: Array<'a>) -> i64").unwrap();
        let folded = ft.name_auto_variables(&[]);
        let resolved = folded.resolve_tvars();
        let s = format!("{}", crate::typ::Type::Fn(Gc::new(resolved)));
        assert!(!s.contains("throws"), "unbound auto throws should not appear, got: {s}");
    }

    /// An explicit `throws T` is always printed, even for `Bottom` or
    /// an auto TVar.
    #[test]
    fn explicit_throws_always_shown() {
        let ft = parse_fn_type("fn(x: 'a) -> 'a throws `Boom").unwrap();
        let s = format!("{}", crate::typ::Type::Fn(Gc::new(ft)));
        assert!(s.contains("throws"), "explicit throws should be shown, got: {s}");
        assert!(s.contains("`Boom"), "throws variant should be printed, got: {s}");
    }

    #[test]
    fn unnamed_positional_fn_types_round_trip() {
        for src in [
            "fn((i64, i64)) -> i64",
            "fn(i64, string) -> bool",
            "fn('a) -> 'b",
            "fn(x: 'a, f: fn('a) -> 'b) -> 'b",
        ] {
            let ft = parse_fn_type(src).unwrap();
            let printed = format!("{}", crate::typ::Type::Fn(Gc::new(ft)));
            assert_eq!(printed, src);
            let reparsed = parse_fn_type(&printed).unwrap();
            assert_eq!(format!("{}", crate::typ::Type::Fn(Gc::new(reparsed))), printed);
        }
    }

    #[test]
    fn fn_could_match_is_contravariant_in_args_and_vargs_and_handles_defaults() {
        use crate::typ::cast::tests::{parsed, typed};

        let (env, _) = typed(&[("Number", "[i64, f64]")], "null");
        let check = |s_src: &str, t_src: &str, want: bool| {
            let (s, t) = (parsed(&env, s_src), parsed(&env, t_src));
            assert_eq!(s.could_match(&env, &t).unwrap(), want, "{s}.could_match({t})");
            if s.decided_holds(&env, &t).unwrap() {
                assert!(want, "decided_holds({s}, {t}) implies could_match");
            }
        };
        // Parameter contravariance: `Bottom` on the left is held by `i64` on the right.
        check("fn(x: _) -> i64", "fn(x: i64) -> i64", true);
        check("fn(x: i64) -> i64", "fn(x: _) -> i64", false);
        // Nested callback with omitted optional label: `fn(x: i64) -> i64` holds
        // `fn(?#opt: i64, x: i64) -> i64`, so contravariantly the outer fn matches.
        check(
            "fn(cb: fn(?#opt: i64, x: i64) -> i64) -> i64",
            "fn(cb: fn(x: i64) -> i64) -> i64",
            true,
        );
        // Omitted optional label whose default doesn't match the param type.
        check("fn(x: i64) -> i64", "fn(?#opt: Number = string, x: i64) -> i64", false);
        check("fn(x: i64) -> i64", "fn(?#opt: Number = i64, x: i64) -> i64", true);
        // Variadic argument contravariance and shape.
        check("fn(@args: _) -> i64", "fn(@args: i64) -> i64", true);
        check("fn(@args: i64) -> i64", "fn(@args: _) -> i64", false);
        check("fn(@args: i64) -> i64", "fn() -> i64", false);
        // Explicit default types are covariant.
        check(
            "fn(?#x: [i64, string] = i64) -> i64",
            "fn(?#x: [i64, string] = string) -> i64",
            false,
        );
        check(
            "fn(?#x: [i64, string] = Number) -> i64",
            "fn(?#x: [i64, string] = i64) -> i64",
            true,
        );
    }
}
