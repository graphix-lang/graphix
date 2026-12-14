use crate::{
    AddrSet, BindId, CFlag, Gc, GcSlice, SourcePosition,
    expr::{At, Expr, ModPath, Origin, Source, TypeDefBody},
    ide::{
        FieldRefSite, Ide, IdeMode, Lowered, ModuleRefSite, ReferenceSite, ScopeMapEntry,
        SigImplLink, TypeRefSite, TypeSigImplLink, Warning, WarningRecord,
    },
    is_lowered, mod_root,
    profile::{self, Phase},
    reference::Lives,
    tracked::{TrackedMap, TrackedSet},
    typ::{
        AbstractId, CellState, CoreTrait, FnType, Peeked, ResolvedRef, TVar, TraitId,
        Type, TypeDefId, TypeRef, Unguarded,
        expansive::{Blind, Expansive, through_aliases},
        variance,
    },
};
use ahash::{AHashMap, AHashSet};
use anyhow::{Result, anyhow, bail};
use arcstr::ArcStr;
use bytes::{Buf, BufMut};
use compact_str::{CompactString, format_compact};
use enumflags2::BitFlags;
use netidx_core::{
    pack::{Pack, PackError},
    path::Path,
};
use netidx_derive::Pack;
use nohash::IntSet;
use parking_lot::{Mutex, RwLock};
use poolshark::local::LPooled;
use smallvec::SmallVec;
use std::{
    fmt,
    hash::Hash,
    iter, mem,
    path::PathBuf,
    ptr,
    sync::{
        OnceLock, Weak,
        atomic::{AtomicBool, Ordering},
    },
};
use triomphe::Arc;

/// The environment's hasher. An image's maps decode only where it
/// hashes as it did where they were written, so a change of hasher is a
/// change of image format (`image::REGISTRATION_FORMAT`).
pub type Hasher = imhm::FxBuildHasher;
pub type Map<K, V> = imhm::Map<K, V, Hasher>;
pub type Set<K> = imhm::Set<K, Hasher>;

pub use crate::shared_map::each_unshared;

#[derive(Clone)]
pub struct Bind {
    pub id: BindId,
    pub typ: Type,
    pub doc: Option<ArcStr>,
    pub scope: ModPath,
    pub name: CompactString,
    /// Where the binding was introduced (IDE tooling only).
    pub pos: SourcePosition,
    /// Source origin (file/buffer) where the binding was introduced.
    pub ori: Arc<Origin>,
    /// What bound it, where that matters past its compile.
    pub binder: Option<Binder>,
}

/// What bound a binding, when it is not a plain name.
#[derive(Debug, Clone, Pack)]
pub enum Binder {
    /// A select arm's pattern, with the inputs whose fires reach that
    /// select's scrutinee (closed over enclosing pattern binds): a facet
    /// of the scrutinee delivery, so no nested select tracks it for wake
    /// catch-up, and an arm that reads it consumes those inputs' fires.
    SelectPattern(Arc<[BindId]>),
    /// A destructuring `let`'s pattern: the type a wider writer needs is
    /// written on the pattern, not the name.
    LetPattern,
    /// A reference to an expression no binding names: its referent's
    /// cell, whose type no source can write.
    Referent,
}

impl fmt::Debug for Bind {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "Bind {{ id: {:?} }}", self.id)
    }
}

#[derive(Debug, Default)]
struct EphemeralOwners {
    defs: SmallVec<[Weak<ResolvedRef>; 1]>,
    inputs: SmallVec<[Weak<InputTables>; 1]>,
}

/// Ownership and RAII `ABSTRACT_NAMES` guard for a block-scoped abstract type:
/// lives on `AbstractRep` itself so `Env::clone` / `Saved::restore` rollbacks
/// share the guard atomically and call `AbstractId::load_gone` once when the
/// last `Arc<AbstractRep>` actually drops.
#[derive(Debug)]
pub(crate) struct EphemeralAbstract {
    id: AbstractId,
    owners: RwLock<EphemeralOwners>,
}

/// Keeps block-scoped [`EphemeralAbstract`] registrations made during a
/// top-level input alive across rollbacks so lazy diagnostics holding their
/// `AbstractId` still format their names until those diagnostics drop.
#[derive(Clone, Debug, Default)]
pub struct EphemeralKeep(Arc<Mutex<Vec<Arc<EphemeralAbstract>>>>);

impl EphemeralKeep {
    pub fn new() -> Self {
        Self::default()
    }

    fn push(&self, eph: Arc<EphemeralAbstract>) {
        self.0.lock().push(eph);
    }

    fn is_empty(&self) -> bool {
        self.0.lock().is_empty()
    }
}

thread_local! {
    static ABSTRACTS: std::cell::RefCell<Option<EphemeralKeep>> =
        const { std::cell::RefCell::new(None) };
}

/// While this lives, block-scoped [`EphemeralAbstract`]s registered on this
/// thread are recorded in the guard's [`EphemeralKeep`].
#[must_use]
pub struct InAbstracts(Option<EphemeralKeep>);

impl InAbstracts {
    pub fn enter(keep: EphemeralKeep) -> Self {
        Self(ABSTRACTS.replace(Some(keep)))
    }

    pub(crate) fn enter_opt(keep: Option<EphemeralKeep>) -> Self {
        Self(ABSTRACTS.replace(keep))
    }
}

impl Drop for InAbstracts {
    fn drop(&mut self) {
        ABSTRACTS.replace(self.0.take());
    }
}

pub(crate) fn current_abstracts_slot() -> Option<EphemeralKeep> {
    ABSTRACTS.with_borrow(|slot| slot.clone())
}

/// The active input's [`EphemeralKeep`], or `None` when none is entered or no
/// ephemeral abstract has been registered in it.
pub fn current_abstracts() -> Option<EphemeralKeep> {
    ABSTRACTS.with_borrow(|slot| slot.as_ref().filter(|k| !k.is_empty()).cloned())
}

impl EphemeralAbstract {
    fn new(
        id: AbstractId,
        name: &str,
        def: Weak<ResolvedRef>,
        input: Weak<InputTables>,
    ) -> Arc<Self> {
        id.named_by_load(name, None);
        let owners = EphemeralOwners {
            defs: SmallVec::from_iter([def]),
            inputs: SmallVec::from_iter([input]),
        };
        let eph = Arc::new(Self { id, owners: RwLock::new(owners) });
        ABSTRACTS.with_borrow(|slot| {
            if let Some(keep) = slot {
                keep.push(eph.clone());
            }
        });
        eph
    }

    // XCR claude for gemini: [bug/high] `EphemeralAbstract::add_owner` linearly scans
    // and appends every `AbstractOwner` without pruning entries whose `def:
    // Weak<ResolvedRef>` is dead, and `AbstractOwner::alive` remains true as long as
    // the program's `InputHold` lives. When a block-scoped `Abstract` typedef is
    // rebuilt repeatedly in a `fresh` block, collection slot, or rebound function body,
    // `BlockTypes::declare` allocates a new `ResolvedRef` while each dead `Weak` pins
    // its `ArcInner`, leaking memory without bound (~1.5 MB/s in `fresh`, +18 MB from
    // 40k to 160k rebinds where a struct control stays flat) and degrading each compile
    // to O(N^2) time. Prune dead `def` entries sharing an already-recorded `input` (or
    // track live inputs separately from `Weak<ResolvedRef>` defs) in
    // `EphemeralAbstract::add_owner` so `owners` stays bounded by live instances.
    // probe: design/review-2026-12-12/repro/x-recursion-abstract-owner-growth.sh
    // (x-recursion-02)
    // 2026-12-13 gemini: Split EphemeralAbstract owners into EphemeralOwners { defs,
    // inputs } and pruned dead Weak<ResolvedRef>/Weak<InputTables> in add_owner and
    // alive; pin: graphix-types
    // env::test::ephemeral_abstract_prunes_dead_defs_and_dedups_inputs.
    fn add_owner(&self, def: Weak<ResolvedRef>, input: Weak<InputTables>) {
        let mut owners = self.owners.write();
        owners.defs.retain(|w| w.strong_count() > 0);
        owners.inputs.retain(|w| w.strong_count() > 0);
        let dp = Weak::as_ptr(&def);
        if !owners.defs.iter().any(|w| Weak::as_ptr(w) == dp) {
            owners.defs.push(def);
        }
        let ip = Weak::as_ptr(&input);
        if !owners.inputs.iter().any(|w| Weak::as_ptr(w) == ip) {
            owners.inputs.push(input);
        }
    }

    fn alive(&self) -> bool {
        let mut owners = self.owners.write();
        owners.defs.retain(|w| w.strong_count() > 0);
        owners.inputs.retain(|w| w.strong_count() > 0);
        !owners.defs.is_empty() || !owners.inputs.is_empty()
    }
}

impl Drop for EphemeralAbstract {
    fn drop(&mut self) {
        self.id.load_gone();
    }
}

#[derive(Debug, Clone)]
/// The representation of a Graphix-minted abstract type (`type T =
/// Abstract<rep>`), registered globally but consulted only where the
/// definition is visible, which gates `T(v)`, `x.0` and `T(x)`.
pub struct AbstractRep {
    pub scope: ModPath,
    pub name: ArcStr,
    /// The formals and their bounds, as the definition declares them.
    pub params: Arc<[(TVar, Option<Type>)]>,
    pub rep: Type,
    /// The definition is exported, so the constructor is usable
    /// wherever the type is; otherwise only inside `scope`.
    pub public: bool,
    /// The typedefs `rep` and the bounds name, owned from the check of
    /// the definition that registered it ([`Env::own_abstract_rep`]).
    pub(crate) named: Arc<OnceLock<Box<[std::sync::Arc<ResolvedRef>]>>>,
    /// Present for block-scoped declarations made inside an input; swept by
    /// [`Env::sweep_names`] once every owner and live reference is gone.
    pub(crate) ephemeral: Option<Arc<EphemeralAbstract>>,
}

impl AbstractRep {
    /// A fresh instance of the type: `(T<'a..>, rep['a..])` with the
    /// formals replaced by fresh type variables shared between the two,
    /// each bound as its formal is.
    pub fn instantiate(&self, id: AbstractId) -> (Type, Type) {
        let fresh: LPooled<Vec<Type>> =
            self.params.iter().map(|_| Type::empty_tvar()).collect();
        let known = self.formals(&fresh);
        for ((_, bound), cell) in self.params.iter().zip(fresh.iter()) {
            if let (Some(bound), Type::TVar(tv)) = (bound, cell) {
                tv.add_cell_constraint(bound.replace_tvars(&known))
            }
        }
        let rep = self.rep.replace_tvars(&known);
        (Type::Abstract { id, params: GcSlice::from_iter(fresh.iter().cloned()) }, rep)
    }

    /// The representation with the formals replaced by `params`.
    pub fn instantiate_with(&self, params: &[Type]) -> Type {
        self.rep.replace_tvars(&self.formals(params))
    }

    // XCR gemini for gemini: [bug/critical] `AbstractRep::widest` substitutes
    // `Type::Any` into each formal's bound via `Type::replace_tvars` regardless of
    // variance—turning `&mut 'b` into `&mut Any`, invariant `Box<'a>` into `Box<Any>`,
    // and `fn('b) -> R` into `fn(Any) -> R`—and returns trait `Type::Ref` and
    // `Type::Bound` constraints verbatim as value types, while
    // `AbstractRep::widest_holds_each` checks `variance::covariant_in` only on
    // `self.rep` and ignores formal bounds. Matching `Box(p)` or `b@ Box(_)` against
    // `Any` therefore types `p` as `&mut Any`, letting `*p <- 42` or `*r <- "boom"`
    // overwrite a typed `string` or `i64` variable and panic the JIT in
    // `fusion::kernel`, while a trait bound like `type Box<'a: Sh> = Abstract<'a>`
    // causes check-vs-build divergence (`no implementation of Sh for Sh`). Pass `env:
    // &Env` to `AbstractRep::widest`, widen concrete bounds via
    // `variance::held_at_every` while mapping `Type::Bound` and trait `Type::Ref`
    // bounds to `Type::Any`, and require every formal bound in
    // `AbstractRep::widest_holds_each` to be covariant in `formals` and satisfied by
    // the widened parameters. probe:
    // design/review-2026-12-12/repro/t-settle-abstract-widest-mut.gx (t-env-a-01)
    // 2026-12-13 gemini: Passed env to AbstractRep::widest, widened concrete formal
    // bounds iteratively via variance::held_at_every while mapping predicate/trait
    // bounds to Type::Any, and required formal bounds in widest_holds_each to be
    // covariant and satisfied by widened params; pins: graphix-types
    // env::test::abstract_rep_widest_respects_variance_and_predicate_bounds and
    // graphix-tests lang::modules::abstract_widest_forbids_mut_ref_write_through_any.
    /// The parameters of the widest instance: each formal's concrete bound
    /// widened by variance, or `Any` for predicate/trait bounds and unbounded
    /// formals. Every instance's parameters are inside them.
    pub fn widest(&self, env: &Env) -> SmallVec<[Type; 4]> {
        if self.params.is_empty() {
            return SmallVec::new();
        }
        let mut cur: SmallVec<[Type; 4]> =
            self.params.iter().map(|_| Type::Any).collect();
        for _ in 0..self.params.len() {
            let known = self.formals(&cur);
            let next: SmallVec<[Type; 4]> = self
                .params
                .iter()
                .map(|(_, bound)| match bound {
                    None => Type::Any,
                    Some(b) if b.is_predicate() || b.is_trait_ref(env) => Type::Any,
                    Some(b) => variance::held_at_every(env, b, &known),
                })
                .collect();
            let unchanged = cur.len() == next.len()
                && cur.iter().zip(next.iter()).all(|(a, b)| a.eq_with_defs_in(b, env));
            cur = next;
            if unchanged {
                break;
            }
        }
        cur
    }

    /// Whether the representation at the widest instance holds it at
    /// every instance: it meets each parameter covariantly or not at all,
    /// never under a writable reference, a function's argument or an
    /// abstract type's parameter, and each formal's bound is covariant in
    /// the formals and satisfied by the widened parameters.
    pub fn widest_holds_each(&self, env: &Env) -> bool {
        let formals: SmallVec<[ArcStr; 4]> =
            self.params.iter().map(|(tv, _)| tv.name.clone()).collect();
        if !variance::covariant_in(env, &self.rep, &formals) {
            return false;
        }
        let widest = self.widest(env);
        let known = self.formals(&widest);
        self.params.iter().zip(widest.iter()).all(|((_, bound), w)| match bound {
            None => true,
            Some(b) => {
                variance::covariant_in(env, b, &formals)
                    && b.replace_tvars(&known).decided_holds(env, w).unwrap_or(false)
            }
        })
    }

    /// The representation as every instance's fits it, which a value
    /// whose instance is not known is read at
    /// ([`variance::held_at_every`]): the widest instance's where
    /// [`Self::widest_holds_each`].
    pub fn at_any_instance(&self, env: &Env) -> Type {
        variance::held_at_every(env, &self.rep, &self.formals(&self.widest(env)))
    }

    fn formals(&self, params: &[Type]) -> LPooled<AHashMap<ArcStr, Type>> {
        self.params
            .iter()
            .map(|(tv, _)| tv.name.clone())
            .zip(params.iter().cloned())
            .collect()
    }
}

#[derive(Debug, Clone)]
pub struct TypeDef {
    /// The parameters, body, scope and site. Every resolution cell
    /// naming this definition holds it weakly; its owners are this entry,
    /// the node that declared it, and what outlives both (a check table).
    pub(crate) def: std::sync::Arc<ResolvedRef>,
    /// For a Graphix-minted abstract type, the representation its
    /// constructor wraps; present only where the definition is visible.
    pub rep: Option<Type>,
    pub doc: Option<ArcStr>,
    /// Every `Type::Ref` reachable from `typ` and `rep` has its
    /// resolution cell filled; cells are write-once, so this never
    /// clears.
    pub seeded: Arc<AtomicBool>,
}

impl TypeDef {
    pub fn params(&self) -> &Arc<[(TVar, Option<Type>)]> {
        self.def.params()
    }

    pub fn typ(&self) -> &Type {
        self.def.typ()
    }

    /// Where the typedef was declared (IDE tooling only).
    pub fn pos(&self) -> SourcePosition {
        self.def.pos()
    }

    pub fn ori(&self) -> &Arc<Origin> {
        self.def.ori()
    }
}

/// The typedefs blocks declare, findable after their block
/// (`design/env_independent_typerefs.md`, Block types): a block's typedef
/// is in the lexical maps only while the block compiles, and a name
/// naming it may be looked up after. A block's scope names one source
/// occurrence, so an entry means one thing from wherever it is reached.
/// Each definition is held weakly. Global like the import tables: every
/// copy of the env, a compile task's included, shares it.
#[derive(Clone, Debug, Default)]
pub struct BlockTypes(Arc<RwLock<BlockRegistry>>);

#[derive(Debug, Default)]
struct BlockRegistry {
    by_name: AHashMap<CompactString, SmallVec<[BlockType; 1]>>,
    entries: usize,
    /// `entries` after the last sweep of dead entries.
    swept_at: usize,
    /// The loads numbered so far ([`BlockTypes::next_load`]).
    loads: u32,
    /// The loads of each dynamic module made so far, by the module's
    /// place ([`Env::load_key`]).
    module_loads: AHashMap<CompactString, u32>,
    /// Inputs owning a body-crossing dynamic module's `module_loads` key.
    module_load_owners: AHashMap<CompactString, SmallVec<[Weak<InputTables>; 1]>>,
}

#[derive(Clone, Debug)]
pub struct BlockType {
    pub scope: ModPath,
    pub def: std::sync::Weak<ResolvedRef>,
    pub seeded: Arc<AtomicBool>,
}

/// What the registry holds for a name at a scope.
pub(crate) enum BlockHit {
    Live(std::sync::Arc<ResolvedRef>),
    Dead,
}

fn same_origin(a: &Arc<Origin>, b: &Arc<Origin>) -> bool {
    Arc::ptr_eq(a, b) || a == b
}

/// Whether `scope` is a block's own: its last component is generated.
/// A module a block declares is not: its scope ends in its name, which
/// a reload declares again with other text.
pub(crate) fn is_block_scope(scope: &str) -> bool {
    Path::basename(scope).is_some_and(crate::is_block_component)
}

impl BlockTypes {
    fn entry<T>(
        &self,
        scope: &str,
        name: &str,
        f: impl FnOnce(&BlockType) -> T,
    ) -> Option<T> {
        let reg = self.0.read();
        reg.by_name.get(name)?.iter().find(|e| &*e.scope.0 == scope).map(f)
    }

    pub(crate) fn find(&self, scope: &str, name: &str) -> Option<BlockHit> {
        self.entry(scope, name, |e| match e.def.upgrade() {
            Some(def) => BlockHit::Live(def),
            None => BlockHit::Dead,
        })
    }

    /// The live definition of `name` at `scope`, with its seeded flag,
    /// else the one `new` makes, recorded there in place of a dead entry:
    /// one step under the lock, so compiles of one block declare one
    /// definition.
    fn declare(
        &self,
        scope: &ModPath,
        name: &str,
        new: impl FnOnce() -> std::sync::Arc<ResolvedRef>,
    ) -> (std::sync::Arc<ResolvedRef>, Arc<AtomicBool>) {
        let mut reg = self.0.write();
        let reg = &mut *reg;
        let es = reg.by_name.entry(CompactString::from(name)).or_default();
        let live = |e: &BlockType| Some((e.def.upgrade()?, e.seeded.clone()));
        let at = es.iter().position(|e| e.scope == *scope);
        if let Some(live) = at.and_then(|i| live(&es[i])) {
            return live;
        }
        let def = new();
        let seeded = Arc::new(AtomicBool::new(false));
        let entry = BlockType {
            scope: scope.clone(),
            def: std::sync::Arc::downgrade(&def),
            seeded: seeded.clone(),
        };
        match at {
            Some(i) => es[i] = entry,
            None => {
                es.push(entry);
                reg.entries += 1;
            }
        }
        if reg.entries >= 2 * reg.swept_at.max(16) {
            reg.by_name.retain(|_, es| {
                es.retain(|e| e.def.strong_count() > 0);
                !es.is_empty()
            });
            reg.entries = reg.by_name.values().map(|es| es.len()).sum();
            reg.swept_at = reg.entries;
        }
        (def, seeded)
    }

    /// The number of a load of a source the session may load again (a
    /// REPL input, a `load`, a check, a dynamic module's source): its
    /// origin's [`crate::expr::Origin::load`], so the scopes it opens are
    /// named apart from every other load's, and a block it declares is
    /// never an earlier load's live definition.
    pub fn next_load(&self) -> u32 {
        let mut reg = self.0.write();
        reg.loads += 1;
        reg.loads
    }

    fn next_module_load(&self, place: &str) -> u32 {
        let mut reg = self.0.write();
        let n = reg.module_loads.entry(CompactString::from(place)).or_default();
        *n += 1;
        *n
    }

    fn own_module_load(&self, place: CompactString, input: &InputHold) {
        let mut reg = self.0.write();
        let ptr = std::sync::Arc::as_ptr(&input.0);
        let owners = reg.module_load_owners.entry(place).or_default();
        if !owners.iter().any(|w| Weak::as_ptr(w) == ptr) {
            owners.push(std::sync::Arc::downgrade(&input.0));
        }
    }

    fn sweep_module_loads(&self) {
        let mut reg = self.0.write();
        let reg = &mut *reg;
        reg.module_load_owners.retain(|place, owners| {
            owners.retain(|w| w.strong_count() > 0);
            if owners.is_empty() {
                reg.module_loads.remove(place);
                false
            } else {
                true
            }
        });
    }

    /// Reclaim `module_loads` and `module_load_owners` keys owned by a
    /// retiring dynamic load.
    pub fn remove_module_loads(&self, places: &[CompactString]) {
        if places.is_empty() {
            return;
        }
        let mut reg = self.0.write();
        for place in places {
            reg.module_loads.remove(place);
            reg.module_load_owners.remove(place);
        }
    }

    /// Every live entry at `scope` or below, with its name.
    pub fn live_under(&self, scope: &str) -> Vec<(CompactString, BlockType)> {
        let reg = self.0.read();
        let mut out = Vec::new();
        for (n, es) in reg.by_name.iter() {
            for e in es.iter() {
                if e.def.strong_count() > 0 && scope_is_under(&e.scope, scope) {
                    out.push((n.clone(), e.clone()))
                }
            }
        }
        out
    }

    pub fn from_entries(
        entries: impl IntoIterator<Item = (CompactString, BlockType)>,
    ) -> Self {
        let mut reg = BlockRegistry::default();
        for (n, e) in entries {
            reg.by_name.entry(n).or_default().push(e);
            reg.entries += 1;
        }
        reg.swept_at = reg.entries;
        Self(Arc::new(RwLock::new(reg)))
    }
}

/// One explicit import: the imported name (the map key in
/// [`ScopeNames::imports`], which differs from `name` under `as`)
/// resolves to `name` in the module at `scope`.
#[derive(Debug, Clone)]
pub struct ImportEntry {
    /// Canonical scope the item was imported from.
    pub scope: ModPath,
    /// The item's own name there.
    pub name: CompactString,
    /// The redirect walks `scope` up to its module root, since a
    /// `super` anchor may be a block level whose items live across the
    /// block chain.
    pub keyword_anchored: bool,
    /// Position/origin of the `use`, for diagnostics and IDE tooling.
    pub pos: SourcePosition,
    pub ori: Arc<Origin>,
    /// Where the imported name is written in the use tree.
    pub name_at: SourcePosition,
    /// Set by the first lookup that goes through the import.
    pub used: Arc<AtomicBool>,
}

/// A scope's explicit namespace: what its `use` declarations
/// imported. Lives in [`Env::names`], keyed by the scope path.
#[derive(Debug, Clone, Default)]
pub struct ScopeNames {
    pub imports: Map<CompactString, ImportEntry>,
    /// Glob (`use m::*`) sources, in declaration order.
    pub globs: Arc<Vec<Glob>>,
    /// Where the dynamic module at this scope is declared, for one whose
    /// path crosses a body: its source is the statement, so this tells its
    /// abstract types from a same-named module's in another body
    /// ([`AbstractId::declared`]); a file module's source is its file.
    pub site: Option<ArcStr>,
    /// The input that made the table, at every scope but the root: the
    /// table goes when no lexical view holds the input
    /// ([`Env::sweep_names`]).
    pub input: Option<Weak<InputTables>>,
}

/// A top-level input: a REPL input, a script, a statement an embedder
/// compiles. Every lexical view made while it compiles holds it, and so
/// does every view made under one of those, so it lives as long as
/// anything can still compile in a scope one of its bodies names.
#[derive(Clone, Debug, Default)]
pub struct InputHold(std::sync::Arc<InputTables>);

impl InputHold {
    fn with_root(root: ScopeNames) -> Self {
        Self(std::sync::Arc::new(InputTables {
            any_displaced: AtomicBool::new(false),
            displaced: RwLock::default(),
            has_root: AtomicBool::new(true),
            root: RwLock::new(root),
        }))
    }

    pub(crate) fn set_root(&self, root: ScopeNames) {
        *self.0.root.write() = root;
        self.0.has_root.store(true, Ordering::Release);
    }

    pub(crate) fn mark_root_ready(&self) {
        self.0.has_root.store(true, Ordering::Release);
    }

    pub(crate) fn downgrade(&self) -> Weak<InputTables> {
        std::sync::Arc::downgrade(&self.0)
    }

    fn clone_with_root(&self, root: ScopeNames) -> Self {
        let any_displaced = self.0.any_displaced.load(Ordering::Acquire);
        let displaced =
            if any_displaced { self.0.displaced.read().clone() } else { Map::default() };
        Self(std::sync::Arc::new(InputTables {
            any_displaced: AtomicBool::new(any_displaced),
            displaced: RwLock::new(displaced),
            has_root: AtomicBool::new(true),
            root: RwLock::new(root),
        }))
    }
}

/// What an input's views read in place of the registry's table at a scope
/// a later input's module declared at — and at the root scope `/` — so
/// earlier views keep the imports they were checked with
/// ([`Env::names_mut`]).
#[derive(Debug, Default)]
pub struct InputTables {
    /// Set once `displaced` holds a table: it only grows.
    any_displaced: AtomicBool,
    displaced: RwLock<Map<ModPath, ScopeNames>>,
    /// Set once `root` holds this input's snapshot of `/` (including an empty
    /// root table when `/` had no entries yet).
    has_root: AtomicBool,
    root: RwLock<ScopeNames>,
}

impl ScopeNames {
    /// Whether a view made in `input` holds the table's input. A view
    /// made in none (an image's, a tool's copy of the env after a
    /// compile) reads what it finds.
    fn held_by(&self, input: Option<&InputHold>) -> bool {
        match (&self.input, input) {
            (Some(owner), Some(i)) => Weak::as_ptr(owner) == std::sync::Arc::as_ptr(&i.0),
            (None, _) | (_, None) => true,
        }
    }
}

impl ImportEntry {
    fn same_entry(&self, other: &Self) -> bool {
        self.scope == other.scope
            && self.name == other.name
            && self.keyword_anchored == other.keyword_anchored
            && self.pos == other.pos
            && self.name_at == other.name_at
            && same_origin(&self.ori, &other.ori)
    }
}

fn same_imports(
    a: &Map<CompactString, ImportEntry>,
    b: &Map<CompactString, ImportEntry>,
) -> bool {
    a.ptr_eq(b)
        || (a.len() == b.len()
            && a.iter().all(|(k, v)| b.get(k).is_some_and(|o| v.same_entry(o))))
}

impl crate::tracked::SameValue for ScopeNames {
    fn same_value(&self, other: &Self) -> bool {
        same_imports(&self.imports, &other.imports)
            && (Arc::ptr_eq(&self.globs, &other.globs) || *self.globs == *other.globs)
            && self.site == other.site
    }
}

impl crate::tracked::SameValue for TraitMethodRef {
    fn same_value(&self, other: &Self) -> bool {
        self == other
    }
}

impl crate::tracked::SameValue for TraitId {
    fn same_value(&self, other: &Self) -> bool {
        self == other
    }
}

/// Where a glob import finds its names.
#[derive(Debug, Clone, PartialEq, Eq, Pack)]
pub enum Glob {
    /// One module's own names.
    Module(ModPath),
    /// A `super::*` anchored at a block level: each level from it up to
    /// its module, the innermost name first, as `use super::x` takes it.
    Chain(ModPath),
}

/// A lexical level as the source names it: a module, or a block in one.
fn written_level(level: &str) -> CompactString {
    let module = crate::written_scope(level);
    if mod_root(level) == level {
        format_compact!("`{module}`")
    } else {
        format_compact!("a block in `{module}`")
    }
}

impl Glob {
    /// What `f` finds for `n` and the level it found it at, which
    /// identifies the item.
    fn find<T>(
        &self,
        n: &str,
        f: &mut impl FnMut(&str, &str) -> Option<T>,
    ) -> Option<(&str, T)> {
        match self {
            Self::Module(m) => f(m, n).map(|t| (&***m, t)),
            Self::Chain(from) => chain_levels(from).find_map(|l| f(l, n).map(|t| (l, t))),
        }
    }
}

impl Pack for ScopeNames {
    fn encoded_len(&self) -> usize {
        crate::shared_map::map_len(&self.imports)
            + self.globs.encoded_len()
            + self.site.encoded_len()
    }

    fn encode(&self, buf: &mut impl BufMut) -> Result<(), PackError> {
        crate::shared_map::map_encode(&self.imports, buf, &mut |k, v, buf| {
            k.encode(buf)?;
            v.encode(buf)
        })?;
        self.globs.encode(buf)?;
        self.site.encode(buf)
    }

    // XCR gemini for gemini: [bug/high] `ScopeNames::decode` and
    // `image::env::lexical_decode` restore session-image import tables and lexical
    // views with `input: None`, omitting the `InputHold` identity that `nc-09`'s
    // `Module::delete` -> `Env::clear_names_under` and `Env::displace_foreign` rely on.
    // On a warm run loaded from a session image, deleting a static module sees
    // `sn.input == None`, skips `Env::displace_foreign`, and permanently deletes the
    // module's `ScopeNames`; any surviving sibling instance or escaped closure sharing
    // that `scope.lexical` then fails at runtime bind with `<name> not defined` while
    // cold runs succeed. Give each `ImageDecoder` a shared `InputHold` attached to
    // decoded `Lexical` views and non-root `ScopeNames` so warm runs displace and sweep
    // restored import tables identically to cold runs. probe:
    // design/review-2026-12-12/repro/c-module-warm-image-delete-names.sh (t-env-a-05)
    // 2026-12-13 gemini: Added a shared InputHold to ImageDecoder attached to decoded
    // Lexical views and non-root ScopeNames (with root snapshot on '/') while leaving
    // top-level Env::lexical.input None; pins: graphix-types
    // image::env::tests::env_decode_attaches_shared_input_hold_for_displace_and_root
    // and graphix-tests
    // lang::image::warm_image_static_module_delete_preserves_scope_names.
    fn decode(buf: &mut impl Buf) -> Result<Self, PackError> {
        let imports = crate::shared_map::map_decode(buf, &mut |buf| {
            Ok((CompactString::decode(buf)?, ImportEntry::decode(buf)?))
        })?;
        Ok(Self {
            imports,
            globs: Pack::decode(buf)?,
            site: Pack::decode(buf)?,
            input: None,
        })
    }
}

/// A declared trait: its identity, declaring scope and methods. Lives
/// in the global [`Env::trait_defs`]; an interface's declaration and
/// the implementation's re-declaration mint the same id.
#[derive(Debug, Clone)]
pub struct TraitDef {
    pub id: TraitId,
    pub name: ArcStr,
    /// The declaring module scope.
    pub scope: ModPath,
    /// `scope::Name` — the trait's own module-like scope, where its
    /// method dispatchers are bound (`Trait::method`, `use Trait::*`).
    pub path: ModPath,
    pub methods: Arc<[TraitMethodDef]>,
    /// The binding at `path::`[`TraitDef::ANCHOR`] that stands for this
    /// declaration, which a trait with no method has no dispatcher to do.
    pub anchor: BindId,
    /// A constructor trait: every signature applies `self` (`self<'a>`),
    /// so an impl head names a constructor (`Array<'_>`) and a call
    /// selects by the receiver's outermost form. A trait is one where a
    /// supertrait is.
    pub hole: bool,
    /// The traits written after its name's `:`: a type that implements
    /// this trait implements each, so a variable this trait bounds is
    /// used where one of them is asked for ([`Env::trait_extends`]).
    pub supers: Arc<[TraitId]>,
    /// `#[sealed]`: only the trait's own package implements it, for any
    /// target, so what holds it is a closed set its author chose.
    pub sealed: bool,
    pub doc: Option<ArcStr>,
    pub pos: SourcePosition,
    pub ori: Arc<Origin>,
}

impl TraitDef {
    /// The name of a declaration's [`TraitDef::anchor`] under its path.
    pub const ANCHOR: &'static str = "#decl";

    /// The bindings this declaration mints: its methods' dispatchers and
    /// its anchor.
    pub fn dispatchers(&self) -> impl Iterator<Item = BindId> + '_ {
        self.methods.iter().map(|m| m.dispatcher).chain(std::iter::once(self.anchor))
    }

    /// The first method that takes `self` beyond its receiver, in another
    /// parameter's type, in the bound of a variable its signature holds, or
    /// where its result takes a value of it in (under a function's
    /// parameter, behind a writable reference): a union cannot implement
    /// such a trait, since a call narrows only the receiver.
    pub fn self_beyond_receiver(&self, env: &Env) -> Option<&TraitMethodDef> {
        self.methods.iter().find(|m| {
            m.typ
                .args
                .iter()
                .enumerate()
                .any(|(i, a)| Some(i) != m.self_index && a.typ.mentions_self())
                || m.typ.vargs.as_ref().is_some_and(|t| t.mentions_self())
                || m.typ.bound_mentions_self()
                // XCR gemini for gemini: [bug/high] `TraitDef::self_beyond_receiver`
                // checks `m.typ.rtype.mentions_self_taken_in(env)` but omits
                // `m.typ.throws.mentions_self_taken_in(env)`, even though
                // `Type::self_taken_in` already inspects `throws` on nested function
                // types. Calling a trait method whose `throws` type uses `self` in
                // contravariant or invariant position (such as `Error<ErrChain<fn(self)
                // -> i64>>`) on a union receiver therefore passes `--check` and fails
                // during elaboration with a `throws` type mismatch. Add `||
                // m.typ.throws.mentions_self_taken_in(env)` to
                // `TraitDef::self_beyond_receiver`. probe:
                // design/review-2026-12-12/repro/t-typ-mod-self-beyond-receiver-throws-divergence.gx
                // (t-typ-mod-03)
                // 2026-12-13 gemini: Added m.typ.throws.mentions_self_taken_in(env) to
                // TraitDef::self_beyond_receiver; pins: graphix-types
                // env::test::self_beyond_receiver_checks_throws and graphix-tests
                // lang::modules::trait_self_in_throws_refused_on_union_receiver.
                || m.typ.rtype.mentions_self_taken_in(env)
                || m.typ.throws.mentions_self_taken_in(env)
        })
    }
}

#[derive(Debug, Clone, Pack)]
#[pack(unwrapped)]
pub struct TraitMethodDef {
    pub name: ArcStr,
    /// The declared signature with the receiver `self` constrained by
    /// the trait: `fn<self: Trait>(self, ..) -> T`.
    pub typ: Gc<FnType>,
    /// Index of the `self` parameter in `typ.args`; `None` when `self` is
    /// only the result.
    pub self_index: Option<usize>,
    /// The definition assertions every body of the method carries, an
    /// implementation's and the default's (`pure`, `sync`).
    pub requires: Arc<[ArcStr]>,
    /// The dispatcher binding at `path::name`, resolved to an
    /// implementation by the self argument's type.
    pub dispatcher: BindId,
    /// The default body's binding, when the method has one and the
    /// declaring implementation has compiled it.
    pub default: Option<BindId>,
}

/// A method as [`Env::deftrait`] declares it.
pub struct TraitMethodSig {
    pub name: ArcStr,
    pub pos: SourcePosition,
    pub typ: Gc<FnType>,
    pub self_index: Option<usize>,
    pub requires: Arc<[ArcStr]>,
}

/// Which trait method a dispatcher binding stands for
/// ([`Env::trait_methods`]).
#[derive(Debug, Clone, Copy, PartialEq, Eq, Pack)]
#[pack(unwrapped)]
pub struct TraitMethodRef {
    pub trait_id: TraitId,
    pub index: usize,
}

/// Where and how a typedef is declared, beside what it declares.
struct TypeDefSite {
    public: bool,
    doc: Option<ArcStr>,
    pos: SourcePosition,
    decl: SourcePosition,
    ori: Arc<Origin>,
}

fn collect_prev_load_privates(
    env: &Env,
    t: &Type,
    seen: &mut AddrSet,
    seen_defs: &mut AHashSet<crate::typ::TypeDefId>,
    out: &mut Vec<ArcStr>,
) {
    crate::stack::ensure_sufficient(|| {
        if let Some(id) = t.shared_identity()
            && !seen.insert(id)
        {
            return;
        }
        match t {
            Type::Abstract { id, params } => {
                if id.load_base_id().is_some()
                    && !env.lexical.load.own.as_ref().is_some_and(|l| l.owns_type(*id))
                {
                    let name = env
                        .abstract_reps
                        .get(id)
                        .map(|r| r.name.clone())
                        .or_else(|| id.name())
                        .unwrap_or_else(|| arcstr::literal!("?"));
                    if !out.contains(&name) {
                        out.push(name);
                    }
                }
                for p in params.iter() {
                    collect_prev_load_privates(env, p, seen, seen_defs, out);
                }
            }
            Type::Ref(tr) => {
                if let Some(def) = tr.resolve_peek(env)
                    && seen_defs.insert(def.def_key())
                {
                    match def.bindings(&tr.params) {
                        Some(known) => collect_prev_load_privates(
                            env,
                            &def.typ().replace_tvars(&known),
                            seen,
                            seen_defs,
                            out,
                        ),
                        None => collect_prev_load_privates(
                            env,
                            def.typ(),
                            seen,
                            seen_defs,
                            out,
                        ),
                    }
                }
                for p in tr.params.iter() {
                    collect_prev_load_privates(env, p, seen, seen_defs, out);
                }
            }
            Type::TVar(tv) => {
                if let Some(b) = tv.binding() {
                    collect_prev_load_privates(env, &b, seen, seen_defs, out);
                }
            }
            other => other.for_each_child(&mut |c| {
                collect_prev_load_privates(env, c, seen, seen_defs, out)
            }),
        }
    })
}

fn rep_changed(env: &Env, name: &str, old: &Type) -> CompactString {
    let mut privs: LPooled<Vec<ArcStr>> = LPooled::take();
    collect_prev_load_privates(
        env,
        old,
        &mut LPooled::take(),
        &mut LPooled::take(),
        &mut privs,
    );
    if privs.is_empty() {
        return format_compact!(
            "{name} is already defined as Abstract<{old}>: a value of it may still be \
             held, so its representation cannot change"
        );
    }
    let mut names: LPooled<String> = LPooled::take();
    for (i, p) in privs.iter().enumerate() {
        if i > 0 {
            names.push_str(", ");
        }
        names.push('`');
        names.push_str(p);
        names.push('`');
    }
    let (noun, decl) = match &privs[..] {
        [one] => ("type", format_compact!("`type {one};`")),
        _ => ("types", CompactString::const_new("them")),
    };
    format_compact!(
        "{name} is already defined as Abstract<{old}>: a value of it may still be held, \
         so its representation cannot change; its representation names private {noun} \
         {names} from the previous load (each load creates a distinct type): declare \
         {decl} in the `sig` to share across reloads"
    )
}

/// Whether a definition's formals are the cells a compile wrote: a block
/// compiled again declares its live definition, whose formals are the
/// first compile's.
fn same_formals(def: &[(TVar, Option<Type>)], written: &[(TVar, Option<Type>)]) -> bool {
    def.len() == written.len()
        && def.iter().zip(written).all(|((a, _), (b, _))| a.same_cell(b))
}

fn non_contractive(name: &str) -> String {
    format!(
        "recursive type {name} refers back to itself through unions and aliases \
         alone, so it names no value; a recursive type must recurse through a \
         structural body (variant, tuple, struct, array, ...)"
    )
}

fn expansive(name: &str, param: &TVar) -> String {
    format!(
        "recursive type {name} grows its parameter {param} as it recurses: {param} \
         comes back wrapped in a constructor, so {name} unfolds to ever larger types \
         and no check over it ends; a recursive type must pass its parameters on \
         unwrapped"
    )
}

fn expansive_through(name: &str, param: &TVar, alias: &ModPath, why: Blind) -> String {
    let why = match why {
        Blind::Late => {
            format!("is not defined above the type that applies it: define {alias} first")
        }
        Blind::Bounded => format!(
            "bounds a parameter of its own, as only an application of {alias} \
             can: write its body out there"
        ),
    };
    format!(
        "recursive type {name} passes its parameter {param} back to itself through \
         {alias}, which {why}"
    )
}

/// One `impl Trait for Target` ([`Env::impls`], global).
#[derive(Debug, Clone)]
pub struct ImplDef {
    pub trait_id: TraitId,
    /// Anchor binding of the [`TraitDef`] declaration this impl belongs to,
    /// isolating impls across delete-and-redeclare of a trait at the same path.
    pub trait_anchor: BindId,
    /// The target type, scoped; may mention `params`.
    pub target: Type,
    /// The head's declared type variables (`impl<'a: C> T for P<'a>`);
    /// their bounds live on the cells. Lookup instantiates them fresh
    /// and unifies the head with the use site's type.
    pub params: Arc<[TVar]>,
    /// The scope whose bindings are the implementation's methods.
    pub scope: ModPath,
    /// Method name → the binding a resolved call references.
    pub methods: Map<CompactString, BindId>,
    /// From an interface declaration (`impl T for X;`): its method
    /// bindings were minted by the signature and the implementation's
    /// methods proxy to them.
    pub declared: bool,
    /// The dynamic module load that registered this impl, if any:
    /// non-core impls of a load are visible only inside that load.
    pub load: Option<Arc<LoadToken>>,
    pub pos: SourcePosition,
    pub ori: Arc<Origin>,
}

impl TraitDef {
    /// One declaration, whether or not both sides were decoded from an
    /// image (an image carries a def by value): its dispatchers are
    /// minted per declaration.
    pub(crate) fn same_definition(&self, other: &TraitDef) -> bool {
        self.id == other.id
            && self.pos == other.pos
            && self.supers == other.supers
            && self.sealed == other.sealed
            && self.dispatchers().eq(other.dispatchers())
    }
}

impl ImplDef {
    /// One implementation, whether or not both sides were decoded from
    /// an image: its scope is its own block, or, declared by an
    /// interface, a block every load names alike, so its load's.
    pub fn same_definition(&self, other: &ImplDef) -> bool {
        self.trait_id == other.trait_id
            && self.trait_anchor == other.trait_anchor
            && self.scope == other.scope
            && self.declared == other.declared
            && self.pos == other.pos
            && same_origin(&self.ori, &other.ori)
    }
}

/// Which namespace a resolution serves. Path interiors are always
/// modules; the terminal name's kind decides which preludes apply.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum NameNs {
    Value,
    Type,
    Module,
}

/// What a name in type position names.
pub enum TypeName {
    Def(std::sync::Arc<ResolvedRef>),
    Trait(TraitId),
}

/// Why a type name its scope declares has no definition where it is
/// looked up.
enum Unseen {
    /// Its definition is gone.
    Dead,
    /// Its block or module declares it in a statement not compiled yet.
    Later,
}

/// An explicit name bound by a `use` statement still waiting on a declaration
/// later in the same statement list.
#[derive(Debug, Clone)]
pub struct WaitingUse {
    pub bound: CompactString,
    pub path: CompactString,
    pub values_only: bool,
    pub lead_trait_stmt: Option<usize>,
}

/// A glob `use` statement still waiting on a declaration later in the same
/// statement list.
#[derive(Debug, Clone)]
pub struct WaitingGlob {
    pub path: CompactString,
    pub values_only: bool,
    pub lead_trait_stmt: Option<usize>,
}

/// What the statements a list has still to compile may change of the
/// names read through its level: the modules the list declares, each by
/// its statement's index, whose names a `use` of the list imports, and
/// any `use` statements waiting on those modules or traits of the list.
#[derive(Debug, Default, Clone)]
pub struct Unsettled {
    pub modules: SmallVec<[(usize, CompactString); 8]>,
    pub claimed_modules: SmallVec<[CompactString; 8]>,
    pub waiting_uses: SmallVec<[WaitingUse; 8]>,
    pub waiting_globs: SmallVec<[WaitingGlob; 4]>,
}

impl Unsettled {
    pub fn is_empty(&self) -> bool {
        self.modules.is_empty()
            && self.waiting_uses.is_empty()
            && self.waiting_globs.is_empty()
    }
}

/// A list's [`Unsettled`] and the index of the first statement that has
/// not begun to compile.
pub type OpenList = (Arc<Unsettled>, usize);

/// The refusal of a second declaration of a name in a list: an import of
/// a name the list imports or declares already ([`Env::import`]).
#[derive(Debug)]
pub struct Redeclared(CompactString);

impl fmt::Display for Redeclared {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.write_str(&self.0)
    }
}

impl std::error::Error for Redeclared {}

/// The refusal of a recursive type that passes its parameter back to
/// itself through an alias not defined yet: the list that declares both
/// defines the alias first.
#[derive(Debug)]
pub struct AppliedLate(String);

impl fmt::Display for AppliedLate {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.write_str(&self.0)
    }
}

impl std::error::Error for AppliedLate {}

/// The refusal of a name read through a level whose list may still
/// change it ([`Env::unsettled`]).
#[derive(Debug)]
pub struct ChangesLater(CompactString);

impl fmt::Display for ChangesLater {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.write_str(&self.0)
    }
}

impl std::error::Error for ChangesLater {}

/// Where a scope is, for a message: the root is the top level.
fn in_scope(scope: &ModPath) -> CompactString {
    match &*scope.0 {
        "/" | "" => CompactString::const_new("at the top level"),
        _ => format_compact!("in scope {scope}"),
    }
}

/// What the statement list at `scope` is, for a message.
pub fn scope_kind(scope: &str) -> &'static str {
    if is_block_scope(scope) { "block" } else { "module" }
}

/// Whether `scope` names a body: a path with a generated component, which
/// one compile names and no other.
pub(crate) fn crosses_body(scope: &str) -> bool {
    Path::parts(scope).any(crate::is_block_component)
}

/// True if scope `s` is `prefix` itself or a path descendant of it.
pub fn scope_is_under(s: &str, prefix: &str) -> bool {
    if prefix == "/" || s == prefix {
        return true;
    }
    if !s.starts_with(prefix) {
        return false;
    }
    s.as_bytes().get(prefix.len()).copied() == Some(b'/')
}

/// Iterate the lexical levels of `from` from innermost to the
/// enclosing module root, inclusive.
#[doc(hidden)]
pub fn chain_levels(from: &str) -> impl Iterator<Item = &str> {
    let root = mod_root(from);
    let mut cur = Some(from);
    iter::from_fn(move || {
        let c = cur?;
        cur = if c == root { None } else { Some(Path::dirname(c).unwrap_or("/")) };
        Some(c)
    })
}

/// What the prefix of a `use` path names. A bare keyword anchor
/// (`self`, `super::super`, `package`) resolves along the lexical chain
/// of the scope it is written in, and a `super` anchor may be a block
/// level; everything else is a canonical module.
pub enum UseAnchor<'a> {
    Chain(&'a str),
    Module(ModPath),
}

impl UseAnchor<'_> {
    /// The anchor as a scope path.
    pub fn path(&self) -> ModPath {
        match self {
            Self::Chain(a) => ModPath(Path::from(ArcStr::from(*a))),
            Self::Module(m) => m.clone(),
        }
    }
}

const MAX_IMPORT_DEPTH: usize = 32;

/// One step of completion's search ([`Env::completion_levels`]).
enum Visit<'a> {
    Level(&'a str),
    Import(&'a CompactString, &'a ImportEntry),
}

/// A typedef's parameters with their constraints' type references
/// scoped to `scope`, where the definition is.
#[doc(hidden)]
pub fn scope_params(
    params: &[(TVar, Option<Type>)],
    scope: &ModPath,
) -> Arc<[(TVar, Option<Type>)]> {
    Arc::from_iter(
        params
            .iter()
            .map(|(tv, tc)| (tv.clone(), tc.as_ref().map(|t| t.scope_refs(scope)))),
    )
}

fn collect_candidate_abstracts(
    t: &Type,
    candidates: &IntSet<AbstractId>,
    pinned: &mut IntSet<AbstractId>,
    seen: &mut AddrSet,
) {
    if pinned.len() == candidates.len() {
        return;
    }
    crate::stack::ensure_sufficient(|| match t {
        Type::Abstract { id, params } => {
            if candidates.contains(id) {
                pinned.insert(*id);
            }
            for p in params.iter() {
                collect_candidate_abstracts(p, candidates, pinned, seen);
            }
        }
        Type::TVar(tv) => {
            let parts = tv.peek_if_alive(|addr, c| {
                seen.insert(addr).then(|| {
                    (
                        c.binding.clone(),
                        SmallVec::<[Type; 1]>::from(c.above.all()),
                        c.lower.clone(),
                    )
                })
            });
            if let Some(Some((binding, above, lower))) = parts {
                if let Some(b) = binding {
                    collect_candidate_abstracts(&b, candidates, pinned, seen);
                }
                for c in above.iter() {
                    collect_candidate_abstracts(c, candidates, pinned, seen);
                }
                for l in lower.iter() {
                    collect_candidate_abstracts(l, candidates, pinned, seen);
                }
            }
        }
        Type::Ref(tr) => {
            if let Some(r) = tr.resolved()
                && seen.insert((&*r as *const ResolvedRef).addr())
            {
                collect_candidate_abstracts(r.typ(), candidates, pinned, seen);
                for (_, c) in r.params().iter() {
                    if let Some(c) = c {
                        collect_candidate_abstracts(c, candidates, pinned, seen);
                    }
                }
            }
            for p in tr.params.iter() {
                collect_candidate_abstracts(p, candidates, pinned, seen);
            }
        }
        other => {
            if let Some(n) = other.shared_identity()
                && !seen.insert(n)
            {
                return;
            }
            other.for_each_child(&mut |c| {
                collect_candidate_abstracts(c, candidates, pinned, seen)
            });
        }
    })
}

/// `m` without the entries `keep` refuses.
fn retain<K: Hash + Eq + Clone, V: Clone>(
    m: &Map<K, V>,
    mut keep: impl FnMut(&K, &V) -> bool,
) -> Map<K, V> {
    let gone: LPooled<Vec<K>> =
        m.into_iter().filter(|(k, v)| !keep(k, v)).map(|(k, _)| k.clone()).collect();
    if gone.is_empty() { m.clone() } else { m.remove_many(gone.iter().cloned()) }
}

/// `s` without the members `keep` refuses.
fn retain_set<K: Hash + Eq + Clone>(
    s: &Set<K>,
    mut keep: impl FnMut(&K) -> bool,
) -> Set<K> {
    let gone: LPooled<Vec<K>> = s.into_iter().filter(|k| !keep(k)).cloned().collect();
    if gone.is_empty() { s.clone() } else { s.remove_many(gone.iter().cloned()) }
}

/// Type names declared in a statement list together with the inputs that
/// opened it (empty when untracked, e.g. non-block scopes or decoded images).
#[derive(Clone, Debug, Default)]
pub struct BlockNames {
    pub names: Map<CompactString, ()>,
    pub(crate) owners: SmallVec<[Weak<InputTables>; 1]>,
}

/// What a name means where it is written: the bindings, modules, types
/// and traits each scope declares. A definition and a module keep a
/// snapshot, which [`Env::swap_lexical`] puts in place to compile under.
#[derive(Clone, Debug, Default)]
pub struct Lexical {
    pub binds: Map<ModPath, Map<CompactString, BindId>>,
    pub modules: Set<ModPath>,
    pub typedefs: Map<ModPath, Map<CompactString, TypeDef>>,
    pub traits: Map<ModPath, Map<CompactString, TraitId>>,
    /// The type names each statement list declares (a block, a module's
    /// body, a script), by its scope. A name there is its type before its
    /// declaration too: a block's through `Env::block_types` where an
    /// earlier compile declared it, else it is refused, never an outer
    /// type of the name or one a `use` or a prelude brings. A module's and
    /// a script's are held only while their statements compile.
    pub block_names: Map<ModPath, Arc<BlockNames>>,
    /// The active dynamic module loads this view is inside.
    pub load: ActiveLoads,
    /// The top-level input this view was made in.
    pub input: Option<InputHold>,
    /// What the statement lists open when the view was made had still to
    /// declare ([`Env::unsettled`]): a definition checked under it once
    /// its list has compiled reads no module in it as holding what it
    /// holds now.
    pub open: Map<ModPath, OpenList>,
    /// The kept impl entries ([`Env::kept_impls`]) a dispatch under this
    /// view reads beside those its bindings name, each by a method
    /// binding that keys it: an instance's, named by its caller
    /// ([`Env::name_kept_impls`]); none where it names none. No name
    /// lookup reads it.
    pub kept: Option<Arc<Set<BindId>>>,
}

impl Lexical {
    /// Whether the two are one snapshot, every name meaning in one what
    /// it means in the other; false says nothing.
    pub fn same_snapshot(&self, other: &Self) -> bool {
        self.load.same_snapshot(&other.load)
            && self.binds.ptr_eq(&other.binds)
            && self.modules.ptr_eq(&other.modules)
            && self.typedefs.ptr_eq(&other.typedefs)
            && self.traits.ptr_eq(&other.traits)
            && self.block_names.ptr_eq(&other.block_names)
            && match (&self.kept, &other.kept) {
                (Some(a), Some(b)) => Arc::ptr_eq(a, b),
                (a, b) => a.is_none() && b.is_none(),
            }
    }

    /// This view, a definition's, for an instance a call under `site`
    /// makes. The instance keeps its own load's imports and coherence
    /// scope while also seeing any additional live caller loads' private
    /// impls (and retiring if any of them retires).
    pub fn called_in(&self, site: &ActiveLoads) -> Self {
        let mut view = self.clone();
        view.load = self.load.called_in(site);
        view
    }
}

/// The dynamic module loads active at a lexical view or call site: the
/// load the code was written in (`own`), plus any distinct caller loads
/// whose private impls an instantiated helper may dispatch to (`callers`).
#[derive(Debug, Clone, Default)]
pub struct ActiveLoads {
    pub own: Option<Arc<LoadToken>>,
    callers: Option<Arc<[Arc<LoadToken>]>>,
}

impl ActiveLoads {
    pub fn is_empty(&self) -> bool {
        self.own.is_none() && self.callers.is_none()
    }

    pub fn with_own(&self, load: Arc<LoadToken>) -> Self {
        Self { own: Some(load), callers: self.callers.clone() }
    }

    pub fn is_retired(&self) -> bool {
        self.own.as_ref().is_some_and(|l| l.is_retired())
            || self.callers.as_ref().is_some_and(|cs| cs.iter().any(|l| l.is_retired()))
    }

    pub fn sees_load(&self, other: &LoadToken) -> bool {
        self.own.as_ref().is_some_and(|l| l.is_within(other))
            || self
                .callers
                .as_ref()
                .is_some_and(|cs| cs.iter().any(|l| l.is_within(other)))
    }

    pub fn tokens(&self) -> impl Iterator<Item = &Arc<LoadToken>> {
        self.own.iter().chain(self.callers.iter().flat_map(|cs| cs.iter()))
    }

    pub fn same_snapshot(&self, other: &Self) -> bool {
        let own = match (&self.own, &other.own) {
            (Some(a), Some(b)) => Arc::ptr_eq(a, b),
            (a, b) => a.is_none() && b.is_none(),
        };
        let callers = match (&self.callers, &other.callers) {
            (Some(a), Some(b)) => {
                Arc::ptr_eq(a, b)
                    || (a.len() == b.len()
                        && a.iter().zip(b.iter()).all(|(x, y)| Arc::ptr_eq(x, y)))
            }
            (a, b) => a.is_none() && b.is_none(),
        };
        own && callers
    }

    pub fn called_in(&self, site: &Self) -> Self {
        if site.is_empty() {
            return self.clone();
        }
        let mut extra: LPooled<Vec<Arc<LoadToken>>> = LPooled::take();
        for t in site.tokens() {
            if !self.sees_load(t) && !extra.iter().any(|e| e.is_within(t)) {
                extra.retain(|e| !t.is_within(e));
                extra.push(t.clone());
            }
        }
        if extra.is_empty() {
            return self.clone();
        }
        let mut callers: LPooled<Vec<Arc<LoadToken>>> = LPooled::take();
        if let Some(prev) = &self.callers {
            for p in prev.iter() {
                if !extra.iter().any(|e| e.is_within(p)) {
                    callers.push(p.clone());
                }
            }
        }
        callers.extend(extra.drain(..));
        Self { own: self.own.clone(), callers: Some(Arc::from_iter(callers.drain(..))) }
    }
}

#[derive(Debug, Default)]
struct LoadState {
    types: SmallVec<[AbstractId; 2]>,
    module_load_places: SmallVec<[CompactString; 2]>,
    names: Option<Map<ModPath, ScopeNames>>,
}

/// One load of a dynamic module's source, shared by the lexical view of
/// every definition made in it. Retiring the load invalidates every
/// function value made in it, releases its private abstract types and
/// import snapshot, and wakes standing call sites through `reload_var`.
#[derive(Debug)]
pub struct LoadToken {
    /// The load around the module, when it is declared in one.
    outer: Option<Arc<LoadToken>>,
    /// The dynamic module's scope.
    scope: ModPath,
    /// The load's unique key for private abstract type ids.
    key: ArcStr,
    /// Abstract type names declared in the module's interface (which keep
    /// their stable interface ids across reloads).
    interface: Box<[ArcStr]>,
    /// The synthetic variable fired when this load retires.
    reload_var: BindId,
    /// Set once a reload replaces this load or its module is deleted.
    retired: AtomicBool,
    /// Private abstract type ids minted during this load and the load's
    /// own import tables (while live, so concurrent instances of a function
    /// declaring a dynamic module do not clobber each other's imports).
    state: RwLock<LoadState>,
}

impl LoadToken {
    pub fn new(
        outer: Option<Arc<LoadToken>>,
        scope: ModPath,
        key: ArcStr,
        interface: impl Iterator<Item = ArcStr>,
        reload_var: BindId,
    ) -> Arc<Self> {
        Arc::new(Self {
            outer,
            scope,
            key,
            interface: interface.collect(),
            reload_var,
            retired: AtomicBool::new(false),
            state: RwLock::default(),
        })
    }

    /// The dynamic module's scope.
    pub fn scope(&self) -> &ModPath {
        &self.scope
    }

    /// The variable fired when this load retires.
    pub fn reload_var(&self) -> BindId {
        self.reload_var
    }

    /// Whether this load (or an enclosing load) has been retired.
    pub fn is_retired(&self) -> bool {
        self.retired.load(Ordering::Acquire)
            || self.outer.as_ref().is_some_and(|o| o.is_retired())
    }

    /// Whether this load is `other` or is declared inside it.
    pub fn is_within(&self, other: &LoadToken) -> bool {
        self.chain().any(|b| ptr::eq(b, other))
    }

    fn chain(&self) -> impl Iterator<Item = &LoadToken> {
        iter::successors(Some(self), |b| b.outer.as_deref())
    }

    /// Record this live load's import tables once its compile succeeds.
    pub fn keep_names(&self, names: Map<ModPath, ScopeNames>) {
        self.state.write().names = Some(names);
    }

    fn names_at(&self, level: &str) -> Option<ScopeNames> {
        let own = self.chain().find(|b| scope_is_under(level, &b.scope))?;
        own.state.read().names.as_ref()?.get(level).cloned()
    }

    /// The id `id` of the abstract type `name` declared at `scope` takes
    /// in this view: the key of the innermost load around `scope` whose
    /// interface does not declare it (with `true`), else `(id, false)`.
    fn own_id(&self, scope: &ModPath, name: &str, id: AbstractId) -> (AbstractId, bool) {
        let owner = self.chain().find(|b| {
            scope_is_under(scope, &b.scope)
                && !(b.scope == *scope && b.interface.iter().any(|n| n.as_str() == name))
        });
        let Some(b) = owner else { return (id, false) };
        let base = id;
        let id = base.in_load(&b.key);
        let mut st = b.state.write();
        if !st.types.contains(&id) {
            st.types.push(id);
            id.named_by_load(name, Some(base));
        }
        (id, true)
    }

    pub(crate) fn owns_type(&self, id: AbstractId) -> bool {
        self.state.read().types.contains(&id)
    }

    fn record_module_load_place(&self, place: CompactString) {
        let mut st = self.state.write();
        if !st.module_load_places.contains(&place) {
            st.module_load_places.push(place);
        }
    }

    /// Retire this load, forget its private abstract type names and import
    /// snapshot, and return its private abstract type ids and nested dynamic
    /// module load places for immediate cleanup.
    pub fn retire(&self) -> (SmallVec<[AbstractId; 2]>, SmallVec<[CompactString; 2]>) {
        self.retired.store(true, Ordering::Release);
        let mut st = self.state.write();
        st.names = None;
        let ids = mem::take(&mut st.types);
        let places = mem::take(&mut st.module_load_places);
        for id in &ids {
            id.load_gone();
        }
        (ids, places)
    }
}

/// A trait declaration deleted while a function value named one of its
/// dispatchers, as the registries held it then, for the view that names
/// those dispatchers ([`Env::kept_trait`]). It goes with the last of them.
#[derive(Debug)]
pub struct KeptTrait {
    /// The record, with the defaults its implementation compiled.
    def: Arc<TraitDef>,
    /// An interface's, and the ones its splice into the body minted.
    dispatchers: SmallVec<[BindId; 4]>,
    /// The impl entries the registry held for the record.
    impls: SmallVec<[Arc<ImplDef>; 2]>,
    /// The typedefs the signatures and the heads name, which a
    /// resolution cell holds only weakly.
    _named: Vec<std::sync::Arc<ResolvedRef>>,
}

impl KeptTrait {
    fn new(
        def: Arc<TraitDef>,
        dispatchers: &[BindId],
        impls: SmallVec<[Arc<ImplDef>; 2]>,
    ) -> Self {
        let mut cells: LPooled<AHashSet<usize>> = LPooled::take();
        let mut defs: LPooled<AHashMap<usize, std::sync::Arc<ResolvedRef>>> =
            LPooled::take();
        for m in def.methods.iter() {
            Type::Fn(m.typ.clone()).named_defs(&mut cells, &mut defs)
        }
        for im in impls.iter() {
            im.target.named_defs(&mut cells, &mut defs);
            for tv in im.params.iter() {
                Type::TVar(tv.clone()).named_defs(&mut cells, &mut defs)
            }
        }
        let _named = defs.drain().map(|(_, d)| d).collect();
        Self { def, dispatchers: SmallVec::from_slice(dispatchers), impls, _named }
    }

    /// The bindings a call through one of the dispatchers reaches: the
    /// defaults and the impls' methods.
    fn reached(&self) -> impl Iterator<Item = BindId> {
        let defaults = self.def.methods.iter().filter_map(|m| m.default);
        let methods = self.impls.iter().flat_map(|im| im.methods.into_iter());
        defaults.chain(methods.map(|(_, id)| *id))
    }
}

/// An impl entry given back while its trait's declaration stood, as the
/// registry held it, for the views that name its method bindings
/// ([`Env::keep_impl`]). It goes with the last of them.
#[derive(Debug)]
pub struct KeptImpl {
    im: Arc<ImplDef>,
    /// The typedefs the head names, which a resolution cell holds only
    /// weakly.
    _named: Vec<std::sync::Arc<ResolvedRef>>,
}

impl KeptImpl {
    fn new(im: Arc<ImplDef>) -> Self {
        let mut cells: LPooled<AHashSet<usize>> = LPooled::take();
        let mut defs: LPooled<AHashMap<usize, std::sync::Arc<ResolvedRef>>> =
            LPooled::take();
        im.target.named_defs(&mut cells, &mut defs);
        for tv in im.params.iter() {
            Type::TVar(tv.clone()).named_defs(&mut cells, &mut defs)
        }
        let _named = defs.drain().map(|(_, d)| d).collect();
        Self { im, _named }
    }

    /// Whether `view` names this entry, kept under its method binding
    /// `id`: by its bindings at the entry's scope or by [`Lexical::kept`].
    fn named_by(&self, id: &BindId, view: &Lexical) -> bool {
        let names = |b: &Map<CompactString, BindId>| {
            self.im.methods.into_iter().any(|(n, id)| b.get(n) == Some(id))
        };
        view.kept.as_ref().is_some_and(|k| k.contains(id))
            || view.binds.get(&self.im.scope).is_some_and(names)
    }
}

/// The kept impl entries a view names, each by its scope and the method
/// binding that keys it: what [`Env::name_kept_impls`] reads of a
/// caller's view, held by a call site that binds its callee later.
#[derive(Clone, Debug)]
pub struct KeptView(Box<[(ModPath, BindId)]>);

impl KeptView {
    /// Name these entries in `view`, a definition's, as
    /// [`Env::name_kept_impls`] does for the view they were read from.
    pub fn name_in(&self, view: &mut Lexical) {
        name_kept(self.0.iter().map(|(scope, id)| (scope, *id)), view)
    }
}

fn name_kept<'a>(named: impl Iterator<Item = (&'a ModPath, BindId)>, view: &mut Lexical) {
    for (scope, id) in named {
        if view.binds.get(scope).is_none() {
            Arc::make_mut(view.kept.get_or_insert_default()).insert_cow(id);
        }
    }
}

/// Core's `ErrChain` definition and the typedefs its body names (`Ori`,
/// `Source`, `Pos`), kept reachable for `catch`/`?` syntax even in
/// sandboxed views (`Env::imported_view`) that do not import `core`.
#[doc(hidden)]
#[derive(Clone, Debug)]
pub struct CoreErrChain {
    def: std::sync::Arc<ResolvedRef>,
    _named: Vec<std::sync::Arc<ResolvedRef>>,
}

#[derive(Clone, Debug, Default)]
pub struct Env {
    pub by_id: TrackedMap<BindId, Arc<Bind>>,
    pub byref_chain: TrackedMap<BindId, BindId>,
    pub lexical: Lexical,
    /// Every scope's explicit namespace (imports + globs), keyed by
    /// scope path. A global registry, not lexical state: it survives
    /// `swap_lexical`, so deferred resolution can consult the
    /// defining module's table. A table at a scope that crosses a body
    /// is read only by a view that holds its input
    /// ([`ScopeNames::input`]).
    pub names: TrackedMap<ModPath, ScopeNames>,
    /// Every Graphix-minted abstract type's representation, global;
    /// visibility is decided at lookup.
    pub abstract_reps: TrackedMap<AbstractId, Arc<AbstractRep>>,
    /// Every trait's definition by identity; global.
    pub trait_defs: TrackedMap<TraitId, Arc<TraitDef>>,
    /// Dispatcher binding → the trait method it names; global.
    pub trait_methods: TrackedMap<BindId, TraitMethodRef>,
    /// Anchor binding → the trait it anchors (interface, spliced, or local); global.
    pub trait_anchors: TrackedMap<BindId, TraitId>,
    /// Every trait's implementations; global (scope governs only the
    /// trait's name).
    pub impls: TrackedMap<TraitId, Arc<Vec<Arc<ImplDef>>>>,
    /// The deleted trait declarations function values still dispatch
    /// through, by each dispatcher one names.
    pub kept_traits: TrackedMap<BindId, Arc<KeptTrait>>,
    /// The impl entries given back while their trait's declaration stood,
    /// by each method binding a function value names.
    pub kept_impls: TrackedMap<BindId, Arc<KeptImpl>>,
    /// Generalized bindings (let-bound lambdas, interface `val`s, trait
    /// dispatchers, and the lets nothing writes that hold a lambda in a
    /// data literal) whose signatures a value occurrence instantiates
    /// afresh. A lambda parameter is never here. Global.
    pub poly_binds: TrackedSet<BindId>,
    /// Registered package names, usable as module path roots from
    /// anywhere. Global.
    pub package_roots: TrackedSet<ArcStr>,
    /// Compiled-in packages explicitly overridden from disk (`--package
    /// name=dir`): files under `dir` compiled within scope `/<name>` retain
    /// package-source status for `'builtin` bindings. Never populated for
    /// pure-Graphix `--package` mounts.
    #[doc(hidden)]
    pub package_overrides: Arc<Vec<(ArcStr, PathBuf)>>,
    /// Whether compiles serve an editor, and the IDE side-channels
    /// ([`Ide`]) a check records into.
    pub ide: IdeMode,
    /// The typedefs blocks declare, past their blocks.
    pub block_types: BlockTypes,
    /// What each statement list being compiled has still to bring, by
    /// its scope: a type name is not read through a level a later `use`
    /// or a module declared below may change. Not lexical: a definition
    /// checked under its snapshot once its list has compiled reads what
    /// the list brought.
    #[doc(hidden)]
    pub unsettled: Map<ModPath, OpenList>,
    /// The modules whose undeclared impls this compile task does not
    /// see: its siblings in a run of module checks, which reach each
    /// other only through their interfaces.
    #[doc(hidden)]
    pub hidden_impls: Arc<Vec<ModPath>>,
    /// While recording, each warning printed, as it reaches stderr (a
    /// task's at its join; tasks share their parent's record): a program
    /// image carries its compile's warnings, which a restore prints again
    /// ([`Self::record_warnings`]).
    #[doc(hidden)]
    pub recorded: Arc<WarningRecord>,
    /// Core's `ErrChain` snapshot for sandboxed views whose `/core` was pruned.
    #[doc(hidden)]
    pub core_errchain: Option<Arc<CoreErrChain>>,
}

impl Env {
    /// Whether `ori` at `scope` is the source of a module a registered
    /// package serves: VFS entries of any registered package, or files
    /// under an explicitly overridden compiled package's directory
    /// compiled within that package's scope. No other file, netidx path
    /// or program text is.
    pub fn package_source(&self, ori: &Origin, scope: &str) -> bool {
        match &ori.source {
            Source::Vfs(module) => Path::parts(module)
                .next()
                .is_some_and(|root| self.package_roots.contains(root)),
            Source::File(path) => Path::parts(scope).next().is_some_and(|root| {
                self.package_overrides
                    .iter()
                    .any(|(name, dir)| name.as_str() == root && path.starts_with(dir))
            }),
            Source::Netidx(_) | Source::Program | Source::Unspecified => false,
        }
    }

    /// A copy for a compile task: the global registries record what the
    /// task writes, for [`Self::join`]; the lexical maps are the task's
    /// own, as `with_restored` leaves them.
    #[doc(hidden)]
    pub fn fork(&self) -> Self {
        Self {
            by_id: self.by_id.fork(),
            byref_chain: self.byref_chain.fork(),
            names: self.names.fork(),
            abstract_reps: self.abstract_reps.fork(),
            trait_defs: self.trait_defs.fork(),
            trait_methods: self.trait_methods.fork(),
            trait_anchors: self.trait_anchors.fork(),
            impls: self.impls.fork(),
            kept_traits: self.kept_traits.fork(),
            kept_impls: self.kept_impls.fork(),
            poly_binds: self.poly_binds.fork(),
            package_roots: self.package_roots.fork(),
            package_overrides: self.package_overrides.clone(),
            block_types: self.block_types.clone(),
            ide: self.ide.fork(),
            lexical: self.lexical.clone(),
            unsettled: self.unsettled.clone(),
            hidden_impls: self.hidden_impls.clone(),
            recorded: self.recorded.clone(),
            core_errchain: self.core_errchain.clone(),
        }
    }

    /// Write back what the task `fork` wrote to the global registries.
    #[doc(hidden)]
    pub fn join(&mut self, fork: Self) {
        let Self {
            by_id,
            byref_chain,
            lexical: _,
            names,
            abstract_reps,
            trait_defs,
            trait_methods,
            trait_anchors,
            impls,
            kept_traits,
            kept_impls,
            poly_binds,
            package_roots,
            package_overrides: _,
            block_types: _,
            ide,
            unsettled: _,
            hidden_impls: _,
            recorded: _,
            core_errchain,
        } = fork;
        if self.core_errchain.is_none() {
            self.core_errchain = core_errchain;
        }
        self.by_id.join(by_id);
        self.byref_chain.join(byref_chain);
        self.names.join(names);
        self.abstract_reps.join(abstract_reps);
        self.trait_defs.join(trait_defs);
        self.trait_methods.join(trait_methods);
        self.trait_anchors.join(trait_anchors);
        self.impls.join(impls);
        self.kept_traits.join(kept_traits);
        self.kept_impls.join(kept_impls);
        self.poly_binds.join(poly_binds);
        self.package_roots.join(package_roots);
        self.ide.join(ide, &self.recorded);
    }

    /// A snapshot of the lexical environment, which a definition keeps.
    #[doc(hidden)]
    pub fn lexical(&self) -> Lexical {
        let mut lexical = self.lexical.clone();
        for (level, list) in self.unsettled.iter() {
            lexical.open.insert_cow(level.clone(), list.clone());
        }
        lexical
    }

    /// Exchange the lexical environment with `other`; the global
    /// registries and IDE sinks stay as they are.
    #[doc(hidden)]
    pub fn swap_lexical(&mut self, other: &mut Lexical) {
        mem::swap(&mut self.lexical, other)
    }

    /// Run `f` on the active IDE sink, if any.
    pub fn with_ide(&self, f: impl FnOnce(&mut Ide)) {
        if let Some(ide) = self.ide.sink() {
            f(&mut ide.lock())
        }
    }

    /// A reference written in the source. One a lowering redirected to a
    /// cell of its own is told under the name written there: the binding
    /// that name resolves to, or the cell, when the seq declared the name.
    pub fn push_reference(&self, mut site: ReferenceSite) {
        let Some(sink) = self.ide.sink() else { return };
        if Path::parts(&site.name.0).next() == Some(crate::expr::seq::CORE_ROOT) {
            return;
        }
        if let Some(base) = Path::basename(&site.name.0).filter(|n| is_lowered(n)) {
            let Some(l) = sink.lock().lowered_entry(base).cloned() else { return };
            if !l.sites.contains(&site.pos) {
                return;
            }
            site.name = ModPath::from([l.written.as_str()]);
            if l.decl.is_none() {
                match self.lookup_bind(&site.scope, &site.name) {
                    Ok(Some((_, b))) => site.bind_id = b.id,
                    _ => return,
                }
            }
        }
        sink.lock().references.push(site)
    }

    /// The cell `cell` a seq's lowering made stands for `lowered`.
    pub fn note_lowered(&self, cell: ArcStr, lowered: Lowered) {
        self.with_ide(|ide| ide.note_lowered(cell, lowered))
    }

    pub fn push_module_reference(&self, site: ModuleRefSite) {
        self.with_ide(|ide| ide.module_references.push(site))
    }

    /// Warn about the text `[pos, end)` of `spec`: an error under
    /// `WarningsAreErrors`, else to the IDE sink under a check that has
    /// one, else to stderr.
    pub fn warn(
        &self,
        flags: BitFlags<CFlag>,
        spec: &Expr,
        pos: SourcePosition,
        end: SourcePosition,
        message: impl fmt::Display,
    ) -> Result<()> {
        if flags.contains(CFlag::WarningsAreErrors) {
            return Err(anyhow!("{message}").at(spec));
        }
        self.publish_warning(&spec.ori, pos, end, message);
        Ok(())
    }

    /// [`Self::warn`] about a position no expression stands at.
    pub fn warn_at(
        &self,
        flags: BitFlags<CFlag>,
        ori: &Arc<Origin>,
        pos: SourcePosition,
        end: SourcePosition,
        message: impl fmt::Display,
    ) -> Result<()> {
        if flags.contains(CFlag::WarningsAreErrors) {
            return Err(anyhow!("{message}")
                .context(crate::expr::ParserContext { ori: ori.clone(), pos }));
        }
        self.publish_warning(ori, pos, end, message);
        Ok(())
    }

    fn publish_warning(
        &self,
        ori: &Arc<Origin>,
        pos: SourcePosition,
        end: SourcePosition,
        message: impl fmt::Display,
    ) {
        match self.ide.sink() {
            None => {
                let warning = format_compact!("WARNING at {pos} {ori}: {message}");
                self.ide.print_warning(warning, &self.recorded)
            }
            Some(ide) => ide.lock().warnings.push(Warning {
                pos,
                end,
                ori: ori.clone(),
                message: format_compact!("{message}").as_str().into(),
            }),
        }
    }

    /// Record each warning printed from now until
    /// [`Self::recorded_warnings`].
    pub fn record_warnings(&self) {
        *self.recorded.lock() = Some(vec![])
    }

    /// The warnings printed since [`Self::record_warnings`], ending the
    /// record.
    pub fn recorded_warnings(&self) -> Vec<ArcStr> {
        self.recorded.lock().take().unwrap_or_default()
    }

    /// Print again warnings a compile printed ([`Self::recorded_warnings`]).
    pub fn replay_warnings(&self, warnings: &[ArcStr]) {
        for w in warnings {
            self.ide.print_warning(CompactString::from(w.as_str()), &self.recorded)
        }
    }

    pub fn push_field_ref(&self, site: FieldRefSite) {
        self.with_ide(|ide| ide.field_refs.push(site))
    }

    pub fn push_scope_map_entry(&self, entry: ScopeMapEntry) {
        self.with_ide(|ide| ide.scope_map.push(entry))
    }

    pub fn push_type_ref(&self, site: TypeRefSite) {
        self.with_ide(|ide| ide.push_type_ref(site))
    }

    /// The canonical name `def` was declared under in its canonical scope,
    /// falling back to the basename of `written` if no declaration matches.
    pub(crate) fn canonical_typedef_name(
        &self,
        def: &ResolvedRef,
        written: &ModPath,
    ) -> CompactString {
        let key = def.def_key();
        if let Some(defs) = self.lexical.typedefs.get(def.canonical_scope())
            && let Some((name, _)) = defs.iter().find(|(_, td)| td.def.def_key() == key)
        {
            return name.clone();
        }
        if let Some(sink) = self.ide.sink() {
            let ide = sink.lock();
            if let Some((_, name, _)) =
                ide.typedefs.iter().rev().find(|(scope, _, td)| {
                    scope == def.canonical_scope() && td.def.def_key() == key
                })
            {
                return name.clone();
            }
        }
        Path::basename(&written.0).unwrap_or(&written.0).into()
    }

    /// Record, for the IDE, that `name`, written at `pos` in `scope`,
    /// names `td`.
    pub fn push_typedef_ref(
        &self,
        td: &ResolvedRef,
        name: &ModPath,
        scope: &ModPath,
        pos: SourcePosition,
        ori: &Arc<Origin>,
    ) {
        if self.ide.is_lsp() {
            self.push_type_ref(TypeRefSite {
                pos,
                ori: ori.clone(),
                scope: scope.clone(),
                name: name.clone(),
                canonical_scope: td.canonical_scope().clone(),
                canonical_name: self.canonical_typedef_name(td, name),
            })
        }
    }

    pub fn push_sig_link(&self, link: SigImplLink) {
        self.with_ide(|ide| ide.sig_links.push(link))
    }

    pub fn push_type_sig_link(&self, link: TypeSigImplLink) {
        self.with_ide(|ide| ide.type_sig_links.push(link))
    }

    /// Keep the trait `tid` nameable where it is declared: a dynamic
    /// module implements the traits its interface declares impls of.
    pub fn grant_trait(&mut self, tid: TraitId) {
        if let Some(d) = self.trait_defs.get(&tid) {
            let (scope, name) = (d.scope.clone(), CompactString::from(d.name.as_str()));
            self.keep_module_path(&scope, true);
            self.lexical.traits.get_or_default_cow(scope).insert_cow(name, tid);
        }
    }

    /// Keep `path`'s enclosing modules, and `path` itself when `inclusive`,
    /// as modules a qualified path can descend through, without their
    /// contents.
    fn keep_module_path(&mut self, path: &str, inclusive: bool) {
        let mut cur = match inclusive {
            true => Some(path),
            false => Path::dirname(path),
        };
        while let Some(p) = cur
            && p != "/"
        {
            self.lexical.modules.insert_cow(ModPath(Path::from(ArcStr::from(p))));
            cur = Path::dirname(p);
        }
    }

    /// The view a dynamic module's body compiles under: of everything this
    /// one names, only what `imports`, its interface's at `scope`, bring.
    /// An imported name keeps every kind it has at its level, with what is
    /// under it (a module's contents, a trait's scope); a glob keeps a
    /// level's own names and the modules it declares, never a package. A
    /// package imported under its own name leaves no entry, the prelude
    /// naming it already: `packages` holds those.
    pub fn imported_view(
        &self,
        scope: &ModPath,
        imports: Option<&ScopeNames>,
        packages: impl IntoIterator<Item = ModPath>,
    ) -> Self {
        let level = |l: &str| ModPath(Path::from(ArcStr::from(l)));
        let mut under: LPooled<AHashSet<ModPath>> = packages.into_iter().collect();
        let mut globbed: LPooled<AHashSet<ModPath>> = LPooled::take();
        let mut names: LPooled<AHashMap<ModPath, LPooled<AHashSet<CompactString>>>> =
            LPooled::take();
        if let Some(table) = imports {
            for (_, e) in table.imports.iter() {
                let mut keep = |l: &str| {
                    names.entry(level(l)).or_default().insert(e.name.clone());
                    if !(e.keyword_anchored && self.is_package_at(l, e.name.as_str())) {
                        under.insert(ModPath(level(l).0.append(e.name.as_str())));
                    }
                };
                match e.keyword_anchored {
                    true => chain_levels(&e.scope).for_each(&mut keep),
                    false => keep(&e.scope),
                }
            }
            for g in table.globs.iter() {
                match g {
                    Glob::Module(m) => globbed.extend([m.clone()]),
                    Glob::Chain(m) => globbed.extend(chain_levels(m).map(level)),
                }
            }
        }
        // a glob of `l` brings the modules `l` declares, with what is
        // under them, but for a package and this module
        let declared_in = |l: &ModPath, k: &ModPath| {
            let (ls, ks): (&str, &str) = (l.0.as_ref(), k.0.as_ref());
            let child = match ks.strip_prefix(ls) {
                Some(rest) if ks != ls => {
                    rest.trim_start_matches('/').split('/').next().unwrap_or("")
                }
                _ => return false,
            };
            scope_is_under(ks, ls)
                && !crate::is_block_component(child)
                && !self.is_package_at(ls, child)
                && !scope_is_under(ks, scope)
        };
        let whole = |k: &ModPath| {
            globbed.contains(k)
                || under.iter().any(|m| scope_is_under(k, m))
                || globbed.iter().any(|l| declared_in(l, k))
        };
        let kept = |k: &ModPath| whole(k) || names.contains_key(k);
        let mut t = self.clone();
        t.core_errchain =
            self.capture_core_errchain().or_else(|| self.core_errchain.clone());
        t.lexical.modules = retain_set(&self.lexical.modules, whole);
        t.lexical.binds = retain(&self.lexical.binds, |k, _| kept(k));
        t.lexical.typedefs = retain(&self.lexical.typedefs, |k, _| kept(k));
        t.lexical.traits = retain(&self.lexical.traits, |k, _| kept(k));
        t.lexical.block_names = retain(&self.lexical.block_names, |k, _| kept(k));
        for (l, ns) in names.iter().filter(|(l, _)| !whole(l)) {
            fn only<V: Clone>(
                m: &mut Map<ModPath, Map<CompactString, V>>,
                l: &ModPath,
                ns: &AHashSet<CompactString>,
            ) {
                if let Some(vals) = m.get_mut_cow(l) {
                    *vals = retain(vals, |n, _| ns.contains(n));
                }
            }
            only(&mut t.lexical.binds, l, ns);
            only(&mut t.lexical.typedefs, l, ns);
            only(&mut t.lexical.traits, l, ns);
            if let Some(bn) = t.lexical.block_names.get_mut_cow(l) {
                Arc::make_mut(bn).names = retain(&bn.names, |n, _| ns.contains(n));
            }
        }
        for m in under.iter().chain(globbed.iter()).chain(names.keys()) {
            t.keep_module_path(mod_root(m), self.lexical.modules.contains(mod_root(m)));
        }
        // a block's types are named through `block_types` wherever the
        // view lists no names for the block, so each block around the
        // module lists what the imports bring of it, if nothing
        let mut around = Path::dirname(&**scope);
        while let Some(l) = around {
            let at = level(l);
            if is_block_scope(l) && !whole(&at) {
                let brought =
                    |n: &CompactString| names.get(&at).is_some_and(|ns| ns.contains(n));
                let listed = match self.lexical.block_names.get(l) {
                    Some(declared) => BlockNames {
                        names: retain(&declared.names, |n, _| brought(n)),
                        owners: declared.owners.clone(),
                    },
                    None => {
                        let mut listed = Map::new();
                        for n in names.get(&at).into_iter().flat_map(|ns| ns.iter()) {
                            if self.block_types.find(l, n).is_some() {
                                listed.insert_cow(n.clone(), ());
                            }
                        }
                        BlockNames { names: listed, owners: SmallVec::new() }
                    }
                };
                t.lexical.block_names.insert_cow(at, Arc::new(listed));
            }
            around = Path::dirname(l);
        }
        t
    }

    /// The current package root of `scope`: `/pkg` when the first
    /// path component names a registered package, else `/` (the program
    /// is the package).
    pub fn package_root<'a>(&self, scope: &'a str) -> &'a str {
        match Path::parts(scope).next() {
            Some(first) if self.package_roots.contains(first) => {
                &scope[..1 + first.len()]
            }
            _ => "/",
        }
    }

    /// The scope a path's leading keywords name from `scope`: `self`,
    /// `package` or a run of `super`; `None` unless `lead` is exactly one.
    pub fn path_anchor<'a>(
        &self,
        scope: &'a str,
        lead: &[&str],
    ) -> Result<Option<&'a str>> {
        Ok(match lead {
            ["self"] => Some(mod_root(scope)),
            ["package"] => Some(self.package_root(scope)),
            [_, ..] if lead.iter().all(|s| *s == "super") => {
                Some(self.super_anchor(scope, lead.len())?)
            }
            _ => None,
        })
    }

    /// The scope `k` levels of `super` above the module enclosing
    /// `scope`: one `super` is the scope surrounding the module's
    /// declaration (possibly a block level). Errors on a step above
    /// the package root.
    pub fn super_anchor<'a>(&self, scope: &'a str, k: usize) -> Result<&'a str> {
        let mut anchor = scope;
        for _ in 0..k {
            let m = mod_root(anchor);
            let at_root = m == "/"
                || (Path::dirname(m).is_none()
                    && Path::basename(m)
                        .map(|b| self.package_roots.contains(b))
                        .unwrap_or(false));
            if at_root {
                bail!("`super` goes above the package root")
            }
            anchor = Path::dirname(m).unwrap_or("/");
        }
        Ok(anchor)
    }

    /// Consult one lexical level for `n`: its own declarations (via
    /// `f`), then, iff `origin` is inside the level's module, its
    /// explicit imports and its globs (two globs providing one name is
    /// an error at use). Where `settle`, a name the level does not hold
    /// yet is refused while a statement its list has still to compile may
    /// bring it there ([`Self::unsettled`]): it is never read from a
    /// glob such a statement may shadow, or from outside the level.
    fn lookup_at<T>(
        &self,
        origin: &str,
        level: &str,
        n: &str,
        ns: NameNs,
        depth: usize,
        settle: bool,
        f: &mut impl FnMut(&str, &str, bool) -> Option<T>,
    ) -> Result<Option<T>> {
        let inside = scope_is_under(origin, mod_root(level));
        self.lookup_in(origin, level, inside, n, ns, depth, settle, true, f)
    }

    /// [`Self::lookup_at`], with whether `origin` is inside the level's
    /// module already known: one chain's levels share their module.
    fn lookup_in<T>(
        &self,
        origin: &str,
        level: &str,
        inside: bool,
        n: &str,
        ns: NameNs,
        depth: usize,
        settle: bool,
        pkg_ok: bool,
        f: &mut impl FnMut(&str, &str, bool) -> Option<T>,
    ) -> Result<Option<T>> {
        if let Some(t) = f(level, n, pkg_ok) {
            return Ok(Some(t));
        }
        if !inside {
            return Ok(None);
        }
        let kind = || scope_kind(level);
        let open_at = (settle
            && (!self.unsettled.is_empty() || !self.lexical.open.is_empty()))
        .then(|| self.unsettled.get(level).or_else(|| self.lexical.open.get(level)))
        .flatten();
        if let Some((l, from)) = open_at {
            for wu in l.waiting_uses.iter() {
                if wu.bound.as_str() == n
                    && (!wu.values_only || ns == NameNs::Value)
                    && wu.lead_trait_stmt.is_none_or(|si| si >= *from)
                {
                    return Err(anyhow!(ChangesLater(format_compact!(
                        "{n} names what a `use` of this {kind} (`use {}`) imports \
                         from a declaration later in this {kind}: declare it before \
                         the name's first use",
                        wu.path,
                        kind = kind()
                    ))));
                }
            }
        }
        let kept = self
            .lexical
            .load
            .own
            .as_ref()
            .and_then(|b| b.names_at(level))
            .or_else(|| self.displaced_at(level));
        let mut later_module = None;
        if let Some(sn) = kept.as_ref().or_else(|| self.names.get(level)) {
            debug_assert!(
                sn.held_by(self.lexical.input.as_ref()) || !crosses_body(level),
                "{n} is looked up from {origin} through the import table at \
                 {level} by a view made in another input"
            );
            if depth > MAX_IMPORT_DEPTH {
                bail!("import chain too deep resolving `{n}` (import cycle?)")
            }
            if let Some(e) = sn.imports.get(n) {
                let hit = if e.keyword_anchored {
                    self.chain_lookup(
                        origin,
                        &e.scope,
                        &e.name,
                        ns,
                        depth + 1,
                        settle,
                        f,
                    )?
                } else {
                    self.lookup_at(origin, &e.scope, &e.name, ns, depth + 1, settle, f)?
                };
                if let Some(t) = hit {
                    e.used.store(true, Ordering::Relaxed);
                    return Ok(Some(t));
                }
                if settle
                    && !e.keyword_anchored
                    && let Some(m) = self.unsettled_module(&e.scope)
                {
                    return Err(anyhow!(ChangesLater(format_compact!(
                        "{n} names what a `use` of this {kind} imports from module \
                         {}, which a later statement declares: declare the module \
                         before the name's first use",
                        written_level(m),
                        kind = kind()
                    ))));
                }
                // A kind-miss on an import falls through to globs
                // (`use gui::text::{self, *}`).
            }
            let mut found: Option<(&str, T)> = None;
            for g in sn.globs.iter() {
                if settle
                    && let Glob::Module(m) = g
                    && let Some(m) = self.unsettled_module(m)
                {
                    later_module = Some(m);
                    continue;
                }
                if let Some((at, t)) = g.find(n, &mut |lvl, name| f(lvl, name, false)) {
                    match &found {
                        None => found = Some((at, t)),
                        Some((first, _)) if *first == at => (),
                        Some((first, _)) => bail!(
                            "`{n}` is ambiguous: both {} and {} provide it; \
                             import one explicitly",
                            written_level(first),
                            written_level(at)
                        ),
                    }
                }
            }
            if let Some((_, t)) = found {
                return Ok(Some(t));
            }
        }
        if let Some(m) = later_module {
            return Err(anyhow!(ChangesLater(format_compact!(
                "{n} may name what a glob `use` of this {kind} imports from module \
                 {}, which a later statement declares: declare the module before \
                 the name's first use",
                written_level(m),
                kind = kind()
            ))));
        }
        if let Some((l, from)) = open_at {
            for wg in l.waiting_globs.iter() {
                if (!wg.values_only || ns == NameNs::Value)
                    && wg.lead_trait_stmt.is_none_or(|si| si >= *from)
                {
                    return Err(anyhow!(ChangesLater(format_compact!(
                        "{n} may name what a glob `use` of this {kind} (`use {}`) \
                         imports from a declaration later in this {kind}: declare it \
                         before the name's first use",
                        wg.path,
                        kind = kind()
                    ))));
                }
            }
        }
        Ok(None)
    }

    /// Whether the list being compiled at `level` declares a module named
    /// `name`, and registered its path before its statements compiled.
    pub fn list_declares_module(&self, level: &str, name: &str) -> bool {
        self.unsettled
            .get(level)
            .is_some_and(|(l, _)| l.modules.iter().any(|(_, k)| k.as_str() == name))
    }

    /// Consume the pre-declaration of module `name` at `level`, returning
    /// `true` at most once so a second module compiled at the same path
    /// hits the duplicate guard.
    pub fn claim_predeclared_module(&mut self, level: &str, name: &str) -> bool {
        let Some((l, _)) = self.unsettled.get_mut_cow(level) else { return false };
        if !l.modules.iter().any(|(_, k)| k.as_str() == name)
            || l.claimed_modules.iter().any(|k| k.as_str() == name)
        {
            return false;
        }
        Arc::make_mut(l).claimed_modules.push(name.into());
        true
    }

    /// Replace the still-waiting `use` entries recorded for the open list
    /// at `scope` after one or more waiting `use` statements were installed.
    pub fn update_waiting_uses(
        &mut self,
        scope: &ModPath,
        uses: SmallVec<[WaitingUse; 8]>,
        globs: SmallVec<[WaitingGlob; 4]>,
    ) {
        if let Some((l, _)) = self.unsettled.get_mut_cow(scope) {
            let u = Arc::make_mut(l);
            u.waiting_uses = uses;
            u.waiting_globs = globs;
        }
    }

    /// The module at or around `m` that a list being compiled declares
    /// in a statement it has not reached: nothing it holds is known yet.
    fn unsettled_module<'a>(&self, m: &'a str) -> Option<&'a str> {
        if self.unsettled.is_empty() && self.lexical.open.is_empty() {
            return None;
        }
        let mut at = m;
        while at != "/" {
            let parent = Path::dirname(at).unwrap_or("/");
            let name = Path::basename(at)?;
            if let Some((l, from)) =
                self.unsettled.get(parent).or_else(|| self.lexical.open.get(parent))
                && l.modules.iter().any(|(i, k)| i >= from && k.as_str() == name)
            {
                return Some(at);
            }
            at = parent;
        }
        None
    }

    /// [`Self::lookup_at`] over every level from `from` up to its
    /// module root, inclusive.
    fn chain_lookup<T>(
        &self,
        origin: &str,
        from: &str,
        n: &str,
        ns: NameNs,
        depth: usize,
        settle: bool,
        f: &mut impl FnMut(&str, &str, bool) -> Option<T>,
    ) -> Result<Option<T>> {
        let inside = scope_is_under(origin, mod_root(from));
        for level in chain_levels(from) {
            if let Some(t) =
                self.lookup_in(origin, level, inside, n, ns, depth, settle, false, f)?
            {
                return Ok(Some(t));
            }
        }
        Ok(None)
    }

    /// Whether `n` at `lvl` names a registered package root (from the
    /// package prelude, never a submodule declared at `/`).
    fn is_package_at(&self, lvl: &str, n: &str) -> bool {
        lvl == "/" && self.package_roots.contains(n)
    }

    /// The module `lvl/n`, if there is one.
    fn module_at(&self, lvl: &str, n: &str) -> Option<ModPath> {
        let mut p: LPooled<String> = LPooled::take();
        p.push_str(lvl);
        if !n.is_empty() {
            if !lvl.ends_with('/') {
                p.push('/');
            }
            p.push_str(n);
        }
        self.lexical.modules.get(p.as_str()).cloned()
    }

    /// Resolve the single segment `seg` as a module from `scope`: the
    /// lexical chain, then the package prelude, then the core prelude.
    fn resolve_module_seg(
        &self,
        scope: &str,
        seg: &str,
        settle: bool,
    ) -> Result<Option<ModPath>> {
        let mut f = |lvl: &str, n: &str, pkg_ok: bool| {
            (pkg_ok || !self.is_package_at(lvl, n))
                .then(|| self.module_at(lvl, n))
                .flatten()
        };
        if let Some(p) =
            self.chain_lookup(scope, scope, seg, NameNs::Module, 0, settle, &mut f)?
        {
            return Ok(Some(p));
        }
        // A dynamic module's view may keep `/sys/net` without `/sys`: the
        // descent gates, not the root.
        if self.package_roots.contains(seg) {
            return Ok(Some(ModPath(Path::root().append(seg))));
        }
        Ok(self.module_at("/core", seg))
    }

    /// One qualified-path descent step: `seg` as a module within `cur`
    /// (its imports/globs visible iff `origin` is inside it).
    fn descend_step(
        &self,
        origin: &str,
        cur: &str,
        seg: &str,
        settle: bool,
    ) -> Result<Option<ModPath>> {
        self.lookup_at(origin, cur, seg, NameNs::Module, 0, settle, &mut |lvl, n, _| {
            self.module_at(lvl, n)
        })
    }

    /// Resolve `name`, written at `scope`: `f` is consulted with
    /// candidate `(module_scope, base_name)` pairs in precedence order
    /// and the first `Some` wins. Errors are structural: an ambiguous
    /// glob name, a `super` past the root, a missing interior module.
    pub fn resolve_visible<T>(
        &self,
        scope: &ModPath,
        name: &ModPath,
        ns: NameNs,
        f: impl FnMut(&str, &str) -> Option<T>,
    ) -> Result<Option<T>> {
        self.resolve_path(scope, name, ns, false, f)
    }

    /// [`Self::resolve_visible`]; where `settle`, a name a statement not
    /// compiled yet may change at a level on the way is refused there
    /// ([`Self::lookup_at`]).
    fn resolve_path<T>(
        &self,
        scope: &ModPath,
        name: &ModPath,
        ns: NameNs,
        settle: bool,
        mut f: impl FnMut(&str, &str) -> Option<T>,
    ) -> Result<Option<T>> {
        let parts: LPooled<Vec<&str>> = Path::parts(&**name).collect();
        let Some((&base, _)) = parts.split_last() else { return Ok(None) };
        let n_super = parts.iter().take_while(|s| **s == "super").count();
        let mut f = |lvl: &str, n: &str, pkg_ok: bool| {
            (ns != NameNs::Module || pkg_ok || !self.is_package_at(lvl, n))
                .then(|| f(lvl, n))
                .flatten()
        };
        if parts.len() == 2 && parts[0] == crate::expr::seq::CORE_ROOT {
            return Ok(f("/core", base, true));
        }
        // A bare `self` in value position is the receiver binding;
        // only `self::x` is the path keyword.
        if parts.len() == 1 && base == "self" && ns == NameNs::Value {
            return self.chain_lookup(scope, scope, base, ns, 0, settle, &mut f);
        }
        let lead = match parts[0] {
            "self" | "package" => 1,
            "super" => n_super,
            _ => 0,
        };
        if lead == parts.len() {
            bail!("a path must name something below self/super/package")
        }
        if let Some(kw) =
            parts[lead..].iter().find(|s| matches!(**s, "self" | "super" | "package"))
        {
            bail!("`{kw}` is only legal leading a path")
        }
        let interior = &parts[lead..parts.len() - 1];
        let anchor: &str = match self.path_anchor(scope, &parts[..lead])? {
            Some(anchor) => anchor,
            None if parts.len() == 1 => {
                if let Some(t) =
                    self.chain_lookup(scope, scope, base, ns, 0, settle, &mut f)?
                {
                    return Ok(Some(t));
                }
                if ns == NameNs::Module && self.package_roots.contains(base) {
                    if let Some(t) = f("/", base, true) {
                        return Ok(Some(t));
                    }
                }
                return Ok(f("/core", base, false));
            }
            None => match self.resolve_module_seg(scope, parts[0], settle)? {
                Some(m) => {
                    let m = self.descend(scope, m, &interior[1..], settle)?;
                    return self.lookup_at(scope, &m, base, ns, 0, settle, &mut f);
                }
                None => return Ok(None),
            },
        };
        // `super::x` resolves along the anchor's own chain (a super
        // anchor may be a block level). No preludes for keyword roots.
        if interior.is_empty() {
            return self.chain_lookup(scope, anchor, base, ns, 0, settle, &mut f);
        }
        let first = match self.chain_lookup(
            scope,
            anchor,
            interior[0],
            NameNs::Module,
            0,
            settle,
            &mut |lvl, n, pkg_ok| {
                (pkg_ok || !self.is_package_at(lvl, n))
                    .then(|| self.module_at(lvl, n))
                    .flatten()
            },
        )? {
            Some(m) => m,
            None => bail!("no module `{}` in `{anchor}`", interior[0]),
        };
        let m = self.descend(scope, first, &interior[1..], settle)?;
        self.lookup_at(scope, &m, base, ns, 0, settle, &mut f)
    }

    /// Walk `segs` down from module `cur`, erroring on a missing
    /// step.
    fn descend(
        &self,
        origin: &ModPath,
        cur: ModPath,
        segs: &[&str],
        settle: bool,
    ) -> Result<ModPath> {
        let mut m = cur;
        for seg in segs {
            match self.descend_step(origin, &m, seg, settle)? {
                Some(next) => m = next,
                None => bail!("no module `{seg}` in `{m}`"),
            }
        }
        Ok(m)
    }

    pub fn lookup_bind(
        &self,
        scope: &ModPath,
        name: &ModPath,
    ) -> Result<Option<(&ModPath, &Bind)>> {
        self.resolve_path(scope, name, NameNs::Value, true, |scope, name| {
            self.lexical.binds.get_full(scope).and_then(|(scope, vars)| {
                vars.get(name)
                    .and_then(|bid| self.by_id.get(bid).map(|bind| (scope, &**bind)))
            })
        })
    }

    /// The typedef a name in type position means at `scope`, as
    /// [`Self::resolve_type_name`] reads it; `None` where it names a trait
    /// or nothing.
    pub fn lookup_typedef(
        &self,
        scope: &ModPath,
        name: &ModPath,
    ) -> Result<Option<std::sync::Arc<ResolvedRef>>> {
        Ok(match self.resolve_type_name(scope, name)? {
            Some(TypeName::Def(d)) => Some(d),
            Some(TypeName::Trait(_)) | None => None,
        })
    }

    /// Resolve a trait NAME written at `scope` — declaration, import,
    /// or prelude, like a type name.
    pub fn lookup_trait(
        &self,
        scope: &ModPath,
        name: &ModPath,
    ) -> Result<Option<TraitId>> {
        self.resolve_path(scope, name, NameNs::Type, true, |scope, name| {
            self.lexical.traits.get(scope).and_then(|m| m.get(name)).copied()
        })
    }

    /// Snapshot core's `ErrChain` definition and the typedefs its body names
    /// so sandboxed views can expand synthetic `ErrChain` refs without
    /// importing `core`.
    pub(crate) fn capture_core_errchain(&self) -> Option<Arc<CoreErrChain>> {
        static CORE: std::sync::LazyLock<ModPath> =
            std::sync::LazyLock::new(|| ModPath::from(["core"]));
        let td = self.lexical.typedefs.get(&*CORE)?.get("ErrChain")?;
        let mut seen: LPooled<AddrSet> = LPooled::take();
        td.def.typ().seed_refs_seen(self, &mut seen);
        let mut cells: LPooled<AHashSet<usize>> = LPooled::take();
        let mut defs: LPooled<AHashMap<usize, std::sync::Arc<ResolvedRef>>> =
            LPooled::take();
        td.def.typ().named_defs(&mut cells, &mut defs);
        defs.insert(std::sync::Arc::as_ptr(&td.def) as usize, td.def.clone());
        let _named = defs.drain().map(|(_, d)| d).collect();
        Some(Arc::new(CoreErrChain { def: td.def.clone(), _named }))
    }

    pub(crate) fn core_errchain_def(&self) -> Option<std::sync::Arc<ResolvedRef>> {
        self.core_errchain.as_ref().map(|c| c.def.clone())
    }

    /// Whether `r` is core's `ErrChain`, under whatever name it was
    /// reached.
    pub(crate) fn is_core_errchain(&self, r: &ResolvedRef) -> bool {
        static CORE: std::sync::LazyLock<ModPath> =
            std::sync::LazyLock::new(|| ModPath::from(["core"]));
        if let Some(c) = &self.core_errchain
            && c.def.def_key() == r.def_key()
        {
            return true;
        }
        if r.canonical_scope() != &*CORE {
            return false;
        }
        self.lexical
            .typedefs
            .get(&*CORE)
            .and_then(|defs| defs.get("ErrChain"))
            .is_some_and(|td| td.def.def_key() == r.def_key())
    }

    /// The trait a type reference names, if it names one rather than a
    /// typedef (a filled resolution cell never re-resolves).
    pub fn trait_of_ref(&self, tr: &TypeRef) -> Option<TraitId> {
        match tr.peek_target(self) {
            Peeked::Trait(id) => Some(id),
            Peeked::Def(_) | Peeked::Dead(_) | Peeked::Unresolved => None,
        }
    }

    /// [`Self::trait_of_ref`] for a reader that takes a trait for a bound
    /// as it compiles, where a type waits for the check: a name that means
    /// a trait as the scopes stand and that a statement not compiled yet
    /// may change is refused ([`Self::open_list`]).
    pub fn settled_trait_of_ref(&self, tr: &TypeRef) -> Result<Option<TraitId>> {
        match tr.cell_state() {
            CellState::Trait(id) => return Ok(Some(id)),
            CellState::Def(_) | CellState::Dead(_) => return Ok(None),
            CellState::Open => (),
        }
        let e = match self.resolve_type_name(&tr.scope, &tr.name) {
            Ok(Some(TypeName::Trait(id))) => return Ok(Some(id)),
            Ok(_) => return Ok(None),
            Err(e) if e.is::<ChangesLater>() => e,
            Err(_) => return Ok(None),
        };
        let stands =
            self.resolve_path(&tr.scope, &tr.name, NameNs::Type, false, |s, n| {
                self.type_name_at(s, n)
            });
        match stands {
            Ok(Some(Ok(TypeName::Trait(_)))) => Err(e),
            _ => Ok(None),
        }
    }

    /// What a name in type position means at `scope`: the first typedef
    /// or trait of that name along the lookup chain, so a closer one of
    /// either kind shadows a farther one of the other. A name a statement
    /// not compiled yet may change is refused: one its list declares
    /// below, and one a later `use` or a module declared below may bring
    /// to a level on the way ([`Self::open_list`]).
    pub fn resolve_type_name(
        &self,
        scope: &ModPath,
        name: &ModPath,
    ) -> Result<Option<TypeName>> {
        let mut kind = "";
        let hit = self.resolve_path(scope, name, NameNs::Type, true, |s, n| {
            let hit = self.type_name_at(s, n)?;
            kind = scope_kind(s);
            Some(hit)
        })?;
        match hit {
            None => Ok(None),
            Some(Ok(t)) => Ok(Some(t)),
            Some(Err(Unseen::Dead)) => {
                bail!("type `{name}` outlived its definition in `{scope}`")
            }
            Some(Err(Unseen::Later)) => bail!(
                "{name} names the type a later statement of this {kind} declares: \
                 declare it before its first use"
            ),
        }
    }

    /// The typedef or trait `n` names at the one level `s`.
    fn type_name_at(&self, s: &str, n: &str) -> Option<Result<TypeName, Unseen>> {
        if let Some(d) = self.lexical.typedefs.get(s).and_then(|m| m.get(n)) {
            return Some(Ok(TypeName::Def(d.def.clone())));
        }
        if let Some(id) = self.lexical.traits.get(s).and_then(|m| m.get(n)) {
            return Some(Ok(TypeName::Trait(*id)));
        }
        let later = match self.lexical.block_names.get(s) {
            Some(bn) if bn.names.get(n).is_none() => return None,
            Some(_) => Some(Err(Unseen::Later)),
            None => None,
        };
        if !is_block_scope(s) {
            return later;
        }
        match self.block_types.find(s, n) {
            Some(BlockHit::Live(def)) => Some(Ok(TypeName::Def(def))),
            Some(BlockHit::Dead) => Some(Err(Unseen::Dead)),
            None => later,
        }
    }

    /// Where the written name `tr` means a type its block or module
    /// declares below it while the name means something else at that
    /// scope's door (an outer type or trait, an import, a prelude's): what
    /// its reader is told. A name already resolved to a trait or to
    /// another definition means that one: no note.
    pub fn later_block_type_note(&self, tr: &TypeRef) -> Option<CompactString> {
        let (Some(pos), Some(ori)) = (tr.pos, &tr.ori) else { return None };
        if !matches!(tr.cell_state(), CellState::Open | CellState::Def(_)) {
            return None;
        }
        let mut level = CompactString::default();
        let hit = self
            .resolve_visible(&tr.scope, &tr.name, NameNs::Type, |s, n| {
                let hit = self.type_name_at(s, n)?;
                level = CompactString::from(s);
                Some(hit)
            })
            .ok()??;
        let named = tr.def_key();
        let declared = match hit {
            Err(Unseen::Later) if named.is_none() => None,
            Ok(TypeName::Def(d))
                if same_origin(d.ori(), ori)
                    && d.pos() > pos
                    && named.is_none_or(|k| k == d.def_key()) =>
            {
                Some(d.pos())
            }
            Ok(_) | Err(Unseen::Later | Unseen::Dead) => return None,
        };
        let other = self
            .resolve_visible(&tr.scope, &tr.name, NameNs::Type, |s, n| {
                if s == level { None } else { self.type_name_at(s, n)?.ok() }
            })
            .ok()??;
        let (opos, oori) = match &other {
            TypeName::Def(o) => (o.pos(), o.ori().clone()),
            TypeName::Trait(id) => {
                let t = self.trait_def(*id)?;
                (t.pos, t.ori.clone())
            }
        };
        let at = declared.map(|p| format_compact!(", at {p}")).unwrap_or_default();
        let elsewhere = match same_origin(&oori, ori) {
            true => CompactString::default(),
            false => format_compact!(" in {}", oori.source),
        };
        let name = &tr.name;
        let kind = scope_kind(&level);
        Some(format_compact!(
            "`{name}` here names the type this {kind} declares below it{at}, not the \
             `{name}` declared at {opos}{elsewhere}: a name a {kind} declares is its \
             type throughout the {kind}"
        ))
    }

    /// Declare trait `name` in `scope`: one dispatcher per method at
    /// `scope::name::method`, recorded in `trait_methods`, and the
    /// definition registered globally. The first registration of an
    /// identity is the definition of record.
    pub fn deftrait(
        &mut self,
        scope: &ModPath,
        name: &ArcStr,
        supers: &[TraitId],
        sealed: bool,
        methods: impl Iterator<Item = TraitMethodSig>,
        doc: Option<ArcStr>,
        pos: SourcePosition,
        ori: Arc<Origin>,
    ) -> Result<Arc<TraitDef>> {
        if self.lexical.traits.get(scope).and_then(|m| m.get(name.as_str())).is_some() {
            bail!("trait {name} is already defined {}", in_scope(scope))
        }
        if self.lexical.typedefs.get(scope).and_then(|m| m.get(name.as_str())).is_some() {
            bail!("{name} is already defined as a type {}", in_scope(scope))
        }
        let id = TraitId::of(scope, name);
        let path = ModPath(scope.append(name));
        if self.lexical.modules.contains(&path) {
            bail!("{name} is already defined as a module {}", in_scope(scope))
        }
        let mut defs: LPooled<Vec<TraitMethodDef>> = LPooled::take();
        let (mut applied, mut bare) = (false, false);
        for sup in supers {
            if *sup == id || self.trait_extends(*sup, id) {
                bail!("trait {name}: supertrait cycle")
            }
            let Some(sup) = self.trait_def(*sup) else {
                bail!("trait {name}: a supertrait of it is not declared")
            };
            match sup.hole {
                true => applied = true,
                // a trait with no method, and none above it, spells no receiver
                false => bare |= !sup.methods.is_empty() || !sup.supers.is_empty(),
            }
        }
        if applied && bare {
            bail!(
                "trait {name}: one of its supertraits takes `self` as a type \
                 constructor (`self<'a>`) and another as a type; a trait's receiver \
                 is one of the two"
            )
        }
        self.lexical.modules.insert_cow(path.clone());
        for TraitMethodSig { name: mname, pos: mpos, typ, self_index, requires } in
            methods
        {
            Type::Fn(typ.clone()).self_shape(&mut applied, &mut bare);
            if applied && bare {
                bail!(
                    "trait {name}: `self` is a type constructor (`self<'a>`) in one \
                     signature and a type in another; a trait spells its receiver one \
                     way throughout, as its supertraits do"
                )
            }
            let bind = self.bind_variable(
                &path,
                &mname,
                Type::Fn(typ.clone()),
                mpos,
                ori.clone(),
            );
            let dispatcher = bind.id;
            let index = defs.len();
            self.trait_methods.insert(dispatcher, TraitMethodRef { trait_id: id, index });
            self.poly_binds.insert(dispatcher);
            defs.push(TraitMethodDef {
                name: mname,
                typ,
                self_index,
                requires,
                dispatcher,
                default: None,
            });
        }
        let anchor = self
            .bind_variable(
                &path,
                TraitDef::ANCHOR,
                Type::Bottom,
                pos.clone(),
                ori.clone(),
            )
            .id;
        self.trait_anchors.insert(anchor, id);
        let def = Arc::new(TraitDef {
            id,
            name: name.clone(),
            scope: scope.clone(),
            path,
            methods: Arc::from_iter(defs.drain(..)),
            anchor,
            hole: applied,
            supers: Arc::from_iter(supers.iter().copied()),
            sealed,
            doc,
            pos,
            ori,
        });
        self.lexical
            .traits
            .get_or_default_cow(scope.clone())
            .insert_cow(name.as_str().into(), id);
        // A re-declaration contributes only its default bodies.
        if self.trait_defs.get(&id).is_none() {
            self.trait_defs.insert(id, def.clone());
        }
        Ok(def)
    }

    // XCR gemini for gemini: [bug/high] `Env::trait_extends` recurses through
    // `TraitDef::supers` with no visited set and no `stack::ensure_sufficient`, relying
    // on supertrait edges being acyclic. Because `TraitId::of` is deterministic and
    // `Env::deftrait` only checks that each supertrait currently exists, declaring
    // `d::A`, declaring `trait B: d::A {}`, dropping `d::A`, and redeclaring `trait A:
    // B {}` at the same path builds a cycle `d::A -> B -> d::A` whose first
    // `trait_extends` query overflows the stack and aborts `graphix-runtime`; even
    // without cycles, a depth-`d` diamond takes O(2^d) time. Reject cyclic supertraits
    // in `Env::deftrait` when `*sup == id || self.trait_extends(*sup, id)`, and
    // traverse `supers` iteratively with a pooled `IntSet` visited set in
    // `Env::trait_extends`. probe:
    // design/review-2026-12-12/repro/t-env-a-trait-extends-cycle-overflow.sh
    // (t-env-a-02)
    // 2026-12-13 gemini: Rejected supertrait cycles in Env::deftrait (*sup == id ||
    // self.trait_extends(*sup, id)) before mutating lexical.modules and rewrote
    // Env::trait_extends iteratively with pooled IntSet<TraitId> visited set; pin:
    // graphix-types
    // env::test::deftrait_rejects_supertrait_cycle_and_trait_extends_handles_diamond.
    /// Whether a type that implements `sub` implements `sup`: they are
    /// one trait, or `sup` is a supertrait of `sub` at some depth.
    pub fn trait_extends(&self, sub: TraitId, sup: TraitId) -> bool {
        if sub == sup {
            return true;
        }
        let mut visited: LPooled<IntSet<TraitId>> = LPooled::take();
        let mut stack: LPooled<Vec<TraitId>> = LPooled::take();
        visited.insert(sub);
        stack.push(sub);
        while let Some(cur) = stack.pop() {
            let Some(def) = self.trait_def(cur) else { continue };
            for &s in def.supers.iter() {
                if s == sup {
                    return true;
                }
                if visited.insert(s) {
                    stack.push(s);
                }
            }
        }
        false
    }

    /// Record the compiled default-method bindings of trait `id` on
    /// its definition of record. Returns that definition.
    pub fn set_trait_defaults(
        &mut self,
        id: TraitId,
        defaults: impl Iterator<Item = (CompactString, BindId)>,
    ) -> Arc<TraitDef> {
        let mut by_name: LPooled<AHashMap<CompactString, BindId>> = LPooled::take();
        for (n, b) in defaults {
            by_name.insert(n, b);
        }
        let cur =
            self.trait_defs.get(&id).expect("set_trait_defaults on an unknown trait");
        let methods: Arc<[TraitMethodDef]> =
            Arc::from_iter(cur.methods.iter().map(|m| {
                let default = by_name.get(m.name.as_str()).copied().or(m.default);
                TraitMethodDef { default, ..m.clone() }
            }));
        let def = Arc::new(TraitDef { methods, ..(**cur).clone() });
        self.trait_defs.insert(id, def.clone());
        def
    }

    /// Take the declaration `def` out of scope and out of the record.
    /// Its dispatchers stay bound: whoever deletes the declaration
    /// decides whether a value still names them.
    pub fn undeftrait(&mut self, def: &Arc<TraitDef>) {
        if let Some(m) = self.lexical.traits.get_mut_cow(&def.scope) {
            m.remove_cow(&CompactString::from(def.name.as_str()));
            if m.len() == 0 {
                self.lexical.traits.remove_cow(&def.scope);
            }
        }
        self.lexical.modules.remove_cow(&def.path);
        self.unrecord_trait(def)
    }

    // XCR gemini for gemini: [bug/high] `Env::unrecord_trait` removes `def.id` from
    // `self.trait_defs` without clearing `self.impls[def.id]`. Because `TraitId::of` is
    // deterministic, deleting a trait whose external `impl`s remain live and
    // redeclaring a new trait at the same `(scope, name)` causes the redeclared trait
    // to inherit the deleted trait's stale `ImplDef`s—producing silent dispatch to the
    // old impl or a phantom default on unimplemented types, spurious `conflicting
    // implementation` refusals when the new trait declares its own impl, and
    // check-vs-elaboration mismatches (`has no method` or `ELAB-AUDIT
    // instance-signature`) when method signatures differ. Clear
    // `self.impls.remove(&def.id)` inside `Env::unrecord_trait` whenever
    // `d.same_definition(def)` matches (`Env::keep_trait` already snapshots
    // `self.impls` beforehand and `Saved::rollback` restores it on failed reloads).
    // probe: design/review-2026-12-12/repro/t-env-b-unrecord-trait-leaks-impls.sh
    // (t-env-b-02)
    // 2026-12-13 gemini: Removed self.impls[def.id] inside Env::unrecord_trait when def
    // matches trait_defs[def.id] so redeclared traits never inherit deleted traits'
    // impls; pin: graphix-types
    // env::test::unrecord_trait_clears_impls_for_redeclared_trait.
    /// Give the definition of record back where `def` is it, so another
    /// declaration of the trait registers as the first did.
    pub fn unrecord_trait(&mut self, def: &Arc<TraitDef>) {
        if self.trait_defs.get(&def.id).is_some_and(|d| d.same_definition(def)) {
            self.trait_defs.remove(&def.id);
            self.impls.remove(&def.id);
        }
    }

    /// The trait `id` as this view sees it: a deleted declaration it
    /// names, else the definition of record.
    pub fn trait_def(&self, id: TraitId) -> Option<Arc<TraitDef>> {
        self.kept_trait(id)
            .map(|k| k.def.clone())
            .or_else(|| self.trait_defs.get(&id).cloned())
    }

    // XCR gemini for gemini: [bug/high] `Env::bound_dispatchers` always emits
    // `def.anchor` from `Env::trait_defs`, and `Env::trait_of_binding` only scans
    // `Env::trait_defs` for `TraitDef::ANCHOR`. In a static interface module (`.gxi` +
    // `.gx`), `bind_sig` mints the interface anchor stored in `trait_defs` while
    // compiling `.gx` splices the `trait` declaration under a fresh anchor stored in
    // the body's lexical binds; `capture_id` rejects the mismatched interface anchor
    // and `capture_impls` misses impls of the trait, so `Module::delete` ->
    // `keep_trait` drops the trait and its impls while an escaped closure still needs
    // them, breaking later run-time binds. Emit the active lexical view's binding at
    // `(def.path, TraitDef::ANCHOR)` first in `Env::bound_dispatchers` (falling back to
    // `def.anchor`), and record every anchor minted by `Env::deftrait` in a `BindId ->
    // TraitId` table cleaned on release so `Env::trait_of_binding` recognizes
    // interface, spliced, and kept anchors. probe:
    // design/review-2026-12-12/repro/t-env-a-interface-trait-anchor-drop.sh
    // (t-env-a-04)
    // 2026-12-13 gemini: Tracked all minted trait anchors in Env::trait_anchors
    // (relocated in images and cleaned on release/unbind) and emitted the active
    // lexical anchor first in Env::bound_dispatchers; pin: graphix-types
    // env::test::bound_dispatchers_and_trait_of_binding_handle_spliced_anchors.
    /// The dispatchers of the traits the signature `ft` names as a
    /// bound ([`Type::named_traits`]): a function whose types name a
    /// trait names them, and a declaration deleted while one does is kept
    /// for it ([`Self::keep_trait`]).
    pub fn bound_dispatchers(&self, ft: &FnType, f: &mut impl FnMut(BindId)) {
        let mut cells: LPooled<AddrSet> = LPooled::take();
        let mut ids: SmallVec<[TraitId; 2]> = SmallVec::new();
        ft.for_each_type(&mut |t| t.named_traits(&mut cells, &mut ids));
        for id in ids {
            if let Some(def) = self.trait_def(id) {
                let anchor = self
                    .lexical
                    .binds
                    .get(&def.path)
                    .and_then(|b| b.get(TraitDef::ANCHOR))
                    .copied()
                    .unwrap_or(def.anchor);
                f(anchor)
            }
        }
    }

    /// The trait the binding `id`, named `name`, is a dispatcher or the
    /// anchor of.
    pub fn trait_of_binding(&self, id: BindId, name: &str) -> Option<TraitId> {
        match self.trait_methods.get(&id) {
            Some(r) => Some(r.trait_id),
            None if name == TraitDef::ANCHOR => self
                .trait_anchors
                .get(&id)
                .copied()
                .or_else(|| self.kept_traits.get(&id).map(|k| k.def.id))
                .or_else(|| {
                    self.trait_defs
                        .iter()
                        .find(|(_, d)| d.anchor == id)
                        .map(|(tid, _)| *tid)
                }),
            None => None,
        }
    }

    /// The method bindings of the registered impls of `trait_id` that
    /// `view` names under their own scope, for impls of blocks and
    /// modules a definition at `at` is inside: what a function value
    /// that dispatches through the trait names, for the entry
    /// [`Self::keep_impl`] keeps once the impl is given back.
    pub fn impl_bindings(
        &self,
        trait_id: TraitId,
        view: &Lexical,
        at: &ModPath,
        f: &mut impl FnMut(&ModPath, &CompactString),
    ) {
        let Some(list) = self.impls.get(&trait_id) else { return };
        for im in list.iter() {
            let up = Path::dirname(&im.scope.0).unwrap_or("/");
            let Some(binds) = view.binds.get(&im.scope) else { continue };
            if scope_is_under(&at.0, up) {
                for (n, id) in im.methods.into_iter() {
                    if binds.get(n) == Some(id) {
                        f(&im.scope, n)
                    }
                }
            }
        }
    }

    /// The deleted declaration of the trait `id` this view names: the
    /// one whose dispatchers its bindings at the trait's path are.
    fn kept_trait(&self, id: TraitId) -> Option<&Arc<KeptTrait>> {
        if self.kept_traits.len() == 0 {
            return None;
        }
        let named = |k: &KeptTrait| {
            let binds = self.lexical.binds.get(&k.def.path);
            let own = binds.and_then(|b| b.get(TraitDef::ANCHOR));
            own.is_some_and(|id| k.dispatchers.contains(id))
        };
        let mut kept = self.kept_traits.iter().map(|(_, k)| k);
        kept.find(|k| k.def.id == id && named(k))
    }

    /// The declaration `def` is about to be deleted and function values
    /// name `named` among its `dispatchers`: each of those keeps the
    /// record and the impl entries the registry holds for it, and holds
    /// the bindings a call through it reaches ([`Lives::hold`]), until
    /// [`Self::release_dispatcher`]. An interface's splice into its body
    /// is kept with the interface's.
    pub fn keep_trait(
        &mut self,
        lives: &Lives,
        def: &Arc<TraitDef>,
        dispatchers: &[BindId],
        named: &[BindId],
    ) {
        if named.is_empty() {
            return;
        }
        let kept = match named.iter().find_map(|id| self.kept_traits.get(id)) {
            Some(k) => k.clone(),
            None => {
                let record = self.trait_defs.get(&def.id);
                let Some(record) = record.filter(|r| r.same_definition(def)) else {
                    return;
                };
                let registered = self.impls.get(&def.id);
                let impls = registered.iter().flat_map(|l| l.iter()).cloned().collect();
                Arc::new(KeptTrait::new(record.clone(), dispatchers, impls))
            }
        };
        for id in named {
            if self.kept_traits.get(id).is_none() {
                lives.hold(*id, kept.reached());
                self.kept_traits.insert(*id, kept.clone());
            }
        }
    }

    /// The dispatcher `id` is gone, and no value names it: what it kept
    /// of its declaration goes when the last of that declaration's does.
    pub fn release_dispatcher(&mut self, id: BindId) {
        self.trait_methods.remove(&id);
        self.trait_anchors.remove(&id);
        self.kept_traits.remove(&id);
        self.kept_impls.remove(&id);
    }

    /// The implementation `im` is being given back and function values
    /// name `named` among its method bindings: each of those keeps the
    /// entry until [`Self::release_dispatcher`], for the views that name
    /// one ([`Self::impls_all`]).
    pub fn keep_impl(&mut self, im: &Arc<ImplDef>, named: &[BindId]) {
        if named.is_empty() {
            return;
        }
        let kept = match named.iter().find_map(|id| self.kept_impls.get(id)) {
            Some(k) => k.clone(),
            None => Arc::new(KeptImpl::new(im.clone())),
        };
        for id in named {
            if self.kept_impls.get(id).is_none() {
                self.kept_impls.insert(*id, kept.clone());
            }
        }
    }

    // XCR gemini for gemini: [bug/high] `Env::kept_impls_named` filters
    // `self.kept_impls` solely by deterministic `k.im.trait_id == trait_id` without
    // checking which `TraitDef` declaration (`TraitDef::anchor`) each `ImplDef`
    // belonged to, leaving a gap in `ti-27`'s `Env::impls_all` isolation. Even when
    // `self.impls` is empty, if a surviving closure `holder` keeps a deleted impl of
    // deleted trait `T1` and calls a callback `g` defined under redeclared trait `T2`
    // at the same `(scope, name)`, `Env::name_kept_impls` propagates `T1`'s kept impl
    // into `g`'s view and `Env::impls_all` places it ahead of `T2`'s impl (and
    // symmetrically leaks a deleted `T2` `KeptImpl` into `KeptTrait(T1)`), silently
    // overriding `T2`'s impl or crashing `g` at runtime on signature mismatch. Record
    // the owning `TraitDef::anchor` on `ImplDef` and filter `Env::kept_impls_named` to
    // entries matching `self.trait_def(trait_id)`'s `anchor`. probe:
    // design/review-2026-12-12/repro/t-env-b-kept-impls-cross-trait-leak.sh
    // (t-env-b-03)
    // 2026-12-13 gemini: Recorded ImplDef::trait_anchor (including in image codec and
    // same_definition) and filtered Env::kept_impls_named / Env::impls_all to entries
    // matching the active or kept trait's anchor; pin: graphix-types
    // env::test::kept_impls_isolated_by_trait_anchor_across_redeclaration.
    /// The entries kept for `trait_id` (declaration `anchor`) this view names.
    fn kept_impls_named(
        &self,
        trait_id: TraitId,
        anchor: BindId,
        own: &mut Vec<Arc<ImplDef>>,
    ) {
        for (id, k) in self.kept_impls.iter() {
            if k.im.trait_id == trait_id
                && k.im.trait_anchor == anchor
                && k.named_by(id, &self.lexical)
                && !own.iter().any(|o| Arc::ptr_eq(o, &k.im))
            {
                own.push(k.im.clone())
            }
        }
    }

    /// `view`, a definition's, for an instance a call compiled under this
    /// view makes: it names in [`Lexical::kept`] the kept entries this
    /// view names whose scope `view` holds nothing at, so the instance
    /// dispatches to the impls its caller does, as [`Lexical::called_in`]
    /// does for a load.
    pub fn has_kept_impls(&self, trait_id: TraitId, anchor: BindId) -> bool {
        self.kept_impls
            .iter()
            .any(|(_, k)| k.im.trait_id == trait_id && k.im.trait_anchor == anchor)
    }

    pub fn name_kept_impls(&self, view: &mut Lexical) {
        if self.kept_impls.len() == 0 {
            return;
        }
        name_kept(self.kept_named(), view)
    }

    /// The kept entries this view names, by scope and keying binding.
    fn kept_named(&self) -> impl Iterator<Item = (&ModPath, BindId)> {
        self.kept_impls
            .iter()
            .filter(|(id, k)| k.named_by(id, &self.lexical))
            .map(|(id, k)| (&k.im.scope, *id))
    }

    /// What this view names of the kept entries, for a call site whose
    /// instance is built when the program runs, in a view of its own
    /// ([`KeptView::name_in`]).
    pub fn kept_view(&self) -> Option<KeptView> {
        if self.kept_impls.len() == 0 {
            return None;
        }
        let named: Box<[_]> =
            self.kept_named().map(|(scope, id)| (scope.clone(), id)).collect();
        (!named.is_empty()).then_some(KeptView(named))
    }

    fn impl_overlaps(
        &self,
        id: Option<AbstractId>,
        other: &ImplDef,
        target: &Type,
    ) -> Result<bool> {
        let distinct_abstracts = id
            .is_some_and(|id| self.head_abstract(&other.target).is_some_and(|o| o != id));
        Ok(!distinct_abstracts && self.heads_overlap(&other.target, target)?)
    }

    /// Whether `self` already has a declared (`sig` / `.gxi`) impl of
    /// `trait_id` at `scope` that `target` would fulfil.
    pub fn has_declared_impl(
        &self,
        scope: &ModPath,
        trait_id: TraitId,
        target: &Type,
    ) -> Result<bool> {
        let Some(list) = self.impls.get(&trait_id) else { return Ok(false) };
        let id = self.head_abstract(target);
        for other in list.iter() {
            if !other.declared || Path::dirname(&*other.scope) != Some(&**scope) {
                continue;
            }
            if self.impl_overlaps(id, other, target)? {
                return Ok(true);
            }
        }
        Ok(false)
    }

    /// Register an implementation. One impl per (trait, target): an
    /// overlapping head is a conflict unless it is the same module's
    /// interface declaration, which the implementation fulfils — the
    /// declaration stays the entry of record and the implementation's
    /// methods proxy to it. Returns the fulfilled declaration.
    pub fn register_impl(&mut self, im: Arc<ImplDef>) -> Result<Option<Arc<ImplDef>>> {
        let empty = Arc::new(Vec::new());
        let list = self.impls.get(&im.trait_id).cloned().unwrap_or(empty);
        let id = self.head_abstract(&im.target);
        for other in list.iter() {
            if self.is_other_dyn_private_impl(other) {
                continue;
            }
            if self.impl_overlaps(id, other, &im.target)? {
                if other.declared
                    && !im.declared
                    && Path::dirname(&*other.scope) == Path::dirname(&*im.scope)
                {
                    return Ok(Some(other.clone()));
                }
                let elsewhere = match same_origin(&other.ori, &im.ori) {
                    true => CompactString::default(),
                    false => format_compact!(" in {}", other.ori.source),
                };
                bail!(
                    "conflicting implementation: {} is already implemented for {} at {}{}",
                    self.trait_defs
                        .get(&im.trait_id)
                        .map(|d| d.name.clone())
                        .unwrap_or_else(|| arcstr::literal!("?")),
                    other.target,
                    other.pos,
                    elsewhere
                )
            }
        }
        let trait_id = im.trait_id;
        let mut list = list;
        Arc::make_mut(&mut list).push(im);
        self.impls.insert(trait_id, list);
        Ok(None)
    }

    /// Put `new` in the place of the registered `old`, the same
    /// definition.
    pub fn replace_impl(&mut self, old: &Arc<ImplDef>, new: Arc<ImplDef>) {
        let Some(mut list) = self.impls.get(&old.trait_id).cloned() else { return };
        for o in Arc::make_mut(&mut list).iter_mut().filter(|o| o.same_definition(old)) {
            *o = new.clone()
        }
        self.impls.insert(old.trait_id, list);
    }

    pub fn unregister_impl(&mut self, im: &Arc<ImplDef>) {
        let Some(list) = self.impls.get(&im.trait_id) else { return };
        let list: Vec<Arc<ImplDef>> =
            list.iter().filter(|o| !o.same_definition(im)).cloned().collect();
        if list.is_empty() {
            self.impls.remove(&im.trait_id);
        } else {
            self.impls.insert(im.trait_id, Arc::new(list));
        }
    }

    /// Whether the abstract type `id` has any implementation of `t`.
    pub fn implements(&self, t: CoreTrait, id: AbstractId) -> bool {
        self.impls_of(t.id()).is_some_and(|l| {
            l.iter().any(|im| self.head_abstract(&im.target) == Some(id))
        })
    }

    /// Whether the abstract type `id` at `params` has an implementation of `t`.
    /// While `params` holds an open cell, admits if any impl of `t` on `id`
    /// overlaps it.
    pub fn implements_type(&self, t: CoreTrait, id: AbstractId, params: &[Type]) -> bool {
        let target =
            Type::Abstract { id, params: GcSlice::from_iter(params.iter().cloned()) };
        if !target.has_free() {
            return self.find_impl(t.id(), &target).ok().flatten().is_some();
        }
        let Some(list) = self.impls_of(t.id()) else { return false };
        list.iter().any(|im| {
            self.head_abstract(&im.target) == Some(id)
                && self.heads_overlap(&im.target, &target).unwrap_or(false)
        })
    }

    /// Whether the abstract type `id` at `params` has a `Cast`
    /// implementation. While `params` holds an open cell, admits if any
    /// `Cast` impl on `id` overlaps it.
    pub fn casts_type(&self, id: AbstractId, params: &GcSlice<Type>) -> bool {
        self.implements_type(CoreTrait::Cast, id, params)
    }

    /// Whether the abstract type `id` at `params` is written as its
    /// representation: its matching `Cast` implementation leaves `to_value`
    /// out.
    pub fn written_as_representation_type(
        &self,
        id: AbstractId,
        params: &GcSlice<Type>,
    ) -> bool {
        self.cast_impl_for(id, params)
            .is_some_and(|im| !im.methods.contains_key("to_value"))
    }

    /// Whether the abstract type `id` at `params` is read as its
    /// representation: its matching `Cast` implementation leaves
    /// `from_value` out.
    pub fn read_as_representation_type(
        &self,
        id: AbstractId,
        params: &GcSlice<Type>,
    ) -> bool {
        self.cast_impl_for(id, params)
            .is_some_and(|im| !im.methods.contains_key("from_value"))
    }

    fn cast_impl_for(
        &self,
        id: AbstractId,
        params: &GcSlice<Type>,
    ) -> Option<Arc<ImplDef>> {
        let t = Type::Abstract { id, params: params.clone() };
        self.find_impl(CoreTrait::Cast.id(), &t).ok().flatten()
    }

    // XCR gemini for gemini: [bug/high] `Env::head_abstract` and
    // `Type::resolved_abstract` still expand at most one `Type::Ref` hop, a site missed
    // by `nc-04`. Because an abstract type itself is already one `Type::Ref` hop, any
    // alias `type Alias<'a> = Box<'a>; impl<'a> Cast for Alias<'a> {}` requires two
    // hops and returns `None`, causing `Env::implements_type`, `Env::casts_type`,
    // `Env::implements`, and `Env::register_impl` to return `false` whenever `params`
    // holds an open or rigid variable—wrongly refusing valid `json::write_str`, `cast`,
    // `Ord`, and `Eq` uses and causing `Impl::give_back` and `Module::delete` to
    // misclassify remaining impls in `coretraits::drop_sites`. Loop through `Type::Ref`
    // chains with a cycle guard in both `Type::resolved_abstract` and
    // `Env::head_abstract`. probe:
    // design/review-2026-12-12/repro/c-traits-head-abstract-alias.gx (c-traits-03)
    // 2026-12-13 gemini: Looped through multi-hop Type::Ref chains and bound TVars with
    // (TypeDefId, params) cycle guard and hop cap in Type::resolved_abstract and
    // Env::head_abstract; pins: graphix-types
    // env::test::resolved_and_head_abstract_follow_alias_chains_with_cycle_guard and
    // graphix-tests lang::modules::cast_impl_on_multi_hop_abstract_alias_works.
    /// The abstract type an impl head names, through its typedef chain: two
    /// heads of different abstract types never overlap.
    fn head_abstract(&self, t: &Type) -> Option<AbstractId> {
        if let Some(id) = t.resolved_abstract() {
            return Some(id);
        }
        const MAX_HOPS: usize = 64;
        let mut cur = t.clone();
        let mut seen: SmallVec<[(TypeDefId, GcSlice<Type>); 4]> = SmallVec::new();
        for _ in 0..MAX_HOPS {
            match cur {
                Type::Abstract { id, .. } => return Some(id),
                Type::TVar(ref tv) => match tv.binding() {
                    Some(b) => cur = b,
                    None => return None,
                },
                Type::Ref(ref tr) => {
                    let def = tr.resolve_peek(self)?;
                    if let Type::Abstract { id, .. } = def.typ() {
                        return Some(*id);
                    }
                    let key = def.def_key();
                    if seen.iter().any(|(d, ps)| {
                        *d == key && Type::slice_eq_with_defs_in(ps, &tr.params, self)
                    }) {
                        return None;
                    }
                    seen.push((key, tr.params.clone()));
                    cur = if def.params().is_empty() {
                        def.typ().clone()
                    } else {
                        let known = def.bindings(&tr.params)?;
                        def.typ().replace_tvars(&known)
                    };
                }
                _ => return None,
            }
        }
        None
    }

    /// Do two impl heads name a common type? Each side's head
    /// variables are instantiated fresh, so the probe binds nothing
    /// that outlives it.
    pub(crate) fn heads_overlap(&self, a: &Type, b: &Type) -> Result<bool> {
        let a = a.reset_tvars();
        let b = b.reset_tvars();
        a.drop_bounds();
        b.drop_bounds();
        let mut s = crate::typ::bounds::Solving::default();
        Ok(s.probe(self, &b, &a) || s.probe(self, &a, &b))
    }

    /// The implementations of `trait_id` this compile task sees: those
    /// registered, less a sibling's undeclared ones ([`Self::hidden_impls`]).
    #[doc(hidden)]
    pub fn impls_of(&self, trait_id: TraitId) -> Option<Arc<Vec<Arc<ImplDef>>>> {
        let list = self.impls_all(trait_id)?;
        if !list.iter().any(|im| self.impl_hidden(im)) {
            return Some(list);
        }
        Some(Arc::new(list.iter().filter(|im| !self.impl_hidden(im)).cloned().collect()))
    }

    // XCR gemini for gemini: [bug/high] `Env::impls_all` leaks a redeclared trait's
    // impls into a deleted `KeptTrait` and duplicates non-abstract `kept_impls`.
    // Because `TraitId::of(scope, name)` is deterministic, deleting `trait T` (`T1`)
    // captured in `kept_traits` and redeclaring `trait T` (`T2`) with impls in
    // `self.impls[id]` causes `impls_all` under `T1`'s view to return `registered` when
    // `own.is_empty()` or merge all non-abstract/distinct-abstract `T2` impls via
    // `stands_for` (which only suppresses matching `head_abstract`), pairing `T1` with
    // `T2`'s incompatible `ImplDef`s in `find_impl`; on live traits with `kept_impls`,
    // `stands_for` also leaves duplicate overlapping non-abstract impls. When
    // `let Some(k) = kept`, return `Some(Arc::new(k.impls.to_vec()))` without merging
    // `self.impls`; for `kept_impls` on a live trait, suppress any `registered` entry
    // overlapping an entry in `own`, not only `head_abstract`. (ti-27)
    // 2026-12-10 gemini: Kept Env::impls_all isolated from self.impls when a view names
    // a deleted KeptTrait, and suppressed any base impl overlapping an entry in
    // kept_impls via Env::impl_overlaps (not only matching head_abstract); regression
    // test: graphix-types
    // env::test::impls_all_isolates_kept_trait_and_dedups_non_abstract_kept_impls.
    // 2026-12-12 gemini: Reopened in 2026-12-12 review: [high/bug] `Env::heads_overlap`
    // calls `Type::contains`, whose semantics change depending on ambient
    // `bounds::with`: inside `bounds::with` it runs `Solving::attempt` (unifying shared
    // cells across invariant positions), while outside `bounds::with` it falls back to
    // `holds::holds`, which treats each occurrence of `Cell::Open` independently.
    // During `typecheck1` elaboration and runtime (`bounds::with == None`),
    // `Env::impls_all`'s `stands_for` filter (from `ti-27`) therefore evaluates
    // `heads_overlap(Pair<'a, 'a>, Pair<i64, string>)` as `true` whenever a kept
    // `impl<'a> T for Pair<'a, 'a>` is in `kept_impls`, suppressing a disjoint live
    // `impl T for Pair<i64, string>` and causing `ELAB-AUDIT typecheck1 ... no
    // implementation of T for Pair<i64, string>` after `typecheck0` accepted the call
    // (confirmed via `graphix --no-cache debug --run /dev/null` with a live `impl T for
    // Pair<i64, string>` and a kept `impl<'a> T for Pair<'a, 'a>`). Run the overlap
    // check inside a local `bounds` solver whenever no ambient solver is active so
    // `Env::heads_overlap` unifies shared cells consistently across check, elaboration,
    // and runtime.
    // 2026-12-13 gemini: Ran Env::heads_overlap through a local bounds::Solving::probe
    // so shared variables across invariant positions unify consistently outside ambient
    // bounds::with; pin: graphix-types
    // env::test::heads_overlap_unifies_shared_vars_outside_bounds_solver.
    /// Every impl of `trait_id`, hidden ones included (see
    /// [`Self::impl_hidden`]). Kept impls of a deleted declaration the
    /// view names come before the registered ones of their heads.
    pub(crate) fn impls_all(&self, trait_id: TraitId) -> Option<Arc<Vec<Arc<ImplDef>>>> {
        let kept = self.kept_trait(trait_id);
        let fallback = || match kept {
            Some(k) => Some(Arc::new(k.impls.to_vec())),
            None => self.impls.get(&trait_id).cloned(),
        };
        if self.kept_impls.len() == 0 {
            return fallback();
        }
        let anchor = kept
            .map(|k| k.def.anchor)
            .or_else(|| self.trait_defs.get(&trait_id).map(|d| d.anchor));
        let mut own: LPooled<Vec<Arc<ImplDef>>> = LPooled::take();
        if let Some(anchor) = anchor {
            self.kept_impls_named(trait_id, anchor, &mut own);
        }
        if own.is_empty() {
            return fallback();
        }
        let base: Option<&[Arc<ImplDef>]> = match kept {
            Some(k) => Some(&k.impls),
            None => self.impls.get(&trait_id).map(|l| l.as_slice()),
        };
        let heads: LPooled<Vec<Option<AbstractId>>> =
            own.iter().map(|im| self.head_abstract(&im.target)).collect();
        let stands_for = |r: &Arc<ImplDef>| {
            let head = self.head_abstract(&r.target);
            own.iter().zip(heads.iter()).any(|(o, oh)| {
                Arc::ptr_eq(o, r)
                    || self
                        .impl_overlaps(head, o, &r.target)
                        .unwrap_or_else(|_| head.is_some() && *oh == head)
            })
        };
        let rest = base.into_iter().flatten().filter(|r| !stands_for(r));
        Some(Arc::new(own.iter().chain(rest).cloned().collect()))
    }

    /// An impl hidden from this view: a sibling module's undeclared impl
    /// during parallel checking, or a non-core impl registered inside a
    /// dynamic module load this view is not within.
    pub(crate) fn impl_hidden(&self, im: &ImplDef) -> bool {
        if !im.declared && self.in_sibling(&im.scope) {
            return true;
        }
        if CoreTrait::of_id(im.trait_id).is_none()
            && let Some(im_load) = &im.load
        {
            return !self.lexical.load.sees_load(im_load);
        }
        false
    }

    /// Whether `scope` is in a sibling module of the one this task checks
    /// ([`Self::hidden_impls`]), whose check this one does not read.
    pub fn in_sibling(&self, scope: &ModPath) -> bool {
        self.hidden_impls.iter().any(|m| scope_is_under(&scope.0, &m.0))
    }

    /// Whether `im` is a private implementation owned by another dynamic
    /// module load, invisible here for both lookup and coherence.
    pub fn is_other_dyn_private_impl(&self, im: &ImplDef) -> bool {
        im.load.is_some() && self.impl_hidden(im)
    }

    /// The registered impl whose head names the same types as
    /// `target` (an interface's `impl T for X;` pairing with the
    /// implementation's), parameterized heads included.
    pub fn impl_entry(
        &self,
        trait_id: TraitId,
        target: &Type,
    ) -> Result<Option<Arc<ImplDef>>> {
        let Some(list) = self.impls.get(&trait_id) else { return Ok(None) };
        for im in list.iter() {
            if self.is_other_dyn_private_impl(im) {
                continue;
            }
            if self.heads_overlap(&im.target, target)? {
                return Ok(Some(im.clone()));
            }
        }
        Ok(None)
    }

    /// Whether `t` implements `trait_id`, as a bound of that trait asks.
    pub fn type_implements(&self, trait_id: TraitId, t: &Type) -> Result<bool> {
        Type::trait_holds(trait_id, self, t)
    }

    /// The implementation of `trait_id` for `t`: unifies a fresh
    /// instantiation of each impl head with `t` (with an abstract-id
    /// pre-filter when both sides resolve to an abstract type).
    pub fn find_impl(&self, trait_id: TraitId, t: &Type) -> Result<Option<Arc<ImplDef>>> {
        crate::typ::find_impl(self, trait_id, t)
    }

    /// Resolve the segments before a `use` item's last one, written in
    /// `scope`; `None` for no prefix.
    pub fn use_anchor<'a>(
        &self,
        scope: &'a ModPath,
        prefix: &[&str],
    ) -> Result<Option<UseAnchor<'a>>> {
        let n_super = prefix.iter().take_while(|s| **s == "super").count();
        Ok(match prefix.first() {
            None => None,
            Some(&"self") if prefix.len() == 1 => Some(UseAnchor::Chain(mod_root(scope))),
            Some(&"super") if n_super == prefix.len() => {
                Some(UseAnchor::Chain(self.super_anchor(scope, n_super)?))
            }
            Some(&"package") if prefix.len() == 1 => {
                Some(UseAnchor::Chain(self.package_root(scope)))
            }
            Some(_) => {
                let p = ModPath(Path::from_iter(prefix.iter().copied()));
                match self.canonical_modpath(scope, &p)? {
                    Some(m) => Some(UseAnchor::Module(m)),
                    None => bail!("use: no module `{p}` in scope"),
                }
            }
        })
    }

    pub fn canonical_modpath(
        &self,
        scope: &ModPath,
        name: &ModPath,
    ) -> Result<Option<ModPath>> {
        self.resolve_visible(scope, name, NameNs::Module, |lvl, n| self.module_at(lvl, n))
    }

    /// Completion's search from `scope` for a partial name: every scope
    /// to scan (each lexical level, its glob sources, then `/core`) and
    /// every explicit import of each level.
    fn completion_levels(&self, scope: &str, mut f: impl FnMut(Visit<'_>)) {
        for lvl in chain_levels(scope) {
            f(Visit::Level(lvl));
            let kept = self
                .lexical
                .load
                .own
                .as_ref()
                .and_then(|b| b.names_at(lvl))
                .or_else(|| self.displaced_at(lvl));
            if let Some(sn) = kept.as_ref().or_else(|| self.names.get(lvl)) {
                for (name, e) in &sn.imports {
                    f(Visit::Import(name, e));
                }
                for g in sn.globs.iter() {
                    match g {
                        Glob::Module(m) => f(Visit::Level(m)),
                        Glob::Chain(from) => {
                            chain_levels(from).for_each(|l| f(Visit::Level(l)))
                        }
                    }
                }
            }
        }
        f(Visit::Level("/core"));
    }

    /// Where an import's target lives, following the chain rule for a
    /// keyword-anchored entry, as `find` sees it.
    fn import_target<T>(e: &ImportEntry, find: impl Fn(&str) -> Option<T>) -> Option<T> {
        if e.keyword_anchored {
            chain_levels(&e.scope).find_map(find)
        } else {
            find(&e.scope)
        }
    }

    /// Binds in scope matching a partial name (IDE/shell completion).
    pub fn lookup_matching(
        &self,
        scope: &ModPath,
        part: &ModPath,
    ) -> Vec<(CompactString, BindId)> {
        let mut res = vec![];
        let scan = |res: &mut Vec<(CompactString, BindId)>, level: &str, part: &str| {
            if let Some(vars) = self.lexical.binds.get(level) {
                let at = res.len();
                res.extend(
                    vars.iter()
                        .filter(|(name, _)| name.starts_with(part) && !is_lowered(name))
                        .map(|(name, bind)| (name.clone(), *bind)),
                );
                res[at..].sort_unstable_by(|(a, _), (b, _)| a.cmp(b));
            }
        };
        match Path::dirname(&**part) {
            None => {
                let part = Path::basename(&**part).unwrap_or("");
                self.completion_levels(scope, |v| match v {
                    Visit::Level(level) => scan(&mut res, level, part),
                    Visit::Import(name, e) if name.starts_with(part) => {
                        let find = |lvl: &str| {
                            self.lexical
                                .binds
                                .get(lvl)
                                .and_then(|v| v.get(&e.name))
                                .copied()
                        };
                        if let Some(id) = Self::import_target(e, find) {
                            res.push((name.clone(), id));
                        }
                    }
                    Visit::Import(..) => (),
                });
            }
            Some(dir) => {
                let part_base = Path::basename(&**part).unwrap_or("");
                let prefix = ModPath(Path::from(ArcStr::from(dir)));
                if let Ok(Some(m)) = self.canonical_modpath(scope, &prefix) {
                    scan(&mut res, &m, part_base);
                }
            }
        }
        res
    }

    /// Modules in scope matching a partial name (IDE/shell completion),
    /// each relative to the level it was found under.
    pub fn lookup_matching_modules(
        &self,
        scope: &ModPath,
        part: &ModPath,
    ) -> Vec<ModPath> {
        let mut res = vec![];
        let scan = |res: &mut Vec<ModPath>, level: &str, part: &str| {
            let p = ModPath(Path::from(ArcStr::from(level)).append(part));
            let mut found: LPooled<Vec<&ModPath>> =
                self.lexical.modules.iter().filter(|m| m.0.starts_with(&*p.0)).collect();
            found.sort_unstable();
            for m in found.drain(..) {
                let rel = m.strip_prefix(level).map(|m| m.trim_start_matches('/'));
                if let Some(rel) = rel.filter(|m| !m.trim().is_empty()) {
                    res.push(ModPath(Path::from(ArcStr::from(rel))));
                }
            }
        };
        match Path::dirname(&**part) {
            None => {
                let part = Path::basename(&**part).unwrap_or("");
                self.completion_levels(scope, |v| match v {
                    Visit::Level(level) => scan(&mut res, level, part),
                    Visit::Import(name, e)
                        if name.starts_with(part)
                            && Self::import_target(e, |lvl| {
                                (!(e.keyword_anchored
                                    && self.is_package_at(lvl, &e.name)))
                                .then(|| self.module_at(lvl, &e.name))
                                .flatten()
                            })
                            .is_some() =>
                    {
                        res.push(ModPath(Path::root().append(name)))
                    }
                    Visit::Import(..) => (),
                });
                for p in self.package_roots.iter() {
                    if p.starts_with(part) {
                        res.push(ModPath(Path::root().append(p.as_str())));
                    }
                }
            }
            Some(dir) => {
                let part_base = Path::basename(&**part).unwrap_or("");
                let prefix = ModPath(Path::from(ArcStr::from(dir)));
                if let Ok(Some(m)) = self.canonical_modpath(scope, &prefix) {
                    scan(&mut res, &m, part_base);
                }
            }
        }
        res
    }

    /// Install one explicit import at `scope`. A name is declared once
    /// in a list: a second import of it, the same thing again included,
    /// a type the list declares, and a declaration the scope holds
    /// already are refused, unless `replace`, which shadows any earlier
    /// import or declaration of `key` in `scope`.
    pub fn import(
        &mut self,
        scope: &ModPath,
        key: &str,
        entry: ImportEntry,
        replace: bool,
    ) -> Result<()> {
        self.displace_names(scope);
        if replace {
            if let Some(binds) = self.lexical.binds.get_mut_cow(scope) {
                binds.remove_cow(key);
            }
            if let Some(defs) = self.lexical.typedefs.get_mut_cow(scope) {
                defs.remove_cow(key);
            }
            if let Some(traits) = self.lexical.traits.get_mut_cow(scope) {
                traits.remove_cow(key);
            }
            if let Some(bn) = self.lexical.block_names.get_mut_cow(scope)
                && bn.names.get(key).is_some()
            {
                Arc::make_mut(bn).names.remove_cow(key);
            }
            if !self.is_package_at(scope, key) && self.import_target_is_module(&entry) {
                self.lexical.modules.remove_cow(&ModPath(scope.0.append(key)));
            }
        } else {
            if let Some(e) = self.names.get(scope).and_then(|sn| sn.imports.get(key)) {
                let told = match e.scope == entry.scope && e.name == entry.name {
                    true => format_compact!(
                        "`{key}` is already imported here: remove the repeated import"
                    ),
                    false => format_compact!(
                        "`{key}` is already imported here (from `{}`); \
                         rename one (`use ... as ...`)",
                        e.scope
                    ),
                };
                return Err(anyhow!(Redeclared(told)));
            }
            let declared = self.declares(scope, key)
                || self
                    .lexical
                    .block_names
                    .get(scope)
                    .is_some_and(|bn| bn.names.get(key).is_some());
            if declared {
                return Err(anyhow!(Redeclared(format_compact!(
                    "`{key}` is already defined in this scope; use `as` to rename"
                ))));
            }
        }
        if self
            .names
            .get(scope)
            .and_then(|sn| sn.imports.get(key))
            .is_some_and(|e| e.same_entry(&entry))
        {
            return Ok(());
        }
        self.names_mut(scope).imports.insert_cow(key.into(), entry);
        if &*scope.0 == "/"
            && let Some(input) = &self.lexical.input
            && let Some(sn) = self.names.get(scope)
        {
            input.set_root(sn.clone());
        }
        Ok(())
    }

    /// The imports this env holds that `before` does not and that no
    /// lookup went through, with their keys.
    pub fn unused_imports_since<'a>(
        &'a self,
        before: &'a Env,
    ) -> impl Iterator<Item = (&'a CompactString, &'a ImportEntry)> {
        self.names.iter().flat_map(move |(scope, sn)| {
            let old = before.names.get(scope);
            sn.imports.iter().filter(move |(key, e)| {
                !e.used.load(Ordering::Relaxed)
                    && !old
                        .and_then(|o| o.imports.get(key.as_str()))
                        .is_some_and(|o| Arc::ptr_eq(&o.used, &e.used))
            })
        })
    }

    /// This env with only what an interface states at `scope`: the
    /// imports keyed `import`, the globs `glob` keeps, the types and
    /// traits `declared` names, and the direct child modules (and traits)
    /// `declared_mod` keeps.
    pub fn interface_view(
        &self,
        scope: &ModPath,
        import: impl Fn(&str) -> bool,
        glob: impl Fn(&Glob) -> bool,
        declared: impl Fn(&str) -> bool,
        declared_mod: impl Fn(&str) -> bool,
    ) -> Env {
        let mut view = self.clone();
        if let Some(sn) = self.names.get(scope) {
            let sn = ScopeNames {
                imports: retain(&sn.imports, |k, _| import(k)),
                globs: Arc::new(sn.globs.iter().filter(|g| glob(g)).cloned().collect()),
                site: sn.site.clone(),
                input: sn.input.clone(),
            };
            if &*scope.0 == "/"
                && let Some(old) = &view.lexical.input
            {
                view.lexical.input = Some(old.clone_with_root(sn.clone()));
            }
            view.names.insert(scope.clone(), sn);
        }
        if let Some(defs) = view.lexical.typedefs.get_mut_cow(scope) {
            *defs = retain(defs, |k, _| declared(k));
        }
        if let Some(traits) = view.lexical.traits.get_mut_cow(scope) {
            *traits = retain(traits, |k, _| declared(k));
        }
        let scope_str: &str = &scope.0;
        let to_remove: LPooled<Vec<ModPath>> = view
            .lexical
            .modules
            .iter()
            .filter(|m| {
                let ms: &str = &m.0;
                let rest = if scope_str == "/" {
                    ms.strip_prefix('/')
                } else {
                    ms.strip_prefix(scope_str).and_then(|r| r.strip_prefix('/'))
                };
                let Some(child) = rest.and_then(|r| r.split('/').next()) else {
                    return false;
                };
                if child.is_empty() {
                    return false;
                }
                if scope_str == "/" && self.package_roots.contains(child) {
                    return false;
                }
                !declared_mod(child)
            })
            .cloned()
            .collect();
        for m in to_remove.iter() {
            view.lexical.modules.remove_cow(m);
        }
        view
    }

    fn module_load_place(
        scope: &ModPath,
        ori: &Origin,
        pos: SourcePosition,
        outer: Option<&LoadToken>,
    ) -> CompactString {
        let base = match crosses_body(scope) {
            false => format_compact!("{scope}"),
            true => {
                let stable: ModPath = Path::parts(&scope.0)
                    .filter(|p| !crate::is_block_component(p))
                    .collect();
                format_compact!("{stable}#{}", crate::typ::declaration_place(ori, pos))
            }
        };
        match outer {
            Some(load) => format_compact!("{base}@{}", load.key),
            None => base,
        }
    }

    /// Record where the dynamic module at `scope` is declared, when its
    /// path crosses a body (`#`) component.
    pub fn declare_module_site(
        &mut self,
        scope: &ModPath,
        ori: &Origin,
        pos: SourcePosition,
    ) {
        if crosses_body(scope) {
            let place = crate::typ::declaration_place(ori, pos);
            self.names_mut(scope).site = Some(place.as_str().into());
            let outer = self.lexical.load.own.as_deref();
            let load_place = Self::module_load_place(scope, ori, pos, outer);
            if let Some(load) = outer {
                load.record_module_load_place(load_place);
            } else if let Some(input) = &self.lexical.input {
                self.block_types.own_module_load(load_place, input);
            }
        }
    }

    // XCR gemini for gemini: [bug/high] `Env::load_key` and `Env::declare_module_site`
    // key `BlockRegistry::module_loads` and `module_load_owners` by
    // `Env::module_load_place`, which calls `declaration_place` and embeds `ori.load`.
    // Every reload of an outer dynamic module increments `ori.load` and mints a fresh
    // key for each nested dynamic module; neither `Module::retire` nor `Module::delete`
    // removes those keys, non-body-crossing nested dynamic modules never even register
    // an owner in `module_load_owners`, and body-crossing ones attach to the enclosing
    // program's live `InputHold`, leaking memory without bound (+16 MB in 15s under
    // `--no-fusion`). Track `module_load_place` keys created under a dynamic load on
    // `LoadToken` (or remove retired `place` keys from `BlockRegistry::module_loads`
    // and `module_load_owners` in `Module::retire`/`Module::delete`) so retired loads
    // reclaim their entries. probe:
    // design/review-2026-12-12/repro/x-leaks-nested-dyn-module-loads.gx (x-leaks-07)
    // 2026-12-13 gemini: Tracked nested dynamic module_load_places (suffixed by outer
    // load.key) on LoadToken, called load_key with restored enclosing lexical env, and
    // reclaimed retired places in Module::retire for all Retire variants; pin:
    // graphix-types env::test::load_token_retire_reclaims_nested_module_load_places.
    /// A unique key for the next load of the dynamic module at `scope`,
    /// declared at `pos` in `ori`: no two loads share it, and a run makes
    /// each one again cold or warm.
    pub fn load_key(&self, scope: &ModPath, ori: &Origin, pos: SourcePosition) -> ArcStr {
        let outer = self.lexical.load.own.as_deref();
        let place = Self::module_load_place(scope, ori, pos, outer);
        if let Some(load) = outer {
            load.record_module_load_place(place.clone());
        } else if crosses_body(scope)
            && let Some(input) = &self.lexical.input
        {
            self.block_types.own_module_load(place.clone(), input);
        }
        let n = self.block_types.next_module_load(&place);
        format_compact!("{place}#{n}").as_str().into()
    }

    /// Where the innermost module around `scope` whose path crosses a
    /// body is declared ([`Self::declare_module_site`]).
    fn module_site(&self, scope: &ModPath) -> Option<ArcStr> {
        let mut at: &str = &scope.0;
        loop {
            if let Some(site) = self
                .names
                .get(&ModPath(Path::from(ArcStr::from(at))))
                .and_then(|sn| sn.site.clone())
            {
                return Some(site);
            }
            at = Path::dirname(at)?;
        }
    }

    /// Register a glob (`use m::*`) source module at `scope`. A glob
    /// already there is no write: two compile tasks registering it again
    /// would each replace the entry, which their joins refuse.
    pub fn import_glob(&mut self, scope: &ModPath, src: Glob) {
        self.displace_names(scope);
        if self.names.get(scope).is_some_and(|sn| sn.globs.contains(&src)) {
            return;
        }
        Arc::make_mut(&mut self.names_mut(scope).globs).push(src);
        if &*scope.0 == "/"
            && let Some(input) = &self.lexical.input
            && let Some(sn) = self.names.get(scope)
        {
            input.set_root(sn.clone());
        }
    }

    /// Where another input's table stands at `scope`, a module is declared
    /// at the path of one that was dropped while a view of its input is
    /// held: that input keeps its table for its views and the registry
    /// has none at `scope` for the module to write.
    fn displace_names(&mut self, scope: &ModPath) {
        let Some(own) = self.lexical.input.as_ref().filter(|_| &*scope.0 != "/") else {
            return;
        };
        Self::displace_foreign(&mut self.names, scope, own);
    }

    /// Move the table at `scope` out of the registry into its input's
    /// views when another input than `own` made it.
    fn displace_foreign(
        names: &mut TrackedMap<ModPath, ScopeNames>,
        scope: &ModPath,
        own: &InputHold,
    ) {
        let Some(table) = names.get(scope) else { return };
        let Some(owner) = &table.input else { return };
        if Weak::as_ptr(owner) == std::sync::Arc::as_ptr(&own.0) {
            return;
        }
        if let Some(old) = owner.upgrade() {
            old.displaced.write().insert_cow(scope.clone(), table.clone());
            old.any_displaced.store(true, Ordering::Release);
        }
        names.remove(scope);
    }

    // XCR claude for gemini: [bug/critical] `Env::names_mut` and `Env::displace_names`
    // exempt root scope `/` from per-input import tables, so `Env::import` (under
    // `CFlag::ReplaceImports`) and `Env::import_glob` mutate global `Env::names["/"]`
    // in place across REPL inputs and debugger commands. Because `LambdaDef` only
    // snapshots `Lexical`, every later instance of an earlier function or `fresh` block
    // recompiles its body against the mutated root imports while substituting the
    // definition's original checked types—producing JIT raw-pointer arithmetic
    // (`ArcStr` address + 1 returned as `i64`), `SIGABRT` in `graphix_shape_mismatch`,
    // `fusion::kernel` slot-mismatch panics on `cast<T>`, silent wrong dispatch, glob
    // ambiguity errors, and debugger `use` commands breaking the running program they
    // watch. Give root scope `/` per-input displaced tables like every other scope (so
    // earlier snapshots keep the root imports they were checked with), or have
    // instances reuse their definition's resolved bindings. probe:
    // design/review-2026-12-12/repro/x-scoping-later-use-rebinds-earlier-function.sh
    // (x-scoping-02)
    // 2026-12-13 gemini: Added per-input root scope '/' snapshots on InputTables
    // (snapshotted at Env::enter_input, mirrored on root import/import_glob, read in
    // displaced_at/lookup_in/completion_levels and preserved in interface_view); pin:
    // graphix-types env::test::root_imports_snapshot_per_input_isolates_earlier_views.
    /// The table at `scope` to write, made where there is none: one at any
    /// scope but the root is the input's being compiled.
    fn names_mut(&mut self, scope: &ModPath) -> &mut ScopeNames {
        self.displace_names(scope);
        let input = match (&self.lexical.input, self.names.get(scope)) {
            (Some(input), None) if &*scope.0 != "/" => {
                Some(std::sync::Arc::downgrade(&input.0))
            }
            _ => None,
        };
        let sn = self.names.get_or_default(scope.clone());
        if input.is_some() {
            sn.input = input
        }
        sn
    }

    /// The table at `level` a module declared there took the registry's
    /// slot of — or this input's root snapshot for `/` — which the views
    /// of the input that made it read.
    fn displaced_at(&self, level: &str) -> Option<ScopeNames> {
        let tables = &self.lexical.input.as_ref()?.0;
        if level == "/" {
            return tables
                .has_root
                .load(Ordering::Acquire)
                .then(|| tables.root.read().clone());
        }
        if !tables.any_displaced.load(Ordering::Acquire) {
            return None;
        }
        tables.displaced.read().get(level).cloned()
    }

    /// Begin a top-level input: the views made from here on hold it,
    /// until [`Self::leave_input`] takes what it returns.
    pub fn enter_input(&mut self) -> Option<InputHold> {
        let root = self.names.get("/").cloned().unwrap_or_default();
        mem::replace(&mut self.lexical.input, Some(InputHold::with_root(root)))
    }

    /// End the input begun where [`Self::enter_input`] returned `outer`.
    pub fn leave_input(&mut self, outer: Option<InputHold>) {
        self.lexical.input = outer
    }

    /// Drop per-input registrations whose owning inputs and definitions
    /// are gone: import tables, block type-name lists, block-scoped
    /// abstract representations/names (retaining any still referenced by
    /// live bindings, typedefs, or impls), and body-crossing dynamic module
    /// load counters.
    pub fn sweep_names(&mut self) {
        self.names.retain(|_, sn| sn.input.as_ref().is_none_or(|i| i.strong_count() > 0));
        let mut dead_blocks: LPooled<Vec<ModPath>> = LPooled::take();
        for (scope, bn) in (&self.lexical.block_names).into_iter() {
            if !bn.owners.is_empty() && !bn.owners.iter().any(|w| w.strong_count() > 0) {
                dead_blocks.push(scope.clone());
            }
        }
        for scope in dead_blocks.iter() {
            self.lexical.block_names.remove_cow(scope);
        }
        let mut candidates: LPooled<IntSet<AbstractId>> = LPooled::take();
        for (id, r) in self.abstract_reps.iter() {
            if r.ephemeral.as_ref().is_some_and(|e| !e.alive()) {
                candidates.insert(*id);
            }
        }
        if !candidates.is_empty() {
            let mut pinned: LPooled<IntSet<AbstractId>> = LPooled::take();
            let mut seen: LPooled<AddrSet> = LPooled::take();
            for (_, bind) in self.by_id.iter() {
                if pinned.len() == candidates.len() {
                    break;
                }
                collect_candidate_abstracts(
                    &bind.typ,
                    &candidates,
                    &mut pinned,
                    &mut seen,
                );
            }
            if pinned.len() < candidates.len() {
                for (_, defs) in self.lexical.typedefs.into_iter() {
                    for (_, td) in defs.into_iter() {
                        collect_candidate_abstracts(
                            td.typ(),
                            &candidates,
                            &mut pinned,
                            &mut seen,
                        );
                        if let Some(rep) = &td.rep {
                            collect_candidate_abstracts(
                                rep,
                                &candidates,
                                &mut pinned,
                                &mut seen,
                            );
                        }
                    }
                }
            }
            if pinned.len() < candidates.len() {
                for (_, list) in self.impls.iter() {
                    for im in list.iter() {
                        collect_candidate_abstracts(
                            &im.target,
                            &candidates,
                            &mut pinned,
                            &mut seen,
                        );
                    }
                }
            }
            for id in candidates.iter() {
                if !pinned.contains(id) {
                    self.abstract_reps.remove(id);
                }
            }
        }
        self.block_types.sweep_module_loads();
    }

    /// Whether `level` itself declares `name`: a binding, a type or a
    /// trait.
    fn declares(&self, level: &str, name: &str) -> bool {
        self.lexical.binds.get(level).is_some_and(|v| v.get(name).is_some())
            || self.lexical.typedefs.get(level).is_some_and(|v| v.get(name).is_some())
            || self.lexical.traits.get(level).is_some_and(|v| v.get(name).is_some())
    }

    fn import_target_is_module(&self, e: &ImportEntry) -> bool {
        let check = |lvl: &str| {
            !(e.keyword_anchored && self.is_package_at(lvl, &e.name))
                && self.module_at(lvl, &e.name).is_some()
        };
        if e.keyword_anchored {
            chain_levels(&e.scope).any(check)
        } else {
            check(&e.scope)
        }
    }

    /// True iff an import target currently names something (any
    /// kind), following the chain rule for keyword-anchored entries.
    pub fn import_target_exists(&self, e: &ImportEntry) -> bool {
        let check = |lvl: &str| {
            self.declares(lvl, &e.name)
                || (!(e.keyword_anchored && self.is_package_at(lvl, &e.name))
                    && self.module_at(lvl, &e.name).is_some())
                || (is_block_scope(lvl)
                    && matches!(
                        self.block_types.find(lvl, &e.name),
                        Some(BlockHit::Live(_))
                    ))
        };
        if e.keyword_anchored {
            chain_levels(&e.scope).any(check)
        } else {
            check(&e.scope)
        }
    }

    /// Whether an import target names something a body compiled later
    /// can read: what [`Self::import_target_exists`] finds, or a type a
    /// block's statement list declares further down, which the block's
    /// types name once it is declared ([`Self::block_types`]).
    pub fn import_target_declared(&self, e: &ImportEntry) -> bool {
        let below = |lvl: &str| {
            is_block_scope(lvl)
                && self
                    .lexical
                    .block_names
                    .get(lvl)
                    .is_some_and(|bn| bn.names.get(e.name.as_str()).is_some())
        };
        self.import_target_exists(e)
            || match e.keyword_anchored {
                true => chain_levels(&e.scope).any(below),
                false => below(&e.scope),
            }
    }

    /// Drop every import table at `scope` or any descendant that `own`
    /// made, or no input did. A table another input made stays with the
    /// views of that input ([`Self::displace_names`]).
    pub fn clear_names_under(&mut self, scope: &ModPath, own: Option<&InputHold>) {
        if let Some(own) = own {
            let foreign: LPooled<Vec<ModPath>> = self
                .names
                .iter()
                .filter(|(s, sn)| {
                    scope_is_under(s, scope)
                        && sn.input.as_ref().is_some_and(|o| {
                            Weak::as_ptr(o) != std::sync::Arc::as_ptr(&own.0)
                        })
                })
                .map(|(s, _)| s.clone())
                .collect();
            for s in foreign.iter() {
                Self::displace_foreign(&mut self.names, s, own)
            }
        }
        self.names.retain(|s, _| !scope_is_under(s, scope));
    }

    /// Every import table at `scope` or any descendant, and one at
    /// `scope` itself whether or not it imports anything.
    pub fn names_under(&self, scope: &ModPath) -> Map<ModPath, ScopeNames> {
        let mut names = Map::new();
        names.insert_cow(scope.clone(), ScopeNames::default());
        for (s, sn) in self.names.iter().filter(|(s, _)| scope_is_under(s, scope)) {
            names.insert_cow(s.clone(), sn.clone());
        }
        names
    }

    /// Existing import tables at `scope` or any descendant, without
    /// inserting a synthetic empty entry at `scope`.
    pub fn existing_names_under(&self, scope: &ModPath) -> Map<ModPath, ScopeNames> {
        let mut names = Map::new();
        for (s, sn) in self.names.iter().filter(|(s, _)| scope_is_under(s, scope)) {
            names.insert_cow(s.clone(), sn.clone());
        }
        names
    }

    /// Reinstall a previously snapshotted set of import tables.
    pub fn restore_names(&mut self, saved: &Map<ModPath, ScopeNames>) {
        for (s, sn) in saved.iter() {
            self.names.insert(s.clone(), sn.clone());
        }
    }

    #[must_use]
    pub fn deftype(
        &mut self,
        scope: &ModPath,
        name: &str,
        params: Arc<[(TVar, Option<Type>)]>,
        body: &TypeDefBody,
        public: bool,
        doc: Option<ArcStr>,
        pos: SourcePosition,
        decl: SourcePosition,
        ori: Arc<Origin>,
    ) -> Result<Unguarded> {
        let site = TypeDefSite { public, doc, pos, decl, ori };
        self.deftype_inner(scope, name, params, body, site, false).map(|(u, _)| u)
    }

    /// [`Self::deftype`] for a typedef a block declares among others: an
    /// abstract type registered already is compared with the registered
    /// representation once the block's typedefs are declared, by
    /// [`Self::check_abstract_rep`] over the registered one this returns.
    /// A comparison here would fill the cells of the names it writes
    /// while a later typedef of the block may yet shadow one.
    #[must_use]
    pub fn deftype_in_block(
        &mut self,
        scope: &ModPath,
        name: &str,
        params: Arc<[(TVar, Option<Type>)]>,
        body: &TypeDefBody,
        pos: SourcePosition,
        decl: SourcePosition,
        ori: Arc<Origin>,
    ) -> Result<(Unguarded, Option<Arc<AbstractRep>>)> {
        let site = TypeDefSite { public: false, doc: None, pos, decl, ori };
        self.deftype_inner(scope, name, params, body, site, true)
    }

    fn deftype_inner(
        &mut self,
        scope: &ModPath,
        name: &str,
        params: Arc<[(TVar, Option<Type>)]>,
        body: &TypeDefBody,
        site: TypeDefSite,
        defer: bool,
    ) -> Result<(Unguarded, Option<Arc<AbstractRep>>)> {
        let TypeDefSite { public, doc, pos, decl, ori } = site;
        if name == "ErrChain" && *scope != ModPath::from(["core"]) {
            bail!("ErrChain is the name of core's error chain: no other type may take it")
        }
        if self.lexical.typedefs.get(scope).and_then(|m| m.get(name)).is_some() {
            bail!("{name} is already defined {}", in_scope(scope))
        }
        if self.lexical.traits.get(scope).and_then(|m| m.get(name)).is_some() {
            bail!("{name} is already defined as a trait {}", in_scope(scope))
        }
        // a parameter's name, wherever the definition writes it, is the
        // parameter
        let mut known: LPooled<AHashMap<ArcStr, TVar>> = LPooled::take();
        for (tv, _) in params.iter() {
            known.entry(tv.name.clone()).or_insert_with(|| tv.clone());
        }
        let (typ, rep, own_of_load) = match body {
            TypeDefBody::Alias(typ) => (
                typ.scope_refs_named(scope, &mut known).rewrite_trait_args(self)?,
                None,
                false,
            ),
            TypeDefBody::Abstract(rep) => {
                let formals = GcSlice::from_iter(
                    params.iter().map(|(tv, _)| Type::TVar(tv.clone())),
                );
                let site = self.module_site(scope);
                let id = AbstractId::declared_unnamed(
                    scope,
                    name,
                    decl,
                    &ori,
                    site.as_deref(),
                );
                let (id, own_of_load) = match &self.lexical.load.own {
                    Some(load) => load.own_id(scope, name, id),
                    None => (id, false),
                };
                let typ = Type::Abstract { id, params: formals };
                let rep = match rep {
                    None => None,
                    Some(r) => Some(
                        r.scope_refs_named(scope, &mut known).rewrite_trait_args(self)?,
                    ),
                };
                (typ, rep, own_of_load)
            }
        };
        let params: Arc<[(TVar, Option<Type>)]> =
            Arc::from_iter(params.iter().map(|(tv, tc)| {
                (tv.clone(), tc.as_ref().map(|t| t.scope_refs_named(scope, &mut known)))
            }));
        for b in params.iter().filter_map(|(_, b)| b.as_ref()) {
            b.check_bound(self)?;
        }
        let mut declared: LPooled<AHashSet<ArcStr>> = LPooled::take();
        let mut used: LPooled<AHashMap<ArcStr, TVar>> = LPooled::take();
        typ.collect_tvars(&mut used);
        for t in rep.iter().chain(params.iter().filter_map(|(_, tc)| tc.as_ref())) {
            t.collect_tvars(&mut used);
        }
        for (tv, _) in params.iter() {
            if !declared.insert(tv.name.clone()) {
                bail!("duplicate type variable {tv} in definition of {name}");
            }
        }
        for (_, t) in params.iter() {
            if let Some(t) = t {
                t.check_tvars_declared(&mut declared)?;
            }
        }
        // a variable is a parameter or a quantifier of a `fn<..>` around it
        typ.check_tvars_declared(&declared)?;
        if let Some(rep) = &rep {
            rep.check_tvars_declared(&declared)?;
        }
        for (tv, _) in params.iter() {
            if !used.contains_key(&tv.name) {
                bail!("unused type parameter {tv} in definition of {name}")
            }
        }
        if self.ide.is_lsp() {
            // Typedef bodies are stored, not checked, so their type
            // references are recorded here for the IDE.
            typ.record_ide_refs(self, scope);
        }
        let typ = through_aliases(self, name, &params, &typ).unwrap_or(typ);
        let rep = rep.map(|r| through_aliases(self, name, &params, &r).unwrap_or(r));
        let new = || {
            std::sync::Arc::new(ResolvedRef::new(
                scope.clone(),
                pos,
                ori,
                params.clone(),
                typ.clone(),
            ))
        };
        let (def, seeded) = if defer && is_block_scope(scope) {
            self.block_types.declare(scope, name, new)
        } else {
            (new(), Arc::new(AtomicBool::new(false)))
        };
        let written = match &rep {
            Some(r) if !same_formals(def.params(), &params) => {
                let formals: LPooled<AHashMap<ArcStr, Type>> = def
                    .params()
                    .iter()
                    .map(|(tv, _)| (tv.name.clone(), Type::TVar(tv.clone())))
                    .collect();
                Some(r.replace_tvars(&formals))
            }
            r => r.clone(),
        };
        let td_def = def.clone();
        let td = TypeDef { def, rep: written, doc, seeded };
        let ide_td = self.ide.is_lsp().then(|| td.clone());
        let defs = self.lexical.typedefs.get_or_default_cow(scope.clone());
        defs.insert_cow(name.into(), td);
        // compared with the definition in scope, where a self-reference in
        // the representation resolves
        let mut deferred = None;
        if let (Type::Abstract { id, .. }, Some(rep)) = (&typ, &rep)
            && let Some(old) = self.abstract_reps.get(id).cloned()
        {
            if defer {
                deferred = Some(old);
            } else if !self.rep_unchanged(&old, &params, rep) {
                self.undeftype(scope, name);
                bail!("{}", rep_changed(self, name, &old.rep))
            }
        }
        let mut inserted_rep = None;
        if let (Type::Abstract { id, .. }, Some(rep)) = (&typ, &rep) {
            // A re-registration never hides a published definition.
            let old = self.abstract_reps.get(id).cloned();
            let public = public || old.as_ref().map(|r| r.public).unwrap_or(false);
            let ephemeral =
                match (own_of_load, crosses_body(scope), &self.lexical.input, &old) {
                    (false, true, Some(input), Some(old)) => {
                        if let Some(eph) = &old.ephemeral {
                            eph.add_owner(
                                std::sync::Arc::downgrade(&td_def),
                                std::sync::Arc::downgrade(&input.0),
                            );
                        }
                        old.ephemeral.clone()
                    }
                    (false, true, Some(input), None) => Some(EphemeralAbstract::new(
                        *id,
                        name,
                        std::sync::Arc::downgrade(&td_def),
                        std::sync::Arc::downgrade(&input.0),
                    )),
                    _ => None,
                };
            let need_write = match &old {
                None => true,
                Some(old) => {
                    old.public != public
                        || (old.ephemeral.is_some() && ephemeral.is_none())
                }
            };
            if need_write {
                let r = AbstractRep {
                    scope: scope.clone(),
                    name: ArcStr::from(name),
                    params: params.clone(),
                    rep: rep.clone(),
                    public,
                    named: old.as_ref().map(|o| o.named.clone()).unwrap_or_default(),
                    ephemeral,
                };
                if old.is_none() {
                    inserted_rep = Some(*id);
                }
                self.abstract_reps.insert(*id, Arc::new(r));
            }
        }
        match self.typedef_shape(name, &typ, &td_def) {
            Err(e) => {
                if let Some(id) = inserted_rep {
                    self.abstract_reps.remove(&id);
                }
                self.undeftype(scope, name);
                Err(e)
            }
            Ok(u) => {
                if let Type::Abstract { id, .. } = &typ
                    && !own_of_load
                    && (rep.is_none()
                        || !crosses_body(scope)
                        || self.lexical.input.is_none())
                {
                    id.named(name);
                }
                if name == "ErrChain"
                    && *scope == ModPath::from(["core"])
                    && self.core_errchain.is_none()
                {
                    self.core_errchain = self.capture_core_errchain();
                }
                if let Some(td) = ide_td {
                    self.with_ide(|ide| {
                        ide.typedefs.push((scope.clone(), CompactString::from(name), td))
                    });
                }
                Ok((u, deferred))
            }
        }
    }

    /// Refuse a typedef `name`, whose body is `typ`, that names no value
    /// or unfolds without end. Every self-reference must sit under a
    /// constructor: `type T = [i64, T]` (or `type A = B; type B = A`)
    /// names no value, and contains' coinductive memo would accept it
    /// against anything. And no parameter may come back to its definition
    /// wrapped in a constructor ([`crate::typ::expansive`]): every walk
    /// over a type ends because its unfolding repeats.
    fn typedef_shape(
        &self,
        name: &str,
        typ: &Type,
        def: &std::sync::Arc<ResolvedRef>,
    ) -> Result<Unguarded> {
        let guarded = self.typedef_guard(name, typ, def)?;
        match crate::typ::expansive::expansive(self, def) {
            Expansive::Grows(param) => bail!("{}", expansive(name, &param)),
            Expansive::CyclicBound(param) => bail!(
                "recursive type {name} names itself in the bound of '{}",
                param.name
            ),
            Expansive::Through(param, alias, why) => {
                let told = expansive_through(name, &param, &alias, why);
                match why {
                    Blind::Late => Err(anyhow!(AppliedLate(told))),
                    Blind::Bounded => bail!("{told}"),
                }
            }
            Expansive::Unknown => Ok(guarded.or(Unguarded::Unknown)),
            Expansive::Regular => Ok(guarded),
        }
    }

    /// [`Self::typedef_shape`]'s refusal of a self-reference outside every
    /// constructor.
    fn typedef_guard(
        &self,
        name: &str,
        typ: &Type,
        def: &ResolvedRef,
    ) -> Result<Unguarded> {
        match typ.reaches_unguarded(self, def.def_key()) {
            Unguarded::Reaches => bail!("{}", non_contractive(name)),
            u => Ok(u),
        }
    }

    // XCR gemini for gemini: [bug/high] `Env::rep_unchanged` compares only each formal's
    // `TVar` and `rep` in its shape tuple, completely ignoring each formal's
    // `Option<Type>` parameter bound. When an abstract type at the same `(scope, name)`
    // is redeclared with different parameter bounds (for example in the REPL after
    // shadowing via `use`, or in `debug` after deleting and redeclaring `mod m
    // dynamic`), `Env::deftype_inner` accepts the redeclaration while keeping
    // `old.params` in `self.abstract_reps`, allowing `type Box<'a: i64> = Abstract<'a>`
    // to construct ill-bounded `Box("oops"): Box<string>` when `old` was unbound, or
    // falsely refusing valid `Box("hello")` under `type Box<'a: string> = Abstract<'a>`
    // with `i64 does not contain string` from the old definition. Include parameter
    // bounds in `Env::rep_unchanged` so a bound change is refused just like a
    // representation change. probe:
    // design/review-2026-12-12/repro/t-env-b-rep-unchanged-ignores-bounds.sh
    // (t-env-b-07)
    // 2026-12-13 gemini: Included formal parameter bounds (and presence parity) in
    // Env::rep_unchanged and checked unresolved_names across formal bounds in
    // Env::check_abstract_rep; pin: graphix-types
    // env::test::rep_unchanged_rejects_changed_parameter_bounds.
    /// Whether `params` and `rep` declare what `old` does: the formals by
    /// position, their bounds, then the body.
    fn rep_unchanged(
        &self,
        old: &AbstractRep,
        params: &[(TVar, Option<Type>)],
        rep: &Type,
    ) -> bool {
        if old.params.len() != params.len()
            || old
                .params
                .iter()
                .zip(params.iter())
                .any(|((_, a), (_, b))| a.is_some() != b.is_some())
        {
            return false;
        }
        let shape = |params: &[(TVar, Option<Type>)], rep: &Type| {
            Type::Tuple(GcSlice::from_iter(
                params
                    .iter()
                    .map(|(tv, _)| Type::TVar(tv.clone()))
                    .chain(params.iter().filter_map(|(_, b)| b.clone()))
                    .chain([rep.clone()]),
            ))
        };
        let (was, now) = (shape(&old.params, &old.rep), shape(params, rep));
        was.same_up_to_renaming(self, &now)
    }

    /// Resolve the names the abstract typedef `name` at `scope` writes in
    /// its representation and bounds, and have the registration it made
    /// own the typedefs they name: a body's typedefs leave the env once
    /// the body has compiled, and the registration outlives them. Called
    /// once every typedef its block declares is.
    pub fn own_abstract_rep(&self, scope: &ModPath, name: &str) {
        let Some(td) = self.lexical.typedefs.get(scope).and_then(|m| m.get(name)) else {
            return;
        };
        let Type::Abstract { id, .. } = td.typ() else { return };
        let Some(r) = self.abstract_reps.get(id) else { return };
        if r.named.get().is_some() {
            return;
        }
        let bounds = r.params.iter().filter_map(|(_, b)| b.as_ref());
        let written = || iter::once(&r.rep).chain(bounds.clone());
        let mut seen: LPooled<AddrSet> = LPooled::take();
        for t in written() {
            t.seed_refs_seen(self, &mut seen);
        }
        let mut cells: LPooled<AHashSet<usize>> = LPooled::take();
        let mut defs: LPooled<AHashMap<usize, std::sync::Arc<ResolvedRef>>> =
            LPooled::take();
        for t in written() {
            t.named_defs(&mut cells, &mut defs)
        }
        let _ = r.named.set(defs.drain().map(|(_, d)| d).collect());
    }

    /// Refuse the abstract typedef `name` at `scope` if its representation
    /// is not `old`'s: [`Self::deftype_in_block`]'s comparison, once the
    /// typedefs it names are declared. One that still names nothing is
    /// the check's end's to refuse.
    pub fn check_abstract_rep(
        &self,
        scope: &ModPath,
        name: &str,
        old: &AbstractRep,
    ) -> Result<()> {
        let Some(td) = self.lexical.typedefs.get(scope).and_then(|m| m.get(name)) else {
            return Ok(());
        };
        let Some(rep) = &td.rep else { return Ok(()) };
        let mut unresolved = Vec::new();
        let _ = rep.unresolved_names(self, &mut unresolved);
        for b in td.def.params().iter().filter_map(|(_, b)| b.as_ref()) {
            let _ = b.unresolved_names(self, &mut unresolved);
        }
        if unresolved.is_empty() && !self.rep_unchanged(old, td.def.params(), rep) {
            bail!("{}", rep_changed(self, name, &old.rep))
        }
        Ok(())
    }

    /// [`Self::deftype`]'s check of a typedef's shape again, for a
    /// definition whose body named something not defined yet: at the end
    /// of the check every name it reaches is. `Unknown` while a name it
    /// reaches is still undefined.
    pub fn check_typedef(&self, scope: &ModPath, name: &str) -> Result<Unguarded> {
        let Some(def) = self.declared_def(scope, name) else {
            return Ok(Unguarded::Guarded);
        };
        self.typedef_shape(name, def.typ(), &def)
    }

    /// The definition of the typedef `name` declares at `scope`: its
    /// lexical entry, or a block's, which outlives the block's compile
    /// in [`Self::block_types`].
    fn declared_def(
        &self,
        scope: &ModPath,
        name: &str,
    ) -> Option<std::sync::Arc<ResolvedRef>> {
        if let Some(td) = self.lexical.typedefs.get(scope).and_then(|m| m.get(name)) {
            return Some(td.def.clone());
        }
        match self.block_types.find(scope, name) {
            Some(BlockHit::Live(def)) if is_block_scope(scope) => Some(def),
            _ => None,
        }
    }

    /// [`Self::check_typedef`] of the self-references alone, and whether
    /// the definition is known not to be expansive: a walk found it, or
    /// another definition's walk that reached it, regular.
    pub fn check_typedef_guard(
        &self,
        scope: &ModPath,
        name: &str,
    ) -> Result<(Unguarded, bool)> {
        let Some(def) = self.declared_def(scope, name) else {
            return Ok((Unguarded::Guarded, true));
        };
        let regular = def.params().is_empty() || def.regular.get().is_some();
        Ok((self.typedef_guard(name, def.typ(), &def)?, regular))
    }

    /// The representation of the Graphix-minted abstract type `id`, if
    /// its definition is visible from `from` (the defining scope and
    /// its subtree).
    pub fn abstract_rep(&self, id: AbstractId, from: &ModPath) -> Option<&AbstractRep> {
        let r = self.abstract_reps.get(&id)?;
        let declares = |t: &Type| matches!(t, Type::Abstract { id: d, .. } if *d == id);
        let visible = r.public
            || chain_levels(from).any(|scope| {
                match self
                    .lexical
                    .typedefs
                    .get(scope)
                    .and_then(|m| m.get(r.name.as_str()))
                {
                    Some(def) => def.rep.is_some() && declares(def.typ()),
                    None => {
                        is_block_scope(scope)
                            && matches!(self.block_types.find(scope, &r.name),
                                Some(BlockHit::Live(def)) if declares(def.typ()))
                    }
                }
            });
        visible.then_some(&**r)
    }

    /// Fill the resolution cell of every `Type::Ref` reachable from a
    /// registered typedef body, for env-free expansion
    /// (`TypeRef::expand_cell`). Must run after the check, when every
    /// name's final target is registered: before elaboration, whose
    /// instances expand their callers' types under their definitions'
    /// envs, and again before fusion for what elaboration registered.
    pub fn seed_typedef_refs(&self) {
        self.seed_typedef_refs_under(&ModPath::root())
    }

    /// [`Self::seed_typedef_refs`] for the typedefs at `scope` and below:
    /// a module's own, in the module's env.
    pub fn seed_typedef_refs_under(&self, scope: &ModPath) {
        let _profile = profile::phase(Phase::SeedTypes);
        let mut memo = crate::typ::SeedMemo::new();
        let under =
            self.lexical.typedefs.into_iter().filter(|(s, _)| scope_is_under(s, scope));
        for (_, defs) in under {
            for (_, td) in defs.into_iter() {
                if td.seeded.load(Ordering::Relaxed) {
                    continue;
                }
                let complete = memo.visit_def(&td.def, self)
                    & td.rep
                        .as_ref()
                        .is_none_or(|rep| rep.seed_refs_memo(self, &mut memo));
                if complete {
                    td.seeded.store(true, Ordering::Relaxed);
                }
            }
        }
        for (_, bt) in self.block_types.live_under(scope) {
            if bt.seeded.load(Ordering::Relaxed) {
                continue;
            }
            if let Some(def) = bt.def.upgrade()
                && memo.visit_def(&def, self)
            {
                bt.seeded.store(true, Ordering::Relaxed);
            }
        }
    }

    /// Mark the abstract type `id`'s definition exported: its
    /// interface (or interface-less module) published the body.
    pub fn publish_abstract_rep(&mut self, id: AbstractId) {
        if let Some(r) = self.abstract_reps.get(&id)
            && !r.public
        {
            let r = AbstractRep { public: true, ..(**r).clone() };
            self.abstract_reps.insert(id, Arc::new(r));
        }
    }

    /// Mark exported the representation of every abstract type defined
    /// at `scope` itself.
    pub fn publish_abstract_reps_at(&mut self, scope: &ModPath) {
        let ids: LPooled<Vec<AbstractId>> = match self.lexical.typedefs.get(scope) {
            None => LPooled::take(),
            Some(defs) => defs
                .into_iter()
                .filter_map(|(_, td)| match (td.typ(), &td.rep) {
                    (Type::Abstract { id, .. }, Some(_)) => Some(*id),
                    _ => None,
                })
                .collect(),
        };
        for id in ids.iter() {
            self.publish_abstract_rep(*id);
        }
    }

    /// Is `id` a Graphix-minted (not Rust-backed) abstract type?
    pub fn abstract_minted(&self, id: AbstractId) -> bool {
        self.abstract_reps.get(&id).is_some()
    }

    /// The definition `name` names at `scope`, for a holder that must
    /// keep it alive past the env entry (the node that declared it).
    #[doc(hidden)]
    pub fn typedef_definition(
        &self,
        scope: &ModPath,
        name: &str,
    ) -> Option<std::sync::Arc<ResolvedRef>> {
        self.lexical
            .typedefs
            .get(scope)
            .and_then(|m| m.get(name))
            .map(|td| td.def.clone())
    }

    /// Record the type names the statement list at `scope` (a block, a
    /// module's body, a script) declares before its statements compile: a
    /// name it declares means its type throughout it, so before its
    /// declaration it is never an outer type of the name or one a `use`
    /// or a prelude brings ([`Lexical::block_names`]).
    pub fn open_block<'a>(
        &mut self,
        scope: &ModPath,
        names: impl IntoIterator<Item = &'a str>,
    ) {
        let mut names = names.into_iter().peekable();
        if names.peek().is_some() {
            let entry =
                Arc::make_mut(self.lexical.block_names.get_or_default_cow(scope.clone()));
            for n in names {
                entry.names.insert_cow(CompactString::from(n), ());
            }
            if is_block_scope(scope) {
                match &self.lexical.input {
                    Some(input) => {
                        let ptr = std::sync::Arc::as_ptr(&input.0);
                        if !entry.owners.iter().any(|w| Weak::as_ptr(w) == ptr) {
                            entry.owners.push(std::sync::Arc::downgrade(&input.0));
                        }
                    }
                    None => entry.owners.clear(),
                }
            }
        }
    }

    /// The statement list at `scope` begins to compile: record what its
    /// statements may change of the names read through its level
    /// ([`Unsettled`]). The entry it replaces, for [`Self::close_list`].
    pub fn open_list(&mut self, scope: &ModPath, later: Unsettled) -> Option<OpenList> {
        match later.is_empty() {
            true if self.unsettled.is_empty() => None,
            true => self.unsettled.remove_cow(scope),
            false => self.unsettled.insert_cow(scope.clone(), (Arc::new(later), 0)),
        }
    }

    /// Statement `stmt` of the list at `scope`, a `use` or a module,
    /// begins to compile: what it brings is no longer to come.
    pub fn settle_statement(&mut self, scope: &ModPath, stmt: usize) {
        if let Some((_, from)) = self.unsettled.get_mut_cow(scope) {
            *from = stmt + 1
        }
    }

    /// The list at `scope` has compiled: `prev` is what
    /// [`Self::open_list`] replaced.
    pub fn close_list(&mut self, scope: &ModPath, prev: Option<OpenList>) {
        match prev {
            Some(prev) => drop(self.unsettled.insert_cow(scope.clone(), prev)),
            None if self.unsettled.is_empty() => (),
            None => drop(self.unsettled.remove_cow(scope)),
        }
    }

    /// Forget the names [`Self::open_block`] recorded for the module's
    /// body or script at `scope`, whose statements have compiled: the
    /// lexical maps hold what it declares, and a name they lose (one its
    /// interface hides, one deleted) is no longer its own. A block's stay
    /// until [`Self::sweep_names`] drops them with their input.
    pub fn close_block(&mut self, scope: &ModPath) {
        if !is_block_scope(scope) {
            self.lexical.block_names.remove_cow(scope);
        }
    }

    /// Drop the name `name` at `scope`. An abstract type's
    /// representation stays: every compile of one source typedef
    /// registers the same one, and a live compile still constructs it.
    pub fn undeftype(&mut self, scope: &ModPath, name: &str) {
        if let Some(defs) = self.lexical.typedefs.get_mut_cow(scope) {
            defs.remove_cow(&CompactString::from(name));
            if defs.len() == 0 {
                self.lexical.typedefs.remove_cow(scope);
            }
        }
    }

    /// Drop the lexical entries (modules, binds, typedefs, traits) at
    /// `scope` or below; the number of names they held. The bindings
    /// themselves stay registered.
    pub fn unbind_lexical_under(&mut self, scope: &str) -> usize {
        fn drop_scopes<V: Clone>(
            m: &mut Map<ModPath, Map<CompactString, V>>,
            scope: &str,
        ) -> usize {
            let mut n = 0;
            *m = retain(m, |s, names| {
                let under = scope_is_under(s, scope);
                if under {
                    n += names.len();
                }
                !under
            });
            n
        }
        self.lexical.modules =
            retain_set(&self.lexical.modules, |s| !scope_is_under(s, scope));
        self.lexical.block_names =
            retain(&self.lexical.block_names, |s, _| !scope_is_under(s, scope));
        drop_scopes(&mut self.lexical.binds, scope)
            + drop_scopes(&mut self.lexical.typedefs, scope)
            + drop_scopes(&mut self.lexical.traits, scope)
    }

    /// Drop everything registered at `scope` or any descendant, so a
    /// package's source can re-register under the same scope: the
    /// lexical entries, the imports, and every global entry declared
    /// there (bindings the lexical maps no longer name included).
    /// Returns the number of bind, typedef and trait names removed.
    pub fn unbind_scope_subtree(&mut self, scope: &ModPath) -> usize {
        let under = |s: &ModPath| scope_is_under(s, scope);
        let removed = self.unbind_lexical_under(scope);
        // every registry by name: one a new field adds is cleared here, or
        // named exempt
        let Env {
            by_id,
            byref_chain,
            // the lexical maps, which unbind_lexical_under cleared
            lexical: _,
            names,
            abstract_reps,
            trait_defs,
            trait_methods,
            trait_anchors,
            impls,
            kept_traits,
            kept_impls,
            poly_binds,
            // a package stays registered across its recheck
            package_roots: _,
            package_overrides: _,
            // each load names its blocks apart
            block_types: _,
            ide: _,
            // a list's, while it compiles
            unsettled: _,
            hidden_impls: _,
            recorded: _,
            core_errchain,
        } = self;
        if under(&ModPath::from(["core"])) {
            *core_errchain = None;
        }
        names.retain(|s, _| !under(s));
        let binds: LPooled<Vec<BindId>> = by_id
            .into_iter()
            .filter(|(_, b)| under(&b.scope))
            .map(|(id, _)| *id)
            .collect();
        by_id.remove_many(binds.iter().copied());
        trait_methods.remove_many(binds.iter().copied());
        trait_anchors.remove_many(binds.iter().copied());
        kept_traits.remove_many(binds.iter().copied());
        kept_impls.remove_many(binds.iter().copied());
        poly_binds.remove_many(binds.iter().copied());
        byref_chain.remove_many(binds.iter().copied());
        abstract_reps.retain(|_, r| !under(&r.scope));
        let traits: LPooled<Vec<TraitId>> = (&*trait_defs)
            .into_iter()
            .filter(|(_, d)| under(&d.scope))
            .map(|(id, _)| *id)
            .collect();
        trait_defs.remove_many(traits.iter().copied());
        impls.remove_many(traits.iter().copied());
        let impls: LPooled<Vec<Arc<ImplDef>>> = (&*impls)
            .into_iter()
            .flat_map(|(_, l)| l.iter())
            .filter(|im| under(&im.scope))
            .cloned()
            .collect();
        for im in &*impls {
            self.unregister_impl(im);
        }
        removed
    }

    /// Create a new binding, shadowing an existing one in the same scope.
    pub fn bind_variable(
        &mut self,
        scope: &ModPath,
        name: &str,
        typ: Type,
        pos: SourcePosition,
        ori: Arc<Origin>,
    ) -> &mut Bind {
        let id = BindId::new();
        self.lexical
            .binds
            .get_or_default_cow(scope.clone())
            .insert_cow(CompactString::from(name), id);
        let bind = Bind {
            id,
            scope: scope.clone(),
            doc: None,
            name: CompactString::from(name),
            typ,
            pos,
            ori,
            binder: None,
        };
        self.mirror_bind(&bind);
        self.by_id.insert(id, Arc::new(bind));
        Arc::make_mut(self.by_id.get_mut(&id).expect("just inserted"))
    }

    /// Create a compiler-synthesized binding by id alone, not entered in
    /// `lexical.binds` (so it never shadows or leaks into a lexical view).
    pub fn bind_synthetic(
        &mut self,
        scope: &ModPath,
        name: &str,
        typ: Type,
        pos: SourcePosition,
        ori: Arc<Origin>,
    ) -> BindId {
        let id = BindId::new();
        let bind = Bind {
            id,
            scope: scope.clone(),
            doc: None,
            name: CompactString::from(name),
            typ,
            pos,
            ori,
            binder: None,
        };
        self.by_id.insert(id, Arc::new(bind));
        id
    }

    /// Give the binding `id` the type `typ`. Every reference compiled
    /// afterwards reads it; the IDE mirror gets the binding again, and
    /// its latest entry wins.
    pub fn retype(&mut self, id: BindId, typ: Type) {
        if let Some(b) = self.by_id.get_mut(&id) {
            Arc::make_mut(b).typ = typ;
            let b = b.clone();
            self.mirror_bind(&b);
        }
    }

    /// Give the IDE the binding as it stands. One a lowering named is
    /// given only as the name the seq declared it by, where it did: no
    /// source wrote any other, so no query or completion may answer it.
    fn mirror_bind(&self, b: &Bind) {
        self.with_ide(|ide| {
            if !is_lowered(&b.name) {
                return ide.binds.push(b.clone());
            }
            if let Some(Lowered { written, decl: Some((pos, ori)), .. }) =
                ide.lowered_entry(b.name.as_str())
            {
                let mut b = b.clone();
                b.name = written.as_str().into();
                b.pos = *pos;
                b.ori = ori.clone();
                ide.binds.push(b)
            }
        })
    }

    /// Record that `id` is bound by a select arm's pattern, over a
    /// scrutinee whose fires come from `inputs`.
    pub fn mark_pattern_bind(&mut self, id: BindId, inputs: Arc<[BindId]>) {
        if let Some(b) = self.by_id.get_mut(&id) {
            Arc::make_mut(b).binder = Some(Binder::SelectPattern(inputs));
        }
    }

    /// The inputs a pattern bind is a facet of: those whose fires reach
    /// its select's scrutinee, closed over enclosing pattern binds.
    /// `None` for any other bind.
    pub fn pattern_inputs(&self, id: BindId) -> Option<&[BindId]> {
        match self.by_id.get(&id).and_then(|b| b.binder.as_ref()) {
            Some(Binder::SelectPattern(inputs)) => Some(inputs),
            Some(Binder::LetPattern | Binder::Referent) | None => None,
        }
    }

    /// Record that `id` is bound by a destructuring `let`'s pattern.
    pub fn mark_let_pattern(&mut self, id: BindId) {
        if let Some(b) = self.by_id.get_mut(&id) {
            Arc::make_mut(b).binder = Some(Binder::LetPattern);
        }
    }

    pub fn unbind_variable(&mut self, id: BindId) {
        self.unbind_name(id);
        self.poly_binds.remove(&id);
        self.by_id.remove(&id);
    }

    pub fn unbind_name(&mut self, id: BindId) {
        if let Some(b) = self.by_id.get(&id) {
            if let Some(binds) = self.lexical.binds.get_mut_cow(&b.scope) {
                if binds.get(&b.name) == Some(&id) {
                    binds.remove_cow(&b.name);
                }
                if binds.len() == 0 {
                    self.lexical.binds.remove_cow(&b.scope);
                }
            }
        }
    }

    /// An env holding the typedefs `defs` at the root, each named `Name`
    /// or `Name<'a, ..>` (a body `Abstract<rep>` declares an abstract
    /// type), and `t` there, every reference seeded. For tests.
    #[cfg(test)]
    pub fn typed_at_root(defs: &[(&str, &str)], t: &str) -> Result<(Env, Type)> {
        use crate::expr::parser::parse_type;
        let root = ModPath::root();
        let mut env = Env::default();
        for (name, body) in defs {
            let (name, params) = name.split_once('<').unwrap_or((name, ""));
            let params = params.trim_end_matches('>').split(',').map(str::trim);
            let params = Arc::from_iter(params.filter(|p| !p.is_empty()).map(|p| {
                (TVar::empty_named(ArcStr::from(p.trim_start_matches('\''))), None)
            }));
            env.deftype(
                &root,
                name,
                params,
                &match body.strip_prefix("Abstract<").and_then(|b| b.strip_suffix('>')) {
                    Some(rep) => TypeDefBody::Abstract(Some(parse_type(rep)?)),
                    None => TypeDefBody::Alias(parse_type(body)?),
                },
                true,
                None,
                Default::default(),
                Default::default(),
                Arc::new(Default::default()),
            )?;
        }
        env.seed_typedef_refs();
        let t = parse_type(t)?.scope_refs(&root);
        t.seed_refs(&env);
        Ok((env, t))
    }
}

#[cfg(test)]
mod test {
    use super::*;
    use crate::{expr::parser::parse_type, is_block_component};

    #[test]
    fn seed_typedef_refs_chain_is_linear_and_tracks_incomplete_cycles() {
        let root = ModPath::root();
        let mut env = Env::default();
        let pos = SourcePosition::default();
        let ori = Arc::new(Origin::default());
        const N: usize = 5000;
        for i in 0..N {
            let name = format_compact!("T{i}");
            let body = if i == 0 {
                parse_type("i64").unwrap()
            } else {
                parse_type(&format_compact!("[T{}, i64]", i - 1)).unwrap()
            };
            env.deftype(
                &root,
                &name,
                Arc::from_iter([]),
                &TypeDefBody::Alias(body),
                true,
                None,
                pos,
                pos,
                ori.clone(),
            )
            .unwrap();
        }
        // A two-node cycle where one side reaches an unresolved name: neither
        // typedef in the cycle may be marked seeded until Missing is defined.
        for (name, ty) in [("CycA", "`A(CycB)"), ("CycB", "`B(CycA, Missing)")] {
            env.deftype(
                &root,
                name,
                Arc::from_iter([]),
                &TypeDefBody::Alias(parse_type(ty).unwrap()),
                true,
                None,
                pos,
                pos,
                ori.clone(),
            )
            .unwrap();
        }
        let st = std::time::Instant::now();
        env.seed_typedef_refs();
        assert!(
            st.elapsed().as_secs() < 5,
            "seeding 5000-typedef chain took {:?}",
            st.elapsed()
        );
        let defs = env.lexical.typedefs.get(&root).unwrap();
        assert!(defs.get("T0").unwrap().seeded.load(Ordering::Relaxed));
        assert!(
            defs.get(&format_compact!("T{}", N - 1))
                .unwrap()
                .seeded
                .load(Ordering::Relaxed)
        );
        assert!(!defs.get("CycA").unwrap().seeded.load(Ordering::Relaxed));
        assert!(!defs.get("CycB").unwrap().seeded.load(Ordering::Relaxed));
        env.deftype(
            &root,
            "Missing",
            Arc::from_iter([]),
            &TypeDefBody::Alias(parse_type("string").unwrap()),
            true,
            None,
            pos,
            pos,
            ori,
        )
        .unwrap();
        env.seed_typedef_refs();
        let defs = env.lexical.typedefs.get(&root).unwrap();
        assert!(defs.get("CycA").unwrap().seeded.load(Ordering::Relaxed));
        assert!(defs.get("CycB").unwrap().seeded.load(Ordering::Relaxed));
    }

    #[test]
    fn sweep_names_drops_dead_block_registrations() {
        let mut env = Env::default();
        let pos = SourcePosition::default();
        let mut dead_ids = Vec::new();
        for i in 0..64u32 {
            let outer = env.enter_input();
            let block = ModPath::from([format_compact!("#do{i}")]);
            let mod_scope =
                ModPath::from([format_compact!("#do{i}"), CompactString::const_new("d")]);
            let ori = Arc::new(Origin::new(
                None,
                Source::Program,
                ArcStr::from(format!("{{ type C = Abstract<i64>; C({i}).0 }}").as_str()),
            ));
            env.open_block(&block, ["C"]);
            env.deftype_in_block(
                &block,
                "C",
                Arc::from_iter([]),
                &TypeDefBody::Abstract(Some(Type::Any)),
                pos,
                pos,
                ori.clone(),
            )
            .unwrap();
            let id = match env
                .lexical
                .typedefs
                .get(&block)
                .and_then(|m| m.get("C"))
                .unwrap()
                .typ()
            {
                Type::Abstract { id, .. } => *id,
                _ => unreachable!(),
            };
            dead_ids.push(id);
            env.declare_module_site(&mod_scope, &ori, pos);
            let _ = env.load_key(&mod_scope, &ori, pos);
            env.undeftype(&block, "C");
            env.close_block(&block);
            env.leave_input(outer);
        }
        // Keep one live input with a saved lexical snapshot and typedef definition.
        let outer = env.enter_input();
        let live_block = ModPath::from(["#do_live"]);
        let live_mod = ModPath::from(["#do_live", "d"]);
        let live_ori = Arc::new(Origin::new(
            None,
            Source::Program,
            arcstr::literal!("{ type LiveC = Abstract<i64>; LiveC(0).0 }"),
        ));
        env.open_block(&live_block, ["LiveC"]);
        env.deftype_in_block(
            &live_block,
            "LiveC",
            Arc::from_iter([]),
            &TypeDefBody::Abstract(Some(Type::Any)),
            pos,
            pos,
            live_ori.clone(),
        )
        .unwrap();
        let live_id = match env
            .lexical
            .typedefs
            .get(&live_block)
            .and_then(|m| m.get("LiveC"))
            .unwrap()
            .typ()
        {
            Type::Abstract { id, .. } => *id,
            _ => unreachable!(),
        };
        let live_def = env.typedef_definition(&live_block, "LiveC").unwrap();
        env.declare_module_site(&live_mod, &live_ori, pos);
        let _ = env.load_key(&live_mod, &live_ori, pos);
        let held_lexical = env.lexical();
        env.undeftype(&live_block, "LiveC");
        env.close_block(&live_block);
        env.leave_input(outer);

        env.sweep_names();
        assert_eq!(env.lexical.block_names.len(), 1);
        assert!(env.lexical.block_names.get(&live_block).is_some());
        assert_eq!(env.abstract_reps.len(), 1);
        assert!(env.abstract_minted(live_id));
        assert_eq!(live_id.name().as_deref(), Some("LiveC"));
        assert_eq!(env.block_types.0.read().module_loads.len(), 1);
        for id in &dead_ids {
            assert!(!env.abstract_minted(*id));
            assert!(id.name().is_none());
        }

        drop(live_def);
        drop(held_lexical);
        env.sweep_names();
        assert_eq!(env.lexical.block_names.len(), 0);
        assert_eq!(env.abstract_reps.len(), 0);
        assert!(live_id.name().is_none());
        assert_eq!(env.block_types.0.read().module_loads.len(), 0);
    }

    #[test]
    fn sweep_names_rollback_and_escaped_binding_pin() {
        let mut env = Env::default();
        let pos = SourcePosition::default();
        let outer = env.enter_input();
        let block = ModPath::from(["#do_rb"]);
        let ori = Arc::new(Origin::new(
            None,
            Source::Program,
            arcstr::literal!("{ type Esc = Abstract<i64>; Esc(42) }"),
        ));
        env.open_block(&block, ["Esc"]);
        env.deftype_in_block(
            &block,
            "Esc",
            Arc::from_iter([]),
            &TypeDefBody::Abstract(Some(Type::Any)),
            pos,
            pos,
            ori.clone(),
        )
        .unwrap();
        let id = match env
            .lexical
            .typedefs
            .get(&block)
            .and_then(|m| m.get("Esc"))
            .unwrap()
            .typ()
        {
            Type::Abstract { id, .. } => *id,
            _ => unreachable!(),
        };
        env.undeftype(&block, "Esc");
        env.close_block(&block);
        env.leave_input(outer);

        // Sweeping a cloned Env (as GXRt::check or a rolled-back compile does)
        // must neither lose the original's name nor leave its entries unsweepable.
        let mut check_clone = env.clone();
        check_clone.sweep_names();
        assert_eq!(check_clone.lexical.block_names.len(), 0);
        assert_eq!(check_clone.abstract_reps.len(), 0);
        assert_eq!(env.lexical.block_names.len(), 1);
        assert!(env.abstract_minted(id));
        assert_eq!(id.name().as_deref(), Some("Esc"));

        // An escaped live binding referencing `id` keeps its rep and name alive
        // across sweeps even after the declaring input and typedef drop.
        let root = ModPath::root();
        let escaped_bind = env
            .bind_variable(
                &root,
                "b",
                Type::Abstract { id, params: GcSlice::from_iter([]) },
                pos,
                ori,
            )
            .id;
        env.sweep_names();
        assert_eq!(env.lexical.block_names.len(), 0);
        assert!(env.abstract_minted(id));
        assert_eq!(id.name().as_deref(), Some("Esc"));

        // Once the surviving binding is unbound, the next sweep drops both.
        env.unbind_variable(escaped_bind);
        env.sweep_names();
        assert!(!env.abstract_minted(id));
        assert!(id.name().is_none());

        // A rolled-back compile whose error retains the input's EphemeralKeep
        // keeps the ephemeral abstract name alive until it drops, then releases it.
        let keep = EphemeralKeep::new();
        let rolled_id = {
            let _in_abstracts = InAbstracts::enter(keep.clone());
            let mut rolled = Env::default();
            let outer = rolled.enter_input();
            let block = ModPath::from(["#do_rb_err"]);
            let ori = Arc::new(Origin::new(
                None,
                Source::Program,
                arcstr::literal!(
                    "{ type ErrAbs = Abstract<i64>; let x: string = ErrAbs(1) }"
                ),
            ));
            rolled.open_block(&block, ["ErrAbs"]);
            rolled
                .deftype_in_block(
                    &block,
                    "ErrAbs",
                    Arc::from_iter([]),
                    &TypeDefBody::Abstract(Some(Type::Any)),
                    pos,
                    pos,
                    ori,
                )
                .unwrap();
            let id = match rolled
                .lexical
                .typedefs
                .get(&block)
                .and_then(|m| m.get("ErrAbs"))
                .unwrap()
                .typ()
            {
                Type::Abstract { id, .. } => *id,
                _ => unreachable!(),
            };
            rolled.leave_input(outer);
            // Dropping `rolled` simulates Saved::restore dropping Env's AbstractRep.
            id
        };
        assert_eq!(rolled_id.name().as_deref(), Some("ErrAbs"));
        drop(keep);
        assert!(rolled_id.name().is_none());
    }

    #[test]
    fn two_forks_registering_one_glob_join() {
        let mut env = Env::default();
        let scope = ModPath::from(["blk"]);
        let str = || Glob::Module(ModPath::from(["str"]));
        env.import_glob(&scope, str());
        let (mut a, mut b) = (env.fork(), env.fork());
        a.import_glob(&scope, str());
        b.import_glob(&scope, str());
        env.join(a);
        env.join(b);
    }

    #[test]
    fn mod_root_strips_marked() {
        assert_eq!(mod_root("/m/tui/#do1/#fn7"), "/m/tui");
        assert_eq!(mod_root("/#do1"), "/");
        assert_eq!(mod_root("/#do1/foo"), "/#do1/foo");
        assert_eq!(mod_root("/"), "/");
        assert_eq!(mod_root("/a/b"), "/a/b");
        assert!(is_block_component("#do1"));
        assert!(!is_block_component("do1"));
    }

    #[test]
    fn chain_stops_at_module_root() {
        let levels: Vec<&str> = chain_levels("/m/tui/#do1/#fn7").collect();
        assert_eq!(levels, vec!["/m/tui/#do1/#fn7", "/m/tui/#do1", "/m/tui"]);
        let levels: Vec<&str> = chain_levels("/#do1").collect();
        assert_eq!(levels, vec!["/#do1", "/"]);
        let levels: Vec<&str> = chain_levels("/").collect();
        assert_eq!(levels, vec!["/"]);
    }

    #[test]
    fn package_root_is_a_package_or_the_root() {
        let mut env = Env::default();
        assert_eq!(env.package_root("/"), "/");
        assert_eq!(env.package_root("/a/b"), "/");
        assert_eq!(env.package_root("/#do1"), "/");
        assert_eq!(env.package_root("/#do1/#block3/test"), "/");
        assert_eq!(env.package_root("/#fn7/m"), "/");
        env.package_roots.insert(ArcStr::from("pkg"));
        assert_eq!(env.package_root("/pkg/#do1/sub"), "/pkg");
    }

    /// A recursive typedef's body reaches its own resolution cell once
    /// seeded; the cell is weak, so the definition goes with the env.
    #[test]
    fn recursive_typedefs_free_with_their_env() {
        let mut env = Env::default();
        let scope = ModPath::root();
        for src in [
            "type L = [`Nil, `Cons(i64, L)]",
            "type A = [`End, `A(B)]",
            "type B = [`End, `B(A)]",
        ] {
            let expr = crate::expr::parser::parse_one(src).unwrap();
            let crate::expr::ExprKind::TypeDef(td) = &expr.kind else { unreachable!() };
            env.deftype(
                &scope,
                &td.name,
                td.params.clone(),
                &td.body,
                true,
                None,
                expr.pos,
                expr.pos,
                expr.ori.clone(),
            )
            .unwrap();
        }
        env.seed_typedef_refs();
        let defs = env.lexical.typedefs.get(&scope).unwrap();
        fn names_itself(t: &Type, def: &std::sync::Arc<ResolvedRef>) -> bool {
            let mut found = matches!(t, Type::Ref(tr)
                if tr.resolved().is_some_and(|r| std::sync::Arc::ptr_eq(&r, def)));
            t.for_each_child(&mut |c| found |= names_itself(c, def));
            found
        }
        let l = defs.get("L").unwrap();
        assert!(names_itself(l.typ(), &l.def), "the seeded body must reach its own cell");
        let held: LPooled<Vec<std::sync::Weak<ResolvedRef>>> = ["L", "A", "B"]
            .iter()
            .map(|n| std::sync::Arc::downgrade(&defs.get(*n).unwrap().def))
            .collect();
        drop(env);
        for w in held.iter() {
            assert!(w.upgrade().is_none(), "a definition outlived its env");
        }
    }

    /// Removing a scope drops the abstract representation its typedef
    /// minted, so a type re-registered at that path is a new one.
    #[test]
    fn unbind_scope_drops_abstract_reps() {
        let mut env = Env::default();
        let scope = ModPath::from(["pkg"]);
        let ori = Arc::new(Origin::default());
        let register = |env: &mut Env, body: &TypeDefBody| {
            env.deftype(
                &scope,
                "Key",
                Arc::from_iter([]),
                body,
                true,
                None,
                SourcePosition::default(),
                SourcePosition::default(),
                ori.clone(),
            )
            .unwrap()
        };
        register(&mut env, &TypeDefBody::Abstract(Some(Type::Any)));
        let id = AbstractId::of(&scope, "Key");
        assert!(env.abstract_minted(id));
        assert!(env.unbind_scope_subtree(&scope) > 0);
        assert!(!env.abstract_minted(id));
        register(&mut env, &TypeDefBody::Abstract(None));
        assert!(!env.abstract_minted(id));
    }

    /// Unbinding a package from a clone of the env (a check, rolled back
    /// by restoring the original) leaves the original's block types.
    #[test]
    fn unbinding_a_clone_keeps_the_block_types() {
        let mut env = Env::default();
        let pkg = ModPath::from(["pkg"]);
        let block = ModPath(pkg.0.append("#do1.1~0"));
        let i64 = Type::Primitive(netidx_value::Typ::I64.into());
        let pos = SourcePosition::default();
        let ori = Arc::new(Origin::default());
        env.deftype_in_block(
            &block,
            "L",
            Arc::from_iter([]),
            &TypeDefBody::Alias(i64),
            pos,
            pos,
            ori,
        )
        .unwrap();
        let live = |env: &Env| {
            matches!(env.block_types.find(&block.0, "L"), Some(BlockHit::Live(_)))
        };
        assert!(live(&env));
        let mut check = env.clone();
        check.unbind_scope_subtree(&pkg);
        assert!(live(&env));
    }

    fn at(env: &mut Env, scope: &ModPath, name: &str) -> BindId {
        let ori = Arc::new(Origin::default());
        env.bind_variable(scope, name, Type::Any, SourcePosition::default(), ori).id
    }

    fn import(env: &mut Env, scope: &ModPath, from: &ModPath, name: &str) {
        let entry = ImportEntry {
            scope: from.clone(),
            name: name.into(),
            keyword_anchored: false,
            pos: SourcePosition::default(),
            ori: Arc::new(Origin::default()),
            name_at: SourcePosition::default(),
            used: Default::default(),
        };
        env.import(scope, name, entry, false).unwrap()
    }

    /// A module that imports nothing sees nothing, and an imported name
    /// brings itself alone.
    #[test]
    fn an_imported_view_holds_what_is_imported() {
        let mut env = Env::default();
        let (sys, net) = (ModPath::from(["sys"]), ModPath::from(["sys", "net"]));
        let m = ModPath::from(["m"]);
        for p in [&sys, &net, &m] {
            env.lexical.modules.insert_cow(p.clone());
        }
        at(&mut env, &net, "publish");
        at(&mut env, &net, "subscribe");
        let t = env.imported_view(&m, env.names.get(&m), []);
        assert!(t.lexical.binds.get(&net).is_none());
        assert!(!t.lexical.modules.contains(&net));
        import(&mut env, &m, &net, "publish");
        let t = env.imported_view(&m, env.names.get(&m), []);
        let names = t.lexical.binds.get(&net).unwrap();
        assert!(names.get("publish").is_some() && names.get("subscribe").is_none());
        assert!(t.lexical.modules.contains(&net) && t.lexical.modules.contains(&sys));
        assert!(env.lexical.binds.get(&net).unwrap().get("subscribe").is_some());
    }

    /// An imported module brings what is under it; a glob of the root
    /// brings its own names and no package.
    #[test]
    fn an_imported_view_holds_a_module_whole_and_a_globs_level() {
        let mut env = Env::default();
        let (sys, net) = (ModPath::from(["sys"]), ModPath::from(["sys", "net"]));
        let (m, root) = (ModPath::from(["m"]), ModPath::root());
        for p in [&sys, &net, &m] {
            env.lexical.modules.insert_cow(p.clone());
        }
        env.package_roots.insert(ArcStr::from("sys"));
        at(&mut env, &net, "publish");
        at(&mut env, &root, "top");
        import(&mut env, &m, &root, "sys");
        let t = env.imported_view(&m, env.names.get(&m), []);
        assert!(t.lexical.binds.get(&net).unwrap().get("publish").is_some());
        assert!(t.lexical.binds.get(&root).is_none_or(|v| v.get("top").is_none()));
        let mut env = env.clone();
        env.clear_names_under(&m, None);
        env.import_glob(&m, Glob::Module(root.clone()));
        let t = env.imported_view(&m, env.names.get(&m), []);
        assert!(t.lexical.binds.get(&root).unwrap().get("top").is_some());
        assert!(t.lexical.binds.get(&net).is_none());
    }

    /// A keyword-anchored import (`use super::sys`) keeps a binding named
    /// `sys` at its chain levels and never grants the root package `sys`.
    #[test]
    fn an_imported_view_keyword_anchored_import_never_grants_a_package() {
        let mut env = Env::default();
        let (sys, net) = (ModPath::from(["sys"]), ModPath::from(["sys", "net"]));
        let blk = ModPath::from(["#do0"]);
        let m = ModPath::from(["#do0", "m"]);
        let root = ModPath::root();
        for p in [&sys, &net, &m] {
            env.lexical.modules.insert_cow(p.clone());
        }
        env.package_roots.insert(ArcStr::from("sys"));
        at(&mut env, &net, "publish");
        let entry = ImportEntry {
            scope: blk.clone(),
            name: "sys".into(),
            keyword_anchored: true,
            pos: SourcePosition::default(),
            ori: Arc::new(Origin::default()),
            name_at: SourcePosition::default(),
            used: Default::default(),
        };
        // With no binding named `sys` above, `use super::sys` targets nothing.
        assert!(!env.import_target_exists(&entry));
        assert!(!env.import_target_declared(&entry));
        // With a local binding `let sys = ..`, it targets the binding alone.
        at(&mut env, &blk, "sys");
        assert!(env.import_target_exists(&entry));
        env.import(&m, "handle", entry, false).unwrap();
        let t = env.imported_view(&m, env.names.get(&m), []);
        assert!(t.lexical.binds.get(&blk).unwrap().get("sys").is_some());
        assert!(!t.lexical.modules.contains(&sys));
        assert!(!t.lexical.modules.contains(&net));
        assert!(t.lexical.binds.get(&net).is_none());
        // A top-level binding named `sys` works the same way and grants no package.
        let m_root = ModPath::from(["m_root"]);
        let root_entry = ImportEntry {
            scope: root.clone(),
            name: "sys".into(),
            keyword_anchored: true,
            pos: SourcePosition::default(),
            ori: Arc::new(Origin::default()),
            name_at: SourcePosition::default(),
            used: Default::default(),
        };
        assert!(!env.import_target_exists(&root_entry));
        at(&mut env, &root, "sys");
        assert!(env.import_target_exists(&root_entry));
        env.import(&m_root, "sys", root_entry, false).unwrap();
        let t = env.imported_view(&m_root, env.names.get(&m_root), []);
        assert!(t.lexical.binds.get(&root).unwrap().get("sys").is_some());
        assert!(!t.lexical.modules.contains(&sys));
        assert!(!t.lexical.modules.contains(&net));
    }

    /// Everything bound under a package goes, including a shadowed
    /// binding and one the lexical maps no longer name.
    #[test]
    fn unbind_scope_drops_what_the_lexical_maps_lost() {
        let mut env = Env::default();
        let pkg = ModPath::from(["pkg"]);
        let shadowed = at(&mut env, &pkg, "x");
        let live = at(&mut env, &pkg, "x");
        let body = ModPath::from(["pkg", "#fn7"]);
        let local = at(&mut env, &body, "y");
        env.lexical.binds.remove_cow(&body);
        env.poly_binds.insert(local);
        let other = at(&mut env, &ModPath::from(["other"]), "z");
        let ori = Arc::new(Origin::default());
        let pos = SourcePosition::default();
        // a trait of the package, an impl of a trait outside it, an import
        // and a by-ref chain
        let own = env
            .deftrait(
                &pkg,
                &arcstr::literal!("Own"),
                &[],
                false,
                std::iter::empty(),
                None,
                pos,
                ori.clone(),
            )
            .unwrap();
        let outside = env
            .deftrait(
                &ModPath::from(["other"]),
                &arcstr::literal!("Out"),
                &[],
                false,
                std::iter::empty(),
                None,
                pos,
                ori.clone(),
            )
            .unwrap();
        let im = Arc::new(ImplDef {
            trait_id: outside.id,
            trait_anchor: outside.anchor,
            target: Type::Primitive(netidx_value::Typ::I64.into()),
            params: Arc::from_iter([]),
            scope: pkg.clone(),
            methods: Map::default(),
            declared: false,
            load: None,
            pos,
            ori: ori.clone(),
        });
        env.register_impl(im).unwrap();
        env.import_glob(&pkg, Glob::Module(ModPath::from(["other"])));
        env.byref_chain.insert(live, other);
        env.unbind_scope_subtree(&pkg);
        for id in [shadowed, live, local] {
            assert!(env.by_id.get(&id).is_none(), "{id:?}");
        }
        assert!(!env.poly_binds.contains(&local));
        assert!(env.by_id.get(&other).is_some());
        assert!(env.trait_defs.get(&own.id).is_none());
        assert!(env.trait_defs.get(&outside.id).is_some());
        assert!(env.impls.get(&outside.id).is_none_or(|l| l.is_empty()));
        assert!(env.names.get(&pkg).is_none());
        assert!(env.byref_chain.get(&live).is_none());
    }

    /// Deleting a shadowed binding leaves the name to the one that
    /// shadowed it.
    #[test]
    fn unbinding_a_shadowed_binding_keeps_the_name() {
        let mut env = Env::default();
        let m = ModPath::from(["m"]);
        let old = at(&mut env, &m, "x");
        let new = at(&mut env, &m, "x");
        env.unbind_variable(old);
        assert_eq!(env.lexical.binds.get(&m).and_then(|b| b.get("x")), Some(&new));
    }

    /// Module completion offers an import only when it names a module.
    #[test]
    fn module_completion_skips_value_imports() {
        let mut env = Env::default();
        let (m, sub) = (ModPath::from(["m"]), ModPath::from(["m", "sub"]));
        env.lexical.modules.insert_cow(m.clone());
        env.lexical.modules.insert_cow(sub);
        at(&mut env, &m, "val");
        let import = |name: &str| ImportEntry {
            scope: m.clone(),
            name: name.into(),
            keyword_anchored: false,
            pos: SourcePosition::default(),
            ori: Arc::new(Origin::default()),
            name_at: SourcePosition::default(),
            used: Default::default(),
        };
        let root = ModPath::root();
        env.import(&root, "mval", import("val"), false).unwrap();
        env.import(&root, "msub", import("sub"), false).unwrap();
        let found = env.lookup_matching_modules(&root, &ModPath::from(["m"]));
        let found: Vec<String> = found.iter().map(|m| m.to_string()).collect();
        assert!(found.contains(&"msub".to_string()), "{found:?}");
        assert!(!found.contains(&"mval".to_string()), "{found:?}");
        assert!(found.contains(&"m".to_string()), "{found:?}");
    }

    #[test]
    fn super_anchor_walks() {
        let mut env = Env::default();
        assert_eq!(env.super_anchor("/a/b/c", 1).unwrap(), "/a/b");
        assert_eq!(env.super_anchor("/a/b/c", 2).unwrap(), "/a");
        assert_eq!(env.super_anchor("/a", 1).unwrap(), "/");
        assert!(env.super_anchor("/a", 2).is_err());
        assert_eq!(env.super_anchor("/#do1/foo", 1).unwrap(), "/#do1");
        assert!(env.super_anchor("/#do1", 1).is_err());
        env.package_roots.insert(ArcStr::from("pkg"));
        assert!(env.super_anchor("/pkg", 1).is_err());
        assert_eq!(env.super_anchor("/pkg/sub", 1).unwrap(), "/pkg");
    }

    #[test]
    fn scope_under() {
        assert!(scope_is_under("/a/b", "/a"));
        assert!(scope_is_under("/a", "/a"));
        assert!(!scope_is_under("/ab", "/a"));
        assert!(scope_is_under("/anything", "/"));
    }

    #[test]
    fn warning_record_follows_join_order() {
        let mut env = Env::default();
        env.record_warnings();
        let ori = Arc::new(Origin::default());
        let pos = SourcePosition::default();
        let (first, second) = (env.fork(), env.fork());
        second.warn_at(BitFlags::empty(), &ori, pos, pos, "second").unwrap();
        first.warn_at(BitFlags::empty(), &ori, pos, pos, "first").unwrap();
        env.join(first);
        env.join(second);
        let recorded = env.recorded_warnings();
        let messages: Vec<_> =
            recorded.iter().map(|w| w.rsplit(": ").next().unwrap()).collect();
        assert_eq!(messages, ["first", "second"]);
    }

    #[test]
    fn declaration_place_distinguishes_loads_for_program_and_unspecified() {
        let pos = SourcePosition { line: 1, column: 5 };
        let text = ArcStr::from("{ type C = Abstract<i64>; C(1) }");
        let u1 = Origin::new(None, Source::Unspecified, text.clone()).loaded(1);
        let u2 = Origin::new(None, Source::Unspecified, text.clone()).loaded(2);
        assert_ne!(
            crate::typ::declaration_place(&u1, pos),
            crate::typ::declaration_place(&u2, pos)
        );
        let p1 = Origin::new(None, Source::Program, text.clone()).loaded(1);
        let p2 = Origin::new(None, Source::Program, text.clone()).loaded(2);
        assert_ne!(
            crate::typ::declaration_place(&p1, pos),
            crate::typ::declaration_place(&p2, pos)
        );
        let f1 = Origin::new(None, Source::File(PathBuf::from("/a.gx")), text.clone())
            .loaded(1);
        let f2 = Origin::new(None, Source::File(PathBuf::from("/a.gx")), text).loaded(2);
        assert_eq!(
            crate::typ::declaration_place(&f1, pos),
            crate::typ::declaration_place(&f2, pos)
        );
    }

    #[test]
    fn import_replace_shadows_earlier_declared_bind_and_typedef() {
        let mut env = Env::default();
        let m = ModPath::from(["m"]);
        env.lexical.modules.insert_cow(m.clone());
        let m_bind_id = at(&mut env, &m, "f");
        let root = ModPath::root();
        let root_bind_id = at(&mut env, &root, "f");
        assert_ne!(root_bind_id, m_bind_id);
        let entry = ImportEntry {
            scope: m.clone(),
            name: "f".into(),
            keyword_anchored: false,
            pos: SourcePosition::default(),
            ori: Arc::new(Origin::default()),
            name_at: SourcePosition::default(),
            used: Default::default(),
        };
        assert!(env.import(&root, "f", entry.clone(), false).is_err());
        env.import(&root, "f", entry, true).unwrap();
        let (_, found) = env.lookup_bind(&root, &ModPath::from(["f"])).unwrap().unwrap();
        assert_eq!(found.id, m_bind_id);
    }

    #[test]
    fn imported_view_resolves_synthetic_errchain_without_core_import() {
        let mut env = Env::default();
        let core = ModPath::from(["core"]);
        env.lexical.modules.insert_cow(core.clone());
        let param = TVar::empty_named(ArcStr::from("a"));
        let body = Type::Struct(GcSlice::from_iter([(
            ArcStr::from("error"),
            Type::TVar(param.clone()),
            crate::expr::WrittenAt::default(),
        )]));
        env.deftype(
            &core,
            "ErrChain",
            Arc::from_iter([(param, None)]),
            &TypeDefBody::Alias(body),
            true,
            None,
            SourcePosition::default(),
            SourcePosition::default(),
            Arc::new(Origin::default()),
        )
        .unwrap();
        let m = ModPath::from(["m"]);
        let view = env.imported_view(&m, None, []);
        let chain = Type::err_chain(Type::Primitive(netidx_value::Typ::I64.into()));
        let expanded = chain.lookup_ref(&view).unwrap();
        assert!(matches!(expanded, Type::Struct(_)), "expected struct, got {expanded}");
        let Type::Ref(tr) = &chain else { unreachable!() };
        assert!(view.is_core_errchain(&tr.resolve_peek(&view).unwrap()));
    }

    #[test]
    fn reaches_unguarded_follows_filled_cells_in_imported_view() {
        let mut env = Env::default();
        let root = ModPath::root();
        let ori = Arc::new(Origin::default());
        let pos = SourcePosition::default();
        let a = TVar::empty_named(ArcStr::from("a"));
        let _ = env
            .deftype(
                &root,
                "Hidden",
                Arc::from_iter([(a.clone(), None)]),
                &TypeDefBody::Alias(Type::TVar(a.clone())),
                true,
                None,
                pos,
                pos,
                ori.clone(),
            )
            .unwrap();
        let hidden_ref = Type::Ref(Gc::new(TypeRef::new(
            root.clone(),
            ModPath::from(["Hidden"]),
            GcSlice::from_iter([Type::TVar(a.clone())]),
            Some(pos),
            Some(ori.clone()),
        )));
        let _ = env
            .deftype(
                &root,
                "Alias",
                Arc::from_iter([(a.clone(), None)]),
                &TypeDefBody::Alias(hidden_ref),
                true,
                None,
                pos,
                pos,
                ori.clone(),
            )
            .unwrap();
        env.seed_typedef_refs();

        let m = ModPath::from(["m"]);
        env.lexical.modules.insert_cow(m.clone());
        let imp = ImportEntry {
            scope: root.clone(),
            name: "Alias".into(),
            keyword_anchored: false,
            pos,
            ori: ori.clone(),
            name_at: pos,
            used: Default::default(),
        };
        env.import(&m, "Alias", imp, false).unwrap();
        let mut view = env.imported_view(&m, env.names.get(&m), []);
        view.lexical.modules.insert_cow(m.clone());
        let bad_ref = Type::Ref(Gc::new(TypeRef::new(
            m.clone(),
            ModPath::from(["Alias"]),
            GcSlice::from_iter([Type::Ref(Gc::new(TypeRef::new(
                m.clone(),
                ModPath::from(["Bad"]),
                GcSlice::from_iter([]),
                Some(pos),
                Some(ori.clone()),
            )))]),
            Some(pos),
            Some(ori.clone()),
        )));
        let err = view
            .deftype(
                &m,
                "Bad",
                Arc::from_iter([]),
                &TypeDefBody::Alias(bad_ref),
                false,
                None,
                pos,
                pos,
                ori,
            )
            .unwrap_err();
        assert!(err.to_string().contains("refers back to itself"), "{err}");
    }

    #[test]
    fn chain_error_type_recognizes_filled_user_errchain_without_core() {
        let mut env = Env::default();
        let core = ModPath::from(["core"]);
        let ori = Arc::new(Origin::default());
        let pos = SourcePosition::default();
        env.lexical.modules.insert_cow(core.clone());
        let param = TVar::empty_named(ArcStr::from("a"));
        let body = Type::Struct(GcSlice::from_iter([(
            ArcStr::from("error"),
            Type::TVar(param.clone()),
            crate::expr::WrittenAt::default(),
        )]));
        let _ = env
            .deftype(
                &core,
                "ErrChain",
                Arc::from_iter([(param, None)]),
                &TypeDefBody::Alias(body),
                true,
                None,
                pos,
                pos,
                ori.clone(),
            )
            .unwrap();
        let i64_ty = Type::Primitive(netidx_value::Typ::I64.into());
        let user_tr = TypeRef::new(
            core.clone(),
            ModPath::from(["ErrChain"]),
            GcSlice::from_iter([i64_ty.clone()]),
            Some(pos),
            Some(ori),
        );
        assert!(user_tr.resolve_in(&env).is_some());
        let m = ModPath::from(["m"]);
        let view = env.imported_view(&m, None, []);
        let got = Type::Ref(Gc::new(user_tr)).chain_error_type(&view).unwrap();
        assert_eq!(got, Some(i64_ty));
    }

    #[test]
    fn typeref_resolution_distinguishes_traits_and_dead_defs() {
        use crate::typ::NameMeans;

        let mut env = Env::default();
        let root = ModPath::root();
        let a = ModPath::from(["a"]);
        let b = ModPath::from(["b"]);
        let ori = Arc::new(Origin::default());
        let pos = SourcePosition::default();
        env.lexical.modules.insert_cow(a.clone());
        env.lexical.modules.insert_cow(b.clone());

        let ta = env
            .deftrait(
                &a,
                &arcstr::literal!("T"),
                &[],
                false,
                iter::empty(),
                None,
                pos,
                ori.clone(),
            )
            .unwrap();
        let tb = env
            .deftrait(
                &b,
                &arcstr::literal!("T"),
                &[],
                false,
                iter::empty(),
                None,
                pos,
                ori.clone(),
            )
            .unwrap();
        assert_ne!(ta.id, tb.id);

        // Two distinct traits resolved at the same (scope, name) via import shadowing.
        let mk_imp = |scope: &ModPath| ImportEntry {
            scope: scope.clone(),
            name: "T".into(),
            keyword_anchored: false,
            pos,
            ori: ori.clone(),
            name_at: pos,
            used: Default::default(),
        };
        env.import(&root, "T", mk_imp(&a), true).unwrap();
        let r1 = TypeRef::synthetic(
            root.clone(),
            ModPath::from(["T"]),
            GcSlice::from_iter([]),
        );
        assert_eq!(r1.resolve_trait_in(&env), Some(ta.id));

        env.import(&root, "T", mk_imp(&b), true).unwrap();
        let r2 = TypeRef::synthetic(
            root.clone(),
            ModPath::from(["T"]),
            GcSlice::from_iter([]),
        );
        assert_eq!(r2.resolve_trait_in(&env), Some(tb.id));

        assert!(!r1.same_definition(&r2, &env));
        assert!(!r1.same_filled_definition(&r2));
        assert_eq!(r1.same_settled_definition(&r2), Some(false));

        // Same TraitId resolved from different scopes compares equal.
        let r1_direct =
            TypeRef::synthetic(a.clone(), ModPath::from(["T"]), GcSlice::from_iter([]));
        assert_eq!(r1_direct.resolve_trait_in(&env), Some(ta.id));
        assert!(r1.same_definition(&r1_direct, &env));
        assert!(r1.same_filled_definition(&r1_direct));
        assert_eq!(r1.same_settled_definition(&r1_direct), Some(true));

        // Filled Trait(id) reports NameMeans::Trait even after a typedef shadows the name.
        let i64_ty = Type::Primitive(netidx_value::Typ::I64.into());
        let _ = env
            .deftype(
                &root,
                "T",
                Arc::from_iter([]),
                &TypeDefBody::Alias(i64_ty.clone()),
                false,
                None,
                pos,
                pos,
                ori.clone(),
            )
            .unwrap();
        assert_eq!(r1.means(&env), Some(NameMeans::Trait));

        // Dead Resolution::Def must never compare equal to Trait or re-resolve as a trait.
        let dead_ref = TypeRef::synthetic(
            root.clone(),
            ModPath::from(["T"]),
            GcSlice::from_iter([]),
        );
        assert!(dead_ref.resolve_in(&env).is_some());
        env.undeftype(&root, "T");
        assert!(dead_ref.resolved().is_none());
        assert!(!dead_ref.is_open());
        env.import(&root, "T", mk_imp(&b), true).unwrap();
        assert_eq!(env.trait_of_ref(&dead_ref), None);
        assert_eq!(env.settled_trait_of_ref(&dead_ref).unwrap(), None);
        assert_eq!(dead_ref.means(&env), None);
        assert!(!dead_ref.same_definition(&r2, &env));
        assert!(!dead_ref.same_filled_definition(&r2));
        assert_eq!(dead_ref.same_settled_definition(&r2), Some(false));
    }

    #[test]
    fn impls_all_isolates_kept_trait_and_dedups_non_abstract_kept_impls() {
        let mut env = Env::default();
        let root = ModPath::root();
        let ori = Arc::new(Origin::default());
        let pos = SourcePosition::default();
        let lives = Lives::default();
        let i64_ty = Type::Primitive(netidx_value::Typ::I64.into());
        let str_ty = Type::Primitive(netidx_value::Typ::String.into());

        // Part 1: Deleted KeptTrait T1 must never see redeclared T2's impls.
        let t1 = env
            .deftrait(
                &root,
                &arcstr::literal!("T"),
                &[],
                false,
                iter::empty(),
                None,
                pos,
                ori.clone(),
            )
            .unwrap();
        let view_t1_lexical = env.lexical();
        let disp1: Vec<BindId> = t1.dispatchers().collect();
        env.keep_trait(&lives, &t1, &disp1, &disp1);
        env.undeftrait(&t1);

        let t2 = env
            .deftrait(
                &root,
                &arcstr::literal!("T"),
                &[],
                false,
                iter::empty(),
                None,
                pos,
                ori.clone(),
            )
            .unwrap();
        assert_eq!(t1.id, t2.id);
        let mk_impl = |env: &mut Env, scope_name: &str, target: Type| {
            let s = ModPath::from([scope_name]);
            let b = env.bind_variable(&s, "m", i64_ty.clone(), pos, ori.clone()).id;
            let mut methods = Map::new();
            methods.insert_cow("m".into(), b);
            (
                Arc::new(ImplDef {
                    trait_id: t2.id,
                    trait_anchor: t2.anchor,
                    target,
                    params: Arc::from_iter([]),
                    scope: s,
                    methods,
                    declared: false,
                    load: None,
                    pos,
                    ori: ori.clone(),
                }),
                b,
            )
        };
        let (im_i64_a, b_a) = mk_impl(&mut env, "#impl1", i64_ty.clone());
        let (im_str, _) = mk_impl(&mut env, "#impl2", str_ty.clone());
        env.register_impl(im_i64_a.clone()).unwrap();
        env.register_impl(im_str.clone()).unwrap();

        let mut view_t1 = env.clone();
        view_t1.lexical = view_t1_lexical;
        let t1_impls = view_t1.impls_all(t1.id).unwrap();
        assert!(
            t1_impls.is_empty(),
            "KeptTrait T1 leaked redeclared T2 impls: {t1_impls:?}"
        );

        // Part 2: On live trait T2, kept non-abstract impl suppresses overlapping registered impl.
        let view_old_lexical = env.lexical();
        env.keep_impl(&im_i64_a, &[b_a]);
        env.unregister_impl(&im_i64_a);
        let (im_i64_b, _) = mk_impl(&mut env, "#impl3", i64_ty.clone());
        env.register_impl(im_i64_b.clone()).unwrap();

        let mut view_old = env.clone();
        view_old.lexical = view_old_lexical;
        let merged = view_old.impls_all(t2.id).unwrap();
        assert_eq!(merged.len(), 2, "expected [im_i64_a, im_str], got {merged:?}");
        assert!(Arc::ptr_eq(&merged[0], &im_i64_a));
        assert!(Arc::ptr_eq(&merged[1], &im_str));
    }

    #[test]
    fn parallel_replace_imports_join_without_conflict_panic() {
        let mut env = Env::default();
        let scope = ModPath::from(["#do1"]);
        let ori = Arc::new(Origin::default());
        let p1 = SourcePosition { line: 1, column: 1 };
        let p2 = SourcePosition { line: 1, column: 20 };
        let mk = |from: &str, pos: SourcePosition| ImportEntry {
            scope: ModPath::from([from]),
            name: "len".into(),
            keyword_anchored: false,
            pos,
            ori: ori.clone(),
            name_at: pos,
            used: Default::default(),
        };
        let mut f1 = env.fork();
        let mut f2 = env.fork();
        f1.import(&scope, "len", mk("array", p1), true).unwrap();
        f1.import(&scope, "len", mk("list", p2), true).unwrap();
        f2.import(&scope, "len", mk("array", p1), true).unwrap();
        f2.import(&scope, "len", mk("list", p2), true).unwrap();
        env.join(f1);
        env.join(f2);
        let got = env.names.get(&scope).unwrap().imports.get("len").unwrap();
        assert_eq!(got.scope, ModPath::from(["list"]));
    }

    #[test]
    #[should_panic(expected = "would replace a write made since the fork")]
    fn parallel_conflicting_replace_imports_still_panic_on_join() {
        let mut env = Env::default();
        let scope = ModPath::from(["#do1"]);
        let ori = Arc::new(Origin::default());
        let p1 = SourcePosition { line: 1, column: 1 };
        let p2 = SourcePosition { line: 1, column: 20 };
        let mk = |from: &str, pos: SourcePosition| ImportEntry {
            scope: ModPath::from([from]),
            name: "len".into(),
            keyword_anchored: false,
            pos,
            ori: ori.clone(),
            name_at: pos,
            used: Default::default(),
        };
        let mut f1 = env.fork();
        let mut f2 = env.fork();
        f1.import(&scope, "len", mk("array", p1), true).unwrap();
        f2.import(&scope, "len", mk("list", p2), true).unwrap();
        env.join(f1);
        env.join(f2);
    }

    #[test]
    fn reaches_unguarded_parameterized_union_alias_dag_is_linear() {
        const N: usize = 25;
        let mut defs: Vec<(String, String)> = vec![
            ("A0<'a>".into(), "['a, i64]".into()),
            ("B0<'a>".into(), "['a, i64]".into()),
        ];
        for k in 1..=N {
            defs.push((
                format!("A{k}<'a>"),
                format!("[A{}<Array<'a>>, A{}<List<'a>>]", k - 1, k - 1),
            ));
            defs.push((
                format!("B{k}<'a>"),
                format!("[B{}<['a, i64]>, B{}<['a, string]>]", k - 1, k - 1),
            ));
        }
        let pairs: Vec<(&str, &str)> =
            defs.iter().map(|(n, b)| (n.as_str(), b.as_str())).collect();
        let start = std::time::Instant::now();
        let (env, _) = Env::typed_at_root(&pairs, "i64").expect("all regular");
        let elapsed = start.elapsed();
        assert!(
            elapsed < std::time::Duration::from_millis(500),
            "N={N} parameterized union alias DAG took {elapsed:?}"
        );

        let a_n = env
            .lexical
            .typedefs
            .get(&ModPath::root())
            .unwrap()
            .get(format_compact!("A{N}").as_str())
            .unwrap();
        let t0 = std::time::Instant::now();
        let verdict = a_n.def.typ().reaches_unguarded(&env, a_n.def.def_key());
        let dt = t0.elapsed();
        assert_eq!(verdict, Unguarded::Guarded);
        assert!(
            dt < std::time::Duration::from_millis(5),
            "single reaches_unguarded(A{N}) took {dt:?}"
        );

        // An unguarded self-reference through B25<'a> is still rejected in sub-millisecond time.
        let mut bad_defs = pairs.clone();
        let bad_body = format!("B{N}<Bad>");
        bad_defs.push(("Bad", &bad_body));
        let t1 = std::time::Instant::now();
        let err = Env::typed_at_root(&bad_defs, "i64").unwrap_err();
        let dt_bad = t1.elapsed();
        assert!(err.to_string().contains("refers back to itself"), "{err}");
        assert!(
            dt_bad < std::time::Duration::from_millis(500),
            "non-contractive check through B{N} took {dt_bad:?}"
        );
    }

    #[test]
    fn rewrite_trait_args_disambiguates_colliding_synthesized_names() {
        let mut env = Env::default();
        let root = ModPath::root();
        let ori = Arc::new(Origin::default());
        let pos = SourcePosition::default();
        let ta = env
            .deftrait(
                &root,
                &arcstr::literal!("A"),
                &[],
                false,
                iter::empty(),
                None,
                pos,
                ori.clone(),
            )
            .unwrap();
        let tb = env
            .deftrait(
                &root,
                &arcstr::literal!("B"),
                &[],
                false,
                iter::empty(),
                None,
                pos,
                ori,
            )
            .unwrap();
        let a_ref = Type::Ref(Gc::new(TypeRef::synthetic(
            root.clone(),
            ModPath::from(["A"]),
            GcSlice::from_iter([]),
        )));
        let b_ref = Type::Ref(Gc::new(TypeRef::synthetic(
            root.clone(),
            ModPath::from(["B"]),
            GcSlice::from_iter([]),
        )));
        let i64_ty = Type::Primitive(netidx_value::Typ::I64.into());
        // `fn(arg1: A, B) -> i64` and `fn(A, arg0: B) -> i64` both collide on `#arg1` / `#arg0`.
        for args in [
            vec![
                crate::typ::FnArgType {
                    kind: crate::typ::FnArgKind::Positional {
                        name: Some(arcstr::literal!("arg1")),
                    },
                    typ: a_ref.clone(),
                },
                crate::typ::FnArgType {
                    kind: crate::typ::FnArgKind::Positional { name: None },
                    typ: b_ref.clone(),
                },
            ],
            vec![
                crate::typ::FnArgType {
                    kind: crate::typ::FnArgKind::Positional { name: None },
                    typ: a_ref.clone(),
                },
                crate::typ::FnArgType {
                    kind: crate::typ::FnArgKind::Positional {
                        name: Some(arcstr::literal!("arg0")),
                    },
                    typ: b_ref.clone(),
                },
            ],
        ] {
            let ft = Type::Fn(Gc::new(FnType {
                args: GcSlice::from_iter(args),
                vargs: None,
                rtype: i64_ty.clone(),
                throws: Type::Bottom,
                explicit_throws: false,
                quantifiers: Arc::from_iter([]),
                lambda_ids: Default::default(),
            }));
            let rewritten_ty = ft.rewrite_declared_args(&env).unwrap();
            let Type::Fn(ref rewritten) = rewritten_ty else {
                panic!("expected fn type");
            };
            assert_eq!(rewritten.quantifiers.len(), 2, "{:?}", rewritten.quantifiers);
            assert_ne!(rewritten.quantifiers[0], rewritten.quantifiers[1]);
            let Type::TVar(tv0) = &rewritten.args[0].typ else {
                panic!("expected tvar 0")
            };
            let Type::TVar(tv1) = &rewritten.args[1].typ else {
                panic!("expected tvar 1")
            };
            assert_ne!(tv0.name, tv1.name);
            assert!(!tv0.same_cell(tv1));
            let c0 = tv0.cell_above();
            let c1 = tv1.cell_above();
            assert_eq!(c0.len(), 1);
            assert_eq!(c1.len(), 1);
            let Type::Ref(tr0) = &c0[0] else { panic!("expected trait ref 0") };
            let Type::Ref(tr1) = &c1[0] else { panic!("expected trait ref 1") };
            assert_eq!(env.trait_of_ref(tr0), Some(ta.id));
            assert_eq!(env.trait_of_ref(tr1), Some(tb.id));
        }
    }

    #[test]
    fn root_imports_snapshot_per_input_isolates_earlier_views() {
        use netidx_value::Typ;
        let mut env = Env::default();
        let root = ModPath::root();
        let a = ModPath::from(["a"]);
        let b = ModPath::from(["b"]);
        let g = ModPath::from(["g"]);
        let pos = SourcePosition::default();
        let ori = Arc::new(Origin::default());
        let bind_a = env
            .bind_variable(&a, "x", Type::Primitive(Typ::I64.into()), pos, ori.clone())
            .id;
        let bind_b = env
            .bind_variable(&b, "x", Type::Primitive(Typ::String.into()), pos, ori.clone())
            .id;
        let _bind_g = env
            .bind_variable(&g, "y", Type::Primitive(Typ::Bool.into()), pos, ori.clone())
            .id;
        let mk_imp = |scope: &ModPath| ImportEntry {
            scope: scope.clone(),
            name: "x".into(),
            keyword_anchored: false,
            pos,
            ori: ori.clone(),
            name_at: pos,
            used: Arc::new(AtomicBool::new(false)),
        };

        let o1 = env.enter_input();
        env.import(&root, "x", mk_imp(&a), true).unwrap();
        let view1 = env.lexical.clone();
        env.leave_input(o1);

        let o2 = env.enter_input();
        env.import(&root, "x", mk_imp(&b), true).unwrap();
        env.import_glob(&root, Glob::Module(g.clone()));
        assert_eq!(
            env.lookup_bind(&root, &ModPath::from(["x"])).unwrap().unwrap().1.id,
            bind_b
        );
        assert!(env.lookup_bind(&root, &ModPath::from(["y"])).unwrap().is_some());

        let mut old = env.clone();
        old.lexical = view1;
        assert_eq!(
            old.lookup_bind(&root, &ModPath::from(["x"])).unwrap().unwrap().1.id,
            bind_a
        );
        assert!(old.lookup_bind(&root, &ModPath::from(["y"])).unwrap().is_none());
        env.leave_input(o2);
    }

    #[test]
    fn unrecord_trait_clears_impls_for_redeclared_trait() {
        use netidx_value::Typ;
        let mut env = Env::default();
        let scope = ModPath::from(["m"]);
        let pos = SourcePosition::default();
        let ori = Arc::new(Origin::default());
        let t1 = env
            .deftrait(
                &scope,
                &arcstr::literal!("T"),
                &[],
                false,
                iter::empty(),
                None,
                pos,
                ori.clone(),
            )
            .unwrap();
        let im = Arc::new(ImplDef {
            trait_id: t1.id,
            trait_anchor: t1.anchor,
            scope: ModPath::root(),
            params: Arc::from_iter([]),
            target: Type::Primitive(Typ::I64.into()),
            methods: Map::default(),
            pos,
            ori: ori.clone(),
            declared: false,
            load: None,
        });
        env.register_impl(im).unwrap();
        assert!(
            env.find_impl(t1.id, &Type::Primitive(Typ::I64.into())).unwrap().is_some()
        );

        env.unrecord_trait(&t1);
        env.lexical.traits.get_mut_cow(&scope).map(|m| m.remove_cow("T"));
        env.lexical.modules.remove_cow(&t1.path);
        assert!(env.impls.get(&t1.id).is_none());

        let t2 = env
            .deftrait(
                &scope,
                &arcstr::literal!("T"),
                &[],
                false,
                iter::empty(),
                None,
                pos,
                ori.clone(),
            )
            .unwrap();
        assert_eq!(t1.id, t2.id);
        assert_ne!(t1.anchor, t2.anchor);
        assert!(
            env.find_impl(t2.id, &Type::Primitive(Typ::I64.into())).unwrap().is_none()
        );
    }

    #[test]
    fn kept_impls_isolated_by_trait_anchor_across_redeclaration() {
        use netidx_value::Typ;
        let mut env = Env::default();
        let scope = ModPath::from(["m"]);
        let pos = SourcePosition::default();
        let ori = Arc::new(Origin::default());
        let t1 = env
            .deftrait(
                &scope,
                &arcstr::literal!("T"),
                &[],
                false,
                iter::empty(),
                None,
                pos,
                ori.clone(),
            )
            .unwrap();
        let m1_bind = env
            .bind_variable(&ModPath::from(["i1"]), "m", Type::Bottom, pos, ori.clone())
            .id;
        let im1 = Arc::new(ImplDef {
            trait_id: t1.id,
            trait_anchor: t1.anchor,
            scope: ModPath::from(["i1"]),
            params: Arc::from_iter([]),
            target: Type::Primitive(Typ::I64.into()),
            methods: Map::from_iter([(CompactString::from("m"), m1_bind)]),
            pos,
            ori: ori.clone(),
            declared: false,
            load: None,
        });
        env.register_impl(im1.clone()).unwrap();
        env.keep_impl(&im1, &[m1_bind]);
        env.unrecord_trait(&t1);
        env.lexical.traits.get_mut_cow(&scope).map(|m| m.remove_cow("T"));
        env.lexical.modules.remove_cow(&t1.path);

        let t2 = env
            .deftrait(
                &scope,
                &arcstr::literal!("T"),
                &[],
                false,
                iter::empty(),
                None,
                pos,
                ori.clone(),
            )
            .unwrap();
        let m2_bind = env
            .bind_variable(&ModPath::from(["i2"]), "m", Type::Bottom, pos, ori.clone())
            .id;
        let im2 = Arc::new(ImplDef {
            trait_id: t2.id,
            trait_anchor: t2.anchor,
            scope: ModPath::from(["i2"]),
            params: Arc::from_iter([]),
            target: Type::Primitive(Typ::I64.into()),
            methods: Map::from_iter([(CompactString::from("m"), m2_bind)]),
            pos,
            ori: ori.clone(),
            declared: false,
            load: None,
        });
        env.register_impl(im2.clone()).unwrap();

        env.lexical.kept = Some(Arc::new(Set::from_iter([m1_bind])));
        let found =
            env.find_impl(t2.id, &Type::Primitive(Typ::I64.into())).unwrap().unwrap();
        assert_eq!(found.trait_anchor, t2.anchor);
        assert_eq!(found.methods.get("m"), Some(&m2_bind));
    }

    #[test]
    fn bound_dispatchers_and_trait_of_binding_handle_spliced_anchors() {
        use netidx_value::Typ;
        let mut env = Env::default();
        let scope = ModPath::from(["m"]);
        let pos = SourcePosition::default();
        let ori = Arc::new(Origin::default());
        let iface = env
            .deftrait(
                &scope,
                &arcstr::literal!("Mk"),
                &[],
                false,
                iter::empty(),
                None,
                pos,
                ori.clone(),
            )
            .unwrap();
        assert_eq!(env.trait_of_binding(iface.anchor, TraitDef::ANCHOR), Some(iface.id));

        // Simulate splicing the trait into the module body: a fresh anchor binding.
        env.lexical.traits.get_mut_cow(&scope).map(|m| m.remove_cow("Mk"));
        env.lexical.modules.remove_cow(&iface.path);
        let spliced = env
            .deftrait(
                &scope,
                &arcstr::literal!("Mk"),
                &[],
                false,
                iter::empty(),
                None,
                pos,
                ori.clone(),
            )
            .unwrap();
        assert_ne!(iface.anchor, spliced.anchor);
        assert_eq!(
            env.trait_of_binding(spliced.anchor, TraitDef::ANCHOR),
            Some(iface.id)
        );

        let tv = TVar::empty_named(arcstr::literal!("a"));
        let tr = Type::Ref(Gc::new(TypeRef::synthetic(
            scope.clone(),
            ModPath::from(["Mk"]),
            GcSlice::from_iter([]),
        )));
        tr.seed_refs(&env);
        tv.add_cell_constraint(tr);
        let ft = FnType {
            args: GcSlice::from_iter([crate::typ::FnArgType {
                kind: crate::typ::FnArgKind::Positional {
                    name: Some(arcstr::literal!("v")),
                },
                typ: Type::TVar(tv),
            }]),
            rtype: Type::Primitive(Typ::I64.into()),
            ..FnType::default()
        };
        let mut emitted = Vec::new();
        env.bound_dispatchers(&ft, &mut |id| emitted.push(id));
        assert!(
            emitted.contains(&spliced.anchor),
            "expected spliced anchor in {emitted:?}"
        );
    }

    #[test]
    fn heads_overlap_unifies_shared_vars_outside_bounds_solver() {
        use netidx_value::Typ;
        let mut env = Env::default();
        let root = ModPath::root();
        let pos = SourcePosition::default();
        let ori = Arc::new(Origin::default());
        let p_a = TVar::empty_named(arcstr::literal!("a"));
        let p_b = TVar::empty_named(arcstr::literal!("b"));
        let rep = Type::Tuple(GcSlice::from_iter([
            Type::TVar(p_a.clone()),
            Type::TVar(p_b.clone()),
        ]));
        let _ = env
            .deftype(
                &root,
                "Pair",
                Arc::from_iter([(p_a, None), (p_b, None)]),
                &TypeDefBody::Abstract(Some(rep)),
                true,
                None,
                pos,
                pos,
                ori,
            )
            .unwrap();
        let shared_a = TVar::empty_named(arcstr::literal!("x"));
        let pair_same = Type::Ref(Gc::new(TypeRef::synthetic(
            root.clone(),
            ModPath::from(["Pair"]),
            GcSlice::from_iter([Type::TVar(shared_a.clone()), Type::TVar(shared_a)]),
        )));
        let pair_diff = Type::Ref(Gc::new(TypeRef::synthetic(
            root.clone(),
            ModPath::from(["Pair"]),
            GcSlice::from_iter([
                Type::Primitive(Typ::I64.into()),
                Type::Primitive(Typ::String.into()),
            ]),
        )));
        pair_same.seed_refs(&env);
        pair_diff.seed_refs(&env);
        assert!(!env.heads_overlap(&pair_same, &pair_diff).unwrap());
        let pair_eq = Type::Ref(Gc::new(TypeRef::synthetic(
            root,
            ModPath::from(["Pair"]),
            GcSlice::from_iter([
                Type::Primitive(Typ::I64.into()),
                Type::Primitive(Typ::I64.into()),
            ]),
        )));
        pair_eq.seed_refs(&env);
        assert!(env.heads_overlap(&pair_same, &pair_eq).unwrap());
    }

    #[test]
    fn ephemeral_abstract_prunes_dead_defs_and_dedups_inputs() {
        use netidx_value::Typ;
        let input = InputHold::default();
        let pos = SourcePosition::default();
        let ori = Arc::new(Origin::default());
        let mk_def = || {
            std::sync::Arc::new(ResolvedRef::new(
                ModPath::from(["#b0"]),
                pos,
                ori.clone(),
                Arc::from_iter([]),
                Type::Primitive(Typ::I64.into()),
            ))
        };
        let d0 = mk_def();
        let eph = EphemeralAbstract::new(
            AbstractId::from_inner(0x5a71_0000_0000_0099),
            "W",
            std::sync::Arc::downgrade(&d0),
            input.downgrade(),
        );
        drop(d0);
        for _ in 0..500 {
            let d = mk_def();
            eph.add_owner(std::sync::Arc::downgrade(&d), input.downgrade());
        }
        let live = mk_def();
        eph.add_owner(std::sync::Arc::downgrade(&live), input.downgrade());
        let owners = eph.owners.read();
        assert_eq!(owners.defs.len(), 1);
        assert_eq!(owners.inputs.len(), 1);
        drop(owners);
        assert!(eph.alive());
        drop(live);
        drop(input);
        assert!(!eph.alive());
    }

    #[test]
    fn load_token_retire_reclaims_nested_module_load_places() {
        let mut env = Env::default();
        let pos = SourcePosition::default();
        let ori = Arc::new(Origin::default());
        let outer = LoadToken::new(
            None,
            ModPath::from(["m"]),
            arcstr::literal!("/m#1"),
            iter::empty(),
            BindId::new(),
        );
        env.lexical.load = env.lexical.load.with_own(outer.clone());
        let nested_top = ModPath::from(["m", "a"]);
        let nested_body = ModPath::from(["m", "#do0", "b"]);
        env.declare_module_site(&nested_body, &ori, pos);
        let k1 = env.load_key(&nested_top, &ori, pos);
        let k2 = env.load_key(&nested_body, &ori, pos);
        assert!(k1.contains("@/m#1"));
        assert!(k2.contains("@/m#1"));
        assert_eq!(env.block_types.0.read().module_loads.len(), 2);

        let (_, places) = outer.retire();
        assert_eq!(places.len(), 2);
        env.block_types.remove_module_loads(&places);
        assert!(env.block_types.0.read().module_loads.is_empty());
        assert!(env.block_types.0.read().module_load_owners.is_empty());
    }

    #[test]
    fn abstract_rep_widest_respects_variance_and_predicate_bounds() {
        let mut env = Env::default();
        let root = ModPath::root();
        let pos = SourcePosition::default();
        let ori = Arc::new(Origin::default());
        let _sh = env
            .deftrait(
                &root,
                &arcstr::literal!("Sh"),
                &[],
                false,
                iter::empty(),
                None,
                pos,
                ori.clone(),
            )
            .unwrap();

        let a = TVar::empty_named(arcstr::literal!("a"));
        let b = TVar::empty_named(arcstr::literal!("b"));
        let rep_mut = AbstractRep {
            scope: root.clone(),
            name: arcstr::literal!("W"),
            params: Arc::from_iter([
                (a.clone(), None),
                (
                    b.clone(),
                    Some(Type::ByRef(
                        crate::typ::Mutability::Mut,
                        Gc::new(Type::TVar(a)),
                    )),
                ),
            ]),
            rep: Type::TVar(b),
            public: true,
            named: Arc::new(OnceLock::new()),
            ephemeral: None,
        };
        let w = rep_mut.widest(&env);
        assert_eq!(w[0], Type::Any);
        assert_eq!(w[1], Type::ByRef(crate::typ::Mutability::Shared, Gc::new(Type::Any)));
        assert!(!rep_mut.widest_holds_each(&env));

        let c = TVar::empty_named(arcstr::literal!("c"));
        let sh_ref = Type::Ref(Gc::new(TypeRef::synthetic(
            root.clone(),
            ModPath::from(["Sh"]),
            GcSlice::from_iter([]),
        )));
        sh_ref.seed_refs(&env);
        let rep_trait = AbstractRep {
            scope: root,
            name: arcstr::literal!("S"),
            params: Arc::from_iter([(c.clone(), Some(sh_ref))]),
            rep: Type::TVar(c),
            public: true,
            named: Arc::new(OnceLock::new()),
            ephemeral: None,
        };
        assert_eq!(rep_trait.widest(&env)[0], Type::Any);
        assert!(!rep_trait.widest_holds_each(&env));
    }

    #[test]
    fn deftrait_rejects_supertrait_cycle_and_trait_extends_handles_diamond() {
        let mut env = Env::default();
        let d = ModPath::from(["d"]);
        let root = ModPath::root();
        let pos = SourcePosition::default();
        let ori = Arc::new(Origin::default());
        let a = env
            .deftrait(
                &d,
                &arcstr::literal!("A"),
                &[],
                false,
                iter::empty(),
                None,
                pos,
                ori.clone(),
            )
            .unwrap();
        let b = env
            .deftrait(
                &root,
                &arcstr::literal!("B"),
                &[a.id],
                false,
                iter::empty(),
                None,
                pos,
                ori.clone(),
            )
            .unwrap();
        env.unrecord_trait(&a);
        env.lexical.traits.get_mut_cow(&d).map(|m| m.remove_cow("A"));
        env.lexical.modules.remove_cow(&a.path);

        let err = env
            .deftrait(
                &d,
                &arcstr::literal!("A"),
                &[b.id],
                false,
                iter::empty(),
                None,
                pos,
                ori.clone(),
            )
            .unwrap_err();
        assert!(format!("{err:#}").contains("supertrait cycle"), "{err:#}");

        // Deep diamond DAG resolves linearly without exponential blowup.
        let mut prev = vec![
            env.deftrait(
                &root,
                &arcstr::literal!("L0"),
                &[],
                false,
                iter::empty(),
                None,
                pos,
                ori.clone(),
            )
            .unwrap()
            .id,
        ];
        for i in 1..=32 {
            let n1: ArcStr = format!("L{i}_a").into();
            let n2: ArcStr = format!("L{i}_b").into();
            let t1 = env
                .deftrait(&root, &n1, &prev, false, iter::empty(), None, pos, ori.clone())
                .unwrap()
                .id;
            let t2 = env
                .deftrait(&root, &n2, &prev, false, iter::empty(), None, pos, ori.clone())
                .unwrap()
                .id;
            prev = vec![t1, t2];
        }
        let missing = TraitId::of(&root, "Missing");
        assert!(!env.trait_extends(prev[0], missing));
        assert!(env.trait_extends(prev[0], TraitId::of(&root, "L0")));
    }

    #[test]
    fn rep_unchanged_rejects_changed_parameter_bounds() {
        use netidx_value::Typ;
        let mut env = Env::default();
        let root = ModPath::root();
        let pos = SourcePosition::default();
        let ori = Arc::new(Origin::default());
        let a = TVar::empty_named(arcstr::literal!("a"));
        let _ = env
            .deftype(
                &root,
                "Box",
                Arc::from_iter([(a.clone(), None)]),
                &TypeDefBody::Abstract(Some(Type::TVar(a))),
                true,
                None,
                pos,
                pos,
                ori.clone(),
            )
            .unwrap();
        env.lexical.typedefs.get_mut_cow(&root).map(|m| m.remove_cow("Box"));
        let b = TVar::empty_named(arcstr::literal!("b"));
        let res = env.deftype(
            &root,
            "Box",
            Arc::from_iter([(b.clone(), Some(Type::Primitive(Typ::I64.into())))]),
            &TypeDefBody::Abstract(Some(Type::TVar(b))),
            true,
            None,
            pos,
            pos,
            ori,
        );
        assert!(res.is_err(), "changing abstract parameter bound must be refused");
    }

    #[test]
    fn self_beyond_receiver_checks_throws() {
        use netidx_value::Typ;
        let mut env = Env::default();
        let root = ModPath::root();
        let pos = SourcePosition::default();
        let ori = Arc::new(Origin::default());
        let self_tv = TVar::empty_named(arcstr::literal!("self"));
        let throws_fn = Type::Error(Gc::new(Type::Fn(Gc::new(FnType {
            args: GcSlice::from_iter([crate::typ::FnArgType {
                kind: crate::typ::FnArgKind::Positional { name: None },
                typ: Type::TVar(self_tv.clone()),
            }]),
            rtype: Type::Primitive(Typ::I64.into()),
            ..FnType::default()
        }))));
        let sig = TraitMethodSig {
            name: arcstr::literal!("m"),
            pos,
            typ: Gc::new(FnType {
                args: GcSlice::from_iter([crate::typ::FnArgType {
                    kind: crate::typ::FnArgKind::Positional {
                        name: Some(arcstr::literal!("self")),
                    },
                    typ: Type::TVar(self_tv),
                }]),
                rtype: Type::Primitive(Typ::I64.into()),
                throws: throws_fn,
                explicit_throws: true,
                ..FnType::default()
            }),
            self_index: Some(0),
            requires: Arc::from_iter([]),
        };
        let def = env
            .deftrait(
                &root,
                &arcstr::literal!("T"),
                &[],
                false,
                [sig].into_iter(),
                None,
                pos,
                ori,
            )
            .unwrap();
        assert!(def.self_beyond_receiver(&env).is_some());
    }

    #[test]
    fn resolved_and_head_abstract_follow_alias_chains_with_cycle_guard() {
        let mut env = Env::default();
        let root = ModPath::root();
        let pos = SourcePosition::default();
        let ori = Arc::new(Origin::default());
        let a = TVar::empty_named(arcstr::literal!("a"));
        let _ = env
            .deftype(
                &root,
                "Box",
                Arc::from_iter([(a.clone(), None)]),
                &TypeDefBody::Abstract(Some(Type::TVar(a))),
                true,
                None,
                pos,
                pos,
                ori.clone(),
            )
            .unwrap();
        let box_id =
            match env.lexical.typedefs.get(&root).unwrap().get("Box").unwrap().typ() {
                Type::Abstract { id, .. } => *id,
                _ => unreachable!(),
            };
        let id_p = TVar::empty_named(arcstr::literal!("x"));
        let _ = env
            .deftype(
                &root,
                "Id",
                Arc::from_iter([(id_p.clone(), None)]),
                &TypeDefBody::Alias(Type::TVar(id_p)),
                true,
                None,
                pos,
                pos,
                ori.clone(),
            )
            .unwrap();
        let al_p = TVar::empty_named(arcstr::literal!("y"));
        let box_ref = Type::Ref(Gc::new(TypeRef::synthetic(
            root.clone(),
            ModPath::from(["Box"]),
            GcSlice::from_iter([Type::TVar(al_p.clone())]),
        )));
        let id_inner = Type::Ref(Gc::new(TypeRef::synthetic(
            root.clone(),
            ModPath::from(["Id"]),
            GcSlice::from_iter([box_ref]),
        )));
        let id_outer = Type::Ref(Gc::new(TypeRef::synthetic(
            root.clone(),
            ModPath::from(["Id"]),
            GcSlice::from_iter([id_inner]),
        )));
        let _ = env
            .deftype(
                &root,
                "Alias",
                Arc::from_iter([(al_p, None)]),
                &TypeDefBody::Alias(id_outer),
                true,
                None,
                pos,
                pos,
                ori,
            )
            .unwrap();
        let head = Type::Ref(Gc::new(TypeRef::synthetic(
            root,
            ModPath::from(["Alias"]),
            GcSlice::from_iter([Type::TVar(TVar::empty_named(arcstr::literal!("q")))]),
        )));
        assert_eq!(env.head_abstract(&head), Some(box_id));
        head.seed_refs(&env);
        assert_eq!(head.resolved_abstract(), Some(box_id));
    }
}
