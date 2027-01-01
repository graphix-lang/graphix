use super::{
    BlockHit, Env, Map, Set, TypeDef, abstracts::collect_candidate_abstracts,
    chain_levels, crosses_body, is_block_scope, retain, retain_set, same_origin,
    scope_is_under,
};
use crate::{
    BindId, SourcePosition,
    expr::{At, ModPath, Origin},
    mod_root,
    tracked::TrackedMap,
    typ::{AbstractId, TraitId},
};
use ahash::{AHashMap, AHashSet};
use anyhow::{Result, anyhow};
use arcstr::ArcStr;
use bytes::{Buf, BufMut};
use compact_str::{CompactString, format_compact};
use netidx_core::{
    pack::{Pack, PackError},
    path::Path,
};
use netidx_derive::Pack;
use nohash::IntSet;
use parking_lot::RwLock;
use poolshark::local::LPooled;
use smallvec::SmallVec;
use std::{
    fmt, iter, mem, ptr,
    sync::{
        Weak,
        atomic::{AtomicBool, Ordering},
    },
};
use triomphe::Arc;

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

/// A `use` statement as its source holds it: one place of one text.
#[derive(Debug, Clone, PartialEq)]
pub struct UseSite {
    pub pos: SourcePosition,
    pub ori: Arc<Origin>,
}

/// A scope's explicit namespace: what its `use` declarations
/// imported. Lives in [`Env::names`], keyed by the scope path.
#[derive(Debug, Clone, Default)]
pub struct ScopeNames {
    pub imports: Map<CompactString, ImportEntry>,
    /// Glob (`use m::*`) sources, in declaration order.
    pub globs: Arc<Vec<Glob>>,
    /// The `use` statements whose names `imports` and `globs` hold: each
    /// installs once.
    pub installed: Arc<Vec<UseSite>>,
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
pub struct InputHold(pub(super) std::sync::Arc<InputTables>);

impl InputHold {
    pub(crate) fn with_replace_imports(replace_imports: bool) -> Self {
        Self(std::sync::Arc::new(InputTables {
            replace_imports,
            ..InputTables::default()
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
            replace_imports: self.0.replace_imports,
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
    /// Whether this input compiles with `CFlag::ReplaceImports` (e.g. REPL).
    replace_imports: bool,
}

impl ScopeNames {
    /// Whether a view made in `input` holds the table's input. A view
    /// made in none (an image's, a tool's copy of the env after a
    /// compile) reads what it finds.
    pub(super) fn held_by(&self, input: Option<&InputHold>) -> bool {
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
            && self.globs == other.globs
            && self.installed == other.installed
            && self.site == other.site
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
pub(super) fn written_level(level: &str) -> CompactString {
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
    pub(super) fn find<T>(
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
            + self.installed.encoded_len()
            + self.site.encoded_len()
    }

    fn encode(&self, buf: &mut impl BufMut) -> Result<(), PackError> {
        crate::shared_map::map_encode(&self.imports, buf, &mut |k, v, buf| {
            k.encode(buf)?;
            v.encode(buf)
        })?;
        self.globs.encode(buf)?;
        self.installed.encode(buf)?;
        self.site.encode(buf)
    }

    fn decode(buf: &mut impl Buf) -> Result<Self, PackError> {
        let imports = crate::shared_map::map_decode(buf, &mut |buf| {
            Ok((CompactString::decode(buf)?, ImportEntry::decode(buf)?))
        })?;
        Ok(Self {
            imports,
            globs: Pack::decode(buf)?,
            installed: Pack::decode(buf)?,
            site: Pack::decode(buf)?,
            input: None,
        })
    }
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

/// A module a list declares.
#[derive(Debug, Clone)]
pub struct ListModule {
    /// The index of the statement that declares it.
    pub stmt: usize,
    pub name: CompactString,
    /// The modules and traits a glob of it brings, where its text is known.
    pub provides: Option<SmallVec<[CompactString; 4]>>,
}

impl ListModule {
    /// Whether a glob of it may bring a module or a trait `n`.
    pub(super) fn may_provide(&self, n: &str) -> bool {
        self.provides.as_ref().is_none_or(|p| p.iter().any(|k| k == n))
    }
}

/// What the statements a list has still to compile may change of the
/// names read through its level: the modules the list declares, whose
/// names a `use` of the list imports, and any `use` statements waiting on
/// those modules or traits of the list.
#[derive(Debug, Default, Clone)]
pub struct Unsettled {
    pub modules: SmallVec<[ListModule; 4]>,
    pub traits: SmallVec<[(usize, CompactString); 4]>,
    pub claimed_modules: SmallVec<[CompactString; 8]>,
    pub waiting_uses: SmallVec<[WaitingUse; 8]>,
    pub waiting_globs: SmallVec<[WaitingGlob; 4]>,
}

impl Unsettled {
    pub fn is_empty(&self) -> bool {
        self.modules.is_empty()
            && self.traits.is_empty()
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

impl Redeclared {
    fn defined(name: &str) -> Self {
        Self(format_compact!(
            "`{name}` is already defined in this scope; use `as` to rename"
        ))
    }
}

/// The refusal of a name read through a level whose list may still
/// change it ([`Env::unsettled`]).
#[derive(Debug)]
pub struct ChangesLater {
    pub(super) told: CompactString,
    /// The module still to compile whose names are not known yet, where
    /// that is why.
    pub module: Option<ModPath>,
}

impl fmt::Display for ChangesLater {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.write_str(&self.told)
    }
}

impl std::error::Error for ChangesLater {}

impl From<CompactString> for ChangesLater {
    fn from(told: CompactString) -> Self {
        Self { told, module: None }
    }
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
    /// Every entry in `typedefs` has `seeded == true`; replaced with a fresh
    /// `false` cell whenever an unseeded typedef is inserted into `typedefs`,
    /// and detached when entries are removed from a non-seeded map so seeding
    /// a subset cannot mark a cloned superset clean.
    #[doc(hidden)]
    pub typedefs_seeded: Arc<AtomicBool>,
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

    pub(crate) fn mark_typedefs_unseeded(&mut self) {
        self.typedefs_seeded = Arc::new(AtomicBool::new(false));
    }

    pub(crate) fn detach_typedefs_seeded(&mut self) {
        if !self.typedefs_seeded.load(Ordering::Relaxed) {
            self.typedefs_seeded = Arc::new(AtomicBool::new(false));
        }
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

    /// The tables at `scope` or any descendant that a view of this load
    /// reads in place of the registry's.
    fn names_under(&self, scope: &ModPath) -> Option<Map<ModPath, ScopeNames>> {
        let own = self.chain().find(|b| scope_is_under(scope, &b.scope))?;
        let st = own.state.read();
        let under = |s: &ModPath, _: &ScopeNames| scope_is_under(s, scope);
        Some(retain(st.names.as_ref()?, under))
    }

    /// The id `id` of the abstract type `name` declared at `scope` takes
    /// in this view: the key of the innermost load around `scope` whose
    /// interface does not declare it (with `true`), else `(id, false)`.
    pub(super) fn own_id(
        &self,
        scope: &ModPath,
        name: &str,
        id: AbstractId,
    ) -> (AbstractId, bool) {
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

impl Env {
    /// Keep `path`'s enclosing modules, and `path` itself when `inclusive`,
    /// as modules a qualified path can descend through, without their
    /// contents.
    pub(super) fn keep_module_path(&mut self, path: &str, inclusive: bool) {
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
                    if scope_is_under(l, scope) {
                        return;
                    }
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
                    Glob::Module(m) if !scope_is_under(m, scope) => {
                        globbed.extend([m.clone()])
                    }
                    Glob::Chain(m) => globbed.extend(
                        chain_levels(m).filter(|l| !scope_is_under(l, scope)).map(level),
                    ),
                    _ => (),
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
        t.lexical.detach_typedefs_seeded();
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
            let root = mod_root(m);
            let mut cur = match self.lexical.modules.contains(root) {
                true => Some(root),
                false => Path::dirname(root),
            };
            while let Some(p) = cur
                && p != "/"
            {
                if self.lexical.modules.contains(p) {
                    t.lexical.modules.insert_cow(ModPath(Path::from(ArcStr::from(p))));
                }
                cur = Path::dirname(p);
            }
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
            // CR claude for claude: [bug/medium] Under `replace` the scope's value,
            // type and trait named `key` are dropped whatever the import's target is;
            // only the module below is judged by kind. An import covers only the kinds
            // its target has, so in the REPL `let net = 5`, then `use sys::net` (a
            // module and nothing else), leaves `net` "not defined", where the same
            // lines as a script print 5. Drop each of the three only when the target
            // has that kind, as the module case does with `import_target_is_module`.
            // probe: design/review-2026-12-26/repro/t-env-a-repl-use-drops-value.sh
            // (t-env-a-04)
            if let Some(binds) = self.lexical.binds.get_mut_cow(scope) {
                binds.remove_cow(key);
            }
            if let Some(defs) = self.lexical.typedefs.get_mut_cow(scope)
                && defs.remove_cow(key).is_some()
            {
                self.lexical.detach_typedefs_seeded();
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
                return Err(anyhow!(Redeclared::defined(key)));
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
        self.update_root_view(scope);
        Ok(())
    }

    /// Count the import of `key` at `scope` as one a lookup went through.
    pub fn mark_import_used(&self, scope: &ModPath, key: &str) {
        if let Some(e) = self.names.get(scope).and_then(|sn| sn.imports.get(key)) {
            e.used.store(true, Ordering::Relaxed);
        }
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
                ..sn.clone()
            };
            view.names.insert(scope.clone(), sn);
            if &*scope.0 == "/" {
                view.detach_root()
            }
        }
        if let Some(defs) = view.lexical.typedefs.get_mut_cow(scope) {
            *defs = retain(defs, |k, _| declared(k));
            view.lexical.detach_typedefs_seeded();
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
    pub(super) fn module_site(&self, scope: &ModPath) -> Option<ArcStr> {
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
        self.update_root_view(scope);
    }

    /// Whether the table a view at `scope` reads holds what the `use`
    /// statement at `site` names.
    pub fn use_installed(&self, scope: &ModPath, site: &UseSite) -> bool {
        let kept = self.kept_names(scope);
        kept.as_ref()
            .or_else(|| self.names.get(scope))
            .is_some_and(|sn| sn.installed.contains(site))
    }

    /// Record that the table at `scope` holds what the `use` statement at
    /// `site` names.
    pub fn record_use(&mut self, scope: &ModPath, site: UseSite) {
        Arc::make_mut(&mut self.names_mut(scope).installed).push(site);
        self.update_root_view(scope);
    }

    /// Give this copy of an env a root of its own: what is imported at the
    /// root of one is not read through the other.
    pub fn detach_root(&mut self) {
        if let Some(input) = &self.lexical.input {
            let root = self.names.get("/").cloned().unwrap_or_default();
            self.lexical.input = Some(input.clone_with_root(root));
        }
    }

    /// Keep an already-sealed root snapshot in sync when `scope` is `/` and
    /// its input's root snapshot was explicitly populated (e.g. `detach_root`
    /// or image decode). Active inputs defer snapshotting until `leave_input`
    /// so `globs` and `installed` stay unshared during compilation.
    fn update_root_view(&self, scope: &ModPath) {
        if &*scope.0 == "/"
            && let Some(input) = &self.lexical.input
            && input.0.has_root.load(Ordering::Acquire)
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

    /// The table at `level` this view reads in place of the registry's.
    pub(crate) fn kept_names(&self, level: &str) -> Option<ScopeNames> {
        self.lexical
            .load
            .own
            .as_ref()
            .and_then(|b| b.names_at(level))
            .or_else(|| self.displaced_at(level))
    }

    /// Whether the glob `g` brings a value binding named `n`.
    pub(crate) fn glob_brings_bind(&self, g: &Glob, n: &str) -> bool {
        g.find(n, &mut |lvl, name| {
            self.lexical.binds.get(lvl).and_then(|bs| bs.get(name)).copied()
        })
        .is_some()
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
        self.enter_input_with(false)
    }

    /// Begin a top-level input, recording whether imports may replace
    /// earlier ones of the same name (`CFlag::ReplaceImports`).
    pub fn enter_input_with(&mut self, replace_imports: bool) -> Option<InputHold> {
        if let Some(prev) = &self.lexical.input
            && !prev.0.has_root.load(Ordering::Acquire)
        {
            let root = self.names.get("/").cloned().unwrap_or_default();
            prev.set_root(root);
        }
        mem::replace(
            &mut self.lexical.input,
            Some(InputHold::with_replace_imports(replace_imports)),
        )
    }

    /// Whether the active lexical input compiles with `CFlag::ReplaceImports`.
    pub fn replace_imports(&self) -> bool {
        self.lexical.input.as_ref().is_some_and(|i| i.0.replace_imports)
    }

    /// End the input begun where [`Self::enter_input`] returned `outer`.
    pub fn leave_input(&mut self, outer: Option<InputHold>) {
        if let Some(cur) = self.lexical.input.take()
            && !cur.0.has_root.load(Ordering::Acquire)
        {
            let root = self.names.get("/").cloned().unwrap_or_default();
            cur.set_root(root);
        }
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
            let mut seen = crate::typ::PinnedNodeSet::new();
            let mut seen_defs: LPooled<AHashSet<crate::typ::TypeDefId>> = LPooled::take();
            for (_, bind) in self.by_id.iter() {
                if pinned.len() == candidates.len() {
                    break;
                }
                collect_candidate_abstracts(
                    &bind.typ,
                    &candidates,
                    &mut pinned,
                    &mut seen,
                    &mut seen_defs,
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
                            &mut seen_defs,
                        );
                        if let Some(rep) = &td.rep {
                            collect_candidate_abstracts(
                                rep,
                                &candidates,
                                &mut pinned,
                                &mut seen,
                                &mut seen_defs,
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
                            &mut seen_defs,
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

    /// Refuse the import at `scope` under `name`, which its list declares
    /// too: as a trait, or with `module` as a module, a name only an import
    /// whose target exists and brings no module may share. Asked once the
    /// list has compiled: a target still missing then may be a module
    /// declared after it.
    pub fn check_import_beside(
        &self,
        scope: &ModPath,
        name: &str,
        module: bool,
    ) -> Result<()> {
        match self.names.get(scope).and_then(|sn| sn.imports.get(name)) {
            Some(e)
                if !module
                    || self.import_target_is_module(e)
                    || !self.import_target_exists(e) =>
            {
                Err(anyhow!(Redeclared::defined(name))).placed(&e.ori, e.pos)
            }
            Some(_) | None => Ok(()),
        }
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
    // CR claude for claude: [bug/medium] This looks only at what the target scope
    // declares, never at what it imports, while the lookup a reader makes follows the
    // imports of a `self::`, `super::` or `package::` root (design/module_system.md
    // puts them inside the privacy boundary). So under a parent with `use array::len`,
    // `super::len([1, 2])` works in the child and `use super::len` is refused, "use: no
    // `len` in ``". The same goes for a type, for `use self::len as l` in one file, and
    // for a dynamic module's `sig { use super::len; .. }` through
    // `import_target_declared`. Judge the target by the lookup its readers make, and
    // keep an import cycle a refusal. For the dynamic sig, `Env::imported_view` must
    // follow the parent's import too: it keeps only the names at the levels of the
    // anchor's chain, so without that the check would accept the sig and every load
    // would fail with `len` not defined. probe:
    // design/review-2026-12-26/repro/t-env-a-use-super-import.sh (t-env-a-02)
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

    /// Begin a dynamic module's statement at `scope`: the registry holds
    /// under it what this view keeps there, as when the statement was
    /// checked, or nothing.
    pub fn open_module_names(&mut self, scope: &ModPath) {
        let own = self.lexical.input.clone();
        self.clear_names_under(scope, own.as_ref());
        let kept = self.lexical.load.own.as_ref().and_then(|b| b.names_under(scope));
        if let Some(kept) = kept {
            self.restore_names(&kept)
        }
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

    /// The glob the `use` item `item` installs at `scope`; `None` when it
    /// is no glob.
    pub fn use_glob(
        &self,
        scope: &ModPath,
        item: &crate::expr::UseItem,
    ) -> Result<Option<Glob>> {
        use_order::use_glob(self, scope, item)
    }

    /// If `item` is a bare, unrenamed package import (`use sys;`), its
    /// package name.
    pub fn bare_package_use<'a>(
        &self,
        item: &'a crate::expr::UseItem,
    ) -> Option<&'a str> {
        use_order::bare_package_use(self, item)
    }

    /// Each module `e` declares at the level of the list it is a statement of:
    /// the statement itself when it is a `mod`, and a dynamic module written
    /// where a value is (`let st = mod foo dynamic { .. }`, a call's argument,
    /// a dynamic module's source).
    pub fn declared_modules<'a>(
        e: &'a crate::expr::Expr,
        f: &mut impl FnMut(&'a crate::expr::Name),
    ) {
        use_order::declared_modules(e, f)
    }

    /// Whether statement `e` of a list declares a module there.
    pub fn declares_module(e: &crate::expr::Expr) -> bool {
        use_order::declares_module(e)
    }

    /// The modules the statements `exprs` declare in their own list.
    pub fn list_modules<'a>(
        exprs: impl Iterator<Item = &'a crate::expr::Expr>,
    ) -> SmallVec<[ListModule; 4]> {
        use_order::list_modules(exprs)
    }

    /// The `use`s of the interface `sig`.
    pub fn sig_uses(sig: &crate::expr::Sig) -> WaitingList<'_> {
        use_order::sig_uses(sig)
    }

    /// Mark the imports of a `use` that a lowering reads by the paths they
    /// name (`SEQ_READS`), which no lookup goes through.
    pub fn mark_use_read(&self, scope: &ModPath, dec: Option<&crate::expr::Decorations>) {
        use_order::mark_read(self, scope, dec)
    }

    /// Install the items of a `use` statement, or of a signature's `use`,
    /// into the namespace table at `scope`.
    #[allow(clippy::too_many_arguments)]
    pub fn install_use_items(
        &mut self,
        pos: SourcePosition,
        ori: &Arc<Origin>,
        scope: &ModPath,
        replace: bool,
        reexport: bool,
        items: &[crate::expr::UseItem],
        on_pending: &mut impl FnMut(CompactString, ImportEntry, SourcePosition, &Arc<Origin>),
    ) -> Result<()> {
        use_order::compile_use_items_at(
            self, pos, ori, scope, replace, reexport, items, on_pending,
        )
    }

    /// Install each `use` of `waiting` that can be, in order-independent
    /// dependency order.
    pub fn drain_uses(
        &mut self,
        scope: &ModPath,
        replace: bool,
        waiting: &mut WaitingList<'_>,
        later_trait: &dyn Fn(&str) -> bool,
        on_pending: &mut impl FnMut(CompactString, ImportEntry, SourcePosition, &Arc<Origin>),
    ) -> Result<()> {
        use_order::drain_uses(self, replace, scope, waiting, later_trait, on_pending)
    }

    /// Install every `use` the statement list `exprs` writes at `scope`
    /// before any of its statements compiles, returning any that wait on
    /// modules or traits declared later in the list.
    pub fn install_uses<'a>(
        &mut self,
        scope: &ModPath,
        replace: bool,
        module: bool,
        exprs: &[&'a crate::expr::Expr],
        on_pending: &mut impl FnMut(CompactString, ImportEntry, SourcePosition, &Arc<Origin>),
    ) -> Result<(WaitingUses<'a>, Option<OpenList>)> {
        use_order::install_uses(self, replace, scope, module, exprs, on_pending)
    }

    /// Walk statement list `exprs` at `scope` in a scratch `Env`, registering
    /// declared modules, installing/retrying `use` statements with the
    /// compiler's exact ordering, and invoking `visit` for each statement.
    #[allow(clippy::too_many_arguments)]
    pub fn walk_stmts_with_uses<'a, E>(
        &mut self,
        scope: &ModPath,
        module: bool,
        replace: bool,
        exprs: &'a [crate::expr::Expr],
        dummy_ori: &Arc<Origin>,
        on_open: impl FnOnce(&mut Env),
        on_pending: &mut impl FnMut(CompactString, ImportEntry, SourcePosition, &Arc<Origin>),
        visit: impl FnMut(&mut Env, usize, &'a crate::expr::Expr) -> Result<(), E>,
    ) -> Result<(), E> {
        use_order::walk_stmts_with_uses(
            self, scope, module, replace, exprs, dummy_ori, on_open, on_pending, visit,
        )
    }

    /// Bind an interface's `mod`, `use`, `trait`, and `val` declarations into
    /// `mod_scope` of a scratch `Env` using the compiler's own `sig` `use`
    /// ordering.
    pub fn bind_sig_for_names(
        &mut self,
        mod_scope: &ModPath,
        sig: &crate::expr::Sig,
        body: &[crate::expr::Expr],
        dummy_ori: &Arc<Origin>,
    ) {
        use_order::bind_sig_for_names(self, mod_scope, sig, body, dummy_ori)
    }

    /// Copy the submodules exported by `sig` from `inner` into `self.lexical`
    /// at `mod_scope`.
    pub fn export_sig_modules(
        &mut self,
        inner: &Lexical,
        mod_scope: &ModPath,
        sig: &crate::expr::Sig,
    ) {
        use_order::export_sig_modules(self, inner, mod_scope, sig)
    }
}

pub use use_order::{Waiting, WaitingList, WaitingUses};

mod use_order {
    use super::{
        ChangesLater, Env, Glob, ImportEntry, Lexical, ListModule, OpenList, Redeclared,
        Unsettled, UseSite, WaitingGlob, WaitingUse, chain_levels,
    };
    use crate::{
        SourcePosition,
        env::{UseAnchor, scope_kind},
        expr::{
            At, CatchRole, Decorations, Expr, ExprKind, ModPath, ModuleKind, Name,
            Origin, SeqKind, Sig, SigKind, UseItem, seq::SEQ_READS,
        },
        ide::ModuleRefSite,
        stack::ensure_sufficient,
        typ::Type,
    };
    use ahash::{AHashMap, AHashSet};
    use anyhow::{Result, anyhow, bail};
    use arcstr::ArcStr;
    use compact_str::{CompactString, format_compact};
    use netidx_core::path::Path;
    use netidx_value::Value;
    use poolshark::local::LPooled;
    use smallvec::SmallVec;
    use std::fmt::{self, Write};
    use triomphe::Arc;

    enum UseInstall {
        Glob(Glob),
        Import { key: CompactString, entry: ImportEntry },
        Nothing,
    }

    pub(super) fn use_glob(
        env: &Env,
        scope: &ModPath,
        item: &UseItem,
    ) -> Result<Option<Glob>> {
        if !item.is_glob() {
            return Ok(None);
        }
        let parts: LPooled<Vec<&str>> = Path::parts(&*item.path.0).collect();
        let Some((_, prefix)) = parts.split_last() else { bail!("use: empty path") };
        Ok(Some(match env.use_anchor(scope, prefix)? {
            None => bail!("a glob needs a path prefix"),
            Some(UseAnchor::Chain(a)) => {
                Glob::Chain(ModPath(Path::from(ArcStr::from(a))))
            }
            Some(UseAnchor::Module(m)) => Glob::Module(m),
        }))
    }

    fn declared_module_decls<'a>(
        e: &'a Expr,
        f: &mut impl FnMut(&'a Name, &'a ModuleKind),
    ) {
        match &e.kind {
            ExprKind::Block { .. }
            | ExprKind::Lambda(_)
            | ExprKind::Trait(_)
            | ExprKind::Impl(_) => (),
            ExprKind::Select(s) => declared_module_decls(&s.arg, f),
            ExprKind::Catch(c) => {
                if let CatchRole::Machine { manual: Some(m), .. } = &c.role {
                    declared_module_decls(m, f)
                }
            }
            ExprKind::Seq(s) => {
                if matches!(s.kind, SeqKind::Fresh)
                    && let Some(t) = &s.trigger
                {
                    declared_module_decls(t.expr(), f)
                }
            }
            ExprKind::SeqMachine(m) => declared_module_decls(&m.pc, f),
            ExprKind::SeqCapture(c) => {
                declared_module_decls(&c.snapshot, f);
                declared_module_decls(&c.live, f);
            }
            ExprKind::Module { name, value } => {
                f(name, value);
                if let ModuleKind::Dynamic { source, .. } = &**value {
                    declared_module_decls(source, f)
                }
            }
            _ => ensure_sufficient(|| {
                e.for_each_child(&mut |c| declared_module_decls(c, f))
            }),
        }
    }

    pub(super) fn declared_modules<'a>(e: &'a Expr, f: &mut impl FnMut(&'a Name)) {
        declared_module_decls(e, &mut |name, _| f(name))
    }

    pub(super) fn declares_module(e: &Expr) -> bool {
        let mut declares = false;
        declared_modules(e, &mut |_| declares = true);
        declares
    }

    fn provided_modules(value: &ModuleKind) -> Option<SmallVec<[CompactString; 4]>> {
        let of_sig = |sig: &Sig| {
            let named = sig.items.iter().filter_map(|si| match &si.kind {
                SigKind::Module(m) => Some(m.as_str().into()),
                SigKind::Trait(t) => Some(t.name.as_str().into()),
                _ => None,
            });
            named.collect()
        };
        match value {
            ModuleKind::Unresolved { .. } => None,
            ModuleKind::Dynamic { sig, .. }
            | ModuleKind::Resolved { sig: Some(sig), .. } => Some(of_sig(sig)),
            ModuleKind::Resolved { sig: None, exprs, .. } => {
                let mut names = SmallVec::new();
                for e in exprs.iter() {
                    declared_modules(e, &mut |name| names.push(name.as_str().into()));
                    if let ExprKind::Trait(t) = &e.kind {
                        names.push(t.name.as_str().into())
                    }
                }
                Some(names)
            }
        }
    }

    pub(super) fn list_modules<'a>(
        exprs: impl Iterator<Item = &'a Expr>,
    ) -> SmallVec<[ListModule; 4]> {
        let mut modules = SmallVec::new();
        for (stmt, e) in exprs.enumerate() {
            declared_module_decls(e, &mut |name, value| {
                modules.push(ListModule {
                    stmt,
                    name: name.as_str().into(),
                    provides: provided_modules(value),
                })
            });
        }
        modules
    }

    pub(super) fn level_segment<'a>(
        env: &Env,
        scope: &ModPath,
        item: &'a UseItem,
    ) -> Option<(&'a str, usize)> {
        let keyword = |s: &&str| matches!(*s, "self" | "super" | "package");
        let mut parts = Path::parts(&*item.path.0).peekable();
        let mut lead: SmallVec<[&str; 4]> = SmallVec::new();
        while let Some(k) = parts.next_if(keyword) {
            lead.push(k)
        }
        if !lead.is_empty() {
            let anchor = env.path_anchor(scope, &lead).ok()??;
            for own in Path::parts(&scope.0).skip(Path::levels(anchor)) {
                parts.next_if_eq(&own)?;
            }
        }
        let seg = parts.next().filter(|s| !keyword(s) && *s != "*")?;
        Some((seg, parts.count()))
    }

    fn open_leads<'e, 'a: 'e>(
        env: &'e Env,
        scope: &'e ModPath,
        items: &'a [UseItem],
    ) -> impl Iterator<Item = &'a str> + use<'e, 'a> {
        items.iter().filter_map(move |item| {
            let (lead, _) = level_segment(env, scope, item)?;
            (!env.shadows_globs(scope, lead)).then_some(lead)
        })
    }

    pub(super) fn bare_package_use<'a>(env: &Env, item: &'a UseItem) -> Option<&'a str> {
        if item.rename.is_some() {
            return None;
        }
        let mut parts = Path::parts(&*item.path.0);
        match (parts.next(), parts.next()) {
            (Some(pkg), None) if env.package_roots.contains(pkg) => Some(pkg),
            _ => None,
        }
    }

    fn resolve_use_item(
        env: &mut Env,
        pos: SourcePosition,
        ori: &Arc<Origin>,
        scope: &ModPath,
        item: &UseItem,
    ) -> Result<UseInstall> {
        let modpath = |p: &str| ModPath(Path::from(ArcStr::from(p)));
        let parts: LPooled<Vec<&str>> = Path::parts(&*item.path.0).collect();
        let Some((&base, prefix)) = parts.split_last() else { bail!("use: empty path") };
        let key: &str = item.bound_name().unwrap_or(base);
        if let Some(g) = use_glob(env, scope, item)? {
            return Ok(UseInstall::Glob(g));
        }
        let anchor = env.use_anchor(scope, prefix)?;
        let (target, keyword_anchored) = match anchor {
            Some(UseAnchor::Chain(a)) => (modpath(a), true),
            Some(UseAnchor::Module(m)) => (m, false),
            None => {
                let p = ModPath(Path::from_iter([base]));
                match env.resolve_module(scope, &p)? {
                    Some(m) => (modpath(Path::dirname(&*m).unwrap_or("/")), false),
                    None => bail!("use: no module `{base}` in scope"),
                }
            }
        };
        let name_at = match &item.rename {
            Some(n) => n.pos_or(pos),
            None => item.at.0.last().copied().unwrap_or(pos),
        };
        let entry = ImportEntry {
            scope: target,
            name: base.into(),
            keyword_anchored,
            pos,
            ori: ori.clone(),
            name_at,
            used: Default::default(),
        };
        if &**entry.scope == "/" && bare_package_use(env, item).is_some() {
            return Ok(UseInstall::Nothing);
        }
        if env.ide.is_lsp() {
            let canonical = ModPath(entry.scope.append(&entry.name));
            env.push_module_reference(ModuleRefSite {
                pos,
                ori: ori.clone(),
                name: item.path.clone(),
                canonical,
                def_ori: None,
                segments: Some(item.at.clone()),
            });
        }
        Ok(UseInstall::Import { key: key.into(), entry })
    }

    pub(super) fn mark_read(env: &Env, scope: &ModPath, dec: Option<&Decorations>) {
        let attrs = dec.iter().flat_map(|d| d.attrs.iter());
        for arg in attrs.filter(|a| a.name == SEQ_READS).flat_map(|a| a.args.iter()) {
            if let ExprKind::Constant(Value::String(n)) = &arg.kind {
                env.mark_import_used(scope, n)
            }
        }
    }

    #[allow(clippy::too_many_arguments)]
    pub(super) fn compile_use_items_at(
        env: &mut Env,
        pos: SourcePosition,
        ori: &Arc<Origin>,
        scope: &ModPath,
        replace: bool,
        reexport: bool,
        items: &[UseItem],
        on_pending: &mut impl FnMut(CompactString, ImportEntry, SourcePosition, &Arc<Origin>),
    ) -> Result<()> {
        if reexport {
            bail!("re-exports (`pub use`) are not yet supported")
        }
        let site = UseSite { pos, ori: ori.clone() };
        if env.use_installed(scope, &site) {
            return Ok(());
        }
        let installs = items
            .iter()
            .map(|item| resolve_use_item(env, pos, ori, scope, item))
            .collect::<Result<LPooled<Vec<_>>>>()?;
        for install in installs.iter() {
            match install {
                UseInstall::Nothing => (),
                UseInstall::Glob(g) => env.import_glob(scope, g.clone()),
                UseInstall::Import { key, entry } => {
                    if !env.import_target_exists(entry) {
                        on_pending(key.clone(), entry.clone(), pos, ori);
                    }
                    env.import(scope, key, entry.clone(), replace)?
                }
            }
        }
        env.record_use(scope, site);
        Ok(())
    }

    /// A `use` of a statement list, or of an interface, not installed yet.
    pub struct Waiting<'a> {
        pub stmt: usize,
        pub pos: SourcePosition,
        pub ori: &'a Arc<Origin>,
        reexport: bool,
        items: &'a [UseItem],
        dec: Option<&'a Decorations>,
        changes_later: bool,
        pub refused: Option<anyhow::Error>,
    }

    pub type WaitingList<'a> = SmallVec<[Waiting<'a>; 8]>;

    pub(super) fn sig_uses(sig: &Sig) -> WaitingList<'_> {
        sig.items
            .iter()
            .enumerate()
            .filter_map(|(i, si)| match &si.kind {
                SigKind::Use { reexport, names } => {
                    Some(Waiting::new(i, si.pos, &si.ori, *reexport, names, None))
                }
                _ => None,
            })
            .collect()
    }

    impl fmt::Display for Waiting<'_> {
        fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
            let [first, rest @ ..] = self.items else { return f.write_str("use {}") };
            if rest.is_empty() {
                return write!(f, "use {first}");
            }
            write!(f, "use {{{first}")?;
            rest.iter().try_for_each(|item| write!(f, ", {item}"))?;
            f.write_str("}")
        }
    }

    impl<'a> Waiting<'a> {
        fn new(
            stmt: usize,
            pos: SourcePosition,
            ori: &'a Arc<Origin>,
            reexport: bool,
            items: &'a [UseItem],
            dec: Option<&'a Decorations>,
        ) -> Self {
            Self {
                stmt,
                pos,
                ori,
                reexport,
                items,
                dec,
                changes_later: false,
                refused: None,
            }
        }

        fn globs(&self) -> impl Iterator<Item = &'a UseItem> + use<'a> {
            self.items.iter().filter(|item| item.is_glob())
        }

        fn has_glob(&self) -> bool {
            self.globs().next().is_some()
        }

        fn compile(
            &self,
            env: &mut Env,
            replace: bool,
            scope: &ModPath,
            on_pending: &mut impl FnMut(
                CompactString,
                ImportEntry,
                SourcePosition,
                &Arc<Origin>,
            ),
        ) -> Result<()> {
            compile_use_items_at(
                env,
                self.pos,
                self.ori,
                scope,
                replace,
                self.reexport,
                self.items,
                on_pending,
            )
        }

        fn install(
            &mut self,
            env: &mut Env,
            replace: bool,
            scope: &ModPath,
            on_pending: &mut impl FnMut(
                CompactString,
                ImportEntry,
                SourcePosition,
                &Arc<Origin>,
            ),
        ) -> Result<bool> {
            match self.compile(env, replace, scope, on_pending) {
                Ok(()) => {
                    mark_read(env, scope, self.dec);
                    Ok(true)
                }
                Err(e) if e.is::<Redeclared>() => Err(e).placed(self.ori, self.pos),
                Err(e) => {
                    self.refused = e.is::<ChangesLater>().then_some(e);
                    Ok(false)
                }
            }
        }
    }

    #[derive(Clone, PartialEq, Eq)]
    enum Held {
        No,
        Trait,
        Later,
        By(SmallVec<[usize; 2]>),
    }

    #[derive(Clone, Copy, PartialEq, Eq)]
    enum Brings {
        No,
        Yes,
        Later,
    }

    struct Order<'e> {
        env: &'e Env,
        scope: &'e ModPath,
        later_trait: &'e dyn Fn(&str) -> bool,
    }

    impl Order<'_> {
        fn below_trait(&self, item: &UseItem) -> Option<usize> {
            level_segment(self.env, self.scope, item)
                .and_then(|(lead, below)| (self.later_trait)(lead).then_some(below))
        }

        fn brings(&self, item: &UseItem, name: &str) -> Brings {
            let Self { env, scope, .. } = self;
            let yes = |b| if b { Brings::Yes } else { Brings::No };
            let read = match item.bound_name() {
                Some(bound) if bound != name => return Brings::No,
                Some(_) if level_segment(env, scope, item) == Some((name, 0)) => {
                    return Brings::No;
                }
                _ if let Some(below) = self.below_trait(item) => {
                    return yes(below == 0 && !item.is_glob());
                }
                Some(_) => env.resolve_module(scope, &item.path).map(|m| m.is_some()),
                None => use_glob(env, scope, item)
                    .map(|g| g.is_some_and(|g| env.glob_brings_module(&g, name))),
            };
            match read {
                Ok(b) => yes(b),
                Err(e) if e.is::<ChangesLater>() => Brings::Later,
                Err(_) => Brings::No,
            }
        }

        fn unread(&self, w: &Waiting<'_>) -> bool {
            w.items.iter().any(|item| {
                let parts: LPooled<Vec<&str>> = Path::parts(&*item.path.0).collect();
                match parts.split_last() {
                    None => false,
                    Some((_, [])) => !matches!(
                        self.env.resolve_module(self.scope, &item.path),
                        Ok(Some(_))
                    ),
                    Some((_, prefix)) => self.env.use_anchor(self.scope, prefix).is_err(),
                }
            })
        }
    }

    fn glob_is_unsettled(env: &Env, g: &Glob) -> bool {
        if env.unsettled.is_empty() && env.lexical.open.is_empty() {
            return false;
        }
        let Glob::Module(m) = g else { return false };
        let mut at: &str = m.as_ref();
        while at != "/" {
            let parent = Path::dirname(at).unwrap_or("/");
            let Some(name) = Path::basename(at) else { break };
            if let Some((l, from)) =
                env.unsettled.get(parent).or_else(|| env.lexical.open.get(parent))
                && l.modules.iter().any(|lm| lm.stmt >= *from && lm.name == name)
            {
                return true;
            }
            at = parent;
        }
        false
    }

    fn push_unique(v: &mut SmallVec<[usize; 2]>, x: usize) {
        if !v.contains(&x) {
            v.push(x);
        }
    }

    fn each_waits(scope: &ModPath, x: &Waiting, y: &Waiting) -> anyhow::Error {
        anyhow!(
            "the first name of `{x}` is one `{y}` of this {kind} brings, and `{y}` is \
             read only after `{x}`: import what you need of one of the two by name, \
             renamed (`as`) where the other's path starts with that name",
            kind = scope_kind(scope)
        )
        .placed(x.ori, x.pos)
    }

    #[cfg(test)]
    thread_local! {
        static DRAIN_USE_STEPS: std::cell::Cell<usize> = const { std::cell::Cell::new(0) };
    }

    #[inline]
    fn drain_step(n: usize) {
        #[cfg(test)]
        DRAIN_USE_STEPS.with(|c| c.set(c.get() + n));
        #[cfg(not(test))]
        let _ = n;
    }

    fn find_cycle(
        n: usize,
        held: &[Held],
        reaches_later: &[bool],
    ) -> Option<(usize, usize)> {
        let mut state: LPooled<Vec<u8>> = LPooled::take();
        state.resize(n, 0);
        let mut frames: LPooled<Vec<(usize, usize)>> = LPooled::take();
        for start in 0..n {
            if state[start] != 0 || reaches_later[start] {
                continue;
            }
            state[start] = 1;
            frames.push((start, 0));
            while let Some((u, idx)) = frames.last_mut() {
                let u = *u;
                let next_v = match &held[u] {
                    Held::By(deps) if *idx < deps.len() => {
                        let v = deps[*idx];
                        *idx += 1;
                        Some(v)
                    }
                    _ => None,
                };
                let Some(v) = next_v else {
                    frames.pop();
                    state[u] = 2;
                    continue;
                };
                if reaches_later[v] {
                    continue;
                }
                if state[v] == 1 {
                    let pos = frames.iter().position(|&(k, _)| k == v).unwrap();
                    let next = if pos + 1 < frames.len() { frames[pos + 1].0 } else { v };
                    return Some((v, next));
                }
                if state[v] == 0 {
                    state[v] = 1;
                    frames.push((v, 0));
                }
            }
        }
        None
    }

    pub(super) fn drain_uses(
        env: &mut Env,
        replace: bool,
        scope: &ModPath,
        waiting: &mut WaitingList<'_>,
        later_trait: &dyn Fn(&str) -> bool,
        on_pending: &mut impl FnMut(CompactString, ImportEntry, SourcePosition, &Arc<Origin>),
    ) -> Result<()> {
        waiting.retain(|w| {
            !env.use_installed(scope, &UseSite { pos: w.pos, ori: w.ori.clone() })
        });
        let mut guessed: SmallVec<[(Waiting, SmallVec<[&str; 2]>); 2]> = SmallVec::new();
        loop {
            let n = waiting.len();
            if n == 0 {
                return Ok(());
            }
            drain_step(n);
            let order = Order { env, scope, later_trait };
            let leads: SmallVec<[SmallVec<[&str; 2]>; 8]> = waiting
                .iter()
                .map(|w| open_leads(env, scope, w.items).collect())
                .collect();
            let below_trait: SmallVec<[bool; 8]> = waiting
                .iter()
                .map(|w| w.items.iter().any(|it| order.below_trait(it).is_some()))
                .collect();
            let mut all_leads: LPooled<AHashSet<&str>> = LPooled::take();
            for ls in &leads {
                all_leads.extend(ls.iter().copied());
            }
            let mut named_binders: LPooled<AHashMap<&str, SmallVec<[usize; 2]>>> =
                LPooled::take();
            for (j, w) in waiting.iter().enumerate() {
                for item in w.items.iter() {
                    drain_step(1);
                    let Some(bound) = item.bound_name() else { continue };
                    if !all_leads.contains(bound) {
                        continue;
                    }
                    if order.brings(item, bound) != Brings::No {
                        push_unique(named_binders.entry(bound).or_default(), j);
                    }
                }
            }
            let has_named_by: SmallVec<[bool; 8]> = (0..n)
                .map(|j| {
                    leads[j].iter().any(|lead| {
                        drain_step(1);
                        named_binders
                            .get(lead)
                            .is_some_and(|bs| bs.iter().any(|&k| k != j))
                    })
                })
                .collect();
            let mut settled_globs: LPooled<Vec<(usize, Glob)>> = LPooled::take();
            let mut unsettled_globs: LPooled<Vec<(usize, Glob)>> = LPooled::take();
            let mut later_glob_count = 0usize;
            let mut later_glob_only = None;
            for (j, w) in waiting.iter().enumerate() {
                if !w.has_glob() || has_named_by[j] {
                    continue;
                }
                let mut j_later = false;
                for glob in w.globs() {
                    drain_step(1);
                    if order.below_trait(glob).is_some() {
                        continue;
                    }
                    match use_glob(env, scope, glob) {
                        Ok(Some(g)) => {
                            if glob_is_unsettled(env, &g) {
                                unsettled_globs.push((j, g));
                            } else {
                                settled_globs.push((j, g));
                            }
                        }
                        Err(e) if e.is::<ChangesLater>() => j_later = true,
                        Ok(None) | Err(_) => (),
                    }
                }
                if j_later {
                    later_glob_count += 1;
                    later_glob_only = Some(j);
                }
            }
            let mut glob_binders: LPooled<AHashMap<&str, SmallVec<[usize; 2]>>> =
                LPooled::take();
            if !settled_globs.is_empty() && !all_leads.is_empty() {
                if settled_globs.len().saturating_mul(all_leads.len())
                    > env.lexical.modules.len()
                {
                    let mut glob_levels: LPooled<AHashMap<&str, SmallVec<[usize; 2]>>> =
                        LPooled::take();
                    for &(j, ref g) in settled_globs.iter() {
                        drain_step(1);
                        match g {
                            Glob::Module(m) => {
                                push_unique(glob_levels.entry(m.as_ref()).or_default(), j)
                            }
                            Glob::Chain(from) => {
                                for lvl in chain_levels(from) {
                                    drain_step(1);
                                    push_unique(glob_levels.entry(lvl).or_default(), j);
                                }
                            }
                        }
                    }
                    for p in env.lexical.modules.iter() {
                        drain_step(1);
                        let Some(name) = Path::basename(&p.0) else { continue };
                        let Some(&lead) = all_leads.get(name) else { continue };
                        let parent = Path::dirname(&p.0).unwrap_or("/");
                        if env.is_package_at(parent, name) {
                            continue;
                        }
                        if let Some(senders) = glob_levels.get(parent) {
                            let entry = glob_binders.entry(lead).or_default();
                            for &j in senders.iter() {
                                drain_step(1);
                                push_unique(entry, j);
                            }
                        }
                    }
                } else {
                    for &(j, ref g) in settled_globs.iter() {
                        for &lead in all_leads.iter() {
                            drain_step(1);
                            if env.glob_brings_module(g, lead) {
                                push_unique(glob_binders.entry(lead).or_default(), j);
                            }
                        }
                    }
                }
            }
            for &(j, ref g) in unsettled_globs.iter() {
                for &lead in all_leads.iter() {
                    drain_step(1);
                    if env.glob_brings_module(g, lead) {
                        push_unique(glob_binders.entry(lead).or_default(), j);
                    }
                }
            }
            let has_other = |cnt: usize, only: Option<usize>, i: usize| {
                cnt > 1 || (cnt == 1 && only != Some(i))
            };
            let mut held: SmallVec<[Held; 8]> = SmallVec::with_capacity(n);
            for i in 0..n {
                if below_trait[i] {
                    held.push(Held::Trait);
                    continue;
                }
                let mut deps: SmallVec<[usize; 2]> = SmallVec::new();
                let mut later = false;
                for &lead in leads[i].iter() {
                    drain_step(1);
                    let mut had_named = false;
                    if let Some(bs) = named_binders.get(lead) {
                        for &j in bs.iter() {
                            drain_step(1);
                            if j != i {
                                had_named = true;
                                push_unique(&mut deps, j);
                            }
                        }
                    }
                    if !had_named {
                        if has_other(later_glob_count, later_glob_only, i) {
                            later = true;
                        }
                        if let Some(gs) = glob_binders.get(lead) {
                            for &j in gs.iter() {
                                drain_step(1);
                                if j != i {
                                    push_unique(&mut deps, j);
                                }
                            }
                        }
                    }
                }
                if later {
                    held.push(Held::Later);
                } else if deps.is_empty() {
                    held.push(Held::No);
                } else {
                    deps.sort_unstable();
                    held.push(Held::By(deps));
                }
            }
            let mut waited_on: SmallVec<[bool; 8]> = smallvec::smallvec![false; n];
            for h in &held {
                if let Held::By(deps) = h {
                    for &j in deps.iter() {
                        waited_on[j] = true;
                    }
                }
            }
            let unread: SmallVec<[bool; 8]> =
                waiting.iter().map(|w| order.unread(w)).collect();
            let moves = |j: usize| matches!(held[j], Held::By(_));
            let build_unknown = |pred: &dyn Fn(usize) -> bool| {
                let mut g_cnt = 0usize;
                let mut g_only = None;
                let mut b_map: LPooled<AHashMap<&str, (usize, usize)>> = LPooled::take();
                for (j, w) in waiting.iter().enumerate() {
                    if !pred(j) {
                        continue;
                    }
                    if w.has_glob() {
                        g_cnt += 1;
                        g_only = Some(j);
                    }
                    for item in w.items.iter() {
                        let Some(bound) = item.bound_name() else { continue };
                        b_map
                            .entry(bound)
                            .and_modify(|e| {
                                if e.1 != j {
                                    e.0 += 1;
                                    e.1 = j;
                                }
                            })
                            .or_insert((1, j));
                    }
                }
                (g_cnt, g_only, b_map)
            };
            let (u0_gc, u0_go, u0_bm) = build_unknown(&|j| moves(j) || unread[j]);
            let (u2_gc, u2_go, u2_bm) = build_unknown(&moves);
            let open_with =
                |i: usize,
                 gc: usize,
                 go: Option<usize>,
                 bm: &AHashMap<&str, (usize, usize)>| {
                    held[i] == Held::No
                        && (leads[i].is_empty()
                            || (!has_other(gc, go, i)
                                && !leads[i].iter().any(|l| {
                                    bm.get(l).is_some_and(|&(c, last)| c > 1 || last != i)
                                })))
                };
            let ready: SmallVec<[[bool; 3]; 8]> = (0..n)
                .map(|i| {
                    [
                        open_with(i, u0_gc, u0_go, &u0_bm),
                        held[i] == Held::No && waited_on[i],
                        open_with(i, u2_gc, u2_go, &u2_bm),
                    ]
                })
                .collect();
            let mut gone = 0;
            for pick in 0..3 {
                for i in (0..n).filter(|&i| ready[i][pick]) {
                    drain_step(1);
                    let w = &mut waiting[i - gone];
                    let now = Order { env, scope, later_trait };
                    let brings = |lead| {
                        w.items.iter().any(|it| now.brings(it, lead) == Brings::Yes)
                    };
                    let misread = guessed
                        .iter()
                        .find(|(_, leads)| leads.iter().copied().any(brings));
                    if let Some((g, _)) = misread {
                        return Err(each_waits(scope, g, w));
                    }
                    let w_leads = open_leads(env, scope, w.items).collect();
                    if !w.install(env, replace, scope, on_pending)? {
                        continue;
                    }
                    let w = waiting.remove(i - gone);
                    gone += 1;
                    if pick == 1 {
                        guessed.push((w, w_leads))
                    }
                }
                if gone > 0 {
                    break;
                }
            }
            if gone > 0 {
                continue;
            }
            for (i, w) in waiting.iter_mut().enumerate() {
                w.changes_later = match &held[i] {
                    Held::By(_) | Held::Trait => false,
                    Held::Later => true,
                    Held::No => !ready[i][2] || w.refused.is_some(),
                }
            }
            let mut reaches_later: SmallVec<[bool; 8]> = (0..n)
                .map(|i| {
                    matches!(held[i], Held::Trait | Held::Later)
                        || waiting[i].refused.is_some()
                })
                .collect();
            loop {
                let mut changed = false;
                for i in 0..n {
                    if !reaches_later[i]
                        && let Held::By(deps) = &held[i]
                        && deps.iter().any(|&j| reaches_later[j])
                    {
                        reaches_later[i] = true;
                        changed = true;
                    }
                }
                if !changed {
                    break;
                }
            }
            if let Some((i, j)) = find_cycle(n, &held, &reaches_later) {
                return Err(each_waits(scope, &waiting[i], &waiting[j]));
            }
            let settled = waiting.iter().all(|w| w.refused.is_none())
                && held.iter().all(|h| matches!(h, Held::No | Held::By(_)));
            if settled && let Some(mut cur) = (0..n).find(|&i| moves(i)) {
                while let Held::By(deps) = &held[cur] {
                    cur = deps[0];
                }
                let w = &waiting[cur];
                return w.compile(env, replace, scope, on_pending).placed(w.ori, w.pos);
            }
            return Ok(());
        }
    }

    /// `use` statements in a statement list that could not be installed when
    /// the list opened because their path crosses a `mod` or `trait` the list
    /// itself declares; retried after each such declaration compiles.
    pub struct WaitingUses<'a> {
        waiting: WaitingList<'a>,
        modules: SmallVec<[&'a str; 8]>,
        traits: SmallVec<[(usize, &'a str); 4]>,
        settled_from: usize,
    }

    impl<'a> WaitingUses<'a> {
        pub fn is_waiting(&self, stmt: usize) -> bool {
            self.waiting.iter().any(|w| w.stmt == stmt)
        }

        /// Whether the list declares a module or a trait.
        pub fn brings(&self) -> bool {
            !self.modules.is_empty() || !self.traits.is_empty()
        }

        /// Each module and trait the list declares, `true` for a module.
        pub fn declared(&self) -> impl Iterator<Item = (&'a str, bool)> {
            let modules = self.modules.iter().map(|m| (*m, true));
            modules.chain(self.traits.iter().map(|(_, t)| (*t, false)))
        }

        fn record_waiting(&self, env: &mut Env, scope: &ModPath) {
            if self.waiting.is_empty() || !self.brings() {
                return;
            }
            let mut uses = SmallVec::new();
            let mut globs = SmallVec::new();
            let mut reachable: LPooled<AHashMap<&str, Option<usize>>> = LPooled::take();
            for &m in self.modules.iter() {
                reachable.insert(m, None);
            }
            for &(si, t) in self.traits.iter() {
                if si >= self.settled_from {
                    reachable.insert(t, Some(si));
                }
            }
            let mut marked: SmallVec<[bool; 8]> =
                smallvec::smallvec![false; self.waiting.len()];
            loop {
                let mut progress = false;
                for (idx, w) in self.waiting.iter().enumerate() {
                    if marked[idx] {
                        continue;
                    }
                    let depends = w.changes_later
                        || w.items.iter().any(|item| {
                            level_segment(env, scope, item)
                                .is_some_and(|(lead, _)| reachable.contains_key(lead))
                        });
                    if depends {
                        marked[idx] = true;
                        progress = true;
                        for item in w.items.iter() {
                            let Some(bound) = item.bound_name() else { continue };
                            let trait_stmt = level_segment(env, scope, item)
                                .filter(|(_, rem)| *rem == 0)
                                .and_then(|(lead, _)| {
                                    reachable.get(lead).copied().flatten()
                                });
                            reachable.entry(bound).or_insert(trait_stmt);
                        }
                    }
                }
                if !progress {
                    break;
                }
            }
            for (idx, w) in self.waiting.iter().enumerate() {
                if !marked[idx] {
                    continue;
                }
                for item in w.items.iter() {
                    let (values_only, lead_trait_stmt) =
                        match level_segment(env, scope, item) {
                            Some((lead, 0)) => {
                                (false, reachable.get(lead).copied().flatten())
                            }
                            Some((lead, 1)) => {
                                match reachable.get(lead).copied().flatten() {
                                    Some(si) => (true, Some(si)),
                                    None => (false, None),
                                }
                            }
                            _ => (false, None),
                        };
                    let path = format_compact!("{}", item.path);
                    if item.is_glob() {
                        globs.push(WaitingGlob { path, values_only, lead_trait_stmt });
                    } else if let Some(bound) = item.bound_name() {
                        uses.push(WaitingUse {
                            bound: bound.into(),
                            path,
                            values_only,
                            lead_trait_stmt,
                        });
                    }
                }
            }
            if !uses.is_empty() || !globs.is_empty() {
                env.update_waiting_uses(scope, uses, globs);
            }
        }

        fn drain(
            &mut self,
            env: &mut Env,
            replace: bool,
            scope: &ModPath,
            on_pending: &mut impl FnMut(
                CompactString,
                ImportEntry,
                SourcePosition,
                &Arc<Origin>,
            ),
        ) -> Result<()> {
            let Self { waiting, traits, settled_from, .. } = self;
            let later_trait = |lead: &str| {
                traits.iter().any(|(si, t)| si >= settled_from && *t == lead)
            };
            drain_uses(env, replace, scope, waiting, &later_trait, on_pending)
        }

        pub fn retry_in(
            &mut self,
            env: &mut Env,
            replace: bool,
            scope: &ModPath,
            settled_from: usize,
            on_pending: &mut impl FnMut(
                CompactString,
                ImportEntry,
                SourcePosition,
                &Arc<Origin>,
            ),
        ) -> Result<bool> {
            self.settled_from = settled_from;
            if self.waiting.is_empty() {
                return Ok(false);
            }
            // a waiting path is held back here, not by the entries of the list,
            // its own among them
            env.update_waiting_uses(scope, SmallVec::new(), SmallVec::new());
            let before = self.waiting.len();
            self.drain(env, replace, scope, on_pending)?;
            self.record_waiting(env, scope);
            Ok(self.waiting.len() < before)
        }
    }

    pub(super) fn install_uses<'a>(
        env: &mut Env,
        replace: bool,
        scope: &ModPath,
        module: bool,
        exprs: &[&'a Expr],
        on_pending: &mut impl FnMut(CompactString, ImportEntry, SourcePosition, &Arc<Origin>),
    ) -> Result<(WaitingUses<'a>, Option<OpenList>)> {
        let n = exprs.len();
        let waiting = exprs
            .iter()
            .enumerate()
            .filter_map(|(i, e)| match &e.kind {
                ExprKind::Use { reexport, names } if module || i + 1 < n => Some(
                    Waiting::new(i, e.pos, &e.ori, *reexport, names, e.dec.as_deref()),
                ),
                _ => None,
            })
            .collect();
        let mut modules = SmallVec::new();
        let mut traits = SmallVec::new();
        for (i, e) in exprs.iter().enumerate() {
            declared_modules(e, &mut |name| modules.push(name.name.as_str()));
            if let ExprKind::Trait(t) = &e.kind {
                traits.push((i, t.name.as_str()));
            }
        }
        let mut wu = WaitingUses { waiting, modules, traits, settled_from: 0 };
        let later = Unsettled {
            modules: list_modules(exprs.iter().copied()),
            traits: wu.traits.iter().map(|&(i, t)| (i, t.into())).collect(),
            ..Unsettled::default()
        };
        let reopened = env.open_list(scope, later);
        if let Err(e) = wu.drain(env, replace, scope, on_pending) {
            env.close_list(scope, reopened);
            return Err(e);
        }
        wu.record_waiting(env, scope);
        Ok((wu, reopened))
    }

    #[allow(clippy::too_many_arguments)]
    pub(super) fn walk_stmts_with_uses<'a, E>(
        env: &mut Env,
        scope: &ModPath,
        module: bool,
        replace: bool,
        exprs: &'a [Expr],
        dummy_ori: &Arc<Origin>,
        on_open: impl FnOnce(&mut Env),
        on_pending: &mut impl FnMut(CompactString, ImportEntry, SourcePosition, &Arc<Origin>),
        mut visit: impl FnMut(&mut Env, usize, &'a Expr) -> Result<(), E>,
    ) -> Result<(), E> {
        let has_list_decls = exprs.iter().any(|e| {
            matches!(e.kind, ExprKind::Use { .. } | ExprKind::Trait(_))
                || declares_module(e)
        });
        if !has_list_decls {
            on_open(env);
            for (i, e) in exprs.iter().enumerate() {
                visit(env, i, e)?;
            }
            return Ok(());
        }
        let refs: SmallVec<[&Expr; 32]> = exprs.iter().collect();
        for e in refs.iter() {
            declared_modules(e, &mut |name| {
                env.lexical.modules.insert_cow(ModPath(scope.append(name)));
            });
        }
        let (mut waiting_uses, reopened) =
            install_uses(env, replace, scope, module, &refs, on_pending)
                .map_or((None, None), |(wu, reopened)| (Some(wu), reopened));
        let brings = waiting_uses.as_ref().is_some_and(|wu| wu.brings());
        on_open(env);
        let n = exprs.len();
        let mut err = None;
        for (i, e) in exprs.iter().enumerate() {
            let declares_mod = declares_module(e);
            if brings && declares_mod {
                env.settle_statement(scope, i);
            }
            if let ExprKind::Use { reexport, names } = &e.kind
                && (module || i + 1 < n)
                && waiting_uses.as_ref().is_none_or(|wu| wu.is_waiting(i))
            {
                let _ = compile_use_items_at(
                    env, e.pos, &e.ori, scope, replace, *reexport, names, on_pending,
                );
            }
            if let ExprKind::Trait(t) = &e.kind {
                let tpath = ModPath(scope.append(&t.name));
                env.lexical.modules.insert_cow(tpath.clone());
                for m in t.methods.iter() {
                    env.bind_variable(
                        &tpath,
                        &m.name,
                        Type::Bottom,
                        SourcePosition::NOWHERE,
                        dummy_ori.clone(),
                    );
                }
                if brings {
                    env.settle_statement(scope, i);
                }
                if let Some(wu) = waiting_uses.as_mut() {
                    let _ = wu.retry_in(env, replace, scope, i + 1, on_pending);
                }
            }
            if let Err(e) = visit(env, i, e) {
                err = Some(e);
                break;
            }
            if declares_mod && let Some(wu) = waiting_uses.as_mut() {
                let _ = wu.retry_in(env, replace, scope, i + 1, on_pending);
            }
        }
        if waiting_uses.is_some() {
            env.close_list(scope, reopened);
        }
        match err {
            Some(e) => Err(e),
            None => Ok(()),
        }
    }

    pub(super) fn bind_sig_for_names(
        env: &mut Env,
        mod_scope: &ModPath,
        sig: &Sig,
        body: &[Expr],
        dummy_ori: &Arc<Origin>,
    ) {
        let modules = list_modules(body.iter());
        env.lexical.modules.insert_cow(mod_scope.clone());
        for si in sig.items.iter() {
            if let SigKind::Module(m) = &si.kind {
                env.lexical.modules.insert_cow(ModPath(mod_scope.append(m)));
            }
        }
        let mut later = Unsettled::default();
        for (i, si) in sig.items.iter().enumerate() {
            if let SigKind::Trait(t) = &si.kind {
                later.traits.push((i, t.name.as_str().into()));
            }
        }
        let reopened = env.open_list(mod_scope, later);
        let mut uncompiled_traits: SmallVec<[&str; 4]> = sig
            .items
            .iter()
            .filter_map(|si| match &si.kind {
                SigKind::Trait(t) => Some(t.name.as_str()),
                _ => None,
            })
            .collect();
        let mut waiting = sig_uses(sig);
        let mut noop =
            |_: CompactString, _: ImportEntry, _: SourcePosition, _: &Arc<Origin>| {};
        let mut drain_sig = |env: &mut Env,
                             waiting: &mut WaitingList<'_>,
                             uncompiled: &[&str]| {
            let later = Unsettled { modules: modules.clone(), ..Unsettled::default() };
            let r = env.open_list(mod_scope, later);
            let later_trait = |lead: &str| uncompiled.contains(&lead);
            let _ = drain_uses(env, false, mod_scope, waiting, &later_trait, &mut noop);
            env.close_list(mod_scope, r);
        };
        drain_sig(env, &mut waiting, &uncompiled_traits);
        for (i, si) in sig.items.iter().enumerate() {
            if let SigKind::Trait(t) = &si.kind {
                let tpath = ModPath(mod_scope.append(&t.name));
                env.lexical.modules.insert_cow(tpath.clone());
                for m in t.methods.iter() {
                    env.bind_variable(
                        &tpath,
                        &m.name,
                        Type::Bottom,
                        SourcePosition::NOWHERE,
                        dummy_ori.clone(),
                    );
                }
                env.settle_statement(mod_scope, i);
                uncompiled_traits.retain(|name| *name != t.name.as_str());
                if !waiting.is_empty() {
                    drain_sig(env, &mut waiting, &uncompiled_traits);
                }
            }
        }
        for si in waiting.iter().map(|w| &sig.items[w.stmt]) {
            if let SigKind::Use { reexport, names } = &si.kind {
                let _ = compile_use_items_at(
                    env, si.pos, &si.ori, mod_scope, false, *reexport, names, &mut noop,
                );
            }
        }
        for si in sig.items.iter() {
            if let SigKind::Bind(b) = &si.kind {
                env.bind_variable(
                    mod_scope,
                    &b.name,
                    Type::Bottom,
                    SourcePosition::NOWHERE,
                    dummy_ori.clone(),
                );
            }
        }
        env.close_list(mod_scope, reopened);
    }

    pub(super) fn export_sig_modules(
        env: &mut Env,
        inner: &Lexical,
        mod_scope: &ModPath,
        sig: &Sig,
    ) {
        let mut sub: LPooled<String> = LPooled::take();
        for si in sig.items.iter() {
            if let SigKind::Module(m) = &si.kind {
                let at = ModPath(mod_scope.append(m));
                sub.clear();
                let _ = write!(sub, "{}/", at.0);
                let under =
                    |path: &ModPath| *path == at || path.starts_with(sub.as_str());
                env.lexical.modules.insert_cow(at.clone());
                for p in inner.modules.iter().filter(|p| under(p)) {
                    env.lexical.modules.insert_cow(p.clone());
                }
                for (p, binds) in inner.binds.iter().filter(|(p, _)| under(p)) {
                    env.lexical.binds.insert_cow(p.clone(), binds.clone());
                }
            }
        }
    }

    #[cfg(test)]
    mod tests {
        use super::*;
        use crate::expr::{Source, parser};

        #[test]
        fn drain_uses_block_globs_scale_linearly() {
            let measure = |n: usize| -> usize {
                let mut env = Env::default();
                let outer = env.enter_input();
                let mut exprs: Vec<Expr> = Vec::with_capacity(n + 1);
                let ori = Arc::new(Origin::default());
                for i in 0..n {
                    let mname = format_compact!("m{i}");
                    let mpath = ModPath::from([mname.as_str()]);
                    env.lexical.modules.insert_cow(mpath.clone());
                    env.bind_variable(
                        &mpath,
                        &format_compact!("v{i}"),
                        Type::Primitive(netidx_value::Typ::I64.into()),
                        SourcePosition::NOWHERE,
                        ori.clone(),
                    );
                    let src = Origin::new(
                        None,
                        Source::Unspecified,
                        ArcStr::from(format_compact!("use {mname}::*").as_str()),
                    );
                    exprs.push(parser::parse(src).expect("parses")[0].clone());
                }
                exprs.push(
                    parser::parse(Origin::new(
                        None,
                        Source::Unspecified,
                        ArcStr::from("v0"),
                    ))
                    .expect("parses")[0]
                        .clone(),
                );
                let refs: Vec<&Expr> = exprs.iter().collect();
                let block_scope = ModPath::from(["#do0"]);
                let mut noop = |_: CompactString,
                                _: ImportEntry,
                                _: SourcePosition,
                                _: &Arc<Origin>| {};
                DRAIN_USE_STEPS.with(|c| c.set(0));
                let (wu, reopened) = env
                    .install_uses(&block_scope, false, false, &refs, &mut noop)
                    .expect("install_uses succeeds");
                let steps = DRAIN_USE_STEPS.with(|c| c.get());
                env.close_list(&block_scope, reopened);
                assert!(!wu.is_waiting(0));
                env.leave_input(outer);
                steps
            };
            let s200 = measure(200);
            let s800 = measure(800);
            assert!(s200 > 200, "nothing counted ({s200})");
            assert!(
                s800 < s200 * 6,
                "block globs did not scale linearly: 200 took {s200} steps, 800 took {s800}"
            );
        }
    }
}
