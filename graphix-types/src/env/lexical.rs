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

    /// Give the views of the input being compiled the root's table, when
    /// `scope`, just written, is the root.
    fn update_root_view(&self, scope: &ModPath) {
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
    pub(super) fn kept_names(&self, level: &str) -> Option<ScopeNames> {
        self.lexical
            .load
            .own
            .as_ref()
            .and_then(|b| b.names_at(level))
            .or_else(|| self.displaced_at(level))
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
}
