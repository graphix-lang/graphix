mod abstracts;
mod ide;
mod lexical;
mod resolve;
#[cfg(test)]
mod test;
mod traits;
mod typedefs;

pub use abstracts::{AbstractRep, EphemeralKeep, InAbstracts, current_abstracts};
pub(crate) use abstracts::{EphemeralAbstract, current_abstracts_slot};
pub use lexical::{
    ActiveLoads, BlockNames, ChangesLater, Glob, ImportEntry, InputHold, InputTables,
    Lexical, LoadToken, OpenList, Redeclared, ScopeNames, Unsettled, WaitingGlob,
    WaitingUse,
};
pub use resolve::{LookupHit, NameNs, TypeName, UseAnchor};
pub use traits::{
    ImplDef, KeptImpl, KeptTrait, KeptView, TraitDef, TraitMethodDef, TraitMethodRef,
    TraitMethodSig,
};
pub use typedefs::{AppliedLate, BlockType, BlockTypes, TypeDef, scope_params};
pub(crate) use typedefs::{BlockHit, is_block_scope};

use crate::{
    BindId, SourcePosition,
    expr::{ModPath, Origin, Source},
    ide::{IdeMode, WarningRecord},
    mod_root,
    tracked::{TrackedMap, TrackedSet},
    typ::{AbstractId, ResolvedRef, TraitId, Type},
};
use ahash::AHashMap;
use arcstr::ArcStr;
use compact_str::{CompactString, format_compact};
use netidx_core::path::Path;
use netidx_derive::Pack;
use poolshark::local::LPooled;
use std::{fmt, hash::Hash, iter, mem, path::PathBuf, sync::Weak};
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
    /// Whether this binding was declared mutable (`let mut`).
    pub mutable: bool,
}

/// What bound a binding, when it is not a plain `let` name.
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
    /// A lambda formal parameter.
    Formal,
    /// A `catch` or `with` error binding.
    Catch,
    /// A `let rec` binding.
    Rec,
    /// An immutable `seq let` trigger cell, which the seq machine writes on
    /// each run while user code may not write or take `&mut` of it.
    SeqTrigger,
    /// A method bound inside a trait `impl` block.
    ImplMethod,
}

impl fmt::Debug for Bind {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "Bind {{ id: {:?} }}", self.id)
    }
}

fn same_origin(a: &Arc<Origin>, b: &Arc<Origin>) -> bool {
    Arc::ptr_eq(a, b) || a == b
}

/// Where a scope is, for a message: the root is the top level.
fn in_scope(scope: &ModPath) -> CompactString {
    match &*scope.0 {
        "/" | "" => CompactString::const_new("at the top level"),
        // CR claude for claude: [bug/low] In a block or a function this prints the
        // compiler's generated scope, so a duplicate type is refused with "T is already
        // defined in scope #fn5.9~165e3c4cd5d5::#do5.13~165e3c4cd5d5" (a duplicate
        // trait in a block likewise). `written_level` (env/lexical.rs) already renders
        // a scope as the source names it ("a block in `/`"): use it here. "duplicate
        // module definition" (graphix-compiler/src/node/block.rs, node/compiler.rs) and
        // "no module .. in .." (env/resolve.rs, `lookup` and `descend`) print the raw
        // path too: "duplicate module definition #do1.9~6b96af89789b::foo". Render
        // those from the written scope as well; the pins on "no module `net` in `sys`"
        // and "no module `sys` in `/`" hold their present wording. Probe:
        // design/review-2026-12-26/repro/t-env-b-generated-scope-in-refusal.gx
        // (t-env-b-04)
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
    /// Redeclaration generation per `(scope, name)` base `TraitId`; incremented
    /// when a declaration is unrecorded so a redeclared trait never shares an id
    /// with a deleted `KeptTrait`.
    pub trait_gens: TrackedMap<TraitId, u32>,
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
            trait_gens: self.trait_gens.fork(),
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
            trait_gens,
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
        self.trait_gens.join(trait_gens);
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

    /// Snapshot core's `ErrChain` definition and the typedefs its body names
    /// so sandboxed views can expand synthetic `ErrChain` refs without
    /// importing `core`.
    pub(crate) fn capture_core_errchain(&self) -> Option<Arc<CoreErrChain>> {
        static CORE: std::sync::LazyLock<ModPath> =
            std::sync::LazyLock::new(|| ModPath::from(["core"]));
        let td = self.lexical.typedefs.get(&*CORE)?.get("ErrChain")?;
        let mut seen = crate::typ::PinnedNodeSet::new();
        td.def.typ().seed_refs_seen(self, &mut seen);
        let mut cells = crate::typ::PinnedNodeSet::new();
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
            trait_gens: _,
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
            mutable: false,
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
            mutable: false,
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

    /// Zonk all bindings created from `since` onward (and IDE side-channel
    /// types) using `memo`.
    pub fn zonk_since(&mut self, since: BindId, memo: &mut crate::typ::ZonkMemo) {
        let mut updates: LPooled<Vec<(BindId, Type)>> = LPooled::take();
        for (id, b) in self.by_id.iter() {
            if *id >= since
                && let Some(z) = b.typ.zonk_with(memo)
            {
                updates.push((*id, z));
            }
        }
        for (id, z) in updates.drain(..) {
            if let Some(b) = self.by_id.get_mut(&id) {
                Arc::make_mut(b).typ = z;
            }
        }
        self.zonk_ide(memo);
    }

    pub fn zonk_binds(&mut self, ids: &[BindId], memo: &mut crate::typ::ZonkMemo) {
        for &id in ids {
            let z = self.by_id.get(&id).and_then(|b| b.typ.zonk_with(memo));
            if let Some(z) = z
                && let Some(b) = self.by_id.get_mut(&id)
            {
                Arc::make_mut(b).typ = z;
            }
        }
        self.zonk_ide(memo);
    }

    fn zonk_ide(&mut self, memo: &mut crate::typ::ZonkMemo) {
        self.with_ide(|ide| {
            for b in ide.binds.iter_mut() {
                b.typ.zonk(memo);
            }
            for f in ide.field_refs.iter_mut() {
                f.typ.zonk(memo);
            }
            for e in ide.expr_types.iter_mut() {
                e.typ.zonk(memo);
            }
            for h in ide.held.iter_mut() {
                for c in h.cells.iter_mut() {
                    c.zonk(memo);
                }
            }
        });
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
            _ => None,
        }
    }

    /// Record `binder` on `id`.
    pub fn mark_binder(&mut self, id: BindId, binder: Binder) {
        if let Some(b) = self.by_id.get_mut(&id) {
            Arc::make_mut(b).binder = Some(binder);
        }
    }

    /// Record that `id` is bound by a destructuring `let`'s pattern.
    pub fn mark_let_pattern(&mut self, id: BindId) {
        self.mark_binder(id, Binder::LetPattern);
    }

    /// Mark `id` as declared mutable (`let mut`).
    pub fn mark_mutable(&mut self, id: BindId) {
        if let Some(b) = self.by_id.get_mut(&id) {
            Arc::make_mut(b).mutable = true;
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
}
