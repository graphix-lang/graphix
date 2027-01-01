use super::{
    AbstractRep, Env, EphemeralAbstract, InputHold, InputTables, chain_levels,
    crosses_body, in_scope, scope_is_under,
};
use crate::{
    SourcePosition, TypSlice,
    expr::{ModPath, Origin, TypeDefBody},
    profile::{self, Phase},
    typ::{
        AbstractId, ResolvedRef, TVar, Type, Unguarded,
        expansive::{Blind, Expansive, through_aliases},
    },
};
use ahash::{AHashMap, AHashSet};
use anyhow::{Result, anyhow, bail};
use arcstr::ArcStr;
use compact_str::{CompactString, format_compact};
use netidx_core::path::Path;
use parking_lot::RwLock;
use poolshark::local::LPooled;
use smallvec::SmallVec;
use std::{
    fmt, iter,
    sync::{
        Weak,
        atomic::{AtomicBool, AtomicU64, Ordering},
    },
};
use triomphe::Arc;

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
    pub fn params(&self) -> &Arc<[(ArcStr, Option<Type>)]> {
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

// XCR claude for claude: [doc-drift/low] `BlockSeedGen` was put between this comment and
// `BlockTypes`, which it describes, so `BlockTypes` has no doc and `BlockSeedGen` has
// the wrong one. Move `BlockSeedGen` above the comment, with a line of its own on what
// `dirty` and `seeded` count. (callable-06)
// 2027-01-01 gemini: Moved `BlockSeedGen` above `BlockTypes` doc comment in
// `graphix-types/src/env/typedefs.rs` and added a doc comment on `BlockSeedGen`
// describing what `dirty` and `seeded` count.
/// Seeding generations for [`BlockTypes`]: `dirty` increments whenever an
/// unseeded block typedef is declared (or starts at 1 if restored with
/// unseeded entries), and `seeded` advances to the `dirty` generation last
/// confirmed completely seeded by [`Env::seed_typedef_refs`].
#[derive(Debug, Default)]
pub(super) struct BlockSeedGen {
    dirty: AtomicU64,
    seeded: AtomicU64,
}

/// The typedefs blocks declare, findable after their block
/// (`design/env_independent_typerefs.md`, Block types): a block's typedef
/// is in the lexical maps only while the block compiles, and a name
/// naming it may be looked up after. A block's scope names one source
/// occurrence, so an entry means one thing from wherever it is reached.
/// Each definition is held weakly. Global like the import tables: every
/// copy of the env, a compile task's included, shares it.
#[derive(Clone, Debug, Default)]
pub struct BlockTypes(pub(super) Arc<RwLock<BlockRegistry>>, Arc<BlockSeedGen>);

#[derive(Debug, Default)]
pub(super) struct BlockRegistry {
    by_name: AHashMap<CompactString, SmallVec<[BlockType; 1]>>,
    entries: usize,
    /// `entries` after the last sweep of dead entries.
    swept_at: usize,
    /// The loads numbered so far ([`BlockTypes::next_load`]).
    loads: u32,
    /// The loads of each dynamic module made so far, by the module's
    /// place ([`Env::load_key`]).
    pub(super) module_loads: AHashMap<CompactString, u32>,
    /// Inputs owning a body-crossing dynamic module's `module_loads` key.
    pub(super) module_load_owners:
        AHashMap<CompactString, SmallVec<[Weak<InputTables>; 1]>>,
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
        self.1.dirty.fetch_add(1, Ordering::Release);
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

    pub(super) fn next_module_load(&self, place: &str) -> u32 {
        let mut reg = self.0.write();
        let n = reg.module_loads.entry(CompactString::from(place)).or_default();
        *n += 1;
        *n
    }

    pub(super) fn own_module_load(&self, place: CompactString, input: &InputHold) {
        let mut reg = self.0.write();
        let ptr = std::sync::Arc::as_ptr(&input.0);
        let owners = reg.module_load_owners.entry(place).or_default();
        if !owners.iter().any(|w| Weak::as_ptr(w) == ptr) {
            owners.push(std::sync::Arc::downgrade(&input.0));
        }
    }

    pub(super) fn sweep_module_loads(&self) {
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
        let mut any_unseeded = false;
        for (n, e) in entries {
            any_unseeded |= !e.seeded.load(Ordering::Relaxed);
            reg.by_name.entry(n).or_default().push(e);
            reg.entries += 1;
        }
        reg.swept_at = reg.entries;
        let seed_gen = BlockSeedGen {
            dirty: AtomicU64::new(u64::from(any_unseeded)),
            seeded: AtomicU64::new(0),
        };
        Self(Arc::new(RwLock::new(reg)), Arc::new(seed_gen))
    }

    fn dirty_gen(&self) -> u64 {
        self.1.dirty.load(Ordering::Acquire)
    }

    fn seeded_gen(&self) -> u64 {
        self.1.seeded.load(Ordering::Acquire)
    }

    fn mark_seeded(&self, seed_gen: u64) {
        self.1.seeded.fetch_max(seed_gen, Ordering::Release);
    }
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
    seen: &mut crate::typ::PinnedNodeSet,
    seen_defs: &mut AHashSet<crate::typ::TypeDefId>,
    out: &mut Vec<ArcStr>,
) {
    crate::stack::ensure_sufficient(|| {
        if !seen.visit_node(t) {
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
        &mut crate::typ::PinnedNodeSet::new(),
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

fn non_contractive(name: &str) -> String {
    format!(
        "recursive type {name} refers back to itself through unions and aliases \
         alone, so it names no value; a recursive type must recurse through a \
         structural body (variant, tuple, struct, array, ...)"
    )
}

fn expansive(name: &str, param: &str) -> String {
    format!(
        "recursive type {name} grows its parameter '{param} as it recurses: '{param} \
         comes back wrapped in a constructor, so {name} unfolds to ever larger types \
         and no check over it ends; a recursive type must pass its parameters on \
         unwrapped"
    )
}

fn expansive_through(name: &str, param: &str, alias: &ModPath, why: Blind) -> String {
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
        "recursive type {name} passes its parameter '{param} back to itself through \
         {alias}, which {why}"
    )
}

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

/// A typedef's parameters with their constraints' type references
/// scoped to `scope`, where the definition is.
#[doc(hidden)]
pub fn scope_params(
    params: &[(ArcStr, Option<Type>)],
    scope: &ModPath,
) -> Arc<[(ArcStr, Option<Type>)]> {
    Arc::from_iter(
        params
            .iter()
            .map(|(name, tc)| (name.clone(), tc.as_ref().map(|t| t.scope_refs(scope)))),
    )
}

impl Env {
    #[must_use]
    pub fn deftype(
        &mut self,
        scope: &ModPath,
        name: &str,
        params: Arc<[(ArcStr, Option<Type>)]>,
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
        params: Arc<[(ArcStr, Option<Type>)]>,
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
        params: Arc<[(ArcStr, Option<Type>)]>,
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
        let (typ, rep, own_of_load) = match body {
            TypeDefBody::Alias(typ) => {
                (typ.scope_refs_params(scope).rewrite_trait_args(self)?, None, false)
            }
            TypeDefBody::Abstract(rep) => {
                let formals = TypSlice::from_iter(
                    params.iter().map(|(p, _)| Type::Param(p.clone())),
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
                    Some(r) => Some(r.scope_refs_params(scope).rewrite_trait_args(self)?),
                };
                (typ, rep, own_of_load)
            }
        };
        let params: Arc<[(ArcStr, Option<Type>)]> =
            Arc::from_iter(params.iter().map(|(p, tc)| {
                (p.clone(), tc.as_ref().map(|t| t.scope_refs_params(scope)))
            }));
        for b in params.iter().filter_map(|(_, b)| b.as_ref()) {
            b.check_bound(self)?;
        }
        let mut declared: LPooled<AHashSet<ArcStr>> = LPooled::take();
        let mut used: LPooled<AHashSet<ArcStr>> = LPooled::take();
        typ.collect_param_names(&mut used);
        for t in rep.iter().chain(params.iter().filter_map(|(_, tc)| tc.as_ref())) {
            t.collect_param_names(&mut used);
        }
        for (p, _) in params.iter() {
            if !declared.insert(p.clone()) {
                bail!("duplicate type variable '{p} in definition of {name}");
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
        for (p, _) in params.iter() {
            if !used.contains(p) {
                bail!("unused type parameter '{p} in definition of {name}")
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
        let td_def = def.clone();
        let needs_seed = !seeded.load(Ordering::Relaxed);
        let td = TypeDef { def, rep: rep.clone(), doc, seeded };
        let ide_td = self.ide.is_lsp().then(|| td.clone());
        let defs = self.lexical.typedefs.get_or_default_cow(scope.clone());
        defs.insert_cow(name.into(), td);
        if needs_seed {
            self.lexical.mark_typedefs_unseeded();
        }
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
        let mut prev_rep = None;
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
                prev_rep = Some((*id, old));
                self.abstract_reps.insert(*id, Arc::new(r));
            }
        }
        match self.typedef_shape(name, &typ, &td_def) {
            Err(e) => {
                if let Some((id, old)) = prev_rep {
                    match old {
                        Some(r) => {
                            self.abstract_reps.insert(id, r);
                        }
                        None => {
                            self.abstract_reps.remove(&id);
                        }
                    }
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
            Expansive::CyclicBound(param) => {
                bail!("recursive type {name} names itself in the bound of '{param}")
            }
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

    /// Whether `params` and `rep` declare what `old` does: the formals by
    /// position, their bounds, then the body.
    fn rep_unchanged(
        &self,
        old: &AbstractRep,
        params: &[(ArcStr, Option<Type>)],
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
        let shape = |params: &[(ArcStr, Option<Type>)], rep: &Type| {
            let mut formals: LPooled<AHashMap<ArcStr, Type>> = LPooled::take();
            let mut tvs: SmallVec<[Type; 4]> = SmallVec::with_capacity(params.len());
            for (name, _) in params.iter() {
                let tv = Type::TVar(TVar::empty_generic(name.clone()));
                formals.insert(name.clone(), tv.clone());
                tvs.push(tv);
            }
            Type::Tuple(TypSlice::from_iter(
                tvs.into_iter()
                    .chain(params.iter().filter_map(|(_, b)| {
                        b.as_ref().map(|b| b.replace_tvars(&formals))
                    }))
                    .chain([rep.replace_tvars(&formals)]),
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
        let mut seen = crate::typ::PinnedNodeSet::new();
        for t in written() {
            t.seed_refs_seen(self, &mut seen);
        }
        let mut cells = crate::typ::PinnedNodeSet::new();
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
        // CR claude for claude: [bug/medium] A child module cannot construct, read or
        // match an abstract type its parent module (or the script) declares: `use
        // super::T; T(2)` in a submodule is refused with "the definition of T is not
        // visible here". chain_levels stops at the root of the module enclosing `from`,
        // so only the declaring module itself passes. The privacy rule in
        // design/module_system.md and the book gives a private item to the defining
        // module and its descendants, for values and types alike, and the child does
        // read the parent's private values and struct types. Apply this test at every
        // ancestor scope of `from`, past module roots, which still keeps sibling blocks
        // out. Pin a child of a module with an interface and a child of a script, and
        // decide explicitly whether a dynamic module's body stays refused. probe:
        // design/review-2026-12-26/repro/c-module-child-cannot-construct-parent-abstract.sh
        // (c-module-01)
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
        let lex_seeded = self.lexical.typedefs_seeded.load(Ordering::Acquire);
        let block_gen = self.block_types.dirty_gen();
        let block_clean = block_gen == self.block_types.seeded_gen();
        if lex_seeded && block_clean {
            return;
        }
        let _profile = profile::phase(Phase::SeedTypes);
        let mut memo = crate::typ::SeedMemo::new();
        if !lex_seeded {
            let mut all_complete = true;
            for (_, defs) in self.lexical.typedefs.into_iter() {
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
                    } else {
                        all_complete = false;
                    }
                }
            }
            if all_complete {
                self.lexical.typedefs_seeded.store(true, Ordering::Release);
            }
        }
        if !block_clean {
            let mut all_complete = true;
            for (_, bt) in self.block_types.live_under(&ModPath::root()) {
                if bt.seeded.load(Ordering::Relaxed) {
                    continue;
                }
                if let Some(def) = bt.def.upgrade() {
                    if memo.visit_def(&def, self) {
                        bt.seeded.store(true, Ordering::Relaxed);
                    } else {
                        all_complete = false;
                    }
                }
            }
            if all_complete {
                self.block_types.mark_seeded(block_gen);
            }
        }
    }

    /// [`Self::seed_typedef_refs`] for the typedefs at `scope` and below:
    /// a module's own, in the module's env.
    pub fn seed_typedef_refs_under(&self, scope: &ModPath) {
        if &*scope.0 == "/" {
            return self.seed_typedef_refs();
        }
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

    /// Drop the name `name` at `scope`. An abstract type's
    /// representation stays: every compile of one source typedef
    /// registers the same one, and a live compile still constructs it.
    pub fn undeftype(&mut self, scope: &ModPath, name: &str) {
        if let Some(defs) = self.lexical.typedefs.get_mut_cow(scope)
            && defs.remove_cow(&CompactString::from(name)).is_some()
        {
            if defs.len() == 0 {
                self.lexical.typedefs.remove_cow(scope);
            }
            self.lexical.detach_typedefs_seeded();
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
            let params = Arc::from_iter(
                params
                    .filter(|p| !p.is_empty())
                    .map(|p| (ArcStr::from(p.trim_start_matches('\'')), None)),
            );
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
