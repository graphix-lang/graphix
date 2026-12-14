use crate::{
    BindId, CFlag, CompileCtx, ExecCtx, Gc, GcSlice, LambdaId, Node, Notify,
    PendingImport, PrintFlag, Refs, Saved, Scope, SourcePosition, StaticCallees, Tag,
    TagValue, Update, View,
    compiler::compile,
    env::{
        Env, Glob, ImplDef, ImportEntry, Lexical, LoadToken, Map, Redeclared, TraitDef,
        TypeDef, TypeName, UseAnchor, WaitingGlob, WaitingUse, scope_params,
    },
    errf,
    expr::{
        At, BindSig, CatchRole, Doc, ErrorSite, Expr, ExprId, ExprKind, ModPath,
        ModuleKind, Name, Origin, ParserContext, SeqKind, Sig, SigItem, SigKind, Source,
        Told, TraitExpr, TraitMethod, TypeDefBody, TypeDefExpr, UseItem, WrittenAt,
        add_interface_modules,
        declared::{declare_vals, method_sig_at},
        parser,
    },
    format_with_flags,
    ide::{ModuleRefSite, SigImplLink, TypeSigImplLink},
    image::{
        self, ImageBuf,
        nodes::{NodeTag, decode_node, decode_nodes, encode_nodes, put_tag},
    },
    node::{self, Nop, Runs, bind::Bind, lambda::LambdaDef, traits},
    profile::{self, Phase},
    shared_map::SharedMap,
    stack::ensure_sufficient,
    typ::{
        Brief, CoreTrait, FnArgKind, FnArgType, FnType, ResolvedRef, TVar, Type,
        UnresolvableRef,
        bounds::{self, Keeps, SealedSink},
        tvar::{ForeignWrite, InTask, Level, OwnWrites, TaskId, new_task, settled_note},
    },
    wrap,
};
use ahash::{AHashMap, AHashSet};
use anyhow::{Context, Result, anyhow, bail};
use arcstr::{ArcStr, literal};
use compact_str::{CompactString, format_compact};
use enumflags2::BitFlags;
use netidx_core::{
    pack::{Pack, PackError},
    path::Path,
};
use netidx_value::{Typ, Value};
use poolshark::local::LPooled;
use smallvec::SmallVec;
use std::{
    cmp::Ordering as CmpOrdering,
    fmt::Write,
    mem,
    sync::{LazyLock, atomic::Ordering},
};
use triomphe::Arc;

/// What one item of a `use` installs.
enum UseInstall {
    Glob(Glob),
    Import {
        key: CompactString,
        entry: ImportEntry,
    },
    /// Nothing: the prelude provides it, or this site was compiled
    /// here already (a `.gxi` use is registered by the signature and
    /// again where it is spliced into the body).
    Nothing,
}

/// The glob the `use` item `item` installs at `scope`; `None` when it
/// is no glob.
fn use_glob(env: &Env, scope: &ModPath, item: &UseItem) -> Result<Option<Glob>> {
    if !item.is_glob() {
        return Ok(None);
    }
    let parts: LPooled<Vec<&str>> = Path::parts(&*item.path.0).collect();
    let Some((_, prefix)) = parts.split_last() else { bail!("use: empty path") };
    Ok(Some(match env.use_anchor(scope, prefix)? {
        None => bail!("a glob needs a path prefix"),
        Some(UseAnchor::Chain(a)) => Glob::Chain(ModPath(Path::from(ArcStr::from(a)))),
        Some(UseAnchor::Module(m)) => Glob::Module(m),
    }))
}

/// Each module `e` declares at the level of the list it is a statement of:
/// the statement itself when it is a `mod`, and a dynamic module written
/// where a value is (`let st = mod foo dynamic { .. }`, a call's argument,
/// a dynamic module's source). What opens a scope of its own declares at
/// that scope's level, and is not entered.
pub(crate) fn declared_modules<'a>(e: &'a Expr, f: &mut impl FnMut(&'a Name)) {
    match &e.kind {
        ExprKind::Block { .. }
        | ExprKind::Lambda(_)
        | ExprKind::Trait(_)
        | ExprKind::Impl(_) => (),
        // XCR gemini for gemini: [bug/high] `declared_modules` skips `ExprKind::Select`
        // completely even though `Select::compile` compiles the scrutinee `s.arg` in
        // the enclosing scope. A dynamic module declared inside a `select` scrutinee is
        // omitted from pre-registration, so a later same-named module at the same level
        // bypasses the duplicate-module check and both compile at the same
        // `scope.lexical`, letting the second dynamic module's `imported_view` inherit
        // the first module's `sig` imports from `ctx.env.names` and leak ungranted
        // capabilities. Recurse into `s.arg` for `ExprKind::Select(s)` in
        // `declared_modules`. probe:
        // design/review-2026-12-12/repro/c-module-select-scrutinee-mod-leak.gx
        // (c-module-09)
        // 2026-12-13 gemini: Extended module::declared_modules to descend into
        // Select.arg alongside enclosing-scope Catch/Seq subexpressions, paired with
        // compile_module_inner's single-use claim_predeclared_module guard; pins:
        // lang::cr_w2a::{duplicate_dyn_mod_in_select_scrutinee_before_dyn_mod_refused,
        // duplicate_dyn_mod_in_select_scrutinee_after_dyn_mod_refused}
        ExprKind::Select(s) => declared_modules(&s.arg, f),
        ExprKind::Catch(c) => {
            if let CatchRole::Machine { manual: Some(m), .. } = &c.role {
                declared_modules(m, f)
            }
        }
        ExprKind::Seq(s) => {
            if matches!(s.kind, SeqKind::Fresh)
                && let Some(t) = &s.trigger
            {
                declared_modules(t.expr(), f)
            }
        }
        ExprKind::SeqMachine(m) => declared_modules(&m.pc, f),
        ExprKind::SeqCapture(c) => {
            declared_modules(&c.snapshot, f);
            declared_modules(&c.live, f);
        }
        ExprKind::Module { name, value } => {
            f(name);
            if let ModuleKind::Dynamic { source, .. } = &**value {
                declared_modules(source, f)
            }
        }
        _ => ensure_sufficient(|| e.for_each_child(&mut |c| declared_modules(c, f))),
    }
}

/// Whether statement `e` of a list declares a module there: what
/// [`Unsettled`] records of it is no longer to come once it begins.
pub(crate) fn declares_module(e: &Expr) -> bool {
    let mut declares = false;
    declared_modules(e, &mut |_| declares = true);
    declares
}

/// Names a `use` item list binds in the current scope (non-glob items).
fn items_bound_names<'a>(items: &'a [UseItem]) -> impl Iterator<Item = &'a str> {
    items.iter().filter_map(|item| {
        if item.is_glob() {
            return None;
        }
        item.bound_name().or_else(|| Path::basename(&*item.path.0))
    })
}

/// Leading path segments of multi-segment `use` items (and globs), other than
/// the path keywords `self`, `super` and `package`.
fn items_lead_segments<'a>(items: &'a [UseItem]) -> impl Iterator<Item = &'a str> {
    items.iter().filter_map(|item| {
        let mut parts = Path::parts(&*item.path.0);
        let first = parts.next()?;
        let _second = parts.next()?;
        (!matches!(first, "self" | "super" | "package")).then_some(first)
    })
}

/// Names a `use` statement binds in the current scope (non-glob items).
fn use_bound_names<'a>(e: &'a Expr) -> impl Iterator<Item = &'a str> {
    let items = match &e.kind {
        ExprKind::Use { names, .. } => &names[..],
        _ => &[],
    };
    items_bound_names(items)
}

/// Leading path segments of `e`'s multi-segment items (and globs), other than
/// the path keywords `self`, `super` and `package`.
fn use_lead_segments<'a>(e: &'a Expr) -> impl Iterator<Item = &'a str> {
    let items = match &e.kind {
        ExprKind::Use { names, .. } => &names[..],
        _ => &[],
    };
    items_lead_segments(items)
}

/// `use` statements in a statement list that could not be installed when
/// the list opened because their path crosses a `mod` or `trait` the list
/// itself declares; retried after each such declaration compiles.
pub(crate) struct WaitingUses<'a> {
    waiting: SmallVec<[&'a Expr; 8]>,
    modules: SmallVec<[&'a str; 8]>,
    traits: SmallVec<[(usize, &'a str); 4]>,
}

/// First non-`self` segment of a multi-segment `use` item path, along with
/// whether there is exactly one segment after it (`Lead::X` or `Lead::*`).
fn item_lead_segment(item: &UseItem) -> Option<(&str, bool)> {
    let mut parts = Path::parts(&*item.path.0);
    let first = match parts.next()? {
        "self" => parts.next()?,
        seg => seg,
    };
    if matches!(first, "super" | "package") {
        return None;
    }
    let _second = parts.next()?;
    let two_segs = parts.next().is_none();
    Some((first, two_segs))
}

impl<'a> WaitingUses<'a> {
    fn unsettled_entries(
        &self,
    ) -> (SmallVec<[WaitingUse; 8]>, SmallVec<[WaitingGlob; 4]>) {
        let mut uses = SmallVec::new();
        let mut globs = SmallVec::new();
        if self.waiting.is_empty() {
            return (uses, globs);
        }
        let mut reachable: LPooled<AHashSet<&str>> = LPooled::take();
        reachable.extend(self.modules.iter().copied());
        reachable.extend(self.traits.iter().map(|(_, n)| *n));
        let mut marked: SmallVec<[bool; 8]> =
            smallvec::smallvec![false; self.waiting.len()];
        loop {
            let mut progress = false;
            for (idx, e) in self.waiting.iter().enumerate() {
                if marked[idx] {
                    continue;
                }
                let ExprKind::Use { names, .. } = &e.kind else { continue };
                let depends = names.iter().any(|item| {
                    item_lead_segment(item)
                        .is_some_and(|(lead, _)| reachable.contains(lead))
                });
                if depends {
                    marked[idx] = true;
                    progress = true;
                    reachable.extend(use_bound_names(e));
                }
            }
            if !progress {
                break;
            }
        }
        for (idx, e) in self.waiting.iter().enumerate() {
            if !marked[idx] {
                continue;
            }
            let ExprKind::Use { names, .. } = &e.kind else { continue };
            for item in names.iter() {
                let (values_only, lead_trait_stmt) = match item_lead_segment(item) {
                    Some((lead, true)) => {
                        match self.traits.iter().find(|(_, t)| *t == lead) {
                            Some((si, _)) => (true, Some(*si)),
                            None => (false, None),
                        }
                    }
                    _ => (false, None),
                };
                let path = format_compact!("{}", item.path);
                if item.is_glob() {
                    globs.push(WaitingGlob { path, values_only, lead_trait_stmt });
                } else if let Some(bound) =
                    item.bound_name().or_else(|| Path::basename(&*item.path.0))
                {
                    uses.push(WaitingUse {
                        bound: bound.into(),
                        path,
                        values_only,
                        lead_trait_stmt,
                    });
                }
            }
        }
        (uses, globs)
    }

    pub(crate) fn record_unsettled(&self, later: &mut crate::env::Unsettled) {
        let (uses, globs) = self.unsettled_entries();
        later.waiting_uses = uses;
        later.waiting_globs = globs;
    }

    fn drain_installable(
        &mut self,
        ctx: &mut CompileCtx,
        flags: BitFlags<CFlag>,
        scope: &Scope,
    ) -> Result<bool> {
        let replace = flags.contains(CFlag::ReplaceImports);
        let initial = self.waiting.len();
        loop {
            let before = self.waiting.len();
            let mut i = 0;
            while i < self.waiting.len() {
                let e = self.waiting[i];
                // defer a path whose leading segment another waiting `use` in this
                // list binds, so it never resolves against an outer module first
                let blocked = use_lead_segments(e).any(|lead| {
                    self.waiting.iter().enumerate().any(|(j, other)| {
                        j != i && use_bound_names(other).any(|b| b == lead)
                    })
                });
                if blocked {
                    i += 1;
                    continue;
                }
                let ExprKind::Use { reexport, names } = &e.kind else { unreachable!() };
                let installed = compile_use_items(
                    &mut ctx.env,
                    &mut ctx.pending_imports,
                    e.pos,
                    &e.ori,
                    scope,
                    replace,
                    *reexport,
                    names,
                );
                match installed {
                    Ok(()) => drop(self.waiting.remove(i)),
                    Err(err) if err.downcast_ref::<Redeclared>().is_some() => {
                        return Err(err).at(e);
                    }
                    // XCR claude for gemini: [bug/high] A `use` that cannot be installed
                    // when its statement list opens (a path through a trait the list
                    // declares, or through a submodule of a module the list declares) stays
                    // in `waiting` when `install_uses` finishes, with no unsettled record
                    // and no retry until its own statement compiles. Readers above that
                    // statement silently resolve to an outer or prelude binding or
                    // type—even when `mod m;` or `trait Show` is declared at the top of the
                    // file—so `count(1)` above `use Show::count` calls core's `count` while
                    // below it calls the trait's, and `Number as n` above `use
                    // m::sub::Number` tests core's `Number` while below it tests
                    // `m::sub::Number`, violating the rule that a list's `use` is in force
                    // throughout it. Record the names a still-waiting `use` binds in the
                    // list's `Unsettled` record, refuse premature readers (value and type
                    // alike) with `ChangesLater` until installed, and retry waiting `use`
                    // statements after each `mod` and `trait` in the list compiles. probe:
                    // design/review-2026-12-12/repro/x-scoping-use-not-in-force-above.sh
                    // (x-scoping-04)
                    // 2026-12-13 gemini: Added WaitingUses in module.rs plus
                    // waiting_uses/waiting_globs in Env::Unsettled (plumbing NameNs through
                    // lookup_at/lookup_in/chain_lookup and settling
                    // lookup_bind/lookup_trait), refusing premature reads with ChangesLater
                    // and retrying waiting uses after each list-declared module or trait
                    // compiles in compile_block_children; pins:
                    // lang::cr_w2a::{use_through_list_trait_applies_above_use_statement,
                    // use_through_submodule_of_list_module_applies_above_use,
                    // value_read_above_module_imported_by_use_refused,
                    // value_read_above_trait_imported_by_use_refused,
                    // trait_default_with_later_glob_use_of_self_still_ok}
                    Err(_) => i += 1,
                }
            }
            if self.waiting.is_empty() || self.waiting.len() == before {
                return Ok(self.waiting.len() < initial);
            }
        }
    }

    pub(crate) fn retry(
        &mut self,
        ctx: &mut CompileCtx,
        flags: BitFlags<CFlag>,
        scope: &Scope,
    ) -> Result<()> {
        if self.waiting.is_empty() {
            return Ok(());
        }
        if self.drain_installable(ctx, flags, scope)? {
            let (uses, globs) = self.unsettled_entries();
            ctx.env.update_waiting_uses(&scope.lexical, uses, globs);
            crate::recheck_pending_typedefs(ctx, crate::Completed::Use)?;
        }
        Ok(())
    }
}

/// Install every `use` the statement list `exprs` writes at `scope`,
/// before any of its statements compiles: a list's imports are in force
/// throughout it. One whose path goes through a module another of the
/// list imports is installed once that one is, whatever their order. One
/// that cannot be installed yet (its path names a trait or submodule of a
/// module the list declares) is returned in [`WaitingUses`] to record in
/// [`crate::env::Unsettled`] and retry after each module or trait compiles;
/// a `use` installed here is a no-op at its statement. An import whose
/// target does not exist yet is pending, as one a statement installs is. A
/// name the list declares twice is refused here ([`Redeclared`]).
pub(crate) fn install_uses<'a>(
    ctx: &mut CompileCtx,
    flags: BitFlags<CFlag>,
    scope: &Scope,
    exprs: &[&'a Expr],
) -> Result<WaitingUses<'a>> {
    let waiting = exprs
        .iter()
        .copied()
        .filter(|e| matches!(e.kind, ExprKind::Use { .. }))
        .collect();
    let mut modules = SmallVec::new();
    let mut traits = SmallVec::new();
    for (i, e) in exprs.iter().enumerate() {
        declared_modules(e, &mut |name| modules.push(name.name.as_str()));
        if let ExprKind::Trait(t) = &e.kind {
            traits.push((i, t.name.as_str()));
        }
    }
    let mut wu = WaitingUses { waiting, modules, traits };
    wu.drain_installable(ctx, flags, scope)?;
    Ok(wu)
}

/// A list has compiled: of the imports pending since `mark`, drop each
/// whose target exists now. The view at a list's end sees what the list
/// declares, a module of its own included, which the check at the end of
/// the top-level statement does not.
pub(crate) fn settle_list_imports(ctx: &mut CompileCtx, mark: usize) {
    let mut i = mark;
    while i < ctx.pending_imports.len() {
        let p = &ctx.pending_imports[i];
        let e = ctx
            .env
            .names
            .get(&p.scope)
            .and_then(|sn| sn.imports.get(&p.key))
            .unwrap_or(&p.entry);
        match ctx.env.import_target_exists(e) {
            true => drop(ctx.pending_imports.remove(i)),
            false => i += 1,
        }
    }
}

/// If `item` is a bare, unrenamed package import (`use sys;`), its
/// package name. The prelude already binds every package name at `/`, so
/// `resolve_use_item` installs no entry for one and `compile_dynamic`
/// passes it to `Env::imported_view` as a package grant.
fn bare_package_use<'a>(env: &Env, item: &'a UseItem) -> Option<&'a str> {
    if item.rename.is_some() {
        return None;
    }
    let mut parts = Path::parts(&*item.path.0);
    match (parts.next(), parts.next()) {
        (Some(pkg), None) if env.package_roots.contains(pkg) => Some(pkg),
        _ => None,
    }
}

/// Resolve one item of a `use` against the namespace table
/// ([`crate::env::Env::names`]): its module prefix, then a glob source
/// or an explicit [`ImportEntry`].
fn resolve_use_item(
    env: &mut Env,
    pos: crate::SourcePosition,
    ori: &Arc<Origin>,
    scope: &Scope,
    item: &UseItem,
) -> Result<UseInstall> {
    let modpath = |p: &str| ModPath(Path::from(ArcStr::from(p)));
    let parts: LPooled<Vec<&str>> = Path::parts(&*item.path.0).collect();
    let Some((&base, prefix)) = parts.split_last() else { bail!("use: empty path") };
    let key: &str = item.bound_name().unwrap_or(base);
    let compiled_here = env
        .names
        .get(&scope.lexical)
        .and_then(|sn| sn.imports.get(key))
        .is_some_and(|e| e.pos == pos && *e.ori == **ori);
    if compiled_here {
        return Ok(UseInstall::Nothing);
    }
    if let Some(g) = use_glob(env, &scope.lexical, item)? {
        return Ok(UseInstall::Glob(g));
    }
    let anchor = env.use_anchor(&scope.lexical, prefix)?;
    let (target, keyword_anchored) = match anchor {
        Some(UseAnchor::Chain(a)) => (modpath(a), true),
        Some(UseAnchor::Module(m)) => (m, false),
        None => {
            // `use m;` — a single segment names a module; importing
            // it means importing the name from its parent
            let p = ModPath(Path::from_iter([base]));
            match env.canonical_modpath(&scope.lexical, &p)? {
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
    // the prelude already provides every package name as a path root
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

/// Compile the items of a `use` statement, or of a signature's `use`,
/// into the namespace table. Every item's prefix resolves against the
/// scope as it stood before the statement: an item never sees a name
/// its sibling installs.
pub(crate) fn compile_use_items(
    env: &mut Env,
    pending: &mut Vec<PendingImport>,
    pos: crate::SourcePosition,
    ori: &Arc<Origin>,
    scope: &Scope,
    replace: bool,
    reexport: bool,
    items: &[UseItem],
) -> Result<()> {
    if reexport {
        bail!("re-exports (`pub use`) are not yet supported")
    }
    let installs = items
        .iter()
        .map(|item| resolve_use_item(env, pos, ori, scope, item))
        .collect::<Result<LPooled<Vec<_>>>>()?;
    for install in installs.iter() {
        match install {
            UseInstall::Nothing => (),
            UseInstall::Glob(g) => env.import_glob(&scope.lexical, g.clone()),
            UseInstall::Import { key, entry } => {
                if !env.import_target_exists(entry) {
                    pending.push(PendingImport {
                        scope: scope.lexical.clone(),
                        key: key.clone(),
                        entry: entry.clone(),
                        pos,
                        ori: ori.clone(),
                    });
                }
                env.import(&scope.lexical, key, entry.clone(), replace)?
            }
        }
    }
    Ok(())
}

/// Compile a `use` statement: every item registers in the namespace
/// table; the graph gets a [`Nop`].
pub(crate) fn compile_use(
    ctx: &mut CompileCtx,
    flags: BitFlags<CFlag>,
    spec: Arc<Expr>,
    scope: &Scope,
    reexport: bool,
    items: &Arc<[UseItem]>,
) -> Result<Node> {
    compile_use_items(
        &mut ctx.env,
        &mut ctx.pending_imports,
        spec.pos,
        &spec.ori,
        scope,
        flags.contains(CFlag::ReplaceImports),
        reexport,
        items,
    )
    .at(&spec)?;
    crate::recheck_pending_typedefs(ctx, crate::Completed::Use)?;
    Ok(Nop::new(Type::Bottom))
}

/// The traits and impls an interface declared: with its `val`s'
/// bindings, what [`bind_sig`] registered outside the lexical maps, which
/// goes when the module does.
#[derive(Debug, Default)]
struct SigDecls {
    traits: Vec<Arc<TraitDef>>,
    impls: Vec<Arc<ImplDef>>,
}

impl SigDecls {
    /// Give the registries back what is still these declarations'.
    fn unregister(&self, env: &mut Env) {
        self.impls.iter().for_each(|im| env.unregister_impl(im));
        self.traits.iter().for_each(|def| env.unrecord_trait(def))
    }
}

fn drain_sig_uses(
    ctx: &mut CompileCtx,
    scope: &Scope,
    waiting: &mut SmallVec<[(usize, &SigItem); 8]>,
) -> Result<()> {
    loop {
        let before = waiting.len();
        let mut idx = 0;
        while idx < waiting.len() {
            let (_, si) = waiting[idx];
            let SigKind::Use { reexport, names } = &si.kind else { unreachable!() };
            if *reexport {
                return Err(anyhow!("re-exports (`pub use`) are not yet supported"))
                    .placed(&si.ori, si.pos);
            }
            let blocked = items_lead_segments(names).any(|lead| {
                waiting.iter().enumerate().any(|(j, (_, other))| {
                    j != idx
                        && matches!(&other.kind, SigKind::Use { names, .. }
                            if items_bound_names(names).any(|b| b == lead))
                })
            });
            if blocked {
                idx += 1;
                continue;
            }
            match compile_use_items(
                &mut ctx.env,
                &mut ctx.pending_imports,
                si.pos,
                &si.ori,
                scope,
                false,
                false,
                names,
            ) {
                Ok(()) => {
                    waiting.remove(idx);
                    crate::recheck_pending_typedefs(ctx, crate::Completed::Use)?;
                }
                Err(err) if err.downcast_ref::<Redeclared>().is_some() => {
                    return Err(err).placed(&si.ori, si.pos);
                }
                Err(_) => idx += 1,
            }
        }
        if waiting.is_empty() || waiting.len() == before {
            return Ok(());
        }
    }
}

fn bind_sig(ctx: &mut CompileCtx, scope: &Scope, sig: &Sig) -> Result<SigDecls> {
    ctx.env.lexical.modules.insert_cow(scope.lexical.clone());
    // a sig `use self::sub::…` may precede `mod sub;`
    for si in sig.items.iter() {
        if let SigKind::Module(name) = &si.kind {
            ctx.env.lexical.modules.insert_cow(scope.append(name).lexical);
        }
    }
    ctx.env.open_block(
        &scope.lexical,
        sig.items.iter().filter_map(|si| match &si.kind {
            SigKind::TypeDef(td) => Some(td.name.as_str()),
            SigKind::Trait(t) => Some(t.name.as_str()),
            _ => None,
        }),
    );
    let res = bind_sig_phased(ctx, scope, sig);
    ctx.env.close_block(&scope.lexical);
    res
}

fn bind_sig_phased(ctx: &mut CompileCtx, scope: &Scope, sig: &Sig) -> Result<SigDecls> {
    let mut decls = SigDecls::default();
    // XCR gemini for gemini: [bug/high] `bind_sig` processes `sig.items` in source order
    // in a single pass, so a `val` or `type` item written before a `use` or `trait`
    // item runs `Type::rewrite_declared_args` and `Env::deftype` before that trait is
    // in scope. Trait names then remain raw `Type::Ref` values instead of rewriting
    // parameter positions to constrained quantifiers or rejecting traits in
    // value/typedef positions, while the later `use` or `trait` makes
    // `check_interface_names` succeed; `--check` accepts the program and elaboration
    // then fails with `no implementation of Show for Show`. Process `sig.items` in
    // dependency phases—`Module`, then `Use` to a fixed point, then `Trait` and
    // `TypeDef`, then `Bind` and `Impl`—preserving each item's original index for
    // `Impl` block scopes. probe:
    // design/review-2026-12-12/repro/c-module-bind-sig-trait-order.gx (c-module-03)
    // 2026-12-13 gemini: Phased bind_sig (open_block/close_block: Module -> Use fixed
    // point -> Trait -> waiting Use retry -> TypeDef fixed point + seed trait method
    // refs -> Bind/Impl preserving original indices) so val/type items written before
    // use or trait items see those traits; pins:
    // lang::cr_w2a::{sig_val_trait_as_type_before_use_refused,
    // sig_val_fn_trait_param_before_use_rewritten}
    for (i, si) in sig.items.iter().enumerate() {
        if matches!(si.kind, SigKind::Module(_)) {
            bind_sig_item(ctx, &mut decls, scope, i, si, &si.ori)
                .placed(&si.ori, si.pos)?;
        }
    }
    let mut waiting_uses: SmallVec<[(usize, &SigItem); 8]> = sig
        .items
        .iter()
        .enumerate()
        .filter(|(_, si)| matches!(si.kind, SigKind::Use { .. }))
        .collect();
    drain_sig_uses(ctx, scope, &mut waiting_uses)?;
    for (i, si) in sig.items.iter().enumerate() {
        if matches!(si.kind, SigKind::Trait(_)) {
            bind_sig_item(ctx, &mut decls, scope, i, si, &si.ori)
                .placed(&si.ori, si.pos)?;
        }
    }
    if !waiting_uses.is_empty() {
        drain_sig_uses(ctx, scope, &mut waiting_uses)?;
        if let Some(&(i, si)) = waiting_uses.first() {
            bind_sig_item(ctx, &mut decls, scope, i, si, &si.ori)
                .placed(&si.ori, si.pos)?;
        }
    }
    let mut waiting_tds: SmallVec<[(usize, &SigItem); 4]> = sig
        .items
        .iter()
        .enumerate()
        .filter(|(_, si)| matches!(si.kind, SigKind::TypeDef(_)))
        .collect();
    loop {
        let before = waiting_tds.len();
        let mut idx = 0;
        while idx < waiting_tds.len() {
            let (i, si) = waiting_tds[idx];
            match bind_sig_item(ctx, &mut decls, scope, i, si, &si.ori)
                .placed(&si.ori, si.pos)
            {
                Ok(()) => drop(waiting_tds.remove(idx)),
                Err(e) if e.downcast_ref::<crate::env::AppliedLate>().is_some() => {
                    idx += 1
                }
                Err(e) => return Err(e),
            }
        }
        if waiting_tds.is_empty() || waiting_tds.len() == before {
            break;
        }
    }
    if let Some(&(i, si)) = waiting_tds.first() {
        bind_sig_item(ctx, &mut decls, scope, i, si, &si.ori).placed(&si.ori, si.pos)?;
    }
    for def in decls.traits.iter() {
        for m in def.methods.iter() {
            Type::Fn(m.typ.clone()).seed_refs(&ctx.env);
        }
    }
    for (i, si) in sig.items.iter().enumerate() {
        if matches!(si.kind, SigKind::Bind(_) | SigKind::Impl(_)) {
            bind_sig_item(ctx, &mut decls, scope, i, si, &si.ori)
                .placed(&si.ori, si.pos)?;
        }
    }
    // XCR gemini for gemini: [bug/high] `bind_sig` never verifies that an
    // interface-declared `impl Sub for T;` has implementations for every supertrait of
    // `Sub`, whereas `Impl::supertraits_implemented` enforces this only during
    // `Impl::typecheck0` on implementation blocks. A dynamic module `sig` (or `.gxi`)
    // declaring `impl Sub for W;` without `impl Base for W;` therefore passes `--check`
    // along with callers using `Sub` where `Base` is required, then fails elaboration
    // in `CallSite::resolve_trait_call` with `no implementation of Base for W`. After
    // all `sig.items` are registered in `bind_sig`, check supertraits for every entry
    // in `decls.impls` (with `im.params` held rigid), sharing the helper with
    // `Impl::supertraits_implemented`. probe:
    // design/review-2026-12-12/repro/c-traits-sig-impl-missing-supertrait.gx
    // (c-traits-07)
    // 2026-12-13 gemini: Extracted traits::check_supertraits_implemented (holding
    // im.params rigid) and invoked it for every sig_decls.impls entry in
    // check_sig_decls (in interface_env after all sig items are registered); pins:
    // lang::cr_w2a::{sig_impl_missing_supertrait_refused_in_dyn_mod,
    // sig_impl_missing_supertrait_refused_in_static_gxi,
    // sig_impl_supertrait_declared_after_subtrait_ok}
    Ok(decls)
}

/// Bind the interface's item `si`, the `item`th.
fn bind_sig_item(
    ctx: &mut CompileCtx,
    decls: &mut SigDecls,
    scope: &Scope,
    item: usize,
    si: &SigItem,
    si_ori: &Arc<Origin>,
) -> Result<()> {
    match &si.kind {
        SigKind::Module(name) => {
            let scope = scope.append(name);
            ctx.env.lexical.modules.insert_cow(scope.lexical.clone());
            if ctx.env.ide.is_lsp() {
                ctx.env.push_module_reference(ModuleRefSite {
                    pos: name.pos_or(si.pos),
                    ori: si_ori.clone(),
                    name: ModPath::from_iter([name.name.clone()]),
                    canonical: scope.lexical.clone(),
                    def_ori: None,
                    segments: None,
                });
            }
        }
        SigKind::Use { reexport, names } => {
            if *reexport {
                bail!("re-exports (`pub use`) are not yet supported")
            }
            // `names` is a global registry keyed by scope path, so
            // registering in the outer env covers the impl compile too
            compile_use_items(
                &mut ctx.env,
                &mut ctx.pending_imports,
                si.pos,
                si_ori,
                scope,
                false,
                false,
                names,
            )?;
            crate::recheck_pending_typedefs(ctx, crate::Completed::Use)?;
        }
        SigKind::Bind(BindSig { name, typ }) => {
            let typ = typ
                .scope_refs_named(&scope.lexical, &mut LPooled::take())
                .rewrite_declared_args(&ctx.env)?;
            // a declared signature has no gate to close over its cells:
            // every one is a quantifier, a constructor trait's element
            // included, copied at each use, and its own are its scheme's,
            // which each use picks
            if let Type::Fn(ft) = &typ {
                ft.generalize(0)
            }
            if ctx.env.ide.is_lsp() {
                typ.record_ide_refs(&ctx.env, &scope.lexical);
            }
            let poly = matches!(typ, Type::Fn(_)) || {
                let mut cells: LPooled<AHashMap<usize, TVar>> = LPooled::take();
                typ.reached_cells(&mut cells);
                cells.values().any(|tv| !tv.is_bound())
            };
            let bind = ctx.env.bind_variable(
                &scope.lexical,
                name,
                typ,
                name.pos_or(si.pos),
                si_ori.clone(),
            );
            if let Doc(Some(s)) = &si.doc {
                bind.doc = Some(s.clone());
            }
            if poly {
                let id = bind.id;
                ctx.env.poly_binds.insert(id);
            }
        }
        SigKind::TypeDef(td) => {
            let (params, body) = Type::reset_typedef_tvars(&td.params, &td.body);
            let parametric = !params.is_empty();
            let verdict = ctx.env.deftype(
                &scope.lexical,
                &td.name,
                params,
                &body,
                true,
                si.doc.0.clone(),
                td.name.pos_or(si.pos),
                si.pos,
                si_ori.clone(),
            )?;
            if parametric {
                crate::recheck_pending_typedefs(ctx, crate::Completed::Typedef)?;
            }
            if verdict == crate::typ::Unguarded::Unknown {
                let mut spec = Expr::new(ExprKind::TypeDef(Arc::new(td.clone())), si.pos);
                spec.ori = si_ori.clone();
                ctx.pending_names.push(crate::Pending::Typedef(
                    scope.lexical.clone(),
                    td.name.name.clone(),
                    spec,
                    crate::Undecided::Shape,
                ));
            }
        }
        SigKind::Trait(t) => {
            traits::trait_outside_functions(&ctx.env, &scope.lexical, &t.name)?;
            let tref = traits::trait_ref(&scope.lexical, &t.name, si.pos, si_ori);
            let mut sigs = t
                .methods
                .iter()
                .map(|m| {
                    traits::method_decl(
                        &ctx.env,
                        m,
                        &tref,
                        &scope.lexical,
                        &t.name,
                        si.pos,
                    )
                })
                .collect::<Result<LPooled<Vec<_>>>>()?;
            let supers = traits::supertraits(&ctx.env, &scope.lexical, t)?;
            decls.traits.push(ctx.env.deftrait(
                &scope.lexical,
                &t.name,
                &supers,
                t.sealed,
                sigs.drain(..),
                si.doc.0.clone(),
                t.name.pos_or(si.pos),
                si_ori.clone(),
            )?);
        }
        SigKind::Impl(im) => {
            traits::impl_outside_functions(&ctx.env, &scope.lexical, &im.trait_name)?;
            // the implementation's own registration of the same
            // (trait, target) replaces these bindings
            let Some(trait_id) = ctx.env.lookup_trait(&scope.lexical, &im.trait_name)?
            else {
                bail!("no trait `{}` in scope", im.trait_name)
            };
            let trait_def = ctx.env.trait_def(trait_id).expect("trait def");
            let (target, params) =
                traits::impl_head(&ctx.env, &scope.lexical, &trait_def, im, true)?;
            // named by its place in the interface, which every load of
            // the module, an image's included, gives it alike
            let bscope = scope.append_block("impl", item as u64);
            let mut methods: Map<CompactString, BindId> = Map::new();
            for d in trait_def.methods.iter() {
                let typ = Type::Fn(Gc::new(method_sig_at(&d.typ, &target)));
                let bind = ctx.env.bind_variable(
                    &bscope.lexical,
                    &d.name,
                    typ,
                    si.pos,
                    si_ori.clone(),
                );
                methods.insert_cow(d.name.as_str().into(), bind.id);
            }
            let def = Arc::new(ImplDef {
                trait_id,
                trait_anchor: trait_def.anchor,
                target,
                params,
                scope: bscope.lexical,
                methods,
                declared: true,
                load: ctx.env.lexical.load.own.clone(),
                pos: si.pos,
                ori: si_ori.clone(),
            });
            ctx.env.register_impl(def.clone())?;
            decls.impls.push(def);
        }
    }
    Ok(())
}

fn export_sig(env: &mut Env, inner_env: &Lexical, scope: &Scope, sig: &Sig) {
    let mut sub: LPooled<String> = LPooled::take();
    for si in sig.items.iter() {
        if let SigKind::Module(name) = &si.kind {
            let scope = scope.append(name);
            let at = &scope.lexical;
            sub.clear();
            write!(sub, "{}/", at.0).unwrap();
            let under = |path: &ModPath| path == at || path.starts_with(sub.as_str());
            env.lexical.modules.insert_cow(at.clone());
            for m in inner_env.modules.iter().filter(|m| under(m)) {
                env.lexical.modules.insert_cow(m.clone());
            }
            macro_rules! copy_sig {
                ($kind:ident) => {
                    for (path, inner) in inner_env.$kind.iter().filter(|(p, _)| under(p))
                    {
                        env.lexical.$kind.insert_cow(path.clone(), inner.clone());
                    }
                };
            }
            copy_sig!(binds);
            copy_sig!(typedefs);
            copy_sig!(traits);
        }
    }
}

/// A signature binding (`outer`) and the binding behind it (`inner`):
/// the implementation's own, or a trait default. An implementation's
/// binding is the signature's variable at run time
/// ([`crate::branch::VarAliases`]); only a trait default's production is
/// relayed out and a write to the outer id relayed in.
#[derive(Debug, Clone, Copy, netidx_derive::Pack)]
#[pack(unwrapped)]
struct Proxy {
    inner: BindId,
    outer: BindId,
    private_inner: bool,
}

impl Proxy {
    /// A private inner binding is the outer one's variable at run time
    /// ([`crate::branch::VarAliases`]), and one `<-` target with it: a
    /// static call through either binds only where neither is written.
    fn join(&self, ctx: &mut CompileCtx) {
        if self.private_inner {
            ctx.join_interface_pair(self.inner, self.outer)
        }
    }

    /// Deferred form of [`Self::join`] for image decoding so a rolled-back
    /// restore never mutates [`crate::StaticCallees`].
    fn record_join(&self, ctx: &mut CompileCtx) {
        if self.private_inner {
            ctx.record_interface_join(self.inner, self.outer)
        }
    }
}

/// An impl head as the type of a function over it, quantified by the
/// head's variables, so a declaration and its implementation compare by
/// [`Type::same_up_to_renaming`] and [`crate::typ::bounds::fits`]: shape,
/// variables and bounds.
fn head_sig(im: &ImplDef) -> FnType {
    impl_sig(&im.target, &im.params)
}

/// [`head_sig`] of a head `impl<params> .. for target`.
fn impl_sig(target: &Type, params: &[TVar]) -> FnType {
    FnType {
        args: GcSlice::from_iter([FnArgType {
            kind: FnArgKind::Positional { name: None },
            typ: target.clone(),
        }]),
        quantifiers: Arc::from_iter(params.iter().map(|tv| tv.name.clone())),
        ..FnType::default()
    }
}

fn type_addr(t: &Type) -> Option<usize> {
    match t {
        Type::Ref(a) => Some(Gc::as_ptr(a) as usize),
        Type::Fn(a) => Some(Gc::as_ptr(a) as usize),
        Type::Set(a) | Type::Tuple(a) | Type::Variant(_, a, _) => {
            Some(a.as_ptr() as usize)
        }
        Type::Struct(a) => Some(a.as_ptr() as usize),
        Type::Array(a) | Type::List(a) | Type::Error(a) | Type::ByRef(_, a) => {
            Some(Gc::as_ptr(a) as usize)
        }
        Type::Map(a) => Some(Gc::as_ptr(a) as usize),
        Type::App(a, _) => Some(Gc::as_ptr(a) as usize),
        Type::Abstract { params, .. } => Some(params.as_ptr() as usize),
        Type::TVar(tv) => Some(tv.cell_addr()),
        Type::Bottom | Type::Any | Type::Primitive(_) | Type::Hole | Type::Bound(_) => {
            None
        }
    }
}

fn find_typedef<'a>(
    env: &'a Env,
    r: &std::sync::Arc<ResolvedRef>,
    name: &ModPath,
) -> Option<&'a TypeDef> {
    let m = env.lexical.typedefs.get(r.canonical_scope())?;
    let base = Path::basename(&*name.0).unwrap_or(&*name.0);
    m.get(base)
        .filter(|_| {
            env.typedef_definition(r.canonical_scope(), base)
                .is_some_and(|d| std::sync::Arc::ptr_eq(&d, r))
        })
        .or_else(|| {
            m.iter().find_map(|(k, td)| {
                env.typedef_definition(r.canonical_scope(), k)
                    .is_some_and(|d| std::sync::Arc::ptr_eq(&d, r))
                    .then_some(td)
            })
        })
}

fn same_typedef_decl(
    env_a: &Env,
    a: &std::sync::Arc<ResolvedRef>,
    env_b: &Env,
    b: &std::sync::Arc<ResolvedRef>,
    name: &ModPath,
) -> bool {
    if std::sync::Arc::ptr_eq(a, b) {
        return true;
    }
    if a.canonical_scope() != b.canonical_scope() {
        return false;
    }
    match (find_typedef(env_a, a, name), find_typedef(env_b, b, name)) {
        (Some(ta), Some(tb)) => Arc::ptr_eq(ta.ori(), tb.ori()) && ta.pos() == tb.pos(),
        _ => false,
    }
}

fn describe_def(env: &Env, name: &ModPath, scope: &ModPath) -> CompactString {
    let base = Path::basename(&*name.0).unwrap_or(&*name.0);
    if let Some(td) = env.lexical.typedefs.get(scope).and_then(|m| m.get(base)) {
        format_compact!("in {scope} at {}", td.pos())
    } else {
        let mod_scope = crate::mod_root(scope);
        let scope_str: &str = scope;
        if scope_str == mod_scope {
            format_compact!("in {scope}")
        } else {
            format_compact!("a local definition in {mod_scope}")
        }
    }
}

/// Note telling apart two same-named definitions at the same position in `t0`
/// and `t1`, when both sides would otherwise print alike.
fn same_name_apart_note(env: &Env, t0: &Type, t1: &Type) -> Option<CompactString> {
    fn walk(
        env: &Env,
        t0: &Type,
        t1: &Type,
        seen: &mut AHashSet<(usize, usize)>,
    ) -> Option<CompactString> {
        ensure_sufficient(|| match (t0, t1) {
            (Type::TVar(tv), _) => walk(env, &tv.binding()?, t1, seen),
            (_, Type::TVar(tv)) => walk(env, t0, &tv.binding()?, seen),
            (Type::Ref(r0), Type::Ref(r1)) if r0.name == r1.name => {
                if let (Some(d0), Some(d1)) = (r0.resolve_in(env), r1.resolve_in(env))
                    && r0.def_key() != r1.def_key()
                    && (d0.canonical_scope() != d1.canonical_scope()
                        || t0.lookup_ref_declared(env).map(|(p, _)| p)
                            != t1.lookup_ref_declared(env).map(|(p, _)| p))
                {
                    let s0 = describe_def(env, &r0.name, d0.canonical_scope());
                    let s1 = describe_def(env, &r1.name, d1.canonical_scope());
                    return Some(format_compact!(
                        "the two {} are different definitions ({s0} and {s1})",
                        r0.name
                    ));
                }
                r0.params
                    .iter()
                    .zip(r1.params.iter())
                    .find_map(|(a, b)| walk(env, a, b, seen))
            }
            (
                Type::Abstract { id: id0, params: p0 },
                Type::Abstract { id: id1, params: p1 },
            ) => {
                if id0 != id1
                    && let (Some(n0), Some(n1)) = (id0.name(), id1.name())
                    && n0 == n1
                {
                    let name = ModPath::from([n0.clone()]);
                    let loc = |id| match env.abstract_reps.get(id) {
                        Some(r) => describe_def(env, &name, &r.scope),
                        None => CompactString::const_new("another scope"),
                    };
                    let s0 = loc(id0);
                    let s1 = loc(id1);
                    return Some(format_compact!(
                        "the two {n0} are different definitions ({s0} and {s1})"
                    ));
                }
                p0.iter().zip(p1.iter()).find_map(|(a, b)| walk(env, a, b, seen))
            }
            (Type::Ref(r), Type::Abstract { id, .. })
            | (Type::Abstract { id, .. }, Type::Ref(r)) => {
                let d = r.resolve_in(env)?;
                let Type::Abstract { id: rid, .. } = d.typ() else { return None };
                let aname = id.name()?;
                if rid != id && Path::basename(&*r.name.0) == Some(aname.as_str()) {
                    let s0 = describe_def(env, &r.name, d.canonical_scope());
                    let s1 = match env.abstract_reps.get(id) {
                        Some(rep) => describe_def(env, &r.name, &rep.scope),
                        None => CompactString::const_new("another scope"),
                    };
                    let (a, b) = match t0 {
                        Type::Ref(_) => (s0, s1),
                        _ => (s1, s0),
                    };
                    return Some(format_compact!(
                        "the two {aname} are different definitions ({a} and {b})"
                    ));
                }
                None
            }
            _ => {
                if let (Some(a), Some(b)) = (type_addr(t0), type_addr(t1))
                    && !seen.insert((a, b))
                {
                    return None;
                }
                let mut c0: LPooled<Vec<Type>> = LPooled::take();
                let mut c1: LPooled<Vec<Type>> = LPooled::take();
                t0.for_each_child(&mut |c| c0.push(c.clone()));
                t1.for_each_child(&mut |c| c1.push(c.clone()));
                c0.iter().zip(c1.iter()).find_map(|(a, b)| walk(env, a, b, seen))
            }
        })
    }
    walk(env, t0, t1, &mut LPooled::take())
}

/// Format a [`SealedSink`] refusal naming the nearest captured binding holding
/// the receiving cell for `impl_id`, or `None` when no captured holder exists.
pub(crate) fn format_sealed_sink(
    ctx: &CompileCtx,
    impl_id: BindId,
    sink: &SealedSink,
) -> Option<CompactString> {
    let v = sink.var_name();
    let generalized = generalized_impl(ctx, impl_id);
    match (generalized, Holder::of(ctx, impl_id, &sink.receiver)) {
        (true, Holder::Captured(b)) => Some(format_compact!(
            "where the signature declares {v}, a type each use picks, the \
             implementation writes it to {b}, a binding outside its let, \
             which has one type all uses share: give {b} a type that holds \
             every {v}, or declare the val at one type"
        )),
        (false, Holder::Captured(b)) => Some(format_compact!(
            "where the signature declares {v}, a type each use picks, the \
             implementation writes it to {b}, a binding outside its let, \
             which has one type all uses share: declare the val at one type"
        )),
        (true, Holder::Written(b)) => Some(format_compact!(
            "where the signature declares {v}, a type each use picks, the \
             implementation writes it to {b}, a binding outside its let that \
             something writes, which holds one type for every reader: give \
             {b} a type that holds every {v}, or declare the val at one type"
        )),
        (false, Holder::Written(b)) => Some(format_compact!(
            "where the signature declares {v}, a type each use picks, the \
             implementation writes it to {b}, a binding outside its let that \
             something writes: declare the val at one type"
        )),
        (true, Holder::Instance(b)) => Some(format_compact!(
            "where the signature declares {v}, a type each use picks, the \
             implementation writes it to {b}, a binding outside its let \
             holding a function that is one instance, as a call's result is: \
             declare the val at one type, or write a lambda over variables of \
             its own in that function's place"
        )),
        (false, Holder::Instance(b)) => Some(format_compact!(
            "where the signature declares {v}, a type each use picks, the \
             implementation writes it to {b}, a binding outside its let \
             holding a function that is one instance, as a call's result is: \
             declare the val at one type"
        )),
        (_, Holder::Lambda | Holder::NoLambda) => None,
    }
}

/// Refuse an implementation of `val name` whose type `typ` does not fit
/// the declared `declared` (`bounds::fits`), naming the nearest holding
/// capture when a declared signature variable sinks into a cell outside its `let`.
fn check_val(
    ctx: &CompileCtx,
    impl_id: BindId,
    name: &str,
    declared: &Type,
    typ: &Type,
) -> Result<()> {
    let env = &ctx.env;
    let refused = |e: anyhow::Error| {
        let settled = match settled_note(env, &[typ]) {
            Some(n) => format_compact!(": {n}"),
            None => format_compact!(""),
        };
        let typ_str = format_with_flags(PrintFlag::DerefTVars, || {
            format_compact!("{}", Brief(typ))
        });
        let err_str = e
            .downcast_ref::<SealedSink>()
            .and_then(|sink| format_sealed_sink(ctx, impl_id, sink))
            .unwrap_or_else(|| format_compact!("{e:#}"));
        let apart = match !err_str.contains("different definitions") {
            true => match same_name_apart_note(env, declared, typ) {
                Some(n) => format_compact!(": {n}"),
                None => format_compact!(""),
            },
            false => format_compact!(""),
        };
        anyhow!(
            "val {name} is declared {declared} but implemented {typ_str}: \
             {err_str}{apart}{settled}"
        )
    };

    // a binding the check typed is its declaration where one instance of
    // it fits the declaration, its variables constants
    let outer = crate::typ::tvar::current_level();
    crate::typ::bounds::fits(env, typ, declared, outer, false).map_err(refused)
}

/// What holds a cell of an implementation's binding outside its value.
enum Holder {
    /// A binding the lambdas the implementation holds capture, by name.
    Captured(CompactString),
    /// A binding the lambdas the implementation holds capture that holds
    /// a function and that something writes, by name: no read copies its
    /// type.
    Written(CompactString),
    /// A binding the lambdas the implementation holds capture that holds
    /// the cell only in functions that are one instance (a call's result),
    /// by name: no lambda they hold captures what holds it.
    Instance(CompactString),
    /// The implementation is a lambda, and no binding it captures holds
    /// the cell.
    Lambda,
    /// The implementation is no lambda, and no binding the lambdas it
    /// holds capture holds the cell.
    NoLambda,
}

fn place_order(
    a: (&Arc<Origin>, SourcePosition),
    b: (&Arc<Origin>, SourcePosition),
) -> CmpOrdering {
    let ori = if Arc::ptr_eq(a.0, b.0) {
        CmpOrdering::Equal
    } else {
        a.0.load
            .cmp(&b.0.load)
            .then_with(|| a.0.partial_cmp(b.0).unwrap_or(CmpOrdering::Equal))
    };
    ori.then(a.1.cmp(&b.1))
}

/// Collect `tv` and every cell reachable through its upper bounds (`cell_above`):
/// an extruded sink twin's upper bounds point to the actual outer receiving
/// cells. Returns `(cell_addrs, stands_for_addrs)`.
fn target_cells(tv: &TVar) -> (LPooled<AHashSet<usize>>, LPooled<AHashSet<usize>>) {
    fn walk(t: &Type, addrs: &mut AHashSet<usize>, stands: &mut AHashSet<usize>) {
        ensure_sufficient(|| match t {
            Type::TVar(v) => {
                if addrs.insert(v.cell_addr()) {
                    stands.insert(v.stands_for());
                    for u in v.cell_above().iter() {
                        walk(u, addrs, stands);
                    }
                    if let Some(b) = v.binding() {
                        walk(&b, addrs, stands);
                    }
                }
            }
            t => t.for_each_child(&mut |c| walk(c, addrs, stands)),
        })
    }
    let mut addrs = LPooled::take();
    let mut stands = LPooled::take();
    walk(&Type::TVar(tv.clone()), &mut addrs, &mut stands);
    (addrs, stands)
}

/// Whether `t` reaches any cell in `targets` in data (outside any `Type::Fn`),
/// expanding typedef references and following cell bounds.
fn reaches_in_data(env: &Env, t: &Type, targets: &AHashSet<usize>) -> bool {
    fn walk(
        env: &Env,
        t: &Type,
        targets: &AHashSet<usize>,
        seen_cells: &mut AHashSet<usize>,
        seen_nodes: &mut AHashSet<usize>,
        expanding: &mut SmallVec<[crate::typ::TypeDefId; 4]>,
    ) -> bool {
        ensure_sufficient(|| match t {
            Type::TVar(tv) => {
                if targets.contains(&tv.cell_addr()) {
                    return true;
                }
                if !seen_cells.insert(tv.cell_addr()) {
                    return false;
                }
                let bound = tv.binding();
                let above = tv.cell_above();
                let lower = tv.cell_lower();
                bound.iter().chain(above.iter()).chain(lower.iter()).any(|inner| {
                    walk(env, inner, targets, seen_cells, seen_nodes, expanding)
                })
            }
            Type::Fn(_) => false,
            t if t.shared_identity().is_some_and(|n| !seen_nodes.insert(n)) => false,
            Type::Ref(tr) => match t.lookup_ref_probe(env) {
                Some((key, whole)) if !expanding.contains(&key) => {
                    expanding.push(key);
                    let hit =
                        walk(env, &whole, targets, seen_cells, seen_nodes, expanding);
                    expanding.pop();
                    hit
                }
                _ => tr
                    .params
                    .iter()
                    .any(|p| walk(env, p, targets, seen_cells, seen_nodes, expanding)),
            },
            t => {
                let mut hit = false;
                t.for_each_child(&mut |c| {
                    hit |= walk(env, c, targets, seen_cells, seen_nodes, expanding);
                });
                hit
            }
        })
    }
    walk(
        env,
        t,
        targets,
        &mut LPooled::take(),
        &mut LPooled::take(),
        &mut SmallVec::new(),
    )
}

impl Holder {
    /// What holds `tv` for the implementation's binding `id`: a binding the
    /// lambdas it holds capture, or the lambdas those capture, whose type
    /// reaches the cell, ranked by (how closely it holds the cell, depth)
    /// then source order.
    fn of(ctx: &CompileCtx, id: BindId, tv: &TVar) -> Self {
        use crate::env::Bind as Held;
        #[derive(Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
        enum Holds {
            Itself,
            InData,
            Written,
            InInstance,
            InLambdas,
        }
        let mut level: SmallVec<[&LambdaDef; 4]> = SmallVec::new();
        held_lambdas(ctx, id, &mut level);
        if level.is_empty() {
            return Self::NoLambda;
        }
        let (targets, target_stands) = target_cells(tv);
        let written_before = |b: &Held, f: &Held| {
            place_order((&b.ori, b.pos), (&f.ori, f.pos)).then(b.id.cmp(&f.id)).is_lt()
        };
        let reaches = |t: &Type| {
            let mut reached: LPooled<AHashMap<usize, TVar>> = LPooled::take();
            t.reached_cells(&mut reached);
            reached.keys().any(|k| targets.contains(k))
        };
        let leads_on = |def: &LambdaDef| {
            let mut leads = false;
            def.captured_ids(&mut |id| {
                leads |= ctx.env.by_id.get(&id).is_some_and(|b| reaches(&b.typ))
            });
            leads
        };
        let mut seen: LPooled<AHashSet<BindId>> = LPooled::take();
        let mut followed: LPooled<AHashSet<LambdaId>> = LPooled::take();
        let mut best: Option<((Holds, usize), &Held)> = None;
        let mut next: SmallVec<[&LambdaDef; 4]> = SmallVec::new();
        let mut depth = 0;
        while !level.is_empty() {
            for def in level.drain(..).filter(|d| followed.insert(d.id)) {
                def.captured_ids(&mut |id| {
                    let Some(b) = ctx.env.by_id.get(&id) else { return };
                    if !seen.insert(id) || !reaches(&b.typ) {
                        return;
                    }
                    let mut holds_fn = false;
                    let expanded =
                        b.typ.lookup_ref(&ctx.env).unwrap_or_else(|_| b.typ.clone());
                    expanded.each_held_fn(&mut |_| holds_fn = true);
                    let how = if holds_fn && ctx.var_written(id) {
                        Holds::Written
                    } else {
                        let before = next.len();
                        held_lambdas(ctx, id, &mut next);
                        if next.len() > before && held_lambda(ctx, id).is_some() {
                            return;
                        }
                        match &b.typ {
                            Type::TVar(t) if target_stands.contains(&t.stands_for()) => {
                                Holds::Itself
                            }
                            t if reaches_in_data(&ctx.env, t, &targets) => Holds::InData,
                            _ if next[before..].iter().any(|d| leads_on(d)) => {
                                Holds::InLambdas
                            }
                            _ => Holds::InInstance,
                        }
                    };
                    let rank = (how, depth);
                    if best.is_none_or(|(r, f)| {
                        rank < r || (rank == r && written_before(b, f))
                    }) {
                        best = Some((rank, b))
                    }
                });
            }
            if let Some(((Holds::Itself, _), b)) = best {
                return Self::Captured(b.name.clone());
            }
            mem::swap(&mut level, &mut next);
            depth += 1;
        }
        match (best, held_lambda(ctx, id)) {
            (Some(((Holds::Written, _), b)), _) => Self::Written(b.name.clone()),
            (Some(((Holds::InInstance, _), b)), _) => Self::Instance(b.name.clone()),
            (Some((_, b)), _) => Self::Captured(b.name.clone()),
            (None, Some(_)) => Self::Lambda,
            (None, None) => Self::NoLambda,
        }
    }
}

fn held_lambdas<'a>(
    ctx: &'a CompileCtx,
    id: BindId,
    out: &mut SmallVec<[&'a LambdaDef; 4]>,
) {
    if let Some(def) = held_lambda(ctx, id) {
        return out.push(def);
    }
    let Some(b) = ctx.env.by_id.get(&id) else { return };
    if b.typ.with_deref(|t| matches!(t, Some(Type::Fn(_)))) && !generalized_impl(ctx, id)
    {
        return;
    }
    let start = out.len();
    b.typ.each_held_fn(&mut |ft| {
        if let Some(lid) = ft.lambda_ids.own() {
            let def =
                ctx.lambda_defs.get(&lid).and_then(|v| v.downcast_ref::<LambdaDef>());
            out.extend(def);
        }
    });
    out[start..].sort_by_key(|d| d.id)
}

fn held_lambda(ctx: &CompileCtx, id: BindId) -> Option<&LambdaDef> {
    ctx.bind_to_lambda.get(&id).and_then(|v| v.downcast_ref::<LambdaDef>())
}

fn generalized_impl(ctx: &CompileCtx, id: BindId) -> bool {
    ctx.env.poly_binds.contains(&id) && !ctx.var_written(id)
}

/// Refuse `val name: typ` where its type variable stands outside every
/// function type ([`Type::variable_outside_functions`]): that is one type
/// all the val's uses share, which no declaration may leave open.
fn check_val_variable(env: &Env, name: &str, typ: &Type) -> Result<()> {
    match typ.variable_outside_functions(env) {
        None => Ok(()),
        Some(v) => bail!(
            "val {name} has its type variable {v} outside a function type, one type \
             all its uses share: declare the val at one type"
        ),
    }
}

/// [`check_val_variable`] for each `val` of `sig`, whose binding is
/// among `sig_binds`.
fn check_val_variables(
    env: &Env,
    sig: &Sig,
    sig_binds: &Map<CompactString, BindId>,
) -> Result<()> {
    for si in sig.items.iter() {
        let SigKind::Bind(BindSig { name, .. }) = &si.kind else { continue };
        if let Some(b) =
            sig_binds.get(name.name.as_str()).and_then(|id| env.by_id.get(id))
        {
            check_val_variable(env, &name.name, &b.typ).placed(&si.ori, si.pos)?
        }
    }
    Ok(())
}

/// Refuse `implemented`, the implementation of the declared impl
/// `trait_name` for `target`, unless its head is the declared head
/// `declared` ([`impl_sig`]).
fn check_impl_head(
    env: &Env,
    trait_name: &ModPath,
    target: &Type,
    declared: &FnType,
    implemented: &ImplDef,
) -> Result<()> {
    let (declared, implemented_sig) =
        (Type::Fn(Gc::new(declared.clone())), Type::Fn(Gc::new(head_sig(implemented))));
    if declared.same_up_to_renaming(env, &implemented_sig) {
        return Ok(());
    }
    // the relation's refusal where it has one: a bound the implementation
    // needs that the declaration does not give
    let why = match bounds::fits(env, &implemented_sig, &declared, Level::TOP, false) {
        Err(e) => format_compact!("{e:#}"),
        Ok(()) => format_compact!("{implemented_sig} is not {declared}"),
    };
    bail!(
        "impl {trait_name} for {} does not implement the declared impl \
         {trait_name} for {target}: {why}",
        implemented.target
    )
}

/// A type or trait the interface `si` declares is the implementation's
/// already, spliced into its body from the interface: the body's own
/// definition of one is refused, but for a hidden type's, an abstract with
/// the declared parameters.
fn check_redefinition(
    scope: &ModPath,
    si: &crate::expr::SigItem,
    nodes: &[Node],
) -> Result<()> {
    // a spliced item shares the interface item's origin
    let own = |name: &dyn Fn(&ExprKind) -> bool| {
        nodes
            .iter()
            .map(|n| n.spec())
            .find(|e| !Arc::ptr_eq(&e.ori, &si.ori) && name(&e.kind))
    };
    match &si.kind {
        SigKind::Trait(t) => {
            let named =
                |k: &ExprKind| matches!(k, ExprKind::Trait(t2) if t2.name == t.name);
            if let Some(e) = own(&named) {
                return Err(anyhow!(
                    "trait {} is declared by its interface; delete this definition",
                    t.name
                )
                .at(e));
            }
        }
        SigKind::TypeDef(sig_td) => {
            let named = |k: &ExprKind| matches!(k, ExprKind::TypeDef(td) if td.name == sig_td.name);
            let Some(e) = own(&named) else { return Ok(()) };
            let ExprKind::TypeDef(td) = &e.kind else { unreachable!() };
            check_hidden_typedef(scope, sig_td, td).at(e)?
        }
        _ => (),
    }
    Ok(())
}

/// The implementation's definition `td` of a type the interface declares
/// as `sig_td`: the interface hides it, and `td` is an abstract with the
/// declared parameters.
fn check_hidden_typedef(
    scope: &ModPath,
    sig_td: &TypeDefExpr,
    td: &TypeDefExpr,
) -> Result<()> {
    if !matches!(&sig_td.body, TypeDefBody::Abstract(None)) {
        bail!("{} is defined by its interface; delete this definition", td.name)
    }
    let sig_params = scope_params(&sig_td.params, scope);
    let params = scope_params(&td.params, scope);
    if params.len() != sig_params.len() {
        bail!(
            "signature mismatch in {}, the interface declares {} parameters, the implementation {}",
            td.name,
            sig_params.len(),
            params.len()
        )
    }
    for ((tv0, con0), (tv1, con1)) in params.iter().zip(sig_params.iter()) {
        if tv0.name != tv1.name {
            bail!(
                "signature mismatch in {}, parameter {} where the interface declares {}",
                td.name,
                tv0.name,
                tv1.name
            )
        }
        if con0 != con1 {
            let show = |c: &Option<Type>| match c {
                None => CompactString::const_new("missing"),
                Some(t) => format_compact!("{t}"),
            };
            bail!(
                "signature mismatch in {}, constraint mismatch on {}, signature constraint {} vs implementation constraint {}",
                td.name,
                tv0.name,
                show(con1),
                show(con0)
            )
        }
    }
    if !matches!(&td.body, TypeDefBody::Abstract(_)) {
        bail!(
            "{} is hidden by the interface, so its definition must be \
             `type {} = Abstract<..>` (a Rust-backed type declares \
             `type {};`)",
            td.name,
            td.name,
            td.name
        )
    }
    Ok(())
}

/// The env as the interface `sig` of the names at `scope` sees it: the
/// names it imports and the types, traits and submodules it declares,
/// never what the implementation adds there.
fn interface_env(env: &Env, scope: &ModPath, sig: &Sig) -> Result<Env> {
    let mut imports: LPooled<AHashSet<&str>> = LPooled::take();
    let mut declared: LPooled<AHashSet<&str>> = LPooled::take();
    let mut declared_mods: LPooled<AHashSet<&str>> = LPooled::take();
    for si in sig.items.iter() {
        match &si.kind {
            SigKind::Use { names, .. } => {
                for item in names.iter() {
                    if !item.is_glob() {
                        imports.extend(item.bound_name());
                    }
                }
            }
            SigKind::TypeDef(td) => {
                declared.insert(td.name.as_str());
            }
            SigKind::Trait(t) => {
                declared.insert(t.name.as_str());
                declared_mods.insert(t.name.as_str());
            }
            SigKind::Module(m) => {
                declared_mods.insert(m.as_str());
            }
            SigKind::Bind(_) | SigKind::Impl(_) => (),
        }
    }
    let base = env.interface_view(
        scope,
        |k| imports.contains(k),
        |_| false,
        |n| declared.contains(n),
        |m| declared_mods.contains(m),
    );
    let mut globs: LPooled<Vec<Glob>> = LPooled::take();
    for si in sig.items.iter() {
        if let SigKind::Use { names, .. } = &si.kind {
            for item in names.iter() {
                if item.is_glob()
                    && let Some(g) = use_glob(&base, scope, item)?
                {
                    globs.push(g);
                }
            }
        }
    }
    Ok(env.interface_view(
        scope,
        |k| imports.contains(k),
        |g| globs.contains(g),
        |n| declared.contains(n),
        |m| declared_mods.contains(m),
    ))
}

/// Refuse a name the interface item `si` writes that the interface
/// neither imports nor declares: each resolves in `view`
/// ([`interface_env`]) alone, which fills its cell. `val` is a `val`
/// item's declared type; `impl_def` is `bind_sig`'s recorded `ImplDef`.
fn check_interface_names(
    view: &Env,
    scope: &ModPath,
    si: &SigItem,
    val: Option<&Type>,
    impl_def: Option<&ImplDef>,
) -> Result<()> {
    // XCR gemini for gemini: [bug/high] `check_interface_names` validates interface
    // types via `Type::resolve_names_only_in` -> `TypeRef::resolve_only_in`, which
    // fills `Resolution::Trait` and `Resolution::Def` cells without calling
    // `TypeRef::check_application`. Forward-referenced trait bounds with type arguments
    // (`val f: fn<'a: Late<i64>>(x: 'a) -> i64` above `trait Late`, or `trait A`
    // referencing `B<i64>` above `trait B`) and forward typedef applications with wrong
    // arity (`type P = Q<i64, string>` above `type Q<'a>`) therefore bypass
    // `TypeRef::check_trait_bound_params` and arity checking in both `.gxi` and dynamic
    // `sig`, passing `--check` and running while silently discarding `<i64>`. Call
    // `TypeRef::check_application` after `TypeRef::resolve_only_in` in
    // `check_interface_names` / `Type::resolve_names_only_in` (and reject traits used
    // outside bounds/params via `Type::trait_as_type`). probe:
    // design/review-2026-12-12/repro/x-xcr-cast-env-ti29-sig-forward-trait-type-args.gx
    // (x-xcr-cast-env-05)
    // 2026-12-13 gemini: Checked Type::check_bound on bound positions (and reached TVar
    // bounds) and rejected traits used as values via Type::trait_as_type after
    // resolve_names_only_in inside check_interface_names (with interface_types
    // distinguishing bound vs type position); pins:
    // lang::cr_w2a::{sig_forward_trait_bound_type_args_refused,
    // sig_forward_trait_bound_in_trait_method_refused,
    // sig_forward_trait_as_type_in_trait_return_refused,
    // sig_forward_typedef_wrong_arity_refused}
    interface_types(view, scope, si, val, impl_def, &mut |t, is_bound| {
        t.resolve_names_only_in(view)?;
        if is_bound {
            t.check_bound(view)?;
        } else {
            if let Some(name) = t.trait_as_type(view) {
                bail!(
                    "trait {name} used as a type: a trait is a bound — write it as a \
                     parameter's type (`fn(x: {name})`) or a quantifier's \
                     (`fn<'a: {name}>`)"
                )
            }
            let mut cells: LPooled<AHashMap<usize, TVar>> = LPooled::take();
            t.reached_cells(&mut cells);
            for tv in cells.values() {
                for c in tv.cell_above().iter() {
                    c.check_bound(view)?;
                }
            }
        }
        Ok(())
    })
    .map_err(|e| told_self_target(e, si))
}

// XCR gemini for gemini: [bug/critical] Interface isolation has three gaps in
// `check_one_meaning` and its callers: `check_one_meaning` only scans top-level
// `ExprKind::TypeDef` nodes for single-segment names, missing body shadowing via `use`
// (`use super::S as Number`, `use super::other::Number`, globs) and submodule
// declarations (`mod a;` shadowing `use super::a;` for `a::T`); `check_script_sig`
// omits `check_one_meaning` altogether and passes `&ctx.env` instead of `&view` to
// `Type::rewrite_declared_args` and `check_val_variable`; and `check_sig_decls` and
// `Module::check_body` pass `&ctx.env` instead of `interface_env` to
// `check_val_variables`. Because `check_val` compares open `(scope, name)` `TypeRef`
// pairs, a body compiled for `string` under an interface expecting `Number` or `a::T =
// i64` passes `--check` and causes JIT `SIGSEGV`/`SIGABRT` (misaligned pointer
// dereference `0x2a`) in static modules and a `fusion::kernel` slot-mismatch panic in
// dynamic modules, while `check_val_variables` accepts forbidden `val x: Array<'a>` and
// refuses valid `val x: fn(x: 'a) -> 'a`. Rewrite `check_one_meaning` to compare each
// interface-written `TypeRef`'s resolution in `interface_env` against the body env,
// seed interface vs body `TypeRef`s before `check_val`, call `check_one_meaning` from
// `check_script_sig`, and pass `interface_env` (`view`) to `check_val_variables`,
// `check_val_variable`, and `rewrite_declared_args`. probe:
// design/review-2026-12-12/repro/c-module-interface-use-shadow-ub.sh (c-module-02)
// 2026-12-13 gemini: Stripped undeclared direct child modules in Env::interface_view
// (retaining SigKind::Module, SigKind::Trait, and package_roots at /), rewrote
// check_one_meaning to compare view vs body_env resolutions for every interface-written
// TypeRef, passed &view to check_val_variables/seed_body_refs, and ran
// check_one_meaning + bind.typ.seed_refs(&view) in check_script_sig; pins:
// lang::cr_w2a::{interface_static_body_use_shadow_refused,
// interface_dyn_body_use_shadow_refused, interface_body_submod_shadow_refused,
// interface_val_variables_uses_interface_env_refuses_bad,
// interface_val_variables_uses_interface_env_not_body_shadow},
// module::tests::script_sig_refuses_body_typedef_shadow_and_accepts_linked_repeated_head_impl
/// Refuse any name the interface item `si` writes that resolves to a
/// different type or trait in `body_env` than in `view` (`interface_env`):
/// whether shadowed by the body's own `type`, `use`, glob, or private `mod`,
/// a name is one type throughout a module.
fn check_one_meaning(
    view: &Env,
    body_env: &Env,
    scope: &ModPath,
    sig: &Sig,
    si: &SigItem,
    val: Option<&Type>,
    impl_def: Option<&ImplDef>,
    nodes: &[Node],
) -> Result<()> {
    let from_sig = |e: &Expr| sig.items.iter().any(|s| Arc::ptr_eq(&e.ori, &s.ori));
    let own_typedef = |name: &ModPath| {
        let n = Path::basename(&name.0).filter(|_| Path::levels(&name.0) == 1)?;
        nodes.iter().map(|node| node.spec()).find(|e| {
            !from_sig(e)
                && matches!(&e.kind, ExprKind::TypeDef(td) if td.name.as_str() == n)
        })
    };
    let shadow_site = |name: &ModPath| {
        let single = Path::basename(&name.0).filter(|_| Path::levels(&name.0) == 1);
        let lead = Path::parts(&name.0).next();
        nodes.iter().map(|n| n.spec()).find(|e| {
            if from_sig(e) {
                return false;
            }
            match &e.kind {
                ExprKind::Use { names, .. } => names.iter().any(|item| {
                    item.is_glob()
                        || item.bound_name().is_some_and(|b| {
                            single.is_some_and(|s| b == s) || lead.is_some_and(|l| b == l)
                        })
                }),
                ExprKind::Module { name: m, .. } => lead.is_some_and(|l| m.as_str() == l),
                ExprKind::Trait(t) => single.is_some_and(|s| t.name.as_str() == s),
                _ => false,
            }
        })
    };
    interface_types(view, scope, si, val, impl_def, &mut |t, _| {
        let mut res = Ok(());
        t.for_each_written_name(&mut |tr| {
            if res.is_err() || tr.scope != *scope {
                return;
            }
            let view_hit = match view.resolve_type_name(&tr.scope, &tr.name) {
                Ok(Some(h)) => h,
                Ok(None) => return,
                Err(e) => {
                    res = Err(e);
                    return;
                }
            };
            let Ok(Some(body_hit)) = body_env.resolve_type_name(&tr.scope, &tr.name) else {
                return;
            };
            let same = match (&view_hit, &body_hit) {
                (TypeName::Def(dv), TypeName::Def(db)) => {
                    dv.def_key() == db.def_key()
                        || same_typedef_decl(view, dv, body_env, db, &tr.name)
                        || (dv.canonical_scope() == scope
                            && db.canonical_scope() == scope
                            && matches!(
                                (dv.typ(), db.typ()),
                                (Type::Abstract { id: a, .. }, Type::Abstract { id: b, .. })
                                    if a == b
                            ))
                }
                (TypeName::Trait(tv), TypeName::Trait(tb)) => tv == tb,
                _ => false,
            };
            if !same {
                res = if let Some(e) = own_typedef(&tr.name) {
                    Err(anyhow!(
                        "type {0} is this module's own, and the module's interface writes \
                         {0} for another type: a name is one type throughout a module, so \
                         give this one another name",
                        tr.name
                    )
                    .at(e))
                } else {
                    let err = anyhow!(
                        "{0} means one type in this module's interface and another in its \
                         implementation: a name is one type throughout a module, so give \
                         the implementation's another name",
                        tr.name
                    );
                    Err(match shadow_site(&tr.name) {
                        Some(e) => err.at(e),
                        None => err,
                    })
                };
            }
        });
        res
    })
}

/// A refused name written outside the item `si`, before it or in another
/// source, is the target of the impl the interface sits in, which the
/// item's `self` was read as: say so, and that the interface imports it.
fn told_self_target(e: anyhow::Error, si: &SigItem) -> anyhow::Error {
    let Some(u) = e.downcast_ref::<UnresolvableRef>() else { return e };
    let (Some(pos), Some(ori)) = (u.pos, u.ori.as_ref()) else { return e };
    if **ori == *si.ori && pos >= si.pos {
        return e;
    }
    let told = format_compact!(
        "{} is the impl's type, which `self` reads in this signature; the signature \
         sees only the names it imports, so it must `use` {}",
        u.name,
        u.name
    );
    Told::over(e, &told)
}

/// `f` over each type the interface item `si` writes, as `view`
/// ([`interface_env`]) holds it; `val` is a `val` item's declared type,
/// `impl_def` is `bind_sig`'s recorded `ImplDef`, and the second callback
/// argument is `true` in bound position and `false` in type position.
fn interface_types(
    view: &Env,
    scope: &ModPath,
    si: &SigItem,
    val: Option<&Type>,
    impl_def: Option<&ImplDef>,
    f: &mut impl FnMut(&Type, bool) -> Result<()>,
) -> Result<()> {
    match &si.kind {
        SigKind::Bind(_) => val.map_or(Ok(()), |t| f(t, false)),
        SigKind::TypeDef(td) => {
            let Some(def) =
                view.lexical.typedefs.get(scope).and_then(|m| m.get(td.name.as_str()))
            else {
                return Ok(());
            };
            for (_, c) in def.params().iter() {
                c.as_ref().map_or(Ok(()), |c| f(c, true))?
            }
            f(def.typ(), false)?;
            match (&td.body, &def.rep) {
                (TypeDefBody::Abstract(None), _) | (_, None) => Ok(()),
                (_, Some(rep)) => f(rep, false),
            }
        }
        SigKind::Trait(t) => {
            let Some(id) =
                view.lexical.traits.get(scope).and_then(|m| m.get(t.name.as_str()))
            else {
                return Ok(());
            };
            let def = view.trait_def(*id).expect("a declared trait's def");
            def.methods.iter().try_for_each(|m| f(&Type::Fn(m.typ.clone()), false))
        }
        SigKind::Impl(im) => {
            if view.lookup_trait(scope, &im.trait_name)?.is_none() {
                bail!("no trait `{}` in the interface's scope", im.trait_name)
            }
            match impl_def {
                Some(def) => {
                    f(&def.target, false)?;
                    for tv in def.params.iter() {
                        for c in tv.cell_above().iter() {
                            f(c, true)?;
                        }
                    }
                    Ok(())
                }
                None => {
                    f(&im.target.scope_refs(scope), false)?;
                    im.constraints
                        .iter()
                        .try_for_each(|(_, c)| f(&c.scope_refs(scope), true))
                }
            }
        }
        SigKind::Module(_) | SigKind::Use { .. } => Ok(()),
    }
}

/// The bindings `bind_sig` made at the module's own scope.
fn sig_binds(env: &Env, scope: &Scope) -> Map<CompactString, BindId> {
    env.lexical.binds.get(&scope.lexical).cloned().unwrap_or_default()
}

/// Each binding of the body that implements an interface `val`: the
/// index of its `let` in `nodes`, the binding, and the interface's
/// binding of its name.
fn implemented_vals(
    env: &Env,
    sig_binds: &Map<CompactString, BindId>,
    nodes: &[Node],
) -> LPooled<Vec<(usize, BindId, BindId)>> {
    let mut vals: LPooled<Vec<(usize, BindId, BindId)>> = LPooled::take();
    if sig_binds.is_empty() {
        return vals;
    }
    let binds = || {
        nodes.iter().enumerate().filter_map(|(i, n)| Some((i, n.downcast_ref::<Bind>()?)))
    };
    // a name a later `let` shadows is not the one the interface exports
    let mut effective: LPooled<AHashMap<CompactString, BindId>> = LPooled::take();
    for (_, bind) in binds() {
        bind.pattern.ids(&mut |id| {
            if let Some(b) = env.by_id.get(&id) {
                effective.insert(b.name.clone(), id);
            }
        });
    }
    for (i, bind) in binds() {
        bind.pattern.ids(&mut |id| {
            let Some(b) = env.by_id.get(&id) else { return };
            if effective.get(&b.name) == Some(&id)
                && let Some(outer) = sig_binds.get(&b.name)
                && env.by_id.contains_key(outer)
            {
                vals.push((i, id, *outer))
            }
        });
    }
    vals
}

/// The type of `inner`, a binding of the `let` `bind` implementing a
/// `val`: a single name's type is the whole pattern's.
fn implementation_type<'a>(bind: &'a Bind, inner: &'a crate::env::Bind) -> &'a Type {
    match bind.pattern.single_bind_id() {
        Some(_) => bind.typ(),
        None => &inner.typ,
    }
}

/// Join each implemented `val` with the binding implementing it before
/// the body's check resolves a call through either: a `<-` compiled
/// before the module's check, the root's or the body's own, is a write
/// to both.
fn join_implemented_vals(
    ctx: &mut CompileCtx,
    sig_binds: &Map<CompactString, BindId>,
    nodes: &[Node],
) {
    for (_, inner, outer) in implemented_vals(&ctx.env, sig_binds, nodes).drain(..) {
        ctx.join_interface_pair(inner, outer)
    }
}

/// Check the implementation against `sig`, adding the proxies it links;
/// their references are recorded once every item matched, and a refused
/// check adds none.
fn check_sig(
    ctx: &mut CompileCtx,
    top_id: ExprId,
    proxy: &mut Vec<Proxy>,
    scope: &Scope,
    sig: &Sig,
    sig_binds: &Map<CompactString, BindId>,
    sig_impls: &[Arc<ImplDef>],
    body_env: &Env,
    nodes: &[Node],
) -> Result<()> {
    let _profile = profile::phase(Phase::ModuleSignature);
    let first_proxy = proxy.len();
    if let Err(e) =
        check_sig_items(ctx, proxy, scope, sig, sig_binds, sig_impls, body_env, nodes)
    {
        proxy.truncate(first_proxy);
        return Err(e);
    }
    for p in proxy[first_proxy..].iter() {
        ctx.record_ref(p.inner, top_id);
        ctx.record_ref(p.outer, top_id);
        p.join(ctx);
    }
    Ok(())
}

/// What the interface `sig` of the names at `scope` states by itself,
/// whatever implements it: each `val`'s variables stand inside a
/// function type, each name an item writes is one the interface imports
/// or declares, `nodes` redefine none of its types and traits or shadow
/// names it writes, and every declared `impl` has implementations for
/// all of its supertraits.
fn check_sig_decls(
    env: &Env,
    scope: &ModPath,
    sig: &Sig,
    sig_binds: &Map<CompactString, BindId>,
    sig_impls: &[Arc<ImplDef>],
    body_env: Option<&Env>,
    nodes: &[Node],
) -> Result<()> {
    let view = interface_env(env, scope, sig)?;
    let mut impl_idx = 0usize;
    for si in sig.items.iter() {
        let val = match &si.kind {
            SigKind::Bind(BindSig { name, .. }) => sig_binds
                .get(name.name.as_str())
                .and_then(|id| env.by_id.get(id))
                .map(|b| &b.typ),
            _ => None,
        };
        let impl_def = match &si.kind {
            SigKind::Impl(_) => {
                let d = sig_impls.get(impl_idx).map(|a| &**a);
                impl_idx += 1;
                d
            }
            _ => None,
        };
        check_redefinition(scope, si, nodes)
            .and_then(|()| check_interface_names(&view, scope, si, val, impl_def))
            .placed(&si.ori, si.pos)?;
    }
    debug_assert_eq!(impl_idx, sig_impls.len());
    check_val_variables(&view, sig, sig_binds)?;
    if let Some(body_env) = body_env {
        let mut impl_idx = 0usize;
        for si in sig.items.iter() {
            let val = match &si.kind {
                SigKind::Bind(BindSig { name, .. }) => sig_binds
                    .get(name.name.as_str())
                    .and_then(|id| env.by_id.get(id))
                    .map(|b| &b.typ),
                _ => None,
            };
            let impl_def = match &si.kind {
                SigKind::Impl(_) => {
                    let d = sig_impls.get(impl_idx).map(|a| &**a);
                    impl_idx += 1;
                    d
                }
                _ => None,
            };
            check_one_meaning(&view, body_env, scope, sig, si, val, impl_def, nodes)
                .placed(&si.ori, si.pos)?;
        }
    }
    for im in sig_impls.iter() {
        let trait_def = env.trait_def(im.trait_id).expect("bound by bind_sig");
        traits::check_supertraits_implemented(env, &trait_def, im)
            .placed(&im.ori, im.pos)?;
    }
    Ok(())
}

fn check_sig_items(
    ctx: &mut CompileCtx,
    proxy: &mut Vec<Proxy>,
    scope: &Scope,
    sig: &Sig,
    sig_binds: &Map<CompactString, BindId>,
    sig_impls: &[Arc<ImplDef>],
    body_env: &Env,
    nodes: &[Node],
) -> Result<()> {
    check_sig_decls(
        &ctx.env,
        &scope.lexical,
        sig,
        sig_binds,
        sig_impls,
        Some(body_env),
        nodes,
    )?;
    let mut has_bind: LPooled<AHashSet<CompactString>> = LPooled::take();
    for (i, id, proxy_id) in implemented_vals(&ctx.env, sig_binds, nodes).drain(..) {
        let n = &nodes[i];
        let checked = || -> Result<CompactString> {
            let bind = n.downcast_ref::<Bind>().expect("an implemented val's let");
            let (Some(inner), Some(proxy_bind)) =
                (ctx.env.by_id.get(&id), ctx.env.by_id.get(&proxy_id))
            else {
                bail!("BUG: an implemented val's binding is gone")
            };
            let typ = implementation_type(bind, inner);
            proxy_bind.typ.unbind_tvars();
            check_val(ctx, id, &inner.name, &proxy_bind.typ, typ)?;
            Ok(inner.name.clone())
        };
        let name = checked().at(n.spec())?;
        proxy.push(Proxy { inner: id, outer: proxy_id, private_inner: true });
        if ctx.env.ide.is_lsp() {
            ctx.env.push_sig_link(SigImplLink {
                scope: scope.lexical.clone(),
                name: name.clone(),
                sig_id: proxy_id,
                impl_id: id,
            });
        }
        has_bind.insert(name);
    }
    let mut impl_idx = 0usize;
    for si in sig.items.iter() {
        let at = |e: anyhow::Error| e.placed(&si.ori, si.pos);
        let missing = (|| -> Result<bool> { Ok(match &si.kind {
            SigKind::Bind(BindSig { name, .. }) => !has_bind.contains(name.name.as_str()),
            SigKind::Impl(im) => {
                // XCR gemini for gemini: [bug/critical] `check_sig_items` re-resolves
                // `im.trait_name` and `im.target` in `ctx.env` after the module body's
                // imports and declarations have been compiled, instead of using
                // `interface_env` or the `(TraitId, Arc<ImplDef>)` entries recorded by
                // `bind_sig`. When a body shadows a trait glob-imported by its
                // interface (`use super::a::*; impl Foo for A;` in `.gxi` with `use
                // super::b::Foo;` in `.gx`), `lookup_trait` resolves the body's trait:
                // if that trait has no declared impl for `target`,
                // `impl_entry(...).expect("bound by bind_sig")` panics
                // `graphix-runtime` on valid static modules and untrusted dynamic
                // module loads; if it also has a declared impl, `check_sig_items`
                // checks the wrong trait twice and silently accepts a module that never
                // implemented `a::Foo`. Pass `bind_sig`'s recorded `(TraitId,
                // Arc<ImplDef>)` entries (or `interface_env` from `check_sig_decls`)
                // into `check_sig_items` instead of re-resolving interface impls in
                // `ctx.env`. probe:
                // design/review-2026-12-12/repro/x-panics-module-impl-shadow.sh
                // (x-panics-01)
                // 2026-12-13 gemini: Passed sig_decls.impls into check_sig_items and
                // matched declared impls via Fulfils::matches_declared (using
                // ImplDef::same_definition) without re-resolving interface trait names
                // in body ctx.env; pins:
                // lang::cr_w2a::{interface_impl_body_shadows_glob_trait_valid_static_ok,
                // interface_impl_body_shadows_glob_trait_dyn_missing_returns_err,
                // interface_impl_body_shadows_glob_trait_static_missing_refused,
                // static_module_narrowed_cast_impl_and_instance_ok}
                // XCR gemini for gemini: [bug/high] `check_sig_items` and
                // `check_script_sig` pass `im.target.scope_refs(...)` directly to
                // `Env::impl_entry` without linking repeated head type parameters
                // through `traits::impl_head` (`check_script_sig` calls
                // `traits::impl_head` only after `impl_entry`). Repeated type variables
                // such as `'a` in `impl<'a> T for Pair<'a, 'a>;` remain distinct
                // unlinked cells (`Pair<'a_1, 'a_2>`), so `Env::heads_overlap` falsely
                // matches an earlier disjoint impl like `impl T for Pair<i64, string>`,
                // returning the wrong `ImplDef` and rejecting valid static `.gxi`,
                // script `.gxi`, and dynamic `sig` modules with `sig item ... is
                // missing an implementation`. Construct the linked `(target, params)`
                // via `traits::impl_head` before calling `Env::impl_entry` in both
                // `check_sig_items` and `check_script_sig`. probe:
                // design/review-2026-12-12/repro/t-contains-sig-impl-unlinked-tvars.gx
                // (t-contains-08)
                // 2026-12-13 gemini: Used recorded sig_decls.impls directly in
                // check_sig_items and constructed linked (target, params) via
                // traits::impl_head before Env::impl_entry (in interface_env) in
                // check_script_sig so repeated head parameters like Pair<'a, 'a> do not
                // falsely match disjoint impls; pins:
                // lang::cr_w2a::{sig_impl_repeated_head_tvar_dyn_not_shadowed_by_disjoint_impl,
                // sig_impl_repeated_head_tvar_static_not_shadowed_by_disjoint_impl},
                // module::tests::script_sig_refuses_body_typedef_shadow_and_accepts_linked_repeated_head_impl
                let sig_decl = &sig_impls[impl_idx];
                impl_idx += 1;
                let mut fulfilled = nodes.iter().filter_map(|n| {
                    n.downcast_ref::<traits::Impl>().filter(|i| {
                        i.fulfils
                            .as_ref()
                            .is_some_and(|f| f.matches_declared(sig_decl))
                    })
                });
                match (fulfilled.next(), fulfilled.next()) {
                    (None, _) => true,
                    (Some(first), Some(dup)) => {
                        let other = if first.spec().ori.source == dup.spec().ori.source {
                            format_compact!("{}", first.spec().pos)
                        } else {
                            format_compact!(
                                "{} in {}",
                                first.spec().pos,
                                first.spec().ori.source
                            )
                        };
                        return Err(anyhow!(
                            "impl {} for {} is implemented twice (first at {other})",
                            im.trait_name,
                            sig_decl.target,
                        )
                        .at(dup.spec()));
                    }
                    (Some(i), None) => {
                        let declared = &i.fulfils.as_ref().unwrap().entry;
                        let trait_def = ctx
                            .env
                            .trait_def(sig_decl.trait_id)
                            .expect("bound by bind_sig");
                        check_impl_head(
                            &ctx.env,
                            &im.trait_name,
                            &sig_decl.target,
                            &head_sig(sig_decl),
                            &i.def,
                        )
                        .at(i.spec())?;
                        for (name, outer) in declared.methods.into_iter() {
                            let (inner, private_inner) = match i.def.methods.get(name) {
                                Some(id) => (*id, true),
                                None => {
                                    let default = trait_def
                                        .methods
                                        .iter()
                                        .find(|m| m.name.as_str() == name.as_str())
                                        .and_then(|m| m.default);
                                    match default {
                                        Some(id) => (id, false),
                                        None => bail!(
                                            "impl {} for {} does not implement {name}",
                                            im.trait_name,
                                            sig_decl.target
                                        ),
                                    }
                                }
                            };
                            proxy.push(Proxy { inner, outer: *outer, private_inner });
                        }
                        false
                    }
                }
            }
            SigKind::TypeDef(sig_td) => {
                push_type_sig_link(ctx, &scope.lexical, si, sig_td, nodes);
                false
            }
            SigKind::Trait(_) | SigKind::Module(_) | SigKind::Use { .. } => false,
        }) })()
        .map_err(at)?;
        if missing {
            return Err(at(anyhow!("sig item {si} is missing an implementation")));
        }
    }
    debug_assert_eq!(impl_idx, sig_impls.len());
    Ok(())
}

fn push_type_sig_link(
    ctx: &CompileCtx,
    scope: &ModPath,
    si: &SigItem,
    sig_td: &TypeDefExpr,
    nodes: &[Node],
) {
    if !ctx.env.ide.is_lsp() {
        return;
    }
    let impl_spec = nodes.iter().map(|n| n.spec()).find(|e| {
        !Arc::ptr_eq(&e.ori, &si.ori)
            && matches!(&e.kind, ExprKind::TypeDef(td) if td.name == sig_td.name)
    });
    if let Some(e) = impl_spec {
        let ExprKind::TypeDef(td) = &e.kind else { unreachable!() };
        ctx.env.push_type_sig_link(TypeSigImplLink {
            scope: scope.clone(),
            name: sig_td.name.name.as_str().into(),
            sig_pos: sig_td.name.pos_or(si.pos),
            sig_ori: si.ori.clone(),
            impl_pos: td.name.pos_or(e.pos),
            impl_ori: e.ori.clone(),
        });
    }
}

/// A script's interface over its names at `scope` and its statements
/// `nodes`, once it compiled: each `val` is the binding of its name
/// there, of a type that matches the declaration; each declared impl is
/// implemented, under the declared head; and the script's own types and
/// traits agree with the declared ones, as a module's do (the
/// interface's others were spliced into the script).
pub fn check_script_sig(
    ctx: &CompileCtx,
    sig: &Sig,
    scope: &ModPath,
    nodes: &[Node],
) -> Result<()> {
    let view = interface_env(&ctx.env, scope, sig)?;
    for si in sig.items.iter() {
        let at = |e: anyhow::Error| e.placed(&si.ori, si.pos);
        let missing = || at(anyhow!("sig item {si} is missing an implementation"));
        if !matches!(si.kind, SigKind::Bind(_)) {
            check_interface_names(&view, scope, si, None, None).map_err(at)?;
            check_one_meaning(&view, &ctx.env, scope, sig, si, None, None, nodes)
                .map_err(at)?;
        }
        match &si.kind {
            SigKind::Bind(BindSig { name, typ: declared }) => {
                let bind = ctx
                    .env
                    .lexical
                    .binds
                    .get(scope)
                    .and_then(|m| m.get(name.name.as_str()))
                    .and_then(|id| ctx.env.by_id.get(id));
                let Some(bind) = bind else { return Err(missing()) };
                let declared = declared
                    .scope_refs(scope)
                    .rewrite_declared_args(&view)
                    .map_err(at)?;
                check_val_variable(&view, &name.name, &declared).map_err(at)?;
                if let Type::Fn(ft) = &declared {
                    ft.generalize(0)
                }
                check_interface_names(&view, scope, si, Some(&declared), None)
                    .map_err(at)?;
                check_one_meaning(
                    &view,
                    &ctx.env,
                    scope,
                    sig,
                    si,
                    Some(&declared),
                    None,
                    nodes,
                )
                .map_err(at)?;
                bind.typ.seed_refs(&ctx.env);
                check_val(ctx, bind.id, name.name.as_str(), &declared, &bind.typ)
                    .context(ParserContext { ori: bind.ori.clone(), pos: bind.pos })?;
                // the language server sees the val as a module's: a binding
                // of its own, with its doc, linked to the script's
                if ctx.env.ide.is_lsp() {
                    declared.record_ide_refs(&ctx.env, scope);
                    let sig = crate::env::Bind {
                        id: BindId::new(),
                        typ: declared.clone(),
                        doc: si.doc.0.clone(),
                        scope: scope.clone(),
                        name: name.name.as_str().into(),
                        pos: name.pos_or(si.pos),
                        ori: si.ori.clone(),
                        binder: None,
                    };
                    let link = SigImplLink {
                        scope: scope.clone(),
                        name: sig.name.clone(),
                        sig_id: sig.id,
                        impl_id: bind.id,
                    };
                    ctx.env.with_ide(|ide| ide.binds.push(sig));
                    ctx.env.push_sig_link(link);
                }
            }
            SigKind::Impl(im) => {
                let tid = match view.lookup_trait(scope, &im.trait_name) {
                    Ok(Some(tid)) => tid,
                    Ok(None) => return Err(missing()),
                    Err(e) => return Err(at(e)),
                };
                let trait_def = ctx.env.trait_def(tid).expect("a trait's def");
                let (st, sp) =
                    traits::impl_head(&view, scope, &trait_def, im, true).map_err(at)?;
                st.seed_refs(&view);
                for tv in sp.iter() {
                    Type::TVar(tv.clone()).seed_refs(&view);
                }
                let Some(entry) = ctx.env.impl_entry(tid, &st).map_err(at)? else {
                    return Err(missing());
                };
                check_impl_head(
                    &ctx.env,
                    &im.trait_name,
                    &st,
                    &impl_sig(&st, &sp),
                    &entry,
                )
                .map_err(at)?;
            }
            SigKind::TypeDef(sig_td) => {
                check_redefinition(scope, si, nodes).map_err(at)?;
                push_type_sig_link(ctx, scope, si, sig_td, nodes);
            }
            SigKind::Trait(_) => check_redefinition(scope, si, nodes).map_err(at)?,
            SigKind::Module(_) | SigKind::Use { .. } => (),
        }
    }
    Ok(())
}

static ERR_TAG: ArcStr = literal!("DynamicLoadError");
/// A dynamic module's value: `null` once its text loaded, else the
/// load's error.
static DYNAMIC_TYP: LazyLock<Type> = LazyLock::new(|| {
    let t = GcSlice::from_iter([Type::Primitive(Typ::String.into())]);
    let err = Type::Error(Gc::new(Type::Variant(ERR_TAG.clone(), t, WrittenAt::NOWHERE)));
    Type::Set(GcSlice::from_iter([err, Type::Primitive(Typ::Null.into())]))
});

/// Where a module's body comes from.
#[derive(Debug)]
enum Body {
    /// Compiled with the program, in its own compile task: the cells it
    /// creates are its own, and its check writes no others.
    Static { task: TaskId },
    /// Loaded at run time from the text `source` produces. The program's
    /// check of the signature and each load's run in `sig_env`: a dynamic
    /// module not exported from its parent would otherwise lose its bound
    /// signature. `sig_traits` holds the pre-compiled default method bodies of
    /// any traits declared in `sig`, compiled and checked once in `sig_env`.
    Dynamic {
        source: Node,
        sig_env: Lexical,
        sig_traits: Box<[Node]>,
        /// Host-side import tables owned by `sig` itself and by `sig_traits`
        /// default method bodies; kept across guest loads/reloads so guest
        /// `ScopeNames` never leak into `ctx.env.names` and `sig` trait
        /// default block `use`s are never wiped.
        sig_names: Map<ModPath, crate::env::ScopeNames>,
        reload_var: BindId,
    },
}

impl Body {
    fn dynamic(
        source: Node,
        sig_env: Lexical,
        sig_traits: Box<[Node]>,
        sig_names: Map<ModPath, crate::env::ScopeNames>,
    ) -> Self {
        Body::Dynamic {
            source,
            sig_env,
            sig_traits,
            sig_names,
            reload_var: BindId::new(),
        }
    }
}

/// Copy `sig` with every trait default body removed so splicing a dynamic
/// module's interface into loaded guest text re-declares dispatchers without
/// re-compiling default bodies that were already compiled in the `sig`'s env.
fn sig_without_trait_defaults(sig: &Sig) -> Sig {
    let items = sig
        .items
        .iter()
        .map(|si| match &si.kind {
            SigKind::Trait(t) if t.methods.iter().any(|m| m.default.is_some()) => {
                let methods = Arc::from_iter(
                    t.methods.iter().map(|m| TraitMethod { default: None, ..m.clone() }),
                );
                SigItem {
                    kind: SigKind::Trait(Arc::new(TraitExpr {
                        methods,
                        ..(**t).clone()
                    })),
                    ..si.clone()
                }
            }
            _ => si.clone(),
        })
        .collect();
    Sig { items, ..sig.clone() }
}

/// Check-time metadata recorded by `declare_vals` on a module's body and
/// consumed when `Module::check_body` runs (or discarded on `typecheck1`).
#[derive(Debug)]
struct DeclaredCheck {
    returns: LPooled<Vec<ExprId>>,
    vals: LPooled<Vec<(ExprId, ArcStr, Type)>>,
}

#[derive(Debug)]
pub struct Module {
    spec: image::LazySpec,
    flags: BitFlags<CFlag>,
    body: Body,
    loaded: LoadedBody,
    /// What `loaded.env` was before any body compiled: the names the module
    /// statement made. A load compiles into a copy of it, so the body it
    /// replaces keeps the names it declared until it is gone.
    base: Lexical,
    /// The signature's bindings at the module's scope, which the check
    /// pairs with the body's: the env a statement checks under may not
    /// hold them (a lambda instance's holds only the binds from before
    /// its body).
    sig_binds: Map<CompactString, BindId>,
    sig_decls: SigDecls,
    sig: Sig,
    pub(crate) scope: Scope,
    top_id: ExprId,
    resident: TagValue,
    /// A `let` among the statements re-raised at a wake in the last update
    /// that walked them, and the block around the module has not taken
    /// that back yet (`Block::reraised`).
    reraised: bool,
    /// The lets of the block around the module, which it marks when it
    /// notes a re-raise.
    pub(crate) around: Option<node::Lets>,
    /// Val-supplied annotations collected during `compile_inner` and
    /// scoped onto `CompileCtx` for `check_body` alone.
    declared: Option<Box<DeclaredCheck>>,
    /// Whether this module slept since its last update, so non-private
    /// trait-default proxies refresh stale values quietly on wake.
    slept: super::WakeBit,
}

/// A module's compiled body: held directly by `Module`, swapped out while
/// its replacement compiles, put back if the new source does not check,
/// and retired when it does.
#[derive(Debug)]
struct LoadedBody {
    env: Lexical,
    nodes: Box<[Node]>,
    /// The `let`s and modules among the statements (`Block::lets`).
    lets: Option<node::Lets>,
    /// catch-statement indices in `nodes` (see `Block::catches`).
    catches: Box<[usize]>,
    proxy: Vec<Proxy>,
    /// The statements as runs for forking, as a block's are.
    runs: Runs,
}

impl LoadedBody {
    fn empty(env: Lexical) -> Self {
        Self {
            env,
            nodes: Box::new([]),
            lets: None,
            catches: Box::new([]),
            proxy: Vec::new(),
            runs: Runs::default(),
        }
    }
}

/// The load of the module's source that `env` is the view of: none where
/// it is still `base`, whose load is the one around the module.
fn own_load<'a>(base: &Lexical, env: &'a Lexical) -> Option<&'a Arc<LoadToken>> {
    let around = base.load.own.as_ref();
    env.load.own.as_ref().filter(|b| around.is_none_or(|a| !Arc::ptr_eq(a, b)))
}

/// Why a compiled module body is being retired.
#[derive(Clone, Copy)]
enum Retire {
    /// A successful reload replaced the body.
    Reload,
    /// The module itself is being deleted.
    Delete,
    /// Rolling back a failed compile of a replacement body that never ran.
    Rollback,
}

impl Module {
    #[allow(clippy::too_many_arguments)]
    fn with(
        spec: impl Into<image::LazySpec>,
        flags: BitFlags<CFlag>,
        body: Body,
        mut loaded: LoadedBody,
        sig_binds: Map<CompactString, BindId>,
        sig_decls: SigDecls,
        sig: Sig,
        scope: Scope,
        top_id: ExprId,
    ) -> Self {
        let base = loaded.env.clone();
        loaded.lets = node::Lets::wire(&mut loaded.nodes);
        Self {
            spec: spec.into(),
            flags,
            body,
            loaded,
            base,
            sig_binds,
            sig_decls,
            sig,
            scope,
            top_id,
            resident: TagValue::phantom(),
            reraised: false,
            around: None,
            declared: None,
            slept: super::WakeBit::default(),
        }
    }

    pub(crate) fn nodes(&self) -> &[Node] {
        &self.loaded.nodes
    }

    pub(crate) fn catches(&self) -> &[usize] {
        &self.loaded.catches
    }

    pub(crate) fn runs(&self) -> &Runs {
        &self.loaded.runs
    }

    pub(crate) fn reraised(&self) -> bool {
        self.reraised
    }

    /// Take back what a wake re-raised to the `let`s among the statements
    /// (`node::take_back_reraised`).
    pub(crate) fn take_back_reraised(&mut self, ctx: &mut ExecCtx<'_>) {
        self.reraised = false;
        let LoadedBody { lets: Some(lets), nodes, .. } = &mut self.loaded else { return };
        lets.iter().for_each(|i| node::take_back_reraised(&mut nodes[i], ctx))
    }

    pub(crate) fn image_decode(
        ctx: &mut ExecCtx<'_>,
        buf: &mut &[u8],
    ) -> Result<Node, PackError> {
        let spec = image::LazySpec::decode(buf)?;
        let flags = image::flags_decode(buf)?;
        let mut body = match u8::decode(buf)? {
            0 => Body::Static { task: TaskId::OUTSIDE },
            1 => Body::dynamic(
                decode_node(ctx, buf)?,
                image::lexical_decode(buf)?,
                decode_nodes(ctx, buf)?.into_boxed_slice(),
                Map::new(),
            ),
            _ => return Err(PackError::UnknownTag),
        };
        let env = image::lexical_decode(buf)?;
        let sig_binds = SharedMap::decode(buf)?.0;
        let sig_decls = SigDecls {
            traits: Vec::<Arc<TraitDef>>::decode(buf)?,
            impls: Vec::<Arc<ImplDef>>::decode(buf)?,
        };
        let sig = Sig::decode(buf)?;
        let scope = image::scope_decode(buf)?;
        if let Body::Dynamic { sig_names, .. } = &mut body {
            *sig_names = ctx.env.existing_names_under(&scope.lexical);
        }
        let proxy = Vec::<Proxy>::decode(buf)?;
        let nodes = decode_nodes(ctx, buf)?.into_boxed_slice();
        let catches = super::decode_catches(buf, nodes.len())?;
        let runs = Runs::image_decode(buf, nodes.len())?;
        let top_id = ExprId::decode(buf)?;
        // the registrations check_sig made
        for p in proxy.iter() {
            ctx.record_ref(p.inner, top_id);
            ctx.record_ref(p.outer, top_id);
            p.record_join(ctx);
        }
        let loaded = LoadedBody { env, nodes, lets: None, catches, proxy, runs };
        Ok(Node::new(Self::with(
            spec, flags, body, loaded, sig_binds, sig_decls, sig, scope, top_id,
        )))
    }

    pub(super) fn compile_dynamic(
        ctx: &mut CompileCtx,
        flags: BitFlags<CFlag>,
        spec: Arc<Expr>,
        enclosing: &Scope,
        scope: &Scope,
        sig: Sig,
        source: Arc<Expr>,
        top_id: ExprId,
    ) -> Result<Node> {
        if let Some(si) =
            sig.items.iter().find(|si| matches!(si.kind, SigKind::Module(_)))
        {
            return Err(anyhow!(
                "a dynamic module has no sub-modules, so its sig cannot declare `{si}`"
            )
            .context(ParserContext { ori: si.ori.clone(), pos: si.pos }));
        }
        ctx.dyn_module_scopes.insert(scope.lexical.clone());
        // the source expression compiles in the enclosing scope; only
        // the loaded text compiles under the module's own scope
        let source = compile(ctx, flags, (*source).clone(), enclosing, top_id)?;
        let own = ctx.env.lexical.input.clone();
        ctx.env.clear_names_under(&scope.lexical, own.as_ref());
        ctx.env.declare_module_site(&scope.lexical, &spec.ori, spec.pos);
        let outside = ctx.env.clone();
        let sig_decls =
            bind_sig(ctx, &scope, &sig).context("binding module signature")?;
        // the body sees what the sig imports and nothing else, so an import
        // is a grant: it must name something here, and is never unused
        if let Some(names) = ctx.env.names.get(&scope.lexical) {
            for (key, e) in names.imports.iter() {
                if !ctx.env.import_target_declared(e) {
                    return Err(anyhow!(
                        "the sig imports `{key}`, which nothing above this module \
                         declares: a dynamic module's body sees only what its sig imports"
                    )
                    .context(ParserContext { ori: e.ori.clone(), pos: e.pos }));
                }
                e.used.store(true, Ordering::Relaxed)
            }
        }
        let mut sig_traits: LPooled<Vec<Node>> = LPooled::take();
        for si in sig.items.iter() {
            if let SigKind::Trait(t) = &si.kind
                && t.methods.iter().any(|m| m.default.is_some())
                && let Some(def) =
                    sig_decls.traits.iter().find(|d| d.name == t.name.name).cloned()
            {
                let mut tspec = Expr::new(ExprKind::Trait(t.clone()), si.pos);
                tspec.ori = si.ori.clone();
                sig_traits.push(traits::Trait::compile_sig_defaults(
                    ctx,
                    flags,
                    Arc::new(tspec),
                    scope,
                    t,
                    def,
                    top_id,
                )?);
            }
        }
        let installed = ctx.env.names.get(&scope.lexical);
        let packages = sig
            .items
            .iter()
            .filter_map(|si| match &si.kind {
                SigKind::Use { names, .. } => Some(names.iter()),
                _ => None,
            })
            .flatten()
            .filter_map(|u| {
                let pkg = bare_package_use(&ctx.env, u)?;
                (!installed.is_some_and(|sn| sn.imports.contains_key(pkg)))
                    .then(|| ModPath::from([pkg]))
            });
        let mut env = outside.imported_view(
            &scope.lexical,
            ctx.env.names.get(&scope.lexical),
            packages,
        );
        env.lexical.modules.insert_cow(scope.lexical.clone());
        // the interface grants the traits it declares impls of, wherever
        // the imports leave them
        for si in sig.items.iter() {
            if let SigKind::Impl(im) = &si.kind
                && let Some(tid) = ctx.env.lookup_trait(&scope.lexical, &im.trait_name)?
            {
                env.grant_trait(tid)
            }
        }
        let sig_names = ctx.env.existing_names_under(&scope.lexical);
        let body = Body::dynamic(
            source,
            ctx.env.lexical(),
            sig_traits.drain(..).collect::<Vec<_>>().into_boxed_slice(),
            sig_names,
        );
        Ok(Node::new(Self::with(
            spec,
            flags,
            body,
            LoadedBody::empty(env.lexical()),
            sig_binds(&ctx.env, scope),
            sig_decls,
            sig,
            scope.clone(),
            top_id,
        )))
    }

    pub(super) fn compile_static(
        ctx: &mut CompileCtx,
        flags: BitFlags<CFlag>,
        spec: Arc<Expr>,
        scope: &Scope,
        sig: Sig,
        exprs: Arc<[Expr]>,
        top_id: ExprId,
    ) -> Result<Node> {
        let task = new_task();
        let _task = InTask::enter(task);
        let mut env = ctx.env.lexical();
        // the module's own path must be visible from inside it
        env.modules.insert_cow(scope.lexical.clone());
        let sig_decls = bind_sig(ctx, &scope, &sig).with_context(|| {
            format_compact!("binding signature for module {}", scope.lexical)
        })?;
        let mut t = Self::with(
            spec,
            flags,
            Body::Static { task },
            LoadedBody::empty(env),
            sig_binds(&ctx.env, scope),
            sig_decls,
            sig,
            scope.clone(),
            top_id,
        );
        let _module = profile::module(&scope.lexical);
        t.compile_inner(ctx, &exprs)
            .with_context(|| format_compact!("compiling module {}", scope.lexical))?;
        Ok(Node::new(t))
    }

    /// Compile loaded text as the module's body, with the end of a
    /// program statement's checks: a deferred import must name something,
    /// analysis checks the definition assertions it reaches, and when
    /// fusion is on the loaded statements are fused and their registry
    /// attributes (`#[native]`) verified. A failure leaves nothing it
    /// registered. `replaced` is the body this load takes the name of:
    /// it gives back what it registered in the global registries first,
    /// so the new source registers as the first load did, and `saved`
    /// puts those registrations back when the new source does not check.
    fn compile_source(
        &mut self,
        ctx: &mut ExecCtx<'_>,
        text: ArcStr,
        replaced: &mut LoadedBody,
    ) -> Result<()> {
        let load = ctx.env.block_types.next_load();
        let ori = Arc::new(Origin::new(None, Source::Unspecified, text).loaded(load));
        let spliced_sig = sig_without_trait_defaults(&self.sig);
        let exprs = add_interface_modules(parser::parse((*ori).clone())?, &spliced_sig);
        // saved before the scrub, so a failure puts back the imports the
        // body that keeps running registered
        let saved = Saved::take(ctx);
        let LoadedBody { env, nodes, proxy, .. } = replaced;
        ctx.with_restored_mut(env, |ctx| {
            nodes.iter_mut().for_each(|n| n.unregister(ctx))
        });
        // what the replaced body binds statically, and what it writes,
        // go with it
        let mut holders = Refs::holders();
        nodes.iter().for_each(|n| n.refs(&mut holders));
        let vars = proxy.iter().filter(|p| p.private_inner).map(|p| p.inner).collect();
        let _aside =
            StaticCallees::set_aside(&ctx.static_callees, holders.take_holders(), vars);
        // `names` is a global registry: a recompile must scrub the
        // previous source's imports or they accumulate

        // XCR gemini for gemini: [bug/high] `Module::compile_source` scrubs every
        // `ScopeNames` entry under `self.scope.lexical` matching
        // `self.loaded.env.input` and then restores only each trait's top-level method
        // glob via `Trait::reinstall_sig_glob`. Because `Body::Dynamic::sig_traits`
        // compiles trait default methods into child scopes under `self.scope.lexical`
        // tagged with that same `InputHold`, any block-scoped `use` inside a `sig`
        // trait default method body is permanently deleted on the first load (and every
        // reload); `--check` accepts the program while loading or calling the default
        // method fails with `<name> not defined`. Preserve or snapshot and restore all
        // `ScopeNames` subtrees belonging to `sig_traits` default bodies across
        // `Env::clear_names_under` in `Module::compile_source`, clearing them only in
        // `Module::delete`. probe:
        // design/review-2026-12-12/repro/c-module-sig-trait-default-use-wiped.gx
        // (c-module-06)
        // 2026-12-13 gemini: Snapshotted sig_names via Env::existing_names_under on
        // Body::Dynamic (reconstructed in image_decode) and restored sig_traits
        // ScopeNames subtrees across Env::clear_names_under in Module::compile_source
        // (removing Trait::reinstall_sig_glob); pins:
        // lang::cr_w2a::{dyn_mod_sig_trait_default_block_use_survives_load_and_reload,
        // warm_image_dyn_mod_reconstructs_sig_names}
        ctx.env.clear_names_under(&self.scope.lexical, self.loaded.env.input.as_ref());
        if let Body::Dynamic { sig_names, .. } = &self.body {
            for (s, sn) in sig_names.iter() {
                if s != &self.scope.lexical {
                    ctx.env.names.insert(s.clone(), sn.clone());
                }
            }
        }
        let env = self.loaded.env.clone();
        let interface = self.sig.items.iter().filter_map(|si| match &si.kind {
            SigKind::TypeDef(td) => Some(td.name.name.clone()),
            _ => None,
        });
        let key = ctx.with_restored(env.clone(), |ctx| {
            ctx.env.load_key(&self.scope.lexical, &self.spec.ori, self.spec.pos)
        });
        let (sig_env, reload_var) = match &self.body {
            Body::Static { .. } => unreachable!("compile_source on a static module"),
            Body::Dynamic { sig_env, reload_var, .. } => {
                (Some(sig_env.clone()), *reload_var)
            }
        };
        let load = LoadToken::new(
            env.load.own.clone(),
            self.scope.lexical.clone(),
            key,
            interface,
            reload_var,
        );
        self.loaded.env.load = env.load.with_own(load.clone());
        let pending = mem::take(&mut ctx.pending_imports);
        let names = mem::take(&mut ctx.pending_names);
        let census = mem::take(ctx.attr_census.get_mut());
        let dispatched = mem::take(ctx.attr_dispatched.get_mut());
        let absorbed = mem::take(ctx.attr_absorbed.get_mut());
        // the body is an input of its own, after the program that loads it
        let input = crate::Input::enter();
        let res = self
            .compile_inner(ctx, &exprs)
            .and_then(|()| {
                crate::check_pending_imports(ctx)?;
                for n in self.loaded.nodes.iter() {
                    crate::check_attribute_targets(n, ctx)?;
                }
                let mut loops: LPooled<Vec<crate::analysis::TailLoops>> = LPooled::take();
                for n in self.loaded.nodes.iter() {
                    loops.push(crate::analysis::analyze(n, ctx)?);
                }
                if crate::fusion_on(self.flags) {
                    if ctx.fusion.available() {
                        let top_id = self.top_id;
                        crate::fusion::in_runtime_emission(ctx, top_id, |ctx| {
                            ctx.with_restored_mut(&mut self.loaded.env, |ctx| {
                                for n in self.loaded.nodes.iter_mut() {
                                    crate::fusion::fuse(n, ctx)?;
                                }
                                Ok(())
                            })
                        })?;
                        for (due, n) in loops.drain(..).zip(self.loaded.nodes.iter()) {
                            crate::analysis::check_tail_loops(due, n)?;
                        }
                    }
                    crate::check_attribute_census(ctx)?;
                }
                Ok(())
            })
            .map_err(|e| input.refused(ctx, e))
            .and_then(|()| input.end(ctx, &self.loaded.env, None));
        *ctx.attr_census.get_mut() = census;
        *ctx.attr_dispatched.get_mut() = dispatched;
        *ctx.attr_absorbed.get_mut() = absorbed;
        ctx.pending_imports = pending;
        ctx.pending_names = names;
        if res.is_err() {
            saved.rollback(ctx, |ctx| {
                // before `drop_deferred`: a reference the body took under the
                // module's statement cancels while it is still pending
                let failed = self.set_aside();
                self.retire(ctx, failed, Retire::Rollback);
                ctx.drop_deferred();
                self.loaded.env = env;
                if let (Body::Dynamic { sig_env, .. }, Some(saved_sig)) =
                    (&mut self.body, sig_env)
                {
                    *sig_env = saved_sig;
                }
            });
        } else {
            // XCR gemini for gemini: [bug/high] After snapshotting a loaded dynamic
            // module's imports into `LoadToken` via `load.keep_names`,
            // `Module::compile_source` leaves the guest body's private `ScopeNames`
            // entries in global `ctx.env.names` under `self.scope.lexical` (missed by
            // `nc-09`, which assumed `compile_source` was already clean). When another
            // instance of the enclosing function later runs `Module::compile_dynamic`
            // at the same `scope.lexical` (for example via `array::map` growing or a
            // dynamic function call), it validates `ctx.env.names` at `scope.lexical`
            // as if those entries were `sig` imports and fails at runtime with `the sig
            // imports ..., which nothing above this module declares` or leaks them into
            // `imported_view`. Scrub guest `ScopeNames` under `&self.scope.lexical` in
            // `ctx.env.names` right after `load.keep_names` (preserving `sig_traits`
            // scopes, since loaded lookups already read `load.names_at`), and build
            // `imported_view` and the `import_target_declared` check in
            // `Module::compile_dynamic` strictly from the `sig`'s own imports. probe:
            // design/review-2026-12-12/repro/c-module-dyn-concurrent-names-poison.gx
            // (c-module-05)
            // 2026-12-13 gemini: Scrubbed guest ScopeNames under self.scope.lexical
            // right after load.keep_names in Module::compile_source (restoring
            // sig_names via Env::restore_names), and cleared stale names before
            // declare_module_site in Module::compile_dynamic so concurrent function
            // instances validate only sig's own imports; pin:
            // lang::cr_w2a::dyn_mod_concurrent_fn_instances_do_not_poison_scope_names
            load.keep_names(ctx.env.names_under(&self.scope.lexical));
            ctx.env.clear_names_under(&self.scope.lexical, None);
            if let Body::Dynamic { sig_names, .. } = &self.body {
                ctx.env.restore_names(sig_names);
            }
        }
        res
    }

    /// Compile the body. A static body is checked with its module
    /// statement (`typecheck0`), a loaded one here.
    fn compile_inner(&mut self, ctx: &mut CompileCtx, exprs: &[Expr]) -> Result<()> {
        let allow_builtins = matches!(self.body, Body::Static { .. });
        let mut filled: LPooled<Vec<ExprId>> = LPooled::take();
        let mut vals: LPooled<Vec<(ExprId, ArcStr, Type)>> = LPooled::take();
        let declared = declare_vals(
            &self.sig,
            exprs,
            Some(&ctx.env),
            allow_builtins,
            |t| matches!(t, Type::Ref(tr) if ctx.env.trait_of_ref(tr).is_some()),
            |name, parsed| {
                let t =
                    match self.sig_binds.get(name).and_then(|id| ctx.env.by_id.get(id)) {
                        Some(b) => b
                            .typ
                            .scope_refs_named(&self.scope.lexical, &mut LPooled::take()),
                        None => parsed
                            .scope_refs_named(&self.scope.lexical, &mut LPooled::take())
                            .rewrite_declared_args(&ctx.env)?,
                    };
                if allow_builtins {
                    t.seed_refs(&ctx.env);
                }
                Ok(t)
            },
            |bind_id, name, typ, ret_id| {
                vals.push((bind_id, name.clone(), typ.clone()));
                if let Some(id) = ret_id {
                    filled.push(id);
                }
            },
        )?;
        self.declared = (!filled.is_empty() || !vals.is_empty())
            .then(|| Box::new(DeclaredCheck { returns: filled, vals }));
        let exprs = declared.as_deref().map_or(exprs, |d| &d[..]);
        let flags = match self.body {
            Body::Static { .. } => self.flags,
            Body::Dynamic { .. } => self.flags | CFlag::NoBuiltins,
        };
        let dynamic = matches!(self.body, Body::Dynamic { .. });
        // a loaded body is checked as an input is, from its compile on
        let check = dynamic.then(bounds::Check::begin);
        let scope = self.scope.in_view(&self.loaded.env);
        let compiled = ctx.with_restored_mut(&mut self.loaded.env, |ctx| {
            if dynamic {
                ctx.env.declare_module_site(
                    &self.scope.lexical,
                    &self.spec.ori,
                    self.spec.pos,
                );
            }
            crate::node::compile_block_children(
                ctx,
                flags,
                &scope,
                self.top_id,
                true,
                exprs.iter(),
                true,
            )
        });
        let (nodes, catches) = match compiled {
            Ok(pair) => pair,
            Err(e) => {
                self.declared = None;
                return Err(e);
            }
        };
        (self.loaded.nodes, self.loaded.catches) = (nodes, catches);
        self.loaded.lets = node::Lets::wire(&mut self.loaded.nodes);
        self.loaded.runs = Runs::default();
        if let Some(check) = check {
            self.check_body(ctx)
                .and_then(|()| {
                    ctx.with_restored_mut(&mut self.loaded.env, |ctx| check.end(&ctx.env))
                })
                .and_then(|()| crate::check_pending_names(ctx))
                .map_err(|e| crate::resite_pending_name(ctx, e))?;
            self.proxy_lambda_defs(ctx);
            self.typecheck1_nodes(ctx)?;
        }
        export_sig(&mut ctx.env, &self.loaded.env, &self.scope, &self.sig);
        Ok(())
    }
}

/// When `typecheck0` fails on a body val whose spliced signature references a
/// type that the body shadows under the same name, explain that the two names
/// refer to different definitions.
fn shadowed_declared_val_note(
    body_env: &Env,
    declared_vals: &AHashMap<ExprId, (ArcStr, Type)>,
    err: &anyhow::Error,
) -> Option<CompactString> {
    let full = format_compact!("{err:#}");
    if full.contains("different definitions") {
        return None;
    }
    let leaf = format_compact!("{}", err.root_cause());
    let (lhs, rhs) = leaf.split_once("does not contain")?;
    fn walk(
        body_env: &Env,
        t: &Type,
        lhs: &str,
        rhs: &str,
        seen: &mut AHashSet<usize>,
    ) -> Option<CompactString> {
        ensure_sufficient(|| {
            if let Some(addr) = type_addr(t)
                && !seen.insert(addr)
            {
                return None;
            }
            if let Type::Ref(r) = t {
                let short = Path::basename(&*r.name.0).unwrap_or(&*r.name.0);
                if lhs.contains(short)
                    && rhs.contains(short)
                    && let Some(d_sig) = r.resolve_in(body_env)
                    && let Some(d_body) =
                        body_env.lookup_typedef(&r.scope, &r.name).ok().flatten()
                    && !same_typedef_decl(body_env, &d_sig, body_env, &d_body, &r.name)
                {
                    let s0 = describe_def(body_env, &r.name, d_sig.canonical_scope());
                    let s1 = describe_def(body_env, &r.name, d_body.canonical_scope());
                    return Some(format_compact!(
                        "the two {} are different definitions ({s0} and {s1})",
                        r.name
                    ));
                }
            }
            let mut found = None;
            t.for_each_child(&mut |c| {
                if found.is_none() {
                    found = walk(body_env, c, lhs, rhs, seen);
                }
            });
            found
        })
    }
    let mut seen: LPooled<AHashSet<usize>> = LPooled::take();
    for (name, decl_typ) in declared_vals.values() {
        if full.contains(&*format_compact!("val {name} is declared"))
            && let Some(note) = walk(body_env, decl_typ, lhs, rhs, &mut seen)
        {
            return Some(note);
        }
    }
    None
}

/// Fill the resolution cell of every `Type::Ref` reachable from `t` that
/// `check_sig` will read outside the body's env: every closed reference and
/// every open reference whose definition in `body_env` differs from what
/// `check_env` resolves, recursing into filled private definitions' parameter
/// bounds and bodies.
fn seed_body_refs(
    body_env: &Env,
    check_env: &Env,
    t: &Type,
    seen_nodes: &mut AHashSet<usize>,
    seen_cells: &mut AHashSet<usize>,
) {
    ensure_sufficient(|| {
        if let Some(addr) = type_addr(t)
            && !seen_nodes.insert(addr)
        {
            return;
        }
        match t {
            Type::Ref(tr) if seen_cells.insert(tr.cell_addr()) => {
                let closed = tr.params.iter().all(|p| p.tvar_free());
                let body_def =
                    body_env.lookup_typedef(&tr.scope, &tr.name).ok().flatten();
                let check_def =
                    check_env.lookup_typedef(&tr.scope, &tr.name).ok().flatten();
                let visible_outside = match (&body_def, &check_def) {
                    (Some(b), Some(c)) => {
                        same_typedef_decl(body_env, b, check_env, c, &tr.name)
                    }
                    (None, None) => {
                        body_env.lookup_trait(&tr.scope, &tr.name).ok().flatten()
                            == check_env.lookup_trait(&tr.scope, &tr.name).ok().flatten()
                    }
                    _ => false,
                };
                if closed || !visible_outside {
                    if let Some(r) = tr.resolve_in(body_env) {
                        if !visible_outside {
                            if let Some(td) = find_typedef(body_env, &r, &tr.name) {
                                for (_, c) in td.params().iter() {
                                    if let Some(c) = c {
                                        seed_body_refs(
                                            body_env, check_env, c, seen_nodes,
                                            seen_cells,
                                        );
                                    }
                                }
                            }
                            seed_body_refs(
                                body_env,
                                check_env,
                                r.typ(),
                                seen_nodes,
                                seen_cells,
                            );
                        }
                    } else {
                        let _ = tr.resolve_only_in(body_env);
                    }
                }
            }
            Type::TVar(tv) => {
                if let Some(b) = tv.binding() {
                    seed_body_refs(body_env, check_env, &b, seen_nodes, seen_cells);
                }
                for c in tv.cell_above().iter() {
                    seed_body_refs(body_env, check_env, c, seen_nodes, seen_cells);
                }
                for l in tv.cell_lower().iter() {
                    seed_body_refs(body_env, check_env, l, seen_nodes, seen_cells);
                }
            }
            _ => (),
        }
        t.for_each_child(&mut |c| {
            seed_body_refs(body_env, check_env, c, seen_nodes, seen_cells)
        });
    })
}

fn seed_module_body_refs(
    body_env: &Env,
    check_env: &Env,
    sig_binds: &Map<CompactString, BindId>,
    nodes: &[Node],
) {
    let mut seen_nodes: LPooled<AHashSet<usize>> = LPooled::take();
    let mut seen_cells: LPooled<AHashSet<usize>> = LPooled::take();
    for n in nodes.iter() {
        seed_body_refs(body_env, check_env, n.typ(), &mut seen_nodes, &mut seen_cells);
    }
    for (_, id, _) in implemented_vals(body_env, sig_binds, nodes).drain(..) {
        if let Some(b) = body_env.by_id.get(&id) {
            seed_body_refs(body_env, check_env, &b.typ, &mut seen_nodes, &mut seen_cells);
        }
    }
}

impl Module {
    /// Check the body's statements under the module's env, then the body
    /// against the signature.
    fn check_body(&mut self, ctx: &mut CompileCtx) -> Result<()> {
        let _profile = profile::phase(Phase::ModuleCheck);
        let Self {
            loaded: LoadedBody { env, nodes, catches, proxy, .. },
            body,
            top_id,
            scope,
            sig,
            sig_binds,
            sig_decls,
            declared,
            ..
        } = self;
        let check_env = match body {
            Body::Static { .. } => interface_env(&ctx.env, &scope.lexical, sig)?,
            Body::Dynamic { sig_env, .. } => {
                let mut e = ctx.env.clone();
                e.lexical = sig_env.clone();
                interface_env(&e, &scope.lexical, sig)?
            }
        };
        if matches!(body, Body::Static { .. }) {
            check_val_variables(&check_env, sig, sig_binds)?;
        }
        join_implemented_vals(ctx, sig_binds, nodes);
        let saved_returns = mem::take(&mut ctx.declared_returns);
        let saved_vals = mem::take(&mut ctx.declared_vals);
        if let Some(mut d) = declared.take() {
            ctx.declared_returns.extend(d.returns.drain(..));
            ctx.declared_vals.extend(d.vals.drain(..).map(|(id, n, t)| (id, (n, t))));
        }
        let checked = ctx.with_restored_mut(env, |ctx| -> Result<()> {
            if let Err(e) = super::typecheck0_statements(ctx, nodes, catches, false) {
                return Err(
                    match shadowed_declared_val_note(&ctx.env, &ctx.declared_vals, &e) {
                        Some(note) => Told::over(e, &note),
                        None => e,
                    },
                );
            }
            // the interface is checked outside the body's env, where a
            // type the body declares has no name: fill each closed name and
            // each body-private generic name before leaving the body's env
            seed_module_body_refs(&ctx.env, &check_env, sig_binds, nodes);
            Ok(())
        });
        ctx.declared_returns = saved_returns;
        ctx.declared_vals = saved_vals;
        checked?;
        let mut body_env = ctx.env.clone();
        body_env.lexical = env.clone();
        match body {
            Body::Static { .. } => check_sig(
                ctx,
                *top_id,
                proxy,
                scope,
                sig,
                sig_binds,
                &sig_decls.impls,
                &body_env,
                nodes,
            ),
            Body::Dynamic { sig_env, .. } => ctx.with_restored_mut(sig_env, |ctx| {
                check_sig(
                    ctx,
                    *top_id,
                    proxy,
                    scope,
                    sig,
                    sig_binds,
                    &sig_decls.impls,
                    &body_env,
                    nodes,
                )
            }),
        }
    }

    /// The compile task of a static body, which its statement checks in.
    pub(crate) fn static_task(&self) -> Option<TaskId> {
        match self.body {
            Body::Static { task } => Some(task),
            Body::Dynamic { .. } => None,
        }
    }

    /// Each signature binding outside the module, which a load
    /// publishes: a static body's are linked at its compile, a dynamic
    /// body's at each load.
    pub(crate) fn exports(&self, f: &mut dyn FnMut(BindId)) {
        let sig_env = match &self.body {
            Body::Static { .. } => {
                return self.loaded.proxy.iter().for_each(|p| f(p.outer));
            }
            Body::Dynamic { sig_env, .. } => sig_env,
        };
        let binds = |scope: &Scope| sig_env.binds.get(&scope.lexical);
        for (i, si) in self.sig.items.iter().enumerate() {
            match &si.kind {
                SigKind::Bind(BindSig { name, .. }) => {
                    binds(&self.scope)
                        .and_then(|m| m.get(name.name.as_str()))
                        .map(|id| f(*id));
                }
                SigKind::Impl(_) => binds(&self.scope.append_block("impl", i as u64))
                    .into_iter()
                    .flat_map(|m| m.iter())
                    .for_each(|(_, id)| f(*id)),
                _ => (),
            }
        }
    }

    /// Whether this dynamic module's `sig` imports a name or glob that can
    /// reach `b`.
    pub(crate) fn sig_may_import(&self, b: &crate::env::Bind) -> bool {
        let Body::Dynamic { sig_names, .. } = &self.body else {
            return false;
        };
        let in_chain = |anchor: &ModPath| {
            crate::mod_root(anchor) == crate::mod_root(&b.scope)
                && netidx_core::path::Path::is_parent(&*b.scope, &**anchor)
        };
        sig_names.into_iter().any(|(_, sn)| {
            sn.imports.into_iter().any(|(_, imp)| {
                imp.name == b.name
                    && (imp.scope == b.scope
                        || (imp.keyword_anchored && in_chain(&imp.scope)))
            }) || sn.globs.iter().any(|g| match g {
                crate::env::Glob::Module(mp) => *mp == b.scope,
                crate::env::Glob::Chain(mp) => in_chain(mp),
            })
        })
    }

    /// Map each signature `BindId` to its impl binding's `LambdaDef`, and
    /// to the builtin it names, so cross-module calls resolve statically.
    pub(crate) fn proxy_lambda_defs(&self, ctx: &mut CompileCtx) {
        // a dynamic body's outer bindings are rebound at each load, so a
        // call through one dispatches dynamically
        if let Body::Dynamic { .. } = self.body {
            return;
        }
        for Proxy { inner, outer, .. } in self.loaded.proxy.iter() {
            let hit = ctx.bind_to_lambda.contains_key(inner);
            if crate::dbgenv::gxdbg_resolve() {
                eprintln!("B2L-PROXY {inner:?} -> {outer:?} hit={hit}");
            }
            if let Some(fv) = ctx.bind_to_lambda.get(inner).cloned() {
                ctx.bind_to_lambda.insert(*outer, fv);
            }
            if let Some(info) = ctx.builtin_bindings.get(inner).cloned() {
                ctx.builtin_bindings.insert(*outer, info);
            }
        }
    }

    /// Run the children's `typecheck1` under the module's private env,
    /// its typedefs seeded there before (the check has ended) and after
    /// (for what elaboration defined), as the root's are.
    fn typecheck1_nodes(&mut self, ctx: &mut CompileCtx) -> Result<()> {
        let Self { loaded: LoadedBody { env, nodes, catches, .. }, scope, .. } = self;
        let _module = profile::module(&scope.lexical);
        ctx.with_restored_mut(env, |ctx| {
            ctx.env.seed_typedef_refs_under(&scope.lexical);
            let r = super::typecheck1_statements(ctx, nodes, catches, false);
            ctx.env.seed_typedef_refs_under(&scope.lexical);
            let seen = &mut LPooled::take();
            nodes.iter().for_each(|n| crate::seed_node_types(&ctx.env, n, seen));
            r
        })
    }

    fn clear_compiled(&mut self, ctx: &mut ExecCtx<'_>) {
        let set_aside = self.set_aside();
        self.retire(ctx, set_aside, Retire::Delete)
    }

    /// Take the compiled body out of the module and start its env again
    /// from the module statement's own: a replacement compiles into
    /// fresh names, as the first load did, while a failed compile lets
    /// the previous body be put back intact.
    fn set_aside(&mut self) -> LoadedBody {
        mem::replace(&mut self.loaded, LoadedBody::empty(self.base.clone()))
    }

    /// Put a set-aside body back where it was: the load that would
    /// replace it failed, so it runs on.
    fn put_back(&mut self, body: LoadedBody) {
        self.loaded = body;
    }

    /// Tear down a set-aside body: one a reload replaced, one deleted
    /// with its module, or a failed compile being rolled back. A dynamic
    /// load retires whole: its private abstract types and core hook sites
    /// are unregistered immediately, and `reload_var` wakes any standing
    /// call sites bound to its functions so they tear down too.
    fn retire(&self, ctx: &mut ExecCtx<'_>, body: LoadedBody, kind: Retire) {
        let LoadedBody { mut env, nodes, proxy, .. } = body;
        let dynamic = matches!(self.body, Body::Dynamic { .. });
        let load = own_load(&self.base, &env).cloned();
        let retired = load.as_ref().map(|l| l.retire());
        for Proxy { inner, outer, .. } in proxy.iter() {
            ctx.unref_var(*inner, self.top_id);
            ctx.unref_var(*outer, self.top_id);
        }
        if !dynamic && matches!(kind, Retire::Delete) {
            for p in proxy.iter().filter(|p| p.private_inner) {
                ctx.static_callees.keep(p.inner, p.outer)
            }
        }
        // the body's nodes let go of the variables their bindings are
        // while those still are
        ctx.with_restored_mut(&mut env, |ctx| {
            for mut n in nodes {
                n.delete(ctx)
            }
        });
        if let Some((own_types, own_places)) = retired {
            ctx.env.block_types.remove_module_loads(&own_places);
            if !matches!(kind, Retire::Rollback) {
                for id in &own_types {
                    ctx.env.abstract_reps.remove(id);
                }
                if !own_types.is_empty() {
                    super::coretraits::drop_sites(ctx, |_, _, id| {
                        own_types.contains(&id)
                    });
                }
            }
        }
        if let Some(load) = load
            && !matches!(kind, Retire::Rollback)
        {
            ctx.deliver(load.reload_var(), TagValue::fired(Value::Null), Notify::Roots);
        }
        for Proxy { inner, outer, private_inner } in proxy {
            if !private_inner {
                continue;
            }
            if dynamic || !matches!(kind, Retire::Delete) {
                // what the body wrote through its binding and has not
                // landed goes with it, a reference to it alive or not
                ctx.rt.forget_writes(inner);
                ctx.static_callees.unjoin(inner, outer)
            } else {
                ctx.part_deleted_pair(inner, outer)
            }
        }
        ctx.sync_var_aliases()
    }

    fn sleep_nodes(&mut self, ctx: &mut ExecCtx<'_>) {
        let LoadedBody { env, nodes, .. } = &mut self.loaded;
        ctx.with_restored_mut(env, |ctx| {
            for n in nodes.iter_mut() {
                n.sleep(ctx);
            }
        });
    }
}

impl Update for Module {
    /// A static body's statements take their definition's types, as a
    /// block's do; its signature is checked against them again.
    fn typecheck0_instance(
        &mut self,
        ctx: &mut CompileCtx,
        types: &mut crate::node::lambda::InstanceTypes,
    ) -> Result<()> {
        // the check judged a dynamic module's signature and source: an
        // instance types the source from its rows
        let task = match &mut self.body {
            // XCR gemini for gemini: [bug/high] `Module::typecheck0_instance` returns
            // early for `Body::Dynamic` after checking `source`, omitting the
            // `check_sig_decls` pass that `Module::typecheck0` runs in `sig_env`. The
            // write-once `TypeRef` resolution cells on the instance's `sig_binds` stay
            // open, so when `Module::compile_source` -> `declare_vals` later copies
            // those types onto guest bindings, any prelude or outer type such as
            // `Number` resolves inside the guest's `imported_view` (which has no
            // prelude) and fails to load with `undefined type`, whereas the identical
            // dynamic module at top level loads cleanly. Restore `sig_env` and run
            // `check_sig_decls` (or seed interface `TypeRef`s via
            // `check_interface_names`) for `Body::Dynamic` in
            // `Module::typecheck0_instance`, matching `Module::typecheck0`. probe:
            // design/review-2026-12-12/repro/c-module-dyn-in-fn-unseeded-sig.gx
            // (c-module-07)
            // 2026-12-13 gemini: Ran check_sig_decls and
            // sig_traits.typecheck0_instance under sig_env for Body::Dynamic in
            // Module::typecheck0_instance so dynamic modules inside function instances
            // seed write-once TypeRef cells on sig_binds just as top-level
            // Module::typecheck0 does; pin:
            // lang::cr_w2a::dyn_module_inside_fn_seeds_sig_typerefs
            Body::Dynamic { source, sig_env, sig_traits, .. } => {
                ctx.with_restored_mut(sig_env, |ctx| {
                    check_sig_decls(
                        &ctx.env,
                        &self.scope.lexical,
                        &self.sig,
                        &self.sig_binds,
                        &self.sig_decls.impls,
                        None,
                        &self.loaded.nodes,
                    )?;
                    for n in sig_traits.iter_mut() {
                        wrap!(n, n.typecheck0_instance(ctx, types))?;
                    }
                    Ok(())
                })
                .at(&self.spec)?;
                return wrap!(source, source.typecheck0_instance(ctx, types));
            }
            Body::Static { task } => *task,
        };
        let _task = InTask::enter(task);
        let Self {
            loaded: LoadedBody { env, nodes, catches, proxy, .. },
            top_id,
            scope,
            sig,
            sig_binds,
            sig_decls,
            ..
        } = self;
        let check_env = interface_env(&ctx.env, &scope.lexical, sig)?;
        join_implemented_vals(ctx, sig_binds, nodes);
        ctx.with_restored_mut(env, |ctx| -> Result<()> {
            super::typecheck_in_order(ctx, nodes, catches, false, |n, ctx| {
                n.typecheck0_instance(ctx, types)
            })?;
            seed_module_body_refs(&ctx.env, &check_env, sig_binds, nodes);
            Ok(())
        })
        .and_then(|()| {
            let mut body_env = ctx.env.clone();
            body_env.lexical = env.clone();
            check_sig(
                ctx,
                *top_id,
                proxy,
                scope,
                sig,
                sig_binds,
                &sig_decls.impls,
                &body_env,
                nodes,
            )
        })
        .with_context(|| format_compact!("compiling module {}", scope.lexical))?;
        self.proxy_lambda_defs(ctx);
        Ok(())
    }

    fn for_each_child<'a>(&'a self, f: &mut dyn FnMut(&'a Node)) {
        if let Body::Dynamic { source, sig_traits, .. } = &self.body {
            f(source);
            sig_traits.iter().for_each(&mut *f);
        }
        self.loaded.nodes.iter().for_each(f)
    }

    fn for_each_child_mut(&mut self, f: &mut dyn FnMut(&mut Node)) {
        if let Body::Dynamic { source, sig_traits, .. } = &mut self.body {
            f(source);
            sig_traits.iter_mut().for_each(&mut *f);
        }
        self.loaded.nodes.iter_mut().for_each(f)
    }

    fn image_encode(&self, buf: &mut ImageBuf) -> Result<(), PackError> {
        // A load declares its names in `env`, which `base` no longer
        // says: an image is written before any cycle, so no body has
        // loaded and the two are one.
        if let Body::Dynamic { .. } = &self.body
            && !self.loaded.nodes.is_empty()
        {
            return Err(PackError::Application(image::NOT_QUIESCENT));
        }
        put_tag(NodeTag::Module, buf);
        self.spec.encode(buf)?;
        image::flags_encode(self.flags, buf)?;
        match &self.body {
            Body::Static { .. } => 0u8.encode(buf)?,
            Body::Dynamic {
                source,
                sig_env,
                sig_traits,
                sig_names: _,
                reload_var: _,
            } => {
                1u8.encode(buf)?;
                source.image_encode(buf)?;
                image::lexical_encode(sig_env, buf)?;
                encode_nodes(sig_traits, buf)?;
            }
        }
        image::lexical_encode(&self.loaded.env, buf)?;
        SharedMap(self.sig_binds.clone()).encode(buf)?;
        self.sig_decls.traits.encode(buf)?;
        self.sig_decls.impls.encode(buf)?;
        self.sig.encode(buf)?;
        image::scope_encode(&self.scope, buf)?;
        self.loaded.proxy.encode(buf)?;
        encode_nodes(&self.loaded.nodes, buf)?;
        image::slice_encode(&self.loaded.catches, buf)?;
        self.loaded.runs.image_encode(buf)?;
        self.top_id.encode(buf)
    }

    fn update(&mut self, ctx: &mut ExecCtx<'_>) -> &TagValue {
        let woke = self.slept.take();
        let mut compiled = false;
        let mut primed: LPooled<Vec<BindId>> = LPooled::take();
        let mut src_tag = Tag::FIRED;
        let mut bottom = false;
        let mut failed = None;
        let src = match &mut self.body {
            Body::Static { .. } => None,
            Body::Dynamic { source, sig_traits, .. } => {
                for n in sig_traits.iter_mut() {
                    n.update(ctx);
                }
                let tv = source.update(ctx);
                let tag = tv.tag();
                if !tag.triggers() {
                    None
                } else if tag.is_bottom() {
                    // a taint placeholder never compiles or tears down; the
                    // loaded body runs on
                    bottom = true;
                    None
                } else {
                    Some((tv.value_cloned(), tag))
                }
            }
        };
        if let Some((v, tag)) = src {
            src_tag = tag;
            // a source that is no program reports, and the last good load
            // runs on
            match v {
                Value::String(s) => {
                    let mut set_aside = self.set_aside();
                    let res = self.compile_source(ctx, s, &mut set_aside);
                    // the new body's references reach the runtime first: an
                    // unref cancels a reference still pending for the same
                    // (variable, reader), so retiring the old body first would
                    // cancel the new one's
                    ctx.apply_deferred();
                    match res {
                        Err(e) => {
                            self.put_back(set_aside);
                            failed = Some(errf!(ERR_TAG, "compile error {e:?}"))
                        }
                        Ok(()) => {
                            self.retire(ctx, set_aside, Retire::Reload);
                            compiled = true
                        }
                    }
                }
                v => {
                    failed = Some(errf!(ERR_TAG, "unexpected {}", crate::typ::Naked(&v)))
                }
            }
        }
        if compiled {
            ctx.core_hook_sites.lock().reloaded();
            // prime the fresh nodes' external refs from the store: the
            // events that carried those values are long gone
            let mut refs = Refs::default();
            for n in self.loaded.nodes.iter() {
                n.refs(&mut refs);
            }
            refs.with_external_refs(|id| {
                if let Some(v) = ctx.rt.store_value(&id)
                    && ctx.try_publish(id, TagValue::fired(v)).is_ok()
                {
                    primed.push(id)
                }
            });
        }
        let view = if compiled { View::Birth } else { View::Cycle };
        ctx.under(view, |ctx| {
            self.loaded.runs.update(
                ctx,
                &mut self.loaded.nodes,
                &self.loaded.catches,
                true,
            )
        });
        if node::Lets::take_mark(&self.loaded.lets) {
            self.reraised = true;
            self.around.iter().for_each(node::Lets::mark)
        }
        // a prime is for the fresh body alone: left, it would fire readers
        // later in the cycle, and a forked merge would requeue it
        for id in primed.drain(..) {
            ctx.event.variables.remove(&id);
        }
        // a trait default's binding is shared by every impl it serves, so
        // each impl's method binding takes its production
        for Proxy { inner, outer, private_inner } in &self.loaded.proxy {
            if *private_inner {
                continue;
            }
            let tv = match ctx.event.variables.get(inner).cloned() {
                Some(tv) => tv,
                // it may have produced long before this load

                // XCR gemini for gemini: [bug/high] `Module::update` falls back to
                // `ctx.rt.store_value(inner)` for non-private trait-default `Proxy`
                // entries only when `compiled` is `true`, which holds only on a dynamic
                // module's load cycle. When a static interface module activates in a
                // cycle after a non-lambda trait default method already produced its
                // value (for example inside a `select` arm entered on cycle 2),
                // `ctx.event.variables.get(inner)` is `None`, so `outer` is never
                // primed and trait calls on firing arguments remain bottom forever.
                // Fall back to `ctx.rt.store_value(inner)` for non-private proxies
                // whenever `compiled || ctx.rt.store_value(outer).is_none()` (or track
                // priming on module activation/wake). probe:
                // design/review-2026-12-12/repro/c-module-static-default-proxy-unprimed.sh
                // (c-module-10)
                // 2026-12-13 gemini: Added slept: WakeBit on Module and updated
                // Module::update's non-private proxy relay to prime from
                // store_value(inner) whenever compiled || store_value(outer).is_none() and
                // refresh quietly (Tag::MOVED) on wake when inner changed; pin:
                // lang::cr_w2a::static_interface_non_lambda_trait_default_primed_on_late_select_arm
                None if woke && !ctx.event.born() => {
                    match (ctx.rt.store_value(inner), ctx.rt.store_value(outer)) {
                        (Some(v), Some(cur)) if v != cur => {
                            TagValue::tagged(v.clone(), Tag::MOVED)
                        }
                        (Some(v), None) => TagValue::tagged(v.clone(), Tag::MOVED),
                        (None, Some(_)) => TagValue::tagged(
                            Value::Null,
                            Tag::STALE_BOTTOM.moved_if(true),
                        ),
                        _ => continue,
                    }
                }
                None if compiled || ctx.rt.store_value(outer).is_none() => {
                    match ctx.rt.store_value(inner) {
                        Some(v) => TagValue::fired(v.clone()),
                        None => continue,
                    }
                }
                None => continue,
            };
            ctx.deliver(*outer, tv, Notify::Roots);
        }
        if let Some(e) = failed {
            self.resident.set(TagValue::tagged(e, src_tag))
        } else if bottom {
            self.resident.set(TagValue::tagged(Value::Null, Tag::FRESH_BOTTOM))
        } else if compiled {
            self.resident.set(TagValue::tagged(Value::Null, src_tag))
        } else {
            self.resident.ride()
        }
    }

    fn delete(&mut self, ctx: &mut ExecCtx<'_>) {
        let reload_var = match &mut self.body {
            Body::Static { .. } => None,
            Body::Dynamic { source, reload_var, .. } => {
                source.delete(ctx);
                Some(*reload_var)
            }
        };
        // XCR gemini for gemini: [bug/high] `Module::delete` guards `ctx.keep_trait`
        // with `if reload_var.is_none()`, skipping kept-trait registration for dynamic
        // modules' `sig` traits. Because a dynamic module's `sig` lives in the
        // enclosing host scope rather than inside the dynamic load, live host functions
        // calling `m::T::m(x)` with a host `impl m::T` are not retired when `mod m
        // dynamic` is deleted; `sig_decls.unregister` removes `m::T` from `trait_defs`,
        // so later calls pass `typecheck0` and fail `typecheck1` elaboration with
        // `trait method call through an unknown trait`, whereas deleting an equivalent
        // static module works. Gate `ctx.keep_trait` on
        // `ctx.env.lexical.load.own.is_none()` instead, and for `Body::Dynamic` clear
        // compiled/retired dynamic impls before calling `ctx.keep_trait` for each `sig`
        // trait with empty splice bindings. probe:
        // design/review-2026-12-12/repro/t-env-b-dyn-mod-delete-skips-keep-trait.sh
        // (t-env-b-06)
        // 2026-12-13 gemini: Gated Module::delete's ctx.keep_trait on
        // ctx.env.lexical.load.own.is_none() and kept Body::Dynamic sig traits after
        // clear_compiled with empty splice bindings; pin: graphix-tests
        // lang::modules::deleted_dynamic_module_keeps_sig_trait_for_host_closure.
        let keep_sig_traits = ctx.env.lexical.load.own.is_none();
        if reload_var.is_none() && keep_sig_traits {
            for def in self.sig_decls.traits.iter() {
                let body = self.loaded.env.binds.get(&def.path);
                let names = def.methods.iter().map(|m| m.name.as_str());
                let splice = names.chain([TraitDef::ANCHOR]).filter_map(|n| body?.get(n));
                ctx.keep_trait(def, splice.copied())
            }
        }
        self.clear_compiled(ctx);
        if let Some(reload_var) = reload_var {
            ctx.rt.store_release(&reload_var);
        }
        if reload_var.is_some() {
            for im in self.sig_decls.impls.iter() {
                ctx.env.unregister_impl(im);
            }
            if keep_sig_traits {
                for def in self.sig_decls.traits.iter() {
                    let live_def = ctx
                        .env
                        .trait_defs
                        .get(&def.id)
                        .cloned()
                        .unwrap_or_else(|| def.clone());
                    let has_host_impls =
                        ctx.env.impls.get(&live_def.id).is_some_and(|l| !l.is_empty())
                            || ctx.env.has_kept_impls(live_def.id, live_def.anchor);
                    let has_default =
                        live_def.methods.iter().any(|m| m.default.is_some());
                    if has_host_impls || has_default {
                        ctx.keep_trait(&live_def, std::iter::empty())
                    }
                }
            }
            if let Body::Dynamic { sig_traits, .. } = &mut self.body {
                for n in sig_traits.iter_mut() {
                    n.delete(ctx);
                }
            }
            for def in self.sig_decls.traits.iter() {
                ctx.env.unrecord_trait(def);
            }
        } else {
            self.sig_decls.unregister(&mut ctx.env);
        }
        if self.sig_decls.impls.iter().any(|im| CoreTrait::of_id(im.trait_id).is_some()) {
            super::coretraits::drop_sites(ctx, |env, of, id| {
                self.sig_decls
                    .impls
                    .iter()
                    .any(|im| CoreTrait::of_id(im.trait_id) == Some(of))
                    && !env.implements(of, id)
            });
        }
        let SigDecls { traits, impls } = &self.sig_decls;
        let methods = impls.iter().flat_map(|im| im.methods.iter());
        for (_, id) in self.sig_binds.iter().chain(methods) {
            ctx.delete_binding(*id)
        }
        for id in traits.iter().flat_map(|def| def.dispatchers()) {
            ctx.delete_dispatcher(id)
        }
        let own = match &self.body {
            Body::Static { .. } => Some(crate::env::InputHold::default()),
            Body::Dynamic { .. } => self.loaded.env.input.clone(),
        };
        ctx.env.clear_names_under(&self.scope.lexical, own.as_ref());
        ctx.env.unbind_lexical_under(&self.scope.lexical);
    }

    fn unregister(&mut self, ctx: &mut ExecCtx<'_>) {
        self.for_each_child_mut(&mut |c| c.unregister(ctx));
        self.sig_decls.unregister(&mut ctx.env)
    }

    fn sleep(&mut self, ctx: &mut ExecCtx<'_>) {
        self.slept.set();
        if let Body::Dynamic { source, sig_traits, .. } = &mut self.body {
            source.sleep(ctx);
            for n in sig_traits.iter_mut() {
                n.sleep(ctx);
            }
        }
        self.sleep_nodes(ctx);
    }

    fn spec(&self) -> &Expr {
        &self.spec
    }

    fn typ(&self) -> &Type {
        match &self.body {
            Body::Static { .. } => {
                self.loaded.nodes.last().map(|n| n.typ()).unwrap_or(Type::BOTTOM)
            }
            Body::Dynamic { .. } => &DYNAMIC_TYP,
        }
    }

    fn typecheck0(&mut self, ctx: &mut CompileCtx) -> Result<()> {
        match &mut self.body {
            Body::Dynamic { source, sig_env, sig_traits, .. } => {
                ctx.with_restored_mut(sig_env, |ctx| {
                    check_sig_decls(
                        &ctx.env,
                        &self.scope.lexical,
                        &self.sig,
                        &self.sig_binds,
                        &self.sig_decls.impls,
                        None,
                        &self.loaded.nodes,
                    )?;
                    for n in sig_traits.iter_mut() {
                        wrap!(n, n.typecheck0(ctx))?;
                    }
                    Ok(())
                })
                .at(&self.spec)?;
                wrap!(source, source.typecheck0(ctx))?;
                let t = Type::Primitive(Typ::String | Typ::Error);
                wrap!(source, t.check_contains(&ctx.env, source.typ()))?;
            }
            Body::Static { task } => {
                let task_id = *task;
                let task = InTask::enter(task_id);
                let _module = profile::module(&self.scope.lexical);
                let writes = OwnWrites::enter(task_id);
                let saved_reads = ctx.holder_reads.take();
                let (checked, solved) =
                    bounds::in_task(bounds::checking(), Keeps::Before(task_id), || {
                        self.check_body(ctx)
                    });
                ctx.holder_reads = saved_reads;
                let res = match (checked, writes.foreign()) {
                    (res, None) => res,
                    (res, Some(w)) => {
                        // a body that checks is refused where it wrote
                        let wrote = w.statement().and_then(|i| self.loaded.nodes.get(i));
                        let shown = res.as_ref().err().and_then(shown_in);
                        let shown = shown.or(wrote.map(|n| &n.spec().ori));
                        let shown = shown.unwrap_or(&self.spec.ori);
                        let m = format_compact!(
                            "the check decides a type the code around the module \
                             left open: {}",
                            decided_binds(ctx, &self.scope.lexical, shown, &w)
                        );
                        match (res, wrote) {
                            (Ok(()), Some(n)) => Err(anyhow!("{m}")).at(n.spec()),
                            (Ok(()), None) => Err(anyhow!("{m}")),
                            (Err(e), _) => Err(Told::over(e, &m)),
                        }
                    }
                };
                drop((writes, task));
                if let Some(solved) = solved {
                    bounds::absorb(solved)
                }
                res.with_context(|| {
                    format_compact!("compiling module {}", self.scope.lexical)
                })?;
            }
        }
        self.proxy_lambda_defs(ctx);
        Ok(())
    }

    fn typecheck1(&mut self, ctx: &mut CompileCtx) -> Result<()> {
        self.declared = None;
        if let Body::Dynamic { source, sig_env, sig_traits, .. } = &mut self.body {
            wrap!(source, source.typecheck1(ctx))?;
            ctx.with_restored_mut(sig_env, |ctx| -> Result<()> {
                for n in sig_traits.iter_mut() {
                    wrap!(n, n.typecheck1(ctx))?;
                }
                Ok(())
            })?;
        }
        self.typecheck1_nodes(ctx)
    }

    fn view(&self) -> crate::NodeView<'_> {
        crate::NodeView::Module(self)
    }

    fn fuse(&mut self, ctx: &mut CompileCtx) -> Result<Option<Node>> {
        // A dynamic module's loaded body compiles and fuses at run time
        // (`compile_source`); fuse any pre-compiled `sig` trait defaults here.
        let _module = profile::module(&self.scope.lexical);
        // XCR gemini for gemini: [bug/high] `Module::fuse` fuses `sig_traits` and
        // `self.loaded.nodes` but omits `Body::Dynamic::source`. Fusable expressions
        // inside a dynamic module's `source` expression are never fused, and any valid
        // `#[native]` expression inside `source` fails `check_attribute_census` under
        // JIT (`attribute in a position the fusion pass cannot check`) while `--check`
        // and `--no-fusion` accept and run it cleanly, causing an `interp != jit`
        // divergence. Match `Body::Dynamic { source, sig_traits, .. }` in
        // `Module::fuse` and call `fusion::fuse(source, ctx)?` alongside `sig_traits`.
        // probe: design/review-2026-12-12/repro/c-module-fuse-skips-dyn-source.gx
        // (c-module-08)
        // 2026-12-13 gemini: Fused Body::Dynamic::source in the enclosing env
        // alongside sig_traits (in sig_env) inside Module::fuse so dynamic module
        // source expressions fuse and satisfy #[native] census checks; pin:
        // lang::cr_w2a::dyn_mod_source_native_attr_fuses_under_jit
        if let Body::Dynamic { source, sig_env, sig_traits, .. } = &mut self.body {
            crate::fusion::fuse(source, ctx)?;
            ctx.with_restored_mut(sig_env, |ctx| -> Result<()> {
                for n in sig_traits.iter_mut() {
                    crate::fusion::fuse(n, ctx)?;
                }
                Ok(())
            })?;
        }
        for child in self.loaded.nodes.iter_mut() {
            crate::fusion::fuse(child, ctx)?;
        }
        Ok(None)
    }
}

/// The file `e` is reported in: its site's, or the one a parse or an
/// interface item placed it in.
fn shown_in(e: &anyhow::Error) -> Option<&Arc<Origin>> {
    match e.downcast_ref::<ErrorSite>() {
        Some(site) => Some(&site.expr().ori),
        None => e.downcast_ref::<ParserContext>().map(|p| &p.ori),
    }
}

/// The bindings around `module` whose types hold what its check wrote,
/// by position, for a refusal reported in `at`: each named with its file
/// where that is not `at`'s. A binding a lowering made (a definition's
/// own throws) is never named.
fn decided_binds(
    ctx: &CompileCtx,
    module: &ModPath,
    at: &Origin,
    w: &ForeignWrite,
) -> CompactString {
    let mut lowered = false;
    let mut held: LPooled<Vec<(bool, crate::SourcePosition, &str, &Source)>> = ctx
        .env
        .by_id
        .iter()
        .map(|(_, b)| b)
        .filter(|b| {
            b.scope != *module
                && Path::is_parent(&*b.scope.0, &*module.0)
                && w.held_by(&b.typ)
        })
        .filter(|b| {
            let named = !crate::is_lowered(&b.name);
            lowered |= !named;
            named
        })
        .map(|b| {
            let src = &b.ori.source;
            (*src != at.source, b.pos, b.name.as_str(), src)
        })
        .collect();
    held.sort_by(|a, b| (a.0, a.1, a.2).cmp(&(b.0, b.1, b.2)));
    held.dedup();
    let mut out = CompactString::new("");
    for (i, (elsewhere, pos, name, src)) in held.iter().take(3).enumerate() {
        let sep = if i == 0 { "annotate " } else { ", " };
        let _ = write!(out, "{sep}`{name}` (line {}, column {}", pos.line, pos.column);
        let _ = if *elsewhere { write!(out, " in {src})") } else { write!(out, ")") };
    }
    match (out.is_empty(), lowered) {
        (false, _) => (),
        (true, true) => out.push_str(
            "an error the module raises reaches the function around it, whose \
             throws only its own check may decide: catch it inside the module",
        ),
        (true, false) => out.push_str("annotate the binding it decides"),
    }
    out
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::ide::{Ide, IdeMode};
    use arcstr::literal;
    use parking_lot::Mutex;

    #[test]
    fn lsp_records_type_sig_impl_link_and_script_val_type_refs() -> Result<()> {
        let mut state = crate::rt::GXRt::new_state()?;
        let ide = Arc::new(Mutex::new(Ide::default()));
        state.cx.env.ide = IdeMode::Lsp(Some(ide.clone()));
        let sig_ori = Origin::new(
            None,
            Source::File("foo.gxi".into()),
            literal!("type T;\nval f: fn(x: T) -> T;\n"),
        );
        let impl_ori = Origin::new(
            None,
            Source::File("foo.gx".into()),
            literal!("type T = Abstract<i64>;\nlet f = |x: T| x;\n"),
        );
        let sig = parser::parse_sig(sig_ori.clone())?;
        let body = add_interface_modules(parser::parse(impl_ori.clone())?, &sig);
        let mut wrapped = Expr::new(
            ExprKind::Block { exprs: body.clone() },
            crate::SourcePosition { line: 1, column: 1 },
        );
        wrapped.ori = Arc::new(impl_ori.clone());
        let _node = crate::compile_script(
            &mut state.view(),
            CFlag::CheckOnly.into(),
            &Scope::root(),
            wrapped,
            &body,
            Some(&sig),
        )?;
        let ide = ide.lock();
        assert!(
            ide.type_sig_links.iter().any(|l| {
                l.name == "T"
                    && l.sig_ori.source == sig_ori.source
                    && l.impl_ori.source == impl_ori.source
            }),
            "expected TypeSigImplLink for T, got {:?}",
            ide.type_sig_links
        );
        assert_eq!(
            ide.type_refs
                .iter()
                .filter(|r| r.canonical_name == "T" && r.ori.source == sig_ori.source)
                .count(),
            2,
            "expected two TypeRefSites for T in script .gxi val signature, got {:?}",
            ide.type_refs
        );
        Ok(())
    }

    #[test]
    fn module_delete_clears_scope_names() -> Result<()> {
        let mut state = crate::rt::GXRt::new_state()?;
        let src = literal!(
            "let x = 1; \
             mod m dynamic { \
                 sig { use super::x; val y: i64 }; \
                 source \"let y = x\" \
             }"
        );
        let ori = Origin::new(None, Source::Unspecified, src);
        let exprs = parser::parse(ori)?;
        let mut nodes = Vec::new();
        for e in exprs.iter() {
            let n = crate::compile(
                &mut state.view(),
                BitFlags::empty(),
                &Scope::root(),
                e.clone(),
            )?;
            nodes.push(n);
        }
        let m_scope = ModPath::from(["m"]);
        assert!(
            state.cx.env.names.contains_key(&m_scope),
            "expected ScopeNames entry for /m before delete"
        );
        nodes.pop().unwrap().delete(&mut state.view());
        assert!(
            !state.cx.env.names.contains_key(&m_scope),
            "expected Module::delete to clear ScopeNames entry for /m"
        );
        // Compiling a fresh module at /m must not inherit stale `use super::x`
        // from the deleted module.
        let src2 = literal!(
            "mod m dynamic { \
                 sig { val x: i64; val y: i64 }; \
                 source \"let x = 2; let y = x\" \
             }"
        );
        let ori2 = Origin::new(None, Source::Unspecified, src2);
        let exprs2 = parser::parse(ori2)?;
        let _n2 = crate::compile(
            &mut state.view(),
            BitFlags::empty(),
            &Scope::root(),
            exprs2[0].clone(),
        )?;
        Ok(())
    }

    #[test]
    fn script_sig_refuses_body_typedef_shadow_and_accepts_linked_repeated_head_impl()
    -> Result<()> {
        // c-module-02: script .gx shadowing a glob-imported type written in .gxi via `use`
        let mut state = crate::rt::GXRt::new_state()?;
        let base_ori = Origin::new(None, Source::Unspecified, literal!("type Num = i64"));
        let base_exprs = parser::parse(base_ori)?;
        let base_mod = Expr::new(
            ExprKind::Module {
                name: crate::expr::Name::from(literal!("base")),
                value: Arc::new(ModuleKind::Resolved {
                    exprs: base_exprs,
                    sig: None,
                    from_interface: false,
                }),
            },
            crate::SourcePosition { line: 1, column: 1 },
        );
        let _ = crate::compile(
            &mut state.view(),
            BitFlags::empty(),
            &Scope::root(),
            base_mod,
        )?;
        state.cx.env.package_roots.insert(literal!("base"));
        let other_ori =
            Origin::new(None, Source::Unspecified, literal!("type Num = string"));
        let other_exprs = parser::parse(other_ori)?;
        let other_mod = Expr::new(
            ExprKind::Module {
                name: crate::expr::Name::from(literal!("other")),
                value: Arc::new(ModuleKind::Resolved {
                    exprs: other_exprs,
                    sig: None,
                    from_interface: false,
                }),
            },
            crate::SourcePosition { line: 1, column: 1 },
        );
        let _ = crate::compile(
            &mut state.view(),
            BitFlags::empty(),
            &Scope::root(),
            other_mod,
        )?;
        state.cx.env.package_roots.insert(literal!("other"));
        let sig_ori = Origin::new(
            None,
            Source::File("foo.gxi".into()),
            literal!("use base::*;\nval g: fn(x: Num) -> string;\n"),
        );
        let impl_ori = Origin::new(
            None,
            Source::File("foo.gx".into()),
            literal!("use other::Num;\nlet g = |x: Num| x;\n0\n"),
        );
        let sig = parser::parse_sig(sig_ori)?;
        let body = add_interface_modules(parser::parse(impl_ori.clone())?, &sig);
        let mut wrapped = Expr::new(
            ExprKind::Block { exprs: body.clone() },
            crate::SourcePosition { line: 1, column: 1 },
        );
        wrapped.ori = Arc::new(impl_ori);
        let err = crate::compile_script(
            &mut state.view(),
            CFlag::CheckOnly.into(),
            &Scope::root(),
            wrapped,
            &body,
            Some(&sig),
        )
        .unwrap_err();
        let msg = format!("{err:#}");
        assert!(
            msg.contains("means one type in this module's interface and another in its implementation"),
            "expected one-meaning refusal, got: {msg}"
        );

        // t-contains-08: script .gxi with repeated head param `Pair<'a, 'a>` alongside
        // earlier disjoint `impl T for Pair<i64, string>`
        let mut state = crate::rt::GXRt::new_state()?;
        let sig_ori = Origin::new(
            None,
            Source::File("pair.gxi".into()),
            literal!(
                "type Pair<'a, 'b> = Abstract<('a, 'b)>;\n\
                 trait T { val m: fn(self) -> string };\n\
                 impl<'a> T for Pair<'a, 'a>;\n"
            ),
        );
        let impl_ori = Origin::new(
            None,
            Source::File("pair.gx".into()),
            literal!(
                "impl T for Pair<i64, string> { let m = |_| \"I64_STR\" };\n\
                 impl<'a> T for Pair<'a, 'a> { let m = |_| \"SAME\" };\n\
                 0\n"
            ),
        );
        let sig = parser::parse_sig(sig_ori)?;
        let body = add_interface_modules(parser::parse(impl_ori.clone())?, &sig);
        let mut wrapped = Expr::new(
            ExprKind::Block { exprs: body.clone() },
            crate::SourcePosition { line: 1, column: 1 },
        );
        wrapped.ori = Arc::new(impl_ori);
        let _node = crate::compile_script(
            &mut state.view(),
            CFlag::CheckOnly.into(),
            &Scope::root(),
            wrapped,
            &body,
            Some(&sig),
        )?;
        Ok(())
    }
}
