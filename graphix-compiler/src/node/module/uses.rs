use crate::{
    CFlag, CompileCtx, Node, PendingImport, Scope,
    env::{
        ChangesLater, Env, Glob, ImportEntry, ListModule, OpenList, Redeclared,
        Unsettled, UseAnchor, UseSite, WaitingGlob, WaitingUse,
    },
    expr::{
        At, CatchRole, Expr, ExprKind, ModPath, ModuleKind, Name, Origin, SeqKind, Sig,
        SigKind, UseItem, seq::SEQ_READS,
    },
    ide::ModuleRefSite,
    node::Nop,
    stack::ensure_sufficient,
    typ::Type,
};
use ahash::AHashMap;
use anyhow::{Result, bail};
use arcstr::ArcStr;
use compact_str::{CompactString, format_compact};
use enumflags2::BitFlags;
use netidx_core::path::Path;
use netidx_value::Value;
use poolshark::local::LPooled;
use smallvec::SmallVec;
use triomphe::Arc;

/// What one item of a `use` installs.
enum UseInstall {
    Glob(Glob),
    Import {
        key: CompactString,
        entry: ImportEntry,
    },
    /// Nothing: the prelude provides it.
    Nothing,
}

/// The glob the `use` item `item` installs at `scope`; `None` when it
/// is no glob.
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
        Some(UseAnchor::Chain(a)) => Glob::Chain(ModPath(Path::from(ArcStr::from(a)))),
        Some(UseAnchor::Module(m)) => Glob::Module(m),
    }))
}

/// Each module `e` declares at the level of the list it is a statement of:
/// the statement itself when it is a `mod`, and a dynamic module written
/// where a value is (`let st = mod foo dynamic { .. }`, a call's argument,
/// a dynamic module's source). What opens a scope of its own declares at
/// that scope's level, and is not entered.
fn declared_module_decls<'a>(e: &'a Expr, f: &mut impl FnMut(&'a Name, &'a ModuleKind)) {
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
        _ => ensure_sufficient(|| e.for_each_child(&mut |c| declared_module_decls(c, f))),
    }
}

pub(crate) fn declared_modules<'a>(e: &'a Expr, f: &mut impl FnMut(&'a Name)) {
    declared_module_decls(e, &mut |name, _| f(name))
}

/// Whether statement `e` of a list declares a module there: what
/// [`Unsettled`] records of it is no longer to come once it begins.
pub(crate) fn declares_module(e: &Expr) -> bool {
    let mut declares = false;
    declared_modules(e, &mut |_| declares = true);
    declares
}

/// The modules and traits a glob of the module `value` brings.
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
        ModuleKind::Dynamic { sig, .. } | ModuleKind::Resolved { sig: Some(sig), .. } => {
            Some(of_sig(sig))
        }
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

/// The modules the statements `exprs` declare in their own list.
pub(crate) fn list_modules<'a>(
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

/// Names a `use` item list binds in the current scope (non-glob items).
pub(super) fn items_bound_names<'a>(
    items: &'a [UseItem],
) -> impl Iterator<Item = &'a str> {
    items.iter().filter_map(|item| {
        if item.is_glob() {
            return None;
        }
        item.bound_name().or_else(|| Path::basename(&*item.path.0))
    })
}

/// Leading path segments of multi-segment `use` items (and globs), or a
/// renamed single-segment item (`use S as S2`), other than the path keywords
/// `self`, `super` and `package`.
pub(super) fn items_waiting_deps<'a>(
    items: &'a [UseItem],
) -> impl Iterator<Item = &'a str> {
    items.iter().filter_map(|item| {
        let mut parts = Path::parts(&*item.path.0);
        let first = parts.next()?;
        if matches!(first, "self" | "super" | "package" | "*") {
            return None;
        }
        match parts.next() {
            Some(_) => Some(first),
            None => item.rename.as_ref().filter(|r| r.as_str() != first).map(|_| first),
        }
    })
}

/// First (or only) segment of each `use` item that may name a trait declared
/// in the current list, stripping a leading `self` when at a module root.
pub(super) fn items_trait_segments<'a>(
    items: &'a [UseItem],
    at_mod_root: bool,
) -> impl Iterator<Item = &'a str> {
    items
        .iter()
        .filter_map(move |item| item_first_segment(item, at_mod_root).map(|(seg, _)| seg))
}

/// Names a `use` statement binds in the current scope (non-glob items).
fn use_bound_names<'a>(e: &'a Expr) -> impl Iterator<Item = &'a str> {
    let items = match &e.kind {
        ExprKind::Use { names, .. } => &names[..],
        _ => &[],
    };
    items_bound_names(items)
}

/// Segments of `e` that may read a name bound by another `use` in the same list.
fn use_waiting_deps<'a>(e: &'a Expr) -> impl Iterator<Item = &'a str> {
    let items = match &e.kind {
        ExprKind::Use { names, .. } => &names[..],
        _ => &[],
    };
    items_waiting_deps(items)
}

/// First (or only) segment of each item in `e` that may name a trait of this list.
fn use_trait_segments<'a>(
    e: &'a Expr,
    at_mod_root: bool,
) -> impl Iterator<Item = &'a str> {
    let items = match &e.kind {
        ExprKind::Use { names, .. } => &names[..],
        _ => &[],
    };
    items_trait_segments(items, at_mod_root)
}

/// A `use` statement not installed yet.
struct Waiting<'a> {
    stmt: usize,
    e: &'a Expr,
    /// Its path is read through what a declaration still to come may bring.
    changes_later: bool,
}

/// `use` statements in a statement list that could not be installed when
/// the list opened because their path crosses a `mod` or `trait` the list
/// itself declares; retried after each such declaration compiles.
pub(crate) struct WaitingUses<'a> {
    waiting: SmallVec<[Waiting<'a>; 8]>,
    modules: SmallVec<[&'a str; 8]>,
    traits: SmallVec<[(usize, &'a str); 4]>,
    settled_from: usize,
    at_mod_root: bool,
}

/// First (or only) segment of a `use` item path that may name a declaration of
/// the current list, along with the count of segments after it (`0` for `T` /
/// `T as S`, `1` for `T::x` / `T::*`, `>= 2` for deeper paths).
fn item_first_segment(item: &UseItem, at_mod_root: bool) -> Option<(&str, usize)> {
    let mut parts = Path::parts(&*item.path.0);
    let first = match parts.next()? {
        "self" if at_mod_root => parts.next()?,
        "self" | "super" | "package" | "*" => return None,
        seg => seg,
    };
    if matches!(first, "self" | "super" | "package" | "*") {
        return None;
    }
    Some((first, parts.count()))
}

impl<'a> WaitingUses<'a> {
    pub(crate) fn is_waiting(&self, stmt: usize) -> bool {
        self.waiting.iter().any(|w| w.stmt == stmt)
    }

    /// Whether the list declares a module or a trait.
    pub(crate) fn brings(&self) -> bool {
        !self.modules.is_empty() || !self.traits.is_empty()
    }

    /// Each module and trait the list declares, `true` for a module.
    pub(crate) fn declared(&self) -> impl Iterator<Item = (&'a str, bool)> {
        let modules = self.modules.iter().map(|m| (*m, true));
        modules.chain(self.traits.iter().map(|(_, t)| (*t, false)))
    }

    fn unsettled_entries(
        &self,
    ) -> (SmallVec<[WaitingUse; 8]>, SmallVec<[WaitingGlob; 4]>) {
        let mut uses = SmallVec::new();
        let mut globs = SmallVec::new();
        if self.waiting.is_empty() || !self.brings() {
            return (uses, globs);
        }
        // Map reachable names to `Some(stmt_idx)` when they name an uncompiled
        // trait of this list, or `None` when they name a module or non-trait.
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
            for (idx, &Waiting { e, changes_later, .. }) in
                self.waiting.iter().enumerate()
            {
                if marked[idx] {
                    continue;
                }
                let ExprKind::Use { names, .. } = &e.kind else { continue };
                let depends = changes_later
                    || names.iter().any(|item| {
                        item_first_segment(item, self.at_mod_root)
                            .is_some_and(|(lead, _)| reachable.contains_key(lead))
                    });
                if depends {
                    marked[idx] = true;
                    progress = true;
                    for item in names.iter() {
                        if item.is_glob() {
                            continue;
                        }
                        let Some(bound) =
                            item.bound_name().or_else(|| Path::basename(&*item.path.0))
                        else {
                            continue;
                        };
                        let trait_stmt = item_first_segment(item, self.at_mod_root)
                            .filter(|(_, rem)| *rem == 0)
                            .and_then(|(lead, _)| reachable.get(lead).copied().flatten());
                        reachable.entry(bound).or_insert(trait_stmt);
                    }
                }
            }
            if !progress {
                break;
            }
        }
        for (idx, &Waiting { e, .. }) in self.waiting.iter().enumerate() {
            if !marked[idx] {
                continue;
            }
            let ExprKind::Use { names, .. } = &e.kind else { continue };
            for item in names.iter() {
                let (values_only, lead_trait_stmt) =
                    match item_first_segment(item, self.at_mod_root) {
                        Some((lead, 0)) => {
                            (false, reachable.get(lead).copied().flatten())
                        }
                        Some((lead, 1)) => match reachable.get(lead).copied().flatten() {
                            Some(si) => (true, Some(si)),
                            None => (false, None),
                        },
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

    fn record_waiting(&self, env: &mut Env, scope: &ModPath) {
        let (uses, globs) = self.unsettled_entries();
        if !uses.is_empty() || !globs.is_empty() {
            env.update_waiting_uses(scope, uses, globs)
        }
    }

    fn drain_installable_in(
        &mut self,
        env: &mut Env,
        pending: &mut Vec<PendingImport>,
        replace: bool,
        scope: &ModPath,
    ) -> Result<bool> {
        let initial = self.waiting.len();
        loop {
            let before = self.waiting.len();
            let mut i = 0;
            while i < self.waiting.len() {
                let e = self.waiting[i].e;
                // defer a path whose leading segment another waiting `use` in this
                // list binds, so it never resolves against an outer module first
                // CR claude for claude: [bug/medium] This holds back a `use` whose
                // first segment another waiting `use` binds by name, but not one whose
                // first segment a waiting glob may bring. So `{ use sub::x; use a::*; x
                // }` imports from the outer `sub` and `{ use a::*; use sub::x; x }`
                // from `a::sub`: two imports that change places give values of two
                // types, though a list's declarations hold throughout it. With two
                // globs, `{ use sub::*; use a::*; x }` is refused as ambiguous between
                // `/sub` and `/a/sub`. Install a list's globs first, each once no
                // waiting `use` binds its own first segment, then the imports; a glob
                // that leads through a name another glob brings needs the same care.
                // Two globs must not wait for each other, so a waiting glob cannot
                // simply count as binding every lead. probe:
                // design/review-2026-12-26/repro/x-scoping-use-order-with-glob.sh
                // (x-scoping-05)
                // 2026-12-28 claude: After the fix of (x-scoping-01) this order is the
                // only way left for a list's use to be read past a glob of the list: of
                // every order of mod ui, use ui::* and use list::len (or list::*, or
                // list as l), the ones with the use above the glob still take the
                // package's list. A glob that itself waits is the same case: in mod ui;
                // use ui::sub::*; use list::len, where ui::sub declares list, the glob
                // is not installed when list is looked up. When globs go first, an
                // import must wait for a waiting glob too. ListModule::provides
                // (env/lexical.rs) says what a glob of a module not compiled yet
                // brings, so use str::len need not wait for one that brings no str.
                let blocked = use_trait_segments(e, self.at_mod_root).any(|lead| {
                    self.traits
                        .iter()
                        .any(|(si, t)| *si >= self.settled_from && *t == lead)
                }) || use_waiting_deps(e).any(|lead| {
                    self.waiting.iter().enumerate().any(|(j, other)| {
                        j != i && use_bound_names(other.e).any(|b| b == lead)
                    })
                });
                if blocked {
                    self.waiting[i].changes_later = false;
                    i += 1;
                    continue;
                }
                let ExprKind::Use { reexport, names } = &e.kind else { unreachable!() };
                let installed = compile_use_items_at(
                    env, pending, e.pos, &e.ori, scope, replace, *reexport, names,
                );
                match installed {
                    Ok(()) => {
                        mark_read(env, scope, e);
                        self.waiting.remove(i);
                    }
                    Err(err) if err.downcast_ref::<Redeclared>().is_some() => {
                        return Err(err).at(e);
                    }
                    Err(err) => {
                        self.waiting[i].changes_later = err.is::<ChangesLater>();
                        i += 1
                    }
                }
            }
            if self.waiting.is_empty() || self.waiting.len() == before {
                return Ok(self.waiting.len() < initial);
            }
        }
    }

    pub(crate) fn retry_in(
        &mut self,
        env: &mut Env,
        pending: &mut Vec<PendingImport>,
        replace: bool,
        scope: &ModPath,
        settled_from: usize,
    ) -> Result<bool> {
        self.settled_from = settled_from;
        if self.waiting.is_empty() {
            return Ok(false);
        }
        // a waiting path is held back here, not by the entries of the list,
        // its own among them
        env.update_waiting_uses(scope, SmallVec::new(), SmallVec::new());
        let installed = self.drain_installable_in(env, pending, replace, scope)?;
        self.record_waiting(env, scope);
        Ok(installed)
    }

    pub(crate) fn retry(
        &mut self,
        ctx: &mut CompileCtx,
        flags: BitFlags<CFlag>,
        scope: &Scope,
        settled_from: usize,
    ) -> Result<()> {
        // CR claude for claude: [bug/low] `ReplaceImports` holds for the whole REPL
        // session, so it replaces here, and in `compile_use`, in every statement list
        // and not only the input's own. In the REPL a block or a file module may import
        // one name twice, against "file modules keep the error" in
        // design/module_system.md and the rule of one declaration per list. A module
        // that loads in the REPL is then refused in a program, and since a list's
        // `use`s all install first, a `use str::len` at the bottom changes what `len`
        // means in a function above it and the refusal lands on a correct call. Clear
        // the flag when a module body, a block or a lambda body is compiled, as the
        // runtime defaults in node/callsite/defaults.rs do. The pin
        // `replace_imports_parallel_lambda_instances_do_not_panic` and the fuzzer's
        // session `parallel-replace-imports` import one name twice in a lambda's block
        // under the flag, and change with it. probe:
        // design/review-2026-12-26/repro/t-env-a-replace-imports-in-lists.sh
        // (t-env-a-03)
        let replace = flags.contains(CFlag::ReplaceImports);
        if self.retry_in(
            &mut ctx.env,
            &mut ctx.pending_imports,
            replace,
            &scope.lexical,
            settled_from,
        )? {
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
/// module the list declares, or goes through a name such a module may
/// bring) is returned in [`WaitingUses`] to retry after each module or
/// trait compiles; a `use` installed here is a no-op at its statement. An
/// import whose target does not exist yet is pending, as one a statement
/// installs is. A name the list declares twice is refused here
/// ([`Redeclared`]).
///
/// Opens the list ([`Env::open_list`]): the entry it replaces is returned
/// for [`Env::close_list`].
pub(crate) fn install_uses_in<'a>(
    env: &mut Env,
    pending: &mut Vec<PendingImport>,
    replace: bool,
    scope: &ModPath,
    module: bool,
    exprs: &[&'a Expr],
) -> Result<(WaitingUses<'a>, Option<OpenList>)> {
    let n = exprs.len();
    let waiting = exprs
        .iter()
        .copied()
        .enumerate()
        .filter(|&(i, e)| matches!(e.kind, ExprKind::Use { .. }) && (module || i + 1 < n))
        .map(|(stmt, e)| Waiting { stmt, e, changes_later: false })
        .collect();
    let mut modules = SmallVec::new();
    let mut traits = SmallVec::new();
    for (i, e) in exprs.iter().enumerate() {
        declared_modules(e, &mut |name| modules.push(name.name.as_str()));
        if let ExprKind::Trait(t) = &e.kind {
            traits.push((i, t.name.as_str()));
        }
    }
    let at_mod_root = crate::mod_root(scope) == &*scope.0;
    let mut wu = WaitingUses { waiting, modules, traits, settled_from: 0, at_mod_root };
    let later = Unsettled {
        modules: list_modules(exprs.iter().copied()),
        traits: wu.traits.iter().map(|&(i, t)| (i, t.into())).collect(),
        ..Unsettled::default()
    };
    let reopened = env.open_list(scope, later);
    if let Err(e) = wu.drain_installable_in(env, pending, replace, scope) {
        env.close_list(scope, reopened);
        return Err(e);
    }
    wu.record_waiting(env, scope);
    Ok((wu, reopened))
}

pub(crate) fn install_uses<'a>(
    ctx: &mut CompileCtx,
    flags: BitFlags<CFlag>,
    scope: &Scope,
    module: bool,
    exprs: &[&'a Expr],
) -> Result<(WaitingUses<'a>, Option<OpenList>)> {
    install_uses_in(
        &mut ctx.env,
        &mut ctx.pending_imports,
        flags.contains(CFlag::ReplaceImports),
        &scope.lexical,
        module,
        exprs,
    )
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

/// Resolve one item of a `use` against the namespace table
/// ([`crate::env::Env::names`]): its module prefix, then a glob source
/// or an explicit [`ImportEntry`].
fn resolve_use_item(
    env: &mut Env,
    pos: crate::SourcePosition,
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
    // XCR claude for claude: [bug/medium] The prefix is resolved before the list's own
    // modules have compiled, by a lookup that does not refuse a name such a module may
    // still provide (`Env::use_anchor` goes through `canonical_modpath`, which does not
    // settle). In `mod ui; use ui::list; use list::len; len([<1, 2>])` the import of
    // `list` finds nothing yet, so the lookup falls through to the package prelude and
    // `len` is the package `list`'s: the program prints 2 in place of calling
    // `ui::list::len`. The same happens through `use ui::*`, and `use list::*` is
    // refused as ambiguous between the two. Resolve the prefix with the settling
    // lookup, so that the `use` waits in `WaitingUses` until the `mod` is compiled; the
    // list's modules must then be recorded as unsettled before `install_uses` runs.
    // probe: design/review-2026-12-26/repro/x-scoping-use-prefix-takes-package.sh
    // (x-scoping-01)
    // 2026-12-28 claude: The list is open (its modules and traits recorded,
    // install_uses_in) before its uses install, so a prefix a module of the list may
    // bring is refused by the settling lookup and the use waits in WaitingUses until
    // the mod has compiled; the names it binds are refused above that. What a glob of a
    // module brings as a path segment is read off the module's text
    // (ListModule::provides), so use str::len beside use ui::* still installs at once.
    // An interface's use through its own module's name took the package too and is
    // refused with where to write it. Fail without the fix:
    // lang::modules::{a_use_goes_through_what_a_declared_module_brings,
    // a_name_of_a_use_that_waits_is_refused_above_the_module,
    // an_interface_use_through_its_own_module_is_refused,
    // an_interface_names_a_type_of_its_modules_module_by_path}. A use written above the
    // glob it goes through is (x-scoping-05).
    let anchor = env.use_anchor(scope, prefix)?;
    let (target, keyword_anchored) = match anchor {
        Some(UseAnchor::Chain(a)) => (modpath(a), true),
        Some(UseAnchor::Module(m)) => (m, false),
        None => {
            // `use m;` — a single segment names a module; importing
            // it means importing the name from its parent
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

/// The imports of a `use` a lowering reads by the paths they name, which no
/// lookup goes through.
fn mark_read(env: &Env, scope: &ModPath, stmt: &Expr) {
    let attrs = stmt.dec.iter().flat_map(|d| d.attrs.iter());
    for arg in attrs.filter(|a| a.name == SEQ_READS).flat_map(|a| a.args.iter()) {
        if let ExprKind::Constant(Value::String(n)) = &arg.kind {
            env.mark_import_used(scope, n)
        }
    }
}

/// Compile the items of a `use` statement, or of a signature's `use`,
/// into the namespace table at `scope`. Every item's prefix resolves
/// against the scope as it stood before the statement: an item never
/// sees a name its sibling installs. A statement the table holds already
/// installs nothing: a `.gxi` use is registered by the signature and again
/// where it is spliced into the body, and a function's body is compiled
/// again, over the table its check made, for each instance.
pub(crate) fn compile_use_items_at(
    env: &mut Env,
    pending: &mut Vec<PendingImport>,
    pos: crate::SourcePosition,
    ori: &Arc<Origin>,
    scope: &ModPath,
    replace: bool,
    reexport: bool,
    items: &[UseItem],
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
                    pending.push(PendingImport {
                        scope: scope.clone(),
                        key: key.clone(),
                        entry: entry.clone(),
                        pos,
                        ori: ori.clone(),
                    });
                }
                env.import(scope, key, entry.clone(), replace)?
            }
        }
    }
    env.record_use(scope, site);
    Ok(())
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
    compile_use_items_at(env, pending, pos, ori, &scope.lexical, replace, reexport, items)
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
    mark_read(&ctx.env, &scope.lexical, &spec);
    crate::recheck_pending_typedefs(ctx, crate::Completed::Use)?;
    Ok(Nop::new(Type::Bottom))
}
