use crate::{
    CFlag, CompileCtx, Node, PendingImport, Scope,
    env::{Env, Glob, ListModule, OpenList, Unsettled, UseSite, WaitingGlob, WaitingUse},
    expr::{
        At, Decorations, Expr, ExprKind, ModPath, Name, Origin, Sig, SigKind, UseItem,
        seq::SEQ_READS,
    },
    node::Nop,
    typ::Type,
};
use ahash::AHashMap;
use anyhow::Result;
use compact_str::format_compact;
use enumflags2::BitFlags;
use netidx_value::Value;
use poolshark::local::LPooled;
use smallvec::SmallVec;
use triomphe::Arc;

/// The glob the `use` item `item` installs at `scope`; `None` when it
/// is no glob.
pub(super) fn use_glob(
    env: &Env,
    scope: &ModPath,
    item: &UseItem,
) -> Result<Option<Glob>> {
    env.use_glob(scope, item)
}

/// Each module `e` declares at the level of the list it is a statement of:
/// the statement itself when it is a `mod`, and a dynamic module written
/// where a value is (`let st = mod foo dynamic { .. }`, a call's argument,
/// a dynamic module's source). What opens a scope of its own declares at
/// that scope's level, and is not entered.
pub(crate) fn declared_modules<'a>(e: &'a Expr, f: &mut impl FnMut(&'a Name)) {
    Env::declared_modules(e, f)
}

/// Whether statement `e` of a list declares a module there: what
/// [`Unsettled`] records of it is no longer to come once it begins.
pub(crate) fn declares_module(e: &Expr) -> bool {
    Env::declares_module(e)
}

/// The modules the statements `exprs` declare in their own list.
pub(crate) fn list_modules<'a>(
    exprs: impl Iterator<Item = &'a Expr>,
) -> SmallVec<[ListModule; 4]> {
    Env::list_modules(exprs)
}

/// A `use` of a statement list, or of an interface, not installed yet.
pub(crate) struct Waiting<'a> {
    pub(crate) stmt: usize,
    pub(super) pos: crate::SourcePosition,
    pub(super) ori: &'a Arc<Origin>,
    reexport: bool,
    items: &'a [UseItem],
    dec: Option<&'a Decorations>,
    /// Its path is read through what a declaration still to come may bring.
    changes_later: bool,
    /// Why, where that was found by reading the path.
    pub(super) refused: Option<anyhow::Error>,
}

pub(crate) type WaitingList<'a> = SmallVec<[Waiting<'a>; 8]>;

impl<'a> Waiting<'a> {
    fn new(
        stmt: usize,
        pos: crate::SourcePosition,
        ori: &'a Arc<Origin>,
        reexport: bool,
        items: &'a [UseItem],
        dec: Option<&'a Decorations>,
    ) -> Self {
        let (changes_later, refused) = (false, None);
        Self { stmt, pos, ori, reexport, items, dec, changes_later, refused }
    }
}

/// The `use`s of the interface `sig`.
pub(crate) fn sig_uses(sig: &Sig) -> WaitingList<'_> {
    let uses = sig.items.iter().enumerate().filter_map(|(i, si)| match &si.kind {
        SigKind::Use { reexport, names } => {
            Some(Waiting::new(i, si.pos, &si.ori, *reexport, names, None))
        }
        _ => None,
    });
    uses.collect()
}

/// Install each `use` of `waiting` that can be: a path's first name is what
/// it is to every reader of the list, so a `use` is installed once no other
/// of the list may still bring that name. Where each of several may, those
/// go first that another waits for and nothing found so far holds; one that
/// then brings a name one of them has read is refused, and so are `use`s
/// that wait for each other. What stays in `waiting` names something still
/// to compile, or nothing.
pub(super) fn drain_uses(
    env: &mut Env,
    pending: &mut Vec<PendingImport>,
    replace: bool,
    scope: &ModPath,
    waiting: &mut WaitingList,
    later_trait: &dyn Fn(&str) -> bool,
) -> Result<()> {
    let n = waiting.len();
    if n == 0 {
        return Ok(());
    }
    let stmts: SmallVec<[(UseSite, bool, &[UseItem], Option<&Decorations>); 8]> = waiting
        .iter()
        .map(|w| (UseSite { pos: w.pos, ori: w.ori.clone() }, w.reexport, w.items, w.dec))
        .collect();
    let mut remaining: SmallVec<[usize; 8]> = (0..n).collect();
    let mut changes_later: SmallVec<[bool; 8]> =
        waiting.iter().map(|w| w.changes_later).collect();
    let mut refused: SmallVec<[Option<anyhow::Error>; 8]> =
        waiting.iter_mut().map(|w| w.refused.take()).collect();
    let mut on_pending = |key, entry, pos, ori: &Arc<Origin>| {
        pending.push(PendingImport {
            scope: scope.clone(),
            key,
            entry,
            pos,
            ori: ori.clone(),
        });
    };
    let res = env.drain_use_list(
        scope,
        replace,
        &stmts,
        &mut remaining,
        &mut changes_later,
        &mut refused,
        later_trait,
        &mut on_pending,
    );
    let mut old = std::mem::take(waiting);
    let mut slots: SmallVec<[Option<Waiting>; 8]> = old.drain(..).map(Some).collect();
    for id in remaining {
        let mut w = slots[id].take().expect("waiting slot");
        w.changes_later = changes_later[id];
        w.refused = refused[id].take();
        waiting.push(w);
    }
    res
}

/// `use` statements in a statement list that could not be installed when
/// the list opened because their path crosses a `mod` or `trait` the list
/// itself declares; retried after each such declaration compiles.
pub(crate) struct WaitingUses<'a> {
    waiting: WaitingList<'a>,
    modules: SmallVec<[&'a str; 8]>,
    traits: SmallVec<[(usize, &'a str); 4]>,
    settled_from: usize,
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
        env: &Env,
        scope: &ModPath,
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
            for (idx, &Waiting { items, changes_later, .. }) in
                self.waiting.iter().enumerate()
            {
                if marked[idx] {
                    continue;
                }
                let depends = changes_later
                    || items.iter().any(|item| {
                        env.use_level_segment(scope, item)
                            .is_some_and(|(lead, _)| reachable.contains_key(lead))
                    });
                if depends {
                    marked[idx] = true;
                    progress = true;
                    for item in items.iter() {
                        let Some(bound) = item.bound_name() else { continue };
                        let trait_stmt = env
                            .use_level_segment(scope, item)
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
        for (idx, &Waiting { items, .. }) in self.waiting.iter().enumerate() {
            if !marked[idx] {
                continue;
            }
            for item in items.iter() {
                let (values_only, lead_trait_stmt) = match env
                    .use_level_segment(scope, item)
                {
                    Some((lead, 0)) => (false, reachable.get(lead).copied().flatten()),
                    Some((lead, 1)) => match reachable.get(lead).copied().flatten() {
                        Some(si) => (true, Some(si)),
                        None => (false, None),
                    },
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
        (uses, globs)
    }

    fn record_waiting(&self, env: &mut Env, scope: &ModPath) {
        let (uses, globs) = self.unsettled_entries(env, scope);
        if !uses.is_empty() || !globs.is_empty() {
            env.update_waiting_uses(scope, uses, globs)
        }
    }

    fn drain(
        &mut self,
        env: &mut Env,
        pending: &mut Vec<PendingImport>,
        replace: bool,
        scope: &ModPath,
    ) -> Result<()> {
        let Self { waiting, traits, settled_from, .. } = self;
        let later_trait =
            |lead: &str| traits.iter().any(|(si, t)| si >= settled_from && *t == lead);
        drain_uses(env, pending, replace, scope, waiting, &later_trait)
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
        let before = self.waiting.len();
        self.drain(env, pending, replace, scope)?;
        self.record_waiting(env, scope);
        Ok(self.waiting.len() < before)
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
/// throughout it, whatever their order ([`drain_uses`]). One that cannot
/// be installed yet (its path names a trait or submodule of a module the
/// list declares, or goes through a name such a module may bring) is
/// returned in [`WaitingUses`] to retry after each module or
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
    let uses = exprs.iter().enumerate().filter_map(|(i, e)| match &e.kind {
        ExprKind::Use { reexport, names } if module || i + 1 < n => {
            Some(Waiting::new(i, e.pos, &e.ori, *reexport, names, e.dec.as_deref()))
        }
        _ => None,
    });
    let waiting = uses.collect();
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
    if let Err(e) = wu.drain(env, pending, replace, scope) {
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
    env.bare_package_use(item)
}

/// The imports of a `use` a lowering reads by the paths they name, which no
/// lookup goes through.
fn mark_read(env: &Env, scope: &ModPath, dec: Option<&Decorations>) {
    let attrs = dec.iter().flat_map(|d| d.attrs.iter());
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
#[allow(clippy::too_many_arguments)]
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
    let mut on_pending = |key, entry, pos, ori: &Arc<Origin>| {
        pending.push(PendingImport {
            scope: scope.clone(),
            key,
            entry,
            pos,
            ori: ori.clone(),
        });
    };
    env.install_use_items(pos, ori, scope, replace, reexport, items, &mut on_pending)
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
    compile_use_items_at(
        &mut ctx.env,
        &mut ctx.pending_imports,
        spec.pos,
        &spec.ori,
        &scope.lexical,
        flags.contains(CFlag::ReplaceImports),
        reexport,
        items,
    )
    .at(&spec)?;
    mark_read(&ctx.env, &scope.lexical, spec.dec.as_deref());
    crate::recheck_pending_typedefs(ctx, crate::Completed::Use)?;
    Ok(Nop::new(Type::Bottom))
}
