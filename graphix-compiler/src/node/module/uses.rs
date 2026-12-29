use crate::{
    CFlag, CompileCtx, Node, PendingImport, Scope,
    env::{Env, Glob, ListModule, OpenList},
    expr::{At, Expr, ModPath, Name, Origin, Sig, UseItem},
    node::Nop,
    typ::Type,
};
use anyhow::Result;
use enumflags2::BitFlags;
use smallvec::SmallVec;
use triomphe::Arc;

pub(crate) use crate::env::WaitingList;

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
/// [`crate::env::Unsettled`] records of it is no longer to come once it begins.
pub(crate) fn declares_module(e: &Expr) -> bool {
    Env::declares_module(e)
}

/// The modules the statements `exprs` declare in their own list.
pub(crate) fn list_modules<'a>(
    exprs: impl Iterator<Item = &'a Expr>,
) -> SmallVec<[ListModule; 4]> {
    Env::list_modules(exprs)
}

/// The `use`s of the interface `sig`.
pub(crate) fn sig_uses(sig: &Sig) -> WaitingList<'_> {
    Env::sig_uses(sig)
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
    let mut on_pending = |key, entry, pos, ori: &Arc<Origin>| {
        pending.push(PendingImport {
            scope: scope.clone(),
            key,
            entry,
            pos,
            ori: ori.clone(),
        });
    };
    env.drain_uses(scope, replace, waiting, later_trait, &mut on_pending)
}

/// `use` statements in a statement list that could not be installed when
/// the list opened because their path crosses a `mod` or `trait` the list
/// itself declares; retried after each such declaration compiles.
pub(crate) struct WaitingUses<'a>(crate::env::WaitingUses<'a>);

impl<'a> WaitingUses<'a> {
    pub(crate) fn is_waiting(&self, stmt: usize) -> bool {
        self.0.is_waiting(stmt)
    }

    /// Whether the list declares a module or a trait.
    pub(crate) fn brings(&self) -> bool {
        self.0.brings()
    }

    /// Each module and trait the list declares, `true` for a module.
    pub(crate) fn declared(&self) -> impl Iterator<Item = (&'a str, bool)> {
        self.0.declared()
    }

    pub(crate) fn retry_in(
        &mut self,
        env: &mut Env,
        pending: &mut Vec<PendingImport>,
        replace: bool,
        scope: &ModPath,
        settled_from: usize,
    ) -> Result<bool> {
        let mut on_pending = |key, entry, pos, ori: &Arc<Origin>| {
            pending.push(PendingImport {
                scope: scope.clone(),
                key,
                entry,
                pos,
                ori: ori.clone(),
            });
        };
        self.0.retry_in(env, replace, scope, settled_from, &mut on_pending)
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
/// ([`crate::env::Redeclared`]).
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
    let mut on_pending = |key, entry, pos, ori: &Arc<Origin>| {
        pending.push(PendingImport {
            scope: scope.clone(),
            key,
            entry,
            pos,
            ori: ori.clone(),
        });
    };
    let (wu, reopened) =
        env.install_uses(scope, replace, module, exprs, &mut on_pending)?;
    Ok((WaitingUses(wu), reopened))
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
    ctx.env.mark_use_read(&scope.lexical, spec.dec.as_deref());
    crate::recheck_pending_typedefs(ctx, crate::Completed::Use)?;
    Ok(Nop::new(Type::Bottom))
}
