use crate::{
    AddrSet, Attribute, BindId, BitFlags, BuiltinBindInfo, CFlag, CompileCtx, ExecCtx,
    Gc, LambdaId, Native, Node, NodeView, PrintFlag, Saved, Scope, SourcePosition,
    analysis, bailat, check_script_sig,
    env::{self, Env},
    expr::{self, Expr, ExprId, ExprKind, ModPath, Told},
    format_with_flags, fusion, ide, is_lowered, node,
    profile::{self, Phase},
    stack,
    typ::{self, Type},
};
use ahash::AHashMap;
use anyhow::{Result, bail};
use arcstr::ArcStr;
use compact_str::{CompactString, format_compact};
use log::info;
use poolshark::local::LPooled;
use smallvec::SmallVec;
use std::mem;
use tokio::time::Instant;
use triomphe::Arc;

/// Compile the expression into a node graph in the given context and
/// scope, returning the root node.
pub fn compile(
    ctx: &mut ExecCtx<'_>,
    flags: BitFlags<CFlag>,
    scope: &Scope,
    spec: Expr,
) -> Result<Node> {
    compile_stmt(ctx, flags, scope, spec).map(|(n, _)| n)
}

/// The passes every node runs after it is built and before it updates:
/// the check (typecheck0 and its settle), elaboration (typecheck1 and
/// its settle), function-property analysis, typedef resolution-cell
/// seeding (in both modes) and fusion; only the check under
/// [`CFlag::CheckOnly`]. On `Err` the caller unwinds: it deletes the
/// node, whose references cancel what the compile deferred, then
/// [`ExecCtx::drop_deferred`], then restores its env.
pub fn check_and_fuse(
    ctx: &mut ExecCtx<'_>,
    flags: BitFlags<CFlag>,
    node: &mut Node,
) -> Result<()> {
    check_and_fuse_with(ctx, flags, node, &|_| Ok(()), &|_, _| Ok(()))
}

pub(crate) fn check_and_fuse_with(
    ctx: &mut ExecCtx<'_>,
    flags: BitFlags<CFlag>,
    node: &mut Node,
    before_end: &dyn Fn(&CompileCtx) -> Result<()>,
    verify: Verify,
) -> Result<()> {
    check_and_fuse_inner(
        ctx,
        flags,
        node,
        BindId::from_inner(0),
        LambdaId::from_inner(0),
        before_end,
        verify,
    )?;
    ctx.apply_deferred();
    Ok(())
}

/// Zonk all bound `TVar` cells out of `node`, bindings created from `since`,
/// IDE side-channel records, and lambda definitions created from `since_lambda`.
pub(crate) fn zonk_checked(
    ctx: &mut CompileCtx,
    node: &mut Node,
    since: BindId,
    since_lambda: LambdaId,
    memo: &mut typ::ZonkMemo,
) {
    node.zonk(memo);
    ctx.env.zonk_since(since, memo);
    for (id, v) in ctx.lambda_defs.iter() {
        if *id >= since_lambda
            && let Some(def) = v.downcast_ref::<node::lambda::LambdaDef>()
        {
            def.zonk(memo);
        }
    }
    let mut zonked_builtins: LPooled<Vec<(BindId, BuiltinBindInfo)>> = LPooled::take();
    for (id, info) in ctx.builtin_bindings.iter() {
        if *id >= since
            && let Some(z) = info.typ.zonk_with(memo)
        {
            zonked_builtins.push((
                *id,
                BuiltinBindInfo {
                    name: info.name.clone(),
                    argspec: info.argspec.clone(),
                    typ: Gc::new(z),
                },
            ));
        }
    }
    for (id, info) in zonked_builtins.drain(..) {
        ctx.builtin_bindings.insert(id, info);
    }
}

#[cfg(debug_assertions)]
fn assert_node_zonked(node: &Node) {
    stack::ensure_sufficient(|| {
        let t = node.typ();
        if let Some(tv) = t.first_tvar() {
            panic!(
                "BUG: Type::TVar survived zonk on node `{}`: tv={tv:?} in {t:?}",
                node.spec()
            );
        }
        node.for_each_child(&mut assert_node_zonked);
    })
}

#[cfg(debug_assertions)]
fn assert_checked_zonked(
    ctx: &CompileCtx,
    node: &Node,
    since: BindId,
    since_lambda: LambdaId,
) {
    assert_node_zonked(node);
    for (id, b) in ctx.env.by_id.iter() {
        if *id >= since {
            debug_assert!(
                !b.typ.has_tvar(),
                "BUG: Type::TVar survived zonk on bind `{}` ({id:?}): {:?}",
                b.name,
                b.typ
            );
        }
    }
    for (id, v) in ctx.lambda_defs.iter() {
        if *id >= since_lambda
            && let Some(def) = v.downcast_ref::<node::lambda::LambdaDef>()
        {
            let sig = Type::Fn(def.sig().clone());
            debug_assert!(
                !sig.has_tvar(),
                "BUG: Type::TVar survived zonk on lambda {id:?} sig: {sig:?}",
            );
            for a in def.argspec.iter() {
                if let Some(c) = &a.constraint {
                    debug_assert!(
                        !c.has_tvar(),
                        "BUG: Type::TVar survived zonk on lambda {id:?} argspec: {c:?}",
                    );
                }
            }
            def.for_each_table_type(&mut |kind, t| {
                if let Some(tv) = t.first_tvar() {
                    panic!(
                        "BUG: Type::TVar survived zonk in lambda {id:?} ({}) DefTable::{kind}: tv={tv:?} in {t:?}",
                        def.scope.lexical,
                    );
                }
            });
        }
    }
    for (id, info) in ctx.builtin_bindings.iter() {
        if *id >= since {
            let t = Type::Fn(info.typ.clone());
            debug_assert!(
                !t.has_tvar(),
                "BUG: Type::TVar survived zonk on builtin binding `{}` ({id:?}): {t:?}",
                info.name,
            );
        }
    }
    ctx.env.with_ide(|ide| {
        for b in ide.binds.iter() {
            debug_assert!(
                !b.typ.has_tvar(),
                "BUG: Type::TVar survived zonk on IDE bind `{}`: {:?}",
                b.name,
                b.typ
            );
        }
        for f in ide.field_refs.iter() {
            debug_assert!(
                !f.typ.has_tvar(),
                "BUG: Type::TVar survived zonk on IDE field ref `{}`: {:?}",
                f.name,
                f.typ
            );
        }
        for e in ide.expr_types.iter() {
            debug_assert!(
                !e.typ.has_tvar(),
                "BUG: Type::TVar survived zonk on IDE expr_type: {:?}",
                e.typ
            );
        }
        for h in ide.held.iter() {
            for c in h.cells.iter() {
                debug_assert!(
                    !c.has_tvar(),
                    "BUG: Type::TVar survived zonk on IDE held cell: {c:?}",
                );
            }
        }
    });
    for (_, td) in ctx.env.trait_defs.iter() {
        for m in td.methods.iter() {
            let t = Type::Fn(m.typ.clone());
            debug_assert!(
                !t.has_tvar(),
                "BUG: Type::TVar survived zonk on trait {}::{}: {t:?}",
                td.name,
                m.name
            );
        }
    }
    for (_, ims) in ctx.env.impls.iter() {
        for im in ims.iter() {
            debug_assert!(
                !im.target.has_tvar(),
                "BUG: Type::TVar survived zonk on impl target: {:?}",
                im.target
            );
        }
    }
    for (_, defs) in ctx.env.lexical.typedefs.into_iter() {
        for (name, td) in defs.into_iter() {
            debug_assert!(
                !td.typ().has_tvar(),
                "BUG: Type::TVar survived zonk on typedef `{name}`: {:?}",
                td.typ()
            );
            for (p, b) in td.params().iter() {
                if let Some(b) = b {
                    debug_assert!(
                        !b.has_tvar(),
                        "BUG: Type::TVar survived zonk on typedef `{name}` param `{p}`: {b:?}",
                    );
                }
            }
            if let Some(rep) = &td.rep {
                debug_assert!(
                    !rep.has_tvar(),
                    "BUG: Type::TVar survived zonk on typedef `{name}` rep: {rep:?}",
                );
            }
        }
    }
}

/// What `verify` asks of the checked program, before it elaborates.
pub(crate) type Verify<'a> = &'a dyn Fn(&CompileCtx, &Node) -> Result<()>;

fn check_and_fuse_inner(
    ctx: &mut ExecCtx<'_>,
    flags: BitFlags<CFlag>,
    node: &mut Node,
    since: BindId,
    since_lambda: LambdaId,
    before_end: &dyn Fn(&CompileCtx) -> Result<()>,
    verify: Verify,
) -> Result<()> {
    let st = Instant::now();
    let _level = typ::tvar::AtLevel::enter(typ::tvar::Level::TOP);
    let p = profile::phase(Phase::Typecheck0);
    let bounds = typ::bounds::Check::begin();
    let checked = node
        .typecheck0(ctx)
        .and_then(|()| before_end(ctx))
        .and_then(|()| typ::bounds::end(&ctx.env));
    if checked.is_err() && flags.contains(CFlag::CheckOnly) && ctx.env.ide.is_lsp() {
        let _ = typ::bounds::end(&ctx.env);
    }
    drop(bounds);
    if checked.is_ok() {
        let mut memo = typ::ZonkMemo::input_end();
        zonk_checked(ctx, node, since, since_lambda, &mut memo);
    }
    if let Err(e) = checked
        .and_then(|()| check_attribute_targets(node, ctx))
        .and_then(|()| check_pending_names(ctx))
        .and_then(|()| check_pending_imports(ctx))
        .and_then(|()| verify(ctx, node))
    {
        let e = resite_pending_name(ctx, e);
        ctx.pending_names.clear();
        return Err(e);
    }
    drop(p);
    if flags.contains(CFlag::CheckOnly) {
        return Ok(());
    }
    // an instance elaborates under its definition's env, where a type
    // its signature carries in from the caller's scope does not resolve
    ctx.env.seed_typedef_refs();
    let _audit = typ::bounds::Build::begin();
    let p = profile::phase(Phase::Typecheck1);
    node::lambda::elab_audit::enter();
    let res = node.typecheck1(ctx);
    node::lambda::elab_audit::leave(0, "typecheck1", node.spec(), &res);
    res?;
    {
        let mut memo = typ::ZonkMemo::input_end();
        zonk_checked(ctx, node, since, since_lambda, &mut memo);
    }
    drop(p);
    info!("typecheck time {:?}", st.elapsed());
    let tail_loops = analysis::analyze(node, ctx)?;
    ctx.env.seed_typedef_refs();
    seed_node_types(&ctx.env, node, &mut LPooled::take());
    if fusion_on(flags) && ctx.fusion.available() {
        let st = Instant::now();
        let p = profile::phase(Phase::Fusion);
        let fused = fusion::TypeMemo::scope(|| fusion::fuse(node, ctx));
        ctx.fusion.link();
        drop(p);
        fused?;
        info!("fusion time {:?}", st.elapsed());
        analysis::check_tail_loops(tail_loops, node)?;
    }
    Ok(())
}

/// Fill the resolution cell of every name the types of `node` and the
/// nodes under it hold, once the check has ended, as a definition's table
/// seeds its body's rows (`DefTable::record`): a value carries the types
/// it was built at (`typ::regular`). A module's statements are seeded
/// under the module's own env (`Module::typecheck1_nodes`).
pub(crate) fn seed_node_types(env: &Env, node: &Node, seen: &mut AddrSet) {
    stack::ensure_sufficient(|| {
        if let NodeView::Module(_) = node.view() {
            return;
        }
        node.typ().seed_names_seen(env, seen);
        fusion::for_each_child(node, &mut |c| seed_node_types(env, c, seen))
    })
}

/// Whether a compile under `flags` asks for fusion.
pub fn fusion_on(flags: BitFlags<CFlag>) -> bool {
    !flags.contains(CFlag::FusionDisabled)
}

/// A question a check leaves open until it ends.
pub(crate) enum Pending {
    /// A type name a definition's written types hold that did not
    /// resolve at its check (a `use` the interface defers may name it
    /// later); it must name something once the check ends.
    Name(typ::TypeRef, Expr),
    /// A typedef whose body named something not defined yet: its shape
    /// is checked once everything is ([`Env::check_typedef`]).
    Typedef(ModPath, ArcStr, Expr, Undecided),
    /// A typedef's body that held a name not defined at the end of its
    /// block: once the check ends, no name in it may mean a trait
    /// ([`Type::rewrite_trait_args`]).
    Body(Type, Expr),
    /// A written type that held a name not defined at its check (e.g.
    /// inside a lambda default compiled under `def.env`): once the check
    /// ends, no name outside a quantifier's bounds may mean a trait.
    Written(Type, Expr),
    /// A raise at `at` no catch covers, of what `raised` holds once the
    /// check ends: one that raises something is warned of. `callee` names
    /// the function a call raises from.
    Raise { raised: Type, at: Expr, callee: Option<Expr>, flags: BitFlags<CFlag> },
    /// A catch at `at` whose binder's raised type `binder` is settled once
    /// the check ends: one that settles to `Type::Bottom` warns under
    /// `CFlag::WarnUnhandled`.
    SilentCatch { binder: Type, at: Arc<Expr>, flags: BitFlags<CFlag> },
}

/// Queue a catch handler for the post-solve silent-catch warning check
/// (`check_pending_names`).
#[allow(dead_code)]
pub(crate) fn defer_silent_catch(
    ctx: &mut CompileCtx,
    binder: Type,
    at: Arc<Expr>,
    flags: BitFlags<CFlag>,
) {
    ctx.pending_names.push(Pending::SilentCatch { binder, at, flags });
}

/// What of a pending typedef's shape is still open.
#[derive(Clone, Copy)]
pub(crate) enum Undecided {
    /// Its self-references and whether it is expansive.
    Shape,
    /// Whether it is expansive.
    Expansive,
}

/// What a recheck of the pending typedefs follows.
#[derive(Clone, Copy)]
pub(crate) enum Completed {
    /// A `use`: a name it binds may complete a cycle through any of them.
    Use,
    /// A parametric typedef. Every flow it makes visible runs into or out
    /// of its own parameters (or its representation's, which only they
    /// reach), so a cycle it completes runs through them and its own check
    /// refused one that grows: only a self-reference it completes through
    /// an argument (`type T = G<[i64, T]>`) is left for a pending
    /// typedef's recheck to find.
    Typedef,
}

/// A written type name that did not resolve at its definition's check
/// must name something once the check ends, applied rightly.
pub(crate) fn check_pending_names(ctx: &mut CompileCtx) -> Result<()> {
    use expr::At;
    for p in mem::take(&mut ctx.pending_names) {
        match p {
            Pending::Name(tr, spec) => {
                if !tr.names_something(&ctx.env) {
                    return Err(typ::UnresolvableRef::error(&tr, &ctx.env).at(&spec));
                }
                tr.check_application(&ctx.env).at(&spec)?;
                if matches!(tr.target(), typ::RefTarget::Open)
                    && tr.resolve_in(&ctx.env).is_none()
                {
                    let _ = tr.resolve_only_in(&ctx.env);
                }
            }
            Pending::Typedef(scope, name, spec, _) => {
                ctx.env.check_typedef(&scope, &name).at(&spec)?;
            }
            Pending::Body(t, spec) => {
                t.rewrite_trait_args(&ctx.env).at(&spec)?;
            }
            Pending::Written(t, spec) => {
                if let Some(name) = t.trait_as_type(&ctx.env) {
                    bailat!(
                        spec,
                        "trait {name} used as a type above its declaration: a trait is \
                         a bound, of a parameter or of a quantifier written below it"
                    )
                }
            }
            Pending::Raise { raised, at, callee, flags } => {
                if let Some(t) = raised.deref_cloned()
                    && t != Type::Bottom
                {
                    let told = match callee {
                        Some(f) => format_compact!(
                            "error {} raised from function call {f}",
                            t.resolve_tvars()
                        ),
                        None => format_compact!("error raised by ?"),
                    };
                    node::error::Qop::check_unhandled(&ctx.env, flags, &at, told)?;
                }
            }
            Pending::SilentCatch { binder, at, flags } => {
                if flags.contains(CFlag::WarnUnhandled)
                    && matches!(binder.deref_cloned(), Some(Type::Bottom))
                {
                    ctx.env.warn(
                        flags,
                        &at,
                        at.pos,
                        at.end.0,
                        format_args!(
                            "catch handler hears nothing; no `?` in this block raises to it"
                        ),
                    )?;
                }
            }
        }
    }
    Ok(())
}

/// A check that failed on a type name a definition deferred (a later
/// call expanded its signature first) is placed at the definition.
pub(crate) fn resite_pending_name(ctx: &CompileCtx, e: anyhow::Error) -> anyhow::Error {
    use expr::At;
    let Some(u) = e.downcast_ref::<typ::UnresolvableRef>() else { return e };
    let deferred = ctx.pending_names.iter().find_map(|p| match p {
        Pending::Name(tr, spec)
            if tr.name == u.name && tr.scope == u.scope && tr.pos == u.pos =>
        {
            Some((tr, spec))
        }
        _ => None,
    });
    match deferred {
        Some((tr, spec)) => typ::UnresolvableRef::error(tr, &ctx.env).at(spec),
        None => e,
    }
}

/// Refuse now each deferred typedef what just `completed` makes
/// unsound, before anything later in the run expands it, and forget
/// those it settled.
pub(crate) fn recheck_pending_typedefs(
    ctx: &mut CompileCtx,
    completed: Completed,
) -> Result<()> {
    use expr::At;
    use typ::Unguarded;
    let CompileCtx { pending_names, env, .. } = ctx;
    let mut res = Ok(());
    pending_names.retain_mut(|p| match p {
        Pending::Typedef(..) if res.is_err() => true,
        Pending::Typedef(scope, name, spec, undecided) => {
            let still = match (completed, *undecided) {
                (Completed::Use, undecided) => env
                    .check_typedef(scope, name)
                    .map(|u| (u == Unguarded::Unknown).then_some(undecided)),
                (Completed::Typedef, Undecided::Expansive) => {
                    Ok(Some(Undecided::Expansive))
                }
                (Completed::Typedef, Undecided::Shape) => {
                    env.check_typedef_guard(scope, name).map(|u| match u {
                        (Unguarded::Unknown, _) => Some(Undecided::Shape),
                        (_, true) => None,
                        (_, false) => Some(Undecided::Expansive),
                    })
                }
            };
            match still.at(spec) {
                Ok(Some(u)) => {
                    *undecided = u;
                    true
                }
                Ok(None) => false,
                Err(e) => {
                    res = Err(e);
                    true
                }
            }
        }
        Pending::Name(..)
        | Pending::Body(..)
        | Pending::Written(..)
        | Pending::Raise { .. }
        | Pending::SilentCatch { .. } => true,
    });
    res
}

/// Record the names `t`, written at `spec`, holds that do not resolve
/// yet ([`CompileCtx::pending_names`]); refuse one that resolves and is
/// applied wrongly. True when some name in `t` means a trait.
pub(crate) fn defer_unresolved_names(
    ctx: &mut CompileCtx,
    t: &Type,
    spec: &Expr,
) -> Result<bool> {
    defer_unresolved_names_seen(ctx, t, &mut LPooled::take(), spec)
}

pub(crate) fn defer_unresolved_names_seen(
    ctx: &mut CompileCtx,
    t: &Type,
    seen: &mut AddrSet,
    spec: &Expr,
) -> Result<bool> {
    use expr::At;
    let mut names = Vec::new();
    let res = t.unresolved_names_seen(&ctx.env, seen, &mut names).at(spec);
    ctx.pending_names.extend(names.into_iter().map(|tr| Pending::Name(tr, spec.clone())));
    res
}

/// [`defer_unresolved_names`] of `t`, a type a definition wrote, met once
/// every name its block declares is registered: a name that means a
/// trait outside a variable's bounds meant nothing where it was written,
/// so nothing made a bound of it ([`Type::rewrite_trait_args`]).
pub(crate) fn defer_written_names(
    ctx: &mut CompileCtx,
    t: &Type,
    spec: &Expr,
) -> Result<()> {
    if let Some(name) = t.trait_as_type(&ctx.env) {
        bailat!(
            spec,
            "trait {name} used as a type above its declaration: a trait is a bound, \
             of a parameter or of a quantifier written below it"
        )
    }
    let before = ctx.pending_names.len();
    defer_unresolved_names(ctx, t, spec)?;
    if ctx.pending_names.len() > before {
        ctx.pending_names.push(Pending::Written(t.clone(), spec.clone()));
    }
    Ok(())
}

/// Warn at each name the written type `t` holds that means a type its
/// block declares below it while another of the name is in view there
/// ([`env::Env::later_block_type_note`]): in a definition's check, never
/// again in an instance's body.
pub(crate) fn warn_later_block_names(
    ctx: &CompileCtx,
    flags: BitFlags<CFlag>,
    t: &Type,
) -> Result<()> {
    if ctx.body.as_ref().is_some_and(|b| !(b.checking && b.seed_specs)) {
        return Ok(());
    }
    let mut res = Ok(());
    t.for_each_written_name(&mut |tr| warn_later_block_name(ctx, flags, tr, &mut res));
    res
}

fn warn_later_block_name(
    ctx: &CompileCtx,
    flags: BitFlags<CFlag>,
    tr: &typ::TypeRef,
    res: &mut Result<()>,
) {
    if res.is_ok()
        && let (Some(pos), Some(ori)) = (tr.pos, &tr.ori)
        && let Some(note) = ctx.env.later_block_type_note(tr)
    {
        let width = tr.name.chars().count() as i32;
        let end = SourcePosition { column: pos.column + width, ..pos };
        *res = ctx.env.warn_at(flags, ori, pos, end, note)
    }
}

/// A `use` whose name did not exist at its compile position must name
/// something by the end of the compile that deferred it.
pub(crate) fn check_pending_imports(ctx: &mut ExecCtx<'_>) -> Result<()> {
    for p in mem::take(&mut ctx.pending_imports) {
        let e = ctx
            .env
            .names
            .get(&p.scope)
            .and_then(|sn| sn.imports.get(&p.key))
            .unwrap_or(&p.entry);
        if !ctx.env.import_target_exists(e) {
            return Err(::anyhow::anyhow!("use: no `{}` in `{}`", e.name, e.scope)
                .context(expr::ParserContext { ori: p.ori.clone(), pos: p.pos }));
        }
    }
    Ok(())
}

/// The type a driver shows for the value of the top-level expression `n`,
/// compiled under `scope`: a bare name shows its binding's, a generic one
/// with its header, where the read itself is an instance nothing decided.
pub fn shown_type(env: &Env, scope: &Scope, n: &Node) -> Type {
    match &n.spec().kind {
        ExprKind::Ref { name } => match env.lookup_bind(&scope.lexical, name) {
            Ok(Some((_, b))) => b.typ.clone(),
            _ => n.typ().clone(),
        },
        _ => n.typ().clone(),
    }
}

/// [`compile`] for drivers that compile top-level statements one at a
/// time (REPL, checker). A top-level `catch(e) expr` advances the scope
/// for the statements that follow: thread the returned scope into the
/// next compile, or later statements escape the catch's coverage.
pub fn compile_stmt(
    ctx: &mut ExecCtx<'_>,
    flags: BitFlags<CFlag>,
    scope: &Scope,
    spec: Expr,
) -> Result<(Node, Scope)> {
    compile_top(ctx, flags, spec, &|_, _| Ok(()), |ctx, spec, top_id| {
        let (n, scope) = node::compile_statement(
            ctx,
            flags,
            spec,
            scope,
            top_id,
            node::StmtAt::TopLevel,
        )?;
        node::defer_typedef_names(ctx, &n)?;
        Ok((n, scope))
    })
}

/// Scratch environment with `sig`'s already-resolvable `use` imports and
/// type aliases installed (and IDE recording disabled), used while
/// expanding declared types in `compile_script` before the script's body
/// compiles.
fn script_scratch_env(env: &Env, scope: &Scope, sig: &expr::Sig) -> Env {
    let mut scratch = env.clone();
    scratch.ide = ide::IdeMode::Off;
    let mut pending = Default::default();
    let mut waiting: SmallVec<[&expr::SigItem; 4]> = sig
        .items
        .iter()
        .filter(|si| matches!(si.kind, expr::SigKind::Use { reexport: false, .. }))
        .collect();
    loop {
        let before = waiting.len();
        let mut i = 0;
        while i < waiting.len() {
            let si = waiting[i];
            let expr::SigKind::Use { names, .. } = &si.kind else { unreachable!() };
            match node::module::compile_use_items(
                &mut scratch,
                &mut pending,
                si.pos,
                &si.ori,
                scope,
                false,
                false,
                names,
            ) {
                Ok(()) => drop(waiting.remove(i)),
                Err(_) => i += 1,
            }
        }
        if waiting.is_empty() || waiting.len() == before {
            break;
        }
    }
    for si in sig.items.iter() {
        if let expr::SigKind::TypeDef(td) = &si.kind
            && matches!(td.body, expr::TypeDefBody::Alias(_))
        {
            let (params, body) = Type::reset_typedef_tvars(&td.params, &td.body);
            let _ = scratch.deftype(
                &scope.lexical,
                &td.name,
                params,
                &body,
                true,
                None,
                td.name.pos_or(si.pos),
                si.pos,
                si.ori.clone(),
            );
        }
    }
    scratch
}

/// Whether a type in a script's un-bound interface might name a trait
/// (either already in `env`, declared in `sig`, or imported by `sig`'s
/// `use`s which compile after `declare_vals`).
fn script_may_be_trait(env: &Env, sig: &expr::Sig, t: &Type) -> bool {
    let Type::Ref(tr) = t else { return false };
    if env.trait_of_ref(tr).is_some() {
        return true;
    }
    let defined_type = sig.items.iter().any(|si| {
        matches!(
            &si.kind,
            expr::SigKind::TypeDef(td)
                if tr.name == [td.name.as_str()] || tr.name == ["self", td.name.as_str()]
        )
    });
    if defined_type {
        return false;
    }
    sig.items.iter().any(|si| match &si.kind {
        expr::SigKind::Trait(td) => {
            tr.name == [td.name.as_str()] || tr.name == ["self", td.name.as_str()]
        }
        expr::SigKind::Module(m) => {
            let mut parts = netidx_core::path::Path::parts(&tr.name.0);
            let first = match parts.next() {
                Some("self") => parts.next(),
                other => other,
            };
            first == Some(m.name.as_str())
        }
        expr::SigKind::Use { .. } => t.lookup_ref_probe(env).is_none(),
        _ => false,
    })
}

/// Compile a script's statements `exprs` as the one block it runs as,
/// with its names at `scope` itself: every statement is built before any
/// is checked, so a `let` takes its type from the writers below it.
/// `spec` is the block's expression; `sig`, its interface, is checked
/// over its names once the script is.
pub fn compile_script(
    ctx: &mut ExecCtx<'_>,
    flags: BitFlags<CFlag>,
    scope: &Scope,
    spec: Expr,
    exprs: &Arc<[Expr]>,
    sig: Option<&expr::Sig>,
) -> Result<Node> {
    let verify = |cx: &CompileCtx, block: &Node| match (sig, block.view()) {
        (Some(sig), NodeView::Block(b)) => {
            check_script_sig(cx, sig, &scope.lexical, &b.children)
        }
        (Some(_), _) => bail!("BUG: a script compiled to no block"),
        (None, _) => Ok(()),
    };
    compile_top(ctx, flags, spec, &verify, |ctx, spec, top_id| {
        let declared = match sig {
            Some(sig) => {
                let scratch = script_scratch_env(&ctx.env, scope, sig);
                let mut filled: LPooled<Vec<ExprId>> = LPooled::take();
                let mut vals: LPooled<Vec<(ExprId, ArcStr, Type)>> = LPooled::take();
                let refs: LPooled<Vec<&Expr>> = exprs.iter().collect();
                let written = node::written_lets(&refs, node::block_top(ctx, scope));
                let res = expr::declared::declare_vals(
                    sig,
                    exprs,
                    Some(&scratch),
                    !flags.contains(CFlag::NoBuiltins),
                    |id, name| written.contains(&(id, CompactString::new(name))),
                    |t| script_may_be_trait(&scratch, sig, t),
                    |_, parsed| {
                        Ok(parsed.scope_refs_named(&scope.lexical, &mut LPooled::take()))
                    },
                    |bind_id, name, typ, ret_id| {
                        vals.push((bind_id, name.clone(), typ.clone()));
                        if let Some(id) = ret_id {
                            filled.push(id);
                        }
                    },
                )?;
                for id in filled.drain(..) {
                    ctx.declared_returns.insert(id);
                }
                for (id, name, typ) in vals.drain(..) {
                    ctx.declared_vals.insert(id, (name, typ));
                }
                res
            }
            None => None,
        };
        let exprs = match declared {
            Some(mut v) => Arc::from_iter(v.drain(..)),
            None => exprs.clone(),
        };
        let n = node::Block::compile(
            ctx,
            flags,
            Arc::new(spec.clone()),
            scope,
            top_id,
            false,
            None,
            &exprs,
        )?;
        Ok((n, scope.clone()))
    })
    .map(|(n, _)| n)
}

/// Every node's written span and type snapshot under the checked `nodes`,
/// pre-order, for tooling that asks for types (`Ide::expr_types`). Visits
/// each lambda's definition-check body and defaults (`DefTable`), including
/// nested lambdas; a fused region is opaque, so record from a check with
/// fusion off.
pub fn record_expr_types(nodes: &[Node], out: &mut Vec<ide::ExprTypeSite>) {
    for n in nodes {
        fusion::for_each_node(n, &mut |n| {
            let spec = n.spec();
            out.push(ide::ExprTypeSite {
                ori: spec.ori.clone(),
                pos: spec.pos,
                end: spec.end.get(),
                typ: n.typ().snapshot(),
                cell: matches!(n.typ(), typ::Type::TVar(_)),
                bind: match n.view() {
                    NodeView::Ref(r) => Some(r.id),
                    _ => None,
                },
            });
            if let NodeView::Lambda(l) = n.view()
                && let Some(def) = l.def_value().downcast_ref::<node::lambda::LambdaDef>()
            {
                def.record_expr_types(out);
            }
        });
    }
}

/// Build the top-level node `spec` with `build`, then check and fuse it,
/// unwinding what it registered on failure.
fn compile_top(
    ctx: &mut ExecCtx<'_>,
    flags: BitFlags<CFlag>,
    spec: Expr,
    verify: Verify,
    build: impl FnOnce(&mut ExecCtx<'_>, &Expr, ExprId) -> Result<(Node, Scope)>,
) -> Result<(Node, Scope)> {
    let _profile = profile::phase(Phase::Compile);
    let _bounds = typ::bounds::Check::begin();
    let input = Input::enter();
    let top_id = spec.id;
    ctx.open_compile_frame(top_id);
    if !ctx.control.in_saved() {
        ctx.release_references();
        ctx.env.sweep_names();
    }
    let saved = Saved::take(ctx);
    let outer = ctx.env.enter_input();
    let st = Instant::now();
    let build_profile = profile::phase(Phase::BuildGraph);
    let compiled = build(ctx, &spec, top_id);
    drop(build_profile);
    let (mut node, out_scope) = match compiled {
        Ok(n) => n,
        Err(e) => {
            let e = input.refused(ctx, e);
            ctx.declared_returns.clear();
            ctx.declared_vals.clear();
            ctx.drop_deferred();
            if ctx.env.ide.is_lsp() {
                ctx.partial_env = Some(ctx.env.clone());
            }
            saved.restore(ctx);
            return Err(e);
        }
    };
    info!("compile time {:?}", st.elapsed());
    if let Err(err) = check_pending_imports(ctx) {
        let err = input.refused(ctx, err);
        return Err(abandon_stmt(ctx, node, saved, err));
    }
    if let Err(e) = check_and_fuse_inner(
        ctx,
        flags,
        &mut node,
        input.since,
        input.since_lambda,
        &|_| Ok(()),
        verify,
    ) {
        let e = input.refused(ctx, e);
        return Err(abandon_stmt(ctx, node, saved, e));
    }
    ctx.declared_returns.clear();
    ctx.declared_vals.clear();
    ctx.apply_deferred();
    if fusion_on(flags)
        && !flags.contains(CFlag::CheckOnly)
        && let Err(e) = check_attribute_census(ctx)
    {
        return Err(abandon_stmt(ctx, node, saved, e));
    }
    if let Err(e) = input.end(ctx, Some(node.typ())) {
        return Err(abandon_stmt(ctx, node, saved, expr::At::at(e, &spec)));
    }
    {
        let mut memo = typ::ZonkMemo::input_end();
        zonk_checked(ctx, &mut node, input.since, input.since_lambda, &mut memo);
    }
    #[cfg(debug_assertions)]
    assert_checked_zonked(ctx, &node, input.since, input.since_lambda);
    ctx.env.leave_input(outer);
    Ok((node, out_scope))
}

/// A top-level input while it compiles: a REPL input, a script or a
/// dynamic module's load. It is a compile task of its own: what an
/// earlier input made reads as decided, and a decision about it is not
/// made.
pub(crate) struct Input {
    since: BindId,
    since_lambda: LambdaId,
    writes: typ::tvar::OwnWrites,
    _abstracts: env::InAbstracts,
    _task: typ::tvar::InTask,
    _level: typ::tvar::AtLevel,
}

impl Input {
    pub(crate) fn enter() -> Self {
        use typ::tvar::{AtLevel, InTask, Level, OwnWrites, new_task};
        let _level = AtLevel::enter(Level::TOP);
        let task = new_task();
        let _task = InTask::enter(task);
        let writes = OwnWrites::enter_input(task);
        let _abstracts = env::InAbstracts::enter(env::EphemeralKeep::new());
        Self {
            since: BindId::new(),
            since_lambda: LambdaId::new(),
            writes,
            _abstracts,
            _task,
            _level,
        }
    }

    /// The end of the input, once its checks pass: what it leaves open
    /// in the types of the bindings it made, and of its value `typ`,
    /// settles ([`settle_input`]); a decision it would have made about an
    /// earlier input's type refuses it, naming the bindings that hold the
    /// type.
    pub(crate) fn end(&self, ctx: &CompileCtx, typ: Option<&Type>) -> Result<()> {
        settle_input(ctx, self.since, typ)?;
        match self.earlier_decision(ctx) {
            None => Ok(()),
            Some(m) => bail!("{m}"),
        }
    }

    /// `e`, a refusal of the input, first told as the decision about an
    /// earlier input's type it would have made, where it tried one: not
    /// made, it may be what the check then missed.
    pub(crate) fn refused(&self, ctx: &CompileCtx, e: anyhow::Error) -> anyhow::Error {
        match self.earlier_decision(ctx) {
            None => e,
            Some(m) => Told::over(e, &m),
        }
    }

    fn earlier_decision(&self, ctx: &CompileCtx) -> Option<CompactString> {
        let writes = self.writes.foreigns();
        (!writes.is_empty()).then(|| {
            format_compact!(
                "this input would decide a type of an earlier input: {}",
                earlier_binds(ctx, self.since, &writes)
            )
        })
    }
}

/// The declarations that lift a refusal: for each cell `writes` would have
/// decided, the first binding an earlier input (ids below `since`) made
/// whose type holds it, which is where the cell came from, at most three of
/// them, each with the type it would have taken where every cell it holds
/// is told and the type can be written. A later binding holding the cell
/// derives it, and its annotation would decide the cell again.
fn earlier_binds(
    ctx: &CompileCtx,
    since: BindId,
    writes: &[typ::tvar::ForeignWrite],
) -> CompactString {
    use std::fmt::Write;
    const NAMED: usize = 3;
    let mut named: SmallVec<[(&Arc<env::Bind>, Type); NAMED]> = SmallVec::new();
    for w in writes {
        let origin = ctx
            .env
            .by_id
            .iter()
            .map(|(_, b)| b)
            .filter(|b| b.id < since && annotatable(b) && w.held_by(&b.typ))
            .min_by_key(|b| b.id);
        let Some(b) = origin else { continue };
        match named.iter().position(|(n, _)| n.id == b.id) {
            Some(i) => {
                if let Some(t) = w.declared(&named[i].1) {
                    named[i].1 = t
                }
            }
            None if named.len() < NAMED => {
                named.push((b, w.declared(&b.typ).unwrap_or_else(|| b.typ.clone())))
            }
            None => (),
        }
    }
    let mut out = CompactString::new("");
    for (b, t) in &named {
        let sep = if out.is_empty() { "annotate " } else { ", " };
        let _ = write!(out, "{sep}`{}` ({})", b.name, typ::tvar::BoundAt(b, None));
        if !open_as_written(t) {
            format_with_flags(PrintFlag::DerefTVars, || {
                let _ = write!(out, " as `{t}`");
            });
        }
    }
    if out.is_empty() {
        out.push_str("annotate the binding it decides");
    }
    out
}

/// Whether `t` holds a cell nothing decided where a declaration writes
/// it: a function type's throws, written nowhere, throw nothing.
fn open_as_written(t: &Type) -> bool {
    crate::stack::ensure_sufficient(|| match t {
        Type::TVar(tv) => tv.binding().is_none_or(|b| open_as_written(&b)),
        Type::Fn(ft) => {
            ft.args.iter().any(|a| open_as_written(&a.typ))
                || ft.vargs.as_ref().is_some_and(open_as_written)
                || open_as_written(&ft.rtype)
        }
        t => {
            let mut open = false;
            t.for_each_child(&mut |c| open = open || open_as_written(c));
            open
        }
    })
}

/// Whether a refusal may ask for `b` to be annotated: a lowering's binding
/// may not, nor the cell a reference to an unnamed expression binds,
/// which is named by its text (`&mut never()`).
fn annotatable(b: &env::Bind) -> bool {
    !is_lowered(&b.name) && !b.name.starts_with('&')
}

/// Settle what an input leaves open in the types of the bindings it made
/// (ids from `since`) and of its value `typ` ([`typ::settle::settle_input`]).
fn settle_input(ctx: &CompileCtx, since: BindId, typ: Option<&Type>) -> Result<()> {
    let mut made: LPooled<Vec<&Arc<env::Bind>>> = ctx
        .env
        .by_id
        .iter()
        .filter(|(id, b)| **id >= since && !is_lowered(&b.name))
        .map(|(_, b)| b)
        .collect();
    made.sort_unstable_by_key(|b| b.id);
    let mut types: LPooled<Vec<&Type>> = made.iter().map(|b| &b.typ).collect();
    types.extend(typ);
    typ::settle::settle_input(&ctx.env, &types).map_err(|(i, e)| match made.get(i) {
        Some(b) => Told::over(
            e,
            &format_compact!(
                "settling the type of `{}` ({})",
                b.name,
                typ::tvar::BoundAt(b, None)
            ),
        ),
        None => e,
    })
}

pub(crate) fn check_attribute_targets(node: &Node, ctx: &CompileCtx) -> Result<()> {
    stack::ensure_sufficient(|| {
        if let Some(dec) = &node.spec().dec {
            for attr in dec.attrs.iter() {
                if let Some(check) = ctx.lookup_attribute_target(&attr.name) {
                    check(attr, node)?;
                }
            }
        }
        let mut res = Ok(());
        node.for_each_child(&mut |c| {
            if res.is_ok() {
                res = check_attribute_targets(c, ctx);
            }
        });
        res
    })
}

pub(crate) fn check_attribute_census(ctx: &CompileCtx) -> Result<()> {
    let census = ctx.attr_census.lock();
    // with no JIT no walk ran: `#[native]` cannot hold, the others
    // assert nothing
    if !census.is_empty()
        && let Err(e) = ctx.fusion.jit().map(|_| ())
    {
        let native = <Native as Attribute>::NAME;
        let spec = census.iter().find(|spec| {
            let attrs = spec.dec.as_ref().map(|d| &*d.attrs).unwrap_or(&[]);
            attrs.iter().any(|a| a.name == native)
        });
        if let Some(spec) = spec {
            let e = expr::At::at(Told::over(e, "#[native] cannot hold"), spec);
            drop(census);
            return Err(e);
        }
    } else if !census.is_empty() {
        let dispatched = ctx.attr_dispatched.lock();
        let absorbed = ctx.attr_absorbed.lock();
        for spec in census.iter() {
            if !dispatched.contains(&spec.id) && !absorbed.contains(&spec.id) {
                let e = ::anyhow::anyhow!(
                    "attribute in a position the fusion pass cannot check — \
                     put the decorated expression in its own statement \
                     (or a select arm)"
                );
                let e = expr::At::at(e, spec);
                drop(census);
                drop(dispatched);
                drop(absorbed);
                return Err(e);
            }
        }
    }
    Ok(())
}

pub(crate) fn with_attribute_frame<T>(
    ctx: &mut CompileCtx,
    f: impl FnOnce(&mut CompileCtx) -> T,
) -> T {
    let census = mem::take(ctx.attr_census.get_mut());
    let dispatched = mem::take(ctx.attr_dispatched.get_mut());
    let absorbed = mem::take(ctx.attr_absorbed.get_mut());
    let result = f(ctx);
    *ctx.attr_census.get_mut() = census;
    *ctx.attr_dispatched.get_mut() = dispatched;
    *ctx.attr_absorbed.get_mut() = absorbed;
    result
}

/// Unwind a statement that was built but failed its checks: delete what
/// it registered (runtime refs, lambda and `<-` target entries), then
/// restore the environment it started from.
fn abandon_stmt(
    ctx: &mut ExecCtx<'_>,
    mut node: Node,
    saved: Saved,
    e: anyhow::Error,
) -> anyhow::Error {
    ctx.declared_returns.clear();
    ctx.declared_vals.clear();
    if ctx.env.ide.is_lsp() {
        ctx.partial_env = Some(ctx.env.clone());
    }
    saved.rollback(ctx, |ctx| {
        node.delete(ctx);
        ctx.drop_deferred();
    });
    e
}

/// Whether `t` holds a generic cell, a variable of a function it holds that
/// a read copies.
pub(crate) fn holds_generic(t: &Type) -> bool {
    if t.has_scheme() {
        return true;
    }
    let mut cells: LPooled<AHashMap<usize, typ::TVar>> = LPooled::take();
    t.reached_cells(&mut cells);
    cells.values().any(|tv| tv.level().is_generic())
}
