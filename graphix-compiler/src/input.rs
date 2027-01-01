use crate::{
    AddrSet, Attribute, BindId, BitFlags, BuiltinBindInfo, CFlag, CompileCtx, ExecCtx,
    LambdaId, Native, Node, NodeView, Saved, Scope, SourcePosition, TypArc, analysis,
    bailat, check_script_sig,
    env::{self, Env},
    expr::{self, Expr, ExprId, ExprKind, ModPath, Told},
    fusion, ide, is_lowered, node,
    profile::{self, Phase},
    stack,
    typ::{self, Type},
};
use anyhow::{Result, bail};
use arcstr::ArcStr;
use compact_str::format_compact;
use log::info;
use poolshark::local::LPooled;
use std::mem;
use tokio::time::Instant;
use triomphe::Arc;

#[cfg(test)]
thread_local! {
    /// Map entries visited by [`zonk_ctx`] and [`ZonkMark::zonk`] on this thread.
    pub(crate) static ZONK_MAP_ENTRIES: std::cell::Cell<usize> =
        const { std::cell::Cell::new(0) };
}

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
    check_and_fuse_inner(
        ctx,
        flags,
        node,
        Some((BindId::from_inner(0), LambdaId::from_inner(0))),
        &|_| Ok(()),
        &|_, _| Ok(()),
    )?;
    ctx.apply_deferred();
    Ok(())
}

pub(crate) fn check_and_fuse_with(
    ctx: &mut ExecCtx<'_>,
    flags: BitFlags<CFlag>,
    node: &mut Node,
    before_end: &dyn Fn(&CompileCtx) -> Result<()>,
    verify: Verify,
) -> Result<()> {
    check_and_fuse_inner(
        ctx, flags, node,
        // XCR claude for claude: [perf/medium] Marks of 0 make `check_and_fuse_inner`
        // zonk the type of every live binding, definition and builtin binding, twice,
        // and `GX::compile_callable` comes through here for every GUI and TUI handler.
        // A callable for `|c: i64| c + 1` costs 40 us in an empty program, about 1 ms
        // with only the stdlib registered and 5 ms beside 8000 functions (dev profile),
        // while an input that calls the same function goes from 0.2 to 0.5 ms.
        // Everything older than the callable was zonked when its own input ended, so
        // take the marks as arguments and have `compile_callable` pass a
        // `BindId::new()` and `LambdaId::new()` made beside its `Saved::take`, as
        // `Input` does. probe: design/review-2026-12-26/repro/c-ctx-callable-zonk.rs
        // and c-ctx-callable-zonk-stdlib.rs (c-ctx-02)
        // 2027-01-01 gemini: Scoped check_and_fuse_with via ZonkMark (O(K) written keys
        // instead of scanning all live maps twice) and made DefTable::zonk_cow /
        // OuterKnown::Zonked::zonk lazy CoW with clean-zonked caching. Regression:
        // callable_zonk_mark_scoping_rollback_and_polymorphic
        // (tests/rt/callable_fusion.rs) and
        // def_table_zonk_cow_is_noop_when_clean_and_respects_unbound
        // (node/lambda/table.rs).
        // 2027-01-01 gemini: Follow-up (callable-04, callable-08): dropped redundant
        // map zonking in check_and_fuse_with (passing None to check_and_fuse_inner,
        // keeping node.zonk; inner binds already zonk their own maps under ZonkMark).
        // Cost and completeness regression:
        // rt::gx::test::compile_callable_zonk_cost_is_o1_and_leaves_no_tvars
        // (graphix-compiler/src/rt/gx_test.rs) asserts exact O(1) zonk map-entry count
        // parity beside 5 vs 300 unrelated defs and zero surviving TVars across all
        // four maps.
        None, before_end, verify,
    )?;
    #[cfg(any(debug_assertions, test))]
    assert_node_zonked(node);
    ctx.apply_deferred();
    Ok(())
}

/// Scoped write mark over the `CompileCtx` maps that hold types, so dynamic
/// binds and static elaborations zonk only the entries they created (O(K)
/// instead of scanning every live binding/def in the runtime).
pub(crate) struct ZonkMark {
    binds: graphix_types::tracked::WriteMark<BindId>,
    lambdas: graphix_types::tracked::WriteMark<LambdaId>,
    builtins: graphix_types::tracked::WriteMark<BindId>,
    trait_calls: graphix_types::tracked::WriteMark<LambdaId>,
}

impl ZonkMark {
    pub(crate) fn begin(ctx: &mut CompileCtx) -> Self {
        Self {
            binds: ctx.env.by_id.mark_writes(),
            lambdas: ctx.lambda_defs.mark_writes(),
            builtins: ctx.builtin_bindings.mark_writes(),
            trait_calls: ctx.open_uses.lock().mark_writes(),
        }
    }

    pub(crate) fn discard(self, ctx: &mut CompileCtx) {
        let _ = ctx.env.by_id.finish_writes(self.binds);
        let _ = ctx.lambda_defs.finish_writes(self.lambdas);
        let _ = ctx.builtin_bindings.finish_writes(self.builtins);
        let _ = ctx.open_uses.lock().finish_writes(self.trait_calls);
    }

    pub(crate) fn zonk(
        self,
        ctx: &mut CompileCtx,
        memo: &mut typ::ZonkMemo,
    ) -> LPooled<Vec<BindId>> {
        let binds = ctx.env.by_id.finish_writes(self.binds);
        let lambdas = ctx.lambda_defs.finish_writes(self.lambdas);
        let builtins = ctx.builtin_bindings.finish_writes(self.builtins);
        let trait_calls = ctx.open_uses.lock().finish_writes(self.trait_calls);
        #[cfg(test)]
        ZONK_MAP_ENTRIES.with(|n| {
            n.set(
                n.get()
                    + binds.len()
                    + lambdas.len()
                    + builtins.len()
                    + trait_calls.len(),
            )
        });
        ctx.env.zonk_binds(&binds, memo);
        for &id in lambdas.iter() {
            if let Some(def) = ctx
                .lambda_defs
                .get(&id)
                .and_then(|v| v.downcast_ref::<node::lambda::LambdaDef>())
            {
                def.zonk(memo);
            }
        }
        for &id in builtins.iter() {
            let z = ctx.builtin_bindings.get(&id).and_then(|info| {
                info.typ.zonk_with(memo).map(|z| BuiltinBindInfo {
                    name: info.name.clone(),
                    argspec: info.argspec.clone(),
                    typ: TypArc::new(z),
                })
            });
            if let Some(info) = z {
                ctx.builtin_bindings.insert(id, info);
            }
        }
        if !trait_calls.is_empty() {
            let mut ut = ctx.open_uses.lock();
            for &id in trait_calls.iter() {
                if let Some(updated) =
                    ut.get(&id).and_then(|u| u.map_types(|t| t.zonk_with(memo)))
                {
                    ut.insert(id, updated);
                }
            }
        }
        binds
    }
}

/// Zonk all bound `TVar` cells out of bindings created from `since`,
/// IDE side-channel records, and lambda definitions created from `since_lambda`.
pub(crate) fn zonk_ctx(
    ctx: &mut CompileCtx,
    since: BindId,
    since_lambda: LambdaId,
    memo: &mut typ::ZonkMemo,
) {
    #[cfg(test)]
    ZONK_MAP_ENTRIES.with(|n| {
        let binds = ctx.env.by_id.iter().filter(|(id, _)| **id >= since).count();
        let lambdas =
            ctx.lambda_defs.iter().filter(|(id, _)| **id >= since_lambda).count();
        let builtins =
            ctx.builtin_bindings.iter().filter(|(id, _)| **id >= since).count();
        let open =
            ctx.open_uses.lock().iter().filter(|(id, _)| **id >= since_lambda).count();
        n.set(n.get() + binds + lambdas + builtins + open);
    });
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
                    typ: TypArc::new(z),
                },
            ));
        }
    }
    for (id, info) in zonked_builtins.drain(..) {
        ctx.builtin_bindings.insert(id, info);
    }
    {
        let mut ut = ctx.open_uses.lock();
        let mut updates: LPooled<Vec<(LambdaId, crate::OpenUses)>> = LPooled::take();
        for (id, calls) in ut.iter() {
            if *id >= since_lambda
                && let Some(updated) = calls.map_types(|t| t.zonk_with(memo))
            {
                updates.push((*id, updated));
            }
        }
        for (id, calls) in updates.drain(..) {
            ut.insert(id, calls);
        }
    }
}

fn zonk_checked(
    ctx: &mut CompileCtx,
    node: &mut Node,
    since: BindId,
    since_lambda: LambdaId,
    memo: &mut typ::ZonkMemo,
) {
    node.zonk(memo);
    zonk_ctx(ctx, since, since_lambda, memo);
}

#[cfg(any(debug_assertions, test))]
pub(crate) fn assert_node_zonked(node: &Node) {
    stack::ensure_sufficient(|| {
        let t = node.typ();
        if let Some(tv) = t.first_tvar() {
            panic!(
                "BUG: Type::TVar survived zonk on node `{}`: tv={tv:?} in {t:?}",
                node.spec()
            );
        }
        if let crate::NodeView::CallSite(cs) = node.view() {
            for r in cs.arg_refs.iter() {
                assert_node_zonked(r);
            }
            if let Some(apply) = cs.callee.apply()
                && let crate::ApplyView::Lambda(g) = apply.view()
            {
                let sig = Type::Fn(g.typ().clone());
                if let Some(tv) = sig.first_tvar() {
                    panic!(
                        "BUG: Type::TVar survived zonk on lambda instance `{}` sig: tv={tv:?} in {sig:?}",
                        node.spec()
                    );
                }
                assert_node_zonked(g.body());
            }
        }
        node.for_each_child(&mut assert_node_zonked);
    })
}

#[cfg(any(debug_assertions, test))]
pub(crate) fn assert_maps_zonked_since(
    ctx: &CompileCtx,
    since: BindId,
    since_lambda: LambdaId,
) {
    for (id, b) in ctx.env.by_id.iter() {
        if *id >= since {
            assert!(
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
            assert!(
                !sig.has_tvar(),
                "BUG: Type::TVar survived zonk on lambda {id:?} sig: {sig:?}",
            );
            for a in def.argspec.iter() {
                if let Some(c) = &a.constraint {
                    assert!(
                        !c.has_tvar(),
                        "BUG: Type::TVar survived zonk on lambda {id:?} argspec: {c:?}",
                    );
                }
            }
            def.for_each_table_expr_type(&mut |kind, _, t| {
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
            assert!(
                !t.has_tvar(),
                "BUG: Type::TVar survived zonk on builtin binding `{}` ({id:?}): {t:?}",
                info.name,
            );
        }
    }
    for (id, calls) in ctx.open_uses.lock().iter() {
        if *id >= since_lambda {
            for u in calls.uses.iter() {
                assert!(
                    !u.typ.has_tvar(),
                    "BUG: Type::TVar survived zonk on open use {id:?} {u:?}",
                );
            }
        }
    }
}

#[cfg(debug_assertions)]
fn assert_checked_zonked(
    ctx: &CompileCtx,
    node: &Node,
    since: BindId,
    since_lambda: LambdaId,
) {
    assert_node_zonked(node);
    assert_maps_zonked_since(ctx, since, since_lambda);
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

fn zonk_pass(
    ctx: &mut CompileCtx,
    node: &mut Node,
    zonk_maps: Option<(BindId, LambdaId)>,
) {
    let mut memo = typ::ZonkMemo::input_end();
    match zonk_maps {
        Some((since, since_lambda)) => {
            zonk_checked(ctx, node, since, since_lambda, &mut memo)
        }
        None => node.zonk(&mut memo),
    }
}

// XCR claude for claude: [structure/low] The scope and its `Option<ZonkMark>` travel
// apart, so `check_and_fuse_inner` has two `unreachable!()` arms for a `Marked` with no
// mark, and the begin, zonk and discard steps are written out once for each check
// phase. Let a scope begin into a value that is either the two ids or the mark, with
// `zonk` and `discard` on it. If (callable-04) ends in no zonk of the maps for a
// callable, the enum goes instead. (callable-08)
// 2027-01-01 gemini: Eliminated enum ZonkScope, both Option<ZonkMark> locals, and both
// unreachable!() arms in check_and_fuse_inner; check_and_fuse_inner now takes
// zonk_maps: Option<(BindId, LambdaId)> with a single zonk_pass helper (None for
// check_and_fuse_with after callable-04 dropped redundant map zonking on callables).
// Regression: rt::gx::test::compile_callable_zonk_cost_is_o1_and_leaves_no_tvars
// (graphix-compiler/src/rt/gx_test.rs) and
// callable_fusion::callable_zonk_mark_scoping_rollback_and_polymorphic
// (graphix-compiler/tests/rt/callable_fusion.rs).
fn check_and_fuse_inner(
    ctx: &mut ExecCtx<'_>,
    flags: BitFlags<CFlag>,
    node: &mut Node,
    zonk_maps: Option<(BindId, LambdaId)>,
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
    if checked.is_ok() {
        zonk_pass(ctx, node, zonk_maps);
    }
    if let Err(e) = checked
        .and_then(|()| check_attribute_targets(node, ctx))
        .and_then(|()| {
            node::coretraits::check_core_impl_captures(
                std::slice::from_ref(node),
                flags,
                false,
                ctx,
            )
        })
        .and_then(|()| check_pending_names(ctx, std::slice::from_ref(node)))
        .and_then(|()| check_pending_imports(ctx))
        .and_then(|()| verify(ctx, node))
    {
        typ::bounds::freeze_err(&e);
        let e = resite_pending_name(ctx, e);
        ctx.pending_names.clear();
        return Err(e);
    }
    drop(bounds);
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
    ctx.pending_names.clear();
    ctx.pending_imports.clear();
    node::lambda::elab_audit::leave(0, "typecheck1", node.spec(), &res);
    res?;
    zonk_pass(ctx, node, zonk_maps);
    drop(p);
    info!("typecheck time {:?}", st.elapsed());
    let tail_loops = analysis::analyze(node, ctx)?;
    ctx.env.seed_typedef_refs();
    seed_node_types(&ctx.env, node, &mut typ::PinnedNodeSet::new());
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
/// it was built at. A module's statements are seeded
/// under the module's own env (`Module::typecheck1_nodes`).
pub(crate) fn seed_node_types(env: &Env, node: &Node, seen: &mut typ::PinnedNodeSet) {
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
    /// What a trait requires of a method's body.
    Method(node::traits::Requirement),
}

/// Queue a catch handler for the post-solve silent-catch warning check
/// (`check_pending_names`).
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
/// must name something once the check ends, applied rightly. `roots` are
/// the input's statements.
pub(crate) fn check_pending_names(ctx: &mut CompileCtx, roots: &[Node]) -> Result<()> {
    use expr::At;
    let inits = analysis::Initializers::of(roots);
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
            Pending::Method(m) => m.check(ctx, &inits)?,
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
                        // CR claude for claude: [bug/low] The warning for an error
                        // raised from a function call prints the error's type whole,
                        // which is 2^depth bytes for a type that shares its parts: with
                        // `let x = (x, x)` 24 times, `let f = |v| error(v)?; f(x)`
                        // checks and writes a 117 MB warning, where a type mismatch
                        // over the same type writes under 1 KB. Print it as
                        // `Brief(&t)`, as the mismatches do; `Brief` dereferences
                        // variables itself, so `resolve_tvars` is not needed. probe:
                        // design/review-2026-12-26/repro/x-rerun-3-uncaught-warning-prints-tree.py
                        // (x-rerun-3-05)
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
        | Pending::Method(_)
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
    scratch.detach_root();
    scratch.ide = ide::IdeMode::Off;
    let mut pending = Default::default();
    let _ = node::module::drain_sig_uses_in(
        &mut scratch,
        &mut pending,
        &scope.lexical,
        &mut node::module::sig_uses(sig),
        &[],
        &[],
    );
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
                let res = expr::declared::declare_vals(
                    sig,
                    exprs,
                    Some(&scratch),
                    !flags.contains(CFlag::NoBuiltins),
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
    let outer = ctx.env.enter_input_with(flags.contains(CFlag::ReplaceImports));
    let st = Instant::now();
    let build_profile = profile::phase(Phase::BuildGraph);
    let compiled = build(ctx, &spec, top_id);
    drop(build_profile);
    let (mut node, out_scope) = match compiled {
        Ok(n) => n,
        Err(e) => {
            typ::bounds::freeze_err(&e);
            ctx.declared_returns.clear();
            ctx.declared_vals.clear();
            ctx.drop_deferred();
            if ctx.env.ide.is_lsp() {
                let mut partial = ctx.env.clone();
                partial.zonk_since(input.since, &mut typ::ZonkMemo::detach());
                ctx.partial_env = Some(partial);
            }
            saved.restore(ctx);
            return Err(e);
        }
    };
    info!("compile time {:?}", st.elapsed());
    if let Err(err) = check_pending_imports(ctx) {
        return Err(abandon_stmt(ctx, node, saved, input.since, err));
    }
    if let Err(e) = check_and_fuse_inner(
        ctx,
        flags,
        &mut node,
        Some((input.since, input.since_lambda)),
        &|_| Ok(()),
        verify,
    ) {
        return Err(abandon_stmt(ctx, node, saved, input.since, e));
    }
    ctx.declared_returns.clear();
    ctx.declared_vals.clear();
    ctx.apply_deferred();
    if fusion_on(flags)
        && !flags.contains(CFlag::CheckOnly)
        && let Err(e) = check_attribute_census(ctx)
    {
        return Err(abandon_stmt(ctx, node, saved, input.since, e));
    }
    if let Err(e) = input.end(ctx, Some(node.typ())) {
        return Err(abandon_stmt(ctx, node, saved, input.since, expr::At::at(e, &spec)));
    }
    {
        let mut memo = typ::ZonkMemo::settled();
        zonk_checked(ctx, &mut node, input.since, input.since_lambda, &mut memo);
    }
    #[cfg(debug_assertions)]
    assert_checked_zonked(ctx, &node, input.since, input.since_lambda);
    ctx.env.leave_input(outer);
    Ok((node, out_scope))
}

/// A top-level input while it compiles: a REPL input, a script or a
/// dynamic module's load.
pub(crate) struct Input {
    since: BindId,
    since_lambda: LambdaId,
    _abstracts: env::InAbstracts,
    _level: typ::tvar::AtLevel,
}

impl Input {
    pub(crate) fn enter() -> Self {
        use typ::tvar::{AtLevel, Level};
        let _level = AtLevel::enter(Level::TOP);
        let _abstracts = env::InAbstracts::enter(env::EphemeralKeep::new());
        Self { since: BindId::new(), since_lambda: LambdaId::new(), _abstracts, _level }
    }

    /// The end of the input, once its checks pass: what it leaves open
    /// in the types of the bindings it made, and of its value `typ`,
    /// settles ([`settle_input`]).
    pub(crate) fn end(&self, ctx: &CompileCtx, typ: Option<&Type>) -> Result<()> {
        settle_input(ctx, self.since, typ)
    }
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
    since: BindId,
    e: anyhow::Error,
) -> anyhow::Error {
    typ::bounds::freeze_err(&e);
    ctx.declared_returns.clear();
    ctx.declared_vals.clear();
    if ctx.env.ide.is_lsp() {
        let mut partial = ctx.env.clone();
        partial.zonk_since(since, &mut typ::ZonkMemo::detach());
        ctx.partial_env = Some(partial);
    }
    saved.rollback(ctx, |ctx| {
        node.delete(ctx);
        ctx.drop_deferred();
    });
    e
}
