use super::{
    ArgStage, CallSite, Callee, LoadWatch,
    defaults::{ClockedDefault, KeptImpls},
    feeds::{
        Absent, ArgsOut, Feeds, Keep, Pass, Published, QuietAtRoot, Unborn,
        collect_callee_refs, instance_boundary, publish_production, update_args,
        update_args_in_order,
    },
    resolve::{DeferredTailLoopsFrame, FnParams},
};
use crate::{
    Apply, ApplyView, BindMode, CFlag, CompileCtx, DefAssertionKind, ExecCtx, Node,
    NodeView, Refs, ResolvingLambda, Scope, Tag, TagValue, Update, View, analysis,
    cost::ForkSite,
    ctx::NotRecursion,
    dbgenv,
    expr::Expr,
    fusion::{
        self,
        emit::{BodyCx, CompiledExpr},
        share,
    },
    image::ImageBuf,
    node::{
        lambda::{InstanceTypes, LambdaDef},
        wake::{FreshFrame, TrackedFires},
    },
    perfdbg,
    typ::{Type, tvar::current_level},
};
use anyhow::{Context, Result, bail};
use compact_str::format_compact;
use enumflags2::BitFlags;
use log::warn;
use netidx_core::pack::PackError;
use netidx_value::Value;
use smallvec::SmallVec;
use std::{mem, sync::atomic::Ordering::Relaxed};
use triomphe::Arc as TArc;

impl CallSite {
    pub(super) fn clear_prepared_bind(&mut self, ctx: &mut CompileCtx) {
        if let Some(watches) = self.load_watch.take() {
            for watch in watches.into_iter() {
                ctx.discard_reader(watch.load.reload_var(), watch.reader);
            }
        }
        self.callee_refs.take();
        self.runtime_recursive.store(false, Relaxed);
        self.not_recursion = NotRecursion::default();
        if let Some(apply) = self.callee.take_apply() {
            ctx.discard_apply(apply);
        }
        // the arguments change: whether they may fork is decided again
        self.fork = ForkSite::default();
        for n in self.arg_refs.drain(..) {
            ctx.discard(n);
        }
        self.args.retain(|_, arg| {
            if arg.stage.is_default() {
                ctx.discard_stored(arg.id);
                if let Some(n) = arg.node.take() {
                    ctx.discard(n);
                }
                false
            } else {
                true
            }
        });
    }

    /// The instance of `f` a run-time bind dispatches.
    fn setup_dynamic_bind(
        &mut self,
        ctx: &mut CompileCtx,
        scope: &Scope,
        flags: BitFlags<CFlag>,
        f: &LambdaDef,
    ) -> Result<(Box<dyn Apply>, FnParams)> {
        let kept = self.kept.clone();
        self.prepare_bind(ctx, scope, flags, f, KeptImpls::Saved(kept.as_deref()))?;
        let context =
            |spec: &Expr| format_compact!("a run-time bind at {spec} did not type");
        // a site its check never typed sees the callee as a call would
        let view = match &self.ftype {
            Some(ft) => {
                let view = ft.instantiate(current_level()).resolve_tvars();
                self.instance_signature(ctx, &view, f)
                    .with_context(|| context(&self.spec))?
                    .unwrap_or(view)
            }
            None => f.sig().instantiate(current_level()),
        };
        let mode = BindMode::Dynamic(&view, self.kept.as_deref());
        let mut apply = f
            .instantiate(scope, ctx, &mut self.arg_refs, mode, self.top_id)
            .with_context(|| context(&self.spec))?;
        let params = self.register_fn_params(ctx, &*apply, &apply.typ(), f.source, false);
        if let Err(e) = apply.typecheck0(ctx, &mut self.arg_refs) {
            Self::unregister_fn_params(ctx, params, false);
            ctx.discard_apply(apply);
            return Err(e.context(context(&self.spec)));
        }
        Ok((apply, params))
    }

    fn bind(
        &mut self,
        ctx: &mut ExecCtx<'_>,
        fv: Value,
        f: &LambdaDef,
        set: &mut Published,
        call_tag: Option<Tag>,
    ) -> Result<()> {
        let promote_static =
            self.deferred_collection(ctx).is_some() && f.env.load.is_empty();
        f.pin_captures(ctx.control.lives());
        // the previous binding leaves in a batch of its own, so the build's
        // holds only what it made: a failed build registers nothing it
        // recorded, and its deletes cancel only its own pending refs
        self.clear_prepared_bind(ctx);
        ctx.apply_deferred();
        let saved = crate::Saved::take(ctx);
        match self.build_bound(ctx, fv, f) {
            Ok(()) => {
                if promote_static
                    && let Callee::DynamicBound { apply, .. } =
                        mem::replace(&mut self.callee, Callee::DynamicUnbound)
                {
                    self.set_callee(Callee::to_static(apply, false));
                    self.step_due = false;
                }
                ctx.control.rebuilt();
                ctx.apply_deferred();
            }
            Err(e) => {
                saved.rollback(ctx, |ctx| {
                    self.clear_prepared_bind(ctx);
                    ctx.drop_deferred();
                });
                return Err(e);
            }
        }
        if !ctx.control.interrupted() {
            self.prime_bound(ctx, set, call_tag);
        }
        Ok(())
    }

    /// Build this site's instance of the slot callee its function is the
    /// constant of, in the compile task `ctx`, ahead of its first
    /// dispatch. A no-op for any other site.
    pub(crate) fn prebind(&mut self, ctx: &mut CompileCtx) {
        let NodeView::Constant(c) = self.fnode.view() else { return };
        let fv = c.value.clone();
        self.prebind_value(ctx, fv);
    }

    /// Build this site's instance of the callee `fv` ahead of its first
    /// dispatch, leaving it [`Callee::Prebound`].
    pub(crate) fn prebind_value(&mut self, ctx: &mut CompileCtx, fv: Value) {
        if self.is_fresh() || !matches!(self.callee, Callee::DynamicUnbound) {
            return;
        }
        let Some(f) = fv.downcast_ref::<LambdaDef>() else { return };
        if !ctx.lambda_defs.contains_key(&f.id) {
            return;
        }
        let saved = crate::Saved::take(ctx);
        let prev_refs = mem::take(&mut ctx.pending_refs);
        let prev_discarded = mem::take(&mut ctx.discarded);
        match self.build_bound(ctx, fv.clone(), f) {
            Ok(()) => {
                let mut new_refs = mem::replace(&mut ctx.pending_refs, prev_refs);
                if new_refs.len() > ctx.pending_refs.len() {
                    mem::swap(&mut new_refs, &mut ctx.pending_refs);
                }
                for (k, n) in new_refs {
                    *ctx.pending_refs.entry(k).or_default() += n;
                }
                let new_discarded = mem::replace(&mut ctx.discarded, prev_discarded);
                ctx.discarded.extend(new_discarded);
                let Callee::DynamicBound { apply, .. } =
                    mem::replace(&mut self.callee, Callee::DynamicUnbound)
                else {
                    unreachable!("a built callee is bound")
                };
                self.set_callee(Callee::Prebound { def: fv, apply })
            }
            Err(e) => {
                let msg =
                    format_compact!("{}: binding the callee failed: {e:#}", self.spec);
                crate::node::error::report_failure!(&msg);
                self.clear_prepared_bind(ctx);
                ctx.pending_refs = prev_refs;
                ctx.discarded = prev_discarded;
                saved.restore(ctx);
                self.set_callee(Callee::Failed(fv));
            }
        }
    }

    /// The `LambdaDef` value this site is bound or prebound to, if any.
    pub(crate) fn bound_def(&self) -> Option<&Value> {
        match &self.callee {
            Callee::DynamicBound { def, .. } | Callee::Prebound { def, .. } => Some(def),
            _ => None,
        }
    }

    /// Instantiate, typecheck, zonk, and elaborate `f` into `DynamicBound`
    /// without fusing its body yet.
    pub(crate) fn bind_unfused(
        &mut self,
        ctx: &mut CompileCtx,
        fv: Value,
        f: &LambdaDef,
    ) -> Result<analysis::TailLoops> {
        let _bind_span = perfdbg::span(&perfdbg::BIND_NS);
        if perfdbg::enabled() {
            perfdbg::BIND_CALLS.fetch_add(1, Relaxed);
        }
        if f.env.load.is_retired() {
            bail!("callee belongs to a retired dynamic module load");
        }
        let (scope, flags) = (self.scope.clone(), self.flags);
        crate::node::as_runtime_bind(ctx, |ctx| {
            let (apply, params) = crate::typ::bounds::scoped(|| {
                let zmark = crate::ZonkMark::begin(ctx);
                let setup_span = perfdbg::span(&perfdbg::SETUP_NS);
                let res = self
                    .setup_dynamic_bind(ctx, &scope, flags, f)
                    .inspect_err(crate::typ::bounds::freeze_err);
                drop(setup_span);
                match res {
                    Ok((mut apply, params)) => {
                        let mut memo = crate::typ::ZonkMemo::input_end();
                        apply.zonk_types(&mut memo);
                        if let Some(ft) = &mut self.ftype
                            && let Some(z) = ft.zonk_with(&mut memo)
                        {
                            *ft = crate::TypArc::new(z);
                        }
                        for (_, a) in self.args.iter_mut() {
                            if let Some(n) = &mut a.node {
                                n.zonk(&mut memo);
                            }
                        }
                        for r in self.arg_refs.iter_mut() {
                            r.zonk(&mut memo);
                        }
                        zmark.zonk(ctx, &mut memo);
                        Ok((apply, params))
                    }
                    Err(e) => {
                        zmark.discard(ctx);
                        Err(e)
                    }
                }
            })?;
            let res = self
                .elaborate_bound(ctx, fv, f, apply)
                .inspect_err(crate::typ::bounds::freeze_err);
            Self::unregister_fn_params(ctx, params, res.is_ok());
            res
        })
    }

    /// Instantiate, typecheck, zonk, elaborate, and attach a static target for
    /// `f` so fusion compiles the root call site as a direct lambda call.
    pub(crate) fn bind_standalone(
        &mut self,
        ctx: &mut CompileCtx,
        fv: Value,
        f: &LambdaDef,
    ) -> Result<analysis::TailLoops> {
        let tail_loops = self.bind_unfused(ctx, fv, f)?;
        if let Some(apply) = self.callee.apply()
            && let ApplyView::Lambda(g) = apply.view()
        {
            self.static_target = Some(super::StaticCallTarget {
                definition: f.id,
                instance: g.instance_id(),
                ftype: apply.typ(),
            });
        }
        Ok(tail_loops)
    }

    /// Build, check and analyze this site's instance of `f` (the value
    /// `fv`) as a run-time bind, a compile task of its own, leaving it
    /// `DynamicBound`.
    fn build_bound(
        &mut self,
        ctx: &mut CompileCtx,
        fv: Value,
        f: &LambdaDef,
    ) -> Result<()> {
        crate::with_attribute_frame(ctx, |ctx| -> Result<()> {
            let tail_loops = self.bind_unfused(ctx, fv, f)?;
            if !ctx.fusion.disabled() && !ctx.control.interrupted() {
                let recorded = ctx.fusion.stats.failed.len();
                let fused = self.fuse_bound(ctx, f, tail_loops);
                ctx.fusion.keep_new_failures(recorded);
                fused?;
            }
            Ok(())
        })?;
        if !f.env.load.is_empty() {
            let mut watches = SmallVec::new();
            for load in f.env.load.tokens() {
                let reader = ctx.late_reader(self.top_id);
                ctx.record_reader(load.reload_var(), reader.clone());
                watches.push(LoadWatch { load: load.clone(), reader });
            }
            self.load_watch = Some(Box::new(watches));
        }
        Ok(())
    }

    /// Fuse this site's compiled omitted defaults and its bound apply, in
    /// the same order for a collection prototype and its slots.
    pub(crate) fn fuse_defaults_and_apply(&mut self, ctx: &mut CompileCtx) -> Result<()> {
        fusion::fuse_parts(
            self.args
                .values_mut()
                .filter(|a| a.stage.is_default())
                .filter_map(|a| a.node.as_mut()),
            ctx,
        )?;
        if let Some(apply) = self.callee.apply_mut() {
            apply.fuse(ctx)?;
        }
        Ok(())
    }

    /// Fuse the instance of `f` [`Self::build_bound`] just built, and
    /// check the assertions the bind reaches.
    fn fuse_bound(
        &mut self,
        ctx: &mut CompileCtx,
        f: &LambdaDef,
        tail_loops: analysis::TailLoops,
    ) -> Result<()> {
        let asserted = !ctx.attr_census.lock().is_empty()
            || tail_loops.checking()
            || ctx.def_assertions.lock().iter().any(|a| {
                matches!(
                    a.kind,
                    DefAssertionKind::TailRecursive | DefAssertionKind::TailLoop
                )
            });
        let frame = DeferredTailLoopsFrame::enter();
        if let Some(share) = self.share.clone() {
            if self.callee.apply().is_some() {
                share::fuse_slot(ctx, &share, self.top_id, |ctx| {
                    self.fuse_defaults_and_apply(ctx)
                })?;
            }
        } else if ctx.fusion.available() {
            if self.args.values().any(|a| a.stage.is_default() && a.node.is_some()) {
                fusion::fuse_bound_defaults(
                    ctx,
                    self.top_id,
                    f,
                    self.args
                        .values_mut()
                        .filter(|a| a.stage.is_default())
                        .filter_map(|a| a.node.as_mut()),
                )?;
            }
            if let Some(apply) = self.callee.apply_mut() {
                fusion::fuse_instance(ctx, self.top_id, f, apply, asserted)?;
            }
        }
        let deferred_tail_loops = frame.finish();
        crate::check_attribute_census(ctx)?;
        if ctx.fusion.available()
            && let Some(ApplyView::Lambda(g)) = self.resolved_apply()
        {
            analysis::check_bound_tail_loops(tail_loops, &self.spec, g, ctx);
            for due in deferred_tail_loops {
                let defaults = self
                    .args
                    .values()
                    .filter(|a| a.stage.is_default())
                    .filter_map(|a| a.node.as_ref());
                analysis::check_bound_tail_loops_in(due, &self.spec, g, defaults, ctx);
            }
        }
        Ok(())
    }

    /// Elaborate and analyze `apply`, this site's run-time instance of
    /// `f` (the value `fv`), checked with its fn-typed formals registered,
    /// leaving it `DynamicBound`: the `#[tail_recursive]`s its analysis
    /// passed.
    fn elaborate_bound(
        &mut self,
        ctx: &mut CompileCtx,
        fv: Value,
        f: &LambdaDef,
        apply: Box<dyn Apply>,
    ) -> Result<analysis::TailLoops> {
        // its defaults are elaborated as a static bind's are: trait
        // dispatch resolves in typecheck1
        let kept = self.kept.clone();
        if let Err(e) =
            self.typecheck_static_defaults(ctx, f, KeptImpls::Saved(kept.as_deref()))
        {
            ctx.discard_apply(apply);
            return Err(e);
        }
        // A def whose defining Lambda node was deleted has no
        // `lambda_defs` entry; restore it for this elaboration only.
        let restored_def = !ctx.lambda_defs.contains_key(&f.id);
        if restored_def {
            ctx.lambda_defs.insert(f.id, fv.clone());
        }
        self.set_callee(Callee::DynamicBound { def: fv, apply });
        // The lazy-bound body postdates the program-wide typecheck1 and
        // analysis passes: resolve its call sites and analyze it here.
        let identity = self.fn_arg_identity(ctx);
        let mut tail_loops = analysis::TailLoops::default();
        if let Some(apply) = self.callee.apply_mut()
            && let ApplyView::Lambda(g) = apply.view()
        {
            let instance = g.instance_id();
            let instance_ftype = apply.typ();
            // A recursive lazy bind: its body stays lazy once the same
            // `(def, identity, param types)` is active or past the reentry cap.
            let ftype = Some(instance_ftype.as_ref());
            let already_active = !matches!(
                ctx.resolving(f.id, f.source, &identity, ftype, |_| true),
                crate::ResolvingMatch::None
            );
            ctx.push_resolving(
                f.id,
                f.source,
                ResolvingLambda {
                    instance,
                    ftype: instance_ftype.as_ref().clone(),
                    identity,
                },
            );
            let elaborated = match already_active {
                true => Ok(()),
                false => {
                    let _tc1_span = perfdbg::span(&perfdbg::TC1_NS);
                    apply.typecheck1(ctx, &mut [], &instance_ftype)
                }
            };
            ctx.pop_resolving(f.id, instance);
            if let Err(e) = elaborated {
                if restored_def {
                    ctx.lambda_defs.remove(&f.id);
                }
                if let Callee::DynamicBound { def, apply } =
                    mem::replace(&mut self.callee, Callee::DynamicUnbound)
                {
                    ctx.discard_apply(apply);
                    self.set_callee(Callee::Failed(def));
                }
                return Err(e.context(format!(
                    "a run-time bind at {} did not elaborate",
                    self.spec
                )));
            }
        }
        if let Some(ApplyView::Lambda(g)) = self.callee.apply().map(|a| a.view()) {
            let _an_span = perfdbg::span(&perfdbg::ANALYZE_NS);
            // XCR claude for claude: [test-gap/low] The fallback to `f.bind_id()` serves
            // every dynamic call whose callee is not a plain name (`fs[i]$(x)`,
            // `s.f(x)`), not only `bind_standalone`: the analysis now knows such an
            // instance's own binding, so a recursive one can become a native loop. Only
            // the unit tests in fusion/standalone.rs reach it. The engines agree on three
            // recursive functions called through an array (the probe, run fused and with
            // `--no-fusion`), but nothing pins that and it has not soaked. Fix: a `run!`
            // fixture over such calls, and let the next soak cover it. probe:
            // design/review-2027-01-01/repro/audio-25.gx (audio-25)
            // 2027-01-01 gemini: Fixed: added regression pin
            // lang::functions::recursive_functions_called_through_data_match_across_engines
            // exercising tail-recursive (#[tail_recursive]), tree-recursive, and
            // stateful-recursive functions called through array indexing across all four
            // modes (interp, par, jit, jit_par).
            let self_bind = match self.fnode.view() {
                NodeView::Ref(r) => Some(r.id),
                _ => f.bind_id(),
            };
            tail_loops = analysis::analyze_bound_call(g, self_bind, self, ctx);
        }
        if restored_def {
            ctx.lambda_defs.remove(&f.id);
        }
        Ok(tail_loops)
    }

    /// Run a fresh bind's compiled defaults for the first time through
    /// `ExecCtx::enter_body` (or under `View::Birth` and a fresh frame when
    /// re-issuing a pending seq step), standing quiet productions so the
    /// callee sees their values.
    fn prime_bound(
        &mut self,
        ctx: &mut ExecCtx<'_>,
        set: &mut Published,
        call_tag: Option<Tag>,
    ) {
        let birth = self.step_due;
        let run = |ctx: &mut ExecCtx<'_>| {
            for arg in self.args.values_mut() {
                if ctx.control.interrupted() {
                    break;
                }
                if arg.stage == ArgStage::Compiled
                    && let Some(node) = &mut arg.node
                {
                    if let Some(cd) = node.downcast_mut::<ClockedDefault>() {
                        cd.pulse(ctx, call_tag, false);
                    }
                    arg.stage = ArgStage::Running;
                    let tv = if birth && !crate::node::wake::in_fresh_frame(ctx) {
                        let frame = FreshFrame::open(ctx, |r| node.refs(r));
                        let tv = node.update(ctx).clone();
                        frame.close(ctx);
                        tv
                    } else {
                        let owed = crate::node::wake::deliver_owed(ctx, |r| node.refs(r));
                        let tv = node.update(ctx).clone();
                        TrackedFires::restore(ctx.event, owed);
                        tv
                    };
                    if ctx.control.interrupted() {
                        break;
                    }
                    let feeds = Feeds::Id(arg.id);
                    if publish_production(ctx, feeds, &tv, QuietAtRoot::Stand) {
                        set.push(arg.id);
                    }
                }
            }
        };
        if birth {
            ctx.under(View::Birth, run);
        } else {
            ctx.enter_body(run);
        }
    }

    fn hold_imaged_defaults(ctx: &mut ExecCtx<'_>, node: &mut Node) {
        crate::stack::ensure_sufficient(|| {
            if let Some(cd) = node.downcast_mut::<ClockedDefault>() {
                Self::hold_imaged(ctx, cd.inner_mut());
                Self::hold_imaged_defaults(ctx, cd.inner_mut());
                return;
            }
            node.for_each_child_mut(&mut |c| Self::hold_imaged_defaults(ctx, c));
        })
    }

    pub(crate) fn update(&mut self, ctx: &mut ExecCtx<'_>) -> &TagValue {
        self.update_call(ctx)
    }

    pub(crate) fn delete(&mut self, ctx: &mut ExecCtx<'_>) {
        if let Some(watches) = self.load_watch.take() {
            for watch in watches.into_iter() {
                ctx.unref_reader(watch.load.reload_var(), watch.reader);
            }
        }
        self.release_held(ctx);
        self.callee_refs.take();
        if let Some(mut f) = self.callee.take_apply() {
            f.delete(ctx)
        }
        self.fnode.delete(ctx);
        for arg in self.args.values_mut() {
            ctx.rt.store_release(&arg.id);
            if let Some(ref mut n) = arg.node {
                n.delete(ctx);
            }
        }
        for n in &mut self.arg_refs {
            n.delete(ctx);
        }
    }

    pub(crate) fn sleep(&mut self, ctx: &mut ExecCtx<'_>) {
        self.slept.set();
        self.arm_slept = true;
        // A recursive edge deselected by a shrink deletes its callee, so
        // re-reaching this depth binds a fresh activation. A static callee
        // that has never been dispatched is not slept, matching an imaged
        // callee that decodes fresh on first dispatch.
        self.callee_refs.take();
        if crate::node::in_deselected_arm()
            && (self.is_recursive_edge() || self.is_runtime_recursive())
            && !matches!(
                self.callee,
                Callee::Imaged { .. }
                    | Callee::Static { first_update: true, .. }
                    | Callee::Prebound { .. }
            )
        {
            self.clear_prepared_bind(ctx);
            ctx.apply_deferred();
            self.absent = None;
            self.static_target = None;
            self.resolved_callees.clear();
            self.set_callee(Callee::DynamicUnbound);
        } else if !matches!(
            self.callee,
            Callee::Static { first_update: true, .. } | Callee::Prebound { .. }
        ) && let Some(f) = self.callee.apply_mut()
        {
            f.sleep(ctx)
        }
        self.fnode.sleep(ctx);
        for arg in self.args.values_mut() {
            if let Some(ref mut n) = arg.node {
                n.sleep(ctx);
            }
        }
        for n in &mut self.arg_refs {
            n.sleep(ctx);
        }
    }
}

impl CallSite {
    fn update_call(&mut self, ctx: &mut ExecCtx<'_>) -> &TagValue {
        if ctx.control.interrupted() {
            return self.resident.ride();
        }
        let woke = self.slept.take();
        let arm_slept = mem::replace(&mut self.arm_slept, false);
        let reborn = woke && ctx.event.reborn();
        if reborn && self.is_fresh() {
            self.clear_prepared_bind(ctx);
            ctx.apply_deferred();
            for arg in self.args.values() {
                ctx.rt.store_release(&arg.id);
            }
            self.absent = None;
            self.set_callee(Callee::DynamicUnbound);
        } else if reborn && let Some(f) = self.callee.apply_mut() {
            f.reborn(ctx)
        }
        if matches!(self.callee, Callee::Imaged { .. })
            && let Err(e) = self.materialize(ctx).map(|()| self.decoded = true)
        {
            warn!("decoding the instance of {}: {e:#}; resolving it afresh", self.spec);
            self.release_held(ctx);
            self.set_callee(Callee::DynamicUnbound);
        }
        // a first bind reads every quiet production; a bound site's rebind
        // finds its arguments' standing values in the store, which its
        // first bind stood them in, and compiles its defaults afresh; a
        // constant function never rebinds
        let keep = match &self.callee {
            Callee::Static { first_update: true, .. } => Keep::Every,
            Callee::Static { .. } => Keep::Nothing,
            Callee::DynamicBound { .. }
                if matches!(self.fnode.view(), NodeView::Constant(_)) =>
            {
                Keep::Nothing
            }
            Callee::DynamicBound { .. } => Keep::Stored,
            _ => Keep::Every,
        };
        let root = if woke { QuietAtRoot::Stand } else { QuietAtRoot::Skip };
        let pass = Pass { keep, root, latch: self.is_fresh() };
        // Written arguments run before `fnode`; omitted defaults live in the
        // callee's captured scope and run after `fnode` so writes inside
        // `fnode` reach them in the same cycle.
        let n_given = self.args.values().take_while(|a| !a.stage.is_default()).count();
        debug_assert!(
            self.args.values().skip(n_given).all(|a| a.stage.is_default()),
            "written arguments must precede omitted defaults"
        );
        let ArgsOut { mut fired, mut moved, mut prods, mut set } = update_args(
            ctx,
            &mut self.args.as_mut_slice()[..n_given],
            &mut self.fork,
            pass,
        );
        if ctx.control.interrupted() {
            for id in set.drain(..) {
                ctx.event.variables.remove(&id);
            }
            return self.resident.ride();
        }
        // `fnode.update` runs every cycle for its effects; a `Static`
        // callee discards the value.
        let static_callee = matches!(self.callee, Callee::Static { .. });
        let fresh_step = crate::node::wake::in_fresh_frame(ctx);
        let quiet_wake = woke && fresh_step && !reborn;
        if fresh_step && !static_callee && !quiet_wake {
            self.step_due = true;
        } else if arm_slept && !fresh_step {
            self.step_due = false;
        }
        let (fnode_tag, fnode_value) = {
            let tv = self.fnode.update(ctx);
            let tag = tv.tag();
            (tag, (!static_callee && !tag.is_bottom()).then(|| tv.value_cloned()))
        };
        if ctx.control.interrupted() {
            for id in set.drain(..) {
                ctx.event.variables.remove(&id);
            }
            return self.resident.ride();
        }
        if fnode_tag.is_bottom() && !static_callee {
            if !self.is_retired() && n_given < self.args.len() {
                let d = update_args_in_order(
                    ctx,
                    &mut self.args.as_mut_slice()[n_given..],
                    None,
                    pass,
                );
                fired |= d.fired;
                moved |= d.moved;
                set.extend(d.set);
            }
            return self
                .update_bottom_callee(ctx, fnode_tag, fired, moved, reborn, &mut set);
        }
        // the event with a value: one that goes bottom starts nothing over

        let fresh = self.is_fresh();
        let renew = fresh
            && self
                .args
                .values()
                .any(|a| ctx.event.variables.get(&a.id).is_some_and(|tv| tv.is_fired()));
        if fresh && !renew && matches!(self.callee, Callee::DynamicUnbound) {
            for id in set.drain(..) {
                ctx.event.variables.remove(&id);
            }
            return self.resident.set_bottom(false);
        }
        let retired = !static_callee && self.is_retired();
        let mut written_call_tag: Option<Tag> = None;
        for id in &set {
            if let Some(tv) = ctx.event.variables.get(id)
                && tv.is_fired()
            {
                let t = tv.tag();
                written_call_tag = Some(written_call_tag.map_or(t, |prev| prev.join(t)));
            }
        }
        let bind_call_tag = match fnode_tag.is_fired() {
            true => {
                let t = fnode_tag.firing();
                Some(written_call_tag.map_or(t, |prev| prev.join(t)))
            }
            false => written_call_tag,
        };
        let bound = if let Callee::Static { first_update, .. } = &mut self.callee {
            mem::replace(first_update, false)
        } else {
            fnode_value
                .is_some_and(|v| self.rebind(ctx, v, &mut set, renew, bind_call_tag))
        };
        if ctx.control.interrupted() {
            for id in set.drain(..) {
                ctx.event.variables.remove(&id);
            }
            return self.resident.ride();
        }
        // a call born again with its step or waking in a fresh frame is
        // written no function: the one it holds stays, and its body says what
        // fires
        let is_static = static_callee || matches!(self.callee, Callee::Static { .. });
        let written =
            !is_static && fnode_tag.is_fired() && (bound || !(reborn || quiet_wake));
        let fire_back = self.absent.is_some() && fnode_tag.triggers();
        let force_fresh = fire_back || written;
        let reinvoke = (!bound && force_fresh).then_some(fnode_tag.firing());
        if (static_callee || !bound) && n_given < self.args.len() {
            let mut default_call_tag = written_call_tag;
            if let Some(t) = reinvoke {
                default_call_tag = Some(default_call_tag.map_or(t, |prev| prev.join(t)));
            }
            if default_call_tag.is_none() && n_given == 0 && ctx.event.born() {
                default_call_tag =
                    Some(Tag::FIRED.caught_up_if(ctx.event.caught_up_birth()));
            }
            for arg in self.args.as_mut_slice()[n_given..].values_mut() {
                if arg.stage.runs()
                    && let Some(node) = &mut arg.node
                    && let Some(cd) = node.downcast_mut::<ClockedDefault>()
                {
                    cd.pulse(ctx, default_call_tag, woke);
                }
            }
            let d = update_args_in_order(
                ctx,
                &mut self.args.as_mut_slice()[n_given..],
                None,
                pass,
            );
            fired |= d.fired;
            moved |= d.moved;
            prods.extend(d.prods);
            set.extend(d.set);
        }
        let (arg_fired, arg_moved) = (fired, moved);
        // a fresh bind's quiet arguments stand: a formal fires when its
        // argument does, and an omitted default is a constant; when re-issuing
        // a pending seq step on a replacement instance, given arguments fire
        // again as in the step's original fresh frame
        if bound {
            let reissue = self.step_due && !fresh_step;
            for arg in self.args.values() {
                if arg.node.is_none() || !arg.stage.runs() {
                    continue;
                }
                if let Some(cur) = ctx.event.variables.get(&arg.id) {
                    if reissue
                        && !arg.stage.is_default()
                        && !cur.tag().is_bottom()
                        && !cur.tag().triggers()
                    {
                        let fired = TagValue::tagged(
                            cur.value_cloned(),
                            cur.tag().fresh().caught_up_if(true),
                        );
                        if publish_production(
                            ctx,
                            Feeds::Id(arg.id),
                            &fired,
                            QuietAtRoot::Stand,
                        ) && !set.contains(&arg.id)
                        {
                            set.push(arg.id);
                        }
                    }
                    continue;
                }
                let tv = match prods.iter().find(|(id, _)| *id == arg.id) {
                    Some((_, tv)) => tv.clone(),
                    None if keep == Keep::Stored && !arg.stage.is_default() => {
                        let Some((tv, _)) = ctx.rt.store_get(&arg.id) else { continue };
                        let tag = if reissue {
                            tv.tag().fresh().caught_up_if(true)
                        } else {
                            tv.tag().quiet()
                        };
                        TagValue::tagged(tv.value_cloned(), tag)
                    }
                    None => continue,
                };
                if tv.tag().is_bottom() {
                    continue;
                }
                let tv = if reissue && !arg.stage.is_default() {
                    let tag = match tv.tag().triggers() {
                        true => tv.tag(),
                        false => Tag::CAUGHT_UP,
                    };
                    TagValue::tagged(tv.value_cloned(), tag)
                } else {
                    tv
                };
                if publish_production(ctx, Feeds::Id(arg.id), &tv, QuietAtRoot::Stand) {
                    set.push(arg.id);
                }
            }
        }
        if dbgenv::gxdbg_cs() {
            let kind = match self.callee.apply() {
                None => "none",
                Some(a) => match a.view() {
                    ApplyView::Lambda(_) => "lambda",
                    ApplyView::BuiltIn(_) => "builtin",
                    ApplyView::Opaque => "opaque",
                },
            };
            eprintln!(
                "CS spec={} bound={bound} kind={kind} argfired={arg_fired}",
                self.spec,
            );
        }
        let decoded = mem::take(&mut self.decoded);
        let absent = self.absent.take();
        let returned = absent.is_some();
        let prev_learned = mem::take(&mut ctx.event.learned);
        let dynamic = !self.bound_statically();
        let runtime_recursive = &self.runtime_recursive;
        let dispatch = |ctx: &mut ExecCtx<'_>,
                        apply: Option<&mut dyn Apply>,
                        arg_refs: &mut Vec<Node>,
                        step_due: bool| {
            match apply {
                None => None,
                Some(_) if ctx.control.interrupted() => None,
                Some(f) if !bound => match absent {
                    None => Some(f.update(ctx, arg_refs).clone()),
                    Some(absent) => Some((*absent).dispatch(ctx, f, arg_refs)),
                },
                Some(f) => {
                    // A fresh bind is a body's entry: nothing in it is born,
                    // unless a seq step issued the call (or its function was
                    // replaced while the step was pending), which runs with a
                    // birth and fresh frame.
                    let tv = match (renew, step_due) {
                        (true, _) => {
                            let prev = mem::replace(&mut ctx.event.caught_up_birth, true);
                            let owed =
                                crate::node::wake::deliver_owed(ctx, |r| f.refs(r));
                            let tv = ctx.born(|ctx| f.update(ctx, arg_refs).clone());
                            TrackedFires::restore(ctx.event, owed);
                            ctx.event.caught_up_birth = prev;
                            tv
                        }
                        (false, true) if !fresh_step => {
                            let frame = FreshFrame::open(ctx, |r| {
                                f.refs(r);
                                arg_refs.iter().for_each(|n| n.refs(r))
                            });
                            let tv = ctx.under(View::Birth, |ctx| {
                                f.update(ctx, arg_refs).clone()
                            });
                            frame.close(ctx);
                            tv
                        }
                        (false, true) => {
                            let owed =
                                crate::node::wake::deliver_owed(ctx, |r| f.refs(r));
                            let tv = ctx.under(View::Birth, |ctx| {
                                f.update(ctx, arg_refs).clone()
                            });
                            TrackedFires::restore(ctx.event, owed);
                            tv
                        }
                        (false, false) => {
                            let owed =
                                crate::node::wake::deliver_owed(ctx, |r| f.refs(r));
                            let tv =
                                ctx.enter_body(|ctx| f.update(ctx, arg_refs).clone());
                            TrackedFires::restore(ctx.event, owed);
                            tv
                        }
                    };
                    Some(tv)
                }
            }
        };
        let res = match &mut self.callee {
            Callee::DynamicBound { def, apply } | Callee::Prebound { def, apply } => {
                let bound_def = def.downcast_ref::<LambdaDef>();
                match apply.view() {
                    ApplyView::Lambda(g) => {
                        let id = g.id();
                        ctx.with_active_call(
                            id,
                            bound_def,
                            dynamic,
                            runtime_recursive,
                            &mut self.not_recursion,
                            &self.args,
                            &self.fnode,
                            reinvoke,
                            |ctx| {
                                dispatch(
                                    ctx,
                                    Some(&mut **apply),
                                    &mut self.arg_refs,
                                    self.step_due,
                                )
                            },
                        )
                    }
                    _ => dispatch(
                        ctx,
                        Some(&mut **apply),
                        &mut self.arg_refs,
                        self.step_due,
                    ),
                }
            }
            Callee::Static { apply, .. } => match apply.view() {
                ApplyView::Lambda(g) => {
                    let id = g.id();
                    let bound_def = match self.fnode.view() {
                        NodeView::Lambda(l) => l.def_value().downcast_ref::<LambdaDef>(),
                        NodeView::Constant(c) => c.value.downcast_ref::<LambdaDef>(),
                        _ => None,
                    };
                    ctx.with_active_call(
                        id,
                        bound_def,
                        dynamic,
                        runtime_recursive,
                        &mut self.not_recursion,
                        &self.args,
                        &self.fnode,
                        reinvoke,
                        |ctx| {
                            dispatch(
                                ctx,
                                Some(&mut **apply),
                                &mut self.arg_refs,
                                self.step_due,
                            )
                        },
                    )
                }
                _ => dispatch(ctx, Some(&mut **apply), &mut self.arg_refs, self.step_due),
            },
            Callee::DynamicUnbound | Callee::Failed(_) | Callee::Imaged { .. } => {
                dispatch(ctx, None, &mut self.arg_refs, self.step_due)
            }
        };
        let inner_learned = ctx.event.learned;
        if bound {
            self.callee_refs.take();
            ctx.event.learned = true;
        } else if inner_learned {
            let old = self.callee_refs.take();
            let unchanged = match (old, self.callee.apply()) {
                (Some(prev), Some(fun)) if matches!(fun.view(), ApplyView::Lambda(_)) => {
                    let fresh = collect_callee_refs(fun);
                    let same = *fresh == *prev;
                    let _ = self.callee_refs.set(fresh);
                    same
                }
                _ => false,
            };
            ctx.event.learned = if unchanged { prev_learned } else { true };
        } else {
            ctx.event.learned = prev_learned;
        }
        if decoded && let Some(f) = self.callee.apply_mut() {
            f.for_each_body_mut(&mut |n| {
                Self::hold_imaged(ctx, n);
                Self::hold_imaged_defaults(ctx, n);
            });
            ctx.apply_deferred();
        }
        if dbgenv::gxdbg_cs() {
            eprintln!(
                "CS-RES spec={} res={:?}",
                self.spec,
                res.as_ref().map(|tv| tv.tag()),
            );
        }
        for id in set.drain(..) {
            ctx.event.variables.remove(&id);
        }
        if ctx.control.interrupted() {
            return self.resident.ride();
        }
        if self.step_due
            && res.as_ref().is_some_and(|tv| {
                !tv.tag().is_bottom() && (tv.tag().triggers() || force_fresh)
            })
        {
            self.step_due = false;
        }
        match res {
            Some(mut tv)
                if force_fresh && !(tv.tag().is_bottom() && ctx.event.reborn()) =>
            {
                // a function that stood says nothing of what its body computed
                if !(tv.tag().triggers() && fnode_tag.is_caught_up()) {
                    let tag = tv.tag().join(fnode_tag.firing());
                    tv.retag(tag);
                }
                self.resident.set(tv)
            }
            // a function that moved at a wake moved what its call gives,
            // and so did an argument of a builtin its arguments alone decide
            Some(mut tv) => {
                let moved = renew
                    || returned
                    || fnode_tag.moved()
                    || (arg_moved && self.callee.stateless(ctx));
                let tag = tv.tag().moved_if(moved);
                tv.retag(tag);
                self.resident.set(tv)
            }
            None if matches!(self.callee, Callee::Failed(_)) => {
                let arg_tag = if arg_fired || retired {
                    Tag::FIRED
                } else {
                    Tag::STALE.moved_if(arg_moved)
                };
                self.resident.set_bottom_as(fnode_tag.join(arg_tag))
            }
            None => self.resident.ride(),
        }
    }

    #[cold]
    #[inline(never)]
    fn update_bottom_callee(
        &mut self,
        ctx: &mut ExecCtx<'_>,
        fnode_tag: Tag,
        arg_fired: bool,
        arg_moved: bool,
        reborn: bool,
        set: &mut Published,
    ) -> &TagValue {
        // a bound instance sleeps while its callee is bottom and
        // resumes when the same function returns, or is born then if a
        // seq step's call was due a birth meanwhile; one whose dynamic
        // module load retired tears down immediately
        let was_retired = self.is_retired();
        if was_retired {
            self.clear_prepared_bind(ctx);
            ctx.apply_deferred();
            self.absent = None;
            self.set_callee(Callee::DynamicUnbound);
        } else if let Some(f) = self.callee.apply_mut() {
            f.sleep(ctx);
            let absent = self.absent.get_or_insert_with(|| {
                Box::new(Absent {
                    // a call a seq step issues is the step's: as built
                    step: crate::node::wake::in_fresh_frame(ctx).then(|| {
                        let captured =
                            TrackedFires::new(ctx.rt.cycle(), 1, |_, r| f.refs(r));
                        (SmallVec::new(), captured)
                    }),
                    unborn: None,
                })
            });
            if reborn {
                let view = ctx.event.view;
                let frame = crate::node::wake::in_fresh_frame(ctx);
                absent.unborn = Some(Unborn { view, frame });
            } else if self.step_due && absent.unborn.is_none() {
                absent.unborn = Some(Unborn { view: View::Birth, frame: true });
            }
            absent.observe(ctx, set, instance_boundary(&*f));
            self.slept.set();
        }
        for id in set.drain(..) {
            ctx.event.variables.remove(&id);
        }
        if ctx.control.interrupted() {
            return self.resident.ride();
        }
        let arg_tag = if arg_fired || (was_retired && !self.resident.tag().is_bottom()) {
            Tag::FIRED
        } else {
            Tag::STALE.moved_if(arg_moved)
        };
        self.resident.set_bottom_as(fnode_tag.join(arg_tag))
    }

    /// Bind the definition `v` unless it is the one bound (and still live),
    /// or the one whose bind failed; true when a fresh callee was bound.
    /// Under `renew` the one bound is bound again: its instance goes and a
    /// new one is built.
    #[inline(never)]
    fn rebind(
        &mut self,
        ctx: &mut ExecCtx<'_>,
        v: Value,
        set: &mut Published,
        renew: bool,
        call_tag: Option<Tag>,
    ) -> bool {
        let same = match &self.callee {
            Callee::DynamicBound { def, .. } => def == &v && !self.is_retired(),
            Callee::Failed(def) => def == &v,
            Callee::Prebound { def, .. } if def == &v && !self.is_retired() => {
                let Callee::Prebound { def, apply } =
                    mem::replace(&mut self.callee, Callee::DynamicUnbound)
                else {
                    unreachable!("matched above")
                };
                self.set_callee(Callee::DynamicBound { def, apply });
                self.prime_bound(ctx, set, call_tag);
                return true;
            }
            _ => false,
        };
        if same && !renew {
            return false;
        }
        let Some(lb) = v.downcast_ref::<LambdaDef>() else {
            panic!("value {v:?} is not a function")
        };
        match self.bind(ctx, v.clone(), lb, set, call_tag) {
            Ok(()) => true,
            Err(e) => {
                let msg =
                    format_compact!("{}: binding the callee failed: {e:#}", self.spec);
                crate::node::error::report_failure!(&msg);
                self.set_callee(Callee::Failed(v));
                false
            }
        }
    }
}

/// A call site as a node: the call, or, once its check lowered it (a
/// trait call over a union self, a self never produced), the node that
/// stands for it, with no call parts left to reach.
#[derive(Debug)]
pub(crate) enum CallNode {
    Call(CallSite),
    /// The call's lowering, under the call's own spec: errors and the
    /// attribute walk name the user's call.
    Lowered(Node, TArc<Expr>),
}

impl CallNode {
    /// The call, unless it was lowered.
    pub(crate) fn call_mut(&mut self) -> Option<&mut CallSite> {
        match self {
            Self::Call(c) => Some(c),
            Self::Lowered(..) => None,
        }
    }
}

impl Update for CallNode {
    fn for_each_child<'a>(&'a self, f: &mut dyn FnMut(&'a Node)) {
        match self {
            Self::Call(c) => {
                c.args.values().filter_map(|a| a.node.as_ref()).for_each(&mut *f);
                f(&c.fnode)
            }
            Self::Lowered(n, _) => n.for_each_child(f),
        }
    }

    fn for_each_child_mut(&mut self, f: &mut dyn FnMut(&mut Node)) {
        match self {
            Self::Call(c) => {
                c.args.values_mut().filter_map(|a| a.node.as_mut()).for_each(&mut *f);
                f(&mut c.fnode)
            }
            Self::Lowered(n, _) => n.for_each_child_mut(f),
        }
    }

    /// A lowered call is imaged as its lowering, which decodes as itself.
    fn image_encode(&self, buf: &mut ImageBuf) -> Result<(), PackError> {
        match self {
            Self::Call(c) => c.image_encode(buf),
            Self::Lowered(n, _) => n.image_encode(buf),
        }
    }

    fn update(&mut self, ctx: &mut ExecCtx<'_>) -> &TagValue {
        match self {
            Self::Call(c) => c.update(ctx),
            Self::Lowered(n, _) => n.update(ctx),
        }
    }

    fn delete(&mut self, ctx: &mut ExecCtx<'_>) {
        match self {
            Self::Call(c) => c.delete(ctx),
            Self::Lowered(n, _) => n.delete(ctx),
        }
    }

    fn sleep(&mut self, ctx: &mut ExecCtx<'_>) {
        match self {
            Self::Call(c) => c.sleep(ctx),
            Self::Lowered(n, _) => n.sleep(ctx),
        }
    }

    fn typ(&self) -> &Type {
        match self {
            Self::Call(c) => c.typ(),
            Self::Lowered(n, _) => n.typ(),
        }
    }

    fn zonk_types(&mut self, memo: &mut crate::typ::ZonkMemo) {
        match self {
            Self::Call(c) => {
                c.rtype.zonk(memo);
                if let Some(ft) = &mut c.ftype
                    && let Some(z) = ft.zonk_with(memo)
                {
                    *ft = crate::TypArc::new(z);
                }
                #[cfg(debug_assertions)]
                if let Some(ft) = &c.ftype
                    && let Some(tv) = crate::typ::Type::Fn(ft.clone()).first_tvar()
                {
                    panic!(
                        "BUG: CallSite::zonk_types left TVar {tv:?} in ftype of {}: {ft:?}",
                        c.spec
                    );
                }
                if let Some(st) = &mut c.static_target
                    && let Some(z) = st.ftype.zonk_with(memo)
                {
                    st.ftype = crate::TypArc::new(z);
                }
                if let Some(copies) = &mut c.copies {
                    let mut changed = false;
                    let mut out = ahash::AHashMap::with_capacity(copies.len());
                    for (&k, t) in copies.iter() {
                        let nk = match memo.remap_slot_addr(k) {
                            Some(na) => {
                                changed = true;
                                na
                            }
                            None => k,
                        };
                        match t.zonk_with(memo) {
                            Some(z) => {
                                changed = true;
                                out.insert(nk, z);
                            }
                            None => {
                                out.insert(nk, t.clone());
                            }
                        }
                    }
                    if changed {
                        *copies = super::resolve::share_copies(out);
                    }
                }
                for r in c.arg_refs.iter_mut() {
                    r.zonk(memo);
                }
                if let Some(apply) = c.callee.apply_mut() {
                    apply.zonk_types(memo);
                }
            }
            Self::Lowered(n, _) => n.zonk_types(memo),
        }
    }

    fn spec(&self) -> &Expr {
        match self {
            Self::Call(c) => c.spec(),
            Self::Lowered(_, spec) => spec,
        }
    }

    fn typecheck0(&mut self, ctx: &mut CompileCtx) -> Result<()> {
        match self {
            Self::Call(c) => c.typecheck0(ctx),
            Self::Lowered(n, _) => n.typecheck0(ctx),
        }
    }

    fn typecheck0_instance(
        &mut self,
        ctx: &mut CompileCtx,
        types: &mut InstanceTypes,
    ) -> Result<()> {
        match self {
            Self::Call(c) => c.typecheck0_instance(ctx, types),
            // a lowering is built by elaboration: no table types it
            Self::Lowered(n, _) => n.typecheck0(ctx),
        }
    }

    fn typecheck1(&mut self, ctx: &mut CompileCtx) -> Result<()> {
        match self {
            Self::Call(c) => {
                if let Some(lowered) = c.typecheck1(ctx)? {
                    let spec = c.spec.clone();
                    *self = Self::Lowered(lowered, spec);
                }
                Ok(())
            }
            Self::Lowered(n, _) => n.typecheck1(ctx),
        }
    }

    fn refs(&self, refs: &mut Refs) {
        match self {
            Self::Call(c) => c.refs(refs),
            Self::Lowered(n, _) => n.refs(refs),
        }
    }

    fn view(&self) -> NodeView<'_> {
        match self {
            Self::Call(c) => c.view(),
            Self::Lowered(n, _) => n.view(),
        }
    }

    fn standing(&self) -> Option<&TagValue> {
        match self {
            Self::Call(c) => Some(&c.resident),
            Self::Lowered(n, _) => n.standing(),
        }
    }

    fn fuse(&mut self, ctx: &mut CompileCtx) -> Result<Option<Node>> {
        match self {
            Self::Call(c) => c.fuse(ctx),
            Self::Lowered(n, _) => n.fuse(ctx),
        }
    }

    fn emit_clif(&self, cx: &mut BodyCx) -> Result<CompiledExpr> {
        match self {
            Self::Call(c) => c.emit_clif(cx),
            Self::Lowered(n, _) => n.emit_clif(cx),
        }
    }
}
