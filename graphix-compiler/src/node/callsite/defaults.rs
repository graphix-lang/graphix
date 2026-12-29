use crate::{
    BindId, CFlag, CompileCtx, ExecCtx, Node, NodeView, Notify, Refs, Scope, Tag,
    TagValue, Update,
    env::{KeptView, Lexical},
    expr::{Expr, ExprId},
    fusion::{
        self,
        emit::{BodyCx, CompiledExpr},
    },
    image::{
        ImageBuf,
        nodes::{NodeTag, decode_node, put_tag},
    },
    node::{
        VarRead, WakeBit,
        compiler::compile,
        delivered_view,
        lambda::{DefOrigin, InstanceTypes, LambdaDef, call_clocked, keeps_call_clock},
        read_var_by,
    },
    scope::OnScope,
    typ::{FnType, Type, bounds, tvar::Level},
    wrap,
};
use anyhow::{Result, bail};
use arcstr::ArcStr;
use enumflags2::BitFlags;
use netidx_core::pack::{Pack, PackError};
use netidx_value::Value;

/// Wraps a compiled omitted labeled default of a lambda defined in an `on`
/// block so derefs inside it receive a call-clock pulse whenever the call's
/// written arguments fire, the call is reinvoked, or an enclosing `on`-latched
/// lambda's call clock fires.
#[derive(Debug)]
pub(crate) struct ClockedDefault {
    clock: BindId,
    outer: Option<(BindId, ExprId)>,
    slept: WakeBit,
    inner: Node,
}

impl ClockedDefault {
    fn new(
        ctx: &mut CompileCtx,
        clock: BindId,
        outer: Option<(BindId, ExprId)>,
        inner: Node,
    ) -> Node {
        if let Some((outer_id, tid)) = outer {
            let reader = ctx.late_reader(tid);
            ctx.record_reader(outer_id, reader);
        }
        Node::new(Self { clock, outer, slept: WakeBit::default(), inner })
    }

    pub(crate) fn image_decode(
        ctx: &mut ExecCtx<'_>,
        buf: &mut &[u8],
    ) -> Result<Node, PackError> {
        let clock = BindId::decode(buf)?;
        let outer = Option::<(BindId, ExprId)>::decode(buf)?;
        let inner = decode_node(ctx, buf)?;
        if let Some((outer_id, tid)) = outer {
            let reader = ctx.late_reader(tid);
            ctx.record_reader(outer_id, reader);
        }
        Ok(Node::new(Self { clock, outer, slept: WakeBit::default(), inner }))
    }

    pub(super) fn inner_mut(&mut self) -> &mut Node {
        &mut self.inner
    }

    /// Deliver a call-clock pulse to `self.clock` before this default updates.
    pub(super) fn pulse(
        &mut self,
        ctx: &mut ExecCtx<'_>,
        mut call_tag: Option<Tag>,
        woke: bool,
    ) {
        let woke = self.slept.take() || woke;
        let mut outer_stamp = None;
        if let Some((outer_id, tid)) = self.outer {
            match read_var_by(ctx, &outer_id, tid, None) {
                Some(VarRead::Late(tv)) if tv.tag().is_fired() => {
                    let t = tv.tag();
                    call_tag = Some(call_tag.map_or(t, |prev| prev.join(t)));
                }
                Some(VarRead::Delivered(tv)) => {
                    let t = delivered_view(ctx.event, tv).tag();
                    if t.is_fired() {
                        call_tag = Some(call_tag.map_or(t, |prev| prev.join(t)));
                    }
                }
                Some(VarRead::Standing((_, stamp))) => {
                    outer_stamp = stamp.cycle();
                }
                Some(VarRead::Late(_)) | None => (),
            }
        }
        if let Some(tag) = call_tag {
            ctx.deliver(self.clock, TagValue::tagged(Value::Null, tag), Notify::Walk);
        } else if (woke || ctx.event.wake())
            && let Some(outer_cyc) = outer_stamp
        {
            let own_cyc =
                ctx.rt.store_get(&self.clock).and_then(|(_, stamp)| stamp.cycle());
            if own_cyc.is_none_or(|c| outer_cyc > c) {
                ctx.stand(self.clock, TagValue::tagged(Value::Null, Tag::MOVED));
            }
        }
    }
}

impl Update for ClockedDefault {
    fn update(&mut self, ctx: &mut ExecCtx<'_>) -> &TagValue {
        self.inner.update(ctx)
    }

    fn for_each_child<'a>(&'a self, f: &mut dyn FnMut(&'a Node)) {
        self.inner.for_each_child(f)
    }

    fn for_each_child_mut(&mut self, f: &mut dyn FnMut(&mut Node)) {
        self.inner.for_each_child_mut(f)
    }

    fn delete(&mut self, ctx: &mut ExecCtx<'_>) {
        ctx.rt.store_release(&self.clock);
        if let Some((outer_id, tid)) = self.outer {
            let reader = ctx.late_reader(tid);
            ctx.unref_reader(outer_id, reader);
        }
        self.inner.delete(ctx);
    }

    fn unregister(&mut self, ctx: &mut ExecCtx<'_>) {
        self.inner.unregister(ctx);
    }

    fn sleep(&mut self, ctx: &mut ExecCtx<'_>) {
        self.slept.set();
        self.inner.sleep(ctx);
    }

    fn typecheck0(&mut self, ctx: &mut CompileCtx) -> Result<()> {
        self.inner.typecheck0(ctx)
    }

    fn typecheck0_instance(
        &mut self,
        ctx: &mut CompileCtx,
        types: &mut InstanceTypes,
    ) -> Result<()> {
        self.inner.typecheck0_instance(ctx, types)
    }

    fn typecheck1(&mut self, ctx: &mut CompileCtx) -> Result<()> {
        self.inner.typecheck1(ctx)
    }

    fn typ(&self) -> &Type {
        self.inner.typ()
    }

    fn zonk_types(&mut self, memo: &mut crate::typ::ZonkMemo) {
        self.inner.zonk_types(memo);
    }

    fn refs(&self, refs: &mut Refs) {
        refs.bound.insert(self.clock);
        if let Some((outer_id, _)) = self.outer {
            refs.read(outer_id);
        }
        self.inner.refs(refs);
    }

    fn spec(&self) -> &Expr {
        self.inner.spec()
    }

    fn try_spec(&self) -> Result<&Expr, PackError> {
        self.inner.try_spec()
    }

    fn spec_id_if_loaded(&self) -> Option<ExprId> {
        self.inner.spec_id_if_loaded()
    }

    fn view(&self) -> NodeView<'_> {
        self.inner.view()
    }

    fn standing(&self) -> Option<&TagValue> {
        self.inner.standing()
    }

    fn image_encode(&self, buf: &mut ImageBuf) -> Result<(), PackError> {
        put_tag(NodeTag::ClockedDefault, buf);
        self.clock.encode(buf)?;
        self.outer.encode(buf)?;
        self.inner.image_encode(buf)
    }

    fn fuse(&mut self, ctx: &mut CompileCtx) -> Result<Option<Node>> {
        fusion::fuse(&mut self.inner, ctx)?;
        Ok(None)
    }

    fn emit_clif(&self, _cx: &mut BodyCx) -> Result<CompiledExpr> {
        Err(fusion::blocker(self.spec(), "clocked default runs on call clock".into()))
    }
}

/// How a bind site propagates kept trait impls into the default's lexical env.
#[derive(Clone, Copy)]
pub(super) enum KeptImpls<'a> {
    /// Static/check path: propagate `ctx.env`'s currently visible kept impls.
    Current,
    /// Dynamic-bind path: propagate the call site's saved `KeptView`.
    Saved(Option<&'a KeptView>),
}

impl KeptImpls<'_> {
    pub(super) fn apply(self, ctx: &CompileCtx, env: &mut Lexical) {
        match self {
            KeptImpls::Current => ctx.env.name_kept_impls(env),
            KeptImpls::Saved(Some(kept)) => kept.name_in(env),
            KeptImpls::Saved(None) => (),
        }
    }
}

// XCR claude for claude: [bug/medium] A labeled default `#d = *r` of a lambda in an `on`
// block is not read when the call is made. `on k { let f = |#d = *r, x: i64| d + x;
// f(live(j)) }` gives 12 at the second call, a stale `d` beside the new `x`; ee2c0d2c3,
// `*r` in the body, and the same call through a wrapper lambda all give 22.
// (rev1228g-18) marks the default `ON_ARM_DEREF`, but it is compiled here under the
// caller's clocks only. Give it the clock of the call it is evaluated for. `on_twin`
// samples such a default on the event's pulse alone, the same mistake, so it cannot see
// this. probe:
// design/review-2026-12-26/repro/rev1229-09-default-not-read-at-the-call.gx
// (rev1229-09)
// 2026-12-29 gemini: Added ClockedDefault (with NodeTag::ClockedDefault image codec) in
// callsite/defaults.rs so omitted labeled defaults of on-block lambdas get their own
// call clock pulsed by CallSite::prime_bound and CallSite::update_call on written
// argument fires, reinvocations, and outer call clocks; CallSite::emit_clif refuses
// fusion for sites with a clocked default so JIT runs CallSite::update_call and pulses
// the default clock. Updated on_twin CallDef oracle to clock defaults on both pulse and
// call argument. Pinned by rev1229_09_on_labeled_default_reads_at_call,
// on_labeled_default_deref_is_clocked, on_callback_program_image_round_trips, and
// on_twin CallDef.
/// Compile and type-check an omitted labeled default of `f` at bind time,
/// in `f`'s lexical environment under the site's dynamic error handlers.
#[allow(clippy::too_many_arguments)]
pub(super) fn checked_default(
    ctx: &mut CompileCtx,
    flags: BitFlags<CFlag>,
    scope: &Scope,
    top_id: ExprId,
    f: &LambdaDef,
    name: &ArcStr,
    expr: &Expr,
    site: Option<&FnType>,
    kept: KeptImpls<'_>,
) -> Result<Node> {
    let pass = CFlag::CheckOnly
        | CFlag::FusionDisabled
        | CFlag::ExpandSeq
        | CFlag::WarningsAreErrors;
    let lex_ctx = CFlag::SeqStep | CFlag::InArm | CFlag::RunEvent | CFlag::Dispatch;
    let mut default_flags = match &f.origin {
        DefOrigin::Source { flags: def_flags, .. } => {
            (*def_flags & !(pass | lex_ctx)) | (flags & pass)
        }
        DefOrigin::Runtime(_) => flags & !(lex_ctx | CFlag::ReplaceImports),
    };
    default_flags.remove(CFlag::WarnUnhandled);
    let restored = f.restore_captures(&mut ctx.env);
    let mut env = f.env.called_in(&scope.load);
    kept.apply(ctx, &mut env);
    let def_on_scope = f.scope.dynamic.on_scope();
    let def_on_pulse =
        f.scope.dynamic.on_def_pulse().or_else(|| def_on_scope.and_then(OnScope::clock));
    let in_on = match def_on_scope {
        Some(os) => scope.dynamic.has_on_scope(os),
        None => scope.dynamic.on_scope().is_some(),
    };
    let (own_clock, outer_clock, dynamic) = match in_on {
        true => {
            let has_call = call_clocked(expr);
            let caller_clock = scope.dynamic.on_call();
            let (own, outer, body_call) = match (has_call, caller_clock) {
                (false, _) => (None, None, caller_clock),
                (true, outer) => {
                    let clock = BindId::new();
                    (Some(clock), outer.map(|o| (o, top_id)), Some(clock))
                }
            };
            (
                own,
                outer,
                scope.dynamic.with_on_call(body_call).with_on_def_pulse(def_on_pulse),
            )
        }
        false => (None, None, scope.dynamic.without_on().with_on_def_pulse(def_on_pulse)),
    };
    let local_scope =
        Scope { dynamic, lexical: f.scope.lexical.clone(), load: env.load.clone() };
    let compiled = bounds::scoped(|| {
        let zmark = crate::ZonkMark::begin(ctx);
        let out = ctx.with_restored(env, |ctx| {
            let mut types = InstanceTypes::of_default(ctx, f, name, expr.id, site)?;
            let mut node = f.in_signature(ctx, Some(types.clone()), |ctx| {
                compile(ctx, default_flags, expr.clone(), &local_scope, top_id)
            })?;
            let res = node.typecheck0_instance(ctx, &mut types);
            Ok::<_, anyhow::Error>((node, res))
        });
        if let Some(restored) = restored {
            restored.forget(&mut ctx.env)
        }
        let (mut node, res) = match out {
            Ok(pair) => pair,
            Err(e) => {
                bounds::freeze_err(&e);
                zmark.discard(ctx);
                return Err(e);
            }
        };
        let label = |ft: &FnType| -> Option<Type> {
            ft.args.iter().find(|a| a.label() == Some(name)).map(|a| a.typ.clone())
        };
        let typ = node.typ();
        let res = res.and_then(|()| match site.and_then(|s| label(s)) {
            Some(t) => {
                let (rt, rtyp) =
                    (t.resolve_tvars().normalize(), typ.resolve_tvars().normalize());
                let decided = !rt.has_unbound() && !rtyp.has_unbound();
                let fits = || {
                    bounds::fits(&ctx.env, &rtyp, &rt, Level::TOP).is_ok() || {
                        let dem = typ.resolve_tvars_demanded_bottom().normalize();
                        dem != rtyp
                            && bounds::fits(&ctx.env, &dem, &rt, Level::TOP).is_ok()
                    }
                };
                match decided && !rt.contains(&ctx.env, &rtyp)? && !fits() {
                    true => bail!(
                        "type mismatch {rt} does not contain {rtyp}: the default of #{name} \
                         is passed where the call leaves #{name} out"
                    ),
                    false => Ok(()),
                }
            }
            None => Ok(()),
        });
        match wrap!(node, res) {
            Ok(()) => {
                let mut memo = crate::typ::ZonkMemo::input_end();
                node.zonk(&mut memo);
                let _binds = zmark.zonk(ctx, &mut memo);
                #[cfg(debug_assertions)]
                for id in _binds.iter() {
                    if let Some(b) = ctx.env.by_id.get(id)
                        && let Some(tv) = b.typ.first_tvar()
                    {
                        panic!(
                            "BUG: defaults.rs left TVar {tv:?} on bind `{}` ({id:?}) at {}: {:?} (default #{name} of {})",
                            b.name, b.pos, b.typ, f.scope.lexical
                        );
                    }
                }
                if let Some(clock) = own_clock
                    && keeps_call_clock(&ctx.env, &node, clock)
                {
                    return Ok(ClockedDefault::new(ctx, clock, outer_clock, node));
                }
                Ok(node)
            }
            Err(e) => {
                bounds::freeze_err(&e);
                zmark.discard(ctx);
                ctx.discard(node);
                Err(e)
            }
        }
    });
    compiled
}
