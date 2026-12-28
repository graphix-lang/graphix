use super::{
    ArgIds, ArgTypes, CallKind, Callback, CollectionIntrinsic, Flavor, MapCollection,
    SlotCharge, SlotKind, SlotState, SourceSeen, bound_params, callback, decode_elements,
    each, element_args, encode_elements, fit_slots, fuse_callback, merge_tag,
    pure::{
        CallbackState, FoldSlots, PureFold, PureRunner, callback_state,
        callback_state_of, callback_value, external_activity, normalize_pure_tag,
        prebind_slot,
    },
    read_source, woken_slots,
};
use crate::{
    BindId, CompileCtx, ExecCtx, Node, NodeView, Notify, Refs, Scope, Tag, TagValue,
    TypArc, Update, View,
    cost::ProbeSite,
    expr::{Expr, ExprId},
    fusion::emit::{
        self, BodyCx, CompiledExpr,
        loops::{
            CallbackParam, Elements, FoldParts, callback_param, callback_params,
            emit_fold_kind,
        },
    },
    image::{
        self, ImageBuf,
        nodes::{NodeTag, decode_node, put_tag},
    },
    node::{
        WakeBit,
        callsite::{CallNode, CallSite},
        coretraits::with_value_hooks,
        genn,
        lambda::GXLambda,
        pattern::StructPatternNode,
    },
    typ::{FnType, Type},
};
use anyhow::{Result, anyhow, bail};
use arcstr::literal;
use netidx_core::pack::{Pack, PackError};
use netidx_value::Value;
use poolshark::local::LPooled;
use smallvec::{SmallVec, smallvec};
use triomphe::Arc;

#[derive(Debug)]
pub(super) struct FoldSlot {
    pub(super) acc_id: BindId,
    pub(super) element_ids: ArgIds,
    pub(super) call: Node,
    state: SlotState,
    pub(super) charge: SlotCharge,
}

impl FoldSlot {
    fn new(
        ctx: &mut CompileCtx,
        callback: &Callback,
        acc_type: &Type,
        element_types: &[Type],
        kind: CallKind,
    ) -> Self {
        let charge = SlotCharge::for_kind(&kind);
        let (acc_id, acc) = callback.slot_arg(ctx, 0, "collection_acc", acc_type);
        let (element_ids, elements) = element_args(ctx, callback, 1, element_types);
        let mut args: SmallVec<[Node; 2]> = smallvec![acc];
        args.extend(elements);
        let call = callback.call(ctx, args, kind);
        Self { acc_id, element_ids, call, state: SlotState::Bottom, charge }
    }

    fn prebind_in(&mut self, ctx: &mut CompileCtx) {
        self.charge.prepare_bind(&ctx.control, &self.call, false);
        if let Some(cs) =
            self.call.downcast_mut::<CallNode>().and_then(CallNode::call_mut)
        {
            cs.prebind(ctx);
        }
        self.charge.settle(&ctx.control, &self.call);
    }

    pub(super) fn delete(&mut self, ctx: &mut ExecCtx<'_>) {
        self.charge.release(&ctx.control);
        self.call.delete(ctx);
        ctx.rt.store_release(&self.acc_id);
        for id in self.element_ids.iter() {
            ctx.rt.store_release(id);
        }
    }
}

#[derive(Debug)]
pub struct FoldQBase {
    pub(crate) source: Node,
    pub(crate) init: Node,
    pub(crate) prototype: Node,
    flavor: Flavor,
    /// What a slot's call takes after its accumulator ([`Args`]).
    element_types: ArgTypes,
    prototype_acc: BindId,
    prototype_elements: ArgIds,
    spec: Arc<Expr>,
    typ: Type,
}

impl FoldQBase {
    pub(super) fn with(
        source: Node,
        init: Node,
        prototype: Node,
        flavor: Flavor,
        element_types: ArgTypes,
        prototype_acc: BindId,
        prototype_elements: ArgIds,
        spec: Arc<Expr>,
        typ: Type,
    ) -> Self {
        Self {
            source,
            init,
            prototype,
            flavor,
            element_types,
            prototype_acc,
            prototype_elements,
            spec,
            typ,
        }
    }

    /// The source, the init and the prototype, in check order.
    fn nodes_mut(&mut self) -> [&mut Node; 3] {
        [&mut self.source, &mut self.init, &mut self.prototype]
    }

    pub(crate) fn flavor(&self) -> Flavor {
        self.flavor
    }

    pub(crate) fn prototype_acc(&self) -> BindId {
        self.prototype_acc
    }

    pub(crate) fn prototype_elements(&self) -> &[BindId] {
        &self.prototype_elements
    }

    /// The fused loop for a call site's intrinsic call, as
    /// [`MapQBase::emit_clif_call`]'s.
    pub(crate) fn emit_clif_call(
        &self,
        callsite: &CallSite,
        recursion: Option<(&CallSite, BindId)>,
        cx: &mut BodyCx,
    ) -> Result<Option<CompiledExpr>> {
        let (Some(source), Some(init)) =
            (callsite.arg_positional(0), callsite.arg_positional(1))
        else {
            return Ok(None);
        };
        let prev = cx.swap_collection_site(Some(callsite.spec.id));
        let r = match recursion {
            Some((call, name)) => self.emit_recursion(source, init, call, name, cx),
            None => self.emit(source, init, &callsite.spec, cx),
        };
        cx.swap_collection_site(prev);
        r
    }

    /// The fold whose slots make the prototype's `call` of the recursion
    /// the collection's call names `name` (`CallSite::recursion_callback`),
    /// each over the accumulator and its element.
    fn emit_recursion(
        &self,
        source: &Node,
        init: &Node,
        call: &CallSite,
        name: BindId,
        cx: &mut BodyCx,
    ) -> Result<Option<CompiledExpr>> {
        if emit::node_is_bottom(source)
            || emit::node_is_bottom(init)
            || cx.recursion_kernel(call, name).is_none()
        {
            return Ok(None);
        }
        if call.resolved_ftype().is_none() {
            return Ok(None);
        }
        let acc = CallbackParam::bound(literal!("__acc"), self.prototype_acc);
        let params = bound_params(&self.prototype_elements);
        let elements = Elements { params: &params, types: &self.element_types };
        let fold = FoldParts { init, body: &self.prototype, acc: &acc, elements };
        let prev = cx.swap_recursion_call(Some((call.spec().id, name)));
        let r = emit_fold_kind(cx, source, fold, &self.typ, self.flavor);
        cx.swap_recursion_call(prev);
        r
    }

    fn emit(
        &self,
        source: &Node,
        init: &Node,
        spec: &Expr,
        cx: &mut BodyCx,
    ) -> Result<Option<CompiledExpr>> {
        if emit::node_is_bottom(source) || emit::node_is_bottom(init) {
            return Ok(None);
        }
        let Some(callback) = callback(&self.prototype) else { return Ok(None) };
        let Some(acc) = callback_param(callback, 0, literal!("__acc"), spec)? else {
            return Ok(None);
        };
        let Some(params) = callback_params(callback, 1, self.element_types.len(), spec)?
        else {
            return Ok(None);
        };
        let elements = Elements { params: &params, types: &self.element_types };
        let fold = FoldParts { init, body: callback.body(), acc: &acc, elements };
        emit_fold_kind(cx, source, fold, &self.typ, self.flavor)
    }

    pub(crate) fn callback(&self) -> Option<&GXLambda> {
        callback(&self.prototype)
    }
}

#[derive(Debug)]
pub(super) struct FoldQ<C: MapCollection> {
    slept: WakeBit,
    base: FoldQBase,
    callback: Callback,
    acc_type: Type,
    slots: FoldSlots,
    current: C,
    seen: SourceSeen,
    resident: TagValue,
    build: ProbeSite,
}

impl<C: MapCollection> FoldQ<C> {
    pub(super) fn with(base: FoldQBase, callback: Callback, acc_type: Type) -> Node {
        Node::new(Self {
            slept: WakeBit::default(),
            base,
            callback,
            acc_type,
            slots: FoldSlots::Empty,
            current: C::default(),
            seen: SourceSeen::Absent,
            resident: TagValue::phantom(),
            build: ProbeSite::default(),
        })
    }

    fn build_candidate(&self, ctx: &mut ExecCtx<'_>) -> FoldSlot {
        let kind = CallKind::slot(ctx, &self.base.prototype);
        let fv = match &kind {
            CallKind::Slot(Some(_)) => None,
            _ => callback_value(ctx, self.callback.id),
        };
        let mut slot = FoldSlot::new(
            ctx,
            &self.callback,
            &self.acc_type,
            &self.base.element_types,
            kind,
        );
        slot.charge.prepare_bind(&ctx.control, &slot.call, false);
        prebind_slot(&mut slot.call, ctx, fv);
        slot.charge.settle(&ctx.control, &slot.call);
        ctx.apply_deferred();
        slot
    }

    pub(super) fn new(
        intrinsic: CollectionIntrinsic,
        ctx: &mut CompileCtx,
        spec: Arc<Expr>,
        scope: &Scope,
        top_id: ExprId,
        typ: &TypArc<FnType>,
        args: &[StructPatternNode],
        prototype: ExprId,
    ) -> Result<Node> {
        let CollectionIntrinsic::Fold(flavor) = intrinsic else {
            bail!("{intrinsic:?} is not a fold intrinsic")
        };
        if typ.args.len() != 3 || args.len() != 3 {
            bail!("collection fold intrinsic requires three arguments")
        }
        let element_types = C::slot_types(&ctx.env, typ)?;
        let acc_type = typ.args[1].typ.clone();
        let mut cb_arg_types: SmallVec<[Type; 3]> = SmallVec::new();
        cb_arg_types.push(acc_type.clone());
        cb_arg_types.extend(element_types.iter().cloned());
        let (source_id, callback) =
            Callback::of_args(&ctx.env, scope, top_id, typ, args, &cb_arg_types)?;
        let init_id = args[1]
            .single_bind_id()
            .ok_or_else(|| anyhow!("collection init argument must be a name"))?;
        let source = genn::reference(ctx, source_id, typ.args[0].typ.clone(), top_id);
        let init = genn::reference(ctx, init_id, acc_type.clone(), top_id);
        let prototype = FoldSlot::new(
            ctx,
            &callback,
            &acc_type,
            &element_types,
            CallKind::Prototype(prototype),
        );
        let base = FoldQBase::with(
            source,
            init,
            prototype.call,
            flavor,
            element_types,
            prototype.acc_id,
            prototype.element_ids,
            spec,
            typ.rtype.clone(),
        );
        Ok(Self::with(base, callback, acc_type))
    }

    pub(super) fn image_decode(
        intrinsic: CollectionIntrinsic,
        ctx: &mut ExecCtx<'_>,
        buf: &mut &[u8],
    ) -> Result<Node, PackError> {
        let CollectionIntrinsic::Fold(flavor) = intrinsic else {
            return Err(PackError::InvalidFormat);
        };
        let (source, init, prototype) =
            (decode_node(ctx, buf)?, decode_node(ctx, buf)?, decode_node(ctx, buf)?);
        let (element_types, prototype_elements) = decode_elements(C::SLOT_ARITY, buf)?;
        let base = FoldQBase::with(
            source,
            init,
            prototype,
            flavor,
            element_types,
            BindId::decode(buf)?,
            prototype_elements,
            Arc::new(Expr::decode(buf)?),
            Type::decode(buf)?,
        );
        let callback = Callback::image_decode(ctx, buf)?;
        if callback.typ.args.len() != 1 + C::SLOT_ARITY {
            return Err(PackError::InvalidFormat);
        }
        let acc_type = Type::decode(buf)?;
        Ok(Self::with(base, callback, acc_type))
    }
}

impl<C: MapCollection> Update for FoldQ<C> {
    fn for_each_child<'a>(&'a self, f: &mut dyn FnMut(&'a Node)) {
        f(&self.base.source);
        f(&self.base.init);
        f(&self.base.prototype)
    }

    fn for_each_child_mut(&mut self, f: &mut dyn FnMut(&mut Node)) {
        f(&mut self.base.source);
        f(&mut self.base.init);
        f(&mut self.base.prototype)
    }

    /// The slots exist only once a cycle has run.
    fn image_encode(&self, buf: &mut ImageBuf) -> Result<(), PackError> {
        if !self.slots.is_empty() {
            return Err(PackError::Application(image::NOT_QUIESCENT));
        }
        put_tag(NodeTag::Collection, buf);
        CollectionIntrinsic::Fold(self.base.flavor).encode(buf)?;
        self.base.source.image_encode(buf)?;
        self.base.init.image_encode(buf)?;
        self.base.prototype.image_encode(buf)?;
        encode_elements(&self.base.element_types, &self.base.prototype_elements, buf)?;
        self.base.prototype_acc.encode(buf)?;
        self.base.spec.encode(buf)?;
        self.base.typ.encode(buf)?;
        self.callback.image_encode(buf)?;
        self.acc_type.encode(buf)
    }

    fn fuse(&mut self, ctx: &mut CompileCtx) -> Result<Option<Node>> {
        fuse_callback(ctx, &mut self.base.prototype, &mut self.callback)
    }

    fn update(&mut self, ctx: &mut ExecCtx<'_>) -> &TagValue {
        let woke = self.slept.take();
        if woke && ctx.event.reborn() {
            if !ctx.event.born() && !matches!(self.slots, FoldSlots::Empty) {
                let mut old = std::mem::replace(&mut self.slots, FoldSlots::Empty);
                old.delete(ctx);
                self.current = C::default();
            }
            self.seen = SourceSeen::Absent;
        }
        let has_elements = self.slots.len() > 0;
        let su = read_source::<C>(
            ctx,
            &mut self.base.source,
            &self.base.spec,
            &mut self.seen,
            woke,
            has_elements,
            |ctx| self.slots.sleep(ctx),
        );
        // A bottom init is a poisoned delivery to slot 0's acc, not a
        // whole-fold abort: a callback that never consumes the acc
        // recovers.
        let init = self.base.init.update(ctx).clone();
        let su = match su {
            Ok(su) => su,
            Err(tag) => {
                if ctx.event.reborn() && !matches!(self.slots, FoldSlots::Empty) {
                    let mut old = std::mem::replace(&mut self.slots, FoldSlots::Empty);
                    old.delete(ctx);
                    self.current = C::default();
                    self.seen = SourceSeen::Absent;
                }
                return self.resident.set_bottom_as(tag);
            }
        };
        let old_len = self.slots.len();
        let new_len = su.source.len();
        let resized = old_len != new_len;
        if new_len == 0 {
            if !matches!(self.slots, FoldSlots::Empty) {
                let mut old = std::mem::replace(&mut self.slots, FoldSlots::Empty);
                old.delete(ctx);
            }
            self.current = su.source;
            // a resize or a return is a new result, fired as the source fired
            let tag = su.tag.moved_if(resized || su.back);
            return match init.tag() {
                t if t.is_bottom() => self.resident.set_bottom_as(tag.join(t)),
                t => {
                    self.resident.set(TagValue::tagged(init.value_cloned(), tag.join(t)))
                }
            };
        }
        let mut pure_rebound = false;
        let mut callback_moved = false;
        let mut prebuilt: Option<FoldSlot> = None;
        if let FoldSlots::Pure(pure) = &mut self.slots {
            match callback_state(
                ctx,
                &self.base.prototype,
                &pure.runner,
                self.callback.id,
            ) {
                CallbackState::Unchanged => (),
                CallbackState::SameDelivered { moved } => {
                    pure_rebound = true;
                    callback_moved = moved;
                }
                CallbackState::Changed => {
                    pure_rebound = true;
                    callback_moved = true;
                    let mut old = std::mem::replace(&mut self.slots, FoldSlots::Empty);
                    old.delete(ctx);
                }
            }
        }
        if matches!(self.slots, FoldSlots::Empty) {
            let slot = self.build_candidate(ctx);
            match PureRunner::try_from_fold(slot, self.callback.id, ctx) {
                Ok((runner, info)) => {
                    let mut pure = PureFold::new(runner, info);
                    pure.len = old_len;
                    self.slots = FoldSlots::Pure(pure);
                }
                Err(slot) => {
                    prebuilt = Some(slot);
                    self.slots = FoldSlots::PerElement(LPooled::take());
                }
            }
        }
        if let FoldSlots::Pure(pure) = &mut self.slots {
            let kept = match su.moved || su.back {
                true => with_value_hooks(ctx, || su.source.kept_slots(&self.current)),
                false => None,
            };
            self.current = su.source;
            let init_tag = init.tag();
            let init_active = init_tag.triggers() || init_tag.moved();
            let ext = external_activity(
                ctx,
                &pure.info.external,
                pure.live_mask.as_ref(),
                self.callback.top_id,
            );
            if !su.moved
                && !su.back
                && !resized
                && !pure_rebound
                && !woke
                && !init_active
                && kept.is_none()
                && ctx.event.view == View::Cycle
                && !ext.any
            {
                return self.resident.ride();
            }
            let born: Option<LPooled<Vec<bool>>> =
                kept.map(|k| k.iter().map(Option::is_none).collect());
            let reseated = born.is_some();
            let genuine_base = su.tag.moved()
                || su.moved
                || woke
                || su.paused
                || callback_moved
                || ext.moved
                || ext.any
                || reseated;
            let mut prod: Option<Tag> = None;
            if resized || su.back {
                prod = merge_tag(prod, su.tag.moved_if(true));
            } else if reseated {
                prod = merge_tag(prod, Tag::STALE.moved_if(true));
            }
            let has_select = pure.info.has_select;
            if has_select {
                pure.runner.begin_pass();
            }
            let elem_tag = su.tag;
            let current = &self.current;
            let mut acc = init;
            let mut live = pure.runner.always_mask();
            let result = woken_slots(
                ctx,
                old_len,
                born.as_ref().map(|b| &b[..]),
                su.paused,
                |ctx, views| {
                    let standing = views.standing;
                    for (i, args) in current.slot_args().enumerate() {
                        if ctx.interrupted() {
                            pure.runner.clear_locals(ctx);
                            return None;
                        }
                        let is_fresh = views.fresh(i);
                        let acc_in = if reseated && !acc.tag().is_bottom() {
                            TagValue::tagged(acc.value_cloned(), acc.tag().moved_if(true))
                        } else {
                            acc
                        };
                        let acc_moved = acc_in.tag().moved() || acc_in.tag().triggers();
                        let tv = pure.runner.eval(
                            ctx,
                            Some(acc_in),
                            args,
                            elem_tag,
                            is_fresh,
                            standing,
                            has_select,
                        );
                        pure.runner.record_live(&mut live);
                        let tag = normalize_pure_tag(
                            tv.tag(),
                            genuine_base || is_fresh || acc_moved,
                        );
                        let tv = if tag.is_bottom() {
                            TagValue::tagged(Value::Null, tag)
                        } else {
                            TagValue::tagged(tv.value_cloned(), tag)
                        };
                        prod = merge_tag(prod, tag);
                        acc = tv;
                    }
                    pure.runner.clear_locals(ctx);
                    Some((prod, acc))
                },
            );
            let Some((prod, acc)) = result else { return self.resident.ride() };
            if pure.live_mask.is_some() {
                pure.live_mask = Some(live);
            }
            pure.len = new_len;
            let prod = prod.unwrap_or(Tag::STALE);
            return if acc.tag().is_bottom() {
                self.resident.set_bottom_as(prod)
            } else {
                let tag = match prod.triggers() {
                    true => Tag::FIRED.caught_up_if(prod.is_caught_up()),
                    false => Tag::STALE.moved_if(prod.moved()),
                };
                self.resident.set(TagValue::tagged(acc.value_cloned(), tag))
            };
        }
        let FoldSlots::PerElement(slots) = &mut self.slots else {
            unreachable!("Empty handled above");
        };
        let old_slot_len = slots.len();
        let (callback, acc_type, elt) =
            (&self.callback, &self.acc_type, &self.base.element_types);
        let (_, born) = fit_slots::<C, _>(
            ctx,
            &self.base.prototype,
            &self.current,
            &su,
            old_len,
            slots,
            prebuilt,
            &mut self.build,
            SlotKind {
                delete: FoldSlot::delete,
                prebind: FoldSlot::prebind_in,
                elements: |s| &s.element_ids,
            },
            |ctx, kind| FoldSlot::new(ctx, callback, acc_type, elt, kind),
        );
        if ctx.interrupted() {
            return self.resident.ride();
        }
        self.current = su.source;
        // a quiet acc is news to no slot: it only stands, unless the
        // slots read their accs anew
        let anew = su.moved || woke || su.back;
        // a slot kept with its element may follow another slot now: the
        // accumulator it reads moved, whatever fed it
        let reseated = born.is_some();
        let pass_acc = |ctx: &mut ExecCtx<'_>, id, tv: TagValue, fresh: bool| {
            let moved = reseated || (fresh && !ctx.event.born());
            let tv = match moved && !tv.tag().is_bottom() {
                true => TagValue::tagged(tv.value_cloned(), tv.tag().moved_if(true)),
                false => tv,
            };
            if tv.tag().triggers() || fresh || anew {
                ctx.deliver(id, tv, Notify::Walk)
            } else {
                ctx.stand(id, tv)
            }
        };
        // Only slot productions seed the firing decision: a source or
        // init delivery reaches the result only through a slot that
        // consumes it, past a resize or a return. A triggering taint still
        // counts, for the bottom arm.
        let mut prod: Option<Tag> = None;
        if resized || su.back {
            prod = merge_tag(prod, su.tag.moved_if(true));
        } else if reseated {
            prod = merge_tag(prod, Tag::STALE.moved_if(true));
        }
        let prototype = &self.base.prototype;
        let callback_id = self.callback.id;
        let prod = woken_slots(
            ctx,
            old_slot_len,
            born.as_ref().map(|born| &born[..]),
            su.paused,
            |ctx, views| {
                let retired = slots.iter().any(|s| {
                    matches!(s.call.view(), NodeView::CallSite(site) if site.is_retired())
                });
                let sample = slots
                    .iter()
                    .enumerate()
                    .find(|(i, _)| !views.fresh(*i))
                    .map(|(_, s)| s)
                    .or_else(|| slots.first());
                let bound_def = sample.and_then(|s| match s.call.view() {
                    NodeView::CallSite(site) => site.bound_def(),
                    _ => None,
                });
                let fold_rebound = matches!(
                    callback_state_of(ctx, prototype, retired, bound_def, callback_id),
                    CallbackState::Changed
                );
                if let Some(slot) = slots.first() {
                    pass_acc(ctx, slot.acc_id, init.clone(), views.fresh(0));
                }
                for i in 0..slots.len() {
                    if ctx.interrupted() {
                        return None;
                    }
                    let slot = &mut slots[i];
                    slot.charge.prepare_bind(&ctx.control, &slot.call, fold_rebound);
                    let tv = views.run(ctx, i, |ctx| slot.call.update(ctx).clone());
                    slot.charge.settle(&ctx.control, &slot.call);
                    prod = merge_tag(prod, tv.tag());
                    slot.state.set(&tv);
                    // The production, a bottom included, travels the acc chain.
                    if let Some(next) = slots.get(i + 1) {
                        pass_acc(ctx, next.acc_id, tv, views.fresh(i + 1));
                    }
                }
                Some(prod)
            },
        );
        let Some(prod) = prod else { return self.resident.ride() };
        // An interior slot's poison bottoms the fold only if a downstream
        // callback consumes it; only the last slot's state is the result.
        let prod = prod.unwrap_or(Tag::STALE);
        match slots.last().map(|s| &s.state) {
            Some(SlotState::Bottom) => self.resident.set_bottom_as(prod),
            // A fold fires iff it resized, a slot fired, or the source came
            // back from bottom.
            Some(SlotState::Value(v)) => {
                let tag = match prod.triggers() {
                    true => Tag::FIRED.caught_up_if(prod.is_caught_up()),
                    false => Tag::STALE.moved_if(prod.moved()),
                };
                let v = v.clone();
                self.resident.set(TagValue::tagged(v, tag))
            }
            None => self.resident.ride(),
        }
    }

    fn delete(&mut self, ctx: &mut ExecCtx<'_>) {
        let Self { base, slots, .. } = self;
        base.source.delete(ctx);
        base.init.delete(ctx);
        base.prototype.delete(ctx);
        {
            let mut reads = ctx.bind_reads.lock();
            reads.remove(&base.prototype_acc);
            for id in base.prototype_elements.iter() {
                reads.remove(id);
            }
        }
        ctx.rt.store_release(&base.prototype_acc);
        for id in base.prototype_elements.iter() {
            ctx.rt.store_release(id);
        }
        slots.delete(ctx);
    }

    fn typecheck0(&mut self, ctx: &mut CompileCtx) -> Result<()> {
        each(self.base.nodes_mut(), |n| n.typecheck0(ctx))
    }

    fn typecheck1(&mut self, ctx: &mut CompileCtx) -> Result<()> {
        self.callback.see_arg(ctx);
        each(self.base.nodes_mut(), |n| n.typecheck1(ctx))
    }

    fn typ(&self) -> &Type {
        &self.base.typ
    }

    fn zonk_types(&mut self, memo: &mut crate::typ::ZonkMemo) {
        self.base.typ.zonk(memo);
        for t in self.base.element_types.iter_mut() {
            t.zonk(memo);
        }
        self.acc_type.zonk(memo);
        self.callback.zonk(memo);
    }

    /// The source, the init, the prototype and every slot's call
    /// ([`MapQ::refs`]).
    fn refs(&self, refs: &mut Refs) {
        self.base.source.refs(refs);
        self.base.init.refs(refs);
        refs.bound.insert(self.base.prototype_acc);
        refs.bound.extend(self.base.prototype_elements.iter().copied());
        self.base.prototype.refs(refs);
        self.slots.refs(refs);
    }

    fn spec(&self) -> &Expr {
        &self.base.spec
    }

    fn sleep(&mut self, ctx: &mut ExecCtx<'_>) {
        // The slot states survive sleep: sleep is pause.
        self.slept.set();
        self.base.source.sleep(ctx);
        self.base.init.sleep(ctx);
        self.slots.sleep(ctx);
    }

    fn view(&self) -> NodeView<'_> {
        NodeView::FoldQ(&self.base)
    }

    fn emit_clif(&self, cx: &mut BodyCx) -> Result<CompiledExpr> {
        self.base
            .emit(&self.base.source, &self.base.init, &self.base.spec, cx)?
            .ok_or_else(|| anyhow!("collection fold does not emit CLIF"))
    }
}
