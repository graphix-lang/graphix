use super::{
    ArgIds, ArgTypes, CallKind, Callback, CollectionIntrinsic, Flavor, MapCollection,
    MapOp, SlotCharge, SlotKind, SlotState, SlotViews, SourceSeen, bound_params,
    callback, decode_elements, each, element_args, encode_elements, entries_to_map,
    fit_slots, fuse_callback, kept, merge_tag, merge_tags,
    pure::{
        CallbackState, DepMask, MapSlots, PureMap, PureRunner, SourceArgs,
        callback_state, callback_state_of, callback_value, external_activity,
        normalize_pure_tag, prebind_slot,
    },
    ranges, read_source, woken_slots,
};
use crate::{
    ApplyView, BindId, CompileCtx, ExecCtx, Node, NodeView, ParMode, PruneMode, Refs,
    Scope, Tag, TagValue, TypArc, Update, View,
    cost::{self, Parts, SlotPlan, SlotSite},
    dbgenv::gxdbg_slot,
    expr::{Expr, ExprId},
    fusion::emit::{
        self, BodyCx, CompiledExpr,
        loops::{
            CallbackParam, Elements, callback_params, emit_filter_kind,
            emit_filter_map_kind, emit_find_kind, emit_find_map_kind, emit_flat_map_kind,
            emit_init_kind, emit_map_kind,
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
        prune::Prune,
    },
    typ::{FnType, Type},
};
use anyhow::{Result, anyhow, bail};
use netidx_core::pack::{Pack, PackError};
use netidx_value::Value;
use poolshark::local::LPooled;
use triomphe::Arc;

#[derive(Debug)]
pub(super) struct Slot {
    /// The variables its call reads of the collection ([`Args`]).
    pub(super) ids: ArgIds,
    pub(super) call: Node,
    state: SlotState,
    pub(super) charge: SlotCharge,
}

impl Slot {
    pub(super) fn new(
        ctx: &mut CompileCtx,
        callback: &Callback,
        element_types: &[Type],
        kind: CallKind,
    ) -> Self {
        let charge = SlotCharge::for_kind(&kind);
        let (ids, args) = element_args(ctx, callback, 0, element_types);
        let call = callback.call(ctx, args, kind);
        Self { ids, call, state: SlotState::Bottom, charge }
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

    /// The slot's value; `finish` runs only once every slot holds one.
    fn value(&self) -> &Value {
        self.state.value().expect("finish runs once every slot holds a value")
    }

    pub(super) fn delete(&mut self, ctx: &mut ExecCtx<'_>) {
        self.charge.release(&ctx.control);
        self.call.delete(ctx);
        for id in self.ids.iter() {
            ctx.rt.store_release(id);
        }
    }
}

#[derive(Debug)]
pub struct MapQBase {
    pub(crate) source: Node,
    pub(crate) prototype: Node,
    op: MapOp,
    flavor: Flavor,
    /// What a slot's call takes of the collection ([`Args`]).
    element_types: ArgTypes,
    prototype_ids: ArgIds,
    spec: Arc<Expr>,
    typ: Type,
    check_keys: bool,
}

impl MapQBase {
    pub(super) fn with(
        source: Node,
        prototype: Node,
        op: MapOp,
        flavor: Flavor,
        element_types: ArgTypes,
        prototype_ids: ArgIds,
        spec: Arc<Expr>,
        typ: Type,
        check_keys: bool,
    ) -> Self {
        Self {
            source,
            prototype,
            op,
            flavor,
            element_types,
            prototype_ids,
            spec,
            typ,
            check_keys,
        }
    }

    /// The source and the prototype, in check order.
    fn nodes_mut(&mut self) -> [&mut Node; 2] {
        [&mut self.source, &mut self.prototype]
    }

    pub(crate) fn flavor(&self) -> Flavor {
        self.flavor
    }

    pub(crate) fn prototype_ids(&self) -> &[BindId] {
        &self.prototype_ids
    }

    /// The fused loop for a call site's intrinsic call; `recursion` is
    /// the prototype call and the name of the recursion the slots call,
    /// where the call names it bare.
    pub(crate) fn emit_clif_call(
        &self,
        callsite: &CallSite,
        recursion: Option<(&CallSite, BindId)>,
        cx: &mut BodyCx,
    ) -> Result<Option<CompiledExpr>> {
        let Some(source) = callsite.arg_positional(0) else {
            return Ok(None);
        };
        let prev = cx.swap_collection_site(Some(callsite.spec.id));
        let r = match recursion {
            Some((call, name)) => self.emit_recursion(source, call, name, cx),
            None => self.emit(source, &callsite.spec, cx),
        };
        cx.swap_collection_site(prev);
        r
    }

    /// The loop whose slots make the prototype's `call` of the recursion
    /// the collection's call names `name` (`CallSite::recursion_callback`),
    /// each over its element.
    fn emit_recursion(
        &self,
        source: &Node,
        call: &CallSite,
        name: BindId,
        cx: &mut BodyCx,
    ) -> Result<Option<CompiledExpr>> {
        if emit::node_is_bottom(source) || cx.recursion_kernel(call, name).is_none() {
            return Ok(None);
        }
        let params = bound_params(&self.prototype_ids);
        let prev = cx.swap_recursion_call(Some((call.spec().id, name)));
        let r = self.emit_op(source, &self.prototype, &params, cx);
        cx.swap_recursion_call(prev);
        r
    }

    fn emit(
        &self,
        source: &Node,
        spec: &Expr,
        cx: &mut BodyCx,
    ) -> Result<Option<CompiledExpr>> {
        if emit::node_is_bottom(source) {
            return Ok(None);
        }
        let Some(callback) = callback(&self.prototype) else { return Ok(None) };
        let Some(params) = callback_params(callback, 0, self.element_types.len(), spec)?
        else {
            return Ok(None);
        };
        self.emit_op(source, callback.body(), &params, cx)
    }

    /// The loop of this traversal over `source`, each slot running `body`
    /// with what it takes of the collection bound as `params`.
    fn emit_op(
        &self,
        source: &Node,
        body: &Node,
        params: &[CallbackParam],
        cx: &mut BodyCx,
    ) -> Result<Option<CompiledExpr>> {
        let (et, flavor) = (&self.element_types[..], self.flavor);
        let elements = Elements { params, types: et };
        match self.op {
            MapOp::Init => emit_init_kind(cx, source, body, elements, flavor),
            MapOp::Map => emit_map_kind(cx, source, body, elements, flavor, false),
            MapOp::MapVals => emit_map_kind(cx, source, body, elements, flavor, true),
            MapOp::Filter => emit_filter_kind(cx, source, body, elements, flavor),
            MapOp::FilterMap => {
                emit_filter_map_kind(cx, source, body, elements, flavor, false)
            }
            MapOp::FilterMapVals => {
                emit_filter_map_kind(cx, source, body, elements, flavor, true)
            }
            MapOp::FlatMap => emit_flat_map_kind(cx, source, body, elements, flavor),
            MapOp::Find => emit_find_kind(cx, source, body, elements, flavor),
            MapOp::FindMap => emit_find_map_kind(cx, source, body, elements, flavor),
        }
    }

    pub(crate) fn callback(&self) -> Option<&GXLambda> {
        callback(&self.prototype)
    }

    /// The traversal's result once every slot holds a value.
    fn finish<'a, C: MapCollection>(
        &self,
        mut vals: impl Iterator<Item = &'a Value> + Clone,
        source: &C,
    ) -> Option<Value> {
        let taken = |v: &Value| matches!(v, Value::Bool(true));
        let not_null = |v: &&Value| !matches!(v, Value::Null);
        let mut elems: LPooled<Vec<Value>> = match self.op {
            MapOp::Init | MapOp::Map => vals.cloned().collect(),
            MapOp::MapVals => return source.with_keys(vals.map(Some)),
            MapOp::Filter => return source.kept(self.flavor, vals.map(taken)),
            MapOp::FilterMap => vals.filter_map(kept).cloned().collect(),
            MapOp::FilterMapVals => return source.with_keys(vals.map(kept)),
            MapOp::FlatMap if self.flavor == Flavor::CMap => {
                let maps = vals.filter_map(|v| match v {
                    Value::Map(m) => Some(m),
                    _ => None,
                });
                let entries = maps.flat_map(|m| m.into_iter());
                let mut kv = entries.map(|(k, v)| (k.clone(), v.clone())).collect();
                return Some(entries_to_map(&mut kv));
            }
            MapOp::FlatMap => {
                let mut elems = LPooled::take();
                for v in vals {
                    self.flavor.extend(&mut elems, v)
                }
                elems
            }
            MapOp::Find => {
                let found = vals.zip(source.slot_args()).find(|(v, _)| taken(v));
                return Some(found.and_then(|(_, a)| C::found(a)).unwrap_or(Value::Null));
            }
            MapOp::FindMap => {
                let found = vals.find(not_null);
                return Some(found.cloned().unwrap_or(Value::Null));
            }
        };
        self.flavor.build(&mut elems, self.check_keys, Some(&self.spec))
    }
}

#[derive(Debug)]
pub(super) struct MapQ<C: MapCollection> {
    slept: WakeBit,
    base: MapQBase,
    callback: Callback,
    slots: MapSlots,
    current: C,
    seen: SourceSeen,
    resident: TagValue,
    fork: SlotSite,
}

impl<C: MapCollection> MapQ<C> {
    pub(super) fn with(base: MapQBase, callback: Callback) -> Node {
        Node::new(Self {
            slept: WakeBit::default(),
            base,
            callback,
            slots: MapSlots::Empty,
            current: C::default(),
            seen: SourceSeen::Absent,
            resident: TagValue::phantom(),
            fork: SlotSite::default(),
        })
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
        let CollectionIntrinsic::Map(op, flavor) = intrinsic else {
            bail!("{intrinsic:?} is not a map intrinsic")
        };
        if typ.args.len() != 2 || args.len() != 2 {
            bail!("collection map intrinsic requires two arguments")
        }
        let element_types = C::slot_types(&ctx.env, typ)?;
        let (source_id, callback) =
            Callback::of_args(&ctx.env, scope, top_id, typ, args, &element_types)?;
        let source = genn::reference(ctx, source_id, typ.args[0].typ.clone(), top_id);
        let prototype =
            Slot::new(ctx, &callback, &element_types, CallKind::Prototype(prototype));
        let base = MapQBase::with(
            source,
            prototype.call,
            op,
            flavor,
            element_types,
            prototype.ids,
            spec,
            typ.rtype.clone(),
            true,
        );
        Ok(Self::with(base, callback))
    }

    pub(super) fn image_decode(
        intrinsic: CollectionIntrinsic,
        ctx: &mut ExecCtx<'_>,
        buf: &mut &[u8],
    ) -> Result<Node, PackError> {
        let CollectionIntrinsic::Map(op, flavor) = intrinsic else {
            return Err(PackError::InvalidFormat);
        };
        let (source, prototype) = (decode_node(ctx, buf)?, decode_node(ctx, buf)?);
        let (element_types, prototype_ids) = decode_elements(C::SLOT_ARITY, buf)?;
        let base = MapQBase::with(
            source,
            prototype,
            op,
            flavor,
            element_types,
            prototype_ids,
            Arc::new(Expr::decode(buf)?),
            Type::decode(buf)?,
            bool::decode(buf)?,
        );
        let callback = Callback::image_decode(ctx, buf)?;
        if callback.typ.args.len() != C::SLOT_ARITY {
            return Err(PackError::InvalidFormat);
        }
        Ok(Self::with(base, callback))
    }

    fn finish_vals<'a>(
        &self,
        ctx: &mut ExecCtx<'_>,
        vals: impl Iterator<Item = &'a Value> + Clone,
    ) -> Option<Value> {
        with_value_hooks(ctx, || self.base.finish(vals, &self.current))
    }

    fn build_candidate(&self, ctx: &mut ExecCtx<'_>) -> Slot {
        let kind = CallKind::slot(ctx, &self.base.prototype);
        let fv = match &kind {
            CallKind::Slot(Some(_)) => None,
            _ => callback_value(ctx, self.callback.id),
        };
        let mut slot = Slot::new(ctx, &self.callback, &self.base.element_types, kind);
        slot.charge.prepare_bind(&ctx.control, &slot.call, false);
        prebind_slot(&mut slot.call, ctx, fv);
        slot.charge.settle(&ctx.control, &slot.call);
        ctx.apply_deferred();
        slot
    }
}

/// Update `slots`, in order or forked where the site's plans say: the
/// join of their triggering productions, or `None` when an interrupt
/// stopped the loop. A slot at `old_len` or past it is fresh, and its
/// first dispatch is entered (`ExecCtx::enter_body`). The slots run in
/// order when `rebound`, the cycle their callback changes, and are decided
/// again once they are bound to it.
fn update_slots(
    ctx: &mut ExecCtx<'_>,
    slots: &mut [Slot],
    site: &mut SlotSite,
    views: SlotViews,
    rebound: bool,
) -> Option<Option<Tag>> {
    if rebound {
        site.redecide();
        return update_slots_in_order(ctx, slots, 0, views);
    }
    if views.born.is_some() {
        return update_slots_in_order(ctx, slots, 0, views);
    }
    site.decide_siblings(ctx, slots.len(), slots.iter().take(2).map(|s| &s.call));
    if site.in_order() {
        return update_slots_in_order(ctx, slots, 0, views);
    }
    let (standing, fresh) = slots.split_at_mut(views.old_len.min(slots.len()));
    let n = standing.len();
    let production = match site.plan(ctx, n) {
        SlotPlan::Serial => update_slots_in_order(ctx, standing, 0, views)?,
        SlotPlan::Measure(t0) => {
            let r = update_slots_in_order(ctx, standing, 0, views)?;
            site.measured(t0, n);
            r
        }
        SlotPlan::Fork { grain } => {
            let (t0, mut parts) = (cost::ticks(), Parts::default());
            let r = update_ranges(ctx, standing, 0, views, grain, &mut parts)?;
            site.forked(t0, n, &parts);
            r
        }
    };
    site.fresh.run(
        ctx,
        fresh,
        n,
        production,
        |ctx, slot, at| update_slots_in_order(ctx, std::slice::from_mut(slot), at, views),
        |ctx, slots, at, grain| match grain {
            None => update_slots_in_order(ctx, slots, at, views),
            Some(grain) => {
                update_ranges(ctx, slots, at, views, grain, &mut Parts::default())
            }
        },
        merge_tags,
    )
}

/// Update `slots`, the first at index `at`, in sibling branches of
/// `grain` slots each, adding each branch's ticks to `timed`.
fn update_ranges(
    ctx: &mut ExecCtx<'_>,
    slots: &mut [Slot],
    at: usize,
    views: SlotViews,
    grain: usize,
    timed: &mut Parts,
) -> Option<Option<Tag>> {
    let n = slots.len();
    let grain = grain.max(1);
    if n < 2 * grain {
        return update_slots_in_order(ctx, slots, at, views);
    }
    let ranges = ranges(n, grain);
    let parts = crate::branch::cut(slots, &ranges);
    let parts = parts.into_iter().zip(ranges.iter().map(|r| at + r.0));
    let mut production = None;
    for (p, ticks) in crate::branch::fork_each(ctx, parts, |c, (p, at)| {
        let t0 = cost::ticks();
        let p = update_slots_in_order(c, p, at, views);
        (p, cost::ticks_since(t0))
    }) {
        timed.add(ticks);
        production = merge_tags(production, p?);
    }
    Some(production)
}

// XCR claude for claude: [bug/high] Walk pruning changes what an `on` block computes.
// `on save { let snap = |_| array::map([&name], |f| *f); snap(save) }` gives `["a"]` at
// cycle 0, before any save, and then nothing; with GRAPHIX_PRUNE=off it answers at each
// save, and GRAPHIX_PRUNE=audit panics with "a boundary nothing marked changed in a
// cycle". This asks only whether the callback's body is dirty, but the reader of the
// caller's clock (`GXLambda::outer_on_call`) is recorded outside the body's boundary,
// so the clock's fire marks nothing here and `GXLambda::update`, which forwards it, is
// not called. Record that reader inside the boundary, in `compile` and `image_decode`
// both. The pulse of (rev1228-01) hides this probe, since the deref then reads a clock
// of its own, but not a callee that calls the callback on events of its own. New since
// 02006be5a. probe: design/review-2026-12-26/repro/rev1228-02-on-pruned-slot.gx
// (rev1228-02)
// 2026-12-28 claude: The reader of the enclosing lambda's call clock is registered in
// the boundary of the instance's body (GXLambda::outer_clock_reader, one definition for
// compile, image decode and delete), so the clock's fire marks the slot skip_idle_slot
// asks about. The probe above no longer shows the fault since (rev1228-01); a lambda of
// the block called at live(tick) did.
// lang::on_blocks::on_callback_reads_at_a_call_between_events fails in all four modes
// without it: the calls between events answer nothing in jit and par, the audit panics
// in interp and jit_par.
fn skip_idle_slot(ctx: &mut ExecCtx<'_>, slot: &mut Slot) -> bool {
    let NodeView::CallSite(site) = slot.call.view() else { return false };
    if site.slept.is_set() || site.is_retired() || site.args.len() != slot.ids.len() {
        return false;
    }
    let passed = site.args.values().zip(slot.ids.iter()).all(|(arg, id)| {
        !arg.stage.is_default()
            && arg.node.as_ref().is_some_and(
                |node| matches!(node.view(), NodeView::Ref(r) if r.id == *id),
            )
    });
    if !passed {
        return false;
    }
    let Some(ApplyView::Lambda(callback)) = site.resolved_apply() else { return false };
    let Some(body) = callback.body().as_prune() else { return false };
    if !body.can_skip(ctx) {
        return false;
    }
    body.visit(ctx);
    if ctx.prune == PruneMode::Audit {
        let resident = match &slot.state {
            SlotState::Bottom => TagValue::phantom(),
            SlotState::Value(v) => TagValue::tagged(v.clone(), Tag::STALE),
        };
        Prune::audit(&mut slot.call, ctx, &resident);
    }
    true
}

fn update_slots_in_order(
    ctx: &mut ExecCtx<'_>,
    slots: &mut [Slot],
    at: usize,
    views: SlotViews,
) -> Option<Option<Tag>> {
    let mut production = None;
    for (j, slot) in slots.iter_mut().enumerate() {
        let i = at + j;
        if ctx.interrupted() {
            return None;
        }
        if views.skip_idle && views.idle(i) && skip_idle_slot(ctx, slot) {
            continue;
        }
        slot.charge.prepare_bind(&ctx.control, &slot.call, views.rebound);
        let tv = views.run(ctx, i, |ctx| slot.call.update(ctx));
        let tag = tv.tag();
        if gxdbg_slot() {
            eprintln!(
                "SLOT call[{i}] produced tag={} fresh={}",
                tag.bits(),
                views.fresh(i)
            );
        }
        // Only triggering productions fold into the firing decision, and
        // what a wake moved into whether the quiet result moved.
        if tag.triggers() || tag.moved() {
            production = merge_tag(production, tag);
        }
        slot.state.set(tv);
        slot.charge.settle(&ctx.control, &slot.call);
    }
    Some(production)
}

impl<C: MapCollection> Update for MapQ<C> {
    fn for_each_child<'a>(&'a self, f: &mut dyn FnMut(&'a Node)) {
        f(&self.base.source);
        f(&self.base.prototype)
    }

    fn for_each_child_mut(&mut self, f: &mut dyn FnMut(&mut Node)) {
        f(&mut self.base.source);
        f(&mut self.base.prototype)
    }

    /// The slots and the current collection exist only once a cycle has
    /// run.
    fn image_encode(&self, buf: &mut ImageBuf) -> Result<(), PackError> {
        if !self.slots.is_empty() {
            return Err(PackError::Application(image::NOT_QUIESCENT));
        }
        put_tag(NodeTag::Collection, buf);
        CollectionIntrinsic::Map(self.base.op, self.base.flavor).encode(buf)?;
        self.base.source.image_encode(buf)?;
        self.base.prototype.image_encode(buf)?;
        encode_elements(&self.base.element_types, &self.base.prototype_ids, buf)?;
        self.base.spec.encode(buf)?;
        self.base.typ.encode(buf)?;
        self.base.check_keys.encode(buf)?;
        self.callback.image_encode(buf)
    }

    fn fuse(&mut self, ctx: &mut CompileCtx) -> Result<Option<Node>> {
        fuse_callback(ctx, &mut self.base.prototype, &mut self.callback)
    }

    fn update(&mut self, ctx: &mut ExecCtx<'_>) -> &TagValue {
        let woke = self.slept.take();
        if woke && ctx.event.reborn() && !ctx.event.born() {
            if !matches!(self.slots, MapSlots::Empty) {
                let mut old = std::mem::replace(&mut self.slots, MapSlots::Empty);
                old.delete(ctx);
                self.fork.redecide();
            }
            self.current = C::default();
            self.seen = SourceSeen::Absent;
        }
        let has_elements = self.slots.len() > 0;
        let su = match read_source::<C>(
            ctx,
            &mut self.base.source,
            &self.base.spec,
            &mut self.seen,
            woke,
            has_elements,
            |ctx| self.slots.sleep(ctx),
        ) {
            Ok(su) => su,
            Err(tag) => {
                if ctx.event.reborn() && !matches!(self.slots, MapSlots::Empty) {
                    let mut old = std::mem::replace(&mut self.slots, MapSlots::Empty);
                    old.delete(ctx);
                    self.current = C::default();
                    self.seen = SourceSeen::Absent;
                    self.fork.redecide();
                }
                return self.resident.set_bottom_as(tag);
            }
        };
        let old_len = self.slots.len();
        let new_len = su.source.len();
        let resized = old_len != new_len;
        let mut production = None;
        {
            // a resize or a return is a new result, fired as the source
            // fired; so are moved elements under a result that reads them
            let tag = su.tag.moved_if(resized || su.back);
            if resized || su.back || (self.base.op.reads_elements() && su.moved) {
                production = merge_tag(production, tag);
            }
            if new_len == 0 {
                if !matches!(self.slots, MapSlots::Empty) {
                    let mut old = std::mem::replace(&mut self.slots, MapSlots::Empty);
                    old.delete(ctx);
                    self.fork.redecide();
                }
                self.current = su.source;
                let v = self.finish_vals(ctx, std::iter::empty());
                return match v {
                    Some(v) => self.resident.set(TagValue::tagged(v, tag)),
                    None => self.resident.set_bottom_as(tag),
                };
            }
        }
        // Check for a dynamic callback change while in Pure mode.
        let mut pure_rebound = false;
        let mut pure_cb_delivered = false;
        let mut callback_moved = false;
        let mut prebuilt: Option<Slot> = None;
        if let MapSlots::Pure(pure) = &mut self.slots {
            match callback_state(
                ctx,
                &self.base.prototype,
                &pure.runners[0],
                self.callback.id,
            ) {
                CallbackState::Unchanged => (),
                CallbackState::SameDelivered { moved } => {
                    pure_cb_delivered = true;
                    callback_moved = moved;
                }
                CallbackState::Changed => {
                    pure_rebound = true;
                    pure_cb_delivered = true;
                    callback_moved = true;
                    let mut old = std::mem::replace(&mut self.slots, MapSlots::Empty);
                    old.delete(ctx);
                    self.fork.redecide();
                }
            }
        }
        // CR claude for claude: [perf/medium] The shared runner is tried only while the
        // slots are `Empty`. A dynamic callback that is bottom in that cycle leaves the
        // candidate unbound, `inspect_pure_call` refuses it, and the collection keeps a
        // node graph per element until its source empties, even once a pure callback
        // arrives. A pure callback that goes bottom for one cycle ends the same way.
        // Over 100,000 strings, `array::map(a, f)` whose `f` arrives 50 ms late takes
        // 632 MB and 5.9 s on the debug binary, against 98 MB and 0.5 s when `f` stands
        // at the start; fold is the same (886 MB against 92 MB). When `PerElement`
        // slots see a function value that is not the one they are bound to, build a
        // candidate; if it is pure, delete the slots and take the runner, else delete
        // the candidate and let the slots rebind as they do now. Do not do it on every
        // `CallbackState::Changed`: that also covers a callback that is bottom, where a
        // stateful callback's instances sleep and must resume with their state when the
        // same function returns. Do the same in `FoldQ::update`. probe:
        // design/review-2026-12-26/repro/c-collection-late-callback-slots.py
        // (c-collection-03)
        if matches!(self.slots, MapSlots::Empty) {
            let slot = self.build_candidate(ctx);
            match PureRunner::try_from_map(slot, self.callback.id, ctx) {
                Ok((runner, info)) => {
                    let mut pure = PureMap::new(runner, info);
                    pure.len = old_len;
                    self.slots = MapSlots::Pure(pure);
                }
                Err(slot) => {
                    prebuilt = Some(slot);
                    self.slots = MapSlots::PerElement(LPooled::take());
                }
            }
        }
        if let MapSlots::Pure(pure) = &mut self.slots {
            let kept = match su.moved || su.back {
                true => with_value_hooks(ctx, || su.source.kept_slots(&self.current)),
                false => None,
            };
            let reseated = kept.is_some();
            if reseated {
                production = merge_tag(production, su.tag.moved_if(true));
            }
            self.current = su.source;
            let ext = external_activity(
                ctx,
                &pure.info.external,
                pure.live_mask.as_ref(),
                self.callback.top_id,
            );
            if !su.moved
                && !su.back
                && !resized
                && !reseated
                && !pure_cb_delivered
                && !woke
                && ctx.event.view == View::Cycle
                && !ext.any
            {
                return self.resident.ride();
            }
            let genuine_moved = su.tag.moved()
                || su.moved
                || woke
                || su.paused
                || callback_moved
                || ext.moved
                || ext.any
                || reseated;
            let mut out: LPooled<Vec<SlotState>> = LPooled::take();
            out.resize_with(new_len, || SlotState::Bottom);
            let has_select = pure.info.has_select;
            if has_select {
                for r in pure.runners.iter_mut() {
                    r.begin_pass();
                }
            }
            let elem_tag = su.tag;
            let (callback, element_types, prototype, current, fork) = (
                &self.callback,
                &self.base.element_types,
                &self.base.prototype,
                &self.current,
                &mut self.fork,
            );
            let merge_prod_mask =
                |(a_tag, mut a_mask): (Option<Tag>, DepMask),
                 (b_tag, b_mask): (Option<Tag>, DepMask)| {
                    a_mask.or_with(&b_mask);
                    (merge_tags(a_tag, b_tag), a_mask)
                };
            let slots_prod = woken_slots(ctx, old_len, None, su.paused, |ctx, views| {
                let standing = views.standing;
                if pure_rebound {
                    fork.redecide();
                } else {
                    fork.decide_siblings(
                        ctx,
                        new_len,
                        [&pure.runners[0].call, &pure.runners[0].call].into_iter(),
                    );
                }
                let eval_serial_iter =
                    |ctx: &mut ExecCtx<'_>,
                     runner: &mut PureRunner,
                     out: &mut [SlotState]| {
                        let mut prod = None;
                        let mut live = runner.always_mask();
                        for (i, (slot_out, args)) in
                            out.iter_mut().zip(current.slot_args()).enumerate()
                        {
                            if ctx.interrupted() {
                                runner.clear_locals(ctx);
                                return None;
                            }
                            let is_fresh = views.fresh(i);
                            let tv = runner.eval(
                                ctx, None, args, elem_tag, is_fresh, standing, has_select,
                            );
                            runner.record_live(&mut live);
                            let tag =
                                normalize_pure_tag(tv.tag(), genuine_moved || is_fresh);
                            if tag.triggers() || tag.moved() {
                                prod = merge_tag(prod, tag);
                            }
                            slot_out.set(&tv);
                        }
                        runner.clear_locals(ctx);
                        Some((prod, live))
                    };
                if pure_rebound
                    || ext.late
                    || fork.in_order()
                    || ctx.fork_mode() == ParMode::Off
                    || new_len < 2
                    || ctx.control.eval_unavailable()
                {
                    return eval_serial_iter(ctx, &mut pure.runners[0], &mut out);
                }
                let args_src = SourceArgs::of(current);
                let eval_slice = |ctx: &mut ExecCtx<'_>,
                                  runner: &mut PureRunner,
                                  slice: &mut [SlotState],
                                  at: usize| {
                    let mut prod = None;
                    let mut live = runner.always_mask();
                    for (j, slot_out) in slice.iter_mut().enumerate() {
                        if ctx.interrupted() {
                            runner.clear_locals(ctx);
                            return None;
                        }
                        let i = at + j;
                        let is_fresh = views.fresh(i);
                        let tv = runner.eval(
                            ctx,
                            None,
                            args_src.get(i),
                            elem_tag,
                            is_fresh,
                            standing,
                            has_select,
                        );
                        runner.record_live(&mut live);
                        let tag = normalize_pure_tag(tv.tag(), genuine_moved || is_fresh);
                        if tag.triggers() || tag.moved() {
                            prod = merge_tag(prod, tag);
                        }
                        slot_out.set(&tv);
                    }
                    runner.clear_locals(ctx);
                    Some((prod, live))
                };
                let eval_chunks = |ctx: &mut ExecCtx<'_>,
                                   pure: &mut PureMap,
                                   slice: &mut [SlotState],
                                   at: usize,
                                   grain: usize,
                                   timed: &mut Parts| {
                    let workers = crate::branch::eval_workers().max(1);
                    let chunks = slice.len().div_ceil(grain.max(1)).min(workers);
                    if chunks < 2 {
                        return eval_slice(ctx, &mut pure.runners[0], slice, at);
                    }
                    pure.ensure_runners(ctx, chunks, callback, element_types, prototype);
                    let actual = pure.runners.len().min(chunks);
                    if actual < 2 {
                        return eval_slice(ctx, &mut pure.runners[0], slice, at);
                    }
                    let step = slice.len().div_ceil(actual);
                    let rs = ranges(slice.len(), step);
                    let cuts = crate::branch::cut(slice, &rs);
                    let parts = pure.runners[..rs.len()]
                        .iter_mut()
                        .zip(cuts)
                        .zip(rs.iter().map(|r| at + r.0));
                    let mut acc = (None, DepMask::default());
                    for (p, ticks) in
                        crate::branch::fork_each(ctx, parts, |c, ((runner, s), start)| {
                            let t0 = cost::ticks();
                            let p = eval_slice(c, runner, s, start);
                            (p, cost::ticks_since(t0))
                        })
                    {
                        timed.add(ticks);
                        acc = merge_prod_mask(acc, p?);
                    }
                    Some(acc)
                };
                let (standing_out, fresh_out) = out.split_at_mut(old_len.min(new_len));
                let n_stand = standing_out.len();
                let mut acc = if n_stand == 0 {
                    (None, DepMask::default())
                } else {
                    match fork.plan(ctx, n_stand) {
                        SlotPlan::Serial => {
                            eval_slice(ctx, &mut pure.runners[0], standing_out, 0)?
                        }
                        SlotPlan::Measure(t0) => {
                            let r =
                                eval_slice(ctx, &mut pure.runners[0], standing_out, 0)?;
                            fork.measured(t0, n_stand);
                            r
                        }
                        SlotPlan::Fork { grain } => {
                            let (t0, mut parts) = (cost::ticks(), Parts::default());
                            let r = eval_chunks(
                                ctx,
                                pure,
                                standing_out,
                                0,
                                grain,
                                &mut parts,
                            )?;
                            fork.forked(t0, n_stand, &parts);
                            r
                        }
                    }
                };
                if !fresh_out.is_empty() {
                    acc = fork.fresh.run_with(
                        ctx,
                        pure,
                        fresh_out,
                        n_stand,
                        acc,
                        |ctx, pure, item, at| {
                            eval_slice(
                                ctx,
                                &mut pure.runners[0],
                                std::slice::from_mut(item),
                                at,
                            )
                        },
                        |ctx, pure, slice, at, grain| match grain {
                            None => eval_slice(ctx, &mut pure.runners[0], slice, at),
                            Some(grain) => eval_chunks(
                                ctx,
                                pure,
                                slice,
                                at,
                                grain,
                                &mut Parts::default(),
                            ),
                        },
                        merge_prod_mask,
                    )?;
                }
                Some(acc)
            });
            match slots_prod {
                None => return self.resident.ride(),
                Some((tag, live)) => {
                    if pure.live_mask.is_some() {
                        pure.live_mask = Some(live);
                    }
                    if let Some(tag) = tag {
                        production = merge_tag(production, tag);
                    }
                }
            }
            pure.len = new_len;
            let poisoned = out.iter().any(SlotState::is_bottom);
            let tag = match production {
                Some(tag) => tag,
                None if poisoned => return self.resident.set_bottom(false),
                None if woke => Tag::STALE,
                None => return self.resident.ride(),
            };
            if tag.is_bottom() || poisoned {
                return self.resident.set_bottom_as(tag);
            }
            let v = self.finish_vals(
                ctx,
                out.iter().map(|s| {
                    s.value().expect("finish runs once every slot holds a value")
                }),
            );
            return match v {
                Some(v) => self.resident.set(TagValue::tagged(v, tag)),
                None => self.resident.set_bottom_as(tag),
            };
        }
        let MapSlots::PerElement(slots_vec) = &mut self.slots else {
            unreachable!("Empty handled above");
        };
        let old_slot_len = slots_vec.len();
        let (callback, element_types) = (&self.callback, &self.base.element_types);
        let (_, born) = fit_slots::<C, _>(
            ctx,
            &self.base.prototype,
            &self.current,
            &su,
            old_len,
            slots_vec,
            prebuilt,
            &mut self.fork.build,
            SlotKind {
                delete: Slot::delete,
                prebind: Slot::prebind_in,
                elements: |s| &s.ids,
            },
            |ctx, kind| Slot::new(ctx, callback, element_types, kind),
        );
        if ctx.interrupted() {
            return self.resident.ride();
        }
        if born.is_some() {
            production = merge_tag(production, su.tag.moved_if(true));
        }
        self.current = su.source;
        let callback = self.callback.id;
        let prototype = &self.base.prototype;
        let slots = woken_slots(
            ctx,
            old_slot_len,
            born.as_ref().map(|born| &born[..]),
            su.paused,
            |ctx, mut views| {
                let retired = slots_vec.iter().any(|s| {
                    matches!(s.call.view(), NodeView::CallSite(site) if site.is_retired())
                });
                let sample = slots_vec
                    .iter()
                    .enumerate()
                    .find(|(i, _)| !views.fresh(*i))
                    .map(|(_, s)| s)
                    .or_else(|| slots_vec.first());
                let bound_def = sample.and_then(|s| match s.call.view() {
                    NodeView::CallSite(site) => site.bound_def(),
                    _ => None,
                });
                let (rebound, cb_delivered) =
                    match callback_state_of(ctx, prototype, retired, bound_def, callback)
                    {
                        CallbackState::Unchanged => (false, false),
                        CallbackState::SameDelivered { .. } => (false, true),
                        CallbackState::Changed => (true, true),
                    };
                views.rebound = rebound;
                views.skip_idle =
                    !su.moved && !cb_delivered && ctx.event.view == View::Cycle;
                update_slots(ctx, slots_vec, &mut self.fork, views, rebound)
            },
        );
        match slots {
            None => return self.resident.ride(),
            Some(Some(tag)) => production = merge_tag(production, tag),
            Some(None) => (),
        }
        // Bottomness is a question about the slots now; the production
        // tag decides only the fired bit.
        let poisoned = slots_vec.iter().any(|slot| slot.state.is_bottom());
        if gxdbg_slot() {
            eprintln!(
                "SLOT map prod={:?} poisoned={poisoned} slots={:?}",
                production.map(|t| t.bits()),
                slots_vec.iter().map(|s| &s.state).collect::<LPooled<Vec<_>>>(),
            );
        }
        let tag = match production {
            Some(tag) => tag,
            None if poisoned => return self.resident.set_bottom(false),
            // After a sleep the resident may lag the stale-refreshed
            // slots; rebuild quietly (design/sleep_and_wake.md).
            None if woke => Tag::STALE,
            None => return self.resident.ride(),
        };
        if tag.is_bottom() || poisoned {
            return self.resident.set_bottom_as(tag);
        }
        let v = with_value_hooks(ctx, || {
            self.base.finish(slots_vec.iter().map(Slot::value), &self.current)
        });
        match v {
            Some(v) => self.resident.set(TagValue::tagged(v, tag)),
            None => self.resident.set_bottom_as(tag),
        }
    }

    fn delete(&mut self, ctx: &mut ExecCtx<'_>) {
        let Self { base, slots, .. } = self;
        base.source.delete(ctx);
        base.prototype.delete(ctx);
        {
            let mut reads = ctx.bind_reads.lock();
            for id in base.prototype_ids.iter() {
                reads.remove(id);
            }
        }
        for id in base.prototype_ids.iter() {
            ctx.rt.store_release(id);
        }
        slots.delete(ctx);
    }

    fn typecheck0(&mut self, ctx: &mut CompileCtx) -> Result<()> {
        each(self.base.nodes_mut(), |n| n.typecheck0(ctx))
    }

    fn typecheck1(&mut self, ctx: &mut CompileCtx) -> Result<()> {
        self.callback.see_arg(ctx);
        each(self.base.nodes_mut(), |n| n.typecheck1(ctx))?;
        self.base.check_keys = self.base.typ.with_deref(|t| match t {
            Some(Type::Map(m)) => m.key.orders_refs(&ctx.env),
            _ => false,
        });
        Ok(())
    }

    fn typ(&self) -> &Type {
        &self.base.typ
    }

    fn zonk_types(&mut self, memo: &mut crate::typ::ZonkMemo) {
        self.base.typ.zonk(memo);
        for t in self.base.element_types.iter_mut() {
            t.zonk(memo);
        }
        self.callback.zonk(memo);
    }

    /// The source, the prototype and every slot's call, whose instance
    /// a run-time callback binds: what it reads is the collection's.
    fn refs(&self, refs: &mut Refs) {
        self.base.source.refs(refs);
        refs.bound.extend(self.base.prototype_ids.iter().copied());
        self.base.prototype.refs(refs);
        self.slots.refs(refs);
    }

    fn spec(&self) -> &Expr {
        &self.base.spec
    }

    fn sleep(&mut self, ctx: &mut ExecCtx<'_>) {
        self.slept.set();
        // Slot values survive sleep: sleep is pause.
        self.base.source.sleep(ctx);
        self.slots.sleep(ctx);
    }

    fn view(&self) -> NodeView<'_> {
        NodeView::MapQ(&self.base)
    }

    fn emit_clif(&self, cx: &mut BodyCx) -> Result<CompiledExpr> {
        self.base
            .emit(&self.base.source, &self.base.spec, cx)?
            .ok_or_else(|| anyhow!("collection operation does not emit CLIF"))
    }
}
