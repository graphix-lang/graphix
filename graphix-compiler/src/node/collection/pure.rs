use super::{
    ArgIds, Args, CallKind, Callback, MapCollection, SlotCharge, foldq::FoldSlot,
    mapq::Slot,
};
use crate::{
    ApplyView, BindId, CompileCtx, Effect, ExecCtx, ExprId, LambdaInstanceId, Node,
    NodeView, Notify, Refs, Tag, TagValue, View, analysis,
    node::{
        VarRead,
        callsite::{ArgKey, CallNode},
        op::compared_refs,
        read_var,
        select::Select,
    },
    typ::Type,
};
use netidx_value::Value;
use nohash::IntSet;
use poolshark::local::LPooled;
use smallvec::{SmallVec, smallvec};

/// Dense bitmask over [`ExternalDeps::ids`].
#[derive(Debug, Clone, Default)]
pub(super) struct DepMask(SmallVec<[u64; 1]>);

impl DepMask {
    fn zeros(len: usize) -> Self {
        let mut words = SmallVec::new();
        words.resize(len.div_ceil(64), 0);
        Self(words)
    }

    fn all(len: usize) -> Self {
        let mut m = Self::zeros(len);
        for i in 0..len {
            m.set(i);
        }
        m
    }

    fn set(&mut self, i: usize) {
        if let Some(w) = self.0.get_mut(i / 64) {
            *w |= 1 << (i % 64);
        }
    }

    fn get(&self, i: usize) -> bool {
        self.0.get(i / 64).is_some_and(|w| w & (1 << (i % 64)) != 0)
    }

    pub(super) fn or_with(&mut self, other: &Self) {
        if other.0.len() > self.0.len() {
            self.0.resize(other.0.len(), 0);
        }
        for (a, b) in self.0.iter_mut().zip(other.0.iter()) {
            *a |= *b;
        }
    }
}

#[derive(Debug, Clone)]
struct SelectEntry {
    scrutinee: DepMask,
    arms: Box<[(DepMask, DepMask)]>,
}

#[derive(Debug, Clone)]
struct SelectPlan {
    always_mask: DepMask,
    by_select: ahash::AHashMap<usize, SelectEntry>,
}

impl SelectPlan {
    fn build(call: &Node, external_ids: &[BindId]) -> Self {
        let len = external_ids.len();
        let mut idx: LPooled<nohash::IntMap<BindId, usize>> = LPooled::take();
        for (i, &id) in external_ids.iter().enumerate() {
            idx.insert(id, i);
        }
        let mut by_select: ahash::AHashMap<usize, SelectEntry> =
            ahash::AHashMap::default();
        fn walk(
            n: &Node,
            len: usize,
            idx: &nohash::IntMap<BindId, usize>,
            mask: &mut DepMask,
            by_select: &mut ahash::AHashMap<usize, SelectEntry>,
        ) {
            crate::stack::ensure_sufficient(|| match n.view() {
                NodeView::Ref(r) => {
                    if let Some(&i) = idx.get(&r.id) {
                        mask.set(i);
                    }
                }
                NodeView::Select(sel) => {
                    let mut scrutinee = DepMask::zeros(len);
                    walk(&sel.arg.node, len, idx, &mut scrutinee, by_select);
                    let arms: Box<[(DepMask, DepMask)]> = sel
                        .arms
                        .iter()
                        .map(|(pat, arm)| {
                            let mut gm = DepMask::zeros(len);
                            if let Some(g) = &pat.guard {
                                walk(&g.node, len, idx, &mut gm, by_select);
                            }
                            let mut bm = DepMask::zeros(len);
                            walk(arm, len, idx, &mut bm, by_select);
                            (gm, bm)
                        })
                        .collect();
                    by_select.insert(
                        sel as *const Select as usize,
                        SelectEntry { scrutinee, arms },
                    );
                }
                NodeView::CallSite(cs) => {
                    if !matches!(
                        cs.fnode().view(),
                        NodeView::Constant(_) | NodeView::Lambda(_)
                    ) {
                        walk(cs.fnode(), len, idx, mask, by_select);
                    }
                    for arg in cs.args.values() {
                        if let Some(a) = &arg.node {
                            walk(a, len, idx, mask, by_select);
                        }
                    }
                    if let Some(ApplyView::Lambda(g)) = cs.resolved_apply() {
                        walk(g.body(), len, idx, mask, by_select);
                    }
                }
                NodeView::FusedKernel(k) => {
                    for c in k.feeders() {
                        walk(c, len, idx, mask, by_select);
                    }
                }
                _ => n.for_each_child(&mut |c| walk(c, len, idx, mask, by_select)),
            });
        }
        let mut always_mask = DepMask::zeros(len);
        walk(call, len, &idx, &mut always_mask, &mut by_select);
        Self { always_mask, by_select }
    }

    fn collect_live(&self, call: &Node, mask: &mut DepMask) {
        fn walk(n: &Node, plan: &SelectPlan, mask: &mut DepMask) {
            crate::stack::ensure_sufficient(|| match n.view() {
                NodeView::Select(sel) => {
                    let key = sel as *const Select as usize;
                    if let Some(entry) = plan.by_select.get(&key) {
                        mask.or_with(&entry.scrutinee);
                        walk(&sel.arg.node, plan, mask);
                        for (i, ((g_mask, _), (p, _))) in
                            entry.arms.iter().zip(sel.arms.iter()).enumerate()
                        {
                            if sel.guard_consulted(i) {
                                mask.or_with(g_mask);
                                if let Some(g) = &p.guard {
                                    walk(&g.node, plan, mask);
                                }
                            }
                        }
                        if let Some(k) = sel.selected() {
                            if let Some((_, body_mask)) = entry.arms.get(k) {
                                mask.or_with(body_mask);
                            }
                            if let Some((_, arm)) = sel.arms.get(k) {
                                walk(arm, plan, mask);
                            }
                        }
                    }
                }
                NodeView::CallSite(cs) => {
                    if !matches!(
                        cs.fnode().view(),
                        NodeView::Constant(_) | NodeView::Lambda(_)
                    ) {
                        walk(cs.fnode(), plan, mask);
                    }
                    for arg in cs.args.values() {
                        if let Some(a) = &arg.node {
                            walk(a, plan, mask);
                        }
                    }
                    if let Some(ApplyView::Lambda(g)) = cs.resolved_apply() {
                        walk(g.body(), plan, mask);
                    }
                }
                NodeView::FusedKernel(k) => {
                    for c in k.feeders() {
                        walk(c, plan, mask);
                    }
                }
                _ => n.for_each_child(&mut |c| walk(c, plan, mask)),
            });
        }
        walk(call, self, mask);
    }
}

/// External bindings read by a pure callback runner.
#[derive(Debug, Clone)]
pub(super) struct ExternalDeps {
    ids: Box<[BindId]>,
}

#[derive(Debug, Clone)]
pub(super) struct PureInfo {
    pub(super) has_select: bool,
    pub(super) external: ExternalDeps,
}

#[derive(Debug, Clone, Copy, Default)]
pub(super) struct ExternalActivity {
    /// Any live external input was delivered this cycle.
    pub(super) any: bool,
    /// Any live external input stood moved this cycle.
    pub(super) moved: bool,
    /// Any live external input has a late fire queued for this cycle.
    pub(super) late: bool,
}

pub(super) fn external_activity(
    ctx: &ExecCtx<'_>,
    deps: &ExternalDeps,
    live_mask: Option<&DepMask>,
    top_id: ExprId,
) -> ExternalActivity {
    let mut act = ExternalActivity::default();
    for (i, &id) in deps.ids.iter().enumerate() {
        if live_mask.is_some_and(|m| !m.get(i)) {
            continue;
        }
        if let Some(late) = &ctx.event.late
            && ctx.event.variables.get(&id).is_none()
            && let Some(fires) = late.get(&ctx.event.variables.var_of(id).id())
        {
            for (r, tv) in fires {
                if r.root == top_id {
                    act.any = true;
                    act.late = true;
                    act.moved |= tv.tag().moved();
                    if act.moved {
                        break;
                    }
                }
            }
        }
        if let Some(VarRead::Delivered(tv)) = read_var(ctx, &id) {
            act.any = true;
            act.moved |= tv.tag().moved();
        }
    }
    act
}

/// Current non-bottom function value held by `callback_id`.
pub(super) fn callback_value(ctx: &ExecCtx<'_>, callback_id: BindId) -> Option<Value> {
    let tv = read_var(ctx, &callback_id)?.production(ctx, &callback_id);
    (!tv.tag().is_bottom()).then(|| tv.value_cloned())
}

/// Prebind a slot call site: from its constant `fnode`, or from `fv` for a
/// dynamically bound callback.
pub(super) fn prebind_slot(call: &mut Node, ctx: &mut CompileCtx, fv: Option<Value>) {
    let Some(cs) = call.downcast_mut::<CallNode>().and_then(CallNode::call_mut) else {
        return;
    };
    match fv {
        Some(v) => cs.prebind_value(ctx, v),
        None => cs.prebind(ctx),
    }
}

/// Walk a bound slot call and decide whether it is pure enough to share one
/// instance across all elements: sync, stateless, no IO/events, no escaping
/// references/closures, no dynamic deref subscriptions, no nested collections,
/// no recursive or unresolved calls, and no stateful fused kernels.
fn inspect_pure_call(
    call: &Node,
    callback_id: BindId,
    slot_ids: &[BindId],
    ctx: &ExecCtx<'_>,
) -> Option<(Box<[BindId]>, PureInfo)> {
    struct State {
        visited: LPooled<IntSet<LambdaInstanceId>>,
        has_select: bool,
    }
    fn walk(n: &Node, ctx: &ExecCtx<'_>, st: &mut State) -> bool {
        crate::stack::ensure_sufficient(|| {
            let env = &ctx.env;
            let children = |n: &Node, st: &mut State| {
                let mut ok = true;
                n.for_each_child(&mut |c| {
                    if ok {
                        ok = walk(c, ctx, st);
                    }
                });
                ok
            };
            match n.view() {
                NodeView::CallSite(cs) => {
                    if cs.is_recursive_edge() {
                        return false;
                    }
                    if !matches!(
                        cs.fnode().view(),
                        NodeView::Constant(_) | NodeView::Lambda(_)
                    ) && !walk(cs.fnode(), ctx, st)
                    {
                        return false;
                    }
                    for arg in cs.args.values() {
                        if let Some(a) = &arg.node
                            && !walk(a, ctx, st)
                        {
                            return false;
                        }
                    }
                    match cs.resolved_apply() {
                        // CR claude for eric: [perf/medium] The shared runner admits
                        // `Stateless(None)` builtins (`array::sort`, `str::parse`,
                        // `re::*`, `hbs::render`), and one instance across all elements
                        // cannot keep each element's last result, so a fire of any
                        // capture the callback reads runs the builtin again for every
                        // element. `array::map(groups, |g| (array::sort(g.members),
                        // g.id == cursor))` over 200 arrays of 2,000 takes 8.4 s for
                        // 240 cursor moves on the debug binary with GRAPHIX_PAR=off
                        // (1.3 s with the default parallel mode), against 0.3 s when
                        // the callback gets a graph per element.
                        // design/strict_fusion.md and the book's functions/recursion.md
                        // both say these builtins keep their last result while their
                        // own arguments stand stale. Either refuse the runner when the
                        // callback reads a capture and calls such a builtin on
                        // arguments that read none, or accept the recompute and correct
                        // the docs. Refusing costs about 3 KB an element again, and
                        // gains nothing for a cheap builtin: `re::is_match` over 2,000
                        // short strings is no slower on the runner. probe:
                        // design/review-2026-12-26/repro/c-collection-runner-reruns-cached.py
                        // The choice is D99 in cr-discuss.md. (c-collection-02)
                        Some(ApplyView::BuiltIn(name)) => {
                            if !matches!(ctx.builtin_effect(name), Effect::Stateless(_)) {
                                return false;
                            }
                            if let Some(start) = ctx.builtin_eq_arg(name)
                                && cs.args.iter().any(|(k, a)| {
                                    matches!(k, ArgKey::Positional(i) if *i >= start)
                                        && a.node
                                            .as_ref()
                                            .is_some_and(|n| n.typ().compares_refs(env))
                                })
                            {
                                return false;
                            }
                            true
                        }
                        Some(ApplyView::Lambda(g)) => {
                            if st.visited.insert(g.instance_id()) {
                                walk(g.body(), ctx, st)
                            } else {
                                true
                            }
                        }
                        None | Some(ApplyView::Opaque) => false,
                    }
                }
                NodeView::FusedKernel(k) => {
                    let f = k.facts();
                    if k.has_state() || f.raises || f.io || f.recurses {
                        return false;
                    }
                    k.feeders().iter().all(|c| walk(c, ctx, st))
                }
                NodeView::Select(_) => {
                    st.has_select = true;
                    children(n, st)
                }
                NodeView::Eq(o) => {
                    if compared_refs(env, o.lhs.typ(), o.rhs.typ()) {
                        return false;
                    }
                    children(n, st)
                }
                NodeView::Ne(o) => {
                    if compared_refs(env, o.lhs.typ(), o.rhs.typ()) {
                        return false;
                    }
                    children(n, st)
                }
                NodeView::Lt(_)
                | NodeView::Gt(_)
                | NodeView::Lte(_)
                | NodeView::Gte(_)
                | NodeView::Cmp(_)
                | NodeView::StringInterpolate(_)
                | NodeView::Map(_)
                | NodeView::MapRef(_)
                | NodeView::TypeCast(_) => children(n, st),
                NodeView::Qop(q) => !q.raises() && children(n, st),
                NodeView::Module(m) => !analysis::is_dynamic_module(m) && children(n, st),
                NodeView::ByRef(_)
                | NodeView::Deref(_)
                | NodeView::Lambda(_)
                | NodeView::MapQ(_)
                | NodeView::FoldQ(_)
                | NodeView::Connect(_)
                | NodeView::ConnectDeref(_)
                | NodeView::Catch(_)
                | NodeView::SeqGuard(_)
                | NodeView::SeqAbort(_)
                | NodeView::SeqMachine(_)
                | NodeView::SeqCapture(_)
                | NodeView::Sample(_)
                | NodeView::Any(_) => false,
                NodeView::Bind(_)
                | NodeView::Block(_)
                | NodeView::ExplicitParens(_)
                | NodeView::ForkControl(_)
                | NodeView::Never(_)
                | NodeView::Struct(_)
                | NodeView::StructWith(_)
                | NodeView::Tuple(_)
                | NodeView::Variant(_)
                | NodeView::Construct(_)
                | NodeView::Array(_)
                | NodeView::ListLit(_)
                | NodeView::StructRef(_)
                | NodeView::TupleRef(_)
                | NodeView::ArrayRef(_)
                | NodeView::ArraySlice(_)
                | NodeView::Ref(_)
                | NodeView::Add(_)
                | NodeView::Sub(_)
                | NodeView::Mul(_)
                | NodeView::Div(_)
                | NodeView::Mod(_)
                | NodeView::CheckedAdd(_)
                | NodeView::CheckedSub(_)
                | NodeView::CheckedMul(_)
                | NodeView::CheckedDiv(_)
                | NodeView::CheckedMod(_)
                | NodeView::And(_)
                | NodeView::Or(_)
                | NodeView::Not(_)
                | NodeView::Neg(_)
                | NodeView::Constant(_)
                | NodeView::TypeDef(_)
                | NodeView::Impl(_)
                | NodeView::Nop(_) => children(n, st),
            }
        })
    }
    let mut st = State { visited: LPooled::take(), has_select: false };
    if !walk(call, ctx, &mut st) {
        return None;
    }
    let mut refs = Refs::default();
    refs.bound.extend(slot_ids.iter().copied());
    call.refs(&mut refs);
    if refs.bound.iter().any(|&id| ctx.var_written(id)) {
        return None;
    }
    let own_binds: Box<[BindId]> = refs.bound.iter().copied().collect();
    let mut external_ids: LPooled<Vec<BindId>> = refs
        .refed
        .iter()
        .copied()
        .filter(|id| !refs.bound.contains(id) && *id != callback_id)
        .collect();
    external_ids.sort_unstable();
    external_ids.dedup();
    let external_ids: Box<[BindId]> = external_ids.drain(..).collect();
    Some((
        own_binds,
        PureInfo {
            has_select: st.has_select,
            external: ExternalDeps { ids: external_ids },
        },
    ))
}

/// Visit every `Select` inside a pure runner's call tree.
fn walk_selects(n: &mut Node, f: &mut impl FnMut(&mut Select)) {
    crate::stack::ensure_sufficient(|| {
        if let Some(p) = n.as_prune_mut() {
            return walk_selects(p.child_mut(), f);
        }
        if let Some(CallNode::Lowered(inner, _)) = n.downcast_mut::<CallNode>() {
            return walk_selects(inner, f);
        }
        if let Some(sel) = n.downcast_mut::<Select>() {
            f(sel);
        }
        if let Some(cs) = n.downcast_mut::<CallNode>().and_then(CallNode::call_mut)
            && let Some(apply) = cs.callee.apply_mut()
        {
            apply.for_each_body_mut(&mut |body| walk_selects(body, f));
        }
        n.for_each_child_mut(&mut |c| walk_selects(c, f));
    });
}

/// One reusable callback instance evaluated across elements in order (or per
/// worker chunk when forked).
#[derive(Debug)]
pub(super) struct PureRunner {
    acc_id: Option<BindId>,
    ids: ArgIds,
    pub(super) call: Node,
    own_binds: Box<[BindId]>,
    select_plan: Option<SelectPlan>,
    used: bool,
    charge: SlotCharge,
}

impl PureRunner {
    pub(super) fn try_from_map(
        slot: Slot,
        callback_id: BindId,
        ctx: &ExecCtx<'_>,
    ) -> std::result::Result<(Self, PureInfo), Slot> {
        let Some((own_binds, info)) =
            inspect_pure_call(&slot.call, callback_id, &slot.ids, ctx)
        else {
            return Err(slot);
        };
        let select_plan = (info.has_select && !info.external.ids.is_empty())
            .then(|| SelectPlan::build(&slot.call, &info.external.ids));
        Ok((
            Self {
                acc_id: None,
                ids: slot.ids,
                call: slot.call,
                own_binds,
                select_plan,
                used: false,
                charge: slot.charge,
            },
            info,
        ))
    }

    pub(super) fn try_from_fold(
        slot: FoldSlot,
        callback_id: BindId,
        ctx: &ExecCtx<'_>,
    ) -> std::result::Result<(Self, PureInfo), FoldSlot> {
        let mut all_ids: SmallVec<[BindId; 3]> = smallvec![slot.acc_id];
        all_ids.extend(slot.element_ids.iter().copied());
        let Some((own_binds, info)) =
            inspect_pure_call(&slot.call, callback_id, &all_ids, ctx)
        else {
            return Err(slot);
        };
        let select_plan = (info.has_select && !info.external.ids.is_empty())
            .then(|| SelectPlan::build(&slot.call, &info.external.ids));
        Ok((
            Self {
                acc_id: Some(slot.acc_id),
                ids: slot.element_ids,
                call: slot.call,
                own_binds,
                select_plan,
                used: false,
                charge: slot.charge,
            },
            info,
        ))
    }

    pub(super) fn always_mask(&self) -> DepMask {
        self.select_plan.as_ref().map(|p| p.always_mask.clone()).unwrap_or_default()
    }

    pub(super) fn record_live(&self, mask: &mut DepMask) {
        if let Some(plan) = &self.select_plan {
            plan.collect_live(&self.call, mask);
        }
    }

    fn is_retired(&self) -> bool {
        matches!(self.call.view(), NodeView::CallSite(site) if site.is_retired())
    }

    fn bound_def(&self) -> Option<&Value> {
        match self.call.view() {
            NodeView::CallSite(site) => site.bound_def(),
            _ => None,
        }
    }

    pub(super) fn clear_locals(&self, ctx: &mut ExecCtx<'_>) {
        for &id in &self.own_binds {
            ctx.event.variables.remove(&id);
            ctx.rt.store_remove(&id);
        }
    }

    pub(super) fn begin_pass(&mut self) {
        walk_selects(&mut self.call, &mut Select::set_arms_dormant);
    }

    fn reset(&mut self, ctx: &mut ExecCtx<'_>, has_select: bool) {
        self.clear_locals(ctx);
        if has_select {
            // Clear `selected` before `sleep` so `Select::sleep` does not
            // mark arms taken by earlier elements of this pass dormant.
            walk_selects(&mut self.call, &mut Select::reset_for_reuse);
        }
        self.call.sleep(ctx);
    }

    #[allow(clippy::too_many_arguments)]
    pub(super) fn eval(
        &mut self,
        ctx: &mut ExecCtx<'_>,
        acc: Option<TagValue>,
        args: Args,
        elem_tag: Tag,
        is_fresh: bool,
        standing: View,
        has_select: bool,
    ) -> TagValue {
        if self.used {
            self.reset(ctx, has_select);
        }
        self.used = true;
        // Local deliveries are private to this element's evaluation: clearing
        // event.root keeps store_fire from treating the runner's already-visited
        // boundaries as passed readers and queuing late fires into the next cycle.
        let saved_root = ctx.event.root.take();
        let saved_local = std::mem::replace(&mut ctx.event.local_only, true);
        if let (Some(acc_id), Some(acc_tv)) = (self.acc_id, acc) {
            let acc_deliver = if acc_tv.tag().triggers() {
                acc_tv
            } else if acc_tv.tag().is_bottom() {
                TagValue::tagged(Value::Null, Tag::STALE_BOTTOM.moved_if(true))
            } else {
                TagValue::tagged(acc_tv.value_cloned(), Tag::MOVED)
            };
            ctx.deliver(acc_id, acc_deliver, Notify::Walk);
        }
        let deliver_tag = if elem_tag.triggers() { elem_tag } else { Tag::MOVED };
        for (&id, value) in self.ids.iter().zip(args) {
            ctx.deliver(id, TagValue::tagged(value, deliver_tag), Notify::Walk);
        }
        let res = if is_fresh {
            ctx.enter_body(|ctx| self.call.update(ctx).clone())
        } else {
            ctx.under(standing, |ctx| self.call.update(ctx).clone())
        };
        ctx.event.local_only = saved_local;
        ctx.event.root = saved_root;
        res
    }

    fn refs(&self, refs: &mut Refs) {
        if let Some(acc) = self.acc_id {
            refs.bound.insert(acc);
        }
        refs.bound.extend(self.ids.iter().copied());
        self.call.refs(refs);
    }

    fn sleep(&mut self, ctx: &mut ExecCtx<'_>, has_select: bool) {
        if has_select {
            walk_selects(&mut self.call, &mut Select::set_arms_dormant);
        }
        self.call.sleep(ctx);
    }

    fn delete(&mut self, ctx: &mut ExecCtx<'_>) {
        self.charge.release(&ctx.control);
        self.call.delete(ctx);
        if let Some(acc) = &self.acc_id {
            ctx.rt.store_release(acc);
        }
        for id in self.ids.iter() {
            ctx.rt.store_release(id);
        }
    }
}

/// Random-access view of a collection's element arguments for chunked
/// parallel evaluation; O(1) zero-copy for `ValArray` and `IndexRange`,
/// materialized once only when a walked collection (`List`, `Map`) forks.
pub(super) enum SourceArgs<'a, C> {
    Direct(&'a C),
    Materialized(LPooled<Vec<Args>>),
}

impl<'a, C: MapCollection> SourceArgs<'a, C> {
    pub(super) fn of(source: &'a C) -> Self {
        if source.len() == 0 || source.get_args(0).is_some() {
            Self::Direct(source)
        } else {
            Self::Materialized(source.slot_args().collect())
        }
    }

    pub(super) fn get(&self, index: usize) -> Args {
        match self {
            Self::Direct(c) => c.get_args(index).expect("Direct requires O(1) get_args"),
            Self::Materialized(v) => v[index].clone(),
        }
    }
}

/// Strip a synthetic `Tag::MOVED` (injected solely to carry element values
/// across a shared runner) when no real input moved.
#[inline]
pub(super) fn normalize_pure_tag(raw: Tag, genuine_moved: bool) -> Tag {
    if raw.triggers() || genuine_moved {
        raw
    } else if raw.is_bottom() {
        Tag::STALE_BOTTOM
    } else {
        Tag::STALE
    }
}

/// Whether a pure runner's dynamic callback stayed unchanged, re-delivered the
/// same definition, or changed (including while paused or asleep, or retired).
#[derive(Clone, Copy, PartialEq, Eq)]
pub(super) enum CallbackState {
    Unchanged,
    SameDelivered { moved: bool },
    Changed,
}

pub(super) fn callback_state_of(
    ctx: &ExecCtx<'_>,
    prototype: &Node,
    retired: bool,
    bound_def: Option<&Value>,
    callback_id: BindId,
) -> CallbackState {
    if retired {
        return CallbackState::Changed;
    }
    if matches!(CallKind::slot(ctx, prototype), CallKind::Slot(Some(_))) {
        return CallbackState::Unchanged;
    }
    let Some(read) = read_var(ctx, &callback_id) else {
        return CallbackState::Changed;
    };
    let tv = read.production(ctx, &callback_id);
    if tv.tag().is_bottom() || bound_def != Some(&tv.value_cloned()) {
        return CallbackState::Changed;
    }
    match read {
        VarRead::Delivered(dtv) | VarRead::Late(dtv) => {
            CallbackState::SameDelivered { moved: dtv.tag().moved() }
        }
        VarRead::Standing(_) => CallbackState::Unchanged,
    }
}

pub(super) fn callback_state(
    ctx: &ExecCtx<'_>,
    prototype: &Node,
    runner: &PureRunner,
    callback_id: BindId,
) -> CallbackState {
    callback_state_of(
        ctx,
        prototype,
        runner.is_retired(),
        runner.bound_def(),
        callback_id,
    )
}

#[derive(Debug)]
pub(super) struct PureMap {
    pub(super) runners: SmallVec<[PureRunner; 1]>,
    pub(super) info: PureInfo,
    pub(super) live_mask: Option<DepMask>,
    pub(super) len: usize,
}

impl PureMap {
    pub(super) fn new(runner: PureRunner, info: PureInfo) -> Self {
        let live_mask = (info.has_select && !info.external.ids.is_empty())
            .then(|| DepMask::all(info.external.ids.len()));
        Self { runners: smallvec![runner], info, live_mask, len: 0 }
    }

    pub(super) fn ensure_runners(
        &mut self,
        ctx: &mut ExecCtx<'_>,
        count: usize,
        callback: &Callback,
        element_types: &[Type],
        prototype: &Node,
    ) {
        if self.runners.len() >= count {
            return;
        }
        let kind = CallKind::slot(ctx, prototype);
        let fv = match &kind {
            CallKind::Slot(Some(_)) => None,
            _ => self.runners[0].bound_def().cloned(),
        };
        let mut added = false;
        while self.runners.len() < count {
            if ctx.interrupted() {
                break;
            }
            let mut slot = Slot::new(ctx, callback, element_types, kind.clone());
            slot.charge.prepare_bind(&ctx.control, &slot.call, false);
            prebind_slot(&mut slot.call, ctx, fv.clone());
            slot.charge.settle(&ctx.control, &slot.call);
            match PureRunner::try_from_map(slot, callback.id, ctx) {
                Ok((runner, _)) => {
                    self.runners.push(runner);
                    added = true;
                }
                Err(mut slot) => {
                    slot.delete(ctx);
                    break;
                }
            }
        }
        if added {
            ctx.apply_deferred();
        }
    }

    fn delete(&mut self, ctx: &mut ExecCtx<'_>) {
        for r in self.runners.iter_mut() {
            r.delete(ctx);
        }
    }

    fn sleep(&mut self, ctx: &mut ExecCtx<'_>) {
        let has_select = self.info.has_select;
        for r in self.runners.iter_mut() {
            r.sleep(ctx, has_select);
        }
    }

    fn refs(&self, refs: &mut Refs) {
        for r in self.runners.iter() {
            r.refs(refs);
        }
    }
}

#[derive(Debug)]
pub(super) enum MapSlots {
    Empty,
    PerElement(LPooled<Vec<Slot>>),
    Pure(PureMap),
}

impl MapSlots {
    pub(super) fn is_empty(&self) -> bool {
        matches!(self, Self::Empty)
    }

    pub(super) fn len(&self) -> usize {
        match self {
            Self::Empty => 0,
            Self::PerElement(slots) => slots.len(),
            Self::Pure(pure) => pure.len,
        }
    }

    pub(super) fn sleep(&mut self, ctx: &mut ExecCtx<'_>) {
        match self {
            Self::Empty => (),
            Self::PerElement(slots) => {
                for slot in slots.iter_mut() {
                    slot.call.sleep(ctx);
                }
            }
            Self::Pure(pure) => pure.sleep(ctx),
        }
    }

    pub(super) fn delete(&mut self, ctx: &mut ExecCtx<'_>) {
        match self {
            Self::Empty => (),
            Self::PerElement(slots) => {
                for slot in slots.iter_mut() {
                    slot.delete(ctx);
                }
            }
            Self::Pure(pure) => pure.delete(ctx),
        }
    }

    pub(super) fn refs(&self, refs: &mut Refs) {
        match self {
            Self::Empty => (),
            Self::PerElement(slots) => {
                for slot in slots.iter() {
                    refs.bound.extend(slot.ids.iter().copied());
                    slot.call.refs(refs);
                }
            }
            Self::Pure(pure) => pure.refs(refs),
        }
    }
}

#[derive(Debug)]
pub(super) struct PureFold {
    pub(super) runner: PureRunner,
    pub(super) info: PureInfo,
    pub(super) live_mask: Option<DepMask>,
    pub(super) len: usize,
}

impl PureFold {
    pub(super) fn new(runner: PureRunner, info: PureInfo) -> Self {
        let live_mask = (info.has_select && !info.external.ids.is_empty())
            .then(|| DepMask::all(info.external.ids.len()));
        Self { runner, info, live_mask, len: 0 }
    }
}

#[derive(Debug)]
pub(super) enum FoldSlots {
    Empty,
    PerElement(LPooled<Vec<FoldSlot>>),
    Pure(PureFold),
}

impl FoldSlots {
    pub(super) fn is_empty(&self) -> bool {
        matches!(self, Self::Empty)
    }

    pub(super) fn len(&self) -> usize {
        match self {
            Self::Empty => 0,
            Self::PerElement(slots) => slots.len(),
            Self::Pure(pure) => pure.len,
        }
    }

    pub(super) fn sleep(&mut self, ctx: &mut ExecCtx<'_>) {
        match self {
            Self::Empty => (),
            Self::PerElement(slots) => {
                for slot in slots.iter_mut() {
                    slot.call.sleep(ctx);
                }
            }
            Self::Pure(pure) => pure.runner.sleep(ctx, pure.info.has_select),
        }
    }

    pub(super) fn delete(&mut self, ctx: &mut ExecCtx<'_>) {
        match self {
            Self::Empty => (),
            Self::PerElement(slots) => {
                for slot in slots.iter_mut() {
                    slot.delete(ctx);
                }
            }
            Self::Pure(pure) => pure.runner.delete(ctx),
        }
    }

    pub(super) fn refs(&self, refs: &mut Refs) {
        match self {
            Self::Empty => (),
            Self::PerElement(slots) => {
                for slot in slots.iter() {
                    refs.bound.insert(slot.acc_id);
                    refs.bound.extend(slot.element_ids.iter().copied());
                    slot.call.refs(refs);
                }
            }
            Self::Pure(pure) => pure.runner.refs(refs),
        }
    }
}
