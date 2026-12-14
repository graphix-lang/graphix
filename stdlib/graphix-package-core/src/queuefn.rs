use anyhow::{Result, bail};
use arcstr::ArcStr;
use compact_str::{CompactString, format_compact};
use graphix_compiler::{
    Apply, BindId, BindMode, BuiltIn, CompileCtx, Effect, ExecCtx, Gc, InitFn, LambdaId,
    Node, Notify, Refs, Scope, Tag, TagValue, TagView, View, WriteTarget,
    env::Env,
    expr::{Arg, ArgKind, ExprId, StructurePattern, WrittenAt},
    image::{self, ImageBuf},
    node::{genn, lambda::LambdaDef},
    typ::{FnType, Type},
};
use netidx::subscriber::Value;
use netidx_core::pack::{Pack, PackError};
use parking_lot::Mutex;
use poolshark::local::LPooled;
use smallvec::SmallVec;
use std::{collections::VecDeque, fmt::Debug, sync::Arc as SArc};
use triomphe::Arc;

use crate::{Resident, bottom_of, seam_tick, seam_value};

use serde_derive::{Deserialize, Serialize};

netidx_core::atomic_id!(SiteId);

#[derive(Debug)]
struct QueueEntry {
    /// the call site that queued it
    site: SiteId,
    /// The (BindId, Value) pairs for the args that fired in the originating
    /// cycle; on dispatch only these are written, so pred sees only the
    /// args that actually updated.
    updates: LPooled<Vec<(BindId, Value)>>,
    /// A credit is spent on it: it waits only for its site's release in
    /// flight to land.
    paid: bool,
    /// When returned from `in_flight` during the release's own cycle, the
    /// cycle on which the original `set_var` is due to land. If the site
    /// wakes on that exact cycle with the write landing, this entry has
    /// already landed and is dropped rather than re-sent.
    land_cycle: Option<u64>,
}

#[derive(Debug)]
struct InFlight {
    entry: QueueEntry,
    sent_cycle: u64,
}

#[derive(Debug, Default)]
struct QueueState {
    queue: VecDeque<QueueEntry>,
    /// The sites asleep: their calls keep their place and none is released
    /// until the site wakes.
    asleep: SmallVec<[SiteId; 2]>,
    /// Releases sent with `set_var` that have not landed yet. A site releases
    /// one call a cycle, since writes to its argument bindings made in one
    /// cycle land together and would merge two calls into one.
    in_flight: SmallVec<[InFlight; 2]>,
    pop_count: i64,
    /// The writable `#count` reference's cell and where a write through it
    /// lands (None while its place has no address), or None if not provided.
    count_ref: Option<(BindId, Option<WriteTarget>)>,
    /// Last value written through `count_ref` to avoid redundant writes.
    last_written_depth: i64,
}

impl QueueState {
    fn new() -> Self {
        Self::with(1, None, 0)
    }

    fn with(
        pop_count: i64,
        count_ref: Option<(BindId, Option<WriteTarget>)>,
        last_written_depth: i64,
    ) -> Self {
        Self {
            queue: VecDeque::new(),
            asleep: SmallVec::new(),
            in_flight: SmallVec::new(),
            pop_count,
            count_ref,
            last_written_depth,
        }
    }

    fn depth(&self) -> i64 {
        self.queue.len() as i64
    }

    fn has_in_flight(&self, site: SiteId) -> bool {
        self.in_flight.iter().any(|f| f.entry.site == site)
    }

    fn launch(
        &mut self,
        mut entry: QueueEntry,
        cycle: u64,
    ) -> LPooled<Vec<(BindId, Value)>> {
        entry.paid = true;
        entry.land_cycle = None;
        let mut updates: LPooled<Vec<(BindId, Value)>> = LPooled::take();
        updates.extend(entry.updates.iter().cloned());
        self.in_flight.push(InFlight { entry, sent_cycle: cycle });
        updates
    }

    /// A trigger's fire: the oldest unpaid call of a site awake, released
    /// now unless its site has a release in flight, when it is paid and
    /// waits; with none, a banked credit.
    fn trigger(&mut self, cycle: u64) -> Option<LPooled<Vec<(BindId, Value)>>> {
        let asleep = &self.asleep;
        let Some(i) =
            self.queue.iter().position(|e| !e.paid && !asleep.contains(&e.site))
        else {
            self.pop_count += 1;
            return None;
        };
        let site = self.queue[i].site;
        if self.has_in_flight(site) {
            self.queue[i].paid = true;
            return None;
        }
        let entry = self.queue.remove(i)?;
        Some(self.launch(entry, cycle))
    }

    /// `site` sleeps: keep its place in the queue, returning any release in
    /// flight back to the front, paid, so it is not lost while asleep.
    fn sleep_site(&mut self, site: SiteId, cycle: u64) {
        if !self.asleep.contains(&site) {
            self.asleep.push(site);
        }
        if let Some(i) = self.in_flight.iter().position(|f| f.entry.site == site) {
            let mut inf = self.in_flight.swap_remove(i);
            inf.entry.paid = true;
            inf.entry.land_cycle =
                (inf.sent_cycle == cycle).then_some(inf.sent_cycle + 1);
            self.queue.push_front(inf.entry);
        }
    }

    /// `site` wakes: drop a returned entry whose `set_var` landed on this
    /// very cycle, and spend banked credits on its unpaid calls, oldest
    /// first. True if it slept.
    fn wake(&mut self, site: SiteId, landed: bool, cycle: u64) -> bool {
        let Some(i) = self.asleep.iter().position(|s| *s == site) else {
            return false;
        };
        self.asleep.swap_remove(i);
        if let Some(pos) =
            self.queue.iter().position(|e| e.site == site && e.land_cycle.is_some())
        {
            if landed && self.queue[pos].land_cycle == Some(cycle) {
                self.queue.remove(pos);
            } else {
                self.queue[pos].land_cycle = None;
            }
        }
        for e in self.queue.iter_mut().filter(|e| e.site == site && !e.paid) {
            if self.pop_count == 0 {
                break;
            }
            self.pop_count -= 1;
            e.paid = true;
        }
        true
    }

    fn landed(&mut self, site: SiteId) {
        self.in_flight.retain(|f| f.entry.site != site)
    }

    /// The oldest paid call of `site`, unless a release is in flight.
    fn release(
        &mut self,
        site: SiteId,
        cycle: u64,
    ) -> Option<LPooled<Vec<(BindId, Value)>>> {
        if self.has_in_flight(site) {
            return None;
        }
        let i = self.queue.iter().position(|e| e.site == site && e.paid)?;
        let entry = self.queue.remove(i)?;
        Some(self.launch(entry, cycle))
    }

    /// Forget `site`: its calls, its sleep and its release in flight.
    fn drop_site(&mut self, site: SiteId) {
        self.queue.retain(|e| e.site != site);
        self.asleep.retain(|s| *s != site);
        self.landed(site);
    }

    /// The `#count` write the depth needs, if it changed.
    fn count_write(&mut self) -> Option<(BindId, i64)> {
        let bid = self.count_ref.as_ref()?.0;
        let depth = self.depth();
        (depth != self.last_written_depth).then(|| {
            self.last_written_depth = depth;
            (bid, depth)
        })
    }
}

fn write_count(ctx: &mut ExecCtx<'_>, w: Option<(BindId, i64)>) {
    if let Some((r, depth)) = w {
        let v = Value::I64(depth);
        match ctx.write_target(r) {
            Some(WriteTarget::Place(root, path)) => ctx.rt.patch_level(root, path, v),
            Some(WriteTarget::Bind(target)) => ctx.rt.set_level(target, v),
            None => (),
        }
    }
}

fn release(ctx: &mut ExecCtx<'_>, e: Option<LPooled<Vec<(BindId, Value)>>>) {
    if let Some(mut updates) = e {
        for (bid, v) in updates.drain(..) {
            ctx.rt.set_var(bid, v);
        }
    }
}

type StateRef = Arc<Mutex<QueueState>>;

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum ArgState {
    /// Never written to the site's binding and not pending in a queued or
    /// in-flight call.
    Unset,
    /// A fired value is queued or in flight; wait for it to land rather than
    /// seeding the binding from the standing input.
    Queued,
    /// The site's binding holds a value.
    Present,
}

/// Per-call-site Apply impl for the wrapper lambda. Each invocation of the
/// wrapper at a user call site goes through this. Push/pop coordination is
/// done via `state` shared with the owning `QueueFn` node.
#[derive(Debug)]
struct WrapperApply {
    site: SiteId,
    state: StateRef,
    /// The call of `f`, through the queuefn's binding of it, over one
    /// binding per argument of this site's (`from[i]` feeds the `i`th).
    call: genn::Callback,
    arg_state: SmallVec<[ArgState; 4]>,
    typ: Gc<FnType>,
    out: Resident,
}

impl Apply for WrapperApply {
    fn image_encode(&self, buf: &mut ImageBuf) -> Result<(), PackError> {
        // the wrapper lambda is a runtime definition, built once a cycle ran
        let _ = buf;
        Err(PackError::Application(image::NOT_QUIESCENT))
    }

    fn update(&mut self, ctx: &mut ExecCtx<'_>, from: &mut [Node]) -> &TagValue {
        // a site's paid calls are released one a cycle, each once the one
        // before lands; at a wake the credit banked while it slept pays its
        // calls, and a call it makes meanwhile queues behind them
        let cycle = ctx.rt.cycle();
        let mut landed = false;
        for (i, b) in self.call.args().iter().enumerate() {
            if ctx.event.variables.contains_key(b) {
                landed = true;
                self.arg_state[i] = ArgState::Present;
            }
        }
        let (released, count_write) = {
            let mut s = self.state.lock();
            let woke = s.wake(self.site, landed, cycle);
            if !woke && landed {
                s.landed(self.site);
            }
            let e = (woke || landed).then(|| s.release(self.site, cycle)).flatten();
            (e, s.count_write())
        };
        write_count(ctx, count_write);
        release(ctx, released);
        let mut delta: LPooled<Vec<(usize, BindId, Value)>> = LPooled::take();
        let mut standing: LPooled<Vec<(usize, BindId, TagValue)>> = LPooled::take();
        let mut tags: LPooled<Vec<Tag>> = LPooled::take();
        for (i, n) in from.iter_mut().enumerate() {
            let tv = n.update(ctx);
            let tag = tv.tag();
            tags.push(tag);
            if let Some(&bid) = self.call.args().get(i) {
                if let Some(v) = seam_tick(tv) {
                    delta.push((i, bid, v.value_cloned()));
                } else if let Some(v) = seam_value(tv) {
                    standing.push((i, bid, TagValue::tagged(v.value_cloned(), tag)));
                }
            }
        }
        // a call with a bottom argument is neither queued nor dispatched;
        // an answer to a call queued earlier still delivers
        let bottom = bottom_of(tags.drain(..));
        if bottom.is_some() {
            delta.clear();
        }
        if !standing.is_empty() {
            let has_pending = {
                let s = self.state.lock();
                s.has_in_flight(self.site) || s.queue.iter().any(|e| e.site == self.site)
            };
            for (i, bid, tv) in standing.drain(..) {
                if ctx.event.variables.contains_key(&bid) {
                    continue;
                }
                match self.arg_state[i] {
                    ArgState::Unset => {
                        ctx.stand(bid, TagValue::tagged(tv.value_cloned(), Tag::MOVED));
                        self.arg_state[i] = ArgState::Present;
                    }
                    ArgState::Present if tv.tag().moved() && !has_pending => {
                        ctx.stand(bid, tv);
                    }
                    ArgState::Queued | ArgState::Present => (),
                }
            }
        }
        if !delta.is_empty() {
            let mut updates: LPooled<Vec<(BindId, Value)>> = LPooled::take();
            let mut indices: LPooled<Vec<usize>> = LPooled::take();
            for (i, bid, v) in delta.drain(..) {
                indices.push(i);
                updates.push((bid, v));
            }
            let mut s = self.state.lock();
            let paid = s.pop_count > 0;
            if paid {
                s.pop_count -= 1;
            }
            if paid && !s.has_in_flight(self.site) {
                // a release landing in these binds this cycle goes first, and
                // this call lands next cycle
                if landed {
                    let entry = QueueEntry {
                        site: self.site,
                        updates,
                        paid: true,
                        land_cycle: None,
                    };
                    let to_send = s.launch(entry, cycle);
                    drop(s);
                    for i in indices.drain(..) {
                        if self.arg_state[i] == ArgState::Unset {
                            self.arg_state[i] = ArgState::Queued;
                        }
                    }
                    release(ctx, Some(to_send));
                } else {
                    drop(s);
                    for i in indices.drain(..) {
                        self.arg_state[i] = ArgState::Present;
                    }
                    for (bid, v) in updates.drain(..) {
                        ctx.deliver(bid, TagValue::fired(v), Notify::Walk);
                    }
                }
            } else {
                for i in indices.drain(..) {
                    if self.arg_state[i] == ArgState::Unset {
                        self.arg_state[i] = ArgState::Queued;
                    }
                }
                s.queue.push_back(QueueEntry {
                    site: self.site,
                    updates,
                    paid,
                    land_cycle: None,
                });
                let w = s.count_write();
                drop(s);
                write_count(ctx, w);
            }
        }
        let tv = self.call.update(ctx);
        let tag = tv.tag();
        match tv.view() {
            TagView::Fired(v) => self.out.set(TagValue::fired(v.value_cloned())),
            _ if bottom.is_some() => self.out.ride_or(bottom),
            TagView::Stale(v) if v.tag().moved() => {
                self.out.set(TagValue::tagged(v.value_cloned(), Tag::MOVED))
            }
            TagView::Stale(v) if self.out.is_bottom() => {
                self.out.set(TagValue::stale(v.value_cloned()))
            }
            TagView::Stale(_) => self.out.ride(),
            // the wrapped call's bottom is the wrapper's
            TagView::FreshBottom | TagView::StaleBottom => self.out.set_bottom_as(tag),
        }
    }

    fn typecheck0(&mut self, ctx: &mut CompileCtx, _from: &mut [Node]) -> Result<()> {
        self.call.typecheck0(ctx)
    }

    fn typ(&self) -> Gc<FnType> {
        self.typ.clone()
    }

    fn refs(&self, refs: &mut Refs) {
        self.call.refs(refs)
    }

    /// The site's queued calls go with it, and so do its bindings.
    fn delete(&mut self, ctx: &mut ExecCtx<'_>) {
        self.call.delete(ctx);
        self.forget(ctx);
    }

    /// A pause: the site's calls keep their place, released once it wakes.
    fn sleep(&mut self, ctx: &mut ExecCtx<'_>) {
        self.call.sleep(ctx);
        let count_write = {
            let mut s = self.state.lock();
            s.sleep_site(self.site, ctx.rt.cycle());
            s.count_write()
        };
        write_count(ctx, count_write);
    }

    /// Born again, the site makes its calls afresh.
    fn reborn(&mut self, ctx: &mut ExecCtx<'_>) {
        self.forget(ctx);
        for &id in self.call.args() {
            ctx.rt.store_release(&id);
            ctx.stand(
                id,
                TagValue::tagged(Value::Null, Tag::STALE_BOTTOM.moved_if(true)),
            );
        }
        self.arg_state.fill(ArgState::Unset);
        self.out.clear();
    }
}

impl WrapperApply {
    fn forget(&mut self, ctx: &mut ExecCtx<'_>) {
        let count_write = {
            let mut s = self.state.lock();
            s.drop_site(self.site);
            s.count_write()
        };
        write_count(ctx, count_write);
    }
}

/// The `queuefn` builtin. Constructs a wrapper LambdaDef the first time `f`
/// is known, emits it as the call site's value, and on `#clock` updates
/// pops queued invocations.
#[derive(Debug)]
pub(crate) struct QueueFn {
    state: StateRef,
    /// BindId holding the most recent value of `f`. The wrapper LambdaDef's
    /// preds reference this so they always call the current `f`.
    fid: BindId,
    /// Resolved fn type of `f`. Filled in during the CallSite typecheck
    /// phase.
    ftyp: Option<Gc<FnType>>,
    /// The wrapped LambdaDef value, emitted as the queuefn call site's
    /// output. Built lazily once `ftyp` and `f`'s value are known.
    lambda: Option<Value>,
    count_cell: Option<BindId>,
    top_id: ExprId,
    scope: Scope,
    out: TagValue,
}

impl BuiltIn for QueueFn {
    fn image_decode(
        ctx: &mut ExecCtx<'_>,
        from: &[Node],
        buf: &mut &[u8],
    ) -> Result<Box<dyn Apply>, PackError> {
        if from.len() != crate::sig::core_queuefn::ARITY {
            return Err(PackError::InvalidFormat);
        }
        let pop_count = i64::decode(buf)?;
        let count_cell = Option::<BindId>::decode(buf)?;
        let count_ref = count_cell.map(|c| (c, ctx.write_target(c)));
        let last_written_depth = i64::decode(buf)?;
        let fid = BindId::decode(buf)?;
        let top_id = ExprId::decode(buf)?;
        let ftyp = Option::<FnType>::decode(buf)?.map(Gc::new);
        let scope = image::scope_decode(buf)?;
        ctx.record_ref(fid, top_id);
        if let Some(c) = count_cell {
            ctx.record_ref(c, top_id);
        }
        let state = Arc::new(Mutex::new(QueueState::with(
            pop_count,
            count_ref,
            last_written_depth,
        )));
        Ok(Box::new(Self::with(state, fid, ftyp, count_cell, top_id, scope)))
    }

    const EFFECT: Effect = Effect::Async;
    const NAME: &str = crate::sig::core_queuefn::NAME;
    const ORDERED: bool = true;

    fn init<'a, 'b, 'c, 'd>(
        ctx: &'a mut CompileCtx,
        _typ: &'a FnType,
        resolved: Option<&'d FnType>,
        scope: &'b Scope,
        from: &'c [Node],
        top_id: ExprId,
    ) -> Result<Box<dyn Apply>> {
        use crate::sig::core_queuefn::{ARITY, index as a};
        if from.len() != ARITY {
            bail!("queuefn: expected three arguments (#count, #clock, f)")
        }
        let fid = BindId::new();
        ctx.record_ref(fid, top_id);
        let ftyp = resolved.and_then(|r| extract_fn_arg_type(&ctx.env, r, a::f));
        let state = Arc::new(Mutex::new(QueueState::new()));
        Ok(Box::new(Self::with(state, fid, ftyp, None, top_id, scope.clone())))
    }
}

impl QueueFn {
    fn with(
        state: StateRef,
        fid: BindId,
        ftyp: Option<Gc<FnType>>,
        count_cell: Option<BindId>,
        top_id: ExprId,
        scope: Scope,
    ) -> Self {
        Self {
            state,
            fid,
            ftyp,
            lambda: None,
            count_cell,
            top_id,
            scope,
            out: TagValue::phantom(),
        }
    }

    fn set_count_cell(&mut self, ctx: &mut ExecCtx<'_>, next: Option<BindId>) {
        if self.count_cell == next {
            return;
        }
        if let Some(old) = self.count_cell.take() {
            ctx.unref_var(old, self.top_id);
        }
        if let Some(cell) = next {
            ctx.ref_var(cell, self.top_id);
            self.count_cell = Some(cell);
        }
    }

    fn build_lambda(&mut self, ctx: &mut ExecCtx<'_>) -> Result<Value> {
        let ftyp = self
            .ftyp
            .clone()
            .ok_or_else(|| anyhow::anyhow!("queuefn: fn type not resolved"))?;
        let id = LambdaId::new();
        let argspec: Arc<[Arg]> = ftyp
            .args
            .iter()
            .enumerate()
            .map(|(i, a)| {
                let name: ArcStr = match a.label() {
                    Some(n) => n.clone(),
                    None => format_compact!("a{i}").as_str().into(),
                };
                Arg {
                    comments: Default::default(),
                    kind: match a.is_labeled() {
                        true => ArgKind::Labeled,
                        false => ArgKind::Positional,
                    },
                    pattern: StructurePattern::Bind(name.into()),
                    constraint: Some(a.typ.clone()),
                    pos: WrittenAt::NOWHERE,
                }
            })
            .collect::<Vec<_>>()
            .into();
        let lambda_typ = ftyp.clone();
        let state = self.state.clone();
        let fid = self.fid;
        let init: InitFn = SArc::new(
            move |scope: &Scope,
                  ctx: &mut CompileCtx,
                  args: &mut [Node],
                  _mode: BindMode<'_>,
                  tid: ExprId| {
                build_wrapper_apply(
                    scope,
                    ctx,
                    args,
                    state.clone(),
                    fid,
                    lambda_typ.clone(),
                    tid,
                )
            },
        );
        let def = LambdaDef::runtime(
            id,
            ctx.env.lexical(),
            self.scope.clone(),
            argspec,
            ftyp,
            init,
            self.top_id,
            graphix_compiler::typ::tvar::Level::Def { depth: 1, owner: id },
        );
        Ok(ctx.wrap_lambda(def))
    }

    fn maybe_write_count(&mut self, ctx: &mut ExecCtx<'_>) {
        let w = self.state.lock().count_write();
        write_count(ctx, w);
    }
}

impl Apply for QueueFn {
    fn image_encode(&self, buf: &mut ImageBuf) -> Result<(), PackError> {
        let s = self.state.lock();
        // the wrapper lambda and queued or in-flight invocations exist only once a cycle ran
        if self.lambda.is_some() || !s.queue.is_empty() || !s.in_flight.is_empty() {
            return Err(PackError::Application(image::NOT_QUIESCENT));
        }
        s.pop_count.encode(buf)?;
        s.count_ref.as_ref().map(|(c, _)| *c).encode(buf)?;
        s.last_written_depth.encode(buf)?;
        self.fid.encode(buf)?;
        self.top_id.encode(buf)?;
        self.ftyp.as_deref().cloned().encode(buf)?;
        image::scope_encode(&self.scope, buf)
    }

    fn update(&mut self, ctx: &mut ExecCtx<'_>, from: &mut [Node]) -> &TagValue {
        use crate::sig::core_queuefn::index as a;
        let count_tv = from[a::count].update(ctx);
        let next_cell = seam_value(count_tv)
            .and_then(|tv| tv.with_value(graphix_compiler::reference::cell));
        self.set_count_cell(ctx, next_cell);
        // XCR gemini for gemini: [bug/high] `QueueFn::update` polls
        // `ExecCtx::write_target` on `#count`'s reference cell to detect when a
        // moving place reference changes target (`s.count_ref != new_ref`), but
        // never subscribes `QueueFn` as a reader of that cell via
        // `ExecCtx::ref_var`. When `#count` holds a moving place reference whose
        // argument expression does not re-fire on move (e.g. `once(&mut
        // counts[idx])`), moving `idx` marks readers of the cell but leaves
        // `QueueFn`'s `Prune` boundary unmarked, so walk pruning skips
        // `QueueFn::update`, leaves the new target slot stale, and panics under
        // `GRAPHIX_PRUNE=audit`. Subscribe to the active `#count` cell via
        // `ExecCtx::ref_var` on bind/change and in `QueueFn::image_decode`,
        // unsubscribe via `ExecCtx::unref_var` on change/clear and in
        // `QueueFn::delete`, and report it in `QueueFn::refs`. probe:
        // design/review-2026-12-12/repro/x-prune-queuefn-moving-count-ref.gx
        // (x-prune-03)
        // 2026-12-13 gemini: Subscribed QueueFn to active #count place reference
        // cell via ref_var/unref_var, image_decode record_ref, refs(), and
        // delete(); pinned in
        // lang::cr_w2c::x_prune_03_queuefn_tracks_moving_count_ref.
        let new_ref = next_cell.map(|c| (c, ctx.write_target(c)));
        {
            let mut s = self.state.lock();
            if s.count_ref != new_ref {
                // a reference that arrives or moves is told the depth
                s.count_ref = new_ref;
                s.last_written_depth = -1;
            }
        }
        let mut new_lambda: Option<Value> = None;
        let f_tv = from[a::f].update(ctx);
        let f_tag = f_tv.tag();
        if let Some(tv) = seam_value(f_tv) {
            let v = tv.value_cloned();
            // A lazily-built instance never saw typecheck1; the runtime
            // `f` value carries the LambdaDef to derive the type from.
            if self.ftyp.is_none() {
                if let Some(def) = v.downcast_ref::<LambdaDef>() {
                    self.ftyp = Some(Gc::new(def.typ.reset_tvars()));
                }
            }
            ctx.deliver(self.fid, TagValue::tagged(v, f_tag), Notify::Walk);
            if self.lambda.is_none() {
                match self.build_lambda(ctx) {
                    Ok(lv) => {
                        self.lambda = Some(lv.clone());
                        new_lambda = Some(lv);
                    }
                    Err(e) => {
                        log::error!(
                            target: graphix_compiler::FAILURE_TARGET,
                            "queuefn: {e:#}"
                        );
                        return self.out.ride();
                    }
                }
            }
        }
        // a fire born with the queuefn is no credit
        let trigger_fired =
            seam_tick(from[a::clock].update(ctx)).is_some() && !ctx.event.born();
        if trigger_fired {
            let popped = self.state.lock().trigger(ctx.rt.cycle());
            release(ctx, popped);
        }
        self.maybe_write_count(ctx);
        // XCR gemini for gemini: [bug/high] `QueueFn::update` unconditionally emits
        // `TagValue::fired(v)` whenever `new_lambda` is built on first evaluation, even
        // in a late-entered `select` arm (`!ctx.event.born()`) where `from[a::f]` is
        // stale and no input fired. This violates `design/bind_driven_bodies.md`:
        // entering the arm fires both `qf` and downstream calls `qf(x)` with no fired
        // inputs. In addition, `WrapperApply::update` passes `Tag::MOVED` standing
        // arguments directly to `ExecCtx::stand` whenever `arg_state` is
        // `ArgState::Present`, overwriting the wrapper's live argument binding while
        // earlier calls remain queued. Emit `new_lambda` with a tag derived from
        // `ctx.event.born()` and `from[a::f]`'s tag (stale on quiet late entry), and
        // avoid bypassing pending queued calls on `Tag::MOVED` in
        // `WrapperApply::update`. probe:
        // design/review-2026-12-12/repro/x-sleep-wake-queuefn-late-arm-and-moved.gx
        // (x-sleep-wake-09)
        // 2026-12-13 gemini: Derived new_lambda emission tag from ctx.event.born() and
        // f's tag in QueueFn::update (quiet on late arm entry) and guarded
        // WrapperApply::update MOVED standing updates against pending queued calls;
        // pinned in lang::cr_w2c::x_sleep_wake_09_queuefn_late_arm_quiet.
        if ctx.event.view == View::Birth {
            match &self.lambda {
                Some(v) if !f_tag.is_bottom() => self.out.set(TagValue::fired(v.clone())),
                _ => self.out.ride(),
            }
        } else if ctx.event.born() {
            match &self.lambda {
                Some(v) if !f_tag.is_bottom() => {
                    let tag = if f_tag.triggers() { Tag::FIRED } else { f_tag };
                    self.out.set(TagValue::tagged(v.clone(), tag))
                }
                _ => self.out.ride(),
            }
        } else if let Some(v) = new_lambda {
            let tag = if f_tag.triggers() { Tag::FIRED } else { f_tag };
            self.out.set(TagValue::tagged(v, tag))
        } else {
            self.out.ride()
        }
    }

    fn typecheck1(
        &mut self,
        ctx: &mut CompileCtx,
        _from: &mut [Node],
        resolved: &FnType,
    ) -> Result<()> {
        let Some(ft) =
            extract_fn_arg_type(&ctx.env, resolved, crate::sig::core_queuefn::index::f)
        else {
            bail!("queuefn: third argument must be a function")
        };
        self.ftyp = Some(ft);
        Ok(())
    }

    fn refs(&self, refs: &mut Refs) {
        if let Some(c) = self.count_cell {
            refs.read(c);
        }
    }

    fn delete(&mut self, ctx: &mut ExecCtx<'_>) {
        ctx.release_var(self.fid, self.top_id);
        if let Some(c) = self.count_cell.take() {
            ctx.unref_var(c, self.top_id);
        }
        if let Some(def) =
            self.lambda.as_ref().and_then(|l| l.downcast_ref::<LambdaDef>())
        {
            ctx.lambda_defs.remove(&def.id);
        }
    }

    /// A pause: the queued calls and the credit stay.
    fn sleep(&mut self, _ctx: &mut ExecCtx<'_>) {}

    fn reborn(&mut self, ctx: &mut ExecCtx<'_>) {
        let w = {
            let mut s = self.state.lock();
            s.queue.clear();
            s.asleep.clear();
            s.in_flight.clear();
            s.pop_count = 1;
            s.count_write()
        };
        write_count(ctx, w);
    }
}

fn build_wrapper_apply(
    scope: &Scope,
    ctx: &mut CompileCtx,
    _args: &mut [Node],
    state: StateRef,
    fid: BindId,
    ftyp: Gc<FnType>,
    tid: ExprId,
) -> Result<Box<dyn Apply>> {
    let scope = scope.append(&format_compact!("qfn{}", LambdaId::new().inner()));
    let names: LPooled<Vec<CompactString>> =
        (0..ftyp.args.len()).map(|i| format_compact!("qa{i}")).collect();
    let names: LPooled<Vec<&str>> = names.iter().map(|n| n.as_str()).collect();
    let call = genn::Callback::through(ctx, &scope, &ftyp, &names, fid, tid)?;
    let arg_state = SmallVec::from_elem(ArgState::Unset, ftyp.args.len());
    Ok(Box::new(WrapperApply {
        site: SiteId::new(),
        state,
        call,
        arg_state,
        typ: ftyp,
        out: Resident::phantom(),
    }))
}

/// The function type `ft.args[idx]` holds, through bindings and type
/// references: the signature's `Function` bound promises one.
fn extract_fn_arg_type(env: &Env, ft: &FnType, idx: usize) -> Option<Gc<FnType>> {
    let mut typ = ft.args.get(idx)?.typ.with_deref(|t| t.cloned())?;
    loop {
        typ = match &typ {
            Type::Fn(ft) => return Some(ft.clone()),
            Type::Ref(_) => typ.lookup_ref(env).ok()?.with_deref(|t| t.cloned())?,
            _ => return None,
        }
    }
}

#[cfg(test)]
mod test {
    use crate::{run, testing::prints};

    run!(
        queuefn_release_kept_across_sleep_in_release_cycle,
        r#"{
            let c = 0;
            c <- select c { n if n < 10 => n + 1, _ => never() };
            let trig: Any = select c { 2 => null, 7 => null, _ => never() };
            let calls = "";
            let q = queuefn(#clock: trig, |x: i64| -> i64 {
                calls <- x ~ "[calls][x],";
                x
            });
            let mode = uniq(select c { n if n < 2 => `On, n if n < 5 => `Off, _ => `On });
            let x = select c { 0 => 10, 1 => 11, 5 => 15, _ => never() };
            let _ = select mode { `On => q(x), `Off => never() };
            select c { 10 => calls, _ => never() }
        }"#,
        prints(r#""10,11,15,""#)
    );

    run!(
        queuefn_release_kept_across_sleep_in_landing_cycle,
        r#"{
            let c = 0;
            c <- select c { n if n < 10 => n + 1, _ => never() };
            let trig: Any = select c { 2 => null, 7 => null, _ => never() };
            let calls = "";
            let q = queuefn(#clock: trig, |x: i64| -> i64 {
                calls <- x ~ "[calls][x],";
                x
            });
            let mode = uniq(select c { n if n < 3 => `On, n if n < 5 => `Off, _ => `On });
            let x = select c { 0 => 10, 1 => 11, 5 => 15, _ => never() };
            let _ = select mode { `On => q(x), `Off => never() };
            select c { 10 => calls, _ => never() }
        }"#,
        prints(r#""10,11,15,""#)
    );

    run!(
        queuefn_release_one_cycle_blink_no_double_delivery,
        r#"{
            let c = 0;
            c <- select c { n if n < 10 => n + 1, _ => never() };
            let trig: Any = select c { 2 => null, 7 => null, _ => never() };
            let calls = "";
            let q = queuefn(#clock: trig, |x: i64| -> i64 {
                calls <- x ~ "[calls][x],";
                x
            });
            let mode = uniq(select c { 2 => `Off, _ => `On });
            let x = select c { 0 => 10, 1 => 11, 5 => 15, _ => never() };
            let _ = select mode { `On => q(x), `Off => never() };
            select c { 10 => calls, _ => never() }
        }"#,
        prints(r#""10,11,15,""#)
    );

    run!(
        queuefn_standing_arg_after_bottom,
        r#"{
            let c = 0;
            c <- select c { n if n < 4 => n + 1, _ => never() };
            let f = |x: i64, y: i64| -> (i64, i64) (x, y);
            let q = queuefn(#clock: c, f);
            let x = 5;
            let y: [i64, null] = select c { 0 => null, 2 => 7, _ => never() };
            let rd = f(x, y$);
            let rq = q(x, y$);
            let ld = "";
            ld <- rd ~ "[ld][rd];";
            let lq = "";
            lq <- rq ~ "[lq][rq];";
            select c { 4 => (ld, lq, ld == lq), _ => never() }
        }"#,
        prints(r#"["(5, 7);", "(5, 7);", true]"#)
    );

    run!(
        queuefn_standing_arg_in_late_arm,
        r#"{
            let c = 0;
            c <- select c { n if n < 6 => n + 1, _ => never() };
            let f = |x: i64, y: i64| -> (i64, i64) (x, y);
            let q = queuefn(#clock: c, f);
            let mode = uniq(select c { n if n < 2 => `A, _ => `B });
            let rd = select mode { `B => f(c, 2), `A => never() };
            let rq = select mode { `B => q(c, 2), `A => never() };
            let ld = "";
            ld <- rd ~ "[ld][rd];";
            let lq = "";
            lq <- rq ~ "[lq][rq];";
            select c { 6 => (ld == lq, lq), _ => never() }
        }"#,
        prints(r#"[true, "(2, 2);(3, 2);(4, 2);(5, 2);"]"#)
    );

    run!(
        queuefn_moved_arg_reaches_f_after_wake,
        r#"{
            let c = 0;
            c <- select c { n if n < 8 => n + 1, _ => never() };
            let f = |x: i64, y: i64| -> (i64, i64) (x, y);
            let q = queuefn(#clock: c, f);
            let k = 1;
            k <- select c { 3 => 2, _ => never() };
            let mode = uniq(select c { n if n < 2 => `On, n if n < 5 => `Off, _ => `On });
            let rd = select mode { `On => f(c, k), `Off => never() };
            let rq = select mode { `On => q(c, k), `Off => never() };
            let ld = "";
            ld <- rd ~ "[ld][rd];";
            let lq = "";
            lq <- rq ~ "[lq][rq];";
            select c { 8 => (ld == lq, lq), _ => never() }
        }"#,
        prints(r#"[true, "(0, 1);(1, 1);(5, 2);(6, 2);(7, 2);"]"#)
    );

    run!(
        queuefn_seq_step_paid_and_unpaid,
        r#"{
            let step = 0;
            step <- select step { n if n < 30 => n + 1, _ => never() };
            let go = select step { 1 | 10 | 20 => step, _ => never() };
            let q2 = queuefn(#clock: step, |y: i64| -> i64 y + 1);
            let r = seq go { let a = q2(go); let b = q2(a); let d = q2(b); (a, b, d) };
            let log_paid = "";
            log_paid <- r ~ "[log_paid][r];";
            let t = select step { n if n < 4 => n, _ => never() };
            let qf = queuefn(#clock: never(), |x: i64| -> i64 x * 10);
            let ru = seqq t { qf(t) };
            let log_unpaid = "";
            log_unpaid <- ru ~ "[log_unpaid][ru],";
            select step { 30 => (log_paid, log_unpaid), _ => never() }
        }"#,
        prints(r#"["(2, 3, 4);(11, 12, 13);(21, 22, 23);", "0,"]"#)
    );

    run!(
        queuefn_seqq_paid_answers_each_run,
        r#"{
            let step = 0;
            step <- select step { n if n < 35 => n + 1, _ => never() };
            let t = select step { n if n <= 6 => n, _ => never() };
            let qf = queuefn(#clock: step, |x: i64| -> i64 x * 10);
            let r = seqq t { qf(t) };
            let log = "";
            log <- r ~ "[log][r],";
            select step { 35 => log, _ => never() }
        }"#,
        prints(r#""0,10,20,30,40,50,60,""#)
    );
}
