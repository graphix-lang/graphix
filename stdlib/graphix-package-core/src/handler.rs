use anyhow::{Result, bail};
use arcstr::ArcStr;
use graphix_compiler::{
    BindId, CompileCtx, ExecCtx, Gc, LambdaId, Node, Notify, Refs, Scope, TagValue,
    TagView, branch,
    cost::SlotSite,
    errf,
    expr::ExprId,
    image::{self, ImageBuf},
    node::{ErrorRelay, genn},
    typ::{FnType, Type},
};
use netidx::subscriber::Value;
use netidx_core::pack::{Pack, PackError};
use std::sync::atomic::{AtomicBool, Ordering};

/// Where a request's answer goes.
pub trait Reply: Send + 'static {
    fn reply(self, v: Value);

    /// Answer with the error the request's instance raised; the default
    /// answers with the error itself.
    fn raised(self, e: Value)
    where
        Self: Sized,
    {
        self.reply(e)
    }

    /// The asker stopped waiting. Read only by
    /// [`Handler::drop_abandoned`], so an asker that can leave wakes the
    /// builtin when it does ([`Inbox::wake`]).
    fn abandoned(&self) -> bool {
        false
    }

    /// Whether the answer leaves as data ([`crate::write_data`]), and the
    /// tag of the error answered when it is none.
    fn data(&self) -> Option<ArcStr> {
        None
    }

    /// Answer `v`, and keep the request's instance running until the
    /// [`Held`] this returns is released: for an answer the instance goes
    /// on feeding once it is given, a body read as it is sent. The
    /// releaser wakes the builtin. The default answers and keeps nothing.
    fn reply_held(self, v: Value) -> Option<Held>
    where
        Self: Sized,
    {
        self.reply(v);
        None
    }
}

/// An answered request's hold on its instance, until its [`Release`] is
/// dropped.
#[derive(Debug)]
pub struct Held(std::sync::Arc<AtomicBool>);

/// Dropped when what the instance was kept for is over.
#[derive(Debug)]
pub struct Release(std::sync::Arc<AtomicBool>);

impl Held {
    pub fn new() -> (Held, Release) {
        let over = std::sync::Arc::new(AtomicBool::new(false));
        (Held(over.clone()), Release(over))
    }

    fn released(&self) -> bool {
        self.0.load(Ordering::Acquire)
    }
}

impl Drop for Release {
    fn drop(&mut self) {
        self.0.store(true, Ordering::Release)
    }
}

/// Who a running instance answers: an asker still waiting, or none, the
/// answer given and the instance held.
#[derive(Debug)]
enum Asker<Q> {
    Waiting(Q),
    Answered(Held),
}

impl<Q: Reply> Asker<Q> {
    /// The asker left, or the answer's hold is over: the instance goes.
    fn over(&self) -> bool {
        match self {
            Asker::Waiting(q) => q.abandoned(),
            Asker::Answered(held) => held.released(),
        }
    }
}

impl Reply for tokio::sync::oneshot::Sender<Value> {
    fn reply(self, v: Value) {
        let _ = self.send(v);
    }

    fn abandoned(&self) -> bool {
        self.is_closed()
    }
}

/// Requests for a builtin posted from outside the runtime, all taken in
/// one cycle: the runtime delivers one event per id a cycle, so a request
/// sent as an event of its own would start a cycle after the one before.
/// A poster wakes the builtin only when no wake is on its way.
#[derive(Debug)]
pub struct Inbox<T> {
    /// None once closed.
    queue: parking_lot::Mutex<Option<Vec<T>>>,
    woken: AtomicBool,
}

impl<T> Default for Inbox<T> {
    fn default() -> Self {
        Self {
            queue: parking_lot::Mutex::new(Some(Vec::new())),
            woken: Default::default(),
        }
    }
}

impl<T> Inbox<T> {
    /// Post `t`: true when the builtin must be woken. A closed inbox drops
    /// `t`.
    pub fn post(&self, t: T) -> bool {
        match &mut *self.queue.lock() {
            Some(queue) => queue.push(t),
            None => return false,
        }
        !self.woken.swap(true, Ordering::AcqRel)
    }

    /// An asker stopped waiting, or let go of a reply it held: true when
    /// the builtin must be woken to drop its request. A closed inbox has
    /// dropped its requests.
    pub fn wake(&self) -> bool {
        let queue = self.queue.lock();
        queue.is_some() && !self.woken.swap(true, Ordering::AcqRel)
    }

    /// Every request posted; the next post wakes the builtin again.
    pub fn take(&self, out: &mut impl Extend<T>) {
        self.woken.store(false, Ordering::Release);
        if let Some(queue) = &mut *self.queue.lock() {
            out.extend(queue.drain(..))
        }
    }

    /// Drop every request posted, and every one posted from now on.
    pub fn close(&self) {
        *self.queue.lock() = None;
    }
}

/// A Graphix function answering requests for a builtin (an http server,
/// a published rpc): each request gets an instance of the function of
/// its own, answered by that instance's first fire, or by the error it
/// raised, which also goes on to the handler covering the builtin. A
/// request whose asker stopped waiting is dropped with its instance
/// ([`Handler::drop_abandoned`]).
#[derive(Debug)]
pub struct Handler<Q> {
    /// The call the check types; requests run in instances like it.
    proto: Request,
    /// The function's value.
    pid: BindId,
    ftyp: Gc<FnType>,
    scope: Scope,
    top_id: ExprId,
    /// Requests not yet given an instance.
    pending: Vec<(Value, Q)>,
    running: Vec<(Request, Asker<Q>)>,
    /// Whether the running instances may run apart, once decided (a new
    /// function decides again), and when forking them pays.
    fork: SlotSite,
    /// Bumped whenever the handler function value changes.
    fn_gen: u64,
}

/// How a request's instance answered.
enum Answer {
    Fired(Value),
    Raised(Value),
}

/// One call of the function over its own request binding.
#[derive(Debug)]
struct Request {
    call: genn::Callback,
    relay: ErrorRelay,
    fn_gen: u64,
}

impl Request {
    /// A call of the function, the binding `pid`'s value, or the value `f`
    /// it holds now.
    fn new(
        ctx: &mut CompileCtx,
        function: Result<BindId, Value>,
        ftyp: &Gc<FnType>,
        scope: &Scope,
        top_id: ExprId,
        fn_gen: u64,
    ) -> Self {
        let (relay, scope) = match &function {
            Ok(_) => ErrorRelay::new(ctx, scope, top_id),
            Err(_) => ErrorRelay::new_runtime(ctx, scope, top_id),
        };
        let call = match function {
            Ok(pid) => genn::Callback::through(ctx, &scope, ftyp, &["x"], pid, top_id),
            Err(f) => genn::Callback::of_value(ctx, &scope, ftyp, &["x"], f, top_id),
        }
        .expect("Handler::new held the function to one argument");
        Request::with(call, relay, fn_gen)
    }

    fn with(call: genn::Callback, relay: ErrorRelay, fn_gen: u64) -> Self {
        Request { call, relay, fn_gen }
    }

    /// The request's binding.
    fn x(&self) -> BindId {
        self.call.args()[0]
    }

    /// The answer this cycle: the call's first fire, or what it raised.
    fn update(&mut self, ctx: &mut ExecCtx<'_>) -> Option<Answer> {
        let out = match self.call.update(ctx).view() {
            TagView::Fired(tv) => Some(Answer::Fired(tv.value_cloned())),
            _ => None,
        };
        let raised = self.relay.update(ctx).map(Answer::Raised);
        out.or(raised)
    }

    fn delete(&mut self, ctx: &mut ExecCtx<'_>) {
        self.call.delete(ctx);
        self.relay.delete(ctx);
    }
}

fn call_of<Q>(running: &mut (Request, Asker<Q>)) -> &mut Node {
    running.0.call.call_mut()
}

impl<Q: Reply> Handler<Q> {
    fn with(
        proto: Request,
        pid: BindId,
        ftyp: Gc<FnType>,
        scope: Scope,
        top_id: ExprId,
    ) -> Self {
        Self {
            proto,
            pid,
            ftyp,
            scope,
            top_id,
            pending: Vec::new(),
            running: Vec::new(),
            fork: SlotSite::default(),
            fn_gen: 0,
        }
    }

    /// A handler of type `ftyp` (a one-argument function type).
    pub fn new(
        ctx: &mut CompileCtx,
        ftyp: &Type,
        scope: &Scope,
        top_id: ExprId,
    ) -> Result<Self> {
        let ftyp = match ftyp {
            Type::Fn(ft) if ft.args.len() == 1 => ft.clone(),
            t => bail!("expected a function of one argument not {t}"),
        };
        let scope = scope.append_block("fn", LambdaId::new().inner());
        let pid = BindId::new();
        let proto = Request::new(ctx, Ok(pid), &ftyp, &scope, top_id, 0);
        Ok(Self::with(proto, pid, ftyp, scope, top_id))
    }

    /// Take the function's value when its argument fires or changes.
    pub fn set_fn(&mut self, ctx: &mut ExecCtx<'_>, f: Option<Value>, fired: bool) {
        // XCR gemini for gemini: [bug/high] `Handler::set_fn` only stores `self.pid` and
        // calls `SlotSite::redecide` when `fired` is true, while `Serve::update` and
        // `PublishRpc::update` pass `seam_arg`'s `tv.is_fired()` as `fired`. This
        // breaks two ordinary server lifecycles across `tcp::serve`, `http::serve`, and
        // `sys::net::publish_rpc`: (1) entering a server inside a `select` arm after
        // cycle zero with a fired `#addr` and a standing outer `#handler` leaves
        // `self.pid` absent in the store, so the server accepts connections and hangs
        // every request in `Handler::pending` forever; (2) waking a slept server arm
        // after `#handler` changed while asleep delivers `Tag::MOVED` (`fired ==
        // false`), so the restarted server silently invokes the stale previous handler
        // and keeps its stale fork verdict. Update `self.pid` whenever `f` is `Some(v)`
        // and either `fired` is true or `ctx.rt.store_value(&self.pid).as_ref() !=
        // Some(&v)`, and reset `Handler::fork` whenever the stored function value
        // changes. probe:
        // design/review-2026-12-12/repro/c-cost-misc-handler-set-fn-standing-wake.gx
        // (c-cost-misc-02)
        // 2026-12-13 gemini: Updated Handler::set_fn to deliver self.pid on fired ||
        // changed and bump fn_gen + redecide fork whenever function value changes;
        // pinned in lang::cr_w2c::c_cost_misc_02_handler_set_fn_standing_and_wake.
        if let Some(v) = f {
            let changed = ctx.rt.store_value(&self.pid).as_ref() != Some(&v);
            if fired || changed {
                ctx.deliver(self.pid, TagValue::fired(v), Notify::Walk);
                if changed {
                    self.fn_gen = self.fn_gen.wrapping_add(1);
                    self.fork.redecide();
                }
            }
        }
    }

    pub fn push(&mut self, request: Value, reply: Q) {
        self.pending.push((request, reply));
    }

    /// The requests taken and not yet answered.
    pub fn in_flight(&self) -> usize {
        let waiting =
            |(_, asker): &&(Request, Asker<Q>)| matches!(asker, Asker::Waiting(_));
        self.pending.len() + self.running.iter().filter(waiting).count()
    }

    /// Start an instance of the function for each new request, then
    /// answer each request whose instance fired or raised. The instances
    /// run on branches of their own where they are independent.
    pub fn update(&mut self, ctx: &mut ExecCtx<'_>) {
        let standing = self.running.len();
        if !self.pending.is_empty()
            && let Some(function) = ctx.rt.store_value(&self.pid)
        {
            for (req, q) in self.pending.drain(..) {
                let r = Request::new(
                    ctx,
                    Err(function.clone()),
                    &self.ftyp,
                    &self.scope,
                    self.top_id,
                    self.fn_gen,
                );
                ctx.deliver(r.x(), TagValue::fired(req), Notify::Walk);
                self.running.push((r, Asker::Waiting(q)));
            }
            if ctx.deferred_pending() {
                ctx.apply_deferred();
            }
        }
        // XCR gemini for gemini: [bug/high] `Handler::set_fn` calls `SlotSite::redecide`
        // when `#handler` changes while `Handler::running` still holds in-flight
        // requests bound to the previous handler. `Handler::update` then passes that
        // slice to `branch::fork_instances`, which immediately re-latches `SlotSite`'s
        // one-shot `Siblings` verdict from the old (or mixed) requests. Subsequent
        // requests bound to a dependent new handler (sharing state via `ByRef`/`Deref`
        // or calling an `Ordered` builtin) then fork in parallel under default `Auto`
        // mode, silently diverging from serial execution and panicking under
        // `GRAPHIX_PAR_AUDIT=1`. Tag each `Request` with a handler generation bumped
        // when the function value changes, run `Handler::running` serially while any
        // older-generation request remains in flight, and reset `Handler::fork` so
        // `branch::fork_instances` only decides and forks over homogeneous
        // current-handler requests (or verify matching `CallSite::bound_def` inside
        // `branch::fork_instances`). probe:
        // design/review-2026-12-12/repro/c-cost-misc-handler-stale-fork-verdict.gx
        // (c-cost-misc-01)
        // 2026-12-13 gemini: Tagged Handler requests with fn_gen, applied deferred
        // compile work after Request::new, and ran mixed-generation Handler::running
        // serially with fork.redecide(); pinned in
        // lang::cr_w2c::c_cost_misc_01_handler_mixed_gen_no_stale_fork_verdict.
        let homogeneous = self.running.iter().all(|(r, _)| r.fn_gen == self.fn_gen);
        let answers = if homogeneous {
            branch::fork_instances(
                ctx,
                &mut self.fork,
                &mut self.running,
                standing,
                call_of,
                |ctx, (r, _)| r.update(ctx),
            )
        } else {
            self.fork.redecide();
            self.running.iter_mut().map(|(r, _)| r.update(ctx)).collect()
        };
        // an instance answered and held goes on running, its fires
        // unread, until its hold is released
        for (i, answer) in answers.into_iter().enumerate().rev() {
            let answer = match &self.running[i].1 {
                Asker::Answered(held) if held.released() => None,
                Asker::Answered(_) => continue,
                Asker::Waiting(_) => match answer {
                    Some(answer) => Some(answer),
                    None => continue,
                },
            };
            let (mut r, asker) = self.running.swap_remove(i);
            let held = match (asker, answer) {
                (Asker::Waiting(q), Some(Answer::Raised(e))) => {
                    q.raised(e);
                    None
                }
                (Asker::Waiting(q), Some(Answer::Fired(v))) => {
                    let v = match q.data() {
                        None => v,
                        Some(tag) => crate::write_data(ctx, &v)
                            .unwrap_or_else(|e| errf!(tag, "{e:#}")),
                    };
                    q.reply_held(v)
                }
                (Asker::Waiting(_), None) | (Asker::Answered(_), _) => None,
            };
            match held {
                Some(held) => self.running.push((r, Asker::Answered(held))),
                None => r.delete(ctx),
            }
        }
    }

    /// Drop the requests whose askers stopped waiting and the instances
    /// whose answers' holds are over, in a cycle the builtin's wake
    /// starts: neither changes anything a walk sees until it wakes the
    /// builtin.
    pub fn drop_abandoned(&mut self, ctx: &mut ExecCtx<'_>) {
        self.pending.retain(|(_, q)| !q.abandoned());
        self.running.retain_mut(|(r, asker)| match asker.over() {
            true => {
                r.delete(ctx);
                false
            }
            false => true,
        });
    }

    pub fn typecheck0(&mut self, ctx: &mut CompileCtx) -> Result<()> {
        self.proto.call.typecheck0(ctx)
    }

    pub fn refs(&self, refs: &mut Refs) {
        self.proto.call.refs(refs)
    }

    /// Requests pending are dropped unanswered.
    pub fn sleep(&mut self, ctx: &mut ExecCtx<'_>) {
        self.pending.clear();
        for (mut r, _) in self.running.drain(..) {
            r.delete(ctx)
        }
    }

    pub fn delete(&mut self, ctx: &mut ExecCtx<'_>) {
        self.sleep(ctx);
        self.proto.delete(ctx);
        ctx.rt.store_remove(&self.pid);
    }

    /// Requests exist only once a cycle has run.
    pub fn image_encode(&self, buf: &mut ImageBuf) -> Result<(), PackError> {
        if !self.pending.is_empty() || !self.running.is_empty() {
            return Err(PackError::Application(image::NOT_QUIESCENT));
        }
        self.proto.call.image_encode(buf)?;
        self.proto.relay.image_encode(buf)?;
        self.pid.encode(buf)?;
        self.ftyp.encode(buf)?;
        image::scope_encode(&self.scope, buf)?;
        self.top_id.encode(buf)
    }

    pub fn image_decode(
        ctx: &mut ExecCtx<'_>,
        buf: &mut &[u8],
    ) -> Result<Self, PackError> {
        let call = genn::Callback::image_decode(ctx, buf)?;
        let relay = ErrorRelay::image_decode(ctx, buf)?;
        let pid = BindId::decode(buf)?;
        let ftyp = Gc::new(FnType::decode(buf)?);
        let scope = image::scope_decode(buf)?;
        let top_id = ExprId::decode(buf)?;
        if call.args().len() != 1 || ftyp.args.len() != 1 {
            return Err(PackError::InvalidFormat);
        }
        Ok(Self::with(Request::with(call, relay, 0), pid, ftyp, scope, top_id))
    }
}
