use anyhow::{Result, bail};
use arcstr::ArcStr;
use graphix_compiler::{
    BindId, CompileCtx, ExecCtx, LambdaId, Node, Notify, Refs, Rt, Scope, TagValue,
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
use triomphe::Arc;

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
pub struct Handler<R: Rt, Q> {
    /// The call the check types; requests run in instances like it.
    proto: Request<R>,
    /// The function's value.
    pid: BindId,
    ftyp: Arc<FnType>,
    scope: Scope,
    top_id: ExprId,
    /// Requests not yet given an instance.
    pending: Vec<(Value, Q)>,
    running: Vec<(Request<R>, Asker<Q>)>,
    /// Whether the running instances may run apart, once decided (a new
    /// function decides again), and when forking them pays.
    fork: SlotSite,
}

/// How a request's instance answered.
enum Answer {
    Fired(Value),
    Raised(Value),
}

/// One call of the function over its own request binding.
#[derive(Debug)]
struct Request<R: Rt> {
    call: genn::Callback<R>,
    relay: ErrorRelay,
}

impl<R: Rt> Request<R> {
    /// A call of the function, the binding `pid`'s value, or the value `f`
    /// it holds now.
    fn new(
        ctx: &mut CompileCtx<R>,
        function: Result<BindId, Value>,
        ftyp: &Arc<FnType>,
        scope: &Scope,
        top_id: ExprId,
    ) -> Self {
        let (relay, scope) = ErrorRelay::new(ctx, scope, top_id);
        let call = match function {
            Ok(pid) => genn::Callback::through(ctx, &scope, ftyp, &["x"], pid, top_id),
            Err(f) => genn::Callback::of_value(ctx, &scope, ftyp, &["x"], f, top_id),
        }
        .expect("Handler::new held the function to one argument");
        Request::with(call, relay)
    }

    fn with(call: genn::Callback<R>, relay: ErrorRelay) -> Self {
        Request { call, relay }
    }

    /// The request's binding.
    fn x(&self) -> BindId {
        self.call.args()[0]
    }

    /// The answer this cycle: the call's first fire, or what it raised.
    fn update(&mut self, ctx: &mut ExecCtx<'_, R>) -> Option<Answer> {
        let out = match self.call.update(ctx).view() {
            TagView::Fired(tv) => Some(Answer::Fired(tv.value_cloned())),
            _ => None,
        };
        let raised = self.relay.update(ctx).map(Answer::Raised);
        out.or(raised)
    }

    fn delete(&mut self, ctx: &mut ExecCtx<'_, R>) {
        self.call.delete(ctx);
        self.relay.delete(ctx);
    }
}

fn call_of<R: Rt, Q>(running: &mut (Request<R>, Asker<Q>)) -> &mut Node<R> {
    running.0.call.call_mut()
}

impl<R: Rt, Q: Reply> Handler<R, Q> {
    fn with(
        proto: Request<R>,
        pid: BindId,
        ftyp: Arc<FnType>,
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
        }
    }

    /// A handler of type `ftyp` (a one-argument function type).
    pub fn new(
        ctx: &mut CompileCtx<R>,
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
        let proto = Request::new(ctx, Ok(pid), &ftyp, &scope, top_id);
        Ok(Self::with(proto, pid, ftyp, scope, top_id))
    }

    /// Take the function's value when its argument fires.
    pub fn set_fn(&mut self, ctx: &mut ExecCtx<'_, R>, f: Option<Value>, fired: bool) {
        if fired && let Some(v) = f {
            ctx.deliver(self.pid, TagValue::fired(v), Notify::Walk);
            self.fork.redecide();
        }
    }

    pub fn push(&mut self, request: Value, reply: Q) {
        self.pending.push((request, reply));
    }

    /// The requests taken and not yet answered.
    pub fn in_flight(&self) -> usize {
        let waiting =
            |(_, asker): &&(Request<R>, Asker<Q>)| matches!(asker, Asker::Waiting(_));
        self.pending.len() + self.running.iter().filter(waiting).count()
    }

    /// Start an instance of the function for each new request, then
    /// answer each request whose instance fired or raised. The instances
    /// run on branches of their own where they are independent.
    pub fn update(&mut self, ctx: &mut ExecCtx<'_, R>) {
        let standing = self.running.len();
        if !self.pending.is_empty()
            && let Some(function) = ctx.rt.store_value(&self.pid)
        {
            for (req, q) in self.pending.drain(..) {
                // CR claude for claude: [test-gap/low] A request's `ErrorRelay` is made
                // here, outside every compile task, so its bind's cell belongs to
                // `TaskId::OUTSIDE`, and the instance's bind (`CallSite::prebind`, a
                // task of its own) joins its raises into that cell: GRAPHIX_TASK_AUDIT
                // prints a FOREIGN-WRITE for every request of a handler that raises.
                // The write is harmless (the cell is the request's own) but it drowns
                // the audit on any program that serves requests. Make the relay inside
                // the task that binds the request's call. probe:
                // design/review-2026-11-16/repro/x-parallel-task-audit-relay-foreign-write.gx
                // (x-parallel-04)
                let r = Request::new(
                    ctx,
                    Err(function.clone()),
                    &self.ftyp,
                    &self.scope,
                    self.top_id,
                );
                ctx.deliver(r.x(), TagValue::fired(req), Notify::Walk);
                self.running.push((r, Asker::Waiting(q)));
            }
        }
        let answers = branch::fork_instances(
            ctx,
            &mut self.fork,
            &mut self.running,
            standing,
            call_of,
            |ctx, (r, _)| r.update(ctx),
        );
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
    pub fn drop_abandoned(&mut self, ctx: &mut ExecCtx<'_, R>) {
        self.pending.retain(|(_, q)| !q.abandoned());
        self.running.retain_mut(|(r, asker)| match asker.over() {
            true => {
                r.delete(ctx);
                false
            }
            false => true,
        });
    }

    pub fn typecheck0(&mut self, ctx: &mut CompileCtx<R>) -> Result<()> {
        self.proto.call.typecheck0(ctx)
    }

    pub fn refs(&self, refs: &mut Refs) {
        self.proto.call.refs(refs)
    }

    /// Requests pending are dropped unanswered.
    pub fn sleep(&mut self, ctx: &mut ExecCtx<'_, R>) {
        self.pending.clear();
        for (mut r, _) in self.running.drain(..) {
            r.delete(ctx)
        }
    }

    pub fn delete(&mut self, ctx: &mut ExecCtx<'_, R>) {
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
        ctx: &mut ExecCtx<'_, R>,
        buf: &mut &[u8],
    ) -> Result<Self, PackError> {
        let call = genn::Callback::image_decode(ctx, buf)?;
        let relay = ErrorRelay::image_decode(ctx, buf)?;
        let pid = BindId::decode(buf)?;
        let ftyp = Arc::new(FnType::decode(buf)?);
        let scope = image::scope_decode(buf)?;
        let top_id = ExprId::decode(buf)?;
        Ok(Self::with(Request::with(call, relay), pid, ftyp, scope, top_id))
    }
}
