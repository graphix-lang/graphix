//! A server on a tcp socket: the socket kept across restarts, the accept
//! loop under its connection limit, and the node that gives each request
//! a connection posts an instance of a handler of its own.

use anyhow::{Result, bail};
use arcstr::ArcStr;
use futures::channel::mpsc;
use graphix_compiler::{
    Apply, BindId, BuiltIn, CBATCH_POOL, CompileCtx, CustomBuiltinType, ExecCtx, Node,
    Refs, Rt, Scope, TagValue, errf,
    expr::ExprId,
    image::{self, ImageBuf},
    node::WakeBit,
    typ::FnType,
};
use graphix_package_core::{Handler, Inbox, Reply, RtVar, seam_arg};
use netidx_core::pack::PackError;
use netidx_value::Value;
use parking_lot::Mutex;
use poolshark::{global::GPooled, local::LPooled};
use smallvec::SmallVec;
use std::{
    fmt::Debug, future::Future, net::SocketAddr, ops::Range, sync::Arc, time::Duration,
};
use tokio::{
    net::{TcpListener, TcpStream},
    sync::{Semaphore, watch},
    task::{AbortHandle, JoinSet},
};

/// What a server does with the connections its socket accepts.
pub trait Service: Debug + Send + Sync + 'static {
    /// The builtin's name.
    const NAME: &str;
    /// The tag of the errors a start answers.
    const TAG: &str;
    /// How many arguments the builtin `NAME` takes.
    const ARITY: usize;
    /// Where `NAME` takes its address, its settings (the arguments
    /// between the address and the handler) and its handler, among its
    /// arguments.
    const ADDR: usize;
    const SETTINGS: Range<usize>;
    const HANDLER: usize;
    /// Where a request's answer goes.
    type Asker: Reply + Debug + Sync;
    /// What every connection is served under.
    type Settings: Clone + Send + 'static;

    /// The most connections served at once and what each is served
    /// under, from the arguments between the address and the handler.
    fn settings(args: &[Value]) -> std::result::Result<(usize, Self::Settings), Value>;

    /// Serve an accepted connection to its end, posting its requests, or
    /// until `closing` says to close.
    fn connection(
        stream: TcpStream,
        settings: Self::Settings,
        post: Post<Self::Asker>,
        closing: watch::Receiver<bool>,
    ) -> impl Future<Output = ()> + Send;

    /// The running server as the value the call answers.
    fn value(server: Arc<Running>) -> Value;
}

/// The `max_connections` argument `v` of a server whose errors are tagged
/// `tag`.
pub fn max_connections(tag: &str, v: &Value) -> std::result::Result<usize, Value> {
    let max = Semaphore::MAX_PERMITS;
    match v {
        Value::I64(n) => usize::try_from(*n)
            .ok()
            .filter(|n| (1..=max).contains(n))
            .ok_or_else(|| errf!(tag, "max_connections must be in 1..={max}, got {n}")),
        v => Err(errf!(tag, "expected an integer, got {v}")),
    }
}

/// A running server, stopped when the last value of it goes.
#[derive(Debug)]
pub struct Running {
    abort: AbortHandle,
    addr: SocketAddr,
}

impl Running {
    /// The address its socket is bound to.
    pub fn addr(&self) -> SocketAddr {
        self.addr
    }
}

impl Drop for Running {
    fn drop(&mut self) {
        self.abort.abort();
    }
}

/// Requests are waiting in the server's inbox, or an asker stopped
/// waiting.
#[derive(Debug)]
struct Wake;

impl CustomBuiltinType for Wake {}

pub type Batches = mpsc::Sender<GPooled<Vec<(BindId, Box<dyn CustomBuiltinType>)>>>;

/// Where a connection posts its requests: the server's inbox, and the
/// event that wakes it under its id.
pub struct Post<Q> {
    tx: Batches,
    id: BindId,
    inbox: Arc<Inbox<(Value, Q)>>,
}

impl<Q> Clone for Post<Q> {
    fn clone(&self) -> Self {
        Self { tx: self.tx.clone(), id: self.id, inbox: self.inbox.clone() }
    }
}

impl<Q> Post<Q> {
    pub fn new(tx: Batches, id: BindId, inbox: Arc<Inbox<(Value, Q)>>) -> Self {
        Self { tx, id, inbox }
    }

    /// Wake the server; false when its runtime is gone. Every batch on
    /// `tx` wakes this server, so a full channel holds a wake already.
    fn wake(&mut self) -> bool {
        let mut batch = CBATCH_POOL.take();
        batch.push((self.id, Box::new(Wake) as Box<dyn CustomBuiltinType>));
        self.tx.try_send(batch).map_or_else(|e| e.is_full(), |()| true)
    }

    /// Post `request`, answered through `asker`; false when the server's
    /// runtime is gone.
    pub fn ask(&mut self, request: Value, asker: Q) -> bool {
        !self.inbox.post((request, asker)) || self.wake()
    }

    /// An asker stopped waiting, or let go of an answer it held: the
    /// server is woken to drop its request.
    pub fn left(&mut self) {
        if self.inbox.wake() {
            self.wake();
        }
    }
}

/// How long a closing connection has to write what it holds.
const CLOSE_GRACE: Duration = Duration::from_secs(5);

/// The connections accepted since the last close, and their signal to
/// close.
#[derive(Debug)]
struct Generation {
    set: JoinSet<()>,
    closing: watch::Sender<bool>,
}

impl Default for Generation {
    fn default() -> Self {
        Self { set: JoinSet::new(), closing: watch::Sender::new(false) }
    }
}

/// The connections a socket has accepted: they outlive a restart on the
/// socket and close with the server's sleep or the socket.
#[derive(Debug, Clone, Default)]
struct Conns(Arc<Mutex<Generation>>);

impl Conns {
    fn spawn<F: Future<Output = ()> + Send + 'static>(
        &self,
        f: impl FnOnce(watch::Receiver<bool>) -> F,
    ) {
        let mut g = self.0.lock();
        let closing = g.closing.subscribe();
        g.set.spawn(f(closing));
    }

    fn reap(&self) {
        while self.0.lock().set.try_join_next().is_some() {}
    }

    /// Every connection answers the requests it holds and closes; one
    /// still open after `CLOSE_GRACE` is aborted.
    fn close(&self) {
        let Generation { mut set, closing } = std::mem::take(&mut *self.0.lock());
        closing.send_replace(true);
        if let Ok(rt) = tokio::runtime::Handle::try_current() {
            rt.spawn(async move {
                let drained = async { while set.join_next().await.is_some() {} };
                let _ = tokio::time::timeout(CLOSE_GRACE, drained).await;
            });
        }
    }
}

/// How long the server waits after a failed accept before the next.
const ACCEPT_RETRY: Duration = Duration::from_millis(100);

/// Accept connections until aborted.
async fn serve_loop<S: Service>(
    listener: TcpListener,
    conns: Conns,
    post: Post<S::Asker>,
    max_connections: Arc<Semaphore>,
    settings: S::Settings,
) {
    loop {
        conns.reap();
        let Ok(permit) = max_connections.clone().acquire_owned().await else { return };
        let stream = match listener.accept().await {
            Ok((stream, _)) => stream,
            Err(e) => {
                log::error!("{} accept error: {e}", S::NAME);
                drop(permit);
                tokio::time::sleep(ACCEPT_RETRY).await;
                continue;
            }
        };
        let (settings, post) = (settings.clone(), post.clone());
        conns.spawn(|closing| async move {
            let _permit = permit;
            S::connection(stream, settings, post, closing).await
        });
    }
}

/// The bound socket, kept across restarts so one on the same address
/// reuses it rather than racing the old loop's drop, and the connections
/// it accepted, which end with it.
#[derive(Debug)]
struct Listening {
    addr: ArcStr,
    socket: std::net::TcpListener,
    conns: Conns,
}

impl Drop for Listening {
    fn drop(&mut self) {
        self.conns.close()
    }
}

/// The server's node: `(addr, <settings>, handler)`.
#[derive(Debug)]
pub struct Serve<R: Rt, S: Service> {
    var: RtVar,
    handler: Handler<R, S::Asker>,
    /// Requests posted under `id`, taken at each wake.
    inbox: Arc<Inbox<(Value, S::Asker)>>,
    listening: Option<Listening>,
    abort: Option<AbortHandle>,
    /// Set by `sleep`, taken by the next update as a restart.
    slept: WakeBit,
    out: TagValue,
}

impl<R: Rt, S: Service> BuiltIn<R> for Serve<R, S> {
    const NAME: &str = S::NAME;

    fn init<'a, 'b, 'c, 'd>(
        ctx: &'a mut CompileCtx<R>,
        typ: &'a FnType,
        resolved: Option<&'d FnType>,
        scope: &'b Scope,
        from: &'c [Node<R>],
        top_id: ExprId,
    ) -> Result<Box<dyn Apply<R>>> {
        if from.len() != S::ARITY {
            bail!("expected {} arguments", S::ARITY)
        }
        let typ = resolved.unwrap_or(typ);
        let handler = Handler::new(ctx, &typ.args[S::HANDLER].typ, scope, top_id)?;
        let var = RtVar::new(ctx, top_id);
        Ok(Box::new(Self::with(var, handler)))
    }

    fn image_decode(
        ctx: &mut ExecCtx<'_, R>,
        _from: &[Node<R>],
        buf: &mut &[u8],
    ) -> Result<Box<dyn Apply<R>>, PackError> {
        let var = RtVar::image_decode(ctx, buf)?;
        let handler = Handler::image_decode(ctx, buf)?;
        Ok(Box::new(Self::with(var, handler)))
    }
}

impl<R: Rt, S: Service> Serve<R, S> {
    fn with(var: RtVar, handler: Handler<R, S::Asker>) -> Self {
        Self {
            var,
            handler,
            inbox: Arc::default(),
            listening: None,
            abort: None,
            slept: WakeBit::default(),
            out: TagValue::phantom(),
        }
    }

    fn stop(&mut self) {
        if let Some(abort) = self.abort.take() {
            abort.abort();
        }
    }

    fn start(
        &mut self,
        ctx: &mut ExecCtx<'_, R>,
        addr: &ArcStr,
        max_connections: usize,
        settings: S::Settings,
    ) -> std::result::Result<Value, Value> {
        self.stop();
        let l = match &mut self.listening {
            Some(l) if l.addr == *addr => l,
            slot => {
                *slot = None;
                let socket = std::net::TcpListener::bind(&**addr)
                    .and_then(|l| l.set_nonblocking(true).map(|()| l))
                    .map_err(|e| errf!(S::TAG, "bind to {addr} failed: {e}"))?;
                let conns = Conns::default();
                slot.insert(Listening { addr: addr.clone(), socket, conns })
            }
        };
        let conns = l.conns.clone();
        let std_listener = l
            .socket
            .try_clone()
            .and_then(|c| c.set_nonblocking(true).map(|()| c))
            .map_err(|e| errf!(S::TAG, "bind to {addr} failed: {e}"))?;
        let addr = std_listener
            .local_addr()
            .map_err(|e| errf!(S::TAG, "local_addr failed: {e}"))?;
        let listener = TcpListener::from_std(std_listener)
            .map_err(|e| errf!(S::TAG, "tokio listener failed: {e}"))?;
        let (tx, rx) = mpsc::channel(100);
        ctx.rt.watch(rx);
        // CR claude for claude: [bug/medium] Each start makes a new semaphore with
        // max_connections permits, but connections accepted before a restart on the
        // same socket live on, holding permits of the old one. After a restart (any
        // change of cert, key, limits or max_connections) the server therefore admits
        // max_connections more on top of those still open, and those keep their old
        // Limits too. With #max_connections: 1 and a silent connection, a restart for a
        // new #max_body lets a second connection be served at once. Fix: keep the
        // semaphore in Listening beside the socket and conns, and on restart grow it
        // with add_permits or shrink it with forget_permits instead of replacing it.
        // probe:
        // design/review-2026-11-16/repro/http-sqlite-db1-max-connections-restart.gx
        // (http-sqlite-db1-04)
        // 2026-11-29 claude: Moved here unchanged from the http package with the server
        // node, which is now generic over its service (`Serve<R, S>` in sys, serving
        // http and `sys::tcp::serve`): the finding holds for both.
        let semaphore = Arc::new(Semaphore::new(max_connections));
        let post = Post::new(tx, self.var.id, self.inbox.clone());
        let serve = serve_loop::<S>(listener, conns, post, semaphore, settings);
        let abort = tokio::spawn(serve).abort_handle();
        self.abort = Some(abort.clone());
        Ok(S::value(Arc::new(Running { abort, addr })))
    }
}

impl<R: Rt, S: Service> Apply<R> for Serve<R, S> {
    /// `abort` is a running server.
    fn image_encode(&self, buf: &mut ImageBuf) -> Result<(), PackError> {
        if self.abort.is_some() {
            return Err(PackError::Application(image::NOT_QUIESCENT));
        }
        self.var.image_encode(buf)?;
        self.handler.image_encode(buf)
    }

    fn update(&mut self, ctx: &mut ExecCtx<'_, R>, from: &mut [Node<R>]) -> &TagValue {
        let woke = self.slept.take();
        let (addr, mut fired) = seam_arg(ctx, &mut from[S::ADDR]);
        // CR claude for eric: [bug/medium] A wake counts as an argument fire, so the
        // server restarts and its new handle goes out Fired. A reader in the woken arm
        // (a `<-` sampling the server, or a client built over it and the request after
        // that) acts at the wake with no event behind it, against 'a wake fires nothing
        // for anyone'; a CachedArgs builtin in the same arm stays quiet. Re-serving at
        // the wake is documented (async_sleep_outputs.md), but its output should then
        // be MOVED (TagValue::tagged(v, Tag::MOVED)), and a bottom argument at the wake
        // a stale bottom, keeping Fired for a restart an argument fire caused. Needs a
        // ruling on whether a re-attached server's handle is an event. probe:
        // design/review-2026-11-16/repro/http-sqlite-db1-serve-fires-at-wake.gx Also
        // reported as (x-async-io-08). (http-sqlite-db1-03)
        // 2026-11-29 claude: Moved here unchanged from the http package with the server
        // node, now `Serve<R, S>` in sys: `sys::tcp::serve` restarts and fires at a
        // wake the same way, so a ruling covers both.
        fired |= woke;
        // a bottom argument bottoms the call, and no server runs
        let mut args: SmallVec<[Value; 8]> = SmallVec::new();
        for arg in &mut from[S::SETTINGS] {
            let (v, f) = seam_arg(ctx, arg);
            args.extend(v);
            fired |= f;
        }
        let (f, f_fired) = seam_arg(ctx, &mut from[S::HANDLER]);
        self.handler.set_fn(ctx, f, f_fired);
        let mut started = None;
        if fired {
            self.stop();
            started = Some(match &addr {
                Some(Value::String(addr)) if args.len() == S::SETTINGS.len() => {
                    let started = S::settings(&args)
                        .and_then(|(max, settings)| self.start(ctx, addr, max, settings));
                    Some(started.unwrap_or_else(|e| e))
                }
                _ => None,
            });
        }
        if ctx.event.take_custom(&self.var.id).is_some() {
            let mut asked: LPooled<Vec<(Value, S::Asker)>> = LPooled::take();
            self.inbox.take(&mut *asked);
            for (request, reply) in asked.drain(..) {
                self.handler.push(request, reply);
            }
            self.handler.drop_abandoned(ctx);
        }
        self.handler.update(ctx);
        match started {
            Some(Some(v)) => self.out.set(TagValue::fired(v)),
            Some(None) => self.out.set_bottom(true),
            None => self.out.ride(),
        }
    }

    fn typecheck0(
        &mut self,
        ctx: &mut CompileCtx<R>,
        _from: &mut [Node<R>],
    ) -> Result<()> {
        self.handler.typecheck0(ctx)
    }

    fn refs(&self, refs: &mut Refs) {
        self.handler.refs(refs)
    }

    fn delete(&mut self, ctx: &mut ExecCtx<'_, R>) {
        self.var.release(ctx);
        self.stop();
        self.inbox.close();
        self.handler.delete(ctx);
        self.listening = None;
    }

    /// The server stops, the requests it holds dropped with their askers
    /// and its connections closed, and starts again at the wake on the
    /// socket it keeps.
    fn sleep(&mut self, ctx: &mut ExecCtx<'_, R>) {
        self.var.remint(ctx);
        self.stop();
        self.inbox.close();
        self.inbox = Arc::default();
        self.handler.sleep(ctx);
        if let Some(l) = &self.listening {
            l.conns.close();
        }
        self.slept.set();
        self.out = TagValue::phantom();
    }
}
