use crate::{
    Halves, StreamKind, get_stream,
    serve::{Post, Running, Serve, Service, max_connections},
    stream_of, wrap_tcp,
};
use arcstr::ArcStr;
use compact_str::format_compact;
use graphix_compiler::errf;
use graphix_package_core::{
    CachedArgsAsync, CachedVals, EvalCachedAsync, Held, Release, Reply,
};
use netidx_value::Value;
use std::sync::Arc;
use tokio::{
    net::TcpStream,
    sync::{oneshot, watch},
};

#[derive(Debug, Default)]
pub(crate) struct TcpConnectEv;

impl EvalCachedAsync for TcpConnectEv {
    type Args = ArcStr;

    const NAME: &str = "sys_tcp_connect";
    // CR claude for eric: [bug/medium] Because connect is not cancel-safe, a connect
    // still in flight when its arm sleeps runs on, and the Fifo site's next connect
    // waits for it (CachedArgsAsync::waits_on_old). Yet its reply is dropped unanswered
    // when it comes, so nothing it 'already did' survives. A connect to a host that
    // drops SYNs holds the woken site's connect to a live listener for the OS connect
    // timeout (about 127 s on Linux): the repro sees nothing in 60 s, against an answer
    // in 1 ms when the first address is live. TcpListenEv is the same case. Decide
    // whether connect and listen become cancel-safe (an aborted connect closes its
    // socket, which is what happens to an unanswered one anyway), and drop 'a
    // connection or a bound listener' from the rationale in
    // design/async_sleep_outputs.md. probe:
    // design/review-2026-11-16/repro/sys-io-connect-held-after-sleep.sh (sys-io-05)
    // 2026-11-29 claude: TcpListenEv is gone: `sys::tcp::listen` and `accept` were
    // replaced by `sys::tcp::serve` (Eric, 11-29), whose socket is bound in the node,
    // not by an async call. The finding stands for connect.
    const CANCEL_SAFE: bool = false;

    fn prepare_args(&mut self, cached: &CachedVals) -> Option<Self::Args> {
        cached.get::<ArcStr>(0)
    }

    fn eval(addr: Self::Args) -> impl Future<Output = Value> + Send {
        async move {
            match TcpStream::connect(&*addr).await {
                Ok(stream) => wrap_tcp(StreamKind::tcp(stream)),
                Err(e) => errf!("TCPError", "connect to {addr} failed: {e}"),
            }
        }
    }
}

pub(crate) type TcpConnect = CachedArgsAsync<TcpConnectEv>;

#[derive(Debug, Default)]
pub(crate) struct TcpShutdownEv;

impl EvalCachedAsync for TcpShutdownEv {
    type Args = Arc<Halves>;

    const NAME: &str = "sys_tcp_shutdown";

    fn prepare_args(&mut self, cached: &CachedVals) -> Option<Self::Args> {
        get_stream(cached, 0)
    }

    fn eval(stream: Self::Args) -> impl Future<Output = Value> + Send {
        async move {
            use tokio::io::AsyncWriteExt;
            stream
                .on_writer(
                    |_, text| errf!("TCPError", "{text}"),
                    "shutdown",
                    async |s| s.shutdown().await,
                )
                .await
                .map_or_else(|e| e, |()| Value::Null)
        }
    }
}

pub(crate) type TcpShutdown = CachedArgsAsync<TcpShutdownEv>;

fn fc_peer_addr(args: &[Value]) -> Option<Value> {
    Some(match stream_of(&args[0])?.addrs() {
        Some((peer, _)) => Value::String(format_compact!("{peer}").as_str().into()),
        None => errf!("TCPError", "peer_addr: not a socket"),
    })
}

graphix_package_core::fast_builtin!(pub(crate) TcpPeerAddr, TcpPeerAddrEv, "sys_tcp_peer_addr", fc_peer_addr);

fn fc_local_addr(args: &[Value]) -> Option<Value> {
    Some(match stream_of(&args[0])?.addrs() {
        Some((_, local)) => Value::String(format_compact!("{local}").as_str().into()),
        None => errf!("TCPError", "local_addr: not a socket"),
    })
}

graphix_package_core::fast_builtin!(pub(crate) TcpLocalAddr, TcpLocalAddrEv, "sys_tcp_local_addr", fc_local_addr);

#[derive(Debug, Clone)]
struct ServerValue {
    inner: Arc<Running>,
}

graphix_package_core::impl_abstract_arc!(
    ServerValue,
    static SERVER_WRAPPER = "sys::tcp::Server"
);

/// A connection's tie to its handler's instance, which lives as long as
/// the connection: a handler's values are no answer, so the instance is
/// held past them until the connection lets go. Dropped, the instance is
/// gone (it raised, or the server stopped it) and the connection closes.
#[derive(Debug)]
pub(crate) struct Conn(oneshot::Sender<Release>);

impl Reply for Conn {
    fn reply(self, _: Value) {}

    fn reply_held(self, _: Value) -> Option<Held> {
        let (held, release) = Held::new();
        self.0.send(release).is_ok().then_some(held)
    }

    fn raised(self, e: Value) {
        log::error!(
            target: graphix_compiler::FAILURE_TARGET,
            "a tcp handler raised: {}",
            graphix_compiler::typ::Naked(&e)
        )
    }

    /// The stream was closed, or the server is closing its connections.
    fn abandoned(&self) -> bool {
        self.0.is_closed()
    }
}

#[derive(Debug)]
pub(crate) struct Tcp;

impl Service for Tcp {
    type Asker = Conn;
    type Settings = ();

    const NAME: &str = "sys_tcp_serve";
    const TAG: &str = "TCPError";
    const SETTINGS: usize = 1;

    fn settings(args: &[Value]) -> Result<(usize, ()), Value> {
        Ok((max_connections(Self::TAG, &args[0])?, ()))
    }

    /// The connection is the program's: it is posted as a stream, and
    /// it ends when the program closes the stream, when its handler's
    /// instance is gone, or with the server. Its end ends the instance.
    async fn connection(
        stream: TcpStream,
        (): (),
        mut post: Post<Conn>,
        mut closing: watch::Receiver<bool>,
    ) {
        let conn = wrap_tcp(StreamKind::tcp(stream));
        let Some(stream) = stream_of(&conn) else { return };
        let (tie, mut held) = oneshot::channel();
        if !post.ask(conn, Conn(tie)) {
            return;
        }
        // the instance's hold, from its handler's first value on
        let mut release = None;
        loop {
            tokio::select! {
                hold = &mut held, if release.is_none() => match hold {
                    Ok(hold) => release = Some(hold),
                    Err(_) => break,
                },
                () = stream.closed() => break,
                _ = closing.wait_for(|closing| *closing) => break,
            }
        }
        // let go before the wake, so the cycle it starts sees the connection gone
        held.close();
        drop(release);
        post.left();
        let _ = stream.close().await;
    }

    fn value(server: Arc<Running>) -> Value {
        SERVER_WRAPPER.wrap(ServerValue { inner: server })
    }
}

pub(crate) type TcpServe<R> = Serve<R, Tcp>;

fn fc_server_addr(args: &[Value]) -> Option<Value> {
    let Value::Abstract(a) = &args[0] else { return None };
    let addr = a.downcast_ref::<ServerValue>()?.inner.addr();
    Some(Value::String(format_compact!("{addr}").as_str().into()))
}

graphix_package_core::fast_builtin!(pub(crate) TcpServerAddr, TcpServerAddrEv, "sys_tcp_server_addr", fc_server_addr);

graphix_package_core::unit_image_state!(TcpConnectEv, TcpShutdownEv);
