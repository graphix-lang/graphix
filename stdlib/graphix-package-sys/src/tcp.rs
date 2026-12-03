use crate::{
    AnyStream, Stream, StreamKind, TcpMark,
    serve::{Post, Running, Serve, Service, max_connections},
    stream_of, wrap_tcp,
};
use arcstr::{ArcStr, literal};
use compact_str::format_compact;
use graphix_derive::builtin;
use graphix_package_core::{Held, Release, Reply};
use netidx_derive::IntoValue;
use netidx_value::Value;
use std::{ops::Range, sync::Arc};
use tokio::{
    net::TcpStream,
    sync::{oneshot, watch},
};

#[derive(Debug, IntoValue)]
#[value(shape = "graphix_compiler::rep::GraphixShape")]
pub(crate) enum TcpError {
    TCPError(ArcStr),
}

// CR claude for claude: [bug/medium] Because connect is not cancel-safe, a connect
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
// 2026-12-02 claude: Eric ruled (2026-12-02, D85 Q17.2a): make `sys::tcp::connect`
// `CANCEL_SAFE = true` and update `design/async_sleep_outputs.md`.
#[builtin(cancel_safe = false)]
pub(crate) async fn sys_tcp_connect(addr: ArcStr) -> Result<Stream<TcpMark>, TcpError> {
    let stream = TcpStream::connect(&*addr).await.map_err(|e| {
        TcpError::TCPError(
            format_compact!("connect to {addr} failed: {e}").as_str().into(),
        )
    })?;
    Ok(Stream::new(StreamKind::tcp(stream)))
}

#[builtin]
pub(crate) async fn sys_tcp_shutdown(s: AnyStream) -> Result<(), TcpError> {
    use tokio::io::AsyncWriteExt;
    s.on_writer(
        |_, text| TcpError::TCPError(format_compact!("{text}").as_str().into()),
        "shutdown",
        async |w| w.shutdown().await,
    )
    .await
}

#[builtin]
pub(crate) fn sys_tcp_peer_addr(s: AnyStream) -> Result<ArcStr, TcpError> {
    match s.addrs() {
        Some((peer, _)) => Ok(format_compact!("{peer}").as_str().into()),
        None => Err(TcpError::TCPError(literal!("peer_addr: not a socket"))),
    }
}

#[builtin]
pub(crate) fn sys_tcp_local_addr(s: AnyStream) -> Result<ArcStr, TcpError> {
    match s.addrs() {
        Some((_, local)) => Ok(format_compact!("{local}").as_str().into()),
        None => Err(TcpError::TCPError(literal!("local_addr: not a socket"))),
    }
}

#[derive(Debug, Clone)]
pub(crate) struct ServerValue {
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

    const NAME: &str = crate::sig::sys_tcp_serve::NAME;
    const TAG: &str = "TCPError";
    const ARITY: usize = crate::sig::sys_tcp_serve::ARITY;
    const ADDR: usize = crate::sig::sys_tcp_serve::index::addr;
    const SETTINGS: Range<usize> = crate::sig::sys_tcp_serve::index::max_connections
        ..crate::sig::sys_tcp_serve::end::max_connections;
    const HANDLER: usize = crate::sig::sys_tcp_serve::index::handler;

    fn settings(args: &[Value]) -> Result<(usize, ()), Value> {
        use crate::sig::sys_tcp_serve::index as a;
        let max = &args[a::max_connections - Self::SETTINGS.start];
        Ok((max_connections(Self::TAG, max)?, ()))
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
        ServerValue { inner: server }.into()
    }
}

pub(crate) type TcpServe = Serve<Tcp>;

#[builtin]
pub(crate) fn sys_tcp_server_addr(server: &ServerValue) -> ArcStr {
    format_compact!("{}", server.inner.addr()).as_str().into()
}
