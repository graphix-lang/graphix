#![doc(
    html_logo_url = "https://graphix-lang.github.io/graphix/graphix-icon.svg",
    html_favicon_url = "https://graphix-lang.github.io/graphix/graphix-icon.svg"
)]
use arcstr::ArcStr;
use bytes::{Buf, BufMut, Bytes, BytesMut};
use compact_str::CompactString;
use graphix_compiler::{
    Apply, BuiltIn, CompileCtx, ExecCtx, Node, Scope, TagValue, effects::Effect,
    expr::ExprId, image::ImageBuf, typ::FnType,
};
use graphix_derive::builtin;
use graphix_package_core::{CachedVals, ProgramArgs, seam_tick};
use netidx_core::pack::{Pack, PackError};
use netidx_derive::{FromValue, IntoValue};
use netidx_value::{FromValue, PBytes, Value};
use poolshark::{global::GPooled, local::LPooled};
use std::{
    any::Any,
    cell::RefCell,
    cmp::Ordering,
    collections::VecDeque,
    hash::{Hash, Hasher},
    io::{ErrorKind, Result as IoResult},
    marker::PhantomData,
    mem,
    ops::{Deref, DerefMut},
    path::{Path, PathBuf},
    pin::Pin,
    sync::{
        Arc, LazyLock, OnceLock,
        atomic::{AtomicBool, Ordering as AtomicOrdering},
    },
    task::{Context, Poll},
    time::Duration,
};
use tempfile::TempDir;
use tokio::{
    io::{AsyncRead, AsyncWrite, AsyncWriteExt, ReadBuf, ReadHalf, WriteHalf},
    sync::{Mutex, MutexGuard, Notify, watch as tokio_watch},
};

pub(crate) mod dir;
pub(crate) mod dirs_mod;
pub(crate) mod fed;
pub(crate) mod fs;
pub(crate) mod io;
pub mod loader;
pub(crate) mod memory;
pub(crate) mod metadata;
pub(crate) mod net;
pub mod netstate;
pub(crate) mod process;
pub mod serve;
pub(crate) mod tcp;
pub(crate) mod time;
pub(crate) mod tls;
pub mod typed;
pub(crate) mod watch;

/// A stream with the bytes read ahead of its reader in front of it: what
/// a fill showed (`shown`, shared with whoever it was shown to), then what
/// an interrupted reader left (`pending` past `consumed`).
#[derive(Debug)]
pub struct BufferedRead<S> {
    stream: S,
    shown: Bytes,
    pending: GPooled<Vec<u8>>,
    consumed: usize,
    /// Bytes at the front of `pending[consumed..]` already scanned and known
    /// to contain no `b'\n'`.
    scanned: usize,
}

impl<S> BufferedRead<S> {
    fn new(stream: S, pending: GPooled<Vec<u8>>) -> Self {
        Self { stream, shown: Bytes::new(), pending, consumed: 0, scanned: 0 }
    }

    fn compact(&mut self) {
        self.pending.drain(..self.consumed);
        self.consumed = 0;
    }

    /// How many bytes are read ahead.
    fn held(&self) -> usize {
        self.shown.len() + self.pending.len() - self.consumed
    }

    /// Move everything read ahead into `pending`, for a reader that edits
    /// it in place.
    fn settle(&mut self) {
        self.compact();
        if !self.shown.is_empty() {
            let shown = mem::take(&mut self.shown);
            self.pending.splice(0..0, shown.iter().copied());
            self.scanned = 0;
        }
    }

    /// Everything read ahead, as bytes shared with the stream: none are
    /// taken, and none are copied unless a reader left some behind what
    /// was shown before.
    fn show(&mut self) -> Bytes {
        self.compact();
        if !self.pending.is_empty() {
            let pending = mem::take(&mut *self.pending);
            self.scanned = 0;
            self.shown = match self.shown.is_empty() {
                true => Bytes::from(pending),
                false => {
                    let mut all =
                        BytesMut::with_capacity(self.shown.len() + pending.len());
                    all.extend_from_slice(&self.shown);
                    all.extend_from_slice(&pending);
                    all.freeze()
                }
            };
        }
        self.shown.clone()
    }

    /// Take the first `n` bytes read ahead; false, taking none, where
    /// fewer are held.
    fn consume(&mut self, n: usize) -> bool {
        if n > self.held() {
            return false;
        }
        let shown = n.min(self.shown.len());
        self.take_shown(shown);
        let take_pending = n - shown;
        self.consumed += take_pending;
        self.scanned = self.scanned.saturating_sub(take_pending);
        true
    }

    /// An emptied `shown` lets go of the buffer it was a view of.
    fn take_shown(&mut self, n: usize) {
        self.shown.advance(n);
        if self.shown.is_empty() {
            self.shown = Bytes::new()
        }
    }

    /// Put `bytes` back in front of what has not been read.
    fn unread(&mut self, bytes: &[u8]) {
        self.settle();
        self.pending.splice(0..0, bytes.iter().copied());
        self.scanned = 0;
    }

    fn into_parts(mut self) -> (S, GPooled<Vec<u8>>) {
        self.settle();
        (self.stream, self.pending)
    }
}

impl<S: AsyncRead + Unpin> BufferedRead<S> {
    /// Read up to `n` more bytes behind everything read ahead: how many
    /// came, none at the end of the stream.
    async fn read_more(&mut self, n: usize) -> IoResult<usize> {
        use tokio::io::AsyncReadExt;
        self.settle();
        self.pending.reserve(n);
        self.stream.read_buf(&mut (&mut *self.pending).limit(n)).await
    }
}

impl<S: AsyncRead + Unpin> AsyncRead for BufferedRead<S> {
    fn poll_read(
        self: Pin<&mut Self>,
        cx: &mut Context<'_>,
        buf: &mut ReadBuf<'_>,
    ) -> Poll<IoResult<()>> {
        let this = self.get_mut();
        if !this.shown.is_empty() {
            let n = buf.remaining().min(this.shown.len());
            buf.put_slice(&this.shown[..n]);
            this.take_shown(n);
            Poll::Ready(Ok(()))
        } else if this.consumed < this.pending.len() {
            let n = buf.remaining().min(this.pending.len() - this.consumed);
            buf.put_slice(&this.pending[this.consumed..this.consumed + n]);
            this.consumed += n;
            this.scanned = this.scanned.saturating_sub(n);
            if this.consumed == this.pending.len() {
                this.pending.clear();
                this.consumed = 0;
                this.scanned = 0;
            }
            Poll::Ready(Ok(()))
        } else {
            Pin::new(&mut this.stream).poll_read(cx, buf)
        }
    }
}

impl<S: AsyncWrite + Unpin> AsyncWrite for BufferedRead<S> {
    fn poll_write(
        self: Pin<&mut Self>,
        cx: &mut Context<'_>,
        buf: &[u8],
    ) -> Poll<IoResult<usize>> {
        Pin::new(&mut self.get_mut().stream).poll_write(cx, buf)
    }

    fn poll_flush(self: Pin<&mut Self>, cx: &mut Context<'_>) -> Poll<IoResult<()>> {
        Pin::new(&mut self.get_mut().stream).poll_flush(cx)
    }

    fn poll_shutdown(self: Pin<&mut Self>, cx: &mut Context<'_>) -> Poll<IoResult<()>> {
        Pin::new(&mut self.get_mut().stream).poll_shutdown(cx)
    }

    fn poll_write_vectored(
        self: Pin<&mut Self>,
        cx: &mut Context<'_>,
        bufs: &[std::io::IoSlice<'_>],
    ) -> Poll<IoResult<usize>> {
        Pin::new(&mut self.get_mut().stream).poll_write_vectored(cx, bufs)
    }

    fn is_write_vectored(&self) -> bool {
        self.stream.is_write_vectored()
    }
}

/// What a stream reads from and writes to: any tokio IO object.
trait Io: AsyncRead + AsyncWrite + Any + Send + Unpin {}

impl<T: AsyncRead + AsyncWrite + Any + Send + Unpin> Io for T {}

/// The IO object behind a stream handle, of whatever type the package
/// that made the stream gave it. The handle's Graphix type and its trait
/// impls decide which operations are legal; an operation on the whole
/// object (a seek, a TLS upgrade) asks for the type it needs.
pub struct StreamKind {
    io: Box<dyn Io>,
    /// The (peer, local) addresses of the socket the object is over.
    addrs: Option<(std::net::SocketAddr, std::net::SocketAddr)>,
    /// What the stream's maker shares with the builtins of its type.
    shared: Option<Arc<dyn Any + Send + Sync>>,
}

impl std::fmt::Debug for StreamKind {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("StreamKind").field("addrs", &self.addrs).finish()
    }
}

/// An object that only reads: a write to it is refused.
struct ReadOnly<R>(R);

/// An object that only writes: a read of it is refused.
struct WriteOnly<W>(W);

impl StreamKind {
    /// A stream that reads and writes `io`.
    pub fn duplex(io: impl AsyncRead + AsyncWrite + Any + Send + Unpin) -> Self {
        Self { io: Box::new(io), addrs: None, shared: None }
    }

    /// The stream with `shared` beside it, which a builtin given the
    /// handle reads with no lock ([`Halves::shared`]).
    pub fn sharing(mut self, shared: Arc<dyn Any + Send + Sync>) -> Self {
        self.shared = Some(shared);
        self
    }

    /// A stream that reads `io`.
    pub fn reader(io: impl AsyncRead + Any + Send + Unpin) -> Self {
        Self::duplex(ReadOnly(io))
    }

    /// A stream that writes `io`.
    pub fn writer(io: impl AsyncWrite + Any + Send + Unpin) -> Self {
        Self::duplex(WriteOnly(io))
    }

    fn socket(
        tcp: &tokio::net::TcpStream,
    ) -> Option<(std::net::SocketAddr, std::net::SocketAddr)> {
        Some((tcp.peer_addr().ok()?, tcp.local_addr().ok()?))
    }

    pub(crate) fn tcp(tcp: tokio::net::TcpStream) -> Self {
        let addrs = Self::socket(&tcp);
        Self { io: Box::new(tcp), addrs, shared: None }
    }

    pub(crate) fn tls(
        tls: tokio_rustls::TlsStream<BufferedRead<tokio::net::TcpStream>>,
    ) -> Self {
        let addrs = Self::socket(&tls.get_ref().0.stream);
        Self { io: Box::new(tls), addrs, shared: None }
    }

    /// The object, if it is a `T`.
    pub fn downcast_ref<T: Any>(&self) -> Option<&T> {
        (&*self.io as &dyn Any).downcast_ref()
    }

    /// The object, if it is a `T`.
    pub fn downcast_mut<T: Any>(&mut self) -> Option<&mut T> {
        (&mut *self.io as &mut dyn Any).downcast_mut()
    }

    /// The object taken out, if it is a `T`; else the stream as it was.
    pub fn downcast<T: Any>(self) -> Result<T, Self> {
        let Self { io, addrs, shared } = self;
        match (&*io as &dyn Any).is::<T>() {
            true => {
                let io: Box<dyn Any> = io;
                Ok(*io.downcast::<T>().unwrap())
            }
            false => Err(Self { io, addrs, shared }),
        }
    }
}

impl AsyncRead for StreamKind {
    fn poll_read(
        self: Pin<&mut Self>,
        cx: &mut Context<'_>,
        buf: &mut ReadBuf<'_>,
    ) -> Poll<IoResult<()>> {
        Pin::new(&mut *self.get_mut().io).poll_read(cx, buf)
    }
}

impl AsyncWrite for StreamKind {
    fn poll_write(
        self: Pin<&mut Self>,
        cx: &mut Context<'_>,
        buf: &[u8],
    ) -> Poll<IoResult<usize>> {
        Pin::new(&mut *self.get_mut().io).poll_write(cx, buf)
    }

    fn poll_flush(self: Pin<&mut Self>, cx: &mut Context<'_>) -> Poll<IoResult<()>> {
        Pin::new(&mut *self.get_mut().io).poll_flush(cx)
    }

    fn poll_shutdown(self: Pin<&mut Self>, cx: &mut Context<'_>) -> Poll<IoResult<()>> {
        Pin::new(&mut *self.get_mut().io).poll_shutdown(cx)
    }
}

impl<R: AsyncRead + Unpin> AsyncRead for ReadOnly<R> {
    fn poll_read(
        self: Pin<&mut Self>,
        cx: &mut Context<'_>,
        buf: &mut ReadBuf<'_>,
    ) -> Poll<IoResult<()>> {
        Pin::new(&mut self.get_mut().0).poll_read(cx, buf)
    }
}

impl<R: Unpin> AsyncWrite for ReadOnly<R> {
    fn poll_write(
        self: Pin<&mut Self>,
        _cx: &mut Context<'_>,
        _buf: &[u8],
    ) -> Poll<IoResult<usize>> {
        Poll::Ready(Err(std::io::Error::new(
            ErrorKind::Unsupported,
            "cannot write to read-only stream",
        )))
    }

    fn poll_flush(self: Pin<&mut Self>, _cx: &mut Context<'_>) -> Poll<IoResult<()>> {
        Poll::Ready(Ok(()))
    }

    fn poll_shutdown(self: Pin<&mut Self>, _cx: &mut Context<'_>) -> Poll<IoResult<()>> {
        Poll::Ready(Ok(()))
    }
}

impl<W: Unpin> AsyncRead for WriteOnly<W> {
    fn poll_read(
        self: Pin<&mut Self>,
        _cx: &mut Context<'_>,
        _buf: &mut ReadBuf<'_>,
    ) -> Poll<IoResult<()>> {
        Poll::Ready(Err(std::io::Error::new(
            ErrorKind::Unsupported,
            "cannot read from write-only stream",
        )))
    }
}

impl<W: AsyncWrite + Unpin> AsyncWrite for WriteOnly<W> {
    fn poll_write(
        self: Pin<&mut Self>,
        cx: &mut Context<'_>,
        buf: &[u8],
    ) -> Poll<IoResult<usize>> {
        Pin::new(&mut self.get_mut().0).poll_write(cx, buf)
    }

    fn poll_flush(self: Pin<&mut Self>, cx: &mut Context<'_>) -> Poll<IoResult<()>> {
        Pin::new(&mut self.get_mut().0).poll_flush(cx)
    }

    fn poll_shutdown(self: Pin<&mut Self>, cx: &mut Context<'_>) -> Poll<IoResult<()>> {
        Pin::new(&mut self.get_mut().0).poll_shutdown(cx)
    }
}

/// A stream's bytes, `size` at most at once, to its end: what a package
/// hands to a library that takes a stream of chunks.
pub fn chunks(
    stream: Arc<Halves>,
    size: usize,
) -> impl futures::Stream<Item = IoResult<Bytes>> + Send + 'static {
    futures::stream::try_unfold(stream, move |stream| async move {
        let chunk = stream.read_chunk(size).await?;
        Ok((!chunk.is_empty()).then(|| (chunk, stream)))
    })
}

/// A stream of chunks read as bytes: what a package makes a stream of
/// where a library gives it chunks ([`StreamKind::reader`]).
pub struct Chunks<S> {
    chunks: S,
    held: Bytes,
}

impl<S> Chunks<S> {
    pub fn new(chunks: S) -> Self {
        Self { chunks, held: Bytes::new() }
    }
}

impl<S: futures::Stream<Item = IoResult<Bytes>> + Unpin> AsyncRead for Chunks<S> {
    fn poll_read(
        self: Pin<&mut Self>,
        cx: &mut Context<'_>,
        buf: &mut ReadBuf<'_>,
    ) -> Poll<IoResult<()>> {
        let this = self.get_mut();
        loop {
            if !this.held.is_empty() {
                let n = buf.remaining().min(this.held.len());
                buf.put_slice(&this.held.split_to(n));
                return Poll::Ready(Ok(()));
            }
            match std::task::ready!(Pin::new(&mut this.chunks).poll_next(cx)) {
                Some(Ok(chunk)) => this.held = chunk,
                Some(Err(e)) => return Poll::Ready(Err(e)),
                None => return Poll::Ready(Ok(())),
            }
        }
    }
}

/// An abstract value that is a stream. Every stream type registers it
/// ([`netidx_value::abstract_type::AbstractWrapper::register_trait`]), so a
/// builtin of any package reads the handle of a stream of any other.
pub trait StreamHandle: Send + Sync {
    fn halves(&self) -> &Arc<Halves>;
}

/// The trait object type a stream is registered and asked for as.
pub type DynStream = dyn StreamHandle;

/// The stream behind `v`, whatever type of handle it is: the Graphix type
/// and its trait impls decide which operations are legal.
pub fn stream_of(v: &Value) -> Option<Arc<Halves>> {
    let Value::Abstract(a) = v else { return None };
    Some(a.as_dyn::<DynStream>()?.halves().clone())
}

/// A builtin's parameter for a stream of whatever type: the Graphix
/// type and its trait impls found the operation legal on it.
#[derive(Debug, Clone)]
pub struct AnyStream(pub Arc<Halves>);

impl Deref for AnyStream {
    type Target = Arc<Halves>;

    fn deref(&self) -> &Arc<Halves> {
        &self.0
    }
}

impl FromValue for AnyStream {
    fn from_value(v: Value) -> anyhow::Result<Self> {
        stream_of(&v).map(Self).ok_or_else(|| anyhow::anyhow!("not a stream"))
    }
}

#[derive(Debug, Clone, Copy)]
enum Half {
    Read,
    Write,
}

#[derive(Debug, Default)]
struct TurnQueue {
    next: u64,
    queue: VecDeque<u64>,
}

impl TurnQueue {
    fn take(&mut self) -> u64 {
        let id = self.next;
        self.next += 1;
        self.queue.push_back(id);
        id
    }

    fn is_front(&self, id: u64) -> bool {
        self.queue.front().copied() == Some(id)
    }

    fn release(&mut self, id: u64) -> bool {
        let was_front = self.is_front(id);
        if was_front {
            self.queue.pop_front();
        } else if let Some(pos) = self.queue.iter().position(|x| *x == id) {
            self.queue.remove(pos);
        }
        was_front
    }
}

#[derive(Debug, Default)]
struct TurnQueues {
    r: TurnQueue,
    w: TurnQueue,
}

/// One operation's place in a stream half's turn queue, taken synchronously
/// when the call is issued and released on drop so cancelled calls never
/// stall those behind them.
#[derive(Debug)]
pub(crate) struct HalfTurn {
    stream: Arc<Halves>,
    half: Half,
    id: u64,
}

impl HalfTurn {
    pub(crate) async fn wait(&self) {
        let notify = match self.half {
            Half::Read => &self.stream.r_turn_changed,
            Half::Write => &self.stream.w_turn_changed,
        };
        loop {
            let notified = notify.notified();
            tokio::pin!(notified);
            notified.as_mut().enable();
            let ready = {
                let turns = self.stream.turns.lock();
                match self.half {
                    Half::Read => turns.r.is_front(self.id),
                    Half::Write => turns.w.is_front(self.id),
                }
            };
            if ready {
                return;
            }
            notified.await;
        }
    }
}

impl Drop for HalfTurn {
    fn drop(&mut self) {
        let wake = {
            let mut turns = self.stream.turns.lock();
            match self.half {
                Half::Read => turns.r.release(self.id),
                Half::Write => turns.w.release(self.id),
            }
        };
        if wake {
            match self.half {
                Half::Read => self.stream.r_turn_changed.notify_waiters(),
                Half::Write => self.stream.w_turn_changed.notify_waiters(),
            }
        }
    }
}

/// A stream carrying a read-half turn taken synchronously when the call is
/// issued.
#[derive(Debug)]
pub(crate) struct ReadStream {
    stream: Arc<Halves>,
    turn: HalfTurn,
}

impl ReadStream {
    pub(crate) fn from_halves(stream: Arc<Halves>) -> Self {
        let turn = stream.read_turn();
        Self { stream, turn }
    }

    pub(crate) fn ticket(&self) -> Arc<ReadTicket> {
        self.stream.ticket()
    }

    pub(crate) async fn on_reader<T, E>(
        &self,
        fail: Fail<E>,
        what: &str,
        op: impl AsyncFnOnce(&mut BufferedRead<ReadHalf<StreamKind>>) -> IoResult<T>,
    ) -> Result<T, E> {
        self.turn.wait().await;
        self.stream.on_reader(fail, what, op).await
    }
}

impl FromValue for ReadStream {
    fn from_value(v: Value) -> anyhow::Result<Self> {
        stream_of(&v)
            .map(Self::from_halves)
            .ok_or_else(|| anyhow::anyhow!("not a stream"))
    }
}

/// A stream carrying a write-half turn taken synchronously when the call is
/// issued.
#[derive(Debug)]
pub(crate) struct WriteStream {
    stream: Arc<Halves>,
    turn: HalfTurn,
}

impl WriteStream {
    #[cfg(test)]
    pub(crate) fn from_halves(stream: Arc<Halves>) -> Self {
        let turn = stream.write_turn();
        Self { stream, turn }
    }

    pub(crate) async fn on_writer<T, E>(
        &self,
        fail: Fail<E>,
        what: &str,
        op: impl AsyncFnOnce(&mut WriteHalf<StreamKind>) -> IoResult<T>,
    ) -> Result<T, E> {
        self.turn.wait().await;
        self.stream.on_writer(fail, what, op).await
    }
}

impl FromValue for WriteStream {
    fn from_value(v: Value) -> anyhow::Result<Self> {
        stream_of(&v)
            .map(|stream| {
                let turn = stream.write_turn();
                Self { stream, turn }
            })
            .ok_or_else(|| anyhow::anyhow!("not a stream"))
    }
}

/// A stream carrying both halves' turns taken atomically when the call is
/// issued so whole-stream operations stay ordered with reads, writes and
/// each other without inverting lock order across threads.
#[derive(Debug)]
pub(crate) struct WholeStream {
    stream: Arc<Halves>,
    read: HalfTurn,
    write: HalfTurn,
}

impl WholeStream {
    pub(crate) fn from_halves(stream: Arc<Halves>) -> Self {
        let (read, write) = stream.whole_turn();
        Self { stream, read, write }
    }

    async fn wait_turns(&self) {
        self.read.wait().await;
        self.write.wait().await;
    }

    pub(crate) async fn take(&self) -> Option<Whole<'_>> {
        self.wait_turns().await;
        self.stream.take().await
    }

    pub(crate) async fn take_stopping_lines(&self) -> Option<Whole<'_>> {
        self.wait_turns().await;
        self.stream.stop_lines();
        self.stream.take().await
    }

    /// Wait for writes queued ahead of this close (up to `CLOSE_SHUTDOWN`),
    /// then cancel any remaining readers/writers and release both halves;
    /// reads and writes queued after this close stay behind its turns until
    /// closing finishes.
    pub(crate) async fn close(self) -> IoResult<()> {
        let waited = tokio::time::timeout(CLOSE_SHUTDOWN, self.write.wait()).await;
        let closed = self.stream.close().await;
        drop(self.write);
        drop(self.read);
        match (waited, closed) {
            (_, Err(e)) => Err(e),
            (Err(_), Ok(())) => Err(ErrorKind::TimedOut.into()),
            (Ok(()), Ok(())) => Ok(()),
        }
    }
}

impl FromValue for WholeStream {
    fn from_value(v: Value) -> anyhow::Result<Self> {
        stream_of(&v)
            .map(Self::from_halves)
            .ok_or_else(|| anyhow::anyhow!("not a stream"))
    }
}

/// Which type of stream a handle is.
///
/// One representation, a nominal Graphix type for each mark
/// (`sys::fs::File`, `sys::tcp::TcpStream`, a type per direction of
/// `sys::process::Child*` and `sys::io::Std*`, a stream type of another
/// package): the io code is shared, each type carries the trait impls
/// that say what it can do, so a read of a write-only stream is a type
/// error, and the marker is what the abstract registry keys a UUID on.
pub trait StreamMark: 'static + Send + Sync + Sized {
    /// The type's canonical Graphix path. Its UUID is derived from it
    /// ([`abstract_uuid`]), so a type test (`File as f`) recognizes
    /// the value by the path alone.
    const PATH: &'static str;

    fn wrap(s: Stream<Self>) -> Value;
}

impl<K: StreamMark> From<Stream<K>> for Value {
    fn from(s: Stream<K>) -> Self {
        K::wrap(s)
    }
}

/// How long a close waits for its stream's shutdown.
const CLOSE_SHUTDOWN: Duration = Duration::from_secs(5);

/// A stream's read and write halves, locked apart so a read waiting on
/// its peer never holds up a write. An operation on the whole stream (a
/// seek, a TLS upgrade) takes both halves, the read half first. A half is
/// `None` once closed.
pub struct Halves {
    closing: AtomicBool,
    closed: Notify,
    turns: parking_lot::Mutex<TurnQueues>,
    r_turn_changed: Notify,
    w_turn_changed: Notify,
    r: Mutex<Option<BufferedRead<ReadHalf<StreamKind>>>>,
    /// Bytes a read took that its site never answered, oldest first: the
    /// next taker of the read half reads them before the stream.
    unread: parking_lot::Mutex<GPooled<Vec<u8>>>,
    /// Reads that took bytes whose fate (answered, or given back to
    /// `unread`) is not settled yet: the next taker waits for them.
    unsettled: std::sync::atomic::AtomicUsize,
    settled: Notify,
    stop_lines: OnceLock<tokio_watch::Sender<()>>,
    w: Mutex<Option<WriteHalf<StreamKind>>>,
    /// A socket's (peer, local) addresses, read when it was made.
    addrs: Option<(std::net::SocketAddr, std::net::SocketAddr)>,
    shared: Option<Arc<dyn Any + Send + Sync>>,
}

impl std::fmt::Debug for Halves {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("Halves").field("addrs", &self.addrs).finish()
    }
}

/// Holds both halves while an operation borrows the whole stream.
pub(crate) struct Whole<'a> {
    r: MutexGuard<'a, Option<BufferedRead<ReadHalf<StreamKind>>>>,
    w: MutexGuard<'a, Option<WriteHalf<StreamKind>>>,
    kind: Option<(StreamKind, GPooled<Vec<u8>>)>,
}

impl Whole<'_> {
    pub(crate) fn buffered_len(&self) -> usize {
        self.kind.as_ref().unwrap().1.len()
    }

    pub(crate) fn into_tcp(mut self) -> Option<BufferedRead<tokio::net::TcpStream>> {
        match self.kind.take()? {
            (kind, pending) => match kind.downcast::<tokio::net::TcpStream>() {
                Ok(tcp) => Some(BufferedRead::new(tcp, pending)),
                Err(kind) => {
                    self.kind = Some((kind, pending));
                    None
                }
            },
        }
    }
}

impl Deref for Whole<'_> {
    type Target = StreamKind;

    fn deref(&self) -> &Self::Target {
        &self.kind.as_ref().unwrap().0
    }
}

impl DerefMut for Whole<'_> {
    /// Mutable whole-stream access invalidates bytes read ahead.
    fn deref_mut(&mut self) -> &mut Self::Target {
        let (kind, pending) = self.kind.as_mut().unwrap();
        pending.clear();
        kind
    }
}

impl Drop for Whole<'_> {
    /// Put back what [Halves::take] took, unless the stream was consumed.
    fn drop(&mut self) {
        if let Some((kind, pending)) = self.kind.take() {
            let (r, w) = tokio::io::split(kind);
            *self.r = Some(BufferedRead::new(r, pending));
            *self.w = Some(w);
        }
    }
}

impl Halves {
    fn new(kind: StreamKind) -> Self {
        let (addrs, shared) = (kind.addrs, kind.shared.clone());
        let (r, w) = tokio::io::split(kind);
        Self {
            closing: AtomicBool::new(false),
            closed: Notify::new(),
            turns: parking_lot::Mutex::new(TurnQueues::default()),
            r_turn_changed: Notify::new(),
            w_turn_changed: Notify::new(),
            r: Mutex::new(Some(BufferedRead::new(r, GPooled::take()))),
            unread: parking_lot::Mutex::new(GPooled::take()),
            unsettled: std::sync::atomic::AtomicUsize::new(0),
            settled: Notify::new(),
            stop_lines: OnceLock::new(),
            w: Mutex::new(Some(w)),
            addrs,
            shared,
        }
    }

    pub(crate) async fn until_closed<T>(
        &self,
        read: impl Future<Output = IoResult<T>>,
    ) -> IoResult<T> {
        let closed = self.closed.notified();
        tokio::pin!(closed);
        closed.as_mut().enable();
        if self.closing.load(AtomicOrdering::Acquire) {
            return Err(ErrorKind::BrokenPipe.into());
        }
        tokio::select! {
            biased;
            _ = closed => Err(ErrorKind::BrokenPipe.into()),
            result = read => result,
        }
    }

    /// `op` on the read half under [`Self::until_closed`]: the error
    /// `fail` tells is `stream unavailable` once the half is closed, else
    /// `{what} failed: ..` with the kind of what failed.
    pub(crate) async fn on_reader<T, E>(
        &self,
        fail: Fail<E>,
        what: &str,
        op: impl AsyncFnOnce(&mut BufferedRead<ReadHalf<StreamKind>>) -> IoResult<T>,
    ) -> Result<T, E> {
        self.on_half(self.reader().await, fail, what, op).await
    }

    pub(crate) fn read_turn(self: &Arc<Self>) -> HalfTurn {
        let id = self.turns.lock().r.take();
        HalfTurn { stream: self.clone(), half: Half::Read, id }
    }

    pub(crate) fn write_turn(self: &Arc<Self>) -> HalfTurn {
        let id = self.turns.lock().w.take();
        HalfTurn { stream: self.clone(), half: Half::Write, id }
    }

    fn whole_turn(self: &Arc<Self>) -> (HalfTurn, HalfTurn) {
        let (r_id, w_id) = {
            let mut turns = self.turns.lock();
            (turns.r.take(), turns.w.take())
        };
        (
            HalfTurn { stream: self.clone(), half: Half::Read, id: r_id },
            HalfTurn { stream: self.clone(), half: Half::Write, id: w_id },
        )
    }

    /// [`Self::on_reader`] over the write half.
    pub(crate) async fn on_writer<T, E>(
        &self,
        fail: Fail<E>,
        what: &str,
        op: impl AsyncFnOnce(&mut WriteHalf<StreamKind>) -> IoResult<T>,
    ) -> Result<T, E> {
        self.on_half(self.w.lock().await, fail, what, op).await
    }

    async fn on_half<H, T, E>(
        &self,
        mut guard: MutexGuard<'_, Option<H>>,
        fail: Fail<E>,
        what: &str,
        op: impl AsyncFnOnce(&mut H) -> IoResult<T>,
    ) -> Result<T, E> {
        let Some(h) = guard.as_mut() else {
            return Err(fail(IoKind::Closed, format_args!("stream unavailable")));
        };
        let told = |e| fail(IoKind::of(&e), format_args!("{what} failed: {e}"));
        self.until_closed(op(h)).await.map_err(told)
    }

    /// The read half, once every earlier read has settled, with the bytes
    /// given back to the stream in front.
    pub(crate) async fn reader(
        &self,
    ) -> MutexGuard<'_, Option<BufferedRead<ReadHalf<StreamKind>>>> {
        let mut r = self.r.lock().await;
        loop {
            let settled = self.settled.notified();
            tokio::pin!(settled);
            settled.as_mut().enable();
            if self.unsettled.load(AtomicOrdering::Acquire) == 0 {
                break;
            }
            settled.await
        }
        if let Some(r) = r.as_mut() {
            let mut unread = self.unread.lock();
            if !unread.is_empty() {
                r.unread(&unread);
                unread.clear();
            }
        }
        r
    }

    /// A ticket for a read whose reply its site settles
    /// ([`graphix_package_core::EvalCachedAsync::reclaim`]).
    pub(crate) fn ticket(self: &Arc<Self>) -> Arc<ReadTicket> {
        Arc::new(ReadTicket { stream: self.clone(), entered: AtomicBool::new(false) })
    }

    #[cfg(test)]
    pub(crate) async fn writer(&self) -> MutexGuard<'_, Option<WriteHalf<StreamKind>>> {
        self.w.lock().await
    }

    pub(crate) fn addrs(&self) -> Option<(std::net::SocketAddr, std::net::SocketAddr)> {
        self.addrs
    }

    /// What the stream's maker shares with the builtins of its type, if
    /// it is a `T`.
    pub fn shared<T: Any + Send + Sync>(&self) -> Option<&T> {
        self.shared.as_ref()?.downcast_ref()
    }

    /// Read up to `n` bytes, what was read ahead first: none at the end
    /// of the stream.
    pub async fn read_chunk(&self, n: usize) -> IoResult<Bytes> {
        use tokio::io::AsyncReadExt;
        let mut guard = self.reader().await;
        let Some(s) = guard.as_mut() else { return Err(ErrorKind::BrokenPipe.into()) };
        self.until_closed(async {
            let mut chunk = BytesMut::with_capacity(n);
            s.read_buf(&mut (&mut chunk).limit(n)).await?;
            Ok(chunk.freeze())
        })
        .await
    }

    pub(crate) fn lines_stopped(&self) -> tokio_watch::Receiver<()> {
        self.stop_lines.get_or_init(|| tokio_watch::channel(()).0).subscribe()
    }

    /// End the stream's line readers: what follows consumes the stream or
    /// moves its position.
    pub(crate) fn stop_lines(&self) {
        if let Some(stop) = self.stop_lines.get() {
            stop.send_replace(());
        }
    }

    /// Borrow the whole stream under both locks; `None` if it is closed.
    pub(crate) async fn take(&self) -> Option<Whole<'_>> {
        let mut r = self.reader().await;
        let mut w = self.w.lock().await;
        match (r.take(), w.take()) {
            (Some(rh), Some(wh)) => {
                let (rh, pending) = rh.into_parts();
                Some(Whole { r, w, kind: Some((rh.unsplit(wh), pending)) })
            }
            (rh, wh) => {
                *r = rh;
                *w = wh;
                None
            }
        }
    }

    /// Wait until the stream is closed.
    pub(crate) async fn closed(&self) {
        let closed = self.closed.notified();
        tokio::pin!(closed);
        closed.as_mut().enable();
        if !self.closing.load(AtomicOrdering::Acquire) {
            closed.await
        }
    }

    /// Cancel pending reads and writes, shut down the writer, at most
    /// `CLOSE_SHUTDOWN` (a peer that does not read can hold up a flush or
    /// a TLS close_notify), and release both halves.
    pub(crate) async fn close(self: &Arc<Self>) -> IoResult<()> {
        self.closing.store(true, AtomicOrdering::Release);
        self.closed.notify_waiters();
        let mut r = self.r.lock().await;
        let mut w = self.w.lock().await;
        let res = match w.take() {
            Some(mut w) => tokio::time::timeout(CLOSE_SHUTDOWN, w.shutdown())
                .await
                .unwrap_or_else(|_| Err(ErrorKind::TimedOut.into())),
            None => Ok(()),
        };
        r.take();
        res
    }
}

/// What kind of failure an `IOError` is, for a program to test; the text
/// beside it is for a person.
#[derive(Debug, Clone, Copy, PartialEq, Eq, IntoValue)]
#[value(shape = "graphix_compiler::rep::GraphixShape")]
pub enum IoKind {
    NotFound,
    PermissionDenied,
    AlreadyExists,
    TimedOut,
    Closed,
    InvalidInput,
    Other,
}

impl IoKind {
    /// The kind of an operating system error.
    pub fn of(e: &std::io::Error) -> Self {
        match e.kind() {
            ErrorKind::NotFound => Self::NotFound,
            ErrorKind::PermissionDenied => Self::PermissionDenied,
            ErrorKind::AlreadyExists => Self::AlreadyExists,
            ErrorKind::TimedOut => Self::TimedOut,
            ErrorKind::BrokenPipe
            | ErrorKind::ConnectionReset
            | ErrorKind::ConnectionAborted
            | ErrorKind::NotConnected
            | ErrorKind::UnexpectedEof => Self::Closed,
            ErrorKind::InvalidInput
            | ErrorKind::InvalidData
            | ErrorKind::NotADirectory
            | ErrorKind::IsADirectory => Self::InvalidInput,
            _ => Self::Other,
        }
    }

    /// The kind of the operating system error `e` is over, if it is over
    /// one.
    pub fn of_chain(e: &anyhow::Error) -> Self {
        let os = e.chain().find_map(|e| e.downcast_ref::<std::io::Error>());
        os.map_or(Self::Other, Self::of)
    }
}

/// `sys::io::IOError`: a typed kind and message.
#[derive(Debug, Clone, PartialEq, Eq, IntoValue)]
#[value(shape = "graphix_compiler::rep::GraphixShape")]
pub enum IoError {
    IOError(IoKind, ArcStr),
}

impl IoError {
    pub fn into_error(self) -> Value {
        Value::Error(Value::from(self).into())
    }
}

/// An `IOError` of `kind` over `text`.
pub fn io_error(kind: IoKind, text: std::fmt::Arguments<'_>) -> IoError {
    IoError::IOError(kind, compact_str::format_compact!("{text}").as_str().into())
}

/// The `IOError` of `what` failing with the operating system's `e`, whose
/// kind it takes.
pub fn io_failed(what: std::fmt::Arguments<'_>, e: &std::io::Error) -> IoError {
    io_error(IoKind::of(e), format_args!("{what}: {e}"))
}

/// [`io_error`] of a kind named bare, over a formatted text.
#[macro_export]
macro_rules! ioerr {
    ($kind:ident, $($text:tt)*) => {
        $crate::io_error($crate::IoKind::$kind, format_args!($($text)*))
    };
}

/// How a failure on a stream's half is told: its kind and its text.
pub(crate) type Fail<E> = fn(IoKind, std::fmt::Arguments<'_>) -> E;

#[derive(Debug, Clone, Copy, IntoValue)]
#[value(shape = "graphix_compiler::rep::GraphixShape")]
enum Eof {
    Eof,
}

/// What a reader answers at the end of its stream.
pub(crate) fn eof() -> Value {
    Eof::Eof.into()
}

/// A read's non-error answer: bytes, or the end of the stream.
#[derive(Debug)]
pub(crate) enum ReadChunk {
    Bytes(PBytes),
    Eof,
}

impl From<ReadChunk> for Value {
    fn from(chunk: ReadChunk) -> Self {
        match chunk {
            ReadChunk::Bytes(b) => Value::Bytes(b),
            ReadChunk::Eof => eof(),
        }
    }
}

/// What a read of `asked` bytes answers with `bytes`: none is the end of
/// the stream, unless none were asked for.
pub(crate) fn read_chunk(bytes: Bytes, asked: u64) -> ReadChunk {
    match bytes.is_empty() && asked > 0 {
        true => ReadChunk::Eof,
        false => ReadChunk::Bytes(PBytes::new(bytes)),
    }
}

/// [`read_chunk`] as a [`Value`].
pub(crate) fn read_bytes(bytes: Bytes, asked: u64) -> Value {
    read_chunk(bytes, asked).into()
}

/// One read, from the moment it holds the read half until its site
/// answers its bytes or gives them back: readers after it wait.
#[derive(Debug)]
pub(crate) struct ReadTicket {
    stream: Arc<Halves>,
    entered: AtomicBool,
}

impl ReadTicket {
    /// The read holds the read half.
    pub(crate) fn enter(&self) {
        if !self.entered.swap(true, AtomicOrdering::AcqRel) {
            self.stream.unsettled.fetch_add(1, AtomicOrdering::AcqRel);
        }
    }

    /// The read's reply is answered (`None`), or given back to the stream.
    pub(crate) fn settle(&self, reply: Option<Value>) {
        if !self.entered.swap(false, AtomicOrdering::AcqRel) {
            return;
        }
        if let Some(Value::Bytes(b)) = reply {
            self.stream.unread.lock().extend_from_slice(&b)
        }
        self.stream.unsettled.fetch_sub(1, AtomicOrdering::AcqRel);
        self.stream.settled.notify_waiters()
    }
}

/// A read dropped unsettled (its site deleted, the read aborted) settles
/// with nothing to give back.
impl Drop for ReadTicket {
    fn drop(&mut self) {
        self.settle(None)
    }
}

pub struct Stream<K: StreamMark> {
    pub inner: Arc<Halves>,
    mark: PhantomData<K>,
}

impl<K: StreamMark> Stream<K> {
    pub fn new(kind: StreamKind) -> Self {
        Self::of(Arc::new(Halves::new(kind)))
    }

    /// A value of this type over a stream already made: the same stream
    /// under another type.
    pub fn of(inner: Arc<Halves>) -> Self {
        Stream { inner, mark: PhantomData }
    }
}

impl<K: StreamMark> StreamHandle for Stream<K> {
    fn halves(&self) -> &Arc<Halves> {
        &self.inner
    }
}

impl<K: StreamMark> std::fmt::Debug for Stream<K> {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "{}", K::PATH)
    }
}

impl<K: StreamMark> PartialEq for Stream<K> {
    fn eq(&self, other: &Self) -> bool {
        Arc::ptr_eq(&self.inner, &other.inner)
    }
}

impl<K: StreamMark> Eq for Stream<K> {}

impl<K: StreamMark> PartialOrd for Stream<K> {
    fn partial_cmp(&self, other: &Self) -> Option<Ordering> {
        Some(self.cmp(other))
    }
}

impl<K: StreamMark> Ord for Stream<K> {
    fn cmp(&self, other: &Self) -> Ordering {
        Arc::as_ptr(&self.inner).cmp(&Arc::as_ptr(&other.inner))
    }
}

impl<K: StreamMark> Hash for Stream<K> {
    fn hash<H: Hasher>(&self, state: &mut H) {
        Arc::as_ptr(&self.inner).hash(state)
    }
}

impl<K: StreamMark> Pack for Stream<K> {
    fn encoded_len(&self) -> usize {
        0
    }

    fn encode(&self, _buf: &mut impl BufMut) -> Result<(), PackError> {
        Err(PackError::Application(0))
    }

    fn decode(_buf: &mut impl Buf) -> Result<Self, PackError> {
        Err(PackError::Application(0))
    }
}

/// A stream type: its mark, its wrapper, registered with the stream trait
/// so that every stream builtin takes a value of it, and the function
/// that makes such a value of an IO object. A package mints its own with
/// this, and names the type in its interface (`type Body;`) with the
/// impls of the io traits it has.
#[macro_export]
macro_rules! stream_type {
    ($vis:vis $mark:ident => $path:literal, $wrapper:ident, $wrap:ident) => {
        #[derive(Debug)]
        $vis struct $mark;

        impl $crate::StreamMark for $mark {
            const PATH: &'static str = $path;

            fn wrap(s: $crate::Stream<Self>) -> ::netidx_value::Value {
                $wrapper.wrap(s)
            }
        }

        $vis static $wrapper: ::std::sync::LazyLock<
            ::netidx_value::abstract_type::AbstractWrapper<$crate::Stream<$mark>>,
        > = ::std::sync::LazyLock::new(|| {
            let wrapper = ::netidx_value::Abstract::register::<$crate::Stream<$mark>>(
                ::graphix_compiler::typ::abstract_uuid($path),
            )
            .expect(concat!("failed to register ", $path));
            wrapper.register_trait::<$crate::DynStream>(|s| s);
            wrapper
        });

        #[allow(dead_code)]
        $vis fn $wrap(kind: $crate::StreamKind) -> ::netidx_value::Value {
            $wrapper.wrap($crate::Stream::<$mark>::new(kind))
        }
    };
}

macro_rules! stream_kinds {
    ($($mark:ident => $path:literal, $wrapper:ident, $wrap:ident;)*) => {
        $( stream_type!(pub $mark => $path, $wrapper, $wrap); )*

        /// Register every stream type, so that the check finds the stream
        /// trait on each before any value of one is made.
        fn register_streams() {
            $( LazyLock::force(&$wrapper); )*
        }
    };
}

stream_kinds! {
    FileMark => "sys::fs::File", FILE_WRAPPER, wrap_file;
    TcpMark => "sys::tcp::TcpStream", TCP_WRAPPER, wrap_tcp;
    TlsMark => "sys::tls::TlsStream", TLS_WRAPPER, wrap_tls;
    ChildStdinMark => "sys::process::ChildStdin", CHILD_STDIN_WRAPPER, wrap_child_stdin;
    ChildStdoutMark => "sys::process::ChildStdout", CHILD_STDOUT_WRAPPER, wrap_child_stdout;
    ChildStderrMark => "sys::process::ChildStderr", CHILD_STDERR_WRAPPER, wrap_child_stderr;
    StdinMark => "sys::io::Stdin", STDIN_WRAPPER, wrap_stdin;
    StdoutMark => "sys::io::Stdout", STDOUT_WRAPPER, wrap_stdout;
    StderrMark => "sys::io::Stderr", STDERR_WRAPPER, wrap_stderr;
    CursorMark => "sys::io::Cursor", CURSOR_WRAPPER, wrap_cursor;
    CursorMutMark => "sys::io::CursorMut", CURSOR_MUT_WRAPPER, wrap_cursor_mut;
    BufferedMark => "sys::io::Buffered", BUFFERED_WRAPPER, wrap_buffered;
}

pub fn get_stream(cached: &CachedVals, idx: usize) -> Option<Arc<Halves>> {
    stream_of(cached.value(idx)?)
}

#[derive(Debug, Clone)]
struct TempDirValue {
    path: ArcStr,
    _dir: Arc<TempDir>,
}

impl PartialEq for TempDirValue {
    fn eq(&self, other: &Self) -> bool {
        self.path == other.path
    }
}

impl Eq for TempDirValue {}

impl PartialOrd for TempDirValue {
    fn partial_cmp(&self, other: &Self) -> Option<Ordering> {
        Some(self.cmp(other))
    }
}

impl Ord for TempDirValue {
    fn cmp(&self, other: &Self) -> Ordering {
        self.path.cmp(&other.path)
    }
}

impl Hash for TempDirValue {
    fn hash<H: Hasher>(&self, state: &mut H) {
        self.path.hash(state)
    }
}

graphix_package_core::impl_no_pack!(TempDirValue);

graphix_package_core::abstract_wrapper!(
    TempDirValue,
    static TEMPDIR_WRAPPER = "sys::fs::tempdir::T"
);

#[derive(Debug, FromValue)]
#[value(shape = "graphix_compiler::rep::GraphixShape")]
pub(crate) enum Name {
    Prefix(ArcStr),
    Suffix(ArcStr),
}

#[builtin]
pub(crate) async fn sys_tempdir(
    r#in: Option<ArcStr>,
    name: Option<Name>,
    trigger: Value,
) -> Result<TempDirValue, IoError> {
    let _ = trigger;
    let td = tokio::task::spawn_blocking(|| match (r#in, name) {
        (None, None) => TempDir::new(),
        (None, Some(Name::Prefix(pfx))) => TempDir::with_prefix(&*pfx),
        (None, Some(Name::Suffix(sfx))) => TempDir::with_suffix(&*sfx),
        (Some(dir), None) => TempDir::new_in(&*dir),
        (Some(dir), Some(Name::Prefix(pfx))) => TempDir::with_prefix_in(&*pfx, &*dir),
        (Some(dir), Some(Name::Suffix(sfx))) => TempDir::with_suffix_in(&*sfx, &*dir),
    })
    .await
    .map_err(|e| ioerr!(Other, "failed to spawn create temp dir {e:?}"))?
    .map_err(|e| {
        io_error(IoKind::of(&e), format_args!("failed to create temp dir {e:?}"))
    })?;
    use std::fmt::Write;
    let mut buf = CompactString::new("");
    write!(buf, "{}", td.path().display()).unwrap();
    let path = ArcStr::from(buf.as_str());
    Ok(TempDirValue { path, _dir: Arc::new(td) })
}

#[builtin]
pub(crate) fn sys_tempdir_path(td: &TempDirValue) -> ArcStr {
    td.path.clone()
}

pub(crate) fn convert_path(path: &Path) -> ArcStr {
    ArcStr::from(&*path.to_string_lossy())
}

#[builtin]
pub(crate) fn sys_join_path(path: &ArcStr, args: &[Value]) -> Option<Value> {
    let mut parts: LPooled<Vec<ArcStr>> = LPooled::take();
    parts.push(path.clone());
    for part in graphix_package_core::spread(args) {
        match part {
            Value::String(s) => parts.push(s.clone()),
            _ => return None,
        }
    }
    thread_local! {
        static BUF: RefCell<PathBuf> = RefCell::new(PathBuf::new());
    }
    BUF.with_borrow_mut(|path| {
        path.clear();
        for part in parts.drain(..) {
            path.push(&*part)
        }
        Some(Value::String(convert_path(&path)))
    })
}

dirs_mod::born_builtin!(Cwd, sys_cwd, |_ctx| match std::env::current_dir() {
    Ok(dir) => Value::String(convert_path(&dir)),
    Err(_) => Value::Null,
});

#[builtin(cached)]
pub(crate) fn sys_env(name: &str) -> Value {
    match std::env::var(name) {
        Ok(v) => Value::String(v.into()),
        Err(_) => Value::Null,
    }
}

dirs_mod::born_builtin!(Args, sys_args, |ctx| {
    let pargs = ctx.libstate.get_or_default::<ProgramArgs>();
    Value::Array(pargs.0.iter().map(|s| Value::String(s.clone())).collect())
});

#[derive(Debug)]
pub(crate) struct Exit;

impl BuiltIn for Exit {
    const EFFECT: Effect = Effect::Io(None);
    const NAME: &str = crate::sig::sys_exit::NAME;

    fn init<'a, 'b, 'c, 'd>(
        _ctx: &'a mut CompileCtx,
        _typ: &'a FnType,
        _resolved: Option<&'d FnType>,
        _scope: &'b Scope,
        _from: &'c [Node],
        _top_id: ExprId,
    ) -> anyhow::Result<Box<dyn Apply>> {
        Ok(Box::new(Self))
    }

    fn image_decode(
        _ctx: &mut ExecCtx<'_>,
        _from: &[Node],
        _buf: &mut &[u8],
    ) -> Result<Box<dyn Apply>, PackError> {
        Ok(Box::new(Self))
    }
}

impl Apply for Exit {
    fn image_encode(&self, _buf: &mut ImageBuf) -> Result<(), PackError> {
        Ok(())
    }

    fn update(&mut self, ctx: &mut ExecCtx<'_>, from: &mut [Node]) -> &TagValue {
        if let Some(Value::I64(code)) = from
            .get_mut(crate::sig::sys_exit::index::code)
            .and_then(|n| seam_tick(n.update(ctx)))
            .map(|tv| tv.value_cloned())
        {
            use std::io::Write;
            let _ = std::io::stdout().flush();
            let _ = std::io::stderr().flush();
            let code = u8::try_from(code).map_or(1, i32::from);
            match ctx.libstate.get::<graphix_package_core::ExitRequest>() {
                Some(r) => {
                    ctx.control.exit();
                    r.request(code)
                }
                None => ctx.control.exit_process(code),
            }
        }
        TagValue::phantom_ref()
    }

    fn delete(&mut self, _ctx: &mut ExecCtx<'_>) {}

    fn sleep(&mut self, _ctx: &mut ExecCtx<'_>) {}
}

/// `sys::io::BufRead` is a stream of the runtime's: the readers written
/// in Rust ask a value of it for its handle.
fn registered() {
    register_streams();
    graphix_compiler::typ::register_native_trait(
        "sys::io::BufRead",
        std::any::TypeId::of::<DynStream>(),
        "BufRead is a stream the runtime provides, which a type written in Graphix is \
         not: implement Read, and make a stream of the reader with sys::io::buffered",
    )
}

graphix_derive::defpackage! {
    registered => || registered(),
    builtins => [
        Args,
        Cwd,
        sys_env,
        Exit,
        sys_tempdir,
        sys_tempdir_path,
        sys_join_path,
        metadata::sys_fs_is_file,
        metadata::sys_fs_is_dir,
        metadata::sys_fs_metadata,
        watch::CreateWatcher,
        watch::WatchApply,
        watch::WatchPath,
        watch::WatchEvents,
        fs::sys_fs_read_all,
        fs::sys_fs_read_all_bin,
        fs::sys_fs_mmap,
        fs::sys_fs_write_all,
        fs::sys_fs_write_all_bin,
        fs::sys_fs_remove_file,
        fs::sys_fs_copy,
        fs::sys_fs_rename,
        fs::sys_fs_append,
        fs::sys_fs_append_bin,
        fs::sys_fs_open,
        fs::sys_fs_seek,
        fs::sys_fs_fstat,
        fs::sys_fs_truncate,
        dir::sys_fs_readdir,
        dir::sys_fs_create_dir,
        dir::sys_fs_remove_dir,
        io::IoRead,
        io::IoReadExact,
        io::IoReadAll,
        io::IoLines<false>,
        io::IoLines<true>,
        io::sys_io_write,
        io::sys_io_write_exact,
        io::sys_io_flush,
        io::sys_io_close,
        io::sys_io_fill,
        io::sys_io_consume,
        io::IoFed,
        io::IoStarved,
        io::IoFeed,
        io::IoCursor,
        io::IoCursorMut,
        io::sys_io_take,
        io::IoStdin,
        io::IoStdout,
        io::IoStderr,
        tcp::sys_tcp_connect,
        tcp::TcpServe,
        tcp::sys_tcp_server_addr,
        tcp::sys_tcp_shutdown,
        tcp::sys_tcp_peer_addr,
        tcp::sys_tcp_local_addr,
        process::sys_process_spawn,
        process::sys_process_wait,
        process::sys_process_kill,
        process::sys_process_pid,
        tls::TlsConnect,
        tls::TlsAccept,
        net::Write,
        net::Subscribe,
        net::RpcCall,
        net::RpcCallQ,
        net::CallId,
        net::AbortCall,
        net::List,
        net::ListTable,
        net::Publish,
        net::PublishRpc,
        time::AfterIdle,
        time::Timer,
        time::Now,
        time::sys_time_add,
        time::sys_time_sub,
        time::sys_time_add_dur,
        time::sys_time_sub_dur,
        time::sys_time_diff,
        time::sys_time_scale,
        time::sys_time_format,
        time::sys_time_parse,
        time::sys_time_parts,
        dirs_mod::HomeDir,
        dirs_mod::CacheDir,
        dirs_mod::ConfigDir,
        dirs_mod::ConfigLocalDir,
        dirs_mod::DataDir,
        dirs_mod::DataLocalDir,
        dirs_mod::ExecutableDir,
        dirs_mod::PreferenceDir,
        dirs_mod::RuntimeDir,
        dirs_mod::StateDir,
        dirs_mod::AudioDir,
        dirs_mod::DesktopDir,
        dirs_mod::DocumentDir,
        dirs_mod::DownloadDir,
        dirs_mod::FontDir,
        dirs_mod::PictureDir,
        dirs_mod::PublicDir,
        dirs_mod::TemplateDir,
        dirs_mod::VideoDir,
    ],
}

#[cfg(test)]
mod test {
    use super::*;
    use futures::poll;
    use std::pin::pin;

    #[tokio::test]
    async fn close_waits_for_whole_stream_operation() {
        let file = tokio::fs::File::from_std(tempfile::tempfile().unwrap());
        let stream = Arc::new(Halves::new(StreamKind::duplex(file)));
        let whole = stream.take().await.unwrap();
        let mut close = pin!(stream.close());
        assert!(poll!(close.as_mut()).is_pending());
        drop(whole);
        close.await.unwrap();
        assert!(stream.reader().await.is_none());
        assert!(stream.writer().await.is_none());
        assert!(stream.take().await.is_none());
    }

    #[tokio::test]
    async fn rejecting_non_tcp_restores_stream() {
        let file = tokio::fs::File::from_std(tempfile::tempfile().unwrap());
        let stream = Halves::new(StreamKind::duplex(file));
        assert!(stream.take().await.unwrap().into_tcp().is_none());
        assert!(stream.reader().await.is_some());
        assert!(stream.writer().await.is_some());
    }
    #[tokio::test]
    async fn closed_stream_refuses_late_reads() {
        let file = tokio::fs::File::from_std(tempfile::tempfile().unwrap());
        let stream = Arc::new(Halves::new(StreamKind::duplex(file)));
        stream.close().await.unwrap();
        let error = stream.until_closed(std::future::ready(Ok(()))).await.unwrap_err();
        assert_eq!(error.kind(), ErrorKind::BrokenPipe);
    }

    // A stream value of any type answers its handle through the trait its
    // type registered; an object taken whole is the type it was made of,
    // and a stream that only reads refuses a write.
    #[tokio::test]
    async fn a_stream_value_answers_its_handle() {
        use tokio::io::AsyncReadExt;

        let cursor = wrap_cursor(StreamKind::duplex(memory::Memory::fixed(
            Bytes::from_static(b"abc"),
        )));
        let (inner, _peer) = tokio::io::duplex(16);
        let child = wrap_child_stdout(StreamKind::reader(inner));
        assert!(stream_of(&cursor).is_some() && stream_of(&child).is_some());
        assert!(stream_of(&Value::I64(1)).is_none());
        let mut kind =
            StreamKind::duplex(memory::Memory::fixed(Bytes::from_static(b"abc")));
        assert!(kind.downcast_mut::<tokio::fs::File>().is_none());
        assert!(kind.downcast_ref::<memory::Memory>().is_some());
        let mut memory = kind.downcast::<memory::Memory>().unwrap();
        let mut all = Vec::new();
        memory.read_to_end(&mut all).await.unwrap();
        assert_eq!(all, b"abc");
        let mut reader = StreamKind::reader(memory);
        let refused = reader.write_all(b"x").await.unwrap_err();
        assert_eq!(refused.kind(), ErrorKind::Unsupported);
        assert!(reader.downcast::<tokio::net::TcpStream>().is_err());
    }

    #[tokio::test]
    async fn buffered_stream_reads_prefix_and_forwards_writes() {
        use tokio::io::AsyncReadExt;

        let (inner, mut peer) = tokio::io::duplex(16);
        let mut pending: GPooled<Vec<u8>> = GPooled::take();
        pending.extend_from_slice(b"head");
        let mut stream = BufferedRead::new(inner, pending);
        peer.write_all(b"tail").await.unwrap();
        let mut read = [0; 8];
        stream.read_exact(&mut read).await.unwrap();
        assert_eq!(&read, b"headtail");
        stream.write_all(b"reply").await.unwrap();
        let mut written = [0; 5];
        peer.read_exact(&mut written).await.unwrap();
        assert_eq!(&written, b"reply");
    }

    // What is read ahead is read in one order however it is held: what a
    // fill showed, then what a reader left, then the stream. A show takes
    // nothing, and a consume of more than is held takes nothing.
    #[tokio::test]
    async fn bytes_read_ahead_keep_their_order() {
        use tokio::io::AsyncReadExt;

        let (inner, mut peer) = tokio::io::duplex(16);
        let mut pending: GPooled<Vec<u8>> = GPooled::take();
        pending.extend_from_slice(b"ab");
        let mut stream = BufferedRead::new(inner, pending);
        assert_eq!(&stream.show()[..], b"ab");
        stream.pending.extend_from_slice(b"cdef");
        assert_eq!(stream.held(), 6);
        assert!(!stream.consume(7));
        assert!(stream.consume(1));
        assert_eq!(&stream.show()[..], b"bcdef");
        stream.unread(b"<");
        assert_eq!(&stream.show()[..], b"<bcdef");
        assert!(stream.consume(3));
        peer.write_all(b"gh").await.unwrap();
        let mut read = [0; 5];
        stream.read_exact(&mut read).await.unwrap();
        assert_eq!(&read, b"defgh");
        assert_eq!(stream.held(), 0);
        peer.write_all(b"ij").await.unwrap();
        assert_eq!(stream.read_more(8).await.unwrap(), 2);
        assert_eq!(&stream.show()[..], b"ij");
        let (_, pending) = stream.into_parts();
        assert_eq!(&pending[..], b"ij");
    }
}
