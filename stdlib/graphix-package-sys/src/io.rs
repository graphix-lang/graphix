use crate::{
    HalfTurn, Halves, IoError, ReadChunk, ReadStream, ReadTicket, StreamKind,
    WholeStream, WriteStream, eof,
    fed::{Chunk, Feed},
    get_stream, io_error, io_failed, ioerr,
    memory::Memory,
    read_bytes, read_chunk as to_read_chunk, stream_of, wrap_buffered, wrap_cursor,
    wrap_cursor_mut,
};
use anyhow::Result;
use bytes::{BufMut, Bytes};
use compact_str::format_compact;
use futures::{SinkExt, channel::mpsc};
use graphix_compiler::{
    Apply, BindId, BuiltIn, CompileCtx, ExecCtx, Node, Scope, TagValue,
    effects::Effect,
    expr::ExprId,
    image::{self, ImageBuf},
    node::WakeBit,
    typ::FnType,
};
use graphix_derive::builtin;
use graphix_package_core::{
    CachedArgs, CachedArgsAsync, CachedVals, Calls, ErrorText, EvalCached,
    EvalCachedAsync, Reclaim, RtVar, seam_value,
};
use netidx_core::pack::PackError;
use netidx_value::{PBytes, ValArray, Value};
use parking_lot::Mutex;
use poolshark::{
    global::{GPooled, Pool},
    local::LPooled,
};
use std::sync::{Arc, LazyLock};
use tokio::{
    io::{AsyncRead, AsyncReadExt, AsyncWriteExt},
    sync::{Notify, watch},
};

#[derive(Debug, Default)]
pub(crate) struct IoReadEv;

impl EvalCachedAsync for IoReadEv {
    type Args = (ReadStream, u64, Arc<ReadTicket>);

    const NAME: &str = crate::sig::sys_io_read::NAME;
    const CANCEL_SAFE: bool = false;
    const CALLS: Calls = Calls::Concurrent;

    fn reclaim((_, _, ticket): &Self::Args) -> Option<Reclaim> {
        settle(ticket)
    }

    fn prepare_args(&mut self, cached: &CachedVals) -> Option<Self::Args> {
        use crate::sig::sys_io_read::index as a;
        let stream = ReadStream::from_halves(get_stream(cached, a::s)?);
        let ticket = stream.ticket();
        Some((stream, cached.get::<u64>(a::n)?, ticket))
    }

    fn eval((stream, n, ticket): Self::Args) -> impl Future<Output = Value> + Send {
        async move {
            stream
                .on_reader(io_error, "read", async |s| {
                    ticket.enter();
                    read_chunk(s, n).await
                })
                .await
                .map_or_else(IoError::into_error, |bytes| read_bytes(bytes, n))
        }
    }
}

/// Settle a read's reply through its ticket: answered, or its bytes given
/// back to the stream.
fn settle(ticket: &Arc<ReadTicket>) -> Option<Reclaim> {
    let ticket = ticket.clone();
    Some(Box::new(move |reply| ticket.settle(reply)))
}

async fn read_chunk(
    reader: &mut (impl AsyncRead + Unpin),
    n: u64,
) -> std::io::Result<Bytes> {
    let mut buf: LPooled<Vec<u8>> = LPooled::take();
    let n = n.min(MAX_READ) as usize;
    buf.reserve(n);
    reader.read_buf(&mut (&mut *buf).limit(n)).await?;
    Ok(Bytes::copy_from_slice(&buf))
}

pub(crate) type IoRead = CachedArgsAsync<IoReadEv>;

/// The most one `read` returns, whatever it asks for: a read may return
/// fewer bytes, and the request must not size the allocation.
const MAX_READ: u64 = 1 << 20;

/// The longest line a line reader holds; a longer one is an IOError, so a
/// peer that never sends a newline cannot grow it without bound.
const MAX_LINE: usize = 16 << 20;

pub(crate) static LBATCH: LazyLock<Pool<Vec<(BindId, Value)>>> =
    LazyLock::new(|| Pool::new(32, 65536));

#[derive(Debug)]
struct LineQueue {
    pending: Mutex<GPooled<Vec<(BindId, Value)>>>,
    drained: Notify,
}

impl LineQueue {
    fn new() -> Self {
        Self { pending: Mutex::new(LBATCH.take()), drained: Notify::new() }
    }

    async fn wait_empty(&self) {
        while !self.pending.lock().is_empty() {
            self.drained.notified().await;
        }
    }

    fn is_empty(&self) -> bool {
        self.pending.lock().is_empty()
    }

    fn pop(&self) -> Option<(Value, bool)> {
        let (value, more) = {
            let mut pending = self.pending.lock();
            let (_, value) = pending.pop()?;
            (value, !pending.is_empty())
        };
        if !more {
            self.drained.notify_one();
        }
        Some((value, more))
    }
}

/// Queue `out` and wake the graph to take it; unless it is the `last`
/// the reader sends, wait until the graph has taken it all.
async fn send_lines(
    tx: &mut mpsc::Sender<GPooled<Vec<(BindId, Value)>>>,
    id: BindId,
    mut out: GPooled<Vec<(BindId, Value)>>,
    queue: &LineQueue,
    last: bool,
) -> bool {
    if out.is_empty() {
        return true;
    }
    out.reverse();
    {
        let mut pending = queue.pending.lock();
        assert!(pending.is_empty());
        std::mem::swap(&mut *pending, &mut out);
    }
    out.push((id, Value::Null));
    if tx.send(out).await.is_err() {
        return false;
    }
    if !last {
        queue.wait_empty().await;
    }
    true
}

/// Read `stream` to its end, framing it into lines and delivering them
/// into the graph.
///
/// Framing is at the BYTE level so a multi-byte character split across a
/// read boundary survives; only complete lines are decoded, and lossily.
///
/// Batched, queue one array per read, else each line; either way wait
/// for the graph to take everything queued before reading another chunk.
fn line_reader(
    stream: Arc<Halves>,
    turn: HalfTurn,
    id: BindId,
    batched: bool,
    queue: Arc<LineQueue>,
    mut tx: mpsc::Sender<GPooled<Vec<(BindId, Value)>>>,
    mut stopped: watch::Receiver<()>,
) -> impl Future<Output = ()> + Send {
    async move {
        let mut turn = Some(turn);
        let read = async {
            queue.wait_empty().await;
            loop {
                if let Some(t) = turn.as_ref() {
                    t.wait().await;
                }
                let mut guard = stream.reader().await;
                turn = None;
                let Some(s) = guard.as_mut() else { break };
                s.settle();
                let has_unread_nl = s.scanned < s.pending.len()
                    && s.pending[s.scanned..].contains(&b'\n');
                let (scanned, read) = if has_unread_nl {
                    (s.scanned, stream.until_closed(std::future::ready(Ok(1))).await)
                } else {
                    s.scanned = s.pending.len();
                    let scanned = s.scanned;
                    s.pending.reserve(65536);
                    let read = stream
                        .until_closed(
                            s.stream.read_buf(&mut (&mut *s.pending).limit(65536)),
                        )
                        .await;
                    (scanned, read)
                };
                let mut out = LBATCH.take();
                let done = match read {
                    Err(e) => {
                        out.push((
                            id,
                            io_failed(format_args!("read failed"), &e).into_error(),
                        ));
                        true
                    }
                    Ok(n) => {
                        let held = &mut s.pending;
                        let mut lines: LPooled<Vec<Value>> = LPooled::take();
                        let mut start = 0;
                        let mut from = scanned;
                        while let Some(off) =
                            held[from..].iter().position(|b| *b == b'\n')
                        {
                            let end = from + off;
                            let line = match held[start..end].last() {
                                Some(b'\r') => &held[start..end - 1],
                                _ => &held[start..end],
                            };
                            let line = Value::String(
                                String::from_utf8_lossy(line).as_ref().into(),
                            );
                            if batched {
                                lines.push(line);
                            } else {
                                out.push((id, line));
                            }
                            start = end + 1;
                            from = start;
                        }
                        held.drain(..start);
                        s.scanned = held.len();
                        if held.len() > MAX_LINE {
                            out.push((
                                id,
                                ioerr!(
                                    InvalidInput,
                                    "a line is longer than {MAX_LINE} bytes"
                                )
                                .into_error(),
                            ));
                            true
                        } else {
                            if n == 0 && !held.is_empty() {
                                let line = Value::String(
                                    String::from_utf8_lossy(held).as_ref().into(),
                                );
                                if batched {
                                    lines.push(line);
                                } else {
                                    out.push((id, line));
                                }
                                held.clear();
                                s.scanned = 0;
                            }
                            if batched && !lines.is_empty() {
                                out.push((
                                    id,
                                    Value::Array(ValArray::from_iter_exact(
                                        lines.drain(..),
                                    )),
                                ));
                            }
                            if n == 0 {
                                out.push((id, eof()));
                            }
                            n == 0
                        }
                    }
                };
                drop(guard);
                if !send_lines(&mut tx, id, out, &queue, done).await || done {
                    break;
                }
            }
        };
        tokio::select! {
            biased;
            _ = stopped.changed() => (),
            () = read => (),
        }
    }
}

#[derive(Debug)]
struct Reading {
    stream: Arc<Halves>,
    task: tokio::task::AbortHandle,
    queue: Arc<LineQueue>,
    stopped: watch::Receiver<()>,
}

impl Reading {
    fn current_for(&self, stream: &Arc<Halves>) -> bool {
        Arc::ptr_eq(&self.stream, stream) && !self.stopped.has_changed().unwrap_or(true)
    }

    fn active_for(&self, stream: &Arc<Halves>) -> bool {
        self.current_for(stream) && !self.task.is_finished()
    }
}

impl Drop for Reading {
    fn drop(&mut self) {
        self.task.abort()
    }
}

/// `Lines::lines` (BATCHED = false) and `Lines::lines_batched`
/// (BATCHED = true). Shared by every stream kind.
#[derive(Debug)]
pub(crate) struct IoLines<const BATCHED: bool> {
    var: RtVar,
    /// The stream being read and its reader.
    reading: Option<Reading>,
    slept: WakeBit,
    out: TagValue,
}

impl<const BATCHED: bool> IoLines<BATCHED> {
    fn with(var: RtVar) -> Self {
        Self { var, reading: None, slept: WakeBit::default(), out: TagValue::phantom() }
    }

    const S: usize = if BATCHED {
        crate::sig::sys_io_lines_batched::index::s
    } else {
        crate::sig::sys_io_lines::index::s
    };
    const ARITY_VAL: usize = if BATCHED {
        crate::sig::sys_io_lines_batched::ARITY
    } else {
        crate::sig::sys_io_lines::ARITY
    };
}

impl<const BATCHED: bool> BuiltIn for IoLines<BATCHED> {
    const EFFECT: Effect = Effect::Async;
    const NAME: &str = if BATCHED {
        crate::sig::sys_io_lines_batched::NAME
    } else {
        crate::sig::sys_io_lines::NAME
    };
    const ARITY: Option<graphix_compiler::arg::Arity> =
        Some(graphix_compiler::arg::Arity::fixed(Self::ARITY_VAL));

    fn init<'a, 'b, 'c, 'd>(
        ctx: &'a mut CompileCtx,
        _typ: &'a FnType,
        _resolved: Option<&'d FnType>,
        _scope: &'b Scope,
        _from: &'c [Node],
        top_id: ExprId,
    ) -> Result<Box<dyn Apply>> {
        let var = RtVar::new(ctx, top_id);
        Ok(Box::new(Self::with(var)))
    }

    fn image_decode(
        ctx: &mut ExecCtx<'_>,
        from: &[Node],
        buf: &mut &[u8],
    ) -> Result<Box<dyn Apply>, PackError> {
        if from.len() != Self::ARITY_VAL {
            return Err(PackError::InvalidFormat);
        }
        let var = RtVar::image_decode(ctx, buf)?;
        Ok(Box::new(Self::with(var)))
    }
}

impl<const BATCHED: bool> Apply for IoLines<BATCHED> {
    /// A started instance has a reader task holding the stream.
    fn image_encode(&self, buf: &mut ImageBuf) -> Result<(), PackError> {
        if self.reading.is_some() {
            return Err(PackError::Application(image::NOT_QUIESCENT));
        }
        self.var.image_encode(buf)
    }

    fn update(&mut self, ctx: &mut ExecCtx<'_>, from: &mut [Node]) -> &TagValue {
        let woke = self.slept.take();
        let mut carry_over = false;
        if let Some(tv) = seam_value(from[Self::S].update(ctx))
            && tv.is_fired()
            && let Some(stream) = stream_of(&tv.value_cloned())
            && !self.reading.as_ref().is_some_and(|r| r.active_for(&stream))
        {
            let previous = self.reading.take();
            let (queue, reused) =
                match previous.as_ref().filter(|r| r.current_for(&stream)) {
                    Some(r) => (r.queue.clone(), true),
                    None => (Arc::new(LineQueue::new()), false),
                };
            if previous.is_some() {
                self.var.remint(ctx);
            }
            drop(previous);
            carry_over = reused && !queue.is_empty();
            let (tx, rx) = mpsc::channel(3);
            ctx.rt.watch_var(rx);
            let stopped = stream.lines_stopped();
            let turn = stream.read_turn();
            let reader = line_reader(
                stream.clone(),
                turn,
                self.var.id,
                BATCHED,
                queue.clone(),
                tx,
                stopped.clone(),
            );
            let task = tokio::spawn(reader).abort_handle();
            self.reading = Some(Reading { stream, task, queue, stopped });
        }
        if !woke && ctx.event.variables.contains_key(&self.var.id) {
            match self.reading.as_ref().and_then(|r| r.queue.pop()) {
                Some((value, more)) => {
                    if more {
                        ctx.rt.set_var(self.var.id, Value::Null);
                    }
                    return self.out.set(TagValue::fired(value));
                }
                None => return self.out.ride(),
            }
        }
        if (woke || carry_over)
            && self.reading.as_ref().is_some_and(|r| !r.queue.is_empty())
        {
            ctx.rt.set_var(self.var.id, Value::Null);
        }
        self.out.ride()
    }

    fn delete(&mut self, ctx: &mut ExecCtx<'_>) {
        self.reading = None;
        self.var.release(ctx);
    }

    fn sleep(&mut self, _ctx: &mut ExecCtx<'_>) {
        self.out = TagValue::phantom();
        self.slept.set();
    }
}

#[derive(Debug, Default)]
pub(crate) struct IoReadExactEv;

impl EvalCachedAsync for IoReadExactEv {
    type Args = (ReadStream, u64, Arc<ReadTicket>);

    const NAME: &str = crate::sig::sys_io_read_exact::NAME;
    const CANCEL_SAFE: bool = false;
    const CALLS: Calls = Calls::Concurrent;

    fn reclaim((_, _, ticket): &Self::Args) -> Option<Reclaim> {
        settle(ticket)
    }

    fn prepare_args(&mut self, cached: &CachedVals) -> Option<Self::Args> {
        use crate::sig::sys_io_read_exact::index as a;
        let stream = ReadStream::from_halves(get_stream(cached, a::s)?);
        let ticket = stream.ticket();
        Some((stream, cached.get::<u64>(a::n)?, ticket))
    }

    fn eval((stream, n, ticket): Self::Args) -> impl Future<Output = Value> + Send {
        async move {
            // the buffer grows as bytes arrive, not to n
            let mut buf = Vec::new();
            stream
                .on_reader(io_error, "read_exact", async |s| {
                    ticket.enter();
                    s.take(n).read_to_end(&mut buf).await
                })
                .await
                .map_or_else(IoError::into_error, |_| read_bytes(Bytes::from(buf), n))
        }
    }
}

pub(crate) type IoReadExact = CachedArgsAsync<IoReadExactEv>;

#[derive(Debug, Default)]
pub(crate) struct IoReadAllEv;

impl EvalCachedAsync for IoReadAllEv {
    type Args = (ReadStream, Arc<ReadTicket>);

    const NAME: &str = crate::sig::sys_io_read_all::NAME;
    const CANCEL_SAFE: bool = false;
    const CALLS: Calls = Calls::Concurrent;

    fn reclaim((_, ticket): &Self::Args) -> Option<Reclaim> {
        settle(ticket)
    }

    fn prepare_args(&mut self, cached: &CachedVals) -> Option<Self::Args> {
        let stream = ReadStream::from_halves(get_stream(
            cached,
            crate::sig::sys_io_read_all::index::s,
        )?);
        let ticket = stream.ticket();
        Some((stream, ticket))
    }

    fn eval((stream, ticket): Self::Args) -> impl Future<Output = Value> + Send {
        async move {
            let mut buf = Vec::new();
            stream
                .on_reader(io_error, "read_all", async |s| {
                    ticket.enter();
                    s.read_to_end(&mut buf).await
                })
                .await
                .map_or_else(IoError::into_error, |_| {
                    Value::Bytes(PBytes::new(Bytes::from(buf)))
                })
        }
    }
}

pub(crate) type IoReadAll = CachedArgsAsync<IoReadAllEv>;

#[builtin(cancel_safe = false, calls = Calls::Concurrent)]
pub(crate) async fn sys_io_write(s: WriteStream, data: PBytes) -> Result<u64, IoError> {
    let n = s.on_writer(io_error, "write", async |w| w.write(&data).await).await?;
    Ok(n as u64)
}

#[builtin(cancel_safe = false, calls = Calls::Concurrent)]
pub(crate) async fn sys_io_write_exact(
    s: WriteStream,
    data: PBytes,
) -> Result<(), IoError> {
    s.on_writer(io_error, "write_exact", async |w| w.write_all(&data).await).await
}

#[builtin(calls = Calls::Concurrent)]
pub(crate) async fn sys_io_flush(s: WriteStream) -> Result<(), IoError> {
    s.on_writer(io_error, "flush", async |w| w.flush().await).await
}

/// A begun close runs in its own task so sleeping or deleting the site
/// never leaves the stream half-closed (`closing` set, fd still held).
#[builtin(cancel_safe = false, calls = Calls::Concurrent)]
pub(crate) async fn sys_io_close(s: WholeStream) -> Result<(), IoError> {
    tokio::spawn(async move { s.close().await })
        .await
        .map_err(|e| ioerr!(Other, "close task failed: {e}"))?
        .map_err(|e| io_failed(format_args!("close failed"), &e))
}

/// The most one `fill` reads, whatever it asks for: the request must not
/// size the allocation past it. A file read is given as much at once.
pub(crate) const MAX_FILL: u64 = 64 << 20;

/// What the stream holds unread, after one read of up to `n` bytes when
/// it holds nothing, and its end where that read finds none. The bytes
/// stay the stream's, shared with the answer: a `consume`, or any read,
/// takes them.
#[builtin(calls = Calls::Concurrent)]
pub(crate) async fn sys_io_fill(s: ReadStream, n: u64) -> Result<ReadChunk, IoError> {
    let bytes = s
        .on_reader(io_error, "read", async |r| {
            if r.held() == 0 {
                r.read_more(n.clamp(1, MAX_FILL) as usize).await?;
            }
            Ok(r.show())
        })
        .await?;
    Ok(to_read_chunk(bytes, 1))
}

#[builtin(cancel_safe = false, calls = Calls::Concurrent)]
pub(crate) async fn sys_io_consume(s: ReadStream, n: u64) -> Result<(), IoError> {
    let consumed = s
        .on_reader(io_error, "consume", async |r| {
            Ok(usize::try_from(n).is_ok_and(|n| r.consume(n)))
        })
        .await?;
    match consumed {
        true => Ok(()),
        false => Err(ioerr!(InvalidInput, "consume of more than the stream holds")),
    }
}

#[derive(Debug, Default)]
pub(crate) struct IoFedEv;

impl EvalCached for IoFedEv {
    const NAME: &str = crate::sig::sys_io_fed::NAME;
    const EFFECT: Effect = Effect::Sync;

    /// A stream for each reader delivered: the reader's own where it is a
    /// stream of the runtime's already, which nothing need feed, else a
    /// new fed one.
    fn eval(&mut self, _ctx: &mut ExecCtx<'_>, cached: &CachedVals) -> Option<Value> {
        Some(match stream_of(cached.value(crate::sig::sys_io_fed::index::r)?) {
            Some(stream) => crate::BUFFERED_WRAPPER.wrap(crate::Stream::of(stream)),
            None => {
                let (fed, feed) = crate::fed::fed();
                wrap_buffered(StreamKind::reader(fed).sharing(feed))
            }
        })
    }
}

pub(crate) type IoFed = CachedArgs<IoFedEv>;

#[derive(Debug, Default)]
pub(crate) struct IoFeedEv;

impl EvalCached for IoFeedEv {
    const NAME: &str = crate::sig::sys_io_feed::NAME;
    const EFFECT: Effect = Effect::Sync;

    /// Feed a stream what its reader read: bytes, its end, or its error.
    fn eval(&mut self, _ctx: &mut ExecCtx<'_>, cached: &CachedVals) -> Option<Value> {
        use crate::sig::sys_io_feed::index as a;
        let stream = get_stream(cached, a::b)?;
        let chunk = match cached.value(a::chunk)? {
            Value::Bytes(b) => Chunk::Bytes((**b).clone()),
            Value::Error(e) => Chunk::Failed(format_compact!("{}", ErrorText(e))),
            _ => Chunk::End,
        };
        stream.shared::<Feed>()?.feed(chunk);
        Some(Value::Null)
    }
}

pub(crate) type IoFeed = CachedArgs<IoFeedEv>;

/// `starved`: an event, the bytes wanted, each time a read of a fed
/// stream finds none.
#[derive(Debug)]
pub(crate) struct IoStarved {
    var: RtVar,
    out: TagValue,
}

impl BuiltIn for IoStarved {
    const EFFECT: Effect = Effect::Async;
    const NAME: &str = crate::sig::sys_io_starved::NAME;
    const ARITY: Option<graphix_compiler::arg::Arity> =
        Some(graphix_compiler::arg::Arity::fixed(crate::sig::sys_io_starved::ARITY));

    fn init<'a, 'b, 'c, 'd>(
        ctx: &'a mut CompileCtx,
        _typ: &'a FnType,
        _resolved: Option<&'d FnType>,
        _scope: &'b Scope,
        _from: &'c [Node],
        top_id: ExprId,
    ) -> Result<Box<dyn Apply>> {
        Ok(Box::new(Self { var: RtVar::new(ctx, top_id), out: TagValue::phantom() }))
    }

    fn image_decode(
        ctx: &mut ExecCtx<'_>,
        from: &[Node],
        buf: &mut &[u8],
    ) -> Result<Box<dyn Apply>, PackError> {
        if from.len() != crate::sig::sys_io_starved::ARITY {
            return Err(PackError::InvalidFormat);
        }
        let var = RtVar::image_decode(ctx, buf)?;
        Ok(Box::new(Self { var, out: TagValue::phantom() }))
    }
}

impl Apply for IoStarved {
    fn image_encode(&self, buf: &mut ImageBuf) -> Result<(), PackError> {
        self.var.image_encode(buf)
    }

    fn update(&mut self, ctx: &mut ExecCtx<'_>, from: &mut [Node]) -> &TagValue {
        if let Some(tv) =
            seam_value(from[crate::sig::sys_io_starved::index::b].update(ctx))
            && tv.is_fired()
            && let Some(stream) = stream_of(&tv.value_cloned())
            && let Some(feed) = stream.shared::<Feed>()
        {
            self.var.remint(ctx);
            let (asks, heard) = mpsc::channel(3);
            ctx.rt.watch_var(heard);
            feed.listen(self.var.id, asks)
        }
        match ctx.event.variables.get(&self.var.id).map(|v| v.value_cloned()) {
            Some(want) => self.out.set(TagValue::fired(want)),
            None => self.out.ride(),
        }
    }

    fn delete(&mut self, ctx: &mut ExecCtx<'_>) {
        self.var.release(ctx)
    }

    fn sleep(&mut self, _ctx: &mut ExecCtx<'_>) {
        self.out = TagValue::phantom()
    }
}

/// The bytes of a string or of bytes, shared with the value.
fn shared_bytes(v: &Value) -> Option<Bytes> {
    match v {
        Value::String(s) => Some(Bytes::from_owner(s.clone())),
        Value::Bytes(b) => Some((**b).clone()),
        _ => None,
    }
}

#[derive(Debug, Default)]
pub(crate) struct IoCursorEv;

impl EvalCached for IoCursorEv {
    const NAME: &str = crate::sig::sys_io_cursor::NAME;
    const EFFECT: Effect = Effect::Sync;

    fn eval(&mut self, _ctx: &mut ExecCtx<'_>, cached: &CachedVals) -> Option<Value> {
        let data = shared_bytes(cached.value(crate::sig::sys_io_cursor::index::data)?)?;
        Some(wrap_cursor(StreamKind::duplex(Memory::fixed(data))))
    }
}

pub(crate) type IoCursor = CachedArgs<IoCursorEv>;

#[derive(Debug, Default)]
pub(crate) struct IoCursorMutEv;

impl EvalCached for IoCursorMutEv {
    const NAME: &str = crate::sig::sys_io_cursor_mut::NAME;
    const EFFECT: Effect = Effect::Sync;

    fn eval(&mut self, _ctx: &mut ExecCtx<'_>, cached: &CachedVals) -> Option<Value> {
        let data =
            shared_bytes(cached.value(crate::sig::sys_io_cursor_mut::index::data)?)?;
        Some(wrap_cursor_mut(StreamKind::duplex(Memory::growable(&data))))
    }
}

pub(crate) type IoCursorMut = CachedArgs<IoCursorMutEv>;

#[builtin(cancel_safe = false, calls = Calls::Concurrent)]
pub(crate) async fn sys_io_take(c: WholeStream) -> Result<PBytes, IoError> {
    let Some(mut kind) = c.take_stopping_lines().await else {
        return Err(ioerr!(Closed, "stream unavailable"));
    };
    match kind.downcast_mut::<Memory>() {
        Some(m) => Ok(PBytes::new(m.take_all())),
        None => Err(ioerr!(InvalidInput, "only a memory cursor's contents are taken")),
    }
}

macro_rules! stdio {
    ($name:ident, $ev:ident, $sig:ident, $kind:ident, $constructor:ident, $wrapper:ident, $mark:ident) => {
        #[derive(Debug, Default)]
        pub(crate) struct $ev;

        impl EvalCached for $ev {
            const NAME: &str = crate::sig::$sig::NAME;
            const EFFECT: Effect = Effect::Sync;

            fn eval(
                &mut self,
                _ctx: &mut ExecCtx<'_>,
                cached: &CachedVals,
            ) -> Option<Value> {
                static HALVES: LazyLock<Arc<Halves>> = LazyLock::new(|| {
                    Arc::new(Halves::new(StreamKind::$kind(tokio::io::$constructor())))
                });
                cached.value(crate::sig::$sig::index::trigger)?;
                Some(
                    crate::$wrapper
                        .wrap(crate::Stream::<crate::$mark>::of(HALVES.clone())),
                )
            }
        }

        pub(crate) type $name = CachedArgs<$ev>;
    };
}

stdio!(IoStdin, IoStdinEv, sys_io_stdin, reader, stdin, STDIN_WRAPPER, StdinMark);
stdio!(IoStdout, IoStdoutEv, sys_io_stdout, writer, stdout, STDOUT_WRAPPER, StdoutMark);
stdio!(IoStderr, IoStderrEv, sys_io_stderr, writer, stderr, STDERR_WRAPPER, StderrMark);

graphix_package_core::unit_image_state!(
    IoReadEv,
    IoReadExactEv,
    IoReadAllEv,
    IoFedEv,
    IoFeedEv,
    IoCursorEv,
    IoCursorMutEv,
    IoStdinEv,
    IoStdoutEv,
    IoStderrEv
);

#[cfg(test)]
mod test {
    use super::*;
    use std::{
        pin::Pin,
        task::{Context, Poll},
    };
    use tokio::io::ReadBuf;

    struct SpareReader {
        capacity: usize,
    }

    impl AsyncRead for SpareReader {
        fn poll_read(
            self: Pin<&mut Self>,
            _cx: &mut Context<'_>,
            buf: &mut ReadBuf<'_>,
        ) -> Poll<std::io::Result<()>> {
            assert!(buf.initialized().is_empty(), "read buffer was zero-filled");
            assert_eq!(buf.capacity(), self.capacity);
            let n = buf.remaining().min(3);
            buf.put_slice(&b"abc"[..n]);
            Poll::Ready(Ok(()))
        }
    }

    #[tokio::test]
    async fn reads_use_bounded_spare_capacity() {
        for n in [0, 1, 3, 65536, MAX_READ + 1] {
            let mut reader = SpareReader { capacity: n.min(MAX_READ) as usize };
            let bytes = read_chunk(&mut reader, n).await.unwrap();
            assert_eq!(bytes.as_ref(), &b"abc"[..n.min(3) as usize]);
        }
    }
    #[tokio::test]
    async fn line_batches_wait_until_consumed() {
        use futures::StreamExt;
        use std::time::Duration;
        use tokio::time::timeout;

        let queue = Arc::new(LineQueue::new());
        queue.drained.notify_one();
        let sender_queue = queue.clone();
        let id = BindId::new();
        let (mut tx, mut rx) = mpsc::channel(3);
        let sender = tokio::spawn(async move {
            for chunk in 0..2 {
                let mut out = LBATCH.take();
                out.extend([
                    (id, Value::I64(chunk * 2)),
                    (id, Value::I64(chunk * 2 + 1)),
                ]);
                assert!(send_lines(&mut tx, id, out, &sender_queue, false).await);
            }
        });
        for chunk in 0..2 {
            let wake = timeout(Duration::from_secs(1), rx.next()).await.unwrap().unwrap();
            assert_eq!(&**wake, &[(id, Value::Null)]);
            assert!(timeout(Duration::from_millis(20), rx.next()).await.is_err());
            assert_eq!(queue.pop(), Some((Value::I64(chunk * 2), true)));
            assert!(timeout(Duration::from_millis(20), rx.next()).await.is_err());
            assert_eq!(queue.pop(), Some((Value::I64(chunk * 2 + 1), false)));
        }
        timeout(Duration::from_secs(1), sender).await.unwrap().unwrap();
        assert!(queue.pop().is_none());
    }
    #[tokio::test]
    async fn a_restarted_reader_drains_its_retained_lines_first() {
        use arcstr::literal;
        use futures::StreamExt;
        use std::time::Duration;
        use tokio::time::timeout;

        let file = tempfile::NamedTempFile::new().unwrap();
        std::fs::write(file.path(), b"new\n").unwrap();
        let file = tokio::fs::File::open(file.path()).await.unwrap();
        let stream = Arc::new(Halves::new(StreamKind::duplex(file)));
        let queue = Arc::new(LineQueue::new());
        queue.pending.lock().push((BindId::new(), Value::String(literal!("old"))));
        let (tx, mut rx) = mpsc::channel(3);
        let reader = tokio::spawn(line_reader(
            stream.clone(),
            stream.read_turn(),
            BindId::new(),
            false,
            queue.clone(),
            tx,
            stream.lines_stopped(),
        ));
        assert!(timeout(Duration::from_millis(20), rx.next()).await.is_err());
        assert_eq!(queue.pop(), Some((Value::String(literal!("old")), false)));
        timeout(Duration::from_secs(1), rx.next()).await.unwrap().unwrap();
        assert_eq!(queue.pop(), Some((Value::String(literal!("new")), false)));
        timeout(Duration::from_secs(1), reader).await.unwrap().unwrap();
    }

    #[tokio::test]
    async fn a_stopped_reader_is_inactive_before_its_task_finishes() {
        let file = tokio::fs::File::from_std(tempfile::tempfile().unwrap());
        let stream = Arc::new(Halves::new(StreamKind::duplex(file)));
        let task = tokio::spawn(std::future::pending::<()>());
        let reading = Reading {
            stopped: stream.lines_stopped(),
            stream: stream.clone(),
            task: task.abort_handle(),
            queue: Arc::new(LineQueue::new()),
        };
        assert!(reading.active_for(&stream));
        stream.stop_lines();
        assert!(!task.is_finished());
        assert!(!reading.active_for(&stream));
    }

    #[cfg(unix)]
    async fn close_pending_read<F: Future>(read: impl FnOnce(Arc<Halves>) -> F) {
        use futures::poll;
        use std::{pin::pin, process::Stdio};
        use tokio::process::Command;

        let mut child = Command::new("/bin/sleep")
            .arg("30")
            .stdout(Stdio::piped())
            .kill_on_drop(true)
            .spawn()
            .unwrap();
        let stream =
            Arc::new(Halves::new(StreamKind::reader(child.stdout.take().unwrap())));
        let mut read = pin!(read(stream.clone()));
        assert!(poll!(read.as_mut()).is_pending());
        let mut close = pin!(stream.close());
        let closed = poll!(close.as_mut());
        assert!(poll!(read.as_mut()).is_ready(), "close left the read pending");
        match closed {
            Poll::Ready(result) => result.unwrap(),
            Poll::Pending => close.await.unwrap(),
        }
        assert!(stream.r.try_lock().unwrap().is_none());
        assert!(stream.w.try_lock().unwrap().is_none());
        child.kill().await.unwrap();
    }

    /// A read dropped while it holds the read half (its site deleted)
    /// does not hold up the reads after it.
    #[cfg(unix)]
    #[tokio::test]
    async fn a_dropped_read_lets_the_next_read() {
        use futures::poll;
        use std::time::Duration;
        use std::{pin::pin, process::Stdio};
        use tokio::{process::Command, time::timeout};

        let mut child = Command::new("/bin/sh")
            .args(["-c", "sleep 0.2; printf ab; sleep 30"])
            .stdout(Stdio::piped())
            .kill_on_drop(true)
            .spawn()
            .unwrap();
        let stream =
            Arc::new(Halves::new(StreamKind::reader(child.stdout.take().unwrap())));
        {
            let mut read = pin!(IoReadEv::eval((
                ReadStream::from_halves(stream.clone()),
                10,
                stream.ticket(),
            )));
            assert!(poll!(read.as_mut()).is_pending());
        }
        let value = timeout(
            Duration::from_secs(5),
            IoReadEv::eval((
                ReadStream::from_halves(stream.clone()),
                10,
                stream.ticket(),
            )),
        )
        .await
        .expect("the dropped read held up the next one");
        assert!(matches!(value, Value::Bytes(ref b) if &b[..] == b"ab"));
        child.kill().await.unwrap();
    }

    #[cfg(unix)]
    #[tokio::test]
    async fn close_cancels_read() {
        close_pending_read(|stream| {
            let ticket = stream.ticket();
            IoReadEv::eval((ReadStream::from_halves(stream), 10, ticket))
        })
        .await;
    }

    #[cfg(unix)]
    #[tokio::test]
    async fn close_cancels_read_exact() {
        close_pending_read(|stream| {
            let ticket = stream.ticket();
            IoReadExactEv::eval((ReadStream::from_halves(stream), 10, ticket))
        })
        .await;
    }

    #[cfg(unix)]
    #[tokio::test]
    async fn close_cancels_read_all() {
        close_pending_read(|stream| {
            let ticket = stream.ticket();
            IoReadAllEv::eval((ReadStream::from_halves(stream), ticket))
        })
        .await;
    }

    /// A write blocked on a child that never reads its stdin fails at the
    /// close, which answers.
    #[cfg(unix)]
    async fn close_pending_write<
        T: std::fmt::Debug,
        F: Future<Output = std::result::Result<T, IoError>>,
    >(
        write: impl FnOnce(Arc<Halves>) -> F,
    ) {
        use futures::poll;
        use std::{pin::pin, process::Stdio, time::Duration};
        use tokio::{io::AsyncWriteExt, process::Command, time::timeout};

        let mut child = Command::new("/bin/sleep")
            .arg("30")
            .stdin(Stdio::piped())
            .kill_on_drop(true)
            .spawn()
            .unwrap();
        let stream =
            Arc::new(Halves::new(StreamKind::writer(child.stdin.take().unwrap())));
        let fill = [b'x'; 1 << 20];
        {
            let mut w = stream.writer().await;
            let w = w.as_mut().unwrap();
            while let Ok(written) =
                timeout(Duration::from_millis(100), w.write(&fill)).await
            {
                written.unwrap();
            }
        }
        let mut write = pin!(write(stream.clone()));
        assert!(poll!(write.as_mut()).is_pending());
        let close = stream.close();
        let (written, closed) =
            timeout(Duration::from_secs(5), futures::future::join(write, close))
                .await
                .expect("close waited on the blocked write");
        assert!(written.is_err(), "{written:?}");
        closed.unwrap();
        assert!(stream.w.try_lock().unwrap().is_none());
        child.kill().await.unwrap();
    }

    #[cfg(unix)]
    #[tokio::test]
    async fn close_cancels_write() {
        let data = Bytes::from_static(b"more");
        close_pending_write(|stream| {
            sys_io_write(WriteStream::from_halves(stream), data.into())
        })
        .await;
    }

    #[cfg(unix)]
    #[tokio::test]
    async fn close_cancels_write_exact() {
        let data = Bytes::from_static(b"more");
        close_pending_write(|stream| {
            sys_io_write_exact(WriteStream::from_halves(stream), data.into())
        })
        .await;
    }

    #[cfg(unix)]
    #[tokio::test]
    async fn close_cancels_lines() {
        let (tx, _rx) = mpsc::channel(3);
        let queue = Arc::new(LineQueue::new());
        close_pending_read(|stream| {
            line_reader(
                stream.clone(),
                stream.read_turn(),
                BindId::new(),
                true,
                queue,
                tx,
                stream.lines_stopped(),
            )
        })
        .await;
    }

    #[cfg(unix)]
    #[tokio::test]
    async fn stopped_lines_preserve_partial_bytes() {
        use futures::StreamExt;
        use std::{process::Stdio, time::Duration};
        use tokio::{process::Command, time::timeout};

        let mut child = Command::new("/bin/sh")
            .args(["-c", "printf 'ready\\npartial'; exec sleep 30"])
            .stdout(Stdio::piped())
            .kill_on_drop(true)
            .spawn()
            .unwrap();
        let stream =
            Arc::new(Halves::new(StreamKind::reader(child.stdout.take().unwrap())));
        let (tx, mut rx) = mpsc::channel(3);
        let queue = Arc::new(LineQueue::new());
        let reader = line_reader(
            stream.clone(),
            stream.read_turn(),
            BindId::new(),
            true,
            queue.clone(),
            tx,
            stream.lines_stopped(),
        );
        let reader = tokio::spawn(reader);
        timeout(Duration::from_secs(1), rx.next()).await.unwrap().unwrap();
        let (batch, more) = queue.pop().unwrap();
        assert!(!more);
        assert!(matches!(&batch, Value::Array(lines)
            if matches!(&lines[..], [Value::String(s)] if s == "ready")));
        stream.stop_lines();
        let whole = timeout(Duration::from_secs(1), stream.take())
            .await
            .expect("take stayed behind the line reader")
            .unwrap();
        drop(whole);
        let value = timeout(
            Duration::from_secs(1),
            IoReadEv::eval((ReadStream::from_halves(stream.clone()), 2, stream.ticket())),
        )
        .await
        .expect("the line reader lost its partial bytes");
        assert!(matches!(value, Value::Bytes(ref b) if &b[..] == b"pa"));
        drop(stream.take().await.unwrap());
        let value = timeout(
            Duration::from_secs(1),
            IoReadEv::eval((ReadStream::from_halves(stream.clone()), 5, stream.ticket())),
        )
        .await
        .unwrap();
        assert!(matches!(value, Value::Bytes(ref b) if &b[..] == b"rtial"));
        timeout(Duration::from_secs(1), reader).await.unwrap().unwrap();
        child.kill().await.unwrap();
    }

    #[tokio::test]
    async fn line_reader_scans_unread_newlines() {
        use futures::StreamExt;
        use std::time::Duration;
        use tokio::time::timeout;

        let stream = Arc::new(Halves::new(StreamKind::reader(std::io::Cursor::new(
            b"c\n".to_vec(),
        ))));
        {
            let mut guard = stream.reader().await;
            guard.as_mut().unwrap().unread(b"a\nb\n");
        }
        let (tx, mut rx) = mpsc::channel(3);
        let queue = Arc::new(LineQueue::new());
        let reader = tokio::spawn(line_reader(
            stream.clone(),
            stream.read_turn(),
            BindId::new(),
            false,
            queue.clone(),
            tx,
            stream.lines_stopped(),
        ));
        let mut got = Vec::new();
        while timeout(Duration::from_secs(1), rx.next()).await.unwrap().is_some() {
            while let Some((v, _)) = queue.pop() {
                got.push(v);
            }
        }
        timeout(Duration::from_secs(1), reader).await.unwrap().unwrap();
        assert_eq!(
            got,
            vec![
                Value::String("a".into()),
                Value::String("b".into()),
                Value::String("c".into()),
                eof(),
            ]
        );
    }

    #[tokio::test]
    async fn dropped_close_still_finishes_closing_stream() {
        use std::time::Duration;
        use tokio::time::timeout;

        let file = tokio::fs::File::from_std(tempfile::tempfile().unwrap());
        let halves = Arc::new(Halves::new(StreamKind::duplex(file)));
        let reader_guard = halves.reader().await;
        let close_fut = Box::pin(sys_io_close(WholeStream::from_halves(halves.clone())));
        let mut close_fut = close_fut;
        // Poll once so sys_io_close spawns its detached close task and parks on the lock.
        let waker = futures::task::noop_waker();
        let mut cx = std::task::Context::from_waker(&waker);
        assert!(std::future::Future::poll(close_fut.as_mut(), &mut cx).is_pending());
        drop(close_fut);
        drop(reader_guard);
        timeout(Duration::from_secs(1), async {
            loop {
                if halves.reader().await.is_none() {
                    break;
                }
                tokio::task::yield_now().await;
            }
        })
        .await
        .expect("detached close task did not finish after caller dropped");
    }

    #[test]
    fn stream_evals_queue_per_stream_not_per_site() {
        fn is_concurrent<T: EvalCachedAsync>() -> bool {
            T::CALLS == Calls::Concurrent
        }
        assert!(is_concurrent::<IoReadEv>());
        assert!(is_concurrent::<IoReadExactEv>());
        assert!(is_concurrent::<IoReadAllEv>());
        assert!(is_concurrent::<__sys_io_write_ev>());
        assert!(is_concurrent::<__sys_io_write_exact_ev>());
        assert!(is_concurrent::<__sys_io_flush_ev>());
        assert!(is_concurrent::<__sys_io_close_ev>());
        assert!(is_concurrent::<__sys_io_fill_ev>());
        assert!(is_concurrent::<__sys_io_consume_ev>());
        assert!(is_concurrent::<__sys_io_take_ev>());
        assert!(is_concurrent::<crate::tcp::__sys_tcp_shutdown_ev>());
        assert!(is_concurrent::<crate::fs::__sys_fs_seek_ev>());
        assert!(is_concurrent::<crate::fs::__sys_fs_fstat_ev>());
        assert!(is_concurrent::<crate::fs::__sys_fs_truncate_ev>());
        assert!(is_concurrent::<crate::tls::TlsConnectEv>());
        assert!(is_concurrent::<crate::tls::TlsAcceptEv>());
    }

    #[tokio::test]
    async fn cancelled_middle_turn_does_not_stall_later_ops() {
        use std::time::Duration;
        use tokio::time::timeout;

        let file = tokio::fs::File::from_std(tempfile::tempfile().unwrap());
        let stream = Arc::new(Halves::new(StreamKind::duplex(file)));
        let t0 = stream.write_turn();
        let t1 = stream.write_turn();
        let t2 = stream.write_turn();
        let waiter = tokio::spawn(async move {
            t2.wait().await;
        });
        drop(t1);
        drop(t0);
        timeout(Duration::from_secs(1), waiter)
            .await
            .expect("dropping middle turn stalled later turn")
            .unwrap();
    }

    graphix_package_core::run!(
        default_read_exact_keeps_last_answer_standing,
        r#"{
            use sys::io::Read;
            type Src = Abstract<bytes>;
            impl Read for Src {
                let read = |s, n| -> Result<[bytes, `Eof], sys::io::IOError> {
                    let pos: u64 = u64:0;
                    let data = s.0;
                    let avail = buffer::len(data) - pos;
                    let k = min(n, avail, u64:3);
                    let chunk = (s, n) ~ data[pos..(pos + k)]$;
                    pos <- chunk ~ pos + k;
                    chunk
                }
            };
            let src = Src(buffer::from_string("abcdefghij"));
            let x = 0;
            x <- select x < 12 { true => x + 1, false => never() };
            let n = u64:4;
            n <- select x { 6 => u64:4, _ => never() };
            let a = Read::read_exact(src, n);
            let s = select a$ {
                bytes as b => buffer::to_string(b)$,
                `Eof => "eof"
            };
            let seen: Array<(i64, string)> = [];
            seen <- x ~ array::push(seen, (x, s));
            select x { 12 => array::len(seen), _ => never() }
        }"#,
        graphix_package_core::testing::prints("i64:11")
    );

    graphix_package_core::run!(
        lines_wake_does_not_fire_on_wake_cycle,
        r#"{
            let cur = sys::io::cursor(buffer::from_string("one\ntwo\nthree\n"));
            let mode: [`On, `Off] = `On;
            let out = select mode {
                `On => sys::io::Lines::lines(cur)$,
                `Off => never()
            };
            mode <- select out { "one" => `Off, _ => never() };
            mode <- select mode { `Off => `On, _ => never() };
            let wake_tag = 0;
            wake_tag <- select mode { m@ `On => m ~ (wake_tag + 1), _ => never() };
            let two_tag = -1;
            two_tag <- select out { s@ "two" => s ~ wake_tag, _ => never() };
            let log = "";
            log <- select out {
                string as s => s ~ "[log][s],",
                `Eof => never()
            };
            select out { e@ `Eof => e ~ (two_tag, log), _ => never() }
        }"#,
        graphix_package_core::testing::prints(r#"[i64:2, "one,two,three,"]"#)
    );
}
