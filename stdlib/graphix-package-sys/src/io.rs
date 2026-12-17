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
#[path = "io_test.rs"]
mod test;
