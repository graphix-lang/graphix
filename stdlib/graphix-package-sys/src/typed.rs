//! Typed reads of a stream: a format's values taken off the front of a
//! stream's buffer by a task, and cast on the runtime's thread.

use crate::{Halves, io::MAX_FILL, stream_of};
use anyhow::Result;
use arcstr::literal;
use bytes::Bytes;
use futures::{SinkExt, channel::mpsc};
use graphix_compiler::{
    Apply, BindId, BuiltIn, CBATCH_POOL, CompileCtx, CustomBuiltinType, ExecCtx, Node,
    Rt, Scope, TagValue,
    effects::Effect,
    errf,
    expr::ExprId,
    image::{self, ImageBuf},
    node::coretraits,
    rep,
    typ::FnType,
};
use graphix_package_core::{
    CastTarget, FrontFormat, ReadFormat, RtVar, seam_arg, unnamed,
};
use netidx_core::pack::PackError;
use netidx_value::{ValArray, Value};
use poolshark::{global::GPooled, local::LPooled};
use std::{any::Any, collections::VecDeque, fmt::Debug, marker::PhantomData, sync::Arc};
use tokio::{sync::oneshot, task::AbortHandle};

/// A format read off a stream: how its text is read whole, how its values
/// are found at the front of a buffer, and the names of its two readers.
pub trait StreamFormat: Debug + Send + Sync + 'static {
    type Text: ReadFormat;
    type Front: FrontFormat;

    /// The builtin that reads one value of text or of a stream.
    const READ: &str;
    /// The builtin that reads a stream in batches.
    const READ_MANY: &str;
}

type Posts = GPooled<Vec<(BindId, Box<dyn CustomBuiltinType>)>>;

/// What a read holds at the front of its stream, for the runtime's thread
/// to parse: the bytes and whether the stream has ended, or why the read
/// failed. The read keeps the stream until it is told what to do with
/// them; told nothing, it takes none.
#[derive(Debug)]
struct Held {
    held: std::result::Result<(Bytes, bool), Value>,
    told: oneshot::Sender<Told>,
}

impl CustomBuiltinType for Held {}

/// What a read is told of the bytes it holds: take so many, or read more
/// behind them, since they hold no whole value.
#[derive(Debug)]
enum Told {
    Take(usize),
    More,
}

// CR claude for eric: [risk/medium] A value that never ends is buffered without bound.
// A fill that completes no value is carried in front of the next one, so a JSON string
// with no closing quote, or a packed length larger than the stream, grows `carry` to
// the end of the stream, and each fill copies all of it (`buffer::concat`): a peer on a
// socket holds memory as long as it sends, and one corrupt length in a large file reads
// the rest of the file into memory, quadratically. `Lines` bounds a line at 16 MiB.
// Decide: a bound on one value's bytes (a label on `frames` and `batches`, with a
// default the format readers pass through, an `IOError` past it), or accept it and say
// so in the book. Found by reading; not run. (stream-read-01)
// 2026-11-29 claude: Run, quick profile on cores 0-3. One JSON array read by
// `json::read(f)` against `json::read(Read::read_all(f)$)`: 1.3 MB in 265 ms against 46
// ms, 5.5 MB in 3.7 s against 0.18 s, 22.7 MB in 58 s against 0.73 s: a value larger
// than a fill is parsed from its start at every 64 KiB fill. Small records do not meet
// it: 1M records (55 MB) by `json::read_many` take 2.16 s at batch 10000, 2.35 s at
// 1000, 4.19 s at 100 and 3.79 s at `All` (the recursion of `gather` is as deep as the
// batch has fills), against 1.35 s to parse and cast the same records as one document;
// `json::read` one value a call is 211 us a value. A call site of `json::read` or
// `pack::read` costs about 1.2 ms to build against 0.2 ms for `toml::read` (200 sites:
// 353 ms against 118 ms), text sites included. The book and the skill say to read one
// large document whole. Options are D70 in ~/ptmp/cr-discuss.md.
// 2026-11-29 claude: Eric ruled (2026-11-29) on the large value: `frames` asks its
// stream for 4 MiB at once and takes `?#buf_size`, as every reader over it does. Built:
// `BufRead::fill(s, n)`, a fill that shares the stream buffer in place of copying it, a
// file read of up to 64 MiB at once. The same measurements now: one JSON value of 1.3,
// 5.5 and 22.7 MB in 47 ms, 0.25 s and 1.7 s (0.76 s for the last under a 32 MiB
// buffer, as fast as read whole); 1M records in 1.37 s at batch 1000, which is the
// parse and cast alone, 1.29 s at 10000, 1.44 s at `All`, 3.15 s at 100. Not moved: 211
// us for one value a call, 1.2 ms to build a call site. What this CR first asked stands
// open: a value that never ends is buffered to the end of the stream, now copied once a
// read of `buf_size` bytes.
// 2026-11-29 claude: The call site: the 1.2 ms was paid by every instance, and a
// collection callback is an instance an element (`array::map(texts, |s| json::read(s))`
// over 1,000 strings took 1.17 s against 13 ms for `toml::read`). `json::read` and
// `pack::read` now call the stream loop through a function delivered with the first
// stream, so a site that reads only text builds none of it. Eric ruled two more bugs
// (D71): a batch is what the stream holds, up to its size, waiting for one value at
// most; and the values before one refused are delivered, its error next.
// 2026-11-29 claude: Eric ruled (2026-11-29, D72) that IO goes through trait objects on
// abstract values and that no parser is written in Graphix: `gather`, `frames` and
// `batches` are deleted and this CR moved, unchanged, to the loop that replaces them,
// `read_front` here. The readers are Rust: a task reads `#buf_size` bytes where the
// stream holds none and posts what it holds, the node parses and casts on the runtime
// thread and tells it what to take. Measured, quick profile: 1M records in 1.07 s at
// batch 100 and 1.12 s at 1000, one value a call 9.6 us, a text call site as cheap as
// `toml::read`. What this CR asks stands: nothing bounds one value, which is read into
// the stream buffer until it ends, and parsed again at each read past `#buf_size`.
/// Post what `stream` holds under `id`, after a read of up to `buf_size`
/// bytes where it holds nothing, and do as told: take the bytes the
/// values answered took, or read more and post again. The values are
/// parsed and cast on the runtime's thread, where they are used.
async fn read_front(
    stream: Arc<Halves>,
    id: BindId,
    mut tx: mpsc::Sender<Posts>,
    buf_size: usize,
) {
    let mut guard = stream.reader().await;
    let mut more = guard.as_ref().is_some_and(|s| s.held() == 0);
    let mut at_end = false;
    loop {
        let held = match guard.as_mut() {
            None => Err(errf!("IOError", "stream unavailable")),
            Some(s) => {
                let read = match more {
                    false => Ok(()),
                    true => stream
                        .until_closed(s.read_more(buf_size))
                        .await
                        .map(|n| at_end |= n == 0),
                };
                match read {
                    Ok(()) => Ok((s.show(), at_end)),
                    Err(e) => Err(errf!("IOError", "read failed: {e}")),
                }
            }
        };
        let failed = held.is_err();
        let (told, verdict) = oneshot::channel();
        let mut posts = CBATCH_POOL.take();
        posts.push((id, Box::new(Held { held, told }) as Box<dyn CustomBuiltinType>));
        if tx.send(posts).await.is_err() || failed {
            return;
        }
        match verdict.await {
            Ok(Told::More) => more = true,
            Ok(Told::Take(n)) => {
                if let Some(s) = guard.as_mut() {
                    s.consume(n);
                }
                return;
            }
            Err(_) => return,
        }
    }
}

/// What a reader's node holds for its tasks: where they post, and what
/// its arguments last said.
#[derive(Debug)]
struct Site {
    var: RtVar,
    target: CastTarget,
    exact: bool,
    strict: bool,
    buf_size: usize,
    tx: Option<mpsc::Sender<Posts>>,
}

impl Site {
    fn new(env: &graphix_compiler::env::Env, var: RtVar, target: CastTarget) -> Self {
        let exact = target.holds_exact_number(env);
        Self { var, target, exact, strict: false, buf_size: 4 << 20, tx: None }
    }

    fn retarget(&mut self, env: &graphix_compiler::env::Env, target: CastTarget) {
        self.exact = target.holds_exact_number(env);
        self.target = target
    }

    fn image_encode(&self, buf: &mut ImageBuf) -> Result<(), PackError> {
        use netidx_core::pack::Pack;
        self.var.image_encode(buf)?;
        self.target.encode(buf)
    }

    fn image_decode<R: Rt>(
        ctx: &mut ExecCtx<'_, R>,
        buf: &mut &[u8],
    ) -> Result<Self, PackError> {
        use netidx_core::pack::Pack;
        let var = RtVar::image_decode(ctx, buf)?;
        let target = CastTarget::decode(buf)?;
        Ok(Self::new(&ctx.env, var, target))
    }

    /// `#strict` and `#buf_size`, the first two arguments of every reader.
    fn labels<R: Rt>(&mut self, ctx: &mut ExecCtx<'_, R>, from: &mut [Node<R>]) {
        if let (Some(Value::Bool(strict)), _) = seam_arg(ctx, &mut from[0]) {
            self.strict = strict
        }
        if let (Some(Value::U64(n)), _) = seam_arg(ctx, &mut from[1]) {
            self.buf_size = n.clamp(1, MAX_FILL) as usize
        }
    }

    /// Start a read of `stream`.
    fn launch<R: Rt>(
        &mut self,
        ctx: &mut ExecCtx<'_, R>,
        stream: Arc<Halves>,
    ) -> AbortHandle {
        let tx = self.tx.get_or_insert_with(|| {
            let (tx, rx) = mpsc::channel(3);
            ctx.rt.watch(rx);
            tx
        });
        tokio::spawn(read_front(stream, self.var.id, tx.clone(), self.buf_size))
            .abort_handle()
    }

    /// What this cycle's read answers: at most `max` of the values at
    /// the front of what it holds, cast, or why there are none; nothing
    /// yet where it holds no whole value and reads on. The read is told
    /// what to take.
    fn found<R: Rt, F: FrontFormat>(
        &self,
        ctx: &mut ExecCtx<'_, R>,
        max: usize,
    ) -> Option<std::result::Result<LPooled<Vec<Value>>, Value>> {
        let held: Box<dyn Any> = ctx.event.take_custom(&self.var.id)?;
        let Held { held, told } = *held.downcast::<Held>().ok()?;
        let (data, at_end) = match held {
            Ok(held) => held,
            Err(e) => return Some(Err(e)),
        };
        let (mut found, all) = match F::front(&data, max, at_end, self.exact) {
            Ok(found) => found,
            Err(e) => return Some(Err(e)),
        };
        if found.is_empty() && !at_end {
            let _ = told.send(Told::More);
            return None;
        }
        let unnamed = unnamed(self.strict);
        let (read, used) = coretraits::with_display_hooks(ctx, |env| {
            self.target.read_front::<F>(env, &mut found, all, unnamed)
        });
        let _ = told.send(Told::Take(used));
        Some(read)
    }
}

fn eof() -> Value {
    rep::make_variant(literal!("Eof"), std::iter::empty())
}

/// What a reader answers a value typed `BufRead` that is no stream of the
/// runtime's: a type written in Graphix that implements the trait.
fn no_stream() -> Value {
    errf!(
        "IOError",
        "not a stream the runtime provides: make one of a reader with sys::io::buffered"
    )
}

/// `read`: text is read whole in the cycle it arrives; a stream gives its
/// next value, each delivery of one a request answered in order, and the
/// error `` `Eof `` at its end.
#[derive(Debug)]
pub struct ReadOne<S> {
    site: Site,
    /// The streams asked and not yet read, oldest first.
    asked: VecDeque<Arc<Halves>>,
    reading: Option<AbortHandle>,
    /// What is answered and not yet delivered: one a cycle.
    ready: VecDeque<Value>,
    out: TagValue,
    format: PhantomData<fn() -> S>,
}

impl<S> ReadOne<S> {
    fn with(site: Site) -> Self {
        Self {
            site,
            asked: VecDeque::new(),
            reading: None,
            ready: VecDeque::new(),
            out: TagValue::phantom(),
            format: PhantomData,
        }
    }

    fn stop(&mut self) {
        if let Some(reading) = self.reading.take() {
            reading.abort()
        }
        self.asked.clear();
        self.ready.clear()
    }
}

impl<R: Rt, S: StreamFormat> BuiltIn<R> for ReadOne<S> {
    const EFFECT: Effect = Effect::Async;
    const NAME: &str = S::READ;

    fn init<'a, 'b, 'c, 'd>(
        ctx: &'a mut CompileCtx<R>,
        _typ: &'a FnType,
        resolved: Option<&'d FnType>,
        _scope: &'b Scope,
        _from: &'c [Node<R>],
        top_id: ExprId,
    ) -> Result<Box<dyn Apply<R>>> {
        let var = RtVar::new(ctx, top_id);
        let target = CastTarget::of(&ctx.env, resolved);
        Ok(Box::new(Self::with(Site::new(&ctx.env, var, target))))
    }

    fn image_decode(
        ctx: &mut ExecCtx<'_, R>,
        _from: &[Node<R>],
        buf: &mut &[u8],
    ) -> Result<Box<dyn Apply<R>>, PackError> {
        Ok(Box::new(Self::with(Site::image_decode(ctx, buf)?)))
    }
}

impl<R: Rt, S: StreamFormat> Apply<R> for ReadOne<S> {
    /// A read in flight, asked or answered exists only once a cycle ran.
    fn image_encode(&self, buf: &mut ImageBuf) -> Result<(), PackError> {
        if self.reading.is_some() || !self.asked.is_empty() || !self.ready.is_empty() {
            return Err(PackError::Application(image::NOT_QUIESCENT));
        }
        self.site.image_encode(buf)
    }

    fn update(&mut self, ctx: &mut ExecCtx<'_, R>, from: &mut [Node<R>]) -> &TagValue {
        self.site.labels(ctx, from);
        if let (Some(input), true) = seam_arg(ctx, &mut from[2]) {
            match stream_of(&input) {
                Some(stream) => self.asked.push_back(stream),
                None => match S::Text::args(&input, self.site.exact) {
                    None => self.ready.push_back(no_stream()),
                    Some(args) => {
                        let (parsed, unnamed) =
                            (S::Text::parse(args), unnamed(self.site.strict));
                        let target = &self.site.target;
                        self.ready.push_back(coretraits::with_display_hooks(ctx, |env| {
                            S::Text::read(target, env, parsed, unnamed)
                        }))
                    }
                },
            }
        }
        if let Some(read) = self.site.found::<R, S::Front>(ctx, 1) {
            self.reading = None;
            self.ready.push_back(match read {
                Err(e) => e,
                Ok(mut read) => read.pop().unwrap_or_else(|| Value::Error(eof().into())),
            })
        }
        if self.reading.is_none()
            && let Some(stream) = self.asked.pop_front()
        {
            self.reading = Some(self.site.launch(ctx, stream))
        }
        match self.ready.pop_front() {
            Some(v) => {
                if !self.ready.is_empty() {
                    ctx.rt.set_var(self.site.var.id, Value::Null)
                }
                self.out.set(TagValue::fired(v))
            }
            None => self.out.ride(),
        }
    }

    fn typecheck0(
        &mut self,
        _ctx: &mut CompileCtx<R>,
        _from: &mut [Node<R>],
    ) -> Result<()> {
        Ok(())
    }

    fn typecheck1(
        &mut self,
        ctx: &mut CompileCtx<R>,
        _from: &mut [Node<R>],
        resolved: &FnType,
    ) -> Result<()> {
        self.site.retarget(&ctx.env, CastTarget::of(&ctx.env, Some(resolved)));
        Ok(())
    }

    fn delete(&mut self, ctx: &mut ExecCtx<'_, R>) {
        self.stop();
        self.site.var.release(ctx)
    }

    /// A read in flight is aborted with nothing taken from its stream,
    /// and what was asked or answered and not delivered is dropped.
    fn sleep(&mut self, ctx: &mut ExecCtx<'_, R>) {
        self.stop();
        self.site.var.remint(ctx);
        self.out = TagValue::phantom()
    }
}

/// A run of `read_many`: the stream it reads, the batches asked of it and
/// started, and the read in flight.
#[derive(Debug)]
struct Run {
    stream: Arc<Halves>,
    asked: u64,
    started: u64,
    reading: Option<AbortHandle>,
}

/// `read_many`: a stream's values in batches. The stream delivered starts
/// a run and asks its first batch; each `` `Next `` of the clock asks one
/// more, as does each batch delivered while the clock is `` `Free ``. A
/// batch is what the stream holds, at most `batch` values. A request that
/// finds none answers `` `Eof `` and ends the run, an error is answered and
/// ends it, and `` `Stop `` ends it with nothing answered.
#[derive(Debug)]
pub struct ReadMany<S> {
    site: Site,
    batch: usize,
    free: bool,
    run: Option<Run>,
    out: TagValue,
    format: PhantomData<fn() -> S>,
}

impl<S> ReadMany<S> {
    fn with(site: Site) -> Self {
        Self {
            site,
            batch: 1024,
            free: false,
            run: None,
            out: TagValue::phantom(),
            format: PhantomData,
        }
    }

    /// End the run: a read in flight is aborted with nothing taken, and
    /// what it posts lands nowhere.
    fn end<R: Rt>(&mut self, ctx: &mut ExecCtx<'_, R>) {
        if let Some(run) = self.run.take() {
            if let Some(reading) = run.reading {
                reading.abort()
            }
            self.site.var.remint(ctx)
        }
    }
}

impl<R: Rt, S: StreamFormat> BuiltIn<R> for ReadMany<S> {
    const EFFECT: Effect = Effect::Async;
    const NAME: &str = S::READ_MANY;

    fn init<'a, 'b, 'c, 'd>(
        ctx: &'a mut CompileCtx<R>,
        _typ: &'a FnType,
        resolved: Option<&'d FnType>,
        _scope: &'b Scope,
        _from: &'c [Node<R>],
        top_id: ExprId,
    ) -> Result<Box<dyn Apply<R>>> {
        let var = RtVar::new(ctx, top_id);
        let target = CastTarget::of_batch(&ctx.env, resolved);
        Ok(Box::new(Self::with(Site::new(&ctx.env, var, target))))
    }

    fn image_decode(
        ctx: &mut ExecCtx<'_, R>,
        _from: &[Node<R>],
        buf: &mut &[u8],
    ) -> Result<Box<dyn Apply<R>>, PackError> {
        Ok(Box::new(Self::with(Site::image_decode(ctx, buf)?)))
    }
}

impl<R: Rt, S: StreamFormat> Apply<R> for ReadMany<S> {
    /// A run exists only once a cycle ran.
    fn image_encode(&self, buf: &mut ImageBuf) -> Result<(), PackError> {
        if self.run.is_some() {
            return Err(PackError::Application(image::NOT_QUIESCENT));
        }
        self.site.image_encode(buf)
    }

    fn update(&mut self, ctx: &mut ExecCtx<'_, R>, from: &mut [Node<R>]) -> &TagValue {
        self.site.labels(ctx, from);
        match seam_arg(ctx, &mut from[2]) {
            (Some(Value::I64(n)), _) => {
                self.batch = usize::try_from(n).unwrap_or(1).max(1)
            }
            (Some(_), _) => self.batch = usize::MAX,
            (None, _) => (),
        }
        let (clock, clock_fired) = seam_arg(ctx, &mut from[3]);
        let clock = clock.as_ref().and_then(rep::variant).map(|(tag, _)| tag.clone());
        self.free = clock.as_deref() == Some("Free");
        let mut out = None;
        if let (Some(stream), true) = seam_arg(ctx, &mut from[4])
            && self.run.is_none()
        {
            match stream_of(&stream) {
                Some(stream) => {
                    self.run = Some(Run { stream, asked: 1, started: 0, reading: None })
                }
                None => out = Some(no_stream()),
            }
        }
        if clock_fired {
            match clock.as_deref() {
                Some("Next") => {
                    if let Some(run) = &mut self.run {
                        run.asked += 1
                    }
                }
                Some("Stop") => self.end(ctx),
                _ => (),
            }
        }
        if let Some(read) = self.site.found::<R, S::Front>(ctx, self.batch)
            && let Some(run) = &mut self.run
        {
            run.reading = None;
            match read {
                Ok(mut read) if !read.is_empty() => {
                    run.asked += self.free as u64;
                    out = Some(Value::Array(ValArray::from_iter_exact(read.drain(..))))
                }
                Ok(_) => out = Some(eof()),
                Err(e) => out = Some(e),
            }
            if !matches!(out, Some(Value::Array(_))) {
                self.end(ctx)
            }
        }
        if let Some(run) = &mut self.run
            && run.reading.is_none()
            && run.asked > run.started
        {
            run.started += 1;
            let stream = run.stream.clone();
            let reading = self.site.launch(ctx, stream);
            if let Some(run) = &mut self.run {
                run.reading = Some(reading)
            }
        }
        match out {
            Some(v) => self.out.set(TagValue::fired(v)),
            None => self.out.ride(),
        }
    }

    fn typecheck0(
        &mut self,
        _ctx: &mut CompileCtx<R>,
        _from: &mut [Node<R>],
    ) -> Result<()> {
        Ok(())
    }

    fn typecheck1(
        &mut self,
        ctx: &mut CompileCtx<R>,
        _from: &mut [Node<R>],
        resolved: &FnType,
    ) -> Result<()> {
        self.site.retarget(&ctx.env, CastTarget::of_batch(&ctx.env, Some(resolved)));
        Ok(())
    }

    fn delete(&mut self, ctx: &mut ExecCtx<'_, R>) {
        self.end(ctx);
        self.site.var.release(ctx)
    }

    /// A sleep ends the run: its read is aborted with nothing taken, and
    /// the stream delivered after the wake starts another.
    fn sleep(&mut self, ctx: &mut ExecCtx<'_, R>) {
        self.end(ctx);
        self.out = TagValue::phantom()
    }
}
