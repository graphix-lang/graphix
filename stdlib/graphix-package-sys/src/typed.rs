//! Typed reads of a stream: a format's values taken off the front of a
//! stream's buffer by a task, and cast on the runtime's thread.

use crate::{HalfTurn, Halves, eof, io::MAX_FILL, io_failed, ioerr, stream_of};
use anyhow::Result;
use bytes::Bytes;
use futures::{SinkExt, channel::mpsc};
use graphix_compiler::{
    Apply, BindId, BuiltIn, CBATCH_POOL, CompileCtx, CustomBuiltinType, ExecCtx, Node,
    Scope, Tag, TagValue,
    arg::Arity,
    effects::Effect,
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
    /// Expected argument count of `READ`.
    const READ_ARITY: usize;
    /// Where `READ` takes its labels and its input, among its arguments.
    const READ_LABELS: Labels;
    const READ_INPUT: usize;
    /// The builtin that reads a stream in batches.
    const READ_MANY: &str;
    /// Expected argument count of `READ_MANY`.
    const MANY_ARITY: usize;
    /// Where `READ_MANY` takes its labels, `#batch`, `#clock` and its
    /// stream, among its arguments.
    const MANY_LABELS: Labels;
    const MANY_BATCH: usize;
    const MANY_CLOCK: usize;
    const MANY_STREAM: usize;
}

/// Where a reader takes `#strict`, `#buf_size` and `#limit`, among its
/// arguments.
#[derive(Debug, Clone, Copy)]
pub struct Labels {
    pub strict: usize,
    pub buf_size: usize,
    pub limit: usize,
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

/// The bytes one value may take where nothing says otherwise.
const DEFAULT_LIMIT: usize = 16 << 20;

fn over(limit: usize) -> Value {
    ioerr!(InvalidInput, "a value of more than {limit} bytes: raise #limit to read it")
        .into_error()
}

/// How many of the values `found` come before the first that takes more
/// than `limit` bytes, counted from the end of the value before it.
fn within(found: &[(Value, usize)], limit: usize) -> usize {
    let mut start = 0;
    let fits = |(_, end): &&(Value, usize)| {
        let fits = end - start <= limit;
        start = *end;
        fits
    };
    found.iter().take_while(fits).count()
}

/// Post what `stream` holds under `id`, after a read of up to `buf_size`
/// bytes where it holds nothing, and do as told: take the bytes the
/// values answered took, or read more and post again. The values are
/// parsed and cast on the runtime's thread, where they are used.
async fn read_front(
    stream: Arc<Halves>,
    turn: HalfTurn,
    id: BindId,
    mut tx: mpsc::Sender<Posts>,
    buf_size: usize,
) {
    turn.wait().await;
    let mut guard = stream.reader().await;
    let mut more = guard.as_ref().is_some_and(|s| s.held() == 0);
    let mut at_end = false;
    loop {
        let held = match guard.as_mut() {
            None => Err(ioerr!(Closed, "stream unavailable").into_error()),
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
                    Err(e) => {
                        Err(io_failed(format_args!("read failed"), &e).into_error())
                    }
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
    /// The most bytes one value takes: the stream holds no more than
    /// these and a read of `buf_size` before a value is refused.
    limit: usize,
    tx: Option<mpsc::Sender<Posts>>,
}

impl Site {
    fn new(env: &graphix_compiler::env::Env, var: RtVar, target: CastTarget) -> Self {
        let exact = target.holds_exact_number(env);
        Self {
            var,
            target,
            exact,
            strict: false,
            buf_size: 4 << 20,
            limit: DEFAULT_LIMIT,
            tx: None,
        }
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

    fn image_decode(ctx: &mut ExecCtx<'_>, buf: &mut &[u8]) -> Result<Self, PackError> {
        use netidx_core::pack::Pack;
        let var = RtVar::image_decode(ctx, buf)?;
        let target = CastTarget::decode(buf)?;
        Ok(Self::new(&ctx.env, var, target))
    }

    // XCR gemini for claude: [bug/medium] `Site::labels` discards the `Tag` of
    // `#strict`, `#buf_size`, and `#limit`, and `ReadOne::update` stamps the
    // synchronous parse output with `input_tag` alone (same tag drop in
    // `CreateWatcher::update` in `watch.rs` for `#poll_interval`/`#poll_batch_size`
    // and `Subscribe::update` in `net.rs` for `#strict`). When a seq step's
    // call evaluates `json::read(#strict: standing_bool, "{\"a\": 1, \"extra\":
    // 2}")$`, `standing_bool` arrives with `Tag::CAUGHT_UP` while the literal
    // string is `Tag::BORN`; dropping `#strict`'s tag stamps `{a: 1}` as
    // `Tag::BORN`, causing `await(t)` to complete immediately on pre-run state
    // (`log=[({a: 1}, 8)]` instead of `[]`). Join the label tags into the
    // emitted `Tag` in `ReadOne::update`, `CreateWatcher::update`, and
    // `Subscribe::update`. (rev1228g-46)
    // 2026-12-28 gemini: Pinned by
    // lang::seq_await::rev1228g_46_reader_label_tags_propagate (Site::labels
    // propagates #strict only; #buf_size and #limit default to module bindings and
    // govern async stream reads).
    /// `#strict`, `#buf_size` and `#limit`, which every reader takes
    /// where `at` says. Returns `#strict`'s tag: synchronous text reads
    /// consume only `#strict` (`#buf_size` and `#limit` govern async stream
    /// reads, which answer in a later cycle).
    fn labels(&mut self, ctx: &mut ExecCtx<'_>, from: &mut [Node], at: Labels) -> Tag {
        let (strict, strict_tag) = seam_arg(ctx, &mut from[at.strict]);
        if let Some(Value::Bool(strict)) = strict {
            self.strict = strict
        }
        if let (Some(Value::U64(n)), _) = seam_arg(ctx, &mut from[at.buf_size]) {
            self.buf_size = n.clamp(1, MAX_FILL) as usize
        }
        if let (Some(Value::U64(n)), _) = seam_arg(ctx, &mut from[at.limit]) {
            self.limit = usize::try_from(n).unwrap_or(usize::MAX)
        }
        strict_tag
    }

    /// Start a read of `stream`.
    fn launch(&mut self, ctx: &mut ExecCtx<'_>, stream: Arc<Halves>) -> AbortHandle {
        let tx = self.tx.get_or_insert_with(|| {
            let (tx, rx) = mpsc::channel(3);
            ctx.rt.watch(rx);
            tx
        });
        let turn = stream.read_turn();
        tokio::spawn(read_front(stream, turn, self.var.id, tx.clone(), self.buf_size))
            .abort_handle()
    }

    /// What this cycle's read answers: at most `max` of the values at
    /// the front of what it holds, cast, or why there are none; nothing
    /// yet where it holds no whole value and reads on. The read is told
    /// what to take. A value over the limit is refused: after the values
    /// before it, and taken where it is whole, or as soon as the read
    /// holds more than the limit of it, nothing taken.
    fn found<F: FrontFormat>(
        &self,
        ctx: &mut ExecCtx<'_>,
        max: usize,
    ) -> Option<std::result::Result<LPooled<Vec<Value>>, Value>> {
        let held: Box<dyn Any> = ctx.event.take_custom(&self.var.id)?;
        let Held { held, told } = *held.downcast::<Held>().ok()?;
        let (data, at_end) = match held {
            Ok(held) => held,
            Err(e) => return Some(Err(e)),
        };
        let (mut found, mut all) = match F::front(&data, max, at_end, self.exact) {
            Ok(found) => found,
            Err(e) => return Some(Err(e)),
        };
        if found.is_empty() && !at_end {
            if data.len() > self.limit {
                return Some(Err(over(self.limit)));
            }
            let _ = told.send(Told::More);
            return None;
        }
        match within(&found, self.limit) {
            fit if fit == found.len() => (),
            0 => {
                let _ = told.send(Told::Take(found[0].1));
                return Some(Err(over(self.limit)));
            }
            fit => {
                all = found[fit - 1].1;
                found.truncate(fit)
            }
        }
        let unnamed = unnamed(self.strict);
        let (read, used) = coretraits::with_display_hooks(ctx, |env| {
            self.target.read_front::<F>(env, &mut found, all, unnamed)
        });
        let _ = told.send(Told::Take(used));
        Some(read)
    }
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

impl<S: StreamFormat> BuiltIn for ReadOne<S> {
    const EFFECT: Effect = Effect::Async;
    const NAME: &str = S::READ;
    const ARITY: Option<Arity> = Some(Arity::fixed(S::READ_ARITY));

    fn init<'a, 'b, 'c, 'd>(
        ctx: &'a mut CompileCtx,
        _typ: &'a FnType,
        resolved: Option<&'d FnType>,
        _scope: &'b Scope,
        _from: &'c [Node],
        top_id: ExprId,
    ) -> Result<Box<dyn Apply>> {
        let var = RtVar::new(ctx, top_id);
        let target = CastTarget::of(&ctx.env, resolved);
        Ok(Box::new(Self::with(Site::new(&ctx.env, var, target))))
    }

    fn image_decode(
        ctx: &mut ExecCtx<'_>,
        from: &[Node],
        buf: &mut &[u8],
    ) -> Result<Box<dyn Apply>, PackError> {
        if from.len() != S::READ_ARITY {
            return Err(PackError::InvalidFormat);
        }
        Ok(Box::new(Self::with(Site::image_decode(ctx, buf)?)))
    }
}

impl<S: StreamFormat> Apply for ReadOne<S> {
    /// A read in flight, asked or answered exists only once a cycle ran.
    fn image_encode(&self, buf: &mut ImageBuf) -> Result<(), PackError> {
        if self.reading.is_some() || !self.asked.is_empty() || !self.ready.is_empty() {
            return Err(PackError::Application(image::NOT_QUIESCENT));
        }
        self.site.image_encode(buf)
    }

    fn update(&mut self, ctx: &mut ExecCtx<'_>, from: &mut [Node]) -> &TagValue {
        let labels_tag = self.site.labels(ctx, from, S::READ_LABELS);
        let mut tag = Tag::FIRED;
        let (input, input_tag) = seam_arg(ctx, &mut from[S::READ_INPUT]);
        if let Some(input) = input.filter(|_| input_tag.is_fired()) {
            match stream_of(&input) {
                Some(stream) => self.asked.push_back(stream),
                None => {
                    if let Some(args) = S::Text::args(&input, self.site.exact) {
                        let (parsed, unnamed) =
                            (S::Text::parse(args), unnamed(self.site.strict));
                        let target = &self.site.target;
                        // text read behind no other answer answers now
                        if self.ready.is_empty() {
                            tag = input_tag.join(labels_tag)
                        }
                        self.ready.push_back(coretraits::with_display_hooks(ctx, |env| {
                            S::Text::read(target, env, parsed, unnamed)
                        }))
                    }
                }
            }
        }
        if let Some(read) = self.site.found::<S::Front>(ctx, 1) {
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
                self.out.set(TagValue::tagged(v, tag))
            }
            None => self.out.ride(),
        }
    }

    fn typecheck0(&mut self, _ctx: &mut CompileCtx, _from: &mut [Node]) -> Result<()> {
        Ok(())
    }

    fn typecheck1(
        &mut self,
        ctx: &mut CompileCtx,
        _from: &mut [Node],
        resolved: &FnType,
    ) -> Result<()> {
        self.site.retarget(&ctx.env, CastTarget::of(&ctx.env, Some(resolved)));
        Ok(())
    }

    fn delete(&mut self, ctx: &mut ExecCtx<'_>) {
        self.stop();
        self.site.var.release(ctx)
    }

    /// A read in flight is aborted with nothing taken from its stream,
    /// and what was asked or answered and not delivered is dropped.
    fn sleep(&mut self, ctx: &mut ExecCtx<'_>) {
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
    fn end(&mut self, ctx: &mut ExecCtx<'_>) {
        if let Some(run) = self.run.take() {
            if let Some(reading) = run.reading {
                reading.abort()
            }
            self.site.var.remint(ctx)
        }
    }
}

impl<S: StreamFormat> BuiltIn for ReadMany<S> {
    const EFFECT: Effect = Effect::Async;
    const NAME: &str = S::READ_MANY;
    const ARITY: Option<Arity> = Some(Arity::fixed(S::MANY_ARITY));

    fn init<'a, 'b, 'c, 'd>(
        ctx: &'a mut CompileCtx,
        _typ: &'a FnType,
        resolved: Option<&'d FnType>,
        _scope: &'b Scope,
        _from: &'c [Node],
        top_id: ExprId,
    ) -> Result<Box<dyn Apply>> {
        let var = RtVar::new(ctx, top_id);
        let target = CastTarget::of_batch(&ctx.env, resolved);
        Ok(Box::new(Self::with(Site::new(&ctx.env, var, target))))
    }

    fn image_decode(
        ctx: &mut ExecCtx<'_>,
        from: &[Node],
        buf: &mut &[u8],
    ) -> Result<Box<dyn Apply>, PackError> {
        if from.len() != S::MANY_ARITY {
            return Err(PackError::InvalidFormat);
        }
        Ok(Box::new(Self::with(Site::image_decode(ctx, buf)?)))
    }
}

impl<S: StreamFormat> Apply for ReadMany<S> {
    /// A run exists only once a cycle ran.
    fn image_encode(&self, buf: &mut ImageBuf) -> Result<(), PackError> {
        if self.run.is_some() {
            return Err(PackError::Application(image::NOT_QUIESCENT));
        }
        self.site.image_encode(buf)
    }

    fn update(&mut self, ctx: &mut ExecCtx<'_>, from: &mut [Node]) -> &TagValue {
        let _ = self.site.labels(ctx, from, S::MANY_LABELS);
        match seam_arg(ctx, &mut from[S::MANY_BATCH]) {
            (Some(Value::I64(n)), _) => {
                self.batch = usize::try_from(n).unwrap_or(1).max(1)
            }
            (Some(_), _) => self.batch = usize::MAX,
            (None, _) => (),
        }
        let (clock, clock_tag) = seam_arg(ctx, &mut from[S::MANY_CLOCK]);
        let clock = clock.as_ref().and_then(rep::variant).map(|(tag, _)| tag.clone());
        self.free = clock.as_deref() == Some("Free");
        if let (Some(stream), tag) = seam_arg(ctx, &mut from[S::MANY_STREAM])
            && tag.is_fired()
            && self.run.is_none()
            && let Some(stream) = stream_of(&stream)
        {
            self.run = Some(Run { stream, asked: 1, started: 0, reading: None })
        }
        if clock_tag.is_fired() {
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
        let mut out = None;
        if let Some(read) = self.site.found::<S::Front>(ctx, self.batch)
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

    fn typecheck0(&mut self, _ctx: &mut CompileCtx, _from: &mut [Node]) -> Result<()> {
        Ok(())
    }

    fn typecheck1(
        &mut self,
        ctx: &mut CompileCtx,
        _from: &mut [Node],
        resolved: &FnType,
    ) -> Result<()> {
        self.site.retarget(&ctx.env, CastTarget::of_batch(&ctx.env, Some(resolved)));
        Ok(())
    }

    fn delete(&mut self, ctx: &mut ExecCtx<'_>) {
        self.end(ctx);
        self.site.var.release(ctx)
    }

    /// A sleep ends the run: its read is aborted with nothing taken, and
    /// the stream delivered after the wake starts another.
    fn sleep(&mut self, ctx: &mut ExecCtx<'_>) {
        self.end(ctx);
        self.out = TagValue::phantom()
    }
}
