use ahash::AHashMap;
use anyhow::Result;
use arcstr::{ArcStr, literal};
use enumflags2::BitFlags;
use extended_notify::{
    ArcPath, Event as NEvent, EventBatch, EventHandler, EventKind, Id, Interest, Watcher,
    WatcherConfigBuilder,
};
use futures::{SinkExt, TryFutureExt, channel::mpsc};
use graphix_compiler::{
    Apply, BindId, BuiltIn, CBATCH_POOL, CompileCtx, CustomBuiltinType, ExecCtx, Node,
    Rt, Scope, TagValue,
    effects::Effect,
    errf,
    expr::ExprId,
    image::{self, ImageBuf},
    node::WakeBit,
    rep,
    typ::FnType,
};
use graphix_package_core::{CachedVals, Invocation, RtVar, seam_arg, seam_tick};
use netidx_core::pack::{Pack, PackError};
use netidx_derive::IntoValue;
use netidx_value::{FromValue, ValArray, Value};
use parking_lot::Mutex;
use poolshark::{global::GPooled, local::LPooled};
use std::{
    any::Any,
    cmp::Ordering,
    fmt::Debug,
    hash::{Hash, Hasher},
    marker::PhantomData,
    ops::Deref,
    sync::Arc,
    time::Duration,
};

#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
#[repr(transparent)]
struct WInterest(Interest);

impl Deref for WInterest {
    type Target = Interest;

    fn deref(&self) -> &Self::Target {
        &self.0
    }
}

macro_rules! impl_value_conv {
    ($enum:ident { $($variant:ident),* $(,)? }) => {
        impl FromValue for $enum {
            fn from_value(v: Value) -> anyhow::Result<Self> {
                match rep::read_variant(&v) {
                    Some((s, p)) if p.elems().is_empty() => match s.as_str() {
                        $(stringify!($variant) => Ok(Self(Interest::$variant)),)*
                        _ => Err(anyhow::anyhow!("Invalid {} variant: {}", stringify!($enum), s)),
                    },
                    _ => Err(anyhow::anyhow!("Expected a variant for {}, got: {:?}", stringify!($enum), v)),
                }
            }
        }

        impl Into<Value> for $enum {
            fn into(self) -> Value {
                let tag = match *self {
                    $(Interest::$variant => literal!(stringify!($variant)),)*
                };
                rep::make_variant(tag, [])
            }
        }
    };
}

impl_value_conv!(WInterest {
    Established,
    Any,
    Access,
    AccessOpen,
    AccessClose,
    AccessRead,
    AccessOther,
    Create,
    CreateFile,
    CreateFolder,
    CreateOther,
    Modify,
    ModifyData,
    ModifyDataSize,
    ModifyDataContent,
    ModifyDataOther,
    ModifyMetadata,
    ModifyMetadataAccessTime,
    ModifyMetadataWriteTime,
    ModifyMetadataPermissions,
    ModifyMetadataOwnership,
    ModifyMetadataExtended,
    ModifyMetadataOther,
    ModifyRename,
    ModifyRenameTo,
    ModifyRenameFrom,
    ModifyRenameBoth,
    ModifyRenameOther,
    ModifyOther,
    Delete,
    DeleteFile,
    DeleteFolder,
    DeleteOther,
    Other,
});

#[derive(Debug)]
pub(crate) struct WEvent(NEvent);

impl CustomBuiltinType for WEvent {}

#[derive(Debug, Clone)]
struct NotifyChan {
    tx: mpsc::Sender<GPooled<Vec<(BindId, Box<dyn CustomBuiltinType>)>>>,
    idmap: Arc<Mutex<AHashMap<Id, BindId>>>,
}

impl EventHandler for NotifyChan {
    fn handle_event(
        &mut self,
        mut event: EventBatch,
    ) -> impl Future<Output = Result<()>> + Send {
        let mut batch = CBATCH_POOL.take();
        let idmap = self.idmap.lock();
        for (id, ev) in event.drain(..) {
            if let Some(id) = idmap.get(&id) {
                let wb: Box<dyn CustomBuiltinType> = Box::new(WEvent(ev));
                batch.push((*id, wb));
            }
        }
        drop(idmap);
        self.tx.send(batch).map_err(anyhow::Error::from)
    }
}

#[derive(Debug)]
struct Watched {
    w: extended_notify::Watched,
    idmap: Arc<Mutex<AHashMap<Id, BindId>>>,
}

impl Drop for Watched {
    fn drop(&mut self) {
        self.idmap.lock().remove(&self.w.id());
    }
}

/// A path as the program names it: a Windows canonical path's `\\?\`
/// prefix dropped wherever the plain form means the same.
fn utf8_path(p: ArcPath) -> Value {
    Value::String(arcstr::format!("{}", dunce::simplified(&p).display()))
}

#[derive(Debug, Clone)]
struct WatcherValue {
    watcher: Watcher,
    idmap: Arc<Mutex<AHashMap<Id, BindId>>>,
}

graphix_package_core::impl_abstract_arc!(@identity WatcherValue.idmap);

impl WatcherValue {
    fn add(
        &self,
        id: BindId,
        path: &str,
        interest: BitFlags<Interest>,
    ) -> Result<Watched> {
        let mut idmap = self.idmap.lock();
        let w = self.watcher.add(path.into(), interest)?;
        idmap.insert(w.id(), id);
        drop(idmap);
        Ok(Watched { w, idmap: Arc::clone(&self.idmap) })
    }
}

graphix_package_core::abstract_wrapper!(
    WatcherValue,
    static WATCHER_WRAPPER = "sys::fs::watch::Watcher"
);

#[derive(Debug, Clone)]
struct WatchValue {
    _watched: Arc<Watched>,
    bind_id: BindId,
}

impl PartialEq for WatchValue {
    fn eq(&self, other: &Self) -> bool {
        self.bind_id == other.bind_id
    }
}

impl Eq for WatchValue {}

impl PartialOrd for WatchValue {
    fn partial_cmp(&self, other: &Self) -> Option<Ordering> {
        Some(self.cmp(other))
    }
}

impl Ord for WatchValue {
    fn cmp(&self, other: &Self) -> Ordering {
        self.bind_id.cmp(&other.bind_id)
    }
}

impl Hash for WatchValue {
    fn hash<H: Hasher>(&self, state: &mut H) {
        self.bind_id.hash(state)
    }
}

graphix_package_core::impl_no_pack!(WatchValue);

graphix_package_core::abstract_wrapper!(
    WatchValue,
    static WATCH_VALUE_WRAPPER = "sys::fs::watch::Watch"
);

#[derive(Debug)]
pub(crate) struct CreateWatcher {
    poll_interval: Option<Duration>,
    batch_size: Option<i64>,
    out: TagValue,
}

impl CreateWatcher {
    fn with(poll_interval: Option<Duration>, batch_size: Option<i64>) -> Self {
        Self { poll_interval, batch_size, out: TagValue::phantom() }
    }
}

impl<R: Rt> BuiltIn<R> for CreateWatcher {
    const EFFECT: Effect = Effect::Async;
    const NAME: &str = crate::sig::sys_watch_create::NAME;

    fn init<'a, 'b, 'c, 'd>(
        _ctx: &'a mut CompileCtx<R>,
        _fntyp: &'a FnType,
        _resolved: Option<&'d FnType>,
        _scope: &'b Scope,
        _args: &'c [Node<R>],
        _top_id: ExprId,
    ) -> Result<Box<dyn Apply<R>>> {
        Ok(Box::new(Self::with(None, None)))
    }

    fn image_decode(
        _ctx: &mut ExecCtx<'_, R>,
        _from: &[Node<R>],
        buf: &mut &[u8],
    ) -> Result<Box<dyn Apply<R>>, PackError> {
        let poll_interval = Pack::decode(buf)?;
        let batch_size = Pack::decode(buf)?;
        Ok(Box::new(Self::with(poll_interval, batch_size)))
    }
}

impl<R: Rt> Apply<R> for CreateWatcher {
    fn image_encode(&self, buf: &mut ImageBuf) -> Result<(), PackError> {
        self.poll_interval.encode(buf)?;
        self.batch_size.encode(buf)
    }

    fn update(&mut self, ctx: &mut ExecCtx<'_, R>, from: &mut [Node<R>]) -> &TagValue {
        use crate::sig::sys_watch_create::index as a;
        let (poll_interval, pi_fired) = seam_arg(ctx, &mut from[a::poll_interval]);
        let (batch_size, bs_fired) = seam_arg(ctx, &mut from[a::poll_batch_size]);
        let trigger = seam_tick(from[a::trigger].update(ctx)).is_some();
        // a bad setting is an error when it is delivered, not every cycle after
        match poll_interval.and_then(|v| v.cast_to::<Option<Duration>>().ok().flatten()) {
            Some(pi) if pi < Duration::from_millis(100) => {
                if pi_fired {
                    let e = errf!("WatchError", "poll_interval must be >= 100ms");
                    return self.out.set(TagValue::fired(e));
                }
            }
            Some(pi) => self.poll_interval = Some(pi),
            None => (),
        }
        match batch_size.and_then(|v| v.cast_to::<Option<i64>>().ok().flatten()) {
            Some(bs) if bs < 0 => {
                if bs_fired {
                    let e = errf!("WatchError", "batch_size must be >= 0");
                    return self.out.set(TagValue::fired(e));
                }
            }
            Some(bs) => self.batch_size = Some(bs),
            None => (),
        }
        if trigger {
            let idmap = Arc::new(Mutex::new(AHashMap::default()));
            let (notify_tx, notify_rx) = mpsc::channel(10);
            let notify_tx = NotifyChan { tx: notify_tx, idmap: idmap.clone() };
            let mut builder = WatcherConfigBuilder::default();
            if let Some(pi) = &self.poll_interval {
                builder.poll_interval(*pi);
            }
            if let Some(bs) = &self.batch_size {
                builder.poll_batch(*bs as usize);
            }
            let watcher_result = builder
                .event_handler(notify_tx)
                .build()
                .map_err(|e| anyhow::anyhow!("{e:#}"))
                .and_then(|c| c.start());
            match watcher_result {
                Ok(watcher) => {
                    ctx.rt.watch(notify_rx);
                    self.out.set(TagValue::fired(
                        WATCHER_WRAPPER.wrap(WatcherValue { watcher, idmap }),
                    ))
                }
                Err(e) => self.out.set(TagValue::fired(errf!(
                    "WatchError",
                    "failed to create watcher: {e:#}"
                ))),
            }
        } else {
            self.out.ride()
        }
    }

    fn sleep(&mut self, _ctx: &mut ExecCtx<'_, R>) {}
}

#[derive(Debug)]
pub(crate) struct WatchApply {
    slept: WakeBit,
    interest: Option<BitFlags<Interest>>,
    path: Option<ArcStr>,
    watcher_val: Option<Value>,
    out: TagValue,
}

impl WatchApply {
    fn with(interest: Option<BitFlags<Interest>>, path: Option<ArcStr>) -> Self {
        Self {
            slept: WakeBit::default(),
            interest,
            path,
            watcher_val: None,
            out: TagValue::phantom(),
        }
    }
}

impl<R: Rt> BuiltIn<R> for WatchApply {
    const EFFECT: Effect = Effect::Async;
    const NAME: &str = crate::sig::sys_watch_watch::NAME;

    fn init<'a, 'b, 'c, 'd>(
        _ctx: &'a mut CompileCtx<R>,
        _typ: &'a FnType,
        _resolved: Option<&'d FnType>,
        _scope: &'b Scope,
        _from: &'c [Node<R>],
        _top_id: ExprId,
    ) -> Result<Box<dyn Apply<R>>> {
        Ok(Box::new(Self::with(None, None)))
    }

    fn image_decode(
        _ctx: &mut ExecCtx<'_, R>,
        _from: &[Node<R>],
        buf: &mut &[u8],
    ) -> Result<Box<dyn Apply<R>>, PackError> {
        let interest = Pack::decode(buf)?;
        let path = Pack::decode(buf)?;
        Ok(Box::new(Self::with(interest, path)))
    }
}

impl<R: Rt> Apply<R> for WatchApply {
    /// `watcher_val` holds a live OS watcher.
    fn image_encode(&self, buf: &mut ImageBuf) -> Result<(), PackError> {
        if self.watcher_val.is_some() {
            return Err(PackError::Application(image::NOT_QUIESCENT));
        }
        self.interest.encode(buf)?;
        self.path.encode(buf)
    }

    fn update(&mut self, ctx: &mut ExecCtx<'_, R>, from: &mut [Node<R>]) -> &TagValue {
        // CR claude for eric: [bug/low] At the wake this update builds a new Watch over
        // the standing arguments and outputs it fired in the wake cycle itself. So
        // count(watch::watch(w, p)$) in an arm that sleeps and wakes goes from 1 to 2
        // though nothing fired, against the rule that a wake fires nothing for anyone.
        // design/async_sleep_outputs.md says the watch is rebuilt at the wake, but not
        // whether the rebuild is an event; a timer or after_idle resumed the same way
        // fires only at its own event. Decide whether the rebuilt handle is delivered
        // MOVED (WatchStream would then re-extract on a moved argument, as it does on
        // its own wake), or whether this exception is written into the rule. probe:
        // design/review-2026-11-16/repro/sys-io-watch-fires-at-wake.gx (sys-io-07)
        use crate::sig::sys_watch_watch::index as a;
        let woke = self.slept.take();
        let (interest, interest_fired) = seam_arg(ctx, &mut from[a::interest]);
        let (watcher, watcher_fired) = seam_arg(ctx, &mut from[a::watcher]);
        let (path, path_fired) = seam_arg(ctx, &mut from[a::path]);
        let up = woke || interest_fired || watcher_fired || path_fired;
        if let Some(Ok(mut int)) =
            interest.map(|v| v.cast_to::<LPooled<Vec<WInterest>>>())
        {
            let int = int.drain(..).fold(BitFlags::empty(), |mut acc, fl| {
                acc.insert(fl.0);
                acc
            });
            self.interest = Some(int);
        }
        if let Some(watcher_val) = watcher {
            self.watcher_val = Some(watcher_val);
        }
        if let Some(Ok(path)) = path.map(|v| v.cast_to::<ArcStr>()) {
            self.path = Some(path);
        }
        if up
            && let Some(path) = &self.path
            && let Some(interest) = self.interest
            && let Some(Value::Abstract(ref a)) = self.watcher_val
        {
            if let Some(wv) = a.downcast_ref::<WatcherValue>() {
                let bind_id = BindId::new();
                match wv.add(bind_id, path, interest) {
                    Ok(watched) => {
                        return self.out.set(TagValue::fired(
                            WATCH_VALUE_WRAPPER.wrap(WatchValue {
                                _watched: Arc::new(watched),
                                bind_id,
                            }),
                        ));
                    }
                    Err(e) => {
                        return self
                            .out
                            .set(TagValue::fired(errf!("WatchError", "{e:#}")));
                    }
                }
            }
        }
        self.out.ride()
    }

    fn sleep(&mut self, _ctx: &mut ExecCtx<'_, R>) {
        self.out = TagValue::phantom();
        self.slept.set();
        self.interest = None;
        self.path = None;
        self.watcher_val = None;
    }
}

/// The watches `v` holds, a watch or an array or map of them, onto
/// `out` in the order `v` holds them, each once.
// CR claude for claude: [perf/low] The dedup by out.contains makes this quadratic in
// the watches an argument holds, and WatchStream::update runs it over every argument at
// each fire. A map of watches that grows one at a time (a tree watcher) costs O(n^3)
// over the program's life. Fix: track the ids already seen in an
// LPooled<AHashSet<BindId>> (or poolshark IntSet) and push only on first insert, which
// keeps argument order. Found by reading; not run. (sys-io-09)
fn extract_bind_ids(v: &Value, out: &mut Vec<BindId>) {
    let add = |v: &Value| {
        if let Value::Abstract(a) = v
            && let Some(wv) = a.downcast_ref::<WatchValue>()
            && !out.contains(&wv.bind_id)
        {
            out.push(wv.bind_id)
        }
    };
    graphix_package_core::spread(std::slice::from_ref(v)).for_each(add)
}

/// What a watch stream outputs per event.
pub(crate) trait WatchKind: Debug + Send + Sync + 'static {
    const NAME: &str;
    fn convert(w: &WEvent) -> Value;
}

#[derive(Debug)]
pub(crate) struct PathKind;

impl WatchKind for PathKind {
    const NAME: &str = crate::sig::sys_watch_path::NAME;

    fn convert(w: &WEvent) -> Value {
        w.0.paths.iter().next().map(|p| utf8_path(p.clone())).unwrap_or(Value::Null)
    }
}

#[derive(Debug)]
pub(crate) struct EventsKind;

impl WatchKind for EventsKind {
    const NAME: &str = crate::sig::sys_watch_events::NAME;

    fn convert(w: &WEvent) -> Value {
        let event: Value = match &w.0.event {
            EventKind::Event(int) => WInterest(*int).into(),
            EventKind::Error(_) => unreachable!(),
        };
        #[derive(IntoValue)]
        #[value(shape = "graphix_compiler::rep::GraphixShape")]
        struct Fields {
            event: Value,
            paths: ValArray,
        }
        let paths =
            ValArray::from_iter_exact(w.0.paths.iter().map(|p| utf8_path(p.clone())));
        Fields { event, paths }.into()
    }
}

pub(crate) type WatchPath = WatchStream<PathKind>;
pub(crate) type WatchEvents = WatchStream<EventsKind>;

/// The events of a set of watches, one per cycle: every event of a cycle
/// is written to the stream's own variable, and the runtime delivers the
/// writes to one variable a cycle apart.
#[derive(Debug)]
pub(crate) struct WatchStream<K: WatchKind> {
    var: RtVar,
    cached: CachedVals,
    /// The watches, in the order the argument holds them: a cycle's
    /// events of several are output in this order.
    bind_ids: Vec<BindId>,
    out: TagValue,
    /// Asleep since the last update: the first update after watches again.
    slept: WakeBit,
    kind: PhantomData<K>,
}

impl<R: Rt, K: WatchKind> BuiltIn<R> for WatchStream<K> {
    const EFFECT: Effect = Effect::Async;
    const NAME: &str = K::NAME;

    fn init<'a, 'b, 'c, 'd>(
        ctx: &'a mut CompileCtx<R>,
        _typ: &'a FnType,
        _resolved: Option<&'d FnType>,
        _scope: &'b Scope,
        from: &'c [Node<R>],
        top_id: ExprId,
    ) -> Result<Box<dyn Apply<R>>> {
        Ok(Box::new(Self::with(RtVar::new(ctx, top_id), CachedVals::new(from))))
    }

    fn image_decode(
        ctx: &mut ExecCtx<'_, R>,
        _from: &[Node<R>],
        buf: &mut &[u8],
    ) -> Result<Box<dyn Apply<R>>, PackError> {
        let var = RtVar::image_decode(ctx, buf)?;
        let cached = CachedVals::image_decode(buf)?;
        Ok(Box::new(Self::with(var, cached)))
    }
}

impl<K: WatchKind> WatchStream<K> {
    fn with(var: RtVar, cached: CachedVals) -> Self {
        Self {
            var,
            cached,
            bind_ids: Vec::new(),
            out: TagValue::phantom(),
            slept: WakeBit::default(),
            kind: PhantomData,
        }
    }

    fn unwatch<R: Rt>(&mut self, ctx: &mut ExecCtx<'_, R>) {
        for bid in self.bind_ids.drain(..) {
            ctx.unref_var(bid, self.var.top_id());
        }
    }
}

impl<R: Rt, K: WatchKind> Apply<R> for WatchStream<K> {
    /// `bind_ids` are registered watches on live OS watchers.
    fn image_encode(&self, buf: &mut ImageBuf) -> Result<(), PackError> {
        if !self.bind_ids.is_empty() {
            return Err(PackError::Application(image::NOT_QUIESCENT));
        }
        self.var.image_encode(buf)?;
        self.cached.image_encode(buf)
    }

    fn update(&mut self, ctx: &mut ExecCtx<'_, R>, from: &mut [Node<R>]) -> &TagValue {
        let invocation = self.cached.update(ctx, from);
        if let Invocation::Bottom { fresh } = invocation {
            return self.out.set_bottom(fresh);
        }
        let woke = self.slept.take();
        if invocation == Invocation::Fired || woke {
            self.unwatch(ctx);
            for v in self.cached.values().flatten() {
                extract_bind_ids(v, &mut self.bind_ids);
            }
            for bid in &self.bind_ids {
                ctx.ref_var(*bid, self.var.top_id());
            }
        }
        for bid in &self.bind_ids {
            // every reader of the watch sees its event: borrowed, not taken
            let v = ctx.event.with_custom(bid, |cbt| {
                let w = (cbt as &dyn Any).downcast_ref::<WEvent>()?;
                Some(match &w.0.event {
                    EventKind::Error(e) => errf!("WatchError", "{e:#}"),
                    EventKind::Event(_) => K::convert(w),
                })
            });
            if let Some(v) = v {
                ctx.rt.set_var(self.var.id, v);
            }
        }
        match ctx.event.variables.remove(&self.var.id) {
            Some(tv) => self.out.set(TagValue::fired(tv.value_cloned())),
            None => self.out.ride(),
        }
    }

    fn sleep(&mut self, ctx: &mut ExecCtx<'_, R>) {
        self.out = TagValue::phantom();
        self.unwatch(ctx);
        self.slept.set();
        self.var.remint(ctx);
    }

    fn delete(&mut self, ctx: &mut ExecCtx<'_, R>) {
        self.unwatch(ctx);
        self.var.release(ctx);
    }
}
