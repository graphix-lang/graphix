use anyhow::{Result, anyhow};
use arcstr::literal;
use futures::{channel::mpsc, future, prelude::*};
use graphix_compiler::{
    Apply, BindId, BuiltIn, CBATCH_POOL, CompileCtx, CustomBuiltinType, Event, ExecCtx,
    Node, Scope, TagValue,
    effects::Effect,
    errf,
    expr::ExprId,
    image::{self, ImageBuf},
    node::WakeBit,
    rep,
    typ::{FnType, Type},
};
use graphix_package_core::{
    CachedVals, Invocation, data_target, read_back, write_marked_data,
};
use netidx::publisher::Typ;
use netidx_core::pack::{Pack, PackError};
use netidx_derive::IntoValue;
use netidx_value::{ValArray, Value};
use poolshark::{
    global::{GPooled, Pool},
    local::LPooled,
};
use std::{
    any::Any,
    cmp::Ordering,
    hash::{Hash, Hasher},
    sync::LazyLock,
};

use crate::{
    encoding::{decode_key, decode_value, encode_prefix},
    tree::{TreeInner, TreeValue},
    watch::{Change, ChangeBatch, Registered},
};

#[derive(Debug, Clone)]
struct SubscriptionValue {
    bind_id: BindId,
}

impl PartialEq for SubscriptionValue {
    fn eq(&self, other: &Self) -> bool {
        self.bind_id == other.bind_id
    }
}

impl Eq for SubscriptionValue {}

impl PartialOrd for SubscriptionValue {
    fn partial_cmp(&self, other: &Self) -> Option<Ordering> {
        Some(self.cmp(other))
    }
}

impl Ord for SubscriptionValue {
    fn cmp(&self, other: &Self) -> Ordering {
        self.bind_id.cmp(&other.bind_id)
    }
}

impl Hash for SubscriptionValue {
    fn hash<H: Hasher>(&self, state: &mut H) {
        self.bind_id.hash(state)
    }
}

graphix_package_core::impl_no_pack!(SubscriptionValue);

graphix_package_core::abstract_wrapper!(
    SubscriptionValue,
    static SUBSCRIPTION_WRAPPER = "db::subscription::Subscription"
);

#[derive(Debug)]
enum DbEvent {
    Insert { key: Value, value: Value },
    Remove { key: Value },
}

static EVENT_POOL: LazyLock<Pool<Vec<Result<DbEvent>>>> =
    LazyLock::new(|| Pool::new(128, 4096));

#[derive(Debug)]
struct DbEvents(GPooled<Vec<Result<DbEvent>>>);

impl CustomBuiltinType for DbEvents {}

fn push_event(key_typ: Option<Typ>, change: Change, events: &mut Vec<Result<DbEvent>>) {
    events.push((|| {
        let key = decode_key(key_typ, &change.key)?;
        Ok(match change.value {
            Some(value) => DbEvent::Insert { key, value: decode_value(&value)? },
            None => DbEvent::Remove { key },
        })
    })());
}

/// `events` as one delivery under `bind_id`.
fn delivery(
    bind_id: BindId,
    events: GPooled<Vec<Result<DbEvent>>>,
) -> GPooled<Vec<(BindId, Box<dyn CustomBuiltinType>)>> {
    let mut batch = CBATCH_POOL.take();
    batch.push((bind_id, Box::new(DbEvents(events)) as Box<dyn CustomBuiltinType>));
    batch
}

/// Forward `changes` to the runtime, one batch per delivery the runtime
/// has room for, until the task ends, which ends the watch. A channel the
/// tree's drop closed ends it with an error.
async fn watch(
    _watch: Registered,
    mut changes: mpsc::UnboundedReceiver<ChangeBatch>,
    key_typ: Option<Typ>,
    bind_id: BindId,
    mut tx: mpsc::Sender<GPooled<Vec<(BindId, Box<dyn CustomBuiltinType>)>>>,
) {
    loop {
        let next = changes.next().await;
        if future::poll_fn(|cx| tx.poll_ready(cx)).await.is_err() {
            break;
        }
        let mut batch_events = EVENT_POOL.take();
        let dropped = match next {
            Some(mut batch) => {
                for change in batch.drain(..) {
                    push_event(key_typ, change, &mut batch_events);
                }
                while let Ok(mut batch) = changes.try_recv() {
                    for change in batch.drain(..) {
                        push_event(key_typ, change, &mut batch_events);
                    }
                }
                false
            }
            None => {
                batch_events.push(Err(anyhow!("the tree was dropped")));
                true
            }
        };
        if tx.start_send(delivery(bind_id, batch_events)).is_err() || dropped {
            break;
        }
    }
}

/// Watch `tree` under `prefix`, its changes delivered under `bind_id`;
/// aborting the returned task ends the watch.
fn spawn_watch(
    tree: &TreeInner,
    prefix: &[u8],
    bind_id: BindId,
    tx: mpsc::Sender<GPooled<Vec<(BindId, Box<dyn CustomBuiltinType>)>>>,
) -> tokio::task::AbortHandle {
    let (changes_tx, changes) = mpsc::unbounded();
    let registered = tree.watches.add(prefix, changes_tx);
    tokio::task::spawn(watch(registered, changes, tree.key_typ, bind_id, tx))
        .abort_handle()
}

/// A subscription to a tree's changes under a prefix. The watch is
/// registered in the cycle the subscription fires, so no write issued on
/// that fire is missed; it pauses while its arm sleeps and while an
/// argument is bottom.
#[derive(Debug)]
pub(crate) struct DbSubscribe {
    args: CachedVals,
    bind_id: BindId,
    abort: Option<tokio::task::AbortHandle>,
    slept: WakeBit,
    out: TagValue,
}

impl DbSubscribe {
    fn with(args: CachedVals) -> Self {
        Self {
            args,
            bind_id: BindId::new(),
            abort: None,
            slept: WakeBit::default(),
            out: TagValue::phantom(),
        }
    }
}

impl BuiltIn for DbSubscribe {
    const EFFECT: Effect = Effect::Async;
    const NAME: &str = crate::sig::db_subscription_new::NAME;

    fn init<'a, 'b, 'c, 'd>(
        _ctx: &'a mut CompileCtx,
        _typ: &'a FnType,
        _resolved: Option<&'d FnType>,
        _scope: &'b Scope,
        from: &'c [Node],
        _top_id: ExprId,
    ) -> Result<Box<dyn Apply>> {
        Ok(Box::new(Self::with(CachedVals::new(from))))
    }

    fn image_decode(
        _ctx: &mut ExecCtx<'_>,
        from: &[Node],
        buf: &mut &[u8],
    ) -> Result<Box<dyn Apply>, PackError> {
        if from.len() != crate::sig::db_subscription_new::ARITY {
            return Err(PackError::InvalidFormat);
        }
        let args = CachedVals::image_decode(from, buf)?;
        Ok(Box::new(Self::with(args)))
    }
}

impl DbSubscribe {
    fn stop(&mut self) {
        if let Some(abort) = self.abort.take() {
            abort.abort();
        }
    }

    /// Watch the cached tree under the cached prefix, reporting under the
    /// current bind id; a prefix no key can have watches nothing, and one
    /// that cannot be written as data is the error.
    fn watch(&mut self, ctx: &mut ExecCtx<'_>) -> Result<()> {
        use crate::sig::db_subscription_new::index as a;
        self.stop();
        let Some(TreeValue { inner: tree }) = self.args.get::<TreeValue>(a::t) else {
            return Ok(());
        };
        let prefix = match self.args.value(a::prefix).map(|v| write_marked_data(ctx, v)) {
            None => return Ok(()),
            Some(Err(e)) => return Err(e),
            Some(Ok(Value::Null)) => Ok(GPooled::orphan(vec![])),
            Some(Ok(v)) => encode_prefix(tree.key_typ, &v),
        };
        let Ok(prefix) = prefix else { return Ok(()) };
        let (tx, rx) = mpsc::channel(1);
        ctx.rt.watch(rx);
        self.abort = Some(spawn_watch(&tree, &prefix, self.bind_id, tx));
        Ok(())
    }

    /// `e` as the subscription's one event.
    fn report(&self, ctx: &mut ExecCtx<'_>, e: anyhow::Error) {
        let (mut tx, rx) = mpsc::channel(1);
        let mut events = EVENT_POOL.take();
        events.push(Err(e));
        tx.try_send(delivery(self.bind_id, events)).expect("a new channel has room");
        ctx.rt.watch(rx);
    }
}

impl Apply for DbSubscribe {
    /// A running watch exists only once a cycle has run.
    fn image_encode(&self, buf: &mut ImageBuf) -> Result<(), PackError> {
        if self.abort.is_some() {
            return Err(PackError::Application(image::NOT_QUIESCENT));
        }
        self.args.image_encode(buf)
    }

    fn update(&mut self, ctx: &mut ExecCtx<'_>, from: &mut [Node]) -> &TagValue {
        use crate::sig::db_subscription_new::index as a;
        let prefix = self.args.value(a::prefix).cloned();
        let t = self.args.value(a::t).cloned();
        match self.args.update(ctx, from) {
            Invocation::Bottom(tag) => {
                self.slept = WakeBit::default();
                self.stop();
                self.out.set_bottom_as(tag)
            }
            Invocation::Fired(tag) => {
                self.slept = WakeBit::default();
                if self.abort.is_some()
                    && self.args.value(a::prefix) == prefix.as_ref()
                    && self.args.value(a::t) == t.as_ref()
                {
                    return self.out.retag(tag);
                }
                self.bind_id = BindId::new();
                if let Err(e) = self.watch(ctx) {
                    self.report(ctx, e);
                }
                let sub = SubscriptionValue { bind_id: self.bind_id };
                self.out.set(TagValue::tagged(SUBSCRIPTION_WRAPPER.wrap(sub), tag))
            }
            Invocation::Quiet => {
                // a prefix's error was reported when the subscription fired
                if self.slept.take() && !self.out.tag().is_bottom() {
                    let _ = self.watch(ctx);
                }
                self.out.ride()
            }
        }
    }

    fn sleep(&mut self, _ctx: &mut ExecCtx<'_>) {
        self.stop();
        self.slept.set();
    }

    fn delete(&mut self, _ctx: &mut ExecCtx<'_>) {
        self.stop();
    }
}

fn extract_sub_bind_id(v: &Value) -> Option<BindId> {
    match v {
        Value::Abstract(a) => Some(a.downcast_ref::<SubscriptionValue>()?.bind_id),
        _ => None,
    }
}

fn scan_db_events(
    bind_id: Option<BindId>,
    event: &Event,
    convert: fn(&DbEvent) -> Option<Value>,
) -> Option<Value> {
    let bid = bind_id?;
    event.with_custom(&bid, |cbt| {
        let events = (cbt as &dyn Any).downcast_ref::<DbEvents>()?;
        let mut vals: LPooled<Vec<Value>> = LPooled::take();
        for event in &*events.0 {
            match event {
                Err(e) => return Some(errf!("DbError", "{e:#}")),
                Ok(event) => vals.extend(convert(event)),
            }
        }
        if vals.is_empty() {
            return None;
        }
        Some(Value::Array(ValArray::from_iter_exact(vals.drain(..))))
    })
}

macro_rules! db_event_accessor {
    ($name:ident, $sig:ident, $convert:expr) => {
        #[derive(Debug)]
        pub(crate) struct $name {
            top_id: ExprId,
            cached: CachedVals,
            bind_id: Option<BindId>,
            /// what the events are read back as, where that needs `Cast`
            data: Option<Type>,
            out: TagValue,
        }

        impl $name {
            fn with(top_id: ExprId, cached: CachedVals, data: Option<Type>) -> Self {
                Self { top_id, cached, bind_id: None, data, out: TagValue::phantom() }
            }
        }

        impl BuiltIn for $name {
            const EFFECT: Effect = Effect::Async;
            const NAME: &str = crate::sig::$sig::NAME;

            fn init<'a, 'b, 'c, 'd>(
                ctx: &'a mut CompileCtx,
                _typ: &'a FnType,
                resolved: Option<&'d FnType>,
                _scope: &'b Scope,
                from: &'c [Node],
                top_id: ExprId,
            ) -> Result<Box<dyn Apply>> {
                let cached = CachedVals::new(from);
                let data = data_target(&ctx.env, resolved);
                Ok(Box::new($name::with(top_id, cached, data)))
            }

            fn image_decode(
                _ctx: &mut ExecCtx<'_>,
                from: &[Node],
                buf: &mut &[u8],
            ) -> Result<Box<dyn Apply>, PackError> {
                if from.len() != crate::sig::$sig::ARITY {
                    return Err(PackError::InvalidFormat);
                }
                let top_id = ExprId::decode(buf)?;
                let cached = CachedVals::image_decode(from, buf)?;
                let data = <Option<Type>>::decode(buf)?;
                Ok(Box::new($name::with(top_id, cached, data)))
            }
        }

        impl Apply for $name {
            fn image_encode(&self, buf: &mut ImageBuf) -> Result<(), PackError> {
                self.top_id.encode(buf)?;
                // a subscription value, which a bind id follows, has no
                // image: `cached` refuses it
                self.cached.image_encode(buf)?;
                self.data.encode(buf)
            }

            fn typecheck1(
                &mut self,
                ctx: &mut CompileCtx,
                _from: &mut [Node],
                resolved: &FnType,
            ) -> Result<()> {
                self.data = data_target(&ctx.env, Some(resolved));
                Ok(())
            }

            fn update(&mut self, ctx: &mut ExecCtx<'_>, from: &mut [Node]) -> &TagValue {
                match self.cached.update(ctx, from) {
                    Invocation::Bottom(tag) => {
                        if let Some(bid) = self.bind_id.take() {
                            ctx.unref_var(bid, self.top_id);
                        }
                        return self.out.set_bottom_as(tag);
                    }
                    // after a sleep, the standing subscription again
                    Invocation::Quiet if self.bind_id.is_some() => (),
                    Invocation::Quiet | Invocation::Fired(_) => {
                        let sub = self.cached.value(crate::sig::$sig::index::sub);
                        let new_bid = sub.and_then(extract_sub_bind_id);
                        if new_bid != self.bind_id {
                            if let Some(bid) = self.bind_id.take() {
                                ctx.unref_var(bid, self.top_id);
                            }
                            self.bind_id = new_bid;
                            if let Some(bid) = self.bind_id {
                                ctx.ref_var(bid, self.top_id);
                            }
                        }
                    }
                }
                match scan_db_events(self.bind_id, ctx.event, $convert) {
                    Some(v @ Value::Error(_)) => self.out.set(TagValue::fired(v)),
                    Some(v) => {
                        let v = match &self.data {
                            Some(t) => read_back(ctx, t, &literal!("DbError"), v),
                            None => v,
                        };
                        self.out.set(TagValue::fired(v))
                    }
                    None => self.out.ride(),
                }
            }

            fn sleep(&mut self, ctx: &mut ExecCtx<'_>) {
                self.out = TagValue::phantom();
                if let Some(bid) = self.bind_id.take() {
                    ctx.unref_var(bid, self.top_id);
                }
            }

            fn delete(&mut self, ctx: &mut ExecCtx<'_>) {
                if let Some(bid) = self.bind_id.take() {
                    ctx.unref_var(bid, self.top_id);
                }
            }
        }
    };
}

db_event_accessor!(DbOnChange, db_subscription_on_change, |se| Some(match se {
    DbEvent::Insert { key, value } => {
        rep::make_variant(literal!("Insert"), [key.clone(), value.clone()])
    }
    DbEvent::Remove { key } => {
        rep::make_variant(literal!("Remove"), [key.clone()])
    }
}));

db_event_accessor!(DbOnInsert, db_subscription_on_insert, |se| match se {
    DbEvent::Insert { key, value } => {
        #[derive(IntoValue)]
        #[value(shape = "graphix_compiler::rep::GraphixShape")]
        struct Fields {
            key: Value,
            value: Value,
        }
        Some(Fields { key: key.clone(), value: value.clone() }.into())
    }
    DbEvent::Remove { .. } => None,
});

db_event_accessor!(DbOnRemove, db_subscription_on_remove, |se| match se {
    DbEvent::Remove { key } => {
        #[derive(IntoValue)]
        #[value(shape = "graphix_compiler::rep::GraphixShape")]
        struct Fields {
            key: Value,
        }
        Some(Fields { key: key.clone() }.into())
    }
    DbEvent::Insert { .. } => None,
});

#[cfg(test)]
#[path = "subscribe_test.rs"]
mod test;
