use crate::{
    CachedVals, Invocation, Resident, RtVar, bottom_of, iter::InFlight, seam_tick,
    seam_value,
};
use anyhow::{Result, bail};
use arcstr::literal;
use graphix_compiler::{
    Apply, BindId, BuiltIn, CompileCtx, ExecCtx, Node, Refs, Scope, Tag, TagValue,
    effects::Effect,
    err,
    expr::ExprId,
    image::{self, ImageBuf},
    node::{coretraits, genn},
    typ::{FnType, Type},
};
use netidx::subscriber::Value;
use netidx_core::pack::{Pack, PackError, decode_varint, encode_varint};
use poolshark::local::LPooled;
use smallvec::SmallVec;
use std::{collections::VecDeque, time::Duration};
use tokio::time::Instant;

#[derive(Debug)]
pub(crate) struct FilterErr {
    out: Resident,
}

impl FilterErr {
    fn new() -> Self {
        Self { out: Resident::phantom() }
    }
}

impl BuiltIn for FilterErr {
    const EFFECT: Effect = Effect::Sync;
    const NAME: &str = crate::sig::core_filter_err::NAME;

    fn init<'a, 'b, 'c, 'd>(
        _ctx: &'a mut CompileCtx,
        _typ: &'a FnType,
        _resolved: Option<&'d FnType>,
        _scope: &'b Scope,
        _from: &'c [Node],
        _top_id: ExprId,
    ) -> Result<Box<dyn Apply>> {
        Ok(Box::new(Self::new()))
    }

    fn image_decode(
        _ctx: &mut ExecCtx<'_>,
        from: &[Node],
        _buf: &mut &[u8],
    ) -> Result<Box<dyn Apply>, PackError> {
        if from.len() != crate::sig::core_filter_err::ARITY {
            return Err(PackError::InvalidFormat);
        }
        Ok(Box::new(Self::new()))
    }
}

impl Apply for FilterErr {
    fn image_encode(&self, _buf: &mut ImageBuf) -> Result<(), PackError> {
        Ok(())
    }

    fn update(&mut self, ctx: &mut ExecCtx<'_>, from: &mut [Node]) -> &TagValue {
        let x = from[crate::sig::core_filter_err::index::e].update(ctx);
        if let Some(bottom) = self.out.eclipse([x.tag()]) {
            return bottom;
        }
        match seam_tick(x) {
            Some(tv) if tv.with_value(|v| matches!(v, Value::Error(_))) => {
                self.out.set(tv.clone())
            }
            _ => self.out.ride(),
        }
    }

    fn sleep(&mut self, _ctx: &mut ExecCtx<'_>) {}

    fn reborn(&mut self, _ctx: &mut ExecCtx<'_>) {
        self.out.clear();
    }

    fn can_park(&self) -> bool {
        true
    }
}

#[derive(Debug)]
pub(crate) struct Once {
    val: bool,
    out: TagValue,
}

impl Once {
    fn with(val: bool) -> Self {
        Once { val, out: TagValue::phantom() }
    }
}

impl BuiltIn for Once {
    fn image_decode(
        ctx: &mut ExecCtx<'_>,
        from: &[Node],
        buf: &mut &[u8],
    ) -> Result<Box<dyn Apply>, PackError> {
        let _ = ctx;
        if from.len() != crate::sig::core_once::ARITY {
            return Err(PackError::InvalidFormat);
        }
        Ok(Box::new(Once::with(bool::decode(buf)?)))
    }

    const EFFECT: Effect = Effect::Sync;
    const NAME: &str = crate::sig::core_once::NAME;

    fn init<'a, 'b, 'c, 'd>(
        _ctx: &'a mut CompileCtx,
        _typ: &'a FnType,
        _resolved: Option<&'d FnType>,
        _scope: &'b Scope,
        _from: &'c [Node],
        _top_id: ExprId,
    ) -> Result<Box<dyn Apply>> {
        Ok(Box::new(Once::with(false)))
    }
}

impl Apply for Once {
    fn image_encode(&self, buf: &mut ImageBuf) -> Result<(), PackError> {
        self.val.encode(buf)
    }

    fn update(&mut self, ctx: &mut ExecCtx<'_>, from: &mut [Node]) -> &TagValue {
        let Some(v) = from.get_mut(crate::sig::core_once::index::v) else {
            return self.out.ride();
        };
        let x = v.update(ctx);
        if self.val {
            return self.out.ride();
        }
        if let Some(bottom) = bottom_of([x.tag()]) {
            return bottom;
        }
        match seam_tick(x) {
            Some(tv) => {
                self.val = true;
                self.out.set(tv.clone())
            }
            None => self.out.ride(),
        }
    }

    fn sleep(&mut self, _ctx: &mut ExecCtx<'_>) {}

    fn reborn(&mut self, _ctx: &mut ExecCtx<'_>) {
        self.val = false;
        self.out = TagValue::phantom();
    }

    fn can_park(&self) -> bool {
        true
    }
}

/// Set the count `#n` gives take and skip: a fired `#n` restarts it, and
/// a standing one seeds a count not running (after a rebirth, or at a
/// birth whose fire a sibling consumed).
fn seed_count(n: &TagValue, left: &mut Option<usize>) {
    if let Some(tv) = seam_value(n)
        && (tv.is_fired() || left.is_none())
        && let Ok(n) = tv.value_cloned().cast_to::<i64>()
    {
        // a negative count is none
        *left = Some(n.max(0) as usize)
    }
}

/// `take` (`TAKE`) passes `#n` updates and drops the rest; `skip` drops
/// `#n` updates and passes the rest.
#[derive(Debug)]
pub(crate) struct Counted<const TAKE: bool> {
    n: Option<usize>,
    out: Resident,
}

impl<const TAKE: bool> Counted<TAKE> {
    fn with(n: Option<usize>) -> Self {
        Counted { n, out: Resident::phantom() }
    }

    const N: usize = if TAKE {
        crate::sig::core_take::index::n
    } else {
        crate::sig::core_skip::index::n
    };
    const E: usize = if TAKE {
        crate::sig::core_take::index::e
    } else {
        crate::sig::core_skip::index::e
    };
}

pub(crate) type Take = Counted<true>;
pub(crate) type Skip = Counted<false>;

impl<const TAKE: bool> BuiltIn for Counted<TAKE> {
    fn image_decode(
        _ctx: &mut ExecCtx<'_>,
        from: &[Node],
        buf: &mut &[u8],
    ) -> Result<Box<dyn Apply>, PackError> {
        let arity = if TAKE {
            crate::sig::core_take::ARITY
        } else {
            crate::sig::core_skip::ARITY
        };
        if from.len() != arity {
            return Err(PackError::InvalidFormat);
        }
        let n = Option::<u64>::decode(buf)?
            .map(|n| usize::try_from(n).map_err(|_| PackError::InvalidFormat))
            .transpose()?;
        Ok(Box::new(Self::with(n)))
    }

    const EFFECT: Effect = Effect::Sync;
    const NAME: &str =
        if TAKE { crate::sig::core_take::NAME } else { crate::sig::core_skip::NAME };

    fn init<'a, 'b, 'c, 'd>(
        _ctx: &'a mut CompileCtx,
        _typ: &'a FnType,
        _resolved: Option<&'d FnType>,
        _scope: &'b Scope,
        _from: &'c [Node],
        _top_id: ExprId,
    ) -> Result<Box<dyn Apply>> {
        Ok(Box::new(Self::with(None)))
    }
}

impl<const TAKE: bool> Apply for Counted<TAKE> {
    fn image_encode(&self, buf: &mut ImageBuf) -> Result<(), PackError> {
        self.n.map(|n| n as u64).encode(buf)
    }

    fn update(&mut self, ctx: &mut ExecCtx<'_>, from: &mut [Node]) -> &TagValue {
        let n = from[Self::N].update(ctx);
        let n_tag = n.tag();
        seed_count(n, &mut self.n);
        let x = from[Self::E].update(ctx);
        if TAKE && self.n == Some(0) {
            return self.out.ride();
        }
        if let Some(bottom) = self.out.eclipse([n_tag, x.tag()]) {
            return bottom;
        }
        let res = seam_tick(x).and_then(|tv| {
            let counting = matches!(self.n, Some(n) if n > 0);
            if let Some(n) = &mut self.n
                && *n > 0
            {
                *n -= 1;
            }
            // take passes while its count runs; skip once it has run out,
            // or when it has none
            (counting == TAKE).then(|| tv.clone())
        });
        match res {
            Some(tv) => self.out.set(tv),
            None => self.out.ride(),
        }
    }

    fn sleep(&mut self, _ctx: &mut ExecCtx<'_>) {}

    fn reborn(&mut self, _ctx: &mut ExecCtx<'_>) {
        self.n = None;
        self.out.clear();
    }

    fn can_park(&self) -> bool {
        true
    }
}

/// Feeds each input value to `pred` and emits it when `pred` returns
/// `true`. A new input arriving while `pred` is still working replaces
/// the pending value; wrap with `queue` for strict pairing.
#[derive(Debug)]
pub(crate) struct Filter {
    pred: genn::Callback,
    pending: Option<Value>,
    out: Resident,
}

impl Filter {
    fn with(pred: genn::Callback) -> Self {
        Self { pred, pending: None, out: Resident::phantom() }
    }
}

impl BuiltIn for Filter {
    const EFFECT: Effect = Effect::Sync;
    const NAME: &str = crate::sig::core_filter::NAME;

    fn init<'a, 'b, 'c, 'd>(
        ctx: &'a mut CompileCtx,
        typ: &'a FnType,
        resolved: Option<&'d FnType>,
        scope: &'b Scope,
        from: &'c [Node],
        top_id: ExprId,
    ) -> Result<Box<dyn Apply>> {
        use crate::sig::core_filter::{ARITY, index as a};
        match from.len() {
            ARITY => {
                let ptyp = match &resolved.unwrap_or(typ).args[a::f].typ {
                    Type::Fn(ft) => ft.clone(),
                    t => bail!("expected a function not {t}"),
                };
                let pred = genn::Callback::new(ctx, scope, &ptyp, &["x"], top_id)?;
                Ok(Box::new(Self::with(pred)))
            }
            _ => bail!("expected two arguments"),
        }
    }

    fn image_decode(
        ctx: &mut ExecCtx<'_>,
        from: &[Node],
        buf: &mut &[u8],
    ) -> Result<Box<dyn Apply>, PackError> {
        if from.len() != crate::sig::core_filter::ARITY {
            return Err(PackError::InvalidFormat);
        }
        let pred = genn::Callback::image_decode(ctx, buf)?;
        if pred.args().len() != 1 {
            return Err(PackError::InvalidFormat);
        }
        Ok(Box::new(Self::with(pred)))
    }
}

impl Apply for Filter {
    fn image_encode(&self, buf: &mut ImageBuf) -> Result<(), PackError> {
        if self.pending.is_some() {
            return Err(PackError::Application(image::NOT_QUIESCENT));
        }
        self.pred.image_encode(buf)
    }

    fn update(&mut self, ctx: &mut ExecCtx<'_>, from: &mut [Node]) -> &TagValue {
        use crate::sig::core_filter::index as a;
        let f = from[a::f].update(ctx);
        let f_tag = f.tag();
        if let Some(tv) = seam_value(f) {
            self.pred.feed_fn(ctx, tv.clone());
        }
        let x = from[a::v].update(ctx);
        let x_tag = x.tag();
        if f_tag.is_bottom() {
            self.pending = None;
            return self.out.eclipse([f_tag, x_tag]).expect("f is bottom");
        }
        if let Some(tv) = seam_value(x) {
            self.pending = Some(tv.value_cloned());
            self.pred.feed_arg(ctx, 0, tv.clone());
        }
        let pred = self.pred.update(ctx);
        if let Some(bottom) = self.out.eclipse([f_tag, x_tag, pred.tag()]) {
            return bottom;
        }
        let res = seam_tick(pred).and_then(|b| match b.value_cloned() {
            Value::Bool(true) => self.pending.clone().map(|v| {
                let tag = if x_tag.triggers() { x_tag.join(b.tag()) } else { b.tag() };
                TagValue::tagged(v, tag)
            }),
            _ => None,
        });
        match res {
            Some(tv) => self.out.set(tv),
            None => self.out.ride(),
        }
    }

    fn typecheck0(&mut self, ctx: &mut CompileCtx, _from: &mut [Node]) -> Result<()> {
        self.pred.typecheck0(ctx)
    }

    fn refs(&self, refs: &mut Refs) {
        self.pred.refs(refs)
    }

    fn delete(&mut self, ctx: &mut ExecCtx<'_>) {
        self.pred.delete(ctx);
    }

    fn sleep(&mut self, ctx: &mut ExecCtx<'_>) {
        self.pred.sleep(ctx);
    }

    fn reborn(&mut self, _ctx: &mut ExecCtx<'_>) {
        self.pending = None;
        self.out.clear();
    }
}

#[derive(Debug)]
pub(crate) struct Queue {
    triggered: usize,
    /// Each waiting value with its arrival number.
    queue: VecDeque<(u64, Value)>,
    /// How many values have arrived.
    pushed: u64,
    /// The values numbered below it were flushed, even those that had not
    /// arrived yet.
    floor: u64,
    sent: InFlight<(u64, Value)>,
    var: RtVar,
    out: Resident,
}

impl Queue {
    fn new(var: RtVar) -> Self {
        Self {
            triggered: 0,
            queue: VecDeque::new(),
            pushed: 0,
            floor: 0,
            sent: InFlight::default(),
            var,
            out: Resident::phantom(),
        }
    }
}

impl BuiltIn for Queue {
    fn image_decode(
        ctx: &mut ExecCtx<'_>,
        from: &[Node],
        buf: &mut &[u8],
    ) -> Result<Box<dyn Apply>, PackError> {
        if from.len() != crate::sig::core_queue::ARITY {
            return Err(PackError::InvalidFormat);
        }
        Ok(Box::new(Self::new(RtVar::image_decode(ctx, buf)?)))
    }

    const NAME: &str = crate::sig::core_queue::NAME;

    fn init<'a, 'b, 'c, 'd>(
        ctx: &'a mut CompileCtx,
        _typ: &'a FnType,
        _resolved: Option<&'d FnType>,
        _scope: &'b Scope,
        from: &'c [Node],
        top_id: ExprId,
    ) -> Result<Box<dyn Apply>> {
        match from.len() {
            crate::sig::core_queue::ARITY => {
                Ok(Box::new(Self::new(RtVar::new(ctx, top_id))))
            }
            _ => {
                bail!("queue: expected four arguments (#clock, #flush, #flush_before, v)")
            }
        }
    }
}

impl Apply for Queue {
    fn image_encode(&self, buf: &mut ImageBuf) -> Result<(), PackError> {
        // banked fires and arrivals exist only once a cycle ran
        if self.triggered > 0 || self.pushed > 0 || !self.sent.is_empty() {
            return Err(PackError::Application(image::NOT_QUIESCENT));
        }
        self.var.image_encode(buf)
    }

    fn update(&mut self, ctx: &mut ExecCtx<'_>, from: &mut [Node]) -> &TagValue {
        use crate::sig::core_queue::index as a;
        let fired = seam_tick(from[a::clock].update(ctx)).is_some();
        let cleared = seam_tick(from[a::flush].update(ctx)).is_some();
        let before = seam_tick(from[a::flush_before].update(ctx));
        let before = before.and_then(|tv| match tv.value_cloned() {
            Value::I64(n) => Some(n),
            _ => None,
        });
        let x = from[a::v].update(ctx);
        let x_tag = x.tag();
        if fired {
            self.triggered += 1;
        }
        if cleared {
            self.queue.clear();
            self.floor = self.floor.max(self.pushed);
        }
        if let Some(n) = before {
            self.floor = self.floor.max(n.max(0) as u64);
            let floor = self.floor;
            self.queue.retain(|(i, _)| *i >= floor);
        }
        if let Some(tv) = seam_tick(x) {
            if self.pushed >= self.floor {
                self.queue.push_back((self.pushed, tv.value_cloned()));
            }
            self.pushed += 1;
        }
        let bottom = bottom_of([x_tag]);
        let received = match self.sent.receive_item(ctx, &self.var) {
            Some(((i, _), v)) if i >= self.floor => Some(v),
            Some(_) => {
                self.triggered += 1;
                None
            }
            None => None,
        };
        while self.triggered > 0
            && let Some((i, v)) = self.queue.pop_front()
        {
            self.triggered -= 1;
            self.sent.send(ctx, &self.var, (i, v.clone()), v);
        }
        match received {
            Some(v) => self.out.set(TagValue::fired(v)),
            None => self.out.ride_or(bottom),
        }
    }

    fn delete(&mut self, ctx: &mut ExecCtx<'_>) {
        self.var.release(ctx);
    }

    fn sleep(&mut self, ctx: &mut ExecCtx<'_>) {
        self.var.remint(ctx);
        let back: SmallVec<[(u64, Value); 4]> = self.sent.take_back().collect();
        self.triggered += back.len();
        for item in back.into_iter().rev() {
            if item.0 >= self.floor {
                self.queue.push_front(item)
            }
        }
        self.out.clear();
    }

    fn reborn(&mut self, _ctx: &mut ExecCtx<'_>) {
        self.queue.clear();
        self.triggered = 0;
        self.pushed = 0;
        self.floor = 0;
        self.out.clear();
    }
}

#[derive(Debug)]
pub(crate) struct Hold {
    triggered: usize,
    current: Option<Value>,
    out: TagValue,
}

impl Hold {
    fn with(triggered: usize, current: Option<Value>) -> Self {
        Self { triggered, current, out: TagValue::phantom() }
    }
}

impl BuiltIn for Hold {
    fn image_decode(
        ctx: &mut ExecCtx<'_>,
        from: &[Node],
        buf: &mut &[u8],
    ) -> Result<Box<dyn Apply>, PackError> {
        let _ = ctx;
        if from.len() != crate::sig::core_hold::ARITY {
            return Err(PackError::InvalidFormat);
        }
        let triggered =
            usize::try_from(decode_varint(buf)?).map_err(|_| PackError::InvalidFormat)?;
        let current = Pack::decode(buf)?;
        Ok(Box::new(Self::with(triggered, current)))
    }

    const EFFECT: Effect = Effect::Sync;
    const NAME: &str = crate::sig::core_hold::NAME;

    fn init<'a, 'b, 'c, 'd>(
        _ctx: &'a mut CompileCtx,
        _typ: &'a FnType,
        _resolved: Option<&'d FnType>,
        _scope: &'b Scope,
        from: &'c [Node],
        _top_id: ExprId,
    ) -> Result<Box<dyn Apply>> {
        match from.len() {
            crate::sig::core_hold::ARITY => Ok(Box::new(Self::with(0, None))),
            _ => bail!("expected two arguments"),
        }
    }
}

impl Apply for Hold {
    fn image_encode(&self, buf: &mut ImageBuf) -> Result<(), PackError> {
        encode_varint(self.triggered as u64, buf);
        self.current.encode(buf)
    }

    fn update(&mut self, ctx: &mut ExecCtx<'_>, from: &mut [Node]) -> &TagValue {
        use crate::sig::core_hold::index as a;
        let mut tick_tag: Option<Tag> = None;
        if let Some(tv) = seam_tick(from[a::clock].update(ctx)) {
            self.triggered += 1;
            tick_tag = Some(tv.tag());
        }
        if let Some(tv) = seam_tick(from[a::v].update(ctx)) {
            self.current = Some(tv.value_cloned());
            let t = tv.tag();
            tick_tag = Some(match tick_tag {
                None => t,
                Some(prev) => prev.join(t),
            });
        }
        if self.triggered > 0
            && let Some(tag) = tick_tag
            && let Some(v) = self.current.take()
        {
            self.triggered -= 1;
            self.out.set(TagValue::tagged(v, tag))
        } else {
            self.out.ride()
        }
    }

    fn delete(&mut self, _: &mut ExecCtx<'_>) {}

    fn sleep(&mut self, _: &mut ExecCtx<'_>) {}

    fn reborn(&mut self, _ctx: &mut ExecCtx<'_>) {
        self.triggered = 0;
        self.current = None;
        self.out = TagValue::phantom();
    }

    fn can_park(&self) -> bool {
        true
    }
}

#[derive(Debug)]
enum RangeItem {
    /// Half-open span `[next, end)` with `next < end`.
    Span { next: i64, end: i64 },
    /// Deferred error queued behind any earlier elements.
    Err(Value),
}

#[derive(Debug)]
pub(crate) struct Range {
    var: RtVar,
    args: CachedVals,
    queue: VecDeque<RangeItem>,
    in_flight: bool,
    out: TagValue,
}

impl Range {
    fn with(var: RtVar, args: CachedVals) -> Self {
        Range {
            var,
            args,
            queue: VecDeque::new(),
            in_flight: false,
            out: TagValue::phantom(),
        }
    }

    fn pump(&mut self, ctx: &mut ExecCtx<'_>) {
        if self.in_flight {
            return;
        }
        let Some(front) = self.queue.front_mut() else {
            return;
        };
        let next_val = match front {
            RangeItem::Span { next, end } => {
                let v = *next;
                if v + 1 < *end {
                    *next = v + 1;
                } else {
                    self.queue.pop_front();
                }
                Value::I64(v)
            }
            RangeItem::Err(_) => match self.queue.pop_front() {
                Some(RangeItem::Err(e)) => e,
                _ => unreachable!(),
            },
        };
        ctx.rt.set_var(self.var.id, next_val);
        self.in_flight = true;
    }
}

impl BuiltIn for Range {
    fn image_decode(
        ctx: &mut ExecCtx<'_>,
        from: &[Node],
        buf: &mut &[u8],
    ) -> Result<Box<dyn Apply>, PackError> {
        if from.len() != crate::sig::core_range::ARITY {
            return Err(PackError::InvalidFormat);
        }
        let var = RtVar::image_decode(ctx, buf)?;
        let args = CachedVals::image_decode(from, buf)?;
        Ok(Box::new(Self::with(var, args)))
    }

    const NAME: &str = crate::sig::core_range::NAME;

    fn init<'a, 'b, 'c, 'd>(
        ctx: &'a mut CompileCtx,
        _typ: &'a FnType,
        _resolved: Option<&'d FnType>,
        _scope: &'b Scope,
        from: &'c [Node],
        top_id: ExprId,
    ) -> Result<Box<dyn Apply>> {
        let var = RtVar::new(ctx, top_id);
        let args = CachedVals::new(from);
        Ok(Box::new(Self::with(var, args)))
    }
}

impl Apply for Range {
    fn image_encode(&self, buf: &mut ImageBuf) -> Result<(), PackError> {
        if self.in_flight || !self.queue.is_empty() {
            return Err(PackError::Application(image::NOT_QUIESCENT));
        }
        self.var.image_encode(buf)?;
        self.args.image_encode(buf)
    }

    fn update(&mut self, ctx: &mut ExecCtx<'_>, from: &mut [Node]) -> &TagValue {
        use crate::sig::core_range::index as a;
        let invocation = self.args.update(ctx, from);
        let delivered = ctx.event.variables.get(&self.var.id).map(|tv| tv.value_cloned());
        if delivered.is_some() {
            self.in_flight = false;
        }
        if let Invocation::Fired(_) = invocation {
            match (self.args.value(a::i), self.args.value(a::j)) {
                (Some(Value::I64(i)), Some(Value::I64(j))) if i <= j => {
                    if i < j {
                        self.queue.push_back(RangeItem::Span { next: *i, end: *j });
                    }
                }
                _ => {
                    let e = literal!("RangeError");
                    self.queue.push_back(RangeItem::Err(err!(
                        e,
                        "invalid args i must be <= j"
                    )));
                }
            }
        }
        self.pump(ctx);
        match delivered {
            Some(v) => self.out.set(TagValue::fired(v)),
            None => match invocation {
                Invocation::Bottom(tag) => self.out.set_bottom_as(tag),
                _ => self.out.ride(),
            },
        }
    }

    fn delete(&mut self, ctx: &mut ExecCtx<'_>) {
        self.var.release(ctx);
    }

    fn sleep(&mut self, ctx: &mut ExecCtx<'_>) {
        self.var.remint(ctx);
        self.queue.clear();
        self.in_flight = false;
        self.out = TagValue::phantom();
    }

    fn reborn(&mut self, _ctx: &mut ExecCtx<'_>) {
        self.queue.clear();
        self.in_flight = false;
        self.out = TagValue::phantom();
    }
}

/// Where a throttle stands between emissions.
#[derive(Debug, Clone, Copy)]
enum Run {
    /// nothing emitted since it started or was reborn
    Idle,
    /// emitted at `last`, nothing held
    Open { last: Instant },
    /// emitted at `last`; `tid`'s timer releases the value held
    Pending { last: Instant, tid: BindId },
    /// emitted at `last`, a value held across a sleep: its timer starts
    /// again at the next update
    Held { last: Instant },
}

#[derive(Debug)]
pub(crate) struct Throttle {
    wait: Duration,
    run: Run,
    top_id: ExprId,
    last_v: Option<Value>,
    out: Resident,
}

impl Throttle {
    fn with(wait: Duration, top_id: ExprId, last_v: Option<Value>) -> Self {
        Self { wait, run: Run::Idle, top_id, last_v, out: Resident::phantom() }
    }
}

impl BuiltIn for Throttle {
    fn image_decode(
        ctx: &mut ExecCtx<'_>,
        from: &[Node],
        buf: &mut &[u8],
    ) -> Result<Box<dyn Apply>, PackError> {
        let _ = ctx;
        if from.len() != crate::sig::core_throttle::ARITY {
            return Err(PackError::InvalidFormat);
        }
        let wait = Duration::decode(buf)?;
        let top_id = ExprId::decode(buf)?;
        let last_v = Pack::decode(buf)?;
        Ok(Box::new(Self::with(wait, top_id, last_v)))
    }

    const NAME: &str = crate::sig::core_throttle::NAME;

    fn init<'a, 'b, 'c, 'd>(
        _ctx: &'a mut CompileCtx,
        _typ: &'a FnType,
        _resolved: Option<&'d FnType>,
        _scope: &'b Scope,
        _from: &'c [Node],
        top_id: ExprId,
    ) -> Result<Box<dyn Apply>> {
        Ok(Box::new(Self::with(Duration::ZERO, top_id, None)))
    }
}

impl Apply for Throttle {
    fn image_encode(&self, buf: &mut ImageBuf) -> Result<(), PackError> {
        // a running timer and its wall-clock mark exist only once a cycle ran
        if !matches!(self.run, Run::Idle) {
            return Err(PackError::Application(image::NOT_QUIESCENT));
        }
        self.wait.encode(buf)?;
        self.top_id.encode(buf)?;
        self.last_v.encode(buf)
    }

    fn update(&mut self, ctx: &mut ExecCtx<'_>, from: &mut [Node]) -> &TagValue {
        // A standing or fired duration retunes the wait; only a fired
        // delivery of the throttled arg is an event to throttle.
        use crate::sig::core_throttle::index as a;
        let rate = from[a::rate].update(ctx);
        let rate_tag = rate.tag();
        let new_wait = seam_value(rate)
            .and_then(|tv| {
                tv.with_value(|v| match v {
                    Value::Duration(d) => Some(**d),
                    _ => None,
                })
            })
            .filter(|d| *d != self.wait);
        let x = from[a::v].update(ctx);
        let x_tag = x.tag();
        let mut up1 = false;
        if let Some(tv) = seam_tick(x) {
            up1 = true;
            self.last_v = Some(tv.value_cloned());
        }
        // a value held for a timer delivers; a bottom stands in place of
        // a ride
        let bottom = bottom_of([rate_tag, x_tag]);
        macro_rules! ride {
            () => {
                return self.out.ride_or(bottom)
            };
        }
        macro_rules! emit {
            ($tag:expr) => {{
                match self.last_v.clone() {
                    Some(v) => return self.out.set(TagValue::tagged(v, $tag)),
                    None => ride!(),
                }
            }};
        }
        // emit now if the wait since `last` has passed, else hold the
        // value for a timer
        macro_rules! maybe_schedule {
            ($last:expr, $tag:expr) => {{
                let (last, now) = ($last, Instant::now());
                if now - last >= self.wait {
                    self.run = Run::Open { last: now };
                    emit!($tag)
                } else {
                    let tid = BindId::new();
                    ctx.ref_var(tid, self.top_id);
                    ctx.rt.set_timer(tid, self.wait - (now - last));
                    self.run = Run::Pending { last, tid };
                    ride!()
                }
            }};
        }
        if let Some(d) = new_wait {
            self.wait = d;
            if let Run::Pending { last, tid } = self.run {
                ctx.release_var(tid, self.top_id);
                maybe_schedule!(last, Tag::FIRED)
            }
        }
        if let Run::Held { last } = self.run {
            let rem =
                self.wait.saturating_sub(Instant::now().saturating_duration_since(last));
            let tid = BindId::new();
            ctx.ref_var(tid, self.top_id);
            ctx.rt.set_timer(tid, rem);
            self.run = Run::Pending { last, tid };
            if !up1 {
                ride!()
            }
        }
        if up1 {
            match self.run {
                Run::Idle => {
                    self.run = Run::Open { last: Instant::now() };
                    emit!(x_tag)
                }
                Run::Open { last } => maybe_schedule!(last, x_tag),
                Run::Pending { .. } | Run::Held { .. } => (),
            }
        }
        if let Run::Pending { tid, .. } = self.run
            && ctx.event.variables.contains_key(&tid)
        {
            ctx.release_var(tid, self.top_id);
            self.run = Run::Open { last: Instant::now() };
            emit!(Tag::FIRED)
        }
        ride!()
    }

    fn delete(&mut self, ctx: &mut ExecCtx<'_>) {
        if let Run::Pending { tid, .. } = self.run {
            ctx.release_var(tid, self.top_id);
        }
    }

    fn sleep(&mut self, ctx: &mut ExecCtx<'_>) {
        self.delete(ctx);
        if let Run::Pending { last, .. } = self.run {
            self.run = Run::Held { last };
        }
        self.out.clear();
    }

    fn reborn(&mut self, _ctx: &mut ExecCtx<'_>) {
        self.run = Run::Idle;
        self.last_v = None;
        self.out.clear();
    }
}

#[derive(Debug)]
pub(crate) struct Count {
    count: i64,
    out: Resident,
}

impl Count {
    fn with(count: i64) -> Self {
        Count { count, out: Resident::phantom() }
    }
}

impl BuiltIn for Count {
    fn image_decode(
        ctx: &mut ExecCtx<'_>,
        from: &[Node],
        buf: &mut &[u8],
    ) -> Result<Box<dyn Apply>, PackError> {
        let _ = ctx;
        if from.len() != crate::sig::core_count::ARITY {
            return Err(PackError::InvalidFormat);
        }
        Ok(Box::new(Count::with(i64::decode(buf)?)))
    }

    const EFFECT: Effect = Effect::Sync;
    const NAME: &str = crate::sig::core_count::NAME;

    fn init<'a, 'b, 'c, 'd>(
        _ctx: &'a mut CompileCtx,
        _typ: &'a FnType,
        _resolved: Option<&'d FnType>,
        _scope: &'b Scope,
        _from: &'c [Node],
        _top_id: ExprId,
    ) -> Result<Box<dyn Apply>> {
        Ok(Box::new(Count::with(0)))
    }
}

impl Apply for Count {
    fn image_encode(&self, buf: &mut ImageBuf) -> Result<(), PackError> {
        self.count.encode(buf)
    }

    fn update(&mut self, ctx: &mut ExecCtx<'_>, from: &mut [Node]) -> &TagValue {
        let x = from[crate::sig::core_count::index::x].update(ctx);
        if let Some(bottom) = self.out.eclipse([x.tag()]) {
            return bottom;
        }
        match seam_tick(x) {
            Some(tv) => {
                self.count += 1;
                self.out.set(TagValue::tagged(Value::I64(self.count), tv.tag()))
            }
            None => self.out.ride(),
        }
    }

    fn sleep(&mut self, _ctx: &mut ExecCtx<'_>) {}

    fn reborn(&mut self, _ctx: &mut ExecCtx<'_>) {
        self.count = 0;
        self.out.clear();
    }

    fn can_park(&self) -> bool {
        true
    }
}

/// The last value, as compared; the output; the argument type when it
/// holds a reference, which compares by what it names.
#[derive(Debug)]
pub(crate) struct Uniq(Option<Value>, TagValue, Option<Type>);

impl Uniq {
    fn new(ctx: &CompileCtx, last: Option<Value>, from: &[Node]) -> Self {
        let refs = from
            .get(crate::sig::core_uniq::index::v)
            .map(|n| n.typ())
            .filter(|t| t.compares_refs(&ctx.env));
        Self(last, TagValue::phantom(), refs.cloned())
    }
}

impl BuiltIn for Uniq {
    fn image_decode(
        ctx: &mut ExecCtx<'_>,
        from: &[Node],
        buf: &mut &[u8],
    ) -> Result<Box<dyn Apply>, PackError> {
        if from.len() != crate::sig::core_uniq::ARITY {
            return Err(PackError::InvalidFormat);
        }
        Ok(Box::new(Uniq::new(ctx, Pack::decode(buf)?, from)))
    }

    const EFFECT: Effect = Effect::Sync;
    const NAME: &str = crate::sig::core_uniq::NAME;

    fn init<'a, 'b, 'c, 'd>(
        ctx: &'a mut CompileCtx,
        _typ: &'a FnType,
        _resolved: Option<&'d FnType>,
        _scope: &'b Scope,
        from: &'c [Node],
        _top_id: ExprId,
    ) -> Result<Box<dyn Apply>> {
        Ok(Box::new(Uniq::new(ctx, None, from)))
    }
}

impl Apply for Uniq {
    fn image_encode(&self, buf: &mut ImageBuf) -> Result<(), PackError> {
        self.0.encode(buf)
    }

    fn update(&mut self, ctx: &mut ExecCtx<'_>, from: &mut [Node]) -> &TagValue {
        let (last, out) = (&mut self.0, &mut self.1);
        let tv = from[crate::sig::core_uniq::index::v].update(ctx);
        // a bottom input is a bottom output, and what comes back from it
        // is new
        if tv.tag().is_bottom() {
            *last = None;
            return out.set_bottom_as(tv.tag());
        }
        let Some(tick) = seam_tick(tv) else {
            return out.ride();
        };
        let tag = tick.tag();
        let v = tick.value_cloned();
        let cmp = match &self.2 {
            Some(t) => ctx.ref_targets(t, &v),
            None => v.clone(),
        };
        // one allocation is one value when every equality is structural:
        // a core Eq implementation need not be reflexive
        let changed = match last.as_ref() {
            Some(l) if !coretraits::eq_hooks_live(&ctx.env) => !structural_eq(l, &cmp),
            _ => coretraits::with_value_hooks(ctx, || Some(&cmp) != last.as_ref()),
        };
        if changed {
            *last = Some(cmp);
            out.set(TagValue::tagged(v, tag))
        } else {
            out.ride()
        }
    }

    fn sleep(&mut self, _ctx: &mut ExecCtx<'_>) {}

    fn reborn(&mut self, _ctx: &mut ExecCtx<'_>) {
        self.0 = None;
        self.1 = TagValue::phantom();
    }

    fn can_park(&self) -> bool {
        true
    }
}

/// `a == b` where every equality is structural, an array or a map both
/// share equal without a walk.
pub(crate) fn structural_eq(a: &Value, b: &Value) -> bool {
    let mut pairs: LPooled<Vec<(&Value, &Value)>> = LPooled::take();
    pairs.push((a, b));
    while let Some(pair) = pairs.pop() {
        match pair {
            (Value::Array(l), Value::Array(r)) => {
                if l.len() != r.len() {
                    return false;
                }
                if !std::ptr::eq(l[..].as_ptr(), r[..].as_ptr()) {
                    pairs.extend(l.iter().zip(r.iter()));
                }
            }
            (Value::Map(l), Value::Map(r)) => {
                if l.len() != r.len() {
                    return false;
                }
                if l.root().map(|n| n.identity()) != r.root().map(|n| n.identity()) {
                    for ((kl, vl), (kr, vr)) in l.into_iter().zip(r.into_iter()) {
                        pairs.push((kl, kr));
                        pairs.push((vl, vr));
                    }
                }
            }
            (Value::Error(l), Value::Error(r)) => pairs.push((&**l, &**r)),
            (l, r) if l != r => return false,
            _ => (),
        }
    }
    true
}
