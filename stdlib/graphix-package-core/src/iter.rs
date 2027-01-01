use crate::{CachedVals, EvalCached, ImageState, Resident, RtVar, bottom_of, seam_tick};
use anyhow::Result;
use graphix_compiler::{
    Apply, BuiltIn, CompileCtx, ExecCtx, Node, Scope, TagValue,
    arg::Built,
    effects::Effect,
    env::Env,
    expr::ExprId,
    image::{self, ImageBuf},
    node::{coretraits, list},
    rep,
    typ::{FnType, Type},
};
use netidx::{publisher::Typ, subscriber::Value};
use netidx_core::pack::{Pack, PackError};
use netidx_value::{Num, ValArray};
use poolshark::local::LPooled;
use smallvec::SmallVec;
use std::{cmp::Ordering, collections::VecDeque, fmt::Debug, marker::PhantomData};

/// How `iter` and `iterq` walk a collection: a cursor over a value's
/// elements, one at a time.
pub trait Elements: Debug + Send + Sync + 'static {
    const ITER: &str;
    const ITERQ: &str;
    /// Where `ITER` takes its collection, and `ITERQ` its clock and its
    /// collection, among their arguments.
    const ITER_SOURCE: usize;
    const ITERQ_CLOCK: usize;
    const ITERQ_SOURCE: usize;
    type Cursor: Debug + Send + Sync + 'static;

    /// A cursor at the first element, or `None` when `v` holds none.
    fn cursor(v: Value) -> Option<Self::Cursor>;

    /// The cursor's element, the cursor moved past it; `None` at the end.
    fn next(c: &mut Self::Cursor) -> Option<Value>;
}

/// `iter`: each element of every collection that fires, one per cycle,
/// in order.
#[derive(Debug)]
pub struct Iter<C: Elements> {
    var: RtVar,
    queue: VecDeque<C::Cursor>,
    in_flight: bool,
    out: Resident,
    elems: PhantomData<fn() -> C>,
}

impl<C: Elements> Iter<C> {
    fn new(var: RtVar) -> Self {
        Self {
            var,
            queue: VecDeque::new(),
            in_flight: false,
            out: Resident::phantom(),
            elems: PhantomData,
        }
    }

    fn pump(&mut self, ctx: &mut ExecCtx<'_>) {
        if self.in_flight {
            return;
        }
        while let Some(front) = self.queue.front_mut() {
            if let Some(e) = C::next(front) {
                ctx.rt.set_var(self.var.id, e);
                self.in_flight = true;
                return;
            }
            self.queue.pop_front();
        }
    }
}

impl<C: Elements> BuiltIn for Iter<C> {
    const NAME: &str = C::ITER;

    fn init<'a, 'b, 'c, 'd>(
        ctx: &'a mut CompileCtx,
        _typ: &'a FnType,
        _resolved: Option<&'d FnType>,
        _scope: &'b Scope,
        _from: &'c [Node],
        top_id: ExprId,
    ) -> Result<Box<dyn Apply>> {
        Ok(Box::new(Self::new(RtVar::new(ctx, top_id))))
    }

    fn image_decode(
        ctx: &mut ExecCtx<'_>,
        from: &[Node],
        buf: &mut &[u8],
    ) -> Result<Box<dyn Apply>, PackError> {
        if from.len() <= C::ITER_SOURCE {
            return Err(PackError::InvalidFormat);
        }
        Ok(Box::new(Self::new(RtVar::image_decode(ctx, buf)?)))
    }
}

impl<C: Elements> Apply for Iter<C> {
    fn image_encode(&self, buf: &mut ImageBuf) -> Result<(), PackError> {
        if self.in_flight || !self.queue.is_empty() {
            return Err(PackError::Application(image::NOT_QUIESCENT));
        }
        self.var.image_encode(buf)
    }

    fn update(&mut self, ctx: &mut ExecCtx<'_>, from: &mut [Node]) -> &TagValue {
        // an element owed to a collection that fired earlier delivers;
        // a bottom collection stands in place of a ride
        let x = from[C::ITER_SOURCE].update(ctx);
        let bottom = bottom_of([x.tag()]);
        let delivered = ctx.event.variables.get(&self.var.id).map(|tv| tv.value_cloned());
        if delivered.is_some() {
            self.in_flight = false;
        }
        if let Some(v) = seam_tick(x).map(|tv| tv.value_cloned())
            && let Some(c) = C::cursor(v)
        {
            self.queue.push_back(c);
        }
        self.pump(ctx);
        match delivered {
            Some(v) => self.out.set(TagValue::fired(v)),
            None => self.out.ride_or(bottom),
        }
    }

    fn delete(&mut self, ctx: &mut ExecCtx<'_>) {
        self.var.release(ctx)
    }

    fn sleep(&mut self, ctx: &mut ExecCtx<'_>) {
        self.var.remint(ctx);
        self.queue.clear();
        self.in_flight = false;
        self.out.clear();
    }

    fn reborn(&mut self, _ctx: &mut ExecCtx<'_>) {
        self.queue.clear();
        self.in_flight = false;
        self.out.clear();
    }
}

/// What a builtin sent through its own reply variable and has not yet
/// received. A sleep takes it back, so a pause loses no delivery: the
/// reply id is reminted and the items are sent again from the wake.
#[derive(Debug)]
pub(crate) struct InFlight<T>(VecDeque<T>);

impl<T> Default for InFlight<T> {
    fn default() -> Self {
        Self(VecDeque::new())
    }
}

impl<T> InFlight<T> {
    pub(crate) fn send(&mut self, ctx: &mut ExecCtx<'_>, var: &RtVar, item: T, v: Value) {
        ctx.rt.set_var(var.id, v);
        self.0.push_back(item);
    }

    /// The delivery this cycle, if one arrived.
    pub(crate) fn receive(&mut self, ctx: &ExecCtx<'_>, var: &RtVar) -> Option<Value> {
        self.receive_item(ctx, var).map(|(_, v)| v)
    }

    /// The delivery and its tracked item this cycle, if one arrived.
    pub(crate) fn receive_item(
        &mut self,
        ctx: &ExecCtx<'_>,
        var: &RtVar,
    ) -> Option<(T, Value)> {
        let v = ctx.event.variables.get(&var.id).map(|tv| tv.value_cloned())?;
        let item = self.0.pop_front()?;
        Some((item, v))
    }

    pub(crate) fn is_empty(&self) -> bool {
        self.0.is_empty()
    }

    /// The items not yet received, oldest first, for a remint.
    pub(crate) fn take_back(&mut self) -> std::collections::vec_deque::Drain<'_, T> {
        self.0.drain(..)
    }
}

/// `iterq`: one element per `#clock` fire, the collections queued in the
/// order they fired.
#[derive(Debug)]
pub struct IterQ<C: Elements> {
    triggered: usize,
    queue: VecDeque<C::Cursor>,
    /// Elements a sleep took back, sent again before the cursors.
    returned: VecDeque<Value>,
    sent: InFlight<Value>,
    var: RtVar,
    out: Resident,
}

impl<C: Elements> IterQ<C> {
    fn new(var: RtVar) -> Self {
        Self {
            triggered: 0,
            queue: VecDeque::new(),
            returned: VecDeque::new(),
            sent: InFlight::default(),
            var,
            out: Resident::phantom(),
        }
    }
}

impl<C: Elements> BuiltIn for IterQ<C> {
    const NAME: &str = C::ITERQ;

    fn init<'a, 'b, 'c, 'd>(
        ctx: &'a mut CompileCtx,
        _typ: &'a FnType,
        _resolved: Option<&'d FnType>,
        _scope: &'b Scope,
        _from: &'c [Node],
        top_id: ExprId,
    ) -> Result<Box<dyn Apply>> {
        Ok(Box::new(Self::new(RtVar::new(ctx, top_id))))
    }

    fn image_decode(
        ctx: &mut ExecCtx<'_>,
        from: &[Node],
        buf: &mut &[u8],
    ) -> Result<Box<dyn Apply>, PackError> {
        if from.len() <= C::ITERQ_CLOCK.max(C::ITERQ_SOURCE) {
            return Err(PackError::InvalidFormat);
        }
        Ok(Box::new(Self::new(RtVar::image_decode(ctx, buf)?)))
    }
}

impl<C: Elements> Apply for IterQ<C> {
    /// The queue and the banked fires exist only once a cycle has run.
    fn image_encode(&self, buf: &mut ImageBuf) -> Result<(), PackError> {
        if self.triggered > 0
            || !self.queue.is_empty()
            || !self.returned.is_empty()
            || !self.sent.is_empty()
        {
            return Err(PackError::Application(image::NOT_QUIESCENT));
        }
        self.var.image_encode(buf)
    }

    fn update(&mut self, ctx: &mut ExecCtx<'_>, from: &mut [Node]) -> &TagValue {
        let fired = seam_tick(from[C::ITERQ_CLOCK].update(ctx)).is_some();
        let x = from[C::ITERQ_SOURCE].update(ctx);
        let x_tag = x.tag();
        if fired {
            self.triggered += 1;
        }
        if let Some(v) = seam_tick(x).map(|tv| tv.value_cloned())
            && let Some(c) = C::cursor(v)
        {
            self.queue.push_back(c);
        }
        let bottom = bottom_of([x_tag]);
        while self.triggered > 0
            && let Some(e) = self.returned.pop_front()
        {
            self.sent.send(ctx, &self.var, e.clone(), e);
            self.triggered -= 1;
        }
        while self.triggered > 0
            && let Some(c) = self.queue.front_mut()
        {
            if ctx.interrupted() {
                return self.out.ride();
            }
            match C::next(c) {
                Some(e) => {
                    self.sent.send(ctx, &self.var, e.clone(), e);
                    self.triggered -= 1;
                }
                None => {
                    self.queue.pop_front();
                }
            }
        }
        match self.sent.receive(ctx, &self.var) {
            Some(v) => self.out.set(TagValue::fired(v)),
            None => self.out.ride_or(bottom),
        }
    }

    fn delete(&mut self, ctx: &mut ExecCtx<'_>) {
        self.var.release(ctx)
    }

    fn sleep(&mut self, ctx: &mut ExecCtx<'_>) {
        self.var.remint(ctx);
        let back: SmallVec<[Value; 4]> = self.sent.take_back().collect();
        self.triggered += back.len();
        for e in back.into_iter().rev() {
            self.returned.push_front(e)
        }
        self.out.clear();
    }

    fn reborn(&mut self, _ctx: &mut ExecCtx<'_>) {
        self.queue.clear();
        self.returned.clear();
        self.triggered = 0;
        self.out.clear();
    }
}

/// An ordered fast builtin's node-walk guard, decided by its argument type.
#[derive(Debug, Default)]
pub struct OrderChecked<T, const START: usize, const END: usize> {
    inner: T,
    pub(crate) check: bool,
}

impl<T, const START: usize, const END: usize> OrderChecked<T, START, END> {
    fn with(inner: T, check: bool) -> Self {
        OrderChecked { inner, check }
    }
}

impl<T: ImageState, const START: usize, const END: usize> ImageState
    for OrderChecked<T, START, END>
{
    fn image_encode(&self, buf: &mut ImageBuf) -> Result<(), PackError> {
        self.check.encode(buf)?;
        self.inner.image_encode(buf)
    }

    fn image_decode(ctx: &mut ExecCtx<'_>, buf: &mut &[u8]) -> Result<Self, PackError> {
        let check = bool::decode(buf)?;
        Ok(Self::with(T::image_decode(ctx, buf)?, check))
    }
}

impl<T: EvalCached, const START: usize, const END: usize> EvalCached
    for OrderChecked<T, START, END>
{
    const NAME: &str = T::NAME;
    const EFFECT: Effect = T::EFFECT;
    const ORDER_ARG: Option<usize> = Some(START);
    const ORDERED: bool = T::ORDERED;
    const BUILT: Option<Built> = T::BUILT;
    const CAN_PARK: bool = T::CAN_PARK;

    fn init(
        ctx: &mut CompileCtx,
        typ: &FnType,
        resolved: Option<&FnType>,
        scope: &Scope,
        from: &[Node],
        top_id: ExprId,
    ) -> Self {
        Self::with(
            T::init(ctx, typ, resolved, scope, from, top_id),
            resolved.is_none_or(|t| t.args[START].typ.orders_refs(&ctx.env)),
        )
    }

    fn typecheck0(&mut self, ctx: &mut CompileCtx, from: &mut [Node]) -> Result<()> {
        self.inner.typecheck0(ctx, from)
    }

    fn typecheck1(
        &mut self,
        ctx: &mut CompileCtx,
        from: &mut [Node],
        resolved: &FnType,
    ) -> Result<()> {
        self.inner.typecheck1(ctx, from, resolved)?;
        self.check = resolved.args[START].typ.orders_refs(&ctx.env);
        Ok(())
    }

    fn eval(&mut self, ctx: &mut ExecCtx<'_>, from: &CachedVals) -> Option<Value> {
        if self.check
            && !coretraits::with_hooks(ctx, || {
                from.values()
                    .skip(START)
                    .take(END - START)
                    .all(|v| v.is_some_and(coretraits::ordered))
            })
        {
            return None;
        }
        self.inner.eval(ctx, from)
    }

    fn check(env: &Env, args: &[Type]) -> Result<()> {
        T::check(env, args)
    }
}

/// The elements of a core collection, borrowed from it in order: an
/// array's, a list's heads, a map's values. `None` where `v` is none of
/// the three, which is what a `CoreCollection` parameter never holds.
pub fn elements(v: &Value) -> Option<impl Iterator<Item = &Value>> {
    let (array, cells, map) = match v {
        Value::Map(m) => (None, None, Some(m)),
        v if list::is_list(v) => (None, Some(v), None),
        Value::Array(a) if rep::kind(v).is_none() => (Some(a), None, None),
        _ => return None,
    };
    let values = map.into_iter().flat_map(|m| m.into_iter().map(|(_, v)| v));
    Some(
        array
            .into_iter()
            .flat_map(|a| a.iter())
            .chain(cells.into_iter().flat_map(list::heads))
            .chain(values),
    )
}

/// A core collection's elements as an array: the array itself, a list's
/// or a map's copied once.
pub fn elements_array(v: &Value) -> Option<ValArray> {
    match v {
        Value::Array(a) if rep::kind(v).is_none() => Some(a.clone()),
        v => {
            let mut held: LPooled<Vec<Value>> = elements(v)?.cloned().collect();
            Some(ValArray::from_iter_exact(held.drain(..)))
        }
    }
}

/// Each value of `args`, a core collection among them standing for its
/// elements: what `@args: ['a, Array<'a>, List<'a>, Map<'k, 'a>]` holds.
pub fn spread(args: &[Value]) -> impl Iterator<Item = &Value> {
    args.iter().flat_map(|v| {
        let many = elements(v);
        let one = many.is_none().then_some(v);
        many.into_iter().flatten().chain(one)
    })
}

/// A value as `#numeric` compares it: a number, or a string writing an
/// integer or a decimal, exactly ([`Num`]); any other value cast to
/// f64 where it casts, and in `Value`'s order where it does not.
enum NumKey {
    Num(Num),
    Other(Value),
}

impl NumKey {
    fn of(v: &Value) -> Self {
        match v {
            v if let Some(n) = Num::of(v) => Self::Num(n),
            Value::String(s) if let Some(n) = Num::parse(s.trim()) => Self::Num(n),
            v => match v.clone().cast(Typ::F64) {
                Some(Value::F64(f)) => Self::Num(Num::Float(f)),
                _ => Self::Other(v.clone()),
            },
        }
    }

    fn cmp(&self, other: &Self) -> Ordering {
        // a number orders against any other value as an f64 does
        let number = Value::F64(0.);
        match (self, other) {
            (Self::Num(a), Self::Num(b)) => a.cmp(b),
            (Self::Num(_), Self::Other(b)) => number.cmp(b),
            (Self::Other(a), Self::Num(_)) => a.cmp(&number),
            (Self::Other(a), Self::Other(b)) => a.cmp(b),
        }
    }
}

/// The sort every collection's `sort` and `sort_by` run: `items` in the
/// order of their keys, equal keys in the order they came. `dir` is the
/// `Direction` tag (`Ascending`/`Descending`, anything else is no
/// value), `numeric` compares keys as numbers ([`NumKey`]).
pub fn sort_by_key<T: Clone + 'static>(
    dir: &Value,
    numeric: bool,
    items: impl Iterator<Item = T>,
    key: impl Fn(&T) -> &Value,
) -> Option<LPooled<Vec<T>>> {
    let Some((dir, [])) = rep::variant(dir) else { return None };
    let descending = match dir.as_str() {
        "Ascending" => false,
        "Descending" => true,
        _ => return None,
    };
    let mut buf: LPooled<Vec<T>> = items.collect();
    // an Ord that is no total order (a user impl) may panic the sort,
    // which leaves every element in the buffer: its order is wrong, and
    // the runtime goes on
    let _ = std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| {
        if numeric {
            // each element keyed once, beside it
            let mut keyed: LPooled<Vec<(NumKey, T)>> =
                buf.iter().map(|t| (NumKey::of(key(t)), t.clone())).collect();
            if descending {
                keyed.sort_by(|a, b| b.0.cmp(&a.0))
            } else {
                keyed.sort_by(|a, b| a.0.cmp(&b.0))
            }
            buf.clear();
            buf.extend(keyed.drain(..).map(|(_, t)| t));
        } else if descending {
            buf.sort_by(|a, b| key(b).cmp(key(a)))
        } else {
            buf.sort_by(|a, b| key(a).cmp(key(b)))
        }
    }));
    Some(buf)
}
