use crate::{data_target, format::constructor, read_back, write_marked_data};
use anyhow::Result;
use arcstr::{ArcStr, literal};
use bytes::{Buf, BufMut};
use compact_str::format_compact;
use futures::{
    channel::oneshot,
    future::{self, FutureExt, Shared},
};
use graphix_compiler::{
    Apply, BindId, BuiltIn, CompileCtx, ExecCtx, FastFn, Node, Scope, Tag, TagValue,
    TagView, TypedFastFn, WriteTarget,
    arg::Built,
    effects::Effect,
    env::Env,
    errf,
    expr::ExprId,
    image::{self, ImageBuf},
    node::coretraits,
    typ::{FnType, Type},
};
use netidx::{publisher::Typ, subscriber::Value};
use netidx_core::pack::{Pack, PackError, encode_varint};
use netidx_value::FromValue;
use poolshark::local::LPooled;
use smallvec::SmallVec;
use std::{any::Any, collections::VecDeque, fmt::Debug};

/// The production of a raw builtin whose consumed values are `tags`
/// (a trigger's fire is not a value), when any of them is bottom: a
/// bottom (a fresh one if any bottom fired), which the builtin returns
/// where it would ride. Pair with [`Resident`] so the first ride after a
/// returned bottom carries [`Tag::MOVED`].
pub fn bottom_of(tags: impl IntoIterator<Item = Tag>) -> Option<&'static TagValue> {
    let mut any = false;
    let mut trig = false;
    let mut moved = false;
    for t in tags {
        if t.is_bottom() {
            any = true;
            trig |= t.triggers();
            moved |= t.moved();
        }
    }
    any.then(|| TagValue::bottom_null_as(trig, moved))
}

/// The resident output of a raw builtin whose consumed inputs can go
/// bottom: returning a bottom remembers that the resident was eclipsed,
/// and the first ride after the inputs recover tags the re-surfacing
/// resident [`Tag::MOVED`] so consumers recompute from it without firing.
#[derive(Debug)]
pub struct Resident {
    out: TagValue,
    eclipsed: bool,
}

impl Resident {
    pub fn phantom() -> Self {
        Self { out: TagValue::phantom(), eclipsed: false }
    }

    pub fn set(&mut self, tv: TagValue) -> &TagValue {
        self.eclipsed = false;
        self.out.set(tv)
    }

    pub fn set_bottom(&mut self, trig: bool) -> &TagValue {
        self.eclipsed = false;
        self.out.set_bottom(trig)
    }

    pub fn set_bottom_as(&mut self, tag: Tag) -> &TagValue {
        self.eclipsed = false;
        self.out.set_bottom_as(tag)
    }

    pub fn eclipse(
        &mut self,
        tags: impl IntoIterator<Item = Tag>,
    ) -> Option<&'static TagValue> {
        let bottom = bottom_of(tags)?;
        self.eclipsed = !self.out.tag().is_bottom();
        Some(bottom)
    }

    pub fn ride(&mut self) -> &TagValue {
        if std::mem::take(&mut self.eclipsed) && !self.out.tag().is_bottom() {
            self.out.retag(Tag::MOVED)
        } else {
            self.out.ride()
        }
    }

    pub fn ride_or(&mut self, bottom: Option<&'static TagValue>) -> &TagValue {
        match bottom {
            Some(b) => {
                self.eclipsed = !self.out.tag().is_bottom();
                b
            }
            None => self.ride(),
        }
    }

    pub fn is_bottom(&self) -> bool {
        self.out.tag().is_bottom()
    }

    pub fn clear(&mut self) {
        self.out = TagValue::phantom();
        self.eclipsed = false;
    }
}

/// The TICK view of a production at a builtin's arg seam — `Some` iff
/// this delivery is an event that advances the builtin's state. Only
/// `Fired` ticks; stale deliveries and bottoms do not.
pub fn seam_tick<'a>(tv: &'a TagValue) -> Option<&'a TagValue> {
    match tv.view() {
        TagView::Fired(tv) => Some(tv),
        TagView::Stale(_) | TagView::FreshBottom | TagView::StaleBottom => None,
    }
}

/// The VALUE view of a production at a builtin's arg seam — `Some` for
/// any value-bearing delivery (fired or stale), `None` for bottoms.
/// For config/label args whose consumption is not event counting.
pub fn seam_value<'a>(tv: &'a TagValue) -> Option<&'a TagValue> {
    match tv.view() {
        TagView::Fired(tv) | TagView::Stale(tv) => Some(tv),
        TagView::FreshBottom | TagView::StaleBottom => None,
    }
}

/// The per-arg read for raw-Apply builtins: update the arg node and
/// return its value, `None` for a bottom, and how it fired, for a bottom
/// the tag that changes no join: the join of several arguments' tags fired
/// iff one of them did, and is no output's tag where none did.
/// Every arg must be read every cycle, so call this for each of `from`
/// unconditionally before any early return.
pub fn seam_arg(ctx: &mut ExecCtx<'_>, node: &mut Node) -> (Option<Value>, Tag) {
    match seam_value(node.update(ctx)) {
        Some(tv) => (Some(tv.value_cloned()), tv.tag()),
        None => (None, Tag::IDENTITY),
    }
}

/// What a builtin's argument update means for its invocation.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Invocation {
    /// nothing fired
    Quiet,
    /// an argument fired and every argument holds a value: the join of
    /// their tags, which an answer given in this cycle carries
    Fired(Tag),
    /// an argument is bottom, so the invocation is, carrying the joined
    /// production tag (triggers and `Tag::MOVED` preserved)
    Bottom(Tag),
}

/// A runtime variable a builtin answers through, and the expression that
/// refers to it: recorded at the build, recorded again at an image's
/// decode, re-minted where an answer under the old id must land nowhere,
/// released at delete.
#[derive(Debug)]
pub struct RtVar {
    pub id: BindId,
    top_id: ExprId,
}

impl RtVar {
    pub fn new(ctx: &mut CompileCtx, top_id: ExprId) -> Self {
        Self::recorded(ctx, BindId::new(), top_id)
    }

    fn recorded(ctx: &mut CompileCtx, id: BindId, top_id: ExprId) -> Self {
        ctx.record_ref(id, top_id);
        Self { id, top_id }
    }

    pub fn top_id(&self) -> ExprId {
        self.top_id
    }

    pub fn image_encode(&self, buf: &mut ImageBuf) -> Result<(), PackError> {
        self.id.encode(buf)?;
        self.top_id.encode(buf)
    }

    pub fn image_decode(
        ctx: &mut ExecCtx<'_>,
        buf: &mut &[u8],
    ) -> Result<Self, PackError> {
        let id = BindId::decode(buf)?;
        let top_id = ExprId::decode(buf)?;
        Ok(Self::recorded(ctx, id, top_id))
    }

    /// Answer under a fresh id: what was sent under the old one lands
    /// nowhere.
    pub fn remint(&mut self, ctx: &mut ExecCtx<'_>) {
        self.release(ctx);
        self.fresh(ctx);
    }

    /// Answer under a fresh id and return the old one, still referenced:
    /// the caller releases it once what is owed under it has come.
    pub fn fresh(&mut self, ctx: &mut ExecCtx<'_>) -> BindId {
        let old = std::mem::replace(&mut self.id, BindId::new());
        ctx.ref_var(self.id, self.top_id);
        old
    }

    pub fn release(&self, ctx: &mut ExecCtx<'_>) {
        ctx.release_var(self.id, self.top_id)
    }
}

#[derive(Debug)]
pub struct CachedVals {
    /// Each argument's last value (`Value::Null` when not yet delivered; see `tags`).
    values: Box<[Value]>,
    /// Each argument's arrival tag and whether a value has ever been delivered.
    tags: Box<[(Tag, bool)]>,
    evaluated: Evaluated,
}

impl CachedVals {
    fn with(values: Box<[Value]>, tags: Box<[(Tag, bool)]>) -> Self {
        CachedVals { values, tags, evaluated: Evaluated(false) }
    }

    /// The slots with those at `idx` as data leaving the program, their
    /// forms kept ([`write_marked_data`]).
    fn as_data(&self, ctx: &mut ExecCtx<'_>, idx: &[usize]) -> Result<CachedVals> {
        let mut values = self.values.clone();
        for i in idx {
            if self.tags.get(*i).is_some_and(|(_, p)| *p) {
                values[*i] = write_marked_data(ctx, &values[*i])?;
            }
        }
        let mut out = Self::with(values, self.tags.clone());
        out.evaluated = self.evaluated;
        Ok(out)
    }

    pub fn image_encode(&self, buf: &mut ImageBuf) -> Result<(), PackError> {
        encode_varint(self.values.len() as u64, buf);
        for (v, (_, present)) in self.values.iter().zip(self.tags.iter()) {
            present.then(|| v.clone()).encode(buf)?;
        }
        for (t, _) in self.tags.iter() {
            t.bits().encode(buf)?;
        }
        Ok(())
    }

    pub fn image_decode(from: &[Node], buf: &mut &[u8]) -> Result<Self, PackError> {
        let n = image::decode_count(buf, 2)?;
        if n != from.len() {
            return Err(PackError::InvalidFormat);
        }
        let mut values = Vec::with_capacity(n.min(image::PREALLOC_CAP));
        let mut present: LPooled<Vec<bool>> = LPooled::take();
        for _ in 0..n {
            match <Option<Value> as Pack>::decode(buf)? {
                Some(v) => {
                    values.push(v);
                    present.push(true);
                }
                None => {
                    values.push(Value::Null);
                    present.push(false);
                }
            }
        }
        let mut tags = Vec::with_capacity(values.len());
        for p in present.drain(..) {
            let tag = Tag::from_bits(u8::decode(buf)?).ok_or(PackError::InvalidFormat)?;
            tags.push((tag, p));
        }
        Ok(CachedVals::with(values.into(), tags.into()))
    }

    pub fn new(from: &[Node]) -> CachedVals {
        Self::from_values(from.iter().map(|_| None))
    }

    /// Slots holding `values`, each as if it just fired.
    pub fn from_values(values: impl IntoIterator<Item = Option<Value>>) -> CachedVals {
        let iter = values.into_iter();
        let (lo, _) = iter.size_hint();
        let mut vals = Vec::with_capacity(lo);
        let mut tags = Vec::with_capacity(lo);
        for v in iter {
            match v {
                Some(v) => {
                    vals.push(v);
                    tags.push((Tag::FIRED, true));
                }
                None => {
                    vals.push(Value::Null);
                    tags.push((Tag::FIRED, false));
                }
            }
        }
        CachedVals::with(vals.into(), tags.into())
    }

    pub fn len(&self) -> usize {
        self.values.len()
    }

    pub fn is_empty(&self) -> bool {
        self.values.is_empty()
    }

    /// Argument `i`'s value, when it has one.
    pub fn value(&self, i: usize) -> Option<&Value> {
        self.tags.get(i).and_then(|(_, p)| p.then(|| &self.values[i]))
    }

    /// Each argument's value, `None` where it has none.
    pub fn values(&self) -> impl Iterator<Item = Option<&Value>> {
        self.values.iter().zip(self.tags.iter()).map(|(v, (_, p))| p.then_some(v))
    }

    /// The contiguous argument slice when every slot has been delivered.
    pub fn as_slice(&self) -> Option<&[Value]> {
        self.tags.iter().all(|(_, p)| *p).then_some(&*self.values)
    }

    /// The tag argument `i` last arrived with.
    pub fn tag(&self, i: usize) -> Option<Tag> {
        Some(self.tags.get(i)?.0)
    }

    pub fn clear(&mut self) {
        self.values.fill(Value::Null);
        self.tags.fill((Tag::FIRED, false));
        self.evaluated = Evaluated(false);
    }

    pub fn reset(&mut self) {
        self.values.fill(Value::Null);
        self.tags.fill((Tag::STALE_BOTTOM, false));
        self.evaluated = Evaluated(false);
    }

    /// True if any arg slot is bottom — tainted or never delivered. The
    /// wrapper bottoms the invocation on this instead of calling `eval`,
    /// so builtin authors never see a bottomed or missing arg.
    pub fn any_bottom(&self) -> bool {
        self.tags.iter().any(|(t, p)| !*p || t.is_bottom())
    }

    /// Update the slots from the arg nodes (a stale production refreshes
    /// its slot silently; a tainted one marks the slot's tag but keeps the
    /// value) and say what that means for the invocation.
    pub fn update(&mut self, ctx: &mut ExecCtx<'_>, from: &mut [Node]) -> Invocation {
        match self.update_full(ctx, from) {
            tag if self.any_bottom() => {
                Invocation::Bottom(tag.unwrap_or(Tag::STALE_BOTTOM))
            }
            Some(tag) if tag.triggers() => Invocation::Fired(tag),
            Some(_) | None => Invocation::Quiet,
        }
    }

    /// [`Self::update`] with the full production summary: `None` = no
    /// production; `Some(tag)` = TAINT if any tainted, else FIRED if any
    /// fired, else STALE.
    pub fn update_full(
        &mut self,
        ctx: &mut ExecCtx<'_>,
        from: &mut [Node],
    ) -> Option<Tag> {
        let mut prod: Option<Tag> = None;
        for (src, (slot, (slot_tag, present))) in
            from.iter_mut().zip(self.values.iter_mut().zip(self.tags.iter_mut()))
        {
            let tv = src.update(ctx);
            let tag = tv.tag();
            if tag.is_bottom() {
                if !slot_tag.is_bottom() {
                    self.evaluated = Evaluated(false);
                }
                *slot_tag = Tag::STALE_BOTTOM;
            } else {
                let evaluated = &mut self.evaluated;
                tv.with_value(|v| {
                    let same = *present
                        && graphix_compiler::tval::value_words(slot)
                            == graphix_compiler::tval::value_words(v);
                    if !same {
                        *slot = v.clone();
                        *present = true;
                        *evaluated = Evaluated(false);
                    }
                });
                *slot_tag = tag;
            }
            prod = Some(match prod {
                None => tag,
                Some(p) => p.join(tag),
            });
        }
        prod
    }

    /// Argument `i` as the abstract type `T` it holds.
    pub fn abstract_arg<T: Any + Send + Sync>(&self, i: usize) -> Option<&T> {
        match self.value(i)? {
            Value::Abstract(a) => a.downcast_ref::<T>(),
            _ => None,
        }
    }

    pub fn get<T: FromValue>(&self, i: usize) -> Option<T> {
        self.value(i).and_then(|v| v.clone().cast_to::<T>().ok())
    }
}

/// Whether `eval` (or `quiet`) has run over the slots as they stand.
#[derive(Debug, Default, Clone, Copy)]
struct Evaluated(bool);

/// A builtin payload's image: its state after `init` and the typecheck
/// passes, restored in the context it was built in. `unit_image_state!`
/// implements it for a payload with no state, `pack_image_state!` for
/// one whose state is its `Pack` encoding.
pub trait ImageState: Sized {
    fn image_encode(&self, buf: &mut ImageBuf) -> Result<(), PackError>;
    fn image_decode(ctx: &mut ExecCtx<'_>, buf: &mut &[u8]) -> Result<Self, PackError>;
}

/// Write `v` through the reference `r`: a place reference (`&s.f`,
/// `&a[i]`) patches its root at its path, any other writes the binding
/// its reference chain names.
pub(crate) fn write_through(ctx: &mut ExecCtx<'_>, r: BindId, v: Value) {
    match ctx.write_target(r) {
        Some(WriteTarget::Place(root, path)) => ctx.rt.patch_var(root, path, v, None),
        Some(WriteTarget::Bind(target)) => ctx.rt.set_var(target, v),
        None => (),
    }
}

/// A once-per-instance latch: `take` is true the first time it is called
/// after construction or `reset`.
#[derive(Debug, Default, Clone, Copy)]
pub struct FireOnce(bool);

impl Pack for FireOnce {
    fn encoded_len(&self) -> usize {
        1
    }

    fn encode(&self, buf: &mut impl BufMut) -> Result<(), PackError> {
        self.0.encode(buf)
    }

    fn decode(buf: &mut impl Buf) -> Result<Self, PackError> {
        Ok(Self(bool::decode(buf)?))
    }
}

impl FireOnce {
    pub fn take(&mut self) -> bool {
        !std::mem::replace(&mut self.0, true)
    }

    pub fn reset(&mut self) {
        self.0 = false
    }
}

/// Typed argument read for a fast fn (clone + cast).
pub fn fast_get<T: FromValue>(args: &[Value], i: usize) -> Option<T> {
    args.get(i).and_then(|v| v.clone().cast_to::<T>().ok())
}

/// Run a builtin's fast fn over the cached argument slots —
/// the node-walk half of a fastcall builtin, so `eval` and the JIT share
/// one implementation.
pub fn fast_eval(ctx: &mut ExecCtx<'_>, f: FastFn, from: &CachedVals) -> Option<Value> {
    let args = from.as_slice()?;
    coretraits::with_hooks(ctx, || f(args))
}

/// [`fast_eval`] for a `FastCall::Typed` fn: `typ` is the call site's
/// resolved function type (from `typecheck1`).
pub fn fast_eval_typed(
    ctx: &mut ExecCtx<'_>,
    f: TypedFastFn,
    typ: &FnType,
    from: &CachedVals,
) -> Option<Value> {
    let args = from.as_slice()?;
    coretraits::with_display_hooks(ctx, |env| f(env, typ, args))
}

/// A builtin over cached arguments. `eval` runs unarmed: a fast fn is
/// armed by [`fast_eval`] (it sees only its arguments), and an `eval`
/// that compares or prints values itself takes the loan
/// (`coretraits::with_hooks`, `with_display_hooks`) around
/// that operation, with nothing of the context inside, so a core-trait
/// implementation on an abstract value applies.
pub trait EvalCached: Debug + Default + Send + Sync + ImageState + 'static {
    const NAME: &str;
    /// The builtin's classification — see `graphix_compiler::Effect`.
    const EFFECT: Effect;
    /// See `graphix_compiler::BuiltIn::ORDERED`.
    const ORDERED: bool = false;
    const ORDER_ARG: Option<usize> = None;
    const EQ_ARG: Option<usize> = None;
    /// See `graphix_compiler::BuiltIn::BUILT`.
    const BUILT: Option<Built> = None;
    /// See `graphix_compiler::Apply::can_park`.
    const CAN_PARK: bool = false;

    fn init(
        _ctx: &mut CompileCtx,
        _typ: &FnType,
        _resolved: Option<&FnType>,
        _scope: &Scope,
        _from: &[Node],
        _top_id: ExprId,
    ) -> Self {
        Self::default()
    }

    fn eval(&mut self, ctx: &mut ExecCtx<'_>, from: &CachedVals) -> Option<Value>;

    /// See `graphix_compiler::BuiltIn::check`.
    fn check(_env: &Env, _args: &[Type]) -> Result<()> {
        Ok(())
    }

    /// The call's value over arguments that did not fire, without the
    /// effect an `Effect::Io` builtin's `eval` performs.
    fn quiet(&mut self, ctx: &mut ExecCtx<'_>, from: &CachedVals) -> Option<Value> {
        self.eval(ctx, from)
    }

    fn typecheck0(&mut self, _ctx: &mut CompileCtx, _from: &mut [Node]) -> Result<()> {
        Ok(())
    }

    fn typecheck1(
        &mut self,
        _ctx: &mut CompileCtx,
        _from: &mut [Node],
        _resolved: &FnType,
    ) -> Result<()> {
        Ok(())
    }
}

#[derive(Debug)]
pub struct CachedArgs<T> {
    /// Set by `sleep()`, taken by the next update.
    woke_pending: bool,
    cached: CachedVals,
    /// The last value `eval` produced; a stale arg refresh re-surfaces
    /// it retagged STALE instead of re-running `eval`.
    last_result: TagValue,
    t: T,
}

impl<T> CachedArgs<T> {
    fn with(woke_pending: bool, cached: CachedVals, t: T) -> Self {
        CachedArgs { woke_pending, cached, last_result: TagValue::phantom(), t }
    }

    fn update_inner<'a>(
        ev: &mut T,
        cached: &mut CachedVals,
        last_result: &'a mut TagValue,
        woke: bool,
        ctx: &mut ExecCtx<'_>,
        from: &mut [Node],
    ) -> &'a TagValue
    where
        T: EvalCached,
    {
        // whether the arguments alone decide the value
        let of_args = matches!(T::EFFECT, Effect::Stateless(_) | Effect::Io(_));
        // with no argument that value is a constant: it fires where it is
        // born and stands after, as a literal does
        if from.is_empty() && of_args {
            if cached.evaluated.0 {
                return last_result.ride();
            }
            cached.evaluated = Evaluated(true);
            let tag = ctx.event.constant_tag();
            return match ev.eval(ctx, cached) {
                Some(v) => last_result.set(TagValue::tagged(v, tag)),
                None => last_result.ride(),
            };
        }
        let prod = cached.update_full(ctx, from);
        match prod {
            None => last_result.ride(),
            // a bottom arg bottoms the invocation without calling eval
            Some(t) if cached.any_bottom() => last_result.set_bottom_as(t),
            Some(t) if t.is_fired() => {
                cached.evaluated = Evaluated(true);
                match ev.eval(ctx, cached) {
                    Some(v) => last_result.set(TagValue::tagged(v, t)),
                    // no value this cycle, as a kernel's fast call reads it
                    None => last_result.set_bottom_as(t),
                }
            }
            Some(t) if !last_result.tag().is_bottom() => {
                // Args may have drifted while asleep, or moved. A value
                // the arguments alone decide is recomputed from the
                // present slots, and moved when one did; a stateful one
                // must not be (its last result is its state), and an
                // event it did not take did not move it.
                if of_args && (woke || t.moved()) {
                    cached.evaluated = Evaluated(true);
                    match ev.quiet(ctx, cached) {
                        Some(v) => last_result.set(TagValue::tagged(v, t)),
                        None => last_result.set_bottom_as(t),
                    }
                } else {
                    last_result.retag(Tag::STALE)
                }
            }
            // a bottom eval already gave over these slots stands
            Some(_) if cached.evaluated.0 => last_result.ride(),
            Some(t) => {
                // Nothing to re-surface yet: compute the value once to
                // establish the value channel, quiet.
                cached.evaluated = Evaluated(true);
                let t = if of_args { t } else { Tag::STALE };
                match ev.quiet(ctx, cached) {
                    Some(v) => last_result.set(TagValue::tagged(v, t)),
                    None => last_result.ride(),
                }
            }
        }
    }
}

impl<T: EvalCached> BuiltIn for CachedArgs<T> {
    const EFFECT: Effect = T::EFFECT;
    const NAME: &str = T::NAME;
    const ORDERED: bool = T::ORDERED;
    const ORDER_ARG: Option<usize> = T::ORDER_ARG;
    const EQ_ARG: Option<usize> = T::EQ_ARG;
    const BUILT: Option<Built> = T::BUILT;

    fn init<'a, 'b, 'c, 'd>(
        ctx: &'a mut CompileCtx,
        typ: &'a FnType,
        resolved: Option<&'d FnType>,
        scope: &'b Scope,
        from: &'c [Node],
        top_id: ExprId,
    ) -> Result<Box<dyn Apply>> {
        let t = CachedArgs::<T>::with(
            false,
            CachedVals::new(from),
            T::init(ctx, typ, resolved, scope, from, top_id),
        );
        Ok(Box::new(t))
    }

    fn image_decode(
        ctx: &mut ExecCtx<'_>,
        from: &[Node],
        buf: &mut &[u8],
    ) -> Result<Box<dyn Apply>, PackError> {
        if let Some(built) = T::BUILT
            && (from.len() < built.params.len()
                || (from.len() > built.params.len() && built.vargs.is_none()))
        {
            return Err(PackError::InvalidFormat);
        }
        let woke_pending = bool::decode(buf)?;
        let cached = CachedVals::image_decode(from, buf)?;
        let t = T::image_decode(ctx, buf)?;
        Ok(Box::new(Self::with(woke_pending, cached, t)))
    }

    fn check(env: &Env, args: &[Type]) -> Result<()> {
        T::check(env, args)
    }
}

impl<T: EvalCached> Apply for CachedArgs<T> {
    fn image_encode(&self, buf: &mut ImageBuf) -> Result<(), PackError> {
        self.woke_pending.encode(buf)?;
        self.cached.image_encode(buf)?;
        self.t.image_encode(buf)
    }

    fn update(&mut self, ctx: &mut ExecCtx<'_>, from: &mut [Node]) -> &TagValue {
        let woke = std::mem::take(&mut self.woke_pending);
        let (ev, cached, last_result) =
            (&mut self.t, &mut self.cached, &mut self.last_result);
        Self::update_inner(ev, cached, last_result, woke, ctx, from)
    }

    fn typecheck0(&mut self, ctx: &mut CompileCtx, from: &mut [Node]) -> Result<()> {
        self.t.typecheck0(ctx, from)
    }

    fn typecheck1(
        &mut self,
        ctx: &mut CompileCtx,
        from: &mut [Node],
        resolved: &FnType,
    ) -> Result<()> {
        self.t.typecheck1(ctx, from, resolved)
    }

    fn sleep(&mut self, _ctx: &mut ExecCtx<'_>) {
        self.woke_pending = true;
        self.cached.evaluated = Evaluated(false);
    }

    fn reborn(&mut self, _ctx: &mut ExecCtx<'_>) {
        self.woke_pending = false;
        self.cached.reset();
        self.last_result = TagValue::phantom();
    }

    fn can_park(&self) -> bool {
        T::CAN_PARK
    }
}

pub trait EvalCachedAsync: Debug + Default + Send + Sync + ImageState + 'static {
    const NAME: &str;

    /// See `graphix_compiler::BuiltIn::BUILT`.
    const BUILT: Option<Built> = None;
    /// See `graphix_compiler::Apply::can_park`.
    const CAN_PARK: bool = false;

    const CALLS: Calls = Calls::Fifo;

    /// Whether an `eval` may be dropped before it completes. One that may
    /// not (a write cut off mid-way, a read that accumulates, a handshake,
    /// work on a blocking thread, a spawned child) is let finish when its
    /// site sleeps. Either way nothing answers after a sleep: a reply to a
    /// call made before it is dropped, or handed to [`Self::reclaim`]'s
    /// closure. Never `false` under [`Calls::Latest`], which aborts.
    const CANCEL_SAFE: bool = true;

    /// What settles the reply of a call `args` made, for an eval not
    /// cancel-safe: called once, with the reply when its site slept before
    /// answering it (a stream read returns its bytes to the stream), or
    /// with `None` when the site answers it. `None` here: nothing to settle.
    fn reclaim(_args: &Self::Args) -> Option<Reclaim> {
        None
    }

    /// The arguments that leave as data (a store's keys and values):
    /// each abstract value in them is written as its `Cast`
    /// implementation says before `prepare_args`, their tuples, structs,
    /// variants and lists kept as values ([`write_marked_data`]), so keys
    /// differ and order as the program's values do; what the builtin
    /// stores as data it strips (`rep::strip`).
    const DATA_ARGS: &[usize] = &[];

    /// Whether the answer is data read back as the call's resolved success
    /// type: cast to it, which reads an abstract type through its `Cast`
    /// implementation.
    const DATA_RESULT: bool = false;

    type Args: Debug + Any + Send + Sync;

    fn init(
        _ctx: &mut CompileCtx,
        _typ: &FnType,
        _resolved: Option<&FnType>,
        _scope: &Scope,
        _from: &[Node],
        _top_id: ExprId,
    ) -> Self {
        Self::default()
    }

    /// Take runtime state `init` could not reach (it compiles, the
    /// runtime is not there); runs at each update, before `prepare_args`.
    fn attach(&mut self, _ctx: &mut ExecCtx<'_>) {}

    /// map the final value with access to self and ctx
    fn map_value(&mut self, _ctx: &mut ExecCtx<'_>, v: Value) -> Option<Value> {
        Some(v)
    }

    fn typecheck0(&mut self, _ctx: &mut CompileCtx, _from: &mut [Node]) -> Result<()> {
        Ok(())
    }

    fn typecheck1(
        &mut self,
        _ctx: &mut CompileCtx,
        _from: &mut [Node],
        _resolved: &FnType,
    ) -> Result<()> {
        Ok(())
    }

    fn prepare_args(&mut self, cached: &CachedVals) -> Option<Self::Args>;
    fn eval(args: Self::Args) -> impl Future<Output = Value> + Send;
}

/// How an async call site runs its invocations.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Calls {
    /// One at a time, in order.
    Fifo,
    /// A new invocation aborts the calls in flight and drops those
    /// queued, so the call answers only its latest arguments; a call that
    /// completed before the abort reached it still answers. Only for an
    /// `eval` that loses nothing when dropped before it completes.
    Latest,
    /// Each at once; the replies come in the order the calls complete.
    Concurrent,
}

/// Settles a reply: takes it back when it will not be answered
/// ([`EvalCachedAsync::reclaim`]).
pub type Reclaim = Box<dyn FnOnce(Option<Value>) + Send>;

/// The replies of a site whose evals finish across a sleep, oldest first,
/// and the sleeps it has had: a reply to a call made before the latest
/// sleep is reclaimed, never answered.
struct KeptReplies {
    sleeps: u64,
    replies: VecDeque<(Value, Option<Reclaim>)>,
    /// calls made before the latest sleep still running: a `Fifo` site's
    /// next call waits for them
    running: usize,
    /// the reply id the site answers under now, which the last of those
    /// calls to finish wakes
    id: BindId,
}

impl KeptReplies {
    fn new(id: BindId) -> Self {
        Self { sleeps: 0, replies: VecDeque::new(), running: 0, id }
    }

    /// Take back every reply waiting, for a sleep, of the `inflight`
    /// calls not answered yet: those not among them still run.
    fn reclaim_all(&mut self, inflight: usize) {
        self.sleeps += 1;
        self.running += inflight.saturating_sub(self.replies.len());
        for (v, reclaim) in self.replies.drain(..) {
            if let Some(reclaim) = reclaim {
                reclaim(Some(v))
            }
        }
    }
}

impl std::fmt::Debug for KeptReplies {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("KeptReplies").field("replies", &self.replies.len()).finish()
    }
}

type Kept = triomphe::Arc<parking_lot::Mutex<KeptReplies>>;

/// The abort for every call a site has in flight: dropping it resolves
/// each call's receiver.
#[derive(Debug)]
struct Abort {
    _tx: oneshot::Sender<()>,
    rx: Shared<oneshot::Receiver<()>>,
}

impl Abort {
    fn new() -> Self {
        let (tx, rx) = oneshot::channel();
        Self { _tx: tx, rx: rx.shared() }
    }
}

#[derive(Debug)]
pub struct CachedArgsAsync<T: EvalCachedAsync> {
    cached: CachedVals,
    var: RtVar,
    queued: VecDeque<T::Args>,
    /// calls spawned under `id` and not answered yet
    inflight: usize,
    /// the reply ids of calls a later one replaced, held until each
    /// answers: one that completed before it was replaced still answers
    replaced: SmallVec<[BindId; 1]>,
    abort: Option<Abort>,
    /// the replies of an eval not [`EvalCachedAsync::CANCEL_SAFE`], oldest
    /// first: they wait here, and the reply variable only wakes the site,
    /// so a sleep can take back those it will not answer
    kept: Option<Kept>,
    /// the error tag a panicking eval answers under, from the call's
    /// declared return type; none when it declares no such error
    panic_tag: Option<ArcStr>,
    /// the type a `DATA_RESULT` answer is read back as, where it holds an
    /// abstract type
    data_result: Option<Type>,
    out: TagValue,
    t: T,
}

fn data_result<T: EvalCachedAsync>(env: &Env, resolved: Option<&FnType>) -> Option<Type> {
    T::DATA_RESULT.then(|| data_target(env, resolved)).flatten()
}

/// The tag a caught panic answers under: the first variant with one
/// string payload in an error `t` declares.
fn panic_tag(env: &Env, t: &Type) -> Option<ArcStr> {
    fn error_tag(env: &Env, t: &Type) -> Option<ArcStr> {
        match &constructor(env, t)? {
            Type::Set(ts) => ts.iter().find_map(|t| error_tag(env, t)),
            Type::Variant(tag, ps, _) => match &ps[..] {
                [Type::Primitive(p)] if p.exactly_one() == Some(Typ::String) => {
                    Some(tag.clone())
                }
                _ => None,
            },
            _ => None,
        }
    }
    match &constructor(env, t)? {
        Type::Set(ts) => ts.iter().find_map(|t| panic_tag(env, t)),
        Type::Error(e) => error_tag(env, e),
        _ => None,
    }
}

/// The reply of an eval that panicked where the call declares no error
/// to answer with: the call answers nothing.
static PANICKED: std::sync::LazyLock<Value> =
    std::sync::LazyLock::new(|| errf!(literal!("Panicked"), "an async builtin panicked"));

/// The reply of an eval aborted before it completed: it answers nothing.
static ABORTED: std::sync::LazyLock<Value> = std::sync::LazyLock::new(|| {
    errf!(literal!("Aborted"), "an async builtin was aborted")
});

impl<T: EvalCachedAsync> CachedArgsAsync<T> {
    fn with(
        cached: CachedVals,
        var: RtVar,
        panic_tag: Option<ArcStr>,
        data_result: Option<Type>,
        t: T,
    ) -> Self {
        let kept = (!T::CANCEL_SAFE).then(|| {
            triomphe::Arc::new(parking_lot::Mutex::new(KeptReplies::new(var.id)))
        });
        Self {
            cached,
            var,
            queued: VecDeque::new(),
            inflight: 0,
            replaced: SmallVec::new(),
            abort: None,
            kept,
            panic_tag,
            data_result,
            out: TagValue::phantom(),
            t,
        }
    }

    /// Data that does not cross, answered as the call's declared error.
    fn not_data(&self, why: &impl std::fmt::Display) -> Value {
        match &self.panic_tag {
            Some(tag) => errf!(tag.clone(), "{why}"),
            None => errf!(literal!("InvalidCast"), "{why}"),
        }
    }

    /// Abort the calls in flight, drop those queued and release the reply
    /// ids, which are this call's alone, as is what was stored for them.
    fn release(&mut self, ctx: &mut ExecCtx<'_>) {
        self.drop_calls(ctx);
        self.var.release(ctx);
    }

    /// `release`, then answer under a fresh reply id.
    fn renew(&mut self, ctx: &mut ExecCtx<'_>) {
        self.drop_calls(ctx);
        self.var.remint(ctx);
    }

    /// Abort the calls in flight, drop those queued and release the ids
    /// of the calls replaced.
    fn drop_calls(&mut self, ctx: &mut ExecCtx<'_>) {
        self.abort = None;
        if let Some(kept) = &self.kept {
            kept.lock().reclaim_all(self.inflight)
        }
        self.inflight = 0;
        self.queued.clear();
        for id in self.replaced.drain(..) {
            ctx.release_var(id, self.var.top_id());
        }
    }

    /// Abort the calls in flight for a newer one, answering under a fresh
    /// reply id; the old id stays until its reply comes, since a call that
    /// completed before the abort reached it has already done its work.
    fn replace(&mut self, ctx: &mut ExecCtx<'_>) {
        self.abort = None;
        self.inflight = 0;
        self.queued.clear();
        let old = self.var.fresh(ctx);
        self.replaced.push(old);
    }

    /// Whether calls made before the latest sleep still run, which a
    /// `Fifo` site's next call waits for.
    fn waits_on_old(&self) -> bool {
        T::CALLS == Calls::Fifo
            && self.kept.as_ref().is_some_and(|k| k.lock().running > 0)
    }

    /// Answer `v` as a call in flight would, in a later cycle.
    fn answer_next_cycle(&mut self, ctx: &mut ExecCtx<'_>, v: Value) {
        self.inflight += 1;
        match &self.kept {
            None => ctx.rt.set_var(self.var.id, v),
            Some(kept) => {
                kept.lock().replies.push_front((v, None));
                ctx.rt.set_var(self.var.id, Value::Null)
            }
        }
    }

    /// The reply of the first replaced call that completed, its id
    /// released; another's waits for a later cycle under its own id.
    fn replaced_reply(&mut self, ctx: &mut ExecCtx<'_>) -> Option<Value> {
        let mut reply = None;
        let top_id = self.var.top_id();
        self.replaced.retain(|id| match ctx.event.variables.remove(id) {
            None => true,
            Some(tv) => match tv.value() {
                v if v != *ABORTED && reply.is_some() => {
                    ctx.rt.set_var(*id, v);
                    true
                }
                v => {
                    ctx.release_var(*id, top_id);
                    if v != *ABORTED {
                        reply = Some(v);
                    }
                    false
                }
            },
        });
        reply
    }
}

impl<T: EvalCachedAsync> BuiltIn for CachedArgsAsync<T> {
    const NAME: &str = T::NAME;
    const BUILT: Option<Built> = T::BUILT;

    fn init<'a, 'b, 'c, 'd>(
        ctx: &'a mut CompileCtx,
        typ: &'a FnType,
        resolved: Option<&'d FnType>,
        scope: &'b Scope,
        from: &'c [Node],
        top_id: ExprId,
    ) -> Result<Box<dyn Apply>> {
        const {
            assert!(
                T::CANCEL_SAFE || !matches!(T::CALLS, Calls::Latest),
                "a Latest call aborts what it replaces, so its eval must be cancel-safe"
            )
        };
        let var = RtVar::new(ctx, top_id);
        let panic_tag = panic_tag(&ctx.env, &resolved.unwrap_or(typ).rtype);
        let data_result = data_result::<T>(&ctx.env, resolved);
        let t = CachedArgsAsync::<T>::with(
            CachedVals::new(from),
            var,
            panic_tag,
            data_result,
            T::init(ctx, typ, resolved, scope, from, top_id),
        );
        Ok(Box::new(t))
    }

    fn image_decode(
        ctx: &mut ExecCtx<'_>,
        from: &[Node],
        buf: &mut &[u8],
    ) -> Result<Box<dyn Apply>, PackError> {
        if let Some(built) = T::BUILT
            && (from.len() < built.params.len()
                || (from.len() > built.params.len() && built.vargs.is_none()))
        {
            return Err(PackError::InvalidFormat);
        }
        let cached = CachedVals::image_decode(from, buf)?;
        let var = RtVar::image_decode(ctx, buf)?;
        let panic_tag = Pack::decode(buf)?;
        let data_result = Pack::decode(buf)?;
        let t = T::image_decode(ctx, buf)?;
        Ok(Box::new(Self::with(cached, var, panic_tag, data_result, t)))
    }
}

impl<T: EvalCachedAsync> Apply for CachedArgsAsync<T> {
    /// The queue holds arguments already prepared for `eval`, and a
    /// running eval is a task, which exist only once a cycle has run.
    fn image_encode(&self, buf: &mut ImageBuf) -> Result<(), PackError> {
        if !self.queued.is_empty() || self.inflight > 0 || !self.replaced.is_empty() {
            return Err(PackError::Application(image::NOT_QUIESCENT));
        }
        self.cached.image_encode(buf)?;
        self.var.image_encode(buf)?;
        self.panic_tag.encode(buf)?;
        self.data_result.encode(buf)?;
        self.t.image_encode(buf)
    }

    fn update(&mut self, ctx: &mut ExecCtx<'_>, from: &mut [Node]) -> &TagValue {
        self.t.attach(ctx);
        let invocation = self.cached.update(ctx, from);
        let start = matches!(invocation, Invocation::Fired(_));
        let event = ctx.event.variables.remove(&self.var.id);
        let mut reply = match &self.kept {
            None => event.map(|tv| tv.value()),
            Some(kept) if event.is_some() => {
                let mut kept = kept.lock();
                let v = kept.replies.pop_front().map(|(v, reclaim)| {
                    if let Some(reclaim) = reclaim {
                        reclaim(None)
                    }
                    v
                });
                // one answer a cycle: the next wakes the site again
                if !kept.replies.is_empty() {
                    ctx.rt.set_var(self.var.id, Value::Null);
                }
                v
            }
            Some(_) => None,
        };
        if reply.is_some() {
            self.inflight -= 1;
        }
        if let Some(earlier) = self.replaced_reply(ctx) {
            // one answer a cycle: the replaced call's first, this one's next
            if let Some(v) = reply.replace(earlier) {
                self.answer_next_cycle(ctx, v);
            }
        }
        let mut res = reply.and_then(|v| match v {
            v if self.panic_tag.is_none() && v == *PANICKED => None,
            v => self.t.map_value(ctx, v),
        });
        if let (Some(t), Some(v)) = (&self.data_result, &res)
            && !matches!(v, Value::Error(_))
        {
            let tag = self.panic_tag.clone().unwrap_or(literal!("InvalidCast"));
            res = Some(read_back(ctx, t, &tag, res.take().expect("a value")));
        }
        let data;
        let mut not_data = None;
        let cached = match T::DATA_ARGS {
            _ if !start => None,
            [] => Some(&self.cached),
            idx => match self.cached.as_data(ctx, idx) {
                Ok(c) => {
                    data = c;
                    Some(&data)
                }
                Err(e) => {
                    not_data = Some(self.not_data(&format_compact!("{e:#}")));
                    None
                }
            },
        };
        if let Some(cached) = cached
            && let Some(args) = self.t.prepare_args(cached)
        {
            if T::CALLS == Calls::Latest && self.inflight > 0 {
                self.replace(ctx);
            }
            self.queued.push_back(args);
        }
        while (T::CALLS == Calls::Concurrent
            || (self.inflight == 0 && !self.waits_on_old()))
            && let Some(args) = self.queued.pop_front()
        {
            self.inflight += 1;
            let (id, panic_tag) = (self.var.id, self.panic_tag.clone());
            let kept = self.kept.clone().map(|k| {
                let sleeps = k.lock().sleeps;
                (k, sleeps, T::reclaim(&args))
            });
            let aborted = kept
                .is_none()
                .then(|| self.abort.get_or_insert_with(Abort::new).rx.clone());
            let eval = std::panic::AssertUnwindSafe(T::eval(args)).catch_unwind();
            ctx.rt.spawn_var(async move {
                let outcome = match aborted {
                    Some(aborted) => {
                        match future::select(std::pin::pin!(eval), aborted).await {
                            future::Either::Left((res, _)) => Some(res),
                            future::Either::Right(_) => None,
                        }
                    }
                    None => Some(eval.await),
                };
                let v = match outcome {
                    Some(Ok(v)) => v,
                    // a panicking eval still answers, so the site runs its next call
                    Some(Err(_)) => {
                        log::error!(target: graphix_compiler::FAILURE_TARGET, "{} panicked", T::NAME);
                        match &panic_tag {
                            Some(tag) => errf!(tag.clone(), "{} panicked", T::NAME),
                            None => PANICKED.clone(),
                        }
                    }
                    None => ABORTED.clone(),
                };
                match kept {
                    None => (id, v),
                    Some((kept, sleeps, reclaim)) => {
                        let mut kept = kept.lock();
                        if kept.sleeps == sleeps {
                            kept.replies.push_back((v, reclaim));
                            return (id, Value::Null);
                        }
                        if let Some(reclaim) = reclaim {
                            reclaim(Some(v))
                        }
                        kept.running -= 1;
                        match kept.running {
                            // the last call before the sleep lets the queue go on
                            0 => (kept.id, Value::Null),
                            _ => (id, Value::Null),
                        }
                    }
                }
            });
        }
        if let Some(v) = res {
            // a completed reply from a prior invocation wins the cycle
            if let Some(e) = not_data {
                self.answer_next_cycle(ctx, e);
            }
            return self.out.set(TagValue::fired(v));
        }
        match (invocation, not_data) {
            (Invocation::Fired(tag), Some(e)) => self.out.set(TagValue::tagged(e, tag)),
            (Invocation::Bottom(tag), _) => self.out.set_bottom_as(tag),
            (Invocation::Quiet | Invocation::Fired(_), _) => self.out.ride(),
        }
    }

    fn typecheck0(&mut self, ctx: &mut CompileCtx, from: &mut [Node]) -> Result<()> {
        self.t.typecheck0(ctx, from)
    }

    fn typecheck1(
        &mut self,
        ctx: &mut CompileCtx,
        from: &mut [Node],
        resolved: &FnType,
    ) -> Result<()> {
        self.data_result = data_result::<T>(&ctx.env, Some(resolved));
        self.t.typecheck1(ctx, from, resolved)
    }

    fn delete(&mut self, ctx: &mut ExecCtx<'_>) {
        self.release(ctx);
        self.cached.clear();
    }

    /// Nothing made before a sleep answers after it: the calls in flight
    /// are aborted and those queued dropped, under a fresh reply id. An
    /// eval not cancel-safe is let finish instead, its replies taken back
    /// ([`EvalCachedAsync::reclaim`]).
    fn sleep(&mut self, ctx: &mut ExecCtx<'_>) {
        match &self.kept {
            None => self.renew(ctx),
            Some(kept) => {
                let mut kept = kept.lock();
                kept.reclaim_all(self.inflight);
                self.queued.clear();
                self.inflight = 0;
                self.var.remint(ctx);
                kept.id = self.var.id;
            }
        }
    }

    /// Born again, the site holds no answer: its last one was the last
    /// run's.
    fn reborn(&mut self, _ctx: &mut ExecCtx<'_>) {
        self.out = TagValue::phantom();
    }
}
