//! The tagged Value: what every awake node delivers every cycle, on
//! both engines. Bit-identical to `Value` except that the upper 8 bits
//! of the discriminant word carry a tag: whether the value is a bottom,
//! and how it fired. The two are orthogonal and give the four states of
//! [`TagView`]. A production that fired did so genuinely, was only caught
//! up with, or is a constant's where it is born; a quiet one stands or
//! moved (recomputed where a body resumed or was entered: a consumer
//! recomputes from it, and it is an event to no one). Over consumed
//! inputs a bottom anywhere bottoms and the strongest firing wins
//! ([`Tag::join`]), one OR and one AND of the bits. Consume through
//! [`TagValue::view`]; the only ways to recover a `Value` mask the tag
//! first, so a tagged disc is never read as a `Value` discriminant.

use netidx_value::Value;
use std::{fmt, marker::PhantomData, mem::ManuallyDrop, sync::LazyLock};

/// The reserved tag byte — the upper 8 bits of the discriminant word.
pub(crate) const TAG_MASK: u64 = 0xFF00_0000_0000_0000;

/// The tag byte of a [`TagValue`]. The kernel's disc constants
/// (`fusion/emit/abi.rs` `TAINT`/`QUIET`) are these bits `<< 56`.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct Tag(u8);

impl Tag {
    /// "no usable value" (kernel disc bit 62). The payload under this
    /// bit is a placeholder, never usable.
    pub const TAINT_BIT: u8 = 0x40;
    /// "not an event this cycle" (kernel disc bit 61).
    pub const STALE_BIT: u8 = 0x20;
    /// "nothing to recompute from" (kernel disc bit 60): a quiet
    /// production no resume or entry recomputed. Implies `STALE_BIT`.
    pub const UNMOVED_BIT: u8 = 0x10;
    /// "not a genuine event of this cycle" (kernel disc bit 59): a
    /// catch-up delivery, a constant, or nothing at all.
    pub const NOT_GENUINE_BIT: u8 = 0x08;
    /// "made of constants alone" (kernel disc bit 58): lost beside any
    /// other production, one that stands included.
    pub const CONSTANT_BIT: u8 = 0x04;
    /// Fired this cycle, not a bottom — the ordinary production.
    pub const FIRED: Tag = Tag(0);
    /// Fired this cycle as a catch-up delivery: an old event.
    pub const CAUGHT_UP: Tag = Tag(Self::NOT_GENUINE_BIT);
    /// Fired this cycle, made of nothing but constants born in it: new
    /// alone, as old or as new as an event beside it, and an old event
    /// beside a value that stands.
    pub const BORN: Tag = Tag(Self::CAUGHT_UP.0 | Self::CONSTANT_BIT);
    /// A quiet value its readers recompute from: one a resume or an entry
    /// recomputed, or the error of a raise its catch gave up.
    pub const MOVED: Tag = Tag(Self::CAUGHT_UP.0 | Self::STALE_BIT);
    /// A value-channel refresh: present, valid, did not fire.
    pub const STALE: Tag = Tag(Self::MOVED.0 | Self::UNMOVED_BIT);
    /// What a join starts from: it changes no tag, and is no production's.
    pub(crate) const IDENTITY: Tag = Tag(Self::STALE.0 | Self::CONSTANT_BIT);
    /// A bottom that is an event.
    pub const FRESH_BOTTOM: Tag = Tag(Self::TAINT_BIT);
    /// A standing bottom, and the phantom initial state of a slot that
    /// has never produced.
    pub const STALE_BOTTOM: Tag = Tag(Self::TAINT_BIT | Self::STALE.0);

    /// The tag whose [`Tag::bits`] are `bits`; `None` where no tag has them.
    #[inline]
    pub fn from_bits(bits: u8) -> Option<Self> {
        let tag = Tag(bits);
        [Tag::FIRED, Tag::CAUGHT_UP, Tag::BORN, Tag::MOVED, Tag::STALE]
            .contains(&Tag(bits & !Self::TAINT_BIT))
            .then_some(tag)
    }

    pub const fn bits(self) -> u8 {
        self.0
    }

    /// Fired this cycle and carrying a usable value.
    pub fn is_fired(self) -> bool {
        self.0 & (Self::STALE_BIT | Self::TAINT_BIT) == 0
    }

    /// Bottom — no usable value (fresh or standing).
    pub fn is_bottom(self) -> bool {
        self.0 & Self::TAINT_BIT != 0
    }

    /// Should this production trigger the consumer's evaluation?
    /// `Fired` and `FreshBottom` are events, the stale states are not.
    pub fn triggers(self) -> bool {
        self.0 & Self::STALE_BIT == 0
    }

    /// A quiet production a resume or an entry recomputed: its value may
    /// differ from the last one, so a consumer recomputes; it fires
    /// nothing.
    #[inline]
    pub fn moved(self) -> bool {
        self.0 & (Self::STALE_BIT | Self::UNMOVED_BIT) == Self::STALE_BIT
    }

    /// A triggering production of an old event: one that consumed a
    /// catch-up delivery or a standing value read as new, and no genuine
    /// event of this cycle.
    #[inline]
    pub fn is_caught_up(self) -> bool {
        self.firing() == Self::CAUGHT_UP
    }

    /// Bottom ORs, and the joined firing is the strongest of the two:
    /// `FIRED` over `CAUGHT_UP` over `MOVED` over `STALE`, each of which
    /// has the bits of the one before it and one more. `BORN` joins as
    /// `CAUGHT_UP` with every firing but itself.
    #[inline]
    pub fn join(self, other: Tag) -> Tag {
        let taint = (self.0 | other.0) & Self::TAINT_BIT;
        Tag(taint | (self.0 & other.0))
    }

    /// Not an event, keeping bottomness: the tag a resident re-surfaces
    /// under when nothing triggered this cycle. A resident moved in the
    /// cycle it was computed in, never after.
    #[inline]
    pub fn quiet(self) -> Tag {
        Tag((self.0 & Self::TAINT_BIT) | Self::STALE.0)
    }

    /// A genuine event, keeping bottomness: a fresh reader sees a
    /// standing value as new.
    #[inline]
    pub fn fresh(self) -> Tag {
        Tag(self.0 & Self::TAINT_BIT)
    }

    /// What a production whose fire does not count adds to a join: only
    /// whether it is made of constants.
    #[inline]
    pub(crate) fn uncounted(self) -> Tag {
        Tag(Self::STALE.0 | (self.0 & Self::CONSTANT_BIT))
    }

    /// How it fired, bottomness dropped.
    #[inline]
    pub fn firing(self) -> Tag {
        Tag(self.0 & !Self::TAINT_BIT)
    }

    /// This tag as a bottom's.
    #[inline]
    pub fn bottom(self) -> Tag {
        Tag(self.0 | Self::TAINT_BIT)
    }

    /// This quiet tag moved when `moved`; a fire is unchanged.
    #[inline]
    pub fn moved_if(self, moved: bool) -> Tag {
        match moved && !self.triggers() {
            true => Tag(self.0 & !Self::UNMOVED_BIT),
            false => self,
        }
    }

    /// This tag where it fired with a value, an event of its own where it
    /// did not: how what a node gives this cycle fired, over the join of
    /// its inputs.
    #[inline]
    pub fn or_fired(self) -> Tag {
        match self.is_fired() {
            true => self,
            false => Tag::FIRED,
        }
    }

    /// This event caught up when `caught_up`; a constant's fire and a quiet
    /// tag are unchanged.
    #[inline]
    pub fn caught_up_if(self, caught_up: bool) -> Tag {
        match caught_up && self.triggers() {
            true => Tag(self.0 | Self::NOT_GENUINE_BIT),
            false => self,
        }
    }
}

/// The exhaustive view of a production, the way to consume a
/// [`TagValue`]. The value-bearing variants carry `&TagValue` (no
/// untagged `Value` exists to lend); read it through
/// [`TagValue::with_value`] or [`TagValue::value_cloned`].
#[derive(Debug)]
pub enum TagView<'a> {
    /// An event carrying a value.
    Fired(&'a TagValue),
    /// Present, not an event — the value channel.
    Stale(&'a TagValue),
    /// An event with no usable value.
    FreshBottom,
    /// A standing bottom / the never-produced phantom.
    StaleBottom,
}

/// The `(disc, payload)` words of a `Value` with every byte defined:
/// the only sanctioned `Value` → words read. A raw transmute reads the
/// payload lane of dataless and narrow variants as padding (poison to
/// LLVM). Narrow scalars widen with `pack_value_to_u64`'s conventions.
pub fn value_words(v: &Value) -> [u64; 2] {
    use std::mem::MaybeUninit;
    let w: [MaybeUninit<u64>; 2] = unsafe { std::mem::transmute_copy(v) };
    let disc = unsafe { w[0].assume_init() };
    let payload = match v {
        Value::Null => 0,
        Value::Bool(x) => *x as u64,
        Value::U8(x) => *x as u64,
        Value::I8(x) => *x as i64 as u64,
        Value::U16(x) => *x as u64,
        Value::I16(x) => *x as i64 as u64,
        Value::U32(x) | Value::V32(x) => *x as u64,
        Value::I32(x) | Value::Z32(x) => *x as i64 as u64,
        Value::F32(x) => x.to_bits() as u64,
        Value::U64(_)
        | Value::V64(_)
        | Value::I64(_)
        | Value::Z64(_)
        | Value::F64(_)
        | Value::String(_)
        | Value::Bytes(_)
        | Value::Error(_)
        | Value::Array(_)
        | Value::Map(_)
        | Value::Decimal(_)
        | Value::DateTime(_)
        | Value::Duration(_)
        | Value::Abstract(_) => unsafe { w[1].assume_init() },
    };
    [disc, payload]
}

/// The masked words must be a `Value`: `TagValue::masked` reads them as one.
const _: () = assert!(size_of::<Value>() == 16 && align_of::<Value>() == 8);

#[repr(C)]
pub struct TagValue {
    disc: u64,
    payload: u64,
    owns: PhantomData<Value>,
}

impl TagValue {
    /// Wrap the two raw words the JIT produced; recover the `Value`
    /// via [`TagValue::value`].
    ///
    /// SAFETY: the masked words `(disc & !TAG_MASK, payload)` must be a
    /// valid `Value` bit pattern, or the zero sentinel; a sentinel admits
    /// no use but [`Self::is_sentinel`] and [`Self::tag`] (it must be
    /// forgotten, never dropped).
    #[inline]
    pub unsafe fn from_raw(disc: u64, payload: u64) -> Self {
        TagValue { disc, payload, owns: PhantomData }
    }

    /// Stuff `tag` into the upper 8 bits of `v`'s discriminant.
    #[inline]
    pub fn tagged(v: Value, tag: Tag) -> Self {
        let [disc, payload] = value_words(&v);
        std::mem::forget(v);
        debug_assert_eq!(disc & TAG_MASK, 0, "Value discriminant overlaps the tag byte");
        TagValue { disc: disc | ((tag.bits() as u64) << 56), payload, owns: PhantomData }
    }

    // XCR claude for claude: [bug/medium] (rev1227-31) is still open where the awaited
    // value passes through a builtin that makes its own tag. `let t =
    // rand::pick([rep]); seq n { req <- n; let r = await(t); r }` answers with the
    // reply to the run before, as does `rand::rand`, and `sys::time::now` by reading;
    // they call this and lose the input's mark, where `mean` keeps it. `array::iter`,
    // `array::group` and a plain `t <- rep` fail too, since a write drops the mark by
    // design; that wants a line in seq.md or a rule. A constructor that takes the tag
    // of the input that fired, in place of this one, would keep the next builtin from
    // repeating it. By reading, `net`, `db::subscribe`, `watch`, `queue` and `range` do
    // the same. Every build so far has this. probe:
    // design/review-2026-12-26/repro/rev1228-27-await-behind-clocked-builtins.gx
    // (rev1228-27)
    // 2026-12-28 claude: What a builtin gives in the cycle an input fires in takes that
    // input's tag: seam_arg returns the tag, Invocation::Fired carries the join, and
    // rand, now, group, the typed reads of text, call_id, db's subscription, serve,
    // watch and the errors of net, timer and the async calls use them. TagValue::fired
    // stays, for an event of a builtin's own. What lands in a later cycle is such an
    // event: a write, iter, iterq, queue, range, async replies, timers, updates of a
    // subscription; said in seq.md, the skill and design/seq_blocks.md. So the iter and
    // write lines of the probe answer as before, by design. Pins:
    // lang::seq_await::an_answer_is_as_old_as_the_input_it_answers and
    // an_error_is_as_old_as_the_input_it_answers fail in all four modes without the
    // fix; what_lands_in_a_later_cycle_is_a_new_event and
    // an_answer_to_a_constant_is_this_runs pin the rest.
    /// An event of its own: a write, a reply, a timer's fire. A value that
    /// answers an input in the input's cycle takes the input's tag
    /// ([`Self::tagged`]), or `await` reads an old event as a new one.
    #[inline]
    pub fn fired(v: Value) -> Self {
        Self::tagged(v, Tag::FIRED)
    }

    /// A catch-up delivery: fires consumers, not a genuine
    /// event of this cycle for `await`.
    #[inline]
    pub fn caught_up(v: Value) -> Self {
        Self::tagged(v, Tag::CAUGHT_UP)
    }

    /// A value-channel refresh: present and valid, did not fire.
    #[inline]
    pub fn stale(v: Value) -> Self {
        Self::tagged(v, Tag::STALE)
    }

    /// The initial state of a slot that has never produced.
    #[inline]
    pub fn phantom() -> Self {
        Self::tagged(Value::Null, Tag::STALE_BOTTOM)
    }

    /// Store a production into this slot and hand back the borrow.
    #[inline]
    pub fn set(&mut self, tv: TagValue) -> &TagValue {
        *self = tv;
        self
    }

    /// Rewrite the tag byte in place, keeping the payload, and hand
    /// back the borrow.
    #[inline]
    pub fn retag(&mut self, tag: Tag) -> &TagValue {
        self.disc = (self.disc & !TAG_MASK) | ((tag.bits() as u64) << 56);
        self
    }

    /// A bottom production whose stale bit follows `trig`. The resident
    /// of a node that slept through its input's fresh bottom still holds
    /// a value, so a bottom input sets the resident and never rides it.
    #[inline]
    pub fn set_bottom(&mut self, trig: bool) -> &TagValue {
        let tag = if trig { Tag::FRESH_BOTTOM } else { Tag::STALE_BOTTOM };
        self.set(Self::tagged(Value::Null, tag))
    }

    /// A bottom production with `tag`'s firing: the bottom of
    /// consumed productions whose join is `tag`.
    #[inline]
    pub fn set_bottom_as(&mut self, tag: Tag) -> &TagValue {
        self.set(Self::tagged(Value::Null, tag.bottom()))
    }

    /// The quiet-cycle production: quiet in place, keep bottomness,
    /// hand back the borrow.
    #[inline]
    pub fn ride(&mut self) -> &TagValue {
        let t = self.tag().quiet();
        self.retag(t)
    }

    /// The shared production of a node that never produces: the
    /// phantom, a standing bottom.
    pub fn phantom_ref() -> &'static TagValue {
        static PHANTOM: LazyLock<TagValue> = LazyLock::new(TagValue::phantom);
        &PHANTOM
    }

    /// The shared bottom production for a wrapper that bottoms an
    /// invocation without clobbering its resident: `FreshBottom` when
    /// `triggering`, else `StaleBottom` (the phantom).
    pub fn bottom_null(triggering: bool) -> &'static TagValue {
        Self::bottom_null_as(triggering, false)
    }

    /// The shared bottom production preserving `Tag::MOVED`:
    /// `FreshBottom` when `triggering`, a moved `StaleBottom` when
    /// `!triggering && moved`, else `StaleBottom` (the phantom).
    pub fn bottom_null_as(triggering: bool, moved: bool) -> &'static TagValue {
        static FRESH: LazyLock<TagValue> =
            LazyLock::new(|| TagValue::tagged(Value::Null, Tag::FRESH_BOTTOM));
        static MOVED_BOTTOM: LazyLock<TagValue> = LazyLock::new(|| {
            TagValue::tagged(Value::Null, Tag::STALE_BOTTOM.moved_if(true))
        });
        if triggering {
            &FRESH
        } else if moved {
            &MOVED_BOTTOM
        } else {
            Self::phantom_ref()
        }
    }

    #[inline]
    pub fn tag(&self) -> Tag {
        let tag = Tag((self.disc >> 56) as u8);
        debug_assert!(Tag::from_bits(tag.0).is_some(), "no tag has the bits of {tag:?}");
        tag
    }

    #[inline]
    pub fn is_fired(&self) -> bool {
        self.tag().is_fired()
    }

    #[inline]
    pub fn is_bottom(&self) -> bool {
        self.tag().is_bottom()
    }

    /// The exhaustive production view — see [`TagView`].
    #[inline]
    pub fn view(&self) -> TagView<'_> {
        let tag = self.tag();
        match (tag.is_bottom(), !tag.triggers()) {
            (false, false) => TagView::Fired(self),
            (false, true) => TagView::Stale(self),
            (true, false) => TagView::FreshBottom,
            (true, true) => TagView::StaleBottom,
        }
    }

    /// The words as a `Value` with the tag masked off: a bitwise view
    /// that owns nothing (the sole raw-words → `Value` gateway).
    #[inline]
    fn masked(&self) -> ManuallyDrop<Value> {
        ManuallyDrop::new(unsafe {
            std::mem::transmute::<[u64; 2], Value>([self.disc & !TAG_MASK, self.payload])
        })
    }

    /// Recover the clean `Value`, MASKING the tag; consumes self,
    /// transferring payload ownership.
    #[inline]
    pub fn value(self) -> Value {
        ManuallyDrop::into_inner(ManuallyDrop::new(self).masked())
    }

    /// Split into the clean `Value` and its tag.
    #[inline]
    pub fn into_parts(self) -> (Value, Tag) {
        let tag = self.tag();
        (self.value(), tag)
    }

    /// True iff the masked discriminant is zero: the sentinel a JIT
    /// pending path leaves in the `out` slot, not a valid `Value`.
    #[inline]
    pub fn is_sentinel(&self) -> bool {
        self.disc & !TAG_MASK == 0
    }

    /// Borrow the masked `Value` for a read-only operation without
    /// consuming or touching the refcount.
    #[inline]
    pub fn with_value<T>(&self, f: impl FnOnce(&Value) -> T) -> T {
        f(&self.masked())
    }

    /// Clone out the clean `Value` (refcount bump), keeping self.
    #[inline]
    pub fn value_cloned(&self) -> Value {
        self.with_value(|v| v.clone())
    }
}

impl Default for TagValue {
    /// The phantom.
    fn default() -> Self {
        Self::phantom()
    }
}

impl Clone for TagValue {
    #[inline]
    fn clone(&self) -> Self {
        Self::tagged((*self.masked()).clone(), self.tag())
    }
}

impl Drop for TagValue {
    #[inline]
    fn drop(&mut self) {
        drop(ManuallyDrop::into_inner(self.masked()))
    }
}

impl fmt::Debug for TagValue {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        if self.is_sentinel() {
            return write!(f, "TagValue(<sentinel>, {:?})", self.tag());
        }
        self.with_value(|v| write!(f, "TagValue({v:?}, {:?})", self.tag()))
    }
}

impl fmt::Display for TagValue {
    /// The masked value's Display; tags show only in `Debug`.
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        self.with_value(|v| write!(f, "{v}"))
    }
}

#[cfg(test)]
#[path = "tval_test.rs"]
mod test;
