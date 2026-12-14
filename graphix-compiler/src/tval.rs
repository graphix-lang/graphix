//! The tagged Value: what every awake node delivers every cycle, on
//! both engines. Bit-identical to `Value` except that the upper 8 bits
//! of the discriminant word carry a tag of two orthogonal bits, STALE
//! (not an event this cycle) and TAINT (no usable value), giving the
//! four states of [`TagView`], and a third that qualifies a quiet
//! production, MOVED (recomputed where a body resumed or was entered: a
//! consumer recomputes from it, and it is an event to no one). Over
//! consumed inputs
//! TAINT and MOVED join by OR and STALE by AND: a bottom anywhere
//! bottoms, a fire anywhere fires, a moved input anywhere moved a quiet
//! result ([`Tag::join`]). Consume through [`TagValue::view`]; the only
//! ways to recover a `Value` mask the tag first, so a tagged disc is
//! never read as a `Value` discriminant.

use netidx_value::Value;
use std::{fmt, marker::PhantomData, mem::ManuallyDrop, sync::LazyLock};

/// The reserved tag byte — the upper 8 bits of the discriminant word.
pub(crate) const TAG_MASK: u64 = 0xFF00_0000_0000_0000;

/// The tag byte of a [`TagValue`]. The kernel's disc constants
/// (`fusion/emit.rs` `STALE`/`TAINT`) are these bits `<< 56`.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct Tag(u8);

impl Tag {
    /// "not an event this cycle" (kernel disc bit 61).
    pub const STALE_BIT: u8 = 0x20;
    /// "no usable value" (kernel disc bit 62). The payload under this
    /// bit is a placeholder, never usable.
    pub const TAINT_BIT: u8 = 0x40;
    /// "recomputed where a body resumed or was entered" (kernel disc bit
    /// 60). It says something of a quiet production alone
    /// ([`Tag::moved`]): a fire says as much to every reader.
    pub const MOVED_BIT: u8 = 0x10;
    /// Fired this cycle, not a bottom — the ordinary production.
    pub const FIRED: Tag = Tag(0);
    /// A value-channel refresh: present, valid, did not fire.
    pub const STALE: Tag = Tag(Self::STALE_BIT);
    /// A quiet value its readers recompute from: one a resume or an entry
    /// recomputed, or the error of a raise its catch gave up.
    pub const MOVED: Tag = Tag(Self::STALE_BIT | Self::MOVED_BIT);
    /// A bottom that is an event.
    pub const FRESH_BOTTOM: Tag = Tag(Self::TAINT_BIT);
    /// A standing bottom, and the phantom initial state of a slot that
    /// has never produced.
    pub const STALE_BOTTOM: Tag = Tag(Self::TAINT_BIT | Self::STALE_BIT);

    /// Wrap a raw tag byte; other bits are dropped, and `MOVED` is kept
    /// only under `STALE`.
    #[inline]
    pub fn from_raw(bits: u8) -> Self {
        const _: () = assert!(Tag::MOVED_BIT == Tag::STALE_BIT >> 1);
        let masked = bits & (Self::STALE_BIT | Self::TAINT_BIT | Self::MOVED_BIT);
        let keep_moved = (masked & Self::STALE_BIT) >> 1;
        Tag((masked & !Self::MOVED_BIT) | (masked & keep_moved))
    }

    pub fn bits(self) -> u8 {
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
        const QUIET_MOVED: u8 = Tag::STALE_BIT | Tag::MOVED_BIT;
        self.0 & QUIET_MOVED == QUIET_MOVED
    }

    /// Bottom ORs, fired ORs (so the STALE bit ANDs), and a quiet join
    /// moved when an input did. `FIRED` is the identity for bottom and
    /// absorbing for firing.
    #[inline]
    pub fn join(self, other: Tag) -> Tag {
        const _: () = assert!(Tag::MOVED_BIT == Tag::STALE_BIT >> 1);
        let either = self.0 | other.0;
        let quiet = (self.0 & other.0) & Self::STALE_BIT;
        let moved = either & Self::MOVED_BIT & (quiet >> 1);
        Tag((either & Self::TAINT_BIT) | quiet | moved)
    }

    /// Set the STALE bit, keeping bottomness: the tag a resident
    /// re-surfaces under when nothing triggered this cycle. A resident
    /// moved in the cycle it was computed in, never after.
    #[inline]
    pub fn quiet(self) -> Tag {
        Tag((self.0 | Self::STALE_BIT) & !Self::MOVED_BIT)
    }

    /// Clear the STALE bit, keeping bottomness: a fresh reader sees a
    /// standing value as new.
    #[inline]
    pub fn fresh(self) -> Tag {
        Tag(self.0 & Self::TAINT_BIT)
    }

    /// This quiet tag with MOVED when `moved`; a fire is unchanged.
    #[inline]
    pub fn moved_if(self, moved: bool) -> Tag {
        match moved && !self.triggers() {
            true => Tag(self.0 | Self::MOVED_BIT),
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

    /// An untagged `TagValue`: fired this cycle.
    #[inline]
    pub fn fired(v: Value) -> Self {
        Self::tagged(v, Tag::FIRED)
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
        self.set(Self::tagged(Value::Null, Tag::from_raw(tag.bits() | Tag::TAINT_BIT)))
    }

    /// The quiet-cycle production: set STALE in place, keep
    /// bottomness, hand back the borrow.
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
    /// `FreshBottom` when `triggering`, `StaleBottom | MOVED` when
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

    /// The tag byte, invariant-restored.
    #[inline]
    pub fn tag(&self) -> Tag {
        Tag::from_raw((self.disc >> 56) as u8)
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
        match (tag.is_bottom(), tag.bits() & Tag::STALE_BIT != 0) {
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

impl From<Value> for TagValue {
    fn from(v: Value) -> Self {
        Self::fired(v)
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn tag_join_follows_kernel_propagation() {
        use Tag as T;
        assert_eq!(T::FIRED.join(T::STALE), T::FIRED);
        assert_eq!(T::STALE.join(T::STALE), T::STALE);
        assert_eq!(T::FIRED.join(T::STALE_BOTTOM), T::FRESH_BOTTOM);
        assert_eq!(T::STALE.join(T::STALE_BOTTOM), T::STALE_BOTTOM);
        assert!(T::STALE_BOTTOM.is_bottom() && !T::STALE_BOTTOM.is_fired());
        assert_eq!(T::from_raw(T::TAINT_BIT), T::FRESH_BOTTOM);
        assert_eq!(T::from_raw(0x01), T::FIRED);
    }

    #[test]
    fn moved_rides_quiet_joins_alone() {
        use Tag as T;
        assert_eq!(T::MOVED.join(T::STALE), T::MOVED);
        assert_eq!(T::STALE.join(T::MOVED), T::MOVED);
        assert_eq!(T::MOVED.join(T::FIRED), T::FIRED);
        assert_eq!(T::MOVED.join(T::STALE_BOTTOM), T::STALE_BOTTOM.moved_if(true));
        assert_eq!(T::MOVED.join(T::FRESH_BOTTOM), T::FRESH_BOTTOM);
        assert!(
            !T::from_raw(T::MOVED_BIT).moved() && T::from_raw(T::MOVED_BIT).is_fired()
        );
        assert_eq!(T::MOVED.quiet(), T::STALE);
        assert_eq!(T::MOVED.fresh(), T::FIRED);
        assert_eq!(T::FIRED.moved_if(true), T::FIRED);
        assert!(T::MOVED.moved() && !T::MOVED.triggers() && !T::STALE.moved());
        let mut tv = TagValue::tagged(Value::from(1i64), T::MOVED);
        assert!(matches!(tv.view(), TagView::Stale(_)));
        assert_eq!(tv.ride().tag(), T::STALE);
    }

    #[test]
    fn tags_ride_clone_and_mask_on_value() {
        let tv = TagValue::tagged(Value::from("boo"), Tag::STALE_BOTTOM);
        let dup = tv.clone();
        assert!(dup.is_bottom());
        assert_eq!(dup.value(), Value::from("boo"));
        assert_eq!(tv.value_cloned(), Value::from("boo"));
    }

    #[test]
    fn view_maps_the_observable_states() {
        let fired = TagValue::fired(Value::from(1i64));
        assert!(
            matches!(fired.view(), TagView::Fired(tv) if tv.value_cloned() == Value::from(1i64))
        );
        let stale = TagValue::stale(Value::from(2i64));
        assert!(
            matches!(stale.view(), TagView::Stale(tv) if tv.value_cloned() == Value::from(2i64))
        );
        let bottom = TagValue::phantom();
        assert!(matches!(bottom.view(), TagView::StaleBottom));
    }

    #[test]
    fn fresh_bottom_is_observable() {
        let tv = TagValue::tagged(Value::Null, Tag::FRESH_BOTTOM);
        assert_eq!(tv.tag(), Tag::FRESH_BOTTOM);
        assert!(matches!(tv.view(), TagView::FreshBottom));
        assert!(tv.tag().triggers() && tv.tag().is_bottom());
    }

    #[test]
    fn from_raw_canonicalizes_moved() {
        assert_eq!(Tag::from_raw(Tag::MOVED_BIT), Tag::FIRED);
        assert_eq!(Tag::from_raw(Tag::TAINT_BIT | Tag::MOVED_BIT), Tag::FRESH_BOTTOM);
        assert_eq!(Tag::from_raw(Tag::STALE_BIT | Tag::MOVED_BIT), Tag::MOVED);
        assert_eq!(
            Tag::from_raw(Tag::STALE_BIT | Tag::TAINT_BIT | Tag::MOVED_BIT),
            Tag::STALE_BOTTOM.moved_if(true)
        );
    }
}
