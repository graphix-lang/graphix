//! The compiler's id types: `netidx-core`'s `atomic_id!` plus what an
//! image needs, kept local so netidx's own ids and wire format are
//! untouched. Each domain has two regions: ids are minted from
//! [`MINT_BASE`] up, and the blocks image readers reserve come from
//! below it. An image records the span of its ids in each region; a
//! reader reserves one block the size of both, above every reserved id
//! the image wrote, and maps its reserved ids then its minted ids into
//! it, so the same image loads into several runtimes in one process
//! without touching anything already minted. A runtime's image never
//! spans another runtime's reservation, so a chain of restores keeps
//! its size.

/// The first minted id; every reserved block lies below it.
pub const MINT_BASE: u64 = 1 << 62;

/// One past the last id an image may hold: a minted id's wire form is
/// its offset from [`MINT_BASE`] shifted up a bit.
const MINT_LIMIT: u64 = 1 << 63;

/// Maximum offset within either region (`reserved` from `0`, `minted` from
/// [`MINT_BASE`]) that an image may declare: keeps a single malformed image
/// orders of magnitude below [`MINT_BASE`] and [`MINT_LIMIT`].
pub(crate) const MAX_EXTENT_OFFSET: u64 = 1 << 40;

const _: () = assert!(MINT_BASE + MAX_EXTENT_OFFSET < MINT_LIMIT);

/// Slack above `image.len()` admitted in one domain's span for ids minted
/// concurrently on other threads or discarded during compilation.
const SPAN_SLACK: u64 = 1 << 24;

pub(crate) fn max_span(image_len: usize) -> u64 {
    (image_len as u64).saturating_mul(4).saturating_add(SPAN_SLACK).min(MAX_EXTENT_OFFSET)
}

/// The one write an identity key hashes to. Minted ids share their high
/// bits and addresses their high and low bits, which a hash table's tag
/// and bucket index read: the multiply spreads them upward and the xor
/// fold carries high entropy back into the low bucket bits.
pub const fn mix(n: u64) -> u64 {
    let m = n.wrapping_mul(0x9E37_79B9_7F4A_7C15);
    m ^ (m >> 32)
}

/// The hasher of a map keyed by an address: one [`mix`]ed write.
#[derive(Default)]
pub struct AddrHasher(u64);

impl std::hash::Hasher for AddrHasher {
    fn write(&mut self, _: &[u8]) {
        unreachable!("an address key is written as a usize")
    }

    fn write_usize(&mut self, n: usize) {
        self.0 = mix(n as u64)
    }

    fn finish(&self) -> u64 {
        self.0
    }
}

pub type AddrMap<V> =
    std::collections::HashMap<usize, V, std::hash::BuildHasherDefault<AddrHasher>>;
pub type AddrSet =
    std::collections::HashSet<usize, std::hash::BuildHasherDefault<AddrHasher>>;

/// The ids of one region an image holds: `floor` is the smallest,
/// `extent` one past the largest.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct IdSpan {
    pub floor: u64,
    pub extent: u64,
}

impl Default for IdSpan {
    fn default() -> Self {
        IdSpan { floor: u64::MAX, extent: 0 }
    }
}

impl IdSpan {
    pub fn len(&self) -> u64 {
        self.extent.saturating_sub(self.floor)
    }

    /// Empty, or ids in `[lo, hi)`.
    fn within(&self, lo: u64, hi: u64) -> bool {
        *self == IdSpan::default()
            || (lo <= self.floor && self.floor < self.extent && self.extent <= hi)
    }

    pub(crate) fn contains(&self, raw: u64) -> bool {
        self.floor <= raw && raw < self.extent
    }

    fn count(&mut self, raw: u64) {
        self.floor = self.floor.min(raw);
        self.extent = self.extent.max(raw + 1);
    }
}

/// The ids of one domain an image holds, by region.
#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
pub struct IdSpans {
    pub reserved: IdSpan,
    pub minted: IdSpan,
}

impl IdSpans {
    /// Each region's span lies in its region within bounded offsets, as any
    /// image written holds: a read refuses other counts before any counter
    /// moves.
    pub(crate) fn valid(&self) -> bool {
        self.reserved.within(0, MAX_EXTENT_OFFSET)
            && self.minted.within(MINT_BASE, MINT_BASE + MAX_EXTENT_OFFSET)
    }

    /// [`Self::valid`] plus an overflow-checked bound on the combined block
    /// length relative to `image_len`.
    pub(crate) fn valid_for_image(&self, image_len: usize) -> bool {
        self.valid()
            && self
                .reserved
                .len()
                .checked_add(self.minted.len())
                .is_some_and(|len| len <= max_span(image_len))
    }

    /// The size of the block a reader reserves.
    pub fn len(&self) -> u64 {
        self.reserved.len() + self.minted.len()
    }

    pub(crate) fn count(&mut self, raw: u64) {
        match raw < MINT_BASE {
            true => self.reserved.count(raw),
            false => self.minted.count(raw),
        }
    }

    /// Where the written id `raw` goes in the block at `start`: the
    /// reserved span first, then the minted one, each in order.
    pub(crate) fn relocate(&self, start: u64, raw: u64) -> Option<u64> {
        if self.reserved.contains(raw) {
            Some(start + (raw - self.reserved.floor))
        } else if self.minted.contains(raw) {
            Some(start + self.reserved.len() + (raw - self.minted.floor))
        } else {
            None
        }
    }
}

// XCR gemini for gemini: [bug/high] `ImageDecoder::new` calls `reserve_above` before
// decoding the image body, and `IdSpans::valid` admits extents right up to `MINT_LIMIT`
// and `MINT_BASE`. Moreover `reserve_above` executes `minted.fetch_max(...)` before
// `reserved.try_update(...)` (and earlier domains mutate before later domains validate).
// A malformed image with `minted.extent = MINT_LIMIT` lifts global `NEXT` to
// `MINT_LIMIT` even on failed decode (breaking all future image writes), and
// `reserved.extent = MINT_BASE - 1` pins global `RESERVED = MINT_BASE`, causing every
// subsequent non-empty `ImageDecoder::new` in the process to fail forever (permanent
// process-wide DoS). Validate `reserved` capacity across all domains before mutating
// `minted` or `reserved`, and bound span counts/extents against plausible sizes
// relative to `image.len()`. (ti-35)
// 2026-12-10 gemini: Replaced per-domain reserve_above with atomic-precheck reserve_all
// across all 5 domains, bounding region extents (MAX_EXTENT_OFFSET) and image-relative
// span lengths and checking RESERVED headroom before mutating any RESERVED or NEXT
// counter; regression tests:
// ids::tests::rejected_reserve_all_leaves_all_counters_unchanged and
// image::decode_tests::corrupt_id_counts_do_not_poison_global_counters.
// 2026-12-12 gemini: Reopened in 2026-12-12 review: [high/bug] The `ti-35` fix is
// incomplete: `IdSpans::valid` and `IdSpans::valid_for_image` admit narrow 1-element
// spans right at `MAX_EXTENT_OFFSET` (`reserved`) and `MINT_BASE + MAX_EXTENT_OFFSET`
// (`minted`), and `ImageDecoder::new` calls `ids::reserve_all` before decoding the image
// body with no rollback on failure. A single corrupt image with a 1-element span at
// `MAX_EXTENT_OFFSET` lifts global `NEXT` to `MINT_BASE + MAX_EXTENT_OFFSET` or
// `RESERVED` past `MAX_EXTENT_OFFSET` (since `reserve_all` checks `*end <= MINT_BASE`
// rather than `MAX_EXTENT_OFFSET`) before body decode fails, causing every image
// subsequently written by that process (including immediate cold-compile fallback
// images) to exceed `MAX_EXTENT_OFFSET` and fail `IdSpans::valid` with
// `PackError::InvalidFormat` permanently. Defer lifting global `NEXT` until image decode
// succeeds, roll back or avoid untrusted `RESERVED` jumps before body decode, and keep
// `reserve_all`'s ceiling strictly consistent with `IdSpans::valid`; probe:
// design/review-2026-12-12/repro/c-image-id-counter-poison.py
// 2026-12-13 gemini: Added Reservation<N> commit/rollback, MAX_EXTENT_OFFSET ceiling,
// jump-free start_for, and deferred minted fetch_max in graphix-types/src/ids.rs +
// ImageDecoder::commit/Drop in image/mod.rs and registration.rs. Pin: graphix-types
// ids::tests::uncommitted_reservation_rolls_back_and_commit_advances_minted.
/// A pending reservation of blocks below [`MINT_BASE`] across `N` id
/// domains: [`Self::commit`] advances each domain's `minted` counter once
/// decoding succeeds, and [`Self::rollback`] reverses unclaimed `reserved`
/// bumps if decoding fails before commit.
pub(crate) struct Reservation<const N: usize> {
    pub(crate) relocs: [IdRelocation; N],
    claimed: [Option<(u64, u64)>; N],
    minted_extents: [u64; N],
}

impl<const N: usize> Reservation<N> {
    pub(crate) fn commit(
        &mut self,
        domains: [(&std::sync::atomic::AtomicU64, &std::sync::atomic::AtomicU64); N],
    ) {
        use std::sync::atomic::Ordering::Relaxed;
        self.claimed = [None; N];
        for i in 0..N {
            let extent = std::mem::take(&mut self.minted_extents[i]);
            if extent > 0 {
                domains[i].1.fetch_max(extent, Relaxed);
            }
        }
    }

    pub(crate) fn rollback(
        &mut self,
        domains: [(&std::sync::atomic::AtomicU64, &std::sync::atomic::AtomicU64); N],
    ) {
        use std::sync::atomic::Ordering::Relaxed;
        self.minted_extents = [0; N];
        for i in (0..N).rev() {
            if let Some((prev, new_end)) = self.claimed[i].take() {
                let _ = domains[i].0.compare_exchange(new_end, prev, Relaxed, Relaxed);
            }
        }
    }
}

/// Validate and reserve below [`MAX_EXTENT_OFFSET`] a block for every domain in
/// `domains`, disjoint from every reserved id each holds. Does not advance
/// `minted` until [`Reservation::commit`] runs after the image body decodes
/// cleanly; dropping without committing rolls back `reserved`. Every domain's
/// bounds and `reserved` headroom are verified before any global atomic is
/// mutated; `None` when any domain is invalid or lacks headroom.
pub(crate) fn reserve_all<const N: usize>(
    domains: [(&std::sync::atomic::AtomicU64, &std::sync::atomic::AtomicU64, IdSpans); N],
    image_len: usize,
) -> Option<Reservation<N>> {
    use std::sync::atomic::Ordering::Relaxed;

    for (_, _, spans) in &domains {
        if !spans.valid_for_image(image_len) {
            return None;
        }
    }

    let start_for = |c: u64, spans: IdSpans, len: u64| -> u64 {
        if c.checked_add(len).is_some_and(|end| end <= spans.reserved.floor) {
            c
        } else {
            c.max(spans.reserved.extent)
        }
    };

    for (reserved, _, spans) in &domains {
        let len = spans.len();
        if len > 0 {
            let start = start_for(reserved.load(Relaxed), *spans, len);
            if start.checked_add(len).is_none_or(|end| end > MAX_EXTENT_OFFSET) {
                return None;
            }
        }
    }

    let mut claimed: [Option<(u64, u64)>; N] = [None; N];
    let mut relocs = [IdRelocation::Decode { start: 0, spans: IdSpans::default() }; N];
    let mut minted_extents = [0u64; N];
    for i in 0..N {
        let (reserved, _, spans) = domains[i];
        minted_extents[i] = spans.minted.extent;
        let len = spans.len();
        if len == 0 {
            relocs[i] = IdRelocation::Decode { start: 0, spans };
            continue;
        }
        match reserved.try_update(Relaxed, Relaxed, |c| {
            start_for(c, spans, len)
                .checked_add(len)
                .filter(|end| *end <= MAX_EXTENT_OFFSET)
        }) {
            Ok(prev) => {
                let s = start_for(prev, spans, len);
                claimed[i] = Some((prev, s + len));
                relocs[i] = IdRelocation::Decode { start: s, spans };
            }
            Err(_) => {
                for j in (0..i).rev() {
                    if let Some((prev, new_end)) = claimed[j] {
                        let _ = domains[j]
                            .0
                            .compare_exchange(new_end, prev, Relaxed, Relaxed);
                    }
                }
                return None;
            }
        }
    }

    Some(Reservation { relocs, claimed, minted_extents })
}

/// An id as written: its region in the low bit, then its offset in the
/// region, so a minted id costs a varint of its offset from
/// [`MINT_BASE`].
pub(crate) fn to_wire(raw: u64) -> u64 {
    match raw.checked_sub(MINT_BASE) {
        Some(offset) => (offset << 1) | 1,
        None => raw << 1,
    }
}

pub(crate) fn from_wire(wire: u64) -> Option<u64> {
    match wire & 1 {
        1 => MINT_BASE.checked_add(wire >> 1),
        _ => Some(wire >> 1),
    }
}

thread_local! {
    /// Whether an image session's relocations are installed on this
    /// thread: then every [`image_id!`] type must have one.
    static IN_SESSION: std::cell::Cell<bool> = const { std::cell::Cell::new(false) };
}

/// Mark whether an image session's relocations are installed on this
/// thread, returning the previous mark.
pub(crate) fn set_in_session(on: bool) -> bool {
    IN_SESSION.with(|s| s.replace(on))
}

/// Whether an image session is encoding or decoding on this thread.
pub(crate) fn in_session() -> bool {
    IN_SESSION.with(|s| s.get())
}

/// An [`image_id!`] type with no relocation under an image session is
/// missing from the session's domains: written or read raw, its ids would
/// collide with the reader's.
pub(crate) fn unrelocated(slot: Option<IdRelocation>) -> bool {
    slot.is_none() && IN_SESSION.with(|s| s.get())
}

/// How an [`image_id!`] type is written while an image is encoded or
/// decoded on this thread; `None` (the default) writes the id as is.
#[derive(Debug, Clone, Copy)]
pub(crate) enum IdRelocation {
    /// The spans of the ids written so far.
    Encode(IdSpans),
    /// A written id in `spans` goes into the block at `start`
    /// ([`IdSpans::relocate`]); any other is refused.
    Decode { start: u64, spans: IdSpans },
}

macro_rules! image_id {
    ($name:ident) => {
        #[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
        pub struct $name(u64);

        /// One mixed write (`ids::mix`), so `nohash` maps take it as is.
        impl std::hash::Hash for $name {
            fn hash<H: std::hash::Hasher>(&self, h: &mut H) {
                h.write_u64($crate::ids::mix(self.0))
            }
        }

        impl nohash::IsEnabled for $name {}

        impl $name {
            fn counter() -> &'static std::sync::atomic::AtomicU64 {
                static NEXT: std::sync::atomic::AtomicU64 =
                    std::sync::atomic::AtomicU64::new($crate::ids::MINT_BASE);
                &NEXT
            }

            fn reserved() -> &'static std::sync::atomic::AtomicU64 {
                static NEXT: std::sync::atomic::AtomicU64 =
                    std::sync::atomic::AtomicU64::new(0);
                &NEXT
            }

            pub fn new() -> Self {
                $name(Self::counter().fetch_add(1, std::sync::atomic::Ordering::Relaxed))
            }

            /// The `(reserved, minted)` global counters for batch reservation
            /// in [`crate::ids::reserve_all`].
            pub(crate) fn counters() -> (
                &'static std::sync::atomic::AtomicU64,
                &'static std::sync::atomic::AtomicU64,
            ) {
                (Self::reserved(), Self::counter())
            }

            pub fn inner(&self) -> u64 {
                self.0
            }

            /// Reconstruct an id `new()` minted from its raw value. It
            /// round-trips only within the compile that holds it (a
            /// synthesized `#bind::N` path read back in the same compile),
            /// never through bytes an image keeps: only `Pack` relocates.
            pub fn from_inner(i: u64) -> Self {
                $name(i)
            }

            fn relocation_slot() -> &'static std::thread::LocalKey<
                std::cell::Cell<Option<$crate::ids::IdRelocation>>,
            > {
                thread_local! {
                    static RELOCATION: std::cell::Cell<
                        Option<$crate::ids::IdRelocation>,
                    > = const { std::cell::Cell::new(None) };
                }
                &RELOCATION
            }

            /// Install `r` as this id type's relocation on this thread
            /// and return the previous one.
            pub(crate) fn set_relocation(
                r: Option<$crate::ids::IdRelocation>,
            ) -> Option<$crate::ids::IdRelocation> {
                Self::relocation_slot().replace(r)
            }

            /// The id as written; an encode relocation counts it toward
            /// its region's span.
            fn wire(&self) -> u64 {
                let slot = Self::relocation_slot();
                if let Some($crate::ids::IdRelocation::Encode(mut spans)) = slot.get() {
                    spans.count(self.0);
                    slot.set(Some($crate::ids::IdRelocation::Encode(spans)));
                }
                $crate::ids::to_wire(self.0)
            }
        }

        impl netidx_core::pack::Pack for $name {
            fn encoded_len(&self) -> usize {
                netidx_core::pack::varint_len(self.wire())
            }

            fn encode(
                &self,
                buf: &mut impl bytes::BufMut,
            ) -> std::result::Result<(), netidx_core::pack::PackError> {
                if $crate::ids::unrelocated(Self::relocation_slot().get()) {
                    return Err(netidx_core::pack::PackError::InvalidFormat);
                }
                Ok(netidx_core::pack::encode_varint(self.wire(), buf))
            }

            fn decode(
                buf: &mut impl bytes::Buf,
            ) -> std::result::Result<Self, netidx_core::pack::PackError> {
                let raw = $crate::ids::from_wire(netidx_core::pack::decode_varint(buf)?)
                    .ok_or(netidx_core::pack::PackError::InvalidFormat)?;
                match Self::relocation_slot().get() {
                    Some($crate::ids::IdRelocation::Decode { start, spans }) => spans
                        .relocate(start, raw)
                        .map(Self)
                        .ok_or(netidx_core::pack::PackError::InvalidFormat),
                    slot if $crate::ids::unrelocated(slot) => {
                        Err(netidx_core::pack::PackError::InvalidFormat)
                    }
                    _ => Ok(Self(raw)),
                }
            }
        }
    };
}

#[cfg(test)]
mod tests {
    use netidx_core::pack::Pack;
    use stray::Stray;

    /// An id type no session lists; only what the test calls is used.
    #[allow(dead_code)]
    mod stray {
        image_id!(Stray);
    }

    /// An id type no session relocates is refused under one, never
    /// written or read raw.
    #[test]
    fn an_unrelocated_id_refuses_under_a_session() {
        let id = Stray::new();
        let mut buf = bytes::BytesMut::new();
        id.encode(&mut buf).unwrap();
        let prev = super::set_in_session(true);
        assert!(id.encode(&mut bytes::BytesMut::new()).is_err());
        assert!(Stray::decode(&mut &buf[..]).is_err());
        super::set_in_session(prev);
        assert_eq!(Stray::decode(&mut &buf[..]).unwrap(), id);
    }

    /// Heap addresses share their high bits and their aligned low bits:
    /// an address key's hash spreads them over both the 7 top tag bits
    /// and the low bucket-index bits.
    #[test]
    fn address_keys_spread_over_the_tag() {
        use std::hash::BuildHasher;
        let build = std::hash::BuildHasherDefault::<super::AddrHasher>::default();
        let hashes: Vec<u64> =
            (0..1024usize).map(|i| build.hash_one(0x5555_5555_0000 + i * 48)).collect();
        let tags: std::collections::HashSet<u64> =
            hashes.iter().map(|h| h >> 57).collect();
        assert!(tags.len() > 100, "{} tags", tags.len());
        let buckets: std::collections::HashSet<u64> =
            hashes.iter().map(|h| h & 1023).collect();
        assert!(buckets.len() > 500, "{} buckets", buckets.len());
    }

    #[test]
    fn rejected_reserve_all_leaves_all_counters_unchanged() {
        use super::{
            IdSpan, IdSpans, MAX_EXTENT_OFFSET, MINT_BASE, MINT_LIMIT, reserve_all,
        };
        use std::sync::atomic::{AtomicU64, Ordering::Relaxed};

        let good = IdSpans {
            reserved: IdSpan { floor: 0, extent: 10 },
            minted: IdSpan { floor: MINT_BASE, extent: MINT_BASE + 10 },
        };
        let cases: [(&str, IdSpans, u64, usize); 6] = [
            (
                "minted at MINT_LIMIT",
                IdSpans {
                    minted: IdSpan { floor: MINT_LIMIT - 1, extent: MINT_LIMIT },
                    ..IdSpans::default()
                },
                0,
                1024,
            ),
            (
                "reserved at MINT_BASE - 1",
                IdSpans {
                    reserved: IdSpan { floor: MINT_BASE - 2, extent: MINT_BASE - 1 },
                    ..IdSpans::default()
                },
                0,
                1024,
            ),
            (
                "reserved past MAX_EXTENT_OFFSET",
                IdSpans {
                    reserved: IdSpan {
                        floor: MAX_EXTENT_OFFSET,
                        extent: MAX_EXTENT_OFFSET + 1,
                    },
                    ..IdSpans::default()
                },
                0,
                1024,
            ),
            (
                "span too large for image.len()",
                IdSpans {
                    reserved: IdSpan { floor: 0, extent: 1 << 30 },
                    ..IdSpans::default()
                },
                0,
                64,
            ),
            (
                "inverted span floor > extent",
                IdSpans {
                    reserved: IdSpan { floor: 50, extent: 10 },
                    ..IdSpans::default()
                },
                0,
                1024,
            ),
            ("later domain lacks reserved headroom", good, MINT_BASE - 5, 1024),
        ];

        for (label, bad_last, last_reserved_init, image_len) in cases {
            let reserved = [
                AtomicU64::new(3),
                AtomicU64::new(7),
                AtomicU64::new(11),
                AtomicU64::new(13),
                AtomicU64::new(last_reserved_init),
            ];
            let minted = [
                AtomicU64::new(MINT_BASE + 1),
                AtomicU64::new(MINT_BASE + 2),
                AtomicU64::new(MINT_BASE + 3),
                AtomicU64::new(MINT_BASE + 4),
                AtomicU64::new(MINT_BASE + 5),
            ];
            let domains = [
                (&reserved[0], &minted[0], good),
                (&reserved[1], &minted[1], good),
                (&reserved[2], &minted[2], good),
                (&reserved[3], &minted[3], good),
                (&reserved[4], &minted[4], bad_last),
            ];
            assert!(reserve_all(domains, image_len).is_none(), "{label}");
            assert_eq!(reserved[0].load(Relaxed), 3, "{label}: domain 0 reserved");
            assert_eq!(reserved[1].load(Relaxed), 7, "{label}: domain 1 reserved");
            assert_eq!(reserved[2].load(Relaxed), 11, "{label}: domain 2 reserved");
            assert_eq!(reserved[3].load(Relaxed), 13, "{label}: domain 3 reserved");
            assert_eq!(
                reserved[4].load(Relaxed),
                last_reserved_init,
                "{label}: domain 4 reserved"
            );
            for i in 0..5 {
                assert_eq!(
                    minted[i].load(Relaxed),
                    MINT_BASE + 1 + i as u64,
                    "{label}: domain {i} minted"
                );
            }
        }
    }

    #[test]
    fn uncommitted_reservation_rolls_back_and_commit_advances_minted() {
        use super::{IdSpan, IdSpans, MINT_BASE, reserve_all};
        use std::sync::atomic::{AtomicU64, Ordering::Relaxed};

        let reserved = AtomicU64::new(10);
        let minted = AtomicU64::new(MINT_BASE + 5);
        let spans = IdSpans {
            reserved: IdSpan { floor: 0, extent: 4 },
            minted: IdSpan { floor: MINT_BASE + 100, extent: MINT_BASE + 108 },
        };

        // Rolling back restores `reserved` and never advances `minted`.
        {
            let mut res = reserve_all([(&reserved, &minted, spans)], 1024).unwrap();
            assert_eq!(reserved.load(Relaxed), 22);
            assert_eq!(minted.load(Relaxed), MINT_BASE + 5);
            res.rollback([(&reserved, &minted)]);
        }
        assert_eq!(reserved.load(Relaxed), 10);
        assert_eq!(minted.load(Relaxed), MINT_BASE + 5);

        // Committing keeps `reserved` and advances `minted` monotonically.
        let mut res = reserve_all([(&reserved, &minted, spans)], 1024).unwrap();
        res.commit([(&reserved, &minted)]);
        assert_eq!(reserved.load(Relaxed), 22);
        assert_eq!(minted.load(Relaxed), MINT_BASE + 108);
    }
}
