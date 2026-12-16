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
    let tags: std::collections::HashSet<u64> = hashes.iter().map(|h| h >> 57).collect();
    assert!(tags.len() > 100, "{} tags", tags.len());
    let buckets: std::collections::HashSet<u64> =
        hashes.iter().map(|h| h & 1023).collect();
    assert!(buckets.len() > 500, "{} buckets", buckets.len());
}

#[test]
fn rejected_reserve_all_leaves_all_counters_unchanged() {
    use super::{IdSpan, IdSpans, MAX_EXTENT_OFFSET, MINT_BASE, MINT_LIMIT, reserve_all};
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
            IdSpans { reserved: IdSpan { floor: 50, extent: 10 }, ..IdSpans::default() },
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
