use super::*;
use crate::image::{
    DecodeImage, EncodeImage, ImageBuf, ImageDecoder, ImageEncoder, Packed,
};
use compact_str::CompactString;

type M = Map<i64, i64>;

fn forest() -> Vec<M> {
    let m0: M = (0..2000).map(|i| (i, i * 3)).collect();
    let (m1, _) = m0.insert(1000, -1);
    let (m2, _) = m1.insert(-5, 5);
    vec![m0, m1, m2]
}

/// Encode `items` under one session, asserting each one's measured
/// length is exactly what it wrote.
fn encode_exact<T: Pack>(items: &[T], enc: &mut ImageEncoder) -> Packed {
    let buf = EncodeImage::with(enc, || {
        let mut buf = ImageBuf::with_capacity(0);
        for i in items {
            let len = i.encoded_len();
            let before = buf.len();
            i.encode(&mut buf).unwrap();
            assert_eq!(buf.len() - before, len, "encoded_len is exact");
        }
        buf
    });
    Packed::new(enc, buf)
}

fn encode_all(maps: &[M], enc: &mut ImageEncoder) -> Packed {
    let shared: Vec<_> = maps.iter().map(|m| SharedMap(m.clone())).collect();
    encode_exact(&shared, enc)
}

fn decode_all(packed: &Packed, n: usize, dec: &mut ImageDecoder) -> Vec<M> {
    DecodeImage::with(dec, || {
        let mut buf = packed.body();
        let out: Vec<M> =
            (0..n).map(|_| SharedMap::<i64, i64>::decode(&mut buf).unwrap().0).collect();
        assert!(buf.is_empty());
        out
    })
}

fn walk(n: Option<NodeRef<'_, i64, i64>>, ids: &mut std::collections::HashSet<usize>) {
    if let Some(n) = n
        && ids.insert(n.identity())
        && let Contents::Inner(slots) = n.contents()
    {
        for slot in slots {
            if let SlotRef::Node(c) = slot {
                walk(Some(c), ids)
            }
        }
    }
}

#[test]
fn round_trip_shares_nodes() {
    let maps = forest();
    let mut enc = ImageEncoder::new();
    let packed = encode_all(&maps, &mut enc);
    let mut dec = packed.decoder(&enc);
    let decoded = decode_all(&packed, maps.len(), &mut dec);
    for (m, d) in maps.iter().zip(&decoded) {
        assert_eq!(m, d);
    }
    let mut again = ImageEncoder::new();
    let packed2 = encode_all(&decoded, &mut again);
    assert_eq!(packed.image, packed2.image);
    let distinct: std::collections::HashSet<usize> = {
        let mut ids = std::collections::HashSet::new();
        for m in &decoded {
            walk(m.root(), &mut ids);
        }
        ids
    };
    assert_eq!(packed.definitions(), distinct.len());
    let m0_nodes = {
        let mut ids = std::collections::HashSet::new();
        walk(maps[0].root(), &mut ids);
        ids.len()
    };
    assert!(distinct.len() < 2 * m0_nodes, "two one-key updates share the tree");
    let (d3, prev) = decoded[2].insert(1000, 9);
    assert_eq!(prev, Some(-1));
    assert_eq!(d3.get(&1000), Some(&9));
    assert_eq!(decoded[1].get(&1000), Some(&-1));
}

/// A length pass over the forest plans every node once; the encode
/// pass writes exactly what was measured.
#[test]
fn length_is_exact() {
    let maps = forest();
    let mut enc = ImageEncoder::new();
    let shared: Vec<_> = maps.iter().map(|m| SharedMap(m.clone())).collect();
    let lens: Vec<usize> =
        EncodeImage::with(&mut enc, || shared.iter().map(|s| s.encoded_len()).collect());
    EncodeImage::with(&mut enc, || {
        let mut buf = ImageBuf::with_capacity(0);
        for (s, len) in shared.iter().zip(&lens) {
            assert_eq!(s.encoded_len(), *len);
            let before = buf.len();
            s.encode(&mut buf).unwrap();
            assert_eq!(buf.len() - before, *len);
        }
    });
}

/// Two values sharing one inner map measure as a definition and a
/// reference, and write the same.
#[test]
fn shared_inner_map_is_exact() {
    let mut inner = Map::new();
    inner.insert_cow(1_u64, 2_u64);
    let inner = SharedMap(inner);
    let mut outer = Map::new();
    outer.insert_cow(1_u64, inner.clone());
    outer.insert_cow(2_u64, inner);
    let outer = SharedMap(outer);
    let mut enc = ImageEncoder::new();
    let packed = encode_exact(&[outer.clone()], &mut enc);
    let mut dec = packed.decoder(&enc);
    DecodeImage::with(&mut dec, || {
        let d =
            SharedMap::<u64, SharedMap<u64, u64>>::decode(&mut packed.body()).unwrap();
        assert_eq!(d, outer);
        let a = d.0.get(&1).unwrap().0.root().unwrap().identity();
        let b = d.0.get(&2).unwrap().0.root().unwrap().identity();
        assert_eq!(a, b);
    });
}

/// A node whose keys do not hash to its place (a corrupt image, or
/// another hasher) fails the read rather than building a map whose
/// lookups are wrong.
#[test]
fn misplaced_keys_are_refused() {
    let maps = forest();
    let mut enc = ImageEncoder::new();
    let packed = encode_all(&maps[..1], &mut enc);
    let mut dec = packed.decoder(&enc);
    DecodeImage::with(&mut dec, || {
        let mut buf = packed.body();
        let negated = map_decode::<i64, i64>(&mut buf, &mut |b| {
            Ok((-i64::decode(b)?, i64::decode(b)?))
        });
        assert!(negated.is_err());
    });
}

/// Outside a session a map decodes as nothing.
#[test]
fn decode_needs_a_session() {
    let mut m = Map::new();
    m.insert_cow(1_u64, 2_u64);
    let mut enc = ImageEncoder::new();
    let packed = encode_exact(&[SharedMap(m)], &mut enc);
    assert!(SharedMap::<u64, u64>::decode(&mut packed.body()).is_err());
}

/// A map decoded on its own resolves the nodes it shares from
/// their offsets, in any order and under any later session.
#[test]
fn later_decode_resolves_by_offset() {
    let maps = forest();
    let mut enc = ImageEncoder::new();
    let packed = encode_all(&maps, &mut enc);
    let first_len = {
        let mut e = ImageEncoder::new();
        EncodeImage::with(&mut e, || SharedMap(maps[0].clone()).encoded_len())
    };
    let mut dec = packed.decoder(&enc);
    let mut buf = &packed.body()[first_len..];
    let rest = {
        DecodeImage::with(&mut dec, || {
            let a = SharedMap::<i64, i64>::decode(&mut buf).unwrap().0;
            let b = SharedMap::<i64, i64>::decode(&mut buf).unwrap().0;
            [a, b]
        })
    };
    assert_eq!(rest[0], maps[1]);
    assert_eq!(rest[1], maps[2]);
    let first = {
        DecodeImage::with(&mut dec, || {
            SharedMap::<i64, i64>::decode(&mut packed.body()).unwrap().0
        })
    };
    assert_eq!(first, maps[0]);
    // the trees decoded out of order still share their nodes
    assert_eq!(
        first.root().unwrap().identity() == rest[0].root().unwrap().identity(),
        maps[0].root().unwrap().identity() == maps[1].root().unwrap().identity()
    );
}

#[test]
fn nested_maps_and_sets_share_at_both_levels() {
    type Inner = Map<CompactString, i64>;
    let inner: Inner =
        (0..300).map(|i| (CompactString::from(format!("k{i}")), i)).collect();
    let (inner2, _) = inner.insert(CompactString::from("k7"), -7);
    let outer: Map<i64, SharedMap<CompactString, i64>> = [
        (1, SharedMap(inner.clone())),
        (2, SharedMap(inner2.clone())),
        (3, SharedMap(inner)),
    ]
    .into_iter()
    .collect();
    let set: Set<i64> = (0..500).collect();
    let (set2, _) = set.insert(-1);
    let mut enc = ImageEncoder::new();
    let buf = EncodeImage::with(&mut enc, || {
        let o = SharedMap(outer.clone());
        let s1 = SharedSet(set.clone());
        let s2 = SharedSet(set2.clone());
        let len = o.encoded_len() + s1.encoded_len() + s2.encoded_len();
        let mut buf = ImageBuf::with_capacity(0);
        o.encode(&mut buf).unwrap();
        s1.encode(&mut buf).unwrap();
        s2.encode(&mut buf).unwrap();
        assert_eq!(buf.len(), len);
        buf
    });
    let packed = Packed::new(&mut enc, buf);
    let mut dec = packed.decoder(&enc);
    DecodeImage::with(&mut dec, || {
        let mut b = packed.body();
        let o =
            SharedMap::<i64, SharedMap<CompactString, i64>>::decode(&mut b).unwrap().0;
        let s1 = SharedSet::<i64>::decode(&mut b).unwrap().0;
        let s2 = SharedSet::<i64>::decode(&mut b).unwrap().0;
        assert!(b.is_empty());
        assert_eq!(o, outer);
        assert_eq!(s1, set);
        assert_eq!(s2, set2);
        // the two inner maps under keys 1 and 3 are one tree
        let a = o.get(&1).unwrap().0.root().unwrap().identity();
        let c = o.get(&3).unwrap().0.root().unwrap().identity();
        assert_eq!(a, c);
    });
}

#[test]
fn each_unshared_visits_every_unshared_change() {
    use crate::BindId;
    let mut seed = 0x5eed_cafe_1234_5678u64;
    let mut below = move |n: usize| {
        seed ^= seed << 13;
        seed ^= seed >> 7;
        seed ^= seed << 17;
        (seed % n as u64) as usize
    };
    for n in [16, 64, 4096] {
        let keys: Vec<BindId> = (0..n).map(|_| BindId::new()).collect();
        let mut base: Map<BindId, BindId> = Map::default();
        for k in keys.iter() {
            base.insert_cow(*k, BindId::new());
        }
        for _ in 0..20 {
            let [mut first, mut second] = [base.clone(), base.clone()];
            let mut changes = 0;
            for map in [&mut first, &mut second] {
                for _ in 0..=below(6) {
                    changes += 1;
                    match below(3) {
                        0 => drop(map.remove_cow(&keys[below(n)])),
                        1 => drop(map.insert_cow(BindId::new(), BindId::new())),
                        _ => drop(map.insert_cow(keys[below(n)], BindId::new())),
                    }
                }
            }
            for (of, with) in [(&first, &second), (&second, &first), (&base, &first)] {
                let mut seen: Vec<(BindId, BindId)> = vec![];
                each_unshared(of, with, |k, v| seen.push((*k, *v)));
                for (k, v) in of.iter() {
                    if with.get(k) != Some(v) {
                        assert!(seen.contains(&(*k, *v)), "{k:?} missed");
                    }
                }
                assert!(seen.len() <= (changes * 64).min(of.len()));
            }
        }
        let rebuilt: Map<BindId, BindId> = base.iter().map(|(k, v)| (*k, *v)).collect();
        for (of, with) in [(&rebuilt, &base), (&base, &base.clone())] {
            each_unshared(of, with, |k, _| panic!("{k:?} named"));
        }
    }
}

#[test]
fn crafted_deep_or_mismatched_depth_map_nodes_are_rejected() {
    use crate::image::{DEF, IdCounts, REF};
    use bytes::{BufMut, BytesMut};

    // 1) Inline DEF chain: 20k repeated inner nodes at depth 0.
    let mut inline = BytesMut::with_capacity(1 + 20_000 * 5);
    true.encode(&mut inline).unwrap();
    for _ in 0..20_000 {
        inline.put_u8(DEF);
        0u8.encode(&mut inline).unwrap();
        false.encode(&mut inline).unwrap();
        encode_varint(1, &mut inline);
        true.encode(&mut inline).unwrap();
    }
    let inline = inline.freeze();
    let mut dec =
        ImageDecoder::new(IdCounts::default(), inline.clone(), Vec::new()).unwrap();
    DecodeImage::with(&mut dec, || {
        let mut b = &inline[..];
        assert!(matches!(
            SharedMap::<i64, i64>::decode(&mut b),
            Err(PackError::InvalidFormat)
        ));
    });

    // 2) Distinct-ordinal REF chain with mismatched depth (all depth=0):
    //    must fail at child 1 (`depth 0 != expected_depth 1`) before walking further.
    let run_ref_chain = |depths: &[u8]| {
        let mut img = BytesMut::new();
        let mut offsets = Vec::with_capacity(depths.len());
        for (i, &d) in depths.iter().enumerate() {
            let at = img.len() as u64;
            img.put_u8(DEF);
            d.encode(&mut img).unwrap();
            false.encode(&mut img).unwrap();
            encode_varint(1, &mut img);
            true.encode(&mut img).unwrap();
            img.put_u8(REF);
            encode_varint((i + 1) as u64, &mut img);
            offsets.push((at, img.len() as u64 - at));
        }
        let body_at = img.len();
        true.encode(&mut img).unwrap();
        img.put_u8(REF);
        encode_varint(0, &mut img);
        let img = img.freeze();
        let mut dec =
            ImageDecoder::new(IdCounts::default(), img.clone(), offsets).unwrap();
        DecodeImage::with(&mut dec, || {
            let mut b = &img[body_at..];
            SharedMap::<i64, i64>::decode(&mut b)
        })
    };

    assert!(matches!(run_ref_chain(&[0; 20]), Err(PackError::InvalidFormat)));
    // 3) Distinct-ordinal REF chain incrementing 0..=14 with `!leaf`:
    //    must fail at depth == MAX_TREE_DEPTH (13) before recursing to 14.
    let inc: Vec<u8> = (0..=14).collect();
    assert!(matches!(run_ref_chain(&inc), Err(PackError::InvalidFormat)));
    // 4) Non-zero root depth rejected before recursing.
    assert!(matches!(run_ref_chain(&[1, 2]), Err(PackError::InvalidFormat)));
}
