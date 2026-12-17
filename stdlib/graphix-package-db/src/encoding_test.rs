use super::*;

fn key(v: &Value) -> Vec<u8> {
    encode_key(None, v).unwrap().to_vec()
}

fn typed(v: &Value) -> Vec<u8> {
    encode_key(Some(Typ::get(v)), v).unwrap().to_vec()
}

fn values() -> Vec<Value> {
    let dec = |s: &str| Value::Decimal(Arc::new(s.parse().unwrap()));
    let dt = |s: i64, n: u32| {
        Value::DateTime(Arc::new(DateTime::from_timestamp(s, n).unwrap()))
    };
    vec![
        Value::I64(-5),
        Value::I64(0),
        Value::I64(7),
        Value::F64(f64::NAN),
        Value::F64(f64::NEG_INFINITY),
        Value::F64(-3.0),
        Value::F64(-1.0),
        Value::F64(0.0),
        Value::F64(0.5),
        Value::F64(2.0),
        Value::F64(f64::INFINITY),
        Value::F32(-2.5),
        Value::F32(1.5),
        Value::Bool(false),
        Value::Bool(true),
        Value::Null,
        dec("-12.5"),
        dec("-1.25"),
        dec("-0.1"),
        dec("0"),
        dec("0.001"),
        dec("0.1"),
        dec("0.12"),
        dec("1"),
        dec("10"),
        dec("12.5"),
        dt(-100, 5),
        dt(-100, 7),
        dt(0, 0),
        dt(1_000_000, 0),
        Value::String(ArcStr::from("")),
        Value::String(ArcStr::from("a")),
        Value::String(ArcStr::from("a\0")),
        Value::String(ArcStr::from("ab")),
        Value::String(ArcStr::from("b")),
        Value::Array(ValArray::from([])),
        Value::Array(ValArray::from([Value::I64(-1)])),
        Value::Array(ValArray::from([Value::I64(-1), Value::String("x".into())])),
        Value::Array(ValArray::from([Value::I64(2)])),
        Value::Array(ValArray::from([Value::String("ab".into())])),
        Value::Array(ValArray::from([Value::String("b".into())])),
        map(&[]),
        map(&[(0, "x"), (1, "a")]),
        map(&[(1, "a")]),
        map(&[(1, "a"), (2, "b")]),
        map(&[(1, "b")]),
        rep::tuple([Value::I64(0), Value::I64(9)]),
        rep::tuple([Value::I64(1), Value::I64(2)]),
        rep::tuple([Value::I64(1), Value::I64(2), Value::I64(0)]),
        rep::structure([("a".into(), Value::I64(0)), ("b".into(), "y".into())]),
        rep::structure([("a".into(), Value::I64(1)), ("b".into(), "x".into())]),
        rep::structure([("a".into(), dec("1.5")), ("b".into(), "x".into())]),
        rep::structure([("a".into(), Value::Null), ("b".into(), "x".into())]),
        variant("A", []),
        variant("A", [Value::I64(1)]),
        variant("A", [Value::I64(3)]),
        variant("AB", []),
        variant("B", []),
        variant("B", [Value::I64(1)]),
        list::nil(),
        list::from_iter([Value::I64(0), Value::I64(5)]),
        list::from_iter([Value::I64(1)]),
        list::from_iter([Value::I64(1), Value::I64(2)]),
        list::from_iter([Value::I64(1), list::from_iter([variant("A", [])])]),
    ]
}

fn variant<const N: usize>(tag: &'static str, payload: [Value; N]) -> Value {
    rep::make_variant(tag.into(), payload)
}

fn map(kvs: &[(i64, &str)]) -> Value {
    Value::Map(netidx_value::Map::from_iter(
        kvs.iter().map(|(k, v)| (Value::I64(*k), Value::String(ArcStr::from(*v)))),
    ))
}

#[test]
fn prefixes_match_only_complete_outer_parts() {
    let bytes = |b: &'static [u8]| Value::Bytes(bytes::Bytes::from_static(b).into());
    let array = |s: &'static str| Value::Array([Value::from(s)].into());
    for (prefix, key, other) in [
        (Value::from("a\0"), Value::from("a\0b"), Value::from("ab")),
        (bytes(b"a\0"), bytes(b"a\0b"), bytes(b"ab")),
        (
            array("a"),
            Value::Array([Value::from("a"), Value::from("b")].into()),
            array("ab"),
        ),
        (map(&[(1, "a")]), map(&[(1, "a"), (2, "b")]), map(&[(1, "ab")])),
        (Value::I64(1), Value::I64(1), Value::I64(2)),
        (variant("A", []), variant("A", []), variant("AB", [])),
        (variant("A", []), variant("A", []), variant("A", [Value::I64(1)])),
        (
            rep::tuple([Value::I64(1), Value::I64(2)]),
            rep::tuple([Value::I64(1), Value::I64(2)]),
            rep::tuple([Value::I64(1), Value::I64(2), Value::I64(3)]),
        ),
        (
            list::from_iter([Value::I64(1)]),
            list::from_iter([Value::I64(1), Value::I64(2)]),
            list::from_iter([Value::I64(2)]),
        ),
    ] {
        for typ in [None, Some(Typ::get(&key))] {
            let prefix = encode_prefix(typ, &prefix).unwrap();
            assert!(encode_key(typ, &key).unwrap().starts_with(&prefix));
            assert!(!encode_key(typ, &other).unwrap().starts_with(&prefix));
        }
    }
}

/// Keys sort as the language orders their values (`Value::cmp`), for
/// every pair one `Ordered` key type can hold (skipping pairs of two
/// different numeric types, which `Ordered` refuses).
#[test]
fn key_bytes_sort_as_values() {
    let vs = values();
    let is_num = |v: &Value| Typ::get(v).is_number();
    let has_mixed_nums = |a: &Value, b: &Value| {
        let mut stack = vec![(a, b)];
        while let Some((x, y)) = stack.pop() {
            if is_num(x) && is_num(y) && Typ::get(x) != Typ::get(y) {
                return true;
            }
            if let (Value::Array(ax), Value::Array(ay)) = (x, y) {
                for (ex, ey) in ax.iter().zip(ay.iter()) {
                    if ex != ey {
                        stack.push((ex, ey));
                        break;
                    }
                }
            }
        }
        false
    };
    for a in &vs {
        for b in &vs {
            if has_mixed_nums(a, b) {
                continue;
            }
            assert_eq!(a.cmp(b), key(a).cmp(&key(b)), "{a} vs {b}");
            if Typ::get(a) == Typ::get(b) {
                assert_eq!(a.cmp(b), typed(a).cmp(&typed(b)), "typed {a} vs {b}");
            }
        }
    }
}

#[test]
fn tag_order_roundtrips_every_typ() {
    for (i, &t) in TAG_ORDER.iter().enumerate() {
        assert_eq!(tag(t) as usize, i, "{t:?}");
    }
}

#[test]
fn encode_value_enforces_max_data_depth() {
    let mk_nested = |n: usize| {
        let mut v = Value::Array(ValArray::from([]));
        for _ in 0..n {
            v = Value::Array(ValArray::from([v]));
        }
        v
    };
    assert!(encode_value(&mk_nested(MAX_VALUE_DEPTH - 1)).is_ok());
    assert!(encode_value(&mk_nested(MAX_VALUE_DEPTH)).is_err());

    // A native list's spine counts as one container level, not per cons cell.
    let long_list =
        list::from_iter((0..MAX_VALUE_DEPTH + 100).map(|i| Value::I64(i as i64)));
    assert!(encode_value(&long_list).is_ok());

    // A user cons list (`Cons(i64, L)`) counts one level per variant.
    let mk_cons = |n: usize| {
        let mut v = variant("Nil", []);
        for i in 0..n {
            v = variant("Cons", [Value::I64(i as i64), v]);
        }
        v
    };
    assert!(encode_value(&mk_cons(MAX_VALUE_DEPTH - 1)).is_ok());
    assert!(encode_value(&mk_cons(MAX_VALUE_DEPTH)).is_err());
}

#[test]
fn a_long_list_key_nests_one_level() {
    let v = list::from_iter((0..1000).map(Value::I64));
    assert_eq!(decode_key(None, &key(&v)).unwrap(), v);
}

#[test]
fn stored_values_preserve_kinds() {
    let v = rep::tuple([variant("A", []), list::from_iter([Value::I64(1)])]);
    assert_eq!(decode_value(&encode_value(&v).unwrap()).unwrap(), v);
}

#[test]
fn a_stored_error_is_undecodable() {
    let stored = encode_value(&Value::error("EVIL")).unwrap();
    assert!(decode_value(&stored).is_err());
}

#[test]
fn malformed_duration_keys_are_refused() {
    for secs in [u64::MAX, 0] {
        for nanos in [1_000_000_000u32, u32::MAX] {
            let mut key = [0; 12];
            key[..8].copy_from_slice(&secs.to_be_bytes());
            key[8..].copy_from_slice(&nanos.to_be_bytes());
            assert!(decode_key(Some(Typ::Duration), &key).is_err());
        }
    }
}

#[test]
fn malformed_decimal_keys_are_refused() {
    for e in [255, 158, 100, 0] {
        for neg in [false, true] {
            let mut key = [2, e, b'1', 0];
            if neg {
                key[0] = 0;
                for b in &mut key[1..] {
                    *b = !*b;
                }
            }
            assert!(decode_key(Some(Typ::Decimal), &key).is_err());
        }
    }
    for d in [Decimal::MAX, Decimal::MIN, Decimal::new(1, 28), Decimal::new(10, 0)] {
        let v = Value::Decimal(Arc::new(d));
        assert_eq!(decode_key(Some(Typ::Decimal), &typed(&v)).unwrap(), v);
    }
}

#[test]
fn malformed_marked_keys_are_refused() {
    // Bare marker outside a composite.
    assert!(decode_key(None, &key(&rep::marker(Kind::Tuple))).is_err());
    // Marker buried inside an array.
    let bad_array =
        Value::Array(ValArray::from([Value::I64(1), rep::marker(Kind::Tuple)]));
    assert!(decode_key(None, &key(&bad_array)).is_err());
    // Malformed struct composite (field is not a `(string, v)` pair).
    let bad_struct =
        Value::Array(ValArray::from([rep::marker(Kind::Struct), Value::I64(1)]));
    assert!(decode_key(None, &key(&bad_struct)).is_err());
    // Malformed variant composite (missing tag string).
    let bad_variant = Value::Array(ValArray::from([rep::marker(Kind::Variant)]));
    assert!(decode_key(None, &key(&bad_variant)).is_err());
    // Malformed abstract composite (missing name/payload or wrong arity).
    let bad_abstract = Value::Array(ValArray::from([rep::marker(Kind::Abstract)]));
    assert!(decode_key(None, &key(&bad_abstract)).is_err());
    let bad_abstract_name = Value::Array(ValArray::from([
        rep::marker(Kind::Abstract),
        Value::I64(1),
        Value::I64(2),
    ]));
    assert!(decode_key(None, &key(&bad_abstract_name)).is_err());
    // Well-formed abstract composite round-trips as key and value.
    let m = rep::make_abstract("Meters".into(), Value::F64(3.0));
    assert_eq!(decode_key(None, &key(&m)).unwrap(), m);
    assert_eq!(decode_value(&encode_value(&m).unwrap()).unwrap(), m);
}

#[test]
fn keys_round_trip() {
    for v in values() {
        let back = decode_key(None, &key(&v)).unwrap();
        assert_eq!(back, v);
        let back = decode_key(Some(Typ::get(&v)), &typed(&v)).unwrap();
        assert_eq!(back, v);
    }
    assert_eq!(decode_key(None, &key(&Value::F64(-0.0))).unwrap(), Value::F64(0.0));
}
