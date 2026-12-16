use super::*;
use crate::list;
use netidx_value::Value;
use std::convert::Infallible;

fn ints(v: &[i64]) -> Value {
    list::from_iter(v.iter().map(|i| Value::I64(*i)))
}

fn times10(
    at: &'static [i64],
) -> impl FnMut(&Value) -> Result<Option<Value>, Infallible> {
    |c| {
        Ok(match c {
            Value::I64(i) if at.contains(i) => Some(Value::I64(i * 10)),
            _ => None,
        })
    }
}

#[test]
fn a_list_maps_its_heads_and_its_end() {
    let l = ints(&[1, 2, 3, 4, 5]);
    assert_eq!(map_parts(&l, &mut times10(&[])), Ok(None));
    assert_eq!(map_parts(&l, &mut times10(&[2])), Ok(Some(ints(&[1, 20, 3, 4, 5]))));
    assert_eq!(map_parts(&l, &mut times10(&[1, 5])), Ok(Some(ints(&[10, 2, 3, 4, 50]))));
    let mut end = |c: &Value| Ok::<_, Infallible>(list::is_nil(c).then(|| ints(&[6])));
    assert_eq!(map_parts(&l, &mut end), Ok(Some(ints(&[1, 2, 3, 4, 5, 6]))));
}

#[test]
fn a_long_list_maps_in_a_loop() {
    let n = 1_000_000;
    let l = list::from_iter((0..n).map(Value::I64));
    assert_eq!(map_parts(&l, &mut times10(&[])), Ok(None));
    let mapped = map_parts(&l, &mut times10(&[999_999])).unwrap().unwrap();
    assert_eq!(list::heads(&mapped).last(), Some(&Value::I64(9_999_990)));
    assert_eq!(list::len(&mapped), Some(n as usize));
}
#[test]
fn binary_data_preserves_composite_kinds() {
    let value = tuple([
        make_variant(arcstr::literal!("A"), []),
        crate::list::from_iter((0..10_000).map(Value::I64)),
        structure_of_fields([make_field(arcstr::literal!("x"), Value::I64(1))]),
    ]);
    let mut bytes: LPooled<Vec<u8>> = LPooled::take();
    value.encode(&mut *bytes).unwrap();
    let read = decode_marked_data(&mut bytes.as_slice()).unwrap();
    let parts = tuple_elems(&read).unwrap();
    assert!(is_variant(&parts[0], "A", 0));
    assert_eq!(crate::list::len(&parts[1]), Some(10_000));
    assert_eq!(field_at(struct_fields(&parts[2]).unwrap(), 0).unwrap().1, &Value::I64(1));
}

#[test]
fn binary_data_rejects_malformed_markers() {
    let malformed = [
        marker(Kind::Tuple),
        marker(Kind::Abstract),
        Value::Array([Value::Null, marker(Kind::Tuple)].into()),
        build(Kind::Variant, [Value::I64(1)]),
        build(Kind::List, [Value::I64(1), Value::Null]),
        build(Kind::Abstract, []),
        build(Kind::Abstract, [Value::String(arcstr::literal!("A"))]),
        build(Kind::Abstract, [Value::I64(1), Value::I64(2)]),
        build(
            Kind::Abstract,
            [Value::String(arcstr::literal!("A")), Value::I64(1), Value::I64(2)],
        ),
        build(
            Kind::Struct,
            [
                make_field(arcstr::literal!("z"), Value::Null),
                make_field(arcstr::literal!("a"), Value::Null),
            ],
        ),
    ];
    for value in malformed {
        let mut bytes: LPooled<Vec<u8>> = LPooled::take();
        value.encode(&mut *bytes).unwrap();
        assert!(decode_marked_data(&mut bytes.as_slice()).is_err());
        let mut compact: LPooled<Vec<u8>> = LPooled::take();
        assert!(encode_marked_data(&value, &mut *compact).is_err());
    }
}

#[test]
fn compact_marked_data_roundtrips_all_forms_and_sizes() {
    let samples = [
        Value::Null,
        Value::I64(42),
        Value::String(arcstr::literal!("hi")),
        tuple([]),
        tuple([Value::I64(1), Value::String(arcstr::literal!("a"))]),
        structure_of_fields([]),
        structure([
            (arcstr::literal!("a"), Value::I64(1)),
            (
                arcstr::literal!("b"),
                make_abstract(arcstr::literal!("M"), Value::F64(3.0)),
            ),
        ]),
        make_variant(arcstr::literal!("Bare"), []),
        make_variant(arcstr::literal!("Pair"), [Value::I64(1), Value::Bool(true)]),
        list::nil(),
        list::from_iter((0..1000).map(Value::I64)),
        make_abstract(arcstr::literal!("Meters"), Value::F64(3.0)),
        Value::Array(ValArray::from([])),
        Value::Array(ValArray::from([
            tuple([Value::I64(1), Value::I64(2)]),
            make_abstract(arcstr::literal!("Feet"), Value::F64(4.0)),
        ])),
        Value::Map(Map::from_iter([(
            Value::String(arcstr::literal!("k")),
            tuple([Value::I64(9)]),
        )])),
        Value::Error(make_variant(arcstr::literal!("E"), [Value::I64(5)]).into()),
    ];
    for value in samples {
        let expected_len = marked_data_encoded_len(&value);
        let mut bytes: LPooled<Vec<u8>> = LPooled::take();
        encode_marked_data(&value, &mut *bytes).unwrap();
        assert_eq!(bytes.len(), expected_len, "encoded_len mismatch for {value:?}");
        let mut slice = bytes.as_slice();
        let decoded = decode_marked_data(&mut slice).unwrap();
        assert!(slice.is_empty());
        assert_eq!(decoded, value);
        for cut in 0..bytes.len() {
            let err = decode_marked_data(&mut &bytes[..cut]).unwrap_err();
            assert!(
                matches!(err, PackError::BufferShort | PackError::TooBig),
                "cut {cut} of {value:?} gave {err:?}"
            );
        }
    }
    // Compact size check: 1000 i64s as Array vs List, plus tuples/structs/variants.
    let arr = Value::Array(ValArray::from_iter_exact(
        (0..1000i32).map(|i| Value::I64(i as i64)),
    ));
    let lst = list::from_iter((0..1000i32).map(|i| Value::I64(i as i64)));
    let tups = Value::Array(ValArray::from_iter_exact(
        (0..1000i32).map(|i| tuple([Value::I64(i as i64), Value::I64(i as i64)])),
    ));
    let structs = Value::Array(ValArray::from_iter_exact(
        (0..1000i32).map(|i| structure([(arcstr::literal!("x"), Value::I64(i as i64))])),
    ));
    let vars = Value::Array(ValArray::from_iter_exact(
        (0..1000i32).map(|i| make_variant(arcstr::literal!("A"), [Value::I64(i as i64)])),
    ));
    assert_eq!(marked_data_encoded_len(&arr), 9003);
    assert_eq!(marked_data_encoded_len(&lst), 9003);
    assert_eq!(marked_data_encoded_len(&tups), 20003);
    assert_eq!(marked_data_encoded_len(&structs), 13003);
    assert_eq!(marked_data_encoded_len(&vars), 13003);
}

#[test]
fn compact_marked_data_rejects_bad_wire_inputs() {
    // Unknown high tags
    assert!(matches!(decode_marked_data(&mut &[0x88u8][..]), Err(PackError::UnknownTag)));
    assert!(matches!(decode_marked_data(&mut &[0xFFu8][..]), Err(PackError::UnknownTag)));
    // Unsorted struct fields
    let mut unsorted = vec![TAG_STRUCT, 2];
    arcstr::literal!("b").encode(&mut unsorted).unwrap();
    Value::Null.encode(&mut unsorted).unwrap();
    arcstr::literal!("a").encode(&mut unsorted).unwrap();
    Value::Null.encode(&mut unsorted).unwrap();
    assert!(matches!(
        decode_marked_data(&mut unsorted.as_slice()),
        Err(PackError::InvalidFormat)
    ));
    // Duplicate struct field
    let mut dup = vec![TAG_STRUCT, 2];
    arcstr::literal!("a").encode(&mut dup).unwrap();
    Value::Null.encode(&mut dup).unwrap();
    arcstr::literal!("a").encode(&mut dup).unwrap();
    Value::Null.encode(&mut dup).unwrap();
    assert!(matches!(
        decode_marked_data(&mut dup.as_slice()),
        Err(PackError::InvalidFormat)
    ));
    // Hostile container length fails without OOM
    let mut huge = vec![TAG_TUPLE];
    encode_varint(1_000_000, &mut huge);
    assert!(matches!(decode_marked_data(&mut huge.as_slice()), Err(PackError::TooBig)));
    // Deep recursive variants decode iteratively without stack overflow
    let mut deep = make_variant(arcstr::literal!("Nil"), []);
    for i in 0..2000 {
        deep = make_variant(arcstr::literal!("Cons"), [Value::I64(i), deep]);
    }
    let mut bytes: LPooled<Vec<u8>> = LPooled::take();
    encode_marked_data(&deep, &mut *bytes).unwrap();
    assert_eq!(decode_marked_data(&mut bytes.as_slice()).unwrap(), deep);
}

#[test]
fn binary_data_decode_does_not_enable_other_readers() {
    let value = tuple([Value::I64(1), Value::I64(2)]);
    let mut bytes: LPooled<Vec<u8>> = LPooled::take();
    value.encode(&mut *bytes).unwrap();
    assert_eq!(decode_marked_data(&mut bytes.as_slice()).unwrap(), value);
    assert!(Value::decode(&mut bytes.as_slice()).is_err());
}
