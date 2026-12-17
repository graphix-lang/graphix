use super::*;
use graphix_compiler::list;
use graphix_package_core::FrontFormat;

// Packed values cut at any byte give the whole ones before the cut
// and wait for the rest; at the end of the data a cut value is an
// error.
#[test]
fn the_front_of_a_buffer_gives_whole_values() {
    let values = [
        Value::I64(7),
        Value::String("hello".into()),
        Value::Null,
        rep::tuple([Value::I64(1), Value::String("x".into())]),
        rep::structure([("a".into(), Value::I64(2)), ("b".into(), Value::Bool(true))]),
        rep::make_variant("Tag".into(), [Value::I64(3)]),
        list::from_iter([Value::I64(4), Value::I64(5)]),
        rep::make_abstract("Meters".into(), Value::F64(3.5)),
    ];
    let mut data: Vec<u8> = Vec::new();
    let mut ends: Vec<usize> = Vec::new();
    for v in values.iter() {
        rep::encode_marked_data(v, &mut data).unwrap();
        ends.push(data.len())
    }
    for cut in 0..=data.len() {
        let (found, used) =
            PackedFront::front(&data[..cut], usize::MAX, false, false).unwrap();
        let whole = ends.iter().filter(|e| **e <= cut).count();
        let read: Vec<Value> = found.iter().map(|(v, _)| v.clone()).collect();
        assert_eq!(&read[..], &values[..whole], "cut at {cut}");
        let at: Vec<usize> = found.iter().map(|(_, end)| *end).collect();
        assert_eq!(&at[..], &ends[..whole], "cut at {cut}");
        assert_eq!(used, ends[..whole].last().copied().unwrap_or(0), "cut at {cut}");
        let at_end = PackedFront::front(&data[..cut], usize::MAX, true, false);
        assert_eq!(at_end.is_ok(), ends.contains(&cut) || cut == 0, "cut at {cut}");
    }
    let (found, used) = PackedFront::front(&data, 2, false, false).unwrap();
    assert_eq!((found.len(), used), (2, ends[1]));
}
