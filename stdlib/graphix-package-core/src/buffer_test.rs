use super::*;
use crate::testing::prints;

fn bytes(b: &'static [u8]) -> Value {
    Value::Bytes(PBytes::new(Bytes::from_static(b)))
}

// One piece beside empty ones is answered as it is, sharing its
// bytes; two are joined in order, an array's and a map's among them.
#[test]
fn concat_shares_a_lone_piece() {
    let piece = bytes(b"abc");
    let Value::Bytes(held) = &piece else { unreachable!() };
    let args = [bytes(b""), piece.clone(), Value::Array(ValArray::from_iter([]))];
    let Some(Value::Bytes(lone)) = core_bytes_concat(&args) else { panic!() };
    assert_eq!(lone.as_ptr(), held.as_ptr());
    let args = [piece, Value::Array(ValArray::from_iter([bytes(b"de"), bytes(b"")]))];
    let Some(Value::Bytes(joined)) = core_bytes_concat(&args) else { panic!() };
    assert_eq!(&joined[..], b"abcde");
    let Some(Value::Bytes(none)) = core_bytes_concat(&[bytes(b"")]) else { panic!() };
    assert!(none.is_empty());
    assert!(core_bytes_concat(&[Value::I64(1)]).is_none());
}

crate::run!(
    decode_length_place_uses_custom_ord_hooks,
    r#"{
        type K = Abstract<i64>;
        impl Eq for K {
            let eq = |a, b| a.0 % 10 == b.0 % 10
        };
        impl Ord for K {
            let cmp = |a, b| {
                let x = a.0 % 10;
                let y = b.0 % 10;
                select x < y {
                    true => `Less,
                    false => select x > y { true => `Greater, false => `Equal }
                }
            }
        };
        let m = { K(1) => u64:3 };
        let mut out = "";
        let rest = buffer::decode(
            buffer::from_string("abcdef"),
            [`UTF8(&m{K(11)}, &mut out)]
        )$;
        select out {
            "" => never(),
            s => (s, buffer::to_string(rest)$)
        }
    }"#,
    prints(r#"["abc", "def"]"#)
);

crate::run!(
    decode_missing_length_place_returns_decode_error,
    r#"{
        let m = { 1 => u64:3 };
        let mut out = "";
        let res = buffer::decode(
            buffer::from_string("abcdef"),
            [`UTF8(&m{99}, &mut out)]
        );
        is_err(res)
    }"#,
    prints("true")
);
