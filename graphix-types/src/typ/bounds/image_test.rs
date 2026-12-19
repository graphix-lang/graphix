use super::*;
use crate::typ::SchemeBind;
use bytes::BytesMut;
use netidx_value::Typ;

#[test]
fn pat_litval_and_directed_slices_round_trip() {
    let cell = SchemeBind::Local(0);
    let i64_ty = Type::Primitive(Typ::I64.into());
    let pats = [
        Pat::Bool(Some(cell.clone()), true),
        Pat::Bool(None, false),
        Pat::LitVal(i64_ty.clone(), Value::I64(42)),
        Pat::ElemsPrefix {
            all: Some(cell.clone()),
            list: true,
            elems: vec![Pat::LitVal(i64_ty.clone(), Value::I64(7))],
            tail: Some(cell.clone()),
        },
        Pat::ElemsSuffix {
            all: None,
            list: false,
            head: Some(cell),
            elems: vec![Pat::Any(None), Pat::LitVal(i64_ty, Value::I64(9))],
        },
    ];
    let mut buf = BytesMut::new();
    for pat in &pats {
        pat.image_encode(&mut buf).unwrap();
    }
    let mut cur = buf.freeze();
    assert!(matches!(
        Pat::<SchemeBind>::image_decode(&mut cur).unwrap(),
        Pat::Bool(Some(_), true)
    ));
    assert!(matches!(
        Pat::<SchemeBind>::image_decode(&mut cur).unwrap(),
        Pat::Bool(None, false)
    ));
    assert!(matches!(
        Pat::<SchemeBind>::image_decode(&mut cur).unwrap(),
        Pat::LitVal(_, Value::I64(42))
    ));
    assert!(matches!(
        Pat::<SchemeBind>::image_decode(&mut cur).unwrap(),
        Pat::ElemsPrefix { all: Some(_), list: true, ref elems, tail: Some(_) }
            if elems.len() == 1
    ));
    assert!(matches!(
        Pat::<SchemeBind>::image_decode(&mut cur).unwrap(),
        Pat::ElemsSuffix { all: None, list: false, head: Some(_), ref elems }
            if elems.len() == 2
    ));
    assert!(!cur.has_remaining());
}

#[test]
fn deep_pat_drops_iteratively_and_rejects_decode_over_depth_limit() {
    // Iterative Drop handles deep nesting without stack overflow.
    let mut pat: Pat<SchemeBind> = Pat::Any(None);
    for _ in 0..5_000 {
        pat = Pat::Struct(None, vec![(arcstr::literal!("f"), pat)], true);
    }
    drop(pat);

    // Wire nesting past MAX_PAT_DECODE_DEPTH is rejected cleanly.
    let mut buf = BytesMut::new();
    for _ in 0..(MAX_PAT_DECODE_DEPTH + 4) {
        buf.put_u8(3); // Pat::Tuple
        buf.put_u8(0); // all: None
        encode_varint(1, &mut buf); // 1 elem
    }
    buf.put_u8(0); // Pat::Any
    buf.put_u8(0);
    let mut cur = buf.freeze();
    assert!(matches!(
        Pat::<SchemeBind>::image_decode(&mut cur),
        Err(PackError::InvalidFormat)
    ));
}
