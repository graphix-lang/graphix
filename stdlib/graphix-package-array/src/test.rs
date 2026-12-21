use anyhow::Result;
use graphix_package_core::run;
use netidx_value::Value;

fn i64_groups(v: &Value) -> Option<Vec<Vec<i64>>> {
    let Value::Array(outer) = v else { return None };
    outer
        .iter()
        .map(|row| {
            let Value::Array(inner) = row else { return None };
            inner
                .iter()
                .map(|x| match x {
                    Value::I64(n) => Some(*n),
                    _ => None,
                })
                .collect()
        })
        .collect()
}

run!(
    group_sleep_keeps_in_flight_element,
    r#"{
        let ev = array::iter([1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12]);
        let mut g = never();
        g <- select ev { 4 => true, _ => never() };
        let x = select ev { 1 => 1, 2 => 2, 3 => 3, _ => never() };
        let mut is_on = true;
        is_on <- select ev { 5 => false, 7 => true, _ => never() };
        let r = select is_on {
            true => array::group(x, |n, v| v ~ g),
            false => never()
        };
        array::group(r, |n, _| n == 3)
    }"#,
    |v: Result<&Value>| matches!(
        v.ok().and_then(i64_groups),
        Some(ref gs) if gs == &vec![vec![1], vec![2], vec![3]]
    )
);

run!(
    group_sleep_draining_backlog,
    r#"{
        let mut n = 0;
        n <- select n { x if x < 14 => x + 1, _ => never() };
        let mut gate: bool = never();
        gate <- select n { 3 => true, _ => never() };
        let mut awake = true;
        awake <- select n { 6 => false, _ => never() };
        awake <- select n { 8 => true, _ => never() };
        let r = select awake {
            true => array::group(n, |len, x| gate && (len == 2)),
            false => never()
        };
        array::group(r, |k, _| k == 6)
    }"#,
    |v: Result<&Value>| matches!(
        v.ok().and_then(i64_groups),
        Some(ref gs)
            if gs == &vec![
                vec![0, 1],
                vec![2, 3],
                vec![4, 5],
                vec![6, 9],
                vec![10, 11],
                vec![12, 13],
            ]
    )
);

run!(
    group_sleep_no_double_feed_already_delivered,
    r#"{
        let ev = array::iter([1, 2, 3, 4, 5, 6, 7, 8]);
        let mut g = never();
        g <- select ev { 5 => true, _ => never() };
        let x = select ev { 1 => 10, _ => never() };
        let mut is_on = true;
        is_on <- select ev { 2 => false, 4 => true, _ => never() };
        let mut seen = 0;
        let r = select is_on {
            true => array::group(x, |n, v| {
                seen <- v ~ seen + 1;
                g
            }),
            false => never()
        };
        (r, r ~ seen)
    }"#,
    |v: Result<&Value>| match v {
        Ok(Value::Array(tup)) => match &tup[..] {
            [Value::Array(a), Value::I64(1)] => {
                a.len() == 1 && a[0] == Value::I64(10)
            }
            _ => false,
        },
        _ => false,
    }
);

#[test]
fn group_image_decode_rejects_bad_arity() -> Result<()> {
    use super::Group;
    use graphix_compiler::{
        BuiltIn, Node, Scope, TypArc,
        expr::{ExprId, parser::parse_fn_type},
        image::{DecodeImage, EncodeImage, ImageBuf, ImageDecoder, ImageEncoder},
        node::genn,
        rt::GXRt,
        typ::Type,
    };
    use netidx_core::pack::PackError;

    let mut src = GXRt::new_state()?;
    let fn1 = TypArc::new(parse_fn_type("fn(n: i64) -> bool")?);
    let fn2 = TypArc::new(parse_fn_type("fn(n: i64, x: i64) -> bool")?);
    let cb1 =
        genn::Callback::new(&mut src.cx, &Scope::root(), &fn1, &["n"], ExprId::new())?;
    let cb2 = genn::Callback::new(
        &mut src.cx,
        &Scope::root(),
        &fn2,
        &["n", "x"],
        ExprId::new(),
    )?;
    let decode_group = |cb: &genn::Callback, from_len: usize| -> Result<_, PackError> {
        let mut enc = ImageEncoder::new();
        let mut buf = ImageBuf::default();
        EncodeImage::with(&mut enc, || cb.image_encode(&mut buf))?;
        let body_len = buf.len();
        let counts = enc.counts();
        let offsets = enc.finish(&mut buf);
        let bytes = buf.freeze();
        let shared = ImageDecoder::new(counts, bytes.clone(), offsets)?.share();
        let mut dst = GXRt::new_state().expect("state");
        let from: Vec<Node> =
            (0..from_len).map(|_| genn::constant(Value::Null, Type::Bottom)).collect();
        let mut dec = shared.lock();
        DecodeImage::with(&mut dec, || {
            let mut slice = &bytes[..body_len];
            Group::image_decode(&mut dst.view(), &from, &mut slice)
        })
    };
    assert!(decode_group(&cb2, 2).is_ok());
    assert!(matches!(decode_group(&cb2, 1), Err(PackError::InvalidFormat)));
    assert!(matches!(decode_group(&cb1, 2), Err(PackError::InvalidFormat)));
    Ok(())
}
