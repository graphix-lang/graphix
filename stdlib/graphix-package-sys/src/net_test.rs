use super::*;

#[test]
fn list_error_preserves_remote_message() {
    let message = literal!("context: \"detail\"");
    let error = Value::error(message.clone());
    let expected = Value::Error(
        rep::make_variant(literal!("ListError"), [Value::String(message)]).into(),
    );
    assert_eq!(list_response(&error), Some(expected));
    assert_eq!(list_response(&Value::Null), None);
}

graphix_package_core::run!(
    write_reborn_drops_queued_values_between_seq_runs,
    r#"{
            let mut got: Array<i64> = [];
            let _ = sys::net::publish(
                #on_write: |x: i64| got <- x ~ array::push(got, x),
                "/local/write_reborn",
                0
            );
            let sub: i64 = sys::net::subscribe("/local/write_reborn")$;
            let mut r = sub ~ 1;
            let put = |n: i64| {
                let path = select n { 4 => "/local/write_reborn", _ => never() };
                let _ = sys::net::write(path, n);
                select n {
                    4 => select got { xs if array::len(xs) >= 1 => 4, _ => never() },
                    _ => n
                }
            };
            let done = seq let n = r { put(n); n };
            r <- select done { n if n < 4 => n + 1, _ => never() };
            select got { xs if array::len(xs) >= 1 => xs, _ => never() }
        }"#,
    graphix_package_core::testing::prints("[i64:4]")
);

graphix_package_core::run!(
    write_invalid_path_queues_value_in_same_cycle,
    r#"{
            let mut got: Array<i64> = [];
            let _ = sys::net::publish(
                #on_write: |x: i64| got <- x ~ array::push(got, x),
                "/local/write_inv",
                0
            );
            let sub: i64 = sys::net::subscribe("/local/write_inv")$;
            let v = array::iter(sub ~ [1, 2, 3]);
            let mut p: string = never();
            p <- select v { 1 => "relative", 3 => "/local/write_inv", _ => never() };
            let _ = sys::net::write(p, v);
            select got { xs if array::len(xs) >= 3 => xs, _ => never() }
        }"#,
    graphix_package_core::testing::prints("[i64:1, i64:2, i64:3]")
);

graphix_package_core::run!(
    publish_error_cycle_still_runs_on_write_handler,
    r#"{
            let mut seen: Array<i64> = [];
            let mut started = false;
            let mut tick = 0;
            let mut path = "/local/pub_err_handler";
            let _ = sys::net::publish(
                #on_write: |w: i64| {
                    started <- w ~ true;
                    seen <- tick ~ array::push(seen, w + tick)
                },
                path,
                0
            );
            let sub: i64 = sys::net::subscribe("/local/pub_err_handler")$;
            let _ = sys::net::write("/local/pub_err_handler", sub ~ 100);
            tick <- select started { true => 1, _ => never() };
            tick <- select tick { n if n >= 1 && n < 4 => n + 1, _ => never() };
            path <- select tick { 2 => "relative", _ => never() };
            select tick { 4 => seen, _ => never() }
        }"#,
    |v: Result<&Value>| matches!(v, Ok(Value::Array(xs)) if xs.contains(&Value::I64(102)))
);

graphix_package_core::run!(
    write_late_entry_connects_standing_path_and_does_not_repeat_after_wake,
    r#"{
            let path = "/local/write_late_standing";
            let mut log: Array<i64> = [];
            let _ = sys::net::publish(
                #on_write: |v: i64| log <- v ~ array::push(log, v),
                path,
                0
            );
            let ready: i64 = once(sys::net::subscribe(path)$);
            let mut is_on = ready ~ true;
            let mut phase = 0;
            phase <- select array::len(log) { 1 => 1, _ => never() };
            is_on <- select phase { 1 => false, 2 => true, _ => never() };
            phase <- select is_on { false => 2, _ => never() };
            let _ = select is_on {
                true => sys::net::write(path, once(is_on) ~ 42),
                false => never()
            };
            let settled = select (phase, is_on) { (2, true) => 1, _ => never() };
            let _ = sys::net::write(path, settled ~ 99);
            select array::len(log) { 2 => log, _ => never() }
        }"#,
    graphix_package_core::testing::prints("[i64:42, i64:99]")
);

graphix_package_core::run!(
    publish_late_entry_uses_standing_on_write_handler,
    r#"{
            let path = "/local/pub_late_handler";
            let mut got = 0;
            let h = |v: i64| got <- v;
            let mut go = false;
            let _ = select go {
                true => sys::net::publish(#on_write: h, path, go ~ 0),
                false => never()
            };
            go <- once(true);
            let sub: i64 = once(sys::net::subscribe(go ~ path)$);
            let _ = sys::net::write(path, sub ~ 77);
            select got { 77 => 77, _ => never() }
        }"#,
    |v: Result<&Value>| matches!(v, Ok(Value::I64(77)))
);

#[test]
fn net_builtins_image_decode_reject_bad_arity() -> Result<()> {
    use graphix_compiler::{
        TypArc,
        expr::parser::parse_fn_type,
        image::{DecodeImage, EncodeImage, ImageDecoder, ImageEncoder},
        rt::GXRt,
    };

    let mut src = GXRt::new_state()?;
    let fn0 = TypArc::new(parse_fn_type("fn() -> null")?);
    let fn1 = TypArc::new(parse_fn_type("fn(x: i64) -> null")?);
    let cb0 = genn::Callback::new(&mut src.cx, &Scope::root(), &fn0, &[], ExprId::new())?;
    let cb1 =
        genn::Callback::new(&mut src.cx, &Scope::root(), &fn1, &["x"], ExprId::new())?;

    let decode_publish = |cb: &genn::Callback, from_len: usize| -> Result<_, PackError> {
        let mut enc = ImageEncoder::new();
        let mut buf = ImageBuf::default();
        EncodeImage::with(&mut enc, || -> Result<(), PackError> {
            ExprId::new().encode(&mut buf)?;
            BindId::new().encode(&mut buf)?;
            cb.image_encode(&mut buf)?;
            Option::<Type>::None.encode(&mut buf)
        })?;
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
            Publish::image_decode(&mut dst.view(), &from, &mut slice)
        })
    };

    assert!(decode_publish(&cb1, crate::sig::sys_net_publish::ARITY).is_ok());
    assert!(matches!(decode_publish(&cb1, 1), Err(PackError::InvalidFormat)));
    assert!(matches!(
        decode_publish(&cb0, crate::sig::sys_net_publish::ARITY),
        Err(PackError::InvalidFormat)
    ));

    let mut dst = GXRt::new_state()?;
    let mut empty: &[u8] = &[];
    assert!(matches!(
        Write::image_decode(&mut dst.view(), &[], &mut empty),
        Err(PackError::InvalidFormat)
    ));
    Ok(())
}
