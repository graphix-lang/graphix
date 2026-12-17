use super::*;

fn whole(data: &str, max: usize, at_end: bool) -> (Vec<Value>, usize) {
    let (mut values, used) = front::<false>(data.as_bytes(), max, at_end).unwrap();
    (values.drain(..).map(|(v, _)| v).collect(), used)
}

// The front of a buffer gives its whole values and no more: a value
// the buffer cuts short waits, and so does a number or a literal that
// runs to the buffer's end, which may go on; at the end of the data
// the first is an error and the second is whole.
#[test]
fn the_front_of_a_buffer_gives_whole_values() {
    let ints = |vs: &[i64]| vs.iter().map(|v| Value::I64(*v)).collect::<Vec<_>>();
    assert_eq!(whole("1 2 3", 2, false), (ints(&[1, 2]), 3));
    assert_eq!(whole("1 2 3", usize::MAX, false), (ints(&[1, 2]), 3));
    assert_eq!(whole("1 2 3", usize::MAX, true), (ints(&[1, 2, 3]), 5));
    assert_eq!(whole("12", usize::MAX, false), (vec![], 0));
    assert_eq!(whole("12 ", usize::MAX, false), (ints(&[12]), 3));
    assert_eq!(whole("tru", usize::MAX, false), (vec![], 0));
    assert_eq!(whole("[1, 2]", usize::MAX, false).1, 6);
    assert_eq!(whole("[1, 2", usize::MAX, false), (vec![], 0));
    assert_eq!(whole(" \n ", usize::MAX, false), (vec![], 3));
    let ends = |data: &str| -> Vec<usize> {
        let (found, _) = front::<false>(data.as_bytes(), usize::MAX, true).unwrap();
        found.iter().map(|(_, end)| *end).collect()
    };
    assert_eq!(ends("1 [2] \"three\"  4"), [1, 5, 13, 16]);
    assert!(front::<false>(b"[1, 2", usize::MAX, true).is_err());
    assert!(front::<false>(b"[1, }", usize::MAX, false).is_err());
}

graphix_package_core::run!(
    negative_zero_preserves_sign_for_float_and_zero_for_int,
    r#"{
        let a: f64 = json::read("-0")$;
        let b: f64 = json::read("-0.0")$;
        let c: i64 = json::read("-0")$;
        (a, b, c)
    }"#,
    |v: Result<&Value>| match v {
        Ok(Value::Array(xs)) => matches!(
            &xs[..],
            [Value::F64(a), Value::F64(b), Value::I64(0)]
                if *a == 0.0 && a.is_sign_negative() && *b == 0.0 && b.is_sign_negative()
        ),
        _ => false,
    };
    graphix_package_core::testing::FuseExpect::Jit
);

graphix_package_core::run!(
    duration_round_trips_exact_nanoseconds,
    r#"{
        let d = duration:17280000.000000001s;
        let s = json::write_str(d)$;
        let back: duration = json::read(s)$;
        let whole = duration:2.s;
        let back_whole: duration = json::read(json::write_str(whole)$)$;
        (s, back == d, back_whole == whole)
    }"#,
    graphix_package_core::testing::prints(r#"["17280000.000000001", true, true]"#)
);

graphix_package_core::run!(
    abstract_cast_form_inside_uses_instantiation_impl,
    r#"{
        type Inner = Abstract<i64>;
        impl Cast for Inner {};
        type Box<'a> = Abstract<'a>;
        impl Cast for Box<Array<Inner>> {
            let to_value = |b| b.0;
            let from_value = |v| select cast<Array<Inner>>(v) {
                error as e => e,
                a => Box(a)
            }
        };
        impl Cast for Box<Inner> {};
        let j = json::write_str(Box([Inner(5), Inner(6)]))$;
        let r: Box<Array<Inner>> = json::read(j)$;
        let a = (r.0)[0]$;
        let b = (r.0)[1]$;
        (j, a.0, b.0)
    }"#,
    graphix_package_core::testing::prints(r#"["{\"Box\":[5,6]}", i64:5, i64:6]"#)
);
