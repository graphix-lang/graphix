use anyhow::Result;
use graphix_package_core::{
    run,
    testing::{FuseExpect, prints},
};
use netidx::subscriber::Value;

// A `bytes` literal bound to a let-local and returned as a Value.
run!(bytes_const_local, r#"{ let x = bytes:SGVsbG8=; x }"#, |v: Result<&Value>| {
    matches!(v, Ok(Value::Bytes(b)) if b.as_ref() == b"Hello")
}; FuseExpect::Jit);

run!(pack_i64, r#"{let v: i64 = pack::read(pack::write_bytes(42)$)?; v}"#, |v: Result<&Value>| {
    matches!(v, Ok(Value::I64(42)))
}; FuseExpect::None);

// Bytes left after the value are refused, as json and toml refuse
// trailing input.
run!(pack_refuses_trailing_bytes, r#"{
    let a: Result<i64, pack::ReadError> = pack::read(buffer::from_array(
        [u8:6, u8:0, u8:0, u8:0, u8:0, u8:0, u8:0, u8:0, u8:42, u8:99, u8:99, u8:99]
    ));
    select a { error as e => "[e]", v => "[v]" }
}"#, |v: Result<&Value>| {
    matches!(v, Ok(Value::String(s)) if &**s == r#"error:`PackError("3 bytes follow the value")"#)
}; FuseExpect::Jit);

run!(pack_f64, r#"{let v: f64 = pack::read(pack::write_bytes(3.14)$)?; v}"#, |v: Result<&Value>| {
    matches!(v, Ok(Value::F64(f)) if (*f - 3.14).abs() < 1e-10)
}; FuseExpect::None);

run!(pack_bool, r#"{let v: bool = pack::read(pack::write_bytes(true)$)?; v}"#, |v: Result<&Value>| {
    matches!(v, Ok(Value::Bool(true)))
}; FuseExpect::None);

run!(pack_null, r#"{let v: null = pack::read(pack::write_bytes(null)$)?; v}"#, |v: Result<&Value>| {
    matches!(v, Ok(Value::Null))
}; FuseExpect::None);

run!(pack_string, r#"{let v: string = pack::read(pack::write_bytes("hello")$)?; v}"#, |v: Result<&Value>| {
    matches!(v, Ok(Value::String(s)) if &**s == "hello")
}; FuseExpect::None);

run!(pack_array, r#"{
    let arr: Array<i64> = pack::read(pack::write_bytes([1, 2, 3])$)?;
    arr
}"#, |v: Result<&Value>| {
    if let Ok(Value::Array(arr)) = v {
        arr.len() == 3
            && arr[0] == Value::I64(1)
            && arr[1] == Value::I64(2)
            && arr[2] == Value::I64(3)
    } else {
        false
    }
}; FuseExpect::None);

run!(pack_struct, r#"{
    type S = {x: i64, y: string};
    let obj: S = pack::read(pack::write_bytes({x: 42, y: "hi"})$)?;
    obj
}"#, prints(r#"[["x", i64:42], ["y", "hi"]]"#); FuseExpect::None);

run!(pack_bytes, r#"{
    let b = buffer::from_string("abc");
    let encoded = pack::write_bytes(b)$;
    let decoded: bytes = pack::read(encoded)?;
    buffer::to_string(decoded)$
}"#, |v: Result<&Value>| {
    matches!(v, Ok(Value::String(s)) if &**s == "abc")
}; FuseExpect::Jit);

run!(pack_stream_tcp, r#"{
    use sys::io::{Read, Write};
    use sys::tcp::Socket;
    type Msg = {age: i64, name: string};
    let mut server: sys::tcp::TcpStream = never();
    let srv = sys::tcp::serve(#addr: "127.0.0.1:0", #handler: |c: sys::tcp::TcpStream| server <- c)?;
    let addr = sys::tcp::server_addr(srv);
    let client = sys::tcp::connect(addr)?;
    let written = Write::write_exact(client, pack::write_bytes({name: "alice", age: 30})?)?;
    Socket::shutdown(written ~ client)?;
    let msg: Msg = pack::read(Read::read_all(server)?)?;
    msg.name
}"#, |v: Result<&Value>| {
    matches!(v, Ok(Value::String(s)) if &**s == "alice")
}; FuseExpect::Jit);

run!(pack_invalid, r#"{
    let r: Result<i64, pack::ReadError> = pack::read(buffer::from_array([u8:255, u8:255, u8:255]));
    is_err(r)
}"#, |v: Result<&Value>| {
    matches!(v, Ok(Value::Bool(true)))
}; FuseExpect::Jit);

// A reader's own error reaches the catch through `?`, whatever the target:
// never cast to the target (0, false, null) nor re-tagged InvalidCast.
macro_rules! reader_error {
    ($name:ident, $read:literal, $tag:literal) => {
        run!(
            $name,
            concat!(
                "{\n  let mut errors: Error<Any> = never();\n  catch(e) errors <- e;\n  ",
                $read,
                ";\n  \"[errors]\"\n}"
            ),
            |v: Result<&Value>| match v {
                // the tag in its error position, never inside an InvalidCast
                Ok(Value::String(s)) => {
                    s.contains(concat!("error: `", $tag, "("))
                        && !s.contains("InvalidCast")
                }
                _ => false,
            };
            FuseExpect::Jit
        );
    };
}

reader_error!(
    json_garbage_as_i64,
    r#"let v: i64 = json::read("this is not json")?"#,
    "JsonError"
);
reader_error!(
    json_garbage_as_struct,
    r#"let v: {x: i64} = json::read("{")?"#,
    "JsonError"
);
reader_error!(toml_garbage_as_i64, r#"let v: i64 = toml::read("= =")?"#, "TomlError");
reader_error!(
    toml_garbage_as_struct,
    r#"let v: {x: i64} = toml::read("= =")?"#,
    "TomlError"
);
reader_error!(
    pack_garbage_as_i64,
    r#"let v: i64 = pack::read(buffer::from_array([u8:255, u8:255, u8:255]))?"#,
    "PackError"
);
reader_error!(
    pack_garbage_as_struct,
    r#"let v: {x: i64} = pack::read(buffer::from_array([u8:255, u8:255, u8:255]))?"#,
    "PackError"
);

// A duration whose nanoseconds carry past u64 seconds is a PackError, the
// read's declared error, and no panic.
run!(pack_read_oversize_duration_nanos, r#"{
    let b = buffer::encode([`U8(u8:11), `U64(u64:18446744073709551615), `U32(u32:1000000000)]);
    let d: Result<duration, pack::ReadError> = pack::read(b);
    select d { error as e => "[e]", d => "[d]" }
}"#, |v: Result<&Value>| {
    matches!(v, Ok(Value::String(s)) if &**s == r#"error:`PackError("InvalidFormat")"#)
}; FuseExpect::Jit);

// A writer writes abstract values nested at most 1024 deep as data and
// refuses a deeper one.
run!(pack_abstract_too_deep_is_refused_by_the_writer, r#"{
    type T = Abstract<[T, null]>;
    impl Cast for T {};
    let v = array::fold(array::init(1100, |i| i), T(null), |acc, i| T(acc));
    select pack::write_bytes(v) { error as e => "[e]", _ => "written" }
}"#, |v: Result<&Value>| {
    matches!(v, Ok(Value::String(s)) if s.contains("more than 1024 abstract values deep"))
}; FuseExpect::Jit);

// A read of an abstract type whose `Cast` leaves `from_value` out casts
// the data against the reader's representation: what was written where
// `Box` held a string does not read as a `Box` that holds an i64.
#[tokio::test(flavor = "current_thread")]
async fn pack_abstract_read_checks_the_payload() -> Result<()> {
    use graphix_package_core::testing::{
        Mode, compile_result, fixture_runtime, next_update,
    };
    async fn result(src: &str) -> Result<Value> {
        let file = [("/test.gx", arcstr::ArcStr::from(src).into())];
        let (ctx, mut rx) =
            fixture_runtime(file, crate::TEST_REGISTER, Mode::Interp, |_| {}).await?;
        let res = compile_result(&ctx).await?;
        next_update(&ctx.rt, &mut rx, res.exprs[0].id).await
    }
    let written = result(
        r#"type Box = Abstract<string>;
        impl Cast for Box {};
        let result = pack::write_bytes(Box("hello"))$"#,
    )
    .await?;
    let read = result(&format!(
        r#"type Box = Abstract<i64>;
        impl Cast for Box {{}};
        let r: Result<Box, pack::ReadError> = pack::read({written});
        let result = select r {{ error as e => "[e]", b => "[b.0 + 1]" }}"#
    ))
    .await?;
    assert_eq!(
        read.to_string(),
        r#""error:`InvalidCast(\"can't cast \\\"hello\\\" to i64: no primitive conversion\")""#
    );
    Ok(())
}

run!(pack_preserves_union_member_kinds, r#"{
    type E = pack::ReadError;
    let round = 'a: Data + Concrete + Discernible + NoError |v: 'a| {
        let r: Result<'a, E> = pack::read(pack::write_bytes(v)$);
        select r { error as _ => false, got => got == v }
    };
    let tuple: [(string, i64), `B(i64)] = ("B", 7);
    let list: [List<i64>, (i64, i64), Array<i64>] = [<1, 2>];
    let array: [Array<i64>, (i64, i64)] = [1, 2];
    let raw: [array, (i64, i64)] = [1, 2];
    let tag: [string, `A] = `A;
    let map: [Map<string, i64>, Array<(string, i64)>] = {"a" => 1};
    let nested: {value: [Array<i64>, (i64, i64)]} = {value: [1, 2]};
    type B = Abstract<i64>;
    impl Cast for B {};
    let boxes: [Array<B>, (B, B)] = [B(1), B(2)];
    [round(tuple), round(list), round(array), round(tag), round(map),
     round(nested), round(boxes), round(raw)]
}"#, prints("[true, true, true, true, true, true, true, true]"); FuseExpect::Jit);

run!(pack_array_union_prefers_unchanged_elements, r#"{
    type V = [Array<string>, Array<i64>];
    let v: V = ["1", "2"];
    let r: V = pack::read(pack::write_bytes(v)$)$;
    r == v
}"#, prints("true"); FuseExpect::Jit);

run!(pack_abstract_union_preserves_member_types, r#"{
    type B = Abstract<i64>;
    impl Cast for B {};
    type Meters = Abstract<f64>;
    impl Cast for Meters {};
    type Feet = Abstract<f64>;
    impl Cast for Feet {};
    type Len = [Meters, Feet];
    let scalar_b: [B, i64] = B(1);
    let scalar_i: [B, i64] = 1;
    let array_b: [Array<B>, Array<i64>] = [B(1), B(2)];
    let array_i: [Array<B>, Array<i64>] = [1, 2];
    let len_m: Len = Meters(3.0);
    let len_f: Len = Feet(3.0);
    let sb: [B, i64] = pack::read(pack::write_bytes(scalar_b)$)$;
    let si: [B, i64] = pack::read(pack::write_bytes(scalar_i)$)$;
    let ab: [Array<B>, Array<i64>] = pack::read(pack::write_bytes(array_b)$)$;
    let ai: [Array<B>, Array<i64>] = pack::read(pack::write_bytes(array_i)$)$;
    let lm: Len = pack::read(pack::write_bytes(len_m)$)$;
    let lf: Len = pack::read(pack::write_bytes(len_f)$)$;
    let wrong: Result<Feet, pack::ReadError> = pack::read(pack::write_bytes(Meters(3.0))$);
    [select sb { B as b => b == B(1), _ => false },
     select si { i64 as n => n == 1, _ => false },
     select ab { Array<B> as bs => bs == [B(1), B(2)], _ => false },
     select ai { Array<i64> as ns => ns == [1, 2], _ => false },
     select lm { Meters as m => m == Meters(3.0), _ => false },
     select lf { Feet as f => f == Feet(3.0), _ => false },
     is_err(wrong)]
}"#, prints("[true, true, true, true, true, true, true]"); FuseExpect::Jit);

run!(pack_compact_composite_marker_sizes, r#"{
    let a = array::init(1000, |i| i);
    let l = list::from_array(a);
    let t = array::map(a, |i| (i, i));
    let s = array::map(a, |i| {x: i});
    let v = array::map(a, |i| `A(i));
    (buffer::len(pack::write_bytes(a)$),
     buffer::len(pack::write_bytes(l)$),
     buffer::len(pack::write_bytes(t)$),
     buffer::len(pack::write_bytes(s)$),
     buffer::len(pack::write_bytes(v)$))
}"#, prints("[u64:9003, u64:9003, u64:20003, u64:13003, u64:13003]"); FuseExpect::Jit);

run!(pack_stream_abstract_union_and_custom_cast_round_trip, r#"{
    use sys::fs::Seek;
    type Meters = Abstract<f64>;
    impl Cast for Meters {};
    type Feet = Abstract<f64>;
    impl Cast for Feet {};
    type Len = [Meters, Feet];
    type Inner = Abstract<i64>;
    impl Cast for Inner {};
    type Outer = Abstract<Inner>;
    impl Cast for Outer {
        let to_value = |o: Outer| o.0;
        let from_value = |v| select cast<Inner>(v) { error as e => e, x => Outer(x) }
    };
    type Mix = [Outer, Inner, i64];
    let cur = sys::io::cursor_mut(buffer::from_string(""));
    let items: Array<Len> = [Meters(3.0), Feet(3.0), Meters(1.5)];
    let wrote = pack::write_many(cur, items)$;
    let rewound = Seek::seek(wrote ~ cur, `Start(u64:0))$;
    let batch: [Array<Len>, `Eof] = pack::read_many(#clock: `Free, rewound ~ cur)$;
    let tags = select batch {
        Array<Len> as xs => array::map(xs, |x| select x {
            Meters as m => ("m", m.0),
            Feet as f => ("f", f.0)
        }),
        `Eof => never()
    };
    let mixes: Array<Mix> = [Outer(Inner(7)), Inner(7), 7];
    let back_mix: Array<Mix> = pack::read(pack::write_bytes(mixes)$)$;
    let mix_tags = array::map(back_mix, |x| select x {
        Outer as o => ("outer", o.0.0),
        Inner as i => ("inner", i.0),
        i64 as n => ("int", n)
    });
    (once(tags), mix_tags, back_mix == mixes)
}"#, prints(r#"[[["m", f64:3.], ["f", f64:3.], ["m", f64:1.5]], [["outer", i64:7], ["inner", i64:7], ["int", i64:7]], true]"#); FuseExpect::Jit);
