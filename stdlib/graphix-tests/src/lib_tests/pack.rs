use anyhow::Result;
use graphix_package_core::{
    run,
    testing::{FuseExpect, prints, refused},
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
    let round = 'a: Concrete + PackData + Discernible + NoError |v: 'a| {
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

run!(
    pack_refuses_same_id_different_params_abstract_union_write,
    r#"{
    type Id<'a> = Abstract<i64>;
    impl<'a> Cast for Id<'a> {};
    let u: Id<`User> = Id(1);
    let o: Id<`Order> = Id(2);
    let v: Array<[Id<`User>, Id<`Order>]> = [u, o];
    pack::write_bytes(v)
}"#,
    refused("PackData refuses Array<[Id<`Order>, Id<`User>]>");
    FuseExpect::None
);

run!(
    pack_refuses_same_id_different_params_abstract_union_read,
    r#"{
    type Id<'a> = Abstract<i64>;
    impl<'a> Cast for Id<'a> {};
    let u: Id<`User> = Id(1);
    let b = pack::write_bytes(u)$;
    let r: Result<[Id<`User>, Id<`Order>], pack::ReadError> = pack::read(b);
    r
}"#,
    refused("share the abstract tag Id");
    FuseExpect::None
);

run!(
    pack_refuses_same_id_different_rep_abstract_union,
    r#"{
    type Box<'a> = Abstract<'a>;
    impl<'a> Cast for Box<'a> {};
    let v: Array<[Box<i64>, Box<string>]> = [Box(1), Box("2")];
    pack::write_bytes(v)
}"#,
    refused("share the abstract tag Box");
    FuseExpect::None
);

// Two recursive types whose nullable parts name themselves: a part of one is
// compared with the other whole, and the comparison ends.
run!(
    pack_refuses_same_name_abstracts_in_two_recursive_types,
    r#"{
    type Id<'a> = Abstract<i64>;
    impl<'a> Cast for Id<'a> {};
    type L<'a> = {next: [L<'a>, null], v: 'a, id: Id<`User>};
    type M<'a> = {next: [M<'a>, null], v: 'a, id: Id<`Order>};
    let x: [(L<i64>, `A), (M<i64>, `A)] = ({next: null, v: 1, id: Id(1)}, `A);
    pack::write_bytes(x)
}"#,
    refused("share the abstract tag Id");
    FuseExpect::None
);

run!(
    pack_tells_two_recursive_types_apart_by_another_part,
    r#"{
    type Id<'a> = Abstract<i64>;
    impl<'a> Cast for Id<'a> {};
    type L<'a> = {next: [L<'a>, null], v: 'a, id: Id<`User>};
    type M<'a> = {next: [M<'a>, null], v: 'a, id: Id<`Order>};
    type U = [L<i64>, M<string>];
    let l: L<i64> = {next: {next: null, v: 1, id: Id(2)}, v: 3, id: Id(4)};
    let m: M<string> = {next: {next: null, v: "a", id: Id(5)}, v: "b", id: Id(6)};
    let us: Array<U> = [l, m];
    let r: Array<U> = pack::read(pack::write_bytes(us)?)?;
    array::map(r, |u| select u {
        L<i64> as l => (l.v, l.id.0, l.next$.id.0, "l"),
        M<string> as m => (0, m.id.0, m.next$.id.0, m.v)
    })
}"#,
    prints(r#"[[i64:3, i64:4, i64:2, "l"], [i64:0, i64:6, i64:5, "b"]]"#);
    FuseExpect::Jit
);

run!(
    pack_refuses_different_module_same_name_abstract_union_write,
    refused("share the abstract tag Id"),
    "/test.gx" => r#"mod ma; mod mb; let v: Array<[ma::Id, mb::Id]> = [ma::mk(1), mb::mk(2)]; let result = pack::write_bytes(v)"#,
    "/test/ma.gx" => r#"type Id = Abstract<i64>; impl Cast for Id {}; let mk = |x: i64| Id(x)"#,
    "/test/mb.gx" => r#"type Id = Abstract<i64>; impl Cast for Id {}; let mk = |x: i64| Id(x)"#
);

run!(
    pack_refuses_different_module_same_name_abstract_union_read,
    refused("share the abstract tag Id"),
    "/test.gx" => r#"mod ma; mod mb; let b = pack::write_bytes(ma::mk(1))$; let result: Result<[ma::Id, mb::Id], pack::ReadError> = pack::read(b)"#,
    "/test/ma.gx" => r#"type Id = Abstract<i64>; impl Cast for Id {}; let mk = |x: i64| Id(x)"#,
    "/test/mb.gx" => r#"type Id = Abstract<i64>; impl Cast for Id {}; let mk = |x: i64| Id(x)"#
);

run!(
    pack_refuses_colliding_abstracts_nested_in_struct,
    r#"{
    type Id<'a> = Abstract<i64>;
    impl<'a> Cast for Id<'a> {};
    let v: {item: [Id<`User>, Id<`Order>]} = {item: Id(1)};
    pack::write_bytes(v)
}"#,
    refused("share the abstract tag Id");
    FuseExpect::None
);

run!(
    pack_refuses_colliding_abstracts_nested_in_map_and_variant_and_list,
    r#"{
    type Id<'a> = Abstract<i64>;
    impl<'a> Cast for Id<'a> {};
    let m: Map<i64, `Wrap(List<[Id<`User>, Id<`Order>]>)> = {1 => `Wrap([<Id(1)>])};
    pack::write_bytes(m)
}"#,
    refused("share the abstract tag Id");
    FuseExpect::None
);

run!(
    pack_refuses_colliding_abstracts_nested_in_error,
    r#"{
    type Id<'a> = Abstract<i64>;
    impl<'a> Cast for Id<'a> {};
    let e: Error<[Id<`User>, Id<`Order>]> = error(Id(1));
    pack::write_bytes(e)
}"#,
    refused("share the abstract tag Id");
    FuseExpect::None
);

run!(
    pack_refuses_colliding_abstracts_nested_in_abstract_rep,
    r#"{
    type Id<'a> = Abstract<i64>;
    impl<'a> Cast for Id<'a> {};
    type Wrap = Abstract<[Id<`User>, Id<`Order>]>;
    impl Cast for Wrap {};
    pack::write_bytes(Wrap(Id(1)))
}"#,
    refused("share the abstract tag Id");
    FuseExpect::None
);

run!(
    pack_refuses_colliding_abstracts_on_stream_write_and_read_many,
    r#"{
    type Id<'a> = Abstract<i64>;
    impl<'a> Cast for Id<'a> {};
    let cur = sys::io::cursor_mut(buffer::from_string(""));
    let v: [Id<`User>, Id<`Order>] = Id(1);
    pack::write(cur, v)
}"#,
    refused("share the abstract tag Id");
    FuseExpect::None
);

run!(
    pack_refuses_colliding_abstracts_on_read_many,
    r#"{
    type Id<'a> = Abstract<i64>;
    impl<'a> Cast for Id<'a> {};
    let cur = sys::io::cursor(buffer::from_string(""));
    let r: Result<[`Eof, Array<[Id<`User>, Id<`Order>]>], [`PackError(string), `InvalidCast(string), sys::io::IOError]> = pack::read_many(cur);
    r
}"#,
    refused("share the abstract tag Id");
    FuseExpect::None
);

run!(
    pack_refuses_function_and_uncastable_abstract_with_data_message,
    r#"{
    type Secret = Abstract<i64>;
    pack::write_bytes(Secret(1))
}"#,
    refused("Secret has no Cast implementation");
    FuseExpect::None
);

run!(
    pack_refuses_function_value_with_not_data_message,
    r#"pack::write_bytes(|x: i64| x)"#,
    refused("is not data");
    FuseExpect::None
);

run!(
    pack_accepts_variant_wrapped_same_name_abstracts_and_binary_types,
    r#"{
    type Id<'a> = Abstract<i64>;
    impl<'a> Cast for Id<'a> {};
    type U = `User;
    type Wrapped = [`U(Id<`User>), `O(Id<`Order>)];
    let ws: Array<Wrapped> = [`U(Id(1)), `O(Id(2))];
    let wback: Array<Wrapped> = pack::read(pack::write_bytes(ws)$)$;
    let tags = array::map(wback, |x| select x {
        `U(u) => ("user", u.0),
        `O(o) => ("order", o.0)
    });

    // Same abstract via alias and abstract beside same-named variant are valid PackData.
    let same_id: [Id<U>, Id<`User>] = Id(7);
    let same_back: [Id<U>, Id<`User>] = pack::read(pack::write_bytes(same_id)$)$;
    let av: Array<[Id<`User>, `Id]> = [Id(9), `Id];
    let av_back: Array<[Id<`User>, `Id]> = pack::read(pack::write_bytes(av)$)$;

    // bytes, datetime, duration, non-string map keys, mixed primitive/numeric unions remain valid.
    type Mixed = [i64, f64, string, bytes, datetime, duration];
    let dt = datetime:"2025-01-02T03:04:05Z";
    let dur = duration:2.5s;
    let bs = bytes:SGVsbG8=;
    let mix: Array<Mixed> = [1, 2.5, "hi", bs, dt, dur];
    let mix_back: Array<Mixed> = pack::read(pack::write_bytes(mix)$)$;
    let mp: Map<(i64, string), [bytes, duration]> = {(1, "a") => bs, (2, "b") => dur};
    let mp_back: Map<(i64, string), [bytes, duration]> = pack::read(pack::write_bytes(mp)$)$;

    (tags, same_back == same_id, av_back == av, mix_back == mix, mp_back == mp)
}"#,
    prints(r#"[[["user", i64:1], ["order", i64:2]], true, true, true, true]"#);
    FuseExpect::Jit
);

run!(
    pack_data_bound_hierarchy_subtyping,
    r#"{
    let from_json = 'a: JsonData |x: 'a| pack::write_bytes(x)$;
    let from_toml = 'a: TomlData |x: 'a| pack::write_bytes(x)$;
    let to_data = 'a: PackData |x: 'a| -> 'a {
        let need_data = 'd: Data |y: 'd| y;
        need_data(x)
    };
    let a: i64 = pack::read(from_json(42))$;
    let b: {x: string} = pack::read(from_toml({x: "ok"}))$;
    let c = to_data([i64:1, f64:2.5, bytes:SGVsbG8=]);
    (a, b.x, array::len(c))
}"#,
    prints(r#"[i64:42, "ok", i64:3]"#);
    FuseExpect::Jit
);

run!(
    pack_data_bound_not_implied_by_data,
    r#"{
    let f = 'a: Data |x: 'a| pack::write_bytes(x);
    f(1)
}"#,
    refused("PackData");
    FuseExpect::None
);

run!(
    pack_data_bound_not_implied_by_concrete,
    r#"{
    let f = 'a: Concrete + NoError |b: bytes| -> 'a pack::read(b)$;
    0
}"#,
    refused("PackData");
    FuseExpect::None
);

run!(
    pack_data_local_generic_defers_rigid_beside_abstract_to_call_site,
    r#"{
    type Id<'a> = Abstract<i64>;
    impl<'a> Cast for Id<'a> {};
    let u: Id<`User> = Id(1);
    let w = 'a: PackData |x: 'a| pack::write_bytes([x, u])$;
    let back: Array<[i64, Id<`User>]> = pack::read(w(42))$;
    array::len(back)
}"#,
    prints("i64:2");
    FuseExpect::Jit
);

run!(
    pack_data_local_generic_refuses_colliding_call_site,
    r#"{
    type Id<'a> = Abstract<i64>;
    impl<'a> Cast for Id<'a> {};
    let u: Id<`User> = Id(1);
    let o: Id<`Order> = Id(2);
    let w = 'a: PackData |x: 'a| pack::write_bytes([x, u])$;
    w(o)
}"#,
    refused("share the abstract tag Id");
    FuseExpect::None
);

run!(
    pack_data_sealed_module_refuses_rigid_beside_abstract,
    refused("PackData"),
    "/test.gx" => "mod m; let result = m::f(42)",
    "/test/m.gxi" => r#"type Id<'a> = Abstract<i64>; impl<'a> Cast for Id<'a>; val f: fn<'a: PackData>(['a, Id<`User>]) -> Result<bytes, `PackError(string)>"#,
    "/test/m.gx" => r#"impl<'a> Cast for Id<'a> {}; let f = |x| pack::write_bytes(x)"#
);

run!(
    pack_data_typedef_bound_refuses_colliding_abstracts,
    r#"{
    type Id<'a> = Abstract<i64>;
    impl<'a> Cast for Id<'a> {};
    type OnlyPack<'a: PackData> = 'a;
    let x: OnlyPack<[Id<`User>, Id<`Order>]> = Id(1);
    x
}"#,
    refused("share the abstract tag Id");
    FuseExpect::None
);

run!(
    toml_write_still_refuses_bare_toml_data_var,
    r#"{
    let f = 'a: TomlData |x: 'a| toml::write_str(x);
    f(1)
}"#,
    refused("Data + TomlData");
    FuseExpect::None
);

run!(
    toml_write_sealed_module_refuses_bare_toml_data_var,
    refused("Data + TomlData"),
    "/test.gx" => "mod m; let result = m::f(1)",
    "/test/m.gxi" => "val f: fn<'a: TomlData>(x: 'a) -> Result<string, `TomlError(string)>",
    "/test/m.gx" => "let f = |x| toml::write_str(x)"
);

run!(
    pack_data_sealed_module_refuses_aliased_rigid_beside_abstract,
    refused("PackData"),
    "/test.gx" => "mod m; let result = m::f(42)",
    "/test/m.gxi" => r#"type Id<'a> = Abstract<i64>; impl<'a> Cast for Id<'a>; type Alias<'x> = 'x; val f: fn<'a: PackData>([Alias<'a>, Id<`User>]) -> Result<bytes, `PackError(string)>"#,
    "/test/m.gx" => r#"impl<'a> Cast for Id<'a> {}; let f = |x| pack::write_bytes(x)"#
);

run!(
    pack_data_sealed_module_refuses_aliased_rigid_in_array_with_abstract,
    refused("PackData"),
    "/test.gx" => "mod m; let result = m::f(42)",
    "/test/m.gxi" => r#"type Id<'a> = Abstract<i64>; impl<'a> Cast for Id<'a>; type Alias<'x> = 'x; val f: fn<'a: PackData>(Alias<'a>) -> Result<bytes, `PackError(string)>"#,
    "/test/m.gx" => r#"impl<'a> Cast for Id<'a> {}; let u: Id<`User> = Id(1); let f = |x| pack::write_bytes([x, u])"#
);

run!(
    pack_data_sealed_module_accepts_aliased_non_abstract_rigid_beside_abstract,
    prints("i64:42"),
    "/test.gx" => "mod m; let back: [i64, m::Id<`User>] = pack::read(m::f(42)$)$; let result = back",
    "/test/m.gxi" => r#"type Id<'a> = Abstract<i64>; impl<'a> Cast for Id<'a>; type Alias<'x> = 'x; val f: fn<'a: i64>([Alias<'a>, Id<`User>]) -> Result<bytes, `PackError(string)>"#,
    "/test/m.gx" => r#"impl<'a> Cast for Id<'a> {}; let f = |x| pack::write_bytes(x)"#
    ; FuseExpect::None
);

run!(
    pack_data_sealed_module_refuses_unfilled_app_beside_abstract,
    refused("PackData"),
    "/test.gx" => "mod m; let result = m::g(m::mk_user(1))",
    "/test/m.gxi" => r#"type Id<'a> = Abstract<i64>; impl<'a> Cast for Id<'a>; trait Ctor { val f: fn(self<'a>) -> i64 }; impl Ctor for Id<'_>; val mk_user: fn(i64) -> Id<`User>; val g: fn<'c: Ctor>(['c<i64>, Id<`User>]) -> Result<bytes, `PackError(string)>"#,
    "/test/m.gx" => r#"impl<'a> Cast for Id<'a> {}; impl Ctor for Id<'_> { let f = |_| 0 }; let mk_user = |n| Id(n); let g = |x| pack::write_bytes(x)"#
);

run!(
    pack_data_sealed_module_refuses_unfilled_app_pair_with_distinct_args,
    refused("PackData"),
    "/test.gx" => "mod m; let result = m::g([1])",
    "/test/m.gxi" => r#"trait Ctor { val f: fn(self<'a>) -> i64 }; impl Ctor for Array<'_>; val g: fn<'c: Ctor>(['c<i64>, 'c<string>]) -> Result<bytes, `PackError(string)>"#,
    "/test/m.gx" => r#"impl Ctor for Array<'_> { let f = |_| 0 }; let g = |x| pack::write_bytes(x)"#
);

run!(
    pack_data_sealed_module_accepts_identical_unfilled_app_pair,
    prints("[i64:1]"),
    "/test.gx" => "mod m; let back: Array<i64> = pack::read(m::g([1])$)$; let result = back",
    "/test/m.gxi" => r#"trait Ctor { val f: fn(self<'a>) -> i64 }; impl Ctor for Array<'_>; val g: fn<'c: Ctor>(['c<i64>, 'c<i64>]) -> Result<bytes, `PackError(string)>"#,
    "/test/m.gx" => r#"impl Ctor for Array<'_> { let f = |_| 0 }; let g = |x| pack::write_bytes(x)"#
    ; FuseExpect::None
);

run!(
    pack_data_sealed_module_refuses_unfilled_app_holding_colliding_abstracts,
    refused("PackData"),
    "/test.gx" => "mod m; let result = m::g([])",
    "/test/m.gxi" => r#"type Id<'a> = Abstract<i64>; impl<'a> Cast for Id<'a>; trait Ctor { val f: fn(self<'a>) -> i64 }; impl Ctor for Array<'_>; val g: fn<'c: Ctor>('c<[Id<`User>, Id<`Order>]>) -> Result<bytes, `PackError(string)>"#,
    "/test/m.gx" => r#"impl<'a> Cast for Id<'a> {}; impl Ctor for Array<'_> { let f = |_| 0 }; let g = |x| pack::write_bytes(x)"#
);

run!(
    pack_data_union_dispatch_routes_non_pack_data_to_fallback_member,
    r#"{
    type Id<'a> = Abstract<i64>;
    impl<'a> Cast for Id<'a> {};
    let f = 'a: PackData, 'b: Any |x: ['a, 'b]| 1;
    let xs: Array<[Id<`User>, Id<`Order>]> = [Id(1)];
    (f(|z: i64| z), f(xs))
}"#,
    prints("[i64:1, i64:1]");
    FuseExpect::Jit
);

run!(
    pack_refuses_struct_union_differing_only_in_same_name_abstract,
    r#"{
    type Id<'a> = Abstract<i64>;
    impl<'a> Cast for Id<'a> {};
    type UserEvent = {id: Id<`User>, by: Id<`User>, at: i64};
    type OrderEvent = {id: Id<`Order>, by: Id<`Order>, at: i64};
    let o: Id<`Order> = Id(2);
    let u: Id<`User> = Id(1);
    let evs: Array<[UserEvent, OrderEvent]> = [{id: u, by: u, at: 1}, {id: o, by: o, at: 1}];
    pack::write_bytes(evs)
}"#,
    refused("share the abstract tag Id");
    FuseExpect::None
);

run!(
    pack_refuses_tuple_union_differing_only_in_same_name_abstract,
    r#"{
    type Id<'a> = Abstract<i64>;
    impl<'a> Cast for Id<'a> {};
    let u: Id<`User> = Id(1);
    let o: Id<`Order> = Id(2);
    let xs: Array<[(Id<`User>, i64), (Id<`Order>, i64)]> = [(u, 1), (o, 1)];
    pack::write_bytes(xs)
}"#,
    refused("share the abstract tag Id");
    FuseExpect::None
);

run!(
    pack_refuses_same_tag_variant_array_list_map_colliding_abstracts,
    r#"{
    type Id<'a> = Abstract<i64>;
    impl<'a> Cast for Id<'a> {};
    let u: Id<`User> = Id(1);
    let v: [`A(Id<`User>), `A(Id<`Order>)] = `A(u);
    pack::write_bytes(v)
}"#,
    refused("share the abstract tag Id");
    FuseExpect::None
);

run!(
    pack_refuses_array_union_of_same_name_abstracts,
    r#"{
    type Id<'a> = Abstract<i64>;
    impl<'a> Cast for Id<'a> {};
    let u: Id<`User> = Id(1);
    let v: [Array<Id<`User>>, Array<Id<`Order>>] = [u];
    pack::write_bytes(v)
}"#,
    refused("share the abstract tag Id");
    FuseExpect::None
);

run!(
    pack_refuses_map_union_of_same_name_abstracts,
    r#"{
    type Id<'a> = Abstract<i64>;
    impl<'a> Cast for Id<'a> {};
    let u: Id<`User> = Id(1);
    let v: [Map<i64, Id<`User>>, Map<i64, Id<`Order>>] = {1 => u};
    pack::write_bytes(v)
}"#,
    refused("share the abstract tag Id");
    FuseExpect::None
);

run!(
    pack_refuses_empty_container_sibling_with_colliding_abstract,
    r#"{
    type Id<'a> = Abstract<i64>;
    impl<'a> Cast for Id<'a> {};
    let u: Id<`User> = Id(1);
    let v: [(Array<i64>, Id<`User>), (Array<string>, Id<`Order>)] = ([], u);
    pack::write_bytes(v)
}"#,
    refused("share the abstract tag Id");
    FuseExpect::None
);

run!(
    pack_accepts_disjoint_composite_unions_with_same_name_abstracts,
    r#"{
    type Id<'a> = Abstract<i64>;
    impl<'a> Cast for Id<'a> {};
    let u: Id<`User> = Id(1);
    let o: Id<`Order> = Id(2);

    type S1 = [{a: Id<`User>}, {b: Id<`Order>}];
    let s1: Array<S1> = [{a: u}, {b: o}];
    let s1_back: Array<S1> = pack::read(pack::write_bytes(s1)$)$;

    type S2 = [{k: `A, id: Id<`User>}, {k: `B, id: Id<`Order>}];
    let s2: Array<S2> = [{k: `A, id: u}, {k: `B, id: o}];
    let s2_back: Array<S2> = pack::read(pack::write_bytes(s2)$)$;

    type T1 = [(i64, Id<`User>), (string, Id<`Order>)];
    let t1: Array<T1> = [(1, u), ("x", o)];
    let t1_back: Array<T1> = pack::read(pack::write_bytes(t1)$)$;

    type C1 = [Array<Id<`User>>, List<Id<`Order>>];
    let c1: Array<C1> = [[u], [<o>]];
    let c1_back: Array<C1> = pack::read(pack::write_bytes(c1)$)$;

    type M1 = [Map<`A, Id<`User>>, Map<`B, Id<`Order>>];
    let m1: Array<M1> = [{`A => u}, {`B => o}];
    let m1_back: Array<M1> = pack::read(pack::write_bytes(m1)$)$;

    [s1_back == s1, s2_back == s2, t1_back == t1, c1_back == c1, m1_back == m1]
}"#,
    prints("[true, true, true, true, true]");
    FuseExpect::Jit
);

run!(
    pack_refuses_self_applied_alias_hiding_colliding_abstract,
    r#"{
    type Id<'a> = Abstract<i64>;
    impl<'a> Cast for Id<'a> {};
    type Same<'x> = 'x;
    let u: Id<`User> = Id(1);
    let v: [Same<Same<Id<`User>>>, Id<`Order>] = u;
    pack::write_bytes(v)
}"#,
    refused("share the abstract tag Id");
    FuseExpect::None
);

run!(
    pack_data_sealed_module_refuses_rigid_in_struct_and_beside_composite,
    refused("PackData"),
    "/test.gx" => "mod m; let result = m::f({id: 1})",
    "/test/m.gxi" => r#"type Id<'a> = Abstract<i64>; impl<'a> Cast for Id<'a>; val f: fn<'a: PackData>([{id: 'a}, {id: Id<`User>}]) -> Result<bytes, `PackError(string)>"#,
    "/test/m.gx" => r#"impl<'a> Cast for Id<'a> {}; let f = |x| pack::write_bytes(x)"#
);

run!(
    pack_data_sealed_module_refuses_rigid_beside_composite_with_abstract,
    refused("PackData"),
    "/test.gx" => "mod m; let result = m::f(1)",
    "/test/m.gxi" => r#"type Id<'a> = Abstract<i64>; impl<'a> Cast for Id<'a>; val f: fn<'a: PackData>(['a, {id: Id<`User>}]) -> Result<bytes, `PackError(string)>"#,
    "/test/m.gx" => r#"impl<'a> Cast for Id<'a> {}; let f = |x| pack::write_bytes(x)"#
);

run!(
    pack_data_sealed_module_refuses_unfilled_app_inside_struct,
    refused("PackData"),
    "/test.gx" => "mod m; let result = m::g({x: m::mk_user(1)})",
    "/test/m.gxi" => r#"type Id<'a> = Abstract<i64>; impl<'a> Cast for Id<'a>; trait Ctor { val f: fn(self<'a>) -> i64 }; impl Ctor for Id<'_>; val mk_user: fn(i64) -> Id<`User>; val g: fn<'c: Ctor>([{x: 'c<i64>}, {x: Id<`User>}]) -> Result<bytes, `PackError(string)>"#,
    "/test/m.gx" => r#"impl<'a> Cast for Id<'a> {}; impl Ctor for Id<'_> { let f = |_| 0 }; let mk_user = |n| Id(n); let g = |x| pack::write_bytes(x)"#
);

// The stored form tells two members apart wherever one part of them does: a
// number by its type, an array from a list or a tuple, a tag from a string,
// an abstract from its data, a struct by its fields.
run!(
    pack_tells_same_name_abstracts_apart_by_the_parts_beside_them,
    r#"{
    type Id<'a> = Abstract<i64>;
    impl<'a> Cast for Id<'a> {};
    type Meters = Abstract<f64>;
    impl Cast for Meters {};
    let u: Id<`User> = Id(1);
    let o: Id<`Order> = Id(1);

    type A = [(Id<`User>, i64), (Id<`Order>, u64)];
    let a: Array<A> = [(u, 1), (o, u64:1)];
    let a_back: Array<A> = pack::read(pack::write_bytes(a)$)$;

    type B = [(Id<`User>, f32), (Id<`Order>, f64)];
    let b: Array<B> = [(u, f32:1.5), (o, 1.5)];
    let b_back: Array<B> = pack::read(pack::write_bytes(b)$)$;

    type C = [(Id<`User>, Array<i64>), (Id<`Order>, List<i64>)];
    let c: Array<C> = [(u, [1]), (o, [<1>]), (u, []), (o, [<>])];
    let c_back: Array<C> = pack::read(pack::write_bytes(c)$)$;

    type D = [`A(Id<`Order>, i64), `A(Id<`User>, string)];
    let d: Array<D> = [`A(o, 5), `A(u, "5")];
    let d_back: Array<D> = pack::read(pack::write_bytes(d)$)$;

    type E = [`A(Id<`Order>, string), `A(Id<`User>, `Foo)];
    let e: Array<E> = [`A(o, "Foo"), `A(u, `Foo)];
    let e_back: Array<E> = pack::read(pack::write_bytes(e)$)$;

    type F = [`A(Id<`Order>, (i64, i64)), `A(Id<`User>, Array<i64>)];
    let f: Array<F> = [`A(o, (1, 2)), `A(u, [1, 2])];
    let f_back: Array<F> = pack::read(pack::write_bytes(f)$)$;

    type G = [`A(Id<`Order>, Meters), `A(Id<`User>, f64)];
    let g: Array<G> = [`A(o, Meters(3.0)), `A(u, 3.0)];
    let g_back: Array<G> = pack::read(pack::write_bytes(g)$)$;

    type H = [`A({id: Id<`User>}), `A({id: Id<`Order>, opt: [i64, null]})];
    let h: Array<H> = [`A({id: u}), `A({id: o, opt: null})];
    let h_back: Array<H> = pack::read(pack::write_bytes(h)$)$;

    type I = [Error<(Id<`Order>, string)>, Error<(Id<`User>, i64)>];
    let i: Array<I> = [error((o, "5")), error((u, 5))];
    let i_back: Array<I> = pack::read(pack::write_bytes(i)$)$;

    type J = [`A(Id<`User>, i64), `A(Id<`Order>, f64)];
    let j: Array<J> = [`A(u, 1), `A(o, 1.0)];
    let j_back: Array<J> = pack::read(pack::write_bytes(j)$)$;

    type K = [Error<(Id<`User>, i64)>, Error<(Id<`Order>, f64)>];
    let k: Array<K> = [error((u, 1)), error((o, 1.0))];
    let k_back: Array<K> = pack::read(pack::write_bytes(k)$)$;

    [
        a == a_back, b == b_back, c == c_back, d == d_back, e == e_back,
        f == f_back, g == g_back, h == h_back, i == i_back,
        j == j_back, k == k_back
    ]
}"#,
    prints("[true, true, true, true, true, true, true, true, true, true, true]");
    FuseExpect::Jit
);

// Beside an abstract no member of a union is one its value simply is, and the
// value still reads back as the member it was stored as. Members are tried in
// the order of their names, the wrong one first here.
run!(
    pack_reads_the_member_that_was_written_beside_an_abstract,
    r#"{
    type W = Abstract<i64>;
    impl Cast for W {};
    let id = W(1);

    type A1 = `Put({id: W, zip: i64});
    type A2 = `Put({id: W, zip: string});
    type A = [A1, A2];
    let a: Array<A> = [`Put({id, zip: "02134"}), `Put({id, zip: 2134})];
    let a_back: Array<A> = pack::read(pack::write_bytes(a)$)$;

    type B1 = {id: W, n: i64};
    type B2 = {id: W, n: u64};
    type B3 = {id: W, n: f64};
    type B = [B1, B2, B3];
    let b: Array<B> = [{id, n: 1}, {id, n: u64:1}, {id, n: 1.0}];
    let b_back: Array<B> = pack::read(pack::write_bytes(b)$)$;

    type C1 = `Ev({id: W, n: [i64, null]});
    type C2 = `Ev({id: W});
    type C = [C1, C2];
    let c: Array<C> = [`Ev({id}), `Ev({id, n: null}), `Ev({id, n: 1})];
    let c_back: Array<C> = pack::read(pack::write_bytes(c)$)$;

    type D1 = Map<string, (W, i64)>;
    type D2 = Map<string, (W, string)>;
    type D = [D1, D2, Array<(W, bool)>];
    let d: Array<D> = [{"k" => (id, "7")}, {"k" => (id, 7)}, [(id, true)]];
    let d_back: Array<D> = pack::read(pack::write_bytes(d)$)$;

    ("[a_back]", "[b_back]", "[c_back]", "[d_back]")
}"#,
    prints(r#"["[`Put({id: W(1), zip: \"02134\"}), `Put({id: W(1), zip: 2134})]", "[{id: W(1), n: 1}, {id: W(1), n: u64:1}, {id: W(1), n: 1.0}]", "[`Ev({id: W(1)}), `Ev({id: W(1), n: null}), `Ev({id: W(1), n: 1})]", "[{\"k\" => (W(1), \"7\")}, {\"k\" => (W(1), 7)}, [(W(1), true)]]"]"#);
    FuseExpect::Jit
);

// A record a program with other declarations of these types wrote reads as the
// member that holds its fields as they were written, one it lacks null and one
// no member takes dropped. A field a member converts is not dropped for one that
// need not.
run!(
    pack_reads_a_record_of_another_declaration,
    r#"{
    type N1 = {id: i64, v: i64};
    type N2 = {id: i64, v: string};
    type N3 = {id: i64, v: string, z: [i64, null]};
    let more: [N1, N2] = pack::read(pack::write_bytes({id: 1, v: "05", x: true})$)$;
    type I = {k: i64};
    let inside: [{i: I, v: i64}, {i: I, v: string}] =
        pack::read(pack::write_bytes({i: {k: 1, x: 2}, v: "05"})$)$;
    let fewer: [N1, N3] = pack::read(pack::write_bytes({id: 1, v: "05"})$)$;
    let tagged: Array<[`A({id: i64}), `A(N1), `A(N2), `B]> =
        pack::read(pack::write_bytes([`A({id: 1, v: "05", x: true}), `B])$)$;
    let widened: [{id: i64, v: f64}, {id: i64}] =
        pack::read(pack::write_bytes({id: 1, v: 2})$)$;
    "[more] [inside] [fewer] [tagged] [widened]"
}"#,
    prints(r#""{id: 1, v: \"05\"} {i: {k: 1}, v: \"05\"} {id: 1, v: \"05\", z: null} [`A({id: 1, v: \"05\"}), `B] {id: 1, v: 2.0}""#);
    FuseExpect::Jit
);

// A type that takes any value reads an abstract as its data, so a member that
// names the abstract is the one it is read as.
run!(
    pack_reads_an_abstract_as_the_member_that_names_it,
    r#"{
    type W = Abstract<i64>;
    impl Cast for W {};
    type A1 = {x: Any, n: i64};
    type A2 = {x: W, n: i64};
    type A = [A1, A2];
    let a: Array<A> = [{x: W(1), n: 1}, {x: "s", n: 2}];
    let a_back: Array<A> = pack::read(pack::write_bytes(a)$)$;
    type B1 = {x: array, n: i64};
    type B2 = {x: Array<W>, n: i64};
    type B = [B1, B2];
    let b: Array<B> = [{x: [W(1)], n: 1}, {x: [1], n: 2}];
    let b_back: Array<B> = pack::read(pack::write_bytes(b)$)$;
    "[a_back] [b_back]"
}"#,
    prints(r#""[{n: 1, x: W(1)}, {n: 2, x: \"s\"}] [{n: 1, x: [W(1)]}, {n: 2, x: [1]}]""#);
    FuseExpect::Jit
);

// `Any` or `array` in another part, where it holds plain data, changes nothing
// of that: the member that reads the whole value back is the one.
run!(
    pack_reads_an_abstract_beside_a_part_of_any_type,
    r#"{
    type W = Abstract<i64>;
    impl Cast for W {};
    type A1 = {p: Any, x: Any};
    type A2 = {p: Any, x: W};
    type A = [A1, A2];
    let a: Array<A> = [{p: 1, x: W(1)}, {p: [2], x: "s"}];
    let a_back: Array<A> = pack::read(pack::write_bytes(a)$)$;
    type B1 = `B(array, Any);
    type B2 = `B(array, Array<W>);
    type B = [B1, B2];
    let b: Array<B> = [`B([1], [W(1)]), `B([1], 2)];
    let b_back: Array<B> = pack::read(pack::write_bytes(b)$)$;
    "[a_back] [b_back]"
}"#,
    prints(r#""[{p: 1, x: W(1)}, {p: [2], x: \"s\"}] [`B([1], [W(1)]), `B([1], 2)]""#);
    FuseExpect::Jit
);

// What was written as one member and that member's `from_value` refuses is
// an error, never another member.
run!(
    pack_refused_by_the_member_that_was_written_is_an_error,
    r#"{
    type W = Abstract<i64>;
    impl Cast for W { let from_value = |v| error(`InvalidCast("no W")) };
    type A = [{x: W, n: string}, {x: Any, n: i64}];
    let a: A = {x: W(1), n: "5"};
    let r: Result<A, pack::ReadError> = pack::read(pack::write_bytes(a)$);
    "[r]"
}"#,
    prints(r#""error:`InvalidCast(\"x: can't cast 1 to W: no W\")""#);
    FuseExpect::Jit
);

run!(
    pack_accepts_int_vs_real_beside_colliding_abstracts_outside_cross_class,
    r#"{
    type Id<'a> = Abstract<i64>;
    impl<'a> Cast for Id<'a> {};
    let u: Id<`User> = Id(1);
    let o: Id<`Order> = Id(2);
    type V = [(Id<`User>, i64), (Id<`Order>, f64)];
    let xs: Array<V> = [(u, 1), (o, 1.0), (o, 1.5)];
    let back: Array<V> = pack::read(pack::write_bytes(xs)$)$;
    let kind = |x: V| select x { (Id<`User>, i64) as (_, n) => ("u", n), (Id<`Order>, f64) as (_, f) => ("o", cast<i64>(f)$) };
    (back == xs, array::map(back, kind))
}"#,
    prints(r#"[true, [["u", i64:1], ["o", i64:1], ["o", i64:1]]]"#);
    FuseExpect::Jit
);

run!(
    pack_data_sealed_module_refuses_chained_rigid_bounds_order_independently_a_sub_b,
    refused("PackData"),
    "/test.gx" => "mod m; let result = m::f(1, 2)",
    "/test/m.gxi" => r#"val f: fn<'b: PackData, 'a: 'b + PackData>('a, 'b) -> Result<bytes, `PackError(string)>"#,
    "/test/m.gx" => r#"let f = 'b: PackData, 'a: 'b + PackData |x: 'a, y: 'b| { let a: [(Array<i64>, 'a), (Array<string>, 'b)] = ([], x); let b: [(Array<i64>, 'a), (Array<string>, 'b)] = ([], y); pack::write_bytes([a, b]) }"#
);

run!(
    pack_data_sealed_module_refuses_chained_rigid_bounds_order_independently_b_sub_a,
    refused("PackData"),
    "/test.gx" => "mod m; let result = m::f(1, 2)",
    "/test/m.gxi" => r#"val f: fn<'a: PackData, 'b: 'a + PackData>('a, 'b) -> Result<bytes, `PackError(string)>"#,
    "/test/m.gx" => r#"let f = 'a: PackData, 'b: 'a + PackData |x: 'a, y: 'b| { let a: [(Array<i64>, 'a), (Array<string>, 'b)] = ([], x); let b: [(Array<i64>, 'a), (Array<string>, 'b)] = ([], y); pack::write_bytes([a, b]) }"#
);
