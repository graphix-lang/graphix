use anyhow::Result;
use arcstr::literal;
use graphix_package_core::{
    run,
    testing::{FuseExpect, eval_modes, prints, refused},
};
use netidx::subscriber::Value;

run!(json_i64, r#"{let v: i64 = json::read(json::write_str(42)$)?; v}"#, |v: Result<&Value>| {
    matches!(v, Ok(Value::I64(42)))
}; FuseExpect::None);

run!(json_f64, r#"{let v: f64 = json::read(json::write_str(3.14)$)?; v}"#, |v: Result<&Value>| {
    matches!(v, Ok(Value::F64(f)) if *f == 3.14)
}; FuseExpect::None);

run!(json_bool, r#"{let v: bool = json::read(json::write_str(true)$)?; v}"#, |v: Result<&Value>| {
    matches!(v, Ok(Value::Bool(true)))
}; FuseExpect::None);

run!(json_null, r#"{let v: null = json::read(json::write_str(null)$)?; v}"#, |v: Result<&Value>| {
    matches!(v, Ok(Value::Null))
}; FuseExpect::None);

run!(json_string, r#"{let v: string = json::read(json::write_str("hello")$)?; v}"#, |v: Result<&Value>| {
    matches!(v, Ok(Value::String(s)) if &**s == "hello")
}; FuseExpect::None);

run!(json_array, r#"{
    let arr: Array<i64> = json::read(json::write_str([1, 2, 3])$)?;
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

run!(json_struct, r#"{
    type S = {x: i64, y: string};
    let obj: S = json::read(json::write_str({x: 42, y: "hi"})$)?;
    obj
}"#, |v: Result<&Value>| {
    // a struct comes back as a sorted array of pairs
    format!("{}", v.unwrap()) == r#"[["x", i64:42], ["y", "hi"]]"#
}; FuseExpect::None);

// An optional field reads the array it holds, and an optional small
// integer that does not hold the number is an InvalidCast, never absent.
run!(json_optional_fields_read_exactly, r#"{
    type W = {small: [i8, null], weights: [Array<f64>, null]};
    let w: W = json::read("{\"small\": 7, \"weights\": \[1, 2\]}")?;
    let r: Result<{small: [i8, null]}, json::ReadError> =
        json::read("{\"small\": 300}");
    (w, select r { error as e => "[e]", _ => "read" })
}"#, prints(r#"[[["small", i8:7], ["weights", [f64:1., f64:2.]]], "error:`InvalidCast(\"small: can't cast 300 to [i8, null]: no primitive conversion\")"]"#); FuseExpect::Jit);

// A stream that reads with a buffer gives one JSON value a call and is
// left right after it. A value refused for its type is taken, so the next
// call is past it, and the end of the stream is the error `Eof.
run!(json_reads_a_stream_one_value_a_call, r##"{
    type Rec = {id: i64, name: string};
    let c = sys::io::cursor(r#"{"id": 1, "name": "a", "x": 0}
{"id": 2, "name": "b"} 4 {"id": 3, "name": "c"}"#);
    let mut go = 0;
    let r: Result<Rec, json::ReadError> = json::read(go ~ c);
    go <- select count(r) { n if n < 5 => n, _ => never() };
    array::group(r, |i, _| i == 5)
}"##, prints(r#"[[["id", i64:1], ["name", "a"]], [["id", i64:2], ["name", "b"]], error:["InvalidCast", "can't cast 4 to { id: i64, name: string }: not a struct"], [["id", i64:3], ["name", "c"]], error:"Eof"]"#); FuseExpect::Jit);

// Calls made faster than a stream answers are answered in order, each
// after the one before.
run!(json_stream_reads_of_one_site_queue, r##"{
    let c = sys::io::cursor("1 2 3 4");
    let mut step = 0;
    step <- select step { n if n < 3 => n + 1, _ => never() };
    let r: Result<i64, json::ReadError> = json::read(step ~ c);
    array::group(r, |i, _| i == 4)
}"##, prints("[i64:1, i64:2, i64:3, i64:4]"); FuseExpect::Jit);

// A stream's values arrive in batches to its end, a batch a cycle where no
// clock paces them, and the request that finds none left answers `Eof.
run!(json_read_many_delivers_a_stream_in_batches, r##"{
    let c = sys::io::cursor("1 2 3 4 5");
    let r: Result<[`Eof, Array<i64>], json::ReadError> = json::read_many(#batch: 2, c);
    array::group(r, |n, _| n == 4)
}"##, prints(r#"[[i64:1, i64:2], [i64:3, i64:4], [i64:5], "Eof"]"#); FuseExpect::None);

// `All is no cap on a batch: every value the stream holds. A number at
// the end of what was read may go on, so it waits for what follows it.
// A stream with no value answers `Eof first.
run!(json_read_many_reads_all_and_an_empty_stream, r##"{
    let a: Result<[`Eof, Array<string>], json::ReadError> =
        json::read_many(#batch: `All, sys::io::cursor(r#""a" "b" "c""#));
    let n: Result<[`Eof, Array<i64>], json::ReadError> =
        json::read_many(#batch: `All, sys::io::cursor("1 2 3"));
    let b: Result<[`Eof, Array<i64>], json::ReadError> = json::read_many(sys::io::cursor(""));
    (array::group(a, |n, _| n == 2), array::group(n, |n, _| n == 3), b)
}"##, prints(r#"[[["a", "b", "c"], "Eof"], [[i64:1, i64:2], [i64:3], "Eof"], "Eof"]"#); FuseExpect::None);

// A clock paces the reading: one batch for the stream, one for the `Next,
// and none read ahead, so after `Stop the stream stands right after the
// last value delivered.
run!(json_read_many_reads_a_batch_a_next, r##"{
    let c = sys::io::cursor("1 2 3 4 5 6");
    let mut clock: sys::io::Clock = never();
    let r: Result<[`Eof, Array<i64>], json::ReadError> = json::read_many(#batch: 2, #clock: clock, c);
    clock <- select count(r) { n@ 1 => n ~ `Next, n@ 2 => n ~ `Stop, _ => never() };
    let mut stopping = never();
    stopping <- select count(r) { n@ 2 => n ~ null, _ => never() };
    let mut stopped = never();
    stopped <- stopping;
    let rest: Result<i64, json::ReadError> = json::read(stopped ~ c);
    array::group(any(r, rest), |n, _| n == 3)
}"##, prints(r#"[[i64:1, i64:2], [i64:3, i64:4], i64:5]"#); FuseExpect::None);

// A `Next that arrives while a batch is being read is counted, never
// lost: three asked at once are three batches.
run!(json_read_many_counts_the_nexts_of_a_burst, r##"{
    let c = sys::io::cursor("1 2 3 4 5");
    let mut clock: sys::io::Clock = never();
    let r: Result<[`Eof, Array<i64>], json::ReadError> = json::read_many(#batch: 2, #clock: clock, c);
    let first = select count(r) { n@ 1 => n ~ `Next, _ => never() };
    clock <- first;
    clock <- first;
    clock <- first;
    array::group(r, |n, _| n == 4)
}"##, prints(r#"[[i64:1, i64:2], [i64:3, i64:4], [i64:5], "Eof"]"#); FuseExpect::None);

// The values before one that does not read as its type are delivered,
// and the next request answers its error and takes it alone: the error
// ends the reading, and the stream delivered again reads on past it.
run!(json_read_many_ends_at_an_error, r##"{
    let c = sys::io::cursor(r#"1 2 "x" 4 5"#);
    let mut s = c;
    let r: Result<[`Eof, Array<i64>], json::ReadError> = json::read_many(#batch: 4, s);
    let mut failed = never();
    failed <- select r { error as e => e ~ null, _ => never() };
    s <- failed ~ c;
    array::group(r, |_, v| select v { `Eof => true, _ => false })
}"##, prints(r#"[[i64:1, i64:2], error:["InvalidCast", "can't cast \"x\" to i64: no primitive conversion"], [i64:4], [i64:5], "Eof"]"#); FuseExpect::None);

// One value takes at most `#limit` bytes. A value over it that the stream
// holds whole is refused and taken: `read` answers the error, and
// `read_many` the values before it, then the error, and the stream
// delivered again reads on past it.
run!(stream_reads_refuse_a_value_over_the_limit, r##"{
    let one: Result<Array<i64>, json::ReadError> =
        json::read(#limit: u64:8, sys::io::cursor(r#"[1, 2, 3, 4, 5, 6, 7, 8]"#));
    let c = sys::io::cursor(r#"[1] [2] [3, 4, 5, 6, 7, 8, 9] [10] [11]"#);
    let mut s = c;
    let r: Result<[`Eof, Array<Array<i64>>], json::ReadError> =
        json::read_many(#limit: u64:8, s);
    let mut failed = never();
    failed <- select r { error as e => e ~ null, _ => never() };
    s <- failed ~ c;
    let fits: Result<Array<i64>, json::ReadError> =
        json::read(#limit: u64:24, sys::io::cursor(r#"[1, 2, 3, 4, 5, 6, 7, 8]"#));
    (one, fits, array::group(r, |_, v| select v { `Eof => true, _ => false }))
}"##, prints(r#"[error:["IOError", "InvalidInput", "a value of more than 8 bytes: raise #limit to read it"], [i64:1, i64:2, i64:3, i64:4, i64:5, i64:6, i64:7, i64:8], [[[i64:1], [i64:2]], error:["IOError", "InvalidInput", "a value of more than 8 bytes: raise #limit to read it"], [[i64:10], [i64:11]], "Eof"]]"#); FuseExpect::None);

// A value with no end is refused as soon as the stream holds more than
// `#limit` bytes of it, where a reader with no limit would hold all the
// stream sends. Nothing is taken, since nothing says where it ends: the
// bytes read are the stream's still.
run!(stream_reads_stop_at_a_value_with_no_end, r##"{
    use sys::io::Read;
    type Slow = Abstract<sys::io::Cursor>;
    impl Read for Slow {
        let read = |s, n| Read::read(s.0, select n { k if k > u64:3 => k ~ u64:3, k => k })
    };
    let b = sys::io::buffered(Slow(sys::io::cursor(r#""a string that never ends, three bytes a read"#)));
    let r: Result<string, json::ReadError> = json::read(#limit: u64:8, b);
    let held = select Read::read(r ~ b, u64:4)$ { `Eof => "<eof>", b => buffer::to_string(b)$ };
    (r, held)
}"##, prints(r#"[error:["IOError", "InvalidInput", "a value of more than 8 bytes: raise #limit to read it"], "\"a s"]"#); FuseExpect::Jit);

// A packed value over the limit is refused as a JSON one is.
run!(pack_reads_refuse_a_value_over_the_limit, r##"{
    let c = sys::io::cursor(pack::write_bytes("a string of more than eight bytes")$);
    let over: Result<string, pack::ReadError> = pack::read(#limit: u64:8, c);
    let fits: Result<string, pack::ReadError> =
        pack::read(sys::io::cursor(pack::write_bytes("a string of more than eight bytes")$));
    (over, fits)
}"##, prints(r#"[error:["IOError", "InvalidInput", "a value of more than 8 bytes: raise #limit to read it"], "a string of more than eight bytes"]"#); FuseExpect::Jit);

// A batch is what the stream holds, up to its size: a reader waits for
// one value at most, never for a batch to fill. Here the writer stays
// open, and the value it wrote arrives all the same.
run!(json_read_many_does_not_wait_for_a_batch, r##"{
    use sys::io::Write;
    let mut server: sys::tcp::TcpStream = never();
    let srv = sys::tcp::serve(#addr: "127.0.0.1:0", #handler: |c: sys::tcp::TcpStream| server <- c)?;
    let addr = sys::tcp::server_addr(srv);
    let client = sys::tcp::connect(addr)?;
    let written = Write::write_exact(client, buffer::from_string("42 "))?;
    let r: Result<[`Eof, Array<i64>], json::ReadError> = json::read_many(written ~ server);
    r
}"##, prints(r#"[i64:42]"#); FuseExpect::Jit);

// A value larger than the buffer its reader asks for is read all the
// same: what a read cut short is carried in front of the next.
run!(stream_reads_carry_a_value_across_its_buffers, r##"{
    type Rec = {id: i64, name: string};
    let text = r#"{"id": 1, "name": "a"} {"id": 2, "name": "bb"} {"id": 3, "name": "ccc"}"#;
    let j: Result<[`Eof, Array<Rec>], json::ReadError> =
        json::read_many(#buf_size: u64:5, #batch: 2, sys::io::cursor(text));
    let one: Result<Array<i64>, json::ReadError> =
        json::read(#buf_size: u64:3, sys::io::cursor(r#"[10, 20, 30, 40]"#));
    let packed = buffer::concat(pack::write_bytes("longer than the buffer")$, pack::write_bytes("b")$);
    let p: Result<[`Eof, Array<string>], pack::ReadError> =
        pack::read_many(#buf_size: u64:4, #batch: `All, sys::io::cursor(packed));
    (array::group(j, |n, _| n == 4), one, array::group(p, |n, _| n == 3))
}"##, prints(r#"[[[[["id", i64:1], ["name", "a"]]], [[["id", i64:2], ["name", "bb"]]], [[["id", i64:3], ["name", "ccc"]]], "Eof"], [i64:10, i64:20, i64:30, i64:40], [["longer than the buffer"], ["b"], "Eof"]]"#); FuseExpect::None);

// Packed values read off a stream as JSON values do: one a call, then
// the rest in batches.
run!(pack_reads_a_stream, r##"{
    use sys::io::Write;
    type Rec = {id: i64, tag: string};
    let out = sys::io::cursor_mut("");
    let w1 = Write::write_exact(out, pack::write_bytes({id: 1, tag: "a"})$)$;
    let w2 = Write::write_exact(w1 ~ out, pack::write_bytes({id: 2, tag: "b"})$)$;
    let w3 = Write::write_exact(w2 ~ out, pack::write_bytes({id: 3, tag: "c"})$)$;
    let c = sys::io::cursor(sys::io::take(w3 ~ out)$);
    let first: Result<Rec, pack::ReadError> = pack::read(c);
    let rest: Result<[`Eof, Array<Rec>], pack::ReadError> = pack::read_many(#batch: 1, first ~ c);
    array::group(any(first, rest), |n, _| n == 4)
}"##, prints(r#"[[["id", i64:1], ["tag", "a"]], [[["id", i64:2], ["tag", "b"]]], [[["id", i64:3], ["tag", "c"]]], "Eof"]"#); FuseExpect::None);

// A value written to a stream is a line of JSON and a batch is a line a
// value, so values written one after another read back apart; packed
// values frame themselves. A value the writer refuses is the write's
// error, and nothing is written.
run!(stream_writers_write_what_the_readers_read, r##"{
    type Rec = {id: i64, name: string};
    let out = sys::io::cursor_mut("");
    let w1 = json::write(out, {id: 1, name: "a"})?;
    let w2 = json::write_many(w1 ~ out, w1 ~ [{id: 2, name: "b"}, {id: 3, name: "c"}])?;
    let w3 = json::write(w2 ~ out, w2 ~ 4)?;
    let w4 = json::write(w3 ~ out, w3 ~ 5)?;
    let n: Map<Any, i64> = {`A => 1, "A" => 2};
    let refused = json::write(w4 ~ out, w4 ~ n);
    let text = buffer::to_string(sys::io::take(refused ~ out)?)?;
    let pout = sys::io::cursor_mut("");
    let p1 = pack::write(pout, {id: 9, name: "z"})?;
    let p2 = pack::write_many(p1 ~ pout, p1 ~ [{id: 10, name: "y"}, {id: 11, name: "x"}])?;
    let packed = sys::io::take(p2 ~ pout)?;
    let back: Result<[`Eof, Array<Rec>], pack::ReadError> = pack::read_many(sys::io::cursor(packed));
    (text, refused, array::group(back, |n, _| n == 2))
}"##, prints(r###"["{\"id\":1,\"name\":\"a\"}\n{\"id\":2,\"name\":\"b\"}\n{\"id\":3,\"name\":\"c\"}\n4\n5\n", error:["JsonError", "two keys write as the same JSON data"], [[[["id", i64:9], ["name", "z"]], [["id", i64:10], ["name", "y"]], [["id", i64:11], ["name", "x"]]], "Eof"]]"###); FuseExpect::Jit);

// A typed read of text answers in the cycle its text arrives, as
// `str::parse` does: each text is beside its own reading, never the one
// before.
run!(text_reads_answer_in_the_cycle_of_their_text, r#"{
    let mut step = 0;
    step <- select step { n if n < 3 => n + 1, _ => never() };
    let j: i64 = json::read("[step]")$;
    let t: {v: i64} = toml::read("v = [step]")$;
    let p: i64 = pack::read(pack::write_bytes(step)$)$;
    array::group((step, j, t.v, p), |i, _| i == 4)
}"#, prints("[[i64:0, i64:0, i64:0, i64:0], [i64:1, i64:1, i64:1, i64:1], [i64:2, i64:2, i64:2, i64:2], [i64:3, i64:3, i64:3, i64:3]]"); FuseExpect::Jit);

// A typed read takes the fields its target names and drops the rest, at
// every depth. `#strict` refuses a field the target does not name, and
// either way a refusal names the field and the path to it.
run!(json_reads_the_fields_its_target_names, r##"{
    type Item = {name: string, qty: i64};
    type Order = {id: i64, items: Array<Item>};
    type R = Result<Order, json::ReadError>;
    let doc = r#"{"id": 1, "at": "now", "items": [{"name": "a", "qty": 2, "sku": 9}]}"#;
    let o: Order = json::read(doc)?;
    let strict: R = json::read(#strict: true, doc);
    let missing: R = json::read(r#"{"id": 1, "items": [{"name": "a"}]}"#);
    let bad: R = json::read(r#"{"id": 1, "items": [{"name": "a", "qty": []}]}"#);
    let said = |r: R| select r { error as e => "[e]", _ => "read" };
    (o, said(strict), said(missing), said(bad))
}"##, prints(r##"[[["id", i64:1], ["items", [[["name", "a"], ["qty", i64:2]]]]], "error:`InvalidCast(\"can't cast [[\\\"at\\\", \\\"now\\\"], [\\\"id\\\", 1], [\\\"items\\\", [[[\\\"name\\\", \\\"a\\\"], [\\\"qty\\\", 2], [\\\"sku\\\", 9]]]]] to { id: i64, items: Array<Item> }: the type names no field at\")", "error:`InvalidCast(\"items[0]: can't cast [[\\\"name\\\", \\\"a\\\"]] to { name: string, qty: i64 }: the field qty is missing\")", "error:`InvalidCast(\"items[0].qty: can't cast [] to i64: no primitive conversion\")"]"##); FuseExpect::Jit);

// TOML, pack and a sqlite row read the fields the target names too.
run!(toml_and_pack_read_the_fields_their_target_names, r#"{
    type T = {a: i64};
    type R = Result<T, [`TomlError(string), `InvalidCast(string)]>;
    type P = Result<T, pack::ReadError>;
    let t: T = toml::read("a = 1\nb = 2")?;
    let ts: R = toml::read(#strict: true, "a = 1\nb = 2");
    let packed = pack::write_bytes({a: 1, b: "x"})?;
    let p: T = pack::read(packed)?;
    let ps: P = pack::read(#strict: true, packed);
    (t, select ts { error as e => "[e]", _ => "read" }, p, select ps { error as e => "[e]", _ => "read" })
}"#, prints(r##"[[["a", i64:1]], "error:`InvalidCast(\"can't cast [[\\\"a\\\", 1], [\\\"b\\\", 2]] to { a: i64 }: the type names no field b\")", [["a", i64:1]], "error:`InvalidCast(\"can't cast {a: 1, b: \\\"x\\\"} to { a: i64 }: the type names no field b\")"]"##); FuseExpect::Jit);

run!(json_read_bytes, r#"{
    let b = json::write_bytes(42)$;
    let v: i64 = json::read(b)?;
    v
}"#, |v: Result<&Value>| {
    matches!(v, Ok(Value::I64(42)))
}; FuseExpect::None);

run!(json_pretty, r#"{
    let compact = json::write_str({a: 1, b: 2})$;
    let pretty = json::write_str(#pretty: true, {a: 1, b: 2})$;
    str::len(pretty) > str::len(compact)
}"#, |v: Result<&Value>| {
    matches!(v, Ok(Value::Bool(true)))
}; FuseExpect::Jit);

run!(json_invalid, r#"{
    let r: Result<i64, json::ReadError> = json::read("not json{{{");
    is_err(r)
}"#, |v: Result<&Value>| {
    matches!(v, Ok(Value::Bool(true)))
}; FuseExpect::Jit);

run!(json_nested, r#"{
    type Nested = {items: Array<i64>, meta: {count: i64}};
    let obj: Nested = json::read(json::write_str({items: [1, 2], meta: {count: 2}})$)?;
    obj
}"#, prints(r#"[["items", [i64:1, i64:2]], ["meta", [["count", i64:2]]]]"#); FuseExpect::None);

// json over a tcp stream, read back from the other end.
run!(json_stream_tcp, r#"{
    use sys::io::{Read, Write};
    use sys::tcp::Socket;
    type Msg = {age: i64, name: string};
    let mut server: sys::tcp::TcpStream = never();
    let srv = sys::tcp::serve(#addr: "127.0.0.1:0", #handler: |c: sys::tcp::TcpStream| server <- c)?;
    let addr = sys::tcp::server_addr(srv);
    let client = sys::tcp::connect(addr)?;
    let written = Write::write_exact(client, json::write_bytes({name: "alice", age: 30})?)?;
    Socket::shutdown(written ~ client)?;
    let msg: Msg = json::read(Read::read_all(server)?)?;
    msg.name
}"#, |v: Result<&Value>| {
    matches!(v, Ok(Value::String(s)) if &**s == "alice")
}; FuseExpect::Jit);

// json over a tcp stream, read back into a nested struct.
run!(json_stream_nested, r#"{
    use sys::io::{Read, Write};
    use sys::tcp::Socket;
    type Inner = {label: string, value: i64};
    type Outer = {items: Array<Inner>, count: i64};
    let mut server: sys::tcp::TcpStream = never();
    let srv = sys::tcp::serve(#addr: "127.0.0.1:0", #handler: |c: sys::tcp::TcpStream| server <- c)?;
    let addr = sys::tcp::server_addr(srv);
    let client = sys::tcp::connect(addr)?;
    let data: Outer = {items: [{label: "a", value: 1}, {label: "b", value: 2}], count: 2};
    let written = Write::write_exact(client, json::write_bytes(data)?)?;
    Socket::shutdown(written ~ client)?;
    let out: Outer = json::read(Read::read_all(server)?)?;
    let items = out.items;
    out.count + (items[0]$).value + (items[1]$).value
}"#, |v: Result<&Value>| {
    matches!(v, Ok(Value::I64(5)))
}; FuseExpect::Jit);

// A struct round-trip through a json string with a typed read.
run!(json_struct_cast, r#"{
    type Point = {x: i64, y: i64};
    let p: Point = {x: 10, y: 20};
    let s = json::write_str(p)$;
    let p2: Point = json::read(s)?;
    p2.x * 100 + p2.y
}"#, |v: Result<&Value>| {
    matches!(v, Ok(Value::I64(1020)))
}; FuseExpect::Jit);

// A nested struct round-trip through a json string.
run!(json_nested_struct_cast, r#"{
    type Inner = {label: string, value: i64};
    type Outer = {items: Array<Inner>, count: i64};
    let data: Outer = {items: [{label: "a", value: 1}, {label: "b", value: 2}], count: 2};
    let s = json::write_str(data)$;
    let out: Outer = json::read(s)?;
    let items = out.items;
    out.count + (items[0]$).value + (items[1]$).value
}"#, |v: Result<&Value>| {
    matches!(v, Ok(Value::I64(5)))
}; FuseExpect::Jit);

// data is never read into an error, and an error never casts into data
const JSON_READ_NEVER_AN_ERROR: &str = r##"
{
  type JE = json::ReadError;
  let forged: Result<{port: i64}, JE> = json::read(r#"["JsonError", "forged"]"#);
  let sel = select json::read(r#"{"x": 1, "y": 2}"#) {
    error as _ => "err",
    {x: f64, y: f64} as p => "ok [p.x]"
  };
  let c: Result<i64, [`InvalidCast(string), `X]> = cast<i64>(error(`X));
  (str::contains(#part: "InvalidCast", "[forged]"), sel, str::contains(#part: "an error is not data", "[c]"))
}
"##;

run!(json_read_never_an_error, JSON_READ_NEVER_AN_ERROR, |v: Result<&Value>| match v {
    Ok(Value::Array(a)) => {
        a.len() == 3
            && a[0] == Value::Bool(true)
            && a[1] == Value::String(literal!("ok 1.0"))
            && a[2] == Value::Bool(true)
    }
    _ => false,
});

// What json::write_str makes of a datetime and of bytes reads back, and a
// map key is written bare.
run!(json_round_trips, r#"{
    let d = datetime:"2020-01-02T03:04:05Z";
    let b = bytes:AQID;
    let d2: datetime = json::read(json::write_str(d)$)$;
    let b2: bytes = json::read(json::write_str(b)$)$;
    let m = json::write_str({"a" => 1})$;
    (d2 == d, b2 == b, m)
}"#, |v: Result<&Value>| match v {
    Ok(Value::Array(a)) => {
        a.len() == 3
            && a[0] == Value::Bool(true)
            && a[1] == Value::Bool(true)
            && a[2] == Value::String(literal!("{\"a\":1}"))
    }
    _ => false,
}; FuseExpect::Jit);

// A value writes as its type says, whatever its contents: pairs are an
// array in any order, a struct is an object, and a List is a flat array
// that reads back at any length.
run!(
    json_writes_by_type,
    r#"{
    let sorted: Array<(string, i64)> = [("a", 1), ("b", 2)];
    let unsorted: Array<(string, i64)> = [("b", 1), ("a", 2)];
    let s = {a: 1, b: 2};
    let l = list::from_array(array::init(200, |i| i));
    let l2: List<i64> = json::read(json::write_str(l)$)$;
    (json::write_str(sorted)$, json::write_str(unsorted)$, json::write_str(s)$, l2 == l)
}"#,
    |v: Result<&Value>| match v {
        Ok(Value::Array(a)) => {
            a.len() == 4
                && a[0] == Value::String(literal!(r#"[["a",1],["b",2]]"#))
                && a[1] == Value::String(literal!(r#"[["b",1],["a",2]]"#))
                && a[2] == Value::String(literal!(r#"{"a":1,"b":2}"#))
                && a[3] == Value::Bool(true)
        }
        _ => false,
    }
);

/// What json::write_str writes, json::read reads back: `leaf`, of type
/// `typ` and written as `containers` containers, round-trips under the
/// most arrays the reader takes around it, and under one more is refused
/// on write.
async fn deepest_written_reads_back(
    typ: &str,
    leaf: &str,
    containers: usize,
) -> Result<()> {
    let program = |n: usize| {
        let typ = format!("{}{typ}{}", "Array<".repeat(n), ">".repeat(n));
        let v = format!("{}{leaf}{}", "[".repeat(n), "]".repeat(n));
        format!(
            "{{ let v: {typ} = {v}; \
             select json::write_str(v) {{ \
               error as e => \"WRITE [e]\", \
               s => {{ let r: Result<{typ}, json::ReadError> = json::read(s); \
                 select r {{ error as e => \"READ [e]\", _ => \"ok\" }} }} \
             }} }}"
        )
    };
    let n = 127 - containers;
    let deepest = eval_modes(&program(n), crate::TEST_REGISTER).await?;
    assert_eq!(deepest, Ok(Value::String(literal!("ok"))), "{typ} under {n}");
    match eval_modes(&program(n + 1), crate::TEST_REGISTER).await? {
        Ok(Value::String(s)) if s.starts_with("WRITE") => (),
        r => panic!("{typ} under {}: {r:?}", n + 1),
    }
    Ok(())
}

#[tokio::test(flavor = "multi_thread")]
async fn the_deepest_written_value_reads_back() -> Result<()> {
    deepest_written_reads_back("i64", "1", 0).await
}

/// An empty container is a container though it holds no leaf.
#[tokio::test(flavor = "multi_thread")]
async fn an_empty_innermost_container_counts() -> Result<()> {
    deepest_written_reads_back("Array<i64>", "[]", 1).await?;
    deepest_written_reads_back("Map<string, i64>", "{}", 1).await
}

// Two map keys are never merged into one: a key type other than string
// writes pairs (in TOML inside a table), and two keys that write as one
// value (under `Any`) are refused.
run!(json_keys_writing_alike_are_not_merged, r#"{
    let m: Map<Any, i64> = {1 => 10, "1" => 20};
    let n: Map<Any, i64> = {`A => 1, "A" => 2};
    "[json::write_str(m)] [toml::write_str({m})] [json::write_str(n)]"
}"#, |v: Result<&Value>| {
    matches!(v, Ok(Value::String(s))
        if s.contains(r#"[[1,10],["1",20]]"#) && s.contains(r#"m = [[1, 10], ["1", 20]]"#)
            && s.contains("two keys write as the same JSON data"))
}; FuseExpect::Jit);

// An f32 is written as the number the program holds, not its exact f64
// widening, by json and toml alike, and reads back to itself.
run!(f32_written_as_held, r#"{
    let v = {c: f32:0.1};
    let s = json::write_str(v)$;
    let t = toml::write_str(v)$;
    let back: {c: f32} = json::read(s)$;
    "[s] [str::trim(t)] [back.c == f32:0.1]"
}"#, |v: Result<&Value>| {
    matches!(v, Ok(Value::String(s)) if &**s == r#"{"c":0.1} c = 0.1 true"#)
}; FuseExpect::Jit);

// A reference is not data: a writer's `Data` bound refuses one the check
// sees, and the writers refuse one only the value holds rather than write
// its cell.
run!(writers_refuse_a_typed_reference, r#"{
    let x = 5;
    json::write_str({a: &x, b: 1})
}"#, refused("{ a: &i64, b: i64 } is not data: data holds no function and no reference"); FuseExpect::None);

run!(writers_refuse_references, r#"{
    let x = 5;
    let v: Any = {a: &x, b: 1};
    let j = select json::write_str(v) { error as e => "[e]", s => s };
    let t = select toml::write_str(v) { error as e => "[e]", s => s };
    let h = select hbs::render("{{a}}", v) { error as e => "[e]", s => s };
    "[j]|[t]|[h]"
}"#, |v: Result<&Value>| {
    matches!(v, Ok(Value::String(s)) if &**s == r#"error:`JsonError("a reference is not data")|error:`TomlError("a reference is not data")|error:`HbsError("a reference is not data")"#)
}; FuseExpect::Jit);

run!(writers_refuse_functions, r#"{
    let v: Any = {a: |x: i64| x + 1, b: 1};
    let j = select json::write_str(v) { error as e => "[e]", s => s };
    let t = select toml::write_str(v) { error as e => "[e]", s => s };
    let h = select hbs::render("{{a}}", v) { error as e => "[e]", s => s };
    "[j]|[t]|[h]"
}"#, |v: Result<&Value>| {
    matches!(v, Ok(Value::String(s)) if &**s == r#"error:`JsonError("a function or a value of a type backed by Rust is not data")|error:`TomlError("a function or a value of a type backed by Rust is not data")|error:`HbsError("a function or a value of a type backed by Rust is not data")"#)
}; FuseExpect::Jit);

run!(json_composite_key_uses_pairs, r#"json::write_str({[1, 2] => 3})$"#, |v: Result<&Value>| {
    matches!(v, Ok(Value::String(s)) if &**s == r#"[[[1,2],3]]"#)
}; FuseExpect::None);

// json and toml write a list as a flat array and read it back so: a list
// whose last element is an empty array keeps it.
run!(flat_list_round_trips, r#"{
    type T = {xs: List<Array<i64>>};
    let a: T = {xs: [<[1, 2], []>]};
    let b: T = {xs: [<[], []>]};
    let ja: T = json::read(json::write_str(a)$)$;
    let jb: T = json::read(json::write_str(b)$)$;
    let ta: T = toml::read(toml::write_str(a)$)$;
    let tb: T = toml::read(toml::write_str(b)$)$;
    (list::len(ja.xs), list::len(jb.xs), list::len(ta.xs), list::len(tb.xs))
}"#, |v: Result<&Value>| {
    matches!(v, Ok(v) if v.to_string() == "[i64:2, i64:2, i64:2, i64:2]")
}; FuseExpect::Jit);

// An untyped array is never a list's cells: cast to a list it converts
// element by element, whatever its last element is, and a list written
// by pack, json or toml reads back whole.
run!(untyped_arrays_cast_to_lists_whole, r#"{
    let a: Any = [[1], []];
    let b: Any = [[1], [2]];
    let c: Any = [[1], [2], []];
    let la: List<Array<i64>> = cast<List<Array<i64>>>(a)$;
    let lb: List<Array<i64>> = cast<List<Array<i64>>>(b)$;
    let lc: List<Array<i64>> = cast<List<Array<i64>>>(c)$;
    let l: List<Array<i64>> = [<[1, 2], []>];
    let j: List<Array<i64>> = json::read(json::write_str(l)$)$;
    let p: List<Array<i64>> = pack::read(pack::write_bytes(l)$)$;
    (list::len(la), list::len(lb), list::len(lc), json::write_str(l)$, j, p)
}"#, |v: Result<&Value>| {
    matches!(v, Ok(v) if v.to_string()
        == r#"[i64:2, i64:2, i64:3, "[[1,2],[]]", [[i64:1, i64:2], []], [[i64:1, i64:2], []]]"#)
}; FuseExpect::Jit);

// A bare variant casts to its tag; data reads into each form a union
// holds by its own class first.
run!(composite_casts_by_form, r#"{
    let tag = cast<string>(`Ready)$;
    let s: [string, `A] = cast<[string, `A]>("A")$;
    let t: [`A, `B] = cast<[`A, `B]>("A")$;
    let pair: (i64, string) = pack::read(pack::write_bytes((1, "x"))$)$;
    (tag, select s { string as _ => "string", `A => "tag" }, t, pair)
}"#, |v: Result<&Value>| {
    matches!(v, Ok(v) if v.to_string() == r#"["Ready", "string", "A", [i64:1, "x"]]"#)
}; FuseExpect::Jit);

// A writer reads a value's kind markers, never its data form: a union
// member is the one the value is (a struct beside null, a tuple of pairs
// beside null, an inline struct under a nullable), and a list's elements
// keep their type.
run!(writers_choose_members_by_kind, r#"{
    let f: [{a: i64}, null] = {a: 1};
    let c: [((string, i64), (string, i64)), null] = (("a", 1), ("b", 2));
    let l: List<Array<(string, i64)>> = [<[("a", 1)]>];
    let o: [{a: Array<(string, i64)>, b: i64}, null] = {a: [("k", 1)], b: 7};
    let t = toml::write_str({v: f})$;
    "[json::write_str(f)$] [json::write_str(c)$] [json::write_str(l)$] [json::write_str(o)$] [str::trim(t)]"
}"#, |v: Result<&Value>| {
    matches!(v, Ok(Value::String(s)) if &**s
        == "{\"a\":1} [[\"a\",1],[\"b\",2]] [[[\"a\",1]]] {\"a\":[[\"k\",1]],\"b\":7} [v]\na = 1")
}; FuseExpect::Jit);

// A map keyed by datetimes or durations is written as its pairs, each key
// as such a value is, so it reads back into its type.
run!(time_map_keys_read_back, r#"{
    type E = json::ReadError;
    let m: Map<datetime, i64> = {datetime:"2020-01-01T00:00:00Z" => 1};
    let d: Map<duration, i64> = {duration:1.5s => 2};
    let m2: Result<Map<datetime, i64>, E> = json::read(json::write_str(m)$);
    let d2: Result<Map<duration, i64>, E> = json::read(json::write_str(d)$);
    (json::write_str(m)$, m2$ == m, json::write_str(d)$, d2$ == d)
}"#, |v: Result<&Value>| {
    matches!(v, Ok(v) if v.to_string()
        == r#"["[[\"2020-01-01T00:00:00+00:00\",1]]", true, "[[1.5,2]]", true]"#)
}; FuseExpect::Jit);

// A map is an object only under the key type `string`, whatever its keys
// write as: one keyed by bare variants or by an abstract string type is
// written as its pairs, and reads back into its type.
run!(string_data_map_keys_read_back, r#"{
    type E = json::ReadError;
    type Id = Abstract<string>;
    impl Cast for Id {};
    let m: Map<[`A, `B], i64> = {`A => 1, `B => 2};
    let i: Map<Id, i64> = {Id("abc") => 3};
    let s: Map<string, i64> = {"abc" => 3};
    let m2: Result<Map<[`A, `B], i64>, E> = json::read(json::write_str(m)$);
    let i2: Result<Map<Id, i64>, E> = json::read(json::write_str(i)$);
    let s2: Result<Map<string, i64>, E> = json::read(json::write_str(s)$);
    (json::write_str(m)$, m2$ == m, json::write_str(i)$, i2$ == i, json::write_str(s)$, s2$ == s)
}"#, prints(r#"["[[\"A\",1],[\"B\",2]]", true, "[[{\"Id\":\"abc\"},3]]", true, "{\"abc\":3}", true]"#); FuseExpect::Jit);

// An integer or decimal target reads a number's text exactly, refusing
// what does not fit, a float target the float nearest it, and a read with
// neither an f64.
run!(json_number_read_exactly, r#"{
    type E = json::ReadError;
    let show = |r: Result<[i64, decimal, f64], E>| select r { error as _ => "refused", v => "[v]" };
    let a: Result<i64, E> = json::read("-9223372036854775809");
    let b: Result<i64, E> = json::read("-9223372036854776000");
    let c: Result<i64, E> = json::read("9007199254740993.0");
    let d: Result<decimal, E> = json::read("12345678901234567890.123456789");
    let e: Result<{n: i64, x: f64}, E> = json::read("{\"n\": 1, \"x\": 0.30000000000000000001}");
    let f: Result<Array<Any>, E> = json::read("\[9007199254740993.5, 0.1\]");
    (show(a), show(b), show(c), show(d), e$.x, f$)
}"#, prints(r#"["refused", "refused", "9007199254740993", "12345678901234567890.123456789", f64:0.3, [f64:9007199254740994., f64:0.1]]"#); FuseExpect::Jit);

// Exactness is the position's: beside an integer field, a number read
// into Any or a string is the f64 a read with no integer gives, and one
// read into a decimal stays exact.
run!(json_exact_number_is_per_position, r#"{
    type E = json::ReadError;
    let a: Result<{n: i64, s: string, xs: Array<Any>}, E> = json::read(
        "{\"n\": 1, \"s\": 0.1000000000000000000001, \"xs\": \[0.1000000000000000000001, 9007199254740993.5\]}"
    );
    let b: Result<{d: decimal, x: Any}, E> = json::read(
        "{\"d\": 0.1000000000000000000001, \"x\": 0.1000000000000000000001}"
    );
    (a$.s, a$.xs, b$.d, b$.x)
}"#, prints(r#"["0.1", [f64:0.1, f64:9007199254740994.], decimal:0.1000000000000000000001, f64:0.1]"#); FuseExpect::None);

// A number past f64's range is an error, never a NaN the text never held.
run!(json_number_out_of_range, r#"{
    let r: Result<f64, json::ReadError> = json::read("1e400");
    select r { error as e => "[e]", v => "[v]" }
}"#, |v: Result<&Value>| {
    matches!(v, Ok(Value::String(s)) if s.starts_with("error:`JsonError(\"number out of range"))
}; FuseExpect::Jit);

/// Bytes are written as an array: one container more.
#[tokio::test(flavor = "multi_thread")]
async fn written_bytes_count_as_a_container() -> Result<()> {
    deepest_written_reads_back("bytes", "bytes:AQID", 1).await
}

run!(
    composite_map_keys_use_pairs,
    r#"{
    type E = json::ReadError;
    let round_trip = 'k: Ordered + Concrete + JsonData |m: Map<'k, i64>| {
        let r: Result<Map<'k, i64>, E> = json::read(json::write_str(m)$);
        select r { error as _ => false, v => v == m }
    };
    [round_trip({(1, 2) => 3}), round_trip({{a: 1} => 2}),
     round_trip({[1, 2] => 3}), round_trip({list::from_array([1, 2]) => 3}),
     round_trip({`A(1) => 2}), round_trip({null => 1}),
     round_trip({buffer::from_string("hi") => 1})]
}
"#,
    prints("[true, true, true, true, true, true, true]")
);

// A map's form follows its key type alone: an object under `string`, its
// pairs under any other, whatever its keys are, and either reads back.
run!(
    mixed_class_map_keys_use_pairs,
    r#"{
    type E = json::ReadError;
    let round_trip = 'k: Ordered + Concrete + JsonData |m: Map<'k, i64>| {
        let r: Result<Map<'k, i64>, E> = json::read(json::write_str(m)$);
        select r { error as _ => false, v => v == m }
    };
    let a: Map<[`S(string), `I(i64)], i64> = {`I(1) => 1, `S("a") => 2};
    let b: Map<bool, i64> = {true => 1};
    (
        [round_trip(a), round_trip(b), round_trip({1 => 2}), round_trip({"x" => 2})],
        json::write_str(b)$,
        json::write_str({1 => 2})$,
        json::write_str({"x" => 2})$
    )
}
"#,
    prints(r#"[[true, true, true, true], "[[true,1]]", "[[1,2]]", "{\"x\":2}"]"#)
);

// Every union in a type JSON reads or writes tells its members apart by a
// tag: an integer beside a whole f32 or duration, which JSON writes as a
// float, is refused as a target, a written value and a map key.
run!(
    json_target_float_beside_an_integer_refused,
    r#"{
    let r: Result<[duration, i64], json::ReadError> =
        json::read("2.0");
    r
}"#,
    refused(
        "'b: JsonData refuses [i64, duration]: i64 in [i64, duration] has no tag (a \
         variant's, or an abstract type's name), so what another member writes as \
         JSON data may read back as it"
    )
);

run!(
    json_map_key_float_beside_an_integer_refused,
    r#"{
    let m: Map<[duration, i64], i64> = {duration:2.s => 1, 3 => 2};
    json::write_str(m)
}"#,
    refused(
        "'a: JsonData refuses Map<[i64, duration], i64>: i64 in [i64, duration] has no tag"
    )
);

run!(
    json_target_f32_beside_an_integer_refused,
    r#"{
    let v: [f32, i64] = f32:2.0;
    json::write_str(v)
}"#,
    refused("'a: JsonData refuses [i64, f32]: i64 in [i64, f32] has no tag")
);

// A typedef applied to arguments expands once for each list of them, so
// the check of a recursion that passes its parameter on ends.
run!(
    json_applied_recursive_typedef_reads_back,
    r#"{
    type R<'a> = [`Nil, `Cons('a, R<'a>)];
    type E = json::ReadError;
    let v: R<u64> = `Cons(u64:1, `Cons(u64:2, `Nil));
    let r: Result<R<u64>, E> = json::read(json::write_str(v)$);
    (r$ == v, r$)
}"#,
    prints("[true, [\"Cons\", u64:1, [\"Cons\", u64:2, \"Nil\"]]]")
);

// An abstract value is written inside an object its type's name keys, so
// it reads back through its from_value beside a variant, whatever that
// from_value reads.
run!(
    json_abstract_reading_by_from_value_beside_a_payload_variant_reads_back,
    r#"{
    type Id = Abstract<i64>;
    impl Cast for Id {
        let from_value = |v| select cast<i64>(v) {
            error as _ => select cast<string>(v) { error as e => e, s => Id(str::len(s)) },
            i => Id(i)
        }
    };
    type E = json::ReadError;
    let rt = |v: [Id, `B(string)]| -> bool {
        let r: Result<[Id, `B(string)], E> = json::read(json::write_str(v)$);
        r$ == v
    };
    [rt(Id(3)), rt(`B("x")), rt(`B("12"))]
}"#,
    prints("[true, true, true]");
    FuseExpect::None
);

// Two keys of a map under `Any` that write as one value are refused when
// written: the reader would merge them.
run!(colliding_pair_keys_are_refused, r#"{
    let m: Map<Any, i64> = {(1, 2) => 1, [<1, 2>] => 2};
    select json::write_str({keys: m}) {
        error as e => "[e]",
        _ => "written"
    }
}"#, |v: Result<&Value>| {
    matches!(v, Ok(Value::String(s)) if s.contains("two keys"))
}; FuseExpect::Jit);

run!(colliding_bytes_and_array_keys_are_refused, r#"{
    let m: Map<Any, i64> = {bytes:AQI= => 1, [1, 2] => 2};
    select json::write_str({keys: m}) {
        error as e => "[e]",
        _ => "written"
    }
}"#, |v: Result<&Value>| {
    matches!(v, Ok(Value::String(s)) if s.contains("two keys"))
}; FuseExpect::Jit);

run!(decimal_excess_precision_rounds, r#"{
    let text = "12345678901234567890.123456789123";
    let expected = decimal:12345678901234567890.123456789;
    let a: Result<decimal, json::ReadError> = json::read(text);
    let b: Result<decimal, `ParseError(string)> = str::parse(text);
    let c = cast<decimal>(text);
    [a$ == expected, b$ == expected, c$ == expected]
}"#, prints("[true, true, true]"); FuseExpect::Jit);

// A decimal is written as an exact JSON number, so it reads back as
// itself.
run!(json_decimal_written_as_an_exact_number, r#"{
    type E = json::ReadError;
    let d = decimal:12345678901234567890.123456789;
    let u: [decimal, null] = decimal:1.10;
    let back: Result<[decimal, null], E> = json::read(json::write_str(u)$);
    let exact: Result<decimal, E> = json::read(json::write_str(d)$);
    (json::write_str(d)$, json::write_str(u)$, back$ == u, exact$ == d)
}"#, prints(r#"["12345678901234567890.123456789", "1.10", true, true]"#); FuseExpect::None);

// A decimal of seventeen significant digits round trips: JSON reads its
// text as the f64 it names, which casts to the decimal by its shortest
// text.
run!(json_seventeen_digit_decimal_round_trips, r#"{
    type E = json::ReadError;
    let v: Array<decimal> = [decimal:0.30000000000000004, decimal:1.0000000000000002, decimal:0.1234567890123456];
    let j = json::write_str(v)$;
    let back: Result<Array<decimal>, E> = json::read(j);
    (j, back$, back$ == v)
}"#, prints(r#"["[0.30000000000000004,1.0000000000000002,0.1234567890123456]", [decimal:0.30000000000000004, decimal:1.0000000000000002, decimal:0.1234567890123456], true]"#);
    FuseExpect::Jit);

// A DAG of named unions is walked once per name: the check of a Result
// over it (`NoError`), json's member choice and the typed printer each
// expand a name once a walk.
run!(json_and_print_over_a_dag_of_named_unions, r#"{
    type E = json::ReadError;
    type L1 = [`A, `B];
    type M1 = [`A, `C];
    type L2 = [L1, M1];
    type M2 = [M1, L1];
    type L3 = [L2, M2];
    type M3 = [M2, L2];
    type L4 = [L3, M3];
    type M4 = [M3, L3];
    type L5 = [L4, M4];
    type M5 = [M4, L4];
    type L6 = [L5, M5];
    type M6 = [M5, L5];
    type L7 = [L6, M6];
    type M7 = [M6, L6];
    type L8 = [L7, M7];
    type M8 = [M7, L7];
    type L9 = [L8, M8];
    type M9 = [M8, L8];
    type L10 = [L9, M9];
    type M10 = [M9, L9];
    type L11 = [L10, M10];
    type M11 = [M10, L10];
    type L12 = [L11, M11];
    type M12 = [M11, L11];
    type L13 = [L12, M12];
    type M13 = [M12, L12];
    type L14 = [L13, M13];
    type M14 = [M13, L13];
    let v: Array<[L14, `D(i64)]> = [`C, `D(1)];
    let r: Result<L14, E> = `B;
    let back: Result<Array<[L14, `D(i64)]>, E> = json::read(json::write_str(v)$);
    (json::write_str(v)$, "[v]", "[r]", back$ == v)
}"#, prints(r#"["[\"C\",[\"D\",1]]", "[`C, `D(1)]", "`B", true]"#); FuseExpect::Jit);

/// The forms JSON and TOML write: abstract values, `Transparent`, a
/// union of tags, an option, a map keyed by strings and one keyed by an
/// abstract type.
const FORMS: &str = r#"
type Ito = Abstract<i64>;
impl Cast for Ito {
    let to_value = |x: Ito| x.0;
    let from_value = |v| select cast<i64>(v) { error as e => e, n => Ito(n) }
};
type Port = Abstract<u16>;
impl Cast for Port {};
type Doc = {
    i: Ito,
    p: Port,
    t: Transparent<Port>,
    o: [Transparent<Port>, null],
    u: Array<[Ito, Port, `A, `B(i64), null]>,
    m: Map<string, Ito>,
    k: Map<Ito, string>
};
let d: Doc = {
    i: Ito(3),
    p: Port(u16:80),
    t: Transparent(Port(u16:81)),
    o: null,
    u: [Ito(4), Port(u16:82), `A, `B(5), null],
    m: {"a" => Ito(6)},
    k: {Ito(7) => "seven"}
};
"#;

fn with_forms(body: &str) -> String {
    format!("{{{FORMS}{body}}}")
}

// An abstract value is written inside an object its type's name keys, its
// data inside (its to_value, else its representation at its own type),
// and `Transparent<T>` writes T's data bare; a union of tags beside null
// and a map keyed by an abstract type, written as its pairs, read back.
run!(json_forms_read_back, &with_forms(r#"
type E = json::ReadError;
let e: Doc = {d with o: Transparent(Port(u16:83))};
let j = json::write_str(d)$;
let back: Result<Doc, E> = json::read(j);
let eb: Result<Doc, E> = json::read(json::write_str(e)$);
(j, back$ == d, eb$ == e)
"#), prints(r#"["{\"i\":{\"Ito\":3},\"k\":[[{\"Ito\":7},\"seven\"]],\"m\":{\"a\":{\"Ito\":6}},\"o\":null,\"p\":{\"Port\":80},\"t\":81,\"u\":[{\"Ito\":4},{\"Port\":82},\"A\",[\"B\",5],null]}", true, true]"#); FuseExpect::Jit);

// A read takes an abstract value only from the object its type's name
// keys, and under `Transparent` only its data bare.
run!(json_abstract_reads_only_its_object, &with_forms(r#"
type E = json::ReadError;
let bare: Result<Ito, E> = json::read("3");
let other: Result<Ito, E> = json::read("{\"Port\": 3}");
let t: Result<Transparent<Ito>, E> = json::read("3");
let tw: Result<Transparent<Ito>, E> = json::read("{\"Ito\": 3}");
(bare, other, t$ == Transparent(Ito(3)), tw)
"#), prints(r#"[error:["InvalidCast", "can't cast 3 to Ito: expected an object whose one key is Ito"], error:["InvalidCast", "can't cast [[\"Port\", 3]] to Ito: expected an object whose one key is Ito"], true, error:["InvalidCast", "can't cast [[\"Ito\", 3]] to Ito: can't cast [[\"Ito\", 3]] to i64: no primitive conversion"]]"#); FuseExpect::Jit);

// A `T` written bare that writes null reads back from `[Transparent<T>,
// null]` as the option's null.
run!(json_transparent_null_reads_back_as_the_option, r#"{
    type Z = Abstract<i64>;
    impl Cast for Z {
        let to_value = |z: Z| -> [i64, null] select z.0 { 0 => null, n => n };
        let from_value = |v| select cast<[i64, null]>(v) {
            error as e => e,
            null as _ => Z(0),
            n => Z(n)
        }
    };
    type E = json::ReadError;
    let a: [Transparent<Z>, null] = Transparent(Z(0));
    let b: [Transparent<Z>, null] = Transparent(Z(5));
    let ra: Result<[Transparent<Z>, null], E> = json::read(json::write_str(a)$);
    let rb: Result<[Transparent<Z>, null], E> = json::read(json::write_str(b)$);
    (json::write_str(a)$, ra$, rb$ == b)
}"#, prints(r#"["null", null, true]"#); FuseExpect::Jit);

// An abstract type whose representation holds itself is a union of tags,
// which the check walks once.
run!(json_abstract_holding_itself_reads_back, r#"{
    type N = Abstract<[N, `L(i64)]>;
    impl Cast for N {};
    type E = json::ReadError;
    let v = N(N(`L(1)));
    let r: Result<N, E> = json::read(json::write_str(v)$);
    (json::write_str(v)$, r$ == v)
}"#, prints(r#"["{\"N\":{\"N\":[\"L\",1]}}", true]"#); FuseExpect::Jit);

// A union whose members a tag does not tell apart is refused as a written
// value too: an abstract type beside a number, `Transparent` beside a tag,
// two members under one tag, an open member beside another, and
// `Transparent` over a type that is not abstract.
run!(
    json_written_untagged_union_refused,
    r#"{
    type Ito = Abstract<i64>;
    impl Cast for Ito {};
    let v: [Ito, u8] = u8:3;
    json::write_str(v)
}"#,
    refused("'a: JsonData refuses [u8, Ito]: u8 in [u8, Ito] has no tag")
);

run!(
    json_written_transparent_beside_a_tag_refused,
    r#"{
    type P = Abstract<i64>;
    impl Cast for P {};
    let v: [Transparent<P>, `A] = `A;
    json::write_str(v)
}"#,
    refused(
        "'a: JsonData refuses [Transparent<P>, `A]: Transparent<P> in [Transparent<P>, `A] has no tag"
    )
);

run!(
    json_members_sharing_a_tag_refused,
    r#"{
    type A = Abstract<i64>;
    impl Cast for A {};
    let v: [A, `A] = `A;
    json::write_str(v)
}"#,
    refused("'a: JsonData refuses [A, `A]: A and `A in [A, `A] share the tag A")
);

// A variant written through a name is the variant: two spellings of one
// type under one tag are one member, and it reads back.
run!(
    json_one_variant_through_a_name_reads_back,
    r#"{
    type K = string;
    type AK = [`A(K), `B];
    type E = json::ReadError;
    let x: Array<[`A(K), `A(string), `B]> = [`A("x"), `B];
    let y: Array<[AK, `A(string)]> = [`A("y"), `B];
    let (jx, jy) = (json::write_str(x)$, json::write_str(y)$);
    let rx: Result<Array<[`A(K), `A(string), `B]>, E> = json::read(jx);
    let ry: Result<Array<[AK, `A(string)]>, E> = json::read(jy);
    (jx, jy, rx$ == x, ry$ == y)
}"#,
    prints(r#"["[[\"A\",\"x\"],\"B\"]", "[[\"A\",\"y\"],\"B\"]", true, true]"#)
);

run!(
    json_one_tag_over_two_types_through_a_name_refused,
    r#"{
    type K = i64;
    let x: Array<[`A(K), `A(string)]> = [`A(1)];
    json::write_str(x)
}"#,
    refused("share the tag A")
);

run!(
    json_open_member_beside_a_tag_judged_at_the_call,
    r#"{
    let f = |b: bool, x| json::write_str(select b { true => `A, false => x });
    f(true, `B)
}"#,
    prints(r#""\"A\"""#)
);

run!(
    json_open_member_beside_a_tag_refused_at_an_untagged_call,
    r#"{
    let f = |b: bool, x| json::write_str(select b { true => `A, false => x });
    f(true, 5)
}"#,
    refused("'a: JsonData refuses [i64, `A]: i64 in [i64, `A] has no tag")
);

run!(
    json_transparent_over_a_type_not_abstract_refused,
    r#"{
    let v: Transparent<i64> = Transparent(3);
    json::write_str(v)
}"#,
    refused(
        "'a: JsonData refuses Transparent<i64>: Transparent<i64> holds a type that is not abstract, which JSON writes bare already"
    )
);

// A `Transparent` over a definition's own variable is judged where it is
// written, at the definition, never at a call's type. One over a type the
// definition knows is refused.
run!(
    json_transparent_over_a_definitions_variable_judged_at_the_call,
    r#"{
    type Port = Abstract<u16>;
    impl Cast for Port {};
    let w = |x| json::write_str(Transparent(x));
    let o = |x| json::write_str([Transparent(x), null]);
    (w(Port(u16:80))$, w(3)$, o(1)$)
}"#,
    refused("'a: JsonData refuses Transparent<i64>: Transparent<i64> holds a type that is not abstract, which JSON writes bare already");
    FuseExpect::None
);

run!(
    json_transparent_over_a_type_the_definition_knows_refused,
    r#"{
    let w = |x| json::write_str((Transparent(3), x));
    w(1)
}"#,
    refused("Transparent<i64> holds a type that is not abstract")
);

/// Abstract values whose data holds abstract values: through `from_value`
/// (the identity impl, and one leaving `to_value` out), through the
/// representation, and `Transparent` around them.
const NESTED_ABSTRACTS: &str = r#"
type Tag = Abstract<string>;
impl Cast for Tag {};
type Tags = Abstract<Array<Tag>>;
impl Cast for Tags {
    let to_value = |t: Tags| t.0;
    let from_value = |v| select cast<Array<Tag>>(v) { error as e => e, a => Tags(a) }
};
type Port = Abstract<u16>;
impl Cast for Port {};
type Svc = Abstract<{port: Port}>;
impl Cast for Svc {
    let from_value = |v| select cast<{port: Port}>(v) { error as e => e, s => Svc(s) }
};
type Pt = Abstract<{x: Port}>;
impl Cast for Pt {
    let to_value = |p: Pt| {x: p.0.x}
};
type Doc = {
    tags: Tags,
    svc: Svc,
    tsvc: Transparent<Svc>,
    pt: Pt,
    tt: Transparent<Transparent<Port>>
};
let d: Doc = {
    tags: Tags([Tag("a"), Tag("b")]),
    svc: Svc({port: Port(u16:80)}),
    tsvc: Transparent(Svc({port: Port(u16:81)})),
    pt: Pt({x: Port(u16:82)}),
    tt: Transparent(Transparent(Port(u16:83)))
};
"#;

pub(crate) fn with_nested_abstracts(body: &str) -> String {
    format!("{{{NESTED_ABSTRACTS}{body}}}")
}

// The data inside an abstract value is written as its reader reads it: a
// written from_value casts it as data, so the abstract values in it are
// bare, as a cast or pack writes them; read as the representation, they
// are wrapped. `Transparent` around a `Transparent` writes what the inner
// one does.
run!(json_abstract_data_holding_abstracts_reads_back, &with_nested_abstracts(r#"
type E = json::ReadError;
let j = json::write_str(d)$;
let back: Result<Doc, E> = json::read(j);
(j, back$ == d)
"#), prints(r#"["{\"pt\":{\"Pt\":{\"x\":{\"Port\":82}}},\"svc\":{\"Svc\":{\"port\":80}},\"tags\":{\"Tags\":[\"a\",\"b\"]},\"tsvc\":{\"port\":81},\"tt\":83}", true]"#); FuseExpect::Jit);

/// Abstract types a `from_value` reads inside its data, where they are
/// written bare and carry no tag.
const FROM_VALUE_DATA: &str = r#"
type Port = Abstract<i64>;
impl Cast for Port {};
type Ito = Abstract<i64>;
impl Cast for Ito {};
type S = Abstract<string>;
impl Cast for S {};
type N = Abstract<[i64, null]>;
impl Cast for N {};
"#;

pub(crate) fn with_from_value_data(body: &str) -> String {
    format!("{{{FROM_VALUE_DATA}{body}}}")
}

// Inside the data a from_value reads, abstract values are written bare, so
// two abstract types, or one beside a variant, are told apart by nothing;
// the check refuses them there, directly, through Transparent and through
// an abstract read as its representation.
run!(
    json_from_value_data_two_abstracts_refused,
    &with_from_value_data(
        r#"
type Bx = Abstract<Array<[Port, Ito]>>;
impl Cast for Bx {
    let from_value = |v| select cast<Array<[Port, Ito]>>(v) { error as e => e, r => Bx(r) }
};
json::write_str(Bx([Port(1), Ito(2)]))
"#
    ),
    refused(
        "'a: JsonData refuses Bx: Ito in [Ito, Port] has no tag: in the data Bx's from_value reads, abstract values are written bare"
    )
);

run!(
    json_from_value_data_abstract_beside_a_tag_refused,
    &with_from_value_data(
        r#"
type E = json::ReadError;
type Bx = Abstract<{s: Array<[S, `A]>}>;
impl Cast for Bx {
    let from_value = |v| select cast<{s: Array<[S, `A]>}>(v) { error as e => e, r => Bx(r) }
};
let r: Result<Bx, E> = json::read("""{"Bx":{"s":["A"]}}""");
r
"#
    ),
    refused(
        "'b: JsonData refuses Bx: S in [S, `A] has no tag: in the data Bx's from_value reads"
    )
);

run!(
    json_from_value_data_through_transparent_refused,
    &with_from_value_data(
        r#"
type Bx = Abstract<Array<[Port, Ito]>>;
impl Cast for Bx {
    let from_value = |v| select cast<Array<[Port, Ito]>>(v) { error as e => e, r => Bx(r) }
};
let v: Transparent<Bx> = Transparent(Bx([Port(1)]));
json::write_str(v)
"#
    ),
    refused("in the data Bx's from_value reads")
);

run!(
    json_from_value_data_inside_a_representation_refused,
    &with_from_value_data(
        r#"
type Bx = Abstract<Array<[Port, Ito]>>;
impl Cast for Bx {
    let from_value = |v| select cast<Array<[Port, Ito]>>(v) { error as e => e, r => Bx(r) }
};
type Out = Abstract<{b: Bx}>;
impl Cast for Out {};
json::write_str(Out({b: Bx([Port(1)])}))
"#
    ),
    refused("in the data Bx's from_value reads")
);

// A named type the text admits is judged again inside a from_value's data.
run!(
    json_from_value_data_judges_a_named_type_again,
    &with_from_value_data(
        r#"
type R = Array<[Port, Ito]>;
type Bx = Abstract<R>;
impl Cast for Bx {
    let from_value = |v| select cast<R>(v) { error as e => e, r => Bx(r) }
};
let d: {a: R, b: Bx} = {a: [Port(1)], b: Bx([Ito(2)])};
json::write_str(d)
"#
    ),
    refused("in the data Bx's from_value reads")
);

// The same types read back in the text, where each abstract value is
// wrapped, and in a from_value's data tags and one member beside null
// read back; there a member that writes null reads back as the outer
// null, as under Transparent.
run!(json_from_value_data_tags_read_back, &with_from_value_data(r#"
type E = json::ReadError;
type Rep = {t: Array<[`A, `B(i64), null]>, p: [Port, null], n: [N, null]};
type Bx = Abstract<Rep>;
impl Cast for Bx {
    let from_value = |v| select cast<Rep>(v) { error as e => e, r => Bx(r) }
};
let a: Array<[Port, Ito, S, `A]> = [Port(1), Ito(2), S("A"), `A];
let ra: Result<Array<[Port, Ito, S, `A]>, E> = json::read(json::write_str(a)$);
let b = Bx({t: [`A, `B(1), null], p: Port(3), n: N(null)});
let rb: Result<Bx, E> = json::read(json::write_str(b)$);
(ra$ == a, json::write_str(b)$, rb$ == Bx({t: [`A, `B(1), null], p: Port(3), n: null}))
"#), prints(r#"[true, "{\"Bx\":{\"n\":null,\"p\":3,\"t\":[\"A\",[\"B\",1],null]}}", true]"#); FuseExpect::Jit);

// A member not known yet beside a tag is refused without the cell's
// generated name; a definition's declared variable is named.
run!(
    json_open_member_in_an_array_beside_a_tag_judged_at_the_call,
    r#"{
    let w = |x| json::write_str([x, `A]);
    w(`B)
}"#,
    prints(r#""[\"B\",\"A\"]""#); FuseExpect::None
);

run!(
    json_open_member_in_an_array_beside_a_tag_refused_at_an_untagged_call,
    r#"{
    let w = |x| json::write_str([x, `A]);
    w(5)
}"#,
    refused("'a: JsonData refuses Array<[i64, `A]>: i64 in [i64, `A] has no tag")
);

run!(
    json_declared_variable_beside_a_tag_judged_at_the_call,
    r#"{
    let w = 'a: Data + JsonData |x: 'a| json::write_str([x, `A]);
    w(`B)
}"#,
    prints(r#""[\"B\",\"A\"]""#); FuseExpect::None
);

run!(
    json_declared_variable_beside_a_tag_refused_at_an_untagged_call,
    r#"{
    let w = 'a: Data + JsonData |x: 'a| json::write_str([x, `A]);
    w(5)
}"#,
    refused("'a: JsonData refuses Array<[i64, `A]>: i64 in [i64, `A] has no tag")
);

// A refusal at a generic definition's call names the type it refuses, not
// the definition's variable.
run!(
    json_generic_writer_refusal_names_the_type,
    r#"{
    let w = |x| json::write_str(x);
    let v: [i64, string] = 3;
    w(v)
}"#,
    |v: Result<&Value>| matches!(v, Err(e) if {
        let m = format!("{e:#}");
        m.contains("JsonData refuses [i64, string]: i64 in [i64, string] has no tag")
            && !m.contains("'_")
    })
);

// A conjunct a cell takes after its lower bounds is theirs too: the payload
// a construction bounds its parameter by carries the writer's bound to the
// definition's variable, so its call is judged.
run!(
    json_generic_payload_beside_a_tag_judged_at_the_call,
    r#"{
    type Box<'a> = Abstract<'a>;
    impl<'a> Cast for Box<'a> {};
    let w = |x| json::write_str([Box(x), `A]);
    let v: [i64, string] = 3;
    w([v])
}"#,
    refused(
        "'a: JsonData refuses Array<[`A, Box<Array<[i64, string]>>]>: i64 in [i64, string] has no tag (a variant's, or an abstract type's name), so what another member writes as JSON data may read back as it"
    )
);

run!(
    json_generic_payload_beside_a_tag_writes,
    r#"{
    type Box<'a> = Abstract<'a>;
    impl<'a> Cast for Box<'a> {};
    let w = |x| json::write_str([Box(x), `A]);
    w([1, 2])$
}"#,
    prints(r#""[{\"Box\":[1,2]},\"A\"]""#);
    FuseExpect::None
);

// A generic recursive type with a nullable part has finitely many parts.
run!(
    json_round_trips_a_recursive_type_with_a_nullable_part,
    r#"{
    type Tree<'a> = [`Node([Tree<'a>, null], Tree<'a>), `Leaf('a)];
    let t: Tree<i64> = `Node(`Node(null, `Leaf(1)), `Leaf(2));
    let s = json::write_str(t)?;
    let back: Tree<i64> = json::read(s)?;
    (back, back == t)
}"#,
    prints(r#"[["Node", ["Node", null, ["Leaf", i64:1]], ["Leaf", i64:2]], true]"#);
    FuseExpect::Jit
);

// `write_many` takes any core collection: a list's values, a map's in
// key order.
run!(
    write_many_takes_any_core_collection,
    r##"{
    let out = sys::io::cursor_mut("");
    let w1 = json::write_many(out, [<1, 2>])?;
    let w2 = json::write_many(w1 ~ out, w1 ~ {"b" => 4, "a" => 3})?;
    let text = buffer::to_string(sys::io::take(w2 ~ out)?)?;
    let pout = sys::io::cursor_mut("");
    let p1 = pack::write_many(pout, [<"x", "y">])?;
    let back: Result<[`Eof, Array<string>], pack::ReadError> = pack::read_many(sys::io::cursor(sys::io::take(p1 ~ pout)?));
    (text, array::group(back, |n, _| n == 2))
}"##,
    prints(r###"["1\n2\n3\n4\n", [["x", "y"], "Eof"]]"###)
);
