use anyhow::Result;
use graphix_package_core::{
    run,
    testing::{FuseExpect, prints},
};
use netidx::subscriber::Value;

const BYTES_ROUND_TRIP: &str = r#"
  buffer::to_string(buffer::from_string("hello"))
"#;

run!(bytes_round_trip, BYTES_ROUND_TRIP, |v: Result<&Value>| {
    matches!(v, Ok(Value::String(s)) if &**s == "hello")
});

const BYTES_TO_STRING_LOSSY: &str = r#"
  buffer::to_string_lossy(buffer::from_string("hello"))
"#;

run!(bytes_to_string_lossy, BYTES_TO_STRING_LOSSY, |v: Result<&Value>| {
    matches!(v, Ok(Value::String(s)) if &**s == "hello")
});

const BYTES_TO_STRING_INVALID: &str = r#"{
  let b = buffer::from_array([u8:0, u8:159, u8:146, u8:150]);
  is_err(buffer::to_string(b))
}"#;

run!(bytes_to_string_invalid, BYTES_TO_STRING_INVALID, |v: Result<&Value>| {
    matches!(v, Ok(Value::Bool(true)))
});

const BYTES_TO_STRING_LOSSY_INVALID: &str = r#"{
  let b = buffer::from_array([u8:104, u8:101, u8:255, u8:108, u8:111]);
  buffer::to_string_lossy(b)
}"#;

run!(bytes_to_string_lossy_invalid, BYTES_TO_STRING_LOSSY_INVALID, |v: Result<
    &Value,
>| {
    matches!(v, Ok(Value::String(s)) if &**s == "he\u{FFFD}lo")
});

const BYTES_CONCAT: &str = r#"{
  let a = buffer::from_string("hello");
  let b = buffer::from_string(" world");
  buffer::to_string(buffer::concat(a, b))
}"#;

run!(bytes_concat, BYTES_CONCAT, |v: Result<&Value>| {
    matches!(v, Ok(Value::String(s)) if &**s == "hello world")
});

const BYTES_ARRAY_ROUND_TRIP: &str = r#"{
  let b = buffer::from_string("abc");
  let arr = buffer::to_array(b);
  buffer::to_string(buffer::from_array(arr))
}"#;

run!(bytes_array_round_trip, BYTES_ARRAY_ROUND_TRIP, |v: Result<&Value>| {
    matches!(v, Ok(Value::String(s)) if &**s == "abc")
});

const BYTES_LEN: &str = r#"
  buffer::len(buffer::from_string("hello"))
"#;

run!(bytes_len, BYTES_LEN, |v: Result<&Value>| { matches!(v, Ok(Value::U64(5))) });

const BYTES_INDEX: &str = r#"{
  let b = buffer::from_string("hello");
  b[0]
}"#;

run!(bytes_index, BYTES_INDEX, |v: Result<&Value>| { matches!(v, Ok(Value::U8(104))) });

const BYTES_NEG_INDEX: &str = r#"{
  let b = buffer::from_string("hello");
  b[-1]
}"#;

run!(bytes_neg_index, BYTES_NEG_INDEX, |v: Result<&Value>| {
    matches!(v, Ok(Value::U8(111)))
});

const BYTES_SLICE: &str = r#"{
  let b = buffer::from_string("hello");
  buffer::to_string(b[1..4]?)
}"#;

run!(bytes_slice, BYTES_SLICE, |v: Result<&Value>| {
    matches!(v, Ok(Value::String(s)) if &**s == "ell")
});

const BYTES_SLICE_FROM: &str = r#"{
  let b = buffer::from_string("hello");
  buffer::to_string(b[2..]?)
}"#;

run!(bytes_slice_from, BYTES_SLICE_FROM, |v: Result<&Value>| {
    matches!(v, Ok(Value::String(s)) if &**s == "llo")
});

const BYTES_SLICE_TO: &str = r#"{
  let b = buffer::from_string("hello");
  buffer::to_string(b[..3]?)
}"#;

run!(bytes_slice_to, BYTES_SLICE_TO, |v: Result<&Value>| {
    matches!(v, Ok(Value::String(s)) if &**s == "hel")
});

const ENCODE_FIXED_SIZES: &str = r#"{
  let b1 = buffer::encode([`I8(i8:1), `U8(u8:2)]);
  let b2 = buffer::encode([`I16(i16:1), `U16(u16:2)]);
  let b4 = buffer::encode([`I32(i32:1), `U32(u32:2)]);
  let b8 = buffer::encode([`I64(i64:1), `U64(u64:2)]);
  let bf = buffer::encode([`F32(f32:1.0), `F64(f64:2.0)]);
  (buffer::len(b1), buffer::len(b2), buffer::len(b4), buffer::len(b8), buffer::len(bf))
}"#;

run!(encode_fixed_sizes, ENCODE_FIXED_SIZES, |v: Result<&Value>| match v {
    Ok(Value::Array(a)) => matches!(
        &a[..],
        [Value::U64(2), Value::U64(4), Value::U64(8), Value::U64(16), Value::U64(12)]
    ),
    _ => false,
}; FuseExpect::Jit);

const ENCODE_BYTES_PAD: &str = r#"{
  let b = buffer::encode([`Bytes(buffer::from_string("hi")), `Pad(u64:3)]);
  buffer::len(b)
}"#;

run!(encode_bytes_pad, ENCODE_BYTES_PAD, |v: Result<&Value>| {
    matches!(v, Ok(Value::U64(5)))
}; FuseExpect::Jit);

const ENCODE_PAD_ZEROS: &str = r#"{
  let b = buffer::encode([`Pad(u64:4)]);
  buffer::to_array(b)
}"#;

run!(encode_pad_zeros, ENCODE_PAD_ZEROS, |v: Result<&Value>| match v {
    Ok(Value::Array(a)) =>
        matches!(&a[..], [Value::U8(0), Value::U8(0), Value::U8(0), Value::U8(0)]),
    _ => false,
}; FuseExpect::Jit);

const ENCODE_ENDIANNESS: &str = r#"{
  let le = buffer::to_array(buffer::encode([`U32LE(u32:1)]));
  let be = buffer::to_array(buffer::encode([`U32(u32:1)]));
  (le, be)
}"#;

run!(encode_endianness, ENCODE_ENDIANNESS, |v: Result<&Value>| match v {
    Ok(Value::Array(a)) if a.len() == 2 => {
        let le = match &a[0] {
            Value::Array(a) => a,
            _ => return false,
        };
        let be = match &a[1] {
            Value::Array(a) => a,
            _ => return false,
        };
        matches!(&le[..], [Value::U8(1), Value::U8(0), Value::U8(0), Value::U8(0)])
            && matches!(&be[..], [Value::U8(0), Value::U8(0), Value::U8(0), Value::U8(1)])
    }
    _ => false,
}; FuseExpect::Jit);

const DECODE_I64_ROUND_TRIP: &str = r#"{
  let mut x: i64 = never();
  let encoded = buffer::encode([`I64(i64:42)]);
  buffer::decode(encoded, [`I64(&mut x)])?;
  x
}"#;

run!(decode_i64_round_trip, DECODE_I64_ROUND_TRIP, |v: Result<&Value>| {
    matches!(v, Ok(Value::I64(42)))
}; FuseExpect::Jit);

const DECODE_U32_ROUND_TRIP: &str = r#"{
  let mut x: u32 = never();
  let encoded = buffer::encode([`U32(u32:12345)]);
  buffer::decode(encoded, [`U32(&mut x)])?;
  x
}"#;

run!(decode_u32_round_trip, DECODE_U32_ROUND_TRIP, |v: Result<&Value>| {
    matches!(v, Ok(Value::U32(12345)))
}; FuseExpect::Jit);

// A length-prefixed protocol: U64 length then UTF8.
const DECODE_LENGTH_PREFIXED: &str = r#"{
  let name = "hello world";
  let name_bytes = buffer::from_string(name);
  let encoded = buffer::encode([
    `U64(buffer::len(name_bytes)),
    `Bytes(name_bytes)
  ]);
  let mut name_len: u64 = never();
  let mut decoded_name: string = never();
  buffer::decode(encoded, [`U64(&mut name_len), `UTF8(&name_len, &mut decoded_name)])?;
  decoded_name
}"#;

run!(decode_length_prefixed, DECODE_LENGTH_PREFIXED, |v: Result<&Value>| {
    matches!(v, Ok(Value::String(s)) if s.as_str() == "hello world")
}; FuseExpect::Jit);

const DECODE_BYTES_ROUND_TRIP: &str = r#"{
  let data = buffer::from_string("abc");
  let encoded = buffer::encode([
    `U64(buffer::len(data)),
    `Bytes(data)
  ]);
  let mut data_len: u64 = never();
  let mut decoded_data: bytes = never();
  buffer::decode(encoded, [`U64(&mut data_len), `Bytes(&data_len, &mut decoded_data)])?;
  buffer::to_string(decoded_data)?
}"#;

run!(decode_bytes_round_trip, DECODE_BYTES_ROUND_TRIP, |v: Result<&Value>| {
    matches!(v, Ok(Value::String(s)) if s.as_str() == "abc")
}; FuseExpect::Jit);

const DECODE_INSUFFICIENT: &str = r#"{
  let mut x: i64 = never();
  let short = buffer::encode([`U8(u8:1)]);
  is_err(buffer::decode(short, [`I64(&mut x)]))
}"#;

run!(decode_insufficient, DECODE_INSUFFICIENT, |v: Result<&Value>| {
    matches!(v, Ok(Value::Bool(true)))
}; FuseExpect::Jit);

const DECODE_INVALID_UTF8: &str = r#"{
  let bad_bytes = buffer::from_array([u8:0, u8:159, u8:146, u8:150]);
  let bad = buffer::encode([`U64(buffer::len(bad_bytes)), `Bytes(bad_bytes)]);
  let mut slen: u64 = never();
  let mut s: string = never();
  is_err(buffer::decode(bad, [`U64(&mut slen), `UTF8(&slen, &mut s)]))
}"#;

run!(decode_invalid_utf8, DECODE_INVALID_UTF8, |v: Result<&Value>| {
    matches!(v, Ok(Value::Bool(true)))
}; FuseExpect::Jit);

const DECODE_SKIP: &str = r#"{
  let encoded = buffer::encode([`U8(u8:1), `U8(u8:2), `U8(u8:3)]);
  let skip_len = u64:1;
  let mut x: u8 = never();
  buffer::decode(encoded, [`Skip(&skip_len), `U8(&mut x)])?;
  x
}"#;

run!(decode_skip, DECODE_SKIP, |v: Result<&Value>| {
    matches!(v, Ok(Value::U8(2)))
}; FuseExpect::Jit);

const DECODE_REMAINING: &str = r#"{
  let encoded = buffer::encode([`U8(u8:1), `U8(u8:2), `U8(u8:3)]);
  let mut x: u8 = never();
  let rest = buffer::decode(encoded, [`U8(&mut x)])?;
  buffer::len(rest)
}"#;

run!(decode_remaining, DECODE_REMAINING, |v: Result<&Value>| {
    matches!(v, Ok(Value::U64(2)))
}; FuseExpect::Jit);

const VARINT_ROUND_TRIP: &str = r#"{
  let mut x: u64 = never();
  let encoded = buffer::encode([`Varint(u64:300)]);
  buffer::decode(encoded, [`Varint(&mut x)])?;
  x
}"#;

run!(varint_round_trip, VARINT_ROUND_TRIP, |v: Result<&Value>| {
    matches!(v, Ok(Value::U64(300)))
}; FuseExpect::Jit);

const VARINT_SMALL: &str = r#"{
  let b = buffer::encode([`Varint(u64:127)]);
  buffer::len(b)
}"#;

run!(varint_small, VARINT_SMALL, |v: Result<&Value>| {
    matches!(v, Ok(Value::U64(1)))
}; FuseExpect::Jit);

const VARINT_LARGE: &str = r#"{
  let b = buffer::encode([`Varint(u64:128)]);
  buffer::len(b)
}"#;

run!(varint_large, VARINT_LARGE, |v: Result<&Value>| {
    matches!(v, Ok(Value::U64(2)))
}; FuseExpect::Jit);

const ZIGZAG_NEGATIVE: &str = r#"{
  let mut x: i64 = never();
  let encoded = buffer::encode([`Zigzag(i64:-42)]);
  buffer::decode(encoded, [`Zigzag(&mut x)])?;
  x
}"#;

run!(zigzag_negative, ZIGZAG_NEGATIVE, |v: Result<&Value>| {
    matches!(v, Ok(Value::I64(-42)))
}; FuseExpect::Jit);

const ZIGZAG_POSITIVE: &str = r#"{
  let mut x: i64 = never();
  let encoded = buffer::encode([`Zigzag(i64:42)]);
  buffer::decode(encoded, [`Zigzag(&mut x)])?;
  x
}"#;

run!(zigzag_positive, ZIGZAG_POSITIVE, |v: Result<&Value>| {
    matches!(v, Ok(Value::I64(42)))
}; FuseExpect::Jit);

// zigzag maps -1 to 1, one byte.
const ZIGZAG_SMALL: &str = r#"{
  let b = buffer::encode([`Zigzag(i64:-1)]);
  buffer::len(b)
}"#;

run!(zigzag_small, ZIGZAG_SMALL, |v: Result<&Value>| {
    matches!(v, Ok(Value::U64(1)))
}; FuseExpect::Jit);

const VARINT_LENGTH_PREFIXED: &str = r#"{
  let data = buffer::from_string("hello");
  let encoded = buffer::encode([`Varint(buffer::len(data)), `Bytes(data)]);
  let mut data_len: u64 = never();
  let mut decoded: bytes = never();
  buffer::decode(encoded, [`Varint(&mut data_len), `Bytes(&data_len, &mut decoded)])?;
  buffer::to_string(decoded)?
}"#;

run!(varint_length_prefixed, VARINT_LENGTH_PREFIXED, |v: Result<&Value>| {
    matches!(v, Ok(Value::String(s)) if s.as_str() == "hello")
}; FuseExpect::Jit);

// A decode writes through a fresh cell (`&mut` over a literal) as `*r <-`
// does, and reads a length back from one it wrote this pass.
const DECODE_REF_TO_LITERAL: &str = r#"{
  let encoded = buffer::encode([`U8(u8:7), `U64(u64:2), `Bytes(bytes:AQI=)]);
  let r = &mut u8:0;
  let n = &mut u64:0;
  let mut d: bytes = never();
  buffer::decode(encoded, [`U8(r), `U64(n), `Bytes(n, &mut d)])?;
  (*r, *n, d)
}"#;

run!(decode_ref_to_literal, DECODE_REF_TO_LITERAL, |v: Result<&Value>| {
    matches!(v, Ok(v) if v.to_string() == "[u8:7, u64:2, bytes:AQI=]")
}; FuseExpect::Jit);

// A length held in a struct field is written and read back through the
// place, the length-prefixed header shape.
const DECODE_PLACE_LENGTH: &str = r#"{
  let encoded = buffer::encode([`U64(u64:3), `Bytes(bytes:YWJj)]);
  let mut hdr = {n: u64:0, tag: u8:0};
  let mut s: string = never();
  buffer::decode(encoded, [`U64(&mut hdr.n), `UTF8(&hdr.n, &mut s)])?;
  (hdr.n, s)
}"#;

run!(decode_place_length, DECODE_PLACE_LENGTH, |v: Result<&Value>| {
    matches!(v, Ok(v) if v.to_string() == r#"[u64:3, "abc"]"#)
}; FuseExpect::Jit);

// A decoded field is discarded by writing to an unused let binding.
const DECODE_SKIP_UNRESOLVED: &str = r#"{
  let encoded = buffer::encode([`U8(u8:1), `U8(u8:2), `U8(u8:3)]);
  let mut discard: u8 = never();
  let mut x: u8 = never();
  buffer::decode(encoded, [`U8(&mut discard), `U8(&mut x)])?;
  x
}"#;

run!(decode_skip_unresolved, DECODE_SKIP_UNRESOLVED, |v: Result<&Value>| {
    matches!(v, Ok(Value::U8(2)))
}; FuseExpect::Jit);

// A decode writes its targets at each fire of its arguments: the arm's
// first entry fires the buffer once, and the two entries after it find
// the arguments standing and write nothing. One write in three entries.
const DECODE_WRITES_ONCE_PER_FIRE: &str = r#"{
  let mut step = 0;
  step <- select step { s if s < 8 => s + 1, _ => never() };
  let c = select step { 1 | 3 | 5 => true, _ => false };
  let b = buffer::encode([`U8(u8:7)]);
  let mut x: u8 = u8:0;
  let spec_x = [`U8(&mut x)];
  let r1 = select c { true => buffer::decode(once(c) ~ b, spec_x), false => b };
  let n = count(x);
  select step { 7 => (n, x), _ => never() }
}"#;

run!(decode_writes_once_per_fire, DECODE_WRITES_ONCE_PER_FIRE, prints("[i64:2, u8:7]"));

// A decode that cannot finish writes nothing, and the length it lacked
// arriving later does not run it again: x keeps its initial 0, d stays
// unwritten.
const DECODE_UNFINISHED_WRITES_NOTHING: &str = r#"{
  let mut step = 0;
  step <- select step { s if s < 6 => s + 1, _ => never() };
  let mut x: u8 = u8:0;
  let mut len: u64 = never();
  len <- select step { 3 => u64:1, _ => never() };
  let mut d: bytes = never();
  let spec = [`U8(&mut x), `Bytes(&len, &mut d)];
  let r = buffer::decode(buffer::encode([`U8(u8:7), `U8(u8:1)]), spec);
  let c = count(x);
  let mut got_d = false;
  got_d <- d ~ true;
  select step { 5 => (c, x, got_d), _ => never() }
}"#;

run!(
    decode_unfinished_writes_nothing,
    DECODE_UNFINISHED_WRITES_NOTHING,
    prints("[i64:1, u8:0, false]")
);

// A decode writes a place as it writes a binding: every packet fires
// both, the same value or not.
run!(decode_writes_a_place_every_packet, r#"{
    let mut c = 0;
    c <- select c < 6 { true => c + 1, false => never() };
    let mut s = { a: u8:0 };
    let mut x = u8:0;
    let pkt = select c { k if k >= 1 && k <= 3 => buffer::encode([`U8(u8:7), `U8(u8:7)]), _ => never() };
    let rest = buffer::decode(pkt, [`U8(&mut s.a), `U8(&mut x)]);
    let mut place_fires = 0;
    let mut bind_fires = 0;
    place_fires <- s.a ~ place_fires + 1;
    bind_fires <- x ~ bind_fires + 1;
    select c { 6 => (place_fires, bind_fires), _ => never() }
}"#, |v: Result<&Value>| matches!(v, Ok(v) if v.to_string() == "[i64:4, i64:4]"); FuseExpect::Jit);
