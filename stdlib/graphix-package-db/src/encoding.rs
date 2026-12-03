use anyhow::{Result, anyhow, bail};
use arcstr::ArcStr;
use chrono::DateTime;
use graphix_compiler::{
    list,
    rep::{self, Kind},
};
use netidx::publisher::Typ;
use netidx_value::{ValArray, ValError, Value};
use poolshark::{
    global::{GPooled, Pool},
    local::LPooled,
};
use rust_decimal::Decimal;
use std::{sync::LazyLock, time::Duration};
use triomphe::Arc;

static ENCODE_POOL: LazyLock<Pool<Vec<u8>>> = LazyLock::new(|| Pool::new(64, 4096));
pub(crate) static ENCODE_MANY_POOL: LazyLock<Pool<Vec<GPooled<Vec<u8>>>>> =
    LazyLock::new(|| Pool::new(64, 4096));

/// A key nests at most this deep.
const MAX_DEPTH: usize = 64;

/// A stored value nests at most this deep (matches `typ::cast::MAX_DATA_DEPTH`).
const MAX_VALUE_DEPTH: usize = 1024;

/// Verify `v` does not nest deeper than `MAX_VALUE_DEPTH`, counting container
/// levels as `Type::cast_int` does (a native list's spine counts once).
fn check_value_depth(v: &Value) -> Result<()> {
    let mut stack: LPooled<Vec<(&Value, usize)>> = LPooled::take();
    stack.push((v, 0));
    while let Some((cur, depth)) = stack.pop() {
        if depth >= MAX_VALUE_DEPTH {
            bail!("the value is nested deeper than {MAX_VALUE_DEPTH} levels");
        }
        let next = depth + 1;
        match rep::kind(cur) {
            Some(Kind::Tuple) => {
                if let Some(elts) = rep::tuple_elems(cur) {
                    stack.extend(elts.iter().map(|e| (e, next)));
                }
            }
            Some(Kind::Struct) => {
                if let Some(fields) = rep::struct_fields(cur) {
                    for f in fields {
                        if let Some((_, fv)) = rep::field(f) {
                            stack.push((fv, next));
                        }
                    }
                }
            }
            Some(Kind::Variant) => {
                if let Some((_, payload)) = rep::variant(cur) {
                    stack.extend(payload.iter().map(|e| (e, next)));
                }
            }
            Some(Kind::List) => {
                stack.extend(list::heads(cur).map(|e| (e, next)));
            }
            Some(Kind::Abstract) => {
                if let Some((_, data)) = rep::abstract_data(cur) {
                    stack.push((data, next));
                }
            }
            None => match cur {
                Value::Array(a) => stack.extend(a.iter().map(|e| (e, next))),
                Value::Map(m) => {
                    for (k, val) in m.into_iter() {
                        stack.push((k, next));
                        stack.push((val, next));
                    }
                }
                Value::Error(e) => stack.push((&**e, next)),
                _ => (),
            },
        }
    }
    Ok(())
}

/// `v` stored with its tuple, struct, variant, list and abstract kinds preserved.
pub(crate) fn encode_value(v: &Value) -> Result<GPooled<Vec<u8>>> {
    check_value_depth(v)?;
    let mut buf = ENCODE_POOL.take();
    buf.reserve(rep::marked_data_encoded_len(v));
    rep::encode_marked_data(v, &mut *buf)
        .map_err(|e| anyhow!("the value cannot be stored: {e}"))?;
    Ok(buf)
}

/// A stored value; an error is undecodable, since data never holds one.
pub(crate) fn decode_value(data: &[u8]) -> Result<Value> {
    match rep::decode_marked_data(&mut &*data) {
        Ok(Value::Error(_)) => bail!("undecodable value: data holds no error"),
        Ok(v) => Ok(v),
        Err(e) => bail!("undecodable value: {e}"),
    }
}

// A key's bytes sort as the language orders its values, since sled orders
// keys by their bytes. A tree whose keys are one primitive type stores them
// without a tag (a string or bytes key raw, so a prefix is a byte prefix);
// any other key type stores each value tagged by its type and
// self-delimiting, its tuples, structs, variants and lists by their
// markers (the abstract tag and the kind), a list's elements in one run.

pub(crate) fn encode_key(key_typ: Option<Typ>, v: &Value) -> Result<GPooled<Vec<u8>>> {
    let mut buf = ENCODE_POOL.take();
    match (key_typ, v) {
        (Some(Typ::String), Value::String(s)) => buf.extend_from_slice(s.as_bytes()),
        (Some(Typ::Bytes), Value::Bytes(b)) => buf.extend_from_slice(b),
        (Some(t), v) if Typ::get(v) == t => write_payload(v, &mut buf, 0)?,
        (Some(t), v) => {
            bail!("a key of type {t:?} cannot be {}", graphix_compiler::typ::Naked(v))
        }
        (None, v) => write_tagged(v, &mut buf, 0)?,
    }
    Ok(buf)
}

pub(crate) fn encode_prefix(key_typ: Option<Typ>, v: &Value) -> Result<GPooled<Vec<u8>>> {
    let mut buf = encode_key(key_typ, v)?;
    let terminator = match (key_typ, v) {
        (Some(Typ::String | Typ::Bytes), _) => 0,
        (_, Value::String(_) | Value::Bytes(_)) => 2,
        (_, v)
            if matches!(
                rep::kind(v),
                Some(Kind::Tuple | Kind::Struct | Kind::Variant | Kind::Abstract)
            ) =>
        {
            0
        }
        (_, Value::Array(_) | Value::Map(_)) => 1,
        _ => 0,
    };
    let len = buf.len() - terminator;
    buf.truncate(len);
    Ok(buf)
}

pub(crate) fn decode_key(key_typ: Option<Typ>, mut data: &[u8]) -> Result<Value> {
    let v = match key_typ {
        Some(Typ::String) => {
            return Ok(Value::String(ArcStr::from(std::str::from_utf8(data)?)));
        }
        Some(Typ::Bytes) => {
            return Ok(Value::Bytes(bytes::Bytes::copy_from_slice(data).into()));
        }
        Some(t) => read_payload(t, &mut data, 0)?,
        None => read_tagged(&mut data, 0)?,
    };
    if !data.is_empty() {
        bail!("undecodable key: {} trailing bytes", data.len())
    }
    rep::validate_marked_data(&v).map_err(|e| anyhow!("undecodable key: {e}"))?;
    Ok(v)
}

/// Type tags in the language's kind order: every numeric type (including
/// decimal) before bool, null and the rest in `Typ` order.
const TAG_ORDER: [Typ; 25] = [
    Typ::U8,
    Typ::I8,
    Typ::U16,
    Typ::I16,
    Typ::U32,
    Typ::V32,
    Typ::I32,
    Typ::Z32,
    Typ::U64,
    Typ::V64,
    Typ::I64,
    Typ::Z64,
    Typ::F32,
    Typ::F64,
    Typ::Decimal,
    Typ::Bool,
    Typ::Null,
    Typ::Abstract,
    Typ::Duration,
    Typ::DateTime,
    Typ::Map,
    Typ::Array,
    Typ::Error,
    Typ::Bytes,
    Typ::String,
];

fn tag(t: Typ) -> u8 {
    match t {
        Typ::U8 => 0,
        Typ::I8 => 1,
        Typ::U16 => 2,
        Typ::I16 => 3,
        Typ::U32 => 4,
        Typ::V32 => 5,
        Typ::I32 => 6,
        Typ::Z32 => 7,
        Typ::U64 => 8,
        Typ::V64 => 9,
        Typ::I64 => 10,
        Typ::Z64 => 11,
        Typ::F32 => 12,
        Typ::F64 => 13,
        Typ::Decimal => 14,
        Typ::Bool => 15,
        Typ::Null => 16,
        Typ::Abstract => 17,
        Typ::Duration => 18,
        Typ::DateTime => 19,
        Typ::Map => 20,
        Typ::Array => 21,
        Typ::Error => 22,
        Typ::Bytes => 23,
        Typ::String => 24,
    }
}

fn write_tagged(v: &Value, buf: &mut Vec<u8>, depth: usize) -> Result<()> {
    buf.push(tag(Typ::get(v)));
    write_payload(v, buf, depth)
}

fn read_tagged(data: &mut &[u8], depth: usize) -> Result<Value> {
    let b = take::<1>(data)?[0];
    let t = TAG_ORDER
        .get(b as usize)
        .copied()
        .ok_or_else(|| anyhow!("undecodable key: unknown type tag"))?;
    read_payload(t, data, depth)
}

fn take<const N: usize>(data: &mut &[u8]) -> Result<[u8; N]> {
    let (head, rest) =
        data.split_first_chunk::<N>().ok_or_else(|| anyhow!("undecodable key: short"))?;
    *data = rest;
    Ok(*head)
}

/// Each integer big-endian, a signed one with its sign bit flipped.
macro_rules! signed {
    ($n:expr, $u:ty) => {
        (($n as $u) ^ (1 << (<$u>::BITS - 1))).to_be_bytes()
    };
}

/// A float's bits made to sort as the language orders floats: NaN first,
/// then the numbers in order, -0.0 equal to 0.0.
macro_rules! float_key {
    ($f:expr, $u:ty) => {{
        let f = if $f == 0.0 { 0.0 } else { $f };
        let bits = f.to_bits();
        let k: $u = if f.is_nan() {
            0
        } else if bits >> (<$u>::BITS - 1) == 1 {
            !bits
        } else {
            bits ^ (1 << (<$u>::BITS - 1))
        };
        k.to_be_bytes()
    }};
}

macro_rules! float_of_key {
    ($k:expr, $u:ty, $f:ty) => {{
        let k = <$u>::from_be_bytes($k);
        if k == 0 {
            <$f>::NAN
        } else if k >> (<$u>::BITS - 1) == 1 {
            <$f>::from_bits(k ^ (1 << (<$u>::BITS - 1)))
        } else {
            <$f>::from_bits(!k)
        }
    }};
}

/// The bytes of a string or bytes inside a tagged key: each 0 escaped as
/// 0 0xff, the end marked 0 0.
fn write_delimited(b: &[u8], buf: &mut Vec<u8>) {
    for &c in b {
        buf.push(c);
        if c == 0 {
            buf.push(0xff);
        }
    }
    buf.extend_from_slice(&[0, 0]);
}

fn read_delimited(data: &mut &[u8]) -> Result<LPooled<Vec<u8>>> {
    let mut out: LPooled<Vec<u8>> = LPooled::take();
    loop {
        match take::<1>(data)?[0] {
            0 => match take::<1>(data)?[0] {
                0 => return Ok(out),
                0xff => out.push(0),
                _ => bail!("undecodable key: bad escape"),
            },
            c => out.push(c),
        }
    }
}

/// A decimal as its sign, then its decimal exponent and digits (0.d1d2..
/// x 10^e, no trailing zero), every byte complemented for a negative.
fn write_decimal(d: &Decimal, buf: &mut Vec<u8>) {
    if d.is_zero() {
        return buf.push(1);
    }
    let d = d.normalize();
    let neg = d.is_sign_negative();
    let start = buf.len() + 1;
    buf.push(if neg { 0 } else { 2 });
    let mut digits = compact_str::format_compact!("{}", d.mantissa().unsigned_abs());
    let e = digits.len() as i32 - d.scale() as i32;
    let trimmed = digits.trim_end_matches('0').len();
    digits.truncate(trimmed);
    buf.push((e + 128) as u8);
    buf.extend_from_slice(digits.as_bytes());
    buf.push(0);
    if neg {
        for b in &mut buf[start..] {
            *b = !*b;
        }
    }
}

fn read_decimal(data: &mut &[u8]) -> Result<Decimal> {
    let neg = match take::<1>(data)?[0] {
        1 => return Ok(Decimal::ZERO),
        0 => true,
        2 => false,
        _ => bail!("undecodable key: bad decimal"),
    };
    let byte = |b: u8| if neg { !b } else { b };
    let e = byte(take::<1>(data)?[0]) as i32 - 128;
    let mut mantissa: i128 = 0;
    let mut n = 0i32;
    loop {
        match byte(take::<1>(data)?[0]) {
            0 => break,
            c @ b'0'..=b'9' if n < 29 => {
                mantissa = mantissa * 10 + (c - b'0') as i128;
                n += 1;
            }
            _ => bail!("undecodable key: bad decimal"),
        }
    }
    let mut scale = n - e;
    if scale < -(29 - n) || scale > 28 {
        bail!("undecodable key: bad decimal exponent")
    }
    while scale < 0 {
        mantissa *= 10;
        scale += 1;
    }
    let d = Decimal::try_from_i128_with_scale(mantissa, scale as u32)?;
    Ok(if neg { -d } else { d })
}

fn write_payload(v: &Value, buf: &mut Vec<u8>, depth: usize) -> Result<()> {
    if depth > MAX_DEPTH {
        bail!("a key nests deeper than {MAX_DEPTH} levels")
    }
    match v {
        Value::U8(n) => buf.push(*n),
        Value::I8(n) => buf.extend_from_slice(&signed!(*n, u8)),
        Value::U16(n) => buf.extend_from_slice(&n.to_be_bytes()),
        Value::I16(n) => buf.extend_from_slice(&signed!(*n, u16)),
        Value::U32(n) | Value::V32(n) => buf.extend_from_slice(&n.to_be_bytes()),
        Value::I32(n) | Value::Z32(n) => buf.extend_from_slice(&signed!(*n, u32)),
        Value::U64(n) | Value::V64(n) => buf.extend_from_slice(&n.to_be_bytes()),
        Value::I64(n) | Value::Z64(n) => buf.extend_from_slice(&signed!(*n, u64)),
        Value::F32(f) => buf.extend_from_slice(&float_key!(*f, u32)),
        Value::F64(f) => buf.extend_from_slice(&float_key!(*f, u64)),
        Value::Bool(b) => buf.push(*b as u8),
        Value::Null => (),
        Value::String(s) => write_delimited(s.as_bytes(), buf),
        Value::Bytes(b) => write_delimited(b, buf),
        Value::Decimal(d) => write_decimal(d, buf),
        Value::DateTime(dt) => {
            buf.extend_from_slice(&signed!(dt.timestamp(), u64));
            buf.extend_from_slice(&dt.timestamp_subsec_nanos().to_be_bytes());
        }
        Value::Duration(d) => {
            buf.extend_from_slice(&d.as_secs().to_be_bytes());
            buf.extend_from_slice(&d.subsec_nanos().to_be_bytes());
        }
        Value::Error(e) => write_tagged(e, buf, depth + 1)?,
        Value::Array(_) if rep::kind(v) == Some(Kind::List) => {
            buf.push(1);
            write_tagged(&rep::marker(Kind::List), buf, depth + 1)?;
            for v in list::Iter::new(v.clone()) {
                buf.push(1);
                write_tagged(&v, buf, depth + 1)?;
            }
            buf.push(0);
        }
        Value::Array(a) => {
            for v in a.iter() {
                buf.push(1);
                write_tagged(v, buf, depth + 1)?;
            }
            buf.push(0);
        }
        Value::Map(m) => {
            for (k, v) in m.into_iter() {
                buf.push(1);
                write_tagged(k, buf, depth + 1)?;
                write_tagged(v, buf, depth + 1)?;
            }
            buf.push(0);
        }
        Value::Abstract(_) => match rep::marker_kind(v) {
            Some(k) => buf.push(k as u8),
            None => bail!("{} cannot be a key", graphix_compiler::typ::Naked(v)),
        },
    }
    Ok(())
}

fn read_payload(t: Typ, data: &mut &[u8], depth: usize) -> Result<Value> {
    if depth > MAX_DEPTH {
        bail!("undecodable key: nests deeper than {MAX_DEPTH} levels")
    }
    macro_rules! unsigned {
        ($u:ty, $n:literal) => {
            <$u>::from_be_bytes(take::<$n>(data)?)
        };
    }
    macro_rules! signed_of {
        ($u:ty, $i:ty, $n:literal) => {
            (<$u>::from_be_bytes(take::<$n>(data)?) ^ (1 << (<$u>::BITS - 1))) as $i
        };
    }
    Ok(match t {
        Typ::U8 => Value::U8(take::<1>(data)?[0]),
        Typ::I8 => Value::I8(signed_of!(u8, i8, 1)),
        Typ::U16 => Value::U16(unsigned!(u16, 2)),
        Typ::I16 => Value::I16(signed_of!(u16, i16, 2)),
        Typ::U32 => Value::U32(unsigned!(u32, 4)),
        Typ::V32 => Value::V32(unsigned!(u32, 4)),
        Typ::I32 => Value::I32(signed_of!(u32, i32, 4)),
        Typ::Z32 => Value::Z32(signed_of!(u32, i32, 4)),
        Typ::U64 => Value::U64(unsigned!(u64, 8)),
        Typ::V64 => Value::V64(unsigned!(u64, 8)),
        Typ::I64 => Value::I64(signed_of!(u64, i64, 8)),
        Typ::Z64 => Value::Z64(signed_of!(u64, i64, 8)),
        Typ::F32 => Value::F32(float_of_key!(take::<4>(data)?, u32, f32)),
        Typ::F64 => Value::F64(float_of_key!(take::<8>(data)?, u64, f64)),
        Typ::Bool => Value::Bool(take::<1>(data)?[0] != 0),
        Typ::Null => Value::Null,
        Typ::String => {
            let b = read_delimited(data)?;
            Value::String(ArcStr::from(std::str::from_utf8(&b)?))
        }
        Typ::Bytes => {
            Value::Bytes(bytes::Bytes::copy_from_slice(&read_delimited(data)?).into())
        }
        Typ::Decimal => Value::Decimal(Arc::new(read_decimal(data)?)),
        Typ::DateTime => {
            let secs = signed_of!(u64, i64, 8);
            let nanos = unsigned!(u32, 4);
            let dt = DateTime::from_timestamp(secs, nanos)
                .ok_or_else(|| anyhow!("undecodable key: bad datetime"))?;
            Value::DateTime(Arc::new(dt))
        }
        Typ::Duration => {
            let secs = unsigned!(u64, 8);
            let nanos = unsigned!(u32, 4);
            if nanos >= 1_000_000_000 {
                bail!("undecodable key: bad duration nanoseconds")
            }
            Value::Duration(Arc::new(Duration::new(secs, nanos)))
        }
        Typ::Error => Value::Error(ValError::new(read_tagged(data, depth + 1)?)),
        Typ::Array => {
            let mut elts: LPooled<Vec<Value>> = LPooled::take();
            while take::<1>(data)?[0] != 0 {
                elts.push(read_tagged(data, depth + 1)?);
            }
            match elts.first().and_then(rep::marker_kind) {
                Some(Kind::List) => list::from_iter(elts.drain(1..)),
                _ => Value::Array(ValArray::from_iter_exact(elts.drain(..))),
            }
        }
        Typ::Map => {
            let mut m = netidx_value::Map::new();
            while take::<1>(data)?[0] != 0 {
                let k = read_tagged(data, depth + 1)?;
                let v = read_tagged(data, depth + 1)?;
                m.insert_cow(k, v);
            }
            Value::Map(m)
        }
        Typ::Abstract => match Kind::from_u8(take::<1>(data)?[0]) {
            Some(k) => rep::marker(k),
            None => bail!("undecodable key: an abstract value"),
        },
    })
}

/// Each op of a batch, in order, as its encoded key and the value it
/// writes (`None` removes).
pub(crate) fn for_batch_ops<'a>(
    key_typ: Option<Typ>,
    ops: impl Iterator<Item = &'a Value>,
    mut f: impl FnMut(&[u8], Option<&[u8]>),
) -> Result<()> {
    for op in ops {
        match rep::read_variant(op).map(|(tag, p)| (tag.as_str(), p.elems())) {
            Some(("Insert", [k, v])) => {
                f(encode_key(key_typ, k)?.as_slice(), Some(encode_value(v)?.as_slice()))
            }
            Some(("Remove", [k])) => f(encode_key(key_typ, k)?.as_slice(), None),
            _ => bail!("not a batch op: {op}"),
        }
    }
    Ok(())
}

#[cfg(test)]
mod test {
    use super::*;

    fn key(v: &Value) -> Vec<u8> {
        encode_key(None, v).unwrap().to_vec()
    }

    fn typed(v: &Value) -> Vec<u8> {
        encode_key(Some(Typ::get(v)), v).unwrap().to_vec()
    }

    fn values() -> Vec<Value> {
        let dec = |s: &str| Value::Decimal(Arc::new(s.parse().unwrap()));
        let dt = |s: i64, n: u32| {
            Value::DateTime(Arc::new(DateTime::from_timestamp(s, n).unwrap()))
        };
        vec![
            Value::I64(-5),
            Value::I64(0),
            Value::I64(7),
            Value::F64(f64::NAN),
            Value::F64(f64::NEG_INFINITY),
            Value::F64(-3.0),
            Value::F64(-1.0),
            Value::F64(0.0),
            Value::F64(0.5),
            Value::F64(2.0),
            Value::F64(f64::INFINITY),
            Value::F32(-2.5),
            Value::F32(1.5),
            Value::Bool(false),
            Value::Bool(true),
            Value::Null,
            dec("-12.5"),
            dec("-1.25"),
            dec("-0.1"),
            dec("0"),
            dec("0.001"),
            dec("0.1"),
            dec("0.12"),
            dec("1"),
            dec("10"),
            dec("12.5"),
            dt(-100, 5),
            dt(-100, 7),
            dt(0, 0),
            dt(1_000_000, 0),
            Value::String(ArcStr::from("")),
            Value::String(ArcStr::from("a")),
            Value::String(ArcStr::from("a\0")),
            Value::String(ArcStr::from("ab")),
            Value::String(ArcStr::from("b")),
            Value::Array(ValArray::from([])),
            Value::Array(ValArray::from([Value::I64(-1)])),
            Value::Array(ValArray::from([Value::I64(-1), Value::String("x".into())])),
            Value::Array(ValArray::from([Value::I64(2)])),
            Value::Array(ValArray::from([Value::String("ab".into())])),
            Value::Array(ValArray::from([Value::String("b".into())])),
            map(&[]),
            map(&[(0, "x"), (1, "a")]),
            map(&[(1, "a")]),
            map(&[(1, "a"), (2, "b")]),
            map(&[(1, "b")]),
            rep::tuple([Value::I64(0), Value::I64(9)]),
            rep::tuple([Value::I64(1), Value::I64(2)]),
            rep::tuple([Value::I64(1), Value::I64(2), Value::I64(0)]),
            rep::structure([("a".into(), Value::I64(0)), ("b".into(), "y".into())]),
            rep::structure([("a".into(), Value::I64(1)), ("b".into(), "x".into())]),
            rep::structure([("a".into(), dec("1.5")), ("b".into(), "x".into())]),
            rep::structure([("a".into(), Value::Null), ("b".into(), "x".into())]),
            variant("A", []),
            variant("A", [Value::I64(1)]),
            variant("A", [Value::I64(3)]),
            variant("AB", []),
            variant("B", []),
            variant("B", [Value::I64(1)]),
            list::nil(),
            list::from_iter([Value::I64(0), Value::I64(5)]),
            list::from_iter([Value::I64(1)]),
            list::from_iter([Value::I64(1), Value::I64(2)]),
            list::from_iter([Value::I64(1), list::from_iter([variant("A", [])])]),
        ]
    }

    fn variant<const N: usize>(tag: &'static str, payload: [Value; N]) -> Value {
        rep::make_variant(tag.into(), payload)
    }

    fn map(kvs: &[(i64, &str)]) -> Value {
        Value::Map(netidx_value::Map::from_iter(
            kvs.iter().map(|(k, v)| (Value::I64(*k), Value::String(ArcStr::from(*v)))),
        ))
    }

    #[test]
    fn prefixes_match_only_complete_outer_parts() {
        let bytes = |b: &'static [u8]| Value::Bytes(bytes::Bytes::from_static(b).into());
        let array = |s: &'static str| Value::Array([Value::from(s)].into());
        for (prefix, key, other) in [
            (Value::from("a\0"), Value::from("a\0b"), Value::from("ab")),
            (bytes(b"a\0"), bytes(b"a\0b"), bytes(b"ab")),
            (
                array("a"),
                Value::Array([Value::from("a"), Value::from("b")].into()),
                array("ab"),
            ),
            (map(&[(1, "a")]), map(&[(1, "a"), (2, "b")]), map(&[(1, "ab")])),
            (Value::I64(1), Value::I64(1), Value::I64(2)),
            (variant("A", []), variant("A", []), variant("AB", [])),
            (variant("A", []), variant("A", []), variant("A", [Value::I64(1)])),
            (
                rep::tuple([Value::I64(1), Value::I64(2)]),
                rep::tuple([Value::I64(1), Value::I64(2)]),
                rep::tuple([Value::I64(1), Value::I64(2), Value::I64(3)]),
            ),
            (
                list::from_iter([Value::I64(1)]),
                list::from_iter([Value::I64(1), Value::I64(2)]),
                list::from_iter([Value::I64(2)]),
            ),
        ] {
            for typ in [None, Some(Typ::get(&key))] {
                let prefix = encode_prefix(typ, &prefix).unwrap();
                assert!(encode_key(typ, &key).unwrap().starts_with(&prefix));
                assert!(!encode_key(typ, &other).unwrap().starts_with(&prefix));
            }
        }
    }

    /// Keys sort as the language orders their values (`Value::cmp`), for
    /// every pair one `Ordered` key type can hold (skipping pairs of two
    /// different numeric types, which `Ordered` refuses).
    #[test]
    fn key_bytes_sort_as_values() {
        let vs = values();
        let is_num = |v: &Value| Typ::get(v).is_number();
        let has_mixed_nums = |a: &Value, b: &Value| {
            let mut stack = vec![(a, b)];
            while let Some((x, y)) = stack.pop() {
                if is_num(x) && is_num(y) && Typ::get(x) != Typ::get(y) {
                    return true;
                }
                if let (Value::Array(ax), Value::Array(ay)) = (x, y) {
                    for (ex, ey) in ax.iter().zip(ay.iter()) {
                        if ex != ey {
                            stack.push((ex, ey));
                            break;
                        }
                    }
                }
            }
            false
        };
        for a in &vs {
            for b in &vs {
                if has_mixed_nums(a, b) {
                    continue;
                }
                assert_eq!(a.cmp(b), key(a).cmp(&key(b)), "{a} vs {b}");
                if Typ::get(a) == Typ::get(b) {
                    assert_eq!(a.cmp(b), typed(a).cmp(&typed(b)), "typed {a} vs {b}");
                }
            }
        }
    }

    #[test]
    fn tag_order_roundtrips_every_typ() {
        for (i, &t) in TAG_ORDER.iter().enumerate() {
            assert_eq!(tag(t) as usize, i, "{t:?}");
        }
    }

    #[test]
    fn encode_value_enforces_max_data_depth() {
        let mk_nested = |n: usize| {
            let mut v = Value::Array(ValArray::from([]));
            for _ in 0..n {
                v = Value::Array(ValArray::from([v]));
            }
            v
        };
        assert!(encode_value(&mk_nested(MAX_VALUE_DEPTH - 1)).is_ok());
        assert!(encode_value(&mk_nested(MAX_VALUE_DEPTH)).is_err());

        // A native list's spine counts as one container level, not per cons cell.
        let long_list =
            list::from_iter((0..MAX_VALUE_DEPTH + 100).map(|i| Value::I64(i as i64)));
        assert!(encode_value(&long_list).is_ok());

        // A user cons list (`Cons(i64, L)`) counts one level per variant.
        let mk_cons = |n: usize| {
            let mut v = variant("Nil", []);
            for i in 0..n {
                v = variant("Cons", [Value::I64(i as i64), v]);
            }
            v
        };
        assert!(encode_value(&mk_cons(MAX_VALUE_DEPTH - 1)).is_ok());
        assert!(encode_value(&mk_cons(MAX_VALUE_DEPTH)).is_err());
    }

    #[test]
    fn a_long_list_key_nests_one_level() {
        let v = list::from_iter((0..1000).map(Value::I64));
        assert_eq!(decode_key(None, &key(&v)).unwrap(), v);
    }

    #[test]
    fn stored_values_preserve_kinds() {
        let v = rep::tuple([variant("A", []), list::from_iter([Value::I64(1)])]);
        assert_eq!(decode_value(&encode_value(&v).unwrap()).unwrap(), v);
    }

    #[test]
    fn a_stored_error_is_undecodable() {
        let stored = encode_value(&Value::error("EVIL")).unwrap();
        assert!(decode_value(&stored).is_err());
    }

    #[test]
    fn malformed_duration_keys_are_refused() {
        for secs in [u64::MAX, 0] {
            for nanos in [1_000_000_000u32, u32::MAX] {
                let mut key = [0; 12];
                key[..8].copy_from_slice(&secs.to_be_bytes());
                key[8..].copy_from_slice(&nanos.to_be_bytes());
                assert!(decode_key(Some(Typ::Duration), &key).is_err());
            }
        }
    }

    #[test]
    fn malformed_decimal_keys_are_refused() {
        for e in [255, 158, 100, 0] {
            for neg in [false, true] {
                let mut key = [2, e, b'1', 0];
                if neg {
                    key[0] = 0;
                    for b in &mut key[1..] {
                        *b = !*b;
                    }
                }
                assert!(decode_key(Some(Typ::Decimal), &key).is_err());
            }
        }
        for d in [Decimal::MAX, Decimal::MIN, Decimal::new(1, 28), Decimal::new(10, 0)] {
            let v = Value::Decimal(Arc::new(d));
            assert_eq!(decode_key(Some(Typ::Decimal), &typed(&v)).unwrap(), v);
        }
    }

    #[test]
    fn malformed_marked_keys_are_refused() {
        // Bare marker outside a composite.
        assert!(decode_key(None, &key(&rep::marker(Kind::Tuple))).is_err());
        // Marker buried inside an array.
        let bad_array =
            Value::Array(ValArray::from([Value::I64(1), rep::marker(Kind::Tuple)]));
        assert!(decode_key(None, &key(&bad_array)).is_err());
        // Malformed struct composite (field is not a `(string, v)` pair).
        let bad_struct =
            Value::Array(ValArray::from([rep::marker(Kind::Struct), Value::I64(1)]));
        assert!(decode_key(None, &key(&bad_struct)).is_err());
        // Malformed variant composite (missing tag string).
        let bad_variant = Value::Array(ValArray::from([rep::marker(Kind::Variant)]));
        assert!(decode_key(None, &key(&bad_variant)).is_err());
        // Malformed abstract composite (missing name/payload or wrong arity).
        let bad_abstract = Value::Array(ValArray::from([rep::marker(Kind::Abstract)]));
        assert!(decode_key(None, &key(&bad_abstract)).is_err());
        let bad_abstract_name = Value::Array(ValArray::from([
            rep::marker(Kind::Abstract),
            Value::I64(1),
            Value::I64(2),
        ]));
        assert!(decode_key(None, &key(&bad_abstract_name)).is_err());
        // Well-formed abstract composite round-trips as key and value.
        let m = rep::make_abstract("Meters".into(), Value::F64(3.0));
        assert_eq!(decode_key(None, &key(&m)).unwrap(), m);
        assert_eq!(decode_value(&encode_value(&m).unwrap()).unwrap(), m);
    }

    #[test]
    fn keys_round_trip() {
        for v in values() {
            let back = decode_key(None, &key(&v)).unwrap();
            assert_eq!(back, v);
            let back = decode_key(Some(Typ::get(&v)), &typed(&v)).unwrap();
            assert_eq!(back, v);
        }
        assert_eq!(decode_key(None, &key(&Value::F64(-0.0))).unwrap(), Value::F64(0.0));
    }
}
