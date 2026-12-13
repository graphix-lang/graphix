#![doc(
    html_logo_url = "https://graphix-lang.github.io/graphix/graphix-icon.svg",
    html_favicon_url = "https://graphix-lang.github.io/graphix/graphix-icon.svg"
)]
use ahash::AHashSet;
use anyhow::Result;
use arcstr::{ArcStr, literal};
use bytes::Bytes;
use compact_str::{CompactString, format_compact};
use graphix_compiler::{
    env::Env,
    errf,
    typ::{CastInput, FnType, Type, Unnamed},
};
use graphix_derive::builtin;
use graphix_package_core::{
    CastTarget, Form, FrontFormat, ReadFormat, ReadInput, Shape, f32_as_written, shape,
};
use graphix_package_sys::typed::{Labels, ReadMany, ReadOne, StreamFormat};
use netidx_derive::IntoValue;
use netidx_value::{PBytes, ValArray, Value};
use poolshark::local::LPooled;
use rust_decimal::{Decimal, prelude::ToPrimitive};
use serde::{
    Deserialize, Deserializer, Serialize, Serializer,
    de::{self, DeserializeSeed, MapAccess, SeqAccess, Visitor},
    ser::{Error as _, SerializeMap, SerializeSeq},
};
use std::fmt;

/// A JSON document read straight into a graphix value: a number is the
/// first of i64 and u64 that holds it, else as [`number`] says, and an
/// object an array of `[key, value]` pairs sorted by key, a repeated key's
/// last value kept.
#[derive(Clone, Copy)]
struct JsonValue {
    exact: bool,
}

impl JsonValue {
    /// The one document `de` holds, nothing after it.
    fn read<'de, R: serde_json::de::Read<'de>>(
        self,
        mut de: serde_json::Deserializer<R>,
    ) -> serde_json::Result<Value> {
        let v = self.deserialize(&mut de)?;
        de.end()?;
        Ok(v)
    }
}

impl<'de> DeserializeSeed<'de> for JsonValue {
    type Value = Value;

    fn deserialize<D: Deserializer<'de>>(self, d: D) -> Result<Value, D::Error> {
        d.deserialize_any(self)
    }
}

/// An object's key, read into an `ArcStr` once.
struct JsonKey(ArcStr);

impl<'de> Deserialize<'de> for JsonKey {
    fn deserialize<D: Deserializer<'de>>(d: D) -> Result<Self, D::Error> {
        struct KeyVisitor;
        impl<'de> Visitor<'de> for KeyVisitor {
            type Value = ArcStr;

            fn expecting(&self, f: &mut fmt::Formatter) -> fmt::Result {
                f.write_str("an object key")
            }

            fn visit_str<E: de::Error>(self, s: &str) -> Result<ArcStr, E> {
                Ok(ArcStr::from(s))
            }
        }
        d.deserialize_str(KeyVisitor).map(JsonKey)
    }
}

/// The key serde_json's arbitrary_precision passes a number under.
const NUMBER_TOKEN: &str = "$serde_json::private::Number";

/// A number past i64 and u64: an f64, or, when `exact`, a decimal where
/// the f64 does not read back as the text and a decimal holds it, so an
/// integer target refuses what does not fit and a decimal target reads it
/// whole. `None` past f64's range.
fn number(n: &serde_json::Number, exact: bool) -> Option<Value> {
    let f = n.as_f64()?;
    let text = n.as_str();
    let d = match exact {
        false => None,
        true => text.parse::<Decimal>().ok(),
    };
    Some(match d {
        Some(d) if !reads_back(f, &d) => Value::Decimal(d.into()),
        _ => Value::F64(f),
    })
}

/// Whether `f` reads back as `d`: `d` itself when it is a whole number,
/// else in its shortest form.
fn reads_back(f: f64, d: &Decimal) -> bool {
    match d.fract().is_zero() {
        true => d.to_i128() == Some(f as i128),
        false => Decimal::from_str_exact(&format_compact!("{f}")).is_ok_and(|s| s == *d),
    }
}

impl<'de> Visitor<'de> for JsonValue {
    type Value = Value;

    fn expecting(&self, f: &mut fmt::Formatter) -> fmt::Result {
        f.write_str("a JSON value")
    }

    fn visit_unit<E: de::Error>(self) -> Result<Value, E> {
        Ok(Value::Null)
    }

    fn visit_bool<E: de::Error>(self, b: bool) -> Result<Value, E> {
        Ok(Value::Bool(b))
    }

    fn visit_i64<E: de::Error>(self, i: i64) -> Result<Value, E> {
        Ok(Value::I64(i))
    }

    fn visit_u64<E: de::Error>(self, u: u64) -> Result<Value, E> {
        Ok(i64::try_from(u).map_or(Value::U64(u), Value::I64))
    }

    fn visit_f64<E: de::Error>(self, f: f64) -> Result<Value, E> {
        Ok(Value::F64(f))
    }

    fn visit_str<E: de::Error>(self, s: &str) -> Result<Value, E> {
        Ok(Value::String(ArcStr::from(s)))
    }

    fn visit_seq<A: SeqAccess<'de>>(self, mut a: A) -> Result<Value, A::Error> {
        let mut vals: LPooled<Vec<Value>> = LPooled::take();
        while let Some(v) = a.next_element_seed(self)? {
            vals.push(v)
        }
        Ok(Value::Array(ValArray::from_iter_exact(vals.drain(..))))
    }

    fn visit_map<A: MapAccess<'de>>(self, mut a: A) -> Result<Value, A::Error> {
        let mut pairs: LPooled<Vec<(ArcStr, Value)>> = LPooled::take();
        while let Some(JsonKey(k)) = a.next_key()? {
            // arbitrary_precision hands a number over as a one-entry map
            // under NUMBER_TOKEN, so an object whose first key is it reads as
            // a number
            if pairs.is_empty() && &*k == NUMBER_TOKEN {
                let n: CompactString = a.next_value()?;
                if &*n == "-0" {
                    return Ok(Value::F64(-0.0));
                }
                let n = n.parse::<serde_json::Number>().map_err(de::Error::custom)?;
                return match (n.as_i64(), n.as_u64()) {
                    (Some(i), _) => Ok(Value::I64(i)),
                    (None, Some(u)) => Ok(Value::U64(u)),
                    (None, None) => number(&n, self.exact)
                        .ok_or_else(|| de::Error::custom("number out of range")),
                };
            }
            let v = a.next_value_seed(self)?;
            pairs.push((k, v))
        }
        // stable, so of a repeated key's pairs the last written is last
        pairs.sort_by(|a, b| a.0.cmp(&b.0));
        let mut vals: LPooled<Vec<Value>> = LPooled::take();
        let mut pairs = pairs.drain(..).peekable();
        while let Some((k, v)) = pairs.next() {
            if pairs.peek().is_some_and(|(next, _)| *next == k) {
                continue;
            }
            vals.push(Value::Array(ValArray::from([Value::String(k), v])));
        }
        Ok(Value::Array(ValArray::from_iter_exact(vals.drain(..))))
    }
}

/// How many containers deep a value may not nest to be written as JSON:
/// where json::read's recursion limit refuses, short of the serializer's
/// recursion running out of stack.
const MAX_DEPTH: usize = 128;

/// `value` as JSON, written as its type `typ` says (`None` reads the value
/// alone), in the form `form`: a serde view a writer serializes as it
/// walks the value.
pub struct JsonView<'a> {
    env: &'a Env,
    typ: Option<&'a Type>,
    value: &'a Value,
    form: Form,
    depth: usize,
}

impl<'a> JsonView<'a> {
    pub fn new(
        env: &'a Env,
        typ: Option<&'a Type>,
        value: &'a Value,
        form: Form,
    ) -> Self {
        Self { env, typ, value, form, depth: 0 }
    }

    fn under(
        &self,
        typ: Option<&'a Type>,
        value: &'a Value,
        form: Form,
        levels: usize,
    ) -> Self {
        Self { typ, value, form, depth: self.depth + levels, ..*self }
    }
}

impl Serialize for JsonView<'_> {
    fn serialize<S: Serializer>(&self, s: S) -> Result<S::Ok, S::Error> {
        let (shape, form) =
            shape(self.env, self.typ, self.value, self.form).map_err(S::Error::custom)?;
        let containers = match &shape {
            Shape::Pairs(_) => 2,
            Shape::Object(..) | Shape::Seq(_) | Shape::Leaf(Value::Bytes(_)) => 1,
            Shape::Leaf(_) => 0,
        };
        if containers > 0 && self.depth + containers >= MAX_DEPTH {
            return Err(S::Error::custom(format_args!(
                "the value nests {MAX_DEPTH} containers deep or more"
            )));
        }
        match shape {
            Shape::Object(entries, _) => {
                let mut map = s.serialize_map(Some(entries.len()))?;
                let mut keys: LPooled<AHashSet<ArcStr>> = LPooled::take();
                for (k, v, t) in entries.iter() {
                    // two keys may print alike (`1` and `"1"`): never one for two
                    if !keys.insert(k.clone()) {
                        return Err(S::Error::custom(format_args!(
                            "two keys write as the same JSON key {k}"
                        )));
                    }
                    map.serialize_entry(k.as_str(), &self.under(t.as_ref(), v, form, 1))?;
                }
                map.end()
            }
            Shape::Seq(elems) => {
                let mut seq = s.serialize_seq(Some(elems.len()))?;
                for (v, t) in elems.iter() {
                    seq.serialize_element(&self.under(t.as_ref(), v, form, 1))?;
                }
                seq.end()
            }
            Shape::Pairs(pairs) => {
                let mut seq = s.serialize_seq(Some(pairs.len()))?;
                let mut seen: LPooled<AHashSet<serde_json::Value>> = LPooled::take();
                for (k, kt, v, vt) in pairs.iter() {
                    let k = serde_json::to_value(self.under(kt.as_ref(), k, form, 2))
                        .map_err(S::Error::custom)?;
                    if seen.contains(&k) {
                        return Err(S::Error::custom(
                            "two keys write as the same JSON data",
                        ));
                    }
                    seq.serialize_element(&(&k, self.under(vt.as_ref(), v, form, 2)))?;
                    seen.insert(k);
                }
                seq.end()
            }
            Shape::Leaf(v) => serialize_leaf(&v, s),
        }
    }
}

fn serialize_leaf<S: Serializer>(value: &Value, s: S) -> Result<S::Ok, S::Error> {
    match value {
        Value::Null => s.serialize_unit(),
        Value::Bool(b) => s.serialize_bool(*b),
        Value::I8(n) => s.serialize_i8(*n),
        Value::I16(n) => s.serialize_i16(*n),
        Value::I32(n) | Value::Z32(n) => s.serialize_i32(*n),
        Value::I64(n) | Value::Z64(n) => s.serialize_i64(*n),
        Value::U8(n) => s.serialize_u8(*n),
        Value::U16(n) => s.serialize_u16(*n),
        Value::U32(n) | Value::V32(n) => s.serialize_u32(*n),
        Value::U64(n) | Value::V64(n) => s.serialize_u64(*n),
        Value::F32(n) => match f32_as_written(*n) {
            f if f.is_finite() => s.serialize_f64(f),
            _ => Err(S::Error::custom(format_args!("cannot represent {n} as JSON"))),
        },
        Value::F64(n) if n.is_finite() => s.serialize_f64(*n),
        Value::F64(n) => {
            Err(S::Error::custom(format_args!("cannot represent {n} as JSON")))
        }
        Value::Decimal(d) => match d.to_string().parse::<serde_json::Number>() {
            Ok(n) => n.serialize(s),
            Err(e) => {
                Err(S::Error::custom(format_args!("cannot write {d} as JSON: {e}")))
            }
        },
        Value::String(st) => s.serialize_str(st),
        Value::Bytes(b) => s.collect_seq(b.iter()),
        Value::DateTime(dt) => s.serialize_str(&dt.to_rfc3339()),
        Value::Duration(d) => {
            let secs = d.as_secs();
            let nanos = d.subsec_nanos();
            let text = if nanos == 0 {
                format_compact!("{secs}.0")
            } else {
                let frac = format_compact!("{nanos:09}");
                format_compact!("{secs}.{}", frac.trim_end_matches('0'))
            };
            match text.parse::<serde_json::Number>() {
                Ok(n) => n.serialize(s),
                Err(e) => {
                    Err(S::Error::custom(format_args!("cannot write {d:?} as JSON: {e}")))
                }
            }
        }
        Value::Array(_) | Value::Map(_) => {
            unreachable!("shape reads every array and map")
        }
        Value::Error(_) => Err(S::Error::custom("cannot serialize Error to JSON")),
        Value::Abstract(_) => {
            Err(S::Error::custom("cannot serialize abstract type to JSON"))
        }
    }
}

#[derive(Debug)]
struct Json;

impl ReadFormat for Json {
    const NAME: &str = crate::sig::json_read::NAME;
    const STRICT: usize = crate::sig::json_read::index::strict;
    const INPUT: usize = crate::sig::json_read::index::input;
    const TAG: ArcStr = literal!("JsonError");
    type Args = (ReadInput, bool);

    fn args(input: &Value, exact: bool) -> Option<(ReadInput, bool)> {
        Some((ReadInput::of(input)?, exact))
    }

    fn parse((input, exact): (ReadInput, bool)) -> Value {
        let seed = JsonValue { exact };
        let json = match &input {
            ReadInput::Str(s) => seed.read(serde_json::Deserializer::from_str(s)),
            ReadInput::Bytes(b) => seed.read(serde_json::Deserializer::from_slice(b)),
        };
        match json {
            Ok(v) => v,
            Err(e) => errf!(Self::TAG, "{e}"),
        }
    }

    /// Every decimal `parse` makes is a float it read exactly.
    fn read(target: &CastTarget, env: &Env, v: Value, unnamed: Unnamed) -> Value {
        target.read_text(env, &Self::TAG, v, true, unnamed)
    }
}

/// One JSON value, read as [`JsonValue`] reads it with `EXACT`.
struct Front<const EXACT: bool>(Value);

impl<'de, const EXACT: bool> Deserialize<'de> for Front<EXACT> {
    fn deserialize<D: Deserializer<'de>>(d: D) -> Result<Self, D::Error> {
        JsonValue { exact: EXACT }.deserialize(d).map(Front)
    }
}

/// The whole values at the front of `data` ([`FrontFormat::front`]).
fn front<const EXACT: bool>(
    data: &[u8],
    max: usize,
    at_end: bool,
) -> serde_json::Result<(LPooled<Vec<(Value, usize)>>, usize)> {
    let mut values: LPooled<Vec<(Value, usize)>> = LPooled::take();
    let mut used = 0;
    let mut stream =
        serde_json::Deserializer::from_slice(data).into_iter::<Front<EXACT>>();
    while values.len() < max {
        match stream.next() {
            // nothing but space is left
            None => {
                used = data.len();
                break;
            }
            Some(Ok(Front(v))) => {
                let end = stream.byte_offset();
                // a number or a literal has no closing byte: one that runs
                // to the end of the data may go on in what follows it
                let closed = matches!(data[end - 1], b'}' | b']' | b'"');
                if end == data.len() && !at_end && !closed {
                    break;
                }
                values.push((v, end));
                used = end
            }
            Some(Err(e)) if e.is_eof() && !at_end => break,
            Some(Err(e)) => return Err(e),
        }
    }
    Ok((values, used))
}

#[derive(Debug)]
struct JsonFront;

impl FrontFormat for JsonFront {
    const TAG: ArcStr = literal!("JsonError");
    const INPUT: CastInput = CastInput::Text { exact_floats: true };

    fn front(
        data: &[u8],
        max: usize,
        at_end: bool,
        exact: bool,
    ) -> std::result::Result<(LPooled<Vec<(Value, usize)>>, usize), Value> {
        let found = match exact {
            true => front::<true>(data, max, at_end),
            false => front::<false>(data, max, at_end),
        };
        found.map_err(|e| errf!(Self::TAG, "{e}"))
    }
}

/// JSON as its readers take it: text read whole, or the values of a
/// stream.
#[derive(Debug)]
struct JsonStream;

impl StreamFormat for JsonStream {
    type Text = Json;
    type Front = JsonFront;

    const READ: &str = crate::sig::json_read::NAME;
    const READ_ARITY: usize = crate::sig::json_read::ARITY;
    const READ_LABELS: Labels = Labels {
        strict: crate::sig::json_read::index::strict,
        buf_size: crate::sig::json_read::index::buf_size,
        limit: crate::sig::json_read::index::limit,
    };
    const READ_INPUT: usize = crate::sig::json_read::index::input;
    const READ_MANY: &str = crate::sig::json_read_many::NAME;
    const MANY_ARITY: usize = crate::sig::json_read_many::ARITY;
    const MANY_LABELS: Labels = Labels {
        strict: crate::sig::json_read_many::index::strict,
        buf_size: crate::sig::json_read_many::index::buf_size,
        limit: crate::sig::json_read_many::index::limit,
    };
    const MANY_BATCH: usize = crate::sig::json_read_many::index::batch;
    const MANY_CLOCK: usize = crate::sig::json_read_many::index::clock;
    const MANY_STREAM: usize = crate::sig::json_read_many::index::s;
}

type JsonRead = ReadOne<JsonStream>;
type JsonReadMany = ReadMany<JsonStream>;

#[derive(Debug, IntoValue)]
#[value(shape = "graphix_compiler::rep::GraphixShape")]
enum JsonError {
    JsonError(ArcStr),
}

impl From<serde_json::Error> for JsonError {
    fn from(e: serde_json::Error) -> Self {
        Self::JsonError(format_compact!("{e}").as_str().into())
    }
}

/// `value` as JSON, written as its type `typ` at the call site says,
/// or the error to answer with.
fn encode(
    env: &Env,
    typ: Option<&Type>,
    pretty: bool,
    value: &Value,
) -> Result<LPooled<Vec<u8>>, JsonError> {
    let json = JsonView::new(env, typ, value, Form::Text);
    let mut buf: LPooled<Vec<u8>> = LPooled::take();
    if pretty {
        serde_json::to_writer_pretty(&mut *buf, &json)?;
    } else {
        serde_json::to_writer(&mut *buf, &json)?;
    }
    Ok(buf)
}

#[builtin(typed, cached)]
fn json_write_str(
    env: &Env,
    ft: &FnType,
    pretty: bool,
    value: &Value,
) -> Result<ArcStr, JsonError> {
    let typ = ft.args.get(crate::sig::json_write_str::index::value).map(|a| &a.typ);
    let buf = encode(env, typ, pretty, value)?;
    // serde_json always produces valid UTF-8
    Ok(ArcStr::from(unsafe { std::str::from_utf8_unchecked(&buf) }))
}

#[builtin(typed, cached)]
fn json_write_bytes(
    env: &Env,
    ft: &FnType,
    pretty: bool,
    value: &Value,
) -> Result<PBytes, JsonError> {
    let typ = ft.args.get(crate::sig::json_write_bytes::index::value).map(|a| &a.typ);
    let buf = encode(env, typ, pretty, value)?;
    Ok(PBytes::new(Bytes::copy_from_slice(&buf)))
}

/// `values` as JSON, each value followed by a newline and written as the
/// array's element type at the call site says: values written one after
/// another read back apart.
#[builtin(typed, cached)]
fn json_write_lines(
    env: &Env,
    ft: &FnType,
    pretty: bool,
    values: &ValArray,
) -> Result<PBytes, JsonError> {
    let elem = ft.args.get(crate::sig::json_write_lines::index::values).and_then(|a| {
        a.typ.with_deref(|t| match t? {
            Type::Array(e) => Some((**e).clone()),
            _ => None,
        })
    });
    let mut buf: LPooled<Vec<u8>> = LPooled::take();
    for v in values.iter() {
        let json = JsonView::new(env, elem.as_ref(), v, Form::Text);
        if pretty {
            serde_json::to_writer_pretty(&mut *buf, &json)?;
        } else {
            serde_json::to_writer(&mut *buf, &json)?;
        }
        buf.push(b'\n')
    }
    Ok(PBytes::new(Bytes::copy_from_slice(&buf)))
}

graphix_derive::defpackage! {
    builtins => [
        JsonRead,
        JsonReadMany,
        json_write_str,
        json_write_bytes,
        json_write_lines,
    ],
}

#[cfg(test)]
mod test {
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
}
