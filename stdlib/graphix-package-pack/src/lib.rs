#![doc(
    html_logo_url = "https://graphix-lang.github.io/graphix/graphix-icon.svg",
    html_favicon_url = "https://graphix-lang.github.io/graphix/graphix-icon.svg"
)]
use arcstr::{ArcStr, literal};
use bytes::Bytes;
use compact_str::format_compact;
use graphix_compiler::{
    abstract_value::to_marked_data,
    env::Env,
    errf, rep,
    typ::{CastInput, Unnamed},
};
use graphix_derive::builtin;
use graphix_package_core::{CastTarget, FrontFormat, ReadFormat};
use graphix_package_sys::typed::{Labels, ReadMany, ReadOne, StreamFormat};
use netidx_core::pack::PackError;
use netidx_derive::IntoValue;
use netidx_value::{PBytes, ValArray, Value};
use poolshark::local::LPooled;

#[derive(Debug)]
struct Packed;

impl ReadFormat for Packed {
    const NAME: &str = crate::sig::pack_read::NAME;
    const STRICT: usize = crate::sig::pack_read::index::strict;
    const INPUT: usize = crate::sig::pack_read::index::input;
    const TAG: ArcStr = literal!("PackError");
    type Args = Bytes;

    fn args(input: &Value, _exact: bool) -> Option<Bytes> {
        match input {
            Value::Bytes(b) => Some((**b).clone()),
            _ => None,
        }
    }

    /// A decoded value comes back as the one element of an array, so an
    /// error value decoded from the bytes is data, never the reader's own.
    fn parse(b: Bytes) -> Value {
        let mut rest = b.as_ref();
        match rep::decode_marked_data(&mut rest) {
            Ok(_) if !rest.is_empty() => {
                errf!(Self::TAG, "{} bytes follow the value", rest.len())
            }
            Ok(v) => Value::Array(ValArray::from_iter([v])),
            Err(e) => errf!(Self::TAG, "{e}"),
        }
    }

    fn read(target: &CastTarget, env: &Env, v: Value, unnamed: Unnamed) -> Value {
        match v {
            Value::Array(a) if a.len() == 1 => {
                target.read_marked_data(env, &Self::TAG, a[0].clone(), unnamed)
            }
            v => target.read(env, &Self::TAG, v, unnamed),
        }
    }
}

#[derive(Debug)]
struct PackedFront;

impl FrontFormat for PackedFront {
    const TAG: ArcStr = literal!("PackError");
    const INPUT: CastInput = CastInput::Marked;

    /// A length that runs past the data is `TooBig` to the decoder, which
    /// reads whole messages: here it is a value still arriving.
    fn front(
        data: &[u8],
        max: usize,
        at_end: bool,
        _exact: bool,
    ) -> std::result::Result<(LPooled<Vec<(Value, usize)>>, usize), Value> {
        let mut values: LPooled<Vec<(Value, usize)>> = LPooled::take();
        let mut rest = data;
        while values.len() < max && !rest.is_empty() {
            let mut after = rest;
            match rep::decode_marked_data(&mut after) {
                Ok(v) => {
                    values.push((v, data.len() - after.len()));
                    rest = after
                }
                Err(PackError::BufferShort | PackError::TooBig) if !at_end => break,
                Err(e) => return Err(errf!(Self::TAG, "{e}")),
            }
        }
        Ok((values, data.len() - rest.len()))
    }
}

/// Packed values as their readers take them: bytes read whole, or the
/// values of a stream.
#[derive(Debug)]
struct PackStream;

impl StreamFormat for PackStream {
    type Text = Packed;
    type Front = PackedFront;

    const READ: &str = crate::sig::pack_read::NAME;
    const READ_ARITY: usize = crate::sig::pack_read::ARITY;
    const READ_LABELS: Labels = Labels {
        strict: crate::sig::pack_read::index::strict,
        buf_size: crate::sig::pack_read::index::buf_size,
        limit: crate::sig::pack_read::index::limit,
    };
    const READ_INPUT: usize = crate::sig::pack_read::index::input;
    const READ_MANY: &str = crate::sig::pack_read_many::NAME;
    const MANY_ARITY: usize = crate::sig::pack_read_many::ARITY;
    const MANY_LABELS: Labels = Labels {
        strict: crate::sig::pack_read_many::index::strict,
        buf_size: crate::sig::pack_read_many::index::buf_size,
        limit: crate::sig::pack_read_many::index::limit,
    };
    const MANY_BATCH: usize = crate::sig::pack_read_many::index::batch;
    const MANY_CLOCK: usize = crate::sig::pack_read_many::index::clock;
    const MANY_STREAM: usize = crate::sig::pack_read_many::index::s;
}

type PackRead = ReadOne<PackStream>;
type PackReadMany = ReadMany<PackStream>;

#[derive(IntoValue)]
#[value(shape = "graphix_compiler::rep::GraphixShape")]
enum PackErr {
    PackError(ArcStr),
}

impl From<anyhow::Error> for PackErr {
    fn from(e: anyhow::Error) -> Self {
        Self::PackError(format_compact!("{e}").as_str().into())
    }
}

impl From<PackError> for PackErr {
    fn from(e: PackError) -> Self {
        Self::PackError(format_compact!("{e}").as_str().into())
    }
}

#[builtin(cached)]
fn pack_write_bytes(value: &Value) -> Result<PBytes, PackErr> {
    let v = to_marked_data(value)?;
    let mut buf = Vec::with_capacity(rep::marked_data_encoded_len(&v));
    rep::encode_marked_data(&v, &mut buf)?;
    Ok(PBytes::new(Bytes::from(buf)))
}

/// `values` packed one after another: they frame themselves.
#[builtin(cached)]
fn pack_write_many(values: &ValArray) -> Result<PBytes, PackErr> {
    let mut buf: Vec<u8> = Vec::new();
    for v in values.iter() {
        let v = to_marked_data(v)?;
        buf.reserve(rep::marked_data_encoded_len(&v));
        rep::encode_marked_data(&v, &mut buf)?;
    }
    Ok(PBytes::new(Bytes::from(buf)))
}

graphix_derive::defpackage! {
    builtins => [
        PackRead,
        PackReadMany,
        pack_write_bytes,
        pack_write_many,
    ],
}

#[cfg(test)]
mod test {
    use super::*;
    use graphix_compiler::list;
    use graphix_package_core::FrontFormat;

    // Packed values cut at any byte give the whole ones before the cut
    // and wait for the rest; at the end of the data a cut value is an
    // error.
    #[test]
    fn the_front_of_a_buffer_gives_whole_values() {
        let values = [
            Value::I64(7),
            Value::String("hello".into()),
            Value::Null,
            rep::tuple([Value::I64(1), Value::String("x".into())]),
            rep::structure([
                ("a".into(), Value::I64(2)),
                ("b".into(), Value::Bool(true)),
            ]),
            rep::make_variant("Tag".into(), [Value::I64(3)]),
            list::from_iter([Value::I64(4), Value::I64(5)]),
            rep::make_abstract("Meters".into(), Value::F64(3.5)),
        ];
        let mut data: Vec<u8> = Vec::new();
        let mut ends: Vec<usize> = Vec::new();
        for v in values.iter() {
            rep::encode_marked_data(v, &mut data).unwrap();
            ends.push(data.len())
        }
        for cut in 0..=data.len() {
            let (found, used) =
                PackedFront::front(&data[..cut], usize::MAX, false, false).unwrap();
            let whole = ends.iter().filter(|e| **e <= cut).count();
            let read: Vec<Value> = found.iter().map(|(v, _)| v.clone()).collect();
            assert_eq!(&read[..], &values[..whole], "cut at {cut}");
            let at: Vec<usize> = found.iter().map(|(_, end)| *end).collect();
            assert_eq!(&at[..], &ends[..whole], "cut at {cut}");
            assert_eq!(used, ends[..whole].last().copied().unwrap_or(0), "cut at {cut}");
            let at_end = PackedFront::front(&data[..cut], usize::MAX, true, false);
            assert_eq!(at_end.is_ok(), ends.contains(&cut) || cut == 0, "cut at {cut}");
        }
        let (found, used) = PackedFront::front(&data, 2, false, false).unwrap();
        assert_eq!((found.len(), used), (2, ends[1]));
    }
}
