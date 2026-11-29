#![doc(
    html_logo_url = "https://graphix-lang.github.io/graphix/graphix-icon.svg",
    html_favicon_url = "https://graphix-lang.github.io/graphix/graphix-icon.svg"
)]
use arcstr::{ArcStr, literal};
use bytes::Bytes;
use graphix_compiler::{
    abstract_value::to_marked_data, env::Env, errf, rep, typ::Unnamed,
};
use graphix_package_core::{
    CachedArgs, CachedVals, CastTarget, FrontFormat, ReadFormat, TypedFront, TypedRead,
};
use netidx_core::pack::{Pack, PackError};
use netidx_value::{PBytes, ValArray, Value};
use poolshark::local::LPooled;

#[derive(Debug)]
struct Packed;

impl ReadFormat for Packed {
    const NAME: &str = "pack_read";
    const TAG: ArcStr = literal!("PackErr");
    type Args = Bytes;

    fn prepare_args(cached: &CachedVals, _exact: bool) -> Option<Bytes> {
        cached.get::<Bytes>(1)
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

type PackRead = CachedArgs<TypedRead<Packed>>;

#[derive(Debug)]
struct PackedFront;

impl FrontFormat for PackedFront {
    const NAME: &str = "pack_read_front";
    const TAG: ArcStr = literal!("PackErr");

    fn front(
        data: &[u8],
        max: usize,
        at_end: bool,
        _exact: bool,
    ) -> std::result::Result<(LPooled<Vec<Value>>, usize), Value> {
        let mut values: LPooled<Vec<Value>> = LPooled::take();
        let mut rest = data;
        while values.len() < max && !rest.is_empty() {
            let mut after = rest;
            match rep::decode_marked_data(&mut after) {
                Ok(v) => {
                    values.push(v);
                    rest = after
                }
                Err(PackError::BufferShort) if !at_end => break,
                Err(e) => return Err(errf!(Self::TAG, "{e}")),
            }
        }
        Ok((values, data.len() - rest.len()))
    }

    fn read(target: &CastTarget, env: &Env, values: Value, unnamed: Unnamed) -> Value {
        target.read_marked_data(env, &Self::TAG, values, unnamed)
    }
}

type PackReadFront = CachedArgs<TypedFront<PackedFront>>;

fn fc_write_bytes(args: &[Value]) -> Option<Value> {
    let v = match to_marked_data(args.first()?) {
        Ok(v) => v,
        Err(e) => return Some(errf!("PackErr", "{e}")),
    };
    let len = v.encoded_len();
    let mut buf = Vec::with_capacity(len);
    Some(match v.encode(&mut buf) {
        Ok(()) => Value::Bytes(PBytes::new(Bytes::from(buf))),
        Err(e) => errf!("PackErr", "{e}"),
    })
}

graphix_package_core::fast_builtin!(
    PackWriteBytes,
    PackWriteBytesEv,
    "pack_write_bytes",
    fc_write_bytes; cached
);

graphix_derive::defpackage! {
    builtins => [
        PackRead,
        PackReadFront,
        PackWriteBytes,
    ],
}
