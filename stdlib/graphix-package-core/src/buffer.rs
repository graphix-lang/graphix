use crate::{CachedArgs, CachedVals, EvalCached};
use ::bytes::{BufMut, Bytes, BytesMut};
use arcstr::ArcStr;
use compact_str::format_compact;
use graphix_compiler::{
    BindId, ExecCtx, WriteTarget,
    effects::Effect,
    errf,
    node::{coretraits, place::read_path},
    rep,
};
use graphix_derive::builtin;
use netidx_derive::IntoValue;
use netidx_value::{PBytes, ValArray, Value};

#[derive(Debug, IntoValue)]
#[value(shape = "graphix_compiler::rep::GraphixShape")]
pub(crate) enum EncodingError {
    EncodingError(ArcStr),
}

#[builtin]
pub(crate) fn core_bytes_to_string(b: &[u8]) -> Result<ArcStr, EncodingError> {
    std::str::from_utf8(b).map(ArcStr::from).map_err(|e| {
        EncodingError::EncodingError(
            format_compact!("invalid UTF-8: {e}").as_str().into(),
        )
    })
}

#[builtin]
pub(crate) fn core_bytes_to_string_lossy(b: &[u8]) -> ArcStr {
    ArcStr::from(&*String::from_utf8_lossy(b))
}

#[builtin]
pub(crate) fn core_bytes_from_string(s: &str) -> PBytes {
    PBytes::new(Bytes::copy_from_slice(s.as_bytes()))
}

/// Each run of bytes in `args`, in order, a collection's in its own (a
/// map keyed by arrival takes each chunk in O(log n), where appending to
/// a buffer copies it); `None` where an argument holds anything else.
fn each_piece<'a>(args: &'a [Value], f: &mut impl FnMut(&'a PBytes)) -> Option<()> {
    for v in crate::spread(args) {
        match v {
            Value::Bytes(b) => f(b),
            _ => return None,
        }
    }
    Some(())
}

/// One piece joined to nothing is that piece, shared: nothing is copied.
#[builtin]
pub(crate) fn core_bytes_concat(args: &[Value]) -> Option<Value> {
    let (mut held, mut len, mut last) = (0, 0, None);
    each_piece(args, &mut |b| {
        if !b.is_empty() {
            held += 1;
            len += b.len();
            last = Some(b)
        }
    })?;
    if held <= 1 {
        let empty = || PBytes::new(Bytes::new());
        return Some(Value::Bytes(last.cloned().unwrap_or_else(empty)));
    }
    let mut buf = BytesMut::with_capacity(len);
    each_piece(args, &mut |b| buf.extend_from_slice(b))?;
    Some(Value::Bytes(PBytes::new(buf.freeze())))
}

#[builtin]
pub(crate) fn core_bytes_to_array(b: &[u8]) -> ValArray {
    ValArray::from_iter_exact(b.iter().map(|byte| Value::U8(*byte)))
}

#[builtin]
pub(crate) fn core_bytes_from_array(a: &[Value]) -> Option<Value> {
    let mut buf = BytesMut::with_capacity(a.len());
    for v in a.iter() {
        match v {
            Value::U8(b) => buf.put_u8(*b),
            _ => return None,
        }
    }
    Some(Value::Bytes(PBytes::new(buf.freeze())))
}

#[builtin]
pub(crate) fn core_bytes_len(b: &[u8]) -> u64 {
    b.len() as u64
}

/// Write one spec element; a payload of another shape than its tag
/// declares (a checker hole) is no value, never undefined behaviour.
fn encode_spec(buf: &mut BytesMut, v: &Value) -> Option<()> {
    let (tag, args) = rep::variant(v)?;
    match (&**tag, args.first()?) {
        ("I8", Value::I8(x)) => buf.put_i8(*x),
        ("U8", Value::U8(x)) => buf.put_u8(*x),
        ("I16", Value::I16(x)) => buf.put_i16(*x),
        ("I16LE", Value::I16(x)) => buf.put_i16_le(*x),
        ("U16", Value::U16(x)) => buf.put_u16(*x),
        ("U16LE", Value::U16(x)) => buf.put_u16_le(*x),
        ("I32", Value::I32(x)) => buf.put_i32(*x),
        ("I32LE", Value::I32(x)) => buf.put_i32_le(*x),
        ("U32", Value::U32(x)) => buf.put_u32(*x),
        ("U32LE", Value::U32(x)) => buf.put_u32_le(*x),
        ("I64", Value::I64(x)) => buf.put_i64(*x),
        ("I64LE", Value::I64(x)) => buf.put_i64_le(*x),
        ("U64", Value::U64(x)) => buf.put_u64(*x),
        ("U64LE", Value::U64(x)) => buf.put_u64_le(*x),
        ("F32", Value::F32(x)) => buf.put_f32(*x),
        ("F32LE", Value::F32(x)) => buf.put_f32_le(*x),
        ("F64", Value::F64(x)) => buf.put_f64(*x),
        ("F64LE", Value::F64(x)) => buf.put_f64_le(*x),
        ("Bytes", Value::Bytes(b)) => buf.put_slice(b),
        ("Pad", Value::U64(n)) => {
            // `put_bytes` panics on capacity overflow, so an absurd pad
            // logs and bottoms instead.
            const MAX_PAD: u64 = 64 * 1024 * 1024;
            if *n > MAX_PAD {
                log::error!(
                    target: graphix_compiler::FAILURE_TARGET,
                    "buffer::encode: Pad({n}) exceeds the {MAX_PAD} byte limit — \
                     producing no value"
                );
                return None;
            }
            buf.put_bytes(0, *n as usize)
        }
        ("Varint", Value::U64(n)) => netidx_core::pack::encode_varint(*n, buf),
        ("Zigzag", Value::I64(n)) => {
            netidx_core::pack::encode_varint(netidx_core::pack::i64_zz(*n), buf)
        }
        _ => return None,
    }
    Some(())
}

#[builtin]
pub(crate) fn core_buffer_encode(spec: &Value) -> Option<Value> {
    let mut buf = BytesMut::new();
    for v in crate::elements(spec)? {
        encode_spec(&mut buf, v)?;
    }
    Some(Value::Bytes(PBytes::new(buf.freeze())))
}

/// One decode pass: a cursor over the buffer and the writes it makes,
/// held until the whole spec decodes.
struct Decoder<'a> {
    buf: &'a Bytes,
    pos: usize,
    /// each write's reference, where it lands, and the value
    written: poolshark::local::LPooled<Vec<(BindId, Option<WriteTarget>, Value)>>,
}

fn decode_err(msg: impl std::fmt::Display) -> Value {
    errf!("DecodeError", "{msg}")
}

fn reference(r: &Value) -> Result<BindId, Value> {
    graphix_compiler::reference::cell(r).ok_or_else(|| decode_err("not a reference"))
}

impl<'a> Decoder<'a> {
    /// The length a reference holds: this pass's write first, else the
    /// store; `None` when it has not arrived.
    fn len(&self, ctx: &mut ExecCtx<'_>, r: &Value) -> Result<Option<usize>, Value> {
        let Some(target) = ctx.write_target(reference(r)?) else { return Ok(None) };
        let written =
            self.written.iter().rev().find(|(_, t, _)| t.as_ref() == Some(&target));
        let v = match written {
            Some((_, _, v)) => Some(v.clone()),
            None => match &target {
                WriteTarget::Bind(b) => ctx.rt.store_value(b),
                WriteTarget::Place(root, path) => match ctx.rt.store_value(root) {
                    None => None,
                    Some(rv) => Some(
                        coretraits::with_value_hooks(ctx, || read_path(&rv, path))
                            .map_err(|e| {
                                decode_err(format_args!("length place: {e:#}"))
                            })?,
                    ),
                },
            },
        };
        match v {
            None => Ok(None),
            Some(Value::U64(n)) => Ok(Some(n as usize)),
            Some(v) => Err(decode_err(format_args!("a length of {v}"))),
        }
    }

    /// The next `n` bytes, the cursor past them.
    fn take(&mut self, n: usize) -> Result<&'a [u8], Value> {
        let buf: &'a Bytes = self.buf;
        let bytes = buf.get(self.pos..self.pos.saturating_add(n));
        let bytes = bytes.ok_or_else(|| decode_err("not enough bytes"))?;
        self.pos += n;
        Ok(bytes)
    }

    /// A write through `r`, to where `*r <- v` would land.
    fn put(&mut self, ctx: &ExecCtx<'_>, r: &Value, v: Value) -> Result<(), Value> {
        let r = reference(r)?;
        self.written.push((r, ctx.write_target(r), v));
        Ok(())
    }

    fn fixed<const N: usize>(
        &mut self,
        ctx: &ExecCtx<'_>,
        r: &Value,
        from: fn([u8; N]) -> Value,
    ) -> Result<(), Value> {
        let bytes: [u8; N] = self.take(N)?.try_into().expect("take returns N bytes");
        self.put(ctx, r, from(bytes))
    }

    fn varint(&mut self) -> Result<u64, Value> {
        let mut cursor = &self.buf[self.pos..];
        let v = netidx_core::pack::decode_varint(&mut cursor)
            .map_err(|e| decode_err(format_args!("varint: {e}")))?;
        self.pos = self.buf.len() - cursor.len();
        Ok(v)
    }

    /// Decode one spec element: `Ok(None)` when a length it needs has
    /// not arrived.
    fn element(
        &mut self,
        ctx: &mut ExecCtx<'_>,
        tag: &str,
        a: &[Value],
    ) -> Result<Option<()>, Value> {
        let arg = |i: usize| a.get(i).ok_or_else(|| decode_err("missing argument"));
        match tag {
            "I8" => {
                self.fixed(ctx, arg(0)?, |b: [u8; 1]| Value::I8(i8::from_le_bytes(b)))
            }
            "U8" => self.fixed(ctx, arg(0)?, |b: [u8; 1]| Value::U8(b[0])),
            "I16" => self.fixed(ctx, arg(0)?, |b| Value::I16(i16::from_be_bytes(b))),
            "I16LE" => self.fixed(ctx, arg(0)?, |b| Value::I16(i16::from_le_bytes(b))),
            "U16" => self.fixed(ctx, arg(0)?, |b| Value::U16(u16::from_be_bytes(b))),
            "U16LE" => self.fixed(ctx, arg(0)?, |b| Value::U16(u16::from_le_bytes(b))),
            "I32" => self.fixed(ctx, arg(0)?, |b| Value::I32(i32::from_be_bytes(b))),
            "I32LE" => self.fixed(ctx, arg(0)?, |b| Value::I32(i32::from_le_bytes(b))),
            "U32" => self.fixed(ctx, arg(0)?, |b| Value::U32(u32::from_be_bytes(b))),
            "U32LE" => self.fixed(ctx, arg(0)?, |b| Value::U32(u32::from_le_bytes(b))),
            "I64" => self.fixed(ctx, arg(0)?, |b| Value::I64(i64::from_be_bytes(b))),
            "I64LE" => self.fixed(ctx, arg(0)?, |b| Value::I64(i64::from_le_bytes(b))),
            "U64" => self.fixed(ctx, arg(0)?, |b| Value::U64(u64::from_be_bytes(b))),
            "U64LE" => self.fixed(ctx, arg(0)?, |b| Value::U64(u64::from_le_bytes(b))),
            "F32" => self.fixed(ctx, arg(0)?, |b| Value::F32(f32::from_be_bytes(b))),
            "F32LE" => self.fixed(ctx, arg(0)?, |b| Value::F32(f32::from_le_bytes(b))),
            "F64" => self.fixed(ctx, arg(0)?, |b| Value::F64(f64::from_be_bytes(b))),
            "F64LE" => self.fixed(ctx, arg(0)?, |b| Value::F64(f64::from_le_bytes(b))),
            "Bytes" | "UTF8" | "Skip" => {
                let Some(n) = self.len(ctx, arg(0)?)? else { return Ok(None) };
                let at = self.pos;
                self.take(n)?;
                let bytes = self.buf.slice(at..at + n);
                match tag {
                    "Bytes" => {
                        self.put(ctx, arg(1)?, Value::Bytes(PBytes::new(bytes)))?
                    }
                    "UTF8" => {
                        let s = std::str::from_utf8(&bytes).map_err(|e| {
                            decode_err(format_args!("invalid UTF-8: {e}"))
                        })?;
                        self.put(ctx, arg(1)?, Value::String(ArcStr::from(s)))?
                    }
                    _ => (),
                }
                Ok(())
            }
            "Varint" => {
                let v = self.varint()?;
                self.put(ctx, arg(0)?, Value::U64(v))
            }
            "Zigzag" => {
                let v = self.varint()?;
                self.put(ctx, arg(0)?, Value::I64(netidx_core::pack::i64_uzz(v)))
            }
            _ => return Err(decode_err(format_args!("unknown spec {tag}"))),
        }
        .map(Some)
    }
}

#[derive(Debug, Default)]
pub(crate) struct DecodeEv;
crate::unit_image_state!(DecodeEv);

impl EvalCached for DecodeEv {
    const EFFECT: Effect = Effect::Io(None);
    const NAME: &str = crate::sig::core_buffer_decode::NAME;

    fn eval(&mut self, ctx: &mut ExecCtx<'_>, from: &CachedVals) -> Option<Value> {
        decode(ctx, from, true)
    }

    fn quiet(&mut self, ctx: &mut ExecCtx<'_>, from: &CachedVals) -> Option<Value> {
        decode(ctx, from, false)
    }
}

/// Decode `from`'s buffer by its spec, and when `commit`, write what the
/// whole spec decoded to its references.
fn decode(ctx: &mut ExecCtx<'_>, from: &CachedVals, commit: bool) -> Option<Value> {
    use crate::sig::core_buffer_decode::index as a;
    let buf = from.get::<Bytes>(a::buf)?;
    let mut d = Decoder { buf: &buf, pos: 0, written: Default::default() };
    for elem in crate::elements(from.value(a::spec)?)? {
        let (tag, args) = rep::variant(elem)?;
        match d.element(ctx, tag, args) {
            Ok(Some(())) => (),
            Ok(None) => return None,
            Err(e) => return Some(e),
        }
    }
    if commit {
        for (r, _, v) in d.written.drain(..) {
            crate::write_through(ctx, r, v);
        }
    }
    Some(Value::Bytes(PBytes::new(buf.slice(d.pos..))))
}

pub(crate) type BufferDecode = CachedArgs<DecodeEv>;

#[cfg(test)]
mod test {
    use super::*;
    use crate::testing::prints;

    fn bytes(b: &'static [u8]) -> Value {
        Value::Bytes(PBytes::new(Bytes::from_static(b)))
    }

    // One piece beside empty ones is answered as it is, sharing its
    // bytes; two are joined in order, an array's and a map's among them.
    #[test]
    fn concat_shares_a_lone_piece() {
        let piece = bytes(b"abc");
        let Value::Bytes(held) = &piece else { unreachable!() };
        let args = [bytes(b""), piece.clone(), Value::Array(ValArray::from_iter([]))];
        let Some(Value::Bytes(lone)) = core_bytes_concat(&args) else { panic!() };
        assert_eq!(lone.as_ptr(), held.as_ptr());
        let args = [piece, Value::Array(ValArray::from_iter([bytes(b"de"), bytes(b"")]))];
        let Some(Value::Bytes(joined)) = core_bytes_concat(&args) else { panic!() };
        assert_eq!(&joined[..], b"abcde");
        let Some(Value::Bytes(none)) = core_bytes_concat(&[bytes(b"")]) else { panic!() };
        assert!(none.is_empty());
        assert!(core_bytes_concat(&[Value::I64(1)]).is_none());
    }

    crate::run!(
        decode_length_place_uses_custom_ord_hooks,
        r#"{
            type K = Abstract<i64>;
            impl Eq for K {
                let eq = |a, b| a.0 % 10 == b.0 % 10
            };
            impl Ord for K {
                let cmp = |a, b| {
                    let x = a.0 % 10;
                    let y = b.0 % 10;
                    select x < y {
                        true => `Less,
                        false => select x > y { true => `Greater, false => `Equal }
                    }
                }
            };
            let m = { K(1) => u64:3 };
            let out = "";
            let rest = buffer::decode(
                buffer::from_string("abcdef"),
                [`UTF8(&m{K(11)}, &mut out)]
            )$;
            select out {
                "" => never(),
                s => (s, buffer::to_string(rest)$)
            }
        }"#,
        prints(r#"["abc", "def"]"#)
    );

    crate::run!(
        decode_missing_length_place_returns_decode_error,
        r#"{
            let m = { 1 => u64:3 };
            let out = "";
            let res = buffer::decode(
                buffer::from_string("abcdef"),
                [`UTF8(&m{99}, &mut out)]
            );
            is_err(res)
        }"#,
        prints("true")
    );
}
