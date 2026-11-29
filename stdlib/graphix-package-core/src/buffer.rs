use ::bytes::{BufMut, Bytes, BytesMut};
use arcstr::ArcStr;
use graphix_compiler::{BindId, ExecCtx, Rt, effects::Effect, errf, rep};
use netidx_value::{PBytes, ValArray, Value};

use crate::{CachedArgs, CachedVals, EvalCached, fast_get};
use graphix_compiler::{WriteTarget, node::place::read_path};

fn fc_bytes_to_string(args: &[Value]) -> Option<Value> {
    let b = fast_get::<Bytes>(args, 0)?;
    match std::str::from_utf8(&b) {
        Ok(s) => Some(Value::String(ArcStr::from(s))),
        Err(e) => Some(errf!("EncodingError", "invalid UTF-8: {e}")),
    }
}

crate::fast_builtin!(pub(crate) BytesToString, BytesToStringEv, "core_bytes_to_string", fc_bytes_to_string);

fn fc_bytes_to_string_lossy(args: &[Value]) -> Option<Value> {
    let b = fast_get::<Bytes>(args, 0)?;
    Some(Value::String(ArcStr::from(&*String::from_utf8_lossy(&b))))
}

crate::fast_builtin!(pub(crate) BytesToStringLossy, BytesToStringLossyEv, "core_bytes_to_string_lossy", fc_bytes_to_string_lossy);

fn fc_bytes_from_string(args: &[Value]) -> Option<Value> {
    let s = fast_get::<ArcStr>(args, 0)?;
    Some(Value::Bytes(PBytes::new(Bytes::copy_from_slice(s.as_bytes()))))
}

crate::fast_builtin!(pub(crate) BytesFromString, BytesFromStringEv, "core_bytes_from_string", fc_bytes_from_string);

/// Each run of bytes in `args`, in order; `None` where an argument holds
/// anything else.
fn each_piece<'a>(args: &'a [Value], f: &mut impl FnMut(&'a PBytes)) -> Option<()> {
    for v in args {
        match v {
            Value::Bytes(b) => f(b),
            Value::Array(a) => {
                for elem in a.iter() {
                    match elem {
                        Value::Bytes(b) => f(b),
                        _ => return None,
                    }
                }
            }
            // chunks in key order: a map keyed by arrival takes each chunk
            // in O(log n), where appending to a buffer copies it
            Value::Map(m) => {
                for (_, elem) in m.into_iter() {
                    match elem {
                        Value::Bytes(b) => f(b),
                        _ => return None,
                    }
                }
            }
            _ => return None,
        }
    }
    Some(())
}

/// One piece joined to nothing is that piece, shared: nothing is copied.
fn fc_bytes_concat(args: &[Value]) -> Option<Value> {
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

crate::fast_builtin!(pub(crate) BytesConcat, BytesConcatEv, "core_bytes_concat", fc_bytes_concat);

fn fc_bytes_to_array(args: &[Value]) -> Option<Value> {
    let b = fast_get::<Bytes>(args, 0)?;
    Some(Value::Array(ValArray::from_iter_exact(b.iter().map(|byte| Value::U8(*byte)))))
}

crate::fast_builtin!(pub(crate) BytesToArray, BytesToArrayEv, "core_bytes_to_array", fc_bytes_to_array);

fn fc_bytes_from_array(args: &[Value]) -> Option<Value> {
    let arr = match &args[0] {
        Value::Array(a) => a,
        _ => return None,
    };
    let mut buf = BytesMut::with_capacity(arr.len());
    for v in arr.iter() {
        match v {
            Value::U8(b) => buf.put_u8(*b),
            _ => return None,
        }
    }
    Some(Value::Bytes(PBytes::new(buf.freeze())))
}

crate::fast_builtin!(pub(crate) BytesFromArray, BytesFromArrayEv, "core_bytes_from_array", fc_bytes_from_array);

fn fc_bytes_len(args: &[Value]) -> Option<Value> {
    let b = fast_get::<Bytes>(args, 0)?;
    Some(Value::U64(b.len() as u64))
}

crate::fast_builtin!(pub(crate) BytesLen, BytesLenEv, "core_bytes_len", fc_bytes_len);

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

fn fc_encode(args: &[Value]) -> Option<Value> {
    let Value::Array(arr) = &args[0] else { return None };
    let mut buf = BytesMut::new();
    for v in arr.iter() {
        encode_spec(&mut buf, v)?;
    }
    Some(Value::Bytes(PBytes::new(buf.freeze())))
}

crate::fast_builtin!(pub(crate) BufferEncode, EncodeEv, "core_buffer_encode", fc_encode);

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
    fn len<R: Rt>(
        &self,
        ctx: &ExecCtx<'_, R>,
        r: &Value,
    ) -> Result<Option<usize>, Value> {
        let Some(target) = ctx.write_target(reference(r)?) else { return Ok(None) };
        let written =
            self.written.iter().rev().find(|(_, t, _)| t.as_ref() == Some(&target));
        let v = match written {
            Some((_, _, v)) => Some(v.clone()),
            None => match &target {
                WriteTarget::Bind(b) => ctx.rt.store_value(b),
                WriteTarget::Place(root, path) => {
                    // CR claude for claude: [bug/low] This reads a length place outside
                    // `coretraits::with_hooks`, which `read_path` requires for a map
                    // step: a length given as `&m{K(11)}`, where `K` is an abstract
                    // type whose `Ord` makes K(11) and K(1) one key, is not found, the
                    // miss is taken as a length that has not arrived, and the decode
                    // stays bottom, while `m{K(11)}` and `*len` both read 3. Every
                    // other caller of read_path and write_path lends the hooks. Take
                    // the context mutably and read under with_hooks; report a place
                    // that does not exist as a DecodeError. probe:
                    // design/review-2026-11-16/repro/x-refs-decode-length-place-no-hooks.gx
                    // (x-refs-06)
                    ctx.rt.store_value(root).and_then(|rv| read_path(&rv, path).ok())
                }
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
    fn put<R: Rt>(
        &mut self,
        ctx: &ExecCtx<'_, R>,
        r: &Value,
        v: Value,
    ) -> Result<(), Value> {
        let r = reference(r)?;
        self.written.push((r, ctx.write_target(r), v));
        Ok(())
    }

    fn fixed<const N: usize, R: Rt>(
        &mut self,
        ctx: &ExecCtx<'_, R>,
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
    fn element<R: Rt>(
        &mut self,
        ctx: &ExecCtx<'_, R>,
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

impl<R: Rt> EvalCached<R> for DecodeEv {
    const EFFECT: Effect = Effect::Io(None);
    const NAME: &str = "core_buffer_decode";

    fn eval(&mut self, ctx: &mut ExecCtx<'_, R>, from: &CachedVals) -> Option<Value> {
        decode(ctx, from, true)
    }

    fn quiet(&mut self, ctx: &mut ExecCtx<'_, R>, from: &CachedVals) -> Option<Value> {
        decode(ctx, from, false)
    }
}

/// Decode `from`'s buffer by its spec, and when `commit`, write what the
/// whole spec decoded to its references.
fn decode<R: Rt>(
    ctx: &mut ExecCtx<'_, R>,
    from: &CachedVals,
    commit: bool,
) -> Option<Value> {
    let buf = from.get::<Bytes>(0)?;
    let Value::Array(spec) = from.value(1)? else { return None };
    let mut d = Decoder { buf: &buf, pos: 0, written: Default::default() };
    for elem in spec.iter() {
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
        let Some(Value::Bytes(lone)) = fc_bytes_concat(&args) else { panic!() };
        assert_eq!(lone.as_ptr(), held.as_ptr());
        let args = [piece, Value::Array(ValArray::from_iter([bytes(b"de"), bytes(b"")]))];
        let Some(Value::Bytes(joined)) = fc_bytes_concat(&args) else { panic!() };
        assert_eq!(&joined[..], b"abcde");
        let Some(Value::Bytes(none)) = fc_bytes_concat(&[bytes(b"")]) else { panic!() };
        assert!(none.is_empty());
        assert!(fc_bytes_concat(&[Value::I64(1)]).is_none());
    }
}
