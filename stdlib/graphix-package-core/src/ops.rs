use crate::{CachedArgs, CachedVals, EvalCached, ImageState, fast_eval, spread};
use arcstr::{ArcStr, literal};
use compact_str::format_compact;
use graphix_compiler::{
    CompileCtx, ExecCtx, Node, Scope,
    effects::Effect,
    env::Env,
    expr::ExprId,
    image::ImageBuf,
    node::{coretraits, list},
    typ::{FnType, Type},
};
use graphix_derive::builtin;
use netidx::subscriber::Value;
use netidx_core::pack::{Pack, PackError, decode_varint, encode_varint};
use netidx_value::ValArray;
use poolshark::local::LPooled;
use std::cmp::Ordering;

#[builtin]
pub(crate) fn core_is_err(e: &Value) -> bool {
    matches!(e, Value::Error(_))
}

#[builtin]
pub(crate) fn core_error(e: &Value) -> Value {
    Value::Error(e.clone().into())
}

fn fc_all(args: &[Value]) -> Option<Value> {
    let [a, args @ ..] = args else { return None };
    args.iter().all(|v| v == a).then(|| a.clone())
}

/// `all`: its first argument when every argument equals it, references
/// compared by what they name, as `==` compares them.
#[derive(Debug, Default)]
pub(crate) struct AllEv {
    /// per-argument types, when any argument may hold references
    refs: Option<Box<[Type]>>,
}

impl AllEv {
    fn ref_types(env: &Env, from: &[Node]) -> Option<Box<[Type]>> {
        from.iter()
            .any(|n| n.typ().compares_refs(env))
            .then(|| from.iter().map(|n| n.typ().clone()).collect())
    }
}

impl ImageState for AllEv {
    fn image_encode(&self, buf: &mut ImageBuf) -> Result<(), PackError> {
        match &self.refs {
            None => false.encode(buf),
            Some(ts) => {
                true.encode(buf)?;
                encode_varint(ts.len() as u64, buf);
                for t in ts {
                    t.encode(buf)?;
                }
                Ok(())
            }
        }
    }

    fn image_decode(_ctx: &mut ExecCtx<'_>, buf: &mut &[u8]) -> Result<Self, PackError> {
        let refs = match bool::decode(buf)? {
            false => None,
            true => {
                let n = decode_varint(buf)? as usize;
                if n > netidx_core::pack::MAX_VEC {
                    return Err(PackError::TooBig);
                }
                let mut ts = Vec::with_capacity(n);
                for _ in 0..n {
                    ts.push(Type::decode(buf)?);
                }
                Some(ts.into_boxed_slice())
            }
        };
        Ok(Self { refs })
    }
}

impl EvalCached for AllEv {
    const EFFECT: Effect =
        Effect::Stateless(Some(graphix_compiler::FastCall::Plain(fc_all)));
    const NAME: &str = crate::sig::core_all::NAME;
    const EQ_ARG: Option<usize> = Some(crate::sig::core_all::index::a);

    fn init(
        ctx: &mut CompileCtx,
        _typ: &FnType,
        _resolved: Option<&FnType>,
        _scope: &Scope,
        from: &[Node],
        _top_id: ExprId,
    ) -> Self {
        Self { refs: Self::ref_types(&ctx.env, from) }
    }

    fn eval(&mut self, ctx: &mut ExecCtx<'_>, from: &CachedVals) -> Option<Value> {
        use crate::sig::core_all::index as a;
        let Some(typs) = &self.refs else { return fast_eval(ctx, fc_all, from) };
        let hd = from.value(a::a)?;
        let hd_t = typs.get(a::a)?;
        let named = ctx.ref_targets(hd_t, hd);
        for (t, v) in typs.iter().zip(from.values()).skip(a::args) {
            let v = ctx.ref_targets(t, v?);
            if !coretraits::with_value_hooks(ctx, || v == named) {
                return None;
            }
        }
        Some(hd.clone())
    }
}

pub(crate) type All = CachedArgs<AllEv>;

/// The least (`keep` = Less) or greatest of `a` and `args`, each compared
/// as a whole value, as `fn(a: 'a, @args: 'a) -> 'a` promises.
fn extremum<'a>(a: &'a Value, args: &'a [Value], keep: Ordering) -> Value {
    let mut res = a;
    for v in args {
        if v.partial_cmp(res) == Some(keep) {
            res = v
        }
    }
    res.clone()
}

#[builtin(ordered(a..=args))]
pub(crate) fn core_min(a: &Value, args: &[Value]) -> Value {
    extremum(a, args, Ordering::Less)
}

#[builtin(ordered(a..=args))]
pub(crate) fn core_max(a: &Value, args: &[Value]) -> Value {
    extremum(a, args, Ordering::Greater)
}

#[builtin]
pub(crate) fn core_and(args: &[Value]) -> bool {
    args.iter().all(|v| *v == Value::Bool(true))
}

#[builtin]
pub(crate) fn core_or(args: &[Value]) -> bool {
    args.iter().any(|v| *v == Value::Bool(true))
}

macro_rules! int_binop {
    ($l:expr, $r:expr, $op:tt) => {
        match ($l, $r) {
            (Value::U8(l), Value::U8(r)) => Some(Value::U8(l $op r)),
            (Value::I8(l), Value::I8(r)) => Some(Value::I8(l $op r)),
            (Value::U16(l), Value::U16(r)) => Some(Value::U16(l $op r)),
            (Value::I16(l), Value::I16(r)) => Some(Value::I16(l $op r)),
            (Value::U32(l), Value::U32(r)) => Some(Value::U32(l $op r)),
            (Value::V32(l), Value::V32(r)) => Some(Value::V32(l $op r)),
            (Value::I32(l), Value::I32(r)) => Some(Value::I32(l $op r)),
            (Value::Z32(l), Value::Z32(r)) => Some(Value::Z32(l $op r)),
            (Value::U64(l), Value::U64(r)) => Some(Value::U64(l $op r)),
            (Value::V64(l), Value::V64(r)) => Some(Value::V64(l $op r)),
            (Value::I64(l), Value::I64(r)) => Some(Value::I64(l $op r)),
            (Value::Z64(l), Value::Z64(r)) => Some(Value::Z64(l $op r)),
            _ => None,
        }
    };
}

macro_rules! int_shift {
    ($l:expr, $r:expr, $method:ident) => {
        match ($l, $r) {
            (Value::U8(l), Value::U8(r)) => Some(Value::U8(l.$method(*r as u32))),
            (Value::I8(l), Value::I8(r)) => Some(Value::I8(l.$method(*r as u32))),
            (Value::U16(l), Value::U16(r)) => Some(Value::U16(l.$method(*r as u32))),
            (Value::I16(l), Value::I16(r)) => Some(Value::I16(l.$method(*r as u32))),
            (Value::U32(l), Value::U32(r)) => Some(Value::U32(l.$method(*r as u32))),
            (Value::V32(l), Value::V32(r)) => Some(Value::V32(l.$method(*r as u32))),
            (Value::I32(l), Value::I32(r)) => Some(Value::I32(l.$method(*r as u32))),
            (Value::Z32(l), Value::Z32(r)) => Some(Value::Z32(l.$method(*r as u32))),
            (Value::U64(l), Value::U64(r)) => Some(Value::U64(l.$method(*r as u32))),
            (Value::V64(l), Value::V64(r)) => Some(Value::V64(l.$method(*r as u32))),
            (Value::I64(l), Value::I64(r)) => Some(Value::I64(l.$method(*r as u32))),
            (Value::Z64(l), Value::Z64(r)) => Some(Value::Z64(l.$method(*r as u32))),
            _ => None,
        }
    };
}

#[builtin]
pub(crate) fn core_bit_and(a: &Value, b: &Value) -> Option<Value> {
    int_binop!(a, b, &)
}

#[builtin]
pub(crate) fn core_bit_or(a: &Value, b: &Value) -> Option<Value> {
    int_binop!(a, b, |)
}

#[builtin]
pub(crate) fn core_bit_xor(a: &Value, b: &Value) -> Option<Value> {
    int_binop!(a, b, ^)
}

#[builtin]
pub(crate) fn core_shl(a: &Value, b: &Value) -> Option<Value> {
    int_shift!(a, b, wrapping_shl)
}

#[builtin]
pub(crate) fn core_shr(a: &Value, b: &Value) -> Option<Value> {
    int_shift!(a, b, wrapping_shr)
}

#[builtin]
pub(crate) fn core_bit_not(a: &Value) -> Option<Value> {
    match a {
        Value::U8(v) => Some(Value::U8(!v)),
        Value::I8(v) => Some(Value::I8(!v)),
        Value::U16(v) => Some(Value::U16(!v)),
        Value::I16(v) => Some(Value::I16(!v)),
        Value::U32(v) => Some(Value::U32(!v)),
        Value::V32(v) => Some(Value::V32(!v)),
        Value::I32(v) => Some(Value::I32(!v)),
        Value::Z32(v) => Some(Value::Z32(!v)),
        Value::U64(v) => Some(Value::U64(!v)),
        Value::V64(v) => Some(Value::V64(!v)),
        Value::I64(v) => Some(Value::I64(!v)),
        Value::Z64(v) => Some(Value::Z64(!v)),
        _ => None,
    }
}

#[derive(Debug, netidx_derive::IntoValue)]
#[value(shape = "graphix_compiler::rep::GraphixShape")]
pub(crate) enum MeanError {
    MeanError(ArcStr),
}

#[builtin]
pub(crate) fn core_mean(v: &Value, args: &[Value]) -> Result<f64, MeanError> {
    let mut total = 0.;
    let mut samples = 0;
    for v in spread(std::slice::from_ref(v)).chain(spread(args)) {
        total += v.clone().cast_to::<f64>().map_err(|e| {
            MeanError::MeanError(format_compact!("{e:#}").as_str().into())
        })?;
        samples += 1;
    }
    match samples {
        0 => Err(MeanError::MeanError(literal!("mean requires at least one argument"))),
        n => Ok(total / n as f64),
    }
}

/// `array::len` — registered here (the array package binds the name)
/// because core's `Collection` implementation for `Array` needs it.
#[builtin]
pub(crate) fn core_array_len(a: &Value) -> Option<Value> {
    match a {
        Value::Array(a) => Some(Value::I64(a.len() as i64)),
        _ => None,
    }
}

/// `list::len` — registered here because core's `Collection`
/// implementation for `List` needs it; the list package binds the name.
#[builtin]
pub(crate) fn core_list_len(l: &Value) -> Option<Value> {
    Some(Value::I64(list::len(l)? as i64))
}

/// `map::len` — registered here for the `Collection` implementation
/// for `Map`; the map package binds the name.
#[builtin]
pub(crate) fn core_map_len(m: &Value) -> Option<Value> {
    match m {
        Value::Map(m) => Some(Value::I64(m.len() as i64)),
        _ => None,
    }
}

/// `list::cons`, in core because the default `Collection::to_array` builds
/// its array through a list; the list package binds the name.
#[builtin]
pub(crate) fn core_list_cons(x: &Value, l: &Value) -> Value {
    list::cons(x.clone(), l.clone())
}

/// `list::to_array`, in core for `Collection::to_array` over `List`.
#[builtin]
pub(crate) fn core_list_to_array(l: &Value) -> Option<Value> {
    list::to_array(l).map(Value::Array)
}

/// `list::to_array_rev`: the list's elements as an array in REVERSE
/// order, in one walk, the finish for a front-to-back accumulator that
/// consed as it went. In core for the default `Collection::to_array`.
#[builtin]
pub(crate) fn core_list_to_array_rev(l: &Value) -> Option<Value> {
    if !list::is_list(l) {
        return None;
    }
    let mut buf: LPooled<Vec<Value>> = list::heads(l).cloned().collect();
    Some(Value::Array(ValArray::from_iter_exact(buf.drain(..).rev())))
}

/// A map's values in key order, `Collection::to_array` over `Map`; the map
/// package binds the name as `map::values`.
#[builtin]
pub(crate) fn core_map_values(m: &netidx_value::Map) -> ValArray {
    let mut values: LPooled<Vec<Value>> = m.into_iter().map(|(_, v)| v.clone()).collect();
    ValArray::from_iter_exact(values.drain(..))
}
