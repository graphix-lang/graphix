use crate::fusion::{emit::pack_value_to_u64, kernel_abi::PrimType};
use netidx_value::Value;

fn unpack_u64_to_value(bits: u64, prim: PrimType) -> Value {
    match prim {
        PrimType::I8 => Value::I8(bits as i8),
        PrimType::I16 => Value::I16(bits as i16),
        PrimType::I32 => Value::I32(bits as i32),
        PrimType::I64 => Value::I64(bits as i64),
        PrimType::U8 => Value::U8(bits as u8),
        PrimType::U16 => Value::U16(bits as u16),
        PrimType::U32 => Value::U32(bits as u32),
        PrimType::U64 => Value::U64(bits),
        PrimType::F32 => Value::F32(f32::from_bits(bits as u32)),
        PrimType::F64 => Value::F64(f64::from_bits(bits)),
        PrimType::Bool => Value::Bool(bits != 0),
    }
}

#[test]
fn value_boundary_bits_round_trip() {
    let cases: &[(Value, PrimType)] = &[
        (Value::I64(42), PrimType::I64),
        (Value::I64(i64::MIN), PrimType::I64),
        (Value::F64(3.14), PrimType::F64),
        (Value::F32(2.5), PrimType::F32),
        (Value::Bool(true), PrimType::Bool),
        (Value::Bool(false), PrimType::Bool),
        (Value::U32(7), PrimType::U32),
        (Value::U64(u64::MAX), PrimType::U64),
        (Value::I8(-1), PrimType::I8),
    ];
    for (v, p) in cases {
        let bits = pack_value_to_u64(v, *p).expect("matching prim");
        assert_eq!(unpack_u64_to_value(bits, *p), *v);
    }
}

#[test]
fn varints_fill_no_scalar_slot() {
    let cases: &[(Value, PrimType)] = &[
        (Value::Z32(-3), PrimType::I32),
        (Value::V32(3), PrimType::U32),
        (Value::Z64(-3), PrimType::I64),
        (Value::V64(3), PrimType::U64),
    ];
    for (v, p) in cases {
        assert_eq!(pack_value_to_u64(v, *p), None, "{v:?} packed as {p:?}");
    }
}
