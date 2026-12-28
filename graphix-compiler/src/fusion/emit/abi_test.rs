use super::{
    super::call::test_rig::{EmittedTestFn, emit_test_fn},
    CAUGHT_UP, QUIET, TAGS, const_stale_gate, propagate_flags, value_disc,
};
use crate::{
    fusion::kernel_abi,
    tval::{Tag, value_words},
};
use anyhow::Result;
use cranelift_codegen::ir::{InstBuilder, types};
use netidx_value::{ValArray, Value};

fn join_of(n: usize) -> Result<EmittedTestFn> {
    let params: Vec<_> = (0..n).map(|_| types::I64).collect();
    emit_test_fn(&params, &[types::I64], |cx, operands| {
        let base = cx.b.ins().iconst(types::I64, value_disc::BOOL);
        Ok(Some(vec![propagate_flags(cx.b, base, operands)]))
    })
}

#[test]
fn a_kernel_joins_tags_as_the_node_walk_does() -> Result<()> {
    let tags: Vec<Tag> = (0..=u8::MAX).filter_map(Tag::from_bits).collect();
    let disc = |t: Tag| value_disc::I64 | ((t.bits() as i64) << 56);
    let joined = |t: Tag| value_disc::BOOL | ((t.bits() as i64) << 56);
    let (_one, one) = join_of(1)?.compile_jit()?;
    let (_two, two) = join_of(2)?.compile_jit()?;
    let (_three, three) = join_of(3)?.compile_jit()?;
    let one: extern "C" fn(i64) -> i64 = unsafe { std::mem::transmute(one) };
    let two: extern "C" fn(i64, i64) -> i64 = unsafe { std::mem::transmute(two) };
    let three: extern "C" fn(i64, i64, i64) -> i64 =
        unsafe { std::mem::transmute(three) };
    for &a in &tags {
        assert_eq!(one(disc(a)), joined(a), "{a:?}");
        for &b in &tags {
            assert_eq!(two(disc(a), disc(b)), joined(a.join(b)), "{a:?} {b:?}");
            for &c in &tags {
                assert_eq!(
                    three(disc(a), disc(b), disc(c)),
                    joined(a.join(b).join(c)),
                    "{a:?} {b:?} {c:?}"
                );
            }
        }
    }
    Ok(())
}

/// The join is on every operator of every native loop.
#[test]
fn an_operand_costs_a_join_one_or_and_one_and() -> Result<()> {
    let insts = |n: usize| -> Result<usize> {
        let func = join_of(n)?.func;
        Ok(func.layout.blocks().map(|b| func.layout.block_insts(b).count()).sum())
    };
    assert_eq!(insts(3)? - insts(2)?, 2);
    assert_eq!(insts(4)? - insts(2)?, 4);
    Ok(())
}

#[test]
fn a_constant_fires_only_where_it_is_born() -> Result<()> {
    let emitted = emit_test_fn(&[types::I64, types::I64], &[types::I64], |cx, flags| {
        let disc = cx.b.ins().iconst(types::I64, value_disc::I64);
        Ok(Some(vec![const_stale_gate(cx.b, flags[0], flags[1], disc)]))
    })?;
    let (_module, ptr) = emitted.compile_jit()?;
    let f: extern "C" fn(i64, i64) -> i64 = unsafe { std::mem::transmute(ptr) };
    let (born_bit, cu_bit) = (kernel_abi::CTX_BORN, kernel_abi::CTX_CAUGHT_UP_BIRTH);
    for (born, caught_up_birth, firing) in [
        (0, 0, QUIET),
        (0, cu_bit, QUIET),
        (born_bit, 0, 0),
        (born_bit, cu_bit, CAUGHT_UP),
    ] {
        assert_eq!(f(born, caught_up_birth) & TAGS, firing, "{born} {caught_up_birth}");
        assert_eq!(f(born, caught_up_birth) & !TAGS, value_disc::I64);
    }
    Ok(())
}

#[test]
fn value_disc_matches_value_layout() {
    let cases = [
        (Value::U8(0), value_disc::U8),
        (Value::I8(0), value_disc::I8),
        (Value::U16(0), value_disc::U16),
        (Value::I16(0), value_disc::I16),
        (Value::U32(0), value_disc::U32),
        (Value::I32(0), value_disc::I32),
        (Value::U64(0), value_disc::U64),
        (Value::I64(0), value_disc::I64),
        (Value::F32(0.), value_disc::F32),
        (Value::F64(0.), value_disc::F64),
        (Value::Bool(false), value_disc::BOOL),
        (Value::Null, value_disc::NULL),
        (Value::String(arcstr::ArcStr::new()), value_disc::STRING),
        (Value::error(arcstr::ArcStr::new()), value_disc::ERROR),
        (Value::Array(ValArray::from([])), value_disc::ARRAY),
    ];
    for (v, disc) in cases {
        assert_eq!(value_words(&v)[0], disc as u64, "{v:?}");
    }
}
