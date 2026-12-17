use super::{
    super::{
        abi::{STALE, TAINT},
        call::test_rig::{EmitNode, emit_test_fn},
    },
    *,
};
use crate::tval::value_words;
use arcstr::literal;
use graphix_types::{Gc, GcSlice};
use netidx_value::Value;
use std::mem::ManuallyDrop;

#[test]
fn qop_bool_error_clears_payload() -> Result<()> {
    let bool_typ = Type::Primitive(Typ::Bool.into());
    let err_typ = Type::Error(Gc::new(Type::Any));
    let union_typ = Type::Set(GcSlice::from_iter([bool_typ.clone(), err_typ]));
    let emitted = emit_test_fn(
        &[types::I64, types::I64],
        &[types::I64, types::I8],
        |cx, params| {
            let disc = params[0];
            let payload = params[1];
            let inner = EmitNode::new(union_typ.clone(), move |_| {
                Ok(CompiledExpr::new(disc, payload))
            });
            let site = cx.b.ins().iconst(types::I64, 0);
            let out = emit_qop_node(
                cx,
                &inner,
                &bool_typ,
                QopSink::Log { site, unhandled: false },
            )?;
            Ok(Some(vec![out.disc, out.payload]))
        },
    )?;
    let (_module, ptr) = emitted.compile_jit()?;
    let f: extern "C" fn(i64, i64) -> (i64, u8) = unsafe { std::mem::transmute(ptr) };

    // Allocate a real Value::Error whose Arc pointer has a low byte outside {0, 1}.
    let mut keep = Vec::new();
    let err = loop {
        let v = Value::error(literal!("err"));
        let w = value_words(&v);
        if (w[1] & 0xff) > 1 {
            break v;
        }
        keep.push(v);
    };
    let err = ManuallyDrop::new(err);
    let [ed, ep] = value_words(&err);
    let (out_d, out_b) = f((ed as i64) | STALE, ep as i64);
    assert_eq!(out_b, 0, "error path must produce valid bool 0, got 0x{out_b:02x}");
    assert_ne!(out_d & TAINT, 0);
    assert_ne!(out_d & STALE, 0);

    let (td, tb) = f(value_disc::BOOL, 1);
    assert_eq!(tb, 1);
    assert_eq!(td, value_disc::BOOL);
    let (fd, fb) = f(value_disc::BOOL, 0);
    assert_eq!(fb, 0);
    assert_eq!(fd, value_disc::BOOL);
    Ok(())
}
