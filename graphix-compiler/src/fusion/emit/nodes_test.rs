use super::{
    super::{
        abi::bind_local,
        call::test_rig::{EmitNode, emit_test_fn},
    },
    *,
};
use crate::typ::MapType;
use arcstr::literal;
use cranelift_codegen::ir::MemFlagsData;
use graphix_types::TypArc;

#[test]
fn read_local_as_value_to_bool_zeros_non_bool_payload() -> Result<()> {
    let emitted =
        emit_test_fn(&[types::I64, types::I64, types::I64], &[], |cx, params| {
            bind_local(cx, literal!("v"), params[0], params[1], LocalKind::Value, None);
            let idx = cx.env.locals.len() - 1;
            let (cv, kind) =
                read_local_as(cx, idx, Some(LocalKind::Scalar(PrimType::Bool)))?;
            assert_eq!(kind, LocalKind::Scalar(PrimType::Bool));
            cx.b.ins().store(MemFlagsData::trusted(), cv.disc, params[2], 0);
            cx.b.ins().store(MemFlagsData::trusted(), cv.payload, params[2], 8);
            Ok(Some(vec![]))
        })?;
    let (_module, ptr) = emitted.compile_jit()?;
    #[repr(C)]
    struct Out {
        disc: i64,
        payload: u8,
    }
    let f: extern "C" fn(i64, i64, *mut Out) = unsafe { std::mem::transmute(ptr) };
    let call = |d: i64, p: i64| {
        let mut out = Out { disc: 0, payload: 0xff };
        f(d, p, &mut out);
        (out.disc, out.payload)
    };

    let (ed, eb) = call(value_disc::ERROR | TAINT, 0x1234_5678_9abc_0024u64 as i64);
    assert_eq!(eb, 0, "non-bool value local must narrow to 0, got 0x{eb:02x}");
    assert_eq!(ed, value_disc::BOOL | TAINT);

    let (td, tb) = call(value_disc::BOOL, 1);
    assert_eq!(tb, 1);
    assert_eq!(td, value_disc::BOOL);
    let (fd, fb) = call(value_disc::BOOL, 0);
    assert_eq!(fb, 0);
    assert_eq!(fd, value_disc::BOOL);
    Ok(())
}

#[test]
fn map_new_and_ref_strip_stale_and_skip_when_tainted() -> Result<()> {
    let key_typ = Type::Error(TypArc::new(Type::Any));
    let val_typ = Type::Primitive(Typ::I64.into());
    let map_typ =
        Type::Map(TypArc::new(MapType { key: key_typ.clone(), value: val_typ.clone() }));

    let map_new_ir = emit_test_fn(
        &[types::I64, types::I64, types::I64, types::I64, types::I64],
        &[],
        |cx, p| {
            let (kd, kp, vd, vp) = (p[0], p[1], p[2], p[3]);
            let k =
                EmitNode::new(key_typ.clone(), move |_| Ok(CompiledExpr::new(kd, kp)));
            let v =
                EmitNode::new(val_typ.clone(), move |_| Ok(CompiledExpr::new(vd, vp)));
            let out = emit_map_new_node(cx, &[k, v], &map_typ)?;
            cx.b.ins().store(MemFlagsData::trusted(), out.disc, p[4], 0);
            cx.b.ins().store(MemFlagsData::trusted(), out.payload, p[4], 8);
            Ok(Some(vec![]))
        },
    )?;
    let new_calls = map_new_ir.helper_calls();
    assert!(
        new_calls.contains(&"graphix_value_buf_drop"),
        "tainted map literal must drop buf instead of finalizing, calls: {new_calls:?}"
    );
    assert!(
        new_calls.contains(&"graphix_map_finalize"),
        "live map literal must call graphix_map_finalize, calls: {new_calls:?}"
    );

    let map_ref_ir = emit_test_fn(
        &[types::I64, types::I64, types::I64, types::I64, types::I64],
        &[],
        |cx, p| {
            let (md, mp, kd, kp) = (p[0], p[1], p[2], p[3]);
            let m =
                EmitNode::new(map_typ.clone(), move |_| Ok(CompiledExpr::new(md, mp)));
            let k =
                EmitNode::new(key_typ.clone(), move |_| Ok(CompiledExpr::new(kd, kp)));
            let out = emit_map_ref_node(cx, &m, &k)?;
            cx.b.ins().store(MemFlagsData::trusted(), out.disc, p[4], 0);
            cx.b.ins().store(MemFlagsData::trusted(), out.payload, p[4], 8);
            Ok(Some(vec![]))
        },
    )?;
    // A tainted operand skips `graphix_map_ref` and must have >1 block.
    assert!(
        map_ref_ir.func.layout.blocks().count() > 1,
        "emit_map_ref_node must branch around graphix_map_ref when tainted"
    );
    let (_m1, new_ptr) = map_new_ir.compile_jit()?;
    let new_fn: extern "C" fn(i64, i64, i64, i64, *mut [i64; 2]) =
        unsafe { std::mem::transmute(new_ptr) };
    let mut new_out = [0i64; 2];
    new_fn(value_disc::NULL | TAINT, 0, value_disc::I64, 1, &mut new_out);
    let [nd, _np] = new_out;
    assert_eq!(nd & TAINT, TAINT);
    assert_eq!(nd & FIRE_TEST, 0, "fired tainted map literal must be FRESH_BOTTOM");

    let (_m2, ref_ptr) = map_ref_ir.compile_jit()?;
    let ref_fn: extern "C" fn(i64, i64, i64, i64, *mut [i64; 2]) =
        unsafe { std::mem::transmute(ref_ptr) };
    let mut ref_out = [0i64; 2];
    ref_fn(value_disc::NULL | TAINT, 0, value_disc::NULL | TAINT, 0, &mut ref_out);
    let [rd, _rp] = ref_out;
    assert_eq!(rd & TAINT, TAINT);
    assert_eq!(rd & FIRE_TEST, 0, "fired tainted map ref must be FRESH_BOTTOM");
    Ok(())
}

#[test]
fn emit_never_emits_args_before_valarray_empty() -> Result<()> {
    let emitted = emit_test_fn(&[], &[types::I64, types::I64], |cx, _| {
        let arg = EmitNode::new(Type::Primitive(Typ::I64.into()), |cx| {
            let _ = cx.call_helper("graphix_arcstr_empty", &[])?;
            let d = cx.b.ins().iconst(types::I64, value_disc::I64);
            let p = cx.b.ins().iconst(types::I64, 0);
            Ok(CompiledExpr::new(d, p))
        });
        let out = emit_never(cx, &[arg], AbiKind::Array)?;
        Ok(Some(vec![out.disc, out.payload]))
    })?;
    let calls = emitted.helper_calls();
    let arg_pos = calls
        .iter()
        .position(|&c| c == "graphix_arcstr_empty")
        .expect("arg helper emitted");
    let empty_pos = calls
        .iter()
        .position(|&c| c == "graphix_valarray_empty")
        .expect("valarray_empty emitted");
    assert!(
        arg_pos < empty_pos,
        "emit_never must evaluate args before allocating EMPTY_ARR, got calls: {calls:?}"
    );
    Ok(())
}

#[test]
fn node_composite_source_classifies_normalized_and_fallback_string_ref_as_owned()
-> Result<()> {
    use crate::node::genn;
    use graphix_types::TypSlice;

    let mut state = crate::rt::GXRt::new_state()?;
    let id = BindId::new();
    let top = ExprId::new();
    let collapsed_str = Type::Set(TypSlice::from_iter([
        Type::Bottom,
        Type::Primitive(Typ::String.into()),
    ]));
    let str_ref = genn::reference(&mut state.cx, id, collapsed_str, top);
    let fallback_ref = genn::reference(&mut state.cx, id, Type::Any, top);
    let arr_ref = genn::reference(
        &mut state.cx,
        BindId::new(),
        Type::Array(TypArc::new(Type::Primitive(Typ::I64.into()))),
        top,
    );
    emit_test_fn(&[types::I64, types::I64], &[], |cx, params| {
        bind_local(cx, literal!("s"), params[0], params[1], LocalKind::String, Some(id));
        assert_eq!(node_composite_source(cx, &str_ref), CompositeSource::Owned);
        assert_eq!(node_composite_source(cx, &fallback_ref), CompositeSource::Owned);
        assert_eq!(node_composite_source(cx, &arr_ref), CompositeSource::Borrowed);
        Ok(Some(Vec::new()))
    })?;
    Ok(())
}
