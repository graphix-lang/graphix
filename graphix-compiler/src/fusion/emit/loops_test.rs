use super::{
    super::call::test_rig::{EmitNode, emit_test_fn},
    *,
};
use crate::node::Constant;
use graphix_types::{SourcePosition, TypArc};
use netidx_value::{Typ, Value};
use triomphe::Arc;

#[test]
fn emit_fold_kind_rejects_bottom_init() -> Result<()> {
    let elem_typ = Type::Primitive(Typ::I64.into());
    let arr_typ = Type::Array(TypArc::new(elem_typ.clone()));
    let spec = Arc::new(Expr::new(
        crate::expr::ExprKind::Constant(Value::Null),
        SourcePosition::default(),
    ));
    let cases: &[(Type, Value)] = &[
        (Type::Primitive(Typ::F64.into()), Value::F64(1.0)),
        (Type::Primitive(Typ::Bool.into()), Value::Bool(true)),
        (Type::Primitive(Typ::I32.into()), Value::I32(1)),
        (Type::Primitive(Typ::String.into()), Value::String(literal!("x"))),
    ];
    for (acc_typ, body_val) in cases {
        let source = EmitNode::new(arr_typ.clone(), |cx| {
            let d = cx.b.ins().iconst(types::I64, super::super::abi::value_disc::ARRAY);
            let p = cx.call_helper("graphix_valarray_empty", &[])?[0];
            Ok(CompiledExpr::new(d, p))
        });
        let init = EmitNode::new(Type::Bottom, |cx| {
            let d = cx
                .b
                .ins()
                .iconst(types::I64, super::super::abi::value_disc::NULL | TAINT | STALE);
            let p = cx.b.ins().iconst(types::I64, 0);
            Ok(CompiledExpr::new(d, p))
        });
        let body = Constant::new(body_val.clone(), acc_typ.clone(), spec.clone());
        let acc = CallbackParam::bound(literal!("acc"), BindId::new());
        let elem = [CallbackParam::bound(literal!("x"), BindId::new())];
        let elem_typs = [elem_typ.clone()];
        emit_test_fn(&[], &[], |cx, _| {
            let fold = FoldParts {
                init: &init,
                body: &body,
                acc: &acc,
                elements: Elements { params: &elem, types: &elem_typs },
            };
            let got = emit_fold_kind(cx, &source, fold, acc_typ, Flavor::Array)?;
            assert!(
                got.is_none(),
                "emit_fold_kind must reject Bottom init for acc_typ {acc_typ}"
            );
            Ok(Some(Vec::new()))
        })?;
    }
    Ok(())
}

#[test]
fn emit_fold_kind_rejects_mismatched_init_slot() -> Result<()> {
    use graphix_types::TypSlice;

    let elem_typ = Type::Primitive(Typ::I64.into());
    let arr_typ = Type::Array(TypArc::new(elem_typ.clone()));
    let spec = Arc::new(Expr::new(
        crate::expr::ExprKind::Constant(Value::Null),
        SourcePosition::default(),
    ));
    let source = EmitNode::new(arr_typ, |cx| {
        let d = cx.b.ins().iconst(types::I64, super::super::abi::value_disc::ARRAY);
        let p = cx.call_helper("graphix_valarray_empty", &[])?[0];
        Ok(CompiledExpr::new(d, p))
    });
    let null_init =
        Constant::new(Value::Null, Type::Primitive(Typ::Null.into()), spec.clone());
    let str_typ = Type::Primitive(Typ::String.into());
    let str_body =
        Constant::new(Value::String(literal!("ok")), str_typ.clone(), spec.clone());
    let acc = CallbackParam::bound(literal!("acc"), BindId::new());
    let elem = [CallbackParam::bound(literal!("x"), BindId::new())];
    let elem_typs = [elem_typ.clone()];
    let val_tuple_union = Type::Set(TypSlice::from_iter([
        Type::Tuple(TypSlice::from_iter([Type::Bottom, elem_typ.clone()])),
        Type::Tuple(TypSlice::from_iter([elem_typ.clone(), Type::Bottom])),
    ]));
    let val_tuple_node = EmitNode::new(val_tuple_union, |cx| {
        let d =
            cx.b.ins()
                .iconst(types::I64, super::super::abi::value_disc::NULL | TAINT | STALE);
        let p = cx.b.ins().iconst(types::I64, 0);
        Ok(CompiledExpr::new(d, p))
    });
    emit_test_fn(&[], &[], |cx, _| {
        assert!(!node_fits_slot(cx, &null_init, LocalKind::String));
        assert!(!node_fits_slot(cx, &null_init, LocalKind::Composite));
        assert!(node_fits_slot(cx, &val_tuple_node, LocalKind::Composite));
        let fold = FoldParts {
            init: &null_init,
            body: &str_body,
            acc: &acc,
            elements: Elements { params: &elem, types: &elem_typs },
        };
        assert!(emit_fold_kind(cx, &source, fold, &str_typ, Flavor::Array)?.is_none());
        Ok(Some(Vec::new()))
    })?;
    Ok(())
}
