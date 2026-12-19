use super::*;
use crate::{BindId, reference::Lives, typ::TVar};
use arcstr::literal;
use netidx_value::ValArray;

#[test]
fn keep_typed_exposes_mutability_and_referent_type() {
    let env = Env::default();
    let lives = triomphe::Arc::new(Lives::default());
    let t_i64 = Type::Primitive(Typ::I64.into());
    let t_str = Type::Primitive(Typ::String.into());
    let t_union = Type::Set(TypSlice::from_iter([t_i64.clone(), t_str.clone()]));
    let mut_i64 = Type::ByRef(Mutability::Mut, TypArc::new(t_i64.clone()));
    let shared_i64 = Type::ByRef(Mutability::Shared, TypArc::new(t_i64.clone()));
    let mut_union = Type::ByRef(Mutability::Mut, TypArc::new(t_union.clone()));
    let shared_union = Type::ByRef(Mutability::Shared, TypArc::new(t_union.clone()));

    let k_mut_i64 = Lives::keep_typed(
        &lives,
        BindId::new(),
        None,
        Some((Mutability::Mut, t_i64.clone())),
    );
    let k_shared_i64 = Lives::keep_typed(
        &lives,
        BindId::new(),
        None,
        Some((Mutability::Shared, t_i64.clone())),
    );
    let k_mut_str = Lives::keep_typed(
        &lives,
        BindId::new(),
        None,
        Some((Mutability::Mut, t_str.clone())),
    );

    let v_mut_i64 = reference::reference(BindId::new(), Some(k_mut_i64));
    let v_shared_i64 = reference::reference(BindId::new(), Some(k_shared_i64));
    let v_mut_str = reference::reference(BindId::new(), Some(k_mut_str));
    let v_untyped = reference::reference(BindId::new(), None);

    assert_eq!(reference::ref_type(&v_mut_i64), Some((Mutability::Mut, &t_i64)));
    assert_eq!(reference::ref_type(&v_shared_i64), Some((Mutability::Shared, &t_i64)));
    assert_eq!(reference::ref_type(&v_untyped), None);

    // Exact &mut matches, &mut <: & covariance holds, & into &mut refused,
    // &mut invariance rejects widening &mut i64 -> &mut [i64, string].
    assert!(admits_type(&env, &mut_i64, &v_mut_i64, None));
    assert!(admits_type(&env, &shared_i64, &v_mut_i64, None));
    assert!(admits_type(&env, &shared_union, &v_mut_i64, None));
    assert!(!admits_type(&env, &mut_i64, &v_shared_i64, None));
    assert!(!admits_type(&env, &mut_i64, &v_mut_str, None));
    assert!(!admits_type(&env, &mut_union, &v_mut_i64, None));
    assert!(!admits_type(&env, &mut_i64, &v_untyped, None));
    assert!(!admits_type(&env, &shared_i64, &v_untyped, None));

    // Static narrowing `&i64` over a runtime `&mut i64` is rejected for `&mut i64`,
    // including when `&i64` appears alongside `&mut i64` in a union.
    assert!(!admits_type(&env, &mut_i64, &v_mut_i64, Some(&shared_i64)));
    let mixed_ref_union =
        Type::Set(TypSlice::from_iter([mut_i64.clone(), shared_i64.clone()]));
    assert!(!admits_type(&env, &mut_i64, &v_mut_i64, Some(&mixed_ref_union)));
    let nullable_mut = Type::Set(TypSlice::from_iter([
        mut_i64.clone(),
        Type::Primitive(Typ::Null.into()),
    ]));
    assert!(admits_type(&env, &mut_i64, &v_mut_i64, Some(&nullable_mut)));
    assert!(admits_type(&env, &mut_i64, &v_mut_i64, Some(&mut_i64)));
    assert!(admits_type(&env, &mut_i64, &v_mut_i64, Some(&Type::Any)));

    // Parameterized Rust-backed abstracts require a matching static source type.
    let rust_abs_val = &v_untyped;
    let rust_id = AbstractId::from_inner(match rust_abs_val {
        Value::Abstract(a) => a.id().as_u64_pair().1,
        _ => unreachable!(),
    });
    let param_i64 =
        Type::Abstract { id: rust_id, params: TypSlice::from_iter([t_i64.clone()]) };
    let param_str =
        Type::Abstract { id: rust_id, params: TypSlice::from_iter([t_str.clone()]) };
    assert!(!admits_type(&env, &param_i64, rust_abs_val, None));
    assert!(!admits_type(&env, &param_i64, rust_abs_val, Some(&Type::Any)));
    assert!(!admits_type(&env, &param_i64, rust_abs_val, Some(&param_str)));
    assert!(admits_type(&env, &param_i64, rust_abs_val, Some(&param_i64)));

    // Bottom, unbound TVar, Array<Bottom>, and Any.
    assert!(!admits_type(&env, &Type::Bottom, &Value::I64(1), None));
    crate::typ::bounds::scoped(|| {
        let unbound = Type::TVar(TVar::empty_named(literal!("a")));
        assert!(!admits_type(&env, &unbound, &Value::I64(1), None));
    });
    let arr_bot = Type::Array(TypArc::new(Type::Bottom));
    assert!(admits_type(
        &env,
        &arr_bot,
        &Value::Array(ValArray::from_iter_exact(std::iter::empty())),
        None
    ));
    assert!(!admits_type(
        &env,
        &arr_bot,
        &Value::Array(ValArray::from_iter_exact(
            [Value::String(literal!("boom"))].into_iter()
        )),
        None
    ));
    assert!(admits_type(&env, &Type::Any, &Value::String(literal!("ok")), None));
    assert!(admits_type(&env, &Type::Any, &v_mut_i64, None));
}
