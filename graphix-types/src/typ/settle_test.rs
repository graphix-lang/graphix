use super::*;
use crate::Gc;
use arcstr::literal;
use triomphe::Arc;

#[test]
fn settle_input_settles_and_marks_reached_cells() {
    let env = Env::default();
    let inner = TVar::empty_named(literal!("a1"));
    inner.set_level(Level::Top);
    let leaf = TVar::empty_named(literal!("a2"));
    leaf.set_level(Level::Top);
    inner.cell().write().lower.push(Type::Array(Gc::new(Type::TVar(leaf.clone()))));

    let top = TVar::empty_named(literal!("w"));
    top.set_level(Level::Top);
    top.cell().write().lower.push(Type::Array(Gc::new(Type::TVar(inner.clone()))));

    let t = Type::TVar(top.clone());
    settle_input(&env, &[(&t, true)]).unwrap();

    let Some(Type::Array(ref outer)) = top.binding() else {
        panic!("expected Array binding on top cell, got {:?}", top.binding());
    };
    let Type::TVar(c1) = &**outer else {
        panic!("expected TVar in Array binding, got {outer}");
    };
    let Some(Type::Array(ref nested)) = c1.binding() else {
        panic!("expected inner cell to be settled to Array, got {:?}", c1.binding());
    };
    let Type::TVar(c2) = &**nested else {
        panic!("expected nested TVar in Array binding, got {nested}");
    };
    assert!(c2.settled_bottom());
}

#[test]
fn witness_copies_generic_cells_leaving_scheme_open() {
    let env = Env::default();
    let gen1 = TVar::empty_named(literal!("a1"));
    gen1.set_level(Level::Generic);
    let top = TVar::empty_named(literal!("w"));
    top.set_level(Level::Top);
    top.add_cell_constraint(Type::Array(Gc::new(Type::TVar(gen1.clone()))));

    let w = top.witness(&env).unwrap().unwrap();
    let Type::Array(ref elem) = w else {
        panic!("expected Array witness, got {w}");
    };
    let Type::TVar(copy1) = &**elem else {
        panic!("expected fresh TVar in witness, got {elem}");
    };
    assert!(!copy1.same_cell(&gen1));
    assert!(!gen1.is_bound());
}

#[test]
fn settled_fn_return_shared_across_param_and_top_level_is_refused() {
    use crate::typ::{Bound, FnArgKind, FnArgType, FnType};
    let env = Env::default();
    let a = TVar::empty_named(literal!("a"));
    a.set_level(Level::Top);
    a.add_cell_constraint(Type::Bound(Bound::Concrete));
    let b = TVar::empty_named(literal!("b"));
    b.set_level(Level::Top);
    b.add_cell_constraint(Type::Bound(Bound::Concrete));

    let shared_g = Type::Fn(Gc::new(FnType {
        args: GcSlice::from_iter([]),
        vargs: None,
        rtype: Type::TVar(a.clone()),
        quantifiers: Arc::from_iter([]),
        throws: Type::Bottom,
        explicit_throws: false,
        lambda_ids: Default::default(),
    }));
    let wrapper = Type::Fn(Gc::new(FnType {
        args: GcSlice::from_iter([FnArgType {
            kind: FnArgKind::Positional { name: Some(literal!("y")) },
            typ: Type::TVar(a.clone()),
        }]),
        vargs: None,
        rtype: shared_g.clone(),
        quantifiers: Arc::from_iter([]),
        throws: Type::Bottom,
        explicit_throws: false,
        lambda_ids: Default::default(),
    }));
    let keep_b = Type::Fn(Gc::new(FnType {
        args: GcSlice::from_iter([FnArgType {
            kind: FnArgKind::Positional { name: Some(literal!("z")) },
            typ: Type::TVar(b.clone()),
        }]),
        vargs: None,
        rtype: Type::TVar(b.clone()),
        quantifiers: Arc::from_iter([]),
        throws: Type::Bottom,
        explicit_throws: false,
        lambda_ids: Default::default(),
    }));
    let pair = Type::Tuple(GcSlice::from_iter([wrapper, shared_g, keep_b]));
    assert!(settle_input(&env, &[(&pair, true)]).is_err());
}

#[test]
fn witness_meets_overlapping_type_conjuncts() {
    use crate::typ::{Bound, cast::tests::parsed};
    let (env, _) = crate::typ::cast::tests::typed(
        &[
            ("Int", "[i32, i64, u32, u64, v32, v64, z32, z64]"),
            ("Real", "[f32, f64, decimal]"),
            ("Number", "[Int, Real]"),
        ],
        "null",
    );
    let tv = TVar::empty_named(literal!("v"));
    tv.set_level(Level::Top);
    tv.add_cell_constraint(Type::Bound(Bound::Concrete));
    tv.add_cell_constraint(Type::Bound(Bound::NoError));
    tv.add_cell_constraint(parsed(&env, "Number"));
    tv.add_cell_constraint(parsed(&env, "[i64, string]"));
    let w = tv.witness(&env).unwrap().unwrap();
    assert_eq!(w, Type::Primitive(netidx_value::Typ::I64.into()));
}

#[test]
fn settled_fn_return_only_exempts_uninhabited_required_params() {
    use crate::typ::{Bound, DefaultType, FnArgKind, FnArgType, FnType};
    use netidx_value::Typ;
    let env = Env::default();
    let make_fn = |args: Vec<FnArgType>, vargs: Option<Type>, ret: Type| {
        Type::Fn(Gc::new(FnType {
            args: GcSlice::from_iter(args),
            vargs,
            rtype: ret,
            quantifiers: Arc::from_iter([]),
            throws: Type::Bottom,
            explicit_throws: false,
            lambda_ids: Default::default(),
        }))
    };
    let fresh_td = || {
        let a = TVar::empty_named(literal!("a"));
        a.set_level(Level::Top);
        a.add_cell_constraint(Type::Bound(Bound::Concrete));
        a
    };
    let i64_ty = Type::Primitive(Typ::I64.into());
    // Inhabited parameter shapes containing `'a` must NOT exempt `'a`.
    let mk_union = |a: &Type| Type::Set(GcSlice::from_iter([i64_ty.clone(), a.clone()]));
    let mk_array = |a: &Type| Type::Array(Gc::new(a.clone()));
    let mk_fn = |a: &Type| {
        make_fn(
            vec![FnArgType {
                kind: FnArgKind::Positional { name: None },
                typ: a.clone(),
            }],
            None,
            i64_ty.clone(),
        )
    };
    let builders: [&dyn Fn(&Type) -> Type; 3] = [&mk_union, &mk_array, &mk_fn];
    for mk_param in builders {
        let a = fresh_td();
        let ta = Type::TVar(a);
        let f = make_fn(
            vec![FnArgType {
                kind: FnArgKind::Positional { name: Some(literal!("x")) },
                typ: mk_param(&ta),
            }],
            None,
            ta.clone(),
        );
        assert!(
            settle_input(&env, &[(&f, true)]).is_err(),
            "expected refusal for inhabited param in {f}"
        );
    }
    // Optional labeled param and vargs must NOT exempt `'a`.
    {
        let a = fresh_td();
        let ta = Type::TVar(a);
        let f = make_fn(
            vec![FnArgType {
                kind: FnArgKind::Labeled {
                    name: literal!("x"),
                    default: Some(DefaultType::Param),
                },
                typ: ta.clone(),
            }],
            None,
            ta.clone(),
        );
        assert!(settle_input(&env, &[(&f, true)]).is_err());
    }
    {
        let a = fresh_td();
        let ta = Type::TVar(a);
        let f = make_fn(vec![], Some(ta.clone()), ta.clone());
        assert!(settle_input(&env, &[(&f, true)]).is_err());
    }
    // Unrelated `Bottom` param must NOT exempt `'a`.
    {
        let a = fresh_td();
        let ta = Type::TVar(a);
        let f = make_fn(
            vec![FnArgType {
                kind: FnArgKind::Positional { name: Some(literal!("x")) },
                typ: Type::Bottom,
            }],
            None,
            ta.clone(),
        );
        assert!(settle_input(&env, &[(&f, true)]).is_err());
    }
    // Product containing `'a` is also refused (Simplification 1: any surviving
    // binding holding an undecided Concrete/Function cell requires annotation).
    {
        let a = fresh_td();
        let ta = Type::TVar(a);
        let f = make_fn(
            vec![FnArgType {
                kind: FnArgKind::Positional { name: Some(literal!("x")) },
                typ: Type::Tuple(GcSlice::from_iter([ta.clone(), i64_ty.clone()])),
            }],
            None,
            ta.clone(),
        );
        assert!(settle_input(&env, &[(&f, true)]).is_err());
    }
}
