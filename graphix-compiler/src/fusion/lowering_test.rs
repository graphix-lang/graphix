use super::*;
use crate::GcSlice;
use netidx_value::Typ;

#[test]
fn variant_unfolding_is_bounded() {
    let mut typ = Type::Primitive(Typ::I64.into());
    for level in 1..=40 {
        typ = Type::Variant(
            arcstr::literal!("A"),
            GcSlice::from_iter([typ.clone(), typ]),
            Default::default(),
        );
        if level <= 10 {
            let size = (1 << (level + 1)) - 1;
            assert!(!unfolds_past(&typ, size));
            assert!(unfolds_past(&typ, size - 1));
        }
    }
    assert!(unfolds_past(&typ, FUSION_SIZE_CAP));
    assert!(unfolds_past(&typ, u32::MAX));
}

#[test]
fn map_key_holds_abstract_checks_distinct_typedef_instantiations() {
    use crate::{
        SourcePosition,
        expr::{Origin, TypeDefBody},
        typ::{AbstractId, MapType, TVar},
    };
    let mut env = Env::default();
    let scope = ModPath::root();
    let name = ModPath::from(["MyMap"]);
    let param = TVar::empty_named(arcstr::literal!("k"));
    let map_body = Type::Map(Gc::new(MapType {
        key: Type::TVar(param.clone()),
        value: Type::Primitive(Typ::I64.into()),
    }));
    env.deftype(
        &scope,
        "MyMap",
        Arc::from_iter([(param.name.clone(), None)]),
        &TypeDefBody::Alias(map_body),
        true,
        None,
        SourcePosition::default(),
        SourcePosition::default(),
        Arc::new(Origin::default()),
    )
    .unwrap();
    let int_map = Type::Ref(Gc::new(TypeRef::new(
        scope.clone(),
        name.clone(),
        GcSlice::from_iter([Type::Primitive(Typ::I64.into())]),
        None,
        None,
    )));
    let abs_key = Type::Abstract {
        id: AbstractId::of(&scope, "AbsKey"),
        params: GcSlice::from_iter([]),
    };
    let abs_map = Type::Ref(Gc::new(TypeRef::new(
        scope,
        name,
        GcSlice::from_iter([abs_key]),
        None,
        None,
    )));
    assert!(!map_key_holds_abstract(&int_map, &env));
    assert!(map_key_holds_abstract(&abs_map, &env));
    let union = Type::Set(GcSlice::from_iter([int_map, abs_map]));
    assert!(map_key_holds_abstract(&union, &env));
}

#[test]
fn map_key_holds_abstract_is_linear_on_typedef_dag() {
    use crate::{
        SourcePosition,
        expr::{Origin, TypeDefBody},
        typ::{AbstractId, MapType},
    };
    let mut env = Env::default();
    let scope = ModPath::root();
    let i64_map = Type::Map(Gc::new(MapType {
        key: Type::Primitive(Typ::I64.into()),
        value: Type::Primitive(Typ::I64.into()),
    }));
    let def_alias = |env: &mut Env, name: &str, body: Type| {
        env.deftype(
            &scope,
            name,
            Arc::from_iter([]),
            &TypeDefBody::Alias(body),
            true,
            None,
            SourcePosition::default(),
            SourcePosition::default(),
            Arc::new(Origin::default()),
        )
        .unwrap();
    };
    let mk_ref = |name: &str| {
        Type::Ref(Gc::new(TypeRef::new(
            scope.clone(),
            ModPath::from([name]),
            GcSlice::from_iter([]),
            None,
            None,
        )))
    };
    def_alias(&mut env, "T0", i64_map.clone());
    def_alias(&mut env, "T1", i64_map);
    for i in 2..=35 {
        let a = mk_ref(&format_compact!("T{}", i - 1));
        let b = mk_ref(&format_compact!("T{}", i - 2));
        def_alias(
            &mut env,
            &format_compact!("T{i}"),
            Type::Set(GcSlice::from_iter([a, b])),
        );
    }
    assert!(!map_key_holds_abstract(&mk_ref("T35"), &env));

    let abs_map = Type::Map(Gc::new(MapType {
        key: Type::Abstract {
            id: AbstractId::of(&scope, "DagKey"),
            params: GcSlice::from_iter([]),
        },
        value: Type::Primitive(Typ::I64.into()),
    }));
    def_alias(&mut env, "A0", abs_map);
    def_alias(
        &mut env,
        "A1",
        Type::Set(GcSlice::from_iter([mk_ref("T35"), mk_ref("A0")])),
    );
    assert!(map_key_holds_abstract(&mk_ref("A1"), &env));
}

#[test]
fn body_print_distinguishes_own_top_and_visits_handlers() {
    let h = BindId::new();
    let ht = ExprId::new();
    let ot1 = ExprId::new();
    let ot2 = ExprId::new();
    let mut c1 = QopCoverage::new();
    c1.push(QopCover::Handled { handler: h, handler_top: ht, own_top: ot1 });
    let mut c2 = QopCoverage::new();
    c2.push(QopCover::Handled { handler: h, handler_top: ht, own_top: ot2 });
    let p1 = BodyPrint::from_parts(c1, FnResolutions::new());
    let p2 = BodyPrint::from_parts(c2, FnResolutions::new());
    assert_ne!(p1, p2, "different own_top with same handler must not collide");

    let shared_leaf = BodyPrint::new(
        smallvec::smallvec![QopCover::Handled {
            handler: h,
            handler_top: ht,
            own_top: ot1,
        }],
        FnResolutions::new(),
        SmallVec::new(),
    );
    let parent = BodyPrint::new(
        QopCoverage::new(),
        FnResolutions::new(),
        smallvec::smallvec![shared_leaf.clone(), shared_leaf],
    );
    let mut visits = 0usize;
    parent.for_each_handler(&mut |bh, bht, bot| {
        assert_eq!((bh, bht, bot), (h, ht, ot1));
        visits += 1;
    });
    assert_eq!(visits, 1, "DAG-shared callee should be visited once");
    assert!(parent.any_handler(&mut |_, _, ot| ot == ot1));
    assert!(!parent.any_handler(&mut |_, _, ot| ot == ot2));
}
