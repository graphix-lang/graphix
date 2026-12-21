use super::*;
use crate::{
    SourcePosition,
    env::Env,
    expr::{ModPath, Origin, TypeDefBody, parser::parse_type},
};
use ahash::AHashSet;
use arcstr::literal;
use std::{
    cmp::Ordering,
    hash::{Hash, Hasher},
};

fn def_type(env: &mut Env, name: &str, params: &[&str], body: &str) {
    let params: Arc<[(ArcStr, Option<Type>)]> =
        Arc::from_iter(params.iter().map(|p| (ArcStr::from(*p), None)));
    let t = parse_type(body).unwrap();
    env.deftype(
        &ModPath::root(),
        &ArcStr::from(name),
        params,
        &TypeDefBody::Alias(t),
        true,
        None,
        SourcePosition::default(),
        SourcePosition::default(),
        Arc::new(Origin::default()),
    )
    .unwrap();
}

fn pair_dag(depth: usize, wrap_ref: bool) -> (Env, Type) {
    let mut env = Env::default();
    if wrap_ref {
        def_type(&mut env, "P", &["a", "b"], "('a, 'b)");
    }
    let mut cur = Type::Primitive(Typ::I64.into());
    for _ in 0..depth {
        cur = if wrap_ref {
            let r = TypeRef::synthetic(
                ModPath::root(),
                ModPath::from(["P"]),
                TypSlice::from_iter([cur.clone(), cur]),
            );
            let _ = r.resolve_in(&env);
            Type::Ref(TypArc::new(r))
        } else {
            Type::Tuple(TypSlice::from_iter([cur.clone(), cur]))
        };
    }
    (env, cur)
}

#[test]
fn type_hash_eq_ord_and_named_defs_scale_linearly_on_shared_dags() {
    for wrap_ref in [false, true] {
        let (_env, t0) = pair_dag(36, wrap_ref);
        let (_, t1) = pair_dag(36, wrap_ref);
        let mut h0 = ahash::AHasher::default();
        let mut h1 = ahash::AHasher::default();
        t0.hash(&mut h0);
        t1.hash(&mut h1);
        assert_eq!(h0.finish(), h1.finish());
        assert_eq!(t0, t1);
        assert_eq!(t0.cmp(&t1), Ordering::Equal);
        let mut cells = crate::typ::PinnedNodeSet::new();
        let mut defs = AHashMap::default();
        t0.named_defs(&mut cells, &mut defs);
        assert_eq!(defs.is_empty(), !wrap_ref);
        let mut tcells = crate::typ::PinnedNodeSet::new();
        let mut traits = SmallVec::new();
        t0.named_traits(&mut tcells, &mut traits);
        assert!(traits.is_empty());
    }
}

#[test]
fn chain_error_type_handles_deep_errchain_alias_chain() {
    let mut env = Env::default();
    let core = ModPath::from(["core"]);
    env.lexical.modules.insert_cow(core.clone());
    let ec_body =
        parse_type("Array<{ error: 'e, origin: string, pos: { col: i32, line: i32 } }>")
            .unwrap();
    env.deftype(
        &core,
        &literal!("ErrChain"),
        Arc::from_iter([(literal!("e"), None)]),
        &TypeDefBody::Alias(ec_body),
        true,
        None,
        SourcePosition::default(),
        SourcePosition::default(),
        Arc::new(Origin::default()),
    )
    .unwrap();
    def_type(&mut env, "E0", &[], "core::ErrChain<i64>");
    let depth = 3000;
    for i in 1..=depth {
        def_type(&mut env, &format!("E{i}"), &[], &format!("core::ErrChain<E{}>", i - 1));
    }
    let top = parse_type(&format!("E{depth}")).unwrap().scope_refs(&ModPath::root());
    assert!(top.chain_error_type(&env).unwrap().is_some());
}

#[test]
fn tvar_claim_handles_deep_feeder_chain_without_overflow() {
    let owner = crate::LambdaId::new();
    let deep = tvar::Level::Def { depth: 2, owner };
    let vars: Vec<TVar> = (0..3000)
        .map(|i| {
            let tv = TVar::empty_named(ArcStr::from(format!("v{i}")));
            tv.set_level(deep);
            tv
        })
        .collect();
    for i in 0..vars.len() - 1 {
        vars[i].add_lower(Type::TVar(vars[i + 1].clone()));
    }
    vars[0].claim(tvar::Level::Top);
    assert_eq!(vars.last().unwrap().level(), tvar::Level::Top);
}

#[test]
fn readoff_and_fntyp_and_regular_key_scale_linearly_on_shared_dags() {
    let (env, dag) = pair_dag(30, false);
    let tv = TVar::empty_named(literal!("x"));
    let mut cur = Type::TVar(tv.clone());
    for _ in 0..30 {
        cur = Type::Tuple(TypSlice::from_iter([cur.clone(), cur]));
    }
    let ft = FnType {
        args: TypSlice::from_iter([FnArgType {
            kind: FnArgKind::Positional { name: Some(literal!("a")) },
            typ: cur.clone(),
        }]),
        rtype: cur.clone(),
        throws: Type::Bottom,
        ..FnType::default()
    };
    let named = ft.name_auto_variables(&[]);
    assert_eq!(named.args.len(), 1);
    let frozen = cur.frozen(&env);
    let _ = regular::key(&[dag]);
    let _ = regular::key(&[frozen]);
    let _ = Type::Fn(TypArc::new(ft)).read_off(&[]);
}

#[test]
fn take_row_refuses_cyclic_binding_unconditionally() {
    let tv = TVar::empty_named(literal!("f"));
    let cyc = Type::Fn(TypArc::new(FnType {
        args: TypSlice::from_iter([FnArgType {
            kind: FnArgKind::Labeled {
                name: literal!("d"),
                default: Some(DefaultType::Of(Type::TVar(tv.clone()))),
            },
            typ: Type::Any,
        }]),
        rtype: Type::Primitive(Typ::I64.into()),
        throws: Type::Bottom,
        ..FnType::default()
    }));
    assert!(!bounds::bind_default(&tv, &cyc));
}

#[test]
fn holds_function_skolemizes_outer_quantifiers_and_checks_escape() {
    let env = Env::default();
    let poly =
        parse_type("fn<'a: Any>(x: 'a) -> 'a").unwrap().scope_refs(&ModPath::root());
    let mono = parse_type("fn(x: i64) -> i64").unwrap().scope_refs(&ModPath::root());
    assert!(sub::holds(&env, &mono, &poly).unwrap());
    assert!(!sub::holds(&env, &poly, &mono).unwrap());
    let a = TVar::empty_generic(literal!("a"));
    let b = TVar::empty_generic(literal!("b"));
    let inner_ret_a = Type::Fn(TypArc::new(FnType {
        args: TypSlice::from_iter([FnArgType {
            kind: FnArgKind::Positional { name: Some(literal!("x")) },
            typ: Type::TVar(b.clone()),
        }]),
        rtype: Type::TVar(a.clone()),
        throws: Type::Bottom,
        quantifiers: Arc::from_iter([literal!("b")]),
        ..FnType::default()
    }));
    let inner_ret_b = Type::Fn(TypArc::new(FnType {
        args: TypSlice::from_iter([FnArgType {
            kind: FnArgKind::Positional { name: Some(literal!("x")) },
            typ: Type::TVar(b.clone()),
        }]),
        rtype: Type::TVar(b),
        throws: Type::Bottom,
        quantifiers: Arc::from_iter([literal!("b")]),
        ..FnType::default()
    }));
    let mk_outer = |cb: Type| {
        Type::Fn(TypArc::new(FnType {
            args: TypSlice::from_iter([FnArgType {
                kind: FnArgKind::Positional { name: Some(literal!("f")) },
                typ: cb,
            }]),
            rtype: Type::TVar(a.clone()),
            throws: Type::Bottom,
            quantifiers: Arc::from_iter([literal!("a")]),
            ..FnType::default()
        }))
    };
    assert!(!sub::holds(&env, &mk_outer(inner_ret_a), &mk_outer(inner_ret_b)).unwrap());
}

#[test]
fn find_impl_defers_open_free_receiver() {
    let env = Env::default();
    let tid = CoreTrait::Eq.id();
    let open = Type::Tuple(TypSlice::from_iter([
        Type::Primitive(Typ::I64.into()),
        Type::TVar(TVar::empty_named(literal!("a"))),
    ]));
    assert!(trait_dispatch::find_impl(&env, tid, &open).unwrap().is_none());
}

#[test]
fn regular_cache_not_persisted_when_expansive_touches_abstract() {
    let mut env = Env::default();
    let body = TypeDefBody::Abstract(Some(Type::Primitive(Typ::I64.into())));
    env.deftype(
        &ModPath::root(),
        &literal!("Tok"),
        Arc::from_iter([]),
        &body,
        true,
        None,
        SourcePosition::default(),
        SourcePosition::default(),
        Arc::new(Origin::default()),
    )
    .unwrap();
    def_type(&mut env, "Wrap", &[], "Tok");
    let wrap = env.lexical.typedefs.get(&ModPath::root()).unwrap().get("Wrap").unwrap();
    assert!(wrap.def.regular.get().is_none());
}

#[test]
fn scheme_and_rigid_slot_addrs_are_monotonic_across_drops() {
    let mut seen_addrs: AHashSet<usize> = AHashSet::new();
    let mut seen_scheme_ids = AHashSet::new();
    for _ in 0..256 {
        let a = TVar::empty_named(literal!("a"));
        let b = TVar::empty_named(literal!("b"));
        let pair = Type::Tuple(TypSlice::from_iter([
            Type::TVar(a.clone()),
            Type::TVar(b.clone()),
        ]));
        let sealed = SchemeGraph::seal_declared(&pair);
        let Type::Tuple(ref parts) = sealed else { panic!("expected tuple") };
        let Type::Scheme(sr0) = &parts[0] else { panic!("expected scheme") };
        let Type::Scheme(sr1) = &parts[1] else { panic!("expected scheme") };
        assert_eq!(sr0.slot_addr() & 7, 6);
        assert_eq!(sr1.slot_addr() & 7, 6);
        assert_eq!(sr0.graph().graph_addr() & 7, 6);
        assert!(seen_scheme_ids.insert(sr0.graph().id()));
        assert!(seen_addrs.insert(sr0.slot_addr()));
        assert!(seen_addrs.insert(sr1.slot_addr()));
        assert!(seen_addrs.insert(sr0.graph().graph_addr()));
        drop(sealed);

        let built = RigidGroup::from_tvars(&[a, b], None, true, 0);
        for r in built.rigids.iter() {
            assert_eq!(r.slot_addr() & 7, 5);
            assert!(seen_addrs.insert(r.slot_addr()));
        }
    }
}
