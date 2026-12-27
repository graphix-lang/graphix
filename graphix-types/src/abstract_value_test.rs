use super::*;

/// Writers write an abstract value as data, so bytes holding one are
/// forged or stale: only an image session reads them.
#[test]
fn abstract_value_decodes_only_under_an_image() {
    let v = boxed(1);
    let mut buf = Vec::new();
    v.encode(&mut buf).unwrap();
    assert!(matches!(GxAbstract::decode(&mut &buf[..]), Err(PackError::InvalidFormat)));
}

fn boxed(payload: i64) -> GxAbstract {
    GxAbstract::new(
        AbstractId::of(&crate::expr::ModPath::from(["m"]), "T"),
        arcstr::literal!("T"),
        TypSlice::from_iter([]),
        Value::I64(payload),
    )
}

fn hash_of(g: &GxAbstract) -> u64 {
    ahash::RandomState::with_seeds(1, 2, 3, 4).hash_one(g)
}

/// Where an `Eq` implementation decides equality, a value hashes by the
/// part its `hash` returns, so values of one type spread over buckets
/// (a dedup of them stays linear), and by its type alone without one.
#[test]
fn eq_hashes_by_its_part() {
    fn dispatch(hash: fn(*mut u8, &GxAbstract) -> Option<Value>) -> ValueHookDispatch {
        ValueHookDispatch {
            state: ptr::null_mut(),
            eq: |_, a, b| Some(a.payload == b.payload),
            eq_applies: |_, _| true,
            hash,
            cmp_applies: |_, _| false,
            cmp: |_, _, _| None,
            fmt: |_, _| None,
            to_value: |_, _| None,
            from_value: |_, _, _| None,
            read_as_rep: |_, _| true,
        }
    }
    let part = dispatch(|_, a| Some(a.payload.clone()));
    with_value_hooks(&part, || {
        assert_ne!(hash_of(&boxed(1)), hash_of(&boxed(2)));
        assert_eq!(hash_of(&boxed(1)), hash_of(&boxed(1)));
    });
    let none = dispatch(|_, _| None);
    with_value_hooks(&none, || assert_eq!(hash_of(&boxed(1)), hash_of(&boxed(2))));
}

#[test]
fn load_private_abstracts_order_by_base_id_across_loads() {
    let scope = crate::expr::ModPath::from(["foo"]);
    let bases: Vec<(&str, AbstractId)> = ["C", "D", "E", "F"]
        .into_iter()
        .map(|n| (n, AbstractId::of(&scope, n)))
        .collect();
    let order_for = |key: &str| {
        let mut ids = Vec::new();
        let mut vals = Vec::new();
        for &(name, base) in &bases {
            let id = base.in_load(key);
            id.named_by_load(name, Some(base));
            ids.push(id);
            vals.push(GxAbstract::new(
                id,
                ArcStr::from(name),
                TypSlice::from_iter([]),
                Value::I64(1),
            ));
        }
        vals.sort();
        let names: Vec<ArcStr> = vals.iter().map(|g| g.name.clone()).collect();
        for id in ids {
            id.load_gone();
        }
        (names, vals)
    };
    let (first, vals1) = order_for("load#1");
    for k in ["load#2", "load#3", "load#4", "load#5"] {
        let (names, _) = order_for(k);
        assert_eq!(names, first, "order changed for {k}");
    }
    // Distinct loads of the same base type never compare Equal.
    let (_, vals2) = order_for("load#2");
    for (a, b) in vals1.iter().zip(vals2.iter()) {
        assert_eq!(a.base_id, b.base_id);
        assert_ne!(a.id, b.id);
        assert_ne!(a.cmp(b), Ordering::Equal);
    }
}

#[test]
fn depth_guards_restore_on_caught_panic() {
    struct PanicBufMut;
    unsafe impl BufMut for PanicBufMut {
        fn remaining_mut(&self) -> usize {
            usize::MAX
        }
        unsafe fn advance_mut(&mut self, _: usize) {
            panic!("encode panic");
        }
        fn chunk_mut(&mut self) -> &mut bytes::buf::UninitSlice {
            panic!("encode panic");
        }
    }

    let v = boxed(42);
    for _ in 0..=MAX_DEPTH {
        let res = std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| {
            let _ = v.encode(&mut PanicBufMut);
        }));
        assert!(res.is_err());
    }
    assert_eq!(ENCODE_DEPTH.with(Cell::get), 0);
    let mut out = Vec::new();
    v.encode(&mut out).expect("encode after caught panics");

    for _ in 0..=MAX_DEPTH {
        let res = std::panic::catch_unwind(|| {
            let _ = nested::<()>(&DECODE_DEPTH, || panic!("decode panic"));
        });
        assert!(res.is_err());
    }
    assert_eq!(DECODE_DEPTH.with(Cell::get), 0);
    nested(&DECODE_DEPTH, || Ok(())).expect("decode depth after caught panics");
}

#[test]
fn eq_ord_hash_ignore_params() {
    use netidx_value::Typ;

    let id = AbstractId::of(&crate::expr::ModPath::from(["m"]), "Opt");
    let make = |p: Type, payload: Value| {
        GxAbstract::new(id, arcstr::literal!("Opt"), TypSlice::from_iter([p]), payload)
    };
    let bot = make(Type::Bottom, Value::I64(7));
    let int = make(Type::Primitive(Typ::I64.into()), Value::I64(7));
    let str_t = make(Type::Primitive(Typ::String.into()), Value::I64(7));
    let other_payload = make(Type::Primitive(Typ::I64.into()), Value::I64(8));

    assert_eq!(bot, int);
    assert_eq!(int, str_t);
    assert_eq!(bot.cmp(&int), Ordering::Equal);
    assert_eq!(int.cmp(&str_t), Ordering::Equal);
    assert_eq!(hash_of(&bot), hash_of(&int));
    assert_eq!(hash_of(&int), hash_of(&str_t));

    assert_ne!(bot, other_payload);
    assert_eq!(bot.cmp(&other_payload), Ordering::Less);
}

#[test]
fn common_typ_joins_d50_bottom_and_rejects_incompatible_params() {
    use crate::{
        SourcePosition,
        env::Env,
        expr::{ModPath, Origin, Source, TypeDefBody, parser::parse_type},
    };

    let mut env = Env::default();
    let scope = ModPath::root();
    let ori = Arc::new(Origin::new(None, Source::Unspecified, ArcStr::new()));
    let pos = SourcePosition { line: 1, column: 1 };
    let mut def = |name: &str, params: &[&str], body: TypeDefBody| {
        let ps: Arc<[(ArcStr, Option<Type>)]> =
            params.iter().map(|&p| (ArcStr::from(p), None)).collect();
        env.deftype(&scope, name, ps, &body, true, None, pos, pos, ori.clone()).unwrap();
    };
    def("K", &[], TypeDefBody::Alias(parse_type("i64").unwrap()));
    def(
        "Opt",
        &["a"],
        TypeDefBody::Abstract(Some(parse_type("[`None, `Some('a)]").unwrap())),
    );
    def(
        "Pair",
        &["a", "b"],
        TypeDefBody::Abstract(Some(parse_type("(Array<'a>, Array<'b>)").unwrap())),
    );
    def(
        "Sink",
        &["a"],
        TypeDefBody::Abstract(Some(parse_type("fn('a) -> i64").unwrap())),
    );

    let parse = |s: &str| parse_type(s).unwrap();
    let mk = |name: &str, params: Vec<Type>| {
        let id = AbstractId::of(&scope, name);
        GxAbstract::new(id, ArcStr::from(name), TypSlice::from_iter(params), Value::Null)
    };

    let opt_bot = mk("Opt", vec![Type::Bottom]);
    let opt_i64 = mk("Opt", vec![parse("i64")]);
    let opt_k = mk("Opt", vec![parse("K")]);
    let opt_str = mk("Opt", vec![parse("string")]);
    let opt_union = mk("Opt", vec![parse("[i64, null]")]);

    assert_eq!(opt_bot.common_typ(&env, &opt_i64), Some(opt_i64.typ()));
    assert_eq!(opt_i64.common_typ(&env, &opt_bot), Some(opt_i64.typ()));
    assert!(opt_i64.common_typ(&env, &opt_k).is_some());
    assert!(opt_k.common_typ(&env, &opt_i64).is_some());
    assert_eq!(opt_i64.common_typ(&env, &opt_str), None);
    assert_eq!(opt_i64.common_typ(&env, &opt_union), None);

    let pair_a = mk("Pair", vec![Type::Bottom, parse("i64")]);
    let pair_b = mk("Pair", vec![parse("string"), Type::Bottom]);
    let pair_joined = Type::Abstract {
        id: AbstractId::of(&scope, "Pair"),
        params: TypSlice::from_iter([parse("string"), parse("i64")]),
    };
    assert_eq!(pair_a.common_typ(&env, &pair_b), Some(pair_joined.clone()));
    assert_eq!(pair_b.common_typ(&env, &pair_a), Some(pair_joined));

    let sink_bot = mk("Sink", vec![Type::Bottom]);
    let sink_i64 = mk("Sink", vec![parse("i64")]);
    assert_eq!(sink_bot.common_typ(&env, &sink_i64), None);
    assert_eq!(sink_i64.common_typ(&env, &sink_bot), None);

    let plain_a = mk("Plain", vec![]);
    let plain_b = mk("Plain", vec![]);
    assert_eq!(plain_a.common_typ(&env, &plain_b), Some(plain_a.typ()));
    assert_eq!(plain_a.common_typ(&env, &opt_i64), None);

    // Primitive-only params share EMPTY_PARAMS_KEY with no extra allocation.
    assert!(opt_i64.shares_params_key(&opt_str));
    assert!(opt_i64.shares_params_key(&plain_a));

    // Same lexical (scope, name) across a reload with different TypeDefId bodies
    // must not match as identical in common_typ.
    let make_reloaded = |body: &str| {
        let mut e = env.clone();
        let m_scope = ModPath::from(["dyn_mod"]);
        e.deftype(
            &m_scope,
            "T",
            Arc::from_iter([]),
            &TypeDefBody::Alias(parse(body)),
            true,
            None,
            pos,
            pos,
            ori.clone(),
        )
        .unwrap();
        let tr = crate::typ::TypeRef::new(
            m_scope,
            ModPath::from(["T"]),
            TypSlice::from_iter([]),
            None,
            None,
        );
        assert!(tr.resolve_in(&e).is_some());
        mk("Opt", vec![Type::Ref(crate::TypArc::new(tr))])
    };
    let reload_i64 = make_reloaded("i64");
    let reload_i64_b = make_reloaded("i64");
    let reload_str = make_reloaded("string");
    assert_eq!(reload_i64.common_typ(&env, &reload_str), None);
    assert_eq!(reload_str.common_typ(&env, &reload_i64), None);
    assert!(reload_i64.common_typ(&env, &reload_i64_b).is_some());
}
