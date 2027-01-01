use super::*;
use crate::{
    SourcePosition, TypSlice,
    expr::Origin,
    image::{DecodeImage, EncodeImage, ImageBuf, ImageDecoder, ImageEncoder},
    typ::ResolvedRef,
};
use arcstr::literal;
use netidx_value::Typ;

/// Decoding `Env` restores `ABSTRACT_NAMES` for abstract types that left
/// `lexical.typedefs` (block-scoped or module-private inside lazy callees)
/// and survive only in `abstract_reps` or `block_types`.
#[test]
fn env_decode_restores_block_and_private_abstract_names() {
    let id_rep = AbstractId::from_inner(0x5a71_0000_0000_0001);
    let id_bt = AbstractId::from_inner(0x5a71_0000_0000_0002);
    assert!(id_rep.name().is_none());
    assert!(id_bt.name().is_none());

    let mut env = Env::default();
    let rep = AbstractRep {
        scope: ModPath::from(["m"]),
        name: literal!("PrivateSecret"),
        params: Arc::from_iter([]),
        rep: Type::Primitive(Typ::I64.into()),
        public: false,
        named: Arc::new(OnceLock::new()),
        ephemeral: None,
    };
    env.abstract_reps.insert(id_rep, Arc::new(rep));

    let block_scope = ModPath::from(["#do0"]);
    let bt_resolved = std::sync::Arc::new(ResolvedRef::new(
        block_scope.clone(),
        SourcePosition::default(),
        Arc::new(Origin::default()),
        Arc::from_iter([]),
        Type::Abstract { id: id_bt, params: TypSlice::from_iter([]) },
    ));
    env.block_types = BlockTypes::from_entries([(
        CompactString::from("BlockOpaque"),
        BlockType {
            scope: block_scope,
            def: std::sync::Arc::downgrade(&bt_resolved),
            seeded: Arc::new(AtomicBool::new(false)),
        },
    )]);

    let mut enc = ImageEncoder::new();
    let measured = EncodeImage::with(&mut enc, || env.encoded_len());
    let mut buf = EncodeImage::with(&mut enc, || {
        let mut buf = ImageBuf::with_capacity(measured);
        env.encode(&mut buf).unwrap();
        buf
    });
    assert_eq!(buf.len(), measured);
    let offsets = enc.finish(&mut buf);
    let image = buf.freeze();

    // Still unnamed before decode (simulates a fresh process restoring the image).
    assert!(id_rep.name().is_none());
    assert!(id_bt.name().is_none());

    let mut dec = ImageDecoder::new(enc.counts(), image.clone(), offsets).unwrap();
    let restored = DecodeImage::with(&mut dec, || {
        let mut slice = &image[..measured];
        let env = Env::decode(&mut slice).unwrap();
        assert!(!slice.has_remaining());
        env
    });
    assert!(restored.abstract_reps.contains_key(&id_rep));
    assert_eq!(id_rep.name().as_deref(), Some("PrivateSecret"));
    assert_eq!(id_bt.name().as_deref(), Some("BlockOpaque"));
    assert_eq!(
        format!("{}", Type::Abstract { id: id_rep, params: TypSlice::from_iter([]) }),
        "PrivateSecret"
    );
    assert_eq!(
        format!("{}", Type::Abstract { id: id_bt, params: TypSlice::from_iter([]) }),
        "BlockOpaque"
    );
    drop(bt_resolved);
}

#[test]
fn env_decode_attaches_shared_input_hold_for_displace_and_root() {
    let mut env = Env::default();
    let outer = env.enter_input();
    let root = ModPath::root();
    let m = ModPath::from(["m"]);
    let a = ModPath::from(["a"]);
    let pos = SourcePosition::default();
    let ori = Arc::new(Origin::default());
    let bind_a =
        env.bind_variable(&a, "v", Type::Primitive(Typ::I64.into()), pos, ori.clone()).id;
    let mk_imp = |scope: &ModPath, name: &str| ImportEntry {
        scope: scope.clone(),
        name: name.into(),
        keyword_anchored: false,
        pos,
        ori: ori.clone(),
        name_at: pos,
        used: Arc::new(AtomicBool::new(false)),
    };
    env.import(&root, "v", mk_imp(&a, "v"), true).unwrap();
    env.import(&m, "v", mk_imp(&a, "v"), false).unwrap();
    let saved_lexical = env.lexical.clone();
    env.leave_input(outer);

    let mut enc = ImageEncoder::new();
    let measured = EncodeImage::with(&mut enc, || {
        env.encoded_len() + super::lexical_len(&saved_lexical)
    });
    let mut buf = EncodeImage::with(&mut enc, || {
        let mut buf = ImageBuf::with_capacity(measured);
        env.encode(&mut buf).unwrap();
        super::lexical_encode(&saved_lexical, &mut buf).unwrap();
        buf
    });
    assert_eq!(buf.len(), measured);
    let offsets = enc.finish(&mut buf);
    let image = buf.freeze();

    let mut dec = ImageDecoder::new(enc.counts(), image.clone(), offsets).unwrap();
    let (mut restored, restored_lex) = DecodeImage::with(&mut dec, || {
        let mut slice = &image[..measured];
        let e = Env::decode(&mut slice).unwrap();
        let l = super::lexical_decode(&mut slice).unwrap();
        assert!(!slice.has_remaining());
        (e, l)
    });

    assert!(restored.lexical.input.is_none());
    assert!(restored_lex.input.is_some());
    assert!(restored.names.get(&m).unwrap().input.is_some());
    let relocated_a =
        restored.lookup_bind(&a, &ModPath::from(["v"])).unwrap().unwrap().1.id;

    // Static module delete clears `m` with a fresh dummy InputHold, displacing
    // `m`'s ScopeNames into the shared decoder InputHold so surviving views
    // still resolve `v` in `m`.
    restored.clear_names_under(&m, Some(&crate::env::InputHold::default()));
    assert!(restored.names.get(&m).is_none());
    let mut view = restored.clone();
    view.lexical = restored_lex.clone();
    assert_eq!(
        view.lookup_bind(&m, &ModPath::from(["v"])).unwrap().unwrap().1.id,
        relocated_a
    );

    // A later input replacing `/` imports does not mutate the restored view's `/`.
    let b = ModPath::from(["b"]);
    let bind_b = restored
        .bind_variable(&b, "v", Type::Primitive(Typ::String.into()), pos, ori.clone())
        .id;
    let outer2 = restored.enter_input();
    restored.import(&root, "v", mk_imp(&b, "v"), true).unwrap();
    assert_eq!(
        restored.lookup_bind(&root, &ModPath::from(["v"])).unwrap().unwrap().1.id,
        bind_b
    );
    let mut view = restored.clone();
    view.lexical = restored_lex;
    assert_eq!(
        view.lookup_bind(&root, &ModPath::from(["v"])).unwrap().unwrap().1.id,
        relocated_a
    );
    let _ = bind_a;
    restored.leave_input(outer2);
}

#[test]
fn env_decode_preserves_all_binder_variants_and_mutability() {
    use crate::env::Binder;
    let mut env = Env::default();
    let root = ModPath::root();
    let pos = SourcePosition::default();
    let ori = Arc::new(Origin::default());
    let i64_ty = Type::Primitive(Typ::I64.into());

    let plain_imm =
        env.bind_variable(&root, "plain_imm", i64_ty.clone(), pos, ori.clone()).id;
    let plain_mut =
        env.bind_variable(&root, "plain_mut", i64_ty.clone(), pos, ori.clone()).id;
    env.mark_mutable(plain_mut);

    let cases: [(&str, Binder, bool); 8] = [
        ("sel", Binder::SelectPattern, false),
        ("letp", Binder::LetPattern, true),
        ("refn", Binder::Referent, true),
        ("arg", Binder::Formal, false),
        ("err", Binder::Catch, false),
        ("recf", Binder::Rec, false),
        ("trig", Binder::SeqTrigger, false),
        ("meth", Binder::ImplMethod, false),
    ];
    for (name, binder, is_mut) in &cases {
        let id = env.bind_variable(&root, name, i64_ty.clone(), pos, ori.clone()).id;
        env.mark_binder(id, binder.clone());
        if *is_mut {
            env.mark_mutable(id);
        }
    }

    let mut enc = ImageEncoder::new();
    let measured = EncodeImage::with(&mut enc, || env.encoded_len());
    let mut buf = EncodeImage::with(&mut enc, || {
        let mut buf = ImageBuf::with_capacity(measured);
        env.encode(&mut buf).unwrap();
        buf
    });
    assert_eq!(buf.len(), measured);
    let offsets = enc.finish(&mut buf);
    let image = buf.freeze();

    let mut dec = ImageDecoder::new(enc.counts(), image.clone(), offsets).unwrap();
    let restored = DecodeImage::with(&mut dec, || {
        let mut slice = &image[..measured];
        let e = Env::decode(&mut slice).unwrap();
        assert!(!slice.has_remaining());
        e
    });

    let lookup = |name: &str| {
        restored.lookup_bind(&root, &ModPath::from([name])).unwrap().unwrap().1.clone()
    };
    let r_imm = lookup("plain_imm");
    let r_mut = lookup("plain_mut");
    assert!(r_imm.binder.is_none() && !r_imm.mutable);
    assert!(r_mut.binder.is_none() && r_mut.mutable);
    assert_ne!(r_imm.id, plain_imm);

    let sel = lookup("sel");
    assert!(!sel.mutable);
    assert!(matches!(sel.binder, Some(Binder::SelectPattern)));
    assert!(
        matches!(lookup("letp").binder, Some(Binder::LetPattern))
            && lookup("letp").mutable
    );
    assert!(
        matches!(lookup("refn").binder, Some(Binder::Referent)) && lookup("refn").mutable
    );
    assert!(
        matches!(lookup("arg").binder, Some(Binder::Formal)) && !lookup("arg").mutable
    );
    assert!(
        matches!(lookup("err").binder, Some(Binder::Catch)) && !lookup("err").mutable
    );
    assert!(
        matches!(lookup("recf").binder, Some(Binder::Rec)) && !lookup("recf").mutable
    );
    assert!(
        matches!(lookup("trig").binder, Some(Binder::SeqTrigger))
            && !lookup("trig").mutable
    );
    assert!(
        matches!(lookup("meth").binder, Some(Binder::ImplMethod))
            && !lookup("meth").mutable
    );
}

#[test]
fn lexical_decode_shared_typedef_nodes_stay_unseeded_and_seed() {
    use crate::expr::{TypeDefBody, parser::parse_type};

    let mut env = Env::default();
    let root = ModPath::root();
    let pos = SourcePosition::default();
    let ori = Arc::new(Origin::default());
    env.deftype(
        &root,
        "A",
        Arc::from_iter([]),
        &TypeDefBody::Alias(parse_type("i64").unwrap()),
        true,
        None,
        pos,
        pos,
        ori.clone(),
    )
    .unwrap();
    env.deftype(
        &root,
        "U",
        Arc::from_iter([]),
        &TypeDefBody::Alias(parse_type("A").unwrap()),
        true,
        None,
        pos,
        pos,
        ori,
    )
    .unwrap();

    let (a, b, empty) = (env.lexical.clone(), env.lexical.clone(), Lexical::default());
    let mut enc = ImageEncoder::new();
    let measured = EncodeImage::with(&mut enc, || {
        super::lexical_len(&a) + super::lexical_len(&b) + super::lexical_len(&empty)
    });
    let mut buf = EncodeImage::with(&mut enc, || {
        let mut buf = ImageBuf::with_capacity(measured);
        super::lexical_encode(&a, &mut buf).unwrap();
        super::lexical_encode(&b, &mut buf).unwrap();
        super::lexical_encode(&empty, &mut buf).unwrap();
        buf
    });
    assert_eq!(buf.len(), measured);
    let offsets = enc.finish(&mut buf);
    let image = buf.freeze();

    let mut dec = ImageDecoder::new(enc.counts(), image.clone(), offsets).unwrap();
    let (x, y, z) = DecodeImage::with(&mut dec, || {
        let mut s = &image[..measured];
        let x = super::lexical_decode(&mut s).unwrap();
        let y = super::lexical_decode(&mut s).unwrap();
        let z = super::lexical_decode(&mut s).unwrap();
        assert!(!s.has_remaining());
        (x, y, z)
    });

    assert!(z.typedefs_seeded.load(Ordering::Relaxed));
    for lex in [&x, &y] {
        let td = lex.typedefs.get(&root).unwrap().get("U").unwrap();
        assert!(!td.seeded.load(Ordering::Relaxed));
        assert!(!lex.typedefs_seeded.load(Ordering::Relaxed));
        let Type::Ref(tr) = td.typ() else { panic!("expected Ref, got {}", td.typ()) };
        assert!(tr.resolved().is_none());
    }

    let mut env_y = Env::default();
    env_y.lexical = y;
    env_y.seed_typedef_refs();
    assert!(env_y.lexical.typedefs_seeded.load(Ordering::Relaxed));
    let td_y = env_y.lexical.typedefs.get(&root).unwrap().get("U").unwrap();
    assert!(td_y.seeded.load(Ordering::Relaxed));
    let Type::Ref(tr) = td_y.typ() else { panic!("expected Ref, got {}", td_y.typ()) };
    assert!(tr.resolved().is_some());

    let mut env_x = Env::default();
    env_x.lexical = x;
    env_x.seed_typedef_refs();
    assert!(env_x.lexical.typedefs_seeded.load(Ordering::Relaxed));
}
