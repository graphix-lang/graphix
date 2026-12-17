use super::*;

#[test]
fn unhandled_msg_unwraps_chain_link_to_origin_site_and_payload() {
    let ori = Origin::new(None, expr::Source::File("inner.gx".into()), ArcStr::new());
    let pos = rep::structure([
        (literal!("column"), Value::from(9i32)),
        (literal!("line"), Value::from(4i32)),
    ]);
    let payload = rep::make_variant(literal!("Boom"), [Value::from(literal!("bad"))]);
    let chain = rep::structure([
        (literal!("cause"), Value::Null),
        (literal!("error"), payload.clone()),
        (literal!("ori"), ori.to_value()),
        (literal!("pos"), pos),
    ]);
    let msg = unhandled_msg("in file outer.gx at line: 99, column: 1", &chain);
    assert!(msg.contains("in file inner.gx"), "expected chain origin, got: {msg}");
    assert!(msg.contains("line: 4, column: 9"), "expected chain position, got: {msg}");
    assert!(
        msg.contains("`Boom(\"bad\")") || msg.contains("Boom"),
        "expected unwrapped payload, got: {msg}"
    );
    assert!(
        !msg.contains("cause:"),
        "chain wrapper struct should be unwrapped, got: {msg}"
    );

    let plain = unhandled_msg("in file outer.gx at line: 99, column: 1", &payload);
    assert!(
        plain.contains("in file outer.gx at line: 99, column: 1"),
        "plain payload should keep outer site, got: {plain}"
    );

    // A struct whose ori.text is not a string is not a valid chain link.
    let bad_ori = rep::structure([
        (literal!("parent"), Value::Null),
        (literal!("source"), expr::Source::Program.to_value()),
        (literal!("text"), Value::from(42i64)),
    ]);
    let bad_chain = rep::structure([
        (literal!("cause"), Value::Null),
        (literal!("error"), payload),
        (literal!("ori"), bad_ori),
        (
            literal!("pos"),
            rep::structure([
                (literal!("column"), Value::from(1i32)),
                (literal!("line"), Value::from(1i32)),
            ]),
        ),
    ]);
    let fallback = unhandled_msg("in file outer.gx at line: 99, column: 1", &bad_chain);
    assert!(
        fallback.contains("in file outer.gx at line: 99, column: 1"),
        "malformed chain ori should fall back to outer site, got: {fallback}"
    );
}

#[test]
fn strippable_defers_open_non_rigid_tvar_in_error_union() -> Result<()> {
    let _level = crate::typ::tvar::AtLevel::enter(crate::typ::tvar::Level::TOP);
    let env = Env::default();
    let open = Type::empty_tvar();
    let err_a = Type::Error(Gc::new(Type::Variant(
        literal!("A"),
        GcSlice::from_iter([]),
        Default::default(),
    )));
    let union = Type::Set(GcSlice::from_iter([open, err_a.clone()]));
    assert!(
        !bounds::strippable(&env, &union, true)?,
        "union with open non-rigid TVar lacking NoError must not be strippable eagerly for ?"
    );
    assert!(
        bounds::strippable(&env, &union, false)?,
        "union with open non-rigid TVar must remain strippable eagerly for $"
    );
    let written = {
        let _w = crate::typ::tvar::AtLevel::enter(crate::typ::tvar::Level::Written);
        crate::typ::TVar::empty_named(literal!("w"))
    };
    let written_union =
        Type::Set(GcSlice::from_iter([Type::TVar(written), err_a.clone()]));
    assert!(
        !bounds::strippable(&env, &written_union, true)?,
        "union with Level::Written TVar lacking NoError must not be strippable eagerly for ?"
    );
    // An open TVar carrying NoError (as in `Result<'r, 'e>`) stays strippable.
    let safe = crate::typ::TVar::empty_named(literal!("r"));
    safe.add_cell_constraint(Type::Bound(crate::typ::Bound::NoError));
    let safe_union = Type::Set(GcSlice::from_iter([Type::TVar(safe), err_a.clone()]));
    assert!(
        bounds::strippable(&env, &safe_union, true)?,
        "union with open TVar carrying NoError must remain strippable"
    );
    // Deferred `bounds::strip` with `raises = true` must refuse rigid/open members
    // lacking `NoError`, while `$` (`raises = false`) accepts them.
    let rigid = crate::typ::TVar::empty_named(literal!("a"));
    let _gate = rigid.open_rigid();
    let rigid_union = Type::Set(GcSlice::from_iter([Type::TVar(rigid), err_a]));
    let err = bounds::strip(&env, &rigid_union, true)
        .expect_err("bounds::strip must refuse rigid TVar without NoError when raising");
    assert!(
        format!("{err:#}").contains("declare 'a: NoError"),
        "unexpected error: {err:#}"
    );
    assert!(bounds::strip(&env, &rigid_union, false).is_ok());
    Ok(())
}

#[test]
fn raised_payload_expands_filled_type_app() -> Result<()> {
    let env = Env::default();
    let err_ctor = Type::Error(Gc::new(Type::Hole));
    let tag = Type::Variant(literal!("Boom"), GcSlice::from_iter([]), Default::default());
    let app = Type::App(Gc::new(err_ctor), Gc::new(tag.clone()));
    let payload = super::raised_payload(&env, &app)?;
    assert_eq!(payload, Some(tag));
    Ok(())
}

#[test]
fn catch_image_roundtrips_scoped_written_type() -> Result<()> {
    use crate::image::{
        EncodeImage, ImageBuf, ImageDecoder, ImageEncoder, nodes::decode_node,
    };
    let mut state = crate::rt::GXRt::new_state()?;
    let scope = Scope::root();
    let top_id = ExprId::new();
    let written_ty = Type::Error(Gc::new(Type::Variant(
        literal!("E"),
        GcSlice::from_iter([]),
        Default::default(),
    )));
    let spec = Arc::new(Expr::new(
        ExprKind::Catch(Arc::new(expr::CatchExpr {
            bind: expr::Name { name: literal!("e"), at: Default::default() },
            constraint: Some(written_ty.clone()),
            handler: Arc::new(Expr::new(
                ExprKind::Constant(Value::Null),
                Default::default(),
            )),
            role: CatchRole::User,
        })),
        Default::default(),
    ));
    let ExprKind::Catch(c) = &spec.kind else { unreachable!() };
    let (node, _covered) = {
        let mut ctx = state.view();
        super::Catch::compile(
            &mut ctx,
            BitFlags::empty(),
            spec.clone(),
            &scope,
            top_id,
            c,
        )?
    };
    let mut enc = ImageEncoder::new();
    let mut buf = ImageBuf::default();
    EncodeImage::with(&mut enc, || node.image_encode(&mut buf))?;
    let counts = enc.counts();
    let offsets = enc.finish(&mut buf);
    let bytes = buf.freeze();
    let shared = ImageDecoder::new(counts, bytes.clone(), offsets)?.share();
    let mut slice: &[u8] = &bytes;
    let decoded = crate::image::DecodeImage::with(&mut shared.lock(), || {
        let mut ctx = state.view();
        decode_node(&mut ctx, &mut slice)
    })?;
    let catch = decoded.downcast_ref::<super::Catch>().expect("decoded Catch");
    assert_eq!(catch.written(), Some(&written_ty));
    Ok(())
}

#[test]
fn seq_guard_records_read_stamp_and_roundtrips_top_id() -> Result<()> {
    use crate::image::{
        EncodeImage, ImageBuf, ImageDecoder, ImageEncoder, nodes::decode_node,
    };
    let mut state = crate::rt::GXRt::new_state()?;
    let machine_top = ExprId::new();
    let top_id = ExprId::new();
    let machine_scope =
        Scope::root().with_catch((BindId::new(), machine_top), HandlerKind::Machine);
    let inner = Expr::new(ExprKind::Constant(Value::from(7i64)), Default::default());
    let spec = Arc::new(Expr::new(
        ExprKind::SeqGuard(Arc::new(inner.clone())),
        Default::default(),
    ));
    let mut guard = {
        let mut ctx = state.view();
        super::SeqGuard::compile(
            &mut ctx,
            BitFlags::empty(),
            spec,
            &machine_scope,
            top_id,
            &inner,
        )?
    };
    {
        let mut ctx = state.view();
        let cycle = ctx.rt.cycle();
        let _ = guard.update(&mut ctx);
        let sg = guard.downcast_ref::<super::SeqGuard>().expect("SeqGuard");
        assert!(sg.read.read_in(cycle), "SeqGuard::update must stamp ReadStamp");
        assert_eq!(sg.top_id, top_id);
    }
    let mut enc = ImageEncoder::new();
    let mut buf = ImageBuf::default();
    EncodeImage::with(&mut enc, || -> Result<(), PackError> {
        guard.image_encode(&mut buf)?;
        top_id.encode(&mut buf)
    })?;
    let counts = enc.counts();
    let offsets = enc.finish(&mut buf);
    let bytes = buf.freeze();
    let shared = ImageDecoder::new(counts, bytes.clone(), offsets)?.share();
    let mut slice: &[u8] = &bytes;
    let (decoded, expected_top) =
        crate::image::DecodeImage::with(&mut shared.lock(), || {
            let mut ctx = state.view();
            let node = decode_node(&mut ctx, &mut slice)?;
            let expected = ExprId::decode(&mut slice)?;
            Ok::<_, PackError>((node, expected))
        })?;
    let sg = decoded.downcast_ref::<super::SeqGuard>().expect("decoded SeqGuard");
    assert_eq!(sg.top_id, expected_top);
    assert_ne!(sg.top_id, sg.handler.id().1);
    assert_ne!(sg.top_id, sg.spec.id);
    Ok(())
}
