use super::*;
use crate::rt::GXRt;

#[test]
fn second_read_registration_is_refused() {
    let state = GXRt::new_state().expect("new_state");
    let image =
        state.write_registration(&[], &Scope::root(), None).expect("write_registration");
    let mut target = GXRt::new_state().expect("target new_state");
    let first = target.view().read_registration(image.clone());
    assert!(first.is_ok(), "first read_registration failed: {:?}", first.err());
    let defs_after_first = target.lambda_defs.len();
    let second = target.view().read_registration(image);
    assert!(
        matches!(second, Err(PackError::Application(NOT_QUIESCENT))),
        "expected NOT_QUIESCENT on second read_registration, got {:?}",
        second.err()
    );
    assert_eq!(target.lambda_defs.len(), defs_after_first);
}

#[test]
fn restored_defs_decode_body_spec_and_share_lazily() {
    use crate::{
        CFlag,
        expr::{Origin, parser},
        node::lambda::DefOrigin,
    };
    use enumflags2::BitFlags;

    let src = "{ \
         let f = |x: i64| { let a = x + 1; let b = a + 2; b }; \
         let g = |y: i64| { let c = y * 3; c }; \
         (f, g) \
         }";
    let exprs = parser::parse(Origin::unspecified(src)).expect("parse");
    let expr = exprs[0].clone();
    let mut state = GXRt::new_state().expect("new_state");
    let scope = Scope::root();
    let flags = BitFlags::from_flag(CFlag::FusionDisabled);
    let mut node =
        crate::compile(&mut state.view(), flags, &scope, expr).expect("compile");
    crate::check_and_fuse(&mut state.view(), flags, &mut node).expect("check_and_fuse");
    let root_id = node.spec().id;
    let image = state
        .write_registration(&[(root_id, &node)], &scope, None)
        .expect("write_registration");

    let mut target = GXRt::new_state().expect("target new_state");
    let reg = target.view().read_registration(image).expect("read_registration");
    assert_eq!(reg.nodes.len(), 1);
    if let crate::NodeView::Block(b) = reg.nodes[0].1.view() {
        assert!(!b.spec.is_loaded(), "restored Block spec decoded eagerly");
        for child in b.children.iter() {
            if let crate::NodeView::Bind(bind) = child.view() {
                assert!(!bind.spec.is_loaded(), "restored Bind spec decoded eagerly");
            }
        }
    }

    let defs: Vec<&LambdaDef> = target
        .lambda_defs
        .iter()
        .filter_map(|(_, v)| v.downcast_ref::<LambdaDef>())
        .collect();
    assert_eq!(defs.len(), 2, "expected f and g in restored lambda_defs");
    for def in &defs {
        let _ = (def.is_builtin(), def.is_collection(), def.builtin_name());
        let DefOrigin::Source { data, .. } = &def.origin else {
            panic!("expected source def");
        };
        assert!(!data.is_loaded(), "restored def source decoded eagerly");
        assert!(!def.shared.is_loaded(), "restored def BodyShare decoded eagerly");
        assert!(!def.table.is_loaded(), "restored def DefTables decoded eagerly");
    }

    // Formatting one definition decodes only that definition's source payload.
    let printed = format!("{:?}", defs[0]);
    assert!(printed.contains("i64"), "unexpected printed def: {printed}");
    let DefOrigin::Source { data: d0, .. } = &defs[0].origin else { unreachable!() };
    let DefOrigin::Source { data: d1, .. } = &defs[1].origin else { unreachable!() };
    assert!(d0.is_loaded(), "printed def should decode its source");
    assert!(!defs[0].shared.is_loaded(), "printing should not decode BodyShare");
    assert!(!defs[0].table.is_loaded(), "printing should not decode DefTables");
    assert!(!d1.is_loaded(), "unprinted sibling def should remain unloaded");
    assert!(
        !defs[1].shared.is_loaded(),
        "unprinted sibling share should remain unloaded"
    );

    // Re-imaging a partially-decoded restored session succeeds cleanly.
    let node_refs: Vec<(ExprId, &Node)> =
        reg.nodes.iter().map(|(id, n)| (*id, n)).collect();
    let image2 = target
        .write_registration(&node_refs, &scope, None)
        .expect("second write_registration");
    let mut target2 = GXRt::new_state().expect("target2 new_state");
    let mut reg2 =
        target2.view().read_registration(image2).expect("second read_registration");
    // Cycle-0 birth of restored definitions must not force uncalled
    // `DefTable`s to decode.
    for (_, n) in &mut reg2.nodes {
        let _ = n.update(&mut target2.view());
    }
    for (_, v) in target2.lambda_defs.iter() {
        if let Some(def) = v.downcast_ref::<LambdaDef>() {
            assert!(
                !def.table.is_loaded(),
                "cycle-0 Lambda::update decoded DefTable eagerly"
            );
        }
    }
}

#[tokio::test]
async fn failed_read_registration_rolls_back_def_assertions_and_static_callees_joins() {
    use crate::{
        CFlag,
        expr::{Origin, VfsEntry, VfsResolver, parser},
    };
    use arcstr::literal;
    use enumflags2::BitFlags;

    let files: crate::expr::Resolvers =
        std::sync::Arc::from_iter([VfsResolver::new(ahash::AHashMap::from_iter([
            (
                netidx_core::path::Path::from("/m.gxi"),
                VfsEntry::from(literal!("val x: i64")),
            ),
            (
                netidx_core::path::Path::from("/m.gx"),
                VfsEntry::from(literal!("let x = 1")),
            ),
        ]))]);
    let src = "{ mod m; #[sync] let f = |n: i64| -> i64 n + m::x; f(1); \"SENTINEL_CORRUPT_ME\" }";
    let raw_expr = parser::parse(Origin::unspecified(src)).expect("parse")[0].clone();
    let expr = raw_expr.resolve_modules(&files, None).await.expect("resolve");
    let mut state = GXRt::new_state().expect("new_state");
    let scope = Scope::root();
    let flags = BitFlags::from_flag(CFlag::FusionDisabled);
    let mut node =
        crate::compile(&mut state.view(), flags, &scope, expr).expect("compile");
    crate::check_and_fuse(&mut state.view(), flags, &mut node).expect("check_and_fuse");
    assert!(
        !state.def_assertions.lock().is_empty(),
        "#[sync] must record a DefAssertion"
    );
    assert!(
        state.static_callees.joined_len() > 0,
        "module interface must record a StaticCallees join"
    );
    let root_id = node.spec().id;
    let image = state
        .write_registration(&[(root_id, &node)], &scope, None)
        .expect("write_registration");

    // Corrupt the trailing sibling Constant node inside the Block so
    // `restore_tables` and `Module::image_decode` both succeed before
    // `Block::image_decode` errors and drops `Module` without `delete()`.
    let mut raw = image.to_vec();
    let sentinel = b"SENTINEL_CORRUPT_ME";
    let at = raw
        .windows(sentinel.len())
        .position(|w| w == sentinel)
        .expect("sentinel string in Constant body");
    // The byte immediately before the UTF-8 payload is its length varint (19);
    // overwriting it and the first sentinel bytes with invalid UTF-8 / huge len
    // fails Constant::image_decode cleanly.
    assert_eq!(raw[at - 1], sentinel.len() as u8);
    raw[at] = 0xff;
    raw[at + 1] = 0xfe;
    image::seal(&mut raw, MAGIC.len() + 1);
    let bad_image = Bytes::from(raw);

    let mut target = GXRt::new_state().expect("target new_state");
    let res = target.view().read_registration(bad_image);
    assert!(res.is_err(), "corrupt body must fail read_registration");
    assert!(
        target.def_assertions.lock().is_empty(),
        "failed read_registration leaked def_assertions: {:?}",
        *target.def_assertions.lock()
    );
    assert_eq!(
        target.static_callees.joined_len(),
        0,
        "failed read_registration leaked static_callees joins"
    );
}

#[test]
#[should_panic(expected = "after its image decoder dropped")]
fn a_restored_spec_read_after_its_decoder_dropped_panics() {
    use crate::image::{ImagedSpec, LazySpec};
    use std::sync::{OnceLock, Weak};

    let spec = LazySpec::Imaged(Box::new(ImagedSpec {
        expr: OnceLock::new(),
        decoder: Weak::new(),
        ord: 0,
    }));
    spec.get_arc();
}

#[test]
fn lazy_spec_try_get_arc_and_oob_ordinal_return_pack_error() {
    use crate::image::{DecodeImage, ImageBuf, ImageEncoder, ImagedSpec, LazySpec};
    use netidx_core::pack::encode_varint;
    use std::sync::{OnceLock, Weak};

    let dead = LazySpec::Imaged(Box::new(ImagedSpec {
        expr: OnceLock::new(),
        decoder: Weak::new(),
        ord: 0,
    }));
    assert!(dead.try_get_arc().is_err(), "dropped decoder must return PackError");

    // Out-of-bounds object ordinal during LazySpec::decode must return PackError.
    let mut enc = ImageEncoder::new();
    let mut heap_buf = ImageBuf::with_capacity(0);
    let offsets = enc.finish(&mut heap_buf);
    let mut raw = ImageBuf::with_capacity(0);
    encode_varint(999, &mut raw); // OOB ordinal
    let raw_bytes = raw.freeze();
    let mut dec =
        crate::image::ImageDecoder::new(enc.counts(), heap_buf.freeze(), offsets)
            .expect("decoder");
    let mut slice = &raw_bytes[..];
    let res = DecodeImage::with(&mut dec, || LazySpec::decode(&mut slice));
    assert!(res.is_err(), "OOB ordinal must fail LazySpec::decode");
}

#[test]
fn registration_format_rejects_previous_version() {
    assert!(
        REGISTRATION_FORMAT >= 140,
        "REGISTRATION_FORMAT must be bumped past 139, got {REGISTRATION_FORMAT}"
    );
    let state = GXRt::new_state().expect("new_state");
    let image =
        state.write_registration(&[], &Scope::root(), None).expect("write_registration");
    let mut old = image.to_vec();
    assert_eq!(old[MAGIC.len()], REGISTRATION_FORMAT);
    old[MAGIC.len()] = 139;
    image::seal(&mut old, MAGIC.len() + 1);
    let mut target = GXRt::new_state().expect("target new_state");
    let err = target
        .view()
        .read_registration(Bytes::from(old))
        .err()
        .expect("format 139 image must be rejected");
    assert!(
        matches!(err, PackError::InvalidFormat),
        "expected InvalidFormat for old version, got {err:?}"
    );
}
