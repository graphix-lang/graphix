use super::*;
use crate::{
    image::{
        self, DecodeImage, EncodeImage, ImageDecoder, ImageEncoder, nodes::encode_nodes,
    },
    rt::GXRt,
};
use compact_str::CompactString;

#[test]
fn block_and_runs_decode_reject_oob_catches_and_ranges() {
    let decode_block = |catches: &[usize], planned: Option<&[(u32, u32)]>| {
        let mut enc = ImageEncoder::new();
        let mut buf = ImageBuf::default();
        let child = Nop::new(Type::Bottom);
        EncodeImage::with(&mut enc, || -> Result<(), PackError> {
            false.encode(&mut buf)?;
            Option::<ModPath>::None.encode(&mut buf)?;
            NOP.encode(&mut buf)?;
            encode_nodes(&[child], &mut buf)?;
            image::slice_encode(catches, &mut buf)?;
            planned.map(|p| p.to_vec()).encode(&mut buf)
        })
        .expect("encode block");
        let body_len = buf.len();
        let counts = enc.counts();
        let offsets = enc.finish(&mut buf);
        let bytes = buf.freeze();
        let shared =
            ImageDecoder::new(counts, bytes.clone(), offsets).expect("decoder").share();
        let mut state = GXRt::new_state().expect("state");
        let mut dec = shared.lock();
        DecodeImage::with(&mut dec, || {
            let mut slice = &bytes[..body_len];
            Block::image_decode(&mut state.view(), &mut slice)
        })
    };

    assert!(decode_block(&[0], Some(&[(0, 1)])).is_ok());
    assert!(matches!(decode_block(&[1], None), Err(PackError::InvalidFormat)));
    assert!(matches!(decode_block(&[0, 0], None), Err(PackError::InvalidFormat)));
    assert!(matches!(decode_block(&[], Some(&[(0, 2)])), Err(PackError::InvalidFormat)));
    assert!(matches!(decode_block(&[], Some(&[(1, 0)])), Err(PackError::InvalidFormat)));
}

#[test]
fn delivered_view_birth_promotes_stale_and_step_preserves_moved() {
    let stale = TagValue::stale(Value::I64(10));
    let moved = TagValue::tagged(Value::I64(10), Tag::MOVED);
    let stale_bot = TagValue::phantom();
    let moved_bot = TagValue::tagged(Value::Null, Tag::STALE_BOTTOM.moved_if(true));
    let ev = |view| {
        let mut e = crate::Event::new();
        e.view = view;
        e
    };

    let birth = ev(View::Birth);
    assert_eq!(delivered_view(&birth, &stale).tag(), Tag::FIRED);
    assert_eq!(delivered_view(&birth, &moved).tag(), Tag::FIRED);
    assert_eq!(delivered_view(&birth, &stale_bot).tag(), Tag::STALE_BOTTOM);
    assert_eq!(delivered_view(&birth, &moved_bot).tag(), Tag::STALE_BOTTOM);

    let step = ev(View::Step);
    assert_eq!(delivered_view(&step, &stale).tag(), Tag::STALE);
    assert_eq!(delivered_view(&step, &moved).tag(), Tag::MOVED);
    assert_eq!(delivered_view(&step, &moved_bot).tag(), Tag::STALE_BOTTOM.moved_if(true));
    assert_eq!(delivered_view(&ev(View::Wake), &moved).tag(), Tag::MOVED);
    assert_eq!(delivered_view(&ev(View::Cycle), &moved).tag(), Tag::MOVED);
}

#[test]
fn block_delete_clears_scope_names() {
    let mut state = GXRt::new_state().expect("new_state");
    let block_scope = ModPath(ModPath::root().append("$b1"));
    let sub_scope = ModPath(block_scope.0.append("inner"));
    state
        .cx
        .env
        .import(
            &sub_scope,
            "x",
            crate::env::ImportEntry {
                scope: ModPath::root(),
                name: CompactString::from("x"),
                keyword_anchored: false,
                pos: Default::default(),
                ori: Default::default(),
                name_at: Default::default(),
                used: Default::default(),
            },
            false,
        )
        .expect("import");
    assert!(state.cx.env.names.contains_key(&sub_scope));
    let mut block = Block::with(
        false,
        Some(block_scope),
        NOP.clone(),
        Box::default(),
        Box::default(),
        Runs::default(),
    );
    let mut ctx = state.view();
    block.delete(&mut ctx);
    assert!(!ctx.env.names.contains_key(&sub_scope));
}
