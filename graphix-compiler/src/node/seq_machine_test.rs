use super::*;
use crate::{
    CFlag, Scope,
    expr::{Origin, parser},
    image::{DecodeImage, EncodeImage, ImageDecoder, ImageEncoder},
    node::bind::Ref,
    rt::GXRt,
};
use arcstr::literal;
use enumflags2::BitFlags;

#[test]
fn seq_machine_decode_rejects_oob_next_and_same_cycle_loops() {
    let mut state = GXRt::new_state().expect("state");
    let bind_expr = parser::parse(Origin::unspecified("let x = 1")).expect("parse");
    let flags = BitFlags::from_flag(CFlag::FusionDisabled);
    let bind0 =
        crate::compile(&mut state.view(), flags, &Scope::root(), bind_expr[0].clone())
            .expect("compile bind0");
    let bind1 =
        crate::compile(&mut state.view(), flags, &Scope::root(), bind_expr[0].clone())
            .expect("compile bind1");
    let pc_bind = BindId::new();
    let pc = Ref::new(
        &mut state.cx,
        pc_bind,
        Type::Bottom,
        ExprId::new(),
        crate::node::NOP.clone(),
    );

    let roundtrip = |specs: &[(Option<u64>, bool, &[usize])]| -> Result<Node, PackError> {
        let mut enc = ImageEncoder::new();
        let mut buf = ImageBuf::default();
        EncodeImage::with(&mut enc, || -> Result<(), PackError> {
            crate::node::NOP.encode(&mut buf)?;
            ExprId::new().encode(&mut buf)?;
            pc.image_encode(&mut buf)?;
            encode_varint(specs.len() as u64, &mut buf);
            for (i, &(next, same_cycle, catches)) in specs.iter().enumerate() {
                literal!("S").encode(&mut buf)?;
                false.encode(&mut buf)?;
                let node = if i % 2 == 0 { &bind0 } else { &bind1 };
                encode_varint(1, &mut buf);
                node.image_encode(&mut buf)?;
                crate::image::slice_encode(catches, &mut buf)?;
                0u64.encode(&mut buf)?;
                next.encode(&mut buf)?;
                same_cycle.encode(&mut buf)?;
            }
            encode_varint(0, &mut buf);
            Ok(())
        })
        .expect("encode seq_machine");
        let body_len = buf.len();
        let counts = enc.counts();
        let offsets = enc.finish(&mut buf);
        let bytes = buf.freeze();
        let shared =
            ImageDecoder::new(counts, bytes.clone(), offsets).expect("decoder").share();
        let mut target = GXRt::new_state().expect("target");
        let mut dec = shared.lock();
        DecodeImage::with(&mut dec, || {
            let mut slice = &bytes[..body_len];
            SeqMachine::image_decode(&mut target.view(), &mut slice)
        })
    };

    // Cross-cycle loop (same_cycle = false on back-edge) is valid.
    assert!(roundtrip(&[(Some(1), true, &[]), (Some(0), false, &[])]).is_ok());

    // OOB next index must be rejected.
    assert!(matches!(
        roundtrip(&[(Some(2), false, &[]), (None, false, &[])]),
        Err(PackError::InvalidFormat)
    ));

    // Same-cycle self-loop must be rejected.
    assert!(matches!(roundtrip(&[(Some(0), true, &[])]), Err(PackError::InvalidFormat)));

    // Same-cycle 2-step cycle must be rejected.
    assert!(matches!(
        roundtrip(&[(Some(1), true, &[]), (Some(0), true, &[])]),
        Err(PackError::InvalidFormat)
    ));

    // OOB catch index inside a step must be rejected.
    assert!(matches!(roundtrip(&[(None, false, &[1])]), Err(PackError::InvalidFormat)));
}
