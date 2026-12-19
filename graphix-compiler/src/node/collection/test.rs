use super::*;
use crate::{
    image::{DecodeImage, EncodeImage, ImageDecoder, ImageEncoder},
    node::Nop,
    rt::GXRt,
    typ::{FnArgKind, FnArgType},
};

fn fn_of_arity(n: usize) -> TypArc<FnType> {
    TypArc::new(FnType {
        args: TypSlice::from_iter((0..n).map(|_| FnArgType {
            kind: FnArgKind::Positional { name: None },
            typ: Type::Bottom,
        })),
        ..FnType::default()
    })
}

#[test]
fn collection_decode_rejects_mismatched_element_and_callback_arities() {
    let decode_map = |elem_n: usize, cb_arity: usize| -> Result<Node, PackError> {
        let mut enc = ImageEncoder::new();
        let mut buf = ImageBuf::default();
        let nop = Nop::new(Type::Bottom);
        let types: ArgTypes = (0..elem_n).map(|_| Type::Bottom).collect();
        let ids: ArgIds = (0..elem_n).map(|_| BindId::new()).collect();
        let cb = Callback::with(
            Scope::root(),
            BindId::new(),
            fn_of_arity(cb_arity),
            ExprId::new(),
            None,
            None,
        );
        EncodeImage::with(&mut enc, || -> Result<(), PackError> {
            nop.image_encode(&mut buf)?;
            nop.image_encode(&mut buf)?;
            encode_elements(&types, &ids, &mut buf)?;
            crate::node::NOP.encode(&mut buf)?;
            Type::Bottom.encode(&mut buf)?;
            true.encode(&mut buf)?;
            cb.image_encode(&mut buf)
        })
        .expect("encode mapq");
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
            MapQ::<ValArray>::image_decode(
                CollectionIntrinsic::Map(MapOp::Map, Flavor::Array),
                &mut state.view(),
                &mut slice,
            )
        })
    };

    let decode_fold = |elem_n: usize, cb_arity: usize| -> Result<Node, PackError> {
        let mut enc = ImageEncoder::new();
        let mut buf = ImageBuf::default();
        let nop = Nop::new(Type::Bottom);
        let types: ArgTypes = (0..elem_n).map(|_| Type::Bottom).collect();
        let ids: ArgIds = (0..elem_n).map(|_| BindId::new()).collect();
        let cb = Callback::with(
            Scope::root(),
            BindId::new(),
            fn_of_arity(cb_arity),
            ExprId::new(),
            None,
            None,
        );
        EncodeImage::with(&mut enc, || -> Result<(), PackError> {
            nop.image_encode(&mut buf)?;
            nop.image_encode(&mut buf)?;
            nop.image_encode(&mut buf)?;
            encode_elements(&types, &ids, &mut buf)?;
            BindId::new().encode(&mut buf)?;
            crate::node::NOP.encode(&mut buf)?;
            Type::Bottom.encode(&mut buf)?;
            cb.image_encode(&mut buf)?;
            Type::Bottom.encode(&mut buf)
        })
        .expect("encode foldq");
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
            FoldQ::<ValArray>::image_decode(
                CollectionIntrinsic::Fold(Flavor::Array),
                &mut state.view(),
                &mut slice,
            )
        })
    };

    assert!(decode_map(1, 1).is_ok());
    assert!(matches!(decode_map(0, 0), Err(PackError::InvalidFormat)));
    assert!(matches!(decode_map(2, 2), Err(PackError::InvalidFormat)));
    assert!(matches!(decode_map(1, 0), Err(PackError::InvalidFormat)));
    assert!(matches!(decode_map(1, 2), Err(PackError::InvalidFormat)));

    assert!(decode_fold(1, 2).is_ok());
    assert!(matches!(decode_fold(0, 1), Err(PackError::InvalidFormat)));
    assert!(matches!(decode_fold(1, 1), Err(PackError::InvalidFormat)));
    assert!(matches!(decode_fold(1, 3), Err(PackError::InvalidFormat)));
}

#[test]
fn delete_cleans_prototype_bind_reads() {
    let mut state = GXRt::new_state().expect("new_state");
    let map_proto_id = BindId::new();
    let fold_acc_id = BindId::new();
    let fold_elem_id = BindId::new();
    let mut map = MapQ::<ValArray>::with(
        MapQBase::with(
            Nop::new(Type::Bottom),
            Nop::new(Type::Bottom),
            MapOp::Map,
            Flavor::Array,
            smallvec![Type::Bottom],
            smallvec![map_proto_id],
            crate::node::NOP.clone(),
            Type::Bottom,
            false,
        ),
        Callback::with(
            Scope::root(),
            BindId::new(),
            fn_of_arity(1),
            ExprId::new(),
            None,
            None,
        ),
    );
    let mut fold = FoldQ::<ValArray>::with(
        FoldQBase::with(
            Nop::new(Type::Bottom),
            Nop::new(Type::Bottom),
            Nop::new(Type::Bottom),
            Flavor::Array,
            smallvec![Type::Bottom],
            fold_acc_id,
            smallvec![fold_elem_id],
            crate::node::NOP.clone(),
            Type::Bottom,
        ),
        Callback::with(
            Scope::root(),
            BindId::new(),
            fn_of_arity(2),
            ExprId::new(),
            None,
            None,
        ),
        Type::Bottom,
    );
    {
        let mut reads = state.cx.bind_reads.lock();
        reads.insert(map_proto_id, crate::analysis::BindReads::default());
        reads.insert(fold_acc_id, crate::analysis::BindReads::default());
        reads.insert(fold_elem_id, crate::analysis::BindReads::default());
    }
    map.delete(&mut state.view());
    fold.delete(&mut state.view());
    let reads = state.cx.bind_reads.lock();
    assert!(!reads.contains_key(&map_proto_id));
    assert!(!reads.contains_key(&fold_acc_id));
    assert!(!reads.contains_key(&fold_elem_id));
}
