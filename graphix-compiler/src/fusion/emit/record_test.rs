use super::*;
use bytes::BytesMut;

fn reloc(offset: u32, kind: Reloc) -> RecordReloc {
    RecordReloc { offset, kind, target: RelocTarget::Owner, addend: 0 }
}

fn relocs(rs: &[RecordReloc], len: usize) -> Result<Vec<RecordReloc>, PackError> {
    let mut buf = BytesMut::new();
    rs.to_vec().encode(&mut buf)?;
    relocs_decode(&mut buf.freeze(), len)
}

/// A corrupt record's relocations and align fail the read.
#[test]
fn corrupt_layouts_are_refused() {
    let (native, foreign) = match cfg!(target_arch = "x86_64") {
        true => (Reloc::X86CallPCRel4, Reloc::Arm64Call),
        false => (Reloc::Arm64Call, Reloc::X86CallPCRel4),
    };
    assert!(relocs(&[reloc(0, Reloc::Abs8), reloc(8, native)], 12).is_ok());
    for bad in [
        reloc(5, Reloc::Abs8),
        reloc(9, native),
        reloc(u32::MAX, Reloc::Abs4),
        reloc(0, foreign),
        reloc(0, Reloc::X86CallPLTRel4),
        reloc(0, Reloc::X86GOTPCRel4),
    ] {
        assert!(relocs(&[reloc(0, Reloc::Abs4), bad.clone()], 12).is_err(), "{bad:?}");
    }
    let align = |a: u64| {
        let mut buf = BytesMut::new();
        encode_varint(a, &mut buf);
        align_decode(&mut buf.freeze())
    };
    assert!(align(1).is_ok() && align(16).is_ok() && align(4096).is_ok());
    for bad in [0, 3, 24, 8192, u64::MAX] {
        assert!(align(bad).is_err(), "{bad}");
    }
    let mut bomb = BytesMut::new();
    encode_varint(u64::MAX, &mut bomb);
    assert!(matches!(
        relocs_decode(&mut bomb.freeze(), 16),
        Err(PackError::InvalidFormat)
    ));
}

#[test]
fn corrupt_io_and_construct_sites_are_rejected_and_deep_records_drop_iteratively() {
    use crate::{
        expr::ModPath,
        fusion::kernel_abi::KernelSig,
        image::{DecodeImage, EncodeImage, ImageBuf, ImageDecoder, ImageEncoder},
        typ::Type,
    };
    use netidx_value::Typ;
    use std::sync::atomic::AtomicU64;

    // Forged IO_SITE naming a builtin not in Restored::io_builtins must fail decode.
    let mut enc = ImageEncoder::new();
    let mut buf = ImageBuf::default();
    EncodeImage::with(&mut enc, || -> Result<(), PackError> {
        encode_varint(1, &mut buf); // 1 const
        buf.put_u8(tag::IO_SITE);
        arcstr::literal!("sync_only_builtin").encode(&mut buf)?;
        Ok(())
    })
    .unwrap();
    let body_len = buf.len();
    let counts = enc.counts();
    let offsets = enc.finish(&mut buf);
    let bytes = buf.freeze();
    let mut dec = ImageDecoder::new(counts, bytes.clone(), offsets).unwrap();
    let res = DecodeImage::with(&mut dec, || consts_decode(&mut &bytes[..body_len]));
    assert!(matches!(res, Err(PackError::InvalidFormat)));

    // Forged CONSTRUCT_SITE with a non-Abstract type must fail decode.
    let mut enc = ImageEncoder::new();
    let mut buf = ImageBuf::default();
    EncodeImage::with(&mut enc, || -> Result<(), PackError> {
        encode_varint(1, &mut buf);
        buf.put_u8(tag::CONSTRUCT_SITE);
        Type::Primitive(Typ::I64.into()).encode(&mut buf)?;
        ModPath::root().encode(&mut buf)?;
        arcstr::literal!("NotAbstract").encode(&mut buf)?;
        Ok(())
    })
    .unwrap();
    let body_len = buf.len();
    let counts = enc.counts();
    let offsets = enc.finish(&mut buf);
    let bytes = buf.freeze();
    let mut dec = ImageDecoder::new(counts, bytes.clone(), offsets).unwrap();
    let res = DecodeImage::with(&mut dec, || consts_decode(&mut &bytes[..body_len]));
    assert!(matches!(res, Err(PackError::InvalidFormat)));

    // Deeply nested BodyRecord chain drops iteratively without stack overflow.
    let sig = Arc::new(KernelSig {
        fn_name: arcstr::literal!("test"),
        params: Vec::new(),
        return_type: Type::Bottom,
        has_tail_loop: false,
        skipped_args: Vec::new(),
        tail_invariant: Vec::new(),
        site_block_words: AtomicU64::new(0),
    });
    let mut rec = Arc::new(BodyRecord {
        kind: RecordKind::Thunk,
        label: arcstr::literal!("leaf"),
        bytes: Box::from([0xC3]),
        align: 1,
        relocs: Vec::new(),
        callees: Vec::new(),
        kernel: sig.clone(),
    });
    for _ in 0..5_000 {
        rec = Arc::new(BodyRecord {
            kind: RecordKind::Wrapper,
            label: arcstr::literal!("node"),
            bytes: Box::from([0xC3]),
            align: 1,
            relocs: Vec::new(),
            callees: vec![rec],
            kernel: sig.clone(),
        });
    }
    drop(rec);
}
