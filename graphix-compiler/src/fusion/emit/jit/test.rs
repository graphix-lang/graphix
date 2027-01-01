use super::{
    generation::{JIT_ARENA_MAX, arena_limits, arena_sizes_up_to},
    *,
};
use crate::{
    BindId,
    expr::ExprId,
    fusion::{
        emit::record::{RecordReloc, RelocTarget},
        lowering::RegionLayout,
    },
    typ::{AbstractId, Type},
};
use arcstr::literal;
use cranelift_codegen::{binemit::Reloc, ir::LibCall};
use netidx_value::Typ;
use nohash::IntMap;

fn record(
    kind: RecordKind,
    target: Option<RelocTarget>,
    callees: Vec<Arc<BodyRecord>>,
) -> Arc<BodyRecord> {
    let relocs = target
        .into_iter()
        .map(|target| RecordReloc { offset: 0, kind: Reloc::Abs8, target, addend: 0 })
        .collect();
    let kernel = Arc::new(KernelSig {
        fn_name: literal!("t"),
        params: vec![],
        return_type: Type::Primitive(Typ::I64.into()),
        has_tail_loop: false,
        skipped_args: vec![],
        tail_invariant: vec![],
        site_block_words: Default::default(),
    });
    let bytes = vec![0u8; 16].into_boxed_slice();
    Arc::new(BodyRecord {
        kind,
        label: literal!("t"),
        bytes,
        align: 16,
        relocs,
        callees,
        kernel,
    })
}

#[test]
fn exhaustion_tries_fresh_arenas_up_to_the_colocated_range() {
    assert_eq!(arena_sizes(JIT_ARENA_MAX).collect::<Vec<_>>(), [JIT_ARENA_MAX]);
    let (r_x64, max_x64) = arena_limits(false);
    assert_eq!(
        arena_sizes_up_to(r_x64, max_x64).collect::<Vec<_>>(),
        [r_x64, 2 * r_x64, 4 * r_x64, max_x64]
    );
    let (r_arm, max_arm) = arena_limits(true);
    assert_eq!(arena_sizes_up_to(r_arm, max_arm).collect::<Vec<_>>(), [r_arm, max_arm]);
}

#[test]
fn aarch64_arena_limits_stay_within_bl_reach() {
    const BL_REACH: usize = 128 * 1024 * 1024;
    let (reserve, max) = arena_limits(true);
    assert!(reserve <= max);
    assert!(max <= BL_REACH);
    let align_up = |n: usize, page: usize| (n + page - 1) & !(page - 1);
    for page in [4 * 1024, 16 * 1024, 64 * 1024] {
        for sz in arena_sizes_up_to(reserve, max) {
            assert!(
                align_up(sz, page) <= BL_REACH,
                "size {sz} aligned to page {page} exceeds ±128 MiB BL reach"
            );
        }
        for n in [page, max - 1, max] {
            assert!(
                align_up(n, page) <= BL_REACH,
                "override {n} aligned to page {page} exceeds ±128 MiB BL reach"
            );
        }
    }
}

/// An allocation the arena refuses for a reason other than room
/// reports that reason, and no fresh arena is tried for it.
#[test]
fn an_arena_refusal_is_not_exhaustion() {
    let mut jit = Jit::new().unwrap();
    let mut wrapper = record(RecordKind::Wrapper, None, vec![]);
    Arc::get_mut(&mut wrapper).unwrap().align = 1 << 30;
    let Err(e) = jit.install(&[wrapper]) else { panic!("the install succeeded") };
    assert!(!e.chain().any(|c| c.is::<ArenaExhausted>()), "{e:#}");
    assert!(format!("{e:#}").contains("unsupported jit alignment"), "{e:#}");
    assert_eq!(jit.retired(), 1);
}

/// An install that failed after defining a body's thunk, whose
/// relocation names the body it never defined, leaves nothing a
/// later install finalizes, even when no fresh generation can be
/// reserved at once.
#[test]
fn no_install_goes_into_a_failed_generation() {
    let mut jit = Jit::new().unwrap();
    let reserve = jit.arena;
    jit.arena = 1 << 62;
    let thunk = record(RecordKind::Thunk, Some(RelocTarget::Owner), vec![]);
    let kind = RecordKind::Kernel { consts: vec![], thunk: Some(thunk), chunks: vec![] };
    let body = record(kind, Some(RelocTarget::Const(0)), vec![]);
    let failing = record(RecordKind::Wrapper, None, vec![body]);
    assert!(jit.install(&[failing]).is_err());
    let wrapper = record(RecordKind::Wrapper, None, vec![]);
    assert!(jit.install(&[wrapper.clone()]).is_err(), "a 2^62 byte arena was reserved");
    jit.arena = reserve;
    let (ptrs, _) = jit.install(&[wrapper]).unwrap();
    assert!(!ptrs[0].is_null());
}

#[test]
fn wrapped_kernel_decode_rejects_corrupt_kind_caps_and_layout_bounds() {
    use crate::{
        fusion::kernel_abi::{
            ActivationLayout, SelfBlock, SiteAnchor, SiteLeaf, SlotRoots,
        },
        image::{DecodeImage, EncodeImage, ImageDecoder, ImageEncoder},
    };

    let roundtrip = |state_words: u64,
                     capture_slots: u64,
                     anchors: &[SiteAnchor],
                     blocks: &[SelfBlock],
                     wrapper: &Arc<BodyRecord>|
     -> Result<(WrappedKernel, Arc<KernelSig>), PackError> {
        let mut enc = ImageEncoder::new();
        let mut buf = ImageBuf::default();
        EncodeImage::with(&mut enc, || -> Result<(), PackError> {
            encode_varint(state_words, &mut buf);
            encode_varint(capture_slots, &mut buf);
            crate::image::slice_encode(anchors, &mut buf)?;
            crate::image::slice_encode(blocks, &mut buf)?;
            false.encode(&mut buf)?;
            record_encode(wrapper, &mut buf)
        })
        .expect("encode wrapped kernel");
        let body_len = buf.len();
        let counts = enc.counts();
        let offsets = enc.finish(&mut buf);
        let bytes = buf.freeze();
        let mut dec = ImageDecoder::new(counts, bytes.clone(), offsets).expect("decoder");
        let fusion = FusionCtx::new();
        DecodeImage::with(&mut dec, || {
            let mut slice = &bytes[..body_len];
            WrappedKernel::image_decode(&fusion, &mut slice)
        })
    };

    let valid_wrapper = record(RecordKind::Wrapper, None, vec![]);
    let valid_layout = Arc::new(ActivationLayout {
        words: 4,
        slots: Box::from([0]),
        slot_roots: Box::from([SlotRoots { rel: 1, own_levels: 1 }]),
        anchors: Box::from([SiteAnchor {
            rel: 2,
            own_levels: 0,
            stamp: None,
            leaf: Some(Arc::new(SiteLeaf::keys())),
        }]),
        nested: Box::from([]),
    });
    let valid_anchor = SiteAnchor {
        rel: 0,
        own_levels: 1,
        stamp: None,
        leaf: Some(Arc::new(SiteLeaf {
            stride: 4,
            anchors: Arc::from_iter([]),
            self_blocks: Arc::from_iter([SelfBlock {
                rel: 3,
                stamp: Some(0),
                layout: valid_layout.clone(),
            }]),
            key: Some(0),
        })),
    };
    let valid_block = SelfBlock { rel: 1, stamp: Some(0), layout: valid_layout.clone() };

    // Baseline valid wrapper and layout must decode cleanly.
    assert!(
        roundtrip(2, 4, &[valid_anchor.clone()], &[valid_block.clone()], &valid_wrapper)
            .is_ok()
    );

    // Non-wrapper record kinds must be refused before any WrapperFn cast.
    for bad_kind in [
        RecordKind::Thunk,
        RecordKind::Chunk { consts: vec![] },
        RecordKind::Kernel { consts: vec![], thunk: None, chunks: vec![] },
    ] {
        let bad = record(bad_kind, None, vec![]);
        assert!(
            matches!(roundtrip(0, 0, &[], &[], &bad), Err(PackError::InvalidFormat)),
            "non-wrapper record kind must be rejected"
        );
    }

    // Uncapped state_words and capture_slots must be rejected without OOM.
    assert!(matches!(
        roundtrip(1 << 40, 0, &[], &[], &valid_wrapper),
        Err(PackError::InvalidFormat)
    ));
    assert!(matches!(
        roundtrip(0, 1 << 40, &[], &[], &valid_wrapper),
        Err(PackError::InvalidFormat)
    ));

    // OOB SiteAnchor::rel/stamp and SelfBlock::rel/stamp against state_words must fail at decode.
    assert!(matches!(
        roundtrip(
            1,
            0,
            &[SiteAnchor { rel: 1, own_levels: 0, stamp: None, leaf: None }],
            &[],
            &valid_wrapper
        ),
        Err(PackError::InvalidFormat)
    ));
    assert!(matches!(
        roundtrip(
            1,
            0,
            &[SiteAnchor { rel: 0, own_levels: 0, stamp: Some(1), leaf: None }],
            &[],
            &valid_wrapper
        ),
        Err(PackError::InvalidFormat)
    ));
    assert!(matches!(
        roundtrip(
            0,
            0,
            &[],
            &[SelfBlock { rel: 0, stamp: None, layout: valid_layout.clone() }],
            &valid_wrapper
        ),
        Err(PackError::InvalidFormat)
    ));
    assert!(matches!(
        roundtrip(
            1,
            0,
            &[],
            &[SelfBlock { rel: 0, stamp: Some(1), layout: valid_layout.clone() }],
            &valid_wrapper
        ),
        Err(PackError::InvalidFormat)
    ));

    // Zero stride, OOB key, and OOB nested rels inside SiteLeaf must fail.
    let zero_stride = SiteAnchor {
        rel: 0,
        own_levels: 0,
        stamp: None,
        leaf: Some(Arc::new(SiteLeaf {
            stride: 0,
            anchors: Arc::from_iter([]),
            self_blocks: Arc::from_iter([]),
            key: None,
        })),
    };
    assert!(matches!(
        roundtrip(1, 0, &[zero_stride], &[], &valid_wrapper),
        Err(PackError::InvalidFormat)
    ));
    let bad_key = SiteAnchor {
        rel: 0,
        own_levels: 0,
        stamp: None,
        leaf: Some(Arc::new(SiteLeaf {
            stride: 3,
            anchors: Arc::from_iter([]),
            self_blocks: Arc::from_iter([]),
            key: Some(1),
        })),
    };
    assert!(matches!(
        roundtrip(1, 0, &[bad_key], &[], &valid_wrapper),
        Err(PackError::InvalidFormat)
    ));
    let bad_leaf_anchor = SiteAnchor {
        rel: 0,
        own_levels: 0,
        stamp: None,
        leaf: Some(Arc::new(SiteLeaf {
            stride: 2,
            anchors: Arc::from_iter([SiteAnchor {
                rel: 2,
                own_levels: 0,
                stamp: None,
                leaf: None,
            }]),
            self_blocks: Arc::from_iter([]),
            key: None,
        })),
    };
    assert!(matches!(
        roundtrip(1, 0, &[bad_leaf_anchor], &[], &valid_wrapper),
        Err(PackError::InvalidFormat)
    ));
    let bad_leaf_stamp = SiteAnchor {
        rel: 0,
        own_levels: 0,
        stamp: None,
        leaf: Some(Arc::new(SiteLeaf {
            stride: 2,
            anchors: Arc::from_iter([]),
            self_blocks: Arc::from_iter([SelfBlock {
                rel: 0,
                stamp: Some(2),
                layout: valid_layout.clone(),
            }]),
            key: None,
        })),
    };
    assert!(matches!(
        roundtrip(1, 0, &[bad_leaf_stamp], &[], &valid_wrapper),
        Err(PackError::InvalidFormat)
    ));
    let bad_layout = Arc::new(ActivationLayout {
        words: 1,
        slots: Box::from([1]),
        slot_roots: Box::from([]),
        anchors: Box::from([]),
        nested: Box::from([]),
    });
    assert!(matches!(
        roundtrip(
            1,
            0,
            &[],
            &[SelfBlock { rel: 0, stamp: None, layout: bad_layout }],
            &valid_wrapper
        ),
        Err(PackError::InvalidFormat)
    ));
}

#[test]
fn relocation_validation_rejects_out_of_range_and_unresolved_relocs() {
    let mut jit = Jit::new().unwrap();
    let with_reloc = |r: RecordReloc| {
        let mut w = record(RecordKind::Wrapper, None, vec![]);
        Arc::get_mut(&mut w).unwrap().relocs = vec![r];
        w
    };
    let mut cases: Vec<(&str, Arc<BodyRecord>)> = vec![
        (
            "Abs8 underflow",
            with_reloc(RecordReloc {
                offset: 0,
                kind: Reloc::Abs8,
                target: RelocTarget::Owner,
                addend: i64::MIN,
            }),
        ),
        (
            "unresolved LibCall",
            with_reloc(RecordReloc {
                offset: 0,
                kind: Reloc::Abs8,
                target: RelocTarget::LibCall(LibCall::Probestack),
                addend: 0,
            }),
        ),
    ];
    if cfg!(target_pointer_width = "64") {
        cases.push((
            "Abs4 on 64-bit",
            with_reloc(RecordReloc {
                offset: 0,
                kind: Reloc::Abs4,
                target: RelocTarget::Owner,
                addend: 0,
            }),
        ));
    }
    if cfg!(target_arch = "x86_64") {
        cases.push((
            "X86PCRel4 out of i32 range",
            with_reloc(RecordReloc {
                offset: 0,
                kind: Reloc::X86PCRel4,
                target: RelocTarget::Owner,
                addend: i64::from(i32::MAX) + 4096,
            }),
        ));
        cases.push((
            "X86CallPCRel4 isize diff overflow",
            with_reloc(RecordReloc {
                offset: 0,
                kind: Reloc::X86CallPCRel4,
                target: RelocTarget::Owner,
                addend: i64::MAX,
            }),
        ));
    }
    if cfg!(target_arch = "aarch64") {
        cases.push((
            "Aarch64AdrPrelPgHi21 out of i32 range",
            with_reloc(RecordReloc {
                offset: 0,
                kind: Reloc::Aarch64AdrPrelPgHi21,
                target: RelocTarget::Owner,
                addend: i64::from(i32::MAX) + 8192,
            }),
        ));
    }
    let mut empty = record(RecordKind::Wrapper, None, vec![]);
    Arc::get_mut(&mut empty).unwrap().bytes = Box::from([]);
    cases.push(("empty bytes", empty));

    for (label, bad) in cases {
        assert!(
            jit.install(&[bad]).is_err(),
            "{label}: invalid relocation or empty body must fail install cleanly"
        );
    }
    let ok = record(RecordKind::Wrapper, None, vec![]);
    let (ptrs, _) = jit.install(&[ok]).expect("valid install after rejections");
    assert!(!ptrs[0].is_null());
}

#[test]
fn corrupt_record_hierarchy_and_large_layouts_are_rejected() {
    use crate::{
        fusion::kernel_abi::{
            ActivationLayout, MAX_STATE_WORDS, SelfBlock, SiteAnchor, SiteLeaf,
        },
        image::{DecodeImage, EncodeImage, ImageDecoder, ImageEncoder},
    };

    let roundtrip_rec = |rec: &Arc<BodyRecord>| -> Result<Arc<BodyRecord>, PackError> {
        let mut enc = ImageEncoder::new();
        let mut buf = ImageBuf::default();
        EncodeImage::with(&mut enc, || record_encode(rec, &mut buf)).unwrap();
        let body_len = buf.len();
        let counts = enc.counts();
        let offsets = enc.finish(&mut buf);
        let bytes = buf.freeze();
        let mut dec = ImageDecoder::new(counts, bytes.clone(), offsets).unwrap();
        DecodeImage::with(&mut dec, || {
            let mut slice = &bytes[..body_len];
            record_decode(&mut slice)
        })
    };

    let kernel = record(
        RecordKind::Kernel { consts: vec![], thunk: None, chunks: vec![] },
        None,
        vec![],
    );
    let thunk = record(RecordKind::Thunk, None, vec![]);
    let chunk = record(RecordKind::Chunk { consts: vec![] }, None, vec![]);

    // Thunk with callees must be rejected.
    let bad_thunk = record(RecordKind::Thunk, None, vec![kernel.clone()]);
    assert!(matches!(roundtrip_rec(&bad_thunk), Err(PackError::InvalidFormat)));
    // Wrapper callee that is not a Kernel must be rejected.
    let bad_callee = record(RecordKind::Wrapper, None, vec![thunk.clone()]);
    assert!(matches!(roundtrip_rec(&bad_callee), Err(PackError::InvalidFormat)));
    // Kernel whose thunk is not a Thunk must be rejected.
    let bad_kernel_thunk = record(
        RecordKind::Kernel { consts: vec![], thunk: Some(chunk.clone()), chunks: vec![] },
        None,
        vec![],
    );
    assert!(matches!(roundtrip_rec(&bad_kernel_thunk), Err(PackError::InvalidFormat)));
    // Kernel whose chunk is not a Chunk must be rejected.
    let bad_kernel_chunk = record(
        RecordKind::Kernel { consts: vec![], thunk: None, chunks: vec![thunk] },
        None,
        vec![],
    );
    assert!(matches!(roundtrip_rec(&bad_kernel_chunk), Err(PackError::InvalidFormat)));

    // Oversized stride / words / site_block_words must be rejected.
    let mut leaf = Arc::new(SiteLeaf {
        stride: (MAX_STATE_WORDS as u32) + 1,
        anchors: Arc::from_iter([]),
        self_blocks: Arc::from_iter([]),
        key: None,
    });
    assert!(matches!(crate::fusion::kernel_abi::site_leaf_decode(&mut &[][..]), Err(_)));
    let mut enc = ImageEncoder::new();
    let mut buf = ImageBuf::default();
    EncodeImage::with(&mut enc, || {
        crate::fusion::kernel_abi::site_leaf_encode(&leaf, &mut buf)
    })
    .unwrap();
    let body_len = buf.len();
    let counts = enc.counts();
    let offsets = enc.finish(&mut buf);
    let bytes = buf.freeze();
    let mut dec = ImageDecoder::new(counts, bytes.clone(), offsets).unwrap();
    assert!(matches!(
        DecodeImage::with(&mut dec, || {
            crate::fusion::kernel_abi::site_leaf_decode(&mut &bytes[..body_len])
        }),
        Err(PackError::InvalidFormat)
    ));

    // Deeply nested SiteLeaf / ActivationLayout drops iteratively and roots_trees does not overflow.
    leaf = Arc::new(SiteLeaf {
        stride: 1,
        anchors: Arc::from_iter([]),
        self_blocks: Arc::from_iter([]),
        key: None,
    });
    for _ in 0..3_000 {
        let layout = Arc::new(ActivationLayout {
            words: 1,
            slots: Box::from([]),
            slot_roots: Box::from([]),
            anchors: Box::from([SiteAnchor {
                rel: 0,
                own_levels: 0,
                stamp: None,
                leaf: Some(leaf),
            }]),
            nested: Box::from([]),
        });
        leaf = Arc::new(SiteLeaf {
            stride: 1,
            anchors: Arc::from_iter([]),
            self_blocks: Arc::from_iter([SelfBlock { rel: 0, stamp: None, layout }]),
            key: None,
        });
    }
    let anchor = SiteAnchor { rel: 0, own_levels: 0, stamp: None, leaf: Some(leaf) };
    let _ = anchor.roots_trees();
    drop(anchor);
}

#[test]
fn emission_forget_evicts_scoped_retired_abstract_and_dead_handlers_and_rolls_back_attempts()
 {
    use crate::{
        LambdaId,
        fusion::{
            KernelCacheKey,
            lowering::{BodyPrint, CachedKernel, FnResolutions, QopCover, QopCoverage},
            sig_from_params,
        },
        typ::{DefFnType, FnType, Type},
    };
    use arcstr::literal;
    use smallvec::smallvec;

    let jit = Jit::new().unwrap();
    let mut em = jit.emission();
    let mk_info = |name: &'static str| {
        Arc::new(CachedKernel {
            kernel: Arc::new(sig_from_params(
                arcstr::ArcStr::from(name),
                std::iter::empty(),
                Type::Primitive(Typ::I64.into()),
            )),
            arg_types: Vec::new(),
            captures: Vec::new(),
            region_captures: Vec::new(),
            transitive_region_slots: Some(Arc::from_iter(std::iter::empty())),
            self_call: None,
            apply_sites: IntMap::default(),
        })
    };

    // 1. forget_attempt rolls back referenced, handlers, handler_tops, scoped_count, abstract_keys.
    em.attempt();
    let ab_id = LambdaId::new();
    let ab_callee = LambdaId::new();
    let ab_h = BindId::new();
    let ab_ht = ExprId::new();
    let ab_ot = ExprId::new();
    let mut ab_cov = QopCoverage::new();
    ab_cov.push(QopCover::Handled { handler: ab_h, handler_top: ab_ht, own_top: ab_ot });
    let mut ab_res = FnResolutions::new();
    ab_res.push(ab_callee.inner());
    let ab_key: KernelCacheKey = (
        ab_id,
        Arc::new(DefFnType::from_filled(FnType::default())),
        BodyPrint::from_parts(ab_cov, ab_res),
        RegionLayout::Scoped(ExprId::new().inner()),
    );
    let pos = crate::SourcePosition::default();
    let ori = Arc::new(crate::expr::Origin::default());
    let dead_abs = AbstractId::declared(
        &crate::expr::ModPath::root(),
        "AbortedAbs",
        pos,
        &ori,
        None,
    );
    em.cache_kernel(ab_key.clone(), mk_info("aborted"), smallvec![dead_abs]);
    assert!(em.mentions_def(ab_id.inner()));
    assert!(em.mentions_def(ab_callee.inner()));
    assert!(em.mentions_handler(ab_h));
    assert!(em.mentions_top(ab_ht));
    assert!(em.mentions_top(ab_ot));
    em.forget_attempt();
    assert!(em.kernel(&ab_key).is_none());
    assert!(!em.mentions_def(ab_id.inner()));
    assert!(!em.mentions_def(ab_callee.inner()));
    assert!(!em.mentions_handler(ab_h));
    assert!(!em.mentions_top(ab_ht));
    assert!(!em.mentions_top(ab_ot));
    assert!(!em.has_transient_to_evict());

    // 2. Live Exact + live handler stays; Scoped, retired AbstractId, dead handler, dead top evict.
    let persistent = LambdaId::new();
    let live_h = BindId::new();
    let live_ht = ExprId::new();
    let live_ot = ExprId::new();
    let dead_h = BindId::new();
    let dead_ht = ExprId::new();
    let dead_ot = ExprId::new();
    let dead_top_h = BindId::new();
    let dead_top_ht = ExprId::new();
    let dead_top_ot = ExprId::new();

    let mk_key = |h: Option<(BindId, ExprId, ExprId)>, layout: RegionLayout| {
        let mut cov = QopCoverage::new();
        if let Some((handler, handler_top, own_top)) = h {
            cov.push(QopCover::Handled { handler, handler_top, own_top });
        }
        (
            persistent,
            Arc::new(DefFnType::from_filled(FnType::default())),
            BodyPrint::from_parts(cov, FnResolutions::new()),
            layout,
        )
    };
    let live_key = mk_key(Some((live_h, live_ht, live_ot)), RegionLayout::empty());
    let scoped_key = mk_key(None, RegionLayout::Scoped(ExprId::new().inner()));
    let abs_key =
        mk_key(None, RegionLayout::Exact(Arc::from_iter([(BindId::new(), 0u32)])));
    let dead_h_key = mk_key(Some((dead_h, dead_ht, dead_ot)), RegionLayout::empty());
    let dead_top_key =
        mk_key(Some((dead_top_h, dead_top_ht, dead_top_ot)), RegionLayout::empty());

    let mut env = crate::env::Env::default();
    let load_scope = crate::expr::ModPath::from(["dyn_mod"]);
    let load = crate::env::LoadToken::new(
        None,
        load_scope.clone(),
        literal!("/dyn_mod#1"),
        std::iter::empty(),
        BindId::new(),
    );
    env.lexical.load = env.lexical.load.with_own(load.clone());
    let _ = env
        .deftype_in_block(
            &load_scope,
            "RetiringAbs",
            Arc::from_iter([]),
            &crate::expr::TypeDefBody::Abstract(None),
            pos,
            pos,
            ori.clone(),
        )
        .unwrap();
    let def = env
        .lookup_typedef(&load_scope, &crate::expr::ModPath::from(["RetiringAbs"]))
        .unwrap()
        .unwrap();
    let retiring_abs = match def.typ() {
        Type::Abstract { id, .. } => *id,
        other => panic!("expected abstract type, got {other:?}"),
    };
    assert!(retiring_abs.name().is_some());
    em.cache_kernel(live_key.clone(), mk_info("live"), SmallVec::new());
    em.cache_kernel(scoped_key.clone(), mk_info("scoped"), SmallVec::new());
    em.cache_kernel(abs_key.clone(), mk_info("abs"), smallvec![retiring_abs]);
    em.cache_kernel(dead_h_key.clone(), mk_info("dead_h"), SmallVec::new());
    em.cache_kernel(dead_top_key.clone(), mk_info("dead_top"), SmallVec::new());
    em.attempt_kernels.clear();

    let _ = load.retire();
    assert!(retiring_abs.name().is_none());
    assert!(em.has_transient_to_evict());

    let mut dead_handlers = IntSet::default();
    dead_handlers.insert(dead_h);
    let mut dead_tops = IntSet::default();
    dead_tops.insert(dead_top_ot);
    em.forget(&IntSet::default(), &dead_handlers, &dead_tops, true);

    assert!(em.kernel(&live_key).is_some(), "live entry must remain cached");
    assert!(em.kernel(&scoped_key).is_none(), "Scoped entry must evict");
    assert!(em.kernel(&abs_key).is_none(), "retired AbstractId entry must evict");
    assert!(em.kernel(&dead_h_key).is_none(), "dead handler entry must evict");
    assert!(em.kernel(&dead_top_key).is_none(), "dead top entry must evict");
    assert!(!em.has_transient_to_evict());
}

#[test]
fn abstract_retire_epoch_and_emission_forget_noop_and_entry_drop_sweep() {
    use crate::{
        LambdaId,
        fusion::{
            KernelCacheKey,
            lowering::{BodyPrint, CachedKernel, FnResolutions, QopCoverage},
            sig_from_params,
        },
        typ::{DefFnType, FnType},
    };
    use smallvec::smallvec;

    let jit = Jit::new().unwrap();
    let mut em = jit.emission();
    let pos = crate::SourcePosition::default();
    let ori = Arc::new(crate::expr::Origin::default());

    let mut env = crate::env::Env::default();
    let load_scope = crate::expr::ModPath::from(["ep_mod"]);
    let load = crate::env::LoadToken::new(
        None,
        load_scope.clone(),
        literal!("/ep_mod#1"),
        std::iter::empty(),
        BindId::new(),
    );
    env.lexical.load = env.lexical.load.with_own(load.clone());
    let _ = env
        .deftype_in_block(
            &load_scope,
            "EpAbs",
            Arc::from_iter([]),
            &crate::expr::TypeDefBody::Abstract(None),
            pos,
            pos,
            ori,
        )
        .unwrap();
    let abs_id = match env
        .lookup_typedef(&load_scope, &crate::expr::ModPath::from(["EpAbs"]))
        .unwrap()
        .unwrap()
        .typ()
    {
        Type::Abstract { id, .. } => *id,
        other => panic!("expected abstract type, got {other:?}"),
    };
    let key: KernelCacheKey = (
        LambdaId::new(),
        Arc::new(DefFnType::from_filled(FnType::default())),
        BodyPrint::from_parts(QopCoverage::new(), FnResolutions::new()),
        RegionLayout::empty(),
    );
    let info = Arc::new(CachedKernel {
        kernel: Arc::new(sig_from_params(
            literal!("ep_k"),
            std::iter::empty(),
            Type::Primitive(Typ::I64.into()),
        )),
        arg_types: Vec::new(),
        captures: Vec::new(),
        region_captures: Vec::new(),
        transitive_region_slots: Some(Arc::from_iter(std::iter::empty())),
        self_call: None,
        apply_sites: IntMap::default(),
    });

    let epoch_before = AbstractId::retire_epoch();
    em.cache_kernel(key.clone(), info.clone(), smallvec![abs_id]);
    em.attempt_kernels.clear();
    assert!(!em.has_transient_to_evict());
    assert!(!em.forget(&IntSet::default(), &IntSet::default(), &IntSet::default(), true));
    assert!(em.kernel(&key).is_some());

    let _ = load.retire();
    assert!(AbstractId::retire_epoch() > epoch_before);
    assert!(em.has_transient_to_evict());
    assert!(em.forget(&IntSet::default(), &IntSet::default(), &IntSet::default(), true));
    assert!(em.kernel(&key).is_none());
    assert!(!em.has_transient_to_evict());

    // An abstract type retired while cached on a forked Emission must still
    // evict after joining back into a parent with `abstract_keys == 0`.
    let load2 = crate::env::LoadToken::new(
        None,
        load_scope.clone(),
        literal!("/ep_mod#2"),
        std::iter::empty(),
        BindId::new(),
    );
    let mut env2 = crate::env::Env::default();
    env2.lexical.load = env2.lexical.load.with_own(load2.clone());
    let _ = env2
        .deftype_in_block(
            &load_scope,
            "EpAbs2",
            Arc::from_iter([]),
            &crate::expr::TypeDefBody::Abstract(None),
            pos,
            pos,
            Arc::new(crate::expr::Origin::default()),
        )
        .unwrap();
    let abs_id2 = match env2
        .lookup_typedef(&load_scope, &crate::expr::ModPath::from(["EpAbs2"]))
        .unwrap()
        .unwrap()
        .typ()
    {
        Type::Abstract { id, .. } => *id,
        other => panic!("expected abstract type, got {other:?}"),
    };
    let key2: KernelCacheKey = (
        LambdaId::new(),
        Arc::new(DefFnType::from_filled(FnType::default())),
        BodyPrint::from_parts(QopCoverage::new(), FnResolutions::new()),
        RegionLayout::empty(),
    );
    let mut fork = em.fork();
    fork.cache_kernel(key2.clone(), info, smallvec![abs_id2]);
    fork.attempt_kernels.clear();
    let _ = load2.retire();
    em.join(fork);
    assert!(em.has_transient_to_evict());
    assert!(em.forget(&IntSet::default(), &IntSet::default(), &IntSet::default(), true));
    assert!(em.kernel(&key2).is_none());

    // KernelEntry drop bumps dropped_entries so Jit::sweep(false) runs only after a drop.
    let mut jit = jit;
    let before_drop = jit.shared.dropped_entries.load(Ordering::Acquire);
    let entry = KernelEntry::new(&jit.shared.dropped_entries);
    jit.entries.push(SArc::downgrade(&entry));
    jit.sweep(false);
    assert_eq!(jit.entries.len(), 1);
    drop(entry);
    assert_eq!(jit.shared.dropped_entries.load(Ordering::Acquire), before_drop + 1);
    jit.sweep(false);
    assert_eq!(jit.entries.len(), 0);
}

#[test]
fn drop_counter_drops_after_record_and_triggers_sweep() {
    struct OrderProbe {
        rec: Arc<BodyRecord>,
        counter: SArc<AtomicU64>,
        before: u64,
    }
    impl Drop for OrderProbe {
        fn drop(&mut self) {
            assert_eq!(
                self.counter.load(Ordering::Acquire),
                self.before,
                "DropCounter must not bump before preceding record fields drop"
            );
            assert_eq!(Arc::count(&self.rec), 2);
        }
    }
    struct PinnedOwner {
        _probe: OrderProbe,
        _dropped: DropCounter,
    }

    let mut jit = Jit::new().unwrap();

    // 1. KernelEntry drops its wrapper BodyRecord before DropCounter bumps dropped_entries,
    //    allowing Jit::sweep(false) to reclaim the record from Generation::loaded.
    let w1 = record(RecordKind::Wrapper, None, vec![]);
    let (ptrs, code) = jit.install(std::slice::from_ref(&w1)).unwrap();
    let entry = KernelEntry::new(&jit.shared.dropped_entries);
    assert!(entry.wrapper.set(w1).is_ok());
    entry.place(ptrs[0], code);
    jit.entries.push(SArc::downgrade(&entry));
    assert_eq!(jit.retained(), 1);
    jit.sweep(false);
    assert_eq!(jit.retained(), 1);
    let before = jit.shared.dropped_entries.load(Ordering::Acquire);
    drop(entry);
    assert_eq!(jit.shared.dropped_entries.load(Ordering::Acquire), before + 1);
    jit.sweep(false);
    assert_eq!(jit.retained(), 0);
    assert_eq!(jit.entries.len(), 0);

    // 2. An off-entry owner holding a BodyRecord + trailing DropCounter drops the record
    //    before incrementing dropped_entries, and Jit::sweep(false) reclaims it.
    let w2 = record(RecordKind::Wrapper, None, vec![]);
    let _ = jit.install(std::slice::from_ref(&w2)).unwrap();
    let before = jit.shared.dropped_entries.load(Ordering::Acquire);
    let pinned = PinnedOwner {
        _probe: OrderProbe {
            rec: w2,
            counter: jit.shared.dropped_entries.clone(),
            before,
        },
        _dropped: DropCounter::new(&jit.shared.dropped_entries),
    };
    assert_eq!(jit.retained(), 1);
    jit.sweep(false);
    assert_eq!(jit.retained(), 1);
    drop(pinned);
    assert_eq!(jit.shared.dropped_entries.load(Ordering::Acquire), before + 1);
    jit.sweep(false);
    assert_eq!(jit.retained(), 0);
}
