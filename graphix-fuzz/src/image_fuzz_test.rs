use super::*;

/// Deterministic smoke test covering seed harvesting, `ImageSections::parse`,
/// mutator sealing, clean decode of valid seeds, and clean `Err` + bounded
/// `NEXT`/`RESERVED` + rollback on header-corrupt images.
#[tokio::test(flavor = "multi_thread", worker_threads = 2)]
async fn image_fuzz_harness_and_mutators_smoke() {
    let seeds =
        collect_seeds(Duration::from_secs(30)).await.expect("collect image seeds");
    assert!(seeds.len() >= 2, "expected registration + fused program seeds");
    let valid_reg = seeds[0].bytes.clone();

    // Every valid seed decodes cleanly and deletes cleanly with rollback
    for s in &seeds {
        let mut state = fresh_state().unwrap();
        let mut view = state.view();
        let reg = view
            .read_registration(s.bytes.clone())
            .unwrap_or_else(|e| panic!("valid seed {} failed to decode: {e:?}", s.name));
        for (_, mut n) in reg.nodes {
            n.delete(&mut view);
        }
    }

    // Every mutator produces deterministic bytes and re-seals cleanly where expected
    let mut rng = mutate::Rng::new(42);
    for &kind in &MutationKind::ALL {
        let (mutated, _) = mutate_image(&seeds[0], kind, &mut rng);
        if matches!(
            kind,
            MutationKind::BodyBitFlip
                | MutationKind::HeapBitFlip
                | MutationKind::DefRefTagFlip
                | MutationKind::VarintBomb
                | MutationKind::TrailerCorrupt
                | MutationKind::CraftedIdCounts
                | MutationKind::KernelAndBuiltinCorrupt
        ) {
            assert!(
                sealed(&mutated, SEAL_AT),
                "{kind} must re-seal checksum so mutations penetrate past CRC32"
            );
        }
    }

    // Safe header-corrupt mutations must return Err, never exhaust or lift
    // global NEXT/RESERVED, and allow clean rollback on the same ExecState.
    // (`strict_exact = false` here because cargo test runs sibling tests concurrently.)
    let mut rng = mutate::Rng::new(7);
    for _ in 0..8 {
        let s = &seeds[rng.below(seeds.len())];
        let out = test_one_mutation(
            s,
            &valid_reg,
            MutationKind::HeaderCorrupt,
            &mut rng,
            true,
            false,
        )
        .unwrap();
        assert!(!out.accepted, "header-corrupt image must not decode Ok");
        assert!(out.finding.is_none(), "header-corrupt finding: {:?}", out.finding);
    }
}
