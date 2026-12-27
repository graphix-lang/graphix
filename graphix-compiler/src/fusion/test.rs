use super::*;

#[test]
fn non_emitting_fork_refuses_emission() {
    let root = FusionCtx::new();
    let fork = root.fork();
    assert!(fork.emission().is_err());
}

#[test]
fn a_root_that_emitted_nothing_keeps_no_dead_definitions() {
    let mut root = FusionCtx::new();
    for _ in 0..3 {
        let mut fork = root.fork();
        fork.forget_def(LambdaId::new());
        let mut nested = fork.fork();
        nested.forget_def(LambdaId::new());
        fork.join(nested);
        assert_eq!(fork.dead.len(), 2);
        root.join(fork);
    }
    assert!(root.dead.is_empty(), "{} dead definitions kept", root.dead.len());
}

#[test]
fn local_emission_link_preserves_dead_definitions_for_join() {
    let mut root = FusionCtx::new();
    let cached_id = LambdaId::new();
    let uncached_id = LambdaId::new();
    let key: KernelCacheKey = (
        cached_id,
        Arc::new(crate::typ::DefFnType::from_filled(FnType::default())),
        lowering::BodyPrint::from_parts(
            lowering::QopCoverage::new(),
            lowering::FnResolutions::new(),
        ),
        lowering::RegionLayout::empty(),
    );
    let dummy = Arc::new(lowering::CachedKernel {
        kernel: Arc::new(sig_from_params(
            literal!("dummy"),
            std::iter::empty(),
            Type::Primitive(netidx_value::Typ::I64.into()),
        )),
        arg_types: Vec::new(),
        captures: Vec::new(),
        region_captures: Vec::new(),
        transitive_region_slots: Some(Arc::from_iter(std::iter::empty())),
        self_call: None,
        apply_sites: nohash::IntMap::default(),
    });
    root.cache_kernel(key, dummy, SmallVec::new());
    let mut fork = root.fork();
    fork.forget_def(cached_id);
    fork.forget_def(uncached_id);
    *fork.emission.get_mut() = EmissionSlot::Local(None);
    let _ = fork.emission().expect("local emission builds");
    fork.link();
    *fork.emission.get_mut() = EmissionSlot::NonEmitting;
    assert!(fork.dead.contains(&cached_id.inner()));
    assert!(fork.dead.contains(&uncached_id.inner()));
    root.join(fork);
    assert!(root.dead.contains(&cached_id.inner()));
    assert!(!root.dead.contains(&uncached_id.inner()));
}

#[test]
fn uncached_lambda_deletions_do_not_grow_dead_set() {
    let mut root = FusionCtx::new();
    let _ = root.emission().expect("root emission builds");
    for _ in 0..1000 {
        root.forget_def(LambdaId::new());
    }
    assert!(root.dead.is_empty());
}

#[test]
fn forget_def_keeps_callee_referenced_in_resolutions_and_relocate_drains() {
    let mut root = FusionCtx::new();
    let live_hof = LambdaId::new();
    let dead_callee = LambdaId::new();
    let mut res = lowering::FnResolutions::new();
    res.push(dead_callee.inner());
    let key: KernelCacheKey = (
        live_hof,
        Arc::new(crate::typ::DefFnType::from_filled(FnType::default())),
        lowering::BodyPrint::from_parts(lowering::QopCoverage::new(), res),
        lowering::RegionLayout::empty(),
    );
    let dummy = Arc::new(lowering::CachedKernel {
        kernel: Arc::new(sig_from_params(
            literal!("hof_inst"),
            std::iter::empty(),
            Type::Primitive(netidx_value::Typ::I64.into()),
        )),
        arg_types: Vec::new(),
        captures: Vec::new(),
        region_captures: Vec::new(),
        transitive_region_slots: Some(Arc::from_iter(std::iter::empty())),
        self_call: None,
        apply_sites: nohash::IntMap::default(),
    });
    root.cache_kernel(key.clone(), dummy, SmallVec::new());
    assert!(root.kernel(&key).is_some());
    root.forget_def(dead_callee);
    assert!(root.dead.contains(&dead_callee.inner()));
    root.relocate_kernels();
    assert!(root.dead.is_empty());
    assert!(root.kernel(&key).is_none());
}

#[test]
fn link_clears_fingerprints_when_no_region_splices() {
    let mut root = FusionCtx::new();
    {
        let mut f = root.fingerprints.lock();
        f.by_instance.insert(
            crate::LambdaInstanceId::new(),
            lowering::BodyPrint::from_parts(
                lowering::QopCoverage::new(),
                lowering::FnResolutions::new(),
            ),
        );
    }
    assert_eq!(root.stats().retained, 1);
    root.link();
    assert_eq!(root.stats().retained, 0);
    assert!(root.fingerprints.lock().by_instance.is_empty());
}

#[test]
fn retired_load_failures_are_swept_from_stats_and_bound_failures() {
    let mut root = FusionCtx::new();
    let token = crate::env::LoadToken::new(
        None,
        crate::expr::ModPath::from(["m"]),
        arcstr::literal!("/m#1"),
        std::iter::empty(),
        BindId::new(),
    );
    let load = crate::env::ActiveLoads::default().with_own(token.clone());
    let spec = Expr::new(
        crate::expr::ExprKind::Constant(netidx_value::Value::Null),
        crate::SourcePosition::default(),
    );
    root.record_failure(&spec, "declined in dynamic load", &load);
    root.keep_new_failures(0);
    assert_eq!(root.stats.failed.len(), 1);
    assert_eq!(root.bound_failures.lock().len(), 1);

    root.relocate_kernels();
    assert_eq!(root.stats.failed.len(), 1, "live load failure must remain");

    token.retire();
    root.relocate_kernels();
    assert!(root.stats.failed.is_empty(), "retired load failure must sweep");
    assert!(root.bound_failures.lock().is_empty(), "bound_failures must sweep");
}

#[test]
fn bound_failures_deduplicate_by_source_and_skip_while_reusing() {
    let mut root = FusionCtx::new();
    let top = ExprId::new();
    root.top_id = Some(top);
    let ori = Arc::new(Origin::unspecified("let x = 1"));
    let pos = crate::SourcePosition { line: 3, column: 5 };
    let mk_spec = || {
        let mut e =
            Expr::new(crate::expr::ExprKind::Constant(netidx_value::Value::Null), pos);
        e.ori = ori.clone();
        e
    };
    let s1 = mk_spec();
    let s2 = mk_spec();
    assert_ne!(s1.id, s2.id);
    let load = crate::env::ActiveLoads::default();

    root.record_failure(&s1, "no kernel return", &load);
    root.keep_new_failures(0);
    assert_eq!(root.stats.failed.len(), 1);
    assert_eq!(root.bound_failures.lock().len(), 1);

    // Distinct ExprId at the same source and reason deduplicates.
    let mark = root.stats.failed.len();
    root.record_failure(&s2, "no kernel return", &load);
    root.keep_new_failures(mark);
    assert_eq!(root.stats.failed.len(), 1);
    assert_eq!(root.bound_failures.lock().len(), 1);

    // Reusing walk records nothing.
    let table = Arc::new(std::sync::OnceLock::from(Vec::new()));
    root.share = Some(share::Share::Reuse { table, next: 0, current_node: None });
    root.record_failure(&s2, "another reason", &load);
    root.share = None;
    assert_eq!(root.stats.failed.len(), 1);

    // Deleting the top root removes both `stats.failed` and `bound_failures`.
    root.forget_failures(top);
    assert!(root.stats.failed.is_empty());
    assert!(root.bound_failures.lock().is_empty());
}
