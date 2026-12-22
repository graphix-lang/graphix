use super::*;

/// Same seed → byte-identical program stream.
#[test]
fn determinism() {
    let mut a = Rng::new(0xfeed);
    let mut b = Rng::new(0xfeed);
    for _ in 0..50 {
        assert_eq!(gen_program(&mut a), gen_program(&mut b));
    }
}

/// A reference binding is observed through its target.
#[test]
fn observe_prints_a_reference_target() {
    let mut ctx = GenCtx::new();
    ctx.push("r".into(), GenType::Ref { inner: Box::new(I64), mutable: true });
    ctx.push("x".into(), I64);
    assert_eq!(observe(&ctx, 0), ["println(\"[*r]\")", "println(\"[x]\")"]);
}

/// The let-bound names of a generated program, in order, extracted
/// from the text (names are always `v<digits>` or pool reuses).
fn let_names(prog: &str) -> Vec<&str> {
    prog.split("let ")
        .skip(1)
        .filter_map(|rest| {
            let rest = rest.strip_prefix("mut ").unwrap_or(rest);
            let end = rest.find([' ', ':'])?;
            Some(&rest[..end])
        })
        .collect()
}

/// Labeled lambdas and labeled lambdas passed through a view reach
/// a campaign.
#[test]
fn labeled_presence() {
    let mut rng = Rng::new(0x1abe);
    let cfg = GenCfg::default();
    let (mut labeled, mut hof, mut defined) = (0usize, 0usize, 0usize);
    const N: usize = 1000;
    for _ in 0..N {
        let (p, stats) = gen_program_stats(&cfg, &mut rng);
        labeled += stats.labeled_fn as usize;
        hof += stats.labeled_hof as usize;
        defined += p.contains(" = |#") as usize;
    }
    assert!(labeled * 100 / N >= 10, "labeled lambdas in {labeled}/{N}");
    assert!(hof * 100 / N >= 2, "labeled views in {hof}/{N}");
    assert!(defined * 100 / N >= 10, "labeled definitions in {defined}/{N}");
}

/// filter_map callbacks that keep a payload as `` `Keep(..) `` reach
/// a campaign.
#[test]
fn keep_presence() {
    let mut rng = Rng::new(0x4ee9);
    const N: usize = 2000;
    let keeps = (0..N).filter(|_| gen_program(&mut rng).contains("=> `Keep(")).count();
    assert!(keeps >= 3, "`Keep bodies in {keeps}/{N}");
}

/// References minted to a select arm's own `let` and to a callback
/// slot's parameter reach a campaign.
#[test]
fn minted_ref_presence() {
    let mut rng = Rng::new(0x3ef5);
    let cfg = GenCfg::default();
    let (mut arm, mut slot) = (0usize, 0usize);
    const N: usize = 1000;
    for _ in 0..N {
        let (_, stats) = gen_program_stats(&cfg, &mut rng);
        arm += stats.ref_in_arm as usize;
        slot += stats.ref_in_slot as usize;
    }
    assert!(arm >= 10, "arm-minted refs in {arm}/{N}");
    assert!(slot >= 10, "slot-minted refs in {slot}/{N}");
}

/// A healthy fraction of default-profile programs embed a nested
/// typed block.
#[test]
fn subprogram_presence() {
    let mut rng = Rng::new(0xabcd);
    let cfg = GenCfg::default();
    let mut n = 0usize;
    for _ in 0..300 {
        let (_, stats) = gen_program_stats(&cfg, &mut rng);
        n += stats.subprograms;
    }
    assert!(n > 30, "subprogram slots over 300 programs: {n}");
}

/// A healthy fraction of default-profile programs contain a rebind.
#[test]
fn shadow_presence() {
    let mut rng = Rng::new(1);
    let mut with_rebind = 0;
    const N: usize = 300;
    for _ in 0..N {
        let p = gen_program(&mut rng);
        let names = let_names(&p);
        let mut seen: Vec<&str> = Vec::new();
        let rebind = names.iter().any(|n| {
            if seen.contains(n) {
                true
            } else {
                seen.push(n);
                false
            }
        });
        if rebind {
            with_rebind += 1;
        }
    }
    assert!(
        with_rebind * 100 / N >= 15,
        "only {with_rebind}/{N} programs contain a rebind"
    );
}

/// Every tracked bug shape is reachable at a rate a campaign will
/// exercise.
#[test]
fn audit_bug_shapes_reachable() {
    let cfg = GenCfg::default();
    let mut rng = Rng::new(3);
    let (mut rebind, mut mono, mut collision, mut rec, mut errl, mut module) =
        (0, 0, 0, 0, 0, 0);
    let (mut dynmod, mut comp_iface, mut xmod, mut abst) = (0, 0, 0, 0);
    let mut trait_call = 0;
    let mut core_trait = 0;
    let mut trait_union = 0;
    let mut bounded_hof = 0;
    let mut generic_impl = 0;
    let (mut kind_union, mut result_let, mut union_flow) = (0, 0, 0);
    let mut collection_generic = 0;
    let (mut konst, mut unret, mut refop, mut abst_param) = (0, 0, 0, 0);
    let (mut shape, mut use_vocab) = (0, 0);
    const N: usize = 500;
    for _ in 0..N {
        let (_, s) = gen_program_stats(&cfg, &mut rng);
        rebind += s.lambda_rebind as usize;
        mono += s.mono_pair as usize;
        collision += s.collision_local as usize;
        rec += s.rec as usize;
        errl += s.error_lambda as usize;
        module += s.module as usize;
        dynmod += s.dynamic_module as usize;
        comp_iface += s.composite_iface as usize;
        xmod += s.cross_module_call as usize;
        abst += s.abstract_value as usize;
        abst_param += s.abstract_param as usize;
        trait_call += s.trait_call as usize;
        core_trait += s.core_trait as usize;
        trait_union += s.trait_union as usize;
        bounded_hof += s.bounded_hof as usize;
        generic_impl += s.generic_impl as usize;
        kind_union += s.kind_union as usize;
        result_let += s.result_let as usize;
        union_flow += s.union_flow as usize;
        collection_generic += s.collection_generic as usize;
        konst += s.iface_const as usize;
        unret += s.unannotated_ret as usize;
        refop += s.ref_op as usize;
        shape += s.shape as usize;
        use_vocab += s.use_vocab as usize;
    }
    for (what, n) in [
        ("lambda rebind (bug 1)", rebind),
        ("monomorphization pair (bug 2)", mono),
        ("collision local (bug 3)", collision),
        ("let rec", rec),
        ("error-arm lambda (B5 shape)", errl),
        ("module with interface", module),
        ("dynamic module", dynmod),
        ("composite interface type", comp_iface),
        ("cross-module call", xmod),
        ("first-class abstract value", abst),
        ("parameterized abstract value", abst_param),
        ("trait declared+implemented+called", trait_call),
        ("core Eq/Display implemented+used", core_trait),
        ("trait union dispatch exported", trait_union),
        ("trait-bounded HOF exported", bounded_hof),
        ("generic trait impl dispatched", generic_impl),
        ("union of runtime forms", kind_union),
        ("Result bound before consumed", result_let),
        ("union of runtime forms through functions", union_flow),
        ("Collection-generic fn exported", collection_generic),
        ("exported constant", konst),
        ("unannotated-return impl", unret),
        ("reference op", refop),
        ("shape template", shape),
        ("use vocabulary", use_vocab),
    ] {
        assert!(n * 100 >= N, "{what}: only {n}/{N} programs (<1%)");
    }
}

/// `let mut` surface shapes (refs, places, moving array refs, destructured
/// `let mut`, mutable lambda rebinding, and `seq`/`seqq`/`on`/`fresh let mut`)
/// all generate at healthy rates.
#[test]
fn let_mut_shapes_reachable() {
    use graphix_compiler::{
        expr::{Expr, ExprKind, Origin, parser},
        typ::Mutability,
    };
    fn walk_byref(e: &Expr, bare: &mut bool, place: &mut bool) {
        if let ExprKind::ByRef(Mutability::Mut, inner) = &e.kind {
            match &inner.unparen().kind {
                ExprKind::Ref { .. } => *bare = true,
                ExprKind::StructRef { .. }
                | ExprKind::TupleRef { .. }
                | ExprKind::ArrayRef { .. }
                | ExprKind::MapRef { .. } => *place = true,
                _ => (),
            }
        }
        e.for_each_child(&mut |c| walk_byref(c, bare, place));
    }
    let cfg = GenCfg::default();
    let mut rng = Rng::new(77);
    let (mut bare_mut_ref, mut place_mut_ref, mut moving_mut_ref) = (0, 0, 0);
    let (mut destructured_mut, mut mut_lambda_rebind) = (0, 0);
    const N: usize = 1000;
    for _ in 0..N {
        let (prog, _) = gen_program_stats(&cfg, &mut rng);
        let (main, extras) =
            crate::files::split(&prog).expect("generated program splits");
        let (mut has_bare, mut has_place) = (false, false);
        for src in std::iter::once(main).chain(
            extras
                .iter()
                .filter(|(name, _)| name.ends_with(".gx"))
                .map(|(_, s)| s.as_str()),
        ) {
            let exprs = parser::parse(Origin::unspecified(src))
                .expect("generated program parses");
            for e in exprs.iter() {
                walk_byref(e, &mut has_bare, &mut has_place);
            }
        }
        if has_bare {
            bare_mut_ref += 1;
        }
        if has_place {
            place_mut_ref += 1;
        }
        if prog.contains("<- i64:-1") && has_place {
            moving_mut_ref += 1;
        }
        if prog.contains("let mut (") || prog.contains("let mut {") {
            destructured_mut += 1;
        }
        if prog.contains(" <- |") {
            mut_lambda_rebind += 1;
        }
    }
    for (what, n) in [
        ("bare `&mut x`", bare_mut_ref),
        ("place `&mut x.f/x[0]`", place_mut_ref),
        ("moving `&mut arr[k]`", moving_mut_ref),
        ("destructured `let mut`", destructured_mut),
        ("mutable lambda rebind", mut_lambda_rebind),
    ] {
        assert!(n >= 10, "{what}: only {n}/{N} programs (<1%)");
    }

    let mut rrng = Rng::new(99);
    let (mut seq_mut, mut seqq_mut, mut on_mut, mut fresh_mut) = (0, 0, 0, 0);
    for _ in 0..500 {
        let (prog, _) = reactive::gen_reactive_stats(&cfg, &mut rrng);
        if prog.contains("seq let mut ") {
            seq_mut += 1;
        }
        if prog.contains("seqq let mut ") {
            seqq_mut += 1;
        }
        if prog.contains("on let mut ") {
            on_mut += 1;
        }
        if prog.contains("fresh let mut ") {
            fresh_mut += 1;
        }
    }
    for (what, n) in [
        ("seq let mut", seq_mut),
        ("seqq let mut", seqq_mut),
        ("on let mut", on_mut),
        ("fresh let mut", fresh_mut),
    ] {
        assert!(n >= 10, "{what}: only {n}/500 reactive programs");
    }
}

/// A name rebound at a different type is never referenced at its
/// dead earlier type.
#[test]
fn vars_of_last_binding_wins() {
    let mut ctx = GenCtx::new();
    ctx.push("v0".into(), I64);
    ctx.push("v1".into(), I64);
    ctx.push("v0".into(), GenType::Bool);
    assert_eq!(ctx.vars_of(&I64), vec!["v1"]);
    assert_eq!(ctx.vars_of(&GenType::Bool), vec!["v0"]);
    assert_eq!(ctx.visible_names(), vec!["v0", "v1"]);
}

#[test]
fn codecs_programs_are_never_excluded_and_functional_update_fires() {
    let mut rng = Rng::new(42);
    let mut codecs_seen = 0usize;
    let mut with_seen = 0usize;
    for _ in 0..1000 {
        let prog = gen_program(&mut rng);
        let is_codec = prog.contains("json::read")
            || prog.contains("toml::read")
            || prog.contains("pack::read");
        if is_codec {
            codecs_seen += 1;
            assert!(
                !prog.contains("queuefn("),
                "codec program drew queuefn template: {prog}"
            );
            if !prog.contains("sys::time") {
                assert_ne!(
                    crate::oracle_tier(&prog),
                    crate::OracleTier::Excluded,
                    "codec program classified Excluded: {prog}"
                );
            }
        }
        if prog.contains(" with ") {
            with_seen += 1;
        }
    }
    assert!(codecs_seen > 0, "expected codec programs in 1000 samples");
    assert!(with_seen > 0, "expected struct functional updates in 1000 samples");
}

/// Every Wave 4 blind-spot shape is reachable at a healthy campaign rate.
#[test]
fn wave4_blind_spots_reachable() {
    let cfg = GenCfg::default();
    let mut rng = Rng::new(0x4a7e);
    let mut counts = [0usize; 15];
    const N: usize = 1200;
    for _ in 0..N {
        let (_, s) = gen_program_stats(&cfg, &mut rng);
        let flags = [
            s.escaping_mut_ref,
            s.variance_typedef,
            s.nested_rec_typedef,
            s.ref_union_eq,
            s.poly_opt_hof,
            s.param_abstract_cast,
            s.cross_module_select,
            s.alias_trait_target,
            s.ctor_labeled_trait,
            s.dyn_sig_typedef,
            s.fold_self_call,
            s.fold_bottom_init,
            s.bool_err_qop,
            s.nested_partial_struct,
            s.shadowed_dyn_hof,
        ];
        for (c, f) in counts.iter_mut().zip(flags) {
            *c += f as usize;
        }
    }
    let names = [
        "escaping &mut",
        "variance typedef",
        "nested rec typedef",
        "symmetric ref union eq",
        "poly opt HOF / fn select",
        "param abstract Cast/Eq/Ord",
        "cross-module select",
        "2-hop alias trait target",
        "constructor labeled trait",
        "dynamic sig opaque/forward typedef",
        "fold direct self-call",
        "fold bottom init",
        "bool Error ?/$",
        "nested partial struct",
        "shadowed dynamic HOF",
    ];
    for (name, c) in names.iter().zip(counts) {
        assert!(c * 100 >= N, "{name}: only {c}/{N} programs (<1%)");
    }
}
