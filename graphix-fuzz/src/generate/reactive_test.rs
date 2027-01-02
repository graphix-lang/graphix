use super::*;

/// Subprogram slots, nested connects and strict samples all appear at
/// the default profile.
#[test]
fn reactive_composition_presence() {
    let mut rng = Rng::new(0x5150);
    let (mut nsub, mut nconn, mut nstrict) = (0usize, 0usize, 0usize);
    for _ in 0..400 {
        let (_, st) = gen_reactive_stats(&GenCfg::default(), &mut rng);
        nsub += st.subprograms;
        nconn += st.nested_connects;
        nstrict += st.strict_samples;
    }
    assert!(nsub > 10, "subprogram slots over 400 programs: {nsub}");
    assert!(nconn > 15, "nested connects over 400 programs: {nconn}");
    assert!(nstrict > 5, "strict samples over 400 programs: {nstrict}");
}

#[test]
fn determinism() {
    let mut a = Rng::new(0xabcd);
    let mut b = Rng::new(0xabcd);
    for _ in 0..50 {
        assert_eq!(gen_reactive_program(&mut a), gen_reactive_program(&mut b));
    }
}

/// Every generated wrapper parses back through its headers, and one
/// that reads an injected input carries the header that injects it: a
/// callable header, else a schedule header (the runaway burst reads
/// none).
#[test]
fn wrappers_parse() {
    use crate::{
        callable::CallSpec,
        schedule::{HEADER_PREFIX, split_header},
    };
    let mut rng = Rng::new(7);
    for _ in 0..200 {
        let w = gen_reactive_program(&mut rng);
        let (_, body) = Schedule::parse(&w).expect("generated wrapper must parse");
        let (spec, _) = CallSpec::parse(&body).expect("callable header must parse");
        let scheduled = split_header(&w, HEADER_PREFIX).is_some();
        assert!(spec.is_some() || scheduled || !w.contains("in0"), "no header: {w}");
    }
}

/// Shape presence over the default profile.
#[test]
fn shape_presence() {
    let cfg = GenCfg::default();
    let mut rng = Rng::new(3);
    let (mut acc, mut cc, mut ctr, mut run, mut slept, mut escaped) = (0, 0, 0, 0, 0, 0);
    const N: usize = 1000;
    for _ in 0..N {
        let (_, st) = gen_reactive_stats(&cfg, &mut rng);
        acc += (st.accumulators > 0) as usize;
        cc += (st.cross_cycle > 0) as usize;
        ctr += (st.counters > 0) as usize;
        run += st.runaway as usize;
        slept += (st.slept_arms > 0) as usize;
        escaped += (st.escaped_arms > 0) as usize;
    }
    assert!(acc * 100 / N >= 25, "accumulators in only {acc}/{N}");
    assert!(cc * 100 / N >= 20, "cross-cycle in only {cc}/{N}");
    assert!(ctr * 100 / N >= 10, "counters in only {ctr}/{N}");
    assert!(run * 100 / N >= 1, "runaways in only {run}/{N}");
    assert!(run * 100 / N <= 15, "runaways in {run}/{N} — too hot");
    assert!(slept * 100 / N >= 8, "slept-arm selects in only {slept}/{N}");
    assert!(escaped * 100 / N >= 4, "escaped-arm selects in only {escaped}/{N}");
}

/// A ceremony's waits are written to end: nearly every program whose
/// ceremonies the generator counts on to fire per injection, one with
/// an `until`, completes a run (a generated step may still bottom).
#[tokio::test(flavor = "multi_thread", worker_threads = 2)]
async fn reliable_ceremonies_complete() {
    use crate::{OracleTier, Outcome, oracle_tier, run_program};
    use graphix_package_core::testing::Mode;
    let mut rng = Rng::new(21);
    let progs: Vec<String> =
        std::iter::repeat_with(|| gen_reactive_stats(&GenCfg::default(), &mut rng))
            .filter(|(p, st)| {
                st.reliable_ceremonies == st.seqs + st.seqqs
                    && p.contains("until")
                    && oracle_tier(p) != OracleTier::Excluded
            })
            .map(|(p, _)| p)
            .take(24)
            .collect();
    let mut done = 0;
    for p in &progs {
        let timeout = std::time::Duration::from_secs(60);
        if let Outcome::Trace(t) = run_program(p, Mode::Interp, timeout).await
            && t.stdout.iter().any(|l| l.text.starts_with("run "))
        {
            done += 1;
        }
    }
    let n = progs.len();
    assert!(done * 4 >= n * 3, "{done} of {n} reliable ceremonies completed a run");
}

/// Both ceremony forms, both trigger shapes, a tuple-bound trigger,
/// both head clauses and every step kind appear at the default profile.
#[test]
fn ceremony_presence() {
    let mut rng = Rng::new(0x5e9);
    let mut sum = ReactiveStats::default();
    const N: usize = 1000;
    for _ in 0..N {
        let (_, st) = gen_reactive_stats(&GenCfg::default(), &mut rng);
        sum.seqs += st.seqs;
        sum.seqqs += st.seqqs;
        sum.burst_ceremonies += st.burst_ceremonies;
        sum.aborts += st.aborts;
        sum.flushes += st.flushes;
        sum.tuple_triggers += st.tuple_triggers;
        sum.labeled_calls += st.labeled_calls;
        sum.live_reads += st.live_reads;
        sum.ons += st.ons;
        sum.freshes += st.freshes;
        for (a, b) in sum.steps.iter_mut().zip(st.steps) {
            *a += b;
        }
    }
    assert!(sum.seqs * 100 / N >= 8, "seq in only {}/{N}", sum.seqs);
    assert!(sum.seqqs * 100 / N >= 8, "seqq in only {}/{N}", sum.seqqs);
    assert!(sum.burst_ceremonies * 100 / N >= 8, "bursts: {}/{N}", sum.burst_ceremonies);
    assert!(sum.aborts * 100 / N >= 5, "aborts: {}/{N}", sum.aborts);
    assert!(sum.flushes * 100 / N >= 2, "flushes: {}/{N}", sum.flushes);
    assert!(sum.tuple_triggers * 100 / N >= 2, "tuples: {}/{N}", sum.tuple_triggers);
    assert!(sum.labeled_calls * 100 / N >= 5, "labeled: {}/{N}", sum.labeled_calls);
    assert!(sum.live_reads * 100 / N >= 5, "live reads: {}/{N}", sum.live_reads);
    assert!(sum.ons * 100 / N >= 8, "on blocks: {}/{N}", sum.ons);
    assert!(sum.freshes * 100 / N >= 8, "fresh blocks: {}/{N}", sum.freshes);
    for (kind, n) in STEP_KINDS.iter().zip(sum.steps) {
        assert!(n * 100 / N >= 3, "{kind:?} steps: only {n} over {N} programs");
    }
}

/// Wave 4 reactive stress shapes appear at healthy rates and check/agree
/// cleanly across differential modes.
#[tokio::test(flavor = "multi_thread", worker_threads = 2)]
async fn wave4_reactive_shapes_present_and_clean() {
    use crate::{check, check_only};
    use std::time::Duration;

    let mut rng = Rng::new(0x7e57);
    let cfg = GenCfg::default();
    let mut sum = ReactiveStats::default();
    let mut samples: [Option<String>; 6] = Default::default();
    const N: usize = 600;
    for _ in 0..N {
        let (p, st) = gen_reactive_stats(&cfg, &mut rng);
        sum.guarded_writes += st.guarded_writes;
        sum.rebirth_collections += st.rebirth_collections;
        sum.abstract_maps += st.abstract_maps;
        sum.bool_err_streams += st.bool_err_streams;
        sum.fold_self_maps += st.fold_self_maps;
        sum.untaken_on_arms += st.untaken_on_arms;
        let hits = [
            st.guarded_writes > 0,
            st.rebirth_collections > 0,
            st.abstract_maps > 0,
            st.bool_err_streams > 0,
            st.fold_self_maps > 0,
            st.untaken_on_arms > 0,
        ];
        for (slot, hit) in samples.iter_mut().zip(hits) {
            if slot.is_none() && hit {
                *slot = Some(p.clone());
            }
        }
    }
    for (name, count) in [
        ("guarded_writes", sum.guarded_writes),
        ("rebirth_collections", sum.rebirth_collections),
        ("abstract_maps", sum.abstract_maps),
        ("bool_err_streams", sum.bool_err_streams),
        ("fold_self_maps", sum.fold_self_maps),
        ("untaken_on_arms", sum.untaken_on_arms),
    ] {
        assert!(count * 100 / N >= 3, "{name}: only {count}/{N}");
    }
    let timeout = Duration::from_secs(60);
    for (i, sample) in samples.into_iter().enumerate() {
        let p = sample.unwrap_or_else(|| panic!("missing sample {i}"));
        if let Err(e) = check_only(&p, timeout).await {
            panic!("reactive sample {i} check_only failed: {e}\n{p}");
        }
        if let Some(d) = check(&p, timeout).await {
            panic!("reactive sample {i} diverged: {d:?}\n{p}");
        }
    }
}

/// Generated `callable-v1` handlers cover all target constructs and agree
/// across `Pair::CallableReuse(Interp)` and `Pair::CallableReuse(Jit)`.
#[tokio::test(flavor = "multi_thread", worker_threads = 4)]
async fn callable_handler_generator_covers_shapes_and_agrees() {
    use crate::{callable, check, check_only};
    use std::time::Duration;

    let mut rng = Rng::new(0xca11ab1e);
    let markers = [
        "on c {",
        "select c",
        "let mut ",
        "n <- c + i64:2",
        "any(c, g)",
        "count(",
        "uniq(",
        "once(",
        "take(",
        "skip(",
        "hold(",
        "array::map(",
        "array::find(",
        "array::fold(",
        "*out_ref <-",
        "catch(e)",
        "schedule-v1:",
    ];
    let mut seen = vec![false; markers.len()];
    let mut samples = Vec::new();
    for _ in 0..300 {
        let p = gen_callable_handler(&mut rng);
        assert!(callable::has_header(&p), "missing callable-v1 header:\n{p}");
        for (idx, m) in markers.iter().enumerate() {
            if !seen[idx] && p.contains(m) {
                seen[idx] = true;
                if samples.len() < 24 {
                    samples.push(p.clone());
                }
            }
        }
    }
    for (m, hit) in markers.iter().zip(&seen) {
        assert!(*hit, "gen_callable_handler never emitted `{m}` across 300 seeds");
    }
    let timeout = Duration::from_secs(60);
    for (i, p) in samples.iter().enumerate() {
        if let Err(e) = check_only(p, timeout).await {
            panic!("callable sample {i} check_only failed: {e}\n{p}");
        }
        if let Some(d) = check(p, timeout).await {
            panic!("callable sample {i} diverged ({:?}): {d:?}\n{p}", d.pair);
        }
    }
}
