use super::*;

#[test]
fn weighted_split_balances_and_refuses_small_sides() {
    let t = 10;
    // estimates 1, 1, 20, 1, 20
    let prefix = [0, 1, 2, 22, 23, 43];
    let s = Splits::Weighted { prefix: &prefix, t };
    assert_eq!(s.split(0, 5), Some(3));
    assert_eq!(s.split(0, 3), None);
    assert_eq!(s.split(3, 5), None);
    assert_eq!(Splits::Halves.split(2, 7), Some(4));
    assert_eq!(Splits::Halves.split(2, 3), None);
}

#[test]
fn probe_site_decides_a_growth_in_its_cycle() {
    let cal = Calibration { t: 1 << 10, shift: 4 };
    let workers = crate::branch::eval_workers();
    // items at 4T: four probes, then one per growth; the rest forks
    let mut p = ProbeSite::default();
    assert_eq!(p.probes(100), 4);
    assert_eq!(p.probes(3), 3);
    p.hist.add(&cal, 1 << 12);
    assert_eq!(p.probes(100), 3);
    assert_eq!(
        p.grain(&cal, 96, RANGES_PER_WORKER),
        None,
        "an unsettled estimate forks nothing"
    );
    for _ in 0..3 {
        p.hist.add(&cal, 1 << 12);
    }
    assert_eq!(p.probes(100), 1);
    assert_eq!(
        p.grain(&cal, 96, RANGES_PER_WORKER),
        Some(96usize.div_ceil(workers * RANGES_PER_WORKER))
    );
    // ranges of at least ceil(T / estimate) items
    let mut q = ProbeSite::default();
    for _ in 0..4 {
        q.hist.add(&cal, 1 << 8);
    }
    assert_eq!(
        q.grain(&cal, 64, RANGES_PER_WORKER),
        Some(4.max(64usize.div_ceil(workers * RANGES_PER_WORKER)))
    );
    // items too cheap to fork: 96 items at T/64 is under 2T
    let mut r = ProbeSite::default();
    for _ in 0..4 {
        r.hist.add(&cal, 1 << 4);
    }
    assert_eq!(r.grain(&cal, 96, RANGES_PER_WORKER), None);
}

#[test]
fn loop_site_runs_cheap_loops_untimed() {
    let cal = Calibration { t: 1 << 10, shift: 4 };
    let l = LoopSite::default();
    assert!(!l.untimed(3), "a fresh site times its loops");
    assert_eq!(l.probes(&cal, 3), Some(3));
    // slots at T/64: loops under 128 slots cannot pay for a fork
    assert_eq!(l.grain(&cal, (1 << 4, 4), 0), None);
    assert!(l.untimed(127));
    assert!(!l.untimed(128), "a long enough loop is timed");
    let guard = l.probe.lock();
    assert_eq!(l.probes(&cal, 3), None, "a site being decided is not probed again");
    drop(guard);
    l.until.store(ticks(), Ordering::Relaxed);
    assert!(!l.untimed(3), "a stretch over, the site probes again");
}

#[test]
fn serial_slots_reprobe_when_they_grow() {
    let cal = Calibration { t: 1 << 10, shift: 4 };
    let mut site = SlotSite::default();
    // four slots at T/8 each: half of 2T, serial until twice as many
    for _ in 0..PROBES {
        assert!(matches!(site.plan_with(&cal, 4), SlotPlan::Measure(_)));
        site.measured_with(&cal, 4 * (cal.t / 8), 4);
    }
    assert!(matches!(site.plan_with(&cal, 4), SlotPlan::Serial));
    assert!(matches!(site.plan_with(&cal, 15), SlotPlan::Serial));
    assert!(
        matches!(site.plan_with(&cal, 16), SlotPlan::Measure(_)),
        "a serial site that grew to pay for a fork probes again at once"
    );
}

/// The grain of the next fork `site` plans for `n` slots at `each`
/// ticks apiece, measuring the updates it measures before it.
fn next_fork(site: &mut SlotSite, cal: &Calibration, n: usize, each: u64) -> usize {
    for _ in 0..1 << MAX_PERIOD {
        match site.plan_with(cal, n) {
            SlotPlan::Fork { grain } => return grain,
            SlotPlan::Measure(_) => site.measured_with(cal, each * n as u64, n),
            SlotPlan::Serial => panic!("the site turned serial: {:?}", site.standing),
        }
    }
    panic!("the site never forked: {:?}", site.standing)
}

fn parts(each: &[u64]) -> Parts {
    let mut p = Parts::default();
    for t in each {
        p.add(*t)
    }
    p
}

#[test]
fn slots_whose_forks_lose_run_in_order() {
    let cal = Calibration { t: 1 << 10, shift: 4 };
    let (n, each, workers) = (64, cal.t / 8, 4);
    let serial = each * n as u64;
    // a part as slow as all the slots in order: no overhead, no gain
    let slow = parts(&[serial, 1]);
    let mut site = SlotSite::default();
    for _ in 0..LOSSES - 1 {
        next_fork(&mut site, &cal, n, each);
        site.forked_with(&cal, serial, n, &slow, workers);
    }
    next_fork(&mut site, &cal, n, each);
    site.forked_with(&cal, serial / 2, n, &parts(&[serial / 2, serial / 2]), workers);
    for _ in 0..LOSSES - 1 {
        next_fork(&mut site, &cal, n, each);
        site.forked_with(&cal, serial, n, &slow, workers);
    }
    assert!(
        matches!(site.standing, Slots::Measured { .. }),
        "a fork that beat its serial estimate starts the count again"
    );
    assert_eq!(site.overhead, 0);
    next_fork(&mut site, &cal, n, each);
    site.forked_with(&cal, serial + 1, n, &slow, workers);
    assert!(
        matches!(site.plan_with(&cal, n), SlotPlan::Serial),
        "{LOSSES} forks in a row no faster than in order: {:?}",
        site.standing
    );
    assert!(
        matches!(site.plan_with(&cal, 2 * n), SlotPlan::Measure(_)),
        "twice the slots probe again"
    );
}

/// A fork is judged by its own update, not the slots' mean times their
/// count: one whose parts cost less than a fork pays at lost though it
/// beat their sum, and one that took no less than its parts' sum lost.
#[test]
fn a_fork_loses_against_its_own_update() {
    let cal = Calibration { t: 1 << 10, shift: 4 };
    let (n, each, workers) = (64, cal.t / 8, 4);
    let serial = each * n as u64;
    let mut site = SlotSite::default();
    let cheap = parts(&[cal.t / 4, cal.t / 4]);
    next_fork(&mut site, &cal, n, each);
    site.forked_with(&cal, cal.t / 4 + 1, n, &cheap, workers);
    // one part did nearly all of the update's work
    next_fork(&mut site, &cal, n, each);
    site.forked_with(&cal, serial / 2 + 2, n, &parts(&[serial / 2, 1]), workers);
    assert!(matches!(site.standing, Slots::Measured { losses: 2, .. }));
    next_fork(&mut site, &cal, n, each);
    site.forked_with(&cal, cal.t / 4 + 1, n, &cheap, workers);
    assert!(
        matches!(site.plan_with(&cal, n), SlotPlan::Serial),
        "{LOSSES} forks in a row that lost their own updates: {:?}",
        site.standing
    );
}

#[test]
fn a_fork_pays_its_overhead_in_each_half() {
    let cal = Calibration { t: 1 << 10, shift: 4 };
    let (n, each, workers): (usize, _, _) = (64, cal.t / 8, 4);
    let t = cal.t;
    let grain = 8.max(n.div_ceil(crate::branch::eval_workers() * 4));
    let mut site = SlotSite::default();
    assert_eq!(next_fork(&mut site, &cal, n, each), grain);
    // eight parts of T on four workers take 2T; the fork took 4T more
    site.forked_with(&cal, 2 * t + 4 * t, n, &parts(&[t; 8]), workers);
    assert_eq!(site.overhead, 2 * t);
    assert_eq!(
        next_fork(&mut site, &cal, n, each),
        grain,
        "the overhead is the fork's, so a range still costs T"
    );
    // 6T more: halves of 5T, more than the slots
    site.forked_with(&cal, 2 * t + 6 * t, n, &parts(&[t; 8]), workers);
    assert_eq!(site.overhead, 4 * t);
    loop {
        match site.plan_with(&cal, n) {
            SlotPlan::Measure(_) => site.measured_with(&cal, each * n as u64, n),
            SlotPlan::Serial => break,
            SlotPlan::Fork { .. } => panic!("8T of slots forked at 5T a half"),
        }
    }
    assert!(matches!(site.plan_with(&cal, 79), SlotPlan::Serial));
    assert!(
        matches!(site.plan_with(&cal, 80), SlotPlan::Measure(_)),
        "slots that reach two halves of 5T probe again"
    );
    assert_eq!(site.overhead, 2 * t, "a probe again halves the overhead");
}

/// A slot past the histogram's last bucket is estimated at its mean,
/// not the bucket's floor.
#[test]
fn dear_slots_are_estimated_past_the_last_bucket() {
    // T in bucket T_BUCKET, as a measured threshold is: the last
    // bucket's floor is 8T
    let cal = Calibration { t: 1 << 20, shift: 20 - T_BUCKET };
    assert_eq!(cal.floor(Hist::TOP), 8 * cal.t);
    let (n, each) = (4, 64 * cal.t);
    let mut site = SlotSite::default();
    let grain = next_fork(&mut site, &cal, n, each);
    assert_eq!(grain, 1);
    // a fork that took 32T beyond its parts: halves of 17T, which two of
    // these slots cover, where two of the last bucket's floor, 8T, do not
    site.forked_with(&cal, 64 * cal.t + 32 * cal.t, n, &parts(&[64 * cal.t; 4]), 4);
    assert_eq!(site.overhead, 16 * cal.t);
    assert_eq!(next_fork(&mut site, &cal, n, each), 1);
}

#[test]
fn threshold_floors_in_time() {
    // a 24 MHz counter (Apple's CNTVCT_EL0): a 10 us wake is 240 ticks
    assert_eq!(threshold(240, 0.024), 960);
    assert_eq!(threshold(1, 0.024), 24, "the floor is a microsecond");
    // a 3 GHz TSC
    assert_eq!(threshold(100, 3.0), 3000);
    assert_eq!(threshold(30_000, 3.0), 120_000);
}

#[test]
fn hist_p75_and_decay() {
    let cal = Calibration { t: 1 << 10, shift: 4 };
    let mut h = Hist::default();
    for _ in 0..3 {
        h.add(&cal, 1 << 12);
    }
    h.add(&cal, 1 << 20);
    assert_eq!(h.p75(), 8);
    for _ in 0..200 {
        h.add(&cal, 1 << 6);
    }
    assert!(h.n < Hist::DECAY);
    assert_eq!(h.p75(), 2);
}

/// A kernel loop's probe runs a batch of slots only while its slots
/// are unknown or cheap: a settled loop of dear slots probes one and
/// forks the rest.
#[test]
fn loop_site_batches_only_cheap_probes() {
    let cal = Calibration { t: 1 << 10, shift: 4 };
    let heavy = LoopSite::default();
    assert_eq!(heavy.probes(&cal, 32), Some(PROBE_BATCH));
    assert_eq!(heavy.probes(&cal, 8), Some(8));
    heavy.grain(&cal, (1 << 12, 4), 28);
    assert_eq!(heavy.probes(&cal, 32), Some(1));
    let cheap = LoopSite::default();
    cheap.grain(&cal, (1 << 4, 4), 28);
    assert_eq!(cheap.probes(&cal, 32), Some(PROBE_BATCH));
    let unsettled = LoopSite::default();
    unsettled.grain(&cal, (1 << 12, 1), 31);
    assert_eq!(unsettled.probes(&cal, 32), Some(3));
}

/// A loop as long as its estimate's serial bound, `2T / est` rounded
/// down, cannot pay for a fork and runs untimed.
#[test]
fn loop_site_runs_the_longest_unpaying_loop_untimed() {
    let cal = Calibration { t: 1000, shift: 0 };
    let l = LoopSite::default();
    // slots at 64 ticks: 31 of them are 1984 ticks, under 2T
    assert_eq!(l.grain(&cal, (64, 4), 0), None);
    assert!(l.untimed(31));
    assert!(!l.untimed(32), "32 slots reach 2T");
}

static CAL: Calibration = Calibration { t: 1 << 10, shift: 4 };

/// Time children at `each` ticks apiece.
fn time_each(mut m: Meter<'_>, each: &[u64]) {
    for (i, dt) in each.iter().enumerate() {
        m.timed(i, *dt);
    }
    m.done(each.len());
}

/// One measured update of `site`'s children at `each` ticks apiece.
fn measure(site: &mut ForkSite, each: &[u64]) {
    let Plan::Measure(m) = site.plan_with(&CAL, each.len()) else {
        panic!("the site did not measure: {:?}", site.0)
    };
    time_each(m, each)
}

fn forks(site: &mut ForkSite, n: usize) -> bool {
    matches!(site.plan_with(&CAL, n), Plan::Fork(_))
}

#[test]
fn fork_site_measures_what_reaches_2t_and_forks_what_pays() {
    let mut site = ForkSite::default();
    measure(&mut site, &[CAL.t, CAL.t]);
    assert!(matches!(site.0, Site::Measured(_)), "2T total measures each child");
    for _ in 0..SETTLE {
        measure(&mut site, &[4 * CAL.t, 4 * CAL.t]);
    }
    assert!(forks(&mut site, 2), "two settled children at 4T fork");
    assert!(
        matches!(site.plan_with(&CAL, 3), Plan::Measure(_)),
        "a change in the children's count probes again"
    );
    assert!(matches!(site.0, Site::Probe { left: PROBES }));
}

#[test]
fn fork_site_turns_serial_after_its_probes_and_reprobes() {
    let mut site = ForkSite::default();
    for _ in 0..PROBES {
        measure(&mut site, &[CAL.t / 2, CAL.t]);
    }
    assert!(matches!(site.0, Site::Serial { countdown: RECHECK }));
    for _ in 0..RECHECK {
        assert!(matches!(site.plan_with(&CAL, 2), Plan::Serial));
    }
    assert!(
        matches!(site.plan_with(&CAL, 2), Plan::Measure(_)),
        "RECHECK updates on, the site probes again"
    );
    assert!(matches!(site.0, Site::Probe { left: PROBES }));
}

#[test]
fn fork_site_settles_over_a_child_never_timed() {
    let mut site = ForkSite::default();
    measure(&mut site, &[2 * CAL.t, 0, 0]);
    for _ in 0..SETTLE {
        let Plan::Measure(mut m) = site.plan_with(&CAL, 3) else { panic!() };
        m.timed(0, 4 * CAL.t);
        m.timed(2, 4 * CAL.t);
        m.done(3);
    }
    let Site::Measured(m) = &site.0 else { panic!("{:?}", site.0) };
    assert!(m.settled, "a child never timed does not hold the site unsettled");
    assert_eq!(m.prefix[2], m.prefix[1], "and is estimated at nothing");
    assert!(forks(&mut site, 3));
}

#[test]
fn fork_site_that_settles_unpaying_turns_serial() {
    let mut site = ForkSite::default();
    measure(&mut site, &[3 * CAL.t, CAL.t / 8]);
    for _ in 0..SETTLE - 1 {
        measure(&mut site, &[3 * CAL.t, CAL.t / 8]);
        assert!(matches!(site.0, Site::Measured(_)), "unsettled, it keeps measuring");
    }
    measure(&mut site, &[3 * CAL.t, CAL.t / 8]);
    assert!(
        matches!(site.0, Site::Serial { countdown: RECHECK }),
        "settled, a side under T pays for no fork: {:?}",
        site.0
    );
}

/// One update of `site`'s children at `each` ticks apiece: whether it
/// forked.
fn update(site: &mut ForkSite, each: &[u64]) -> bool {
    match site.plan_with(&CAL, each.len()) {
        Plan::Measure(m) => {
            time_each(m, each);
            false
        }
        Plan::Fork(_) => true,
        Plan::Serial => false,
    }
}

/// A settled site whose children turn cheap stops forking within a
/// few histogram turnovers, however long its sampling period grew.
#[test]
fn fork_site_follows_children_that_turn_cheap() {
    let mut site = ForkSite::default();
    for _ in 0..4096 {
        update(&mut site, &[4 * CAL.t, 4 * CAL.t]);
    }
    let Site::Measured(m) = &site.0 else { panic!("{:?}", site.0) };
    assert_eq!(m.sampler.period, MAX_PERIOD);
    let mut forked = 0;
    while !matches!(site.0, Site::Serial { .. }) && forked < 4096 {
        forked += update(&mut site, &[CAL.t / 64, CAL.t / 64]) as usize;
    }
    assert!(matches!(site.0, Site::Serial { .. }), "{:?}", site.0);
    assert!(forked < 64, "cheap children forked {forked} times");
}

/// A child that turns dear moves its site's split as soon.
#[test]
fn fork_site_follows_a_child_that_turns_dear() {
    let mut site = ForkSite::default();
    for _ in 0..4096 {
        update(&mut site, &[4 * CAL.t, 4 * CAL.t, CAL.t / 64]);
    }
    let mut stale = 0;
    while stale < 4096 {
        let Site::Measured(m) = &site.0 else { panic!("{:?}", site.0) };
        if m.prefix[3] - m.prefix[2] >= 4 * CAL.t {
            break;
        }
        update(&mut site, &[4 * CAL.t, 4 * CAL.t, 16 * CAL.t]);
        stale += 1;
    }
    assert!(stale < 64, "the dear child was estimated cheap {stale} updates");
}

/// A settled site whose children's times stay within a bucket of
/// their estimates keeps its period.
#[test]
fn fork_site_keeps_its_period_over_agreeing_samples() {
    let mut site = ForkSite::default();
    let mut x = 1u64;
    for _ in 0..4096 {
        x = x.wrapping_mul(6364136223846793005).wrapping_add(1442695040888963407);
        let first = if x >> 60 == 0 { 4 * CAL.t } else { 8 * CAL.t };
        update(&mut site, &[first, 4 * CAL.t]);
    }
    let Site::Measured(m) = &site.0 else { panic!("{:?}", site.0) };
    assert_eq!(m.sampler.period, MAX_PERIOD);
}

/// One update of `n` standing slots at `each` ticks apiece: whether
/// it forked.
fn slots_update(site: &mut SlotSite, n: usize, each: u64) -> bool {
    match site.plan_with(&CAL, n) {
        SlotPlan::Measure(_) => {
            site.measured_with(&CAL, each * n as u64, n);
            false
        }
        SlotPlan::Fork { .. } => true,
        SlotPlan::Serial => false,
    }
}

/// Slots that turn cheap stop forking within a few histogram
/// turnovers, however long the sampling period grew.
#[test]
fn slot_site_follows_slots_that_turn_cheap() {
    let mut site = SlotSite::default();
    for _ in 0..4096 {
        slots_update(&mut site, 8, CAL.t);
    }
    let Slots::Measured { sampler, .. } = &site.standing else { panic!() };
    assert_eq!(sampler.period, MAX_PERIOD);
    let mut forked = 0;
    while !matches!(site.standing, Slots::Serial { .. }) && forked < 4096 {
        forked += slots_update(&mut site, 8, CAL.t / 64) as usize;
    }
    assert!(matches!(site.standing, Slots::Serial { .. }), "{:?}", site.standing);
    assert!(forked < 64, "cheap slots forked {forked} times");
}

/// A process that may start no thread measures no threshold, and
/// neither starting the measurement nor asking for it panics.
#[cfg(unix)]
#[test]
fn no_thread_leaves_the_threshold_unmeasured() {
    const CHILD: &str = "GRAPHIX_COST_NO_THREAD_CHILD";
    if std::env::var_os(CHILD).is_some() {
        let none = libc::rlimit { rlim_cur: 0, rlim_max: 0 };
        // SAFETY: setrlimit reads the struct it is handed.
        assert_eq!(unsafe { libc::setrlimit(libc::RLIMIT_NPROC, &none) }, 0);
        if std::thread::Builder::new().spawn(|| ()).is_ok() {
            // a privileged user is not held to the limit
            return;
        }
        assert!(calibrate().is_none());
        assert!(calibration().is_none());
        return;
    }
    let out = std::process::Command::new(std::env::current_exe().unwrap())
        .args([
            "--exact",
            "cost::tests::no_thread_leaves_the_threshold_unmeasured",
            "--nocapture",
            "--include-ignored",
        ])
        .env(CHILD, "1")
        .env_remove("GRAPHIX_PAR_T")
        .output()
        .unwrap();
    assert!(out.status.success(), "{}", String::from_utf8_lossy(&out.stderr));
}

/// Under `Auto`, a single-worker pool plans serial at every fork site,
/// slot site, and probe plan, while `Force` still forks.
#[test]
fn one_worker_auto_never_forks() {
    const CHILD: &str = "GRAPHIX_COST_ONE_WORKER_CHILD";
    if std::env::var_os(CHILD).is_some() {
        fix_calibration(1);
        let mut state = crate::rt::GXRt::new_state().expect("new_state");
        assert_eq!(state.control.eval_workers(), 1);
        let control = state.control.clone();
        let mut fork_site = ForkSite::default();
        fork_site.1.decided_by_analysis(Some(true));
        let mut slot_site = SlotSite::default();
        slot_site.siblings.decided_by_analysis(Some(true));
        crate::with_control(&control, || {
            state.control.set_par_mode(ParMode::Auto);
            assert!(matches!(fork_site.plan(&state.view(), 4), Plan::Serial));
            assert!(matches!(slot_site.plan(&state.view(), 8), SlotPlan::Serial));
            assert!(matches!(ProbePlan::of(ParMode::Auto, 16, None), ProbePlan::Serial));
            state.control.set_par_mode(ParMode::Force);
            assert!(matches!(fork_site.plan(&state.view(), 4), Plan::Fork(_)));
            assert!(matches!(slot_site.plan(&state.view(), 8), SlotPlan::Fork { .. }));
            assert!(matches!(
                ProbePlan::of(ParMode::Force, 16, None),
                ProbePlan::Fork { .. }
            ));
        });
        return;
    }
    let out = std::process::Command::new(std::env::current_exe().unwrap())
        .args([
            "--exact",
            "cost::tests::one_worker_auto_never_forks",
            "--nocapture",
            "--include-ignored",
        ])
        .env(CHILD, "1")
        .env("GRAPHIX_EVAL_THREADS", "1")
        .output()
        .unwrap();
    assert!(out.status.success(), "{}", String::from_utf8_lossy(&out.stderr));
}

#[test]
fn extreme_calibration_does_not_overflow() {
    let clamped = calibration_of(u64::MAX);
    assert_eq!(clamped.t, MAX_T);
    assert_eq!(clamped.shift, 48 - T_BUCKET);
    assert_eq!(clamped.floor(Hist::TOP), 1u64 << (48 - T_BUCKET + Hist::TOP as u32));
    assert_eq!(calibration_of(0).t, 1);

    // Even an unclamped extreme Calibration saturates rather than panicking.
    static EXTREME: Calibration = Calibration { t: u64::MAX, shift: 51 };
    assert_eq!(EXTREME.floor(Hist::TOP), u64::MAX);
    assert_eq!(EXTREME.floor(13), u64::MAX);

    let mut fork = ForkSite::default();
    let Plan::Measure(mut m) = fork.plan_with(&EXTREME, 2) else { panic!() };
    m.timed(0, u64::MAX);
    m.timed(1, u64::MAX);
    m.done(2);
    assert!(matches!(fork.0, Site::Measured(_)));
    let Plan::Measure(mut m) = fork.plan_with(&EXTREME, 2) else { panic!() };
    m.timed(0, u64::MAX);
    m.timed(1, u64::MAX);
    m.done(2);

    let prefix = [0, u64::MAX, u64::MAX];
    assert_eq!(Splits::Weighted { prefix: &prefix, t: EXTREME.t }.split(0, 2), None);

    let mut slots = SlotSite::default();
    assert!(matches!(slots.plan_with(&EXTREME, 4), SlotPlan::Measure(_)));
    slots.measured_with(&EXTREME, u64::MAX, 4);
    assert!(matches!(slots.standing, Slots::Measured { .. }));
    for _ in 0..SETTLE {
        slots.measured_with(&EXTREME, u64::MAX, 4);
    }
    let _ = slots.plan_with(&EXTREME, 4);

    let mut probe = ProbeSite::default();
    for _ in 0..SETTLE {
        probe.probed(&EXTREME, u64::MAX);
    }
    let _ = probe.grain(&EXTREME, 16, RANGES_PER_WORKER);

    let loop_site = LoopSite::default();
    assert_eq!(loop_site.grain(&EXTREME, (1, SETTLE as usize), 4), None);
    assert_eq!(loop_site.grain(&clamped, (1, SETTLE as usize), 4), None);
}
