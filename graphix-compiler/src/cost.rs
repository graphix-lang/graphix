//! The parallel evaluator's cost model (`design/parallel_eval.md` §5):
//! what a fork point measures of its children under [`ParMode::Auto`],
//! and where it forks.

use crate::{ExecCtx, Node, analysis, branch::saturated};
use bytes::{Buf, BufMut};
use graphix_types::{eval_pool::EvalPool, stack::ParMode};
use netidx_core::pack::{Pack, PackError};
use parking_lot::Mutex;
use std::{
    sync::{
        LazyLock, OnceLock,
        atomic::{AtomicBool, AtomicU32, AtomicU64, Ordering},
    },
    time::{Duration, Instant},
};

/// The platform's cheapest monotonic counter. Ticks are never converted
/// to time: the fork threshold is calibrated in ticks.
#[inline(always)]
pub fn ticks() -> u64 {
    #[cfg(target_arch = "x86_64")]
    {
        // SAFETY: rdtsc has no preconditions on x86_64.
        unsafe { core::arch::x86_64::_rdtsc() }
    }
    #[cfg(target_arch = "aarch64")]
    {
        let t: u64;
        // SAFETY: the virtual counter is readable from user mode.
        unsafe {
            core::arch::asm!("mrs {}, cntvct_el0", out(reg) t, options(nomem, nostack))
        };
        t
    }
    #[cfg(not(any(target_arch = "x86_64", target_arch = "aarch64")))]
    {
        static START: std::sync::LazyLock<std::time::Instant> =
            std::sync::LazyLock::new(std::time::Instant::now);
        START.elapsed().as_nanos() as u64
    }
}

/// The ticks since `t0`; a counter that reads backwards (a thread moved
/// between unsynchronised TSCs) reads as none.
#[inline(always)]
pub fn ticks_since(t0: u64) -> u64 {
    ticks().saturating_sub(t0)
}

/// The fork threshold `t`: a side of a fork must be estimated at `t`
/// ticks or more. Buckets are `log2(ticks) - shift`, with `t` in bucket
/// [`T_BUCKET`].
#[derive(Debug, Clone, Copy)]
pub struct Calibration {
    pub t: u64,
    shift: u32,
}

/// The bucket `T` falls in: bucket 0 starts between `T/8192` and
/// `T/4096`, near the cost of a cheap slot, and bucket 15 at `8T`.
const T_BUCKET: u32 = 12;

/// How many threshold multiples of a stolen job's start latency.
const T_PER_WAKE: u64 = 4;

/// The least threshold, in time: the counter's rate varies by three
/// orders of magnitude between hosts.
const T_FLOOR: Duration = Duration::from_micros(1);

static CALIBRATION: OnceLock<Calibration> = OnceLock::new();

/// The calibration, or `None` while it is being measured or when it
/// could not be (no thread to measure on): until then nothing forks
/// under `Auto`, and nothing waits for it. The first call starts the
/// measurement, unless [`start_calibration`] did.
pub fn calibration() -> Option<&'static Calibration> {
    if let Some(c) = CALIBRATION.get() {
        return Some(c);
    }
    start_calibration();
    CALIBRATION.get()
}

/// Start measuring the fork threshold on a thread of its own, once per
/// process (`GRAPHIX_PAR_T` fixes it instead). A runtime that runs under
/// `Auto` starts it when it is constructed, so the measurement is
/// usually over by its first fork point.
pub fn start_calibration() {
    static STARTED: AtomicBool = AtomicBool::new(false);
    static FIXED: LazyLock<Option<u64>> = LazyLock::new(|| {
        graphix_types::stack::env_count("GRAPHIX_PAR_T", 0, "measuring the threshold")
    });
    if let Some(t) = *FIXED {
        return fix_calibration(t);
    }
    if !STARTED.load(Ordering::Relaxed) && !STARTED.swap(true, Ordering::Relaxed) {
        let spawned = std::thread::Builder::new()
            .name("graphix-par-calibrate".into())
            .spawn(|| {
                if let Some(c) = calibrate() {
                    let _ = CALIBRATION.set(c);
                }
            });
        if let Err(e) = spawned {
            log::warn!(
                "the fork threshold is not measured, nothing forks under Auto: {e}"
            )
        }
    }
}

/// Upper bound on a fork threshold: large enough that `RECHECK * t`
/// and `floor(Hist::TOP)` stay well below `u64::MAX`.
const MAX_T: u64 = 1 << 48;

fn calibration_of(t: u64) -> Calibration {
    let t = t.clamp(1, MAX_T);
    let shift = (63 - t.leading_zeros()).saturating_sub(T_BUCKET);
    Calibration { t, shift }
}

/// Fix the fork threshold at `t` ticks for the process, in place of the
/// measurement, unless one landed already. A tiny `t` makes every
/// `Auto` site probe and then fork (the fuzzer's `Auto` runs).
pub fn fix_calibration(t: u64) {
    let _ = CALIBRATION.set(calibration_of(t));
}

/// The workers of the pool the calibration measures, at most.
const CALIBRATION_WORKERS: usize = 2;

/// Whether `Auto` may fork onto a pool of `workers` workers: fewer than
/// two leaves nothing to steal work, so a fork only pays overhead.
#[inline]
fn auto_can_fork(workers: usize) -> bool {
    workers >= 2
}

/// The latency, in ticks, from handing an idle evaluation pool a job to
/// the job starting: the cost a fork pays when its right side is
/// stolen. `None` when no pool to measure could be built.
fn calibrate() -> Option<Calibration> {
    // a pool of its own, which nothing else forks onto
    let workers = CALIBRATION_WORKERS.min(graphix_types::stack::eval_threads());
    let pool = EvalPool::build(workers, |t| {
        std::thread::Builder::new()
            .name("graphix-par-calibrate-worker".into())
            .spawn(|| t.run())
            .map(drop)
    })
    .inspect_err(|e| {
        log::warn!("the fork threshold is not measured, nothing forks under Auto: {e}")
    })
    .ok()?;
    let (tick0, start) = (ticks(), Instant::now());
    let mut wakes = [0u64; 9];
    for w in wakes.iter_mut() {
        // let the worker park
        std::thread::sleep(Duration::from_millis(2));
        let t0 = ticks();
        *w = pool.install(ticks).saturating_sub(t0);
    }
    wakes.sort_unstable();
    // contention only adds to a wake: the lower quartile is the pool's
    let per_ns = ticks_since(tick0) as f64 / start.elapsed().as_nanos().max(1) as f64;
    let t = threshold(wakes[wakes.len() / 4], per_ns);
    if crate::dbgenv::graphix_dbg_par() {
        eprintln!("PAR calibrated: wakes {wakes:?} ticks, {per_ns:.3} ticks/ns, T = {t}");
    }
    Some(calibration_of(t))
}

/// The fork threshold for a pool that wakes in `wake` ticks, on a counter
/// running at `per_ns` ticks a nanosecond.
fn threshold(wake: u64, per_ns: f64) -> u64 {
    let floor = (T_FLOOR.as_nanos() as f64 * per_ns) as u64;
    wake.saturating_mul(T_PER_WAKE).max(floor).max(1)
}

impl Calibration {
    fn bucket(&self, ticks: u64) -> usize {
        let log = 63u32.saturating_sub(ticks.max(1).leading_zeros());
        log.saturating_sub(self.shift).min(Hist::TOP as u32) as usize
    }

    /// The least tick count bucket `b` holds.
    fn floor(&self, b: u8) -> u64 {
        1u64.checked_shl((b as u32).saturating_add(self.shift)).unwrap_or(u64::MAX)
    }

    /// Whether a sample of `ticks` contradicts an estimate in bucket `b`.
    fn contradicts(&self, ticks: u64, b: u8) -> bool {
        self.bucket(ticks).abs_diff(b as usize) >= CONTRADICTS
    }
}

/// The buckets a sample lies from its estimate's to contradict it: a
/// settled site whose sample contradicts its estimates samples every
/// update until its histograms follow.
const CONTRADICTS: usize = 2;

/// A log2 histogram of tick counts. Old samples fade: the counts halve
/// whenever their total reaches [`Hist::DECAY`].
#[derive(Debug, Default, Clone)]
struct Hist {
    counts: [u16; 16],
    n: u16,
}

impl Hist {
    const DECAY: u16 = 64;

    /// The last bucket, which holds every count from `8T` up.
    const TOP: u8 = 15;

    fn add(&mut self, cal: &Calibration, ticks: u64) {
        self.counts[cal.bucket(ticks)] += 1;
        self.n += 1;
        if self.n >= Self::DECAY {
            self.n = 0;
            for c in self.counts.iter_mut() {
                *c /= 2;
                self.n += *c;
            }
        }
    }

    /// The bucket holding the 75th percentile.
    fn p75(&self) -> u8 {
        let want = (self.n as u32 * 3).div_ceil(4).max(1);
        let mut seen = 0u32;
        for (b, c) in self.counts.iter().enumerate() {
            seen += *c as u32;
            if seen >= want {
                return b as u8;
            }
        }
        Self::TOP
    }
}

/// Samples a site takes before its estimates decide anything.
const SETTLE: u16 = 4;

/// Updates between re-probes of a site no fork can pay at.
const RECHECK: u16 = 1024;

/// The longest sampling period at a settled site is `2^MAX_PERIOD`.
const MAX_PERIOD: u8 = 8;

/// Probes a fresh site takes before it is judged serial.
const PROBES: u8 = 2;

/// A sampling schedule: due every update until settled, then the period
/// doubles while the decision holds and drops to one when it changes.
#[derive(Debug, Default)]
struct Sampler {
    countdown: u16,
    period: u8,
}

impl Sampler {
    fn due(&mut self) -> bool {
        match self.countdown.checked_sub(1) {
            None => true,
            Some(c) => {
                self.countdown = c;
                false
            }
        }
    }

    fn sampled(&mut self, settled: bool, changed: bool) {
        self.period = match (settled, changed) {
            (false, _) | (true, true) => 0,
            (true, false) => (self.period + 1).min(MAX_PERIOD),
        };
        self.countdown = (1u16 << self.period) - 1;
    }
}

/// What a fork point does this update.
pub enum Plan<'a> {
    /// Update the children in order.
    Serial,
    /// Update the children in order, timing each, then [`Meter::done`].
    Measure(Meter<'a>),
    /// Fork where [`Splits::split`] says.
    Fork(Splits<'a>),
}

/// A fork point over children that differ (a block's run, a call's
/// arguments, a constructor's fields, an operator's operands): its
/// state under `Auto`.
#[derive(Debug, Default)]
pub struct ForkSite(Site, pub(crate) Siblings);

/// Whether a fork point's children may run in parallel at all
/// ([`crate::analysis::independent`]): decided once, by the analysis
/// that reached the fork point or else at its first update. A question
/// whose answer rests on a call not bound yet is asked again only once
/// the runtime has bound something since ([`crate::Control::rebuilds`]).
/// Children not known independent run in order.
#[derive(Debug, Default)]
pub struct Siblings {
    decided: OnceLock<bool>,
    /// The runtime's rebuild count when the question was last left open.
    open_at: Option<u64>,
}

impl Siblings {
    /// Whether the siblings are known independent.
    pub fn independent(&self) -> bool {
        self.decided.get() == Some(&true)
    }

    pub(crate) fn decided(&self) -> bool {
        self.decided.get().is_some()
    }

    /// Take the analysis's verdict, unless one stands.
    pub(crate) fn decided_by_analysis(&self, independent: Option<bool>) {
        if let Some(v) = independent {
            let _ = self.decided.set(v);
        }
    }

    /// Decide whether `n` siblings are independent, unless that is
    /// decided, or open with nothing bound since it was asked.
    pub(crate) fn decide<'a>(
        &mut self,
        ctx: &ExecCtx<'_>,
        n: usize,
        children: impl Iterator<Item = &'a Node> + Clone,
        sites: analysis::Sites,
    ) {
        if self.decided() || n < 2 || ctx.fork_mode() == ParMode::Off {
            return;
        }
        let rebuilds = ctx.control.rebuilds();
        if self.open_at == Some(rebuilds) {
            return;
        }
        if !analysis::two_work(children.clone()) {
            let _ = self.decided.set(true);
            return;
        }
        ctx.control.verdict_asked();
        match analysis::independent(children, ctx, sites) {
            Some(v) => {
                let _ = self.decided.set(v);
            }
            None => self.open_at = Some(rebuilds),
        }
    }
}

#[derive(Debug)]
enum Site {
    /// Fresh: the next updates measure the children's total.
    Probe {
        left: u8,
    },
    /// No fork pays here; probe again after `countdown` updates.
    Serial {
        countdown: u16,
    },
    Measured(Box<Measured>),
}

impl Default for Site {
    fn default() -> Self {
        Site::Probe { left: PROBES }
    }
}

#[derive(Debug)]
struct Measured {
    hist: Box<[Hist]>,
    /// Each child's p75 bucket at the last sample.
    p75: Box<[u8]>,
    /// Prefix sums of the children's estimates: `prefix[i]` is the
    /// estimate of children `0..i`.
    prefix: Box<[u64]>,
    sampler: Sampler,
    settled: bool,
}

impl ForkSite {
    /// The site of a run a block plan made, whose statements the plan
    /// already found independent.
    pub fn planned() -> Self {
        let site = Self::default();
        site.1.decided_by_analysis(Some(true));
        site
    }

    /// Decide whether the site's `n` children are independent
    /// ([`Siblings::decide`]); dependent ones always run in order.
    #[inline]
    pub fn decide_siblings<'a>(
        &mut self,
        ctx: &ExecCtx<'_>,
        n: usize,
        children: impl Iterator<Item = &'a Node> + Clone,
    ) {
        self.1.decide(ctx, n, children, analysis::Sites::Statements)
    }

    /// The site's verdict, which an image carries: a warm start's first
    /// cycle decides as the cold compile's analysis did.
    pub(crate) fn image_encode(&self, buf: &mut impl BufMut) -> Result<(), PackError> {
        self.1.decided.get().copied().encode(buf)
    }

    /// A fresh site holding the verdict [`Self::image_encode`] wrote.
    pub(crate) fn image_decode(buf: &mut impl Buf) -> Result<Self, PackError> {
        let site = Self::default();
        site.1.decided_by_analysis(Option::<bool>::decode(buf)?);
        Ok(site)
    }

    /// What this update does with the site's `n` children.
    #[inline]
    pub fn plan(&mut self, ctx: &ExecCtx<'_>, n: usize) -> Plan<'_> {
        match ctx.fork_mode() {
            ParMode::Off => Plan::Serial,
            _ if n < 2 || !self.1.independent() || ctx.control.eval_unavailable() => {
                Plan::Serial
            }
            ParMode::Force => Plan::Fork(Splits::Halves),
            ParMode::Auto if !auto_can_fork(ctx.control.eval_workers()) => Plan::Serial,
            ParMode::Auto => self.plan_auto(n),
        }
    }

    fn plan_auto(&mut self, n: usize) -> Plan<'_> {
        match calibration() {
            None => Plan::Serial,
            Some(cal) => self.plan_with(cal, n),
        }
    }

    fn plan_with(&mut self, cal: &'static Calibration, n: usize) -> Plan<'_> {
        match &mut self.0 {
            Site::Probe { .. } => Plan::Measure(Meter::new(self, cal, n)),
            Site::Serial { countdown } => match countdown.checked_sub(1) {
                Some(c) => {
                    *countdown = c;
                    Plan::Serial
                }
                None => {
                    self.0 = Site::Probe { left: PROBES };
                    Plan::Measure(Meter::new(self, cal, n))
                }
            },
            Site::Measured(m) if m.hist.len() != n => {
                self.0 = Site::default();
                Plan::Measure(Meter::new(self, cal, n))
            }
            Site::Measured(m) => {
                if m.sampler.due() || !m.settled {
                    return Plan::Measure(Meter::new(self, cal, n));
                }
                if saturated() {
                    return Plan::Serial;
                }
                let Site::Measured(m) = &self.0 else { unreachable!() };
                Plan::Fork(Splits::Weighted { prefix: &m.prefix, t: cal.t })
            }
        }
    }
}

/// Times a measured update's children.
pub struct Meter<'a> {
    site: &'a mut ForkSite,
    cal: &'static Calibration,
    total: u64,
    /// A child's time contradicted its settled estimate.
    contradicted: bool,
}

impl<'a> Meter<'a> {
    fn new(site: &'a mut ForkSite, cal: &'static Calibration, n: usize) -> Self {
        if let Site::Measured(m) = &site.0 {
            debug_assert_eq!(m.hist.len(), n);
        }
        Self { site, cal, total: 0, contradicted: false }
    }

    /// Run child `i`'s update `f`, timed.
    #[inline]
    pub fn time<T>(&mut self, i: usize, f: impl FnOnce() -> T) -> T {
        let t0 = ticks();
        let r = f();
        self.timed(i, ticks_since(t0));
        r
    }

    /// Child `i`'s update took `dt` ticks.
    fn timed(&mut self, i: usize, dt: u64) {
        self.total = self.total.saturating_add(dt);
        if let Site::Measured(m) = &mut self.site.0 {
            self.contradicted |= m.settled && self.cal.contradicts(dt, m.p75[i]);
            m.hist[i].add(self.cal, dt);
        }
    }

    /// The update is over: revise the estimates and the schedule.
    pub fn done(self, n: usize) {
        let cal = self.cal;
        let two_t = cal.t.saturating_mul(2);
        match &mut self.site.0 {
            Site::Probe { left } => {
                if self.total >= two_t {
                    self.site.0 = Site::Measured(Box::new(Measured {
                        hist: vec![Hist::default(); n].into(),
                        p75: vec![0; n].into(),
                        prefix: vec![0; n + 1].into(),
                        sampler: Sampler::default(),
                        settled: false,
                    }));
                } else if *left <= 1 {
                    self.site.0 = Site::Serial { countdown: RECHECK };
                } else {
                    *left -= 1;
                }
            }
            Site::Serial { .. } => unreachable!("a serial site is not measured"),
            Site::Measured(m) => {
                let paid = m.settled
                    && Splits::Weighted { prefix: &m.prefix, t: cal.t }
                        .split(0, n)
                        .is_some();
                let mut changed = self.contradicted || (paid && self.total < two_t);
                for (i, h) in m.hist.iter().enumerate() {
                    let b = h.p75();
                    changed |= m.p75[i] != b;
                    m.p75[i] = b;
                    // a child the meter never timed (an omitted default) costs nothing
                    let est = if h.n == 0 { 0 } else { cal.floor(b) };
                    m.prefix[i + 1] = m.prefix[i].saturating_add(est);
                }
                m.settled |= m.hist.iter().all(|h| h.n == 0 || h.n >= SETTLE);
                m.sampler.sampled(m.settled, changed);
                let pays = Splits::Weighted { prefix: &m.prefix, t: cal.t }
                    .split(0, n)
                    .is_some();
                if m.settled && !pays {
                    self.site.0 = Site::Serial { countdown: RECHECK };
                }
            }
        }
    }
}

/// Where a forking update splits its children.
#[derive(Clone, Copy)]
pub enum Splits<'a> {
    /// Every range splits in half (`Force`).
    Halves,
    /// A range splits at its estimated midpoint when both sides reach `t`.
    Weighted { prefix: &'a [u64], t: u64 },
}

impl Splits<'_> {
    /// Where to fork children `lo..hi`, absolute indices, or `None` to
    /// update them in order.
    pub fn split(&self, lo: usize, hi: usize) -> Option<usize> {
        if hi - lo < 2 {
            return None;
        }
        match *self {
            Splits::Halves => Some(lo + (hi - lo) / 2),
            Splits::Weighted { prefix, t } => {
                let (base, total) = (prefix[lo], prefix[hi] - prefix[lo]);
                if total < t.saturating_mul(2) {
                    return None;
                }
                let half = base + total / 2;
                let m = lo + 1 + prefix[lo + 1..hi].partition_point(|p| *p < half);
                let m =
                    if m > lo + 1 && half - prefix[m - 1] < prefix[m.min(hi)] - half {
                        m - 1
                    } else {
                        m
                    }
                    .clamp(lo + 1, hi - 1);
                (prefix[m] - base >= t && prefix[hi] - prefix[m] >= t).then_some(m)
            }
        }
    }

    /// The ranges `lo..hi` splits into, in order: the parts a flat fork
    /// runs as siblings.
    pub fn ranges(&self, lo: usize, hi: usize, out: &mut Vec<(usize, usize)>) {
        match self.split(lo, hi) {
            Some(m) => {
                self.ranges(lo, m, out);
                self.ranges(m, hi, out)
            }
            None => out.push((lo, hi)),
        }
    }
}

/// A fork point over slots that run one body (a collection's slots):
/// one estimate per standing slot, and a [`ProbeSite`] each for fresh
/// slots' first updates and for building their instances.
#[derive(Debug, Default)]
pub struct SlotSite {
    standing: Slots,
    /// What a fork of the standing slots took beyond its parts, decayed:
    /// each half of the slots must cost the threshold plus this.
    overhead: u64,
    pub fresh: ProbeSite,
    pub build: ProbeSite,
    siblings: Siblings,
}

#[derive(Debug)]
enum Slots {
    Probe {
        left: u8,
    },
    /// In order until `countdown` runs out or the slots reach `below`,
    /// the count their estimate would pay a fork at.
    Serial {
        countdown: u16,
        below: usize,
    },
    Measured {
        hist: Hist,
        sampler: Sampler,
        est: u64,
        /// The measured ticks a slot, decayed: the serial estimate a
        /// fork must beat.
        mean: u64,
        /// The forks in a row that took no less than `mean` a slot.
        losses: u8,
    },
}

/// Forks in a row that do not beat their serial estimate before a
/// collection's slots run in order.
const LOSSES: u8 = 3;

/// The ticks a slot is estimated at: its p75 bucket's floor `est`, or,
/// past the last bucket's floor, its `mean`.
fn slot_cost(hist: &Hist, est: u64, mean: u64) -> u64 {
    if hist.p75() == Hist::TOP { est.max(mean) } else { est }
}

impl Default for Slots {
    fn default() -> Self {
        Slots::Probe { left: PROBES }
    }
}

/// The ranges per worker a collection forks into at most: enough for
/// stealing to even out the workers, few enough that the branches'
/// forks and merges stay small beside the slots.
const RANGES_PER_WORKER: usize = 4;

/// The ranges per worker a kernel loop forks into at most: a chunk
/// costs a call and a buffer, so more ranges even out slots of uneven
/// cost.
pub(crate) const CHUNKS_PER_WORKER: usize = 16;

/// The slots per range of a forced collection: `#[parallel(g)]`'s `g`,
/// one range per worker under a bare `#[parallel]`, one slot each under
/// `GRAPHIX_PAR=force`.
pub(crate) fn forced_grain(forced: Option<u32>, n: usize) -> usize {
    match forced {
        None => 1,
        Some(0) => n.div_ceil(crate::branch::eval_workers()),
        Some(g) => g as usize,
    }
}

/// The slots per range of `n` slots estimated at `est` ticks each, in
/// at most `per_worker` ranges per worker.
fn grain(cal: &Calibration, est: u64, n: usize, per_worker: usize) -> usize {
    let workers = crate::branch::eval_workers();
    usize::try_from(cal.t.div_ceil(est.max(1)))
        .unwrap_or(usize::MAX)
        .max(n.div_ceil(workers * per_worker))
}

/// What a collection's update does with its standing slots.
pub enum SlotPlan {
    Serial,
    /// Update in order and time the whole: [`SlotSite::measured`].
    Measure(u64),
    /// Fork in ranges of `grain` slots, then [`SlotSite::forked`].
    Fork {
        grain: usize,
    },
}

/// The slot count at which slots of `est` ticks each reach `2 * least`.
fn serial_below(least: u64, est: u64) -> usize {
    usize::try_from(least.saturating_mul(2).div_ceil(est.max(1))).unwrap_or(usize::MAX)
}

impl SlotSite {
    /// Decide, once, whether the slots are independent: they share one
    /// callback, so two of them stand for all; dependent slots always
    /// run in order.
    pub fn decide_siblings<'a>(
        &mut self,
        ctx: &ExecCtx<'_>,
        n: usize,
        children: impl Iterator<Item = &'a Node> + Clone,
    ) {
        self.siblings.decide(ctx, n, children, analysis::Sites::Slots)
    }

    /// Decide the siblings again at the next update: the slots' callee
    /// changed.
    pub fn redecide(&mut self) {
        self.siblings = Siblings::default()
    }

    /// Whether the slots must run in order: they are not known to be
    /// independent.
    pub fn in_order(&self) -> bool {
        !self.siblings.independent()
    }

    /// The plan for the `n` standing slots.
    #[inline]
    pub fn plan(&mut self, ctx: &ExecCtx<'_>, n: usize) -> SlotPlan {
        match ctx.fork_mode() {
            ParMode::Off => SlotPlan::Serial,
            _ if n < 2
                || !self.siblings.independent()
                || ctx.control.eval_unavailable() =>
            {
                SlotPlan::Serial
            }
            ParMode::Force => SlotPlan::Fork { grain: forced_grain(ctx.fork.forced, n) },
            ParMode::Auto if !auto_can_fork(ctx.control.eval_workers()) => {
                SlotPlan::Serial
            }
            ParMode::Auto => self.plan_auto(n),
        }
    }

    fn plan_auto(&mut self, n: usize) -> SlotPlan {
        match calibration() {
            None => SlotPlan::Serial,
            Some(cal) => self.plan_with(cal, n),
        }
    }

    /// The least ticks each half of the slots costs where a fork pays:
    /// the threshold plus what a fork here took beyond its parts.
    fn least(&self, cal: &Calibration) -> u64 {
        cal.t.saturating_add(self.overhead)
    }

    fn plan_with(&mut self, cal: &Calibration, n: usize) -> SlotPlan {
        let least = self.least(cal);
        match &mut self.standing {
            Slots::Probe { .. } => SlotPlan::Measure(ticks()),
            Slots::Serial { countdown, below } => match countdown.checked_sub(1) {
                Some(c) if n < *below => {
                    *countdown = c;
                    SlotPlan::Serial
                }
                _ => {
                    self.standing = Slots::Probe { left: PROBES };
                    self.overhead /= 2;
                    SlotPlan::Measure(ticks())
                }
            },
            Slots::Measured { hist, sampler, est, mean, .. } => {
                let cost = slot_cost(hist, *est, *mean);
                if sampler.due() || hist.n < SETTLE {
                    SlotPlan::Measure(ticks())
                } else if cost.saturating_mul(n as u64) < least.saturating_mul(2) {
                    let below = serial_below(least, cost);
                    self.standing = Slots::Serial { countdown: RECHECK, below };
                    SlotPlan::Serial
                } else if saturated() {
                    SlotPlan::Serial
                } else {
                    SlotPlan::Fork { grain: grain(cal, cost, n, RANGES_PER_WORKER) }
                }
            }
        }
    }

    /// A measured update of `n` standing slots that started at tick `t0`
    /// is over.
    pub fn measured(&mut self, t0: u64, n: usize) {
        if let Some(cal) = calibration() {
            self.measured_with(cal, ticks_since(t0), n)
        }
    }

    fn measured_with(&mut self, cal: &Calibration, total: u64, n: usize) {
        let least = self.least(cal);
        let two_least = least.saturating_mul(2);
        let each = total / n.max(1) as u64;
        match &mut self.standing {
            Slots::Probe { left } => {
                if total >= two_least {
                    self.standing = Slots::Measured {
                        hist: Hist::default(),
                        sampler: Sampler::default(),
                        est: 0,
                        mean: each,
                        losses: 0,
                    };
                } else if *left <= 1 {
                    let below = serial_below(least, each);
                    self.standing = Slots::Serial { countdown: RECHECK, below };
                } else {
                    *left -= 1;
                }
            }
            Slots::Serial { .. } => unreachable!("a serial site is not measured"),
            Slots::Measured { hist, sampler, est, mean, .. } => {
                let contradicted = hist.n >= SETTLE
                    && (cal.contradicts(each, hist.p75())
                        || (slot_cost(hist, *est, *mean).saturating_mul(n as u64)
                            >= two_least
                            && total < two_least));
                hist.add(cal, each);
                *mean = mean.saturating_mul(3).saturating_add(each) / 4;
                let e = cal.floor(hist.p75());
                let settled = hist.n >= SETTLE;
                sampler.sampled(settled, contradicted || e != *est);
                *est = e;
                let cost = slot_cost(hist, e, *mean);
                if settled && cost.saturating_mul(n as u64) < two_least {
                    let below = serial_below(least, cost);
                    self.standing = Slots::Serial { countdown: RECHECK, below };
                }
            }
        }
    }

    /// A forked update of `n` standing slots, which started at tick `t0`
    /// and ran as `parts`, is over.
    pub fn forked(&mut self, t0: u64, n: usize, parts: &Parts) {
        if let (Slots::Measured { .. }, Some(cal)) = (&self.standing, calibration()) {
            let workers = crate::branch::eval_workers();
            self.forked_with(cal, ticks_since(t0), n, parts, workers)
        }
    }

    /// Learn what a fork of `n` slots on `workers` workers took beyond
    /// its parts, and run the slots in order once [`LOSSES`] forks in a
    /// row lost: their parts cost less than a fork pays at, or the fork
    /// took no less than its parts in order or the slots' mean times
    /// their count.
    fn forked_with(
        &mut self,
        cal: &Calibration,
        total: u64,
        n: usize,
        parts: &Parts,
        workers: usize,
    ) {
        let least = self.least(cal);
        let Slots::Measured { mean, losses, .. } = &mut self.standing else { return };
        if parts.count < 2 {
            return;
        }
        let critical = parts.longest.max(parts.sum / workers.max(1) as u64);
        self.overhead = self.overhead.saturating_add(total.saturating_sub(critical)) / 2;
        let in_order = parts.sum.min(mean.saturating_mul(n as u64));
        if parts.sum >= least.saturating_mul(2) && total < in_order {
            *losses = 0;
        } else if *losses + 1 < LOSSES {
            *losses += 1;
        } else {
            self.standing =
                Slots::Serial { countdown: RECHECK, below: n.saturating_mul(2) };
        }
    }
}

/// The ticks each part of a fork took.
#[derive(Debug, Default)]
pub struct Parts {
    count: usize,
    longest: u64,
    sum: u64,
}

impl Parts {
    /// One part took `ticks`.
    pub fn add(&mut self, ticks: u64) {
        self.count += 1;
        self.longest = self.longest.max(ticks);
        self.sum = self.sum.saturating_add(ticks);
    }
}

/// A fork point over many like items that decides in the cycle it sees
/// them (a collection's growth, a kernel's loop): it times its first
/// items in order, one once its estimate has settled, and forks the rest
/// on what they cost.
#[derive(Debug, Default)]
pub struct ProbeSite {
    hist: Hist,
}

/// What a fork point over `n` like items does with them, a collection's
/// ([`ProbeSite`]) and a kernel loop's ([`LoopSite`]) alike.
pub enum ProbePlan {
    Serial,
    /// Run the first items in order, as many as the site's estimate still
    /// needs, timing them, then decide about the rest.
    Probe,
    Fork {
        grain: usize,
    },
}

impl ProbePlan {
    /// The plan for `n` items under `mode`, `forced` the grain a forced
    /// fork takes.
    pub(crate) fn of(mode: ParMode, n: usize, forced: Option<u32>) -> Self {
        match mode {
            ParMode::Off => Self::Serial,
            _ if n < 2 => Self::Serial,
            ParMode::Force => Self::Fork { grain: forced_grain(forced, n) },
            ParMode::Auto
                if !auto_can_fork(crate::branch::eval_workers())
                    || calibration().is_none() =>
            {
                Self::Serial
            }
            ParMode::Auto => Self::Probe,
        }
    }
}

impl ProbeSite {
    /// How many of `n` items to time before deciding about the rest.
    fn probes(&self, n: usize) -> usize {
        match self.hist.n < SETTLE {
            true => ((SETTLE - self.hist.n) as usize).min(n),
            false => 1,
        }
    }

    /// The range size for the `n` items a probe left, at most
    /// `per_worker` ranges per worker, or `None` when they run in order.
    fn grain(&self, cal: &Calibration, n: usize, per_worker: usize) -> Option<usize> {
        let est = cal.floor(self.hist.p75());
        (self.hist.n >= SETTLE && est.saturating_mul(n as u64) >= cal.t.saturating_mul(2))
            .then(|| grain(cal, est, n, per_worker))
    }

    /// [`Self::grain`], unless every worker already has a part.
    fn grain_now(&self, cal: &Calibration, n: usize, per_worker: usize) -> Option<usize> {
        if saturated() { None } else { self.grain(cal, n, per_worker) }
    }

    /// One probe of `ticks` ticks.
    fn probed(&mut self, cal: &Calibration, ticks: u64) {
        self.hist.add(cal, ticks)
    }

    /// Run `items`, the first at index `at`, folding their results into
    /// `acc` with `join`: `probe` runs one item in order; `rest` runs the
    /// items a probe left, forked in ranges of the size it is given, or
    /// in order without one. `None` when either returns `None` (an
    /// interrupt).
    #[allow(clippy::too_many_arguments)]
    pub fn run<S, T>(
        &mut self,
        ctx: &mut ExecCtx<'_>,
        items: &mut [S],
        at: usize,
        acc: T,
        mut probe: impl FnMut(&mut ExecCtx<'_>, &mut S, usize) -> Option<T>,
        rest: impl FnOnce(&mut ExecCtx<'_>, &mut [S], usize, Option<usize>) -> Option<T>,
        join: impl Fn(T, T) -> T,
    ) -> Option<T> {
        self.run_with(
            ctx,
            &mut (),
            items,
            at,
            acc,
            |ctx, (), item, i| probe(ctx, item, i),
            |ctx, (), items, i, g| rest(ctx, items, i, g),
            join,
        )
    }

    /// [`Self::run`] threading mutable state `st` across `probe` and `rest`.
    #[allow(clippy::too_many_arguments)]
    pub fn run_with<St, S, T>(
        &mut self,
        ctx: &mut ExecCtx<'_>,
        st: &mut St,
        items: &mut [S],
        at: usize,
        mut acc: T,
        mut probe: impl FnMut(&mut ExecCtx<'_>, &mut St, &mut S, usize) -> Option<T>,
        rest: impl FnOnce(
            &mut ExecCtx<'_>,
            &mut St,
            &mut [S],
            usize,
            Option<usize>,
        ) -> Option<T>,
        join: impl Fn(T, T) -> T,
    ) -> Option<T> {
        let (mut items, mut at) = (items, at);
        let (cal, k) = match ProbePlan::of(ctx.fork_mode(), items.len(), ctx.fork.forced)
        {
            ProbePlan::Serial => (None, 0),
            ProbePlan::Fork { grain } => {
                let r = rest(ctx, st, items, at, Some(grain))?;
                return Some(join(acc, r));
            }
            ProbePlan::Probe => (
                Some(calibration().expect("a probe is planned once calibrated")),
                self.probes(items.len()),
            ),
        };
        let grain = match cal {
            None => None,
            Some(cal) => {
                let probed;
                (probed, items) = items.split_at_mut(k);
                for item in probed {
                    let t0 = ticks();
                    let r = probe(ctx, st, item, at)?;
                    self.probed(cal, ticks_since(t0));
                    acc = join(acc, r);
                    at += 1;
                }
                self.grain_now(cal, items.len(), RANGES_PER_WORKER)
            }
        };
        if items.is_empty() {
            return Some(acc);
        }
        let r = rest(ctx, st, items, at, grain)?;
        Some(join(acc, r))
    }
}

/// A kernel loop's fork point (`design/parallel_eval.md` §10), one per
/// compiled loop, shared by every instance and thread running it: a
/// [`ProbeSite`] that, once its estimate says a loop shorter than some
/// length cannot pay for a fork, lets such loops run untimed for
/// [`RECHECK`] fork thresholds of time.
#[derive(Debug, Default)]
pub struct LoopSite {
    probe: Mutex<ProbeSite>,
    /// The slot count below which a loop runs untimed.
    below: AtomicU32,
    /// The tick the untimed stretch ends.
    until: AtomicU64,
}

/// The fewest slots a probe times as one run: a slot timed alone carries
/// the run's fixed cost, which makes a cheap loop look worth a fork.
pub(crate) const PROBE_BATCH: usize = 16;

impl LoopSite {
    /// Whether a loop of `n` slots runs in order, untimed.
    pub(crate) fn untimed(&self, n: usize) -> bool {
        n < self.below.load(Ordering::Relaxed) as usize
            && ticks() < self.until.load(Ordering::Relaxed)
    }

    /// How many of `n` slots to time, as one run, before deciding about
    /// the rest; `None` while another run is deciding, when this one runs
    /// in order. A slot timed alone carries
    /// the run's fixed cost, so while the estimate is unknown or under
    /// `T / PROBE_BATCH` a probe times at least [`PROBE_BATCH`] slots; a
    /// settled loop of dearer slots probes the one it asks for.
    pub(crate) fn probes(&self, cal: &Calibration, n: usize) -> Option<usize> {
        self.probe.try_lock().map(|p| match p.probes(n) {
            k if p.hist.n == 0
                || cal.floor(p.hist.p75()).saturating_mul(PROBE_BATCH as u64) < cal.t =>
            {
                k.max(PROBE_BATCH).min(n)
            }
            k => k,
        })
    }

    /// The range size for the `n` slots that `probes` left, or `None`
    /// when they run in order; `probed` is the probe run's ticks per slot
    /// and its slots. A settled estimate that no fork pays at starts a
    /// stretch of untimed runs.
    pub(crate) fn grain(
        &self,
        cal: &Calibration,
        probed: (u64, usize),
        n: usize,
    ) -> Option<usize> {
        let mut p = self.probe.lock();
        let (t, k) = probed;
        for _ in 0..k {
            p.probed(cal, t);
        }
        match p.grain(cal, n, CHUNKS_PER_WORKER) {
            None if p.hist.n >= SETTLE => {
                let est = cal.floor(p.hist.p75());
                let below = serial_below(cal.t, est).min(u32::MAX as usize) as u32;
                self.below.store(below, Ordering::Relaxed);
                let until =
                    ticks().saturating_add((RECHECK as u64).saturating_mul(cal.t));
                self.until.store(until, Ordering::Relaxed);
                None
            }
            Some(_) if saturated() => None,
            g => g,
        }
    }
}

#[cfg(test)]
#[path = "cost_test.rs"]
mod tests;
