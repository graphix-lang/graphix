use crate::{
    callable, corpus, files, generate, mutate,
    oracle::{
        BatchOutcome, BatchVerdict, Divergence, Pair, check, first_pass_persistent,
    },
    outcome::{Outcome, Strength, render},
    persistent::PersistentPool,
    regress::{collapse_numbers, crash_key},
    repl_fuzz, schedule,
    subject::{CheckOnly, Subject, check_only_with, sessions_sampled},
    tm::{TM_CAP, escape_line, tm_checks, typemorph_subject_with, unescape_line},
    trace,
    worker::{
        Deadline, PoolResult, RING_PROG_BYTES_CAP, StderrCapture, check_isolated,
        run_child, self_cpu,
    },
};
use graphix_compiler::expr::Expr;
use parking_lot::Mutex;
use std::{fmt, time::Duration};

/// Batch size for the campaign pool's batch children. 1 disables
/// batching. Larger than the default starves the mutation ring's
/// agreement feedback and coarsens pool granularity in finite gates.
pub(crate) fn batch_size() -> usize {
    std::env::var("GRAPHIX_FUZZ_BATCH")
        .ok()
        .and_then(|s| s.parse().ok())
        .unwrap_or(64)
        .max(1)
}

/// The soak pool's sources, in mix order.
pub const SOURCES: usize = 5;

pub const SOURCE_KINDS: [SourceKind; SOURCES] = [
    SourceKind::Fuzz,
    SourceKind::Generate,
    SourceKind::Reactive,
    SourceKind::Typemorph,
    SourceKind::Repl,
];

/// Which generator a work order asks the child to run.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum SourceKind {
    Fuzz,
    Generate,
    Reactive,
    /// Acceptance probes (`typemorph`): the corpus pins once, then
    /// generated programs and mutants; a flip is the finding.
    Typemorph,
    /// Multi-input REPL sessions (`repl_fuzz`): 2–3 sequential top-level
    /// inputs under `CFlag::ReplaceImports`.
    Repl,
}

impl SourceKind {
    pub fn tag(&self) -> &'static str {
        match self {
            SourceKind::Fuzz => "fuzz",
            SourceKind::Generate => "generate",
            SourceKind::Reactive => "reactive",
            SourceKind::Typemorph => "typemorph",
            SourceKind::Repl => "repl",
        }
    }

    /// What this source's findings are called in its progress line.
    pub fn findings(&self) -> &'static str {
        match self {
            SourceKind::Typemorph => "flips",
            _ => "divergences",
        }
    }

    pub fn parse(s: &str) -> Option<Self> {
        match s {
            "fuzz" => Some(SourceKind::Fuzz),
            "generate" => Some(SourceKind::Generate),
            "reactive" => Some(SourceKind::Reactive),
            "typemorph" => Some(SourceKind::Typemorph),
            "repl" => Some(SourceKind::Repl),
            _ => None,
        }
    }
}

/// What the parent asks a child to do, instead of what to run, so the
/// parent's cost is per batch and per finding rather than per subject.
/// `ring` is a small sample of the mutation ring for the child to breed
/// from, not a snapshot. `pins` are regression corpus indices checked
/// before anything is drawn.
#[derive(Debug, Clone)]
pub struct WorkOrder {
    pub kind: SourceKind,
    pub seed: u64,
    pub count: usize,
    pub ring: Vec<String>,
    pub pins: std::ops::Range<usize>,
}

impl WorkOrder {
    pub fn encode(&self) -> String {
        let mut out = format!(
            "{} {} {} {} {} {}\n",
            self.kind.tag(),
            self.seed,
            self.count,
            self.ring.len(),
            self.pins.start,
            self.pins.end,
        );
        for p in &self.ring {
            out.push_str(&format!("{}\n", p.len()));
            out.push_str(p);
        }
        out
    }

    pub fn decode(input: &str) -> anyhow::Result<Self> {
        let (head, mut rest) =
            input.split_once('\n').ok_or_else(|| anyhow::anyhow!("work order: empty"))?;
        let mut it = head.split_whitespace();
        let kind = it
            .next()
            .and_then(SourceKind::parse)
            .ok_or_else(|| anyhow::anyhow!("work order: bad source"))?;
        let seed: u64 = it.next().unwrap_or("0").parse()?;
        let count: usize = it.next().unwrap_or("0").parse()?;
        let nring: usize = it.next().unwrap_or("0").parse()?;
        let pins: usize = it.next().unwrap_or("0").parse()?;
        let pins = pins..it.next().unwrap_or("0").parse()?;
        let mut ring = Vec::with_capacity(nring);
        for _ in 0..nring {
            let (len, tail) = rest
                .split_once('\n')
                .ok_or_else(|| anyhow::anyhow!("work order: truncated ring header"))?;
            let len: usize = len.trim().parse()?;
            if tail.len() < len {
                anyhow::bail!("work order: truncated ring body");
            }
            ring.push(tail[..len].to_string());
            rest = &tail[len..];
        }
        Ok(WorkOrder { kind, seed, count, ring, pins })
    }

    /// Build the generator this order describes. Seeded from the order,
    /// so a subject stays reproducible as (kind, seed, index).
    pub fn generator(&self) -> Box<dyn FnMut() -> String + Send> {
        let mut rng = mutate::Rng::new(self.seed);
        match self.kind {
            SourceKind::Generate => Box::new(move || generate::gen_program(&mut rng)),
            SourceKind::Reactive => {
                Box::new(move || generate::reactive::gen_reactive_program(&mut rng))
            }
            SourceKind::Fuzz => {
                let seeds = corpus::all_seeds();
                let donors = mutate::donor_pool(&seeds);
                let ring = self.ring.clone();
                Box::new(move || mutant(&mut rng, &seeds, &donors, &ring))
            }
            SourceKind::Typemorph => {
                let seeds = corpus::all_seeds();
                let donors = mutate::donor_pool(&seeds);
                let ring = self.ring.clone();
                let mut pins = self.pins.clone();
                Box::new(move || match pins.next() {
                    Some(i) => corpus::REGRESSION_CORPUS[i].1.to_string(),
                    None => match rng.below(3) {
                        0 => generate::gen_program(&mut rng),
                        1 => generate::reactive::gen_reactive_program(&mut rng),
                        _ => mutant(&mut rng, &seeds, &donors, &ring),
                    },
                })
            }
            SourceKind::Repl => {
                Box::new(move || repl_fuzz::gen_repl_session(&mut rng).render())
            }
        }
    }
}

/// A mutant of a ring sample or a corpus seed, half each while the ring
/// has anything; the seed itself when eight mutation tries fail.
fn mutant(
    rng: &mut mutate::Rng,
    seeds: &[&'static str],
    donors: &[Expr],
    ring: &[String],
) -> String {
    for _ in 0..8 {
        let s = if !ring.is_empty() && rng.below(2) == 0 {
            ring[rng.below(ring.len())].clone()
        } else {
            seeds[rng.below(seeds.len())].to_string()
        };
        if let Some(p) = mutate::mutate_wrapper(&s, donors, rng, 5) {
            return p;
        }
    }
    seeds[rng.below(seeds.len())].to_string()
}

/// Cap on mutant attempts per accepted subject in a `SourceKind::Fuzz` batch,
/// so a batch fills with typechecking subjects without spinning unboundedly
/// if acceptance drops.
const FUZZ_ATTEMPT_MULTIPLIER: usize = 16;

fn fuzz_max_attempts(count: usize) -> usize {
    count.saturating_mul(FUZZ_ATTEMPT_MULTIPLIER).max(count)
}

/// The `gen-batch` child body: generate the order's subjects, run them
/// against a persistent runtime pool, and report back only what the
/// parent cannot compute for itself: a verdict line per subject, and
/// the program text only for a divergence, contamination, or ring-novel shape.
pub async fn run_work_order<W: std::io::Write>(
    order: &WorkOrder,
    timeout: Duration,
    out: &mut W,
) {
    let mut next = order.generator();
    if order.kind == SourceKind::Typemorph {
        let progs: Vec<String> = (0..order.count).map(|_| next()).collect();
        return typemorph_work_order(&progs, timeout, out).await;
    }
    if order.kind == SourceKind::Repl {
        let progs: Vec<String> = (0..order.count).map(|_| next()).collect();
        return repl_fuzz::repl_work_order(&progs, timeout, out).await;
    }
    let mut pool = PersistentPool::new();
    let emit = |out: &mut W, idx: usize, prog: &str, res: BatchOutcome, breed: bool| {
        match res {
            BatchOutcome::Contaminated(report) => {
                let _ = writeln!(out, "V {idx} C");
                write_program(out, "P", idx, &report);
            }
            BatchOutcome::Verdict(v) => {
                let tag = match v {
                    BatchVerdict::Ran => "R",
                    BatchVerdict::Refused => "J",
                    BatchVerdict::Agree => "A",
                    BatchVerdict::Other => "O",
                };
                let _ = writeln!(out, "V {idx} {tag}");
                if v == BatchVerdict::Other {
                    write_program(out, "P", idx, prog);
                } else if breed
                    && v == BatchVerdict::Ran
                    && prog.len() <= RING_PROG_BYTES_CAP
                    && let Some((sig, nodes, ok)) = mutate::shape_stats(prog)
                    && ok
                    && (8..=600).contains(&nodes)
                {
                    write_program(out, "N", sig, prog);
                }
            }
        }
        let _ = out.flush();
    };
    if order.kind == SourceKind::Fuzz {
        let max_attempts = fuzz_max_attempts(order.count);
        let mut accepted = 0usize;
        for attempt in 0..max_attempts {
            if accepted >= order.count {
                break;
            }
            let prog = next();
            let res = match check_only_with(&mut pool.check_rt, &prog, timeout).await {
                Ok(CheckOnly::Refused) => BatchOutcome::Verdict(BatchVerdict::Refused),
                Ok(CheckOnly::Panicked | CheckOnly::Timeout) | Err(_) => {
                    accepted += 1;
                    BatchOutcome::Verdict(BatchVerdict::Other)
                }
                Ok(CheckOnly::Accept) => {
                    let i = accepted;
                    accepted += 1;
                    match Subject::parse(&prog, "test") {
                        Ok(s) => {
                            first_pass_persistent(
                                &prog,
                                &s,
                                sessions_sampled(i),
                                timeout,
                                &mut pool,
                            )
                            .await
                        }
                        Err(_) => BatchOutcome::Verdict(BatchVerdict::Other),
                    }
                }
            };
            emit(out, attempt, &prog, res, true);
        }
    } else {
        for i in 0..order.count {
            let prog = next();
            let res = match Subject::parse(&prog, "test") {
                Ok(s) => {
                    first_pass_persistent(
                        &prog,
                        &s,
                        sessions_sampled(i),
                        timeout,
                        &mut pool,
                    )
                    .await
                }
                Err(_) => BatchOutcome::Verdict(BatchVerdict::Other),
            };
            emit(out, i, &prog, res, false);
        }
    }
    pool.shutdown().await;
    let _ = writeln!(out, "CPU {}", self_cpu().as_micros());
    let _ = out.flush();
}

/// The typemorph body of a work order: every subject's probes, a line
/// per subject, and the program text of each that flipped for the
/// parent to confirm in a fresh process.
pub(crate) async fn typemorph_work_order(
    progs: &[String],
    timeout: Duration,
    out: &mut impl std::io::Write,
) {
    let mut rt = None;
    for (i, p) in progs.iter().enumerate() {
        let suspect = match typemorph_subject_with(&mut rt, p, timeout, TM_CAP).await {
            Ok(rep) => match rep.flipped().collect::<Vec<_>>().join(" ") {
                ids if ids.is_empty() => None,
                ids => Some(format!("O {ids}")),
            },
            Err(_) => Some("U".to_string()),
        };
        match suspect {
            None => {
                let _ = writeln!(out, "V {i} A");
            }
            Some(v) => {
                let _ = writeln!(out, "V {i} {v}");
                write_program(out, "P", i, p);
            }
        }
        let _ = out.flush();
    }
    if let Some(ctx) = rt {
        let _ = tokio::time::timeout(Duration::from_secs(5), ctx.shutdown()).await;
    }
    let _ = writeln!(out, "CPU {}", self_cpu().as_micros());
    let _ = out.flush();
}

/// A program text after its `<tag> <n> <length>` line.
pub(crate) fn write_program(
    out: &mut impl std::io::Write,
    tag: &str,
    n: impl fmt::Display,
    p: &str,
) {
    let _ = writeln!(out, "{tag} {n} {}", p.len());
    let _ = out.write_all(p.as_bytes());
    let _ = writeln!(out);
}

/// A program a work order hands back for the individual path.
#[derive(Debug, Clone, PartialEq)]
pub(crate) enum Suspect {
    /// The child could not resolve it (a `P` line after `V i O`), and for
    /// a typemorph child the probes that flipped there.
    Flagged(String, Vec<String>),
    /// The child died before its verdict, or could not judge it (a `P`
    /// line after `V i U`).
    Unjudged(String),
    /// Confirmed cross-program state contamination from a persistent batch
    /// worker (a `P` line after `V i C`), carrying the reproducing report.
    Contaminated(String),
}

impl Suspect {
    pub(crate) fn prog(&self) -> &str {
        match self {
            Suspect::Flagged(p, _) | Suspect::Unjudged(p) | Suspect::Contaminated(p) => p,
        }
    }
}

/// What one work order came back with. Everything here is per-BATCH or
/// per-FINDING; nothing scales with the number of agreeing subjects.
pub(crate) struct OrderResult {
    /// Subjects the child agreed on.
    pub agreed: usize,
    /// Of those, the subjects both builds refused.
    pub refused: usize,
    /// Programs the child could not resolve, and on a child that died
    /// every subject it left without a verdict; the parent re-derives
    /// them through the individual path, which records the one that
    /// killed it.
    pub suspect: Vec<Suspect>,
    /// (signature, program) the child judged ring-worthy.
    pub novel: Vec<(u64, String)>,
    pub cpu: Duration,
    pub clean: bool,
}

/// Issue ONE work order to a child and collect its summary.
pub(crate) async fn run_order_child(order: &WorkOrder, timeout: Duration) -> OrderResult {
    // progress-based deadline: a healthy child flushes a line per
    // subject, and a typemorph subject is its base and every probe
    let per_subject = match order.kind {
        SourceKind::Typemorph => tm_checks(TM_CAP),
        SourceKind::Repl => 8,
        _ => 4,
    };
    let stall = timeout * per_subject + Duration::from_secs(90);
    let c = run_child(
        "gen-batch",
        &[],
        &[],
        &order.encode(),
        StderrCapture::None,
        Deadline::Stall(stall),
    )
    .await;
    let exited_zero = c.status.is_some_and(|s| s.success());
    let mut res = order_result(order, c.verdict.as_deref().unwrap_or(""), exited_zero);
    res.cpu += c.cpu;
    res
}

/// What a work order's output says, from a child that exited 0 or not.
pub(crate) fn order_result(
    order: &WorkOrder,
    text: &str,
    exited_zero: bool,
) -> OrderResult {
    let mut res = OrderResult {
        agreed: 0,
        refused: 0,
        suspect: Vec::new(),
        novel: Vec::new(),
        cpu: Duration::ZERO,
        clean: false,
    };
    // a subject's verdict: agreed, or its program came back as a suspect
    let mut resolved = vec![false; order.count];
    let mark = |resolved: &mut Vec<bool>, i: usize| {
        if i >= resolved.len() {
            resolved.resize(i + 1, false);
        }
        resolved[i] = true;
    };
    let mut last_seen: Option<usize> = None;
    let note_seen = |last_seen: &mut Option<usize>, i: Option<usize>| {
        if let Some(i) = i {
            *last_seen = Some(last_seen.map_or(i, |m| m.max(i)));
        }
    };
    // the last `V i O|U|C` line: the subject its `P` line hands back
    let mut handed: Option<(Option<usize>, &str, Vec<String>)> = None;
    let mut finished = false;
    let mut rest = text;
    while let Some((line, tail)) = rest.split_once('\n') {
        rest = tail;
        let mut it = line.split_whitespace();
        match it.next() {
            Some("V") => {
                let i: Option<usize> = it.next().and_then(|v| v.parse().ok());
                note_seen(&mut last_seen, i);
                match it.next() {
                    Some(v @ ("O" | "U" | "C")) => {
                        handed = Some((i, v, it.map(String::from).collect()));
                    }
                    v => {
                        res.agreed += 1;
                        res.refused += (v == Some("J")) as usize;
                        if let Some(i) = i {
                            mark(&mut resolved, i);
                        }
                    }
                }
            }
            Some(kind @ ("N" | "P")) => {
                let id: u64 = it.next().and_then(|v| v.parse().ok()).unwrap_or(0);
                let len: usize = match it.next().and_then(|v| v.parse().ok()) {
                    Some(n) => n,
                    None => break,
                };
                if rest.len() < len {
                    break;
                }
                let prog = rest[..len].to_string();
                rest = rest[len..].strip_prefix('\n').unwrap_or(&rest[len..]);
                if kind == "N" {
                    res.novel.push((id, prog));
                } else {
                    let i = id as usize;
                    note_seen(&mut last_seen, Some(i));
                    mark(&mut resolved, i);
                    res.suspect.push(match handed.take() {
                        Some((Some(j), "U", _)) if j == i => Suspect::Unjudged(prog),
                        Some((Some(j), "C", _)) if j == i => Suspect::Contaminated(prog),
                        Some((Some(j), _, flips)) if j == i => {
                            Suspect::Flagged(prog, flips)
                        }
                        _ => Suspect::Flagged(prog, Vec::new()),
                    });
                }
            }
            Some("CPU") => {
                finished = true;
                if let Some(us) = it.next().and_then(|v| v.parse::<u64>().ok()) {
                    res.cpu = Duration::from_micros(us);
                }
            }
            _ => (),
        }
    }
    res.clean = exited_zero && finished;
    if !res.clean {
        let mut next = order.generator();
        match order.kind {
            SourceKind::Fuzz => {
                let max_attempts = fuzz_max_attempts(order.count);
                if max_attempts > 0 {
                    let stop = last_seen.map_or(0, |m| m + 1).min(max_attempts - 1);
                    for i in 0..=stop {
                        let p = next();
                        if !resolved.get(i).copied().unwrap_or(false) {
                            res.suspect.push(Suspect::Unjudged(p));
                        }
                    }
                }
            }
            _ => {
                for done in resolved.into_iter().take(order.count) {
                    let p = next();
                    if !done {
                        res.suspect.push(Suspect::Unjudged(p));
                    }
                }
            }
        }
    }
    res
}

/// Coarse "same bug" key: the bisection class, the outcome kinds and
/// the trace-difference class (final-strength for final-tier and route
/// divergences). The minimizer requires a reduction to keep the bucket.
pub(crate) fn bucket(d: &Divergence) -> (&'static str, u8, u8, Option<trace::TraceDiff>) {
    let td = match (&d.reference, &d.tested) {
        (Outcome::Trace(a), Outcome::Trace(b)) => match Strength::of(d.pair, d.tier) {
            Strength::Exact => a.first_difference(b),
            Strength::Final => a.first_final_difference(b).map(|d| match d {
                trace::TraceDiff::FinalValue(_) => trace::TraceDiff::FinalValue(0),
                other => other,
            }),
            Strength::Kind => None,
        },
        _ => None,
    };
    (d.bisect(), d.reference.kind(), d.tested.kind(), td)
}

/// A divergence's [`Finding::key`]: its pair and [`bucket`], and for a
/// build that refused what the check accepted, what it refused
/// ([`refusal_class`]): two refusals are two bugs.
pub(crate) fn finding_key(d: &Divergence) -> String {
    match (d.pair, &d.reference, &d.tested) {
        (Pair::Check, _, Outcome::CompileErr(e)) => {
            format!("{:?} {:?} {}", d.pair, bucket(d), refusal_class(e))
        }
        (Pair::Cleanup(_), Outcome::RuntimeErr(fields), _) => {
            format!("{:?} {fields}", d.pair)
        }
        _ => format!("{:?} {:?}", d.pair, bucket(d)),
    }
}

/// The root cause of the compile error `e`, the last numbered line of its
/// chain and what follows it (the lines above quote the program), every
/// number collapsed: one refusal met with other variable ids is one class.
pub(crate) fn refusal_class(e: &str) -> String {
    let cause = |l: &str| {
        let l = l.trim_start();
        let digits = l.bytes().take_while(u8::is_ascii_digit).count();
        (digits > 0 && l[digits..].starts_with(": ")).then(|| digits + 2)
    };
    let mut root = e.trim();
    let mut at = 0;
    for l in e.split_inclusive('\n') {
        if let Some(skip) = cause(l) {
            let lead = l.len() - l.trim_start().len();
            root = e[at + lead + skip..].trim();
        }
        at += l.len();
    }
    collapse_numbers(root)
}

/// The minimizations a campaign spends on one [`Finding::key`]; later
/// findings with the key are counted, not minimized.
pub(crate) const MINIMIZE_PER_KEY: usize = 3;

/// What a campaign records about a divergence: its record's text and the
/// coarse key it dedups on before minimizing. A check child computes it
/// and the parent reads it back, so the parent never runs the subject.
#[derive(Debug, Clone, PartialEq)]
pub struct Finding {
    /// The pair and [`bucket`]: what the minimizer must preserve.
    pub key: String,
    pub bisect: String,
    pub labels: (String, String),
    pub reference: String,
    pub tested: String,
}

impl Finding {
    pub fn of(d: &Divergence) -> Self {
        let (la, lb) = d.pair.labels();
        Finding {
            key: finding_key(d),
            bisect: d.bisect().to_string(),
            labels: (la.to_string(), lb.to_string()),
            reference: render(&d.reference),
            tested: render(&d.tested),
        }
    }

    /// One escaped line per field.
    pub fn encode(&self) -> String {
        [
            &self.key,
            &self.bisect,
            &self.labels.0,
            &self.labels.1,
            &self.reference,
            &self.tested,
        ]
        .map(|f| escape_line(f) + "\n")
        .concat()
    }

    pub fn decode(s: &str) -> Option<Self> {
        let mut l = s.lines().map(unescape_line);
        let f = Finding {
            key: l.next()?,
            bisect: l.next()?,
            labels: (l.next()?, l.next()?),
            reference: l.next()?,
            tested: l.next()?,
        };
        Some(f)
    }
}

/// How the minimizer judges a candidate: in this process, or each in a
/// `check-one` child, which a candidate that kills the evaluator kills
/// alone.
#[derive(Clone, Copy)]
pub enum Judge {
    InProcess(Duration),
    Isolated(Duration),
}

impl Judge {
    /// The judge for minimizing a finding of key `want`: a crash's in
    /// children, else in this process.
    pub fn for_key(want: Option<&str>, timeout: Duration) -> Self {
        match want {
            Some(k) if k.starts_with(CRASH_CLASS) => Judge::Isolated(timeout),
            _ => Judge::InProcess(timeout),
        }
    }

    /// The key of what `prog` shows, `None` when it agrees: a
    /// divergence's [`Finding::key`] or a crash's [`crash_class`].
    async fn key(self, prog: &str) -> Option<String> {
        match self {
            Judge::InProcess(t) => check(prog, t).await.map(|d| finding_key(&d)),
            Judge::Isolated(t) => match check_isolated(prog, t).await.0 {
                PoolResult::Agree | PoolResult::Harness(_) => None,
                PoolResult::Diverge(f) => Some(f.key),
                PoolResult::Crash(status) => Some(crash_class(&status)),
            },
        }
    }
}

const CRASH_CLASS: &str = "CRASH ";

/// The part of a crash status naming a panic's site, kept verbatim in
/// its class.
pub(crate) const PANIC_SITE: &str = "panicked at ";

/// A crash's key: the child's status, its panic site and last words, with
/// every number outside the site collapsed, so one panic site reached
/// with other values is one class.
pub(crate) fn crash_class(status: &str) -> String {
    let words = status
        .replace(" (core dumped)", "")
        .split(" | ")
        .filter(|w| !w.starts_with("note: "))
        .map(|w| match w.starts_with(PANIC_SITE) {
            true => w.to_string(),
            false => collapse_numbers(w),
        })
        .collect::<Vec<_>>()
        .join(" | ");
    format!("{CRASH_CLASS}{words}")
}

/// The key a crash of `prog` claims a minimization under: its class, or,
/// for a status with no words to tell causes apart (a hang, a silent
/// signal), its class and its program's [`crash_key`].
pub(crate) fn crash_claim(status: &str, prog: &str) -> String {
    let class = crash_class(status);
    match status.contains(" | ") {
        true => class,
        false => format!("{class} | {}", crash_key(prog)),
    }
}

/// Minimize a diverging or crashing wrapper: schedule reductions first
/// (drop the schedule, epochs, injections; simplify literals; caps stay
/// fixed), then the body and each `.gx` section by [`shrink`], keeping
/// any reduction that still parses and shows the same key under
/// `judge` (a divergence's bucket, a crash's class). The headers are
/// split off before parsing and reattached around every candidate.
/// Returns the minimized wrapper and the number of oracle checks spent
/// (capped by `budget`).
///
/// With `want`, a [`Finding::key`] or a crash class, a program whose
/// finding has another key comes back unchanged. `progress` sees each smaller
/// program the minimizer settles on.
pub async fn minimize(
    code: &str,
    judge: Judge,
    budget: usize,
    want: Option<&str>,
    progress: &(dyn Fn(&str) + Sync),
) -> (String, usize) {
    let Some(target) = judge.key(code).await else {
        return (code.to_string(), 1);
    };
    if want.is_some_and(|w| w != target) {
        return (code.to_string(), 1);
    }
    let Ok((mut sched, body)) = schedule::Schedule::parse(code) else {
        return (code.to_string(), 1);
    };
    let Ok((cspec, body_owned)) = callable::CallSpec::parse(&body) else {
        return (code.to_string(), 1);
    };
    let Ok((body, mut files)) = files::split(&body_owned) else {
        return (code.to_string(), 1);
    };
    let mut current = match mutate::parse_body(body) {
        Some(e) => e,
        None => return (code.to_string(), 1),
    };
    // the callable header rides every candidate verbatim
    let reattach = |text: String| match &cspec {
        Some(c) => c.render(&text),
        None => text,
    };
    // the result is a text a check judged: a reprint from the ASTs may
    // differ from every candidate (comments dropped)
    let last_hit = Mutex::new(code.to_string());
    let progress = &|text: &str| {
        *last_hit.lock() = text.to_string();
        progress(text)
    };
    let mut calls = 1;
    'sched: while calls < budget {
        let body_text = files::render(&current.to_string(), &files);
        for cand in schedule_reductions(&sched) {
            if calls >= budget {
                break 'sched;
            }
            calls += 1;
            let text = reattach(cand.render(&body_text));
            if judge.key(&text).await.as_deref() == Some(target.as_str()) {
                progress(&text);
                sched = cand;
                continue 'sched; // restart from the smaller schedule
            }
        }
        break;
    }
    // Whole-section drops, the body AST and each `.gx` section's item
    // sequence, lapped until nothing moves: the three feed each other.
    // Each subject gets an equal slice of the remaining budget per lap
    // so the body cannot starve the sections.
    while calls < budget {
        let before = reattach(sched.render(&files::render(&current.to_string(), &files)));
        // each module's section pair, then each interface alone
        'files: while calls < budget && !files.is_empty() {
            let body_text = current.to_string();
            for cand in file_reductions(&files) {
                if calls >= budget {
                    break 'files;
                }
                calls += 1;
                let text = reattach(sched.render(&files::render(&body_text, &cand)));
                if judge.key(&text).await.as_deref() == Some(target.as_str()) {
                    progress(&text);
                    files = cand;
                    continue 'files; // restart from the smaller file set
                }
            }
            break;
        }
        let sections: Vec<usize> =
            (0..files.len()).filter(|&i| files[i].0.ends_with(".gx")).collect();
        let lap = ((budget - calls) / (1 + sections.len())).max(1);
        let cap = budget.min(calls + lap);
        current = {
            let files = &files;
            let sched = &sched;
            shrink(
                current,
                &|e| {
                    let body = e.to_string();
                    mutate::parse(&body)?;
                    Some(reattach(sched.render(&files::render(&body, files))))
                },
                &target,
                judge,
                &mut calls,
                cap,
                progress,
            )
            .await
        };
        for &i in &sections {
            let Some(items) = mutate::parse_items(&files[i].1) else {
                continue;
            };
            let cap = budget.min(calls + lap);
            let reduced = {
                let sched = &sched;
                let files = &files;
                let body = current.to_string();
                shrink(
                    items,
                    &|e| {
                        let text = mutate::render_items(e);
                        mutate::parse_items(&text)?;
                        let mut fs = files.to_vec();
                        fs[i].1 = text;
                        Some(reattach(sched.render(&files::render(&body, &fs))))
                    },
                    &target,
                    judge,
                    &mut calls,
                    cap,
                    progress,
                )
                .await
            };
            files[i].1 = mutate::render_items(&reduced);
        }
        if reattach(sched.render(&files::render(&current.to_string(), &files))) == before
        {
            break; // every subject is at a fixpoint
        }
    }
    (last_hit.into_inner(), calls)
}

/// One reduction of an AST: either replace a node, or drop a statement
/// from a block. `at`/`pos` say where to apply it; `start`/`end` are the
/// preorder extent it consumes, which is how independent reductions are
/// told apart — for a drop that is the STATEMENT's extent, not the
/// block's, so the drops found in one scan are disjoint and compose.
struct Op {
    start: usize,
    end: usize,
    at: usize,
    pos: usize,
    repl: Option<Expr>,
}

impl Op {
    fn apply(&self, prog: &Expr) -> Expr {
        match &self.repl {
            Some(r) => mutate::replace(prog, self.at, r),
            None => mutate::drop_statement(prog, self.at, self.pos),
        }
    }
}

/// Apply a round's reductions. Descending `(at, pos)`, so each one acts
/// at a coordinate no earlier one has shifted: the ops are pairwise
/// disjoint, and dropping a later statement leaves earlier positions in
/// the same block untouched.
fn apply_ops(prog: &Expr, ops: &[Op]) -> Expr {
    let mut order: Vec<&Op> = ops.iter().collect();
    order.sort_by_key(|o| std::cmp::Reverse((o.at, o.pos)));
    let mut out = prog.clone();
    for o in order {
        out = o.apply(&out);
    }
    out
}

/// Every reduction to try against `prog`, widest extent first: each
/// block statement dropped, and each node replaced by a child or a
/// constant.
fn ops(prog: &Expr) -> Vec<Op> {
    let sizes = mutate::sizes(prog);
    let mut out: Vec<Op> = mutate::statements(prog)
        .into_iter()
        .map(|(at, pos, stmt)| Op {
            start: stmt,
            end: stmt + sizes[stmt],
            at,
            pos,
            repl: None,
        })
        .collect();
    for (at, repls) in mutate::reductions_all(prog).into_iter().enumerate() {
        for repl in repls {
            out.push(Op { start: at, end: at + sizes[at], at, pos: 0, repl: Some(repl) });
        }
    }
    // Drops before replacements, each widest-first: dropping a statement
    // is where the yield is, and the campaign budget only stretches to
    // the head of this list.
    out.sort_by_key(|o| (o.repl.is_some(), std::cmp::Reverse(o.end - o.start)));
    out
}

/// Hierarchical delta-debugging on one AST, to a fixpoint or the
/// budget. `build` renders a candidate to the full program text it must
/// be checked as (`None` if malformed). A round keeps every reduction
/// that works alone and applies them all at once (they are pairwise
/// disjoint by construction); if the composite fails, halving recovers
/// a prefix, so a round that found anything always makes progress.
async fn shrink(
    mut current: Expr,
    build: &impl Fn(&Expr) -> Option<String>,
    target: &str,
    judge: Judge,
    calls: &mut usize,
    budget: usize,
    progress: &(dyn Fn(&str) + Sync),
) -> Expr {
    // A candidate must render strictly shorter: several reductions are
    // identities on some nodes, and an identity reproduces the
    // divergence by definition.
    let hits = async |e: &Expr, cur: usize, calls: &mut usize| match build(e) {
        Some(text) if text.len() < cur => {
            *calls += 1;
            judge.key(&text).await.as_deref() == Some(target)
        }
        _ => false,
    };
    while *calls < budget {
        let Some(cur) = build(&current).map(|t| t.len()) else { break };
        let mut kept: Vec<Op> = Vec::new();
        for op in ops(&current) {
            if *calls >= budget {
                break;
            }
            if kept.iter().any(|k| op.start < k.end && k.start < op.end) {
                continue; // overlaps an accepted reduction
            }
            if hits(&op.apply(&current), cur, calls).await {
                kept.push(op);
            }
        }
        if kept.is_empty() {
            break;
        }
        while kept.len() > 1 && !hits(&apply_ops(&current, &kept), cur, calls).await {
            kept.truncate(kept.len() / 2);
        }
        current = apply_ops(&current, &kept);
        if let Some(t) = build(&current) {
            progress(&t);
        }
        // interactive progress only: `minimize-one` runs with stderr null
        eprintln!(
            "  minimize: {} checks, {} bytes",
            calls,
            build(&current).map_or(0, |t| t.len())
        );
    }
    current
}

/// The file-section shrink candidates for one round, most aggressive
/// first: no sections, each module's section pair dropped, each
/// interface dropped alone.
fn file_reductions(files: &[(String, String)]) -> Vec<Vec<(String, String)>> {
    let mut out = Vec::new();
    out.push(Vec::new());
    let stems: Vec<&str> =
        files.iter().filter_map(|(n, _)| n.strip_suffix(".gx")).collect();
    for stem in &stems {
        if stems.len() > 1 {
            out.push(
                files
                    .iter()
                    .filter(|(n, _)| {
                        n != &format!("{stem}.gx") && n != &format!("{stem}.gxi")
                    })
                    .cloned()
                    .collect(),
            );
        }
        let no_intf: Vec<_> =
            files.iter().filter(|(n, _)| n != &format!("{stem}.gxi")).cloned().collect();
        if no_intf.len() != files.len() {
            out.push(no_intf);
        }
    }
    out
}

/// The schedule-shrink candidates for one greedy round, most
/// aggressive first. Caps are never touched.
fn schedule_reductions(s: &schedule::Schedule) -> Vec<schedule::Schedule> {
    let mut out = Vec::new();
    if !s.epochs.is_empty() {
        // the whole header disappears if the body alone reproduces
        out.push(schedule::Schedule::default());
        let mut t = s.clone();
        t.epochs.pop();
        out.push(t);
        if s.epochs.len() > 1 {
            for i in 0..s.epochs.len() - 1 {
                let mut t = s.clone();
                t.epochs.remove(i);
                out.push(t);
            }
        }
        for (i, ep) in s.epochs.iter().enumerate() {
            if ep.len() > 1 {
                for j in 0..ep.len() {
                    let mut t = s.clone();
                    t.epochs[i].remove(j);
                    out.push(t);
                }
            }
        }
        for (i, ep) in s.epochs.iter().enumerate() {
            for (j, (_, v)) in ep.iter().enumerate() {
                let simpler: &[schedule::Lit] = match v {
                    schedule::Lit::I64(_) => {
                        &[schedule::Lit::I64(0), schedule::Lit::I64(1)]
                    }
                    schedule::Lit::F64(_) => {
                        &[schedule::Lit::F64(0.0), schedule::Lit::F64(1.0)]
                    }
                    schedule::Lit::Bool(_) => &[schedule::Lit::Bool(false)],
                };
                for sv in simpler {
                    if sv != v {
                        let mut t = s.clone();
                        t.epochs[i][j].1 = *sv;
                        out.push(t);
                    }
                }
            }
        }
    }
    out
}
