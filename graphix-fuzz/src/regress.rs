use crate::{
    Mode, corpus, generate, mutate,
    oracle::{CheckOutcome, Divergence, Pair, Recorded, Verdict, check_outcome},
    orders::{Finding, MINIMIZE_PER_KEY},
    outcome::{OracleTier, Outcome, oracle_tier},
    repl_fuzz,
    subject::{CompileOutcome, check_only, compile_with_stats, run_program},
    tm::{escape_line, unescape_line},
    worker::{parallelism, regress_parallelism, selfcheck_isolated, windowed},
};
use ahash::AHashMap;
use std::{collections::BTreeMap, fmt, str::FromStr, time::Duration};

/// The regression pins being checked now, so a panic that aborts the
/// process can say which pins it may be.
static PINS_IN_FLIGHT: std::sync::Mutex<BTreeMap<&'static str, usize>> =
    std::sync::Mutex::new(BTreeMap::new());

/// The regression pins being checked now.
pub fn pins_in_flight() -> Vec<&'static str> {
    PINS_IN_FLIGHT.lock().map(|m| m.keys().copied().collect()).unwrap_or_default()
}

/// A pin in [`pins_in_flight`] while this lives.
struct InFlight(&'static str);

impl InFlight {
    fn enter(pin: &'static str) -> Self {
        if let Ok(mut m) = PINS_IN_FLIGHT.lock() {
            *m.entry(pin).or_default() += 1;
        }
        InFlight(pin)
    }
}

impl Drop for InFlight {
    fn drop(&mut self) {
        if let Ok(mut m) = PINS_IN_FLIGHT.lock()
            && let Some(n) = m.get_mut(self.0)
        {
            *n -= 1;
            if *n == 0 {
                m.remove(self.0);
            }
        }
    }
}

/// What `regress` concluded: the pins that now diverge, and every pin's
/// verdict for the outcome manifest.
pub struct Regression {
    pub regressions: Vec<(String, Divergence)>,
    pub verdicts: Vec<(String, Recorded)>,
}

/// Check one regression pin: either a `// repl-v1:` multi-input REPL session
/// or a single-program pin.
pub(crate) async fn check_pin(prog: &str, timeout: Duration) -> CheckOutcome {
    if repl_fuzz::is_repl_session(prog) {
        let sess = match repl_fuzz::ReplSession::parse(prog) {
            Ok(s) => s,
            Err(e) => {
                let o = Outcome::CompileErr(e.into());
                return CheckOutcome::Diverge(Divergence {
                    code: prog.to_string(),
                    reference: o.clone(),
                    tested: o,
                    tier: OracleTier::Exact,
                    pair: Pair::Unparsed,
                });
            }
        };
        return match repl_fuzz::check_repl_session(&sess, timeout).await {
            Ok(None) => {
                CheckOutcome::Agree(Recorded { verdict: Verdict::Ran, why: None })
            }
            Ok(Some(f)) => CheckOutcome::Diverge(Divergence {
                code: prog.to_string(),
                reference: Outcome::CompileErr(
                    format!("repl step {} agreed", f.step).into(),
                ),
                tested: Outcome::CompileErr(f.render().into()),
                tier: OracleTier::Exact,
                pair: Pair::Repl,
            }),
            Err(e) => CheckOutcome::Harness(e),
        };
    }
    check_outcome(prog, timeout).await
}

/// Measure fused-region count for one regression pin (`// repl-v1:` or program).
pub(crate) async fn fusecheck_pin(prog: &str, timeout: Duration) -> Result<u64, String> {
    if repl_fuzz::is_repl_session(prog) {
        let sess = repl_fuzz::ReplSession::parse(prog)?;
        return repl_fuzz::count_fused(&sess, timeout).await;
    }
    match compile_with_stats(prog, Mode::Jit, timeout).await {
        CompileOutcome::Compiled(s) | CompileOutcome::Rejected(_, s) => {
            Ok(s.fused as u64)
        }
        CompileOutcome::Failed(e) => Err(e),
    }
}

/// Run the embedded regression corpus (every finding under `findings/`)
/// through the oracle, in parallel. An agreement a loaded run cannot vouch
/// for (both contained or both rejected, unless the outcome manifest
/// records that class for the pin, or unsure) is retried alone at 4x,
/// where a still-quiet pin passes on its own character. `bless` retries
/// every one of them, so the verdicts it records are the unloaded ones.
pub async fn run_regression(timeout: Duration, bless: bool) -> Regression {
    let entries = corpus::REGRESSION_CORPUS;
    let recorded = manifest_rows::<Recorded>(OUTCOME_MANIFEST);
    let mut regressions = Vec::new();
    let mut verdicts: Vec<Option<Recorded>> = vec![None; entries.len()];
    let mut suspect: Vec<usize> = Vec::new();
    let job = |i: usize| async move {
        let _pin = InFlight::enter(entries[i].0);
        check_pin(entries[i].1, timeout).await
    };
    windowed(entries.len(), regress_parallelism(), job, |i, res| {
        let (d, r) = match res {
            Ok(CheckOutcome::Agree(r)) => (None, r),
            Ok(CheckOutcome::Diverge(d)) => {
                (Some(d), Recorded { verdict: Verdict::Unsure, why: None })
            }
            Ok(CheckOutcome::Harness(e)) => {
                panic!("regress {}: harness failure: {e}", entries[i].0)
            }
            Err(e) => panic!("regress {}: {e}", entries[i].0),
        };
        let trusted = match r.verdict {
            Verdict::Ran | Verdict::Excluded => true,
            Verdict::Contained | Verdict::Rejected => {
                !bless && recorded.get(entries[i].0) == Some(&r)
            }
            Verdict::Unsure => false,
        };
        match d {
            Some(d) => regressions.push((entries[i].0.to_string(), d)),
            None if trusted => verdicts[i] = Some(r),
            None => suspect.push(i),
        }
    })
    .await;
    if !suspect.is_empty() {
        eprintln!(
            "regress: retrying {} untrusted agreement(s) sequentially at full budget",
            suspect.len()
        );
        for i in suspect {
            match check_pin(entries[i].1, timeout * 4).await {
                CheckOutcome::Diverge(d) => {
                    regressions.push((entries[i].0.to_string(), d))
                }
                CheckOutcome::Agree(r) => verdicts[i] = Some(r),
                CheckOutcome::Harness(e) => {
                    panic!("regress {}: harness failure: {e}", entries[i].0)
                }
            }
        }
    }
    for (i, r) in verdicts.iter_mut().enumerate() {
        let Some(rec) = r else { continue };
        if repl_fuzz::is_repl_session(entries[i].1) {
            continue;
        }
        let d = match unparsed(entries[i].1, rec, timeout * 4).await {
            Some(d) => Some(d),
            None => misdeclared(entries[i].1, rec.verdict, timeout * 4).await,
        };
        if let Some(d) = d {
            regressions.push((entries[i].0.to_string(), d));
            *r = None;
        }
    }
    let verdicts = entries
        .iter()
        .zip(verdicts)
        .filter_map(|((name, _), v)| v.map(|v| (name.to_string(), v)))
        .collect();
    Regression { regressions, verdicts }
}

/// A pin both engines refuse because it does not parse: it pins nothing,
/// whatever it was refused for once.
async fn unparsed(prog: &str, rec: &Recorded, timeout: Duration) -> Option<Divergence> {
    let Recorded { verdict: Verdict::Rejected, .. } = rec else { return None };
    let e =
        check_only(prog, timeout).await.err().filter(|e| e.contains("Parse error"))?;
    let o = Outcome::CompileErr(e.into());
    Some(Divergence {
        code: prog.to_string(),
        reference: o.clone(),
        tested: o,
        tier: oracle_tier(prog),
        pair: Pair::Unparsed,
    })
}

/// The checked-in outcome manifest: one `verdict<TAB>name` line per
/// corpus program, written by `regress --bless` (then rebuild to embed).
pub static OUTCOME_MANIFEST: &str =
    include_str!(concat!(env!("CARGO_MANIFEST_DIR"), "/outcome.manifest"));

/// The rows of a `value<TAB>name` manifest, the name the last field.
fn manifest_rows<V: FromStr>(manifest: &str) -> BTreeMap<&str, V> {
    manifest
        .lines()
        .filter_map(|l| l.rsplit_once('\t'))
        .filter_map(|(v, n)| v.parse().ok().map(|v| (n, v)))
        .collect()
}

/// What one run measured for a pin.
pub enum Measured<'a, V> {
    Value(&'a V),
    /// The measurement failed, with this reason.
    Unreadable(&'a str),
    /// Reported elsewhere (a regression): no line here, and its row is
    /// not stale.
    Elsewhere,
}

/// `live` against a `value<TAB>name` manifest, one line per
/// disagreement: in live order, then the rows whose pin is gone.
/// `changed` words a recorded value the live one disagrees with.
fn manifest_diff<'a, V: FromStr + fmt::Display + 'a>(
    manifest: &str,
    live: impl IntoIterator<Item = (&'a str, Measured<'a, V>)>,
    changed: impl Fn(&str, &V, &V) -> Option<String>,
) -> Vec<String> {
    let mut recorded = manifest_rows::<V>(manifest);
    let mut out = Vec::new();
    for (n, m) in live {
        let rec = recorded.remove(n);
        match (m, rec) {
            (Measured::Elsewhere, _) => (),
            (Measured::Unreadable(e), _) => {
                let last = e.lines().rev().find(|l| !l.trim().is_empty()).unwrap_or(e);
                out.push(format!("unreadable: {n}: {last}"));
            }
            (Measured::Value(v), Some(r)) => out.extend(changed(n, &r, v)),
            (Measured::Value(v), None) => {
                out.push(format!("unrecorded: {n} ({v}) — bless to record"))
            }
        }
    }
    for (n, r) in recorded {
        out.push(format!("stale manifest row: {n} ({r}) — bless to drop"));
    }
    out
}

/// The live verdicts against the manifest. A recorded `unsure` row
/// compares equal to anything; a confident recorded verdict that went
/// `unsure` (after `run_regression`'s alone retry) is a mismatch.
pub fn outcome_mismatches(manifest: &str, r: &Regression) -> Vec<String> {
    let live = r.verdicts.iter().map(|(n, v)| (n.as_str(), Measured::Value(v)));
    let regressed = r.regressions.iter().map(|(n, _)| (n.as_str(), Measured::Elsewhere));
    manifest_diff(manifest, live.chain(regressed), |n, r: &Recorded, v| {
        (r.verdict != Verdict::Unsure && r != v)
            .then(|| format!("changed outcome: {n}: {r} -> {v}"))
    })
}

/// The marker a corpus pin carries when both engines are meant to
/// reject it (a typechecker refusal pinned as a refusal).
pub const EXPECT_REJECT: &str = "// expect: reject";

/// A pin whose verdict contradicts its `// expect: reject` marker: both
/// engines reject a pin without it, or do not both reject one with it. A rejection
/// agrees with itself, so the marker is what tells the two apart.
pub(crate) async fn misdeclared(
    prog: &str,
    verdict: Verdict,
    timeout: Duration,
) -> Option<Divergence> {
    let marked = prog.lines().any(|l| l.trim() == EXPECT_REJECT);
    let pair = match (marked, verdict) {
        (false, Verdict::Rejected) => Pair::Rejected,
        (true, v) if v != Verdict::Rejected => Pair::Accepted,
        _ => return None,
    };
    let outcome = run_program(prog, Mode::Interp, timeout).await;
    let rejected = matches!(outcome, Outcome::CompileErr(_) | Outcome::RuntimeErr(_));
    if rejected != (pair == Pair::Rejected) {
        return None;
    }
    Some(Divergence {
        code: prog.to_string(),
        reference: outcome.clone(),
        tested: outcome,
        tier: oracle_tier(prog),
        pair,
    })
}

/// Number of programs in the embedded regression corpus.
pub fn regression_corpus_len() -> usize {
    corpus::REGRESSION_CORPUS.len()
}

/// The checked-in fusion-coverage manifest: one `count<TAB>name` line
/// per corpus program, `count` its fused regions. `regress` diffs live
/// counts against it so a silent de-fusion regression fails loud;
/// `fusecheck --bless` rewrites the file (then rebuild to embed).
pub static FUSECHECK_MANIFEST: &str =
    include_str!(concat!(env!("CARGO_MANIFEST_DIR"), "/fusecheck.manifest"));

/// Fused-region count per corpus program, in corpus order. Jit mode,
/// compile only, so the count cannot depend on run-time pacing. A count
/// that could not be measured is `Err` and must be treated as a gate
/// failure, never as 0.
pub async fn run_fusecheck(timeout: Duration) -> Vec<(String, Result<u64, String>)> {
    let entries = corpus::REGRESSION_CORPUS;
    let mut counts: Vec<Result<u64, String>> =
        vec![Err("never measured".to_string()); entries.len()];
    let job = |i: usize| async move { fusecheck_pin(entries[i].1, timeout).await };
    windowed(entries.len(), regress_parallelism(), job, |i, r| {
        counts[i] = r.and_then(|r| r)
    })
    .await;
    entries.iter().zip(counts).map(|((name, _), c)| (name.to_string(), c)).collect()
}

/// Every way the live counts disagree with the `manifest`, one line
/// each: an unreadable count, a program that lost or gained fusion, one
/// the manifest does not record, or a row whose program is gone. Empty
/// means the manifest holds.
pub fn fusecheck_mismatches(
    manifest: &str,
    counts: &[(String, Result<u64, String>)],
) -> Vec<String> {
    use std::cmp::Ordering;
    let live = counts.iter().map(|(n, c)| {
        let m = match c {
            Ok(c) => Measured::Value(c),
            Err(e) => Measured::Unreadable(e.as_str()),
        };
        (n.as_str(), m)
    });
    manifest_diff(manifest, live, |n, r: &u64, c| match r.cmp(c) {
        Ordering::Equal => None,
        Ordering::Greater => Some(format!("LOST fusion: {n}: {r} -> {c}")),
        Ordering::Less => Some(format!("changed fusion: {n}: {r} -> {c}")),
    })
}

/// The oracle-soundness gate: same program, same mode, twice → identical
/// traces, over every corpus seed plus `iters` generated programs.
/// Returns the programs whose traces disagreed with themselves, tagged
/// with the mode that flaked. Must be empty.
pub async fn selfcheck(
    iters: usize,
    seed: u64,
    timeout: Duration,
) -> Vec<(String, &'static str)> {
    // Subjects are everything with a sound comparison at some tier;
    // tier-Excluded programs are non-subjects. The 100% bar also
    // polices the tier list: a missing marker shows up as a flake.
    let deterministic = |p: &str| oracle_tier(p) != OracleTier::Excluded;
    let mut rng = mutate::Rng::new(seed);
    let mut progs: Vec<String> = corpus::all_seeds()
        .iter()
        .filter(|s| deterministic(s))
        .map(|s| s.to_string())
        .collect();
    // half single-burst, half scheduled reactive: the injection driver
    // is part of the oracle
    for i in 0..iters {
        if i % 2 == 0 {
            progs.push(generate::gen_program(&mut rng));
        } else {
            progs.push(generate::reactive::gen_reactive_program(&mut rng));
        }
    }
    let mut flaky = Vec::new();
    let mut done = 0usize;
    let mut inconclusive = 0usize;
    let job = |i: usize| {
        let prog = progs[i].clone();
        async move { selfcheck_isolated(&prog, timeout).await }
    };
    windowed(progs.len(), parallelism(), job, |i, res| {
        let modes = res.unwrap_or_else(|e| {
            eprintln!("selfcheck worker panicked: {e}");
            vec!["panicked"]
        });
        // budget-limited subjects are counted, never failed on
        for mode in modes {
            if mode == "inconclusive" {
                inconclusive += 1;
            } else {
                // streamed as they land: a killed run must not take the list
                eprintln!("FLAKY under {mode}: {}", progs[i].replace('\n', "\\n"));
                flaky.push((progs[i].clone(), mode));
            }
        }
        done += 1;
        if done % 200 == 0 {
            eprintln!(
                "  …{done}/{} selfchecked, {} flaky, {inconclusive} inconclusive",
                progs.len(),
                flaky.len()
            );
        }
    })
    .await;
    if inconclusive > 0 {
        eprintln!(
            "selfcheck: {inconclusive}/{} subject(s) inconclusive — timed out at 4x \
             the budget on the confirm pair, so determinism was not measured for them",
            progs.len()
        );
    }
    flaky
}

/// What a fuzz campaign found.
#[derive(Debug, Default, Clone)]
pub struct FuzzStats {
    /// Mutants that were generated and run through the oracle.
    pub run: usize,
    /// Of those, the ones both builds refused: what a generator template
    /// that turned ill-typed wastes.
    pub refused: usize,
    /// Confirmed divergences (including duplicates of already-saved bugs).
    pub divergences: usize,
    /// Mutants that KILLED their (isolated) evaluator process — signal
    /// death, abort, or a wedged child (including duplicates).
    pub crashes: usize,
    /// Ring admissions: agreeing, both-modes-ran mutants whose AST shape
    /// was novel this campaign (0 in generate lanes).
    pub novel: usize,
}

/// A persistent, deduplicated divergence corpus on disk. Loaded once at
/// startup, then grown live: each new divergence is minimized, deduped
/// by its minimized text and written to its own `.gx` immediately.
/// Thread-safe.
pub struct Corpus {
    dir: std::path::PathBuf,
    seen: std::sync::Mutex<std::collections::HashSet<String>>,
    /// Findings claimed per [`Finding::key`], this campaign's and those on
    /// disk.
    pub(crate) keys: std::sync::Mutex<AHashMap<String, usize>>,
    counter: std::sync::atomic::AtomicUsize,
}

const KEY_LINE: &str = "// key: ";

impl Corpus {
    /// Load every `*.gx` already in `dir`, keying the dedup set on each
    /// file's minimized program. Creates `dir` if absent.
    pub fn load(dir: &std::path::Path) -> Self {
        let _ = std::fs::create_dir_all(dir);
        let mut seen = std::collections::HashSet::new();
        let mut keys: AHashMap<String, usize> = AHashMap::new();
        let mut max_idx = 0usize;
        if let Ok(rd) = std::fs::read_dir(dir) {
            for ent in rd.flatten() {
                let path = ent.path();
                if path.extension().and_then(|e| e.to_str()) != Some("gx") {
                    continue;
                }
                let stem = path.file_stem().and_then(|s| s.to_str());
                let kind = stem.and_then(|s| {
                    s.strip_prefix("divergence_")
                        .map(|n| ("divergence", n))
                        .or_else(|| s.strip_prefix("crash_").map(|n| ("crash", n)))
                        .or_else(|| s.strip_prefix("typeflip_").map(|n| ("typeflip", n)))
                });
                if let Ok(body) = std::fs::read_to_string(&path) {
                    if let Some(k) = body.lines().find_map(|l| l.strip_prefix(KEY_LINE)) {
                        *keys.entry(unescape_line(k)).or_default() += 1;
                    }
                    let dedup = match kind.map(|(k, _)| k) {
                        Some("typeflip") => typeflip_class_of(&body),
                        Some("crash") => {
                            body.split_once("// mutant:\n").map(|(_, p)| crash_key(p))
                        }
                        Some("divergence") => extract_minimized(&body),
                        _ => extract_minimized(&body)
                            .or_else(|| typeflip_class_of(&body))
                            .or_else(|| {
                                body.split_once("// mutant:\n").map(|(_, p)| crash_key(p))
                            }),
                    };
                    if let Some(d) = dedup {
                        seen.insert(d);
                    }
                }
                if let Some(n) = kind.and_then(|(_, s)| s.parse::<usize>().ok()) {
                    max_idx = max_idx.max(n + 1);
                }
            }
        }
        Corpus {
            dir: dir.to_path_buf(),
            seen: std::sync::Mutex::new(seen),
            keys: std::sync::Mutex::new(keys),
            counter: std::sync::atomic::AtomicUsize::new(max_idx),
        }
    }

    /// Number of distinct findings in the corpus.
    pub fn len(&self) -> usize {
        self.seen.lock().unwrap().len()
    }

    pub fn is_empty(&self) -> bool {
        self.len() == 0
    }

    /// Claim a minimization for `key`: false once [`MINIMIZE_PER_KEY`]
    /// findings have it.
    pub fn claim(&self, key: &str) -> bool {
        let mut keys = self.keys.lock().unwrap();
        let n = keys.entry(key.to_string()).or_default();
        *n += 1;
        *n <= MINIMIZE_PER_KEY
    }

    /// Record a divergence if its minimized form is new. Returns `true`
    /// when newly written (caller prints it), `false` for a duplicate.
    /// The dedup key is the minimized text, so distinct root causes get
    /// distinct files while many raw mutants that reduce to the same
    /// canonical repro collapse to one.
    pub fn record(&self, f: &Finding, mutant: &str, minimized: &str) -> bool {
        let key = minimized.trim().to_string();
        {
            let mut seen = self.seen.lock().unwrap();
            if !seen.insert(key) {
                return false;
            }
        }
        let n = self.counter.fetch_add(1, std::sync::atomic::Ordering::Relaxed);
        // The mutant is comment data: its newlines are escaped so a
        // multi-line mutant cannot land a bare program line mid-header.
        // The outcome lines are clipped by render; the traces are
        // reproducible from the program text below.
        let (la, lb) = &f.labels;
        let body = format!(
            "// bisect: {}\n{KEY_LINE}{}\n// {la}: {}\n// {lb}: {}\n\
             // mutant: {}\n// minimized:\n{}\n",
            f.bisect,
            escape_line(&f.key),
            f.reference,
            f.tested,
            mutant.replace('\n', "\\n"),
            minimized,
        );
        // a write failure is a broken harness: die loudly
        if let Err(e) =
            std::fs::write(self.dir.join(format!("divergence_{n:06}.gx")), body)
        {
            eprintln!("FATAL fuzz harness: cannot write finding: {e}");
            std::process::exit(2);
        }
        true
    }

    /// Record a process-killing program under its claim key (its
    /// [`crash_claim`]), dedup'd by its minimized form when it has one,
    /// else by its normalized text. Crash findings must not be promoted to
    /// `findings/` until fixed: regress runs in-process.
    pub fn record_crash(
        &self,
        prog: &str,
        status: &str,
        claim: &str,
        minimized: Option<&str>,
    ) -> bool {
        let key = minimized.map_or_else(|| crash_key(prog), |m| m.trim().to_string());
        {
            let mut seen = self.seen.lock().unwrap();
            if !seen.insert(key) {
                return false;
            }
        }
        let n = self.counter.fetch_add(1, std::sync::atomic::Ordering::Relaxed);
        let program = match minimized {
            Some(m) => {
                format!("// mutant: {}\n// minimized:\n{m}", prog.replace('\n', "\\n"))
            }
            None => format!("// mutant:\n{prog}"),
        };
        let body = format!(
            "// CRASH: child {status}\n{KEY_LINE}{}\n\
             // do not promote to findings/ until fixed (regress runs in-process)\n\
             {program}\n",
            escape_line(claim),
        );
        if let Err(e) = std::fs::write(self.dir.join(format!("crash_{n:06}.gx")), body) {
            eprintln!("FATAL fuzz harness: cannot write finding: {e}");
            std::process::exit(2);
        }
        true
    }

    /// Record a confirmed acceptance flip if its class is new. The file
    /// is the subject under a comment header, so `graphix-fuzz typemorph
    /// <file>` reproduces it as it stands.
    pub fn record_typeflip(
        &self,
        prog: &str,
        id: &str,
        head: &str,
        mutant: Option<&str>,
    ) -> bool {
        let class = typeflip_class(id, head);
        {
            let mut seen = self.seen.lock().unwrap();
            if !seen.insert(class.clone()) {
                return false;
            }
        }
        let n = self.counter.fetch_add(1, std::sync::atomic::Ordering::Relaxed);
        let mutant = mutant
            .map(|m| format!("// mutant: {}\n", escape_line(m)))
            .unwrap_or_default();
        let body = format!(
            "// typeflip {id}: {head}\n{TYPEFLIP_CLASS}{class}\n{mutant}{prog}\n"
        );
        if let Err(e) = std::fs::write(self.dir.join(format!("typeflip_{n:06}.gx")), body)
        {
            eprintln!("FATAL fuzz harness: cannot write finding: {e}");
            std::process::exit(2);
        }
        true
    }
}

/// The typeflip dedup key: the transform kind (the probe id without its
/// site) and the normalized rejection head. Shared by `record_typeflip`
/// and `Corpus::load`.
fn typeflip_class(id: &str, head: &str) -> String {
    let kind = id.split_once('#').map_or(id, |(k, _)| k);
    format!("TYPEFLIP:{kind}: {head}")
}

const TYPEFLIP_CLASS: &str = "// class: ";

fn typeflip_class_of(body: &str) -> Option<String> {
    body.lines().find_map(|l| l.strip_prefix(TYPEFLIP_CLASS)).map(str::to_string)
}

/// Extract the minimized program (the text after the `// minimized:`
/// marker) from a recorded divergence file, trimmed — the dedup key.
fn extract_minimized(body: &str) -> Option<String> {
    body.split_once("// minimized:\n").map(|(_, m)| m.trim().to_string())
}

/// The crash-dedup key: the program with every digit run collapsed to
/// one `N`, so literal variants of one crash shape share a slot. Shared
/// by `record_crash` and `Corpus::load`.
pub(crate) fn crash_key(prog: &str) -> String {
    format!("CRASH:{}", collapse_numbers(prog.trim()))
}

/// `s` with every digit run collapsed to one `N`.
pub(crate) fn collapse_numbers(s: &str) -> String {
    let mut key = String::with_capacity(s.len());
    let mut in_digits = false;
    let mut chars = s.chars().peekable();
    while let Some(c) = chars.next() {
        if c.is_ascii_digit()
            || (c == '-' && chars.peek().is_some_and(|n| n.is_ascii_digit()))
        {
            // a leading `-` folds into the digit run; a `-` not followed
            // by a digit keys literally
            if !in_digits {
                key.push('N');
                in_digits = true;
            }
        } else {
            in_digits = false;
            key.push(c);
        }
    }
    key
}
