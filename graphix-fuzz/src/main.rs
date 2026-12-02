//! `graphix-fuzz`: the differential fuzzer CLI. `check <file>` runs
//! interp vs jit and reports a divergence; `run <file>` prints every
//! mode's outcome; the rest are campaigns, gates and hidden workers
//! (see the usage string). See design/graphix_fuzz.md.

use ahash::AHashMap;
use anyhow::{Result, bail};
use graphix_fuzz::{
    CAMPAIGN_MINIMIZE_BUDGET, Corpus, Mode, OUTCOME_MANIFEST, Outcome, Regression,
    Verdict, fusecheck_mismatches, fuzz, generate_campaign, minimize, outcome_mismatches,
    regression_corpus_len, render, run_fusecheck, run_regression,
};
use std::{
    future::Future,
    process::ExitCode,
    sync::{Arc, LazyLock},
    time::Duration,
};

/// Default soak mix, as CPU shares `fuzz:generate:reactive:typemorph`,
/// the first three weighted by measured findings per CPU-second.
const DEFAULT_MIX: &str = "50:25:25:10";

/// The compile rate, in percent, below which `gen-check` fails: the
/// generator is type-correct by construction, so a template that turned
/// ill-typed shows here before it wastes a soak's subjects.
const GEN_CHECK_FLOOR: f64 = 95.0;

/// Parse a `fuzz:generate:reactive:typemorph` CPU-share mix. Shares are
/// relative; the pool normalizes them.
fn parse_mix(spec: &str) -> Result<[f64; graphix_fuzz::SOURCES]> {
    let parts: Vec<&str> = spec.split(':').collect();
    if parts.len() != graphix_fuzz::SOURCES {
        bail!("mix must be fuzz:generate:reactive:typemorph, got {spec:?}");
    }
    let mut out = [0.0; graphix_fuzz::SOURCES];
    for (i, p) in parts.iter().enumerate() {
        out[i] = p
            .parse::<f64>()
            .map_err(|_| anyhow::anyhow!("mix component {p:?} is not a number"))?;
        if out[i] < 0.0 || !out[i].is_finite() {
            bail!("mix component {p:?} must be finite and non-negative");
        }
    }
    if out.iter().sum::<f64>() <= 0.0 {
        bail!("mix must have at least one positive share");
    }
    Ok(out)
}

/// Parse an iteration count. `forever`/`inf`/`0` → run forever (`None`);
/// a number → that many; absent/garbage → a sane default.
fn parse_iters(arg: Option<&String>, default: usize) -> Option<usize> {
    match arg.map(String::as_str) {
        None => Some(default),
        Some("forever") | Some("inf") | Some("0") => None,
        Some(s) => Some(s.parse().unwrap_or(default)),
    }
}

fn fmt_iters(iters: Option<usize>) -> String {
    iters.map_or_else(|| "forever".to_string(), |n| n.to_string())
}

// Every budget scales by GRAPHIX_FUZZ_TIMEOUT_SCALE (integer, default 1,
// set per machine) so every derived margin stays coherent.
static TIMEOUT_SCALE: LazyLock<u32> = LazyLock::new(|| {
    std::env::var("GRAPHIX_FUZZ_TIMEOUT_SCALE")
        .ok()
        .and_then(|s| s.parse().ok())
        .map(|n: u32| n.clamp(1, 100))
        .unwrap_or(1)
});

fn scaled(secs: u64) -> Duration {
    Duration::from_secs(secs) * *TIMEOUT_SCALE
}

fn timeout() -> Duration {
    scaled(10)
}

// A regression surfaces fast; a legitimately-bottom program only has to
// confirm "still all-Timeout".
fn regress_timeout() -> Duration {
    scaled(3)
}

// Generated programs terminate in milliseconds or produce bottom; a
// real divergence surfaces well within 3s.
fn campaign_timeout() -> Duration {
    scaled(3)
}

fn fusecheck_timeout() -> Duration {
    scaled(60)
}

/// Run `f` on a runtime of its own with a worker per core. The in-process
/// gates compile on their runtime's workers; this one keeps two for the
/// campaigns, whose work is in children.
async fn on_all_cores<F>(f: F) -> F::Output
where
    F: Future + Send + 'static,
    F::Output: Send + 'static,
{
    let (tx, rx) = tokio::sync::oneshot::channel();
    std::thread::spawn(move || {
        let rt = tokio::runtime::Builder::new_multi_thread()
            .worker_threads(std::thread::available_parallelism().map_or(4, |n| n.get()))
            .enable_all()
            .build()
            .expect("the gate runtime");
        let _ = tx.send(rt.block_on(f));
    });
    rx.await.expect("the gate runtime panicked")
}

/// The fusion half of `regress`: every corpus program's fused-region
/// count against the embedded manifest. Returns the mismatch count.
async fn print_fusecheck() -> usize {
    let counts = on_all_cores(run_fusecheck(fusecheck_timeout())).await;
    let bad = fusecheck_mismatches(graphix_fuzz::FUSECHECK_MANIFEST, &counts);
    for l in &bad {
        println!("  {l}");
    }
    println!("fusion manifest: {} programs, {} mismatches", counts.len(), bad.len());
    bad.len()
}

/// The regression corpus through the oracle, then each pin's verdict
/// against the outcome manifest. Returns regressions plus mismatches.
async fn print_regression() -> usize {
    let r = regress(false).await;
    let bad = outcome_mismatches(OUTCOME_MANIFEST, &r);
    for l in &bad {
        println!("  {l}");
    }
    println!("outcome manifest: {} programs, {} mismatches", r.verdicts.len(), bad.len());
    r.regressions.len() + bad.len()
}

async fn regress(bless: bool) -> Regression {
    let r = on_all_cores(run_regression(regress_timeout(), bless)).await;
    println!(
        "regression corpus: {} programs, {} regressions",
        regression_corpus_len(),
        r.regressions.len()
    );
    for (name, d) in &r.regressions {
        println!("  REGRESSION {name} — {}", d.bisect());
        let (a, b) = d.pair.labels();
        println!("    {a}={}", render(&d.reference));
        println!("    {b}={}", render(&d.tested));
    }
    r
}

fn first_line(s: &str) -> String {
    s.lines().next().unwrap_or("").to_string()
}

/// A reject's bucket: its innermost cause (the last non-blank line), cut
/// to 120 bytes at a char boundary.
fn reject_key(err: &str) -> String {
    let last = err.lines().rev().find(|l| !l.trim().is_empty()).unwrap_or("").trim();
    let mut end = last.len().min(120);
    while !last.is_char_boundary(end) {
        end -= 1;
    }
    last[..end].to_string()
}

/// Where a campaign records findings: `GRAPHIX_FUZZ_CORPUS` (a relative
/// one under `cwd`, the launch directory), else outside the synced repo. Concurrent campaigns must not share one (colliding
/// finding indices).
fn corpus_dir(cwd: &std::path::Path) -> std::path::PathBuf {
    let dir: std::path::PathBuf = match std::env::var_os("GRAPHIX_FUZZ_CORPUS") {
        Some(p) => p.into(),
        None => std::env::home_dir()
            .map(|h| h.join("tmp/target/fuzz/crashes"))
            .unwrap_or_else(|| "fuzz/crashes".into()),
    };
    cwd.join(dir)
}

/// Per-feature compile rates for gen-check/reactive-check, bucketed by
/// source shape. A 0% row is a dead generator arm; an "absent" row is an
/// arm that stopped firing, so each lane lists only the arms it has.
fn feature_report(progs: &[String], ok: &[bool], reactive: bool) {
    let sub = |pat: &'static str| move |p: &str| p.contains(pat);
    // a `&` that is not half of `&&`
    let reference = |p: &str| {
        let b = p.as_bytes();
        (0..b.len()).any(|i| {
            b[i] == b'&' && b.get(i + 1) != Some(&b'&') && (i == 0 || b[i - 1] != b'&')
        })
    };
    let mut features: Vec<(&str, Box<dyn Fn(&str) -> bool>)> = vec![
        ("catch", Box::new(sub("catch("))),
        ("qop-catch", Box::new(sub(")?"))),
        ("qop-dollar", Box::new(sub("$"))),
        ("select", Box::new(sub("select "))),
        ("guard", Box::new(sub(" if "))),
        ("rec", Box::new(sub("let rec"))),
        ("array-hof", Box::new(sub("array::"))),
        ("map-hof", Box::new(sub("map::"))),
        ("list-hof", Box::new(sub("list::"))),
        ("list-lit", Box::new(sub("[<"))),
        ("collection-trait", Box::new(sub("Collection::"))),
        ("filter-map", Box::new(sub("filter_map("))),
        ("keep-null", Box::new(sub("`Keep(null)"))),
        ("keep-nested", Box::new(sub("`Keep(`Keep("))),
        ("str", Box::new(sub("str::"))),
        ("variant", Box::new(sub("`"))),
        ("connect", Box::new(sub("<-"))),
        ("cast", Box::new(sub("cast<"))),
        ("refs", Box::new(reference)),
        ("dyn-modules", Box::new(sub(" dynamic {"))),
        ("files", Box::new(sub("file-v1"))),
    ];
    if reactive {
        features.extend([
            ("reactive", Box::new(sub("schedule-v1")) as Box<dyn Fn(&str) -> bool>),
            ("dyn-reload", Box::new(sub("mod dr"))),
            ("dyn-slot-del", Box::new(sub("mod ds"))),
            ("dyn-nested", Box::new(sub("mod inner dynamic"))),
            ("dyn-twin", Box::new(sub("probe_refused"))),
        ]);
    } else {
        features.extend([
            ("re", Box::new(sub("re::")) as Box<dyn Fn(&str) -> bool>),
            ("trait-union-call", Box::new(sub("::both("))),
            ("bounded-hof-call", Box::new(sub("::tsum("))),
            ("collection-generic-call", Box::new(sub("::csize("))),
            ("use-super", Box::new(sub("use super::"))),
            ("use-main", Box::new(sub("use m"))),
            ("path-super", Box::new(sub("super::m"))),
            ("path-package", Box::new(sub("package::m"))),
        ]);
    }
    println!("  per-feature compile rates:");
    for (name, has) in &features {
        let idx: Vec<usize> =
            progs.iter().enumerate().filter(|(_, p)| has(p)).map(|(i, _)| i).collect();
        if idx.is_empty() {
            println!("    {name:>12}: absent from sample  <-- arm not firing?");
            continue;
        }
        let c = idx.iter().filter(|&&i| ok[i]).count();
        let pct = c as f64 * 100.0 / idx.len() as f64;
        let mark = if c == 0 { "  <-- DEAD ARM" } else { "" };
        println!("    {name:>12}: {c}/{} ({pct:.1}%){mark}", idx.len());
    }
}

/// A harness child's last act: its CPU to the sandbox and its verdict
/// to the file the parent named (argv[2]).
fn finish_child(args: &[String], verdict: &str) -> Result<()> {
    let path = args
        .get(2)
        .ok_or_else(|| anyhow::anyhow!("{} requires a verdict path", args[1]))?;
    graphix_fuzz::report_self_cpu(std::path::Path::new(path));
    std::fs::write(path, verdict)?;
    std::process::exit(0)
}

/// A check child's per-run budget: the parent's, in milliseconds at
/// argv[3], else `default`.
fn parent_budget(args: &[String], default: fn() -> Duration) -> Duration {
    args.get(3).and_then(|ms| ms.parse().ok()).map_or_else(default, Duration::from_millis)
}

/// Read a whole program from stdin (the `check-one` / `minimize-one`
/// isolated-worker input channel).
fn read_stdin() -> Result<String> {
    use std::io::Read;
    let mut buf = String::new();
    std::io::stdin().read_to_string(&mut buf)?;
    Ok(buf)
}

/// Whether subcommand `cmd` runs subjects in this process: the check
/// children, the gates, and the interactive checks.
fn runs_subjects_in_process(cmd: &str) -> bool {
    matches!(
        cmd,
        "check-one"
            | "run-one"
            | "gen-batch"
            | "detcheck-one"
            | "selfcheck-one"
            | "minimize-one"
            | "typemorph-one"
            | "gen-check"
            | "reactive-check"
            | "regress"
            | "fusecheck"
            | "check"
            | "run"
            | "minimize"
            | "soak"
            | "fuzz"
            | "generate"
    )
}

/// Whether subcommand `cmd` takes a program file as its argument.
fn takes_path(cmd: &str) -> bool {
    matches!(cmd, "check" | "run" | "minimize")
}

// Two worker threads on purpose: the work is in the children, each
// with its own runtime, and every parent thread is one stolen from them
// (measured: per-core sizing was a 7.5x throughput regression).
// CR claude for claude: [structure/low] main is one function of about 770 lines
// covering twenty-odd subcommands. gen-check, reactive-check, leakcheck, fusecheck and
// soak have their bodies inline, and the `[n] [seed]` parse is repeated in seven arms.
// The `Err(e)` arms of gen-check's and reactive-check's `windowed` callbacks cannot
// run: both subcommands install the abort-on-panic hook, so a worker panic aborts the
// process before the JoinSet sees it. Fix: give each subcommand body its own function
// called from the match, add one helper for the count and seed arguments, and delete
// the two dead arms. Found by reading; not run. (fuzz-main-aux-08)
#[tokio::main(flavor = "multi_thread", worker_threads = 2)]
async fn main() -> Result<ExitCode> {
    // Before anything allocates: the child half of the sandbox's
    // address-space limit.
    graphix_fuzz::apply_mem_limit();
    graphix_fuzz::set_budgets();
    // the JIT's parallel runs are the default mode at a threshold every
    // fork point pays
    graphix_compiler::cost::fix_calibration(graphix_fuzz::AUTO_T);
    let mut args: Vec<String> = std::env::args().collect();
    let reactive = args.iter().any(|a| a == "--reactive");
    args.retain(|a| a != "--reactive");
    // A subcommand that runs subjects in this process (a check child, a
    // gate, an interactive check) aborts on a panic and runs in a sandbox
    // cwd: a panic on a subject's runtime thread is caught by the runtime and both
    // engines then fail alike, which a verdict reads as AGREE, and a
    // generated program writes files at arbitrary paths. One that only
    // spawns children leaves both to them.
    let in_process = args.get(1).is_some_and(|c| runs_subjects_in_process(c));
    if in_process {
        let report = std::panic::take_hook();
        std::panic::set_hook(Box::new(move |info| {
            report(info);
            let pins = graphix_fuzz::pins_in_flight();
            if !pins.is_empty() {
                eprintln!("regression pins in flight: {}", pins.join(", "));
            }
            std::process::abort()
        }));
    }
    // Worker processes are sandboxed by the spawning campaign
    // (GRAPHIX_FUZZ_SANDBOXED); this covers manual invocations. A path
    // argument is resolved before the chdir.
    let sandbox_cwd = std::env::var_os("GRAPHIX_FUZZ_SANDBOXED").is_none() && in_process;
    if sandbox_cwd
        && takes_path(args.get(1).map(String::as_str).unwrap_or(""))
        && let Some(f) = args.get_mut(2)
        && let Ok(abs) = std::fs::canonicalize(&*f)
    {
        *f = abs.to_string_lossy().into_owned();
    }
    // captured before the sandbox chdir: `fusecheck --bless` and
    // `regress --bless` write here
    let orig_cwd = std::env::current_dir()?;
    let _cwd_guard = if sandbox_cwd {
        let d = tempfile::tempdir()?;
        std::env::set_current_dir(d.path())?;
        Some(d)
    } else {
        None
    };
    let gen_one = move |rng: &mut graphix_fuzz::mutate::Rng| {
        if reactive {
            graphix_fuzz::generate::reactive::gen_reactive_program(rng)
        } else {
            graphix_fuzz::generate::gen_program(rng)
        }
    };
    // the regression corpus by name, then `n` generated subjects
    let corpus_and_generated = |n: usize, seed: u64| -> Vec<(String, String)> {
        let mut rng = graphix_fuzz::mutate::Rng::new(seed);
        graphix_fuzz::corpus::REGRESSION_CORPUS
            .iter()
            .map(|(name, prog)| (name.to_string(), prog.to_string()))
            .chain((0..n).map(|i| (format!("gen#{i}"), gen_one(&mut rng))))
            .collect()
    };
    match args.get(1).map(String::as_str) {
        Some("gen") => {
            // print N generated programs, no oracle
            let n: usize = args.get(2).and_then(|s| s.parse().ok()).unwrap_or(10);
            let seed: u64 = args.get(3).and_then(|s| s.parse().ok()).unwrap_or(1);
            let mut rng = graphix_fuzz::mutate::Rng::new(seed);
            for _ in 0..n {
                println!("{}\n", gen_one(&mut rng));
            }
        }
        Some("gen-check") => {
            // generator health: compile rate + reject reasons; the
            // generator is type-correct by construction
            let n: usize = args.get(2).and_then(|s| s.parse().ok()).unwrap_or(500);
            let seed: u64 = args.get(3).and_then(|s| s.parse().ok()).unwrap_or(1);
            let progs: Vec<String> = {
                let mut rng = graphix_fuzz::mutate::Rng::new(seed);
                (0..n).map(|_| gen_one(&mut rng)).collect()
            };
            let par =
                std::thread::available_parallelism().map(|n| n.get() * 2).unwrap_or(8);
            let mut compiled = 0usize;
            // bucket by the innermost cause, with one example program per
            // bucket
            let mut rejects: std::collections::BTreeMap<String, (usize, String)> =
                std::collections::BTreeMap::new();
            // `GRAPHIX_FUZZ_DUMP_REJECTS=<dir>`: write each rejected
            // program with its full error to `<dir>/reject_<i>.gx`
            let dump_dir = std::env::var_os("GRAPHIX_FUZZ_DUMP_REJECTS");
            let mut ok = vec![false; progs.len()];
            let job = |i: usize| {
                let p = progs[i].clone();
                async move { graphix_fuzz::compile_program(&p, Mode::Interp).await }
            };
            graphix_fuzz::windowed(n, par, job, |i, res| match res {
                Ok(None) => {
                    compiled += 1;
                    ok[i] = true;
                }
                Ok(Some(err)) => {
                    if let Some(dir) = &dump_dir {
                        let p =
                            std::path::Path::new(dir).join(format!("reject_{i:06}.gx"));
                        let body = format!(
                            "{}\n// gen-check reject:\n// {}\n",
                            progs[i],
                            err.replace('\n', "\n// ")
                        );
                        let _ = std::fs::write(p, body);
                    }
                    rejects
                        .entry(reject_key(&err))
                        .or_insert_with(|| (0, progs[i].clone()))
                        .0 += 1;
                }
                Err(e) => {
                    rejects
                        .entry(format!("worker panicked: {}", reject_key(&e)))
                        .or_insert_with(|| (0, progs[i].clone()))
                        .0 += 1;
                }
            })
            .await;
            let rate = compiled as f64 * 100.0 / n as f64;
            println!("gen-check: seed={seed}: {compiled}/{n} compiled ({rate:.1}%)");
            feature_report(&progs, &ok, false);
            let mut buckets: Vec<(usize, String, String)> =
                rejects.into_iter().map(|(k, (c, ex))| (c, k, ex)).collect();
            buckets.sort_by(|a, b| b.0.cmp(&a.0));
            for (count, msg, example) in buckets.iter().take(15) {
                println!("  {count:>4}  {msg}");
                println!("        e.g. {example}");
            }
            if buckets.len() > 15 {
                println!("  … {} more reject buckets", buckets.len() - 15);
            }
            if rate < GEN_CHECK_FLOOR {
                println!("gen-check: below the {GEN_CHECK_FLOOR}% floor");
                return Ok(ExitCode::FAILURE);
            }
        }
        Some("regress") if args.iter().any(|a| a == "--bless") => {
            // records every pin's verdict, each untrusted one retried
            // alone (rebuild afterward: the compare reads the embedded copy)
            let r = regress(true).await;
            if !r.regressions.is_empty() {
                eprintln!(
                    "regress --bless: {} pin(s) regress; fix them before blessing, or \
                     their rows would be dropped",
                    r.regressions.len()
                );
                return Ok(ExitCode::FAILURE);
            }
            let out: String =
                r.verdicts.iter().map(|(n, v)| format!("{v}\t{n}\n")).collect();
            let path = orig_cwd.join("graphix-fuzz/outcome.manifest");
            std::fs::write(&path, out).unwrap_or_else(|e| {
                panic!("writing {} (run from the repo root): {e}", path.display())
            });
            println!("regress: blessed {} verdicts — rebuild to embed", r.verdicts.len());
        }
        Some("regress") => {
            let n = print_regression().await + print_fusecheck().await;
            if n > 0 {
                return Ok(ExitCode::FAILURE);
            }
        }
        Some("leakcheck") => {
            // RSS leak lane: run each witness under both modes on the
            // given shell binary and require the fused RSS slope within
            // headroom of the interp slope. Linux only (/proc).
            let Some(bin) = args.get(2).cloned() else {
                eprintln!("usage: graphix-fuzz leakcheck <graphix-bin> [secs]");
                return Ok(ExitCode::from(2));
            };
            let secs: u64 = args.get(3).and_then(|s| s.parse().ok()).unwrap_or(60);
            let mut bad = 0usize;
            for (name, prog) in LEAK_WITNESSES {
                let dir = tempfile::tempdir()?;
                let f = dir.path().join("w.gx");
                std::fs::write(&f, prog)?;
                let mut slopes = [0f64; 2];
                let mut died = false;
                for (i, mode_args) in [&["--no-fusion"][..], &[][..]].iter().enumerate() {
                    let mut child = std::process::Command::new(&bin)
                        .arg("--no-cache")
                        .args(*mode_args)
                        .arg(&f)
                        .stdout(std::process::Stdio::null())
                        .stderr(std::process::Stdio::null())
                        .spawn()?;
                    let pid = child.id();
                    std::thread::sleep(Duration::from_secs(5));
                    let a = vm_rss_kb(pid);
                    std::thread::sleep(Duration::from_secs(secs));
                    let b = vm_rss_kb(pid);
                    let exited = child.try_wait()?;
                    let _ = child.kill();
                    let _ = child.wait();
                    match (a, b, exited) {
                        (Some(a), Some(b), None) => {
                            slopes[i] = (b as f64 - a as f64) / secs as f64
                        }
                        (.., status) => {
                            let mode = if i == 0 { "interp" } else { "jit" };
                            println!(
                                "  {name}: {mode} child died early ({status:?})  <-- DIED"
                            );
                            died = true;
                        }
                    }
                }
                if died {
                    bad += 1;
                    continue;
                }
                let [interp, jit] = slopes;
                // 50 kB/s of slack rides load noise without hiding a
                // real leak at 60s; the node-walk's own bound leaves room
                // for its allocator warming over the first minute
                let ok = jit <= interp + 50.0 && interp <= 1024.0;
                if !ok {
                    bad += 1;
                }
                println!(
                    "  {name}: interp {interp:.1} kB/s, jit {jit:.1} kB/s{}",
                    if ok { "" } else { "  <-- LEAK" }
                );
            }
            println!(
                "leakcheck: {} witnesses, {bad} leaks or deaths",
                LEAK_WITNESSES.len()
            );
            if bad > 0 {
                return Ok(ExitCode::FAILURE);
            }
        }
        Some("fusecheck") => {
            // `--bless` rewrites the manifest from the live counts
            // (rebuild afterward: the compare reads the embedded copy);
            // without it this is the fusion half of `regress`.
            if args.iter().any(|a| a == "--bless") {
                let counts =
                    on_all_cores(graphix_fuzz::run_fusecheck(fusecheck_timeout())).await;
                let mut unreadable = 0usize;
                let mut out = String::new();
                for (n, c) in &counts {
                    match c {
                        Ok(c) => out.push_str(&format!("{c}\t{n}\n")),
                        Err(e) => {
                            unreadable += 1;
                            println!("  unreadable: {n}: {}", first_line(e));
                        }
                    }
                }
                if unreadable > 0 {
                    eprintln!(
                        "fusecheck: refusing to bless — {unreadable} unreadable counts"
                    );
                    return Ok(ExitCode::FAILURE);
                }
                let path = orig_cwd.join("graphix-fuzz/fusecheck.manifest");
                std::fs::write(&path, out).unwrap_or_else(|e| {
                    panic!("writing {} (run from the repo root): {e}", path.display())
                });
                println!(
                    "fusecheck: blessed {} entries — rebuild to embed",
                    counts.len()
                );
            } else if print_fusecheck().await > 0 {
                return Ok(ExitCode::FAILURE);
            }
        }
        Some("reactive-check") => {
            // reactive-generator health: programs must quiesce within
            // their trace budget and injection epochs must advance the
            // trace. Interp only.
            let n: usize = args.get(2).and_then(|s| s.parse().ok()).unwrap_or(200);
            let seed: u64 = args.get(3).and_then(|s| s.parse().ok()).unwrap_or(1);
            let progs: Vec<String> = {
                let mut rng = graphix_fuzz::mutate::Rng::new(seed);
                (0..n)
                    .map(|_| {
                        graphix_fuzz::generate::reactive::gen_reactive_program(&mut rng)
                    })
                    .collect()
            };
            let par =
                std::thread::available_parallelism().map(|n| n.get() * 2).unwrap_or(8);
            let (mut compiled, mut quiesced, mut advanced, mut wedged) = (0, 0, 0, 0);
            // programs with a ceremony, and those whose ceremonies never
            // completed a run (every completed run prints `run ..`)
            let (mut ceremonies, mut unrun) = (0, 0);
            let mut ok = vec![false; progs.len()];
            let mut rejects: std::collections::BTreeMap<String, usize> =
                std::collections::BTreeMap::new();
            let job = |i: usize| {
                let p = progs[i].clone();
                async move { graphix_fuzz::run_program(&p, Mode::Interp, timeout()).await }
            };
            graphix_fuzz::windowed(n, par, job, |i, res| {
                let out = match res {
                    Ok(out) => out,
                    Err(e) => Outcome::RuntimeErr(format!("worker panicked: {e}")),
                };
                if !matches!(
                    out,
                    Outcome::CompileErr(_)
                        | Outcome::RuntimeErr(_)
                        | Outcome::HarnessErr(_)
                        | Outcome::TypeViolation(_)
                ) {
                    ok[i] = true;
                }
                match out {
                    Outcome::CompileErr(e) => {
                        *rejects.entry(reject_key(&e)).or_default() += 1
                    }
                    Outcome::RuntimeErr(e) => {
                        *rejects
                            .entry(reject_key(&format!("RUNTIME: {}", first_line(&e))))
                            .or_default() += 1
                    }
                    Outcome::HarnessErr(e) => {
                        *rejects
                            .entry(reject_key(&format!("HARNESS: {}", first_line(&e))))
                            .or_default() += 1
                    }
                    Outcome::TypeViolation(e) => {
                        *rejects
                            .entry(reject_key(&format!("TYPE: {}", first_line(&e))))
                            .or_default() += 1
                    }
                    Outcome::Timeout(_) => {
                        compiled += 1;
                        wedged += 1;
                    }
                    Outcome::Checked => unreachable!("a run never answers Checked"),
                    Outcome::Trace(t) => {
                        compiled += 1;
                        if progs[i].contains("println(\"run [") {
                            ceremonies += 1;
                            if !t.stdout.iter().any(|l| l.text.starts_with("run ")) {
                                unrun += 1;
                            }
                        }
                        if !t.epochs.iter().any(|e| e.capped) {
                            quiesced += 1;
                        }
                        // advanced iff any epoch past the compile
                        // burst produced events
                        let has_inj = t.epochs.len() > 1;
                        if !has_inj || t.epochs[1..].iter().any(|e| !e.events.is_empty())
                        {
                            advanced += 1;
                        }
                    }
                }
            })
            .await;
            let pct = |x: usize| x as f64 * 100.0 / n as f64;
            println!(
                "reactive-check: seed={seed}: {compiled}/{n} compiled ({:.1}%), \
                 quiesced {quiesced} ({:.1}%), epochs-advanced {advanced} ({:.1}%), \
                 wedged {wedged}, ceremonies {ceremonies} ({unrun} never completed a run)",
                pct(compiled),
                pct(quiesced),
                pct(advanced),
            );
            feature_report(&progs, &ok, true);
            let mut buckets: Vec<(usize, String)> =
                rejects.into_iter().map(|(k, c)| (c, k)).collect();
            buckets.sort_by(|a, b| b.0.cmp(&a.0));
            for (count, msg) in buckets.iter().take(15) {
                println!("  {count:>4}  {msg}");
            }
        }
        Some("selfcheck") => {
            // oracle-soundness gate: per-mode trace determinism; must be
            // 100% before any interp-vs-jit finding is trusted
            let iters = args.get(2).and_then(|s| s.parse().ok()).unwrap_or(1000);
            let seed: u64 = args.get(3).and_then(|s| s.parse().ok()).unwrap_or(1);
            let total = regression_corpus_len();
            println!(
                "selfcheck: {iters} generated (seed={seed}) + corpus \
                 (≥{total} seeds), twice per mode"
            );
            let flaky = graphix_fuzz::selfcheck(iters, seed, timeout()).await;
            if flaky.is_empty() {
                println!("selfcheck OK — every trace deterministic in both modes");
            } else {
                for (prog, mode) in &flaky {
                    println!("FLAKY under {mode}: {}", prog.replace('\n', "\\n"));
                }
                println!("selfcheck FAILED — {} flaky traces", flaky.len());
                return Ok(ExitCode::FAILURE);
            }
        }
        // Hidden workers. The verdict rides a file the parent names,
        // never stdout or the exit status: the program under test can
        // write to stdout and call sys::exit. detcheck-one drives the
        // program to quiescence so the lazily compiled per-slot kernels
        // all appear in the CLIF dump: `ran`, `reject` or `timeout`.
        Some("detcheck-one") => {
            let code = read_stdin()?;
            let verdict = match graphix_fuzz::run_program(
                code.trim(),
                Mode::Jit,
                timeout(),
            )
            .await
            {
                Outcome::CompileErr(e) => {
                    eprintln!("COMPILE REJECT: {e}");
                    "reject"
                }
                Outcome::Timeout(_) => "timeout",
                Outcome::Trace(_)
                | Outcome::RuntimeErr(_)
                | Outcome::HarnessErr(_)
                | Outcome::TypeViolation(_) => "ran",
                Outcome::Checked => unreachable!("a run never answers Checked"),
            };
            finish_child(&args, verdict)?;
        }
        // typemorph child: base program on stdin, verdict lines to the
        // file named by argv[2]
        Some("typemorph-one") => {
            let per_check = parent_budget(&args, timeout);
            let code = read_stdin()?;
            let text = match graphix_fuzz::typemorph_subject(
                code.trim(),
                per_check,
                graphix_fuzz::TM_CAP,
            )
            .await
            {
                Ok(rep) => rep.render(),
                Err(e) => format!("HARNESS {e}\n"),
            };
            finish_child(&args, &text)?;
        }
        // one-shot triage: every applicable transform on <file>, flips
        // confirmed in a fresh child
        Some("typemorph") => {
            let f = args
                .get(2)
                .cloned()
                .ok_or_else(|| anyhow::anyhow!("typemorph <file>"))?;
            let code = std::fs::read_to_string(&f)?;
            let flips =
                graphix_fuzz::typemorph_scan(vec![(f.clone(), code)], timeout()).await;
            for (name, detail) in &flips {
                println!("TYPEFLIP {name} {detail}");
            }
            if flips.is_empty() {
                println!("typemorph: no flips");
            } else {
                return Ok(ExitCode::FAILURE);
            }
        }
        // the acceptance-plane gate: corpus + n generated subjects
        Some("typemorph-scan") => {
            let n: usize = args.get(2).and_then(|s| s.parse().ok()).unwrap_or(100);
            let seed: u64 = args.get(3).and_then(|s| s.parse().ok()).unwrap_or(1);
            let programs = corpus_and_generated(n, seed);
            let total = programs.len();
            let corpus_n = total - n;
            let generated: AHashMap<String, String> =
                programs[corpus_n..].iter().cloned().collect();
            let flips = graphix_fuzz::typemorph_scan(programs, timeout()).await;
            for (name, detail) in &flips {
                println!("TYPEFLIP {name}: {detail}");
                let subject = name.split(':').next().unwrap_or(name);
                if let Some(prog) = generated.get(subject) {
                    println!("    subject: {}", prog.replace('\n', "\\n"));
                }
            }
            println!(
                "typemorph-scan: {total} programs ({corpus_n} corpus + {n} generated), {} flips",
                flips.len()
            );
            if !flips.is_empty() {
                return Ok(ExitCode::FAILURE);
            }
        }
        // the determinism gate: every Exact-tier program in two fresh
        // child processes, normalized CLIF dumps compared. Non-Exact
        // tiers are skipped: IO pacing varies which slots populate.
        Some("detcheck") => {
            let n: usize = args.get(2).and_then(|s| s.parse().ok()).unwrap_or(200);
            let seed: u64 = args.get(3).and_then(|s| s.parse().ok()).unwrap_or(1);
            let mut programs = corpus_and_generated(n, seed);
            let total = programs.len();
            programs.retain(|(_, prog)| {
                graphix_fuzz::oracle_tier(prog) == graphix_fuzz::OracleTier::Exact
            });
            let skipped = total - programs.len();
            let flaps = graphix_fuzz::detcheck(programs, timeout()).await;
            for (name, detail) in &flaps {
                println!("FLAP {name}: {detail}");
            }
            println!(
                "detcheck: {total} programs ({} corpus + {n} generated, \
                 {skipped} non-Exact skipped), {} flaps",
                total - n,
                flaps.len()
            );
            if !flaps.is_empty() {
                return Ok(ExitCode::FAILURE);
            }
        }
        // the aggregator's worker: told what to make, not what to run
        Some("gen-batch") => {
            let out_path = args
                .get(2)
                .cloned()
                .ok_or_else(|| anyhow::anyhow!("gen-batch requires an output path"))?;
            let order = graphix_fuzz::WorkOrder::decode(&read_stdin()?)?;
            let mut out = std::fs::File::create(&out_path)?;
            graphix_fuzz::run_work_order(&order, campaign_timeout(), &mut out).await;
        }
        // isolated check: program on stdin, verdict written to the file
        // named by argv[2] (the exit status is the subject's to set)
        Some("check-one") => {
            let code = read_stdin()?;
            let verdict = match graphix_fuzz::check_outcome(
                code.trim(),
                parent_budget(&args, campaign_timeout),
            )
            .await
            {
                graphix_fuzz::CheckOutcome::Diverge(d) => {
                    format!("diverge\n{}", graphix_fuzz::Finding::of(&d).encode())
                }
                graphix_fuzz::CheckOutcome::Agree(_) => "agree\n".to_string(),
                graphix_fuzz::CheckOutcome::Harness(e) => format!("harness\n{e}\n"),
            };
            finish_child(&args, &verdict)?;
        }
        // one mode alone: `trace` in the file named by argv[2] when it
        // produced one
        Some("run-one") => {
            let run = args.get(4..7).map(|a| a.join(" ")).unwrap_or_default();
            let code = read_stdin()?;
            let budget = parent_budget(&args, campaign_timeout);
            let o = graphix_fuzz::run_named(code.trim(), &run, budget).await?;
            finish_child(
                &args,
                if matches!(o, Outcome::Trace(_)) { "trace" } else { "other" },
            )?;
        }
        // isolated selfcheck worker: the flaky modes, one per line, in the
        // file named by argv[2]
        Some("selfcheck-one") => {
            let code = read_stdin()?;
            let modes = graphix_fuzz::selfcheck_one(code.trim(), timeout()).await;
            finish_child(
                &args,
                &modes.iter().map(|m| format!("{m}\n")).collect::<String>(),
            )?;
        }
        // isolated minimizer: program on stdin, reduced program written
        // to the file named by argv[2]
        Some("minimize-one") => {
            // the best so far is the verdict, so a child killed at its
            // deadline still returns a partial minimum
            let code = read_stdin()?;
            let path = args.get(2).cloned().unwrap_or_default();
            let progress = |text: &str| {
                let tmp = format!("{path}.tmp");
                if std::fs::write(&tmp, text).is_ok() {
                    let _ = std::fs::rename(&tmp, &path);
                }
            };
            let want = args.get(3).map(String::as_str);
            let (min, _) = minimize(
                code.trim(),
                graphix_fuzz::Judge::for_key(want, campaign_timeout()),
                CAMPAIGN_MINIMIZE_BUDGET,
                want,
                &progress,
            )
            .await;
            finish_child(&args, &min)?;
        }
        Some(cmd @ ("generate" | "fuzz")) => {
            // `forever`/`0` runs until killed; the corpus is loaded up
            // front so a finding is never re-reported
            let iters = parse_iters(args.get(2), if cmd == "fuzz" { 50 } else { 100 });
            let seed: u64 = args.get(3).and_then(|s| s.parse().ok()).unwrap_or(1);
            let out = corpus_dir(&orig_cwd);
            let corpus = Arc::new(Corpus::load(&out));
            println!(
                "corpus: {} existing divergences loaded from {}/",
                corpus.len(),
                out.display()
            );
            // regression gate first
            let regressions = print_regression().await;
            let before = corpus.len();
            println!(
                "{cmd}: iters={} seed={seed} → {}/",
                fmt_iters(iters),
                out.display()
            );
            let stats = if cmd == "fuzz" {
                fuzz(iters, seed, campaign_timeout(), &corpus).await
            } else {
                generate_campaign(iters, seed, campaign_timeout(), &corpus, reactive)
                    .await
            };
            let new = corpus.len() - before;
            println!(
                "done: {} programs ({} refused), {} divergences, {} crashes \
                 ({new} new, {} total in corpus), {} novel shapes",
                stats.run,
                stats.refused,
                stats.divergences,
                stats.crashes,
                corpus.len(),
                stats.novel
            );
            if new > 0 || regressions > 0 {
                return Ok(ExitCode::FAILURE);
            }
        }
        // a whole campaign in one process: all three sources through one
        // pool, divided by measured CPU
        Some("soak") => {
            let iters = parse_iters(args.get(2), 100);
            let seed: u64 = args.get(3).and_then(|s| s.parse().ok()).unwrap_or(1);
            let mix = args.get(4).map(String::as_str).unwrap_or(DEFAULT_MIX).to_string();
            let w = parse_mix(&mix)?;
            let out = corpus_dir(&orig_cwd);
            let corpus = Arc::new(Corpus::load(&out));
            println!(
                "corpus: {} existing divergences loaded from {}/",
                corpus.len(),
                out.display()
            );
            // soak.sh gates the campaign before it launches the soak
            let regressions = match std::env::var_os("GRAPHIX_FUZZ_GATED") {
                Some(_) => 0,
                None => print_regression().await,
            };
            let before = corpus.len();
            println!(
                "soak: iters={} seed={seed} mix={mix} → {}/",
                fmt_iters(iters),
                out.display()
            );
            // per-source seed streams stay separate so a subject is
            // reproducible from its source and seed
            let per_source =
                graphix_fuzz::run_aggregator(&corpus, seed, iters, campaign_timeout(), w)
                    .await;
            let new = corpus.len() - before;
            let total: f64 = per_source.iter().map(|(_, _, c)| c.as_secs_f64()).sum();
            for (name, stats, cpu) in &per_source {
                let pct =
                    if total > 0.0 { cpu.as_secs_f64() * 100.0 / total } else { 0.0 };
                let findings = graphix_fuzz::SourceKind::parse(name)
                    .map_or("divergences", |k| k.findings());
                println!(
                    "done {name}: {} programs ({} refused), {} {findings}, {} crashes, \
                     {} novel shapes, {:.0}% cpu",
                    stats.run,
                    stats.refused,
                    stats.divergences,
                    stats.crashes,
                    stats.novel,
                    pct
                );
            }
            println!("{new} new, {} total in corpus", corpus.len());
            if new > 0 || regressions > 0 {
                return Ok(ExitCode::FAILURE);
            }
        }
        // the campaign's view of a program: checked in a child as a
        // suspect is, crash and containment rules included
        Some("check-isolated") => {
            let path = args.get(2).ok_or_else(|| {
                anyhow::anyhow!("usage: graphix-fuzz check-isolated <file>")
            })?;
            let code = std::fs::read_to_string(path)?;
            println!(
                "{}",
                graphix_fuzz::check_isolated_report(code.trim(), campaign_timeout())
                    .await
            );
        }
        Some("minimize") => {
            let path = match args.get(2) {
                Some(p) => p,
                None => bail!("usage: graphix-fuzz minimize <file> [budget]"),
            };
            // the budget is oracle checks; interactive, so generous
            let budget = args.get(3).and_then(|s| s.parse().ok()).unwrap_or(4000);
            let code = std::fs::read_to_string(path)?;
            // each candidate in a child: a reduction may crash
            let judge = graphix_fuzz::Judge::Isolated(timeout());
            let (min, calls) = minimize(code.trim(), judge, budget, None, &|_| ()).await;
            println!("minimized ({calls} checks):\n{min}");
            println!("{}", graphix_fuzz::check_isolated_report(&min, timeout()).await);
        }
        Some(cmd @ ("check" | "run")) => {
            let path = match args.get(2) {
                Some(p) => p,
                None => bail!("usage: graphix-fuzz {cmd} <file>"),
            };
            let code = std::fs::read_to_string(path)?;
            let code = code.trim();
            match cmd {
                "run" => {
                    let routes = graphix_fuzz::session_routes(code);
                    for (mode, &route) in [Mode::Interp, Mode::Jit]
                        .into_iter()
                        .flat_map(|m| routes.iter().map(move |r| (m, r)))
                    {
                        let (o, stats) = graphix_fuzz::run_program_with_stats_routed(
                            code,
                            mode,
                            route,
                            timeout(),
                        )
                        .await;
                        println!("{mode:?}/{route:?}: {}", render(&o));
                        match stats {
                            _ if matches!(mode, Mode::Interp) => (),
                            None => println!("  fusion: the runtime did not answer"),
                            Some(stats) => {
                                println!(
                                    "  fusion: attempted={} fused={} jit_generations={}",
                                    stats.attempted, stats.fused, stats.jit_generations
                                );
                                for failure in &stats.failed {
                                    println!(
                                        "  failed {:?}: {}",
                                        failure.id, failure.reason
                                    );
                                }
                            }
                        }
                    }
                    for (mode, &route) in [Mode::Interp, Mode::Jit]
                        .into_iter()
                        .flat_map(|m| routes.iter().map(move |r| (m, r)))
                    {
                        let (cold, warm) =
                            graphix_fuzz::cold_warm(code, mode, route, timeout()).await;
                        for (name, o) in [("cold", &cold), ("warm", &warm)] {
                            println!("{mode:?}/{route:?}/{name}: {}", render(o));
                        }
                    }
                }
                "check" => match graphix_fuzz::check_outcome(code, timeout()).await {
                    graphix_fuzz::CheckOutcome::Agree(r)
                        if r.verdict == Verdict::Excluded =>
                    {
                        println!(
                            "EXCLUDED — the oracle compares no values of this program; its \
                             sessions agree in kind"
                        )
                    }
                    graphix_fuzz::CheckOutcome::Agree(r)
                        if r.verdict == Verdict::Unsure =>
                    {
                        println!(
                            "UNSURE — no divergence, but a retry, slowness, containment or \
                             nondeterminism decided it (see above)"
                        )
                    }
                    graphix_fuzz::CheckOutcome::Agree(r) => {
                        println!(
                            "AGREE ({}) — every comparison the program owes holds",
                            r.verdict
                        )
                    }
                    graphix_fuzz::CheckOutcome::Harness(e) => {
                        println!("HARNESS — {e}");
                        return Ok(ExitCode::FAILURE);
                    }
                    graphix_fuzz::CheckOutcome::Diverge(d) => {
                        let (la, lb) = d.pair.labels();
                        println!("DIVERGENCE — {}", d.bisect());
                        println!("  {la}: {}", render(&d.reference));
                        println!("  {lb}: {}", render(&d.tested));
                        return Ok(ExitCode::FAILURE);
                    }
                },
                _ => unreachable!(),
            }
        }
        _ => bail!(
            "usage: graphix-fuzz <check|run|minimize|typemorph> <file>  |  \
             graphix-fuzz soak [iters] [seed] [fuzz:generate:reactive:typemorph]  |  \
             graphix-fuzz <fuzz|generate> [iters] [seed] [--reactive]  |  \
             graphix-fuzz <gen|gen-check> [n] [seed] [--reactive]  |  \
             graphix-fuzz reactive-check [n] [seed]  |  \
             graphix-fuzz typemorph-scan [n] [seed]  |  \
             graphix-fuzz selfcheck [iters] [seed]  |  \
             graphix-fuzz <regress|fusecheck> [--bless]"
        ),
    }
    Ok(ExitCode::SUCCESS)
}

/// `VmRSS` of `pid` in kB (Linux `/proc`).
fn vm_rss_kb(pid: u32) -> Option<u64> {
    let status = std::fs::read_to_string(format!("/proc/{pid}/status")).ok()?;
    status
        .lines()
        .find(|l| l.starts_with("VmRSS:"))?
        .split_whitespace()
        .nth(1)?
        .parse()
        .ok()
}

/// Long-running leak witnesses for `leakcheck`. The control rows keep
/// the gate honest: a shared baseline drift fails nothing.
const LEAK_WITNESSES: &[(&str, &str)] = &[
    (
        // fused destructuring lets binding owned strings and arrays every
        // tick, the value an adopted block local
        "let-destructure",
        "let clk = sys::time::timer(duration:0.001s, true);\n\
         let x = i64:0;\n\
         x <- clk ~ (x + i64:1);\n\
         let f = |n: i64| {\n\
           let (a, s) = (n, \"s[n]\");\n\
           let {p, q} = {p: s, q: [s, \"t[a]\"]};\n\
           str::len(p) + array::len(q)\n\
         };\n\
         f(x)\n",
    ),
    (
        // fused handler-less `$` minting an owned error every tick
        "qop-scalar-error",
        "let clk = sys::time::timer(duration:0.001s, true);\n\
         let x = i64:0;\n\
         x <- clk ~ (x + i64:1);\n\
         let d = (i64:10 /? (x - x))$;\n\
         let s = d + i64:1;\n\
         s\n",
    ),
    (
        // control: same shape, divisor never 0
        "qop-scalar-control",
        "let clk = sys::time::timer(duration:0.001s, true);\n\
         let x = i64:0;\n\
         x <- clk ~ (x + i64:1);\n\
         let d = (i64:10 /? (x - x + i64:1))$;\n\
         let s = d + i64:1;\n\
         s\n",
    ),
    (
        // a fresh owned string per tick through a fused result
        "string-churn",
        "let clk = sys::time::timer(duration:0.001s, true);\n\
         let x = i64:0;\n\
         x <- clk ~ (x + i64:1);\n\
         str::to_upper(\"[x]abc\")\n",
    ),
    (
        // a fused select arm's owned variant-payload bind
        "select-payload-bind",
        "let clk = sys::time::timer(duration:0.001s, true);\n\
         let x = i64:0;\n\
         x <- clk ~ (x + i64:1);\n\
         select `A([x, i64:2, i64:3]) { `A(xs) => array::len(xs) }\n",
    ),
    (
        // an or-arm's owned binds forwarded through the or-chain, under a
        // guard that goes bottom (div0) with them in scope
        "select-or-arm-bottom-guard",
        "let clk = sys::time::timer(duration:0.001s, true);\n\
         let x = i64:0;\n\
         x <- clk ~ (x + i64:1);\n\
         let d = x % i64:5;\n\
         let v: [`A(string, Array<i64>), `B(string, Array<i64>)] = select x % i64:2 {\n\
             i64:0 => `A(\"s[x]\", [x]),\n\
             _ => `B(\"t\", [x, x])\n\
         };\n\
         select v {\n\
             `A(s, a) | `B(s, a) if (i64:10 / d) > i64:1 => str::len(s) + array::len(a),\n\
             _ => i64:0\n\
         }\n",
    ),
    (
        // owned binds below the arm's top: an element's or-pattern under a
        // guard that goes bottom, a payload's struct and a list head's tuple
        "select-leaf-binds",
        "let clk = sys::time::timer(duration:0.001s, true);\n\
         let x = i64:0;\n\
         x <- clk ~ (x + i64:1);\n\
         let d = x % i64:5;\n\
         let v: [`A(string, Array<i64>), `B(string, Array<i64>)] = select x % i64:2 {\n\
             i64:0 => `A(\"s[x]\", [x]),\n\
             _ => `B(\"t\", [x, x])\n\
         };\n\
         let o = select (v, x) {\n\
             (`A(s, a) | `B(s, a), n) if (i64:10 / d) > i64:1 => str::len(s) + array::len(a) + n,\n\
             _ => i64:0\n\
         };\n\
         let p = select `P({s: \"p[x]\", a: [x]}) { `P({s, a}) => str::len(s) + array::len(a) };\n\
         let l = select [<(\"h[x]\", [x]), (\"t\", [])>] {\n\
             [<(s, a), ..>] => str::len(s) + array::len(a),\n\
             [<>] => i64:0\n\
         };\n\
         o + p + l\n",
    ),
    (
        // the list face: `ListHead`/`ListTail` clones in a list-pattern arm
        "select-list-binds",
        "let clk = sys::time::timer(duration:0.001s, true);\n\
         let x = i64:0;\n\
         x <- clk ~ (x + i64:1);\n\
         select [<[x, i64:2], [i64:3, i64:4]>] {\n\
             [<h, t..>] => array::len(h),\n\
             [<>] => i64:0\n\
         }\n",
    ),
    (
        // a tail loop's body let shadowing a formal, dropped per pass
        "tail-rebind-shadowed-formal",
        "let clk = sys::time::timer(duration:0.001s, true);\n\
         let x = i64:0;\n\
         x <- clk ~ (x + i64:1);\n\
         let rec f = |n: i64, a: Array<i64>| -> Array<i64> {\n\
             let a = [n, n, n, n, n, n, n, n];\n\
             select n { i64:0 => a, n => f(n - i64:1, a) }\n\
         };\n\
         array::len(f(x % i64:100 + i64:100, [x]))\n",
    ),
    (
        // an owned payload bind read beside a jump, in a select nested
        // in tail position: every arm's exit drops it once
        "nested-tail-select-payload",
        "let clk = sys::time::timer(duration:0.001s, true);\n\
         let x = i64:0;\n\
         x <- clk ~ (x + i64:1);\n\
         type L = [`C(Array<i64>, L), `N];\n\
         let rec f = |l: L, k: i64, acc: i64| -> i64 select l {\n\
             `N => acc,\n\
             `C(xs, rest) => select k {\n\
                 i64:0 => f(rest, k, acc + array::len(xs)),\n\
                 _ => acc + array::len(xs)\n\
             }\n\
         };\n\
         f(`C([x, i64:1, i64:2], `C([x, i64:3], `N)), x % i64:2, i64:0)\n",
    ),
    (
        // a fused select's owned bind of a nullable's non-scalar payload,
        // taken and masked by a guard every tick
        "select-nullable-bind",
        "let clk = sys::time::timer(duration:0.001s, true);\n\
         let x = i64:0;\n\
         x <- clk ~ (x + i64:1);\n\
         let s: [null, string] = select x % i64:3 { i64:0 => null, _ => \"abc[x]\" };\n\
         let a: [null, Array<i64>] = select x % i64:2 { i64:0 => null, _ => [x, x] };\n\
         let n = select s { null as _ => i64:0, s if str::len(s) > i64:4 => i64:1, s => str::len(s) };\n\
         let m = select a { null as _ => i64:0, a => array::len(a) };\n\
         n + m\n",
    ),
    (
        // owned subslice and non-scalar element binds in a fused tail
        // loop over a fresh array every tick
        "select-slice-binds",
        "let clk = sys::time::timer(duration:0.001s, true);\n\
         let x = i64:0;\n\
         x <- clk ~ (x + i64:1);\n\
         let rec g = |a: Array<string>, acc: i64| -> i64 select a {\n\
             [] => acc,\n\
             [s, tail..] if str::len(s) > i64:3 => g(tail, acc + i64:1),\n\
             [s, tail..] => g(tail, acc + str::len(s))\n\
         };\n\
         g([\"a[x]\", \"bc[x]\", \"d\"], i64:0)\n",
    ),
    (
        // owned binds read through a nested variant's borrowed payload,
        // taken and masked by a guard every tick
        "select-nested-variant-binds",
        "let clk = sys::time::timer(duration:0.001s, true);\n\
         let x = i64:0;\n\
         x <- clk ~ (x + i64:1);\n\
         type T = [`A(`B(i64, string)), `C];\n\
         let t: T = select x % i64:3 { i64:0 => `C, _ => `A(`B(x, \"s[x]\")) };\n\
         select t { `A(`B(n, s)) if n % i64:2 == i64:0 => str::len(s), `A(`B(n, _)) => n, `C => i64:0 }\n",
    ),
    (
        // a recursion that shrinks and regrows every tick: each fresh
        // activation's lazy bind settles its own types
        "regrown-recursion",
        "let clk = sys::time::timer(duration:0.001s, true);\n\
         let x = i64:0;\n\
         x <- clk ~ (x + i64:1);\n\
         let rec f = |k: i64| -> i64 select k { i64:0 => i64:0, _ => i64:1 + f(k - i64:1) };\n\
         f(select x % i64:2 { i64:0 => i64:50, _ => i64:1 })\n",
    ),
    (
        // the same as a tail recursion: activations in the node-walk
        "regrown-tail-recursion",
        "let clk = sys::time::timer(duration:0.001s, true);\n\
         let x = i64:0;\n\
         x <- clk ~ (x + i64:1);\n\
         let rec f = |k: i64, a: i64| -> i64 select k { i64:0 => a, _ => f(k - i64:1, a + i64:1) };\n\
         f(select x % i64:2 { i64:0 => i64:50, _ => i64:1 }, i64:0)\n",
    ),
    (
        // a string read into a value-shaped formal, owned by the call
        "string-into-value-formal",
        "let clk = sys::time::timer(duration:0.001s, true);\n\
         let x = i64:0;\n\
         x <- clk ~ (x + i64:1);\n\
         let g = |v: [string, null]| -> i64 select v { null as _ => i64:0, _ => i64:1 };\n\
         let rec f = |n: i64, acc: i64| -> i64 {\n\
             let s = \"abcdefghijklmnop[n]\";\n\
             select n { i64:0 => acc, n => f(n - i64:1, acc + g(s)) }\n\
         };\n\
         f(x % i64:100 + i64:100, i64:0)\n",
    ),
    (
        // shed activations of a recursion owning a nested loop's chain
        "shed-activation-chains",
        "let clk = sys::time::timer(duration:0.001s, true);\n\
         let x = i64:0;\n\
         x <- clk ~ (x + i64:1);\n\
         let rec f = |k: i64, a: Array<Array<i64>>| -> i64 select k {\n\
             i64:0 => i64:0,\n\
             _ => array::len(array::map(a, |r| array::map(r, |y| y + k))) + f(k - i64:1, a)\n\
         };\n\
         f(select x % i64:2 { i64:0 => i64:50, _ => i64:1 }, [[i64:1, i64:2], [i64:3, i64:4]])\n",
    ),
    (
        // dropped loop slots owning a recursive callee's activation trees
        "dropped-slot-trees",
        "let clk = sys::time::timer(duration:0.001s, true);\n\
         let x = i64:0;\n\
         x <- clk ~ (x + i64:1);\n\
         let rec f = |k: i64| -> i64 select k { i64:0 => i64:0, _ => k + f(k - i64:1) };\n\
         let src = select x % i64:2 { i64:0 => array::init(i64:50, |i| i), _ => [i64:1] };\n\
         array::len(array::map(src, |y| f(y % i64:20)))\n",
    ),
    (
        // slots taking the prototype's kernels, grown and shrunk
        "shared-slot-kernels",
        "let clk = sys::time::timer(duration:0.001s, true);\n\
         let x = i64:0;\n\
         x <- clk ~ (x + i64:1);\n\
         let src = select x % i64:2 { i64:0 => array::init(i64:50, |i| i), _ => [i64:1] };\n\
         array::len(array::map(src, |y| {\n\
           let rec f = |k: i64, a: i64| -> i64 select k { i64:0 => a, _ => f(k - i64:1, a + k) };\n\
           f(y % i64:20, i64:0) + count(y)\n\
         }))\n",
    ),
    (
        // whole-value binds, @ captures and a string scrutinee
        "select-whole-binds",
        "let clk = sys::time::timer(duration:0.001s, true);\n\
         let x = i64:0;\n\
         x <- clk ~ (x + i64:1);\n\
         let s = \"s[x % i64:4]\";\n\
         let a = array::init(x % i64:5, |i| i);\n\
         let v: [`B(Array<i64>), `C] = select x % i64:2 { i64:0 => `B(a), _ => `C };\n\
         let k = select s { \"s0\" => i64:1, other => str::len(other) };\n\
         let n = select a { [] => i64:0, all@ [h, ..] => h + array::len(all) };\n\
         let m = select v { all@ `B(_) => select all { `B(b) => array::len(b) }, `C => i64:0 };\n\
         k + n + m\n",
    ),
    (
        // borrowing helpers over borrowed and owned operands in a loop
        "borrowed-operand-helpers",
        "let clk = sys::time::timer(duration:0.001s, true);\n\
         let x = i64:0;\n\
         x <- clk ~ (x + i64:1);\n\
         let k = \"k[x % i64:3]\";\n\
         let names = array::init(i64:20, |i| \"k[i % i64:3]\");\n\
         let m = {\"k0\" => [i64:1, i64:2], \"k1\" => [i64:3]};\n\
         let hits = array::len(array::filter(names, |n| n == k));\n\
         let got = select m{k} { error as _ => i64:0, a => array::len(a[i64:0..]$) };\n\
         hits + got\n",
    ),
    (
        // a written test's binds read at another kind than their local's:
        // a string local as a value, a value local as a string
        // CR claude for claude: [bug/medium] The check refuses this witness. The
        // literal in `[(i64, string), (f64, i64)] as (i64:0, s)` narrows `s` to string,
        // so the `i64 as n` arm of `select s` is unreachable. The shell exits 1 at
        // once, so `leakcheck` reports the witness DIED and exits FAILURE on every run,
        // and the leak it was written for is not measured. CLAUDE.md asks for a
        // leakcheck run when an owned-local class is added. Fix the witness so the
        // literal does not narrow `s` to one member (replacing `(f64, i64)` with `(i64,
        // i64)` in `f` checks). Also have leakcheck check each witness before timing it
        // and report a refusal as REFUSED with its error. probe:
        // design/review-2026-11-16/repro/fuzz-main-aux-leak-witness-refused.gx
        // (fuzz-main-aux-04)
        "select-written-test-binds",
        "let clk = sys::time::timer(duration:0.001s, true);\n\
         let x = i64:0;\n\
         x <- clk ~ (x + i64:1);\n\
         let pad = \"pppppppppppppppppppppppppppppppppppppppppppppppppp\";\n\
         let big = \"[pad][pad][pad][pad][pad][pad][pad][pad]\";\n\
         let f = |v: [(i64, string), (f64, i64)]| select v {\n\
             [(i64, string), (f64, i64)] as (i64:0, s) => select s {\n\
                 string as t => str::len(t),\n\
                 i64 as n => n\n\
             },\n\
             _ => i64:0\n\
         };\n\
         let g = |w: [Array<string>, i64]| select w {\n\
             Array<[string, null]> as [s, ..] => str::len(s),\n\
             _ => i64:0\n\
         };\n\
         f((i64:0, \"[big][x]\")) + g([\"[big][x]\"])\n",
    ),
    (
        // slots whose callback call feeds an argument, grown and shrunk
        "fed-arg-slots",
        "let clk = sys::time::timer(duration:0.001s, true);\n\
         let x = i64:0;\n\
         x <- clk ~ (x + i64:1);\n\
         let len = select x % i64:2 { i64:0 => i64:50, _ => i64:0 };\n\
         let g = |v: i64| v * i64:2 + i64:1;\n\
         array::len(array::map(array::init(len, |i| i), |y| g(y ~ y)))\n",
    ),
    (
        // hot-reloading dynamic module with private abstract types, core impls,
        // sig-declared impl, saved function retired each reload, and deleted slots
        "dyn-reload-retire",
        "let clk = sys::time::timer(duration:0.005s, true);\n\
         let x = i64:0;\n\
         x <- clk ~ (x + i64:1);\n\
         trait Sh { val sh: fn(self) -> i64 };\n\
         let app = |v: Sh| Sh::sh(v);\n\
         let srcs = [\n\
           r#\"type C = Abstract<i64>; impl Eq for C { let eq = |a, b| a.0 == b.0 }; \
              impl Display for C { let fmt = |c| \"A:[c.0]\" }; \
              impl Sh for i64 { let sh = |n: i64| n + i64:1 }; \
              let f = |n: i64| select C(n) == C(n) { true => str::len(\"[C(n)]\"), false => i64:0 }\"#,\n\
           r#\"type C = Abstract<string>; impl Eq for C { let eq = |a, b| false }; \
              impl Sh for i64 { let sh = |n: i64| n * i64:2 }; \
              let f = |n: i64| select C(\"a\") == C(\"a\") { true => i64:0, false => n + i64:1 }\"#\n\
         ];\n\
         let st = mod d dynamic {\n\
           sig { use core; use str; use super::Sh; impl Sh for i64; val f: fn(n: i64) -> i64 };\n\
           source srcs[x % i64:2]$\n\
         };\n\
         let saved: fn(n: i64) -> i64 = never();\n\
         saved <- d::f;\n\
         let w = saved(i64:5);\n\
         let xs = select x % i64:2 { i64:0 => [i64:0], _ => [] };\n\
         let slots = array::map(xs, |i| {\n\
           let oi = once(i);\n\
           let s = mod sd dynamic { sig { use core; val g: fn(n: i64) -> i64 }; source oi ~ \"let g = |n: i64| n + i64:1\" };\n\
           sd::g\n\
         });\n\
         d::f(x) + app(i64:3) + array::len(slots)\n",
    ),
];
