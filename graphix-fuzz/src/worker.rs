use crate::{
    Mode, OrderResult, Suspect, corpus, mutate,
    oracle::{Pair, Run, check_deadline, slow_budget},
    orders::{
        Finding, PANIC_SITE, SOURCE_KINDS, SOURCES, SourceKind, WorkOrder, batch_size,
        crash_claim, crash_class, run_order_child,
    },
    outcome::{
        Outcome, Route, Strength, environmental_hang, oracle_tier, session_routes,
    },
    regress::{Corpus, FuzzStats, collapse_numbers},
    subject::run_program_routed,
    tm::{Flip, confirmed_flips, tm_flips, typemorph_child},
};
use ahash::AHashMap;
use std::{collections::VecDeque, future, time::Duration};

/// Source-A campaign: mutate corpus seeds and run each mutant through the
/// oracle, recording new divergences into `corpus` as they're found.
/// Deterministic in `seed`. `iters = None` runs forever.
pub async fn fuzz(
    iters: Option<usize>,
    seed: u64,
    timeout: Duration,
    corpus: &std::sync::Arc<Corpus>,
) -> FuzzStats {
    one_source(SourceKind::Fuzz, iters, seed, timeout, corpus).await
}

/// A campaign of one source through [`run_aggregator`].
async fn one_source(
    kind: SourceKind,
    iters: Option<usize>,
    seed: u64,
    timeout: Duration,
    corpus: &std::sync::Arc<Corpus>,
) -> FuzzStats {
    let weights = SOURCE_KINDS.map(|k| if k == kind { 1.0 } else { 0.0 });
    let mut stats = run_aggregator(corpus, seed, iters, timeout, weights).await;
    let i = SOURCE_KINDS.iter().position(|k| *k == kind).expect("a source kind");
    stats.swap_remove(i).1
}

/// Run `job(i)` for every `i` in `0..count`, at most `par` at a time,
/// and hand each result to `on_result` as it lands. A job that panicked
/// arrives as `Err` with the panic.
pub async fn windowed<T, Fut>(
    count: usize,
    par: usize,
    mut job: impl FnMut(usize) -> Fut,
    mut on_result: impl FnMut(usize, Result<T, String>),
) where
    T: Send + 'static,
    Fut: future::Future<Output = T> + Send + 'static,
{
    let mut set = tokio::task::JoinSet::new();
    let mut index: AHashMap<tokio::task::Id, usize> = AHashMap::new();
    let mut next = 0usize;
    loop {
        while next < count && set.len() < par.max(1) {
            index.insert(set.spawn(job(next)).id(), next);
            next += 1;
        }
        let (id, r) = match set.join_next_with_id().await {
            None => break,
            Some(Ok((id, v))) => (id, Ok(v)),
            Some(Err(e)) => (e.id(), Err(e.to_string())),
        };
        on_result(index.remove(&id).expect("a spawned job's id"), r);
    }
}

/// Per-worker peak memory allowance for default pool sizing (~375 MB
/// average, ~575 MB peak in fleet runs).
const WORKER_MEM_BYTES: u64 = 575 << 20;

pub(crate) fn default_parallelism(ncpus: usize, mem_bytes: Option<u64>) -> usize {
    let by_cpu = ncpus.saturating_mul(8);
    let by_mem = (mem_bytes.unwrap_or(16 << 30) / WORKER_MEM_BYTES) as usize;
    by_cpu.min(by_mem).max(2)
}

/// How many checks to keep in flight. The oracle is mostly wait
/// (runtime spin-up, quiescence), so the cores are oversubscribed 8x,
/// bounded by memory against [`WORKER_MEM_BYTES`] per worker.
pub(crate) fn parallelism() -> usize {
    // `GRAPHIX_FUZZ_PAR` sets the checks in flight, so concurrent
    // campaigns can share a box
    if let Some(n) = std::env::var("GRAPHIX_FUZZ_PAR")
        .ok()
        .and_then(|s| s.parse::<usize>().ok())
        .filter(|n| *n > 0)
    {
        return n;
    }
    let ncpus = std::thread::available_parallelism().map(|n| n.get()).unwrap_or(2);
    default_parallelism(ncpus, total_memory_bytes())
}

/// Physical memory, best effort. `None` on an unreadable platform —
/// callers fall back conservatively.
fn total_memory_bytes() -> Option<u64> {
    #[cfg(target_os = "linux")]
    {
        let s = std::fs::read_to_string("/proc/meminfo").ok()?;
        let kb = s
            .lines()
            .find(|l| l.starts_with("MemTotal:"))?
            .split_whitespace()
            .nth(1)?
            .parse::<u64>()
            .ok()?;
        Some(kb * 1024)
    }
    #[cfg(target_os = "macos")]
    {
        let out = std::process::Command::new("sysctl")
            .args(["-n", "hw.memsize"])
            .output()
            .ok()?;
        String::from_utf8(out.stdout).ok()?.trim().parse::<u64>().ok()
    }
    #[cfg(not(any(target_os = "linux", target_os = "macos")))]
    {
        None
    }
}

/// [`parallelism`] bounded by memory and cores for the in-process regress
/// gate: each slot runs several runtimes concurrently in this process and
/// runaway pins grow toward the activation/stack budget, so cap at 3 GB per
/// slot against half of RAM and a quarter of cores.
pub(crate) fn regress_parallelism() -> usize {
    let mem = total_memory_bytes().unwrap_or(16 << 30);
    let ncpus = std::thread::available_parallelism().map_or(2, |n| n.get());
    let by_mem = (((mem / 2) / (3 << 30)) as usize).max(2);
    let by_cpu = (ncpus / 4).max(2);
    parallelism().min(by_mem).min(by_cpu)
}

/// Generate valid programs from scratch (type-directed) and run each
/// through the oracle. Deterministic in `seed`.
pub async fn generate_campaign(
    iters: Option<usize>,
    seed: u64,
    timeout: Duration,
    corpus: &std::sync::Arc<Corpus>,
    reactive: bool,
) -> FuzzStats {
    let kind = if reactive { SourceKind::Reactive } else { SourceKind::Generate };
    one_source(kind, iters, seed, timeout, corpus).await
}

/// What one pool slot concluded about a program.
pub(crate) enum PoolResult {
    Agree,
    Diverge(Finding),
    /// The isolated child died (signal / abort / hang). String = wait
    /// status + stderr tail.
    Crash(String),
    /// A runtime inside the child failed to start because the OS refused a
    /// thread or memory.
    Harness(String),
}

/// Path used to re-exec ourselves for child processes. On Linux
/// /proc/self/exe resolves to the running binary even after the file on
/// disk is replaced mid-campaign; `current_exe()` returns a "(deleted)"
/// path then and every spawn ENOENTs.
fn child_exe() -> std::path::PathBuf {
    #[cfg(target_os = "linux")]
    return std::path::PathBuf::from("/proc/self/exe");
    #[cfg(not(target_os = "linux"))]
    return std::env::current_exe().expect("current_exe");
}

/// Compile threads and evaluation workers per runtime: both campaign
/// children and in-process gates run many runtimes concurrently, so two
/// workers keep forks concurrent without oversubscribing cores or stacks.
const CHILD_EVAL_THREADS: usize = 2;

/// glibc arena cap for campaign children and in-process gates: glibc
/// reserves 64 MB per arena and retains dirty arenas across ephemeral
/// runtime threads.
const MALLOC_ARENA_CAP: i32 = 8;

/// Spawn a harness child. A spawn failure (fd or process exhaustion)
/// is a broken harness, not a program's doing: recording it would flood
/// the corpus at instant-fail speed, so the campaign dies.
fn spawn_child(cmd: &mut tokio::process::Command) -> tokio::process::Child {
    cmd.spawn().unwrap_or_else(|e| {
        eprintln!("FATAL fuzz harness: child spawn failed: {e}");
        std::process::exit(2)
    })
}

/// What a harness child left behind.
pub(crate) struct ChildRun {
    /// `None` when it outlived its deadline (and was killed) or was lost.
    pub(crate) status: Option<std::process::ExitStatus>,
    stderr: String,
    /// Its verdict file, if it wrote one.
    pub(crate) verdict: Option<String>,
    pub(crate) cpu: Duration,
}

/// How long a harness child may run.
pub(crate) enum Deadline {
    Fixed(Duration),
    /// As long as its verdict file keeps growing within the window.
    Stall(Duration),
}

pub(crate) const LOG_MARKERS_CAP: usize = 64 * 1024;
pub(crate) const LOG_HEAD_CAP: usize = 64 * 1024;
pub(crate) const LOG_TAIL_CAP: usize = 64 * 1024;
const LOG_MAX_LINE_BYTES: usize = 16 * 1024;
const CLIF_STDERR_CAP: usize = 16 * 1024 * 1024;
pub(crate) const RING_PROG_BYTES_CAP: usize = 64 * 1024;

#[derive(Clone, Copy)]
pub(crate) enum StderrCapture {
    None,
    /// Keep `RUN ` / `DONE ` markers plus bounded head and tail of other lines,
    /// draining the rest to EOF so a noisy child never blocks or bloats the parent.
    Log,
    /// Keep up to `CLIF_STDERR_CAP` bytes (CLIF dump for `detcheck-one`),
    /// draining any overflow to EOF.
    Clif,
}

#[derive(Default)]
pub(crate) struct BoundedLogStderr {
    markers: Vec<u8>,
    head: Vec<u8>,
    head_full: bool,
    tail: VecDeque<Vec<u8>>,
    tail_bytes: usize,
    line: Vec<u8>,
    mid_line: bool,
}

impl BoundedLogStderr {
    pub(crate) fn push_bytes(&mut self, mut bytes: &[u8]) {
        while !bytes.is_empty() {
            if let Some(nl) = bytes.iter().position(|&b| b == b'\n') {
                self.append_part(&bytes[..nl]);
                self.flush_line(true);
                bytes = &bytes[nl + 1..];
            } else {
                self.append_part(bytes);
                break;
            }
        }
    }

    fn append_part(&mut self, mut part: &[u8]) {
        while !part.is_empty() {
            let room = LOG_MAX_LINE_BYTES.saturating_sub(self.line.len());
            if room == 0 {
                self.flush_line(false);
                continue;
            }
            let take = part.len().min(room);
            self.line.extend_from_slice(&part[..take]);
            part = &part[take..];
        }
    }

    fn flush_line(&mut self, newline: bool) {
        if newline && self.line.ends_with(b"\r") {
            self.line.pop();
        }
        let is_marker = !self.mid_line
            && (self.line.starts_with(b"RUN ") || self.line.starts_with(b"DONE "));
        if is_marker {
            if self.markers.len() + self.line.len() + 1 <= LOG_MARKERS_CAP {
                self.markers.extend_from_slice(&self.line);
                self.markers.push(b'\n');
            }
        } else if !self.head_full && self.head.len() + self.line.len() + 1 <= LOG_HEAD_CAP
        {
            self.head.extend_from_slice(&self.line);
            self.head.push(b'\n');
        } else {
            self.head_full = true;
            let need = self.line.len() + 1;
            while self.tail_bytes + need > LOG_TAIL_CAP {
                let Some(old) = self.tail.pop_front() else { break };
                self.tail_bytes -= old.len() + 1;
            }
            if self.tail_bytes + need <= LOG_TAIL_CAP {
                self.tail_bytes += need;
                self.tail.push_back(std::mem::take(&mut self.line));
            }
        }
        self.line.clear();
        self.mid_line = !newline;
    }

    pub(crate) fn finish(mut self) -> String {
        if !self.line.is_empty() {
            self.flush_line(true);
        }
        let mut out =
            Vec::with_capacity(self.markers.len() + self.head.len() + self.tail_bytes);
        out.extend_from_slice(&self.markers);
        out.extend_from_slice(&self.head);
        for l in self.tail {
            out.extend_from_slice(&l);
            out.push(b'\n');
        }
        String::from_utf8_lossy(&out).into_owned()
    }
}

async fn read_bounded_stderr(
    mut e: tokio::process::ChildStderr,
    mode: StderrCapture,
) -> String {
    use tokio::io::AsyncReadExt;
    let mut chunk = [0u8; 8192];
    match mode {
        StderrCapture::None => String::new(),
        StderrCapture::Log => {
            let mut acc = BoundedLogStderr::default();
            while let Ok(n) = e.read(&mut chunk).await {
                if n == 0 {
                    break;
                }
                acc.push_bytes(&chunk[..n]);
            }
            acc.finish()
        }
        StderrCapture::Clif => {
            let mut out = Vec::new();
            while let Ok(n) = e.read(&mut chunk).await {
                if n == 0 {
                    break;
                }
                let room = CLIF_STDERR_CAP.saturating_sub(out.len());
                if room > 0 {
                    out.extend_from_slice(&chunk[..n.min(room)]);
                }
            }
            String::from_utf8_lossy(&out).into_owned()
        }
    }
}

/// Run `graphix-fuzz <sub> <verdict file> <args>` in a sandbox of its own
/// with `input` on its stdin. The verdict comes back in the file, never
/// the exit status, which a subject can set (`sys::exit`).
pub(crate) async fn run_child(
    sub: &str,
    args: &[&str],
    env: &[(&str, &str)],
    input: &str,
    stderr: StderrCapture,
    deadline: Deadline,
) -> ChildRun {
    run_child_exe(&child_exe(), sub, args, env, input, stderr, deadline).await
}

/// [`run_child`] against an explicit `graphix-fuzz` binary path.
async fn run_child_exe(
    exe: &std::path::Path,
    sub: &str,
    args: &[&str],
    env: &[(&str, &str)],
    input: &str,
    stderr: StderrCapture,
    deadline: Deadline,
) -> ChildRun {
    use std::process::Stdio;
    use tokio::io::AsyncWriteExt;
    let mut cmd = child_command_for(exe);
    let sandbox = sandbox(&mut cmd);
    let verdict = sandbox.path().join("verdict");
    let piped = !matches!(stderr, StderrCapture::None);
    cmd.arg(sub)
        .arg(&verdict)
        .args(args)
        .envs(env.iter().copied())
        .stdin(Stdio::piped())
        .stdout(Stdio::null())
        .stderr(if piped { Stdio::piped() } else { Stdio::null() })
        .kill_on_drop(true);
    let mut child = spawn_child(&mut cmd);
    if let Some(mut stdin) = child.stdin.take() {
        // a write error means the child died instantly; the wait sees it
        let _ = stdin.write_all(input.as_bytes()).await;
    }
    let reader =
        child.stderr.take().map(|e| tokio::spawn(read_bounded_stderr(e, stderr)));
    let status = match deadline {
        Deadline::Fixed(d) => match tokio::time::timeout(d, child.wait()).await {
            Ok(r) => r.ok(),
            Err(_) => {
                let _ = child.kill().await;
                None
            }
        },
        Deadline::Stall(window) => {
            let mut last = 0u64;
            loop {
                tokio::select! {
                    r = child.wait() => break r.ok(),
                    _ = tokio::time::sleep(window) => {
                        let len = std::fs::metadata(&verdict).map(|m| m.len()).unwrap_or(0);
                        if len == last {
                            let _ = child.kill().await;
                            break None;
                        }
                        last = len;
                    }
                }
            }
        }
    };
    // a grandchild may hold the pipe open past the child's exit
    let stderr = match reader {
        Some(mut r) => match tokio::time::timeout(Duration::from_secs(2), &mut r).await {
            Ok(Ok(s)) => s,
            _ => {
                r.abort();
                String::new()
            }
        },
        None => String::new(),
    };
    ChildRun {
        status,
        stderr,
        verdict: std::fs::read_to_string(&verdict).ok(),
        cpu: child_cpu(sandbox.path()),
    }
}

#[cfg(test)]
pub(crate) fn child_command() -> tokio::process::Command {
    child_command_for(&child_exe())
}

fn child_command_for(exe: &std::path::Path) -> tokio::process::Command {
    let mut cmd = tokio::process::Command::new(exe);
    // a select no arm matches is a hole in the check: a crash, a finding
    cmd.env("GRAPHIX_ABORT_ON_NO_MATCH", "1");
    if std::env::var_os("GRAPHIX_QUIET").is_none() {
        cmd.env("GRAPHIX_QUIET", "audit");
    }
    if std::env::var_os("GRAPHIX_EVAL_THREADS").is_none() {
        cmd.env("GRAPHIX_EVAL_THREADS", CHILD_EVAL_THREADS.to_string());
    }
    if let Some(o) = std::env::var_os("GRAPHIX_FUZZ_CHILD_ASAN_OPTIONS") {
        cmd.env("ASAN_OPTIONS", o);
    }
    if std::env::var_os("MALLOC_ARENA_MAX").is_none() {
        cmd.env("MALLOC_ARENA_MAX", MALLOC_ARENA_CAP.to_string());
    }
    cmd
}

/// CPU (user + system) this process has burned so far: the soak
/// scheduler's currency. A slot is not a core, and the CPU a slot draws
/// differs per source, so CPU shares are allocated on measured burn.
pub fn self_cpu() -> Duration {
    #[cfg(unix)]
    {
        // SAFETY: zeroed is a valid rusage; getrusage cannot fail for RUSAGE_SELF.
        let mut ru: libc::rusage = unsafe { std::mem::zeroed() };
        if unsafe { libc::getrusage(libc::RUSAGE_SELF, &mut ru) } != 0 {
            return Duration::ZERO;
        }
        let tv = |t: libc::timeval| {
            Duration::new(
                t.tv_sec.max(0) as u64,
                (t.tv_usec.max(0) as u32).min(999_999) * 1000,
            )
        };
        tv(ru.ru_utime) + tv(ru.ru_stime)
    }
    #[cfg(windows)]
    {
        use windows_sys::Win32::{
            Foundation::FILETIME,
            System::Threading::{GetCurrentProcess, GetProcessTimes},
        };
        let zero = FILETIME { dwLowDateTime: 0, dwHighDateTime: 0 };
        let (mut created, mut exited, mut kernel, mut user) = (zero, zero, zero, zero);
        // SAFETY: GetProcessTimes writes into the four FILETIME out-pointers.
        let ok = unsafe {
            GetProcessTimes(
                GetCurrentProcess(),
                &raw mut created,
                &raw mut exited,
                &raw mut kernel,
                &raw mut user,
            )
        };
        if ok == 0 {
            return Duration::ZERO;
        }
        let ft = |t: FILETIME| {
            let ticks = (u64::from(t.dwHighDateTime) << 32) | u64::from(t.dwLowDateTime);
            Duration::new(ticks / 10_000_000, ((ticks % 10_000_000) * 100) as u32)
        };
        ft(user) + ft(kernel)
    }
    #[cfg(not(any(unix, windows)))]
    {
        Duration::ZERO
    }
}

/// The file a worker child drops its own [`self_cpu`] in, beside its
/// verdict file. Tokio reaps asynchronously and `RUSAGE_CHILDREN` is
/// process-wide, so neither attributes CPU to a source.
pub(crate) const CPU_REPORT: &str = "cpu-usage";

/// Called by every worker child arm on its way out, with the verdict
/// file the parent named.
pub fn report_self_cpu(verdict: &std::path::Path) {
    let report = verdict.with_file_name(CPU_REPORT);
    let _ = std::fs::write(report, self_cpu().as_micros().to_string());
}

/// Read back what a child reported. Absent reads as zero, which the
/// scheduler self-corrects on the next completion.
pub(crate) fn child_cpu(sandbox: &std::path::Path) -> Duration {
    std::fs::read_to_string(sandbox.join(CPU_REPORT))
        .ok()
        .and_then(|s| s.trim().parse::<u64>().ok())
        .map(Duration::from_micros)
        .unwrap_or_default()
}

/// A child's address-space cap (`GRAPHIX_FUZZ_MEM_LIMIT`, 0 = none).
fn mem_limit() -> u64 {
    std::env::var("GRAPHIX_FUZZ_MEM_LIMIT")
        .ok()
        .and_then(|s| s.parse().ok())
        .unwrap_or(8 << 30)
}

/// What a darwin child prints before it ends itself past the cap
/// ([`watch_resident`]).
const RESIDENT_DEATH: &str = "memory limit: ";

/// What a child the memory cap ends prints where no allocation failed: the
/// cap refused a new thread's stack (glibc) or its signal stack (std), or
/// a darwin child passed its resident cap.
const ADDRESS_SPACE_DEATHS: [&str; 3] = [
    "mmap failed to allocate stack",
    "failed to allocate an alternative stack",
    RESIDENT_DEATH,
];

/// The sizes of the allocations a line reports failed. Threads failing
/// at once share a line (`memory allocation of memory allocation of 80
/// bytes failed`), so each size is the number just before its own
/// ` bytes failed`.
pub(crate) fn failed_requests(l: &str) -> impl Iterator<Item = u64> + '_ {
    l.match_indices(" bytes failed").filter_map(|(at, _)| {
        l[..at].rsplit_once("memory allocation of ")?.1.parse().ok()
    })
}

/// How the memory cap ended a child, by what it printed: `None` when it
/// did not, else whether a failed request was no smaller than `cap`, which
/// is a corrupt length (a runaway fails on a request below it).
pub(crate) fn cap_death(stderr: &str, cap: u64) -> Option<bool> {
    let (mut died, mut over) = (false, false);
    for l in stderr.lines() {
        for n in failed_requests(l) {
            died = true;
            over |= cap > 0 && n >= cap;
        }
        died |= ADDRESS_SPACE_DEATHS.iter().any(|d| l.contains(d));
    }
    died.then_some(over)
}

/// Cap this process like the children, unless the environment says
/// otherwise, so in-process runs contain runaway recursions, evaluation
/// thread pools, and glibc arena retention.
pub fn set_budgets() {
    if std::env::var_os("GRAPHIX_STACK_BUDGET").is_none() {
        graphix_compiler::set_stack_budget(1 << 30);
    }
    if std::env::var_os("GRAPHIX_ACTIVATION_BUDGET").is_none() {
        graphix_compiler::set_activation_budget(ACTIVATION_BUDGET);
    }
    if std::env::var_os("GRAPHIX_EVAL_THREADS").is_none() {
        graphix_compiler::set_eval_threads(CHILD_EVAL_THREADS);
    }
    #[cfg(all(target_os = "linux", target_env = "gnu"))]
    if std::env::var_os("MALLOC_ARENA_MAX").is_none() {
        // SAFETY: `mallopt` configures glibc's maximum arena count.
        unsafe {
            libc::mallopt(libc::M_ARENA_MAX, MALLOC_ARENA_CAP);
        }
    }
}

/// Disable core dumps for this process and its children while keeping
/// `/proc/<pid>/exe` readable to `soak.sh`.
pub fn disable_core_dumps() {
    #[cfg(unix)]
    {
        let rl = libc::rlimit { rlim_cur: 0, rlim_max: 0 };
        // SAFETY: `setrlimit` reads the `rlimit` struct it is passed.
        unsafe { libc::setrlimit(libc::RLIMIT_CORE, &rl) };
    }
}

/// The child's own address-space limit, applied by the child itself
/// rather than through a `pre_exec` hook so the parent keeps
/// posix_spawn's vfork fast path. Called once at startup by every
/// process the harness spawns; a no-op when `GRAPHIX_FUZZ_MEM_LIMIT` is 0.
pub fn apply_mem_limit() {
    #[cfg(unix)]
    {
        // Children only: the driver's address space is far larger than
        // any child's, so the child's ceiling would kill it outright.
        if std::env::var_os("GRAPHIX_FUZZ_SANDBOXED").is_none() {
            return;
        }
        #[cfg(target_os = "linux")]
        {
            // Prefer OOM-killing a runaway child over the parent soak driver.
            let _ = std::fs::write("/proc/self/oom_score_adj", "500");
        }
        let limit = mem_limit();
        if limit > 0 {
            #[cfg(target_os = "macos")]
            watch_resident(limit);
            #[cfg(not(target_os = "macos"))]
            {
                let rl = libc::rlimit { rlim_cur: limit, rlim_max: limit };
                // best effort: a hard limit already below `limit` makes
                // this EPERM, and the subject timeout is the real guard
                unsafe { libc::setrlimit(libc::RLIMIT_AS, &rl) };
            }
        }
    }
}

/// macOS enforces no address-space limit (`RLIMIT_AS` aliases the
/// unenforced `RLIMIT_RSS`), so a darwin child watches its own resident
/// size and aborts past `limit`, as an allocation past the cap aborts
/// elsewhere.
#[cfg(target_os = "macos")]
#[allow(deprecated)]
fn watch_resident(limit: u64) {
    std::thread::spawn(move || {
        loop {
            std::thread::sleep(Duration::from_millis(100));
            // SAFETY: zeroed is a valid mach_task_basic_info, and task_info
            // writes at most `count` words into it.
            let mut info: libc::mach_task_basic_info = unsafe { std::mem::zeroed() };
            let mut count = libc::MACH_TASK_BASIC_INFO_COUNT;
            let r = unsafe {
                libc::task_info(
                    libc::mach_task_self(),
                    libc::MACH_TASK_BASIC_INFO,
                    &mut info as *mut libc::mach_task_basic_info as libc::task_info_t,
                    &mut count,
                )
            };
            let resident = info.resident_size;
            if r == libc::KERN_SUCCESS && resident > limit {
                eprintln!(
                    "{RESIDENT_DEATH}{resident} bytes resident, past the {limit}-byte cap"
                );
                std::process::abort();
            }
        }
    });
}

/// The stack budget aborts a runaway recursion (a Timeout, like the
/// deadline) before a box of workers runs out of memory; the address
/// space limit is applied by the child itself ([`apply_mem_limit`]).
fn child_resource_env(cmd: &mut tokio::process::Command) {
    cmd.env("GRAPHIX_FUZZ_SANDBOXED", "1");
    if std::env::var_os("GRAPHIX_STACK_BUDGET").is_none() {
        cmd.env("GRAPHIX_STACK_BUDGET", (1u64 << 30).to_string());
    }
    if std::env::var_os("GRAPHIX_ACTIVATION_BUDGET").is_none() {
        cmd.env("GRAPHIX_ACTIVATION_BUDGET", ACTIVATION_BUDGET.to_string());
    }
}

/// The live activations a fuzzed program may hold: a node-walked
/// activation holds about 20 KB of heap, so this bounds a runaway
/// recursion's near 1 GB, and it trips well before the 1 GiB stack budget
/// would (a recursion's frames reach that between 100k and 300k), so
/// containment follows the program, never the thread or the fork.
pub const ACTIVATION_BUDGET: u64 = 50_000;

/// Give a worker child a parent-owned sandbox (generated programs write
/// files at arbitrary relative paths, and the worker arms exit via
/// `process::exit`, so a child-owned tempdir would leak). The child runs
/// in its `work` directory, so the files the parent reads back (the
/// verdict, the CPU report) sit one level up, where no relative path a
/// subject writes lands. The guard removes the dir on drop; declare it
/// before the child handle so `kill_on_drop` reaps the child first. A
/// tempdir failure is a broken harness and exits the process.
pub(crate) fn sandbox(cmd: &mut tokio::process::Command) -> tempfile::TempDir {
    let made = tempfile::tempdir().and_then(|d| {
        let work = d.path().join("work");
        std::fs::create_dir(&work)?;
        cmd.current_dir(work);
        Ok(d)
    });
    match made {
        Ok(d) => {
            child_resource_env(cmd);
            d
        }
        Err(e) => {
            eprintln!("FATAL fuzz harness: sandbox tempdir failed: {e}");
            std::process::exit(2)
        }
    }
}

/// The per-subject determinism check, the `selfcheck-one` child body:
/// each mode run twice concurrently at the program's oracle tier, with
/// a sequential confirm-retry at 4x before flagging. Returns the modes
/// that stayed flaky.
pub async fn selfcheck_one(prog: &str, timeout: Duration) -> Vec<&'static str> {
    let tier = oracle_tier(prog);
    let mut bad = Vec::new();
    for (&(mode, labels), &route) in SELFCHECK_ENGINES
        .iter()
        .flat_map(|e| session_routes(prog).iter().map(move |r| (e, r)))
    {
        // the strength an engine pair on this route compares at, and the
        // engine's label there
        let (pair, label) = match route {
            Route::InLanguage => (Pair::Engine, labels[0]),
            Route::Dispatch => (Pair::EngineDispatch, labels[1]),
            Route::DispatchRecycle => (Pair::CallableReuse(mode), labels[1]),
        };
        let strength = Strength::of(pair, tier);
        let (a, b) = tokio::join!(
            run_program_routed(prog, mode, route, timeout),
            run_program_routed(prog, mode, route, timeout),
        );
        if a.agrees_at(&b, strength) {
            continue;
        }
        // Two runs that finished and differ prove nondeterminism. A Timeout
        // or a RuntimeErr may be the budget under load: confirm at 4x.
        let budget_bound =
            |o: &Outcome| matches!(o, Outcome::Timeout(_) | Outcome::RuntimeErr(_));
        if budget_bound(&a) || budget_bound(&b) {
            let big = timeout * 4;
            let a2 = run_program_routed(prog, mode, route, big).await;
            let b2 = run_program_routed(prog, mode, route, big).await;
            if a2.agrees_at(&b2, strength) {
                continue;
            }
            if matches!(a2, Outcome::Timeout(_)) || matches!(b2, Outcome::Timeout(_)) {
                // inconclusive at this budget, not flaky
                bad.push("inconclusive");
                continue;
            }
        }
        bad.push(label);
    }
    bad
}

/// The engines a selfcheck child runs, each with its label on the
/// in-language route and on the dispatch route.
const SELFCHECK_ENGINES: [(Mode, [&str; 2]); 2] =
    [(Mode::Interp, ["interp", "interp-dispatch"]), (Mode::Jit, ["jit", "jit-dispatch"])];

/// What a selfcheck child reports, one per line of its verdict file.
pub(crate) fn selfcheck_label(line: &str) -> Option<&'static str> {
    SELFCHECK_ENGINES
        .iter()
        .flat_map(|(_, labels)| labels)
        .chain(&["inconclusive"])
        .find(|l| **l == line)
        .copied()
}

/// Run one selfcheck subject in a child process. Isolation is for
/// memory as much as crash containment: every in-process `run_program`
/// keeps its context's JIT pages, so the child pays the leak and exits.
pub(crate) async fn selfcheck_isolated(
    prog: &str,
    timeout: Duration,
) -> Vec<&'static str> {
    // each engine on each route: a concurrent pair, then two confirms at
    // 4x, in sequence
    let combos = 2 * session_routes(prog).len() as u32;
    let deadline = Deadline::Fixed(timeout * 9 * combos + Duration::from_secs(30));
    // a dead or wedged child left no verdict: nondeterminism by definition
    match run_child("selfcheck-one", &[], &[], prog, StderrCapture::None, deadline)
        .await
        .verdict
    {
        Some(v) => v.lines().map(|l| selfcheck_label(l).unwrap_or("crash")).collect(),
        None => vec!["crash"],
    }
}

/// Normalize a CLIF dump for structural comparison across processes:
/// drop log lines, blind pointer-magnitude constants (ASLR), and
/// canonicalize per-process counters (ExprIds, FuncIds, wrapper and
/// lambda ids, abstract and tvar ids) to first-seen order. What remains
/// is the structural shape.
pub fn normalize_clif(s: &str) -> String {
    let mut ids: AHashMap<String, usize> = AHashMap::new();
    let mut out = String::with_capacity(s.len());
    for line in s.lines() {
        // env_logger lines
        if line.starts_with('[') {
            continue;
        }
        let line = &{
            let mut r = String::with_capacity(line.len());
            let mut rest = line;
            'outer: loop {
                let mut best: Option<(usize, &str)> = None;
                for pat in ["ExprId(", "u0:", "kir_", "lambda#", "<abstract#", "'_"] {
                    if let Some(pos) = rest.find(pat) {
                        if best.map_or(true, |(b, _)| pos < b) {
                            best = Some((pos, pat));
                        }
                    }
                }
                let Some((pos, pat)) = best else {
                    r.push_str(rest);
                    break 'outer;
                };
                let (pre, tail) = rest.split_at(pos + pat.len());
                r.push_str(pre);
                let end = tail
                    .char_indices()
                    .find(|(_, c)| !c.is_ascii_digit())
                    .map(|(i, _)| i)
                    .unwrap_or(tail.len());
                if end == 0 {
                    // pattern not followed by digits
                    rest = tail;
                    continue;
                }
                let key = format!("{pat}{}", &tail[..end]);
                let next = ids.len();
                let k = *ids.entry(key).or_insert(next);
                r.push_str(&format!("#{k}"));
                rest = &tail[end..];
            }
            r
        };
        let mut chars = line.char_indices().peekable();
        while let Some((i, c)) = chars.next() {
            if c == '0' && matches!(chars.peek(), Some((_, 'x'))) {
                chars.next();
                let mut n = 0;
                while let Some(&(_, h)) = chars.peek() {
                    if h.is_ascii_hexdigit() || h == '_' {
                        chars.next();
                        n += 1;
                    } else {
                        break;
                    }
                }
                if n >= 8 {
                    out.push_str("PTR");
                } else {
                    let end = chars.peek().map(|&(j, _)| j).unwrap_or(line.len());
                    out.push_str(&line[i..end]);
                }
            } else if c.is_ascii_digit() {
                let mut n = 1;
                while let Some(&(_, d)) = chars.peek() {
                    if d.is_ascii_digit() {
                        chars.next();
                        n += 1;
                    } else {
                        break;
                    }
                }
                if n >= 9 {
                    out.push_str("BIGNUM");
                } else {
                    let end = chars.peek().map(|&(j, _)| j).unwrap_or(line.len());
                    out.push_str(&line[i..end]);
                }
            } else {
                out.push(c);
            }
        }
        out.push('\n');
    }
    out
}

/// The first line where two normalized dumps disagree, for the flap
/// report.
fn first_clif_difference(a: &str, b: &str) -> String {
    for (i, (la, lb)) in a.lines().zip(b.lines()).enumerate() {
        if la != lb {
            return format!("line {}: `{la}` vs `{lb}`", i + 1);
        }
    }
    format!("length: {} vs {} lines", a.lines().count(), b.lines().count())
}

/// The determinism gate: run `prog` to quiescence in two fresh child
/// processes with GRAPHIX_DUMP_CLIF=1 — one serial (`GRAPHIX_EVAL_THREADS=1`)
/// and one parallel (`GRAPHIX_EVAL_THREADS=4`) — and compare the normalized
/// dumps and verdicts. Fusion shape must be a pure function of the program
/// Summary returned by [`detcheck_report_with_exe`]: mismatches plus the
/// thread counts and compile-fork counts reported by each child pair.
#[derive(Debug, Default)]
pub struct DetcheckReport {
    pub flaps: Vec<(String, String)>,
    pub serial_threads: Option<usize>,
    pub parallel_threads: Option<usize>,
    pub serial_compile_forks: u64,
    pub parallel_compile_forks: u64,
    pub per_program: Vec<(String, String, u64)>,
}

struct DetcheckPair {
    flap: Option<String>,
    verdict: Option<String>,
    serial_threads: Option<usize>,
    parallel_threads: Option<usize>,
    serial_compile_forks: u64,
    parallel_compile_forks: u64,
}

fn parse_detcheck_verdict(
    raw: Option<&str>,
) -> std::result::Result<(String, usize, u64), String> {
    let Some(s) = raw else {
        return Err("missing detcheck verdict".to_string());
    };
    let mut parts = s.split_whitespace();
    let verdict = parts
        .next()
        .ok_or_else(|| format!("malformed detcheck verdict: {s:?}"))?
        .to_string();
    let threads = parts
        .next()
        .and_then(|t| t.parse::<usize>().ok())
        .ok_or_else(|| format!("malformed detcheck threads: {s:?}"))?;
    let forks = parts
        .next()
        .and_then(|f| f.parse::<u64>().ok())
        .ok_or_else(|| format!("malformed detcheck compile_forks: {s:?}"))?;
    Ok((verdict, threads, forks))
}

/// Compile `prog` in two isolated `detcheck-one` children — one serial
/// (`GRAPHIX_EVAL_THREADS=1`), one parallel (`GRAPHIX_EVAL_THREADS=4`) —
/// and compare both their compile verdict and their normalized CLIF
/// text. A `timeout` verdict on either side skips the pair.
/// `Some(detail)` = flap.
pub async fn detcheck_one_pair(prog: &str, timeout: Duration) -> Option<String> {
    detcheck_one_pair_with_exe(&child_exe(), prog, timeout).await.flap
}

async fn detcheck_one_pair_with_exe(
    exe: &std::path::Path,
    prog: &str,
    timeout: Duration,
) -> DetcheckPair {
    async fn compile_child(
        exe: &std::path::Path,
        prog: &str,
        env: &[(&str, &str)],
        timeout: Duration,
    ) -> std::result::Result<(Option<String>, String), String> {
        let deadline = Deadline::Fixed(timeout * 2 + Duration::from_secs(30));
        let c = run_child_exe(
            exe,
            "detcheck-one",
            &[],
            env,
            prog,
            StderrCapture::Clif,
            deadline,
        )
        .await;
        match c.status {
            None => Err("HANG (compile)".to_string()),
            Some(_) => Ok((c.verdict, normalize_clif(&c.stderr))),
        }
    }
    let serial = [("GRAPHIX_DUMP_CLIF", "1"), ("GRAPHIX_EVAL_THREADS", "1")];
    let parallel = [("GRAPHIX_DUMP_CLIF", "1"), ("GRAPHIX_EVAL_THREADS", "4")];
    let (a, b) = tokio::join!(
        compile_child(exe, prog, &serial, timeout),
        compile_child(exe, prog, &parallel, timeout),
    );
    match (a, b) {
        (Ok((ca, da)), Ok((cb, db))) => {
            let (va, ta, fa) = match parse_detcheck_verdict(ca.as_deref()) {
                Ok(v) => v,
                Err(e) => {
                    return DetcheckPair {
                        flap: Some(format!("harness: serial {e}")),
                        verdict: None,
                        serial_threads: None,
                        parallel_threads: None,
                        serial_compile_forks: 0,
                        parallel_compile_forks: 0,
                    };
                }
            };
            let (vb, tb, fb) = match parse_detcheck_verdict(cb.as_deref()) {
                Ok(v) => v,
                Err(e) => {
                    return DetcheckPair {
                        flap: Some(format!("harness: parallel {e}")),
                        verdict: Some(va),
                        serial_threads: Some(ta),
                        parallel_threads: None,
                        serial_compile_forks: fa,
                        parallel_compile_forks: 0,
                    };
                }
            };
            let flap = if va == "timeout" || vb == "timeout" {
                None
            } else if ta == tb {
                Some(format!("detcheck children ran with equal thread count ({ta})"))
            } else if va != vb {
                Some(format!("verdicts differ: {va:?} vs {vb:?}"))
            } else if da != db {
                Some(first_clif_difference(&da, &db))
            } else {
                None
            };
            DetcheckPair {
                flap,
                verdict: Some(vb),
                serial_threads: Some(ta),
                parallel_threads: Some(tb),
                serial_compile_forks: fa,
                parallel_compile_forks: fb,
            }
        }
        (Err(e), _) | (_, Err(e)) => DetcheckPair {
            flap: Some(format!("harness: {e}")),
            verdict: None,
            serial_threads: None,
            parallel_threads: None,
            serial_compile_forks: 0,
            parallel_compile_forks: 0,
        },
    }
}

/// Run [`detcheck_one_pair`] over `programs`, `parallelism()/2` pairs
/// in flight (each pair is two children). Returns the flaps.
pub async fn detcheck(
    programs: Vec<(String, String)>,
    timeout: Duration,
) -> Vec<(String, String)> {
    detcheck_with_exe(&child_exe(), programs, timeout).await
}

/// [`detcheck`] against an explicit `graphix-fuzz` binary path (used by
/// integration tests via `CARGO_BIN_EXE_graphix-fuzz`).
pub async fn detcheck_with_exe(
    exe: &std::path::Path,
    programs: Vec<(String, String)>,
    timeout: Duration,
) -> Vec<(String, String)> {
    detcheck_report_with_exe(exe, programs, timeout).await.flaps
}

/// [`detcheck_with_exe`], also returning the thread counts and compile-fork
/// counts reported by the serial and parallel children.
pub async fn detcheck_report_with_exe(
    exe: &std::path::Path,
    programs: Vec<(String, String)>,
    timeout: Duration,
) -> DetcheckReport {
    let exe = std::sync::Arc::new(exe.to_path_buf());
    let mut report = DetcheckReport::default();
    let job = |i: usize| {
        let exe = exe.clone();
        let prog = programs[i].1.clone();
        async move { detcheck_one_pair_with_exe(&exe, &prog, timeout).await }
    };
    windowed(programs.len(), (parallelism() / 2).max(1), job, |i, r| match r {
        Ok(pair) => {
            if let Some(detail) = pair.flap {
                report.flaps.push((programs[i].0.clone(), detail));
            }
            if report.serial_threads.is_none() {
                report.serial_threads = pair.serial_threads;
            }
            if report.parallel_threads.is_none() {
                report.parallel_threads = pair.parallel_threads;
            }
            report.serial_compile_forks += pair.serial_compile_forks;
            report.parallel_compile_forks += pair.parallel_compile_forks;
            report.per_program.push((
                programs[i].0.clone(),
                pair.verdict.unwrap_or_default(),
                pair.parallel_compile_forks,
            ));
        }
        Err(e) => report.flaps.push((programs[i].0.clone(), format!("panicked: {e}"))),
    })
    .await;
    report
}

/// Run one oracle check in a child process (`graphix-fuzz check-one`). A
/// program that kills the evaluator kills only the child; the campaign
/// records a crash finding and keeps running.
pub(crate) async fn check_isolated(
    prog: &str,
    timeout: Duration,
) -> (PoolResult, Duration) {
    check_child(prog, timeout, false).await
}

/// [`check_isolated`], its runs made one at a time when `serial`.
async fn check_child(
    prog: &str,
    timeout: Duration,
    serial: bool,
) -> (PoolResult, Duration) {
    // every run in the child has its own deadline; this one catches a
    // wedged child
    let deadline = Deadline::Fixed(check_deadline(prog, timeout));
    let mut env = vec![("GRAPHIX_FUZZ_RUN_LOG", "1")];
    if serial {
        env.push(("GRAPHIX_FUZZ_SERIAL_RUNS", "1"));
        if std::env::var_os("MALLOC_ARENA_MAX").is_none() {
            env.push(("MALLOC_ARENA_MAX", "2"));
        }
    }
    let ms = timeout.as_millis().to_string();
    let c =
        run_child("check-one", &[&ms], &env, prog, StderrCapture::Log, deadline).await;
    let res = match (c.status, c.verdict) {
        (None, _) => PoolResult::Crash("HANG (outer deadline)".into()),
        (_, Some(v)) => match v.split_once('\n') {
            Some(("agree", _)) => PoolResult::Agree,
            Some(("diverge", f)) => match Finding::decode(f) {
                Some(f) => PoolResult::Diverge(f),
                None => PoolResult::Crash(format!("unreadable verdict: {v}")),
            },
            Some(("harness", e)) => PoolResult::Harness(e.trim().to_string()),
            _ => PoolResult::Crash(format!("unreadable verdict: {v}")),
        },
        (Some(status), None) => died(prog, timeout, status, &c.stderr, serial).await,
    };
    (res, c.cpu)
}

/// [`check_isolated`]'s conclusion, for a person: how a campaign reads
/// `prog`.
pub async fn check_isolated_report(prog: &str, timeout: Duration) -> String {
    match check_isolated(prog, timeout).await.0 {
        PoolResult::Agree => "AGREE".to_string(),
        PoolResult::Crash(status) => format!("CRASH — {status}"),
        PoolResult::Harness(e) => format!("HARNESS — {e}"),
        PoolResult::Diverge(f) => format!(
            "DIVERGENCE — {}\n  {}: {}\n  {}: {}",
            f.bisect, f.labels.0, f.reference, f.labels.1, f.tested
        ),
    }
}

/// Lines from `stderr` that belong to a crash itself: the panic's own lines
/// (after `panicked at`) or memory-cap / abort diagnostics. A silent signal
/// (e.g. SIGSEGV in JIT frames after oracle or failure logs) returns empty so
/// `crash_claim` keys it per program.
pub(crate) fn crash_words(stderr: &str) -> Vec<&str> {
    let lines: Vec<&str> = stderr
        .lines()
        .filter(|l| !l.starts_with("RUN ") && !l.starts_with("DONE "))
        .collect();
    if let Some(i) = lines.iter().position(|l| l.contains(PANIC_SITE)) {
        return lines[i + 1..]
            .iter()
            .copied()
            .filter(|l| !l.trim_start().starts_with("note: ") && !l.trim().is_empty())
            .take(2)
            .collect();
    }
    lines
        .into_iter()
        .filter(|l| {
            failed_requests(l).next().is_some()
                || ADDRESS_SPACE_DEATHS.iter().any(|d| l.contains(d))
                || l.contains("fatal runtime error:")
                || l.contains("has overflowed its stack")
                || l.contains("a coverage hole in the check")
                || l.contains("ERROR: AddressSanitizer")
        })
        .rev()
        .take(2)
        .collect::<Vec<_>>()
        .into_iter()
        .rev()
        .collect()
}

/// What a check child that left no verdict means.
async fn died(
    prog: &str,
    timeout: Duration,
    status: std::process::ExitStatus,
    stderr: &str,
    serial: bool,
) -> PoolResult {
    // a SIGTERM death is the campaign stop's own kill signal reaching a
    // mid-flight child, not a finding
    #[cfg(unix)]
    {
        use std::os::unix::process::ExitStatusExt;
        if status.signal() == Some(15) {
            return PoolResult::Agree;
        }
    }
    let output =
        || stderr.lines().filter(|l| !l.starts_with("RUN ") && !l.starts_with("DONE "));
    let crash = |what: &str| {
        let mut status = format!("{what}{status}");
        let site = output().find_map(|l| l.split_once(PANIC_SITE)).map(|(_, at)| at);
        if let Some(at) = site {
            status.push_str(" | ");
            status.push_str(PANIC_SITE);
            status.push_str(at.trim_end_matches(':'));
        }
        for l in crash_words(stderr) {
            status.push_str(" | ");
            status.push_str(l);
        }
        PoolResult::Crash(status)
    };
    match cap_death(stderr, mem_limit()) {
        None => return crash(""),
        Some(true) => return crash("allocation over the address-space cap: "),
        Some(false) => (),
    }
    // The address-space cap stopped a runaway: containment only when a
    // node-walk twin run-one child dies under the cap after logging its RUN
    // line. Every other cap death names the runs in flight (or re-checks
    // serially when crowded runs survived alone).
    let mut flight: Vec<Run> = Vec::new();
    let mut check_in_flight = false;
    for l in stderr.lines() {
        if l == "RUN CHECK" {
            check_in_flight = true;
        } else if l == "DONE CHECK" {
            check_in_flight = false;
        } else if let Some(r) = l.strip_prefix("RUN ").and_then(Run::parse) {
            flight.push(r);
        } else if let Some(r) = l.strip_prefix("DONE ").and_then(Run::parse)
            && let Some(i) = flight.iter().position(|x| *x == r)
        {
            flight.remove(i);
        }
    }
    let in_flight_desc = || {
        let mut parts: Vec<String> = flight.iter().map(|r| r.token()).collect();
        if check_in_flight {
            parts.push("check_only".to_string());
        }
        if parts.is_empty() { "<none logged>".to_string() } else { parts.join(", ") }
    };
    if flight.is_empty() {
        return crash(&format!("address-space cap death ({}): ", in_flight_desc()));
    }
    let crowded = flight.len() > 1 || check_in_flight;
    let mut node_walk_contained = false;
    for &r in &flight {
        if let Some(ref_run) = r.reference() {
            let tested = run_isolated(prog, r, timeout).await;
            if tested != IsolatedRun::Trace {
                let reference = run_isolated(prog, ref_run, timeout).await;
                if reference == IsolatedRun::Trace {
                    return crash(&format!(
                        "{} failed under the address-space cap beside {} tracing: ",
                        r.token(),
                        ref_run.token()
                    ));
                }
                if matches!(reference, IsolatedRun::CapDied | IsolatedRun::Contained)
                    && ref_run.mode.node_walk()
                {
                    node_walk_contained = true;
                } else if !ref_run.mode.node_walk() {
                    let nw = r.node_walk();
                    match run_isolated(prog, nw, timeout).await {
                        IsolatedRun::Trace => {
                            return crash(&format!(
                                "{} failed under the address-space cap beside {} tracing: ",
                                r.token(),
                                nw.token()
                            ));
                        }
                        IsolatedRun::CapDied | IsolatedRun::Contained => {
                            node_walk_contained = true
                        }
                        IsolatedRun::Other | IsolatedRun::Failed => (),
                    }
                }
            }
        } else if matches!(
            run_isolated(prog, r, timeout).await,
            IsolatedRun::CapDied | IsolatedRun::Contained
        ) {
            node_walk_contained = true;
        }
    }
    if node_walk_contained && !check_in_flight {
        return PoolResult::Agree;
    }
    // runs that die only together shared the cap: check again one at a
    // time, so every comparison is made and a death names its run
    if crowded && !serial {
        return Box::pin(check_child(prog, timeout, true)).await.0;
    }
    crash(&format!("address-space cap death ({}): ", in_flight_desc()))
}

/// Outcome of running one `Run` in an isolated `run-one` child.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum IsolatedRun {
    /// Produced a trace.
    Trace,
    /// Contained by a runtime budget (deadline, stack or activation cap).
    Contained,
    /// Finished with another non-trace verdict (compile error, compile timeout, etc.).
    Other,
    /// Died from the address-space cap after logging its `RUN` line.
    CapDied,
    /// Died before logging `RUN`, hung, or died for another reason.
    Failed,
}

/// Make `run` in a child (`graphix-fuzz run-one`).
async fn run_isolated(prog: &str, run: Run, timeout: Duration) -> IsolatedRun {
    let deadline = Deadline::Fixed(slow_budget(timeout) * 2 + Duration::from_secs(30));
    let (ms, token) = (timeout.as_millis().to_string(), run.token());
    let args: Vec<&str> = [ms.as_str()].into_iter().chain(token.split(' ')).collect();
    let env = [("GRAPHIX_FUZZ_RUN_LOG", "1")];
    let c = run_child("run-one", &args, &env, prog, StderrCapture::Log, deadline).await;
    match c.verdict {
        Some(v) if v.trim() == "trace" => IsolatedRun::Trace,
        Some(v) if v.trim() == "contained" => IsolatedRun::Contained,
        Some(_) => IsolatedRun::Other,
        None => {
            let started = c
                .stderr
                .lines()
                .any(|l| l.strip_prefix("RUN ").and_then(Run::parse) == Some(run));
            if started
                && c.status.is_some()
                && cap_death(&c.stderr, mem_limit()) == Some(false)
            {
                IsolatedRun::CapDied
            } else {
                IsolatedRun::Failed
            }
        }
    }
}

/// Oracle-check budget for the campaign's minimizer: a soak pays this
/// per finding, so it buys a legible reproducer, not a minimal one.
pub const CAMPAIGN_MINIMIZE_BUDGET: usize = 80;

/// Minimize a diverging program in a child process. A reduction may
/// itself be a crasher and the minimizer checks candidates in-process.
/// The child writes each verified reduction as it goes, so one that died
/// or wedged answers its last; `None` = it verified none, and the caller
/// records the unminimized mutant instead.
async fn minimize_isolated(
    prog: &str,
    key: &str,
    timeout: Duration,
) -> (Option<String>, Duration) {
    // A time cap, not a count: a killed child answers its best so far.
    // The budget's checks at twice the per-mode timeout, or the first
    // check and one candidate at this program's worst case (a one-sided
    // timeout's slow remakes, a wedged child), whichever is longer.
    let deadline = Deadline::Fixed(
        (timeout * 2 * CAMPAIGN_MINIMIZE_BUDGET as u32 + Duration::from_secs(60))
            .max(check_deadline(prog, timeout) * 2),
    );
    let c =
        run_child("minimize-one", &[key], &[], prog, StderrCapture::None, deadline).await;
    let min = c.verdict.map(|m| m.trim().to_string()).filter(|m| !m.is_empty());
    (min, c.cpu)
}

/// Environment-broken backstop for the campaign pool: when a majority
/// of a recent window of subjects produce findings, the problem is the
/// environment (ENOSPC, fd exhaustion) or a broken build, not the
/// programs. Real bug classes hit well under 0.1% of subjects.
pub(crate) struct BreakageWindow {
    window: std::collections::VecDeque<bool>,
    findings: usize,
}

impl BreakageWindow {
    pub(crate) const LEN: usize = 200;

    pub(crate) fn new() -> Self {
        BreakageWindow {
            window: std::collections::VecDeque::with_capacity(Self::LEN),
            findings: 0,
        }
    }

    /// Record one subject outcome. `true` = abort the campaign: the
    /// window is full and most of it is findings. Never trips before
    /// a full window, so short finite runs are unaffected.
    pub(crate) fn note(&mut self, finding: bool) -> bool {
        self.window.push_back(finding);
        self.findings += finding as usize;
        if self.window.len() > Self::LEN {
            self.findings -= self.window.pop_front().unwrap() as usize;
        }
        self.window.len() == Self::LEN && self.findings * 2 > Self::LEN
    }
}

/// The aggregator: issue work orders and aggregate what comes back. The
/// parent never generates, classifies or ships program text; its cost
/// is per batch (issue an order, charge its CPU) and per finding
/// (derive a divergence, admit a ring shape).
pub async fn run_aggregator(
    corpus: &std::sync::Arc<Corpus>,
    seed: u64,
    iters: Option<usize>,
    timeout: Duration,
    weights: [f64; SOURCES],
) -> Vec<(&'static str, FuzzStats, Duration)> {
    use std::sync::atomic::Ordering::Relaxed;
    use tokio::task::JoinSet;
    const KINDS: [SourceKind; SOURCES] = SOURCE_KINDS;
    // findings are confirmed in `derive` tasks, so the tally crosses tasks
    let found: std::sync::Arc<[Tally; SOURCES]> =
        std::sync::Arc::new(std::array::from_fn(|_| Tally::default()));
    /// Ring ancestors per order — a sample, not a snapshot.
    const RING_SAMPLE: usize = 16;
    const RING_CAP: usize = 256;
    // orders and derivations share the slots: each is one child at a time
    let par = parallelism();
    let bsize = batch_size().max(1);
    let mut stats: [FuzzStats; SOURCES] = std::array::from_fn(|_| FuzzStats::default());
    let mut cpu = [Duration::ZERO; SOURCES];
    let mut inflight = [0usize; SOURCES];
    let mut done = [0usize; SOURCES];
    // subjects a batch child could not resolve, re-derived one process
    // each; batching everything is only right while this stays small
    let mut suspect = [0usize; SOURCES];
    let mut to_derive: std::collections::VecDeque<(usize, Suspect)> =
        std::collections::VecDeque::new();
    let mut seed_ctr = [0u64; SOURCES];
    // the regression corpus goes through typemorph once, first
    let mut pins_next = 0usize;
    let mut launched = 0usize;
    let mut ring: std::collections::VecDeque<String> = std::collections::VecDeque::new();
    let mut ring_sigs: ahash::AHashSet<u64> = ahash::AHashSet::default();
    let mut rng = mutate::Rng::new(seed ^ 0xC0FFEE);
    let mut orders: JoinSet<(usize, usize, OrderResult)> = JoinSet::new();
    let mut derive: JoinSet<(usize, bool, Duration)> = JoinSet::new();
    let mut breakage = BreakageWindow::new();
    // a source's counter line: every 1000 subjects, and at least this often
    const LINE_EVERY: Duration = Duration::from_secs(30);
    let mut last_line = [std::time::Instant::now(); SOURCES];
    let wsum = weights.iter().map(|w| w.max(0.0)).sum::<f64>().max(f64::MIN_POSITIVE);
    let want = |launched: usize| iters.map_or(true, |n| launched < n);
    loop {
        // suspects first: a finding waiting on a slot is worth more than
        // a fresh order
        while orders.len() + derive.len() < par
            && let Some((si, suspect)) = to_derive.pop_front()
        {
            let corpus = corpus.clone();
            let found = found.clone();
            derive.spawn(async move {
                let (finding, cpu) =
                    derive_suspect(KINDS[si], &suspect, &corpus, &found[si], timeout)
                        .await;
                (si, finding, cpu)
            });
        }
        // then orders, choosing the source furthest below its target
        // share of measured CPU
        while want(launched) && orders.len() + derive.len() < par {
            let total_done: usize = done.iter().sum();
            let total_cpu: f64 = cpu.iter().map(|c| c.as_secs_f64()).sum();
            let mean = if total_done > 0 { total_cpu / total_done as f64 } else { 1.0 };
            let proj: Vec<f64> = (0..SOURCES)
                .map(|i| {
                    let m = if done[i] > 0 {
                        cpu[i].as_secs_f64() / done[i] as f64
                    } else {
                        mean
                    };
                    cpu[i].as_secs_f64() + inflight[i] as f64 * m
                })
                .collect();
            let tot: f64 = proj.iter().sum();
            let mut si = 0;
            let mut best = f64::NEG_INFINITY;
            for i in (0..SOURCES).filter(|&i| weights[i] > 0.0) {
                let target = weights[i] / wsum;
                let actual = if tot > 0.0 { proj[i] / tot } else { 0.0 };
                if target - actual > best {
                    best = target - actual;
                    si = i;
                }
            }
            let count = match iters {
                Some(n) => bsize.min(n.saturating_sub(launched)),
                None => bsize,
            };
            if count == 0 {
                break;
            }
            let breeds = matches!(KINDS[si], SourceKind::Fuzz | SourceKind::Typemorph);
            let sample: Vec<String> = if breeds && !ring.is_empty() {
                (0..RING_SAMPLE.min(ring.len()))
                    .map(|_| ring[rng.below(ring.len())].clone())
                    .collect()
            } else {
                Vec::new()
            };
            seed_ctr[si] += 1;
            let pins = match KINDS[si] {
                SourceKind::Typemorph => {
                    let start = pins_next;
                    pins_next = (start + count).min(corpus::REGRESSION_CORPUS.len());
                    start..pins_next
                }
                _ => 0..0,
            };
            let order = WorkOrder {
                kind: KINDS[si],
                // distinct per (source, order) without a shared counter
                seed: seed
                    .wrapping_mul(0xD6E8_FEB8_6659_FD93)
                    .wrapping_add((si as u64 + 1).wrapping_mul(0x9E37_79B9_7F4A_7C15))
                    .wrapping_add(seed_ctr[si]),
                count,
                ring: sample,
                pins,
            };
            launched += count;
            inflight[si] += count;
            orders.spawn(
                async move { (si, count, run_order_child(&order, timeout).await) },
            );
        }
        tokio::select! {
            biased;
            Some(res) = orders.join_next() => {
                let Ok((si, count, r)) = res else { continue };
                cpu[si] += r.cpu;
                inflight[si] -= count;
                done[si] += count;
                let judged = (r.agreed + r.suspect.len()).max(count);
                stats[si].run += judged;
                stats[si].refused += r.refused;
                for (sig, prog) in r.novel {
                    if prog.len() <= RING_PROG_BYTES_CAP && ring_sigs.insert(sig) {
                        ring.push_back(prog);
                        stats[si].novel += 1;
                        if ring.len() > RING_CAP {
                            ring.pop_front();
                        }
                    }
                }
                let ok_for_window = match KINDS[si] {
                    SourceKind::Fuzz => r.agreed.saturating_sub(r.refused),
                    _ => r.agreed,
                };
                for _ in 0..ok_for_window {
                    breakage_note(&mut breakage, false);
                }
                if stats[si].run % 1000 < judged || last_line[si].elapsed() >= LINE_EVERY {
                    last_line[si] = std::time::Instant::now();
                    stats[si].divergences = found[si].divergences.load(Relaxed);
                    stats[si].crashes = found[si].crashes.load(Relaxed);
                    let tot: f64 = cpu.iter().map(|c| c.as_secs_f64()).sum();
                    let pct = if tot > 0.0 {
                        (cpu[si].as_secs_f64() * 100.0 / tot).round() as u64
                    } else {
                        0
                    };
                    let ipct = if stats[si].run > 0 {
                        suspect[si] * 100 / stats[si].run
                    } else {
                        0
                    };
                    eprintln!(
                        "  {}…{} run, {} {}, {} crashes ({} known), {} in corpus, \
                         {} novel shapes, {}% cpu, {}% individual, {} refused",
                        KINDS[si].tag(), stats[si].run, stats[si].divergences,
                        KINDS[si].findings(), stats[si].crashes,
                        found[si].known.load(Relaxed), corpus.len(), stats[si].novel,
                        pct, ipct, stats[si].refused
                    );
                }
                suspect[si] += r.suspect.len();
                to_derive.extend(r.suspect.into_iter().map(|p| (si, p)));
            }
            Some(res) = derive.join_next() => {
                // a derivation's children are its source's CPU too
                let finding = match res {
                    Ok((si, finding, c)) => {
                        cpu[si] += c;
                        finding
                    }
                    Err(_) => true,
                };
                breakage_note(&mut breakage, finding);
            }
            else => {
                if to_derive.is_empty() {
                    break;
                }
            }
        }
    }
    for i in 0..SOURCES {
        stats[i].divergences = found[i].divergences.load(Relaxed);
        stats[i].crashes = found[i].crashes.load(Relaxed);
    }
    (0..SOURCES).map(|i| (KINDS[i].tag(), stats[i].clone(), cpu[i])).collect()
}

/// Note one subject in the breakage window; a tripped window ends the
/// campaign.
fn breakage_note(w: &mut BreakageWindow, finding: bool) {
    if w.note(finding) {
        eprintln!(
            "FATAL fuzz harness: {} of the last {} subjects were findings — the \
             environment (or the build) is broken",
            w.findings,
            BreakageWindow::LEN,
        );
        std::process::exit(2);
    }
}

/// One source's findings.
#[derive(Default)]
struct Tally {
    divergences: std::sync::atomic::AtomicUsize,
    crashes: std::sync::atomic::AtomicUsize,
    /// Divergences whose key had its minimizations: counted, not recorded.
    known: std::sync::atomic::AtomicUsize,
}

/// Derive one suspect in a fresh process and record what it is: a flip
/// for typemorph, else a crash or a divergence, minimized while its key
/// has minimizations left. Whether it is a finding, and the CPU its
/// children burned.
async fn derive_suspect(
    kind: SourceKind,
    suspect: &Suspect,
    corpus: &Corpus,
    tally: &Tally,
    timeout: Duration,
) -> (bool, Duration) {
    use std::sync::atomic::Ordering::Relaxed;
    let prog = suspect.prog();
    if let Suspect::Contaminated(report) = suspect {
        tally.divergences.fetch_add(1, Relaxed);
        let head = report.lines().next().unwrap_or("contamination");
        let key = format!("Contamination {}", collapse_numbers(head));
        if !corpus.claim(&key) {
            tally.known.fetch_add(1, Relaxed);
            return (true, Duration::ZERO);
        }
        let f = Finding {
            key,
            bisect: "cross-program contamination (a deleted program altered a later program on the same runtime)".into(),
            labels: ("fresh".into(), "reused".into()),
            reference: "agree (fresh runtime)".into(),
            tested: head.into(),
        };
        if corpus.record(&f, report, report) {
            println!("DIVERGENCE — {}", f.bisect);
            println!("    detail: {head}");
        }
        return (true, Duration::ZERO);
    }
    if kind == SourceKind::Typemorph {
        return confirm_typeflip(corpus, tally, suspect, timeout).await;
    }
    if kind == SourceKind::Repl {
        return confirm_repl(corpus, tally, suspect, timeout).await;
    }
    let (res, cpu) = check_isolated(prog, timeout).await;
    let finding = match res {
        PoolResult::Agree => false,
        PoolResult::Harness(e) => {
            eprintln!("HARNESS — {e}");
            return (true, cpu);
        }
        // a hang of a program on the clock, the network or a process is
        // the environment's
        PoolResult::Crash(status)
            if status.contains("HANG") && environmental_hang(prog) =>
        {
            println!("HANG (environment) — not recorded");
            println!("    program: {}", prog.replace('\n', "\\n"));
            false
        }
        PoolResult::Crash(status) => {
            tally.crashes.fetch_add(1, Relaxed);
            let class = crash_class(&status);
            let claim = crash_claim(&status, prog);
            if !corpus.claim(&claim) {
                tally.known.fetch_add(1, Relaxed);
                return (true, cpu);
            }
            // a hang's candidates would each wait out their deadline
            let (min, min_cpu) = if status.contains("HANG") {
                (None, Duration::ZERO)
            } else {
                minimize_isolated(prog, &class, timeout).await
            };
            if corpus.record_crash(prog, &status, &claim, min.as_deref()) {
                println!("CRASH — child {status}");
                println!(
                    "    program: {}",
                    min.as_deref().unwrap_or(prog).replace('\n', "\\n")
                );
            }
            return (true, cpu + min_cpu);
        }
        PoolResult::Diverge(f) => {
            tally.divergences.fetch_add(1, Relaxed);
            if !corpus.claim(&f.key) {
                tally.known.fetch_add(1, Relaxed);
                return (true, cpu);
            }
            let (min, min_cpu) = minimize_isolated(prog, &f.key, timeout).await;
            let min = min.unwrap_or_else(|| prog.to_string());
            if corpus.record(&f, prog, &min) {
                println!("DIVERGENCE — {}", f.bisect);
                println!("    minimized: {min}");
                let (a, b) = &f.labels;
                println!("    {a}={} {b}={}", f.reference, f.tested);
            }
            return (true, cpu + min_cpu);
        }
    };
    (finding, cpu)
}

/// Confirm a suspect multi-input REPL session in a fresh `repl-one` child and
/// record any confirmed divergence or crash in `corpus`.
async fn confirm_repl(
    corpus: &Corpus,
    tally: &Tally,
    suspect: &Suspect,
    timeout: Duration,
) -> (bool, Duration) {
    use std::sync::atomic::Ordering::Relaxed;
    let prog = suspect.prog();
    let deadline = timeout * 12 + Duration::from_secs(60);
    let ms = timeout.as_millis().to_string();
    let c = run_child(
        "repl-one",
        &[&ms],
        &[],
        prog,
        StderrCapture::None,
        Deadline::Fixed(deadline),
    )
    .await;
    let cpu = c.cpu;
    let verdict = match (c.status, c.verdict) {
        (None, _) => {
            let status = "HANG (repl child deadline)".to_string();
            tally.crashes.fetch_add(1, Relaxed);
            let claim = crash_claim(&status, prog);
            if corpus.claim(&claim) && corpus.record_crash(prog, &status, &claim, None) {
                println!("CRASH — repl child {status}");
            }
            return (true, cpu);
        }
        (Some(s), None) => {
            let status = format!("no verdict ({s})");
            tally.crashes.fetch_add(1, Relaxed);
            let claim = crash_claim(&status, prog);
            if corpus.claim(&claim) && corpus.record_crash(prog, &status, &claim, None) {
                println!("CRASH — repl child {status}");
            }
            return (true, cpu);
        }
        (_, Some(v)) => v,
    };
    let mut lines = verdict.lines();
    match lines.next() {
        Some("agree") => (false, cpu),
        Some("harness") => {
            eprintln!("HARNESS — repl: {}", lines.next().unwrap_or("unknown"));
            (true, cpu)
        }
        Some("finding") => {
            let key = lines.next().unwrap_or("Repl finding").to_string();
            let detail = lines.next().unwrap_or("").to_string();
            tally.divergences.fetch_add(1, Relaxed);
            if !corpus.claim(&key) {
                tally.known.fetch_add(1, Relaxed);
                return (true, cpu);
            }
            let f = Finding {
                key,
                bisect: format!("multi-input REPL divergence: {detail}"),
                labels: ("ref".into(), "tested".into()),
                reference: "agree".into(),
                tested: detail.clone(),
            };
            if corpus.record(&f, prog, prog) {
                println!("DIVERGENCE — {}", f.bisect);
            }
            (true, cpu)
        }
        other => {
            eprintln!("HARNESS — repl-one bad verdict: {other:?}");
            (true, cpu)
        }
    }
}

/// Re-probe a subject a batch child flipped, or died before judging, in
/// a fresh process and record each flip class it shows there; a flip
/// only one of the two processes shows is an acceptance flap, its own
/// class. A fresh process that died or wedged is a crash, recorded per
/// program. True when the subject produced a finding (confirmed flip or
/// crash), updating `tally` for the kind it found.
async fn confirm_typeflip(
    corpus: &Corpus,
    tally: &Tally,
    suspect: &Suspect,
    timeout: Duration,
) -> (bool, Duration) {
    use std::sync::atomic::Ordering::Relaxed;
    let prog = suspect.prog();
    let (r, mut cpu) = typemorph_child(prog, timeout).await;
    let record_crash = |e: &str| {
        tally.crashes.fetch_add(1, Relaxed);
        if corpus.record_crash(prog, e, &crash_claim(e, prog), None) {
            println!("CRASH — typemorph child {e}");
            println!("    program: {}", prog.replace('\n', "\\n"));
        }
    };
    let (flips, confirmed) = match (r, suspect) {
        (Ok(rep), Suspect::Unjudged(_) | Suspect::Contaminated(_)) => {
            let first = tm_flips(&rep);
            if first.is_empty() {
                (Vec::new(), false)
            } else {
                let ids: Vec<String> = first.iter().map(|f| f.id.clone()).collect();
                let (r2, cpu2) = typemorph_child(prog, timeout).await;
                cpu += cpu2;
                match r2 {
                    Ok(rep2) => confirmed_flips(tm_flips(&rep2), &ids),
                    Err(e) => {
                        record_crash(&e);
                        return (true, cpu);
                    }
                }
            }
        }
        (Ok(rep), Suspect::Flagged(_, batch)) => confirmed_flips(tm_flips(&rep), batch),
        // a confirm that measured nothing confirms nothing
        (Err(e), _) => {
            record_crash(&e);
            return (true, cpu);
        }
    };
    if confirmed {
        tally.divergences.fetch_add(1, Relaxed);
    }
    for Flip { id, head, mutant } in flips {
        if corpus.record_typeflip(prog, &id, &head, mutant.as_deref()) {
            println!("TYPEFLIP — {id}: {head}");
            println!("    program: {}", prog.replace('\n', "\\n"));
        }
    }
    (confirmed, cpu)
}
