//! Running the `graphix` binary from a test.

#![allow(dead_code)]

use std::{
    fs,
    io::{ErrorKind, Read, Write},
    path::Path,
    process::{Child, Command, ExitStatus, Stdio},
    thread,
    time::{Duration, Instant},
};

/// How long a run may take before it is taken for a hang.
const HANG: Duration = Duration::from_secs(120);

/// A finished run of `graphix`.
pub struct Ran {
    pub status: ExitStatus,
    pub stdout: String,
    pub stderr: String,
    /// Every log file it wrote, in one string.
    pub log: String,
}

/// Run `program` as the script `dir/main.gx`, with `args` before the
/// file and `env` added: no netidx, stdin closed, the log in `dir/log`
/// (emptied first) and the image cache in `dir/cache`, never the user's.
/// `dir` is the caller's, typically a `tempfile::TempDir`, so a failed
/// test leaves nothing behind.
pub fn graphix(dir: &Path, program: &str, args: &[&str], env: &[(&str, &str)]) -> Ran {
    graphix_within(dir, program, args, env, HANG)
}

/// [`graphix`] with a caller-chosen hang deadline.
pub fn graphix_within(
    dir: &Path,
    program: &str,
    args: &[&str],
    env: &[(&str, &str)],
    hang: Duration,
) -> Ran {
    run_script(command(dir), dir, program, args, env, hang)
}

/// [`graphix`] with no log directory: what is logged goes to stderr.
#[allow(dead_code)]
pub fn graphix_no_log_dir(
    dir: &Path,
    program: &str,
    args: &[&str],
    env: &[(&str, &str)],
) -> Ran {
    fs::create_dir_all(dir.join("log")).expect("create the log dir");
    run_script(bare_command(dir), dir, program, args, env, HANG)
}

fn run_script(
    mut cmd: Command,
    dir: &Path,
    program: &str,
    args: &[&str],
    env: &[(&str, &str)],
    hang: Duration,
) -> Ran {
    let path = dir.join("main.gx");
    fs::write(&path, program).expect("write the program");
    let child = cmd
        .args(args)
        .arg(&path)
        .envs(env.iter().copied())
        .stdin(Stdio::null())
        .spawn()
        .expect("run graphix");
    finish_within(dir, child, hang)
}

/// Run the REPL with `args`, its stdin a pipe that holds `input` and then
/// ends; the rest as [`graphix`] runs a script.
pub fn repl(dir: &Path, args: &[&str], input: &str) -> Ran {
    let mut child =
        command(dir).args(args).stdin(Stdio::piped()).spawn().expect("run graphix");
    let mut stdin = child.stdin.take().expect("the REPL's stdin");
    let bytes = input.as_bytes().to_vec();
    let writer = thread::spawn(move || match stdin.write_all(&bytes) {
        Ok(()) => (),
        Err(e) if e.kind() == ErrorKind::BrokenPipe => (),
        Err(e) => panic!("write the REPL's input: {e}"),
    });
    let ran = finish(dir, child);
    writer.join().expect("REPL stdin writer thread");
    ran
}

/// `graphix` with no netidx, its log in `dir/log` (emptied first) and
/// its image cache in `dir/cache`, its output piped.
fn command(dir: &Path) -> Command {
    let logs = dir.join("log");
    let _ = fs::remove_dir_all(&logs);
    fs::create_dir_all(&logs).expect("create the log dir");
    let mut cmd = bare_command(dir);
    cmd.arg("--log-dir").arg(&logs);
    cmd
}

/// `graphix` with no netidx and its image cache in `dir/cache`, its
/// output piped.
fn bare_command(dir: &Path) -> Command {
    let mut cmd = Command::new(env!("CARGO_BIN_EXE_graphix"));
    cmd.arg("--no-netidx")
        .env("XDG_CACHE_HOME", dir.join("cache"))
        .env("XDG_DATA_HOME", dir.join("data"))
        .env_remove("GRAPHIX_MODPATH")
        .stdout(Stdio::piped())
        .stderr(Stdio::piped());
    cmd
}

/// The run of `child`, started by [`command`] over `dir`, once it exits.
fn finish(dir: &Path, child: Child) -> Ran {
    finish_within(dir, child, HANG)
}

fn finish_within(dir: &Path, child: Child, hang: Duration) -> Ran {
    let out = within_deadline_and(child, hang, || None);
    let log = fs::read_dir(dir.join("log"))
        .expect("read the log dir")
        .filter_map(|e| e.ok())
        .filter(|e| e.path().extension().is_some_and(|x| x == "log"))
        .map(|e| fs::read_to_string(e.path()).expect("read a log"))
        .collect::<String>();
    Ran {
        status: out.status,
        stdout: String::from_utf8_lossy(&out.stdout).into_owned(),
        stderr: String::from_utf8_lossy(&out.stderr).into_owned(),
        log,
    }
}

/// The output of `cmd`, run to its end with its stdin closed, under the
/// deadline [`graphix`] runs under.
pub fn output(mut cmd: Command) -> std::process::Output {
    cmd.stdin(Stdio::null()).stdout(Stdio::piped()).stderr(Stdio::piped());
    within_deadline(cmd.spawn().expect("run graphix"))
}

/// The child's output once it exits. One still running after [`HANG`] is
/// sent SIGABRT, so systemd-coredump keeps its threads' stacks, and the
/// test fails naming the pid to read them by.
pub fn within_deadline(child: Child) -> std::process::Output {
    within_deadline_and(child, HANG, || None)
}

fn format_streams(stdout: &[u8], stderr: &[u8]) -> String {
    let mut out = String::new();
    let stdout = String::from_utf8_lossy(stdout);
    let stderr = String::from_utf8_lossy(stderr);
    if !stdout.is_empty() {
        out.push_str("\nstdout:\n");
        out.push_str(&stdout);
    }
    if !stderr.is_empty() {
        out.push_str("\nstderr:\n");
        out.push_str(&stderr);
    }
    out
}

/// [`within_deadline`] with a caller-chosen hang timeout and an extra
/// per-poll stop check (e.g. an instruction budget). If `stop` returns
/// `Some(reason)`, the child is killed and the test panics with `reason`.
pub fn within_deadline_and(
    mut child: Child,
    hang: Duration,
    mut stop: impl FnMut() -> Option<String>,
) -> std::process::Output {
    let drain = |r: Option<Box<dyn Read + Send>>| {
        thread::spawn(move || {
            let mut buf = vec![];
            if let Some(mut r) = r {
                let _ = r.read_to_end(&mut buf);
            }
            buf
        })
    };
    let stdout = drain(child.stdout.take().map(|r| Box::new(r) as Box<dyn Read + Send>));
    let stderr = drain(child.stderr.take().map(|r| Box::new(r) as Box<dyn Read + Send>));
    let start = Instant::now();
    let status = loop {
        if let Some(status) = child.try_wait().expect("wait for graphix") {
            break status;
        }
        if let Some(reason) = stop() {
            let _ = child.kill();
            let _ = child.wait();
            let streams = format_streams(
                &stdout.join().unwrap_or_default(),
                &stderr.join().unwrap_or_default(),
            );
            panic!("{reason}{streams}");
        }
        if start.elapsed() > hang {
            let pid = child.id();
            #[cfg(unix)]
            unsafe {
                libc::kill(pid as libc::pid_t, libc::SIGABRT);
            }
            #[cfg(not(unix))]
            let _ = child.kill();
            let _ = child.wait();
            let streams = format_streams(
                &stdout.join().unwrap_or_default(),
                &stderr.join().unwrap_or_default(),
            );
            panic!(
                "graphix (pid {pid}) ran past {hang:?}: aborted it for a core, read its \
                 threads with `coredumpctl debug {pid}` then `thread apply all bt`{streams}"
            )
        }
        thread::sleep(Duration::from_millis(20));
    };
    std::process::Output {
        status,
        stdout: stdout.join().unwrap_or_default(),
        stderr: stderr.join().unwrap_or_default(),
    }
}

/// The instructions retired in user space, from when it is opened, by
/// the thread that opened it and every thread and process that thread
/// starts afterwards: the work a run does, the same under any load. One
/// kernel counter for each kind of core (a hybrid CPU has two), summed.
#[cfg(target_os = "linux")]
pub struct Instructions(Vec<std::os::fd::OwnedFd>);

#[cfg(target_os = "linux")]
impl Instructions {
    /// Start counting. The kernel refuses while
    /// `kernel.perf_event_paranoid` is above 2.
    pub fn count() -> std::io::Result<Self> {
        use std::os::fd::{FromRawFd, OwnedFd};
        /// `struct perf_event_attr` as its first version laid it out.
        #[repr(C)]
        struct Attr {
            kind: u32,
            size: u32,
            config: u64,
            sample_period: u64,
            sample_type: u64,
            read_format: u64,
            flags: u64,
            wakeup_events: u32,
            bp_type: u32,
            config1: u64,
        }
        const HARDWARE: u32 = 0;
        const INSTRUCTIONS: u64 = 1;
        const TOTAL_TIME_ENABLED: u64 = 1 << 0;
        const TOTAL_TIME_RUNNING: u64 = 1 << 1;
        const INHERIT: u64 = 1 << 1;
        const EXCLUDE_KERNEL: u64 = 1 << 5;
        const EXCLUDE_HV: u64 = 1 << 6;
        const FD_CLOEXEC: libc::c_ulong = 8;
        let open = |pmu: u64| {
            let attr = Attr {
                kind: HARDWARE,
                size: size_of::<Attr>() as u32,
                config: pmu << 32 | INSTRUCTIONS,
                sample_period: 0,
                sample_type: 0,
                read_format: TOTAL_TIME_ENABLED | TOTAL_TIME_RUNNING,
                flags: INHERIT | EXCLUDE_KERNEL | EXCLUDE_HV,
                wakeup_events: 0,
                bp_type: 0,
                config1: 0,
            };
            // SAFETY: attr outlives the call; pid 0 and cpu -1 count this
            // thread on any core.
            let fd = unsafe {
                libc::syscall(libc::SYS_perf_event_open, &attr, 0, -1, -1, FD_CLOEXEC)
            };
            match fd {
                -1 => Err(std::io::Error::last_os_error()),
                // SAFETY: the kernel returned a descriptor no one else owns.
                fd => Ok(unsafe { OwnedFd::from_raw_fd(fd as i32) }),
            }
        };
        // each core PMU of a hybrid CPU lists its cores, and a counter
        // naming no PMU counts on one kind of core only
        let pmus: Vec<u64> = fs::read_dir("/sys/bus/event_source/devices")
            .into_iter()
            .flatten()
            .flatten()
            .filter(|d| d.path().join("cpus").exists())
            .filter_map(|d| fs::read_to_string(d.path().join("type")).ok())
            .filter_map(|t| t.trim().parse().ok())
            .collect();
        match pmus.iter().map(|p| open(*p)).collect::<std::io::Result<Vec<_>>>() {
            Ok(fds) if !fds.is_empty() => Ok(Self(fds)),
            _ => Ok(Self(vec![open(0)?])),
        }
    }

    /// The count so far, running threads' included, scaled when the kernel
    /// multiplexed the counters. A hybrid CPU's counter stops while the
    /// thread is on the other kind of core, so only the time none of them
    /// ran was missed.
    pub fn read(&self) -> u64 {
        use std::os::fd::AsRawFd;
        let (mut value, mut enabled, mut running) = (0u128, 0u128, 0u128);
        for fd in &self.0 {
            let mut buf = [0u64; 3];
            // SAFETY: reads [value, time_enabled, time_running] into buf.
            let r = unsafe { libc::read(fd.as_raw_fd(), buf.as_mut_ptr().cast(), 24) };
            assert_eq!(r, 24, "read the instruction count");
            value += buf[0] as u128;
            enabled = enabled.max(buf[1] as u128);
            running += buf[2] as u128;
        }
        match running {
            0 => value as u64,
            running => (value * enabled.max(running) / running) as u64,
        }
    }
}

/// User CPU time consumed by process `pid`, where `/proc/<pid>/stat` reports
/// it.
#[cfg(unix)]
pub fn child_utime(pid: u32) -> Option<Duration> {
    let stat = fs::read_to_string(format!("/proc/{pid}/stat")).ok()?;
    let after_comm = stat.rsplit_once(')')?.1;
    let ticks: u64 = after_comm.split_whitespace().nth(11)?.parse().ok()?;
    let hz = unsafe { libc::sysconf(libc::_SC_CLK_TCK) };
    if hz <= 0 {
        return None;
    }
    Some(Duration::from_nanos(ticks.saturating_mul(1_000_000_000) / hz as u64))
}

/// Wait at least 500 ms and assert that process `pid` burns user CPU time
/// (proving a spinning runtime thread rather than an idle process).
#[cfg(unix)]
pub fn assert_spinning(pid: u32, label: &str) {
    let utime_before = child_utime(pid);
    let window_start = Instant::now();
    thread::sleep(Duration::from_millis(500));
    if let Some(before) = utime_before {
        let mut gained = child_utime(pid)
            .map(|after| after.saturating_sub(before))
            .unwrap_or_default();
        while gained < Duration::from_millis(250)
            && window_start.elapsed() < Duration::from_secs(15)
        {
            thread::sleep(Duration::from_millis(100));
            gained = child_utime(pid)
                .map(|after| after.saturating_sub(before))
                .unwrap_or_default();
        }
        assert!(
            gained >= Duration::from_millis(250),
            "{label}: consumed only {gained:?} utime in {:?} — it is idle, not wedged",
            window_start.elapsed()
        );
    }
}

/// The env that logs what the image cache does.
pub const CACHE_LOG: (&str, &str) = ("RUST_LOG", "warn,graphix_shell::cache=info");

/// Whether a run logged under [`CACHE_LOG`] that it wrote the program's
/// entry, and whether it found the entry fresh and loaded it.
pub fn program_image(ran: &Ran) -> (bool, bool) {
    let lines = || ran.log.lines().filter(|l| l.contains("Program image "));
    let written = lines().any(|l| l.contains("written to"));
    let loaded = lines().any(|l| {
        l.contains("INFO") && !l.contains("written to") && !l.ends_with("is stale")
    });
    (written, loaded)
}
