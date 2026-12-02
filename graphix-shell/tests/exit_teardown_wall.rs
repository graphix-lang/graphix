//! A stdin read the program never finishes must not hold the exit. Its own
//! binary: this test times the child's exit against the wall clock.

use graphix_shell::TEARDOWN_BOUND;
use std::{
    fs,
    io::Read,
    process::{Command, Stdio},
    sync::mpsc,
    thread,
    time::{Duration, Instant},
};

/// A stdin read the program never finishes must not hold the exit. The exit
/// waits for the runtime's task and for the reaps that ending it started; a
/// blocking read that never answers is neither. The child's stdin is a pipe
/// that stays open and is never written to, so its read never answers, and
/// the program prints its first value at its first cycle, where its exit
/// timer starts: the time from that print to the end of the process is the
/// teardown, and a held exit spends the timer plus `TEARDOWN_BOUND`.
#[test]
fn a_stdin_read_that_never_ends_does_not_hold_the_exit() {
    let program = "use sys::io::Lines;\n\
                   let l = Lines::lines(sys::io::stdin(null));\n\
                   sys::exit(sys::time::timer(duration:500.ms, false) ~ 0);\n\
                   \"started\"\n";
    let dir = tempfile::tempdir().expect("tempdir");
    let path = dir.path().join("main.gx");
    fs::write(&path, program).expect("write the program");
    let mut child = Command::new(env!("CARGO_BIN_EXE_graphix"))
        .arg("--no-netidx")
        .arg("--no-cache")
        .env("XDG_CACHE_HOME", dir.path().join("cache"))
        .env("XDG_DATA_HOME", dir.path().join("data"))
        .env_remove("GRAPHIX_MODPATH")
        .arg(&path)
        // taken by the child and never written to: its stdin read blocks
        .stdin(Stdio::piped())
        .stdout(Stdio::piped())
        .stderr(Stdio::piped())
        .spawn()
        .expect("spawn graphix");
    // read on while it runs: a full pipe would look like a held exit. Its
    // first value is the instant it asked to exit, so time that.
    let (asked, heard) = mpsc::channel();
    let mut stdout = child.stdout.take().expect("the child's stdout");
    let out = thread::spawn(move || {
        let mut buf = vec![];
        let mut byte = [0u8; 1];
        while stdout.read(&mut byte).unwrap_or(0) == 1 {
            if buf.is_empty() {
                let _ = asked.send(Instant::now());
            }
            buf.push(byte[0]);
        }
        buf
    });
    let mut stderr = child.stderr.take().expect("the child's stderr");
    let err = thread::spawn(move || {
        let mut buf = vec![];
        let _ = stderr.read_to_end(&mut buf);
        buf
    });
    let asked = heard
        .recv_timeout(Duration::from_secs(120))
        .expect("the program never printed, so it never had a first cycle");
    let status = loop {
        match child.try_wait().expect("wait for graphix") {
            Some(status) => break status,
            None if asked.elapsed() > TEARDOWN_BOUND + Duration::from_secs(30) => {
                let pid = child.id();
                let _ = child.kill();
                let _ = child.wait();
                panic!("graphix (pid {pid}) was held by its own stdin read");
            }
            None => thread::sleep(Duration::from_millis(20)),
        }
    };
    let teardown = asked.elapsed();
    let bytes = out.join().expect("drain stdout");
    let out = String::from_utf8_lossy(&bytes);
    let out = out.trim();
    let err = String::from_utf8_lossy(&err.join().expect("drain stderr")).into_owned();
    assert!(
        status.success(),
        "the program did not exit as asked: {status:?}\nstdout: {out}\nstderr: {err}"
    );
    assert!(out.contains("started"), "the program printed [{out}], not its value");
    assert!(
        teardown < TEARDOWN_BOUND,
        "the exit waited {teardown:?} after the program asked to exit: the \
         {TEARDOWN_BOUND:?} bound is being spent on the stdin read, which is \
         no part of the teardown\nstderr: {err}"
    );
}
