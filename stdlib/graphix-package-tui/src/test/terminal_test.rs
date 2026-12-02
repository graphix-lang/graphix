use poolshark::local::LPooled;

#[test]
fn toggling_mouse_does_not_toggle_focus() {
    let mut output: LPooled<Vec<u8>> = LPooled::take();
    crate::set_mouse_to(&mut *output, true);
    crate::set_mouse_to(&mut *output, false);
    let output = std::str::from_utf8(&output).unwrap();
    assert!(!output.contains("1004"), "{output:?}");
}

#[test]
fn display_modes_enable_focus() -> anyhow::Result<()> {
    let mut output: LPooled<Vec<u8>> = LPooled::take();
    crate::take_terminal_modes(&mut *output)?;
    let output = std::str::from_utf8(&output)?;
    assert!(output.contains("\x1b[?1004h"));
    assert!(!output.contains("1000"));
    Ok(())
}

/// Run `run` alone in a child process of this test binary. With
/// `terminal`, the child's stdin is a fresh PTY, and the bytes given are
/// typed on it once the child has put it in raw mode. A child that
/// exits successfully must have run the test `name`.
#[cfg(unix)]
async fn in_child(
    name: &str,
    terminal: Option<&[u8]>,
    run: impl FnOnce() -> anyhow::Result<()>,
) -> anyhow::Result<Option<std::process::Output>> {
    use compact_str::format_compact;
    if std::env::var("GRAPHIX_TUI_TEST_CHILD").as_deref() == Ok(name) {
        let limit = libc::rlimit { rlim_cur: 0, rlim_max: 0 };
        // The limit applies only to this isolated test process.
        unsafe { libc::setrlimit(libc::RLIMIT_CORE, &limit) };
        run()?;
        return Ok(None);
    }
    let mut command = tokio::process::Command::new(std::env::current_exe()?);
    command
        .arg("--exact")
        .arg(format_compact!("test::terminal_test::{name}").as_str())
        .args(["--nocapture", "--include-ignored", "--test-threads=8"])
        .env("GRAPHIX_TUI_TEST_CHILD", name)
        .env("RUST_BACKTRACE", "0")
        .kill_on_drop(true);
    let master = if terminal.is_some() {
        use std::os::fd::{AsRawFd, FromRawFd, OwnedFd};
        let (mut master, mut slave) = (-1, -1);
        let size = libc::winsize { ws_row: 10, ws_col: 40, ws_xpixel: 0, ws_ypixel: 0 };
        // openpty initializes both descriptors on success; they become owned below.
        if unsafe {
            libc::openpty(
                &mut master,
                &mut slave,
                std::ptr::null_mut(),
                std::ptr::null(),
                &size,
            )
        } < 0
        {
            return Err(std::io::Error::last_os_error().into());
        }
        let (master, slave) =
            unsafe { (OwnedFd::from_raw_fd(master), OwnedFd::from_raw_fd(slave)) };
        // Keep only stdin in the child; the parent's master keeps the PTY alive.
        if unsafe { libc::fcntl(master.as_raw_fd(), libc::F_SETFD, libc::FD_CLOEXEC) } < 0
        {
            return Err(std::io::Error::last_os_error().into());
        }
        command.stdin(std::process::Stdio::from(slave));
        // Only async-signal-safe syscalls run between fork and exec.
        unsafe {
            command.pre_exec(|| {
                if libc::setsid() < 0 || libc::ioctl(0, libc::TIOCSCTTY, 0) < 0 {
                    return Err(std::io::Error::last_os_error());
                }
                Ok(())
            });
        }
        Some(master)
    } else {
        None
    };
    let typed = async {
        let (Some(master), Some(input)) = (&master, terminal) else { return Ok(()) };
        if input.is_empty() {
            return Ok(());
        }
        use std::os::fd::AsRawFd;
        loop {
            // tcgetattr fills the struct on success, which is checked.
            let mut modes: libc::termios = unsafe { std::mem::zeroed() };
            if unsafe { libc::tcgetattr(master.as_raw_fd(), &mut modes) } < 0 {
                return Err(std::io::Error::last_os_error());
            }
            if modes.c_lflag & libc::ICANON == 0 {
                break;
            }
            tokio::time::sleep(std::time::Duration::from_millis(10)).await
        }
        // The buffer outlives the call and its length is passed with it.
        let n = unsafe {
            libc::write(master.as_raw_fd(), input.as_ptr().cast(), input.len())
        };
        if n < 0 { Err(std::io::Error::last_os_error()) } else { Ok(()) }
    };
    let output = tokio::select! {
        output = command.output() => output?,
        Err(e) = async {
            typed.await?;
            std::future::pending::<std::io::Result<()>>().await
        } => return Err(e.into()),
        () = tokio::time::sleep(graphix_package_core::testing::HANG_GUARD) => {
            anyhow::bail!("the child {name} ran past the hang guard")
        }
    };
    const RAN_ONE: &[u8] = b"test result: ok. 1 passed";
    if output.status.success()
        && !output.stdout.windows(RAN_ONE.len()).any(|w| w == RAN_ONE)
    {
        anyhow::bail!("the child ran no test named {name}: {output:?}")
    }
    Ok(Some(output))
}

#[cfg(unix)]
#[tokio::test]
async fn caught_panics_do_not_leave_the_display_cooked() -> anyhow::Result<()> {
    if let Some(output) =
        in_child("caught_panics_do_not_leave_the_display_cooked", Some(b""), || {
            let mut live = crate::Live::take(false)?;
            let _ = std::panic::catch_unwind(|| panic!("caught while displaying"));
            assert!(live.recover(false)?);
            assert!(crossterm::terminal::is_raw_mode_enabled()?);
            drop(live);
            crossterm::terminal::enable_raw_mode()?;
            let _ = std::panic::catch_unwind(|| panic!("caught after displaying"));
            let raw = crossterm::terminal::is_raw_mode_enabled()?;
            crossterm::terminal::disable_raw_mode()?;
            assert!(raw);
            Ok(())
        })
        .await?
    {
        assert!(output.status.success(), "{output:?}");
    }
    Ok(())
}

#[cfg(unix)]
#[tokio::test]
async fn aborting_panics_give_back_the_terminal() -> anyhow::Result<()> {
    extern "C" fn aborting() {
        panic!("TUI_ABORT_DIAGNOSTIC");
    }
    if let Some(output) =
        in_child("aborting_panics_give_back_the_terminal", Some(b""), || {
            let _live = crate::Live::take(false)?;
            aborting();
            Ok(())
        })
        .await?
    {
        assert!(!output.status.success());
        let stderr = std::str::from_utf8(&output.stderr)?;
        assert!(stderr.contains("TUI_ABORT_DIAGNOSTIC"), "{stderr}");
        assert!(std::str::from_utf8(&output.stdout)?.contains("\x1b[?1049l"));
    }
    Ok(())
}

/// A stop key typed on the terminal is read while the work waits, the
/// keys before it kept: Ctrl-C leaves the display, Ctrl-\'s control
/// code interrupts.
#[cfg(unix)]
async fn stop_key_is_read_while_work_waits(
    name: &str,
    typed: &[u8],
    stop: graphix_package::Ended,
) -> anyhow::Result<()> {
    if let Some(output) = in_child(name, Some(typed), || {
        std::thread::scope(|s| {
            s.spawn(|| {
                let rt =
                    tokio::runtime::Builder::new_current_thread().enable_all().build()?;
                rt.block_on(async {
                    let mut term = crate::Term::Live(crate::Live::take(false)?);
                    let mut liveness =
                        tokio::time::interval(std::time::Duration::from_secs(1));
                    let mut pending = std::collections::VecDeque::new();
                    let done = term
                        .reading(
                            std::future::pending::<()>(),
                            &mut liveness,
                            &mut pending,
                        )
                        .await?;
                    assert_eq!(done, std::ops::ControlFlow::Break(stop));
                    assert_eq!(pending.len(), 1, "{pending:?}");
                    Ok(())
                })
            })
            .join()
            .unwrap()
        })
    })
    .await?
    {
        assert!(output.status.success(), "{output:?}");
    }
    Ok(())
}

#[cfg(unix)]
#[tokio::test]
async fn ctrl_c_is_read_while_work_waits() -> anyhow::Result<()> {
    stop_key_is_read_while_work_waits(
        "ctrl_c_is_read_while_work_waits",
        b"x\x03",
        graphix_package::Ended::Left,
    )
    .await
}

#[cfg(unix)]
#[tokio::test]
async fn ctrl_backslash_is_read_while_work_waits() -> anyhow::Result<()> {
    stop_key_is_read_while_work_waits(
        "ctrl_backslash_is_read_while_work_waits",
        b"x\x1c",
        graphix_package::Ended::Interrupted,
    )
    .await
}

/// Stderr is never held: what is written to it while the display runs
/// reaches the terminal at once, over the display, before and after a
/// recovery alike.
#[cfg(unix)]
#[tokio::test]
async fn stderr_is_written_through_while_displaying() -> anyhow::Result<()> {
    use std::io::Write;
    if let Some(output) =
        in_child("stderr_is_written_through_while_displaying", Some(b""), || {
            // stderr joins the display's stream, so the order of the two shows
            if unsafe { libc::dup2(1, 2) } < 0 {
                return Err(std::io::Error::last_os_error().into());
            }
            let mut live = crate::Live::take(false)?;
            std::io::stderr().write_all(b"FIRST\n")?;
            let _ = std::panic::catch_unwind(|| panic!("caught while displaying"));
            assert!(live.recover(false)?);
            std::io::stderr().write_all(b"RECOVERED\n")?;
            drop(live);
            Ok(())
        })
        .await?
    {
        assert!(output.status.success(), "{output:?}");
        let find = |hay: &[u8], needle: &[u8]| {
            hay.windows(needle.len()).position(|w| w == needle)
        };
        let mut rest = &output.stdout[..];
        let mut screens: LPooled<Vec<&[u8]>> = LPooled::take();
        while let Some(i) = find(rest, b"\x1b[?1049h") {
            let screen = &rest[i..];
            let end = find(screen, b"\x1b[?1049l").unwrap_or(screen.len());
            screens.push(&screen[..end]);
            rest = &screen[end..];
        }
        assert_eq!(screens.len(), 2, "{output:?}");
        for (screen, written) in screens.iter().zip([&b"FIRST\n"[..], b"RECOVERED\n"]) {
            assert!(
                find(screen, written).is_some(),
                "{:?}",
                String::from_utf8_lossy(screen)
            );
        }
    }
    Ok(())
}

/// A display that ends while another reader of the terminal polls it (the
/// line editor) leaves no reader of its own behind: the next display
/// takes the terminal.
#[cfg(unix)]
#[tokio::test]
async fn a_display_ending_beside_another_reader_leaves_the_terminal() -> anyhow::Result<()>
{
    use anyhow::Context;
    use futures::FutureExt;
    use std::{sync::mpsc, thread, time::Duration};
    const NAME: &str = "a_display_ending_beside_another_reader_leaves_the_terminal";
    if let Some(output) = in_child(NAME, Some(b""), || {
        let mut term = crate::Term::Live(crate::Live::take(false)?);
        let other = thread::spawn(|| crossterm::event::poll(Duration::from_secs(2)));
        thread::sleep(Duration::from_millis(200));
        assert!(term.next().now_or_never().is_none());
        thread::sleep(Duration::from_millis(200));
        drop(term);
        other.join().expect("the other reader")?;
        #[cfg(target_os = "linux")]
        {
            let has_reader = || -> anyhow::Result<bool> {
                Ok(std::fs::read_dir("/proc/self/task")?
                    .filter_map(|e| e.ok())
                    .filter_map(|e| std::fs::read_to_string(e.path().join("comm")).ok())
                    .any(|name| name.trim() == "tui-events"))
            };
            let deadline = std::time::Instant::now() + Duration::from_secs(1);
            while has_reader()? {
                assert!(
                    std::time::Instant::now() < deadline,
                    "dropped display left a tui-events thread running"
                );
                thread::sleep(Duration::from_millis(10));
            }
        }
        let (tx, rx) = mpsc::channel();
        thread::spawn(move || {
            let _ = tx.send(crate::Live::take(false).map(drop));
        });
        rx.recv()
            .context("the next display's thread ended without taking the terminal")??;
        Ok(())
    })
    .await?
    {
        assert!(output.status.success(), "{output:?}");
    }
    Ok(())
}

/// Suspending a live display hands the terminal in cooked mode to a child
/// process, refuses a second suspend meanwhile, and resumes by re-entering
/// the alternate screen, reporting size, and redrawing; dropping a held
/// suspend expression also resumes the display.
#[cfg(unix)]
#[tokio::test]
async fn suspend_hands_terminal_to_child_and_resumes() -> anyhow::Result<()> {
    use graphix_compiler::rt::GXEvent;
    use graphix_package::CustomDisplay;
    use graphix_package_core::testing::{Fixture, find_bind_id};
    use netidx::publisher::Value;
    use tokio::sync::oneshot;

    const NAME: &str = "suspend_hands_terminal_to_child_and_resumes";
    if let Some(output) =
        in_child(NAME, Some(b""), || {
            std::thread::spawn(|| {
                let rt =
                    tokio::runtime::Builder::new_multi_thread().enable_all().build()?;
                rt.block_on(async {
            let code = r#"
use tui::paragraph::paragraph;
let hold = false;
let s1 = tui::suspend(hold);
let hold2 = false;
let s2 = tui::suspend(hold2);
let opts = sys::process::options(
    #args: ["-c", "stty -a | grep -v -- -icanon | grep -q icanon"],
    #stdio: sys::process::stdio(#stdin: `Inherit, #stdout: `Null, #stderr: `Null),
    "sh"
);
let child_ok = select s1 {
    t@ true => {
        let c = sys::process::spawn(t ~ opts)$;
        (sys::process::wait(c.proc)$).success
    },
    _ => never()
};
let sizes = count(tui::size);
let label = "XXXXXX";
let result = paragraph(&label)
"#;
            let (mut f, initial) =
                Fixture::new(code, crate::TEST_REGISTER, |_| ()).await?;
            let root_exp = f.compiled.exprs.pop().unwrap();
            let root_id = root_exp.id;
            let (stop_tx, _stop_rx) = oneshot::channel();
            let mut disp =
                crate::Tui::start(&f.gx, f.compiled.env.clone(), root_exp, stop_tx);
            disp.process_update(&f.compiled.env, root_id, initial).await;
            disp.batch_done().await;

            let mut refs = Vec::new();
            let mut watch_ids: ahash::AHashMap<
                graphix_compiler::expr::ExprId,
                (&'static str, Value),
            > = ahash::AHashMap::default();
            for name in ["test::s1", "test::s2", "test::child_ok", "test::sizes"] {
                let r = f.gx.compile_ref(find_bind_id(&f.compiled.env, name)?).await?;
                if let Some(v) = r.last.clone() {
                    watch_ids.insert(r.id, (name, v));
                } else {
                    watch_ids.insert(r.id, (name, Value::Null));
                }
                refs.push(r);
            }
            type WatchMap =
                ahash::AHashMap<graphix_compiler::expr::ExprId, (&'static str, Value)>;
            let get = |m: &WatchMap, name: &str| {
                m.values().find(|(n, _)| *n == name).map(|(_, v)| v.clone())
            };
            async fn drive_until(
                what: &str,
                f: &mut Fixture,
                disp: &mut crate::Tui,
                watch_ids: &mut WatchMap,
                pred: impl Fn(&WatchMap) -> bool,
            ) -> anyhow::Result<()> {
                let deadline = tokio::time::Instant::now()
                    + graphix_package_core::testing::HANG_GUARD;
                while !pred(watch_ids) {
                    let rem = deadline
                        .checked_duration_since(tokio::time::Instant::now())
                        .ok_or_else(|| {
                            anyhow::anyhow!("timed out waiting for {what}: {watch_ids:?}")
                        })?;
                    let mut batch = tokio::time::timeout(rem, f.rx.recv())
                        .await
                        .map_err(|_| {
                            anyhow::anyhow!("timed out waiting for {what}: {watch_ids:?}")
                        })?
                        .ok_or_else(|| anyhow::anyhow!("runtime stopped"))?;
                    for ev in batch.drain(..) {
                        if let GXEvent::Updated(id, v) = ev {
                            if let Some(entry) = watch_ids.get_mut(&id) {
                                entry.1 = v.clone();
                            }
                            disp.process_update(&f.compiled.env, id, v).await;
                        }
                    }
                    disp.batch_done().await;
                }
                Ok(())
            }

            drive_until("initial sizes", &mut f, &mut disp, &mut watch_ids, |w| {
                matches!(get(w, "test::sizes"), Some(Value::I64(n)) if n >= 1)
            })
            .await?;
            let sizes_before = match get(&watch_ids, "test::sizes") {
                Some(Value::I64(n)) => n,
                other => anyhow::bail!("expected size count, got {other:?}"),
            };

            // Suspend, check child sees icanon, and check a second suspend fails.
            f.gx.set(find_bind_id(&f.compiled.env, "test::hold")?, Value::Bool(true))?;
            drive_until("child_ok", &mut f, &mut disp, &mut watch_ids, |w| {
                get(w, "test::child_ok") == Some(Value::Bool(true))
            })
            .await?;
            f.gx.set(find_bind_id(&f.compiled.env, "test::hold2")?, Value::Bool(true))?;
            drive_until("s2 error", &mut f, &mut disp, &mut watch_ids, |w| {
                matches!(get(w, "test::s2"), Some(Value::Error(_)))
            })
            .await?;

            // Resume and confirm size is written again and a new frame draws.
            f.gx.set(find_bind_id(&f.compiled.env, "test::hold2")?, Value::Bool(false))?;
            f.gx.set(find_bind_id(&f.compiled.env, "test::hold")?, Value::Bool(false))?;
            f.gx.set(
                find_bind_id(&f.compiled.env, "test::label")?,
                Value::from("RESUMED"),
            )?;
            drive_until("resume sizes", &mut f, &mut disp, &mut watch_ids, |w| {
                matches!(get(w, "test::sizes"), Some(Value::I64(n)) if n > sizes_before)
            })
            .await?;

            // Dropping a held suspend expression also resumes the display.
            let sizes_mid = match get(&watch_ids, "test::sizes") {
                Some(Value::I64(n)) => n,
                other => anyhow::bail!("expected size count, got {other:?}"),
            };
            let sub = f.gx.compile(arcstr::literal!("tui::suspend(true)")).await?;
            let sub_id = sub.exprs[0].id;
            watch_ids.insert(sub_id, ("sub", Value::Null));
            drive_until("sub suspend true", &mut f, &mut disp, &mut watch_ids, |w| {
                get(w, "sub") == Some(Value::Bool(true))
            })
            .await?;
            drop(sub);
            drive_until("drop resume sizes", &mut f, &mut disp, &mut watch_ids, |w| {
                matches!(get(w, "test::sizes"), Some(Value::I64(n)) if n > sizes_mid)
            })
            .await?;

            disp.clear().await;
            drop(refs);
            Ok(())
        })
            })
            .join()
            .map_err(|_| anyhow::anyhow!("child runtime thread panicked"))?
        })
        .await?
    {
        assert!(output.status.success(), "{output:?}");
        let find = |hay: &[u8], needle: &[u8]| {
            hay.windows(needle.len()).position(|w| w == needle)
        };
        let mut rest = &output.stdout[..];
        let mut screens: LPooled<Vec<&[u8]>> = LPooled::take();
        while let Some(i) = find(rest, b"\x1b[?1049h") {
            let screen = &rest[i..];
            let end = find(screen, b"\x1b[?1049l").unwrap_or(screen.len());
            screens.push(&screen[..end]);
            rest = &screen[end..];
        }
        assert!(
            screens.len() >= 3,
            "expected at least 3 alternate screen entries (initial + 2 resumes), got {}",
            screens.len()
        );
        assert!(
            screens[1..].iter().any(|s| find(s, b"RESUMED").is_some()),
            "resumed frame did not draw RESUMED"
        );
    }
    Ok(())
}

/// When the root widget fails to build before any screen has ever been drawn,
/// the display finishes with an error instead of hanging on a blank screen.
#[cfg(unix)]
#[tokio::test]
async fn root_build_failure_ends_display_with_error() -> anyhow::Result<()> {
    use graphix_package::CustomDisplay;
    use graphix_package_core::testing::Fixture;
    use netidx::publisher::Value;
    use tokio::sync::oneshot;

    const NAME: &str = "root_build_failure_ends_display_with_error";
    if let Some(output) = in_child(NAME, Some(b""), || {
        std::thread::spawn(|| {
            let rt = tokio::runtime::Builder::new_multi_thread().enable_all().build()?;
            rt.block_on(async {
                let code = r#"
use tui::paragraph::paragraph;
let result = paragraph(&"ok")
"#;
                let (mut f, _) = Fixture::new(code, crate::TEST_REGISTER, |_| ()).await?;
                let root_exp = f.compiled.exprs.pop().unwrap();
                let root_id = root_exp.id;
                let (stop_tx, stop_rx) = oneshot::channel();
                let mut disp =
                    crate::Tui::start(&f.gx, f.compiled.env.clone(), root_exp, stop_tx);
                disp.process_update(&f.compiled.env, root_id, Value::I64(42)).await;
                let res = tokio::time::timeout(
                    graphix_package_core::testing::HANG_GUARD,
                    stop_rx,
                )
                .await??;
                assert!(res.is_err(), "expected root build error, got {res:?}");
                disp.clear().await;
                Ok(())
            })
        })
        .join()
        .map_err(|_| anyhow::anyhow!("child runtime thread panicked"))?
    })
    .await?
    {
        assert!(output.status.success(), "{output:?}");
    }
    Ok(())
}
